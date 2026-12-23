-- ============================================
-- 04 神経の集団でカーソルを動かす ─ 向きの好みがちがう細胞たちの発火から「動かしたい速度」を復号して、カーソルを動かす。
-- 意図（カーソルから見たねらいの向き）→ 発火の数（ポアソン）→ 復号した速度 → カーソル → それを見て、また意図、と輪が閉じている。
-- 復号の方法は 2 つ：集団ベクトル（好みの矢印の重みつきの和）と、線形回帰（練習で細胞ごとの式を求めて、逆向きに解く）。
-- 集団ベクトルそのものの話は series98 の 12 へ
-- マウスの方へ動かす（M で自動と切りかえ）　↑↓ 細胞の数　D 復号の方法　N 別の細胞たち　R 最初から　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl', sortBy)
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Int (Int32)
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

type P2 = (Double, Double)                    -- 位置・速度（円の中心が原点、半径 1、y は下向き）

stepSec, speed, spotR, limitSec, restSec :: Double
stepSec = 0.05                                -- 1 回の復号に使う時間 [秒]（50 ms ごとに発火を数える）
speed = 1.3                                   -- ★ カーソルの速さ（復号した速度 1 のとき、1 秒に動く長さ。円の半径 = 1）
spotR = 0.17                                  -- まとの半径
limitSec = 4                                  -- 1 回の制限時間 [秒]
restSec = 0.6                                 -- 次の回までの休み [秒]

counts :: [Int]                               -- ★ 細胞の数の候補
counts = [4, 8, 16, 32, 64, 128]

spotAt :: Int -> P2                           -- 8 つのまとの位置
spotAt k = let a = 2 * pi * i2d k / 8 in (0.82 * cos a, 0.82 * sin a)

wish :: P2 -> P2 -> P2                        -- 意図した速度：ねらいの向き、近づいたら遅く
wish (px, py) (tx, ty) = if d > 1e-6 then (s * dx / d, s * dy / d) else (0, 0)
  where dx = tx - px
        dy = ty - py
        d = hypot dx dy
        s = min 1 (3 * d)

decode :: Bool -> [Cell] -> Cal -> Vec -> P2  -- 復号：線形回帰か、集団ベクトル
decode lin cs cal cnt = if lin then linDecode cal cnt stepSec else popVector cs cnt stepSec

-- 種つきの 8 組 × 100 回の、復号の誤差（速さ 0.8 に対する割合、2 乗平均の平方根）
decodeError :: Int -> Int -> Bool -> Double
decodeError seed m lin = sqrt (total / 800) / 0.8
  where
    total = sum' (withSeed (seed * 1000 + m) (timesR 8 group))
    group = do
      cs <- cellsNew m
      cal <- calibrate cs stepSec 200
      es <- timesR 100 $ do
        a <- fmap (\u -> 2 * pi * u) rnd
        let vx = 0.8 * cos a
            vy = 0.8 * sin a
        cnt <- cellCounts cs vx vy stepSec
        let (ex, ey) = decode lin cs cal cnt
        pure $! sq (ex - vx) + sq (ey - vy)
      pure (sum' es)

errCurve :: [(Double, Double)]                -- 細胞の数ごとの誤差（集団ベクトル, 線形回帰）
errCurve = [ (decodeError 9 m False, decodeError 9 m True) | m <- counts ]

data World = World
  { wM, wSeed, wGoal, wHits, wTries :: !Int, wLinear, wAuto :: !Bool, wRng :: !Word32, wCells :: ![Cell], wCal :: !Cal
  , wPos, wInt, wDec :: !P2, wTm, wRest, wSum, wAcc :: !Double, wTrail :: ![P2], wCnt, wSee :: !Vec, wMsg :: !String, wGood :: !Bool }

newTrial :: World -> World
newTrial w = w { wPos = (0, 0), wGoal = k, wRng = rng, wTm = 0, wTrail = [], wRest = 0 }
  where (k, rng) = runSeed (wRng w) (rndInt 8)

rebuild :: World -> World                     -- 細胞たちを作り、較正をしてから始める
rebuild w = newTrial w { wCells = cs, wCal = cal, wRng = rng, wHits = 0, wTries = 0, wSum = 0, wMsg = "", wCnt = U.replicate m 0, wSee = U.replicate m 1 }
  where m = wM w
        ((cs, cal), rng) = runSeed (seedOf (wSeed w)) (cellsNew m >>= \c -> fmap ((,) c) (calibrate c stepSec 400))

world0 :: World
world0 = rebuild World { wM = 16, wSeed = 1034, wGoal = 0, wHits = 0, wTries = 0, wLinear = True, wAuto = True, wRng = 1, wCells = [], wCal = Cal U.empty U.empty U.empty []
                       , wPos = (0, 0), wInt = (0, 0), wDec = (0, 0), wTm = 0, wRest = 0, wSum = 0, wAcc = 0, wTrail = [], wCnt = U.empty, wSee = U.empty, wMsg = "", wGood = False }

main :: IO ()
main = runSketch (sketch "103-04 Cursor from neurons" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> (sum' [ a + b | (a, b) <- errCurve ] `seq` pure world0)
  , skStep  = \env dt w -> pure (step env dt w)
  , skDraw  = draw
  , skEvent = event }

step :: Env -> Float -> World -> World
step env dt w0 = w1 { wSee = U.zipWith (\s c -> s + 0.12 * (c - s)) (wSee w1) (wCnt w1) }   -- 画面の棒と線は、なめらかに追いかけるだけ（復号には生の数を使う）
  where
    acc = wAcc w0 + min 0.1 (realToFrac dt)
    n = floorI (acc / stepSec)
    w1 = iterate' n (tick (mouseTo env)) w0 { wAcc = acc - i2d n * stepSec }
    iterate' k f w = if k <= 0 then w else let !w' = f w in iterate' (k - 1 :: Int) f w'

geoCx, geoCy, geoR :: Float
geoCx = 300
geoCy = 400
geoR = 235

mouseTo :: Env -> P2
mouseTo env = let (mx, my) = mousePos env in (realToFrac ((mx - geoCx) / geoR), realToFrac ((my - geoCy) / geoR))

tick :: P2 -> World -> World                  -- 50 ms 進める
tick mouse w
  | wRest w > 0 = let r = wRest w - stepSec in if r <= 0 then newTrial w else w { wRest = r }
  | otherwise = case [ k | k <- [0 .. 7], let (sx, sy) = spotAt k, hypot (px - sx) (py - sy) < spotR ] of
      (k : _) -> if k == wGoal w then finish True ("reached the target (" ++ fmtN (wTm w1) 1 ++ " s)") w1 else finish False "reached another target" w1
      [] | wTm w1 >= limitSec -> finish False "time is up" w1
         | otherwise -> w1
  where
    want@(vx, vy) = wish (wPos w) (if wAuto w then spotAt (wGoal w) else mouse)
    (cnt, rng) = runSeed (wRng w) (cellCounts (wCells w) vx vy stepSec)
    dec@(dx, dy) = decode (wLinear w) (wCells w) (wCal w) cnt
    !px = clampv (fst (wPos w) + dx * speed * stepSec) (-1.05) 1.05
    !py = clampv (snd (wPos w) + dy * speed * stepSec) (-1.05) 1.05
    w1 = w { wInt = want, wDec = dec, wCnt = cnt, wRng = rng, wPos = (px, py), wTrail = (px, py) : wTrail w, wTm = wTm w + stepSec }

finish :: Bool -> String -> World -> World
finish ok msg w = w { wTries = wTries w + 1, wSum = wSum w + wTm w, wHits = wHits w + fromEnum ok, wMsg = msg, wGood = ok, wRest = restSec }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Move a cursor with a population of neurons: decode velocity from spikes (model)"
      ("M: " ++ (if wAuto w then "automatic (intention = the target)" else "intention = the mouse") ++ "   up/down: cells (" ++ show m ++ ")   D: decoder (" ++ (if wLinear w then "linear regression" else "population vector") ++ ")   N: other cells   R: reset   S: save")
  -- 左：カーソルと 8 つのまと
  , Color (col panelC) (circleAt geoCx geoCy (geoR * 2.12)), Color (col lineC) (ringAt geoCx geoCy (geoR * 2.12) 1)
  , Pictures [ Color (col (if on then mageC else dimC)) (ringAt sx sy (2 * d2f spotR * geoR) (if on then 4 else 1.5)) | k <- [0 .. 7], let on = k == wGoal w, let (sx, sy) = toPx (spotAt k) ]
  , Color (colA 150 mintC) (polyline 2 (map toPx (wTrail w)))
  , Color (col mintC) (circleAt x y 18)
  , Color (col mageC) (arrowLine 3 11 (x, y) (x + 80 * d2f (fst (wInt w)), y + 80 * d2f (snd (wInt w))))
  , Color (col mintC) (arrowLine 3 11 (x, y) (x + 80 * d2f (fst (wDec w)), y + 80 * d2f (snd (wDec w))))
  , let (mx, my) = mousePos env in if not (wAuto w) && dist2 (mx, my) (geoCx, geoCy) < 1.3 * geoR then Color (col mageC) (ringAt mx my 14 1.5) else Blank
  , legend 40 676 [(mageC, "wanted velocity (only the cells \"know\" it)"), (mintC, "velocity decoded from spikes -> moves the cursor")]
  , note (wMsg w) 40 740 (if wGood w then okC else ambrC)
  -- 右上：細胞ごとの好みの向きと、いまの発火の数
  , note "preferred directions, firing" px 116 inkC, Color (col lineC) (ringAt cx cy (2 * bigR) 1)
  , Pictures [ Pictures [ Color (col (if l >= 0 then skyC else lineC)) (lineW (if m > 40 then 1.5 else 3) (cx, cy) (cx + l * ca, cy + l * sa)), Color (col skyC) (circleAt (cx + bigR * ca) (cy + bigR * sa) (if m > 40 then 4 else 7)) ]
             | (c, s) <- zip (wCells w) (U.toList (wSee w)), let l = 42 * d2f (clampv ((s / stepSec - fBase) / fMod) (-2) 2), let ca = d2f (cCos c), let sa = d2f (cSin c) ]
  , note "dot: preferred, line: change (smoothed)" (px - 40) 412 dimC
  -- 右上 2：発火の数の棒
  , note "spikes of each cell in 50 ms" bx 116 inkC, panelBox bx 130 bw 250
  , Pictures [ Color (col skyC) (rectTL (bx + i2f i * cw + cw * 0.1) (378 - h) (cw * 0.8) h) | (i, s) <- zip [0 ..] (U.toList (wSee w)), let h = d2f (min 240 (s * 60)) ]
  , note "one cell is almost random," (bx + 30) 402 dimC, note "a bundle shows a direction" (bx + 30) 420 dimC
  -- 右下：細胞の数と誤差
  , plotAxes g "number of cells" "error of one decode / speed" [] [0, 0.5, 1, 1.5, 2]
  , Pictures [ sayC (show c) (gX g i) (gy g + gh g + 20) 14 (col dimC) | (i, c) <- zip [0 ..] counts ]
  , curveXY g ambrC 2.5 [ (i, min 2 a) | (i, (a, _)) <- zip [0 ..] errCurve ], curveXY g mintC 2.5 [ (i, min 2 b) | (i, (_, b)) <- zip [0 ..] errCurve ]
  , vLine g (col inkC) 1 (headOr 0 [ i | (i, c) <- zip [0 ..] counts, c == m ])
  , legend 680 716 [(ambrC, "population vector"), (mintC, "linear regression")]
  -- 右下：成績
  , noteS 15 "task with 8 targets" tx 480 inkC
  , note ("reached " ++ show (wHits w) ++ " / " ++ show (wTries w) ++ (if wTries w > 0 then " (" ++ fmtN (100 * p) 0 ++ " %)" else "")) tx 508 inkC
  , note ("mean time " ++ (if wTries w > 0 then fmtN sec 1 ++ " s (with the rest)" else "-")) tx 534 dimC
  , noteS 15 ("rate " ++ (if wTries w >= 5 then fmtN (itrPerMin 8 p sec) 1 ++ " bit/min" else "- (after 5 tries)")) tx 564 mintC
  , notes tx 594 19 dimC ["first target reached = chosen;", "time up (" ++ showNum limitSec ++ " s) = wrong.", "Synthetic spikes: far easier", "than real recordings"]
  , drawSelfTest env selfTest ]
  where
    m = wM w
    toPx (a, b) = (geoCx + d2f a * geoR, geoCy + d2f b * geoR)
    (x, y) = toPx (wPos w)
    px = 620
    cx = px + 130
    cy = 262
    bigR = 118
    bx = 940
    bw = envW env - bx - 50
    cw = bw / i2f (max 1 m)
    g = graph 670 470 250 190 0 (i2d (length counts - 1)) 0 2
    tx = 960
    p = if wTries w > 0 then i2d (wHits w) / i2d (wTries w) else 0
    sec = if wTries w > 0 then wSum w / i2d (wTries w) + restSec else 0

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just KU -> pure (rebuild w { wM = headOr 128 [ c | c <- counts, c > wM w ] })
  Just KD -> pure (rebuild w { wM = lastOr 4 [ c | c <- counts, c < wM w ] })
  Just (KC 'd') -> pure (again w { wLinear = not (wLinear w) })
  Just (KC 'm') -> pure (again w { wAuto = not (wAuto w) })
  Just (KC 'n') -> pure (rebuild w { wSeed = wSeed w + 1 })
  Just (KC 'r') -> pure world0
  Just (KC 's') -> saveSvg "cursor_from_neurons" env (draw env w) >> pure w
  _ -> pure w
  where again v = newTrial v { wHits = 0, wTries = 0, wSum = 0 }

-- ---------- やってみよう ----------
-- 1. ↓ で細胞を 4 個にすると、カーソルはどう動く？ ↑ で 128 個にすると？
-- 2. D で集団ベクトルに変えると、曲がったくせのある道になることがある。好みの向きがかたよった組（N で変わる）でためそう
-- 3. M でマウスにして、わざとねらいの少し横を意図してみよう。くせを自分で直せる？（輪が閉じている効果）
-- 4. ★ speed を 3 にすると、速くなるかわりに何が起きる？

-- ---- 自己テスト（合成した信号だけを使う）
selfTest :: [(String, Bool)]
selfTest =
  [ ("64 個の線形の復号（200 回の平均）は、一定の意図の速度を 15 % 以内で当てる（誤差 " ++ fmtN (100 * rel) 1 ++ " %）", rel < 0.15)
  , ("細胞を 8 → 64 個にすると、1 回の誤差は 0.6 倍より小さくなる（" ++ fmtN e8 2 ++ " → " ++ fmtN e64 2 ++ "）", e64 < 0.6 * e8)
  , ("好みの向きが等間隔で、ノイズがなければ、集団ベクトルは意図の速度とぴったり一致", near (fst pv) 0.5 1e-9 && near (snd pv) (-0.2) 1e-9)
  , ("好みの向きがばらばらの 16 個の「くせ」（ノイズを平均で消した誤差）：線形回帰（" ++ fmtN le 2 ++ "）は集団ベクトル（" ++ fmtN pe 2 ++ "）の半分より小さい", le < 0.5 * pe && le > 0)
  , ("ポアソン乱数の平均（" ++ fmtN pm 2 ++ "）と分散（" ++ fmtN pq 2 ++ "）は、どちらも 1.4（±0.1）", near pm 1.4 0.1 && near pq 1.4 0.1)
  , ("意図の速度：遠いと速さ 1、近づくと遅くなる", near (fst (wish (0, 0) (0.8, 0))) 1 1e-12 && near (fst slow) 0.03 1e-9 && snd slow == 0)
  , ("同じ種なら同じ細胞と発火（1e-6 に丸めたハッシュが一致）、ちがう種ならちがう", mk 5 == mk 5 && mk 5 /= mk 6) ]
  where
    decoded = withSeed 51 $ do
      cs <- cellsNew 64
      cal <- calibrate cs stepSec 400
      timesR 200 (fmap (\c -> linDecode cal c stepSec) (cellCounts cs 0.6 0.3 stepSec))
    rel = hypot (meanOf (map fst decoded) - 0.6) (meanOf (map snd decoded) - 0.3) / hypot 0.6 0.3
    e8 = decodeError 52 8 True
    e64 = decodeError 52 64 True
    still cs vx vy = U.fromList [ cellHz c vx vy * stepSec | c <- cs ]   -- ノイズのない「平均の発火の数」
    circleCells = [ mkCell (2 * pi * i2d i / 16) 1 | i <- [0 .. 15 :: Int] ]
    pv = popVector circleCells (still circleCells 0.5 (-0.2)) stepSec
    biases = concat (withSeed 53 (timesR 8 (do
      cs <- cellsNew 16
      cal <- calibrate cs stepSec 1000
      pure [ (miss (popVector cs av stepSec), miss (linDecode cal av stepSec)) | k <- [0 .. 7 :: Int], let ux = 0.8 * cos (pi * i2d k / 4), let uy = 0.8 * sin (pi * i2d k / 4), let av = still cs ux uy, let miss (a, b) = hypot (a - ux) (b - uy) ])))
    pe = sum' (map fst biases) / 51.2
    le = sum' (map snd biases) / 51.2
    ps = U.fromList (withSeed 54 (timesR 20000 (poisson 1.4)))
    pm = meanV ps
    pq = meanV (U.map sq ps) - pm * pm
    slow = wish (0.79, 0) (0.8, 0)
    mk s = intHash (withSeed s (do { cs <- cellsNew 8; o <- cellCounts cs 0.5 0 0.5; pure [o, U.fromList (map cTh cs)] }))

-- ==================================================
-- ここから下は「脳と機械をつなぐ道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（夜明けの実験室：青みがかった黒、ミントとやわらかいマゼンタ、オフホワイトの文字）
type Vec = U.Vector Double                    -- 信号や数の列

type RGB = (Float, Float, Float)

bgC :: RGB
bgC = (11, 17, 28)                            -- 背景（夜明け前の青みがかった黒）

inkC :: RGB
inkC = (240, 236, 226)                        -- 文字（オフホワイト）

mintC :: RGB
mintC = (122, 226, 190)

mageC :: RGB
mageC = (232, 138, 196)

ambrC :: RGB
ambrC = (246, 200, 110)

skyC :: RGB
skyC = (120, 180, 246)

okC :: RGB
okC = (122, 226, 150)

badC :: RGB
badC = (255, 116, 116)

dimC :: RGB
dimC = (150, 168, 186)

panelC :: RGB
panelC = (20, 30, 46)

lineC :: RGB
lineC = (52, 72, 96)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- はさむ（NaN なら a に戻す）
clampv :: Double -> Double -> Double -> Double
clampv v a b = if isNaN v then a else if v < a then a else if v > b then b else v

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

d2f :: Double -> Float                        -- 描くときの Float（NaN・∞ は 0）
d2f v = if isFin v then realToFrac v else 0

i2d :: Int -> Double
i2d = fromIntegral

i2f :: Int -> Float
i2f = fromIntegral

floorI :: Double -> Int
floorI v = floor (clampv v (-1e15) 1e15)

-- JavaScript の Math.round（.5 は大きいほうへ）
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else foldl' (+) 0 xs / i2d (length xs)

meanV :: U.Vector Double -> Double
meanV v = if U.null v then 0 else U.sum v / i2d (U.length v)

-- いちばん大きい値の番号（同点なら小さい番号）
argMaxV :: U.Vector Double -> Int
argMaxV v = if U.null v then 0 else U.maxIndexBy (\a b -> if a < b then LT else GT) v

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

-- 配列の i 番目（なければ 0）
ix :: U.Vector Double -> Int -> Double
ix v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

lastOr :: a -> [a] -> a
lastOr d xs = if null xs then d else last xs

-- 数を書く（小数 d 桁。"-0.00" は "0.00" に）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "-" else "") ++ (if d > 0 then ip ++ "." ++ fp else ip)
  where
    n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer
    ds = show n
    padded = replicate (d + 1 - length ds) '0' ++ ds
    (ip, fp) = splitAt (length padded - d) padded

-- 有効数字 k 桁の整数 n と 10 の指数 e（|v| ≈ n × 10^(e − k + 1)）
digitsOf :: Int -> Double -> (Integer, Int)
digitsOf k v
  | n1 >= top = (n1 `div` 10, e1 + 1)
  | otherwise = (n1, e1)
  where
    a = toRational (abs v)
    top = 10 ^ k :: Integer
    pick e = (floor (a / (10 ^^ (e - k + 1)) + 1 / 2) :: Integer, e)
    e0 = floor (logBase 10 (abs v)) :: Int
    (n1, e1) = case pick e0 of
      (n, e) | n >= top -> pick (e + 1)
             | n < top `div` 10 -> pick (e - 1)
             | otherwise -> (n, e)

-- 有効数字 k 桁に丸めた数（JavaScript の +v.toPrecision(k)）
roundPrec :: Int -> Double -> Double
roundPrec k v
  | not (isFin v) || v == 0 = 0
  | otherwise = let (n, e) = digitsOf k v in signum v * fromRational (fromIntegral n * 10 ^^ (e - k + 1))

-- いちばん短い 10 進数で書く（JavaScript の String(v)）
showNum :: Double -> String
showNum v
  | not (isFin v) = fmtN v 0
  | v == 0 = "0"
  | v < 0 = '-' : showNum (negate v)
  | e >= k && e <= 21 = ds ++ replicate (e - k) '0'
  | e > 0 && e <= 21 = take e ds ++ "." ++ drop e ds
  | e > -6 && e <= 0 = "0." ++ replicate (negate e) '0' ++ ds
  | otherwise = take 1 ds ++ (if k > 1 then "." ++ drop 1 ds else "") ++ "e" ++ (if e > 0 then "+" else "-") ++ show (abs (e - 1))
  where
    (ds0, e) = floatToDigits 10 v
    ds = concatMap show ds0
    k = length ds

sq :: Double -> Double
sq v = v * v

sum' :: [Double] -> Double                    -- 前から順に足す
sum' = foldl' (+) 0

-- ---- 種つきの乱数（mulberry32。同じ種なら毎回同じ列 → 同じ信号・同じ雑音をくり返せる。p5.js 版と同じ列）
-- 状態は 32 ビットの数で、1 回引くごとに決まった数 rngStep だけ進む。だから k 回先の値へ直接とべる
rngStep :: Word32
rngStep = 0x6d2b79f5

seedOf :: Int -> Word32                       -- 種 s → はじめの状態（0 なら 1）
seedOf s = let w = fromIntegral s in if w == 0 then 1 else w

uniAt :: Word32 -> Int -> Double              -- 状態 s から k 番目（0 から数える）の 0〜1 の一様乱数
uniAt s k =
  let a = s + rngStep * fromIntegral (k + 1)
      t1 = (a `xor` (a `shiftR` 15)) * (a .|. 1)
      t2 = t1 `xor` (t1 + (t1 `xor` (t1 `shiftR` 7)) * (t1 .|. 61))
  in fromIntegral (t2 `xor` (t2 `shiftR` 14)) / 4294967296

-- 乱数を順に引く計算（p5.js 版で rnd() を呼ぶ順をそのまま書ける）
newtype R a = R { runR :: Word32 -> (a, Word32) }

instance Functor R where
  fmap f (R g) = R (\s -> case g s of (a, !s') -> (f a, s'))

instance Applicative R where
  pure a = R (\s -> (a, s))
  R f <*> R g = R (\s -> case f s of (h, !s1) -> case g s1 of (a, !s2) -> (h a, s2))

instance Monad R where
  R g >>= k = R (\s -> case g s of (a, !s1) -> runR (k a) s1)

withSeed :: Int -> R a -> a                   -- 種 s から始めて結果だけ
withSeed s m = fst (runR m (seedOf s))

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\s -> (uniAt s 0, s + rngStep))

rndRange :: Double -> Double -> R Double      -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd

rndInt :: Int -> R Int                        -- 0〜n−1 の整数
rndInt n = fmap (\u -> min (n - 1) (floorI (u * i2d n))) rnd

timesR :: Int -> R a -> R [a]                 -- n 回くり返して結果を順に集める
timesR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else m >>= \x -> x `seq` go (k - 1) (x : acc)

runSeed :: Word32 -> R a -> (a, Word32)       -- 状態 s から続けて引き、結果と次の状態
runSeed s m = runR m s

-- ---- 統計の小さな道具
vecDot :: Vec -> Vec -> Double
vecDot a b = U.foldl' (+) 0 (U.zipWith (*) a b)

-- ---- 小さな線形代数（行列は「行の列」のリスト）
type Mat = [Vec]

matT :: Mat -> Mat
matT a = [ U.fromList [ ix r j | r <- a ] | j <- [0 .. maximum (0 : map U.length a) - 1] ]

-- a·x = b を解く（ガウスの消去法、部分ピボット選択）。解けないときは Nothing
solveLin :: Mat -> Vec -> Maybe Vec
solveLin a0 v0 = down 0 (zipWith U.snoc a0 (U.toList v0)) []
  where
    n = length a0
    down c rows done
      | c >= n = Just (up (n - 1) done U.empty)
      | otherwise = case pick c rows of
          Just (p, rest) | abs (ix p c) > 1e-300 -> down (c + 1) [ let f = ix r c / ix p c in if f == 0 then r else U.imap (\k v -> if k >= c then v - f * ix p k else v) r | r <- rest ] (p : done)
          _ -> Nothing
    -- c 列目がいちばん大きい行をえらび、のこりの行と分ける（いちばん上の行と入れかえる）
    pick _ [] = Nothing
    pick c rows@(r0 : rs) =
      let k = argMaxV (U.fromList [ abs (ix r c) | r <- rows ])
          p = at' rows k r0
      in Just (p, if k == 0 then rs else [ if i == k then r0 else r | (i, r) <- zip [1 ..] rs ])
    -- 下の行から順に代入（xs は r+1 番目から後ろの答え）
    up _ [] xs = xs
    up r (p : ps) xs = up (r - 1) ps (U.cons ((ix p n - U.sum (U.imap (\k x -> ix p (r + 1 + k) * x) xs)) / ix p r) xs)

-- 対称行列の固有値と固有ベクトル（ヤコビ法）。固有値は大きい順
symEig :: Mat -> [(Double, Vec)]
symEig a0 = sortBy (\p q -> compare (fst q) (fst p)) [ (af U.! (i * n + i), U.generate n (\r -> vf U.! (r * n + i))) | i <- [0 .. n - 1] ]
  where
    n = length a0
    (af, vf) = runST $ do
      a <- U.thaw (U.concat a0)
      v <- U.thaw (U.generate (n * n) (\k -> if k `div` n == k `mod` n then 1 else 0))
      let sweep k = when (k > 0) $ do
            m <- U.freeze a
            let off = sum' [ sq (m U.! (i * n + j)) | i <- [0 .. n - 1], j <- [i + 1 .. n - 1] ]
            when (off >= 1e-26) $ do
              forM_ [ (p, q) | p <- [0 .. n - 1], q <- [p + 1 .. n - 1] ] (turn a v)
              sweep (k - 1 :: Int)
      sweep 60
      (,) <$> U.freeze a <*> U.freeze v
    -- p 番目と q 番目の軸の面の中で回して、a[p][q] を 0 にする
    turn :: M.STVector s Double -> M.STVector s Double -> (Int, Int) -> ST s ()
    turn a v (p, q) = do
      pq <- M.read a (p * n + q)
      when (abs pq >= 1e-300) $ do
        pp <- M.read a (p * n + p)
        qq <- M.read a (q * n + q)
        let th = (qq - pp) / (2 * pq)
            t = (if th >= 0 then 1 else -1) / (abs th + sqrt (th * th + 1))
            c = 1 / sqrt (t * t + 1)
            s = t * c
            rot m i j = do
              x <- M.read m i
              y <- M.read m j
              M.write m i (c * x - s * y)
              M.write m j (s * x + c * y)
        forM_ [0 .. n - 1] (\k -> rot a (k * n + p) (k * n + q))
        forM_ [0 .. n - 1] (\k -> rot a (p * n + k) (q * n + k))
        forM_ [0 .. n - 1] (\k -> rot v (k * n + p) (k * n + q))
matInv :: Mat -> Mat                          -- 逆行列（1 列ずつ連立方程式を解く）
matInv a = matT [ orZero n (solveLin a (U.generate n (\i -> if i == j then 1 else 0))) | j <- [0 .. n - 1] ]
  where n = length a

orZero :: Int -> Maybe Vec -> Vec             -- 解けなかったら 0 の列
orZero n = maybe (U.replicate n 0) id

mat2 :: Double -> Double -> Double -> Double -> Mat   -- 2 × 2 の行列
mat2 a b c d = [U.fromList [a, b], U.fromList [c, d]]

mAt :: Mat -> Int -> Int -> Double            -- i 行 j 列
mAt m i j = ix (at' m i U.empty) j

-- Σ s·v（長さ n の列を、何倍かして足す）
sumScaled :: Int -> [(Double, Vec)] -> Vec
sumScaled n = foldl' (\acc (s, v) -> U.zipWith (\p q -> p + s * q) acc v) (U.replicate n 0)

-- 線形回帰：ys の各列 ≈ xs·w（リッジ lam つき正規方程式）。返り値は [出力の番号][入力の番号]
fitLinear :: [Vec] -> [Vec] -> Double -> Mat
fitLinear xs ys lam = [ orZero n (solveLin a (U.fromList [ ix r k | r <- b ])) | k <- [0 .. m - 1] ]
  where
    n = U.length (headOr U.empty xs)
    m = U.length (headOr U.empty ys)
    a = [ U.imap (\j v -> if i == j then v + lam else v) (sumScaled n [ (ix x i, x) | x <- xs ]) | i <- [0 .. n - 1] ]
    b = [ sumScaled m [ (ix x i, y) | (x, y) <- zip xs ys ] | i <- [0 .. n - 1] ]

-- ---- 情報転送率（ウォルポーの式）：N 個から 1 つを選ぶとき、正答率 P の 1 回の選択が運ぶ情報 [ビット]
-- B = log2 N + P·log2 P + (1 − P)·log2((1 − P)/(N − 1))　（どの選択肢も同じ確率で選ばれ、まちがいも残りに均等、という仮定）
itrBits :: Int -> Double -> Double
itrBits n p
  | n < 2 || not (p > 1 / i2d n) = 0          -- でたらめ（P = 1/N）以下は 0 とみなす（式そのものは、P が 1/N より下がるとまた増える）
  | p >= 1 = log2 (i2d n)                     -- 0·log 0 = 0 とみなす
  | otherwise = log2 (i2d n) + p * log2 p + (1 - p) * log2 ((1 - p) / (i2d n - 1))

log2 :: Double -> Double
log2 v = log v / log 2

itrPerMin :: Int -> Double -> Double -> Double   -- 1 回に sec 秒かかるときの [ビット/分]
itrPerMin n p sec = if sec > 0 then itrBits n p * 60 / sec else 0

-- ---- 向きの好みをもつ細胞の集団（模型）：発火率 = 基準 + 深さ × |v| × cos(動きの向き − 好みの向き)、発火の数はポアソン分布
fBase, fMod :: Double                         -- 基準の発火率と、向きによる変化の大きさ [スパイク/秒]（|v| = 1 のとき）
fBase = 20
fMod = 16

-- ポアソン乱数（クヌースの方法。lam が大きいときは半分ずつに分ける）
poisson :: Double -> R Double
poisson lam = R (poissonW lam)

poissonW :: Double -> Word32 -> (Double, Word32)
poissonW lam s0
  | not (lam > 0) = (0, s0)
  | lam > 30 = let (a, !s1) = poissonW (lam / 2) s0
                   (b, !s2) = poissonW (lam / 2) s1
                   !c = a + b
               in (c, s2)
  | otherwise = go 0 (uniAt s0 0) (s0 + rngStep)
  where
    l = exp (negate lam)
    go !k !p !s = if p > l then go (k + 1) (p * uniAt s 0) (s + rngStep) else (k, s)

data Cell = Cell { cTh, cGn, cCos, cSin :: !Double }   -- 好みの向き θ、個性（変化の大きさの倍率）、cos θ と sin θ

mkCell :: Double -> Double -> Cell
mkCell th gn = Cell th gn (cos th) (sin th)

cellsNew :: Int -> R [Cell]
cellsNew m = timesR m (do { u <- rnd; g <- rndRange 0.7 1.3; pure (mkCell (2 * pi * u) g) })

cellHz :: Cell -> Double -> Double -> Double  -- 速度 (vx, vy) のときの発火率
cellHz c vx vy = max 0 (fBase + fMod * cGn c * (vx * cCos c + vy * cSin c))

-- dt 秒のあいだの発火の数（細胞の順に引く）
cellCounts :: [Cell] -> Double -> Double -> Double -> R Vec
cellCounts cs vx vy dt = R (go cs [])
  where go rest acc !s = case rest of
          [] -> let !v = U.fromList (reverse acc) in (v, s)
          (c : more) -> let (!k, !s') = poissonW (cellHz c vx vy * dt) s in go more (k : acc) s'

normRates :: Double -> Vec -> Vec             -- 発火の数 → 基準からのずれ（だいたい −1〜1）
normRates dt = U.map (\c -> (c / dt - fBase) / fMod)

-- 較正の結果：速度の重み（横とたて）、細胞ごとの切片、復号した速度の誤差の共分散（2 × 2）
data Cal = Cal { kWx, kWy, kC0 :: !Vec, kCv :: !Mat }

-- 較正：いろいろな向きと速さの「意図」を見せて、細胞ごとに ずれ ≈ c1·vx + c2·vy + c0 を回帰 → 逆向きに解いて速度の重みを作る
calibrate :: [Cell] -> Double -> Int -> R Cal
calibrate cs dt nTrial = do
  pairs <- timesR nTrial $ do
    a <- fmap (\u -> 2 * pi * u) rnd
    s <- fmap sqrt rnd
    let vx = s * cos a
        vy = s * sin a
    cnt <- cellCounts cs vx vy dt
    pure (U.fromList [vx, vy, 1], normRates dt cnt)
  let xs = map fst pairs
      ys = map snd pairs
      m = length cs
      c = matT (fitLinear xs ys 1e-6)         -- c の 3 行 = c1, c2, c0（細胞ごと）
      row k = at' c k (U.replicate m 0)
      guess x = U.zipWith3 (\p q r -> p * ix x 0 + q * ix x 1 + r * ix x 2) (row 0) (row 1) (row 2)
      rv = foldl' (\acc (x, y) -> U.zipWith3 (\t p q -> t + sq (p - q) / i2d nTrial) acc y (guess x)) (U.replicate m 0) pairs   -- 細胞ごとのばらつき
      rv' = U.map (max 1e-6) rv
      j p q = (if p == q then 1e-9 else 0) + U.sum (U.zipWith3 (\a b r -> a * b / r) (row p) (row q) rv')
      cv = matInv (mat2 (j 0 0) (j 0 1) (j 1 0) (j 1 1))
      w p = U.zipWith3 (\a b r -> (mAt cv p 0 * a + mAt cv p 1 * b) / r) (row 0) (row 1) rv'   -- W = (CᵀR⁻¹C)⁻¹CᵀR⁻¹
  pure (Cal (w 0) (w 1) (row 2) cv)

linDecode :: Cal -> Vec -> Double -> (Double, Double)   -- 発火の数 → 速度（線形回帰を逆向きに解いたもの）
linDecode cal cnt dt = (vecDot (kWx cal) r, vecDot (kWy cal) r)
  where r = U.zipWith (-) (normRates dt cnt) (kC0 cal)

-- 集団ベクトル：好みの向きの矢印を、基準からのずれで重みづけして足す（2/M 倍で大きさをそろえる）
popVector :: [Cell] -> Vec -> Double -> (Double, Double)
popVector cs cnt dt = (2 * go cCos / m, 2 * go cSin / m)
  where
    m = i2d (max 1 (length cs))
    rs = U.toList (normRates dt cnt)
    go f = sum' (zipWith (\c r -> r * f c) cs rs)

-- ---- 値を 1e-6 に丸めた整数の列のハッシュ（FNV-1a 32 ビット）。同じ中身なら同じ数
intHash :: [U.Vector Double] -> Word32
intHash = foldl' (U.foldl' byte4) 0x811c9dc5
  where byte4 h v = let q = fromIntegral (fromIntegral (jsRound (v * 1e6)) :: Int32) :: Word32
                    in foldl' (\g k -> (g `xor` ((q `shiftR` (8 * k)) .&. 255)) * 16777619) h [0 .. 3]

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

graph :: Float -> Float -> Float -> Float -> Double -> Double -> Double -> Double -> G
graph = G

unitPos :: Double -> Double -> Double -> Float
unitPos v a b = d2f (clampv ((v - a) / (b - a)) (-0.02) 1.02)

gX, gY :: G -> Double -> Float
gX g v = gx g + unitPos v (gx0 g) (gx1 g) * gw g
gY g v = gy g + gh g - unitPos v (gy0 g) (gy1 g) * gh g

-- 枠・目もりの線・数字・軸の名前（単位つき）
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures [plotPanel g xt yt, plotNames g xl yl xt yt]

plotPanel :: G -> [Double] -> [Double] -> Picture
plotPanel g xt yt = Pictures
  [ Color (col panelC) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Pictures [ vLine g (colA 130 lineC) 1 v | v <- xt ]
  , Pictures [ hLine g (colA 130 lineC) 1 v | v <- yt ]
  , Color (col lineC) (frameTL 1 (gx g) (gy g) (gw g) (gh g)) ]

plotNames :: G -> String -> String -> [Double] -> [Double] -> Picture
plotNames g xl yl xt yt = Pictures
  [ Pictures [ sayC (tick v) (gX g v) (gy g + gh g + 20) 14 (col dimC) | v <- xt ]
  , Pictures [ sayR (tick v) (gx g - 6) (gY g v + 5) 14 (col dimC) | v <- yt ]
  , sayR xl (gx g + gw g) (gy g + gh g + 37) 14 (col inkC)
  , say yl (gx g) (gy g - 8) 14 (col inkC) ]
  where tick = showNum . roundPrec 4

-- 値 v の位置に、枠いっぱいのたて線・横線
vLine, hLine :: G -> Color -> Float -> Double -> Picture
vLine g c sw v = Color c (lineW sw (gX g v, gy g) (gX g v, gy g + gh g))
hLine g c sw v = Color c (lineW sw (gx g, gY g v) (gx g + gw g, gY g v))

-- 折れ線。gloss の Line は細いので、太さ w のかわりに少しずつずらして重ねる（線分ごとに四角を作るより軽い）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> Pictures [ Translate dx dy (Line pts) | (dx, dy) <- shifts ]
  _ -> Blank
  where shifts | w <= 1.2 = [(0, 0)]
               | w <= 1.7 = [(0, 0), (0.4, 0.6)]
               | otherwise = [(-0.5, -0.5), (0.5, -0.5), (0.5, 0.5), (-0.5, 0.5)]

-- (横の値, たての値) の列を折れ線に
curveXY :: G -> RGB -> Float -> [(Double, Double)] -> Picture
curveXY g c sw ps = Color (col c) (polyline sw [ (gX g x, gY g y) | (x, y) <- ps, isFin y ])

legend :: Float -> Float -> [(RGB, String)] -> Picture   -- 凡例：[(色, 名前)]
legend x y items = Pictures
  [ Pictures [Color (col c) (lineW 3 (x, yy) (x + 18, yy)), say s (x + 26) (yy + 5) 14 (col inkC)]
  | (k, (c, s)) <- zip [0 ..] items, let yy = y + 20 * i2f k ]

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env ps = Translate (negate (envW env) / 2) (envH env / 2) (Scale 1 (-1) (Pictures (Color (col bgC) (rectTL 0 0 (envW env) (envH env)) : ps)))

-- 押されたキー（文字は小文字にそろえる。スペースは ' '）
data K = KC Char | KU | KD | KL | KR deriving Eq

keyOf :: Event -> Maybe K
keyOf ev = case ev of
  EventKey (Char c) Down _ _ -> Just (KC (if c >= 'A' && c <= 'Z' then toEnum (fromEnum c + 32) else c))
  EventKey (SpecialKey k) Down _ _ -> case k of
    KeySpace -> Just (KC ' ')
    KeyUp -> Just KU
    KeyDown -> Just KD
    KeyLeft -> Just KL
    KeyRight -> Just KR
    _ -> Nothing
  _ -> Nothing

-- 画面の文字は ASCII だけ
asciiText :: String -> String
asciiText = concatMap (\c -> case c of { '∞' -> "inf"; '−' -> "-"; 'µ' -> "u"; '°' -> " deg"; _ -> [c] })

-- 左下が (x, y) の文字（y は文字の下の線）。中央揃えと右揃え
say, sayC, sayR :: String -> Float -> Float -> Float -> Color -> Picture
say s x y size c = Translate x y (Scale 1 (-1) (label 0 0 size c (asciiText s)))
sayC s x y size c = say s (x - textW s size / 2) y size c
sayR s x y size c = say s (x - textW s size) y size c

textW :: String -> Float -> Float             -- 文字の幅（だいたい）
textW s size = i2f (length (asciiText s)) * size * 0.72

note :: String -> Float -> Float -> RGB -> Picture          -- 説明の文字（大きさ 14）
note s x y c = say s x y 14 (col c)

noteS :: Float -> String -> Float -> Float -> RGB -> Picture -- 大きさ sz の文字
noteS sz s x y c = say s x y sz (col c)

notes :: Float -> Float -> Float -> RGB -> [String] -> Picture -- 何行かの説明（行の間隔 lead）
notes x y lead c ls = Pictures [ note s x (y + lead * i2f i) c | (i, s) <- zip [0 ..] ls ]

-- 左上の見出しと操作の説明（幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [say t 30 36 20 (col inkC), notes 30 60 18 dimC (wrapText (envW env - 60) s)]

-- 3 つの空白で区切った項目ごとに折り返す（項目の途中では切らない）
wrapText :: Float -> String -> [String]
wrapText w = go "" . items
  where
    items s = case s of
      "" -> []
      _ -> let (a, rest) = cut s in a : items rest
    cut s = case s of
      (' ' : ' ' : ' ' : rest) -> ("", dropWhile (== ' ') rest)
      (c : rest) -> let (a, r) = cut rest in (c : a, r)
      [] -> ("", "")
    go cur [] = [cur | not (null cur)]
    go cur (it : its)
      | null cur = go it its
      | textW (cur ++ "    " ++ it) 14 <= w = go (cur ++ "    " ++ it) its
      | otherwise = cur : go it its

circleAt :: Float -> Float -> Float -> Picture -- 中心 (x, y)、直径 d の円
circleAt x y d = Translate x y (disc (max 0 d / 2))

ringAt :: Float -> Float -> Float -> Float -> Picture   -- 直径 d、太さ wt の輪
ringAt x y d wt = Translate x y (ring (max 0 d / 2) wt)

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Pictures [Color (col panelC) (rectTL x y w h), Color (col lineC) (frameTL 1 x y w h)]

-- 矢印（太さ sw、先の大きさ hs）
arrowLine :: Float -> Float -> (Float, Float) -> (Float, Float) -> Picture
arrowLine sw hs (x1, y1) (x2, y2)
  | not (l > 0.5) = Blank
  | otherwise = Pictures [ lineW sw (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
                         , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ]
  where
    l = dist2 (x1, y1) (x2, y2)
    ux = (x2 - x1) / l
    uy = (y2 - y1) / l

mousePos :: Env -> (Float, Float)             -- p5.js の mouseX, mouseY
mousePos env = let (mx, my) = envMouse env in (mx + envW env / 2, envH env / 2 - my)
-- 押せる場所・えらばれているものの箱（文字は中央）
button3 :: Float -> Float -> Float -> Float -> String -> Bool -> Picture
button3 x y w h s on = Pictures
  [ Color (col panelC) (rectTL x y w h), Color (col (if on then mintC else lineC)) (frameTL (if on then 2.5 else 1) x y w h)
  , sayC s (x + w / 2) (y + h / 2 + 5) 14 (col (if on then inkC else dimC)) ]

-- ---- 自己テストの道具
near :: Double -> Double -> Double -> Bool    -- a と b の差が tol 以内
near a b tol = isFin a && abs (a - b) <= tol

-- 結果を端末に出す（テストモードでは失敗した項目とまとめの 1 行だけ）
printSelfTest :: [(String, Bool)] -> IO ()
printSelfTest rs = do
  hSetEncoding stdout utf8
  quiet <- lookupEnv "ART_TEST"
  forM_ rs $ \(nm, ok) -> when (quiet == Nothing || not ok) (putStrLn ((if ok then "OK    " else "FAIL  ") ++ nm))
  putStrLn (selfTestLine rs)

selfTestLine :: [(String, Bool)] -> String
selfTestLine rs = "Self-test " ++ (if all snd rs then "OK " else "FAIL ") ++ show (length (filter snd rs)) ++ " / " ++ show (length rs)

drawSelfTest :: Env -> [(String, Bool)] -> Picture   -- 右下に小さく
drawSelfTest env rs = say (selfTestLine rs) (envW env - 210) (envH env - 14) 14 (col (if all snd rs then okC else badC))
