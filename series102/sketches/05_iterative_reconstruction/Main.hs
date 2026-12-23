-- ============================================
-- 05 くり返しで解く ─ 断面の 32 × 32 のマスの値を未知数、線 1 本の測定値を方程式 1 本とみなす。
-- カチマルツ法（CT では ART と呼ばれる）：1 本ずつ順番に、「その方程式がちょうど成り立つ」ところまで、線の通ったマスだけを直す。
--   x ← x + (b − a·x) / (a·a) · a　（a = 線が各マスを通る長さ、b = 測定値）
-- 測定に雑音がなければ、1 回直すたびに、本当の答えまでの距離は決して増えない。測定値とのずれは、1 本ごとには増えることもあるが、この例では 1 周ごとに見ると減っていく
-- スペース 止める／進める　↑↓ 速さ　← → 角度の数　N 測定の雑音　R 最初から　S 保存
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sort)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word32, Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

nG, nS :: Int                                 -- マス 32 × 32 = 1024 個の未知数、1 つの角度に 44 本の線
nG = 32
nS = 44

aList05, speed05 :: [Int]
aList05 = [6, 12, 24, 36]                     -- ★ 角度の数の選びかた
speed05 = [1, 5, 20, 60, 200]                 -- 1 コマに使う方程式の数

-- ---- 方程式 1 本：線が通るマスの番号と、その中を通る長さ、長さの 2 乗の合計、線の角度と位置
data LineEq = LineEq { lId :: !(U.Vector Int), lWt :: !Vec, lNN, lTh, lS :: !Double }

-- 線が各マスを通る長さ（格子の線との交点で区切る）。線の上の点 = (s·c − t·q, s·q + t·c)
lineRow :: Int -> Double -> Double -> LineEq
lineRow n th s = LineEq (U.fromList (map fst cells)) wt (U.foldl' (\a v -> a + v * v) 0 wt) th s
  where
    c = cos th
    q = sin th
    h = 2 / i2d n
    ts = sort (concat [ [ (s * c - v) / q | abs q > 1e-9 ] ++ [ (v - s * q) / c | abs c > 1e-9 ] | g <- [0 .. n], let v = -1 + i2d g * h ])
    cells = [ (j * n + i, b - a) | (a, b) <- zip ts (drop 1 ts), b - a >= 1e-9, let t = (a + b) / 2
            , let i = floorI ((s * c - t * q + 1) / h), let j = floorI ((1 - (s * q + t * c)) / h), i >= 0, i < n, j >= 0, j < n ]
    wt = U.fromList (map snd cells)

-- 角度は「となりどうし」が続かないように、とびとびの順番で（収束が速くなる）
buildSys :: Int -> Int -> Int -> V.Vector LineEq
buildSys n nA nRay = V.fromList (forceList
  [ r | k <- [0 .. nA - 1], j <- [0 .. nRay - 1], let r = lineRow n (pi * i2d ((k * hop) `mod` nA) / i2d nA) (((i2d j + 0.5) / i2d nRay) * 2 - 1), lNN r > 1e-12 ])
  where hop = headOr 1 [ h | h <- [max 1 (jsRound (i2d nA * 0.382)) ..], gcd h nA == 1 ]

rowDot :: LineEq -> Vec -> Double
rowDot r x = go 0 0
  where go !m !s | m >= U.length (lId r) = s
                 | otherwise = go (m + 1) (s + U.unsafeIndex x (U.unsafeIndex (lId r) m) * U.unsafeIndex (lWt r) m)

kaczStep :: LineEq -> Double -> Vec -> Vec    -- 方程式 1 本に合わせる
kaczStep r b x = U.modify (\m -> U.zipWithM_ (\i a -> M.unsafeModify m (+ e * a) i) (lId r) (lWt r)) x
  where !e = (b - rowDot r x) / lNN r

residOf :: V.Vector LineEq -> Vec -> Vec -> Double
residOf sys b x = sqrt (V.ifoldl' (\s i r -> let d = rowDot r x - ix b i in s + d * d) 0 sys)

distOf :: Vec -> Vec -> Double
distOf x t = sqrt (U.foldl' (+) 0 (U.zipWith (\a b -> (a - b) * (a - b)) x t))

data World = World
  { wIa, wSp :: !Int, wNoisy, wRun :: !Bool
  , wSys :: !(V.Vector LineEq), wRhs, wX :: !Vec, wAt :: !Int
  , wR0, wD0 :: !Double
  , wHist :: [(Double, Double, Double)]       -- (周, 測定値とのずれ, 本当の断面との差)。新しい順
  , wToy :: [(Double, Double)]                -- 未知数 2 つの例の点。新しい順
  , wPicX, wPicE :: !Picture
  , wWhite :: !Double, wPicT :: !Picture }

true05 :: Vec
true05 = rasterEll headModel nG 4

pTrue05 :: Double -> Picture                  -- 本当の断面の絵（white = 白にする値）
pTrue05 white = grayPic nG nG 0 white true05

restart :: World -> World
restart w = repaint w { wSys = sys, wRhs = rhs, wX = x0, wAt = 0, wR0 = residOf sys rhs x0, wD0 = distOf x0 true05, wHist = [(0, 1, 1)] }
  where
    sys = buildSys nG (at' aList05 (wIa w) 24) nS
    exact = [ rowDot r true05 | r <- V.toList sys ]
    rhs = U.fromList (if wNoisy w then withSeed 505 (mapR (\v -> fmap (\z -> v + 0.01 * z) randn) exact) else exact)
    x0 = U.replicate (nG * nG) 0

repaint :: World -> World
repaint w = w { wPicX = grayPic nG nG 0 0.5 (wX w), wPicE = diffPic nG nG 0.15 (U.zipWith (-) (wX w) true05) }

toy0 :: [(Double, Double)]
toy0 = [(-0.85, 0.75)]

start05 :: World
start05 = restart (World 2 2 False True V.empty U.empty U.empty 0 1 1 [] toy0 Blank Blank 0.5 (pTrue05 0.5))

main :: IO ()
main = runSketch (sketch "102-05 Iterative reconstruction" start05)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure start05
  , skStep  = \env _ w -> pure (advanceToy env (if wRun w && wAt w < 40 * V.length (wSys w) then repaint (go (at' speed05 (wSp w) 20) w) else w))
  , skDraw  = draw
  , skEvent = event }

go :: Int -> World -> World                   -- 方程式を k 本使う。1/8 周ごとに、ずれを記録する
go k w
  | k <= 0 || m == 0 = w
  | otherwise = go (k - 1) w { wX = x, wAt = n, wHist = if n `mod` max 1 (m `div` 8) == 0 then rec' `seq` (rec' : wHist w) else wHist w }
  where
    m = V.length (wSys w)
    i = wAt w `mod` m
    n = wAt w + 1
    !x = maybe (wX w) (\r -> kaczStep r (ix (wRhs w) i) (wX w)) (wSys w V.!? i)
    rec' = let { !a = residOf (wSys w) (wRhs w) x / wR0 w; !b = distOf x true05 / wD0 w; !t = i2d n / i2d m } in (t, a, b)

-- 2 本の線：a·x = b（a は長さ 1）
toy05 :: [(Double, Double, Double)]
toy05 = [(0.6, 0.8, 0.2), (-0.28, 0.96, -0.25)]

toyStep :: Int -> (Double, Double) -> (Double, Double)
toyStep i (x, y) = let (a, b, c) = at' toy05 i (1, 0, 0)
                       q = c - (a * x + b * y)
                   in (x + q * a, y + q * b)

advanceToy :: Env -> World -> World           -- 40 フレームに 1 歩。10 歩目で最初にもどる
advanceToy env w
  | envFrame env `mod` 40 /= 0 = w
  | n > 9 = w { wToy = toy0 }
  | otherwise = w { wToy = toyStep ((n - 1) `mod` 2) (headOr (0, 0) (wToy w)) : wToy w }
  where n = length (wToy w)

-- 保存の前に、絵を作り直す（SVG に入れる画素の記録は、古いものから消えるため）
fresh :: World -> World
fresh w = (repaint w) { wPicT = pTrue05 (wWhite w) }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Solve it step by step: one line = one equation (Kaczmarz method, ART)"
      "space: pause   up/down: speed   left/right: number of angles   N: noise in the measurement   R: restart   S: save"
  , putPic (wPicT w) nG nG (px 0) y0 sz sz
  , putPic (wPicX w) nG nG (px 1) y0 sz sz
  , putPic (wPicE w) nG nG (px 2) y0 sz sz
  , note "true slice (32 x 32 unknowns)" (px 0) (y0 - 10) inkC
  , note "answer so far" (px 1) (y0 - 10) inkC
  , note "answer - truth (+-0.15/cm)" (px 2) (y0 - 10) inkC
  , case wSys w V.!? (wAt w `mod` max 1 m) of
      Nothing -> Blank
      Just r -> let c = d2f (cos (lTh r))
                    s = d2f (sin (lTh r))
                    h = sz / 2 * d2f (sqrt (max 0 (1 - lS r * lS r)))
                    u = d2f (lS r) * sz / 2
                    cx = px 1 + sz / 2
                    cy = y0 + sz / 2
                in Color (col ambC) (lineW 2 (cx + u * c - h * s, cy - u * s - h * c) (cx + u * c + h * s, cy - u * s + h * c))
  , tagNote ("equation " ++ show (wAt w `mod` max 1 m + 1) ++ " / " ++ show m ++ "  round " ++ show (wAt w `div` max 1 m)) (px 1 + 14) (y0 + sz - 14) ambC
  -- 下左：ずれの記録（対数のめもり）
  , plotAxes g "rounds (1 round = every equation once)" "gap, start = 1 (ticks: power of 10)" [0, xm / 2, xm] [-4, -3, -2, -1, 0]
  , curveXY g ambC 2.5 ([ (t, log10 (max 1e-6 a)) | (t, a, _) <- wHist w ])
  , curveXY g iceC 2.5 ([ (t, log10 (max 1e-6 b)) | (t, _, b) <- wHist w ])
  , legend (gx g + 14) (gy g + gh g - 44) [(ambC, "gap to the measurements " ++ fmtN (la * 100) 2 ++ " %"), (iceC, "gap to the true slice " ++ fmtN (lb * 100) 1 ++ " %")]
  -- 下中：未知数 2 つ・方程式 2 本の例え
  , panelBox tx gt tw gb
  , note "2 unknowns: 2 lines" tx (gt - 8) inkC
  , Color (col dimC) (Pictures [ polyline 2 [ toyPos z | q <- map i2d [-30 .. 30 :: Int], let k = q * 0.05, let z@(x, y) = (a * c - b * k, b * c + a * k), abs x < 1, abs y < 1 ] | (a, b, c) <- toy05 ])
  , Color (col ambC) (Pictures (polyline 2 (map toyPos (wToy w)) : [ circleAt x y 6 | (x, y) <- map toyPos (wToy w) ]))
  -- 下右
  , notes ex (gt + 12) 24 inkC ["1024 unknowns", show m ++ " equations", "angles " ++ show (at' aList05 (wIa w) 24) ++ " (left/right)", "noise " ++ (if wNoisy w then "on" else "off") ++ " (N)", show (at' speed05 (wSp w) 20) ++ " per frame (up/down)"]
  , if m < 1024 then notes ex (gt + 138) 18 ambC ["too few equations:", "no unique answer"] else note "more equations" ex (gt + 138) iceC
  , if wNoisy w then notes ex (gt + 178) 18 roseC ["with noise, it ends up", "drawing the noise too"] else Blank
  , drawSelfTest env selfTest ]
  where
    m = V.length (wSys w)
    sz = min 330 (min ((envW env - 180) / 3) (envH env - 440))
    y0 = 128
    px k = 40 + k * (sz + 44)
    gt = y0 + sz + 58
    gb = max 110 (envH env - gt - 90)
    xm = i2d (max 4 (ceilI (i2d (wAt w) / i2d (max 1 m))))
    g = G 80 gt (envW env * 0.44) gb 0 xm (-4) 0.1
    (_, la, lb) = headOr (0, 1, 1) (wHist w)
    tx = gx g + gw g + 70
    tw = min 210 (gb + 20)
    toyPos (x, y) = (tx + d2f ((x + 1) / 2) * tw, gt + gb - d2f ((y + 1) / 2) * gb)
    ex = tx + tw + 30

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just (KC ' ') -> pure w { wRun = not (wRun w) }
  Just KU -> pure w { wSp = min (length speed05 - 1) (wSp w + 1) }
  Just KD -> pure w { wSp = max 0 (wSp w - 1) }
  Just KR -> pure (restart w { wIa = min (length aList05 - 1) (wIa w + 1) })
  Just KL -> pure (restart w { wIa = max 0 (wIa w - 1) })
  Just (KC 'n') -> pure (restart w { wNoisy = not (wNoisy w) })
  Just (KC 'r') -> pure start05 { wToy = wToy w }
  Just (KC 's') -> saveSvg "kaczmarz" env (draw env (fresh w)) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. ↓ で 1 本ずつにして、黄色い線と絵の変わり方を見よう
-- 2. 角度を 6 にすると、測定値とのずれはすぐ小さくなるのに、本当の断面との差は残る。なぜ？
-- 3. N で雑音を入れよう。周を重ねるほど良くなる？ それとも途中から悪くなる？
-- 4. ★ kaczStep の e を 0.3 倍にすると（少しずつ直す）、雑音があるときの答えはどうなる？

-- ---- 自己テスト
-- 60 周ぶん直した記録：いちばん大きい「直した直後のずれ」、距離が増えなかったか、周ごとのずれが増えなかったか、1 周目に増えた回数、最後と始めのずれ
data Check = Check { cOne :: !Double, cDist, cRound :: !Bool, cUp :: !Int, cLast, cFirst :: !Double }

runCheck :: V.Vector LineEq -> Check
runCheck sys = rounds (0 :: Int) (U.replicate (U.length t) 0) (Check 0 True True 0 r0 r0) (distOf (U.replicate (U.length t) 0) t) r0
  where
    t = rasterEll headModel 16 4
    b = U.fromList [ rowDot r t | r <- V.toList sys ]
    r0 = residOf sys b (U.replicate (U.length t) 0)
    rounds !s x c pd pq
      | s >= 60 = c
      | otherwise =
          let (x1, c1, pd1, pq1) = V.ifoldl' (one s) (x, c, pd, pq) sys
              q = residOf sys b x1
          in rounds (s + 1) x1 c1 { cRound = cRound c1 && q <= cLast c1 * (1 + 1e-9), cLast = q } pd1 pq1
    one s (!x, !c, !pd, !pq) i r =
      let bi = ix b i
          x1 = kaczStep r bi x
          d = distOf x1 t
          q = if s == 0 then residOf sys b x1 else pq
      in (x1, c { cOne = max (cOne c) (abs (rowDot r x1 - bi)), cDist = cDist c && d <= pd + 1e-12, cUp = cUp c + (if s == 0 && q > pq + 1e-9 then 1 else 0) }, d, q)

selfTest :: [(String, Bool)]
selfTest =
  [ ("1 回直すと、その方程式はちょうど成り立つ（誤差 < 1e-12）", cOne c < 1e-12 && V.length sys > 200)
  , ("本当の答えまでの距離は、1 回ごとに見ても決して増えない（" ++ show (60 * V.length sys) ++ " 回）", cDist c)
  , ("この例の測定値とのずれは、1 周ごとに見ると増えず（1 本ごとには増えることもある：1 周目に " ++ show (cUp c) ++ " 回）、始めの 1 % 未満になる（" ++ fmtN (cLast c / cFirst c * 100) 3 ++ " %）", cRound c && cLast c < 0.01 * cFirst c && cUp c > 0)
  , ("線が各マスを通る長さの合計 = 正方形を通る長さ（12 本、1e-6）", and [ abs (U.sum (lWt (lineRow nG th s)) - full th s) < 1e-6 && full th s > 0.5 | th <- [0, 0.3, 1.2, 2.6], s <- [-0.7, 0.1, 0.55] ])
  , ("未知数 2 つの例：2 本の線の交点に近づく（連立方程式の解と 1e-9 で一致）", near px ((c1 * b2 - b1 * c2) / de) 1e-9 && near py ((a1 * c2 - c1 * a2) / de) 1e-9) ]
  where
    sys = buildSys 16 18 22
    c = runCheck sys
    -- べつの方法：|x| ≦ 1 と |y| ≦ 1 の両方を満たす区間の長さ
    full th s = let co = cos th; q = sin th
                    span' k m = if abs k < 1e-9 then (-9, 9) else let { u = (m - 1) / k; v = (m + 1) / k } in (min u v, max u v)
                    (l1, h1) = span' q (s * co)
                    (l2, h2) = span' co (negate (s * q))
                in min h1 h2 - max l1 l2
    (px, py) = foldl' (\p k -> toyStep (k `mod` 2) p) (-0.85, 0.75) [0 .. 199 :: Int]
    (a1, b1, c1) = at' toy05 0 (1, 0, 0)
    (a2, b2, c2) = at' toy05 1 (0, 1, 0)
    de = a1 * b2 - b1 * a2

-- ==================================================
-- ここから下は「画像をつくる道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（読影室：炭色の部屋、青白い画像の光、こはく色の印）
type Vec = U.Vector Double                    -- 信号や数の列

type RGB = (Float, Float, Float)

bgC :: RGB
bgC = (22, 24, 28)                            -- 背景（炭色）

inkC :: RGB
inkC = (238, 236, 228)                        -- 文字（オフホワイト）

iceC :: RGB
iceC = (158, 204, 240)                        -- 青白い

ambC :: RGB
ambC = (255, 186, 92)                         -- こはく色

roseC :: RGB
roseC = (255, 134, 134)

okC :: RGB
okC = (112, 214, 152)

badC :: RGB
badC = (255, 112, 112)

dimC :: RGB
dimC = (160, 168, 182)

panelC :: RGB
panelC = (33, 37, 44)

lineC :: RGB
lineC = (78, 86, 100)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- 0〜255 の小数を画素の 1 バイトに
w8 :: Double -> Word8
w8 v = if isNaN v then 0 else fromIntegral (max 0 (min 255 (round v :: Int)))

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

ceilI :: Double -> Int
ceilI v = ceiling (clampv v (-1e15) 1e15)

-- JavaScript の Math.round（.5 は大きいほうへ）
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

log10 :: Double -> Double
log10 v = logBase 10 v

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

-- リストの要素を全部、今すぐ計算する
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs

-- 数を書く（小数 d 桁。"-0.00" は "0.00" に）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "-∞"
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

-- 状態 s から k 番目の標準正規乱数（ボックス–ミュラー法。1 つに一様乱数を 2 つ使う）
gaussAt :: Word32 -> Int -> Double
gaussAt s k = sqrt (-2 * log (1 - uniAt s (2 * k))) * cos (2 * pi * uniAt s (2 * k + 1))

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

randn :: R Double                             -- 標準正規乱数
randn = R (\s -> (gaussAt s 0, s + 2 * rngStep))

mapR :: (a -> R b) -> [a] -> R [b]            -- 前から順に引いて、結果を集める
mapR f = go []
  where go acc xs = case xs of
          [] -> pure (reverse acc)
          (x : rest) -> f x >>= \y -> y `seq` go (y : acc) rest

-- ---- 数の列 → 白黒の絵（w × h のマス、0 行目が上。色は作るときに 1 回だけ計算し、できた絵を使い回す）
-- a の値 lo → 黒、hi → 青白い白
grayPic :: Int -> Int -> Double -> Double -> Vec -> Picture
grayPic w h lo hi a = pixelImage w h 1 (\i j -> let v = clampv ((ix a (j * w + i) - lo) * k) 0 255 in (w8 (v * 0.95), w8 (v * 0.985), w8 v))
  where k = 255 / (if hi == lo then 1 else hi - lo)

-- 差の絵：プラスは こはく色、マイナスは 青、0 は黒（±m で一杯）
diffPic :: Int -> Int -> Double -> Vec -> Picture
diffPic w h m a = pixelImage w h 1 pixel
  where
    pixel i j = let t = clampv (ix a (j * w + i) / m) (-1) 1
                    q = abs t
                in if t > 0 then (w8 (q * 255), w8 (q * 180), w8 (q * 80)) else (w8 (q * 80), w8 (q * 150), w8 (q * 255))

-- w × h の絵を、左上 (x, y)、大きさ bw × bh に、枠をつけて置く
putPic :: Picture -> Int -> Int -> Float -> Float -> Float -> Float -> Picture
putPic pic w h x y bw bh = Pictures [imageTL x y bw bh w h pic, Color (col lineC) (frameTL 1 x y bw bh)]

-- ---- 断面の模型：だ円を重ねたもの（自作の形と値。本物の体のデータではない）
-- 座標は −1〜1（1 = 10 cm、たては上がプラス）。中心 (eX, eY)、2 つの半径 eA・eB、傾き ePhi [rad]、足す弱まり方 eMu = μ [1/cm]
data Ell = Ell { eX, eY, eA, eB, ePhi, eMu :: !Double }

headModel :: [Ell]                            -- 頭のような形：骨の輪の中に、水に近い中身と、いくつかの部品
headModel =
  [ Ell 0 0 0.68 0.86 0 0.5, Ell 0 0 0.6 0.78 0 (-0.3)
  , Ell 0.23 0.26 0.17 0.17 0 0.1, Ell (-0.24) 0.14 0.12 0.3 0.5 (-0.1)
  , Ell 0.08 (-0.2) 0.24 0.08 0.25 (-0.07)
  , Ell (-0.2) (-0.48) 0.06 0.06 0 0.12, Ell 0.01 (-0.52) 0.045 0.045 0 0.12, Ell 0.18 (-0.48) 0.03 0.03 0 0.12 ]

insideCS :: Ell -> Double -> Double -> Double -> Double -> Bool   -- cos・sin を先に計算しておく形
insideCS e c s x y =
  let u = ((x - eX e) * c + (y - eY e) * s) / eA e
      v = (negate (x - eX e) * s + (y - eY e) * c) / eB e
  in u * u + v * v <= 1

rasterEll :: [Ell] -> Int -> Int -> Vec       -- 断面を n × n のマスに塗る（1 マスを sub × sub 点の平均で。0 行目が上）
rasterEll es n sub = U.generate (n * n) cell
  where
    parts = forceList [ (e, cos (ePhi e), sin (ePhi e)) | e <- es ]
    mu x y = go 0 parts
      where go !m ps = case ps of
              [] -> m
              ((e, c, s) : rest) -> go (if insideCS e c s x y then m + eMu e else m) rest
    pos i p = (i2d i + (i2d p + 0.5) / i2d sub) / i2d n * 2
    cell k = let (j, i) = k `quotRem` n in loop i j 0 0 0 / i2d (sub * sub)
    loop !i !j !q !p !m
      | q >= sub = m
      | p >= sub = loop i j (q + 1) 0 m
      | otherwise = loop i j q (p + 1) (m + mu (pos i p - 1) (1 - pos j q))

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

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

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Pictures [Color (col panelC) (rectTL x y w h), Color (col lineC) (frameTL 1 x y w h)]

-- w × h の画素の絵（1 行目が上）を、左上 (x, y)・大きさ bw × bh に置く（view の中の上下の反転を元にもどす）
imageTL :: Float -> Float -> Float -> Float -> Int -> Int -> Picture -> Picture
imageTL x y bw bh w h pic = Translate (x + bw / 2) (y + bh / 2) (Scale (bw / i2f w) (negate bh / i2f h) pic)

-- 絵の上に重ねる文字（うしろに暗い板）
tagNote :: String -> Float -> Float -> RGB -> Picture
tagNote s x y c = Pictures [Color (colA 215 bgC) (rectTL (x - 6) (y - 17) (textW s 14 + 10) 25), note s x y c]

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
