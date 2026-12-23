-- ============================================
-- 11 体の中のループを閉じる ─ 血糖のセンサ（遅れと雑音つき）→ 制御 → インスリンのポンプ。食事を入れて、3 つのやり方をくらべる。
-- A 基礎量だけ（制御なし）　B PID　C PID + 安全ルール：30 分先の予測が「床」を下まわりそうなら、注入を全部止める
-- 体の模型：バーグマンの最小モデル（血糖 G・効き目 X・血中インスリン I）+ 皮下からの吸収 2 段 + 食事の吸収 2 段 + センサの遅れ 1 段
--   dG/dt = −(p1 + X)·G + p1·Gb + 食事、dX/dt = −p2·X + p3·(I − Ib)、dI/dt = −n·I + 皮下から
-- 4 次のルンゲ–クッタ法、刻み 1 分。制御は 5 分ごと。数字は学習用に決めたもの。【模型・治療の参考にしない】　PID の話は series20 へ
-- クリック グラフの時刻に食事を足す　C 食事を消す　↑↓ PID の強さ　← → センサの遅れ　N 雑音の種　スペース 止める　R 最初から　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.Fixed (mod')
import Data.List (foldl')
import qualified Data.Vector.Unboxed as U
import Data.Int (Int32)
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

p1, p2, p3, nI, gB, iB, vG, vI, tauS, tauM, floorG, ahead, kP, kI, kD, uBase :: Double
p1 = 0.012                                    -- ★ 模型のパラメータ [1/分]
p2 = 0.022
p3 = 1.2e-5                                   -- [mL/(µU·分²)]
nI = 0.1
gB = 110                                      -- 基準の血糖 [mg/dL]
iB = 15                                       -- 基準のインスリン [µU/mL]
vG = 112                                      -- 広がる量 [dL]
vI = 12                                       -- 広がる量 [L]
tauS = 45                                     -- 皮下の吸収の時定数 [分]
tauM = 40                                     -- 食事の吸収の時定数 [分]
floorG = 85                                   -- ★ 安全ルールの床 [mg/dL]（模型のために決めた値）
ahead = 30                                    -- ★ 先読みの長さ [分]
kP = 0.15                                     -- ★ PID のゲイン（血糖の差 [mg/dL] → 注入 [mU/分]）
kI = 0.0008
kD = 6
uBase = nI * iB * vI                          -- 基礎量 [mU/分]

tEnd :: Int
tEnd = 840                                    -- 1 日ぶんの長さ [分]（14 時間）

type Meal = (Int, Double)                     -- 食事（時刻 分, 糖の量 g）

mealsStart :: [Meal]                          -- ★ はじめの食事
mealsStart = [(60, 40), (360, 60)]

names :: [String]
names = ["A  basal only", "B  PID", "C  PID + safety rule"]

-- ---- 体の模型。状態 y = [G, X, I, 皮下1, 皮下2, 胃, 腸, センサ]。u は注入 [mU/分]（5 分のあいだ一定）
body :: Double -> Double -> Vec -> Vec
body u lag y = U.fromListN 8
  [ negate (p1 + v 1) * v 0 + p1 * gB + 800 * v 6 / (tauM * vG), negate p2 * v 1 + p3 * (v 2 - iB), negate nI * v 2 + v 4 / (tauS * vI)
  , u - v 3 / tauS, (v 3 - v 4) / tauS, negate (v 5) / tauM, (v 5 - v 6) / tauM, (v 0 - v 7) / lag ]
  where v = ix y

start :: Vec                                  -- 基礎量でつり合った状態
start = U.fromList [gB, 0, iB, uBase * tauS, uBase * tauS, 0, 0, gB]

data Run = Run { rGl, rU :: !Vec, rHeld :: ![Bool], rFired, rBroke :: !Int, rMax, rMin, rInside, rTotal :: !Double }   -- 血糖、注入、止めたか、止めた回数、床を下まわる予測で注入した回数、最高・最低・70〜180 の割合・注入の合計

-- 制御の中身：センサの雑音、積分の値、最近のセンサの値（新しい順）、いまの注入
data Ctl = Ctl { cNz, cSum :: !Double, cHist :: ![Double], cU :: !Double }

-- mode 0 = 基礎量だけ、1 = PID、2 = PID + 安全ルール
runDay :: Int -> [Meal] -> Double -> Double -> Int -> Double -> Run
runDay mode meals gain lag seed noiseSd = withSeed seed (go 0 start (Ctl 0 0 [] uBase) [gB] [] [] 0)
  where
    go t y c gs us hs broke
      | t >= tEnd = pure (finish (reverse gs) (reverse us) (reverse hs) broke)
      | otherwise = do
          let y0 = foldl' (\a (m, g) -> if m == t then a U.// [(5, ix a 5 + g)] else a) y meals
          (c', us', hs', broke') <- if t `mod` 5 /= 0 then pure (c, us, hs, broke) else do
            e <- randn                         -- 5 分ごと：センサを読む → 予測 → 注入を決める
            let (!c1, !hold, !bad) = control c (0.8 * cNz c + 0.6 * noiseSd * e) (ix y0 7)
            pure (c1, cU c1 : us, hold : hs, broke + fromEnum bad)
          let y1 = rk4Step (body (cU c') lag) 1 y0
              !g1 = max 5 (ix y1 0)
              !y2 = y1 U.// [(0, g1)]
          go (t + 1) y2 c' (g1 : gs) us' hs' broke'
    control c nz sensed = (Ctl nz sum1 hist u, hold, low && u > 0)
      where
        s = sensed + nz
        hist = forceList (take 4 (s : cHist c))
        k = length hist
        slope = if k > 1 then (s - lastOr s hist) / (5 * i2d (k - 1)) else 0
        low = s + slope * ahead < floorG       -- 先読みが床を下まわるか
        e = s - gB
        uPid = clampv (uBase + gain * (kP * e + cSum c + kD * slope)) 0 150
        sum1 = if mode > 0 && uPid > 0 && uPid < 150 then clampv (cSum c + kI * e * 5) (negate uBase) 60 else cSum c
        hold = mode == 2 && low                -- 安全ルール：床を下まわりそうなら全部止める
        u | hold = 0
          | mode > 0 = uPid
          | otherwise = uBase
    finish gs us hs broke = Run g (U.fromList us) (forceList hs) (length (filter id hs)) broke (maxV g) (minV g) (i2d (U.length (U.filter (\v -> v >= 70 && v <= 180) g)) / i2d (U.length g)) (sum' us * 5 / 1000)
      where g = U.fromList gs

data World = World { wMeals :: ![Meal], wGain, wLag, wPlay :: !Double, wSeed :: !Int, wRun :: !Bool, wRuns :: ![Run] }

recalc :: World -> World
recalc w = w { wRuns = forceList [ runDay m (wMeals w) (wGain w) (wLag w) (wSeed w) 4 | m <- [0, 1, 2] ] }

world0 :: World
world0 = recalc (World mealsStart 1 10 0 1041 True [])

main :: IO ()
main = runSketch (sketch "103-11 Artificial pancreas" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure world0
  , skStep  = \_ dt w -> pure (if wRun w then w { wPlay = (wPlay w + min 0.1 (realToFrac dt) * 60) `mod'` i2d (tEnd + 120) } else w)
  , skDraw  = draw
  , skEvent = event }

clock :: Int -> String                        -- 分 → 時刻（7:00 から）
clock t = show (7 + t `div` 60) ++ ":" ++ (if m < 10 then "0" else "") ++ show m
  where m = t `mod` 60

topG :: Env -> G
topG env = graph 80 130 (envW env - 430) 290 0 (i2d tEnd) 40 320

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Close the loop inside the body: sensor -> control -> pump (MODEL - NOT FOR TREATMENT)"
      ("click: add a meal (50 g)   C: no meals   up/down: strength of PID (x" ++ fmtN (wGain w) 2 ++ ")   left/right: sensor delay (" ++ showNum (wLag w) ++ " min)   N: noise seed   space: pause   R: reset   S: save")
  -- 上：血糖
  , plotAxes g "" "glucose G [mg/dL] (model)" [] [70, 110, 180, 250]
  , Color (colA 18 mintC) (rectTL (gx g) (gY g 180) (gw g) (gY g 70 - gY g 180))
  , Color (colA 130 badC) (dashLine 1 (gx g, gY g floorG) (gx g + gw g, gY g floorG)), note ("safety floor " ++ showNum floorG) (gx g + gw g - 160) (gY g floorG - 5) badC
  , Pictures [ Pictures [faint g c 1.5 (minutes (rGl r)), curveXY g c 2.5 (take (now `div` 2 + 1) (minutes (rGl r)))] | (r, c) <- zip runs cols ]
  , Pictures [ let x = gX g (i2d m) in Pictures [Color (col mageC) (lineW 2 (x, gy g + gh g - 16) (x, gy g + gh g)), note ("meal " ++ showNum a ++ " g") (x + 4) (gy g + gh g - 6) mageC] | (m, a) <- wMeals w ]
  -- 中：注入
  , plotAxes g2 "time of day" "insulin infusion [mU/min] (model)" [] [0, 18, 75, 150]
  , Pictures [ sayC (clock (h * 60)) (gX g2 (i2d (h * 60))) (gy g2 + gh g2 + 20) 14 (col dimC) | h <- [0, 2 .. 14] ]
  , Color (colA 45 badC) (Pictures [ rectTL (gX g2 (i2d (a * 5))) (gy g2) (i2f ((b - a) * 5) / i2f tEnd * gw g2) (gh g2) | (a, b) <- spans (concatMap rHeld (take 1 (drop 2 runs))) ])
  , Pictures [ Pictures [faint g2 c 1.2 (fives (rU r)), curveXY g2 c 2 (take (now `div` 5 + 1) (fives (rU r)))] | (r, c) <- zip runs cols ]
  , vLine g (col inkC) 1 (i2d now), vLine g2 (col inkC) 1 (i2d now)
  , note "pale red: the safety rule of C stopped the pump" (gx g2) 662 dimC
  , notes 80 690 19 dimC ["Infused insulin needs more than an hour to work (absorption under the skin + delay),", "so correcting only after measuring easily goes too far or too low"]
  , note "Body model and numbers are simplified for learning, not for diagnosis, treatment or health decisions" 80 738 ambrC
  -- 右：成績
  , noteS 20 (clock now) tx 142 inkC
  , Pictures [ Pictures [ noteS 15 nm tx y c, note ("now " ++ fmtN (ix (rGl r) now) 0 ++ " mg/dL, " ++ fmtN (ix (rU r) i5) 0 ++ " mU/min") tx (y + 24) inkC
                        , notes tx (y + 46) 20 dimC ["highest " ++ fmtN (rMax r) 0 ++ ", lowest " ++ fmtN (rMin r) 0, "time in 70-180: " ++ fmtN (100 * rInside r) 0 ++ " %", "insulin " ++ fmtN (rTotal r) 1 ++ " U in 14 hours"] ]
             | (k, nm, r, c) <- zip4' [0 :: Int ..] names runs cols, let y = 176 + i2f k * 142 ]
  , notes tx 604 20 inkC ["infused although the forecast", "was below the floor:"]
  , note (concat [ s ++ show (rBroke r) ++ " times   " | (s, r) <- zip ["B: ", "C: "] (drop 1 runs) ]) tx 646 inkC, note ("(C stopped " ++ show (sum (map rFired runs)) ++ " times)") tx 666 dimC
  , drawSelfTest env selfTest ]
  where
    runs = wRuns w
    cols = [ambrC, skyC, mintC]
    now = min tEnd (floorI (wPlay w))
    g = topG env
    g2 = graph (gx g) 470 (gw g) 150 0 (i2d tEnd) 0 150
    i5 = min (tEnd `div` 5 - 1) (now `div` 5)
    minutes v = [ (i2d i, ix v i) | i <- [0, 2 .. U.length v - 1] ]
    fives v = [ (i2d (5 * i), u) | (i, u) <- zip [0 ..] (U.toList v) ]
    faint q c sw ps = Color (colA 70 c) (polyline sw [ (gX q x, gY q y) | (x, y) <- ps ])
    tx = envW env - 320
    zip4' as bs cs ds = [ (a, b, c, d) | ((a, b), (c, d)) <- zip (zip as bs) (zip cs ds) ]

spans :: [Bool] -> [(Int, Int)]               -- True が続く区間（はじめ, 終わりの次）
spans = go 0
  where go i bs = case bs of
          [] -> []
          (False : r) -> go (i + 1) r
          _ -> let k = length (takeWhile id bs) in (i, i + k) : go (i + k) (drop k bs)

event :: Env -> Event -> World -> IO World
event env ev w
  | Just (mx, my) <- clickOf env ev =
      let g = topG env
          inside = mx > gx g && mx < gx g + gw g && my > gy g && my < gy g + gh g && length (wMeals w) < 8
      in pure (if inside then recalc w { wMeals = wMeals w ++ [(jsRound (realToFrac ((mx - gx g) / gw g) * i2d tEnd), 50)] } else w)
  | otherwise = case keyOf ev of
      Just KU -> pure (recalc w { wGain = min 3 (wGain w + 0.25) })
      Just KD -> pure (recalc w { wGain = max 0 (wGain w - 0.25) })
      Just KR -> pure (recalc w { wLag = min 40 (wLag w + 5) })
      Just KL -> pure (recalc w { wLag = max 5 (wLag w - 5) })
      Just (KC 'c') -> pure (recalc w { wMeals = [] })
      Just (KC 'n') -> pure (recalc w { wSeed = wSeed w + 1 })
      Just (KC ' ') -> pure w { wRun = not (wRun w) }
      Just (KC 'r') -> pure world0
      Just (KC 's') -> saveSvg "artificial_pancreas" env (draw env w) >> pure w
      _ -> pure w

-- ---------- やってみよう ----------
-- 1. 食事のあとの山の高さと、そのあとの谷の深さを、A・B・C でくらべよう
-- 2. ↑ で PID を強くすると、山は低くなる？ 谷は？ → でセンサの遅れを増やすと？
-- 3. クリックで食事を続けて入れてみよう。安全ルールはいつはたらく？
-- 4. ★ ahead（先読み）を 0 にすると、安全ルールは間に合う？（インスリンは、止めてもしばらく効きつづける）

-- ---- 自己テスト（模型の計算だけを使う）
selfTest :: [(String, Bool)]
selfTest =
  [ ("食事も制御もなければ、14 時間ずっと基準の " ++ showNum gB ++ " mg/dL のまま（1e-6 以内）", U.length (rGl z) == tEnd + 1 && U.all (\v -> near v gB 1e-6) (rGl z))
  , ("食事のあとの最高値：制御なし（" ++ fmtN (rMax a) 0 ++ "）は PID（" ++ fmtN (rMax b) 0 ++ "）より 15 以上高い", rMax a > rMax b + 15)
  , ("安全ルールつきでは、予測が床を下まわるときの注入は 0 回（ルールは " ++ show (rFired c) ++ " 回はたらいた。ルールなしの PID では " ++ show (rBroke b) ++ " 回）", rBroke c == 0 && rFired c > 0 && rBroke b > 0)
  , ("安全ルールつきの最低値（" ++ fmtN (rMin c) 0 ++ "）は、PID だけ（" ++ fmtN (rMin b) 0 ++ "）より高い", rMin c > rMin b + 1)
  , ("食べた 50 g は、時間をかけて全部吸収される（吸収の速さの合計 = " ++ fmtN area 2 ++ " g）", near area 50 0.05)
  , ("刻み 1 分と 0.25 分の答えの差は 0.001 mg/dL より小さい（RK4）", abs (after 1 - after 0.25) < 1e-3 && abs (after 1 - gB) > 1)
  , ("同じ種なら同じ結果、ちがう種なら別の結果", intHash [rGl b] == intHash [rGl (sim 1 41)] && intHash [rGl b] /= intHash [rGl (sim 1 42)]) ]
  where
    z = runDay 0 [] 1 10 1 0
    sim m seed = runDay m mealsStart 1 10 seed 4
    a = sim 0 41
    b = sim 1 41
    c = sim 2 41
    guts = map (`ix` 6) (take 1201 (iterate' (rk4Step (body 0 10) 1) (U.fromList [0, 0, 0, 0, 0, 50, 0, 0])))
    iterate' f x = x `seq` x : iterate' f (f x)
    area = sum' (zipWith (\p q -> (p + q) / 2 / tauM) guts (drop 1 guts))
    after dt = ix (foldl' (\y _ -> rk4Step (body uBase 10) dt y) (start U.// [(5, 60)]) [1 .. jsRound (240 / dt)]) 0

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

-- 配列の i 番目（なければ 0）
ix :: U.Vector Double -> Int -> Double
ix v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

lastOr :: a -> [a] -> a
lastOr d xs = if null xs then d else last xs

-- リストの要素を全部、今すぐ計算する
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs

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

sum' :: [Double] -> Double                    -- 前から順に足す
sum' = foldl' (+) 0

maxV, minV :: Vec -> Double                   -- 最大と最小（空なら ∓∞）
maxV = U.foldl' max (-1 / 0)
minV = U.foldl' min (1 / 0)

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

-- ---- 微分方程式の道具：4 次のルンゲ–クッタ法（RK4、固定刻み dt）。f y は変化の速さの列
rk4Step :: (Vec -> Vec) -> Double -> Vec -> Vec
rk4Step f dt y = U.zipWith5 (\v a b c d -> v + (dt / 6) * (a + 2 * b + 2 * c + d)) y k1 k2 k3 k4
  where
    k1 = f y
    k2 = f (go (dt / 2) k1)
    k3 = f (go (dt / 2) k2)
    k4 = f (go dt k3)
    go h k = U.zipWith (\v d -> v + h * d) y k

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

-- 左クリックの位置（p5.js の mouseX, mouseY）
clickOf :: Env -> Event -> Maybe (Float, Float)
clickOf env ev = case ev of
  EventKey (MouseButton LeftButton) Down _ (mx, my) -> Just (mx + envW env / 2, envH env / 2 - my)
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

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

dashLine :: Float -> (Float, Float) -> (Float, Float) -> Picture  -- 点線（線 5、すき間 5）
dashLine wt (x1, y1) (x2, y2) = Pictures [ lineW wt (p s) (p (min l (s + 5))) | l > 0, s <- takeWhile (< l) (iterate (+ 10) 0) ]
  where
    l = dist2 (x1, y1) (x2, y2)
    p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)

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
