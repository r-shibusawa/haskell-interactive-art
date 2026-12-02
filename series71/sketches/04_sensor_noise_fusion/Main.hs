-- ============================================
-- 71-04 センサは正直でない ─ 傾きを 2 つのくせのあるセンサから推定する（相補フィルタ）
-- 角速度計（ジャイロ）：短い時間は正確だが、ゆっくりずれる（バイアス）→ 積分すると、どんどん離れていく
-- 加速度計：重力の向きから傾きがわかるが、ノイズが大きく、ゆれると重力以外の加速度もまざる
-- 相補フィルタ：θ_hat ← α (θ_hat + ω Δt) + (1 − α) θ_加速度　（速い変化はジャイロ、ゆっくりした変化は加速度計を信じる）
-- 操作：↑↓ α / ← → ジャイロのずれの大きさ / N 加速度計のノイズ 大/小 / M マウスで傾ける / R やり直し
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortBy)
import qualified Data.Sequence as Seq
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

fsHz :: Int
fsHz = 120                                    -- ★ センサを読む回数（1 秒に 120 回）

dt :: Double
dt = 1 / i2d fsHz

alphas :: [Double]
alphas = [0, 0.5, 0.8, 0.9, 0.95, 0.98, 0.99, 0.995, 0.999, 1]

gyroSd, gyroQ, accQ, grav :: Double
gyroSd = 0.01                                 -- ジャイロのノイズ
gyroQ = 0.001                                 -- ジャイロの量子化（1 目盛り）
accQ = 0.02                                   -- 加速度計の 1 目盛り
grav = 9.81

-- 記録 1 つ：(本当, 加速度計だけ, 積分だけ, 相補フィルタ)
type Rec = (Double, Double, Double, Double)

data World = World
  { wAlphaIx  :: !Int                         -- ★ α = 0.98 から
  , wBiasWalk :: !Double                      -- ★ ジャイロのバイアスがふらつく速さ（rad/s/√s）
  , wAccNoise :: !Double                      -- ★ 加速度計のノイズ（m/s²）
  , wSimT     :: !Double
  , wTruth    :: !Double
  , wTruthVel :: !Double
  , wBias     :: !Double
  , wEstG     :: !Double
  , wEstC     :: !Double
  , wEstA     :: !Double
  , wHist     :: Seq.Seq Rec                  -- 最近 10 秒
  , wMouse    :: !Bool
  , wRng      :: !Rng
  , wTest     :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "71-04 Sensor noise and fusion" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \env _ w -> pure (sensorTick env (sensorTick env w))
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = restart (World 5 0.004 0.6 0 0 0 0 0 0 0 Seq.empty False (rngOf 74) [])

restart :: World -> World
restart w = w { wSimT = 0, wTruth = 0, wTruthVel = 0, wBias = 0.03, wEstG = 0, wEstC = 0, wEstA = 0, wHist = Seq.empty }

-- ★ 量子化：1 目盛り q の倍数に丸める（Math.round と同じ）
quantize :: Double -> Double -> Double
quantize v q = fromIntegral (floor (v / q + 0.5) :: Integer) * q

-- ★ 本当の傾き（rad）
autoTilt :: Double -> Double
autoTilt t = 0.6 * sin (0.7 * t) + 0.3 * sin (1.9 * t + 1) + 0.15 * sin (5.3 * t)

-- ★ センサのモデル：真の値 + バイアス + ノイズ → 量子化
readGyro :: Double -> Double -> Double -> R Double
readGyro trueRate b sd = do
  n <- randn
  pure (quantize (trueRate + b + sd * n) gyroQ)

-- 加速度計 2 軸 → 傾き = atan2(ax, az)
readAccelTilt :: Double -> Double -> Double -> R Double
readAccelTilt th linAcc sd = do
  n1 <- randn
  let ax = quantize (grav * sin th + linAcc + sd * n1) accQ
  n2 <- randn
  let az = quantize (grav * cos th + sd * n2) accQ
  pure (atan2 ax az)

-- ★ 相補フィルタの 1 歩
compStep :: Double -> Double -> Double -> Double -> Double -> Double
compStep est gyro accTilt a h = a * (est + gyro * h) + (1 - a) * accTilt

sensorTick :: Env -> World -> World
sensorTick env w =
  let simT = wSimT w + dt
      truthPrev = wTruth w
      (_, my) = mouseP env
      truth = if wMouse w then clampv (truthPrev + 0.08 * (realToFrac (1 - 2 * my / envH env) - truthPrev)) (-1.2) 1.2 else autoTilt simT
      rate = (truth - truthPrev) / dt
      acc = (rate - wTruthVel w) / dt
      a = at' alphas (wAlphaIx w) 0.98
      ((bias, g, at), rng') = runWith (wRng w) $ do
        n <- randn
        let b = wBias w + wBiasWalk w * sqrt dt * n
        gy <- readGyro rate b gyroSd
        t <- readAccelTilt truth (clampv (0.25 * acc) (-20) 20) (wAccNoise w)
        pure (b, gy, t)
      estG = wEstG w + g * dt
      estC = compStep (wEstC w) g at a dt
      h = wHist w Seq.|> (truth, at, estG, estC)
  in w { wSimT = simT, wTruth = truth, wTruthVel = rate, wBias = bias, wEstA = at, wEstG = estG, wEstC = estC
       , wHist = if Seq.length h > fsHz * 10 then Seq.drop 1 h else h, wRng = rng' }

rmsOf :: Seq.Seq Rec -> (Rec -> Double) -> Double
rmsOf hs f = if Seq.null hs then 0 else sqrt (foldl' (\s r@(t, _, _, _) -> s + (f r - t) ^ (2 :: Int)) 0 hs / i2d (Seq.length hs))

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Sensor fusion: a drifting gyro and a noisy accelerometer estimate the tilt"
      ("Up/Down a = " ++ jsNum a ++ "   Left/Right gyro drift " ++ fmtN (wBiasWalk w) 3 ++ "   N accel noise " ++ fmtN (wAccNoise w) 1 ++ " m/s^2   M tilt with mouse " ++ (if wMouse w then "ON" else "OFF") ++ "   R restart")
  -- ---- 傾く板と 3 つの推定
  , Color (col panelc) (circleAt cx cy (2 * bl + 40))
  , bar (wTruth w) ink 12 bl, bar (wEstA w) steel 2 (bl * 0.95), bar (wEstG w) plum 3 (bl * 0.9), bar (wEstC w) orng 5 (bl * 0.85)
  , Color (col ink) (circleAt cx cy 14)
  , legend (cx - bl) (cy + bl + 50) [(ink, "true tilt " ++ fmtN (wTruth w * 180 / pi) 1 ++ " deg"), (steel, "accelerometer only"), (plum, "gyro integral only"), (orng, "complementary (a = " ++ jsNum a ++ ")")]
  , note ("Gyro bias (drift now): " ++ fmtN (wBias w) 3 ++ " rad/s") (cx - bl) (cy + bl + 150) dimc 14
  -- ---- 時間のグラフ
  , plotAxes g "time (last 10 s)" "tilt (rad)" [] [-1, -0.5, 0, 0.5, 1]
  , drawCurve g [ v | (_, v, _, _) <- hl ] steel 1, drawCurve g [ v | (_, _, v, _) <- hl ] plum 2
  , drawCurve g [ v | (v, _, _, _) <- hl ] ink 4, drawCurve g [ v | (_, _, _, v) <- hl ] orng 2
  -- ---- 誤差の大きさ（RMS）
  , note "Error size over the last 10 s (RMS, rad): smaller is better" px by' ink 15
  , Pictures [ let v = rmsOf (wHist w) f
                   y = by' + 22 + i2f i * 34
               in Pictures [ Color (col panelc) (rectTL (px + 200) y (pw - 260) 22)
                           , Color (col c) (rectTL (px + 200) y ((pw - 260) * f2 (clampv (v / 0.4) 0 1)) 22)
                           , note nm px (y + 16) ink 14, note (fmtN v 3) (px + pw - 50) (y + 16) ink 14 ]
             | (i, (nm, c, f)) <- zip [0 :: Int ..] [("accelerometer only", steel, \(_, v, _, _) -> v), ("gyro integral only", plum, \(_, _, v, _) -> v), ("complementary", orng, \(_, _, _, v) -> v)] ]
  , note "a near 1 trusts the gyro (quiet, but the drift stays)." px (by' + 140) dimc 14
  , note "a near 0 trusts the accelerometer (no drift, but noisy)." px (by' + 160) dimc 14
  , drawSelfTest env (wTest w) ]
  where
    a = at' alphas (wAlphaIx w) 0.98
    cx = envW env * 0.18
    cy = envH env * 0.42
    bl = min 170 (envW env * 0.14)
    bar th c sw len = let t = f2 th in Color (col c) (lineW sw (cx - cos t * len, cy + sin t * len) (cx + cos t * len, cy - sin t * len))
    px = envW env * 0.38
    pw = envW env - px - 40
    g = G px 110 pw (envH env * 0.45) 0 (i2d (fsHz * 10)) (-1.4) 1.4
    hl = foldr (:) [] (wHist w)
    by' = gy g + gh g + 60

event :: Env -> Event -> World -> IO World
event _ ev w = pure $ case ev of
  EventKey (SpecialKey KeyUp) Down _ _ -> w { wAlphaIx = min (length alphas - 1) (wAlphaIx w + 1) }
  EventKey (SpecialKey KeyDown) Down _ _ -> w { wAlphaIx = max 0 (wAlphaIx w - 1) }
  EventKey (SpecialKey KeyRight) Down _ _ -> w { wBiasWalk = min 0.05 (wBiasWalk w * 2) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> w { wBiasWalk = max 0.0005 (wBiasWalk w / 2) }
  EventKey (Char c) Down _ _
    | c == 'n' || c == 'N' -> w { wAccNoise = if wAccNoise w > 0.3 then 0.1 else 0.6 }
    | c == 'm' || c == 'M' -> w { wMouse = not (wMouse w) }
    | c == 'r' || c == 'R' -> restart w
  _ -> w

-- ---------- やってみよう ----------
-- 1. ↑↓ で α を 0 → 0.98 → 1 と変えて、オレンジの線のふるまいと RMS を見よう。いちばん良い α はどこ？
-- 2. → でジャイロのずれを大きくすると、良い α はどちらへ動く？ N でノイズを小さくすると？
-- 3. M でマウスを上下に速く動かすと、加速度計だけの線が大きくゆれる（重力以外の加速度がまざる）
-- 4. compStep を「2 つの平均」(est + gyro·dt + accTilt) / 2 にかえると何がこまる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest = withSeed 740 $ do
  let okQ = all (\v -> abs (quantize v 0.02 - v) <= 0.01 + 1e-15) [0.12345, -0.98765, 3.14159]
      e = iterate (\x -> compStep x 0 0.4 0.98 dt) 0 !! 2000
      b = 0.02
      a = 0.98
      (eg, ec) = foldl' (\(!g, !c) _ -> (g + b * dt, compStep c b 0 a dt)) (0, 0) [1 .. fsHz * 10]
  -- α = 1 と α = 0
  let stepE (x1, x0, xg, ok) _ = do
        gg <- fmap (0.1 *) randn
        n <- randn
        let aa = 0.3 + 0.1 * n
            x1' = compStep x1 gg aa 1 dt
            xg' = xg + gg * dt
            x0' = compStep x0 gg aa 0 dt
        pure (x1', x0', xg', ok && near x1' xg' 1e-12 && x0' == aa)
  (_, _, _, okE) <- foldlR stepE (0.3, 0.3, 0.3, True) [1 .. 50 :: Int]
  -- 20 秒の実験（種つき）で、3 つの推定の誤差をくらべる
  let n = fsHz * 20
      stepX (tr, vel, bs, eG, eC, sA, sG, sC) k = do
        let trP = tr
            tr' = autoTilt (i2d k * dt)
            rate = (tr' - trP) / dt
            acc = (rate - vel) / dt
        z <- randn
        let bs' = bs + 0.004 * sqrt dt * z
        gy <- readGyro rate bs' gyroSd
        at <- readAccelTilt tr' (clampv (0.25 * acc) (-20) 20) 0.6
        let eG' = eG + gy * dt
            eC' = compStep eC gy at 0.98 dt
        pure (tr', rate, bs', eG', eC', sA + (at - tr') ^ (2 :: Int), sG + (eG' - tr') ^ (2 :: Int), sC + (eC' - tr') ^ (2 :: Int))
  (_, _, _, _, _, sA0, sG0, sC0) <- foldlR stepX (0, 0, 0.03, 0, 0, 0, 0, 0) [1 .. n]
  let rm v = sqrt (v / i2d n)
      (sA, sG, sC) = (rm sA0, rm sG0, rm sC0)
  pure
    [ ("量子化：1 目盛り q に丸めた誤差は q/2 以下", okQ)
    , ("ノイズのない一定の傾き 0.4 rad：相補フィルタは 0 から出発しても真の値に近づく（誤差 < 1e-9）", abs (e - 0.4) < 1e-9)
    , ("一定のバイアス 0.02 rad/s：積分だけだと 10 秒で 0.2 rad ずれる", near eg 0.2 1e-9)
    , ("相補フィルタのずれは αbΔt/(1 − α) = " ++ fmtN (a * b * dt / (1 - a)) 5 ++ " rad で止まる", near ec (a * b * dt / (1 - a)) 1e-9)
    , ("α = 1 はジャイロの積分そのもの、α = 0 は加速度計そのもの", okE)
    , ("20 秒の実験：相補フィルタの誤差 " ++ fmtN sC 3 ++ " < 加速度計だけ " ++ fmtN sA 3 ++ "、< 積分だけ " ++ fmtN sG 3, sC < 0.7 * sA && sC < 0.7 * sG) ]

-- ==================================================
-- ここから下は「フィジカル AI の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（工房の朝：明るい灰色の作業台、信号のオレンジ = 行動・命令、鋼の青 = 知覚・センサ）
type RGB = (Float, Float, Float)

bgc, ink, orng, steel, teal, plum, gold, crim, dimc, panelc, linec, okc :: RGB
bgc = (236, 233, 227)                         -- 背景（あたたかい明るい灰色）
ink = (34, 36, 42)                            -- 文字（濃い墨色）
orng = (226, 100, 28)                         -- 信号のオレンジ（行動・命令）
steel = (44, 98, 150)                         -- 鋼の青（知覚・センサ）
teal = (20, 130, 112)
plum = (132, 72, 156)
gold = (184, 134, 10)
crim = (200, 50, 60)
dimc = (112, 108, 102)
panelc = (224, 220, 212)
linec = (184, 178, 168)
okc = (34, 136, 70)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- clampv(v, a, b)：はさむ（NaN なら a に戻す）
clampv :: Double -> Double -> Double -> Double
clampv v a b = if v < a then a else if v > b then b else if isNaN v then a else v

clampF' :: Float -> Float -> Float -> Float
clampF' v a b = if v < a then a else if v > b then b else if isNaN v then a else v

sumOf :: [Double] -> Double                   -- 左から順に足す（JavaScript の for と同じ順番）
sumOf = foldl' (+) 0

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

f2 :: Double -> Float                         -- 描くときの Float（NaN は 0）
f2 v = if isFin v then realToFrac v else 0

i2f :: Int -> Float
i2f = fromIntegral

i2d :: Int -> Double
i2d = fromIntegral

-- JavaScript の Math.round（.5 は大きいほうへ）と Math.floor
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

floorI :: Double -> Int
floorI v = if isNaN v || isInfinite v then 0 else floor (clampv v (-1e15) 1e15)

-- Math.max・Math.min と同じく NaN が混じったら NaN
maxN, minN :: Double -> Double -> Double
maxN a b = if isNaN a || isNaN b then 0 / 0 else max a b
minN a b = if isNaN a || isNaN b then 0 / 0 else min a b

-- JavaScript の a % b（小数でもちょうど。符号は a と同じ）
jsMod :: Double -> Double -> Double
jsMod a b
  | not (isFin a) || isNaN b || b == 0 = 0 / 0
  | isInfinite b = a
  | abs a < abs b = a
  | otherwise = let ra = toRational a
                    rb = toRational b
                    q = truncate (ra / rb) :: Integer
                in fromRational (ra - rb * fromIntegral q)

-- 角度を −π〜π に（p5.js 版の wrapPi と同じ計算）
wrapPi :: Double -> Double
wrapPi a = let m = jsMod (a + pi) (2 * pi)
               m' = if m < 0 then m + 2 * pi else m
           in m' - pi

-- Math.hypot(a, b, …)（JavaScript エンジンと同じ計算：最大で割ってから足す）
hypotJs :: [Double] -> Double
hypotJs xs
  | any isInfinite xs = 1 / 0
  | any isNaN xs = 0 / 0
  | mx == 0 = 0
  | otherwise = sqrt s * mx
  where
    mx = foldl' (\m v -> let a = abs v in if a > m then a else m) 0 xs
    (s, _) = foldl' (\(sm, c) v -> let n = abs v / mx
                                       su = n * n - c
                                       p = sm + su
                                   in (p, (p - sm) - su)) (0, 0) xs

hypot :: Double -> Double -> Double
hypot a b = hypotJs [a, b]

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

lastOr :: a -> [a] -> a
lastOr d xs = if null xs then d else last xs

maxOr :: Ord a => a -> [a] -> a
maxOr d xs = if null xs then d else maximum xs

minOr :: Ord a => a -> [a] -> a
minOr d xs = if null xs then d else minimum xs

-- リストの i 番目を f で変える
modifyAt :: Int -> (a -> a) -> [a] -> [a]
modifyAt i f xs = [if k == i then f x else x | (k, x) <- zip [0 ..] xs]

setAt :: Int -> a -> [a] -> [a]
setAt i v = modifyAt i (const v)

-- 長さ n までに（古いものから捨てる。p5.js 版の push → shift）
pushCap :: Int -> a -> [a] -> [a]
pushCap n v xs = let ys = xs ++ [v] in if length ys > n then drop (length ys - n) ys else ys

zip4' :: [a] -> [b] -> [c] -> [d] -> [(a, b, c, d)]
zip4' (a : as) (b : bs) (c : cs) (d : ds) = (a, b, c, d) : zip4' as bs cs ds
zip4' _ _ _ _ = []

zipWith4' :: (a -> b -> c -> d -> e) -> [a] -> [b] -> [c] -> [d] -> [e]
zipWith4' f as bs cs ds = [ f a b c d | (a, b, c, d) <- zip4' as bs cs ds ]

forceL :: [Double] -> [Double]
forceL xs = foldl' (flip seq) () xs `seq` xs

-- 最初にいちばん大きい値の番号（同点なら小さい番号）
argMax :: [Double] -> Int
argMax xs = fst (foldl' (\(bi, bv) (i, v) -> if v > bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))

-- 数を書く（p5.js 版の fmtN：toFixed(d)、"-0.00" は "0.00" に。∞ は画面では inf）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "-" else "") ++ fixedDigits n d
  where n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer

fixedDigits :: Integer -> Int -> String
fixedDigits n d =
  let ds = show n
      padded = replicate (d + 1 - length ds) '0' ++ ds
      (ip, fp) = splitAt (length padded - d) padded
  in if d > 0 then ip ++ "." ++ fp else ip

-- v.toFixed(d) そのまま（−0.0000 も残す）
toFixed :: Double -> Int -> String
toFixed v d
  | not (isFin v) = jsNum v
  | otherwise = (if v < 0 then "-" else "") ++ fixedDigits (floor (toRational (abs v) * 10 ^ d + 1 / 2)) d

-- v.toExponential(d)（例 6.7e-9）
toExpN :: Int -> Double -> String
toExpN d v
  | not (isFin v) = jsNum v
  | v == 0 = "0" ++ (if d > 0 then "." ++ replicate d '0' else "") ++ "e+0"
  | otherwise =
      let a = toRational (abs v)
          top = 10 ^ (d + 1) :: Integer
          e0 = floor (logBase 10 (abs v)) :: Int
          pick e = (floor (a / (10 ^^ (e - d)) + 1 / 2) :: Integer, e)
          (n1, e1) = let (n, e) = pick e0 in if n >= top then pick (e0 + 1) else if n < top `div` 10 then pick (e0 - 1) else (n, e)
          (n2, e2) = if n1 >= top then (n1 `div` 10, e1 + 1) else (n1, e1)
          ds = show n2
      in (if v < 0 then "-" else "") ++ take 1 ds ++ (if d > 0 then "." ++ drop 1 ds else "") ++ "e" ++ (if e2 >= 0 then "+" else "-") ++ show (abs e2)

-- JavaScript の数の書き方（String(v)：いちばん短い 10 進数）
jsNum :: Double -> String
jsNum v
  | isNaN v = "NaN"
  | isInfinite v = if v > 0 then "Infinity" else "-Infinity"
  | v == 0 = "0"
  | v < 0 = '-' : jsNum (negate v)
  | otherwise =
      let (ds0, e) = floatToDigits 10 v
          ds = concatMap show ds0
          k = length ds
      in if e >= k && e <= 21 then ds ++ replicate (e - k) '0'
         else if e > 0 && e <= 21 then take e ds ++ "." ++ drop e ds
         else if e > -6 && e <= 0 then "0." ++ replicate (negate e) '0' ++ ds
         else take 1 ds ++ (if k > 1 then "." ++ drop 1 ds else "") ++ "e" ++ (if e - 1 >= 0 then "+" else "-") ++ show (abs (e - 1))

-- +v.toPrecision(k)（有効数字 k 桁に丸めた数）と、その書き方（目盛りの数）
roundPrec :: Int -> Double -> Double
roundPrec k v
  | not (isFin v) || v == 0 = 0
  | otherwise =
      let a = toRational (abs v)
          e0 = floor (logBase 10 (abs v)) :: Int
          top = 10 ^ k :: Integer
          pick e = (floor (a / (10 ^^ (e - k + 1)) + 1 / 2) :: Integer, e)
          (n1, e1) = let (n, e) = pick e0 in if n >= top then pick (e0 + 1) else if n < top `div` 10 then pick (e0 - 1) else (n, e)
          (n2, e2) = if n1 >= top then (n1 `div` 10, e1 + 1) else (n1, e1)
          r = fromRational (fromIntegral n2 * 10 ^^ (e2 - k + 1)) :: Double
      in if v < 0 then negate r else r

precN :: Int -> Double -> String
precN k = jsNum . roundPrec k

-- ---- 種つきの乱数（同じ種なら毎回同じ列 → 実験をくり返せる。p5.js 版の mulberry32 と同じ）
newtype Rng = Rng Word32

rndOut :: Word32 -> Double
rndOut a =
  let t1 = (a `xor` (a `shiftR` 15)) * (a .|. 1)
      t2 = t1 `xor` (t1 + (t1 `xor` (t1 `shiftR` 7)) * (t1 .|. 61))
  in fromIntegral (t2 `xor` (t2 `shiftR` 14)) / 4294967296

-- 乱数を順に引く計算（p5.js 版で rnd() を呼ぶ順をそのまま書ける）。状態 = いまの乱数の列
newtype R a = R { runR :: Rng -> (a, Rng) }

instance Functor R where
  fmap f (R g) = R (\s -> case g s of (a, !s') -> (f a, s'))
instance Applicative R where
  pure a = R (\s -> (a, s))
  R f <*> R g = R (\s -> case f s of (h, !s1) -> case g s1 of (a, !s2) -> (h a, s2))
instance Monad R where
  R g >>= k = R (\s -> case g s of (a, !s1) -> runR (k a) s1)

-- seedRng(s)：列を種 s から始め直す（0 なら 1）
seedRng :: Int -> R ()
seedRng s = R (\_ -> ((), rngOf s))

rngOf :: Int -> Rng
rngOf s = let w = fromIntegral s :: Word32 in Rng (if w == 0 then 1 else w)

-- 種 s から始めて結果だけ
withSeed :: Int -> R a -> a
withSeed s m = fst (runR m (rngOf s))

-- 乱数の列 g で計算して、(結果, 進んだ列)
runWith :: Rng -> R a -> (a, Rng)
runWith g m = runR m g

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\(Rng s) -> let a = s + 0x6d2b79f5 in (rndOut a, Rng a))

rndInt :: Int -> Int -> R Int                 -- a〜b の整数
rndInt a b = do u <- rnd; pure (a + floor (u * i2d (b - a + 1)))

-- 標準正規分布（ボックス-ミュラー、u = 1 − rnd() なので log(0) にならない）
randn :: R Double
randn = do
  u0 <- rnd
  v <- rnd
  let u = 1 - u0
  pure (sqrt (-2 * log u) * cos (2 * pi * v))

-- 確率 p !! i で i を返す（rnd() を 1 回だけ引く）
sampleFrom :: [Double] -> R Int
sampleFrom p = do
  u0 <- rnd
  let u = u0 * sumOf p
      go _ _ [] = length p - 1
      go i c (v : vs) = let c' = c + v in if u < c' then i else go (i + 1) c' vs
  pure (go 0 0 p)

-- n 回くり返して結果を順に集める（1 回ずつ状態を進める）
replicateR :: Int -> R a -> R [a]
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

-- 乱数を使う左たたみ込み（JavaScript の for で状態を書きかえていく計算）
foldlR :: (b -> a -> R b) -> b -> [a] -> R b
foldlR f = go
  where go !acc [] = pure acc
        go !acc (x : xs) = f acc x >>= \a -> go a xs

-- ---- グラフの道具：G { 左上 x y, 幅 w, 高さ h, x の範囲 x0〜x1, y の範囲 y0〜y1 }
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX :: G -> Double -> Float
gX g v = gx g + f2 (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g

gY :: G -> Double -> Float
gY g v = gy g + gh g - f2 (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

-- 枠と目盛り（目盛りの数は有効数字 4 桁）、x 軸と y 軸の名前
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures
  [ Color (col linec) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , Pictures [ sayT (precN 4 v) (gX g v) (gy g + gh g + 4) 14 (col dimc) True | v <- xt ]
  , Pictures [ sayRM (precN 4 v) (gx g - 5) (gY g v) 14 (col dimc) | v <- yt ]
  , sayR xl (gx g + gw g) (gy g + gh g + 34) 14 (col ink)
  , say yl (gx g) (gy g - 8) 14 (col ink) ]

-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> thickPath w pts
  _ -> Blank

-- arr !! i を x = i に。長いときは間引いて 600 点まで
drawCurve :: G -> [Double] -> RGB -> Float -> Picture
drawCurve g arr c sw = drawCurveX g arr c sw i2d

-- arr !! i を x = xOf i に
drawCurveX :: G -> [Double] -> RGB -> Float -> (Int -> Double) -> Picture
drawCurveX g arr c sw xOf =
  let n = length arr
      stride = max 1 ((n + 599) `div` 600)
      pts = [ (gX g (xOf i), gY g v) | (i, v) <- zip [0 ..] arr, i `mod` stride == 0, isFin v ]
  in Color (col c) (polyline sw pts)

-- 凡例：items = [(色, 名前)]
legend :: Float -> Float -> [(RGB, String)] -> Picture
legend x y items = Pictures [ Pictures [ Color (col c) (rectTL x (yy - 5) 16 10), sayLM s (x + 22) yy 14 (col ink) ] | (k, (c, s)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]

-- 矢印（太さ sw、頭の大きさ hs）
arrowLine :: Float -> Color -> (Float, Float) -> (Float, Float) -> Float -> Picture
arrowLine sw c (x1, y1) (x2, y2) hs =
  let l0 = hyp (x2 - x1) (y2 - y1)
      l = if l0 == 0 then 1 else l0
      ux = (x2 - x1) / l
      uy = (y2 - y1) / l
  in Color c (Pictures [ lineW sw (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
                       , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ])

hyp :: Float -> Float -> Float
hyp a b = sqrt (a * a + b * b)

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- 画面の文字は ASCII だけ（∞ や − などは近い ASCII に直す）
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '∞' -> "inf"; '−' -> "-"; '×' -> "x"; '≈' -> "~"; '≤' -> "<="; '≥' -> ">="; '→' -> "->"; '←' -> "<-"
          '·' -> "."; '…' -> "..."; '✓' -> "OK"; '✗' -> "x"; 'π' -> "pi"; 'α' -> "a"; 'β' -> "b"; 'θ' -> "th"
          'ω' -> "w"; 'τ' -> "tau"; 'Δ' -> "d"; '°' -> " deg"; '²' -> "^2"; 'μ' -> "mu"; '±' -> "+-"
          _ -> [c]

-- 左下が (x, y) の文字（y は文字の下の線 = BASELINE）
say :: String -> Float -> Float -> Float -> Color -> Picture
say s x y size c = Translate x y (Scale 1 (-1) (label 0 0 size c (asciiText s)))

-- 中央揃え・右揃えの文字（y は文字の下の線）
sayC, sayR :: String -> Float -> Float -> Float -> Color -> Picture
sayC s x y size c = say s (x - textW s size / 2) y size c
sayR s x y size c = say s (x - textW s size) y size c

-- 上下も中央に（textAlign(CENTER, CENTER)）
sayM :: String -> Float -> Float -> Float -> Color -> Picture
sayM s x y size c = sayC s x (y + size * 0.4) size c

-- 左揃え・右揃えで上下は中央（textAlign(LEFT, CENTER)、(RIGHT, CENTER)）
sayLM, sayRM :: String -> Float -> Float -> Float -> Color -> Picture
sayLM s x y size c = say s x (y + size * 0.4) size c
sayRM s x y size c = sayR s x (y + size * 0.4) size c

-- 上が y の文字（textAlign(…, TOP)）。center = True なら中央揃え
sayT :: String -> Float -> Float -> Float -> Color -> Bool -> Picture
sayT s x y size c center = (if center then sayC else say) s x (y + size * 0.85) size c

-- p5.js 版の note(s, x, y, 色, 大きさ)：左揃え・BASELINE（大きさは 14 より小さくしない）
note :: String -> Float -> Float -> RGB -> Float -> Picture
note s x y c sz = say s x y (max 14 sz) (col c)

textW :: String -> Float -> Float             -- 文字の幅（だいたい）
textW s size = fromIntegral (length (asciiText s)) * size * 0.72

-- 幅 w に収まるように単語の切れ目で折り返す（単語の間の空白の数はそのまま）
wrapText :: Float -> Float -> String -> [String]
wrapText w size s = concatMap wrapLine (lines s)
  where
    wrapLine ln = go "" (toks (dropWhile (== ' ') ln))
    -- (単語, うしろの空白)
    toks str = case break (== ' ') str of
      ("", _) -> []
      (wd, rest) -> let (sp, rest') = span (== ' ') rest in (wd, sp) : toks rest'
    go cur [] = [cur | not (null cur)]
    go cur ((wd, sp) : ts) =
      let cand = cur ++ wd
      in if null cur || textW cand size <= w then go' cand sp ts else trimR cur : go' wd sp ts
    go' cur sp ts = if null ts then [cur] else go (cur ++ sp) ts
    trimR = reverse . dropWhile (== ' ') . reverse

-- 中心 (x, y)、直径 d の円（p5.js の circle）
circleAt :: Float -> Float -> Float -> Picture
circleAt x y d = Translate x y (disc (max 0 d / 2))

-- 直径 d、太さ wt の輪
ringAt :: Float -> Float -> Float -> Float -> Picture
ringAt x y d wt = Translate x y (ring (max 0 d / 2) wt)

-- 左上が (x, y) の塗りつぶした長方形
rectTL :: Float -> Float -> Float -> Float -> Picture
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

-- 左上が (x, y) の長方形の枠（太さ wt）
frameTL :: Float -> Float -> Float -> Float -> Float -> Picture
frameTL wt x y w h = thickPath wt [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y - wt / 2)]

-- 太さ wt の線分
lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture
lineW = thickLine

-- 点 (x, y) が長方形 (bx, by, bw, bh) の中か（左上を含み、右下を含まない）
inBox :: (Float, Float) -> (Float, Float, Float, Float) -> Bool
inBox (mx, my) (bx, by, bw, bh) = mx >= bx && mx < bx + bw && my >= by && my < by + bh

-- パネル（p5.js 版の角の丸い長方形）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Color (col panelc) (rectTL x y w h)

-- 左上の見出しと操作の説明（説明は幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (say t 30 38 22 (col ink) : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])

-- ---- 自己テストの道具
near :: Double -> Double -> Double -> Bool
near a b tol = isFin a && abs (a - b) <= tol

noNaN :: [Double] -> Bool                     -- NaN がない（∞ はよい）
noNaN = not . any isNaN

-- 結果を端末に出す（テスト中は失敗した項目とまとめの 1 行だけ）
printSelfTest :: [(String, Bool)] -> IO ()
printSelfTest rs = do
  hSetEncoding stdout utf8
  quiet <- lookupEnv "ART_TEST"
  let shown = if quiet == Nothing then rs else filter (not . snd) rs
  mapM_ (\(nm, ok) -> putStrLn ((if ok then "OK    " else "FAIL  ") ++ nm)) shown
  putStrLn (selfTestLine rs)

selfTestLine :: [(String, Bool)] -> String
selfTestLine rs = "Self-test " ++ (if all snd rs then "OK " else "FAIL ") ++ show (length (filter snd rs)) ++ " / " ++ show (length rs)

-- 右下に小さく（p5.js 版の drawSelfTest）
drawSelfTest :: Env -> [(String, Bool)] -> Picture
drawSelfTest env rs = drawSelfTestAt (envW env - 210) (envH env - 14) rs

drawSelfTestAt :: Float -> Float -> [(String, Bool)] -> Picture
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col okc else col crim)
