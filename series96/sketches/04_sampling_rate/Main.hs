-- ============================================
-- 04 サンプリングの速さ ─ 同じ心電図（模型。式で作るので、どの時刻の値も正確にわかる）を 1000 / 250 / 100 / 50 Hz で取り込む。
-- R 波は幅がせまい（山の σ = 11 ms）ので、サンプルの間隔が広いと頂点を取りそこね、高さが低く、時刻もずれて記録される。
-- ずれはサンプルが頂点のどこに当たるか（位置 φ）で変わるので、φ を 200 通り動かして平均と最悪を出す。
-- fs / 2 より高い周波数は、低い周波数に化ける（折り返し）：60 Hz のハムは fs = 50 Hz では 10 Hz に見える。標本化の基本はシリーズ 5
-- 1〜4 サンプリング周波数　H ハム 60 Hz を足す　スペース サンプルの位置を動かす／止める　← → 位置を 1 ms ずらす　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.|.))
import Data.Fixed (mod')
import Data.List (foldl')
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

fss04 :: [Double]                             -- ★ えらべるサンプリング周波数（Hz）
fss04 = [1000, 250, 100, 50]

humA04, humF04 :: Double
humA04 = 0.2                                  -- ★ ハムの大きさ（mV）
humF04 = 60                                   -- ★ ハムの周波数（Hz）

data World = World { wFi :: !Int, wHum, wRun :: !Bool, wPhi :: !Double }

world0 :: World
world0 = World 2 False True 0

main :: IO ()
main = runSketch (sketch "96-04 Sampling rate" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure world0
  , skStep  = \_ dt w -> pure (if wRun w then w { wPhi = (wPhi w + realToFrac dt * 0.004) `mod'` (1 / fsOf w) } else w)
  , skDraw  = draw
  , skEvent = event }

fsOf :: World -> Double
fsOf w = at' fss04 (wFi w) 100

beats04 :: [Double]
beats04 = beatTimes 4 72 0 1

-- 1 拍の式の本当の頂点（R 波）：(時刻（秒）, 高さ（mV）)。1 µs きざみで探す
truePeak :: (Double, Double)
truePeak = highest [ i2d k * 1e-6 | k <- [-2000 .. 2000] ]

highest :: [Double] -> (Double, Double)       -- いちばん高い時刻と高さ（同点なら先のほう）
highest = foldl' (\(!bt, !bv) t -> let v = ecgBeat t in if v > bv then (t, v) else (bt, bv)) (0, -1 / 0)

-- 位置 ph（秒）からサンプリングしたとき、R 波の近く（± 60 ms）でいちばん大きいサンプル
samplePeak :: Double -> Double -> (Double, Double)
samplePeak fs ph = highest [ ph + i2d k / fs | k <- [-m .. m] ]
  where m = ceilI (0.06 * fs) + 1

-- 位置を m 通りに変えたときの誤差：高さ（割合）の平均と最悪、時刻（秒）の平均と最悪
data Stats = Stats { hMean, hWorst, tMean, tWorst :: !Double, sCount :: !Int }

peakStats :: Double -> Int -> Stats
peakStats fs m = Stats (meanOf eh) (maximum (0 : eh)) (meanOf et) (maximum (0 : et)) (length eh)
  where
    (tp, vp) = truePeak
    got = [ samplePeak fs ((i2d j + 0.5) / i2d m / fs) | j <- [0 .. m - 1] ]
    eh = [ (vp - v) / vp | (_, v) <- got ]
    et = [ abs (t - tp) | (t, _) <- got ]

stats04 :: [Stats]
stats04 = map (`peakStats` 200) fss04

aliasHz :: Double -> Double -> Double         -- 周波数 f が、サンプリング周波数 fs で化ける先（0〜fs/2）
aliasHz f fs = abs (f - fs * i2d (jsRound (f / fs)))

sig04 :: Bool -> Double -> Double
sig04 hum t = ecgAt t beats04 + (if hum then humA04 * sin (2 * pi * humF04 * t) else 0)

dense04 :: Bool -> U.Vector Double            -- もとの信号（2000 Hz で細かく。描くため）
dense04 hum = if hum then withHum else plain
  where plain = U.generate 6001 (\i -> sig04 False (i2d i / 2000))
        withHum = U.generate 6001 (\i -> sig04 True (i2d i / 2000))

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Sampling rate: too slow, and the top of the R wave is missed"
      ("1-4: fs = " ++ showNum fs ++ " Hz (every " ++ fmtN (1000 * dt) 0 ++ " ms)    H: 60 Hz hum " ++ (if hum then "on" else "off")
        ++ "    Space: move / stop the sample position    <- ->: position = " ++ fmtN (1000 * phi) 1 ++ " ms    S: save    (basics: series 5)")
  -- 左上：3 秒ぶん
  , plotAxes gA "time (s)" ("grey = original (mV), green = sampled at " ++ showNum fs ++ " Hz") [0, 1, 2, 3] [-0.5, 0, 0.5, 1]
  , drawTrace gA (dense04 hum) dimC 1 0 6001 2000 0
  , drawTrace gA (U.generate nS (\k -> sig04 hum (phi + i2d k * dt))) greenC 1.5 0 nS fs phi
  -- 左下：1 拍を拡大
  , plotAxes gB "time from the R peak (ms)" "one beat: dots = samples, circle = recorded R peak" [-100, -50, 0, 50, 100, 150] [-0.5, 0, 0.5, 1]
  , curveXY gB dimC 1.5 [ (1000 * u, sig04 hum (tb + u)) | k <- [0 .. 600 :: Int], let u = -0.12 + i2d k * 0.0005 ]
  , curveXY gB greenC 1.5 [ (1000 * (t - tb), v) | (t, v) <- pts ]
  , if fs <= 250 then Pictures [ dotAt gB greenC 7 (1000 * (t - tb)) v | (t, v) <- pts ] else Blank
  , case best of
      Nothing -> Blank
      Just (t, v) -> Pictures
        [ Color (col amberC) (ringAt (gX gB (1000 * (t - tb))) (gY gB v) 16 2), hLine gB (colA 120 amberC) 1 v
        , note ("now: recorded R = " ++ fmtN v 3 ++ " mV " ++ (if hum then "(with hum)" else "(true " ++ fmtN vp 3 ++ " mV, " ++ fmtN (100 * (v - vp) / vp) 1 ++ " %)")
                 ++ ", time error " ++ fmtN (1000 * (t - tb - tp)) 1 ++ " ms") 70 640 amberC ]
  , notes 70 668 20 dimC
      [ showNum fs ++ " samples a second. Above fs / 2 = " ++ showNum (fs / 2) ++ " Hz nothing is recorded"
      , "correctly -> remove it with an analog low-pass before sampling." ]
  -- 右上：誤差の表（位置 200 通り）
  , note "R-wave error (200 sample positions, no hum)" bx (by - 8) inkC
  , panelBox bx by 440 215
  , notes (bx + 12) (by + 24) 0 dimC ["fs"], note "height, mean / worst" (bx + 70) (by + 24) dimC, note "time (ms)" (bx + 310) (by + 24) dimC
  , Pictures (zipWith3 row [0 ..] fss04 stats04)
  -- 右下：折り返し
  , plotAxes gC "time (ms)" ("aliasing: a 60 Hz sine sampled at " ++ showNum fs ++ " Hz") [0, 50, 100, 150, 200] [-1, 0, 1]
  , curveXY gC dimC 1 [ (i2d k * 0.5, sin (2 * pi * humF04 * i2d k * 0.0005)) | k <- [0 .. 400 :: Int] ]
  , curveXY gC roseC 1.5 ap
  , if fs <= 250 then Pictures [ dotAt gC roseC 6 x y | (x, y) <- ap ] else Blank
  , if humF04 < fs / 2
      then note ("60 Hz < fs / 2 = " ++ showNum (fs / 2) ++ " Hz -> stays 60 Hz") 780 632 greenC
      else notes 780 632 20 roseC ["60 Hz > fs / 2 = " ++ showNum (fs / 2) ++ " Hz -> looks like " ++ showNum (aliasHz humF04 fs) ++ " Hz", "|60 - " ++ showNum (fs * i2d (jsRound (humF04 / fs))) ++ "| = " ++ showNum (aliasHz humF04 fs)]
  , notes 780 676 20 dimC ["No filter can tell the alias from a real wave.", "H adds the hum on the left. Rule of thumb:", "ECG 0.05-150 Hz -> fs of 500 Hz or more"]
  , drawSelfTest env selfTest ]
  where
    fs = fsOf w
    dt = 1 / fs
    hum = wHum w
    phi = clampv (wPhi w) 0 (dt * 0.999999)
    (tp, vp) = truePeak
    gA = graph 70 125 640 150 0 3 (-0.6) 1.4
    gB = graph 70 345 640 230 (-120) 180 (-0.6) 1.4
    gC = graph 780 420 440 150 0 200 (-1.3) 1.3
    nS = floorI ((3 - phi) * fs) + 1
    tb = at' beats04 1 0.5
    pts = [ (t, sig04 hum t) | k <- [ceilI ((tb - 0.12 - phi) * fs) .. floorI ((tb + 0.18 - phi) * fs)], let t = phi + i2d k * dt ]
    best = foldl' (\b (t, v) -> if abs (t - tb) <= 0.06 && maybe True (\(_, bv) -> v > bv) b then Just (t, v) else b) Nothing pts
    bx = 780
    by = 125
    row k f s =
      let y = by + 58 + i2f k * 42
          c = if k == wFi w then greenC else inkC
      in Pictures [ if k == wFi w then Color (colA 28 greenC) (rectTL (bx + 4) (y - 22) 432 36) else Blank
                  , noteS 15 (showNum f) (bx + 12) y c
                  , note ("-" ++ fmtN (100 * hMean s) 2 ++ " / -" ++ fmtN (100 * hWorst s) 2 ++ " %") (bx + 70) y c
                  , note (fmtN (1000 * tMean s) 2 ++ " / " ++ fmtN (1000 * tWorst s) 2) (bx + 310) y c
                  , Color (col roseC) (rectTL (bx + 70) (y + 8) (160 * d2f (clampv (hWorst s / 0.4) 0 1)) 4) ]
    ap = [ (1000 * t, sin (2 * pi * humF04 * t)) | t <- takeWhile (<= 0.2 + 1e-9) [ i2d k * dt | k <- [0 ..] ] ]

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just (KC c) | c >= '1' && c <= '4' -> pure w { wFi = fromEnum c - fromEnum '1' }
  Just (KC 'h') -> pure w { wHum = not (wHum w) }
  Just (KC ' ') -> pure w { wRun = not (wRun w) }
  Just KR -> pure w { wPhi = (wPhi w + 0.001) `mod'` dt }
  Just KL -> pure w { wPhi = (wPhi w - 0.001 + dt) `mod'` dt }
  Just (KC 's') -> saveSvg "sampling_rate" env (draw env w) >> pure w
  _ -> pure w
  where dt = 1 / fsOf w

-- ---------- やってみよう ----------
-- 1. 4（50 Hz）にして、丸で囲んだ点の高さが動くのを見よう。いちばん低いとき、R 波は何 % 低く記録される？
-- 2. 1000 Hz と 250 Hz の「最悪」の高さの誤差は何倍ちがう？ 間隔が 4 倍になると誤差はおよそ何倍？（山の頂点は放物線に近い）
-- 3. H でハムを足して 3（100 Hz）と 4（50 Hz）をくらべよう。ハムはどんな速さのゆれに見える？ 計算と合う？
-- 4. ★ humF04 を 50 にして fs = 50 Hz で取り込むと、ハムはどう見える？（0 Hz に化ける = 一定のずれ）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("式の本当の R 波の頂点：高さ " ++ fmtN vp 4 ++ " mV、時刻は 0 から 0.2 ms 以内", vp > 0.99 && vp < 1.0 && abs tp < 2e-4)
  , ("高さの誤差は、fs が下がるほど平均も最悪も大きくなる（1000 → 250 → 100 → 50 Hz。位置 200 通り）", length stats04 == 4 && all ((== 200) . sCount) stats04 && rising hMean && rising hWorst)
  , ("1000 Hz の最悪は 0.2 % 未満（" ++ fmtN (100 * first) 3 ++ " %）、50 Hz の最悪は 30 % より大きい（" ++ fmtN (100 * final) 1 ++ " %）", first < 0.002 && first > 0 && final > 0.3 && final < 0.4)
  , ("最悪の高さの誤差 ≈ 1 − exp(−(1/(2·fs))² / (2σ²))（R 波の山だけの式。4 つとも差 0.01 以内）", and (zipWith (\f s -> near (hWorst s) (1 - exp (-0.5 * (0.5 / f / 0.011) ^ (2 :: Int))) 0.01) fss04 stats04))
  , ("時刻の誤差：最悪 ≈ 間隔の半分 1/(2·fs)、平均 ≈ 1/(4·fs)（4 つとも差 0.2 ms 以内）", and (zipWith (\f s -> near (tWorst s) (0.5 / f) 2e-4 && near (tMean s) (0.25 / f) 2e-4) fss04 stats04))
  , ("折り返しの式：60 Hz は fs = 50 → 10 Hz、100 → 40 Hz、250 と 1000 → 60 Hz のまま。50 Hz は fs = 50 で 0 Hz", map (aliasHz 60) [50, 100, 250, 1000] == [10, 40, 60, 60] && aliasHz 50 50 == 0)
  , ("サンプルの値で確かめる：fs = 50 Hz では 60 Hz と 10 Hz の正弦波は 200 点とも同じ値。fs = 100 Hz では 60 Hz = 向きが逆の 40 Hz", and [ near (tone 60 k 50) (tone 10 k 50) 1e-9 && near (tone 60 k 100) (negate (tone 40 k 100)) 1e-9 | k <- [0 .. 199] ]) ]
  where
    (tp, vp) = truePeak
    rising f = let v = map f stats04 in and (zipWith (<) v (drop 1 v))
    first = headOr 0 (map hWorst stats04)
    final = lastOr 0 (map hWorst stats04)
    tone f k fs = sin ((2 * pi * f * i2d k) / fs)

-- ==================================================
-- ここから下は「生体信号の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（計測器の画面：暗い緑の地、蛍光の緑の波形、こはく色の合図）
type RGB = (Float, Float, Float)

bgC :: RGB
bgC = (9, 20, 16)                             -- 背景

inkC :: RGB
inkC = (228, 238, 231)                        -- 文字

greenC :: RGB
greenC = (84, 232, 142)

amberC :: RGB
amberC = (255, 186, 66)

roseC :: RGB
roseC = (255, 112, 104)

dimC :: RGB
dimC = (146, 168, 156)

panelC :: RGB
panelC = (14, 30, 24)

lineC :: RGB
lineC = (44, 74, 62)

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

ceilI :: Double -> Int
ceilI v = ceiling (clampv v (-1e15) 1e15)

-- JavaScript の Math.round（.5 は大きいほうへ）
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else foldl' (+) 0 xs / i2d (length xs)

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

-- ---- 合成の心電図（模型）：1 拍 = P・Q・R・S・T の 5 つの山（ガウス関数）の和。高さは mV、時刻は R 波の頂点から（秒）
ecgBumps :: [(Double, Double, Double)]        -- (高さ, 中心, 幅 σ)
ecgBumps = [(0.15, -0.20, 0.025), (-0.10, -0.040, 0.010), (1.00, 0, 0.011), (-0.20, 0.035, 0.012), (0.30, 0.25, 0.045)]

ecgBeat :: Double -> Double
ecgBeat dt = foldl' (\v (a, c, s) -> let u = (dt - c) / s in if u > -6 && u < 6 then v + a * exp (-0.5 * u * u) else v) 0 ecgBumps

-- R 波の時刻の列（秒）。jitter = 間隔のゆらぎ（割合）。最初の拍は 0.5 秒
beatTimes :: Double -> Double -> Double -> Int -> [Double]
beatTimes dur bpm jitter seed = withSeed seed (go 0.5)
  where go t | t < dur - 0.45 = do
                 z <- randn
                 rest <- go (t + (60 / bpm) * (1 + jitter * clampv z (-2.5) 2.5))
                 pure (t : rest)
             | otherwise = pure []

ecgAt :: Double -> [Double] -> Double         -- 好きな時刻 t の値（mV）
ecgAt t beats = foldl' (+) 0 [ ecgBeat (t - tb) | tb <- beats, t - tb > -0.4, t - tb < 0.6 ]

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1、横・たてを対数にするか
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double, glx, gly :: !Bool }

graph :: Float -> Float -> Float -> Float -> Double -> Double -> Double -> Double -> G
graph x y w h x0 x1 y0 y1 = G x y w h x0 x1 y0 y1 False False

unitPos :: Bool -> Double -> Double -> Double -> Float
unitPos lg v a b = d2f (clampv (if lg then log (max v 1e-300 / a) / log (b / a) else (v - a) / (b - a)) (-0.02) 1.02)

gX, gY :: G -> Double -> Float
gX g v = gx g + unitPos (glx g) v (gx0 g) (gx1 g) * gw g
gY g v = gy g + gh g - unitPos (gly g) v (gy0 g) (gy1 g) * gh g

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

-- 値 (vx, vy) の位置に直径 d の点
dotAt :: G -> RGB -> Float -> Double -> Double -> Picture
dotAt g c d vx vy = Color (col c) (circleAt (gX g vx) (gY g vy) d)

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

-- 波形：arr[i0 .. i0+n) を、時刻 t0 + k/fs の位置に。点が多いときは画面の 1 列ごとに最小と最大を描く（とがった山を落とさない）
drawTrace :: G -> U.Vector Double -> RGB -> Float -> Int -> Int -> Double -> Double -> Picture
drawTrace g arr c sw i0 n0 fs t0 = Color (col c) (polyline sw (go 0))
  where
    n = max 0 (min n0 (U.length arr - i0))
    per = max 1 (floor (i2f n / (gw g * 1.5))) :: Int
    go k | k >= n = []
         | per == 1 = (x, gY g (U.unsafeIndex arr (i0 + k))) : go (k + 1)
         | otherwise = (x, gY g lo) : (x, gY g hi) : go (k + per)
      where
        x = gX g (t0 + i2d k / fs)
        part = U.slice (i0 + k) (min per (n - k)) arr
        lo = U.foldl' min (1 / 0) part
        hi = U.foldl' max (-1 / 0) part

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
asciiText = concatMap (\c -> case c of { '∞' -> "inf"; '−' -> "-"; 'µ' -> "u"; _ -> [c] })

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

-- 左上の見出しと操作の説明（幅に合わせて単語の切れ目で折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [say t 30 36 20 (col inkC), notes 30 60 18 dimC (wrapText (envW env - 60) s)]

wrapText :: Float -> String -> [String]
wrapText w = go "" . words
  where
    go cur [] = [cur | not (null cur)]
    go cur (wd : ws)
      | null cur = go wd ws
      | textW (cur ++ " " ++ wd) 14 <= w = go (cur ++ " " ++ wd) ws
      | otherwise = cur : go wd ws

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
drawSelfTest env rs = say (selfTestLine rs) (envW env - 210) (envH env - 14) 14 (col (if all snd rs then greenC else roseC))
