-- ============================================
-- 06 取り除きすぎに注意 ─ 心電図（模型、fs = 1000 Hz）に、呼吸による基線のゆれ（0.25 Hz、0.3 mV）と筋電のような高周波雑音（0.05 mV）を足す。
-- ハイパス（0.05 / 0.5 / 5 Hz）でゆれを、ローパス（150 / 40 / 15 Hz）で高周波雑音を取る。どちらも 2 次の IIR（RBJ の式、Q = 0.707）を 1 サンプルずつ計算。
-- 遮断周波数を心電図の成分の中まで入れると、雑音は減るが波形そのものがゆがむ：5 Hz のハイパスは T 波と ST 部分を、15 Hz のローパスは R 波をこわす
-- ← → ハイパスの遮断周波数　↑↓ ローパスの遮断周波数　スペース 止める／動かす　S 画面を保存（SVG）　（フィルタの基本はシリーズ 5）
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

fs06, pre06, dur06, wander06, emg06, q06 :: Double
fs06 = 1000                                   -- ★ サンプリング周波数（Hz）
pre06 = 20                                    -- ★ 助走（秒。フィルタが落ち着くまで捨てる分）
dur06 = 10                                    -- ★ 見せる長さ（秒）
wander06 = 0.3                                -- ★ 基線のゆれの大きさ（mV）
emg06 = 0.05                                  -- ★ 高周波雑音の RMS（mV）
q06 = sqrt 0.5                                -- フィルタの Q（0.707）

hps06, lps06 :: [Double]
hps06 = [0, 0.05, 0.5, 5]                     -- ★ ハイパスの遮断周波数（Hz。0 = なし）
lps06 = [0, 150, 40, 15]                      -- ★ ローパスの遮断周波数（Hz。0 = なし）

data World = World
  { wHi, wLi :: !Int, wRun :: !Bool, wT :: !Double
  , wOut :: !(U.Vector Double), wRemW, wRemE :: !Double, wMf :: !Shape, wZoomA, wZoomB :: !(U.Vector Double) }

data Shape = Shape { sR, sST, sTw :: !Double, sK :: !Int }   -- R の高さ、ST のずれ、T の高さ（mV）、拍の数

world0 :: World
world0 = rebuild06 (World 2 2 True 0 U.empty 1 1 (Shape 0 0 0 0) U.empty U.empty)

main :: IO ()
main = runSketch (sketch "96-06 High-pass and low-pass" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure world0
  , skStep  = \_ dt w -> pure (if wRun w then w { wT = (wT w + realToFrac dt) `mod'` (dur06 - 4) } else w)
  , skDraw  = draw
  , skEvent = event }

-- きれいな心電図・基線のゆれ・高周波雑音を別々に作る（助走つき）
beats06 :: [Double]
beats06 = beatTimes (pre06 + dur06) 72 0.03 6

clean06, wand06, emgPart06, in06 :: U.Vector Double
clean06 = ecgWave n06 fs06 beats06
wand06 = U.generate n06 (\i -> wander06 * sin ((2 * pi * 0.25 * i2d i) / fs06))
emgPart06 = U.map (emg06 *) (emgNoise n06 fs06 66)
in06 = U.zipWith3 (\c w e -> c + w + e) clean06 wand06 emgPart06

n06, iPre, nShow :: Int
n06 = floorI (fs06 * (pre06 + dur06))
iPre = floorI (pre06 * fs06)                  -- 見せる区間の最初の番号
nShow = floorI (dur06 * fs06)                 -- 見せる区間の点の数

hpOf, lpOf :: Double -> BQ
hpOf f = bqMake HP fs06 f q06
lpOf f = bqMake LP fs06 f q06

chain06 :: Double -> Double -> U.Vector Double -> U.Vector Double   -- ハイパス → ローパス の順に通す（0 なら通さない）
chain06 hf lf = pass lf lpOf . pass hf hpOf
  where pass f make x = if f > 0 then bqWarm (make f) x else x

chainMag :: Double -> Double -> Double -> Double
chainMag hf lf f = (if hf > 0 then bqMag (hpOf hf) f fs06 else 1) * (if lf > 0 then bqMag (lpOf lf) f fs06 else 1)

-- 見せる区間の拍の平均。PQ 部分（R の 90 ms 前）を 0 として、R の高さ・ST のずれ（R の 100 ms 後）・T の高さ（mV）
beatMeasure :: U.Vector Double -> Shape
beatMeasure y = Shape (meanOf [ a | (a, _, _) <- ms ]) (meanOf [ b | (_, b, _) <- ms ]) (meanOf [ c | (_, _, c) <- ms ]) (length ms)
  where
    ms = [ (top (i - 20) (i + 40) - b, ix y (i + 100) - b, top (i + 150) (i + 350) - b)
         | tb <- beats06, tb > pre06 + 0.5, tb < pre06 + dur06 - 0.7, let i = jsRound (tb * fs06), let b = ix y (i - 90) ]
    top a z = U.foldl' max (-1 / 0) (U.slice a (z - a + 1) y)

shapeC :: Shape                               -- もとの心電図の形
shapeC = beatMeasure clean06

rebuild06 :: World -> World
rebuild06 w = w { wOut = chain06 hf lf in06, wRemW = left wand06, wRemE = left emgPart06, wMf = beatMeasure outC, wZoomA = zoomOf clean06, wZoomB = zoomOf outC }
  where
    (hf, lf) = cutOf w
    outC = chain06 hf lf clean06
    left x = remaining hf lf x
    ib = jsRound (headOr (pre06 + 5) (filter (> pre06 + 4) beats06) * fs06)     -- 1 拍の拡大：PQ 部分を 0 にそろえて重ねる
    zoomOf y = U.map (subtract (ix y (ib - 90))) (U.slice (ib - 300) 800 y)

remaining :: Double -> Double -> U.Vector Double -> Double   -- 雑音がもとの大きさの何倍残るか
remaining hf lf x = rmsIn iPre nShow (chain06 hf lf x) / rmsIn iPre nShow x

cutOf :: World -> (Double, Double)
cutOf w = (at' hps06 (wHi w) 0, at' lps06 (wLi w) 0)

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Do not filter too much: removing noise also bends the waveform"
      ("<- ->: high-pass = " ++ fcName hf ++ "    Up/Down: low-pass = " ++ fcName lf ++ "    Space: stop / go    S: save    fs = " ++ showNum fs06 ++ " Hz, 2nd-order IIR (Q = 0.707)    (basics: series 5)")
  , plotAxes gA "time (s)" "input: ECG model + 0.25 Hz wander + high-frequency noise (mV)" tk [-0.5, 0, 0.5, 1]
  , drawTrace gA in06 amberC 1.2 i0 nW fs06 t0
  , plotAxes gB "time (s)" "output: after the filters (mV)   grey = the original ECG" tk [-0.5, 0, 0.5, 1]
  , drawTrace gB clean06 dimC 1 i0 nW fs06 t0
  , drawTrace gB (wOut w) greenC 1.5 i0 nW fs06 t0
  -- 左下：周波数特性（同じ係数から。横軸は対数）
  , plotAxes gH "frequency (Hz, log)" "gain 20 log10|H(f)| (dB)   amber = ECG band, 0.05-150 Hz" [0.01, 0.1, 1, 10, 100] [-40, -30, -20, -10, 0]
  , Color (colA 26 amberC) (rectTL (gX gH 0.05) (gy gH) (gX gH 150 - gX gH 0.05) (gh gH))
  , curveXY gH greenC 2 [ (f, 20 * log10 (max 1e-6 (chainMag hf lf f))) | k <- [0 .. 300 :: Int], let f = 0.01 * 50000 ** (i2d k / 300) ]
  , vLine gH (col cyanC) 1 0.25
  , note "wander 0.25 Hz" (gX gH 0.25 + 4) (gy gH + gh gH - 8) cyanC
  -- 右上：1 拍の拡大（雑音なしの心電図だけを通したもの = フィルタによるゆがみ）
  , plotAxes gZ "time from the R wave (s)" "one beat (mV): clean ECG, same filters" [-0.2, 0, 0.2, 0.4] [-0.4, 0, 0.4, 0.8]
  , drawTrace gZ (wZoomA w) dimC 1.5 0 800 fs06 (-0.3)
  , drawTrace gZ (wZoomB w) greenC 2 0 800 fs06 (-0.3)
  , Color (col roseC) (lineW 1 (gX gZ 0.1, gy gZ + gh gZ * 0.45) (gX gZ 0.1, gy gZ + gh gZ * 0.9))
  , note "ST" (gX gZ 0.1 + 4) (gy gZ + gh gZ * 0.5) roseC
  , legend 1060 145 [(dimC, "original"), (greenC, "filtered")]
  -- 右下：数字
  , note "distortion (from the PQ part, mean of beats)" tx ty inkC
  , note "original" (tx + 90) (ty + 24) dimC, note "filtered" (tx + 210) (ty + 24) dimC
  , Pictures (zipWith row [0 ..] [("R wave", sR, 0.05), ("ST shift", sST, 0.02), ("T wave", sTw, 0.03)])
  , note "noise that is left" tx (ty + 146) inkC
  , note ("wander   " ++ fmtN (100 * wRemW w) 1 ++ " %  -> " ++ fmtN (1000 * wander06 * sqrt 0.5 * wRemW w) 0 ++ " uV RMS") tx (ty + 170) (if wRemW w < 0.3 then greenC else amberC)
  , note ("high freq " ++ fmtN (100 * wRemE w) 1 ++ " %  -> " ++ fmtN (1000 * emg06 * wRemE w) 0 ++ " uV RMS") tx (ty + 192) (if wRemE w < 0.3 then greenC else amberC)
  , notes 70 728 19 dimC
      [ "A high-pass stops DC completely, so the mean of the output is 0. We want the cutoff between noise and signal,"
      , "but the ECG spreads over 0.05-150 Hz: cutting where they overlap always shaves the signal"
      , "a little too (numbers for this model)." ]
  , drawSelfTest env selfTest ]
  where
    (hf, lf) = cutOf w
    fcName f = if f > 0 then showNum f ++ " Hz" else "none"
    k0 = floorI (wT w * fs06)
    i0 = iPre + k0
    nW = 4000
    t0 = i2d k0 / fs06
    tk = [ i2d (ceilI t0) + k | k <- [0 .. 3] ]
    gA = graph 70 125 640 130 t0 (t0 + 4) (-0.7) 1.5
    gB = graph 70 320 640 130 t0 (t0 + 4) (-0.7) 1.5
    gH = logX (graph 70 515 640 150 0.01 500 (-40) 6)
    gZ = graph 800 125 420 250 (-0.3) 0.5 (-0.45) 1.1
    tx = 800
    ty = 448
    row k (nm, f, tol) =
      let a = f shapeC
          b = f (wMf w)
          bad = abs (b - a) > tol
          y = ty + 50 + i2f k * 24
      in Pictures [note nm tx y inkC, note (fmtN a 3) (tx + 100) y dimC, note (fmtN b 3 ++ " mV" ++ (if bad then " <- distorted" else "")) (tx + 210) y (if bad then roseC else greenC)]

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just KR -> new w { wHi = min (length hps06 - 1) (wHi w + 1) }
  Just KL -> new w { wHi = max 0 (wHi w - 1) }
  Just KU -> new w { wLi = min (length lps06 - 1) (wLi w + 1) }
  Just KD -> new w { wLi = max 0 (wLi w - 1) }
  Just (KC ' ') -> pure w { wRun = not (wRun w) }
  Just (KC 's') -> saveSvg "highpass_lowpass" env (draw env w) >> pure w
  _ -> pure w
  where new = pure . rebuild06

-- ---------- やってみよう ----------
-- 1. ハイパスを「なし → 0.05 → 0.5 → 5 Hz」と上げよう。基線のゆれが消えるのはどこから？ そのとき T 波と ST はどうなった？
-- 2. ローパスを 15 Hz にすると高周波雑音はほとんど消える。かわりに R 波の高さは何 % になった？
-- 3. ゆれ（0.25 Hz）も心電図の成分（0.05 Hz〜）も同じあたりにある。「全部は取れない」ことを周波数特性の図で説明しよう
-- 4. ★ wander06 を 1.0 にしてみよう。0.5 Hz のハイパスで残るゆれは何 µV？ 2 回通す（4 次にする）とどうなるだろう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("ハイパスは直流を通さない（3 つとも |H(0)| < 1e-9）。ローパスは直流をそのまま通す（|H(0)| = 1）", all (\f -> bqMag (hpOf f) 0 fs06 < 1e-9) hs && all (\f -> near (bqMag (lpOf f) 0 fs06) 1 1e-9) ls)
  , ("遮断周波数では |H| = 0.707（−3 dB、6 つとも ± 1e-6）", all (\f -> near (bqMag (hpOf f) f fs06) (sqrt 0.5) 1e-6) hs && all (\f -> near (bqMag (lpOf f) f fs06) (sqrt 0.5) 1e-6) ls)
  , ("1 Hz の正弦波を 0.5 Hz のハイパスに実際に通した大きさの比 = 係数から計算した |H(1)|（" ++ fmtN g 4 ++ "、差 < 1e-3）", near g (bqMag (hpOf 0.5) 1 fs06) 1e-3 && g > 0.9 && g < 1)
  , ("ローパスを下げるほど R 波が低くなる：150 Hz " ++ fmtN r150 3 ++ " > 40 Hz " ++ fmtN r40 3 ++ " > 15 Hz " ++ fmtN r15 3 ++ " mV（150 Hz ならもとの 99 % 以上、15 Hz は 85 % 未満）", sK m0 >= 8 && r150 > 0.99 * sR m0 && r150 > r40 && r40 > r15 && r15 < 0.85 * sR m0)
  , ("ハイパス 0.05 Hz は波形をほぼ変えない（R・ST・T の差 < 0.01 mV）。5 Hz は T 波を半分以下にし、ST を 0.03 mV 以上ずらす", all (\f -> abs (f h005 - f m0) < 0.01) [sR, sST, sTw] && sTw h5 < 0.5 * sTw m0 && abs (sST h5 - sST m0) > 0.03)
  , ("基線のゆれ（0.25 Hz）：0.05 Hz のハイパスでは 95 % 以上残り、0.5 Hz で 30 % 未満、5 Hz で 1 % 未満", rw 0.05 > 0.95 && rw 0.5 < 0.3 && rw 0.5 > 0.15 && rw 5 < 0.01)
  , ("高周波雑音：ローパスを下げるほど減る（150 Hz > 40 Hz > 15 Hz、15 Hz で 15 % 未満）", re 150 < 1 && re 150 > re 40 && re 40 > re 15 && re 15 < 0.15) ]
  where
    hs = [0.05, 0.5, 5]
    ls = [150, 40, 15]
    x = U.generate 12000 (\i -> sin ((2 * pi * 1 * i2d i) / fs06))
    g = rmsIn 6000 6000 (bqRun (hpOf 0.5) x) / rmsIn 6000 6000 x
    m0 = shapeC
    shapeAt hf lf = beatMeasure (chain06 hf lf clean06)
    r150 = sR (shapeAt 0 150)
    r40 = sR (shapeAt 0 40)
    r15 = sR (shapeAt 0 15)
    h005 = shapeAt 0.05 0
    h5 = shapeAt 5 0
    rw hf = remaining hf 0 wand06
    re lf = remaining 0 lf emgPart06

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

cyanC :: RGB
cyanC = (102, 204, 238)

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

log10 :: Double -> Double
log10 v = logBase 10 v

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else foldl' (+) 0 xs / i2d (length xs)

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

whiteNoise :: Int -> Int -> U.Vector Double   -- 平均 0・分散 1 の白色雑音（n 点、種 seed）
whiteNoise n seed = U.generate n (gaussAt (seedOf seed))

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

ecgWave :: Int -> Double -> [Double] -> U.Vector Double   -- サンプリング周波数 fs で n 点（mV）
ecgWave n fs beats = U.accum (+) (U.replicate n 0)
  [ (i, ecgBeat (i2d i / fs - tb)) | tb <- beats, i <- [max 0 (ceilI ((tb - 0.4) * fs)) .. min (n - 1) (floorI ((tb + 0.6) * fs))] ]

-- ---- 2 次の IIR フィルタ（バイカッド）。係数は RBJ の式。y[n] = b0·x[n] + b1·x[n−1] + b2·x[n−2] − a1·y[n−1] − a2·y[n−2]
data BQ = BQ { b0, b1, b2, a1, a2 :: !Double }
data Kind = LP | HP | BP | Notch              -- ローパス、ハイパス、バンドパス（山の高さ 1）、ノッチ

bqMake :: Kind -> Double -> Double -> Double -> BQ
bqMake kind fs f0 q = BQ (n0 / d0) (n1 / d0) (n2 / d0) ((-2 * cw) / d0) ((1 - al) / d0)
  where
    w = (2 * pi * f0) / fs
    cw = cos w
    al = sin w / (2 * q)
    d0 = 1 + al
    (n0, n1, n2) = case kind of
      LP -> ((1 - cw) / 2, 1 - cw, (1 - cw) / 2)
      HP -> ((1 + cw) / 2, negate (1 + cw), (1 + cw) / 2)
      BP -> (al, 0, negate al)
      Notch -> (1, -2 * cw, 1)

data Delay = Delay !Int !Double !Double       -- 次の番号と、2 つの記憶

-- 1 サンプルずつ計算（転置直接形 II）。bqRun は 0 から、bqWarm は x[0] がずっと続いていたものとして始める
bqRun, bqWarm :: BQ -> U.Vector Double -> U.Vector Double
bqRun c = bqFrom c 0 0
bqWarm c x = bqFrom c z1 z2 x
  where
    x0 = ix x 0
    y0 = (b0 c + b1 c + b2 c) / (1 + a1 c + a2 c) * x0
    z1 = y0 - b0 c * x0
    z2 = z1 - b1 c * x0 + a1 c * y0

bqFrom :: BQ -> Double -> Double -> U.Vector Double -> U.Vector Double
bqFrom (BQ c0 c1 c2 d1 d2) s1 s2 x = U.unfoldrExactN (U.length x) step (Delay 0 s1 s2)
  where step (Delay i z1 z2) = let v = U.unsafeIndex x i
                                   o = c0 * v + z1
                               in (o, Delay (i + 1) (c1 * v - d1 * o + z2) (c2 * v - d2 * o))

-- 周波数 f での通しやすさ |H(f)|（上と同じ係数から計算）
bqMag :: BQ -> Double -> Double -> Double
bqMag c f fs = sqrt ((nr * nr + ni * ni) / (dr * dr + di * di))
  where
    w = (2 * pi * f) / fs
    nr = b0 c + b1 c * cos w + b2 c * cos (2 * w)
    ni = negate (b1 c * sin w + b2 c * sin (2 * w))
    dr = 1 + a1 c * cos w + a2 c * cos (2 * w)
    di = negate (a1 c * sin w + a2 c * sin (2 * w))

-- ---- 大きさをはかる道具
rmsOf :: U.Vector Double -> Double
rmsOf a = if U.null a then 0 else sqrt (U.foldl' (\s v -> s + v * v) 0 a / i2d (U.length a))

rmsIn :: Int -> Int -> U.Vector Double -> Double   -- i0 番目から n 点だけの RMS
rmsIn i0 n = rmsOf . U.take n . U.drop i0

unitRms :: U.Vector Double -> U.Vector Double      -- RMS = 1 にそろえる
unitRms a = let r = rmsOf a in if r > 0 then U.map (/ r) a else a

-- ---- ほかの合成信号（模型）。どれも RMS = 1 にそろえて返すので、使う側で大きさ（mV・µV）を掛ける
emgNoise :: Int -> Double -> Int -> U.Vector Double   -- 筋電図らしい雑音：白色雑音を 20 Hz〜（fs の 0.45 倍か 450 Hz）の帯だけ通す
emgNoise n fs seed = unitRms (bqRun (bqMake LP fs (min 450 (0.45 * fs)) 0.707) (bqRun (bqMake HP fs 20 0.707) (whiteNoise n seed)))

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1、横・たてを対数にするか
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double, glx, gly :: !Bool }

graph :: Float -> Float -> Float -> Float -> Double -> Double -> Double -> Double -> G
graph x y w h x0 x1 y0 y1 = G x y w h x0 x1 y0 y1 False False

logX, logY :: G -> G                          -- 横軸・たて軸を対数に
logX g = g { glx = True }
logY g = g { gly = True }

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

legend :: Float -> Float -> [(RGB, String)] -> Picture   -- 凡例：[(色, 名前)]
legend x y items = Pictures
  [ Pictures [Color (col c) (lineW 3 (x, yy) (x + 18, yy)), say s (x + 26) (yy + 6) 14 (col inkC)]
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

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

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
