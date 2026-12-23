-- ============================================
-- 05 量子化のビット数 ─ AD 変換は、入力範囲 ±Vr を 2^b 個の段に分け、いちばん近い段の値に丸める（b = ビット数）。
-- 1 段の大きさは 1 LSB = 2·Vr / 2^b。丸めの誤差は ±LSB/2 の中にあり、その RMS はおよそ LSB / √12（量子化雑音）。
-- 範囲いっぱいの正弦波なら SQNR = 6.02·b + 1.76 dB（1 ビットふやすと約 6 dB よくなる）。
-- 心電図（模型 + 増幅器の雑音 5 µV、fs = 1000 Hz）は範囲をいっぱいには使わないので、同じビット数でもこれより低い。範囲がせますぎると頭が切れる
-- ↑↓ ビット数 b　← → 入力範囲 ±Vr　スペース 止める／動かす　S 画面を保存（SVG）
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

fs05, dur05, ampN05 :: Double
fs05 = 1000                                   -- ★ サンプリング周波数（Hz）
dur05 = 10                                    -- ★ 長さ（秒）
ampN05 = 0.005                                -- ★ 増幅器の雑音の RMS（mV。5 µV）

vr05 :: [Double]                              -- ★ えらべる入力範囲 ±Vr（mV、入力換算）
vr05 = [0.5, 1, 2.5, 5, 10]

data World = World
  { wB, wVi :: !Int, wRun :: !Bool, wT :: !Double
  , wOut, wErr :: !(U.Vector Double), wErrRms :: !Double, wClip :: !Int, wEcgS :: !(U.Vector Double) }   -- 出力、誤差（µV）、範囲を出た数、4〜16 ビットの SQNR

world0 :: World
world0 = rebuild05 (World 8 3 True 0 U.empty U.empty 0 0 U.empty)

main :: IO ()
main = runSketch (sketch "96-05 Quantization bits" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> (U.sum sine05 `seq` pure world0)
  , skStep  = \_ dt w -> pure (if wRun w then w { wT = (wT w + realToFrac dt) `mod'` (dur05 - 3) } else w)
  , skDraw  = draw
  , skEvent = event }

beats05 :: [Double]
beats05 = beatTimes dur05 72 0.03 5

in05 :: U.Vector Double
in05 = U.zipWith (\c w -> c + ampN05 * w) (ecgWave n fs05 beats05) (whiteNoise n 9)
  where n = floorI (fs05 * dur05)

lsbOf :: Int -> Double -> Double              -- 1 段の大きさ（vr と同じ単位）
lsbOf b vr = (2 * vr) / 2 ^ b

-- いちばん近い段に丸める（0 が段の 1 つ）。範囲 −Vr 〜 Vr − LSB の外は切る
quantize :: Int -> Double -> U.Vector Double -> U.Vector Double
quantize b vr = U.map (\x -> clampv (i2d (jsRound (x / q)) * q) (-vr) (vr - q))
  where q = lsbOf b vr

-- 範囲いっぱい（振幅 Vr − LSB）の正弦波。周波数 17.3137 Hz は fs = 1000 Hz と割り切れない
testSine :: Int -> Double -> Int -> U.Vector Double
testSine b vr n = U.generate n (\i -> (vr - lsbOf b vr) * sin ((2 * pi * 17.3137 * i2d i) / 1000 + 0.3))

sineSqnr :: Int -> Double -> Int -> Double
sineSqnr b vr n = let x = testSine b vr n in snrDb x (quantize b vr x)

sine05 :: U.Vector Double                     -- 4〜16 ビットの、範囲いっぱいの正弦波の SQNR
sine05 = U.generate 13 (\k -> sineSqnr (k + 4) 5 20000)

sqnrIdeal :: Int -> Double                    -- 範囲いっぱいの正弦波の式
sqnrIdeal b = 6.02 * i2d b + 1.76

sqnrFromRms :: Int -> Double -> Double -> Double   -- 信号の RMS が r で、誤差の RMS が LSB/√12 のとき
sqnrFromRms b vr r = 20 * log10 (r / (lsbOf b vr / sqrt 12))

rebuild05 :: World -> World
rebuild05 w = w { wOut = out, wErr = err, wErrRms = rmsOf err, wClip = U.length (U.filter (\x -> x > vr - lsbOf (wB w) vr / 2 || x < -vr) in05)
                , wEcgS = U.generate 13 (\k -> snrDb in05 (quantize (k + 4) vr in05)) }
  where vr = vrOf w
        out = quantize (wB w) vr in05
        err = U.zipWith (\o x -> 1000 * (o - x)) out in05

vrOf :: World -> Double
vrOf w = at' vr05 (wVi w) 5

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Quantization bits: the size of 1 LSB and the quantization noise"
      ("Up/Down: bits b = " ++ show b ++ " (" ++ show (2 ^ b :: Int) ++ " steps)    <- ->: input range +-" ++ showNum vr ++ " mV    1 LSB = " ++ uv ++ " uV    Space: stop / go    S: save    fs = " ++ showNum fs05 ++ " Hz")
  , plotAxes gA "time (s)" ("grey = input (ECG model, mV), green = after the ADC (" ++ show b ++ " bits)") tk [-0.5, 0, 0.5, 1]
  , drawTrace gA in05 dimC 1 i0 nW fs05 t0
  , drawTrace gA (wOut w) greenC 1.5 i0 nW fs05 t0
  , if vr - q < 1.4 then Pictures [hLine gA (col roseC) 1 (vr - q), note "top of the range" (gx gA + 6) (gY gA (vr - q) - 4) roseC] else Blank
  , if vr < 0.7 then hLine gA (col roseC) 1 (-vr) else Blank
  -- 左中：P 波のあたりを拡大（最初に見えている拍）
  , plotAxes gB "time (ms)" ("around the P wave (mV): one step = 1 LSB = " ++ uv ++ " uV") [0, 60, 120, 180, 240] [-0.05, 0, 0.05, 0.1, 0.15, 0.2]
  , if q > 0.004 then Pictures [ hLine gB (col lineC) 1 (i2d k * q) | k <- [ceilI (-0.06 / q) .. floorI (0.2 / q)] ] else Blank
  , drawTrace gB in05 dimC 1.2 j0 nZ 1 0
  , Color (col greenC) (polyline 1.8 (concat [ [(gX gB (i2d i), y), (gX gB (i2d i + 1), y)] | i <- [0 .. nZ - 1], let y = gY gB (ix (wOut w) (j0 + i)) ]))
  , Color (col amberC) (frameTL 1 (gX gA tz) (gy gA + 2) (gX gA (tz + 0.24) - gX gA tz) (gh gA - 4))
  -- 左下：誤差
  , plotAxes gC "time (s)" ("error = output - input (uV), inside +- LSB/2 = +- " ++ (if qU >= 10 then fmtN (qU / 2) 1 else fmtN (qU / 2) 3) ++ " uV") tk (map (roundPrec 3) [-et, -et / 2, 0, et / 2, et])
  , drawTrace gC (wErr w) roseC 1 i0 nW fs05 t0
  -- 右：SQNR とビット数
  , plotAxes gS "bits b" "SQNR (dB)" [4, 6 .. 16] [0, 20 .. 100]
  , curveXY gS dimC 1.5 [ (i2d k, sqnrIdeal k) | k <- [4, 16] ]
  , Pictures [ dotAt gS amberC 7 (i2d k) (ix sine05 (k - 4)) | k <- [4 .. 16] ]
  , curveXY gS greenC 2 [ (i2d k, ix (wEcgS w) (k - 4)) | k <- [4 .. 16] ]
  , dotAt gS greenC 11 (i2d b) (ix (wEcgS w) (b - 4))
  , legend 812 142 [(dimC, "6.02 b + 1.76 dB"), (amberC, "full-range sine"), (greenC, "ECG model")]
  , noteS 15 ("SQNR of the ECG = " ++ fmtN (ix (wEcgS w) (b - 4)) 1 ++ " dB") bx y greenC
  , note ("(full-range sine: " ++ fmtN (sqnrIdeal b) 1 ++ " dB)") bx (y + 20) dimC
  , notes bx (y + 48) 20 inkC
      [ "error RMS = " ++ fmtN (wErrRms w) (if wErrRms w < 10 then 3 else 1) ++ " uV"
      , "LSB / sqrt 12 = " ++ fmtN (qU / sqrt 12) (if qU < 30 then 3 else 1) ++ " uV"
      , "ECG RMS = " ++ fmtN (1000 * r) 0 ++ " uV, only " ++ fmtN (100 * r / vr) 1 ++ " % of +-" ++ showNum vr ++ " mV"
      , "-> estimate " ++ fmtN (sqnrFromRms b vr r) 1 ++ " dB (" ++ fmtN (sqnrIdeal b - sqnrFromRms b vr r) 1 ++ " dB lower)" ]
  , if wClip w > 0 then note (show (wClip w) ++ " samples outside: clipped, widen it") bx (y + 142) roseC else note "no sample is outside the range" bx (y + 142) dimC
  , notes bx (y + 174) 19 dimC
      [ "With few bits the flat parts round to 0 with"
      , "their noise, so the SQNR beats the estimate."
      , "Once 1 LSB is below the amplifier noise"
      , "(" ++ fmtN (1000 * ampN05) 0 ++ " uV), more bits gain little." ]
  , drawSelfTest env selfTest ]
  where
    b = wB w
    vr = vrOf w
    q = lsbOf b vr
    qU = 1000 * q
    uv = if qU >= 10 then fmtN qU 1 else fmtN qU 3
    i0 = floorI (wT w * fs05)
    nW = 3000
    t0 = i2d i0 / fs05
    tk = [ i2d (ceilI t0) + k | k <- [0, 1, 2] ]
    gA = graph 70 125 640 140 t0 (t0 + 3) (-0.7) 1.4
    gB = graph 70 330 640 150 0 240 (-0.06) 0.2
    et = if qU >= 1 then qU else 1
    gC = graph 70 545 640 120 t0 (t0 + 3) (-et) et
    gS = graph 800 125 420 250 4 16 0 100
    tb = headOr (at' beats05 1 1) (filter (\t -> t - 0.32 >= t0) beats05)
    j0 = jsRound ((tb - 0.32) * fs05)
    nZ = 240
    tz = i2d j0 / fs05
    r = rmsOf in05
    bx = 800
    y = 440

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just KU -> new w { wB = min 16 (wB w + 1) }
  Just KD -> new w { wB = max 4 (wB w - 1) }
  Just KR -> new w { wVi = min (length vr05 - 1) (wVi w + 1) }
  Just KL -> new w { wVi = max 0 (wVi w - 1) }
  Just (KC ' ') -> pure w { wRun = not (wRun w) }
  Just (KC 's') -> saveSvg "quantization_bits" env (draw env w) >> pure w
  _ -> pure w
  where new = pure . rebuild05

-- ---------- やってみよう ----------
-- 1. ↓ で 4 ビットにしよう。P 波は残る？ R 波は？ 何ビットから P 波の形がわかる？
-- 2. ビット数を 1 つふやすごとに、SQNR は何 dB 上がる？ グラフのかたむきで確かめよう
-- 3. ← で範囲を ±0.5 mV にすると何が起きる？ 範囲を ±10 mV に広げると、同じ 8 ビットでも SQNR は何 dB 下がる？
-- 4. ★ ampN05 を 0.05（50 µV）にして、12 ビットと 16 ビットの出力をくらべよう。ちがいはある？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("範囲いっぱいの正弦波の SQNR：8 ビットで " ++ fmtN s8 2 ++ " dB、12 ビットで " ++ fmtN s12 2 ++ " dB = 6.02·b + 1.76（± 0.5 dB）", near s8 (sqnrIdeal 8) 0.5 && near s12 (sqnrIdeal 12) 0.5)
  , ("1 ビットふやすと約 6.02 dB よくなる（8 → 9 ビットで + " ++ fmtN (s9 - s8) 2 ++ " dB、± 0.3）", near (s9 - s8) 6.02 0.3)
  , ("1 LSB：±5 mV・12 ビットで 10 mV / 4096 = 2.441 µV、ビットを 1 つふやすと半分", near (1000 * lsbOf 12 5) 2.44140625 1e-9 && near (lsbOf 13 5 / lsbOf 12 5) 0.5 1e-12)
  , ("切れていなければ、誤差はいつも ± LSB/2 の中で、出力は LSB の整数倍（10 ビット、20000 点）", mx <= q / 2 + 1e-12 && mx > 0.4 * q && U.all (\v -> abs (v / q - i2d (jsRound (v / q))) <= 1e-9) y)
  , ("誤差の RMS ≈ LSB / √12（" ++ fmtN ratio 3 ++ " 倍、± 3 %）", near ratio 1 0.03)
  , ("RMS からの見積もり：範囲いっぱいの正弦波（RMS = Vr/√2）を入れると 6.02·b + 1.76 と同じ（± 0.05 dB）", near (sqnrFromRms 12 5 (5 / sqrt 2)) (sqnrIdeal 12) 0.05)
  , ("範囲 ±0.5 mV の外は切れる：出力は −0.5 mV 〜 0.5 mV − 1 LSB の中", U.maximum c == 0.5 - ql && U.minimum c == -0.5 && near (ix c 0) (i2d (jsRound (0.3 / ql)) * ql) 1e-12) ]
  where
    s8 = sineSqnr 8 5 20000
    s9 = sineSqnr 9 5 20000
    s12 = sineSqnr 12 5 20000
    x = testSine 10 5 20000
    y = quantize 10 5 x
    q = lsbOf 10 5
    e = U.zipWith (-) y x
    mx = U.foldl' (\m v -> max m (abs v)) 0 e
    ratio = rmsOf e / (q / sqrt 12)
    ql = lsbOf 8 0.5
    c = quantize 8 0.5 (U.fromList [0.3, 0.9, -0.7, 2, -3])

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

-- ---- 大きさをはかる道具
rmsOf :: U.Vector Double -> Double
rmsOf a = if U.null a then 0 else sqrt (U.foldl' (\s v -> s + v * v) 0 a / i2d (U.length a))

-- 信号対雑音比（dB）= 10·log10（きれいな信号のパワー ÷ 差のパワー）
snrDb :: U.Vector Double -> U.Vector Double -> Double
snrDb clean noisy = 10 * log10 (ps / max pn 1e-300)
  where
    ps = U.foldl' (\s v -> s + v * v) 0 clean
    pn = U.foldl' (\s d -> s + d * d) 0 (U.zipWith (-) noisy clean)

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
