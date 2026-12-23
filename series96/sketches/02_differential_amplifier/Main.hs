-- ============================================
-- 02 差動増幅 ─ 2 つの電極には、電源のハムが同じように乗り（同相 vcm）、心電図は差（vd）として現れる。
-- 差動増幅器の出力は out = Ad·(v+ − v−) + (Ad / CMRR)·(v+ + v−)/2。CMRR（同相除去比）が大きいほど同相のハムは消える。
-- ただし電極のインピーダンス Ze1・Ze2 がそろっていないと、入力インピーダンス Zin との分圧 Zin / (Zin + Ze) が左右でずれ、
-- 同相が差に変わってしまう（ほぼ vcm·(Ze2 − Ze1) / Zin）。これは CMRR をいくら上げても消えない。心電図は模型、fs = 1000 Hz
-- ↑↓ CMRR　← → 電極の不ぞろい ΔZe　Z 入力インピーダンス Zin　V 同相のハムの大きさ　1 / 2 ハム 50 / 60 Hz　S 画面を保存（SVG）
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

fs02, dur02, ad02, ze02 :: Double
fs02 = 1000                                   -- ★ サンプリング周波数（Hz）
dur02 = 10                                    -- ★ 長さ（秒）
ad02 = 1000                                   -- ★ 差の増幅率 Ad（1000 倍 = 60 dB）
ze02 = 10                                     -- ★ 電極 1 のインピーダンス（kΩ。抵抗として扱う模型）

dz02, zin02, vcm02 :: [Double]
dz02 = [0, 1, 2, 5, 10, 20, 50, 100]          -- ★ 電極 2 がどれだけ大きいか ΔZe（kΩ）
zin02 = [1, 10, 100, 1000]                    -- 入力インピーダンス（MΩ）
vcm02 = [10, 100, 1000]                       -- 同相のハムの振幅（mV）

-- 増幅器と電極：差の増幅率、CMRR（dB）、2 つの電極（kΩ）、入力インピーダンス（MΩ）
data Amp = Amp { aD, aCmrr, aZe1, aZe2, aZin :: !Double }

data World = World
  { wCmrr :: !Double, wDz, wZi, wVi :: !Int, wHum :: !Double, wT :: !Double
  , wV1, wV2, wRef, wErr :: !(U.Vector Double), wSnr :: !Double }

world0 :: World
world0 = rebuild02 (World 80 0 1 1 50 0 U.empty U.empty U.empty U.empty 0)

main :: IO ()
main = runSketch (sketch "96-02 Differential amplifier" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure world0
  , skStep  = \_ dt w -> pure w { wT = (wT w + realToFrac dt) `mod'` (dur02 - 3) }
  , skDraw  = draw
  , skEvent = event }

ecg02 :: U.Vector Double
ecg02 = ecgWave (floorI (fs02 * dur02)) fs02 (beatTimes dur02 72 0.03 2)

divider :: Double -> Double -> Double         -- 分圧 Zin / (Zin + Ze)。ze は kΩ、zin は MΩ
divider ze zin = (zin * 1000) / (zin * 1000 + ze)

diffAmp :: Amp -> U.Vector Double -> U.Vector Double -> U.Vector Double   -- 出力（入力と同じ単位）
diffAmp p = U.zipWith (\v1 v2 -> let vp = d1 * v1; vm = d2 * v2 in aD p * (vp - vm) + (acm * (vp + vm)) / 2)
  where d1 = divider (aZe1 p) (aZin p)
        d2 = divider (aZe2 p) (aZin p)
        acm = aD p / 10 ** (aCmrr p / 20)

-- 同相 1 あたり、入力換算でどれだけ残るか：(不ぞろいの分, CMRR の分)
humCoef :: Amp -> (Double, Double)
humCoef p = (d1 - d2, (d1 + d2) / (2 * 10 ** (aCmrr p / 20)))
  where d1 = divider (aZe1 p) (aZin p)
        d2 = divider (aZe2 p) (aZin p)

diffCoef :: Amp -> Double                     -- 差 1 あたりの出力（÷ Ad）
diffCoef p = (d1 + d2) / 2 + (d1 - d2) / (4 * 10 ** (aCmrr p / 20))
  where d1 = divider (aZe1 p) (aZin p)
        d2 = divider (aZe2 p) (aZin p)

effCmrrDb :: Amp -> Double                    -- 電極までふくめた全体の CMRR
effCmrrDb p = let (imb, am) = humCoef p in 20 * log10 (abs (diffCoef p) / max 1e-300 (abs (imb + am)))

ampOf :: World -> Amp
ampOf w = Amp ad02 (wCmrr w) ze02 (ze02 + at' dz02 (wDz w) 0) (at' zin02 (wZi w) 10)

rebuild02 :: World -> World
rebuild02 w = w { wV1 = v1, wV2 = v2, wRef = ref, wErr = U.zipWith (\r e -> 1000 * (r - e)) ref ecg02, wSnr = snrDb ecg02 ref }
  where
    hum = U.generate (U.length ecg02) (\i -> at' vcm02 (wVi w) 100 * sin ((2 * pi * wHum w * i2d i) / fs02))
    v1 = U.zipWith (\c e -> c + e / 2) hum ecg02
    v2 = U.zipWith (\c e -> c - e / 2) hum ecg02
    ref = U.map (/ ad02) (diffAmp (ampOf w) v1 v2)   -- 入力換算（mV）。wErr は心電図との差（µV）

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Differential amplifier: cancel the common-mode hum, amplify only the difference"
      ("Up/Down: CMRR = " ++ showNum (wCmrr w) ++ " dB    <- ->: electrode mismatch dZe = " ++ showNum dz ++ " kohm    Z: input impedance Zin = " ++ showNum zin
        ++ " Mohm    V: common-mode hum = " ++ showNum vc ++ " mV    1 / 2: hum " ++ showNum (wHum w) ++ " Hz    S: save")
  , plotAxes gA "time (s), only 0.3 s here" "electrodes v1 (amber), v2 (blue) (mV): almost all common hum" [ roundTo 3 (t0 + d) | d <- [0, 0.1, 0.2, 0.3] ] [-vc, 0, vc]
  , drawTrace gA (wV1 w) amberC 2.5 i0 300 fs02 t0
  , drawTrace gA (wV2 w) cyanC 1.2 i0 300 fs02 t0
  , plotAxes gB "time (s)" "output / Ad (input-referred, mV)   grey = the ECG model" tk [-0.5, 0, 0.5, 1]
  , drawTrace gB ecg02 dimC 1 i0 nW fs02 t0
  , drawTrace gB (wRef w) greenC 1.5 i0 nW fs02 t0
  , plotAxes gC "time (s)" "output / Ad - ECG (uV) = hum that is left (auto scale)" tk [-top, 0, top]
  , drawTrace gC (wErr w) roseC 1.2 i0 nW fs02 t0
  , circuit dz
  -- 右下：ハムの残り方（入力換算）
  , note "hum left (input-referred, uV)" bx 372 inkC
  , note "the ECG R wave is about 1000 uV" bx 390 dimC
  , bar 400 (abs am * vc * 1000) amberC "from the CMRR: vcm / CMRR ="
  , bar 450 (abs imb * vc * 1000) roseC "from the mismatch:"
  , note "(bars: log scale, 0.01 - 100000 uV)" bx 500 dimC
  , noteS 15 ("total hum = " ++ uv (abs (am + imb) * vc * 1000) ++ " uV") bx 530 inkC
  , note ("CMRR with electrodes = " ++ fmtN (effCmrrDb p) 1 ++ " dB") bx 556 inkC
  , note ("(amplifier alone " ++ showNum (wCmrr w) ++ " dB)") bx 576 dimC
  , note ("SNR against the ECG = " ++ fmtN (wSnr w) 1 ++ " dB") bx 602 greenC
  , notes bx 632 20 dimC
      [ "mismatch part = vcm |d1 - d2|, d = Zin/(Zin+Ze)"
      , "  ~ vcm dZe / Zin = " ++ fmtN ((vc * 1000 * dz) / (zin * 1000)) 2 ++ " uV (Ze << Zin)"
      , "-> attach both electrodes carefully,"
      , "   use a large Zin, reduce the common mode" ]
  , drawSelfTest env selfTest ]
  where
    p = ampOf w
    vc = at' vcm02 (wVi w) 100
    dz = at' dz02 (wDz w) 0
    zin = at' zin02 (wZi w) 10
    (imb, am) = humCoef p
    i0 = floorI (wT w * fs02)
    nW = 3000
    t0 = i2d i0 / fs02
    tk = [ i2d (ceilI t0) + k | k <- [0, 1, 2] ]
    gA = graph 70 125 640 140 t0 (t0 + 0.3) (-1.25 * vc) (1.25 * vc)
    gB = graph 70 330 640 150 t0 (t0 + 3) (-0.7) 1.4
    gC = graph 70 545 640 130 t0 (t0 + 3) (-top) top
    em = U.foldl' (\m v -> max m (abs v)) 1 (U.take nW (U.drop i0 (wErr w)))
    top = let t = 10 ** i2d (ceilI (log10 em)) in if t / 2 >= em then t / 2 else t
    bx = 780
    uv v = if v < 0.01 then "0" else if v >= 100 then fmtN v 0 else fmtN v 2
    bar y v c s = Pictures [ Color (col lineC) (rectTL bx y 300 12), Color (col c) (rectTL bx y (d2f (clampv ((log10 (max v 0.01) + 2) / 7) 0 1) * 300) 12)
                           , note (s ++ " " ++ uv v ++ " uV") bx (y + 30) c ]

-- 右上：回路
circuit :: Double -> Picture
circuit dz = Pictures
  [ panelBox bx by 430 200
  , note "two electrodes -> differential amplifier (model)" bx (by - 8) inkC
  , Pictures (map electrode [0, 1])
  , Color (col inkC) (Pictures [ lineW 1.5 a b | (a, b) <-
      [ ((bx + 230, by + 100), (bx + 196, by + 100)), ((bx + 196, by + 90), (bx + 196, by + 110)), ((bx + 191, by + 94), (bx + 191, by + 106)), ((bx + 186, by + 97), (bx + 186, by + 103))
      , ((bx + 300, by + 40), (bx + 300, by + 160)), ((bx + 300, by + 160), (bx + 380, by + 100)), ((bx + 380, by + 100), (bx + 300, by + 40)), ((bx + 380, by + 100), (bx + 415, by + 100)) ] ])
  , note "Ad" (bx + 322) (by + 105) greenC, note "out" (bx + 390) (by + 90) greenC ]
  where
    bx = 780
    by = 125
    electrode :: Int -> Picture
    electrode k =
      let up = k == 0
          y = by + (if up then 60 else 140)
          c = if up then amberC else cyanC
          boxW x yy bw bh = Pictures [Color (col panelC) (rectTL x yy bw bh), Color (col inkC) (frameTL 1.5 x yy bw bh)]
      in Pictures
           [ Color (col c) (Pictures [lineW 1.5 (bx + 34, y) (bx + 90, y), lineW 1.5 (bx + 170, y) (bx + 300, y)])
           , Color (col inkC) (lineW 1.5 (bx + 230, y) (bx + 230, if up then y + 40 else y - 40))
           , boxW (bx + 90) (y - 9) 80 18, boxW (bx + 222) (if up then y + 8 else y - 30) 16 22
           , note ("v" ++ show (k + 1)) (bx + 10) (y + 5) c
           , note ("Ze" ++ show (k + 1) ++ " = " ++ showNum (if up then ze02 else ze02 + dz) ++ " kohm") (bx + 66) (if up then y - 16 else y + 26) inkC
           , note (if up then "+" else "-") (bx + 305) (y + 5) inkC
           , note "Zin" (bx + 244) (if up then y + 24 else y - 14) dimC ]

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just KU -> new w { wCmrr = min 120 (wCmrr w + 10) }
  Just KD -> new w { wCmrr = max 20 (wCmrr w - 10) }
  Just KR -> new w { wDz = min (length dz02 - 1) (wDz w + 1) }
  Just KL -> new w { wDz = max 0 (wDz w - 1) }
  Just (KC 'z') -> new w { wZi = (wZi w + 1) `mod` length zin02 }
  Just (KC 'v') -> new w { wVi = (wVi w + 1) `mod` length vcm02 }
  Just (KC '1') -> new w { wHum = 50 }
  Just (KC '2') -> new w { wHum = 60 }
  Just (KC 's') -> saveSvg "differential_amplifier" env (draw env w) >> pure w
  _ -> pure w
  where new = pure . rebuild02

-- ---------- やってみよう ----------
-- 1. ↓ で CMRR を 40 dB まで下げよう。出力のハムは何 µV になる？ CMRR が 20 dB 上がるごとに何分の 1 になる？
-- 2. CMRR を 120 dB にしてから → で ΔZe を 50 kΩ にしよう。ハムは消える？ 全体の CMRR は何 dB？
-- 3. そのまま Z で Zin を 1000 MΩ にすると？（増幅器の入力インピーダンスが大きいと、何がうれしいのか）
-- 4. ★ ze02 を 100（乾いた電極）にして、ΔZe が同じ 10 % だけずれたらどうなるか考えてから確かめよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("完全にそろっているとき、同相の増幅率 = Ad / CMRR（1000 / 10^(80/20) = 0.1、1e-12 以内）", near (ix oc 0) 0.1 1e-12 && near (ix oc (n - 1)) (1000 / 10 ^ (4 :: Int)) 1e-12)
  , ("差だけを入れたときの増幅率 = Ad（1e-9 以内）", near (ix od 0) 1000 1e-9)
  , ("電極が同じ（10 kΩ と 10 kΩ）なら、不ぞろいの分は 0 で、全体の CMRR は増幅器の 80 dB のまま（± 0.01 dB）", fst (humCoef pb) == 0 && near (effCmrrDb pb) 80 0.01)
  , ("不ぞろい 10 kΩ・Zin = 10 MΩ：同相の " ++ fmtN (100 * imb2) 4 ++ " % が差に変わる ≈ ΔZe / Zin = 0.1 %（相対 1 % 以内）", near (imb2 / (10 / 10000)) 1 0.01 && imb2 > 0)
  , ("増幅器が 120 dB でも、不ぞろいが大きいほど全体の CMRR は下がり（" ++ fmtN e1 0 ++ " → " ++ fmtN e2 0 ++ " dB）、Zin を 100 倍にすると約 40 dB もどる（" ++ fmtN e3 0 ++ " dB）", e1 < 120 && e2 < e1 - 20 && near (e3 - e2) 40 1)
  , ("100 mV のハムだけを入れて出力から測った振幅（" ++ fmtN (1000 * meas) 1 ++ " µV）= 式（不ぞろいの分 + CMRR の分）× 100 mV（1e-9 以内）", near meas (100 * (imbM + ampM)) 1e-9 && meas > 0.1)
  , ("心電図 + ハム 100 mV：CMRR 100 dB なら SNR " ++ fmtN sg 1 ++ " dB、40 dB なら " ++ fmtN sb 1 ++ " dB（差は 60 dB ± 1）", near (sg - sb) 60 1 && sg > 40) ]
  where
    n = 1000
    p0 = Amp 1000 80 0 0 10
    oc = diffAmp p0 (U.replicate n 1) (U.replicate n 1)
    od = diffAmp p0 (U.replicate n 0.5) (U.replicate n (-0.5))
    pb = Amp 1000 80 10 10 10
    imb2 = fst (humCoef (Amp 1000 200 10 20 10))
    e1 = effCmrrDb (Amp 1000 120 10 12 10)
    e2 = effCmrrDb (Amp 1000 120 10 60 10)
    e3 = effCmrrDb (Amp 1000 120 10 60 1000)
    pm = Amp 1000 60 10 30 10
    hum k = U.generate k (\i -> 100 * sin ((2 * pi * 50 * i2d i) / 1000))
    om = diffAmp pm (hum n) (hum n)
    meas = 2 * U.sum (U.imap (\i v -> (v / 1000) * sin ((2 * pi * 50 * i2d i) / 1000)) om) / i2d n
    (imbM, ampM) = humCoef pm
    ec = ecgWave 3000 1000 (beatTimes 3 72 0 1)
    snrAt cm = snrDb ec (U.map (/ 1000) (diffAmp (Amp 1000 cm 10 10 100) (U.zipWith (\c e -> c + e / 2) (hum 3000) ec) (U.zipWith (\c e -> c - e / 2) (hum 3000) ec)))
    sg = snrAt 100
    sb = snrAt 40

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

-- 小数 d 桁に丸めた数（JavaScript の +v.toFixed(d)）
roundTo :: Int -> Double -> Double
roundTo d v = if isFin v then signum v * fromRational (fromIntegral (floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer) / 10 ^ d) else 0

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

ecgWave :: Int -> Double -> [Double] -> U.Vector Double   -- サンプリング周波数 fs で n 点（mV）
ecgWave n fs beats = U.accum (+) (U.replicate n 0)
  [ (i, ecgBeat (i2d i / fs - tb)) | tb <- beats, i <- [max 0 (ceilI ((tb - 0.4) * fs)) .. min (n - 1) (floorI ((tb + 0.6) * fs))] ]

-- ---- 大きさをはかる道具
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

-- 折れ線。gloss の Line は細いので、太さ w のかわりに少しずつずらして重ねる（線分ごとに四角を作るより軽い）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> Pictures [ Translate dx dy (Line pts) | (dx, dy) <- shifts ]
  _ -> Blank
  where shifts | w <= 1.2 = [(0, 0)]
               | w <= 1.7 = [(0, 0), (0.4, 0.6)]
               | otherwise = [(-0.5, -0.5), (0.5, -0.5), (0.5, 0.5), (-0.5, 0.5)]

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
