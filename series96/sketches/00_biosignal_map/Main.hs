-- ============================================
-- 00 生体信号の地図 ─ からだが出す電気の信号を、「大きさ（µV〜mV）× 周波数帯（Hz）」の両対数の図に置く。
-- 心電図・脳波・筋電図・眼電図・神経の活動電位。箱の位置は教科書に書かれる目安の値。選ぶと、その信号の合成波形（模型）が下に流れ、
-- 実際に作った波形の大きさ（山から谷まで）と、パワーのうち箱の周波数帯に入っている割合を数える。信号はすべてコードで合成したもの
-- 1〜5 か クリック 信号を選ぶ　スペース 止める／動かす　N 乱数の種を変える　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Control.Monad.ST (runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.Fixed (mod')
import Data.List (foldl')
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Int (Int32)
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

-- 信号の表。大きさは mV、周波数は Hz。sLo = 0 は「直流（DC）から」。sFs = 合成するときのサンプリング周波数、sN = 点の数、sWin = 表示する秒数
data Sig = Sig { sName, sSrc :: String, sCol :: RGB, sALo, sAHi, sLo, sHi, sFs :: !Double, sN :: !Int, sWin :: !Double, sAt :: (Double, Double) }

sigs00 :: [Sig]                               -- ★
sigs00 =
  [ Sig "ECG (heart)" "Excitation of the heart muscle. About 1 mV" greenC 0.5 4 0.05 150 1000 8192 4 (0.06, 5.6)
  , Sig "EEG (brain)" "Groups of cortical neurons. 10-100 uV on the scalp" cyanC 0.01 0.1 0.5 100 250 4096 4 (0.6, 0.0052)
  , Sig "Surface EMG" "Overlapping action potentials of muscle. 0.1-5 mV" amberC 0.1 5 20 500 1000 8192 3 (24, 7.2)
  , Sig "EOG (eye)" "Front-back voltage of the eyeball. 0.05-3.5 mV" roseC 0.05 3.5 0 50 250 8192 8 (0.012, 0.027)
  , Sig "Action potential" "Across the membrane: about 100 mV, about 1 ms wide" inkC 50 130 10 5000 20000 4096 0.04 (10, 185) ]

map00 :: G                                    -- 両対数の地図
map00 = logX (logY (graph 70 130 640 350 0.01 10000 0.001 1000))

specG :: G                                    -- 選んだ信号のスペクトル
specG = logX (graph 810 305 410 175 0.01 10000 (-60) 3)

data World = World { wSel, wSeed :: !Int, wRun :: !Bool, wT :: !Double, wX :: !(U.Vector Double), wPP, wFrac :: !Double, wSpec :: [(Float, Float)] }

main :: IO ()
main = runSketch (sketch "96-00 Map of biosignals" (choose00 0 1 True))
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure (choose00 0 1 True)
  , skStep  = \_ dt w -> let s = sig00 (wSel w)
                         in pure (if wRun w then w { wT = (wT w + realToFrac dt * (sWin s / 4)) `mod'` max 1e-6 (i2d (sN s) / sFs s - sWin s) } else w)
  , skDraw  = draw
  , skEvent = event }

sig00 :: Int -> Sig
sig00 k = at' sigs00 k (headOr (error "no signal") sigs00)

-- 活動電位の形の模型（mV、静止 −70 mV からの変化）。しくみ（イオンチャネル）はシリーズ 98
apShape :: Double -> Double
apShape ms = up + ah
  where up = 100 * exp (-0.5 * (ms / (if ms < 0 then 0.18 else 0.38)) ^ (2 :: Int))
        ah = if ms > 0 then -12 * exp (-0.5 * ((ms - 2.2) / 1.0) ^ (2 :: Int)) else 0

-- k 番目の信号を合成（mV）。乱数はすべて種つき
synth00 :: Int -> Int -> U.Vector Double
synth00 k seed = case k of
  0 -> ecgWave n fs (beatTimes (i2d n / fs) 66 0.04 seed)
  1 -> U.map (0.012 *) (eegNoise n fs (100 + seed) 0.6)                       -- RMS 12 µV
  2 -> U.imap (\i e -> let ph = ((i2d i / fs) `mod'` 1.5) / 1.5                -- 1.5 秒ごとに力を入れる
                       in 0.5 * (0.06 + 0.94 * clampv (min (ph - 0.15) (0.7 - ph) / 0.08) 0 1) * e) (emgNoise n fs (200 + seed))
  3 -> bqWarm (bqMake LP fs 25 0.6) (U.fromList (withSeed (300 + seed) (gaze 0)))
  _ -> let spikes = withSeed (400 + seed) (fires 4)
       in U.generate n (\i -> let ms = 1000 * i2d i / fs in foldl' (\v tk -> if abs (ms - tk) < 8 then v + apShape (ms - tk) else v) (-70) spikes)
  where
    Sig { sN = n, sFs = fs } = sig00 k
    -- 目が左右に飛ぶ（サッカード）：角度 1° あたり約 16 µV、0.5〜1.6 秒ごとに新しい向き
    gaze i | i >= n = pure []
           | otherwise = do
               lv <- fmap (0.016 *) (rndRange (-20) 20)
               len <- fmap (\u -> floorI (fs * u)) (rndRange 0.5 1.6)
               rest <- gaze (i + len)
               pure (replicate (min len (n - i)) lv ++ rest)
    -- 7〜13 ms ごとに 1 発
    fires t | t < 1000 * i2d n / fs = do
                gap <- rndRange 7 13
                fmap (t :) (fires (t + gap))
            | otherwise = pure []

-- 山から谷までの大きさ（mV）と、パワーのうち箱の周波数帯に入る割合（直流は sLo = 0 のときだけ数える）と、スペクトル
measure00 :: Int -> U.Vector Double -> (Double, Double, U.Vector Double)
measure00 k x = (hi - lo, if tot > 0 then inBand / tot else 0, p)
  where
    s = sig00 k
    (lo, hi) = rangeV x
    m = if sLo s > 0 then meanV x else 0
    p = periodogram (U.map (subtract m) x) 0 (sN s) (sFs s) U.empty
    tot = U.sum p
    inBand = U.sum (U.ifilter (\j _ -> let f = i2d j * sFs s / i2d (sN s) in f >= sLo s && f <= sHi s) p)

choose00 :: Int -> Int -> Bool -> World
choose00 k seed run = World k seed run 0 x pp frac (forceList (specPoints specG p (sFs s / i2d (sN s))))
  where s = sig00 k
        x = synth00 k seed
        (pp, frac, p) = measure00 k x

boxOf :: Sig -> (Float, Float, Float, Float)  -- 地図の上の箱（左上と大きさ）
boxOf s = (x1, y1, gX map00 (sHi s) - x1, gY map00 (sALo s) - y1)
  where x1 = gX map00 (max (sLo s) (gx0 map00))
        y1 = gY map00 (sAHi s)

amp00 :: Double -> String
amp00 v = if v < 0.1 then fmtN (v * 1000) 0 ++ " uV" else fmtN v (if v < 10 then 2 else 0) ++ " mV"

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Map of biosignals: amplitude x frequency band"
      ("1-5 or click: choose    Space: stop / go    N: seed = " ++ show (wSeed w) ++ "    S: save    (all waveforms are synthetic models)")
  , plotAxes map00 "frequency (Hz)" "amplitude (mV)   0.001 mV = 1 uV" [0.01, 0.1, 1, 10, 100, 1000, 10000] [0.001, 0.01, 0.1, 1, 10, 100, 1000]
  , Pictures [ vLine map00 (colA 120 amberC) 1 f | f <- [50, 60] ]
  , note "mains hum 50 / 60 Hz" (gX map00 60 + 6) (gy map00 + gh map00 - 10) amberC
  , Pictures (map box (zip [0 ..] sigs00))
  -- 右：選んだ信号の説明と、作った波形のスペクトル
  , noteS 18 (show (wSel w + 1) ++ " " ++ sName s) rx 136 sc
  , note (sSrc s) (rx - 20) 162 inkC
  , notes (rx - 20) 186 22 dimC
      [ "textbook: " ++ amp00 (sALo s) ++ " - " ++ amp00 (sAHi s) ++ ", " ++ (if sLo s == 0 then "DC" else showNum (sLo s) ++ " Hz") ++ " - " ++ showNum (sHi s) ++ " Hz"
      , "model: fs = " ++ showNum (sFs s) ++ " Hz, " ++ show (sN s) ++ " points (" ++ fmtN len (if len < 1 then 3 else 1) ++ " s)" ]
  , note ("peak to peak " ++ amp00 (wPP w) ++ "   in the band " ++ fmtN (100 * wFrac w) 1 ++ " %") (rx - 20) 236 inkC
  , note "band = the box's frequency range" (rx - 20) 258 dimC
  , plotAxes specG "frequency (Hz)" "power spectrum (highest = 0 dB)" [0.01, 1, 100, 10000] [-60, -40, -20, 0]
  , let a = gX specG (max (sLo s) (gx0 specG)) in Color (colA 30 sc) (rectTL a (gy specG) (gX specG (sHi s) - a) (gh specG))
  , Color (col sc) (polyline 1.4 (wSpec w))
  -- 下：波形
  , plotAxes gW { gx0 = t0 * tu, gx1 = (t0 + sWin s) * tu, gy0 = gy0 gW * vu, gy1 = gy1 gW * vu } (if isMs then "time (ms)" else "time (s)")
      (sName s ++ ", synthetic waveform (" ++ (if vu > 1 then "uV" else "mV") ++ ")" ++ (if wSel w == 4 then "   from -70 mV at rest to about +30 mV" else ""))
      [ roundTo 3 (v * tu) | v <- ticks ] [ roundPrec 2 (v * vu) | v <- [lo, (lo + hi) / 2, hi] ]
  , drawTrace gW (wX w) sc 1.5 i0 nW (sFs s) t0
  , drawSelfTest env selfTest ]
  where
    s = sig00 (wSel w)
    sc = sCol s
    rx = 770
    len = i2d (sN s) / sFs s
    box (k, q) =
      let (x, y, bw, bh) = boxOf q
          on = k == wSel w
      in Pictures [ Color (colA (if on then 70 else 22) (sCol q)) (rectTL x y bw bh), Color (col (sCol q)) (frameTL (if on then 2.5 else 1) x y bw bh)
                  , note (show (k + 1 :: Int) ++ " " ++ sName q ++ (if sLo q == 0 then " from DC" else "")) (gX map00 (fst (sAt q))) (gY map00 (snd (sAt q))) (if on then sCol q else dimC) ]
    nW = floorI (sWin s * sFs s)
    i0 = max 0 (min (sN s - nW) (floorI (wT w * sFs s)))
    t0 = i2d i0 / sFs s
    isMs = sWin s < 1
    tu = if isMs then 1000 else 1
    vu = if sAHi s <= 0.1 then 1000 else 1
    (lo, hi) = rangeV (wX w)
    pad = 0.12 * (hi - lo)
    gW = graph 70 560 1150 150 t0 (t0 + sWin s) (lo - pad) (hi + pad)
    q4 = sWin s / 4
    ticks = [ v | j <- [0 .. 4], let v = i2d (ceilI ((t0 + 1e-9) / q4)) * q4 + j * q4, v <= t0 + sWin s ]

event :: Env -> Event -> World -> IO World
event env ev w
  | Just (x, y) <- clickOf env ev =           -- 重なっているときは、いちばん小さい箱
      let hits = [ (bw * bh, k) | (k, q) <- zip [0 ..] sigs00, let (bx, by, bw, bh) = boxOf q, x >= bx, x <= bx + bw, y >= by, y <= by + bh ]
      in pure (if null hits then w else choose00 (snd (minimum hits)) (wSeed w) (wRun w))
  | otherwise = case keyOf ev of
      Just (KC c) | c >= '1' && c <= '5' -> pure (choose00 (fromEnum c - fromEnum '1') (wSeed w) (wRun w))
      Just (KC ' ') -> pure w { wRun = not (wRun w) }
      Just (KC 'n') -> pure (choose00 (wSel w) (wSeed w `mod` 99 + 1) (wRun w))
      Just (KC 's') -> saveSvg "biosignal_map" env (draw env w) >> pure w
      _ -> pure w

-- ---------- やってみよう ----------
-- 1. いちばん小さい信号はどれ？ 心電図の何分の 1 くらい？（たて軸は 1 目もりで 10 倍）
-- 2. 電源のハム（50 / 60 Hz）の線は、どの信号の箱を通っている？ ハムがやっかいな理由を説明しよう
-- 3. 筋電図と心電図は周波数帯が重なっている。胸の心電図に腕の力みが混ざると、フィルタで分けられるだろうか（03 と 06 へ）
-- 4. ★ sigs00 に自分で調べた信号（たとえば 胃電図）を 1 行足してみよう。合成波形は synth00 に 1 行足す

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("5 つの合成波形の大きさ（山から谷まで）が、どれも自分の箱の範囲に入っている", length ms == 5 && and [ pp >= sALo s && pp <= sAHi s | (s, (pp, _, _)) <- zip sigs00 ms ])
  , ("5 つとも、パワーの 90 % 以上が箱の周波数帯の中にある（最小 " ++ fmtN (100 * minimum fracs) 1 ++ " %）", all (\f -> f >= 0.9 && f <= 1 + 1e-9) fracs)
  , ("脳波の箱の上（100 µV）は心電図の箱の下（0.5 mV）より小さく、活動電位は心電図の 10 倍以上", sAHi (sig00 1) < sALo (sig00 0) && ppOf 4 > 10 * ppOf 0)
  , ("両対数の図：10 倍はどこでも同じ長さ（横 " ++ fmtN d1 1 ++ " px）", near d1 d2 1e-3 && near d1 (640 / 6) 1e-3 && near e1 (350 / 6) 1e-3)
  , ("心電図の R 波の数 = 作った拍の数（" ++ show nb ++ " 拍）", cnt == nb && nb >= 7)
  , ("活動電位の模型：静止 −70 mV、頂点は +20〜+40 mV、あとで −70 mV より少し下がる", near (ix ap 0) (-70) 0.5 && apMax > 20 && apMax < 40 && apMin < -75 && apMin > -90)
  , ("同じ種なら同じ波形（ハッシュが一致）、種を変えると変わる", intHash xs == intHash (map (`synth00` 1) [0 .. 4]) && intHash xs /= intHash (map (`synth00` 2) [0 .. 4])) ]
  where
    xs = map (`synth00` 1) [0 .. 4]
    ms = zipWith measure00 [0 ..] xs
    fracs = [ f | (_, f, _) <- ms ]
    ppOf k = at' [ p | (p, _, _) <- ms ] k 0
    px a b = realToFrac (a - b) :: Double
    d1 = px (gX map00 1) (gX map00 0.1)
    d2 = px (gX map00 1000) (gX map00 100)
    e1 = px (gY map00 0.01) (gY map00 0.1)
    nb = length (beatTimes 8.192 66 0.04 1)
    ecg = headOr U.empty xs
    cnt = length [ i | i <- [1 .. 8190], ix ecg i > 0.6, ix ecg i >= ix ecg (i - 1), ix ecg i > ix ecg (i + 1) ]
    ap = at' xs 4 U.empty
    (apMin, apMax) = rangeV ap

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

meanV :: U.Vector Double -> Double
meanV v = if U.null v then 0 else U.sum v / i2d (U.length v)

-- 配列の最小と最大
rangeV :: U.Vector Double -> (Double, Double)
rangeV v = (U.foldl' min (1 / 0) v, U.foldl' max (-1 / 0) v)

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

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\s -> (uniAt s 0, s + rngStep))

randn :: R Double                             -- 標準正規乱数
randn = R (\s -> (gaussAt s 0, s + 2 * rngStep))

rndRange :: Double -> Double -> R Double      -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd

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

-- ---- 大きさをはかる道具
rmsOf :: U.Vector Double -> Double
rmsOf a = if U.null a then 0 else sqrt (U.foldl' (\s v -> s + v * v) 0 a / i2d (U.length a))

unitRms :: U.Vector Double -> U.Vector Double      -- RMS = 1 にそろえる
unitRms a = let r = rmsOf a in if r > 0 then U.map (/ r) a else a

-- ---- ほかの合成信号（模型）。どれも RMS = 1 にそろえて返すので、使う側で大きさ（mV・µV）を掛ける
emgNoise :: Int -> Double -> Int -> U.Vector Double   -- 筋電図らしい雑音：白色雑音を 20 Hz〜（fs の 0.45 倍か 450 Hz）の帯だけ通す
emgNoise n fs seed = unitRms (bqRun (bqMake LP fs (min 450 (0.45 * fs)) 0.707) (bqRun (bqMake HP fs 20 0.707) (whiteNoise n seed)))

-- 脳波らしい信号：低い周波数ほど大きい雑音 + 10 Hz のアルファ波（alpha = 混ぜる強さ 0〜1）
eegNoise :: Int -> Double -> Int -> Double -> U.Vector Double
eegNoise n fs seed alpha = unitRms (U.zipWith3 (\w hi al -> w + 0.35 * hi + 2 * alpha * al) slow fast rhythm)
  where
    slow = unitRms (bqRun (bqMake HP fs 0.5 0.707) (bqRun (bqMake LP fs 4 0.5) (whiteNoise n seed)))
    fast = unitRms (bqRun (bqMake LP fs 30 0.707) (whiteNoise n (seed + 1)))
    rhythm = unitRms (bqRun (bqMake BP fs 10 8) (whiteNoise n (seed + 2)))

-- ---- 高速フーリエ変換（基数 2。長さは 2 のべき）。X[k] = Σ x[n]·exp(−2πi·kn/N)
fft :: U.Vector Double -> U.Vector Double -> (U.Vector Double, U.Vector Double)
fft re0 im0 = runST $ do
  re <- U.thaw re0
  im <- U.thaw im0
  let n = U.length re0
      -- ビットを逆順にした番号へ並べかえる
      reorder !i !j = when (i < n) $ do
        let next bit k = if k .&. bit /= 0 then next (bit `shiftR` 1) (k `xor` bit) else k `xor` bit
            j' = next (n `shiftR` 1) j
        when (i < j') (M.unsafeSwap re i j' >> M.unsafeSwap im i j')
        reorder (i + 1) j'
      -- 長さ len の変換を、半分の長さの変換 2 つから作る
      stage len = when (len <= n) $ do
        let ang = (-2 * pi) / i2d len
        blocks len (len `shiftR` 1) (cos ang) (sin ang) 0
        stage (len * 2)
      blocks !len !half !wr !wi !i = when (i < n) $ do
        fly half wr wi i 0 1 0
        blocks len half wr wi (i + len)
      fly !half !wr !wi !i !k !cr !ci = when (k < half) $ do
        ur <- M.unsafeRead re (i + k)
        ui <- M.unsafeRead im (i + k)
        pr <- M.unsafeRead re (i + k + half)
        qi <- M.unsafeRead im (i + k + half)
        let vr = pr * cr - qi * ci
            vi = pr * ci + qi * cr
        M.unsafeWrite re (i + k) (ur + vr)
        M.unsafeWrite im (i + k) (ui + vi)
        M.unsafeWrite re (i + k + half) (ur - vr)
        M.unsafeWrite im (i + k + half) (ui - vi)
        fly half wr wi i (k + 1) (cr * wr - ci * wi) (cr * wi + ci * wr)
  reorder 1 0
  stage 2
  (,) <$> U.unsafeFreeze re <*> U.unsafeFreeze im

-- x[i0 .. i0+n) に窓 win（空なら窓なし）を掛けたパワースペクトル密度（片側、単位² / Hz）。長さ n/2 + 1、k 番目の周波数は k·fs/n
periodogram :: U.Vector Double -> Int -> Int -> Double -> U.Vector Double -> U.Vector Double
periodogram x i0 n fs win = U.generate (half + 1) (\k -> let r = U.unsafeIndex re k; m = U.unsafeIndex im k in (if k == 0 || k == half then 1 else 2) * (r * r + m * m) / (fs * ws))
  where
    half = n `div` 2
    seg = U.generate n (\i -> ix x (i0 + i))
    (xw, ws) = if U.null win then (seg, i2d n) else (U.zipWith (*) seg win, U.foldl' (\s w -> s + w * w) 0 win)
    (re, im) = fft xw (U.replicate n 0)

-- ---- 値を 1e-6 に丸めた整数の列のハッシュ（FNV-1a 32 ビット）。同じ中身なら同じ数
intHash :: [U.Vector Double] -> Word32
intHash = foldl' (U.foldl' byte4) 0x811c9dc5
  where byte4 h v = let q = fromIntegral (fromIntegral (jsRound (v * 1e6)) :: Int32) :: Word32
                    in foldl' (\g k -> (g `xor` ((q `shiftR` (8 * k)) .&. 255)) * 16777619) h [0 .. 3]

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

-- スペクトルの折れ線の点（いちばん大きい山を 0 dB）。画面の同じ列に入る点は、いちばん大きいものだけ
specPoints :: G -> U.Vector Double -> Double -> [(Float, Float)]
specPoints g p df = go (-9) (-999) [ (gX g (i2d k * df), 10 * log10 (max (ix p k / pm) 1e-12)) | k <- [1 .. U.length p - 1] ]
  where
    pm = U.foldl' max 1e-30 (U.drop 1 p)
    go _ _ [] = []
    go lastX best ((x, d) : rest)
      | x - lastX < 1.5 = go lastX (max best d) rest
      | lastX > 0 = (lastX, gY g best) : go x d rest
      | otherwise = go x d rest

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
