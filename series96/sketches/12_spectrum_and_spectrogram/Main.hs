-- ============================================
-- 12 スペクトルと時間 ─ 脳波の模型（fs = 250 Hz、約 33 秒）を FFT で周波数に分ける。全体を 1 回で変換したスペクトル（ピリオドグラム）はギザギザ。
-- 長さ L の区間に分けて（半分ずつ重ねる、ハン窓）平均するとなめらかになる（ウェルチ法）。そのかわり周波数の細かさ Δf = fs / L があらくなる。
-- 区間ごとのスペクトルを時間の順に並べたのがスペクトログラム。L が長いと周波数が細かく、短いと時間が細かい（Δf × Δt = 1）
-- ← → 区間の長さ L　N 乱数の種を変える　S 画面を保存（SVG）　　（FFT そのものはシリーズ 5）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Control.Monad.ST (runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl')
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Int (Int32)
import Data.Word (Word32, Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

fs12 :: Double
fs12 = 250                                    -- ★ サンプリング周波数（Hz）

n12 :: Int
n12 = 8192                                    -- ★ 点の数（2 のべき）

ls12 :: [Int]                                 -- ★ えらべる区間の長さ
ls12 = [32, 64, 128, 256, 512, 1024, 2048]

alpha12 :: [(Double, Double)]                 -- アルファ波（10 Hz のまわりのゆらぐリズム）が出ている時間（秒）。模型
alpha12 = [(4, 10), (26, 31)]

two12 :: (Double, Double)                     -- 10 Hz と 12 Hz の 2 つのリズムが同時に出ている時間（秒）。模型
two12 = (16, 22)

click12 :: [Double]                           -- 20 Hz の短い（0.25 秒）リズムが 2 回出る時刻（秒）。模型
click12 = [12.0, 13.0]

data World = World
  { wLi, wSeed :: !Int, wX, wWhole :: !(U.Vector Double)   -- 信号と、全体を 1 回で変換したスペクトル
  , wWelch :: !(U.Vector Double), wK :: !Int, wSg :: Spec, wImg :: Picture, wTones, wClicks :: !Bool }

world0 :: World
world0 = newSig12 (World 3 1 U.empty U.empty U.empty 0 (Spec [] 1 0) Blank False False)

main :: IO ()
main = runSketch (sketch "96-12 Spectrum and spectrogram" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure world0
  , skDraw  = draw
  , skEvent = event }

-- a〜b 秒のあいだ 1、はしは r 秒かけてなめらかに
gate12 :: Double -> (Double, Double) -> Double -> Double
gate12 t (a, b) r = clampv (min (t - a) (b - t) / r) 0 1

synth12 :: Int -> U.Vector Double             -- 単位は µV
synth12 seed = U.izipWith value (eegNoise n12 fs12 (10 * seed) 0) (unitRms (bqRun (bqMake BP fs12 10 8) (whiteNoise n12 (10 * seed + 5))))
  where
    value i bg al =
      let t = i2d i / fs12
          s f = sin (2 * pi * f * t)
      in 14 * bg + sum [ 26 * gate12 t ab 0.5 * al | ab <- alpha12 ] + 16 * gate12 t two12 0.5 * (s 10 + s 12) + sum [ 30 * gate12 t (c, c + 0.25) 0.05 * s 20 | c <- click12 ]

-- x[i0 .. i0+n) を長さ L の区間（半分重ね、ハン窓）に分けて、スペクトルを平均する。区間の数も返す
welch :: U.Vector Double -> Int -> Int -> Int -> Double -> (U.Vector Double, Int)
welch x i0 n len fs = (U.map (/ i2d (max 1 k)) (foldl' (U.zipWith (+)) (U.replicate (len `div` 2 + 1) 0) ps), k)
  where w = hannWin len
        ps = [ periodogram x s len fs w | s <- takeWhile (\s -> s + len <= i0 + n) (iterate (+ len `div` 2) i0) ]
        k = length ps

-- スペクトログラム：列（区間ごとのスペクトル）、区間をずらす幅、周波数の数
data Spec = Spec { sCols :: [U.Vector Double], sHop, sNb :: !Int }

spectrogram :: U.Vector Double -> Int -> Double -> Double -> Spec   -- 区間を L/4 ずつずらして、fMax までのスペクトルを並べる
spectrogram x len fs fMax = Spec [ U.take nb (periodogram x s len fs w) | s <- [0, hop .. U.length x - len] ] hop nb
  where hop = len `div` 4
        w = hannWin len
        nb = min (len `div` 2) (floorI (fMax * i2d len / fs)) + 1

bandMean :: U.Vector Double -> Int -> Double -> Double -> Double -> Double   -- f1〜f2 Hz の平均
bandMean c len fs f1 f2 = let v = U.ifilter (\k _ -> let f = i2d k * fs / i2d len in f >= f1 && f <= f2) c in meanV v

relScatter :: U.Vector Double -> Int -> Int -> Double   -- k1〜k2 番目のばらつき（標準偏差 ÷ 平均）
relScatter p k1 k2 = rmsOf (U.map (subtract m) v) / m
  where v = U.slice k1 (k2 - k1 + 1) p
        m = meanV v

-- 10 Hz と 12 Hz の山が分かれて見えるか：11 Hz の谷が、両方の山の半分より低い
twoPeaks :: U.Vector Double -> Int -> Double -> Bool
twoPeaks p len fs = bin 12 - bin 10 >= 2 && level 11 < 0.5 * min (level 10) (level 12)
  where bin f = jsRound (f * i2d len / fs)
        level = ix p . bin

-- 12 秒と 13 秒の 20 Hz のリズムが分かれて見えるか：あいだ（12.62 秒）が、両方の半分より低い
twoClicks :: Spec -> Int -> Double -> Bool
twoClicks sg len fs = level 12.62 < 0.5 * min (level 12.12) (level 13.12)
  where nc = length (sCols sg)
        level t = let j = max 0 (min (nc - 1) (jsRound ((t * fs - i2d len / 2) / i2d (sHop sg)))) in bandMean (at' (sCols sg) j U.empty) len fs (20 - fs / i2d len) (20 + fs / i2d len)

-- 10 Hz と 12 Hz が同時に出ている区間（16.5 秒から 5 秒ぶん。L がそれより長ければ L 点ぶん）だけで調べる
twoTones :: U.Vector Double -> Int -> Double -> Bool
twoTones x len fs = twoPeaks (fst (welch x i0 (min (U.length x - i0) (max (floorI (5 * fs)) len)) len fs)) len fs
  where i0 = jsRound (16.5 * fs)

lenOf :: World -> Int
lenOf w = at' ls12 (wLi w) 256

newSig12, rebuild12 :: World -> World
newSig12 w = let x = synth12 (wSeed w) in rebuild12 w { wX = x, wWhole = periodogram x 0 n12 fs12 (hannWin n12) }
rebuild12 w = w { wWelch = p, wK = k, wSg = sg, wImg = specImage sg, wTones = twoTones x len fs12, wClicks = twoClicks sg len fs12 }
  where x = wX w
        len = lenOf w
        (p, k) = welch x 0 n12 len fs12
        sg = spectrogram x len fs12 40

-- スペクトログラムの絵（2 × 2 画素 = 1 区間 × 1 周波数）。いちばん強いところを 0 dB として、−35〜0 dB を暗い → 緑 → 黄に
specImage :: Spec -> Picture
specImage sg = pixelImage (2 * nc) (2 * nb) 1 (\x y -> shade (U.unsafeIndex cells ((x `div` 2) * nb + nb - 1 - y `div` 2)))
  where
    nc = length (sCols sg)
    nb = sNb sg
    cells = U.concat (sCols sg)
    mx = U.foldl' max 1e-30 cells
    shade v = let u = clampv (1 + 10 * log10 (max (v / mx) 1e-12) / 35) 0 1
              in if u < 0.6 then mix bgC greenC (u / 0.6) else mix greenC (255, 240, 150) ((u - 0.6) / 0.4)
    mix (r0, g0, z0) (r1, g1, z1) s = (go r0 r1, go g0 g1, go z0 z1)
      where go a b = w8 (realToFrac a + (realToFrac b - realToFrac a) * s)

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Spectrum and time: the segment length L trades frequency detail for time detail"
      ("<- ->: segment length L = " ++ show len ++ " points (" ++ fmtN (i2d len / fs12) 2 ++ " s)    N: seed = " ++ show (wSeed w) ++ "    S: save    (EEG model, fs = " ++ showNum fs12 ++ " Hz; the FFT itself: series 5)")
  -- スペクトログラム（上の波形と時間をそろえる）。枠からはみ出した分は、上下を背景の色でかくす
  , plotPanel gS tks [0, 10 .. 40]
  , imageTL xa (yAt fTop) (xb - xa) (yAt (-0.5 * df) - yAt fTop) (2 * nc) (2 * sNb sg) (wImg w)
  , Color (col bgC) (Pictures [rectTL (gx gS) (gy gS - 30) (gw gS) 30, rectTL (gx gS) (gy gS + gh gS) (gw gS) 30])
  , plotAxes gA "time (s)" "signal (uV): noise + alpha rhythm (4-10 s, 26-31 s) + 10 and 12 Hz (16-22 s) + two short 20 Hz bursts (12 s, 13 s)" tks [-100, 0, 100]
  , drawTrace gA (wX w) greenC 1 0 n12 fs12 0
  , plotNames gS "time (s)" ("spectrogram: frequency (Hz), bright = strong (-35 to 0 dB), 1 cell = " ++ fmtN (i2d (sHop sg) / fs12) 2 ++ " s x " ++ fmtN df 2 ++ " Hz") tks [0, 10 .. 40]
  -- 左下：全体のスペクトルとウェルチ法
  , plotAxes gP "frequency (Hz)" "power spectral density (dB, 0 dB = 1 uV^2 / Hz)" [0, 10, 20, 30, 40] [-10, 0, 10, 20, 30]
  , Color (colA 150 dimC) (polyline 1 [ (gX gP f, gY gP (dB (ix (wWhole w) k))) | k <- [1 .. floorI (40 * i2d n12 / fs12)], let f = i2d k * fs12 / i2d n12 ])
  , curveXY gP amberC 2.2 pb
  , if len <= 256 then Pictures [ dotAt gP amberC 5 f v | (f, v) <- pb ] else Blank
  , legend 650 556 [(dimC, "one transform of everything (" ++ show n12 ++ " points, df = " ++ fmtN (fs12 / i2d n12) 3 ++ " Hz)"), (amberC, "Welch: mean of K = " ++ show (wK w) ++ " segments (half overlap, Hann)")]
  , note ("df = fs/L = " ++ fmtN df 2 ++ " Hz    dt = L/fs = " ++ fmtN (i2d len / fs12) 2 ++ " s    df x dt = 1") 650 622 inkC
  , notes 650 646 19 dimC
      [ "scatter (sd / mean, 25-40 Hz): one transform " ++ fmtN (relScatter (wWhole w) (ceilI (25 * i2d n12 / fs12)) (floorI (40 * i2d n12 / fs12))) 2
      , "   Welch " ++ (if kHi - kLo >= 2 then fmtN (relScatter (wWelch w) kLo kHi) 2 else "(too few points)") ]
  , note ("10 and 12 Hz (16.5-21.5 s): " ++ (if wTones w then "two separate peaks" else "merged into one (L too short)")) 650 692 (if wTones w then greenC else roseC)
  , note ("20 Hz bursts at 12 s and 13 s: " ++ (if wClicks w then "seen as two" else "merged into one (dt too coarse)")) 650 716 (if wClicks w then greenC else roseC)
  , drawSelfTest env selfTest ]
  where
    len = lenOf w
    sg = wSg w
    nc = length (sCols sg)
    dur = i2d n12 / fs12
    tks = [0, 5 .. 30]
    df = fs12 / i2d len
    gA = graph 70 125 1150 100 0 dur (-110) 110
    gS = graph 70 285 1150 190 0 dur 0 40
    gP = graph 70 545 560 165 0 40 (-15) 30
    hop = i2d (sHop sg)
    xa = gX gS ((i2d len / 2 - hop / 2) / fs12)
    xb = gX gS ((i2d (nc - 1) * hop + i2d len / 2 + hop / 2) / fs12)
    fTop = (i2d (sNb sg) - 0.5) * df
    yAt f = gy gS + gh gS * d2f (1 - f / 40)
    dB v = 10 * log10 (max v 1e-12)
    pb = [ (f, dB v) | (k, v) <- zip [0 :: Int ..] (U.toList (wWelch w)), let f = i2d k * df, f <= 40 ]
    kLo = ceilI (25 * i2d len / fs12)
    kHi = floorI (40 * i2d len / fs12)

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just KR -> pure (rebuild12 w { wLi = min (length ls12 - 1) (wLi w + 1) })
  Just KL -> pure (rebuild12 w { wLi = max 0 (wLi w - 1) })
  Just (KC 'n') -> pure (newSig12 w { wSeed = wSeed w `mod` 99 + 1 })
  Just (KC 's') -> saveSvg "spectrum_and_spectrogram" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. L を 2048 にすると、10 Hz と 12 Hz の 2 本の線は見える？ そのとき 12 秒と 13 秒の 20 Hz のリズムは 2 つに見える？
-- 2. L を 32 にすると逆になる。両方を同時に細かく見ることはできるだろうか（Δf × Δt = 1）
-- 3. ウェルチ法の「ばらつき」は、区間の数 K が増えるとどう変わる？ 1 / √K とくらべよう
-- 4. ★ alpha12 の時間を変えて、スペクトログラムのどこが光るかを予想してから確かめよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("パーセバルの等式：Σ x² = (1/N) Σ |X|²（相対誤差 < 1e-9）", abs (e1 - e2 / 1024) / e1 < 1e-9 && e1 > 100)
  , ("40 周期ちょうどの余弦は 40 番目だけに山が立ち、スペクトルの合計 × Δf = 2 乗平均（4.5）", argMaxV ps == 40 && near (U.sum ps * 250 / 1024) 4.5 1e-9 && ix ps 39 < 1e-12 * ix ps 40)
  , ("白色雑音：1 回のスペクトルのばらつき ≈ 1（" ++ fmtN r1 2 ++ "）、ウェルチ法（L = 256、K = " ++ show kw ++ "）は 0.25 より小さい（" ++ fmtN r2 2 ++ "）", r1 > 0.85 && r1 < 1.15 && r2 < 0.25 && r2 > 0.02 && kw == 63)
  , ("ウェルチ法の平らな高さ = 分散 ÷ (fs/2)（白色雑音、± 10 %）", near (meanV (U.slice 2 125 ww)) (1 / 125) (0.1 / 125))
  , ("スペクトログラム：アルファ波の出ている時間の 8〜12 Hz は、出ていない時間の 5 倍以上", length on > 5 && length off > 3 && meanOf on > 5 * meanOf off)
  , ("10 Hz と 12 Hz（16.5 秒からの 5 秒）：L = 512（Δf 0.49 Hz）では 2 つの山に分かれ、L = 64（Δf 3.9 Hz）では分かれない", twoTones x 512 250 && not (twoTones x 64 250))
  , ("20 Hz の 2 回のリズム：L = 64（0.26 秒）では 2 つに分かれ、L = 1024（4.1 秒）では分かれない。どちらも Δf × Δt = 1", clicksAt 64 && not (clicksAt 1024) && near ((250 / 64) * (64 / 250)) 1 1e-12)
  , ("同じ種なら同じ信号、種を変えると変わる", intHash [x] == intHash [synth12 1] && intHash [x] /= intHash [synth12 2]) ]
  where
    noise = whiteNoise 1024 12
    (re, im) = fft noise (U.replicate 1024 0)
    e1 = U.sum (U.map (^ (2 :: Int)) noise)
    e2 = U.sum (U.zipWith (\a b -> a * a + b * b) re im)
    ps = periodogram (U.generate 1024 (\i -> 3 * cos ((2 * pi * 40 * i2d i) / 1024))) 0 1024 250 U.empty
    wn = whiteNoise 8192 77
    (ww, kw) = welch wn 0 8192 256 250
    r1 = relScatter (periodogram wn 0 8192 250 U.empty) 10 4000
    r2 = relScatter ww 2 126
    x = synth12 1
    sg = spectrogram x 256 250 40
    alphaIn a b = [ bandMean c 256 250 8 12 | (j, c) <- zip [0 ..] (sCols sg), let t = i2d (j * sHop sg + 128) / 250, t > a, t < b ]
    on = alphaIn 5 9
    off = alphaIn 23 25
    clicksAt len = twoClicks (spectrogram x len 250 40) len 250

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

hannWin :: Int -> U.Vector Double
hannWin n = U.generate n (\i -> 0.5 - 0.5 * cos ((2 * pi * i2d i) / i2d n))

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

-- w × h の画素の絵（1 行目が上）を、左上 (x, y)・大きさ bw × bh に置く（view の中の上下の反転を元にもどす）
imageTL :: Float -> Float -> Float -> Float -> Int -> Int -> Picture -> Picture
imageTL x y bw bh w h pic = Translate (x + bw / 2) (y + bh / 2) (Scale (bw / i2f w) (negate bh / i2f h) pic)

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
