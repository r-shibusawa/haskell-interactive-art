-- ============================================
-- 03 雑音の動物園 ─ 心電図（模型、fs = 1000 Hz）に混ざる 5 種類の雑音（どれも模型）を、1 つずつ足したり引いたりする。
-- ① 電源のハム（50 / 60 Hz）② 基線のゆれ（呼吸、0.25 Hz ほど）③ 筋電の混入（20〜450 Hz）④ 体の動き（電極がずれてゆれる）⑤ 白色雑音。
-- 「設定の SNR」になるように、入っている雑音をまとめて同じ倍率で大きく／小さくし、きれいな信号とくらべて SNR（dB）を測る。
-- SNR = 10·log10（信号のパワー ÷ 雑音のパワー）。10 dB 下がると雑音のパワーは 10 倍、大きさ（RMS）は約 3.16 倍
-- 1〜5 雑音を入れる／はずす　A 全部入れる　0 全部はずす　← → 設定の SNR　H ハム 50 / 60 Hz　スペース 止める／動かす　S 画面を保存（SVG）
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

fs03, dur03 :: Double
fs03 = 1000                                   -- ★ サンプリング周波数（Hz）
dur03 = 20                                    -- ★ 長さ（秒）

wt03 :: [Double]                              -- ★ 5 種類の雑音の大きさの比（RMS）
wt03 = [1, 1.5, 0.6, 1.2, 0.5]

info03 :: [(String, String, String, RGB)]     -- 名前、どこにいるか（周波数）、取り方、色
info03 =
  [ ("mains hum", "one line, 50 / 60 Hz", "notch (07), adaptive filter (11)", amberC)
  , ("baseline wander", "below 0.5 Hz (breath)", "high-pass (06)", cyanC)
  , ("muscle noise", "wide, 20-450 Hz", "low-pass (06), bands overlap", roseC)
  , ("motion", "2-5 Hz, now and then", "overlaps the ECG: fix the electrode", (200, 150, 255))
  , ("white noise", "all frequencies equally", "averaging (09), narrower band", dimC) ]

data World = World
  { wOn :: ![Bool], wSet :: !Double, wHum :: !Double, wRun :: !Bool, wT :: !Double, wParts :: [U.Vector Double]
  , wScale :: !Double, wMix :: !(U.Vector Double), wSnr, wNoise :: !Double }   -- 倍率、混ざった信号、測った SNR、雑音の RMS（合計）

world0 :: World
world0 = rebuild03 (World [True, True, False, False, True] 6 50 True 0 (partsFor 50) 0 U.empty 0 0)

main :: IO ()
main = runSketch (sketch "96-03 Noise zoo" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure world0
  , skStep  = \_ dt w -> pure (if wRun w then w { wT = (wT w + realToFrac dt) `mod'` (dur03 - 4) } else w)
  , skDraw  = draw
  , skEvent = event }

n03 :: Int
n03 = floorI (fs03 * dur03)

clean03 :: U.Vector Double
clean03 = ecgWave n03 fs03 (beatTimes dur03 72 0.03 5)

partsFor :: Double -> [U.Vector Double]
partsFor = makeParts n03 fs03 31

-- 5 種類の雑音。どれも RMS = 1（ハムは振幅 √2 の正弦波、白色雑音は分散 1）
makeParts :: Int -> Double -> Int -> Double -> [U.Vector Double]
makeParts n fs seed humF = [hum, unitRms base, emgNoise n fs (seed + 1), unitRms (U.map (subtract (meanV mot)) mot), whiteNoise n (seed + 2)]
  where
    time i = i2d i / fs
    hum = U.generate n (\i -> sqrt 2 * sin (2 * pi * humF * time i))
    base = U.generate n (\i -> sin (2 * pi * 0.25 * time i) + 0.5 * sin (2 * pi * 0.07 * time i + 1))
    -- 体の動き：2〜6 秒おきに、電極がずれて 2〜5 Hz でゆれながら静まる
    mot = U.accum (+) (U.replicate n 0)
      [ (i, a * exp (-u / tau') * sin (2 * pi * f0 * u))
      | (i0, a, tau', f0) <- withSeed seed (rnd >>= \u -> jolts (1 + 2 * u)), i <- [i0 .. min n (i0 + 3 * floorI fs) - 1], let u = i2d (i - i0) / fs ]
    jolts t | t >= i2d n / fs = pure []
            | otherwise = do
                sg <- rnd
                a <- rnd
                ta <- rnd
                f <- rnd
                gap <- rnd
                fmap ((floorI (t * fs), (if sg < 0.5 then -1 else 1) * (0.5 + a), 0.15 + 0.25 * ta, 2 + 3 * f) :) (jolts (t + 2 + 4 * gap))

-- 設定の SNR になる倍率：雑音どうしは無関係と考えて、パワー（RMS の 2 乗）を足す
noiseScale :: U.Vector Double -> [Bool] -> [Double] -> Double -> Double
noiseScale clean on wts snr = if sw > 0 then sqrt (rmsOf clean ^ (2 :: Int) / 10 ** (snr / 10) / sw) else 0
  where sw = sum [ v * v | (True, v) <- zip on wts ]

mixNoise :: U.Vector Double -> [U.Vector Double] -> [Bool] -> [Double] -> Double -> U.Vector Double
mixNoise clean parts on wts snr = foldl' (\o (v, p) -> U.zipWith (\x y -> x + sc * v * y) o p) clean [ (v, p) | (True, v, p) <- zip3 on wts parts ]
  where sc = noiseScale clean on wts snr

rebuild03 :: World -> World
rebuild03 w = w { wScale = noiseScale clean03 (wOn w) wt03 (wSet w), wMix = mixed, wSnr = snrDb clean03 mixed, wNoise = rmsOf (U.zipWith (-) mixed clean03) }
  where mixed = mixNoise clean03 (wParts w) (wOn w) wt03 (wSet w)

niceTop :: Double -> Double                   -- 1・2・5 × 10 の何乗か、で v 以上の数
niceTop v = (if m <= 1 then 1 else if m <= 2 then 2 else if m <= 5 then 5 else 10) * p
  where p = 10 ** i2d (floorI (log10 v))
        m = v / p

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Noise zoo: add and remove five kinds of noise, and measure the SNR (dB)"
      ("1-5: noise on / off    A: all    0: none    <- ->: set SNR = " ++ showNum (wSet w) ++ " dB    H: hum " ++ showNum (wHum w) ++ " Hz    Space: stop / go    S: save    fs = " ++ showNum fs03 ++ " Hz")
  , plotAxes gM "" "measured = ECG model + noise (mV)   white = the clean ECG" tk [-1, 0, 1]
  , drawTrace gM (wMix w) greenC 1.2 i0 nW fs03 t0
  , drawTrace gM clean03 inkC 1 i0 nW fs03 t0
  , Pictures (zipWith3 strip [0 ..] rows (wParts w))
  -- 右：表と SNR
  , note "noise (all models), where it lives -> a cure" bx (by - 14) inkC
  , Pictures (zipWith card [0 ..] rows)
  , noteS 17 ("measured SNR = " ++ (if any (wOn' w) [0 .. 4] then fmtN (wSnr w) 2 ++ " dB" else "inf (no noise)")) bx sy greenC
  , note ("set value = " ++ showNum (wSet w) ++ " dB") bx (sy + 22) greenC
  , note ("RMS: signal " ++ fmtN (1000 * rmsClean) 0 ++ " uV, noise (total) " ++ fmtN (1000 * wNoise w) 0 ++ " uV") bx (sy + 46) inkC
  , notes bx (sy + 72) 19 dimC
      [ "SNR = 10 log10(signal power / noise power)"
      , "power = RMS squared. Unrelated noises: powers"
      , "add (RMS values do not). Measured and set"
      , "differ a little because the record is finite."
      , "We know the clean signal only because it is"
      , "synthetic; in real life the SNR is estimated." ]
  , note "shares of the noise power" bx (sy + 196) inkC
  , Pictures (shares bx (zip [1 ..] rows))
  , drawSelfTest env selfTest ]
  where
    rows = zip3 (wOn w) wt03 info03
    wOn' q k = at' (wOn q) k False
    i0 = floorI (wT w * fs03)
    nW = 4000
    t0 = i2d i0 / fs03
    tk = [ i2d (ceilI t0) + k | k <- [0 .. 3] ]
    gM = graph 70 125 640 150 t0 (t0 + 4) (-1.2) 1.8
    yr = niceTop (max 0.05 (2.5 * wScale w * max 0.5 (maximum (0 : [ v | (True, v, _) <- rows ]))))
    strip k (on, wt, (nm, _, _, c)) part =
      let g = graph 70 (322 + i2f k * 86) 640 54 t0 (t0 + 4) (-yr) yr
          sc = wScale w * wt
          title = show (k + 1 :: Int) ++ "  " ++ nm ++ (if on then " (mV)   RMS = " ++ fmtN (1000 * sc) 0 ++ " uV" else "   - off")
      in Pictures [ plotAxes g (if k == 4 then "time (s)" else "") title (if k == 4 then tk else []) [-yr, 0, yr]
                  , if on then drawTrace g (U.map (sc *) (U.slice i0 (min nW (U.length part - i0)) part)) c 1.2 0 nW fs03 t0 else Blank ]
    bx = 770
    by = 126
    card k (on, _, (nm, band, cure, c)) =
      let y = by + i2f k * 60
      in Pictures [ panelBox bx y 470 54, Color (col (if on then c else lineC)) (rectTL bx y 6 54)
                  , note (show (k + 1 :: Int) ++ " " ++ nm ++ (if on then "" else " (off)")) (bx + 14) (y + 21) (if on then inkC else dimC)
                  , sayR band (bx + 464) (y + 21) 14 (col (if on then c else dimC))
                  , note ("-> " ++ cure) (bx + 14) (y + 43) dimC ]
    sy = by + 5 * 60 + 24
    sw = max 1e-9 (sum [ v * v | (True, v, _) <- rows ])
    shares _ [] = []
    shares x ((k, (on, v, (_, _, _, c))) : rest)
      | not on = shares x rest
      | otherwise = let bw = d2f (450 * v * v / sw)
                    in Color (col c) (rectTL x (sy + 206) (max 1 (bw - 1)) 18) : (if bw > 26 then sayC (show (k :: Int)) (x + bw / 2) (sy + 220) 14 (col bgC) else Blank) : shares (x + bw) rest

rmsClean :: Double
rmsClean = rmsOf clean03

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just (KC c) | c >= '1' && c <= '5' -> new w { wOn = [ if k == fromEnum c - fromEnum '1' then not v else v | (k, v) <- zip [0 ..] (wOn w) ] }
  Just (KC 'a') -> new w { wOn = replicate 5 True }
  Just (KC '0') -> new w { wOn = replicate 5 False }
  Just KR -> new w { wSet = min 30 (wSet w + 2) }
  Just KL -> new w { wSet = max (-10) (wSet w - 2) }
  Just (KC 'h') -> let f = if wHum w == 50 then 60 else 50 in new w { wHum = f, wParts = partsFor f }
  Just (KC ' ') -> pure w { wRun = not (wRun w) }
  Just (KC 's') -> saveSvg "noise_zoo" env (draw env w) >> pure w
  _ -> pure w
  where new = pure . rebuild03

-- ---------- やってみよう ----------
-- 1. 0 で全部はずしてから、1〜5 を 1 つずつ入れよう。同じ SNR でも、波形の「読みにくさ」は雑音の種類でちがう？
-- 2. ← で SNR を 0 dB にしよう（信号と雑音のパワーが同じ）。R 波はまだ見える？ P 波や T 波は？
-- 3. SNR を 20 dB から 0 dB に下げると、雑音の RMS は何倍になる？（20 dB = パワー 100 倍 = 大きさ 10 倍）
-- 4. ★ wt03 を [0, 0, 1, 0, 0]（筋電だけ）にして、06 のローパスで取れるか予想しよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("5 種類の雑音はどれも RMS = 1（± 2 %）にそろえてある", length p == 5 && all (\a -> near (rmsOf a) 1 0.02) p)
  , ("60 秒の記録で全部入れると、測った SNR = 設定の SNR（0・10・20 dB、差は最大 " ++ fmtN worst 2 ++ " dB < 0.3 dB）", worst < 0.3 && worst > 0)
  , ("ハムだけなら、測った SNR は設定と 0.05 dB 以内（差 " ++ fmtN h 3 ++ " dB）", h < 0.05)
  , ("全部はずすと、測った信号はきれいな心電図そのもの", mixNoise c p none wt03 0 == c && noiseScale c none wt03 0 == 0)
  , ("SNR を 20 dB 下げると雑音の大きさは 10 倍（1e-9 以内）", near (noiseScale c every wt03 0 / noiseScale c every wt03 20) 10 1e-9)
  , ("すみか：ハムは 50 Hz の正弦波（振幅 √2）、筋電は 5 Hz より下に " ++ fmtN (100 * emgLow) 1 ++ " % しかなく、基線のゆれは 5 Hz より上に " ++ fmtN (100 * baseHigh) 2 ++ " % しかない", near (2 * s50 / 1000) (sqrt 2) 1e-9 && emgLow < 0.1 && baseHigh < 0.05)
  , ("同じ種なら同じ雑音（整数のハッシュが一致）、種を変えるとちがう", intHash (short 31) == intHash (short 31) && intHash (short 31) /= intHash (short 32)) ]
  where
    n = 60000
    c = ecgWave n 1000 (beatTimes 60 72 0.03 5)
    p = makeParts n 1000 31 50
    part k = at' p k U.empty
    every = replicate 5 True
    none = replicate 5 False
    worst = maximum [ abs (snrDb c (mixNoise c p every wt03 s) - s) | s <- [0, 10, 20] ]
    h = abs (snrDb c (mixNoise c p [True, False, False, False, False] wt03 12) - 12)
    s50 = U.sum (U.imap (\i v -> v * sin ((2 * pi * 50 * i2d i) / 1000)) (U.take 1000 (part 0)))
    emgLow = rmsIn 2000 (n - 2000) (bqRun (bqMake LP 1000 5 0.707) (part 2))
    baseHigh = rmsIn 5000 (n - 5000) (bqRun (bqMake HP 1000 5 0.707) (part 1))
    short seed = makeParts 4000 1000 seed 50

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

rmsIn :: Int -> Int -> U.Vector Double -> Double   -- i0 番目から n 点だけの RMS
rmsIn i0 n = rmsOf . U.take n . U.drop i0

unitRms :: U.Vector Double -> U.Vector Double      -- RMS = 1 にそろえる
unitRms a = let r = rmsOf a in if r > 0 then U.map (/ r) a else a

-- 信号対雑音比（dB）= 10·log10（きれいな信号のパワー ÷ 差のパワー）
snrDb :: U.Vector Double -> U.Vector Double -> Double
snrDb clean noisy = 10 * log10 (ps / max pn 1e-300)
  where
    ps = U.foldl' (\s v -> s + v * v) 0 clean
    pn = U.foldl' (\s d -> s + d * d) 0 (U.zipWith (-) noisy clean)

-- ---- ほかの合成信号（模型）。どれも RMS = 1 にそろえて返すので、使う側で大きさ（mV・µV）を掛ける
emgNoise :: Int -> Double -> Int -> U.Vector Double   -- 筋電図らしい雑音：白色雑音を 20 Hz〜（fs の 0.45 倍か 450 Hz）の帯だけ通す
emgNoise n fs seed = unitRms (bqRun (bqMake LP fs (min 450 (0.45 * fs)) 0.707) (bqRun (bqMake HP fs 20 0.707) (whiteNoise n seed)))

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
