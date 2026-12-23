-- ============================================
-- 06 ゆらぎの周波数 ─ RR 間隔のゆらぎを「どの速さのゆらぎがどれだけあるか」に分ける（スペクトル）。
-- RR 間隔は拍が来たときにしか分からないので、時間の間隔がそろっていない。そこで、まず直線でつないで 4 Hz の等間隔に直し、
-- 平均を引き、ハン窓をかけて、FFT（1024 点 = 256 秒、周波数のきざみ 4/1024 ≒ 0.0039 Hz）でパワーを出す。
-- 低周波 LF = 0.04〜0.15 Hz、高周波 HF = 0.15〜0.4 Hz。呼吸のゆらぎは呼吸の速さのところに山を作る。
-- RR 間隔は模型（平均 + 呼吸のゆらぎ + 0.1 Hz のゆらぎ + 種つきの雑音）。FFT のしくみはシリーズ 5
-- 操作：← → 呼吸の速さ　↑ ↓ 呼吸によるゆらぎの大きさ　L 0.1 Hz のゆらぎを入れる／消す　N 種を変える　0 もとに戻す　S 画面を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2, at)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.Char (toLower)
import Data.List (foldl')
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

fsR, meanRr :: Double
fsR = 4                                       -- ★ 等間隔に直すときの標本化周波数 [Hz]
meanRr = 0.85                                 -- ★ 平均の RR 間隔 [s]

nFft, nBeat :: Int
nFft = 1024                                   -- ★ FFT の点の数（2 のべき）。4 Hz で 256 秒ぶん
nBeat = 340                                   -- ★ 拍の数（256 秒より長くなるように）

data World = World
  { wFResp, wResp :: !Double                  -- 呼吸の速さ [Hz]、呼吸によるゆらぎの大きさ [s]
  , wLfOn   :: !Bool
  , wSeed   :: !Int
  , wPhase  :: !Double
  , wRr     :: ![Double]
  , wX      :: !Sig                           -- 4 Hz に直した列 [ms]
  , wSp     :: !Spec
  , wTest   :: [(String, Bool)] }

world0 :: World
world0 = rebuild (World 0.25 0.04 True 6 0 [] U.empty (Spec U.empty U.empty 1) selfTest)

main :: IO ()
main = runSketch (sketch "97-06 HRV spectrum" world0)
  { skBack  = col bgc
  , skStart = \_ -> printSelfTest selfTest >> (pure $! world0)
  , skStep  = \_ dt w -> pure w { wPhase = wPhase w + msOf dt / 1000 }
  , skDraw  = draw
  , skEvent = event }

makeRr :: Double -> Double -> Double -> Int -> [Double]    -- RR 間隔 [s]
makeRr fr resp lf = makeRR nBeat (RRp { rrMean = meanRr, rrResp = resp, rrFResp = fr, rrLf = lf, rrDrift = 0, rrSd = 0.006 })

-- 不等間隔 → 等間隔。RR[i] を「その拍が終わった時刻」に置き、直線でつなぐ → n 点 [ms]
resampleRR :: [Double] -> Double -> Int -> Sig
resampleRR rr fsr n = U.fromList (go 0 0)
  where
    v = U.fromList rr
    ts = U.postscanl' (+) 0 v
    t = outAt ts
    go i j0
      | i >= n = []
      | otherwise =
          let tq = t 0 + i2d i / fsr
              j = until (\k -> not (k + 2 < U.length ts && t (k + 1) < tq)) (+ 1) j0
              f = clampv ((tq - t j) / (t (j + 1) - t j)) 0 1
          in 1000 * (outAt v j + f * (outAt v (j + 1) - outAt v j)) : go (i + 1) j

data Spec = Spec { spF, spP :: !Sig, spDf :: !Double }     -- 周波数 [Hz]、パワー [ms²/Hz]、きざみ [Hz]

hrvSpectrum :: Sig -> Double -> Spec          -- 等間隔の列 x [ms] → 片側のスペクトル（平均を引いてハン窓）
hrvSpectrum x fsr = Spec (U.generate (half + 1) (\k -> i2d k * fsr / i2d n)) (U.generate (half + 1) power) (fsr / i2d n)
  where
    n = U.length x
    half = n `div` 2
    m = meanV x
    win = U.generate n (\i -> 0.5 * (1 - cos (2 * pi * i2d i / i2d n)))
    w2 = U.sum (U.map (\q -> q * q) win)
    (re, im) = fftRadix2 (U.zipWith (\v q -> (v - m) * q) x win) (U.replicate n 0)
    power k = (if k == 0 || k == half then 1 else 2) * (outAt re k * outAt re k + outAt im k * outAt im k) / (fsr * w2)

lfBand, hfBand :: (Double, Double)            -- 帯の区切り [Hz]
lfBand = (0.04, 0.15)
hfBand = (0.15, 0.4)

bandPower :: Spec -> (Double, Double) -> Double            -- 帯の中のパワー [ms²]
bandPower s (lo, hi) = U.sum (U.zipWith (\f p -> if f >= lo && f < hi then p * spDf s else 0) (spF s) (spP s))

peakFreq :: Spec -> Double -> Double -> Double             -- lo〜hi でいちばん高い山の周波数
peakFreq s lo hi = fst (U.foldl' (\(bf, bp) (f, p) -> if f >= lo && f <= hi && p > bp then (f, p) else (bf, bp)) (0 / 0, -1) (U.zip (spF s) (spP s)))

rebuild :: World -> World
rebuild w = let rr = makeRr (wFResp w) (wResp w) (if wLfOn w then 0.03 else 0) (wSeed w)
                x = resampleRR rr fsR nFft
            in w { wRr = rr, wX = x, wSp = hrvSpectrum x fsR }

draw :: Env -> World -> Picture
draw env w = screen env (wTest w) "HRV spectrum: sorting the changes of the RR interval by their speed"
  ("<- -> breathing (now " ++ fmtN fr 2 ++ " Hz = " ++ fmtN (fr * 60) 0 ++ " /min)   up/down its size (+-" ++ fmtN amp 0 ++ " ms)   L 0.1 Hz part (" ++ (if wLfOn w then "on" else "off") ++ ")   N seed   0 reset   S save (SVG)")
  [ -- 上：最初の 60 秒。拍ごとの点（不等間隔）と、4 Hz に直した線
    plotAxes g1 "time [s] (first 60 s)" "RR interval [ms]   dots = beats (uneven in time), line = joined and resampled at 4 Hz" [0, 10 .. 60] [700, 800, 900, 1000]
  , drawCurve g1 (U.take 240 (wX w)) grnc 1.5 (\i -> headOr 0 (wRr w) + i2d i / fsR)
  , Pictures [ discAt cyanc (gX g1 t) (gY g1 (v * 1000)) 5 | (t, v) <- takeWhile ((<= 60) . fst) (zip (drop 1 (scanl (+) 0 (wRr w))) (wRr w)) ]
  , let tc = gX g1 (wPhase w * 6 - 60 * i2d (floorI (wPhase w / 10))) in seg dimc 1 (tc, gy g1) (tc, gy g1 + gh g1)     -- 流れる線（見ているだけ）
  -- 下：スペクトル
  , plotAxes g2 "frequency [Hz]" ("power [ms^2/Hz] (256 s, step " ++ fmtN (spDf s) 4 ++ " Hz)") [0, 0.04, 0.15, 0.25, 0.4, 0.5] [0, top / 2, top]
  , band ambc 0.04 0.15
  , band cyanc 0.15 0.4
  , note "LF (low)" (gX g2 0.04 + 8) (gy g2 + 20) ambc 14
  , note "HF (high)" (gX g2 0.15 + 8) (gy g2 + 20) cyanc 14
  , drawCurve g2 (spP s) ink 1.8 (outAt (spF s))
  , seg redc 1.5 (xr, gy g2 + 46) (xr, gy g2 + 60)         -- 設定した呼吸の速さの印
  , note "breathing" (xr + 8) (gy g2 + 58) redc 14
  -- 右下：数値
  , note ("LF power (0.04-0.15 Hz) = " ++ fmtN lf 0 ++ " ms^2") x0 y0 ambc 15
  , note ("HF power (0.15-0.4 Hz) = " ++ fmtN hf 0 ++ " ms^2") x0 (y0 + 28) cyanc 15
  , note ("LF / HF = " ++ fmtN (lf / max 1e-9 hf) 2) x0 (y0 + 56) ink 15
  , note ("highest peak = " ++ fmtN (peakFreq s 0.04 0.5) 3 ++ " Hz (set " ++ fmtN fr 2 ++ " Hz)") x0 (y0 + 84) ink 14
  , note (if inLf then "the breathing peak is now in the LF band" else "the breathing peak is now in the HF band") x0 (y0 + 120) (if inLf then ambc else cyanc) 14
  , notes x0 (y0 + 146) 19 dimc ["Slow breathing (below 0.15 Hz, 9 /min)", "is counted as LF. The number LF / HF", "alone does not tell what happened."]
  , notes x0 (y0 + 216) 19 dimc ["A sine of +-A ms has power A^2/2:", "+-" ++ fmtN amp 0 ++ " ms gives " ++ fmtN (amp * amp / 2) 0 ++ " ms^2. Joining the", "beats by straight lines cuts fast", "changes a little, so we get less."] ]
  where
    fr = wFResp w
    amp = wResp w * 1000
    s = wSp w
    lf = bandPower s lfBand
    hf = bandPower s hfBand
    inLf = fr < 0.15
    top0 = U.foldl' (\m (f, p) -> if f >= 0.03 && f <= 0.5 then max m p else m) 1 (U.zip (spF s) (spP s))
    top = 10 ** (i2d (ceilI (logBase 10 top0 * 4)) / 4)
    g1 = G 70 130 1150 170 0 60 650 1050
    g2 = G 70 380 760 300 0 0.5 0 top
    band c a b = Color (colA 28 c) (rectTL (gX g2 a) (gy g2 + 1) (gX g2 b - gX g2 a) (gh g2 - 2))
    xr = gX g2 fr
    x0 = 870
    y0 = 396

event :: Env -> Event -> World -> IO World
event env ev w = case keyDown ev of
  Just KL -> pure $! rebuild w { wFResp = max 0.08 (toFixedD (wFResp w - 0.01) 2) }
  Just KR -> pure $! rebuild w { wFResp = min 0.45 (toFixedD (wFResp w + 0.01) 2) }
  Just KU -> pure $! rebuild w { wResp = min 0.08 (toFixedD (wResp w + 0.01) 2) }
  Just KD -> pure $! rebuild w { wResp = max 0 (toFixedD (wResp w - 0.01) 2) }
  Just (KC 'l') -> pure $! rebuild w { wLfOn = not (wLfOn w) }
  Just (KC 'n') -> pure $! rebuild w { wSeed = wSeed w + 1 }
  Just (KC '0') -> pure $! rebuild w { wFResp = 0.25, wResp = 0.04, wLfOn = True, wSeed = 6 }
  Just (KC 's') -> saveSvg "hrv_spectrum" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. ← → で呼吸の速さを変えよう。山はどこへ動く？ 0.15 Hz より下にすると、LF と HF の数字はどうなる？
-- 2. L で 0.1 Hz のゆらぎを消そう。LF のパワーはどれだけ減る？
-- 3. 呼吸のゆらぎを ±40 ms にすると、HF のパワーは 40²/2 = 800 ms² より少し小さい。呼吸を速くすると、もっと小さくなる。なぜ？
-- 4. ★ nFft を 256（64 秒ぶん）にすると、山の幅はどうなる？ 周波数のきざみは何 Hz？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("スペクトルのいちばん高い山 = 設定した呼吸の速さ（0.1・0.17・0.25・0.33・0.4 Hz、きざみ 1 つ = " ++ fmtN df 4 ++ " Hz 以内。最大のずれ " ++ fmtN worst 4 ++ "）", worst <= df + 1e-12)
  , ("FFT のパーセバルの等式：Σ|x|² = (1/N)·Σ|X|²（256 点の乱数、相対誤差 < 1e-10）", abs (e1 - e2 / 256) < 1e-10 * e1 && e1 > 100)
  , ("FFT：64 点にちょうど 5 回入る振幅 3 の波 → 5 番目だけが 3·64/2 = 96、ほかは 0", near (outAt mags 5) 96 1e-9 && near (outAt mags 59) 96 1e-9 && U.maximum (U.ifilter (\i _ -> i /= 5 && i /= 59) mags) < 1e-9)
  , ("スペクトルを全部足すと、もとの列の分散とほぼ同じ（ハン窓をかけても 15% 以内：" ++ fmtN tot 0 ++ " と " ++ fmtN va 0 ++ " ms²）", abs (tot - va) < 0.15 * va && va > 100)
  , ("呼吸 0.25 Hz・±40 ms：HF のパワーは A²/2 = 800 ms² の 55〜100%（直線でつなぐぶん小さい：" ++ fmtN hf 0 ++ " ms²）で、LF の 10 倍以上", hf > 0.55 * 800 && hf < 800 && hf > 10 * bandPower s lfBand)
  , ("呼吸を 0.1 Hz にすると、同じゆらぎが LF に入る（LF が HF の 10 倍以上）", bandPower s1 lfBand > 10 * bandPower s1 hfBand)
  , ("RR 間隔が全部 800 ms なら、直した列も全部 800 ms で、スペクトルは 0", U.length xl == 64 && U.all (\v -> near v 800 1e-9) xl && U.maximum (spP (hrvSpectrum xl fsR)) < 1e-12)
  , ("同じ種なら同じ列（ハッシュが一致）、ちがう種ならちがう", hashOf 6 == hashOf 6 && hashOf 6 /= hashOf 7) ]
  where
    df = fsR / i2d nFft
    rec f sd = resampleRR (makeRr f 0.04 0 sd) fsR nFft
    worst = maxL [ abs (peakFreq (hrvSpectrum (rec f 6) fsR) 0.02 1.0 - f) | f <- [0.1, 0.17, 0.25, 0.33, 0.4] ]
    noise = withSeed 61 (fmap U.fromList (mapM (const randn) [1 .. 256 :: Int]))
    power a b = U.sum (U.zipWith (\p q -> p * p + q * q) a b)
    e1 = power noise (U.replicate 256 0)
    e2 = uncurry power (fftRadix2 noise (U.replicate 256 0))
    mags = uncurry (U.zipWith (\p q -> sqrt (p * p + q * q))) (fftRadix2 (U.generate 64 (\i -> 3 * cos (2 * pi * 5 * i2d i / 64))) (U.replicate 64 0))
    x = rec 0.25 6
    s = hrvSpectrum x fsR
    hf = bandPower s hfBand
    va = let m = meanV x in U.sum (U.map (\v -> (v - m) * (v - m) / i2d (U.length x)) x)
    tot = bandPower s (0, 99)
    s1 = hrvSpectrum (rec 0.1 6) fsR
    xl = resampleRR (replicate 40 0.8) fsR 64
    hashOf sd = valHash (U.toList (rec 0.25 sd))

-- ==================================================
-- ここから下は「心臓と循環の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする。乱数は p5.js 版と同じ mulberry32 を同じ順に引く
-- ==================================================
-- ---- 色と小さな道具（心電図モニタの画面：濃い紺の地、赤 = 心臓・拍、水色 = 測った値、緑 = 波形）
type RGB = (Float, Float, Float)

bgc, ink, redc, cyanc, grnc, ambc, vioc, okc, badc, dimc, panelc, linec, faintc :: RGB
bgc = (9, 14, 26)                             -- 背景（濃い紺）
ink = (232, 236, 242)                         -- 文字（オフホワイト）
redc = (255, 98, 98)
cyanc = (120, 220, 240)
grnc = (112, 232, 152)
ambc = (255, 198, 92)
vioc = (186, 160, 255)
okc = grnc
badc = redc
dimc = (132, 148, 170)
panelc = (15, 23, 40)
linec = (44, 60, 88)
faintc = (26, 38, 60)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

type Sig = U.Vector Double                    -- 信号（数の列）

clampv :: Double -> Double -> Double -> Double   -- はさむ（NaN なら a に戻す）
clampv v a b = if isNaN v then a else if v < a then a else if v > b then b else v

meanV :: Sig -> Double                        -- 信号の平均（空なら 0）
meanV v = if U.null v then 0 else U.foldl' (+) 0 v / i2d (U.length v)

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

f2 :: Double -> Float                         -- 描くときの Float（NaN は 0）
f2 v = if isFin v then realToFrac v else 0

i2f :: Int -> Float
i2f = fromIntegral

i2d :: Int -> Double
i2d = fromIntegral

jsRound :: Double -> Int                      -- 四捨五入（.5 は大きいほうへ。JavaScript の Math.round）
jsRound v = floorI (v + 0.5)

floorI, ceilI :: Double -> Int
floorI v = if isFin v then floor (clampv v (-1e15) 1e15) else 0
ceilI v = negate (floorI (negate v))

headOr, lastOr :: a -> [a] -> a               -- 先頭・最後（空なら d）
headOr d xs = case xs of { (x : _) -> x; [] -> d }
lastOr d xs = if null xs then d else last xs

outAt :: Sig -> Int -> Double                 -- 信号の i 番目（なければ 0）
outAt v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

maxL, minL :: [Double] -> Double              -- 最大・最小（空なら −∞・+∞）
maxL = foldl' max (-1 / 0)
minL = foldl' min (1 / 0)

-- 小数点以下 d 桁に丸めた数（JavaScript の +v.toFixed(d)）。キーで足し引きする値がずれていかないように
toFixedD :: Double -> Int -> Double
toFixedD v d = fromRational (fromIntegral n / 10 ^ d) * (if v < 0 then -1 else 1)
  where n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer

-- 数を書く（小数点以下 d 桁。"-0.00" は "0.00" に。マイナスは − で書き、画面では ASCII の - になる）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "−" else "") ++ fixedDigits n d
  where n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer

fixedDigits :: Integer -> Int -> String
fixedDigits n d =
  let ds = show n
      padded = replicate (d + 1 - length ds) '0' ++ ds
      (ip, fp) = splitAt (length padded - d) padded
  in if d > 0 then ip ++ "." ++ fp else ip

-- 数をいちばん短い 10 進数で書く（0.8、40 など）
jsNum :: Double -> String
jsNum v
  | not (isFin v) = "?"
  | v == 0 = "0"
  | v < 0 = '-' : jsNum (negate v)
  | otherwise =
      let (ds0, e) = floatToDigits 10 v
          ds = concatMap show ds0
          k = length ds
      in if e >= k then ds ++ replicate (e - k) '0'
         else if e > 0 then take e ds ++ "." ++ drop e ds
         else "0." ++ replicate (negate e) '0' ++ ds

precN :: Int -> Double -> String              -- 有効数字 k 桁に丸めて書く（目盛りの数）
precN k v
  | not (isFin v) || v == 0 = "0"
  | otherwise = let e = floor (logBase 10 (abs v)) + 1 :: Int
                    q = 10 ^^ (k - e) :: Rational
                in jsNum (fromRational (fromIntegral (floor (toRational v * q + 1 / 2) :: Integer) / q))

msOf :: Float -> Double                       -- 1 フレームで進める時間 [ms]（50 ms まで）
msOf dt = min 50 (realToFrac dt * 1000)

-- ---- 種つきの乱数（mulberry32。同じ種なら毎回同じ列 → 同じ信号をくり返せる）
newtype Rng = Rng Word32 deriving (Eq, Show)

rngOf :: Int -> Rng                           -- 種から始める（0 なら 1）
rngOf s = let w = fromIntegral s :: Word32 in Rng (if w == 0 then 1 else w)

-- 乱数を順に引く計算。状態 = いまの乱数の列
newtype R a = R { runR :: Rng -> (a, Rng) }
instance Functor R where
  fmap f (R g) = R (\s -> case g s of (a, !s') -> (f a, s'))
instance Applicative R where
  pure a = R (\s -> (a, s))
  R f <*> R g = R (\s -> case f s of (h, !s1) -> case g s1 of (a, !s2) -> (h a, s2))
instance Monad R where
  R g >>= k = R (\s -> case g s of (a, !s1) -> runR (k a) s1)

withSeed :: Int -> R a -> a                   -- 種 s から始めて、結果だけをとる
withSeed s m = fst (runR m (rngOf s))

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\(Rng s) ->
  let a = s + 0x6d2b79f5
      t1 = (a `xor` (a `shiftR` 15)) * (a .|. 1)
      t2 = t1 `xor` (t1 + (t1 `xor` (t1 `shiftR` 7)) * (t1 .|. 61))
      !r = fromIntegral (t2 `xor` (t2 `shiftR` 14)) / 4294967296
  in (r, Rng a))

randn :: R Double                             -- 標準正規分布（ボックス–ミュラー法）
randn = do
  u0 <- rnd
  v <- rnd
  pure $! sqrt (-2 * log (1 - u0)) * cos (2 * pi * v)

-- 乱数を使う左たたみ込み（状態を 1 つずつ進めていく計算）
foldlR :: (b -> a -> R b) -> b -> [a] -> R b
foldlR f = go
  where go !acc [] = pure acc
        go !acc (x : xs) = f acc x >>= \a -> go a xs

-- ---- RR 間隔（拍と拍の間の時間）を作る模型：平均 + 呼吸のゆらぎ + 遅いゆらぎ + ゆっくりした変化 + 種つきの雑音
data RRp = RRp { rrMean, rrResp, rrFResp, rrLf, rrDrift, rrSd :: !Double }   -- 平均 [s]、呼吸のゆらぎ [s]、呼吸 [Hz]、約 0.1 Hz のゆらぎ [s]、ゆっくりした変化 [s]、雑音 [s]

makeRR :: Int -> RRp -> Int -> [Double]
makeRR n p seed = withSeed seed $ do
  u <- rnd
  let ph = 2 * pi * u
      step (acc, t) _ = do
        z <- randn
        let v0 = rrMean p + rrResp p * sin (2 * pi * rrFResp p * t) + rrLf p * sin (2 * pi * 0.1 * t + ph)
                 + rrDrift p * sin (2 * pi * t / 300) + rrSd p * z
            !v = clampv v0 0.3 2.5
            !t' = t + v
        pure (v : acc, t')
  (out, _) <- foldlR step ([], 0) [1 .. n]
  pure (reverse out)

-- ---- 信号処理の道具：2 次の IIR フィルタ（RBJ の式）、移動平均、FFT（基数 2）
fftRadix2 :: Sig -> Sig -> (Sig, Sig)         -- 長さは 2 のべき
fftRadix2 re0 im0 = (U.map fst out, U.map snd out)
  where
    n = U.length re0
    rev i = go i (n `div` 2) 0 1 where go k b r s = if b < 1 then r else go (k `div` 2) (b `div` 2) (if odd k then r + b else r) (s * 2 :: Int)
    start = U.generate n (\i -> let j = rev i in (outAt re0 j, outAt im0 j))
    out = U.create (do { v <- U.thaw start; stages v 2; pure v })
    stages :: M.MVector s (Double, Double) -> Int -> ST s ()
    stages v len = when (len <= n) $ do
      let ang = -2 * pi / i2d len
          half = len `div` 2
      forM_ [0 .. half - 1] $ \k -> do
        let !wr = cos (ang * i2d k)
            !wi = sin (ang * i2d k)
            go a | a >= n = pure ()
                 | otherwise = do
                     (ar, ai) <- M.read v a
                     (br, bi) <- M.read v (a + half)
                     let !xr = br * wr - bi * wi
                         !xi = br * wi + bi * wr
                     M.write v (a + half) (ar - xr, ai - xi)
                     M.write v a (ar + xr, ai + xi)
                     go (a + len)
        go k
      stages v (len * 2)

-- ---- グラフの道具：G { 左上 x y, 幅 w, 高さ h, x の範囲 x0〜x1, y の範囲 y0〜y1 }
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX, gY :: G -> Double -> Float                -- 値 → 画面の位置（枠の中にはさむ）
gX g v = gx g + f2 (clampv ((v - gx0 g) / (gx1 g - gx0 g)) 0 1) * gw g
gY g v = gy g + gh g - f2 (clampv ((v - gy0 g) / (gy1 g - gy0 g)) 0 1) * gh g

-- 枠、目盛り（xt, yt の値）、軸の名前（単位つき）
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures
  [ Color (col panelc) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Color (col faintc) (Pictures ([ Line [(gX g v, gy g + 1), (gX g v, gy g + gh g - 1)] | v <- xt ] ++ [ Line [(gx g + 1, gY g v), (gx g + gw g - 1, gY g v)] | v <- yt ]))
  , Color (col linec) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , Pictures [ sayC (precN 4 v) (gX g v) (gy g + gh g + 17) 14 (col dimc) | v <- xt ]
  , Pictures [ sayR (precN 4 v) (gx g - 5) (gY g v + 5) 14 (col dimc) | v <- yt ]
  , sayR xl (gx g + gw g) (gy g + gh g + 34) 14 (col dimc)
  , say yl (gx g) (gy g - 7) 14 (col dimc) ]

-- 折れ線（太さ w）。点が多いときは、細い線を少しずらして重ねて太く見せる（速い）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _)
    | w <= 1 -> Line pts
    | null (drop 60 pts) -> thickPath w pts
    | otherwise -> let d = min 1 (w * 0.32) in Pictures [ Translate dx dy (Line pts) | (dx, dy) <- [(-d, 0), (d, 0), (0, -d), (0, d)] ]
  _ -> Blank

-- 信号 arr の i 番目を x = xOf i に描く。枠の外の x は描かない
drawCurve :: G -> Sig -> RGB -> Float -> (Int -> Double) -> Picture
drawCurve g arr c sw xOf = Color (col c) (polyline sw
  [ (gX g x, gY g v) | i <- [0 .. U.length arr - 1], let { v = U.unsafeIndex arr i; x = xOf i }, isFin v, x >= gx0 g, x <= gx1 g ])

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

data K = KL | KR | KU | KD | KC Char | KOther deriving Eq  -- ← → ↑ ↓、文字（小文字にそろえる。スペースは KC ' '）、その他のキー

keyDown :: Event -> Maybe K                   -- キーが押されたイベントなら、そのキー
keyDown ev = case ev of
  EventKey (Char c) Down _ _ -> Just (KC (toLower c))
  EventKey (SpecialKey k) Down _ _ -> Just (case k of
    KeyLeft -> KL
    KeyRight -> KR
    KeyUp -> KU
    KeyDown -> KD
    KeySpace -> KC ' '
    _ -> KOther)
  _ -> Nothing

asciiText :: String -> String                 -- 画面の文字は ASCII だけ
asciiText = concatMap f
  where f c = case c of { '−' -> "-"; '∞' -> "inf"; _ -> [c] }

-- 左下が (x, y) の文字（y は文字の下の線 = BASELINE）と、中央揃え・右揃え
say, sayC, sayR :: String -> Float -> Float -> Float -> Color -> Picture
say s x y size c = if null s then Blank else Translate x y (Scale 1 (-1) (label 0 0 size c (asciiText s)))
sayC s x y size c = say s (x - textW s size / 2) y size c
sayR s x y size c = say s (x - textW s size) y size c

textW :: String -> Float -> Float             -- 文字の幅（だいたい）
textW s size = i2f (length (asciiText s)) * size * 0.72

-- 左揃え・中央揃え・右揃えの文字（色、大きさ。14 より小さくしない）
note, noteC, noteR :: String -> Float -> Float -> RGB -> Float -> Picture
note s x y c sz = say s x y (max 14 sz) (col c)
noteC s x y c sz = sayC s x y (max 14 sz) (col c)
noteR s x y c sz = sayR s x y (max 14 sz) (col c)

notes :: Float -> Float -> Float -> RGB -> [String] -> Picture        -- 何行かの文字（行の間隔 lead）
notes x y lead c ls = Pictures [ note s x (y + lead * i2f i) c 14 | (i, s) <- zip [0 ..] ls ]

wrapText :: Float -> Float -> String -> [String]                     -- 幅 w に収まるように単語の切れ目で折り返す
wrapText w size s = go [] (words' s)
  where
    words' str = case break (== ' ') str of
      (a, []) -> [a]
      (a, rest) -> let (sp, r) = span (== ' ') rest in (a ++ sp) : words' r
    go cur [] = [cur | not (null cur)]
    go cur (t : ts) = if null cur || textW (cur ++ t) size <= w then go (cur ++ t) ts else cur : go t ts

discAt :: RGB -> Float -> Float -> Float -> Picture       -- 中心 (x, y)、直径 d の円
discAt c x y d = Color (col c) (Translate x y (disc (max 0 d / 2)))

rectTL :: Float -> Float -> Float -> Float -> Picture     -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture       -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = let p = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)] in if wt <= 1 then Line p else thickPath wt p

seg :: RGB -> Float -> (Float, Float) -> (Float, Float) -> Picture    -- 太さ wt の線分（1 以下は細い線）
seg c wt a b = Color (col c) (if wt <= 1 then Line [a, b] else thickLine wt a b)

-- 画面のまとめ：背景、左上の見出しと操作の説明、中身、左下の 1 行、右下の自己テスト
screen :: Env -> [(String, Bool)] -> String -> String -> [Picture] -> Picture
screen env tests title keys body = view env
  ( [ Color (col bgc) (rectTL 0 0 (envW env) (envH env))
    , say title 30 38 22 (col ink)
    , Pictures [ note ln 30 (62 + 19 * i2f i) dimc 14 | (i, ln) <- zip [0 ..] (wrapText (envW env - 60) 14 keys) ] ]
  ++ body
  ++ [ note "Simplified model for learning, not medical: not for diagnosis or health decisions" 30 (envH env - 14) dimc 14
     , drawSelfTest env tests ] )

-- ---- 自己テストの道具
near :: Double -> Double -> Double -> Bool
near a b tol = isFin a && abs (a - b) <= tol

-- 数の列を 1e-6 に丸めて作る整数のハッシュ（同じ種 → 同じ値、を確かめる）
valHash :: [Double] -> Word32
valHash = foldl' one 0x811c9dc5
  where one h v = let q = fromIntegral (jsRound (v * 1e6)) :: Word32
                  in foldl' (\a k -> (a `xor` ((q `shiftR` (8 * k)) .&. 255)) * 16777619) h [0 .. 3]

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

drawSelfTest :: Env -> [(String, Bool)] -> Picture        -- 右下に小さく
drawSelfTest env rs = sayR (selfTestLine rs) (envW env - 30) (envH env - 14) 14 (col (if all snd rs then okc else badc))
