-- ============================================
-- 10 音の波に合わせて発火する ─ 低い音では、聴神経は波の決まった位相（山のあたり）で発火する（位相固定）。
-- 毎回の波で発火しなくても、発火の間隔は「音の周期の整数倍」になるので、時刻のならびに音の高さが残る。
-- 発火の時刻には小さなばらつき σ があるので、周期がばらつきと同じくらい短くなる（高い音）と、そろわなくなる。
-- そろい方の指標（ベクトル強度）= 位相の矢印の平均の長さ：1 = 完全にそろう、0 = ばらばら。モデルの式は exp(−(2πfσ)²/2)
-- ← → 音の高さ　↑↓ 時刻のばらつき σ　0 ばらつきなし　N 引き直す　S 画面を保存（SVG）
-- ============================================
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

maxRate, refr :: Double
maxRate = 200                                 -- ★ 1 本の神経の発火の速さの上限 [回/秒]
refr = 0.001                                  -- 不応期 [秒]（1 回発火したら 1 ms は休む）

nFib :: Int                                   -- 並べて見せる神経の本数
nFib = 8

-- 1 本の神経：波の山ごとに確率 p で発火。時刻 = 山の時刻 + ばらつき。不応期のあいだは発火しない
-- 乱数を引く数は波 1 つにつきいつも 3 個（どの設定でも列がずれない）
fiberSpikes :: Double -> Double -> Double -> R [Double]
fiberSpikes f sig dur = R (\s -> (forceList (go s 0 (-1)), s + 3 * fromIntegral n * rngStep))
  where
    p = min 0.7 (maxRate / f)
    n = floorI (dur * f)
    go !s !k !prev
      | k >= n = []
      | uniAt s 0 >= p || t < 0 || t - prev < refr = go s' (k + 1) prev
      | otherwise = t : go s' (k + 1) t
      where t = (i2d k + 0.25) / f + sig * gaussAt (s + rngStep) 0
            s' = s + 3 * rngStep

vecStrength :: [Double] -> Double -> (Double, Double)   -- (そろい方, 平均の位相)
vecStrength ts f = if null ts then (0, 0) else (hypot c s / i2d (length ts), atan2 s c)
  where S2 c s = foldl' (\(S2 a b) t -> let q = 2 * pi * f * t in S2 (a + cos q) (b + sin q)) (S2 0 0) ts

lockTheory :: Double -> Double -> Double
lockTheory f sig = let q = 2 * pi * f * sig in exp ((-q * q) / 2)

phaseHist :: [Double] -> Double -> Int -> U.Vector Int
phaseHist ts f nb = U.accum (+) (U.replicate nb 0) [ (min (nb - 1) (floorI (mod' (t * f) 1 * i2d nb)), 1) | t <- ts ]

-- wFib = 8 本の神経の時刻、wVs = そろい方と位相、wHist = 位相のヒストグラム、wIsi = 発火の間隔、wCurve = (音の高さ, 数えたそろい方)
data World = World { wTone :: !Int, wJit :: !Double, wSeed :: !Int, wFib :: [[Double]], wVs :: (Double, Double), wHist :: U.Vector Int, wN :: Int, wIsi :: [Double], wCurve :: [(Double, Double)] }

rebuild :: Int -> Double -> Int -> World
rebuild tone jit seed = World tone jit seed fib (vecStrength allS f0) (phaseHist allS f0 24) (length allS) (concat [ zipWith (-) (drop 1 ts) ts | ts <- fib ]) curve
  where
    f0 = i2d tone
    sg = jit / 1000
    allS = concat fib
    (fib, curve) = withSeed (1000 + seed) $ do
      fs <- timesR nFib (fiberSpikes f0 sg 2)
      cs <- mapM (\f -> timesR 6 (fiberSpikes f sg 1) >>= \a -> pure (f, fst (vecStrength (concat a) f))) [100, 200, 500, 1000, 1500, 2000, 3000, 4000, 5000]
      pure (fs, cs)

main :: IO ()
main = runSketch (sketch "101-10 Phase locking" (rebuild 500 0.08 1))
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure (rebuild 500 0.08 1)
  , skDraw  = draw
  , skEvent = event }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Firing in step with the sound wave (phase locking)"
      "Left / Right: pitch of the tone | Up / Down: jitter sigma of the spike times | 0: no jitter | N: new random numbers | S: save"
  -- 上：波と 8 本の神経のスパイク（ゆっくり流れる）
  , Color (col lineC) (Pictures [ lineW 1 (p, 118) (p, 348) | k <- [ceilI (t0 * f - 0.25) .. ceilI ((t0 + span') * f - 0.25) - 1], let p = tx ((i2d k + 0.25) / f) ])
  , Color (col goldC) (polyline 2 [ (x0 + wd * i2f i / 600, d2f (148 - 28 * sin (2 * pi * f * (t0 + span' * i2d i / 600)))) | i <- [0 .. 600 :: Int] ])
  , note "sound" 30 152 goldC
  , Pictures [ Pictures [note ("n " ++ show (i + 1)) 40 (206 + 19 * i2f i) dimC, drawRaster ts x0 (194 + 19 * i2f i) wd 14 t0 (t0 + span') coralC] | (i, ts) <- zip [0 :: Int ..] (wFib w) ]
  , note ("window " ++ fmtN (span' * 1000) 1 ++ " ms (slow motion). Lines = wave crests. One nerve skips waves; together, every wave gets a spike") x0 368 dimC
  -- 左下：位相のヒストグラム（円）
  , Color (col lineC) (Pictures [ringAt cx cy (2 * rr) 1, ringAt cx cy rr 1])
  , Color (colA 150 coralC) (Pictures [ Polygon ((cx, cy) : [ (cx + r * cos q, cy - r * sin q) | j <- [0 .. 4], let q = 2 * pi * (i2f i + j / 4) / 24 ])
                                      | (i, h) <- zip [0 ..] (U.toList (wHist w)), h > 0, let r = rr * sqrt (i2f h / i2f mx) ])
  , Color (col goldC) (arrowLine 4 (cx, cy) (cx + d2f (vs * cos ph) * rr, cy - d2f (vs * sin ph) * rr) 12)
  , note "spike phase (top = wave crest)" 60 415 inkC
  , noteS 16 ("vector strength " ++ fmtN vs 2) 90 690 goldC
  , note ("from " ++ show (wN w) ++ " spikes") 90 712 dimC
  -- 中下：発火の間隔
  , plotAxes gi "interval [ms]" "interval histogram (in one nerve)" [0, gx1 gi / 2, gx1 gi] []
  , Pictures [ Color (colA 110 goldC) (lineW 1 (gX gi v, gy gi) (gX gi v, gy gi + gh gi)) | k <- [1 .. 8 :: Int], let v = 1000 * i2d k / f, v < gx1 gi ]
  , Color (col coralC) (Pictures [ rectTL (gx gi + i2f i / 60 * gw gi) (gy gi + gh gi - q) (gw gi / 60) q | (i, h) <- zip [0 :: Int ..] (U.toList hi), h > 0, let q = gh gi * i2f h / i2f mi ])
  , note "gold lines = multiples of the period" (gx gi) (gy gi + gh gi + 58) dimC
  -- 右下：音の高さとそろい方
  , plotAxes g "tone [Hz] (log scale)" "vector strength" [] [0, 0.5, 1]
  , Pictures [ sayC (show q) (gX g (log10 (i2d q))) (gy g + gh g + 19) 14 (col dimC) | q <- [100, 300, 1000, 3000 :: Int] ]
  , plotFn g tealC 2.5 (upTo 2 0.01 (gx1 g + 1e-9)) (\q -> lockTheory (10 ** q) (wJit w / 1000))
  , Pictures [ dotAt g coralC 9 (log10 q) v | (q, v) <- wCurve w ]
  , vLine g goldC 1.5 (log10 f)
  , note ("tone " ++ show (wTone w) ++ " Hz (period " ++ fmtN (1000 / f) 2 ++ " ms)") (gx g) (gy g + gh g + 60) inkC
  , note ("jitter sigma = " ++ fmtN (wJit w) 2 ++ " ms") (gx g) (gy g + gh g + 80) inkC
  , note "dots: counted, line: exp(-(2 pi f sigma)^2/2)" (gx g) (gy g + gh g + 102) dimC
  , drawSelfTest env selfTest ]
  where
    f = i2d (wTone w)
    (vs, ph) = wVs w
    x0 = 90
    wd = envW env - 150
    span' = clampv (f * 0.02) 6 24 / f
    t0 = mod' (realToFrac (envTime env) * span' * 0.12) (2 - span')
    tx t = x0 + d2f ((t - t0) / span') * wd
    (cx, cy, rr) = (200, 545, 112)
    mx = max 1 (U.foldl' max 0 (wHist w))
    gi = G 400 430 (max 200 (envW env * 0.27)) 200 0 (min 20 (8000 / f)) 0 1.05
    hi = U.accum (+) (U.replicate 60 0) [ (b, 1 :: Int) | v <- wIsi w, let b = floorI (v * 1000 / gx1 gi * 60), b < 60 ]
    mi = max 1 (U.foldl' max 0 hi)
    g = let x = gx gi + gw gi + 80 in G x 430 (max 200 (envW env - x - 50)) 200 2 (log10 5000) 0 1.05

tones10 :: [Int]
tones10 = [100, 150, 200, 300, 500, 700, 1000, 1500, 2000, 3000, 4000, 5000]

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just KL -> pure (go (lastOr 100 (takeWhile (< wTone w) tones10)) (wJit w) (wSeed w))
  Just KR -> pure (go (headOr 5000 (dropWhile (<= wTone w) tones10)) (wJit w) (wSeed w))
  Just KU -> pure (go (wTone w) (min 0.4 (i2d (jsRound (wJit w * 100 + 2)) / 100)) (wSeed w))
  Just KD -> pure (go (wTone w) (max 0 (i2d (jsRound (wJit w * 100 - 2)) / 100)) (wSeed w))
  Just (KC '0') -> pure (go (wTone w) (if wJit w == 0 then 0.08 else 0) (wSeed w))
  Just (KC 'n') -> pure (go (wTone w) (wJit w) (wSeed w + 1))
  Just (KC 's') -> saveSvg "phase_locking" env (draw env w) >> pure w
  _ -> pure w
  where go = rebuild

-- ---------- やってみよう ----------
-- 1. → で音を高くしていこう。円の図の矢印が短くなりはじめるのは何 Hz？
-- 2. 500 Hz で、発火の間隔のヒストグラムの山はどこに並ぶ？ 1 本の神経が全部の波で発火しなくても、周期がわかるのはなぜ？
-- 3. 高い音では「いつ発火したか」が使えない。では脳は何を使って高さを知る？（09 の場所の地図）
-- 4. ★ maxRate を 50 にすると、そろい方の値は変わる？ 変わらない？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest = withSeed 10 $ do
  p0 <- many 500 0 1000
  vals <- mapM (\f -> fmap (\ts -> (f, fst (vecStrength ts f))) (many f 8e-5 4000)) [500, 1000, 2000]
  v5 <- fmap (\ts -> fst (vecStrength ts 5000)) (many 5000 8e-5 3000)
  one <- fiberSpikes 500 0 10
  q <- fiberSpikes 3000 8e-5 5
  un <- timesR 4000 rnd
  let gaps ts = zipWith (-) (drop 1 ts) ts
      whole v = let k = v * 500 in abs (k - i2d (jsRound k)) <= 1e-6
      perSec = i2d (length q) / 5
  pure
    [ ("ばらつき 0 なら完全にそろう（ベクトル強度 = 1、位相は波の山 = 90°）", length p0 >= 1000 && near9 (fst (vecStrength p0 500)) 1 && near (snd (vecStrength p0 500)) (pi / 2) 1e-6)
    , ("数えた値が式 exp(−(2πfσ)²/2) と ±0.04 で一致（500・1000・2000 Hz：" ++ foldr1 (\a b -> a ++ "、" ++ b) [ fmtN v 2 | (_, v) <- vals ] ++ "）", and [ near v (lockTheory f 8e-5) 0.04 | (f, v) <- vals ])
    , ("モデルのいちばん高い音（5000 Hz）では、ほとんどそろわない（" ++ fmtN v5 2 ++ " < 0.2）", v5 < 0.2)
    , ("ばらつき 0 のとき、発火の間隔はどれも周期の整数倍（" ++ show (length one) ++ " 個）", length one > 500 && all whole (gaps one))
    , ("不応期 1 ms を守り、速さは上限 " ++ showNum maxRate ++ " 回/秒をこえない（3000 Hz で " ++ fmtN perSec 0 ++ " 回/秒）", all (>= refr - 1e-12) (gaps q) && length q > 400 && perSec < maxRate * 1.1)
    , ("音と関係のない発火では、そろい方はほぼ 0（1/√N くらい）", fst (vecStrength un 500) < 0.06)
    , ("位相のヒストグラムの合計 = スパイクの数", U.sum (phaseHist p0 500 24) == length p0) ]
  where
    many f sg n = go []
      where go a = if length a >= n then pure a else fiberSpikes f sg 2 >>= \b -> go (a ++ b)

-- ==================================================
-- ここから下は「感覚の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（標本と光：深い青緑の暗がり、サンゴ色の信号、淡い金色の刺激）
type RGB = (Float, Float, Float)

bgC :: RGB
bgC = (8, 26, 31)                             -- 背景（深い青緑の暗がり）

inkC :: RGB
inkC = (240, 234, 220)                        -- 文字（オフホワイト）

coralC :: RGB
coralC = (255, 127, 107)

goldC :: RGB
goldC = (240, 206, 130)

tealC :: RGB
tealC = (96, 200, 194)

okC :: RGB
okC = (122, 214, 150)

badC :: RGB
badC = (255, 92, 92)

dimC :: RGB
dimC = (146, 174, 176)

panelC :: RGB
panelC = (14, 40, 47)

lineC :: RGB
lineC = (48, 86, 92)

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

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

lastOr :: a -> [a] -> a
lastOr d xs = if null xs then d else last xs

-- リストの要素を全部、今すぐ計算する
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs

-- 数を書く（小数 d 桁。"-0.00" は "0.00" に。JavaScript の toFixed と同じ）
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

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\s -> (uniAt s 0, s + rngStep))

timesR :: Int -> R a -> R [a]                 -- n 回くり返して結果を順に集める
timesR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else m >>= \x -> x `seq` go (k - 1) (x : acc)

-- ---- 発火の速さ [回/秒] → スパイクの時刻。速さを足しこんで、1 たまるごとに 1 回発火する
-- スパイクの時刻をたて線で並べる（枠の左上 (x, y)、大きさ w × h、横は時刻 t0〜t1）
drawRaster :: [Double] -> Float -> Float -> Float -> Float -> Double -> Double -> RGB -> Picture
drawRaster ts x y w h t0 t1 c = Color (col c) (Pictures [ rectTL (x + d2f ((t - t0) / (t1 - t0)) * w - 0.8) y 1.6 h | t <- ts, t >= t0 && t <= t1 ])

-- ---- 微分方程式を解く：4 次のルンゲ–クッタ法（RK4、刻み dt は固定）
-- 入力（刺激）u は 1 刻みのあいだ一定とみなし、刻みのまん中の時刻の値を使う。f 状態 入力 = 時間微分
data S2 = S2 { sA, sB :: !Double }            -- 状態（2 つの数）

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

unitPos :: Double -> Double -> Double -> Float
unitPos v a b = d2f (clampv ((v - a) / (b - a)) (-0.02) 1.02)

gX, gY :: G -> Double -> Float
gX g v = gx g + unitPos v (gx0 g) (gx1 g) * gw g
gY g v = gy g + gh g - unitPos v (gy0 g) (gy1 g) * gh g

-- 枠・数字・軸の名前（単位つき）
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures
  [ Color (col panelC) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Color (col lineC) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , Pictures [ sayC (tick v) (gX g v) (gy g + gh g + 19) 14 (col dimC) | v <- xt ]
  , Pictures [ sayR (tick v) (gx g - 6) (gY g v + 5) 14 (col dimC) | v <- yt ]
  , sayR xl (gx g + gw g) (gy g + gh g + 37) 14 (col inkC)
  , say yl (gx g) (gy g - 8) 14 (col inkC) ]
  where tick = showNum . roundPrec 4

-- 値 v の位置に、枠いっぱいのたて線・横線
vLine, hLine :: G -> RGB -> Float -> Double -> Picture
vLine g c sw v = Color (col c) (lineW sw (gX g v, gy g) (gX g v, gy g + gh g))
hLine g c sw v = Color (col c) (lineW sw (gx g, gY g v) (gx g + gw g, gY g v))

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

-- 横の値のリスト xs と、f で計算したたての値を折れ線に
plotFn :: G -> RGB -> Float -> [Double] -> (Double -> Double) -> Picture
plotFn g c sw xs f = curveXY g c sw [ (x, f x) | x <- xs ]

-- a から step ずつ足して、b をこえない所まで（足し算をくり返す。p5.js 版の for と同じ値）
upTo :: Double -> Double -> Double -> [Double]
upTo a step b = takeWhile (<= b) (iterate (+ step) a)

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

arrowLine :: Float -> (Float, Float) -> (Float, Float) -> Float -> Picture   -- 矢印（線の太さ wt、先の大きさ hs）
arrowLine wt (x1, y1) (x2, y2) hs
  | l > 0.5 = Pictures [ lineW wt (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
                       , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ]
  | otherwise = Blank
  where
    l = dist2 (x1, y1) (x2, y2)
    ux = (x2 - x1) / l
    uy = (y2 - y1) / l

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

near9 :: Double -> Double -> Bool             -- a と b の差が 1e-9 以内
near9 a b = near a b 1e-9
