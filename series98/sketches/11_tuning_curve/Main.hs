-- ============================================
-- 11 チューニング曲線 ─ 刺激の「向き」によって、細胞の発火の速さが変わる。ここでは動きの方向（0〜360°、1 周で元にもどる）。
-- 余弦型：r(θ) = max(0, b + a·cos(θ − θ₀))　　山型：r(θ) = b + a·exp(κ·(cos(θ − θ₀) − 1))（κ が大きいほど細い山）
-- 同じ刺激を見せても、スパイクの数は毎回ちがう（ここではポアソン過程：平均 r·T、分散も r·T）。
-- 20 回くり返したラスター図と、12 方向の平均 ± 標準偏差を、もとの曲線に重ねる。乱数は種つき。
-- マウス左右 刺激の方向（動かすまでは自動で回る）　1 余弦型　2 山型　← → 好みの方向 θ₀　↑↓ 山の細さ κ　N 新しい種　S 画面を保存（SVG）
-- ============================================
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

tObs11 :: Double                              -- ★ 1 回の試行の長さ T [s]
tObs11 = 1.0

nTrial11 :: Int                               -- ★ くり返す回数
nTrial11 = 20

data Shape = Cosine | Bump deriving Eq        -- 余弦型、山型

baseAmp :: Shape -> (Double, Double)          -- ★ b, a [Hz]（余弦型は b < a なので、反対向きでは 0 に切りすてられる）
baseAmp Cosine = (15, 25)
baseAmp Bump = (3, 37)

tuneRate :: Shape -> Double -> Double -> Double -> Double   -- 発火の速さ [Hz]。角度は度
tuneRate kind th pref kappa = case kind of
  Cosine -> max 0 (b + a * c)
  Bump -> b + a * exp (kappa * (c - 1))
  where (b, a) = baseAmp kind
        c = cos (((th - pref) * pi) / 180)

-- 一定の速さのポアソン過程：次のスパイクまでの間隔は指数分布
poissonTrain :: Double -> Double -> R [Double]
poissonTrain hz tEnd = if hz > 0 then rndExp hz >>= go else pure []
  where go t | t < tEnd = do
                 d <- rndExp hz
                 fmap (t :) (go (t + d))
             | otherwise = pure []

makeTrials :: Double -> Int -> Int -> [[Double]]
makeTrials hz n seed = withSeed seed (timesR n (poissonTrain hz tObs11))

countStats :: [[Double]] -> (Double, Double)  -- スパイク数の平均と標準偏差
countStats trs = (meanOf c, sqrt (varOf c))
  where c = map (i2d . length) trs

data Est = Est { eTh, eMean, eSd :: !Double }

measureAll :: (Int -> [[Double]]) -> [Est]    -- 12 方向の「実験」の平均と標準偏差 [Hz]
measureAll f = [ m `seq` Est (i2d (k * 30)) (m / tObs11) (s / tObs11) | k <- [0 .. 11], let (m, s) = countStats (f k) ]

-- 測った平均から好みの方向を見積もる（ベクトルの和の向き）
vectorPref :: [Est] -> Double
vectorPref es = ((atan2 (tot sin) (tot cos) * 180) / pi + 360) `mod'` 360
  where tot f = foldl' (+) 0 [ eMean e * f (eTh e * pi / 180) | e <- es ]

-- wBin = 今のラスター図の刺激の番号（5° ごと。−1 なら作り直す）
data World = World { wKind :: !Shape, wPref, wKappa :: !Double, wSeed :: !Int, wMoved :: !Bool, wBin :: !Int, wTrials :: [[Double]], wEst :: [Est] }

measureCurve :: World -> World                -- 12 方向 × nTrial11 回の「実験」
measureCurve w = w { wBin = -1, wEst = forceList (measureAll (\k -> makeTrials (tuneRate (wKind w) (i2d (k * 30)) (wPref w) (wKappa w)) nTrial11 (wSeed w * 1000 + k))) }

start11 :: World
start11 = measureCurve (World Cosine 90 4 1 False (-1) [] [])

main :: IO ()
main = runSketch (sketch "98-11 Tuning curve" start11)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure start11
  , skStep  = \env _ w -> pure (advance env w)
  , skDraw  = draw
  , skEvent = event }

advance :: Env -> World -> World              -- 刺激の方向が変わったら、新しい 20 回の試行を作る
advance env w = if bin == wBin w then w else w { wBin = bin, wTrials = makeTrials (rateNow w bin) nTrial11 (wSeed w * 7919 + 100 + bin) }
  where stim = if wMoved w then clampv (realToFrac (fst (mouseXY env) / envW env) * 360) 0 359.99 else (i2d (envFrame env) * 0.4) `mod'` 360
        bin = floorI (stim / 5)

rateNow :: World -> Int -> Double
rateNow w bin = tuneRate (wKind w) (i2d (bin * 5)) (wPref w) (wKappa w)

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Tuning curve: the firing rate depends on the direction of the stimulus"
      "mouse left-right: stimulus direction    1 cosine    2 bump    Left / Right: preferred direction    Up / Down: sharpness kappa (bump)    N: new seed    S: save"
  -- 左：チューニング曲線
  , plotAxes g "stimulus direction theta (deg)" "firing rate (Hz)" [0, 90 .. 360] [0, 20, 40, 60]
  , curveXY g yelC 2.5 [ (d, tuneRate (wKind w) d (wPref w) (wKappa w)) | d <- [0, 2 .. 360] ]
  , Pictures [ Pictures [Color (col cyaC) (lineW 1.5 (gX g (eTh e), gY g (eMean e - eSd e)) (gX g (eTh e), gY g (eMean e + eSd e))), dotAt g cyaC 7 (eTh e) (eMean e)] | e <- wEst w ]   -- 測った平均 ± 標準偏差
  , vLine g (col magC) 1.5 thq
  , dotAt g magC 11 thq hz
  , legend (gx g + 12) (gy g + 16) [(yelC, "true curve r(theta)"), (cyaC, "mean +- SD of " ++ show nTrial11 ++ " trials"), (magC, "stimulus now")]
  -- 左下：刺激の矢印と数字
  , Color (col lineC) (ringAt cx cy (2 * rad) 1)
  , Color (col yelC) (dashLine 1.5 (cx, cy) (dir (wPref w)))
  , Color (col magC) (Pictures [lineW 3 (cx, cy) (dir thq), uncurry circleAt (dir thq) 9])
  , noteS 15 ("theta = " ++ showNum thq ++ " deg (preferred " ++ showNum (wPref w) ++ ", dashed)") tx (cy - 34) inkC
  , noteS 17 ("rate from the curve r = " ++ fmtN hz 1 ++ " Hz") tx (cy - 8) yelC
  , note ("mean " ++ fmtN (m / tObs11) 1 ++ " Hz, SD " ++ fmtN (sd / tObs11) 1 ++ " (Poisson: " ++ fmtN (sqrt (hz * tObs11) / tObs11) 1 ++ ")") tx (cy + 18) cyaC
  , notes 40 (cy + 72) 21 dimC
      [ if wKind w == Cosine then "cosine: r = max(0, " ++ showNum b ++ " + " ++ showNum a ++ " cos(theta - pref))" else "bump: r = " ++ showNum b ++ " + " ++ showNum a ++ " exp(kappa (cos(theta - pref) - 1))"
      , "kappa = " ++ showNum (wKappa w) ++ "   seed " ++ show (wSeed w) ++ "   preferred (12 means): " ++ fmtN (vectorPref (wEst w)) 0 ++ " deg" ]
  -- 右：ラスター図（1 行 = 1 回の試行、1 本の線 = 1 個のスパイク）
  , panelBox rx ry rw rh
  , note ("raster: the same stimulus (" ++ showNum thq ++ " deg), " ++ show nTrial11 ++ " trials") rx (ry - 8) inkC
  , Color (col yelC) (Pictures [ lineW 1.5 (x, ry + i2f i * rowH + 2) (x, ry + i2f (i + 1) * rowH - 2) | (i, ts) <- zip [0 :: Int ..] (wTrials w), t <- ts, let x = rx + d2f (t / tObs11) * rw ])
  , Pictures [ note (show (length ts)) (rx + rw + 10) (ry + (i2f i + 0.5) * rowH + 5) dimC | (i, ts) <- zip [0 :: Int ..] (wTrials w) ]
  , Pictures [ sayC (fmtN (t * tObs11) 2) (rx + d2f t * rw) (ry + rh + 19) 14 (col dimC) | t <- [0, 0.25 .. 1] ]
  , sayR "time (s)" (rx + rw) (ry + rh + 38) 14 (col inkC)
  , notes rx (ry + rh + 66) 20 inkC [ "The count (numbers on the right) changes", "from trial to trial" ]
  , notes rx (ry + rh + 114) 20 dimC
      [ "One cell and one trial cannot tell the direction:", "read many cells together (see 12)"
      , "cosine: cut off at 0 Hz on the opposite side", "bump: strong only near the preferred direction" ]
  , drawSelfTest env selfTest ]
  where
    thq = i2d (wBin w * 5)
    hz = rateNow w (wBin w)
    (b, a) = baseAmp (wKind w)
    (m, sd) = countStats (wTrials w)
    g = G 80 128 (envW env * 0.5 - 120) (envH env * 0.46) 0 360 0 60
    rad = 46
    cx = 100
    cy = gy g + gh g + 116
    dir d = (cx + rad * d2f (cos (d * pi / 180)), cy - rad * d2f (sin (d * pi / 180)))
    tx = cx + rad + 24
    rx = envW env * 0.5 + 40
    ry = 128
    rw = envW env * 0.5 - 150
    rh = envH env * 0.46
    rowH = rh / i2f nTrial11

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventMotion _ -> pure w { wMoved = True }
  _ -> case keyOf ev of
    Just (KC '1') -> pure (measureCurve w { wKind = Cosine })
    Just (KC '2') -> pure (measureCurve w { wKind = Bump })
    Just KL -> pure (measureCurve w { wPref = (wPref w + 345) `mod'` 360 })
    Just KR -> pure (measureCurve w { wPref = (wPref w + 15) `mod'` 360 })
    Just KU -> pure (measureCurve w { wKappa = clampv (wKappa w * 2) 0.5 32 })
    Just KD -> pure (measureCurve w { wKappa = clampv (wKappa w / 2) 0.5 32 })
    Just (KC 'n') -> pure (measureCurve w { wSeed = wSeed w + 1 })
    Just (KC 's') -> saveSvg "tuning_curve" env (draw env w) >> pure w
    _ -> pure w

-- ---------- やってみよう ----------
-- 1. マウスを左右に動かして、ラスター図がいちばん混むところをさがす。好みの方向 θ₀ と合っている？
-- 2. 水色の点（20 回の平均）は黄色の曲線にどれくらい近い？ N で種を変えると、どれくらい動く？
-- 3. 2 で山型に。↑↓ で κ を変えると、「この方向だけに答える細胞」と「広く答える細胞」になる
-- 4. ★ nTrial11 を 5 や 100 にすると、水色の点のばらつきはどうなる？
-- 5. ★ tObs11 を 0.1 秒にすると、1 回の試行で方向を言い当てられる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("余弦型も山型も、いちばん速いのは好みの方向（135°）で 40 Hz", all (\kd -> best kd == 135 && near (tuneRate kd 135 135 4) 40 1e-9) kinds)
  , ("発火の速さは負にならず、好みの方向について左右対称、360° で元にもどる", okPos && okSym && tuneRate Cosine 240 60 2 == 0)
  , ("山型：反対向きでは b + a·exp(−2κ)、κ が大きいほど細い", near (tuneRate Bump 180 0 4) (fst (baseAmp Bump) + snd (baseAmp Bump) * exp (-8)) 1e-9 && tuneRate Bump 30 0 8 < tuneRate Bump 30 0 2)
  , ("40 Hz × 1 秒を 800 回：平均のスパイク数は 40 ± 5%（" ++ fmtN mu 2 ++ "）、分散 / 平均は 1 ± 0.25（" ++ fmtN fano 2 ++ "）", near mu (40 * tObs11) (2 * tObs11) && near fano 1 0.25)
  , ("スパイクの時刻は 0〜T の中で、小さい順。速さ 0 ならスパイクなし", length many == 800 && all (\t -> all (\v -> v >= 0 && v < tObs11) t && and (zipWith (<) t (drop 1 t))) many && all null (makeTrials 0 5 3))
  , ("同じ種なら同じスパイク列、ちがう種ならちがう列", hash 77 == hash 77 && hash 77 /= hash 78)
  , ("12 方向 × 50 回の平均から見積もった好みの方向は、本当の値（200°）から 10° 以内（" ++ fmtN pv 1 ++ "°）", abs (((pv - 200 + 540) `mod'` 360) - 180) < 10) ]
  where
    kinds = [Cosine, Bump]
    best kd = foldl' (\q d -> if tuneRate kd d 135 4 > tuneRate kd q 135 4 then d else q) 0 [0 .. 359]
    cases = [ (kd, d) | d <- [0, 7 .. 359], kd <- kinds ]
    okPos = all (\(kd, d) -> tuneRate kd d 60 2 >= 0) cases
    okSym = all (\(kd, d) -> near (tuneRate kd (60 + d) 60 2) (tuneRate kd (60 - d) 60 2) 1e-9 && near (tuneRate kd (d + 360) 60 2) (tuneRate kd d 60 2) 1e-9) cases
    many = makeTrials 40 800 5
    cs = map (i2d . length) many
    mu = meanOf cs
    fano = varOf cs / mu
    hash s = intHash (map U.fromList (makeTrials 25 10 s))
    pv = vectorPref (measureAll (\k -> makeTrials (tuneRate Bump (i2d (k * 30)) 200 4) 50 (900 + k)))

-- ==================================================
-- ここから下は「神経の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（暗室のオシロスコープ：黄色の波形、水色の補助線、白っぽい文字）
type RGB = (Float, Float, Float)

bgC :: RGB
bgC = (17, 13, 27)                            -- 背景（暗室）

inkC :: RGB
inkC = (238, 234, 224)                        -- 文字

yelC :: RGB
yelC = (255, 214, 64)

cyaC :: RGB
cyaC = (104, 218, 232)

magC :: RGB
magC = (244, 114, 168)

okC :: RGB
okC = (126, 224, 150)

badC :: RGB
badC = (255, 112, 92)

dimC :: RGB
dimC = (158, 152, 182)

panelC :: RGB
panelC = (27, 22, 41)

lineC :: RGB
lineC = (66, 58, 92)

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

-- JavaScript の Math.round（.5 は大きいほうへ）
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else foldl' (+) 0 xs / i2d (length xs)

-- リストの要素を全部、今すぐ計算する
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs

-- 数を書く（小数 d 桁。"-0.00" は "0.00" に。負の符号は −。画面では ASCII の - になる）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "−" else "") ++ (if d > 0 then ip ++ "." ++ fp else ip)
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

varOf :: [Double] -> Double                   -- 分散（空なら 0）
varOf xs = meanOf [ (x - m) * (x - m) | x <- xs ]
  where m = meanOf xs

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

rndExp :: Double -> R Double                  -- 指数分布（平均 1/lam）
rndExp lam = fmap (\u -> negate (log (1 - u)) / lam) rnd

-- ---- 値を 1e-6 に丸めた整数の列のハッシュ（FNV-1a 32 ビット）。同じ中身なら同じ数
intHash :: [U.Vector Double] -> Word32
intHash = foldl' (U.foldl' byte4) 0x811c9dc5
  where byte4 h v = let q = fromIntegral (fromIntegral (jsRound (v * 1e6)) :: Int32) :: Word32
                    in foldl' (\g k -> (g `xor` ((q `shiftR` (8 * k)) .&. 255)) * 16777619) h [0 .. 3]

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

unitPos :: Double -> Double -> Double -> Float
unitPos v a b = d2f (clampv ((v - a) / (b - a)) (-0.01) 1.01)

gX, gY :: G -> Double -> Float
gX g v = gx g + unitPos v (gx0 g) (gx1 g) * gw g
gY g v = gy g + gh g - unitPos v (gy0 g) (gy1 g) * gh g

-- 枠・目もりの線・数字・軸の名前（単位つき）
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures
  [ Color (col panelC) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Pictures [ vLine g (colA 110 lineC) 1 v | v <- xt ]
  , Pictures [ hLine g (colA 110 lineC) 1 v | v <- yt ]
  , Color (col lineC) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , Pictures [ sayC (tick v) (gX g v) (gy g + gh g + 19) 14 (col dimC) | v <- xt ]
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

legend :: Float -> Float -> [(RGB, String)] -> Picture   -- 凡例：[(色, 名前)]
legend x y items = Pictures
  [ Pictures [Color (col c) (lineW 3 (x, yy) (x + 18, yy)), say s (x + 26) (yy + 5) 14 (col inkC)]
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

dashLine :: Float -> (Float, Float) -> (Float, Float) -> Picture  -- 点線（線 5、すき間 5）
dashLine wt (x1, y1) (x2, y2) = Pictures [ lineW wt (p s) (p (min l (s + 5))) | l > 0, s <- takeWhile (< l) (iterate (+ 10) 0) ]
  where
    l = dist2 (x1, y1) (x2, y2)
    p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)

mouseXY :: Env -> (Float, Float)              -- マウスの位置（p5.js の mouseX, mouseY）
mouseXY env = let (mx, my) = envMouse env in (mx + envW env / 2, envH env / 2 - my)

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
