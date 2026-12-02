-- ============================================
-- 80-04 予測の幅を保証する（コンフォーマル予測）─ 小さな回帰モデル（山を並べた特徴 + リッジ回帰）の予測に「± q」の幅をつける。
-- q の決め方：学習に使っていない「校正データ」n 個で、まちがいの大きさ |y − 予測| を並べ、小さい方から ⌈(n + 1)(1 − α)⌉ 番目。
-- これだけで、新しいデータが幅に入る割合は平均して 1 − α 以上（データが同じ分布から来るなら、モデルが下手でも成り立つ）
-- 右下は、校正データを何度も引き直したときの「実際に入った割合」のばらつき（5000 個の新しいデータで数える）
-- 自信のなさを複数のモデルのばらつきで測る方法はシリーズ 64 の 13・シリーズ 76 の 08 へ。ここでは「割合の保証」をつける
-- 操作：↑↓ 目標の割合（80 / 90 / 95%）/ ← → 校正データの数 n / N 校正データを引き直す / R 引き直しの記録を消す
-- ============================================
{-# LANGUAGE BangPatterns, RankNTypes #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Foldable (toList)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortBy)
import Data.Ord (comparing)
import qualified Data.Sequence as Seq
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

targets :: [Double]
targets = [0.8, 0.9, 0.95]                    -- ★ 目標の割合 1 − α

ncals :: [Int]
ncals = [20, 50, 100, 200, 1000]              -- ★ 校正データの数 n の候補

nTrain, nTest :: Int
nTrain = 100                                  -- ★ 学習データの数
nTest = 5000                                  -- ★ 新しいデータの数

lam4, wid4 :: Double
lam4 = 1e-3                                   -- ★ リッジの強さ
wid4 = 1                                      -- ★ 山の幅

cen4 :: [[Double]]
cen4 = [ [i2d i * 10 / 9] | i <- [0 .. 9 :: Int] ]   -- 山の中心（0〜10 に 10 個）

-- データ（入力 xs と出力 ys）
data DSet = DSet { dXs, dYs :: !(U.Vector Double) }

data World = World
  { wT, wN    :: !Int                         -- 目標の番号、n の番号
  , wCalNo    :: !Int
  , wTh       :: [Double]                     -- モデルの係数
  , wTest4    :: !DSet
  , wTestAbs  :: !(U.Vector Double)           -- 新しいデータのまちがいの大きさ（小さい順）
  , wSc       :: !(U.Vector Double)           -- 校正データのまちがいの大きさ（小さい順）
  , wQ        :: !Double
  , wTrials   :: Seq.Seq Double
  , wTest     :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "80-04 Conformal prediction" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \_ _ w -> pure (step w)
  , skDraw  = draw
  , skEvent = event }

-- 本当の関係（モデルは知らない）
fTrue :: Double -> Double
fTrue x = 2 * sin x + 0.3 * x

-- ノイズの大きさ（右ほど大きい）
sigOf :: Double -> Double
sigOf x = 0.2 + 0.08 * x

sampleXY :: Int -> R DSet
sampleXY n = do
  ps <- replicateR n $ do
    u <- rnd
    let x = 10 * u
    e <- randn
    pure (x, fTrue x + sigOf x * e)
  pure (DSet (U.fromList (map fst ps)) (U.fromList (map snd ps)))

featOf :: Double -> [Double]
featOf x = rbfFeat [x] cen4 wid4

fitModel :: DSet -> [Double]
fitModel d = ridgeFit (map featOf (U.toList (dXs d))) (U.toList (dYs d)) lam4

predOf :: [Double] -> Double -> Double
predOf th x = dotv th (featOf x)

-- まちがいの大きさ（小さい順）
scoresOf :: [Double] -> DSet -> U.Vector Double
scoresOf th d = U.fromList (sortBy compare [ abs (y - predOf th x) | (x, y) <- zip (U.toList (dXs d)) (U.toList (dYs d)) ])

ceilD :: Double -> Int
ceilD v = negate (floorI (negate v))

-- 小さい方から k 番目（k > n なら ∞）
conformalQ :: U.Vector Double -> Double -> Double
conformalQ sorted a =
  let n = U.length sorted
      k = ceilD (i2d (n + 1) * (1 - a))
  in if k > n then 1 / 0 else outAt sorted (k - 1)

-- q 以下の数（2 分探索）
countLE :: U.Vector Double -> Double -> Int
countLE sorted q = go 0 (U.length sorted)
  where go lo hi = if lo < hi then let m = (lo + hi) `div` 2 in if U.unsafeIndex sorted m <= q then go (m + 1) hi else go lo m else lo

-- 種 4：学習 100 個 → （自己テスト用の校正 2000 個）→ 新しいデータ 5000 個
world0 :: World
world0 =
  let (th, te) = withSeed 4 $ do
        tr <- sampleXY nTrain
        _ <- sampleXY 2000
        t <- sampleXY nTest
        pure (fitModel tr, t)
  in newCal (World 1 2 0 th te (scoresOf th te) U.empty 0 Seq.empty [])

newCal :: World -> World
newCal w =
  let cal = withSeed (1000 + wCalNo w) (sampleXY (at' ncals (wN w) 100))
      sc = scoresOf (wTh w) cal
  in w { wSc = sc, wQ = conformalQ sc (1 - at' targets (wT w) 0.9) }

coverage :: World -> Double -> Double
coverage w q = i2d (countLE (wTestAbs w) q) / i2d nTest

-- 1 コマに 6 回ずつ、校正データを引き直して実際の割合を数える
step :: World -> World
step w0 = foldl' one w0 [1 .. 6 :: Int]
  where
    tg = at' targets (wT w0) 0.9
    n = at' ncals (wN w0) 100
    one w _ = if Seq.length (wTrials w) >= 1500 then w else
      let c = withSeed (50000 + Seq.length (wTrials w) + 7919 * wN w) (sampleXY n)
      in w { wTrials = wTrials w Seq.|> coverage w (conformalQ (scoresOf (wTh w) c) (1 - tg)) }

draw :: Env -> World -> Picture
draw env w = view env
  [ navyBoard env
  , hudTitle env "Guaranteed prediction width (conformal prediction): set the width from errors on calibration data"
      "Up/Down target coverage (80 / 90 / 95%)   <- -> calibration size n   N redraw the calibration data   R clear the redraw record"
  -- ---- 左：データと幅
  , plotAxes g "x (input)" "y (output)   band = prediction +- q" [0, 2, 4, 6, 8, 10] [-4, 0, 4, 8]
  , Color (colA 50 grn) (Pictures [ Polygon [t0, t1, b1, b0] | ((t0, b0), (t1, b1)) <- zip band (drop 1 band) ])
  , Pictures [ if ok then Color (col grn) (circleAt px py 4) else Color (col amb) (Pictures [lineW 2 (px - 4, py - 4) (px + 4, py + 4), lineW 2 (px - 4, py + 4) (px + 4, py - 4)])
             | i <- [0 .. 399], let x = outAt (dXs te) i, let y = outAt (dYs te) i
             , let ok = abs (y - predOf th x) <= q, let px = gX g x, let py = gY g y ]
  , drawCurveXs g (map (predOf th) mid) mid ink 2
  , legend (gx g + 12) (gy g + 18) [(ink, "prediction (ridge regression)", False), (grn, "new data inside the band (green dots)", False), (amb, "outside the band (yellow x)", False)]
  , note "(first 400 of 5000 new points) more noise on the right -> more misses there" 70 578 dimc 14
  , note "1. Fit the model on 100 training points" 70 600 ink 14
  , note "2. On n separate calibration points, sort the errors |y - prediction|" 70 624 ink 14
  , note "3. q = the ceil((n + 1)(1 - alpha))-th smallest; the band is prediction +- q" 70 648 ink 14
  , note "Guarantee: P(in band) >= 1 - alpha and < 1 - alpha + 1/(n + 1)" 70 680 amb 14
  , note "(if the data are exchangeable; good or bad model alike)" 70 702 amb 14
  -- ---- 右上：校正データのまちがいの大きさのヒストグラム
  , plotAxes h ("|y - prediction| (error size)") ("errors of the " ++ show n ++ " calibration points") [0, 1, 2, 3] [0, i2d bm]
  , Pictures [ Color (colA 200 (if i2d (i + 1) * 0.1 <= q then grn else amb)) (rectTL (gX h (i2d i * 0.1) + 1) (gY h (i2d b)) (gw h / 30 - 2) (gY h 0 - gY h (i2d b)))
             | (i, b) <- zip [0 :: Int ..] bins ]
  , Color (col ink) (lineW 2 (qx, gy h - 4) (qx, gy h + gh h))
  , note ("q = " ++ fmtN q 3) (qx + 6) (gy h + 14) ink 14
  -- ---- 右中：数
  , panelBox 780 330 450 150
  , note ("target 1 - alpha = " ++ show (jsRound (tg * 100)) ++ "%   n = " ++ show n ++ "   (draw no. " ++ show (wCalNo w + 1) ++ ")") 796 358 ink 15
  , note ("q = the " ++ show k ++ "-th smallest = " ++ (if isFin q then fmtN q 3 else "inf (n too small)")) 796 384 ink 15
  , note ("coverage on 5000 new points = " ++ fmtN (cov * 100) 1 ++ "%") 796 412 (if cov >= tg - 0.02 then grn else amb) 16
  , note ("average guarantee: >= " ++ fmtN (tg * 100) 1 ++ "%, < " ++ fmtN ((tg + 1 / i2d (n + 1)) * 100) 1 ++ "%") 796 440 dimc 14
  , note "(each draw's coverage varies -> graph below)" 796 464 dimc 14
  -- ---- 右下：引き直しのばらつき
  , plotAxes r "actual coverage" ("coverage over " ++ show (length trials) ++ " redraws (mean " ++ fmtN (meanOf trials * 100) 1 ++ "%)") [ readFix (gx0 r), readFix tg, readFix (gx1 r) ] []
  , Color (colA 200 sky) (Pictures [ rectTL (gx r + i2f i * gw r / i2f nb + 1) (gY r (i2d c)) (gw r / i2f nb - 2) (gY r 0 - gY r (i2d c)) | (i, c) <- zip [0 :: Int ..] rb ])
  , Color (col amb) (dashLine 2 (gX r tg) (gy r) (gX r tg) (gy r + gh r) 5 4)
  , Color (col ink) (lineW 2 (gX r (meanOf trials), gy r) (gX r (meanOf trials), gy r + gh r))
  , note "dashed = target, solid = mean. Larger n -> narrower spread" 780 760 dimc 14
  , drawSelfTest env (wTest w) ]
  where
    tg = at' targets (wT w) 0.9
    n = at' ncals (wN w) 100
    th = wTh w
    te = wTest4 w
    q = wQ w
    g = G 70 120 640 400 0 10 (-4) 8
    qd = if isFin q then q else 20
    mid = [ i2d i / 10 | i <- [0 .. 100 :: Int] ]
    band = [ ((gX g x, gY g (y + qd)), (gX g x, gY g (y - qd))) | x <- mid, let y = predOf th x ]
    bins = [ length [ () | s <- U.toList (wSc w), min 29 (floorI (s / 0.1)) == b ] | b <- [0 .. 29 :: Int] ]
    bm = maximum (1 : bins)
    h = G 780 130 450 150 0 3 0 (i2d bm)
    qx = gX h (minN q 3)
    cov = coverage w q
    k = ceilD (i2d (n + 1) * (1 - tg))
    trials = toList (wTrials w)
    nb = 25
    r0 = G 780 540 450 160 (tg - 0.15) (minN 1 (tg + 0.1)) 0 1
    rb = [ length [ () | c <- trials, floorI (clampv (i2d (floorI ((c - gx0 r0) / (gx1 r0 - gx0 r0) * i2d nb))) 0 (i2d nb - 1)) == i ] | i <- [0 .. nb - 1] ]
    r = r0 { gy1 = i2d (maximum (1 : rb)) }
    readFix v = read (fmtN v 2) :: Double     -- +v.toFixed(2)

event :: Env -> Event -> World -> IO World
event _ ev w = case ev of
  EventKey (MouseButton _) _ _ _ -> pure w
  EventKey key Down _ _ ->
    let w1 = case key of
          SpecialKey KeyUp -> w { wT = min (length targets - 1) (wT w + 1) }
          SpecialKey KeyDown -> w { wT = max 0 (wT w - 1) }
          SpecialKey KeyRight -> w { wN = min (length ncals - 1) (wN w + 1) }
          SpecialKey KeyLeft -> w { wN = max 0 (wN w - 1) }
          Char c | c == 'n' || c == 'N' -> w { wCalNo = wCalNo w + 1 }
                 | c == 'r' || c == 'R' -> w { wTrials = Seq.empty }
          _ -> w
        w2 = if wT w1 /= wT w || wN w1 /= wN w then w1 { wTrials = Seq.empty } else w1
    in pure (newCal w2)
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. n = 20 で N を何回か押そう。実際の割合はどれくらいぶれる？ n = 1000 ではどう？
-- 2. n = 20 で目標を 95% にすると q はどうなる？（⌈21 × 0.95⌉ = 20 番目 = いちばん大きい値）
-- 3. 帯の幅はどこでも同じ。右のほうでは外に出やすく、左では広すぎる。場所ごとに幅を変えるにはどうする？
-- 4. ★ nTrain を 20 にしてモデルを下手にしても、割合の保証はくずれない。かわりに何が変わる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest = withSeed 1 $ do
  seedRng 4
  tr <- sampleXY nTrain
  let th = fitModel tr
      f = map featOf (U.toList (dXs tr))
      gr = ridgeGrad th f (U.toList (dYs tr)) lam4
      gmax = maxL (map abs gr)
      scale = maxL (map abs (U.toList (dYs tr)))
  cal <- scoresOf th <$> sampleXY 2000
  te <- scoresOf th <$> sampleXY nTest
  let q = conformalQ cal 0.1
      k = ceilD (2001 * 0.9)
      cov = i2d (countLE te q) / i2d nTest
      qs = [ conformalQ cal (1 - t) | t <- targets ]
      covs = [ i2d (countLE te (conformalQ (scoresOf th (withSeed (90000 + s) (sampleXY 20))) 0.1)) / i2d nTest | s <- [0 .. 299 :: Int] ]
      m = meanOf covs
      c20 = U.take 20 cal
  pure
    [ ("リッジ回帰：正規方程式の解で、損失の勾配がほぼ 0（|勾配| < 1e-8 × データの大きさ）", gmax < 1e-8 * scale * i2d nTrain)
    , ("q は小さい方から ⌈(n + 1)(1 − α)⌉ 番目：q 以下の校正データは " ++ show k ++ " 個以上", countLE cal q >= k && countLE cal (q - 1e-12) < k)
    , ("目標 90%、校正 2000 個：新しいデータ 5000 個で実際に入った割合が 90 ± 2% 以内（" ++ fmtN (cov * 100) 1 ++ "%）", abs (cov - 0.9) <= 0.02)
    , ("目標の割合を上げると、幅 q は広がる（80% < 90% < 95%）", at' qs 0 0 < at' qs 1 0 && at' qs 1 0 < at' qs 2 0)
    , ("校正 20 個を 300 回引き直した割合の平均は、保証の範囲 [90%, 90% + 1/21) の ±2% 以内（" ++ fmtN (m * 100) 1 ++ "%）", m >= 0.88 && m <= 0.9 + 1 / 21 + 0.02)
    , ("n = 20 で 95% を目標にすると、q = いちばん大きいまちがい（⌈21 × 0.95⌉ = 20 番目）", conformalQ (U.fromList (sortBy compare (U.toList c20))) 0.05 == maxL (U.toList c20)) ]

-- ==================================================
-- ここから下は「安全の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（安全標識：濃い紺の地に白い文字、黄色 = 注意、緑 = 安全。色だけでなく形や線でも区別する）
type RGB = (Float, Float, Float)

bgc, ink, amb, grn, sky, coral, lilac, dimc, panelc, linec, gridc :: RGB
bgc = (11, 22, 40)                            -- 背景（濃い紺）
ink = (236, 240, 246)                         -- 文字（白）
amb = (255, 194, 51)                          -- 注意（黄色）
grn = (60, 203, 138)                          -- 安全（緑）
sky = (120, 186, 250)
coral = (255, 120, 100)
lilac = (190, 160, 250)
dimc = (140, 154, 176)
panelc = (20, 35, 60)
linec = (58, 78, 110)
gridc = (17, 31, 53)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- clampv(v, a, b)：はさむ（NaN なら a に戻す）
clampv :: Double -> Double -> Double -> Double
clampv v a b = if isNaN v then a else if v < a then a else if v > b then b else v

clampF' :: Float -> Float -> Float -> Float
clampF' v a b = if isNaN v then a else if v < a then a else if v > b then b else v

sumOf :: [Double] -> Double                   -- 左から順に足す（JavaScript の for と同じ順番）
sumOf = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

f2 :: Double -> Float                         -- 描くときの Float（NaN は 0）
f2 v = if isFin v then realToFrac v else 0

i2f :: Int -> Float
i2f = fromIntegral

i2d :: Int -> Double
i2d = fromIntegral

-- JavaScript の Math.round（.5 は大きいほうへ）と Math.floor
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

floorI :: Double -> Int
floorI v = if isNaN v || isInfinite v then 0 else floor (clampv v (-1e15) 1e15)

-- Math.max・Math.min と同じく NaN が混じったら NaN
maxN, minN :: Double -> Double -> Double
maxN a b = if isNaN a || isNaN b then 0 / 0 else max a b
minN a b = if isNaN a || isNaN b then 0 / 0 else min a b

-- Math.max(...a)・Math.min(...a)（NaN が混じれば NaN、空なら −∞・+∞）
maxL, minL :: [Double] -> Double
maxL = foldl' maxN (-1 / 0)
minL = foldl' minN (1 / 0)

-- Math.hypot(a, b, …)（JavaScript エンジンと同じ計算：最大で割ってから足す）
hypotJs :: [Double] -> Double
hypotJs xs
  | any isInfinite xs = 1 / 0
  | any isNaN xs = 0 / 0
  | mx == 0 = 0
  | otherwise = sqrt s * mx
  where
    mx = foldl' (\m v -> let a = abs v in if a > m then a else m) 0 xs
    (s, _) = foldl' (\(sm, c) v -> let n = abs v / mx
                                       su = n * n - c
                                       p = sm + su
                                   in (p, (p - sm) - su)) (0, 0) xs

hypot :: Double -> Double -> Double
hypot a b = hypotJs [a, b]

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

-- リストの i 番目を f で変える
modifyAt :: Int -> (a -> a) -> [a] -> [a]
modifyAt i f xs = [if k == i then f x else x | (k, x) <- zip [0 ..] xs]

setAt :: Int -> a -> [a] -> [a]
setAt i v = modifyAt i (const v)

-- 長さ n までに（古いものから捨てる。p5.js 版の push → shift）
pushCap :: Int -> a -> [a] -> [a]
pushCap n v xs = let ys = xs ++ [v] in if length ys > n then drop (length ys - n) ys else ys

-- いちばん小さい値の番号（同点なら小さい番号）
argMin :: [Double] -> Int
argMin xs = fst (foldl' (\(bi, bv) (i, v) -> if v < bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))

-- 1 次元の配列の i 番目（なければ 0）
outAt :: U.Vector Double -> Int -> Double
outAt v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

vec :: [Double] -> U.Vector Double
vec = U.fromList

-- 数を書く（p5.js 版の fmtN：toFixed(d)、"-0.00" は "0.00" に。∞ は画面では inf）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "-" else "") ++ fixedDigits n d
  where n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer

fixedDigits :: Integer -> Int -> String
fixedDigits n d =
  let ds = show n
      padded = replicate (d + 1 - length ds) '0' ++ ds
      (ip, fp) = splitAt (length padded - d) padded
  in if d > 0 then ip ++ "." ++ fp else ip

-- v.toExponential(d)（例 6.7e-9）
toExpN :: Int -> Double -> String
toExpN d v
  | not (isFin v) = jsNum v
  | v == 0 = "0" ++ (if d > 0 then "." ++ replicate d '0' else "") ++ "e+0"
  | otherwise =
      let a = toRational (abs v)
          top = 10 ^ (d + 1) :: Integer
          e0 = floor (logBase 10 (abs v)) :: Int
          pick e = (floor (a / (10 ^^ (e - d)) + 1 / 2) :: Integer, e)
          (n1, e1) = let (n, e) = pick e0 in if n >= top then pick (e0 + 1) else if n < top `div` 10 then pick (e0 - 1) else (n, e)
          (n2, e2) = if n1 >= top then (n1 `div` 10, e1 + 1) else (n1, e1)
          ds = show n2
      in (if v < 0 then "-" else "") ++ take 1 ds ++ (if d > 0 then "." ++ drop 1 ds else "") ++ "e" ++ (if e2 >= 0 then "+" else "-") ++ show (abs e2)

-- JavaScript の数の書き方（String(v)：いちばん短い 10 進数）
jsNum :: Double -> String
jsNum v
  | isNaN v = "NaN"
  | isInfinite v = if v > 0 then "Infinity" else "-Infinity"
  | v == 0 = "0"
  | v < 0 = '-' : jsNum (negate v)
  | otherwise =
      let (ds0, e) = floatToDigits 10 v
          ds = concatMap show ds0
          k = length ds
      in if e >= k && e <= 21 then ds ++ replicate (e - k) '0'
         else if e > 0 && e <= 21 then take e ds ++ "." ++ drop e ds
         else if e > -6 && e <= 0 then "0." ++ replicate (negate e) '0' ++ ds
         else take 1 ds ++ (if k > 1 then "." ++ drop 1 ds else "") ++ "e" ++ (if e - 1 >= 0 then "+" else "-") ++ show (abs (e - 1))

-- +v.toPrecision(k)（有効数字 k 桁に丸めた数）と、その書き方（目盛りの数）
roundPrec :: Int -> Double -> Double
roundPrec k v
  | not (isFin v) || v == 0 = 0
  | otherwise =
      let a = toRational (abs v)
          e0 = floor (logBase 10 (abs v)) :: Int
          top = 10 ^ k :: Integer
          pick e = (floor (a / (10 ^^ (e - k + 1)) + 1 / 2) :: Integer, e)
          (n1, e1) = let (n, e) = pick e0 in if n >= top then pick (e0 + 1) else if n < top `div` 10 then pick (e0 - 1) else (n, e)
          (n2, e2) = if n1 >= top then (n1 `div` 10, e1 + 1) else (n1, e1)
          r = fromRational (fromIntegral n2 * 10 ^^ (e2 - k + 1)) :: Double
      in if v < 0 then negate r else r

precN :: Int -> Double -> String
precN k = jsNum . roundPrec k

type V2 = (Double, Double)                    -- 2 次元の点・ベクトル

-- いちばん大きい値の番号（同点なら小さい番号。p5.js 版の argMax）
argMax :: [Double] -> Int
argMax xs = fst (foldl' (\(bi, bv) (i, v) -> if v > bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))

-- JavaScript の a % b（小数でもちょうど。符号は a と同じ）
jsMod :: Double -> Double -> Double
jsMod a b
  | not (isFin a) || isNaN b || b == 0 = 0 / 0
  | isInfinite b = a
  | abs a < abs b = a
  | otherwise = let ra = toRational a
                    rb = toRational b
                    q = truncate (ra / rb) :: Integer
                in fromRational (ra - rb * fromIntegral q)

-- ---- 種つきの乱数（同じ種なら毎回同じ列 → 実験をくり返せる。p5.js 版の mulberry32 と同じ）
newtype Rng = Rng Word32

rndOut :: Word32 -> Double
rndOut a =
  let t1 = (a `xor` (a `shiftR` 15)) * (a .|. 1)
      t2 = t1 `xor` (t1 + (t1 `xor` (t1 `shiftR` 7)) * (t1 .|. 61))
  in fromIntegral (t2 `xor` (t2 `shiftR` 14)) / 4294967296

-- 乱数を順に引く計算（p5.js 版で rnd() を呼ぶ順をそのまま書ける）。状態 = いまの乱数の列
newtype R a = R { runR :: Rng -> (a, Rng) }

instance Functor R where
  fmap f (R g) = R (\s -> case g s of (a, !s') -> (f a, s'))
instance Applicative R where

  pure a = R (\s -> (a, s))
  R f <*> R g = R (\s -> case f s of (h, !s1) -> case g s1 of (a, !s2) -> (h a, s2))
instance Monad R where
  R g >>= k = R (\s -> case g s of (a, !s1) -> runR (k a) s1)

-- seedRng(s)：列を種 s から始め直す（0 なら 1）
seedRng :: Int -> R ()
seedRng s = R (\_ -> ((), rngOf s))

rngOf :: Int -> Rng
rngOf s = let w = fromIntegral s :: Word32 in Rng (if w == 0 then 1 else w)

-- 種 s から始めて結果だけ
withSeed :: Int -> R a -> a
withSeed s m = fst (runR m (rngOf s))

-- 乱数の列 g で計算して、(結果, 進んだ列)
runWith :: Rng -> R a -> (a, Rng)
runWith g m = runR m g

-- いまの列を覚えておいて、あとで戻す（p5.js 版の keep = rngState … rngState = keep）
keepRng :: R a -> R a
keepRng m = R (\s -> (fst (runR m s), s))

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\(Rng s) -> let a = s + 0x6d2b79f5 in (rndOut a, Rng a))

-- 別の用事で乱数を使うときは、今の位置を預けて、あとで戻す（p5.js 版の rngPush(s) … rngPop()）
withRngPush :: Int -> R a -> R a
withRngPush s m = R (\g -> (fst (runR m (rngOf s)), g))

rndRange :: Double -> Double -> R Double      -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd

rndInt :: Int -> R Int                        -- 0〜n−1 の整数
rndInt n = fmap (\u -> min (n - 1) (floorI (u * i2d n))) rnd

-- 標準正規分布（ボックス-ミュラー、u = 1 − rnd() なので log(0) にならない）
randn :: R Double
randn = do
  u0 <- rnd
  v <- rnd
  let u = 1 - u0
  pure (sqrt (-2 * log u) * cos (2 * pi * v))

-- n 回くり返して結果を順に集める（1 回ずつ状態を進める）
replicateR :: Int -> R a -> R [a]
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

-- 乱数を使う左たたみ込み（JavaScript の for で状態を書きかえていく計算）
foldlR :: (b -> a -> R b) -> b -> [a] -> R b
foldlR f = go
  where go !acc [] = pure acc
        go !acc (x : xs) = f acc x >>= \a -> go a xs

-- ---- 小さな回帰：ガウス型の山（RBF）を並べた特徴 → リッジ回帰（正規方程式をコレスキー分解で解く）
-- x と各中心はどちらも数のリスト（1 次元なら長さ 1）。先頭は 1（切片）
rbfFeat :: [Double] -> [[Double]] -> Double -> [Double]
rbfFeat x centers w = 1 : [ exp (negate (foldl' (\s (xi, ci) -> s + (xi - ci) ** 2) 0 (zip x c)) / (2 * w * w)) | c <- centers ]

-- A（対称・正定値）x = b
cholSolve :: [[Double]] -> [Double] -> [Double]
cholSolve a b = runST $ do
  let n = length b
      av = U.fromList (concat [ take n (r ++ repeat 0) | r <- take n (a ++ repeat []) ])
  l <- UM.replicate (n * n) 0
  forM_ [0 .. n - 1] $ \i -> forM_ [0 .. i] $ \j -> do
    s <- foldlM' (\s k -> do { lik <- UM.unsafeRead l (i * n + k); ljk <- UM.unsafeRead l (j * n + k); pure (s - lik * ljk) }) (U.unsafeIndex av (i * n + j)) [0 .. j - 1]
    if i == j then UM.unsafeWrite l (i * n + j) (sqrt (max s 1e-12))
    else do { ljj <- UM.unsafeRead l (j * n + j); UM.unsafeWrite l (i * n + j) (s / ljj) }
  y <- UM.replicate n 0
  forM_ [0 .. n - 1] $ \i -> do
    s <- foldlM' (\s k -> do { lik <- UM.unsafeRead l (i * n + k); yk <- UM.unsafeRead y k; pure (s - lik * yk) }) (at' b i 0) [0 .. i - 1]
    lii <- UM.unsafeRead l (i * n + i)
    UM.unsafeWrite y i (s / lii)
  x <- UM.replicate n 0
  forM_ [n - 1, n - 2 .. 0] $ \i -> do
    yi <- UM.unsafeRead y i
    s <- foldlM' (\s k -> do { lki <- UM.unsafeRead l (k * n + i); xk <- UM.unsafeRead x k; pure (s - lki * xk) }) yi [i + 1 .. n - 1]
    lii <- UM.unsafeRead l (i * n + i)
    UM.unsafeWrite x i (s / lii)
  U.toList <$> U.freeze x

foldlM' :: Monad m => (b -> a -> m b) -> b -> [a] -> m b
foldlM' f = go
  where go !acc [] = pure acc
        go !acc (x : xs) = f acc x >>= \a -> go a xs

-- 損失 ½Σ(θ·f − y)² + ½λ|θ|² を最小にする θ：(FᵀF + λI) θ = Fᵀy
ridgeFit :: [[Double]] -> [Double] -> Double -> [Double]
ridgeFit f y lam = runST $ do
  let m = length (headOr [] f)
  a <- UM.replicate (m * m) 0
  b <- UM.replicate m 0
  forM_ (zip f y) $ \(row, yr) -> do
    let rv = U.fromList (take m (row ++ repeat 0))
    forM_ [0 .. m - 1] $ \i -> do
      let fi = U.unsafeIndex rv i
      UM.unsafeModify b (+ fi * yr) i
      forM_ [0 .. m - 1] $ \j -> UM.unsafeModify a (+ fi * U.unsafeIndex rv j) (i * m + j)
  forM_ [0 .. m - 1] $ \i -> UM.unsafeModify a (+ lam) (i * m + i)
  av <- U.freeze a
  bv <- U.freeze b
  pure (cholSolve [ [ U.unsafeIndex av (i * m + j) | j <- [0 .. m - 1] ] | i <- [0 .. m - 1] ] (U.toList bv))

-- その損失の勾配（解では 0 になるはず）
ridgeGrad :: [Double] -> [[Double]] -> [Double] -> Double -> [Double]
ridgeGrad th f y lam = foldl' (\g (row, yr) -> let e = dotv th row - yr in zipWith (\gi fi -> gi + e * fi) g (row ++ repeat 0)) (map (lam *) th) (zip f y)

dotv :: [Double] -> [Double] -> Double
dotv a b = foldl' (+) 0 (zipWith (*) a b)

-- ---- グラフの道具：G { 左上 x y, 幅 w, 高さ h, x の範囲 x0〜x1, y の範囲 y0〜y1 }
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX :: G -> Double -> Float
gX g v = gx g + f2 (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g

gY :: G -> Double -> Float
gY g v = gy g + gh g - f2 (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

-- 枠と目盛り（目盛りの数は有効数字 4 桁）、x 軸と y 軸の名前
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures
  [ Color (col panelc) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Color (col linec) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , Pictures [ sayT (precN 4 v) (gX g v) (gy g + gh g + 4) 14 (col dimc) True | v <- xt ]
  , Pictures [ sayRM (precN 4 v) (gx g - 5) (gY g v) 14 (col dimc) | v <- yt ]
  , sayR xl (gx g + gw g) (gy g + gh g + 34) 14 (col ink)
  , say yl (gx g) (gy g - 8) 14 (col ink) ]

-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w。1 以下は細い線）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> if w <= 1 then Line pts else thickPath w pts
  _ -> Blank

-- arr !! i を x = xOf i に。長いときは間引いて 600 点まで
drawCurveX :: G -> [Double] -> Color -> Float -> (Int -> Double) -> Picture
drawCurveX g arr c sw xOf =
  let n = length arr
      stride = max 1 ((n + 599) `div` 600)
      pts = [ (gX g (xOf i), gY g v) | (i, v) <- zip [0 ..] arr, i `mod` stride == 0, isFin v ]
  in Color c (polyline sw pts)

-- arr !! i を x = i に
drawCurve :: G -> [Double] -> RGB -> Float -> Picture
drawCurve g arr c sw = drawCurveX g arr (col c) sw i2d

-- arr !! i を x = xs !! i に
drawCurveXs :: G -> [Double] -> [Double] -> RGB -> Float -> Picture
drawCurveXs g arr xs c sw = let xv = U.fromList xs in drawCurveX g arr (col c) sw (\i -> outAt xv i)

-- 凡例：items = [(色, 名前, 点線か)]
legend :: Float -> Float -> [(RGB, String, Bool)] -> Picture
legend x y items = Pictures
  [ Pictures [ Color (col c) (if dsh then dashLine 3 x yy (x + 18) yy 4 3 else lineW 3 (x, yy) (x + 18, yy)), sayLM s (x + 26) yy 14 (col ink) ]
  | (k, (c, s, dsh)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]

log10Safe :: Double -> Double
log10Safe v = logBase 10 (maxN 1e-12 v)

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- 紺の地にうすい方眼
navyBoard :: Env -> Picture
navyBoard env =
  let w = envW env
      h = envH env
      grid = [ Line [(x, 0), (x, h)] | k <- [0 .. floor (w / 40) :: Int], let x = i2f k * 40 ]
          ++ [ Line [(0, y), (w, y)] | k <- [0 .. floor (h / 40) :: Int], let y = i2f k * 40 ]
  in Pictures [Color (col bgc) (rectTL 0 0 w h), Color (col gridc) (Pictures grid)]

-- 線分 a–b を多角形 poly の中だけに切る（多角形はへこんでいてもよい）
clipSegPoly :: [(Float, Float)] -> (Float, Float) -> (Float, Float) -> [((Float, Float), (Float, Float))]
clipSegPoly poly (ax, ay) (bx, by) =
  let dx = bx - ax
      dy = by - ay
      edges = zip poly (drop 1 poly ++ take 1 poly)
      cut ((px, py), (qx, qy)) =
        let ex = qx - px
            ey = qy - py
            den = dx * ey - dy * ex
        in if abs den < 1e-9 then [] else
             let t = ((px - ax) * ey - (py - ay) * ex) / den
                 s = ((px - ax) * dy - (py - ay) * dx) / den
             in [t | t > 0, t < 1, s >= 0, s <= 1]
      ts = sortBy compare (0 : 1 : concatMap cut edges)
      pt t = (ax + dx * t, ay + dy * t)
  in [ (pt t0, pt t1) | (t0, t1) <- zip ts (drop 1 ts), t1 - t0 > 1e-6, insidePoly poly (pt ((t0 + t1) / 2)) ]

insidePoly :: [(Float, Float)] -> (Float, Float) -> Bool
insidePoly poly (x, y) = odd (length [ () | ((x1, y1), (x2, y2)) <- zip poly (drop 1 poly ++ take 1 poly)
                                          , (y1 > y) /= (y2 > y), x < x1 + (y - y1) * (x2 - x1) / (y2 - y1) ])

-- 黄色と紺のしま模様（立ち入り禁止の印）。しまは多角形 poly の中だけ。bx by bw bh = しまを引く範囲（外わくの長方形）
hazardPoly :: [(Float, Float)] -> Float -> Float -> Float -> Float -> Color -> Float -> Picture
hazardPoly poly x y w h c gap0 =
  let gap = if gap0 <= 0 then 16 else gap0
      ss = takeWhile (< w + h) (iterate (+ gap) (negate h))
  in Color c (Pictures [ lineW (gap * 0.45) p q | s <- ss, (p, q) <- clipSegPoly poly (x + s, y + h) (x + s + h, y) ])

-- 長方形（round なら楕円）の中を紺でぬって、しまを引く（p5.js 版の hazardRect）
hazardRect :: Float -> Float -> Float -> Float -> Color -> Float -> Bool -> Picture
hazardRect x y w h c gap rnd' =
  if not (w > 1 && h > 1) then Blank else
    let poly = if rnd' then [ (x + w / 2 + w / 2 * cos a, y + h / 2 + h / 2 * sin a) | k <- [0 .. 47 :: Int], let a = 2 * pi * i2f k / 48 ]
               else [(x, y), (x + w, y), (x + w, y + h), (x, y + h)]
    in Pictures [Color (col bgc) (Polygon poly), hazardPoly poly x y w h c gap]

-- 矢印（太さ wt、先の大きさ hs。長さ 0.5 以下なら描かない）
arrowLine :: Float -> Float -> Float -> Float -> Float -> Float -> Picture
arrowLine wt x1 y1 x2 y2 hs =
  let l = hyp (x2 - x1) (y2 - y1)
      ux = (x2 - x1) / l
      uy = (y2 - y1) / l
  in if not (l > 0.5) then Blank else
       Pictures [ lineW wt (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
                , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ]

-- 点線（太さ wt、線 on、すき間 off ピクセル）
dashLine :: Float -> Float -> Float -> Float -> Float -> Float -> Float -> Picture
dashLine wt x1 y1 x2 y2 on off =
  let l = hyp (x2 - x1) (y2 - y1)
      per = on + off
      p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)
  in if not (l > 0) || not (per > 0) then Blank else
       Pictures [ lineW wt (p s) (p (min l (s + on))) | s <- takeWhile (< l) (iterate (+ per) 0) ]

-- 点線の折れ線
dashPath :: Float -> Float -> Float -> [(Float, Float)] -> Picture
dashPath wt on off pts = Pictures [ dashLine wt x1 y1 x2 y2 on off | ((x1, y1), (x2, y2)) <- zip pts (drop 1 pts) ]

-- 画面の文字は ASCII だけ（∞ や − などは近い ASCII に直す）
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '∞' -> "inf"; '−' -> "-"; '×' -> "x"; '≈' -> "~"; '≤' -> "<="; '≥' -> ">="; '→' -> "->"; '←' -> "<-"
          '·' -> "."; '…' -> "..."; '✓' -> "OK"; '✗' -> "x"; 'π' -> "pi"; 'α' -> "alpha"; 'β' -> "beta"; 'θ' -> "theta"
          'ω' -> "omega"; 'τ' -> "tau"; 'Δ' -> "d"; '°' -> " deg"; '²' -> "^2"; '³' -> "^3"; 'μ' -> "mu"; '±' -> "+-"
          'σ' -> "s"; 'φ' -> "phi"; 'ψ' -> "psi"; 'ε' -> "eps"; 'γ' -> "gamma"; 'λ' -> "lambda"; 'η' -> "eta"
          'Σ' -> "sum "; '√' -> "sqrt"; '≠' -> "!="; '↑' -> "^"; '↓' -> "v"; '≪' -> "<<"; '⇔' -> "<->"
          _ -> [c]

-- 左下が (x, y) の文字（y は文字の下の線 = BASELINE）
say :: String -> Float -> Float -> Float -> Color -> Picture
say s x y size c = Translate x y (Scale 1 (-1) (label 0 0 size c (asciiText s)))

-- 中央揃え・右揃えの文字（y は文字の下の線）
sayC, sayR :: String -> Float -> Float -> Float -> Color -> Picture
sayC s x y size c = say s (x - textW s size / 2) y size c
sayR s x y size c = say s (x - textW s size) y size c

-- 上下も中央に（textAlign(CENTER, CENTER)）
sayM :: String -> Float -> Float -> Float -> Color -> Picture
sayM s x y size c = sayC s x (y + size * 0.4) size c

-- 左揃え・右揃えで上下は中央（textAlign(LEFT, CENTER)、(RIGHT, CENTER)）
sayLM, sayRM :: String -> Float -> Float -> Float -> Color -> Picture
sayLM s x y size c = say s x (y + size * 0.4) size c
sayRM s x y size c = sayR s x (y + size * 0.4) size c

-- 上が y の文字（textAlign(…, TOP)）。center = True なら中央揃え
sayT :: String -> Float -> Float -> Float -> Color -> Bool -> Picture
sayT s x y size c center = (if center then sayC else say) s x (y + size * 0.85) size c

-- p5.js 版の note(s, x, y, 色, 大きさ)：左揃え・BASELINE（大きさは 14 より小さくしない）
note :: String -> Float -> Float -> RGB -> Float -> Picture
note s x y c sz = say s x y (max 14 sz) (col c)

textW :: String -> Float -> Float             -- 文字の幅（だいたい）
textW s size = fromIntegral (length (asciiText s)) * size * 0.72

-- 幅 w に収まるように単語の切れ目で折り返す
wrapText :: Float -> Float -> String -> [String]
wrapText w size s = concatMap wrapLine (lines s)
  where
    wrapLine ln = go "" (toks (dropWhile (== ' ') ln))
    toks str = case break (== ' ') str of
      ("", _) -> []
      (wd, rest) -> let (sp, rest') = span (== ' ') rest in (wd, sp) : toks rest'
    go cur [] = [cur | not (null cur)]
    go cur ((wd, sp) : ts) =
      let cand = cur ++ wd
      in if null cur || textW cand size <= w then go' cand sp ts else trimR cur : go' wd sp ts
    go' cur sp ts = if null ts then [cur] else go (cur ++ sp) ts
    trimR = reverse . dropWhile (== ' ') . reverse

-- 中心 (x, y)、直径 d の円（p5.js の circle）
circleAt :: Float -> Float -> Float -> Picture
circleAt x y d = Translate x y (disc (max 0 d / 2))

-- 直径 d、太さ wt の輪
ringAt :: Float -> Float -> Float -> Float -> Picture
ringAt x y d wt = Translate x y (ring (max 0 d / 2) wt)

-- 左上が (x, y) の塗りつぶした長方形
rectTL :: Float -> Float -> Float -> Float -> Picture
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

-- 左上が (x, y) の長方形の枠（太さ wt）
frameTL :: Float -> Float -> Float -> Float -> Float -> Picture
frameTL wt x y w h = if wt <= 1 then Line [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]
                     else thickPath wt [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y - wt / 2)]

hyp :: Float -> Float -> Float
hyp a b = sqrt (a * a + b * b)

-- 太さ wt の線分（1 以下は細い線）
lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

-- パネル（p5.js 版の枠つきの長方形）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Pictures [Color (col panelc) (rectTL x y w h), Color (col linec) (frameTL 1 x y w h)]

-- 左上の見出しと操作の説明（説明は幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (say t 30 38 22 (col ink) : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])

-- ---- 自己テストの道具
near :: Double -> Double -> Double -> Bool
near a b tol = isFin a && abs (a - b) <= tol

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

-- 右下に小さく（p5.js 版の drawSelfTest）
drawSelfTest :: Env -> [(String, Bool)] -> Picture
drawSelfTest env rs = drawSelfTestAt (envW env - 200) (envH env - 14) rs

drawSelfTestAt :: Float -> Float -> [(String, Bool)] -> Picture
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col grn else col coral)
