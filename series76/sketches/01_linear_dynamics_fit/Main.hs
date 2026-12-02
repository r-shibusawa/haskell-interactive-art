-- ============================================
-- 76-01 直線で予測する ─ ばねにつながれた台車を、モータの力 u で押した記録から x_{t+1} = A x_t + B u_t を最小二乗で推定する
-- 状態 x = (位置 p, 速度 v) の 2 個、行動 u は 1 個。わからない数は A の 4 個と B の 2 個
-- 正規方程式 (XᵀX) w = Xᵀy を、次の位置・次の速度それぞれについて解く。ノイズがなければ 3 個のデータでぴったり決まる
-- 操作：← → 使うデータの数 / ↑↓ 測定ノイズ / スペース 新しい記録 / R 最初から
-- 状態空間 x' = A x + B u と、それを使う制御（極配置）はシリーズ 20 の 10 へ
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

cartM, springK, dampC, dt1 :: Double
cartM = 1.0                                   -- ★ 本物の台車：質量
springK = 4.0                                 -- ★ ばね
dampC = 0.6                                   -- ★ 摩擦
dt1 = 0.05                                    -- ★ 刻み [秒]

nList :: [Int]
nList = [2, 3, 4, 6, 10, 20, 50, 200]         -- ★ 使うデータの数

noiseList :: [Double]
noiseList = [0, 0.001, 0.01, 0.05]            -- ★ 測定ノイズ

-- 直線のモデル x' = A x + B u
data AB = AB { mA :: [[Double]], mB :: [Double] }

-- 記録：X の行 = [p, v, u]（測った値）、Y の行 = [次の p, 次の v]
data Record = Record { rX, rY :: [[Double]], rUs, rPs :: [Double] }

data World = World
  { wN, wNoise, wSeed :: !Int
  , wRec    :: Record
  , wEst    :: Maybe AB
  , wErrByN :: [Double]                       -- データの数ごとの誤差（5 回の平均）
  , wSimT, wSimE :: [Double]                  -- 確かめ用の入力で走らせた位置（本物・推定）
  , wTest   :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "76-01 Linear dynamics fit" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \_ _ w -> pure w
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = refit (World 4 0 1 (Record [] [] [] []) Nothing [] [] [] [])

-- 確かめ用の入力（決まった形）
testU :: [Double]
testU = [ sin (i2d t * 0.11) * 1.5 + (if t > 60 then 1 else 0) | t <- [0 .. 119 :: Int] ]

-- ★ 半陰的オイラー：v' = v + dt(−k p − c v + u)/m、p' = p + dt v' → ちょうど A, B の形
trueAB :: AB
trueAB =
  let a = dt1 / cartM
  in AB [[1 - dt1 * a * springK, dt1 * (1 - a * dampC)], [negate a * springK, 1 - a * dampC]] [dt1 * a, a]

trueStep :: [Double] -> Double -> [Double]
trueStep s u =
  let v = at' s 1 0 + (dt1 / cartM) * (negate springK * at' s 0 0 - dampC * at' s 1 0 + u)
  in [at' s 0 0 + dt1 * v, v]

linStep :: AB -> [Double] -> Double -> [Double]
linStep m s u =
  let a i j = at' (at' (mA m) i []) j 0
  in [ a 0 0 * at' s 0 0 + a 0 1 * at' s 1 0 + at' (mB m) 0 0 * u
     , a 1 0 * at' s 0 0 + a 1 1 * at' s 1 0 + at' (mB m) 1 0 * u ]

-- 記録をとる：ランダムに押して n 歩。測った状態にはノイズ
makeRecord :: Int -> Int -> Double -> Record
makeRecord sd n noise = withSeed sd $ do
  p0 <- rndRange (-0.5) 0.5
  let meas q = do { e1 <- randn; e2 <- randn; pure [at' q 0 0 + noise * e1, at' q 1 0 + noise * e2] }
  m0 <- meas [p0, 0]
  (_, _, acc) <- foldlR (\(s, m, Record xs ys us ps) _ -> do
                           u <- rndRange (-2) 2
                           let s2 = trueStep s u
                           m1 <- meas s2
                           pure (s2, m1, Record ((m ++ [u]) : xs) (m1 : ys) (u : us) (at' m 0 0 : ps)))
                        ([p0, 0], m0, Record [] [] [] []) [1 .. n]
  pure (Record (reverse (rX acc)) (reverse (rY acc)) (reverse (rUs acc)) (reverse (rPs acc)))

-- 最小二乗：[p', v'] ≈ [p, v, u] W
fitAB :: Record -> Maybe AB
fitAB r
  | length (rX r) < 3 = Nothing
  | otherwise = do
      w <- lstsq (rX r) (rY r) 0
      let c j i = at' (at' w j []) i 0
      pure (AB [[c 0 0, c 1 0], [c 0 1, c 1 1]] [c 2 0, c 2 1])

paramErr :: Maybe AB -> Double
paramErr Nothing = 0 / 0
paramErr (Just m) =
  let t = trueAB
      a x i j = at' (at' (mA x) i []) j 0
  in foldl' (\e i -> foldl' (\e2 j -> maxN e2 (abs (a m i j - a t i j))) (maxN e (abs (at' (mB m) i 0 - at' (mB t) i 0))) [0, 1]) 0 [0, 1]

simRun :: ([Double] -> Double -> [Double]) -> Int -> [Double]
simRun stepFn n = 0.4 : go [0.4, 0] (take n testU)
  where go _ [] = []
        go s (u : us) = let s1 = stepFn s u
                            s2 = [clampv (at' s1 0 0) (-50) 50, clampv (at' s1 1 0) (-50) 50]
                        in at' s2 0 0 : go s2 us

refit :: World -> World
refit w =
  let noise = at' noiseList (wNoise w) 0
      rec = makeRecord (wSeed w) (at' nList (wN w) 2) noise
      est = fitAB rec
      errOf n = let es = [ e | q <- [0 .. 4], let m = fitAB (makeRecord (wSeed w * 31 + q) n noise), Just _ <- [m], let e = paramErr m ]
                in if null es then 0 / 0 else sumOf es / i2d (length es)   -- データの数と誤差（5 回の平均）
  in w { wRec = rec, wEst = est, wErrByN = map errOf nList, wSimT = simRun trueStep 120
       , wSimE = maybe [] (\m -> simRun (linStep m) 120) est }

draw :: Env -> World -> Picture
draw env w = view env
  ( [ tankBg env
    , hudTitle env "Linear prediction: fit x(t+1) = A x(t) + B u(t) to a cart's record by least squares"
        "<- -> number of data used   Up/Down measurement noise   Space new record   R start over"
    -- ---- 記録（使ったデータ）
    , plotAxes g0 "time (steps)" "record: position p (gold) and force u / 2 (aqua)" [0, i2d (max n 2)] [-1, 0, 1]
    , drawCurve g0 (rPs (wRec w)) gold 2, drawCurve g0 (map (/ 2) (rUs (wRec w))) aqua 1
    -- ---- 推定した A, B と本物
    , panelBox lx (top + 190) 600 210
    , note ("data used " ++ show n ++ " (<- ->)   measurement noise " ++ jsNum (at' noiseList (wNoise w) 0) ++ " (Up/Down)") (lx + 16) (top + 218) ink 15
    , row "true (formula)" (Just trueAB) ink (top + 248)
    , row "least squares" (wEst w) gold (top + 296)
    , note (maybe "" (\_ -> "largest error " ++ toExpN 2 (paramErr (wEst w))) (wEst w)) (lx + 16) (top + 342) dimc 13
    , note "6 unknowns, but 3 per row (next p, next v): 3 data points fix them" (lx + 16) (top + 364) dimc 13
    , note "With noise, more data gets closer to the truth (graph, lower right)" (lx + 16) (top + 386) dimc 13
    -- ---- 確かめ：同じ入力を入れて、本物と推定のモデルを走らせる
    , plotAxes g1 "time (steps)" "check: position predicted 120 steps for an unseen input" [0, 40, 80, 120] [-1, 0, 1]
    , drawCurve g1 (wSimT w) ink 3
    , drawCurve g1 (wSimE w) gold 2
    , legend (rx + 10) (top + 300) [(ink, "real cart"), (gold, "prediction with the fitted A, B")]
    , plotAxes g2 "number of data (2, 3, 4, 6, 10, 20, 50, 200)" "largest error of A, B (log10, mean of 5)" [] [-12, -8, -4, 0]
    , Color (col coral) (Pictures (polyline 2 pts : [ circleAt x y 6 | (x, y) <- pts ]))
    , Color (col gold) (lineW 2 (gX g2 (i2d (wN w)), gy g2) (gX g2 (i2d (wN w)), gy g2 + gh g2))
    -- ---- 台車の絵
    , Color (col linec) (lineW 2 (lx, cy + 22) (lx + 600, cy + 22))
    , case wEst w of
        Just _ -> drawCart (cx0 + f2 (clampv q (-1.5) 1.5) * 180) cy gold 120
        Nothing -> drawCart (cx0 + 0) cy gold 120
    , drawCart (cx0 + f2 (clampv p (-1.5) 1.5) * 180) cy ink 255
    , note "White = real, gold = fitted model (same input)" lx (cy - 34) dimc 13
    , drawSelfTest env (wTest w) ] )
  where
    n = at' nList (wN w) 2
    lx = 40
    top = 110
    g0 = G (lx + 40) (top + 20) 520 120 0 (i2d (max n 2)) (-1) 1
    rx = lx + 660
    gwid = max 260 (envW env - rx - 50)
    g1 = G rx (top + 20) gwid 230 0 120 (-1.2) 1.2
    g2 = G rx (top + 380) gwid 170 0 (i2d (length nList - 1)) (-12) 0
    pts = [ (gX g2 (i2d i), gY g2 (log10Safe e)) | (i, e) <- zip [0 :: Int ..] (wErrByN w), isFin e ]
    cy = envH env - 70
    cx0 = lx + 300
    fr = envFrame env `mod` 121
    p = at' (wSimT w) fr 0
    q = at' (wSimE w) fr 0
    -- 1 つのモデルの A と B（2 行）
    row lbl m c y = Pictures $ note lbl (lx + 16) y c 14 : case m of
      Nothing -> [note "undetermined (fewer than 3 data, or all alike)" (lx + 150) y coral 13]
      Just ab -> let a i j = at' (at' (mA ab) i []) j 0
                 in [ note ("A = [" ++ fmtN (a 0 0) 4 ++ ", " ++ fmtN (a 0 1) 4 ++ " ; " ++ fmtN (a 1 0) 4 ++ ", " ++ fmtN (a 1 1) 4 ++ "]") (lx + 150) y c 14
                    , note ("B = [" ++ fmtN (at' (mB ab) 0 0) 5 ++ " ; " ++ fmtN (at' (mB ab) 1 0) 4 ++ "]") (lx + 150) (y + 20) c 14 ]

-- 台車（ばねは左の壁 x = 60 から）
drawCart :: Float -> Float -> RGB -> Float -> Picture
drawCart x y c al = Pictures
  [ Color (colA al dimc) (Pictures [ lineW 1.5 (x0 + (x - 30 - x0) * i2f k / 8, y + (if odd k then -6 else 6)) (x0 + (x - 30 - x0) * i2f (k + 1) / 8, y + (if odd k then 6 else -6)) | k <- [0 .. 7 :: Int] ])
  , Color (colA al c) (rectTL (x - 30) (y - 16) 60 32)
  , Color (col bgc) (Pictures [circleAt (x - 16) (y + 18) 10, circleAt (x + 16) (y + 18) 10]) ]
  where x0 = 60

event :: Env -> Event -> World -> IO World
event _ ev w = case ev of
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure (refit w { wN = max 0 (wN w - 1) })
  EventKey (SpecialKey KeyRight) Down _ _ -> pure (refit w { wN = min (length nList - 1) (wN w + 1) })
  EventKey (SpecialKey KeyUp) Down _ _ -> pure (refit w { wNoise = min (length noiseList - 1) (wNoise w + 1) })
  EventKey (SpecialKey KeyDown) Down _ _ -> pure (refit w { wNoise = max 0 (wNoise w - 1) })
  EventKey (SpecialKey KeySpace) Down _ _ -> pure (refit w { wSeed = wSeed w + 1 })
  EventKey (Char c) Down _ _
    | c == 'r' || c == 'R' -> pure (refit w { wN = 4, wNoise = 0, wSeed = 1 })
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. ノイズ 0 でデータ 3 個にすると、A, B は本物と一致する？ 2 個だと？
-- 2. ノイズ 0.05 で、データ 10 個と 200 個の予測（右上）をくらべよう
-- 3. 押す力 u をいつも 0 にすると（makeRecord の u）、B は決まる？ なぜ？
-- 4. springK を変えると、本物の A はどう変わる？ それでも最小二乗は当たる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let s = [0.3, -0.7]
      u = 1.3
      a = trueStep s u
      b = linStep trueAB s u
      m10 = fitAB (makeRecord 9 10 0)
      m3 = fitAB (makeRecord 9 3 0)
      mn = fitAB (makeRecord 9 200 0.01)
      w = lstsq [[1, 0], [0, 1], [1, 1]] [[1], [2], [3]] 0
      wv i = maybe (0 / 0) (\ww -> at' (at' ww i []) 0 (0 / 0)) w
  in [ ("本物の台車の 1 歩 = A x + B u（式から作った A, B、1e-12）", near (at' a 0 0) (at' b 0 0) 1e-12 && near (at' a 1 0) (at' b 1 0) 1e-12)
     , ("ノイズなし・データ 10 個：最小二乗が A, B をぴったり当てる（1e-9）", maybe False (const (paramErr m10 < 1e-9)) m10)
     , ("ノイズなし・データ 3 個でも当たる（未知数は 1 行あたり 3 個）", maybe False (const (paramErr m3 < 1e-6)) m3)
     , ("データ 2 個では決まらない（null を返す）", maybe True (const False) (fitAB (makeRecord 9 2 0)))
     , ("ノイズありでは、ぴったりにはならない（誤差 > 1e-6）", maybe False (const (paramErr mn > 1e-6)) mn)
     , ("最小二乗の道具：y = x1 + 2 x2 を当てる", near (wv 0) 1 1e-12 && near (wv 1) 2 1e-12) ]

-- ==================================================
-- ここから下は「世界モデルの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（夢の水槽：深い青緑の水、うすい水色の文字、さんご色と金色）
type RGB = (Float, Float, Float)

bgc, ink, gold, coral, aqua, mint, lilac, rose, dimc, panelc, linec, gridc, redc :: RGB
bgc = (8, 44, 54)                             -- 背景（深い青緑）
ink = (226, 246, 244)                         -- 文字（うすい水色がかった白）
gold = (255, 204, 80)
coral = (255, 120, 100)
aqua = (110, 220, 226)
mint = (140, 232, 172)
lilac = (190, 172, 250)
rose = (250, 150, 190)
dimc = (130, 178, 184)
panelc = (12, 62, 74)
linec = (44, 104, 116)
gridc = (20, 70, 82)
redc = (255, 90, 90)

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

-- いちばん小さい値の番号（同点なら小さい番号。p5.js 版の argMin）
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

rndRange :: Double -> Double -> R Double      -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd

rndInt :: Int -> R Int                        -- 0〜n−1 の整数
rndInt n = fmap (\u -> floorI (u * i2d n)) rnd

-- 標準正規分布（ボックス-ミュラー、u = 1 − rnd() なので log(0) にならない）
randn :: R Double
randn = do
  u0 <- rnd
  v <- rnd
  let u = 1 - u0
  pure (sqrt (-2 * log u) * cos (2 * pi * v))

-- 0〜n−1 から b 個（重なりあり）
randBatch :: Int -> Int -> R [Int]
randBatch n b = replicateR b (rndInt n)

-- n 回くり返して結果を順に集める（1 回ずつ状態を進める）
replicateR :: Int -> R a -> R [a]
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

-- 乱数を使う左たたみ込み（JavaScript の for で状態を書きかえていく計算）
foldlR :: (b -> a -> R b) -> b -> [a] -> R b
foldlR f = go
  where go !acc [] = pure acc
        go !acc (x : xs) = f acc x >>= \a -> go a xs

-- ---- 最小二乗：連立 1 次方程式（ガウスの消去法、ピボット選択つき）と正規方程式
-- A は n × n（リストのリスト）。解けなければ Nothing
solveLin :: [[Double]] -> [Double] -> Maybe [Double]
solveLin a y = fmap fin (foldl' stepC (Just (zipWith (\r v -> r ++ [v]) a y)) [0 .. n - 1])
  where
    n = length y
    stepC Nothing _ = Nothing
    stepC (Just m) c =
      let colc r = abs (at' (at' m r []) c 0)
          p = foldl' (\pb r -> if colc r > colc pb then r else pb) c [c + 1 .. n - 1]
      in if colc p < 1e-12 then Nothing else
           let rc = at' m p []
               rp = at' m c []
               m1 = [ if r == c then rc else if r == p then rp else row | (r, row) <- zip [0 ..] m ]
               piv = at' rc c 0
               elim r row = if r == c then row else
                 let f = at' row c 0 / piv
                 in [ if k < c then v else v - f * at' rc k 0 | (k, v) <- zip [0 ..] row ]
           in Just [ elim r row | (r, row) <- zip [0 ..] m1 ]
    fin m = [ at' row n 0 / at' row i 0 | (i, row) <- zip [0 ..] m ]

-- ★ Y ≈ X W を最小にする W（X の行 = 1 つのデータ）。W !! j !! i：出力 i への入力 j の係数
lstsq :: [[Double]] -> [[Double]] -> Double -> Maybe [[Double]]
lstsq xs ys ridge =
  let d = length (headOr [] xs)
      m = length (headOr [] ys)
      a = [ [ foldl' (\s x -> s + at' x i 0 * at' x j 0) (if i == j then ridge else 0) xs | j <- [0 .. d - 1] ] | i <- [0 .. d - 1] ]
      bOf o = [ foldl' (\s (x, y) -> s + at' x i 0 * at' y o 0) 0 (zip xs ys) | i <- [0 .. d - 1] ]
      ws = mapM (\o -> solveLin a (bOf o)) [0 .. m - 1]
  in fmap (\w -> [ [ at' wo j 0 | wo <- w ] | j <- [0 .. d - 1] ]) ws

-- o_i = Σ_j W[j][i] x_j
linApply :: [[Double]] -> [Double] -> [Double]
linApply w x =
  let m = length (headOr [] w)
  in [ foldl' (\s (wj, xj) -> s + at' wj i 0 * xj) 0 (zip w x) | i <- [0 .. m - 1] ]

-- ---- グラフの道具：G { 左上 x y, 幅 w, 高さ h, x の範囲 x0〜x1, y の範囲 y0〜y1 }
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX :: G -> Double -> Float
gX g v = gx g + f2 (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g

gY :: G -> Double -> Float
gY g v = gy g + gh g - f2 (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

-- 枠と目盛り（目盛りの数は有効数字 4 桁）、x 軸と y 軸の名前
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures
  [ Color (col linec) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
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

-- 凡例：items = [(色, 名前)]
legend :: Float -> Float -> [(RGB, String)] -> Picture
legend x y items = Pictures [ Pictures [ Color (col c) (rectTL x (yy - 5) 16 10), sayLM s (x + 22) yy 14 (col ink) ] | (k, (c, s)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]

-- 矢印（太さ wt、先の大きさ hs）
arrowLine :: Float -> Float -> Float -> Float -> Float -> Float -> Picture
arrowLine wt x1 y1 x2 y2 hs =
  let l0 = hyp (x2 - x1) (y2 - y1)
      l = if l0 == 0 || isNaN l0 then 1 else l0
      ux = (x2 - x1) / l
      uy = (y2 - y1) / l
  in Pictures [ lineW wt (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
              , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ]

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

-- 水槽の背景（上が少し明るい水と、40 ピクセルの格子）
tankBg :: Env -> Picture
tankBg env =
  let w = envW env
      h = envH env
      (r0, g0, b0) = bgc
      bands = [ Color (col (r0 + 10 * (1 - t), g0 + 22 * (1 - t), b0 + 22 * (1 - t))) (rectTL 0 y w 24)
              | k <- [0 .. ceiling (h / 24) :: Int], let y = i2f k * 24, let t = y / max 1 h ]
      grid = [ Line [(x, 0), (x, h)] | k <- [0 .. floor (w / 40) :: Int], let x = i2f k * 40 ]
          ++ [ Line [(0, y), (w, y)] | k <- [0 .. floor (h / 40) :: Int], let y = i2f k * 40 ]
  in Pictures (bands ++ [Color (col gridc) (Pictures grid)])

-- 画面の文字は ASCII だけ（∞ や − などは近い ASCII に直す）
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '∞' -> "inf"; '−' -> "-"; '×' -> "x"; '≈' -> "~"; '≤' -> "<="; '≥' -> ">="; '→' -> "->"; '←' -> "<-"
          '·' -> "."; '…' -> "..."; '✓' -> "OK"; '✗' -> "x"; 'π' -> "pi"; 'α' -> "alpha"; 'β' -> "b"; 'θ' -> "theta"
          'ω' -> "omega"; 'τ' -> "tau"; 'Δ' -> "d"; '°' -> " deg"; '²' -> "^2"; '³' -> "^3"; 'μ' -> "mu"; '±' -> "+-"
          'σ' -> "s"; 'φ' -> "phi"; 'ψ' -> "psi"; 'ε' -> "eps"; 'γ' -> "gamma"; 'λ' -> "lambda"; 'η' -> "eta"
          'Σ' -> "sum "; '√' -> "sqrt"; '≠' -> "!="; '↑' -> "^"; '↓' -> "v"; '≪' -> "<<"; 'Î' -> "I^"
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

-- パネル（p5.js 版の角の丸い長方形）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Color (col panelc) (rectTL x y w h)

-- 左上の見出しと操作の説明（説明は幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (say t 30 38 22 (col ink) : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])

-- 点線の折れ線（太さ wt、線 on、すき間 off ピクセル）
dashPath :: Float -> Float -> Float -> [(Float, Float)] -> Picture
dashPath wt on off pts = Pictures (go 0 (zip pts (drop 1 pts)))
  where
    per = on + off
    go _ [] = []
    go ph (((x1, y1), (x2, y2)) : rest) =
      let l = hyp (x2 - x1) (y2 - y1)
          pieces = [ lineW wt (lerpP a) (lerpP b)
                   | k <- [0 .. ceiling ((l + ph) / per) :: Int]
                   , let s0 = i2f k * per - ph
                   , let a = max 0 s0
                   , let b = min l (s0 + on)
                   , b > a ]
          lerpP s = if l <= 0 then (x1, y1) else (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)
          ph' = let q = ph + l in q - per * i2f (floor (q / per) :: Int)
      in pieces ++ go ph' rest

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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col mint else col redc)
