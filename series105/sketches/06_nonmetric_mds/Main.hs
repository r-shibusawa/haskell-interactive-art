-- ============================================
-- 06 順番だけで地図を ─ 「A と B のちがい 3.2」という数は信じず、「A と B は C と D より近い」という順番だけを使う（非計量の多次元尺度構成法）。
-- くり返し：① いまの地図の距離を、ちがいの小さい順に並べて「下がらない階段」にならす（単調回帰）② 地図の点を、階段の高さに近づくように動かす（計算で決まる置きかえ。刻みの大きさを選ぶ必要がない）
-- ずれの大きさ = ストレス √(Σ(距離 − 階段)² / Σ距離²)。この 2 つの手順では、ストレスは決してふえない（自己テストで確かめる）。
-- 1 ゆるい目もり　2 そのままの目もり　3 急な目もり　スペース でたらめな配置からやり直す　↑↓ 誤差　C 数をそのまま使う方法とくらべる　A 自動　R 最初から　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sort, sortBy)
import Data.Maybe (fromMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

powers :: [Double]                            -- ★ 評価の目もりのゆがみ：ちがい = 距離の何乗か
powers = [0.4, 1, 3]

rate06 :: Double                              -- 1 秒に進めるくり返しの回数
rate06 = 9

pairs :: U.Vector (Int, Int)                  -- 12 個のカップの、すべての組（66 組）
pairs = U.fromList [ (i, j) | i <- [0 .. 11], j <- [0 .. i - 1] ]

data Dis = Dis { dV :: !Vec, dOrd :: !(U.Vector Int) }   -- ちがいの度合いと、その小さい順の番号

makeDis :: Int -> Double -> Int -> Dis        -- p：目もりの番号、sd：誤差、seed：種
makeDis p sd seed = Dis d (U.fromList (sortBy (\a b -> compare (ix d a) (ix d b) <> compare a b) [0 .. U.length d - 1]))
  where d = U.zipWith (\r z -> max 0.05 (r + sd * z) ** at' powers p 1) (pairDist cupPlaces) (withSeed seed (randnV 66))

randomPlace :: Int -> Pts
randomPlace seed = centred (withSeed seed (fmap (\z -> U.generate 12 (\i -> (1.3 * ix z (2 * i), 1.3 * ix z (2 * i + 1)))) (randnV 24)))

-- 単調回帰（PAV 法）：となりと逆転していたら、平均でならす。積んだ山は (高さ, 個数)
isotonic :: Vec -> Vec
isotonic y = U.fromList (concat [ replicate n v | (v, n) <- reverse (U.foldl' push [] y) ])
  where
    push st q = settle ((q, 1) : st)
    settle st = case st of
      ((b, n) : (a, m) : rest) | a > b -> settle (((a * i2d m + b * i2d n) / i2d (m + n), m + n) : rest)
      _ -> st

pairDist :: Pts -> Vec
pairDist x = U.map (\(i, j) -> let { (a, b) = pt x i; (c, d) = pt x j } in hypot (a - c) (b - d)) pairs

data Stress = Stress { sS :: !Double, sD, sH :: !Vec }   -- ストレス、地図の距離、階段の高さ（組の番号順）

stress1 :: Dis -> Pts -> Stress
stress1 a x = Stress (sqrt (U.foldl' (+) 0 (U.zipWith (\v h -> sq (v - h)) d dh) / dotV d d)) d dh
  where
    d = pairDist x
    dh = U.replicate 66 0 U.// zip (U.toList (dOrd a)) (U.toList (isotonic (U.map (ix d) (dOrd a))))

-- 点を動かす：X'ᵢ = (1/n) Σⱼ (階段/距離)·(Xᵢ − Xⱼ)。大きさは毎回そろえる（ストレスは大きさによらない）
moveOnce :: Dis -> Pts -> Pts
moveOnce a x = U.map (\(u, v) -> (u * s, v * s)) y
  where
    st = stress1 a x
    y = U.accum (\(p, q) (u, v) -> (p + u, q + v)) (U.replicate 12 (0, 0)) (concat
      [ [(i, (u, v)), (j, (negate u, negate v))]
      | (k, (i, j)) <- zip [0 ..] (U.toList pairs), let r = ix (sH st) k / max 1e-9 (ix (sD st) k), let (p, q) = pt x i, let (c, d) = pt x j, let u = r * (p - c) / 12, let v = r * (q - d) / 12 ])
    s = sqrt (24 / max 1e-12 (U.foldl' (\t (u, v) -> t + u * u + v * v) 0 y))

times :: Int -> (a -> a) -> a -> a
times n f x = if n <= 0 then x else let !y = f x in times (n - 1) f y

classicOf :: Dis -> Lap                       -- くらべる相手：数をそのまま距離とみなす古典的 MDS（本当の配置に重ねたもの）
classicOf a = procrustes True (mdP (classicalMds d)) cupPlaces
  where d = mat 12 12 (\i j -> if i == j then 0 else let { p = max i j; q = min i j } in ix (dV a) (p * (p - 1) `div` 2 + q))

data World = World
  { wPow :: !Int, wNoise :: !Double, wStart :: !Int
  , wDis :: !Dis, wClassic :: !Lap
  , wX :: !Pts, wTrail :: [Pts], wStrs :: [Double]    -- いまの地図、通った跡（新しい順、40 個まで）、ストレスの記録（新しい順）
  , wAcc, wHold :: !Double, wBest :: !(Maybe Double)  -- wHold > 0：止まってからの秒数
  , wShowC, wAuto :: !Bool, wShown :: !Pts }

start06 :: World
start06 = newData (World 2 0 1 (Dis U.empty U.empty) (Lap U.empty 0) U.empty [] [] 0 0 Nothing False True U.empty)

newData :: World -> World
newData w = begin w { wDis = a, wClassic = classicOf a, wBest = Nothing }
  where a = makeDis (wPow w) (wNoise w) 600

begin :: World -> World                       -- でたらめな配置から
begin w = w { wX = x, wShown = x, wTrail = [x], wStrs = [sS (stress1 (wDis w) x)], wHold = 0, wAcc = 0 }
  where x = randomPlace (3000 + wStart w)

main :: IO ()
main = runSketch (sketch "105-06 Non-metric MDS" start06)
  { skBack  = col paperC
  , skStart = \_ -> printSelfTest selfTest >> pure start06
  , skStep  = \_ dt w -> pure (step (secs dt) w)
  , skDraw  = draw
  , skEvent = event }

tick :: World -> World                        -- くり返し 1 回ぶん
tick w
  | n < 260 && not (n > 12 && at' (wStrs w) 8 0 - headOr 0 (wStrs w) < 1e-5) = s `seq` w { wX = x, wStrs = s : wStrs w, wTrail = take 40 (x : wTrail w) }
  | otherwise = w { wHold = wHold w + 1 / rate06 }
  where
    n = length (wStrs w)
    x = moveOnce (wDis w) (wX w)
    s = sS (stress1 (wDis w) x)

step :: Double -> World -> World
step dt w0 = w { wShown = U.imap (\i (a, b) -> let (p, q) = goal i in (a + (p - a) * k, b + (q - b) * k)) (wShown w) }
  where
    k = follow 10 dt
    a0 = wAcc w0 + dt * rate06
    n = floorI a0
    w1 = times n tick w0 { wAcc = a0 - i2d n }
    sNow = headOr 1 (wStrs w1)
    w2 = if wHold w1 > 0 && maybe True (\b -> sNow < b - 1e-9) (wBest w1) then w1 { wBest = Just sNow } else w1
    w | wAuto w2 && wHold w2 > 5 = let v = w2 { wStart = wStart w2 + 1 } in if wStart w2 `mod` 3 == 0 then newData v { wPow = (wPow w2 + 1) `mod` 3 } else begin v
      | otherwise = w2
    fit = lapP (fitOf w)
    u = blend w
    goal i = let { (a, b) = pt (wX w) i; (c, d) = pt fit i } in (a * (1 - u) + c * u, b * (1 - u) + d * u)

fitOf :: World -> Lap
fitOf w = procrustes True (wX w) cupPlaces

blend :: World -> Double                      -- 止まったら、本当の配置に重なる向きへ動かす
blend w = if wHold w > 0 then easeIO (wHold w / 1.2) else 0

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "A map from order alone: monotone regression and stress"
      ("1-3: rating scale (distance to the power " ++ tickN (at' powers (wPow w) 1) ++ ")   space: start again   up/down: error (" ++ fmtN (wNoise w) 1 ++ ")   C: use the numbers as they are " ++ onOff (wShowC w) ++ "   A: auto " ++ onOff (wAuto w) ++ "   R: restart   S: save")
  , txt 15 inkC x0 (y0 - 12) (if done then "it stopped: laid on the true layout (pale cups)" else "points move little by little: round " ++ show (length (wStrs w) - 1))
  , sheetBox x0 y0 wd ht
  , if done then Pictures [ Pictures [Color (colA (170 * d2f u) badC) (lineW 2 p (place (pt (wShown w) i))), drawCupA (0.28 * u) i (fst p) (snd p) 48] | i <- [0 .. 11], let p = place (pt cupPlaces i) ]
    else Color (colA 110 ochreC) (Pictures [ polyline 2 [ inside (place (pt x i)) | x <- wTrail w ] | i <- [0 .. 11] ])
  , if wShowC w then Pictures [ Color (col slateC) (Pictures [dashLine 1.5 p (place (pt cupPlaces i)), circleAt (fst p) (snd p) 10]) | i <- [0 .. 11], let p = place (pt (lapP (wClassic w)) i) ] else Blank
  , Pictures [ drawCup i x y 52 | i <- [0 .. 11], let (x, y) = place (pt (wShown w) i) ]
  , txt 14 inkC (x0 + 14) (y0 + ht - 34) ("gap to the true layout: order only " ++ fmtN (100 * lapRms (fitOf w)) 1 ++ " %")
  , txt 14 slateC (x0 + 14) (y0 + ht - 14) ("numbers as they are: " ++ fmtN (100 * lapRms (wClassic w)) 1 ++ " %" ++ (if wShowC w then " (blue dots)" else " (C to show)"))
  , drawShepard w (x0 + wd + 90) 130 (envW env - wd - 170) (ht * 0.52)
  , drawStress w (x0 + wd + 90) (130 + ht * 0.52 + 92) (envW env - wd - 170) (ht * 0.48 - 92)
  , footNote env "Synthetic differences = planted distances to a power (+ error). It can get stuck, so try many starts"
  , drawSelfTest env selfTest ]
  where
    done = wHold w > 0
    u = blend w
    (x0, y0) = (40, 130)
    wd = min 600 (envW env - 560)
    ht = envH env - 210
    k = min wd ht / 5.4
    inside (a, b) = (max x0 (min (x0 + wd) a), max y0 (min (y0 + ht) b))
    place (a, b) = (x0 + wd / 2 + d2f a * k, y0 + ht / 2 - d2f b * k)

-- 横：評価された「ちがい」、縦：地図の距離。階段 = 単調回帰
drawShepard :: World -> Float -> Float -> Float -> Float -> Picture
drawShepard w x y wd h = Pictures
  [ plotAxes g "distance on the map (up) and the staircase" "rated difference" [0, md / 2, md] []
  , Color (colA 110 badC) (Pictures [ Line [(px k, gY g (ix (sD q) k)), (px k, gY g (ix (sH q) k))] | k <- [0 .. 65] ])
  , Pictures [ dotAt g (colA 190 plumC) 7 (ix d k) (ix (sD q) k) | k <- [0 .. 65] ]
  , Color (col mossC) (polyline 3 [ (px k, gY g (ix (sH q) k)) | k <- U.toList (dOrd (wDis w)) ]) ]
  where
    q = stress1 (wDis w) (wX w)
    d = dV (wDis w)
    md = U.maximum d
    g = G x y wd h 0 (md * 1.04) 0 (U.maximum (sD q) * 1.08)
    px k = gX g (ix d k)

drawStress :: World -> Float -> Float -> Float -> Float -> Picture
drawStress w x y wd h = Pictures
  [ plotAxes g ("stress " ++ fmtN (headOr 0 (wStrs w)) 3 ++ maybe "" (\b -> " (smallest so far " ++ fmtN b 3 ++ ")") (wBest w)) "rounds" [0, gx1 g / 2, gx1 g] [0, 0.2, 0.4]
  , curveXY g plumC 3 [ (i2d (n - 1 - i), v) | (i, v) <- zip [0 ..] (wStrs w) ] ]
  where
    n = length (wStrs w)
    g = G x y wd h 0 (i2d (max 40 n)) 0 0.45

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just (KC c) | c `elem` "123" -> pure (newData w { wPow = fromEnum c - fromEnum '1' })
  Just (KC ' ') -> pure (begin w { wStart = wStart w + 1 })
  Just KU -> pure (newData w { wNoise = min 1 (round1 (wNoise w + 0.1)) })
  Just KD -> pure (newData w { wNoise = max 0 (round1 (wNoise w - 0.1)) })
  Just (KC 'c') -> pure w { wShowC = not (wShowC w) }
  Just (KC 'a') -> pure w { wAuto = not (wAuto w), wHold = min 1 (wHold w) }
  Just (KC 'r') -> pure start06
  Just (KC 's') -> saveSvg "nonmetric_mds" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 1・2・3 で目もりを変えても、「順番だけ」の地図はほとんど同じ。C を押して、青い点（数をそのまま使う方法）とくらべよう
-- 2. スペースをくり返し押そう。いつも同じストレスで止まる？ 大きいまま止まるときの地図は？
-- 3. ↑ で誤差をふやすと、階段はどんな形になる？
-- 4. ★ powers の 3 を 6 にしても、順番は同じ。順番だけの地図は変わる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("単調回帰の答えは下がらず、合計はもとと同じ", U.length h == 40 && and (U.toList (U.zipWith (\p q -> q >= p - 1e-12) h (U.drop 1 h))) && near (U.sum h) (U.sum y) 1e-9 && U.or (U.zipWith (>) y (U.drop 1 y)))
  , ("もう一度かけても変わらない。はじめから下がらない列も変わらない", U.and (U.zipWith (\p q -> near p q 1e-12) (isotonic h) h) && isotonic (U.fromList [1, 2, 2, 5]) == U.fromList [1, 2, 2, 5])
  , ("ほかの「下がらない列」40 通りのどれよりも、もとの数に近い", all (\z -> sse z >= sse h - 1e-9) others)
  , ("ストレスは 80 回のくり返しで 1 度もふえない（" ++ fmtN s0 2 ++ " → " ++ fmtN s80 3 ++ "）", and (zipWith (\p q -> q <= p + 1e-10) strs (drop 1 strs)) && s80 < 0.7 * s0)
  , ("目もりを 0.4 乗・1 乗・3 乗にしても順番は同じなので、地図もまったく同じ", all (\c -> Just (dOrd c) == fmap dOrd (at' (map Just cs) 0 Nothing)) cs && all (\s -> U.and (U.zipWith (\(a, b) (c, d) -> near a c 1e-9 && near b d 1e-9) s sol0)) sols)
  , ("急な目もりでは、順番だけの地図（ずれ " ++ fmtN (100 * r) 1 ++ " %）が、数をそのまま使う方法（" ++ fmtN (100 * rc) 1 ++ " %）の半分より正確", r < 0.5 * rc && sS (stress1 c2 sol2) < 0.02) ]
  where
    y = U.imap (\i z -> 0.05 * i2d i + z) (withSeed 66 (randnV 40))
    h = isotonic y
    sse a = U.foldl' (+) 0 (U.zipWith (\p q -> sq (p - q)) a y)
    others = withSeed 67 (mapR (\_ -> fmap (\z -> U.fromList (sort (U.toList (U.zipWith (\v e -> v + 0.2 * e) h z)))) (randnV 40)) [1 .. 40 :: Int])
    a3 = makeDis 2 0.3 600
    strs = map (sS . stress1 a3) (take 81 (iterate (moveOnce a3) (randomPlace 3001)))
    s0 = headOr 0 strs
    s80 = lastOr 0 strs
    cs = [ makeDis p 0 600 | p <- [0, 1, 2] ]
    solve c = times 120 (moveOnce c) (snd (foldl' (\b q -> if fst q < fst b then q else b) (1 / 0, U.empty) [ (sS (stress1 c x), x) | t <- [0 .. 7], let x = times 60 (moveOnce c) (randomPlace (3001 + t)) ]))
    sols = map solve cs
    sol0 = headOr U.empty sols
    sol2 = lastOr U.empty sols
    c2 = makeDis 2 0 600
    r = lapRms (procrustes True sol2 cupPlaces)
    rc = lapRms (classicOf c2)

-- ==================================================
-- ここから下は「感性データの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（植物標本：生成りの台紙、深い苔の緑、黄土、梅紫）
type Vec = U.Vector Double                    -- 数の列

type Mat = V.Vector Vec                       -- 数の表（行のならび）

type P2 = (Double, Double)                    -- 平面の点（負荷量なら、軸 1 と軸 2 の目もり）

type Pts = U.Vector P2                        -- 点の列

type RGB = (Float, Float, Float)

paperC :: RGB
paperC = (246, 240, 224)                      -- 台紙

sheetC :: RGB
sheetC = (253, 250, 241)                      -- 標本カード

ruleC :: RGB
ruleC = (208, 198, 172)                       -- けい線

inkC :: RGB
inkC = (40, 48, 38)                           -- 文字

dimC :: RGB
dimC = (104, 106, 88)                         -- うすい文字

mossC :: RGB
mossC = (58, 94, 62)

ochreC :: RGB
ochreC = (190, 128, 34)

plumC :: RGB
plumC = (128, 54, 94)

slateC :: RGB
slateC = (70, 108, 128)

badC :: RGB
badC = (196, 50, 40)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

mixCol :: RGB -> RGB -> Double -> RGB         -- a から b へ t だけ混ぜる
mixCol (a, b, c) (x, y, z) t = (m a x, m b y, m c z)
  where m p q = p + (q - p) * d2f t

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

round1 :: Double -> Double                    -- 小数 1 桁に丸める
round1 v = i2d (jsRound (v * 10)) / 10

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

sq :: Double -> Double
sq v = v * v

sum' :: [Double] -> Double                    -- 前から順に足す
sum' = foldl' (+) 0

meanV :: Vec -> Double
meanV v = if U.null v then 0 else U.sum v / i2d (U.length v)

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

-- 配列の i 番目（なければ 0）
ix :: Vec -> Int -> Double
ix v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

ixM :: Mat -> Int -> Int -> Double            -- 表の i 行 j 列
ixM m i j = maybe 0 (`ix` j) (m V.!? i)

pt :: Pts -> Int -> P2                        -- 点の列の i 番目
pt p i = fromMaybe (0, 0) (p U.!? i)

mat :: Int -> Int -> (Int -> Int -> Double) -> Mat   -- nr 行 nc 列の表をつくる
mat nr nc f = V.generate nr (\i -> U.generate nc (f i))

flatM :: Mat -> Vec                           -- 表の中身を 1 列に
flatM = U.concat . V.toList

near :: Double -> Double -> Double -> Bool    -- a と b の差が tol 以内
near a b tol = isFin a && abs (a - b) <= tol

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

lastOr :: a -> [a] -> a
lastOr d xs = if null xs then d else last xs

-- リストの要素を全部、今すぐ計算する
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs

-- 数を書く（小数 d 桁。"−0.00" は "0.00" に）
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

-- 目もりの数字（有効数字 3 桁、小数 2 桁まで。うしろの 0 は書かない）
tickN :: Double -> String
tickN v = if '.' `elem` s then dropEnd (== '.') (dropEnd (== '0') s) else s
  where s = fmtN (roundPrec 3 v) 2
        dropEnd p = reverse . dropWhile p . reverse

secs :: Float -> Double                       -- 1 フレームの長さ（長すぎるときは 0.05 秒で切る）
secs dt = clampv (realToFrac dt) 0 0.05

easeIO :: Double -> Double                    -- なめらかな 0 → 1
easeIO v = t * t * (3 - 2 * t)
  where t = clampv v 0 1

-- 目標へ近づく割合（1 秒あたり k の速さ。フレームの長さによらない）
follow :: Double -> Double -> Double
follow k dt = 1 - exp (negate dt * k)

onOff :: Bool -> String
onOff b = if b then "on" else "off"

-- ---- 種つきの乱数（mulberry32。同じ種なら毎回同じ列 → 同じ結果をくり返せる。p5.js 版と同じ列）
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

randnV :: Int -> R Vec                        -- 標準正規乱数を n 個
randnV n = R (\s -> (U.generate n (gaussAt s), s + 2 * fromIntegral n * rngStep))

mapR :: (a -> R b) -> [a] -> R [b]            -- 前から順に引いて、結果を集める
mapR f = go []
  where go acc xs = case xs of
          [] -> pure (reverse acc)
          (x : rest) -> f x >>= \y -> y `seq` go (y : acc) rest

-- ---- 統計の小さな道具
dotV :: Vec -> Vec -> Double
dotV a b = U.foldl' (+) 0 (U.zipWith (*) a b)

-- ---- 線形代数の小さな道具
data Eig = Eig { eVals :: !Vec, eVecs :: !Mat }   -- 固有値（大きい順）と固有ベクトル（k 行目が k 番目）

-- 対称行列の固有値と固有ベクトル（ヤコビ法：対角の外を 1 つずつ 0 にする回転をくり返す）
eigSym :: Mat -> Eig
eigSym m0 = Eig (U.fromList [ ix fa (j * n + j) | j <- ord ]) (V.fromList (forceList [ signed (U.generate n (\i -> ix fv (i * n + j))) | j <- ord ]))
  where
    n = V.length m0
    ord = sortBy (\i j -> compare (ix fa (j * n + j)) (ix fa (i * n + i)) <> compare i j) [0 .. n - 1]
    -- 向きの約束：絶対値が最大の成分を + に
    signed u = let b = foldl' (\k i -> if abs (ix u i) > abs (ix u k) + 1e-9 then i else k) 0 [1 .. n - 1]
               in if ix u b < 0 then U.map negate u else u
    (fa, fv) = runST $ do
      a <- U.thaw (flatM m0)
      v <- U.thaw (U.generate (n * n) (\k -> if k `quot` n == k `rem` n then 1 else 0))
      sweep a v (0 :: Int)
      (,) <$> U.unsafeFreeze a <*> U.unsafeFreeze v
    sweep a v s = when (s < 60) $ do
      now <- U.freeze a
      let dia = sum' [ sq (ix now (i * n + i)) | i <- [0 .. n - 1] ]
          off = sum' [ sq (ix now (i * n + j)) | i <- [1 .. n - 1], j <- [0 .. i - 1] ]
      when (off > 1e-26 * (dia + 1e-300)) $ do
        forM_ [0 .. n - 2] $ \p -> forM_ [p + 1 .. n - 1] $ \q -> turn a v p q
        sweep a v (s + 1)
    turn a v p q = do
      apq <- M.unsafeRead a (p * n + q)
      when (apq /= 0) $ do
        app <- M.unsafeRead a (p * n + p)
        aqq <- M.unsafeRead a (q * n + q)
        let th = (aqq - app) / (2 * apq)
            t = (if th >= 0 then 1 else -1) / (abs th + sqrt (th * th + 1))
            c = 1 / sqrt (t * t + 1)
            s = t * c
        spin a c s p q n                      -- 列 p と列 q
        spin a c s (p * n) (q * n) 1          -- 行 p と行 q
        spin v c s p q n
    -- i から step おきの n 個と、j から step おきの n 個を、角度 (c, s) で混ぜる
    spin :: M.MVector s Double -> Double -> Double -> Int -> Int -> Int -> ST s ()
    spin m !c !s i j step = go 0
      where go !k = when (k < n) $ do
              x <- M.unsafeRead m (i + k * step)
              y <- M.unsafeRead m (j + k * step)
              M.unsafeWrite m (i + k * step) (c * x - s * y)
              M.unsafeWrite m (j + k * step) (s * x + c * y)
              go (k + 1)

-- ---- 合成の評価データ：12 個のカップ × 10 組のことば × 30 人（この教材で決めた模型。人についての事実ではない）
data Cup = Cup { cForm, cColr, cMat :: !Int } deriving Eq   -- 形 0 丸い・1 まっすぐ・2 角ばった、色 0 淡い・1 深い、素材 0 土もの・1 ガラス

cupOf :: Int -> Cup                           -- カップの番号 0〜11 → 形・色・素材
cupOf o = Cup (o `div` 4) ((o `div` 2) `mod` 2) (o `mod` 2)

-- 植えた答え：12 個のカップの (温かみ, はなやかさ)。それぞれ平均 0・分散 1、たがいに無相関
cupTruth :: Pts
cupTruth = U.generate 12 one
  where
    one o = let Cup f c m = cupOf o
            in ((at' [1, 0, -1] f 0 + 0.8 * at' [1, -1] m 0) / sqrt (2 / 3 + 0.64), (at' [0.5, -1, 0.5] f 0 + at' [-1, 1] c 0) / sqrt (0.5 + 1))

-- ---- 因子分析：主因子法（共通性の推定 → 固有ベクトル → 共通性…をくり返す）と、バリマックス回転。軸は 2 本
top2 :: Eig -> Pts                            -- 固有ベクトル × √固有値（大きいほうから 2 つ）
top2 e = U.generate (U.length (eVals e)) (\i -> (one 0 i, one 1 i))
  where one c i = ixM (eVecs e) c i * sqrt (max 0 (ix (eVals e) c))

-- ---- 地図づくり（多次元尺度構成法）の道具
doubleCentre :: Mat -> Mat                    -- −1/2 × 2 乗した距離から、行の平均・列の平均を引き、全体の平均を足す
doubleCentre d = mat n n (\i j -> ixM s i j - ix m i - ix m j + g)
  where
    n = V.length d
    s = V.map (U.map (\v -> negate v * v / 2)) d
    m = U.convert (V.map meanV s)
    g = meanV m

data Mds = Mds { mdB :: !Mat, mdVals :: !Vec, mdP :: !Pts }

classicalMds :: Mat -> Mds                    -- 古典的 MDS：二重中心化 → 固有ベクトル × √固有値
classicalMds d = Mds b (eVals e) (top2 e)
  where b = doubleCentre d
        e = eigSym b

meanP :: Pts -> P2
meanP p = (meanV (U.map fst p), meanV (U.map snd p))

centred :: Pts -> Pts
centred p = let (mx, my) = meanP p in U.map (\(a, b) -> (a - mx, b - my)) p

data Lap = Lap { lapP :: !Pts, lapRms :: !Double }   -- 重ねた点と、ずれの大きさ ÷ お手本の広がり

procrustes :: Bool -> Pts -> Pts -> Lap       -- p を回転・裏返し（useScale なら拡大も）で t0 に重ねる
procrustes useScale p t0 = snd (if fst b < fst a then b else a)
  where
    a = try' 1
    b = try' (-1)
    c0 = centred p
    t = centred t0
    (mx, my) = meanP t0
    size = U.foldl' (\s (u, v) -> s + (u * u + v * v)) 0
    ssa = size c0
    try' f = (e, Lap (U.map (\(u, v) -> (u + mx, v + my)) q) (sqrt (e / size t)))
      where
        fp = U.map (\(u, v) -> (u, f * v)) c0
        c = U.foldl' (+) 0 (U.zipWith (\(u, v) (x, y) -> u * x + v * y) fp t)
        s = U.foldl' (+) 0 (U.zipWith (\(u, v) (x, y) -> u * y - v * x) fp t)
        r = let h = hypot c s in if h == 0 then 1 else h
        k = if useScale && ssa > 0 then r / ssa else 1
        q = U.map (\(u, v) -> ((k * (c * u - s * v)) / r, (k * (s * u + c * v)) / r)) fp
        e = U.foldl' (+) 0 (U.zipWith (\(u, v) (x, y) -> sq (u - x) + sq (v - y)) q t)

-- 植えた地図：12 個のカップの本当の場所 (温かみ, はなやかさ)（少しだけ不規則にずらす）
cupPlaces :: Pts
cupPlaces = centred (U.imap (\i (a, b) -> (a + 0.6 * (uniAt s (2 * i) - 0.5), b + 0.9 * (uniAt s (2 * i + 1) - 0.5))) cupTruth)
  where s = seedOf 77

-- ---- カップの絵（gloss にはグラデーションがないので、細いたての帯を並べて丸みを出す）
drawCup :: Int -> Float -> Float -> Float -> Picture   -- カップ o を、中心 (x, y)、高さ s で
drawCup o x y s = Translate x y (Scale s s (fromMaybe Blank (cupPics V.!? (2 * o + (if s < 36 then 0 else 1)))))

drawCupA :: Double -> Int -> Float -> Float -> Float -> Picture   -- すけたカップ（濃さ al）
drawCupA al o x y s = if al >= 1 then drawCup o x y s else Translate x y (Scale s s (cupShape (d2f al) (s >= 36) (cupOf o)))

cupPics :: V.Vector Picture                   -- 12 個 ×（小さい絵・大きい絵）。1 度だけ作って使い回す
cupPics = V.fromList [ cupShape 1 big (cupOf o) | o <- [0 .. 11], big <- [False, True] ]

cupShape :: Float -> Bool -> Cup -> Picture   -- 高さ 1 のカップ
cupShape al big (Cup form colr mt) = Pictures ([ rgba (80, 66, 40) 0.16 (ellP 0.04 (bot + 0.02) (bw + 0.14) 0.05), handle, body ] ++ [ shine | big ] ++ [rim])
  where
    rgba c a p = Color (colA (255 * a * al) c) p
    white = (255, 255, 255)
    b = if colr == 0 then (219, 178, 104) else (122, 52, 90)
    lite = mixCol b (255, 250, 235) 0.42
    dark = mixCol b (30, 22, 26) 0.38
    tw = at' [0.44, 0.33, 0.45] form 0.4
    bw = at' [0.2, 0.31, 0.27] form 0.3
    top = -0.36
    bot = 0.42
    rh = if form == 2 then 0.07 else 0.085
    strokeU w ps = Pictures (zipWith (thickLine w) ps (drop 1 ps))
    -- 取っ手（角ばったカップには、ない）
    handle = case form of
      0 -> hCol (strokeU 0.075 [ (0.42 + 0.15 * cos t * cos 0.2 - 0.17 * sin t * sin 0.2, -0.08 + 0.15 * cos t * sin 0.2 + 0.17 * sin t * cos 0.2) | k <- [0 .. 14 :: Int], let t = -1.9 + 4.1 * i2f k / 14 ])
      1 -> hCol (strokeU 0.045 [(tw - 0.01, -0.22), (tw + 0.17, -0.18), (tw + 0.13, 0.18), (tw - 0.02, 0.2)])
      _ -> Blank
    hCol = if mt == 1 then rgba (mixCol b white 0.35) 0.75 else rgba (mixCol b dark 0.35) 1
    -- 胴の輪郭（どの形も、へこみのない多角形）
    outline = case form of
      0 -> let side = [ (bez3 (-tw) (-tw - 0.02) (-bw - 0.13) (-bw) u, bez3 top 0.12 (bot - 0.02) bot u) | k <- [0 .. 10 :: Int], let u = i2f k / 10 ]
           in side ++ reverse [ (negate u, v) | (u, v) <- side ]
      1 -> [(-tw, top)] ++ [ (bw * (2 * u - 1), bot + 0.1 * u * (1 - u)) | k <- [0 .. 8 :: Int], let u = i2f k / 8 ] ++ [(tw, top)]
      _ -> [(-tw, top), (-bw, bot), (-bw * 0.45, bot + 0.035), (bw * 0.45, bot + 0.035), (bw, bot), (tw, top)]
    bez3 p0 p1 p2 p3 u = let w = 1 - u in w * w * w * p0 + 3 * w * w * u * p1 + 3 * w * u * u * p2 + u * u * u * p3
    clipBand x0 x1 = clipHalf (\(u, _) -> u - x0) . clipHalf (\(u, _) -> x1 - u)
    shades = if big then 14 else 5 :: Int
    body
      | mt == 0 = Pictures ([ rgba (clayAt ((i2d k + 0.5) / i2d shades)) 1 (Polygon (clipBand (xs k) (if al < 1 then xs (k + 1) else tw + 1) outline)) | k <- [0 .. shades - 1] ] ++ facets ++ [ Pictures (speckles ++ [glaze]) | big ])
      | otherwise = Pictures (rgba b 0.38 (Polygon outline) : [ rgba b a (Polygon (clipBand x0 x1 outline)) | (x0, x1, a) <- [(-1, -tw * 0.86, 0.34), (-1, -tw * 0.7, 0.2), (tw * 0.6, 1, 0.16), (tw * 0.78, 1, 0.26), (tw * 0.9, 1, 0.3)] ] ++ facets)
    xs k = -tw + 2 * tw * i2f k / i2f shades
    clayAt u                                  -- 土もの：左のふちから、明るい所、もとの色、暗い右へ
      | u < 0.3 = mixCol (mixCol b dark 0.35) lite (u / 0.3)
      | u < 0.62 = mixCol lite b ((u - 0.3) / 0.32)
      | otherwise = mixCol b dark ((u - 0.62) / 0.38)
    facets
      | form /= 2 = []
      | otherwise = [ rgba c 0.2 (Polygon [(k * tw, top), (k * tw * 0.45, top), (k * bw * 0.45, bot + 0.035), (k * bw, bot)]) | (k, c) <- [(-1, white), (1, (30, 15, 25))] ]
    speckles = [ rgba dark 0.5 (rectTL u v 0.014 0.012) | i <- [0 .. 25 :: Int], let u = -0.44 + 0.88 * fract (i2f i * 0.618034), let v = top + 0.06 + 0.7 * fract (i2f i * 0.754877), abs u < tw - (tw - bw) * ((v - top) / (bot - top)) - 0.02 ]
    glaze = rgba (mixCol lite white 0.3) 0.55 (Polygon (clipHalf (\(_, v) -> top + 0.11 - v) outline))
    shine = if mt == 1 then rgba white 0.7 (Polygon [(-tw * 0.72, top + 0.1), (-tw * 0.55, top + 0.1), (-bw * 0.62, bot - 0.1), (-bw * 0.8, bot - 0.1)]) else Blank
    ring' = if form == 2 then [(-tw, top), (-tw * 0.45, top - rh), (tw * 0.45, top - rh), (tw, top), (tw * 0.45, top + rh), (-tw * 0.45, top + rh)] else ellPts 0 top tw rh
    rim = Pictures [ (if mt == 1 then rgba (mixCol b white 0.6) 0.55 else rgba (mixCol b (20, 14, 16) 0.55) 1) (Polygon ring')
                   , (if mt == 1 then rgba (mixCol b white 0.25) 1 else rgba lite 1) (strokeU 0.022 (ring' ++ take 1 ring')) ]

-- へこみのない多角形を、f >= 0 の側だけに切る
clipHalf :: (Point -> Float) -> [Point] -> [Point]
clipHalf f ps = concat (zipWith edge ps (drop 1 ps ++ take 1 ps))
  where
    edge p@(x0, y0) q@(x1, y1)
      | a >= 0 && b >= 0 = [p]
      | a >= 0 = [p, cut]
      | b >= 0 = [cut]
      | otherwise = []
      where { a = f p; b = f q; t = a / (a - b); cut = (x0 + (x1 - x0) * t, y0 + (y1 - y0) * t) }

ellPts :: Float -> Float -> Float -> Float -> [Point]   -- だ円の輪郭
ellPts cx cy rx ry = [ (cx + rx * cos t, cy + ry * sin t) | k <- [0 .. 23 :: Int], let t = 2 * pi * i2f k / 24 ]

ellP :: Float -> Float -> Float -> Float -> Picture     -- 塗ったただ円
ellP cx cy rx ry = Polygon (ellPts cx cy rx ry)

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

unitPos :: Double -> Double -> Double -> Float
unitPos v a b = d2f (clampv ((v - a) / (b - a)) (-0.02) 1.02)

gX, gY :: G -> Double -> Float
gX g v = gx g + unitPos v (gx0 g) (gx1 g) * gw g
gY g v = gy g + gh g - unitPos v (gy0 g) (gy1 g) * gh g

-- カード・題（左上）・横軸の名前（右下）・目もりの数字
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g ttl xl xt yt = Pictures
  [ sheetBox (gx g) (gy g) (gw g) (gh g)
  , Pictures [ txtC 14 dimC (gX g v) (gy g + gh g + 19) (tickN v) | v <- xt ]
  , Pictures [ txtR 14 dimC (gx g - 6) (gY g v + 5) (tickN v) | v <- yt ]
  , txt 14 inkC (gx g) (gy g - 10) ttl
  , txtR 14 dimC (gx g + gw g) (gy g + gh g + 38) xl ]

-- 折れ線。gloss の Line は細いので、太さ w のかわりに少しずつずらして重ねる（太い線は、線分ごとの四角）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) | w > 3.2 -> thickPath w pts
              | otherwise -> Pictures [ Translate dx dy (Line pts) | (dx, dy) <- shifts ]
  _ -> Blank
  where shifts | w <= 1.2 = [(0, 0)]
               | w <= 1.7 = [(0, 0), (0.4, 0.6)]
               | w <= 2.2 = [(-0.5, -0.5), (0.5, -0.5), (0.5, 0.5), (-0.5, 0.5)]
               | otherwise = [ (u, v) | u <- [-0.9, 0, 0.9], v <- [-0.9, 0, 0.9] ]

curveXY :: G -> RGB -> Float -> [P2] -> Picture         -- (横の値, たての値) の列を折れ線に
curveXY g c sw ps = Color (col c) (polyline sw [ (gX g x, gY g y) | (x, y) <- ps, isFin y ])

-- 値 (vx, vy) の位置に直径 d の点
dotAt :: G -> Color -> Float -> Double -> Double -> Picture
dotAt g c d vx vy = Color c (circleAt (gX g vx) (gY g vy) d)

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env ps = Translate (negate (envW env) / 2) (envH env / 2) (Scale 1 (-1) (Pictures (Color (col paperC) (rectTL 0 0 (envW env) (envH env)) : ps)))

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
asciiText = concatMap (\c -> case c of { '∞' -> "inf"; '−' -> "-"; _ -> [c] })

-- 大きさ sz・色 c の文字。(x, y) は文字の下の線の左はし・まん中・右はし
txt, txtC, txtR :: Float -> RGB -> Float -> Float -> String -> Picture
txt sz c x y s = Translate x y (Scale 1 (-1) (label 0 0 sz (col c) (asciiText s)))
txtC sz c x y s = txt sz c (x - textW s sz / 2) y s
txtR sz c x y s = txt sz c (x - textW s sz) y s

textW :: String -> Float -> Float             -- 文字の幅（だいたい）
textW s size = i2f (length (asciiText s)) * size * 0.72

-- 左上の見出しと操作の説明（3 つの空白で区切った項目ごとに折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (Pictures [ txt 20 inkC (32 + d) 40 t | d <- [0, 0.7] ] : [ txt 14 dimC 32 (64 + 20 * i2f i) l | (i, l) <- zip [0 ..] (go "" (items s)) ])
  where
    items q = case q of
      "" -> []
      _ -> let (a, rest) = cut q in a : items rest
    cut q = case q of
      (' ' : ' ' : ' ' : rest) -> ("", dropWhile (== ' ') rest)
      (c : rest) -> let (a, r) = cut rest in (c : a, r)
      [] -> ("", "")
    go cur [] = [ cur | not (null cur) ]
    go cur (it : its)
      | null cur = go it its
      | textW (cur ++ "    " ++ it) 14 <= envW env - 64 = go (cur ++ "    " ++ it) its
      | otherwise = cur : go it its

footNote :: Env -> String -> Picture
footNote env = txt 14 dimC 32 (envH env - 16)

circleAt :: Float -> Float -> Float -> Picture -- 中心 (x, y)、直径 d の円
circleAt x y d = Translate x y (disc (max 0 d / 2))

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

sheetBox :: Float -> Float -> Float -> Float -> Picture -- 標本カード（うすい影と、紙の色の四角）
sheetBox x y w h = Pictures [Color (colA 26 (120, 104, 70)) (rectTL (x + 3) (y + 4) w h), Color (col sheetC) (rectTL x y w h), Color (col ruleC) (frameTL 1 x y w h)]

dashLine :: Float -> (Float, Float) -> (Float, Float) -> Picture  -- 点線（線 5、すき間 5）
dashLine wt (x1, y1) (x2, y2) = Pictures [ lineW wt (p s) (p (min l (s + 5))) | l > 0, s <- takeWhile (< l) (iterate (+ 10) 0) ]
  where
    l = dist2 (x1, y1) (x2, y2)
    p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)

-- ---- 自己テストの道具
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
drawSelfTest env rs = txtR 14 (if all snd rs then mossC else badC) (envW env - 32) (envH env - 16) (selfTestLine rs)
