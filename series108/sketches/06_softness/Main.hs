-- ============================================
-- 06 やわらかさ ─ 丸いもの（指のかわり）を押しつけたときの、力とへこみ。ヘルツの式をためす。
--   力 F = (4/3)·E*·√R·δ^1.5　　触れる円の半径 a：a² = R·δ　　（δ = へこみ、E* = かたさ、R = 丸みの半径）
-- 同じ力でも、やわらかいものは深くへこみ、触れる面積が広がる。「やわらかい」は、この 2 つの広がり方からも感じられる。
-- 式は、へこみが丸みよりずっと小さく、材料がばねのように戻る（弾性）ときの近似。
-- 1〜3 えらぶ　← → かたさ　↑↓ 力　M かたさの見くらべ（同じ力 / 同じへこみ）　A 自動　R はじめから　S 画面を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.List (foldl')
import Data.Maybe (fromMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

ballR, fMax :: Double
ballR = 0.012                                 -- 丸みの半径 [m]（12 mm）
fMax = 0.8                                    -- いちばん強い力 [N]（卵 1 個より少し重いくらい）

things :: [(String, Double, RGB)]             -- ★ 名前と E* [Pa]（この教材で決めた代表の値）
things = [("soft gel", 60e3, (132, 176, 190)), ("rubber", 250e3, (178, 88, 56)), ("hard rubber", 1200e3, (98, 112, 126))]

nameOf :: Int -> String
nameOf i = at' [ n | (n, _, _) <- things ] i ""

colOf :: Int -> RGB
colOf i = at' [ c | (_, _, c) <- things ] i slateC

data World = World { wCom :: !Com, wSel :: !Int, wEs :: [Double], wF :: !Double, wSame :: !Bool, wClock :: !Double }

start06 :: World
start06 = World com0 0 [ e | (_, e, _) <- things ] 0.4 False 0

forceAt, depthAt :: Double -> Double -> Double
forceAt e d = 4 / 3 * e * sqrt ballR * max 0 d ** 1.5
depthAt e f = (3 * f / (4 * e * sqrt ballR)) ** (2 / 3)   -- 逆に、力からへこみを求める

touchR :: Double -> Double                    -- 触れる円の半径 a
touchR d = sqrt (ballR * d)

pressAt :: Double -> Double -> Double -> Double   -- 圧力の分布（まん中がいちばん強い）
pressAt e a r = if r < a then 2 * e * a / (pi * ballR) * sqrt (1 - r * r / (a * a)) else 0

slopeOf :: Double -> Double                   -- 両対数グラフのかたむき
slopeOf e = ix (lsFit [ U.fromList [1, log (depthAt e f)] | f <- fs ] (U.fromList (map log fs))) 1
  where fs = [ fMax * k / 12 | k <- [1 .. 12] ]

main :: IO ()
main = runSketch (sketch "108-06 Softness" start06)
  { skBack  = col linenC
  , skStart = \_ -> printSelfTest selfTest >> pure start06
  , skStep  = \_ dt w -> pure (step (secs dt) w)
  , skDraw  = draw
  , skEvent = event }

step :: Double -> World -> World
step dt w
  | cAuto (wCom w) = w { wClock = c, wF = fMax * (0.52 - 0.48 * cos (2 * pi * c / 6)), wSel = floorI (c / 6) `mod` 3 }
  | otherwise = w
  where c = wClock w + dt

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Softness: force, depth and contact area"
      ("1-3: choose (" ++ nameOf sel ++ ")   left/right: stiffness " ++ fmtN (at' es sel 0 / 1000) 0 ++ " kPa   up/down: force " ++ fmtN (wF w) 2 ++ " N   M: compare at " ++ (if wSame w then "same depth" else "same force") ++ "   A: auto   R: restart   S: save")
  , Pictures (map tile [0 .. 2])
    -- 左下：力とへこみの曲線　中下：両対数
  , plotAxes g1 "force [N]: gets steeper" "depth [mm]" [0, 0.5, 1, 1.5, 2, 2.5] [0, 0.2, 0.4, 0.6, 0.8]
  , plotAxes g2 "force [N], log: slope 1.5" "depth [mm], log" [] []
  , Pictures [ Pictures [txtC 14 dimC (gX g2 v) (gy g2 + gh g2 + 19) s, txtR 14 dimC (gx g2 - 5) (gY g2 v + 5) s] | (v, s) <- [(-2, "0.01"), (-1, "0.1"), (0, "1")] ]
  , Pictures (zipWith curves [0 ..] es)
    -- 右下：下から見た触れる円
  , txt 14 inkC cx0 (y1 - 10) "contact seen from below"
  , Pictures (zipWith spot [0 ..] es)
  , txt 14 dimC 30 (envH env - 40) (if at' ds sel 0 / ballR > 0.12 then "Caution: the depth is " ++ fmtN (100 * at' ds sel 0 / ballR) 0 ++ " % of the radius, so the formula gets less exact" else "8 times the force: 4 times the depth (8^(2/3)) and 4 times the contact area")
  , autoBadge env (wCom w), drawSelfTest env selfTest ]
  where
    sel = wSel w
    es = wEs w
    ds = [ depthAt (if wSame w then headOr e es else e) (wF w) | e <- es ]
    fs = zipWith forceAt es ds
    bw = (envW env - 100) / 3
    h = envH env * 0.4
    y0 = 100
    mm = f2d (min (bw / 40) (h / 24)) / 0.001 -- 1 m が何画素か
    px v = d2f (v * mm)
    top = y0 + h * 0.5
    -- 上：3 つの材料に、同じ丸いものを押す（はみ出す所は、形のほうを切っておく）
    tile i = Pictures
      [ panelBox x0 y0 bw h
      , Color (col skinC) (Pictures [rectTL (cx - px ballR) y0 (2 * px ballR) (max 0 (by - y0 + 1)), Polygon (inside [ (cx + px ballR * cos t, by + px ballR * sin t) | k <- [0 .. 40 :: Int], let t = pi * i2f k / 40 ])])
      , Color (colA 160 skinLiteC) (Polygon (inside (ellPts (cx - px ballR * 0.35) (by - px ballR * 0.1) (px ballR * 0.25) (px ballR * 0.45))))
      , Color (col (colOf i)) (rectTL x0 (top + px d) bw (y0 + h - top - px d))   -- いちばん深い所より下は、まとめて 1 枚
      , fillArea (col (colOf i)) [ (x0 + u, top + px (sinkAt ballR d (f2d (abs (u - bw / 2)) / mm)), y0 + h) | u <- takeWhile (< bw) [0, 4 ..] ++ [bw] ]
      , Pictures [ Color (colA (105 - i2f k * 10) whiteC) (polyline 1.5 [ (x0 + u, top + z + px (sinkAt ballR d (hypot (f2d (abs (u - bw / 2)) / mm) (f2d z / mm * 0.8))) * exp (-0.16 * i2f k)) | u <- takeWhile (<= bw) [0, 6 ..] ]) | k <- [1 .. 7 :: Int], let z = i2f k * h * 0.065 ]
      , Color white (Pictures (lineW 3 (cx - am, yl) (cx + am, yl) : [ lineW 3 (cx + s * am, yl - 7) (cx + s * am, yl + 7) | s <- [-1, 1] ]))
      , txtC 14 whiteC cx (yl - 13) ("contact width " ++ fmtN (2000 * touchR d) 1 ++ " mm")
      , txt 16 (if i == sel then inkC else dimC) (x0 + 4) (y0 + h + 24) (show (i + 1) ++ " " ++ nameOf i)
      , txtR 14 terraC (x0 + bw - 4) (y0 + h + 24) (fmtN (at' fs i 0) 2 ++ " N, " ++ fmtN (1000 * d) 2 ++ " mm")
      , if i == sel then Color (col deepC) (frameTL 4 x0 y0 bw h) else Blank ]
      where
        x0 = 30 + i2f i * (bw + 20)
        cx = x0 + bw / 2
        d = at' ds i 0
        by = top + px (d - ballR)
        am = px (touchR d)
        yl = y0 + h - 26
        inside = clipHalf (\(_, y) -> y - y0)
    y1 = y0 + h + 76
    ghh = envH env - y1 - 112
    g1 = G 66 y1 (envW env * 0.29) ghh 0 2.5 0 fMax
    g2 = G (66 + envW env * 0.29 + 80) y1 (envW env * 0.24) ghh (-2) 0.6 (-2) 0
    curves i e = Pictures
      [ drawCurve g1 c sw [ (d, f) | (d, f) <- ps, d <= 2.5 ]
      , drawCurve g2 c sw [ (lg d, lg f) | (d, f) <- ps, f >= 0.012 ]
      , if f1 <= fMax * 1.02 then Pictures [dotAt g1 dc 12 d1 f1, if f1 > 0.01 then dotAt g2 dc 12 (lg d1) (lg f1) else Blank] else Blank ]
      where
        c = colOf i
        sw = if i == sel then 4 else 2
        dc = col (if i == sel then deepC else c)
        ps = [ (depthAt e f * 1000, f) | k <- [1 .. 60 :: Int], let f = fMax * i2d k / 60 ]
        f1 = at' fs i 0
        d1 = max 1e-6 (at' ds i 0 * 1000)
        lg = logBase 10
    cx0 = gx g2 + gw g2 + 46
    s3 = (envW env - cx0 - 24) / 3
    spot i e = Pictures
      [ Color (col lineC) (ringAt x y (2 * 0.0055 * pp) 1)
      , Pictures [ Color (col (mixCol panelC terraC (clampv (pressAt e a (r * 0.95) / 90e3) 0.22 1))) (circleAt x y (2 * d2f r * pp)) | k <- [10, 9 .. 1 :: Int], let r = a * i2d k / 10 ]
      , txtC 14 (if i == sel then inkC else dimC) x (yb + 22) (show (i + 1) ++ " " ++ at' ["gel", "rubber", "hard"] i "")
      , txtC 14 terraC x (yb + 42) (fmtN (pi * a * a * 1e6) 0 ++ " mm^2") ]
      where
        a = touchR (at' ds i 0)
        pp = min (s3 * 0.46) (ghh * 0.4) / 0.0055
        x = cx0 + s3 * (i2f i + 0.5)
        y = y1 + ghh * 0.42
        yb = y + 0.0055 * pp

event :: Env -> Event -> World -> IO World
event env ev w = case (clickOf env ev, keyOf ev) of
  (Just _, _) -> pure (hand w { wSel = (wSel w + 1) `mod` 3 })
  (_, Just k) -> fromMaybe (pure (key k)) (commonKey "softness" env k wCom (\c q -> q { wCom = c }) (const start06) draw w)
  _ -> pure w
  where
    hand q = q { wCom = manual (wCom q) }
    stiff f = hand w { wEs = forceList [ if i == wSel w then f e else e | (i, e) <- zip [0 ..] (wEs w) ] }
    key k = case k of
      KC c | c >= '1' && c <= '3' -> hand w { wSel = fromEnum c - fromEnum '1' }
      KL -> stiff (\e -> max 40e3 (e / 1.2))
      KR -> stiff (\e -> min 3000e3 (e * 1.2))
      KU -> hand w { wF = min fMax (wF w + 0.05) }
      KD -> hand w { wF = max 0.05 (wF w - 0.05) }
      KC 'm' -> hand w { wSame = not (wSame w) }
      _ -> w

-- ---------- やってみよう ----------
-- 1. 力を 0.1 N から 0.8 N（8 倍）にしよう。へこみは何倍？　触れる面積は？
-- 2. M で「同じへこみ」にすると、3 つのちがいは何に出る？　目をつぶって押すとき、手がかりは何だろう
-- 3. ← → で、2 つの材料のちがいがわからなくなるまで近づけよう。かたさの比はいくつ？
-- 4. ★ ballR を 0.006（細い指）にすると、同じ力でへこみはどう変わる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("力 → へこみ → 力 と計算して、もとにもどる", near (forceAt e d) 0.5 1e-9 && d > 1e-4)
  , ("圧力を触れる円の中で足すと力になり、まん中のへこみも圧力から求めた値と合う", and [ near (total 2000 q a / f) 1 1e-4 && near (sum' [ 2 / q * pressAt q a (mid 2000 a i) * a / 2000 | i <- [0 .. 1999] ] / dd) 1 1e-4 | q <- es, f <- [0.1, 0.8], let { dd = depthAt q f; a = touchR dd } ])
  , ("力とへこみの両対数グラフのかたむきは 1.5", and [ near (ix (lsFit [ U.fromList [1, log (k * 1e-4)] | k <- [1 .. 12] ] (U.fromList [ log (total 400 q (touchR (k * 1e-4))) | k <- [1 .. 12] ])) 1) 1.5 1e-3 && near (slopeOf q) 1.5 1e-6 | q <- es ])
  , ("触れる円のふちで、面は球の下がわにちょうど接し、へこみは半分。面はつながっている", near (sink a0) (d / 2) 1e-12 && near (sink (a0 * 1.000001)) (d / 2) (d * 1e-4))
  , ("触れる円の外でも面は沈み、遠いほど浅い", let v = [ sink (a0 * q) | q <- [1.2, 2, 4, 8] ] in all (> 0) v && and (zipWith (>) v (drop 1 v)) && and [ sink (a0 * q) > d - sq (a0 * q) / (2 * ballR) | q <- [1.05, 1.3, 2] ])
  , ("力を 8 倍にすると、へこみは 4 倍、触れる面積も 4 倍", near (depthAt e 0.8 / depthAt e 0.1) 4 1e-9 && near (sq (touchR (depthAt e 0.8) / touchR (depthAt e 0.1))) 4 1e-9)
  , ("同じ力なら、やわらかいほど深く、触れる面積が広い", depthAt 60e3 0.5 > depthAt 250e3 0.5 && touchR (depthAt 60e3 0.5) > touchR (depthAt 250e3 0.5)) ]
  where
    e = 250e3
    d = depthAt e 0.5
    a0 = touchR d
    sink = sinkAt ballR d
    es = [60e3, 250e3, 1200e3]
    mid n a i = (i2d i + 0.5) / n * a
    total :: Int -> Double -> Double -> Double   -- 圧力の合計
    total n q a = sum' [ let r = mid (i2d n) a i in pressAt q a r * 2 * pi * r * a / i2d n | i <- [0 .. n - 1] ]

-- ==================================================
-- ここから下は「質感の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（布と石：生成りの麻、石板のねずみ色、素焼きの赤茶、うす青の釉薬）
type Vec = U.Vector Double                    -- 数の列

type P2 = (Double, Double)                    -- 平面の点（負荷量なら、軸 1 と軸 2 の目もり）

type RGB = (Float, Float, Float)

linenC, panelC, lineC, inkC, dimC, terraC, glazeC, deepC, slateC, ochreC, okC, badC, skinC, skinLiteC, whiteC :: RGB
linenC = (233, 226, 212)                      -- 背景（生成りの麻）
panelC = (248, 244, 236)
lineC = (208, 198, 181)
inkC = (46, 54, 64)                           -- 文字（石板の濃いねずみ色）
dimC = (104, 99, 92)
terraC = (178, 88, 56)
glazeC = (132, 176, 190)
deepC = (40, 108, 128)
slateC = (98, 112, 126)
ochreC = (192, 144, 70)
okC = (46, 112, 92)
badC = (186, 40, 40)
skinC = (222, 166, 140)
skinLiteC = (240, 206, 188)
whiteC = (255, 255, 255)

mixCol :: RGB -> RGB -> Double -> RGB         -- a から b へ t だけ混ぜる（t は 0〜1 にはさむ）
mixCol (a, b, c) (x, y, z) t0 = (m a x, m b y, m c z)
  where { t = d2f (clampv t0 0 1); m p q = p + (q - p) * t }

sq :: Double -> Double
sq v = v * v

secs :: Float -> Double                       -- 1 フレームの長さ（長すぎるときは 0.05 秒で切る）
secs dt = clampv (realToFrac dt) 0 0.05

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

f2d :: Float -> Double
f2d = realToFrac

i2d :: Int -> Double
i2d = fromIntegral

i2f :: Int -> Float
i2f = fromIntegral

floorI :: Double -> Int
floorI v = floor (clampv v (-1e15) 1e15)

ceilI :: Double -> Int
ceilI v = ceiling (clampv v (-1e15) 1e15)

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

sum' :: [Double] -> Double                    -- 前から順に足す
sum' = foldl' (+) 0

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

-- 配列の i 番目（なければ 0）
ix :: Vec -> Int -> Double
ix v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

near :: Double -> Double -> Double -> Bool    -- a と b の差が tol 以内
near a b tol = isFin a && abs (a - b) <= tol

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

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

-- ---- 統計の小さな道具
-- 連立一次方程式（部分ピボットつきの消去法）。解けないときは、すべて 0
solveLin :: [Vec] -> Vec -> Vec
solveLin a b = go 0 (V.fromList (zipWith U.snoc a (U.toList b)))
  where
    n = U.length b
    el m r c = maybe 0 (`ix` c) (m V.!? r)
    go c m
      | c >= n = U.generate n (\i -> el m i n / el m i i)
      | abs (el m p c) < 1e-12 = U.replicate n 0
      | otherwise = go (c + 1) (V.imap (\r row -> if r == c then row else let f = ix row c / ix top c in U.imap (\k v -> if k < c then v else v - f * U.unsafeIndex top k) row) m')
      where
        p = foldl' (\k r -> if abs (el m r c) > abs (el m k c) then r else k) c [c + 1 .. n - 1]
        m' = m V.// [(c, m V.! p), (p, m V.! c)]
        top = m' V.! c

lsFit :: [Vec] -> Vec -> Vec                  -- 最小二乗法：X·w ≒ y の w（正規方程式）
lsFit xs y = solveLin [ U.fromList [ dotV p q | q <- cs ] | p <- cs ] (U.fromList [ dotV p y | p <- cs ])
  where
    cs = case xs of
      [] -> []
      (r : _) -> [ U.fromList (map (`ix` j) xs) | j <- [0 .. U.length r - 1] ]

dotV :: Vec -> Vec -> Double
dotV a b = U.sum (U.zipWith (*) a b)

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
  [ panelBox (gx g) (gy g) (gw g) (gh g)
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

-- 値 (vx, vy) の位置に直径 d の点
dotAt :: G -> Color -> Float -> Double -> Double -> Picture
dotAt g c d vx vy = Color c (circleAt (gX g vx) (gY g vy) d)

-- (横の値, たての値) の列を折れ線に（長いときは間引いて 700 点まで）
drawCurve :: G -> RGB -> Float -> [P2] -> Picture
drawCurve g c sw ps = Color (col c) (polyline sw [ (gX g x, gY g y) | (k, (x, y)) <- zip [0 :: Int ..] ps, k `mod` stride == 0, isFin y ])
  where stride = max 1 (ceilI (i2d (length ps) / 700))

-- (x, 上の y, 下の y) の列の間をぬる（へこんだ形でも正しく出るように、たての帯に分ける）
fillArea :: Color -> [(Float, Float, Float)] -> Picture
fillArea c ps = Color c (Pictures [ Polygon [(x0, a0), (x1, a1), (x1, b1), (x0, b0)] | ((x0, a0, b0), (x1, a1, b1)) <- zip ps (drop 1 ps) ])

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env ps = Translate (negate (envW env) / 2) (envH env / 2) (Scale 1 (-1) (Pictures (Color (col linenC) (rectTL 0 0 (envW env) (envH env)) : ps)))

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

panelBox :: Float -> Float -> Float -> Float -> Picture -- うすい枠のついたカード
panelBox x y w h = Pictures [Color (col panelC) (rectTL x y w h), Color (col lineC) (frameTL 1 x y w h)]

-- 触れる物の面のへこみ（ヘルツの式）：深さ d、丸みの半径 rr のとき、まん中から r の所
sinkAt :: Double -> Double -> Double -> Double
sinkAt rr d r
  | d <= 0 = 0
  | r <= a = d - r * r / (2 * rr)
  | otherwise = let q = r / a in a * a / (pi * rr) * ((2 - q * q) * asin (1 / q) + sqrt (q * q - 1))
  where a = sqrt (rr * d)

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
ellPts cx cy rx ry = [ (cx + rx * cos t, cy + ry * sin t) | k <- [0 .. 47 :: Int], let t = 2 * pi * i2f k / 48 ]

-- ---- 共通のキーと、音の入り切り
data Com = Com { cAuto, cOn, cUsed :: !Bool }   -- 自動デモ中か、音が入っているか、音を 1 度でも入れたか

com0 :: Com
com0 = Com True False False

manual :: Com -> Com                          -- 何かを動かしたら、自動デモを止める
manual c = c { cAuto = False }

-- A 自動　R はじめから　S 画面を保存（どれかなら Just）
commonKey :: String -> Env -> K -> (w -> Com) -> (Com -> w -> w) -> (w -> w) -> (Env -> w -> Picture) -> w -> Maybe (IO w)
commonKey file env k get put restart drawIt w = case k of
  KC 's' -> Just (saveSvg file env (drawIt env w) >> pure w)
  KC 'a' -> Just (pure (put (get w) { cAuto = not (cAuto (get w)) } w))
  KC 'r' -> Just (pure (let q = restart w in put (get w) { cAuto = True } q))
  _ -> Nothing

autoBadge :: Env -> Com -> Picture
autoBadge env c = txtR 14 (if cAuto c then terraC else dimC) (envW env - 230) (envH env - 14) (if cAuto c then "Auto demo (A: stop)" else "Manual (A: auto demo)")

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
drawSelfTest env rs = txtR 14 (if all snd rs then okC else badC) (envW env - 30) (envH env - 14) (selfTestLine rs)
