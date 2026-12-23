-- ============================================
-- 05 長さと速さで変わる力 ─ 同じだけがんばっても、筋が出せる力は「いまの長さ」と「縮む速さ」で変わる。
-- ①力–長さ：ちょうどよい長さ（最適長）で最大。短すぎても長すぎても弱い。引き伸ばすと受動の弾性が加わる。
-- ②力–速度：速く縮むほど力が出ない。ヒルの双曲線 (F + a)(v + b) = (F0 + a)·b。伸ばされながらなら F0 より大きい力に耐える。
-- パワー = 力 × 速さ は、v = (√(k² + k) − k)·vmax（k = a/F0）で最大。k = 0.25 なら約 0.31 vmax
-- マウス 左のグラフで長さ、中のグラフで速さ　↑ ↓ 活動の強さ　← → 曲がり方 k　A 自動　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.List (foldl')
import qualified Data.Vector.Unboxed as U
import Data.Word (Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

fo05, lo05, vm05 :: Double
fo05 = 1000                                   -- ★ 等尺性の最大の力 F0 [N]
lo05 = 10                                     -- ★ 最適長 [cm]
vm05 = 80                                     -- ★ 最大の短縮速度 vmax [cm/s]

data World = World { wLen, wVel, wAct, wK :: !Double, wAuto :: !Bool, wSurf :: Picture }   -- 長さ、速さ、活動、曲がり方 k、自動か、力の地図

world0 :: World
world0 = makeSurf05 (World 1 0 1 0.25 True Blank)

main :: IO ()
main = runSketch (sketch "100-05 Force, length and velocity" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> (pure $! world0)
  , skStep  = \env _ w -> let t = i2d (envFrame env) / 60 in pure (if wAuto w then w { wVel = 0.3 + 0.62 * sin (t * 0.7), wLen = 1 + 0.4 * sin (t * 0.43) } else w)
  , skDraw  = draw
  , skEvent = event }

active05 :: World -> Double -> Double -> Double   -- 能動の力 [F0 の何倍か] = 活動 × 長さの効果 × 速さの効果
active05 w l v = wAct w * fL l * fV (wK w) v

makeSurf05 :: World -> World                  -- 力の地図（横 = 速さ −0.4〜1、縦 = 長さ 0.5〜1.5。上ほど長い）
makeSurf05 w = w { wSurf = pic }
  where
    !pic = pixelImage 140 100 1 px
    px i j =
      let f = active05 w (1.5 - i2d j / 99) (-0.4 + 1.4 * i2d i / 139)
          q = clampv (f / 1.4) 0 1
          b = if even (floorI (f * 10)) then 1 else 0.88    -- 0.1 ごとのしま
      in (w8 ((27 + 228 * q) * b), w8 ((45 + 150 * q ** 1.3) * b), w8 ((52 + 60 * q * q) * b))

g1, g2, g3 :: G
g1 = graph 80 150 340 280 0.4 1.6 0 1.5
g2 = graph 490 150 340 280 (-0.4) 1 0 1.5
g3 = graph 900 150 330 280 (-0.4) 1 0.5 1.5

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Length and speed change the force: the same effort does not give the same force"
      ("Mouse: left graph = length, middle graph = speed    Up/Down: activation = " ++ fmtN (act * 100) 0 ++ " %    <- ->: curvature k = a/F0 = " ++ fmtN k 2 ++ "    A: automatic " ++ (if wAuto w then "ON" else "OFF") ++ "    S: save")
  -- ① 力–長さ
  , plotAxes g1 "length (optimal 10 cm = 1)" "1) force-length (F0 = 1, speed 0)" [0.4, 0.6, 0.8, 1, 1.2, 1.4, 1.6] [0, 0.5, 1, 1.5]
  , fnCurve g1 (col orgC) 2.5 340 (\l -> act * fL l), fnCurve g1 (col vioC) 2 340 fP, fnCurve g1 (col inkC) 1.2 340 (\l -> act * fL l + fP l)
  , legend (gx g1 + 14) (gy g1 + 16) [(orgC, "active (from activation)"), (vioC, "passive (stretched)"), (inkC, "total")]
  , dotAt g1 yelC 12 len (act * fL len)
  -- ② 力–速度とパワー
  , plotAxes g2 "shortening speed (vmax 80 cm/s = 1)" "2) force (orange), power x 4 (green)" [-0.4, 0, 0.2, 0.4, 0.6, 0.8, 1] [0, 0.5, 1, 1.5]
  , fnCurve g2 (col orgC) 2.5 340 (active05 w len)
  , fnCurve g2 (col grnC) 2 340 (\v -> if v < 0 then 0 / 0 else 4 * v * active05 w len v)
  , vLine g2 (col grnC) 1 vb, vLine g2 (col dimC) 1 0
  , note ("max power " ++ fmtN vb 2 ++ " vmax") (gX g2 vb + 6) (gy g2 + 18) grnC
  , dotAt g2 yelC 12 vel fa, if vel > 0 then dotAt g2 grnC 9 vel (4 * vel * fa) else Blank
  -- ③ 地図
  , plotAxes g3 "shortening speed (vmax = 1)" "3) map of active force (up = longer)" [-0.4, 0, 0.5, 1] [0.5, 0.75, 1, 1.25, 1.5]
  , imageTL (gx g3) (gy g3) (gw g3) (gh g3) 140 100 (wSurf w)
  , Color (col yelC) (ringAt (gX g3 vel) (gY g3 len) 14 3)
  -- 下：筋の絵と数値
  , Color (col dimC) (Pictures [thickLine 5 (mx, my) (mx + 24, my), thickLine 5 (mx + 24 + ln, my) (mx + 48 + ln, my)])
  , Color (col (110 + 145 * hot, 66 + 80 * hot, 60 + 20 * hot)) (Polygon belly), Color (col orgC) (polyline 1.5 belly)
  , if abs vel > 0.02 then Color (col inkC) (speedArrow (d2f vel)) else Blank
  , noteS 16 (if vel > 0.02 then "shortening (concentric)" else if vel < -0.02 then "being stretched (eccentric)" else "constant length (isometric)") mx 520 yelC
  , noteS 16 ("length " ++ fmtN (len * lo05) 1 ++ " cm    speed " ++ fmtN (vel * vm05) 0 ++ " cm/s") tx 530 inkC
  , noteS 16 ("active force " ++ fmtN (fa * fo05) 0 ++ " N    passive " ++ fmtN (fP len * fo05) 0 ++ " N") tx 560 orgC
  , noteS 16 ("power " ++ fmtN (fa * fo05 * vel * vm05 / 100) 0 ++ " W" ++ (if vel < 0 then " (< 0: work is done on it)" else "")) tx 590 grnC
  , notes tx 616 18 dimC [ "largest power " ++ fmtN (vb * fV k vb * act * fL len * fo05 * vm05 / 100) 0 ++ " W at this length", "(speed " ++ fmtN (vb * vm05) 0 ++ " cm/s, force " ++ fmtN (fV k vb * 100) 0 ++ " %)" ]
  , notes tx 666 20 dimC ["Bicycle gears keep the leg muscles near this speed", "The bell in 1) and the stretching side (v < 0) are", "formulas that only imitate the shape"]
  , toyNote env, drawSelfTest env selfTest ]
  where
    (len, vel, act, k) = (wLen w, wVel w, wAct w, wK w)
    vb = vBest k
    fa = active05 w len vel
    (mx, my, tx) = (90, 590, 700)
    ln = 330 * d2f len
    hot = d2f (clampv fa 0 1.4 / 1.4)
    belly = ellipsePts (mx + 24 + ln / 2) my (ln / 2) (31 / sqrt (d2f len)) 0
    speedArrow v = let q = 20 + 50 * abs v
                       (a, b) = if v > 0 then (60, 60 - q) else (0, q)
                   in arrowLine 2 9 (mx + 24 + ln + a, my - 50) (mx + 24 + ln + b, my - 50)

event :: Env -> Event -> World -> IO World
event env ev w = case (ev, keyOf ev) of
  (EventMotion _, _)
    | inY && mx > 80 && mx < 420 -> pure w { wAuto = False, wLen = 0.4 + 1.2 * (realToFrac mx - 80) / 340 }
    | inY && mx > 490 && mx < 830 -> pure w { wAuto = False, wVel = -0.4 + 1.4 * (realToFrac mx - 490) / 340 }
  (_, Just KU) -> new w { wAct = min 1 (roundTo 1 (wAct w + 0.1)) }
  (_, Just KD) -> new w { wAct = max 0.1 (roundTo 1 (wAct w - 0.1)) }
  (_, Just KR) -> new w { wK = min 1 (roundTo 2 (wK w + 0.05)) }
  (_, Just KL) -> new w { wK = max 0.1 (roundTo 2 (wK w - 0.05)) }
  (_, Just (KC 'a')) -> pure w { wAuto = not (wAuto w) }
  (_, Just (KC 's')) -> saveSvg "force_length_velocity" env (draw env w) >> pure w
  _ -> pure w
  where
    new v = pure $! makeSurf05 v
    (mx, my) = mousePx env
    inY = my > 140 && my < 440

-- ---------- やってみよう ----------
-- 1. 中のグラフで、パワーが最大になる速さをさがそう。そのとき力は等尺性の何 % ？
-- 2. 伸ばされながら（v < 0）の力は、等尺性より大きい。階段を下りるとき、太ももの前の筋はどちらの向きで働いている？
-- 3. ← で k を小さくすると、曲線はどう曲がる？ パワーが最大の速さはどちらへ動く？
-- 4. 長さを 1.4 にすると、能動の力は減るのに合計が減りにくいのはなぜ？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("ヒルの双曲線 (F + a)(v + b) = (F0 + a)·b がどの速さでも成り立つ（1e-12 以内）", foldl' max 0 [ abs ((fV k v + k) * (v + k) - (1 + k) * k) | i <- [0 .. 50 :: Int], let v = i2d i / 50 ] < 1e-12)
  , ("F(0) = F0、F(vmax) = 0", near (fV k 0) 1 1e-12 && near (fV k 1) 0 1e-12)
  , ("パワーが最大の速さ：さがした値 " ++ fmtN bv 4 ++ " = 式 √(k² + k) − k = " ++ fmtN (vBest k) 4 ++ " ≒ 0.31 vmax", near bv (vBest k) 2e-4 && near bv 0.31 0.02)
  , ("速く縮むほど力は減りつづける。v = 0 で左右の傾きが同じ（" ++ fmtN s1 2 ++ " と " ++ fmtN s2 2 ++ "）", and (zipWith (>) fs (drop 1 fs)) && near s1 s2 0.01 && near s1 (-5) 0.01)
  , ("伸ばされながらの力は F0 より大きく、" ++ showNum eccMax ++ "·F0 を超えない", fV k (-0.2) > 1.1 && fV k (-5) < eccMax)
  , ("力–長さ：最適長 1 で最大 1、受動の力は 1 以下の長さでは 0", near (0.4 + i2d (argMaxV ls) / 1000) 1 1e-3 && near (U.maximum ls) 1 1e-6 && fP 0.9 == 0 && fP 1 == 0 && near (fP 1.6) 1 1e-9)
  , ("力 → 速さの逆の計算がもとにもどる（1e-9 以内）", foldl' max 0 [ abs (fVinv k (fV k v) - v) | i <- [0 .. 120 :: Int], let v = -0.3 + i2d i / 100 ] < 1e-9) ]
  where
    k = 0.25
    bv = i2d (argMaxV (U.generate 10001 (\i -> let v = i2d i / 10000 in v * fV k v))) / 10000
    fs = [ fV k (-0.4 + i2d i / 100) | i <- [0 .. 140 :: Int] ]
    h = 1e-6
    s1 = (fV k h - fV k 0) / h
    s2 = (fV k 0 - fV k (-h)) / h
    ls = U.generate 1201 (\i -> fL (0.4 + i2d i / 1000))

-- ==================================================
-- ここから下は「筋肉と運動の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（体育館と黒板：深い緑がかった石板の地、チョークの白、あたたかいオレンジ = 筋・力、空色 = 電気・はかった値）
type RGB = (Float, Float, Float)

bgC, inkC, orgC, skyC, grnC, redC, yelC, vioC, dimC, panelC, lineC, faintC :: RGB
bgC = (20, 34, 32)                            -- 背景（黒板）
inkC = (240, 240, 230)                        -- 文字（チョークの白）
orgC = (255, 164, 84)
skyC = (122, 204, 246)
grnC = (150, 226, 150)
redC = (255, 116, 104)
yelC = (250, 222, 120)
vioC = (200, 176, 250)
dimC = (156, 176, 168)
panelC = (27, 45, 42)
lineC = (72, 98, 92)
faintC = (42, 64, 60)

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

-- いちばん大きい値の番号（同点なら小さい番号）
argMaxV :: U.Vector Double -> Int
argMaxV v = if U.null v then 0 else U.maxIndexBy (\a b -> if a < b then LT else GT) v

-- 数を書く（小数 d 桁。"-0.00" は "0.00" に。負の印 "−" は、画面では "-" になる）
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

-- ---- 筋の力学の道具：長さ l は最適な長さを 1、速さ v は最大の短縮速度を 1（縮む向きが正）、力は等尺性の最大を 1 とした割合
hillK, eccMax :: Double
hillK = 0.25                                  -- ★ ヒルの式の a/F0（曲線の曲がり方。小さいほど深く曲がる）
eccMax = 1.4                                  -- ★ 伸ばされながら出せる力の上限（等尺性の何倍か）

fL, fP :: Double -> Double
fL l = let z = (l - 1) / 0.45 in exp (negate z * z)                                    -- 能動の力と長さ（l = 1 で最大）
fP l = if l <= 1 then 0 else (exp (4 * (l - 1) / 0.6) - 1) / (exp 4 - 1)               -- 受動の力（引き伸ばされた並列の弾性。l = 1.6 で 1）

-- 力と速さ。縮むとき：ヒルの双曲線 (F + a)(v + b) = (F0 + a)·b。伸びるとき：なめらかにつながる曲線（模型）
fV :: Double -> Double -> Double
fV k v
  | v >= 1 = 0
  | v >= 0 = (1 - v) / (1 + v / k)
  | otherwise = 1 + (eccMax - 1) * negate v / (negate v + c)
  where c = (eccMax - 1) / (1 + 1 / k)

fVinv :: Double -> Double -> Double           -- 力の割合 → 速さ（fV の逆）
fVinv k f
  | f <= 0 = 1
  | f <= 1 = (1 - f) / (1 + f / k)
  | otherwise = negate c * g / (eccMax - 1 - g)
  where
    c = (eccMax - 1) / (1 + 1 / k)
    g = min f (eccMax - 0.02) - 1

vBest :: Double -> Double                     -- パワー F·v が最大になる速さ（ヒルの式から）
vBest k = sqrt (k * k + k) - k

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

graph :: Float -> Float -> Float -> Float -> Double -> Double -> Double -> Double -> G
graph x y w h x0 x1 y0 y1 = G x y w h x0 x1 y0 y1

unitPos :: Double -> Double -> Double -> Float
unitPos v a b = d2f (clampv ((v - a) / (b - a)) 0 1)   -- 枠からはみ出さない

gX, gY :: G -> Double -> Float
gX g v = gx g + unitPos v (gx0 g) (gx1 g) * gw g
gY g v = gy g + gh g - unitPos v (gy0 g) (gy1 g) * gh g

-- 枠・目もりの線・数字・軸の名前（単位つき）
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures [plotPanel g xt yt, plotNames g xl yl xt yt]

plotPanel :: G -> [Double] -> [Double] -> Picture
plotPanel g xt yt = Pictures
  [ Color (col panelC) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Pictures [ vLine g (col faintC) 1 v | v <- xt ]
  , Pictures [ hLine g (col faintC) 1 v | v <- yt ]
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
               | w <= 2.3 = [(-0.5, -0.5), (0.5, -0.5), (0.5, 0.5), (-0.5, 0.5)]
               | otherwise = [(0, 0), (-0.8, -0.8), (0.8, -0.8), (0.8, 0.8), (-0.8, 0.8)]

-- (横の値, たての値) の列を折れ線に。横が枠の外の点は描かない
curveXY :: G -> Color -> Float -> [(Double, Double)] -> Picture
curveXY g c sw ps = Color c (polyline sw [ (gX g x, gY g y) | (x, y) <- ps, isFin y, x >= gx0 g, x <= gx1 g ])

-- 関数 fn(x) を n 点で描く（NaN のところは描かない）
fnCurve :: G -> Color -> Float -> Int -> (Double -> Double) -> Picture
fnCurve g c sw n fn = curveXY g c sw [ (x, fn x) | i <- [0 .. n], let x = gx0 g + (gx1 g - gx0 g) * i2d i / i2d n ]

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

noteS :: Float -> String -> Float -> Float -> RGB -> Picture -- 大きさ sz の文字
noteS sz s x y c = say s x y sz (col c)

notes :: Float -> Float -> Float -> RGB -> [String] -> Picture -- 何行かの説明（行の間隔 lead）
notes x y lead c ls = Pictures [ note s x (y + lead * i2f i) c | (i, s) <- zip [0 ..] ls ]

-- 左上の見出しと操作の説明（操作は 4 つの空白で区切って書く。幅に合わせて、その切れ目で折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [say t 30 36 20 (col inkC), notes 30 60 18 dimC (wrapText (envW env - 60) s)]

wrapText :: Float -> String -> [String]
wrapText w = go "" . items
  where
    items s = case breakGap s of
      (a, "") -> [a]
      (a, b) -> a : items (dropWhile (== ' ') b)
    breakGap s = if null s || take 4 s == "    " then ("", s) else let (a, b) = breakGap (drop 1 s) in (take 1 s ++ a, b)
    go cur [] = [cur | not (null cur)]
    go cur (it : its)
      | null cur = go it its
      | textW (cur ++ "    " ++ it) 14 <= w = go (cur ++ "    " ++ it) its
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

-- w × h の画素の絵（1 行目が上）を、左上 (x, y)・大きさ bw × bh に置く（view の中の上下の反転を元にもどす）
imageTL :: Float -> Float -> Float -> Float -> Int -> Int -> Picture -> Picture
imageTL x y bw bh w h pic = Translate (x + bw / 2) (y + bh / 2) (Scale (bw / i2f w) (negate bh / i2f h) pic)

-- 矢印（太さ wt、頭の長さ hs）。0.5 より短ければ描かない
arrowLine :: Float -> Float -> (Float, Float) -> (Float, Float) -> Picture
arrowLine wt hs (x1, y1) (x2, y2)
  | len > 0.5 = Pictures [thickLine wt (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6), Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)]]
  | otherwise = Blank
  where
    len = dist2 (x1, y1) (x2, y2)
    (ux, uy) = ((x2 - x1) / len, (y2 - y1) / len)

-- 中心 (x, y)、横と縦の半径 rx, ry、傾き a のだ円の輪郭の点
ellipsePts :: Float -> Float -> Float -> Float -> Float -> [(Float, Float)]
ellipsePts x y rx ry a = [ (x + p * cos a - q * sin a, y + p * sin a + q * cos a) | k <- [0 .. 48 :: Int], let t = 2 * pi * i2f k / 48, let p = rx * cos t, let q = ry * sin t ]

mousePx :: Env -> (Float, Float)              -- マウスの位置（p5.js の mouseX, mouseY）
mousePx env = let (mx, my) = envMouse env in (mx + envW env / 2, envH env / 2 - my)

toyNote :: Env -> Picture                     -- 左下の 1 行
toyNote env = note "a model for learning - not for diagnosis or health decisions" 30 (envH env - 14) dimC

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
drawSelfTest env rs = say (selfTestLine rs) (envW env - 210) (envH env - 14) 14 (col (if all snd rs then grnC else redC))
