-- ============================================
-- 08 関節はてこ ─ ひじを曲げる筋は、関節のすぐ近く（約 4 cm）に付いている。手は 35 cm 先。だから、手の荷物の何倍もの力が筋に必要になる。
-- トルク = 力 × うで（回転の中心から、力の線までの距離）。筋のうで r は、筋の長さ Lm を角度で微分したもの：r = h·d·sinθ / Lm
-- つり合い：F筋 × r = 荷物 × (L·sinθ) + 前腕の重さ × (Lc·sinθ)。上腕は鉛直、θ はひじの内側の角度（180° = まっすぐ）
-- 前腕が水平で前腕の重さを無視すれば「荷物 × 前腕の長さ ÷ 筋のうで」。てこ・力のつり合いはシリーズ 24、関節の角度と手先の位置はシリーズ 21
-- ドラッグ ひじの角度　↑ ↓ 荷物　← → 筋の付く位置 d　M 前腕の重さ ON/OFF　A 自動　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.List (find, foldl')
import Data.Maybe (fromMaybe)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

hUp08, lFa08, lCm08, mFa08, g08 :: Double
hUp08 = 0.30                                  -- ★ 筋の上の付け根（ひじから上腕にそって）[m]
lFa08 = 0.35                                  -- ★ ひじ〜荷物 [m]
lCm08 = 0.15                                  -- ★ ひじ〜前腕の重心 [m]
mFa08 = 1.5                                   -- ★ 前腕と手の質量 [kg]
g08 = 9.81

data World = World { wTh :: !Double, wLoad :: !Double, wIns :: !Double, wOwn, wAuto :: !Bool }   -- ひじの角度 [°]、荷物 [kg]、筋の付く位置 d [m]、前腕の重さ、自動

main :: IO ()
main = runSketch (sketch "100-08 The joint is a lever" (World 90 5 0.04 True True))
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure (World 90 5 0.04 True True)
  , skStep  = \env _ w -> pure (if wAuto w then w { wTh = 95 + 50 * sin (i2d (envFrame env) / 60 * 0.6) } else w)
  , skDraw  = draw
  , skEvent = event }

rad :: Double -> Double
rad deg = deg * pi / 180

musLen, momArm :: Double -> Double -> Double  -- 角度 [°] と付く位置 d → 筋の長さ（余弦定理）、筋のうで r [m]
musLen deg d = sqrt (hUp08 * hUp08 + d * d - 2 * hUp08 * d * cos (rad deg))
momArm deg d = hUp08 * d * sin (rad deg) / musLen deg d

gravTq :: Double -> Double -> Bool -> Double  -- 重さが下げようとするトルク [N·m]
gravTq deg kg own = kg * g08 * lFa08 * s + (if own then mFa08 * g08 * lCm08 * s else 0)
  where s = sin (rad deg)

musForce :: Double -> Double -> Double -> Bool -> Double   -- つり合いに必要な筋の力 [N]
musForce deg kg d own = gravTq deg kg own / momArm deg d

jointForce :: Double -> Double -> Double -> Bool -> (Double, Double)   -- ひじの関節面が前腕を押す力 [N]（x 右、y 上）。前腕にかかる力の和が 0 になるように決まる
jointForce deg kg d own = (negate f * ux, negate f * uy + (kg + (if own then mFa08 else 0)) * g08)
  where
    f = musForce deg kg d own
    len = musLen deg d
    ux = negate (d * sin (rad deg)) / len
    uy = (hUp08 - d * cos (rad deg)) / len

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "The joint is a lever: the muscle pulls many times harder than the load in the hand"
      ("Drag: elbow angle " ++ fmtN th 0 ++ " deg    Up/Down: load " ++ showNum kg ++ " kg    <- ->: insertion d = " ++ fmtN (d * 100) 1 ++ " cm    M: forearm weight " ++ onOff own ++ "    A: automatic " ++ onOff (wAuto w) ++ "    S: save")
  -- 左：うでの絵（1 m = 850 ピクセル）
  , Color (col (70, 96, 90)) (Pictures [capLine 38 (ex, 150) (ex, ey), capLine 30 (ex, ey) (hx, hy)])
  , Color (col inkC) (Pictures [thickLine 5 (ex, 150) (ex, ey), thickLine 5 (ex, ey) (hx, hy)])
  , Color (col (150 + 105 * hot, 100 + 50 * hot, 84)) (capLine (10 + 8 * hot) (ox + 10, oy) (ix', iy'))      -- 筋
  , Color (col inkC) (circleAt ex ey 26), Color (col bgC) (circleAt ex ey 12)
  , Color (col skyC) (rectTL (hx - s / 2) (hy - 4) s s), note (showNum kg ++ " kg") (hx + s / 2 + 8) (hy + s / 2 + 4) skyC
  -- 力の矢印（1 N = 0.12 ピクセル、荷物も同じ縮尺）と、うで
  , Color (col orgC) (arrowLine 4 11 (ix', iy') (ix' + ux * d2f f * ks, iy' + uy * d2f f * ks))
  , Color (col skyC) (arrowLine 4 9 (hx, hy + s) (hx, hy + s + 20 + d2f wt * ks))
  , Color (col vioC) (arrowLine 4 10 (ex, ey) (ex + d2f jx * ks, ey - d2f jy * ks))
  , Color (col yelC) (thickLine 3 (ex, ey) (ox - ux * q, oy - uy * q))                                       -- ひじから筋の線に下ろした垂線
  , notes (ex - 190) (ey + 50) 20 yelC ["moment arm r", fmtN (r * 100) 1 ++ " cm (yellow)"]
  , noteS 15 ("muscle " ++ fmtN f 0 ++ " N") 60 320 orgC, note ("force on the joint " ++ fmtN (hypot jx jy) 0 ++ " N") 60 612 vioC
  , Color (col dimC) (arcLine 1.5 ex ey 45 (-pi / 2) (-pi / 2 + d2f t)), note (fmtN th 0 ++ " deg") (ex + 50) (ey - 28) dimC
  -- 右上：数値
  , noteS 18 ("load " ++ fmtN wt 0 ++ " N  ->  muscle force " ++ fmtN f 0 ++ " N") 680 150 inkC
  , noteS 24 (if wt > 0 then fmtN (f / wt) 1 ++ " times the load" else "no load: only the forearm") 680 184 yelC
  , note ("down: " ++ fmtN wt 0 ++ " N x " ++ fmtN (lFa08 * sin t) 3 ++ " m" ++ (if own then " + " ++ fmtN (mFa08 * g08) 1 ++ " N x " ++ fmtN (lCm08 * sin t) 3 ++ " m" else "") ++ " = " ++ fmtN (gravTq th kg own) 1 ++ " N m") 680 216 dimC
  , note ("up:   " ++ fmtN f 0 ++ " N x " ++ fmtN r 4 ++ " m = " ++ fmtN (f * r) 1 ++ " N m (balance)") 680 238 dimC
  -- 右下：角度との関係
  , plotAxes g1 "" "moment arm r (cm), largest near 90 deg" xt [0, 2, 4, 6]
  , fnCurve g1 (col yelC) 2.5 510 (\a -> momArm a d * 100), dotAt g1 inkC 11 th (r * 100)
  , plotAxes g2 "inner elbow angle (deg), 180 = straight" "muscle force (N, orange); torque of the weight (blue)" xt [0, tp / 2, tp]
  , fnCurve g2 (colA 150 skyC) 1.5 510 (\a -> gravTq a kg own / tm * tp), fnCurve g2 (col orgC) 2.5 510 (\a -> musForce a kg d own), dotAt g2 inkC 11 th f
  , notes 680 730 18 dimC ["Both lever arms are proportional to sin(angle), so the force", "hardly depends on the angle (in this model)"]
  , toyNote env, drawSelfTest env selfTest ]
  where
    World th kg d own _ = w
    f = musForce th kg d own
    r = momArm th d
    wt = kg * g08
    (jx, jy) = jointForce th kg d own
    t = rad th
    (ex, ey, sc) = (250, 470, 850) :: (Float, Float, Float)
    along a = (ex + d2f (a * sin t) * sc, ey - d2f (a * cos t) * sc)   -- 前腕の上の、ひじから a [m] の点
    (hx, hy) = along lFa08
    (ix', iy') = along d
    (ox, oy) = (ex, ey - d2f hUp08 * sc)
    hot = d2f (clampv (f / 1500) 0 1)
    s = 22 + d2f kg * 2.2
    ks = 0.12
    lp = d2f (musLen th d) * sc
    (ux, uy) = ((ox - ix') / lp, (oy - iy') / lp)
    q = (ox - ex) * ux + (oy - ey) * uy
    xt = [30, 60, 90, 120, 150, 170]
    g1 = graph 720 290 510 150 30 170 0 (if d > 0.058 then 10 else 6)
    fmx = foldl' max 1 [ musForce a kg d own | a <- [30 .. 170] ]
    tp = fromMaybe 20000 (find (>= fmx) [200, 500, 1000, 2000, 5000, 10000])
    g2 = graph 720 520 510 150 30 170 0 tp
    tm = let v = gravTq 90 kg own in if v > 0 then v else 1

onOff :: Bool -> String
onOff b = if b then "ON" else "OFF"

event :: Env -> Event -> World -> IO World
event env ev w = case (ev, keyOf ev) of
  (EventMotion _, _) | envDown env && mx <= 660 -> let a = atan2 (realToFrac mx - 250) (negate (realToFrac my - 470)) * 180 / pi in pure w { wAuto = False, wTh = clampv (if a < 0 then 170 else a) 30 170 }
  (_, Just KU) -> pure w { wLoad = min 20 (wLoad w + 1) }
  (_, Just KD) -> pure w { wLoad = max 0 (wLoad w - 1) }
  (_, Just KR) -> pure w { wIns = min 0.08 (roundTo 3 (wIns w + 0.005)) }
  (_, Just KL) -> pure w { wIns = max 0.02 (roundTo 3 (wIns w - 0.005)) }
  (_, Just (KC 'm')) -> pure w { wOwn = not (wOwn w) }
  (_, Just (KC 'a')) -> pure w { wAuto = not (wAuto w) }
  (_, Just (KC 's')) -> saveSvg "joint_lever" env (draw env w) >> pure w
  _ -> pure w
  where (mx, my) = mousePx env

-- ---------- やってみよう ----------
-- 1. M で前腕の重さをなくし、θ = 90° にしよう。筋の力は荷物の何倍？ 35 ÷ 4 とくらべると？
-- 2. → で筋の付く位置を 2 倍の 8 cm にすると、力はどうなる？ それなら、なぜ体はそうなっていない？（同じ角度を動かすのに必要な筋の縮み）
-- 3. 荷物を 0 にしても筋の力は 0 にならない。何を支えている？
-- 4. 紫の矢印は関節の面が受ける力。荷物よりずっと大きいのはなぜ？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("水平・前腕の重さなし：筋の力 = 荷物 × 前腕の長さ ÷ 筋のうで（" ++ fmtN f 1 ++ " N、1e-9 以内）", near f (w * 0.35 / a) 1e-9 && near (momArm 90 0.04) a 1e-12)
  , ("筋の力は荷物の " ++ fmtN (f / w) 1 ++ " 倍", f / w > 8 && f / w < 10)
  , ("筋のうで = 筋の長さを角度で微分したもの（全部の角度で 1e-7 m 以内）", foldl' max 0 [ abs ((musLen (d + h) 0.04 - musLen (d - h) 0.04) / (2 * h * pi / 180) - momArm d 0.04) | d <- [30, 35 .. 170] ] < 1e-7)
  , ("外積で計算した筋のトルク = 重さのトルク（1e-9 N·m 以内）", foldl' max 0 (map crossErr [30, 37 .. 170]) < 1e-9 && gravTq 90 8 True > 20)
  , ("前腕にかかる力の和 = 0（関節の力をふくめて）。関節の力は荷物より大きい", near (jx + f9 * (-0.04 / l9)) 0 1e-9 && near (jy + f9 * (0.30 / l9) - (5 + mFa08) * g08) 0 1e-9 && hypot jx jy > 5 * w)
  , ("120° → 60° に曲げるときの筋の仕事 = 荷物の位置エネルギーの増え分（" ++ fmtN (w * hgt) 2 ++ " J）", near work (w * hgt) 1e-4)
  , ("付く位置が遠いほど、必要な力は小さい", musForce 90 5 0.08 False < 0.55 * f && musForce 90 5 0.02 False > 1.9 * f) ]
  where
    -- 前腕が水平（θ = 90°）、前腕の重さなし：荷物 × 前腕の長さ ÷ 筋のうで
    a = 0.30 * 0.04 / sqrt (0.09 + 0.0016)
    w = 5 * g08
    f = musForce 90 5 0.04 False
    h = 1e-5
    crossErr d = let len = musLen d 0.05
                     fm = musForce d 8 0.05 True
                     px = 0.05 * sin (rad d)
                     py = 0.05 * cos (rad d)
                 in abs (px * fm * (hUp08 - py) / len - py * fm * negate px / len - gravTq d 8 True)
    (jx, jy) = jointForce 90 5 0.04 True
    l9 = musLen 90 0.04
    f9 = musForce 90 5 0.04 True
    n = 4000 :: Int
    work = foldl' (+) 0 [ musForce d 5 0.04 False * momArm d 0.04 * (60 / i2d n * pi / 180) | k <- [0 .. n - 1], let d = 120 - 60 * (i2d k + 0.5) / i2d n ]
    hgt = lFa08 * (cos (pi / 3) - cos (2 * pi / 3))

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

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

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

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

-- 端の丸い太い線（体・うで・足を描く）
capLine :: Float -> (Float, Float) -> (Float, Float) -> Picture
capLine w a@(x1, y1) b@(x2, y2) = Pictures [thickLine w a b, circleAt x1 y1 w, circleAt x2 y2 w]

-- 矢印（太さ wt、頭の長さ hs）。0.5 より短ければ描かない
arrowLine :: Float -> Float -> (Float, Float) -> (Float, Float) -> Picture
arrowLine wt hs (x1, y1) (x2, y2)
  | len > 0.5 = Pictures [thickLine wt (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6), Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)]]
  | otherwise = Blank
  where
    len = dist2 (x1, y1) (x2, y2)
    (ux, uy) = ((x2 - x1) / len, (y2 - y1) / len)

-- 角度 a0 〜 a1 [rad]（右が 0、下が正 = p5.js の arc と同じ）の、半径 r・太さ wt の弧
arcLine :: Float -> Float -> Float -> Float -> Float -> Float -> Picture
arcLine wt x y r a0 a1 = thickPath wt [ (x + r * cos a, y + r * sin a) | k <- [0 .. 24 :: Int], let a = a0 + (a1 - a0) * i2f k / 24 ]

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
