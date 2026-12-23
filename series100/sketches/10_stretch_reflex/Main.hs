-- ============================================
-- 10 伸張反射とふるえ ─ 筋が急に伸ばされると、脊髄を通る反射がその筋を縮める。伸びをもどそうとする「負のフィードバック」。
-- ただし、信号が脊髄まで行って帰るのに時間がかかる（遅れ D）。強く効かせすぎると、もどす力がタイミングを外して、ふるえになる。
-- 模型：I·θ'' + b·θ' + k·θ = −Gs·tanh(G·θ(t − D)/Gs)。G = 反射の強さ、Gs = 反射が出せるトルクの上限。RK4、dt = 1 ms（遅れの途中の値は直線でつなぐ）
-- 境目のゲイン：s = iω を入れた式 k − I·ω² + i·b·ω + G·e^(−iωD) = 0 から計算できる（フィードバックと遅れはシリーズ 20・51）
-- ↑ ↓ 反射の強さ G　← → 遅れ D　スペース／クリック たたく　0 もとにもどす　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.List (foldl')
import qualified Data.Vector.Unboxed as U
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

in10, b10, k10, gSat10, dt10 :: Double
in10 = 0.003                                  -- ★ 手の回りにくさ [kg·m²]
b10 = 0.04                                    -- ★ ねばり [N·m·s/rad]
k10 = 1.5                                     -- ★ ばね [N·m/rad]
gSat10 = 1.2                                  -- 反射のトルクの上限 [N·m]
dt10 = 0.001                                  -- きざみ [s]

-- 角度と角速度、過去の角度（1 ms ごと、256 ms ぶん。新しい順：i 番目は、今のきざみの終わりから i + 1 ミリ秒前）
data Loop = Loop !S2 !(U.Vector Double)

data World = World { wGain :: !Double, wDelay :: !Int, wLoop :: !Loop, wTick :: !Int, wHist :: ![(Double, Double)], wAcc, wClock, wTap :: !Double }   -- 記録 =（いまの角度、遅れて届く角度）。新しい順

world0 :: World
world0 = tap10 (World 0.8 30 newLoop 0 [] 0 0 0)

main :: IO ()
main = runSketch (sketch "100-10 Stretch reflex and tremor" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure world0
  , skStep  = step
  , skDraw  = draw
  , skEvent = event }

newLoop :: Loop
newLoop = Loop (S2 0 0) (U.replicate 256 0)

angleOf :: Loop -> Double
angleOf (Loop (S2 th _) _) = th

past10 :: Loop -> Int -> Double               -- back ミリ秒前の角度
past10 (Loop _ buf) back = ix buf (back - 1)

loopStep :: Double -> Int -> Double -> Loop -> Loop   -- 1 ms 進める。遅れ d は整数のミリ秒（2 以上）
loopStep g d ext (Loop y@(S2 th0 _) buf0) = Loop (rk4Step f 0 y dt10) buf
  where
    buf = U.cons th0 (U.take 255 buf0)
    d0 = U.unsafeIndex buf d                  -- θ(t − D) と、1 ms あとの θ(t + dt − D)
    d1 = U.unsafeIndex buf (d - 1)
    f t (S2 th om) = let late = d0 + (d1 - d0) * t / dt10 in S2 om ((ext - gSat10 * tanh (g * late / gSat10) - b10 * om - k10 * th) / in10)

-- 遅れ d [s] の境目：（角周波数、ゲイン）。角度の条件 arg(b·ω·i + I·ω² − k の向き) = ω·D を二分法で解く
critical10 :: Double -> (Double, Double)
critical10 d = (w, hypot (in10 * w * w - k10) (b10 * w))
  where
    w = go (0 :: Int) 1e-3 (pi / d)
    go k a b | k >= 70 = a
             | atan2 (b10 * m) (in10 * m * m - k10) - m * d > 0 = go (k + 1) m b
             | otherwise = go (k + 1) a m
      where m = (a + b) / 2

tap10 :: World -> World                       -- たたく：角速度を 9 rad/s 足す
tap10 w = let Loop (S2 th om) buf = wLoop w in w { wLoop = Loop (S2 th (om + 9)) buf, wTap = wClock w }

step :: Env -> Float -> World -> IO World
step _ dt w0 = pure $! let w = go w0 { wAcc = wAcc w0 + min 0.05 (realToFrac dt) * 0.5, wClock = wClock w0 + realToFrac dt } in if wClock w - wTap w > 6 then tap10 w else w   -- 半分の速さで見せる
  where
    go w | wAcc w < dt10 = w
         | otherwise = let l = loopStep (wGain w) (wDelay w) 0 (wLoop w)
                           n = wTick w + 1
                           !a = angleOf l
                           !p = past10 l (wDelay w)
                       in go w { wLoop = l, wTick = n, wAcc = wAcc w - dt10, wHist = if n `mod` 4 == 0 then take 750 ((a, p) : wHist w) else wHist w }

border10 :: [(Double, Double)]                -- 安定の地図の境目：（遅れ [ms]、ゲイン）
border10 = [ (d, snd (critical10 (d / 1000))) | d <- [10, 12 .. 80] ]

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Stretch reflex and tremor: feedback with a delay oscillates when it is too strong"
      ("Up/Down: reflex gain G = " ++ fmtN g 2 ++ " N m/rad    <- ->: delay D = " ++ show dms ++ " ms    Space / click: tap    0: reset    S: save    (half speed)")
  -- 左：手の絵と、反射の道
  , Color (col (70, 96, 90)) (Pictures (capLine 40 (60, cy) (cx, cy) : capLine 34 (cx, cy) (hx, hy) : [ capLine 11 (hx, hy) (hx + 62 * cos q, hy + 62 * sin q) | k <- [-1, 0, 1], let q = th + k * 0.09 ]))
  , Color (col inkC) (Pictures [thickLine 4 (60, cy) (cx, cy), thickLine 4 (cx, cy) (hx, hy), circleAt cx cy 18])
  , if abs f > 0.03 then let y0 = cy + (if f > 0 then -70 else 70) in Color (col orgC) (arrowLine 5 11 (cx + 110, y0) (cx + 110, y0 + f * 60)) else Blank
  , note "push of the reflex" (cx + 126) (cy - 84) orgC
  , noteS 15 ("angle now " ++ fmtN (angleOf (wLoop w) * 57.2958) 1 ++ " deg") 60 150 skyC
  , noteS 15 ("angle the spinal cord sees (" ++ show dms ++ " ms old) " ++ fmtN late 1 ++ " deg") 60 174 vioC
  , noteC 14 "muscle sensor -> spinal cord -> muscle" 230 424 dimC
  -- 左下：時間変化
  , plotAxes gA "time (s), right = now" "angle (deg): blue = now, violet = arrives late" [-3, -2, -1, 0] [-60, -30 .. 60]
  , Pictures [ curveXY gA (col c) sw [ (i2d (negate i) * 0.004, sel h * 57.2958) | (i, h) <- zip [1 ..] (wHist w) ] | (sel, c, sw) <- [(snd, vioC, 1.5), (fst, skyC, 2.5)] ]
  -- 右：安定の地図
  , plotAxes gM "delay D (ms)" "reflex gain G (N m/rad)" [10, 20 .. 80] [0 .. 4]
  , Color (colA 45 redC) (Pictures [ Polygon [(gX gM a, gy gM), (gX gM b, gy gM), (gX gM b, gY gM p), (gX gM a, gY gM q)] | ((a, q), (b, p)) <- zip border10 (drop 1 border10) ])
  , curveXY gM (col redC) 3 border10
  , noteS 16 "tremor (keeps oscillating)" (gx gM + 170) (gy gM + 90) redC, noteS 16 "settles" (gx gM + 40) (gy gM + gh gM - 30) grnC
  , dotAt gM yelC 14 (i2d dms) g
  , noteS 15 ("border gain (computed) " ++ fmtN gc 2 ++ ", now " ++ fmtN ratio 2 ++ " x of it") 780 550 inkC
  , noteS 15 verdict 780 576 hue
  , note ("frequency at the border (computed) " ++ fmtN (wc / 2 / pi) 1 ++ " Hz") 780 604 inkC
  , note ("size of the swing now " ++ fmtN (amp * 57.2958) 1 ++ " deg") 780 624 inkC
  , notes 780 652 19 dimC ["The longer the delay, the weaker the reflex that", "starts a tremor. This is one delayed loop only;", "real tremors have many causes, and this model", "cannot explain any illness"]
  , toyNote env, drawSelfTest env selfTest ]
  where
    g = wGain w
    dms = wDelay w
    (wc, gc) = critical10 (i2d dms / 1000)
    ratio = g / gc
    amp = foldl' (\m (a, _) -> max m (abs a)) 0 (take 200 (wHist w))
    late = past10 (wLoop w) dms * 57.2958
    (cx, cy) = (200, 300)
    th = d2f (clampv (angleOf (wLoop w)) (-1) 1)
    (hx, hy) = (cx + 190 * cos th, cy + 190 * sin th)
    f = d2f (negate gSat10 * tanh (g * clampv (past10 (wLoop w) dms) (-1) 1 / gSat10))
    gA = graph 80 480 600 190 (-3) 0 (-60) 60
    gM = graph 780 150 450 330 10 80 0 4.5
    (verdict, hue) | ratio < 0.95 = ("-> after a tap, the swing dies out", grnC)
                   | ratio > 1.05 = ("-> the tremor goes on (limited reflex force)", redC)
                   | otherwise = ("-> just at the border", yelC)

event :: Env -> Event -> World -> IO World
event env ev w = case (clickOf env ev, keyOf ev) of
  (Just _, _) -> pure (tap10 w)
  (_, Just (KC ' ')) -> pure (tap10 w)
  (_, Just KU) -> pure w { wGain = min 4.4 (roundTo 2 (wGain w + 0.1)) }
  (_, Just KD) -> pure w { wGain = max 0 (roundTo 2 (wGain w - 0.1)) }
  (_, Just KR) -> pure w { wDelay = min 80 (wDelay w + 5) }
  (_, Just KL) -> pure w { wDelay = max 10 (wDelay w - 5) }
  (_, Just (KC '0')) -> pure (tap10 w { wGain = 0.8, wDelay = 30, wLoop = newLoop, wHist = [] })
  (_, Just (KC 's')) -> saveSvg "stretch_reflex" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. ↑ で G を上げていこう。ふるえがつづき始める G は、赤い線（計算した境目）と合う？
-- 2. G はそのままで → を押し、遅れだけを長くしよう。何 ms でふるえ始める？
-- 3. ふるえているとき、紫（遅れて届く角度）は空色の波のどこに来ている？ 「もどす力」が「押す力」になる瞬間をさがそう
-- 4. ★ b10（ねばり）を 2 倍にすると、赤い線は上がる？ 下がる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("境目のゲインと周波数は、特性方程式を満たす（遅れ 20・40・80 ms、1e-9 以内）", all charEq [20, 40, 80])
  , ("境目の 0.6 倍：ゆれはおさまる（4 秒で 1/100 以下）", mx lo 3500 4000 < 1e-4 && mx lo 0 100 > 0.005)
  , ("境目の 1.4 倍：ゆれは大きくなって、つづく", mx hi 5000 6000 > 10 * 0.01 && mx hi 5000 5500 > 0.8 * mx hi 4000 4500)
  , ("境目の近くでの振動の周波数 " ++ fmtN fr 2 ++ " Hz ≒ 計算 " ++ fmtN (wc / 2 / pi) 2 ++ " Hz（5 % 以内）", length z > 5 && abs (fr / (wc / 2 / pi) - 1) < 0.05)
  , ("遅れが長いほど、境目のゲインは低い（10〜80 ms）", length border10 == 36 && and (zipWith (\(_, a) (_, b) -> b < a) border10 (drop 1 border10)))
  , ("反射がなければ（G = 0）、ばねとねばりだけでおさまる", mx (runLoop 0 3000) 2500 3000 < 1e-4) ]
  where
    -- 遅れ 30 ms で n ミリ秒動かしたときの角度の列（はじめに 0.01 rad ずらす）
    runLoop g n = U.unfoldrExactN n (\l -> let l' = loopStep g 30 0 l in (angleOf l', l')) (Loop (S2 0.01 0) (U.replicate 256 0))
    mx a i j = U.maximum (U.map abs (U.slice i (j - i) a))
    charEq ms = let d = ms / 1000
                    (w, g) = critical10 d
                in hypot (k10 - in10 * w * w + g * cos (w * d)) (b10 * w - g * sin (w * d)) <= 1e-9 && w > 1
    (wc, gc) = critical10 0.03
    lo = runLoop (0.6 * gc) 4000
    hi = runLoop (1.4 * gc) 6000
    edge = runLoop (1.03 * gc) 5000
    z = [ k | k <- [2000 .. 4998], edge U.! k <= 0, edge U.! (k + 1) > 0 ]
    fr = 1000 * i2d (length z - 1) / i2d (lastOr 0 z - headOr 0 z)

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

-- 配列の i 番目（なければ 0）
ix :: U.Vector Double -> Int -> Double
ix v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

lastOr :: a -> [a] -> a
lastOr d xs = if null xs then d else last xs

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

-- ---- 古典的な 4 次のルンゲ–クッタ法（きざみ dt は固定）。状態は 2 つの数（「角度と角速度」か「活動と長さ」）
data S2 = S2 !Double !Double

rk4Step :: (Double -> S2 -> S2) -> Double -> S2 -> Double -> S2
rk4Step f t y@(S2 a b) dt = S2 (a + dt * (p1 + 2 * p2 + 2 * p3 + p4) / 6) (b + dt * (q1 + 2 * q2 + 2 * q3 + q4) / 6)
  where
    S2 p1 q1 = f t y
    S2 p2 q2 = f (t + 0.5 * dt) (S2 (a + 0.5 * dt * p1) (b + 0.5 * dt * q1))
    S2 p3 q3 = f (t + 0.5 * dt) (S2 (a + 0.5 * dt * p2) (b + 0.5 * dt * q2))
    S2 p4 q4 = f (t + dt) (S2 (a + dt * p3) (b + dt * q3))
{-# INLINE rk4Step #-}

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

-- 左クリックの位置（p5.js の mouseX, mouseY）
clickOf :: Env -> Event -> Maybe (Float, Float)
clickOf env ev = case ev of
  EventKey (MouseButton LeftButton) Down _ (mx, my) -> Just (mx + envW env / 2, envH env / 2 - my)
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

noteC, noteR :: Float -> String -> Float -> Float -> RGB -> Picture   -- 中央揃え・右揃えの文字（大きさ sz）
noteC sz s x y c = sayC s x y sz (col c)
noteR sz s x y c = sayR s x y sz (col c)

toyNote :: Env -> Picture                     -- 左下の 1 行
toyNote env = note "a model for learning - not for diagnosis or health decisions" 30 (envH env - 14) dimC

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
drawSelfTest env rs = say (selfTestLine rs) (envW env - 210) (envH env - 14) 14 (col (if all snd rs then grnC else redC))
