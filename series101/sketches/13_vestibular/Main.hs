-- ============================================
-- 13 回転を感じる（半規管） ─ 内耳の半規管は、液の入った輪。頭が回り始めると、液は慣性で取り残され、
-- 仕切りの膜（クプラ）を押して曲げる。同じ速さで回りつづけると、膜はゆっくり元にもどり、信号は消える。
-- 止まると、液だけが動きつづけ、反対向きに回っているような信号が出る。
-- モデル：強く減衰したばね  y'' + (1/T1 + 1/T2)·y' + y/(T1·T2) = α / T2（α = 頭の角加速度、T1 = 5 秒、T2 = 5 ms）
-- y は「感じている回転の速さ」[°/秒]。RK4、dt = 1 ms。目の反射（前庭動眼反射）は、y と逆向きに目を動かして景色のぶれを打ち消す。
-- スペース 回す／止める　H 首をふる（1 Hz）　← → 回す速さ　↑↓ T1　F 早送り　R 最初から　S 画面を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.List (foldl', scanl')
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

t2v, dtv, rest13, sens13 :: Double
t2v = 0.005                                   -- 速い時定数 T2 [秒]（液の慣性と粘りで決まる。ミリ秒の桁）
dtv = 0.001                                   -- RK4 の刻み [秒]
rest13 = 90                                   -- ★ じっとしているときの神経の発火の速さ [回/秒]
sens13 = 0.5                                  -- ★ 1 °/秒あたりの発火の変化 [回/秒]

-- 角加速度 α を直接使わずに、頭の速さ om [°/秒] だけで計算できる形：y' = z + om/T2 − a·y、z' = −b·y（a = 1/T1 + 1/T2、b = 1/(T1·T2)）
canalStep :: Double -> Double -> S2 -> S2     -- 時定数 T1、速さ om で 1 刻み進める（sA = y、sB = z）
canalStep t1 om s = rk4Step (\(S2 y z) u -> S2 (z + u / t2v - a * y) (negate b * y)) s om dtv
  where a = 1 / t1 + 1 / t2v
        b = 1 / (t1 * t2v)

canalExact :: Double -> Double -> Double -> Double   -- 速さが 0 → om に急に変わったときの厳密な答え
canalExact t om t1 = ((om * t1) / (t1 - t2v)) * (exp (negate t / t1) - exp (negate t / t2v))

nerveRate :: Double -> Double -> Double       -- sg = +1：右の半規管、−1：左の半規管
nerveRate y sg = max 0 (rest13 + sg * sens13 * y)

eyeStep :: Double -> Double -> Double         -- ゆっくり逆へ動き、はしまで来たらすばやくもどる
eyeStep e0 y = let e = e0 - y * dtv in if abs e > 14 then negate (signum e) * 6 else e

data Sample = Sample { hT, hOm, hY, hEye :: !Double }   -- 50 ms ごとの記録

-- wCan = 半規管の状態、wHead = 頭の向き [°]、wEye = 目の向き [°]、wHist = 記録（新しい順、40 秒ぶん）、wShakeT = 首をふり始めてからの時間
data World = World { wT1 :: !Double, wSpin, wShake :: !Bool, wSpd :: !Double, wFast :: !Bool, wCan :: !S2, wTm, wHead, wEye :: !Double, wHist :: [Sample], wShakeT :: !Double }

restart :: World -> World
restart w = w { wCan = S2 0 0, wTm = 0, wHead = 0, wEye = 0, wHist = [], wSpin = True, wShake = False, wShakeT = 0 }

start13 :: World
start13 = restart (World 5 False False 60 False (S2 0 0) 0 0 0 [] 0)

headSpeed :: World -> Double
headSpeed w | wShake w = 100 * sin (2 * pi * wShakeT w)
            | wSpin w = wSpd w
            | otherwise = 0

main :: IO ()
main = runSketch (sketch "101-13 Vestibular system" start13)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure start13
  , skStep  = \_ dt w -> pure (step (jsRound (min (realToFrac dt * 1000) 50 * (if wFast w then 4 else 1))) w)
  , skDraw  = draw
  , skEvent = event }

step :: Int -> World -> World
step n w0 = w1 { wHist = forceList (takeWhile (\h -> hT h >= wTm w1 - 40) (wHist w1)) }
  where
    w1 = foldl' (\w _ -> tick w) w0 [1 .. n]
    tick w = w { wShakeT = if wShake w then wShakeT mid + dtv / 2 else wShakeT w, wCan = can, wHead = angle (wHead w + om * dtv), wEye = eye, wTm = t
               , wHist = if jsRound (t * 1000) `mod` 50 == 0 then Sample t om (sA can) eye : wHist w else wHist w }
      where mid = if wShake w then w { wShakeT = wShakeT w + dtv / 2 } else w   -- 刻みのまん中の時刻の速さを使う
            om = headSpeed mid
            can = canalStep (wT1 w) om (wCan w)
            eye = eyeStep (wEye w) (sA can)
            t = wTm w + dtv
    angle v = if v >= 360 then v - 360 else if v <= -360 then v + 360 else v

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Feeling rotation: only at the start, and just after the stop"
      ("Space: spin / stop | H: shake the head (1 Hz) | Left / Right: speed | Up / Down: T1 | F: speed-up (x" ++ (if wFast w then "4" else "1") ++ ") | R: restart | S: save")
  -- 左：上から見た頭と半規管
  , Translate 220 270 (turned (wHead w) headTop)
  , note ("head from above (" ++ fmtN om 0 ++ " deg/s, + = clockwise)") 60 124 inkC
  , notes 60 424 19 dimC ["teal rings = canals, coral = membrane bent", "by the fluid, gold = pupils (move slowly", "against the head)"]
  , noteS 16 ("felt rotation y = " ++ fmtN y 0 ++ " deg/s") 60 490 coralC
  , nerve 518 "right" coralC (nerveRate y 1)
  , nerve 558 "left" tealC (nerveRate y (-1))
  , Color (col inkC) (Pictures [ lineW 1 (60 + d2f rest13 * 1.2, q) (60 + d2f rest13 * 1.2, q + 17) | q <- [521, 561] ])
  , note ("line = at rest (" ++ showNum rest13 ++ " /s)") 60 596 dimC
  , note ("time constant T1 = " ++ fmtN (wT1 w) 1 ++ " s (membrane returns)") 60 626 inkC
  , notes 60 656 20 goldC message
  -- 右：時間のグラフ（40 秒）
  , plotAxes g1 "" "true head speed (gold) and canal signal y (coral) [deg/s]" [] [-100, 0, 100]
  , hLine g1 lineC 1 0
  , curve g1 goldC 2 hOm
  , curve g1 coralC 2.5 hY
  , plotAxes g2 "" "firing rate of the nerves [/s] (right = coral, left = teal)" [] [0, 90, 180]
  , curve g2 coralC 2 (\h -> nerveRate (hY h) 1)
  , curve g2 tealC 2 (\h -> nerveRate (hY h) (-1))
  , plotAxes g3 "" "angle of the eyes in the dark [deg] (slowly back, then a quick jump)" [] [-15, 0, 15]
  , hLine g3 lineC 1 0
  , curve g3 goldC 1.8 hEye
  , Pictures [ sayC (fmtN (ta + q) 0 ++ " s") (gX g3 (ta + q)) 656 14 (col dimC) | q <- [0, 10 .. 40] ]
  , notes x0 690 20 dimC ["in a real brain the eye reflex lasts longer than T1, and in the light", "vision helps it too. A model for learning; it cannot judge dizziness"]
  , drawSelfTest env selfTest ]
  where
    om = headSpeed w
    y = sA (wCan w)
    r = 112
    headTop = Pictures (Color (col dimC) (Pictures [ellipseRing 3 0 0 (2 * r) (2.2 * r), lineW 3 (-12, -1.09 * r) (0, -1.24 * r), lineW 3 (12, -1.09 * r) (0, -1.24 * r)]) : map side [-1, 1])
    side s = Pictures                         -- 目（眼球の中で瞳が動く）と、左右の半規管
      [ Color (col panelC) (ellipseAt (s * 36) (-r * 0.78) 34 26)
      , Color (col dimC) (ellipseRing 1.5 (s * 36) (-r * 0.78) 34 26)
      , Color (col goldC) (circleAt (s * 36 + d2f (wEye w) * 0.7) (-r * 0.78) 13)
      , Color (col tealC) (Pictures [ringAt (s * 56) 14 72.5 2.5, ringAt (s * 56) 14 51.5 2.5])
      , Color (col coralC) (thickPath 4 [ (s * 56 + bend * (1 - q * q / 36), 14 - 31 + q) | q <- [-6, -4 .. 6] ]) ]
    bend = d2f (clampv (y / 100) (-1) 1) * (-13)
    nerve yy s c v = Pictures [note (s ++ " canal nerve " ++ fmtN v 0 ++ " /s") 60 yy inkC, Color (col c) (rectTL 60 (yy + 7) (d2f v * 1.2) 9)]
    message | wShake w = ["in fast motion the signal follows", "the head almost exactly"]
            | abs om > 0 = if abs y < 0.1 * abs om then ["still turning, but almost", "no signal is left"] else ["turning begins: a signal comes out"]
            | abs y > 3 = ["stopped, but the signal says", "\"turning the other way\""]
            | otherwise = ["at rest"]
    x0 = 540
    ta = max 0 (wTm w - 40)
    graph yy lo hi = G x0 yy (envW env - x0 - 50) 140 ta (ta + 40) lo hi
    g1 = graph 116 (-150) 150
    g2 = graph 306 0 180
    g3 = graph 496 (-16) 16
    curve g c sw f = curveXY g c sw [ (hT h, f h) | h <- wHist w ]

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just (KC ' ') -> pure (if wShake w then w { wShake = False, wSpin = False } else w { wSpin = not (wSpin w) })
  Just (KC 'h') -> pure w { wShake = not (wShake w), wSpin = False, wShakeT = 0 }
  Just KR -> pure w { wSpd = min 140 (wSpd w + 20) }
  Just KL -> pure w { wSpd = max (-140) (wSpd w - 20) }
  Just KU -> pure w { wT1 = min 12 (wT1 w + 1) }
  Just KD -> pure w { wT1 = max 1 (wT1 w - 1) }
  Just (KC 'f') -> pure w { wFast = not (wFast w) }
  Just (KC 'r') -> pure (restart w)
  Just (KC 's') -> saveSvg "vestibular" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 回しはじめて 20 秒待とう。y はどうなる？ そこでスペースで止めると、y の向きは？
-- 2. H で首をふると、y と本当の速さはほとんど重なる。半規管は、どんな動きをはかるのが得意？
-- 3. いすで回って止まったあと、景色が流れて見えるのはなぜ？（目の反射のグラフを見よう）
-- 4. ↑ で T1 を 12 秒にすると、止まったあとの信号はどのくらいつづく？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("RK4 の答えが、速さの急な変化に対する厳密な式と 0.01 °/秒 以内で一致", maximum [ abs (ys U.! i - canalExact (i2d (i + 1) * dtv) 60 5) | i <- [21 .. 29999] ] < 0.01)
  , ("回り始めの山は本当の速さ 60 °/秒 の 95 % 以上（" ++ fmtN pk 1 ++ " °/秒）、30 秒後は 1 % 未満", pk > 57 && pk <= 60.1 && abs (ys U.! 29999) < 0.6)
  , ("へり方の時定数は T1 = 5 秒（1〜5 秒から求めて " ++ fmtN slope 3 ++ " 秒、±2 %）", near slope 5 0.1)
  , ("止まると、反対向きの信号が出て（" ++ fmtN mn 1 ++ " °/秒）、また同じ時定数で消える", mn < -57 && near (zs U.! 4999 / (-60)) (exp (-1)) 0.02 && abs (zs U.! 19999) < 2)
  , ("1 Hz で首をふると、信号は頭の速さをほぼそのまま伝える（大きさの比 " ++ fmtN (mx / 100) 3 ++ "）", near (mx / 100) 1 0.03 && er < 8)
  , ("左右の神経は逆に動く：右に回ると右がふえて左がへり、足すと一定。負にはならない", nerveRate 60 1 == 120 && nerveRate 60 (-1) == 60 && nerveRate 40 1 + nerveRate 40 (-1) == 180 && nerveRate 300 (-1) == 0)
  , ("目は回転と逆へゆっくり動き、ときどきすばやくもどる（5 秒で " ++ show back ++ " 回もどる）", back >= 10 && back <= 14 && 5000 - back > 4900 && abs (lastOr 99 es) <= 14) ]
  where
    -- 状態 s から、速さ v i で n 刻み進めたときの y の列と、最後の状態
    run n s v = let states = V.fromListN n (drop 1 (scanl' (\q i -> canalStep 5 (v i) q) s [0 .. n - 1])) in (U.generate n (sA . (states V.!)), V.last states)
    (ys, s1) = run 30000 (S2 0 0) (const 60)
    (zs, _) = run 20000 s1 (const 0)
    pk = maxV ys
    slope = 4 / log (ys U.! 999 / ys U.! 4999)
    mn = min 0 (fst (rangeV zs))
    shake i = 100 * sin (2 * pi * (i2d i + 0.5) * dtv)
    (qs, _) = run 6000 (S2 0 0) shake
    mx = maximum [ abs (qs U.! i) | i <- [4001 .. 5999] ]
    er = maximum [ abs (qs U.! i - shake i) | i <- [4001 .. 5999] ]
    es = take 5001 (iterate (`eyeStep` 50) 0)
    back = length (filter id (zipWith (<) es (drop 1 es)))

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

-- JavaScript の Math.round（.5 は大きいほうへ）
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

-- 配列の最小と最大
rangeV :: U.Vector Double -> (Double, Double)
rangeV v = (U.foldl' min (1 / 0) v, U.foldl' max (-1 / 0) v)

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

-- 配列の最大（空なら −1e9）
maxV :: U.Vector Double -> Double
maxV = U.foldl' max (-1e9)

-- ---- 微分方程式を解く：4 次のルンゲ–クッタ法（RK4、刻み dt は固定）
-- 入力（刺激）u は 1 刻みのあいだ一定とみなし、刻みのまん中の時刻の値を使う。f 状態 入力 = 時間微分
data S2 = S2 { sA, sB :: !Double }            -- 状態（2 つの数）

rk4Step :: (S2 -> Double -> S2) -> S2 -> Double -> Double -> S2
rk4Step f y@(S2 a b) u dt = S2 (up a a1 a2 a3 a4) (up b b1 b2 b3 b4)
  where
    k1@(S2 a1 b1) = f y u
    k2@(S2 a2 b2) = f (go (dt / 2) k1) u
    k3@(S2 a3 b3) = f (go (dt / 2) k2) u
    S2 a4 b4 = f (go dt k3) u
    go h (S2 p q) = S2 (a + h * p) (b + h * q)
    up v p q r s = v + (dt / 6) * (p + 2 * q + 2 * r + s)

-- ---- ディジタルフィルタ（2 次の IIR = バイカッド。係数は RBJ の「クックブック」の形）。標本化周波数 fsOf [Hz]
data BQ = BQ { b0, b1, b2, a1, a2, fsOf :: !Double }
data Kind = LP | BP                           -- 低域通過、帯域通過（f0 で利得 1）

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

ellipseAt :: Float -> Float -> Float -> Float -> Picture            -- 中心 (x, y)、幅 w、高さ h の塗りつぶした楕円
ellipseAt x y w h = Translate x y (Polygon [ (w / 2 * cos a, h / 2 * sin a) | k <- [0 .. 39 :: Int], let a = 2 * pi * i2f k / 40 ])

ellipseRing :: Float -> Float -> Float -> Float -> Float -> Picture -- 太さ wt の楕円の線
ellipseRing wt x y w h = Translate x y (arcLine wt w h 0 (2 * pi))

arcLine :: Float -> Float -> Float -> Float -> Float -> Picture     -- 原点中心の楕円の弧（角度 q0〜q1。p5.js と同じく時計回り）
arcLine wt w h q0 q1 = thickPath wt [ (w / 2 * cos a, h / 2 * sin a) | k <- [0 .. n], let a = q0 + (q1 - q0) * i2f k / i2f n ]
  where n = max 8 (round (abs (q1 - q0) * 10)) :: Int

turned :: Double -> Picture -> Picture        -- p5.js の rotate(角度 [°])。y が下向きなので、プラスで時計回り
turned deg = Rotate (negate (d2f deg))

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
