-- ============================================
-- 09 スピンエコー ─ 磁場には小さなむらがあり、場所ごとに回る速さが少しちがう。だから倒した直後にそろっていた矢印は、
-- ばらばらの向きに広がって、信号が消える（まだ矢印は残っているのに）。そこで時刻 TE/2 に 180°パルスを打つと、
-- 進んでいた矢印は「遅れ」に、遅れていた矢印は「進み」に変わり、同じ速さで回りつづけて、時刻 TE にまたそろう = エコー
-- 走者の例え：速さのちがう走者が、合図で全員いっせいに回れ右をすると、同時にスタートの線へもどる
-- 180°パルスでもどらない分（T2 の減り）だけ、エコーは低くなる
-- スペース 止める／進める　← → TE　↑↓ 磁場のむら　P 180°パルス あり／なし　E エコーの数　R 最初から　S 保存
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

t1S, t2S :: Double                            -- ★ 緩和の時間 [ms]（学習用の値）
t1S = 900
t2S = 160

nSpin :: Int                                  -- 計算する矢印の数（絵には 13 本だけ描く）
nSpin = 201

-- 回る速さのずれ [rad/ms]：正規分布の形に、等しい割合でならべる（乱数は使わない）
offsets09 :: Int -> Double -> Vec
offsets09 n sdHz = U.generate n (\k -> bisect ((i2d k + 0.5) / i2d n) * sdHz * 2 * pi / 1000)
  where
    bisect p = go (50 :: Int) (-6) 6
      where go q a b | q <= 0 = (a + b) / 2
                     | 0.5 * (1 + erf09 (m / sqrt 2)) < p = go (q - 1) m b
                     | otherwise = go (q - 1) a m
              where m = (a + b) / 2

erf09 :: Double -> Double                     -- 誤差関数の近似
erf09 x = if x < 0 then negate y else y
  where
    t = 1 / (1 + 0.3275911 * abs x)
    y = 1 - t * exp (negate x * x) * (0.254829592 + t * (-0.284496736 + t * (1.421413741 + t * (-1.453152027 + t * 1.061405429))))

-- 実験の設定：エコー時間 TE [ms]、180°パルスのあり／なし、エコーの数
data Setup = Setup { sTe :: !Double, sOn :: !Bool, sNe :: !Int }

pulses :: Setup -> Double -> [Double]         -- 時刻 t までに打った 180°パルスの時刻：te/2、3te/2、…
pulses (Setup te on ne) t = if on then takeWhile (<= t) [ (i2d k + 0.5) * te | k <- [0 .. ne - 1] ] else []

-- 90°パルス（t = 0）のあと、時刻 t の磁化。180°パルスは x 軸のまわり
spinAt :: Setup -> Double -> Double -> Mag
spinAt su t w = go (rotMy (pi / 2) restM) 0 (pulses su t)
  where go !m !now ps = case ps of
          [] -> freeM (t - now) t1S t2S w m
          (p : rest) -> go (rotMx pi (freeM (p - now) t1S t2S w m)) p rest

meanMag :: Setup -> Double -> Vec -> (Double, Double)   -- 全部の矢印の平均（横の成分）
meanMag su t ws = (sx / n, sy / n)
  where
    n = i2d (max 1 (U.length ws))
    (sx, sy) = U.foldl' (\(!a, !b) w -> let m = spinAt su t w in (a + mX m, b + mY m)) (0, 0) ws

groupAt :: Setup -> Double -> Vec -> Double   -- 全部を足した信号の大きさ
groupAt su t ws = uncurry hypot (meanMag su t ws)

runnerAt :: Setup -> Double -> Double -> Double   -- 走者の位置（合図のたびに回れ右）
runnerAt su t v = go 0 1 0 (pulses su t)
  where go !p !d !now ps = case ps of
          [] -> p + d * v * (t - now)
          (q : rest) -> go (p + d * v * (q - now)) (negate d) q rest

data World = World
  { wSet :: !Setup, wSpread :: !Double, wRun :: !Bool, wT, wEnd :: !Double
  , wOff, wCurve :: !Vec }                    -- 速さのずれと、信号の曲線（241 点）

restart :: World -> World
restart w = w { wOff = off, wEnd = end, wT = 0, wCurve = U.generate 241 (\k -> groupAt (wSet w) (i2d k * end / 240) off) }
  where
    off = offsets09 nSpin (wSpread w)
    end = (i2d (sNe (wSet w)) + 0.6) * sTe (wSet w)

start09 :: World
start09 = restart (World (Setup 80 True 1) 20 True 0 200 U.empty U.empty)

main :: IO ()
main = runSketch (sketch "102-09 Spin echo" start09)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure start09
  , skStep  = \_ dt w -> pure (if wRun w then w { wT = let t = wT w + wEnd w / 9 * secs dt in if t > wEnd w then 0 else t } else w)
  , skDraw  = draw
  , skEvent = event }

speedCol :: Int -> RGB                        -- 青（おそい）→ 黄（速い）
speedCol k = let u = i2f k / 12 in (158 + 97 * u, 204 - 18 * u, 240 - 148 * u)

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Spin echo: a 180 deg pulse rewinds arrows that have spread apart"
      "space: pause   left/right: TE   up/down: field spread   P: 180 deg pulse   E: number of echoes   R: restart   S: save"
  -- 左上：いっしょに回る座標で、横の面を上から見た矢印
  , Color (col lineC) (Pictures [ellipseAt 1.5 cx cy r r 0, lineW 1.5 (cx - r, cy) (cx + r, cy), lineW 1.5 (cx, cy - r) (cx, cy + r)])
  , Pictures [ Color (col (speedCol k)) (arrowLine 2 9 (cx, cy) (cx + d2f (mX m) * r, cy - d2f (mY m) * r)) | (k, v) <- shown, let m = spinAt su t v ]
  , Color (col inkC) (arrowLine 5 14 (cx, cy) (cx + d2f ax * r, cy - d2f ay * r))
  , note "magnetisation from above (turning axes)" 50 122 inkC
  , note "thick white = mean of all = the signal" 50 (cy + r + 24) inkC
  , note "colour: blue slow -> yellow fast" 50 (cy + r + 44) dimC
  -- 右上：走者の例え
  , panelBox lx ly lw lh
  , note "like 13 runners of different speeds (right = ahead, left = behind)" lx 122 inkC
  , Color (col inkC) (lineW 2 (zero, ly) (zero, ly + lh))
  , Pictures [ Pictures [Color (col lineC) (lineW 1 (lx + 4, y) (lx + lw - 4, y)), Color (col (speedCol k)) (circleAt x y 13)]
             | (k, v) <- shown, let y = ly + (i2f k + 0.5) / 13 * lh
             , let x = max (lx + 8) (min (lx + lw - 8) (zero + d2f (runnerAt su t v / vmax) * lw * 0.48)) ]
  , if turning then Pictures [Color (colA 60 roseC) (rectTL lx ly lw lh), tagNote "180 deg pulse: everyone turns back!" (zero + 16) (ly + 24) roseC] else Blank
  , if sOn su && abs (t - te) < wEnd w * 0.03 then tagNote "echo: all at the start line" (zero + 16) (ly + 24) ambC else Blank
  -- 下：信号
  , plotAxes g "time (ms)" "signal (length of the mean of all arrows)" (0 : [ te * i2d k | k <- [1 .. sNe su] ]) [0, 0.5, 1]
  , curveXY g dimC 1.5 [ (x, exp (negate x / t2S)) | x <- xs ]
  , drawCurve g iceC 3 xs (wCurve w)
  , if sOn su then Pictures [ Pictures
      [ vLine g (col roseC) 2 ((k + 0.5) * te), note "180" (gX g ((k + 0.5) * te) + 5) (gy g + 16) roseC
      , sayC "echo" (gX g ((k + 1) * te)) (gY g (exp (negate ((k + 1) * te) / t2S)) - 10) 14 (col ambC) ] | k <- map i2d [0 .. sNe su - 1] ] else Blank
  , vLine g (col ambC) 1.5 t
  , sayR "exp(-t/T2)" (gx g + gw g - 6) (gY g (exp (negate (wEnd w) / t2S)) - 8) 14 (col dimC)
  , noteS 16 ("TE " ++ showNum te ++ " ms  spread " ++ showNum (wSpread w) ++ " Hz") tx (gt + 12) ambC
  , note ("pulse " ++ (if sOn su then "on" else "off") ++ " (P)   echoes " ++ show (sNe su) ++ " (E)") tx (gt + 40) inkC
  , noteS 15 ("signal at t = TE: " ++ fmtN (groupAt su te (wOff w)) 3) tx (gt + 68) iceC
  , note ("exp(-TE/T2) = " ++ fmtN (exp (negate te / t2S)) 3) tx (gt + 92) dimC
  , note (if sOn su then "the spread is fully undone" else "spread, and never undone") tx (gt + 118) (if sOn su then okC else roseC)
  , note ("T2 = " ++ showNum t2S ++ " ms: cannot be undone") tx (gt + 140) dimC
  , drawSelfTest env selfTest ]
  where
    su = wSet w
    te = sTe su
    t = wT w
    r = min 170 (min ((envH env - 420) / 2) (envW env * 0.15))
    cx = 60 + r
    cy = 140 + r
    shown = [ (k, ix (wOff w) (floorI ((i2d k + 0.5) / 13 * i2d nSpin))) | k <- [0 .. 12] ]
    (ax, ay) = meanMag su t (wOff w)
    lx = cx + r + 90
    lw = envW env - lx - 60
    ly = 140
    lh = 2 * r
    zero = lx + lw * 0.5
    vmax = max 1e-9 (1.05 * foldl' max 0 (map (abs . snd) shown) * te * 0.62)
    turning = sOn su && or [ abs (t - (i2d k + 0.5) * te) < wEnd w * 0.025 | k <- [0 .. sNe su - 1] ]
    gt = ly + lh + 84
    g = G 80 gt (envW env - 440) (max 130 (envH env - gt - 90)) 0 (wEnd w) 0 1.05
    xs = [ i2d k * wEnd w / 240 | k <- [0 .. 240 :: Int] ]
    tx = gx g + gw g + 40

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just (KC ' ') -> pure w { wRun = not (wRun w) }
  Just KR -> set su { sTe = min 200 (sTe su + 10) }
  Just KL -> set su { sTe = max 30 (sTe su - 10) }
  Just KU -> pure (restart w { wSpread = min 60 (wSpread w + 5) })
  Just KD -> pure (restart w { wSpread = max 0 (wSpread w - 5) })
  Just (KC 'p') -> set su { sOn = not (sOn su) }
  Just (KC 'e') -> set su { sNe = sNe su `mod` 3 + 1 }
  Just (KC 'r') -> pure start09
  Just (KC 's') -> saveSvg "spin_echo" env (draw env w) >> pure w
  _ -> pure w
  where
    su = wSet w
    set q = pure (restart w { wSet = q })

-- ---------- やってみよう ----------
-- 1. P で 180°パルスをなしにしよう。信号はもどってくる？
-- 2. ↑ でむらを大きくすると、信号は速く消える。エコーの高さは変わる？
-- 3. E でエコーを 3 回にすると、山の頂上はどの曲線の上に並ぶ？
-- 4. ★ t2S を 40 にすると？（180°パルスでも、もどせないものがある）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("t = TE のエコーは e^(−TE/T2) の 99 % をこえる（比 " ++ fmtN (e / ideal) 5 ++ "）", e / ideal > 0.99 && e / ideal < 1 + 1e-9)
  , ("180°パルスがないと、t = TE の信号はほとんど残らない（" ++ fmtN (n / ideal) 3 ++ " < 0.05）", n / ideal < 0.05)
  , ("正規分布のむらでの消え方 = exp(−(σt)²/2)·e^(−t/T2)（t = 6 ms、±2 %）", abs (groupAt off 6 ws / (exp (negate (sq (25 * 2 * pi * 0.006)) / 2) * exp (-6 / t2S)) - 1) < 0.02)
  , ("180°パルスのあとの山の頂上は t = TE（" ++ showNum best ++ " ms、±1 ms）", abs (best - 80) <= 1)
  , ("3 回のエコーの頂上は、どれも e^(−t/T2) の上（99 % 以上）", and [ groupAt on { sNe = 3 } (80 * k) ws / exp (-80 * k / t2S) > 0.99 | k <- [1, 2, 3] ])
  , ("走者の例え：速さがちがっても、全員が同時にスタートの線へもどる（1e-9）。途中では広がっている", U.all (\v -> near (runnerAt on 80 v) 0 1e-9) ws && abs (runnerAt on 40 (ix ws 0)) > 5) ]
  where
    ws = offsets09 101 25
    ideal = exp (-80 / t2S)
    on = Setup 80 True 1
    off = Setup 80 False 1
    e = groupAt on 80 ws
    n = groupAt off 80 ws
    best = fst (foldl' (\(b, bv) t -> let v = groupAt on t ws in if v > bv then (t, v) else (b, bv)) (0, -1) [ 50 + 0.5 * i2d k | k <- [0 .. 120 :: Int] ])

-- ==================================================
-- ここから下は「画像をつくる道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（読影室：炭色の部屋、青白い画像の光、こはく色の印）
type Vec = U.Vector Double                    -- 信号や数の列

type RGB = (Float, Float, Float)

bgC :: RGB
bgC = (22, 24, 28)                            -- 背景（炭色）

inkC :: RGB
inkC = (238, 236, 228)                        -- 文字（オフホワイト）

iceC :: RGB
iceC = (158, 204, 240)                        -- 青白い

ambC :: RGB
ambC = (255, 186, 92)                         -- こはく色

roseC :: RGB
roseC = (255, 134, 134)

okC :: RGB
okC = (112, 214, 152)

badC :: RGB
badC = (255, 112, 112)

dimC :: RGB
dimC = (160, 168, 182)

panelC :: RGB
panelC = (33, 37, 44)

lineC :: RGB
lineC = (78, 86, 100)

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

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

-- 配列の i 番目（なければ 0）
ix :: U.Vector Double -> Int -> Double
ix v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

-- 数を書く（小数 d 桁。"-0.00" は "0.00" に）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "-∞"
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

sq :: Double -> Double
sq v = v * v

secs :: Float -> Double                       -- 1 フレームの長さ（使いすぎないよう 0.05 秒まで）
secs dt = clampv (realToFrac dt) 0 0.05

-- ---- 磁化の道具（ブロッホ方程式を、磁場といっしょに回る座標で）。つり合いの磁化は (0, 0, 1)
-- 積分器は使わない：パルスは一瞬の回転、パルスのあいだは「厳密な解」（回転 + 指数関数の緩和）で進める
data Mag = Mag { mX, mY, mZ :: !Double }

restM :: Mag
restM = Mag 0 0 1

rotMx, rotMy :: Double -> Mag -> Mag          -- x 軸・y 軸のまわりに a [rad] 回す
rotMx a (Mag x y z) = let { c = cos a; s = sin a } in Mag x (c * y - s * z) (s * y + c * z)
rotMy a (Mag x y z) = let { c = cos a; s = sin a } in Mag (c * x + s * z) y (negate s * x + c * z)

-- 時間 t [ms] の自由な動き：横は角速度 w [rad/ms] で回りながら T2 で消え、縦は T1 で 1 にもどる
freeM :: Double -> Double -> Double -> Double -> Mag -> Mag
freeM t t1 t2 w (Mag x y z) = Mag (e2 * (c * x - s * y)) (e2 * (s * x + c * y)) (1 + (z - 1) * e1)
  where
    e1 = exp (negate t / t1)
    e2 = exp (negate t / t2)
    c = cos (w * t)
    s = sin (w * t)

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

unitPos :: Double -> Double -> Double -> Float
unitPos v a b = d2f (clampv ((v - a) / (b - a)) (-0.02) 1.02)

gX, gY :: G -> Double -> Float
gX g v = gx g + unitPos v (gx0 g) (gx1 g) * gw g
gY g v = gy g + gh g - unitPos v (gy0 g) (gy1 g) * gh g

-- 枠・目もりの線・数字・軸の名前（単位つき）
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures [plotPanel g xt yt, plotNames g xl yl xt yt]

plotPanel :: G -> [Double] -> [Double] -> Picture
plotPanel g xt yt = Pictures
  [ Color (col panelC) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Pictures [ vLine g (colA 130 lineC) 1 v | v <- xt ]
  , Pictures [ hLine g (colA 130 lineC) 1 v | v <- yt ]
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

-- 折れ線：xs の位置に ys。長いときは間引いて 700 点まで
drawCurve :: G -> RGB -> Float -> [Double] -> Vec -> Picture
drawCurve g c sw xs ys = curveXY g c sw [ p | (i, p) <- zip [0 :: Int ..] (zip xs (U.toList ys)), i `mod` stride == 0 ]
  where stride = max 1 (ceilI (i2d (U.length ys) / 700))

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
asciiText = concatMap (\c -> case c of { '∞' -> "inf"; '−' -> "-"; 'µ' -> "u"; '°' -> " deg"; _ -> [c] })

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

-- 左上の見出しと操作の説明（幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [say t 30 36 20 (col inkC), notes 30 60 18 dimC (wrapText (envW env - 60) s)]

-- 3 つの空白で区切った項目ごとに折り返す（項目の途中では切らない）
wrapText :: Float -> String -> [String]
wrapText w = go "" . items
  where
    items s = case s of
      "" -> []
      _ -> let (a, rest) = cut s in a : items rest
    cut s = case s of
      (' ' : ' ' : ' ' : rest) -> ("", dropWhile (== ' ') rest)
      (c : rest) -> let (a, r) = cut rest in (c : a, r)
      [] -> ("", "")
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

panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Pictures [Color (col panelC) (rectTL x y w h), Color (col lineC) (frameTL 1 x y w h)]

-- 矢印（太さ sw、先の大きさ hs）
arrowLine :: Float -> Float -> (Float, Float) -> (Float, Float) -> Picture
arrowLine sw hs (x1, y1) (x2, y2)
  | not (l > 0.5) = Blank
  | otherwise = Pictures [ lineW sw (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
                         , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ]
  where
    l = dist2 (x1, y1) (x2, y2)
    ux = (x2 - x1) / l
    uy = (y2 - y1) / l

-- 絵の上に重ねる文字（うしろに暗い板）
tagNote :: String -> Float -> Float -> RGB -> Picture
tagNote s x y c = Pictures [Color (colA 215 bgC) (rectTL (x - 6) (y - 17) (textW s 14 + 10) 25), note s x y c]

-- 傾いただ円の輪郭：中心 (x, y)、半径 rx・ry、傾き phi（上がプラスの向き）
ellipseAt :: Float -> Float -> Float -> Float -> Float -> Float -> Picture
ellipseAt sw x y rx ry phi = polyline sw
  [ (x + a * cos phi + b * sin phi, y - a * sin phi + b * cos phi) | k <- [0 .. 48 :: Int], let t = 2 * pi * i2f k / 48, let a = rx * cos t, let b = ry * sin t ]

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
