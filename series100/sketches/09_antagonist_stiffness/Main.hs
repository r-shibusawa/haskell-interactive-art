-- ============================================
-- 09 向かい合う筋と硬さ ─ 関節には、曲げる筋と伸ばす筋が向かい合って付いている。筋は引くことしかできないので、2 つで 1 組。
-- 活動した筋はばねのようにふるまい（伸ばされるほど強く引く）、活動が強いほど硬い：F = u·(F0 + K·伸び)
-- トルクの和が 0 の角度 θ0 = (u1 − u2)/(u1 + u2)·F0/(K·r) は「比」だけで決まり、硬さ (u1 + u2)·K·r² は「和」で決まる。
-- だから、比を同じにして両方を強めると（同時収縮）、角度は変わらずに硬さだけが上がる。
-- 運動方程式 I·θ'' = トルク − b·θ' を RK4（dt = 1 ms）で解く。水平面の動きとして重力は考えない
-- ↑ ↓ 同時収縮の強さ　← → 角度（2 つの筋の比）　スペース／クリック 外から押す　H 押しつづける　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

f009, km09, rm09, in09, dt09, push09, low09 :: Double
f009 = 1000                                   -- ★ 活動 1 のときの筋の力 [N]
km09 = 40000                                  -- ★ 筋の硬さ [N/m]
rm09 = 0.04                                   -- ★ 筋のうで [m]
in09 = 0.08                                   -- 前腕の回りにくさ（慣性モーメント）[kg·m²]
dt09 = 0.001                                  -- きざみ [s]
push09 = 6                                    -- ★ 押すトルク [N·m]
low09 = 0.15                                  -- くらべる相手（ゆるめた状態）の同時収縮

pushMs09 :: Int
pushMs09 = 80                                 -- 押す時間 [ms]

data Rec = Rec { rT :: !Int, rLow, rNow, rExt :: !Double }   -- 5 ms ごとの記録：時刻 [ms]、2 つの角度 [rad]、押したトルク

data World = World
  { wCo, wRatio :: !Double, wLow, wNow :: !S2, wHold :: !Bool   -- 同時収縮、2 つの筋の比、ゆるめた関節といまの設定（角度と角速度）、押しつづけるか
  , wPush, wTick :: !Int, wAcc :: !Double, wHist :: ![Rec] }    -- 押した時刻 [ms]、時計 [ms]、余った時間、記録（新しい順）

world0 :: World
world0 = World 0.8 0.2 (S2 (eqAngle low09 0.2) 0) (S2 (eqAngle 0.8 0.2) 0) False (-9000) 0 0 []

main :: IO ()
main = runSketch (sketch "100-09 Antagonists and stiffness" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure world0
  , skStep  = \_ dt w -> pure $! run w { wAcc = wAcc w + min 0.05 (realToFrac dt) }
  , skDraw  = draw
  , skEvent = event }

acts09 :: Double -> Double -> (Double, Double)   -- 同時収縮 c（和）と比 q → 曲げる筋 u1、伸ばす筋 u2
acts09 c q = (c * (1 + q) / 2, c * (1 - q) / 2)

mF09 :: Double -> Double -> Double            -- 活動 u と伸び [m] → 筋の力 [N]。筋は押せないので 0 以上
mF09 u stretchM = max 0 (u * (f009 + km09 * stretchM))

jointTq :: Double -> Double -> Double -> Double   -- 角度 th での関節のトルク。曲げる向きを正 [N·m]
jointTq th c q = rm09 * (mF09 u1 (negate rm09 * th) - mF09 u2 (rm09 * th))
  where (u1, u2) = acts09 c q

eqAngle :: Double -> Double -> Double         -- つり合う角度 [rad]
eqAngle c q = (u1 - u2) / (u1 + u2) * f009 / (km09 * rm09)
  where (u1, u2) = acts09 c q

stiffOf, damp09 :: Double -> Double
stiffOf c = c * km09 * rm09 * rm09            -- 関節の硬さ [N·m/rad]
damp09 c = 0.1 + 1.2 * c                      -- ねばり [N·m·s/rad]（活動した筋ほど大きい、とした）

stepArm :: Double -> Double -> Double -> S2 -> S2   -- 1 ms 進める（同時収縮 c、比 q、外からのトルク ext）
stepArm c q ext y = rk4Step (\_ (S2 th om) -> S2 om ((jointTq th c q - damp09 c * om + ext) / in09)) 0 y dt09

run :: World -> World                         -- たまった時間のぶんだけ 1 ms ずつ進め、3 秒ごとに自動で押す
run w | wAcc w >= dt09 = run (tick w)
      | not (wHold w) && wTick w - wPush w > 3000 = w { wPush = wTick w }
      | otherwise = w

tick :: World -> World
tick w = w { wLow = a, wNow = b, wTick = t, wAcc = wAcc w - dt09, wHist = if t `mod` 5 == 0 then rec `seq` take 600 (rec : wHist w) else wHist w }
  where
    ext | wHold w = negate push09 * 0.4
        | wTick w - wPush w < pushMs09 = negate push09
        | otherwise = 0
    a@(S2 a0 _) = stepArm low09 (wRatio w) ext (wLow w)
    b@(S2 b0 _) = stepArm (wCo w) (wRatio w) ext (wNow w)
    t = wTick w + 1
    rec = Rec t a0 b0 ext

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Opposing muscles: tighten both, and the angle stays but the joint gets stiff"
      ("Up/Down: co-contraction " ++ pct co ++ "    <- ->: ratio of the two muscles (angle)    Space / click: push    H: keep pushing " ++ (if wHold w then "ON" else "OFF") ++ "    S: save")
  , drawArm09 w 190 ("relaxed (" ++ pct low09 ++ ")") lowTh low09 skyC, drawArm09 w 530 ("your setting (" ++ pct co ++ ")") nowTh co orgC
  -- 左下：角度の時間変化
  , plotAxes g "time (s), right = now" "joint angle (deg): blue = relaxed, orange = yours, yellow = balance" [-3, -2, -1, 0] [-40, -20 .. 60]
  , hLine g (col yelC) 1 (e0 * deg)
  , Pictures [ curveXY g (col c) 2.5 [ (ago h, f h * deg) | h <- wHist w ] | (f, c) <- [(rLow, skyC), (rNow, orgC)] ]
  , Color (colA 150 redC) (Pictures [ rectTL (gX g (ago h)) (gy g + gh g - 6) 2 6 | h <- wHist w, rExt h /= 0, ago h > -3 ])
  , note "red = being pushed" 80 716 redC
  -- 右上：トルクと角度
  , plotAxes g2 "joint angle (deg), right = bent" "torque (N m): green flexor, violet extensor" [-30, -15, 0, 15, 30] [-40, -20, 0, 20, 40]
  , fnCurve g2 (col grnC) 2 60 (\a -> rm09 * mF09 u1 (negate rm09 * a / deg)), fnCurve g2 (col vioC) 2 60 (\a -> negate rm09 * mF09 u2 (rm09 * a / deg))
  , fnCurve g2 (col skyC) 2 60 (\a -> jointTq (a / deg) low09 q), fnCurve g2 (col orgC) 3 60 (\a -> jointTq (a / deg) co q)
  , hLine g2 (col dimC) 1 0, dotAt g2 yelC 12 (e0 * deg) 0
  , note "sums (blue, orange) cross 0 at one angle, slopes differ" 740 486 dimC
  , noteS 15 ("flexor u1 = " ++ fmtN u1 2 ++ "    extensor u2 = " ++ fmtN u2 2) 740 520 inkC
  , noteS 15 ("balance angle " ++ fmtN (e0 * deg) 1 ++ " deg, set only by the ratio") 740 546 yelC
  , noteS 15 ("(u1 - u2)/(u1 + u2) = " ++ fmtN q 1) 740 568 yelC
  , noteS 15 ("stiffness " ++ fmtN (stiffOf co) 1 ++ " N m/rad (relaxed " ++ fmtN (stiffOf low09) 1 ++ ")") 740 596 orgC
  , noteS 15 ("swing about " ++ fmtN (hzOf co) 1 ++ " Hz (relaxed " ++ fmtN (hzOf low09) 1 ++ " Hz)") 740 622 inkC
  , notes 740 654 19 dimC ["The price of stiffness: both muscles keep working, so", "they get tired. With gravity or a load, stiffness would", "change the angle too (this model is horizontal)"]
  , toyNote env, drawSelfTest env selfTest ]
  where
    co = wCo w
    q = wRatio w
    (u1, u2) = acts09 co q
    deg = 180 / pi
    e0 = eqAngle co q
    S2 lowTh _ = wLow w
    S2 nowTh _ = wNow w
    pct c = fmtN (c * 100) 0 ++ " %"
    ago h = i2d (rT h - wTick w) / 1000
    hzOf c = sqrt (stiffOf c / in09) / 2 / pi
    g = graph 80 480 600 190 (-3) 0 (-40) 60
    g2 = graph 800 150 430 270 (-30) 30 (-40) 40

-- 上から見た腕：上腕は下から、前腕は上へ。右に傾く = 曲げる
drawArm09 :: World -> Float -> String -> Double -> Double -> RGB -> Picture
drawArm09 w cx nm th c hue = Pictures
  [ noteC 15 nm cx 138 hue
  , Color (col (70, 96, 90)) (Pictures [capLine 34 (cx, cy + 95) (cx, cy), capLine 26 (cx, cy) tip])
  , Pictures [ Color (col (120 + 270 * v, 90 + 120 * v, 80)) (Pictures [capLine (4 + 26 * v) (cx + s * 26, cy + 90) (cx + s * 27, cy), capLine (4 + 26 * v) (cx + s * 27, cy) (cx + s * 24 * cos a + 46 * sin a, cy + s * 24 * sin a - 46 * cos a)])
             | (s, u) <- [(1, u1), (-1, u2)], let v = d2f u ]
  , Color (col inkC) (Pictures [thickLine 4 (cx, cy + 95) (cx, cy), thickLine 4 (cx, cy) tip, circleAt cx cy 20, circleAt tx ty 26])
  , if wHold w || wTick w - wPush w < pushMs09 + 120 then Color (col redC) (arrowLine 5 14 (tx + 80, ty) (tx + 20, ty)) else Blank
  , noteC 14 "extensor" (cx - 88) (cy + 60) vioC, noteC 14 "flexor" (cx + 84) (cy + 60) grnC ]
  where
    cy = 330
    a = d2f th
    tip@(tx, ty) = (cx + 165 * sin a, cy - 165 * cos a)
    (u1, u2) = acts09 c (wRatio w)

event :: Env -> Event -> World -> IO World
event env ev w = case (clickOf env ev, keyOf ev) of
  (Just _, _) -> push
  (_, Just (KC ' ')) -> push
  (_, Just KU) -> pure w { wCo = min 1 (roundTo 2 (wCo w + 0.05)) }
  (_, Just KD) -> pure w { wCo = max 0.1 (roundTo 2 (wCo w - 0.05)) }
  (_, Just KR) -> pure w { wRatio = min 0.6 (roundTo 1 (wRatio w + 0.1)) }
  (_, Just KL) -> pure w { wRatio = max (-0.6) (roundTo 1 (wRatio w - 0.1)) }
  (_, Just (KC 'h')) -> pure w { wHold = not (wHold w) }
  (_, Just (KC 's')) -> saveSvg "antagonist_stiffness" env (draw env w) >> pure w
  _ -> pure w
  where push = pure w { wPush = wTick w }

-- ---------- やってみよう ----------
-- 1. ↑↓ で同時収縮を変えて押してみよう。動く量と、もどる速さはどう変わる？ つり合いの角度は？
-- 2. ← → で角度を変えると、硬さは変わる？（この模型では変わらない。右の数字で確かめる）
-- 3. H で押しつづけると、どれだけ曲がったままになる？ 押すトルク ÷ 硬さ と比べよう
-- 4. 両方の筋に「同じ量」を足すと（u1 + 0.1、u2 + 0.1）、比が変わる。角度はどちらへ動く？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("同時収縮を 20・50・100 % にしても、落ちつく角度は同じ（" ++ fmtN (e1 * 180 / pi) 3 ++ "°、差 1e-6 以内）", all (\v -> near v e1 1e-6) es && near e1 (0.3 * f009 / (km09 * rm09)) 1e-6 && e1 > 0.1)
  , ("硬さ（トルクの傾き）= (u1 + u2)·K·r²。同時収縮とともに上がる（" ++ joinWith " < " [ fmtN v 1 | v <- st ] ++ " N·m/rad）", and (zipWith (<) st (drop 1 st)) && and (zipWith (\c v -> near v (stiffOf c) 1e-5) cs st))
  , ("1 N·m で押しつづけたときの曲がり = トルク ÷ 硬さ（" ++ fmtN (d * 180 / pi) 2 ++ "°）", near d (1 / stiffOf 0.5) 1e-6)
  , ("同じ押し方でも、硬い関節は動きが小さい（" ++ fmtN (devA * 57.2958) 0 ++ "° → " ++ fmtN (devB * 57.2958) 0 ++ "°）", devB < 0.6 * devA && devB > 0.01)
  , ("両方に同じ量を足すと、比が変わるので角度は 0 に近づく（「比を同じに」が条件）", eqAngle 0.7 q2 < eqAngle 0.5 0.3 - 0.01 && eqAngle 0.7 q2 > 0)
  , ("筋は押せない：どんなに縮めても力は 0 以上", mF09 0.5 (-1) == 0 && mF09 0.5 0 == 0.5 * f009) ]
  where
    cs = [0.2, 0.5, 1]
    settle c q ext n = let S2 th _ = go (n :: Int) (S2 0 0) in th
      where go !k !y = if k <= 0 then y else go (k - 1) (stepArm c q ext y)
    es = [ settle c 0.3 0 12000 | c <- cs ]
    e1 = headOr 0 es
    st = [ negate (jointTq (e1 + 1e-5) c 0.3 - jointTq (e1 - 1e-5) c 0.3) / 2e-5 | c <- cs ]
    d = settle 0.5 0 1 12000
    dev c = go (0 :: Int) (S2 0 0) 0
      where go !k !y !m | k >= 600 = m
                        | otherwise = let y'@(S2 th _) = stepArm c 0 (if k < 80 then negate push09 else 0) y in go (k + 1) y' (max m (abs th))
    devA = dev 0.15
    devB = dev 1
    (a1, a2) = acts09 0.5 0.3
    q2 = ((a1 + 0.1) - (a2 + 0.1)) / ((a1 + 0.1) + (a2 + 0.1))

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

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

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

joinWith :: String -> [String] -> String      -- 間に s をはさんでつなぐ
joinWith s xs = drop (length s) (concatMap (s ++) xs)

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
