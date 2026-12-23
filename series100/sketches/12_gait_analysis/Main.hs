-- ============================================
-- 12 歩行をはかる ─ 歩行の研究では、カメラで関節の角度を、床の板（床反力計）で床からの力をはかり、2 つを合わせて関節のモーメントを計算する。
-- 逆動力学：足 → すね → 太もも の順に、ニュートンの式（力）とオイラーの式（回転）を解いて、関節が出しているはずの力とモーメントを求める。
-- 角度は 10 個の代表点をなめらかにつないだ合成（3〜5 次のフーリエ級数）、床からの力は 2 つ山の式。角度と力は別々に合成した模型で、だれの記録でもない
-- 体の節の長さ・質量の割合は、教科書に書かれる値。股関節は一定の速さで進むとした。歩くロボット（シリーズ 78）ではなく、人の歩行の「はかり方」の話
-- ← → 歩く速さ　↑ ↓ 再生の速さ　G 床からの力を無視して計算　スペース 止める／動かす　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Fixed (mod')
import Data.List (foldl')
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

mass12, hgt12, gg12, stance12 :: Double
mass12 = 70                                   -- ★ 体重 [kg]
hgt12 = 1.7                                   -- ★ 身長 [m]
gg12 = 9.81                                   -- 重力 [m/s²]
stance12 = 0.62                               -- 足が床に着いている割合

np12 :: Int
np12 = 200                                    -- 1 周期の点の数

ph12, th12, kn12, an12 :: [Double]            -- 1 周期（かかとが着いてから次に着くまで = 0〜1）の代表点と、そこでの角度
ph12 = [0, 0.08, 0.15, 0.30, 0.45, 0.50, 0.60, 0.73, 0.85, 0.95]
th12 = [24, 22, 18, 4, -13, -17, -10, 10, 24, 26]                            -- 太ももの角度 [°]（鉛直から、前が正）
kn12 = [5, 14, 18, 10, 6, 10, 36, 60, 33, 5]                                 -- ひざの曲がり [°]
an12 = [0, -5, 0, 6, 13, 9, -15, -6, 1, 1]                                   -- 足首 [°]（つま先が上がる向きが正）

segM12, segR12 :: [Double]                    -- 太もも・すね・足：質量 ÷ 体重、回転半径 ÷ 身長
segM12 = [0.100, 0.0465, 0.0145]
segR12 = [0.323 * 0.245, 0.302 * 0.246, 0.475 * 0.152]

type P2 = (Double, Double)

-- 1 本の足の姿勢：節の角度 [rad]、股・ひざ・足首・かかと・つま先の位置 [m]、3 つの節の重心
data Pose = Pose { pAng :: ![Double], pHip, pKn, pAn, pHeel, pToe :: !P2, pCom :: ![P2] }

-- 1 つの時刻：周期の中の位置、姿勢、角度 [°]（股・ひざ・足首）、床からの力とその場所、モーメント [N·m]（股・ひざ・足首）、股の力、節の重心の加速度
data Inst = Inst { iP :: !Double, iPose :: !Pose, iAng :: ![Double], iF, iCop :: !P2, iM :: ![Double], iHipF :: !P2, iAcc :: ![P2] }

data Gait = Gait { gT :: !Double, gOut :: !(V.Vector Inst) }                 -- 1 周期の時間 [s] と、200 点の計算結果

data World = World { wSpeed, wRate :: !Double, wUseF, wPaused :: !Bool, wPh :: !Double, wGait :: !Gait }   -- 歩く速さ、再生の速さ、床からの力を使うか、いまの位置

world0 :: World
world0 = World 1.1 0.35 True False 0 (makeGait 1.1 True)

main :: IO ()
main = runSketch (sketch "100-12 Gait analysis" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> (pure $! world0)
  , skStep  = \_ dt w -> pure (if wPaused w then w else w { wPh = (wPh w + min 0.05 (realToFrac dt) / gT (wGait w) * wRate w) `mod'` 1 })
  , skDraw  = draw
  , skEvent = event }

-- 代表点を周期的な 3 次曲線でつなぎ、nh 次までのフーリエ級数（cos と sin の係数）にする
fourier12 :: [Double] -> [Double] -> Int -> [(Double, Double)]
fourier12 ps0 vs0 nh = forceList [ a `seq` b `seq` (a, b) | h <- [0 .. nh], let a = part cos h * (if h > 0 then 2 else 1) / i2d np12, let b = 2 * part sin h / i2d np12 ]
  where
    p = U.fromList ps0
    v = U.fromList vs0
    n = U.length p
    gap a b = (p U.! b - p U.! a) `mod'` 1    -- 代表点 a から b まで（1 周期で折り返す）
    slope k = let a = (k + n - 1) `mod` n
                  b = (k + 1) `mod` n
              in (v U.! b - v U.! a) / gap a b
    xs = U.generate np12 curve
    curve i =
      let q = i2d i / i2d np12
          k = until (\j -> not (j < n - 1 && p U.! (j + 1) <= q)) (+ 1) 0
          b = (k + 1) `mod` n
          w = gap k b
          u = (q - p U.! k) / w
      in (1 + 2 * u) * (1 - u) * (1 - u) * v U.! k + u * (1 - u) * (1 - u) * w * slope k + u * u * (3 - 2 * u) * v U.! b + u * u * (u - 1) * w * slope b
    part f h = U.sum (U.imap (\i x -> x * f (2 * pi * i2d h * i2d i / i2d np12)) xs)

evalF12 :: [(Double, Double)] -> Double -> Double
evalF12 c p = foldl' (+) 0 [ a * cos (2 * pi * h * p) + b * sin (2 * pi * h * p) | (h, (a, b)) <- zip [0 ..] c ]

thighF, kneeF, ankleF :: [(Double, Double)]
thighF = fourier12 ph12 th12 3
kneeF = fourier12 ph12 kn12 5
ankleF = fourier12 ph12 an12 5

-- 床からの力 [N]（前向き, 上向き）。上向きの平均 × 2 本の足 = 体重、前向きの合計 = 0 になるように決めた式
grf12 :: Double -> Double -> P2
grf12 p v
  | q >= 1 = (0, 0)
  | otherwise = (-0.13 * v / 1.1 * sin (2 * pi * q) * bw12, (a * sin (pi * q) + b * sin (3 * pi * q)) * bw12)
  where
    q = p / stance12
    b = 0.3 * v - 0.01
    a = pi / 4 / stance12 - b / 3

bw12 :: Double                                -- 体重 [N]
bw12 = mass12 * gg12

strideT :: Double -> Double                   -- 1 周期の時間 [s]（足が床の上をすべらないように、歩幅の変わり方と合わせた）
strideT v = sqrt (1.1 / v)

-- 節の角度 [rad]（t1 太もも・t2 すね：鉛直から、t3 足：水平から）→ 位置 [m]。股関節が原点、x 前、y 上
legPose12 :: Double -> Double -> Double -> Pose
legPose12 t1 t2 t3 = Pose (forceList [t1, t2, t3]) (0, 0) kn an (foot (-0.05) (-0.07)) (foot 0.2 (-0.07)) [(0.433 * kx, 0.433 * ky), (kx + 0.433 * (ax - kx), ky + 0.433 * (ay - ky)), foot 0.07 (-0.035)]
  where
    lt = 0.245 * hgt12
    ls = 0.246 * hgt12
    kn@(kx, ky) = (lt * sin t1, negate lt * cos t1)
    an@(ax, ay) = (kx + ls * sin t2, ky - ls * cos t2)
    foot = footPt an t3

footPt :: P2 -> Double -> Double -> Double -> P2   -- 足に付いた座標（u 前、w 上）の点
footPt (ax, ay) t3 u w = (ax + u * cos t3 - w * sin t3, ay + u * sin t3 + w * cos t3)

cross12 :: P2 -> P2 -> Double
cross12 (a, b) (c, d) = a * d - b * c

sub12 :: P2 -> P2 -> P2
sub12 (a, b) (c, d) = (a - c, b - d)

-- 1 つの時刻の逆動力学：姿勢、重心の加速度、角加速度、床からの力とその場所 → 関節のモーメント [股, ひざ, 足首]（N·m）と、股の力
inverseDyn :: Pose -> [P2] -> [Double] -> P2 -> P2 -> ([Double], P2)
inverseDyn ps acc alp f0 cop = go (reverse (zip3 (zip segM12 segR12) (zip (pCom ps) acc) (zip alp [pHip ps, pKn ps, pAn ps]))) f0 cop 0 [] (0, 0)
  where
    go [] _ _ _ out hipF = (out, hipF)
    go (((ms, rs), (c, (ax, ay)), (al, pj)) : rest) fd@(fx, fy) pd md out _ =
      let m = ms * mass12
          inertia = m * (rs * hgt12) * (rs * hgt12)
          fp@(px, py) = (m * ax - fx, m * (ay + gg12) - fy)                                  -- 力の式：近い側の関節の力
          mp = inertia * al - md - cross12 (sub12 pd c) fd - cross12 (sub12 pj c) fp         -- 回転の式：近い側のモーメント（重心のまわり）
      in go rest (negate px, negate py) pj (negate mp) (mp : out) fp

makeGait :: Double -> Bool -> Gait            -- 速さ v の 1 周期ぶんの姿勢・力・モーメント（withF = 床からの力を計算に入れる）
makeGait v withF = Gait tt (V.generate np12 inst)
  where
    tt = strideT v
    dt = tt / i2d np12
    am = sqrt (v / 1.1)
    poses = V.generate np12 $ \i ->
      let p = i2d i / i2d np12
          h = evalF12 thighF p * am
          k = max 0 (5 + (evalF12 kneeF p - 5) * (0.6 + 0.4 * am))
          a = evalF12 ankleF p * am
          r = pi / 180
      in (legPose12 (h * r) ((h - k) * r) ((h - k + a) * r), forceList [h, k, a])
    pose i = fst (poses V.! (i `mod` np12))
    d2 f i = (f (pose (i + 1)) - 2 * f (pose i) + f (pose (i - 1))) / (dt * dt)              -- 2 回の数値微分
    inst i =
      let p = i2d i / i2d np12
          q = clampv (p / stance12) 0 1
          ps = pose i
          cop = footPt (pAn ps) (at' (pAng ps) 2 0) (-0.05 + 0.23 * q * q * (3 - 2 * q)) (-0.07)
          acc = [ (d2 (\s -> fst (at' (pCom s) j (0, 0))) i, d2 (\s -> snd (at' (pCom s) j (0, 0))) i) | j <- [0, 1, 2] ]
          alp = [ d2 (\s -> at' (pAng s) j 0) i | j <- [0, 1, 2] ]
          (ms, hipF) = inverseDyn ps acc alp (if withF then grf12 p v else (0, 0)) cop
      in Inst p ps (snd (poses V.! i)) (grf12 p v) cop (forceList ms) hipF acc

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Measuring gait: joint angles + ground force -> moments at the joints"
      ("<- ->: walking speed " ++ fmtN (wSpeed w) 1 ++ " m/s (" ++ fmtN (120 / gT gait) 0 ++ " steps/min)    Up/Down: replay x " ++ fmtN (wRate w) 2 ++ "    G: ground force " ++ (if wUseF w then "used" else "ignored") ++ "    Space: stop / go    S: save")
  , drawWalker12 w (out V.! i) (out V.! ((i + np12 `div` 2) `mod` np12))
  -- まん中：角度、右：モーメント
  , Pictures (zipWith panels [0 ..] [ (("hip (thigh angle, deg)", -40, 40, [-40, 0, 40]), ("hip moment (N m/kg), swing +", -3, 3, [-3, 0, 3]))
                                    , (("knee flexion (deg)", 0, 80, [0, 40, 80]), ("knee moment (N m/kg), extend +", -2, 2, [-2, 0, 2]))
                                    , (("ankle (deg), toes up +", -30, 30, [-30, 0, 30]), ("ankle moment (N m/kg), toes up +", -2, 1, [-2, 0, 1])) ])
  , plotAxes g4 "% of the cycle (light band = foot on the floor)" "ground force / body weight" xt [0, 0.5, 1], shade g4
  , series g4 grnC 2.5 (\q -> snd (iF q) / bw12), series g4 vioC 2 (\q -> fst (iF q) / bw12), vLine g4 (col yelC) 1 (wPh w * 100)
  , note "green = up, violet = forward" 930 566 grnC
  , note ("stride " ++ fmtN (wSpeed w * gT gait) 2 ++ " m, cycle " ++ fmtN (gT gait) 2 ++ " s") 930 590 inkC
  , note ("largest push-off " ++ fmtN (negate (V.minimum (V.map ankleM out))) 2 ++ " N m/kg") 930 614 orgC
  , notes 930 640 18 dimC ["two peaks: taking the weight,", "then pushing off. In the valley", "the body passes over the foot.", "floor contact is fixed at 62 %", "(really shorter when faster)"]
  , note "angles and forces are made separately: nobody's record" 60 746 dimC
  , toyNote env, drawSelfTest env selfTest ]
  where
    gait = wGait w
    out = gOut gait
    i = floorI (wPh w * i2d np12) `mod` np12
    xt = [0, 20 .. 100]
    ankleM q = at' (iM q) 2 0 / mass12
    g4 = graph 560 570 290 100 0 100 (-0.3) 1.3
    shade g = Color (makeColorI 255 255 255 14) (rectTL (gx g) (gy g) (gw g * d2f stance12) (gh g))
    series g c sw f = curveXY g (col c) sw [ (iP q * 100, f q) | q <- V.toList out ]
    panels k ((nmA, loA, hiA, tkA), (nmM, loM, hiM, tkM)) =
      let gA = graph 560 (150 + 140 * i2f k) 290 92 0 100 loA hiA
          gM = graph 930 (150 + 140 * i2f k) 300 92 0 100 loM hiM
      in Pictures
        [ plotAxes gA "" nmA xt tkA, shade gA, series gA skyC 2.5 (\q -> at' (iAng q) k 0)
        , plotAxes gM "" nmM xt tkM, shade gM, hLine gM (col dimC) 1 0, series gM orgC 2.5 (\q -> at' (iM q) k 0 / mass12)
        , vLine gA (col yelC) 1 (wPh w * 100), vLine gM (col yelC) 1 (wPh w * 100) ]

-- 歩く人の横顔（トレッドミルの上。1 m = 290 ピクセル）。c = はかる側の足、o = 反対の足（半周期ずれ）
drawWalker12 :: World -> Inst -> Inst -> Picture
drawWalker12 w c o = Pictures
  [ Color (col dimC) (Pictures (thickLine 3 (60, fl + 3) (500, fl + 3) : [ thickLine 1.5 (x, fl + 4) (x - 10, fl + 14) | x <- takeWhile (> 70) (iterate (subtract 48) (500 - off)) ]))
  , leg (iPose o) (70, 98, 92) 20
  , Color (col inkC) (Pictures [capLine 26 (cx, hy) (cx + 4, hy - 0.42 * sc), circleAt (cx + 8) (hy - 0.58 * sc) 56])
  , Color (col (110, 138, 130)) (capLine 11 (cx + 2, hy - 0.4 * sc) (cx + 2 - 95 * sin s, hy - 0.4 * sc + 95 * cos s))
  , leg (iPose c) (226, 226, 214) 18
  , Pictures [ jointArc (px q) (d2f (m / mass12)) | (q, m) <- zip [pHip (iPose c), pKn (iPose c), pAn (iPose c)] (iM c) ]
  , if snd (iF c) > 5 then let (x, _) = px (iCop c) in Color (col grnC) (arrowLine 5 14 (x, fl) (x + d2f (fst (iF c)) * 0.28, fl - d2f (snd (iF c)) * 0.28)) else Blank
  , noteS 16 (if iP c < 0.12 then "heel strike: taking the weight" else if iP c < 0.42 then "one leg carries the body" else if iP c < stance12 then "push-off" else "swinging the leg forward") 60 134 yelC
  , note "green = ground force, orange arcs = joint moments" 60 727 dimC ]
  where
    (sc, cx, fl) = (290, 270, 660)
    low = maximum [ negate (snd (f (iPose q))) | q <- [c, o], f <- [pHeel, pToe] ]
    hy = fl - d2f low * sc
    px (a, b) = (cx + d2f a * sc, hy - d2f b * sc)
    off = d2f ((wPh w * wSpeed w * gT (wGait w) * realToFrac sc) `mod'` 48)
    s = d2f (sin (2 * pi * wPh w + 1.6) * 0.5)
    leg q hue wt = Color (col hue) (Pictures [ capLine (wt * k) (px (a q)) (px (b q)) | (k, a, b) <- [(1, pHip, pKn), (0.8, pKn, pAn), (0.5, pAn, pHeel), (0.5, pAn, pToe), (0.5, pHeel, pToe)] ])
    jointArc (x, y) m = Color (col orgC) (Pictures [if abs m > 0.05 then arcLine 4 x y (14 + 26 * min 1.6 (abs m)) (if m > 0 then -pi * 0.75 else pi * 0.25) (if m > 0 then pi * 0.25 else pi * 1.25) else Blank, circleAt x y 11])

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just KR -> new w { wSpeed = min 1.7 (roundTo 1 (wSpeed w + 0.1)) }
  Just KL -> new w { wSpeed = max 0.6 (roundTo 1 (wSpeed w - 0.1)) }
  Just KU -> pure w { wRate = min 1 (roundTo 2 (wRate w + 0.05)) }
  Just KD -> pure w { wRate = max 0.05 (roundTo 2 (wRate w - 0.05)) }
  Just (KC 'g') -> new w { wUseF = not (wUseF w) }
  Just (KC ' ') -> pure w { wPaused = not (wPaused w) }
  Just (KC 's') -> saveSvg "gait_analysis" env (draw env w) >> pure w
  _ -> pure w
  where new v = pure $! v { wGait = makeGait (wSpeed v) (wUseF v) }

-- ---------- やってみよう ----------
-- 1. スペースで止めながら、床からの力の 2 つの山がどの瞬間かを見よう。谷のとき、足はどこにある？
-- 2. → で速くすると、山と谷の差はどうなる？ 足首のモーメントは？
-- 3. G で床からの力を無視すると、関節のモーメントはどれだけ小さくなる？ 床反力計がないと何が分からない？
-- 4. ★ kn12 の 60 を 30 にすると（ひざが曲がりにくい模型）、足先は床にぶつかる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("止まっている足の股のモーメント = 手計算の重さのモーメント（" ++ fmtN hand 2 ++ " N·m、1e-9 以内）", near (m1 0) hand 1e-9 && hand > 10)
  , ("足首も：足の重さ × 0.07 m（" ++ fmtN (mf * gg12 * 0.07) 3 ++ " N·m）", near (m1 2) (mf * gg12 * 0.07) 1e-9)
  , ("床からの力を足すと、足首のモーメントは「足首からの外積」だけ変わる", near (m2 2 - m1 2) (negate (cross12 (0.1, -0.07) (30, 700))) 1e-9 && near (m2 0 - m1 0) (negate (cross12 cp (30, 700))) 1e-9)
  , ("床からの力：2 本の足の上向きの力の平均 = 体重（" ++ fmtN (2 * fz / bw12) 4 ++ "）、前後の力の平均 = 0", near (2 * fz / bw12) 1 1e-4 && near (fx / bw12) 0 1e-6)
  , ("上向きの力は 2 つ山（山 " ++ fmtN p1 2 ++ "・" ++ fmtN p2 2 ++ "、谷 " ++ fmtN va 2 ++ "）で、体重の 1 倍を超える", p1 > 1.02 && p2 > 1.02 && va < 0.95)
  , ("股の力 = 足全体の質量 × 加速度 + 重さ − 床からの力（力の合計が合う）", near (snd (iHipF c)) total 1e-9 && snd (iHipF c) < -300)
  , ("足首のモーメントは、けり出しの時期（40〜55 %）に最大（" ++ fmtN (negate mi) 2 ++ " N·m/kg）", negate mi > 1 && negate mi < 2 && atP > 0.4 && atP < 0.55)
  , ("床に着いている足は、歩く速さで後ろへ流れる（" ++ fmtN belt 2 ++ " m/s、設定 1.1 の 12 % 以内）", abs (belt / 1.1 - 1) < 0.12) ]
  where
    -- 動かない足：太ももを 30°、すね 10°、足は水平。床からの力なし → 重さだけのモーメント（手計算）
    ps = legPose12 (pi / 6) (pi / 18) 0
    still = [(0, 0), (0, 0), (0, 0)]
    m1 k = at' (fst (inverseDyn ps still [0, 0, 0] (0, 0) (0, 0))) k (0 / 0)
    cp = (fst (pAn ps) + 0.1, snd (pAn ps) - 0.07)
    m2 k = at' (fst (inverseDyn ps still [0, 0, 0] (30, 700) cp)) k (0 / 0)
    (mt, ms, mf) = (0.100 * mass12, 0.0465 * mass12, 0.0145 * mass12)
    lt = 0.245 * hgt12
    ls = 0.246 * hgt12
    s10 = sin (pi / 18)
    hand = gg12 * (mt * 0.433 * lt * 0.5 + ms * (lt * 0.5 + 0.433 * ls * s10) + mf * (lt * 0.5 + ls * s10 + 0.07))
    out = gOut (wGait world0)
    n = 20000 :: Int
    fs = [ grf12 ((i2d k + 0.5) / i2d n) 1.1 | k <- [0 .. n - 1] ]
    fx = foldl' (\s f -> s + fst f / i2d n) 0 fs
    fz = foldl' (\s f -> s + snd f / i2d n) 0 fs
    ups = U.generate 101 (\k -> snd (grf12 (i2d k / 100 * stance12 * 0.9999) 1.1) / bw12)
    p1 = U.maximum (U.slice 0 50 ups)
    p2 = U.maximum (U.slice 51 50 ups)
    va = ups U.! 50
    c = out V.! 60
    total = foldl' (+) 0 (zipWith (\m a -> m * (snd a + gg12)) [mt, ms, mf] (iAcc c)) - snd (iF c)
    ankles = V.convert (V.map (\q -> at' (iM q) 2 0 / mass12) out) :: U.Vector Double
    mi = U.minimum ankles
    atP = i2d (U.minIndex ankles) / i2d np12
    heelX k = fst (pHeel (iPose (out V.! k)))
    belt = (heelX 24 - heelX 84) / (0.3 * gT (wGait world0))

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

floorI :: Double -> Int
floorI v = floor (clampv v (-1e15) 1e15)

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

-- リストの要素を全部、今すぐ計算する
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs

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
