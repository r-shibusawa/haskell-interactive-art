-- ============================================
-- 71-14 体の感覚を音で 🔊 ─ 固有感覚（自分の関節の角度・速さ・力の入れぐあい）を聞く
-- 重力のある 2 リンクの腕（運動方程式を 4 次のルンゲ–クッタで計算）が目標を追う。関節の角度 → 音の高さ、速さ → 音の大きさ、
-- トルク（力の入れぐあい）→ 低いうなり。おもりを持つと、同じ動きでも力が必要になり、うなりが大きくなる。ロボットの音はシリーズ 21 の 14
-- 操作：クリック 音を出す / W おもり 0 → 1 → 3 kg / A 目標を自動で動かす（OFF ならマウス）/ M 消音 / ↑↓ 目標の速さ
-- 音は「鳴りっぱなしの音」の代わりに、短い音を 0.15 秒ごとにくり返す（音量は小さめから）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortBy)
import qualified Data.Sequence as Seq
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

la, lb, ma, mb, grav :: Double
la = 0.5                                      -- ★ リンクの長さ（m）
lb = 0.4
ma = 2.0                                      -- ★ 先端の質量（kg）
mb = 1.2
grav = 9.81

kp, kd, tmax :: [Double]
kp = [120, 80]                                -- ★ PD ゲイン
kd = [18, 10]
tmax = [60, 35]                               -- ★ モータのトルクの上限

fric :: Double
fric = 0.3                                    -- ★ 関節の摩擦

loads :: [Double]
loads = [0, 1, 3]                             -- ★ おもり（kg）

soundEvery :: Int
soundEvery = 9                                -- ★ 何フレームごとに音を出すか（9 フレーム = 0.15 秒）

data World = World
  { wQ      :: !(Double, Double)              -- 関節の角度
  , wQd     :: !(Double, Double)              -- 関節の角速度
  , wTau    :: !(Double, Double)              -- トルク
  , wTgt    :: !(Double, Double)              -- 目標の姿勢
  , wTauH   :: Seq.Seq (Double, Double)       -- トルクの記録（最近 6 秒）
  , wLoad   :: !Int
  , wAuto   :: !Bool
  , wMuted  :: !Bool
  , wSpeed  :: !Double
  , wSimT   :: !Double
  , wAudio  :: !Bool                          -- クリックかキーで音が始まる
  , wFrame  :: !Int
  , wTest   :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "71-14 Proprioception as sound" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = step
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World (0.4, 0.6) (0, 0) (0, 0) (0.5, 0.3) Seq.empty 0 True False 1 0 False 0 []

-- ★ 運動方程式 M(q) q'' + c(q, q') + g(q) = τ − 摩擦（角度は水平から、上が +）
massMat :: (Double, Double) -> Double -> ((Double, Double), (Double, Double))
massMat (_, q2) m2 =
  let c2 = cos q2
      a = (ma + m2) * la * la + m2 * lb * lb + 2 * m2 * la * lb * c2
      b = m2 * lb * lb + m2 * la * lb * c2
  in ((a, b), (b, m2 * lb * lb))

gravTorque :: (Double, Double) -> Double -> (Double, Double)
gravTorque (q1, q2) m2 =
  let c1 = cos q1
      c12 = cos (q1 + q2)
  in ((ma + m2) * grav * la * c1 + m2 * grav * lb * c12, m2 * grav * lb * c12)

armAcc :: (Double, Double) -> (Double, Double) -> (Double, Double) -> Double -> Double -> (Double, Double)
armAcc qq (v1, v2) (t1, t2) m2 fr =
  let ((m00, m01), (m10, m11)) = massMat qq m2
      h = m2 * la * lb * sin (snd qq)
      cv0 = negate h * (2 * v1 * v2 + v2 * v2)
      cv1 = h * v1 * v1
      (g0, g1) = gravTorque qq m2
      r0 = t1 - fr * v1 - cv0 - g0
      r1 = t2 - fr * v2 - cv1 - g1
      det = m00 * m11 - m01 * m10
  in ((m11 * r0 - m01 * r1) / det, (m00 * r1 - m10 * r0) / det)

armEnergy :: (Double, Double) -> (Double, Double) -> Double -> Double
armEnergy qq (v1, v2) m2 =
  let ((m00, m01), (_, m11)) = massMat qq m2
      ke = 0.5 * (m00 * v1 * v1 + 2 * m01 * v1 * v2 + m11 * v2 * v2)
  in ke + (ma + m2) * grav * la * sin (fst qq) + m2 * grav * lb * sin (fst qq + snd qq)

-- 状態 [q1, q2, ω1, ω2] の微分（rk4 に渡す形）
armDeriv :: (Double, Double) -> Double -> Double -> [Double] -> [Double]
armDeriv tq m2 fr x = case x of
  [a, b, c, d] -> let (a1, a2) = armAcc (a, b) (c, d) tq m2 fr in [c, d, a1, a2]
  _ -> [0, 0, 0, 0]

-- ★ 制御：PD + 重力の打ち消し（おもりを知らない「いつもの腕」の重さで計算する）→ トルクの上限で頭打ち
control :: (Double, Double) -> (Double, Double) -> (Double, Double) -> (Double, Double)
control (q1, q2) (v1, v2) (t1, t2) =
  let (g0, g1) = gravTorque (q1, q2) mb
      one i goal q v g = let tm = at' tmax i 0 in clampv (at' kp i 0 * (goal - q) - at' kd i 0 * v + g) (negate tm) tm
  in (one 0 t1 q1 v1 g0, one 1 t2 q2 v2 g1)

ik2 :: Double -> Double -> (Double, Double)
ik2 x y =
  let r = clampv (hypot x y) 0.15 (la + lb - 0.01)
      a = atan2 y x
      c2 = clampv ((r * r - la * la - lb * lb) / (2 * la * lb)) (-1) 1
      q2 = acos c2
  in (a - atan2 (lb * sin q2) (la + lb * cos q2), q2)

-- ★ 角度 → 音の高さ（約 190〜770 Hz）
pitchOf :: Double -> Double
pitchOf angle = 220 * 2 ** (clampv angle (-pi) pi / pi + 0.8)

armScale :: Env -> Float
armScale env = min 300 (envH env * 0.36)

armBase :: Env -> (Float, Float)
armBase env = (envW env * 0.22, envH env * 0.45)

step :: Env -> Float -> World -> IO World
step env _ w0 = do
  let w = simStep env w0
  if wAudio w && not (wMuted w) && wFrame w `mod` soundEvery == 0 then playSound w else pure ()
  pure w

simStep :: Env -> World -> World
simStep env w =
  let simT = wSimT w + 1 / 60
      sc = realToFrac (armScale env) :: Double
      (bx, by) = armBase env
      (mx, my) = mouseP env
      tgt = if wAuto w then let a = simT * 0.9 * wSpeed w in ik2 (0.55 + 0.25 * cos a) (0.15 + 0.3 * sin (2 * a))
            else ik2 (realToFrac (mx - bx) / sc) (realToFrac (by - my) / sc)
      m2 = mb + at' loads (wLoad w) 0
      sub (q, qd, _) _ =      -- 1 ms × 16
        let tau = control q qd tgt
            s = rk4 (armDeriv tau m2 fric) [fst q, snd q, fst qd, snd qd] 0.001
        in case s of
             [a, b, c, d] | all isFin s -> ((a, b), (clampv c (-30) 30, clampv d (-30) 30), tau)
             _ -> ((0.4, 0.6), (0, 0), tau)
      (q', qd', tau') = foldl' sub (wQ w, wQd w, wTau w) [1 .. 16 :: Int]
      h = wTauH w Seq.|> tau'
  in w { wSimT = simT, wTgt = tgt, wQ = q', wQd = qd', wTau = tau', wTauH = if Seq.length h > 360 then Seq.drop 1 h else h, wFrame = wFrame w + 1 }

-- ---- 音：関節ごとに三角波 1 つ、力のうなりにのこぎり波 1 つ（短い音をくり返す）
playSound :: World -> IO ()
playSound w = do
  let dur = 0.16
      (q1, q2) = wQ w
      (v1, v2) = wQd w
      (t1, t2) = wTau w
      joint q v = let vol = clampv (abs v / 6) 0 1 * 0.5 in if vol > 0.02 then playHz (realToFrac (pitchOf q)) dur Triangle (realToFrac vol) else pure ()
      hum = clampv ((abs t1 / at' tmax 0 1 + abs t2 / at' tmax 1 1) / 2) 0 1 * 0.6
  joint q1 v1
  joint q2 v2
  if hum > 0.02 then playHz 55 dur Sawtooth (realToFrac hum) else pure ()

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Proprioception as sound: angle -> pitch, speed -> loudness, effort -> hum"
      ("Click start sound" ++ (if wAudio w then " (ON)" else "") ++ "   W load " ++ jsNum load ++ " kg   A auto target " ++ (if wAuto w then "ON" else "OFF (mouse)") ++ "   M mute " ++ (if wMuted w then "ON" else "OFF") ++ "   Up/Down target speed x" ++ fmtN (wSpeed w) 1)
  -- ---- 腕
  , Color (colA 110 teal) (polyline 4 [p 0 0, uncurry p t1, uncurry p t2])
  , Color (col ink) (polyline 12 [p 0 0, uncurry p e1, uncurry p e2])
  , Color (col ink) (Pictures [ uncurry circleAt pt 12 | pt <- [p 0 0, uncurry p e1, uncurry p e2] ])
  , Color (col steel) (uncurry circleAt (p 0 0) 26), Color (col orng) (uncurry circleAt (uncurry p e1) 20)
  , let wsz = 16 + 10 * f2 load
        (ex2, ey2) = uncurry p e2
    in Color (col (if load > 0 then gold else orng)) (rectTL (ex2 - wsz / 2) (ey2 - wsz / 2) wsz wsz)
  , note "light green = target pose" 40 (by + sc * 0.55) dimc 14
  , plotAxes g "time (last 6 s)" "torque (N.m): orange = joint 1, purple = joint 2. A load shifts it up" [] [negate tm0, 0, tm0]
  , drawCurve g [ fst t | t <- hist ] orng 2, drawCurve g [ snd t | t <- hist ] plum 2
  -- ---- 体の感覚のメーター
  , note "Proprioception (sensors inside your own body)" px 112 ink 15
  , Pictures [ let y = 130 + i2f i * 44
                   mid = px + 140 + (pw - 200) / 2
                   half = (pw - 200) / 2
                   len = f2 (clampv (v / top) (-1) 1) * half
               in Pictures [ note nm px (y + 18) ink 14
                           , Color (col panelc) (rectTL (px + 140) (y + 4) (pw - 200) 20)
                           , Color (col c) (rectTL (min mid (mid + len)) (y + 4) (abs len) 20)
                           , Color (col dimc) (lineW 1.5 (mid, y) (mid, y + 28))
                           , note (fmtN v 2) (px + pw - 50) (y + 18) ink 14 ]
             | (i, (nm, v, top, c)) <- zip [0 :: Int ..] rows ]
  , note "As sound:" px sy ink 14
  , note ("Joint 1 -> " ++ fmtN (pitchOf q1) 0 ++ " Hz, joint 2 -> " ++ fmtN (pitchOf q2) 0 ++ " Hz") px (sy + 24) steel 14
  , note "(triangle waves, loudness = speed)" px (sy + 42) steel 14
  , note ("Hum (sawtooth 55 Hz) loudness = effort " ++ fmtN (abs tq1 / tm0 + abs tq2 / tm1) 2) px (sy + 66) orng 14
  , if sat then note "Torque hits the limit! (too heavy / too fast)" px (sy + 96) crim 14
    else Pictures [ note "The controller is not told about the load: the arm" px (sy + 96) dimc 14
                  , note "feels \"heavy\" and adds more force" px (sy + 114) dimc 14 ]
  , if wAudio w then Blank else note "Click to start the sound (start with low volume)" px (sy + 144) crim 14
  , drawSelfTest env (wTest w) ]
  where
    load = at' loads (wLoad w) 0
    sc = armScale env
    (bx, by) = armBase env
    (q1, q2) = wQ w
    (tq1, tq2) = wTau w
    (g1, g2) = wTgt w
    p x y = (bx + f2 x * sc, by - f2 y * sc)
    e1 = (la * cos q1, la * sin q1)
    e2 = (fst e1 + lb * cos (q1 + q2), snd e1 + lb * sin (q1 + q2))
    t1 = (la * cos g1, la * sin g1)
    t2 = (fst t1 + lb * cos (g1 + g2), snd t1 + lb * sin (g1 + g2))
    tm0 = at' tmax 0 1
    tm1 = at' tmax 1 1
    g = G 80 (envH env - 230) (envW env * 0.5 - 100) 150 0 360 (negate tm0) tm0
    hist = foldr (:) [] (wTauH w)
    px = envW env * 0.6
    pw = envW env - px - 40
    rows = [ ("Joint 1 angle", q1, pi, steel), ("Joint 2 angle", q2, pi, steel), ("Joint 1 speed", fst (wQd w), 6, teal)
           , ("Joint 2 speed", snd (wQd w), 6, teal), ("Joint 1 torque", tq1, tm0, orng), ("Joint 2 torque", tq2, tm1, orng) ]
    sy = 130 + 6 * 44 + 20
    sat = abs tq1 >= tm0 - 1e-9 || abs tq2 >= tm1 - 1e-9

event :: Env -> Event -> World -> IO World
event _ ev w = pure $ case ev of
  EventKey (MouseButton LeftButton) Down _ _ -> w { wAudio = True }
  EventKey k Down _ _ -> key k w { wAudio = True }
  _ -> w
  where
    key k v = case k of
      Char c | c == 'w' || c == 'W' -> v { wLoad = (wLoad v + 1) `mod` length loads }
             | c == 'a' || c == 'A' -> v { wAuto = not (wAuto v) }
             | c == 'm' || c == 'M' -> v { wMuted = not (wMuted v) }
      SpecialKey KeyUp -> v { wSpeed = min 3 (wSpeed v + 0.25) }
      SpecialKey KeyDown -> v { wSpeed = max 0.25 (wSpeed v - 0.25) }
      _ -> v

-- ---------- やってみよう ----------
-- 1. 目を閉じて音だけを聞き、腕がいま上にあるか下にあるか当ててみよう
-- 2. W でおもりを 3 kg にすると、うなりはどう変わる？ 腕は目標より下がる？（制御はおもりを知らない）
-- 3. ↑ で目標を速く動かすと、トルクが上限に当たる。そのとき音と動きはどうなる？
-- 4. pitchOf を変えて、角度を和音や音階に対応させてみよう（soundEvery を変えると音の刻みが変わる）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("質量行列 M(q) は対称で正定値（20 の姿勢）", okM)
  , ("トルク 0・摩擦 0 なら、0.5 秒後も全エネルギーは保存（相対誤差 < 1e-6）", abs (energyOf sEnd - e0) / abs e0 < 1e-6)
  , ("腕をまっすぐ水平にしたときの重力のトルク = (m_A + m_B) g l_A + m_B g l_B と m_B g l_B", near (fst gH) ((ma + mb) * grav * la + mb * grav * lb) 1e-12 && near (snd gH) (mb * grav * lb) 1e-12)
  , ("重力をちょうど打ち消すトルクなら、止まった腕は止まったまま（加速度 0）", abs (fst a0) < 1e-12 && abs (snd a0) < 1e-12)
  , ("おもり 3 kg を持つと、同じ姿勢を保つトルクが増える", fst (gravTorque (0.2, 0.3) (mb + 3)) > fst (gravTorque (0.2, 0.3) mb) && snd (gravTorque (0.2, 0.3) (mb + 3)) > snd (gravTorque (0.2, 0.3) mb))
  , ("どんな角度でも音の高さは 150〜900 Hz に入る", okP)
  , ("目標の姿勢を作る逆運動学：FK(IK(p)) = p", okIK) ]
  where
    okM = and [ m01 == m10 && m00 > 0 && m00 * m11 - m01 * m10 > 0
              | k <- [0 .. 19 :: Int], let ((m00, m01), (m10, m11)) = massMat (0.3 * i2d k, -3 + 0.3 * i2d k) (mb + 1) ]
    s0 = [0.3, 0.9, 1.5, -2.0]
    energyOf s = case s of
      [a, b, c, d] -> armEnergy (a, b) (c, d) mb
      _ -> 0 / 0
    e0 = energyOf s0
    sEnd = foldl' (\s _ -> rk4 (armDeriv (0, 0) mb 0) s 0.001) s0 [1 .. 500 :: Int]
    gH = gravTorque (0, 0) mb
    a0 = armAcc (0.4, 0.7) (0, 0) (gravTorque (0.4, 0.7) mb) mb fric
    okP = and [ f >= 150 && f <= 900 | a <- takeWhile (<= 4) (iterate (+ 0.1) (-4)), let f = pitchOf a ]
    okIK = and [ hypot (ex - x) (ey - y) <= 1e-9
               | k <- [0 .. 29 :: Int]
               , let x = 0.2 + 0.6 * (i2d k / 30)
               , let y = -0.3 + 0.02 * i2d k
               , let (a, b) = ik2 x y
               , let ex = la * cos a + lb * cos (a + b)
               , let ey = la * sin a + lb * sin (a + b) ]

-- ==================================================
-- ここから下は「フィジカル AI の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（工房の朝：明るい灰色の作業台、信号のオレンジ = 行動・命令、鋼の青 = 知覚・センサ）
type RGB = (Float, Float, Float)

bgc, ink, orng, steel, teal, plum, gold, crim, dimc, panelc, linec, okc :: RGB
bgc = (236, 233, 227)                         -- 背景（あたたかい明るい灰色）
ink = (34, 36, 42)                            -- 文字（濃い墨色）
orng = (226, 100, 28)                         -- 信号のオレンジ（行動・命令）
steel = (44, 98, 150)                         -- 鋼の青（知覚・センサ）
teal = (20, 130, 112)
plum = (132, 72, 156)
gold = (184, 134, 10)
crim = (200, 50, 60)
dimc = (112, 108, 102)
panelc = (224, 220, 212)
linec = (184, 178, 168)
okc = (34, 136, 70)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- clampv(v, a, b)：はさむ（NaN なら a に戻す）
clampv :: Double -> Double -> Double -> Double
clampv v a b = if v < a then a else if v > b then b else if isNaN v then a else v

clampF' :: Float -> Float -> Float -> Float
clampF' v a b = if v < a then a else if v > b then b else if isNaN v then a else v

sumOf :: [Double] -> Double                   -- 左から順に足す（JavaScript の for と同じ順番）
sumOf = foldl' (+) 0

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

-- JavaScript の a % b（小数でもちょうど。符号は a と同じ）
jsMod :: Double -> Double -> Double
jsMod a b
  | not (isFin a) || isNaN b || b == 0 = 0 / 0
  | isInfinite b = a
  | abs a < abs b = a
  | otherwise = let ra = toRational a
                    rb = toRational b
                    q = truncate (ra / rb) :: Integer
                in fromRational (ra - rb * fromIntegral q)

-- 角度を −π〜π に（p5.js 版の wrapPi と同じ計算）
wrapPi :: Double -> Double
wrapPi a = let m = jsMod (a + pi) (2 * pi)
               m' = if m < 0 then m + 2 * pi else m
           in m' - pi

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

maxOr :: Ord a => a -> [a] -> a
maxOr d xs = if null xs then d else maximum xs

minOr :: Ord a => a -> [a] -> a
minOr d xs = if null xs then d else minimum xs

-- リストの i 番目を f で変える
modifyAt :: Int -> (a -> a) -> [a] -> [a]
modifyAt i f xs = [if k == i then f x else x | (k, x) <- zip [0 ..] xs]

setAt :: Int -> a -> [a] -> [a]
setAt i v = modifyAt i (const v)

-- 長さ n までに（古いものから捨てる。p5.js 版の push → shift）
pushCap :: Int -> a -> [a] -> [a]
pushCap n v xs = let ys = xs ++ [v] in if length ys > n then drop (length ys - n) ys else ys

zip4' :: [a] -> [b] -> [c] -> [d] -> [(a, b, c, d)]
zip4' (a : as) (b : bs) (c : cs) (d : ds) = (a, b, c, d) : zip4' as bs cs ds
zip4' _ _ _ _ = []

zipWith4' :: (a -> b -> c -> d -> e) -> [a] -> [b] -> [c] -> [d] -> [e]
zipWith4' f as bs cs ds = [ f a b c d | (a, b, c, d) <- zip4' as bs cs ds ]

forceL :: [Double] -> [Double]
forceL xs = foldl' (flip seq) () xs `seq` xs

-- 最初にいちばん大きい値の番号（同点なら小さい番号）
argMax :: [Double] -> Int
argMax xs = fst (foldl' (\(bi, bv) (i, v) -> if v > bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))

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

-- v.toFixed(d) そのまま（−0.0000 も残す）
toFixed :: Double -> Int -> String
toFixed v d
  | not (isFin v) = jsNum v
  | otherwise = (if v < 0 then "-" else "") ++ fixedDigits (floor (toRational (abs v) * 10 ^ d + 1 / 2)) d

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

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\(Rng s) -> let a = s + 0x6d2b79f5 in (rndOut a, Rng a))

rndInt :: Int -> Int -> R Int                 -- a〜b の整数
rndInt a b = do u <- rnd; pure (a + floor (u * i2d (b - a + 1)))

-- 標準正規分布（ボックス-ミュラー、u = 1 − rnd() なので log(0) にならない）
randn :: R Double
randn = do
  u0 <- rnd
  v <- rnd
  let u = 1 - u0
  pure (sqrt (-2 * log u) * cos (2 * pi * v))

-- 確率 p !! i で i を返す（rnd() を 1 回だけ引く）
sampleFrom :: [Double] -> R Int
sampleFrom p = do
  u0 <- rnd
  let u = u0 * sumOf p
      go _ _ [] = length p - 1
      go i c (v : vs) = let c' = c + v in if u < c' then i else go (i + 1) c' vs
  pure (go 0 0 p)

-- n 回くり返して結果を順に集める（1 回ずつ状態を進める）
replicateR :: Int -> R a -> R [a]
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

-- 乱数を使う左たたみ込み（JavaScript の for で状態を書きかえていく計算）
foldlR :: (b -> a -> R b) -> b -> [a] -> R b
foldlR f = go
  where go !acc [] = pure acc
        go !acc (x : xs) = f acc x >>= \a -> go a xs

-- ---- 物理の道具
-- ★ 4 次のルンゲ–クッタ：x' = f(x) を dt だけ進める
rk4 :: ([Double] -> [Double]) -> [Double] -> Double -> [Double]
rk4 f x dt =
  let k1 = f x
      k2 = f (zipWith (\v k -> v + 0.5 * dt * k) x k1)
      k3 = f (zipWith (\v k -> v + 0.5 * dt * k) x k2)
      k4 = f (zipWith (\v k -> v + dt * k) x k3)
  in forceL (zipWith (\v (a, b, c, d) -> v + (dt / 6) * (a + 2 * b + 2 * c + d)) x (zip4' k1 k2 k3 k4))

-- 遅れの箱：n 回前に入れた値が出てくる
data Lag a = Lag { lagBuf :: Seq.Seq a, lagK :: !Int }

lagNew :: Int -> a -> Lag a
lagNew n v0 = Lag (Seq.replicate (max 1 (n + 1)) v0) 0

-- 値 v を入れて、(出てきた値, 新しい箱)
lagPush :: Lag a -> a -> (a, Lag a)
lagPush (Lag buf k) v =
  let buf' = Seq.update k v buf
      k' = (k + 1) `mod` Seq.length buf'
  in (Seq.index buf' k', Lag buf' k')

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

-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> thickPath w pts
  _ -> Blank

-- arr !! i を x = i に。長いときは間引いて 600 点まで
drawCurve :: G -> [Double] -> RGB -> Float -> Picture
drawCurve g arr c sw = drawCurveX g arr c sw i2d

-- arr !! i を x = xOf i に
drawCurveX :: G -> [Double] -> RGB -> Float -> (Int -> Double) -> Picture
drawCurveX g arr c sw xOf =
  let n = length arr
      stride = max 1 ((n + 599) `div` 600)
      pts = [ (gX g (xOf i), gY g v) | (i, v) <- zip [0 ..] arr, i `mod` stride == 0, isFin v ]
  in Color (col c) (polyline sw pts)

-- 凡例：items = [(色, 名前)]
legend :: Float -> Float -> [(RGB, String)] -> Picture
legend x y items = Pictures [ Pictures [ Color (col c) (rectTL x (yy - 5) 16 10), sayLM s (x + 22) yy 14 (col ink) ] | (k, (c, s)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]

-- 矢印（太さ sw、頭の大きさ hs）
arrowLine :: Float -> Color -> (Float, Float) -> (Float, Float) -> Float -> Picture
arrowLine sw c (x1, y1) (x2, y2) hs =
  let l0 = hyp (x2 - x1) (y2 - y1)
      l = if l0 == 0 then 1 else l0
      ux = (x2 - x1) / l
      uy = (y2 - y1) / l
  in Color c (Pictures [ lineW sw (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
                       , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ])

hyp :: Float -> Float -> Float
hyp a b = sqrt (a * a + b * b)

-- ---- 音の道具（Art.Sound）。全体の音量 master は 0.2 以下
master :: Float
master = 0.12                                 -- ★ 全体の音量（0.2 以下にしておく）

-- 1 音：周波数、長さ（秒）、波形、音量（0〜1、master を掛ける）
playHz :: Float -> Float -> Wave -> Float -> IO ()
playHz freq dur wave vol = playTone freq (min 0.2 master * clampF' vol 0.001 1) dur wave

midiHz :: Int -> Float
midiHz mi = 440 * 2 ** (i2f (mi - 69) / 12)

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- 画面の文字は ASCII だけ（∞ や − などは近い ASCII に直す）
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '∞' -> "inf"; '−' -> "-"; '×' -> "x"; '≈' -> "~"; '≤' -> "<="; '≥' -> ">="; '→' -> "->"; '←' -> "<-"
          '·' -> "."; '…' -> "..."; '✓' -> "OK"; '✗' -> "x"; 'π' -> "pi"; 'α' -> "a"; 'β' -> "b"; 'θ' -> "th"
          'ω' -> "w"; 'τ' -> "tau"; 'Δ' -> "d"; '°' -> " deg"; '²' -> "^2"; 'μ' -> "mu"; '±' -> "+-"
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

-- 幅 w に収まるように単語の切れ目で折り返す（単語の間の空白の数はそのまま）
wrapText :: Float -> Float -> String -> [String]
wrapText w size s = concatMap wrapLine (lines s)
  where
    wrapLine ln = go "" (toks (dropWhile (== ' ') ln))
    -- (単語, うしろの空白)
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
frameTL wt x y w h = thickPath wt [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y - wt / 2)]

-- 太さ wt の線分
lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture
lineW = thickLine

-- 点 (x, y) が長方形 (bx, by, bw, bh) の中か（左上を含み、右下を含まない）
inBox :: (Float, Float) -> (Float, Float, Float, Float) -> Bool
inBox (mx, my) (bx, by, bw, bh) = mx >= bx && mx < bx + bw && my >= by && my < by + bh

-- パネル（p5.js 版の角の丸い長方形）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Color (col panelc) (rectTL x y w h)

-- 左上の見出しと操作の説明（説明は幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (say t 30 38 22 (col ink) : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])

-- ---- 自己テストの道具
near :: Double -> Double -> Double -> Bool
near a b tol = isFin a && abs (a - b) <= tol

noNaN :: [Double] -> Bool                     -- NaN がない（∞ はよい）
noNaN = not . any isNaN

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
drawSelfTest env rs = drawSelfTestAt (envW env - 210) (envH env - 14) rs

drawSelfTestAt :: Float -> Float -> [(String, Bool)] -> Picture
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col okc else col crim)
