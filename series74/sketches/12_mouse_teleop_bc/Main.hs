-- ============================================
-- 74-12 自分でお手本を見せる ─ マウスでアームの先（手先）を動かし、丸い物（桃）を押して黄色の目標に入れるお手本を見せる（遠隔操作）。
-- 見せるたびに（観測, 行動）がたまり、その場で行動クローニング。スペースでロボットにまかせると、まねして押す。
-- はじめから「回りこんで押す」計画のお手本（スクリプト）が 3 本入っている。自分のお手本を足すと、どう変わる？
-- 観測 = [物 − 手先, 目標 − 物]、行動 = 手先の速度。アームの角度は逆運動学（シリーズ 21）で手先から計算。
-- 操作：ドラッグ お手本を見せる / スペース ロボットにまかせる / N 置き直す / E 計画のお手本を 1 本足す / C お手本を全部消す / R 最初から
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortBy)
import qualified Data.Sequence as Seq
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

eeR, puckR, goalRad, vStep :: Double
eeR = 0.035                                   -- ★ 手先の大きさ
puckR = 0.05                                  -- ★ 物の大きさ
goalRad = 0.08                                -- ★ 目標の半径
vStep = 0.012                                 -- ★ 1 歩の最大移動

goal12 :: P
goal12 = (0.5, 0.2)                           -- ★ 目標

maxSteps12, trainAfter, stepsPerFrame :: Int
maxSteps12 = 450                              -- ★ 1 回の最大歩数
trainAfter = 800                              -- ★ データが増えたら学ぶ回数
stepsPerFrame = 20                            -- ★ 1 フレームの回数

type P = (Double, Double)

data World = World
  { wEe, wPuck   :: !P
  , wX, wY       :: DS
  , wDemoCount   :: !Int
  , wNet         :: !Net
  , wOpt         :: !Adam
  , wTrainLeft   :: !Int
  , wLossHist    :: [Double]
  , wRobotOn     :: !Bool
  , wRecording   :: !Bool
  , wRecSteps    :: !Int
  , wTSteps      :: !Int
  , wWins, wTries :: !Int
  , wTrail       :: Seq.Seq P
  , wSeedNo      :: !Int
  , wFlash       :: !Int
  , wFlashMsg    :: String
  , wFlashOk     :: !Bool
  , wRng         :: !Rng
  , wTest        :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "74-12 Mouse teleop BC" (restart world0))
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure (restart world0) { wTest = selfTest }
  , skStep  = \env _ w -> pure (step env w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World (0.5, 0.85) (0.5, 0.6) Seq.empty Seq.empty 0 (Net [] []) (Adam 0 [] []) 0 [] True False 0 0 0 0 Seq.empty 1 0 "" False (rngOf 1) []

-- 机の画面上の位置と大きさ (ax, ay, tabS)
tableGeo :: Env -> (Float, Float, Float)
tableGeo env = (40, 100, min (envH env - 170) (envW env * 0.5))

toTable :: Env -> (Float, Float) -> P
toTable env (mx, my) = let (ax, ay, s) = tableGeo env in (realToFrac ((mx - ax) / s), realToFrac ((my - ay) / s))

restart :: World -> World
restart w = let (w', g) = runWith (rngOf (7412 + wSeedNo w)) $ do
                  net <- makeNet [4, 32, 32, 2]
                  w1 <- foldlR (\x _ -> addScriptDemo x) w { wX = Seq.empty, wY = Seq.empty, wDemoCount = 0, wNet = net, wOpt = makeAdam net, wLossHist = [] } [1 .. 3 :: Int]
                  place w1 { wTrainLeft = trainAfter * 2, wWins = 0, wTries = 0 }
            in w' { wRng = g }

place :: World -> R World
place w = do
  a <- rnd; b <- rnd; c <- rnd
  pure w { wPuck = (0.3 + a * 0.4, 0.5 + b * 0.2), wEe = (0.3 + c * 0.4, 0.88), wTSteps = 0, wTrail = Seq.empty }

obs12 :: P -> P -> U.Vector Double
obs12 (e0, e1) (p0, p1) = U.fromList [(p0 - e0) * 4, (p1 - e1) * 4, (fst goal12 - p0) * 4, (snd goal12 - p1) * 4]

-- ★ 押す物理：手先が動いたあと、物と重なっていたら、重なった分だけ物を押し出す
pushStep :: P -> P -> P -> (P, P)
pushStep (e0, e1) (p0, p1) (v0, v1) =
  let ex = clampv (e0 + v0) 0.02 0.98
      ey = clampv (e1 + v1) 0.02 0.98
      dx = p0 - ex
      dy = p1 - ey
      d = orOne9 (hypot dx dy)
      ov = eeR + puckR - d
  in if ov > 0 then ((ex, ey), (clampv (p0 + (dx / d) * ov) puckR (1 - puckR), clampv (p1 + (dy / d) * ov) puckR (1 - puckR))) else ((ex, ey), (p0, p1))
  where orOne9 v = if v == 0 || isNaN v then 1e-9 else v

inGoal :: P -> Bool
inGoal (p0, p1) = hypot (p0 - fst goal12) (p1 - snd goal12) < goalRad - 0.02

capV :: P -> P
capV (v0, v1) = let l = hypot v0 v1 in if l > vStep then ((v0 * vStep) / l, (v1 * vStep) / l) else (v0, v1)

-- ★ 計画のお手本：物の「目標と反対側」に回りこみ（物の前にいたら横へよける）、そこから目標の方向へ押す
scriptV :: P -> P -> P
scriptV (e0, e1) (p0, p1)
  | dB < 0.02 = let side = rx * negate ny + ry * nx
                    cx = negate (negate ny) * side * 0.3
                    cy = negate nx * side * 0.3
                in capV ((nx + cx) * vStep, (ny + cy) * vStep)                    -- 押す（線からずれたら少し戻す）
  | front > -0.03 && hypot rx ry < puckR + eeR + 0.06 =
      let sx = negate ny
          sy = nx
          sg = if rx * sx + ry * sy >= 0 then 1 else -1
      in capV ((sg * sx - nx * 0.5) * vStep, (sg * sy - ny * 0.5) * vStep)    -- 物の前：横へ回る
  | otherwise = capV (bx - e0, by - e1)
  where
    nx0 = fst goal12 - p0
    ny0 = snd goal12 - p1
    nl = let l = hypot nx0 ny0 in if l == 0 || isNaN l then 1 else l
    nx = nx0 / nl
    ny = ny0 / nl
    bx = p0 - nx * (puckR + eeR + 0.015)
    by = p1 - ny * (puckR + eeR + 0.015)
    rx = e0 - p0
    ry = e1 - p1
    front = rx * nx + ry * ny
    dB = hypot (e0 - bx) (e1 - by)

vAct :: P -> U.Vector Double
vAct (v0, v1) = U.fromList [v0 / vStep, v1 / vStep]

-- 計画のお手本を 1 本ぶん記録（成功するまで、最大 maxSteps12 歩）
addScriptDemo :: World -> R World
addScriptDemo w = do
  a <- rnd; b <- rnd; c <- rnd
  let go t e p xs ys
        | t >= maxSteps12 || inGoal p = (xs, ys)
        | otherwise = let v = scriptV e p
                          (e', p') = pushStep e p v
                      in go (t + 1 :: Int) e' p' (xs Seq.|> obs12 e p) (ys Seq.|> vAct v)
      (xs', ys') = go 0 (0.3 + a * 0.4, 0.88) (0.3 + b * 0.4, 0.5 + c * 0.2) (wX w) (wY w)
  pure w { wX = xs', wY = ys', wDemoCount = wDemoCount w + 1, wTrainLeft = trainAfter }

policyV :: Net -> P -> P -> P
policyV nt e p = let o = netOut nt (obs12 e p) in capV (outAt o 0 * vStep, outAt o 1 * vStep)

step :: Env -> World -> World
step env w0 = let (w', g) = runWith (wRng w0) act in w' { wRng = g, wFlash = if wFlash w' > 0 then wFlash w' - 1 else 0 }
  where
    act = do
      w1 <- if wTrainLeft w0 > 0 && not (Seq.null (wX w0)) then do
              seedRng (7413 + wTrainLeft w0)
              let n = min stepsPerFrame (wTrainLeft w0)
              (s, nt, op) <- foldlR (\(a, nt, op) _ -> do { (l, nt', op') <- fitStep nt op (wX w0) (wY w0) 32 0.003 Nothing; pure (a + l, nt', op') }) (0, wNet w0, wOpt w0) [1 .. n]
              let lh = wLossHist w0 ++ [s / i2d stepsPerFrame]
              pure w0 { wNet = nt, wOpt = op, wTrainLeft = wTrainLeft w0 - n, wLossHist = if length lh > 400 then drop 1 lh else lh }
            else pure w0
      -- ---- 動かす：ドラッグ中は人、そうでなければロボット
      if wRecording w1 then do
        let (m0, m1) = toTable env (mouseP env)
            (e0, e1) = wEe w1
            v = capV (m0 - e0, m1 - e1)
            (e', p') = pushStep (wEe w1) (wPuck w1) v
        pure w1 { wX = wX w1 Seq.|> obs12 (wEe w1) (wPuck w1), wY = wY w1 Seq.|> vAct v, wRecSteps = wRecSteps w1 + 1, wEe = e', wPuck = p' }
      else if wRobotOn w1 then robot (2 :: Int) w1
      else pure w1
    robot 0 w = pure w
    robot k w = do
      let (e', p') = pushStep (wEe w) (wPuck w) (policyV (wNet w) (wEe w) (wPuck w))
          w' = w { wEe = e', wPuck = p', wTrail = wTrail w Seq.|> e', wTSteps = wTSteps w + 1 }
      if inGoal p' || wTSteps w' > maxSteps12
        then let ok = inGoal p' in place w' { wTries = wTries w' + 1, wWins = wWins w' + (if ok then 1 else 0), wFlashMsg = if ok then "In!" else "Time up", wFlashOk = ok, wFlash = 40 }
        else robot (k - 1) w'

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Show it yourself: push with the mouse, and let the robot imitate"
      ("Drag show a demo   Space robot " ++ (if wRobotOn w then "ON" else "OFF") ++ "   N re-place   E add a planned demo   C clear all demos   R start over")
  -- ---- 机
  , panelBox ax ay ts ts
  , Color (col chalk) (ringAt (tx (fst goal12)) (ty (snd goal12)) (2 * f2 goalRad * ts) 3)
  , Color (colA 80 ink) (polyline 1.5 [ (tx a, ty b) | (a, b) <- foldr (:) [] (wTrail w) ])
  , Color (col pink) (circleAt (tx (fst (wPuck w))) (ty (snd (wPuck w))) (2 * f2 puckR * ts))
  , let ex = realToFrac (tx (fst (wEe w)))
        ey = realToFrac (ty (snd (wEe w)))
        (q1, q2) = armIkUp arm ex ey
    in drawArm arm q1 q2 (if wRecording w then chalk else sky)
  , Color (col ink) (ringAt (tx (fst (wEe w))) (ty (snd (wEe w))) (2 * f2 eeR * ts) 2)
  , if wRecording w then note ("Recording a demo... " ++ show (wRecSteps w) ++ " steps") (ax + 10) (ay + 24) chalk 15
    else if not (wRobotOn w) then note "The robot is stopped (Space to start)" (ax + 10) (ay + 24) dimc 14 else Blank
  , note "Drag to move the hand and push the object (pink) into the yellow circle" (ax + 10) (ay + 48) dimc 14
  , if wFlash w > 0 then note (wFlashMsg w) (ax + ts / 2 - 30) (ay + ts / 2) (if wFlashOk w then leaf else pink) 22 else Blank
  -- ---- 右：データと成績
  , note ("Demos " ++ show (wDemoCount w) ++ "   (observation, action) " ++ show (Seq.length (wX w)) ++ " pairs") px 130 ink 16
  , note (if wTrainLeft w > 0 then "training... " ++ show (wTrainLeft w) ++ " steps left" else "trained (trains again when demos are added)") px 156 (if wTrainLeft w > 0 then chalk else dimc) 14
  , note ("Robot score: " ++ show (wWins w) ++ " / " ++ show (wTries w) ++ " pushed in") px 190 leaf 16
  , plotAxes g "recent training" "loss log10" [] [-3, -2, -1, 0]
  , drawCurve g (map log10s (wLossHist w)) sky 2 0
  -- 方策の向きの場（物はいまの位置のまま、手先をいろいろな所に置いたら、どちらへ動く？）
  , if fs > 80 then Pictures
      [ note "Policy direction if the hand were at each point (object, goal as now)" px (fy - 12) ink 14
      , panelBox px fy fs fs
      , Color (col chalk) (ringAt (px + f2 (fst goal12) * fs) (fy + f2 (snd goal12) * fs) (2 * f2 goalRad * fs) 1.5)
      , Color (col pink) (circleAt (px + f2 (fst (wPuck w)) * fs) (fy + f2 (snd (wPuck w)) * fs) (2 * f2 puckR * fs))
      , Color (col sky) (Pictures [ let e = (0.05 + i2d i * 0.09, 0.05 + i2d j * 0.09)
                                        (v0, v1) = policyV (wNet w) e (wPuck w)
                                        l = let h = hypot v0 v1 in if h == 0 || isNaN h then 1 else h
                                        x = px + f2 (fst e) * fs
                                        y = fy + f2 (snd e) * fs
                                    in lineW 1.5 (x, y) (x + f2 (v0 / l) * 9, y + f2 (v1 / l) * 9)
                                  | i <- [0 .. 10 :: Int], j <- [0 .. 10 :: Int] ]) ]
    else Blank
  , drawSelfTest env (wTest w) ]
  where
    (ax, ay, ts) = tableGeo env
    tx v = ax + f2 v * ts
    ty v = ay + f2 v * ts
    arm = Arm (realToFrac (ax + ts * 0.5)) (realToFrac (ay + ts * 1.02)) (realToFrac (ts * 0.62)) (realToFrac (ts * 0.6))
    px = ax + ts + 50
    pw = envW env - px - 30
    g = G (px + 30) 240 (pw - 40) (min 160 (envH env * 0.22)) 0 400 (-3) 0
    fy = gy g + gh g + 60
    fs = min (pw - 40) (envH env - fy - 50)

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (MouseButton LeftButton) Down _ pos ->
    let (m0, m1) = toTable env (toP5 env pos)
    in pure (if m0 >= 0 && m0 <= 1 && m1 >= 0 && m1 <= 1 then w { wRecording = True, wRecSteps = 0 } else w)
  EventKey (MouseButton LeftButton) Up _ _ | wRecording w ->
    let w1 = w { wRecording = False }
        w2 = if wRecSteps w > 5 then w1 { wDemoCount = wDemoCount w1 + 1, wTrainLeft = trainAfter } else w1
    in pure (if inGoal (wPuck w2) then rs (place w2 { wFlashMsg = "In with your demo!", wFlashOk = False, wFlash = 40 }) else w2)
  EventKey (SpecialKey KeySpace) Down _ _ -> pure w { wRobotOn = not (wRobotOn w) }
  EventKey (Char c) Down _ _
    | c == 'n' || c == 'N' -> pure (rs (place w))
    | c == 'e' || c == 'E' -> pure (rs (addScriptDemo w))
    | c == 'c' || c == 'C' -> pure (rs (do { net <- makeNet [4, 32, 32, 2]; pure w { wX = Seq.empty, wY = Seq.empty, wDemoCount = 0, wNet = net, wOpt = makeAdam net, wTrainLeft = 0, wWins = 0, wTries = 0 } }))
    | c == 'r' || c == 'R' -> pure (restart w { wSeedNo = wSeedNo w + 1 })
  _ -> pure w
  where rs m = let (w', g) = runWith (wRng w) m in w' { wRng = g }

-- ---------- やってみよう ----------
-- 1. C で全部消して、自分のお手本だけで教えよう。何本で入るようになる？
-- 2. わざと物の前からまっすぐ押す（回りこまない）お手本ばかり見せると、ロボットはどうなる？
-- 3. 右下の矢印の場を見て、ロボットが「どこで迷うか」を見つけよう（04 の多峰性とつながる？）
-- 4. vStep（1 歩の大きさ）を変えると、お手本と同じ動きになる？ ゆっくり見せることの意味は？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest = withSeed 7412 $ do
  let arm = Arm 0 0 0.6 0.55
  worst <- foldlR (\wst _ -> do
                     r <- fmap (\u -> 0.1 + u * 1.0) rnd
                     a <- fmap (\u -> u * pi * 2) rnd
                     let p0 = r * cos a
                         p1 = r * sin a
                         (q1, q2, _) = armIk arm p0 p1 1
                         f = armFk arm q1 q2
                     pure (max wst (hypot (fkX f - p0) (fkY f - p1)))) 0 [1 .. 50 :: Int]
  okP <- foldlR (\ok _ -> do
                   a <- rnd; b <- rnd; c <- rnd; d <- rnd; u <- rnd; v <- rnd
                   let ((e0, e1), (p0, p1)) = pushStep (a, b) (0.2 + c * 0.6, 0.2 + d * 0.6) ((u - 0.5) * 0.02, (v - 0.5) * 0.02)
                   pure (ok && not (hypot (e0 - p0) (e1 - p1) < eeR + puckR - 1e-9))) True [1 .. 200 :: Int]
  ok <- foldlR (\n _ -> do
                  a <- rnd; b <- rnd; c <- rnd
                  let go t e p | t >= maxSteps12 || inGoal p = p
                               | otherwise = let (e', p') = pushStep e p (scriptV e p) in go (t + 1 :: Int) e' p'
                  pure (if inGoal (go 0 (0.3 + a * 0.4, 0.88) (0.3 + b * 0.4, 0.5 + c * 0.2)) then n + 1 else n)) (0 :: Int) [1 .. 6 :: Int]
  let rec t e p xs ys n
        | t >= 120 || inGoal p = (reverse xs, reverse ys, n)
        | otherwise = let v = scriptV e p
                          (e', p') = pushStep e p v
                      in rec (t + 1 :: Int) e' p' (obs12 e p : xs) (vAct v : ys) (n + 1 :: Int)
      (xl, yl, before) = rec 0 (0.4, 0.88) (0.45, 0.6) [] [] 0
      xs = Seq.fromList xl
      ys = Seq.fromList yl
      nx = length xl
  nt <- makeNet [4, 8, 8, 2]
  let idx = [0, nx `div` 3, (2 * nx) `div` 3, nx - 1]
      (_, gr) = mseLossGrad nt xs ys idx Nothing
  err <- gradCheck nt (\n -> mseLoss n xs ys idx Nothing) gr 6
  let l0 = datasetLoss nt xs ys Nothing
  (nt2, _) <- foldlR (\(p, q) _ -> do { (_, p', q') <- fitStep p q xs ys 32 0.003 Nothing; pure (p', q') }) (nt, makeAdam nt) [1 .. 200 :: Int]
  let l1 = datasetLoss nt2 xs ys Nothing
  pure
    [ ("アームの逆運動学 → 順運動学で手先がもとの点に戻る（届く 50 点、誤差 " ++ toExpN 1 worst ++ "）", worst < 1e-9)
    , ("押したあと、手先と物は重ならない（200 回）", okP)
    , ("計画のお手本は、6 回とも物を目標に入れる（" ++ show ok ++ " / 6）", ok == 6)
    , ("記録した（観測, 行動）の数 = 動かした歩数（" ++ show nx ++ "）、行動の大きさ ≤ 1", nx == before && all (\y -> hypot (outAt y 0) (outAt y 1) <= 1 + 1e-9) yl)
    , ("ネットの勾配 = 差分の勾配（相対誤差 " ++ toExpN 1 err ++ "）", err < 1e-4)
    , ("損失が下がる（" ++ toExpN 1 l0 ++ " → " ++ toExpN 1 l1 ++ "）", l1 < l0) ]

-- ==================================================
-- ここから下は「模倣学習の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（黒板とチョーク：黄 = お手本（専門家）、桃 = まねした方策（学習したロボット））
type RGB = (Float, Float, Float)

bgc, ink, chalk, pink, sky, leaf, orng, lilac, dimc, panelc, linec, redc :: RGB
bgc = (24, 36, 31)                            -- 背景（深い緑の黒板）
ink = (238, 238, 228)                         -- 文字（チョークの白）
chalk = (246, 220, 110)                       -- 黄 = お手本（専門家）
pink = (242, 140, 168)                        -- 桃 = まねした方策
sky = (128, 196, 232)
leaf = (150, 214, 134)
orng = (240, 168, 96)
lilac = (184, 164, 236)
dimc = (150, 166, 158)
panelc = (34, 50, 44)
linec = (72, 94, 84)
redc = (255, 90, 90)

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

-- 角度を −π〜π に（p5.js 版の wrapAng と同じく、2π を引く・足すをくり返す）
wrapAng :: Double -> Double
wrapAng a0
  | not (isFin a0) = a0
  | otherwise = up (down a0)
  where
    down a = if a > pi then down (a - 2 * pi) else a
    up a = if a < -pi then up (a + 2 * pi) else a

-- 平均（空なら 0）
meanOf :: [Double] -> Double
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

-- Math.max(...a)・Math.min(...a)（NaN が混じれば NaN、空なら −∞・+∞）
maxL, minL :: [Double] -> Double
maxL = foldl' maxN (-1 / 0)
minL = foldl' minN (1 / 0)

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

-- ---- 小さなニューラルネット（全結合、隠れ層は tanh、出力はそのまま）。誤差逆伝播は手書き、最適化は Adam
-- Net { nSizes = [入力, 隠れ, …, 出力], nL = 層のリスト }。層の重み lW の o * 入力 + i 番目 = 入力 i → 出力 o
data Layer = Layer { lW :: !(U.Vector Double), lB :: !(U.Vector Double), lIn :: !Int, lOut :: !Int }

data Net = Net { nSizes :: [Int], nL :: [Layer] }

type Grads = [(U.Vector Double, U.Vector Double)]   -- 層ごとの (∂損失/∂W, ∂損失/∂b)

type DS = Seq.Seq (U.Vector Double)                  -- データ（観測や行動の列）

data Adam = Adam { adT :: !Int, adM :: Grads, adV :: Grads }

-- 重みは種つきの乱数で（√(1/入力の数) 倍の正規分布）、バイアスは 0
makeNet :: [Int] -> R Net
makeNet sizes = do
  ls <- mapM (\(nin, nout) -> do
                let sc = sqrt (1 / i2d nin)
                ws <- replicateR (nin * nout) randn
                pure (Layer (U.fromList (map (* sc) ws)) (U.replicate nout 0) nin nout)) (zip sizes (drop 1 sizes))
  pure (forceNet (Net sizes ls))

-- 各層の出力を全部返す（hs !! 0 = 入力、最後 = 出力。逆伝播で使う）
netForward :: Net -> U.Vector Double -> [U.Vector Double]
netForward net x = go x (nL net)
  where
    go h [] = [h]
    go h (l : rest) = let o = layerOut (null rest) l h in o `seq` (h : go o rest)

-- 1 つの層：out_o = b_o + Σ_i W(o·入力 + i) h_i（最後の層以外は tanh）
layerOut :: Bool -> Layer -> U.Vector Double -> U.Vector Double
layerOut lastL (Layer w b nin nout) h = U.generate nout (\o -> let s = dotRow w h (o * nin) nin (U.unsafeIndex b o) in if lastL then s else tanh s)

-- Σ_i w(r + i) h_i を acc に左から順に足す（4 つずつまとめて回すと速い。足す順番は同じ）
dotRow :: U.Vector Double -> U.Vector Double -> Int -> Int -> Double -> Double
dotRow w h !r !nin0 = go 0
  where
    nin = min nin0 (U.length h)
    ix = U.unsafeIndex
    go !i !acc
      | i + 4 <= nin = go (i + 4) (acc + ix w (r + i) * ix h i + ix w (r + i + 1) * ix h (i + 1) + ix w (r + i + 2) * ix h (i + 2) + ix w (r + i + 3) * ix h (i + 3))
      | i < nin = go (i + 1) (acc + ix w (r + i) * ix h i)
      | otherwise = acc

netOut :: Net -> U.Vector Double -> U.Vector Double
netOut net x = lastOr U.empty (netForward net x)

-- 出力の k 番目（なければ 0）
outAt :: U.Vector Double -> Int -> Double
outAt v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

zeroGrads :: Net -> Grads
zeroGrads net = [ (U.replicate (U.length (lW l)) 0, U.replicate (lOut l) 0) | l <- nL net ]

-- ★ 逆伝播：例ごとの (各層の出力 hs, ∂損失/∂出力) を受け取り、層を逆にたどって ∂損失/∂W, ∂損失/∂b を足していく
--   （JavaScript 版と同じ順番で足す。tanh の微分 = 1 − tanh²）
accumGrads :: Net -> [([U.Vector Double], U.Vector Double)] -> Grads
accumGrads net samples = runST $ do
  gws <- mapM (\l -> UM.replicate (U.length (lW l)) 0) (nL net)
  gbs <- mapM (\l -> UM.replicate (lOut l) 0) (nL net)
  let layers = reverse (zip3 [0 :: Int ..] (nL net) (zip gws gbs))
  forM_ samples $ \(hs, gOut) -> do
    let back g (k, l, (gw, gb)) = do
          let h = at' hs k U.empty
          addOuter gw gb g h (lIn l) (lOut l)
          pure (U.generate (lIn l) (\i -> let s = colDot (lW l) g i (lIn l) (lOut l)
                                              hi = outAt h i
                                          in if k > 0 then s * (1 - hi * hi) else s))
        loop _ [] = pure ()
        loop g (ly : rest) = do { g' <- back g ly; g' `seq` loop g' rest }
    loop gOut layers
  gw' <- mapM U.freeze gws
  gb' <- mapM U.freeze gbs
  pure (zip gw' gb')

-- gb_o += g_o、gW(o·入力 + i) += g_o h_i
addOuter :: UM.MVector s Double -> UM.MVector s Double -> U.Vector Double -> U.Vector Double -> Int -> Int -> ST s ()
addOuter gw gb d h !nin !nout = goO 0
  where
    ix = U.unsafeIndex
    goO !o = if o >= nout then pure () else do
      let go = ix d o
          r = o * nin
          add k = do { v <- UM.unsafeRead gw (r + k); UM.unsafeWrite gw (r + k) (v + go * ix h k) }
          goI !i
            | i + 4 <= nin = do { add i; add (i + 1); add (i + 2); add (i + 3); goI (i + 4) }
            | i < nin = add i >> goI (i + 1)
            | otherwise = pure ()
      UM.unsafeModify gb (+ go) o
      goI 0
      goO (o + 1)

-- Σ_o g_o W(o·入力 + i)（o の順に足す）
colDot :: U.Vector Double -> U.Vector Double -> Int -> Int -> Int -> Double
colDot w d !i !nin !nout = go 0 0
  where
    ix = U.unsafeIndex
    go !o !acc
      | o + 4 <= nout = go (o + 4) (acc + ix d o * ix w (o * nin + i) + ix d (o + 1) * ix w ((o + 1) * nin + i)
                                        + ix d (o + 2) * ix w ((o + 2) * nin + i) + ix d (o + 3) * ix w ((o + 3) * nin + i))
      | o < nout = go (o + 1) (acc + ix d o * ix w (o * nin + i))
      | otherwise = acc

-- ★ 回帰の損失：0.5 × Σ(出力 − 正解)² の重みつき平均と勾配。idx = 使う例の番号、wt = 例ごとの重み（Nothing なら 1）
mseLossGrad :: Net -> DS -> DS -> [Int] -> Maybe (Seq.Seq Double) -> (Double, Grads)
mseLossGrad net xs ys idx wt =
  let wOf n = maybe 1 (`Seq.index` n) wt
      wsum = foldl' (\s n -> s + wOf n) 0 idx
      one (!loss, acc) n =
        let w = wOf n / wsum
            hs = netForward net (Seq.index xs n)
            out = lastOr U.empty hs
            es = U.zipWith (-) out (Seq.index ys n)
            loss' = U.foldl' (\s e -> s + 0.5 * w * e * e) loss es
        in (loss', (hs, U.map (\e -> w * e) es) : acc)
      (lossT, smp) = foldl' one (0, []) idx
  in if not (wsum > 0) then (0, zeroGrads net) else (lossT, accumGrads net (reverse smp))

-- 損失だけ（勾配は作らない。足す順番は mseLossGrad と同じ）
mseLoss :: Net -> DS -> DS -> [Int] -> Maybe (Seq.Seq Double) -> Double
mseLoss net xs ys idx wt =
  let wOf n = maybe 1 (`Seq.index` n) wt
      wsum = foldl' (\s n -> s + wOf n) 0 idx
      one !loss n = let w = wOf n / wsum
                    in U.foldl' (\s e -> s + 0.5 * w * e * e) loss (U.zipWith (-) (netOut net (Seq.index xs n)) (Seq.index ys n))
  in if not (wsum > 0) then 0 else foldl' one 0 idx

makeAdam :: Net -> Adam
makeAdam net = Adam 0 (zeroGrads net) (zeroGrads net)

-- Adam：勾配の平均 m と 2 乗の平均 v で 1 歩ずつ大きさをそろえる（勾配は ±1000 で切る）
adamStep :: Net -> Adam -> Grads -> Double -> (Net, Adam)
adamStep net (Adam t0 ms vs) gs lr =
  let t = t0 + 1
      b1 = 0.9
      b2 = 0.999
      c1 = 1 - b1 ** i2d t
      c2 = 1 - b2 ** i2d t
      upd p g m v =
        let gj = U.map (\x -> clampv x (-1e3) 1e3) g
            m' = U.zipWith (\mk gk -> b1 * mk + (1 - b1) * gk) m gj
            v' = U.zipWith (\vk gk -> b2 * vk + (1 - b2) * gk * gk) v gj
            p' = U.zipWith3 (\pk mk vk -> pk - (lr * (mk / c1)) / (sqrt (vk / c2) + 1e-8)) p m' v'
        in (p', m', v')
      res = [ (upd (lW l) gw mw vw, upd (lB l) gb mb vb) | (l, (gw, gb), (mw, mb), (vw, vb)) <- zip4' (nL net) gs ms vs ]
      ls' = [ l { lW = pw, lB = pb } | (l, ((pw, _, _), (pb, _, _))) <- zip (nL net) res ]
      ms' = [ (a, b) | ((_, a, _), (_, b, _)) <- res ]
      vs' = [ (a, b) | ((_, _, a), (_, _, b)) <- res ]
  in (forceNet net { nL = ls' }, forceAdam (Adam t ms' vs'))

forceNet :: Net -> Net
forceNet n = foldr (\l u -> lW l `seq` lB l `seq` u) () (nL n) `seq` n

forceAdam :: Adam -> Adam
forceAdam o = foldr (\(a, b) u -> a `seq` b `seq` u) () (adM o ++ adV o) `seq` o

-- ミニバッチの番号（0〜n−1 から bs 個、重なってもよい）
pickBatch :: Int -> Int -> R [Int]
pickBatch n bs = replicateR bs (fmap (\u -> floorI (u * i2d n)) rnd)

-- ミニバッチ 1 回ぶん学習して、(そのバッチの損失, 新しいネット, 新しい Adam)。データが空なら何もしない
fitStep :: Net -> Adam -> DS -> DS -> Int -> Double -> Maybe (Seq.Seq Double) -> R (Double, Net, Adam)
fitStep net opt xs ys bs lr wt
  | Seq.null xs = pure (0, net, opt)
  | otherwise = do
      idx <- pickBatch (Seq.length xs) bs
      let (loss, g) = mseLossGrad net xs ys idx wt
          (net', opt') = adamStep net opt g lr
      loss `seq` pure (loss, net', opt')

-- データ全部での損失
datasetLoss :: Net -> DS -> DS -> Maybe (Seq.Seq Double) -> Double
datasetLoss net xs ys wt = mseLoss net xs ys [0 .. Seq.length xs - 1] wt

-- ★ 勾配チェック：手で書いた勾配と、パラメータを ±h だけ動かした差分 (L(θ+h) − L(θ−h)) / 2h をくらべる（相対誤差の最大）
gradCheck :: Net -> (Net -> Double) -> Grads -> Int -> R Double
gradCheck net lossOnly gs count = foldlR one 0 [ (k, isB) | k <- [0 .. length (nL net) - 1], isB <- [False, True] ]
  where
    hh = 1e-5
    one worst (k, isB) = do
      let l = at' (nL net) k (Layer U.empty U.empty 0 0)
          p = if isB then lB l else lW l
          g = (if isB then snd else fst) (at' gs k (U.empty, U.empty))
          len = U.length p
      foldlR (\wst _ -> do
                u <- rnd
                let j = floorI (u * i2d len)
                    old = p U.! j
                    withV v = let p' = p U.// [(j, v)]
                              in net { nL = setAt k (if isB then l { lB = p' } else l { lW = p' }) (nL net) }
                    lp = lossOnly (withV (old + hh))
                    lm = lossOnly (withV (old - hh))
                    num = (lp - lm) / (2 * hh)
                    gj = outAt g j
                    err = abs (num - gj) / maxN 1e-6 (abs num + abs gj)
                pure (maxN wst err)) worst [1 .. min count len]

-- 観測などを 1 つの配列に
vec :: [Double] -> U.Vector Double
vec = U.fromList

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

-- 点を間引く（最後の点は残す）
thin :: Int -> [a] -> [a]
thin mx ps =
  let n = length ps
      st = max 1 ((n + mx - 1) `div` mx)
  in if st == 1 then ps else [ q | (i, q) <- zip [0 :: Int ..] ps, i `mod` st == 0 || i == n - 1 ]

-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> thickPath w pts
  _ -> Blank

-- arr !! i を x = i + xOff に。長いときは間引いて 600 点まで
drawCurve :: G -> [Double] -> RGB -> Float -> Double -> Picture
drawCurve g arr c = drawCurveC g arr (col c)

drawCurveC :: G -> [Double] -> Color -> Float -> Double -> Picture
drawCurveC g arr c sw xOff = drawCurveXs g arr c sw (\i -> i2d i + xOff)

-- arr !! i を x = xOf i に
drawCurveXs :: G -> [Double] -> Color -> Float -> (Int -> Double) -> Picture
drawCurveXs g arr c sw xOf =
  let n = length arr
      stride = max 1 ((n + 599) `div` 600)
      pts = [ (gX g (xOf i), gY g v) | (i, v) <- zip [0 ..] arr, i `mod` stride == 0, isFin v ]
  in Color c (if sw <= 1 then (case pts of { (_ : _ : _) -> Line pts; _ -> Blank }) else polyline sw pts)   -- 太さ 1 以下は細い線 1 本で

-- 凡例：items = [(色, 名前)]
legend :: Float -> Float -> [(RGB, String)] -> Picture
legend x y items = Pictures [ Pictures [ Color (col c) (rectTL x (yy - 5) 16 10), sayLM s (x + 22) yy 14 (col ink) ] | (k, (c, s)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]

log10s :: Double -> Double
log10s v = logBase 10 (max 1e-9 v)

-- ---- 2 関節のアーム（長さ L1, L2、根もと bx, by）。順運動学と逆運動学（ひじは片側だけ）
data Arm = Arm { armBx, armBy, armL1, armL2 :: !Double }

-- 順運動学：ひじ (x1, y1) と手先 (x, y)
data Fk = Fk { fkX1, fkY1, fkX, fkY :: !Double }

armFk :: Arm -> Double -> Double -> Fk
armFk arm q1 q2 =
  let x1 = armBx arm + armL1 arm * cos q1
      y1 = armBy arm + armL1 arm * sin q1
  in Fk x1 y1 (x1 + armL2 arm * cos (q1 + q2)) (y1 + armL2 arm * sin (q1 + q2))

-- 逆運動学：(q1, q2, 届いたか)。届かない点は届くところまで縮める。elbow = −1 でひじを反対側に
armIk :: Arm -> Double -> Double -> Double -> (Double, Double, Bool)
armIk arm x y elbow =
  let l1 = armL1 arm
      l2 = armL2 arm
      dx0 = x - armBx arm
      dy0 = y - armBy arm
      r0 = hypot dx0 dy0
      rMax = l1 + l2 - 1e-6
      rMin = abs (l1 - l2) + 1e-6
      (dx1, dy1, r) = if r0 < 1e-9 then (rMin, 0, rMin) else (dx0, dy0, r0)
      rr = clampv r rMin rMax
      dx = dx1 * (rr / r)
      dy = dy1 * (rr / r)
      c2 = clampv ((rr * rr - l1 * l1 - l2 * l2) / (2 * l1 * l2)) (-1) 1
      q2 = (if elbow == 0 || isNaN elbow then 1 else elbow) * acos c2
      q1 = atan2 dy dx - atan2 (l2 * sin q2) (l1 + l2 * c2)
  in (q1, q2, rr == r)

-- アームを描く（画面の座標で）
drawArm :: Arm -> Double -> Double -> RGB -> Picture
drawArm arm q1 q2 c =
  let f = armFk arm q1 q2
      p a b = (f2 a, f2 b)
  in Pictures
       [ Color (col c) (Pictures [ lineW 12 (p (armBx arm) (armBy arm)) (p (fkX1 f) (fkY1 f)), circleAt (f2 (fkX1 f)) (f2 (fkY1 f)) 12
                                 , lineW 9 (p (fkX1 f) (fkY1 f)) (p (fkX f) (fkY f)) ])
       , Color (col ink) (Pictures [circleAt (f2 (armBx arm)) (f2 (armBy arm)) 18, circleAt (f2 (fkX1 f)) (f2 (fkY1 f)) 12])
       , Color (col c) (circleAt (f2 (fkX f)) (f2 (fkY f)) 14) ]

-- ひじが上になるほうを選ぶ（p5.js 版と同じ選び方）
armIkUp :: Arm -> Double -> Double -> (Double, Double)
armIkUp arm x y =
  let (a1, a2, _) = armIk arm x y 1
      (b1, b2, _) = armIk arm x y (-1)
  in if fkY1 (armFk arm b1 b2) < fkY1 (armFk arm a1 a2) then (b1, b2) else (a1, a2)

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
          'ω' -> "w"; 'τ' -> "tau"; 'Δ' -> "d"; '°' -> " deg"; '²' -> "^2"; '³' -> "^3"; 'μ' -> "mu"; '±' -> "+-"
          'σ' -> "s"; 'φ' -> "phi"; 'ψ' -> "psi"; 'ε' -> "eps"; 'γ' -> "gamma"; 'λ' -> "lambda"; 'ᵀ' -> "^T"; '√' -> "sqrt"; '≠' -> "!="; '⁴' -> "^4"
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

-- 幅 w に収まるように単語の切れ目で折り返す
wrapText :: Float -> Float -> String -> [String]
wrapText w size s = concatMap wrapLine (lines s)
  where
    wrapLine ln = go "" (toks (dropWhile (== ' ') ln))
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

hyp :: Float -> Float -> Float
hyp a b = sqrt (a * a + b * b)

-- 太さ wt の線分
lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture
lineW = thickLine

-- 線分を長方形 (bx, by, bw, bh) の中だけに切る（はみ出す部分を描かない。リャン-バースキー法）
clipSeg :: (Float, Float, Float, Float) -> (Float, Float) -> (Float, Float) -> Maybe ((Float, Float), (Float, Float))
clipSeg (bx, by, bw, bh) (x1, y1) (x2, y2) =
  let dx = x2 - x1
      dy = y2 - y1
      edges = [(-dx, x1 - bx), (dx, bx + bw - x1), (-dy, y1 - by), (dy, by + bh - y1)]
      step Nothing _ = Nothing
      step (Just (t0, t1)) (p, q)
        | p == 0 = if q < 0 then Nothing else Just (t0, t1)
        | p < 0 = let r = q / p in if r > t1 then Nothing else Just (max t0 r, t1)
        | otherwise = let r = q / p in if r < t0 then Nothing else Just (t0, min t1 r)
  in case foldl' step (Just (0, 1)) edges of
       Just (t0, t1) | not (isNaN x1 || isNaN y1 || isNaN x2 || isNaN y2) -> Just ((x1 + t0 * dx, y1 + t0 * dy), (x1 + t1 * dx, y1 + t1 * dy))
       _ -> Nothing

-- 長方形の中だけに描く線分（太さ wt）
lineIn :: (Float, Float, Float, Float) -> Float -> (Float, Float) -> (Float, Float) -> Picture
lineIn box wt a b = maybe Blank (uncurry (lineW wt)) (clipSeg box a b)

-- 点 (x, y) が長方形 (bx, by, bw, bh) の中か（左上を含み、右下を含まない）
inBox :: (Float, Float) -> (Float, Float, Float, Float) -> Bool
inBox (mx, my) (bx, by, bw, bh) = mx >= bx && mx < bx + bw && my >= by && my < by + bh

-- パネル（p5.js 版の角の丸い長方形）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Color (col panelc) (rectTL x y w h)

-- 左上の見出しと操作の説明（説明は幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (say t 30 38 22 (col ink) : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])

-- p5.js の rotate(a)（y が下向きの画面で、時計回りに a ラジアン）
rotP5 :: Float -> Picture -> Picture
rotP5 a = Rotate (negate (a * 180 / pi))

-- 点線の折れ線（太さ wt、線 on、すき間 off ピクセル）
dashPath :: Float -> Float -> Float -> [(Float, Float)] -> Picture
dashPath wt on off pts = Pictures (go 0 (zip pts (drop 1 pts)))
  where
    per = on + off
    go _ [] = []
    go ph (((x1, y1), (x2, y2)) : rest) =
      let l = hyp (x2 - x1) (y2 - y1)
          pieces = [ lineW wt (lerpP a) (lerpP b)
                   | k <- [0 .. ceiling ((l + ph) / per) :: Int]
                   , let s0 = i2f k * per - ph
                   , let a = max 0 s0
                   , let b = min l (s0 + on)
                   , b > a ]
          lerpP s = if l <= 0 then (x1, y1) else (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)
          ph' = let q = ph + l in q - per * i2f (floor (q / per) :: Int)
      in pieces ++ go ph' rest

-- 中心 (x, y)、幅 w、高さ h のだ円の枠（太さ wt）
ellipseRing :: Float -> Float -> Float -> Float -> Float -> Picture
ellipseRing x y w h wt = thickPath wt [ (x + w / 2 * cos t, y + h / 2 * sin t) | k <- [0 .. 48 :: Int], let t = i2f k / 48 * 2 * pi ]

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
drawSelfTest env rs = drawSelfTestAt (envW env - 200) (envH env - 14) rs

drawSelfTestAt :: Float -> Float -> [(String, Bool)] -> Picture
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col leaf else col redc)
