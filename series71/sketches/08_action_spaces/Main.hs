-- ============================================
-- 71-08 関節で命令するか、手先で命令するか ─ 「行動」の表し方
-- 同じ 3 リンクのアームが同じ目標へ。行動を ① 関節角の変化 Δq（3 つの数）② 手先の変化 Δx（2 つの数、ヤコビアンで Δq に直す）
-- ③ 目標の位置（2 つの数、毎回同じ。下の制御器が動かす）で表すと、動き方も、記録した行動の使い回しやすさも変わる
-- 順運動学・逆運動学・ヤコビアンそのものはシリーズ 21 の 00〜02。ここではアームは「行動の表し方」をくらべる道具
-- 操作：クリック 目標を置く / スペース でたらめな目標 / A 自動で次の目標 / L 記録した行動を、リンクの長さがちがう別のロボットで再生 / R はじめから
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

links :: [Double]
links = [130, 110, 80]                        -- ★ リンクの長さ（px）

other :: [Double]
other = [100, 150, 60]                        -- ★ 「別のロボット」のリンクの長さ

q0 :: [Double]
q0 = [0.9, -0.6, -0.5]                        -- 出発の関節角

maxDq, maxDx :: Double
maxDq = 0.03                                  -- ★ 1 歩で動ける量（関節 rad）
maxDx = 3                                     -- ★ 1 歩で動ける量（手先 px）

-- 3 つの表し方：(名前, 数の個数)
modes :: [(String, Int)]
modes = [("1. joint change dq", 3), ("2. hand change dx", 2), ("3. target position x*", 2)]

type P = (Double, Double)

data Arm = Arm { aQ :: [Double], aPath :: [P], aActs :: [[Double]], aDone :: !Bool }

data World = World
  { wGoal   :: !P
  , wArms   :: [Arm]
  , wQGoal  :: Maybe [Double]                 -- ① で使う目標の関節角（逆運動学で 1 回だけ求める）
  , wReplay :: Maybe [[P]]                    -- 別のロボットで再生した手先の道
  , wAuto   :: !Bool
  , wDoneAt :: !Int
  , wFrame  :: !Int
  , wRng    :: !Rng
  , wTest   :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "71-08 Action spaces" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \_ _ w -> pure (step w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = restart (World (150, -150) [] Nothing Nothing True (-1) 0 (rngOf 78) [])

restart :: World -> World
restart w = w { wArms = [ Arm q0 [fk links q0] [] False | _ <- modes ], wQGoal = Nothing, wReplay = Nothing }

-- ★ 順運動学：関節角 q → 手先の位置
fk :: [Double] -> [Double] -> P
fk ls q = let (x, y, _) = foldl' (\(x', y', a) (l, qi) -> let a' = a + qi in (x' + l * cos a', y' + l * sin a', a')) (0, 0, 0) (zip ls q) in (x, y)

jointsXY :: [Double] -> [Double] -> [P]
jointsXY ls q = (0, 0) : [ (x, y) | (x, y, _) <- drop 1 (scanl (\(x', y', a) (l, qi) -> let a' = a + qi in (x' + l * cos a', y' + l * sin a', a')) (0, 0, 0) (zip ls q)) ]

-- ★ ヤコビアン J（2 × 3）：関節 i を少し回すと手先がどちらへ動くか
jacobian :: [Double] -> [Double] -> [[Double]]
jacobian ls q =
  let cum = drop 1 (scanl (+) 0 q)
      lc = zip ls cum
      n = length ls
  in [ [ foldl' (\s (l, c) -> s - l * sin c) 0 (drop i lc) | i <- [0 .. n - 1] ]
     , [ foldl' (\s (l, c) -> s + l * cos c) 0 (drop i lc) | i <- [0 .. n - 1] ] ]

-- ★ 減衰つき最小二乗（DLS）：Δq = Jᵀ (J Jᵀ + λ² I)⁻¹ Δx。手先を Δx 動かす関節の動かし方
dlsStep :: [Double] -> [Double] -> [Double] -> Double -> [Double]
dlsStep ls q dx lam =
  let j = jacobian ls q
      r0 = at' j 0 []
      r1 = at' j 1 []
      e r i = at' r i 0
      a = e r0 0 * e r0 0 + e r0 1 * e r0 1 + e r0 2 * e r0 2 + lam * lam
      b = e r0 0 * e r1 0 + e r0 1 * e r1 1 + e r0 2 * e r1 2
      d = e r1 0 * e r1 0 + e r1 1 * e r1 1 + e r1 2 * e r1 2 + lam * lam
      det = a * d - b * b
      y0 = (d * e dx 0 - b * e dx 1) / det
      y1 = (-b * e dx 0 + a * e dx 1) / det
  in [ e r0 i * y0 + e r1 i * y1 | i <- [0, 1, 2] ]

-- 目標の関節角を DLS のくり返しで（1 回 10 px ずつ）。いちばん近い回り方に直す
solveIK :: [Double] -> [Double] -> P -> [Double]
solveIK ls q (tx, ty) =
  let it z = let (px, py) = fk ls z
                 dq = dlsStep ls z (clipVec [tx - px, ty - py] 10) 5
             in forceL (zipWith (+) z dq)
      z300 = iterate it q !! 300
  in zipWith (\qi v -> qi + wrapPi (v - qi)) q z300

clipVec :: [Double] -> Double -> [Double]
clipVec v m = let n = hypotJs v in if n > m then map (\x -> (x * m) / n) v else v

-- ★ 3 つの「方策」。それぞれ違う形の行動を出す
actJoint :: [Double] -> [Double] -> [Double]  -- Δq（3 つ）
actJoint q qGoal = clipVec (zipWith (\g qi -> 0.08 * (g - qi)) qGoal q) maxDq

actHand :: [Double] -> [Double] -> P -> [Double]   -- Δx（2 つ）
actHand ls q (tx, ty) = let (px, py) = fk ls q in clipVec [0.08 * (tx - px), 0.08 * (ty - py)] maxDx

actTarget :: P -> [Double]                    -- x*（2 つ、毎回同じ）
actTarget (tx, ty) = [tx, ty]

-- ★ 行動をロボットに渡す：Δq はそのまま、Δx はヤコビアンで Δq に、x* は下の制御器（手先を少しずつ近づける）へ
applyAct :: [Double] -> [Double] -> Int -> [Double] -> [Double]
applyAct ls q mode a =
  let (px, py) = fk ls q
      dq = case mode of
        0 -> a
        1 -> dlsStep ls q a 5
        _ -> clipVec (dlsStep ls q (clipVec [0.3 * (at' a 0 0 - px), 0.3 * (at' a 1 0 - py)] 12) 20) 0.06
  in forceL (zipWith (+) q dq)

stepArms :: World -> World
stepArms w =
  let qGoal = case wQGoal w of
        Just g -> g
        Nothing -> solveIK links q0 (wGoal w)
      (gx', gy') = wGoal w
      one m arm
        | aDone arm = arm
        | otherwise =
            let a = case m of
                  0 -> actJoint (aQ arm) qGoal
                  1 -> actHand links (aQ arm) (wGoal w)
                  _ -> actTarget (wGoal w)
                acts = aActs arm ++ [a]
                q = applyAct links (aQ arm) m a
                p@(px, py) = fk links q
            in Arm q (aPath arm ++ [p]) acts (hypot (px - gx') (py - gy') < 0.5 || length acts > 400)
  in w { wQGoal = Just qGoal, wArms = zipWith one [0 ..] (wArms w) }

runReplay :: [Double] -> Int -> [[Double]] -> [P]
runReplay ls mode acts = map (fk ls) (scanl (\q a -> applyAct ls q mode a) q0 acts)

allDone :: World -> Bool
allDone w = all aDone (wArms w)

step :: World -> World
step w0 =
  let w1 = stepArms w0 { wFrame = wFrame w0 + 1 }
      fr = wFrame w1
  in if allDone w1
       then let w2 = if wDoneAt w1 < 0 then w1 { wDoneAt = fr } else w1
            in if wAuto w2 && maybe True (const False) (wReplay w2) && fr - wDoneAt w2 > 90 then randomGoal w2 else w2
       else w1

newGoal :: P -> World -> World
newGoal g w = (restart w { wGoal = g }) { wDoneAt = -1 }

randomGoal :: World -> World
randomGoal w =
  let ((a, r), g') = runWith (wRng w) (do u1 <- rnd; u2 <- rnd; pure (-pi * u1, 90 + 180 * u2))
  in newGoal (r * cos a, r * sin a) w { wRng = g' }

-- 画面の大きさと、アームの根もと
layout :: Env -> (Float, (Float, Float))
layout env = (minimum [1, (envH env - 140) / 2 / 330, envW env * 0.25 / 330], (envW env * 0.27, 100 + (envH env - 120) / 2))

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Action spaces: command the joints? the hand? or just the target?"
      ("Click place a target   Space random target   A auto next target " ++ (if wAuto w then "ON" else "OFF") ++ "   L replay the recorded actions on another robot with different links   R restart")
  , Color (col panelc) (circleAt bx0 by0 (2 * f2 (sum links) * sc))
  , Pictures [ Pictures [ Color (colA 170 c) (polyline 2.5 (map tr (aPath a)))
                        , Color (colA 120 c) (polyline 7 js)
                        , Color (col c) (Pictures [ circleAt x y 9 | (x, y) <- js ]) ]
             | (a, c) <- zip (wArms w) cols, let js = map tr (jointsXY links (aQ a)) ]
  , case wReplay w of
      Just rp -> Pictures ( [ Color (col c) (Pictures [dashedPath 1.5 4 5 (map tr path), let (ex, ey) = tr (lastOr (0, 0) path) in ringAt ex ey 14 1.5]) | (path, c) <- zip rp cols ]
                         ++ [Color (colA 120 dimc) (polyline 5 (map tr (jointsXY other q0)))])
      Nothing -> Blank
  , let (gx', gy') = tr (wGoal w) in Pictures [Color (col ink) (circleAt gx' gy' 8), Color (col ink) (ringAt gx' gy' 22 1)]
  , Color (col steel) (rectTL (bx0 - 30) (by0 - 10) 60 20)
  -- ---- 右：行動の中身
  , Pictures [ modePanel m md a c | (m, md, a, c) <- zip4' [0 ..] modes (wArms w) cols ]
  , case wReplay w of
      Just rp -> Pictures [ note "Replayed on another robot (links 100, 150, 60), dashed." px ny ink 14
                          , note ("Miss from goal:  " ++ concat [ show (m + 1) ++ ": " ++ fmtN (let (ex, ey) = lastOr (0, 0) p in hypot (ex - fst (wGoal w)) (ey - snd (wGoal w))) 1 ++ " px   " | (m, p) <- zip [0 :: Int ..] rp ]) px (ny + 20) ink 14 ]
      Nothing -> note "L: replay these actions on a robot with another body" px (ny + 20) dimc 14
  , note "1 is bound to the body shape. 3 speaks \"hand language\"," px (ny + 46) dimc 14
  , note "so other bodies understand it too (series 74, 77)" px (ny + 66) dimc 14
  , drawSelfTest env (wTest w) ]
  where
    (sc, (bx0, by0)) = layout env
    tr (x, y) = (bx0 + f2 x * sc, by0 + f2 y * sc)
    cols = [plum, orng, teal]
    px = envW env * 0.55
    pw = envW env - px - 40
    ny = envH env - 110
    bh = (envH env - 260) / 3
    modePanel m (name, dims) a c =
      let y = 110 + i2f m * bh
          lastA = lastOr [] (aActs a)
          n = length (aActs a)
          (y0, y1) = case m of
            0 -> (-maxDq, maxDq)
            1 -> (-maxDx, maxDx)
            _ -> (-300, 300)
          g = G (px + 40) (y + 36) (pw - 40) (bh - 70) 0 (max 60 (i2d n)) y0 y1
          (r, gg, b) = c
      in Pictures
           [ note (name ++ "   (" ++ show dims ++ " numbers)") px y c 16
           , note ("action now: [" ++ commaJoin [ fmtN v (if m == 0 then 3 else 1) | v <- lastA ] ++ "]   " ++ show n ++ " steps" ++ (if aDone a then " (arrived)" else "")) px (y + 22) ink 14
           , plotAxes g "" "" [] [y0, 0, y1]
           , Pictures [ drawCurve g [ at' v d 0 | v <- aActs a ] (r * k, gg * k, b * k) 1.5 | d <- [0 .. dims - 1], let k = 0.5 + 0.25 * i2f d ] ]

commaJoin :: [String] -> String
commaJoin xs = case xs of
  [] -> ""
  (x : rest) -> x ++ concatMap (", " ++) rest

-- 点線の折れ線（線 dl、すき間 gl）
dashedPath :: Float -> Float -> Float -> [(Float, Float)] -> Picture
dashedPath sw dl gl pts = Pictures (go 0 pts)
  where
    per = dl + gl
    go _ [] = []
    go _ [_] = []
    go ph ((x1, y1) : rest@((x2, y2) : _)) =
      let l = hyp (x2 - x1) (y2 - y1)
          ux = if l > 0 then (x2 - x1) / l else 0
          uy = if l > 0 then (y2 - y1) / l else 0
          pieces = [ lineW sw (x1 + ux * s, y1 + uy * s) (x1 + ux * e, y1 + uy * e)
                   | k <- [0 .. ceiling ((l + ph) / per) :: Int]
                   , let s0 = i2f k * per - ph
                   , let s = max 0 s0
                   , let e = min l (s0 + dl)
                   , e > s ]
          ph' = let v = ph + l in v - per * i2f (floor (v / per) :: Int)
      in pieces ++ go ph' rest

event :: Env -> Event -> World -> IO World
event env ev w = pure $ case ev of
  EventKey (MouseButton LeftButton) Down _ pos ->
    let (mx, my) = toP5 env pos
        (sc, (bx0, by0)) = layout env
        p = (realToFrac ((mx - bx0) / sc), realToFrac ((my - by0) / sc))
        r = hypot (fst p) (snd p)
    in if mx < envW env * 0.52 && my > 90 && r > 60 && r < sum links - 10 then newGoal p w else w
  EventKey (SpecialKey KeySpace) Down _ _ -> randomGoal w
  EventKey (Char c) Down _ _
    | c == 'a' || c == 'A' -> w { wAuto = not (wAuto w) }
    | (c == 'l' || c == 'L') && allDone w -> w { wReplay = Just [ runReplay other m (aActs a) | (m, a) <- zip [0 ..] (wArms w) ] }
    | c == 'r' || c == 'R' -> (restart w) { wDoneAt = -1 }
  _ -> w

-- ---------- やってみよう ----------
-- 1. 3 つの手先の道（線）をくらべよう。どれがまっすぐ？ ① はなぜ曲がる？
-- 2. 全部着いたら L。別の体で同じ行動を再生すると、どの表し方が目標に届く？
-- 3. maxDq を 0.01 にすると ① はどうなる？ maxDx を 10 にすると ② は？
-- 4. 行動の数の多さ（3 つ・2 つ）と、記録のしやすさ・学びやすさの関係を考えよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest = withSeed 780 $ do
  okJ <- fmap and $ replicateR 20 $ do
    a <- rnd; b <- rnd; c <- rnd
    let q = [a * 6 - 3, b * 6 - 3, c * 6 - 3]
        j = jacobian links q
        h = 1e-6
        okI i = let qp = modifyAt i (+ h) q
                    qm = modifyAt i (subtract h) q
                    (ax, ay) = fk links qp
                    (bx', by') = fk links qm
                in not (abs ((ax - bx') / (2 * h) - at' (at' j 0 []) i 0) > 1e-5 || abs ((ay - by') / (2 * h) - at' (at' j 1 []) i 0) > 1e-5)
    pure (all okI [0, 1, 2])
  okD <- fmap and $ replicateR 30 $ do
    a <- rnd; b <- rnd; c <- rnd
    let q = [a * 2, -b * 2, -c * 2]
        (px, py) = fk links q
    d1 <- rnd
    d2 <- rnd
    let (tx, ty) = (px + 20 * (d1 - 0.5), py + 20 * (d2 - 0.5))
        q2 = zipWith (+) q (dlsStep links q [tx - px, ty - py] 5)
        (p2x, p2y) = fk links q2
    pure (not (hypot (p2x - tx) (p2y - ty) >= hypot (px - tx) (py - ty)))
  let goal = (150, -150)
      wT = restart world0 { wGoal = goal }
      runT k w = if k >= (400 :: Int) || allDone w then w else runT (k + 1) (stepArms w)
      wE = runT 0 wT
      arms = wArms wE
      errs = [ let (ex, ey) = lastOr (0, 0) (aPath a) in hypot (ex - fst goal) (ey - snd goal) | a <- arms ]
      a1 = at' arms 1 (Arm [] [] [] False)
      (s0x, s0y) = headOr (0, 0) (aPath a1)
      l = hypot (fst goal - s0x) (snd goal - s0y)
      dev = foldl' (\d (x, y) -> maxN d (abs ((x - s0x) * (snd goal - s0y) - (y - s0y) * (fst goal - s0x)) / l)) 0 (aPath a1)
      rp = [ runReplay other m (aActs a) | (m, a) <- zip [0 ..] arms ]
      miss = [ let (ex, ey) = lastOr (0, 0) p in hypot (ex - fst goal) (ey - snd goal) | p <- rp ]
      (f0x, f0y) = fk links [0, 0, 0]
  pure
    [ ("ヤコビアン = 中心差分（20 個のでたらめな姿勢）", okJ)
    , ("順運動学：全部 0 度なら手先は (130 + 110 + 80, 0)", near f0x 320 1e-12 && near f0y 0 1e-12)
    , ("DLS の 1 歩で、手先は目標に近づく（30 回）", okD)
    , ("3 つの表し方とも目標に着く（ずれ < 1 px）", all (< 1) errs)
    , ("② 手先の変化で命令すると、手先はほぼまっすぐ進む（直線からのずれ " ++ fmtN dev 2 ++ " px < 距離の 2%）", dev < 0.02 * l)
    , ("記録した行動の数 = 歩いた数（各表し方）", all (\a -> length (aActs a) == length (aPath a) - 1) arms)
    , ("別の体で再生：① 関節の行動は外れ（" ++ fmtN (at' miss 0 0) 1 ++ " px > 10）、③ 目標の位置は届く（< 2 px）", at' miss 0 0 > 10 && at' miss 2 99 < 2) ]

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
