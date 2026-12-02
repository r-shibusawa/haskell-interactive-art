-- ============================================
-- 76-04 頭の中で試す ─ ランダムシューティングのモデル予測制御（MPC）
-- 毎コマ、「これから 12 歩の力の並べ方」をランダムに 64 通り作り、世界モデルの中で全部ためして、腕の先が目標に近いものをえらぶ
-- いちばん良かった並べ方の「最初の 1 歩」だけを本物で実行し、次のコマでまた最初から考える（くり返し計画し直すので、ずれにも強い）
-- 腕は重力のある縦の面で動く 2 関節。世界モデル = 小さな MLP（はじめにばらばらに動かしたデータから学ぶ。学び終わるまでは本物の式で計画）
-- 操作：クリック 目標を置く / T 計画に使うモデル：学んだ MLP ⇔ 本物の式 / ↑↓ 候補の数 / ← → 先を読む歩数 / スペース 腕を乱す / R やり直し
-- ============================================
{-# LANGUAGE BangPatterns, RankNTypes #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Foldable (toList)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortBy)
import Data.Ord (comparing)
import qualified Data.Sequence as Seq
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

dt4, tq, damp4, grav4, len1, len2 :: Double
dt4 = 0.05                                    -- ★ 刻み
tq = 8                                        -- ★ モータの強さ
damp4 = 1.5                                   -- ★ 摩擦
grav4 = 3                                     -- ★ 重力
len1 = 1.0                                    -- ★ 腕の長さ [m]
len2 = 0.8

ncandList, horList :: [Int]
ncandList = [8, 16, 32, 64, 128]              -- ★ 候補の数
horList = [3, 6, 12, 20]                      -- ★ 先を読む歩数

trainMax :: Int
trainMax = 2500                               -- ★ 世界モデルを学ぶ回数（1 コマに 8 回）

-- 候補 1 つ：行動の列、費用、腕の先の通り道
data Cand = Cand { cSeq :: [[Double]], cCost :: !Double, cPath :: [(Double, Double)] }

-- 腕の状態 s = [θ1, θ2, ω1, ω2]（θ1 は水平から、θ2 は 1 本目に対して）、行動 a = [τ1, τ2]（−1〜1）
data World = World
  { wNc, wHor   :: !Int
  , wArm        :: [Double]
  , wGoal       :: (Double, Double)
  , wUseTrue    :: !Bool
  , wNet        :: !Net
  , wX, wY      :: DS
  , wSteps      :: !Int
  , wCands      :: [Cand]
  , wBest       :: !Int
  , wDist       :: [Double]
  , wAutoT      :: !Int
  , wLoss       :: !Double
  , wRng        :: !Rng
  , wTest       :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "76-04 Random shooting MPC" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \env _ w -> pure (step env w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = restart (World 3 2 [] (1.2, 0.6) False (Net [] 0) V.empty V.empty 0 [] 0 [] 0 0 (rngOf 1) [])

-- ---- 本物の腕
gravTq :: Double -> Double -> (Double, Double)
gravTq th1 th2 = let c1 = cos th1
                     c12 = cos (th1 + th2)
                 in (grav4 * (1.5 * c1 + 0.5 * c12), grav4 * 0.5 * c12)

accTrue :: [Double] -> [Double] -> (Double, Double)
accTrue s a =
  let (g0, g1) = gravTq (at' s 0 0) (at' s 1 0)
  in (tq * clampv (at' a 0 0) (-1) 1 - damp4 * at' s 2 0 - g0, tq * clampv (at' a 1 0) (-1) 1 - damp4 * at' s 3 0 - g1)

integrate :: [Double] -> (Double, Double) -> [Double]
integrate s (a0, a1) =
  let w1 = clampv (at' s 2 0 + dt4 * a0) (-8) 8
      w2 = clampv (at' s 3 0 + dt4 * a1) (-8) 8
  in [at' s 0 0 + dt4 * w1, at' s 1 0 + dt4 * w2, w1, w2]

trueStep :: [Double] -> [Double] -> [Double]
trueStep s a = integrate s (accTrue s a)

-- ---- 世界モデル：MLP が角加速度を予測（角度は速度を足すだけ）
mFeat :: [Double] -> [Double] -> U.Vector Double
mFeat s a = let t1 = at' s 0 0
                t12 = at' s 0 0 + at' s 1 0
            in vec [cos t1, sin t1, cos t12, sin t12, at' s 2 0 / 4, at' s 3 0 / 4, at' a 0 0, at' a 1 0]

modelStep :: Net -> [Double] -> [Double] -> [Double]
modelStep net s a = let o = mlpOut net (mFeat s a) in integrate s (10 * outAt o 0, 10 * outAt o 1)

tip :: [Double] -> (Double, Double)
tip s = let x1 = len1 * cos (at' s 0 0)
            y1 = len1 * sin (at' s 0 0)
        in (x1 + len2 * cos (at' s 0 0 + at' s 1 0), y1 + len2 * sin (at' s 0 0 + at' s 1 0))

-- ばらばらな姿勢・速さ・力で 1 歩ずつためした記録（赤ちゃんが手足を動かすように）
makeData :: Int -> R (DS, DS)
makeData n = do
  ps <- replicateR n $ do
    s <- mapM (\(a, b) -> rndRange a b) [(negate pi, pi), (negate pi, pi), (-4, 4), (-4, 4)]
    a <- mapM (\(p, q) -> rndRange p q) [(-1, 1), (-1, 1)]
    let (c0, c1) = accTrue s a
    pure (mFeat s a, vec [c0 / 10, c1 / 10])
  pure (V.fromList (map fst ps), V.fromList (map snd ps))

-- ---- ★ ランダムシューティング：候補を作る → モデルの中で走らせる → 費用がいちばん小さいものの最初の 1 歩
seqCost :: ([Double] -> [Double] -> [Double]) -> [Double] -> [[Double]] -> (Double, Double) -> Bool -> (Double, [(Double, Double)])
seqCost stepFn s0 sq (gx', gy') keep = go s0 0 [tip s0 | keep] sq
  where
    go _ !c path [] = (c, reverse path)
    go s !c path (a : as) =
      let s' = stepFn s a
          p@(px, py) = tip s'
          a0 = at' a 0 0
          a1 = at' a 1 0
          c' = c + ((px - gx') * (px - gx') + (py - gy') * (py - gy') + 0.01 * (a0 * a0 + a1 * a1))
      in go s' c' (if keep then p : path else path) as

shoot :: ([Double] -> [Double] -> [Double]) -> [Double] -> (Double, Double) -> Int -> Int -> Bool -> R ([Cand], Int)
shoot stepFn s0 goal nc hor keep = do
  cs <- replicateR nc $ do
    sq <- replicateR hor (do { u <- rndRange (-1) 1; v <- rndRange (-1) 1; pure [u, v] })
    let (c, path) = seqCost stepFn s0 sq goal keep
    pure (Cand sq c path)
  pure (cs, argMin (map cCost cs))

restart :: World -> World
restart w =
  let ((xs, ys, net), g) = runWith (wRng w) $ do
        seedRng 76
        (a, b) <- makeData 3000
        n <- mlpNew [8, 32, 2]
        pure (a, b, n)
  in w { wArm = [negate pi / 2, 0, 0, 0], wX = xs, wY = ys, wNet = net, wSteps = 0, wDist = [], wUseTrue = False, wRng = g }

step :: Env -> World -> World
step env w0 =
  let run = do
        net <- if wSteps w0 < trainMax
                 then foldlR (\n _ -> do { idx <- randBatch (V.length (wX w0)) 32; pure (mlpTrain n (wX w0) (wY w0) idx 3e-3) }) (wNet w0) [1 .. 8 :: Int]
                 else pure (wNet w0)
        let steps = if wSteps w0 < trainMax then wSteps w0 + 8 else wSteps w0
            loss = if envFrame env `mod` 30 == 1 then mlpLoss net (V.take 300 (wX w0)) (V.take 300 (wY w0)) else wLoss w0
            ready = steps >= 600
            planTrue = wUseTrue w0 || not ready   -- 600 回学ぶまでは本物の式で計画
            t1 = wAutoT w0 - 1
        -- 5 秒ごとに目標を動かす（クリックでも置ける）
        (goal, t2) <- if t1 < 0
                        then do { r <- rndRange 0.6 1.7; a <- rndRange (-0.4) (pi + 0.4); pure ((r * cos a, r * sin a), 300) }
                        else pure (wGoal w0, t1)
        (cs, best) <- shoot (if planTrue then trueStep else modelStep net) (wArm w0) goal (at' ncandList (wNc w0) 64) (at' horList (wHor w0) 12) True
        let arm = trueStep (wArm w0) (headOr [0, 0] (cSeq (at' cs best (Cand [] 0 []))))   -- 最初の 1 歩だけ本物で
            (px, py) = tip arm
            dist = hypot (px - fst goal) (py - snd goal)
        pure w0 { wNet = net, wSteps = steps, wLoss = loss, wGoal = goal, wAutoT = t2, wCands = cs, wBest = best, wArm = arm, wDist = pushCap 400 dist (wDist w0) }
      (w1, g) = runWith (wRng w0) run
  in w1 { wRng = g }

draw :: Env -> World -> Picture
draw env w = view env
  [ tankBg env
  , hudTitle env "Trying in your head: test 64 futures in the world model, then do only the best first step"
      "Click place the goal   T planning model: learned MLP / true formula   Up/Down number of candidates   <- -> lookahead steps   Space shake the arm   R restart"
  -- ---- 腕と候補
  , Color (col linec) (ringAt cx cy (2 * f2 (len1 + len2) * sc) 1)
  , Color (colA 50 aqua) (Pictures [ polyline 1 (map toS (cPath c)) | (k, c) <- zip [0 ..] (wCands w), k /= wBest w ])
  , Color (col gold) (polyline 3 (map toS (cPath bestC)))
  , Color (col ink) (Pictures [lineW 10 p0 p1, lineW 7 p1 p2])
  , Color (col dimc) (uncurry circleAt p0 18), Color (col ink) (uncurry circleAt p1 12), Color (col gold) (uncurry circleAt p2 14)
  , let (gx', gy') = toS (wGoal w)
    in Color (col coral) (Pictures [ringAt gx' gy' 30 3, lineW 3 (gx' - 8, gy') (gx' + 8, gy'), lineW 3 (gx', gy' - 8) (gx', gy' + 8)])
  , note ("Aqua = the " ++ show nc ++ " futures tried in the head (tip paths)   Gold = the chosen future") 40 (envH env - 60) ink 14
  , note "Gravity pulls down: doing nothing lets the arm hang" 40 (envH env - 38) dimc 13
  -- ---- 右のパネル
  , panelBox rx 110 gwid 230
  , note ("Plan with: " ++ (if planTrue then (if ready then "true formula (T)" else "true formula (MLP learning)") else "learned MLP (T)")) (rx + 16) 140 (if planTrue then ink else gold) 16
  , note ("MLP training " ++ show (min (wSteps w) trainMax) ++ " / " ++ show trainMax ++ "   loss " ++ toExpN 2 (wLoss w)) (rx + 16) 166 dimc 13
  , note (show nc ++ " candidates (Up/Down) x " ++ show hor ++ " steps ahead (<- ->)") (rx + 16) 192 ink 14
  , note ("= " ++ show (nc * hor) ++ " predictions per frame") (rx + 16) 212 dimc 13
  , note ("cost of chosen future " ++ fmtN (cCost bestC) 3 ++ " (sum of dist^2 + effort)") (rx + 16) 236 dimc 13
  , note ("distance to goal " ++ fmtN dist 3 ++ " m") (rx + 16) 262 (if dist < 0.1 then mint else ink) 15
  , note "Only random candidates: with few, the arm wobbles." (rx + 16) 292 dimc 13
  , note "With a short lookahead it loses to gravity or detours" (rx + 16) 312 dimc 13
  , plotAxes g "time -> (goal moves every 5 s)" "tip-to-goal distance [m]" [] [0, 1, 2]
  , drawCurve g (wDist w) gold 2
  , drawSelfTest env (wTest w) ]
  where
    cx = min 420 (envW env * 0.33)
    cy = 430
    sc = 150
    toS (x, y) = (cx + f2 x * sc, cy - f2 y * sc)
    bestC = at' (wCands w) (wBest w) (Cand [] 0 [])
    arm = wArm w
    p0 = toS (0, 0)
    p1 = toS (len1 * cos (at' arm 0 0), len1 * sin (at' arm 0 0))
    p2 = toS (tip arm)
    dist = let (px, py) = tip arm in hypot (px - fst (wGoal w)) (py - snd (wGoal w))
    nc = at' ncandList (wNc w) 64
    hor = at' horList (wHor w) 12
    ready = wSteps w >= 600
    planTrue = wUseTrue w || not ready
    rx = cx + f2 (len1 + len2) * sc + 60
    gwid = max 260 (envW env - rx - 40)
    g = G rx 400 gwid 160 0 399 0 2

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (MouseButton LeftButton) Down _ pos ->
    let (mx, my) = toP5 env pos
        cx = min 420 (envW env * 0.33)
        q0 = realToFrac ((mx - cx) / 150) :: Double
        q1 = realToFrac ((430 - my) / 150) :: Double
        r = hypot q0 q1
        k = min 1 ((len1 + len2 - 0.02) / r)
    in pure (if my > 100 && r > 0.05 then w { wGoal = (q0 * k, q1 * k), wAutoT = 600 } else w)
  EventKey (Char c) Down _ _
    | c == 't' || c == 'T' -> pure w { wUseTrue = not (wUseTrue w) }
    | c == 'r' || c == 'R' -> pure (restart w { wNc = 3, wHor = 2 })
  EventKey (SpecialKey KeyUp) Down _ _ -> pure w { wNc = min (length ncandList - 1) (wNc w + 1) }
  EventKey (SpecialKey KeyDown) Down _ _ -> pure w { wNc = max 0 (wNc w - 1) }
  EventKey (SpecialKey KeyRight) Down _ _ -> pure w { wHor = min (length horList - 1) (wHor w + 1) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure w { wHor = max 0 (wHor w - 1) }
  EventKey (SpecialKey KeySpace) Down _ _ ->
    let a = wArm w
        (arm, g) = runWith (wRng w) $ do
          d0 <- rndRange (-1.5) 1.5
          d1 <- rndRange (-1.5) 1.5
          v0 <- rndRange (-4) 4
          v1 <- rndRange (-4) 4
          pure [at' a 0 0 + d0, at' a 1 0 + d1, v0, v1]
    in pure w { wArm = arm, wRng = g }
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 候補を 8 通りにすると、腕の動きはどう変わる？ 128 通りでは？
-- 2. 先読みを 3 歩にすると、目標が上にあるとき届く？（重力に勝つには先を読む必要がある）
-- 3. T で本物の式と学んだ MLP をくらべよう。ちがいは見える？
-- 4. grav4 を 6 にすると、計画はどうなる？（MLP は学び直しが必要：R）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest = withSeed 1 $ do
  let s = [0.3, -0.4, 1, -2]
      (ac0, ac1) = accTrue s [0.5, -1]
      (gq0, gq1) = gravTq 0.3 (-0.4)
      (t0x, t0y) = tip [0, 0, 0, 0]
      (t1x, t1y) = tip [pi / 2, 0, 0, 0]
      goal = (1.2, 0.6)
  seedRng 41
  st <- foldlR (\st0 _ -> do { (cs, b) <- shoot trueStep st0 goal 64 12 False; pure (trueStep st0 (headOr [0, 0] (cSeq (at' cs b (Cand [] 0 []))))) }) [negate pi / 2, 0, 0, 0] [1 .. 50 :: Int]
  let (pex, pey) = tip st
      z = [[0, 0], [0, 0]]
      c = fst (seqCost trueStep [0, 0, 0, 0] z (0, 0) False)
      s1 = trueStep [0, 0, 0, 0] [0, 0]
      s2 = trueStep s1 [0, 0]
      (a1, b1) = tip s1
      (a2, b2) = tip s2
  seedRng 42
  (dx, dy) <- makeData 400
  net <- mlpNew [8, 6, 2]
  n2 <- mlpNew [8, 16, 2]
  let l0 = mlpLoss n2 dx dy
  n3 <- foldlR (\n _ -> do { idx <- randBatch 400 16; pure (mlpTrain n dx dy idx 3e-3) }) n2 [1 .. 300 :: Int]
  pure
    [ ("本物の腕の角加速度 = 力 − 摩擦 − 重力（式どおり）", near ac0 (tq * 0.5 - damp4 * 1 - gq0) 1e-12 && near ac1 (negate tq + damp4 * 2 - gq1) 1e-12)
    , ("腕の先の位置：まっすぐ水平なら (1.8, 0)、真上なら (0, 1.8)", near t0x 1.8 1e-12 && near t0y 0 1e-12 && near t1x 0 1e-12 && near t1y 1.8 1e-12)
    , ("本物の式でのランダムシューティング：50 歩で目標から 0.2 m 以内に届く", hypot (pex - fst goal) (pey - snd goal) < 0.2)
    , ("費用の計算 = 2 歩ぶんの（距離²）の合計（手で計算）", near c (a1 * a1 + b1 * b1 + a2 * a2 + b2 * b2) 1e-12)
    , ("世界モデルの逆伝播の勾配 = 中心差分（相対 1e-4）", mlpGradCheck net (V.take 6 dx) (V.take 6 dy) < 1e-4)
    , ("300 回学ぶと、世界モデルの損失が半分より小さくなる", mlpLoss n3 dx dy < 0.5 * l0) ]

-- ==================================================
-- ここから下は「世界モデルの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（夢の水槽：深い青緑の水、うすい水色の文字、さんご色と金色）
type RGB = (Float, Float, Float)

bgc, ink, gold, coral, aqua, mint, lilac, rose, dimc, panelc, linec, gridc, redc :: RGB
bgc = (8, 44, 54)                             -- 背景（深い青緑）
ink = (226, 246, 244)                         -- 文字（うすい水色がかった白）
gold = (255, 204, 80)
coral = (255, 120, 100)
aqua = (110, 220, 226)
mint = (140, 232, 172)
lilac = (190, 172, 250)
rose = (250, 150, 190)
dimc = (130, 178, 184)
panelc = (12, 62, 74)
linec = (44, 104, 116)
gridc = (20, 70, 82)
redc = (255, 90, 90)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- clampv(v, a, b)：はさむ（NaN なら a に戻す）
clampv :: Double -> Double -> Double -> Double
clampv v a b = if isNaN v then a else if v < a then a else if v > b then b else v

clampF' :: Float -> Float -> Float -> Float
clampF' v a b = if isNaN v then a else if v < a then a else if v > b then b else v

sumOf :: [Double] -> Double                   -- 左から順に足す（JavaScript の for と同じ順番）
sumOf = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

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

-- リストの i 番目を f で変える
modifyAt :: Int -> (a -> a) -> [a] -> [a]
modifyAt i f xs = [if k == i then f x else x | (k, x) <- zip [0 ..] xs]

setAt :: Int -> a -> [a] -> [a]
setAt i v = modifyAt i (const v)

-- 長さ n までに（古いものから捨てる。p5.js 版の push → shift）
pushCap :: Int -> a -> [a] -> [a]
pushCap n v xs = let ys = xs ++ [v] in if length ys > n then drop (length ys - n) ys else ys

-- いちばん小さい値の番号（同点なら小さい番号。p5.js 版の argMin）
argMin :: [Double] -> Int
argMin xs = fst (foldl' (\(bi, bv) (i, v) -> if v < bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))

-- 1 次元の配列の i 番目（なければ 0）
outAt :: U.Vector Double -> Int -> Double
outAt v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

vec :: [Double] -> U.Vector Double
vec = U.fromList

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

-- いまの列を覚えておいて、あとで戻す（p5.js 版の keep = rngState … rngState = keep）
keepRng :: R a -> R a
keepRng m = R (\s -> (fst (runR m s), s))

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\(Rng s) -> let a = s + 0x6d2b79f5 in (rndOut a, Rng a))

rndRange :: Double -> Double -> R Double      -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd

rndInt :: Int -> R Int                        -- 0〜n−1 の整数
rndInt n = fmap (\u -> floorI (u * i2d n)) rnd

-- 標準正規分布（ボックス-ミュラー、u = 1 − rnd() なので log(0) にならない）
randn :: R Double
randn = do
  u0 <- rnd
  v <- rnd
  let u = 1 - u0
  pure (sqrt (-2 * log u) * cos (2 * pi * v))

-- 0〜n−1 から b 個（重なりあり）
randBatch :: Int -> Int -> R [Int]
randBatch n b = replicateR b (rndInt n)

-- n 回くり返して結果を順に集める（1 回ずつ状態を進める）
replicateR :: Int -> R a -> R [a]
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

-- 乱数を使う左たたみ込み（JavaScript の for で状態を書きかえていく計算）
foldlR :: (b -> a -> R b) -> b -> [a] -> R b
foldlR f = go
  where go !acc [] = pure acc
        go !acc (x : xs) = f acc x >>= \a -> go a xs

-- ---- 小さなニューラルネット（tanh の隠れ層、出力は線形）。勾配は手で書いた逆伝播、最適化は Adam
-- 層の重み lW の (o · 入力の数 + i) 番目 = 入力 i → 出力 o。lMW lVW lMB lVB は Adam の平均と 2 乗の平均
data Layer = Layer { lIn, lOut :: !Int, lW, lB, lMW, lVW, lMB, lVB :: !(U.Vector Double) }

data Net = Net { nL :: [Layer], nT :: !Int }

type Grads = [(U.Vector Double, U.Vector Double)]   -- 層ごとの (∂損失/∂W, ∂損失/∂b)

type DS = V.Vector (U.Vector Double)                 -- データ（入力や答えの列）

-- 重みは種つきの乱数で（wscale / √入力の数 倍の正規分布）、バイアスは 0
mlpNew :: [Int] -> R Net
mlpNew = mlpNewS 1

mlpNewS :: Double -> [Int] -> R Net
mlpNewS wscale sizes = do
  ls <- mapM mk (zip sizes (drop 1 sizes))
  pure (forceNet (Net ls 0))
  where
    mk (nin, nout) = do
      let sc = (if wscale == 0 then 1 else wscale) / sqrt (i2d nin)
          z n = U.replicate n 0
      ws <- replicateR (nin * nout) randn
      pure (Layer nin nout (U.fromList (map (* sc) ws)) (z nout) (z (nin * nout)) (z (nin * nout)) (z nout) (z nout))

-- 各層の出力を全部返す（acts !! 0 = 入力、最後 = 答え。逆伝播で使う）
mlpForward :: Net -> U.Vector Double -> [U.Vector Double]
mlpForward net x = x : go x (nL net)
  where
    go _ [] = []
    go h (l : rest) = let o = layerFwd (null rest) l h in o `seq` (o : go o rest)

-- 1 つの層：o_i = Σ_j W(i·入力 + j) h_j + b_i（最後の層以外は tanh）。0 の入力は飛ばす（画像は 0 が多い）
layerFwd :: Bool -> Layer -> U.Vector Double -> U.Vector Double
layerFwd lastL l h = U.create $ do
  let nin = min (lIn l) (U.length h)
      nout = lOut l
      w = lW l
  o <- UM.replicate nout 0
  let goJ !j = when (j < nin) $ do
        let hj = U.unsafeIndex h j
        when (hj /= 0) (goI j hj 0)
        goJ (j + 1)
      goI !j !hj !i = when (i < nout) $ do
        v <- UM.unsafeRead o i
        UM.unsafeWrite o i (v + U.unsafeIndex w (i * lIn l + j) * hj)
        goI j hj (i + 1)
      fin !i = when (i < nout) $ do
        v <- UM.unsafeRead o i
        let s = v + U.unsafeIndex (lB l) i
        UM.unsafeWrite o i (if lastL then s else tanh s)
        fin (i + 1)
  goJ 0
  fin 0
  pure o

mlpOut :: Net -> U.Vector Double -> U.Vector Double
mlpOut net x = lastOr U.empty (mlpForward net x)

-- 勾配をためる箱（p5.js 版の gW, gb）
type MG s = [(UM.MVector s Double, UM.MVector s Double)]

newMG :: Net -> ST s (MG s)
newMG net = mapM (\l -> (,) <$> UM.replicate (lIn l * lOut l) 0 <*> UM.replicate (lOut l) 0) (nL net)

-- ★ 逆伝播：dy = ∂損失/∂答え。勾配を箱 mg に足し込み、∂損失/∂入力 を返す（mg が Nothing なら足し込まない = noParam）
mlpBackward :: Net -> Maybe (MG s) -> [U.Vector Double] -> U.Vector Double -> ST s (U.Vector Double)
mlpBackward net mg acts dy = go (reverse (zip3 [0 :: Int ..] (nL net) boxes)) dy
  where
    boxes = maybe (repeat Nothing) (map Just) mg
    go [] g = pure g
    go ((li, l, box) : rest) g0 = do
      let nin = lIn l
          nout = lOut l
          w = lW l
          inp = U.take nin (at' acts li U.empty U.++ U.replicate nin 0)   -- 長さを nin にそろえる
          g = U.take nout (g0 U.++ U.replicate nout 0)
      gin <- UM.replicate nin 0
      let goI !i = when (i < nout) $ do
            let gi = U.unsafeIndex g i
                r = i * nin
            when (gi /= 0) $ do
              case box of
                Just (gw, gb) -> do
                  v0 <- UM.unsafeRead gb i
                  UM.unsafeWrite gb i (v0 + gi)
                  let goW !j = when (j < nin) $ do
                        let hj = U.unsafeIndex inp j
                        when (hj /= 0) $ do
                          v <- UM.unsafeRead gw (r + j)
                          UM.unsafeWrite gw (r + j) (v + gi * hj)
                        goW (j + 1)
                  goW 0
                Nothing -> pure ()
              let goG !j = when (j < nin) $ do
                    v <- UM.unsafeRead gin j
                    UM.unsafeWrite gin j (v + U.unsafeIndex w (r + j) * gi)
                    goG (j + 1)
              goG 0
            goI (i + 1)
          goT !j = when (j < nin) $ do                   -- tanh の微分 = 1 − tanh²
            let hj = U.unsafeIndex inp j
            v <- UM.unsafeRead gin j
            UM.unsafeWrite gin j (v * (1 - hj * hj))
            goT (j + 1)
      goI 0
      when (li > 0) (goT 0)
      g' <- U.unsafeFreeze gin
      go rest g'

-- 箱をいくつか用意して body を走らせ、(body の結果, ネットごとの勾配) を返す（p5.js 版の mlpZero → mlpBackward … → gW, gb）
withGrads :: [Net] -> (forall s. [MG s] -> ST s a) -> (a, [Grads])
withGrads nets body = runST $ do
  mgs <- mapM newMG nets
  a <- body mgs
  gs <- mapM (mapM (\(a1, b1) -> (,) <$> U.freeze a1 <*> U.freeze b1)) mgs
  pure (a, gs)

-- 1 つのネットで、例ごとに (入力, ∂損失/∂答え を作る関数) を逆伝播して勾配を集める
gradsOf :: Net -> [(U.Vector Double, U.Vector Double -> U.Vector Double)] -> Grads
gradsOf net samples = headOr [] (snd (withGrads [net] (\mgs -> forM_ samples (\(x, dyOf) -> do
  let acts = mlpForward net x
  _ <- mlpBackward net (Just (headOr [] mgs)) acts (dyOf (lastOr U.empty acts))
  pure ()))))

-- Adam（勾配は nb 個の平均にする。±50 で切る）
adamStep :: Net -> Grads -> Double -> Double -> Net
adamStep net gs lr nb = forceNet (Net (zipWith upd (nL net) (gs ++ repeat (U.empty, U.empty))) t)
  where
    t = nT net + 1
    b1 = 0.9
    b2 = 0.999
    c1 = 1 - b1 ** i2d t
    c2 = 1 - b2 ** i2d t
    upd l (gw, gb) =
      let (w', mw', vw') = one (lW l) gw (lMW l) (lVW l)
          (b', mb', vb') = one (lB l) gb (lMB l) (lVB l)
      in l { lW = w', lB = b', lMW = mw', lVW = vw', lMB = mb', lVB = vb' }
    one p g m v =
      let gi k = clampv (outAt g k / nb) (-50) 50
          m' = U.imap (\k mk -> b1 * mk + (1 - b1) * gi k) m
          v' = U.imap (\k vk -> let q = gi k in b2 * vk + (1 - b2) * q * q) v
          p' = U.izipWith (\k pk mk -> pk - (lr * mk / c1) / (sqrt (U.unsafeIndex v' k / c2) + 1e-8)) p m'
      in (p', m', v')

forceNet :: Net -> Net
forceNet n = foldr (\l u -> lW l `seq` lB l `seq` lMW l `seq` lVW l `seq` lMB l `seq` lVB l `seq` u) () (nL n) `seq` n

-- 平均二乗誤差 ½ mean Σ (y − ŷ)²
mlpLoss :: Net -> DS -> DS -> Double
mlpLoss net xs ys =
  let n = V.length xs
      one !s k = let o = mlpOut net (xs V.! k)
                     y = ys V.! k
                 in foldl' (\a i -> let d = U.unsafeIndex o i - outAt y i in a + 0.5 * (d * d)) s [0 .. U.length o - 1]
  in if n == 0 then 0 else foldl' one 0 [0 .. n - 1] / i2d n

-- ミニバッチ idx で 1 回学習
mlpTrain :: Net -> DS -> DS -> [Int] -> Double -> Net
mlpTrain net xs ys idx lr =
  let g = gradsOf net [ (xs V.! k, \o -> U.imap (\i v -> v - outAt (ys V.! k) i) o) | k <- idx ]
  in adamStep net g lr (i2d (max 1 (length idx)))

-- 数 1 つ（ネット n の層 k の W か b の i 番目）を v にしたネットたち
setParam :: [Net] -> Int -> Int -> Bool -> Int -> Double -> [Net]
setParam nets n k isB i v = modifyAt n (\net -> net { nL = modifyAt k (\l -> if isB then l { lB = lB l U.// [(i, v)] } else l { lW = lW l U.// [(i, v)] }) (nL net) }) nets

-- ★ 勾配チェック：手で書いた勾配と、数を ±h ずらした中心差分 (L(θ+h) − L(θ−h)) / 2h の相対誤差の最大
--   W と b のそれぞれから、長さ ÷ every ごとに 1 つずつ（p5.js 版と同じ番号）
gradAgreeN :: Int -> [Net] -> [Grads] -> ([Net] -> Double) -> Double
gradAgreeN every nets gss lossFn = foldl' one 0 cases
  where
    hh = 1e-5
    cases = [ (n, k, isB, i, p, g)
            | (n, net, gs) <- zip3 [0 ..] nets gss
            , (k, l, (gw, gb)) <- zip3 [0 ..] (nL net) gs
            , (isB, p, g) <- [(False, lW l, gw), (True, lB l, gb)]
            , i <- [0, max 1 (U.length p `div` every) .. U.length p - 1] ]
    one worst (n, k, isB, i, p, g) =
      let keep = p U.! i
          lp = lossFn (setParam nets n k isB i (keep + hh))
          lm = lossFn (setParam nets n k isB i (keep - hh))
          fd = (lp - lm) / (2 * hh)
          gi = outAt g i
      in maxN worst (abs (fd - gi) / maxN 1e-6 (abs fd + abs gi))

gradAgree :: [Net] -> [Grads] -> ([Net] -> Double) -> Double
gradAgree = gradAgreeN 5

-- 逆伝播の勾配 = 中心差分（相対誤差の最大）。損失は平均二乗誤差
mlpGradCheck :: Net -> DS -> DS -> Double
mlpGradCheck net xs ys =
  let n = i2d (V.length xs)
      g = gradsOf net [ (xs V.! k, \o -> U.imap (\i v -> (v - outAt (ys V.! k) i) / n) o) | k <- [0 .. V.length xs - 1] ]
  in gradAgreeN 7 [net] [g] (\ns -> mlpLoss (headOr net ns) xs ys)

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

-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w。1 以下は細い線）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> if w <= 1 then Line pts else thickPath w pts
  _ -> Blank

-- arr !! i を x = xOf i に。長いときは間引いて 600 点まで
drawCurveX :: G -> [Double] -> Color -> Float -> (Int -> Double) -> Picture
drawCurveX g arr c sw xOf =
  let n = length arr
      stride = max 1 ((n + 599) `div` 600)
      pts = [ (gX g (xOf i), gY g v) | (i, v) <- zip [0 ..] arr, i `mod` stride == 0, isFin v ]
  in Color c (polyline sw pts)

-- arr !! i を x = i に
drawCurve :: G -> [Double] -> RGB -> Float -> Picture
drawCurve g arr c sw = drawCurveX g arr (col c) sw i2d

-- arr !! i を x = xs !! i に
drawCurveXs :: G -> [Double] -> [Double] -> RGB -> Float -> Picture
drawCurveXs g arr xs c sw = let xv = U.fromList xs in drawCurveX g arr (col c) sw (\i -> outAt xv i)

-- 凡例：items = [(色, 名前)]
legend :: Float -> Float -> [(RGB, String)] -> Picture
legend x y items = Pictures [ Pictures [ Color (col c) (rectTL x (yy - 5) 16 10), sayLM s (x + 22) yy 14 (col ink) ] | (k, (c, s)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]

-- 矢印（太さ wt、先の大きさ hs）
arrowLine :: Float -> Float -> Float -> Float -> Float -> Float -> Picture
arrowLine wt x1 y1 x2 y2 hs =
  let l0 = hyp (x2 - x1) (y2 - y1)
      l = if l0 == 0 || isNaN l0 then 1 else l0
      ux = (x2 - x1) / l
      uy = (y2 - y1) / l
  in Pictures [ lineW wt (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
              , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ]

log10Safe :: Double -> Double
log10Safe v = logBase 10 (maxN 1e-12 v)

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- 水槽の背景（上が少し明るい水と、40 ピクセルの格子）
tankBg :: Env -> Picture
tankBg env =
  let w = envW env
      h = envH env
      (r0, g0, b0) = bgc
      bands = [ Color (col (r0 + 10 * (1 - t), g0 + 22 * (1 - t), b0 + 22 * (1 - t))) (rectTL 0 y w 24)
              | k <- [0 .. ceiling (h / 24) :: Int], let y = i2f k * 24, let t = y / max 1 h ]
      grid = [ Line [(x, 0), (x, h)] | k <- [0 .. floor (w / 40) :: Int], let x = i2f k * 40 ]
          ++ [ Line [(0, y), (w, y)] | k <- [0 .. floor (h / 40) :: Int], let y = i2f k * 40 ]
  in Pictures (bands ++ [Color (col gridc) (Pictures grid)])

-- 画面の文字は ASCII だけ（∞ や − などは近い ASCII に直す）
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '∞' -> "inf"; '−' -> "-"; '×' -> "x"; '≈' -> "~"; '≤' -> "<="; '≥' -> ">="; '→' -> "->"; '←' -> "<-"
          '·' -> "."; '…' -> "..."; '✓' -> "OK"; '✗' -> "x"; 'π' -> "pi"; 'α' -> "alpha"; 'β' -> "b"; 'θ' -> "theta"
          'ω' -> "omega"; 'τ' -> "tau"; 'Δ' -> "d"; '°' -> " deg"; '²' -> "^2"; '³' -> "^3"; 'μ' -> "mu"; '±' -> "+-"
          'σ' -> "s"; 'φ' -> "phi"; 'ψ' -> "psi"; 'ε' -> "eps"; 'γ' -> "gamma"; 'λ' -> "lambda"; 'η' -> "eta"
          'Σ' -> "sum "; '√' -> "sqrt"; '≠' -> "!="; '↑' -> "^"; '↓' -> "v"; '≪' -> "<<"; 'Î' -> "I^"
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
frameTL wt x y w h = if wt <= 1 then Line [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]
                     else thickPath wt [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y - wt / 2)]

hyp :: Float -> Float -> Float
hyp a b = sqrt (a * a + b * b)

-- 太さ wt の線分（1 以下は細い線）
lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

-- パネル（p5.js 版の角の丸い長方形）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Color (col panelc) (rectTL x y w h)

-- 左上の見出しと操作の説明（説明は幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (say t 30 38 22 (col ink) : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])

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

-- ---- 自己テストの道具
near :: Double -> Double -> Double -> Bool
near a b tol = isFin a && abs (a - b) <= tol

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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col mint else col redc)
