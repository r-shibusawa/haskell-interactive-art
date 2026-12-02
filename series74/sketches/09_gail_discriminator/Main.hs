-- ============================================
-- 74-09 本物らしさを判定して学ぶ（GAIL のおもちゃ版）─ ロボットの動きを 2 つの特徴（速さ, 曲がり具合）で表す。
-- 判別器 D(x) = 「x はお手本の動きらしい」確率（ロジスティック回帰、2 次の項まで → 境界は楕円）を作り、
-- 方策（特徴を出す正規分布）は「D にお手本と思われる」ほど大きい報酬 −log(1 − D(x)) で改善する（方策勾配 REINFORCE）。
-- 2 つが交互に学ぶと、判別器の境界（白い点）が動き、方策（桃）がお手本（黄）に重なっていく。報酬を人が書かなくてよい。
-- 本物の GAIL は何歩も続く動きを強化学習で学ぶ。ここでは 1 歩ぶんの特徴だけを扱う小さな版。
-- 操作：クリック お手本の動きを変える / スペース 一時停止 / ↑↓ 判別器の学習回数 / R やり直す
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

nExp, batch9 :: Int
nExp = 300                                    -- ★ お手本の数
batch9 = 64                                   -- ★ 1 回に方策から出す数

lrD, lrPi :: Double
lrD = 0.3                                     -- ★ 判別器の学習率
lrPi = 0.03                                   -- ★ 方策の学習率

type P = (Double, Double)

-- 方策：特徴を出す正規分布（平均 m、log 標準偏差 ls）
data Pol = Pol { pM0, pM1, pLs0, pLs1 :: !Double }

-- 方策の Adam（4 つのパラメータ）
data PAdam = PAdam { paT :: !Int, paM, paV :: [Double] }

data Robot = Robot { rbX, rbY, rbTh :: !Double, rbPath :: Seq.Seq P }

data World = World
  { wDSteps  :: !Int
  , wExpX    :: [P]
  , wExpArr  :: Seq.Seq P
  , wExpMu   :: !P
  , wD       :: [Double]
  , wPol     :: !Pol
  , wOpt     :: !PAdam
  , wPolX    :: [P]
  , wIter    :: !Int
  , wPaused  :: !Bool
  , wDist, wAcc, wRew :: [Double]
  , wHeat    :: U.Vector Double              -- 40 × 40 の D（6 フレームごとに描き直す）
  , wRobE, wRobP :: !Robot
  , wSeedNo  :: !Int
  , wRng     :: !Rng
  , wTest    :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "74-09 GAIL discriminator" (restart world0))
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure (restart world0) { wTest = selfTest }
  , skStep  = \env _ w -> pure (step (envFrame env) w)
  , skDraw  = draw
  , skEvent = event }

robot0 :: Robot
robot0 = Robot 0 0 0 Seq.empty

world0 :: World
world0 = World 3 [] Seq.empty (0.75, 0.45) [] (Pol 0 0 0 0) (PAdam 0 [] []) [] 0 False [] [] [] U.empty robot0 robot0 1 (rngOf 1) []

-- ★ お手本の動き：速さと曲がり具合が少し相関した正規分布
makeExpert :: P -> R [P]
makeExpert (m0, m1) = replicateR nExp $ do
  a <- randn
  b <- randn
  pure (m0 + 0.09 * a, m1 + 0.06 * a + 0.12 * b)

setExpert :: World -> [P] -> World
setExpert w xs = w { wExpX = xs, wExpArr = Seq.fromList xs }

restart :: World -> World
restart w =
  let (xs, g) = runWith (rngOf (7490 + wSeedNo w)) (makeExpert (wExpMu w))
  in (setExpert w xs) { wD = replicate 6 0, wPol = Pol 0.3 (-0.45) (log 0.2) (log 0.2), wOpt = PAdam 0 [0, 0, 0, 0] [0, 0, 0, 0]
                      , wIter = 0, wDist = [], wAcc = [], wRew = [], wPolX = [], wRobE = robot0, wRobP = robot0, wRng = g, wHeat = U.empty }

-- ---- 判別器：ψ(x) = [1, v, ω, v², ω², vω]、D = σ(w・ψ)
psi :: P -> [Double]
psi (a, b) = [1, a, b, a * a, b * b, a * b]

sigm :: Double -> Double                      -- あふれない書き方
sigm z = if z >= 0 then 1 / (1 + exp (negate z)) else exp z / (1 + exp z)

discD :: [Double] -> P -> Double
discD w x = sigm (foldl' (\z (wi, p) -> z + wi * p) 0 (zip w (psi x)))

-- ★ 交差エントロピーの損失 −[y log D + (1 − y) log(1 − D)] の平均と、その勾配 Σ (D − y) ψ
discLossGrad :: [Double] -> [P] -> [Int] -> (Double, [Double])
discLossGrad w xs ys = foldl' one (0, replicate 6 0) (zip xs ys)
  where
    n = i2d (length xs)
    one (l, g) (x, y) =
      let d = discD w x
          l' = l - (if y /= 0 then log (max d 1e-12) else log (max (1 - d) 1e-12)) / n
          g' = zipWith (\gi p -> gi + ((d - i2d y) * p) / n) g (psi x)
      in forceL g' `seq` (l', g')

polSample :: Pol -> R P
polSample p = do
  a <- randn
  let x0 = pM0 p + exp (pLs0 p) * a
  b <- randn
  pure (x0, pM1 p + exp (pLs1 p) * b)

rewardOfD :: Double -> Double                 -- ★ お手本らしいほど大きい報酬
rewardOfD d = negate (log (max (1 - d) 1e-6))

-- ★ 方策勾配：∇ E[r] = E[(r − b) ∇ log π(x)]。正規分布の ∇_m log π = (x − m)/σ²、∇_ls log π = (x − m)²/σ² − 1
scoreGrad :: Pol -> P -> [Double]
scoreGrad p (x0, x1) =
  let s0 = exp (pLs0 p)
      s1 = exp (pLs1 p)
      z0 = (x0 - pM0 p) / s0
      z1 = (x1 - pM1 p) / s1
  in [z0 / s0, z1 / s1, z0 * z0 - 1, z1 * z1 - 1]

gailIter :: World -> R World
gailIter w = do
  polX <- replicateR batch9 (polSample (wPol w))
  let expArr = wExpArr w
      ne = Seq.length expArr
  -- ① 判別器：お手本 = 1、方策 = 0 を見分けるように
  wd <- foldlR (\wd0 _ -> do
                  es <- mapM (\_ -> fmap (\u -> Seq.index expArr (floorI (u * i2d ne))) rnd) polX
                  let xs = concat [ [e, x] | (e, x) <- zip es polX ]
                      ys = concat (replicate batch9 [1, 0])
                      (_, g) = discLossGrad wd0 xs ys
                  pure (forceL (zipWith (\a b -> a - lrD * b) wd0 g))) (wD w) [1 .. wDSteps w]
  -- ② 方策：報酬の大きい側へ
  let rs = map (rewardOfD . discD wd) polX
      b = meanOf rs
      pol = wPol w
      g = foldl' (\acc (x, r) -> zipWith (\a s -> a + ((r - b) * s) / i2d batch9) acc (scoreGrad pol x)) [0, 0, 0, 0] (zip polX rs)
      PAdam t0 mm vv = wOpt w
      t = t0 + 1
      mm' = zipWith (\m gi -> 0.9 * m + 0.1 * gi) mm g
      vv' = zipWith (\v gi -> 0.999 * v + 0.001 * gi * gi) vv g
      st = zipWith (\m v -> (lrPi * m) / (1 - 0.9 ** i2d t) / (sqrt (v / (1 - 0.999 ** i2d t)) + 1e-8)) mm' vv'
      ls k old = clampv (old + at' st k 0) (log 0.02) (log 0.6)
      pol' = Pol (pM0 pol + at' st 0 0) (pM1 pol + at' st 1 0) (ls 2 (pLs0 pol)) (ls 3 (pLs1 pol))
  acc <- foldlR (\a n -> do
                   let a1 = if discD wd (Seq.index expArr n) > 0.5 then a + 1 else a
                   x <- polSample pol'
                   pure (if discD wd x < 0.5 then a1 + 1 else a1)) (0 :: Int) [0 .. 99]
  let mx0 = meanOf (map fst (wExpX w))
      mx1 = meanOf (map snd (wExpX w))
  pure w { wD = wd, wPol = pol', wOpt = PAdam t (forceL mm') (forceL vv'), wPolX = polX, wIter = wIter w + 1
         , wDist = wDist w ++ [hypot (pM0 pol' - mx0) (pM1 pol' - mx1)], wAcc = wAcc w ++ [i2d acc / 200], wRew = wRew w ++ [b] }

driveRobot :: Robot -> P -> Robot
driveRobot r (f0, f1) =
  let th = rbTh r + f1 * 0.08
      v = clampv f0 0 1.5
      x = rbX r + cos th * v * 2.2
      y = rbY r + sin th * v * 2.2
      p = rbPath r Seq.|> (x, y)
  in Robot x y th (if Seq.length p > 220 then Seq.drop 1 p else p)

heatOf :: [Double] -> U.Vector Double
heatOf w = U.generate 1600 (\k -> let i = k `div` 40
                                      j = k `mod` 40
                                  in discD w (((i2d i + 0.5) / 40) * 1.2, 1 - ((i2d j + 0.5) / 40) * 2))

step :: Int -> World -> World
step frame w0 =
  let (w1, g) = runWith (wRng w0) $ do
        wa <- if not (wPaused w0) && wIter w0 < 3000 then gailIter w0 >>= gailIter else pure w0
        -- p5.js 版は画面を描くときに方策の動きを 1 つ出す（一時停止中も）
        fp <- polSample (wPol wa)
        let fe = Seq.index (wExpArr wa) (frame `mod` Seq.length (wExpArr wa))
        pure wa { wRobE = driveRobot (wRobE wa) fe, wRobP = driveRobot (wRobP wa) fp }
      w2 = if U.null (wHeat w1) || frame `mod` 6 == 0 then w1 { wHeat = heatOf (wD w1) } else w1
  in w2 { wRng = g }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Learning from 'looks like the expert': the discriminator's score becomes the reward (toy GAIL)"
      ("Click move the expert's motion   Space pause   Up/Down discriminator steps " ++ show (wDSteps w) ++ " per round   R restart   (" ++ show (wIter w) ++ " rounds)")
  -- ---- 特徴の平面（よこ = 速さ 0〜1.2、たて = 曲がり具合 −1〜1）
  , Pictures [ let d = heat U.! (i * 40 + j) in Color (makeColor ((30 + 70 * f2 d) / 255) ((44 + 60 * f2 d) / 255) ((40 + 20 * f2 d) / 255) 1) (rectTL (px0 + i2f i * cs) (py0 + i2f j * cs) (cs + 0.5) (cs + 0.5))
             | not (U.null heat), i <- [0 .. 39], j <- [0 .. 39] ]
  , Color (col ink) (Pictures [ circleAt (px0 + i2f (i + 1) * cs) (py0 + i2f (j + 1) * cs) 3
                              | not (U.null heat), i <- [0 .. 38], j <- [0 .. 38]
                              , let h a b = heat U.! (a * 40 + b) - 0.5
                              , h i j * h (i + 1) j < 0 || h i j * h i (j + 1) < 0 ])
  , Color (col chalk) (Pictures [ circleAt (sx a) (sy b) 5 | (k, (a, b)) <- zip [0 :: Int ..] (wExpX w), even k ])
  , Color (col pink) (Pictures [ circleAt (sx a) (sy b) 5 | (a, b) <- wPolX w ])
  , Color (col pink) (ellipseRing (sx (pM0 pol)) (sy (pM1 pol)) (f2 (4 * exp (pLs0 pol)) * s / 1.2) (f2 (4 * exp (pLs1 pol)) * s / 2) 2)
  , note "speed ->" (px0 + s - 70) (py0 + s + 20) dimc 14, note "up = turn left   down = turn right" px0 (py0 + s + 20) dimc 14
  , note "bright = large D (looks like the expert)   white dots = D = 0.5 boundary" px0 (py0 + s + 44) ink 14
  , note "yellow = expert   pink = policy" px0 (py0 + s + 66) ink 14
  -- ---- 右上：2 台のロボット（その特徴で走る）
  , panelBox rx py0 rw rh
  , robPic (wRobE w) chalk (rx + rw * 0.27), robPic (wRobP w) pink (rx + rw * 0.73)
  , note "expert motion" (rx + 12) (py0 + 22) chalk 14, note "policy motion" (rx + rw / 2 + 12) (py0 + 22) pink 14
  -- ---- 右下：グラフ
  , plotAxes g "" "distance between policy mean and expert mean" [] [0, 0.5, 1], drawCurve g (wDist w) pink 2 0
  , plotAxes h "rounds" "discriminator accuracy (0.5 = cannot tell)" [0, gx1] [0.5, 1], drawCurve h (wAcc w) sky 2 0
  , drawSelfTest env (wTest w) ]
  where
    heat = wHeat w
    pol = wPol w
    s = min (envH env - 170) (envW env * 0.42)
    px0 = 40
    py0 = 110
    cs = s / 40
    sx v = px0 + f2 (v / 1.2) * s
    sy v = py0 + f2 ((1 - v) / 2) * s
    rx = px0 + s + 50
    rw = envW env - rx - 30
    rh = min 200 (envH env * 0.26)
    robPic r c cx =
      let ox = cx - f2 (rbX r)
          oy = py0 + rh / 2 - f2 (rbY r)
      in Color (col c) (Pictures [ lineIn (rx, py0, rw, rh) 2 (f2 a + ox, f2 b + oy) (f2 a2 + ox, f2 b2 + oy) | ((a, b), (a2, b2)) <- zip ps (drop 1 ps) ]
                        <> (if inBox (f2 (rbX r) + ox, f2 (rbY r) + oy) (rx, py0, rw, rh) then circleAt (f2 (rbX r) + ox) (f2 (rbY r) + oy) 12 else Blank))
      where ps = foldr (:) [] (rbPath r)
    gx1 = max 200 (i2d (wIter w))
    g = G (rx + 20) (py0 + rh + 50) (rw - 30) (max 80 ((envH env - py0 - rh - 160) / 2)) 0 gx1 0 1
    h = G (gx g) (gy g + gh g + 40) (gw g) (gh g) 0 gx1 0.4 1

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (MouseButton LeftButton) Down _ pos ->
    let (mx, my) = toP5 env pos
        s = min (envH env - 170) (envW env * 0.42)
        mu = (realToFrac ((mx - 40) / s) * 1.2, 1 - realToFrac ((my - 110) / s) * 2)
        -- p5.js 版と同じく、クリックで乱数の列を決め直してお手本を作る
        (xs, g) = runWith (rngOf (7499 + envFrame env)) (makeExpert mu)
    in pure (if mx > 40 && mx < 40 + s && my > 110 && my < 110 + s then (setExpert w xs) { wExpMu = mu, wRng = g } else w)
  EventKey (SpecialKey KeySpace) Down _ _ -> pure w { wPaused = not (wPaused w) }
  EventKey (SpecialKey KeyUp) Down _ _ -> pure w { wDSteps = min 10 (wDSteps w + 1) }
  EventKey (SpecialKey KeyDown) Down _ _ -> pure w { wDSteps = max 1 (wDSteps w - 1) }
  EventKey (Char c) Down _ _
    | c == 'r' || c == 'R' -> pure (restart w { wSeedNo = wSeedNo w + 1 })
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. お手本の雲をクリックで遠くへ動かすと、境界と方策はどう追いかける？
-- 2. 判別器の学習回数を 1 と 10 で比べよう。判別器が強すぎると何が起きる？
-- 3. psi を [1, v, ω] だけ（境界が直線）にすると、方策の広がり（楕円）はお手本に合う？
-- 4. 報酬を書かずに「らしさ」だけで学ぶ方法の、よい点と危ない点は？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest = withSeed 7409 $ do
  xs <- replicateR 20 (do { a <- rnd; b <- rnd; pure (a, b * 2 - 1) })
  let ys = [ n `mod` 2 | n <- [0 .. 19] ]
      w = [0.1, -0.3, 0.5, 0.2, -0.4, 0.3]
      (_, gr) = discLossGrad w xs ys
      worst = foldl' max 0 [ let num = (fst (discLossGrad (modifyAt i (+ 1e-6) w) xs ys) - fst (discLossGrad (modifyAt i (subtract 1e-6) w) xs ys)) / 2e-6
                                 a = at' gr i 0
                             in abs (num - a) / max 1e-6 (abs num + abs a) | i <- [0 .. 5] ]
      okS = all (\z -> let d = sigm z in d >= 0 && d <= 1 && not (isNaN d)) [800, -800, 0] && near (sigm 0) 0.5 1e-15
  e <- makeExpert (0.75, 0.45)
  p <- replicateR 300 (do { a <- randn; b <- randn; pure (0.3 + 0.2 * a, -0.45 + 0.2 * b) })
  let xx = e ++ p
      yy = map (const 1) e ++ map (const 0) p
      l0 = fst (discLossGrad (replicate 6 0) xx yy)
      wd = foldl' (\v _ -> forceL (zipWith (\a b -> a - 0.3 * b) v (snd (discLossGrad v xx yy)))) (replicate 6 0) [1 .. 200 :: Int]
      l1 = fst (discLossGrad wd xx yy)
      acc = i2d (length [ () | (x, y) <- zip xx yy, (discD wd x > 0.5) == (y == 1) ]) / i2d (length xx)
      pp = Pol 0.4 0.1 (log 0.3) (log 0.2)
      nN = 20000 :: Int
  sm <- foldlR (\acc' _ -> do { x <- polSample pp; pure (forceL (zipWith (\a gg -> a + gg / i2d nN) acc' (scoreGrad pp x))) }) [0, 0, 0, 0] [1 .. nN]
  let lp q (a, b) = let u = (a - pM0 q) / exp (pLs0 q)
                        v = (b - pM1 q) / exp (pLs1 q)
                    in -0.5 * (u * u) - pLs0 q - 0.5 * (v * v) - pLs1 q
      x0 = (0.55, -0.2)
      sg = scoreGrad pp x0
      bump k d q = case k of
        0 -> q { pM0 = pM0 q + d }
        1 -> q { pM1 = pM1 q + d }
        2 -> q { pLs0 = pLs0 q + d }
        _ -> q { pLs1 = pLs1 q + d }
      w2 = foldl' max 0 [ let num = (lp (bump j 1e-6 pp) x0 - lp (bump j (-1e-6) pp) x0) / 2e-6
                              a = at' sg j 0
                          in abs (num - a) / max 1e-6 (abs num + abs a) | j <- [0 .. 3 :: Int] ]
  pure
    [ ("判別器（ロジスティック回帰）の勾配 Σ(D − y)ψ = 差分の勾配（相対誤差 " ++ toExpN 1 worst ++ "）", worst < 1e-4)
    , ("D はいつも 0〜1 で NaN にならない（z = ±800 でも）", okS)
    , ("判別器の学習で損失が下がり（" ++ fmtN l0 3 ++ " → " ++ fmtN l1 3 ++ "）、離れた 2 つの雲を見分ける（正解率 " ++ fmtN acc 2 ++ "）", l1 < l0 && acc > 0.9)
    , ("報酬 −log(1 − D) は D が大きいほど大きい（0.1 < 0.5 < 0.9）", rewardOfD 0.1 < rewardOfD 0.5 && rewardOfD 0.5 < rewardOfD 0.9)
    , ("方策勾配の材料：E[∇ log π] = 0（20000 回の平均、各成分 |·| < 0.1）", all (\v -> abs v < 0.1) sm)
    , ("正規分布の方策の ∇ log π（手書き）= 差分（相対誤差 " ++ toExpN 1 w2 ++ "）", w2 < 1e-4) ]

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
