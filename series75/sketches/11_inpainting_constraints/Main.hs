-- ============================================
-- 75-11 決まっている部分を固定して埋める（インペインティング）─ 12 点の軌跡（24 個の数）を拡散モデルで生成するとき、
--   始点・終点・経由点の座標を固定し、残りだけを生成で埋める。逆向きの各段で、固定した点は「その段のノイズをのせた正解」に置きかえる。
--   ここでは、お手本の軌跡（障害物の上を通る組・下を通る組）の平均と共分散を数えて、2 つの正規分布の混合を作る（これが「学習」）。
--   分布が式でわかるので、ノイズを当てる部分（eps_hat）は学習なしで正確に計算できる（ネットで学ぶ版は 04・09）。最後は固定した点がぴったり残る。
-- 操作：クリック 経由点を足す / 1・2 → クリック 始点・終点を置く / C 経由点を消す / スペース 生成し直す / ↑↓ 本数 / R 別のお手本
-- ============================================
{-# LANGUAGE BangPatterns #-}
{-# OPTIONS_GHC -O2 #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM, forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.|.), (.&.))
import Data.List (foldl', sortBy)
import qualified Data.Map.Strict as M
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import Control.Monad (foldM)
nPt, dimT, nT, nDemo :: Int
nPt = 12                                      -- ★ 軌跡の点の数
dimT = 2 * nPt
nT = 40                                       -- ★ 段の数
nDemo = 400

obR :: Double
obR = 0.3                                     -- ★ 障害物の半径

-- 混合の 1 つの山：平均 gMu、共分散 gS（dimT × dimT を 1 本に）、重み gWt
data GComp = GComp { gMu :: !Arr, gS :: !Arr, gWt :: !Double }
-- 段ごとに分解しておいたもの：C = L Lᵀ の L と、log 行列式
data Pre = Pre { pL :: !Arr, pLd :: !Double }

data World = World
  { wNGen    :: !Int
  , wMix     :: [GComp]
  , wPre     :: [V.Vector Pre]                -- 山ごと、段 t ごと（0 番は使わない）
  , wStart   :: !(Double, Double)
  , wEnd     :: !(Double, Double)
  , wVias    :: [(Int, Double, Double)]       -- 経由点：(何番目の点, x, y)
  , wPlacing :: !Int                          -- 1 = 始点を置く、2 = 終点を置く
  , wDemoT   :: [Arr]
  , wGens    :: [Arr]
  , wGenT    :: !Int
  , wDemoSd  :: !Int
  , wFrame   :: !Int
  , wRng     :: !Rng
  , wTest    :: [(String, Bool)] }

sch :: Sched
sch = makeSched nT 1e-3 0.25

world0 :: World
world0 = rebuild (World 12 [] [] (-1, -0.2) (1, 0.25) [] 0 [] [] 0 75 0 (rngOf 1) [])

main :: IO ()
main = runSketch (sketch "75-11 Inpainting with constraints" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      let w = world0 { wTest = selfTest }
      sum (map U.sum (wGens w)) `seq` pure w
  , skStep  = \_ _ w -> pure (step w)
  , skDraw  = draw
  , skEvent = event }

withRng :: World -> R a -> (a, World)
withRng w m = let (a, g) = runWith (wRng w) m in (a, w { wRng = g })

-- ---- お手本：左から右へ、障害物の上（side = 1）か下（−1）をふくらんで通る
demoTraj :: Double -> R Arr
demoTraj side = do
  ys <- (\u -> -0.4 + 0.8 * u) <$> rnd
  ye <- (\u -> -0.4 + 0.8 * u) <$> rnd
  amp <- (\z -> 0.75 + 0.12 * z) <$> randn
  ps <- mapM (\i -> do
                let u = i2d i / i2d (nPt - 1)
                z1 <- randn
                z2 <- randn
                pure [-1 + 2 * u + 0.02 * z1, ys + (ye - ys) * u + side * amp * sin (pi * u) + 0.02 * z2]) [0 .. nPt - 1]
  pure (U.fromList (concat ps))

-- ---- 線形代数：コレスキー分解 A = L Lᵀ、連立方程式、行列式（n × n を 1 本の Arr に、i 行 j 列 = i * n + j）
chol :: Int -> Arr -> Arr
chol n a = runST $ do
  l <- UM.replicate (n * n) 0
  forM_ [0 .. n - 1] $ \i -> forM_ [0 .. i] $ \j -> do
    s <- foldM (\s k -> do
                  lik <- UM.read l (i * n + k)
                  ljk <- UM.read l (j * n + k)
                  pure (s - lik * ljk)) (a U.! (i * n + j)) [0 .. j - 1]
    if i == j then UM.write l (i * n + j) (sqrt (maxN s 1e-12))
      else do
        ljj <- UM.read l (j * n + j)
        UM.write l (i * n + j) (s / ljj)
  U.freeze l

cholSolve :: Int -> Arr -> Arr -> Arr         -- A x = b を L Lᵀ x = b として解く
cholSolve n l b = runST $ do
  y <- UM.replicate n 0
  x <- UM.replicate n 0
  forM_ [0 .. n - 1] $ \i -> do
    s <- foldM (\s k -> do { yk <- UM.read y k; pure (s - l U.! (i * n + k) * yk) }) (b U.! i) [0 .. i - 1]
    UM.write y i (s / l U.! (i * n + i))
  forM_ [n - 1, n - 2 .. 0] $ \i -> do
    y0 <- UM.read y i
    s <- foldM (\s k -> do { xk <- UM.read x k; pure (s - l U.! (k * n + i) * xk) }) y0 [i + 1 .. n - 1]
    UM.write x i (s / l U.! (i * n + i))
  U.freeze x

-- ★ 「学習」：平均と共分散を数える（+ 少しだけ対角を足して安定に）
fitGauss :: [Arr] -> GComp
fitGauss rows =
  let n = i2d (length rows)
      mu = foldl' (\m r -> U.zipWith (\a v -> a + v / n) m r) (U.replicate dimT 0) rows
      sAt a b = let s = foldl' (\acc r -> acc + (r U.! a - mu U.! a) * (r U.! b - mu U.! b)) 0 rows
                in s / n + (if a == b then 1e-4 else 0)
  in GComp mu (U.generate (dimT * dimT) (\k -> let (a, b) = k `quotRem` dimT in sAt a b)) 0.5

cOf :: GComp -> Int -> Arr                    -- 段 t の C = alpha_bar·Σ + (1 − alpha_bar)·I
cOf c t = let a = abar sch t in U.imap (\k v -> let (i, j) = k `quotRem` dimT in a * v + (if i == j then 1 - a else 0)) (gS c)

prepare :: [GComp] -> [V.Vector Pre]          -- 段ごとに C を分解しておく
prepare = map (\c -> V.fromList (Pre U.empty 0 : [ preOf c t | t <- [1 .. nT] ]))

preOf :: GComp -> Int -> Pre
preOf c t =
  let l = chol dimT (cOf c t)
      ld = foldl' (\s i -> s + 2 * log (l U.! (i * dimT + i))) 0 [0 .. dimT - 1]
  in Pre l ld

rebuild :: World -> World
rebuild w0 =
  let (ds, w) = withRng w0 { wRng = rngOf (7511 + wDemoSd w0) } (mapM (\k -> demoTraj (if odd k then 1 else -1)) [0 .. nDemo - 1 :: Int])
      up = [ d | (k, d) <- zip [0 :: Int ..] ds, odd k ]
      dn = [ d | (k, d) <- zip [0 :: Int ..] ds, even k ]
      mix = [fitGauss up, fitGauss dn]
  in startGen w { wDemoT = ds, wMix = mix, wPre = prepare mix }

-- ★ 混合ガウスのときの最適な eps_hat：各山の「ノイズの予想」を、その山から来た確率（責任）で重ねる。(eps_hat, 責任)
epsStar :: [GComp] -> [V.Vector Pre] -> Arr -> Int -> (Arr, [Double])
epsStar mix pre x t =
  let a = abar sch t
      parts = [ let d = U.imap (\j v -> v - sqrt a * (gMu c U.! j)) x
                    p = pr V.! t
                    u = cholSolve dimT (pL p) d
                    q = U.foldl' (+) 0 (U.zipWith (*) d u)
                in (log (gWt c) - 0.5 * q - 0.5 * pLd p, u) | (c, pr) <- zip mix pre ]
      lw = map fst parts
      m = foldl' maxN (-1 / 0) lw
      r = [ exp (v - m) | v <- lw ]
      z = sumOf r
      e = foldl' (\acc (rk, (_, u)) -> U.zipWith (\ev uj -> ev + (rk / z) * sqrt (1 - a) * uj) acc u) (U.replicate dimT 0) (zip r parts)
  in (e, [ v / z | v <- r ])

fixedList :: World -> [(Int, Double, Double)]  -- 固定する点：(番号, x, y)
fixedList w = [(0, fst (wStart w), snd (wStart w)), (nPt - 1, fst (wEnd w), snd (wEnd w))] ++ wVias w

startGen :: World -> World
startGen w0 = let (gs, w) = withRng w0 (replicateR (wNGen w0) (U.fromList <$> replicateR dimT randn)) in w { wGens = gs, wGenT = nT }

-- ★ 逆向きの 1 段 + 固定した点の置きかえ
reverseAll :: World -> World
reverseAll w0 =
  let t = wGenT w0
      fx = fixedList w0
      ap = abar sch (t - 1)
      one x = do
        x1 <- ddpmStep sch t x (fst (epsStar (wMix w0) (wPre w0) x t))
        -- 固定した点は「段 t − 1 のノイズをのせた正解」に（最後の段ではノイズ 0 = 正解そのもの）
        foldlR (\xv (i, px, py) -> do
                  zx <- if t > 1 then randn else pure 0
                  let vx = sqrt ap * px + (if t > 1 then sqrt (1 - ap) * zx else 0)
                  zy <- if t > 1 then randn else pure 0
                  let vy = sqrt ap * py + (if t > 1 then sqrt (1 - ap) * zy else 0)
                  pure (xv U.// [(2 * i, vx), (2 * i + 1, vy)])) x1 fx
      (gs, w) = withRng w0 (mapM one (wGens w0))
  in w { wGens = gs, wGenT = t - 1 }

trajHits :: Arr -> Bool
trajHits x = or [ hypot (ax + u * (bx - ax)) (ay + u * (by - ay)) < obR
                | i <- [0 .. nPt - 2], let ax = x U.! (2 * i), let ay = x U.! (2 * i + 1), let bx = x U.! (2 * i + 2), let by = x U.! (2 * i + 3)
                , q <- [0 .. 8 :: Int], let u = i2d q / 8 ]

layout :: Env -> (Float, Float, VW)
layout env = let s = min (envH env - 160) ((envW env - 420) * 0.8)
                 ws = s * 1.25
             in (s, ws, VW (40 + ws / 2) (110 + s / 2) (s / 2.8))

step :: World -> World
step w0 =
  let w = w0 { wFrame = wFrame w0 + 1 }
  in if wGenT w > 0 && wFrame w `mod` 2 == 0 then let w1 = reverseAll w in sum (map U.sum (wGens w1)) `seq` w1 else w

draw :: Env -> World -> Picture
draw env w = view env
  [ paper env
  , hudTitle env "Inpainting: fix start, end and via points, generate the rest"
      ("Click add a via point   1 / 2 then click: " ++ (if wPlacing w == 1 then "[PLACE START]" else "start") ++ " / " ++ (if wPlacing w == 2 then "[PLACE END]" else "end")
       ++ "   C clear via points   Space generate again   Up/Down count " ++ show (wNGen w) ++ "   R other demos")
  , panelBox 40 110 ws s
  , Color (colA 45 verm) (Pictures [ thickPath 1.2 [ vP vw (d U.! (2 * i), d U.! (2 * i + 1)) | i <- [0 .. nPt - 1] ] | (k, d) <- zip [0 :: Int ..] (wDemoT w), k `mod` 7 == 0 ])
  , Color (col obsc) (uncurry circleAt (vP vw (0, 0)) (2 * f2 obR * vs vw))
  , Pictures [ let h = wGenT w == 0 && trajHits x
                   c = if h then badc else indigo
                   pts = [ vP vw (clampv (x U.! (2 * i)) (-1.6) 1.6, clampv (x U.! (2 * i + 1)) (-1.3) 1.3) | i <- [0 .. nPt - 1] ]
               in Pictures [ Color (colA (if wGenT w == 0 then 200 else 110) c) (polyline 2 pts), Color (col c) (Pictures [ uncurry circleAt p 4 | p <- pts ]) ]
             | x <- wGens w ]
  , Pictures [ Pictures [ Color (col (if i == 0 || i == nPt - 1 then moss else ochre)) (rect (vX vw px) (vY vw py) 14 14)
                        , sayM (show i) (vX vw px) (vY vw py - 16) 14 (col ink) ]
             | (i, px, py) <- fixedList w ]
  , note (if wGenT w > 0 then "generating: step " ++ show (wGenT w) ++ " -> 0"
          else "done: " ++ show (length (wGens w)) ++ " paths, " ++ show nHit ++ " touch the obstacle") 40 (110 + s + 20) indigo 14
  -- ---- 右：説明と責任
  , panelBox px 110 pw 420
  , note "One inpainting step" (px + 14) 138 ink 15
  , Pictures [ note ln (px + 14) (166 + 20 * i2f i) dimc 14 | (i, ln) <- zip [0 :: Int ..]
      [ "1. move all points one normal"
      , "   reverse step"
      , "2. replace each fixed point i by"
      , "   its target plus this step's noise:"
      , "   sqrt(ab) p_i + sqrt(1 - ab) z"
      , "3. last step: z = 0, so fixed points"
      , "   end exactly on target" ] ]
  , note "Path 1 comes from the upper group" (px + 14) 326 indigo 14
  , note ("   with probability " ++ fmtN (at' rs 0 0.5) 2) (px + 14) 346 indigo 14
  , note "Put a via point above the obstacle:" (px + 14) 378 dimc 14
  , note "   then every path goes over it" (px + 14) 398 dimc 14
  , note "green squares = start / end," (px + 14) 430 dimc 14
  , note "ochre = via points" (px + 14) 450 dimc 14
  , note "(number = index of the point)" (px + 14) 470 dimc 14
  , if wPlacing w /= 0 then note (if wPlacing w == 1 then "Click to place the start" else "Click to place the end") (px + 14) 510 verm 15 else Blank
  , drawSelfTest env (wTest w) ]
  where
    (s, ws, vw) = layout env
    px = 40 + ws + 30
    pw = envW env - px - 30
    nHit = length (filter trajHits (wGens w))
    rs = case wGens w of
      (x : _) -> snd (epsStar (wMix w) (wPre w) x (max 1 (wGenT w)))
      [] -> [0.5, 0.5]

event :: Env -> Event -> World -> IO World
event env ev w = pure $ case ev of
  EventKey (MouseButton LeftButton) Down _ pos ->
    let (_, _, vw) = layout env
        (mx, my) = toP5 env pos
        x = realToFrac ((mx - vox vw) / vs vw) :: Double
        y0 = realToFrac ((voy vw - my) / vs vw) :: Double
        y = clampv y0 (-1.2) 1.2
    in if abs x > 1.6 || abs y0 > 1.35 then w
       else let w1 = case wPlacing w of
                  1 -> w { wStart = (clampv x (-1.3) (-0.6), y) }
                  2 -> w { wEnd = (clampv x 0.6 1.3, y) }
                  _ -> let i = jsRound (clampv (i2d (jsRound (((x + 1) / 2) * i2d (nPt - 1)))) 1 (i2d (nPt - 2)))
                           vs' = filter (\(j, _, _) -> j /= i) (wVias w) ++ [(i, x, y)]
                       in w { wVias = if length vs' > 4 then drop 1 vs' else vs' }
            in startGen w1 { wPlacing = 0 }
  EventKey (SpecialKey KeyUp) Down _ _ -> startGen w { wNGen = min 24 (wNGen w + 4) }
  EventKey (SpecialKey KeyDown) Down _ _ -> startGen w { wNGen = max 4 (wNGen w - 4) }
  EventKey (SpecialKey KeySpace) Down _ _ -> startGen w
  EventKey (Char c) Down _ _
    | c == '1' -> w { wPlacing = 1 }
    | c == '2' -> w { wPlacing = 2 }
    | c `elem` "cC" -> startGen w { wVias = [] }
    | c `elem` "rR" -> rebuild w { wDemoSd = wDemoSd w + 1 }
  _ -> w

-- ---------- やってみよう ----------
-- 1. 経由点を障害物の真上に 1 つ置こう。下を通る軌跡は残る？ 1 本目の「上の組の確率」は？
-- 2. 経由点を障害物の中に置くと何が起きる？ お手本にない形を、生成はどう埋める？
-- 3. 始点（1）を上のはし、終点（2）を下のはしに置くと、どちらの組が選ばれる？
-- 4. reverseAll の置きかえで、ノイズをのせずに正解そのものを入れると（zx・zy を 0 にする）、つなぎ目はどうなる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest = withSeed 1 $ do
  seedRng 7522
  pairs <- replicateR 120 ((,) <$> demoTraj 1 <*> demoTraj (-1))
  let up = map fst pairs
      dn = map snd pairs
      g = fitGauss up
      avg = foldl' (\a r -> a + (r U.! 5) / i2d (length up)) 0 up
      sym = and [ gS g U.! (a * dimT + b) == gS g U.! (b * dimT + a) | a <- [0 .. dimT - 1], b <- [0 .. dimT - 1] ]
      mix = [g, fitGauss dn]
      pre = prepare mix
      c10 = cOf g 10
      bv = U.generate dimT (sin . i2d)
      xs = cholSolve dimT (pL (headOr V.empty pre V.! 10)) bv
      res = foldl' maxN 0 [ abs (sumOf [ c10 U.! (i * dimT + j) * (xs U.! j) | j <- [0 .. dimT - 1] ] - bv U.! i) | i <- [0 .. dimT - 1] ]
      logPt x t = let a = abar sch t
                      lw = [ let d = U.imap (\j v -> v - sqrt a * (gMu c U.! j)) x
                                 u = cholSolve dimT (pL (pr V.! t)) d
                                 q = sumOf (U.toList (U.zipWith (*) d u))
                             in log 0.5 - 0.5 * q - 0.5 * pLd (pr V.! t) | (c, pr) <- zip mix pre ]
                      m = foldl' maxN (-1 / 0) lw
                  in m + log (foldl' (\s v -> s + exp (v - m)) 0 lw)
      x0 = U.map (\v -> v * 0.8 + 0.1) (at' up 3 U.empty)
      t = 15
      (es, resp) = epsStar mix pre x0 t
      h = 1e-5
      worst = foldl' maxN 0 [ let fd = (logPt (x0 U.// [(j, x0 U.! j + h)]) t - logPt (x0 U.// [(j, x0 U.! j - h)]) t) / (2 * h)
                                  sc = negate (es U.! j) / sqrt (1 - abar sch t)
                              in abs (fd - sc) / maxN 1e-6 (abs fd + abs sc) | j <- [0, 5, 11, 17, 23] ]
  -- インペインティングを最後まで（始点・終点・経由点を固定して 3 本）
  g0 <- getRng
  let wt = (World 3 mix pre (-1, 0.1) (1, -0.3) [(5, -0.05, 0.7)] 0 [] [] 0 75 0 g0 [])
      wDone = until (\v -> wGenT v <= 0) reverseAll (startGen wt)
      keepOk = and [ x U.! (2 * i) == px && x U.! (2 * i + 1) == py | x <- wGens wDone, (i, px, py) <- fixedList wDone ]
  putRng (wRng wDone)
  pure
    [ ("「学習」した平均 = お手本の平均（1e-12）、共分散は対称", near (gMu g U.! 5) avg 1e-12 && sym)
    , ("コレスキー分解で解いた x が C x = b を満たす（24 × 24、1e-9）", res < 1e-9)
    , ("eps_hat の式 = −√(1 − alpha_bar) × log p_t の中心差分（24 次元の 5 か所、相対 1e-5）", worst < 1e-5)
    , ("責任（どちらの組から来たかの確率）の合計 = 1", near (sumOf resp) 1 1e-12)
    , ("インペインティングの後、固定した始点・終点・経由点はぴったりそのまま（3 本）", keepOk) ]

-- ==================================================
-- ここから下は「生成モデルの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- 数の並び（点の集まり [x0, y0, x1, y1, …] やネットの入力）は Arr = U.Vector Double
-- ==================================================
-- ---- 色と小さな道具（インクのにじみ：生成りの紙、墨の文字、藍 = 生成したもの、朱 = お手本・データ）
type RGB = (Float, Float, Float)

bgc, ink, indigo, verm, moss, ochre, plum, teal, dimc, panelc, linec, okc, badc, obsc :: RGB
bgc = (245, 241, 232)                         -- 背景（生成りの紙）
ink = (30, 32, 44)                            -- 文字（墨）
indigo = (46, 64, 152)                        -- 藍 = 生成したもの
verm = (218, 72, 40)                          -- 朱 = お手本・データ
moss = (60, 126, 84)
ochre = (186, 132, 24)
plum = (126, 66, 140)
teal = (22, 122, 136)
dimc = (114, 108, 100)
panelc = (234, 228, 216)
linec = (192, 184, 170)
okc = (36, 128, 68)
badc = (200, 40, 50)
obsc = (60, 56, 70)                           -- 障害物

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

mixCol :: RGB -> RGB -> Float -> RGB
mixCol (a0, a1, a2) (b0, b1, b2) u = (a0 + (b0 - a0) * u, a1 + (b1 - a1) * u, a2 + (b2 - a2) * u)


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

ceilI :: Double -> Int
ceilI v = negate (floorI (negate v))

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

hypot :: Double -> Double -> Double          -- Math.hypot(a, b)：hypotJs [a, b] と同じ計算を速く
hypot a b
  | isInfinite a || isInfinite b = 1 / 0
  | isNaN a || isNaN b = 0 / 0
  | mx == 0 = 0
  | otherwise = let n1 = aa / mx
                    p1 = n1 * n1
                    c1 = p1 - p1
                    n2 = bb / mx
                    s2 = n2 * n2 - c1
                in sqrt (p1 + s2) * mx
  where aa = abs a
        bb = abs b
        mx = if bb > aa then bb else aa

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

-- 最初にいちばん大きい値の番号（同点なら小さい番号）
argMax :: [Double] -> Int
argMax xs = fst (foldl' (\(bi, bv) (i, v) -> if v > bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))

joinWith :: String -> [String] -> String
joinWith sep xs = case xs of
  [] -> ""
  (a : rest) -> a ++ concatMap (sep ++) rest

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


meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

-- Math.sign（0 は 0、NaN は NaN）
jsSign :: Double -> Double
jsSign v = if v > 0 then 1 else if v < 0 then -1 else v

-- +v.toFixed(d)（小数 d 桁に丸めた数）
fixedNum :: Int -> Double -> Double
fixedNum d v
  | not (isFin v) = v
  | otherwise = let n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer
                    r = fromRational (fromIntegral n / 10 ^ d) :: Double
                in if v < 0 then negate r else r

-- 3 けたごとにコンマ（toLocaleString）
commas :: Int -> String
commas n
  | n < 0 = '-' : commas (negate n)
  | otherwise = let s = show n
                    grp xs = if length xs <= 3 then [xs] else let (a, b) = splitAt (length xs - 3) xs in grp a ++ [b]
                in joinWith "," (grp s)

sq :: Double -> Double                        -- 2 乗（x ** 2）
sq v = v * v

type Arr = U.Vector Double                    -- 数の並び（点の集まり [x0, y0, x1, y1, …] など）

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

rndRange :: Double -> Double -> R Double      -- a〜b の小数（p5.js 版の rndRange）
rndRange a b = do u <- rnd; pure (a + (b - a) * u)

-- 標準正規分布（ボックス-ミュラー、u = 1 − rnd() なので log(0) にならない）
randn :: R Double
randn = do
  u0 <- rnd
  v <- rnd
  let u = 1 - u0
  pure (sqrt (-2 * log u) * cos (2 * pi * v))

-- n 回くり返して結果を順に集める（1 回ずつ状態を進める）
replicateR :: Int -> R a -> R [a]
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

-- 乱数を使う左たたみ込み（JavaScript の for で状態を書きかえていく計算）
foldlR :: (b -> a -> R b) -> b -> [a] -> R b
foldlR f = go
  where go !acc [] = pure acc
        go !acc (x : xs) = f acc x >>= \a -> go a xs

-- 世界ごとの乱数（p5.js 版の rndIn(st, i)）：状態 s（32 ビット）から (0〜1 の数, 次の状態)
rndIn :: Word32 -> (Double, Word32)
rndIn s = let a = s + 0x6d2b79f5 in (rndOut a, a)

-- [x >>> 0 || 1]：32 ビットに直して、0 なら 1
seedOf :: Int -> Word32
seedOf s = let w = fromIntegral s :: Word32 in if w == 0 then 1 else w

-- いまの列の状態を取り出す・入れる（世界ごとの乱数とまぜて使うとき）
getRng :: R Rng
getRng = R (\s -> (s, s))

putRng :: Rng -> R ()
putRng g = R (\_ -> ((), g))

-- ---- ノイズのスケジュール：x_t = √alpha_bar_t · x_0 + √(1 − alpha_bar_t) · eps
data Sched = Sched { schT :: !Int, schBeta, schAbar :: !Arr }

makeSched :: Int -> Double -> Double -> Sched  -- ★ β を b0 から b1 まで直線で増やす。alpha_bar_t = Π (1 − β_s)
makeSched nT b0 b1 =
  let betas = 0 : [ b0 + ((b1 - b0) * i2d (t - 1)) / i2d (max 1 (nT - 1)) | t <- [1 .. nT] ]
      abars = scanl (\a bt -> a * (1 - bt)) 1 (drop 1 betas)
  in Sched nT (U.fromList betas) (U.fromList abars)

beta, abar :: Sched -> Int -> Double
beta s t = schBeta s U.! t
abar s t = schAbar s U.! t

-- ★ 逆向きの 1 段（確率的）：x_{t−1} = (x_t − β_t/√(1 − alpha_bar_t) · eps_hat)/√(1 − β_t) + σ_t z
ddpmStep :: Sched -> Int -> Arr -> Arr -> R Arr
ddpmStep sch t x eh = do
  let bt = beta sch t
      a = 1 / sqrt (1 - bt)
      c = bt / sqrt (1 - abar sch t)
      sg = if t > 1 then sqrt ((bt * (1 - abar sch (t - 1))) / (1 - abar sch t)) else 0
  zs <- if sg > 0 then replicateR (U.length x) randn else pure []
  let zv = U.fromList zs
  pure (U.imap (\j xj -> clampv (a * (xj - c * (eh U.! j)) + (if sg > 0 then sg * (zv U.! j) else 0)) (-8) 8) x)

-- ★ DDIM の 1 段（決定的）：x_0 を予想 → 前の段 tp の位置へ。tp = 0 なら x_0 そのもの
ddimStep :: Sched -> Int -> Int -> Arr -> Arr -> Arr
ddimStep sch t tp x eh =
  let at = abar sch t
      ap = abar sch tp
  in U.imap (\j xj -> let e = eh U.! j
                          x0 = clampv ((xj - sqrt (1 - at) * e) / sqrt at) (-8) 8
                      in sqrt ap * x0 + sqrt (1 - ap) * e) x

ddimTimes :: Int -> Int -> [Int]              -- k 段の DDIM で通る段（nT → 0）
ddimTimes nT k = [ jsRound (i2d (nT * (k - i)) / i2d k) | i <- [0 .. k] ]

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

-- arr !! i を x = i に（drawCurveX は x = xs !! i）。長いときは間引いて 600 点まで
drawCurve :: G -> [Double] -> RGB -> Float -> Picture
drawCurve g arr = drawCurveX g (map i2d [0 :: Int ..]) arr

drawCurveX :: G -> [Double] -> [Double] -> RGB -> Float -> Picture
drawCurveX g xs arr c sw =
  let n = length arr
      stride = max 1 ((n + 599) `div` 600)
      pts = [ (gX g x, gY g v) | (i, x, v) <- zip3 [0 :: Int ..] xs arr, i `mod` stride == 0, isFin v ]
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


log10s :: Double -> Double
log10s v = logBase 10 (maxN 1e-9 v)

-- 矢印（線の色で先も塗る。長さ 0 なら描かない）
arrowTo :: Float -> Color -> (Float, Float) -> (Float, Float) -> Float -> Picture
arrowTo sw c (x1, y1) (x2, y2) hs0 =
  let l = hyp (x2 - x1) (y2 - y1)
      ux = (x2 - x1) / l
      uy = (y2 - y1) / l
      hs = min hs0 (l * 0.6)
  in if not (l >= 1e-6) then Blank else
     Color c (Pictures [ lineW sw (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
                       , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ])

-- 点の集まり [x0, y0, …] を画面に（y は上向き。r > 0 なら −r〜r の外は描かない）
dots :: Arr -> RGB -> Float -> Float -> VW -> Double -> Picture
dots pts c a d vw r = Color (colA a c) (Pictures [ circleAt (vX vw x) (vY vw y) d
                                                 | i <- [0 .. U.length pts `div` 2 - 1]
                                                 , let x = pts U.! (2 * i)
                                                       y = pts U.! (2 * i + 1)
                                                 , not (r > 0 && (abs x > r || abs y > r)), isFin x, isFin y ])

-- 正方形の窓（−r〜r）の枠と見出し
frameBox :: VW -> Double -> String -> Picture
frameBox vw r lab = Pictures [ Color (col linec) (frameTL 1 (vX vw (negate r)) (vY vw r) (2 * f2 r * vs vw) (2 * f2 r * vs vw))
                             , if null lab then Blank else note lab (vX vw (negate r)) (vY vw r - 8) ink 14 ]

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
          'σ' -> "s"; 'λ' -> "lambda"; 'ᵀ' -> "^T"; '√' -> "sqrt"; '≠' -> "!="; '⁴' -> "^4"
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


-- 点線（太さ wt、線 dash・すき間 gap の長さ）
dashLine :: Float -> Float -> Float -> (Float, Float) -> (Float, Float) -> Picture
dashLine wt dash gap (x1, y1) (x2, y2) =
  let l = hyp (x2 - x1) (y2 - y1)
      ux = (x2 - x1) / max 1e-6 l
      uy = (y2 - y1) / max 1e-6 l
      n = if isNaN l then 0 else min 400 (ceiling (l / (dash + gap)) :: Int)
  in Pictures [ lineW wt (x1 + ux * a, y1 + uy * a) (x1 + ux * b, y1 + uy * b)
              | k <- [0 .. n - 1], let a = i2f k * (dash + gap), let b = min l (a + dash), b > a ]

-- 点線の折れ線
dashPath :: Float -> Float -> Float -> [(Float, Float)] -> Picture
dashPath wt dash gap pts = Pictures (zipWith (dashLine wt dash gap) pts (drop 1 pts))

-- 紙の地（にじみの点 260 個。乱数の列は使わない）
paper :: Env -> Picture
paper env = Pictures [ Color (colA 5 indigo) (circleAt (f2 hx * envW env) (f2 hy * envH env) (20 + 90 * f2 hr)) | k <- [0 .. 259 :: Int]
                     , let kd = i2d k
                           hx = fract1 (abs (sin (kd * 12.9898) * 43758.5453))
                           hy = fract1 (abs (sin (kd * 78.233) * 12345.678))
                           hr = fract1 (abs (sin (kd * 3.7))) ]
  where fract1 v = v - i2d (floorI v)

-- 数の世界 → 画面：VW 原点の画面の位置 (vox, voy) と 1 あたりの画素数 vs。y は上向き
data VW = VW { vox, voy, vs :: !Float }

vX :: VW -> Double -> Float
vX vw x = vox vw + f2 x * vs vw

vY :: VW -> Double -> Float
vY vw y = voy vw - f2 y * vs vw

vP :: VW -> (Double, Double) -> (Float, Float)
vP vw (x, y) = (vX vw x, vY vw y)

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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col okc else col badc)
