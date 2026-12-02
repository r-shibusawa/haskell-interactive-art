-- ============================================
-- 72-04 RANSAC で床を見つける ─ 点群の中から「床の平面」を探す。ただし床でない点（箱や棚）がたくさん混ざっている
--   最小二乗（全部の点にいちばん近い平面）は、外れ値に引っぱられて傾く
--   RANSAC：でたらめに 3 点選ぶ → 平面を作る → その平面の近く（しきい値以内）にある点を数える、をくり返し、いちばん多いものを選ぶ
--   必要な回数 N = log(1 − p) / log(1 − w³)（w = 床の点の割合、p = 一度は 3 点とも床から選べる確率）
-- 操作：スペース 1 回 / A 自動 / ↑↓ 外れ値の割合 / ← → しきい値 / R 新しい点群 / ドラッグ 回す
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM_, when)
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

nPts :: Int
nPts = 500                                    -- ★ 点の数

pOk :: Double
pOk = 0.99                                    -- ★ 成功させたい確率 p

trueN :: P3
trueN = vUnit (P3 0.12 1 (-0.07))             -- 本当の床の向き（少し傾いている）

-- 平面：n·x + d = 0（n は長さ 1、上向き）
data Plane = Plane { plN :: !P3, plD :: !Double }

-- いまの 3 点（平面が作れなければ Nothing）
data Cand = Cand { cdPl :: Maybe Plane, cdIdx :: [Int], cdC :: !Int }

data World = World
  { wOutFrac :: !Double                       -- ★ 外れ値の割合
  , wThr     :: !Double                       -- ★ しきい値（m）：平面からこれ以内なら「床の仲間」
  , wCloud   :: V.Vector P3
  , wIsOut   :: V.Vector Bool
  , wIter    :: !Int
  , wBest    :: Maybe (Plane, Int)
  , wCand    :: Maybe Cand
  , wHist    :: [(Double, Double)]            -- (その回の仲間の数, いちばん良い数)
  , wLsAll   :: Plane
  , wRefined :: Maybe Plane
  , wAuto    :: !Bool
  , wSeedNo  :: !Int
  , wYaw, wPitch :: !Double
  , wDrag    :: Maybe (Float, Float, Double, Double)
  , wRng     :: !Rng
  , wTest    :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "72-04 RANSAC plane" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \env _ w -> pure (step env w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = makeCloud (World 0.4 0.03 V.empty V.empty 0 Nothing Nothing [] (Plane (P3 0 1 0) 0) Nothing True 1 (-0.6) 0.5 Nothing (rngOf 1) [])

-- ★ 点群：床の点（ノイズ 1 cm）と、床より上の外れ値（片側にかたまった箱と棚、ばらばらのごみ）
genCloud :: Double -> Int -> R ([P3], [Bool])
genCloud frac sd = do
  seedRng sd
  let nOut = jsRound (i2d nPts * frac)
      ex = vUnit (vCross trueN (P3 0 0 1))
      ez = vCross ex trueN
  flo <- replicateR (nPts - nOut) $ do
    a <- rndIn (-2) 2
    b <- rndIn (-2) 2
    h <- (0.01 *) <$> randn
    pure (vAdd (vAdd (vMul ex a) (vMul ez b)) (vMul trueN h))
  outs <- replicateR nOut $ do
    r <- rnd
    let tri x0 x1 y0 y1 z0 z1 = do { a <- rndIn x0 x1; b <- rndIn y0 y1; c <- rndIn z0 z1; pure (a, b, c) }
    (p0, p1, p2) <- if r < 0.45 then tri 0.6 1.8 0.2 1.4 0.6 1.8            -- 右奥の棚
                    else if r < 0.8 then tri (-1.6) (-0.6) 0.1 0.7 0.8 1.6  -- 箱
                    else tri (-2) 2 0.1 1.6 (-2) 2                          -- ごみ
    let base = vAdd (vMul ex p0) (vMul ez p2)
    pure (vAdd base (vMul trueN p1))
  pure (flo ++ outs, replicate (nPts - nOut) False ++ replicate nOut True)

planeFrom3 :: P3 -> P3 -> P3 -> Maybe Plane
planeFrom3 a b c =
  let n0 = vCross (vSub b a) (vSub c a)
      l = vLen n0
      n1 = vMul n0 (1 / l)
      n = if py3 n1 < 0 then vMul n1 (-1) else n1
  in if l < 1e-12 || isNaN l then Nothing else Just (Plane n (negate (vDot n a)))

planeDist :: Plane -> P3 -> Double
planeDist pl p = abs (vDot (plN pl) p + plD pl)

-- 最小二乗（全部の点への距離² の和が最小 = PCA）
fitLS :: [P3] -> Plane
fitLS pts = let (n0, m, _) = pcaNormal pts
                n = if py3 n0 < 0 then vMul n0 (-1) else n0
            in Plane n (negate (vDot n m))

countIn :: Plane -> V.Vector P3 -> Double -> Int
countIn pl pts th = V.foldl' (\c p -> if planeDist pl p < th then c + 1 else c) 0 pts

-- ★ RANSAC の 1 回：(best, cand) を更新
ransacStep :: V.Vector P3 -> Double -> Maybe (Plane, Int) -> R (Maybe (Plane, Int), Cand)
ransacStep pts th best = do
  let n = V.length pts
      pick = (\u -> min (n - 1) (floorI (u * i2d n))) <$> rnd
  i <- pick
  j <- pick
  k <- pick
  let pl = if i /= j && j /= k && i /= k && n > 0 then planeFrom3 (pts V.! i) (pts V.! j) (pts V.! k) else Nothing
      c = maybe 0 (\p -> countIn p pts th) pl
      best' = case pl of
        Just p | maybe True (\(_, bc) -> c > bc) best -> Just (p, c)
        _ -> best
  pure (best', Cand pl [i, j, k] c)

needIters :: Double -> Double -> Int
needIters w p = ceilI (log (1 - p) / log (1 - w * w * w))

angDeg :: P3 -> P3 -> Double
angDeg a b = (acos (clampv (abs (vDot a b)) 0 1) * 180) / pi

-- まとめて回す（自己テスト用）→ 最後に仲間の点だけで最小二乗
runRansac :: V.Vector P3 -> Double -> Int -> Int -> R Plane
runRansac pts th iters sd = do
  seedRng sd
  best <- foldlR (\b _ -> fst <$> ransacStep pts th b) Nothing [1 .. iters]
  pure (case best of
          Just (pl, _) -> fitLS (filter (\p -> planeDist pl p < th) (V.toList pts))
          Nothing -> fitLS (V.toList pts))

makeCloud :: World -> World
makeCloud w =
  let ((pts, flag), _) = runWith (wRng w) (genCloud (wOutFrac w) (wSeedNo w))
      cl = V.fromList pts
  in w { wCloud = cl, wIsOut = V.fromList flag, wLsAll = fitLS pts, wRng = rngOf (1000 + wSeedNo w)
       , wIter = 0, wBest = Nothing, wCand = Nothing, wHist = [], wRefined = Nothing }

curNeed :: World -> Int
curNeed w = needIters (1 - wOutFrac w) pOk

doIter :: Int -> World -> World
doIter need w =
  let ((best, cand), g) = runWith (wRng w) (ransacStep (wCloud w) (wThr w) (wBest w))
      it = wIter w + 1
      refined = case best of                  -- 決まったら仲間だけで最小二乗
        Just (pl, _) | it >= need -> Just (fitLS (filter (\p -> planeDist pl p < wThr w) (V.toList (wCloud w))))
        _ -> Nothing
  in w { wBest = best, wCand = Just cand, wIter = it, wRng = g, wRefined = refined
       , wHist = wHist w ++ [(i2d (cdC cand), maybe 0 (i2d . snd) best)] }

step :: Env -> World -> World
step env w = if wAuto w && envFrame env `mod` 6 == 0 && wIter w < 300 then doIter (curNeed w) w else w

-- ---- 描く
draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "RANSAC: find the floor plane in a cloud full of outliers"
      ("Space one step   A auto " ++ (if wAuto w then "ON" else "OFF") ++ "   Up/Down outliers " ++ show (jsRound (wOutFrac w * 100))
       ++ "%   Left/Right threshold " ++ fmtN (wThr w * 100) 0 ++ " cm   R new cloud   drag to rotate")
  -- 平面を格子で描く
  , drawPlane vw (wLsAll w) coral
  , maybe Blank (\pl -> drawPlane vw pl lid) st
  , Pictures [ Color (col c) (circleAt sx sy d) | (sx, sy, _, c, d) <- depthSort (\(_, _, z, _, _) -> negate z) pts ]
  , case wCand w of
      Just cd | Just _ <- cdPl cd ->
        let q = map (\i -> if i >= 0 && i < V.length (wCloud w) then viewPt vw (wCloud w V.! i) else Nothing) (cdIdx cd)
        in Color (col amb) (Pictures [ lineW 2 (a0, a1) (b0, b1) | k <- [0 .. 2], Just (a0, a1, _) <- [at' q k Nothing], Just (b0, b1, _) <- [at' q ((k + 1) `mod` 3) Nothing] ])
      _ -> Blank
  -- ---- 右：数字とグラフ
  , note (show nPts ++ " points: gray = floor, magenta = outliers,") rx ry ink 14
  , note "green = inliers of the chosen plane" rx (ry + 18) ink 14
  , note ("Least squares (coral, all): error " ++ fmtN (angDeg (plN (wLsAll w)) trueN) 1 ++ "°") rx (ry + 44) coral 15
  , note ("RANSAC (green) " ++ show (wIter w) ++ " steps: " ++ (case wBest w of
          Just (pl, c) -> show c ++ " in, error " ++ fmtN (angDeg (plN (maybe pl id (wRefined w))) trueN) 2 ++ "°"
          Nothing -> "not yet")) rx (ry + 68) lid 15
  , case wCand w of
      Just cd -> note ("3 points (yellow): " ++ show (cdC cd) ++ " inliers" ++ (if all (\i -> maybe False not (wIsOut w V.!? i)) (cdIdx cd) then " (all 3 on the floor!)" else "")) rx (ry + 92) amb 14
      Nothing -> Blank
  , plotAxes g "steps" "inliers (thin = this step, thick = best)" [0, i2d (jsRound (gx1 g / 2)), gx1 g] [0, 250, 500]
  , drawCurve g (map fst (wHist w)) dimc 1 0
  , drawCurve g (map snd (wHist w)) lid 2.5 0
  , Color (col amb) (lineW 1 (xn, gy g) (xn, gy g + gh g))
  , note ("needed " ++ show need) (xn + 4) (gy g + 14) amb 14
  , note ("N = log(1 - p) / log(1 - w³)   (p = " ++ jsNum pOk ++ ")") rx ty ink 14
  , Pictures [ note ("floor fraction w = " ++ jsNum wv ++ " -> N = " ++ show (needIters wv pOk)) rx (ty + 24 + i2f k * 20)
                    (if wv == i2d (jsRound ((1 - wOutFrac w) * 10)) / 10 then amb else dimc) 14
             | (k, wv) <- zip [0 :: Int ..] [0.9, 0.7, 0.6, 0.5, 0.3] ]
  , note "All 3 from the floor has chance w³:" rx (ty + 136) dimc 14
  , note "many outliers -> many more steps" rx (ty + 154) dimc 14
  , drawSelfTest env (wTest w) ]
  where
    need = curNeed w
    ww = envW env
    hh = envH env
    vw = makeView (wYaw w) (wPitch w) 6.5 (realToFrac (min ww hh) * 1.05) (realToFrac ww * 0.31) (realToFrac hh * 0.5) (P3 0 0.3 0)
    st = case wBest w of
      Just (pl, _) -> Just (maybe pl id (wRefined w))
      Nothing -> Nothing
    pts = [ (sx, sy, z, if inl then lid else if o then mag else dimc, if inl then 5 else 4)
          | (p, o) <- zip (V.toList (wCloud w)) (V.toList (wIsOut w))
          , Just (sx, sy, z) <- [viewPt vw p]
          , let inl = maybe False (\pl -> planeDist pl p < wThr w) st ]
    rx = ww * 0.63
    ry = 120
    g = G (rx + 30) (ry + 130) (ww - rx - 70) 170 0 (i2d (max 40 (wIter w))) 0 (i2d nPts)
    xn = gX g (i2d need)
    ty = gy g + gh g + 60

drawPlane :: View -> Plane -> RGB -> Picture
drawPlane vw pl c =
  let n = plN pl
      ex = vUnit (vCross n (P3 0 0 1))
      ez = vCross ex n
      o = vMul n (negate (plD pl))
      ln a b = viewLine vw 1.2 (vAdd o a) (vAdd o b)
  in Color (colA 190 c) (Pictures (concat
       [ [ ln (vAdd (vMul ex s) (vMul ez (-2))) (vAdd (vMul ex s) (vMul ez 2))
         , ln (vAdd (vMul ez s) (vMul ex (-2))) (vAdd (vMul ez s) (vMul ex 2)) ]
       | k <- [-4 .. 4 :: Int], let s = i2d k * 0.5 ]))

-- ---- 操作
event :: Env -> Event -> World -> IO World
event env ev w = pure $ case ev of
  EventKey (MouseButton LeftButton) Down _ pos -> let (mx, my) = toP5 env pos in w { wDrag = Just (mx, my, wYaw w, wPitch w) }
  EventMotion pos -> case wDrag w of
    Just (x0, y0, yw0, pt0) -> let (mx, my) = toP5 env pos
                               in w { wYaw = yw0 + realToFrac (mx - x0) * 0.008, wPitch = clampv (pt0 + realToFrac (my - y0) * 0.006) (-0.2) 1.45 }
    Nothing -> w
  EventKey (MouseButton LeftButton) Up _ _ -> w { wDrag = Nothing }
  EventKey (SpecialKey KeySpace) Down _ _ -> doIter (curNeed w) w { wAuto = False }
  EventKey (Char c) Down _ _
    | c `elem` "aA" -> w { wAuto = not (wAuto w) }
    | c `elem` "rR" -> makeCloud w { wSeedNo = wSeedNo w + 1 }
  EventKey (SpecialKey KeyUp) Down _ _ -> makeCloud w { wOutFrac = min 0.7 (i2d (jsRound ((wOutFrac w + 0.1) * 10)) / 10) }
  EventKey (SpecialKey KeyDown) Down _ _ -> makeCloud w { wOutFrac = max 0 (i2d (jsRound ((wOutFrac w - 0.1) * 10)) / 10) }
  EventKey (SpecialKey KeyRight) Down _ _ -> makeCloud w { wThr = min 0.2 (i2d (jsRound ((wThr w + 0.01) * 100)) / 100) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> makeCloud w { wThr = max 0.01 (i2d (jsRound ((wThr w - 0.01) * 100)) / 100) }
  _ -> w

-- ---------- やってみよう ----------
-- 1. 外れ値を 70% にすると、必要な回数は？ 本当にそのくらいで見つかるか数えよう
-- 2. しきい値を 1 cm と 20 cm にすると、緑の仲間はどう変わる？（小さすぎると床でも外れ、大きすぎると箱も入る）
-- 3. 最小二乗の平面（コーラル）はどちらへ傾く？ 外れ値のかたまりの位置と関係がある？
-- 4. genCloud に床をもう 1 枚（段差）足すと、RANSAC はどちらを選ぶ？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("3 点から作った平面は 3 点を通る（100 組、1e-12）", worst < 1e-12)
  , ("外れ値 40%：RANSAC の床の向きの誤差 " ++ fmtN eR 2 ++ "° < 2°", eR < 2)
  , ("外れ値 40%：最小二乗だけでは誤差 " ++ fmtN eL 1 ++ "° > 2°（外れ値に引っぱられる）", eL > 2)
  , ("外れ値がなければ最小二乗でも誤差 < 1°", angDeg (plN ls0) trueN < 1)
  , ("ぴったり平らな点の最小二乗 = 本当の向き（1e-9）", angDeg (plN flatFit) (P3 0 1 0) < 1e-6 && near (plD flatFit) (-0.5) 1e-9)
  , ("必要な回数の式：w = 0.6, p = 0.99 → 19 回、w = 0.5 → 35 回", needIters 0.6 0.99 == 19 && needIters 0.5 0.99 == 35)
  , ("3 点とも床から選ばれる割合 " ++ fmtN (i2d hit / i2d n3) 3 ++ " ≈ w³ = 0.216", near (i2d hit / i2d n3) 0.216 0.02) ]
  where
    n3 = 20000 :: Int
    (worst, eR, eL, ls0, flatFit, hit) = withSeed 720 $ do
      wst <- foldlR (\acc _ -> do
                       let r3 = do { a <- randn; b <- randn; c <- randn; pure (P3 a b c) }
                       a <- r3
                       b <- r3
                       c <- r3
                       pure (case planeFrom3 a b c of
                               Just pl -> maxN (maxN (maxN acc (planeDist pl a)) (planeDist pl b)) (planeDist pl c)
                               Nothing -> acc)) 0 [1 .. 100 :: Int]
      (gp, gf) <- genCloud 0.4 1
      let gv = V.fromList gp
          flags = V.fromList gf
      fit <- runRansac gv 0.03 (needIters 0.6 0.99 * 3) 99
      (g0, _) <- genCloud 0 3
      flat <- replicateR 50 (do { a <- rndIn (-1) 1; b <- rndIn (-1) 1; pure (P3 a 0.5 b) })
      let floorPick = do                      -- && と同じく、外れ値を引いたらそこでやめる
            u <- rnd
            if flags V.! floorI (u * i2d nPts) then pure False else do
              u2 <- rnd
              if flags V.! floorI (u2 * i2d nPts) then pure False else do
                u3 <- rnd
                pure (not (flags V.! floorI (u3 * i2d nPts)))
      h <- foldlR (\c _ -> do { ok <- floorPick; pure (if ok then c + 1 else c) }) (0 :: Int) [1 .. n3]
      pure (wst, angDeg (plN fit) trueN, angDeg (plN (fitLS gp)) trueN, fitLS g0, fitLS flat, h)

-- ==================================================
-- ここから下は「空間知覚の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（点群の夜：黒い夜空に、LiDAR の緑と深さのマゼンタ）
type RGB = (Float, Float, Float)

bgc, ink, lid, mag, sky, amb, vio, coral, dimc, panelc, linec, errc :: RGB
bgc = (10, 12, 17)                            -- 背景（ほぼ黒）
ink = (236, 240, 245)                         -- 文字（白）
lid = (70, 236, 140)                          -- LiDAR の緑
mag = (226, 72, 176)                          -- 深さのマゼンタ
sky = (90, 180, 245)
amb = (250, 196, 84)
vio = (160, 132, 245)
coral = (250, 120, 100)
dimc = (140, 148, 162)
panelc = (24, 28, 37)
linec = (58, 66, 82)
errc = (255, 90, 90)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

mixCol :: RGB -> RGB -> Float -> RGB
mixCol (a0, a1, a2) (b0, b1, b2) u = (a0 + (b0 - a0) * u, a1 + (b1 - a1) * u, a2 + (b2 - a2) * u)

-- ★ 深さの色：近い = マゼンタ → 紫 → 青 → 遠い = 緑（u = 0〜1）
depthStops :: [RGB]
depthStops = [(255, 80, 190), (170, 90, 245), (70, 150, 245), (50, 210, 190), (90, 240, 120)]

depthCol :: Double -> RGB
depthCol u0 =
  let n = length depthStops
      u = clampv u0 0 1 * i2d (n - 1)
      i = min (n - 2) (floorI u)
  in mixCol (at' depthStops i bgc) (at' depthStops (i + 1) bgc) (f2 (u - i2d i))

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

rndIn :: Double -> Double -> R Double         -- a〜b の小数
rndIn a b = do u <- rnd; pure (a + (b - a) * u)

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

-- ---- 3 次元のベクトルと回転（P3 = 点・ベクトル、M3 = 3×3 の行列で、行 3 本）
data P3 = P3 !Double !Double !Double deriving (Eq, Show)
data M3 = M3 !P3 !P3 !P3 deriving (Eq, Show)

px3, py3, pz3 :: P3 -> Double
px3 (P3 a _ _) = a
py3 (P3 _ b _) = b
pz3 (P3 _ _ c) = c

vAdd, vSub, vCross :: P3 -> P3 -> P3
vAdd (P3 a b c) (P3 d e f) = P3 (a + d) (b + e) (c + f)
vSub (P3 a b c) (P3 d e f) = P3 (a - d) (b - e) (c - f)
vCross (P3 a0 a1 a2) (P3 b0 b1 b2) = P3 (a1 * b2 - a2 * b1) (a2 * b0 - a0 * b2) (a0 * b1 - a1 * b0)

vMul :: P3 -> Double -> P3
vMul (P3 a b c) s = P3 (a * s) (b * s) (c * s)

vDot :: P3 -> P3 -> Double
vDot (P3 a b c) (P3 d e f) = a * d + b * e + c * f

vLen :: P3 -> Double
vLen (P3 a b c) = hypotJs [a, b, c]

vUnit :: P3 -> P3                             -- 長さ 1 に（長さ 0 ならそのまま）
vUnit p@(P3 a b c) = let l0 = vLen p
                         l = if l0 == 0 || isNaN l0 then 1 else l0
                     in P3 (a / l) (b / l) (c / l)

p3List :: P3 -> [Double]
p3List (P3 a b c) = [a, b, c]

-- 行列の i 行 j 列
mAt :: M3 -> Int -> Int -> Double
mAt (M3 r0 r1 r2) i j = let r = case i of { 0 -> r0; 1 -> r1; _ -> r2 } in case j of { 0 -> px3 r; 1 -> py3 r; _ -> pz3 r }

mFromF :: (Int -> Int -> Double) -> M3
mFromF f = M3 (P3 (f 0 0) (f 0 1) (f 0 2)) (P3 (f 1 0) (f 1 1) (f 1 2)) (P3 (f 2 0) (f 2 1) (f 2 2))

mMul :: M3 -> M3 -> M3
mMul a b = mFromF (\i j -> mAt a i 0 * mAt b 0 j + mAt a i 1 * mAt b 1 j + mAt a i 2 * mAt b 2 j)

mVec :: M3 -> P3 -> P3
mVec (M3 r0 r1 r2) v = P3 (vDot r0 v) (vDot r1 v) (vDot r2 v)

mTr :: M3 -> M3
mTr a = mFromF (\i j -> mAt a j i)

mRow :: M3 -> Int -> P3
mRow (M3 r0 r1 r2) i = case i of { 0 -> r0; 1 -> r1; _ -> r2 }

mDet :: M3 -> Double
mDet a = let e = mAt a
         in e 0 0 * (e 1 1 * e 2 2 - e 1 2 * e 2 1) - e 0 1 * (e 1 0 * e 2 2 - e 1 2 * e 2 0) + e 0 2 * (e 1 0 * e 2 1 - e 1 1 * e 2 0)

rotXm, rotYm, rotZm :: Double -> M3
rotXm a = let c = cos a; s = sin a in M3 (P3 1 0 0) (P3 0 c (-s)) (P3 0 s c)
rotYm a = let c = cos a; s = sin a in M3 (P3 c 0 s) (P3 0 1 0) (P3 (-s) 0 c)
rotZm a = let c = cos a; s = sin a in M3 (P3 c (-s) 0) (P3 s c 0) (P3 0 0 1)

eye3 :: M3
eye3 = M3 (P3 1 0 0) (P3 0 1 0) (P3 0 0 1)

orthoErr :: M3 -> Double                      -- RᵀR と単位行列のずれ（回転なら 0）
orthoErr a = let p = mMul (mTr a) a
             in foldl' maxN 0 [ abs (mAt p i j - (if i == j then 1 else 0)) | i <- [0 .. 2], j <- [0 .. 2] ]

-- ---- 見るための視点（ライブラリの V3・project を使う透視投影）。世界は y が上。yaw = 左右に回す、pitch = 見下ろす角度
-- 画面の点 = (cx, cy) + f · (x, y) / 奥行き。project d は「奥行き d − z」で割るので、z = 距離 − 奥行き を渡す
data View = View { vwRot :: !M3, vwDist, vwF, vwCx, vwCy :: !Double, vwTg :: !P3 }

makeView :: Double -> Double -> Double -> Double -> Double -> Double -> P3 -> View
makeView yaw pitch dist f cx cy tg = View (mMul (rotXm (negate pitch)) (rotYm yaw)) dist f cx cy tg

-- 視点のカメラ座標（x 右、y 下、z = 奥行き）
viewCam :: View -> P3 -> P3
viewCam vw p = let P3 a b c = mVec (vwRot vw) (vSub p (vwTg vw)) in P3 a (negate b) (c + vwDist vw)

-- カメラ座標 → 画面の (x, y)（ライブラリの project で割る）
viewScreen :: View -> P3 -> (Float, Float)
viewScreen vw (P3 a b depth) =
  let d = f2 (vwDist vw)
      (sx, sy) = project d (V3 (f2 a) (f2 b) (d - f2 depth))
      k = f2 (vwF vw / vwDist vw)
  in (f2 (vwCx vw) + k * sx, f2 (vwCy vw) + k * sy)

-- 視点から nearZ より近いものは描かない（project は奥行き 1 未満を 1 として割るので、そこで切る）
nearZ :: Double
nearZ = 1

-- 画面の (x, y, 奥行き)。視点の後ろ（近すぎる）なら Nothing。奥から描くには depthSort (negate 奥行き)
viewPt :: View -> P3 -> Maybe (Float, Float, Float)
viewPt vw p = let c = viewCam vw p
                  (x, y) = viewScreen vw c
              in if pz3 c < nearZ then Nothing else Just (x, y, f2 (pz3 c))

-- 線分（太さ w）。視点の手前で切る
viewLine :: View -> Float -> P3 -> P3 -> Picture
viewLine vw w a b =
  let ca = viewCam vw a
      cb = viewCam vw b
      nz = nearZ
      cut p q = let u = (nz - pz3 p) / (pz3 q - pz3 p) in P3 (px3 p + (px3 q - px3 p) * u) (py3 p + (py3 q - py3 p) * u) nz
  in if pz3 ca < nz && pz3 cb < nz then Blank
     else let ca' = if pz3 ca < nz then cut ca cb else ca
              cb' = if pz3 cb < nz then cut cb ca else cb
          in lineW w (viewScreen vw ca') (viewScreen vw cb')

-- ---- 小さな線形代数（連立方程式、対称行列の固有値（ヤコビ法）、2×2 の特異値分解、2 次元のカブシュ法）
-- A x = b をガウスの消去法（部分ピボット）で。解けなければ Nothing
solveLin :: [[Double]] -> [Double] -> Maybe [Double]
solveLin a b = runST $ do
  let n = length b
      w = n + 1
  m <- U.thaw (U.fromList (concat [ take n (r ++ repeat 0) ++ [bi] | (r, bi) <- zip a b ]))
  let rd r k = UM.read m (r * w + k)
      elim c
        | c >= n = pure True
        | otherwise = do
            let pick p r = if r >= n then pure p else do
                  vr <- rd r c
                  vp <- rd p c
                  pick (if abs vr > abs vp then r else p) (r + 1)
            p <- pick c (c + 1)
            vp <- rd p c
            if abs vp < 1e-14 || isNaN vp then pure False else do
              forM_ [0 .. n] $ \k -> do { x <- rd c k; y <- rd p k; UM.write m (c * w + k) y; UM.write m (p * w + k) x }
              forM_ [c + 1 .. n - 1] $ \r -> do
                mrc <- rd r c
                mcc <- rd c c
                let f = mrc / mcc
                when (f /= 0) $ forM_ [c .. n] $ \k -> do { mck <- rd c k; mrk <- rd r k; UM.write m (r * w + k) (mrk - f * mck) }
              elim (c + 1)
  ok <- elim 0
  if not ok then pure Nothing else do
    x <- UM.replicate n 0
    forM_ [n - 1, n - 2 .. 0] $ \r -> do
      s0 <- rd r n
      let go !s k = if k >= n then pure s else do { mrk <- rd r k; xk <- UM.read x k; go (s - mrk * xk) (k + 1) }
      s <- go s0 (r + 1)
      mrr <- rd r r
      UM.write x r (s / mrr)
    Just . U.toList <$> U.freeze x

-- 対称行列 → (固有値 大きい順, 固有ベクトル vecs !! k = k 番目)
jacobiEig :: [[Double]] -> ([Double], [[Double]])
jacobiEig s = runST $ do
  let n = length s
  a <- U.thaw (U.fromList (concat s))
  v <- U.thaw (U.fromList [ if i == j then 1 else 0 | i <- [0 .. n - 1], j <- [0 .. n - 1] ])
  let ix i j = i * n + j
      rot mat i j = UM.read mat (ix i j)
      sweep k = when (k < (60 :: Int)) $ do
        off <- foldl' (\acc (i, j) -> do { o <- acc; x <- rot a i j; pure (o + x * x) }) (pure 0) [ (i, j) | i <- [0 .. n - 1], j <- [i + 1 .. n - 1] ]
        if off < 1e-30 then pure () else do
          forM_ [ (p, q) | p <- [0 .. n - 1], q <- [p + 1 .. n - 1] ] $ \(p, q) -> do
            apq <- rot a p q
            if abs apq < 1e-300 then pure () else do
              app <- rot a p p
              aqq <- rot a q q
              let th = (aqq - app) / (2 * apq)
                  sg = if th == 0 || isNaN th then 1 else signum th
                  tt = sg / (abs th + sqrt (th * th + 1))
                  c = 1 / sqrt (tt * tt + 1)
                  sn = tt * c
              forM_ [0 .. n - 1] $ \kk -> do { akp <- rot a kk p; akq <- rot a kk q; UM.write a (ix kk p) (c * akp - sn * akq); UM.write a (ix kk q) (sn * akp + c * akq) }
              forM_ [0 .. n - 1] $ \kk -> do { apk <- rot a p kk; aqk <- rot a q kk; UM.write a (ix p kk) (c * apk - sn * aqk); UM.write a (ix q kk) (sn * apk + c * aqk) }
              forM_ [0 .. n - 1] $ \kk -> do { vkp <- rot v kk p; vkq <- rot v kk q; UM.write v (ix kk p) (c * vkp - sn * vkq); UM.write v (ix kk q) (sn * vkp + c * vkq) }
          sweep (k + 1)
  sweep 0
  af <- U.freeze a
  vf <- U.freeze v
  let dg i = af U.! ix i i
      idx = sortBy (\i j -> compare (dg j) (dg i)) [0 .. n - 1]
  pure (map dg idx, [ [ vf U.! ix r i | r <- [0 .. n - 1] ] | i <- idx ])

-- 点の集まりの共分散 → いちばん小さい固有値の向き = 法線（PCA）。(法線, 平均, 固有値 大きい順)
pcaNormal :: [P3] -> (P3, P3, [Double])
pcaNormal pts =
  let m = vMul (foldl' vAdd (P3 0 0 0) pts) (1 / max 1 (i2d (length pts)))
      cov = foldl' (\c p -> let d = p3List (vSub p m) in zipWith (\row di -> zipWith (\cij dj -> cij + di * dj) row d) c d) (replicate 3 [0, 0, 0]) pts
      (vals, vecs) = jacobiEig cov
      nv = case at' vecs 2 [] of { [a, b, c] -> P3 a b c; _ -> P3 0 1 0 }
  in (nv, m, vals)

-- 2×2 行列 [[a, b], [c, d]] = U Σ Vᵀ（U・V は回転か鏡映、σ1 ≥ σ2 ≥ 0）。行列は (m00, m01, m10, m11)
type M2 = (Double, Double, Double, Double)

svd2 :: Double -> Double -> Double -> Double -> (M2, (Double, Double), M2)
svd2 a b c d =
  let e = (a + d) / 2
      f = (a - d) / 2
      g = (c + b) / 2
      h = (c - b) / 2
      q = hypot e h
      r = hypot f g
      a1 = atan2 g f
      a2 = atan2 h e
      th = (a2 - a1) / 2
      ph = (a2 + a1) / 2
      s2 = q - r
      u = (cos ph, negate (sin ph), sin ph, cos ph)
      v@(v00, v01, v10, v11) = (cos th, sin th, negate (sin th), cos th)   -- M = Rot(φ) Σ Rot(θ) → V = Rot(θ)ᵀ
  in if s2 < 0 then (u, (q + r, negate s2), (v00, negate v01, v10, negate v11))   -- 鏡映を V に入れて σ2 を正に
     else (u, (q + r, s2), v)

-- ★ カブシュ法（2 次元）：対応する点の組 P !! i → Q !! i を重ねる回転 R と平行移動 t（二乗誤差が最小、閉じた式）
-- 戻り値 (R, t, 角度)
kabsch2 :: [(Double, Double)] -> [(Double, Double)] -> (M2, (Double, Double), Double)
kabsch2 ps qs =
  let n = i2d (length ps)
      (pcx, pcy, qcx, qcy) = foldl' (\(a, b, c, d) ((x, y), (u, v)) -> (a + x / n, b + y / n, c + u / n, d + v / n)) (0, 0, 0, 0) (zip ps qs)
      (h0, h1, h2, h3) = foldl' (\(a, b, c, d) ((x, y), (u, v)) ->      -- H = Σ (p − p の平均)(q − q の平均)ᵀ
                                   let px = x - pcx; py = y - pcy; qx = u - qcx; qy = v - qcy
                                   in (a + px * qx, b + px * qy, c + py * qx, d + py * qy)) (0, 0, 0, 0) (zip ps qs)
      ((u00, u01, u10, u11), _, (v00, v01, v10, v11)) = svd2 h0 h1 h2 h3
      dU = u00 * u11 - u01 * u10
      dV = v00 * v11 - v01 * v10
      s = if dU * dV < 0 then -1 else 1                -- 鏡映にならないように
      rm i j = let vi0 = if i == 0 then v00 else v10   -- R = V diag(1, s) Uᵀ
                   vi1 = if i == 0 then v01 else v11
                   uj0 = if j == 0 then u00 else u10
                   uj1 = if j == 0 then u01 else u11
               in vi0 * uj0 + s * vi1 * uj1
      r@(r00, r01, r10, r11) = (rm 0 0, rm 0 1, rm 1 0, rm 1 1)
      t = (qcx - (r00 * pcx + r01 * pcy), qcy - (r10 * pcx + r11 * pcy))
  in (r, t, atan2 r10 r00)

wrapAng :: Double -> Double                   -- −π〜π に
wrapAng a0 = let a = jsMod (a0 + pi) (2 * pi)
                 a' = if a < 0 then a + 2 * pi else a
             in a' - pi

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

-- arr !! i を x = i + xOff に。長いときは間引いて 600 点まで
drawCurve :: G -> [Double] -> RGB -> Float -> Double -> Picture
drawCurve g arr c sw xOff =
  let n = length arr
      stride = max 1 ((n + 599) `div` 600)
      pts = [ (gX g (i2d i + xOff), gY g v) | (i, v) <- zip [0 ..] arr, i `mod` stride == 0, isFin v ]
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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col lid else col errc)
