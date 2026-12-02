-- ============================================
-- 72-09 ループを閉じる SLAM ─ ロボットが部屋を一周しながら、車輪の回転（オドメトリ）で自分の位置を足し算し、各地点の LiDAR の点を地図に置いていく
--   オドメトリの小さな誤差がたまるので、一周すると地図がゆがみ、出発点にもどったはずの位置がずれる
--   「ここは出発点だ」と気づいた瞬間（ループ閉じ込み）に、点 = 各地点の位置、線 = 2 地点の相対的な位置の測定 のグラフ（ポーズグラフ）を作り、
--   全部の線の食いちがいの二乗和が最小になるように、ガウス-ニュートン法で全部の位置を同時に直す → 地図もまっすぐになる
--   （位置の確率を毎時刻更新する方法：粒子フィルタ・カルマンフィルタはシリーズ 21 の 10・11、廊下の HMM はシリーズ 70 の 02）
-- 操作：スペース 止める/動く / A 自動で直す / G ガウス-ニュートンを 1 回 / ↑↓ オドメトリのくせ（向きのずれ）/ R 新しい一周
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

nNodes :: Int
nNodes = 44                                   -- ★ 一周の地点の数

sigXY, sigTh :: Double
sigXY = 0.02                                  -- ★ オドメトリのばらつき
sigTh = 0.006

-- 部屋の壁（x1, y1, x2, y2）。外の四角と、まん中の柱
room :: [(Double, Double, Double, Double)]
room = [(-5, -3.5, 5, -3.5), (5, -3.5, 5, 3.5), (5, 3.5, -5, 3.5), (-5, 3.5, -5, -3.5), (-1.5, -1, 1.5, -1), (1.5, -1, 1.5, 1), (1.5, 1, -1.5, 1), (-1.5, 1, -1.5, -1)]

-- 2 次元の姿勢 [x, y, θ]
data Pose = Pose !Double !Double !Double deriving (Eq, Show)

-- ポーズグラフの線（エッジ）：i から見た j の測定 z と、その重み w（情報行列の対角）
data Edge = Edge { eI, eJ :: !Int, eZ :: !Pose, eW :: !(Double, Double, Double) }

-- 1 回の一周
data Run = Run { rTr, rDr :: [Pose], rOdo :: [Edge], rLoop :: Edge, rScans :: [[(Double, Double)]] }

data World = World
  { wBias   :: !Double                        -- ★ 1 歩ごとの向きのくせ（ラジアン）
  , wSeed   :: !Int
  , wRun    :: Run
  , wEst    :: [Pose]                         -- 今の推定
  , wEdges  :: [Edge]
  , wShown  :: !Int
  , wClosed, wAuto, wRunning :: !Bool
  , wGn     :: !Int
  , wErrH, wLoopH :: [Double]
  , wFlash  :: !Int
  , wTest   :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "72-09 Pose graph SLAM" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \env _ w -> pure (step (envFrame env) w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = newRun (World 0.012 1 emptyRun [] [] 1 False True True 0 [] [] 0 [])
  where emptyRun = Run [] [] [] (Edge 0 0 (Pose 0 0 0) (1, 1, 1)) []

-- ---- 2 次元の姿勢の計算
oplus :: Pose -> Pose -> Pose                 -- a のあとに d だけ動く
oplus (Pose ax ay at) (Pose dx dy dt) = let c = cos at; s = sin at in Pose (ax + c * dx - s * dy) (ay + s * dx + c * dy) (wrapAng (at + dt))

between :: Pose -> Pose -> Pose               -- a から見た b
between (Pose ax ay at) (Pose bx by bt) =
  let c = cos at; s = sin at; dx = bx - ax; dy = by - ay
  in Pose (c * dx + s * dy) (negate s * dx + c * dy) (wrapAng (bt - at))

loopTruth :: Int -> [Pose]                    -- 部屋の中の四角い道を一周
loopTruth n = [ at k | k <- [0 .. n - 1] ]
  where
    per = 2 * (6.4 + 4.2)
    at k = let s = (i2d k / i2d n) * per in
      if s < 6.4 then Pose (-3.2 + s) (-2.1) 0
      else if s < 10.6 then Pose 3.2 (-2.1 + (s - 6.4)) (pi / 2)
      else if s < 17 then Pose (3.2 - (s - 10.6)) 2.1 pi
      else Pose (-3.2) (2.1 - (s - 17)) (negate pi / 2)

scanAt :: Pose -> [(Double, Double)]          -- その地点の LiDAR の点（ロボットの座標）
scanAt (Pose px py pth) = concatMap beam [0 .. 47 :: Int]
  where
    beam k =
      let a = (2 * pi * i2d k) / 48
          dx = cos (pth + a)
          dy = sin (pth + a)
          hit best (x1, y1, x2, y2) =
            let ex = x2 - x1; ey = y2 - y1; den = dx * ey - dy * ex
                s = ((x1 - px) * ey - (y1 - py) * ex) / den
                u = ((x1 - px) * dy - (y1 - py) * dx) / den
            in if abs den < 1e-12 then best else if s > 1e-9 && u >= 0 && u <= 1 && s < best then s else best
          best = foldl' hit 4 room
      in [ (best * cos a, best * sin a) | best < 4 ]

-- ★ 線の誤差：測った相対位置 z と、今の推定の相対位置のずれ（z の座標で）
edgeErr :: Pose -> Pose -> Pose -> Pose
edgeErr xi xj (Pose zx zy zt) =
  let Pose prx pry prt = between xi xj
      c = cos zt; s = sin zt; dx = prx - zx; dy = pry - zy
  in Pose (c * dx + s * dy) (negate s * dx + c * dy) (wrapAng (prt - zt))

-- ★ 誤差の微分（手で計算した式）：A = ∂e/∂x_i、B = ∂e/∂x_j
edgeJac :: Pose -> Pose -> Pose -> (M3, M3)
edgeJac (Pose xi yi ti) (Pose xj yj _) (Pose _ _ zt) =
  let ci = cos ti; si = sin ti; cz = cos zt; sz = sin zt; dx = xj - xi; dy = yj - yi
      r00 = cz * ci - sz * si                 -- R_zᵀ R_iᵀ
      r01 = cz * si + sz * ci
      r10 = negate sz * ci - cz * si
      r11 = negate sz * si + cz * ci
      d0 = negate si * dx + ci * dy           -- ∂(R_iᵀ (t_j − t_i))/∂θ_i
      d1 = negate ci * dx - si * dy
      a = M3 (P3 (negate r00) (negate r01) (cz * d0 + sz * d1)) (P3 (negate r10) (negate r11) (negate sz * d0 + cz * d1)) (P3 0 0 (-1))
      b = M3 (P3 r00 r01 0) (P3 r10 r11 0) (P3 0 0 1)
  in (a, b)

poseAt :: [Pose] -> Int -> Pose
poseAt xs i = at' xs i (Pose 0 0 0)

totalErr :: [Pose] -> [Edge] -> Double
totalErr xs es = let v = V.fromList xs in foldl' (\s e -> let Pose r0 r1 r2 = edgeErr (v V.! eI e) (v V.! eJ e) (eZ e)
                                                              (w0, w1, w2) = eW e
                                                          in s + (w0 * r0 * r0 + w1 * r1 * r1 + w2 * r2 * r2)) 0 es

-- ★ ガウス-ニュートン 1 回：H Δ = −b を解く（地点 0 は動かさない）。誤差が増えるときは歩幅を半分に
gaussNewton :: [Pose] -> [Edge] -> [Pose]
gaussNewton xs es =
  let n = length xs
      m = 3 * (n - 1)
      v = V.fromList xs
      contrib e =
        let Pose r0 r1 r2 = edgeErr (v V.! eI e) (v V.! eJ e) (eZ e)
            (ja, jb) = edgeJac (v V.! eI e) (v V.! eJ e) (eZ e)
            (w0, w1, w2) = eW e
            ws = [w0, w1, w2]
            rs = [r0, r1, r2]
            blocks = [(eI e, ja), (eJ e, jb)]
            bUp = [ (3 * (vi - 1) + a, mAt ji k a * at' ws k 0 * at' rs k 0) | (vi, ji) <- blocks, vi /= 0, a <- [0 .. 2], k <- [0 .. 2] ]
            hUp = [ ((3 * (vi - 1) + a) * m + 3 * (vj - 1) + c, foldl' (\s k -> s + mAt ji k a * at' ws k 0 * mAt jj k c) 0 [0 .. 2])
                  | (vi, ji) <- blocks, vi /= 0, (vj, jj) <- blocks, vj /= 0, a <- [0 .. 2], c <- [0 .. 2] ]
        in (bUp, hUp)
      cs = map contrib es
      bVec = U.accum (+) (U.replicate m 0) (concatMap fst cs)
      hVec0 = U.accum (+) (U.replicate (m * m) 0) (concatMap snd cs)
      hVec = U.accum (+) hVec0 [ (a * m + a, 1e-6) | a <- [0 .. m - 1] ]
      hRows = [ U.toList (U.slice (r * m) m hVec) | r <- [0 .. m - 1] ]
      e0 = totalErr xs es
      tryStep dl = go (0 :: Int) 1
        where
          dv = U.fromList dl
          go tries st
            | tries >= 12 = xs
            | otherwise =
                let cand = [ if k == 0 then p else Pose (x + st * dv U.! (3 * (k - 1))) (y + st * dv U.! (3 * (k - 1) + 1)) (wrapAng (t + st * dv U.! (3 * (k - 1) + 2)))
                           | (k, p@(Pose x y t)) <- zip [0 ..] xs ]
                in if totalErr cand es <= e0 then cand else go (tries + 1) (st / 2)
  in if m <= 0 then xs else case solveLin hRows (map negate (U.toList bVec)) of
       Nothing -> xs
       Just dl -> tryStep dl

-- 本当の道、オドメトリ、スキャン、エッジを作る
buildRun :: Int -> Double -> Run
buildRun sd bias = withSeed sd $ do
  let tr = loopTruth nNodes
      w = (1 / (sigXY * sigXY), 1 / (sigXY * sigXY), 1 / (sigTh * sigTh))
  meas <- mapM (\k -> do
                  let Pose dx dy dt = between (poseAt tr (k - 1)) (poseAt tr k)
                  n1 <- randn
                  n2 <- randn
                  n3 <- randn
                  pure (Pose (dx + sigXY * n1) (dy + sigXY * n2) (dt + bias + sigTh * n3))) [1 .. nNodes - 1]
  let ed = [ Edge (k - 1) k z w | (k, z) <- zip [1 ..] meas ]
      dr = scanl oplus (poseAt tr 0) meas
      Pose bx by bt = between (poseAt tr (nNodes - 1)) (poseAt tr 0)   -- ループ閉じ込み：スキャンの重ね合わせ（06 の ICP）で「最後の地点から見た出発点」が測れたとする
  m1 <- randn
  m2 <- randn
  m3 <- randn
  pure (Run tr dr ed (Edge (nNodes - 1) 0 (Pose (bx + sigXY * m1) (by + sigXY * m2) (bt + sigTh * m3)) w) (map scanAt tr))

newRun :: World -> World
newRun w = let r = buildRun (wSeed w) (wBias w)
           in w { wRun = r, wEst = rDr r, wEdges = rOdo r, wShown = 1, wClosed = False, wGn = 0, wErrH = [], wLoopH = [], wFlash = 0 }

loopResidual :: World -> Double
loopResidual w = let l = rLoop (wRun w)
                     Pose r0 r1 _ = edgeErr (poseAt (wEst w) (eI l)) (poseAt (wEst w) (eJ l)) (eZ l)
                 in hypot r0 r1

closeLoop :: World -> World
closeLoop w = if wClosed w then w else
  let w1 = w { wClosed = True, wEdges = wEdges w ++ [rLoop (wRun w)], wFlash = 90 }
  in w1 { wErrH = [totalErr (wEst w1) (wEdges w1)], wLoopH = [loopResidual w1] }

gnOnce :: World -> World
gnOnce w = if not (wClosed w) then w else
  let out = gaussNewton (wEst w) (wEdges w)
      safe = if all (\(Pose a b c) -> isFin a && isFin b && isFin c) out then out else wEst w
      w1 = w { wEst = safe, wGn = wGn w + 1 }
  in w1 { wErrH = wErrH w1 ++ [totalErr safe (wEdges w1)], wLoopH = wLoopH w1 ++ [loopResidual w1] }

step :: Int -> World -> World
step fc w0 =
  let w1 = if wRunning w0 && not (wClosed w0) && fc `mod` 6 == 0
             then let w' = w0 { wShown = min nNodes (wShown w0 + 1) } in if wShown w' == nNodes then closeLoop w' else w'
             else w0
      w2 = if wClosed w1 && wAuto w1 && wFlash w1 < 50 && fc `mod` 25 == 0 && wGn w1 < 8 then gnOnce w1 else w1
  in if wFlash w2 > 0 then w2 { wFlash = wFlash w2 - 1 } else w2

-- ---- 描く
draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Loop-closing SLAM: fix the pose graph with Gauss-Newton"
      ("Space " ++ (if wRunning w then "stop" else "run") ++ "   A auto fix " ++ (if wAuto w then "ON" else "OFF") ++ "   G one Gauss-Newton step   Up/Down heading bias "
       ++ fmtN (wBias w) 3 ++ " rad/step   R new loop")
  , Color (rgba255 255 255 255 30) (Pictures [ lineW 5 (toS x1 y1) (toS x2 y2) | (x1, y1, x2, y2) <- room ])
  -- 地図：各地点のスキャンを「今の推定の位置」に置く
  , Color (colA 200 (if fixed then lid else mag))
      (Pictures [ let c = cos t; s = sin t in Pictures [ uncurry circleAt (toS (x + c * qx - s * qy) (y + s * qx + c * qy)) 3 | (qx, qy) <- sc ]
                | (Pose x y t, sc) <- take (wShown w) (zip (wEst w) (rScans (wRun w))) ])
  -- ポーズグラフ
  , Color (col dimc) (polyline 1.5 [ toS x y | Pose x y _ <- shownEst ])
  , if wClosed w then let Pose ax ay _ = poseAt (wEst w) (nNodes - 1); Pose bx by _ = poseAt (wEst w) 0
                      in Color (col amb) (lineW 3 (toS ax ay) (toS bx by)) else Blank
  , Pictures [ let (qx, qy) = toS x y in Pictures [ Color (col (if k == 0 then amb else ink)) (circleAt qx qy (if k == 0 then 11 else 6))
                                                 , Color (col ink) (lineW 1 (qx, qy) (qx + 9 * f2 (cos t), qy - 9 * f2 (sin t))) ]
             | (k, Pose x y t) <- zip [0 :: Int ..] shownEst ]
  , Color (colA 120 sky) (Pictures [ uncurry circleAt (toS x y) 4 | Pose x y _ <- take (wShown w) (rTr (wRun w)) ])
  , if wFlash w > 0 then sayM "Start point! Closing the loop" ox oy 26 (col amb) else Blank
  -- ---- 右：誤差
  , plotAxes g "Gauss-Newton steps" "Total error sum e^T W e (log10)" [0, 2, 4, 6, 8] [0, 2, 4, 6]
  , drawCurve g (map (\e -> logBase 10 (maxN 0.1 e)) (wErrH w)) amb 2.5 0
  , note ("Node " ++ show (wShown w) ++ "/" ++ show nNodes ++ (if wClosed w then ", loop closed, GN x" ++ show (wGn w) else ", odometry only")) rx ty ink 14
  , if wClosed w then note ("Loop mismatch " ++ fmtN (headOr 0 (wLoopH w)) 2 ++ " m -> " ++ fmtN (lastOr 0 (wLoopH w)) 3 ++ " m") rx (ty + 26) amb 14 else Blank
  , note ("Largest error from truth (blue) " ++ fmtN maxErr 2 ++ " m") rx (ty + 52) (if fixed then lid else mag) 14
  , notesW rx (ty + 86) dimc "White dots = nodes (estimate), grey = odometry, yellow = loop edge. Map points: magenta = before fixing, green = after."
  , notesW rx (ty + 170) dimc "One edge = one measurement 'seen from i, j is here'. The error is shared a little by every edge, not pushed onto one place."
  , drawSelfTest env (wTest w) ]
  where
    sS = min ((envW env * 0.6) / 11) ((envH env - 160) / 8)
    ox = 30 + 5.5 * sS
    oy = 120 + 4 * sS
    toS x y = (ox + f2 x * sS, oy - f2 y * sS)
    fixed = wClosed w && wGn w > 0
    shownEst = take (wShown w) (wEst w)
    rx = ox + 5.5 * sS + 40
    g = G (rx + 30) 130 (envW env - rx - 70) 170 0 8 (-1) 6
    ty = gy g + gh g + 60
    maxErr = foldl' maxN 0 [ hypot (x - tx) (y - ty') | (Pose x y _, Pose tx ty' _) <- take (wShown w) (zip (wEst w) (rTr (wRun w))) ]
    notesW x y c s = Pictures [ note ln x (y + 20 * i2f i) c 14 | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - x - 20) 14 s) ]

-- ---- 操作
event :: Env -> Event -> World -> IO World
event _ ev w = pure $ case ev of
  EventKey (SpecialKey KeySpace) Down _ _ -> w { wRunning = not (wRunning w) }
  EventKey (SpecialKey KeyUp) Down _ _ -> newRun w { wBias = min 0.04 (i2d (jsRound ((wBias w + 0.004) * 1000)) / 1000) }
  EventKey (SpecialKey KeyDown) Down _ _ -> newRun w { wBias = max 0 (i2d (jsRound ((wBias w - 0.004) * 1000)) / 1000) }
  EventKey (Char c) Down _ _
    | c `elem` "aA" -> w { wAuto = not (wAuto w) }
    | c `elem` "gG" -> gnOnce (if wClosed w then w else closeLoop w { wShown = nNodes })
    | c `elem` "rR" -> newRun w { wSeed = wSeed w + 1 }
  _ -> w

-- ---------- やってみよう ----------
-- 1. 向きのくせを 0 にすると、一周したときのずれはどれくらい？ 0.04 では？
-- 2. A を OFF にして、G を 1 回ずつ押そう。何回で直る？（ガウス-ニュートンは数回で止まる）
-- 3. ループの線の重み w を小さく（sigXY を大きく）すると、直り方はどう変わる？
-- 4. 地点 0 を動かさないのはなぜ？（全体を平行移動しても食いちがいは同じだから、どこかを止める）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("手で書いたヤコビ行列 = 有限差分（" ++ show cnt ++ " 成分、相対誤差 < 1e-6）", worst < 1e-6)
  , ("ガウス-ニュートン 5 回：全体の食いちがいが 1/10 以下に下がる（" ++ fmtN e0 0 ++ " → " ++ fmtN e1 1 ++ "）", e1 < e0 / 10)
  , ("ループの線の食いちがいも下がる（" ++ fmtN l0 2 ++ " m → " ++ fmtN l1 3 ++ " m）", l1 < l0 * 0.2)
  , ("本当の位置からのずれ：オドメトリだけ " ++ fmtN md 2 ++ " m → 直したあと " ++ fmtN mg 2 ++ " m（半分以下）", mg < md / 2)
  , ("地点 0 は動かない（基準）", poseAt xs 0 == poseAt (rTr run) 0)
  , ("オドメトリに誤差がなければ食いちがい 0、ガウス-ニュートンでも動かない"
    , totalErr perfect pe < 1e-20 && and (zipWith (\(Pose a b _) (Pose c d _) -> hypot (a - c) (b - d) < 1e-9) (gaussNewton perfect pe) perfect))
  , ("角度は −π〜π にまとめる（wrapAng(3π) = π の近く、wrapAng(−0.1) = −0.1）", near (abs (wrapAng (3 * pi))) pi 1e-9 && near (wrapAng (-0.1)) (-0.1) 1e-12) ]
  where
    (worst, cnt) = withSeed 720 (foldlR jacOne (0, 0 :: Int) [1 .. 20 :: Int])
    jacOne (!wo, !cn) _ = do
      xi <- Pose <$> rndIn (-3) 3 <*> rndIn (-3) 3 <*> rndIn (-3) 3
      xj <- Pose <$> rndIn (-3) 3 <*> rndIn (-3) 3 <*> rndIn (-3) 3
      z <- Pose <$> rndIn (-1) 1 <*> rndIn (-1) 1 <*> rndIn (-0.5) 0.5
      let (ja, jb) = edgeJac xi xj z
          h = 1e-6
          bump (Pose x y t) c d = case c of { 0 -> Pose (x + d) y t; 1 -> Pose x (y + d) t; _ -> Pose x y (t + d) }
          comp (Pose x y t) r = case r of { 0 -> x; 1 -> y; _ -> t }
          errs = [ abs (fd - an) / maxN 1e-3 (abs fd + abs an)
                 | which <- [0, 1 :: Int], c <- [0 .. 2]
                 , let ep = if which == 1 then edgeErr xi (bump xj c h) z else edgeErr (bump xi c h) xj z
                 , let em = if which == 1 then edgeErr xi (bump xj c (-h)) z else edgeErr (bump xi c (-h)) xj z
                 , r <- [0 .. 2]
                 , let fd = (if r == 2 then wrapAng (comp ep r - comp em r) else comp ep r - comp em r) / (2 * h)
                 , let an = mAt (if which == 1 then jb else ja) r c ]
      pure (foldl' maxN wo errs, cn + length errs)
    run = buildRun 5 0.012
    es = rOdo run ++ [rLoop run]
    lp = rLoop run
    loopRes ps = let Pose r0 r1 _ = edgeErr (poseAt ps (eI lp)) (poseAt ps (eJ lp)) (eZ lp) in hypot r0 r1
    e0 = totalErr (rDr run) es
    l0 = loopRes (rDr run)
    xs = iterate (`gaussNewton` es) (rDr run) !! 5
    e1 = totalErr xs es
    l1 = loopRes xs
    md = foldl' maxN 0 (zipWith (\(Pose a b _) (Pose c d _) -> hypot (a - c) (b - d)) (rDr run) (rTr run))
    mg = foldl' maxN 0 (zipWith (\(Pose a b _) (Pose c d _) -> hypot (a - c) (b - d)) xs (rTr run))
    perfect = rTr run
    pe = [ Edge k (k + 1) (between (poseAt (rTr run) k) p) (1, 1, 1) | (k, p) <- zip [0 ..] (drop 1 (rTr run)) ]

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
