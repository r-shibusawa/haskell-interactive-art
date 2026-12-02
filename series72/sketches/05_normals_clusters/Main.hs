-- ============================================
-- 72-05 法線と物体の切り分け ─ 机の上の物を、点群だけから数える
--   ① 法線：各点の近くの点（k 個）を集めて PCA（道具の estimateNormals）。いちばん散らばらない向き = 面に垂直な向き（PCA はシリーズ 60）
--   ② 床を取る：法線が上向きで、高さがほぼ 0 の点は「机の面」
--   ③ 残りを距離でまとめる：半径 r 以内の点を次々にたどってつながった点を 1 つの物にする（クラスタリングはシリーズ 61）
-- 操作：← → まとめる半径 r / ↑↓ 物の数 / N 法線を表示 / G ノイズ / R 並べ直す / ドラッグ 回す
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
import qualified Data.IntMap.Strict as IM
knn :: Int
knn = 12                                      -- ★ 法線を求めるときの近くの点の数

clCols :: [RGB]
clCols = [(226, 72, 176), (70, 236, 140), (90, 180, 245), (250, 196, 84), (160, 132, 245), (250, 120, 100), (120, 230, 230), (230, 230, 120)]

clCol :: Int -> RGB
clCol k = at' clCols (k `mod` length clCols) ink

-- 机の上の物（kind 0 = 箱、1 = 円柱、2 = 球）
data Obj = Obj { oKind :: !Int, oX, oZ, oS, oH :: !Double }

data Table = Table { tbObjs :: [Obj], tbPts :: V.Vector P3, tbSrc :: U.Vector Int }   -- src = どの物の点か（−1 = 机）

-- 解析の結果
data Scene = Scene { scTb :: Table, scNrm :: V.Vector P3, scFloor :: U.Vector Bool, scLab :: U.Vector Int, scClusters :: [[Int]] }

data World = World
  { wJoinR  :: !Double                        -- ★ まとめる半径（m）
  , wNObj   :: !Int
  , wNoise  :: !Double
  , wShowN  :: !Bool
  , wSeedNo :: !Int
  , wYaw, wPitch :: !Double
  , wDrag   :: Maybe (Float, Float, Double, Double)
  , wSc     :: Scene
  , wPend   :: Maybe Pend                     -- 計算中の新しい並べ方（法線を 1 フレームに少しずつ）
  , wTest   :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "72-05 Normals and clusters" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      let w = world0 { wTest = selfTest }
      length (scClusters (wSc w)) `seq` pure w             -- 最初の並べ方は起動のときに計算しておく
  , skStep  = \_ _ w -> pure (stepPend w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = let w = World 0.12 5 0.004 True 3 0.5 0.55 Nothing (Scene (Table [] V.empty U.empty) V.empty U.empty U.empty []) Nothing []
         in w { wSc = analyse (makeTable (wNObj w) (wSeedNo w) (wNoise w)) (wJoinR w) }

-- ★ 机の上の物：箱・円柱・球を重ならないように置いて、表面に点をまく
makeTable :: Int -> Int -> Double -> Table
makeTable cnt sd sig = withSeed sd $ do
  let place objs tries = if length objs >= cnt || tries >= (500 :: Int) then pure objs else do
        k <- rndInt 0 2
        x <- rndIn (-1.3) 1.3
        z <- rndIn (-0.9) 0.9
        s <- rndIn 0.15 0.28
        h <- rndIn 0.2 0.5
        let o = Obj k x z s h
        place (if all (\q -> hypot (oX q - x) (oZ q - z) > oS q + s + 0.3) objs then objs ++ [o] else objs) (tries + 1)
  objs <- place [] 0
  let add (P3 a b c) idn = do { na <- randn; nb <- randn; nc <- randn; pure (P3 (a + sig * na) (b + sig * nb) (c + sig * nc), idn) }
      visible (P3 a _ c) o = if oKind o == 1 || oKind o == 2 then hypot (a - oX o) (c - oZ o) > oS o
                             else max (abs (a - oX o)) (abs (c - oZ o)) > oS o
  tab <- foldlR (\acc _ -> do                 -- 机の面（物の下は見えない）
                   a <- rndIn (-1.8) 1.8
                   c <- rndIn (-1.3) 1.3
                   let p = P3 a 0 c
                   if all (visible p) objs then (: acc) <$> add p (-1) else pure acc) [] [1 .. 1500 :: Int]
  obPts <- foldlR (\acc (idn, o) -> foldlR (\acc2 _ -> do
                   u <- rnd
                   v <- rnd
                   w <- rnd
                   let s = oS o
                       h = oH o
                       p = case oKind o of
                         0 -> let f = floorI (u * 5)          -- 箱：上の面と 4 つの横の面
                                  a = (2 * v - 1) * s
                                  b = w
                              in case f of
                                   0 -> P3 (oX o + a) h (oZ o + (2 * w - 1) * s)
                                   1 -> P3 (oX o + s) (b * h) (oZ o + a)
                                   2 -> P3 (oX o - s) (b * h) (oZ o + a)
                                   3 -> P3 (oX o + a) (b * h) (oZ o + s)
                                   _ -> P3 (oX o + a) (b * h) (oZ o - s)
                         1 -> let th = 2 * pi * u             -- 円柱
                              in if v < 0.3 then P3 (oX o + s * sqrt w * cos th) h (oZ o + s * sqrt w * sin th)
                                 else P3 (oX o + s * cos th) (w * h) (oZ o + s * sin th)
                         _ -> let th = 2 * pi * u             -- 球（机にのっている）
                                  ph = acos (1 - 2 * v)
                              in P3 (oX o + s * sin ph * cos th) (s + s * cos ph) (oZ o + s * sin ph * sin th)
                   (: acc2) <$> add p idn) acc [1 .. 260 :: Int]) [] (zip [0 ..] objs)
  let allP = reverse tab ++ reverse obPts
  pure (Table objs (V.fromList (map fst allP)) (U.fromList (map snd allP)))

-- ---- 速い近傍さがし（道具の buildHash・nearby・estimateNormals と同じ結果。升目の番号を 1 つの整数にして IntMap で引く）
data FHash = FHash (IM.IntMap [Int]) !Double

cellKey :: Int -> Int -> Int -> Int
cellKey a b c = ((a + 4096) * 8192 + (b + 4096)) * 8192 + (c + 4096)

buildHashF :: V.Vector P3 -> Double -> FHash
buildHashF pts cell = FHash (IM.map reverse (V.ifoldl' (\h i p -> let (a, b, c) = cellOf cell p in IM.insertWith (++) (cellKey a b c) [i] h) IM.empty pts)) cell

nearbyF :: FHash -> P3 -> Double -> [Int]
nearbyF (FHash h c) p rad =
  let n = ceilI (rad / c)
      (ix, iy, iz) = cellOf c p
  in concat [ IM.findWithDefault [] (cellKey (ix + a) (iy + b) (iz + d)) h | a <- [-n .. n], b <- [-n .. n], d <- [-n .. n] ]

-- Math.hypot(x, y, z) と同じ計算（リストを作らない版）
hyp3 :: Double -> Double -> Double -> Double
hyp3 x y z =
  let ax = abs x; ay = abs y; az = abs z
      mx = max ax (max ay az)
      add (!sm, !cc) v = let nn = v / mx; su = nn * nn - cc; pp = sm + su in (pp, (pp - sm) - su)
      (s, _) = add (add (add (0, 0) ax) ay) az
  in if isNaN x || isNaN y || isNaN z then hypotJs [x, y, z] else if mx == 0 then 0 else sqrt s * mx

dist3 :: P3 -> P3 -> Double
dist3 (P3 a b c) (P3 d e f) = hyp3 (a - d) (b - e) (c - f)

-- 3×3 のヤコビ法（道具の jacobiEig と同じ計算を、9 個の数の配列で）→ いちばん小さい固有値の固有ベクトル
jacobiMin3 :: U.Vector Double -> P3
jacobiMin3 a0 = finish (go (0 :: Int) a0 (U.fromList [1, 0, 0, 0, 1, 0, 0, 0, 1]))
  where
    ix i j = i * 3 + j
    go sw a v
      | sw >= 60 = (a, v)
      | otherwise =
          let e i j = a U.! ix i j
              off = ((0 + e 0 1 * e 0 1) + e 0 2 * e 0 2) + e 1 2 * e 1 2
          in if off < 1e-30 then (a, v)
             else let (a', v') = foldl' rot (a, v) [(0, 1), (0, 2), (1, 2)] in go (sw + 1) a' v'
    rot (a, v) (p, q) =
      let apq = a U.! ix p q
          app = a U.! ix p p
          aqq = a U.! ix q q
          th = (aqq - app) / (2 * apq)
          sg = if th == 0 || isNaN th then 1 else signum th
          tt = sg / (abs th + sqrt (th * th + 1))
          c = 1 / sqrt (tt * tt + 1)
          sn = tt * c
          colOp m = U.generate 9 (\k -> let (r, j) = k `divMod` 3
                                            mp = m U.! ix r p
                                            mq = m U.! ix r q
                                        in if j == p then c * mp - sn * mq else if j == q then sn * mp + c * mq else m U.! k)
          rowOp m = U.generate 9 (\k -> let (r, j) = k `divMod` 3
                                            mp = m U.! ix p j
                                            mq = m U.! ix q j
                                        in if r == p then c * mp - sn * mq else if r == q then sn * mp + c * mq else m U.! k)
      in if abs apq < 1e-300 then (a, v) else (rowOp (colOp a), colOp v)
    finish (a, v) =
      let dg i = a U.! ix i i
          idx = sortBy (\i j -> compare (dg j) (dg i)) [0, 1, 2 :: Int]
          k = at' idx 2 0
      in P3 (v U.! ix 0 k) (v U.! ix 1 k) (v U.! ix 2 k)

-- 点の集まりの PCA の法線（道具の pcaNormal と同じ計算）
pcaNormal3 :: [P3] -> P3
pcaNormal3 pts =
  let m = vMul (foldl' vAdd (P3 0 0 0) pts) (1 / max 1 (i2d (length pts)))
      addCov c p = let P3 d0 d1 d2 = vSub p m
                       d = U.fromList [d0, d1, d2]
                   in U.imap (\k x -> x + (d U.! (k `div` 3)) * (d U.! (k `mod` 3))) c
      cov = foldl' addCov (U.replicate 9 0) pts
  in jacobiMin3 cov

-- 距離の小さい順に k 個（同じ距離なら先に来たもの。安定な並べかえの先頭 k 個と同じ）
smallestK :: Int -> [(Double, Int)] -> [(Double, Int)]
smallestK k = foldl' ins []
  where
    ins acc x = take k (insertStable x acc)
    insertStable x [] = [x]
    insertStable x (y : ys) = if fst x < fst y then x : y : ys else y : insertStable x ys

-- 法線（道具の estimateNormals と同じ計算）
estimateNormalsF :: V.Vector P3 -> FHash -> Int -> P3 -> V.Vector P3
estimateNormalsF pts hs _ _ = V.generate (V.length pts) (normalAt hs pts)

-- i 番目の点の法線：近くの knn 個の PCA。センサのいる側 (0, 3, −3) を向くようにそろえる
normalAt :: FHash -> V.Vector P3 -> Int -> P3
normalAt hs@(FHash _ cell) pts i =
  let p = pts V.! i
      eye = P3 0 3 (-3)
      cand = map snd (smallestK knn [ (dist3 (pts V.! j) p, j) | j <- nearbyF hs p cell ])
      nv = pcaNormal3 (map (pts V.!) cand)
  in if length cand < 3 then P3 0 1 0 else if vDot nv (vSub eye p) < 0 then vMul nv (-1) else nv

-- ★ ユークリッド・クラスタリング：半径 r 以内でつながっている点を、順にたどって 1 つにまとめる
euclidClusters :: V.Vector P3 -> U.Vector Bool -> Double -> Int -> (U.Vector Int, [[Int]])
euclidClusters pts keep rad minSize =
  let n = V.length pts
      hs = buildHashF pts rad
      clusters = runST $ do
        lab <- UM.replicate n (-1 :: Int)
        let grow _ [] mem = pure (reverse mem)
            grow idn (i : stack) mem = do
              let cand = nearbyF hs (pts V.! i) rad
              stack' <- foldl' (\mst j -> do
                                  st <- mst
                                  lj <- UM.read lab j
                                  if keep U.! j && lj < 0 && dist3 (pts V.! j) (pts V.! i) <= rad
                                    then do { UM.write lab j idn; pure (j : st) } else pure st) (pure stack) cand
              grow idn stack' (i : mem)
            go s acc
              | s >= n = pure (reverse acc)
              | otherwise = do
                  ls <- UM.read lab s
                  if not (keep U.! s) || ls >= 0 then go (s + 1) acc else do
                    let idn = length acc
                    UM.write lab s idn
                    mem <- grow idn [s] []
                    go (s + 1) (mem : acc)
        go 0 []
      big = filter (\c -> length c >= minSize) clusters
      fin = U.replicate n (-1) U.// concat [ [ (i, k) | i <- c ] | (k, c) <- zip [0 ..] big ]
  in (fin, big)

analyse :: Table -> Double -> Scene
analyse tb rad =
  let pts = tbPts tb
      hs = buildHashF pts 0.16
  in finishScene tb (estimateNormalsF pts hs knn (P3 0 3 (-3))) rad

-- 法線から：机の面を取り、残りをまとめる
finishScene :: Table -> V.Vector P3 -> Double -> Scene
finishScene tb nrm rad =
  let pts = tbPts tb
      isFloor = U.generate (V.length pts) (\i -> abs (py3 (nrm V.! i)) > 0.9 && py3 (pts V.! i) < 0.03)   -- ★ 床の規則：法線が上向き、高さ 3 cm 未満
      (lab, cl) = euclidClusters pts (U.map not isFloor) rad 15
  in Scene tb nrm isFloor lab cl

-- 法線の計算は重いので、1 フレームに chunkN 点ずつ進める（p5.js 版は 1 回で全部）
data Pend = Pend { pdTb :: Table, pdHs :: FHash, pdDone :: [V.Vector P3], pdNext :: !Int }

chunkN :: Int
chunkN = 500

rebuild :: World -> World
rebuild w = let tb = makeTable (wNObj w) (wSeedNo w) (wNoise w)
            in w { wPend = Just (Pend tb (buildHashF (tbPts tb) 0.16) [] 0) }

-- 半径 r だけ変えたとき：点と法線は同じなので、まとめ直すだけ
recluster :: World -> World
recluster w = case wPend w of
  Just _ -> w
  Nothing -> let sc = wSc w in w { wSc = finishScene (scTb sc) (scNrm sc) (wJoinR w) }

stepPend :: World -> World
stepPend w = case wPend w of
  Nothing -> w
  Just pd ->
    let pts = tbPts (pdTb pd)
        n = V.length pts
        k0 = pdNext pd
        k1 = min n (k0 + chunkN)
        chunk = V.fromList (forceP [ normalAt (pdHs pd) pts i | i <- [k0 .. k1 - 1] ])
        done = pdDone pd ++ [chunk]
    in chunk `seq` if k1 >= n then w { wPend = Nothing, wSc = finishScene (pdTb pd) (V.concat done) (wJoinR w) }
                  else w { wPend = Just pd { pdDone = done, pdNext = k1 } }

forceP :: [P3] -> [P3]
forceP xs = foldl' (flip seq) () xs `seq` xs

-- ---- 描く
draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Normals and segmentation: count the objects on a table from a point cloud"
      ("Left/Right join radius r = " ++ fmtN (wJoinR w * 100) 0 ++ " cm   Up/Down objects " ++ show (wNObj w) ++ "   N normals "
       ++ (if wShowN w then "ON" else "OFF") ++ "   G noise " ++ fmtN (wNoise w * 1000) 0 ++ " mm   R rearrange   drag to rotate")
  , Pictures [ Pictures [ Color (col c) (circleAt sx sy (if fl then 3 else 4))
                        , if wShowN w && i `mod` 4 == 0
                            then case viewPt vw (vAdd (pts V.! i) (vMul (scNrm sc V.! i) 0.08)) of
                                   Just (ex, ey, _) -> Color (colA 150 c) (lineW 1 (sx, sy) (ex, ey))
                                   Nothing -> Blank
                            else Blank ]
             | (sx, sy, _, i) <- order
             , let fl = scFloor sc U.! i
                   lb = scLab sc U.! i
                   c = if fl then linec else if lb >= 0 then clCol lb else (255, 255, 255) ]
  , Pictures [ let m = vMul (foldl' (\a i -> vAdd a (pts V.! i)) (P3 0 0 0) c) (1 / i2d (length c))   -- 番号
                   top = maxOr 0 (map (\i -> py3 (pts V.! i)) c)
               in case viewPt vw (P3 (px3 m) (top + 0.12) (pz3 m)) of
                    Just (sx, sy, _) -> sayM (show (k + 1)) sx sy 16 (col (clCol k))
                    Nothing -> Blank
             | (k, c) <- zip [0 :: Int ..] (scClusters sc), not (null c) ]
  -- ---- 右：数える
  , note ("Objects found: " ++ show cnt) rx ry ink 22
  , note ("Really placed: " ++ show truth ++ "   " ++ (if cnt == truth then "✓ counted right" else "✗ wrong count")) rx (ry + 30) (if cnt == truth then lid else coral) 15
  , Pictures [ Pictures [ Color (col (clCol k)) (rectTL rx (ry + 54 + i2f k * 22) 14 14)
                        , note ("Object " ++ show (k + 1) ++ ": " ++ show (length c) ++ " pts, height " ++ fmtN (maxOr 0 (map (\i -> py3 (pts V.! i)) c) * 100) 0 ++ " cm") (rx + 22) (ry + 66 + i2f k * 22) ink 14 ]
             | (k, c) <- zip [0 :: Int ..] (take 8 (scClusters sc)) ]
  , case wPend w of
      Just pd -> note ("computing normals " ++ show (pdNext pd) ++ " / " ++ show (V.length (tbPts (pdTb pd))) ++ " ...") rx (ry - 40) amb 14
      Nothing -> Blank
  , note ("Gray = table points: " ++ show nf) rx ty dimc 14
  , note "(normal up AND height < 3 cm)" rx (ty + 20) dimc 14
  , note ("Lines = normals (PCA, " ++ show knn ++ " nearest)") rx (ty + 42) dimc 14
  , note "Small r splits one object into pieces," rx (ty + 74) dimc 14
  , note "large r merges close objects" rx (ty + 94) dimc 14
  , note "Low parts of box sides point" rx (ty + 124) dimc 14
  , note "sideways: not taken as table" rx (ty + 144) dimc 14
  , drawSelfTest env (wTest w) ]
  where
    sc = wSc w
    pts = tbPts (scTb sc)
    ww = envW env
    hh = envH env
    vw = makeView (wYaw w) (wPitch w) 5.2 (realToFrac (min ww hh) * 1.05) (realToFrac ww * 0.36) (realToFrac hh * 0.55) (P3 0 0.15 0)
    order = depthSort (\(_, _, z, _) -> negate z) [ (sx, sy, z, i) | (i, p) <- zip [0 ..] (V.toList pts), Just (sx, sy, z) <- [viewPt vw p] ]
    rx = ww * 0.68
    ry = 130
    cnt = length (scClusters sc)
    truth = length (tbObjs (scTb sc))
    ty = ry + 250
    nf = U.length (U.filter id (scFloor sc))

-- ---- 操作
event :: Env -> Event -> World -> IO World
event env ev w = pure $ case ev of
  EventKey (MouseButton LeftButton) Down _ pos -> let (mx, my) = toP5 env pos in w { wDrag = Just (mx, my, wYaw w, wPitch w) }
  EventMotion pos -> case wDrag w of
    Just (x0, y0, yw0, pt0) -> let (mx, my) = toP5 env pos
                               in w { wYaw = yw0 + realToFrac (mx - x0) * 0.008, wPitch = clampv (pt0 + realToFrac (my - y0) * 0.006) 0 1.5 }
    Nothing -> w
  EventKey (MouseButton LeftButton) Up _ _ -> w { wDrag = Nothing }
  EventKey (SpecialKey KeyRight) Down _ _ -> recluster w { wJoinR = min 0.5 (i2d (jsRound ((wJoinR w + 0.02) * 100)) / 100) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> recluster w { wJoinR = max 0.02 (i2d (jsRound ((wJoinR w - 0.02) * 100)) / 100) }
  EventKey (SpecialKey KeyUp) Down _ _ -> rebuild w { wNObj = min 7 (wNObj w + 1) }
  EventKey (SpecialKey KeyDown) Down _ _ -> rebuild w { wNObj = max 1 (wNObj w - 1) }
  EventKey (Char c) Down _ _
    | c `elem` "gG" -> rebuild w { wNoise = if wNoise w == 0 then 0.004 else if wNoise w == 0.004 then 0.012 else 0 }
    | c `elem` "rR" -> rebuild w { wSeedNo = wSeedNo w + 1 }
    | c `elem` "nN" -> w { wShowN = not (wShowN w) }
  _ -> w

-- ---------- やってみよう ----------
-- 1. r を 2 cm にすると、物は何個に数えられる？ 40 cm では？
-- 2. G でノイズを 12 mm にすると、机の面の判定（灰色）はどう変わる？
-- 3. knn を 4 にすると法線はどうなる？ 40 では？（少ないとノイズに弱く、多いと角がまるくなる）
-- 4. 2 つの物をくっつけて置くと、距離だけでは分けられない。どんな手がかりを足せばよい？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("ぴったり平らな面：どの点の法線も ±n（1e-9）", worst < 1e-9)
  , ("ヤコビ法：固有値と固有ベクトルから共分散行列を作り直せる（1e-12）", rec < 1e-12 && ev0 >= ev1 && ev1 >= ev2)
  , ("球の表面：法線は中心を通る向き（± を問わない。平均のずれ " ++ fmtN bw 1 ++ "° < 5°。曲がった面なので少しずれる）", bw < 5)
  , ("机の上の 5 個（並べ方 4 通り）：数えた数 = 置いた数（" ++ show okCnt ++ " / 4）", okCnt == 4)
  , ("机の面の点の " ++ show (jsRound ((100 * i2d flOk) / i2d fl)) ++ "% を机と判定（> 85%。物のすぐそばは法線が傾く）、物の点を机とまちがえたのは "
       ++ fmtN ((100 * i2d obF) / i2d ob) 1 ++ "%（< 3%）", i2d flOk / i2d fl > 0.85 && i2d obF / i2d ob < 0.03)
  , ("どのまとまりも 1 つの物だけの点（＋ふちの机の点）でできていて、物と 1 対 1", all (\(ks, m, n) -> length ks == 1 && i2d m > 0.6 * i2d n) major
       && length (foldr (\k acc -> if k `elem` acc then acc else k : acc) [] (map (\(ks, _, _) -> headOr (-1) ks) major)) == length (tbObjs tb))
  , ("半径をとても小さく（5 mm）すると、物がばらばらになって正しく数えられない", length (scClusters (analyse tb 0.005)) /= length (tbObjs tb)) ]
  where
    n0 = vUnit (P3 0.3 1 (-0.2))
    ex = vUnit (vCross n0 (P3 0 0 1))
    ez = vCross ex n0
    (flat, ball) = withSeed 720 $ do
      fl' <- replicateR 300 (do { a <- rndIn (-1) 1; b <- rndIn (-1) 1; pure (vAdd (vMul ex a) (vMul ez b)) })
      bl <- replicateR 600 (do
              u <- rnd
              v <- rnd
              let th = 2 * pi * u
                  ph = acos (1 - 2 * v)
              pure (P3 (0.3 * sin ph * cos th) (1 + 0.3 * cos ph) (0.3 * sin ph * sin th)))
      pure (V.fromList fl', V.fromList bl)
    fn = estimateNormalsF flat (buildHashF flat 0.16) knn (P3 0 3 (-3))
    worst = V.foldl' (\a n -> maxN a (1 - abs (vDot n n0))) 0 fn
    cm = [[2, 0.3, 0.1], [0.3, 1, -0.2], [0.1, -0.2, 0.5]]
    (vals, vecs) = jacobiEig cm
    ev k = at' vals k 0
    (ev0, ev1, ev2) = (ev 0, ev 1, ev 2)
    rec = foldl' maxN 0 [ abs (foldl' (\s k -> s + ev k * at' (at' vecs k []) i 0 * at' (at' vecs k []) j 0) 0 [0 .. 2] - at' (at' cm i []) j 0) | i <- [0 .. 2], j <- [0 .. 2] ]
    bn = estimateNormalsF ball (buildHashF ball 0.16) knn (P3 0 3 (-3))
    nb = i2d (V.length ball)
    bw = foldl' (\s (p, n) -> s + (acos (clampv (abs (vDot n (vUnit (vSub p (P3 0 1 0))))) 0 1) * 180) / pi / nb) 0 (zip (V.toList ball) (V.toList bn))
    okCnt = length [ () | sd <- [1 .. 4], let t = makeTable 5 sd 0.004, length (scClusters (analyse t 0.12)) == length (tbObjs t) ]
    tb = makeTable 5 1 0.004
    an = analyse tb 0.12
    srcs = U.toList (tbSrc tb)
    fls = U.toList (scFloor an)
    fl = length (filter (< 0) srcs)
    flOk = length [ () | (s, f) <- zip srcs fls, s < 0, f ]
    ob = length (filter (>= 0) srcs)
    obF = length [ () | (s, f) <- zip srcs fls, s >= 0, f ]
    major = [ let ids = [ tbSrc tb U.! i | i <- c, tbSrc tb U.! i >= 0 ]
                  ks = foldl' (\acc k -> if k `elem` acc then acc else acc ++ [k]) [] ids
                  m = maxOr 0 [ length (filter (== k) ids) | k <- ks ]
              in (ks, m, length c)
            | c <- scClusters an ]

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

-- ---- 近くの点をさがす道具（升目に分けたハッシュ）と、PCA による法線
data Hash = Hash { hsMap :: M.Map (Int, Int, Int) [Int], hsCell :: !Double }

cellOf :: Double -> P3 -> (Int, Int, Int)
cellOf c (P3 x y z) = (floorI (x / c), floorI (y / c), floorI (z / c))

buildHash :: V.Vector P3 -> Double -> Hash
buildHash pts cell = Hash (M.map reverse (V.ifoldl' (\h i p -> M.insertWith (++) (cellOf cell p) [i] h) M.empty pts)) cell

-- 半径 rad のまわりの升目に入っている点の番号（候補）
nearby :: Hash -> P3 -> Double -> [Int]
nearby hs p rad =
  let c = hsCell hs
      n = ceilI (rad / c)
      (ix, iy, iz) = cellOf c p
  in concat [ M.findWithDefault [] (ix + a, iy + b, iz + d) (hsMap hs) | a <- [-n .. n], b <- [-n .. n], d <- [-n .. n] ]

-- ★ 法線：近くの kn 個の点の PCA → いちばん小さい固有値の向き。センサのいる側（eye）を向くように向きをそろえる
estimateNormals :: V.Vector P3 -> Hash -> Int -> P3 -> V.Vector P3
estimateNormals pts hs kn eye = V.map one pts
  where
    one p =
      let cand = map snd (take kn (sortBy (\x y -> compare (fst x) (fst y)) [ (vLen (vSub (pts V.! i) p), i) | i <- nearby hs p (hsCell hs) ]))
          (nv, _, _) = pcaNormal (map (pts V.!) cand)
      in if length cand < 3 then P3 0 1 0 else if vDot nv (vSub eye p) < 0 then vMul nv (-1) else nv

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
