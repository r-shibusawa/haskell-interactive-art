-- ============================================
-- 71-07 回転をどう表すか ─ 学習しやすい回転の表し方
-- 同じ「回転」を、オイラー角（3 つ）・軸角（3 つ）・四元数（4 つ）・6D（2 本のベクトル → グラム-シュミット）で表し、
-- 小さな MLP（9 → 32 → 32 → 表し方の数）に「回転行列 → その表し方」を学ばせて、角度の誤差をくらべる
-- オイラー角・軸角・四元数（w ≥ 0 を選ぶ）は、どこかで値が「飛ぶ」（不連続）。6D は飛ばないので、誤差がずっと小さい
-- 四元数そのもの（q と −q は同じ回転、slerp など）はシリーズ 57
-- 操作：スペース 学習を止める/再開 / N 別の例を見る / R 学びなおし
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
import Control.Monad (forM_)
import Control.Monad.ST (ST, runST)
import Data.List (sort)
import qualified Data.Vector.Unboxed.Mutable as MU
hid :: Int
hid = 32                                      -- ★ 隠れ層の幅

batch, stepsPerFrame, maxSteps :: Int
batch = 32                                    -- ★ 1 回の学習で使う回転の数
stepsPerFrame = 3                             -- ★ 1 フレームに何回学ぶか（表し方ごと）
maxSteps = 4000

-- 表し方：名前、数の個数、表す（行列 → 数）、もどす（数 → 行列）、色、ひとこと
data Rep = Rep { rName :: String, rDims :: Int, rEnc :: Mat -> [Double], rDec :: [Double] -> Mat, rCol :: RGB, rNote :: String }

reps :: [Rep]
reps =
  [ Rep "Euler angles" 3 matToEuler eulerToMat plum "3 nums: jump at +-180 deg"
  , Rep "Axis-angle (rot. vector)" 3 matToAa aaToMat gold "3 nums: axis flips at 180 deg"
  , Rep "Quaternion (w >= 0)" 4 matToQuat quatToMat steel "4 nums: q -> -q jump at w = 0"
  , Rep "6D (two columns)" 6 matToSix sixToMat orng "6 nums: no jumps (continuous)" ]

-- 表し方ごとの学習のようす
data Learner = Learner
  { lRep    :: Rep
  , lNet    :: !Net
  , lOpt    :: !Adam
  , lSteps  :: !Int
  , lLosses :: [Double]                       -- 10 回ごとの損失
  , lErrs   :: [Double]                       -- テストの 300 個の角度の誤差（度）
  , lMean, lP95, lWorst :: !Double }

data World = World
  { wLs       :: [Learner]
  , wTestSet  :: [Mat]
  , wTraining :: !Bool
  , wSample   :: !Int
  , wEvalTick :: !Int
  , wRng      :: !Rng
  , wTest     :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "71-07 Rotations for learning" (World [] [] True 0 0 (rngOf 77) []))
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      let w = resetAll (World [] [] True 0 0 (rngOf 77) selfTest)
      forceWorld w `seq` pure w
  , skStep  = \_ _ w -> pure (step w)
  , skDraw  = draw
  , skEvent = event }

-- 一様な乱数の回転（四元数 w x y z）
randRotQ :: R [Double]
randRotQ = do
  u1 <- rnd
  u2 <- rnd
  u3 <- rnd
  let a = sqrt (1 - u1)
      b = sqrt u1
  pure [a * sin (2 * pi * u2), a * cos (2 * pi * u2), b * sin (2 * pi * u3), b * cos (2 * pi * u3)]

e3 :: Mat -> Int -> Int -> Double
e3 m i j = at' (at' m i []) j 0

orOne :: Double -> Double                     -- JavaScript の「n || 1」（0 か NaN なら 1）
orOne n = if n == 0 || isNaN n then 1 else n

quatToMat :: [Double] -> Mat
quatToMat q = case q of
  [q0, q1, q2, q3] ->
    let n = orOne (hypotJs q)
        w = q0 / n
        x = q1 / n
        y = q2 / n
        z = q3 / n
    in [ [1 - 2 * (y * y + z * z), 2 * (x * y - w * z), 2 * (x * z + w * y)]
       , [2 * (x * y + w * z), 1 - 2 * (x * x + z * z), 2 * (y * z - w * x)]
       , [2 * (x * z - w * y), 2 * (y * z + w * x), 1 - 2 * (x * x + y * y)] ]
  _ -> eyeM 3

-- w ≥ 0 の側を選ぶ（ここで不連続になる）
matToQuat :: Mat -> [Double]
matToQuat m =
  let e = e3 m
      tr = e 0 0 + e 1 1 + e 2 2
      q0 | tr > 0 = let s = sqrt (tr + 1) * 2 in [0.25 * s, (e 2 1 - e 1 2) / s, (e 0 2 - e 2 0) / s, (e 1 0 - e 0 1) / s]
         | e 0 0 > e 1 1 && e 0 0 > e 2 2 = let s = sqrt (1 + e 0 0 - e 1 1 - e 2 2) * 2 in [(e 2 1 - e 1 2) / s, 0.25 * s, (e 0 1 + e 1 0) / s, (e 0 2 + e 2 0) / s]
         | e 1 1 > e 2 2 = let s = sqrt (1 + e 1 1 - e 0 0 - e 2 2) * 2 in [(e 0 2 - e 2 0) / s, (e 0 1 + e 1 0) / s, 0.25 * s, (e 1 2 + e 2 1) / s]
         | otherwise = let s = sqrt (1 + e 2 2 - e 0 0 - e 1 1) * 2 in [(e 1 0 - e 0 1) / s, (e 0 2 + e 2 0) / s, (e 1 2 + e 2 1) / s, 0.25 * s]
      q = if headOr 0 q0 < 0 then map negate q0 else q0
      n = hypotJs q
  in map (/ n) q

-- R = Rz(yaw) Ry(pitch) Rx(roll)
eulerToMat :: [Double] -> Mat
eulerToMat e =
  let y = at' e 0 0
      p = at' e 1 0
      r = at' e 2 0
      cy = cos y; sy = sin y; cp = cos p; sp = sin p; cr = cos r; sr = sin r
  in [[cy * cp, cy * sp * sr - sy * cr, cy * sp * cr + sy * sr], [sy * cp, sy * sp * sr + cy * cr, sy * sp * cr - cy * sr], [-sp, cp * sr, cp * cr]]

matToEuler :: Mat -> [Double]
matToEuler m = let p = asin (clampv (-(e3 m 2 0)) (-1) 1) in [atan2 (e3 m 1 0) (e3 m 0 0), p, atan2 (e3 m 2 1) (e3 m 2 2)]

aaToMat :: [Double] -> Mat
aaToMat v =
  let th = hypotJs (take 3 v)
      h = th / 2
      s = sin h / th
  in if th < 1e-12 then eyeM 3 else quatToMat [cos h, at' v 0 0 * s, at' v 1 0 * s, at' v 2 0 * s]

matToAa :: Mat -> [Double]
matToAa m =
  let q = matToQuat m
      q0 = at' q 0 0
      th = 2 * acos (clampv q0 (-1) 1)
      s = sqrt (max 0 (1 - q0 * q0))
  in if s < 1e-9 then [0, 0, 0] else [at' q 1 0 / s * th, at' q 2 0 / s * th, at' q 3 0 / s * th]

-- 6D：2 本のベクトル a, b → グラム-シュミット → 3 本目は外積
sixToMat :: [Double] -> Mat
sixToMat v =
  let a0 = take 3 v
      b0 = take 3 (drop 3 v)
      na = orOne (hypotJs a0)
      a = map (/ na) a0
      ai i = at' a i 0
      d = ai 0 * at' b0 0 0 + ai 1 * at' b0 1 0 + ai 2 * at' b0 2 0
      b1 = [ x - d * ai i | (i, x) <- zip [0 ..] b0 ]
      nb1 = hypotJs b1
      (b2, nb) = if nb1 < 1e-9
                   then let bb = if abs (ai 0) < 0.9 then [1 - ai 0 * ai 0, -(ai 0) * ai 1, -(ai 0) * ai 2] else [-(ai 1) * ai 0, 1 - ai 1 * ai 1, -(ai 1) * ai 2]
                        in (bb, hypotJs bb)
                   else (b1, nb1)
      b = map (/ nb) b2
      bi i = at' b i 0
      c = [ai 1 * bi 2 - ai 2 * bi 1, ai 2 * bi 0 - ai 0 * bi 2, ai 0 * bi 1 - ai 1 * bi 0]
      ci i = at' c i 0
  in [[ai 0, bi 0, ci 0], [ai 1, bi 1, ci 1], [ai 2, bi 2, ci 2]]

matToSix :: Mat -> [Double]
matToSix m = [e3 m 0 0, e3 m 1 0, e3 m 2 0, e3 m 0 1, e3 m 1 1, e3 m 2 1]

-- 2 つの回転の間の角度（rad）
geoAngle :: Mat -> Mat -> Double
geoAngle a b = let t = foldl' (+) 0 [ e3 a i j * e3 b i j | i <- [0 .. 2], j <- [0 .. 2] ] in acos (clampv ((t - 1) / 2) (-1) 1)

-- ★ 速い版の「損失と勾配」（道具の mlpLossGrad と同じ計算・同じ足す順番。勾配の箱を 1 つだけ作って書きこむ）
fastLossGrad :: Net -> [U.Vector Double] -> [U.Vector Double] -> (Double, Grad)
fastLossGrad net xs ys = runST $ do
  let n = i2d (length xs)
      dims = zip (nSizes net) (drop 1 (nSizes net))
  gws <- mapM (\w -> MU.replicate (U.length w) 0) (nW net)
  gbs <- mapM (\b -> MU.replicate (U.length b) 0) (nB net)
  let layers = zip4' [0 :: Int ..] (zip (nW net) gws) gbs dims
      one !loss (x, y) = do
        let hs = fastForward net x
            o = lastOr U.empty hs
            es = U.zipWith (-) o y
            loss' = U.foldl' (\s e -> s + 0.5 * e * e) loss es
            d0 = U.map (/ n) es
            back d (l, (w, gw), gb, (nin, nout)) = do
              let h = at' hs l U.empty
              addOuter gw gb d h nin nout
              pure (U.generate nin (\i -> let sm = colDot w d i nin nout in if l > 0 then sm * (1 - U.unsafeIndex h i * U.unsafeIndex h i) else sm))
        _ <- foldlM' back d0 (reverse layers)
        pure loss'
      foldlM' f z0 ls = case ls of
        [] -> pure z0
        (a : as) -> f z0 a >>= \z' -> z' `seq` foldlM' f z' as
  loss <- foldlM' one 0 (zip xs ys)
  gw' <- mapM U.freeze gws
  gb' <- mapM U.freeze gbs
  pure (loss / n, Grad gw' gb')

-- gb_j += d_j、gw(j·入力 + i) += d_j h_i（j, i の順）
addOuter :: MU.MVector s Double -> MU.MVector s Double -> U.Vector Double -> U.Vector Double -> Int -> Int -> ST s ()
addOuter gw gb d h !nin !nout = goJ 0
  where
    goJ !j = if j >= nout then pure () else do
      let dj = U.unsafeIndex d j
          r = j * nin
          goI !i = if i >= nin then pure () else do
            MU.unsafeModify gw (+ dj * U.unsafeIndex h i) (r + i)
            goI (i + 1)
      MU.unsafeModify gb (+ dj) j
      goI 0
      goJ (j + 1)

-- Σ_j d_j w(j·入力 + i)（j の順に足す）
colDot :: U.Vector Double -> U.Vector Double -> Int -> Int -> Int -> Double
colDot w d !i !nin !nout = go 0 0
  where
    go !j !acc = if j >= nout then acc else go (j + 1) (acc + U.unsafeIndex d j * U.unsafeIndex w (j * nin + i))

-- 速い版の前向き（道具の mlpForward と同じ計算）
fastForward :: Net -> U.Vector Double -> [U.Vector Double]
fastForward net x = go x (zip4' [0 :: Int ..] (nW net) (nB net) (zip (nSizes net) (drop 1 (nSizes net))))
  where
    nl = length (nW net)
    go h [] = [h]
    go h ((l, w, b, (nin, nout)) : rest) =
      let o = layerOut (l == nl - 1) nin nout w b h
      in o `seq` (h : go o rest)

-- 1 つの層：o_j = b_j + Σ_i w(j·入力 + i) h_i（最後の層以外は tanh）
layerOut :: Bool -> Int -> Int -> U.Vector Double -> U.Vector Double -> U.Vector Double -> U.Vector Double
layerOut lastL !nin !nout w b h = U.generate nout (\j -> let sm = dotRow w h (j * nin) nin (U.unsafeIndex b j) in if lastL then sm else tanh sm)

dotRow :: U.Vector Double -> U.Vector Double -> Int -> Int -> Double -> Double
dotRow w h !r !nin = go 0
  where
    go !i !acc = if i >= nin then acc else go (i + 1) (acc + U.unsafeIndex w (r + i) * U.unsafeIndex h i)

flatV :: Mat -> U.Vector Double
flatV = U.fromList . concat

forceNet :: Net -> ()
forceNet n = foldr seq () (nW n) `seq` foldr seq () (nB n)

forceAdam :: Adam -> ()
forceAdam (Adam _ m v) = foldr seq () (gW m) `seq` foldr seq () (gB m) `seq` foldr seq () (gW v) `seq` foldr seq () (gB v)

forceWorld :: World -> ()
forceWorld w = foldr (\l u -> forceNet (lNet l) `seq` forceAdam (lOpt l) `seq` lWorst l `seq` u) () (wLs w)

-- テスト用の 300 個の回転と、4 つのネット（乱数を引く順番は p5.js 版と同じ）
resetAll :: World -> World
resetAll w =
  let ((ts, nets), g) = runWith (wRng w) $ do
        t <- replicateR 300 (fmap quatToMat randRotQ)
        ns <- mapM (\r -> mlpNew [9, hid, hid, rDims r]) reps
        pure (t, ns)
      ls = [ Learner r n (adamNew n) 0 [] [] 0 0 0 | (r, n) <- zip reps nets ]
  in w { wTestSet = ts, wLs = map (evalOne ts) ls, wRng = g }

-- ★ 1 回の学習：乱数の回転 32 個 → 入力 = 回転行列の 9 つの数、正解 = その表し方
trainOne :: Learner -> R Learner
trainOne o = do
  ms <- replicateR batch (fmap quatToMat randRotQ)
  let xs = map flatV ms
      ys = map (U.fromList . rEnc (lRep o)) ms
      (loss, g) = fastLossGrad (lNet o) xs ys
      lr = if i2d (lSteps o) < i2d maxSteps * 0.7 then 3e-3 else 1e-3
      (net', opt') = adamStep (lNet o) g (lOpt o) lr
      st = lSteps o + 1
  forceNet net' `seq` forceAdam opt' `seq`
    pure o { lNet = net', lOpt = opt', lSteps = st, lLosses = if st `mod` 10 == 0 then lLosses o ++ [loss] else lLosses o }

-- 出力 → 表し方の決まりで回転行列に戻す
predictMat :: Learner -> Mat -> Mat
predictMat o m = rDec (lRep o) (U.toList (lastOr U.empty (fastForward (lNet o) (flatV m))))

-- テスト用の 300 個の回転で、角度の誤差（度）を測る
evalOne :: [Mat] -> Learner -> Learner
evalOne ts o =
  let errs = forceL [ (geoAngle (predictMat o m) m * 180) / pi | m <- ts ]
      s = sort errs
      n = length s
  in o { lErrs = errs, lMean = sumOf s / i2d n, lP95 = at' s (floor (i2d n * 0.95)) 0, lWorst = lastOr 0 s }

step :: World -> World
step w0 =
  let w1 = if wTraining w0
             then let (ls, g) = runWith (wRng w0) (mapM trainMany (wLs w0)) in w0 { wLs = ls, wRng = g }
             else w0
      tick = wEvalTick w1 + 1
      w2 = w1 { wEvalTick = tick, wLs = if tick `mod` 20 == 0 then map (evalOne (wTestSet w1)) (wLs w1) else wLs w1 }
  in forceWorld w2 `seq` w2
  where
    trainMany o = foldlR (\l _ -> if lSteps l < maxSteps then trainOne l else pure l) o [1 .. stepsPerFrame]

draw :: Env -> World -> Picture
draw env w = view env
  ( hudTitle env "Rotation representations: the same rotation, but some forms are easier to learn"
      ("Space training " ++ (if wTraining w then "ON (stop)" else "OFF (resume)") ++ "   N another example   R retrain     steps " ++ show (lSteps (headOr' (wLs w))) ++ " / " ++ show maxSteps ++ " (32 rotations each)")
  : zipWith panel [0 :: Int ..] (wLs w) ++ [drawSelfTest env (wTest w)] )
  where
    cw = (envW env - 80) / 4
    top = 100
    nT = max 1 (length (wTestSet w))
    sIx = wSample w `mod` nT
    m = at' (wTestSet w) sIx (eyeM 3)
    headOr' ls = case ls of
      (l : _) -> l
      [] -> Learner (headOr (Rep "" 3 matToEuler eulerToMat ink "") reps) (Net [] [] []) (Adam 0 (Grad [] []) (Grad [] [])) 0 [] [] 0 0 0
    panel i o =
      let x = 40 + i2f i * cw
          bw = cw - 24
          c = rCol (lRep o)
          g = G (x + 34) (top + 80) (bw - 40) 90 0 (i2d maxSteps / 10) (-5) 1
          bins = foldl' (\bs e -> modifyAt (min 17 (floorI (e / 10))) (+ 1) bs) (replicate 18 (0 :: Int)) (lErrs o)
          mx = max 1 (maxOr 0 bins)
          hy = top + 250
          hh = 90
          pm = predictMat o m
          cy = hy + hh + 90 + min 110 ((envH env - hy - hh - 180) / 2)
          cx = x + bw / 2
          sz = minimum [80, bw * 0.32, (envH env - hy - hh - 190) / 2]
      in Pictures
        [ panelBox (x - 8) top (bw + 16) (envH env - top - 40)
        , note (rName o') x (top + 26) c 17, note (rNote o') x (top + 46) dimc 14
        -- 学習曲線（対数）
        , plotAxes g "" "loss (log, 10^k)" [] [-4, -2, 0]
        , drawCurve g (map (\v -> logBase 10 (max v 1e-6)) (lLosses o)) c 1.5
        -- 誤差のヒストグラム（0〜180°、10° ずつ）
        , note "Error histogram (log height)" x (hy - 8) ink 14
        , Pictures [ let hgt = (log (1 + i2f b) / log (1 + i2f mx)) * hh
                     in Color (colA 200 c) (rectTL (x + i2f k * bw / 18) (hy + hh - hgt) (bw / 18 - 1) hgt)
                   | (k, b) <- zip [0 :: Int ..] bins ]
        , Color (col linec) (lineW 1 (x, hy + hh) (x + bw, hy + hh))
        , note "0 deg" x (hy + hh + 18) dimc 14, sayR "180 deg" (x + bw) (hy + hh + 18) 14 (col dimc)
        , note ("mean " ++ fmtN (lMean o) 1 ++ " deg  95% " ++ fmtN (lP95 o) 1 ++ " deg") x (hy + hh + 42) ink 14
        , note ("worst " ++ fmtN (lWorst o) 1 ++ " deg") x (hy + hh + 64) (if lWorst o > 45 then crim else ink) 15
        -- 例：本当の姿勢（細い）と予測（太い）
        , drawFrame m cx cy sz 1.5 120, drawFrame pm cx cy (sz * 0.92) 4 255
        , note ("Example " ++ show sIx ++ ": error " ++ fmtN (at' (lErrs o) sIx 0) 1 ++ " deg") x (cy + sz + 24) dimc 14
        , note "thin = true, thick = predicted" x (cy + sz + 42) dimc 14 ]
      where o' = lRep o

-- 回転行列の 3 本の列（x 赤・y 緑・z 青の軸）を斜めから見た図で
drawFrame :: Mat -> Float -> Float -> Float -> Float -> Float -> Picture
drawFrame m cx cy sz sw al = Pictures
  [ Color (colA al c) (lineW sw (cx, cy) (pr (f2 (e3 m 0 j)) (f2 (e3 m 1 j)) (f2 (e3 m 2 j)))) | (j, c) <- zip [0 ..] [crim, teal, steel] ]
  where pr v0 v1 v2 = (cx + sz * (v0 - 0.45 * v1), cy - sz * (v2 - 0.3 * v1))

event :: Env -> Event -> World -> IO World
event _ ev w = case ev of
  EventKey (SpecialKey KeySpace) Down _ _ -> pure w { wTraining = not (wTraining w) }
  EventKey (Char c) Down _ _
    | c == 'n' || c == 'N' -> pure w { wSample = (wSample w + 37) `mod` max 1 (length (wTestSet w)) }
    | c == 'r' || c == 'R' -> let w' = resetAll w { wRng = rngOf 77 } in forceWorld w' `seq` pure w'
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 学習が終わるまで待って、4 つの「worst」の誤差をくらべよう。なぜオイラー角や四元数は 170° 近くまちがえる？
-- 2. N で例を何回か変えて、予測（太い）と本当（細い）がずれている例を探そう
-- 3. hid を 64 にすると、四元数の誤差は小さくなる？ 不連続はネットを大きくしても消えない
-- 4. matToQuat の「w ≥ 0 を選ぶ」をやめると（いつも q のまま）、どうなる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest = withSeed 770 $ do
  let one (okO, okRT, okNeg) _ = do
        m <- fmap quatToMat randRotQ
        let okO1 = and [ orthoErr d <= 1e-9 && abs (det3 d - 1) <= 1e-9 | r <- reps, let d = rDec r (rEnc r m) ]
            okRT1 = and [ maxAbsDiffM (rDec r (rEnc r m)) m <= 1e-9 | r <- reps ]
        raw6 <- replicateR 6 randn
        rawq <- replicateR 4 randn
        let okO2 = and [ orthoErr d <= 1e-9 && abs (det3 d - 1) <= 1e-9 | d <- [sixToMat raw6, quatToMat rawq] ]
        q <- randRotQ
        let okN = maxAbsDiffM (quatToMat q) (quatToMat (map negate q)) <= 1e-12
        pure (okO && okO1 && okO2, okRT && okRT1, okNeg && okN)
  (okO, okRT, okNeg) <- foldlR one (True, True, True) [1 .. 50 :: Int]
  let a1 = eulerToMat [pi - 0.01, 0.2, 0.1]
      a2 = eulerToMat [-pi + 0.01, 0.2, 0.1]
      d r x y = hypotJs (zipWith (-) (rEnc r x) (rEnc r y))
      rep k = at' reps k (Rep "" 3 matToEuler eulerToMat ink "")
      rz = quatToMat [cos 0.35, 0, 0, sin 0.35]
  mm <- fmap quatToMat randRotQ
  net <- mlpNew [9, 8, 8, 6]
  ms <- replicateR 16 (fmap quatToMat randRotQ)
  let xs = map flatV ms
      ys = map (U.fromList . matToSix) ms
      gc = gradCheck net xs ys 24
      l0 = mlpLoss net xs ys
      (net60, _) = foldl' (\(nt, op) _ -> let (n', o') = adamStep nt (snd (mlpLossGrad nt xs ys)) op 3e-3 in forceNet n' `seq` forceAdam o' `seq` (n', o')) (net, adamNew net) [1 .. 60 :: Int]
      l1 = mlpLoss net60 xs ys
  pure
    [ ("4 つの表し方から作った行列はどれも回転行列（RᵀR = I、det = 1）。でたらめな 6 つ・4 つの数からも", okO)
    , ("もどす → 表す → もどす で同じ回転（6D の表し方を 6D の写像に通すと同じ行列）", okRT)
    , ("四元数 q と −q は同じ回転行列（二重被覆）", okNeg)
    , ("角度で 0.02 rad しか離れていない 2 つの回転：オイラー角・軸角・四元数の値は大きく飛び（> 1）、6D は近い（< 0.05）"
      , geoAngle a1 a2 < 0.021 && d (rep 0) a1 a2 > 1 && d (rep 3) a1 a2 < 0.05
        && d (rep 1) (quatToMat [0.005, 0, 0, 1]) (quatToMat [-0.005, 0, 0, 1]) > 1 && d (rep 2) (quatToMat [0.005, 0.6, 0, 0.8]) (quatToMat [-0.005, 0.6, 0, 0.8]) > 1)
    , ("角度の誤差の道具：R と Rz(0.7)·R の間の角度 = 0.7 rad", near (geoAngle mm (matMul rz mm)) 0.7 1e-9)
    , ("MLP の手書きの逆伝播 = 中心差分（相対誤差 < 1e-4）", gc < 1e-4)
    , ("60 回学ぶと損失が下がる（" ++ fmtN l0 3 ++ " → " ++ fmtN l1 3 ++ "）", l1 < l0) ]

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

-- ---- 小さなニューラルネット（MLP）。隠れ層は tanh、出力はそのまま。逆伝播は手で書いた
-- Net { nSizes = [入力, 隠れ, …, 出力], nW = 層ごとの重み（nW !! l の o * 入力 + i 番目）, nB = 層ごとのバイアス }
data Net = Net { nSizes :: [Int], nW :: [U.Vector Double], nB :: [U.Vector Double] }

-- 勾配（ネットと同じ形）
data Grad = Grad { gW :: [U.Vector Double], gB :: [U.Vector Double] }

mlpNew :: [Int] -> R Net                      -- 重みは種つきの乱数で（√(1/入力の数) 倍の正規分布）
mlpNew sizes = do
  ws <- mapM (\(nin, nout) -> do
                let sc = sqrt (1 / i2d nin)
                vs <- replicateR (nin * nout) randn
                pure (U.fromList (map (* sc) vs))) (zip sizes (drop 1 sizes))
  pure (Net sizes ws [ U.replicate nout 0 | nout <- drop 1 sizes ])

-- 各層の出力を全部返す（hs !! 0 = 入力、最後 = 出力）
mlpForward :: Net -> U.Vector Double -> [U.Vector Double]
mlpForward net x = reverse (foldl' layer [x] (zip4' [0 :: Int ..] (nW net) (nB net) (zip (nSizes net) (drop 1 (nSizes net)))))
  where
    nl = length (nW net)
    layer hs (l, w, b, (nin, nout)) =
      let h = headOr U.empty hs
          lastL = l == nl - 1
          o = U.generate nout (\j -> let r = j * nin
                                         s = go (b U.! j) 0
                                         go !acc i = if i >= nin then acc else go (acc + (w U.! (r + i)) * (h U.! i)) (i + 1)
                                     in if lastL then s else tanh s)
      in o : hs

mlpOut :: Net -> U.Vector Double -> U.Vector Double
mlpOut net x = lastOr U.empty (mlpForward net x)

mlpZeroGrad :: Net -> Grad
mlpZeroGrad net = Grad (map (\w -> U.replicate (U.length w) 0) (nW net)) (map (\b -> U.replicate (U.length b) 0) (nB net))

-- ★ 逆伝播：dOut = ∂損失/∂出力 から、各層の ∂損失/∂W, ∂損失/∂b を g に足しこむ（tanh の微分 = 1 − h²）
mlpBackward :: Net -> [U.Vector Double] -> U.Vector Double -> Grad -> Grad
mlpBackward net hs dOut g = let (gws, gbs, _) = foldr back ([], [], dOut) layers in Grad gws gbs
  where
    layers = zip4' [0 :: Int ..] (nW net) (zip (gW g) (gB g)) (zip hs (zip (nSizes net) (drop 1 (nSizes net))))
    back (l, w, (gw, gb), (h, (nin, nout))) (gws, gbs, d) =
      let gb' = U.zipWith (+) gb d
          gw' = U.imap (\k v -> v + (d U.! (k `div` nin)) * (h U.! (k `mod` nin))) gw
          dPrev = U.generate nin (\i -> let go !acc j = if j >= nout then acc else go (acc + (d U.! j) * (w U.! (j * nin + i))) (j + 1)
                                            s = go 0 0
                                        in if l > 0 then s * (1 - (h U.! i) * (h U.! i)) else s)
      in (gw' : gws, gb' : gbs, dPrev)

-- ★ 二乗誤差の平均：損失 = (1/N) Σ ½|出力 − 正解|²。勾配もいっしょに返す
mlpLossGrad :: Net -> [U.Vector Double] -> [U.Vector Double] -> (Double, Grad)
mlpLossGrad net xs ys = let (loss, g) = foldl' one (0, mlpZeroGrad net) (zip xs ys) in (loss / n, g)
  where
    n = i2d (length xs)
    one (!loss, !g) (x, y) =
      let hs = mlpForward net x
          o = lastOr U.empty hs
          es = U.zipWith (-) o y
          loss' = U.foldl' (\s e -> s + 0.5 * e * e) loss es
          d = U.map (/ n) es
      in (loss', mlpBackward net hs d g)

mlpLoss :: Net -> [U.Vector Double] -> [U.Vector Double] -> Double
mlpLoss net xs ys = foldl' (\s (x, y) -> U.foldl' (\a e -> a + 0.5 * e * e) s (U.zipWith (-) (mlpOut net x) y)) 0 (zip xs ys) / i2d (length xs)

-- Adam：勾配の移動平均と、2 乗の移動平均で歩幅をそろえる
data Adam = Adam { adT :: !Int, adM :: Grad, adV :: Grad }

adamNew :: Net -> Adam
adamNew net = Adam 0 (mlpZeroGrad net) (mlpZeroGrad net)

adamStep :: Net -> Grad -> Adam -> Double -> (Net, Adam)
adamStep net g opt lr =
  let t = adT opt + 1
      b1 = 0.9
      b2 = 0.999
      c1 = 1 - b1 ** i2d t
      c2 = 1 - b2 ** i2d t
      upd p gr m v = let m' = U.zipWith (\mk gk -> b1 * mk + (1 - b1) * gk) m gr
                         v' = U.zipWith (\vk gk -> b2 * vk + (1 - b2) * gk * gk) v gr
                         p' = U.zipWith3 (\pk mk vk -> pk - (lr * mk / c1) / (sqrt (vk / c2) + 1e-8)) p m' v'
                     in (p', m', v')
      ws = zipWith4' upd (nW net) (gW g) (gW (adM opt)) (gW (adV opt))
      bs = zipWith4' upd (nB net) (gB g) (gB (adM opt)) (gB (adV opt))
      fst3 (a, _, _) = a
      snd3 (_, b, _) = b
      thd3 (_, _, c) = c
  in (net { nW = map fst3 ws, nB = map fst3 bs }, Adam t (Grad (map snd3 ws) (map snd3 bs)) (Grad (map thd3 ws) (map thd3 bs)))

-- ★ 勾配の確かめ：手で書いた逆伝播 = 中心差分 (L(θ+h) − L(θ−h)) / 2h。いくつかの重みで最大の相対誤差を返す
gradCheck :: Net -> [U.Vector Double] -> [U.Vector Double] -> Int -> Double
gradCheck net xs ys picks = foldl' one 0 [0 .. picks - 1]
  where
    g = snd (mlpLossGrad net xs ys)
    hh = 1e-5
    nl = length (nW net)
    one worst k =
      let l = k `mod` nl
          useB = k `mod` 3 == 2
          arr = at' (if useB then nB net else nW net) l U.empty
          idx = (k * 7919) `mod` max 1 (U.length arr)
          keep = arr U.! idx
          withV v = let arr' = arr U.// [(idx, v)]
                    in if useB then net { nB = setAt l arr' (nB net) } else net { nW = setAt l arr' (nW net) }
          lp = mlpLoss (withV (keep + hh)) xs ys
          lm = mlpLoss (withV (keep - hh)) xs ys
          num = (lp - lm) / (2 * hh)
          ana = at' (if useB then gB g else gW g) l U.empty U.! idx
      in maxN worst (abs (num - ana) / maxN 1e-6 (abs num + abs ana))

-- ---- 行列の道具（行列 = 行のリスト）。同次変換 T = [[R, t], [0, 1]]
type Mat = [[Double]]

eyeM :: Int -> Mat
eyeM n = [ [ if i == j then 1 else 0 | j <- [0 .. n - 1] ] | i <- [0 .. n - 1] ]

matMul :: Mat -> Mat -> Mat
matMul a b = let bt = transposeM b in [ [ foldl' (+) 0 (zipWith (*) r c) | c <- bt ] | r <- a ]

matVec :: Mat -> [Double] -> [Double]
matVec a v = [ foldl' (+) 0 (zipWith (*) r v) | r <- a ]

transposeM :: Mat -> Mat
transposeM a = case a of
  [] -> []
  (r0 : _) -> [ [ at' r j 0 | r <- a ] | j <- [0 .. length r0 - 1] ]

det3 :: Mat -> Double
det3 m = let e i j = at' (at' m i []) j 0
         in e 0 0 * (e 1 1 * e 2 2 - e 1 2 * e 2 1) - e 0 1 * (e 1 0 * e 2 2 - e 1 2 * e 2 0) + e 0 2 * (e 1 0 * e 2 1 - e 1 1 * e 2 0)

-- 2 つの行列のいちばん大きなずれ（NaN が混じれば NaN）
maxAbsDiffM :: Mat -> Mat -> Double
maxAbsDiffM a b = foldl' maxN 0 (zipWith maxAbsDiffV a b)

maxAbsDiffV :: [Double] -> [Double] -> Double
maxAbsDiffV a b = foldl' (\d (x, y) -> maxN d (abs (x - y))) 0 (zip a b)

orthoErr :: Mat -> Double                     -- |RᵀR − I| の最大
orthoErr m = maxAbsDiffM (matMul (transposeM m) m) (eyeM (length m))

se2 :: Double -> Double -> Double -> Mat       -- 2D の同次変換（回転 th、平行移動 (x, y)）
se2 x y th = let c = cos th; s = sin th in [[c, -s, x], [s, c, y], [0, 0, 1]]

-- 剛体の同次変換の逆：[[Rᵀ, −Rᵀ t], [0, 1]]（2D でも 3D でも）
rigidInv :: Mat -> Mat
rigidInv m =
  let n = length m - 1
      e i j = at' (at' m i []) j 0
      row i = [ e j i | j <- [0 .. n - 1] ] ++ [foldl' (\acc j -> acc - e j i * e j n) 0 [0 .. n - 1]]
  in [ row i | i <- [0 .. n - 1] ] ++ [replicate n 0 ++ [1]]

applyT :: Mat -> [Double] -> [Double]         -- 点 p に同次変換をかける
applyT m p = take (length p) (matVec m (p ++ [1]))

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
