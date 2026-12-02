-- ============================================
-- 72-12 NeRF のしくみ（おもちゃ版）─ 空間の各点に「密度 σ」と「色 c」があるとして、光線に沿って足し合わせる（ボリュームレンダリング）
--   色 C = Σ T_i α_i c_i + T_N × 背景、α_i = 1 − exp(−σ_i δ)（そこで止まる割合）、T_i = Π_{j<i} (1 − α_j)（そこまで届く割合）
--   本物の NeRF はニューラルネット。ここでは 16×16×16 の小さなボクセル格子の σ と c を、8 枚の画像に合うように勾配降下（Adam）で学ぶ
--   学習に使っていない「新しい視点」から見た画像がだんだん正しくなる（光線追跡はシリーズ 36）
-- 操作：スペース 学習 止める/再開 / R 最初から / ← → 視点を回す / A 自動で回る / 1 2 3 学習に使う画像 2・4・8 枚 / ↑↓ 学習率
--       マウス 新しい視点の画像の上で、その画素の光線の中身を見る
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
import qualified Data.Sequence as Seq
import qualified Data.Set as Set
import Data.Foldable (toList)
import Numeric (log1p)
gn, img, ns, novel :: Int
gn = 16                                       -- ★ 格子の細かさ（gn×gn×gn）
img = 24                                      -- ★ 学習用の画像の大きさ（画素）
ns = 32                                       -- ★ 1 本の光線のサンプル数
novel = 56                                    -- 新しい視点の画像の大きさ

bgcol :: (Double, Double, Double)
bgcol = (0.05, 0.06, 0.09)                    -- 背景の色

sigScale :: Double
sigScale = 10                                 -- σ = 10 × softplus(パラメータ)

batchSize, repsPerFrame :: Int
batchSize = 192                               -- ★ 1 歩で使う光線の数
repsPerFrame = 4                              -- ★ 1 フレームの学習の歩数

-- ---- 本物の世界（式で書いた 3 つの物）。学習する側はこれを知らず、画像だけを見る → (σ, r, g, b)
trueField :: P3 -> (Double, Double, Double, Double)
{-# INLINE trueField #-}
trueField p@(P3 x y z)
  | len3 (vSub p (P3 (-0.38) (-0.25) 0.05)) < 0.42 = (30, 0.95, 0.3, 0.7)
  | abs (x - 0.4) < 0.28 && abs (y + 0.1) < 0.4 && abs (z + 0.15) < 0.28 = (30, 0.3, 0.9, 0.55)
  | len3 (vSub p (P3 0.05 0.45 0.25)) < 0.25 = (30, 1, 0.78, 0.3)
  | otherwise = (0, 0, 0, 0)

-- Math.hypot(x, y, z) と同じ計算（たくさん呼ぶのでリストを使わない版）
len3 :: P3 -> Double
len3 (P3 a b c) =
  let x = abs a; y = abs b; z = abs c
      mx = max x (max y z)
      n1 = x / mx; n2 = y / mx; n3 = z / mx
      s1 = n1 * n1
      s2 = s1 + n2 * n2
      comp = (s2 - s1) - n2 * n2
      s3 = s2 + (n3 * n3 - comp)
  in if mx == 0 then 0 else sqrt s3 * mx

unit3' :: P3 -> P3
unit3' p@(P3 a b c) = let l0 = len3 p
                          l = if l0 == 0 || isNaN l0 then 1 else l0
                      in P3 (a / l) (b / l) (c / l)

-- ---- カメラ：原点を向き、半径 3.2 の円の上。光線 = (o, d)
camRay :: Double -> Double -> Int -> Int -> Int -> (P3, P3)
camRay ang hgt sz u v =
  let eye = P3 (3.2 * sin ang) hgt (-3.2 * cos ang)
      fw = unit3' (vMul eye (-1))
      rt = unit3' (vCross (P3 0 1 0) fw)
      up = vCross fw rt
      fl = i2d sz / (2 * tan 0.36)
      x = (i2d u + 0.5 - i2d sz / 2) / fl
      y = negate (i2d v + 0.5 - i2d sz / 2) / fl
  in (eye, unit3' (vAdd fw (vAdd (vMul rt x) (vMul up y))))

-- 光線が立方体 [−1, 1]³ を通る区間 [t0, t1]（通らなければ Nothing）
boxSpan :: P3 -> P3 -> Maybe (Double, Double)
boxSpan o d = go (0 :: Int) 0 1e9
  where
    go k !t0 !t1
      | k >= 3 = if t0 < t1 then Just (t0, t1) else Nothing
      | otherwise =
          let ok = comp k o
              dk = comp k d
              a = (-1 - ok) / dk
              b = (1 - ok) / dk
          in if abs dk < 1e-12 then (if abs ok > 1 then Nothing else go (k + 1) t0 t1)
             else go (k + 1) (max t0 (min a b)) (min t1 (max a b))
    comp k (P3 a b c) = case k of { 0 -> a; 1 -> b; _ -> c }

cellIx :: P3 -> Int -> Int
cellIx (P3 x y z) g = let f v = min (g - 1) (max 0 (floorI (((v + 1) / 2) * i2d g))) in f x + g * (f y + g * f z)

softplus :: Double -> Double
softplus a = if a > 20 then a else log1p (exp a)

sigm :: Double -> Double
sigm a = 1 / (1 + exp (negate a))

-- ---- ボクセル格子のモデル：dens !! i と col !! (3i..3i+2) が学習するパラメータ（Adam の m・v は 4n 個）
data Net = Net { nG :: !Int, nDens, nCol, nM, nV :: !(U.Vector Double), nK :: !Int }

makeNet :: Int -> Net
makeNet g = let n = g * g * g in Net g (U.replicate n (-2)) (U.replicate (3 * n) 0) (U.replicate (4 * n) 0) (U.replicate (4 * n) 0) 0

-- 光線を照らす「場」：本物の式か、格子（セルごとの σ と色を先に計算しておく）
data Field = Truth | Grid !Int !(U.Vector Double) !(U.Vector Double)

gridOf :: Net -> Field
gridOf m = Grid (nG m) (U.map (\a -> sigScale * softplus a) (nDens m)) (U.map sigm (nCol m))

-- → (σ, r, g, b, セル番号)
sampleAt :: Field -> P3 -> (Double, Double, Double, Double, Int)
{-# INLINE sampleAt #-}
sampleAt f p = case f of
  Truth -> let (s, r, g, b) = trueField p in (s, r, g, b, -1)
  Grid g sg cc -> let c = cellIx p g in (U.unsafeIndex sg c, U.unsafeIndex cc (3 * c), U.unsafeIndex cc (3 * c + 1), U.unsafeIndex cc (3 * c + 2), c)

-- 1 つのサンプルの記録：(重み w_i, そのあとの T, セル, σ, 色)
data Smp = Smp { smW, smT :: !Double, smCell :: !Int, smSig, smC0, smC1, smC2 :: !Double }

-- ★ ボリュームレンダリング：光線の上の ns 個のサンプルを手前から足す → (色, サンプルの記録, δ)
renderRay :: (P3, P3) -> Field -> ((Double, Double, Double), [Smp], Double)
renderRay (o, d) f = case boxSpan o d of
  Nothing -> (bgcol, [], 0)
  Just (t0, t1) ->
    let dl = (t1 - t0) / i2d ns
        (b0, b1, b2) = bgcol
        go i !tr !c0 !c1 !c2 acc
          | i >= ns = ((c0 + tr * b0, c1 + tr * b1, c2 + tr * b2), reverse acc)
          | otherwise =
              let p = vAdd o (vMul d (t0 + (i2d i + 0.5) * dl))
                  (sg, r, g, b, cell) = sampleAt f p
                  al = 1 - exp (negate sg * dl)
                  wi = tr * al
                  tr' = tr * (1 - al)
              in go (i + 1) tr' (c0 + wi * r) (c1 + wi * g) (c2 + wi * b) (Smp wi tr' cell sg r g b : acc)
        (c, smps) = go (0 :: Int) 1 0 0 0 []
    in (c, smps, dl)

-- 色だけ（記録を作らない速い版。表示と誤差の計算に使う。計算は renderRay と同じ）
rayColor :: (P3, P3) -> Field -> (Double, Double, Double)
rayColor (o, d) f = case boxSpan o d of
  Nothing -> bgcol
  Just (t0, t1) ->
    let dl = (t1 - t0) / i2d ns
        (b0, b1, b2) = bgcol
        go i !tr !c0 !c1 !c2
          | i >= ns = (c0 + tr * b0, c1 + tr * b1, c2 + tr * b2)
          | otherwise =
              let p = vAdd o (vMul d (t0 + (i2d i + 0.5) * dl))
                  (sg, r, g, b, _) = sampleAt f p
                  al = 1 - exp (negate sg * dl)
                  wi = tr * al
              in go (i + 1) (tr * (1 - al)) (c0 + wi * r) (c1 + wi * g) (c2 + wi * b)
    in go (0 :: Int) 1 0 0 0

-- 表示用の速い版：T が 1e-4 より小さくなったら、その先は見えないので打ち切る（色の差は 255 段階の 0.03 以下）
rayColorView :: (P3, P3) -> Field -> (Double, Double, Double)
rayColorView (P3 ox oy oz, P3 dx dy dz) f = case boxSpan (P3 ox oy oz) (P3 dx dy dz) of
  Nothing -> bgcol
  Just (t0, t1) ->
    let dl = (t1 - t0) / i2d ns
        (b0, b1, b2) = bgcol
        go :: Int -> Double -> Double -> Double -> Double -> (Double, Double, Double)
        go !i !tr !c0 !c1 !c2
          | i >= ns || tr < 1e-4 = (c0 + tr * b0, c1 + tr * b1, c2 + tr * b2)
          | otherwise =
              let t = t0 + (i2d i + 0.5) * dl
                  !(!sg, !r, !g, !b, _) = sampleAt f (P3 (ox + dx * t) (oy + dy * t) (oz + dz * t))
              in if sg == 0 then go (i + 1) tr c0 c1 c2
                 else let al = 1 - exp (negate sg * dl)
                          wi = tr * al
                      in go (i + 1) (tr * (1 - al)) (c0 + wi * r) (c1 + wi * g) (c2 + wi * b)
    in go 0 1 0 0 0

-- ★ 勾配（手で書いた逆伝播）：dC/dc_i = w_i、dC/dσ_i = δ (T_{i+1} c_i − (後ろの w_j c_j の合計 + T_N × 背景))
-- gD・gC に足しこみ、誤差（二乗の和）を返す
rayGrad :: (P3, P3) -> Net -> Field -> (Double, Double, Double) -> UM.MVector s Double -> UM.MVector s Double -> ST s Double
rayGrad ry m fld (t0, t1, t2) gD gC = do
  let ((r0, r1, r2), smps, dl) = renderRay ry fld
      e0 = r0 - t0
      e1 = r1 - t1
      e2 = r2 - t2
      loss = 0 + e0 * e0 + e1 * e1 + e2 * e2
      (b0, b1, b2) = bgcol
      tn = smT (lastOr (Smp 0 1 0 0 0 0 0) smps)
      add v k x = UM.unsafeRead v k >>= \a -> UM.unsafeWrite v k (a + x)
      back [] _ _ _ = pure ()
      back (s : rest) h0 h1 h2 = do                        -- 奥のサンプルから順に（smT = そのサンプルのあとの T = T_{i+1}）
        let cell = smCell s
            tNext = smT s
            dS = 0 + 2 * e0 * dl * (tNext * smC0 s - h0) + 2 * e1 * dl * (tNext * smC1 s - h1) + 2 * e2 * dl * (tNext * smC2 s - h2)
        add gC (3 * cell) (2 * e0 * smW s * smC0 s * (1 - smC0 s))       -- × sigmoid の微分
        add gC (3 * cell + 1) (2 * e1 * smW s * smC1 s * (1 - smC1 s))
        add gC (3 * cell + 2) (2 * e2 * smW s * smC2 s * (1 - smC2 s))
        add gD cell (dS * sigScale * sigm (U.unsafeIndex (nDens m) cell))  -- × softplus の微分
        back rest (h0 + smW s * smC0 s) (h1 + smW s * smC1 s) (h2 + smW s * smC2 s)
  if null smps then pure loss else do
    back (reverse smps) (tn * b0) (tn * b1) (tn * b2)
    pure loss

-- 光線のミニバッチ 1 つで Adam を 1 歩 → (平均の誤差, 新しいモデル)
trainBatch :: Net -> [((P3, P3), (Double, Double, Double))] -> Double -> (Double, Net)
trainBatch m batch rate =
  let n = U.length (nDens m)
      fld = gridOf m
      (lossSum, gD, gC) = runST $ do
        d <- UM.replicate n 0
        c <- UM.replicate (3 * n) 0
        l <- foldlM' (\acc (ry, tg) -> do { x <- rayGrad ry m fld tg d c; pure (acc + x) }) 0 batch
        dv <- U.unsafeFreeze d
        cv <- U.unsafeFreeze c
        pure (l, dv, cv)
      k = nK m + 1
      b1 = 0.9
      b2 = 0.999
      c1 = 1 - b1 ** i2d k
      c2 = 1 - b2 ** i2d k
      nb = i2d (length batch)
      gOf i = (if i < n then U.unsafeIndex gD i else U.unsafeIndex gC (i - n)) / nb
      m' = U.imap (\i a -> b1 * a + (1 - b1) * gOf i) (nM m)
      v' = U.imap (\i a -> let g = gOf i in b2 * a + (1 - b2) * g * g) (nV m)
      upd i = (rate * U.unsafeIndex m' i) / c1 / (sqrt (U.unsafeIndex v' i / c2) + 1e-8)
      dens' = U.imap (\i p -> clampv (p - upd i) (-8) 8) (nDens m)
      col' = U.imap (\i p -> clampv (p - upd (i + n)) (-8) 8) (nCol m)
  in (lossSum / nb, m { nDens = dens', nCol = col', nM = m', nV = v', nK = k })

foldlM' :: Monad m => (b -> a -> m b) -> b -> [a] -> m b
foldlM' f = go
  where go !acc [] = pure acc
        go !acc (x : xs) = f acc x >>= \a -> go a xs

-- 学習用の画像：本物の世界を同じ方法で描く。(向き, 高さ, 画素ごとの (光線, 色))
data View1 = View1 { vAng, vHgt :: !Double, vPx :: [((P3, P3), (Double, Double, Double))] }

makeViews :: Int -> Int -> [View1]
makeViews cnt sz =
  [ let ang = (2 * pi * i2d k) / i2d cnt + 0.2
        hgt = if odd k then 1.3 else -0.4
    in View1 ang hgt [ let ry = camRay ang hgt sz u v in (ry, rayColor ry Truth) | v <- [0 .. sz - 1], u <- [0 .. sz - 1] ]
  | k <- [0 .. cnt - 1] ]

data World = World
  { wLr      :: !Double                       -- ★ 学習率
  , wNViews  :: !Int
  , wViews   :: [View1]
  , wRays    :: !(V.Vector ((P3, P3), (Double, Double, Double)))
  , wNet     :: !Net
  , wTrain   :: !Bool
  , wLoss    :: Seq.Seq Double
  , wIters   :: !Int
  , wSpin    :: !Bool
  , wAng     :: !Double                       -- 新しい視点の向き
  , wRng     :: !Rng
  , wFld     :: Field                         -- いまの格子の σ と色（render で計算）
  , wNovel   :: Picture
  , wTruth   :: Picture
  , wSlice   :: Picture
  , wTest    :: [(String, Bool)] }

world0 :: World
world0 = restart (World 0.05 8 [] V.empty (makeNet gn) True Seq.empty 0 True 0.4 (rngOf 12) Truth Blank Blank Blank [])

main :: IO ()
main = runSketch (sketch "72-12 NeRF toy" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \_ _ w -> pure (step w)
  , skDraw  = draw
  , skEvent = event }

toByte :: Double -> Float
toByte x = 255 * f2 (clampv x 0 1)

restart :: World -> World
restart w =
  let vs = makeViews (wNViews w) img
  in render w { wNet = makeNet gn, wViews = vs, wRays = V.fromList (concatMap vPx vs), wLoss = Seq.empty, wIters = 0, wRng = rngOf 12 }

-- 学習用の画像（毎フレーム作り直しても軽い）
thumb :: World -> Int -> Picture
thumb w k = pixPic img img (\x y -> let (_, (r, g, b)) = wRays w V.! (k * img * img + y * img + x) in (toByte r, toByte g, toByte b))

novelHgt :: Double -> Double
novelHgt a = 0.55 + 0.5 * sin (a * 0.7)

-- 新しい視点の 2 枚の画像と、密度の格子を上から見た図を作り直す
render :: World -> World
render w =
  let hgt = novelHgt (wAng w)
      fld = gridOf (wNet w)
      rays = V.generate (novel * novel) (\i -> camRay (wAng w) hgt novel (i `mod` novel) (i `div` novel))
      imgOf f = let cs = U.generate (novel * novel) (\i -> rayColorView (rays V.! i) f)
                in cs `seq` pixPic novel novel (\x y -> let (r, g, b) = cs U.! (y * novel + x) in (toByte r, toByte g, toByte b))
      dens = nDens (wNet w)
      colOf x z = let mx = foldl' (\a y -> max a (softplus (dens U.! (x + gn * (y + gn * z))))) 0 [0 .. gn - 1]
                  in mixCol panelc lid (f2 (clampv (mx / 3) 0 1))
  in w { wFld = fld, wNovel = imgOf fld, wTruth = imgOf Truth, wSlice = pixPic gn gn (\x y -> colOf x (gn - 1 - y)) }

step :: World -> World
step w0 = render (w1 { wAng = if wSpin w1 then wAng w1 + 0.01 else wAng w1 })
  where
    w1 = if wTrain w0 then foldl' one w0 [1 .. repsPerFrame] else w0
    one w _ =
      let nr = V.length (wRays w)
          (idx, g') = runWith (wRng w) (replicateR batchSize (do u <- rnd; pure (floorI (u * i2d nr))))
          batch = [ wRays w V.! i | i <- idx, i >= 0, i < nr ]
          (l, net') = trainBatch (wNet w) batch (wLr w)
          it = wIters w + 1
          h = if it `mod` 4 == 0 then wLoss w Seq.|> logBase 10 (maxN 1e-6 l) else wLoss w
      in if nr == 0 then w else w { wNet = net', wRng = g', wIters = it, wLoss = if Seq.length h > 400 then Seq.drop 1 h else h }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "NeRF toy: add density and color along rays, learn them to match the images"
      ("Space training " ++ onOff (wTrain w) ++ "   R restart   Left/Right view   A auto " ++ onOff (wSpin w) ++ "   1 2 3 training images 2/4/8 (now "
       ++ show (wNViews w) ++ ")   Up/Down learning rate " ++ fmtN (wLr w) 3 ++ "   steps " ++ show (wIters w))
  -- ---- 学習用の画像（本物）
  , note ("Training images (the real scene from " ++ show (wNViews w) ++ " directions)") tx (ty - 10) ink 14
  , Pictures [ placePix (tx + i2f (k `mod` 4) * (i2f img * tsc + 8)) (ty + i2f (k `div` 4) * (i2f img * tsc + 8)) (i2f img * tsc) (i2f img * tsc) img img p
             | k <- [0 .. length (wViews w) - 1], let p = thumb w k ]
  -- ---- 新しい視点：本物と学習中のモデル
  , placePix nx ny nsz nsz novel novel (wTruth w)
  , placePix (nx + nsz + 20) ny nsz nsz novel novel (wNovel w)
  , note "New view: real" nx (ny - 10) ink 14
  , note "Learned grid (never saw this view)" (nx + nsz + 20) (ny - 10) lid 14
  , Color (col amb) (frameTL 2 (nx + nsz + 20 + i2f mu * nsc - 2) (ny + i2f mv * nsc - 2) (nsc + 4) (nsc + 4))
  , plotAxes g1 "sample i (near -> far)" "Yellow pixel ray: T_i (green), weight w_i = T_i a_i (magenta)" [0, 8, 16, 24, 32] [0, 0.5, 1]
  , if not (null smps)
      then Pictures
        [ Color (col mag) (Pictures [ let x = gX g1 (i2d i)
                                          h = f2 (smW s) * gh g1
                                      in rectTL (x + 1) (gy g1 + gh g1 - h) (gw g1 / i2f ns - 2) h | (i, s) <- zip [0 :: Int ..] smps ])
        , drawCurve g1 (1 : map smT smps) lid 2.5 0
        , note ("Sum w_i = " ++ fmtN (sumOf (map smW smps)) 3 ++ " (<= 1)   rest T_N = " ++ fmtN (smT (lastOr (Smp 0 1 0 0 0 0 0) smps)) 3 ++ " is background")
               (gx g1) (gy g1 + gh g1 + 50) dimc 14 ]
      else note "This ray misses the grid box (background color)" (gx g1) (gy g1 + gh g1 + 50) dimc 14
  , plotAxes g2 "training (x4 steps)" "error (log10, mean square over 192 training rays)" [0, 100, 200, 300, 400] [-3, -2, -1]
  , drawCurve g2 (toList (wLoss w)) amb 2 0
  -- 密度の格子を上から（各列の最大）
  , placePix (gx g1) 600 150 150 gn gn (wSlice w)
  , note "Density grid from above (bright green = dense)" (gx g1) 592 ink 14
  , note "With 2 training images, unseen" (gx g1 + 170) 640 dimc 14
  , note "directions look wrong (3 = back to 8)" (gx g1 + 170) 660 dimc 14
  , note "Real NeRF: a neural net, hundreds of photos," (gx g1 + 170) 700 dimc 14
  , note "tens of thousands of training steps" (gx g1 + 170) 720 dimc 14
  , drawSelfTest env (wTest w) ]
  where
    tx = 30
    ty = 110
    tsc = 3
    nx = 30
    ny = 340
    nsc = 4.2
    nsz = i2f novel * nsc
    (mx, my) = mouseP env
    mu0 = floor ((mx - nx - nsz - 20) / nsc) :: Int
    mv0 = floor ((my - ny) / nsc) :: Int
    inside = mu0 >= 0 && mu0 < novel && mv0 >= 0 && mv0 < novel
    (mu, mv) = if inside then (mu0, mv0) else (novel `div` 2, novel `div` 2)
    hgt = novelHgt (wAng w)
    (_, smps, _) = renderRay (camRay (wAng w) hgt novel mu mv) (wFld w)
    gxx = max (560 + nsz - 200) (30 + 2 * nsz + 60)
    gww = envW env - gxx - 40
    g1 = G gxx 120 gww 170 0 (i2d ns) 0 1
    g2 = G gxx 390 gww 150 0 400 (-3.5) (-0.5)
    onOff v = if v then "ON" else "OFF"

event :: Env -> Event -> World -> IO World
event _ ev w = pure $ case ev of
  EventKey (SpecialKey KeySpace) Down _ _ -> w { wTrain = not (wTrain w) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> w { wAng = wAng w - 0.2, wSpin = False }
  EventKey (SpecialKey KeyRight) Down _ _ -> w { wAng = wAng w + 0.2, wSpin = False }
  EventKey (SpecialKey KeyUp) Down _ _ -> w { wLr = min 0.2 (i2d (jsRound (wLr w * 2 * 1000)) / 1000) }
  EventKey (SpecialKey KeyDown) Down _ _ -> w { wLr = max 0.005 (i2d (jsRound ((wLr w / 2) * 1000)) / 1000) }
  EventKey (Char c) Down _ _
    | c `elem` "rR" -> restart w
    | c `elem` "aA" -> w { wSpin = not (wSpin w) }
    | c `elem` "123" -> restart w { wNViews = at' [2, 4, 8] (fromEnum c - fromEnum '1') 8 }
  _ -> w

-- ---------- やってみよう ----------
-- 1. 1 を押して学習の画像を 2 枚にしよう。新しい視点の画像はどこがおかしくなる？
-- 2. 光線のグラフで、物に当たったところで T（緑）が急に下がるのを確かめよう。そこが「表面」
-- 3. gn を 8 や 24 にすると、細かさと学習の速さはどう変わる？
-- 4. trueField に 4 つめの物を足してみよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("重みの合計 Σ w_i ≤ 1（60 本の光線）", okW)
  , ("届く割合 T_i は光線に沿って増えない", okT)
  , ("Σ w_i + T_N = 1（光は「どこかで止まる」か「背景まで届く」）", okSum)
  , ("手で書いた勾配 = 有限差分（密度と色 " ++ show cnt ++ " 個、相対誤差 < 1e-4）", cnt >= 4 && worst < 1e-4)
  , ("密度がほぼ 0 の格子：色 = 背景の色", maxDiff3 (rayColor ry (gridOf empty)) bgcol < 1e-9)
  , ("とても濃い格子：最初のセルで止まり、そのセルの色になる", near cw0 (sigm 8) 1e-6 && near cw1 0.5 1e-6)
  , ("6×6×6 の格子・画像 2 枚で 40 回学習：誤差が下がる（" ++ fmtN l0 4 ++ " → " ++ fmtN l1 4 ++ "）", l1 < l0 && noNaN (U.toList (nDens mmT))) ]
  where
    (m, rs60) = withSeed 720 $ do
      ds <- replicateR 64 (rndIn (-1.5) 1.5)
      cs <- replicateR 192 (rndIn (-2) 2)
      rays <- replicateR 60 $ do
        a <- rndIn 0 6.3
        h <- rndIn (-1) 1.5
        u <- rndInt 0 7
        v <- rndInt 0 7
        pure (camRay a h 8 u v)
      pure ((makeNet 4) { nDens = U.fromList ds, nCol = U.fromList cs }, rays)
    results = [ let (_, smps, _) = renderRay r (gridOf m) in smps | r <- rs60 ]
    tsOf smps = 1 : map smT smps
    okW = and [ not (sumOf (map smW s) > 1 + 1e-12) | s <- results ]
    okT = and [ and (zipWith (\b a -> not (b > a + 1e-15)) (drop 1 (tsOf s)) (tsOf s)) | s <- results ]
    okSum = and [ null s || near (sumOf (map smW s) + lastOr 1 (tsOf s)) 1 1e-12 | s <- results ]
    -- 勾配 = 有限差分
    ry = camRay 0.7 0.4 8 4 3
    tgt@(tg0, tg1, tg2) = (0.2, 0.7, 0.4)
    nn = U.length (nDens m)
    (gD, gC) = runST $ do
      d <- UM.replicate nn 0
      c <- UM.replicate (3 * nn) 0
      _ <- rayGrad ry m (gridOf m) tgt d c
      (,) <$> U.freeze d <*> U.freeze c
    lossOf mm = let (c0, c1, c2) = rayColor ry (gridOf mm) in (c0 - tg0) * (c0 - tg0) + (c1 - tg1) * (c1 - tg1) + (c2 - tg2) * (c2 - tg2)
    cells = take 4 (uniq [ smCell s | s <- let (_, x, _) = renderRay ry (gridOf m) in x ])
    uniq = go Set.empty
      where go _ [] = []
            go seen (x : xs) = if Set.member x seen then go seen xs else x : go (Set.insert x seen) xs
    checks = [ let h = 1e-6
                   (idx, g, setV) = if which == 'd'
                                      then (cell, gD U.! cell, \v -> m { nDens = nDens m U.// [(cell, v)] })
                                      else (3 * cell + 1, gC U.! (3 * cell + 1), \v -> m { nCol = nCol m U.// [(3 * cell + 1, v)] })
                   keep = (if which == 'd' then nDens m else nCol m) U.! idx
                   lp = lossOf (setV (keep + h))
                   lm = lossOf (setV (keep - h))
                   fd = (lp - lm) / (2 * h)
               in abs (fd - g) / maxN 1e-6 (abs fd + abs g)
             | cell <- cells, which <- "dc" ]
    worst = foldl' maxN 0 checks
    cnt = length checks
    empty = (makeNet 4) { nDens = U.replicate 64 (-30) }
    wall = (makeNet 4) { nDens = U.replicate 64 8, nCol = U.generate 192 (\i -> if i `mod` 3 == 0 then 8 else 0) }
    (cw0, cw1, _) = rayColor ry (gridOf wall)
    -- 小さな学習：誤差が下がる
    vv = makeViews 2 6
    rs = concatMap vPx vv
    lossAll mm = let fld = gridOf mm
                 in foldl' (\s (r, (q0, q1, q2)) -> let (c0, c1, c2) = rayColor r fld in s + (c0 - q0) * (c0 - q0) + (c1 - q1) * (c1 - q1) + (c2 - q2) * (c2 - q2)) 0 rs / i2d (length rs)
    mm0 = makeNet 6
    l0 = lossAll mm0
    mmT = foldl' (\a _ -> snd (trainBatch a rs 0.05)) mm0 [1 .. 40 :: Int]
    l1 = lossAll mmT

maxDiff3 :: (Double, Double, Double) -> (Double, Double, Double) -> Double
maxDiff3 (a0, a1, a2) (b0, b1, b2) = maxN (maxN (maxN 0 (abs (a0 - b0))) (abs (a1 - b1))) (abs (a2 - b2))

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

-- ---- 画素の道具：小さな画像を配列で計算して、拡大して描く（たくさんの点を 1 つずつ描くより速い）
-- showPix x y w h iw ih f：iw × ih の画像（f x y = その画素の色 0〜255）を、左上 (x, y)・大きさ w × h で描く
showPix :: Float -> Float -> Float -> Float -> Int -> Int -> (Int -> Int -> RGB) -> Picture
showPix x y w h iw ih f = placePix x y w h iw ih (pixPic iw ih f)

-- 画像だけ先に作っておく（データが変わったときだけ作り直して World にしまう）
pixPic :: Int -> Int -> (Int -> Int -> RGB) -> Picture
pixPic iw ih f = let q v = fromIntegral (c8 v) in pixelImage iw ih 1 (\i j -> let (r, g, b) = f i j in (q r, q g, q b))

-- 作っておいた iw × ih の画像を、左上 (x, y)・大きさ w × h で置く
placePix :: Float -> Float -> Float -> Float -> Int -> Int -> Picture -> Picture
placePix x y w h iw ih img = Translate (x + w / 2) (y + h / 2) (Scale (w / i2f iw) (negate (h / i2f ih)) img)

-- 0〜1 の明るさ（長さ iw × ih の配列）を灰色の画像で
showGray :: Float -> Float -> Float -> Float -> Int -> Int -> U.Vector Double -> Picture
showGray x y w h iw ih v = showPix x y w h iw ih (\i j -> let g = f2 (255 * (v U.! (j * iw + i))) in (g, g, g))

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
