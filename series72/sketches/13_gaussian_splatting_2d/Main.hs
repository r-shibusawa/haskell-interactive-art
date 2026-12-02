-- ============================================
-- 72-13 ガウシアン・スプラッティング（2D おもちゃ版）─ 絵を「ぼんやりした楕円（ガウス分布）」の重ね合わせで表す
--   楕円 i は 位置 μ・形（2 方向の大きさと回転）・色 c・不透明度 o を持つ。画素 p での不透明さ α_i = o_i exp(−½ dᵀΣ⁻¹d)（d = p − μ）
--   手前から順に重ねる：色 = Σ T_i α_i c_i + T_N × 背景、T_i = Π_{j<i}(1 − α_j)（12 の NeRF と同じ式）。奥から順に重ねても同じ結果
--   目標の絵との差の二乗が小さくなるように、全部のパラメータを勾配降下（Adam）で動かす。本物の 3DGS は 3D の楕円体を何十万個も使う
-- 操作：スペース 学習 止める/再開 / R 最初から / ↑↓ 楕円の数 / E 楕円の輪郭 / 1 2 3 目標の絵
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
import Data.Foldable (toList)
ts :: Int
ts = 40                                       -- ★ 目標の絵の大きさ（画素）

bg2 :: (Double, Double, Double)
bg2 = (0.05, 0.06, 0.09)                      -- 背景の色

-- ★ 学習率：μx μy 大きさx 大きさy 回転 r g b 不透明度
lrs :: U.Vector Double
lrs = U.fromList [0.25, 0.25, 0.04, 0.04, 0.05, 0.06, 0.06, 0.06, 0.06]

-- 楕円 i のパラメータは gs の 9i〜9i+8：[μx, μy, log 大きさx, log 大きさy, 回転, 色 r g b（の生の値）, 不透明度（の生の値）]
-- 並び順 = 奥行き（手前から）
data Adam = Adam { adM, adV :: !(U.Vector Double), adK :: !Int }

data World = World
  { wNG      :: !Int                          -- ★ 楕円の数
  , wTrain   :: !Bool
  , wShowEll :: !Bool
  , wPicNo   :: !Int                          -- 目標の絵
  , wGs      :: !(U.Vector Double)
  , wAdam    :: !Adam
  , wTarget  :: !(U.Vector Double)            -- 目標の絵（画素ごとに r g b）
  , wLoss    :: Seq.Seq Double
  , wIters   :: !Int
  , wOutPic  :: Picture
  , wTest    :: [(String, Bool)] }

world0 :: World
world0 = restart (World 64 True True 1 U.empty (Adam U.empty U.empty 0) U.empty Seq.empty 0 Blank [])

main :: IO ()
main = runSketch (sketch "72-13 Gaussian splatting (2D toy)" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \_ _ w -> pure (step w)
  , skDraw  = draw
  , skEvent = event }

-- Math.hypot(a, b) と同じ計算
hypot2 :: Double -> Double -> Double
hypot2 a b = let x = abs a
                 y = abs b
                 mx = max x y
                 n1 = x / mx
                 n2 = y / mx
             in if mx == 0 then 0 else sqrt (n1 * n1 + n2 * n2) * mx

-- 目標の絵（式で描く）。長さ 3 n² の配列
makeTarget :: Int -> Int -> U.Vector Double
makeTarget k n = U.fromList (concat [ let (a, b, c) = pix x y in [a, b, c] | y <- [0 .. n - 1], x <- [0 .. n - 1] ])
  where
    pix x y =
      let u = (i2d x + 0.5) / i2d n
          v = (i2d y + 0.5) / i2d n
      in case k of
           1 -> let c0 = if v < 0.65 then (0.25 + 0.3 * v, 0.45 + 0.3 * v, 0.85) else (0.25, 0.6, 0.3)   -- 家と太陽
                    c1 = if hypot2 (u - 0.78) (v - 0.2) < 0.11 then (1, 0.85, 0.3) else c0
                    c2 = if u > 0.2 && u < 0.55 && v > 0.45 && v < 0.75 then (0.9, 0.85, 0.75) else c1
                    c3 = if v > 0.25 && v <= 0.45 && abs (u - 0.375) < (v - 0.25) * 1.1 then (0.8, 0.25, 0.25) else c2
                in if u > 0.32 && u < 0.42 && v > 0.58 && v < 0.75 then (0.4, 0.25, 0.15) else c3
           2 -> let r = hypot2 (u - 0.5) (v - 0.5)                                                       -- 同心円
                in if odd (floorI (r * 10)) then (0.95, 0.3, 0.6) else (0.2, 0.8, 0.6)
           _ -> (0.5 + 0.5 * sin (6 * u), 0.5 + 0.5 * sin (5 * v + 1), 0.5 + 0.5 * cos (4 * (u + v)))      -- なめらかな模様

sigm :: Double -> Double
sigm a = 1 / (1 + exp (negate a))

initGauss :: Int -> Double -> Int -> U.Vector Double
initGauss n size sd = U.fromList (concat (withSeed sd (replicateR n one)))
  where
    ls = log (size / sqrt (i2d n) * 0.7)
    one = do
      x <- rndIn 0 size
      y <- rndIn 0 size
      th <- rndIn 0 pi
      r <- randn
      g <- randn
      b <- randn
      pure [x, y, ls, ls, th, r * 0.5, g * 0.5, b * 0.5, 0]

-- 楕円ごとの値を先に計算しておく（画素ごとに計算し直さない）：10 個ずつ [mx, my, cos, sin, sx, sy, o, cr, cg, cb]
prep :: U.Vector Double -> U.Vector Double
prep g = U.concatMap one (U.enumFromN 0 (U.length g `div` 9))
  where one i = let p j = g U.! (9 * i + j)
                in U.fromList [p 0, p 1, cos (p 4), sin (p 4), exp (p 2), exp (p 3), sigm (p 8), sigm (p 5), sigm (p 6), sigm (p 7)]

-- → (α, u, v)。q > 40（α < 1e-9）は 0 とみなす
alphaAt :: U.Vector Double -> Int -> Double -> Double -> (Double, Double, Double)
{-# INLINE alphaAt #-}
alphaAt pp i px py =
  let e j = U.unsafeIndex pp (10 * i + j)
      dx = px - e 0
      dy = py - e 1
      c = e 2
      s = e 3
      u = c * dx + s * dy
      v = negate s * dx + c * dy
      q = (u * u) / (e 4 * e 4) + (v * v) / (e 5 * e 5)
  in (if q > 40 then 0 else min 0.99 (e 6 * exp (-0.5 * q)), u, v)

-- ★ 1 画素の色：手前から順に重ねる（pp = prep の結果）。(色, 最後に残った T)
renderPixel :: U.Vector Double -> Double -> Double -> ((Double, Double, Double), Double)
renderPixel pp px py = go 0 1 0 0 0
  where
    n = U.length pp `div` 10
    (b0, b1, b2) = bg2
    go !i !tr !c0 !c1 !c2
      | i >= n = ((c0 + tr * b0, c1 + tr * b1, c2 + tr * b2), tr)
      | otherwise =
          let !(!a, _, _) = alphaAt pp i px py
              e j = U.unsafeIndex pp (10 * i + j)
              (d0, d1, d2) = if a > 0 then (c0 + tr * a * e 7, c1 + tr * a * e 8, c2 + tr * a * e 9) else (c0, c1, c2)
          in go (i + 1) (tr * (1 - a)) d0 d1 d2

-- 奥から「上に重ねる」式
renderBackToFront :: U.Vector Double -> Double -> Double -> (Double, Double, Double)
renderBackToFront g px py = foldl' one bg2 [n - 1, n - 2 .. 0]
  where
    pp = prep g
    n = U.length g `div` 9
    one (c0, c1, c2) i = let (a, _, _) = alphaAt pp i px py
                             s k = sigm (g U.! (9 * i + 5 + k))
                         in (a * s 0 + (1 - a) * c0, a * s 1 + (1 - a) * c1, a * s 2 + (1 - a) * c2)

-- ★ 誤差と勾配（手で書いた逆伝播）。dC/dα_i = T_i c_i − (後ろの色の合計) / (1 − α_i)
-- wantG = False なら誤差だけ（勾配は空）。勾配は 9 個ずつ、画素の数で割る前の合計
lossGrad :: U.Vector Double -> U.Vector Double -> Int -> Bool -> (Double, U.Vector Double)
lossGrad g tgt n wantG = runST $ do
  let ng = U.length g `div` 9
      pp = prep g
      (b0, b1, b2) = bg2
  gr <- UM.replicate (if wantG then 9 * ng else 0) 0
  ra <- UM.replicate ng 0
  ru <- UM.replicate ng 0
  rv <- UM.replicate ng 0
  rt <- UM.replicate ng 0
  let add k !v = UM.unsafeRead gr k >>= \o -> UM.unsafeWrite gr k (o + v)
      pixel !loss (x, y) = do
        let px = i2d x + 0.5
            py = i2d y + 0.5
            fwd !i !tr !c0 !c1 !c2
              | i >= ng = pure ((c0 + tr * b0, c1 + tr * b1, c2 + tr * b2), tr)
              | otherwise = do
                  let !(!a, !u, !v) = alphaAt pp i px py
                      e j = U.unsafeIndex pp (10 * i + j)
                  when wantG $ do { UM.unsafeWrite ra i a; UM.unsafeWrite ru i u; UM.unsafeWrite rv i v; UM.unsafeWrite rt i tr }
                  if a > 0 then fwd (i + 1) (tr * (1 - a)) (c0 + tr * a * e 7) (c1 + tr * a * e 8) (c2 + tr * a * e 9)
                           else fwd (i + 1) (tr * (1 - a)) c0 c1 c2
        ((r0, r1, r2), tn) <- fwd 0 1 0 0 0
        let t k = tgt U.! (3 * (y * n + x) + k)
            e0 = r0 - t 0
            e1 = r1 - t 1
            e2 = r2 - t 2
            loss' = loss + (e0 * e0 + e1 * e1 + e2 * e2)
        when wantG $ do
          let back i !h0 !h1 !h2 = when (i >= 0) $ do
                al <- UM.unsafeRead ra i
                ti <- UM.unsafeRead rt i
                let e j = U.unsafeIndex pp (10 * i + j)
                    cc0 = e 7; cc1 = e 8; cc2 = e 9
                    dA = 0 + 2 * e0 * (ti * cc0 - h0 / (1 - al)) + 2 * e1 * (ti * cc1 - h1 / (1 - al)) + 2 * e2 * (ti * cc2 - h2 / (1 - al))
                add (9 * i + 5) (2 * e0 * ti * al * cc0 * (1 - cc0))
                add (9 * i + 6) (2 * e1 * ti * al * cc1 * (1 - cc1))
                add (9 * i + 7) (2 * e2 * ti * al * cc2 * (1 - cc2))
                let h0' = h0 + ti * al * cc0
                    h1' = h1 + ti * al * cc1
                    h2' = h2 + ti * al * cc2
                when (not (al >= 0.99 || al == 0)) $ do          -- 上限で止まっている所・遠すぎる所は動かない
                  u <- UM.unsafeRead ru i
                  v <- UM.unsafeRead rv i
                  let sx = e 4; sy = e 5; o = e 6; c = e 2; s = e 3
                      dq = -0.5 * al * dA                         -- dL/dq
                  add (9 * i + 0) (dq * negate (2 * u * c / (sx * sx) - 2 * v * s / (sy * sy)))
                  add (9 * i + 1) (dq * negate (2 * u * s / (sx * sx) + 2 * v * c / (sy * sy)))
                  add (9 * i + 2) (dq * (-2 * u * u / (sx * sx)))
                  add (9 * i + 3) (dq * (-2 * v * v / (sy * sy)))
                  add (9 * i + 4) (dq * 2 * u * v * (1 / (sx * sx) - 1 / (sy * sy)))
                  add (9 * i + 8) (dA * al * (1 - o))     -- α = o·exp(…)、do/draw = o(1 − o)
                back (i - 1) h0' h1' h2'
          back (ng - 1) (tn * b0) (tn * b1) (tn * b2)
        pure loss'
  total <- foldlM' pixel 0 [ (x, y) | y <- [0 .. n - 1], x <- [0 .. n - 1] ]
  gv <- U.freeze gr
  pure (total / i2d (n * n), gv)

foldlM' :: Monad m => (b -> a -> m b) -> b -> [a] -> m b
foldlM' f = go
  where go !acc [] = pure acc
        go !acc (x : xs) = f acc x >>= \a -> go a xs

lossOnly :: U.Vector Double -> U.Vector Double -> Int -> Double
lossOnly g tgt n = fst (lossGrad g tgt n False)

-- Adam で 1 歩。(誤差, 新しいパラメータ, 新しい Adam)
adamStep :: U.Vector Double -> Adam -> U.Vector Double -> Int -> (Double, U.Vector Double, Adam)
adamStep g a tgt n =
  let (loss, grads) = lossGrad g tgt n True
      k = adK a + 1
      nn = i2d (n * n)
      gk i = (grads U.! i) / nn
      m' = U.imap (\i m -> 0.9 * m + 0.1 * gk i) (adM a)
      v' = U.imap (\i v -> 0.999 * v + 0.001 * gk i * gk i) (adV a)
      c1 = 1 - 0.9 ** i2d k
      c2 = 1 - 0.999 ** i2d k
      g' = U.imap (\i p -> let j = i `mod` 9
                               p' = p - (lrs U.! j * (m' U.! i)) / c1 / (sqrt ((v' U.! i) / c2) + 1e-8)
                           in if j == 2 || j == 3 then clampv p' (log 0.4) (log (i2d n / 2))
                              else if j <= 1 then clampv p' (-2) (i2d n + 2) else p') g
  in (loss, g', Adam m' v' k)

restart :: World -> World
restart w =
  let tgt = makeTarget (wPicNo w) ts
      g = initGauss (wNG w) (i2d ts) 13
      z = U.replicate (U.length g) 0
  in renderOut w { wTarget = tgt, wGs = g, wAdam = Adam z z 0, wLoss = Seq.empty, wIters = 0 }

renderOut :: World -> World
renderOut w = let pp = prep (wGs w)
                  img = U.generate (ts * ts) (\i -> fst (renderPixel pp (i2d (i `mod` ts) + 0.5) (i2d (i `div` ts) + 0.5)))
                  q v = 255 * f2 (clampv v 0 1)
              in img `seq` w { wOutPic = pixPic ts ts (\x y -> let (r, g, b) = img U.! (y * ts + x) in (q r, q g, q b)) }

step :: World -> World
step w0 = renderOut (if wTrain w0 then foldl' one w0 [1 .. reps] else w0)
  where
    reps = if wNG w0 <= 16 then 3 else if wNG w0 <= 32 then 2 else 1 :: Int
    one w _ = let (l, g', a') = adamStep (wGs w) (wAdam w) (wTarget w) ts
                  it = wIters w + 1
                  h = if it `mod` 2 == 0 then wLoss w Seq.|> logBase 10 (maxN 1e-5 l) else wLoss w
              in w { wGs = g', wAdam = a', wIters = it, wLoss = if Seq.length h > 500 then Seq.drop 1 h else h }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Gaussian splatting (2D toy): stack translucent ellipses to make a picture"
      ("Space training " ++ onOff (wTrain w) ++ "   R restart   Up/Down number of ellipses " ++ show (wNG w) ++ "   E outlines " ++ onOff (wShowEll w)
       ++ "   1 2 3 target picture   steps " ++ show (wIters w))
  , placePix x1 y1 isz isz ts ts (pixPic ts ts (\x y -> let c k = 255 * f2 (wTarget w U.! (3 * (y * ts + x) + k)) in (c 0, c 1, c 2)))
  , placePix x2 y1 isz isz ts ts (wOutPic w)
  , note ("Target " ++ show ts ++ "x" ++ show ts) x1 (y1 - 10) ink 14
  , note (show (wNG w) ++ " ellipses stacked (white = 1-sigma outline)") x2 (y1 - 10) lid 14
  , if wShowEll w then Pictures (map outline [0 .. wNG w - 1]) else Blank
  , if gw' > 160
      then let g = G gx 130 gw' 200 0 500 (-3) (-0.5)
               ty = gy g + gh g + 60
           in Pictures
                [ plotAxes g "training (x2 steps)" "error (mean square of pixel colors, log10)" [0, 250, 500] [-3, -2, -1]
                , drawCurve g (toList (wLoss w)) amb 2 0
                , note "Each ellipse has 9 parameters" gx ty ink 14
                , note "position 2, size 2, rotation 1, color 3, opacity 1" gx (ty + 22) dimc 14
                , note ("All " ++ show (9 * wNG w) ++ " move a little by the gradient") gx (ty + 44) dimc 14
                , note "More ellipses draw finer detail (Up)" gx (ty + 74) dimc 14
                , note "NeRF (12) probes space along each ray," gx (ty + 104) dimc 14
                , note "here ellipses are just 'splatted' on the screen -> fast" gx (ty + 124) dimc 14 ]
      else Blank
  , drawSelfTest env (wTest w) ]
  where
    sc = min 8.5 ((envW env - 140) / (3 * i2f ts))
    isz = i2f ts * sc
    x1 = 30
    y1 = 112
    x2 = x1 + isz + 30
    gx = x2 + isz + 50
    gw' = envW env - gx - 40
    onOff v = if v then "ON" else "OFF"
    box = (x2, y1, isz, isz)                  -- 絵の外ははみ出さない
    outline i =
      let p j = wGs w U.! (9 * i + j)
          cx = x2 + f2 (p 0) * sc
          cy = y1 + f2 (p 1) * sc
          rx = f2 (exp (p 2)) * sc
          ry = f2 (exp (p 3)) * sc
          th = f2 (p 4)
          pt k = let t = 2 * pi * i2f k / 24
                     ex = rx * cos t
                     ey = ry * sin t
                 in (cx + ex * cos th - ey * sin th, cy + ex * sin th + ey * cos th)
      in Color (colA (40 + 140 * f2 (sigm (p 8))) (255, 255, 255)) (Pictures [ lineIn box 1 (pt k) (pt (k + 1)) | k <- [0 .. 23 :: Int] ])

event :: Env -> Event -> World -> IO World
event _ ev w = pure $ case ev of
  EventKey (SpecialKey KeySpace) Down _ _ -> w { wTrain = not (wTrain w) }
  EventKey (SpecialKey KeyUp) Down _ _ -> restart w { wNG = min 128 (wNG w * 2) }
  EventKey (SpecialKey KeyDown) Down _ _ -> restart w { wNG = max 8 (wNG w `div` 2) }
  EventKey (Char c) Down _ _
    | c `elem` "rR" -> restart w
    | c `elem` "eE" -> w { wShowEll = not (wShowEll w) }
    | c `elem` "123" -> restart w { wPicNo = fromEnum c - fromEnum '0' }
  _ -> w

-- ---------- やってみよう ----------
-- 1. 楕円を 8 個にすると、どんな絵になる？ 128 個では？
-- 2. 2（同心円）は楕円でまねしやすい？ 細い輪はどう表される？
-- 3. lrs の不透明度の学習率を 0 にすると（全部半分すきとおったまま）どうなる？
-- 4. 楕円の輪郭を見ながら学習を止めて、1 つ 1 つの楕円が何を担当しているか見よう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("届く割合 T_i は重ねるたびに増えない", okT)
  , ("重み Σ T_i α_i ≤ 1（残りは背景）", okW)
  , ("手前から足す式 = 奥から順に「上に重ねる」式（1e-12）", eq < 1e-12)
  , ("手で書いた勾配 = 有限差分（楕円 3 個 × 9 パラメータ、相対誤差 " ++ toExpN 1 worst ++ " < 1e-4）", worst < 1e-4)
  , ("大きな楕円 1 つのまん中：色 = α × 楕円の色 + (1 − α) × 背景", near c10 (a1 * sigm 3 + (1 - a1) * b0) 1e-12 && near c12 (a1 * 0.5 + (1 - a1) * b2) 1e-12)
  , ("楕円 6 個・10×10 の絵で 30 回学習：誤差が下がる（" ++ fmtN l0 4 ++ " → " ++ fmtN l1 4 ++ "）", l1 < l0 && noNaN (U.toList gT)) ]
  where
    n = 10
    g0 = initGauss 6 (i2d n) 5
    tgt = makeTarget 1 n
    (b0, _, b2) = bg2
    -- 1 画素ずつ：T が増えないか、重みの合計、2 つの式の差
    pixInfo (x, y) =
      let pp = prep g0
          px = i2d x + 0.5
          py = i2d y + 0.5
          ng = U.length pp `div` 10
          recs = snd (foldl' (\(tr, acc) i -> let (a, _, _) = alphaAt pp i px py in (tr * (1 - a), acc ++ [(tr, a)])) (1, []) [0 .. ng - 1])
          ws = foldl' (\s (t, a) -> s + t * a) 0 recs
          incr = or (zipWith (\(t1, _) (t0, _) -> t1 > t0 + 1e-15) (drop 1 recs) recs)
          ((r0, r1, r2), tn) = renderPixel pp px py
          (q0, q1, q2) = renderBackToFront g0 px py
      in (not incr, not (ws + tn > 1 + 1e-12 || ws > 1 + 1e-12), maxN (maxN (abs (q0 - r0)) (abs (q1 - r1))) (abs (q2 - r2)))
    infos = map pixInfo [ (x, y) | y <- [0 .. n - 1], x <- [0 .. n - 1] ]
    okT = and [ a | (a, _, _) <- infos ]
    okW = and [ b | (_, b, _) <- infos ]
    eq = foldl' (\m (_, _, d) -> maxN m d) 0 infos
    -- 楕円の形を少しずつ変える（円だと回転の勾配が 0 になる）
    g1 = U.imap (\k v -> if k `mod` 9 == 3 then v + 0.1 * i2d (k `div` 9 + 1) else v) g0
    grads = snd (lossGrad g1 tgt n True)
    worst = foldl' maxN 0 [ let h = 1e-6
                                keep = g1 U.! (9 * i + j)
                                lp = lossOnly (g1 U.// [(9 * i + j, keep + h)]) tgt n
                                lm = lossOnly (g1 U.// [(9 * i + j, keep - h)]) tgt n
                                fd = ((lp - lm) / (2 * h)) * i2d n * i2d n
                                an = grads U.! (9 * i + j)
                            in abs (fd - an) / (abs fd + abs an + 1e-3)
                          | i <- [0, 2, 5], j <- [0 .. 8] ]
    oneG = U.fromList [5, 5, log 30, log 30, 0, 3, -3, 0, 4.5]
    ((c10, _, c12), _) = renderPixel (prep oneG) 5 5
    a1 = min 0.99 (sigm 4.5)
    l0 = lossOnly g1 tgt n
    (gT, _) = foldl' (\(g, a) _ -> let (_, g', a') = adamStep g a tgt n in (g', a')) (g1, Adam z z 0) [1 .. 30 :: Int]
    z = U.replicate (U.length g1) 0
    l1 = lossOnly gT tgt n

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
