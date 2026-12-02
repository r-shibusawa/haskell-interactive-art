-- ============================================
-- 72-10 上から見た地図（BEV）─ 車の前向きカメラの画像を、真上から見た図（鳥の目 = Bird's-Eye View）に作り変える
--   道路の面は平らなので、道路の点 (X, Z) と画像の点 (u, v) は 3×3 の行列 H（平面の射影変換）で 1 対 1 に結ばれる
--   H は道路の上の 4 点と、それが写る画素から求まる（連立方程式 8 本）。逆に H⁻¹ で画像の点 → 道路の上の位置（距離）がわかる
--   ただし「道路の面の上にある」と仮定するので、高さのある物（車・人）は奥へ引きのばされて写る。足もと（接地点）の位置は正しい
--   → 79 の自動運転で使う BEV の考え方。射影変換そのものはシリーズ 39 の 03
-- 操作：← → カメラの下向きの角度 / ↑↓ 道路のカーブ / スペース 走る / 1 2 4 点の位置 / カメラ画像をクリック = その点の道路の上の位置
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

camW, camH, bw, bh :: Int
camW = 240                                    -- ★ カメラ画像の大きさ（画素）
camH = 150
bw = 140                                      -- BEV の画像の大きさ
bh = 180

camF, camHgt :: Double
camF = 170                                    -- ★ 焦点距離（画素）
camHgt = 1.4                                  -- ★ カメラの高さ（m）

bx0, bx1, bz0, bz1 :: Double                  -- BEV の範囲（m）
bx0 = -7
bx1 = 7
bz0 = 3
bz1 = 33

-- 道路の上の物（横の位置 x、前の位置 z、幅 w、長さ l、高さ h、色）
data Obst = Obst { oX, oZ, oW, oL, oH :: !Double, oCol :: !RGB }

obstacles :: [Obst]
obstacles = [Obst 1.75 14 1.8 4 1.5 (80, 150, 240), Obst (-1.9) 24 1.8 4.2 1.6 (240, 140, 80), Obst 4.4 9 0.5 0.5 1.7 (250, 210, 90)]

type Img = U.Vector (Float, Float, Float)

data World = World
  { wPitch   :: !Double                       -- ★ カメラの下向きの角度
  , wCurve   :: !Double                       -- ★ 道路のカーブ
  , wZOff    :: !Double                       -- 走った距離
  , wDriving :: !Bool
  , wPts     :: !Int                          -- 4 点の選び方
  , wClick   :: Maybe (Double, Double)
  , wH, wHinv :: Maybe M3
  , wQuad    :: [(Double, Double)]
  , wCamPic, wBevPic :: Picture
  , wCamV, wBevV :: Img                       -- 画像の画素（0〜255）
  , wTest    :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "72-10 Bird's-eye view" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \_ _ w -> pure (if wDriving w then renderAll w { wZOff = wZOff w + 0.15 } else w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = renderAll (updateH (World 0.12 0.004 0 True 1 Nothing Nothing Nothing [] Blank Blank U.empty U.empty []))

-- ---- カメラ（世界：X 右・Y 上・Z 前。カメラ：x 右・y 下・z 前）
-- カメラの軸（右 r、下 d、前 f）を行にした行列
camAxes :: Double -> M3
camAxes ph = M3 (P3 1 0 0) (P3 0 (negate (cos ph)) (negate (sin ph))) (P3 0 (negate (sin ph)) (cos ph))

toCam :: M3 -> P3 -> P3
toCam ax (P3 x y z) = mVec ax (P3 x (y - camHgt) z)

projectGround :: M3 -> Double -> Double -> P3   -- 道路の点 (X, 0, Z) → 画素 (u, v) と奥行き
projectGround ax x z = let P3 c0 c1 c2 = toCam ax (P3 x 0 z) in P3 ((camF * c0) / c2 + i2d camW / 2) ((camF * c1) / c2 + i2d camH / 2) c2

-- ★ 4 点の対応から H を求める（h33 = 1 として 8 つの未知数の連立方程式）。src = 道路の (X, Z)、dst = 画素 (u, v)
homography4 :: [(Double, Double)] -> [(Double, Double)] -> Maybe M3
homography4 src dst =
  let rows = concat [ [([x, z, 1, 0, 0, 0, negate u * x, negate u * z], u), ([0, 0, 0, x, z, 1, negate v * x, negate v * z], v)] | ((x, z), (u, v)) <- zip src dst ]
  in case solveLin (map fst rows) (map snd rows) of
       Just [h0, h1, h2, h3, h4, h5, h6, h7] -> Just (M3 (P3 h0 h1 h2) (P3 h3 h4 h5) (P3 h6 h7 1))
       _ -> Nothing

applyH :: M3 -> (Double, Double) -> P3        -- (x', y', w)
applyH h (x, y) = let w = mAt h 2 0 * x + mAt h 2 1 * y + mAt h 2 2
                  in P3 ((mAt h 0 0 * x + mAt h 0 1 * y + mAt h 0 2) / w) ((mAt h 1 0 * x + mAt h 1 1 * y + mAt h 1 2) / w) w

inv3 :: M3 -> Maybe M3                        -- 余因子で逆行列
inv3 m = let d = mDet m
             others i = [ k | k <- [0 .. 2], k /= i ]
             c i j = let [r0, r1] = others i; [s0, s1] = others j in mAt m r0 s0 * mAt m r1 s1 - mAt m r0 s1 * mAt m r1 s0
         in if abs d < 1e-15 || isNaN d then Nothing else Just (mFromF (\i j -> ((if odd (i + j) then -1 else 1) * c j i) / d))

chosenGround :: Int -> [(Double, Double)]
chosenGround k = if k == 1 then [(-1.75, 6), (1.75, 6), (1.75, 20), (-1.75, 20)] else [(-4, 8), (3, 5), (5, 28), (-3, 18)]

updateH :: World -> World
updateH w = let ax = camAxes (wPitch w)
                q4 = chosenGround (wPts w)
                hm = homography4 q4 [ (u, v) | (x, z) <- q4, let P3 u v _ = projectGround ax x z ]
            in w { wQuad = q4, wH = hm, wHinv = hm >>= inv3 }

-- ---- 世界を描く（光線を飛ばす）
laneX :: Double -> Double -> Double
laneX k z = k * z * z

roadCol :: World -> Double -> Double -> RGB    -- 2 車線の道路：はしの白線（実線）と、まん中の点線
roadCol w x z =
  let zz = z + wZOff w
      a = abs (x - laneX (wCurve w) z)
  in if abs (a - 3.5) < 0.1 || (a < 0.08 && jsMod zz 6 < 3) then (235, 235, 225)
     else if a > 3.6 then (60 + 20 * i2f ((floorI zz + floorI x) .&. 1), 90, 60)          -- 道のわきの草
     else (70 + 8 * i2f ((floorI (zz * 2) `xor` floorI (x * 2)) .&. 1), 72, 78)

-- 物の箱（今の位置）：角 lo と hi。ほかの車も走っているので、ゆっくり近づく（6〜46 m）
-- 画面の上で箱が写る範囲（u の最小・最大、v の最小・最大）も求めておく。その外の画素の光線は箱に当たらないので調べない（速くするため）
obstBoxes :: World -> [(P3, P3, Obst, (Double, Double, Double, Double))]
obstBoxes w = [ (lo, hi, ob, (minimum us - 1, maximum us + 1, minimum vs - 1, maximum vs + 1))
              | ob <- obstacles
              , let oz = 6 + jsMod (jsMod (oZ ob - 0.3 * wZOff w) 40 + 40) 40
              , let lx = laneX (wCurve w) oz
              , let lo = P3 (oX ob + lx - oW ob / 2) 0 (oz - oL ob / 2)
              , let hi = P3 (oX ob + lx + oW ob / 2) (oH ob) (oz + oL ob / 2)
              , let corners = [ toCam (camAxes (wPitch w)) (P3 x y z) | x <- [px3 lo, px3 hi], y <- [py3 lo, py3 hi], z <- [pz3 lo, pz3 hi] ]
              , let us = [ (camF * c0) / c2 + i2d camW / 2 | P3 c0 _ c2 <- corners ]
              , let vs = [ (camF * c1) / c2 + i2d camH / 2 | P3 _ c1 c2 <- corners ] ]

-- 光線と箱の交わり（3 つの軸の板ではさむ）。平行で外なら t0 = 1e9 にして終わり（p5.js 版と同じ）
slab3 :: Double -> Double -> Double -> Double -> Double -> Double -> Double -> Double -> Double -> (Double, Double)
slab3 dx dy dz lx hx ly hy lz hz =
  let (s0, a0, b0) = slab1 dx 0 lx hx 0 1e9
      (s1, a1, b1) = slab1 dy camHgt ly hy a0 b0
      (s2, a2, b2) = slab1 dz 0 lz hz a1 b1
  in if s0 then (1e9, b0) else if s1 then (1e9, b1) else if s2 then (1e9, b2) else (a2, b2)

slab1 :: Double -> Double -> Double -> Double -> Double -> Double -> (Bool, Double, Double)
slab1 dk ok l h t0 t1
  | abs dk < 1e-12 = (ok < l || ok > h, t0, t1)
  | otherwise = let a = (l - ok) / dk; b = (h - ok) / dk in (False, max t0 (min a b), min t1 (max a b))
{-# INLINE slab1 #-}

castCam :: World -> [(P3, P3, Obst, (Double, Double, Double, Double))] -> M3 -> Int -> Int -> RGB
castCam w boxes ax u v =
  let dc0 = (i2d u + 0.5 - i2d camW / 2) / camF
      dc1 = (i2d v + 0.5 - i2d camH / 2) / camF
      dw@(P3 dwx dwy dwz) = vAdd (vAdd (vMul (mRow ax 0) dc0) (vMul (mRow ax 1) dc1)) (vMul (mRow ax 2) 1)
      o = P3 0 camHgt 0
      best0 = if dwy < -1e-9 then negate camHgt / dwy else 1 / 0
      pu = i2d u + 0.5
      pv = i2d v + 0.5
      box (!best, cl) (P3 lx ly lz, P3 hx hy hz, ob, (u0, u1, v0, v1)) =
        if pu < u0 || pu > u1 || pv < v0 || pv > v1 then (best, cl) else
        let !(t0, t1) = slab3 dwx dwy dwz lx hx ly hy lz hz
        in if t0 <= t1 && t0 < best
             then let P3 _ py _ = vAdd o (vMul dw t0)
                  in (t0, Just (mixCol (oCol ob) (20, 20, 30) (f2 (clampv (if py / oH ob < 0.25 then 0.5 else 0) 0 1))))
             else (best, cl)
      (bestF, colF) = foldl' box (best0, Nothing) boxes
  in case colF of
       Just c -> c
       Nothing -> if not (isFin bestF) || bestF > 200 then (40, 48, 70)   -- 空
                  else let P3 px _ pz = vAdd o (vMul dw bestF) in roadCol w px pz

renderAll :: World -> World
renderAll w =
  let ax = camAxes (wPitch w)
      boxes = obstBoxes w
      rnd8 (r, g, b) = (i2f (c8 r), i2f (c8 g), i2f (c8 b))   -- 画素は 0〜255 の整数にしまう
      cam = U.generate (camW * camH) (\k -> let (v, u) = k `divMod` camW in rnd8 (castCam w boxes ax u v)) :: Img
      -- ★ BEV の画素 → 道路の (X, Z) → H → カメラ画像の画素を拾う
      bev = U.generate (bw * bh) (\k ->
              let (j, i) = k `divMod` bw
                  x = bx0 + ((i2d i + 0.5) / i2d bw) * (bx1 - bx0)
                  z = bz1 - ((i2d j + 0.5) / i2d bh) * (bz1 - bz0)
                  P3 qu qv qw = maybe (P3 (-1) (-1) (-1)) (`applyH` (x, z)) (wH w)
                  u = floorI qu
                  v = floorI qv
              in if qw > 0 && u >= 0 && v >= 0 && u < camW && v < camH then cam U.! (v * camW + u) else panelc) :: Img
  in w { wCamV = cam, wBevV = bev, wCamPic = pixPic camW camH (\i j -> cam U.! (j * camW + i)), wBevPic = pixPic bw bh (\i j -> bev U.! (j * bw + i)) }

-- ---- 描く
draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Bird's-eye view: the road homography H turns the camera image into a top view"
      ("Left/Right tilt " ++ fmtN ((wPitch w * 180) / pi) 1 ++ "°   Up/Down curve " ++ fmtN (wCurve w * 1000) 0 ++ "   Space drive "
       ++ (if wDriving w then "ON" else "OFF") ++ "   1 2 choice of 4 points   click the camera image = position on the road")
  , placePix cx cy (fcw * cs) (fch * cs) camW camH (wCamPic w)
  , note ("Forward camera (height " ++ jsNum camHgt ++ " m)") cx (cy - 10) ink 14
  , Color (col amb) (thickPath 2 (camQuad ++ take 1 camQuad))
  , Color (col amb) (Pictures [ circleAt x y 8 | (x, y) <- camQuad ])
  , Color (colA 160 sky) (lineW 1 (cx, cy + f2 vh * cs) (cx + fcw * cs, cy + f2 vh * cs))
  , note "Horizon (Z -> inf)" (cx + 6) (cy + f2 vh * cs - 4) sky 14
  -- BEV
  , placePix bx by (i2f bw * bs) (i2f bh * bs) bw bh (wBevPic w)
  , note "Top view (BEV)" bx (by - 10) ink 14
  , Color (col amb) (thickPath 2 (bevQuad ++ take 1 bevQuad))
  , Pictures [ let (qx, qy) = toB bx0 (i2d z) in sayRM (show z ++ " m") (qx - 4) qy 14 (col dimc) | z <- [5, 10 .. 30 :: Int] ]
  , let (carX, carY) = toB 0 bz0 in Color (col lid) (Polygon [(carX, carY - 12), (carX - 7, carY), (carX + 7, carY)])
  , case wClick w of
      Just (u, v) ->
        let g = fmap (`applyH` (u, v)) (wHinv w)
        in Pictures
             [ Color (col mag) (ringAt (cx + f2 u * cs) (cy + f2 v * cs) 14 2)
             , case g of
                 Just (P3 gx gz gw') | gw' > 0 ->
                   let (qx, qy) = toB gx gz
                   in Pictures [ Color (col mag) (ringAt qx qy 14 2)
                               , note ("Clicked -> road X = " ++ fmtN gx 2 ++ " m, Z = " ++ fmtN gz 2 ++ " m (" ++ fmtN (hypot gx gz) 1 ++ " m away)") cx (cy + fch * cs + 30) mag 14 ]
                 _ -> note "Clicked above the horizon: not a road point" cx (cy + fch * cs + 30) mag 14 ]
      Nothing -> note "Click the road in the image to get its position" cx (cy + fch * cs + 30) dimc 14
  , note "H (road (X, Z, 1) -> pixel) from the 4 yellow points" cx ty amb 14
  , case wH w of
      Just hm -> Pictures [ note (joinWith "  " [ padL 9 (fmtN v (if abs v < 1 then 4 else 1)) | j <- [0 .. 2], let v = mAt hm i j ]) (cx + 10) (ty + 24 + i2f i * 20) ink 14 | i <- [0 .. 2] ]
      Nothing -> Blank
  , Pictures [ note ln cx (ty + 100 + 20 * i2f i) dimc 14 | (i, ln) <- zip [0 :: Int ..] (wrapText (bx - cx - 60) 14
      "Cars and people are drawn as if they lay on the road, so they stretch away; their feet are in the right place. It only fits exactly while the road is flat: slopes or a shaking camera change H.") ]
  , drawSelfTest env (wTest w) ]
  where
    fcw = i2f camW
    fch = i2f camH
    cs = min 2.4 ((envW env * 0.55) / fcw)
    cx = 30
    cy = 110
    ax = camAxes (wPitch w)
    camQuad = [ (cx + f2 u * cs, cy + f2 v * cs) | (x, z) <- wQuad w, let P3 u v _ = projectGround ax x z ]
    vh = i2d camH / 2 - camF * tan (wPitch w)
    bs = min ((envH env - 170) / i2f bh) ((envW env - cx - fcw * cs - 90) / i2f bw)
    bx = cx + fcw * cs + 40
    by = cy
    toB x z = (bx + f2 ((x - bx0) / (bx1 - bx0)) * i2f bw * bs, by + f2 ((bz1 - z) / (bz1 - bz0)) * i2f bh * bs)
    bevQuad = [ toB x z | (x, z) <- wQuad w ]
    ty = cy + fch * cs + 66
    padL n s = replicate (n - length s) ' ' ++ s

-- ---- 操作
event :: Env -> Event -> World -> IO World
event env ev w = pure $ case ev of
  EventKey (MouseButton LeftButton) Down _ pos ->
    let (mx, my) = toP5 env pos
        cs = min 2.4 ((envW env * 0.55) / i2f camW)
        u = realToFrac ((mx - 30) / cs)
        v = realToFrac ((my - 110) / cs)
    in if u >= 0 && u < i2d camW && v >= 0 && v < i2d camH then w { wClick = Just (u, v) } else w
  EventKey (SpecialKey KeyLeft) Down _ _ -> redo w { wPitch = max 0.03 (i2d (jsRound ((wPitch w - 0.02) * 100)) / 100) }
  EventKey (SpecialKey KeyRight) Down _ _ -> redo w { wPitch = min 0.4 (i2d (jsRound ((wPitch w + 0.02) * 100)) / 100) }
  EventKey (SpecialKey KeyUp) Down _ _ -> redo w { wCurve = min 0.012 (i2d (jsRound ((wCurve w + 0.002) * 1000)) / 1000) }
  EventKey (SpecialKey KeyDown) Down _ _ -> redo w { wCurve = max (-0.012) (i2d (jsRound ((wCurve w - 0.002) * 1000)) / 1000) }
  EventKey (SpecialKey KeySpace) Down _ _ -> w { wDriving = not (wDriving w) }
  EventKey (Char '1') Down _ _ -> redo w { wPts = 1 }
  EventKey (Char '2') Down _ _ -> redo w { wPts = 2 }
  _ -> w
  where redo = renderAll . updateH

-- ---------- やってみよう ----------
-- 1. BEV で、車線の線は平行に見える？ カメラ画像ではどうだった？
-- 2. 前の車の「足もと」と「車体の上のほう」をクリックしてくらべよう。上のほうの距離はなぜ遠すぎる？
-- 3. 2 で 4 点の選び方を変えても H（と BEV）は同じになる？
-- 4. camHgt を変えずに、計算だけ「高さ 1.6 m」と思いこむと、距離はどうずれる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("4 点から求めた H は、選んだ 4 点をぴったり写す（1e-9）", worst < 1e-9)
  , ("4 点の H = カメラの式 K[r_X r_Z t] から作った H（定数倍をそろえて 1e-9）", dH < 1e-9)
  , ("道路の点 → 画素 → H⁻¹ で元の (X, Z) にもどる（50 点）", wr < 1e-9)
  , ("H × H⁻¹ = 単位行列", idE < 1e-9)
  , ("高さ 0.7 m の点（カメラの半分の高さ）を道路の点と思うと、14 m の 2 倍の " ++ fmtN gtZ 2 ++ " m に置かれる（h / (h − 0.7) 倍）", near gtZ 28 1e-6 && near gtX 3.5 1e-6)
  , ("とても遠い道路の点は地平線 v = cy − f tan(角度) に近づく", near (py3 far) (i2d camH / 2 - camF * tan 0.15) 1e-3) ]
  where
    ax = camAxes 0.15
    src = chosenGround 2
    dst = [ (u, v) | (x, z) <- src, let P3 u v _ = projectGround ax x z ]
    nanM = M3 (P3 nan nan nan) (P3 nan nan nan) (P3 nan nan nan)
    nan = 0 / 0
    hm = maybe nanM id (homography4 src dst)
    worst = foldl' (\acc ((x, z), (u, v)) -> let P3 q0 q1 _ = applyH hm (x, z) in maxN (maxN acc (abs (q0 - u))) (abs (q1 - v))) 0 (zip src dst)
    kc = M3 (P3 camF 0 (i2d camW / 2)) (P3 0 camF (i2d camH / 2)) (P3 0 0 1)
    P3 cx0 cx1 cx2 = toCam ax (P3 1 0 0)
    P3 c00 c01 c02 = toCam ax (P3 0 0 0)
    P3 cz0 cz1 cz2 = toCam ax (P3 0 0 1)
    mm = M3 (P3 (cx0 - c00) (cz0 - c00) c00) (P3 (cx1 - c01) (cz1 - c01) c01) (P3 (cx2 - c02) (cz2 - c02) c02)
    ha = mMul kc mm
    sc = mAt ha 2 2
    dH = foldl' maxN 0 [ abs (mAt ha i j / sc - mAt hm i j) | i <- [0 .. 2], j <- [0 .. 2] ]
    hi = maybe nanM id (inv3 hm)
    wr = withSeed 720 (foldlR (\acc _ -> do
            x <- rndIn (-6) 6
            z <- rndIn 4 40
            let P3 u v _ = projectGround ax x z
                P3 g0 g1 _ = applyH hi (u, v)
            pure (maxN (maxN acc (abs (g0 - x))) (abs (g1 - z)))) 0 [1 .. 50 :: Int])
    mi = mMul hm hi
    idE = foldl' maxN 0 [ abs (mAt mi i j - (if i == j then 1 else 0)) | i <- [0 .. 2], j <- [0 .. 2] ]
    P3 t0 t1 t2 = toCam ax (P3 1.75 0.7 14)
    P3 gtX gtZ _ = applyH hi ((camF * t0) / t2 + i2d camW / 2, (camF * t1) / t2 + i2d camH / 2)
    far = projectGround ax 0 1e7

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
