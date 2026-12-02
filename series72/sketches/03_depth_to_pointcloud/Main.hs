-- ============================================
-- 72-03 深さ画像から点群へ ─ 深度センサは画素ごとに「奥行き z」を返す。カメラの式を逆にたどると、画素 (u, v) と z から 3D の点がわかる
--   X = (u − cx)·z / f,  Y = (v − cy)·z / f,  Z = z（カメラの座標）→ カメラの向きと位置で世界の座標へ。全部の画素でやると「点群」になる
--   左：合成の深さ画像（近い = マゼンタ、遠い = 緑）。右：その点群を自前の回転と投影で、好きな向きから見る
-- 操作：ドラッグ 点群を回す / スペース 自動で回る / ↑↓ 深さのノイズ / ← → 間引き / 1 深さの色 2 高さの色 / 深さ画像の上にマウス = その画素の光線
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

dw, dh :: Int
dw = 160                                      -- ★ 深さ画像の大きさ（画素）
dh = 120

foc :: Double
foc = 130                                     -- ★ 焦点距離（画素）。cx, cy は画像の中心

camPos :: P3
camPos = P3 0 1.3 (-0.4)                      -- ★ センサの位置（世界の座標、y が上、単位 m）

camPitch :: Double
camPitch = 0.28                               -- ★ 見下ろす角度（ラジアン）

cloudRes :: Double
cloudRes = 2.6                                -- 点群の画像は 1 画素 = 画面の 2.6 画素（8 万画素までにするため）

-- ---- 合成の世界：床 y = 0、奥の壁 z = 6、球、箱。光線を飛ばして「当たるまでの奥行き」を測る
ballC :: P3
ballC = P3 (-0.7) 0.55 3.2

ballR :: Double
ballR = 0.55

crateLo, crateHi :: [Double]
crateLo = [0.25, 0, 2.4]
crateHi = [1.15, 0.9, 3.3]

data World = World
  { wNoise  :: !Double                        -- ★ ノイズの大きさ（σ = noise × z²）
  , wStride :: !Int                           -- 間引き
  , wPaint  :: !Int                           -- 1 深さの色、2 高さの色
  , wAuto   :: !Bool
  , wYaw, wPitch :: !Double
  , wDrag   :: Maybe (Float, Float, Double, Double)
  , wDepth  :: U.Vector Double                -- 深さ画像
  , wDepthCol :: U.Vector RGB                -- 深さ画像の色
  , wCloud  :: V.Vector (P3, RGB, RGB)       -- 点（世界の座標）と、色（深さの色、高さの色）
  , wTest   :: [(String, Bool)] }

camRwc :: M3
camRwc = camRotation camPitch

world0 :: World
world0 = let dm = fst (renderDepth camRwc)
             w = World 0 1 1 True (-0.7) 0.45 Nothing dm
                   (U.map (\z -> if z > 0 then depthCol ((z - 1) / 6) else (0, 0, 0)) dm) V.empty []
         in rebuildCloud w

main :: IO ()
main = runSketch (sketch "72-03 Depth image to point cloud" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \_ _ w -> pure (if wAuto w && wDrag w == Nothing then w { wYaw = wYaw w + 0.004 } else w)
  , skDraw  = draw
  , skEvent = event }

camRotation :: Double -> M3                   -- カメラ → 世界の回転（x 右・y 下・z 前 を、y 上の世界へ）
camRotation = rotXm

camToWorld :: M3 -> P3 -> P3
camToWorld rwc (P3 a b c) = vAdd (mVec rwc (P3 a (negate b) c)) camPos

worldToCam :: M3 -> P3 -> P3
worldToCam rwc pw = let P3 a b c = mVec (mTr rwc) (vSub pw camPos) in P3 a (negate b) c

-- 光線 o + s·d が最初に当たる s（当たらなければ ∞）と、当たった物（1 床 2 壁 3 球 4 箱）
hitScene :: P3 -> P3 -> (Double, Int)
hitScene o d =
  let inf = 1 / 0
      s1 = if py3 d < -1e-9 then (negate (py3 o) / py3 d, 1) else (inf, 0)                            -- 床
      s2 = if pz3 d > 1e-9 && (6 - pz3 o) / pz3 d < fst s1 then ((6 - pz3 o) / pz3 d, 2) else s1       -- 奥の壁
      oc = vSub o ballC
      b = vDot oc d
      c = vDot oc oc - ballR * ballR
      h = b * b - vDot d d * c
      s3 = if h >= 0 then let s = (negate b - sqrt h) / vDot d d in if s > 0 && s < fst s2 then (s, 3) else s2 else s2
      os = p3List o
      ds = p3List d
      slab (t0, t1) k                          -- 箱（スラブ法）
        | t0 == inf = (t0, t1)
        | abs dk < 1e-12 = if ok < lo || ok > hi then (inf, t1) else (t0, t1)
        | otherwise = let a = (lo - ok) / dk
                          b2 = (hi - ok) / dk
                      in (maxN t0 (minN a b2), minN t1 (maxN a b2))
        where dk = at' ds k 0
              ok = at' os k 0
              lo = at' crateLo k 0
              hi = at' crateHi k 0
      (bt0, bt1) = foldl' slab (negate inf, inf) [0, 1, 2]
  in if bt0 <= bt1 && bt0 > 0 && bt0 < fst s3 then (bt0, 4) else s3

-- ★ 深さ画像：画素 (u, v) の奥行き z（カメラの前向きの距離。光線の長さではない）と、当たった物
renderDepth :: M3 -> (U.Vector Double, U.Vector Int)
renderDepth rwc =
  let hits = V.generate (dw * dh) (\i -> let (v, u) = i `divMod` dw
                                             dc = P3 ((i2d u + 0.5 - i2d dw / 2) / foc) ((i2d v + 0.5 - i2d dh / 2) / foc) 1   -- z = 1 のときのカメラ座標
                                             dwv = vSub (camToWorld rwc dc) camPos
                                         in hitScene camPos dwv)   -- dc の z が 1 なので、s がそのまま奥行き z
  in (U.generate (dw * dh) (\i -> let s = fst (hits V.! i) in if isFin s then s else 0), U.generate (dw * dh) (\i -> snd (hits V.! i)))

-- ★ 逆投影：画素 (u, v) と奥行き z → カメラ座標の 3D 点
backProject :: Double -> Double -> Double -> P3
backProject u v z = P3 (((u + 0.5 - i2d dw / 2) * z) / foc) (((v + 0.5 - i2d dh / 2) * z) / foc) z

projectPix :: P3 -> P3
projectPix (P3 a b c) = P3 ((foc * a) / c + i2d dw / 2 - 0.5) ((foc * b) / c + i2d dh / 2 - 0.5) c

rebuildCloud :: World -> World
rebuildCloud w = w { wCloud = V.fromList (reverse (withSeed 3 (foldlR add [] pixels))) }
  where
    st = wStride w
    pixels = [ (u, v) | v <- [0, st .. dh - 1], u <- [0, st .. dw - 1] ]
    add acc (u, v) =
      let z = wDepth w U.! (v * dw + u) in
      if not (z > 0) then pure acc else do
        n <- randn
        let zn = max 0.05 (z + wNoise w * z * z * n)   -- ★ 遠いほどノイズが大きい（z² に比例）
        let p = camToWorld camRwc (backProject (i2d u) (i2d v) zn)
        pure ((p, depthCol ((z - 1) / 6), depthCol (1 - py3 p / 1.4)) : acc)

-- 点群を小さな画像に描く（奥行きの z バッファで手前を残す）
renderCloud :: World -> View -> Int -> Int -> Picture
renderCloud w vw bw bh = pixPic bw bh (\x y -> buf U.! (y * bw + x))
  where
    r = if wStride w >= 2 then 1 else 0       -- 点の大きさ（画面では p5.js 版とほぼ同じ）
    buf = runST $ do
      cb <- UM.replicate (bw * bh) panelc
      zb <- UM.replicate (bw * bh) (1e9 :: Float)
      V.forM_ (wCloud w) $ \(p, cDepth, cHeight) -> case viewPt vw p of
        Nothing -> pure ()
        Just (qx, qy, qz) -> do
          let x0 = jsRound (realToFrac qx)
              y0 = jsRound (realToFrac qy)
              (cr, cg, cbl) = if wPaint w == 1 then cDepth else cHeight
              shd = clampF' (1.25 - qz / 14) 0.45 1
          forM_ [ (x0 + ddx, y0 + ddy) | ddy <- [0 .. r], ddx <- [0 .. r] ] $ \(x, y) ->
            when (x >= 0 && y >= 0 && x < bw && y < bh) $ do
              let k = y * bw + x
              old <- UM.read zb k
              when (qz < old) $ do
                UM.write zb k qz
                UM.write cb k (cr * shd, cg * shd, cbl * shd)
      U.freeze cb

-- ---- 描く
draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Depth image to point cloud: get the 3D points back from pixels and depth"
      ("Drag rotate the cloud   Space auto " ++ (if wAuto w then "ON" else "OFF") ++ "   Up/Down noise " ++ fmtN (wNoise w) 3 ++ "   Left/Right thinning 1/" ++ show (wStride w)
       ++ "   1 color by depth   2 color by height   mouse on the depth image = that pixel's ray")
  -- ---- 左：深さ画像
  , placePix ix iy (i2f dw * sc) (i2f dh * sc) dw dh (pixPic dw dh (\u v -> wDepthCol w U.! (v * dw + u)))   -- 毎フレーム作る（小さいので速い）
  , note ("Depth image " ++ show dw ++ "x" ++ show dh ++ " (1 pixel = depth z)") ix (iy - 8) ink 14
  , Pictures [ Color (col (depthCol (i2d k / 40))) (rectTL (ix + i2f k * 10) (iy + i2f dh * sc + 14) 10 10) | k <- [0 .. 40 :: Int] ]
  , note "near 1 m" ix (iy + i2f dh * sc + 42) dimc 14
  , note "far 7 m" (ix + 340) (iy + i2f dh * sc + 42) dimc 14
  , note "X = (u-cx) z/f   Y = (v-cy) z/f   Z = z" ix ty amb 15
  , note ("f = " ++ jsNum foc ++ "   cx = " ++ show (dw `div` 2) ++ "   cy = " ++ show (dh `div` 2) ++ "   points " ++ show (V.length (wCloud w))) ix (ty + 24) dimc 14
  , hoverInfo
  , Pictures [ note ln ix (ty + 124 + 19 * i2f i) dimc 14 | (i, ln) <- zip [0 :: Int ..] (wrapText 410 14 "Without depth, a pixel's point could be anywhere on its ray (00)") ]
  -- ---- 右：点群（自前の投影で小さな画像に描く）
  , placePix bx by (i2f bw * res) (i2f bh * res) bw bh (renderCloud w vwSmall bw bh)
  , drawFrustum vs
  , case hov of
      Just (hu, hv) -> let pw = camToWorld camRwc (backProject (i2d hu) (i2d hv) (wDepth w U.! (hv * dw + hu)))
                       in Pictures [ Color (col amb) (viewLine vs 2 camPos pw)
                                   , case viewPt vs pw of { Just (qx, qy, _) -> Color (col amb) (circleAt qx qy 9); Nothing -> Blank } ]
      Nothing -> Blank
  , note ("Point cloud (" ++ (if wPaint w == 1 then "color = depth" else "color = height") ++ "). White pyramid = sensor field of view") bx (by - 8) ink 14
  , drawSelfTest env (wTest w) ]
  where
    sc = 2.5
    ix = 30
    iy = 112
    ty = iy + i2f dh * sc + 80
    (mx, my) = mouseP env
    hu0 = floor ((mx - ix) / sc) :: Int
    hv0 = floor ((my - iy) / sc) :: Int
    hov = if hu0 >= 0 && hu0 < dw && hv0 >= 0 && hv0 < dh && wDepth w U.! (hv0 * dw + hu0) > 0 then Just (hu0, hv0) else Nothing
    hoverInfo = case hov of
      Just (hu, hv) ->
        let z = wDepth w U.! (hv * dw + hu)
            pc = backProject (i2d hu) (i2d hv) z
            pw = camToWorld camRwc pc
            tri p = "(" ++ joinWith ", " (map (`fmtN` 2) (p3List p)) ++ ")"
        in Pictures [ Color (col ink) (frameTL 2 (ix + i2f hu * sc - 3) (iy + i2f hv * sc - 3) (sc + 6) (sc + 6))
                    , note ("pixel (" ++ show hu ++ ", " ++ show hv ++ ")   z = " ++ fmtN z 3 ++ " m") ix (ty + 54) ink 15
                    , note ("camera coords " ++ tri pc) ix (ty + 76) ink 14
                    , note ("world " ++ tri pw ++ "   height " ++ fmtN (py3 pw) 2 ++ " m") ix (ty + 96) lid 14 ]
      Nothing -> Pictures [ note ln ix (ty + 54 + 19 * i2f i) dimc 14 | (i, ln) <- zip [0 :: Int ..] (wrapText 410 14 "Put the mouse on the depth image to see that pixel's 3D point and ray") ]
    -- 点群の枠（p5.js 版の大きさ）と、それを 1/2.6 にした小さな画像
    cw = max 200 (envW env - 500)
    ch = max 200 (envH env - 150)
    res = realToFrac cloudRes :: Float
    bw = max 1 (floor (cw / res)) :: Int
    bh = max 1 (floor (ch / res)) :: Int
    bx = 470
    by = 112
    tgt = P3 0 0.7 2.8
    toD = realToFrac :: Float -> Double
    vwSmall = makeView (wYaw w) (wPitch w) 6.5 (toD ch * 0.95 / cloudRes) (toD cw / 2 / cloudRes) (toD ch / 2 / cloudRes) tgt
    vs = makeView (wYaw w) (wPitch w) 6.5 (toD ch * 0.95) (toD (bx + cw / 2)) (toD (by + ch / 2)) tgt

drawFrustum :: View -> Picture
drawFrustum vs =
  let cs = [ camToWorld camRwc (backProject (u - 0.5) (v - 0.5) 0.8) | (u, v) <- [(0, 0), (i2d dw, 0), (i2d dw, i2d dh), (0, i2d dh)] ]
  in Color (colA 200 ink) (Pictures [ Pictures [viewLine vs 1.5 camPos c, viewLine vs 1.5 c (at' cs ((k + 1) `mod` 4) c)] | (k, c) <- zip [0 :: Int ..] cs ])

-- ---- 操作
event :: Env -> Event -> World -> IO World
event env ev w = pure $ case ev of
  EventKey (MouseButton LeftButton) Down _ pos ->
    let (mx, my) = toP5 env pos in if mx > 470 then w { wDrag = Just (mx, my, wYaw w, wPitch w) } else w
  EventMotion pos -> case wDrag w of
    Just (x0, y0, yw0, pt0) -> let (mx, my) = toP5 env pos
                               in w { wYaw = yw0 + realToFrac (mx - x0) * 0.008, wPitch = clampv (pt0 + realToFrac (my - y0) * 0.006) (-0.2) 1.45 }
    Nothing -> w
  EventKey (MouseButton LeftButton) Up _ _ -> w { wDrag = Nothing }
  EventKey (SpecialKey KeySpace) Down _ _ -> w { wAuto = not (wAuto w) }
  EventKey (Char '1') Down _ _ -> w { wPaint = 1 }
  EventKey (Char '2') Down _ _ -> w { wPaint = 2 }
  EventKey (SpecialKey KeyUp) Down _ _ -> rebuildCloud w { wNoise = min 0.03 (r1000 (wNoise w + 0.003)) }
  EventKey (SpecialKey KeyDown) Down _ _ -> rebuildCloud w { wNoise = max 0 (r1000 (wNoise w - 0.003)) }
  EventKey (SpecialKey KeyRight) Down _ _ -> rebuildCloud w { wStride = min 4 (wStride w + 1) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> rebuildCloud w { wStride = max 1 (wStride w - 1) }
  _ -> w
  where r1000 v = i2d (jsRound (v * 1000)) / 1000

-- ---------- やってみよう ----------
-- 1. ノイズを上げて、遠くの壁と近くの球のどちらが先にぼやけるか見よう（σ は z² に比例する）
-- 2. 点群を真横から見ると、球は「おわんの形」の半分しかない。なぜ？（センサから見えた面だけ）
-- 3. foc を 2 倍にすると、深さ画像と点群はどう変わる？
-- 4. 箱の後ろの床に「影」（点のない所）ができる。センサを動かすと影はどう変わる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("逆投影してから投影すると、元の画素と奥行きにもどる（200 点、1e-9）", worst < 1e-9)
  , ("カメラの回転は直交行列（RᵀR = I、det = 1）", orthoErr rw < 1e-12 && near (mDet rw) 1 1e-12)
  , ("世界 → カメラ → 世界でもとの点にもどる", wc < 1e-12)
  , ("床に当たった画素（" ++ show nF ++ " 個）を逆投影すると高さ 0 にもどる", nF > 2000 && floorErr < 1e-9)
  , ("球に当たった画素（" ++ show nB ++ " 個）を逆投影すると、球の表面（中心からの距離 = 半径）", nB > 300 && ballErr < 1e-9)
  , ("すべての画素がどこかに当たる（" ++ show nHit ++ " = " ++ show (dw * dh) ++ "）", nHit == dw * dh)
  , ("2 倍遠い点は、画像の中心から半分の距離に写る", near (px3 p2 - (i2d dw / 2 - 0.5)) ((px3 p1 - (i2d dw / 2 - 0.5)) / 2) 1e-12)
  , ("ノイズ σ = 0.01·z²：z = 4 の散らばりは z = 2 の約 4 倍（" ++ fmtN ratio 2 ++ "）", ratio > 3.5 && ratio < 4.5) ]
  where
    rw = camRotation camPitch
    (worst, wc, ratio) = withSeed 720 $ do
      wo <- foldlR (\acc _ -> do
                      u <- rndIn 0 (i2d dw)
                      v <- rndIn 0 (i2d dh)
                      z <- rndIn 0.5 9
                      let P3 a b c = projectPix (backProject u v z)
                      pure (maxN (maxN (maxN acc (abs (a - u))) (abs (b - v))) (abs (c - z)))) 0 [1 .. 200 :: Int]
      w2 <- foldlR (\acc _ -> do
                      x <- rndIn (-2) 2
                      y <- rndIn 0 2
                      z <- rndIn 1 5
                      let p = P3 x y z
                      pure (maxN acc (vLen (vSub (camToWorld rw (worldToCam rw p)) p)))) 0 [1 .. 50 :: Int]
      (s1, s2) <- foldlR (\(a1, a2) _ -> do
                            n1 <- randn
                            n2 <- randn
                            let a = 0.01 * 4 * n1
                                b = 0.01 * 16 * n2
                            pure (a1 + a * a, a2 + b * b)) (0, 0) [1 .. 4000 :: Int]
      pure (wo, w2, sqrt (s2 / s1))
    (dm, ids) = renderDepth rw
    hitsL = [ (camToWorld rw (backProject (i2d u) (i2d v) z), ids U.! i) | i <- [0 .. dw * dh - 1], let (v, u) = i `divMod` dw, let z = dm U.! i, z > 0 ]
    nHit = length hitsL
    floorPts = [ abs (py3 p) | (p, 1) <- hitsL ]
    ballPts = [ abs (vLen (vSub p ballC) - ballR) | (p, 3) <- hitsL ]
    nF = length floorPts
    nB = length ballPts
    floorErr = foldl' maxN 0 floorPts
    ballErr = foldl' maxN 0 ballPts
    p1 = projectPix (P3 0.4 0.2 2)
    p2 = projectPix (P3 0.4 0.2 4)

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
