-- ============================================
-- 72-00 ピンホールカメラ ─ ロボットの目は 3D の世界を 2D の画像に写す。その式を数字で追う
--   内部パラメータ K（焦点距離 f、画像の中心 cx, cy）と、外部パラメータ [R | t]（カメラの向きと位置）で
--   画像の点 = K (R X + t) を z で割ったもの。z で割るときに「奥行き」が消える（同じ光線の上の点はみな同じ画素）
--   射影変換や同次座標そのものはシリーズ 39（12 がカメラ行列）で。ここではロボットが使う「数字のカメラ」として
-- 操作：↑↓ 焦点距離 f / ← → カメラを回す / W S カメラの高さ / X 画像の中心をずらす / 右の画像をクリック = その画素の光線
--       ドラッグ 左の図を回す / R 元にもどす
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

iw, ih :: Double
iw = 320                                      -- ★ 画像の大きさ（画素）
ih = 240

-- ★ 箱（世界の座標、y が上、m）
boxLo, boxHi, target :: P3
boxLo = P3 (-0.6) 0 (-0.5)
boxHi = P3 0.6 1.0 0.5
target = P3 0 0.4 0                           -- カメラが向く点

data World = World
  { wFocal  :: !Double                        -- ★ f
  , wYaw    :: !Double                        -- ★ カメラの向き
  , wCamH   :: !Double                        -- ★ カメラの高さ
  , wShift  :: !Double                        -- ★ 画像の中心のずれ
  , wVYaw, wVPitch :: !Double                 -- 左の図の視点
  , wDrag   :: Maybe (Float, Float, Double, Double)
  , wPick   :: Maybe (Double, Double)         -- 選んだ画素
  , wTest   :: [(String, Bool)] }

world0 :: World
world0 = World 260 0.5 1.6 0 (-0.9) 0.5 Nothing (Just (118, 86)) []

main :: IO ()
main = runSketch (sketch "72-00 Pinhole camera" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skDraw  = draw
  , skEvent = event }

-- ---- カメラの数字
-- 外部パラメータ：R（世界 → カメラ、行 = カメラの右・下・前）と t = −R C、カメラの中心 C
data Ex = Ex { exR :: !M3, exT :: !P3, exC :: !P3 }

intrinsics :: Double -> Double -> M3          -- ★ K
intrinsics f sh = M3 (P3 f 0 (iw / 2 + sh)) (P3 0 f (ih / 2)) (P3 0 0 1)

camCenter :: Double -> Double -> P3
camCenter yw h = P3 (4.5 * sin yw) h (-4.5 * cos yw)

extrinsics :: Double -> Double -> Ex          -- ★ R と t
extrinsics yw h =
  let c = camCenter yw h
      fw = vUnit (vSub target c)
      rt = vUnit (vCross fw (P3 0 1 0))
      dn = vCross fw rt
      rm = M3 rt dn fw
  in Ex rm (vMul (mVec rm c) (-1)) c

-- ★ 3D の点 X → 画素 (u, v) と奥行き z
projectK :: M3 -> Ex -> P3 -> P3
projectK km ex x = let pc = vAdd (mVec (exR ex) x) (exT ex)
                       P3 q0 q1 q2 = mVec km pc
                   in P3 (q0 / q2) (q1 / q2) (pz3 pc)

-- 画素 (u, v) と奥行き z → 3D の点（K と R の逆を使う）
backProjectK :: M3 -> Ex -> Double -> Double -> Double -> P3
backProjectK km ex u v z =
  let pc = P3 (((u - mAt km 0 2) * z) / mAt km 0 0) (((v - mAt km 1 2) * z) / mAt km 1 1) z
  in mVec (mTr (exR ex)) (vSub pc (exT ex))

boxCorners :: [P3]
boxCorners = [ P3 (if i .&. 1 /= 0 then px3 boxHi else px3 boxLo) (if i .&. 2 /= 0 then py3 boxHi else py3 boxLo) (if i .&. 4 /= 0 then pz3 boxHi else pz3 boxLo) | i <- [0 .. 7 :: Int] ]

boxEdges :: [(P3, P3)]
boxEdges = [ (at' boxCorners i o, at' boxCorners (i .|. b) o) | i <- [0 .. 7 :: Int], b <- [1, 2, 4], i .&. b == 0 ]
  where o = P3 0 0 0

floorLines :: [(P3, P3)]
floorLines = concat [ [(P3 k 0 (-3), P3 k 0 3), (P3 (-3) 0 k, P3 3 0 k)] | k <- [-3 .. 3] ]

-- ---- 描く
draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Pinhole camera: how a 3D point becomes a pixel"
      ("Up/Down focal length f = " ++ jsNum (wFocal w) ++ "   Left/Right turn camera   W S height " ++ fmtN (wCamH w) 1
       ++ " m   X shift image center (" ++ jsNum (wShift w) ++ ")   click the image = ray   drag the left view to rotate   R reset")
  -- ---- 右上：カメラの画像
  , panelBox ix iy fw fh
  , Color (col linec) (Pictures [ imgSeg 1 km ex a b | (a, b) <- floorLines ])
  , Color (col lid) (Pictures [ imgSeg 2 km ex a b | (a, b) <- boxEdges ])
  , Color (col amb) (circleAt (ix + f2 (mAt km 0 2)) (iy + f2 (mAt km 1 2)) 6)
  , case wPick w of
      Just (u, v) -> Color (col mag) (ringAt (ix + f2 u) (iy + f2 v) 12 2)
      Nothing -> Blank
  , note ("Image " ++ show (round iw :: Int) ++ "x" ++ show (round ih :: Int) ++ " (yellow = cx, cy)") ix (iy - 10) ink 14
  -- ---- 右下：数字
  , note "K (intrinsics)" ix ty amb 15
  , drawMat km ix (ty + 10) 0
  , note "R (rotation)" (ix + 180) ty sky 15
  , drawMat (exR ex) (ix + 180) (ty + 10) 2
  , note "t = -R C (extrinsics: position)" ix (ty + 110) sky 15
  , note ("t = (" ++ joinWith ", " (map (`fmtN` 2) (p3List (exT ex))) ++ ")") ix (ty + 132) ink 14
  , note ("C = (" ++ joinWith ", " (map (`fmtN` 2) (p3List (exC ex))) ++ ")") ix (ty + 152) ink 14
  , note "Box corner (0.6, 1, 0.5)" ix (ty + 178) lid 14
  , note ("-> z = " ++ fmtN (pz3 c0) 2 ++ " m -> pixel (" ++ fmtN (px3 c0) 1 ++ ", " ++ fmtN (py3 c0) 1 ++ ")") ix (ty + 198) lid 14
  , note "u = f x/z + cx,  v = f y/z + cy" ix (ty + 222) dimc 14
  , note "(x, y, z = camera coordinates)" ix (ty + 242) dimc 14
  -- ---- 左：世界を外から見た図
  , Color (col linec) (Pictures [ viewLine vw 1 a b | (a, b) <- floorLines ])
  , Color (col lid) (Pictures [ viewLine vw 2 a b | (a, b) <- boxEdges ])
  , Color (col ink) (Pictures [ Pictures [viewLine vw 1.5 (exC ex) c, viewLine vw 1.5 c (at' cs ((k + 1) `mod` 4) c)] | (k, c) <- zip [0 :: Int ..] cs ])
  , Pictures [ Pictures [ Color (colA 90 lid) (viewLine vw 1 p (exC ex)), onPlaneDot p ] | p <- boxCorners ]
  , case viewPt vw (exC ex) of
      Just (sx, sy, _) -> Pictures [Color (col amb) (circleAt sx sy 10), note "Camera center C" (sx + 8) (sy - 8) amb 14]
      Nothing -> Blank
  , case wPick w of
      Just (u, v) -> Pictures                 -- 選んだ画素の光線：奥行き 1〜6 m の点がみな同じ画素に写る
        [ Color (col mag) (viewLine vw 2 (exC ex) (backProjectK km ex u v 9))
        , Pictures [ case viewPt vw (backProjectK km ex u v z) of
                       Just (sx, sy, _) -> Pictures [Color (col mag) (circleAt sx sy 8), note (show (round z :: Int) ++ "m") (sx + 6) (sy - 4) ink 14]
                       Nothing -> Blank
                   | z <- [1 .. 6] ]
        , note ("The magenta dots (depth 1-6 m) all land on the same pixel (" ++ show (jsRound u) ++ ", " ++ show (jsRound v) ++ ") -> one image cannot tell the depth")
               30 (envH env - 46) mag 14 ]
      Nothing -> note "Click the image on the right to see all 3D points that land on that pixel (a ray)" 30 (envH env - 46) dimc 14
  , Pictures [ note ln 30 (100 + 19 * i2f i) ink 14 | (i, ln) <- zip [0 :: Int ..] (wrapText (ix - 70) 14 "Left: the world seen from outside (white = field of view and the image plane 1.5 m ahead, green dots = images of the box corners)") ]
  , drawSelfTest env (wTest w) ]
  where
    km = intrinsics (wFocal w) (wShift w)
    ex = extrinsics (wYaw w) (wCamH w)
    fw = f2 iw
    fh = f2 ih
    ix = envW env - fw - 40
    iy = 110
    ty = iy + fh + 40
    c0 = projectK km ex (at' boxCorners 7 (P3 0 0 0))
    vw = makeView (wVYaw w) (wVPitch w) 8 700 (f2' ((ix - 20) / 2 + 10)) 430 (P3 0.8 0.6 (-1.4))
    f2' = realToFrac :: Float -> Double
    cs = [ backProjectK km ex u v 1.5 | (u, v) <- [(0, 0), (iw, 0), (iw, ih), (0, ih)] ]
    onPlaneDot p = let q = projectK km ex p in
      if pz3 q > 0 then case viewPt vw (backProjectK km ex (px3 q) (py3 q) 1.5) of
                          Just (sx, sy, _) -> Color (col lid) (circleAt sx sy 5)
                          Nothing -> Blank
      else Blank
    -- 線分をカメラの画像に描く（カメラの後ろは切る。画像の外にはみ出す部分も切る）
    imgSeg wt kk e a b =
      let pa0 = vAdd (mVec (exR e) a) (exT e)
          pb0 = vAdd (mVec (exR e) b) (exT e)
          nz = 0.05
          pa = if pz3 pa0 < nz then vAdd pa0 (vMul (vSub pb0 pa0) ((nz - pz3 pa0) / (pz3 pb0 - pz3 pa0))) else pa0
          pb = if pz3 pb0 < nz then vAdd pb0 (vMul (vSub pa0 pb0) ((nz - pz3 pb0) / (pz3 pa0 - pz3 pb0))) else pb0
          P3 a0 a1 a2 = mVec kk pa
          P3 b0 b1 b2 = mVec kk pb
      in if pz3 pa0 < nz && pz3 pb0 < nz then Blank
         else lineIn (ix, iy, fw, fh) wt (ix + f2 (a0 / a2), iy + f2 (a1 / a2)) (ix + f2 (b0 / b2), iy + f2 (b1 / b2))

-- 3×3 の行列を小数 d 桁で（右揃え）
drawMat :: M3 -> Float -> Float -> Int -> Picture
drawMat m x y d = Pictures
  [ Pictures [ sayT (fmtN (mAt m i j) d) (x + 58 + i2f j * 54 - textW (fmtN (mAt m i j) d) 14) (y + 8 + i2f i * 22) 14 (col ink) False | i <- [0 .. 2], j <- [0 .. 2] ]
  , Color (col dimc) (Pictures [lineW 1 (x, y + 4) (x, y + 72), lineW 1 (x + 170, y + 4) (x + 170, y + 72)]) ]

-- ---- 操作
event :: Env -> Event -> World -> IO World
event env ev w = pure $ case ev of
  EventKey (MouseButton LeftButton) Down _ pos ->
    let (mx, my) = toP5 env pos
        ix = envW env - f2 iw - 40
        iy = 110
    in if inBox (mx, my) (ix, iy, f2 iw, f2 ih) then w { wPick = Just (realToFrac (mx - ix), realToFrac (my - iy)) }
       else if mx < ix - 20 then w { wDrag = Just (mx, my, wVYaw w, wVPitch w) } else w
  EventMotion pos -> case wDrag w of
    Just (x0, y0, yw0, pt0) -> let (mx, my) = toP5 env pos
                               in w { wVYaw = yw0 + realToFrac (mx - x0) * 0.008, wVPitch = clampv (pt0 + realToFrac (my - y0) * 0.006) (-0.3) 1.45 }
    Nothing -> w
  EventKey (MouseButton LeftButton) Up _ _ -> w { wDrag = Nothing }
  EventKey (SpecialKey KeyUp) Down _ _ -> w { wFocal = min 600 (wFocal w + 20) }
  EventKey (SpecialKey KeyDown) Down _ _ -> w { wFocal = max 80 (wFocal w - 20) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> w { wYaw = wYaw w - 0.1 }
  EventKey (SpecialKey KeyRight) Down _ _ -> w { wYaw = wYaw w + 0.1 }
  EventKey (Char c) Down _ _
    | c `elem` "wW" -> w { wCamH = min 4 (i2d (jsRound ((wCamH w + 0.2) * 10)) / 10) }
    | c `elem` "sS" -> w { wCamH = max 0.2 (i2d (jsRound ((wCamH w - 0.2) * 10)) / 10) }
    | c `elem` "xX" -> w { wShift = if wShift w == 0 then 60 else if wShift w == 60 then -60 else 0 }
    | c `elem` "rR" -> world0 { wTest = wTest w }
  _ -> w

-- ---------- やってみよう ----------
-- 1. f を 2 倍にすると、画像の箱の大きさはどうなる？ 画像の中心からの距離をくらべよう（ズーム）
-- 2. X で画像の中心をずらすと、画像の中の箱はどちらへ動く？ 世界のほうは何も変わっていない
-- 3. 画像をクリックして光線を出し、左の図を回して横から見よう。1 m の点と 6 m の点が同じ画素になる
-- 4. W で高くすると、床の格子の線はどう見える？（平行な線が 1 点に集まる：消失点はシリーズ 39 の 00）
-- 5. intrinsics の K に「ゆがみ」の項（K の 0 行 1 列 = スキュー）を入れると、画像はどう変わる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("投影 → 本当の奥行きで逆投影すると元の 3D の点（100 回、1e-9）", worst < 1e-9)
  , ("外部パラメータの R は回転（RᵀR = I、det = 1）", worstR < 1e-12)
  , ("同じ光線の上の点（奥行き 0.5・2・7 m）はみな同じ画素に写る", worstRay < 1e-9)
  , ("カメラの真正面（光軸の上）の点は画像の中心 (cx, cy) に写る", near (px3 ax) (iw / 2) 1e-9 && near (py3 ax) (ih / 2) 1e-9)
  , ("f を 2 倍にすると、画像の中心からのずれも 2 倍", near (px3 b - iw / 2) (2 * (px3 a - iw / 2)) 1e-9 && near (py3 b - ih / 2) (2 * (py3 a - ih / 2)) 1e-9)
  , ("画像の中心を 60 画素ずらすと、どの点も 60 画素ずれる", near (px3 c - px3 d0) 60 1e-9 && near (py3 c) (py3 d0) 1e-9)
  , ("3×4 のカメラ行列 P = K[R | t] で一度に計算しても同じ画素", near (hh 0 / hh 2) (px3 q) 1e-9 && near (hh 1 / hh 2) (py3 q) 1e-9) ]
  where
    (worst, worstR, worstRay) = withSeed 720 (foldlR one (0, 0, 0) [1 .. 100 :: Int])
    one (!wo, !wr, !wy) _ = do
      f <- rndIn 100 600
      sh <- rndIn (-60) 60
      yw <- rndIn (-3) 3
      h <- rndIn 0.3 4
      x0 <- rndIn (-1) 1
      x1 <- rndIn 0 1.5
      x2 <- rndIn (-1) 1
      let k = intrinsics f sh
          e = extrinsics yw h
          x = P3 x0 x1 x2
          q' = projectK k e x
          back = backProjectK k e (px3 q') (py3 q') (pz3 q')
          wr' = maxN (maxN wr (orthoErr (exR e))) (abs (mDet (exR e) - 1))
          wo' = maxN wo (vLen (vSub back x))
          wy' = foldl' (\acc z -> let r = projectK k e (backProjectK k e (px3 q') (py3 q') z)
                                  in maxN (maxN acc (abs (px3 r - px3 q'))) (abs (py3 r - py3 q'))) wy [0.5, 2, 7]
      pure (wo', wr', wy')
    km = intrinsics 260 0
    ex = extrinsics 0.5 1.6
    ax = projectK km ex (vAdd (exC ex) (vMul (mRow (exR ex) 2) 3))
    xp = P3 0.6 1 0.5
    a = projectK (intrinsics 200 0) ex xp
    b = projectK (intrinsics 400 0) ex xp
    c = projectK (intrinsics 260 60) ex xp
    d0 = projectK (intrinsics 260 0) ex xp
    pm i j = foldl' (\s k -> s + mAt km i k * (if j < 3 then mAt (exR ex) k j else at' (p3List (exT ex)) k 0)) 0 [0 .. 2]
    hh i = pm i 0 * px3 xp + pm i 1 * py3 xp + pm i 2 * pz3 xp + pm i 3
    q = projectK km ex xp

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
