-- ============================================
-- 72-08 見て自分の動きを知る（ビジュアルオドメトリ）─ 真下を向いたカメラ（ドローンやマウスのセンサのように）が床の模様を撮りながら動く
--   ① 角（コーナー）を見つける：ハリスの方法（明るさの変化が縦にも横にも大きい所）
--   ② 前の画像の角と、今の画像の角を、まわりの小さな模様（パッチ）が似ているもの同士で対応づける
--   ③ 対応する点の組から、回転 + 平行移動を最小二乗で求める（06 と同じカブシュ法）→ つなげると自分の通った道になる
--   1 歩ごとの小さな誤差が足し算でたまり、推定の道は本当の道からだんだんずれていく（ドリフト）
-- 操作：スペース 止める/動く / R 最初から / N 画像のノイズ / ↑↓ 使う角の数 / 1 2 速さ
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

tex, cw :: Int
tex = 512                                     -- ★ 床の模様の大きさ（画素）
cw = 120                                      -- ★ カメラの画像の大きさ（画素）

-- 画像は p5.js 版と同じく 32 ビットの小数（Float32Array）でしまう
type Img = U.Vector Float

-- 姿勢（床の上の位置 x, y と向き th）
data Pose = Pose { pX, pY, pTh :: !Double }

-- 角：位置、強さ、まわりの模様（パッチ）
data Corner = Corner { cX, cY :: !Int, cR :: !Double, cD :: !(U.Vector Double) }

data World = World
  { wNCorners :: !Int                         -- ★ 使う角の数
  , wNoise    :: !Double                      -- ★ 画像のノイズ
  , wRun      :: !Bool
  , wSpeed    :: !Int
  , wS        :: !Double                      -- 道の上のどこまで来たか
  , wPrevImg, wCurImg :: !Img
  , wPrevC, wCurC :: [Corner]
  , wShownC   :: [Corner]                     -- 表示用に残した「1 つ前」の角
  , wMatches  :: [(Int, Int)]
  , wInl      :: [Bool]                       -- 対応が動きに合うか
  , wTrue, wEst :: [Pose]                     -- 道（新しいものが先頭）
  , wEstPose  :: !Pose
  , wErr      :: [Double]                     -- 位置のずれ（新しいものが先頭）
  , wPicA, wPicB :: Picture                   -- カメラの 2 枚（1 つ前・今。作っておく）
  , wRng      :: !Rng
  , wTest     :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "72-08 Visual odometry" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \env _ w -> pure (if wRun w && envFrame env `mod` 4 == 0 then voStep w else w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = restart (World 40 0.01 True 1 0 U.empty U.empty [] [] [] [] [] [] [] (Pose 0 0 0) [] Blank Blank (rngOf 11) [])

-- ---- 床の模様
hash3 :: Int -> Int -> Int -> Double
hash3 i j k =
  let w = fromIntegral :: Int -> Word32
      h0 = (w i * 374761393) `xor` (w j * 668265263) `xor` (w k * 2246822519)
      h = (h0 `xor` (h0 `shiftR` 13)) * 1274126177
  in fromIntegral (h `xor` (h `shiftR` 16)) / 4294967296

vnoise :: Double -> Double -> Int -> Double
vnoise x y k =
  let i = floorI x
      j = floorI y
      a0 = x - i2d i
      b0 = y - i2d j
      a = a0 * a0 * (3 - 2 * a0)
      b = b0 * b0 * (3 - 2 * b0)
  in hash3 i j k * (1 - a) * (1 - b) + hash3 (i + 1) j k * a * (1 - b) + hash3 i (j + 1) k * (1 - a) * b + hash3 (i + 1) (j + 1) k * a * b

-- ★ 床の模様：なめらかなむら + 四角いタイル（角がたくさんできる）
makeTexture :: Int -> Img
makeTexture sd =
  let base = U.generate (tex * tex) (\k -> let (y, x) = k `divMod` tex
                                           in realToFrac (0.35 + 0.25 * vnoise (i2d x / 40) (i2d y / 40) 1 + 0.1 * vnoise (i2d x / 9) (i2d y / 9) 2))
      tiles = withSeed sd (replicateR 420 (do
                x0 <- rndInt 0 (tex - 24)
                y0 <- rndInt 0 (tex - 24)
                w <- rndInt 5 18
                h <- rndInt 5 18
                v <- rnd
                pure (x0, y0, w, h, v)))
  in runST $ do
       t <- U.thaw base
       forM_ tiles $ \(x0, y0, w, h, v) ->
         forM_ [y0 .. y0 + h - 1] $ \y -> forM_ [x0 .. x0 + w - 1] $ \x -> UM.write t (y * tex + x) (realToFrac (0.15 + 0.8 * v))
       U.freeze t

texArr :: Img
texArr = makeTexture 5

texPic :: Picture                             -- 床の模様（半分の大きさで、1 回だけ作る）
texPic = pixPic (tex `div` 2) (tex `div` 2) (\i j -> let v = 255 * realToFrac (texArr U.! (2 * j * tex + 2 * i)) in (v * 0.55, v * 0.62, v * 0.7))

texAt :: Img -> Double -> Double -> Double
texAt t x0 y0 =
  let x = clampv x0 0 (i2d tex - 1.001)
      y = clampv y0 0 (i2d tex - 1.001)
      i = floorI x
      j = floorI y
      a = x - i2d i
      b = y - i2d j
      k = j * tex + i
      g n = realToFrac (t U.! n) :: Double
  in g k * (1 - a) * (1 - b) + g (k + 1) * a * (1 - b) + g (k + tex) * (1 - a) * b + g (k + tex + 1) * a * b

-- ★ カメラの画像：位置 (x, y)、向き th のカメラが見る床。画像の点 q（中心からの位置）は床の c + R(th) q
grabImage :: Img -> Pose -> Double -> R Img
grabImage t p noise = do
  ns <- if noise /= 0 then replicateR (cw * cw) randn else pure []
  let c = cos (pTh p)
      s = sin (pTh p)
      h = i2d (cw `div` 2)
      clean = U.generate (cw * cw) (\k -> let (v, u) = k `divMod` cw
                                              qx = i2d u - h
                                              qy = i2d v - h
                                          in texAt t (pX p + c * qx - s * qy) (pY p + s * qx + c * qy))
  pure (if noise /= 0 then U.zipWith (\a n -> realToFrac (a + noise * n)) clean (U.fromList ns) else U.map realToFrac clean)

-- ★ ハリスの角：勾配 (Ix, Iy) の 5×5 の合計で M = [[ΣIx², ΣIxIy], [ΣIxIy, ΣIy²]]、強さ = det M − 0.05 (tr M)²
harris :: Img -> Int -> [Corner]
harris img n =
  let w = cw
      d k = realToFrac (img U.! k) :: Double
      inner lo y x = y >= lo && y < w - lo && x >= lo && x < w - lo
      ixv = U.generate (w * w) (\k -> let (y, x) = k `divMod` w in if inner 1 y x then realToFrac ((d (k + 1) - d (k - 1)) / 2) else 0) :: U.Vector Float
      iyv = U.generate (w * w) (\k -> let (y, x) = k `divMod` w in if inner 1 y x then realToFrac ((d (k + w) - d (k - w)) / 2) else 0) :: U.Vector Float
      resp = U.generate (w * w) (\k -> let (y, x) = k `divMod` w in
               if not (inner 3 y x) then 0 else
               let go !a !b !c dy dx
                     | dy > 2 = (a, b, c)
                     | dx > 2 = go a b c (dy + 1) (-2)
                     | otherwise = let kk = (y + dy) * w + x + dx
                                       gx = realToFrac (ixv U.! kk) :: Double
                                       gy = realToFrac (iyv U.! kk) :: Double
                                   in go (a + gx * gx) (b + gx * gy) (c + gy * gy) dy (dx + 1)
                   (sa, sb, sc) = go 0 0 0 (-2) (-2)
               in realToFrac (sa * sc - sb * sb - 0.05 * (sa + sc) * (sa + sc))) :: U.Vector Float
      rAt k = realToFrac (resp U.! k) :: Double
      cand = [ (x, y, r) | y <- [9 .. w - 10], x <- [9 .. w - 10], let r = rAt (y * w + x), r > 1e-6
             , and [ rAt ((y + dy) * w + x + dx) < r | dy <- [-3 .. 3], dx <- [-3 .. 3], dx /= 0 || dy /= 0 ] ]
      sorted = sortBy (\(_, _, r1) (_, _, r2) -> compare r2 r1) cand
  in [ Corner x y r (patchOf img x y) | (x, y, r) <- take n sorted ]

-- まわり 9×9 の明るさ（平均を引いて大きさをそろえる）
patchOf :: Img -> Int -> Int -> U.Vector Double
patchOf img x y =
  let p = [ realToFrac (img U.! ((y + dy) * cw + x + dx)) | dy <- [-4 .. 4], dx <- [-4 .. 4] ] :: [Double]
      m = sumOf p / 81
      sd0 = sqrt (foldl' (\s v -> s + (v - m) * (v - m)) 0 p / 81)
      sd = if sd0 == 0 || isNaN sd0 then 1 else sd0
  in U.fromList (map (\v -> (v - m) / sd) p)

ssd :: U.Vector Double -> U.Vector Double -> Double
ssd a b = U.foldl' (+) 0 (U.zipWith (\x y -> (x - y) * (x - y)) a b)

-- A の各角に、B のいちばん似た角（2 番目よりはっきり良く、たがいにいちばん）
matchCorners :: [Corner] -> [Corner] -> [(Int, Int)]
matchCorners as bs = concat (zipWith one [0 ..] as)
  where
    one i a =
      let (best, bd, sec) = foldl' (\(bj, b1, b2) (j, b) -> let dd = ssd (cD a) (cD b) in
                                       if dd < b1 then (j, dd, b1) else if dd < b2 then (bj, b1, dd) else (bj, b1, b2))
                                   (-1, 1 / 0, 1 / 0) (zip [0 ..] bs)
          bb = at' bs best (Corner 0 0 0 U.empty)
          (back, _) = foldl' (\(bk, bv) (k, a2) -> let dd = ssd (cD a2) (cD bb) in if dd < bv then (k, dd) else (bk, bv)) (0, 1 / 0) (zip [0 ..] as)
      in if best < 0 || bd > 0.7 * sec then [] else [ (i, best) | back == i ]

-- ★ 動きの推定：今の画像の点 → 前の画像の点 を重ねる回転と平行移動
--   まちがった対応がまざるので、2 組ずつ全部ためして（RANSAC を総当たりで）いちばん多くの組が 1.5 画素以内に合うものを選び、その組だけで最小二乗
data Motion = Motion { moTh, moX, moY :: !Double, moUsed :: !Int, moKeep :: [Bool] }

estimateMotion :: [Corner] -> [Corner] -> [(Int, Int)] -> Maybe Motion
estimateMotion as bs m =
  let h = i2d (cw `div` 2)
      cOr xs i = at' xs i (Corner 0 0 0 U.empty)
      ps = [ (i2d (cX b) - h, i2d (cY b) - h) | (_, j) <- m, let b = cOr bs j ]
      qs = [ (i2d (cX a) - h, i2d (cY a) - h) | (i, _) <- m, let a = cOr as i ]
      inl ((r00, r01, r10, r11), (t0, t1), _) = zipWith (\(x, y) (qx, qy) -> hypot (r00 * x + r01 * y + t0 - qx) (r10 * x + r11 * y + t1 - qy) < 1.5) ps qs
      n = length ps
      pv = V.fromList ps
      qv = V.fromList qs
      (bestK, bestN) = foldl' (\(bk, bn) (i, j) -> let kb = kabsch2 [pv V.! i, pv V.! j] [qv V.! i, qv V.! j]
                                                       c = length (filter id (inl kb))
                                                   in if c > bn then (Just kb, c) else (bk, bn))
                              (Nothing, -1) [ (i, j) | i <- [0 .. n - 1], j <- [i + 1 .. n - 1] ]
  in if n < 3 then Nothing else case bestK of
       Nothing -> Nothing
       Just bk ->
         let keep = inl bk
             (_, (tx, ty), th) = kabsch2 [ p | (p, k) <- zip ps keep, k ] [ q | (q, k) <- zip qs keep, k ]
         in if bestN < 3 then Nothing else Just (Motion th tx ty bestN keep)

truePoseAt :: Double -> Pose
truePoseAt s = Pose (256 + 150 * sin (0.6 * s)) (256 + 120 * sin (0.9 * s + 0.5)) (0.6 * sin (0.45 * s))

composeP :: Pose -> Pose -> Pose
composeP p d = let c = cos (pTh p); s = sin (pTh p)
               in Pose (pX p + c * pX d - s * pY d) (pY p + s * pX d + c * pY d) (pTh p + pTh d)

camPic :: Img -> Picture
camPic im = pixPic cw cw (\i j -> let v = 255 * f2 (clampv (realToFrac (im U.! (j * cw + i))) 0 1) in (v, v, v))

restart :: World -> World
restart w =
  let p0 = truePoseAt 0
      (img, g) = runWith (rngOf 11) (grabImage texArr p0 (wNoise w))
      cs = harris img (wNCorners w)
  in w { wS = 0, wEstPose = p0, wTrue = [p0], wEst = [p0], wErr = [0], wPrevImg = img, wPrevC = cs, wCurImg = img, wCurC = cs, wShownC = cs
       , wMatches = [], wInl = [], wPicA = camPic img, wPicB = camPic img, wRng = g }

voStep :: World -> World
voStep w =
  let s = wS w + 0.035 * i2d (wSpeed w)
      tp = truePoseAt s
      (img, g) = runWith (wRng w) (grabImage texArr tp (wNoise w))
      cs = harris img (wNCorners w)
      ms = matchCorners (wPrevC w) cs
      mo = estimateMotion (wPrevC w) cs ms
      est = maybe (wEstPose w) (\m -> composeP (wEstPose w) (Pose (moX m) (moY m) (moTh m))) mo
      w1 = w { wS = s, wCurImg = img, wCurC = cs, wMatches = ms, wEstPose = est, wInl = maybe [] moKeep mo
             , wTrue = tp : wTrue w, wEst = est : wEst w, wErr = hypot (pX tp - pX est) (pY tp - pY est) : wErr w, wRng = g }
      w2 = if length (wTrue w1) > 1500 then restart w1 else w1
  in w2 { wShownC = wPrevC w2, wPicA = camPic (wPrevImg w2)                    -- 表示用に「1 つ前」を残す
        , wPrevImg = wCurImg w2, wPrevC = wCurC w2, wPicB = camPic (wCurImg w2) }

-- ---- 描く
draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Visual odometry: match corners, add up the small steps"
      ("Space " ++ (if wRun w then "stop" else "run") ++ "   R restart   N image noise " ++ fmtN (wNoise w) 2 ++ "   Up/Down corners "
       ++ show (wNCorners w) ++ "   1 2 speed x" ++ show (wSpeed w) ++ "   " ++ show (length (wTrue w) - 1) ++ " steps")
  , placePix mx my (fromIntegral tex * ms) (fromIntegral tex * ms) (tex `div` 2) (tex `div` 2) texPic
  , path (wTrue w) lid, path (wEst w) mag
  , Color (col amb) (thickPath 1.5 (fov ++ take 1 fov))
  , note "Floor: green true, magenta estimate" mx (my - 10) ink 14
  -- ---- カメラの 2 枚と対応
  , placePix cx my (fcw * cs) (fcw * cs) cw cw (wPicA w)
  , placePix bx2 my (fcw * cs) (fcw * cs) cw cw (wPicB w)
  , note "Previous image" cx (my - 10) ink 14
  , note "Current (o = corner, line = match)" bx2 (my - 10) ink 14
  , Color (col amb) (Pictures ([ ringAt (cx + (i2f (cX q) + 0.5) * cs) (my + (i2f (cY q) + 0.5) * cs) 9 1.5 | q <- wShownC w ]
                               ++ [ ringAt (bx2 + (i2f (cX q) + 0.5) * cs) (my + (i2f (cY q) + 0.5) * cs) 9 1.5 | q <- wCurC w ]))
  , Pictures [ let a = at' (wShownC w) i c0
                   b = at' (wCurC w) j c0
               in Color (colA 170 (if at' (wInl w) k False then lid else coral))
                        (lineW 1 (cx + (i2f (cX a) + 0.5) * cs, my + (i2f (cY a) + 0.5) * cs) (bx2 + (i2f (cX b) + 0.5) * cs, my + (i2f (cY b) + 0.5) * cs))
             | (k, (i, j)) <- zip [0 :: Int ..] (wMatches w) ]
  , note (show (length (wCurC w)) ++ " corners, " ++ show (length (wMatches w)) ++ " matches (green = fit the motion " ++ show (length (filter id (wInl w))) ++ ", coral = wrong)") cx ty ink 14
  , note ("Position error " ++ fmtN (headOr 0 (wErr w)) 1 ++ " px   heading error " ++ fmtN ((wrapAng (pTh (wEstPose w) - pTh tp) * 180) / pi) 1 ++ "°") cx (ty + 24) mag 14
  , plotAxes g "step" "Position error (px): it accumulates (drift)" [0, gx1 g] [0, gy1 g]
  , drawCurve g errs mag 2 0
  , note "To fix drift: recognize a visited place, correct everything (09)" cx (gy g + gh g + 50) dimc 14
  , drawSelfTest env (wTest w) ]
  where
    mx = 30
    my = 110
    ms = min 430 (envH env - 200) / fromIntegral tex
    path ps c = Color (col c) (polyline 2.5 [ (mx + f2 (pX p) * ms, my + f2 (pY p) * ms) | p <- ps ])
    tp = headOr (truePoseAt 0) (wTrue w)
    fov = let c = cos (pTh tp); s = sin (pTh tp); h = i2d cw / 2
          in [ (mx + f2 (pX tp + c * a - s * b) * ms, my + f2 (pY tp + s * a + c * b) * ms) | (a, b) <- [(-h, -h), (h, -h), (h, h), (-h, h)] ]
    fcw = i2f cw
    cx = mx + fromIntegral tex * ms + 30
    cs = min 2.2 ((envW env - cx - 60) / (2 * fcw + 10))
    bx2 = cx + fcw * cs + 10
    c0 = Corner 0 0 0 U.empty
    ty = my + fcw * cs + 30
    errs = reverse (wErr w)
    g = G (cx + 30) (ty + 70) (envW env - cx - 70) (max 80 (envH env - ty - 150)) 0 (max 100 (i2d (length errs)))
          0 (max 10 (i2d (ceilI (maxOr 0 errs / 10)) * 10))

-- ---- 操作
event :: Env -> Event -> World -> IO World
event _ ev w = pure $ case ev of
  EventKey (SpecialKey KeySpace) Down _ _ -> w { wRun = not (wRun w) }
  EventKey (SpecialKey KeyUp) Down _ _ -> restart w { wNCorners = min 80 (wNCorners w + 10) }
  EventKey (SpecialKey KeyDown) Down _ _ -> restart w { wNCorners = max 10 (wNCorners w - 10) }
  EventKey (Char c) Down _ _
    | c `elem` "rR" -> restart w
    | c `elem` "nN" -> restart w { wNoise = if wNoise w == 0.01 then 0.05 else if wNoise w == 0.05 then 0 else 0.01 }
    | c == '1' -> w { wSpeed = 1 }
    | c == '2' -> w { wSpeed = 2 }
  _ -> w

-- ---------- やってみよう ----------
-- 1. N でノイズを 0.05 にすると、ドリフトは速くなる？ 対応の線にまちがいは増える？
-- 2. 角の数を 10 にするとどうなる？ 80 では？
-- 3. 2 で速くすると、1 歩の動きが大きくなる。対応づけはうまくいく？
-- 4. 模様のない床（makeTexture のタイルを 0 枚、replicateR 420 → 0）にすると、角は見つかる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("正しい対応点の組からは、回転と平行移動がぴったり求まる（1e-9）", near kth 0.05 1e-9 && near kx 3.2 1e-9 && near ky (-1.7) 1e-9)
  , ("白い四角の画像：ハリスの角は四角の 4 つの角に出る（辺や平らな所には出ない）", length hs >= 4 && nearCorner)
  , ("ノイズなしの 2 枚：推定の動きのずれ 回転 " ++ fmtN ((abs (moTh mo - pTh tr) * 180) / pi) 2 ++ "° < 0.5°、移動 " ++ fmtN (hypot (moX mo - pX tr) (moY mo - pY tr)) 2 ++ " 画素 < 0.5"
    , length m >= 10 && abs (moTh mo - pTh tr) < 0.0087 && hypot (moX mo - pX tr) (moY mo - pY tr) < 0.5)
  , ("1 歩ずつの動きが正しければ、40 歩つなげても本当の道と同じ（ずれは推定の誤差だけから来る）", worst < 1e-9)
  , ("同じ画像どうし：すべての角が自分自身と対応する", all (uncurry (==)) mAA && length mAA == length cA) ]
  where
    ps = withSeed 720 (replicateR 20 (do a <- rndIn (-50) 50; b <- rndIn (-50) 50; pure (a, b)))
    d0 = 0.05
    qs = [ (cos d0 * x - sin d0 * y + 3.2, sin d0 * x + cos d0 * y + (-1.7)) | (x, y) <- ps ]
    (_, (kx, ky), kth) = kabsch2 ps qs
    sq = U.generate (cw * cw) (\k -> let (y, x) = k `divMod` cw in if y >= 40 && y < 80 && x >= 40 && x < 80 then 1 else 0)
    hs = harris sq 10
    nearCorner = not (null hs) && all (\q -> any (\v -> abs (cX q - v) <= 2) [40, 79] && any (\v -> abs (cY q - v) <= 2) [40, 79]) (take 4 hs)
    pA = truePoseAt 1
    pB = truePoseAt 1.035
    iA = withSeed 1 (grabImage texArr pA 0)
    iB = withSeed 1 (grabImage texArr pB 0)
    cA = harris iA 40
    cB = harris iB 40
    m = matchCorners cA cB
    mo = maybe (Motion (0 / 0) (0 / 0) (0 / 0) 0 []) id (estimateMotion cA cB m)
    cT = cos (negate (pTh pA))
    sT = sin (negate (pTh pA))
    ddx = pX pB - pX pA
    ddy = pY pB - pY pA
    tr = Pose (cT * ddx - sT * ddy) (sT * ddx + cT * ddy) (pTh pB - pTh pA)
    worst = snd (foldl' stepW (truePoseAt 0, 0) [1 .. 40 :: Int])
    stepW (est, wo) k =
      let a = truePoseAt (i2d (k - 1) * 0.035)
          b = truePoseAt (i2d k * 0.035)
          c = cos (negate (pTh a))
          s = sin (negate (pTh a))
          est' = composeP est (Pose (c * (pX b - pX a) - s * (pY b - pY a)) (s * (pX b - pX a) + c * (pY b - pY a)) (pTh b - pTh a))
      in (est', maxN wo (hypot (pX est' - pX b) (pY est' - pY b)))
    mAA = matchCorners cA cA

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
