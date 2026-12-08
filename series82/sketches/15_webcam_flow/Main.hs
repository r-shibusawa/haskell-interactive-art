-- ============================================
-- 15 カメラが流れを変える 📷 ─ 07 の流れ場に、カメラの画像の「明るさの坂（勾配）」をまぜる。
-- 明るさが急に変わる所（顔や手の輪郭）では、坂と直角の向き＝輪郭に沿う向きに流す。だから粒子の線が、輪郭をなぞるように流れる。
-- 勾配は 80 × 60 に小さくした画像で、ソーベルフィルタ（となりの明るさの差に 1・2・1 の重み）で計算。カメラが使えないときは、マウスの位置が渦の中心
-- 線は 1/3 の大きさの画素の表（うすく重ねていく）に描いて、広げて見せる
-- 操作：C カメラ ⇔ マウス / ↑↓ まぜる強さ / V カメラの画像を見せる / X 消す / N 新しい種 / S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Exception (evaluate)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.Foldable (toList)
import qualified Data.IntMap.Strict as IM
import Data.List (foldl', sortBy)
import Data.Ord (comparing)
import qualified Data.Sequence as Seq
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32, Word8)
import GHC.Clock (getMonotonicTime)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import qualified Data.ByteString as B
import qualified Data.ByteString.Unsafe as BU
gw15, gh15 :: Int
gw15 = 80                                     -- ★ 小さくした画像の大きさ
gh15 = 60

mixes15 :: [Double]
mixes15 = [0, 0.4, 0.7, 1]                    -- ★ まぜる強さの候補（0 = ノイズだけ、1 = 輪郭が強い所は輪郭だけ）

g0_15, step15, sc15 :: Double
g0_15 = 0.12                                  -- ★ この勾配の大きさで、まぜる強さがいっぱいになる
step15 = 1.8                                  -- ★ 1 フレームに進む長さ（画素）
sc15 = 0.004                                  -- ★ ノイズの細かさ

count15, k15 :: Int
count15 = 2500                                -- ★ 粒子の数
k15 = 3                                       -- ★ 線を描く表の 1 マスが何画素か（1/3 の大きさ）

alpha15 :: Double
alpha15 = 0.09 * step15 / fromIntegral (k15 * k15)   -- 1 本の線で 1 マスが濃くなる量（p5.js 版の 1 画素あたり 0.09 を、マスの広さでならす）

-- 粒子 = (x, y, のこりの寿命)
type Pt = (Double, Double, Int)

data World = World
  { wCam     :: Maybe Camera
  , wUseCam, wShow, wCamOk :: !Bool
  , wSeed, wMix :: !Int
  , wAw, wAh :: !Double                       -- 絵の大きさ
  , wBw, wBh :: !Int                          -- 線の表の大きさ
  , wArt     :: !(U.Vector Double)            -- 線の表（0 = 紙、1 = 炭色）
  , wGray, wGx, wGy :: !(U.Vector Double)     -- 80 × 60 の明るさと坂
  , wPts     :: !(U.Vector Pt)
  , wNz      :: !Nz
  , wRng     :: !Rng
  , wMxy     :: !(Double, Double)             -- 渦の中心（絵の中の座標）
  , wTest    :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "82-15 Webcam flow" world0)
  { skBack  = col bgc
  , skStart = \env -> do
      printSelfTest selfTest
      cam <- startCamera 160 120
      pure (restart15 env world0 { wCam = Just cam, wUseCam = True, wTest = selfTest })
  , skStep  = step
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World Nothing False False False 1 2 0 0 1 1 U.empty z z z U.empty (nzSeed 1) (rngOf 1) (0, 0) []
  where z = U.replicate (gw15 * gh15) 0

restart15 :: Env -> World -> World
restart15 env w =
  let h = max 240 (realToFrac (envH env) - 150)
      aw = min (realToFrac (envW env) - 370) (i2d (jsRound (h * 4 / 3)))
      bw = max 1 (floorI aw `div` k15)
      bh = max 1 (floorI h `div` k15)
      (pts, g) = runWith (rngOf (wSeed w)) (replicateR count15 (do { x <- rnd; y <- rnd; l <- rndInt 160; pure (x * aw, y * h, 40 + l) }))
  in w { wAw = aw, wAh = h, wBw = bw, wBh = bh, wArt = U.replicate (bw * bh) 0, wPts = U.fromList pts, wRng = g, wNz = nzSeed (wSeed w)
       , wGray = U.replicate (gw15 * gh15) 0, wGx = U.replicate (gw15 * gh15) 0, wGy = U.replicate (gw15 * gh15) 0 }

-- カメラ（160 × 120 の RGB）→ 80 × 60 の明るさ（0〜1）
grabGray :: Int -> Int -> B.ByteString -> Maybe (U.Vector Double)
grabGray cw ch f =
  if B.length f < cw * ch * 3 then Nothing
  else Just (U.generate (gw15 * gh15) (\i ->
         let (y, x) = i `divMod` gw15
             q = (min (ch - 1) (floorI ((i2d y + 0.5) * i2d ch / i2d gh15)) * cw + min (cw - 1) (floorI ((i2d x + 0.5) * i2d cw / i2d gw15))) * 3
             b k = fromIntegral (BU.unsafeIndex f (q + k)) :: Double
         in (b 0 + b 1 + b 2) / 765))

-- ソーベルフィルタ：明るさの坂 (∂/∂x, ∂/∂y)。1 マスあたりの差になるように 8 で割る。ふちは 0
sobel :: U.Vector Double -> Int -> Int -> (U.Vector Double, U.Vector Double)
sobel g w h = (U.generate (w * h) (fst . at), U.generate (w * h) (snd . at))
  where
    at i =
      let (y, x) = i `divMod` w
          a dx dy = g U.! ((y + dy) * w + x + dx)
      in if x == 0 || y == 0 || x == w - 1 || y == h - 1 then (0, 0)
         else ( (a 1 (-1) + 2 * a 1 0 + a 1 1 - a (-1) (-1) - 2 * a (-1) 0 - a (-1) 1) / 8
              , (a (-1) 1 + 2 * a 0 1 + a 1 1 - a (-1) (-1) - 2 * a 0 (-1) - a 1 (-1)) / 8 )

-- ノイズの向き (nx, ny) と、輪郭に沿う向き（坂と直角）をまぜて、長さ 1 に
mixDir :: Double -> Double -> Double -> Double -> Double -> V2
mixDir nx ny gx' gy' mix =
  let gm = hypot gx' gy'
      wgt = mix * clampv (gm / g0_15) 0 1
      (tx0, ty0) = (negate gy' / gm, gx' / gm)
      (tx, ty) = if tx0 * nx + ty0 * ny < 0 then (negate tx0, negate ty0) else (tx0, ty0)   -- 輪郭に沿う 2 つの向きのうち、ノイズに近いほう
      vx = (1 - wgt) * nx + wgt * tx
      vy = (1 - wgt) * ny + wgt * ty
      l = hypot vx vy
  in if gm < 1e-12 || wgt == 0 then (nx, ny) else if l > 1e-12 then (vx / l, vy / l) else (tx, ty)

-- マウスのとき：中心のまわりを回る向き（半径と直角）をまぜる
swirlDir :: Double -> Double -> Double -> Double -> Double -> Double -> Double -> Double -> V2
swirlDir nx ny x y cx cy mix sig =
  let dx = x - cx
      dy = y - cy
      r = hypot dx dy
      wgt = mix * exp (negate (r * r) / (sig * sig))
      vx = (1 - wgt) * nx + wgt * (negate dy / r)
      vy = (1 - wgt) * ny + wgt * (dx / r)
      l = hypot vx vy
  in if r < 1e-9 || wgt == 0 then (nx, ny) else if l > 1e-12 then (vx / l, vy / l) else (negate dy / r, dx / r)

noiseDir :: Nz -> Double -> Double -> V2
noiseDir nz x y = let a = fbm2 (gnoise2 nz) (x * sc15) (y * sc15) 3 2 0.5 * 2 * pi * 1.5 in (cos a, sin a)

step :: Env -> Float -> World -> IO World
step env _ w0 = do
  -- カメラの明るさ（本物の映像が来ているときだけ）
  mg <- case wCam w0 of
    Just c | wUseCam w0 -> do
      l <- camLive c
      if not l then pure Nothing else do
        f <- cameraFrame c
        let (cw, ch) = cameraSize c
        pure (grabGray cw ch f)
    _ -> pure Nothing
  let w = case mg of
        Just g -> let (ox, oy) = sobel g gw15 gh15 in w0 { wGray = g, wGx = ox, wGy = oy, wCamOk = True }
        Nothing -> w0 { wCamOk = False }
      aw = wAw w
      ah = wAh w
      ax = 40
      ay = 96
      (mx0, my0) = mouseP env
      fr = i2d (envFrame env)
      (mx, my) = if realToFrac mx0 > ax && realToFrac mx0 < ax + aw && realToFrac my0 > ay && realToFrac my0 < ay + ah
                   then (clampv (realToFrac mx0 - ax) 0 aw, clampv (realToFrac my0 - ay) 0 ah)
                   else (aw / 2 + 0.3 * aw * cos (fr * 0.01), ah / 2 + 0.3 * ah * sin (fr * 0.013))
      mix = at' mixes15 (wMix w) 0.7
      nz = wNz w
      move (acc, hits) (px, py, life) = do
        let (nx, ny) = noiseDir nz px py
            (dx, dy) = if wCamOk w
                         then let i = min (gh15 - 1) (floorI (py / ah * i2d gh15)) * gw15 + min (gw15 - 1) (floorI (px / aw * i2d gw15))
                              in mixDir nx ny (outAt (wGx w) i) (outAt (wGy w) i) mix
                         else swirlDir nx ny px py mx my mix (0.22 * ah)
            x2 = px + step15 * dx
            y2 = py + step15 * dy
            bx = floorI ((px + x2) / 2 / i2d k15)
            by = floorI ((py + y2) / 2 / i2d k15)
            hit = if bx >= 0 && by >= 0 && bx < wBw w && by < wBh w then (by * wBw w + bx) : hits else hits
            life' = life - 1
        if life' <= 0 || x2 < 0 || y2 < 0 || x2 >= aw || y2 >= ah || not (isFin x2 && isFin y2)
          then do { a <- rnd; b <- rnd; l <- rndInt 160; pure ((a * aw, b * ah, 40 + l) : acc, hit) }
          else pure ((x2, y2, life') : acc, hit)
      ((pts', hits), g') = runWith (wRng w) (foldlR move ([], []) (U.toList (wPts w)))
      art' = U.modify (\mv -> forM_ hits (\i -> UM.modify mv (\d -> d + (1 - d) * alpha15) i)) (wArt w)
  pure w { wPts = U.fromList (reverse pts'), wRng = g', wArt = art', wMxy = (mx, my) }

draw :: Env -> World -> Picture
draw env w = view env
  [ board env
  , hudTitle env "Webcam changes the flow: mix in the direction along edges (perpendicular to the brightness slope)"
      "C camera / mouse   Up/Down mix strength   V show camera image   X clear   N new seed   S save   (no camera: the mouse is the vortex centre)"
  , imgPic ax ay (f2 aw) (f2 ah) bw bh pix
  , if wCamOk w then Blank
    else Pictures [ Color (col rust) (ringAt (ax + f2 mx) (ay + f2 my) (0.44 * f2 ah) 2), Color (col rust) (circleAt (ax + f2 mx) (ay + f2 my) 8) ]
  , frameBox ax ay (f2 aw) (f2 ah)
  , panelBox rx ay (envW env - rx - 30) 340
  , note (if wCamOk w then "Camera: flows along edges" else "Mouse: a vortex around it") (rx + 16) (ay + 32) (if wCamOk w then moss else rust) 16
  , note ("mix strength " ++ jsNum mix ++ " (Up/Down)") (rx + 16) (ay + 60) ink 14
  , note "dir = (1 - w) noise + w edge" (rx + 16) (ay + 92) ink 14
  , note ("w = mix x min(1, |slope| / " ++ jsNum g0_15 ++ ")") (rx + 16) (ay + 114) ink 14
  , note "edge dir: perpendicular to" (rx + 16) (ay + 136) ink 14
  , note "slope (gx, gy) = (-gy, gx)/|g|" (rx + 16) (ay + 158) ink 14
  , note "slope from a Sobel filter" (rx + 16) (ay + 190) dimc 14
  , note "V: faint camera image on top" (rx + 16) (ay + 214) dimc 14
  , note "X: clear the lines" (rx + 16) (ay + 238) dimc 14
  , note (if wUseCam w && not (wCamOk w) then "waiting for camera (C: mouse)" else show count15 ++ " particles  seed " ++ show (wSeed w)) (rx + 16) (ay + 270) dimc 14
  , note "S saves. Stay still ~10 s and" (rx + 16) (ay + 302) dimc 14
  , note "the edge lines get clearer" (rx + 16) (ay + 322) dimc 14
  , drawSelfTest env (wTest w) ]
  where
    ax = 40
    ay = 96
    aw = wAw w
    ah = wAh w
    bw = wBw w
    bh = wBh w
    (mx, my) = wMxy w
    mix = at' mixes15 (wMix w) 0.7
    rx = ax + f2 aw + 24
    (pr, pg, pb) = panelc
    (ir, ig, ib) = ink
    camA = 90 / 255
    pix x y =
      let d = realToFrac (outAt (wArt w) (y * bw + x)) :: Float
          r0 = pr + (ir - pr) * d
          g0 = pg + (ig - pg) * d
          b0 = pb + (ib - pb) * d
          gv = 255 * realToFrac (outAt (wGray w) (min (gh15 - 1) (y * gh15 `div` bh) * gw15 + min (gw15 - 1) (x * gw15 `div` bw))) :: Float
          (r, g, b) = if wShow w && wCamOk w then (r0 + (gv - r0) * camA, g0 + (gv - g0) * camA, b0 + (gv - b0) * camA) else (r0, g0, b0)
      in (fromIntegral (c8 r), fromIntegral (c8 g), fromIntegral (c8 b))

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (SpecialKey KeyUp) Down _ _ -> pure w { wMix = min (length mixes15 - 1) (wMix w + 1) }
  EventKey (SpecialKey KeyDown) Down _ _ -> pure w { wMix = max 0 (wMix w - 1) }
  EventKey (Char c) Down _ _
    | c == 'c' || c == 'C' -> pure w { wUseCam = not (wUseCam w) && maybe False (const True) (wCam w) }
    | c == 'v' || c == 'V' -> pure w { wShow = not (wShow w) }
    | c == 'x' || c == 'X' -> pure w { wArt = U.map (const 0) (wArt w) }
    | c == 'n' || c == 'N' -> pure (restart15 env w { wSeed = wSeed w + 1 })
    | c == 's' || c == 'S' -> saveSvg "webcam_flow" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. カメラの前で動かずに待とう。顔の輪郭や窓のふちが、線で浮かびあがってくる？
-- 2. ↑↓ でまぜる強さを 0 にすると 07 と同じ。1 にすると？
-- 3. 明るい紙や手をゆっくり動かすと、流れはどう変わる？
-- 4. ★ mixDir の輪郭の向きを、坂の向き (gx, gy) そのものにすると？（明るい所へ集まる）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let w = 20
      h = 15
      ramp = U.generate (w * h) (\i -> let (y, x) = i `divMod` w in 0.03 * i2d x - 0.02 * i2d y + 0.4)
      (ox, oy) = sobel ramp w h
      lin = and [ near (ox U.! (y * w + x)) 0.03 1e-12 && near (oy U.! (y * w + x)) (-0.02) 1e-12 | y <- [1 .. h - 2], x <- [1 .. w - 2] ]
      dsc = U.generate (gw15 * gh15) (\i -> let (y, x) = i `divMod` gw15 in if hypot (i2d x - 40) (i2d y - 30) < 15 then 0.9 else 0.2)
      (dx, dy) = sobel dsc gw15 gh15
      nz151 = nzSeed 151
      (radial, cnt) = foldl' (\(s, c) (x, y) ->
                         let i = y * gw15 + x
                             g = hypot (dx U.! i) (dy U.! i)
                         in if g < g0_15 then (s, c) else
                              let (nx, ny) = noiseDir nz151 (i2d x * 7) (i2d y * 7)
                                  (d0, d1) = mixDir nx ny (dx U.! i) (dy U.! i) 1
                                  r = hypot (i2d x - 40) (i2d y - 30)
                              in (s + abs ((d0 * (i2d x - 40) + d1 * (i2d y - 30)) / r), c + 1 :: Int))
                       (0, 0) [ (x, y) | y <- [1 .. gh15 - 2], x <- [1 .. gw15 - 2] ]
      ((unit, perp, pureOk), g1) = runWith (rngOf 15) $ foldlR (\(u, p, pu) k -> do
          a <- rnd
          gxr <- randn
          gyr <- randn
          let ang = a * 6.283
              nx = cos ang
              ny = sin ang
              gx' = gxr * 0.1
              gy' = gyr * 0.1
              m = at' mixes15 (k `mod` 4) 0
              (d0, d1) = mixDir nx ny gx' gy' m
              (e0, e1) = mixDir nx ny gx' gy' 0
              gm = hypot gx' gy'
              perpOk = if gm >= g0_15 then let (t0, t1) = mixDir (negate gy' / gm) (gx' / gm) gx' gy' 1 in near (t0 * gx' + t1 * gy') 0 1e-12 else True
          sx <- rnd
          sy <- rnd
          let (s0, s1) = swirlDir nx ny (sx * 100) (sy * 100) 50 50 1 1e9
          pure (u && near (hypot d0 d1) 1 1e-12 && near (hypot s0 s1) 1 1e-12, p && perpOk, pu && e0 == nx && e1 == ny)) (True, True, True) [0 .. 2999 :: Int]
      (sw, _) = runWith g1 $ foldlR (\ok _ -> do
          x <- rnd
          y <- rnd
          let (s0, s1) = swirlDir 1 0 (x * 100) (y * 100) 50 50 1 1e12
          pure (ok && near (s0 * (x * 100 - 50) + s1 * (y * 100 - 50)) 0 1e-9)) True [1 .. 200 :: Int]
      run sd = let nz' = nzSeed sd
               in hashNums (concat [ [a, b] | k <- [0 .. 399 :: Int], let (nx, ny) = noiseDir nz' (i2d k * 3.1) (i2d k * 1.7)
                                            , let (a, b) = mixDir nx ny (dx U.! (k * 11 `mod` U.length dx)) (dy U.! (k * 11 `mod` U.length dy)) 0.7 ])
  in [ ("明るさがまっすぐな坂 0.03x − 0.02y の画像で、ソーベルの坂 = (0.03, −0.02)（中の全部の画素、1e-12）", lin)
     , ("明るい円の画像：まぜる強さ 1 なら、輪郭の上の向きは円に沿う（半径方向の成分の平均 " ++ fmtN (radial / i2d (max 1 cnt)) 3 ++ " < 0.3、" ++ show cnt ++ " 画素）", cnt > 40 && radial / i2d cnt < 0.3)
     , ("まぜた向きはいつも長さ 1、まぜる強さ 0 ならノイズの向きそのまま", unit && pureOk)
     , ("輪郭だけの向きは、坂と直角（内積 0、1e-12）", perp)
     , ("マウスの渦：中心の近くでは、向きは半径と直角（まわりを回る）", sw)
     , ("同じ種 → 同じ流れ（指紋）、ちがう種 → ちがう", run 5 == run 5 && run 5 /= run 6) ]

-- ==================================================
-- ここから下は「ノイズの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（「霧と苔」：うすい灰緑の地、濃い炭色の文字、苔の緑とさびの橙。明るさもはっきり変える）
type RGB = (Float, Float, Float)

bgc, ink, moss, rust, slate, sand, plum, dimc, panelc, linec, gridc :: RGB
bgc = (232, 236, 228)                         -- 背景（霧のような灰緑）
ink = (36, 40, 42)                            -- 文字（炭色）
moss = (78, 116, 52)
rust = (184, 86, 43)
slate = (58, 98, 128)
sand = (196, 160, 88)
plum = (126, 84, 118)
dimc = (104, 112, 106)
panelc = (246, 248, 243)
linec = (192, 200, 188)
gridc = (220, 226, 216)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- 0〜255 の小数を画素の 1 バイトに（p5.js の pixels と同じく、丸めてはさむ）
w8 :: Double -> Word8
w8 v = if isNaN v then 0 else fromIntegral (max 0 (min 255 (round v :: Int)))

-- 背景を BG でぬる
board :: Env -> Picture
board env = Color (col bgc) (rectTL 0 0 (envW env) (envH env))

-- 枠だけの長方形（p5.js 版の frameBox）
frameBox :: Float -> Float -> Float -> Float -> Picture
frameBox x y w h = Color (col linec) (frameTL 1 x y w h)

-- clampv(v, a, b)：はさむ（NaN なら a に戻す）
clampv :: Double -> Double -> Double -> Double
clampv v a b = if isNaN v then a else if v < a then a else if v > b then b else v

clampF' :: Float -> Float -> Float -> Float
clampF' v a b = if isNaN v then a else if v < a then a else if v > b then b else v

sumOf :: [Double] -> Double                   -- 左から順に足す（JavaScript の for と同じ順番）
sumOf = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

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

-- Math.max(...a)・Math.min(...a)（NaN が混じれば NaN、空なら −∞・+∞）
maxL, minL :: [Double] -> Double
maxL = foldl' maxN (-1 / 0)
minL = foldl' minN (1 / 0)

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

-- リストの i 番目を f で変える
modifyAt :: Int -> (a -> a) -> [a] -> [a]
modifyAt i f xs = [if k == i then f x else x | (k, x) <- zip [0 ..] xs]

setAt :: Int -> a -> [a] -> [a]
setAt i v = modifyAt i (const v)

-- 長さ n までに（古いものから捨てる。p5.js 版の push → shift）
pushCap :: Int -> a -> [a] -> [a]
pushCap n v xs = let ys = xs ++ [v] in if length ys > n then drop (length ys - n) ys else ys

-- いちばん小さい値の番号（同点なら小さい番号）
argMin :: [Double] -> Int
argMin xs = fst (foldl' (\(bi, bv) (i, v) -> if v < bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))

-- 1 次元の配列の i 番目（なければ 0）
outAt :: U.Vector Double -> Int -> Double
outAt v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

vec :: [Double] -> U.Vector Double
vec = U.fromList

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

type V2 = (Double, Double)                    -- 2 次元の点・ベクトル

-- いちばん大きい値の番号（同点なら小さい番号。p5.js 版の argMax）
argMax :: [Double] -> Int
argMax xs = fst (foldl' (\(bi, bv) (i, v) -> if v > bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))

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

-- いまの列を覚えておいて、あとで戻す（p5.js 版の keep = rngState … rngState = keep）
keepRng :: R a -> R a
keepRng m = R (\s -> (fst (runR m s), s))

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\(Rng s) -> let a = s + 0x6d2b79f5 in (rndOut a, Rng a))

-- 別の用事で乱数を使うときは、今の位置を預けて、あとで戻す（p5.js 版の rngPush(s) … rngPop()）
withRngPush :: Int -> R a -> R a
withRngPush s m = R (\g -> (fst (runR m (rngOf s)), g))

rndRange :: Double -> Double -> R Double      -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd

rndInt :: Int -> R Int                        -- 0〜n−1 の整数
rndInt n = fmap (\u -> min (n - 1) (floorI (u * i2d n))) rnd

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

-- ---- 自作のノイズ（p5.js 版と同じ表・同じ式）。格子点ごとの乱数の表を、種から作る
-- nzP：0〜255 を混ぜた並び（2 回くり返して 512 個）、nzV：格子点の値（−1〜1）、nzGx・nzGy：格子点の傾き（8 方向の長さ 1 の矢印）
data Nz = Nz { nzP :: !(U.Vector Int), nzV, nzGx, nzGy :: !(U.Vector Double) }

-- 種 s から表を作る（ふだんの乱数の列はずらさない = 別の列で）
nzSeed :: Int -> Nz
nzSeed s = withSeed s $ do
  p <- foldlR (\v i -> do
                 j <- rndInt (i + 1)
                 pure (v U.// [(i, v U.! j), (j, v U.! i)])) (U.enumFromN 0 256) [255, 254 .. 1]   -- フィッシャー–イェーツで混ぜる
  vs <- replicateR 256 (fmap (\u -> u * 2 - 1) rnd)
  ks <- replicateR 256 (rndInt 8)
  pure (Nz (p U.++ p) (U.fromList vs) (U.fromList [ cos (i2d k * pi / 4) | k <- ks ]) (U.fromList [ sin (i2d k * pi / 4) | k <- ks ]))

type Fade = Double -> Double
fadeLin, fade3, fade5 :: Fade
fadeLin t = t                                 -- つなぎ方：直線（かどができる）
fade3 t = t * t * (3 - 2 * t)                 -- 3 次：3t² − 2t³（傾きが 0 でつながる）
fade5 t = t * t * t * (t * (t * 6 - 15) + 10) -- 5 次：6t⁵ − 15t⁴ + 10t³（曲がり方も 0 でつながる）

pAt :: Nz -> Int -> Int
pAt nz i = U.unsafeIndex (nzP nz) i
vAt, gxAt, gyAt :: Nz -> Int -> Double
vAt nz i = U.unsafeIndex (nzV nz) i
gxAt nz i = U.unsafeIndex (nzGx nz) i
gyAt nz i = U.unsafeIndex (nzGy nz) i

hash1 :: Nz -> Int -> Int
hash1 nz i = pAt nz (i .&. 255)
hash2 :: Nz -> Int -> Int -> Int
hash2 nz i j = pAt nz (pAt nz (i .&. 255) + (j .&. 255))
hash3 :: Nz -> Int -> Int -> Int -> Int
hash3 nz i j k = pAt nz (pAt nz (pAt nz (i .&. 255) + (j .&. 255)) + (k .&. 255))

-- 1 次元の値ノイズ（−1〜1）。整数の点ではその格子点の値そのもの
vnoise1 :: Nz -> Fade -> Double -> Double
vnoise1 nz fd x =
  let i = floorI x
      a = vAt nz (hash1 nz i)
      b = vAt nz (hash1 nz (i + 1))
  in a + (b - a) * fd (x - i2d i)

-- 2 次元の値ノイズ（−1〜1）：4 すみの値を、なめらかな重みでまぜる
vnoise2 :: Nz -> Fade -> Double -> Double -> Double
vnoise2 nz fd x y =
  let i = floorI x
      j = floorI y
      u = fd (x - i2d i)
      v = fd (y - i2d j)
      a = vAt nz (hash2 nz i j)
      b = vAt nz (hash2 nz (i + 1) j)
      c = vAt nz (hash2 nz i (j + 1))
      d = vAt nz (hash2 nz (i + 1) (j + 1))
      top = a + (b - a) * u
      bot = c + (d - c) * u
  in top + (bot - top) * v

-- 3 次元の値ノイズ（−1〜1）。8 すみ
vnoise3 :: Nz -> Double -> Double -> Double -> Double
vnoise3 nz x y z =
  let i = floorI x
      j = floorI y
      k = floorI z
      u = fade5 (x - i2d i)
      v = fade5 (y - i2d j)
      w = fade5 (z - i2d k)
      c di dj dk = vAt nz (hash3 nz (i + di) (j + dj) (k + dk))
      x00 = c 0 0 0 + (c 1 0 0 - c 0 0 0) * u
      x10 = c 0 1 0 + (c 1 1 0 - c 0 1 0) * u
      x01 = c 0 0 1 + (c 1 0 1 - c 0 0 1) * u
      x11 = c 0 1 1 + (c 1 1 1 - c 0 1 1) * u
      y0 = x00 + (x10 - x00) * v
      y1 = x01 + (x11 - x01) * v
  in y0 + (y1 - y0) * w

-- 2 次元の勾配ノイズ（パーリンノイズのしくみ、−1〜1）：すみの傾きと、すみからの向きの内積をまぜる
gnoise2 :: Nz -> Double -> Double -> Double
gnoise2 nz x y =
  let i = floorI x
      j = floorI y
      fx = x - i2d i
      fy = y - i2d j
      u = fade5 fx
      v = fade5 fy
      h00 = hash2 nz i j
      h10 = hash2 nz (i + 1) j
      h01 = hash2 nz i (j + 1)
      h11 = hash2 nz (i + 1) (j + 1)
      n00 = gxAt nz h00 * fx + gyAt nz h00 * fy
      n10 = gxAt nz h10 * (fx - 1) + gyAt nz h10 * fy
      n01 = gxAt nz h01 * fx + gyAt nz h01 * (fy - 1)
      n11 = gxAt nz h11 * (fx - 1) + gyAt nz h11 * (fy - 1)
      top = n00 + (n10 - n00) * u
      bot = n01 + (n11 - n01) * u
  in sqrt2 * (top + (bot - top) * v)          -- 2 次元では最大 √½ なので √2 倍して −1〜1 に

sqrt2 :: Double
sqrt2 = sqrt 2

-- fBm：周波数を lac 倍・振幅を gain 倍にして oct 枚重ねる。振幅の合計で割るので −1〜1。nf はもとのノイズ（ふつうは gnoise2 nz）
fbm2 :: (Double -> Double -> Double) -> Double -> Double -> Int -> Double -> Double -> Double
fbm2 nf x y oct lac gain = go 0 0 1 1 0
  where
    go !o !s !a !f !tot
      | o >= oct = s / tot
      | otherwise = go (o + 1) (s + a * nf (x * f + i2d o * 31.7) (y * f - i2d o * 17.3)) (a * gain) (f * lac) (tot + a)

-- 3 次元の値ノイズを重ねた fBm（−1〜1）
fbm3 :: Nz -> Double -> Double -> Double -> Int -> Double -> Double -> Double
fbm3 nz x y z oct lac gain = go 0 0 1 1 0
  where
    go !o !s !a !f !tot
      | o >= oct = s / tot
      | otherwise = go (o + 1) (s + a * vnoise3 nz (x * f + i2d o * 31.7) (y * f - i2d o * 17.3) (z * f + i2d o * 11.1)) (a * gain) (f * lac) (tot + a)

-- ---- 色の道（0〜1 の数を色に）。止まり木の色を直線でつなぐ
type C3 = (Double, Double, Double)
type Ramp = [(Double, C3)]

rampMoss, rampRust, rampFog :: Ramp
rampMoss = [(0, (30, 36, 34)), (0.35, (58, 92, 50)), (0.6, (128, 150, 84)), (0.82, (206, 200, 150)), (1, (246, 244, 230))]
rampRust = [(0, (40, 30, 34)), (0.4, (126, 58, 40)), (0.7, (204, 122, 64)), (1, (250, 226, 180))]
rampFog = [(0, (44, 64, 78)), (0.45, (104, 140, 150)), (0.75, (188, 206, 200)), (1, (246, 248, 242))]

rampCol :: Ramp -> Double -> C3
rampCol st t0 =
  let t = clampv t0 0 1
      n = length st
      pick k = if k < n - 1 && fst (at' st k (0, (0, 0, 0))) < t then pick (k + 1) else k
      k1 = pick 1
      (ta, (ar, ag, ab)) = at' st (k1 - 1) (0, (0, 0, 0))
      (tb, (br, bg, bb)) = at' st k1 (1, (0, 0, 0))
      s = (t - ta) / maxN 1e-9 (tb - ta)
  in (ar + (br - ar) * s, ag + (bg - ag) * s, ab + (bb - ab) * s)

-- 画素の色（0〜255 の 3 バイト）
type Px = (Word8, Word8, Word8)
pxOf :: C3 -> Px
pxOf (r, g, b) = (w8 r, w8 g, w8 b)

rampPx :: Ramp -> Double -> Px
rampPx st t = pxOf (rampCol st t)

-- C3 を描く色に
colC :: C3 -> Color
colC (r, g, b) = col (f2 r, f2 g, f2 b)

-- 画素の並び（左上から、1 画素 3 バイト）を w × h の絵にして、左上 (x, y)・幅 dw・高さ dh に広げて置く（p5.js の image）
imgPic :: Float -> Float -> Float -> Float -> Int -> Int -> (Int -> Int -> Px) -> Picture
imgPic x y dw dh iw ih f =
  if iw <= 0 || ih <= 0 then Blank
  else Translate (x + dw / 2) (y + dh / 2) (Scale (dw / i2f iw) (negate dh / i2f ih) (pixelImage iw ih 1 f))

-- w × h の画像を、関数から一度に作る（1 画素 = (赤, 緑, 青)）
data Img = Img { imW, imH :: !Int, imPx :: !(U.Vector Px) }

mkImg :: Int -> Int -> (Int -> Int -> Px) -> Img
mkImg w h f = Img w h (U.generate (w * h) (\i -> let (y, x) = i `divMod` w in f x y))

imgAt :: Img -> Int -> Int -> Px
imgAt im x y =
  let q = y * imW im + x
      v = imPx im
  in if q < 0 || q >= U.length v then (0, 0, 0) else U.unsafeIndex v q

showImg :: Img -> Float -> Float -> Float -> Float -> Picture
showImg im x y w h = imgPic x y w h (imW im) (imH im) (imgAt im)

-- ---- グラフの道具：G { 左上 x y, 幅 w, 高さ h, x の範囲 x0〜x1, y の範囲 y0〜y1 }
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }
gX :: G -> Double -> Float
gX g v = gx g + f2 (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g
gY :: G -> Double -> Float
gY g v = gy g + gh g - f2 (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g
-- 枠と目盛り（目盛りの数は有効数字 4 桁）、x 軸と y 軸の名前
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures
  [ Color (col panelc) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Color (col linec) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , Pictures [ sayT (precN 4 v) (gX g v) (gy g + gh g + 4) 14 (col dimc) True | v <- xt ]
  , Pictures [ sayRM (precN 4 v) (gx g - 5) (gY g v) 14 (col dimc) | v <- yt ]
  , sayR xl (gx g + gw g) (gy g + gh g + 34) 14 (col ink)
  , say yl (gx g) (gy g - 8) 14 (col ink) ]
-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w。1 以下は細い線）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> if w <= 1 then Line pts else thickPath w pts
  _ -> Blank
-- arr の i 番目を x = xOf i に。長いときは間引いて 800 点まで
drawCurveX :: G -> [Double] -> Color -> Float -> (Int -> Double) -> Picture
drawCurveX g arr c sw xOf =
  let n = length arr
      stride = max 1 ((n + 799) `div` 800)
      pts = [ (gX g (xOf i), gY g v) | (i, v) <- zip [0 ..] arr, i `mod` stride == 0, isFin v ]
  in Color c (polyline sw pts)
drawCurve :: G -> [Double] -> RGB -> Float -> Picture
drawCurve g arr c sw = drawCurveX g arr (col c) sw i2d
drawCurveXs :: G -> [Double] -> [Double] -> RGB -> Float -> Picture
drawCurveXs g arr xs c sw = let xv = U.fromList xs in drawCurveX g arr (col c) sw (\i -> outAt xv i)
-- 凡例：items = [(色, 名前, 点線か)]
legend :: Float -> Float -> [(RGB, String, Bool)] -> Picture
legend x y items = Pictures
  [ Pictures [ Color (col c) (if dsh then dashLine 3 x yy (x + 18) yy 4 3 else lineW 3 (x, yy) (x + 18, yy)), sayLM s (x + 26) yy 14 (col ink) ]
  | (k, (c, s, dsh)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- 矢印（太さ wt、先の大きさ hs。長さ 0.5 以下なら描かない）
arrowLine :: Float -> Float -> Float -> Float -> Float -> Float -> Picture
arrowLine wt x1 y1 x2 y2 hs =
  let l = hyp (x2 - x1) (y2 - y1)
      ux = (x2 - x1) / l
      uy = (y2 - y1) / l
  in if not (l > 0.5) then Blank else
       Pictures [ lineW wt (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
                , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ]

-- 点線（太さ wt、線 on、すき間 off ピクセル）
dashLine :: Float -> Float -> Float -> Float -> Float -> Float -> Float -> Picture
dashLine wt x1 y1 x2 y2 on off =
  let l = hyp (x2 - x1) (y2 - y1)
      per = on + off
      p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)
  in if not (l > 0) || not (per > 0) then Blank else
       Pictures [ lineW wt (p s) (p (min l (s + on))) | s <- takeWhile (< l) (iterate (+ per) 0) ]

-- 点線の折れ線
dashPath :: Float -> Float -> Float -> [(Float, Float)] -> Picture
dashPath wt on off pts = Pictures [ dashLine wt x1 y1 x2 y2 on off | ((x1, y1), (x2, y2)) <- zip pts (drop 1 pts) ]

-- 画面の文字は ASCII だけ（∞ や − などは近い ASCII に直す）
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '∞' -> "inf"; '−' -> "-"; '×' -> "x"; '≈' -> "~"; '≤' -> "<="; '≥' -> ">="; '→' -> "->"; '←' -> "<-"
          '·' -> "."; '…' -> "..."; '✓' -> "OK"; '✗' -> "x"; 'π' -> "pi"; 'α' -> "alpha"; 'β' -> "beta"; 'θ' -> "theta"
          'ω' -> "omega"; 'τ' -> "tau"; 'Δ' -> "d"; '°' -> " deg"; '²' -> "^2"; '³' -> "^3"; 'μ' -> "mu"; '±' -> "+-"
          'σ' -> "s"; 'φ' -> "phi"; 'ψ' -> "psi"; 'ε' -> "eps"; 'γ' -> "gamma"; 'λ' -> "lambda"; 'η' -> "eta"
          'Σ' -> "sum "; '√' -> "sqrt"; '≠' -> "!="; '↑' -> "^"; '↓' -> "v"; '≪' -> "<<"; '⇔' -> "<->"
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
frameTL wt x y w h = if wt <= 1 then Line [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]
                     else thickPath wt [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y - wt / 2)]

hyp :: Float -> Float -> Float
hyp a b = sqrt (a * a + b * b)

-- 太さ wt の線分（1 以下は細い線）
lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

-- パネル（p5.js 版の枠つきの長方形）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Pictures [Color (col panelc) (rectTL x y w h), Color (col linec) (frameTL 1 x y w h)]

-- 左上の見出しと操作の説明（説明は幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (say t 30 38 22 (col ink) : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])

-- ---- 自己テストの道具
near :: Double -> Double -> Double -> Bool
near a b tol = isFin a && abs (a - b) <= tol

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
drawSelfTest env rs = drawSelfTestAt (envW env - 200) (envH env - 14) rs

drawSelfTestAt :: Float -> Float -> [(String, Bool)] -> Picture
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col moss else col rust)
-- 数の列を 1e-6 に丸めた整数にして混ぜた「指紋」（同じ列なら同じ数。p5.js 版の hashNums）
hashNums :: [Double] -> Word32
hashNums = foldl' mix 2166136261
  where
    mix h v =
      let q = jsRound (v * 1e6)
          h1 = (h `xor` fromIntegral q) * 16777619
          hi = floor (i2d q / 4294967296) :: Int
      in (h1 `xor` fromIntegral hi) * 16777619
