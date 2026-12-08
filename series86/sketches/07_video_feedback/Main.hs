{-# OPTIONS_GHC -O2 #-}
-- ============================================
-- 86-07 映像のフィードバック ─ 前のフレームを少し回して、少し縮めて（または広げて）、少し暗くしてから、今の映像を上に重ねる。これを毎フレームくり返す。
-- カメラをモニターに向けたときのような、どこまでも続く回廊やうずまきができる。画素ごとに「前のフレームのどこから来たか」を逆に計算して、
-- まわりの 4 画素から補間して取る（双線形補間）。色の回転を入れると、重なるたびに色が少しずつ変わる
-- 1 画像を中に重ねる / 2 マウスで光を描く / 3 カメラを中に重ねる / ← → 回転 / ↑↓ 拡大・縮小 / D 暗くなる速さ / H 色の回転 / スペース 消す / S 保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl', sortBy)
import qualified Data.List
import Data.Ord (comparing)
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word8, Word32)
import Numeric (floatToDigits, showHex)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import qualified Data.ByteString as B
import qualified Data.ByteString.Unsafe as BU

fw, fh :: Int
fw = 320                                      -- ★ 計算する大きさ（画面には 2 倍で表示）
fh = 200

decays :: [Double]
decays = [0.9, 0.95, 0.98, 1]                 -- ★ 1 回ごとに残す明るさの割合

inset :: Double
inset = 0.42                                  -- ★ 中に重ねる映像の大きさ（幅の割合）

seed7 :: Int
seed7 = 12

insW, insH :: Int
insW = jsRound (i2d fw * inset)               -- 中に重ねる映像の大きさ（134 × 84）
insH = jsRound (i2d fh * inset)

-- 色の画像は RGB の 3 つずつの並び（p5.js 版の Float32Array と同じく、小数を Float にしまう）
type Acc = U.Vector Float

data World = World
  { wSrc   :: !Int                            -- 1 画像、2 光、3 カメラ
  , wRot   :: !Int                            -- 回転（度 / 回）
  , wZoom  :: !Double                         -- 拡大（倍 / 回）
  , wDec   :: !Int                            -- 残す明るさの番号
  , wHue   :: !Bool
  , wAcc   :: !Acc
  , wStill :: !Img
  , wLive  :: !Bool
  , wCam   :: !Cam
  , wTest  :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "86-07 Video feedback" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = step
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World 1 2 1.04 2 True (U.replicate (3 * fw * fh) 0) (makeStill seed7 insW insH Nothing) False camNone []

type M3 = (Double, Double, Double, Double, Double, Double, Double, Double, Double)

-- 灰色の軸（1,1,1）のまわりに色を回す 3 × 3 の行列（灰色は変わらず、R + G + B も変わらない）
hueMatrix :: Double -> M3
hueMatrix deg =
  let a = deg * pi / 180
      c = cos a
      s = sin a
      k = (1 - c) / 3
      r3 = sqrt (1 / 3) * s
  in (c + k, k - r3, k + r3, k + r3, c + k, k - r3, k - r3, k + r3, c + k)

-- dst(p) = dec × 色の回転 × src(中心 + 回転(−deg)·(p − 中心) / zm)
feedbackStep :: Acc -> Int -> Int -> Double -> Double -> Double -> Maybe M3 -> Acc
feedbackStep src w h deg zm dec hm = U.create (do
  dst <- UM.new (3 * w * h)
  let a = -deg * pi / 180
      ca = cos a
      sa = sin a
      cx = i2d (w - 1) / 2
      cy = i2d (h - 1) / 2
      (m0, m1, m2, m3, m4, m5, m6, m7, m8) = maybe (1, 0, 0, 0, 1, 0, 0, 0, 1) id hm   -- 色の回転（なければ何もしない行列）
      useM = maybe False (const True) hm
      s :: Int -> Double
      s q = realToFrac (U.unsafeIndex src q)
      cl :: Double -> Float
      cl v = realToFrac (max 0 (min 255 (dec * v)))   -- 0〜255 にはさむ
      pixel !x !y = do
        let dx = (i2d x - cx) / zm
            dy = (i2d y - cy) / zm
            sx = cx + ca * dx - sa * dy
            sy = cy + sa * dx + ca * dy
            x0 = floor sx :: Int
            y0 = floor sy :: Int
            fx = sx - i2d x0
            fy = sy - i2d y0
            o = 3 * (y * w + x)
        if not (x0 >= 0 && y0 >= 0 && x0 < w && y0 < h)
          then do { UM.unsafeWrite dst o 0; UM.unsafeWrite dst (o + 1) 0; UM.unsafeWrite dst (o + 2) 0 }
          else do
            -- まわりの 4 画素の重みつき平均（外は黒）。左上・右上・左下・右下の順に足す
            let w0 = (1 - fx) * (1 - fy)
                w1 = fx * (1 - fy)
                w2 = (1 - fx) * fy
                w3 = fx * fy
                k1 = x0 + 1 < w && w1 /= 0
                k2 = y0 + 1 < h && w2 /= 0
                k3 = x0 + 1 < w && y0 + 1 < h && w3 /= 0
                k0 = w0 /= 0
                q0 = 3 * (y0 * w + x0)
                q2 = q0 + 3 * w
                ch c = (if k0 then w0 * s (q0 + c) else 0) + (if k1 then w1 * s (q0 + 3 + c) else 0)
                       + (if k2 then w2 * s (q2 + c) else 0) + (if k3 then w3 * s (q2 + 3 + c) else 0)
                p = ch 0
                q = ch 1
                t = ch 2
            if useM
              then do
                UM.unsafeWrite dst o (cl (m0 * p + m1 * q + m2 * t))
                UM.unsafeWrite dst (o + 1) (cl (m3 * p + m4 * q + m5 * t))
                UM.unsafeWrite dst (o + 2) (cl (m6 * p + m7 * q + m8 * t))
              else do
                UM.unsafeWrite dst o (cl p)
                UM.unsafeWrite dst (o + 1) (cl q)
                UM.unsafeWrite dst (o + 2) (cl t)
      rows !y = when (y < h) (cols 0 y >> rows (y + 1))
      cols !x !y = when (x < w) (pixel x y >> cols (x + 1) y)
  rows 0
  pure dst)

-- まん中に iw × ih の映像を重ねる（ふちに細い白い枠）
pasteInset :: Acc -> Int -> Int -> Img -> Int -> Int -> Acc
pasteInset acc w h px iw ih = U.modify (\m -> do
  let x0 = (w - iw) `div` 2
      y0 = (h - ih) `div` 2
  forM_ [-1 .. ih] $ \y -> forM_ [-1 .. iw] $ \x -> do
    let o = 3 * ((y0 + y) * w + x0 + x)
        edge = x < 0 || y < 0 || x >= iw || y >= ih
        q = 4 * (y * iw + x)
    forM_ [0, 1, 2] $ \c -> UM.unsafeWrite m (o + c) (if edge then 235 else fromIntegral (U.unsafeIndex px (q + c)))) acc

-- マウスの所に光の玉
lightBall :: Acc -> Double -> Double -> Acc
lightBall acc mx my = U.modify (\m ->
  forM_ [-6 .. 6] $ \y -> forM_ [-6 .. 6] $ \x -> do
    let px = jsRound (mx + i2d x)
        py = jsRound (my + i2d y)
        d = hypotJs [i2d x, i2d y]
        wgt = 1 - d / 6.5
        o = 3 * (py * fw + px)
    when (not (px < 0 || py < 0 || px >= fw || py >= fh || d > 6)) $
      forM_ [(0, 255), (1, 120), (2, 90)] $ \(c, k) -> do
        v <- UM.unsafeRead m (o + c)
        UM.unsafeWrite m (o + c) (realToFrac (max (realToFrac v) (k * wgt :: Double)))) acc

step :: Env -> Float -> World -> IO World
step env _ w = do
  live <- if wSrc w == 3 then camGrab (wCam w) else pure Nothing
  let a1 = feedbackStep (wAcc w) fw fh (i2d (wRot w)) (wZoom w) (at' decays (wDec w) 1) (if wHue w then Just (hueMatrix 6) else Nothing)
      a2 = case wSrc w of
             1 -> pasteInset a1 fw fh (wStill w) insW insH
             3 -> pasteInset a1 fw fh (maybe (wStill w) id live) insW insH
             _ -> a1
      (mx, my) = mouseP env
      inside = mx > 40 && mx < 40 + i2f fw * 2 && my > 100 && my < 100 + i2f fh * 2
      fc = i2d (envFrame env)
      (bx, by) = if inside then (realToFrac ((mx - 40) / 2), realToFrac ((my - 100) / 2)) else (i2d fw / 2 + 70 * cos (fc * 0.05), i2d fh / 2 + 50 * sin (fc * 0.07))
      a3 = if wSrc w == 2 || envDown env then lightBall a2 bx by else a2   -- マウスがないときは自動で回る
  pure w { wAcc = a3, wLive = maybe False (const True) live }

draw :: Env -> World -> Picture
draw env w = view env
  ([ hudTitle env "Video feedback: turn, shrink and darken the last frame, add the new one, repeat"
       "1 image inside   2 paint light with the mouse   3 camera inside   <- -> rotation   Up/Down zoom   D fade speed   H colour rotation   Space clear   S save"
   , picRGB fw fh (\i j -> let q = 3 * (j * fw + i) in (b8 q, b8 (q + 1), b8 (q + 2))) vx vy (i2f fw * 2) (i2f fh * 2)
   , frameBox vx vy (i2f fw * 2) (i2f fh * 2) linec
   , note (at' ["", "Inside: test still life", "Paint light with the mouse (it circles by itself otherwise)", if wLive w then "Inside: camera" else "Inside: camera (not available, test still life)"] (wSrc w) "") vx (vy + i2f fh * 2 + 20) dimc 14
   , panelBox rx 100 520 250
   , note "Each frame: new = fade x colour turn x (last frame turned and scaled)" (rx + 16) ty ink 14
   , note ("rotate " ++ show (wRot w) ++ " deg   zoom x" ++ fmtN (wZoom w) 2 ++ "   keep " ++ jsNum dec ++ "   colour turn " ++ (if wHue w then "6 deg" else "off")) (rx + 16) (ty + 30) cyanc 14
   , note ("n frames back: turned " ++ show (wRot w) ++ "n deg, size " ++ fmtN (wZoom w) 2 ++ "^n, brightness " ++ jsNum dec ++ "^n") (rx + 16) (ty + 58) dimc 14
   , note ("Half brightness after " ++ (if dec < 1 then show n50 ++ " frames" else "never") ++ ", " ++ (if wZoom w < 1 then "1/10 size" else "10x size") ++ " after "
           ++ (if wZoom w /= 1 then show (ceiling z10 :: Int) ++ " frames" else "never")) (rx + 16) (ty + 82) dimc 14
   , note "Each pixel asks where it came from in the last frame" (rx + 16) (ty + 116) dimc 14
   , note "and blends the 4 pixels around that point (bilinear)" (rx + 16) (ty + 138) dimc 14
   , note "Zoom > 1 -> old frames grow around the inset (a corridor)" (rx + 16) (ty + 168) ambr 14
   , note "Zoom < 1 -> old frames shrink into the centre (try 2)" (rx + 16) (ty + 190) ambr 14 ]
   ++ [ let s = d2f (wZoom w ** i2d n)
            a = i2f (wRot w * n) * pi / 180
            ww = 210 * d2f inset * 2.4 * s
            hh = ww / 1.6
            b = d2f (dec ** i2d n)
            (ir, ig, ib) = ink
            corner (x, y) = (cx + x * cos a - y * sin a, cy + x * sin a + y * cos a)
        in Color (col (ir * b, ig * b, ib * b)) (thickPath 2 (map corner [(-ww / 2, -hh / 2), (ww / 2, -hh / 2), (ww / 2, hh / 2), (-ww / 2, hh / 2), (-ww / 2, -hh / 2)]))
      | n <- [7, 6 .. 0 :: Int] ]
   ++ [ note "Frames n = 0-7 back (nested)" rx 700 dimc 14
      , drawSelfTest env (wTest w) ])
  where
    vx = 40
    vy = 100
    rx = 720
    ty = 130
    cx = rx + 260
    cy = 560
    dec = at' decays (wDec w) 1
    n50 = ceiling (log 0.5 / log dec) :: Int
    z10 = log (if wZoom w < 1 then 0.1 else 10) / log (wZoom w)
    b8 q = u8c (realToFrac (U.unsafeIndex (wAcc w) q))   -- Uint8ClampedArray に小数を入れる（.5 は偶数へ丸める）

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure w { wRot = max (-8) (wRot w - 1) }
  EventKey (SpecialKey KeyRight) Down _ _ -> pure w { wRot = min 8 (wRot w + 1) }
  EventKey (SpecialKey KeyUp) Down _ _ -> pure w { wZoom = min 1.08 (i2d (jsRound ((wZoom w + 0.01) * 100)) / 100) }
  EventKey (SpecialKey KeyDown) Down _ _ -> pure w { wZoom = max 0.9 (i2d (jsRound ((wZoom w - 0.01) * 100)) / 100) }
  EventKey (SpecialKey KeySpace) Down _ _ -> pure w { wAcc = U.map (const 0) (wAcc w) }
  EventKey (Char c) Down _ _
    | c >= '1' && c <= '3' -> do
        let s = fromEnum c - fromEnum '0'
        cam <- if s == 3 && not (camWant (wCam w)) then camToggle insW insH (wCam w) else pure (wCam w)
        pure w { wSrc = s, wCam = cam }
    | c == 'd' || c == 'D' -> pure w { wDec = (wDec w + 1) `mod` length decays }
    | c == 'h' || c == 'H' -> pure w { wHue = not (wHue w) }
    | c == 'c' || c == 'C' -> do { cam <- camToggle insW insH (wCam w); pure w { wCam = cam } }
    | c == 's' || c == 'S' -> saveSvg "video_feedback" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 回転 0、拡大 1.04 にすると、まっすぐな回廊。回転を入れると、うずまきの回廊に
-- 2. 2 で光を描きながら、拡大を 0.95 と 1.05 でくらべよう。光は中へ？ 外へ？
-- 3. 残す明るさを 1 にすると、いつまでも消えない。0.9 とくらべよう
-- 4. hueMatrix の角度を変えると、重なるたびに色がどう変わる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let w = 21
      h = 21
      vals = withSeed 5 (replicateR ((h - 6) * (w - 6) * 3) (fmap (\u -> i2d (floorI (u * 256))) rnd))
      a = U.fromList (map realToFrac (U.toList (U.update (U.replicate (3 * w * h) (0 :: Double))
            (U.fromList (zip [ 3 * (y * w + x) + c | y <- [3 .. h - 4], x <- [3 .. w - 4], c <- [0, 1, 2] ] vals))))) :: Acc
      sumA v = U.foldl' (\s x -> s + realToFrac x) (0 :: Double) v
      b1 = feedbackStep a w h 0 1 1 Nothing
      b2 = feedbackStep a w h 0 1 0.9 Nothing
      c4 = iterate (\v -> feedbackStep v w h 90 1 1 Nothing) a !! 4
      d = U.generate (3 * w * h) (\k -> if k == 3 * (10 * w + 14) then 255 else 0) :: Acc   -- 中心 (10, 10) から右へ 4 の点
      e = feedbackStep d w h 0 1.5 1 Nothing
      best = U.maxIndex (U.generate (w * h) (\i -> e U.! (3 * i)))
      (h0, h1, h2, h3, h4, h5, h6, h7, h8) = hueMatrix 37
      g0 = h0 * 100 + h1 * 100 + h2 * 100
      g1 = h3 * 100 + h4 * 100 + h5 * 100
      (c0, c1, c2) = (200, 40, 90)
      rc = [h0 * c0 + h1 * c1 + h2 * c2, h3 * c0 + h4 * c1 + h5 * c2, h6 * c0 + h7 * c1 + h8 * c2]
      f120 = iterate (\v -> feedbackStep v w h 7 1.05 1 (Just (hueMatrix 6))) a !! 120
  in [ ("回転 0・拡大 1・明るさ 1 なら、1 回まわしても画像は変わらない", U.and (U.zipWith (\p q -> abs (p - q) < 1e-6) b1 a) && sumA a > 0)
     , ("残す明るさ 0.9 なら、全体の明るさの合計がちょうど 0.9 倍", near (sumA b2) (0.9 * sumA a) (1e-6 * sumA a))
     , ("90° を 4 回まわすと元の画像にもどる（1e-3）", U.and (U.zipWith (\p q -> abs (p - q) < 1e-3) c4 a))
     , ("拡大 1.5 なら、中心から 4 の点は中心から 6 の所へ動く", best == 10 * w + 16)
     , ("色の回転：灰色は灰色のまま、R + G + B は変わらない、色は変わる", near g0 100 1e-9 && near g1 100 1e-9 && near (sumOf rc) 330 1e-9 && maxL (zipWith (\p q -> abs (p - q)) rc [c0, c1, c2]) > 5)
     , ("拡大・回転・色の回転を 120 回くり返しても、値はいつも 0〜255（あふれない）", U.all (\v -> v >= 0 && v <= 255) f120) ]

-- ==================================================
-- ここから下は「画像の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする。画像は RGBA の数の並び（U.Vector Word8）
-- 乱数は p5.js 版と同じ mulberry32。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（暗室：暗い茶色がかった灰色の地、明るい文字。セーフライトの赤と、シアン）
type RGB = (Float, Float, Float)

bgc, ink, redc, cyanc, ambr, grn, coral, dimc, panelc, linec :: RGB
bgc = (26, 23, 22)                            -- 背景（暗室）
ink = (240, 234, 226)                         -- 文字
redc = (236, 92, 72)                          -- セーフライトの赤
cyanc = (100, 208, 228)                        -- シアン
ambr = (240, 188, 100)
grn = (130, 212, 150)
coral = (255, 122, 104)
dimc = (160, 150, 140)
panelc = (40, 36, 34)
linec = (78, 70, 66)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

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
-- ---- 自作の「静物」テスト画像（種つき）。壁と机、しまの布、玉・花びん・箱、やわらかい影。ファイルは読み込まない
-- 画像 = RGBA の数の並び（U.Vector Word8、長さ 幅 × 高さ × 4）。p5.js 版の Uint8ClampedArray と同じ並び
type Img = U.Vector Word8

-- makeStill 種 幅 高さ (Just t) → t を渡すと、玉が 1 つ左右に動く。同じ種なら p5.js 版と同じ数の並び（指紋も同じ）
hsl2rgb :: Double -> Double -> Double -> (Double, Double, Double)   -- 色相・彩度・明度（0〜1）→ (r, g, b)（0〜1）
hsl2rgb h0 s l =
  let h = jsMod (jsMod h0 1 + 1) 1
      a = s * min l (1 - l)
      k n = jsMod (n + h * 12) 12
      f n = l - a * max (-1) (min (k n - 3) (min (9 - k n) 1))
  in (f 0, f 8, f 4)

data Obj = Obj { oKind :: !Int, oX :: !Double, oY :: !Double, oR :: !Double, oCol :: !(Double, Double, Double) }

data Scene = Scene { scHz, scLx, scFreq :: !Double, scWT, scWB, scTF, scTN, scSC :: !(Double, Double, Double), scObjs :: [Obj] }

stillScene :: Int -> Scene                     -- 種 → 場面の決まり（物の種類・位置・大きさ・色）
stillScene seed = fst (runR go (rngOf32 (fromIntegral seed * 7919 + 17)))
  where
    go = do
      wh <- rnd
      u <- rnd
      let th = jsMod (wh + 0.3 + 0.4 * u) 1
      hz <- fmap (\v -> 0.5 + 0.1 * v) rnd
      lx <- fmap (\v -> 0.15 + 0.35 * v) rnd
      freq <- fmap (\v -> 2.5 + 2 * v) rnd
      n <- fmap (4 +) (rndInt 2)
      objs <- mapM (\i -> do
        fy <- fmap (\v -> hz + 0.07 + (0.86 - hz) * v) rnd
        let nr = (fy - hz) / (1 - hz)
        fx <- fmap (\v -> 0.1 + (0.8 * (i2d i + 0.15 + 0.7 * v)) / i2d n) rnd
        r <- fmap (\v -> (0.08 + 0.06 * v) * (0.75 + 0.6 * nr)) rnd
        hu <- rnd
        sa <- rnd
        li <- rnd
        pure (Obj (at' [0, 1, 2, 0, 1] i 0) fx fy r (hsl2rgb hu (0.5 + 0.35 * sa) (0.42 + 0.18 * li)))) [0 .. n - 1]
      pure (Scene hz lx freq (hsl2rgb wh 0.22 0.22) (hsl2rgb wh 0.25 0.5) (hsl2rgb th 0.35 0.56) (hsl2rgb th 0.4 0.34) (hsl2rgb (th + 0.5) 0.45 0.72)
                  (sortBy (comparing oY) objs))   -- 奥から手前へ描く

rngOf32 :: Word32 -> Rng                      -- Math.imul(seed, 7919) + 17 を 32 ビットで（0 なら 1）
rngOf32 w = Rng (if w == 0 then 1 else w)

makeStill :: Int -> Int -> Int -> Maybe Double -> Img
makeStill seed w h mt = U.create (do
  out <- UM.new (w * h * 4)
  forM_ [0 .. h - 1] $ \y -> forM_ [0 .. w - 1] $ \x -> do
    let (r, g, b) = stillPixel sc obs aa hh x y
        q = 4 * (y * w + x)
    UM.unsafeWrite out q r
    UM.unsafeWrite out (q + 1) g
    UM.unsafeWrite out (q + 2) b
    UM.unsafeWrite out (q + 3) 255
  pure out)
  where
    sc = stillScene seed
    hh = i2d h
    aa = i2d w / hh
    obs0 = [ o { oX = oX o * aa } | o <- scObjs sc ]
    obs = case mt of
      Nothing -> obs0
      Just t -> let (pre, rest) = break (\o -> oKind o == 0) obs0
                in case rest of
                     (b : more) -> pre ++ b { oX = oX b + 0.28 * aa * sin t } : more
                     [] -> obs0

-- 光は左上の手前から（L）と、ハイライトの向き（H）
lightL, lightH :: (Double, Double, Double)
lightL = let n = hypotJs [-0.5, -0.6, 0.62] in (-0.5 / n, -0.6 / n, 0.62 / n)
lightH = let (lx, ly, lz) = lightL
             n = hypotJs [lx, ly, lz + 1]
         in (lx / n, ly / n, (lz + 1) / n)

stillPixel :: Scene -> [Obj] -> Double -> Double -> Int -> Int -> (Word8, Word8, Word8)
stillPixel sc obs aa hh x y =
  let bx = (i2d x + 0.5) / hh
      by = (i2d y + 0.5) / hh
      hz = scHz sc
      cov d = clampv (d * hh + 0.5) 0 1    -- ふちからの距離 → その画素をおおう割合（ふちをなめらかに）
      (lx, ly, lz) = lightL
      (hx, hy, hz') = lightH
      base
        | by < hz =                         -- 壁：上が暗く、光の当たるところが明るい
            let k = by / hz
                ex = bx - scLx sc * aa
                ey = by - 0.15
                glow = 1 + 0.35 * exp (negate (ex * ex + ey * ey) / 0.09)
                (t0, t1, t2) = scWT sc
                (b0, b1, b2) = scWB sc
            in ((t0 + (b0 - t0) * k) * glow, (t1 + (b1 - t1) * k) * glow, (t2 + (b2 - t2) * k) * glow)
        | otherwise =                       -- 机としまの布（遠くほどしまが細い）と、物の影
            let k = (by - hz) / (1 - hz)
                u = (bx - aa / 2) / (0.3 + 0.9 * k)
                st = clampv (0.5 + 2 * sin (u * 2 * pi * scFreq sc)) 0 1 * 0.4
                (f0, f1, f2) = scTF sc
                (n0, n1, n2) = scTN sc
                (s0, s1, s2) = scSC sc
                c0 = f0 + (n0 - f0) * k
                c1 = f1 + (n1 - f1) * k
                c2 = f2 + (n2 - f2) * k
                d0 = c0 + (s0 - c0) * st
                d1 = c1 + (s1 - c1) * st
                d2 = c2 + (s2 - c2) * st
                sh0 = if by - hz < 0.008 then 0.78 else 1
                sh = foldl' (\s o -> let r = oR o
                                         dx = (bx - oX o - 0.6 * r) / (1.8 * r)
                                         dy = (by - oY o) / (0.42 * r)
                                         dd = dx * dx + dy * dy
                                     in if dd < 1 then let q = 1 - sqrt dd in s * (1 - 0.55 * q * q * (3 - 2 * q)) else s) sh0 obs
            in (d0 * sh, d1 * sh, d2 * sh)
      paint c@(cr, cg, cb) o
        | abs (bx - oX o) > 2.2 * oR o || by > oY o + 0.02 || by < oY o - 3 * oR o = c
        | otherwise =
            let r = oR o
                ox = oX o
                oy = oY o
                (a, m, sp) = case oKind o of
                  0 -> let cx = ox                 -- 玉：ランベルトの陰とハイライト
                           cy = oy - r
                           d = hypotJs [bx - cx, by - cy]
                           a0 = cov (r - d)
                       in if a0 > 0 then
                            let nx = (bx - cx) / r
                                ny = (by - cy) / r
                                nz = sqrt (max 0 (1 - nx * nx - ny * ny))
                            in (a0, 0.2 + 0.8 * max 0 (nx * lx + ny * ly + nz * lz), 0.7 * (max 0 (nx * hx + ny * hy + nz * hz') ** 40))
                          else (a0, 0, 0)
                  1 -> let cx = ox                 -- 花びん：だ円の胴と細い首
                           cy = oy - 1.15 * r
                           rx = 0.8 * r
                           ry = 1.15 * r
                           ex = (bx - cx) / rx
                           ey = (by - cy) / ry
                           e = sqrt (ex * ex + ey * ey)
                           aBody = cov ((1 - e) * rx)
                           nw = 0.3 * r
                           top = oy - 2.75 * r
                           aNeck = if by < cy then cov (min (nw - abs (bx - cx)) (by - top)) else 0
                           a0 = max aBody aNeck
                       in if a0 > 0 then
                            let hw = if aNeck > aBody then nw else rx * sqrt (max 1e-4 (1 - ey * ey))
                                nx = clampv ((bx - cx) / hw) (-1) 1
                                nz = sqrt (1 - nx * nx)
                            in (a0, 0.2 + 0.8 * max 0 (nx * lx + nz * lz * 0.9 - 0.1 * ly), 0.5 * (max 0 (nx * hx + nz * hz') ** 30))
                          else (a0, 0, 0)
                  _ -> let w = 1.6 * r             -- 箱：正面・上・右の面で明るさを変える
                           h = 1.2 * r
                           ddx = 0.45 * r
                           ddy = 0.3 * r
                           x0 = ox - w / 2
                           x1 = ox + w / 2
                           y0 = oy - h
                           y1 = oy
                           aF = cov (min (min (bx - x0) (x1 - bx)) (min (by - y0) (y1 - by)))
                           s1 = (y0 - by) / ddy
                           aT = if s1 >= 0 && s1 <= 1 then cov (min (min (bx - (x0 + s1 * ddx)) (x1 + s1 * ddx - bx)) (min (y0 - by) (by - (y0 - ddy)))) else 0
                           s2 = (bx - x1) / ddx
                           aS = if s2 >= 0 && s2 <= 1 then cov (min (min (by - (y0 - s2 * ddy)) (y1 - s2 * ddy - by)) (min (bx - x1) (x1 + ddx - bx))) else 0
                       in if aF > 0 then (aF, 0.78, 0) else if aT > 0 then (aT, 1.12, 0.05) else if aS > 0 then (aS, 0.45, 0) else (0, 0, 0)
                (l0, l1, l2) = oCol o
            in if a > 0 then (cr + (l0 * m + sp - cr) * a, cg + (l1 * m + sp - cg) * a, cb + (l2 * m + sp - cb) * a) else c
      (fr, fg, fb) = foldl' paint base obs
      vx = bx / aa - 0.5
      vy = by - 0.5
      vig = 1 - 0.28 * (vx * vx + vy * vy)
      q v = fromIntegral (jsRound (clampv (v * vig) 0 1 * 255)) :: Word8
  in (q fr, q fg, q fb)

hashBytes :: U.Vector Word8 -> Word32           -- 数の並びの指紋（FNV-1a、32 ビットの整数）。同じ並びなら同じ数
hashBytes = U.foldl' (\h v -> (h `xor` fromIntegral v) * 16777619) 2166136261

lumOf :: Double -> Double -> Double -> Double   -- 明るさ 0〜1
lumOf r g b = (0.2126 * r + 0.7152 * g + 0.0722 * b) / 255

lumAt :: Img -> Int -> Double                   -- 画素 i の明るさ
lumAt px i = lumOf (byteD px (4 * i)) (byteD px (4 * i + 1)) (byteD px (4 * i + 2))

byteD :: U.Vector Word8 -> Int -> Double
byteD v k = fromIntegral (U.unsafeIndex v k)

byteI :: U.Vector Word8 -> Int -> Int
byteI v k = fromIntegral (U.unsafeIndex v k)

lumArray :: Img -> Int -> Int -> U.Vector Float   -- 明るさの並び（p5.js 版の Float32Array）
lumArray px w h = U.generate (w * h) (\i -> realToFrac (lumAt px i))

hueOf :: Double -> Double -> Double -> Double   -- 色相 0〜1（灰色は 0）
hueOf r g b =
  let mx = max r (max g b)
      mn = min r (min g b)
      d = mx - mn
      h | mx == r = fmodD ((g - b) / d) 6
        | mx == g = (b - r) / d + 2
        | otherwise = (r - g) / d + 4
  in if d == 0 then 0 else fmodD (fmodD (h / 6) 1 + 1) 1

fmodD :: Double -> Double -> Double            -- JavaScript の a % b（ここで使う小さな数の範囲ではぴったり）
fmodD a b = if abs a < abs b then a else a - b * fromIntegral (truncate (a / b) :: Int)

-- RGBA の色を 1 つの整数に（色の集まりをくらべる）
rgbKey :: Img -> Int -> Int
rgbKey px i = byteI px (4 * i) * 65536 + byteI px (4 * i + 1) * 256 + byteI px (4 * i + 2)

-- RGBA の並びを (r, g, b) のリストから作る
imgFrom :: Int -> (Int -> (Int, Int, Int)) -> Img
imgFrom n f = U.generate (4 * n) (\k -> let (r, g, b) = f (k `div` 4) in fromIntegral (case k `mod` 4 of { 0 -> r; 1 -> g; 2 -> b; _ -> 255 }))

-- Uint8ClampedArray に小数を入れたとき（0〜255 にはさんで、.5 は偶数へ丸める）
u8c :: Double -> Word8
u8c v = if isNaN v then 0 else fromIntegral (max 0 (min 255 (round v :: Int)))

countDistinct :: [Int] -> Int                  -- ちがう値の数（Set の大きさ）
countDistinct xs = length (Data.List.group (Data.List.sort xs))
-- ---- 画像を画面に置く道具（p5.js 版の showRGBA）。左上 (x, y)、大きさ dw × dh に引きのばす
-- 8 万画素より大きい画像は、横長の帯に分けて置く（1 枚の画像は 8 万画素まで）
picRGB :: Int -> Int -> (Int -> Int -> (Word8, Word8, Word8)) -> Float -> Float -> Float -> Float -> Picture
picRGB w h f x y dw dh
  | w <= 0 || h <= 0 = Blank
  | w * h <= 80000 = Translate (x + dw / 2) (y + dh / 2) (Scale (dw / i2f w) (negate (dh / i2f h)) (pixelImage w h 1 f))
  | otherwise =
      -- となりの帯と 1 行ずつ重ねて置く（帯の境目にすき間の線が出ないように。重なった行は次の帯が上から描く）
      let band = max 1 (80000 `div` w - 1)
          sy = dh / i2f h
      in Pictures [ let bh = min band (h - y0)
                        bh1 = if y0 + bh < h then bh + 1 else bh
                    in picRGB w bh1 (\i j -> f i (j + y0)) x (y + i2f y0 * sy) dw (i2f bh1 * sy)
                  | y0 <- [0, band .. h - 1] ]

showRGBA :: Int -> Int -> Img -> Float -> Float -> Float -> Float -> Picture
showRGBA w h px = picRGB w h (\i j -> let q = 4 * (j * w + i) in (U.unsafeIndex px q, U.unsafeIndex px (q + 1), U.unsafeIndex px (q + 2)))

-- RGB の 3 つずつの並び（U.Vector Word8、長さ w × h × 3）を置く
showRGB3 :: Int -> Int -> U.Vector Word8 -> Float -> Float -> Float -> Float -> Picture
showRGB3 w h px = picRGB w h (\i j -> let q = 3 * (j * w + i) in (U.unsafeIndex px q, U.unsafeIndex px (q + 1), U.unsafeIndex px (q + 2)))

-- 細い枠（p5.js 版の frameBox）
frameBox :: Float -> Float -> Float -> Float -> RGB -> Picture
frameBox x y w h c = Color (col c) (frameTL 1 (x - 0.5) (y - 0.5) (w + 1) (h + 1))

-- p5.js 版の note(s, x, y, 色, 大きさ)：左揃え・BASELINE（大きさは 14 より小さくしない）
note :: String -> Float -> Float -> RGB -> Float -> Picture
note = memo

-- 線の折れ線（太さ wt、色 c）
pathW :: Float -> RGB -> [(Float, Float)] -> Picture
pathW wt c pts = Color (col c) (if wt <= 1 then Line pts else thickPath wt pts)

d2f :: Double -> Float
d2f = f2
-- ---- カメラ（C で 自作の画像 ⇔ カメラ）。許可がない・カメラがないときは、自作の画像のまま
-- Cam = 開いたカメラ（はじめて C を押したときに開く）と、使うかどうか
data Cam = Cam { camDev :: !(Maybe Camera), camWant :: !Bool }

camNone :: Cam
camNone = Cam Nothing False

-- C を押したとき：使う ⇔ 使わない。はじめて使うときに w × h でカメラを開く
camToggle :: Int -> Int -> Cam -> IO Cam
camToggle w h c
  | camWant c = pure c { camWant = False }
  | otherwise = case camDev c of
      Just _ -> pure c { camWant = True }
      Nothing -> do
        d <- startCamera w h
        pure (Cam (Just d) True)

-- 今のカメラの 1 枚（RGBA、鏡のように左右反転ずみ）。使わない・まだ映像が来ていないときは Nothing
camGrab :: Cam -> IO (Maybe Img)
camGrab c = case camDev c of
  Just d | camWant c -> do
    live <- camLive d
    if not live then pure Nothing else do
      f <- cameraFrame d
      let (w, h) = cameraSize d
          n = w * h
      pure (if B.length f < 3 * n then Nothing
            else Just (U.generate (4 * n) (\k -> let (i, ch) = k `divMod` 4 in if ch == 3 then 255 else BU.unsafeIndex f (3 * i + ch))))
  _ -> pure Nothing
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

-- p5.js 版の memo(s, x, y, 色, 大きさ)：左揃え・BASELINE（大きさは 14 より小さくしない）
memo :: String -> Float -> Float -> RGB -> Float -> Picture
memo s x y c sz = say s x y (max 14 sz) (col c)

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
drawSelfTest env rs = drawSelfTestAt (envW env - 210) (envH env - 14) rs

drawSelfTestAt :: Float -> Float -> [(String, Bool)] -> Picture
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col grn else col coral)
