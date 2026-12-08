-- ============================================
-- 84-13 印刷する大きさ ─ 画面の絵は「画素の数」でできている。印刷では 1 インチ（25.4 mm）に何画素ならべるか（dpi）で、紙の上の大きさが決まる。
-- 画素の数 = 紙の長さ（mm）÷ 25.4 × dpi。同じ絵を 4 倍の大きさで描き直すと、拡大してもなめらか。
-- そのとき線の太さも 4 倍にしないと、紙の上で線だけ細くなってしまう（W で切りかえてくらべる）
-- 操作：← → 紙の大きさ / ↑↓ dpi / W 線の太さを合わせる ⇔ そのまま / マウス 拡大する場所 / N 新しい絵 / S 4 倍の絵を保存
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl', isPrefixOf, sortBy)
import Data.Ord (comparing)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32, Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import Data.IORef (IORef, newIORef, atomicModifyIORef')
import System.IO.Unsafe (unsafePerformIO)
import qualified Data.ByteString as B
import qualified Data.ByteString.Internal as BI
import Foreign.Storable (pokeByteOff)
import Graphics.Gloss.Data.Bitmap (BitmapData)
import Art.Runtime (rememberBitmap)

aw13, ah13 :: Int
aw13 = 400                                    -- ★ 画面の絵の大きさ
ah13 = 300

k13 :: Double
k13 = 4                                       -- ★ 描き直す倍率

papers13 :: [(String, Double, Double)]
papers13 = [("A6", 105, 148), ("A5", 148, 210), ("A4", 210, 297), ("A3", 297, 420)]   -- ★ 紙（mm）

dpis13 :: [Int]
dpis13 = [72, 150, 300, 600]                  -- ★ dpi の候補

-- 絵の部品（1 倍の座標）：線（太さ、色）と輪（中心、直径、太さ、色）
data Mark = MLine !V2 !V2 !Double !RGB | MRing !V2 !Double !Double !RGB

data World = World
  { wPap, wDpi :: !Int
  , wMatch :: !Bool
  , wSeed  :: !Int
  , wMarks :: [Mark]
  , wSmall :: Picture                         -- 画面の絵（1 倍）
  , wZx, wZy :: !Double
  , wCropK :: (Int, Int)                      -- 左の拡大を作った場所（変わったときだけ作り直す）
  , wCrop  :: Picture
  , wTest  :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "84-13 Print resolution" world0)
  { skBack  = col paperc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \env _ w -> pure (step env w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = cropUpd (redraw13 (World 2 2 True 13 [] Blank 0.5 0.5 (-1, -1) Blank []))

pxFor :: Double -> Int -> Int                 -- 紙の長さ → 画素の数
pxFor mm dpi = jsRound (mm / 25.4 * i2d dpi)

mmFor :: Double -> Int -> Double              -- 画素の数 → 紙の長さ
mmFor px dpi = px / i2d dpi * 25.4

-- 同じ絵の部品（座標は 1 倍。k 倍で描くときは座標をすべて k 倍、線の太さは「合わせる」なら k 倍）
artMarks :: Int -> [Mark]
artMarks sd =
  [ MRing (140, 150) (30 + i2d i * 22) 1 (17, 120, 120) | i <- [0 .. 8 :: Int] ]
  ++ withSeed sd (replicateR 40 (do
       a <- fmap (* (2 * pi)) rnd
       r <- fmap (\u -> 60 + u * 80) rnd
       pure (MLine (290, 120) (290 + r * cos a, 120 + r * sin a) 0.6 (171, 50, 118))))
  ++ [MLine (20, 270) (380, 270) 2 (27, 26, 31)]

-- 部品を描く。(ox, oy) = 左上、z = 拡大率、wk = 線の太さの倍率、box で切り取る
drawMarks :: (Float, Float, Float, Float) -> Float -> Float -> Double -> Double -> [Mark] -> Picture
drawMarks box ox oy z wk ms = Pictures (map one ms)
  where
    pt (x, y) = (ox + f2 (x * z), oy + f2 (y * z))
    one (MLine a b wd c) = Color (col c) (clipLineW box (f2 (wd * wk)) (pt a) (pt b))
    one (MRing (cx, cy) d wd c) = Color (col c) (clipPathW box (f2 (wd * wk)) [ pt (cx + d / 2 * cos t, cy + d / 2 * sin t) | k <- [0 .. 96 :: Int], let t = 2 * pi * i2d k / 96 ])

-- 1 倍の絵の一部（左上 (x0, y0)、cw × ch 画素）を、画素ごとに「線がどれだけかかるか」でぬる（なめらかにぬった 1 倍の絵）
rasterCrop :: [Mark] -> Int -> Int -> Int -> Int -> U.Vector Word8
rasterCrop ms x0 y0 cw ch =
  U.fromList (concat [ let (r, g, b) = px (i2d (x0 + i) + 0.5) (i2d (y0 + j) + 0.5) in [w8 r, w8 g, w8 b] | j <- [0 .. ch - 1], i <- [0 .. cw - 1] ])
  where
    px x y = foldl' (\(r, g, b) m ->
               let (d, wd, (cr, cg, cb)) = case m of
                     MLine a q wd' c -> (segDist x y a q, wd', c)
                     MRing (cx, cy) dm wd' c -> (abs (hypot (x - cx) (y - cy) - dm / 2), wd', c)
                   a = clampv (wd / 2 + 0.5 - d) 0 1
                   mix p q = p + (realToFrac q - p) * a
               in (mix r cr, mix g cg, mix b cb)) (249, 245, 236) ms
    segDist px' py' (x1, y1) (x2, y2) =
      let dx = x2 - x1
          dy = y2 - y1
          l2 = dx * dx + dy * dy
          t = if l2 > 0 then clampv (((px' - x1) * dx + (py' - y1) * dy) / l2) 0 1 else 0
      in hypot (px' - x1 - t * dx) (py' - y1 - t * dy)

-- 倍率 k の画素の入れもの（幅、高さ、赤緑青の並び）
newCanvas :: Int -> (Int, Int, U.Vector Word8)
newCanvas k = (aw13 * k, ah13 * k, U.replicate (aw13 * k * ah13 * k * 3) 0)

ax13, ay13 :: Float
ax13 = 30
ay13 = 110

redraw13 :: World -> World
redraw13 w =
  let ms = artMarks (wSeed w)
      box = (ax13, ay13, ax13 + i2f aw13, ay13 + i2f ah13)
  in w { wMarks = ms, wCropK = (-1, -1)
       , wSmall = Pictures [ Color (makeColorI 249 245 236 255) (rectTL ax13 ay13 (i2f aw13) (i2f ah13))
                           , drawMarks box ax13 ay13 1 1 ms
                           , say (artLabel (wSeed w) 1) (ax13 + 20) (ay13 + 292) 14 (makeColorI 27 26 31 255) ] }

artLabel :: Int -> Int -> String
artLabel sd k = "seed " ++ show sd ++ "  " ++ show (aw13 * k) ++ " x " ++ show (ah13 * k)

-- 4 倍の絵（保存用）
largePic :: World -> Picture
largePic w =
  let k = k13
      kw = f2 (i2d aw13 * k)
      kh = f2 (i2d ah13 * k)
  in Pictures [ Color (makeColorI 249 245 236 255) (rectTL 0 0 kw kh)
              , drawMarks (0, 0, kw, kh) 0 0 k (if wMatch w then k else 1) (wMarks w)
              , say (artLabel (wSeed w) (round k)) (f2 (20 * k)) (f2 (290 * k)) (f2 (9 * k)) (makeColorI 27 26 31 255) ]

step :: Env -> World -> World
step env w =
  let (mx, my) = mouseP env
  in cropUpd (if mx > ax13 && mx < ax13 + i2f aw13 && my > ay13 && my < ay13 + i2f ah13
                then w { wZx = realToFrac ((mx - ax13) / i2f aw13), wZy = realToFrac ((my - ay13) / i2f ah13) } else w)

-- 拡大する場所（1 倍の絵の上の左上と、その整数の画素）
cropAt :: World -> (Double, Double, Int, Int)
cropAt w = let x0 = jsRound (clampv (wZx w * i2d aw13 - 25) 0 (i2d aw13 - 50))   -- 画素の境目にそろえる（左右の拡大が同じ場所を見るように）
               y0 = jsRound (clampv (wZy w * i2d ah13 - 20) 0 (i2d ah13 - 40))
           in (i2d x0, i2d y0, x0, y0)

cropUpd :: World -> World
cropUpd w = let (_, _, x0, y0) = cropAt w
            in if (x0, y0) == wCropK w then w
               else w { wCropK = (x0, y0), wCrop = imageVec ax13 (ay13 + i2f ah13 + 50) 300 240 50 40 (rasterCrop (wMarks w) x0 y0 50 40) }

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (SpecialKey KeyRight) Down _ _ -> pure w { wPap = min (length papers13 - 1) (wPap w + 1) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure w { wPap = max 0 (wPap w - 1) }
  EventKey (SpecialKey KeyUp) Down _ _ -> pure w { wDpi = min (length dpis13 - 1) (wDpi w + 1) }
  EventKey (SpecialKey KeyDown) Down _ _ -> pure w { wDpi = max 0 (wDpi w - 1) }
  EventKey (Char c) Down _ _
    | c `elem` "wW" -> pure (cropUpd (redraw13 w { wMatch = not (wMatch w) }))
    | c `elem` "nN" -> pure (cropUpd (redraw13 w { wSeed = wSeed w + 1 }))
    | c `elem` "sS" -> do { let e = env { envW = f2 (i2d aw13 * k13), envH = f2 (i2d ah13 * k13) } in saveSvg ("print_" ++ show (wSeed w)) e (view e [largePic w]); pure w }
  _ -> pure w

draw :: Env -> World -> Picture
draw env w = view env
  [ paperBoard env
  , hudTitle env "Print size: pixels = paper length / 25.4 x dpi"
      "Left/Right: paper size   Up/Down: dpi   W: scale line width or not   mouse: where to zoom   N: new drawing   S: save the 4x drawing"
  , wSmall w
  , Color (col linec) (frameTL 1 ax13 ay13 (i2f aw13) (i2f ah13))
  , Color (col mag) (frameTL 1.5 (ax13 + f2 sx) (ay13 + f2 sy) (f2 cw) (f2 ch))
  , note ("screen drawing (" ++ show aw13 ++ " x " ++ show ah13 ++ " px)") ax13 (ay13 + i2f ah13 + 22) ink 14
  -- 拡大のくらべっこ：1 倍の絵を 6 倍に引きのばす ⇔ 4 倍で描き直した絵を 1.5 倍に
  , wCrop w
  , Color (makeColorI 249 245 236 255) (rectTL (ax13 + zw + 20) zy zw zh)
  , drawMarks (ax13 + zw + 20, zy, ax13 + 2 * zw + 20, zy + zh) (ax13 + zw + 20 - f2 (sx * z)) (zy - f2 (sy * z)) z (if wMatch w then k13 * 1.5 else 1.5) (wMarks w)
  , maskAround (ax13 + zw + 20) zy zw zh      -- 太い線のはみ出しを紙の色でかくす
  , Color (col linec) (Pictures [frameTL 1 ax13 zy zw zh, frameTL 1 (ax13 + zw + 20) zy zw zh])
  , note "1x stretched (jagged)" ax13 (zy + zh + 20) rust 14
  , note ("redrawn at 4x (" ++ (if wMatch w then "lines 4x wider" else "same width -> too thin") ++ ")") (ax13 + zw + 20) (zy + zh + 20) (if wMatch w then teal else rust) 14
  -- 右：紙と dpi の表
  , panelBox rx ay13 560 260
  , note (pn ++ " (" ++ jsNum pw ++ " x " ++ jsNum ph ++ " mm) at " ++ show dpi ++ " dpi needs") (rx + 18) (ay13 + 34) ink 16
  , note (show wpx ++ " x " ++ show hpx ++ " px") (rx + 18) (ay13 + 80) teal 32
  , note ("= " ++ jsNum pw ++ " / 25.4 x " ++ show dpi ++ ",  " ++ jsNum ph ++ " / 25.4 x " ++ show dpi ++ " (rounded)") (rx + 18) (ay13 + 108) dimc 14
  , note ("image data ~ " ++ fmtN (i2d (wpx * hpx * 4) / 1048576) 1 ++ " MB (4 bytes per pixel: RGB + alpha)") (rx + 18) (ay13 + 138) ink 14
  , note ("The screen's " ++ show aw13 ++ " px printed as is: only " ++ fmtN (mmFor (i2d aw13) dpi) 1 ++ " mm wide") (rx + 18) (ay13 + 168) ink 14
  , note ("At 4x (" ++ show (aw13 * 4) ++ " px): " ++ fmtN (mmFor (i2d aw13 * k13) dpi) 1 ++ " mm wide") (rx + 18) (ay13 + 194) ink 14
  , note "Photos and posters: 300 dpi; large prints seen from afar: ~150 dpi" (rx + 18) (ay13 + 232) dimc 14
  -- 線の太さの図：1 画素の線は、紙の上で何 mm？
  , panelBox rx ly 560 220
  , note "Width of a 1-pixel line on paper (mm)" (rx + 18) (ly + 30) ink 15
  , Pictures [ Pictures [ note (show d ++ " dpi") (rx + 18) (y + 5) (if k == wDpi w then ink else dimc) 14
                        , Color (col (if k == wDpi w then mag else dimc)) (rectTL (rx + 110) (y - 8) (f2 (mm / 0.4 * 300)) 14)
                        , note (fmtN mm 3 ++ " mm") (rx + 120 + f2 (mm / 0.4 * 300)) (y + 5) dimc 14 ]
             | (k, d) <- zip [0 :: Int ..] dpis13, let mm = mmFor 1 d, let y = ly + 62 + i2f k * 36 ]
  , note "Higher dpi makes the same line thinner: scale the width with the pixels" (rx + 18) (ly + 206) dimc 14
  , note ("S saves " ++ show (aw13 * 4) ++ " x " ++ show (ah13 * 4) ++ " (" ++ fmtN (mmFor (i2d aw13 * k13) 300) 0 ++ " mm wide at 300 dpi)") rx 760 dimc 14
  , drawSelfTest env (wTest w) ]
  where
    cw = 50 :: Double
    ch = 40 :: Double
    (sx, sy, _, _) = cropAt w
    zy = ay13 + i2f ah13 + 50
    zw = 300
    zh = 240
    z = 6
    rx = 680
    ly = ay13 + 300
    (pn, pw, ph) = at' papers13 (wPap w) ("A4", 210, 297)
    dpi = at' dpis13 (wDpi w) 300
    wpx = pxFor pw dpi
    hpx = pxFor ph dpi

-- 長方形のまわり（幅 10）を紙の色でぬる
maskAround :: Float -> Float -> Float -> Float -> Picture
maskAround x y w h = Color (col paperc) (Pictures [rectTL (x - 10) (y - 10) (w + 20) 10, rectTL (x - 10) (y + h) (w + 20) 10, rectTL (x - 10) y 10 h, rectTL (x + w) y 10 h])

-- ---------- やってみよう ----------
-- 1. A4 を 300 dpi で印刷するには何画素いる？ 自分の画面は何画素？
-- 2. W で線の太さを「そのまま」にすると、右の拡大で線はどう見える？ 紙ではどうなる？
-- 3. ★ k13 を 8 にすると、保存される絵の大きさは？ データ量は何倍？
-- 4. 自分の作品を、ポスター（A3、150 dpi）で印刷するには、何倍で描き直せばよい？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let rt = and [ abs (mmFor (i2d (pxFor mm d)) d - mm) <= 25.4 / i2d d / 2 + 1e-9 | d <- dpis13, mmI <- [10, 17 .. 420 :: Int], let mm = i2d mmI ]
      (gw, gh, gv) = newCanvas 2
      w1 = 2
      k = 4
      prop = and [ abs (pxFor mm (2 * d) - 2 * pxFor mm d) <= 1 | mm <- [20, 30 .. 420], d <- [72, 150, 300] ]
  in [ ("A4（210 × 297 mm）を 300 dpi → 2480 × 3508 画素", pxFor 210 300 == 2480 && pxFor 297 300 == 3508)
     , ("1 インチ = 25.4 mm：300 dpi で 300 画素 = 25.4 mm、72 dpi で 1 画素 ≈ 0.3528 mm", near (mmFor 300 300) 25.4 1e-12 && near (mmFor 1 72) 0.3527777777777778 1e-12)
     , ("mm → 画素（四捨五入）→ mm の往復のずれは半画素ぶん以内", rt)
     , ("2 倍の createGraphics は、幅も高さもちょうど 2 倍の画素（" ++ show gw ++ " × " ++ show gh ++ "）", gw == 2 * aw13 && gh == 2 * ah13 && U.length gv == gw * gh * 3)
     , ("線の太さを k 倍にすると、紙の上の太さ（k 倍の dpi で印刷）は同じ", near (mmFor w1 75) (mmFor (w1 * i2d k) (75 * k)) 1e-12 && not (near (mmFor w1 75) (mmFor w1 (75 * k)) 1e-6))
     , ("画素の数は dpi に比例：dpi を 2 倍にすると、画素も 2 倍（四捨五入で ±1）", prop) ]

-- ==================================================
-- ここから下は「画材の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（画材店：生成りの紙に墨の文字。差し色は OKLCH で同じ明るさ L = 0.52 にそろえた青緑と赤紫）
type RGB = (Float, Float, Float)              -- 画面の色（0〜255）

paperc, ink, teal, mag, ochre, rust, leaf, dimc, panelc, linec :: RGB
paperc = (249, 245, 236)                      -- 背景（生成りの紙）
ink = (27, 26, 31)                            -- 文字（墨）
teal = (17, 120, 120)                         -- 差し色（どちらも OKLab の L = 0.52）
mag = (171, 50, 118)
ochre = (227, 173, 75)
rust = (185, 72, 52)
leaf = (65, 134, 70)
dimc = (104, 97, 87)
panelc = (255, 252, 246)
linec = (214, 206, 190)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- sRGB（0〜1）の色をそのまま画面の色に
colD :: C3 -> Color
colD c = let (r, g, b) = to255 c in makeColorI r g b 255

-- 0〜255 の小数を画素の 1 バイトに
w8 :: Double -> Word8
w8 v = if isNaN v then 0 else fromIntegral (max 0 (min 255 (round v :: Int)))

type Seg = (Double, Double, Double, Double)   -- 線分 (x0, y0, x1, y1)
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

hypot :: Double -> Double -> Double          -- Math.hypot(a, b) と同じ計算（2 つのとき）
hypot a b
  | isInfinite a || isInfinite b = 1 / 0
  | isNaN a || isNaN b = 0 / 0
  | m == 0 = 0
  | otherwise = let p = x / m
                    q = y / m
                    s1 = p * p
                    c1 = s1 - p * p
                    su = q * q - c1
                    s2 = s1 + su
                in sqrt s2 * m
  where x = abs a
        y = abs b
        m = max x y

foldlM' :: Monad m => (b -> a -> m b) -> b -> [a] -> m b
foldlM' f = go
  where go !acc [] = pure acc
        go !acc (x : xs) = f acc x >>= \a -> go a xs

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

-- ---- 色の計算。sRGB の値は 0〜1。sRGB の「ガンマ」をはずす → 線形の光の量 → OKLab（人の目の感じ方にそろえた色空間）→ OKLCH（明るさ・鮮やかさ・色相）
type C3 = (Double, Double, Double)            -- 色（sRGB・線形・OKLab・OKLCH のどれか）

srgbToLin :: Double -> Double                 -- sRGB の決まった式
srgbToLin c = if c <= 0.04045 then c / 12.92 else ((c + 0.055) / 1.055) ** 2.4

linToSrgb :: Double -> Double
linToSrgb c = if c <= 0.0031308 then 12.92 * c else 1.055 * c ** (1 / 2.4) - 0.055

-- オットソンの式（OKLab、2020）。上の 2 つは公開された行列そのまま。下の 2 つ（逆向き）は上の行列の逆行列を倍精度で計算した値
data M3 = M3 !Double !Double !Double !Double !Double !Double !Double !Double !Double

okM1, okM2, okM2I, okM1I :: M3
okM1 = M3 0.4122214708 0.5363325363 0.0514459929 0.2119034982 0.6806995451 0.1073969566 0.0883024619 0.2817188376 0.6299787005
okM2 = M3 0.2104542553 0.7936177850 (-0.0040720468) 1.9779984951 (-2.4285922050) 0.4505937099 0.0259040371 0.7827717662 (-0.8086757660)
okM2I = M3 0.9999999984505196 0.39633779217376774 0.2158037580607588 1.0000000088817607 (-0.10556134232365633) (-0.0638541747717059) 1.0000000546724108 (-0.08948418209496574) (-1.2914855378640917)
okM1I = M3 4.076741661347994 (-3.3077115904081933) 0.23096992872942793 (-1.2684380040921763) 2.6097574006633715 (-0.3413193963102196) (-0.004196086541837079) (-0.7034186144594495) 1.7076147009309446

mul3 :: M3 -> C3 -> C3
mul3 (M3 a b c d e f g h i) (x, y, z) = (a * x + b * y + c * z, d * x + e * y + f * z, g * x + h * y + i * z)

-- 3 乗根（マイナスもそのまま。C の数学ライブラリの cbrt）
foreign import ccall unsafe "math.h cbrt" cbrt :: Double -> Double

linToOklab :: C3 -> C3
linToOklab c = let (p, q, r) = mul3 okM1 c in mul3 okM2 (cbrt p, cbrt q, cbrt r)

oklabToLin :: C3 -> C3
oklabToLin c = let (p, q, r) = mul3 okM2I c in mul3 okM1I (p * p * p, q * q * q, r * r * r)

rgbToOklab :: C3 -> C3
rgbToOklab (r, g, b) = linToOklab (srgbToLin r, srgbToLin g, srgbToLin b)

oklabToRgb :: C3 -> C3                        -- はみ出しはそのまま（0 未満・1 超もありうる）
oklabToRgb c = let (r, g, b) = oklabToLin c in (linToSrgb r, linToSrgb g, linToSrgb b)

labToLch :: C3 -> C3
labToLch (l, a, b) = let h = atan2 b a * 180 / pi in (l, hypot a b, if h < 0 then h + 360 else h)

lchToLab :: C3 -> C3
lchToLab (l, c, h) = let r = h * pi / 180 in (l, c * cos r, c * sin r)

inGamutE :: Double -> C3 -> Bool
inGamutE e (r, g, b) = all (\v -> v >= negate e && v <= 1 + e) [r, g, b]

inGamut :: C3 -> Bool
inGamut = inGamutE 1e-9

-- 表示できない色は、明るさ L と色相 h を保ったまま鮮やかさ C だけを減らす（二分法）
clipChroma :: C3 -> C3
clipChroma (l0, c0, h) =
  let l = clampv l0 0 1
      ok m = inGamut (oklabToRgb (lchToLab (l, m, h)))
      bisect :: Int -> Double -> Double -> Double
      bisect k lo hi = if k >= 40 then lo else let m = (lo + hi) / 2 in if ok m then bisect (k + 1) m hi else bisect (k + 1) lo m
  in if ok c0 then (l, c0, h) else (l, bisect 0 0 c0, h)

mapC3 :: (Double -> Double) -> C3 -> C3
mapC3 f (a, b, c) = (f a, f b, f c)

lchToRgb :: C3 -> C3
lchToRgb lch = mapC3 (\v -> clampv v 0 1) (oklabToRgb (lchToLab (clipChroma lch)))

to255 :: C3 -> (Int, Int, Int)
to255 (r, g, b) = let f v = jsRound (clampv v 0 1 * 255) in (f r, f g, f b)

hexOf :: C3 -> String
hexOf c = let (r, g, b) = to255 c in '#' : concatMap hex2 [r, g, b]
  where hex2 v = [hexDig (v `div` 16), hexDig (v `mod` 16)]
        hexDig d = "0123456789abcdef" !! max 0 (min 15 d)

relLum :: C3 -> Double                        -- 相対輝度（線形の光の量の重みつき和）
relLum (r, g, b) = 0.2126 * srgbToLin r + 0.7152 * srgbToLin g + 0.0722 * srgbToLin b

contrastRatio :: C3 -> C3 -> Double           -- 1〜21
contrastRatio c1 c2 = let a = relLum c1
                          b = relLum c2
                      in (max a b + 0.05) / (min a b + 0.05)

-- コサイン・パレット：色 = A + B·cos(2π(C·t + D))（各成分ごと、0〜1 に切る）
cosPal :: Double -> C3 -> C3 -> C3 -> C3 -> C3
cosPal t (a0, a1, a2) (b0, b1, b2) (c0, c1, c2) (d0, d1, d2) =
  let f a b c d = clampv (a + b * cos (2 * pi * (c * t + d))) 0 1
  in (f a0 b0 c0 d0, f a1 b1 c1 d1, f a2 b2 c2 d2)

-- ---- 切り取りの道具（p5.js の clip の代わり：線や多角形を長方形の中だけに切る）
-- 線分を長方形 [x0, x1] × [y0, y1] の中だけに（リャン–バースキー）
clipSegRect :: Float -> Float -> Float -> Float -> (Float, Float) -> (Float, Float) -> Maybe ((Float, Float), (Float, Float))
clipSegRect x0 y0 x1 y1 (ax, ay) (bx, by) =
  let dx = bx - ax
      dy = by - ay
      edges = [(negate dx, ax - x0), (dx, x1 - ax), (negate dy, ay - y0), (dy, y1 - ay)]
      step Nothing _ = Nothing
      step (Just (t0, t1)) (p, q)
        | p == 0 = if q < 0 then Nothing else Just (t0, t1)
        | otherwise = let r = q / p in if p < 0 then (if r > t1 then Nothing else Just (max t0 r, t1)) else (if r < t0 then Nothing else Just (t0, min t1 r))
  in case foldl' step (Just (0, 1)) edges of
       Just (t0, t1) | t1 > t0 -> Just ((ax + t0 * dx, ay + t0 * dy), (ax + t1 * dx, ay + t1 * dy))
       _ -> Nothing

-- 太さ wt の線分を長方形の中だけに
clipLineW :: (Float, Float, Float, Float) -> Float -> (Float, Float) -> (Float, Float) -> Picture
clipLineW (x0, y0, x1, y1) wt a b = maybe Blank (\(p, q) -> lineW wt p q) (clipSegRect x0 y0 x1 y1 a b)

-- 折れ線を長方形の中だけに
clipPathW :: (Float, Float, Float, Float) -> Float -> [(Float, Float)] -> Picture
clipPathW r wt pts = Pictures (zipWith (clipLineW r wt) pts (drop 1 pts))

-- 凸多角形を長方形の中だけに（サザーランド–ホジマン）
clipPolyRect :: (Float, Float, Float, Float) -> [(Float, Float)] -> [(Float, Float)]
clipPolyRect (x0, y0, x1, y1) poly0 = foldl' cut poly0 [(\(x, _) -> x - x0), (\(x, _) -> x1 - x), (\(_, y) -> y - y0), (\(_, y) -> y1 - y)]
  where
    cut ps f = case ps of
      [] -> []
      _ -> concat [ edge p q | (p, q) <- zip ps (drop 1 ps ++ take 1 ps) ]
      where edge p q = let fp = f p
                           fq = f q
                           cross = let t = fp / (fp - fq) in [(fst p + t * (fst q - fst p), snd p + t * (snd q - snd p))]
                       in if fp >= 0 then (if fq >= 0 then [q] else cross) else (if fq >= 0 then cross ++ [q] else [])

clipPoly :: (Float, Float, Float, Float) -> [(Float, Float)] -> Picture
clipPoly r ps = case clipPolyRect r ps of
  qs@(_ : _ : _ : _) -> Polygon qs
  _ -> Blank

-- 円（中心 x y、直径 d）を長方形の中だけに
clipCircle :: (Float, Float, Float, Float) -> Float -> Float -> Float -> Picture
clipCircle r x y d = clipPoly r (circlePts x y (d / 2) 40)

-- 長方形（左上 x y、幅 w、高さ h）を長方形の中だけに
clipRect :: (Float, Float, Float, Float) -> Float -> Float -> Float -> Float -> Picture
clipRect r x y w h = clipPoly r [(x, y), (x + w, y), (x + w, y + h), (x, y + h)]

circlePts :: Float -> Float -> Float -> Int -> [(Float, Float)]
circlePts x y rad n = [ (x + rad * cos a, y + rad * sin a) | k <- [0 .. n - 1], let a = 2 * pi * i2f k / i2f n ]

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

-- arr !! i を x = xOf i に。長いときは間引いて 600 点まで
drawCurveX :: G -> [Double] -> Color -> Float -> (Int -> Double) -> Picture
drawCurveX g arr c sw xOf =
  let n = length arr
      stride = max 1 ((n + 599) `div` 600)
      pts = [ (gX g (xOf i), gY g v) | (i, v) <- zip [0 ..] arr, i `mod` stride == 0, isFin v ]
  in Color c (polyline sw pts)

-- arr !! i を x = i に
drawCurve :: G -> [Double] -> RGB -> Float -> Picture
drawCurve g arr c sw = drawCurveX g arr (col c) sw i2d

-- arr !! i を x = xs !! i に
drawCurveXs :: G -> [Double] -> [Double] -> RGB -> Float -> Picture
drawCurveXs g arr xs c sw = let xv = U.fromList xs in drawCurveX g arr (col c) sw (\i -> outAt xv i)

-- 凡例：items = [(色, 名前, 点線か)]
legend :: Float -> Float -> [(RGB, String, Bool)] -> Picture
legend x y items = Pictures
  [ Pictures [ Color (col c) (if dsh then dashLine 3 x yy (x + 18) yy 4 3 else lineW 3 (x, yy) (x + 18, yy)), sayLM s (x + 26) yy 14 (col ink) ]
  | (k, (c, s, dsh)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]

log10Safe :: Double -> Double
log10Safe v = logBase 10 (maxN 1e-12 v)

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures . map keepPic

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- 背景（生成りの紙）
paperBoard :: Env -> Picture
paperBoard env = Color (col paperc) (rectTL 0 0 (envW env) (envH env))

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


-- 画素の画像（幅 w × 高さ h、f x y = (赤, 緑, 青) 0〜255）を、左上 (x, y)・幅 dw・高さ dh に置く（p5.js の image）
imageTL :: Float -> Float -> Float -> Float -> Int -> Int -> (Int -> Int -> (Word8, Word8, Word8)) -> Picture
imageTL x y dw dh w h f = Translate (x + dw / 2) (y + dh / 2) (Scale (dw / i2f w) (negate dh / i2f h) (keptBitmap w h f))

-- 作っておいて何コマも使う画像のために、画素のバイト列を覚えておく表（SVG 保存で中身を取り出せるように）
keepTable :: IORef [(BitmapData, B.ByteString)]
keepTable = unsafePerformIO (newIORef [])
{-# NOINLINE keepTable #-}

keptBitmap :: Int -> Int -> (Int -> Int -> (Word8, Word8, Word8)) -> Picture
keptBitmap w h f =
  let bs = BI.unsafeCreate (w * h * 4) $ \ptr ->
        let goY y = when (y < h) (goX y 0 >> goY (y + 1))
            goX y x = when (x < w) $ do
              let (a, b, c) = f x y
                  o = (y * w + x) * 4
              pokeByteOff ptr o a >> pokeByteOff ptr (o + 1) b >> pokeByteOff ptr (o + 2) c >> pokeByteOff ptr (o + 3) (255 :: Word8)
              goX y (x + 1)
        in goY 0
      bd = bitmapDataOfByteString w h (BitmapFormat TopToBottom PxRGBA) bs False
      k = keepBitmap bd bs
  in bs `seq` k `seq` Bitmap k                -- この絵を使うときには、中身がもう覚えられているように

keepBitmap :: BitmapData -> B.ByteString -> BitmapData
keepBitmap bd bs = unsafePerformIO (atomicModifyIORef' keepTable (\m -> (take 400 ((bd, bs) : m), rememberBitmap bd bs)))
{-# NOINLINE keepBitmap #-}

-- 覚えておいた画像を、このコマでも使うと知らせる（SVG 保存のときに中身が見つかるように）
touchBitmap :: BitmapData -> BitmapData
touchBitmap bd = unsafePerformIO (atomicModifyIORef' keepTable (\m -> case lookup bd m of
  Just bs -> ((bd, bs) : take 399 (filter ((/= bd) . fst) m), rememberBitmap bd bs)
  Nothing -> (m, bd)))
{-# NOINLINE touchBitmap #-}

keepPic :: Picture -> Picture
keepPic p = case p of
  Bitmap bd -> let t = touchBitmap bd in t `seq` Bitmap t
  Translate a b q -> Translate a b (keepPic q)
  Scale a b q -> Scale a b (keepPic q)
  Rotate a q -> Rotate a (keepPic q)
  Color c q -> Color c (keepPic q)
  Pictures qs -> Pictures (map keepPic qs)
  _ -> p

-- 画素の列（1 画素 = 赤緑青の 3 バイト、左上から順）の画像
imageVec :: Float -> Float -> Float -> Float -> Int -> Int -> U.Vector Word8 -> Picture
imageVec x y dw dh w h v = imageTL x y dw dh w h (\i j -> let q = 3 * (j * w + i) in (U.unsafeIndex v q, U.unsafeIndex v (q + 1), U.unsafeIndex v (q + 2)))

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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col teal else col rust)
