{-# OPTIONS_GHC -O2 #-}
-- ============================================
-- 86-15 カメラで全部試す 📷 ─ このシリーズの効果を、カメラの映像に実時間でかける。数字キーで切りかえ。
-- ① ピクセルソート（01）② 網点（03）③ 文字で描く（04）④ 切り絵（10）⑤ 筆のタッチ（12）。どれも 160 × 100 に小さくした映像の数の並びを、自分のループで計算する。
-- カメラが使えないときは自作の静物で動く。人が写った写真や映像を作品に使うときは、写っている人の許可をもらおう
-- 1〜5 効果 / ← → 効果の強さ / C カメラ ⇔ 自作の画像 / F 止める（1 枚にする）/ S 保存（SVG）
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
fw = 160                                      -- ★ 計算する映像の大きさ
fh = 100

vw, vh :: Int
vw = 800                                      -- 画面に表示する大きさ
vh = 500

hw, hh :: Int
hw = 400                                      -- 網点と筆のタッチを描く紙の大きさ（画面には 2 倍で表示）
hh = 250

names :: [String]
names = ["", "Pixel sort", "Halftone", "Text art", "Paper cutout", "Brush strokes"]

-- ★ ← → で選ぶ強さ（効果ごとに 4 段）
sortLv :: [(Double, Double)]
sortLv = [(0.5, 0.9), (0.35, 0.9), (0.2, 0.95), (0.05, 1)]

dotLv, txtLv, colLv, brushLv :: [Double]
dotLv = [16, 12, 9, 7]                        -- 網点の間隔（画面の画素）
txtLv = [16, 12, 10, 8]                       -- 文字の大きさ
colLv = [3, 4, 6, 10]                         -- 切り絵の色の数
brushLv = [28, 20, 14, 10]                    -- 筆の太さ

rampChars :: [Char]
rampChars = " .:-=+*#%@"                      -- ★ 文字で描くときの 10 文字

data World = World
  { wFx     :: !Int
  , wLv     :: [Int]                          -- 効果ごとの強さ
  , wStill  :: !Img
  , wFrame  :: !Img
  , wFrozen :: !Bool
  , wLive   :: !Bool
  , wPal    :: Pal                            -- 切り絵の色
  , wFresh  :: !Bool                          -- 効果を計算し直す
  , wFxPic  :: Picture                        -- 効果をかけた絵
  , wSrcPic :: Picture                        -- 元の映像
  , wCam    :: !Cam
  , wTest   :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "86-15 Webcam effects" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      none <- camGrab camNone                 -- カメラを入れる前に取りこんでみる
      let tests = selfTest ++ [("カメラを入れる前は、カメラの画像は「なし」（自作の画像を使う）", maybe True (const False) none)]
      printSelfTest tests
      cam <- camToggle fw fh camNone          -- はじめはカメラ（使えなければ自作の画像）
      pure (refresh 0 world0 { wTest = tests, wCam = cam })
  , skStep  = step
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = let st = makeStill 26 fw fh Nothing
         in World 1 [0, 1, 1, 1, 2, 1] st st False False [] True Blank Blank camNone []

lvOf :: World -> Int
lvOf w = at' (wLv w) (wFx w) 0

effectSort :: Img -> (Double, Double) -> Img
effectSort px (lo, hi) = fst (pixelSort px fw fh lo hi False False False)

-- 網点：3 版（シアン 15°・マゼンタ 75°・イエロー 0°）を紙にかけ算で重ねる。紙は画面の半分の大きさなので、点の間隔も半分
effectHalftone :: Img -> Double -> U.Vector Word8
effectHalftone px s =
  let k = i2d hw / i2d vw
      at c x y = 1 - byteD px (4 * (min (fh - 1) (floorI (y / i2d hh * i2d fh)) * fw + min (fw - 1) (floorI (x / i2d hw * i2d fw))) + c) / 255
      plates = [ (halftoneDots (at c) 0 0 (i2d hw) (i2d hh) (s * k) (ang * pi / 180), ink')
               | (c, (ang, ink')) <- zip [0 ..] [(15, (0, 174, 239)), (75, (236, 0, 140)), (0, (255, 242, 0))] ]
  in printDots hw hh (250, 246, 238) plates

-- 文字で描く：明るさの順に並べた 10 文字から 1 文字ずつ選ぶ（画面の大きさ 800 × 500 で）
effectAscii :: Img -> Double -> U.Vector Word8
effectAscii px sz =
  let ramp = rampOf rampChars sz
      cw = glyphAdvance (glyphOf 'M') sz
      ch = i2d (ceiling (sz * 1.15) :: Int)
      cols = floorI (i2d vw / cw)
      rows = floorI (i2d vh / ch)
      chars = U.fromList (map fst ramp)
      n = length ramp
      chAt i j = let q = (floorI ((i2d j + 0.5) * i2d fh / i2d rows)) * fw + floorI ((i2d i + 0.5) * i2d fw / i2d cols)
                 in chars U.! rampIndex (lumAt px q) n
      pics = [ (c, glyphPix c sz) | (c, _) <- ramp ]
  in renderGlyphGrid vw vh (26, 23, 22) cw ch cols rows pics chAt (\_ _ -> (240, 234, 226))

-- 切り絵：k 色にして、右と下のとなりと色がちがう所を暗く
effectCutout :: Img -> Pal -> Img
effectCutout px pal =
  let pv = U.fromList pal
      lab = U.generate (fw * fh) (\i -> nearestPalV pv (byteD px (4 * i)) (byteD px (4 * i + 1)) (byteD px (4 * i + 2)))
  in imgFrom (fw * fh) (\i -> let x = i `mod` fw
                                  y = i `div` fw
                                  l = lab U.! i
                                  (r, g, b) = pv U.! l
                                  e = if (x + 1 < fw && lab U.! (i + 1) /= l) || (y + 1 < fh && lab U.! (i + fw) /= l) then 0.25 else 1
                              in (q (r * e), q (g * e), q (b * e)))
  where q v = fromIntegral (u8c v)

-- 筆のタッチ：太さ R の筆を勾配に垂直な向きに並べ、りんかくの所にだけ半分の太さの筆を重ねる（紙は画面の半分の大きさ）
effectPaint :: Img -> Double -> U.Vector Word8
effectPaint px r0 = U.create (do
  let (gx, gy) = sobel (lumArray px fw fh) fw fh
      sc = i2d vw / i2d fw
      k = i2d hw / i2d vw
  buf <- UM.new (3 * hw * hh)
  forM_ [0 .. hw * hh - 1] $ \i -> do { UM.write buf (3 * i) 244; UM.write buf (3 * i + 1) 238; UM.write buf (3 * i + 2) 226 }
  forM_ [(r0, False), (r0 / 2, True)] $ \(rr, only) -> do
    let st = rr / sc
        ns = ceiling ((i2d fh - st / 2) / st) :: Int
        ms = ceiling ((i2d fw - st / 2) / st) :: Int
    forM_ [0 .. ns - 1] $ \jy -> forM_ [0 .. ms - 1] $ \ix -> do
      let y = st / 2 + i2d jy * st
          x = st / 2 + i2d ix * st
          i = floorI y * fw + floorI x
          gxi = realToFrac (gx U.! i) :: Double
          gyi = realToFrac (gy U.! i) :: Double
          m = hypotJs [gxi, gyi]
          dx = if m > 1e-4 then negate gyi / m else 1
          dy = if m > 1e-4 then gxi / m else 0
          c = (byteD px (4 * i), byteD px (4 * i + 1), byteD px (4 * i + 2))
      when (not (only && m < 0.04)) $   -- 小さな筆はりんかくの所だけ
        capsule buf hw hh ((x * sc - dx * rr) * k) ((y * sc - dy * rr) * k) ((x * sc + dx * rr) * k) ((y * sc + dy * rr) * k) (rr * k / 2) c
  pure buf)

-- 両はしの丸い太い線（半径 rad）を RGB の紙に描く。ふちは 1 画素分なめらかに
capsule :: UM.MVector s Word8 -> Int -> Int -> Double -> Double -> Double -> Double -> Double -> (Double, Double, Double) -> ST s ()
capsule mb w h ax ay bx by rad (cr, cg, cb) = rows y0
  where
    lim = (rad + 0.5) * (rad + 0.5)
    ex = bx - ax
    ey = by - ay
    ll = ex * ex + ey * ey
    x0 = max 0 (floor (min ax bx - rad - 1)) :: Int
    x1 = min (w - 1) (ceiling (max ax bx + rad + 1)) :: Int
    y0 = max 0 (floor (min ay by - rad - 1)) :: Int
    y1 = min (h - 1) (ceiling (max ay by + rad + 1)) :: Int
    mix o a c = do
      v <- UM.unsafeRead mb o
      let fv = fromIntegral v :: Double
      UM.unsafeWrite mb o (fromIntegral (round (fv + (c - fv) * a) :: Int))
    px !x !y = do
      let qx = i2d x + 0.5 - ax
          qy = i2d y + 0.5 - ay
          t = if ll > 0 then max 0 (min 1 ((qx * ex + qy * ey) / ll)) else 0
          dx = qx - t * ex
          dy = qy - t * ey
          d2 = dx * dx + dy * dy
      when (d2 < lim) (do
        let a = max 0 (min 1 (rad - sqrt d2 + 0.5))
            o = 3 * (y * w + x)
        mix o a cr >> mix (o + 1) a cg >> mix (o + 2) a cb)
    rows !y = when (y <= y1) (cols x0 y >> rows (y + 1))
    cols !x !y = when (x <= x1) (px x y >> cols (x + 1) y)

-- 効果を計算し直して、絵にしておく（映像か設定が変わったときだけ）
refresh :: Int -> World -> World
refresh frame w =
  let px = wFrame w
      lv = lvOf w
      vx = 40
      vy = 100
      k = floorI (at' colLv lv 4)
      pal = if length (wPal w) /= k || (wLive w && frame `mod` 15 == 0) then fst (medianCut px (fw * fh) k) else wPal w   -- 色選びは 15 コマに 1 回
      pic = case wFx w of
        1 -> showRGBA fw fh (effectSort px (at' sortLv lv (0.35, 0.9))) vx vy (i2f vw) (i2f vh)
        2 -> showRGB3 hw hh (effectHalftone px (at' dotLv lv 12)) vx vy (i2f vw) (i2f vh)
        3 -> showRGB3 vw vh (effectAscii px (at' txtLv lv 12)) vx vy (i2f vw) (i2f vh)
        4 -> showRGBA fw fh (effectCutout px pal) vx vy (i2f vw) (i2f vh)
        _ -> showRGB3 hw hh (effectPaint px (at' brushLv lv 20)) vx vy (i2f vw) (i2f vh)
  in w { wFxPic = pic, wSrcPic = showRGBA fw fh px 880 100 320 200, wFresh = False, wPal = if wFx w == 4 then pal else wPal w }

step :: Env -> Float -> World -> IO World
step env _ w0 = do
  w1 <- if wFrozen w0 then pure w0 else do
    live <- camGrab (wCam w0)
    pure (case live of
            Just px -> w0 { wFrame = px, wLive = True, wFresh = True }
            Nothing -> if wLive w0 then w0 { wFrame = wStill w0, wLive = False, wFresh = True } else w0)
  pure (if wFresh w1 then refresh (envFrame env) w1 else w1)

draw :: Env -> World -> Picture
draw env w = view env
  ([ hudTitle env "Try everything on the camera: this series' effects applied to live video"
       "1 pixel sort   2 halftone   3 text art   4 paper cutout   5 brush strokes   <- -> effect strength   C camera <-> test image   F freeze   S save"
   , wFxPic w
   , frameBox 40 100 (i2f vw) (i2f vh) redc
   , note ((if wLive w then (if wFrozen w then "Camera (frozen frame)" else "Camera") else if wFrozen w then "Test still life (frozen)" else "Test still life (no camera)") ++ "   ->   " ++ show (wFx w) ++ " " ++ at' names (wFx w) "") 40 (100 + i2f vh + 22) ink 15
   , wSrcPic w
   , frameBox rx 100 320 200 linec
   , note ("Source video (" ++ show fw ++ " x " ++ show fh ++ ")") rx 318 dimc 14 ]
   ++ [ note ((if k == wFx w then "> " else "  ") ++ show k ++ "  " ++ at' names k "" ++ " (" ++ at' ["", "01", "03", "04", "10", "12"] k "" ++ ")") rx (350 + i2f k * 26) (if k == wFx w then cyanc else dimc) 15 | k <- [1 .. 5] ]
   ++ [ note ("Strength " ++ show (lv + 1) ++ " / 4: " ++ desc) rx 540 ink 14
      , note "Using photos or video of people in your work?" rx 590 ambr 14
      , note "Ask the people in them for permission first" rx 610 ambr 14
      , drawSelfTest env (wTest w) ])
  where
    rx = 880
    lv = lvOf w
    desc = case wFx w of
      1 -> let (lo, hi) = at' sortLv lv (0, 0) in "sort runs with brightness in [" ++ jsNum lo ++ "," ++ jsNum hi ++ "]"
      2 -> "dots every " ++ jsNum (at' dotLv lv 0) ++ " px, 3 plates at 15, 75, 0 degrees"
      3 -> "letters " ++ jsNum (at' txtLv lv 0) ++ " px, a ramp of 10 characters"
      4 -> "median cut to " ++ jsNum (at' colLv lv 0) ++ " colours, lines at borders"
      _ -> "brushes " ++ jsNum (at' brushLv lv 0) ++ " and " ++ jsNum (at' brushLv lv 0 / 2) ++ ", along the outlines"

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (Char c) Down _ _
    | c >= '1' && c <= '5' -> pure w { wFx = fromEnum c - fromEnum '0', wFresh = True }
    | c == 'c' || c == 'C' -> do
        cam <- camToggle fw fh (wCam w)
        pure (if camWant cam then w { wCam = cam } else w { wCam = cam, wFrame = wStill w, wLive = False, wFresh = True })
    | c == 'f' || c == 'F' -> pure w { wFrozen = not (wFrozen w) }
    | c == 's' || c == 'S' -> saveSvg "webcam_effects" env (draw env w) >> pure w
  EventKey (SpecialKey KeyRight) Down _ _ -> pure w { wLv = modifyAt (wFx w) (\v -> min 3 (v + 1)) (wLv w), wFresh = True }
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure w { wLv = modifyAt (wFx w) (\v -> max 0 (v - 1)) (wLv w), wFresh = True }
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 5 つの効果を順に試そう。動いているとき・止まっているときで、いちばん面白いのはどれ？
-- 2. F で止めてから ← → で強さを変えると、同じ 1 枚でくらべられる
-- 3. 2 つの効果を重ねる（たとえばピクセルソートしてから切り絵）ように書きかえてみよう
-- 4. 自分の作品を S で保存して、元のスケッチ（01・03・04・10・12）と見くらべよう

-- ---- 自己テスト（最後の 1 つ「カメラを入れる前」は skStart で確かめる）
selfTest :: [(String, Bool)]
selfTest =
  let w = 48
      h = 30
      a = makeStill 27 w h Nothing
      (b, sp) = pixelSort a w h 0.2 0.95 False False False
      rowSet px y = Data.List.sort [ rgbKey px (y * w + x) | x <- [0 .. w - 1] ]
      ok1 = sp > 0 && and [ rowSet a y == rowSet b y | y <- [0 .. h - 1] ]
      cov = [ inkCoverage 120 80 v 10 0.3 | v <- [0.2, 0.5, 0.8] ]
      r = rampOf rampChars 14
      idxOf c = Data.List.findIndex ((== c) . fst) r
      okR = fmap fst (headOr' r) == Just ' ' && fmap snd (headOr' r) == Just 0 && maybe False (\i -> maybe False (i <) (idxOf '@')) (idxOf '.')
      (pal, _) = medianCut a (w * h) 6
      d k i = let (p, q, t) = at' pal k (0, 0, 0) in (p - byteD a (4 * i)) ^ (2 :: Int) + (q - byteD a (4 * i + 1)) ^ (2 :: Int) + (t - byteD a (4 * i + 2)) ^ (2 :: Int)
      okN = length pal == 6 && and [ not (d k i < d j i) | i <- [0 .. w * h - 1], let j = nearestPal pal (byteD a (4 * i)) (byteD a (4 * i + 1)) (byteD a (4 * i + 2)), k <- [0 .. 5] ]
      lr = U.generate 60 (\k -> realToFrac (0.07 * i2d (k `mod` 10))) :: U.Vector Float
      (sgx, sgy) = sobel lr 10 6
      ok5 = and [ abs (realToFrac (sgy U.! (y * 10 + x)) :: Double) <= 1e-7 && abs ((realToFrac (sgx U.! (y * 10 + x)) :: Double) - 0.07) <= 1e-6 | y <- [0 .. 5], x <- [1 .. 8] ]
  in [ ("① ピクセルソート：区間があり、どの行も画素の集まりは同じ", ok1)
     , ("② 網点：インク 0.2 → 0.5 → 0.8 で、数えた黒の割合も増える", at' cov 0 1 < at' cov 1 0 && at' cov 1 1 < at' cov 2 0)
     , ("③ 文字：ランプの最初は空白（インク 0）で、「.」は「@」より前", okR)
     , ("④ 切り絵：ちょうど 6 色、どの画素もいちばん近い色", okN)
     , ("⑤ 筆のタッチ：横のグラデーションの勾配は横向きだけ（gy = 0、gx = 傾き 0.07）", ok5) ]
  where headOr' xs = case xs of { (x : _) -> Just x; [] -> Nothing }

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
-- ---- ピクセルソート：行（または列）の中で、キー（明るさ・色相）が [lo, hi] に入る「ひと続きの区間」だけを、キーの小さい順に並べかえる
pixKey :: Img -> Int -> Bool -> Double          -- q = 4 × 画素の番号
pixKey px q byHue = let r = byteD px q
                        g = byteD px (q + 1)
                        b = byteD px (q + 2)
                    in if byHue then hueOf r g b else lumOf r g b

inBand :: Double -> Double -> Double -> Bool
inBand v lo hi = v >= lo && v <= hi

-- 並べかえた画像と、並べかえた区間の数
pixelSort :: Img -> Int -> Int -> Double -> Double -> Bool -> Bool -> Bool -> (Img, Int)
pixelSort px0 w h lo hi vertical byHue rev = runST (do
  px <- U.thaw px0
  let nLine = if vertical then w else h
      len = if vertical then h else w
      keyM q = do
        r <- UM.unsafeRead px q
        g <- UM.unsafeRead px (q + 1)
        b <- UM.unsafeRead px (q + 2)
        let (rd, gd, bd) = (fromIntegral r, fromIntegral g, fromIntegral b)
        pure (if byHue then hueOf rd gd bd else lumOf rd gd bd)
      line l !spans = do
        let at k = 4 * (if vertical then k * w + l else l * w + k)
            go !k !sp
              | k >= len = pure sp
              | otherwise = do
                  v <- keyM (at k)
                  if not (inBand v lo hi) then go (k + 1) sp else do
                    let run !e = if e >= len then pure e else do
                          u <- keyM (at e)
                          if inBand u lo hi then run (e + 1) else pure e
                    e <- run k
                    if e - k < 2 then go e sp else do
                      seg <- mapM (\j -> do
                        let q = at j
                        kk <- keyM q
                        r <- UM.unsafeRead px q
                        g <- UM.unsafeRead px (q + 1)
                        b <- UM.unsafeRead px (q + 2)
                        pure (kk, (r, g, b))) [k .. e - 1]
                      let sorted' = sortBy (\a b -> if rev then compare (fst b) (fst a) else compare (fst a) (fst b)) seg   -- 同じキーなら元の順（安定）
                      forM_ (zip [k ..] sorted') $ \(j, (_, (r, g, b))) -> do
                        let q = at j
                        UM.unsafeWrite px q r
                        UM.unsafeWrite px (q + 1) g
                        UM.unsafeWrite px (q + 2) b
                      go e (sp + 1)
        go 0 spans
  n <- foldlM' (\s l -> line l s) 0 [0 .. nLine - 1]
  out <- U.freeze px
  pure (out, n))

foldlM' :: Monad m => (b -> a -> m b) -> b -> [a] -> m b
foldlM' f = go
  where go !acc [] = pure acc
        go !acc (x : xs) = f acc x >>= \a -> go a xs
-- ---- 網点（AM スクリーン）：版ごとに角度をつけた格子の点。インクの割合 v（0〜1）→ 点の半径 r = s·√(v/π)（1 マスの面積 s² のうち πr² = v·s²）
dotRadius :: Double -> Double -> Double
dotRadius v s = s * sqrt (clampv v 0 1 / pi)

data Dot = Dot {-# UNPACK #-} !Double {-# UNPACK #-} !Double {-# UNPACK #-} !Double          -- 中心 (x, y) と半径

-- 1 版ぶんの点（p5.js 版の halftoneLayer の点の計算）。inkAt(画面の x, y) → 0〜1
halftoneDots :: (Double -> Double -> Double) -> Double -> Double -> Double -> Double -> Double -> Double -> [Dot]
halftoneDots inkAt x0 y0 w h s ang =
  let ca = cos ang
      sa = sin ang
      cx = x0 + w / 2
      cy = y0 + h / 2
      rr = ceiling (hypotJs [w, h] / 2 / s) + 1 :: Int
  in [ Dot px py r
     | j <- [-rr .. rr], i <- [-rr .. rr]
     , let px = cx + (i2d i * ca - i2d j * sa) * s      -- 回した格子の点
           py = cy + (i2d i * sa + i2d j * ca) * s
     , not (px < x0 - s || px > x0 + w + s || py < y0 - s || py > y0 + h + s)
     , let r = dotRadius (inkAt (clampv px x0 (x0 + w - 1e-6)) (clampv py y0 (y0 + h - 1e-6))) s
     , r > 0.15 ]

-- 点を w × h の紙に刷る（版ごとに、点がおおう割合 → かけ算の重ね刷り）。戻り値 = RGB の 3 つずつの並び
-- 版 = (点のリスト, インクの色 0〜255)。ふちは 1 画素を 4 × 4 に分けて数える（なめらかなふち）
printDots :: Int -> Int -> (Double, Double, Double) -> [([Dot], (Double, Double, Double))] -> U.Vector Word8
printDots w h (p0, p1, p2) plates = runST (do
  buf <- UM.new (3 * w * h) :: ST s (UM.MVector s Double)
  let fill i = when (i < w * h) $ do
        UM.unsafeWrite buf (3 * i) p0
        UM.unsafeWrite buf (3 * i + 1) p1
        UM.unsafeWrite buf (3 * i + 2) p2
        fill (i + 1)
  fill 0
  cov <- UM.new (w * h) :: ST s (UM.MVector s Double)
  forM_ plates $ \(dots, (k0, k1, k2)) -> do
    UM.set cov 0
    forM_ dots $ \(Dot cx cy r) -> do
      let xa = max 0 (floor (cx - r - 1))
          xb = min (w - 1) (ceiling (cx + r + 1))
          ya = max 0 (floor (cy - r - 1))
          yb = min (h - 1) (ceiling (cy + r + 1))
          goY !y = when (y <= yb) (goX y xa >> goY (y + 1))
          goX !y !x = when (x <= xb) $ do
            let c = dotCover cx cy r x y
                o = y * w + x
            when (c > 0) $ do
              old <- UM.unsafeRead cov o
              when (c > old) (UM.unsafeWrite cov o c)
            goX y (x + 1)
      goY ya
    let m0 = 1 - k0 / 255
        m1 = 1 - k1 / 255
        m2 = 1 - k2 / 255
        blend i = when (i < w * h) $ do
          c <- UM.unsafeRead cov i
          when (c > 0) $ do
            UM.unsafeModify buf (* (1 - c * m0)) (3 * i)
            UM.unsafeModify buf (* (1 - c * m1)) (3 * i + 1)
            UM.unsafeModify buf (* (1 - c * m2)) (3 * i + 2)
          blend (i + 1)
    blend 0
  fr <- U.unsafeFreeze buf
  pure (U.map u8c fr))

-- 画素 (x, y)（1 × 1 の四角）のうち、円がおおう割合（大きな円はふちからの距離で、小さな円は 1 画素を 4 × 4 に分けて数える）
dotCover :: Double -> Double -> Double -> Int -> Int -> Double
dotCover cx cy r x y =
  let dx = i2d x + 0.5 - cx
      dy = i2d y + 0.5 - cy
      d2 = dx * dx + dy * dy
      ri = r - 0.75
      ro = r + 0.75
  in if ri > 0 && d2 <= ri * ri then 1 else if d2 >= ro * ro then 0
     else if r >= 1.5 then clampv (r - sqrt d2 + 0.5) 0 1
     else let hit a b = let u = i2d x + (i2d a + 0.5) / 4 - cx
                            v = i2d y + (i2d b + 0.5) / 4 - cy
                        in u * u + v * v <= r * r
          in i2d (length [ () | a <- [0 .. 3 :: Int], b <- [0 .. 3 :: Int], hit a b ]) / 16

-- 一様な明るさ v の面を網点にして、内側 120 × 120 のインクの割合を画素で数える（自己テスト用、白い紙に黒いインク）
inkCoverage :: Int -> Int -> Double -> Double -> Double -> Double
inkCoverage size inner v s ang =
  let buf = printDots size size (255, 255, 255) [(halftoneDots (\_ _ -> v) 0 0 (i2d size) (i2d size) s ang, (0, 0, 0))]
      m = (size - inner) `div` 2
  in sumOf [ 1 - byteD buf (3 * (y * size + x)) / 255 | y <- [m .. m + inner - 1], x <- [m .. m + inner - 1] ] / i2d (inner * inner)
-- ---- 文字で描く道具：1 文字ずつ小さなバッファに描いて「インクの量」を測り、少ない順に並べる
-- gloss の文字は線だけで日本語もないので、文字の形はここで点の絵（英数字は 5 × 7、漢字は 9 × 9 のマス）として持つ
data Glyph = Glyph { gW :: !Int, gH :: !Int, gWide :: !Bool, gBits :: !(U.Vector Bool) }

glyphOf :: Char -> Glyph
glyphOf c = case lookup c glyphTable of
  Just rows -> let h = length rows
                   w = length (headOr "" rows)
               in Glyph w h (w > 5) (U.fromList [ ch == '#' | r <- rows, ch <- take w (r ++ repeat '.') ])
  Nothing -> Glyph 5 7 False (U.replicate 35 False)

glyphTable :: [(Char, [String])]
glyphTable =
  [ (' ', replicate 7 ".....")
  , ('@', [".###.", "#...#", "#.###", "#.#.#", "#.###", "#....", ".###."])
  , ('.', [".....", ".....", ".....", ".....", ".....", ".....", "..#.."])
  , (',', [".....", ".....", ".....", ".....", ".....", "..#..", ".#..."])
  , ('#', [".#.#.", ".#.#.", "#####", ".#.#.", "#####", ".#.#.", ".#.#."])
  , ('*', [".....", "..#..", "#.#.#", ".###.", "#.#.#", "..#..", "....."])
  , (':', [".....", "..#..", ".....", ".....", ".....", "..#..", "....."])
  , ('+', [".....", "..#..", "..#..", "#####", "..#..", "..#..", "....."])
  , ('=', [".....", ".....", "#####", ".....", "#####", ".....", "....."])
  , ('%', ["##...", "##..#", "...#.", "..#..", ".#...", "#..##", "...##"])
  , ('-', [".....", ".....", ".....", "#####", ".....", ".....", "....."])
  , ('M', ["#...#", "##.##", "#.#.#", "#.#.#", "#...#", "#...#", "#...#"])
  , ('W', ["#...#", "#...#", "#...#", "#.#.#", "#.#.#", "##.##", "#...#"])
  , ('N', ["#...#", "#...#", "##..#", "#.#.#", "#..##", "#...#", "#...#"])
  , ('X', ["#...#", "#...#", ".#.#.", "..#..", ".#.#.", "#...#", "#...#"])
  , ('K', ["#...#", "#..#.", "#.#..", "##...", "#.#..", "#..#.", "#...#"])
  , ('B', ["####.", "#...#", "#...#", "####.", "#...#", "#...#", "####."])
  , ('H', ["#...#", "#...#", "#...#", "#####", "#...#", "#...#", "#...#"])
  , ('O', [".###.", "#...#", "#...#", "#...#", "#...#", "#...#", ".###."])
  , ('A', [".###.", "#...#", "#...#", "#####", "#...#", "#...#", "#...#"])
  , ('V', ["#...#", "#...#", "#...#", "#...#", "#...#", ".#.#.", "..#.."])
  , ('T', ["#####", "..#..", "..#..", "..#..", "..#..", "..#..", "..#.."])
  , ('L', ["#....", "#....", "#....", "#....", "#....", "#....", "#####"])
  , ('I', [".###.", "..#..", "..#..", "..#..", "..#..", "..#..", ".###."])
  , ('J', ["..###", "...#.", "...#.", "...#.", "...#.", "#..#.", ".##.."])
  , ('1', ["..#..", ".##..", "..#..", "..#..", "..#..", "..#..", ".###."])
  , ('i', ["..#..", ".....", ".##..", "..#..", "..#..", "..#..", ".###."])
  , ('l', [".##..", "..#..", "..#..", "..#..", "..#..", "..#..", ".###."])
  , ('　', replicate 9 ".........")
  , ('・', [".........", ".........", ".........", "....#....", "...###...", "....#....", ".........", ".........", "........."])
  , ('一', [".........", ".........", ".........", ".........", "#########", ".........", ".........", ".........", "........."])
  , ('二', [".........", ".#######.", ".........", ".........", ".........", ".........", ".........", "#########", "........."])
  , ('三', [".........", ".#######.", ".........", ".........", "..#####..", ".........", ".........", "#########", "........."])
  , ('人', ["....#....", "....#....", "....#....", "....#....", "...#.#...", "...#.#...", "..#...#..", ".#.....#.", "#.......#"])
  , ('口', [".........", ".#######.", ".#.....#.", ".#.....#.", ".#.....#.", ".#.....#.", ".#.....#.", ".#######.", "........."])
  , ('日', [".#######.", ".#.....#.", ".#.....#.", ".#.....#.", ".#######.", ".#.....#.", ".#.....#.", ".#.....#.", ".#######."])
  , ('目', [".#######.", ".#.....#.", ".#.....#.", ".#######.", ".#.....#.", ".#######.", ".#.....#.", ".#.....#.", ".#######."])
  , ('田', ["#########", "#...#...#", "#...#...#", "#...#...#", "#########", "#...#...#", "#...#...#", "#...#...#", "#########"])
  , ('国', ["#########", "#.......#", "#.#####.#", "#...#...#", "#.#####.#", "#...#.#.#", "#.#####.#", "#.......#", "#########"])
  , ('書', ["....#....", ".######..", "....#.#..", "#########", ".######..", ".#.....#.", ".#######.", ".#.....#.", ".#######."]) ]

-- 文字の送り幅（大きさ sz の等幅の文字：英数字は 0.6·sz、漢字は sz）と、点の絵の 1 マスの大きさ
glyphAdvance :: Glyph -> Double -> Double
glyphAdvance g sz = if gWide g then sz else 0.6 * sz

glyphCell :: Double -> Double
glyphCell sz = 0.1 * sz

-- 点の絵の左上を (ox, oy) にしたとき、画素 (x, y) をおおう割合（1 画素を 3 × 3 に分けて数える）
glyphCover :: Glyph -> Double -> Double -> Double -> Int -> Int -> Double
glyphCover g p ox oy x y =
  let hit a b = let u = (i2d x + (i2d a + 0.5) / 3 - ox) / p
                    v = (i2d y + (i2d b + 0.5) / 3 - oy) / p
                    i = floor u :: Int
                    j = floor v :: Int
                in i >= 0 && j >= 0 && i < gW g && j < gH g && U.unsafeIndex (gBits g) (j * gW g + i)
  in i2d (length [ () | a <- [0 .. 2 :: Int], b <- [0 .. 2 :: Int], hit a b ]) / 9

-- 1 行の上を y にして、左が x の所に文字を置いたときの、点の絵の左上（textBaseline = top）
glyphOrigin :: Glyph -> Double -> Double -> Double -> (Double, Double)
glyphOrigin g sz x y = if gWide g then (x + 0.05 * sz, y + 0.05 * sz) else (x + 0.05 * sz, y + 0.15 * sz)

-- 文字ごとのインクの量（その文字のマスの明るさの平均 0〜1）。p5.js 版と同じく、白い文字を黒いマスのまん中に描いて数える
measureInk :: [Char] -> Double -> [(Char, Double)]
measureInk chars sz =
  let gs = map glyphOf chars
      cw = ceiling (maxL (sz * 0.5 : map (`glyphAdvance` sz) gs)) :: Int
      chh = ceiling (sz * 1.25) :: Int
      p = glyphCell sz
      one c g = let ox = i2d cw / 2 - i2d (gW g) * p / 2
                    oy = i2d chh / 2 - i2d (gH g) * p / 2
                    s = sumOf [ glyphCover g p ox oy x y | y <- [0 .. chh - 1], x <- [0 .. cw - 1] ]
                in (c, s / i2d (cw * chh))
  in zipWith one chars gs

rampOf :: [Char] -> Double -> [(Char, Double)]  -- インクの少ない順（安定な並べかえ）
rampOf chars sz = sortBy (comparing snd) (measureInk chars sz)

rampIndex :: Double -> Int -> Int               -- 明るさ 0〜1 → 文字の番号
rampIndex v n = min (n - 1) (floorI (clampv v 0 1 * i2d n))

-- 文字の形を、大きさ sz で整数の位置に置くための「おおう割合」の小さな絵（幅 bw × 高さ bh、左上 = 文字のマスの左上）
data GlyphPix = GlyphPix { gpW :: !Int, gpH :: !Int, gpA :: !(U.Vector Float) }

glyphPix :: Char -> Double -> GlyphPix
glyphPix c sz =
  let g = glyphOf c
      bw = ceiling (glyphAdvance g sz) + 1
      bh = ceiling (sz * 1.15) + 1
      (ox, oy) = glyphOrigin g sz 0 0
  in GlyphPix bw bh (U.generate (bw * bh) (\k -> let (y, x) = k `divMod` bw in realToFrac (glyphCover g (glyphCell sz) ox oy x y)))

-- 文字の絵を描く：w × h の紙（背景 bg）に、マス (i, j) の文字 chAt i j を、色 colAt i j で。戻り値 = RGB の 3 つずつの並び
renderGlyphGrid :: Int -> Int -> (Double, Double, Double) -> Double -> Double -> Int -> Int -> [(Char, GlyphPix)]
                -> (Int -> Int -> Char) -> (Int -> Int -> (Double, Double, Double)) -> U.Vector Word8
renderGlyphGrid w h (b0, b1, b2) cw ch cols rows pics chAt colAt = runST (do
  buf <- UM.new (3 * w * h) :: ST s (UM.MVector s Double)
  forM_ [0 .. w * h - 1] $ \i -> do
    UM.unsafeWrite buf (3 * i) b0
    UM.unsafeWrite buf (3 * i + 1) b1
    UM.unsafeWrite buf (3 * i + 2) b2
  forM_ [0 .. rows - 1] $ \j -> forM_ [0 .. cols - 1] $ \i ->
    case lookup (chAt i j) pics of
      Nothing -> pure ()
      Just gp -> do
        let x0 = jsRound (i2d i * cw)
            y0 = jsRound (i2d j * ch)
            (c0, c1, c2) = colAt i j
        forM_ [0 .. gpH gp - 1] $ \yy -> forM_ [0 .. gpW gp - 1] $ \xx -> do
          let a = realToFrac (U.unsafeIndex (gpA gp) (yy * gpW gp + xx)) :: Double
              x = x0 + xx
              y = y0 + yy
          when (a > 0 && x >= 0 && y >= 0 && x < w && y < h) $ do
            let o = 3 * (y * w + x)
            forM_ [(0, c0), (1, c1), (2, c2)] $ \(k, c) -> do
              v <- UM.unsafeRead buf (o + k)
              UM.unsafeWrite buf (o + k) (v + (c - v) * a)
  out <- UM.new (3 * w * h)
  forM_ [0 .. 3 * w * h - 1] $ \k -> UM.unsafeRead buf k >>= UM.unsafeWrite out k . u8c
  U.unsafeFreeze out)

-- 文字の形を画面に小さく描く（ランプの表示用）。左上 (x, y)、1 マスの大きさ p
drawGlyph :: Char -> Float -> Float -> Float -> Picture
drawGlyph c x y p =
  let g = glyphOf c
  in Pictures [ rectTL (x + i2f i * p) (y + i2f j * p) p p | j <- [0 .. gH g - 1], i <- [0 .. gW g - 1], U.unsafeIndex (gBits g) (j * gW g + i) ]
-- ---- メディアンカット：色の箱を「いちばん幅の広い色の軸」の中央値で 2 つに切ることをくり返し、k 個の箱の平均を色にする
type Pal = [(Double, Double, Double)]

-- 戻り値 (色のリスト, 箱のリスト（画素の番号）)。px = RGBA、n = 画素数
-- 箱の中を軸の値の順に並べて、まん中の画素の値 v で切る。同じ値は両側に分けない：
-- 「v より小さい画素」と「v 以上の画素」に分ける（小さい画素がないときは「v 以下」と「v より大きい」）。並べかえずに数えるだけで同じ結果になる
medianCut :: Img -> Int -> Int -> (Pal, [[Int]])
medianCut px n k = (map (palOf . fst) boxes, map (U.toList . fst) boxes)
  where
    val i c = byteI px (4 * i + c)
    spread b = foldl' (\(best, ax) c -> let lo = U.foldl' (\m i -> min m (val i c)) 255 b
                                            hi = U.foldl' (\m i -> max m (val i c)) 0 b
                                        in if hi - lo > best then (hi - lo, c) else (best, ax)) (-1, 0) [0, 1, 2]
    mk b = (b, spread b)
    boxes = go [mk (U.enumFromN 0 n)]
    go bs
      | length bs >= k = bs
      | otherwise =
          let (bi, _, bax) = foldl' (\(i0, s0, a0) (i, (_, (s, ax))) -> if s > s0 then (i, s, ax) else (i0, s0, a0)) (-1, 0, 0) (zip [0 ..] bs)
          in if bi < 0 then bs else          -- どの箱も 1 色だけ → これ以上切れない
               let b = fst (at' bs bi (U.empty, (0, 0)))
                   len = U.length b
                   hist = U.accumulate (+) (U.replicate 256 0) (U.map (\i -> (val i bax, 1 :: Int)) b)
                   cum = U.scanl' (+) 0 hist           -- cum ! v = v より小さい画素の数
                   v = maybe 255 id (U.findIndex (> len `div` 2) (U.drop 1 cum))   -- 並べたときのまん中の画素の値
                   lt = cum U.! v
                   cutV = if lt > 0 then v else v + 1  -- 左の箱 = 値 < cutV
                   lft = U.filter (\i -> val i bax < cutV) b
                   rgt = U.filter (\i -> val i bax >= cutV) b
               in go (take bi bs ++ [mk lft, mk rgt] ++ drop (bi + 1) bs)
    palOf b = let s c = i2d (U.foldl' (\acc i -> acc + val i c) 0 b)
                  ln = i2d (U.length b)
              in (s 0 / ln, s 1 / ln, s 2 / ln)

nearestPal :: Pal -> Double -> Double -> Double -> Int   -- いちばん近い色の番号（同じ距離なら小さい番号）
nearestPal pal = nearestPalV (U.fromList pal)

nearestPalV :: U.Vector (Double, Double, Double) -> Double -> Double -> Double -> Int
nearestPalV pv r g b = go 0 0 (1 / 0)
  where
    go !i !bi !bd
      | i >= U.length pv = bi
      | otherwise = let (p0, p1, p2) = U.unsafeIndex pv i
                        d = (p0 - r) * (p0 - r) + (p1 - g) * (p1 - g) + (p2 - b) * (p2 - b)
                    in if d < bd then go (i + 1) i d else go (i + 1) bi bd
-- ---- ソーベルの勾配：明るさの変わり方（gx = 右へ、gy = 下へ）。はしは内側の画素をくり返す
sobel :: U.Vector Float -> Int -> Int -> (U.Vector Float, U.Vector Float)
sobel l w h = (U.generate (w * h) gxAt, U.generate (w * h) gyAt)
  where
    at x y = realToFrac (U.unsafeIndex l (max 0 (min (h - 1) y) * w + max 0 (min (w - 1) x))) :: Double
    gxAt k = let (y, x) = k `divMod` w
             in realToFrac ((at (x + 1) (y - 1) + 2 * at (x + 1) y + at (x + 1) (y + 1) - at (x - 1) (y - 1) - 2 * at (x - 1) y - at (x - 1) (y + 1)) / 8)
    gyAt k = let (y, x) = k `divMod` w
             in realToFrac ((at (x - 1) (y + 1) + 2 * at x (y + 1) + at (x + 1) (y + 1) - at (x - 1) (y - 1) - 2 * at x (y - 1) - at (x + 1) (y - 1)) / 8)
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
