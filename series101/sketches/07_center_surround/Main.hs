-- ============================================
-- 07 中心と周辺 ─ 網膜の出力細胞（神経節細胞）は、小さな範囲（受容野）だけを見ている。
-- 「中心が明るく、周りが暗い」ときに強く応えるのがオン中心型。逆がオフ中心型。
-- モデル：ガウスの差（DoG）= 中心のせまいガウス − 周辺の広いガウス。画像の全部の場所でこの計算をすると、輪郭が残る。
-- マウス 1 つの細胞の受容野を動かす　1〜3 画像　↑↓ 受容野の大きさ　B 周辺の強さ　V 表示（差／オン／オフ）　S 画面を保存（SVG）
-- （ヘルマン格子などの錯視は series48。このフィルタは、それを説明しようとする昔からの考え方の 1 つ）
-- ============================================
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Fixed (mod')
import Data.List (foldl')
import qualified Data.Vector.Unboxed as U
import Data.Word (Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

w7, h7 :: Int                                 -- 画像の大きさ（計算はこの解像度）
w7 = 180
h7 = 120

ratio7 :: Double                              -- ★ 周辺のガウスの広さ ÷ 中心の広さ
ratio7 = 2

makeImg :: Int -> Int -> (Double -> Double -> Double) -> Img   -- 式 f x y から画像を作る
makeImg w h f = Img w h (U.generate (w * h) (\i -> let (y, x) = i `quotRem` w in f (i2d x) (i2d y)))

makePic :: Int -> Img                         -- 画像も式で作る（明るさ 0〜1）
makePic kind = makeImg w7 h7 f
  where
    f x y = case kind of
      0 | y > 80 && y < 106 && x > 20 && x < 160 && mod' (x + y) 28 < 14 -> 0.65
        | x > 112 && x < 134 && y > 30 && y < 50 -> 0.75
        | x > 95 && x < 150 && y > 18 && y < 62 -> 0.12
        | hypot (x - 45) (y - 42) < 24 -> 0.8
        | otherwise -> 0.25 + (0.25 * x) / i2d w7   -- 背景：左が暗く右が明るい、ゆるやかな坂
      1 -> if mod' x 30 < 7 || mod' y 30 < 7 then 0.9 else 0.1
      _ -> 0.5 + 0.38 * sin (2 * pi * 9 * log (1 + x / 27)) * (1 - (0.85 * y) / i2d h7)   -- 縞の 1 周期は 3 → 23 点、下ほどうすい

dogImg :: Img -> Double -> Double -> Img      -- 中心のぼかし − k × 周辺のぼかし
dogImg im sc k = im { px = U.zipWith (\c s -> c - k * s) (px (blurImg im sc)) (px (blurImg im (sc * ratio7))) }

gauss1 :: Double -> Double -> Double          -- 面積 1 のガウス
gauss1 x s = exp ((-x * x) / (2 * s * s)) / (s * sqrt (2 * pi))

edgePeakPos :: Double -> Double               -- 段差への応答が最大になる位置（境目からの距離）
edgePeakPos sc = let r2 = ratio7 * ratio7 in sc * sqrt ((2 * log ratio7 * r2) / (r2 - 1))

data World = World { wPic :: !Int, wSig, wBal :: !Double, wView :: !Int, wSeen :: !Bool, wSrc, wOut :: Img, wSrcP, wOutP :: Picture }

remake :: World -> World                      -- 画像と応答を計算し直す
remake w = w { wSrc = src, wOut = out, wSrcP = pixels grayOf src, wOutP = pixels paint out }
  where
    src = makePic (wPic w)
    out = dogImg src (wSig w) (wBal w)
    pixels f = imgPic 0 0 (i2f w7) (i2f h7) f
    paint v = case wView w of
      0 -> signColor (v * 6)
      1 -> mixC (d2f (clampv (v * 6) 0 1)) (20, 34, 40) (255, 140, 110)
      _ -> mixC (d2f (clampv (negate v * 6) 0 1)) (14, 34, 40) (70, 190, 215)

start07 :: World
start07 = remake (World 0 1.6 1 0 False (Img 0 0 U.empty) (Img 0 0 U.empty) Blank Blank)

main :: IO ()
main = runSketch (sketch "101-07 Centre and surround" start07)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure start07
  , skDraw  = draw
  , skEvent = event }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Centre and surround: a difference of Gaussians keeps the outlines"
      ("Mouse: field of one cell | 1-3: picture (" ++ at' ["shapes", "Hermann grid", "thin to thick lines"] (wPic w) "" ++ ") | Up / Down: field size | B: surround | V: view (" ++ at' ["difference", "ON centre", "OFF centre"] (wView w) "" ++ ") | S: save")
  , Pictures [ Translate x y0 (Scale sc sc p) | (x, p) <- [(x1, wSrcP w), (x2, wOutP w)] ]
  , note ("picture on the retina (" ++ show w7 ++ " x " ++ show h7 ++ " points)") x1 (y0 - 8) inkC
  , note (at' ["response (coral = bright centre, teal = dark centre)", "firing of the ON-centre cells", "firing of the OFF-centre cells"] (wView w) "") x2 (y0 - 8) inkC
  , Pictures [ Pictures [ Color (col lineC) (lineW 1 (x, cy) (x + iw7, cy)), Color (col coralC) (ringAt cx cy (3 * sg * sc) 2), Color (col tealC) (ringAt cx cy (7 * sg * sc) 2) ]
             | x <- [x1, x2], let { cx = x + (i2f mx + 0.5) * sc; cy = y0 + (i2f my + 0.5) * sc } ]
  -- 下：マウスの高さの 1 行
  , plotAxes g "place [points]" "the row at the mouse (gold = light, coral = response)" [0, 60, 120] [0, 0.5, 1]
  , hLine g lineC 1 0
  , drawCurve g goldC 2 i2d (row (wSrc w))
  , drawCurve g coralC 2.5 i2d (row (wOut w))
  , dotAt g inkC 9 (i2d mx) r
  -- 右下：受容野の断面と、細胞の応答
  , plotAxes gp "distance [points]" "section of the field" [-10, 0, 10] [0]
  , plotFn gp coralC 2.5 (upTo (-12) 0.2 12.001) section
  , hLine gp lineC 1 0
  , note ("response here " ++ fmtN r 3) tx (yg + 14) inkC
  , meter 40 "ON-centre cell " coralC (max 0 r * 400)
  , meter 76 "OFF-centre cell " tealC (max 0 (negate r) * 400)
  , note ("centre sigma " ++ fmtN sig 1 ++ ", surround " ++ fmtN (sig * ratio7) 1) tx (yg + 116) inkC
  , note ("surround strength " ++ fmtN bal 1 ++ (if bal == 1 then " (balanced)" else "")) tx (yg + 136) inkC
  , notes tx (yg + 160) 18 dimC ["exactly on an edge: 0. Strongest at", fmtN (edgePeakPos sig) 1 ++ " points on either side"]
  , drawSelfTest env selfTest ]
  where
    (sig, bal) = (wSig w, wBal w)
    sg = d2f sig
    sc = min ((envW env - 170) / 2 / i2f w7) 3.1
    iw7 = i2f w7 * sc
    (x1, y0) = (60, 118)
    x2 = x1 + iw7 + 40
    (mx, my) = case pointer env (wSeen w) of
      Just (px', py') -> let bx = realToFrac (if px' > realToFrac x2 - 20 then x2 else x1) :: Double
                             s = realToFrac sc
                         in (floorI (clampv ((px' - bx) / s) 0 (i2d w7 - 1)), floorI (clampv ((py' - realToFrac y0) / s) 0 (i2d h7 - 1)))
      Nothing -> (66, 42)
    row im = U.slice (my * w7) w7 (px im)
    r = ix (px (wOut w)) (my * w7 + mx)
    yg = y0 + i2f h7 * sc + 44
    g = G x1 yg iw7 (max 110 (envH env - yg - 80)) 0 (i2d w7 - 1) (-0.35) 1
    section x = gauss1 x sig - bal * gauss1 x (sig * ratio7)
    peak = max 0.1 (section 0 * 1.1)
    gp = G x2 yg 230 (gh g) (-12) 12 (-0.35 * peak) peak
    tx = x2 + 230 + 30
    meter dy s c v = Pictures [note (s ++ fmtN v 0 ++ " /s") tx (yg + dy) c, Color (col c) (rectTL tx (yg + dy + 7) (d2f (min 200 v)) 8)]

event :: Env -> Event -> World -> IO World
event env ev w0 = case keyOf ev of
  Just (KC c) | c >= '1' && c <= '3' -> pure (remake w { wPic = fromEnum c - fromEnum '1' })
  Just KU -> pure (remake w { wSig = min 5 (i2d (jsRound (wSig w * 10 + 4)) / 10) })
  Just KD -> pure (remake w { wSig = max 0.8 (i2d (jsRound (wSig w * 10 - 4)) / 10) })
  Just (KC 'b') -> pure (remake w { wBal = if wBal w == 1 then 0.8 else if wBal w == 0.8 then 0 else 1 })
  Just (KC 'v') -> pure (remake w { wView = (wView w + 1) `mod` 3 })
  Just (KC 's') -> saveSvg "center_surround" env (draw env w) >> pure w
  _ -> pure w
  where w = w0 { wSeen = wSeen w0 || isMotion ev }

-- ---------- やってみよう ----------
-- 1. 背景は、左が暗く右が明るい坂になっている。応答の画像ではどう見える？ なぜ？
-- 2. ↑ で受容野を大きくすると、小さい四角の輪郭はどうなる？ 太い線だけが残るのはどの画像？
-- 3. B で周辺を 0 にすると、ただのぼけた画像になる。周辺を引くことの意味は？
-- 4. ★ ratio7 を 1.2 や 5 にすると、輪郭の太さはどう変わる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("つり合ったガウスの差は、合計が 0", near (U.sum (gaussK 2) - U.sum (gaussK 4)) 0 1e-12 && near9 (foldl' (\s x -> s + (gauss1 x 2 - gauss1 x (2 * ratio7)) * 0.05) 0 (upTo (-60) 0.05 60)) 0)
  , ("一様な画像への応答は、どこでも 0", U.all (\v -> near v 0 1e-12) (px (dogImg (makeImg 40 30 (\_ _ -> 0.7)) 2 1)))
  , ("段差への応答は、境目の両わき " ++ fmtN pp 1 ++ " 点で最大（明るい側が +、暗い側が −）", abs (i2d iM - (39.5 + pp)) <= 0.8 && abs (i2d im - (39.5 - pp)) <= 0.8 && r U.! iM > 0.05)
  , ("境目の真上では + と − が打ち消し合い、遠くでは 0", near9 (r U.! 39 + r U.! 40) 0 && abs (r U.! 2) < 1e-3 && abs (r U.! 77) < 1e-3 && near9 (r U.! iM) (negate (r U.! im)))
  , ("ゆるやかな坂にも応えない（まん中あたりで 0）", abs (px (dogImg (makeImg 80 5 (\x _ -> x / 100)) 2 1) U.! (2 * 80 + 40)) < 1e-9)
  , ("明るい円の大きさには「ちょうどよい」大きさがある（半径 1：" ++ fmtN s1 2 ++ "、5：" ++ fmtN s5 2 ++ "、20：" ++ fmtN s20 2 ++ "）", s5 > 2 * s1 && s5 > 5 * abs s20 && s5 > 0.3) ]
  where
    r = U.slice 160 80 (px (dogImg (makeImg 80 5 (\x _ -> if x < 40 then 0.2 else 0.8)) 3 1))
    iM = argMaxV r
    im = argMaxV (U.map negate r)
    pp = edgePeakPos 3
    spot rad = px (dogImg (makeImg 61 61 (\x y -> if hypot (x - 30) (y - 30) <= rad then 1 else 0)) 3 1) U.! (30 * 61 + 30)
    s1 = spot 1
    s5 = spot 5
    s20 = spot 20

-- ==================================================
-- ここから下は「感覚の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（標本と光：深い青緑の暗がり、サンゴ色の信号、淡い金色の刺激）
type RGB = (Float, Float, Float)

bgC :: RGB
bgC = (8, 26, 31)                             -- 背景（深い青緑の暗がり）

inkC :: RGB
inkC = (240, 234, 220)                        -- 文字（オフホワイト）

coralC :: RGB
coralC = (255, 127, 107)

goldC :: RGB
goldC = (240, 206, 130)

tealC :: RGB
tealC = (96, 200, 194)

okC :: RGB
okC = (122, 214, 150)

badC :: RGB
badC = (255, 92, 92)

dimC :: RGB
dimC = (146, 174, 176)

panelC :: RGB
panelC = (14, 40, 47)

lineC :: RGB
lineC = (48, 86, 92)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- はさむ（NaN なら a に戻す）
clampv :: Double -> Double -> Double -> Double
clampv v a b = if isNaN v then a else if v < a then a else if v > b then b else v

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

d2f :: Double -> Float                        -- 描くときの Float（NaN・∞ は 0）
d2f v = if isFin v then realToFrac v else 0

i2d :: Int -> Double
i2d = fromIntegral

i2f :: Int -> Float
i2f = fromIntegral

floorI :: Double -> Int
floorI v = floor (clampv v (-1e15) 1e15)

ceilI :: Double -> Int
ceilI v = ceiling (clampv v (-1e15) 1e15)

-- JavaScript の Math.round（.5 は大きいほうへ）
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

-- いちばん大きい値の番号（同点なら小さい番号）
argMaxV :: U.Vector Double -> Int
argMaxV v = if U.null v then 0 else U.maxIndexBy (\a b -> if a < b then LT else GT) v

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

-- 配列の i 番目（なければ 0）
ix :: U.Vector Double -> Int -> Double
ix v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

-- 数を書く（小数 d 桁。"-0.00" は "0.00" に。JavaScript の toFixed と同じ）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "-" else "") ++ (if d > 0 then ip ++ "." ++ fp else ip)
  where
    n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer
    ds = show n
    padded = replicate (d + 1 - length ds) '0' ++ ds
    (ip, fp) = splitAt (length padded - d) padded

-- 有効数字 k 桁の整数 n と 10 の指数 e（|v| ≈ n × 10^(e − k + 1)）
digitsOf :: Int -> Double -> (Integer, Int)
digitsOf k v
  | n1 >= top = (n1 `div` 10, e1 + 1)
  | otherwise = (n1, e1)
  where
    a = toRational (abs v)
    top = 10 ^ k :: Integer
    pick e = (floor (a / (10 ^^ (e - k + 1)) + 1 / 2) :: Integer, e)
    e0 = floor (logBase 10 (abs v)) :: Int
    (n1, e1) = case pick e0 of
      (n, e) | n >= top -> pick (e + 1)
             | n < top `div` 10 -> pick (e - 1)
             | otherwise -> (n, e)

-- 有効数字 k 桁に丸めた数（JavaScript の +v.toPrecision(k)）
roundPrec :: Int -> Double -> Double
roundPrec k v
  | not (isFin v) || v == 0 = 0
  | otherwise = let (n, e) = digitsOf k v in signum v * fromRational (fromIntegral n * 10 ^^ (e - k + 1))

-- いちばん短い 10 進数で書く（JavaScript の String(v)）
showNum :: Double -> String
showNum v
  | not (isFin v) = fmtN v 0
  | v == 0 = "0"
  | v < 0 = '-' : showNum (negate v)
  | e >= k && e <= 21 = ds ++ replicate (e - k) '0'
  | e > 0 && e <= 21 = take e ds ++ "." ++ drop e ds
  | e > -6 && e <= 0 = "0." ++ replicate (negate e) '0' ++ ds
  | otherwise = take 1 ds ++ (if k > 1 then "." ++ drop 1 ds else "") ++ "e" ++ (if e > 0 then "+" else "-") ++ show (abs (e - 1))
  where
    (ds0, e) = floatToDigits 10 v
    ds = concatMap show ds0
    k = length ds

-- ---- 画像の道具：Img = 幅、高さ、明るさの配列。ガウスのぼかしは横 → たての 2 回のたたみこみ
data Img = Img { iw, ih :: !Int, px :: !(U.Vector Double) }

gaussK :: Double -> U.Vector Double           -- 合計が 1 のガウスの重み（中心から 4σ まで）
gaussK sig = U.map (/ U.foldl' (+) 0 k) k
  where
    r = max 1 (ceilI (4 * sig))
    k = U.generate (2 * r + 1) (\j -> let i = i2d (j - r) in exp ((-i * i) / (2 * sig * sig)))

blurImg :: Img -> Double -> Img               -- はしの外は、はしの値がつづいているとみなす
blurImg (Img w h d) sig = Img w h (U.generate (w * h) (\p -> let (y, x) = p `quotRem` w in sumUp across x w h y))
  where
    across = U.generate (w * h) (\p -> let (y, x) = p `quotRem` w in sumUp d (y * w) 1 w x)   -- 先に横方向
    k = gaussK sig
    r = U.length k `quot` 2
    -- 配列 a の base + step·i（i = 0〜n−1）の列で、i0 のまわりの重みつきの和
    sumUp :: U.Vector Double -> Int -> Int -> Int -> Int -> Double
    sumUp a !base !step !n !i0 = go (-r) 0
      where go !q !s | q > r = s
                     | otherwise = go (q + 1) (s + U.unsafeIndex k (q + r) * U.unsafeIndex a (base + step * max 0 (min (n - 1) (i0 + q))))

-- 明るさの配列を、左上 (x, y)・大きさ bw × bh の絵に（f 値 = 色）
imgPic :: Float -> Float -> Float -> Float -> (Double -> RGB) -> Img -> Picture
imgPic x y bw bh f (Img w h d) = imageTL x y bw bh w h (pixelImage w h 1 (\i j -> let (r, g, b) = f (U.unsafeIndex d (j * w + i)) in (b8 r, b8 g, b8 b)))
  where b8 v = fromIntegral (c8 v) :: Word8

grayOf :: Double -> RGB
grayOf v = let g = d2f (255 * clampv v 0 1) in (g, g, g)

signColor :: Double -> RGB                    -- −1〜+1 → 青緑（−）・暗い色（0）・サンゴ色（+）
signColor v = mixC (d2f (abs t)) (14, 34, 40) (if t >= 0 then (255, 140, 110) else (70, 190, 215))
  where t = clampv v (-1) 1

mixC :: Float -> RGB -> RGB -> RGB            -- 2 つの色のあいだ（t = 0〜1）
mixC t (a, b, c) (d, e, f) = (a + (d - a) * t, b + (e - b) * t, c + (f - c) * t)

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

unitPos :: Double -> Double -> Double -> Float
unitPos v a b = d2f (clampv ((v - a) / (b - a)) (-0.02) 1.02)

gX, gY :: G -> Double -> Float
gX g v = gx g + unitPos v (gx0 g) (gx1 g) * gw g
gY g v = gy g + gh g - unitPos v (gy0 g) (gy1 g) * gh g

-- 枠・数字・軸の名前（単位つき）
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures
  [ Color (col panelC) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Color (col lineC) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , Pictures [ sayC (tick v) (gX g v) (gy g + gh g + 19) 14 (col dimC) | v <- xt ]
  , Pictures [ sayR (tick v) (gx g - 6) (gY g v + 5) 14 (col dimC) | v <- yt ]
  , sayR xl (gx g + gw g) (gy g + gh g + 37) 14 (col inkC)
  , say yl (gx g) (gy g - 8) 14 (col inkC) ]
  where tick = showNum . roundPrec 4

-- 値 v の位置に、枠いっぱいのたて線・横線
vLine, hLine :: G -> RGB -> Float -> Double -> Picture
vLine g c sw v = Color (col c) (lineW sw (gX g v, gy g) (gX g v, gy g + gh g))
hLine g c sw v = Color (col c) (lineW sw (gx g, gY g v) (gx g + gw g, gY g v))

-- 値 (vx, vy) の位置に直径 d の点
dotAt :: G -> RGB -> Float -> Double -> Double -> Picture
dotAt g c d vx vy = Color (col c) (circleAt (gX g vx) (gY g vy) d)

-- 折れ線。gloss の Line は細いので、太さ w のかわりに少しずつずらして重ねる（線分ごとに四角を作るより軽い）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> Pictures [ Translate dx dy (Line pts) | (dx, dy) <- shifts ]
  _ -> Blank
  where shifts | w <= 1.2 = [(0, 0)]
               | w <= 1.7 = [(0, 0), (0.4, 0.6)]
               | otherwise = [(-0.5, -0.5), (0.5, -0.5), (0.5, 0.5), (-0.5, 0.5)]

-- (横の値, たての値) の列を折れ線に
curveXY :: G -> RGB -> Float -> [(Double, Double)] -> Picture
curveXY g c sw ps = Color (col c) (polyline sw [ (gX g x, gY g y) | (x, y) <- ps, isFin y ])

-- ys の i 番目を x = xOf i に。長いときは間引いて 700 点まで
drawCurve :: G -> RGB -> Float -> (Int -> Double) -> U.Vector Double -> Picture
drawCurve g c sw xOf ys = curveXY g c sw [ (xOf i, U.unsafeIndex ys i) | i <- [0, stride .. n - 1] ]
  where n = U.length ys
        stride = max 1 ((n + 699) `div` 700)

-- 横の値のリスト xs と、f で計算したたての値を折れ線に
plotFn :: G -> RGB -> Float -> [Double] -> (Double -> Double) -> Picture
plotFn g c sw xs f = curveXY g c sw [ (x, f x) | x <- xs ]

-- a から step ずつ足して、b をこえない所まで（足し算をくり返す。p5.js 版の for と同じ値）
upTo :: Double -> Double -> Double -> [Double]
upTo a step b = takeWhile (<= b) (iterate (+ step) a)

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env ps = Translate (negate (envW env) / 2) (envH env / 2) (Scale 1 (-1) (Pictures (Color (col bgC) (rectTL 0 0 (envW env) (envH env)) : ps)))

-- 押されたキー（文字は小文字にそろえる。スペースは ' '）
data K = KC Char | KU | KD | KL | KR deriving Eq

keyOf :: Event -> Maybe K
keyOf ev = case ev of
  EventKey (Char c) Down _ _ -> Just (KC (if c >= 'A' && c <= 'Z' then toEnum (fromEnum c + 32) else c))
  EventKey (SpecialKey k) Down _ _ -> case k of
    KeySpace -> Just (KC ' ')
    KeyUp -> Just KU
    KeyDown -> Just KD
    KeyLeft -> Just KL
    KeyRight -> Just KR
    _ -> Nothing
  _ -> Nothing

-- 画面の文字は ASCII だけ
asciiText :: String -> String
asciiText = concatMap (\c -> case c of { '∞' -> "inf"; '−' -> "-"; 'µ' -> "u"; _ -> [c] })

-- 左下が (x, y) の文字（y は文字の下の線）。中央揃えと右揃え
say, sayC, sayR :: String -> Float -> Float -> Float -> Color -> Picture
say s x y size c = Translate x y (Scale 1 (-1) (label 0 0 size c (asciiText s)))
sayC s x y size c = say s (x - textW s size / 2) y size c
sayR s x y size c = say s (x - textW s size) y size c

textW :: String -> Float -> Float             -- 文字の幅（だいたい）
textW s size = i2f (length (asciiText s)) * size * 0.72

note :: String -> Float -> Float -> RGB -> Picture          -- 説明の文字（大きさ 14）
note s x y c = say s x y 14 (col c)

notes :: Float -> Float -> Float -> RGB -> [String] -> Picture -- 何行かの説明（行の間隔 lead）
notes x y lead c ls = Pictures [ note s x (y + lead * i2f i) c | (i, s) <- zip [0 ..] ls ]

-- 左上の見出しと操作の説明（幅に合わせて単語の切れ目で折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [say t 30 36 20 (col inkC), notes 30 60 18 dimC (wrapText (envW env - 60) s)]

wrapText :: Float -> String -> [String]
wrapText w = go "" . words
  where
    go cur [] = [cur | not (null cur)]
    go cur (wd : ws)
      | null cur = go wd ws
      | textW (cur ++ " " ++ wd) 14 <= w = go (cur ++ " " ++ wd) ws
      | otherwise = cur : go wd ws

circleAt :: Float -> Float -> Float -> Picture -- 中心 (x, y)、直径 d の円
circleAt x y d = Translate x y (disc (max 0 d / 2))

ringAt :: Float -> Float -> Float -> Float -> Picture   -- 直径 d、太さ wt の輪
ringAt x y d wt = Translate x y (ring (max 0 d / 2) wt)

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

-- w × h の画素の絵（1 行目が上）を、左上 (x, y)・大きさ bw × bh に置く（view の中の上下の反転を元にもどす）
imageTL :: Float -> Float -> Float -> Float -> Int -> Int -> Picture -> Picture
imageTL x y bw bh w h pic = Translate (x + bw / 2) (y + bh / 2) (Scale (bw / i2f w) (negate bh / i2f h) pic)

mouseXY :: Env -> (Float, Float)              -- マウスの位置（p5.js の mouseX, mouseY）
mouseXY env = let (mx, my) = envMouse env in (mx + envW env / 2, envH env / 2 - my)

-- マウスが 1 度でも動いたら、その位置（p5.js の mouseX, mouseY）。まだなら Nothing
pointer :: Env -> Bool -> Maybe (Double, Double)
pointer env seen = if seen then let (mx, my) = mouseXY env in Just (realToFrac mx, realToFrac my) else Nothing

isMotion :: Event -> Bool                     -- マウスが動いた・押された
isMotion ev = case ev of
  EventMotion _ -> True
  EventKey (MouseButton _) _ _ _ -> True
  _ -> False

-- ---- 自己テストの道具
near :: Double -> Double -> Double -> Bool    -- a と b の差が tol 以内
near a b tol = isFin a && abs (a - b) <= tol

-- 結果を端末に出す（テストモードでは失敗した項目とまとめの 1 行だけ）
printSelfTest :: [(String, Bool)] -> IO ()
printSelfTest rs = do
  hSetEncoding stdout utf8
  quiet <- lookupEnv "ART_TEST"
  forM_ rs $ \(nm, ok) -> when (quiet == Nothing || not ok) (putStrLn ((if ok then "OK    " else "FAIL  ") ++ nm))
  putStrLn (selfTestLine rs)

selfTestLine :: [(String, Bool)] -> String
selfTestLine rs = "Self-test " ++ (if all snd rs then "OK " else "FAIL ") ++ show (length (filter snd rs)) ++ " / " ++ show (length rs)

drawSelfTest :: Env -> [(String, Bool)] -> Picture   -- 右下に小さく
drawSelfTest env rs = say (selfTestLine rs) (envW env - 210) (envH env - 14) 14 (col (if all snd rs then okC else badC))

near9 :: Double -> Double -> Bool             -- a と b の差が 1e-9 以内
near9 a b = near a b 1e-9
