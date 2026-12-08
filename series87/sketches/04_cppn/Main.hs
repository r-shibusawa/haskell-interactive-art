-- ============================================
-- 04 CPPN ─ 座標 (x, y, 中心からの距離 r, 1) を入れると色 (R, G, B) を返す小さなネットワーク。
-- 隠れ層のノードはそれぞれ sin・ガウス・tanh・絶対値 のどれか（くり返し・山・なめらかな段・折り返し）。重みはランダム（学習しない）。
-- 絵は「画素の表」ではなく「式」なので、ズームしても計算し直すだけで、いくらでも細かく描ける
-- CPPN（ケネス・スタンリー 2007）のしくみを小さくしたおもちゃ版。重みを誤差逆伝播で学習する話はシリーズ 68 へ
-- 操作：ドラッグ 動かす / ホイール・↑↓ ズーム / ← → 重みの大きさ / 0〜4 活性化（0 = まぜる、1 sin 2 ガウス 3 tanh 4 絶対値）
--       N 新しい重み（種） / Z 元の大きさ / S 保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.Char (ord)
import Data.List (foldl', sortBy)
import Data.Ord (comparing)
import qualified Data.Set as Set
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32, Word8)
import Numeric (floatToDigits, showHex)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import GHC.Float (double2Float, float2Double)
import Data.IORef (IORef, newIORef, atomicModifyIORef')
import System.IO.Unsafe (unsafePerformIO)
import qualified Data.ByteString as B
import qualified Data.ByteString.Internal as BI
import Foreign.Storable (pokeByteOff)
import Graphics.Gloss.Data.Bitmap (BitmapData)
import Art.Runtime (rememberBitmap)

hid4, nl4 :: Int
hid4 = 8                                      -- ★ 隠れ層のノード数
nl4 = 3                                       -- ★ 隠れ層の数

res4 :: Int
res4 = 300                                    -- ★ 左の絵の計算の細かさ（300 × 300）

rowsPerFrame :: Int
rowsPerFrame = 15                             -- ★ 1 コマに計算する行の数（p5.js 版は 1 コマ 12 ms まで）

actName :: [String]
actName = ["sin", "gauss", "tanh", "abs"]

actCol :: Int -> RGB                          -- 活性化ごとの色
actCol k = at' [sun, orc, mint, sky] k ink

vx, vy, vs :: Double                          -- 左の絵の位置と大きさ
vx = 40
vy = 110
vs = 600

data World = World
  { wSeed, wMode, wRow :: !Int
  , wSd, wCx, wCy, wHalf :: !Double
  , wCp    :: Cppn
  , wRgb   :: !(U.Vector Double)              -- 300 × 300 × 3（上の行から順に計算し直す）
  , wPics  :: [Picture]                       -- 画像（上半分・下半分）
  , wDrag  :: Maybe (Double, Double, Double, Double)
  , wProbe :: !(Double, Double)
  , wTest  :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "87-04 CPPN" (newNet4 world0))
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure (newNet4 world0) { wTest = selfTest }
  , skStep  = \env _ w -> pure (step env w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World 1 0 0 1.6 0 0 1 (Cppn [] 0 0) (U.replicate (res4 * res4 * 3) 0) [] Nothing (0, 0) []

newNet4 :: World -> World
newNet4 w =
  let cp = withSeed (wSeed w) (cppnMake hid4 nl4 (wSd w))
      cp' = if wMode w > 0 then cp { cpL = [ if l < nl4 then ly { clA = U.map (const (wMode w - 1)) (clA ly) } else ly | (l, ly) <- zip [0 ..] (cpL cp) ] } else cp
  in w { wCp = cp', wRow = 0 }

toWorld :: Double -> Double -> Double -> Double -> Double -> (Double, Double)
toWorld cx cy half mx my = (cx + half * (2 * (mx - vx) / vs - 1), cy + half * (2 * (my - vy) / vs - 1))

inView :: (Float, Float) -> Bool
inView (mx, my) = let x = realToFrac mx; y = realToFrac my in x >= vx && x < vx + vs && y >= vy && y < vy + vs

halves :: U.Vector Double -> [Picture]
halves v = let h = res4 `div` 2
               n = res4 * h * 3
           in [unitPic res4 h (U.take n v), unitPic res4 h (U.drop n v)]

step :: Env -> World -> World
step env w =
  let j0 = wRow w
      j1 = min res4 (j0 + rowsPerFrame)
      w1 = if j0 >= res4 then w else
             let new = cppnRows (wCp w) res4 (wCx w) (wCy w) (wHalf w) j0 j1
                 rgb = U.concat [U.take (j0 * res4 * 3) (wRgb w), new, U.drop (j1 * res4 * 3) (wRgb w)]
                 redo = j1 == res4 || j1 `div` 20 /= j0 `div` 20 || null (wPics w)
             in w { wRgb = rgb, wRow = j1, wPics = if redo then halves rgb else wPics w }
      m = mouseP env
  in if inView m then w1 { wProbe = toWorld (wCx w) (wCy w) (wHalf w) (realToFrac (fst m)) (realToFrac (snd m)) } else w1

draw :: Env -> World -> Picture
draw env w = view env
  [ board env
  , hudTitle env "CPPN: put in a coordinate (x, y, r), a small network gives back a colour"
      "Drag move   Wheel or Up/Down zoom   <- -> weight size   0-4 activation (0 mix, 1 sin, 2 gauss, 3 tanh, 4 abs)   N new weights (seed)   Z reset zoom   S save"
  , Pictures [ placePic (f2 vx) (f2 vy + 300 * i2f k) 600 300 res4 (res4 `div` 2) p | (k, p) <- zip [0 :: Int ..] (wPics w) ]
  , if wRow w < res4 then Color (col sun) (rectTL (f2 vx) (f2 (vy + vs) + 4) (f2 vs * i2f (wRow w) / i2f res4) 4) else Blank
  , note ("centre (" ++ fmtN (wCx w) 3 ++ ", " ++ fmtN (wCy w) 3 ++ ")   view width " ++ fmtN (2 * wHalf w) 4 ++ " (" ++ fmtN (1 / wHalf w) 1 ++ "x)   seed " ++ show (wSeed w) ++ "   weight size " ++ fmtN (wSd w) 1) (f2 vx) (f2 (vy + vs) + 30) ink 14
  , note "Zooming never gets jagged: every pixel recomputes the formula" (f2 vx) (f2 (vy + vs) + 52) dimc 14
  -- ---- 右：ネットワークの図（マウスの点での各ノードの値）
  , panelBox (px - 10) 100 (pw + 20) 520
  , Pictures [ Color (colA (f2 (clampv (abs wt * 40) 10 150)) (if wt > 0 then sun else orc)) (lineW (f2 (clampv (abs wt) 0.3 2.5)) a b)
             | (l, ly) <- zip [0 ..] (cpL (wCp w)), j <- [0 .. clOut ly - 1], i <- [0 .. clIn ly - 1]
             , let wt = outAt (clW ly) (j * clIn ly + i), let a = posOf l i, let b = posOf (l + 1) j ]
  , Pictures [ Pictures [ Color (fillOf l k v) (circleAt x y 22), Color (col (ringOf l k)) (ringAt x y 22 2) ]
             | (l, vals) <- zip [0 ..] lays, (k, v) <- zip [0 ..] (U.toList vals), let (x, y) = posOf l k ]
  , Pictures [ sayRM s (fst (posOf 0 k) - 16) (snd (posOf 0 k)) 14 (col ink) | (k, s) <- zip [0 ..] ["x", "y", "r", "1"] ]
  , Pictures [ sayLM s (fst (posOf nlay k) + 16) (snd (posOf nlay k)) 14 (col ink) | (k, s) <- zip [0 ..] ["R", "G", "B"] ]
  , Pictures [ Pictures [Color (col (actCol k)) (ringAt (px + 10 + i2f k * 130) 600 14 2), note (at' actName k "") (px + 24 + i2f k * 130) 605 (actCol k) 14] | k <- [0 .. 3] ]
  , note ("Mouse point (" ++ fmtN (fst pr) 2 ++ ", " ++ fmtN (snd pr) 2 ++ "): white = +1, black = -1 -> colour (" ++ commas [ show (jsRound (255 * v)) | v <- U.toList out ] ++ ")") (px - 10) 650 ink 14
  , note "Lines: yellow +, purple -, thicker = larger. sin repeats stripes," (px - 10) 676 dimc 14
  , note "gauss makes a hill (one band), tanh a smooth step, abs a left-right fold" (px - 10) 698 dimc 14
  , drawSelfTest env (wTest w) ]
  where
    px = 700
    pw = 540
    pr = wProbe w
    keep = cppnLayers (wCp w) (fst pr) (snd pr)
    out = lastOr U.empty keep
    inp = U.fromList [fst pr, snd pr, hypot (fst pr) (snd pr) * 1.4, 1]
    lays = inp : keep
    nlay = length lays - 1
    posOf l k = let n = maybe 1 U.length (lookup l (zip [0 ..] lays))
                in (px + 30 + i2f l * (pw - 60) / i2f (max 1 nlay), 140 + (i2f k + 0.5) * 440 / i2f (max 1 n))
    ringOf l k = if l > 0 && l < nlay then actCol (maybe (-1) (\ly -> fromIntegral (U.unsafeIndex (clA ly) (min k (clOut ly - 1)))) (lookup (l - 1) (zip [0 ..] (cpL (wCp w))))) else ink
    fillOf l k v
      | l == nlay = let (r, g, b) = at' [(255, 90, 90), (90, 230, 120), (90, 140, 255)] k (0, 0, 0) in col (r * f2 v, g * f2 v, b * f2 v)
      | otherwise = let c = 128 + 127 * f2 (clampv v (-1) 1) in col (c, c, c)
    commas xs = foldr1' (\a b -> a ++ ", " ++ b) xs
    foldr1' f xs = case xs of { [] -> ""; _ -> foldr1 f xs }

zoomAt :: Double -> Double -> Double -> World -> World
zoomAt f mx my w =
  let (wx, wy) = toWorld (wCx w) (wCy w) (wHalf w) mx my
      h = clampv (wHalf w * f) 1e-4 50
  in w { wHalf = h, wCx = wx - h * (2 * (mx - vx) / vs - 1), wCy = wy - h * (2 * (my - vy) / vs - 1), wRow = 0 }

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (MouseButton LeftButton) Down _ _
    | inView m -> pure w { wDrag = Just (mx, my, wCx w, wCy w) }
  EventKey (MouseButton LeftButton) Up _ _ -> pure w { wDrag = Nothing }
  EventMotion _ -> pure $ case wDrag w of
    Just (x0, y0, cx, cy) -> w { wCx = cx - (mx - x0) * 2 * wHalf w / vs, wCy = cy - (my - y0) * 2 * wHalf w / vs, wRow = 0 }
    Nothing -> w
  EventKey (MouseButton WheelDown) Down _ _ | inView m -> pure (zoomAt 1.25 mx my w)
  EventKey (MouseButton WheelUp) Down _ _ | inView m -> pure (zoomAt 0.8 mx my w)
  EventKey (SpecialKey KeyUp) Down _ _ -> pure (zoomAt 0.7 (vx + vs / 2) (vy + vs / 2) w)
  EventKey (SpecialKey KeyDown) Down _ _ -> pure (zoomAt (1 / 0.7) (vx + vs / 2) (vy + vs / 2) w)
  EventKey (SpecialKey KeyRight) Down _ _ -> pure (newNet4 w { wSd = clampv (wSd w + 0.4) 0.4 6 })
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure (newNet4 w { wSd = clampv (wSd w - 0.4) 0.4 6 })
  EventKey (Char c) Down _ _
    | c `elem` "01234" -> pure (newNet4 w { wMode = ord c - ord '0' })
    | c == 'n' || c == 'N' -> pure (newNet4 w { wSeed = wSeed w + 1 })
    | c == 'z' || c == 'Z' -> pure w { wCx = 0, wCy = 0, wHalf = 1, wRow = 0 }
    | c == 's' || c == 'S' -> saveSvg "cppn" env (draw env w) >> pure w
  _ -> pure w
  where
    m = mouseP env
    mx = realToFrac (fst m)
    my = realToFrac (snd m)

-- ---------- やってみよう ----------
-- 1. 1（sin だけ）、2（ガウスだけ）、3（tanh だけ）、4（絶対値だけ）でくらべよう。それぞれどんな模様の「くせ」がある？
-- 2. → で重みを大きくすると、模様はどう細かくなる？ ← で小さくすると？
-- 3. ↑ で 100 倍までズームしよう。細部はどこまでつづく？ sin が多いと？
-- 4. ★ 入力に新しい座標（例：角度 atan2 y x）を足すには、cppnLayers の最初の列をどう変える？（4 → 5 入力）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let tiny = Cppn [CLayer (U.fromList [1, 0, 0, 0]) (U.fromList [0]) 4 1, CLayer (U.fromList [2, -1, 0]) (U.fromList [-1, -1, -1]) 1 3] 1 1
      o = cppnEval tiny (pi / 6) 0
      sg v = 1 / (1 + exp (negate v))
      (inr, cnt) = withSeed 41 $ do
        cp <- cppnMake hid4 nl4 3
        foldlR (\(ok, c) _ -> do
                  x <- rndRange (-50) 50
                  y <- rndRange (-50) 50
                  let vs' = U.toList (cppnEval cp x y)
                  pure (ok && all (\v -> v >= 0 && v <= 1) vs', c + length vs')) (True, 0 :: Int) [1 .. 1000 :: Int]
      fp s = let c = withSeed s (cppnMake hid4 nl4 1.6) in hashQ (hNums (concat [ U.toList (cppnEval c (i2d k / 25 - 1) (sin (i2d k))) | k <- [0 .. 49 :: Int] ]))
      cq = withSeed 42 (cppnMake hid4 nl4 1.6)
      a = cppnEval cq 0.3137 (-0.2718)
      same = and [ near (outAt b 0) (outAt a 0) 1e-12 && near (outAt b 2) (outAt a 2) 1e-12
                 | h <- [1, 0.01, 0.0001], let (x, y) = toWorld 0.3137 (-0.2718) h (vx + vs / 2) (vy + vs / 2), let b = cppnEval cq x y ]
  in [ ("手計算：sin(π/6) = 0.5 → 出力 (σ(1), σ(−0.5), σ(0)) = (0.7311, 0.3775, 0.5)", near (outAt o 0) (sg 1) 1e-12 && near (outAt o 1) (sg (-0.5)) 1e-12 && near (outAt o 2) 0.5 1e-12)
     , ("4 つの活性化：sin(π/2) = 1、ガウス(0) = 1、tanh(0) = 0、絶対値(0.25) = −0.5（どれも −1〜1）", near (actOf 0 (pi / 2)) 1 1e-9 && near (actOf 1 0) 1 1e-9 && near (actOf 2 0) 0 1e-9 && near (actOf 3 0.25) (-0.5) 1e-9 && near (actOf 1 50) (-1) 1e-9)
     , ("出力はいつも 0〜1（遠くの座標をふくむ 1000 点 × 3 色 = " ++ show cnt ++ "）", inr && cnt == 3000)
     , ("同じ種 → 同じ重み → 同じ色（50 点の指紋）、ちがう種 → ちがう", fp 5 == fp 5 && fp 5 /= fp 6)
     , ("ズーム 1 倍・100 倍・1 万倍で、画面の中心の色は同じ点の式の値（解像度に関係ない）", same) ]

-- ==================================================
-- ここから下は「進化の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする。p5.js 版で Float32Array に入れる値は f32 で同じように丸める
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（温室：深い緑の地、ミントの白い文字、蘭の紫とひまわりの黄色）
type RGB = (Float, Float, Float)

bgc, ink, orc, sun, mint, coral, sky, dimc, panelc, linec, gridc :: RGB
bgc = (14, 26, 20)                            -- 背景（深い緑）
ink = (232, 246, 236)                         -- 文字（ミントがかった白）
orc = (214, 130, 232)                         -- 蘭の紫
sun = (255, 204, 64)                          -- ひまわりの黄色
mint = (120, 220, 170)
coral = (255, 120, 100)
sky = (120, 186, 250)
dimc = (146, 176, 158)
panelc = (22, 40, 31)
linec = (52, 84, 66)
gridc = (20, 36, 28)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- 0〜255 の小数を画素の 1 バイトに（p5.js の pixels と同じく、丸めてはさむ）
w8 :: Double -> Word8
w8 v = if isNaN v then 0 else fromIntegral (max 0 (min 255 (round v :: Int)))

-- Float32Array に入れたときと同じ丸め（単精度）
f32 :: Double -> Double
f32 v = realToFrac (realToFrac v :: Float)

-- 深い緑の地にうすい点（p5.js 版の greenBoard）
board :: Env -> Picture
board env = Pictures
  [ Color (col bgc) (rectTL 0 0 (envW env) (envH env))
  , Color (col gridc) (Pictures [ circleAt x y 3 | x <- takeWhile (< envW env) [20, 60 ..], y <- takeWhile (< envH env) [20, 60 ..] ]) ]

-- 選んだものの枠（p5.js 版の frameSel：少し外側に、太さ sw）
frameSel :: Float -> Float -> Float -> Float -> RGB -> Float -> Picture
frameSel x y w h c sw = Color (col c) (frameTL sw (x - 2) (y - 2) (w + 4) (h + 4))

-- 枠つきの暗い長方形（中身だけ）
panelFill :: Float -> Float -> Float -> Float -> Picture
panelFill x y w h = Color (col panelc) (rectTL x y w h)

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

-- 0〜n−1 の i について順に（速いループ）
loopN :: Int -> (Int -> ST s ()) -> ST s ()
loopN n f = go 0 where go !i = when (i < n) (f i >> go (i + 1))
{-# INLINE loopN #-}

-- +v.toFixed(d)（小数 d けたに丸めた数）
fixedN :: Int -> Double -> Double
fixedN d v = if not (isFin v) then 0 else let n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer
                                              r = fromRational (fromIntegral n / 10 ^ d) :: Double
                                          in if v < 0 then negate r else r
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
-- ---- 指紋（ハッシュ）：数の列を 1e-6 に丸めた整数にして FNV-1a で混ぜる（同じ遺伝子なら同じ指紋。p5.js 版の hashQ）
data HV = HN !Double | HS String | HA [HV]

hashQ :: HV -> String
hashQ v0 = let h = feed 2166136261 v0
               s = showHex h ""
           in replicate (8 - length s) '0' ++ s
  where
    mix :: Word32 -> Int -> Word32
    mix h b = (h `xor` fromIntegral b) * 16777619
    feed :: Word32 -> HV -> Word32
    feed h v = case v of
      HA xs -> mix (foldl' feed h xs) 59
      HS s -> foldl' (\a c -> mix a (ord c)) h s
      HN x -> let q0 = floorI (x * 1e6 + 0.5)
                  go a q k = if k >= (4 :: Int) then a else go (mix a (q `mod` 256)) (q `div` 256) (k + 1)
              in go h q0 0

-- 数の列の指紋
hNums :: [Double] -> HV
hNums = HA . map HN

hVec :: U.Vector Double -> HV
hVec = hNums . U.toList
-- ---- 色の道具：t（0〜1）→ やわらかい色（コサインの配色）。どれも 0〜1
type C3 = (Double, Double, Double)

cosPal :: Double -> Double -> C3
cosPal t ph = let a = 2 * pi * (0.75 * t + ph)
              in (0.52 + 0.43 * cos a, 0.52 + 0.43 * cos (a - 1.0), 0.52 + 0.43 * cos (a - 2.0))   -- 位相を少しずつずらした 3 本の波

-- 画素の色（0〜255 の 3 バイト）
type Px = (Word8, Word8, Word8)

-- 0〜1 の RGB を画素に（p5.js 版の putRGB と同じ丸め）
pxOf01 :: Double -> Double -> Double -> Px
pxOf01 r g b = (w8 (255 * clampv r 0 1), w8 (255 * clampv g 0 1), w8 (255 * clampv b 0 1))

-- 画素の並び（左上から）を w × h の絵にして、左上 (x, y)・幅 dw・高さ dh に広げて置く（p5.js の image）
imgPic :: Float -> Float -> Float -> Float -> Int -> Int -> (Int -> Int -> Px) -> Picture
imgPic x y dw dh iw ih f =
  if iw <= 0 || ih <= 0 then Blank
  else Translate (x + dw / 2) (y + dh / 2) (Scale (dw / i2f iw) (negate dh / i2f ih) (keptBitmap iw ih f))

-- 作っておいて何コマも使う画像のために、画素のバイト列を覚えておく表（SVG 保存で中身を取り出せるように）
keepTable :: IORef [(BitmapData, B.ByteString)]
keepTable = unsafePerformIO (newIORef [])
{-# NOINLINE keepTable #-}

keptBitmap :: Int -> Int -> (Int -> Int -> Px) -> Picture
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
  in bs `seq` Bitmap (keepBitmap bd bs)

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
  Bitmap bd -> Bitmap (touchBitmap bd)
  Translate a b q -> Translate a b (keepPic q)
  Scale a b q -> Scale a b (keepPic q)
  Rotate a q -> Rotate a (keepPic q)
  Color c q -> Color c (keepPic q)
  Pictures qs -> Pictures (map keepPic qs)
  _ -> p

-- 0〜1 の RGB の配列（w × h × 3）を絵に
rgbPic :: Float -> Float -> Float -> Float -> Int -> Int -> U.Vector Double -> Picture
rgbPic x y dw dh iw ih v =
  if U.length v < iw * ih * 3 then Blank
  else imgPic x y dw dh iw ih (\i j -> let o = 3 * (j * iw + i) in pxOf01 (U.unsafeIndex v o) (U.unsafeIndex v (o + 1)) (U.unsafeIndex v (o + 2)))
-- 0〜1 の RGB の配列を、一度だけ絵にしておく（中心が原点、幅 iw・高さ ih。placePic で置く）
unitPic :: Int -> Int -> U.Vector Double -> Picture
unitPic iw ih v = imgPic 0 0 (i2f iw) (i2f ih) iw ih (\i j -> let o = 3 * (j * iw + i) in if o + 2 < U.length v then pxOf01 (U.unsafeIndex v o) (U.unsafeIndex v (o + 1)) (U.unsafeIndex v (o + 2)) else (0, 0, 0))

-- unitPic の絵を、左上 (x, y)・幅 w・高さ h に置く
placePic :: Float -> Float -> Float -> Float -> Int -> Int -> Picture -> Picture
placePic x y w h iw ih p = Translate x y (Scale (w / i2f iw) (h / i2f ih) (keepPic p))
-- ---- CPPN：(x, y, r, 1) → 隠れ層（ノードごとに sin・ガウス・tanh・絶対値）→ RGB（0〜1）
data CLayer = CLayer { clW :: !(U.Vector Double), clA :: !(U.Vector Int), clIn, clOut :: !Int }
data Cppn = Cppn { cpL :: [CLayer], cpHid, cpNl :: !Int }

actOf :: Int -> Double -> Double              -- どれも −1〜1
actOf k v = case k of
  0 -> sin v
  1 -> exp (negate v * v) * 2 - 1
  2 -> tanh v
  _ -> min 1 (abs v) * 2 - 1

-- hid 個 × nl 層。重みは正規分布 × sd
cppnMake :: Int -> Int -> Double -> R Cppn
cppnMake hid nl sd = do
  ls <- go 0 4
  pure (Cppn ls hid nl)
  where
    go l nin | l > nl = pure []
             | otherwise = do
                 let nout = if l == nl then 3 else hid
                 w <- replicateR (nout * nin) (fmap (* sd) randn)
                 a <- if l == nl then pure (replicate nout (-1)) else replicateR nout (rndInt 4)
                 rest <- go (l + 1) nout
                 pure (CLayer (U.fromList w) (U.fromList a) nin nout : rest)

-- 各層の出力（最後が [r, g, b]）
cppnLayers :: Cppn -> Double -> Double -> [U.Vector Double]
cppnLayers cp x y = go (U.fromList [x, y, hypot x y * 1.4, 1]) (cpL cp)
  where
    go _ [] = []
    go v (ly : rest) =
      let nin = clIn ly
          w = clW ly
          o = U.generate (clOut ly) $ \j ->
                let s = sumK 0 0
                    sumK !acc i = if i >= nin then acc else sumK (acc + U.unsafeIndex w (j * nin + i) * U.unsafeIndex v i) (i + 1)
                    a = U.unsafeIndex (clA ly) j
                in if a < 0 then 1 / (1 + exp (negate s)) else actOf a s
      in o : go o rest

cppnEval :: Cppn -> Double -> Double -> U.Vector Double
cppnEval cp x y = lastOr U.empty (cppnLayers cp x y)

-- 中心 (cx, cy)、半分の幅 half の正方形を n × n で、行 j0〜j1−1 だけ（RGB 0〜1、単精度）
cppnRows :: Cppn -> Int -> Double -> Double -> Double -> Int -> Int -> U.Vector Double
cppnRows cp n cx cy half j0 j1 = U.fromListN ((j1 - j0) * n * 3) (concat
  [ [f32 (outAt c 0), f32 (outAt c 1), f32 (outAt c 2)] | j <- [j0 .. j1 - 1], i <- [0 .. n - 1]
  , let c = cppnEval cp (cx + half * (i2d (2 * i + 1) / i2d n - 1)) (cy + half * (i2d (2 * j + 1) / i2d n - 1)) ])

-- 層ごとの重みと活性化をまとめた数の列（指紋用）
cppnNums :: Cppn -> HV
cppnNums cp = HA [ hNums (U.toList (clW ly) ++ map i2d (U.toList (clA ly))) | ly <- cpL cp ]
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
-- arr の i 番目を x = xOf i に。長いときは間引いて 600 点まで
drawCurveX :: G -> [Double] -> Color -> Float -> (Int -> Double) -> Picture
drawCurveX g arr c sw xOf =
  let n = length arr
      stride = max 1 ((n + 599) `div` 600)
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


-- 多角形を長方形 (x0, y0)〜(x1, y1) の中だけに切る（p5.js 版の clip のかわり。サザーランド–ホッジマン法）
clipPoly :: Float -> Float -> Float -> Float -> [(Float, Float)] -> [(Float, Float)]
clipPoly x0 y0 x1 y1 ps0 = foldl' clipEdge ps0 [(\(x, _) -> x - x0), (\(x, _) -> x1 - x), (\(_, y) -> y - y0), (\(_, y) -> y1 - y)]
  where
    clipEdge ps f = case ps of
      [] -> []
      _ -> concat (zipWith (edge f) ps (drop 1 ps ++ take 1 ps))
    edge f a b =
      let da = f a
          db = f b
          cut = let t = da / (da - db) in (fst a + t * (fst b - fst a), snd a + t * (snd b - snd a))
      in if da >= 0 then (if db >= 0 then [a] else [a, cut]) else (if db >= 0 then [cut] else [])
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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col mint else col coral)

-- 相対誤差 |a − b| / max(1e-6, |a| + |b|)（勾配の照合）
relErr :: Double -> Double -> Double
relErr a b = abs (a - b) / max 1e-6 (abs a + abs b)
