-- ============================================
-- 86-03 網点 ─ 印刷では、明るさ（インクの量）を「点の大きさ」で表す。1 マスの面積 s² のうち、インクの割合 v をおおう円の半径は r = s·√(v/π)。
-- カラー印刷では、シアン（1 − R）・マゼンタ（1 − G）・イエロー（1 − B）の 3 つの版を、それぞれちがう角度の格子で刷り重ねる（白い紙から光を引く）。
-- 角度をずらすのは、格子どうしが重なってできるしま模様（モアレ）を目立たなくするため（ディザで明るさを表すのはシリーズ 82 の 12 へ）
-- 1 カラー（CMY）/ 2 白黒 / 3 版を 1 枚ずつ（P で切りかえ）/ ← → 点の間隔 / ↑↓ 格子の角度 / マウス 拡大 / N 次の種 / C カメラ / S 保存（SVG）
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

iw, ih :: Int
iw = 320                                      -- ★ 元の画像の大きさ
ih = 200

cells :: [Double]
cells = [5, 6, 8, 10, 12, 16, 20]             -- ★ 点の間隔（画面の画素）の候補

angs :: [Double]
angs = [15, 75, 0]                            -- ★ シアン・マゼンタ・イエローの版の角度（度）。白黒の版は 45 度

inks :: [(Double, Double, Double)]
inks = [(0, 174, 239), (236, 0, 140), (255, 242, 0)]   -- ★ 3 色のインク

paper :: (Double, Double, Double)
paper = (250, 246, 238)

vw, vh :: Int
vw = 640                                      -- 網点の絵の大きさ（画面の画素）
vh = 400

data World = World
  { wMode  :: !Int                            -- 1 カラー、2 白黒、3 版を 1 枚
  , wPlate :: !Int                            -- 3 のときの版（0 シアン、1 マゼンタ、2 イエロー）
  , wCell  :: !Int                            -- 点の間隔の番号
  , wRot   :: !Double                         -- 格子の回転（度）
  , wSeed  :: !Int
  , wOrig  :: !Img
  , wBuf   :: !(U.Vector Word8)               -- 網点の絵（RGB の 3 つずつ、vw × vh）
  , wDots  :: !Int
  , wDirty :: !Bool
  , wLive  :: !Bool
  , wPics  :: [Picture]
  , wCam   :: !Cam
  , wTest  :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "86-03 Halftone" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure (remake world0 { wTest = selfTest })
  , skStep  = step
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = let s = makeStill 4 iw ih Nothing in World 1 0 2 0 4 s U.empty 0 True False [] camNone []

-- 画面の (x, y) → 元の画像のいちばん近い画素 → f(r, g, b)（0〜1 のインク）
sampler :: Img -> Int -> Int -> Double -> Double -> (Double -> Double -> Double -> Double) -> Double -> Double -> Double
sampler px w h sw sh f x y =
  let q = 4 * (min (h - 1) (floorI (y / sh * i2d h)) * w + min (w - 1) (floorI (x / sw * i2d w)))
  in f (byteD px q / 255) (byteD px (q + 1) / 255) (byteD px (q + 2) / 255)

-- 網点の絵（RGB の並び）と点の数
renderHalftone :: Img -> Int -> Int -> Int -> Int -> Double -> Int -> Int -> Double -> (U.Vector Word8, Int)
renderHalftone px w h sw sh s mode plate rotDeg =
  let rad = pi / 180
      swD = i2d sw
      shD = i2d sh
      layer f ang = halftoneDots (sampler px w h swD shD f) 0 0 swD shD s ang
      plates
        | mode == 2 = [(layer (\r g b -> 1 - lumOf (r * 255) (g * 255) (b * 255)) ((45 + rotDeg) * rad), (20, 18, 16))]
        | otherwise = [ (layer (\r g b -> 1 - [r, g, b] !! c) ((at' angs c 0 + rotDeg) * rad), at' inks c (0, 0, 0))   -- シアン = 1 − R、マゼンタ = 1 − G、イエロー = 1 − B
                      | c <- [0, 1, 2], mode /= 3 || c == plate ]
  in (printDots sw sh paper plates, sum (map (length . fst) plates))

remake :: World -> World
remake w =
  let (buf, n) = renderHalftone (wOrig w) iw ih vw vh (at' cells (wCell w) 8) (wMode w) (wPlate w) (wRot w)
  in w { wBuf = buf, wDots = n, wDirty = False
       , wPics = [showRGB3 vw vh buf 40 100 (i2f vw) (i2f vh), showRGBA iw ih (wOrig w) 720 100 240 150] }

step :: Env -> Float -> World -> IO World
step _ _ w = do
  live <- camGrab (wCam w)
  let w1 = case live of
             Just px -> w { wOrig = px, wDirty = True, wLive = True }
             Nothing -> w { wLive = False }
  pure (if wDirty w1 then remake w1 else w1)

draw :: Env -> World -> Picture
draw env w = view env
  ([ hudTitle env "Halftone: brightness becomes dot size; three plates at different angles"
       "1 colour (CMY)   2 black   3 one plate (P switches)   <- -> dot spacing   Up/Down screen angle   Mouse magnify   N next seed   C camera   S save"
   , at' (wPics w) 0 Blank
   , frameBox vx vy (i2f vw) (i2f vh) linec
   , note (show (wDots w) ++ " dots   spacing s = " ++ fmtN s 0 ++ " px   angle " ++ angText) vx (vy + i2f vh + 20) dimc 14
   , at' (wPics w) 1 Blank
   , frameBox rx 100 240 150 linec
   , note (if wLive w then "Original: camera" else "Original: test still life (seed " ++ show (wSeed w) ++ ")") rx 268 dimc 14
   , if U.length (wBuf w) == 3 * vw * vh
       then picRGB 80 80 (\i j -> let q = 3 * ((floor (my - 40) + j) * vw + floor (mx - 40) + i) in (wBuf w U.! q, wBuf w U.! (q + 1), wBuf w U.! (q + 2))) 980 100 240 240
       else Blank
   , frameBox 980 100 240 240 redc
   , Color (col redc) (frameTL 1 (vx + mx - 40) (vy + my - 40) 80 80)
   , note "3x zoom" 980 358 dimc 14
   , note "A circle covering the ink share v of a cell s x s:" rx y0 ink 15
   , note "pi r^2 = v s^2   ->   r = s sqrt(v / pi)" rx (y0 + 28) cyanc 17
   , note "C = 1 - R, M = 1 - G, Y = 1 - B (inks remove light from white paper)" rx (y0 + 58) dimc 14
   , note "Past v = pi/4 (about 0.785) neighbouring dots start to touch" rx (y0 + 80) dimc 14
   , note ("View: " ++ modeText) rx (y0 + 112) ink 15 ]
   ++ lines'
   ++ [ note "Screen directions" (rx + 140) (cy - 10) dimc 14
      , note "Up/Down turns all of them" (rx + 140) (cy + 12) dimc 14
      , drawSelfTest env (wTest w) ])
  where
    vx = 40
    vy = 100
    rx = 720
    y0 = 400
    s = at' cells (wCell w) 8
    (mx0, my0) = mouseP env
    insideV = mx0 > vx && mx0 < vx + i2f vw && my0 > vy && my0 < vy + i2f vh
    mx = if insideV then max 40 (min (i2f vw - 40) (mx0 - vx)) else i2f vw * 0.62
    my = if insideV then max 40 (min (i2f vh - 40) (my0 - vy)) else i2f vh * 0.6
    angText = if wMode w == 2 then fmtN (45 + wRot w) 0 ++ " deg"
              else Data.List.intercalate " / " [ fmtN (a + wRot w) 0 ++ " deg" | a <- angs ]
    modeText = case wMode w of
      1 -> "colour (3 plates)"
      2 -> "black (1 plate)"
      _ -> at' ["cyan", "magenta", "yellow"] (wPlate w) "" ++ " plate only"
    cx = rx + 60
    cy = y0 + 200
    lineAt a c = let r = d2f a * pi / 180 in Color (col c) (thickLine 3 (cx - 55 * cos r, cy + 55 * sin r) (cx + 55 * cos r, cy - 55 * sin r))
    lines' = if wMode w == 2 then [lineAt (45 + wRot w) ink]
             else [ lineAt (a + wRot w) (let (r, g, b) = k in (d2f r, d2f g, d2f b)) | (a, k) <- zip angs inks ]

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (SpecialKey KeyRight) Down _ _ -> pure (dirty w { wCell = min (length cells - 1) (wCell w + 1) })
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure (dirty w { wCell = max 0 (wCell w - 1) })
  EventKey (SpecialKey KeyUp) Down _ _ -> pure (dirty w { wRot = jsMod (wRot w + 5) 90 })
  EventKey (SpecialKey KeyDown) Down _ _ -> pure (dirty w { wRot = jsMod (wRot w + 85) 90 })
  EventKey (SpecialKey _) Down _ _ -> pure (dirty w)
  EventKey (Char c) Down _ _
    | c >= '1' && c <= '3' -> pure (dirty w { wMode = fromEnum c - fromEnum '0' })
    | c == 'p' || c == 'P' -> pure (dirty w { wPlate = (wPlate w + 1) `mod` 3 })
    | c == 'n' || c == 'N' -> pure (dirty w { wSeed = wSeed w + 1, wOrig = makeStill (wSeed w + 1) iw ih Nothing })
    | c == 'c' || c == 'C' -> do
        cam <- camToggle iw ih (wCam w)
        pure (dirty w { wCam = cam, wOrig = if camWant cam then wOrig w else makeStill (wSeed w) iw ih Nothing })
    | c == 's' || c == 'S' -> saveSvg "halftone" env (draw env w) >> pure w
    | otherwise -> pure (dirty w)
  _ -> pure w
  where dirty v = v { wDirty = True }

-- ---------- やってみよう ----------
-- 1. 3 で版を 1 枚ずつ見よう。赤い物はどの版に点が多い？
-- 2. 点の間隔を 20 にして、画面から離れて見ると？ 近づくと？
-- 3. ★ angs を全部 0 にすると、どんな模様（モアレ）が出る？
-- 4. dotRadius の √ をやめて r = s·v / 2 にすると、明るさの見え方はどう変わる？

-- ---- 自己テスト（点は自分で画素に塗って数える。ふちは 1 画素を 4 × 4 に分けて数える）
selfTest :: [(String, Bool)]
selfTest =
  let inkOf v s ang = inkCoverage 200 120 v s ang     -- 一様な明るさの面を網点にして、内側 120 × 120 のインクの割合を数える
      lv = [0.1, 0.3, 0.5, 0.7, 0.9]
      cov = map (\v -> inkOf v 10 (pi / 4)) lv
      red = imgFrom 16 (const (220, 40, 50))
      (buf, _) = renderHalftone red 4 4 200 200 8 1 0 0
      m c = sumOf [ byteD buf (3 * (y * 200 + x) + c) | y <- [40 .. 159], x <- [40 .. 159] ] / (120 * 120)
  in [ ("インクの割合 0.1 → 0.9 の 5 段階で、数えた黒の割合も増える（" ++ Data.List.intercalate " < " (map (`fmtN` 2) cov) ++ "）", and (zipWith (<) cov (drop 1 cov)))
     , ("暗い面（0.9）の黒の割合 > 明るい面（0.1）の黒の割合 × 5", at' cov 4 0 > 5 * at' cov 0 1)
     , ("点が重ならない範囲（v ≤ 0.7）では、数えた割合 ≈ v（πr² = v·s²、±0.04）", and [ near (at' cov i 9) (at' lv i 0) 0.04 | i <- [0 .. 3] ])
     , ("格子を 0° と 30° に回しても、割合はほぼ同じ（v = 0.5、±0.03）", near (inkOf 0.5 10 0) (inkOf 0.5 10 (pi / 6)) 0.03)
     , ("赤い面を 3 版で刷ると、平均の色も赤っぽい（R > G + 40、R > B + 40）", m 0 > m 1 + 40 && m 0 > m 2 + 40) ]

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
