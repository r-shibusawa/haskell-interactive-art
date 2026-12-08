-- ============================================
-- 81-15 カメラ画像をプロッタの線で 📷 ─ カメラの画像を 80 × 60 の明るさにして、暗いところほど線を重ねる（ハッチング）。
-- 暗さが 0.2 を超えたら横線、0.4 で縦線、0.6 で右下がり、0.8 で右上がりの斜線を足す。線はペンプロッタで描ける「直線の集まり」。
-- 線の総延長と、ペンプロッタ（秒速 40 mm、1 px = 0.25 mm として）で描くのにかかる時間を表示する。カメラがないときは自作の静物画
-- 操作：C カメラ ⇔ 自作の静物画 / ↑↓ 線の間隔 / F 止める / N 静物の並びを変える / S 画像を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortBy)
import Data.Ord (comparing)
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32)
import Numeric (floatToDigits, showHex)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import qualified Data.ByteString as B
import qualified Data.ByteString.Unsafe as BU
gw15, gh15 :: Int
gw15 = 80                                     -- ★ 小さくした画像の大きさ
gh15 = 60

levels :: [Double]
levels = [0.2, 0.4, 0.6, 0.8]                 -- ★ 線を足す暗さのしきい値（横・縦・右下がり・右上がり）

dirs :: [Double]
dirs = [0, 90, 45, 135]                       -- 線の向き（度）

spaces :: [Double]
spaces = [5, 7, 10, 14]                       -- ★ 線の間隔（px）

px15, py15, pw15, ph15 :: Float
px15 = 40
py15 = 120
pw15 = 640
ph15 = 480

data World = World
  { wCam    :: Maybe Camera
  , wUseCam :: !Bool
  , wFrozen :: !Bool
  , wSp     :: !Int
  , wSeed   :: !Int
  , wGray   :: !(U.Vector Double)             -- いまの明るさ（80 × 60、0〜1）
  , wStill  :: !(U.Vector Double)             -- 自作の静物画
  , wHatch  :: [[V2]]                         -- ハッチングの線（線分）
  , wLen    :: !Double                        -- 線の総延長
  , wCamOk  :: !Bool
  , wTest   :: [(String, Bool)] }

world0 :: World
world0 = let st = stillLife 1 in rehatch (World Nothing True False 1 1 st st [] 0 False [])

main :: IO ()
main = runSketch (sketch "81-15 Webcam plotter" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      cam <- startCamera gw15 gh15             -- 80 × 60 に縮めて左右反転した映像（ART_TEST のときは開かない）
      pure world0 { wCam = Just cam, wTest = selfTest }
  , skStep  = step
  , skDraw  = draw
  , skEvent = event }

-- 自作の静物画（明るさ 0〜1）：うすい壁と机、球、箱、細長い瓶。並びは種で少し変わる
stillLife :: Int -> U.Vector Double
stillLife s = withSeed s $ do
  bx <- rndRange 0.18 0.32
  sx <- rndRange 0.45 0.6
  vx <- rndRange 0.7 0.85
  sr <- rndRange 0.12 0.17
  pure (U.generate (gw15 * gh15) (\idx ->
    let (j, i) = idx `divMod` gw15
        u = (i2d i + 0.5) / i2d gw15
        v = (i2d j + 0.5) / i2d gh15
        b0 = if v < 0.62 then 0.85 - 0.25 * v else 0.55 + 0.3 * (v - 0.62)                     -- 壁と机
        b1 = if u > bx - 0.12 && u < bx + 0.12 && v > 0.4 && v < 0.7 then (if u < bx + 0.05 then 0.45 else 0.25) else b0   -- 箱（正面と横の面）
        b2 = if u > bx - 0.12 && u < bx + 0.05 && v > 0.34 && v <= 0.4 then 0.7 else b1      -- 箱の上の面
        dx = (u - sx) / sr
        dy = (v - (0.62 - sr * 1.2)) / (sr * 1.33)
        b3 = if dx * dx + dy * dy < 1
               then let nz = sqrt (1 - dx * dx - dy * dy) in clampv (0.08 + 0.85 * max 0 (-0.5 * dx - 0.5 * dy + 0.7 * nz)) 0 1   -- 球（左上から光）
               else b2
        b4 = if abs (u - vx) < 0.045 * (if v > 0.3 then 1 else 0.5) && v > 0.18 && v < 0.66 then 0.15 + 0.3 * max 0 ((vx - u) / 0.045) else b3   -- 瓶
        b5 = if v > 0.62 && v < 0.67 && abs (u - sx) < sr * 0.9 then min b4 0.35 else b4     -- 球の影
    in clampv b5 0 1))

-- カメラ → 80 × 60 の明るさ（0〜1）。映像が本当に来ているときだけ
grabGray :: Bool -> B.ByteString -> Maybe (U.Vector Double)
grabGray live fr
  | not live || B.length fr < gw15 * gh15 * 3 = Nothing
  | otherwise = Just (U.generate (gw15 * gh15) (\k -> let q = 3 * k in (byte q + byte (q + 1) + byte (q + 2)) / 765))
  where byte q = fromIntegral (BU.unsafeIndex fr q) :: Double

darkAt :: U.Vector Double -> Double -> Double -> Double -> Double -> Double
darkAt g x y w h =
  let i = max 0 (min (gw15 - 1) (floorI ((x / w) * i2d gw15)))
      j = max 0 (min (gh15 - 1) (floorI ((y / h) * i2d gh15)))
  in 1 - U.unsafeIndex g (j * gw15 + i)

-- ハッチング：向きごとに、間隔 sp の平行線を枠（0〜w, 0〜h）で切り、線にそって 2 px ごとに暗さを調べ、しきい値を超えた区間だけ線にする
hatchLines :: U.Vector Double -> Double -> Double -> Double -> [[V2]]
hatchLines g w h sp = concat [ oneDir k | k <- [0 .. 3 :: Int] ]
  where
    rr = hypot w h / 2
    cx = w / 2
    cy = h / 2
    oneDir k =
      let a = (at' dirs k 0 * pi) / 180
          ux = cos a
          uy = sin a
          nx = negate uy
          ny = ux
          lev = at' levels k 1
          os = takeWhile (<= rr) (iterate (+ sp) (negate (i2d (floorI (rr / sp))) * sp + (if odd k then sp / 2 else 0)))
      in concat [ runs lev sg | o <- os, Just sg <- [clipBox (cx + nx * o - ux * rr) (cy + ny * o - uy * rr) (cx + nx * o + ux * rr) (cy + ny * o + uy * rr) w h] ]
    runs lev (x1, y1, x2, y2) =
      let len = hypot (x2 - x1) (y2 - y1)
          n = max 1 (ceiling (len / 2)) :: Int
          pt t = (x1 + (x2 - x1) * t, y1 + (y2 - y1) * t)
          onAt i = i <= n && let t = i2d (min i n) / i2d n
                                 (x, y) = pt t
                             in darkAt g (min x (w - 1e-9)) (min y (h - 1e-9)) w h > lev
          go i run acc
            | i > n + 1 = reverse acc
            | otherwise =
                let on = onAt i
                in if on && run < 0 then go (i + 1) i acc
                   else if not on && run >= 0
                     then let t0 = i2d run / i2d n
                              t1 = i2d (i - 1) / i2d n
                          in go (i + 1) (-1) (if t1 > t0 then [pt t0, pt t1] : acc else acc)
                     else go (i + 1) run acc
      in go 0 (-1) []

-- 線分を枠 0〜w, 0〜h で切る（リャン＝バースキー法）
clipBox :: Double -> Double -> Double -> Double -> Double -> Double -> Maybe (Double, Double, Double, Double)
clipBox x1 y1 x2 y2 w h =
  let dx = x2 - x1
      dy = y2 - y1
      pq = [(negate dx, x1), (dx, w - x1), (negate dy, y1), (dy, h - y1)]
      go [] u0 u1 = Just (u0, u1)
      go ((p, q) : rest) u0 u1
        | abs p < 1e-12 = if q < 0 then Nothing else go rest u0 u1
        | p < 0 = go rest (max u0 (q / p)) u1
        | otherwise = go rest u0 (min u1 (q / p))
  in case go pq 0 1 of
       Just (u0, u1) | u0 < u1 -> Just (x1 + u0 * dx, y1 + u0 * dy, x1 + u1 * dx, y1 + u1 * dy)
       _ -> Nothing

rehatch :: World -> World
rehatch w = let hl = hatchLines (wGray w) (realToFrac pw15) (realToFrac ph15) (at' spaces (wSp w) 7) in w { wHatch = hl, wLen = polysLen hl }

-- 4 コマに 1 回、画像を取り直して線を計算
step :: Env -> Float -> World -> IO World
step env _ w
  | wFrozen w || envFrame env `mod` 4 /= 1 = pure w
  | otherwise = do
      cam <- case wCam w of
        Just c | wUseCam w -> do
          live <- camLive c
          fr <- if live then cameraFrame c else pure B.empty
          pure (grabGray live fr)
        _ -> pure Nothing
      pure (rehatch w { wCamOk = cam /= Nothing, wGray = maybe (wStill w) id cam })

draw :: Env -> World -> Picture
draw env w = view env
  [ paperBoard env
  , hudTitle env "Webcam plotter: the darker, the more line directions are layered"
      "C camera <-> our still life   Up/Down line spacing   F freeze   N rearrange the still life   S save image   (works without a camera, with the still life)"
  , Color white (rectTL px15 py15 pw15 ph15)
  , Color (col ink) (strokePolys px15 py15 1 1 (wHatch w))
  , Color (col linec) (frameTL 1 px15 py15 pw15 ph15)
  , memo (if wCamOk w then "camera image" else if wUseCam w then "no camera: our own still life (C to switch)" else "our own still life (seed " ++ show (wSeed w) ++ ", N rearranges)")
         px15 (py15 + ph15 + 22) (if wCamOk w then teal else ink) 14
  -- ---- 右：もとの明るさ（小さく）と数
  , memo "original brightness (80 x 60)" rx 138 ink 14
  , Translate (rx + i2f gw15 * cs / 2) (148 + i2f gh15 * cs / 2) (Scale 1 (-1) (pixelImage gw15 gh15 cs (\i j ->
      let v = fromIntegral (c8 (255 * f2 (U.unsafeIndex (wGray w) (j * gw15 + i)))) in (v, v, v))))
  , memo ("lines: " ++ show (length (wHatch w))) rx ty ink 16
  , memo ("total length " ++ fmtN (wLen w) 0 ++ " px = " ++ fmtN ((wLen w * 0.25) / 1000) 2 ++ " m") rx (ty + 26) ink 16
  , memo "(1 px = 0.25 mm)" rx (ty + 46) dimc 14
  , memo ("plotter time ~ " ++ show (floorI (sec / 60)) ++ " min " ++ show (jsRound (sec - 60 * i2d (floorI (sec / 60)))) ++ " s") rx (ty + 72) redc 15
  , memo "(40 mm/s, pen-up moves not counted)" rx (ty + 92) dimc 14
  , memo ("line spacing " ++ jsNum (at' spaces (wSp w) 7) ++ " px" ++ (if wFrozen w then "  (frozen)" else "")) rx (ty + 118) ink 15
  , Pictures [ Pictures [ Color (col ink) (lineW 2 (x - 12 * cos a, y - 12 * sin a) (x + 12 * cos a, y + 12 * sin a))
                        , memo ("dark > " ++ jsNum t) (x + 18) (y + 5) dimc 14 ]
             | (k, t) <- zip [0 :: Int ..] levels, let x = rx + 10 + i2f k * 128, let y = ty + 156, let a = f2 ((at' dirs k 0 * pi) / 180) ]
  , memo "darker -> more directions overlap (4 levels)" rx (ty + 196) dimc 14
  , drawSelfTest env (wTest w) ]
  where
    rx = 720
    cs = 4
    sec = (wLen w * 0.25) / 40
    ty = 148 + i2f gh15 * cs + 40

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (MouseButton _) _ _ _ -> pure w
  EventKey key Down _ _ -> do
    let w1 = case key of
          Char c | c == 'c' || c == 'C' -> w { wUseCam = not (wUseCam w) }
                 | c == 'f' || c == 'F' -> w { wFrozen = not (wFrozen w) }
                 | c == 'n' || c == 'N' -> w { wSeed = wSeed w + 1, wStill = stillLife (wSeed w + 1) }
          SpecialKey KeyUp -> w { wSp = min (length spaces - 1) (wSp w + 1) }
          SpecialKey KeyDown -> w { wSp = max 0 (wSp w - 1) }
          _ -> w
        redo = not (wFrozen w1) || key `elem` [SpecialKey KeyUp, SpecialKey KeyDown, Char 'n', Char 'N']
    case key of
      Char c | c == 's' || c == 'S' -> saveSvg "webcam_plotter" env (draw env w)
      _ -> pure ()
    pure (if redo then rehatch w1 else w1)
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 線の間隔を 5 px と 14 px でくらべよう。総延長とプロッタの時間はどれくらい変わる？
-- 2. ★ levels を [0.1, 0.3, 0.5, 0.7] にすると、絵は明るくなる？ 暗くなる？
-- 3. 線を直線ではなく、少し波打たせてみよう（手で描いたような線に）
-- 4. stillLife に自分の形（三角の屋根、カップなど）を足そう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let w = 400
      h = 300
      sp = 10
      flat b = U.replicate (gw15 * gh15) b
      nH = length [ () | o <- takeWhile (<= 250) (iterate (+ sp) (negate (i2d (floorI (250 / sp))) * sp)), o >= -h / 2, o <= h / 2 ]   -- 横線の本数
      ls = [ polysLen (hatchLines (flat (1 - d)) w h sp) | d <- [0.1, 0.3, 0.5, 0.7, 0.9] ]
      a = stillLife 3
      b = stillLife 3
      c = stillLife 4
      hl = hatchLines a w h 7
      inside = length hl > 50 && all (all (\(x, y) -> x >= -1e-9 && x <= w + 1e-9 && y >= -1e-9 && y <= h + 1e-9)) hl
  in [ ("白（暗さ 0）なら線は 0 本", null (hatchLines (flat 1) w h sp))
     , ("一様な暗さ 0.3 なら横線だけで、総延長 = 横線の本数 " ++ show nH ++ " × 幅 " ++ jsNum w ++ "（閉じた式、1e-6）", near (polysLen (hatchLines (flat 0.7) w h sp)) (i2d nH * w) 1e-6 && nH > 20)
     , ("一様な暗さを 0.1 → 0.3 → … → 0.9 と上げると、総延長は 0 から段ごとに増える", headOr 1 ls == 0 && and (zipWith (\p q -> q > p + 1000) ls (drop 1 ls)) && at' ls 4 0 > 2 * i2d nH * w)
     , ("自作の静物画：同じ種なら同じ（指紋が同じ）、種を変えると違う、明るさはすべて 0〜1", hashNums (U.toList a) == hashNums (U.toList b) && hashNums (U.toList a) /= hashNums (U.toList c) && U.all (\v -> v >= 0 && v <= 1) a)
     , ("静物画のハッチング：線（" ++ show (length hl) ++ " 本）の端はすべて枠の中、同じ画像なら同じ線", inside && hashPolys hl == hashPolys (hatchLines b w h 7)) ]

-- ==================================================
-- ここから下は「ペンと方眼紙の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（方眼紙とペン：うすいクリーム色の紙、紺に近い黒のインク、プロッタの赤と青緑）
type RGB = (Float, Float, Float)

bgc, ink, redc, teal, ochre, plum, skyb, dimc, panelc, linec, gridc :: RGB
bgc = (246, 243, 234)                         -- 紙の色
ink = (30, 36, 58)                            -- インク（紺に近い黒）
redc = (206, 58, 46)                           -- プロッタの赤
teal = (14, 122, 126)                         -- 青緑
ochre = (190, 132, 20)
plum = (118, 70, 140)
skyb = (52, 110, 190)
dimc = (98, 104, 120)
panelc = (252, 250, 244)
linec = (178, 188, 202)
gridc = (218, 228, 238)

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

-- ---- 絵の「指紋」：折れ線の座標を 1e-6 に丸めた整数から作る 32 ビットのハッシュ（同じ種 → 同じ指紋）
hashMix :: Word32 -> Word32 -> Word32
hashMix h v = (h `xor` v) * 16777619

-- 1 つの数を混ぜる：round(x × 1e6) の下の 32 ビットと上の部分
hashNum :: Word32 -> Double -> Word32
hashNum h x =
  let v = if isFin x then floor (x * 1e6 + 0.5) :: Integer else 0
      lo = fromIntegral (v `rem` 4294967296) :: Word32
      hi = fromIntegral (v `div` 4294967296) :: Word32
  in hashMix (hashMix h lo) hi

hashPolys :: [[V2]] -> Word32
hashPolys = foldl' (\h p -> foldl' (\h1 (x, y) -> hashNum (hashNum h1 x) y) (hashMix h (fromIntegral (length p))) p) 2166136261

hashNums :: [Double] -> Word32
hashNums = foldl' hashNum 2166136261

hex8 :: Word32 -> String
hex8 h = let s = showHex h "" in replicate (8 - length s) '0' ++ s

-- ---- 折れ線の道具：折れ線 = 点 (x, y) のリスト。絵 = 折れ線のリスト（ペンを下ろして、動かして、上げる）
polyLen :: [V2] -> Double
polyLen p = sumOf [ hypot (x1 - x0) (y1 - y0) | ((x0, y0), (x1, y1)) <- zip p (drop 1 p) ]

polysLen :: [[V2]] -> Double
polysLen ps = sumOf (map polyLen ps)

-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w。1 以下は細い線）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> if w <= 1 then Line pts else thickPath w pts
  _ -> Blank

-- 折れ線をまとめて描く：位置 (ox, oy)、倍率 sc、太さ w
strokePolys :: Float -> Float -> Float -> Float -> [[V2]] -> Picture
strokePolys ox oy sc w ps = Pictures [ polyline w [ (ox + sc * f2 x, oy + sc * f2 y) | (x, y) <- p ] | p <- ps ]

-- 角を丸める（チャイキン法）：各辺を 1/4 と 3/4 で切る。両端の点はそのまま
chaikin :: [V2] -> Int -> [V2]
chaikin p it
  | it <= 0 || length p < 3 = p
  | otherwise =
      let q = [ c | ((ax, ay), (bx, by)) <- zip p (drop 1 p), c <- [(0.75 * ax + 0.25 * bx, 0.75 * ay + 0.25 * by), (0.25 * ax + 0.75 * bx, 0.25 * ay + 0.75 * by)] ]
      in chaikin (take 1 p ++ q ++ [lastOr (0, 0) p]) (it - 1)

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- 紙にうすい方眼（20 px ごと。100 px ごとの線は濃く）
paperBoard :: Env -> Picture
paperBoard env =
  let w = envW env
      h = envH env
      xs = [ i2f k * 20 | k <- [0 .. floor (w / 20) :: Int] ]
      ys = [ i2f k * 20 | k <- [0 .. floor (h / 20) :: Int] ]
      strong v = (round v :: Int) `mod` 100 == 0
  in Pictures [ Color (col bgc) (rectTL 0 0 w h)
              , Color (colA 120 gridc) (Pictures ([ Line [(x, 0), (x, h)] | x <- xs, not (strong x) ] ++ [ Line [(0, y), (w, y)] | y <- ys, not (strong y) ]))
              , Color (col gridc) (Pictures ([ Line [(x, 0), (x, h)] | x <- xs, strong x ] ++ [ Line [(0, y), (w, y)] | y <- ys, strong y ])) ]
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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col teal else col redc)
