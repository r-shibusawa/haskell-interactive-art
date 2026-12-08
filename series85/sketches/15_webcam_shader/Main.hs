-- ============================================
-- 15 カメラ映像をシェーダーで 📷 ─ カメラの画像をテクスチャとしてシェーダーに渡すと、画素ごとに「どこの色を読むか」「読んだ色をどう変えるか」を
-- 自由に決められる。読む位置を sin の波でずらす（ゆがみ）、色を n 段にまとめる（ポスタリゼーション）、距離関数の形の中だけ映す（切り抜き）。
-- カメラが使えないときは、種から作った自作の模様をテクスチャにする
-- Haskell 版はカメラを 160 × 120 画素で受け取り（Art.Device）、画面は CPU で 7 × 7 画素のマスごとに計算する
-- 操作：1 波でゆがめる / 2 ポスタリゼーション / 3 距離関数で切り抜く / 4 全部 ／ ↑↓ 段の数 ／ ← → 波の強さ ／
--       マウス 切り抜きの位置 ／ C カメラ ⇔ 模様 ／ N 模様の種 ／ S 保存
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
import Data.Word (Word8, Word32)
import Numeric (floatToDigits, showHex)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import GHC.Clock (getMonotonicTime)
import qualified Data.ByteString as B
import qualified Data.ByteString.Unsafe as BU
amps :: [Double]
amps = [0, 0.004, 0.01, 0.02, 0.035]          -- ★ 波の強さ

cellPx :: Int
cellPx = 7                                    -- ★ 画面を何画素ずつのマスで計算するか

texW, texH :: Int
texW = 160                                    -- テクスチャ（カメラと模様）の大きさ。横:縦 = 4:3
texH = 120

fxNames :: [String]
fxNames = [ "wave warp: read position + strength (sin, cos)", "posterize: colours in n steps"
          , "cut out with a distance function: camera only inside", "all together" ]

-- 自作の模様の 1 つの形：円か帯、位置 x y（640 × 480 の画用紙の上）、大きさ s、向き a、色の番号 c
data Shape = Shape { shCircle :: !Bool, shX, shY, shS, shA :: !Double, shC :: !Int } deriving (Eq, Show)

data World = World
  { wCam    :: Maybe Camera
  , wLive   :: !Bool                          -- いまカメラの映像を使っているか
  , wUseCam :: !Bool                          -- C で切りかえ
  , wTex    :: !(U.Vector Word8)              -- テクスチャ（RGB、上の行から）
  , wPat    :: !(U.Vector Word8)              -- 自作の模様
  , wFx     :: !Int
  , wLevels :: !Int
  , wAmp    :: !Int
  , wSeed   :: !Int
  , wTime   :: !Double
  , wMoved  :: !Bool
  , wTest   :: [(String, Bool)] }

world0 :: World
world0 = let p = patternTex 7 in World Nothing False True p p 3 4 2 7 0 False []

main :: IO ()
main = runSketch (sketch "85-15 Webcam shader" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      cam <- startCamera texW texH             -- カメラ（使えないときは模様のまま）
      pure world0 { wCam = Just cam, wTest = selfTest }
  , skStep  = step
  , skDraw  = draw
  , skEvent = event }

-- ---- 自作の模様の中身（円と帯の列）。乱数を決まった順に引く
patternSpec :: Int -> [Shape]
patternSpec sd = withSeed sd (replicateR 14 (do
  u <- rnd
  x <- rndRange 0 640
  y <- rndRange 0 480
  s <- rndRange 30 150
  a <- rndRange 0 pi
  c <- rndInt 4
  pure (Shape (u < 0.6) x y s a c)))

-- 模様を画素に塗る（640 × 480 の画用紙を 4 分の 1 で。縦のグラデーションの上に、不透明さ 210/255 の形を順に重ねる）
patternTex :: Int -> U.Vector Word8
patternTex sd = U.concatMap (\(r, g, b) -> U.fromList [r, g, b]) (U.generate (texW * texH) px)
  where
    shapes = patternSpec sd
    pal = [(64, 222, 255), (255, 178, 64), (184, 154, 255), (232, 238, 250)] :: [C3]
    al = 210 / 255
    px k =
      let (j, i) = k `divMod` texW
          x = i2d i * 4 + 2
          y = i2d j * 4 + 2
          bg = (10 + y * 0.06, 16 + y * 0.08, 40 + y * 0.12)
          inside q = if shCircle q then sdDisk (x - shX q) (y - shY q) (shS q / 2) <= 0
                     else let dx = x - shX q                               -- 帯：角の丸い長方形（はば 2s、高さ 20）を −a 回した座標で
                              dy = y - shY q
                              ca = cos (shA q)
                              sa = sin (shA q)
                          in abs (dx * sa - dy * ca) <= 10 && abs (dx * ca + dy * sa) <= shS q
                               && sdSeg (dx * ca + dy * sa) (dy * ca - dx * sa) (10 - shS q) 0 (shS q - 10) 0 <= 10
          (r, g, b) = foldl' (\c q -> if inside q then mix3 c (at' pal (shC q) (0, 0, 0)) al else c) bg shapes
          w8 v = fromIntegral (max 0 (min 255 (jsRound v))) :: Word8
      in (w8 r, w8 g, w8 b)

posterJS :: Double -> Int -> Double
posterJS v n = min (floorD (v * i2d n)) (i2d n - 1) / (i2d n - 1)

coverUvJS :: Double -> Double -> Double -> Double -> V2   -- 画面をすき間なくおおうように、テクスチャの読む位置を決める
coverUvJS sx sy scrAsp texAsp =
  let k = scrAsp / texAsp
  in if k > 1 then (sx, (sy - 0.5) / k + 0.5) else ((sx - 0.5) * k + 0.5, sy)

cutD :: Double -> Double -> Double -> Double -> Double   -- 切り抜きの形：円と角の丸い四角を、なめらかな min でつなぐ
cutD x y cx cy = softMin (sdDisk (x - cx) (y - cy) 0.45) (sdRect (x - cx - 0.55) (y - cy + 0.3) 0.3 0.18 - 0.05) 0.25

-- ---- シェーダーの main と同じ式（u, v は vUv：左下が 0）
camShade :: Int -> Int -> U.Vector Word8 -> Int -> Int -> Double -> Double -> V2 -> Double -> Double -> C3
camShade gw gh tex fx levels amp tm (cx, cy) = \u v ->
  let s0x = u
      s0y = 1 - v                                            -- vTex（上が 0）
      wv = fx == 0 || fx == 3
      s1x = clampv (if wv then s0x + amp * sin (s0y * 22 + tm * 2) else s0x) 0 1     -- 波でゆがめる
      s1y = clampv (if wv then s0y + amp * cos (s0x * 17 + tm * 1.6) else s0y) 0 1
      (tx, ty) = coverUvJS s1x s1y scrAsp (4 / 3)
      c0 = texel tx ty
      c1 = if fx == 1 || fx == 3 then let (a, b, c) = c0 in (posterJS a levels, posterJS b levels, posterJS c levels) else c0   -- n 段にまとめる
      px = (u - 0.5) * scrAsp * 2.4
      py = (v - 0.5) * 2.4
      d = cutD px py cx cy
      (l0, l1, l2) = c1
      lum = l0 * 0.299 + l1 * 0.587 + l2 * 0.114
      outside = sc3 (0.75 + 0.25 * sin (120 * py)) (mix3 (0.03, 0.05, 0.15) (0.15, 0.4, 0.6) lum)   -- 外は暗い青のしま
      c2 = mix3 outside c1 (1 - smoothStep (-0.005) 0.005 d)
      c3 = mix3 c2 (1, 0.7, 0.3) (1 - smoothStep 0 edgeW (abs d))                                  -- 切り抜きのふち
  in if fx == 2 || fx == 3 then c3 else c1
  where
    scrAsp = i2d gw / i2d gh
    edgeW = max 0.012 (0.8 * 2.4 / i2d gh)                   -- ふちの太さ（画面の 1 マスより細くしない）
    texel tx ty =
      let i = max 0 (min (texW - 1) (floorI (tx * i2d texW)))
          j = max 0 (min (texH - 1) (floorI (ty * i2d texH)))
          o = 3 * (j * texW + i)
          g k = fromIntegral (U.unsafeIndex tex (o + k)) / 255
      in if U.length tex < texW * texH * 3 then (0, 0, 0) else (g 0, g 1, g 2)

cutCenter :: Env -> World -> V2
cutCenter env w
  | not (wMoved w) = (-0.3, 0.1)
  | otherwise = let (mx, my) = mouseP env
                    u = envH env / 2.4
                in (realToFrac ((clampF' mx 0 (envW env) - envW env / 2) / u), realToFrac ((envH env / 2 - clampF' my 0 (envH env)) / u))

step :: Env -> Float -> World -> IO World
step _ dt w = do
  live <- maybe (pure False) camLive (wCam w)
  let useLive = wUseCam w && live
  tex <- case wCam w of
    Just cam | useLive -> do
      f <- cameraFrame cam                     -- カメラの映像（Art.Device が左右反転ずみ = 鏡のように）
      pure (if B.length f >= texW * texH * 3 then U.generate (texW * texH * 3) (BU.unsafeIndex f) else wPat w)
    _ -> pure (wPat w)
  pure w { wTime = wTime w + realToFrac dt, wLive = useLive, wTex = tex }

draw :: Env -> World -> Picture
draw env w =
  let (gw, gh) = gridSize env cellPx
      fn = camShade gw gh (wTex w) (wFx w) (wLevels w) (at' amps (wAmp w) 0) (wTime w) (cutCenter env w)
      ht = envH env
  in Pictures
       [ shadeFull env cellPx fn
       , view env
           [ hudTitle env 760 "Webcam shader: change where to read and the colour read"
               "1 wave / 2 posterize / 3 cut out / 4 all | up/down steps | left/right wave | mouse: cut-out position | C camera <-> pattern | N pattern seed | S save"
           , hudPanel 20 (ht - 126) 640 96 215
           , hudNote (show (wFx w + 1) ++ ". " ++ at' fxNames (wFx w) "") 36 (ht - 96) ink 15
           , hudNote ("steps n = " ++ show (wLevels w) ++ "   wave = " ++ jsNum (at' amps (wAmp w) 0) ++ "   texture: "
                      ++ (if wLive w then "camera (" ++ show texW ++ " x " ++ show texH ++ ")"
                          else "own pattern (seed " ++ show (wSeed w) ++ ")" ++ (if wUseCam w then ": waiting for camera / none" else ""))) 36 (ht - 70) (if wLive w then grn else amb) 14
           , hudNote "Every effect only changes where a pixel reads or what it does with the colour" 36 (ht - 46) dimc 14
           , drawSelfTest env (wTest w) ] ]

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventMotion _ -> pure w { wMoved = True }
  EventKey (SpecialKey KeyUp) Down _ _ -> pure w { wLevels = min 8 (wLevels w + 1) }
  EventKey (SpecialKey KeyDown) Down _ _ -> pure w { wLevels = max 2 (wLevels w - 1) }
  EventKey (SpecialKey KeyRight) Down _ _ -> pure w { wAmp = min (length amps - 1) (wAmp w + 1) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure w { wAmp = max 0 (wAmp w - 1) }
  EventKey (Char c) Down _ _
    | c >= '1' && c <= '4' -> pure w { wFx = fromEnum c - fromEnum '1' }
    | c == 'c' || c == 'C' -> pure w { wUseCam = not (wUseCam w) }
    | c == 'n' || c == 'N' -> let p = patternTex (wSeed w + 1) in pure w { wSeed = wSeed w + 1, wPat = p, wTex = if wLive w then wTex w else p }
    | c == 's' || c == 'S' -> saveSvg "camera_shader" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 2 で段の数を 2 にすると、写真がポスターのようになる。n を 8 にすると？
-- 2. camShade の波 sin (s0y * 22 + …) の 22 を 5 にすると、ゆがみの細かさが変わる
-- 3. cutD の形を 04・05 の距離関数で自分の形にしよう（例：sdTriEq を足す）
-- 4. c1 の (a, b, c) を (b, c, a) のように入れかえる行を足してみよう

-- ---- 自己テスト（同じ式で）
selfTest :: [(String, Bool)]
selfTest =
  let vals = [ i2d i / 1000 | i <- [0 .. 1000 :: Int] ]
      lv = and [ length (foldr (\q acc -> if q `elem` acc then acc else q : acc) [] (map (`posterJS` n) vals)) == n | n <- [2 .. 8] ]
      idem = and [ posterJS q n == q && q >= 0 && q <= 1 | n <- [2 .. 8], v <- vals, let q = posterJS v n ]
      trials = withSeed 1515 (mapM (\i -> do
        sx <- rnd
        sy <- rnd
        t <- rndRange 0 50
        scr <- rndRange 0.5 2.5
        tex <- rndRange 0.5 2.5
        pure (i, sx, sy, t, scr, tex)) [0 .. 1999 :: Int])
      waveOk = and [ sqrt (wx * wx + wy * wy) <= amp * sqrt 2 + 1e-15 && abs wx <= amp && abs wy <= amp
                   | (i, sx, sy, t, _, _) <- trials, let amp = at' amps (i `mod` length amps) 0
                   , let wx = amp * sin (sy * 22 + t * 2), let wy = amp * cos (sx * 17 + t * 1.6) ]
      cover = and [ c0 >= 0 && c0 <= 1 && c1 >= 0 && c1 <= 1 && near ((d0 - c0) * tex / ((e1 - c1) * 1)) scr 1e-9
                  | (_, sx, sy, _, scr, tex) <- trials, let (c0, c1) = coverUvJS sx sy scr tex
                  , let (d0, _) = coverUvJS (sx + 0.01) sy scr tex, let (_, e1) = coverUvJS sx (sy + 0.01) scr tex ]
      cutOk = cutD 0.2 0.1 0.2 0.1 < 0 && cutD 3 1 0.2 0.1 > 0 && lipschitzOk (\x y -> cutD x y 0.2 0.1) 2000 1.5 151
      pa = patternSpec 3
      pb = patternSpec 3
      pc = patternSpec 4
      probe = renderProbe (camShade 8 6 (patternTex 7) 3 4 0.01 1 (-0.3, 0.1))
  in [ ("ポスタリゼーション：0〜1 の 1001 個の値が、ちょうど n 種類（n = 2〜8）の 0〜1 の値になる", lv)
     , ("ポスタリゼーションを 2 回かけても 1 回と同じ（もう段になっている）", idem)
     , ("波のずれは、どの位置・時刻でも縦横それぞれ「強さ」以下（2000 点）", waveOk)
     , ("画面をおおう読む位置は 0〜1 の中で、画像の縦横比をゆがめない（2000 通りの画面と画像の形）", cover)
     , ("切り抜きの形：中心は中（距離 < 0）、遠くは外（距離 > 0）、ふちは 1-リプシッツ（2000 組）", cutOk)
     , ("カメラがないときの模様：同じ種なら同じ中身、ちがう種ならちがう", pa == pb && pa /= pc)
     , ("CPU の描画関数（シェーダーの代わり）が、模様のテクスチャから画用紙 8 × 6 の全部の画素を有限の色で塗った（真っ黒ではない）", probe) ]

-- ==================================================
-- ここから下は「シェーダーの道具」（中身は読まなくても OK。消さないでね）
-- Haskell にはシェーダー（GPU）がないので、p5.js 版の「JS 版の同じ式」を CPU で画素ごとに計算し、
-- 粗い画素の絵（pixelImage）にして拡大する。座標は p5.js 版と同じ（左上が原点、y は下向き）、
-- シェーダーの uv は左下が (0, 0)、右上が (1, 1)。計算は Double（倍精度）、描くときだけ Float
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列
-- ==================================================
-- ---- 色と小さな道具（夜のスクリーン：濃い紺の地に明るい文字、アクセントは電気のシアンと温かいアンバー）
type RGB = (Float, Float, Float)

bgc, ink, cyn, amb, grn, coral, lilac, dimc, panelc, linec :: RGB
bgc = (9, 13, 32)                             -- 背景（濃い紺）
ink = (232, 238, 250)                         -- 文字（白に近い）
cyn = (64, 222, 255)
amb = (255, 178, 64)
grn = (110, 226, 160)
coral = (255, 112, 112)
lilac = (184, 154, 255)
dimc = (150, 162, 196)
panelc = (12, 18, 42)
linec = (60, 76, 124)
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

-- GLSL と同じ名前・同じ定義の関数（p5.js 版の JS 版と同じ式）
type C3 = (Double, Double, Double)            -- 色（0〜1）。GLSL の vec3

fract1 :: Double -> Double                    -- GLSL の fract
fract1 x = x - floorD x

floorD :: Double -> Double                    -- GLSL の floor（小数のまま。NaN なら 0）
floorD x
  | abs x < 1e15 = fromIntegral (floor x :: Int)
  | isNaN x = 0
  | otherwise = x

modGL :: Double -> Double -> Double           -- GLSL の mod（負の数でも 0〜y）
modGL x y = x - y * floorD (x / y)

mixv :: Double -> Double -> Double -> Double  -- GLSL の mix
mixv a b t = a + (b - a) * t

mix3 :: C3 -> C3 -> Double -> C3
mix3 (a1, a2, a3) (b1, b2, b3) t = (mixv a1 b1 t, mixv a2 b2 t, mixv a3 b3 t)

sc3 :: Double -> C3 -> C3
sc3 k (a, b, c) = (k * a, k * b, k * c)

add3c :: C3 -> C3 -> C3
add3c (a1, a2, a3) (b1, b2, b3) = (a1 + b1, a2 + b2, a3 + b3)

stepFn :: Double -> Double -> Double          -- GLSL の step
stepFn e x = if x < e then 0 else 1

smoothStep :: Double -> Double -> Double -> Double   -- GLSL の smoothstep
smoothStep e0 e1 x = let t = clampv ((x - e0) / (e1 - e0)) 0 1 in t * t * (3 - 2 * t)

signD :: Double -> Double                     -- Math.sign
signD v = if v > 0 then 1 else if v < 0 then -1 else v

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

-- ---- 2D の距離関数（符号つき：外 +、中 −、ふち 0）
sdDisk :: Double -> Double -> Double -> Double                    -- 円
sdDisk x y r = sqrt (x * x + y * y) - r

sdRect :: Double -> Double -> Double -> Double -> Double          -- 四角（半分の幅 bx、半分の高さ by）
sdRect x y bx by =
  let qx = abs x - bx
      qy = abs y - by
      ox = max qx 0
      oy = max qy 0
  in sqrt (ox * ox + oy * oy) + min (max qx qy) 0

sdSeg :: Double -> Double -> Double -> Double -> Double -> Double -> Double   -- 線分 a〜b（太さ 0）
sdSeg x y ax ay bx by =
  let pax = x - ax
      pay = y - ay
      bax = bx - ax
      bay = by - ay
      h = clampv ((pax * bax + pay * bay) / (bax * bax + bay * bay + 1e-12)) 0 1
      dx = pax - bax * h
      dy = pay - bay * h
  in sqrt (dx * dx + dy * dy)

sdTriEq :: Double -> Double -> Double -> Double                   -- 正三角形（上向き、半分の辺 r）
sdTriEq x0 y0 r =
  let k = sqrt 3
      x1 = abs x0 - r
      y1 = y0 + r / k
      (x2, y2) = if x1 + k * y1 > 0 then ((x1 - k * y1) / 2, (-k * x1 - y1) / 2) else (x1, y1)
      x3 = x2 - clampv x2 (-2 * r) 0
  in negate (sqrt (x3 * x3 + y2 * y2)) * signD y2

softMin :: Double -> Double -> Double -> Double  -- なめらかな min：差が k より小さいところだけ、角を丸めて少し下げる（いちばん下げても k/4）
softMin a b k
  | k <= 1e-6 = min a b
  | otherwise = let h = max (k - abs (a - b)) 0 / k in min a b - h * h * k * 0.25

opSub :: Double -> Double -> Double           -- b から a を引く
opSub a b = max (negate a) b

repeatCoord :: Double -> Double -> Double     -- 間隔 c でくり返す（−c/2〜c/2 に戻す）
repeatCoord x c = x - c * floorD (x / c + 0.5)

rot2 :: Double -> Double -> Double -> V2
rot2 x y a = let c = cos a
                 s = sin a
             in (c * x - s * y, s * x + c * y)

foldPolar :: Double -> Double -> Double -> V2  -- n 回の回転対称 + 鏡：角度を 0〜π/n にたたむ
foldPolar x y n =
  let sec = 2 * pi / n
      a0 = atan2 y x
      a = abs (modGL (a0 + sec * 0.5) sec - sec * 0.5)
      r = sqrt (x * x + y * y)
  in (r * cos a, r * sin a)

-- ---- 距離関数の性質「1-リプシッツ」：2 点の距離の値の差は、2 点の間の長さを超えない |d(p) − d(q)| ≤ |p − q|
lipschitzOk :: (Double -> Double -> Double) -> Int -> Double -> Int -> Bool   -- 種つきの乱数で nPairs 組（近い組と遠い組をまぜる）
lipschitzOk fn nPairs spread sd = withSeed (if sd == 0 then 12345 else sd) (go 0 True)
  where
    go i ok
      | i >= nPairs = pure ok
      | otherwise = do
          px <- rndRange (-spread) spread
          py <- rndRange (-spread) spread
          r <- if odd i then rndRange 0 0.05 else rndRange 0 spread
          a <- rndRange 0 (2 * pi)
          let qx = px + r * cos a
              qy = py + r * sin a
              lhs = abs (fn px py - fn qx qy)
              rhs = hypot (px - qx) (py - qy)
          go (i + 1) (ok && lhs <= rhs + 1e-9)

-- ---- CPU の「シェーダー」：画面を k × k 画素のマスに分け、マスのまん中の uv で式を計算して塗る
-- fn u v → 色（0〜1）。u は左 0〜右 1、v は下 0〜上 1（GLSL の vUv と同じ向き）
shadeGrid :: Int -> Int -> (Double -> Double -> C3) -> Int -> Int -> (Word8, Word8, Word8)
shadeGrid gw gh fn i j =
  let (r, g, b) = fn ((i2d i + 0.5) / i2d gw) (1 - (i2d j + 0.5) / i2d gh)
  in (q8 r, q8 g, q8 b)

q8 :: Double -> Word8                         -- 0〜1 → 0〜255 に四捨五入（はみ出しと NaN は切りつめ。8 ビットの画面と同じ）
q8 v = if isNaN v then 0 else fromIntegral (floorI (clampv v 0 1 * 255 + 0.5))

-- 画面いっぱい（gloss の座標でまん中に置く）。k = 1 マスの画素数
shadeFull :: Env -> Int -> (Double -> Double -> C3) -> Picture
shadeFull env k fn =
  let (gw, gh) = gridSize env k
  in Scale (envW env / i2f gw) (envH env / i2f gh) (pixelImage gw gh 1 (shadeGrid gw gh fn))

gridSize :: Env -> Int -> (Int, Int)
gridSize env k = (max 8 (ceiling (envW env / i2f k)), max 6 (ceiling (envH env / i2f k)))

-- p5.js 座標の左上 (x, y)、大きさ w × h に、gw × gh 画素の絵を拡大して置く（view の中で使う）
shadeAt :: Float -> Float -> Float -> Float -> Int -> Int -> (Double -> Double -> C3) -> Picture
shadeAt x y w h gw gh fn =
  Translate (x + w / 2) (y + h / 2) (Scale (w / i2f gw) (negate h / i2f gh) (pixelImage gw gh 1 (shadeGrid gw gh fn)))

-- 少しずつ描く絵（レイマーチングは重いので、1 フレームに数行ずつ計算して、ためておく）
data Prog = Prog { pgW :: !Int, pgH :: !Int, pgRow :: !Int, pgDone :: !Bool, pgBuf :: !(U.Vector Word8) }

progNew :: Int -> Int -> Prog
progNew w h = Prog w h 0 False (U.replicate (w * h * 3) 0)

-- 上から 1 行ずつ、ms ミリ秒たつまで計算する（少なくとも 1 行。最後まで行ったら上に戻って描き直す）
-- fn i j は画素 (i, j)（上が j = 0）の色。pgRow pg == 0 のときが新しい 1 枚の始まり
progStep :: Double -> (Int -> Int -> C3) -> Prog -> IO Prog
progStep ms fn pg
  | w <= 0 || h <= 0 = pure pg
  | otherwise = do
      t0 <- getMonotonicTime
      mb <- U.thaw (pgBuf pg)
      let row j = forM_ [0 .. w - 1] (\i -> do
                    let (a, b, c) = fn i j
                        o = 3 * (j * w + i)
                    UM.unsafeWrite mb o (q8 a)
                    UM.unsafeWrite mb (o + 1) (q8 b)
                    UM.unsafeWrite mb (o + 2) (q8 c))
          go j = do
            row j
            t <- getMonotonicTime
            if j + 1 >= h || (t - t0) * 1000 >= ms then pure (j + 1) else go (j + 1)
      r1 <- go (pgRow pg)
      buf <- U.unsafeFreeze mb
      pure pg { pgRow = if r1 >= h then 0 else r1, pgDone = pgDone pg || r1 >= h, pgBuf = buf }
  where
    w = pgW pg
    h = pgH pg

-- 描き直しを上から始める（設定を変えたとき）
progRestart :: Prog -> Prog
progRestart pg = pg { pgRow = 0 }

-- 画面いっぱいに置く（gloss の座標）
progFull :: Env -> Prog -> Picture
progFull env pg = Scale (envW env / i2f (pgW pg)) (envH env / i2f (pgH pg)) (progImage pg)

progImage :: Prog -> Picture
progImage pg =
  let w = pgW pg
      b = pgBuf pg
  in pixelImage w (pgH pg) 1 (\i j -> let o = 3 * (j * w + i) in (U.unsafeIndex b o, U.unsafeIndex b (o + 1), U.unsafeIndex b (o + 2)))

-- 画素 (i, j) の uv（GLSL の vUv）
pixUv :: Int -> Int -> Int -> Int -> V2
pixUv w h i j = ((i2d i + 0.5) / i2d w, 1 - (i2d j + 0.5) / i2d h)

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

-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w。1 以下は細い線）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> if w <= 1 then Line pts else thickPath w pts
  _ -> Blank

-- 半透明の板（p5.js 版の hudPanel：角の丸い枠つきの四角。a = 不透明さ 0〜255）
hudPanel :: Float -> Float -> Float -> Float -> Float -> Picture
hudPanel x y w h a = Pictures [Color (colA a panelc) (rectTL x y w h), Color (col linec) (frameTL 1 x y w h)]

-- 文字（左揃え、y は文字の下の線。大きさは 14 より小さくしない）
hudNote :: String -> Float -> Float -> RGB -> Float -> Picture
hudNote s x y c sz = say s x y (max 14 sz) (col c)

-- 左上の見出しと操作の説明（うす暗い板の上に。説明は幅に合わせて折り返す）
hudTitle :: Env -> Float -> String -> String -> Picture
hudTitle env w0 t s =
  let w = min (envW env - 40) w0
      ls = wrapText (w - 30) 14 s
  in Pictures ( hudPanel 20 14 w (58 + 19 * i2f (length ls)) 200
              : say t 34 42 20 (col ink)
              : [ say ln 34 (66 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] ls ] )

-- 小さな絵を板の上に拡大して貼る（画素がわかるように、ぼかさない）
showInset :: Float -> Float -> Float -> Float -> String -> Picture -> Picture
showInset x y w h title img = Pictures [hudPanel (x - 8) (y - 30) (w + 16) (h + 40) 225, hudNote title x (y - 10) ink 14, img]

-- 背景（濃い紺）
nightBoard :: Env -> Picture
nightBoard env = Color (col bgc) (rectTL 0 0 (envW env) (envH env))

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

-- シェーダーの代わりの確認：CPU の描画関数で 8 × 6 の画用紙を塗る → 48 画素すべてが有限の色で、全部が真っ黒ではない
renderProbe :: (Double -> Double -> C3) -> Bool
renderProbe fn =
  let px = [ fn ((i2d i + 0.5) / 8) (1 - (i2d j + 0.5) / 6) | j <- [0 .. 5 :: Int], i <- [0 .. 7 :: Int] ]
      fin = [ () | (r, g, b) <- px, all isFin [r, g, b] ]
      lit = [ () | (r, g, b) <- px, q8 r > 0 || q8 g > 0 || q8 b > 0 ]
  in length fin == 48 && not (null lit)
