-- ============================================
-- 81-13 読めない文字 ─ 自作の規則で「文字のようなもの」を 24 個つくり、文章のように並べる。読めないのに、文字に見える。
-- 1 文字 = 3 × 4 の点の格子の上を、となりの点へ 1〜3 歩たどる「画」を何本か。角をチャイキン法で丸めると筆記体のようになる。
-- 文字の出やすさに差をつける（1 番めの文字は 2 番めの 2 倍、3 番めの 3 倍 出る）と、本物の文章らしさが増す
-- 操作：↑↓ 画数 / ← → 曲がり方（角の丸め）/ W 文字の幅 / N 新しい文字の種 / S 画像を保存（SVG）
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

nGlyph :: Int
nGlyph = 24                                   -- ★ 文字の数

strokeRanges :: [(Int, Int)]
strokeRanges = [(1, 2), (2, 3), (3, 4)]       -- ★ 1 文字の画数の範囲

widths :: [Double]
widths = [0.45, 0.65, 0.9]                    -- ★ 文字の幅（高さ 1 に対して）

-- 文章の文字の大きさと範囲
gs :: Double
gs = 26

tx13, ty13, tw13, th13 :: Float
tx13 = 50
ty13 = 130
tw13 = 720
th13 = 600

type Glyph = [[V2]]                           -- 1 文字 = 画（折れ線）のリスト

data World = World
  { wSeed   :: !Int
  , wSr     :: !Int                           -- 画数の範囲の番号
  , wCurl   :: !Int                           -- 角を丸める回数
  , wWi     :: !Int                           -- 幅の番号
  , wGlyphs :: [Glyph]
  , wText   :: [[V2]]                         -- 文章（ならべた文字の画、文章の箱の中の座標）
  , wTest   :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "81-13 Pseudo script" (remake (World 1 1 2 1 [] [] [])))
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure (remake (World 1 1 2 1 [] [] selfTest))
  , skDraw  = draw
  , skEvent = event }

-- 乱数はいまの列から。座標は幅 w、高さ 1 の箱の中
makeGlyph :: (Int, Int) -> Int -> Double -> R Glyph
makeGlyph (s0, s1) curl w = do
  k <- rndInt (s1 - s0 + 1)
  replicateR (s0 + k) oneStroke
  where
    oneStroke = do
      cx <- rndInt 3
      cy <- rndInt 4
      steps <- fmap (1 +) (rndInt 3)
      pts <- walk steps [(cx, cy)]
      poly' <- mapM (\(qx, qy) -> do
                       jx <- rndRange (-0.04) 0.04
                       jy <- rndRange (-0.04) 0.04
                       pure (clampv ((i2d qx / 2) * w + jx) 0 w, clampv (i2d qy / 3 + jy) 0 1)) pts
      pure (chaikin poly' curl)
    -- となり（斜めもふくむ）の、まだ通っていない点へ
    walk 0 pts = pure (reverse pts)
    walk k pts@((cx, cy) : _) =
      let cand = [ (nx, ny) | dx <- [-1 .. 1], dy <- [-1 .. 1], let nx = cx + dx, let ny = cy + dy
                            , dx /= 0 || dy /= 0, nx >= 0, nx < 3, ny >= 0, ny < 4, (nx, ny) `notElem` pts ]
      in if null cand then pure (reverse pts) else do
           j <- rndInt (length cand)
           walk (k - 1 :: Int) (at' cand j (cx, cy) : pts)
    walk _ [] = pure []

makeAlphabet :: Int -> (Int, Int) -> Int -> Double -> [Glyph]
makeAlphabet s sr curl w = withSeed s (replicateR nGlyph (makeGlyph sr curl w))

-- i 番めの文字の出やすさ ∝ 1 / (i + 1)
pickGlyph :: R Int
pickGlyph = do
  u0 <- rnd
  let tot = sumOf [ 1 / i2d (i + 1) | i <- [0 .. nGlyph - 1] ]
      go u i = if i >= nGlyph then nGlyph - 1 else let u' = u - 1 / i2d (i + 1) in if u' < 0 then i else go u' (i + 1)
  pure (go (u0 * tot) 0)

-- 文章：単語（1〜6 文字）をすきまをあけて並べ、行を折り返す。段落は 2〜5 行。結果は (文字の番号, x, y)
layoutText :: Int -> Double -> Double -> Double -> [(Int, Double, Double)]
layoutText s w maxW maxH = withSeed (s * 7 + 3) $ do
  pl <- fmap (2 +) (rndInt 4)
  go 0 0 0 pl []
  where
    adv = (w + 0.3) * gs
    lineH = gs * 1.9
    go !x !y !nl !pl acc
      | y + gs > maxH = pure (reverse acc)
      | otherwise = do
          len <- fmap (1 +) (rndInt 6)
          if x > 0 && x + i2d len * adv > maxW
            then do
              let y1 = y + lineH
              (x2, y2, nl2, pl2) <- if nl + 1 >= pl
                then do { p <- fmap (2 +) (rndInt 4); pure (adv * 2, y1 + lineH * 0.6, 0 :: Int, p) }
                else pure (0, y1, nl + 1, pl)
              if y2 + gs > maxH then pure (reverse acc) else word len x2 y2 nl2 pl2 acc
            else word len x y nl pl acc
    word len x y nl pl acc = do
      gsel <- replicateR len pickGlyph
      let placed = [ (gi, x + i2d k * adv, y) | (k, gi) <- zip [0 :: Int ..] gsel ]
      go (x + i2d len * adv + adv * 0.8) y nl pl (reverse placed ++ acc)

remake :: World -> World
remake w =
  let wd = at' widths (wWi w) 0.65
      gl = makeAlphabet (wSeed w) (at' strokeRanges (wSr w) (2, 3)) (wCurl w) wd
      txt = [ [ (20 + x + qx * gs, 20 + y + qy * gs) | (qx, qy) <- p ]
            | (gi, x, y) <- layoutText (wSeed w) wd (realToFrac tw13 - 40) (realToFrac th13 - 40), p <- at' gl gi [] ]
  in w { wGlyphs = gl, wText = txt }

draw :: Env -> World -> Picture
draw env w = view env
  [ paperBoard env
  , Color (col panelc) (rectTL tx13 ty13 tw13 th13)
  , Color (col ink) (strokePolys tx13 ty13 1 1 (wText w))
  , Color (col linec) (frameTL 1 tx13 ty13 tw13 th13)
  , hudTitle env "Pseudo script: glyph-like shapes from our own rule, set like a text"
      "Up/Down strokes per glyph   Left/Right curl (corner rounding)   W glyph width   N new glyph seed   S save image"
  -- ---- 右：文字の一覧（出やすい順）
  , panelBox rx ry 430 (4 * (cs + 26) + 20)
  , Pictures [ Pictures [ Color (col gridc) (frameTL 1 x y (f2 wd * sc + 8) (sc + 8))
                        , Color (col (if i < 3 then redc else ink)) (strokePolys (x + 4) (y + 4) sc 2.2 gl)
                        , memo (show (i + 1)) x (y + sc + 22) dimc 14 ]
             | (i, gl) <- zip [0 :: Int ..] (wGlyphs w), let x = rx + 18 + i2f (i `mod` 6) * 68, let y = ry + 18 + i2f (i `div` 6) * (cs + 26) ]
  , memo ("strokes " ++ show s0 ++ "-" ++ show s1 ++ "   corner rounding " ++ show (wCurl w) ++ "x") rx ty ink 15
  , memo ("width " ++ jsNum wd ++ "   seed " ++ show (wSeed w)) rx (ty + 20) ink 15
  , memo ("glyph hash " ++ hex8 (hashPolys (concat (wGlyphs w)))) rx (ty + 44) dimc 14
  , memo "rule: on a 3 x 4 dot grid, strokes" rx (ty + 72) dimc 14
  , memo "walk 1-3 steps to neighbouring dots;" rx (ty + 90) dimc 14
  , memo "jitter +-0.04, then round the corners" rx (ty + 108) dimc 14
  , memo "red = frequent glyphs (no. 1 appears" rx (ty + 134) redc 14
  , memo "24 times as often as no. 24)" rx (ty + 152) redc 14
  , drawSelfTest env (wTest w) ]
  where
    rx = 810
    ry = 130
    cs = 64
    sc = 52
    ty = ry + 4 * (cs + 26) + 50
    wd = at' widths (wWi w) 0.65
    (s0, s1) = at' strokeRanges (wSr w) (2, 3)

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (MouseButton _) _ _ _ -> pure w
  EventKey (Char c) Down _ _ | c == 's' || c == 'S' -> saveSvg ("pseudo_script_" ++ show (wSeed w)) env (draw env w) >> pure w
  EventKey key Down _ _ -> pure $ remake $ case key of
    SpecialKey KeyUp -> w { wSr = min (length strokeRanges - 1) (wSr w + 1) }
    SpecialKey KeyDown -> w { wSr = max 0 (wSr w - 1) }
    SpecialKey KeyRight -> w { wCurl = min 4 (wCurl w + 1) }
    SpecialKey KeyLeft -> w { wCurl = max 0 (wCurl w - 1) }
    Char c | c == 'w' || c == 'W' -> w { wWi = (wWi w + 1) `mod` length widths }
           | c == 'n' || c == 'N' -> w { wSeed = wSeed w + 1 }
    _ -> w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 角の丸め 0 回と 3 回で、書体の雰囲気はどう変わる？ 画数を 1〜2 にすると？
-- 2. 格子を 3 × 4 から 2 × 5 にすると、どんな文字に見える？（makeGlyph の 3 と 4 を変える）
-- 3. pickGlyph の出やすさを全部同じにすると、文章らしさは変わる？
-- 4. 文字の下に、ときどき「点」や「線」をつける規則を足してみよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let a = makeAlphabet 4 (2, 3) 2 0.65
      b = makeAlphabet 4 (2, 3) 2 0.65
      c = makeAlphabet 5 (2, 3) 2 0.65
      p = [(0, 0), (1, 0.3), (0.2, 1), (0.9, 0.8)]
      q = chaikin p 1
      q3 = chaikin p 3
      pts = [ (wd, pt) | sr <- strokeRanges, cu <- [0 .. 3], wd <- widths, g <- makeAlphabet 9 sr cu wd, st <- g, pt <- st ]
      cnt = length pts
      inside = all (\(wd, (x, y)) -> not (x < -1e-12 || x > wd + 1e-12 || y < -1e-12 || y > 1 + 1e-12)) pts
      hs = foldr (\g acc -> let h = hashPolys g in if h `elem` acc then acc else h : acc) [] a
      ct = U.accum (+) (U.replicate nGlyph (0 :: Int)) [ (i, 1) | i <- withSeed 77 (replicateR 20000 pickGlyph) ]
      c0 = U.unsafeIndex ct 0
      c1 = U.unsafeIndex ct 1
      ratio = i2d c0 / i2d c1
  in [ ("同じ種なら同じ 24 文字（指紋が同じ）、種を変えると違う", length a == nGlyph && hashPolys (concat a) == hashPolys (concat b) && hashPolys (concat a) /= hashPolys (concat c))
     , ("チャイキン法：両端の点はそのまま、点の数は n → 2(n − 1) + 2、3 回で 4 → 8 → 16 → 32", headOr (1, 1) q == (0, 0) && lastOr (0, 0) q == (0.9, 0.8) && length q == 2 * 3 + 2 && length q3 == 32 && near (fst (at' q 1 (0, 0))) 0.25 1e-15 && near (snd (at' q 1 (0, 0))) 0.075 1e-15)
     , ("どの設定でも、文字の線はすべて文字の箱（幅 w × 高さ 1）の中（" ++ show cnt ++ " 点）", inside && cnt > 1000)
     , ("24 文字はどれも違う形（指紋が 24 個）", length hs == nGlyph)
     , ("文字の出やすさ：20000 文字で 1 番めは 2 番めの約 2 倍（" ++ fmtN ratio 2 ++ "、± 15%）、24 番めの 10 倍以上", near ratio 2 0.3 && c0 > 10 * U.unsafeIndex ct (nGlyph - 1)) ]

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
