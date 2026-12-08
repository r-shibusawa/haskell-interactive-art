-- ============================================
-- 12 ネットワークが好む模様 ─ ランダムな（学習していない）3 層の畳み込みネットワーク（3 → 8 → 8 → 6 チャンネル、だんだん広い範囲を見る）。
-- 最後の層の 1 つのチャンネル（ユニット）を選び、その反応が大きくなるように、入力の画像そのものを勾配で少しずつ変える（活性化の最大化）。
-- すると、そのユニットが「好きな」模様が画像に浮かび上がる。ディープドリーム（2015）のしくみを小さくしたおもちゃ版。
-- 本物は大量の写真で学習したネットワークを使うので、目や動物のような形が出る。ここは学習していないので、出てくるのは縞や網目
-- 入口では「まわりの平均との差」だけを見るので、一様な色では反応できない → 模様が出てくる
-- 操作：1〜6 ユニットを選ぶ / M 画像全体の平均 ⇄ 中心の 1 点 / I 始めの画像（静物 / 灰色のノイズ） / N 新しいネットワーク（種）
--       スペース 止める・動かす / S 保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
{-# OPTIONS_GHC -O2 #-}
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

n12 :: Int
n12 = 40                                      -- ★ 画像の大きさ（40 × 40）

lr12 :: Double
lr12 = 0.004                                  -- ★ 1 回に画素を動かす大きさ（勾配を平均の大きさで割ってから）

smooth12 :: Int
smooth12 = 4                                  -- ★ 勾配をぼかす回数（多いほど大きな模様）

chs12, dil12 :: [Int]
chs12 = [3, 8, 8, 6]                          -- ★ 各層のチャンネル数
dil12 = [1, 2, 4]                             -- ★ 見る間隔（だんだん広く）

everyFrames :: Int
everyFrames = 2                               -- ★ 何コマに 1 回、1 歩上るか（p5.js 版は 1 コマ 6 ms のあいだ何歩でも）

data World = World
  { wSeed, wUnit, wMode, wInit, wIt :: !Int
  , wRun   :: !Bool
  , wNet   :: [Conv]
  , wX     :: !(U.Vector Double)
  , wAct   :: [Double]
  , wStart :: Picture
  , wTest  :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "87-12 Dream patterns" (restart12 False world0))
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure (restart12 False world0) { wTest = selfTest }
  , skStep  = \env _ w -> pure (if envFrame env `mod` everyFrames == 0 then step w else w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World 1 0 0 0 0 True [] U.empty [] Blank []

netMake12 :: R [Conv]
netMake12 = mapM (\l -> convMake (at' chs12 l 3) (at' chs12 (l + 1) 3) 1.2) [0, 1, 2]

-- 3 × 3 の重みつきの和（端はつながる）。足す順は p5.js 版と同じ（上の行から、左から）
stencil3 :: (Int -> Double) -> U.Vector Double -> Int -> Int -> U.Vector Double
stencil3 wt x n c = let nn = n * n in U.generate (c * nn) $ \q ->
  let (k, p) = q `divMod` nn
      (j, i) = p `divMod` n
      row dy = let r = k * nn + ((j + dy + n) `mod` n) * n
                   im = (i - 1 + n) `mod` n
                   ip = (i + 1) `mod` n
               in (r + im, r + i, r + ip)
      (a1, a2, a3) = row (-1)
      (b1, b2, b3) = row 0
      (c1, c2, c3) = row 1
      v t = U.unsafeIndex x t
      t dy dx = wt dy * wt dx
  in ((((((((0 + t (-1) (-1) * v a1) + t (-1) 0 * v a2) + t (-1) 1 * v a3) + t 0 (-1) * v b1) + t 0 0 * v b2) + t 0 1 * v b3) + t 1 (-1) * v c1) + t 1 0 * v c2) + t 1 1 * v c3

-- 3 × 3 の平均（端はつながる）
box3 :: U.Vector Double -> Int -> Int -> U.Vector Double
box3 x n c = U.map (/ 9) (stencil3 (const 1) x n c)

-- 1-2-1 のぼかし（向きを逆にしない）
blur121 :: U.Vector Double -> Int -> Int -> U.Vector Double
blur121 x n c = U.map (/ 16) (stencil3 (\d -> if d == 0 then 2 else 1) x n c)

-- 入口：まわりの平均との差（一様な色には反応しない）
highPass :: U.Vector Double -> Int -> U.Vector Double
highPass x n = U.zipWith (\v b -> 2 * (v - b)) x (box3 x n 3)

fwd12 :: [Conv] -> U.Vector Double -> Int -> [U.Vector Double]
fwd12 net x n = scanl (\f (cv, d) -> U.map tanh (convFwd cv f n n d)) (highPass x n) (zip net dil12)

-- ユニット u の反応：画像全体の平均（md 0）か、中心の 1 点（md 1）
objective :: [U.Vector Double] -> Int -> Int -> Int -> Double
objective fs n u md =
  let nn = n * n
      f = at' fs 3 U.empty
  in if md == 1 then outAt f (u * nn + (n `div` 2) * n + n `div` 2)
     else foldl' (\s p -> s + outAt f (u * nn + p)) 0 [0 .. nn - 1] / i2d nn

-- 反応と、画素についての勾配（手で書いた逆伝播）
actGrad :: [Conv] -> U.Vector Double -> Int -> Int -> Int -> (Double, U.Vector Double)
actGrad net x n u md =
  let fs = fwd12 net x n
      nn = n * n
      d0 = U.generate (at' chs12 3 6 * nn) (\q -> if md == 1 then (if q == u * nn + (n `div` 2) * n + n `div` 2 then 1 else 0)
                                                  else if q `div` nn == u then 1 / i2d nn else 0)
      d = foldl' (\dd l -> let f = at' fs (l + 1) U.empty
                               dz = U.zipWith (\v q -> v * (1 - q * q)) dd f
                           in convBwd (at' net l (Conv U.empty U.empty 0 0)) dz n n (at' dil12 l 1)) d0 [2, 1, 0]
      b = box3 d n 3                          -- 入口（highPass）の逆伝播：3 × 3 の平均は左右対称なので、同じ計算でよい
  in (objective fs n u md, U.zipWith (\v bb -> 2 * (v - bb)) d b)

-- 1 歩：勾配を 1-2-1 で何回かならし、平均の大きさで割って、上る向きへ（画素は 0〜1）
ascend :: [Conv] -> U.Vector Double -> Int -> Int -> Int -> Double -> (Double, U.Vector Double)
ascend net x n u md lr =
  let (a, g) = actGrad net x n u md
      sm = foldl' (\s _ -> blur121 s n 3) g [1 .. smooth12]
      m = U.foldl' (\s v -> s + abs v) 0 sm / i2d (U.length x) + 1e-12
  in (a, U.zipWith (\v s -> clampv (v + (lr * s) / m) 0 1) x sm)

-- 始めの画像：自作の静物か、灰色のノイズ
startImg :: Int -> Int -> R (U.Vector Double)
startImg k n = if k == 0
  then let rgb = stillLife n n 0 in pure (U.generate (3 * n * n) (\q -> let (c, p) = q `divMod` (n * n) in outAt rgb (3 * p + c)))
  else fmap U.fromList (replicateR (3 * n * n) (fmap (\r -> clampv (0.5 + 0.1 * r) 0 1) randn))

restart12 :: Bool -> World -> World
restart12 keepNet w =
  let net = if keepNet then wNet w else withSeed (wSeed w) netMake12
      x = withSeed (wSeed w + 77) (startImg (wInit w) n12)
  in w { wNet = net, wX = x, wStart = unitPic n12 n12 (chwToRgb x n12 n12), wAct = [], wIt = 0 }

step :: World -> World
step w = if not (wRun w && wIt w < 2000) then w else
  let (a, x) = ascend (wNet w) (wX w) n12 (wUnit w) (wMode w) lr12
  in w { wX = x, wAct = wAct w ++ [a], wIt = wIt w + 1 }

draw :: Env -> World -> Picture
draw env w = view env
  [ board env
  , hudTitle env "Patterns a network likes: change the image by gradient so one unit responds more"
      "1-6 choose a unit   M whole-image mean <-> centre point   I start image (still life / noise)   N new network (seed)   Space stop / run   S save"
  , placePic 40 110 520 520 n12 n12 (unitPic n12 n12 (chwToRgb (wX w) n12 n12))
  , if wMode w == 1 then Color (col sun) (ringAt 300 370 30 2) else Blank
  , note ("unit " ++ show (wUnit w + 1) ++ " / 6   " ++ (if wMode w == 1 then "response at the centre point (yellow ring)" else "mean response over the whole image") ++ "   iterations " ++ show (wIt w)) 40 656 ink 15
  , note "start image" 600 124 dimc 14
  , placePic 600 134 144 144 n12 n12 (wStart w)
  , plotAxes g "iterations" "response of the chosen unit (tanh, so -1 to 1)" [0, gx1 g] (map (fixedN 2) [gy0 g, 0, 1])
  , drawCurve g (wAct w) sun 2
  , note ("response " ++ (if null (wAct w) then "..." else fmtN (last (wAct w)) 3) ++ " (start " ++ (if null (wAct w) then "..." else fmtN (head (wAct w)) 3) ++ ")   seed " ++ show (wSeed w)) px 590 sun 15
  , note "Layer 1 looks 3 x 3, layer 2 every other pixel, layer 3 every 4th -> the last unit sees 15 x 15" px 620 dimc 14
  , note ("The gradient is blurred " ++ show smooth12 ++ " times with 1-2-1 before use (keeps too-fine noise down)") px 642 dimc 14
  , note "Raising the mean spreads the pattern everywhere; the centre point only around the centre" px 664 dimc 14
  , drawSelfTest env (wTest w) ]
  where
    px = 600
    g = G (px + 30) 330 580 200 0 (max 100 (i2d (length (wAct w)))) (minL ((-1) : take 1 (wAct w))) 1

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (SpecialKey KeySpace) Down _ _ -> pure w { wRun = not (wRun w) }
  EventKey (Char c) Down _ _
    | c `elem` "123456" -> pure (restart12 True w { wUnit = ord c - ord '1' })
    | c == 'm' || c == 'M' -> pure (restart12 True w { wMode = 1 - wMode w })
    | c == 'i' || c == 'I' -> pure (restart12 True w { wInit = 1 - wInit w })
    | c == 'n' || c == 'N' -> pure (restart12 False w { wSeed = wSeed w + 1 })
    | c == 's' || c == 'S' -> saveSvg "dream_pattern" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 6 つのユニットをくらべよう。それぞれ、どんな模様（縞の向き、色、点）が「好き」？
-- 2. M で中心の 1 点にすると、模様はどこまで広がる？ それはなぜ？（見る範囲 15 × 15）
-- 3. ★ dil12 を [1, 1, 1] にすると、模様の大きさはどう変わる？ smooth12 を 0 や 10 にすると？
-- 4. 反応を「小さく」する向き（lr をマイナス）に動かすと、何が出てくる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let n = 8
      ((worst, nchk), _) = runWith (rngOf 121) $ do
        net <- netMake12
        x <- fmap U.fromList (replicateR (3 * n * n) rnd)
        foldlR (\acc md -> do
                  let (_, g) = actGrad net x n 2 md
                  foldlR (\(wst, c) _ -> do
                            i <- rndInt (U.length x)
                            let keep = outAt x i
                                hh = 1e-5
                                ap = objective (fwd12 net (x U.// [(i, keep + hh)]) n) n 2 md
                                am = objective (fwd12 net (x U.// [(i, keep - hh)]) n) n 2 md
                                an = outAt g i
                            pure (if abs an > 1e-6 then (max wst (relErr an ((ap - am) / (2 * hh))), c + 1) else (wst, c))) acc [1 .. 10 :: Int]) (0, 0 :: Int) [0, 1]
      run u md = let (nt, xx) = withSeed 122 ((,) <$> netMake12 <*> startImg 1 16)
                     a0 = objective (fwd12 nt xx 16) 16 u md
                     xe = foldl' (\x _ -> snd (ascend nt x 16 u md (3 * lr12))) xx [1 .. 60 :: Int]
                 in (a0, objective (fwd12 nt xe 16) 16 u md, hashQ (hVec xe))
      (a00, a01, h0) = run 0 0
      (a10, a11, _) = run 3 1
      (_, _, h0b) = run 0 0
      (nt3, xx3) = withSeed 123 ((,) <$> netMake12 <*> startImg 1 16)
      inr = all (U.all (\v -> v >= -1 && v <= 1)) (drop 1 (fwd12 nt3 xx3 16))
  in [ ("画素についての勾配（逆伝播）= 差分（平均と中心の両方で " ++ show nchk ++ " 画素、相対誤差 " ++ toExpN 1 worst ++ " < 1e-4）", nchk >= 8 && worst < 1e-4)
     , ("大きめの歩幅で 60 歩上ると、選んだユニットの反応が上がる：平均 " ++ fmtN a00 3 ++ " → " ++ fmtN a01 3 ++ "、中心 " ++ fmtN a10 3 ++ " → " ++ fmtN a11 3, a01 > a00 + 0.05 && a11 > a10 + 0.1)
     , ("同じ種 → 60 歩後の画像の指紋が一致", h0 == h0b)
     , ("始めのノイズの画素は 0〜1、各層の反応は −1〜1", U.all (\v -> v >= 0 && v <= 1) xx3 && inr) ]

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
-- ---- 自作の目標画像：空のグラデーション・太陽・丘・花びん・机（式で描く。写真や絵は読み込まない）
stillLife :: Int -> Int -> Int -> U.Vector Double
stillLife w h v = U.fromListN (w * h * 3) (concat [ px i j | j <- [0 .. h - 1], i <- [0 .. w - 1] ])
  where
    vd = i2d v
    px i j =
      let x = (i2d i + 0.5) / i2d w
          y = (i2d j + 0.5) / i2d h
          sky0 = if v == 1 then (0.95 - 0.5 * y, 0.55 - 0.2 * y, 0.35 + 0.3 * y) else (0.35 + 0.4 * y, 0.6 + 0.25 * y, 0.85 - 0.1 * y)   -- 空
          sy = (y - 0.28) * i2d h / i2d w
          c1 = if (x - 0.75) * (x - 0.75) + sy * sy < 0.012 then (if v == 1 then (0.98, 0.9, 0.55) else (1, 0.82, 0.25)) else sky0   -- 太陽
          c2 = if y > 0.62 + 0.08 * sin (6 * x + vd) then (0.2 + 0.1 * x, 0.45 - 0.1 * y, 0.25) else c1   -- 丘
          vx = (x - 0.32) / 0.11
          vy = (y - 0.62) / 0.2
          c3 = if vx * vx + vy * vy < 1 || (abs (x - 0.32) < 0.04 && y > 0.36 && y < 0.5) then (0.75, 0.3 + 0.2 * vy, 0.6) else c2   -- 花びん（だ円 + 首）
          (r, g, b) = if y > 0.84 then (0.45, 0.3, 0.2) else c3   -- 机
      in [f32 r, f32 g, f32 b]
-- ---- 3×3 のたたみこみ（画像の端は反対側につながる）。x は チャンネル × 高さ × 幅 の 1 列。dil = 間をあける幅
data Conv = Conv { cvW, cvB :: !(U.Vector Double), cvIn, cvOut :: !Int }

convMake :: Int -> Int -> Double -> R Conv
convMake cin cout sc = do
  w <- replicateR (cout * cin * 9) (fmap (\r -> r * sc / sqrt (i2d (cin * 9))) randn)
  b <- replicateR cout (fmap (* 0.1) randn)
  pure (Conv (U.fromList w) (U.fromList b) cin cout)

-- 戻り値：活性化の前の値（cout × h × w）
convFwd :: Conv -> U.Vector Double -> Int -> Int -> Int -> U.Vector Double
convFwd cv x h w dil = runST $ do
  let n = h * w
      cin = cvIn cv
  y <- UM.replicate (cvOut cv * n) 0
  loopN (cvOut cv) $ \o -> loopN cin $ \c -> loopN 9 $ \k -> do
    let wt = U.unsafeIndex (cvW cv) ((o * cin + c) * 9 + k)
        dy = (k `div` 3 - 1) * dil
        dx = (k `mod` 3 - 1) * dil
    when (wt /= 0) $ loopN h $ \j -> do
      let jj = (j + dy) `mod` h
          ro = o * n + j * w
          ri = c * n + jj * w
          goI !i = when (i < w) $ do
            let si0 = i + dx
                si = if si0 < 0 then si0 + w else if si0 >= w then si0 - w else si0
            v <- UM.unsafeRead y (ro + i)
            UM.unsafeWrite y (ro + i) (v + wt * U.unsafeIndex x (ri + si))
            goI (i + 1)
      goI 0
  loopN (cvOut cv) $ \o -> let b = U.unsafeIndex (cvB cv) o in loopN n $ \p -> UM.unsafeModify y (+ b) (o * n + p)
  U.unsafeFreeze y

-- 出力についての微分 → 入力についての微分（重みは学習しないので重みの微分は計算しない）
convBwd :: Conv -> U.Vector Double -> Int -> Int -> Int -> U.Vector Double
convBwd cv gy h w dil = runST $ do
  let n = h * w
      cin = cvIn cv
  gx <- UM.replicate (cin * n) 0
  loopN (cvOut cv) $ \o -> loopN cin $ \c -> loopN 9 $ \k -> do
    let wt = U.unsafeIndex (cvW cv) ((o * cin + c) * 9 + k)
        dy = (k `div` 3 - 1) * dil
        dx = (k `mod` 3 - 1) * dil
    when (wt /= 0) $ loopN h $ \j -> do
      let jj = (j + dy) `mod` h
          ro = o * n + j * w
          ri = c * n + jj * w
          goI !i = when (i < w) $ do
            let si0 = i + dx
                si = if si0 < 0 then si0 + w else if si0 >= w then si0 - w else si0
            v <- UM.unsafeRead gx (ri + si)
            UM.unsafeWrite gx (ri + si) (v + wt * U.unsafeIndex gy (ro + i))
            goI (i + 1)
      goI 0
  U.unsafeFreeze gx

-- チャンネル × 高さ × 幅 → 画素ごとの RGB
chwToRgb :: U.Vector Double -> Int -> Int -> U.Vector Double
chwToRgb x h w = let n = h * w in U.generate (n * 3) (\q -> let (p, c) = q `divMod` 3 in f32 (outAt x (c * n + p)))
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
