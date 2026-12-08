-- ============================================
-- 07 三角形で絵を近づける ─ 半透明の三角形 50 枚（1 枚 = 頂点 3 つの座標 + 色 RGB + 不透明度 = 10 個の数）で、自作の目標画像に近づける。
-- (1 + 1) 進化：今の絵の三角形を 1 枚選んで少し動かし、目標との差（64 × 40 画素の 2 乗誤差の平均）が大きくならなければ採用、なれば捨てる。
-- 動かす大きさ σ は「1/5 成功則」で自動調整：うまくいく割合が 1/5 より多ければ大きく、少なければ小さく
-- 目標画像は式で描いた静物（空・太陽・丘・花びん・机）。絵や写真は読み込まない
-- 操作：スペース 止める・動かす / 1 2 目標を選ぶ / ↑↓ 1 コマの試行の数 / R 最初から / N 種 / S 保存（SVG）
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
import Control.Exception (evaluate)
import GHC.Clock (getMonotonicTime)
ntri, tw, th :: Int
ntri = 50                                     -- ★ 三角形の枚数
tw = 64                                       -- ★ 誤差を計算する画像の大きさ
th = 40

data St = St { sG :: !(U.Vector Double), sErr, sSig :: !Double }

data World = World
  { wSeed, wPer, wVar, wTries, wAcc :: !Int
  , wRun   :: !Bool
  , wTgt   :: !(U.Vector Double)
  , wTgtPic :: Picture
  , wSt    :: !St
  , wHist  :: [Double]                        -- 誤差の記録（新しいものが先頭）
  , wTest  :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "87-07 Genetic drawing" (newTarget world0))
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure (newTarget world0) { wTest = selfTest }
  , skStep  = \_ _ w -> stepTimed w
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World 1 60 0 0 0 True U.empty Blank (St U.empty 1 0.15) [] []

newTarget :: World -> World
newTarget w = let t = stillLife tw th (wVar w) in restart7 w { wTgt = t, wTgtPic = unitPic tw th t }

-- 不透明度は 0.1〜0.4 から
randTris :: Int -> R (U.Vector Double)
randTris n = fmap U.fromList (mapM (\k -> if k `mod` 10 == 9 then fmap (\u -> 0.1 + 0.3 * u) rnd else rnd) [0 .. n * 10 - 1])

meanColor :: U.Vector Double -> (Double, Double, Double)
meanColor img = let (a, b, c) = U.ifoldl' (\(!x, !y, !z) i v -> case i `mod` 3 of { 0 -> (x + v, y, z); 1 -> (x, y + v, z); _ -> (x, y, z + v) }) (0, 0, 0) img
                    n = i2d (U.length img)
                in (3 * a / n, 3 * b / n, 3 * c / n)

-- 遺伝子 → 小さな画像（頂点は 0〜1 を少しはみ出す範囲に）
renderTris :: U.Vector Double -> Buf s -> Int -> Int -> (Double, Double, Double) -> ST s ()
renderTris g buf w h (br, bg, bb) = do
  rasterClear buf br bg bb
  let gx k = U.unsafeIndex g k
      xx v = (1.2 * v - 0.1) * i2d w
      yy v = (1.2 * v - 0.1) * i2d h
  forM_ [0, 10 .. U.length g - 10] $ \k ->
    rasterTri buf w h (xx (gx k)) (yy (gx (k + 1))) (xx (gx (k + 2))) (yy (gx (k + 3))) (xx (gx (k + 4))) (yy (gx (k + 5))) (gx (k + 6)) (gx (k + 7)) (gx (k + 8)) (gx (k + 9))

errOf :: U.Vector Double -> U.Vector Double -> Double
errOf g tgt = runST $ do
  buf <- UM.new (tw * th * 3)
  renderTris g buf tw th (meanColor tgt)
  mseBuf buf tgt

renderOut :: U.Vector Double -> U.Vector Double -> U.Vector Double
renderOut g tgt = runST $ do
  buf <- UM.new (tw * th * 3)
  renderTris g buf tw th (meanColor tgt)
  bufOut buf

-- 1 回の試行：三角形 1 枚の 10 個の数を σ だけ動かす → 誤差が増えなければ採用
trial7 :: U.Vector Double -> St -> R (St, Bool)
trial7 tgt st = do
  k <- fmap (* 10) (rndInt ntri)
  ds <- replicateR 10 randn
  let kid = sG st U.// [ (k + i, clampv (U.unsafeIndex (sG st) (k + i) + sSig st * d) 0 1) | (i, d) <- zip [0 ..] ds ]
      e = errOf kid tgt
      ok = e <= sErr st
      sig = clampv (sSig st * (if ok then 1.2 else 1.2 ** (-0.25))) 0.01 0.5   -- 1/5 成功則：成功 1 回の増え方 = 失敗 4 回の減り方
  pure (if ok then St kid e sig else st { sSig = sig }, ok)

restart7 :: World -> World
restart7 w = let g = withSeed (wSeed w) (randTris ntri)
                 e = errOf g (wTgt w)
             in w { wSt = St g e 0.15, wTries = 0, wAcc = 0, wHist = [e] }

-- 1 コマに wPer 回まで試す。ただし 1 コマ budgetMs ミリ秒を越えたら、残りは次のコマへ（画面を止めない）
budgetMs :: Double
budgetMs = 8                                  -- ★ 1 コマに使う時間の上限

stepTimed :: World -> IO World
stepTimed w0 = if not (wRun w0) then pure w0 else do
  t0 <- getMonotonicTime
  let go w left = if left <= 0 then pure w else do
        let k = min 10 left
            w' = trials k w
        _ <- evaluate (sErr (wSt w'))
        t <- getMonotonicTime
        if (t - t0) * 1000 > budgetMs then pure w' else go w' (left - k)
  w1 <- go w0 (wPer w0)
  pure w1 { wHist = take 36000 (sErr (wSt w1) : wHist w1) }

-- n 回の試行（乱数の種は、それまでの試行の回数で決まる）
trials :: Int -> World -> World
trials n w =
  let ((st, acc), _) = runWith (rngOf (wSeed w * 999983 + wTries w + 1)) $
        foldlR (\(s, a) _ -> do { (s', ok) <- trial7 (wTgt w) s; pure (s', if ok then a + 1 else a) }) (wSt w, 0 :: Int) [1 .. n]
  in w { wSt = st, wAcc = wAcc w + acc, wTries = wTries w + n }

-- 画面には大きな三角形で描く（枠の外は切る）
drawTris :: U.Vector Double -> Float -> Float -> Float -> Float -> (Double, Double, Double) -> Picture
drawTris g x y w h (br, bg, bb) = Pictures
  ( Color (col (f2 (br * 255), f2 (bg * 255), f2 (bb * 255))) (rectTL x y w h)
  : [ Color (colA (f2 (gx (k + 9) * 255)) (f2 (gx (k + 6) * 255), f2 (gx (k + 7) * 255), f2 (gx (k + 8) * 255)))
            (Polygon (clipPoly x y (x + w) (y + h) [(xx (gx k), yy (gx (k + 1))), (xx (gx (k + 2)), yy (gx (k + 3))), (xx (gx (k + 4)), yy (gx (k + 5)))]))
    | k <- [0, 10 .. U.length g - 10] ] )
  where
    gx k = outAt g k
    xx v = x + (1.2 * f2 v - 0.1) * w
    yy v = y + (1.2 * f2 v - 0.1) * h

draw :: Env -> World -> Picture
draw env w = view env
  [ board env
  , hudTitle env "Triangles approach a picture: change a little, keep it if the error does not grow ((1 + 1) evolution)"
      "Space stop / run   1 2 choose the target   Up/Down trials per frame   R restart   N seed   S save"
  , note "Target (a still life drawn by formulas, 64 x 40)" 40 122 ink 15
  , placePic 40 132 560 350 tw th (wTgtPic w)
  , note (show ntri ++ " triangles, the current picture") 660 122 ink 15
  , drawTris (sG st) 660 132 560 350 bg
  , placePic 1092 500 128 80 tw th (unitPic tw th (renderOut (sG st) (wTgt w)))
  , note "64 x 40 image used for the error" 1000 600 dimc 14
  , plotAxes g "frame" "mean squared error to the target (kept only when it does not grow, so it only falls)" [0, gx1 g] [0, fixedN 3 (gy1 g)]
  , drawCurve g (reverse (wHist w)) sun 2
  , note ("Trials " ++ show (wTries w) ++ "   kept " ++ show (wAcc w) ++ " (" ++ fmtN (100 * i2d (wAcc w) / i2d (max 1 (wTries w))) 1 ++ "%)") px 640 ink 15
  , note ("error " ++ fmtN (sErr st) 5 ++ "   step size sigma = " ++ fmtN (sSig st) 3) px 664 sun 15
  , note "1/5 success rule: many accepted -> bigger sigma, few -> smaller" px 690 dimc 14
  , note (show (wPer w) ++ " per frame   seed " ++ show (wSeed w) ++ (if wRun w then "" else " (stopped)")) px 712 dimc 14
  , drawSelfTest env (wTest w) ]
  where
    st = wSt w
    bg = meanColor (wTgt w)
    px = 720
    g = G 70 530 600 190 0 (max 100 (i2d (length (wHist w)))) 0 (max 0.01 (lastOr 0 (wHist w)))

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (SpecialKey KeySpace) Down _ _ -> pure w { wRun = not (wRun w) }
  EventKey (SpecialKey KeyUp) Down _ _ -> pure w { wPer = min 240 (wPer w * 2) }
  EventKey (SpecialKey KeyDown) Down _ _ -> pure w { wPer = max 1 (wPer w `div` 2) }
  EventKey (Char c) Down _ _
    | c == '1' || c == '2' -> pure (newTarget w { wVar = ord c - ord '1' })
    | c == 'r' || c == 'R' -> pure (restart7 w)
    | c == 'n' || c == 'N' -> pure (restart7 w { wSeed = wSeed w + 1 })
    | c == 's' || c == 'S' -> saveSvg "genetic_drawing" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 数分動かしてみよう。どの部分（太陽・花びん・丘）から先に似てくる？ それはなぜ？
-- 2. ★ ntri を 10 や 150 にするとどうなる？ 速さと、最後の似かたをくらべよう
-- 3. 採用の条件を「誤差が増えても 1% の確率で採用」にすると、どう変わる？（焼きなまし法の考え方）
-- 4. 三角形のかわりに円や線にするには、renderTris と drawTris をどう変える？（15 では円を使う）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let w = 16
      h = 10
      (b1, u1) = runST $ do
        b <- UM.new (w * h * 3)
        u <- UM.new (w * h * 3)
        rasterClear b 0 0 0
        rasterTri b w h (-100) (-100) 300 (-100) (-100) 300 0.2 0.6 0.9 1
        rasterClear u 0.2 0.6 0.9
        (,) <$> bufOut b <*> bufOut u
      half = runST $ do
        b <- UM.new (w * h * 3)
        rasterClear b 1 1 1
        rasterTri b w h (-100) (-100) 300 (-100) (-100) 300 0 0 0 0.5
        bufOut b
      tg = stillLife tw th 0
      run s = withSeed s $ do
        g0 <- randTris ntri
        let st0 = St g0 (errOf g0 tg) 0.15
        (st, mono, inS) <- foldlR (\(st', mo, si) _ -> do
                                     (s2, _) <- trial7 tg st'
                                     pure (s2, mo && not (sErr s2 > sErr st'), si && not (sSig s2 < 0.01 || sSig s2 > 0.5))) (st0, True, True) [1 .. 300 :: Int]
        pure (sErr st0, sErr st, mono, inS, hashQ (hVec (sG st)))
      (e0, e1, mono1, inS1, h1) = run 3
      (_, _, _, _, h2) = run 3
  in [ ("画面全体をおおう不透明な三角形 → 一色の画像と誤差 0", mseOf b1 u1 == 0)
     , ("白の上に不透明度 0.5 の黒 → どの画素も 0.5", U.all (\v -> near v 0.5 1e-7) half)
     , ("「増えなければ採用」なので、300 回の試行で誤差は一度も増えず、下がる（" ++ fmtN e0 4 ++ " → " ++ fmtN e1 4 ++ "）", mono1 && e1 < e0 * 0.95)
     , ("同じ種 → 300 回後の三角形の指紋が一致", h1 == h2)
     , ("動かす大きさ σ は決めた範囲 0.01〜0.5 の中", inS1) ]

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
-- ---- 小さな画像に図形を自分で描く（半透明を重ねる）→ 目標との 2 乗誤差。画素の中心 (i + 0.5, j + 0.5) が中なら塗る
-- 画像は単精度の数の列（p5.js 版の Float32Array と同じ丸め）。計算は倍精度
type Buf s = UM.MVector s Float

rasterClear :: Buf s -> Double -> Double -> Double -> ST s ()
rasterClear buf r g b = go 0
  where
    n = UM.length buf
    go i = when (i + 2 < n) $ do
      UM.unsafeWrite buf i (realToFrac r)
      UM.unsafeWrite buf (i + 1) (realToFrac g)
      UM.unsafeWrite buf (i + 2) (realToFrac b)
      go (i + 3)

blendPx :: Buf s -> Int -> Double -> Double -> Double -> Double -> ST s ()
blendPx buf !o !r !g !b !a = do
  let one !k !c = do
        v <- UM.unsafeRead buf k
        let !d = float2Double v
        UM.unsafeWrite buf k (double2Float (d + a * (c - d)))
  one o r
  one (o + 1) g
  one (o + 2) b
{-# INLINE blendPx #-}

rasterTri :: Buf s -> Int -> Int -> Double -> Double -> Double -> Double -> Double -> Double -> Double -> Double -> Double -> Double -> ST s ()
rasterTri buf !w !h !x1 !y1 !x2 !y2 !x3 !y3 !r !g !b !a =
  let !ar = (x2 - x1) * (y3 - y1) - (x3 - x1) * (y2 - y1)
      !i0 = max 0 (floorI (min x1 (min x2 x3)))
      !i1 = min (w - 1) (ceilI (max x1 (max x2 x3)))
      !j0 = max 0 (floorI (min y1 (min y2 y3)))
      !j1 = min (h - 1) (ceilI (max y1 (max y2 y3)))
      !ax = x2 - x1
      !ay = y2 - y1
      !bx = x3 - x2
      !by = y3 - y2
      !cx = x1 - x3
      !cy = y1 - y3
      goJ !j = when (j <= j1) $ do
        let !py = fromIntegral j + 0.5
            !p1 = ax * (py - y1)
            !p2 = bx * (py - y2)
            !p3 = cx * (py - y3)
            -- 3 本の辺の式は px について 1 次式なので、中に入りうる i の範囲を先に計算する（端は 1 画素ずつ余分に見て、判定はいつもの式で）
            lim !lo !hi !p !d !x0 =
              let !k = d * ar
              in if k == 0 then (if p * ar >= 0 then (lo, hi) else (1, 0))
                 else let !rt = x0 + p / d - 0.5
                      in if k > 0 then (lo, min hi (floorI rt + 1)) else (max lo (ceilI rt - 1), hi)
            (!la, !ha) = lim i0 i1 p1 ay x1
            (!lb, !hb) = lim la ha p2 by x2
            (!lc, !hc) = lim lb hb p3 cy x3
            goI !i = when (i <= min i1 hc) $ do
              let !px = fromIntegral i + 0.5
                  !e1 = (p1 - ay * (px - x1)) * ar
                  !e2 = (p2 - by * (px - x2)) * ar
                  !e3 = (p3 - cy * (px - x3)) * ar
              when (e1 >= 0 && e2 >= 0 && e3 >= 0) (blendPx buf (3 * (j * w + i)) r g b a)
              goI (i + 1)
        goI (max i0 lc)
        goJ (j + 1)
  in if abs ar < 1e-12 || isNaN ar then pure () else goJ j0

rasterCircle :: Buf s -> Int -> Int -> Double -> Double -> Double -> Double -> Double -> Double -> Double -> ST s ()
rasterCircle buf w h cx cy rad r g b a =
  let i0 = max 0 (floorI (cx - rad))
      i1 = min (w - 1) (ceilI (cx + rad))
      j0 = max 0 (floorI (cy - rad))
      j1 = min (h - 1) (ceilI (cy + rad))
      goJ j = when (j <= j1) (goI j i0 >> goJ (j + 1))
      goI j i = when (i <= i1) $ do
        let dx = i2d i + 0.5 - cx
            dy = i2d j + 0.5 - cy
        when (dx * dx + dy * dy <= rad * rad) (blendPx buf (3 * (j * w + i)) r g b a)
        goI j (i + 1)
  in goJ j0

ceilI :: Double -> Int
ceilI v = negate (floorI (negate v))

-- 2 乗誤差の平均（画像 a は単精度、目標 b は単精度に丸めた倍精度の列）
mseBuf :: Buf s -> U.Vector Double -> ST s Double
mseBuf a b = go 0 0
  where
    n = UM.length a
    go !s i = if i >= n then pure (s / i2d n) else do
      v <- UM.unsafeRead a i
      let d = realToFrac v - U.unsafeIndex b i
      go (s + d * d) (i + 1)

mseOf :: U.Vector Double -> U.Vector Double -> Double
mseOf a b = U.sum (U.zipWith (\u v -> (u - v) * (u - v)) a b) / i2d (U.length a)

-- 単精度の画像を倍精度の列に
bufOut :: Buf s -> ST s (U.Vector Double)
bufOut buf = fmap (U.map realToFrac) (U.freeze buf)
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
