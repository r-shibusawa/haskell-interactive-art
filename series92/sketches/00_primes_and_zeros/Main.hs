-- ============================================
-- 00 素数の階段とゼロ点の波 ─ 【古典】リーマンの明示公式（1859）
-- ψ(x) = Σ_{p^k ≤ x} log p（素数のべきごとに log p だけ上がる階段）は、ゼータ関数のゼロ点 ρ = 1/2 + iγ ごとの波
-- −x^ρ/ρ を足していくと現れる：ψ(x) = x − Σ_ρ x^ρ/ρ − log 2π − (1/2)·log(1 − x^(−2))
-- ゼロ点 γ は表を貼らず、このスケッチの中で ζ(1/2 + it) を計算して探している（波の重ね合わせの基本はシリーズ 5）
-- 操作：← → 足すゼロ点の数 K　↑ ↓ x の範囲　マウス その x での値　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2, blue, orange)
import Control.Exception (evaluate)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl', sortBy)
import Data.Ord (comparing)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32, Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

nzero00 :: Int
nzero00 = 30                                  -- ★ 探すゼロ点の数（多いほど階段がはっきりするが、起動が少し遅くなる）

ranges00 :: [Int]
ranges00 = [30, 60, 110]                      -- ★ x の範囲の候補

data World = World
  { wK     :: !Int                            -- いま足しているゼロ点の組の数 K
  , wRange :: !Int                            -- x の範囲の番号
  , wTest  :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "92-00 Primes and zeros" world0)
  { skBack  = col boardc
  , skStart = \_ -> do
      _ <- evaluate (sum gam00)
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World 5 1 []

-- このスケッチが自分で見つけたゼロ点の虚部 γ（小さい順）と、ψ(k) の表
gam00 :: [Double]
gam00 = findZetaZeros nzero00

psi00 :: U.Vector Double
psi00 = psiTable 120 (sievePrimes 120)

psiAt :: Int -> Double
psiAt k = outAt psi00 k

-- 1 組のゼロ点 1/2 ± iγ の波：ρ とその共役の分を合わせて −2·√x·(cos(γ log x)/2 + γ·sin(γ log x)) / (1/4 + γ²)
zeroWave :: Double -> Double -> Double
zeroWave x g = let lx = log x in (-2 * sqrt x * (0.5 * cos (g * lx) + g * sin (g * lx))) / (0.25 + g * g)

smoothTerm :: Double -> Double                -- ゼロ点を 1 つも使わない部分
smoothTerm x = x - log (2 * pi) - 0.5 * log (1 - 1 / (x * x))

explicitPsi :: Double -> Int -> Double
explicitPsi x kk = foldl' (\s g -> s + zeroWave x g) (smoothTerm x) (take kk gam00)

draw :: Env -> World -> Picture
draw env w = view env
  ( [ boardBg env
    , hudTitle env "Prime staircase and zero waves" "<- -> number K of zeros added   Up/Down range of x   move the mouse: values at that x   S save" "[classical] explicit formula"
    , plotAxes g "x" "psi(x)" ticks ticks
    , drawCurve g xs ms dimc 1.5
    , Color (col chalk) (polyline 2 (concat [ [(gX g (i2d n), gY g (psiAt (n - 1))), (gX g (i2d n), gY g (psiAt n))] | n <- [2 .. xMax] ]))
    , drawCurve g xs ys yel 2
    , legend (gx g + 16) (gy g + 18) [(chalk, "staircase psi(x) (jumps by log p at prime powers)"), (dimc, "no zeros: x - log 2pi - ..."), (yel, "sum of K = " ++ show k ++ " zero waves")] ]
  ++ mouseInfo
  ++ [ plotAxes h2 "x" "the wave of each zero pair (first 3 and the K-th)" ticks [-1, 0, 1] ]
  ++ [ drawCurve h2 xs [ zeroWave x gm | x <- xs ] c 1.5 | (i, kz) <- zip [0 :: Int ..] shown, let gm = at' gam00 kz 0, let c = if i < 3 then at' [sky, pink, okc] i yel else yel ]
  ++ [ panelBox px 110 290 (envH env - 160)
     , note "zeros 1/2 + i gamma found by this sketch" (px + 14) 134 chalk 14
     , note "(sign changes of Z(t), then bisection)" (px + 14) 154 dimc 14 ]
  ++ [ note ("gamma" ++ show (i + 1) ++ " = " ++ fmtN gm 6) (px + 14) (176 + i2f i * 17) (if i < k then yel else dimc) 14 | (i, gm) <- zip [0 .. rows - 1] gam00 ]
  ++ [ note ("yellow = the K = " ++ show k ++ " pairs in use") (px + 14) (envH env - 62) yel 14
     , drawSelfTest env (wTest w) ] )
  where
    k = wK w
    xMax = at' ranges00 (wRange w) 60
    xm = i2d xMax
    g = G 70 110 (envW env - 420) (envH env - 330) 2 xm 0 xm
    ticks = [ i2d v | v <- [10, 10 + (if xMax > 60 then 20 else 10) .. xMax] ]
    n = 900 :: Int
    xs = [ 2 + ((xm - 2) * i2d i) / i2d n | i <- [0 .. n] ]
    ys = [ explicitPsi x k | x <- xs ]
    ms = map smoothTerm xs
    (mx, _) = mouseP env
    mouseInfo
      | mx > gx g && mx < gx g + gw g =
          let x = gx0 g + realToFrac ((mx - gx g) / gw g) * (gx1 g - gx0 g)
              tr = psiAt (floorI x)
              ap = explicitPsi x k
          in [ Color (col linec) (Line [(mx, gy g), (mx, gy g + gh g)])
             , note ("x = " ++ fmtN x 2 ++ "   psi = " ++ fmtN tr 3 ++ "   sum of K = " ++ fmtN ap 3 ++ "   diff = " ++ fmtN (ap - tr) 3) (gx g + 16) (gy g + gh g - 12) chalk 14 ]
      | otherwise = []
    h2y = gy g + gh g + 70
    h2 = G 70 h2y (gw g) (envH env - h2y - 40) 2 xm (-1.6) 1.6
    shown = [ i | i <- [0, 1, 2], i < k ] ++ [ k - 1 | k > 3 ]
    px = envW env - 320
    rows = min (length gam00) (floor ((envH env - 250) / 17))

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (SpecialKey KeyRight) Down _ _ -> pure w { wK = min (length gam00) (wK w + 1) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure w { wK = max 0 (wK w - 1) }
  EventKey (SpecialKey KeyUp) Down _ _ -> pure w { wRange = min (length ranges00 - 1) (wRange w + 1) }
  EventKey (SpecialKey KeyDown) Down _ _ -> pure w { wRange = max 0 (wRange w - 1) }
  EventKey (Char c) Down _ _ | c == 's' || c == 'S' -> saveSvg "primes_and_zeros" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. K = 0 から → を押していこう。最初の段（x = 2, 3, 4, 5）は K がいくつで見えてくる？
-- 2. 下のグラフで、γ が大きい波ほど細かくゆれるのを確かめよう（波の「周波数」が γ）
-- 3. どの波も大きさが √x に比例する。これはゼロ点の実部が 1/2 だから。もし実部がちがったら？ → 01 へ
-- 4. ★ nzero00 を 60 にして、x = 100 の近くの段がどこまで見えるかをためそう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let g0 = at' gam00 0 0
      g1 = at' gam00 1 0
      (z2r, z2i) = zetaC 2 0
      cnt = length (filter (< 100) gam00)
      inc = and (zipWith (<) gam00 (drop 1 gam00))
      th = rsTheta 100 / pi + 1
      worst = foldl' (\m v -> max m (uncurry hypot (zetaC 0.5 v))) 0 gam00
      tr = psiAt 50
      e30 = abs (explicitPsi 50.5 30 - tr)
      e0 = abs (50.5 - tr)
      lc = foldl' lcm 1 [1 .. 50 :: Integer]
  in [ ("自分で計算した 1 番目のゼロ点 γ1 = 14.134725（±1e-5）：" ++ fmtN g0 7, near g0 14.134725 1e-5)
     , ("2 番目のゼロ点 γ2 = 21.022040（±1e-5）：" ++ fmtN g1 7, near g1 21.02204 1e-5)
     , ("ζ(2) = π²/6（誤差 1e-9 未満）", near z2r (pi * pi / 6) 1e-9 && near z2i 0 1e-12)
     , ("ゼロ点を 1 つも飛ばしていない：t < 100 の個数 " ++ show cnt ++ " と θ(100)/π + 1 = " ++ fmtN th 2 ++ " の差が 1 未満", length gam00 == nzero00 && inc && abs (i2d cnt - th) < 1)
     , ("見つけた " ++ show (length gam00) ++ " 個すべてで |ζ(1/2 + iγ)| < 1e-8（最大 " ++ toExpN 1 worst ++ "）", worst < 1e-8)
     , ("x = 50.5 で、ゼロ点 30 組の和（誤差 " ++ fmtN e30 4 ++ "）は、主項 x だけ（誤差 " ++ fmtN e0 4 ++ "）より ψ に近い", e30 < e0 && e30 < 0.2)
     , ("ψ(50) = log（1〜50 の最小公倍数）（整数は BigInt で正確に）", near tr (bigLog lc) 1e-9) ]

-- ==================================================
-- ここから下は「証明の骨組みの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、正確な整数は Integer、描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（黒板：深い緑の地、チョークの白・黄・ピンク・水色）
type RGB = (Float, Float, Float)

boardc, chalk, yel, pink, sky, okc, badc, dimc, panelc, linec :: RGB
boardc = (22, 42, 36)                         -- 背景（黒板）
chalk = (238, 238, 228)                       -- 文字（白いチョーク）
yel = (246, 214, 92)
pink = (244, 150, 176)
sky = (136, 204, 232)
okc = (140, 224, 150)
badc = (255, 128, 112)
dimc = (158, 180, 168)
panelc = (30, 56, 48)
linec = (72, 104, 92)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- 黒板と、下に木のふち（p5.js 版の boardBg）
boardBg :: Env -> Picture
boardBg env = Pictures [Color (col boardc) (rectTL 0 0 (envW env) (envH env)), Color (makeColorI 96 74 52 255) (rectTL 0 (envH env - 6) (envW env) 6)]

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

-- 数を書く（p5.js 版の fmtN：toFixed(d)、"-0.00" は "0.00" に、マイナスは −。∞ は画面では inf）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "−" else "") ++ fixedDigits n d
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


-- 文字列を sep でつなぐ（JavaScript の join）
joinWith :: String -> [String] -> String
joinWith sep xs = case xs of
  [] -> ""
  (x : rest) -> x ++ concatMap (sep ++) rest

-- 最後の n 個だけ覚える（新しいものが先頭）。平均は meanOf
pushLast :: Int -> a -> [a] -> [a]
pushLast n v xs = take n (v : xs)

-- リストの要素を全部、今すぐ計算する
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs

-- v.toFixed(d)（マイナスはふつうの -）
toFixedJs :: Int -> Double -> String
toFixedJs d v = map (\c -> if c == '−' then '-' else c) (fmtN v d)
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
-- ---- 素数の表（エラトステネスのふるい）と、チェビシェフの関数 ψ(x) = Σ_{p^k ≤ x} log p
sievePrimes :: Int -> U.Vector Int            -- n 以下の素数を小さい順に
sievePrimes n
  | n < 2 = U.empty
  | otherwise = U.filter (\i -> U.unsafeIndex comp i == 0) (U.enumFromN 2 (n - 1))
  where
    comp = runST $ do
      c <- UM.replicate (n + 1) (0 :: Word8)
      let outer i = when (i * i <= n) $ do
            ci <- UM.unsafeRead c i
            when (ci == 0) (inner (i * i) i)
            outer (i + 1)
          inner j i = when (j <= n) (UM.unsafeWrite c j 1 >> inner (j + i) i)
      outer 2
      U.freeze c

-- psi[k] = ψ(k)（k = 0〜n）。Λ(p^k) = log p を足していく
psiTable :: Int -> U.Vector Int -> U.Vector Double
psiTable n pl =
  let lam = runST $ do
        l <- UM.replicate (n + 1) (0 :: Double)
        U.forM_ (U.takeWhile (<= n) pl) $ \p ->
          let lp = log (i2d p)
              go q = when (q <= n) (UM.unsafeWrite l q lp >> go (q * p))
          in go p
        U.freeze l
  in U.scanl' (+) 0 (U.drop 1 lam)
-- ---- ゼータ関数 ζ(s) を自分で計算する（オイラー–マクローリンの和公式。s = σ + it、σ > −5 くらいまで正しい）
-- ζ(s) = Σ_{n<N} n^(−s) + N^(1−s)/(s−1) + N^(−s)/2 + Σ_k B_2k/(2k)!·s(s+1)…(s+2k−2)·N^(−s−2k+1)
type Cx = (Double, Double)                    -- 複素数 (実部, 虚部)

bern2k :: [Double]                            -- B_2, B_4, …, B_16
bern2k = [1 / 6, -1 / 30, 1 / 42, -1 / 30, 5 / 66, -691 / 2730, 7 / 6, -3617 / 510]

cMul, cDiv :: Cx -> Cx -> Cx
cMul (a0, a1) (b0, b1) = (a0 * b0 - a1 * b1, a0 * b1 + a1 * b0)
cDiv (a0, a1) (b0, b1) = let d = b0 * b0 + b1 * b1 in ((a0 * b0 + a1 * b1) / d, (a1 * b0 - a0 * b1) / d)

cPowReal :: Double -> Cx -> Cx                -- n^(−s)
cPowReal n (s0, s1) = let r = n ** negate s0
                          th = negate s1 * log n
                      in (r * cos th, r * sin th)

zetaC :: Double -> Double -> Cx
zetaC sig t =
  let s = (sig, t)
      nCut = max 20 (ceiling (abs t) + 20) :: Int
      nc = i2d nCut
      (a0, a1) = foldl' (\(x, y) n -> let (v0, v1) = cPowReal (i2d n) s in (x + v0, y + v1)) (0, 0) [1 .. nCut - 1]
      (ns0, ns1) = cPowReal nc s
      (t0, t1) = cDiv (ns0 * nc, ns1 * nc) (sig - 1, t)
      b0 = (a0 + (t0 + ns0 / 2), a1 + (t1 + ns1 / 2))
      go (sm0, sm1) _ _ [] = (sm0, sm1)
      go (sm0, sm1) term fact ((k, b) : rest) =
        let sm' = (sm0 + (b / fact) * fst term, sm1 + (b / fact) * snd term)
            tm = cMul term (cMul (sig + 2 * i2d k - 1, t) (sig + 2 * i2d k, t))
            term' = (fst tm / (nc * nc), snd tm / (nc * nc))
        in go sm' term' (fact * (2 * i2d k + 1) * (2 * i2d k + 2)) rest
  in go b0 (cMul s (ns0 / nc, ns1 / nc)) 2 (zip [1 :: Int ..] bern2k)

rsTheta :: Double -> Double                   -- リーマン–ジーゲルの角度 θ(t)（t ≥ 5 で十分正確）
rsTheta t = (t / 2) * log (t / (2 * pi)) - t / 2 - pi / 8 + 1 / (48 * t) + 7 / (5760 * t * t * t) + 31 / (80640 * t ** 5)

hardyZ :: Double -> Double                    -- Z(t) = e^(iθ(t))·ζ(1/2 + it) は実数。符号が変わるところがゼロ点
hardyZ t = let (z0, z1) = zetaC 0.5 t
               th = rsTheta t
           in cos th * z0 - sin th * z1

-- 臨界線上のゼロ点の虚部 γ を、小さい順に count 個（符号の変化 + 2 分法）
findZetaZeros :: Int -> [Double]
findZetaZeros count = go [] 10 (hardyZ 10) (10 + 0.05)
  where
    go out t0 z0 t1
      | length out >= count || t1 >= 400 = reverse out
      | otherwise =
          let z1 = hardyZ t1
          in if z0 * z1 < 0 then go (bisect t0 t1 z0 (0 :: Int) : out) t1 z1 (t1 + 0.05)
             else go out t1 z1 (t1 + 0.05)
    bisect a b za it
      | it >= 46 = (a + b) / 2
      | otherwise = let mid = (a + b) / 2
                        zm = hardyZ mid
                    in if za * zm <= 0 then bisect a mid za (it + 1) else bisect mid b zm (it + 1)
-- ---- 正確な整数の道具（Integer）。付値 v_p(n) = n が p で割り切れる回数
bigVal :: Integer -> Integer -> Int           -- 0 なら大きな数（p5.js 版では Infinity）
bigVal n0 p = if n == 0 then maxBound `div` 2 else go n 0
  where n = abs n0
        go m v = if m `mod` p == 0 then go (m `div` p) (v + 1) else v

bigFact :: Integer -> Integer
bigFact n = product [2 .. n]

-- 大きな整数の自然対数（上の 15 桁だけを使う。p5.js 版と同じ）
bigLog :: Integer -> Double
bigLog n = let s = show (abs n)
               hd = take 15 s
           in if n == 0 then -1 / 0 else log (read hd :: Double) + i2d (length s - length hd) * log 10

modPow :: Integer -> Integer -> Integer -> Integer   -- b^e mod m
modPow b0 e0 m = go (b0 `mod` m) e0 1
  where go b e r | e <= 0 = r
                 | odd e = go (b * b `mod` m) (e `div` 2) (r * b `mod` m)
                 | otherwise = go (b * b `mod` m) (e `div` 2) r

digitsBase :: Integer -> Integer -> [Int]     -- q 進法の桁（下の桁から）
digitsBase n0 q = go (abs n0)
  where go n = if n > 0 then fromIntegral (n `mod` q) : go (n `div` q) else []
-- ---- グラフの道具：G { 左上 x y, 幅 w, 高さ h, x の範囲 x0〜x1, y の範囲 y0〜y1 }
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }
gX :: G -> Double -> Float
gX g v = gx g + f2 (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g
gY :: G -> Double -> Float
gY g v = gy g + gh g - f2 (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g
-- 枠と目盛り（目盛りの数は有効数字 4 桁）、x 軸と y 軸の名前、y の目盛りの横線
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = plotAxesF g xl yl xt yt (precN 4) (precN 4)
-- 目盛りの書き方を変えるとき（例 \v -> "10^" ++ precN 4 v）
plotAxesF :: G -> String -> String -> [Double] -> [Double] -> (Double -> String) -> (Double -> String) -> Picture
plotAxesF g xl yl xt yt xf yf = Pictures
  [ Color (col panelc) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Color (col linec) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , Pictures [ sayT (xf v) (gX g v) (gy g + gh g + 4) 14 (col dimc) True | v <- xt ]
  , Pictures [ sayRM (yf v) (gx g - 5) (gY g v) 14 (col dimc) | v <- yt ]
  , Color (col linec) (Pictures [ Line [(gx g, gY g v), (gx g + gw g, gY g v)] | v <- yt ])
  , sayR xl (gx g + gw g) (gy g + gh g + 34) 14 (col chalk)
  , say yl (gx g) (gy g - 8) 14 (col chalk) ]
-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w。1 以下は細い線）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> if w <= 1 then Line pts else thickPath w pts
  _ -> Blank
-- 横 xs・縦 ys の曲線（有限の値だけ）
drawCurve :: G -> [Double] -> [Double] -> RGB -> Float -> Picture
drawCurve g xs ys c sw = Color (col c) (polyline sw [ (gX g x, gY g y) | (x, y) <- zip xs ys, isFin y ])
-- 凡例：items = [(色, 名前)]
legend :: Float -> Float -> [(RGB, String)] -> Picture
legend x y items = Pictures
  [ Pictures [ Color (col c) (lineW 3 (x, yy) (x + 18, yy)), sayLM s (x + 26) yy 14 (col chalk) ]
  | (k, (c, s)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]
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
-- 左上の見出し、操作の説明、右上に確かさの段（[classical] [claimed] [reading]）
hudTitle :: Env -> String -> String -> String -> Picture
hudTitle env t s tier = Pictures (say t 30 38 22 (col chalk) : sayR tier (envW env - 30) 38 15 (col yel)
  : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])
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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col okc else col badc)

-- 相対誤差 |a − b| / (|a| + |b|)（差分で勾配を確かめるとき）
relErr :: Double -> Double -> Double
relErr a b = abs (a - b) / max 1e-8 (abs a + abs b)
