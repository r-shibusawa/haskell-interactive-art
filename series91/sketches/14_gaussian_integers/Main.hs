-- ============================================
-- 14 数の世界を広げる：ガウス整数 ─ 【古典】
-- ガウス整数 = a + b·i（a, b は整数、i² = −1）。ここでは素数 p の運命が 3 通りに分かれる：
--   分かれる（p を 4 で割って 1 余る：p = (a + bi)(a − bi)、p = a² + b²）／そのまま（4 で割って 3 余る）／重なる（2 = −i·(1 + i)²）
-- ガウス整数の素数 π ごとに「場所」があり、大きさは |α|_π = N(π)^(−v_π(α))（N はノルム a² + b²）。積公式も同じ形：
--   N(α) × Π_π |α|_π = 1　つまり　log N(α) = Σ_π v_π(α)·log N(π)
-- 数の世界を広げても（数体でも）同じ台帳が使える、という話の入口
-- 操作：クリック / 矢印キー 数 α を選ぶ　S 画面を保存（SVG）
-- ============================================
{-# OPTIONS_GHC -O2 #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Exception (evaluate)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.|.))
import Data.Char (isDigit)
import Data.List (foldl', sort, sortBy, nub, elemIndex)
import Data.Ord (comparing)
import qualified Data.Set as Set
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

range14 :: Int
range14 = 12                                  -- ★ 格子の範囲（−12〜12）

ptable14 :: [Int]
ptable14 = [2, 3, 5, 7, 11, 13, 17, 19, 23, 29]   -- ★ 右の表の素数

cx14, cy14, cs14 :: Float
cx14 = 330                                    -- 格子の中心と 1 マスの大きさ
cy14 = 352
cs14 = 18

data World = World
  { wAlpha :: !GI                             -- 選んだ数 α = (a, b)
  , wTest  :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "91-14 Gaussian integers" (World (7, 4) []))
  { skBack  = col paper
  , skStart = \_ -> do
      printSelfTest selfTest
      pure (World (7, 4) selfTest)
  , skDraw  = draw
  , skEvent = event }

kindCol14 :: Int -> RGB
kindCol14 p = if p == 2 then redc else if p `mod` 4 == 1 then greenc else bluec

-- a + bi の文字列
gStr14 :: GI -> String
gStr14 (a, b)
  | b == 0 = showI a
  | a == 0 = (if b < 0 then "−" else "") ++ bs
  | otherwise = showI a ++ (if b < 0 then " − " else " + ") ++ bs
  where bs = (if abs b == 1 then "" else show (abs b)) ++ "i"

-- ガウス整数の素数 z の下にある、ふつうの素数
primeBelow14 :: GI -> Int
primeBelow14 (a0, b0) = let a = abs a0
                            b = abs b0
                        in if a == 0 || b == 0 then a + b else a * a + b * b

-- 格子の絵（一度だけ作る）：素数は色のマス、ほかは小さな点
lattice14 :: Picture
lattice14 = Pictures
  [ if isGaussPrime (a, b) then Color (col (kindCol14 (primeBelow14 (a, b)))) (rectTL (x - 6.5) (y - 6.5) 13 13)
    else Color (col linec) (circleAt x y 3)
  | a <- [negate range14 .. range14], b <- [negate range14 .. range14]
  , let x = cx14 + i2f a * cs14, let y = cy14 - i2f b * cs14 ]

draw :: Env -> World -> Picture
draw env w = view env
  ( [ paperBg env
    , hudTitle env "Gaussian integers: primes split, stay, or ramify" "Click / arrow keys: choose the number alpha    S: save" ["[classical]"]
    , panelBox (cx - 244) (cy - 244) 488 488
    , Color (col linec) (Pictures [Line [(cx - 236, cy), (cx + 236, cy)], Line [(cx, cy - 236), (cx, cy + 236)]])
    , lattice14
    , Color (col goldc) (ringAt (cx + i2f (fst al) * cs) (cy - i2f (snd al) * cs) 26 3)
    , note "real a ->" (cx + 160) (cy + 237) dimc 14, note "imag b ^" (cx + 6) (cy - 226) dimc 14
    , note "squares = Gaussian primes:" (cx - 244) 617 ink 14
    , legendRows (cx + 10) 612 [(greenc, "split (norm = 1 mod 4)")]
    , legendRows (cx - 244) 632 [(bluec, "inert (3, 7, 11, 19, ...)")]
    , legendRows (cx + 10) 632 [(redc, "ramified 1 + i (norm 2)")]
    -- 選んだ数の台帳
    , panelBox px 112 610 330
    , note ("alpha = " ++ gStr14 al ++ "    norm N(alpha) = a^2 + b^2 = " ++ show nrm) (px + 16) 142 ink 18 ]
  ++ ledger
  ++ [ panelBox px 458 610 166
     , note "What happens to an ordinary prime p among the Gaussian integers?" (px + 16) 482 ink 14 ]
  ++ [ note s (px + 16 + i2f (k `mod` 2) * 300) (508 + i2f (k `div` 2) * 22) (kindCol14 p) 14
     | (k, p) <- zip [0 :: Int ..] ptable14
     , let s = if p == 2 then "2 = -i (1 + i)^2   ramified" else case twoSquares p of
                 Just (a, b) -> show p ++ " = (" ++ show a ++ " + " ++ show b ++ "i)(" ++ show a ++ " - " ++ show b ++ "i)   splits"
                 Nothing -> show p ++ "   inert (norm " ++ show (p * p) ++ ")" ]
  ++ [ panelBox 30 640 1220 124
     , note "p = 1 mod 4  <=>  p = a^2 + b^2  <=>  p splits into 2 Gaussian primes. Primes = 3 mod 4 stay prime among Gaussian integers." 46 668 ink 14
     , note "Places: a split prime has 2 places above it (pi and its conjugate), an inert prime 1 (with double weight: N = p^2)." 46 694 ink 14
     , note "The ledger keeps its shape: divisibility summed over all places = the size (here log of the norm). Heights (11) too." 46 720 greenc 14
     , note "The 2026 preprint claims are about zeta functions of number fields (such widened number worlds): see series 92 and 95." 46 744 redc 14
     , drawSelfTest env (wTest w) ] )
  where
    cx = cx14
    cy = cy14
    cs = cs14
    al = wAlpha w
    px = 640
    fs = gFactor al
    nrm = gNorm al
    lnN = log (i2d nrm)
    sc = min 52 (280 / f2 lnN)
    xx = px + 290
    wOf f = i2d (gfE f) * log (i2d (gfNp f))
    ledger
      | nrm == 0 = [note "0 cannot be written in the ledger" (px + 16) 180 redc 15]
      | null fs = [note "a unit (+-1, +-i): size 1 at every place" (px + 16) 180 dimc 15]
      | otherwise =
          let yb = 196 + i2f (min 6 (length fs)) * 30 + 12
              total = sumOf (map wOf fs)
              offs = scanl (+) 0 [ f2 (wOf f) * sc | f <- fs ]
          in [ note ("alpha = (unit) x " ++ joinWith " . " [ "(" ++ gStr14 (gfPi f) ++ ")" ++ (if gfE f > 1 then "^" ++ show (gfE f) else "") | f <- fs ]) (px + 16) 174 greenc 16 ]
             ++ concat [ [ note ("pi = " ++ gStr14 (gfPi f) ++ " (N = " ++ show (gfNp f) ++ ")  v = " ++ show (gfE f)) (px + 16) (y + 16) (kindCol14 (gfP f)) 14
                         , Color (col (kindCol14 (gfP f))) (rectTL xx (y + 2) (f2 (wOf f) * sc) 18)
                         , note (fmtN (wOf f) 3) (xx + f2 (wOf f) * sc + 6) (y + 16) dimc 14 ]
                       | (k, f) <- zip [0 :: Int ..] (take 6 fs), let y = 196 + i2f k * 30 ]
             ++ [ note ("sum v_pi . log N(pi) = " ++ fmtN total 6) (px + 16) (yb + 16) ink 14 ]
             ++ [ Color (col (kindCol14 (gfP f))) (rectTL (xx + o) (yb + 2) (f2 (wOf f) * sc) 18) | (f, o) <- zip fs offs ]
             ++ [ note ("log N(alpha) = " ++ fmtN lnN 6) (px + 16) (yb + 46) ink 14
                , Color (col ink) (rectTL xx (yb + 32) (f2 lnN * sc) 18)
                , note (if abs (total - lnN) < 1e-9 then "OK equality (product formula for Gaussian integers)" else "x") (px + 16) (yb + 76) greenc 15 ]

event :: Env -> Event -> World -> IO World
event env ev w = case clickAt env ev of
  Just (mx, my) ->
    let a = floor ((mx - cx14) / cs14 + 0.5) :: Int
        b = floor ((cy14 - my) / cs14 + 0.5) :: Int
    in pure (if abs a <= range14 && abs b <= range14 then w { wAlpha = (a, b) } else w)
  Nothing -> case keyOf ev of
    KRight -> pure w { wAlpha = (min range14 (fst (wAlpha w) + 1), snd (wAlpha w)) }
    KLeft -> pure w { wAlpha = (max (negate range14) (fst (wAlpha w) - 1), snd (wAlpha w)) }
    KUp -> pure w { wAlpha = (fst (wAlpha w), min range14 (snd (wAlpha w) + 1)) }
    KDown -> pure w { wAlpha = (fst (wAlpha w), max (negate range14) (snd (wAlpha w) - 1)) }
    k | isSaveKey k -> saveSvg "gaussian_integers" env (draw env w) >> pure w
    _ -> pure w

-- ---------- やってみよう ----------
-- 1. 実軸の上（b = 0）で色のついたマスはどれ？ 5 や 13 に色がつかないのはなぜ？
-- 2. α = 5 を選ぶと、(1 + 2i) と (1 − 2i) の 2 つの場所に 1 回ずつ。α = 3 では？ α = 2 では？
-- 3. α = 7 + 4i のノルム 65 = 5 × 13。4 つの候補 (1 ± 2i)、(2 ± 3i) のうち、どれで割れている？
-- 4. 素数の模様は、90 度回しても、上下を返しても同じ。なぜ？（単数 ±1, ±i と共役）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let pairsR = withSeed 91 (replicateR 300 (do { a <- rndBetween (-30) 30; b <- rndBetween (-30) 30; c <- rndBetween (-30) 30; d <- rndBetween (-30) 30; pure ((a, b), (c, d)) }))
      okMul = all (\(z, v) -> gNorm (gMul z v) == gNorm z * gNorm v) pairsR
      ps = primesUpTo 199
      p1 = filter (\p -> p `mod` 4 == 1) ps
      p3 = filter (\p -> p `mod` 4 == 3) ps
      splitOk p = case twoSquares p of
        Nothing -> False
        Just t@(a, b) -> not (a * a + b * b /= p || not (isGaussPrime t) || isGaussPrime (p, 0) || gNorm (gMul t (a, negate b)) /= p * p)
      inertOk p = twoSquares p == Nothing && isGaussPrime (p, 0)
                  && null [ () | a <- takeWhile (\a -> a * a < p) [1 ..], let b2 = p - a * a, let b = round (sqrt (i2d b2)) :: Int, b * b == b2 ]
      okSplit = all splitOk p1
      okInert = all inertOk p3
      cells = [ (a, b) | a <- [negate range14 .. range14], b <- [negate range14 .. range14], not (a == 0 && b == 0) ]
      facOne (a, b) =
        let fs = gFactor (a, b)
            prod = product [ gfNp f ^ gfE f | f <- fs ]
            z = foldl' (\acc f -> foldl' (\c _ -> gMul c (gfPi f)) acc [1 .. gfE f]) (1, 0) fs
            s = sumOf [ i2d (gfE f) * log (i2d (gfNp f)) | f <- fs ]
            ok = all (isGaussPrime . gfPi) fs && prod == a * a + b * b && gNorm z == a * a + b * b && gDivides z (a, b)
        in (ok, abs (s - log (i2d (a * a + b * b))))
      fr = map facOne cells
      okFac = all fst fr
      worst = foldl' max 0 (map snd fr)
      cnt = length cells
      f74 = gFactor (7, 4)
  in [ ("ノルムはかけ算を保つ：N(αβ) = N(α)·N(β)（種つきの 300 組、整数でぴったり）", okMul)
     , ("p < 200 で 4 で割って 1 余る素数（" ++ show (length p1) ++ " 個）：p = a² + b² と書け、(a + bi)(a − bi) = p に分かれる", okSplit && length p1 == 21)
     , ("4 で割って 3 余る素数（" ++ show (length p3) ++ " 個）：2 つの平方の和で書けず、ガウス整数でも素数のまま", okInert && length p3 == 24)
     , ("2 = −i·(1 + i)²（重なる）", gMul (0, -1) (gMul (1, 1) (1, 1)) == (2, 0) && isGaussPrime (1, 1))
     , ("格子の " ++ show cnt ++ " 個の数：素因数をかけ戻すと単数倍をのぞいてもとに戻る。Σ v_π·log N(π) = log N(α)（誤差 " ++ toExpN 1 worst ++ "）", okFac && cnt == 624 && worst < 1e-9)
     , ("7 + 4i（ノルム 65）= 単数 × (1 − 2i)(2 + 3i) 型：ノルム 5 と 13 の素数が 1 つずつ", length f74 == 2 && map gfNp f74 == [5, 13] && map gfE f74 == [1, 1]) ]

-- ==================================================
-- ここから下は「台帳の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 整数の計算（付値・素因数分解・二項係数・スミス標準形・行列式）は Integer（いくらでも大きい整数）でぴったり。
-- 小数（Double）にするのは log を取るときだけ。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（帳簿：クリーム色の罫紙、こげ茶の文字、帳簿の緑と赤茶）
type RGB = (Float, Float, Float)

paper, ink, greenc, redc, goldc, bluec, dimc, panelc, linec, rulec, whitec :: RGB
paper = (246, 240, 224)                       -- 背景（帳簿の紙）
ink = (48, 36, 28)                            -- 文字（こげ茶）
greenc = (34, 112, 78)
redc = (164, 62, 38)
goldc = (176, 124, 22)
bluec = (52, 96, 140)
dimc = (128, 112, 94)
panelc = (253, 250, 240)
linec = (212, 200, 174)
rulec = (226, 216, 192)
whitec = (255, 255, 255)

-- 素数ごとの色（pcol k）
pcols :: [RGB]
pcols = [(34, 112, 78), (164, 62, 38), (52, 96, 140), (176, 124, 22), (120, 72, 140), (30, 130, 140), (150, 90, 60), (90, 110, 50)]

pcol :: Int -> RGB
pcol k = at' pcols (k `mod` length pcols) ink

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- clampv(v, a, b)：はさむ（NaN なら a に戻す）
clampv :: Double -> Double -> Double -> Double
clampv v a b = if isNaN v then a else if v < a then a else if v > b then b else v

clampI :: Int -> Int -> Int -> Int
clampI v a b = max a (min b v)

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

f2 :: Double -> Float                         -- 描くときの Float（NaN・∞ は 0）
f2 v = if isFin v then realToFrac v else 0

i2f :: Int -> Float
i2f = fromIntegral

i2d :: Int -> Double
i2d = fromIntegral

sumOf :: [Double] -> Double                   -- 左から順に足す（JavaScript の for と同じ順番）
sumOf = foldl' (+) 0

-- Math.max(...a)・Math.min(...a)（空なら −∞・+∞）
maxL, minL :: [Double] -> Double
maxL = foldl' max (-1 / 0)
minL = foldl' min (1 / 0)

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

setAt :: Int -> a -> [a] -> [a]
setAt i v xs = [if k == i then v else x | (k, x) <- zip [0 ..] xs]

-- 文字列を sep でつなぐ（JavaScript の join）
joinWith :: String -> [String] -> String
joinWith sep xs = case xs of
  [] -> ""
  (x : rest) -> x ++ concatMap (sep ++) rest

-- 負の数の「-」を「−」に（p5.js 版の String(v).replace('-', '−')）
showI :: Int -> String
showI v = if v < 0 then '−' : show (negate v) else show v

-- 数を書く（p5.js 版の fmtN：toFixed(d)。"-0.00" は "0.00"、負は "−"。∞ は画面では inf）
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

-- v.toExponential(d)（例 8.9e-16）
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

-- +v.toFixed(d)（小数 d 桁に丸めた数。目盛りに使う）
roundFix :: Int -> Double -> Double
roundFix d v = if isFin v then read (map (\c -> if c == '−' then '-' else c) (fmtN v d)) else 0

inBox :: Float -> Float -> Float -> Float -> Float -> Float -> Bool
inBox mx my x y w h = mx >= x && mx <= x + w && my >= y && my <= y + h

-- ---- 種つきの乱数（mulberry32。同じ種なら毎回同じ列 → 同じ例をくり返せる。p5.js 版と同じ列）
newtype Rng = Rng Word32

rndOut :: Word32 -> Double
rndOut a =
  let t1 = (a `xor` (a `shiftR` 15)) * (a .|. 1)
      t2 = t1 `xor` (t1 + (t1 `xor` (t1 `shiftR` 7)) * (t1 .|. 61))
  in fromIntegral (t2 `xor` (t2 `shiftR` 14)) / 4294967296

-- 乱数を順に引く計算（p5.js 版で rnd() を呼ぶ順をそのまま書ける）。状態 = いまの乱数の列
newtype R a = R { runR :: Rng -> (a, Rng) }

instance Functor R where
  fmap f (R g) = R (\s -> case g s of (a, s') -> (f a, s'))
instance Applicative R where
  pure a = R (\s -> (a, s))
  R f <*> R g = R (\s -> case f s of (h, s1) -> case g s1 of (a, s2) -> (h a, s2))
instance Monad R where
  R g >>= k = R (\s -> case g s of (a, s1) -> runR (k a) s1)

rngOf :: Int -> Rng
rngOf s = let w = fromIntegral s :: Word32 in Rng (if w == 0 then 1 else w)

-- seedRng(s) してから計算した結果だけ
withSeed :: Int -> R a -> a
withSeed s m = fst (runR m (rngOf s))

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\(Rng s) -> let a = s + 0x6d2b79f5 in (rndOut a, Rng a))

floorI :: Double -> Int
floorI v = if isNaN v || isInfinite v then 0 else floor (clampv v (-1e15) 1e15)

rndInt :: Int -> R Int                        -- 0〜n−1 の整数
rndInt n = fmap (\u -> min (n - 1) (floorI (u * i2d n))) rnd

rndBetween :: Int -> Int -> R Int             -- a〜b の整数
rndBetween a b = fmap (a +) (rndInt (b - a + 1))

-- n 回くり返して結果を順に集める
replicateR :: Int -> R a -> R [a]
replicateR n m = if n <= 0 then pure [] else do { x <- m; xs <- replicateR (n - 1) m; pure (x : xs) }

-- 乱数を使う左たたみ込み（JavaScript の for で状態を書きかえていく計算）
foldlR :: (b -> a -> R b) -> b -> [a] -> R b
foldlR f = go
  where go acc [] = pure acc
        go acc (x : xs) = f acc x >>= \a -> acc `seq` go a xs

-- ---- 大きな整数（Integer）の道具：整数の計算は全部ぴったり。小数にするのは log を取るときだけ
-- 付値 v_p(n)：n が p で何回割れるか。0 は何回でも割れるので「∞」のかわりに大きな数 infV
infV :: Int
infV = 1000000

vpOf :: Integer -> Integer -> Int
vpOf n0 p = if n0 == 0 then infV else go (abs n0) 0
  where go n k = if n `rem` p == 0 then go (n `quot` p) (k + 1) else k

primesUpTo :: Int -> [Int]                    -- n 以下の素数（ふるい）
primesUpTo n = sieve [2 .. n]
  where sieve (p : xs) = if p * p > n then p : xs else p : sieve [x | x <- xs, x `mod` p /= 0]
        sieve [] = []

isPrimeNum :: Int -> Bool
isPrimeNum n = n >= 2 && all (\d -> n `mod` d /= 0) (takeWhile (\d -> d * d <= n) [2 ..])

-- 素因数分解（試し割り）→ [(p, 指数)]
factorBig :: Integer -> [(Integer, Int)]
factorBig n0 = if abs n0 < 2 then [] else go (abs n0) 2 (0 :: Int)
  where
    go n d cnt
      | d * d > n || cnt >= 3000000 = [(n, 1) | n > 1]
      | n `rem` d == 0 = let (e, m) = strip n d 0 in (d, e) : go m (next d) (cnt + 1)
      | otherwise = go n (next d) (cnt + 1)
    next d = if d == 2 then 3 else d + 2
    strip n d e = if n `rem` d == 0 then strip (n `quot` d) d (e + 1) else (e, n)

-- 自然対数 log n（n > 0。とても大きくても OK：上の 16 桁と桁数から）
bigLn :: Integer -> Double
bigLn n =
  let s = show n
      len = length s
  in if len <= 15 then log (fromInteger n) else log (read (take 16 s) :: Double) + i2d (len - 16) * log 10

bBinom :: Int -> Int -> Integer                -- 二項係数 C(n, k)（ぴったり）
bBinom n k0
  | k0 < 0 || k0 > n = 0
  | otherwise = let k = min k0 (n - k0) in foldl' (\r i -> (r * fromIntegral (n - k + i)) `quot` fromIntegral i) 1 [1 .. k]

bPow :: Integer -> Int -> Integer
bPow b e = if e <= 0 then 1 else b ^ e

-- 大きな数の書き方（22 桁をこえたら、上の 8 桁と桁数）
bStr :: Integer -> String
bStr n = let s = show n in if length s > 22 then take 8 s ++ "...(" ++ show (length s) ++ " digits)" else (if n < 0 then '−' : drop 1 s else s)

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
  , sayR xl (gx g + gw g) (gy g + gh g + 38) 14 (col ink)
  , say yl (gx g) (gy g - 8) 14 (col ink) ]
-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w。1 以下は細い線）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> if w <= 1 then Line pts else thickPath w pts
  _ -> Blank
-- 凡例：items = [(色, 名前)]
legendRows :: Float -> Float -> [(RGB, String)] -> Picture
legendRows x y items = Pictures
  [ Pictures [ Color (col c) (lineW 3 (x, yy) (x + 18, yy)), sayLM s (x + 26) yy 14 (col ink) ]
  | (k, (c, s)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]

-- ---- ガウス整数 a + b·i（a, b はふつうの整数。ここでは小さい数だけ使う）
type GI = (Int, Int)

gNorm :: GI -> Int                            -- ノルム N(a + bi) = a² + b²
gNorm (a, b) = a * a + b * b

gMul :: GI -> GI -> GI
gMul (a, b) (c, d) = (a * c - b * d, a * d + b * c)

gDivides :: GI -> GI -> Bool                  -- d が z を割り切るか
gDivides d@(d0, d1) (z0, z1) = let n = gNorm d
                                   re = z0 * d0 + z1 * d1
                                   im = z1 * d0 - z0 * d1
                               in n > 0 && re `rem` n == 0 && im `rem` n == 0

gQuot :: GI -> GI -> GI
gQuot (z0, z1) d@(d0, d1) = let n = gNorm d in ((z0 * d0 + z1 * d1) `quot` n, (z1 * d0 - z0 * d1) `quot` n)

-- p = a² + b²（a ≤ b）。なければ Nothing
twoSquares :: Int -> Maybe GI
twoSquares p = headOr Nothing [ Just (a, b) | a <- takeWhile (\a -> a * a < p) [1 ..], let b = round (sqrt (fromIntegral (p - a * a) :: Double)) :: Int, b >= a, a * a + b * b == p ]

isGaussPrime :: GI -> Bool                    -- ノルムが素数、または片方が 0 でもう片方が 4 で割って 3 余る素数
isGaussPrime (a0, b0) =
  let a = abs a0
      b = abs b0
  in if a == 0 || b == 0 then let m = a + b in isPrimeNum m && m `mod` 4 == 3 else isPrimeNum (a * a + b * b)

-- ガウス整数の素因数分解：(π, 指数 e, 下にある素数 p, ノルム N(π))（単数 ±1, ±i は除く）
data GF = GF { gfPi :: !GI, gfE :: !Int, gfP :: !Int, gfNp :: !Int }

gFactor :: GI -> [GF]
gFactor z = if gNorm z == 0 then [] else go 2 (gNorm z) z
  where
    go p n rest
      | p > n = []
      | n `mod` p /= 0 || not (isPrimeNum p) = go (p + 1) n rest
      | otherwise =
          let cands = if p == 2 then [(1, 1)] else if p `mod` 4 == 3 then [(p, 0)] else case twoSquares p of
                        Just (a, b) -> [(a, b), (a, negate b)]
                        Nothing -> []
              (found, rest') = foldl' (\(acc, r) pi' -> let (e, r') = strip pi' r 0 in (if e > 0 then acc ++ [GF pi' e p (gNorm pi')] else acc, r')) ([], rest) cands
          in found ++ go (p + 1) (divOut n p) rest'
    strip pi' r e = if gDivides pi' r then strip pi' (gQuot r pi') (e + 1) else (e, r)
    divOut n p = if n `mod` p == 0 then divOut (n `div` p) p else n

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- 罫線の入った帳簿の紙（p5.js 版の paperBg）
paperBg :: Env -> Picture
paperBg env = Pictures
  ( Color (col paper) (rectTL 0 0 (envW env) (envH env))
  : Color (col (214, 170, 150)) (Line [(18.5, 0), (18.5, envH env)])
  : [ Color (col rulec) (Line [(0, y + 0.5), (envW env, y + 0.5)]) | y <- takeWhile (< envH env) [92, 120 ..] ] )

-- 矢印（太さ wt、先の大きさ hs）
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

-- 画面の文字は ASCII だけ（∞ や − などは近い ASCII に直す）
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '∞' -> "inf"; '−' -> "-"; '–' -> "-"; '×' -> "x"; '≈' -> "~"; '≤' -> "<="; '≥' -> ">="; '→' -> "->"; '←' -> "<-"
          '·' -> "."; '…' -> "..."; '✓' -> "OK"; '✗' -> "x"; 'π' -> "pi"; 'δ' -> "delta"; 'ℓ' -> "l"; '′' -> "'"
          '²' -> "^2"; '³' -> "^3"; '±' -> "+-"; 'Σ' -> "sum "; 'Π' -> "prod "; '√' -> "sqrt"; '≠' -> "!="; '⇔' -> "<=>"
          '‖' -> "||"; '₂' -> "2"; '⋯' -> "..."; '≡' -> "=="; '|' -> "|"; '（' -> " ("; '）' -> ")"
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

-- 左揃え・右揃えで上下は中央
sayLM, sayRM :: String -> Float -> Float -> Float -> Color -> Picture
sayLM s x y size c = say s x (y + size * 0.4) size c
sayRM s x y size c = sayR s x (y + size * 0.4) size c

-- 上が y の文字（textAlign(…, TOP)）。center = True なら中央揃え
sayT :: String -> Float -> Float -> Float -> Color -> Bool -> Picture
sayT s x y size c center = (if center then sayC else say) s x (y + size * 0.85) size c

-- p5.js 版の note(s, x, y, 色, 大きさ)：左揃え・BASELINE（大きさは 14 より小さくしない）
note :: String -> Float -> Float -> RGB -> Float -> Picture
note s x y c sz = say s x y (max 14 sz) (col c)

-- p5.js 版の noteC：中央揃え・上下も中央
noteC :: String -> Float -> Float -> RGB -> Float -> Picture
noteC s x y c sz = sayM s x y (max 14 sz) (col c)

-- 幅 w に折り返して、行の間 lh で書く
noteWrap :: String -> Float -> Float -> Float -> RGB -> Float -> Float -> Picture
noteWrap s x y w c sz lh = Pictures [ note ln x (y + lh * i2f i) c sz | (i, ln) <- zip [0 :: Int ..] (wrapText w (max 14 sz) s) ]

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

-- 左上が (x, y) の塗りつぶした長方形（幅・高さが負でもよい）
rectTL :: Float -> Float -> Float -> Float -> Picture
rectTL x y w h = rect (x + w / 2) (y + h / 2) (abs w) (abs h)

-- 左上が (x, y) の長方形の枠（太さ wt）
frameTL :: Float -> Float -> Float -> Float -> Float -> Picture
frameTL wt x y w h = if wt <= 1 then Line [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]
                     else thickPath wt [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y - wt / 2)]

hyp :: Float -> Float -> Float
hyp a b = sqrt (a * a + b * b)

-- 太さ wt の線分（1 以下は細い線）
lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

-- パネル（p5.js 版の panelBox）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Pictures [Color (col panelc) (rectTL x y w h), Color (col linec) (frameTL 1 x y w h)]

-- 確かさの段の色：[classical] 緑、[claimed] 赤茶、[reading] 金
tierCol :: String -> RGB
tierCol k = if k == "[classical]" then greenc else if k == "[claimed]" then redc else goldc

-- 左上の見出し、確かさの段（[classical] [claimed] [reading]）、操作の説明（幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> [String] -> Picture
hudTitle env t s tiers = Pictures
  ( say t 30 38 22 (col ink)
  : [ say k x 37 15 (col (tierCol k)) | (k, x) <- zip tiers (scanl (\x k -> x + textW k 15 + 8) (30 + textW t 22 + 16) tiers) ]
  ++ [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ] )

-- 押されたキー（矢印・数字・文字）を小さな名前にまとめる
data KeyP = KRight | KLeft | KUp | KDown | KSpace | KBack | KChar Char | KOther deriving Eq

keyOf :: Event -> KeyP
keyOf ev = case ev of
  EventKey (SpecialKey KeyRight) Down _ _ -> KRight
  EventKey (SpecialKey KeyLeft) Down _ _ -> KLeft
  EventKey (SpecialKey KeyUp) Down _ _ -> KUp
  EventKey (SpecialKey KeyDown) Down _ _ -> KDown
  EventKey (SpecialKey KeySpace) Down _ _ -> KSpace
  EventKey (SpecialKey KeyBackspace) Down _ _ -> KBack
  EventKey (SpecialKey KeyDelete) Down _ _ -> KBack
  EventKey (Char '\b') Down _ _ -> KBack
  EventKey (Char c) Down _ _ -> KChar c
  _ -> KOther

-- 左クリックの位置（p5.js の座標）
clickAt :: Env -> Event -> Maybe (Float, Float)
clickAt env ev = case ev of
  EventKey (MouseButton LeftButton) Down _ pos -> Just (toP5 env pos)
  _ -> Nothing

isSaveKey :: KeyP -> Bool
isSaveKey k = k == KChar 's' || k == KChar 'S'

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
drawSelfTest env rs = say (selfTestLine rs) (envW env - 200) (envH env - 14) 14 (if all snd rs then col greenc else col redc)
