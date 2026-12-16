-- ============================================
-- 09 桁と 2 つの素数 ─ 合同式は【古典】（フェルマーの小定理）／役割の分け方は【主張】
-- 【主張】OpenAI の原稿の筋書きでは、数える素数 p（たくさん）とは別に、補助の素数 q を 1 つ決める。
--   ・重複度 m は q のべき（m = q^u）にとる。すると全部の整数 b で b^m ≡ b（mod q）。m 乗しても q で割ったあまりは変わらない
--   ・出力は y = Y0 + q^m·Y1。Y0 は q 進法の「ふつうの m 桁」、Y1 は「余分な A 桁」。大きさは log y ≤ (m + A)·log q
--   ・p（≠ q）にとって q^m は割り切れない数（単数）。p での割り切れ（タグ）は y 全体で考える。q では「余分な桁の情報」を測る
-- このスケッチは、合同式と q 進法の表示だけを正確な整数（Integer）で確かめる
-- 操作：← → q　↑ ↓ u（m = q^u）　A / Z 余分な桁の数　N 新しい数　S 画面を保存（SVG）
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

qlist09 :: [Int]
qlist09 = [3, 5, 7]                           -- ★ 補助の素数 q の候補

data World = World
  { wQIdx  :: !Int
  , wU     :: !Int                            -- m = q^u
  , wExtra :: !Int                            -- 余分な桁の数 A
  , wSeed  :: !Int
  , wTest  :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "92-09 Digits and two primes" world0)
  { skBack  = col boardc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World 0 2 3 92 []

-- 出力 y = Y0 + q^m·Y1（桁は下から。いちばん上の桁は 0 にしない）
data Output = Output { oQ, oM, oA :: !Int, oY0, oY1, oY :: !Integer, oLow, oHigh :: [Int] }

-- 種から Y0（m 桁）と Y1（A 桁）を作る：桁を下から 1 つずつ引く（Y0 の m 個 → Y1 の A 個の順）
makeOutput :: Int -> Int -> Int -> Int -> Output
makeOutput q m aa seed = withSeed seed $ do
  low <- replicateR m (rndInt q)
  high <- mapM (\i -> if i == aa - 1 then fmap (+ 1) (rndInt (q - 1)) else rndInt q) [0 .. aa - 1]
  let bq = toInteger q
      fromDigits ds = foldr (\d acc -> acc * bq + toInteger d) 0 ds
      y0 = fromDigits low
      y1 = fromDigits high
  pure (Output q m aa y0 y1 (y0 + bq ^ m * y1) low high)

numOf :: World -> Output
numOf w = let q = at' qlist09 (wQIdx w) 3 in makeOutput q (q ^ wU w) (wExtra w) (wSeed w)

draw :: Env -> World -> Picture
draw env w = view env
  ( [ boardBg env
    , hudTitle env ("Digits and two primes: helper prime q = " ++ show q ++ ", multiplicity m = q^" ++ show (wU w) ++ " = " ++ show m) "<- -> q   Up/Down u (m = q^u)   A / Z number of extra digits   N new number   S save" "[classical] congruence / [claimed] roles"
    , panelBox x0 y0 (envW env - 100) 170
    , note "If m is a power of q, b^m mod q is b itself (bottom row: power m + 1, not a power of q)" (x0 + 16) (y0 + 26) chalk 14 ]
  ++ [ note s (x0 + 16) (y0 + 62 + i2f i * 34) c 14 | (i, s, c) <- [(0 :: Int, "b", dimc), (1, "b^" ++ show m ++ " mod " ++ show q, yel), (2, "b^" ++ show (m + 1) ++ " mod " ++ show q, dimc)] ]
  ++ concat [ [ note (show b) (x + 8) (y0 + 62) chalk 15
              , Color (col (if r1 == b then okc else badc)) (rectTL x (y0 + 78) (cw - 6) 24)
              , sayM (show r1) (x + (cw - 6) / 2) (y0 + 90) 14 (col boardc)
              , Color (col (if r2 == b then (60, 96, 84) else (104, 64, 70))) (rectTL x (y0 + 112) (cw - 6) 24)
              , sayM (show r2) (x + (cw - 6) / 2) (y0 + 124) 14 (col chalk) ]
            | b <- [0 .. q - 1], let x = x0 + 180 + i2f b * cw
            , let r1 = fromInteger (modPow (toInteger b) (toInteger m) (toInteger q)) :: Int
            , let r2 = fromInteger (modPow (toInteger b) (toInteger (m + 1)) (toInteger q)) :: Int ]
  ++ [ note "-> a digit (0 to q - 1) keeps its remainder mod q after the m-th power: \"m-fold, but only one piece of info mod q\"" (x0 + 16) (y0 + 158) dimc 14
     , panelBox x0 y1 (envW env - 100) 210
     , note ("Output y = Y0 + q^m Y1 in base q (right = low digits): the usual m = " ++ show m ++ " digits (blue) + A = " ++ show aa ++ " extra digits (yellow)") (x0 + 16) (y1 + 26) chalk 14 ]
  ++ concat [ [ Color (col yel) (rectTL cx (y1 + 48) 22 30), sayM (show d) (cx + 11) (y1 + 63) 15 (col boardc) ]
            | (k, d) <- zip [0 :: Int ..] (reverse (oHigh num)), let cx = x0 + 20 + i2f k * 26 ]
  ++ [ say ("... (" ++ show cut ++ " digits) ...") cutX (y1 + 63 + 14 * 0.4) 14 (col dimc) | cut > 0 ]
  ++ concat [ [ Color (col sky) (rectTL cx (y1 + 48) 22 30), sayM (show d) (cx + 11) (y1 + 63) 15 (col boardc) ]
            | (k, d) <- zip [0 :: Int ..] (reverse (take showLow (oLow num))), let cx = lowX + i2f k * 26 ]
  ++ [ note ("y = " ++ (if length ys > 70 then take 40 ys ++ "... (" ++ show (length ys) ++ " decimal digits)" else ys)) (x0 + 16) (y1 + 108) dimc 14
     , note ("size log y = " ++ fmtN ly 3) (x0 + 16) (y1 + 140) chalk 14
     , Color (col chalk) (rectTL (x0 + 250) (y1 + 128) (f2 ly * sc) 14)
     , note ("bound (m + A) log q = " ++ fmtN (i2d (m + aa) * lq) 3) (x0 + 16) (y1 + 166) dimc 14
     , Color (col sky) (rectTL (x0 + 250) (y1 + 154) (i2f m * f2 lq * sc) 14)
     , Color (col yel) (rectTL (x0 + 250 + i2f m * f2 lq * sc) (y1 + 154) (i2f aa * f2 lq * sc) 14)
     , note ("usual digits m log q = " ++ fmtN (i2d m * lq) 2 ++ "  /  extra digits A log q = " ++ fmtN (i2d aa * lq) 2 ++ " (" ++ fmtN ((100 * i2d aa) / i2d (m + aa)) 1 ++ " % of all)") (x0 + 16) (y1 + 194) dimc 14
     , panelBox x0 y2 hw (envH env - y2 - 40)
     , panelBox (x0 + hw + 20) y2 hw (envH env - y2 - 40)
     , note ("Counted prime p (not q; e.g. p = " ++ show pOther ++ ")") (x0 + 16) (y2 + 26) sky 15 ]
  ++ [ note s (x0 + 16) (y2 + 54 + i2f i * 21) (if i >= 3 then yel else dimc) 14
     | (i, s) <- zip [0 :: Int ..] [ "q^m mod p = " ++ show (modPow (toInteger q) (toInteger m) (toInteger pOther)) ++ " (not 0)", "-> for p, q^m is not divisible.", "   The extra digits Y1 cannot be dropped mod p", "[claimed] so every part of y must carry", "   m divisibilities (tags) at p" ] ]
  ++ [ note ("helper prime q = " ++ show q) (x0 + hw + 36) (y2 + 26) yel 15 ]
  ++ [ note s (x0 + hw + 36) (y2 + 54 + i2f i * 21) (if i >= 3 then yel else dimc) 14
     | (i, s) <- zip [0 :: Int ..] [ "y mod q = lowest digit = " ++ show (oY num `mod` toInteger q), "y mod q^m = Y0 (all the usual digits)", "the extra digits Y1 sit above q^m", "[claimed] the proof bounds from above and below", "   how much new info the extra digits carry (15)" ] ]
  ++ [ drawSelfTest env (wTest w) ] )
  where
    num = numOf w
    q = oQ num
    m = oM num
    aa = oA num
    x0 = 50
    y0 = 118
    cw = min 64 ((envW env - 320) / i2f q)
    y1 = y0 + 200
    maxCells = floor ((envW env - 200) / 26) :: Int
    showLow = min m (maxCells - aa - 2)
    cut = m - showLow
    cutX = x0 + 20 + i2f aa * 26 + 8
    lowX = cutX + (if cut > 0 then 104 else 0)
    ys = show (oY num)
    ly = bigLog (oY num)
    lq = log (i2d q)
    sc = (envW env - 440) / (i2f (m + aa) * f2 lq)
    y2 = y1 + 232
    hw = (envW env - 120) / 2
    pOther = if q == 3 then 5 else 3 :: Int

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (SpecialKey KeyRight) Down _ _ -> pure w { wQIdx = min (length qlist09 - 1) (wQIdx w + 1) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure w { wQIdx = max 0 (wQIdx w - 1) }
  EventKey (SpecialKey KeyUp) Down _ _ -> pure w { wU = min 3 (wU w + 1) }
  EventKey (SpecialKey KeyDown) Down _ _ -> pure w { wU = max 1 (wU w - 1) }
  EventKey (Char c) Down _ _
    | c == 'a' || c == 'A' -> pure w { wExtra = min 8 (wExtra w + 1) }
    | c == 'z' || c == 'Z' -> pure w { wExtra = max 1 (wExtra w - 1) }
    | c == 'n' || c == 'N' -> pure w { wSeed = wSeed w + 1 }
    | c == 's' || c == 'S' -> saveSvg "digits_and_two_primes" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 上の表で、b^m の段が全部緑（b と同じ）になるのを q = 3, 5, 7 で確かめよう。下の段（m + 1 乗）は？
-- 2. u を上げると m = q^u は急にふえる。余分な桁 A·log q が全体に占める割合はどうなる？
-- 3. なぜ m を「q のべき」にするのか。m = 10 だと上の表はどうなるか、GHCi で modPow 2 10 3 を試そう
-- 4. 余分な桁は大きさのうえではほとんど無料。では、その桁が運ぶ「情報」は無料だろうか？（10・11・15 へ）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let pows = [ modPow b (q ^ u) q == b `mod` q | q <- map toInteger qlist09, u <- [1 .. 3 :: Int], b <- [0 .. 50] ]
      outs = [ (q, m, makeOutput q m 3 sd) | q <- qlist09, u <- [1 .. 2 :: Int], sd <- [1 .. 5], let m = q ^ u ]
      okD = and [ back == oY o && length ds == m + 3 && take m ds == oLow o && drop m ds == oHigh o
                | (q, m, o) <- outs, let ds = digitsBase (oY o) (toInteger q), let back = foldr (\d acc -> acc * toInteger q + toInteger d) 0 ds ]
      okS = and [ oY o `mod` qm == oY0 o && oY o `div` qm == oY1 o && oY o < toInteger q ^ (m + 3) && not (bigLog (oY o) > i2d (m + 3) * log (i2d q) + 1e-9)
                | (q, m, o) <- outs, let qm = toInteger q ^ m ]
      okU = and [ modPow (toInteger q) (toInteger m) p /= 0 | (q, m, _) <- outs, p <- [2, 3, 5, 7, 11], p /= toInteger q ]
      a = makeOutput 5 25 3 7
      b = makeOutput 5 25 3 7
      c = makeOutput 5 25 3 8
  in [ ("b^(q^u) ≡ b（mod q）：q = 3, 5, 7、u = 1, 2, 3、b = 0〜50 の " ++ show (length pows) ++ " 組", and pows && length pows == 459)
     , ("q のべきでない指数では成り立たない例：2^4 = 16 ≡ 1（mod 3）は 2 とちがう", modPow 2 4 3 == 1)
     , ("y を q 進法の桁にして戻すと y、下の m 桁が Y0、上の A 桁が Y1（30 個の数で）", okD)
     , ("y mod q^m = Y0、y ÷ q^m = Y1、y < q^(m + A)、log y ≤ (m + A)·log q", okS)
     , ("p ≠ q なら q^m は p で割り切れない（p = 2, 3, 5, 7, 11）", okU)
     , ("同じ種なら同じ数、種がちがえばちがう数", oY a == oY b && oY a /= oY c) ]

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

-- v.toPrecision(k)（有効数字 k 桁。とても小さい・大きいときは指数の書き方）
toPrecJs :: Int -> Double -> String
toPrecJs k v
  | not (isFin v) = jsNum v
  | v == 0 = toFixedJs (k - 1) 0
  | otherwise =
      let r = roundPrec k v
          e = floor (logBase 10 (abs r) + 1e-12) :: Int
      in if e < -6 || e >= k then toExpN (k - 1) v else toFixedJs (k - 1 - e) v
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
