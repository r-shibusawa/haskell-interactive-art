-- ============================================
-- 14 1/2 はどこから来るか ─ 【読み】（Eto の解説による読み方）。不等式の形は【主張】の原稿のもの
-- 【読み】この議論の筋書きでは、重複度 m について 3 つの量をつり合わせる：
--   ・利得：実部 β のゼロ点は、素数の和に X^(β − 1) の割合のずれを作る（01）。m 個のタグで m 倍 → m·X^(β − 1)。これが m^ξ より大きくなければならない
--   ・費用：m 個の因子がそれぞれ 1/m の運動量を持つので、1 つあたり約 m、合わせて約 m²（「角度の予算」）。これが X より小さくなければならない：m^(2 + 60ξ) = o(X)
--   ・予算：X に比例
-- m = X^a と書くと、2 つの条件は指数の不等式になる：　(1 − ξ)·a > 1 − β　と　(2 + 60ξ)·a < 1　（ξ = δ/1000）
-- 両方をみたす a があるのは、β が 1/2 より（ほんの少し）大きいときだけ。原稿の選び方は a = 1/2 − δ、10δ < β − 1/2。
-- 曲線の場合（05）の「重複度 r、極の位数 r·r ≈ Q」と同じ形。リーマン予想が証明されたと言っているのではない：しくみの説明
-- 操作：← → 仮定するゼロ点の実部 β　↑ ↓ 余裕 δ　S 画面を保存（SVG）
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

data World = World
  { wBeta  :: !Double                         -- ★ 仮定するゼロ点の実部 β（最初は 0.7）
  , wDelta :: !Double                         -- ★ 余裕 δ（最初は 0.01）
  , wTest  :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "92-14 Where one half comes from" world0)
  { skBack  = col boardc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World 0.7 0.01 []

xiOf :: Double -> Double
xiOf d = d / 1000

gainOk :: Double -> Double -> Double -> Bool  -- m·X^(β − 1) ≫ m^ξ　⇔　a + β − 1 > ξ·a
gainOk a b d = (1 - xiOf d) * a > 1 - b

costOk :: Double -> Double -> Bool            -- m^(2 + 60ξ) = o(X)　⇔　(2 + 60ξ)·a < 1
costOk a d = (2 + 60 * xiOf d) * a < 1

aLow :: Double -> Double -> Double            -- 利得の条件の下の端
aLow b d = (1 - b) / (1 - xiOf d)

aHigh :: Double -> Double                     -- 費用の条件の上の端
aHigh d = 1 / (2 + 60 * xiOf d)

draw :: Env -> World -> Picture
draw env w = view env
  ( [ boardBg env
    , hudTitle env "Where 1/2 comes from: gain ~ m, cost ~ m^2, budget ~ X" "<- -> assumed real part beta   Up/Down margin delta   S save   (inequalities from the [claimed] paper)" "[reading] as read by Eto"
    , plotAxes g "assumed real part beta of a zero" "exponent a of the multiplicity (m = X^a)" [0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 1] [0, 0.25, 0.5, 0.75, 1]
    , Color (colA 40 sky) (rectTL (gx g) (gY g hi) (gw g) (gY g 0 - gY g hi))
    , Color (colA 40 pink) (Polygon [(gX g 0.4, gY g 1), (gX g 1, gY g 1), (gX g 1, gY g 0), (gX g 0.4, gY g (aLow 0.4 d))])
    , Color (colA 150 yel) (Polygon [(gX g bCross, gY g hi), (gX g 1, gY g hi), (gX g 1, gY g 0)])
    , Color (col sky) (lineW 2 (gx g, gY g hi) (gx g + gw g, gY g hi))
    , Color (col pink) (lineW 2 (gX g 0.4, gY g (aLow 0.4 d)) (gX g 1, gY g 0))
    , Color (col chalk) (dashLine 1 (gX g 0.5) (gy g) (gX g 0.5) (gy g + gh g) 4 5)
    , note "beta = 1/2 (critical line)" (gX g 0.5 + 6) (gy g + 16) chalk 14
    , note "cost OK: a < 1/(2 + 60 xi)" (gx g + 10) (gY g hi + 18) sky 14
    , note "gain OK: a > (1 - beta)/(1 - xi)" (gX g 0.62) (gY g 0.62) pink 14
    , note "both OK" (gX g 0.86) (gY g 0.36) boardc 14
    , Color (col (if okG && okC then okc else badc)) (circleAt (gX g b) (gY g aPick) 14)
    , Color (col chalk) (ringAt (gX g b) (gY g aPick) 20 1)
    , note "the paper's choice a = 1/2 - delta" (gX g b + 14) (gY g aPick + 5) chalk 14
    , panelBox px py (envW env - px - 30) (envH env - py - 50) ]
  ++ [ note s (px + 16) y c sz | (s, c, sz, y) <- placed, not (null s) ]
  ++ [ drawSelfTest env (wTest w) ] )
  where
    b = wBeta w
    d = wDelta w
    g = G 90 130 (min 620 (envW env - 620)) (envH env - 250) 0.4 1 0 1
    hi = aHigh d
    bCross = 1 - hi * (1 - xiOf d)            -- 2 本の線が交わる β
    aPick = 0.5 - d
    okG = gainOk aPick b d
    okC = costOk aPick d
    okD = 10 * d < b - 0.5
    lo = aLow b d
    px = gx g + gw g + 50
    py = 120
    rows = [ ("assume a zero with real part beta = " ++ fmtN b 3, chalk, 15), ("margin delta = " ++ fmtN d 4 ++ "   xi = delta/1000 = " ++ toExpN 1 (xiOf d), chalk, 14), ("", dimc, 6)
           , ("gain condition: a > " ++ fmtN lo 6, pink, 14), ("cost condition: a < " ++ fmtN hi 6, sky, 14)
           , (if lo < hi then "-> width of the a satisfying both = " ++ fmtN (hi - lo) 6 else "-> no a satisfies both (width " ++ fmtN (hi - lo) 6 ++ ")", if lo < hi then okc else badc, 15), ("", dimc, 6)
           , ("the paper's choice a = 1/2 - delta = " ++ fmtN aPick 4 ++ ":", chalk, 14)
           , ("  gain " ++ (if okG then "OK" else "x") ++ "  cost " ++ (if okC then "OK" else "x") ++ "  10 delta < beta - 1/2 " ++ (if okD then "OK" else "x"), if okG && okC && okD then okc else badc, 15), ("", dimc, 6)
           , ("boundary: the two lines cross at beta = " ++ fmtN bCross 6, yel, 14), ("-> 1/2 as delta -> 0. Hence \"1/2\"", yel, 14), ("", dimc, 6)
           , ("compare with curves (05) [reading]", chalk, 14), ("  curves: mult. r, pole order r r ~ Q -> sqrt Q", dimc, 14)
           , ("  primes: mult. m, cost m m << X -> m < sqrt X", dimc, 14), ("  Only the shape is alike: for curves r^2 = Q is an", dimc, 14)
           , ("  equality; here a one-sided inequality needs delta", dimc, 14), ("", dimc, 6)
           , ("This explains why 1/2 is the boundary in this", pink, 14), ("argument. It does not mean that the Riemann", pink, 14)
           , ("hypothesis is proved (the paper is not refereed)", pink, 14) ]
    placed = snd (foldl' (\(yy, acc) (s, c, sz) -> (yy + sz + 9, acc ++ [(s, c, sz, yy)])) (py + 30, []) rows)

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (SpecialKey KeyRight) Down _ _ -> pure w { wBeta = min 0.99 (i2d (jsRound ((wBeta w + 0.01) * 100)) / 100) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure w { wBeta = max 0.4 (i2d (jsRound ((wBeta w - 0.01) * 100)) / 100) }
  EventKey (SpecialKey KeyUp) Down _ _ -> pure w { wDelta = min 0.2 (i2d (jsRound (wDelta w * 2 * 1e5)) / 1e5) }
  EventKey (SpecialKey KeyDown) Down _ _ -> pure w { wDelta = max 0.00125 (i2d (jsRound ((wDelta w / 2) * 1e5)) / 1e5) }
  EventKey (Char c) Down _ _ | c == 's' || c == 'S' -> saveSvg "where_one_half_comes_from" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. β を 0.7 から 0.5 へ下げていこう。緑の丸が赤に変わるのは β がいくつのとき？ δ を小さくすると、その境目は？
-- 2. 黄色い三角形（両方 OK）の左の先は、どこを指している？ δ を変えると動く？
-- 3. もし費用が m² ではなく m³ に比例していたら、境目は 1/2 ではなくいくつになる？（★ costOk の 2 を 3 に変えてみよう。自己テストは ✗ になる）
-- 4. 曲線の場合の「r·r ≈ Q」と、素数の場合の「m·m ≪ X」。同じところとちがうところを 1 つずつ挙げよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let b = 0.7
      d = 0.01
      okHalf = all (\dd -> not (aLow 0.5 dd < aHigh dd)) [0.1, 0.01, 0.001, 0.0001]
      cases = [ (bb, dd) | bb <- takeWhile (< 0.995) (iterate (+ 0.05) 0.55), dd <- [0.04, 0.01, 0.001], not (10 * dd >= bb - 0.5) ]
      okAll = all (\(bb, dd) -> gainOk (0.5 - dd) bb dd && costOk (0.5 - dd) dd) cases
      cr dd = 1 - aHigh dd * (1 - xiOf dd)
      xBig = 1e12
      m = xBig ** 0.49
      lhs = m * xBig ** (b - 1)
      mXi = m ** xiOf d
      cost = m ** (2 + 60 * xiOf d)
  in [ ("β = 0.7、δ = 0.01、m = X^(1/2 − δ)：利得の条件も費用の条件も成り立つ（指数でくらべる）", gainOk (0.5 - d) b d && costOk (0.5 - d) d)
     , ("同じ β、δ で m = X^0.6 にすると、費用の条件 m^(2 + 60ξ) = o(X) がこわれる", gainOk 0.6 b d && not (costOk 0.6 d))
     , ("m = X^0.2 のように小さすぎると、利得の条件 m·X^(β − 1) ≫ m^ξ がこわれる", not (gainOk 0.2 b d) && costOk 0.2 d)
     , ("β = 1/2 ちょうどでは、どの δ でも両方をみたす a がない（下の端 > 上の端）", okHalf)
     , ("10δ < β − 1/2 なら、a = 1/2 − δ はいつも両方の条件をみたす（" ++ show (length cases) ++ " 組）", okAll && length cases >= 15)
     , ("2 本の線が交わる β は 1/2 より大きく、δ → 0 で 1/2 に近づく（δ = 0.1：" ++ fmtN (cr 0.1) 5 ++ "、δ = 0.0001：" ++ fmtN (cr 0.0001) 7 ++ "）", cr 0.1 > cr 0.001 && cr 0.001 > cr 0.0001 && cr 0.0001 > 0.5 && cr 0.0001 - 0.5 < 1e-5)
     , ("数で確かめる（X = 10¹²、m = X^0.49、β = 0.7）：m·X^(β − 1) = " ++ fmtN lhs 1 ++ " > m^ξ = " ++ fmtN mXi 4 ++ "、m^(2 + 60ξ)/X = " ++ fmtN (cost / xBig) 3 ++ " < 1", lhs > mXi && cost < xBig) ]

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
