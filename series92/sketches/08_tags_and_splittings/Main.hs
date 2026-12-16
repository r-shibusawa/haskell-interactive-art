-- ============================================
-- 08 畳み込みの付値と「分け方」 ─ 計算は【古典】（多項式の積）／例は【読み】（Eto の解説の例を再計算）／タグと傾きフィルタは【主張】の模型
-- g(X) = 1 + p·X + X² を n 個かけると、X^n の係数は「n を n 個の 0・1・2 に分ける全部の分け方」の和（= 畳み込み）。
-- n = 2 なら [X²]g² = 1 + p² + 1。p² で割れるのは、まん中の分け方 2 = 1 + 1 だけ。和は p で 1 回も割れない。
-- そこで変数 Y を入れて分け方を区別する：i 番目をかけるとき g(X·Y)·（それまでの積）を作り、
-- X^d·Y^j のうち「傾き j/d = 1/i」の項だけを残す（定数項は残す）。すると 3 個かけて 1 + p³X³ + X⁶ になる。
-- 選ばずにかけると [X³]g³ = p³ + 6p で、p ≥ 5 では 1 回しか割れない。
-- 【主張】原稿では「タグ」（素数での割り切れの証明書）と「傾きフィルタ」が、運動量という量についてこの役をする。
--   原稿では係数が文字どおり p で割れるわけではない。ここは次数を使ったおもちゃの模型（この例は Eto の解説にある数値を再計算したもの）
-- 操作：← → 素数 p　↑ ↓ かける個数 n　S 画面を保存（SVG）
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
import qualified Data.Map.Strict as M
plist08 :: [Int]
plist08 = [2, 3, 5, 7, 11]                    -- ★ 素数 p の候補

nmax08 :: Int
nmax08 = 6                                    -- ★ かける個数の上限

data World = World
  { wPIdx :: !Int
  , wN    :: !Int
  , wTest :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "92-08 Tags and splittings" world0)
  { skBack  = col boardc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World 2 3 []

-- 2 変数の多項式は Map（(d, j) → 係数 Integer）で持つ。X^d·Y^j
type Poly = M.Map (Int, Int) Integer

polyG :: Int -> Poly
polyG p = M.fromList [((0, 0), 1), ((1, 0), toInteger p), ((2, 0), 1)]

polyMul :: Poly -> Poly -> Poly
polyMul a b = M.fromListWith (+) [ ((d1 + d2, j1 + j2), ca * cb) | ((d1, j1), ca) <- M.toList a, ((d2, j2), cb) <- M.toList b ]

withY :: Poly -> Poly                         -- g(X) → g(X·Y)
withY a = M.fromList [ ((d, d), c) | ((d, _), c) <- M.toList a ]

dropY :: Poly -> Poly                         -- Y = 1 を入れる
dropY a = M.fromListWith (+) [ ((d, 0), c) | ((d, _), c) <- M.toList a ]

slopeFilter :: Poly -> Int -> Poly            -- j/d = 1/i だけ残す（d = j = 0 も残る）
slopeFilter a i = M.filterWithKey (\(d, j) _ -> j * i == d) a

plainPower :: Int -> Int -> Poly
plainPower p n = foldl' (\v _ -> polyMul (polyG p) v) (polyG p) [2 .. n]

-- v_1 = g、v_i = フィルタ（g(XY)·v_(i−1)(X)）で Y = 1。途中の段 (i, 全部の項, 残した項) も返す
filteredPower :: Int -> Int -> (Poly, [(Int, Poly, Poly)])
filteredPower p n = foldl' step (polyG p, []) [2 .. n]
  where step (v, st) i = let full = polyMul (withY (polyG p)) v
                             kept = slopeFilter full i
                         in (dropY kept, st ++ [(i, full, kept)])

coefOf :: Poly -> Int -> Integer
coefOf a d = M.findWithDefault 0 (d, 0) a

-- X^n の係数になる分け方（e_1 + … + e_n = n、e は 0・1・2）を種類ごとに：2 が t 個、0 が t 個、1 が n − 2t 個
splitList :: Int -> Int -> [(Int, Integer, Integer)]   -- (t, 通り, 1 通りの値)
splitList p n = [ (t, bigFact (toInteger n) `div` (bigFact (toInteger t) * bigFact (toInteger t) * bigFact (toInteger (n - 2 * t))), toInteger p ^ (n - 2 * t)) | t <- [0 .. n `div` 2] ]

polyText :: Poly -> String
polyText a = joinWith " + " [ if d == 0 then show c else (if c == 1 then "" else show c) ++ "X" ++ (if d == 1 then "" else "^" ++ show d) | ((d, _), c) <- M.toList a ]

draw :: Env -> World -> Picture
draw env w = view env
  ( [ boardBg env
    , hudTitle env ("Valuation of a convolution: " ++ show n ++ " copies of g = 1 + " ++ show p ++ "X + X^2") "<- -> prime p   Up/Down number of factors n   S save" "[classical] / [reading] / [claimed] model"
    , panelBox x0 y0 560 250
    , note ("Multiply without choosing: [X^" ++ show n ++ "] = sum over all splittings") (x0 + 16) (y0 + 28) chalk 15
    , note "kind (t X^2, t 1s, n - 2t pX)" (x0 + 16) (y0 + 54) dimc 14
    , note "ways" (x0 + 326) (y0 + 54) dimc 14
    , note "value" (x0 + 384) (y0 + 54) dimc 14
    , note "v_p" (x0 + 516) (y0 + 54) dimc 14 ]
  ++ concat [ [ note ("t = " ++ show t ++ ": pX x " ++ show (n - 2 * t)) (x0 + 16) y (if best then yel else dimc) 14, note (show ways) (x0 + 326) y chalk 14
              , note (show p ++ "^" ++ show (n - 2 * t) ++ " = " ++ show each) (x0 + 384) y chalk 14, note (show (n - 2 * t)) (x0 + 516) y (if best then yel else pink) 14 ]
            | (i, (t, ways, each)) <- zip [0 :: Int ..] (splitList p n), let y = y0 + 78 + i2f i * 24, let best = t == 0 ]
  ++ [ note ("sum = " ++ show cP ++ "  ->  p = " ++ show p ++ " divides it " ++ show (bigVal cP (toInteger p)) ++ " times") (x0 + 16) (y0 + 196) pink 16
     , note "(one poorly divisible splitting drags the valuation of the sum down)" (x0 + 16) (y0 + 222) dimc 14
     , panelBox x1 y0 w1 250
     , note "Choose by slope: keep only terms where each factor has its own 1/i" (x1 + 16) (y0 + 28) chalk 14
     , note ("v_1 = g = " ++ polyText (polyG p)) (x1 + 16) (y0 + 58) dimc 14 ]
  ++ [ note ("v_" ++ show i ++ " = " ++ polyText (dropY kept) ++ "  (keep " ++ show (M.size kept) ++ " of " ++ show (M.size full) ++ " terms)") (x1 + 16) (y0 + 82 + i2f k * 24) (if k == length stages - 1 then yel else dimc) 14
     | (k, (i, full, kept)) <- zip [0 :: Int ..] stages, k < 5 ]
  ++ [ note ("[X^" ++ show n ++ "] = " ++ show cF ++ "  ->  p divides it " ++ show (bigVal cF (toInteger p)) ++ " times (= n factors)") (x1 + 16) (y0 + 222) yel 15
     , note ("Last stage g(XY) v_" ++ show (n - 1) ++ "(X): across = degree d in X, up = degree j in Y. Yellow frame = slope j/d = 1/" ++ show n ++ " (kept)") 50 (gyy - 14) chalk 14 ]
  ++ concat [ [ note ("Y^" ++ show j) (gx0 - 50) (gyy + (2 - i2f j + 0.6) * ch) dimc 14 ]
              ++ concat [ [ Color (col panelc) (rectTL (x + 2) (y + 2) (cw - 4) (ch - 4))
                          , Color (col (if keep && present then yel else linec)) (frameTL (if keep && present then 2.5 else 1) (x + 2) (y + 2) (cw - 4) (ch - 4)) ]
                          ++ [ sayM (show c) (x + cw / 2) (y + ch / 2) (max 14 (min 15 (cw / (i2f (length (show c)) * 0.62 + 1) + 6))) (col (if keep then yel else dimc)) | Just c <- [mc] ]
                        | d <- [0 .. 2 * n], let mc = M.lookup (d, j) lastFull, let present = mc /= Nothing
                        , let x = gx0 + i2f d * cw, let y = gyy + (2 - i2f j) * ch, let keep = j * n == d ]
            | j <- [0 .. 2] ]
  ++ [ note ("X^" ++ show d) (gx0 + i2f d * cw + cw / 2 - 12) (gyy + 3 * ch + 18) dimc 14 | d <- [0 .. 2 * n] ]
  ++ [ Color (col yel) (dashLine 1 (gx0 + cw / 2) (gyy + 2.5 * ch) (gx0 + (2 * i2f n + 0.5) * cw) (gyy + 0.5 * ch) 5 5)
     , note ("Compare: not choosing -> " ++ show (bigVal cP (toInteger p)) ++ " times, choosing -> " ++ show (bigVal cF (toInteger p)) ++ " times. But choosing changes the polynomial (it is no longer g^" ++ show n ++ ")") 50 (gyy + 3 * ch + 48) pink 14
     , drawSelfTest env (wTest w) ] )
  where
    p = at' plist08 (wPIdx w) 5
    n = wN w
    plain = plainPower p n
    (fv, stages) = filteredPower p n
    cP = coefOf plain n
    cF = coefOf fv n
    x0 = 50
    y0 = 120
    x1 = 640
    w1 = envW env - x1 - 40
    lastFull = case reverse stages of
      ((_, full, _) : _) -> full
      [] -> M.empty
    gyy = y0 + 300
    cw = min 92 ((envW env - 160) / i2f (2 * n + 1))
    ch = min 46 ((envH env - gyy - 110) / 3)
    gx0 = 110

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (SpecialKey KeyRight) Down _ _ -> pure w { wPIdx = min (length plist08 - 1) (wPIdx w + 1) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure w { wPIdx = max 0 (wPIdx w - 1) }
  EventKey (SpecialKey KeyUp) Down _ _ -> pure w { wN = min nmax08 (wN w + 1) }
  EventKey (SpecialKey KeyDown) Down _ _ -> pure w { wN = max 2 (wN w - 1) }
  EventKey (Char c) Down _ _ | c == 's' || c == 'S' -> saveSvg "tags_and_splittings" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. n = 2 で、3 つの分け方（0 + 2、1 + 1、2 + 0）の値を読もう。p² で割れるのはどれ？
-- 2. n = 3、p = 5 で、選ばないときの係数 p³ + 6p は 5 で何回割れる？ p = 2 や p = 3 だと回数が変わるのはなぜ？
-- 3. 下の表で、黄色い枠は直線（傾き 1/n）の上に並ぶ。n を変えると直線はどう変わる？
-- 4. 選んでかけた結果は 1 + p^n·X^n + X^(2n)。これは g(X) の何を「n 倍にのばした」ものと言える？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let perP p =
        let bp = toInteger p
            ok2 = coefOf (plainPower p 2) 2 == 2 + bp * bp
            c3 = coefOf (plainPower p 3) 3
            ok3 = c3 == bp ^ (3 :: Int) + 6 * bp
            okV = not (p >= 5 && bigVal c3 bp /= 1)
            f3 = fst (filteredPower p 3)
            okF = M.size f3 == 3 && coefOf f3 0 == 1 && coefOf f3 3 == bp ^ (3 :: Int) && coefOf f3 6 == 1
            okG = and [ M.size f == 3 && coefOf f n == bp ^ n && coefOf f (2 * n) == 1 && coefOf f 0 == 1
                        && sum [ ways * each | (_, ways, each) <- splitList p n ] == coefOf (plainPower p n) n
                      | n <- [2 .. nmax08], let f = fst (filteredPower p n) ]
        in (ok2, ok3 && okV, okF, okG)
      res = map perP plist08
      sep = polyMul (withY (polyG 5)) (polyG 5)
  in [ ("[X²]g² = 2 + p²（p = 2, 3, 5, 7, 11、BigInt の多項式で）", and [ a | (a, _, _, _) <- res ])
     , ("[X³]g³ = p³ + 6p、p ≥ 5 では p でちょうど 1 回だけ割れる", and [ b | (_, b, _, _) <- res ])
     , ("Y で分ける：g(XY)·g(X) の X² の項は 1 + p²·Y + Y²（p = 5：Y の係数は 25）", M.lookup (2, 0) sep == Just 1 && M.lookup (2, 1) sep == Just 25 && M.lookup (2, 2) sep == Just 1)
     , ("傾きで選んで 3 個かけると 1 + p³X³ + X⁶（項は 3 つだけ）", and [ c | (_, _, c, _) <- res ])
     , ("n = 2〜" ++ show nmax08 ++ "：選んでかけると 1 + p^n·X^n + X^(2n)、選ばないときの係数 = 分け方の種類ごとの和", and [ d | (_, _, _, d) <- res ])
     , ("畳み込みの付値：v_p([X^n]g^n) ≥ いちばん割れない分け方の付値（n = 2〜6、p = 5 で確認）", and [ bigVal (coefOf (plainPower 5 n) n) 5 >= minimum [ bigVal (ways * each) 5 | (_, ways, each) <- splitList 5 n ] | n <- [2 .. 6] ]) ]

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
