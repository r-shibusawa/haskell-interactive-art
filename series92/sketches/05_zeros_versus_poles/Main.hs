-- ============================================
-- 05 ゼロ点は極より多くない ─ 【古典】ステパノフ（1969）、ボンビエリ（1973）の勘定
-- 曲線（種数 g）の、Q = r² 個の数の世界 F_Q での点の数を N とする。お手本の証明は関数 f を 1 つ作る：
--   ・f は無限遠点以外の全部の点（N − 1 個）で r 重に消える　→　ゼロ点の数（重複度つき）は r·(N − 1) 以上
--   ・f の極は無限遠点だけで、位数は a·r + b·Q 以下（a = r − 1、b = r + 2g）
--   ・0 でない関数では「ゼロ点の数 ≤ 極の位数」　→　r·(N − 1) ≤ a·r + b·Q　→　N ≤ Q + (2g + 1)·√Q
-- ただし「恒等的に 0 の関数」は何重にでも消える。だから f が 0 でないことの証明が要になる。
-- ここでは数の勘定だけを見る（関数 f そのものは作らない）。g = 1 では本物の曲線の点を F_Q で総当たりで数えてくらべる
-- 操作：← → r　↑ ↓ 種数 g　マウス左右 「もし点が N 個あったら」　S 画面を保存（SVG）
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

rlist05 :: [Int]
rlist05 = [5, 7, 8, 9, 11, 13, 16, 17, 19, 23, 25]   -- ★ r の候補（素数のべき）

data World = World
  { wRIdx :: !Int
  , wGen  :: !Int                             -- 種数 g
  , wTest :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "92-05 Zeros versus poles" world0)
  { skBack  = col boardc
  , skStart = \_ -> do
      _ <- evaluate (sum (map snd real05))
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World 1 1 []

-- y² = x³ + x + 1 を F_(p²) で数えた点の数（p = 5, 7, 11, 13）
real05 :: [(Int, Int)]
real05 = [ (p, countOverSquareField 1 1 p) | p <- [5, 7, 11, 13] ]

poleBudget, bombieriMax, weilMax :: Int -> Int -> Int
poleBudget r g = (r - 1) * r + (r + 2 * g) * r * r   -- a·r + b·Q
bombieriMax r g = r * r + (2 * g + 1) * r            -- Q + (2g + 1)·√Q
weilMax r g = r * r + 1 + 2 * g * r                  -- ヴェイユの限界 Q + 1 + 2g·√Q（こちらのほうが少し強い）

nonResidue :: Int -> Int                      -- 平方でない、いちばん小さい数
nonResidue p = headOr (-1) [ c | c <- [2 .. p - 1], not (any (\y -> (y * y) `mod` p == c) [1 .. p - 1]) ]

-- F_(p²) = { u + v·t : t² = c }（c は平方でない数）。点 (x, y) を総当たりで数える + 無限遠点
countOverSquareField :: Int -> Int -> Int -> Int
countOverSquareField a b p =
  let c = nonResidue p
      mul (m0, m1) (n0, n1) = ((m0 * n0 + c * m1 * n1) `mod` p, (m0 * n1 + m1 * n0) `mod` p)
      sqCount = U.accum (+) (U.replicate (p * p) (0 :: Int)) [ (y0 * p + y1, 1) | u <- [0 .. p - 1], v <- [0 .. p - 1], let (y0, y1) = mul (u, v) (u, v) ]
  in 1 + sum [ U.unsafeIndex sqCount (f0 * p + f1)
             | u <- [0 .. p - 1], v <- [0 .. p - 1]
             , let x = (u, v), let (x0, x1) = mul (mul x x) x
             , let f0 = (x0 + a * u + b) `mod` p, let f1 = (x1 + a * v) `mod` p ]

countOverPrimeField :: Int -> Int -> Int -> Int
countOverPrimeField a b p = 1 + length [ () | x <- [0 .. p - 1], y <- [0 .. p - 1], (y * y - x * x * x - a * x - b) `mod` p == 0 ]

draw :: Env -> World -> Picture
draw env w = view env
  ( [ boardBg env
    , hudTitle env "Zeros are no more than poles: N <= Q + (2g + 1) sqrt Q" "<- -> r   Up/Down genus g   move the mouse left/right: \"what if there were N points\"   S save" "[classical] Stepanov 1969, Bombieri 1973"
    , note ("Q = r^2 = " ++ show bigQ ++ "   genus g = " ++ show g ++ "   a = r - 1 = " ++ show a ++ "   b = r + 2g = " ++ show b ++ (if okR then "" else "   * only valid when r > (g + 1)^2 = " ++ show ((g + 1) * (g + 1)))) x0 124 (if okR then chalk else pink) 15
    , note ("pole order (upper bound) = a r + b Q = " ++ show a ++ "." ++ show r ++ " + " ++ show b ++ "." ++ show bigQ ++ " = " ++ show budget) x0 (y1 - 10) sky 15
    , Color (col sky) (rectTL x0 y1 (i2f budget * sc) 34)
    , sayM ("a r = " ++ show (a * r)) (x0 + max 40 (i2f (a * r) * sc / 2)) (y1 + 17) 14 (col boardc)
    , sayM ("b Q = " ++ show (b * bigQ)) (x0 + (i2f (a * r) + i2f (b * bigQ) / 2) * sc) (y1 + 17) 14 (col boardc)
    , Color (col boardc) (lineW 2 (x0 + i2f (a * r) * sc, y1) (x0 + i2f (a * r) * sc, y1 + 34))
    , note ("zeros (with multiplicity) >= r (N - 1) = " ++ show r ++ "." ++ show (nTry - 1) ++ " = " ++ show zerosNeed ++ "   (if N = " ++ show nTry ++ ")") x0 (y1 + 74) (if over then badc else yel) 15
    , Color (col (if over then badc else yel)) (rectTL x0 (y1 + 84) (min bw (i2f zerosNeed * sc)) 34)
    , Color (col chalk) (lineW 2 (x0 + i2f budget * sc, y1 - 6) (x0 + i2f budget * sc, y1 + 128))
    , note (if over then "x more zeros than poles -> as long as f is not 0, N = " ++ show nTry ++ " is impossible"
            else "OK the count balances (N = " ++ show nTry ++ " is not ruled out by this argument)") x0 (y1 + 146) (if over then badc else okc) 15
    , Color (col linec) (Line [(x0, ny), (x0 + bw, ny)]) ]
  ++ concat [ [ Color (col c) (lineW 2 (nx v, ny - 10) (nx v, ny + 10)), note s (min (nx v - 40) (envW env - 60 - textW s 14)) (ny + dy) c 14 ] | (v, s, c, dy) <- marks ]
  ++ [ Color (col (if over then badc else yel)) (Polygon [(nx nTry, ny - 12), (nx nTry - 7, ny - 26), (nx nTry + 7, ny - 26)])
     , note "N" (nx nTry - 4) (ny - 32) (if over then badc else yel) 14
     , panelBox x0 ty bw (envH env - ty - 40)
     , note "r r ~ Q: earning multiplicity r also multiplies the pole order by r; what remains is sqrt Q = r" (x0 + 16) (ty + 26) chalk 14
     , note "Pitfall: the zero function vanishes to any order. The count means something only once f != 0 is shown" (x0 + 16) (ty + 48) pink 14 ]
  ++ [ note c (x0 + 16 + off) (ty + 78) dimc 14 | (c, off) <- zip ["r", "Q", "bound g = 0", "bound g = 1", "bound g = 2", "(bound = Q + (2g + 1) r, only if r > (g + 1)^2)"] [0, 62, 140, 270, 400, 530] ]
  ++ [ note c (x0 + 16 + off) (ty + 100 + i2f i * 19) (if i == wRIdx w then yel else dimc) 14
     | (i, rr) <- zip [0 .. rowsFit - 1] rlist05
     , (c, off) <- zip ([show rr, show (rr * rr)] ++ [ if rr > (gg + 1) * (gg + 1) then show (bombieriMax rr gg) else "-" | gg <- [0, 1, 2] ]) [0, 62, 140, 270, 400] ]
  ++ [ drawSelfTest env (wTest w) ] )
  where
    r = at' rlist05 (wRIdx w) 7
    g = wGen w
    bigQ = r * r
    okR = r > (g + 1) * (g + 1)
    a = r - 1
    b = r + 2 * g
    budget = poleBudget r g
    nMax = bombieriMax r g
    (mx, _) = mouseP env
    nTry = jsRound (i2d bigQ * 0.6 + clampv (realToFrac ((mx - 60) / (envW env - 120))) 0 1 * (i2d bigQ * 0.4 + i2d ((2 * g + 1) * r) * 1.6))
    zerosNeed = r * (nTry - 1)
    x0 = 60
    bw = envW env - 120
    sc = bw / (i2f budget * 1.25)
    y1 = 190
    over = zerosNeed > budget
    ny = y1 + 230
    n0 = i2f bigQ * 0.6
    n1 = i2f bigQ + i2f ((2 * g + 1) * r) * 1.6
    nx v = x0 + ((i2f v - n0) / (n1 - n0)) * bw
    realN = lookup r real05
    marks = [ (bigQ + 1, "Q + 1 = " ++ show (bigQ + 1), dimc, -46), (weilMax r g, "Weil: Q + 1 + 2g sqrt Q = " ++ show (weilMax r g), sky, -24), (nMax, "this count: Q + (2g + 1) sqrt Q = " ++ show nMax, yel, 34) ]
            ++ [ (rn, "real curve y^2 = x^3 + x + 1 counted over F_" ++ show bigQ ++ ": N = " ++ show rn, okc, 56) | g == 1, Just rn <- [realN] ]
            ++ [ (bigQ + 1, "a line (g = 0) has exactly Q + 1 points", okc, 56) | g == 0 ]
    ty = ny + 100
    rowsFit = max 0 (min (length rlist05) (floor ((envH env - ty - 130) / 19)))

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (SpecialKey KeyRight) Down _ _ -> pure w { wRIdx = min (length rlist05 - 1) (wRIdx w + 1) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure w { wRIdx = max 0 (wRIdx w - 1) }
  EventKey (SpecialKey KeyUp) Down _ _ -> pure w { wGen = min 3 (wGen w + 1) }
  EventKey (SpecialKey KeyDown) Down _ _ -> pure w { wGen = max 0 (wGen w - 1) }
  EventKey (Char c) Down _ _ | c == 's' || c == 'S' -> saveSvg "zeros_versus_poles" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. マウスを右へ動かして N をふやそう。黄色い棒が白い線をこえるのは N がいくつから？ それが上限 + 1
-- 2. g = 1、r = 5, 7, 11, 13 で、本物の曲線の点の数（緑）は上限のどれくらい手前にある？
-- 3. この勘定の上限は Q + (2g + 1)√Q、ヴェイユの限界は Q + 1 + 2g√Q。差はいくつ？ 指数 1/2 は同じ
-- 4. もし重複度 r を 2 倍にできたら（極の位数はそのままで）、上限はどうなる？ なぜそれはできない？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let cases = [ (r, g) | r <- rlist05, g <- [0 .. 3], r > (g + 1) * (g + 1) ]
      okOne (r, g) = let bud = poleBudget r g
                         a = r - 1
                         b = r + 2 * g
                     in ( bud `mod` r == 0 && bud `div` r + 1 == bombieriMax r g          -- r·(N − 1) ≤ 予算 をみたす最大の N
                          && not (r * (bombieriMax r g - 1) > bud || r * bombieriMax r g <= bud)   -- N = 上限は OK、N = 上限 + 1 は ✗
                        , (a + 1 - g) * (b + 1 - g) - (a * r + b + 1 - g) == r - (g + 1) * (g + 1) )   -- 次元の勘定（リーマン–ロッホ）
      ok = all (fst . okOne) cases
      okRR = all (snd . okOne) cases
      fs = [ (p, n2, p + 1 - countOverPrimeField 1 1 p) | p <- [5, 7, 11, 13], let n2 = maybe 0 id (lookup p real05) ]
      okF = and [ n2 == p * p + 1 - (ap * ap - 2 * p) | (p, n2, ap) <- fs ]
      okB = and [ not (n2 > bombieriMax p 1 || n2 > weilMax p 1 || abs (p * p + 1 - n2) > 2 * p) | (p, n2, _) <- fs ]
      f25 = foldl' (\(a0, a1) _ -> ((a0 * 3 + 2 * a1 * 4) `mod` 5, (a0 * 4 + a1 * 3) `mod` 5)) (1 :: Int, 0 :: Int) [1 .. 24 :: Int]
  in [ ("r·(N − 1) ≤ a·r + b·Q をみたす最大の N は、ちょうど Q + (2g + 1)·r（" ++ show (length cases) ++ " 組の (r, g) で整数の計算）", ok && length cases >= 30)
     , ("材料の次元の差：(a + 1 − g)(b + 1 − g) − (a·r + b + 1 − g) = r − (g + 1)²（> 0 だから 0 でない材料がとれる）", okRR)
     , ("y² = x³ + x + 1 を F_(p²) で総当たり（p = 5, 7, 11, 13：N = " ++ joinWith ", " [ show n2 | (_, n2, _) <- fs ] ++ "）= F_p の数え方から出る値 p² + 1 − (a_p² − 2p)", okF)
     , ("その N は、この勘定の上限 Q + 3√Q も、ヴェイユの限界 |Q + 1 − N| ≤ 2√Q もみたす", okB)
     , ("F_25 の作り方：t² = c の c は平方でない数（p = 5 で c = 2）、F_25 の 0 でない元の 24 乗は 1", nonResidue 5 == 2 && f25 == (1, 0))
     , ("ヴェイユの限界はこの勘定の上限より r − 1 だけ小さい（指数 1/2 は同じ）", all (\r -> bombieriMax r 1 - weilMax r 1 == r - 1) rlist05) ]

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
