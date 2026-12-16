-- ============================================
-- 10 2 種類の誤差 ─ 実験は自分の計算（【古典】の線形代数）。下界の話は【主張】
-- 行列 Y を Z + G + L と書く。L は「ふつうの意味で小さい」誤差、G は「成分が全部 2^q で割れる」誤差。Z のランクをどこまで下げられる？
-- ここでは Y = 単位行列（4 × 4）。① L だけ：特異値が全部 1 なので、ランクを 1 つ下げるにも大きさ 1 の誤差が要る。
-- ② G だけ：Y − G は 2 を法として単位行列のまま → 行列式は奇数 → ランクは下がらない。
-- ③ 両方：G で行列を大きく傾けると、とても小さい特異値ができ、小さな L でランクが下がる。ただし L は 2^(−q) より小さく、
--    Z を 2 進小数で書くには小数点以下 q 桁以上が要る。
-- 【主張】プレプリント「算術テンソル幾何」の要旨は、両方の誤差を許した近似に対しても（近似する側の 2 進小数の桁数が q よりずっと
-- 少ないとき）ワイヤーの値段の下界が成り立つ、と述べている。このスケッチはその証明ではなく、条件がなぜ要るかを見る小さな実験
-- 操作：1〜4 G の形を選ぶ　↑ ↓ q　← → 倍率 k（G の成分は 2^q·k の倍数）　S 画面を保存（SVG）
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

ndim10, qmax10, kmax10 :: Int
ndim10 = 4                                    -- 行列の大きさ
qmax10 = 6                                    -- ★ q の上限
kmax10 = 4                                    -- ★ 倍率 k の上限

shapes10 :: [String]
shapes10 = ["G = 0 (L only)", "G: tilt 1 pair", "G: tilt 2 pairs", "G: tilt like a chain"]

data World = World
  { wShape :: !Int                            -- G の形（0〜3）
  , wQ     :: !Int
  , wK     :: !Int
  , wA     :: [[Int]]                         -- A = Y − G（整数）
  , wSv    :: [Double]                        -- A の特異値（大きい順）
  , wDet   :: !Integer
  , wRank2, wRankQ :: !Int
  , wTest  :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "91-10 Two kinds of error" world0)
  { skBack  = col paper
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = recompute (World 1 3 1 [] [] 0 0 0 [])

tOf :: World -> Int
tOf w = 2 ^ wQ w * wK w

-- 形・q・k が変わったら、行列と特異値を計算し直す
recompute :: World -> World
recompute w =
  let a = matA10 (wShape w) (if wShape w == 0 then 0 else tOf w)
      big = matBig a
  in w { wA = a, wSv = singularValues (map (map fromIntegral) a), wDet = matDet big, wRank2 = rankModP big 2, wRankQ = rankQ big }

-- A = Y − G（整数の行列。対角は 1、ほかの成分は t の倍数）
matA10 :: Int -> Int -> [[Int]]
matA10 shape t =
  [ [ if i == j then 1
      else if shape == 1 && i == 0 && j == 1 then negate t
      else if shape == 2 && ((i == 0 && j == 1) || (i == 2 && j == 3)) then negate t
      else if shape == 3 && j > i then (negate t) ^ (j - i)
      else 0
    | j <- [0 .. ndim10 - 1] ] | i <- [0 .. ndim10 - 1] ]

-- ランク k にするのに要る L の大きさ（エッカート–ヤング：小さい特異値の 2 乗の和の平方根）
needL10 :: [Double] -> Int -> Double
needL10 sv k = sqrt (sumOf [ v * v | v <- drop k sv ])

-- [[1, −t], [0, 1]] の小さいほうの特異値（閉じた式）
shearMin10 :: Double -> Double
shearMin10 t = 2 / (sqrt (t * t + 4) + t)

draw :: Env -> World -> Picture
draw env w = view env
  ( [ paperBg env
    , hudTitle env "Two kinds of error: small L, and G divisible by 2^q"
        "1-4: shape of G    Up/Down: q    Left/Right: factor k (entries of G are multiples of 2^q k)    S: save" ["[classical]", "[claimed]"]
    , note "Y = identity matrix (4 x 4)" 56 128 ink 15
    , note (at' shapes10 (wShape w) "" ++ "    q = " ++ show q ++ ", k = " ++ show (wK w) ++ " -> 2^q k = " ++ show t) 56 152 greenc 15
    , note ("A = Y - G (integer; equal to Y modulo 2^" ++ show q ++ ")") 56 184 ink 14
    , drawMatrix (map (map showI) a) 70 200 84 44 17 (\i j -> if i /= j && at' (at' a i []) j 0 /= 0 then Just goldc else Nothing) inkAll
    , note ("det = " ++ bStr (wDet w) ++ " (odd)    rank mod 2 = " ++ show (wRank2 w)) 56 yb ink 14
    , note ("ordinary rank = " ++ show (wRankQ w) ++ " -> G alone keeps rank 4") 56 (yb + 24) redc 15
    -- 特異値
    , panelBox (gx - 20) (gy - 28) (gw + 50) (gh + 50)
    , note "singular values of A (log scale)" (gx - 6) (gy - 6) ink 14
    , Color (col linec) (Line [(gx, gy + 90), (gx + gw, gy + 90)]) ]
  ++ concat [ [ Color (col linec) (Line [(sx (10 ^^ e), gy + 84), (sx (10 ^^ e), gy + 96)]), noteC ("10^" ++ showI e) (sx (10 ^^ e)) (gy + 112) dimc 14 ] | e <- [-4, -2 .. 8 :: Int] ]
  ++ [ Color (col redc) (dashLine 1.5 (sx q2) (gy + 30) (sx q2) (gy + 100) 5 4)
     , note "2^(-q)" (sx q2 - 20) (gy + 24) redc 14 ]
  ++ [ Color (colA 220 (if v < 0.999 then greenc else ink)) (circleAt (sx v) (gy + 90 - i2f (i `mod` 2) * 14 - 8) 14) | (i, v) <- zip [0 :: Int ..] sv ]
  ++ [ note ("sigma = " ++ joinWith ", " [ if v >= 1000 || v < 0.01 then toExpN 2 v else fmtN v 3 | v <- sv ]) (gx - 6) (gy + 142) ink 14
     -- ランクを下げるのに要る L
     , panelBox 500 (ty - 28) 750 250
     , note "size of L needed to bring Z = Y - G - L down to rank k (sqrt of the sum of squared entries)" 516 (ty - 4) ink 14
     , note "rank k" 516 (ty + 24) dimc 14, note "L only (G = 0)" 600 (ty + 24) dimc 14
     , note "G and L (this G)" 760 (ty + 24) dimc 14, note "binary digits to write L (rough)" 990 (ty + 24) dimc 14 ]
  ++ concat [ let yy = ty + 56 + i2f (ndim10 - 1 - k) * 46
                  only = sqrt (i2d (ndim10 - k))
                  both = needL10 sv k
                  bits = negate (logBase 2 both)
                  small = both < 0.5
              in [ note ("k = " ++ show k) 516 yy ink 16
                 , note ("sqrt" ++ show (ndim10 - k) ++ " = " ++ fmtN only 3) 600 yy dimc 15
                 , note (if both < 0.01 then toExpN 2 both else fmtN both 4) 760 yy (if small then greenc else dimc) 16
                 , Color (col (if small then greenc else linec)) (rectTL 880 (yy - 13) (f2 (clampv (negate (logBase 10 both) * 22) 0 100)) 14)
                 , note (if small then "about " ++ fmtN bits 1 ++ " digits" ++ (if bits >= i2d q then " (>= q = " ++ show q ++ ")" else "") else "-") 990 yy (if small then redc else dimc) 15 ]
            | k <- [ndim10 - 1, ndim10 - 2 .. 1] ]
  ++ [ noteWrap (if wShape w == 0 then "G = 0: a small L cannot lower the rank even by one (all singular values are 1)"
                 else "green = reachable with a small L (higher k needs an even smaller L); grey = needs L much larger than 2^(-q)") 516 (ty + 186) 720 greenc 14 18
     , panelBox 30 640 1220 124
     , note "1. L only: all singular values of the identity are 1. Rank k needs an error of size sqrt(4 - k) (a small error cannot lower it)." 46 664 ink 14
     , note "2. G only: A is the identity modulo 2 -> det is odd, never 0 -> rank stays 4 (an error divisible by 2^q cannot lower it)." 46 688 ink 14
     , note "3. Both: tilting by G makes a tiny singular value (< 2^(-q)); an L that small lowers the rank, but Z then needs >= q binary digits." 46 712 greenc 14
     , note "[claimed] By the preprint's abstract, if the approximant has far fewer binary digits than q, the lower bound on the price survives" 46 736 redc 14
     , note "both errors (unrefereed; this sketch is not that proof)." 46 756 redc 14
     , drawSelfTest env (wTest w) ] )
  where
    q = wQ w
    t = tOf w
    a = wA w
    sv = wSv w
    yb = 200 + 4 * 44 + 34
    gx = 520
    gy = 140
    gw = 700
    gh = 150
    lo = -5
    hi = 8.5
    sx v = gx + f2 ((logBase 10 (max v 1e-12) - lo) / (hi - lo)) * gw
    q2 = 2 ^^ negate q :: Double
    ty = 356

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  KChar c | c >= '1' && c <= '4' -> pure (recompute w { wShape = fromEnum c - fromEnum '1' })
  KUp -> pure (recompute w { wQ = min qmax10 (wQ w + 1) })
  KDown -> pure (recompute w { wQ = max 1 (wQ w - 1) })
  KRight -> pure (recompute w { wK = min kmax10 (wK w + 1) })
  KLeft -> pure (recompute w { wK = max 1 (wK w - 1) })
  k | isSaveKey k -> saveSvg "two_errors" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 「1 組を傾ける」で q を 1 から 6 まで上げよう。いちばん小さい特異値は 2^(−q) とくらべてどうなる？
-- 2. 「2 組」ではランク 2 まで、「鎖」ではランク 1 まで、小さな L で届く。そのとき、いちばん大きい特異値はいくつ？
-- 3. 特異値を全部かけると、いつも 1（= 行列式の絶対値）。小さい特異値を作るには、大きい特異値が要る
-- 4. 小数点以下の桁数を q より少なくしばると、この抜け道は使えるだろうか？（表の右の列を見て考えよう）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let cases = [ (shape, q, k) | shape <- [0 .. 3], q <- [1 .. qmax10], k <- [1 .. kmax10] ]
      one (shape, q, k) =
        let t = 2 ^ q * k
            a = matA10 shape (if shape == 0 then 0 else t)
            sv = singularValues (map (map fromIntegral) a)
            big = matBig a
            prod = foldl' (*) 1 sv
            p2 = 2 ^^ negate q :: Double
            okProd = abs (prod - 1) <= 1e-6
            okDet = matDet big == 1
            okMod = rankModP big 2 == ndim10 && rankQ big == ndim10
                    && and [ matAt big i j `rem` bPow 2 q == 0 | i <- [0 .. ndim10 - 1], j <- [0 .. ndim10 - 1], i /= j ]
            okSv = if shape == 1 || shape == 2
                     then let sm = shearMin10 (i2d t) in not (abs (lastOr 0 sv - sm) > 1e-9 * sm + 1e-12 || not (sm < p2))
                     else True
            okBelow = not (shape == 3 && not (needL10 sv 1 < 2 * p2))
            okNeed = not (shape == 1 && not (needL10 sv 3 < p2)) && not (shape == 2 && not (needL10 sv 2 < sqrt 2 * p2 && needL10 sv 1 > 1))
        in (okSv, okDet, okMod, okProd, okBelow, okNeed)
      rs = map one cases
      allOf f = all f rs
      s2 = singularValues [[3, 0], [4, 5]]
  in [ ("単位行列の特異値は全部 1 → ランク k にするには大きさ √(4 − k) の L が要る", all (\v -> near v 1 1e-12) (singularValues (map (map fromIntegral) (matA10 0 0))) && near (needL10 [1, 1, 1, 1] 1) (sqrt 3) 1e-12)
     , ("どの G（" ++ show (length cases) ++ " 通り）でも：A の対角以外は 2^q の倍数、行列式は 1、2 を法としたランクもふつうのランクも 4（BigInt）", allOf (\(_, d, m, _, _, _) -> d && m) && length cases == 96)
     , ("特異値の積 = 行列式の絶対値 = 1（誤差 1e-6 以内）", allOf (\(_, _, _, p, _, _) -> p))
     , ("1 組・2 組：いちばん小さい特異値 = 2 / (√(t² + 4) + t)（閉じた式）で、2^(−q) より小さい", allOf (\(s, _, _, _, _, _) -> s))
     , ("小さな L で届くランク：1 組 → 3（L < 2^(−q)）、2 組 → 2（L < √2·2^(−q)。ランク 1 には 1 より大きい L が要る）、鎖 → 1（L < 2·2^(−q)）", allOf (\(_, _, _, _, b, n) -> b && n))
     , ("特異値の計算：[[3, 0], [4, 5]] の特異値は 3√5 と √5", near (at' s2 0 0) (3 * sqrt 5) 1e-9 && near (at' s2 1 0) (sqrt 5) 1e-9) ]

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

-- ---- 整数行列（Integer の 2 次元リスト）とスミス標準形
type Mat = [[Integer]]

matBig :: [[Int]] -> Mat
matBig = map (map fromIntegral)

matEye :: Int -> Mat
matEye n = [[if i == j then 1 else 0 | j <- [0 .. n - 1]] | i <- [0 .. n - 1]]

matMul :: Mat -> Mat -> Mat
matMul a b = let bt = transposeM b in [[sum (zipWith (*) r c) | c <- bt] | r <- a]

transposeM :: [[a]] -> [[a]]
transposeM m = case m of
  [] -> []
  ([] : _) -> []
  _ -> map (headOr (error "transposeM")) m : transposeM (map (drop 1) m)

matAt :: Mat -> Int -> Int -> Integer
matAt m i j = at' (at' m i []) j 0

-- 行列式（割り算が必ず割り切れる消去法：バレイスの方法）
matDet :: Mat -> Integer
matDet m0 = go m0 1 1
  where
    go m sign prev = case m of
      [] -> 1
      [[v]] -> sign * v
      (r0 : rest) ->
        let piv = headOr 0 r0
        in if piv == 0
             then case break (\r -> headOr 0 r /= 0) rest of
                    (_, []) -> 0
                    (before, r1 : after) -> go (r1 : before ++ r0 : after) (negate sign) prev
             else let rest' = [ [ (x * piv - headOr 0 r * y) `quot` prev | (x, y) <- zip (drop 1 r) (drop 1 r0) ] | r <- rest ]
                  in go rest' sign piv

-- スミス標準形の 1 手：説明、そのときの行列、種類（0 なし・1 行・2 列）、変わった番号 i、使った番号 j
data Step = Step { stDesc :: String, stA :: Mat, stKind :: !Int, stI, stJ :: !Int }

-- 結果：U·M·V = D、divs = 0 でない単因子、steps = 途中の手
data Snf = Snf { snfD, snfU, snfV :: Mat, snfDivs :: [Integer], snfSteps :: [Step] }

data SS = SS { sA, sU, sV :: Mat, sSteps :: [Step] }   -- 計算の途中（steps は新しい順）

snfRun :: Mat -> Snf
snfRun m0 =
  let nr = length m0
      nc = length (headOr [] m0)
      rec desc kind i j s = s { sSteps = Step desc (sA s) kind i j : sSteps s }
      swapL i j xs = [ if k == i then at' xs j [] else if k == j then at' xs i [] else x | (k, x) <- zip [0 ..] xs ]
      swapC i j = map (\r -> [ if k == i then at' r j 0 else if k == j then at' r i 0 else x | (k, x) <- zip [0 ..] r ])
      addRow i j q xs = let rj = at' xs j [] in [ if k == i then zipWith (\a b -> a + q * b) x rj else x | (k, x) <- zip [0 ..] xs ]
      addCol i j q = map (\r -> let vj = at' r j 0 in [ if k == i then x + q * vj else x | (k, x) <- zip [0 ..] r ])
      rowSwap i j s = rec ("swap rows " ++ show (i + 1) ++ " and " ++ show (j + 1)) 1 i j s { sA = swapL i j (sA s), sU = swapL i j (sU s) }
      colSwap i j s = rec ("swap columns " ++ show (i + 1) ++ " and " ++ show (j + 1)) 2 i j s { sA = swapC i j (sA s), sV = swapC i j (sV s) }
      rowAdd i j q s = rec ("row " ++ show (i + 1) ++ " += " ++ bStr q ++ " x row " ++ show (j + 1)) 1 i j s { sA = addRow i j q (sA s), sU = addRow i j q (sU s) }
      colAdd i j q s = rec ("column " ++ show (i + 1) ++ " += " ++ bStr q ++ " x column " ++ show (j + 1)) 2 i j s { sA = addCol i j q (sA s), sV = addCol i j q (sV s) }
      a s i j = matAt (sA s) i j
      -- 1 回の「左上に運んで消す」。Left = 残りが全部 0、Right (続けるか, 状態)
      sweep t s0 =
        let cands = [ (i, j) | i <- [t .. nr - 1], j <- [t .. nc - 1], a s0 i j /= 0 ]
            best = foldl' (\b (i, j) -> case b of
                                          Nothing -> Just (i, j)
                                          Just (bi, bj) -> if abs (a s0 i j) < abs (a s0 bi bj) then Just (i, j) else b) Nothing cands
        in case best of
             Nothing -> Left s0
             Just (bi, bj) ->
               let s1 = if bi /= t then rowSwap t bi s0 else s0
                   s2 = if bj /= t then colSwap t bj s1 else s1
                   s3 = foldl' (\s i -> if a s i t /= 0 then rowAdd i t (negate (a s i t `quot` a s t t)) s else s) s2 [t + 1 .. nr - 1]
                   s4 = foldl' (\s j -> if a s t j /= 0 then colAdd j t (negate (a s t j `quot` a s t t)) s else s) s3 [t + 1 .. nc - 1]
                   clean = all (\i -> a s4 i t == 0) [t + 1 .. nr - 1] && all (\j -> a s4 t j == 0) [t + 1 .. nc - 1]
                   bads = [ i | i <- [t + 1 .. nr - 1], any (\j -> a s4 i j `rem` a s4 t t /= 0) [t + 1 .. nc - 1] ]
               in if not clean then Right (True, s4)
                  else case bads of
                         [] -> Right (False, s4)
                         (bad : _) -> Right (True, rowAdd t bad 1 s4)
      loopT t s
        | t >= min nr nc = s
        | otherwise =
            let go g st = if g >= 500 then Right st else case sweep t st of
                            Left st' -> Left st'
                            Right (True, st') -> go (g + 1) st'
                            Right (False, st') -> Right st'
            in case go (0 :: Int) s of
                 Left st -> st
                 Right st ->
                   let st' = if a st t t < 0
                               then rec ("change the sign of row " ++ show (t + 1)) 1 t t st { sA = negRow t (sA st), sU = negRow t (sU st) }
                               else st
                   in loopT (t + 1) st'
      negRow t xs = [ if k == t then map negate x else x | (k, x) <- zip [0 ..] xs ]
      s0 = rec "the starting matrix" 0 (-1) (-1) (SS m0 (matEye nr) (matEye nc) [])
      sf = loopT 0 s0
      divs = [ v | i <- [0 .. min nr nc - 1], let v = matAt (sA sf) i i, v /= 0 ]
  in Snf (sA sf) (sU sf) (sV sf) divs (reverse (sSteps sf))

modInv :: Integer -> Integer -> Integer       -- p は素数
modInv a p = powMod (a `mod` p) (p - 2)
  where powMod b e = if e == 0 then 1 else let h = powMod (b * b `mod` p) (e `div` 2) in if odd e then h * b `mod` p else h

-- p を法としたランク（F_p での消去法）
rankModP :: Mat -> Integer -> Int
rankModP m0 p = go (map (map (`mod` p)) m0) (length (headOr [] m0)) 0
  where
    go rows nc c = case rows of
      [] -> 0
      _ | c >= nc -> 0
      _ -> case break (\r -> at' r c 0 /= 0) rows of
             (_, []) -> go rows nc (c + 1)
             (before, pr : after) ->
               let inv = modInv (at' pr c 0) p
                   elim r = let f = at' r c 0 in if f == 0 then r else let ff = (f * inv) `mod` p in zipWith (\x y -> (x - ff * y) `mod` p) r pr
               in 1 + go (map elim (before ++ after)) nc (c + 1)

-- ふつうの（有理数での）ランク：分数を使わない消去法
rankQ :: Mat -> Int
rankQ m0 = go m0 (length (headOr [] m0)) 0
  where
    go rows nc c = case rows of
      [] -> 0
      _ | c >= nc -> 0
      _ -> case break (\r -> at' r c 0 /= 0) rows of
             (_, []) -> go rows nc (c + 1)
             (before, pr : after) ->
               let g = at' pr c 0
                   elim r = let f = at' r c 0 in if f == 0 then r else
                              let r1 = zipWith (\x y -> x * g - f * y) r pr
                                  gg = foldl' gcd 0 r1
                              in if gg > 1 then map (`quot` gg) r1 else r1
               in 1 + go (map elim (before ++ after)) nc (c + 1)

-- 単因子が dlist になる n × n の整数行列：対角行列に、整数の逆をもつ操作を mixes 回（乱数を使う）
plantedMatrix :: Int -> [Int] -> Int -> R Mat
plantedMatrix n dlist mixes = foldlR step [[if i == j then fromIntegral (at' dlist i 1) else 0 | j <- [0 .. n - 1]] | i <- [0 .. n - 1]] [1 .. mixes]
  where
    step m _ = do
      i <- rndInt n
      j0 <- rndInt (n - 1)
      q <- rndBetween (-2) 2
      u <- rnd
      let j = if j0 >= i then j0 + 1 else j0
          qq = fromIntegral q
          byRow = u < 0.5
          rj = at' m j []
      pure (if byRow then [ if k == i then zipWith (\a b -> a + qq * b) r rj else r | (k, r) <- zip [0 ..] m ]
            else map (\r -> let vj = at' r j 0 in [ if k == i then x + qq * vj else x | (k, x) <- zip [0 ..] r ]) m)

-- 行列を描く（成分は文字列）。hi i j = うすく塗る色、inkOf i j = 文字の色、sz = 文字の大きさ
drawMatrix :: [[String]] -> Float -> Float -> Float -> Float -> Float -> (Int -> Int -> Maybe RGB) -> (Int -> Int -> RGB) -> Picture
drawMatrix m x y cw ch sz hi inkOf =
  let nr = i2f (length m)
      nc = i2f (length (headOr [] m))
      xr = x + nc * cw
      br = Color (col ink) (Pictures
             [ thickPath 2 [(x - 6, y - 4), (x - 12, y - 4), (x - 12, y + nr * ch + 4), (x - 6, y + nr * ch + 4)]
             , thickPath 2 [(xr + 6, y - 4), (xr + 12, y - 4), (xr + 12, y + nr * ch + 4), (xr + 6, y + nr * ch + 4)] ])
      cells = [ Pictures [ maybe Blank (\c -> Color (colA 60 c) (rectTL (x + i2f j * cw + 2) (y + i2f i * ch + 2) (cw - 4) (ch - 4))) (hi i j)
                         , sayM s (x + i2f j * cw + cw / 2) (y + i2f i * ch + ch / 2) (max 14 (min sz ((cw * 1.4) / max 1 (i2f (length s))))) (col (inkOf i j)) ]
              | (i, row) <- zip [0 ..] m, (j, s) <- zip [0 ..] row ]
  in Pictures (br : cells)

matStr :: Mat -> [[String]]
matStr = map (map bStr)

noHi :: Int -> Int -> Maybe RGB
noHi _ _ = Nothing

inkAll :: Int -> Int -> RGB
inkAll _ _ = ink

-- ---- 特異値（ふつうの小数の行列。片側ヤコビ法：列どうしを回して直交させ、列の長さが特異値）
singularValues :: [[Double]] -> [Double]
singularValues m =
  let nr = length m
      nc = length (headOr [] m)
      colsOf = transposeM m                   -- 列ごとに持つ
      pairs = [ (p, q) | p <- [0 .. nc - 2], q <- [p + 1 .. nc - 1] ]
      rot (cs, off) (p, q) =
        let cp = at' cs p []
            cq = at' cs q []
            al = sumOf (map (\v -> v * v) cp)
            be = sumOf (map (\v -> v * v) cq)
            ga = sumOf (zipWith (*) cp cq)
        in if abs ga <= 1e-300 || abs ga <= 1e-15 * sqrt (al * be) then (cs, off) else
             let ze = (be - al) / (2 * ga)
                 sg = if ze == 0 || isNaN ze then 1 else signum ze
                 t = sg / (abs ze + sqrt (1 + ze * ze))
                 c = 1 / sqrt (1 + t * t)
                 s = c * t
                 np = zipWith (\x y -> c * x - s * y) cp cq
                 nq = zipWith (\x y -> s * x + c * y) cp cq
             in (setAt q nq (setAt p np cs), off + abs ga)
      sweeps k cs = if k >= (60 :: Int) then cs else
                      let (cs', off) = foldl' rot (cs, 0) pairs in if off == 0 then cs' else sweeps (k + 1) cs'
      final = sweeps 0 colsOf
  in if nr == 0 then [] else sortBy (flip compare) [ sqrt (sumOf (map (\v -> v * v) c)) | c <- final ]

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
