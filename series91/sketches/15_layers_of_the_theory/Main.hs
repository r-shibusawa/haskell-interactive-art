-- ============================================
-- 15 理論の地層 ─ 層の整理は【読み】（Eto の解説をもとにした、この教材の図）。図は自作
-- 下から上へ：古典（教科書にある数学）の上に、2026 年のプレプリントで主張されていることが積み重なっている。
-- 各層に【古典】か【主張】か、Lean での確認について報告されていること、その層の小さな計算例（このシリーズのどのスケッチか）を表示。
-- 計算例はどれも、このスケッチがその場で計算した値（古典の事実か、定義から値が決まる場合だけ）
-- 画面の文字は英語：[classical] = 【古典】、[claimed] = 【主張】、[reading] = 【読み】
-- 操作：クリック / ↑ ↓ 層を選ぶ　S 画面を保存（SVG）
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

leanGeneral15, leanClassic15 :: String
leanGeneral15 = "The general framework is not in the Lean-checked scope (the public repository's own description)"
leanClassic15 = "Textbook mathematics (separate from the Lean story here)"

-- 1 つの層：段、名前、中身、どこから、Lean、スケッチ、計算例の番号
data Layer = Layer { lyTier, lyName, lyBody, lyFrom, lyLean, lySketch :: String, lyEx :: !Int }

layers15 :: [Layer]                           -- ★ 下の層から順に
layers15 =
  [ Layer "[classical]" "Tensors and rank, asymptotic spectrum"
      "Extends the rank of matrices to tensors. Speed of matrix multiplication and rank. Strassen's 7 multiplications (1969), the asymptotic spectrum (1988)"
      "series 89" leanClassic15 "series 89" 0
  , Layer "[classical]" "Convex geometry: perimeter, mean width"
      "The convex hull around a set of points. Cauchy's formula (1841): perimeter of a convex figure = pi x mean width"
      "series 90" leanClassic15 "series 90" 1
  , Layer "[claimed]" "Placed tensors and the price H"
      "Put the legs of a tensor at points of the plane. A framework in which the price of a shared label is fixed by half the perimeter of the convex hull"
      "OpenAI manuscript (released 24 Nov 2026)" leanGeneral15 "series 90" 2
  , Layer "[classical]" "p-adic size, product formula, Smith form"
      "Size at each prime (Hensel 1897, Ostrowski 1916), elementary divisors (Smith 1861), the estimates of Chebyshev (1852) and Mertens (1874); heights"
      "sketches 00-06, 11, 13, 14 of this series" leanClassic15 "00-06, 11, 13, 14" 3
  , Layer "[claimed]" "Local measures P, tensor product formula"
      "A measure P at each prime p that also sees hidden divisibility. The savings at all primes are paid for by the ordinary size. Approximation allowing 2 kinds of error"
      "OpenAI manuscripts 'Arithmetic tensor geometry' and 'Adelic comparison' (released 11-12 Dec 2026)"
      (leanGeneral15 ++ ". According to Eto, the Lean proof uses only the 'plane, finite-place part', and the product formula is proved by another method, tensor by tensor")
      "07, 08, 10" 4
  , Layer "[claimed]" "J, reads, pressure"
      "J: the 'modulo p' measure that is left when the legs shrink. 'Pressure': spreading degree over many copies. Tools used in the skeleton of the proof"
      "OpenAI manuscript on the extended Riemann hypothesis (released 11-12 Dec 2026)" leanGeneral15 "09, 12" 5
  , Layer "[claimed]" "Structure of the ERH proof"
      "The argument that combines the tools above. None of the manuscripts has been refereed. Expert assessment is not settled"
      "The same manuscripts. Skeleton in series 92, side-by-side reading in series 95"
      "According to Eto and 2 other public reports, the Lean proof of the extended Riemann hypothesis compiles, is accepted by independent checkers and uses only the 3 standard axioms. It has not been checked that the Lean proof follows the paper's argument step by step (Eto)."
      "series 92, 95" 6 ]

-- 層ごとの小さな計算例：表示する行と、確かめに使う数
data Ex = Ex { exLines :: [String], exNums :: [Double] }

example15 :: Int -> Ex
example15 k = case k of
  0 -> let r1 = rankQ (matBig [[1, 2], [2, 4]])
           r2 = rankQ (matBig [[1, 2], [3, 4]])
       in Ex ["rank [[1, 2], [2, 4]] = " ++ show r1 ++ ", rank [[1, 2], [3, 4]] = " ++ show r2, "log2 7 = " ++ fmtN (logBase 2 7) 4 ++ " (exponent from 7 multiplications)"] [i2d r1, i2d r2, logBase 2 7]
  1 -> let per = 3
           mw = per / pi
       in Ex ["equilateral triangle of side 1: perimeter 3, half-perimeter " ++ fmtN (per / 2) 1, "mean width = perimeter / pi = " ++ fmtN mw 4] [per / 2, mw]
  2 -> let w3 = 1.5
           w2 = 1
       in Ex ["1-bit label shared by 2 points (distance 1): price " ++ fmtN (w2 * log 2) 4 ++ " (= 1 . log 2)", "shared by the 3 corners of the triangle: " ++ fmtN (w3 * log 2) 4 ++ " (= (3/2) log 2)"] [w2 * log 2, w3 * log 2]
  3 -> let v2 = vpOf 72 2
           v3 = vpOf 72 3
           d = snfDivs (snfRun (matBig [[1, 1], [1, 4]]))
       in Ex ["72 = 2^" ++ show v2 ++ " x 3^" ++ show v3 ++ ": 72 x (1/8) x (1/9) = 1", "elementary divisors of [[1, 1], [1, 4]]: " ++ joinWith " | " (map show d)] [i2d v2, i2d v3, fromInteger (at' d 1 0)]
  4 -> let m = matBig [[1, 1], [1, 4]]
           d = snfDivs (snfRun m)
           s = savingAt d 3
           sz = frobLog m
       in Ex ["U = [[1, 1], [1, 4]], p = 3: saving H - P = log(3/2) = " ++ fmtN s 4, "size log ||U||2 = (1/2) log 19 = " ++ fmtN sz 4 ++ "  -> saving <= size"] [s, sz]
  5 -> let j = measP [0, 1] 3 1e-3 / 1e-3
           r = log (1 / (1 - exp (negate (log 2))))
       in Ex ["diag(1, 3), p = 3: J = " ++ fmtN j 4 ++ " (H = log 2 = " ++ fmtN (log 2) 4 ++ ")", "pressure R(log 2) = " ++ fmtN r 4 ++ " (l = 1)"] [j, r]
  _ -> Ex ["not computed in this series", "(beyond what small examples can check)"] []

examples15 :: [Ex]
examples15 = map (example15 . lyEx) layers15

data World = World
  { wSel  :: !Int                             -- 選んだ層
  , wTest :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "91-15 Layers of the theory" (World 4 []))
  { skBack  = col paper
  , skStart = \_ -> do
      printSelfTest selfTest
      pure (World 4 selfTest)
  , skDraw  = draw
  , skEvent = event }

lx15, lw15, lh15, base15 :: Float
lx15 = 50
lw15 = 520
lh15 = 68
base15 = 596

draw :: Env -> World -> Picture
draw env w = view env
  ( [ paperBg env
    , hudTitle env "Layers of the theory: what is stacked on top of the classics" "Click / Up, Down: choose a layer    S: save" ["[reading]"] ]
  ++ concat [ [ Color (colA (if cls then 46 else 30) c) (rectTL (lx15 + inset) (y + 4) (lw15 - 2 * inset) (lh15 - 8))
              , Color (col (if k == wSel w then goldc else c)) (frameTL (if k == wSel w then 4 else 1.5) (lx15 + inset) (y + 4) (lw15 - 2 * inset) (lh15 - 8))
              , note (lyName e) (lx15 + inset + 12) (y + 28) ink 15
              , note (lyTier e) (lx15 + inset + 12) (y + 52) c 14
              , note ("e.g. " ++ lySketch e) (lx15 + inset + 130) (y + 52) dimc 14 ]
            | (k, e) <- zip [0 :: Int ..] layers15
            , let y = base15 - i2f (k + 1) * lh15, let cls = lyTier e == "[classical]", let c = if cls then greenc else redc, let inset = i2f k * 14 ]
  ++ [ note "^ the upper layers use the lower ones" lx15 (base15 + 18) dimc 14
     , Color (colA 46 greenc) (rectTL lx15 (base15 + 25) 14 14), note "in textbooks" (lx15 + 22) (base15 + 38) greenc 14
     , Color (colA 30 redc) (rectTL (lx15 + 160) (base15 + 25) 14 14), Color (col redc) (frameTL 1 (lx15 + 160) (base15 + 25) 14 14)
     , note "claimed in 2026 preprints" (lx15 + 182) (base15 + 38) redc 14
     -- 右：選んだ層
     , panelBox px 112 640 512
     , note (lyTier e ++ " " ++ lyName e) (px + 20) 146 (if cls then greenc else redc) 20
     , noteWrap (lyBody e) (px + 20) 176 600 ink 15 22
     , note "From" (px + 20) 276 dimc 14
     , noteWrap (lyFrom e) (px + 110) 276 510 ink 14 19
     , note "Lean" (px + 20) 326 dimc 14
     , noteWrap (lyLean e) (px + 110) 326 510 (if cls then dimc else redc) 14 19
     , Color (col linec) (Line [(px + 20, 460), (px + 620, 460)])
     , note ("Small example (computed now by this sketch) -> " ++ lySketch e) (px + 20) 484 goldc 14 ]
  ++ [ note s (px + 20) (510 + i2f i * 24) ink 15 | (i, s) <- zip [0 :: Int ..] (exLines ex) ]
  ++ [ noteWrap (if cls then "The computation in this layer is a classical fact itself" else if wSel w == 6 then "" else "Values in this layer only where a normal form forces them (in general not computable; existence is claimed)") (px + 20) 562 600 dimc 14 18
     , note "From sources read on 2026-12-16; the status may have changed since" (px + 20) 606 dimc 14
     , panelBox 30 640 1220 124
     , note "The green layers alone reach the product-formula ledger (divisibility = size) and the estimates of Chebyshev and Mertens." 46 668 ink 14
     , note "Red layers are claimed to extend the ledger to placed tensors. On small matrices they match classical results (07-09)." 46 694 ink 14
     , note "The sketches of this series check only small computed examples. They do not check the proofs themselves." 46 720 redc 14
     , note "Layering: our arrangement based on Eto's exposition (13 Dec 2026); where sources differ, the original manuscripts win." 46 744 goldc 14
     , drawSelfTest env (wTest w) ] )
  where
    e = at' layers15 (wSel w) (headOr (Layer "" "" "" "" "" "" 0) layers15)
    ex = at' examples15 (wSel w) (Ex [] [])
    px = 610
    cls = lyTier e == "[classical]"

event :: Env -> Event -> World -> IO World
event env ev w = case clickAt env ev of
  Just (mx, my) ->
    pure (foldl' (\ww k -> if inBox mx my lx15 (base15 - i2f (k + 1) * lh15) lw15 lh15 then ww { wSel = k } else ww) w [0 .. length layers15 - 1])
  Nothing -> case keyOf ev of
    KUp -> pure w { wSel = min (length layers15 - 1) (wSel w + 1) }
    KDown -> pure w { wSel = max 0 (wSel w - 1) }
    k | isSaveKey k -> saveSvg "layers_of_the_theory" env (draw env w) >> pure w
    _ -> pure w

-- ---------- やってみよう ----------
-- 1. 緑の層（古典）だけを順に選び、それぞれの計算例を手でも確かめよう
-- 2. 赤い層の計算例は、どれも「値が決まる場合」。どの古典の計算（標準形・ランク）から決まっている？
-- 3. 「Lean」の欄を読みくらべよう。確認されたと報告されているのは何で、されていないのは何？
-- 4. 自分なら、この地層にどんな層を足す？（たとえば、まだ習っていない道具）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let ex = examples15
      nums k = exNums (at' ex k (Ex [] []))
      n k i = at' (nums k) i (0 / 0)
  in [ ("層は 7 つ。どの層にも【古典】か【主張】の段、Lean の欄、スケッチの案内がある", length layers15 == 7 && all (\e -> (lyTier e == "[classical]" || lyTier e == "[claimed]") && length (lyLean e) > 5 && length (lySketch e) > 1) layers15)
     , ("古典の層の例：ランク 1 と 2、log₂ 7 = 2.807…、正三角形の周の半分 3/2、平均幅 3/π", n 0 0 == 1 && n 0 1 == 2 && near (n 0 2) 2.807354922 1e-8 && n 1 0 == 1.5 && near (n 1 1) (3 / pi) 1e-12)
     , ("72 = 2³ × 3²、[[1,1],[1,4]] の単因子は 1 | 3", n 3 0 == 3 && n 3 1 == 2 && n 3 2 == 3 && (72 :: Integer) == 8 * 9)
     , ("共有ラベルの値段：2 点で log 2、正三角形で (3/2)·log 2（差 (1/2)·log 2）", near (n 2 1 - n 2 0) (0.5 * log 2) 1e-12)
     , ("U（p = 3）：節約 log(3/2) ≤ 大きさ (1/2)·log 19", near (n 4 0) (log 1.5) 1e-12 && near (n 4 1) (0.5 * log 19) 1e-12 && n 4 0 < n 4 1)
     , ("diag(1, 3)：J = 0。圧力 R(log 2) = log 2", near (n 5 0) 0 1e-9 && near (n 5 1) (log 2) 1e-12) ]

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

-- ---- 測り方の道具（値が決まる場合だけ：足が 2 本の整数行列）
-- H = 足の距離 × log(ランク)。p での測り方 P = 距離 a × log Σ p^(−a_i / a)（a_i = 単因子の p 進付値）。J = log(p を法としたランク)
pAdicExps :: [Integer] -> Int -> [Int]
pAdicExps divs p = map (\d -> vpOf d (fromIntegral p)) divs

measH :: Int -> Double -> Double
measH r a = a * log (i2d r)

measP :: [Int] -> Int -> Double -> Double
measP exps p a = a * log (sumOf [ i2d p ** (negate (i2d e) / a) | e <- exps ])

savingAt :: [Integer] -> Int -> Double         -- 節約 H − P（距離 1）
savingAt divs p = let ex = pAdicExps divs p in measH (length ex) 1 - measP ex p 1

-- 節約 = 全成分が p^amin で割れる分 common + 隠れた分 hidden（0 以上 log r 以下）
data Split = Split { spCommon, spHidden :: !Double, spExps :: [Int] }

savingSplit :: [Integer] -> Int -> Split
savingSplit divs p =
  let ex = pAdicExps divs p
      amin = if null ex then 0 else minimum ex
      s = sumOf [ i2d p ** negate (i2d (e - amin)) | e <- ex ]
  in Split (i2d amin * log (i2d p)) (log (i2d (length ex) / s)) ex

-- 節約が 0 でない素数 = いちばん大きい単因子を割る素数
savingPrimes :: [Integer] -> [Int]
savingPrimes divs = if null divs then [] else map (fromIntegral . fst) (factorBig (last divs))

frobLog :: Mat -> Double                      -- log ‖T‖₂（成分の 2 乗の和の平方根の log）
frobLog m = 0.5 * bigLn (sum [ v * v | r <- m, v <- r ])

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
