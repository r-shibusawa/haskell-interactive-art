-- ============================================
-- 11 指標のリフトとテータ級数 【古典】
-- いちばん古典的なテータリフト：円周の群 U(1) の指標 e^(ikφ)（k は整数）をリフトすると、テータ級数
-- 　Θ_k(q) = Σ_{a, b} (a + bi)^k·q^(a² + b²)　　（a, b は整数。q^n の係数 c_k(n) = 半径 √n の円の上の格子点での (a + bi)^k の和）
-- になる。k = 0 なら「2 つの平方の和」の θ²（93 の 01）、k = 4 が 93 の 14 の重みつきテータ。
-- k が 4 の倍数でないと、全部の係数が 0 になる：格子を 90° 回す（i をかける）と和は同じなのに、値は i^k 倍になるから。
-- 「リフトが 0 になるか、ならないか」がテータ対応でいちばん大事な問い。その最初の例。
-- 係数は Integer（p5.js 版の BigInt）でぴったり計算する。
-- 操作：↑ ↓ 指標の番号 k（0〜12）　← → 円の n　S 画面を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2, white)
import Control.Exception (evaluate)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import qualified Data.IntMap.Strict as IM
import Data.List (foldl')
import qualified Data.Sequence as Seq
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import Data.List (sortBy)
import Data.Ord (comparing)
kval0, nval0 :: Int
kval0 = 4                                     -- ★ 最初の k
nval0 = 5                                     -- ★ 最初の n（a² + b² = n の円）

rad11, nmax11 :: Int
rad11 = 7                                     -- ★ 表示する格子の範囲
nmax11 = 49                                   -- ★ n の上限

data World = World
  { wK, wN  :: !Int
  , wCoef   :: (V.Vector Integer, V.Vector Integer)   -- c_k(n)（n ≤ 200）
  , wTest   :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "94-11 Lift of a character" world0)
  { skBack  = col paperc
  , skStart = \_ -> do
      printSelfTest selfTest
      w <- evaluate world0
      _ <- evaluate (V.sum (fst (wCoef w)))
      pure w { wTest = selfTest }
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World kval0 nval0 (weightedTheta kval0 200) []

-- a² + b² = n の格子点を、偏角の順に
ringPts11 :: Int -> [(Int, Int)]
ringPts11 n =
  let m = floor (sqrt (i2d n) :: Double) :: Int
  in sortBy (comparing (\(a, b) -> atan2 (i2d b) (i2d a))) [ (a, b) | a <- [negate m .. m], b <- [negate m .. m], a * a + b * b == n ]

-- ガウス整数を「−7 − 24i」の形に
bigStr11 :: Integer -> Integer -> String
bigStr11 re im =
  let s = if re < 0 then "-" ++ show (negate re) else show re
  in if im == 0 then s else s ++ (if im < 0 then " - " ++ show (negate im) else " + " ++ show im) ++ "i"

coefAt :: V.Vector Integer -> Int -> Integer
coefAt v n = if n >= 0 && n < V.length v then v V.! n else 0

draw :: Env -> World -> Picture
draw env w = view env
  ( [ paperBg env
    , hudTitle env "Lift of a character and theta series: sum (a + bi)^k q^(a^2 + b^2)" "Up/Down character number k (0-12)   Left/Right circle n   S save" "[classical] Lift of the circle character e^(ik phi). If k is not a multiple of 4 the lift is 0"
    , panelBox 50 120 sz sz ]
    ++ [ Pictures [ Color (if a == 0 && b == 0 then col dimc else colA (if on then 255 else 70) c) (circleAt (cx + i2f a * u) (cy - i2f b * u) (if on then u * 0.62 else u * 0.3))
                  , if on then Color (col ink) (ringAt (cx + i2f a * u) (cy - i2f b * u) (u * 0.62) 1.5) else Blank ]
       | a <- [negate rad11 .. rad11], b <- [negate rad11 .. rad11]
       , let on = a * a + b * b == n
             c = phaseRGB (i2d k * atan2 (i2d b) (i2d a)) ]
    ++ [ if sqrt (i2d n) <= i2d rad11 + 0.5 then Color (col ink) (ringAt cx cy (2 * sqrt (i2f n) * u) 1) else Blank
       , note ("Lattice points a + bi. Color = argument of (a + bi)^k (= k x argument). " ++ show (length pts) ++ " points on a^2 + b^2 = " ++ show n) 50 (120 + sz + 20) dimc 14
       -- 右上：円の上の値を次々に足す
       , note "Add (a + bi)^k around the circle" rx 112 ink 14
       , panelBox rx 124 pw pw
       , Color (col linec) (Pictures [Line [(rx, py - 24), (rx + pw, py - 24)], Line [(px, 124), (px, 124 + pw)]]) ]
    ++ arrows
    ++ [ Color (col ink) (circleAt px oy 7)
       , if null pts then Blank else Color (col magc) (circleAt (px + f2 sx * sc) (oy - f2 sy * sc) 9)
       , note ("c_" ++ show k ++ "(" ++ show n ++ ") = " ++ bigStr11 cr ci) rx (124 + pw + 24) magc 16
       , note (if null pts then "(no lattice points on this circle)" else if zero then "(the arrows close into a loop -> 0)" else "") rx (124 + pw + 44) magc 14 ]
    ++ [ note ln rx (124 + pw + 66 + 18 * i2f i) ink 14
       | (i, ln) <- zip [0 :: Int ..] (wrapText (tx - rx - 16) 14 (if k `mod` 4 == 0 then "k = " ++ show k ++ " is a multiple of 4: i^k = 1, so nothing cancels"
                                                                  else "k = " ++ show k ++ ": turning the lattice by 90 deg multiplies by i^k = " ++ at' ["1", "i", "-1", "-i"] (k `mod` 4) "" ++ ". The sum must not change -> sum = 0")) ]
    -- 右：係数の表
    ++ [ note ("coefficients c_" ++ show k ++ "(n) of Theta_" ++ show k) tx 112 ink 14 ]
    ++ concat [ [ note ("n = " ++ show m) tx y (if cur then magc else dimc) 14
                , note (bigStr11 (coefAt cre m) (coefAt cim m)) (tx + 80) y (if cur then magc else if coefAt cre m == 0 then dimc else ink) 14 ]
              | m <- [1 .. 20], let y = 112 + 4 + i2f m * 21, let cur = m == n ]
    ++ [ note (if k `mod` 4 == 0
                 then "The lift is not 0: Theta_" ++ show k ++ "(q) = " ++ bigStr11 (coefAt cre 1) 0 ++ "q " ++ (if coefAt cre 2 < 0 then "- " ++ show (negate (coefAt cre 2)) else "+ " ++ show (coefAt cre 2)) ++ "q^2 + ...  (a modular form of weight k + 1 = " ++ show (k + 1) ++ ")"
                 else "The lift is 0: all coefficients up to n = 200 vanish (self-test). This character has no partner on the SL2 side.") 50 by (if k `mod` 4 == 0 then seac else magc) 15
       , note "The same thing as 'the lift of det vanishes' in the finite model of 10. In number theory, proving non-vanishing is the hardest part." 50 (by + 24) dimc 14
       , drawSelfTest env (wTest w) ] )
  where
    k = wK w
    n = wN w
    pts = ringPts11 n
    (cre, cim) = wCoef w
    sz = min 470 (envH env - 300)
    cx = 50 + sz / 2
    cy = 120 + sz / 2
    u = sz / i2f (2 * rad11 + 1)
    rx = 50 + sz + 50
    pw = min 300 (envW env - rx - 340)
    px = rx + pw / 2
    py = 120 + pw / 2 + 24
    oy = 124 + pw / 2
    sc = if null pts then 1 else pw * 0.42 / max 4 (i2f (length pts) * 0.55)
    -- 円の上の点の値を順に足していく矢印
    steps = scanl (\(x, y, _) (a, b) -> let ang = i2d k * atan2 (i2d b) (i2d a) in (x + cos ang, y + sin ang, ang)) (0, 0, 0) pts
    arrows = [ Color (col (phaseRGB ang)) (arrowLine 2.5 (px + f2 x0 * sc) (oy - f2 y0 * sc) (px + f2 x1 * sc) (oy - f2 y1 * sc) 7)
             | ((x0, y0, _), (x1, y1, ang)) <- zip steps (drop 1 steps) ]
    (sx, sy, _) = last steps
    cr = if n <= 200 then coefAt cre n else 0
    ci = if n <= 200 then coefAt cim n else 0
    zero = cr == 0 && ci == 0
    tx = rx + pw + 40
    by = max (124 + pw + 90) (120 + sz + 50)

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (SpecialKey KeyUp) Down _ _ -> pure (recalc w { wK = min 12 (wK w + 1) })
  EventKey (SpecialKey KeyDown) Down _ _ -> pure (recalc w { wK = max 0 (wK w - 1) })
  EventKey (SpecialKey KeyRight) Down _ _ -> pure (recalc w { wN = min nmax11 (wN w + 1) })
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure (recalc w { wN = max 1 (wN w - 1) })
  EventKey (Char c) Down _ _ | c == 's' || c == 'S' -> saveSvg "lift_of_a_character" env (draw env w) >> pure w
  _ -> pure w
  where recalc v = let c = weightedTheta (wK v) 200 in V.sum (fst c) `seq` v { wCoef = c }

-- ---------- やってみよう ----------
-- 1. k = 1, 2, 3 では、どの円でも矢印が閉じて 0 になる。k = 2 のときの輪の形は？
-- 2. k = 4 で n = 5：8 個の点の値を足すと −56。n = 1（4）と n = 2（−16）も手で計算してみよう。
-- 3. k = 0 では c_0(n) は「2 つの平方の和で書く方法の数」r₂(n)。n = 25 はいくつ？
-- 4. k = 8, 12 でも 0 でない。係数はどのくらいの速さで大きくなる？（n^(k/2) くらい）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let cs = [ (k, weightedTheta k 200) | k <- [0 .. 12] ]
      cnt = sum [ 201 | _ <- cs ] :: Int
      zeroOk = and [ coefAt re n == 0 | (k, (re, _)) <- cs, k `mod` 4 /= 0, n <- [0 .. 200] ]
      realOk = and [ coefAt im n == 0 | (_, (_, im)) <- cs, n <- [0 .. 200] ]
      nonzeroOk = and [ coefAt re 1 == 4 | (k, (re, _)) <- cs, k `mod` 4 == 0 ]
      (c0, _) = weightedTheta 0 200
      ok0 = and [ coefAt c0 n == toInteger (length (ringPts11 n)) | n <- [0 .. 200] ]
      (c4, _) = weightedTheta 4 200
      (z0, z1) = gintPow 1 2 4
      (w0, w1) = gintPow 2 (-1) 3
      rot = and [ b0 == a1 && b1 == negate a0 | n <- [1 .. 50], (qa, qb) <- ringPts11 n
                , let (a0, a1) = gintPow qa qb 3, let (b0, b1) = gintPow (negate qb) qa 3 ]
  in [ ("k が 4 の倍数でない（k = 1, 2, 3, 5, …, 11）とき、係数 c_k(n) は n ≤ 200 で全部 0（BigInt のガウス整数でぴったり）", zeroOk && cnt == 13 * 201)
     , ("k = 0, 4, 8, 12 では c_k(1) = 4 ≠ 0（リフトは 0 でない）。虚部はいつも 0", nonzeroOk && realOk)
     , ("k = 0：c_0(n) = 円の上の格子点の数 r₂(n)（n ≤ 200。r₂(25) = " ++ show (coefAt c0 25) ++ "）", ok0 && coefAt c0 25 == 12 && coefAt c0 0 == 1)
     , ("k = 4：手計算と一致 c_4(1) = 4、c_4(2) = −16、c_4(5) = −56、c_4(10) = 224", coefAt c4 1 == 4 && coefAt c4 2 == -16 && coefAt c4 5 == -56 && coefAt c4 10 == 224)
     , ("ガウス整数のべき：(1 + 2i)⁴ = −7 − 24i、(2 − i)³ = 2 − 11i", z0 == -7 && z1 == -24 && w0 == 2 && w1 == -11)
     , ("90° 回した点 i·(a + bi) の 3 乗は、もとの 3 乗の i³ = −i 倍（n ≤ 50 の全部の点）", rot) ]

-- ==================================================
-- ここから下は「ヴェイユ表現の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、整数の計算は Int と Integer（BigInt の代わり）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（干渉縞の色：あたたかい白の紙、深いプラム色の文字、マゼンタと海の緑）
type RGB = (Float, Float, Float)

paperc, ink, magc, seac, okc, badc, dimc, panelc, linec, goldc, white :: RGB
paperc = (250, 246, 239)                      -- 背景
ink = (62, 30, 66)                            -- 文字（プラム）
magc = (196, 38, 120)
seac = (22, 132, 116)
okc = (22, 132, 116)
badc = (200, 48, 48)
dimc = (128, 108, 128)
panelc = (255, 253, 249)
linec = (222, 210, 214)
goldc = (190, 130, 20)
white = (255, 255, 255)

primeList :: [Int]                            -- このシリーズで使う奇素数
primeList = [3, 5, 7, 11, 13, 17, 19, 23]

primeAt :: Int -> Int                         -- PRIME_LIST[i]
primeAt i = at' primeList i 3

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

f2 :: Double -> Float                         -- 描くときの Float（NaN は 0）
f2 v = if isFin v then realToFrac v else 0

i2f :: Int -> Float
i2f = fromIntegral

i2d :: Int -> Double
i2d = fromIntegral

floorI :: Double -> Int
floorI v = if isNaN v || isInfinite v then 0 else floor (clampv v (-1e15) 1e15)

-- JavaScript の Math.round（.5 は大きいほうへ）
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

-- Math.max と同じく NaN が混じったら NaN
maxN :: Double -> Double -> Double
maxN a b = if isNaN a || isNaN b then 0 / 0 else max a b

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

-- 1 次元の配列の i 番目（なければ 0）
uAt :: U.Vector Double -> Int -> Double
uAt v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

-- 文字列を sep でつなぐ（JavaScript の join）
joinWith :: String -> [String] -> String
joinWith sep xs = case xs of
  [] -> ""
  (x : rest) -> x ++ concatMap (sep ++) rest

-- 数を書く（p5.js 版の fmtN：toFixed(d)、"-0.00" は "0.00" に、マイナスは −）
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

-- 複素数を「0.5 − 0.87i」の形に（p5.js 版の fmtCx）
fmtCx :: Double -> Double -> Int -> String
fmtCx re im d =
  let e = 0.5 * 10 ** negate (i2d d)
  in if abs im < e then fmtN re d
     else if abs re < e then fmtN im d ++ "i"
     else fmtN re d ++ (if im < 0 then " − " else " + ") ++ fmtN (abs im) d ++ "i"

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

-- 整数の上付きの指数を ASCII で（画面用）
showI :: Int -> String
showI = show

-- リストの要素を全部、今すぐ計算する
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- 背景（p5.js 版の paperBg）
paperBg :: Env -> Picture
paperBg env = Color (col paperc) (rectTL 0 0 (envW env) (envH env))

-- 矢印（太さ wt、先の大きさ hs。長さ 0.5 以下なら描かない）
arrowLine :: Float -> Float -> Float -> Float -> Float -> Float -> Picture
arrowLine wt x1 y1 x2 y2 hs =
  let l = hyp (x2 - x1) (y2 - y1)
      ux = (x2 - x1) / l
      uy = (y2 - y1) / l
  in if not (l > 0.5) then Blank else
       Pictures [ lineW wt (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
                , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ]

-- 画面の文字は ASCII だけ（記号は近い ASCII に直す）
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '∞' -> "inf"; '−' -> "-"; '×' -> "x"; '≈' -> "~"; '≤' -> "<="; '≥' -> ">="; '→' -> "->"; '←' -> "<-"
          '·' -> "."; '…' -> "..."; '✓' -> "OK"; '✗' -> "x"; 'π' -> "pi"; 'α' -> "a"; 'θ' -> "theta"; 'ϑ' -> "theta"
          'ω' -> "w"; '°' -> " deg"; '²' -> "^2"; '³' -> "^3"; '⁴' -> "^4"; '±' -> "+-"; '′' -> "'"; '⁻' -> "^-"; '¹' -> "1"
          'σ' -> "s"; 'ρ' -> "rho"; 'χ' -> "chi"; 'ψ' -> "psi"; 'γ' -> "g"; 'ε' -> "eps"; 'Θ' -> "Th"; 'ξ' -> "xi"
          'Σ' -> "sum "; 'Π' -> "prod "; '√' -> "sqrt"; '≠' -> "!="; '≡' -> "="; '⊗' -> "(x)"; '⊕' -> "(+)"; '₂' -> "2"; '₃' -> "3"
          '　' -> "  "; '⟨' -> "<"; '⟩' -> ">"; '∤' -> " !| "; '∣' -> "|"
          _ -> [c]

-- 左下が (x, y) の文字（y は文字の下の線 = BASELINE）
say :: String -> Float -> Float -> Float -> Color -> Picture
say s x y size c = Translate x y (Scale 1 (-1) (label 0 0 size c (asciiText s)))

-- 中央揃え・右揃えの文字（y は文字の下の線）
sayC, sayR :: String -> Float -> Float -> Float -> Color -> Picture
sayC s x y size c = say s (x - textW s size / 2) y size c
sayR s x y size c = say s (x - textW s size) y size c

-- p5.js 版の note(s, x, y, 色, 大きさ)：左揃え・BASELINE（大きさは 14 より小さくしない）
note :: String -> Float -> Float -> RGB -> Float -> Picture
note s x y c sz = say s x y (max 14 sz) (col c)

-- p5.js 版の noteC：中央揃え、上下もまん中
noteC :: String -> Float -> Float -> RGB -> Float -> Picture
noteC s x y c sz = let z = max 14 sz in sayC s x (y + z * 0.4) z (col c)

-- 右揃え、上下はまん中
noteR :: String -> Float -> Float -> RGB -> Float -> Picture
noteR s x y c sz = let z = max 14 sz in sayR s x (y + z * 0.4) z (col c)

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

-- 太さ wt の折れ線
pathW :: Float -> [(Float, Float)] -> Picture
pathW wt ps = if wt <= 1 then Line ps else thickPath wt ps

-- パネル（p5.js 版の panelBox）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Pictures [Color (col panelc) (rectTL x y w h), Color (col linec) (frameTL 1 x y w h)]

-- 左上の見出し、操作の説明、確かさの段（[classical] など）
hudTitle :: Env -> String -> String -> String -> Picture
hudTitle env t s tier = Pictures
  [ say t 30 38 22 (col ink)
  , say s 30 62 14 (col dimc)
  , if null tier then Blank else say tier 30 84 14 (col seac) ]

-- 偏角（ラジアン）→ 色。0 = マゼンタ、1/4 回転 = 金、半回転 = 緑、3/4 回転 = 青（p5.js 版の phaseRGB）
phaseRGB :: Double -> RGB
phaseRGB ang =
  let t0 = ang / (2 * pi)
      t = (t0 - fromIntegral (floorI t0)) * 4
      k = max 0 (min 3 (floorI t))
      u = realToFrac (t - i2d k) :: Float
      stops = [(196, 38, 120), (214, 150, 20), (22, 132, 116), (60, 80, 190), (196, 38, 120)]
      (a0, a1, a2) = at' stops k (196, 38, 120)
      (b0, b1, b2) = at' stops (k + 1) (196, 38, 120)
  in (a0 + (b0 - a0) * u, a1 + (b1 - a1) * u, a2 + (b2 - a2) * u)

-- F_p 上の関数：点ごとに円（半径 = 絶対値、色と針 = 偏角）（p5.js 版の drawFnDiscs）
drawFnDiscs :: CV -> Float -> Float -> Float -> Float -> Float -> Bool -> Picture
drawFnDiscs (vr, vi) x0 y0 w rmax scl labels =
  let n = U.length vr
      dx = w / i2f (max 1 n)
  in Pictures
       [ Pictures
           [ Color (col linec) (ringAt cx y0 (2 * rmax) 1)
           , if m > 1e-9
               then Pictures [ Color (colA 220 (phaseRGB a)) (circleAt cx y0 (2 * r))
                             , Color (col ink) (lineW 1.5 (cx, y0) (cx + r * cos af, y0 - r * sin af)) ]
               else Blank
           , if labels && (n <= 13 || even k) then noteC (show k) cx (y0 + rmax + 13) dimc 14 else Blank ]
       | k <- [0 .. n - 1]
       , let cx = x0 + dx * (i2f k + 0.5)
             re = uAt vr k
             im = uAt vi k
             m = hypot re im
             r = min rmax (rmax * f2 m * scl)
             a = atan2 im re
             af = f2 a ]

-- 複素行列：ます目の色 = 偏角、濃さ = 絶対値（p5.js 版の drawCxMat）
drawCxMat :: CM -> Float -> Float -> Float -> Double -> Picture
drawCxMat m x0 y0 cell scl =
  let n = cmN m
  in Pictures
       ( [ Pictures [ Color (col panelc) (rectTL (x0 + i2f j * cell) (y0 + i2f i * cell) cell cell)
                    , if a > 1e-6 then Color (colA (255 * f2 a) (phaseRGB (atan2 im re))) (rectTL (x0 + i2f j * cell) (y0 + i2f i * cell) cell cell) else Blank ]
         | i <- [0 .. n - 1], j <- [0 .. n - 1]
         , let re = uAt (cmRe m) (i * n + j)
               im = uAt (cmIm m) (i * n + j)
               a = min 1 (hypot re im * scl) ]
         ++ [Color (col linec) (frameTL 1 x0 y0 (i2f n * cell) (i2f n * cell))] )

-- 色の見方：偏角の色の輪（p5.js 版の phaseWheel）
phaseWheel :: Float -> Float -> Float -> Picture
phaseWheel cx cy r = Pictures
  ( [ Color (col (phaseRGB (realToFrac a))) (Polygon ((cx, cy) : [ (cx + r * cos t, cy - r * sin t) | s <- [0 .. 4 :: Int], let t = a - pi / 48 - 0.02 + (2 * pi / 48 + 0.04) * i2f s / 4 ]))
    | k <- [0 .. 47 :: Int], let a = i2f k / 48 * 2 * pi ]
    ++ [ Color (col paperc) (circleAt cx cy r)
       , noteC "1" (cx + r + 10) cy dimc 14, noteC "i" cx (cy - r - 11) dimc 14
       , noteC "-1" (cx - r - 14) cy dimc 14, noteC "-i" cx (cy + r + 11) dimc 14 ] )

-- ---- 複素数の行列（n × n。実部と虚部を別々の配列に、行ごとに並べる）
type CV = (U.Vector Double, U.Vector Double)  -- 複素ベクトル（実部, 虚部）

data CM = CM { cmN :: !Int, cmRe :: !(U.Vector Double), cmIm :: !(U.Vector Double) }

cxmNew :: Int -> CM
cxmNew n = let z = U.replicate (n * n) 0 in CM n z z

cxmId :: Int -> CM
cxmId n = CM n (U.generate (n * n) (\k -> if k `div` n == k `mod` n then 1 else 0)) (U.replicate (n * n) 0)

-- 成分 (i, j) を関数で決めて作る
cxmGen :: Int -> (Int -> Int -> (Double, Double)) -> CM
cxmGen n f = let (re, im) = U.unzip (U.generate (n * n) (\k -> f (k `div` n) (k `mod` n))) in CM n re im

cxmMul :: CM -> CM -> CM
cxmMul a b =
  let n = cmN a
      ar = cmRe a
      ai = cmIm a
      br = cmRe b
      bi = cmIm b
      cell q =
        let i = q `div` n
            j = q `mod` n
            go k sr si
              | k >= n = (sr, si)
              | otherwise =
                  let x = U.unsafeIndex ar (i * n + k)
                      y = U.unsafeIndex ai (i * n + k)
                  in if x == 0 && y == 0 then go (k + 1) sr si
                     else let r = U.unsafeIndex br (k * n + j)
                              s = U.unsafeIndex bi (k * n + j)
                          in go (k + 1) (sr + (x * r - y * s)) (si + (x * s + y * r))
        in go 0 0 0
      (re, im) = U.unzip (U.generate (n * n) cell)
  in CM n re im

-- 転置して共役（ユニタリ行列ならこれが逆行列）
cxmAdj :: CM -> CM
cxmAdj a = let n = cmN a in cxmGen n (\i j -> (cmRe a U.! (j * n + i), negate (cmIm a U.! (j * n + i))))

cxmScale :: CM -> Double -> Double -> CM
cxmScale a sr si = let (re, im) = U.unzip (U.zipWith (\x y -> (x * sr - y * si, x * si + y * sr)) (cmRe a) (cmIm a)) in CM (cmN a) re im

cxmAdd :: CM -> CM -> CM
cxmAdd a b = CM (cmN a) (U.zipWith (+) (cmRe a) (cmRe b)) (U.zipWith (+) (cmIm a) (cmIm b))

-- いちばん大きい成分の差
cxmDiff :: CM -> CM -> Double
cxmDiff a b = U.foldl' maxN 0 (U.zipWith4 (\x y u v -> maxN (abs (x - u)) (abs (y - v))) (cmRe a) (cmIm a) (cmRe b) (cmIm b))

cxmTrace :: CM -> (Double, Double)
cxmTrace a = let n = cmN a in foldl' (\(r, i) k -> (r + cmRe a U.! (k * n + k), i + cmIm a U.! (k * n + k))) (0, 0) [0 .. n - 1]

cxmPow :: CM -> Int -> CM
cxmPow a e = foldl' (\r _ -> cxmMul r a) (cxmId (cmN a)) [1 .. e]

-- 行列 × ベクトル
cxmApply :: CM -> CV -> CV
cxmApply a (vr, vi) =
  let n = cmN a
      row i = go 0 0 0
        where go j sr si
                | j >= n = (sr, si)
                | otherwise =
                    let x = U.unsafeIndex (cmRe a) (i * n + j)
                        y = U.unsafeIndex (cmIm a) (i * n + j)
                        r = uAt vr j
                        s = uAt vi j
                    in go (j + 1) (sr + (x * r - y * s)) (si + (x * s + y * r))
  in U.unzip (U.generate n row)

-- a = c·b となる複素数 c を探す（なければ Nothing）→ (実部, 虚部, ずれ)
cxmScalarRatio :: CM -> CM -> Maybe (Double, Double, Double)
cxmScalarRatio a b =
  let pick (bi, bv) k x = let y = cmIm b U.! k
                              m = x * x + y * y
                          in if m > bv then (k, m) else (bi, bv)
      (best, bm) = U.ifoldl' pick (-1, 0) (cmRe b)
  in if best < 0 || bm < 1e-18 then Nothing else
       let ar = cmRe a U.! best
           ai = cmIm a U.! best
           br = cmRe b U.! best
           bi = cmIm b U.! best
           cr = (ar * br + ai * bi) / bm
           ci = (ai * br - ar * bi) / bm
       in Just (cr, ci, cxmDiff a (cxmScale b cr ci))

-- 複素数の行列（行 = (実部, 虚部)）の階数：ピボットつきの掃き出し
cxRankOf :: [CV] -> Int -> Double -> Int
cxRankOf rows ncol tol = runST $ do
  let nr = length rows
  mr <- UM.replicate (max 1 (nr * ncol)) 0
  mi <- UM.replicate (max 1 (nr * ncol)) 0
  forM_ (zip [0 ..] rows) $ \(i, (re, im)) -> forM_ [0 .. ncol - 1] $ \j -> do
    UM.write mr (i * ncol + j) (uAt re j)
    UM.write mi (i * ncol + j) (uAt im j)
  let swapRow a b = when (a /= b) $ forM_ [0 .. ncol - 1] $ \j -> do
        UM.swap mr (a * ncol + j) (b * ncol + j)
        UM.swap mi (a * ncol + j) (b * ncol + j)
      loop c rk
        | c >= ncol || rk >= nr = pure rk
        | otherwise = do
            let findP i bi bv
                  | i >= nr = pure bi
                  | otherwise = do
                      x <- UM.read mr (i * ncol + c)
                      y <- UM.read mi (i * ncol + c)
                      let v = hypot x y
                      if v > bv then findP (i + 1) i v else findP (i + 1) bi bv
            bi <- findP rk (-1) tol
            if bi < 0 then loop (c + 1) rk else do
              swapRow rk bi
              pr <- UM.read mr (rk * ncol + c)
              pim <- UM.read mi (rk * ncol + c)
              let pm = pr * pr + pim * pim
              forM_ [rk + 1 .. nr - 1] $ \i -> do
                xr <- UM.read mr (i * ncol + c)
                xi <- UM.read mi (i * ncol + c)
                when (xr /= 0 || xi /= 0) $ do
                  let fr = (xr * pr + xi * pim) / pm
                      fi = (xi * pr - xr * pim) / pm
                  forM_ [c .. ncol - 1] $ \j -> do
                    ur <- UM.read mr (rk * ncol + j)
                    ui <- UM.read mi (rk * ncol + j)
                    UM.modify mr (\v -> v - (fr * ur - fi * ui)) (i * ncol + j)
                    UM.modify mi (\v -> v - (fr * ui + fi * ur)) (i * ncol + j)
              loop (c + 1) (rk + 1)
  loop 0 0

-- 逆行列（ピボットつきの掃き出し。なければ Nothing）
cxmInv :: CM -> Maybe CM
cxmInv a = runST $ do
  let n = cmN a
  mr <- U.thaw (cmRe a)
  mi <- U.thaw (cmIm a)
  vr <- U.thaw (cmRe (cxmId n))
  vi <- U.thaw (cmIm (cxmId n))
  let qs = [(mr, mi), (vr, vi)]
      col' c = do
        let findP i bi bv
              | i >= n = pure (bi, bv)
              | otherwise = do
                  x <- UM.read mr (i * n + c)
                  y <- UM.read mi (i * n + c)
                  let v = hypot x y
                  if v > bv then findP (i + 1) i v else findP (i + 1) bi bv
        (bi, bv) <- findP c c 0
        if bv < 1e-12 then pure False else do
          when (bi /= c) $ forM_ [0 .. n - 1] $ \j -> forM_ qs $ \(qr, qi) -> do
            UM.swap qr (c * n + j) (bi * n + j)
            UM.swap qi (c * n + j) (bi * n + j)
          pr <- UM.read mr (c * n + c)
          pim <- UM.read mi (c * n + c)
          let pm = pr * pr + pim * pim
          forM_ [0 .. n - 1] $ \j -> forM_ qs $ \(qr, qi) -> do
            xr <- UM.read qr (c * n + j)
            xi <- UM.read qi (c * n + j)
            UM.write qr (c * n + j) ((xr * pr + xi * pim) / pm)
            UM.write qi (c * n + j) ((xi * pr - xr * pim) / pm)
          forM_ [0 .. n - 1] $ \i -> when (i /= c) $ do
            fr <- UM.read mr (i * n + c)
            fi <- UM.read mi (i * n + c)
            when (fr /= 0 || fi /= 0) $ forM_ [0 .. n - 1] $ \j -> forM_ qs $ \(qr, qi) -> do
              ur <- UM.read qr (c * n + j)
              ui <- UM.read qi (c * n + j)
              UM.modify qr (\v -> v - (fr * ur - fi * ui)) (i * n + j)
              UM.modify qi (\v -> v - (fr * ui + fi * ur)) (i * n + j)
          pure True
      go c = if c >= n then pure True else do { ok <- col' c; if ok then go (c + 1) else pure False }
  ok <- go 0
  if not ok then pure Nothing else do
    re <- U.freeze vr
    im <- U.freeze vi
    pure (Just (CM n re im))

-- ---- ガウス整数（Integer でぴったり。BigInt の代わり）
gintPow :: Int -> Int -> Int -> (Integer, Integer)
gintPow a b k = foldl' (\(re, im) _ -> (re * x - im * y, re * y + im * x)) (1, 0) [1 .. k]
  where x = toInteger a
        y = toInteger b

-- c_k(n) = Σ_{a² + b² = n} (a + bi)^k  →  (実部の配列, 虚部の配列)
weightedTheta :: Int -> Int -> (V.Vector Integer, V.Vector Integer)
weightedTheta k nmax =
  let m = floor (sqrt (i2d nmax) :: Double) :: Int
      terms = [ (n, gintPow a b k) | a <- [negate m .. m], b <- [negate m .. m], let n = a * a + b * b, n <= nmax ]
      re = V.accum (+) (V.replicate (nmax + 1) 0) [ (n, r) | (n, (r, _)) <- terms ]
      im = V.accum (+) (V.replicate (nmax + 1) 0) [ (n, i) | (n, (_, i)) <- terms ]
  in (re, im)

-- ---- 自己テストの道具
near :: Double -> Double -> Double -> Bool
near a b tol = isFin a && abs (a - b) <= tol

-- 結果を端末に出す（起動時に 1 回。テスト中は失敗した項目とまとめの 1 行だけ）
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
drawSelfTest env rs = say (selfTestLine rs) (envW env - 200) (envH env - 14) 14 (if all snd rs then col okc else col badc)
