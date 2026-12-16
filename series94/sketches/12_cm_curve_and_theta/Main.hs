-- ============================================
-- 12 楕円曲線の点の数とテータ 【古典】
-- 曲線 E：y² = x³ − x の F_p 上の点の数（無限遠点 1 個を含む）を p + 1 − a_p と書く。この a_p はテータ級数の係数になっている。
-- 　p ≡ 3 (mod 4)：a_p = 0。　p ≡ 1 (mod 4)：p = a² + b² と書いて、a + bi を「a は奇数、b は偶数、a + b ≡ 1 (mod 4)」にそろえると a_p = 2a。
-- そろえたガウス整数 α（これを ψ(α) = α と書く）で作るテータ級数 Σ α·q^(a² + b²) の q^p の係数が、ちょうど a_p。
-- この級数は無限積 q·Π(1 − q^(4m))²(1 − q^(8m))² とも一致する。E は「虚数乗法」をもつ曲線（(x, y) → (−x, iy) という対称性がある）。
-- 係数は Integer（p5.js 版の BigInt）でぴったり計算する。
-- 操作：← → 素数 p（3〜199）　S 画面を保存（SVG）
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

pmax12 :: Int
pmax12 = 200                                  -- ★ 調べる素数の上限

-- 素数 p ごとに：点の数と、そろえたガウス整数（なければ Nothing）
data Entry = Entry { eP :: !Int, ePts :: !Int, ePrim :: !(Maybe (Int, Int)) }

data World = World
  { wSel  :: !Int                             -- 選んでいる素数の番号
  , wTest :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "94-12 CM curve and theta" (World 5 []))
  { skBack  = col paperc
  , skStart = \_ -> do
      printSelfTest selfTest
      _ <- evaluate (sum (map ePts list12) + V.length (fst th12))
      pure (World 5 selfTest)
  , skDraw  = draw
  , skEvent = event }

list12 :: [Entry]
list12 = [ Entry p (countPoints12 p) (primaryOf12 p) | p <- [3 .. pmax12 - 1], isPrimeNum p ]

listV12 :: V.Vector Entry
listV12 = V.fromList list12

th12 :: (V.Vector Integer, V.Vector Integer)
th12 = primaryTheta12 pmax12

-- y² = x³ − x の解 (x, y) を全部（総当たり）
curvePoints12 :: Int -> [(Int, Int)]
curvePoints12 p =
  let roots = V.accum (flip (:)) (V.replicate p []) [ ((y * y) `mod` p, y) | y <- [0 .. p - 1] ]
  in [ (x, y) | x <- [0 .. p - 1], y <- reverse (roots V.! fpMod (x * x * x - x) p) ]

countPoints12 :: Int -> Int                   -- 無限遠点を 1 個足す
countPoints12 p = length (curvePoints12 p) + 1

isPrimary12 :: Int -> Int -> Bool
isPrimary12 a b = fpMod a 2 == 1 && fpMod b 2 == 0 && fpMod (a + b) 4 == 1

-- p = a² + b² の、そろえた a + bi（b > 0 のほう）
primaryOf12 :: Int -> Maybe (Int, Int)
primaryOf12 p = case [ (a, b) | a <- [-15 .. 15], b <- [1 .. 15], a * a + b * b == p, isPrimary12 a b ] of
  (x : _) -> Just x
  [] -> Nothing

-- Σ_{そろえた α} α·q^(N(α)) の係数（実部, 虚部）
primaryTheta12 :: Int -> (V.Vector Integer, V.Vector Integer)
primaryTheta12 nmax =
  let m = floor (sqrt (i2d nmax) :: Double) :: Int
      ts = [ (n, a, b) | a <- [negate m .. m], b <- [negate m .. m], let n = a * a + b * b, n >= 1, n <= nmax, isPrimary12 a b ]
  in ( V.accum (+) (V.replicate (nmax + 1) 0) [ (n, toInteger a) | (n, a, _) <- ts ]
     , V.accum (+) (V.replicate (nmax + 1) 0) [ (n, toInteger b) | (n, _, b) <- ts ] )

-- q·Π_{m ≥ 1} (1 − q^(4m))²·(1 − q^(8m))² の係数
etaProduct12 :: Int -> V.Vector Integer
etaProduct12 nmax =
  let c0 = V.generate (nmax + 1) (\n -> if n == 1 then 1 else 0)
      times c m = V.generate (nmax + 1) (\k -> if k >= m then c V.! k - c V.! (k - m) else c V.! k)
  in foldl' (\c m -> times (times c m) m) c0 ([4, 8 .. nmax] ++ [8, 16 .. nmax])

coefAt :: V.Vector Integer -> Int -> Integer
coefAt v n = if n >= 0 && n < V.length v then v V.! n else 0

draw :: Env -> World -> Picture
draw env w = view env
  ( [ paperBg env
    , hudTitle env "Points on the elliptic curve y^2 = x^3 - x and theta" "Left/Right prime p (3-199)   S save" "[classical] a_p = p + 1 - (number of points) equals a coefficient of a theta series built from Gaussian integers (CM curve)"
    , panelBox x0 y0 sz sz ]
    ++ [ Color (col magc) (if cell >= 6 then circleAt (x0 + (i2f qx + 0.5) * cell) (y0 + sz - (i2f qy + 0.5) * cell) (min 14 (cell * 0.7))
                           else rectTL (x0 + i2f qx * cell) (y0 + sz - (i2f qy + 1) * cell) (max 2 cell) (max 2 cell))
       | (qx, qy) <- curvePoints12 p ]
    ++ [ note ("solutions (x, y) in F_" ++ show p ++ ": " ++ show (ePts e - 1) ++ " + 1 point at infinity = " ++ show (ePts e) ++ " points") x0 (y0 + sz + 20) ink 14
       , note ("p = " ++ show p ++ " (p = " ++ show (p `mod` 4) ++ " mod 4)    points = " ++ show (ePts e) ++ "    a_p = p + 1 - " ++ show (ePts e) ++ " = " ++ show ap) rx y ink 17 ]
    ++ (case ePrim e of
          Just (a, b) ->
            [ note ("p = a^2 + b^2 = (" ++ show a ++ ")^2 + " ++ show b ++ "^2    primary Gaussian integer alpha = " ++ show a ++ " +- " ++ show b ++ "i") rx (y + 30) magc 14
            , note "(a odd, b even, a + b = 1 mod 4)" rx (y + 50) magc 14
            , note ("coefficient of q^" ++ show p ++ " = alpha + conj(alpha) = 2a = " ++ show (coefAt (fst th12) p) ++ "  ->  equals a_p") rx (y + 74) seac 15 ]
          Nothing ->
            [ note "p = 3 (mod 4) is not a sum of two squares (93/03) -> no Gaussian integer of norm p" rx (y + 30) magc 14
            , note ("coefficient of q^" ++ show p ++ " = 0  ->  a_p = 0, exactly p + 1 points") rx (y + 74) seac 15 ])
    -- a_p のグラフ
    ++ [ panelBox gx gy gw gh, Color (col linec) (Line [(gx, mid), (gx + gw, mid)]) ]
    ++ [ Color (col dimc) (Line [ (gx + gw * i2f v / i2f pmax12, mid - sg * 2 * sqrt (i2f v) * sc) | v <- [2, 6 .. pmax12] ]) | sg <- [1, -1] ]
    ++ [ if a == 0 then Color (col c) (circleAt px mid 3) else Color (col c) (lineW wt (px, mid) (px, mid - i2f a * sc))
       | (k, q) <- zip [0 :: Int ..] list12
       , let a = eP q + 1 - ePts q
             px = gx + gw * i2f (eP q) / i2f pmax12
             c = if k == wSel w then magc else if eP q `mod` 4 == 1 then seac else dimc
             wt = if k == wSel w then 4 else 2 ]
    ++ [ note "a_p (up) against p (right). green = p = 1 (mod 4), gray dots = p = 3 (a_p = 0)." (gx + 8) (gy + gh - 26) dimc 14
       , note "The curves are +-2 sqrt p (Hasse bound)." (gx + 8) (gy + gh - 8) dimc 14
       , note "theta series sum alpha q^N(alpha) = q - 2q^5 - 3q^9 + 6q^13 + 2q^17 - ...  =  q prod (1 - q^(4m))^2 (1 - q^(8m))^2  (same up to n = 200: self-test)" 50 by ink 14
       , note "|a_p| <= 2 sqrt p follows from a_p = 2a and a^2 <= a^2 + b^2 = p. For this curve the 'Riemann hypothesis for curves over" 50 (by + 22) dimc 14
       , note "finite fields' (series 92) becomes a statement about the size of theta coefficients." 50 (by + 42) dimc 14
       , drawSelfTest env (wTest w) ] )
  where
    e = listV12 V.! clampI (wSel w) 0 (V.length listV12 - 1)
    p = eP e
    ap = p + 1 - ePts e
    sz = min 400 (envH env - 330)
    x0 = 50
    y0 = 124
    cell = sz / i2f p
    rx = x0 + sz + 50
    y = 136
    gx = rx
    gy = y + 100
    gw = envW env - rx - 40
    gh = min 250 (envH env - gy - 190)
    mid = gy + gh / 2
    sc = (gh / 2 - 8) / (2 * sqrt (i2f pmax12))
    by = max (gy + gh + 30) (y0 + sz + 50)

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (SpecialKey KeyRight) Down _ _ -> pure w { wSel = min (length list12 - 1) (wSel w + 1) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure w { wSel = max 0 (wSel w - 1) }
  EventKey (Char c) Down _ _ | c == 's' || c == 'S' -> saveSvg "cm_curve_and_theta" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. p = 5：解は 7 個、無限遠点を足して 8 点。a_5 = 6 − 8 = −2。5 = (−1)² + 2² なので 2a = −2。手で確かめよう。
-- 2. p = 7, 11, 19, …（p ≡ 3 mod 4）では、点の数がいつも p + 1。左の図で、x → −x の対称性を探そう。
-- 3. p = 13 = 3² + 2²。a = 3 か −3 か？ 「a + b ≡ 1 (mod 4)」で決まる。a_13 はいくつ？
-- 4. グラフで a_p が ±2√p の曲線にいちばん近づくのはどの p？ そのとき b は小さい？ 大きい？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let (tre, tim) = th12
      apOf q = eP q + 1 - ePts q
      bad = length [ () | q <- list12, toInteger (apOf q) /= coefAt tre (eP q) || coefAt tim (eP q) /= 0 ]
            + length [ () | q <- list12, eP q `mod` 4 /= 3, case ePrim q of { Nothing -> True; Just (a, _) -> apOf q /= 2 * a } ]
      q3 = [ q | q <- list12, eP q `mod` 4 == 3 ]
      n3 = length q3
      n1 = length list12 - n3
      bad3 = length [ () | q <- q3, apOf q /= 0 || ePrim q /= Nothing ]
      eta = etaProduct12 pmax12
      eb = length [ () | n <- [0 .. pmax12], coefAt eta n /= coefAt tre n || coefAt tim n /= 0 ]
      hasse = and [ i2d (apOf q) ** 2 <= 4 * i2d (eP q) | q <- list12 ]
      mult = and [ coefAt tre m * coefAt tre n == coefAt tre (m * n) | m <- [1 .. 14], n <- [1 .. 200 `div` m], gcdInt m n == 1 ]
  in [ ("3 ≤ p < 200 の素数 " ++ show (length list12) ++ " 個すべてで、総当たりで数えた a_p = テータ級数の q^p の係数", bad == 0 && length list12 == 45)
     , ("p ≡ 3 (mod 4) の " ++ show n3 ++ " 個では a_p = 0、p ≡ 1 (mod 4) の " ++ show n1 ++ " 個では a_p = 2a（a + bi は a 奇数・b 偶数・a + b ≡ 1 mod 4）", bad3 == 0 && n1 + n3 == 45 && n1 == 21)
     , ("テータ級数の係数 = 無限積 q·Π(1 − q^(4m))²(1 − q^(8m))² の係数（n ≤ 200、BigInt でぴったり）", eb == 0 && coefAt eta 5 == -2 && coefAt eta 9 == -3 && coefAt eta 13 == 6)
     , ("p = 5：解は 7 個（+ 無限遠点で 8 点）、a_5 = −2、そろえた α = −1 + 2i", length (curvePoints12 5) == 7 && primaryOf12 5 == Just (-1, 2))
     , ("ハッセの限界 a_p² ≤ 4p（45 個すべて）", hasse)
     , ("係数は乗法的：互いに素な m, n で c(mn) = c(m)·c(n)（mn ≤ 200、m ≤ 14）", mult) ]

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

-- ---- 有限体 F_p の計算（p は奇素数。数は 0〜p−1 の整数で表す）
fpMod :: Int -> Int -> Int
fpMod a p = a `mod` p

fpPow :: Int -> Int -> Int -> Int
fpPow a0 e0 p = go 1 (fpMod a0 p) e0
  where go r a e = if e <= 0 then r else go (if odd e then (r * a) `mod` p else r) ((a * a) `mod` p) (e `div` 2)

fpInv :: Int -> Int -> Int                    -- 逆数（フェルマーの小定理：a^(p−2)）
fpInv a p = fpPow a (p - 2) p

legendreSym :: Int -> Int -> Int              -- ルジャンドル記号：a が平方なら 1、ちがえば −1、0 なら 0
legendreSym a0 p = let a = fpMod a0 p in if a == 0 then 0 else if fpPow a ((p - 1) `div` 2) p == 1 then 1 else -1

nonSquareOf :: Int -> Int                     -- いちばん小さい「平方でない数」
nonSquareOf p = headOr (-1) [e | e <- [2 .. p - 1], legendreSym e p == -1]

isPrimeNum :: Int -> Bool
isPrimeNum n = n >= 2 && all (\d -> n `mod` d /= 0) (takeWhile (\d -> d * d <= n) [2 ..])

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

-- ---- 二次形式と類数
reducedForms :: Int -> [(Int, Int, Int)]      -- 判別式 −D の簡約形式 (a, b, c)（b² − 4ac = −D）
reducedForms bigD =
  [ (a, b, c) | a <- takeWhile (\a -> 3 * a * a <= bigD) [1 ..], b <- [negate a + 1 .. a]
  , let num = b * b + bigD, num `mod` (4 * a) == 0
  , let c = num `div` (4 * a), not (c < a || (a == c && b < 0)) ]

gcdInt :: Int -> Int -> Int
gcdInt a b = gcd a b

classNumPrim :: Int -> Int                    -- h(−D)：原始的な簡約形式の数
classNumPrim bigD = length [ () | (a, b, c) <- reducedForms bigD, gcdInt (gcdInt a b) c == 1 ]

hurwitz12 :: Int -> Int                       -- 12 × フルヴィッツの類数 H(D)
hurwitz12 bigD = sum [ if b == 0 && a == c then 6 else if a == b && b == c then 4 else 12 | (a, b, c) <- reducedForms bigD ]

countR3 :: Int -> Int                         -- r₃(n)：x² + y² + z² = n となる整数の組の数（総当たり）
countR3 n =
  let m = floor (sqrt (i2d n) :: Double) :: Int
  in sum [ if z == 0 then 1 else 2 | x <- [negate m .. m], y <- [negate m .. m], let r = n - x * x - y * y, r >= 0
         , let z = jsRound (sqrt (i2d r)), z * z == r ]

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
