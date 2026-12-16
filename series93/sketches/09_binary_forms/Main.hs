-- ============================================
-- 09 二次形式と類数 ─ 【古典】 ax² + bxy + cy² の形の式（二次形式）を、判別式 D = b² − 4ac ごとに整理する。
-- 変数を x → x + y のように取りかえても「表す数の集まり」は変わらないので、取りかえで移り合う形は同じ仲間（類）と見る。
-- どの類にも「簡約された形」（−a < b ≤ a ≤ c、a = c なら b ≥ 0）がちょうど 1 つある。その個数 h(D) が類数。D = −23 では 3 つ。
-- 右の表は、それぞれの形が表す数（n = ax² + bxy + cy² となる整数 x, y がある n）。左は、形を上半平面の点 (−b + √D)/(2a) で表した図
-- 操作：← → 判別式 D　1 D = −23　2 D = −4　3 D = −20　4 D = −163　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2, rose)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.|.))
import Data.Complex (Complex (..), magnitude, phase, realPart, imagPart)
import Data.List (foldl', sort, sortBy, nub)
import Data.Ord (comparing)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32, Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

nGrid :: Int
nGrid = 200                                   -- ★ 表に並べる n の上限

data World = World
  { wD :: !Int                                -- 判別式
  , wForms :: [Form]                          -- 簡約された形
  , wReps :: [U.Vector Int]                   -- 形ごとの表現数（n = 0…nGrid）
  , wTest :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "93-09 Binary forms and class numbers" world0)
  { skBack  = col night
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \_ _ w -> pure w
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = rebuild (World (-23) [] [] [])        -- ★ 最初の判別式

rebuild :: World -> World
rebuild w = let fs = reducedForms (wD w) in w { wForms = fs, wReps = [ repCounts f nGrid | f <- fs ] }

validDisc :: Int -> Bool
validDisc d = d < 0 && (d `mod` 4 == 0 || d `mod` 4 == 1)

nextDisc :: Int -> Int -> Int
nextDisc d0 dir = go (0 :: Int) d0
  where go k d | k >= 8 = d
               | otherwise = let d' = d + dir in
                   if d' > -3 then -3 else if d' < -400 then -400 else if validDisc d' then d' else go (k + 1) d'

formPoint :: Form -> Int -> (Double, Double)  -- 形 → 上半平面の点 τ = (−b + √D)/(2a)
formPoint (a, b, _) d = (negate (i2d b) / (2 * i2d a), sqrt (i2d (negate d)) / (2 * i2d a))

classColor :: Int -> Int -> RGB
classColor i n = if n <= 3 then at' [gold, aqua, rose] i gold else phaseRGB (0.9 + i2d i * 6.283 / i2d n) 1

-- (a, b, c) と (a, −b, c) は同じ数を表すので、同じ色にする → (色の番号…, 色の数)
colorIndex :: [Form] -> ([Int], Int)
colorIndex fs = foldl' add ([], 0) (zip [0 ..] fs)
  where add (idx, n) (i, (a, b, c)) =
          case [ j | (j, (a', b', c')) <- zip [0 :: Int ..] fs, a' == a && b' == negate b && c' == c ] of
            (j : _) | j < i -> (idx ++ [at' idx j 0], n)
            _ -> (idx ++ [n], n + 1)

draw :: Env -> World -> Picture
draw env w = view env (
  [ hudTitle env "Binary quadratic forms and class numbers" "Left/Right discriminant D   1 D = -23   2 D = -4   3 D = -20   4 D = -163   S save (SVG)"
  , note ("D = " ++ showM d) 30 126 ink 30, note ("class number h(D) = " ++ show h) 190 126 gold 22
  , panelBox 30 146 400 250 ]
  ++ concat [ [ Color (col (classColor (at' cidx i 0) ncol)) (rectTL 46 (y - 12) 14 14), note (formStr f) 70 y ink 14
              , note ("(" ++ show a ++ ", " ++ showM b ++ ", " ++ show c ++ ")") 290 y dimc 14 ]
            | (i, f@(a, b, c)) <- zip [0 ..] (take 9 fs), let y = 174 + 25 * i2f i ]
  ++ [ note ("... and " ++ show (h - 9) ++ " more") 70 (174 + 9 * 25 - 4) dimc 14 | h > 9 ]
  ++ [ Color (col linec) (Line [(40, gy'), (420, gy')])
     , Color (colA 160 gold) (Pictures [ lineW 1.5 (gx' - sc / 2, gy' - sc * sqrt 3 / 2) (gx' - sc / 2, 420), lineW 1.5 (gx' + sc / 2, gy' - sc * sqrt 3 / 2) (gx' + sc / 2, 420)
                                       , polyW 1.5 (arcPts gx' gy' sc (-2 * pi / 3) (negate pi / 3) 40) ]) ]
  ++ [ Color (col (classColor (at' cidx i 0) ncol)) (circleAt (gx' + f2 px' * sc) y 12)
     | (i, f) <- zip [0 ..] fs, let (px', py') = formPoint f d; y = gy' - f2 py' * sc, y > 410 ]
  ++ [ note "reduced form = point (-b + sqrt D)/(2a)" 40 (gy' + 36) dimc 14
     , note "inside the gold region |x| <= 1/2, |tau| >= 1" 40 (gy' + 56) dimc 14
     , noteC "-1/2" (gx' - sc / 2) (gy' + 12) dimc 14, noteC "0" gx' (gy' + 12) dimc 14, noteC "1/2" (gx' + sc / 2) (gy' + 12) dimc 14
     , note ("n = 1..." ++ show nGrid ++ " coloured by the forms representing n (dark: none); primes framed") x0 134 ink 14 ]
  ++ concat [ let x = x0 + i2f ((n - 1) `mod` cols) * cw
                  y = y0 + i2f ((n - 1) `div` cols) * chh
                  seen = nubOrd [ at' cidx i 0 | (i, r) <- zip [0 ..] (wReps w), vAt r n > 0 ]
                  ns = length seen
              in [ Color (col panelc) (rectTL (x + 1) (y + 1) (cw - 2) (chh - 2)) ]
                 ++ [ Color (colA 215 (classColor ci ncol)) (rectTL (x + 1 + i2f k * (cw - 2) / i2f ns) (y + 1) ((cw - 2) / i2f ns) (chh - 2)) | (k, ci) <- zip [0 :: Int ..] seen ]
                 ++ [ Color (col ink) (frameTL 1.5 (x + 1) (y + 1) (cw - 2) (chh - 2)) | isPrimeN n ]
                 ++ [ noteC (show n) (x + cw / 2) (y + chh / 2) (if ns > 0 then night else dimc) 14 ]
            | n <- [1 .. nGrid] ]
  ++ [ note (if ncol < h then "(a, b, c) and (a, -b, c) are swapped by y -> -y: same numbers, same colour (" ++ show ncol ++ " colours)" else show ncol ++ " colours") x0 yb dimc 14
     , note "[classical] h(D) = 1: decided by residues (as in 03)." x0 (yb + 22) dimc 14
     , note "h(D) > 1: residues alone may not decide which form represents n" x0 (yb + 42) dimc 14
     , drawSelfTest env (wTest w) ])
  where
    d = wD w
    fs = wForms w
    h = length fs
    (cidx, ncol) = colorIndex fs
    gx' = 230
    gy' = 700
    sc = min 120 (280 / max 1.2 (f2 (sqrt (i2d (negate d)) / 2 + 0.2)))
    x0 = 470
    cols = 20
    cw = (envW env - x0 - 30) / i2f cols
    chh = 46
    y0 = 150
    yb = y0 + 10 * chh + 24
    nubOrd = foldl' (\acc v -> if v `elem` acc then acc else acc ++ [v]) []

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (SpecialKey KeyRight) Down _ _ -> pure (rebuild w { wD = nextDisc (wD w) (-1) })
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure (rebuild w { wD = nextDisc (wD w) 1 })
  EventKey (Char c) Down _ _
    | c == '1' -> pure (rebuild w { wD = -23 })
    | c == '2' -> pure (rebuild w { wD = -4 })
    | c == '3' -> pure (rebuild w { wD = -20 })
    | c == '4' -> pure (rebuild w { wD = -163 })
    | c == 's' || c == 'S' -> saveSvg "binary_forms" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. D = −23：x² + xy + 6y²、2x² + xy + 3y²、2x² − xy + 3y² の 3 つ。素数 2, 3, 13 は金色ではなく水色。59 は？
-- 2. 2 で D = −4（x² + y² だけ）、4 で D = −163（x² + xy + 41y² だけ）。類数 1 の D は −163 が最後（これより先にはない）
-- 3. D = −20 は x² + 5y² と 2x² + 2xy + 3y²。03 の形 6 で灰色だった素数 3, 7, 23 は、もう 1 つの形のほうで表される
-- 4. → で D を進めて、類数が大きい D を探そう。D = −71 は 7、D = −199 は 9。左下の図の点の数が類数

-- 奇数の素数 p：D が p を法として平方数なら 1、そうでなければ −1（総当たり）。p = 2：D を 8 で割って 1 余れば 1
kronSmall :: Int -> Int -> Int
kronSmall d p
  | p == 2 = if d `mod` 8 == 1 then 1 else -1
  | otherwise = let r = d `mod` p in if r == 0 then 0 else if any (\x -> (x * x) `mod` p == r) [1 .. p - 1] then 1 else -1

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let hs = [(-23, 3), (-4, 1), (-20, 2), (-163, 1), (-3, 1), (-15, 2), (-47, 5), (-71, 7), (-199, 9)]
      okH = all (\(d, h) -> length (reducedForms d) == h)
      allR = [ (d, f) | d <- [-3, -4 .. -200], validDisc d, f <- reducedForms d ]
      okR = and [ b * b - 4 * a * c == d && (negate a < b && b <= a && a <= c) && not (a == c && b < 0) && gcdN (gcdN a b) c == 1
                  && abs px <= 0.5 + 1e-12 && px * px + py * py >= 1 - 1e-12
                | (d, f@(a, b, c)) <- allR, let (px, py) = formPoint f d ]
      r1 = repCounts (2, 1, 3) 200
      r2 = repCounts (2, -1, 3) 200
      r3 = repCounts (1, 1, 6) 200
      r4 = repCounts (1, 3, 8) 200
      okP = and [ (vAt r1 p > 0 || vAt r3 p > 0) == (p == 23 || kronSmall (-23) p == 1) | p <- primesBelow 200 ]
  in [ ("類数：h(−23) = 3、h(−4) = 1、h(−20) = 2、h(−163) = 1", okH (take 4 hs))
     , ("類数：h(−3) = 1、h(−15) = 2、h(−47) = 5、h(−71) = 7、h(−199) = 9", okH (drop 4 hs))
     , ("D = −23 の簡約された形は (1, 1, 6), (2, −1, 3), (2, 1, 3)", reducedForms (-23) == [(1, 1, 6), (2, -1, 3), (2, 1, 3)])
     , ("D = −3…−200 の簡約された形 " ++ show (length allR) ++ " 個：判別式が D、不等式をみたす、点が領域 |x| ≤ 1/2, |τ| ≥ 1 の中", okR && length allR > 300)
     , ("(2, 1, 3) と (2, −1, 3) は同じ数を同じ回数だけ表す（n ≤ 200）。x → x + y で移る (1, 1, 6) と (1, 3, 8) も同じ", r1 == r2 && r3 == r4 && vAt r1 2 == 2 && vAt r3 2 == 0)
     , ("素数 p < 200 が D = −23 のどれかの形で表される ⇔ p = 23 か、−23 が p を法として平方数（p = 2 は表される）", okP && vAt r1 2 > 0)
     , ("D ≡ 2, 3 (mod 4) には形がない：reducedForms(−22) と reducedForms(−21) は空", null (reducedForms (-22)) && null (reducedForms (-21)) && nextDisc (-23) (-1) == -24 && nextDisc (-24) (-1) == -27) ]

-- ==================================================
-- ここから下は「テータ関数の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 整数の計算（数え上げ、約数、類数、係数）は正確な整数（Int は 64 ビット、大きくなるところは Integer）。
-- テータ関数の値や積分は Double（倍精度）、描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（夜の格子：深い藍の地、やわらかい白の文字、金と水色のしるし）
type RGB = (Float, Float, Float)

night, ink, gold, aqua, rose, okc, badc, dimc, panelc, linec :: RGB
night = (17, 19, 46)                          -- 背景（夜の藍）
ink = (234, 236, 247)                         -- 文字（やわらかい白）
gold = (244, 200, 92)
aqua = (96, 216, 208)
rose = (246, 138, 156)
okc = (130, 224, 154)
badc = (255, 120, 110)
dimc = (160, 165, 202)
panelc = (27, 30, 66)
linec = (64, 69, 122)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

w8 :: Float -> Word8                          -- 0〜255 の小数を画素の 1 バイトに
w8 v = if isNaN v then 0 else fromIntegral (max 0 (min 255 (round v :: Int)))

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

jsRound :: Double -> Int                      -- Math.round（.5 は大きいほうへ）
jsRound v = floorI (v + 0.5)

-- JavaScript の a % b（小数。符号は a と同じ。ちょうどの計算）
fmodD :: Double -> Double -> Double
fmodD a b
  | not (isFin a) || b == 0 = 0
  | abs (a / b) < 1e18 = a - b * fromIntegral (truncate (a / b) :: Int)
  | otherwise = a - b * fromIntegral (truncate (a / b) :: Integer)

at' :: [a] -> Int -> a -> a                   -- リストの i 番目（なければ d）
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

lastOr :: a -> [a] -> a
lastOr d xs = if null xs then d else last xs

joinWith :: String -> [String] -> String      -- JavaScript の join
joinWith sep xs = case xs of
  [] -> ""
  (x : rest) -> x ++ concatMap (sep ++) rest

-- 数を書く。toFixed は JavaScript の v.toFixed(d) と同じ（ちょうどの 10 進で丸める）
toFixed :: Double -> Int -> String
toFixed v d
  | isNaN v = "NaN"
  | isInfinite v = if v > 0 then "Infinity" else "-Infinity"
  | otherwise = (if v < 0 then "-" else "") ++ fixedDigits n d
  where n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer

fixedDigits :: Integer -> Int -> String
fixedDigits n d =
  let ds = show n
      padded = replicate (d + 1 - length ds) '0' ++ ds
      (ip, fp) = splitAt (length padded - d) padded
  in if d > 0 then ip ++ "." ++ fp else ip

-- p5.js 版の fmtN：toFixed(d)、"-0.00" は "0.00" に、マイナスは "−"
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = let s = toFixed v d
                    s' = if take 1 s == "-" && all (`elem` "0.") (drop 1 s) then drop 1 s else s
                in case s' of
                     ('-' : r) -> '−' : r
                     _ -> s'

-- p5.js 版の fmtE：1.2 × 10^−13 の形
fmtE :: Double -> Int -> String
fmtE v d
  | isNaN v = "?"
  | v == 0 = "0"
  | otherwise = repl (toExpN d v)
  where repl s = case s of
          ('e' : '-' : r) -> " × 10^−" ++ r
          ('e' : '+' : r) -> " × 10^" ++ r
          (c : r) -> c : repl r
          [] -> []

-- v.toExponential(d)
toExpN :: Int -> Double -> String
toExpN d v
  | not (isFin v) = jsNum v
  | v == 0 = "0" ++ (if d > 0 then "." ++ replicate d '0' else "") ++ "e+0"
  | otherwise =
      let (n2, e2) = sigDigits (d + 1) v
          ds = show n2
      in (if v < 0 then "-" else "") ++ take 1 ds ++ (if d > 0 then "." ++ drop 1 ds else "") ++ "e" ++ (if e2 >= 0 then "+" else "-") ++ show (abs e2)

-- 有効数字 k 桁：(k 桁の整数, 先頭の桁の指数)
sigDigits :: Int -> Double -> (Integer, Int)
sigDigits k v =
  let a = toRational (abs v)
      top = 10 ^ k :: Integer
      e0 = floor (logBase 10 (abs v)) :: Int
      pick e = (floor (a / (10 ^^ (e - k + 1)) + 1 / 2) :: Integer, e)
      (n1, e1) = let (n, e) = pick e0 in if n >= top then pick (e0 + 1) else if n < top `div` 10 then pick (e0 - 1) else (n, e)
  in if n1 >= top then (n1 `div` 10, e1 + 1) else (n1, e1)

-- v.toPrecision(k)（文字列。0.00400 のように末尾の 0 も残す）
toPrecisionS :: Int -> Double -> String
toPrecisionS k v
  | not (isFin v) = jsNum v
  | v == 0 = if k > 1 then "0." ++ replicate (k - 1) '0' else "0"
  | otherwise =
      let (n2, e2) = sigDigits k v
          ds = show n2
          sg = if v < 0 then "-" else ""
      in sg ++ if e2 < -6 || e2 >= k then take 1 ds ++ (if k > 1 then "." ++ drop 1 ds else "") ++ "e" ++ (if e2 >= 0 then "+" else "-") ++ show (abs e2)
               else if e2 >= 0 then take (e2 + 1) ds ++ (if k > e2 + 1 then "." ++ drop (e2 + 1) ds else "")
               else "0." ++ replicate (negate e2 - 1) '0' ++ ds

-- +v.toPrecision(k) を String にしたもの（目盛りの数）
precN :: Int -> Double -> String
precN k v
  | not (isFin v) || v == 0 = jsNum v
  | otherwise = let (n2, e2) = sigDigits k v
                    r = fromRational (fromIntegral n2 * 10 ^^ (e2 - k + 1)) :: Double
                in jsNum (if v < 0 then negate r else r)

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

-- 整数を書く（マイナスは "−"。p5.js 版の String(v).replace('-', '−')）
showM :: (Show a, Integral a) => a -> String
showM v = if v < 0 then '−' : show (negate v) else show v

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

-- 画面の文字は ASCII だけ（記号は近い ASCII に直す）
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '∞' -> "inf"; '−' -> "-"; '×' -> "x"; '≈' -> "~"; '≤' -> "<="; '≥' -> ">="; '→' -> "->"; '←' -> "<-"
          '·' -> "."; '…' -> "..."; '✓' -> "OK"; '✗' -> "x"; 'π' -> "pi"; 'θ' -> "theta"; 'ϑ' -> "theta"
          'τ' -> "tau"; '²' -> "^2"; '³' -> "^3"; '⁴' -> "^4"; '±' -> "+-"; 'ξ' -> "xi"; 'ζ' -> "zeta"; 'Λ' -> "Lambda"
          'Γ' -> "Gamma"; 'χ' -> "chi"; 'ψ' -> "psi"; 'Σ' -> "sum "; 'Π' -> "prod "; '√' -> "sqrt"; '≠' -> "!="
          '≡' -> "="; '⇔' -> "<->"; '—' -> "-"; '　' -> "  "
          _ -> if fromEnum c < 128 then [c] else "?"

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

sayRM :: String -> Float -> Float -> Float -> Color -> Picture
sayRM s x y size c = sayR s x (y + size * 0.4) size c

sayLM :: String -> Float -> Float -> Float -> Color -> Picture
sayLM s x y size c = say s x (y + size * 0.4) size c

-- p5.js 版の note・noteC・noteR（大きさは 14 より小さくしない）
note, noteC, noteR :: String -> Float -> Float -> RGB -> Float -> Picture
note s x y c sz = say s x y (max 14 sz) (col c)
noteC s x y c sz = sayM s x y (max 14 sz) (col c)
noteR s x y c sz = sayR s x y (max 14 sz) (col c)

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
ringAt x y d wt = if wt <= 1 then Translate x y (Circle (max 0 d / 2)) else Translate x y (ring (max 0 d / 2) wt)

-- 左上が (x, y) の塗りつぶした長方形
rectTL :: Float -> Float -> Float -> Float -> Picture
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

-- 左上が (x, y) の長方形の枠（太さ wt）
frameTL :: Float -> Float -> Float -> Float -> Float -> Picture
frameTL wt x y w h = if wt <= 1 then Line [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]
                     else thickPath wt [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y - wt / 2)]

-- 枠つきの長方形（塗り f、枠 s、太さ wt）
boxTL :: RGB -> RGB -> Float -> Float -> Float -> Float -> Float -> Picture
boxTL f s wt x y w h = Pictures [Color (col f) (rectTL x y w h), Color (col s) (frameTL wt x y w h)]

-- 太さ wt の線分（1 以下は細い線）
lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

-- 折れ線（点が 2 つ以上あるときだけ）
polyW :: Float -> [(Float, Float)] -> Picture
polyW wt pts = case pts of
  (_ : _ : _) -> if wt <= 1 then Line pts else thickPath wt pts
  _ -> Blank

-- 点線
dashLine :: Float -> Float -> Float -> Float -> Float -> Float -> Float -> Picture
dashLine wt x1 y1 x2 y2 on off =
  let l = sqrt ((x2 - x1) ^ (2 :: Int) + (y2 - y1) ^ (2 :: Int))
      per = on + off
      p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)
  in if not (l > 0) || not (per > 0) then Blank else
       Pictures [ lineW wt (p s) (p (min l (s + on))) | s <- takeWhile (< l) (iterate (+ per) 0) ]

-- 円弧（中心、半径、角度 a0 → a1。p5.js と同じく y は下向き）
arcPts :: Float -> Float -> Float -> Float -> Float -> Int -> [(Float, Float)]
arcPts cx cy r a0 a1 n = [ (cx + r * cos a, cy + r * sin a) | k <- [0 .. n], let a = a0 + (a1 - a0) * i2f k / i2f n ]

-- パネル（p5.js 版の panelBox）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = boxTL panelc linec 1 x y w h

-- 左上の見出し・確かさの段階（[classical]）・操作の説明（幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = hudTitleT env t s "[classical]"

hudTitleT :: Env -> String -> String -> String -> Picture
hudTitleT env t s tier = Pictures (say t 30 38 22 (col ink) : say tier (30 + textW t 22 + 14) 37 15 (col gold)
  : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])

-- 画像を (x, y) から幅 dw・高さ dh に広げて描く（f x y = 色。y は上から）
imgPic :: Float -> Float -> Float -> Float -> Int -> Int -> (Int -> Int -> (Word8, Word8, Word8)) -> Picture
imgPic x y dw dh iw ih f =
  if iw <= 0 || ih <= 0 then Blank
  else Translate (x + dw / 2) (y + dh / 2) (Scale (dw / i2f iw) (negate dh / i2f ih) (pixelImage iw ih 1 f))
-- ---- 整数の道具（Int は 64 ビットの正確な整数）
gcdN :: Int -> Int -> Int
gcdN a b = gcd a b

isqrt :: Int -> Int                           -- Math.floor(Math.sqrt(n))
isqrt n = if n <= 0 then 0 else let r = floor (sqrt (fromIntegral n :: Double)) in
  if (r + 1) * (r + 1) <= n then r + 1 else if r * r > n then r - 1 else r

divisorsOf :: Int -> [Int]                    -- 約数を小さい順に
divisorsOf n = let sm = [ k | k <- takeWhile (\k -> k * k <= n) [1 ..], n `mod` k == 0 ]
               in sort (sm ++ [ n `div` k | k <- sm, k * k /= n ])

isPrimeN :: Int -> Bool
isPrimeN n = n >= 2 && all (\k -> n `mod` k /= 0) (takeWhile (\k -> k * k <= n) [2 ..])

primesBelow :: Int -> [Int]
primesBelow n = filter isPrimeN [2 .. n - 1]

-- x² + y² = n となる整数の組 (x, y) を全部数える（符号と順番も区別）
r2Brute :: Int -> Int
r2Brute n = let m = isqrt n + 1 in length [ () | x <- [-m .. m], y <- [-m .. m], x * x + y * y == n ]

-- r2(0)…r2(N) をまとめて数える
r2Table :: Int -> U.Vector Int
r2Table nN = let m = isqrt nN in
  U.accum (+) (U.replicate (nN + 1) 0) [ (s, 1) | x <- [-m .. m], y <- [-m .. m], let s = x * x + y * y, s <= nN ]

-- ヤコビの公式：4 ×（4 で割って 1 余る約数の数 − 3 余る約数の数）
r2Jacobi :: Int -> Int
r2Jacobi n = let ds = divisorsOf n in 4 * (length (filter (\d -> d `mod` 4 == 1) ds) - length (filter (\d -> d `mod` 4 == 3) ds))

r4Jacobi :: Int -> Int                        -- 8 ×（4 で割れない約数の和）
r4Jacobi n = 8 * sum [ d | d <- divisorsOf n, d `mod` 4 /= 0 ]

vAt :: U.Vector Int -> Int -> Int             -- 配列の i 番目（なければ 0）
vAt v i = if i >= 0 && i < U.length v then U.unsafeIndex v i else 0
-- ---- 複素数の道具（Data.Complex の Double）
type C = Complex Double

re', im' :: C -> Double
re' = realPart
im' = imagPart

cAbs :: C -> Double
cAbs = magnitude

cArg :: C -> Double
cArg (a :+ b) = atan2 b a

cExpP :: C -> C
cExpP (a :+ b) = let e = exp a in (e * cos b) :+ (e * sin b)

cSqrtP :: C -> C                              -- 実部が 0 以上の方の平方根
cSqrtP z = let r = sqrt (cAbs z); t = cArg z / 2 in (r * cos t) :+ (r * sin t)

cPowR :: Double -> C -> C                     -- 正の実数 x の複素数乗 x^s
cPowR x (a :+ b) = let l = log x in cExpP ((a * l) :+ (b * l))

cDist :: C -> C -> Double
cDist a b = cAbs (a - b)

cStr :: C -> Int -> String
cStr (a :+ b) d = fmtN a d ++ (if b < -0.5 * 10 ^^ negate d then " − " else " + ") ++ fmtN (abs b) d ++ " i"
-- ---- テータ関数の値（級数を、項が 1e-17 より小さくなるまで足す）
-- ϑ(t) = Σ e^(−π n² t)（n は全部の整数）。t > 0。(値, 足した n の数)
thetaDirect :: Double -> (Double, Int)
thetaDirect t = go 1 1
  where
    go :: Double -> Int -> (Double, Int)
    go v n
      | n >= 5000 = (v, n)
      | otherwise = let e = exp (negate pi * i2d n * i2d n * t)
                        v' = v + 2 * e
                    in if e < 1e-17 then (v', n) else go v' (n + 1)

thetaFast :: Double -> Double                 -- 反転公式で、いつも速い側を使う
thetaFast t = if t >= 1 then fst (thetaDirect t) else fst (thetaDirect (1 / t)) / sqrt t

-- θ(τ) = Σ e^(πi n² τ)、τ = x + iy（y > 0）
thetaTau :: Double -> Double -> C
thetaTau x y = go 1 0 1
  where
    go :: Double -> Double -> Int -> C
    go re im n
      | n >= 400 = re :+ im
      | otherwise = let e = exp (negate pi * i2d n * i2d n * y) in
          if e < 1e-17 then re :+ im
          else let ph = pi * fmodD (i2d (n * n) * x) 2 in go (re + 2 * e * cos ph) (im + 2 * e * sin ph) (n + 1)

-- 偏角 → 色あい、v（0〜1）→ 明るさ。0〜255 の (r, g, b)
phaseRGB :: Double -> Double -> RGB
phaseRGB ang v =
  let h = fmodD (fmodD (ang / (2 * pi)) 1 + 1) 1 * 6
      k = floorI h
      f = h - i2d k
      s = 0.72
      p = v * (1 - s)
      q = v * (1 - s * f)
      u = v * (1 - s * (1 - f))
      (r, g, b) = case k of
        0 -> (v, u, p)
        1 -> (q, v, p)
        2 -> (p, v, u)
        3 -> (p, q, v)
        4 -> (u, p, v)
        _ -> (v, p, q)
  in (realToFrac (255 * r), realToFrac (255 * g), realToFrac (255 * b))
-- ---- 二次形式 ax² + bxy + cy²（判別式 D = b² − 4ac < 0）
type Form = (Int, Int, Int)

-- 簡約された原始的な形式を全部：−a < b ≤ a ≤ c、a = c なら b ≥ 0、gcd(a, b, c) = 1
reducedForms :: Int -> [Form]
reducedForms d
  | d >= 0 || (d `mod` 4 /= 0 && d `mod` 4 /= 1) = []
  | otherwise = [ (a, b, c) | a <- takeWhile (\a -> 3 * a * a <= negate d) [1 ..], b <- [negate a + 1 .. a]
                            , let num = b * b - d, num `mod` (4 * a) == 0
                            , let c = num `div` (4 * a), not (c < a || (a == c && b < 0)), gcd (gcd a b) c == 1 ]

-- r[n] = 形式 f が n を表す (x, y) の組の数（n = 0…N）。4a·Q = (2ax + by)² + |D|y² を使って範囲を決める
repCounts :: Form -> Int -> U.Vector Int
repCounts (a, b, c) nN =
  let dm = 4 * a * c - b * b
      ym = floorI (sqrt (i2d (4 * a * nN) / i2d dm)) + 1
  in U.accum (+) (U.replicate (nN + 1) 0)
       [ (v, 1) | y <- [negate ym .. ym], let xm = floorI ((sqrt (i2d (4 * a * nN)) + i2d (abs (b * y))) / i2d (2 * a)) + 1
                , x <- [negate xm .. xm], let v = a * x * x + b * x * y + c * y * y, v <= nN, v >= 0 ]

formStr :: Form -> String                     -- 画面用（x^2 + xy + 6y^2）
formStr (a, b, c) = (if a == 1 then "" else show a) ++ "x^2"
  ++ (if b /= 0 then (if b < 0 then " - " else " + ") ++ (if abs b == 1 then "" else show (abs b)) ++ "xy" else "")
  ++ " + " ++ (if c == 1 then "" else show c) ++ "y^2"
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
drawSelfTest env rs = say (selfTestLine rs) (envW env - 230) (envH env - 14) 14 (if all snd rs then col okc else col badc)
