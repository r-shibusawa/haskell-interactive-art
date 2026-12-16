-- ============================================
-- 11 和 = 積（ヤコビの三重積）─ 【古典】 Σ z^n·q^(n²) = Π (1 − q^(2m))·(1 + z·q^(2m−1))·(1 + q^(2m−1)/z)（左は全部の整数 n、右は m = 1, 2, 3, …）。
-- 左の和は、表の放物線の上（z^n と q^(n²) の交わるマス）にだけ 1 が並ぶ。右の積を m = 1 から M まで掛けた途中の式には、
-- 放物線の外にも数が残るが、M を増やすたびに q^(2M) まではぴったり合い、残りは右へ押し出されていく。
-- z = 1 を入れると θ(q) = Π(1 − q^(2m))(1 + q^(2m−1))²。積の形からは、分割数（シリーズ 41）や五角数の式も出る
-- 操作：↑ ↓ 掛ける因子の数 M　Z z = 1 を入れた行を表示　S 画面を保存（SVG）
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

qMax, zMax :: Int
qMax = 40                                     -- ★ 表の範囲：q^0…q^40
zMax = 6                                      -- ★ z^−6…z^6（z^7 は q^49 から先にしか出ないので、この窓で足りる）

-- 係数の表：grid !! (z + zMax) !! e = z^z·q^e の係数（正確な整数 Integer）
type Grid = [[Integer]]

data World = World
  { wM :: !Int                                -- 掛けた因子の数 M
  , wShowSum :: !Bool                         -- z = 1 の行を見せるか
  , wGrid :: Grid
  , wTest :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "93-11 Jacobi triple product" world0)
  { skBack  = col night
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \_ _ w -> pure w
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World 3 True (partialProduct 3) []   -- ★ 最初の M

-- 列を k だけ右へずらす（q^k を掛ける）
shiftQ :: Int -> [Integer] -> [Integer]
shiftQ k r = take (qMax + 1) (replicate k 0 ++ r)

-- m = 1…M の積を展開
partialProduct :: Int -> Grid
partialProduct mM = foldl' mulFactor start [1 .. mM]
  where
    start = [ [ if zi == zMax && e == 0 then 1 else 0 | e <- [0 .. qMax] ] | zi <- [0 .. 2 * zMax] ]
    mulFactor p m =
      let p1 = [ zipWith (-) r (shiftQ (2 * m) r) | r <- p ]               -- × (1 − q^(2m))
          e = 2 * m - 1
          times dz g = [ let src = zi - dz in if src < 0 || src > 2 * zMax then r else zipWith (+) r (shiftQ e (at' g src []))
                       | (zi, r) <- zip [0 ..] g ]                          -- × (1 + z^(±1)·q^(2m−1))
      in forceGrid (times (-1) (times 1 p1))
    forceGrid g = foldr (\r acc -> foldr seq () r `seq` acc) () g `seq` g

cell :: Grid -> Int -> Int -> Integer
cell g z e = at' (at' g (z + zMax) []) e 0

targetAt :: Int -> Int -> Integer             -- 左の和の係数：q の指数が n² のときだけ 1
targetAt z e = if e == z * z then 1 else 0

firstMismatch :: Grid -> Int
firstMismatch g = headOr (-1) [ e | e <- [0 .. qMax], any (\z -> cell g z e /= targetAt z e) [negate zMax .. zMax] ]

rowSums :: Grid -> [Integer]                  -- z = 1 を入れる = 列ごとに全部足す
rowSums g = [ sum [ cell g z e | z <- [negate zMax .. zMax] ] | e <- [0 .. qMax] ]

eulerProduct :: Int -> [Integer]              -- Π(1 − q^m)
eulerProduct nN = foldl' (\v m -> forceList (zipWith (-) v (take (nN + 1) (replicate m 0 ++ v)))) (1 : replicate nN 0) [1 .. nN]

partitionTable :: Int -> [Integer]            -- 1/Π(1 − q^m) の係数 = 分割数
partitionTable nN = foldl' (\p m -> forceList (let p' = zipWith (+) p (replicate m 0 ++ p') in take (nN + 1) p')) (1 : replicate nN 0) [1 .. nN]

draw :: Env -> World -> Picture
draw env w = view env (
  [ hudTitle env "Sum = product: Jacobi's triple product, one factor at a time" "Up/Down number of factors M   Z show the row with z = 1   S save (SVG)"
  , note ("M = " ++ show m ++ ": expanding prod_{m <= " ++ show m ++ "} (1 - q^(2m))(1 + z q^(2m-1))(1 + q^(2m-1)/z)") 30 118 ink 16
  , note (if fm < 0 then "OK up to q^" ++ show qMax ++ " it equals the sum  sum z^n q^(n^2)"
          else "agrees with the sum up to q^" ++ show (fm - 1) ++ ". From q^" ++ show fm ++ " on, extra numbers (red) remain") 30 142 (if fm < 0 then okc else rose) 15 ]
  ++ [ noteC ("q^" ++ show e) (x0 + i2f e * cw + cw / 2) (y0 - 12) dimc 14 | e <- [0, 5 .. qMax] ]
  ++ (if fm >= 0 then [ Color (colA 26 okc) (rectTL x0 y0 (i2f fm * cw) (13 * chh)), Color (col okc) (lineW 1.5 (x0 + i2f fm * cw, y0 - 4) (x0 + i2f fm * cw, y0 + 13 * chh + 4)) ] else [])
  ++ concat [ noteR (if z == 0 then "1" else if z == 1 then "z" else "z^" ++ showM z) (x0 - 10) (y + chh / 2 + 5) dimc 14
              : concat [ [ Color (if v == t then (if t == 1 then colA 220 gold else col panelc) else colA (min 230 (90 + 40 * fromIntegral (abs (v - t)))) rose) (rectTL (x + 1) (y + 1) (cw - 2) (chh - 2))
                         , Color (col (if t == 1 then gold else linec)) (frameTL (if t == 1 then 2 else 1) (x + 1) (y + 1) (cw - 2) (chh - 2)) ]
                         ++ [ noteC (showM v) (x + cw / 2) (y + chh / 2) (if v == t then night else ink) 14 | v /= 0 ]
                       | e <- [0 .. qMax], let v = cell g z e; t = targetAt z e; x = x0 + i2f e * cw ]
            | z <- [zMax, zMax - 1 .. negate zMax], let y = y0 + i2f (zMax - z) * chh ]
  ++ (if wShowSum w
        then noteR "z = 1" (x0 - 10) (yb + 21) aqua 14
             : concat [ [ boxTL panelc (if ok then aqua else rose) 1 (x0 + i2f e * cw + 1) yb (cw - 2) 30, noteC (showM v) (x0 + i2f e * cw + cw / 2) (yb + 15) (if ok then aqua else rose) 14 ]
                      | (e, v) <- zip [0 ..] (rowSums g), let ok = v == fromIntegral (vAt th e) ]
             ++ [ note "z = 1 (add each column) -> theta(q) = 1 + 2q + 2q^4 + 2q^9 + ... (aqua: equals the theta coefficient)" x0 (yb + 52) aqua 14 ]
        else [])
  ++ [ note "gold = the 1s on the parabola (z^n with q^(n^2)). red = extra numbers still in the product. Left of the green line: already equal" x0 (yb + 76) dimc 14
     , note "[classical] an infinite sum rewritten as an infinite product; the product shows where it vanishes" x0 (yb + 98) dimc 14
     , drawSelfTest env (wTest w) ])
  where
    m = wM w
    g = wGrid w
    x0 = 84
    cw = (envW env - x0 - 30) / i2f (qMax + 1)
    chh = 34
    y0 = 170
    yb = y0 + 13 * chh + 16
    fm = firstMismatch g
    th = thetaCoef qMax

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (SpecialKey KeyUp) Down _ _ -> pure (setM (min 21 (wM w + 1)))
  EventKey (SpecialKey KeyDown) Down _ _ -> pure (setM (max 0 (wM w - 1)))
  EventKey (Char c) Down _ _
    | c == 'z' || c == 'Z' -> pure w { wShowSum = not (wShowSum w) }
    | c == 's' || c == 'S' -> saveSvg "triple_product" env (draw env w) >> pure w
  _ -> pure w
  where setM k = w { wM = k, wGrid = partialProduct k }

-- ---------- やってみよう ----------
-- 1. ↓ で M = 0 にしてから、↑ で 1 つずつ増やそう。緑の線（合っている範囲）は、M が 1 増えるごとにいくつ右へ動く？
-- 2. M = 1 の式は (1 − q²)(1 + zq)(1 + q/z)。手で展開して、表の数（1, z·q, q/z, −q^3·z, …）と合うか確かめよう
-- 3. M = 20 で、q^40 まで全部合う。z^6 の行に 1 が出るのは q^36。積のどの因子から z を 6 個もらった？（1 + 3 + 5 + 7 + 9 + 11 = 36）
-- 4. z = 1 の行は θ の係数。z = −1 を入れると Σ (−1)^n q^(n²) = Π(1 − q^(2m))(1 − q^(2m−1))²。右辺は q の小さいところで何に見える？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let p = partialProduct 21
      bad = length [ () | z <- [-6 .. 6], e <- [0 .. 40], cell p z e /= targetAt z e ]
      okF = and [ firstMismatch (partialProduct mm) == 2 * mm + 1 | mm <- [0 .. 19] ]
      p1 = partialProduct 1
      rs = rowSums p
      th = thetaCoef 40
      eu = eulerProduct 100
      okE = and [ at' eu n 0 == headOr 0 [ if even k then 1 else -1 | k <- [-9 .. 9 :: Int], k * (3 * k - 1) `div` 2 == n ] | n <- [0 .. 100] ]
      pt = partitionTable 100
      conv = and [ sum [ at' eu i 0 * at' pt (n - i) 0 | i <- [0 .. n] ] == 0 | n <- [1 .. 100] ]
  in [ ("M = 21：積の係数 = 和の係数（q^0…q^40、z^−6…z^6 の 533 マス、整数として一致）", bad == 0 && cell p 6 36 == 1 && cell p (-5) 25 == 1)
     , ("M 個の因子まででは、q^(2M) まで合い、q^(2M+1) で初めてずれる（M = 0…19）。M = 20 で q^40 まで全部合う", okF && firstMismatch (partialProduct 20) == -1)
     , ("M = 1 の手計算：(1 − q²)(1 + zq)(1 + q/z) = 1 + (z + 1/z)q − (z + 1/z)q³ − q⁴"
       , cell p1 0 0 == 1 && cell p1 1 1 == 1 && cell p1 (-1) 1 == 1 && cell p1 0 2 == 0 && cell p1 1 3 == -1 && cell p1 (-1) 3 == -1 && cell p1 0 4 == -1)
     , ("z = 1 を入れると θ の係数：1, 2, 0, 0, 2, 0, …（q^40 まで）", and [ v == fromIntegral (vAt th e) | (e, v) <- zip [0 ..] rs ] && length rs == 41)
     , ("五角数の式：Π(1 − q^m) = Σ (−1)^k q^(k(3k−1)/2)（q^100 まで。三重積の特別な場合）", okE)
     , ("分割数：p(10) = 42、p(100) = 190569292、Π(1 − q^m) × Σ p(n)q^n = 1（q^100 まで）", at' pt 10 0 == 42 && at' pt 100 0 == 190569292 && conv) ]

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
-- ---- q の級数（係数の配列。a[n] が q^n の係数）
thetaCoef :: Int -> U.Vector Int              -- θ = 1 + 2q + 2q^4 + 2q^9 + …
thetaCoef nN = U.generate (nN + 1) (\n -> let r = isqrt n in if r * r == n then (if n == 0 then 1 else 2) else 0)

-- 掛け算（畳み込み）：c[n] = Σ a[i]·b[n − i]。q^N より先は捨てる
serMul :: U.Vector Int -> U.Vector Int -> Int -> U.Vector Int
serMul a b nN = let nz = [ (i, ai) | i <- [0 .. nN], let ai = vAt a i, ai /= 0 ]
                in U.generate (nN + 1) (\n -> foldl' (\s (i, ai) -> if i <= n then s + ai * vAt b (n - i) else s) 0 nz)

serPow :: U.Vector Int -> Int -> Int -> U.Vector Int
serPow a k nN = iterate (\c -> serMul c a nN) (U.generate (nN + 1) (\n -> if n == 0 then 1 else 0)) !! max 0 k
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
