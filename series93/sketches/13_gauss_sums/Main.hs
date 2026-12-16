-- ============================================
-- 13 ガウス和 ─ 【古典】長さ 1 の矢印 e^(2πi·a·n²/N) を n = 0, 1, …, N − 1 の順につないでいく。向きは n² で決まるので、道は渦を巻いてさまよう。
-- それなのに終点は決まっている：a = 1、N が奇数なら、N ≡ 1 (mod 4) のとき √N（実軸の上）、N ≡ 3 (mod 4) のとき i·√N（虚軸の上）。長さはちょうど √N。
-- これは有限の世界の「テータの反転」：N 項の和が、分母と分子を入れかえた短い和に等しい（下の式。a = 1 なら右辺はたった 2 項）。
-- 操作：← → N を変える（奇数）　↑ ↓ 掛ける数 a　スペース（ほかのキーでも）もう一度描く　S 画面を保存（SVG）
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

nMax :: Int
nMax = 199

data World = World
  { wN, wA :: !Int                            -- N（奇数）と a
  , wStep :: !Float                           -- 描いた矢印の数（少しずつ増える）
  , wTest :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "93-13 Gauss sums" world0)
  { skBack  = col night
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \_ _ w -> pure w { wStep = min (i2f (wN w)) (wStep w + max 0.25 (i2f (wN w) / 150)) }
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World 29 1 0 []                      -- ★ 最初の N（奇数）と a

-- 部分和の列。n² と a·n² は N で割った余り（正確な整数）にしてから角度にする
gaussPath :: Int -> Int -> [C]
gaussPath nN a = scanl (\z n -> let r = (a * ((n * n) `mod` nN)) `mod` nN; ang = 2 * pi * i2d r / i2d nN in (re' z + cos ang) :+ (im' z + sin ang)) 0 [0 .. nN - 1]

gaussSum :: Int -> Int -> C
gaussSum nN a = lastOr 0 (gaussPath nN a)

-- 反転した側：(e^(πi/4) / √(2q)) · Σ_{n < 2q} e^(−πi n² p / (2q))
shortSide :: Int -> Int -> C
shortSide p q =
  let s = foldl' (\acc n -> let r = (p * ((n * n) `mod` (4 * q))) `mod` (4 * q) in acc + cExpP (0 :+ (-2 * pi * i2d r / i2d (4 * q)))) 0 [0 .. 2 * q - 1]
      s' = s * cExpP (0 :+ (pi / 4))
  in (re' s' / sqrt (i2d (2 * q))) :+ (im' s' / sqrt (i2d (2 * q)))

longSide :: Int -> Int -> C                   -- (1/√p) · Σ_{n < p} e^(2πi n² q / p)
longSide p q = let g = gaussSum p (q `mod` p) in (re' g / sqrt (i2d p)) :+ (im' g / sqrt (i2d p))

-- a² − b² ≡ d (mod p) となる (a, b) の数を d ごとに数える（|和|² をきっちり出すため）
diffCounts :: Int -> U.Vector Int
diffCounts p = U.accum (+) (U.replicate p 0) [ ((a * a - b * b) `mod` p, 1) | a <- [0 .. p - 1], b <- [0 .. p - 1] ]

nextA :: Int -> Int -> Int -> Int
nextA nN a0 dir = go (0 :: Int) a0
  where go k a | k >= nN = 1
               | otherwise = let a1 = a + dir; a2 = if a1 < 1 then nN - 1 else if a1 > nN - 1 then 1 else a1 in
                   if gcdN a2 nN == 1 then a2 else go (k + 1) a2

draw :: Env -> World -> Picture
draw env w = view env (
  [ hudTitle env "Gauss sums: chain arrows turning by n^2, end at distance exactly sqrt N"
      "Left/Right change N (odd)   Up/Down multiplier a   Space draw again   S save (SVG)"
  , Color (col linec) (Line [(cx - 280, cy), (cx + 280, cy)]), Color (col linec) (Line [(cx, cy - 280), (cx, cy + 280)])
  , Color (colA 130 gold) (ringAt cx cy (2 * sqrt (i2f n) * u) 1.5)
  , note ("circle of radius sqrt" ++ show n ++ " = " ++ fmtN (sqrt (i2d n)) 3) (cx - 280) (cy + 300) gold 14 ]
  ++ [ Color (colA 220 (phaseRGB (2 * pi * i2d i / i2d n) 1)) (lineW (if n > 80 then 1.5 else 2.5) (sc p0) (sc p1))
     | (i, p0, p1) <- take k (zip3 [0 :: Int ..] pts (drop 1 pts)) ]
  ++ [ Color (col ink) (circleAt cx cy 7), Color (col (if k == n then gold else aqua)) (uncurry circleAt (sc end) 12) ]
  ++ [ note ("end " ++ cStr end 4) (min (fst (sc end) + 12) 470) (snd (sc end) + (if im' end > 1 then -14 else 28)) gold 15 | k == n ]
  ++ [ note ("arrows " ++ show k ++ " / " ++ show n) (cx - 280) (cy - 262) dimc 14
     , panelBox px 104 pw 250
     , note ("N = " ++ show n ++ " (" ++ show (n `mod` 4) ++ " mod 4" ++ (if isPrimeN n then ", prime" else "") ++ ")   a = " ++ show a) (px + 20) 138 ink 19
     , note "G = sum e^(2 pi i a n^2 / N), n = 0 ... N - 1" (px + 20) 166 dimc 14
     , note ("G = " ++ cStr g 6) (px + 20) 192 aqua 17
     , note ("|G|^2 = " ++ fmtN (re' g * re' g + im' g * im' g) 8 ++ "  (= N = " ++ show n ++ ")") (px + 20) 218 gold 17
     , note ("value for a = 1: " ++ (if n `mod` 4 == 1 then "sqrt N" else "i sqrt N") ++ " = " ++ cStr want 6) (px + 20) 244 ink 14
     , note ("x (a/N) = " ++ (if js > 0 then "+1" else "-1") ++ " (Jacobi symbol): " ++ cStr wantA 4) (px + 20) 268 dimc 14
     , note ("difference " ++ fmtE (cDist g wantA) 1) (px + 20) 292 okc 14
     , note "[classical] for odd N it always stops on an axis" (px + 20) 330 dimc 14
     , panelBox px 380 pw 300
     , note "finite \"inversion\" (p = N, q = a)" (px + 20) 412 ink 16
     , note ("long sum (" ++ show n ++ " terms)") (px + 20) 440 aqua 14
     , note "(1/sqrt p) sum_{n<p} e^(2 pi i n^2 q / p)" (px + 20) 462 dimc 14
     , note ("= " ++ cStr ls 9) (px + 20) 486 aqua 17
     , note ("short sum (" ++ show (2 * a) ++ " terms)") (px + 20) 516 rose 14
     , note "(e^(pi i/4) / sqrt(2q)) sum_{n<2q} e^(-pi i n^2 p / (2q))" (px + 20) 538 dimc 14
     , note ("= " ++ cStr ss 9) (px + 20) 562 rose 17
     , note ("difference " ++ fmtE (cDist ls ss) 1) (px + 20) 590 okc 15
     , note "Same shape as theta(1/t) = sqrt(t) theta(t) in 06:" (px + 20) 620 dimc 14
     , note "p/q and q/p swap; a sqrt factor and e^(pi i/4) appear." (px + 20) 640 dimc 14
     , note "a = 1: right side = (e^(pi i/4)/sqrt 2)(1 + (-i)^N)" (px + 20) 660 dimc 14
     , drawSelfTest env (wTest w) ])
  where
    n = wN w
    a = wA w
    pts = gaussPath n a
    cx = 340
    cy = 420
    ext = maximum (sqrt (i2d n) : concat [ [abs (re' z), abs (im' z)] | z <- pts ])
    u = f2 (250 / (ext * 1.08))
    sc z = (cx + f2 (re' z) * u, cy - f2 (im' z) * u)
    k = min n (floor (wStep w))
    end = at' pts k 0
    px = 680
    pw = envW env - px - 30
    g = at' pts n 0
    want = if n `mod` 4 == 1 then sqrt (i2d n) :+ 0 else 0 :+ sqrt (i2d n)
    js = jacobiSym a n
    wantA = (i2d js * re' want) :+ (i2d js * im' want)
    ls = longSide n a
    ss = shortSide n a

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (Char c) Down _ _ | c == 's' || c == 'S' -> saveSvg "gauss_sums" env (draw env w) >> pure w
  EventKey (SpecialKey KeyRight) Down _ _ -> pure (fixA w { wN = min nMax (wN w + 2) })
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure (fixA w { wN = max 3 (wN w - 2) })
  EventKey (SpecialKey KeyUp) Down _ _ -> pure (fixA w { wA = nextA (wN w) (wA w) 1 })
  EventKey (SpecialKey KeyDown) Down _ _ -> pure (fixA w { wA = nextA (wN w) (wA w) (-1) })
  EventKey (Char _) Down _ _ -> pure (fixA w)
  EventKey (SpecialKey _) Down _ _ -> pure (fixA w)
  _ -> pure w
  where fixA v = v { wA = if wA v >= wN v || gcdN (wA v) (wN v) /= 1 then 1 else wA v, wStep = 0 }

-- ---------- やってみよう ----------
-- 1. N = 29（4 で割って 1 余る）は実軸の上、→ で N = 31（3 余る）にすると虚軸の上に止まる。N = 33, 35（素数でない奇数）でも同じ？
-- 2. 道のまん中あたりで、矢印がまっすぐ並ぶところと、小さく巻くところがある。n が N/2 に近いとき、となりの矢印との角度の差はどうなる？
-- 3. ↑ で a = 2, 3, … にしよう。終点は +√N と −√N（または ±i√N）のどちらかにしか行かない。どちらになるかが (a / N)
-- 4. 右下の「短い和」は 2a 項しかない。a = 1 のとき、手で (1 + (−i)^N)·e^(πi/4)/√2 を計算してみよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let odds = [3, 5 .. 199]
      res = [ (cDist g want, jsRound m2 == nN && abs (m2 - i2d nN) <= 1e-9)
            | nN <- odds, let g = gaussSum nN 1; want = if nN `mod` 4 == 1 then sqrt (i2d nN) :+ 0 else 0 :+ sqrt (i2d nN); m2 = re' g * re' g + im' g * im' g ]
      wmax = maximum (0 : map fst res)
      ps = filter (> 2) (primesBelow 200)
      okC = and [ c U.! 0 == 2 * p - 1 && U.all (== p - 1) (U.drop 1 c) | p <- ps, let c = diffCounts p ]
      w2 = maximum (0 : [ cDist (longSide p q) (shortSide p q) | p <- [1 .. 12], q <- [1 .. 12] ])
      prs = [ (nN, a) | nN <- [3, 5 .. 79], a <- [1 .. nN - 1], gcdN a nN == 1 ]
      w3 = maximum (0 : [ let g = gaussSum nN a; g1 = gaussSum nN 1; j = i2d (jacobiSym a nN) in cDist g ((j * re' g1) :+ (j * im' g1)) | (nN, a) <- prs ])
      okJ = and [ (jacobiSym a p == 1) == any (\x -> (x * x) `mod` p == a) [1 .. p - 1] | p <- primesBelow 60, p > 2, a <- [1 .. p - 1] ]
      gp = gaussPath 29 1
  in [ ("奇数 N = 3…199（" ++ show (length odds) ++ " 個、素数でなくてもよい）：Σ e^(2πi n²/N) = √N（N ≡ 1）か i√N（N ≡ 3 mod 4）。差 < 1e-9", wmax < 1e-9 && length odds == 99)
     , ("|G|² を四捨五入すると、ちょうど N（99 個すべて）", all snd res)
     , ("素数 p（" ++ show (length ps) ++ " 個）：a² − b² ≡ d となる組の数は d = 0 で 2p − 1、ほかは p − 1 → |G|² = (2p − 1) − (p − 1) = p（整数の数え上げ）", okC && length ps == 45)
     , ("反転の式：(1/√p)·Σ_{n<p} e^(2πi n² q/p) = (e^(πi/4)/√(2q))·Σ_{n<2q} e^(−πi n² p/(2q))（p, q = 1…12 の 144 組、差 < 1e-9）", w2 < 1e-9)
     , ("奇数 N < 80：N と互いに素な a を掛けたガウス和 = (a / N) × もとのガウス和（" ++ show (length prs) ++ " 組、差 < 1e-9）", w3 < 1e-9 && length prs > 1000)
     , ("(a / p) = +1 ⇔ a が p を法として平方数（総当たり、p < 60）", okJ)
     , ("道は長さ 1 の矢印 N 本：gaussPath(29, 1) は 30 点で、となりどうしの距離はどれも 1", length gp == 30 && and (zipWith (\p q -> near (cDist p q) 1 1e-12) (drop 1 gp) gp)) ]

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
-- ---- クロネッカー記号 (D / n)（n ≥ 1）。奇数の部分はヤコビ記号、2 の部分は D を 8 で割った余りで決める
jacobiSym :: Int -> Int -> Int                -- n は正の奇数
jacobiSym a0 n0 = go (a0 `mod` n0) n0 1
  where
    go a n s
      | a == 0 = if n == 1 then s else 0
      | otherwise =
          let (a1, s1) = strip a s
              s2 = if n `mod` 4 == 3 && a1 `mod` 4 == 3 then negate s1 else s1
          in go (n `mod` a1) a1 s2
      where strip b t = if even b then strip (b `div` 2) (if n `mod` 8 == 3 || n `mod` 8 == 5 then negate t else t) else (b, t)

kronecker :: Int -> Int -> Int
kronecker d n0 = go n0 1
  where
    go n s
      | even n && n > 0 = let r = d `mod` 8 in if even r then 0 else go (n `div` 2) (if r == 3 || r == 5 then negate s else s)
      | otherwise = s * jacobiSym d n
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
