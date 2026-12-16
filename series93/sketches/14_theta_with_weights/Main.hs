-- ============================================
-- 14 重みをつけたテータ ─ 【古典】円 a² + b² = n の上の格子点を「数える」（01 の θ²）かわりに、点ごとに重み (a + bi)^k をつけて足す：
-- c_k(n) = Σ (a + bi)^k（a² + b² = n となる整数の組すべて）。これを係数にした級数 Σ c_k(n)·q^n が「重みつきのテータ級数」。
-- k が 4 の倍数でないとき、和はいつも 0（点を 90° 回すと重みに i^k が掛かり、打ち消し合う）。k が 4 の倍数のときは生き残り、
-- c_k(n)/4 は掛け算の規則をみたす：m と n が互いに素なら c(mn)/4 = c(m)/4 × c(n)/4。k = 0 なら r2(n)/4（02）。
-- 格子点の和から、掛け算の規則をもつ新しい数列が作られる。次回（シリーズ 94）で扱うテータリフトの、いちばん小さい例として、もう一度出てくる
-- 操作：← → n を変える　↑ ↓ 重みの指数 k　S 画面を保存（SVG）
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
nMax = 400                                    -- ★ n の上限

data World = World { wN, wK :: !Int, wTest :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "93-14 Theta with weights" world0)
  { skBack  = col night
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \_ _ w -> pure w
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World 65 4 []                        -- ★ 最初の n と k

-- (a + bi)^k を正確な整数（Integer）で：(実部, 虚部)
gaussPow :: Int -> Int -> Int -> (Integer, Integer)
gaussPow a b k = iterate (\(re, im) -> (re * x - im * y, re * y + im * x)) (1, 0) !! max 0 k
  where x = fromIntegral a
        y = fromIntegral b

circlePts :: Int -> [(Int, Int)]
circlePts n = let m = isqrt n in [ (a, b) | a <- [-m .. m], b <- [-m .. m], a * a + b * b == n ]

weightSum :: Int -> Int -> (Integer, Integer) -- c_k(n)
weightSum n k = foldl' (\(r, i) (a, b) -> let (gr, gi) = gaussPow a b k in (r + gr, i + gi)) (0, 0) (circlePts n)

coprimeParts :: Int -> [Int]                  -- n を素数のべきに分ける：60 → [4, 3, 5]
coprimeParts n0 = go 2 n0
  where go p m | p * p > m = [ m | m > 1 ]
               | m `mod` p == 0 = let (q, m') = strip p 1 m in q : go (p + 1) m'
               | otherwise = go (p + 1) m
        strip p q m = if m `mod` p == 0 then strip p (q * p) (m `div` p) else (q, m)

-- 表のマスに入る短い書き方（7 文字をこえる数は 2.6e9 のように）
shortNum :: Integer -> String
shortNum v = let s = showM v in if length s <= 7 then s else
  let a = abs v; e = length (show a) - 1; m = fromIntegral a / 10 ^^ e :: Double in (if v < 0 then "-" else "") ++ toFixed m 1 ++ "e" ++ show e

draw :: Env -> World -> Picture
draw env w = view env (
  [ hudTitle env "Theta with weights: add (a + bi)^k over the points on a circle" "Left/Right change n   Up/Down exponent k   S save (SVG)"
  , note ("n = " ++ show n ++ "    k = " ++ show k) 30 122 ink 24
  , Color (col linec) (Line [(cx - 215, cy), (cx + 215, cy)]), Color (col linec) (Line [(cx, cy - 200), (cx, cy + 200)])
  , Color (col gold) (ringAt cx cy (2 * r * u) 1.5) ]
  ++ concat [ let ang = i2d k * atan2 (i2d b) (i2d a); c = phaseRGB ang 1; x = cx + i2f a * u; y = cy - i2f b * u in
                [ Color (col c) (lineW 2.5 (x, y) (x + 24 * f2 (cos ang), y - 24 * f2 (sin ang))), Color (col c) (circleAt x y 9) ]
            | (a, b) <- pts ]
  ++ [ noteC "no lattice points on this circle" cx (cy - 20) rose 14 | null pts ]
  ++ [ note "short line at (a, b): direction of (a + bi)^k (angle x k)" 30 566 dimc 14
     , note "chain the weights (each made length 1)" 30 610 ink 14 ]
  ++ [ Color (col c) (lineW 3 p0 p1) | (c, p0, p1) <- chain ]
  ++ [ Color (col ink) (circleAt ox oy 8), Color (col gold) (uncurry circleAt endP 10)
     , note (if dist endP (ox, oy) < 0.5 then (if null pts then "" else "-> back to the start (the sum is 0)") else "-> does not return (the sum survives)") 30 632 gold 14
     , panelBox px 104 pw 236
     , note ("c_" ++ show k ++ "(" ++ show n ++ ") = sum (a+bi)^" ++ show k ++ " over " ++ show (length pts) ++ " points = " ++ showM (fst c) ++ (if snd c /= 0 then " + " ++ showM (snd c) ++ " i" else "")) (px + 20) 138 aqua 15 ]
  ++ (if k `mod` 4 /= 0
        then [ note "k is not a multiple of 4, so it is 0 for every n" (px + 20) 172 rose 16
             , note "Turning (a, b) by 90 deg to (-b, a) multiplies the weight by i^k." (px + 20) 200 dimc 14
             , note "The four add up to (1 + i^k + i^(2k) + i^(3k)) x ... = 0" (px + 20) 220 dimc 14 ]
        else let parts = coprimeParts n
                 vals = [ fst (weightSum q k) `div` 4 | q <- parts ]
                 prod = product vals
             in [ note ("c(n)/4 = " ++ showM (fst c `div` 4)) (px + 20) 172 gold 20
                , note ("n = " ++ joinWith " x " (map show parts) ++ "  (coprime prime powers)") (px + 20) 206 ink 15
                , note (joinWith "   " [ "c(" ++ show q ++ ")/4 = " ++ showM v | (q, v) <- zip parts vals ]) (px + 20) 234 dimc 14
                , note ("product " ++ showM prod ++ (if prod == fst c `div` 4 then "  OK equals c(n)/4" else "  x")) (px + 20) 264 okc 16 ])
  ++ [ note "[classical] k = 0 gives r2(n)/4 as in 02" (px + 20) 322 dimc 14
     , note ("c(n)/4, n = 1..40 (k = " ++ show k ++ "): 0 at primes 3 mod 4, p^k at p^2") px (ty - 12) ink 14 ]
  ++ concat [ let x = px + i2f ((m - 1) `mod` cols) * cw
                  y = ty + i2f ((m - 1) `div` cols) * 62
                  v = weightSum m k
                  q = if k `mod` 4 == 0 then fst v `div` 4 else fst v
              in [ boxTL panelc (if m == n then gold else linec) (if m == n then 2 else 1) (x + 2) y (cw - 4) 54
                 , note (show m) (x + 6) (y + 16) dimc 14
                 , noteC (shortNum q) (x + cw / 2) (y + 38) (if q == 0 then dimc else if q > 0 then aqua else rose) 14 ]
            | m <- [1 .. 40] ]
  ++ [ note "size: |c(p)/4| <= 2 p^(k/2) for primes p: it has the form p^(k/2) 2cos(k angle)" px (ty + 4 * 62 + 22) dimc 14
     , drawSelfTest env (wTest w) ])
  where
    n = wN w
    k = wK w
    pts = circlePts n
    cx = 300
    cy = 330
    r = sqrt (i2f n)
    u = 170 / r
    c = weightSum n k
    ox = 220
    oy = 680
    scl = 100 / sqrt (max 4 (i2f (length pts)))
    sorted = sortBy (comparing (\(a, b) -> atan2 (i2d b) (i2d a))) pts
    chain = go (ox, oy) sorted
      where go _ [] = []
            go p@(x0, y0) ((a, b) : rest) = let ang = i2d k * atan2 (i2d b) (i2d a); q = (x0 + scl * f2 (cos ang), y0 - scl * f2 (sin ang)) in (phaseRGB ang 1, p, q) : go q rest
    endP = case chain of
      [] -> (ox, oy)
      _ -> let (_, _, q) = last chain in q
    dist (x1, y1) (x2, y2) = sqrt ((x1 - x2) ^ (2 :: Int) + (y1 - y2) ^ (2 :: Int))
    px = 640
    pw = envW env - px - 30
    ty = 380
    cols = 10 :: Int
    cw = pw / i2f cols

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (SpecialKey KeyRight) Down _ _ -> pure w { wN = min nMax (wN w + 1) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure w { wN = max 1 (wN w - 1) }
  EventKey (SpecialKey KeyUp) Down _ _ -> pure w { wK = min 12 (wK w + 1) }
  EventKey (SpecialKey KeyDown) Down _ _ -> pure w { wK = max 0 (wK w - 1) }
  EventKey (Char c) Down _ _ | c == 's' || c == 'S' -> saveSvg "theta_with_weights" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. k = 1, 2, 3 では、つないだ重みが必ず出発点に戻る。k = 4 で初めて戻らなくなる。n = 5 の 8 個の点で、(a + bi)^4 を手で計算してみよう（(2 + i)^4 = −7 + 24i）
-- 2. k = 4、n = 65 = 5 × 13：c(5)/4 = −14、c(13)/4 = −238、掛けると 3332 = c(65)/4。n = 25 = 5 × 5 では c(5)/4 の 2 乗にならない（互いに素でないから）
-- 3. 表で 0 になる n を読もう。3, 6, 7, 11, 12, … は 00 で「円の上に点がない」n。それ以外に 0 になる n はある？
-- 4. k = 0 にすると c(n)/4 = r2(n)/4 で、02 の「4 で割って 1 余る約数の数 − 3 余る約数の数」。k を上げると、同じ点から別の数列が次々に作れる

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let zs = [ weightSum n k | n <- [1 .. 400], k <- [1, 2, 3, 5, 6, 7, 9, 10, 11] ]
      mult k = let cs = (0, 0) : [ weightSum n k | n <- [1 .. 400] ]
                   cAt i = fst (at' cs i (0, 0))
                   prs = [ (m, n) | m <- [2 .. 200], n <- takeWhile (\n -> m * n <= 400) [2 ..], gcdN m n == 1 ]
                   okM = and [ cAt (m * n) * 4 == cAt m * cAt n | (m, n) <- prs ]
               in ("k = " ++ show k ++ "：c(n) は実数で 4 の倍数、互いに素な m, n で c(mn)/4 = c(m)/4 × c(n)/4（mn ≤ 400 の " ++ show (length prs) ++ " 組）"
                  , okM && length prs > 900 && all (\(re, im) -> im == 0 && re `mod` 4 == 0) cs && cAt 1 == 4)
      c4 n = fst (weightSum n 4) `div` 4
      okP = and [ not (p `mod` 4 == 3 && (c4 p /= 0 || (p * p <= 400 && c4 (p * p) /= fromIntegral p ^ (4 :: Int))))
                  && not (p `mod` 4 == 1 && p * p <= 400 && c4 (p * p) /= c4 p * c4 p - fromIntegral p ^ (4 :: Int))
                  && not (p `mod` 4 == 1 && c4 p * c4 p > 4 * fromIntegral p ^ (4 :: Int))
                | p <- primesBelow 400 ]
      t = r2Table 400
      ok0 = and [ fst (weightSum n 0) == fromIntegral (vAt t n) | n <- [1 .. 400] ]
  in [ ("k が 4 の倍数でないとき、どの円でも Σ (a + bi)^k = 0（n = 1…400、k = 1, 2, 3, 5, 6, 7, 9, 10, 11。ガウス整数の正確な計算）", all (== (0, 0)) zs && length zs == 3600) ]
     ++ map mult [4, 8, 12]
     ++ [ ("k = 4 の手計算：c(1)/4 = 1、c(2)/4 = −4、c(5)/4 = −14、c(13)/4 = −238、c(65)/4 = 3332", c4 1 == 1 && c4 2 == -4 && c4 5 == -14 && c4 13 == -238 && c4 65 == 3332)
        , ("素数 p < 400（k = 4）：p ≡ 3 なら c(p)/4 = 0 で c(p²)/4 = p⁴。p ≡ 1 (mod 4) なら c(p²)/4 = (c(p)/4)² − p⁴、|c(p)/4| ≤ 2p²", okP)
        , ("k = 0 は数えるだけ：c_0(n) = r2(n)（n = 1…400）。(2 + i)^4 = −7 + 24i", ok0 && gaussPow 2 1 4 == (-7, 24)) ]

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
