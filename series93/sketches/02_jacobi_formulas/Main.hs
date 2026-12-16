-- ============================================
-- 02 ヤコビの公式 ─ 【古典】平方数の和の数は、約数を調べるだけで分かる（ヤコビ、1829 年・1834 年）。
-- r2(n) = 4 ×（4 で割って 1 余る約数の数 − 4 で割って 3 余る約数の数）
-- r4(n) = 8 ×（4 で割り切れない約数の和）
-- 左は 1 つずつ数えた数、右は約数から計算した数。まったく別の計算なのに、いつも一致する（テータ関数の恒等式から出る）
-- 操作：← → n を 1 ずつ　↑ ↓ 10 ずつ　S 画面を保存（SVG）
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
import Data.Array (Array, listArray, (!))

nMax :: Int
nMax = 500                                    -- ★ n の上限

data World = World { wN :: !Int, wTest :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "93-02 Jacobi's formulas" world0)
  { skBack  = col night
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \_ _ w -> pure w
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World 45 []                          -- ★ 最初の n

-- a² + b² + c² + d² = n の整数解を数える（a, b, c を全部試し、残りが平方数かを見る）
r4Count :: Int -> Int
r4Count n = let m = isqrt n in
  sum [ if d == 0 then 1 else 2 | a <- [-m .. m], b <- [-m .. m], c <- [-m .. m], let r = n - a * a - b * b - c * c, r >= 0
                                , let d = jsRound (sqrt (i2d r)), d * d == r ]

-- 一度数えた r4 は覚えておく（配列の中身は、はじめて使うときに計算される）
r4Memo :: Array Int Int
r4Memo = listArray (0, nMax) [ r4Count n | n <- [0 .. nMax] ]

r4Brute :: Int -> Int
r4Brute n = if n >= 0 && n <= nMax then r4Memo ! n else r4Count n

-- 約数のタイル。kind 2：余り 1 は水色・余り 3 は赤。kind 4：4 で割り切れないものは金。(絵, 次の行の y)
divTiles :: Int -> Float -> Float -> Float -> Int -> ([Picture], Float)
divTiles n x y wmax kind = go (divisorsOf n) x y []
  where
    go [] _ cy acc = (reverse acc, cy + 34)
    go (d : ds) cx0 cy0 acc =
      let wd = 16 + 10 * i2f (length (show d))
          (c, on) | kind == 2 = if d `mod` 4 == 1 then (aqua, True) else if d `mod` 4 == 3 then (rose, True) else (dimc, False)
                  | otherwise = if d `mod` 4 /= 0 then (gold, True) else (dimc, False)
          (cx, cy) = if cx0 + wd > x + wmax then (x, cy0 + 34) else (cx0, cy0)
          pic = Pictures [ if on then Color (colA 50 c) (rectTL cx cy wd 26) else Blank
                         , Color (col c) (frameTL (if on then 2 else 1) cx cy wd 26)
                         , noteC (show d) (cx + wd / 2) (cy + 13) (if on then ink else dimc) 14 ]
      in go ds (cx + wd + 8) cy (pic : acc)

draw :: Env -> World -> Picture
draw env w = view env (
  [ hudTitle env "Jacobi's formulas: sums of squares are decided by divisors" "Left/Right n by 1   Up/Down by 10   S save (SVG)"
  , note ("n = " ++ show n) 30 122 ink 30
  , panelBox 30 140 half 330
  , note ("two squares   x^2 + y^2 = " ++ show n) 50 172 ink 18
  , note ("counted one by one: r2 = " ++ show b2) 50 206 aqua 20
  , note ("aqua = 1 mod 4 (" ++ show d1 ++ ")   red = 3 mod 4 (" ++ show d3 ++ ")   gray = even") 50 240 dimc 14 ]
  ++ tilesL
  ++ [ note ("4 x (" ++ show d1 ++ " - " ++ show d3 ++ ") = " ++ show (4 * (d1 - d3))) 50 yL gold 22
     , note (if b2 == 4 * (d1 - d3) then "OK" else "x") 330 yL okc 20
     , note "Jacobi (1829)" 50 452 dimc 14
     , panelBox rx 140 half 330
     , note ("four squares   a^2 + b^2 + c^2 + d^2 = " ++ show n) (rx + 20) 172 ink 18
     , note ("counted one by one: r4 = " ++ show b4) (rx + 20) 206 aqua 20
     , note "gold = not divisible by 4   gray = multiple of 4 (skipped)" (rx + 20) 240 dimc 14 ]
  ++ tilesR
  ++ [ note sumTxt (rx + 20) yR gold szR
     , note (if b4 == 8 * s4 then "OK" else "x") okX okY okc 20
     , note "Jacobi (1834). Never 0: every n is a sum of 4 squares" (rx + 20) 452 dimc 14 ]
  ++ [ note s 30 (ty + 20 + 30 * i2f r) (if r == 0 then ink else if odd r then aqua else gold) 14
     | (r, s) <- zip [0 :: Int ..] ["n", "r2 (count)", "4 x (d1 - d3)", "r4 (count)", "8 x sum(d, 4 !| d)"] ]
  ++ concat [ (if m == n then [Color (colA 40 gold) (rectTL (x - cw / 2) ty cw 160)] else [])
              ++ [ noteC (show v) x (ty + 16 + 30 * i2f r) (if r == 0 then ink else if odd r then aqua else gold) 14
                 | (r, v) <- zip [0 :: Int ..] [m, r2Brute m, r2Jacobi m, r4Brute m, r4Jacobi m] ]
            | k <- [0 .. 15], let m = n0 + k; x = 220 + i2f k * cw + cw / 2 ]
  ++ [ note "[classical] Both come from identities that rewrite theta^2, theta^4 as divisor-sum series (same as 01)" 30 (ty + 200) dimc 14
     , drawSelfTest env (wTest w) ])
  where
    n = wN w
    ds = divisorsOf n
    d1 = length (filter (\d -> d `mod` 4 == 1) ds)
    d3 = length (filter (\d -> d `mod` 4 == 3) ds)
    terms = filter (\d -> d `mod` 4 /= 0) ds
    s4 = sum terms
    b2 = r2Brute n
    b4 = r4Brute n
    half = (envW env - 90) / 2
    rx = 60 + half
    (tilesL, ybL) = divTiles n 50 252 (half - 40) 2
    (tilesR, ybR) = divTiles n (rx + 20) 252 (half - 40) 4
    yL = max (ybL + 30) 400
    yR = max (ybR + 30) 400
    sumTxt = "8 x (" ++ (if length terms <= 8 then joinWith " + " (map show terms) else joinWith " + " (map show (take 6 terms)) ++ " + ...") ++ ") = " ++ show (8 * s4)
    szR = if length terms > 3 then 17 else 22
    endR = rx + 20 + textW sumTxt szR
    (okX, okY) = if endR + 12 < rx + half - 90 then (rx + half - 90, yR) else (rx + 20, yR + 28)
    ty = 510
    n0 = max 1 (min (nMax - 15) (n - 7))
    cw = (envW env - 60 - 190) / 16

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (SpecialKey KeyRight) Down _ _ -> pure (setN (wN w + 1))
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure (setN (wN w - 1))
  EventKey (SpecialKey KeyUp) Down _ _ -> pure (setN (wN w + 10))
  EventKey (SpecialKey KeyDown) Down _ _ -> pure (setN (wN w - 10))
  EventKey (Char c) Down _ _ | c == 's' || c == 'S' -> saveSvg "jacobi_formulas" env (draw env w) >> pure w
  _ -> pure w
  where setN k = w { wN = clampI k 1 nMax }

-- ---------- やってみよう ----------
-- 1. n = 45 = 3²·5：約数 1, 3, 5, 9, 15, 45 のうち 4 で割って 1 余るのは 1, 5, 9, 45、3 余るのは 3, 15。4 × (4 − 2) = 8
-- 2. n が 4 で割って 3 余る素数（3, 7, 11, 19, …）のとき、r2 = 4 × (1 − 1) = 0。4 で割って 1 余る素数（5, 13, 17, …）なら 4 × 2 = 8
-- 3. n = 素数 p のとき r4(p) = 8(p + 1)。n を 2 倍、4 倍、8 倍にすると r4 はどうなる？（4 の倍数の約数は足さない）
-- 4. r2(n) が 0 でないのに r2(3n) = 0 になることがある。約数の言葉で説明しよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let tab = r2Table 500
      th = thetaCoef 500
      t2 = serMul th th 500
      bad = length [ () | n <- [1 .. 500], let j = r2Jacobi n, r2Brute n /= j || vAt tab n /= j || vAt t2 n /= j ]
      t4 = serPow (thetaCoef 200) 4 200
      bad4 = length [ () | n <- [1 .. 200], let j = r4Jacobi n, r4Brute n /= j || vAt t4 n /= j ]
      okP = and [ not (p `mod` 4 == 1 && r2Brute p /= 8) && not (p `mod` 4 == 3 && r2Brute p /= 0) && not (p > 2 && p <= 200 && r4Brute p /= 8 * (p + 1))
                | p <- primesBelow 500 ]
      okM = and [ r2Brute (m * n) * 4 == r2Brute m * r2Brute n | m <- [1 .. 30], n <- takeWhile (\n -> m * n <= 500) [1 ..], gcdN m n == 1 ]
  in [ ("r2(n)：1 つずつ数えた数 = θ² の係数 = 4 × (d1 − d3)（n = 1…500）", bad == 0)
     , ("r4(n)：1 つずつ数えた数 = θ⁴ の係数 = 8 × (4 で割れない約数の和)（n = 1…200）", bad4 == 0)
     , ("素数 p：p を 4 で割って 1 余れば r2 = 8、3 余れば r2 = 0。奇数の素数なら r4 = 8(p + 1)", okP)
     , ("約数：45 → 1, 3, 5, 9, 15, 45。r2(45) = 8、r4(45) = 8 × 78 = 624", divisorsOf 45 == [1, 3, 5, 9, 15, 45] && r2Brute 45 == 8 && r4Brute 45 == 624)
     , ("r2(n) / 4 は掛け算の規則をみたす：m と n が互いに素なら r2(mn)/4 = r2(m)/4 × r2(n)/4（mn ≤ 500）", okM) ]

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
