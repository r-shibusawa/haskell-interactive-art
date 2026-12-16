-- ============================================
-- 00 2 つの平方数の和 ─ 【古典】 r2(n) = 「x² + y² = n となる整数の組 (x, y) の数」（符号と順番も区別して数える）。
-- これは、半径 √n の円の上にちょうど乗っている格子点（座標が整数の点）の数。n によって 0 個だったり 12 個だったりする。
-- 円の中（周も含む）の格子点の総数は 1 + r2(1) + … + r2(n) で、ほぼ円の面積 πn（ずれの大きさを調べるのが「ガウスの円問題」）
-- 操作：← → n を 1 ずつ　↑ ↓ 10 ずつ　下のグラフをクリック その n へ　S 画面を保存（SVG）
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

data World = World
  { wN :: !Int                                -- いまの n
  , wTab :: !(U.Vector Int)                   -- r2(0)…r2(nMax)
  , wCum :: !(U.Vector Int)                   -- 円の中の格子点の数（r2(0) = 1 を含む）
  , wTest :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "93-00 Sums of two squares" world0)
  { skBack  = col night
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \_ _ w -> pure w
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = let t = r2Table nMax in World 25 t (cumCounts t) []   -- ★ 最初の n は 25

-- c[n] = r2(0) + … + r2(n) = 円の中の格子点の数
cumCounts :: U.Vector Int -> U.Vector Int
cumCounts = U.scanl1 (+)

pointsOn :: Int -> [(Int, Int)]               -- 円の上の格子点を全部
pointsOn n = let m = isqrt n in [ (x, y) | x <- [-m .. m], y <- [-m .. m], x * x + y * y == n ]

discBrute :: Int -> Int                       -- 円の中の格子点を 1 つずつ数える
discBrute n = let m = isqrt n in length [ () | x <- [-m .. m], y <- [-m .. m], x * x + y * y <= n ]

draw :: Env -> World -> Picture
draw env w = view env (
  [ hudTitle env "Sums of two squares: count lattice points on a circle"
      "Left/Right n by 1   Up/Down by 10   click the lower graphs: jump to that n   S save (SVG)" ]
  ++ [ Color (col (if s < n then (120, 128, 190) else linec)) (circleAt (cx + i2f x * u) (cy - i2f y * u) (if u > 14 then 3 else 2))
     | x <- [-m .. m], y <- [-m .. m], let s = x * x + y * y, s /= n ]
  ++ [ Color (col linec) (Line [(cx - 265, cy), (cx + 265, cy)]), Color (col linec) (Line [(cx, cy - 265), (cx, cy + 265)])
     , Color (col gold) (ringAt cx cy (2 * r * u) 2) ]
  ++ [ Color (col aqua) (circleAt (cx + i2f x * u) (cy - i2f y * u) (max 7 (min 12 (u * 0.4)))) | (x, y) <- on ]
  ++ (if length on <= 12 && u > 16
        then [ noteC ("(" ++ show x ++ ", " ++ show y ++ ")") (cx + i2f x * u + (if x >= 0 then 34 else -34)) (cy - i2f y * u + (if y >= 0 then -14 else 14)) aqua 14 | (x, y) <- on ]
        else [])
  ++ [ note ("radius sqrt" ++ show n ++ " = " ++ fmtN (realToFrac r) 3) (cx - 265) (cy + 290) gold 14
     , panelBox px py 580 236
     , note ("n = " ++ show n) (px + 20) (py + 40) ink 30
     , note ("r2(n) = " ++ show (vAt (wTab w) n)) (px + 220) (py + 40) aqua 30
     , note ("lattice points on the circle x^2 + y^2 = " ++ show n) (px + 20) (py + 68) dimc 14
     , if null half then note "not a sum of two squares (the circle misses every point)" (px + 20) (py + 98) rose 14
       else note ("ways: " ++ joinWith ", " [ show x ++ "^2+" ++ show y ++ "^2" | (x, y) <- half ]) (px + 20) (py + 98) ink 14
     , note ("points in the disc: 1 + r2(1) + ... + r2(" ++ show n ++ ") = " ++ show cn) (px + 20) (py + 138) ink 16
     , note ("area of the disc: pi n = " ++ fmtN (pi * i2d n) 2) (px + 20) (py + 164) gold 16
     , note ("gap " ++ fmtN (i2d cn - pi * i2d n) 2 ++ "   (gap / sqrt n = " ++ fmtN ((i2d cn - pi * i2d n) / sqrt (i2d n)) 2 ++ ")") (px + 20) (py + 190) rose 16
     , note "Thin lines: |gap| < 4.45 sqrt(n) + 1.6. Sharp size: open" (px + 20) (py + 218) dimc 14
     , plotAxes g "n" "r2(n): jumps around from n to n" [0, 100, 200, 300, 400] [0, 8, 16, 24] ]
  ++ [ Color (col (if k == n then gold else aqua)) (Line [(gX g (i2d k), gY g 0), (gX g (i2d k), gY g (i2d v))])
     | k <- [1 .. nMax], let v = vAt (wTab w) k, v /= 0 ]
  ++ [ Color (col gold) (Line [(gX g (i2d n), gy g), (gX g (i2d n), gy g + gh g)])
     , plotAxes g2 "n" "points in the disc - pi n: the sum is smooth (gap is small)" [0, 100, 200, 300, 400] [-30, 0, 30]
     , drawCurve g2 xs up linec 1, drawCurve g2 xs lo linec 1, drawCurve g2 xs ys rose 1.5
     , Color (col gold) (Line [(gX g2 (i2d n), gy g2), (gX g2 (i2d n), gy g2 + gh g2)])
     , drawSelfTest env (wTest w) ])
  where
    n = wN w
    cx = 330
    cy = 400
    r = sqrt (i2f n) :: Float
    u = min 46 (250 / (r + 0.8))
    m = floor (260 / u) :: Int
    on = pointsOn n
    half = [ (x, y) | (x, y) <- on, x >= y, y >= 0 ]
    px = 660
    py = 104
    cn = vAt (wCum w) n
    g = G 690 386 540 130 0 (i2d nMax) 0 26
    g2 = G 690 590 540 130 0 (i2d nMax) (-30) 30
    xs = map i2d [1 .. nMax]
    ys = [ i2d (vAt (wCum w) k) - pi * i2d k | k <- [1 .. nMax] ]
    up = [ pi * (sqrt 2 * sqrt (i2d k) + 0.5) | k <- [1 .. nMax] ]
    lo = [ negate pi * (sqrt 2 * sqrt (i2d k) - 0.5) | k <- [1 .. nMax] ]

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (SpecialKey KeyRight) Down _ _ -> pure (setN (wN w + 1))
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure (setN (wN w - 1))
  EventKey (SpecialKey KeyUp) Down _ _ -> pure (setN (wN w + 10))
  EventKey (SpecialKey KeyDown) Down _ _ -> pure (setN (wN w - 10))
  EventKey (Char c) Down _ _ | c == 's' || c == 'S' -> saveSvg "sums_of_two_squares" env (draw env w) >> pure w
  EventKey (MouseButton LeftButton) Down _ pos ->
    let (mx, my) = toP5 env pos
    in pure (if mx >= 690 && mx <= 1230 && my > 380 && my < 730 then setN (jsRound (realToFrac (mx - 690) / 540 * i2d nMax)) else w)
  _ -> pure w
  where setN k = w { wN = clampI k 1 nMax }

-- ---------- やってみよう ----------
-- 1. n = 1, 2, 3, … と進めよう。r2(n) = 0 になる n はどれ？ 3, 6, 7, 11, 12, … に共通することは？（03 で調べる）
-- 2. n = 25, 65, 325 は r2 が大きい。どれも 5 や 13（4 で割って 1 余る素数）で割り切れる。02 のヤコビの公式で理由が分かる
-- 3. 下のグラフ：r2(n) はばらばらなのに、足し合わせた「円の中の点の数」は πn にとても近い。なぜ面積になる？（1 点 = 1 × 1 の正方形 1 枚）
-- 4. ★ nMax を 2000 にして、ずれ ÷ √n がどのくらいの大きさで動くかを見よう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let tab = r2Table 500
      bad = length [ () | n <- [0 .. 500], vAt tab n /= r2Brute n || vAt tab n /= length (pointsOn n) ]
      cum = cumCounts tab
      bad2 = length [ () | n <- [1 .. 500], vAt cum n /= discBrute n ]
      bad3 = length [ () | n <- [1 .. 500], let r = sqrt (i2d n); c = i2d (vAt cum n); h = sqrt 0.5
                         , not (c <= pi * ((r + h) * (r + h)) && c >= pi * ((r - h) * (r - h))) ]
      avg = i2d (vAt cum 500 - 1) / 500
      sym = and [ (negate y, x) `elem` pts | n <- [25, 50, 65, 200], let pts = pointsOn n, (x, y) <- pts ]
  in [ ("r2(n)：まとめて数えた表 = 1 つずつ数えた数 = 円の上の点の数（n = 0…500）", bad == 0 && U.length tab == 501)
     , ("r2(1) = 4、r2(3) = 0、r2(5) = 8、r2(25) = 12、r2(65) = 16", vAt tab 1 == 4 && vAt tab 3 == 0 && vAt tab 5 == 8 && vAt tab 25 == 12 && vAt tab 65 == 16)
     , ("円の中の格子点の数 = 1 + r2(1) + … + r2(N)（N = 1…500、直接数えたものと一致）", bad2 == 0)
     , ("π(√N − 1/√2)² ≤ 点の数 ≤ π(√N + 1/√2)²（各点に 1 × 1 の正方形をかぶせる議論。N = 1…500）", bad3 == 0)
     , ("r2(n) の平均（n = 1…500）は π に近い（" ++ fmtN avg 4 ++ "）", abs (avg - pi) < 0.05)
     , ("円の上の点は 90° 回しても円の上の点（だから r2(n) は 4 の倍数）", sym && U.all (\v -> v `mod` 4 == 0) (U.drop 1 tab)) ]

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
-- ---- グラフの道具：g = { x, y, w, h, x0, x1, y0, y1 }
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX :: G -> Double -> Float
gX g v = gx g + f2 (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g

gY :: G -> Double -> Float
gY g v = gy g + gh g - f2 (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures (
  [ panelBox (gx g) (gy g) (gw g) (gh g) ]
  ++ [ sayC (precN 4 v) (gX g v) (gy g + gh g + 16) 14 (col dimc) | v <- xt ]
  ++ [ sayRM (precN 4 v) (gx g - 5) (gY g v) 14 (col dimc) | v <- yt ]
  ++ [ sayR xl (gx g + gw g) (gy g + gh g + 34) 14 (col ink), say yl (gx g) (gy g - 8) 14 (col ink) ])

drawCurve :: G -> [Double] -> [Double] -> RGB -> Float -> Picture
drawCurve g xs ys c sw = Color (col c) (polyW sw [ (gX g x, gY g y) | (x, y) <- zip xs ys, isFin y ])

legend :: Float -> Float -> [(RGB, String)] -> Picture   -- [(色, 名前)]
legend x y items = Pictures (concat [ [ Color (col c) (lineW 3 (x, yy) (x + 18, yy)), sayLM s (x + 26) yy 14 (col ink) ]
                                    | (k, (c, s)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ])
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
