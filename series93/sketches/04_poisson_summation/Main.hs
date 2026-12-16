-- ============================================
-- 04 ポアソン和公式 ─ 【古典】「点の和 = 波の和」：Σ f(n + a) = Σ F(k)·e^(2πi k a)（n, k は全部の整数。F は f のフーリエ変換）。
-- f がガウス関数 f(x) = e^(−π x² / w²)（幅 w）なら、F(k) = w·e^(−π w² k²) もガウス関数で、幅は 1/w。細い f ほど F は広い。
-- だから同じ値を 2 通りに計算できる：f が細いときは点の和（左）がすぐ終わり、f が広いときは波の和（右）がすぐ終わる。フーリエ変換はシリーズ 5
-- 操作：↑ ↓ 幅 w　← → ずらす量 a　S 画面を保存（SVG）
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

data World = World { wW, wA :: !Double, wTest :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "93-04 Poisson summation" world0)
  { skBack  = col night
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \_ _ w -> pure w
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World 0.6 0 []                       -- ★ 最初の幅 w と、ずらす量 a

fGauss :: Double -> Double -> Double
fGauss x w = exp (negate pi * x * x / (w * w))

fHat :: Double -> Double -> Double            -- フーリエ変換 F(k) = ∫ f(x)·e^(−2πi k x) dx
fHat k w = w * exp (negate pi * w * w * k * k)

pointSum :: Double -> Double -> Int -> Double -- |n| ≤ M までの点の和
pointSum w a m = foldl' (\s n -> s + fGauss (i2d n + a) w) 0 [negate m .. m]

waveSum :: Double -> Double -> Int -> Double  -- |k| ≤ M までの波の和（虚部は k と −k で打ち消す）
waveSum w a m = foldl' (\s k -> s + fHat (i2d k) w * cos (2 * pi * i2d k * a)) 0 [negate m .. m]

termsNeeded :: (Double -> Double -> Int -> Double) -> Double -> Double -> Double -> Int
termsNeeded fn w a tol = let full = fn w a 80 in headOr 81 [ m | m <- [0 .. 80], abs (fn w a m - full) < tol ]

draw :: Env -> World -> Picture
draw env wd = view env (
  [ hudTitle env "Poisson summation: sum over points = sum over waves" "Up/Down width w   Left/Right shift a   S save (SVG)"
  , plotAxes g1 "x" "points: f(x) = e^(-pi x^2/w^2) and its values at x = n + a" [-4, -2, 0, 2, 4] [0, 0.5, 1]
  , drawCurve g1 xs (map (\x -> fGauss x w) xs) aqua 2 ]
  ++ concat [ [ Color (col gold) (lineW 2 (gX g1 x, gY g1 0) (gX g1 x, gY g1 (fGauss x w))), Color (col gold) (circleAt (gX g1 x) (gY g1 (fGauss x w)) 7) ]
            | n <- [-5 .. 5 :: Int], let x = i2d n + a, x >= -5 && x <= 5 ]
  ++ [ plotAxes g2 "k" "waves: F(k) = w e^(-pi w^2 k^2) and F(k) cos(2 pi k a) at integers k" [-4, -2, 0, 2, 4] [0, 1]
     , drawCurve g2 xs (map (\x -> fHat x w) xs) rose 2
     , Color (col linec) (Line [(gx g2, gY g2 0), (gx g2 + gw g2, gY g2 0)]) ]
  ++ concat [ [ Color (col gold) (lineW 2 (gX g2 (i2d k), gY g2 0) (gX g2 (i2d k), gY g2 v)), Color (col gold) (circleAt (gX g2 (i2d k)) (gY g2 v) 7) ]
            | k <- [-5 .. 5 :: Int], let v = fHat (i2d k) w * cos (2 * pi * i2d k * a) ]
  ++ [ note "partial sums (|n| <= M, |k| <= M)" 60 y0 ink 15 ]
  ++ concat [ concat [ [ note ("M = " ++ show m) x (y0 + 28 + 22 * i2f m) dimc 14
                       , note (toFixed v 13) (x + 70) (y0 + 28 + 22 * i2f m) (if err < 1e-12 then c else dimc) 14
                       , note (if err < 1e-12 then "OK" else "rest " ++ fmtE err 1) (x + 260) (y0 + 28 + 22 * i2f m) (if err < 1e-12 then okc else dimc) 14 ]
                     | m <- [0 .. 8], let v = fn w a m; err = abs (v - full) ]
              ++ [ note ((if side == 1 then "wave sum" else "point sum") ++ ": M = " ++ show (termsNeeded fn w a 1e-12) ++ " gives 12 digits") x (y0 + 28 + 9 * 22 + 8) c 16 ]
            | side <- [0, 1 :: Int], let fn = if side == 1 then waveSum else pointSum; x = if side == 1 then 110 + gw0 else 60; c = if side == 1 then rose else aqua ]
  ++ [ panelBox 60 (y0 + 250) (envW env - 120) 76
     , note ("w = " ++ fmtN w 3 ++ "   a = " ++ fmtN a 2) 80 (y0 + 280) ink 18
     , note ("point sum = " ++ toFixed ps 13) 300 (y0 + 280) aqua 17
     , note ("wave sum  = " ++ toFixed ws 13) 300 (y0 + 308) rose 17
     , note ("difference " ++ fmtE (abs (ps - ws)) 1) 820 (y0 + 280) okc 16
     , note "[classical] width f x width F = 1" 820 (y0 + 308) dimc 14
     , drawSelfTest env (wTest wd) ])
  where
    w = wW wd
    a = wA wd
    gw0 = (envW env - 150) / 2
    g1 = G 60 130 gw0 200 (-5) 5 0 1.1
    g2 = G (110 + gw0) 130 gw0 200 (-5) 5 (-0.5) (max 1.1 (w * 1.1))
    xs = [ -5 + i2d i / 30 | i <- [0 .. 300 :: Int] ]
    full = pointSum w a 80
    y0 = 400
    ps = pointSum w a 80
    ws = waveSum w a 80

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (SpecialKey KeyUp) Down _ _ -> pure w { wW = min 4 (wW w * 1.1) }
  EventKey (SpecialKey KeyDown) Down _ _ -> pure w { wW = max 0.2 (wW w / 1.1) }
  EventKey (SpecialKey KeyRight) Down _ _ -> pure w { wA = min 0.5 (i2d (jsRound ((wA w + 0.05) * 100)) / 100) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure w { wA = max (-0.5) (i2d (jsRound ((wA w - 0.05) * 100)) / 100) }
  EventKey (Char c) Down _ _ | c == 's' || c == 'S' -> saveSvg "poisson_summation" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. ↓ で w を 0.3 まで細くしよう。点の和は M = 1 で終わるのに、波の和は何項いる？ ↑ で w = 3 にすると逆になる
-- 2. w = 1 のとき、f と F はまったく同じ形（e^(−π x²) は自分自身のフーリエ変換）。左右の表も同じになる
-- 3. → で a を動かそう。点がずれると、波の側では k ごとに cos(2π k a) が掛かる。a = 0.5 では k が奇数の項が負になる
-- 4. a = 0 のとき、この等式は Σ e^(−π n²/w²) = w·Σ e^(−π k² w²)。t = 1/w² と置くと 06 の反転公式 ϑ(t) = ϑ(1/t)/√t になる

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("幅 w = " ++ jsNum w ++ "：点の和 = 波の和（差 < 1e-12、値 " ++ toFixed p 6 ++ "）", near p q 1e-12 && p > 0.99)
  | w <- [0.3, 1, 3], let p = pointSum w 0 80; q = waveSum w 0 80 ]
  ++
  let worst = maximum (0 : [ abs (pointSum w a 80 - waveSum w a 80) | w <- [0.3, 0.7, 1, 1.8, 3], a <- [0.1, 0.25, 0.37, 0.5] ])
      h = 0.001
      k0 = 1.3
      w8 = 0.8
      num = foldl' (\s x -> s + fGauss x w8 * cos (2 * pi * k0 * x) * h) 0 (takeWhile (<= 8) (iterate (+ h) (-8)))
      tp a = termsNeeded pointSum a 0 1e-12
      tw a = termsNeeded waveSum a 0 1e-12
  in [ ("点をずらしても成り立つ：Σ f(n + a) = Σ F(k)·cos(2π k a)（w 5 通り × a 4 通り、差 < 1e-12）", worst < 1e-12)
     , ("F(k) = w·e^(−π w² k²) は本当に f のフーリエ変換（数値積分とくらべる、k = 1.3、w = 0.8、差 < 1e-9）", near num (fHat k0 w8) 1e-9)
     , ("細い f（w = 0.3）：点の和は M = " ++ show (tp 0.3) ++ "、波の和は M = " ++ show (tw 0.3) ++ " まで必要。広い f（w = 3）では逆", tp 0.3 < tw 0.3 && tp 3 > tw 3)
     , ("w = 1 では f = F で、必要な項の数も同じ", tp 1 == tw 1 && near (fGauss 0.7 1) (fHat 0.7 1) 1e-15) ]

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
