-- ============================================
-- 05 輪の上の熱 ─ 【古典】長さ 1 の輪の 1 点に熱を置くと、時刻 t の温度は 2 通りの式で書ける。
-- ① 像の和：まっすぐな線の上の熱（ガウス関数）が輪を何周もして重なる  u = Σ e^(−(x + n)²/(4t)) / √(4πt)
-- ② 波の和（フーリエ級数）：細かい波ほど速く消える  u = Σ e^(−4π² k² t)·cos(2π k x)
-- 2 つは同じ関数（04 のポアソン和公式）。これがテータ関数：u(0, t) = ϑ(4πt)。t が小さいと ① が、大きいと ② が少ない項で済む。熱伝導はシリーズ 55
-- 操作：← → 時刻 t　↑ ↓ 使う項の数 M　スペース 時間を流す　R 最初から　S 画面を保存（SVG）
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

tMin, tMax :: Double
tMin = 0.0005
tMax = 0.5

data World = World
  { wT :: !Double                             -- 時刻 t
  , wM :: !Int                                -- 使う項の数 M（|n| ≤ M、|k| ≤ M）
  , wPlay :: !Bool                            -- 時間を流しているか
  , wTest :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "93-05 Heat on a circle" world0)
  { skBack  = col night
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \_ _ w -> pure (step w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World 0.004 1 False []               -- ★ 最初の時刻 t、使う項の数 M

step :: World -> World
step w = if not (wPlay w) then w else
  let t = wT w * 1.012 in if t > tMax then w { wT = tMax, wPlay = False } else w { wT = t }

heatImages :: Double -> Double -> Int -> Double
heatImages x t m = foldl' (\s n -> s + exp (negate ((x + i2d n) * (x + i2d n)) / (4 * t))) 0 [negate m .. m] / sqrt (4 * pi * t)

heatWaves :: Double -> Double -> Int -> Double
heatWaves x t m = foldl' (\s k -> s + 2 * exp (-4 * pi * pi * i2d k * i2d k * t) * cos (2 * pi * i2d k * x)) 1 [1 .. m]

heatExact :: Double -> Double -> Double       -- 速く終わる側で計算した「正しい値」
heatExact x t = if t < 0.05 then heatImages x t 12 else heatWaves x t 40

heatColor :: Double -> Double -> RGB
heatColor u top = let f = clampv (u / top) 0 1
                      g = realToFrac (f ** 0.6) :: Float
                  in (40 + 215 * g, 44 + 170 * g * g, 110 + 20 * g - 90 * g * g)

draw :: Env -> World -> Picture
draw env w = view env (
  [ hudTitle env "Heat on a ring: image sum = wave sum = theta function"
      "Left/Right time t   Up/Down number of terms M   Space run time   R restart   S save (SVG)" ]
  ++ [ Color (col (heatColor u top)) (Polygon [ (cx + rr * cos a0, cy + rr * sin a0), (cx + (rr + h) * cos a0, cy + (rr + h) * sin a0)
                                              , (cx + (rr + h) * cos a1, cy + (rr + h) * sin a1), (cx + rr * cos a1, cy + rr * sin a1) ])
     | i <- [0 .. ns - 1], let x = (i2d i + 0.5) / i2d ns - 0.5; u = heatExact x t
     , let a0 = f2 (negate pi / 2 + 2 * pi * (i2d i / i2d ns - 0.5)); a1 = a0 + 2 * pi / i2f ns + 0.01; h = f2 (6 + 70 * u / max top 2.5) ]
  ++ [ Color (col linec) (ringAt cx cy (2 * rr) 1)
     , noteC "heat placed here" cx (cy - rr + 24) gold 14, noteC "(x = 0)" cx (cy - rr + 42) gold 14
     , noteC "opposite side x = +-1/2" cx (cy + rr - 20) dimc 14
     , noteC ("t = " ++ toPrecisionS 3 t) cx (cy - 6) ink 22
     , noteC (if wPlay w then "time is running" else "Space: run time") cx (cy + 22) dimc 14
     , plotAxes g "position x on the ring" "temperature u(x, t)" [-0.5, -0.25, 0, 0.25, 0.5] [0, 1, read' (precN 3 (gy1 g / 1.08))]
     , Color (col linec) (Line [(gx g, gY g 1), (gx g + gw g, gY g 1)]), Color (col linec) (Line [(gx g, gY g 0), (gx g + gw g, gY g 0)])
     , drawCurve g xs ex ink 5, drawCurve g xs wv rose 2, drawCurve g xs im aqua 2
     , legend (gx g + 16) (gy g + 20) [(ink, "true temperature"), (aqua, "(1) image sum (|n| <= " ++ show m ++ ")"), (rose, "(2) wave sum (|k| <= " ++ show m ++ ")")]
     , panelBox 530 py (envW env - 590) 200
     , note ("terms used: M = " ++ show m ++ " (" ++ show (2 * m + 1) ++ " terms each)") 550 (py + 30) ink 16
     , note ("(1) image sum, largest error " ++ fmtE e1 1) 550 (py + 62) aqua 16
     , note (if e1 < 1e-6 then "OK enough" else "not yet") 1040 (py + 62) (if e1 < 1e-6 then okc else dimc) 14
     , note ("(2) wave sum, largest error  " ++ fmtE e2 1) 550 (py + 90) rose 16
     , note (if e2 < 1e-6 then "OK enough" else "not yet") 1040 (py + 90) (if e2 < 1e-6 then okc else dimc) 14
     , note ("u(0, t) = " ++ fmtN top 6 ++ " = theta(4 pi t) = " ++ fmtN (thetaFast (4 * pi * t)) 6) 550 (py + 124) gold 15
     , note ("total heat = " ++ fmtN tot 8 ++ "  (always 1: heat only spreads)") 550 (py + 152) ink 15
     , note "[classical] same function; use the formula that converges fast" 550 (py + 182) dimc 14
     , drawSelfTest env (wTest w) ])
  where
    t = wT w
    m = wM w
    cx = 250
    cy = 400
    rr = 150
    top = heatExact 0 t
    ns = 240 :: Int
    g = G 530 130 (envW env - 590) 300 (-0.5) 0.5 (-0.3 * max 2 top) (max 2.2 (top * 1.08))
    xs = [ -0.5 + i2d i / 400 | i <- [0 .. 400 :: Int] ]
    ex = map (\x -> heatExact x t) xs
    im = map (\x -> heatImages x t m) xs
    wv = map (\x -> heatWaves x t m) xs
    e1 = maximum (0 : zipWith (\a u -> abs (a - u)) im ex)
    e2 = maximum (0 : zipWith (\b u -> abs (b - u)) wv ex)
    tot = foldl' (\s u -> s + u / 400) 0 (take 400 ex)
    py = 490
    read' s = case reads s :: [(Double, String)] of
      ((v, _) : _) -> v
      [] -> 0

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (SpecialKey KeyRight) Down _ _ -> pure w { wT = min tMax (wT w * 1.25) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure w { wT = max tMin (wT w / 1.25) }
  EventKey (SpecialKey KeyUp) Down _ _ -> pure w { wM = min 12 (wM w + 1) }
  EventKey (SpecialKey KeyDown) Down _ _ -> pure w { wM = max 0 (wM w - 1) }
  EventKey (SpecialKey KeySpace) Down _ _ -> pure w { wPlay = not (wPlay w) }
  EventKey (Char c) Down _ _
    | c == 'r' || c == 'R' -> pure w { wT = tMin, wPlay = False }
    | c == 's' || c == 'S' -> saveSvg "heat_on_a_circle" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. R で最初に戻し、スペースで時間を流そう。山が広がって、やがて反対側（x = ±1/2）で左右からの熱が出会う
-- 2. t = 0.004 で M = 1 にすると、① はぴったり、② は波打ってぜんぜん合わない。② が合うまで ↑ で M を増やそう
-- 3. → で t = 0.1 にすると逆転する。② は M = 1〜2 で合い、① は M を増やさないと合わない。入れかわるのは t がいくつのあたり？
-- 4. u(0, t) = ϑ(4πt)。06 の反転公式 ϑ(1/s) = √s·ϑ(s) は、この「① = ②」を x = 0 で書いたもの

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let worst = maximum (0 : [ abs (heatImages x t 40 - heatWaves x t 400) | t <- [0.002, 0.01, 0.05, 0.3], x <- [0, 0.1, 0.25, 0.5, -0.3] ])
      totOk t = let mm = 2000 :: Int in near (foldl' (\s i -> s + heatImages (i2d i / i2d mm - 0.5) t 40 / i2d mm) 0 [0 .. mm - 1]) 1 1e-10
      okTot = all totOk [0.002, 0.05, 0.4]
      h = 1e-4
      x = 0.2
      t = 0.03
      ut = (heatExact x (t + h) - heatExact x (t - h)) / (2 * h)
      uxx = (heatExact (x + 0.001) t - 2 * heatExact x t + heatExact (x - 0.001) t) / 1e-6
  in [ ("① 像の和 = ② 波の和（t 4 通り × x 5 通り、差 < 1e-10）", worst < 1e-10)
     , ("熱の総量 = 1（t = 0.002, 0.05, 0.4。輪を 2000 等分して足す、差 < 1e-10）", okTot)
     , ("熱を置いた点の温度はテータ関数：u(0, t) = ϑ(4πt)（t = 0.003, 0.02, 0.2、差 < 1e-12）", all (\tt -> near (heatImages 0 tt 40) (fst (thetaDirect (4 * pi * tt))) 1e-12) [0.003, 0.02, 0.2])
     , ("熱の方程式 ∂u/∂t = ∂²u/∂x² をみたす（x = 0.2、t = 0.03 での差分、相対差 < 1e-4）", abs (ut - uxx) < 1e-4 * abs uxx)
     , ("t = 0.5 では、どこもほぼ温度 1（差 < 1e-6）。どの t でも温度は正で、いちばん高いのは x = 0", abs (heatExact 0.37 0.5 - 1) < 1e-6 && all (\tt -> heatExact 0.5 tt > 0 && heatExact 0 tt > heatExact 0.1 tt) [0.001, 0.02, 0.2])
     , ("t = 0.004：M = 1 の像の和は合う（ずれ < 1e-9）が、M = 1 の波の和は合わない（ずれ > 1）。t = 0.2 では逆"
       , abs (heatImages 0 0.004 1 - heatExact 0 0.004) < 1e-9 && abs (heatWaves 0 0.004 1 - heatExact 0 0.004) > 1 && abs (heatWaves 0 0.2 2 - heatExact 0 0.2) < 1e-9 && abs (heatImages 0.5 0.2 1 - heatExact 0.5 0.2) > 1e-3) ]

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
