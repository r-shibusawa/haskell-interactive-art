-- ============================================
-- 12 次数の配り方と圧力 ─ 【主張】の枠組みの中の、値が決まるモデル（説明は【読み】）
-- 「次数 d ごとに 1 本」のワイヤー（足の距離 ℓ）に、次数 1 つあたり −a の点数をつける。1 個だけでは何も得られない（d = 0 がいちばん）。
-- N 個コピーすると、合計の次数が D の部分は、大きさ C(N + D − 1, D) のワイヤーになる（D を N 個に配る配り方の数）。
-- その値段は ℓ·log C（ランクで決まる）。1 個あたりの値 (ℓ·log C − a·D) / N のいちばん大きいものは、N → ∞ で
--   R(a) = ℓ·log(1 / (1 − e^(−a/ℓ)))　に近づく。これが「圧力」。傾き −R′(a) = 1 個あたりの次数 δ* = 1 / (e^(a/ℓ) − 1)。
-- 統計力学の分配関数と同じ形（ボルツマン分布と分配関数はシリーズ 55）。数値の例は Eto の解説にあるものを再計算
-- 操作：マウスを左右（右のグラフ）/ ← → 点数 a　↑ ↓ 足の距離 ℓ　S 画面を保存（SVG）
-- ============================================
{-# OPTIONS_GHC -O2 #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Exception (evaluate)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.|.))
import Data.Char (isDigit)
import Data.List (foldl', sort, sortBy, nub, elemIndex)
import Data.Ord (comparing)
import qualified Data.Set as Set
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

ns12 :: [Int]
ns12 = [10, 100, 1000]                        -- ★ コピーの数 N

dmaxf12 :: Int
dmaxf12 = 8                                   -- 合計の次数 D は 8·N まで調べる

ells12 :: [Double]
ells12 = [0.5, 1, 2]                          -- ★ 足の距離 ℓ

data World = World
  { wA     :: !Double                         -- 点数 a
  , wEll   :: !Int                            -- 足の距離の番号
  , wTest  :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "91-12 Pressure" world0)
  { skBack  = col paper
  , skStart = \_ -> do
      _ <- evaluate (sum (map U.sum lnC12))
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \env _ w -> pure (drag env w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World (log 2) 1 []

-- log C(n + D − 1, D)（D = 0〜dmax）。C(n+D−1, D) = C(n+D−2, D−1)·(n+D−1)/D を log でたどる
lnBinomTable :: Int -> Int -> U.Vector Double
lnBinomTable n dmax = U.scanl' (\acc d -> acc + log (i2d (n + d - 1) / i2d d)) 0 (U.enumFromN 1 dmax)

lnC12 :: [U.Vector Double]                    -- 起動時に 1 回だけ作る表
lnC12 = [ lnBinomTable n (dmaxf12 * n) | n <- ns12 ]

-- N = ns12[k] でいちばん大きい 1 個あたりの値と、そのときの D
bestRate12 :: Int -> Double -> Double -> (Double, Int)
bestRate12 k a ell =
  let n = i2d (at' ns12 k 1)
      tab = at' lnC12 k U.empty
  in U.ifoldl' (\(best, bd) d v -> let r = (ell * v - a * i2d d) / n in if r > best then (r, d) else (best, bd)) (-1 / 0, 0) tab

pressure12 :: Double -> Double -> Double      -- R(a)
pressure12 a ell = ell * log (1 / (1 - exp (negate a / ell)))

degPerCopy12 :: Double -> Double -> Double    -- δ*
degPerCopy12 a ell = 1 / (exp (a / ell) - 1)

-- N → ∞ での 1 個あたりの値（δ = D / N）
limitRate12 :: Double -> Double -> Double -> Double
limitRate12 dl a ell = if dl <= 0 then 0 else ell * ((1 + dl) * log (1 + dl) - dl * log dl) - a * dl

g2Of :: World -> G
g2Of w = G 730 140 500 230 0.15 3 0 (2.6 * at' ells12 (wEll w) 1)

-- 右のグラフをドラッグすると a が変わる
drag :: Env -> World -> World
drag env w =
  let (mx, my) = mouseP env
      g2 = g2Of w
  in if envDown env && inBox mx my (gx g2) (gy g2) (gw g2) (gh g2)
       then w { wA = clampv (gx0 g2 + realToFrac ((mx - gx g2) / gw g2) * (gx1 g2 - gx0 g2)) 0.15 3 }
       else w

draw :: Env -> World -> Picture
draw env w = view env
  ( [ paperBg env
    , hudTitle env "Distributing degree, and pressure"
        "With many copies, the number of ways to distribute degree becomes information.    Drag on the right graph or Left/Right: score a    Up/Down: leg distance l    S: save" ["[claimed]", "[reading]"]
    , plotAxes g "delta = D / N (degree per copy)" "value per copy (l log C - a D) / N" [0, roundFix 2 (dmaxShow / 2), roundFix 2 dmaxShow] [0, roundFix 3 r]
    , Color (col ink) (dashLine 1.5 (gx g) (gY g r) (gx g + gw g) (gY g r) 6 5)
    , Color (col ink) (polyline 2 [ (gX g dl, gY g v) | k <- [0 .. 200 :: Int], let dl = i2d k / 200 * dmaxShow, let v = limitRate12 dl a ell, v >= gy0 g ]) ]
  ++ concat [ let n = at' ns12 k 1
                  tab = at' lnC12 k U.empty
                  stride = max 1 (n `div` 100)
                  pts = [ (gX g (i2d d / i2d n), gY g v) | d <- takeWhile (\d -> d < U.length tab && i2d d / i2d n <= dmaxShow) [0, stride ..]
                        , let v = (ell * (tab U.! d) - a * i2d d) / i2d n, v >= gy0 g ]
                  (br, bd) = at' bests k (0, 0)
              in [ Color (col c) (polyline 2 pts), Color (col c) (circleAt (gX g (i2d bd / i2d n)) (gY g br) 10) ]
            | (k, c) <- zip [0 ..] cols ]
  ++ [ Color (col dimc) (Line [(gX g ds, gy g), (gX g ds, gy g + gh g)])
     , note ("delta* = " ++ fmtN ds 3) (gX g ds + 6) (gy g + 16) dimc 14
     , note ("R(a) = " ++ fmtN r 4) (gx g + gw g - 130) (gY g r - 8) ink 14
     , legendRows (gx g + gw g - 200) (gy g + gh g - 90) [(redc, "N = 10"), (goldc, "N = 100"), (greenc, "N = 1000"), (ink, "N -> inf")]
     -- 右上：圧力の曲線
     , plotAxes g2 "score a" "pressure R(a)" [0.5, 1, 2, 3] [0, roundFix 2 (1.3 * ell), roundFix 2 (2.6 * ell)]
     , Color (col ink) (polyline 2 [ (gX g2 aa, gY g2 v) | k <- [0 .. 200 :: Int], let aa = gx0 g2 + i2d k / 200 * (gx1 g2 - gx0 g2), let v = pressure12 aa ell, v <= gy1 g2 ])
     , Color (col goldc) (lineW 2 (gX g2 tx1, gY g2 (r - ds * (tx1 - a))) (gX g2 tx2, gY g2 (r - ds * (tx2 - a))))
     , Color (col goldc) (circleAt (gX g2 a) (gY g2 r) 11)
     , note "tangent slope = -delta*" (gX g2 a + 12) (gY g2 r - 10) goldc 14
     -- 右下：数字
     , panelBox 720 420 530 190
     , note ("a = " ++ fmtN a 4 ++ (if abs (a - log 2) < 1e-9 then " (= log 2)" else "") ++ "    l = " ++ jsNum ell) 736 448 ink 16 ]
  ++ [ note ("N = " ++ show n ++ ": best value " ++ fmtN br 4 ++ " (D = " ++ show bd ++ ")") 736 (478 + i2f k * 24) c 15
     | (k, n, c, (br, bd)) <- zip4' [0 ..] ns12 cols bests ]
  ++ [ note ("N -> inf: R(a) = l log(1/(1 - e^(-a/l))) = " ++ fmtN r 4) 736 556 ink 15
     , note ("degree per copy delta* = 1/(e^(a/l) - 1) = " ++ fmtN ds 4) 736 582 goldc 15
     , panelBox 30 640 1220 124
     , note "Dots = the best distribution for each N. More copies -> approaches R(a) from below. One copy gives 0: the information is" 46 664 ink 14
     , note "in the number of ways C(N + D - 1, D). R(a) is convex in a; its slope is the degree used per copy." 46 686 ink 14
     , note "R / l = log sum_d e^(-a d/l): the partition function of a box of particles of energy a at temperature l (an analogy; series 55)." 46 710 greenc 14
     , note "In the preprint, \"pressure\" is defined as a limit for general arrays and used to distribute savings over primes" 46 734 redc 14
     , note "(claimed, unrefereed; this reading follows Eto's exposition)." 46 756 redc 14
     , drawSelfTest env (wTest w) ] )
  where
    ell = at' ells12 (wEll w) 1
    a = wA w
    r = pressure12 a ell
    ds = degPerCopy12 a ell
    dmaxShow = min (i2d dmaxf12) (max 2 (3 * ds))
    g = G 80 140 560 400 0 dmaxShow (-0.3 * max r 0.2) (r * 1.15 + 0.05)
    g2 = g2Of w
    cols = [redc, goldc, greenc]
    bests = [ bestRate12 k a ell | k <- [0 .. length ns12 - 1] ]
    tx1 = max (gx0 g2) (a - 0.6)
    tx2 = min (gx1 g2) (a + 0.6)
    zip4' (p : ps) (q : qs) (s : ss) (t : ts) = (p, q, s, t) : zip4' ps qs ss ts
    zip4' _ _ _ _ = []

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  KRight -> pure w { wA = clampv (wA w + 0.05) 0.15 3 }
  KLeft -> pure w { wA = clampv (wA w - 0.05) 0.15 3 }
  KUp -> pure w { wEll = min (length ells12 - 1) (wEll w + 1) }
  KDown -> pure w { wEll = max 0 (wEll w - 1) }
  k | isSaveKey k -> saveSvg "pressure" env (draw env w) >> pure w
  _ -> pure (drag env w)

-- ---------- やってみよう ----------
-- 1. a = log 2、ℓ = 1 のとき、N = 10・100・1000 のいちばんよい値と R(a) = log 2 をくらべよう
-- 2. a を小さくする（点数を甘くする）と、δ* はどうなる？ a を大きくすると？
-- 3. ℓ を 2 にすると、同じ a でも圧力が上がる。足が遠いほどワイヤーの値段が高いから
-- 4. N = 1 のときのいちばんよい D は？（C(D, D) = 1 なので、いつも D = 0）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let a = log 2
      (b10, _) = bestRate12 0 a 1
      (b100, _) = bestRate12 1 a 1
      (b1000, _) = bestRate12 2 a 1
      r = pressure12 a 1
      okBin = and [ near (at' lnC12 0 U.empty U.! d) (bigLn (bBinom (10 + d - 1) d)) 1e-9 | d <- [0 .. 40] ]
      grid = [ (ell, aa) | ell <- ells12, aa <- takeWhile (<= 3.001) (iterate (+ 0.2) 0.2) ]
      one (ell, aa) =
        let s = sumOf [ exp ((negate aa * i2d d) / ell) | d <- [0 .. 3999 :: Int] ]
            p = pressure12 aa ell
            ds = degPerCopy12 aa ell
            okGeo = near (ell * log s) p 1e-9
            okSup = not (not (near (limitRate12 ds aa ell) p 1e-9) || limitRate12 (ds * 1.01) aa ell > p || limitRate12 (ds * 0.99) aa ell > p)
            okSlope = near ((pressure12 (aa + 1e-5) ell - pressure12 (aa - 1e-5) ell) / 2e-5) (negate ds) 1e-6
            okMono = all (\k -> not (fst (bestRate12 k aa ell) > p + 1e-12)) [0 .. length ns12 - 1]
        in (okGeo, okSup, okSlope, okMono)
      rs = map one grid
  in [ ("ℓ = 1、a = log 2：いちばんよい値は N = 10 で " ++ fmtN b10 4 ++ "（0.455）、N = 100 で " ++ fmtN b100 4 ++ "（0.658）（誤差 0.002 以内）", near b10 0.455 2e-3 && near b100 0.658 2e-3)
     , ("N = 10 < N = 100 < N = 1000 < R(a) の順に増える。R(log 2) = log 2、δ* = 1", b10 < b100 && b100 < b1000 && b1000 < r && near r (log 2) 1e-12 && near (degPerCopy12 a 1) 1 1e-12)
     , ("log C(N + D − 1, D) の表が、BigInt でぴったり計算した二項係数の log と一致（N = 10、D = 0〜40）", okBin && bBinom 19 10 == 92378)
     , ("R(a) / ℓ = log Σ_d e^(−a·d/ℓ)（4000 項の和。ℓ と a の組 " ++ show (length grid) ++ " 通り、誤差 1e-9 以内）", and [ x | (x, _, _, _) <- rs ] && length grid == 45)
     , ("N → ∞ の値は δ = δ* でちょうど R(a)（その前後では小さい）。傾き R′(a) = −δ*（差分でくらべる）", and [ x && y | (_, x, y, _) <- rs ])
     , ("どの N・a・ℓ でも、いちばんよい値は R(a) をこえない", and [ x | (_, _, _, x) <- rs ]) ]

-- ==================================================
-- ここから下は「台帳の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 整数の計算（付値・素因数分解・二項係数・スミス標準形・行列式）は Integer（いくらでも大きい整数）でぴったり。
-- 小数（Double）にするのは log を取るときだけ。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（帳簿：クリーム色の罫紙、こげ茶の文字、帳簿の緑と赤茶）
type RGB = (Float, Float, Float)

paper, ink, greenc, redc, goldc, bluec, dimc, panelc, linec, rulec, whitec :: RGB
paper = (246, 240, 224)                       -- 背景（帳簿の紙）
ink = (48, 36, 28)                            -- 文字（こげ茶）
greenc = (34, 112, 78)
redc = (164, 62, 38)
goldc = (176, 124, 22)
bluec = (52, 96, 140)
dimc = (128, 112, 94)
panelc = (253, 250, 240)
linec = (212, 200, 174)
rulec = (226, 216, 192)
whitec = (255, 255, 255)

-- 素数ごとの色（pcol k）
pcols :: [RGB]
pcols = [(34, 112, 78), (164, 62, 38), (52, 96, 140), (176, 124, 22), (120, 72, 140), (30, 130, 140), (150, 90, 60), (90, 110, 50)]

pcol :: Int -> RGB
pcol k = at' pcols (k `mod` length pcols) ink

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

f2 :: Double -> Float                         -- 描くときの Float（NaN・∞ は 0）
f2 v = if isFin v then realToFrac v else 0

i2f :: Int -> Float
i2f = fromIntegral

i2d :: Int -> Double
i2d = fromIntegral

sumOf :: [Double] -> Double                   -- 左から順に足す（JavaScript の for と同じ順番）
sumOf = foldl' (+) 0

-- Math.max(...a)・Math.min(...a)（空なら −∞・+∞）
maxL, minL :: [Double] -> Double
maxL = foldl' max (-1 / 0)
minL = foldl' min (1 / 0)

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

lastOr :: a -> [a] -> a
lastOr d xs = if null xs then d else last xs

setAt :: Int -> a -> [a] -> [a]
setAt i v xs = [if k == i then v else x | (k, x) <- zip [0 ..] xs]

-- 文字列を sep でつなぐ（JavaScript の join）
joinWith :: String -> [String] -> String
joinWith sep xs = case xs of
  [] -> ""
  (x : rest) -> x ++ concatMap (sep ++) rest

-- 負の数の「-」を「−」に（p5.js 版の String(v).replace('-', '−')）
showI :: Int -> String
showI v = if v < 0 then '−' : show (negate v) else show v

-- 数を書く（p5.js 版の fmtN：toFixed(d)。"-0.00" は "0.00"、負は "−"。∞ は画面では inf）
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

-- v.toExponential(d)（例 8.9e-16）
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

-- +v.toPrecision(k)（有効数字 k 桁に丸めた数）と、その書き方（目盛りの数）
roundPrec :: Int -> Double -> Double
roundPrec k v
  | not (isFin v) || v == 0 = 0
  | otherwise =
      let a = toRational (abs v)
          e0 = floor (logBase 10 (abs v)) :: Int
          top = 10 ^ k :: Integer
          pick e = (floor (a / (10 ^^ (e - k + 1)) + 1 / 2) :: Integer, e)
          (n1, e1) = let (n, e) = pick e0 in if n >= top then pick (e0 + 1) else if n < top `div` 10 then pick (e0 - 1) else (n, e)
          (n2, e2) = if n1 >= top then (n1 `div` 10, e1 + 1) else (n1, e1)
          r = fromRational (fromIntegral n2 * 10 ^^ (e2 - k + 1)) :: Double
      in if v < 0 then negate r else r

precN :: Int -> Double -> String
precN k = jsNum . roundPrec k

-- +v.toFixed(d)（小数 d 桁に丸めた数。目盛りに使う）
roundFix :: Int -> Double -> Double
roundFix d v = if isFin v then read (map (\c -> if c == '−' then '-' else c) (fmtN v d)) else 0

inBox :: Float -> Float -> Float -> Float -> Float -> Float -> Bool
inBox mx my x y w h = mx >= x && mx <= x + w && my >= y && my <= y + h

-- ---- 種つきの乱数（mulberry32。同じ種なら毎回同じ列 → 同じ例をくり返せる。p5.js 版と同じ列）
newtype Rng = Rng Word32

rndOut :: Word32 -> Double
rndOut a =
  let t1 = (a `xor` (a `shiftR` 15)) * (a .|. 1)
      t2 = t1 `xor` (t1 + (t1 `xor` (t1 `shiftR` 7)) * (t1 .|. 61))
  in fromIntegral (t2 `xor` (t2 `shiftR` 14)) / 4294967296

-- 乱数を順に引く計算（p5.js 版で rnd() を呼ぶ順をそのまま書ける）。状態 = いまの乱数の列
newtype R a = R { runR :: Rng -> (a, Rng) }

instance Functor R where
  fmap f (R g) = R (\s -> case g s of (a, s') -> (f a, s'))
instance Applicative R where
  pure a = R (\s -> (a, s))
  R f <*> R g = R (\s -> case f s of (h, s1) -> case g s1 of (a, s2) -> (h a, s2))
instance Monad R where
  R g >>= k = R (\s -> case g s of (a, s1) -> runR (k a) s1)

rngOf :: Int -> Rng
rngOf s = let w = fromIntegral s :: Word32 in Rng (if w == 0 then 1 else w)

-- seedRng(s) してから計算した結果だけ
withSeed :: Int -> R a -> a
withSeed s m = fst (runR m (rngOf s))

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\(Rng s) -> let a = s + 0x6d2b79f5 in (rndOut a, Rng a))

floorI :: Double -> Int
floorI v = if isNaN v || isInfinite v then 0 else floor (clampv v (-1e15) 1e15)

rndInt :: Int -> R Int                        -- 0〜n−1 の整数
rndInt n = fmap (\u -> min (n - 1) (floorI (u * i2d n))) rnd

rndBetween :: Int -> Int -> R Int             -- a〜b の整数
rndBetween a b = fmap (a +) (rndInt (b - a + 1))

-- n 回くり返して結果を順に集める
replicateR :: Int -> R a -> R [a]
replicateR n m = if n <= 0 then pure [] else do { x <- m; xs <- replicateR (n - 1) m; pure (x : xs) }

-- 乱数を使う左たたみ込み（JavaScript の for で状態を書きかえていく計算）
foldlR :: (b -> a -> R b) -> b -> [a] -> R b
foldlR f = go
  where go acc [] = pure acc
        go acc (x : xs) = f acc x >>= \a -> acc `seq` go a xs

-- ---- 大きな整数（Integer）の道具：整数の計算は全部ぴったり。小数にするのは log を取るときだけ
-- 付値 v_p(n)：n が p で何回割れるか。0 は何回でも割れるので「∞」のかわりに大きな数 infV
infV :: Int
infV = 1000000

vpOf :: Integer -> Integer -> Int
vpOf n0 p = if n0 == 0 then infV else go (abs n0) 0
  where go n k = if n `rem` p == 0 then go (n `quot` p) (k + 1) else k

primesUpTo :: Int -> [Int]                    -- n 以下の素数（ふるい）
primesUpTo n = sieve [2 .. n]
  where sieve (p : xs) = if p * p > n then p : xs else p : sieve [x | x <- xs, x `mod` p /= 0]
        sieve [] = []

isPrimeNum :: Int -> Bool
isPrimeNum n = n >= 2 && all (\d -> n `mod` d /= 0) (takeWhile (\d -> d * d <= n) [2 ..])

-- 素因数分解（試し割り）→ [(p, 指数)]
factorBig :: Integer -> [(Integer, Int)]
factorBig n0 = if abs n0 < 2 then [] else go (abs n0) 2 (0 :: Int)
  where
    go n d cnt
      | d * d > n || cnt >= 3000000 = [(n, 1) | n > 1]
      | n `rem` d == 0 = let (e, m) = strip n d 0 in (d, e) : go m (next d) (cnt + 1)
      | otherwise = go n (next d) (cnt + 1)
    next d = if d == 2 then 3 else d + 2
    strip n d e = if n `rem` d == 0 then strip (n `quot` d) d (e + 1) else (e, n)

-- 自然対数 log n（n > 0。とても大きくても OK：上の 16 桁と桁数から）
bigLn :: Integer -> Double
bigLn n =
  let s = show n
      len = length s
  in if len <= 15 then log (fromInteger n) else log (read (take 16 s) :: Double) + i2d (len - 16) * log 10

bBinom :: Int -> Int -> Integer                -- 二項係数 C(n, k)（ぴったり）
bBinom n k0
  | k0 < 0 || k0 > n = 0
  | otherwise = let k = min k0 (n - k0) in foldl' (\r i -> (r * fromIntegral (n - k + i)) `quot` fromIntegral i) 1 [1 .. k]

bPow :: Integer -> Int -> Integer
bPow b e = if e <= 0 then 1 else b ^ e

-- 大きな数の書き方（22 桁をこえたら、上の 8 桁と桁数）
bStr :: Integer -> String
bStr n = let s = show n in if length s > 22 then take 8 s ++ "...(" ++ show (length s) ++ " digits)" else (if n < 0 then '−' : drop 1 s else s)

-- ---- グラフの道具：G { 左上 x y, 幅 w, 高さ h, x の範囲 x0〜x1, y の範囲 y0〜y1 }
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }
gX :: G -> Double -> Float
gX g v = gx g + f2 (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g
gY :: G -> Double -> Float
gY g v = gy g + gh g - f2 (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g
-- 枠と目盛り（目盛りの数は有効数字 4 桁）、x 軸と y 軸の名前
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures
  [ Color (col panelc) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Color (col linec) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , Pictures [ sayT (precN 4 v) (gX g v) (gy g + gh g + 4) 14 (col dimc) True | v <- xt ]
  , Pictures [ sayRM (precN 4 v) (gx g - 5) (gY g v) 14 (col dimc) | v <- yt ]
  , sayR xl (gx g + gw g) (gy g + gh g + 38) 14 (col ink)
  , say yl (gx g) (gy g - 8) 14 (col ink) ]
-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w。1 以下は細い線）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> if w <= 1 then Line pts else thickPath w pts
  _ -> Blank
-- 凡例：items = [(色, 名前)]
legendRows :: Float -> Float -> [(RGB, String)] -> Picture
legendRows x y items = Pictures
  [ Pictures [ Color (col c) (lineW 3 (x, yy) (x + 18, yy)), sayLM s (x + 26) yy 14 (col ink) ]
  | (k, (c, s)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- 罫線の入った帳簿の紙（p5.js 版の paperBg）
paperBg :: Env -> Picture
paperBg env = Pictures
  ( Color (col paper) (rectTL 0 0 (envW env) (envH env))
  : Color (col (214, 170, 150)) (Line [(18.5, 0), (18.5, envH env)])
  : [ Color (col rulec) (Line [(0, y + 0.5), (envW env, y + 0.5)]) | y <- takeWhile (< envH env) [92, 120 ..] ] )

-- 矢印（太さ wt、先の大きさ hs）
arrowLine :: Float -> Float -> Float -> Float -> Float -> Float -> Picture
arrowLine wt x1 y1 x2 y2 hs =
  let l = hyp (x2 - x1) (y2 - y1)
      ux = (x2 - x1) / l
      uy = (y2 - y1) / l
  in if not (l > 0.5) then Blank else
       Pictures [ lineW wt (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
                , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ]

-- 点線（太さ wt、線 on、すき間 off ピクセル）
dashLine :: Float -> Float -> Float -> Float -> Float -> Float -> Float -> Picture
dashLine wt x1 y1 x2 y2 on off =
  let l = hyp (x2 - x1) (y2 - y1)
      per = on + off
      p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)
  in if not (l > 0) || not (per > 0) then Blank else
       Pictures [ lineW wt (p s) (p (min l (s + on))) | s <- takeWhile (< l) (iterate (+ per) 0) ]

-- 画面の文字は ASCII だけ（∞ や − などは近い ASCII に直す）
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '∞' -> "inf"; '−' -> "-"; '–' -> "-"; '×' -> "x"; '≈' -> "~"; '≤' -> "<="; '≥' -> ">="; '→' -> "->"; '←' -> "<-"
          '·' -> "."; '…' -> "..."; '✓' -> "OK"; '✗' -> "x"; 'π' -> "pi"; 'δ' -> "delta"; 'ℓ' -> "l"; '′' -> "'"
          '²' -> "^2"; '³' -> "^3"; '±' -> "+-"; 'Σ' -> "sum "; 'Π' -> "prod "; '√' -> "sqrt"; '≠' -> "!="; '⇔' -> "<=>"
          '‖' -> "||"; '₂' -> "2"; '⋯' -> "..."; '≡' -> "=="; '|' -> "|"; '（' -> " ("; '）' -> ")"
          _ -> [c]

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

-- 左揃え・右揃えで上下は中央
sayLM, sayRM :: String -> Float -> Float -> Float -> Color -> Picture
sayLM s x y size c = say s x (y + size * 0.4) size c
sayRM s x y size c = sayR s x (y + size * 0.4) size c

-- 上が y の文字（textAlign(…, TOP)）。center = True なら中央揃え
sayT :: String -> Float -> Float -> Float -> Color -> Bool -> Picture
sayT s x y size c center = (if center then sayC else say) s x (y + size * 0.85) size c

-- p5.js 版の note(s, x, y, 色, 大きさ)：左揃え・BASELINE（大きさは 14 より小さくしない）
note :: String -> Float -> Float -> RGB -> Float -> Picture
note s x y c sz = say s x y (max 14 sz) (col c)

-- p5.js 版の noteC：中央揃え・上下も中央
noteC :: String -> Float -> Float -> RGB -> Float -> Picture
noteC s x y c sz = sayM s x y (max 14 sz) (col c)

-- 幅 w に折り返して、行の間 lh で書く
noteWrap :: String -> Float -> Float -> Float -> RGB -> Float -> Float -> Picture
noteWrap s x y w c sz lh = Pictures [ note ln x (y + lh * i2f i) c sz | (i, ln) <- zip [0 :: Int ..] (wrapText w (max 14 sz) s) ]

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

-- 左上が (x, y) の塗りつぶした長方形（幅・高さが負でもよい）
rectTL :: Float -> Float -> Float -> Float -> Picture
rectTL x y w h = rect (x + w / 2) (y + h / 2) (abs w) (abs h)

-- 左上が (x, y) の長方形の枠（太さ wt）
frameTL :: Float -> Float -> Float -> Float -> Float -> Picture
frameTL wt x y w h = if wt <= 1 then Line [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]
                     else thickPath wt [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y - wt / 2)]

hyp :: Float -> Float -> Float
hyp a b = sqrt (a * a + b * b)

-- 太さ wt の線分（1 以下は細い線）
lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

-- パネル（p5.js 版の panelBox）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Pictures [Color (col panelc) (rectTL x y w h), Color (col linec) (frameTL 1 x y w h)]

-- 確かさの段の色：[classical] 緑、[claimed] 赤茶、[reading] 金
tierCol :: String -> RGB
tierCol k = if k == "[classical]" then greenc else if k == "[claimed]" then redc else goldc

-- 左上の見出し、確かさの段（[classical] [claimed] [reading]）、操作の説明（幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> [String] -> Picture
hudTitle env t s tiers = Pictures
  ( say t 30 38 22 (col ink)
  : [ say k x 37 15 (col (tierCol k)) | (k, x) <- zip tiers (scanl (\x k -> x + textW k 15 + 8) (30 + textW t 22 + 16) tiers) ]
  ++ [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ] )

-- 押されたキー（矢印・数字・文字）を小さな名前にまとめる
data KeyP = KRight | KLeft | KUp | KDown | KSpace | KBack | KChar Char | KOther deriving Eq

keyOf :: Event -> KeyP
keyOf ev = case ev of
  EventKey (SpecialKey KeyRight) Down _ _ -> KRight
  EventKey (SpecialKey KeyLeft) Down _ _ -> KLeft
  EventKey (SpecialKey KeyUp) Down _ _ -> KUp
  EventKey (SpecialKey KeyDown) Down _ _ -> KDown
  EventKey (SpecialKey KeySpace) Down _ _ -> KSpace
  EventKey (SpecialKey KeyBackspace) Down _ _ -> KBack
  EventKey (SpecialKey KeyDelete) Down _ _ -> KBack
  EventKey (Char '\b') Down _ _ -> KBack
  EventKey (Char c) Down _ _ -> KChar c
  _ -> KOther

-- 左クリックの位置（p5.js の座標）
clickAt :: Env -> Event -> Maybe (Float, Float)
clickAt env ev = case ev of
  EventKey (MouseButton LeftButton) Down _ pos -> Just (toP5 env pos)
  _ -> Nothing

isSaveKey :: KeyP -> Bool
isSaveKey k = k == KChar 's' || k == KChar 'S'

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
drawSelfTest env rs = say (selfTestLine rs) (envW env - 200) (envH env - 14) 14 (if all snd rs then col greenc else col redc)
