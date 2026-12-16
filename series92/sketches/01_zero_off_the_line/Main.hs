-- ============================================
-- 01 もしゼロ点が線から外れていたら ─ 【古典】明示公式の読み方（これは仮想実験）
-- 実部 β のゼロ点 ρ = β + iγ は、素数の階段 ψ(x) に、大きさ 2·x^β/|ρ| の波を作る。
-- 本物の ψ(x) − x（ふるいで数えたもの）に、「にせのゼロ点」β + iγ の波を足して、誤差の伸び方をくらべる。
-- β = 1/2 なら誤差は √x の何倍かにおさまり、β > 1/2 なら x^(β − 1/2) 倍に伸びていく。
-- 注意：これは「もしあったら」の実験。本物のゼータ関数にこういうゼロ点が見つかっているわけではない
-- 操作：← → にせのゼロ点の実部 β　↑ ↓ 虚部 γ　スペース にせの波を足す / 足さない　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2, blue, orange)
import Control.Exception (evaluate)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl', sortBy)
import Data.Ord (comparing)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32, Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

xmax01, npts01 :: Int
xmax01 = 1000000                              -- ★ どこまで素数を数えるか
npts01 = 700                                  -- グラフの点の数（log x で等間隔）

data World = World
  { wBeta  :: !Double                         -- にせのゼロ点の実部 β
  , wGam   :: !Double                         -- にせのゼロ点の虚部 γ
  , wOn    :: !Bool                           -- にせの波を足すか
  , wTest  :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "92-01 A zero off the line" world0)
  { skBack  = col boardc
  , skStart = \_ -> do
      _ <- evaluate (U.sum err01)
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World 0.7 14.13 True []

psi01 :: U.Vector Double
psi01 = psiTable xmax01 (sievePrimes xmax01)

-- グラフの x（整数と整数のまん中）と、本物の誤差 ψ(x) − x
xs01, err01 :: U.Vector Double
xs01 = U.generate (npts01 + 1) (\i -> i2d (xInt01 i) + 0.5)
err01 = U.generate (npts01 + 1) (\i -> let x = xInt01 i in outAt psi01 x - (i2d x + 0.5))

xInt01 :: Int -> Int
xInt01 i = floorI (10 ** (1 + (5 * i2d i) / i2d npts01))

-- にせのゼロ点 b ± ig の波：−2·Re(x^ρ/ρ) = −2·x^b·(b·cos(g log x) + g·sin(g log x)) / (b² + g²)
fakeWave :: Double -> Double -> Double -> Double
fakeWave x b g = let lx = log x in (-2 * x ** b * (b * cos (g * lx) + g * sin (g * lx))) / (b * b + g * g)

-- 関数等式から、b のゼロ点には 1 − b のゼロ点が必ず対になる（こちらの波は小さい）
fakePair :: Double -> Double -> Double -> Double
fakePair x b g = fakeWave x b g + (if abs (b - 0.5) > 1e-12 then fakeWave x (1 - b) g else 0)

waveAmp :: Double -> Double -> Double -> Double   -- 波の大きさ 2·x^b/|ρ|
waveAmp x b g = (2 * x ** b) / hypot b g

draw :: Env -> World -> Picture
draw env w = view env
  [ boardBg env
  , hudTitle env "If a zero were off the line (thought experiment)" "<- -> real part beta of the fake zero   Up/Down imaginary part gamma   Space add / remove the fake wave   S save" "[classical] explicit formula"
  , plotAxesF g1 "x (log scale)" "error divided by sqrt x: (psi(x) - x) / sqrt x" [1 .. 6] [-2, -1, 0, 1, 2] tenTo (precN 4)
  , if wOn w then drawCurve g1 lg fake pink 1.6 else Blank
  , drawCurve g1 lg base chalk 1.6
  , legend (gx g1 + 16) (gy g1 + 18) [(chalk, "real (psi(x) counted by the sieve): stays within a few sqrt x"), (pink, "real + wave of a fake zero " ++ fmtN b 2 ++ " +- " ++ fmtN gm 2 ++ "i (hypothetical)")]
  , plotAxesF g2 "x (log scale)" "wave size 2 x^beta/|rho| (log scale): slope = beta" [1 .. 6] [0, 2, 4, 6] tenTo tenTo
  , drawCurve g2 lg [ logBase 10 (waveAmp x 0.5 gm) | x <- xl ] sky 2
  , drawCurve g2 lg [ logBase 10 (waveAmp x b gm) | x <- xl ] pink 2
  , drawCurve g2 lg [ logBase 10 x | x <- xl ] dimc 1.2
  , legend (gx g2 + 16) (gy g2 + 16) [(dimc, "main term x (slope 1)"), (pink, "beta = " ++ fmtN b 2 ++ " (slope " ++ fmtN b 2 ++ ")"), (sky, "beta = 1/2 (slope 1/2)")]
  , panelBox px py 380 (gh g2 + 30)
  , note "wave size at x = 10^6" (px + 16) (py + 28) chalk 14
  , note ("beta = 1/2:  " ++ fmtN a5 1 ++ "  (" ++ toFixedJs 3 (a5 / 1e4) ++ " % of x)") (px + 16) (py + 54) sky 14
  , note ("beta = " ++ fmtN b 2 ++ ": " ++ fmtN ab 1 ++ "  (" ++ toFixedJs 3 (ab / 1e4) ++ " % of x)") (px + 16) (py + 78) pink 14
  , note ("ratio " ++ fmtN (ab / a5) 1 ++ " = (10^6)^(beta - 1/2)") (px + 16) (py + 102) chalk 14
  , note "wave / main term x grows like x^(beta - 1)." (px + 16) (py + 134) dimc 14
  , note "RH = \"every zero has beta = 1/2\"" (px + 16) (py + 154) dimc 14
  , note "   = \"error always about sqrt x\" (open)" (px + 16) (py + 174) dimc 14
  , note "The pink curve is hypothetical. No such" (px + 16) (py + 204) yel 14
  , note "zero of the real zeta has been found" (px + 16) (py + 224) yel 14
  , drawSelfTest env (wTest w) ]
  where
    b = wBeta w
    gm = wGam w
    xl = U.toList xs01
    lg = map (logBase 10) xl
    base = [ e / sqrt x | (e, x) <- zip (U.toList err01) xl ]
    fake = [ (e + fakePair x b gm) / sqrt x | (e, x) <- zip (U.toList err01) xl ]
    g1 = G 80 120 (envW env - 160) ((envH env - 250) * 0.52) 1 6 (-3) 3
    g2y = gy g1 + gh g1 + 80
    g2 = G 80 g2y (envW env - 520) (envH env - g2y - 50) 1 6 (-1) 6.3
    tenTo v = "10^" ++ precN 4 v
    px = envW env - 410
    py = gy g2 - 10
    a5 = waveAmp 1e6 0.5 gm
    ab = waveAmp 1e6 b gm

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (SpecialKey KeyRight) Down _ _ -> pure w { wBeta = min 0.95 (i2d (jsRound ((wBeta w + 0.05) * 100)) / 100) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure w { wBeta = max 0.5 (i2d (jsRound ((wBeta w - 0.05) * 100)) / 100) }
  EventKey (SpecialKey KeyUp) Down _ _ -> pure w { wGam = min 60 (wGam w + 2) }
  EventKey (SpecialKey KeyDown) Down _ _ -> pure w { wGam = max 4.13 (wGam w - 2) }
  EventKey (SpecialKey KeySpace) Down _ _ -> pure w { wOn = not (wOn w) }
  EventKey (Char c) Down _ _ | c == 's' || c == 'S' -> saveSvg "zero_off_the_line" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. β を 0.5 にすると、ピンクの線は白い線とほとんど同じ幅におさまる。0.6, 0.7, 0.8 と上げると？
-- 2. γ を大きくすると波は小さくなる（|ρ| で割るから）。それでも x を大きくすれば、いつかは √x をこえる。なぜ？
-- 3. 下のグラフの傾きを読もう。β = 0.7 の線が主項 x の線に追いつくことはある？
-- 4. 「誤差が √x くらいにおさまる」ことと「β = 1/2」が同じ意味になるのはなぜか、言葉で説明してみよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let b = 0.7
      g = 14.13
      -- 1 周期（log x が 2π/γ 進む）のあいだの最大値 = 2·x^β/|ρ|
      mx = foldl' (\m i -> let x = 1000 * exp ((i2d i / 4000) * ((2 * pi) / g)) in max m (abs (fakeWave x b g) / x ** b)) 0 [0 .. 4000 :: Int]
      worst = foldl' (\m x -> let xd = i2d x in max m (max (abs (outAt psi01 x - xd) / sqrt xd) (abs (outAt psi01 (x - 1) - xd) / sqrt xd))) 0 [100 .. xmax01]
      big = [ (e, x) | (e, x) <- zip (U.toList err01) (U.toList xs01), x > 1e5 ]
      n5 = foldl' (\m (e, x) -> max m (abs (e + fakePair x 0.5 g) / sqrt x)) 0 big
      n7 = foldl' (\m (e, x) -> max m (abs (e + fakePair x 0.7 g) / sqrt x)) 0 big
  in [ ("波の大きさ：1 周期の最大値 / x^β = 2/|ρ|（誤差 1e-5 未満）", near mx (2 / hypot b g) 1e-5)
     , ("x を 1000 倍にすると、波の大きさは 1000^β 倍（β = 0.5 と 0.7）", near (waveAmp 1e6 0.7 g / waveAmp 1e3 0.7 g) (1000 ** 0.7) 1e-9 && near (waveAmp 1e6 0.5 g / waveAmp 1e3 0.5 g) (sqrt 1000) 1e-9)
     , ("本物：100 ≤ x ≤ 10^6 のすべての整数で |ψ(x) − x| / √x < 1.2（最大 " ++ fmtN worst 3 ++ "）", worst < 1.2 && worst > 0.3)
     , ("にせのゼロ点：x > 10^5 での |誤差| / √x の最大は、β = 0.5 で " ++ fmtN n5 2 ++ "、β = 0.7 で " ++ fmtN n7 2 ++ "（0.7 のほうが大きい）", n7 > n5 && n7 > 1)
     , ("ψ(10) = log 2520（2·3·2·5·7·2·3 = 2520）", near (outAt psi01 10) (log 2520) 1e-12)
     , ("対のゼロ点：β = 1/2 では波は 1 組だけ、β = 0.7 では 0.3 の波が加わる（0.3 の波のほうが小さい）", fakePair 500 0.5 g == fakeWave 500 0.5 g && waveAmp 500 0.3 g < waveAmp 500 0.7 g) ]

-- ==================================================
-- ここから下は「証明の骨組みの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、正確な整数は Integer、描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（黒板：深い緑の地、チョークの白・黄・ピンク・水色）
type RGB = (Float, Float, Float)

boardc, chalk, yel, pink, sky, okc, badc, dimc, panelc, linec :: RGB
boardc = (22, 42, 36)                         -- 背景（黒板）
chalk = (238, 238, 228)                       -- 文字（白いチョーク）
yel = (246, 214, 92)
pink = (244, 150, 176)
sky = (136, 204, 232)
okc = (140, 224, 150)
badc = (255, 128, 112)
dimc = (158, 180, 168)
panelc = (30, 56, 48)
linec = (72, 104, 92)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- 黒板と、下に木のふち（p5.js 版の boardBg）
boardBg :: Env -> Picture
boardBg env = Pictures [Color (col boardc) (rectTL 0 0 (envW env) (envH env)), Color (makeColorI 96 74 52 255) (rectTL 0 (envH env - 6) (envW env) 6)]

-- clampv(v, a, b)：はさむ（NaN なら a に戻す）
clampv :: Double -> Double -> Double -> Double
clampv v a b = if isNaN v then a else if v < a then a else if v > b then b else v

clampF' :: Float -> Float -> Float -> Float
clampF' v a b = if isNaN v then a else if v < a then a else if v > b then b else v

sumOf :: [Double] -> Double                   -- 左から順に足す（JavaScript の for と同じ順番）
sumOf = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

f2 :: Double -> Float                         -- 描くときの Float（NaN は 0）
f2 v = if isFin v then realToFrac v else 0

i2f :: Int -> Float
i2f = fromIntegral

i2d :: Int -> Double
i2d = fromIntegral

-- JavaScript の Math.round（.5 は大きいほうへ）と Math.floor
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

floorI :: Double -> Int
floorI v = if isNaN v || isInfinite v then 0 else floor (clampv v (-1e15) 1e15)

-- Math.max・Math.min と同じく NaN が混じったら NaN
maxN, minN :: Double -> Double -> Double
maxN a b = if isNaN a || isNaN b then 0 / 0 else max a b
minN a b = if isNaN a || isNaN b then 0 / 0 else min a b

-- Math.max(...a)・Math.min(...a)（NaN が混じれば NaN、空なら −∞・+∞）
maxL, minL :: [Double] -> Double
maxL = foldl' maxN (-1 / 0)
minL = foldl' minN (1 / 0)

-- Math.hypot(a, b, …)（JavaScript エンジンと同じ計算：最大で割ってから足す）
hypotJs :: [Double] -> Double
hypotJs xs
  | any isInfinite xs = 1 / 0
  | any isNaN xs = 0 / 0
  | mx == 0 = 0
  | otherwise = sqrt s * mx
  where
    mx = foldl' (\m v -> let a = abs v in if a > m then a else m) 0 xs
    (s, _) = foldl' (\(sm, c) v -> let n = abs v / mx
                                       su = n * n - c
                                       p = sm + su
                                   in (p, (p - sm) - su)) (0, 0) xs

hypot :: Double -> Double -> Double
hypot a b = hypotJs [a, b]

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

-- リストの i 番目を f で変える
modifyAt :: Int -> (a -> a) -> [a] -> [a]
modifyAt i f xs = [if k == i then f x else x | (k, x) <- zip [0 ..] xs]

setAt :: Int -> a -> [a] -> [a]
setAt i v = modifyAt i (const v)

-- 長さ n までに（古いものから捨てる。p5.js 版の push → shift）
pushCap :: Int -> a -> [a] -> [a]
pushCap n v xs = let ys = xs ++ [v] in if length ys > n then drop (length ys - n) ys else ys

-- いちばん小さい値の番号（同点なら小さい番号）
argMin :: [Double] -> Int
argMin xs = fst (foldl' (\(bi, bv) (i, v) -> if v < bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))

-- 1 次元の配列の i 番目（なければ 0）
outAt :: U.Vector Double -> Int -> Double
outAt v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

vec :: [Double] -> U.Vector Double
vec = U.fromList

-- 数を書く（p5.js 版の fmtN：toFixed(d)、"-0.00" は "0.00" に、マイナスは −。∞ は画面では inf）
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

type V2 = (Double, Double)                    -- 2 次元の点・ベクトル

-- いちばん大きい値の番号（同点なら小さい番号。p5.js 版の argMax）
argMax :: [Double] -> Int
argMax xs = fst (foldl' (\(bi, bv) (i, v) -> if v > bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))

-- JavaScript の a % b（小数でもちょうど。符号は a と同じ）
jsMod :: Double -> Double -> Double
jsMod a b
  | not (isFin a) || isNaN b || b == 0 = 0 / 0
  | isInfinite b = a
  | abs a < abs b = a
  | otherwise = let ra = toRational a
                    rb = toRational b
                    q = truncate (ra / rb) :: Integer
                in fromRational (ra - rb * fromIntegral q)


-- 文字列を sep でつなぐ（JavaScript の join）
joinWith :: String -> [String] -> String
joinWith sep xs = case xs of
  [] -> ""
  (x : rest) -> x ++ concatMap (sep ++) rest

-- 最後の n 個だけ覚える（新しいものが先頭）。平均は meanOf
pushLast :: Int -> a -> [a] -> [a]
pushLast n v xs = take n (v : xs)

-- リストの要素を全部、今すぐ計算する
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs

-- v.toFixed(d)（マイナスはふつうの -）
toFixedJs :: Int -> Double -> String
toFixedJs d v = map (\c -> if c == '−' then '-' else c) (fmtN v d)
-- ---- 種つきの乱数（同じ種なら毎回同じ列 → 実験をくり返せる。p5.js 版の mulberry32 と同じ）
newtype Rng = Rng Word32

rndOut :: Word32 -> Double
rndOut a =
  let t1 = (a `xor` (a `shiftR` 15)) * (a .|. 1)
      t2 = t1 `xor` (t1 + (t1 `xor` (t1 `shiftR` 7)) * (t1 .|. 61))
  in fromIntegral (t2 `xor` (t2 `shiftR` 14)) / 4294967296

-- 乱数を順に引く計算（p5.js 版で rnd() を呼ぶ順をそのまま書ける）。状態 = いまの乱数の列
newtype R a = R { runR :: Rng -> (a, Rng) }

instance Functor R where
  fmap f (R g) = R (\s -> case g s of (a, !s') -> (f a, s'))
instance Applicative R where

  pure a = R (\s -> (a, s))
  R f <*> R g = R (\s -> case f s of (h, !s1) -> case g s1 of (a, !s2) -> (h a, s2))
instance Monad R where
  R g >>= k = R (\s -> case g s of (a, !s1) -> runR (k a) s1)

-- seedRng(s)：列を種 s から始め直す（0 なら 1）
seedRng :: Int -> R ()
seedRng s = R (\_ -> ((), rngOf s))

rngOf :: Int -> Rng
rngOf s = let w = fromIntegral s :: Word32 in Rng (if w == 0 then 1 else w)

-- 種 s から始めて結果だけ
withSeed :: Int -> R a -> a
withSeed s m = fst (runR m (rngOf s))

-- 乱数の列 g で計算して、(結果, 進んだ列)
runWith :: Rng -> R a -> (a, Rng)
runWith g m = runR m g

-- いまの列を覚えておいて、あとで戻す（p5.js 版の keep = rngState … rngState = keep）
keepRng :: R a -> R a
keepRng m = R (\s -> (fst (runR m s), s))

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\(Rng s) -> let a = s + 0x6d2b79f5 in (rndOut a, Rng a))

-- 別の用事で乱数を使うときは、今の位置を預けて、あとで戻す（p5.js 版の rngPush(s) … rngPop()）
withRngPush :: Int -> R a -> R a
withRngPush s m = R (\g -> (fst (runR m (rngOf s)), g))

rndRange :: Double -> Double -> R Double      -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd

rndInt :: Int -> R Int                        -- 0〜n−1 の整数
rndInt n = fmap (\u -> min (n - 1) (floorI (u * i2d n))) rnd

-- 標準正規分布（ボックス-ミュラー、u = 1 − rnd() なので log(0) にならない）
randn :: R Double
randn = do
  u0 <- rnd
  v <- rnd
  let u = 1 - u0
  pure (sqrt (-2 * log u) * cos (2 * pi * v))

-- n 回くり返して結果を順に集める（1 回ずつ状態を進める）
replicateR :: Int -> R a -> R [a]
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

-- 乱数を使う左たたみ込み（JavaScript の for で状態を書きかえていく計算）
foldlR :: (b -> a -> R b) -> b -> [a] -> R b
foldlR f = go
  where go !acc [] = pure acc
        go !acc (x : xs) = f acc x >>= \a -> go a xs
-- ---- 素数の表（エラトステネスのふるい）と、チェビシェフの関数 ψ(x) = Σ_{p^k ≤ x} log p
sievePrimes :: Int -> U.Vector Int            -- n 以下の素数を小さい順に
sievePrimes n
  | n < 2 = U.empty
  | otherwise = U.filter (\i -> U.unsafeIndex comp i == 0) (U.enumFromN 2 (n - 1))
  where
    comp = runST $ do
      c <- UM.replicate (n + 1) (0 :: Word8)
      let outer i = when (i * i <= n) $ do
            ci <- UM.unsafeRead c i
            when (ci == 0) (inner (i * i) i)
            outer (i + 1)
          inner j i = when (j <= n) (UM.unsafeWrite c j 1 >> inner (j + i) i)
      outer 2
      U.freeze c

-- psi[k] = ψ(k)（k = 0〜n）。Λ(p^k) = log p を足していく
psiTable :: Int -> U.Vector Int -> U.Vector Double
psiTable n pl =
  let lam = runST $ do
        l <- UM.replicate (n + 1) (0 :: Double)
        U.forM_ (U.takeWhile (<= n) pl) $ \p ->
          let lp = log (i2d p)
              go q = when (q <= n) (UM.unsafeWrite l q lp >> go (q * p))
          in go p
        U.freeze l
  in U.scanl' (+) 0 (U.drop 1 lam)
-- ---- グラフの道具：G { 左上 x y, 幅 w, 高さ h, x の範囲 x0〜x1, y の範囲 y0〜y1 }
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }
gX :: G -> Double -> Float
gX g v = gx g + f2 (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g
gY :: G -> Double -> Float
gY g v = gy g + gh g - f2 (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g
-- 枠と目盛り（目盛りの数は有効数字 4 桁）、x 軸と y 軸の名前、y の目盛りの横線
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = plotAxesF g xl yl xt yt (precN 4) (precN 4)
-- 目盛りの書き方を変えるとき（例 \v -> "10^" ++ precN 4 v）
plotAxesF :: G -> String -> String -> [Double] -> [Double] -> (Double -> String) -> (Double -> String) -> Picture
plotAxesF g xl yl xt yt xf yf = Pictures
  [ Color (col panelc) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Color (col linec) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , Pictures [ sayT (xf v) (gX g v) (gy g + gh g + 4) 14 (col dimc) True | v <- xt ]
  , Pictures [ sayRM (yf v) (gx g - 5) (gY g v) 14 (col dimc) | v <- yt ]
  , Color (col linec) (Pictures [ Line [(gx g, gY g v), (gx g + gw g, gY g v)] | v <- yt ])
  , sayR xl (gx g + gw g) (gy g + gh g + 34) 14 (col chalk)
  , say yl (gx g) (gy g - 8) 14 (col chalk) ]
-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w。1 以下は細い線）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> if w <= 1 then Line pts else thickPath w pts
  _ -> Blank
-- 横 xs・縦 ys の曲線（有限の値だけ）
drawCurve :: G -> [Double] -> [Double] -> RGB -> Float -> Picture
drawCurve g xs ys c sw = Color (col c) (polyline sw [ (gX g x, gY g y) | (x, y) <- zip xs ys, isFin y ])
-- 凡例：items = [(色, 名前)]
legend :: Float -> Float -> [(RGB, String)] -> Picture
legend x y items = Pictures
  [ Pictures [ Color (col c) (lineW 3 (x, yy) (x + 18, yy)), sayLM s (x + 26) yy 14 (col chalk) ]
  | (k, (c, s)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]
-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- 矢印（太さ wt、先の大きさ hs。長さ 0.5 以下なら描かない）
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

-- 点線の折れ線
dashPath :: Float -> Float -> Float -> [(Float, Float)] -> Picture
dashPath wt on off pts = Pictures [ dashLine wt x1 y1 x2 y2 on off | ((x1, y1), (x2, y2)) <- zip pts (drop 1 pts) ]

-- 画面の文字は ASCII だけ（∞ や − などは近い ASCII に直す）
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '∞' -> "inf"; '−' -> "-"; '×' -> "x"; '≈' -> "~"; '≤' -> "<="; '≥' -> ">="; '→' -> "->"; '←' -> "<-"
          '·' -> "."; '…' -> "..."; '✓' -> "OK"; '✗' -> "x"; 'π' -> "pi"; 'α' -> "alpha"; 'β' -> "beta"; 'θ' -> "theta"
          'ω' -> "omega"; 'τ' -> "tau"; 'Δ' -> "d"; '°' -> " deg"; '²' -> "^2"; '³' -> "^3"; 'μ' -> "mu"; '±' -> "+-"
          'σ' -> "s"; 'φ' -> "phi"; 'ψ' -> "psi"; 'ε' -> "eps"; 'γ' -> "gamma"; 'λ' -> "lambda"; 'η' -> "eta"
          'Σ' -> "sum "; '√' -> "sqrt"; '≠' -> "!="; '↑' -> "^"; '↓' -> "v"; '≪' -> "<<"; '⇔' -> "<->"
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

-- 左揃え・右揃えで上下は中央（textAlign(LEFT, CENTER)、(RIGHT, CENTER)）
sayLM, sayRM :: String -> Float -> Float -> Float -> Color -> Picture
sayLM s x y size c = say s x (y + size * 0.4) size c
sayRM s x y size c = sayR s x (y + size * 0.4) size c

-- 上が y の文字（textAlign(…, TOP)）。center = True なら中央揃え
sayT :: String -> Float -> Float -> Float -> Color -> Bool -> Picture
sayT s x y size c center = (if center then sayC else say) s x (y + size * 0.85) size c

-- p5.js 版の note(s, x, y, 色, 大きさ)：左揃え・BASELINE（大きさは 14 より小さくしない）
note :: String -> Float -> Float -> RGB -> Float -> Picture
note s x y c sz = say s x y (max 14 sz) (col c)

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

-- パネル（p5.js 版の枠つきの長方形）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Pictures [Color (col panelc) (rectTL x y w h), Color (col linec) (frameTL 1 x y w h)]

-- 左上の見出しと操作の説明（説明は幅に合わせて折り返す）
-- 左上の見出し、操作の説明、右上に確かさの段（[classical] [claimed] [reading]）
hudTitle :: Env -> String -> String -> String -> Picture
hudTitle env t s tier = Pictures (say t 30 38 22 (col chalk) : sayR tier (envW env - 30) 38 15 (col yel)
  : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])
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
drawSelfTest env rs = drawSelfTestAt (envW env - 200) (envH env - 14) rs

drawSelfTestAt :: Float -> Float -> [(String, Bool)] -> Picture
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col okc else col badc)

-- 相対誤差 |a − b| / (|a| + |b|)（差分で勾配を確かめるとき）
relErr :: Double -> Double -> Double
relErr a b = abs (a - b) / max 1e-8 (abs a + abs b)
