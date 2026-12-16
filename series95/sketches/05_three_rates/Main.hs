-- ============================================
-- 05 3 つの割り切れの速さ ─ 素数 p 1 つあたり、「次数 1 につき p で何回割れるか」の速さを 3 つくらべる。
--   ヴァンデルモンド行列式：1/p　　ドゥワークの級数：d_p = 1/p − 1/p² = (p − 1)/p²　　テータの微分：γ_p = 1/p + 1/p³ + … = p/(p² − 1)
-- どれも最初の項は 1/p。X 以下の素数について（速さ）× log p を足すと、3 本とも log X くらいで増え、差は一定の値に近づく。
-- 【古典】3 つの数列の計算。【読み】どの速さがどの証明のものかは Eto の解説による（ヴァンデルモンド = 原型、d_p = テンソルの証明、γ_p = テータの塔の証明）。
-- 証明の比較は Eto の解説（2026-12-13）による読み方。どちらが優れているかは述べない
-- 操作：← → X を動かす　グラフをドラッグ X　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2, blue, orange)
import Control.Exception (evaluate)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl', sortBy)
import Data.Ord (comparing)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32, Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import Data.Ratio (numerator, denominator, (%))

xMax5 :: Int
xMax5 = 2000                                  -- ★ 素数の上限

pList5 :: [Int]
pList5 = primeListUpTo xMax5

-- 素数の番号ごとの、(速さ)·log p の和（0 番目は 0）
cumV5, cumD5, cumG5 :: U.Vector Double
cumV5 = U.fromList (scanl (+) 0 [ log (i2d p) / i2d p | p <- pList5 ])
cumD5 = U.fromList (scanl (+) 0 [ log (i2d p) * rateD5 p | p <- pList5 ])
cumG5 = U.fromList (scanl (+) 0 [ log (i2d p) * rateG5 p | p <- pList5 ])

-- ドゥワークの速さ d_p と、テータの微分の速さ γ_p
rateD5, rateG5 :: Int -> Double
rateD5 p = i2d (p - 1) / i2d (p * p)
rateG5 p = i2d p / i2d (p * p - 1)

-- 同じ 3 つを分数で（自己テスト用）
frRateV, frRateD, frRateG :: Int -> Rational
frRateV p = fr 1 (fromIntegral p)
frRateD p = fr (fromIntegral (p - 1)) (fromIntegral (p * p))
frRateG p = fr (fromIntegral p) (fromIntegral (p * p - 1))

-- X 以下の素数の個数
countUpTo5 :: Int -> Int
countUpTo5 x = length (takeWhile (<= x) pList5)

-- グラフの線（X = 0, 2, 4, …, 2000）は最初に 1 回だけ作る
curves5 :: ([Double], [Double], [Double], [Double], [Double])
curves5 =
  let xsI = [2, 4 .. xMax5]
      ns = map countUpTo5 xsI
  in ( 0 : map i2d xsI, 0 : map (cumV5 U.!) ns, 0 : map (cumD5 U.!) ns, 0 : map (cumG5 U.!) ns, (0 / 0) : map (log . i2d) xsI )

data World = World { wX :: !Int, wTest :: [(String, Bool)] }

world0 :: World
world0 = World 500 []

main :: IO ()
main = runSketch (sketch "95-05 Three rates" world0)
  { skBack  = col paperc
  , skStart = \_ -> do
      let (a, b, c, d, e) = curves5
      _ <- evaluate (sum (forceList a) + sum (forceList b) + sum (forceList c) + sum (forceList d) + i2d (length (forceList e)))
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \_ _ w -> pure w
  , skDraw  = draw
  , skEvent = event }

plotBox5 :: Env -> G
plotBox5 env = G 80 370 (envW env - 520) (envH env - 370 - 80) 0 (i2d xMax5) 0 8

draw :: Env -> World -> Picture
draw env w = view env
  ( [ paperBg env
    , hudTitle env "Three rates of divisibility: 1/p, d_p = 1/p - 1/p^2, gamma_p = 1/p + 1/p^3 + ..." "<- -> move X    drag on the graph: X    S save (SVG)"
    , tierLine env "[classical] sequences   [reading] d_p = tensor-proof side, gamma_p = theta-tower side, 1/p = prototype of both (per Eto)" ]
  -- 上：小さい素数での 3 つの速さ（棒）
  ++ concat [ let x = bx + i2f k * bw
                  rs = [(rateD5 p, cobalt), (1 / i2d p, ink), (rateG5 p, madder)]
              in [ Color (col c) (rectTL (x + 10 + i2f j * 26) (by - f2 r * bs) 22 (f2 r * bs)) | (j, (r, c)) <- zip [0 :: Int ..] rs ]
                 ++ [ noteC ("p = " ++ show p) (x + 48) (by + 18) ink 14 ]
                 ++ [ noteC ((if j > 0 then "< " else "") ++ fmtN r 3) (x + 48) (by + 34 + 16 * i2f j) c 14 | (j, (r, c)) <- zip [0 :: Int ..] rs ]
            | (k, p) <- zip [0 :: Int ..] small ]
  ++ [ Color (col linec) (Line [(bx, by), (envW env - 80, by)])
     , legend (envW env - 330) 104 [(cobalt, "d_p = (p - 1)/p^2", False), (ink, "1/p", False), (madder, "gamma_p = p/(p^2 - 1)", False)]
     -- 下：X までの和
     , plotAxes g "X" "sum over p <= X of rate x log p" [0, 500, 1000, 1500, 2000] [0, 2, 4, 6, 8]
     , drawCurveXs g yl xs dimc 1.5, drawCurveXs g yd xs cobalt 2.5, drawCurveXs g yv xs ink 2.5, drawCurveXs g yg xs madder 2.5
     , Color (col ink) (Line [(gX g (i2d xs5), gy g), (gX g (i2d xs5), gy g + gh g)])
     , note "thin grey line: log X" (gx g + 16) (gy g + 22) dimc 14
     , panelBox rx ry 370 (envH env - ry - 80)
     , note ("X = " ++ show xs5 ++ " (" ++ show n ++ " primes)") (rx + 16) (ry + 30) ink 18
     , note ("sum d_p log p = " ++ fmtN (cumD5 U.! n) 4) (rx + 16) (ry + 62) cobalt 15
     , note ("sum (1/p) log p = " ++ fmtN (cumV5 U.! n) 4) (rx + 16) (ry + 86) ink 15
     , note ("sum gamma_p log p = " ++ fmtN (cumG5 U.! n) 4) (rx + 16) (ry + 110) madder 15
     , note ("log X = " ++ fmtN (log (i2d xs5)) 4) (rx + 16) (ry + 134) dimc 15
     , note ("gamma - 1/p: " ++ fmtN (cumG5 U.! n - cumV5 U.! n) 4 ++ "   1/p - d: " ++ fmtN (cumV5 U.! n - cumD5 U.! n) 4) (rx + 16) (ry + 164) dimc 14
     , paraP "The gaps between the three curves hardly grow with X (the difference terms have size 1/p^2, and their sum converges). The first-order term 1/p is the same for all three. gamma_p - d_p = (p^2 + p - 1) / (p^2 (p^2 - 1))." (rx + 16) (ry + 194) 338 dimc 14 19
     , drawSelfTest env (wTest w) ] )
  where
    small = [2, 3, 5, 7, 11, 13, 17, 19, 23]
    bx = 80
    bw = (envW env - 160) / i2f (length small)
    by = 270
    bs = 260
    g = plotBox5 env
    (xs, yv, yd, yg, yl) = curves5
    xs5 = wX w
    n = countUpTo5 xs5
    rx = envW env - 400
    ry = 370

setFromMouse5 :: Env -> (Float, Float) -> World -> World
setFromMouse5 env (mx, my) w =
  let g = plotBox5 env
  in if hitBox (mx, my) (gx g) (gy g) (gw g) (gh g)
       then w { wX = max 2 (min xMax5 (jsRound (realToFrac ((mx - gx g) / gw g) * i2d xMax5))) }
       else w

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (MouseButton LeftButton) Down _ pos -> pure (setFromMouse5 env (toP5 env pos) w)
  EventMotion pos | envDown env -> pure (setFromMouse5 env (toP5 env pos) w)
  EventKey (SpecialKey KeyRight) Down _ _ -> pure w { wX = min xMax5 (wX w + 20) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure w { wX = max 2 (wX w - 20) }
  EventKey (Char c) Down _ _
    | c == 's' || c == 'S' -> saveSvg "three_rates" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. p = 2 で 3 つの速さを分数で計算しよう（1/4、1/2、2/3）。p = 23 では？ 差は p が大きいとどうなる？
-- 2. X を動かして、黒い線と log X の差を見よう。ほぼ一定？（メルテンスの評価。シリーズ 91 の 13）
-- 3. γ_p − 1/p = 1/(p(p² − 1))、1/p − d_p = 1/p²。どちらの差が大きい？ グラフの 3 本の間隔と合っている？
-- 4. 速さがちがっても「1 次の項が同じ」なら、X が大きいところでの増え方は同じになる。なぜ？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let ps = primeListUpTo 100
      pI = fromIntegral :: Int -> Integer
      okA = all (\p -> frRateD p < frRateV p && frRateV p < frRateG p) ps
      okB = all (\p -> frRateG p - frRateD p == fr (pI (p * p + p - 1)) (pI (p * p * (p * p - 1)))) ps
      okC = all (\p -> frRateV p - frRateD p == fr 1 (pI (p * p)) && frRateG p - frRateV p == fr 1 (pI (p * (p * p - 1)))) ps
      okD = all (\p -> let s = sum [ fr 1 (pI p ^ e) | e <- [1, 3 .. 9 :: Int] ]   -- 1/p + 1/p³ + … + 1/p⁹
                       in frRateG p - s == frRateG p * fr 1 (pI p ^ (10 :: Int))) ps
      n = length pList5
      cd = cumD5 U.! n
      cv = cumV5 U.! n
      cg = cumG5 U.! n
  in [ ("p < 100 の " ++ show (length ps) ++ " 個の素数で d_p < 1/p < γ_p（分数で正確に）", length ps == 25 && okA)
     , ("γ_p − d_p = (p² + p − 1) / (p²(p² − 1))（分数で一致）", okB)
     , ("1/p − d_p = 1/p²、γ_p − 1/p = 1/(p(p² − 1))", okC)
     , ("γ_p −（1/p + 1/p³ + … + 1/p⁹）= γ_p / p¹⁰（等比級数の残りが正確に合う）", okD)
     , ("和は d、1/p、γ の順に大きく、差は小さい（X = 2000：" ++ fmtN cd 3 ++ " < " ++ fmtN cv 3 ++ " < " ++ fmtN cg 3 ++ "）", cd < cv && cv < cg && cg - cd < 1 && n == 303)
     , ("Σ (log p)/p は log X − 2 と log X のあいだ（X = 100, 500, 2000。メルテンスの評価の形）", all (\x -> let k = countUpTo5 x in cumV5 U.! k < log (i2d x) && cumV5 U.! k > log (i2d x) - 2) [100, 500, 2000])
     , ("はじめの状態はそのまま（X = 500）", wX world0 == 500) ]

-- ==================================================
-- ここから下は「読みくらべの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）か、正確な Integer・Rational。描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（二色刷り：あたたかい灰色の紙、黒に近い文字、コバルト = テンソルの証明の側、茜色 = テータの塔の証明の側）
type RGB = (Float, Float, Float)

paperc, ink, cobalt, madder, dimc, panelc, linec, okc, badc :: RGB
paperc = (233, 230, 224)                      -- 背景（紙）
ink = (30, 30, 34)                            -- 文字
cobalt = (0, 71, 171)                         -- テンソルの証明（OpenAI、12 月 11–12 日公開）の色
madder = (176, 40, 52)                        -- テータの塔の証明（Alpöge–Claude、11 月 20 日）の色
dimc = (108, 105, 100)
panelc = (246, 244, 239)
linec = (196, 192, 184)
okc = (36, 118, 80)
badc = (190, 96, 0)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- 0〜255 の小数を画素の 1 バイトに（p5.js の pixels と同じく、丸めてはさむ）
w8 :: Double -> Word8
w8 v = if isNaN v then 0 else fromIntegral (max 0 (min 255 (round v :: Int)))

-- 紙の背景（p5.js 版の paperBg）
paperBg :: Env -> Picture
paperBg env = Color (col paperc) (rectTL 0 0 (envW env) (envH env))

-- 枠だけの長方形（p5.js 版の frameBox）
frameBox :: Float -> Float -> Float -> Float -> Picture
frameBox x y w h = Color (col linec) (frameTL 1 x y w h)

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

-- 数を書く（p5.js 版の fmtN：toFixed(d)、"-0.00" は "0.00" に。∞ は画面では inf）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "-" else "") ++ fixedDigits n d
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


-- a 以上 b 以下の整数（p5.js 版の rndIntIn）
rndIntIn :: Int -> Int -> R Int
rndIntIn a b = fmap (a +) (rndInt (b - a + 1))

-- ---- 整数の道具（ふつうの数で足りる範囲）
isPrimeN :: Int -> Bool
isPrimeN n = n >= 2 && all (\q -> n `mod` q /= 0) (takeWhile (\q -> q * q <= n) [2 ..])

primeListUpTo :: Int -> [Int]
primeListUpTo n = filter isPrimeN [2 .. n]

-- 付値：n が p で何回割れるか（n = 0 は「いくらでも割れる」ので大きな数）
vpInt :: Int -> Int -> Int
vpInt n0 p = let n = abs n0 in if n == 0 then maxBound `div` 2 else go n 0
  where go m v = if m `mod` p == 0 then go (m `div` p) (v + 1) else v

-- v_p(a!) = Σ_e ⌊a / p^e⌋（ルジャンドルの公式）
legendreV :: Int -> Int -> Int
legendreV a p = sum [ a `div` q | q <- takeWhile (<= a) (iterate (* p) p) ]

-- e が奇数の項だけ
legendreOdd :: Int -> Int -> Int
legendreOdd a p = sum [ a `div` q | (e, q) <- zip [1 :: Int ..] (takeWhile (<= a) (iterate (* p) p)), odd e ]

intSqrt :: Int -> Int
intSqrt n = let r0 = floor (sqrt (fromIntegral (max 0 n) :: Double)) :: Int
                down r = if r * r > n then down (r - 1) else r
                up r = if (r + 1) * (r + 1) <= n then up (r + 1) else r
            in up (down r0)

-- ---- 正確な計算の道具（Integer と、Integer の分数 Rational。分母はいつも正で、約分してある）
-- p5.js 版の BigInt と [分子, 分母] のかわりに、Haskell の Integer（大きさに上限のない整数）と Rational を使う
fr :: Integer -> Integer -> Rational
fr n d = n % d

frStr :: Rational -> String                   -- 3/4 や 5 のように書く
frStr a = if denominator a == 1 then show (numerator a) else show (numerator a) ++ "/" ++ show (denominator a)

frNum :: Rational -> Double
frNum = fromRational

-- 付値（Integer）。0 は「いくらでも割れる」ので大きな数
vpBig :: Integer -> Integer -> Int
vpBig n0 p = let n = abs n0 in if n == 0 then maxBound `div` 2 else go n 0
  where go m v = if m `mod` p == 0 then go (m `div` p) (v + 1) else v

-- 分数の付値（分母が p で割れると負）
vpFr :: Rational -> Integer -> Int
vpFr a p = vpBig (numerator a) p - vpBig (denominator a) p

factorialB :: Int -> Integer
factorialB n = product [1 .. fromIntegral n]

-- b^e mod m（くり返し 2 乗）
modPowB :: Integer -> Integer -> Integer -> Integer
modPowB b0 e0 m = go (b0 `mod` m) e0 1
  where go b e r = if e <= 0 then r `mod` m else go (b * b `mod` m) (e `div` 2) (if odd e then r * b `mod` m else r)

-- Integer の行列式（分数を使わないバレイスの消去法）
detB :: [[Integer]] -> Integer
detB m0 = go m0 1 1
  where
    go [] _ sgn = sgn
    go [[x]] _ sgn = sgn * x
    go rows prev sgn =
      case break (\r -> headOr 0 r /= 0) rows of
        (_, []) -> 0
        (before, piv : after) ->
          let sgn' = if even (length before) then sgn else negate sgn
              others = before ++ after
              pk = headOr 0 piv
              red r = let rk = headOr 0 r in zipWith (\a b -> (a * pk - rk * b) `div` prev) (drop 1 r) (drop 1 piv)
          in if null others then sgn' * pk else go (map red others) pk sgn'

-- グラム行列（内積の表）
gramB :: [[Integer]] -> [[Integer]]
gramB rows = [ [ sum (zipWith (*) a b) | b <- rows ] | a <- rows ]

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
  , sayR xl (gx g + gw g) (gy g + gh g + 34) 14 (col ink)
  , say yl (gx g) (gy g - 8) 14 (col ink) ]
-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w。1 以下は細い線）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> if w <= 1 then Line pts else thickPath w pts
  _ -> Blank
-- arr の i 番目を x = xOf i に。長いときは間引いて 800 点まで
drawCurveX :: G -> [Double] -> Color -> Float -> (Int -> Double) -> Picture
drawCurveX g arr c sw xOf =
  let n = length arr
      stride = max 1 ((n + 799) `div` 800)
      pts = [ (gX g (xOf i), gY g v) | (i, v) <- zip [0 ..] arr, i `mod` stride == 0, isFin v ]
  in Color c (polyline sw pts)
drawCurve :: G -> [Double] -> RGB -> Float -> Picture
drawCurve g arr c sw = drawCurveX g arr (col c) sw i2d
drawCurveXs :: G -> [Double] -> [Double] -> RGB -> Float -> Picture
drawCurveXs g arr xs c sw = let xv = U.fromList xs in drawCurveX g arr (col c) sw (\i -> outAt xv i)
-- 凡例：items = [(色, 名前, 点線か)]
legend :: Float -> Float -> [(RGB, String, Bool)] -> Picture
legend x y items = Pictures
  [ Pictures [ Color (col c) (if dsh then dashLine 3 x yy (x + 18) yy 4 3 else lineW 3 (x, yy) (x + 18, yy)), sayLM s (x + 26) yy 14 (col ink) ]
  | (k, (c, s, dsh)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]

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
          'κ' -> "kappa"; 'ϱ' -> "rho"; 'ρ' -> "rho"; 'ℓ' -> "l"; 'Π' -> "prod "; '∏' -> "prod "; '【' -> "["; '】' -> "]"
          'ö' -> "o"; 'é' -> "e"; '⌊' -> "floor("; '⌋' -> ")"; '⁴' -> "^4"; '₂' -> "2"; '“' -> "\""; '”' -> "\""; '’' -> "'"; '–' -> "-"; '—' -> "-"; '　' -> "  "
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

-- 確かさの段のラベル（[classical] [claimed] [reading]）を 1 行で
tierLine :: Env -> String -> Picture
tierLine env s = tierLineAt env s 30 84

tierLineAt :: Env -> String -> Float -> Float -> Picture
tierLineAt env s x y = Pictures [ say ln x (y + 18 * i2f i) 14 (col ink) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - x - 30) 14 s) ]

-- 枠つきのパネル（色を渡すと太い色の枠）
panelBoxC :: Float -> Float -> Float -> Float -> Maybe RGB -> Picture
panelBoxC x y w h mc = case mc of
  Nothing -> panelBox x y w h
  Just c -> Pictures [Color (col panelc) (rectTL x y w h), Color (col c) (frameTL 2 x y w h)]

-- 折り返した段落を描く（左揃え・BASELINE、行の間隔 lead）。次の行の y も返す
para :: String -> Float -> Float -> Float -> RGB -> Float -> Float -> (Picture, Float)
para s x y w c sz lead =
  let ls = wrapText w (max 14 sz) s
  in (Pictures [ say ln x (y + i2f i * lead) (max 14 sz) (col c) | (i, ln) <- zip [0 :: Int ..] ls ], y + i2f (length ls) * lead)

paraP :: String -> Float -> Float -> Float -> RGB -> Float -> Float -> Picture
paraP s x y w c sz lead = fst (para s x y w c sz lead)

-- 中央揃えの note
noteC :: String -> Float -> Float -> RGB -> Float -> Picture
noteC s x y c sz = sayC s x y (max 14 sz) (col c)

-- 点 (mx, my) が長方形の中か
hitBox :: (Float, Float) -> Float -> Float -> Float -> Float -> Bool
hitBox (mx, my) x y w h = mx >= x && mx <= x + w && my >= y && my <= y + h

-- 左上の見出しと操作の説明（説明は幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (say t 30 38 22 (col ink) : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])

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
