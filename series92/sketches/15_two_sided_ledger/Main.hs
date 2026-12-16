-- ============================================
-- 15 両側からはさむ ─ 【主張】（OpenAI の原稿の筋書き）＋【読み】（台帳としての語り方は Eto の解説による）
-- 同じ量「出力 1 つあたりの超過 e(T)」を、2 つの側から評価する、というのがこの議論の筋書き：
--   上から（勘定）：もし線の外にゼロ点があれば、素数での節約 m·log q + m^ξ が、大きさ m·log q を上回る。
--                   余分な桁 A·log q はその差でまかなえてしまうので、余分な桁はただの情報を運べない → e(T) ≤ o(1)
--   下から（構成）：ゼロ点を使わずに、余分な桁が 1 桁あたり c0 = Δ·log q/100 の新しい情報を運ぶテンソルを作る → e(T) ≥ c0·A − o(A)
--   A = ⌊√(log m)⌋ → ∞ なので、両方は同時には成り立たない、と原稿は主張する。
-- このスケッチは式の形と大きさの関係を数で見るだけ（証明は再現しない）。o(1) や o(A) は X → ∞ での話で、小さな数では見えない。
-- 右上の「検証の状況」は 2026-12-16 に読んだ情報。その後に変わっているかもしれない
-- 操作：スペース 次の段へ　← → q　↑ ↓ u（m = q^u）　S 画面を保存（SVG）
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

qlist15 :: [Int]
qlist15 = [3, 5, 7, 11]                       -- ★ 補助の素数 q

delta15, xi15 :: Double
delta15 = 0.5 * (3 / sqrt 10 - 2 / sqrt 5)    -- 11 の Δ ≈ 0.0271
xi15 = 0.00001                                -- ★ ξ = δ/1000（δ = 0.01 のとき）

stages15 :: [String]
stages15 =
  [ "1  tags and digits balance exactly: saving m log q, size m log q"
  , "2  a zero off the line adds an excess m^xi to the saving (m times the window excess of 02)"
  , "3  from above: the excess pays for the extra digits A log q -> they carry no info -> e(T) <= o(1)"
  , "4  from below: a construction without zeros gives e(T) >= c0 A - o(A) (one digit's gain from 11)"
  , "5  as A -> inf, c0 A <= o(1) is impossible -> the assumption (zero off the line) fails, the paper claims" ]

data World = World
  { wQIdx  :: !Int
  , wU     :: !Int                            -- m = q^u
  , wStage :: !Int                            -- 最初は 5 段目（全部そろったところ）。スペースで 1 段目から
  , wAnim  :: !Double
  , wTest  :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "92-15 Two-sided ledger" world0)
  { skBack  = col boardc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \_ _ w -> pure w { wAnim = min 1 (wAnim w + 0.03) }
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World 2 6 4 1 []

-- logM = log m（m = q^u なら u·log q）。全部、自然対数
data Ledger = Ledger { lLq, lLogM :: !Double, lA :: !Int, lC0, lLogSurplus, lSurplus, lExtraCost, lLower :: !Double }

ledgerAt :: Int -> Double -> Ledger
ledgerAt q logM =
  let lq = log (i2d q)
      extraA = floorI (sqrt logM)
      c0 = (delta15 * lq) / 100
  in Ledger lq logM extraA c0 (xi15 * logM) (exp (min 700 (xi15 * logM))) (i2d extraA * lq) (c0 * i2d extraA)

-- 超過 m^ξ が余分な桁 A·log q を上回りはじめる log m（2 分法。A は √(log m) のまま連続にして探す）
crossingLogM :: Int -> Double
crossingLogM q = go (0 :: Int) 10 1e9
  where
    lq = log (i2d q)
    f x = xi15 * x - log (sqrt x * lq)
    go i lo hi | i >= 200 = (lo + hi) / 2
               | otherwise = let mid = (lo + hi) / 2 in if f mid > 0 then go (i + 1) lo mid else go (i + 1) mid hi

draw :: Env -> World -> Picture
draw env w = view env
  ( [ boardBg env
    , hudTitle env "Squeezing from both sides: the same e(T) bounded above and below" "Space next stage   <- -> q   Up/Down u (m = q^u)   S save" "[claimed] outline + [reading] ledger"
    , note (at' stages15 st "") 50 112 yel 16
    , note "saving at primes" x0 (y1 + 20) sky 14
    , Color (col sky) (rectTL (x0 + 130) y1 (mainW * grow 0) 30) ]
  ++ [ sayM "m log q (log q per tag)" (x0 + 130 + mainW / 2) (y1 + 15) 14 (col boardc) | grow 0 > 0.6 ]
  ++ (if st >= 1 then [ Color (col yel) (rectTL (x0 + 130 + mainW + 4) y1 (90 * grow 1) 30) ] ++ [ note "+ m^xi" (x0 + 130 + mainW + 22) (y1 + 20) boardc 14 | grow 1 > 0.6 ] else [])
  ++ [ note "size" x0 (y1 + 66) chalk 14
     , Color (col chalk) (rectTL (x0 + 130) (y1 + 46) (mainW * grow 0) 30) ]
  ++ [ sayM "m log q (m usual digits)" (x0 + 130 + mainW / 2) (y1 + 61) 14 (col boardc) | grow 0 > 0.6 ]
  ++ (if st >= 2 then [ Color (col pink) (rectTL (x0 + 130 + mainW + 4) (y1 + 46) (60 * grow 2) 30) ] ++ [ note "A log q" (x0 + 130 + mainW + 6) (y1 + 66) boardc 14 | grow 2 > 0.6 ] else [])
  ++ [ note "(Bar lengths are schematic: the m log q part is really far longer. The numbers below are true sizes)" x0 (y1 + 100) dimc 14
     , panelBox x0 y2 bw 150
     , note "excess per output e(T) = (J(T+) - H(T) - B_low) / n" (x0 + 16) (y2 + 26) chalk 14
     , Color (col linec) (Line [(ax, ay), (ax + aw, ay)])
     , note "0" (ax - 4) (ay + 20) dimc 14 ]
  ++ (if st >= 2 then [ Color (colA 120 sky) (rectTL ax (ay - 16) (aw * 0.12 * grow 2) 32), note "from above: e(T) <= o(1)" (ax + 4) (ay - 24) sky 14, note "(if a zero is off the line)" (ax + 4) (ay + 36) sky 14 ] else [])
  ++ (if st >= 3 then let xs = ax + aw * 0.55 in [ Color (colA 120 pink) (rectTL xs (ay - 16) ((aw * 0.45 - 4) * grow 3) 32), note "from below: e(T) >= c0 A - o(A)" (xs + 4) (ay - 24) pink 14, note "(construction; no zeros used)" (xs + 4) (ay + 36) pink 14 ] else [])
  ++ (if st >= 4 then let m1 = ax + aw * 0.14
                          m2 = ax + aw * 0.53
                      in [ Color (col yel) (arrowLine 2 (m1 + 60) ay m1 ay 9), Color (col yel) (arrowLine 2 (m2 - 60) ay m2 ay 9), note "no overlap" ((m1 + m2) / 2 - 40) (ay + 5) yel 14 ] else [])
  ++ [ panelBox x0 y3 bw (envH env - y3 - 40) ]
  ++ [ note s (x0 + 16) yy c 14 | (s, c, yy) <- placedNums, yy < envH env - 50 ]
  ++ [ panelBox px py (envW env - px - 30) (envH env - py - 50) ]
  ++ [ note s (px + 14) yy c sz | (s, c, sz, yy) <- placedSt, not (null s), yy < envH env - 60 ]
  ++ [ drawSelfTest env (wTest w) ] )
  where
    q = at' qlist15 (wQIdx w) 7
    u = wU w
    st = wStage w
    led = ledgerAt q (i2d u * log (i2d q))
    anim = f2 (wAnim w)
    grow k = if st > k then 1 else if st == k then anim else 0
    x0 = 50
    mainW = min 520 (envW env - 760)
    y1 = 150
    y2 = y1 + 130
    bw = 130 + mainW + 100
    ax = x0 + 40
    aw = bw - 80
    ay = y2 + 90
    y3 = y2 + 170
    mm = toInteger q ^ u
    cr = crossingLogM q
    nums = [ ("q = " ++ show q ++ ", u = " ++ show u ++ "  ->  m = q^u = " ++ show mm ++ ", log m = " ++ fmtN (lLogM led) 3, chalk)
           , ("size of the usual digits m log q = " ++ toPrecJs 6 (fromInteger mm * lLq led), dimc)
           , ("extra digits A = floor(sqrt(log m)) = " ++ show (lA led) ++ "  ->  A log q = " ++ fmtN (lExtraCost led) 4, pink)
           , ("excess m^xi = " ++ fmtN (lSurplus led) 6 ++ " (xi = " ++ jsNum xi15 ++ ")", yel)
           , ("lower main term c0 A = (Delta log q/100) A = " ++ fmtN (lLower led) 6 ++ "  (c0 = " ++ fmtN (lC0 led) 6 ++ ")", pink)
           , ("here m^xi < A log q; they cross only for log m > " ++ toExpN 3 cr ++ " (self-test)", dimc)
           , ("The proof compares the inequalities as X -> inf; these numbers show the shape", dimc) ]
    placedNums = [ (s, c, y3 + 26 + i2f i * 23) | (i, (s, c)) <- zip [0 :: Int ..] nums ]
    px = x0 + bw + 30
    py = 136
    stText = [ ("Status of checks (read on 2026-12-16)", yel, 15), ("", dimc, 4)
             , ("- The Lean proof of the extended RH,", chalk, 14), ("  per Eto and two other public reports,", chalk, 14)
             , ("  compiles, is accepted by independent", chalk, 14), ("  checkers (leanchecker, lean4lean,", chalk, 14)
             , ("  Comparator), and uses only the 3", chalk, 14), ("  standard axioms", chalk, 14)
             , ("- Eto says he also checked that the", chalk, 14), ("  formal statement matches the textbook", chalk, 14)
             , ("  one, but says he did not check that the", chalk, 14), ("  Lean proof follows the paper step by step", chalk, 14)
             , ("- The general framework of arithmetic", dimc, 14), ("  tensor geometry (evaluating general", dimc, 14)
             , ("  tensors etc.) is outside the Lean check", dimc, 14), ("  (the repository's own description)", dimc, 14)
             , ("- No manuscript is peer reviewed. Expert", pink, 14), ("  opinion is not settled. Things may have", pink, 14)
             , ("  changed since", pink, 14), ("", dimc, 4)
             , ("This sketch does not reproduce the proof:", dimc, 14), ("only the shape of the formulas and small", dimc, 14), ("numbers whose values are fixed", dimc, 14) ]
    placedSt = snd (foldl' (\(yy, acc) (s, c, sz) -> (yy + sz + 8, acc ++ [(s, c, sz, yy)])) (py + 28, []) stText)

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (SpecialKey KeySpace) Down _ _ -> pure w { wStage = (wStage w + 1) `mod` length stages15, wAnim = 0 }
  EventKey (SpecialKey KeyRight) Down _ _ -> pure w { wQIdx = min (length qlist15 - 1) (wQIdx w + 1) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure w { wQIdx = max 0 (wQIdx w - 1) }
  EventKey (SpecialKey KeyUp) Down _ _ -> pure w { wU = min 12 (wU w + 1) }
  EventKey (SpecialKey KeyDown) Down _ _ -> pure w { wU = max 2 (wU w - 1) }
  EventKey (Char c) Down _ _ | c == 's' || c == 'S' -> saveSvg "two_sided_ledger" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. スペースで 5 つの段を順に見よう。「上から」の評価はどの仮定を使い、「下から」の評価は何を使わない？
-- 2. u を上げると m は急に大きくなるが、A = ⌊√(log m)⌋ はなかなか増えない。A = 10 になるのは log m がいくつのとき？
-- 3. 余分な桁の費用 A·log q は、ふつうの桁の大きさ m·log q の何 % ？「余分な桁は大きさのうえではほぼ無料」を数字で確かめよう
-- 4. 05 の「ゼロ点の数 ≤ 極の位数」「f は 0 でない」は、この台帳のどの部分に当たる？（Eto の解説の読み方では、「下から」の評価が「0 でないこと」に当たる）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let okA = and [ a * a <= lLogM led && (a + 1) * (a + 1) > lLogM led | q <- qlist15, u <- [2 .. 12 :: Int], let led = ledgerAt q (i2d u * log (i2d q)), let a = i2d (lA led) ]
      ratios = [ lExtraCost led / lLogM led | u <- [10, 100, 1000, 10000, 100000 :: Int], let led = ledgerAt 7 (i2d u * log 7) ]
      okR = and (zipWith (<) (drop 1 ratios) ratios) && at' ratios 4 1 < 0.01
      l10 = ledgerAt 7 10
      cr = crossingLogM 7
      before = ledgerAt 7 (cr / 2)
      after = ledgerAt 7 (cr * 2)
      led6 = ledgerAt 7 (6 * log 7)
      mm = 7 ** 6 :: Double
      lows = [ lLower (ledgerAt 7 (i2d u * log 7)) | u <- [10, 1000, 100000 :: Int] ]
  in [ ("A = ⌊√(log m)⌋：A² ≤ log m < (A + 1)²（q = 3, 5, 7, 11、u = 2〜12）", okA)
     , ("余分な桁は大きさのうえでほぼ無料：A·log q / log m は u = 10 → 10⁵ で減っていく（" ++ joinWith " → " [ fmtN r 4 | r <- ratios ] ++ "）", okR)
     , ("c0 = Δ·log q/100 > 0、Δ = (1/2)(3/√10 − 2/√5) ≈ 0.0271（q = 7 で c0 = " ++ toFixedJs 6 (lC0 l10) ++ "）", near delta15 0.0271 5e-5 && near (lC0 l10) ((delta15 * log 7) / 100) 1e-15 && lC0 l10 > 0)
     , ("超過 m^ξ と余分な桁 A·log q の逆転：log m = " ++ toExpN 3 cr ++ " の半分では m^ξ のほうが小さく、2 倍では大きい", lLogSurplus before < log (lExtraCost before) && lLogSurplus after > log (lExtraCost after))
     , ("台帳の引き算：(m·log q + m^ξ) − m·log q = m^ξ、m = 7⁶ で m^ξ = " ++ toFixedJs 6 (lSurplus led6), near (mm * lLq led6 + lSurplus led6 - mm * lLq led6) (lSurplus led6) 1e-6 && near (lSurplus led6) (mm ** xi15) 1e-12)
     , ("下からの主な項 c0·A は、m を大きくすると増えていく（u = 10, 10³, 10⁵：" ++ joinWith " → " [ fmtN v 4 | v <- lows ] ++ "）", and (zipWith (<) lows (drop 1 lows))) ]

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

-- v.toPrecision(k)（有効数字 k 桁。とても小さい・大きいときは指数の書き方）
toPrecJs :: Int -> Double -> String
toPrecJs k v
  | not (isFin v) = jsNum v
  | v == 0 = toFixedJs (k - 1) 0
  | otherwise =
      let r = roundPrec k v
          e = floor (logBase 10 (abs r) + 1e-12) :: Int
      in if e < -6 || e >= k then toExpN (k - 1) v else toFixedJs (k - 1 - e) v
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
