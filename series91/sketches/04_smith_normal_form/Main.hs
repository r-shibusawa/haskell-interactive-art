-- ============================================
-- 04 スミス標準形 ─ 【古典】（スミス、1861）
-- 整数の行列に「整数の逆をもつ操作」だけを使う：行（列）を入れかえる、行（列）に別の行（列）の整数倍を足す、符号を変える。
-- どんな整数行列も、これだけで対角形にできて、対角には d_1 | d_2 | …（前の数が次の数を割り切る）が並ぶ。これが単因子。
-- 単因子は操作のしかたによらず決まる。成分を見ただけでは分からない「割り切れ方」が、ここに現れる
-- 操作：スペース 自動で進める / 止める　→ ← 1 手進む・戻る　1〜4 例を選ぶ　N 種つきの乱数で新しい行列　R 最初から　S 画面を保存（SVG）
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

presets4 :: [[[Int]]]
presets4 =                                    -- ★ 例の行列
  [ [[2, 4, 4], [-6, 6, 12], [10, -4, -16]]
  , [[1, 1], [1, 4]]
  , [[4, 0], [0, 6]]
  , [[2, 1, 0, 0], [1, 2, 1, 0], [0, 1, 2, 1], [0, 0, 1, 2]] ]

speed4 :: Int
speed4 = 50                                   -- ★ 自動で進めるときの 1 手のフレーム数

data World = World
  { wMat  :: Mat                              -- もとの行列 M
  , wRes  :: Snf                              -- スミス標準形の計算（途中の手もふくむ）
  , wIdx  :: !Int                             -- 何手目を見ているか
  , wPlay :: !Bool                            -- 自動で進めるか
  , wSeed :: !Int
  , wTest :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "91-04 Smith normal form" world0)
  { skBack  = col paper
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \env _ w ->
      pure (if wPlay w && envFrame env `mod` speed4 == 0 && wIdx w < lastIdx w then w { wIdx = wIdx w + 1 } else w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = load4 (matBig (headOr [] presets4)) (World [] (snfRun [[1]]) 0 True 1 [])

load4 :: Mat -> World -> World
load4 m w = w { wMat = m, wRes = snfRun m, wIdx = 0 }

lastIdx :: World -> Int
lastIdx w = length (snfSteps (wRes w)) - 1

entryGcd :: Mat -> Integer                    -- 全成分の最大公約数
entryGcd m = foldl' gcd 0 (concat m)

draw :: Env -> World -> Picture
draw env w = view env
  ( [ paperBg env
    , hudTitle env "Smith normal form: diagonalize using only integer-invertible operations" "Space: auto play / stop    Right/Left: one step forward/back    1-4: examples    N: new matrix    R: restart    S: save" ["[classical]"]
    , note "original matrix M" 60 128 dimc 14
    , drawMatrix (matStr m0) 70 146 56 40 16 noHi inkAll
    , note ("step " ++ show idx ++ " / " ++ show lst ++ (if done then " (finished)" else "")) (mx - 10) 128 ink 16
    , note (stDesc st) (mx - 10) 156 greenc 18
    , drawMatrix (matStr a) mx my cw ch 24 hiOf inkAll ]
  ++ [ note ("red = changed " ++ rc ++ ", yellow = " ++ rc ++ " used") (mx - 10) (my + i2f n * ch + 36) dimc 14 | stKind st /= 0, not done ]
  ++ [ Color (col linec) (rectTL (mx - 10) (my + i2f n * ch + 52) 420 8)
     , Color (col greenc) (rectTL (mx - 10) (my + i2f n * ch + 52) ((420 * i2f idx) / i2f (max 1 lst)) 8)
     -- 変わらないもの
     , panelBox px 112 320 190
     , note "unchanged by the operations" (px + 16) 138 ink 15
     , note ("gcd of all entries = " ++ bStr (entryGcd a)) (px + 16) 166 greenc 15
     , note ("(at the start: " ++ bStr (entryGcd m0) ++ ")") (px + 16) 188 dimc 14 ]
  ++ (if n == nc then [ note ("|determinant| = " ++ bStr (abs (matDet a))) (px + 16) 220 greenc 15
                      , note ("(at the start: " ++ bStr (abs (matDet m0)) ++ ")") (px + 16) 242 dimc 14 ] else [])
  ++ [ note ("rank = " ++ show (length (snfDivs res))) (px + 16) 274 greenc 15
     -- 結果
     , panelBox px 322 320 210
     , note "elementary divisors (final diagonal)" (px + 16) 348 ink 15 ]
  ++ (if done
        then [ note (joinWith " | " (map bStr (snfDivs res))) (px + 16) 380 greenc 20
             , note "d_1 = gcd of all entries" (px + 16) 412 dimc 14 ]
             ++ [ note "d_1 x ... x d_n = |determinant|" (px + 16) 432 dimc 14 | n == nc ]
             ++ [ note ("U.M.V = D " ++ (if okUV then "OK" else "x") ++ "  det U = " ++ bStr (matDet (snfU res)) ++ ", det V = " ++ bStr (matDet (snfV res))) (px + 16) 462 (if okUV then greenc else redc) 14
                , note "U = the row operations combined" (px + 16) 490 dimc 14
                , note "V = the column operations combined" (px + 16) 510 dimc 14 ]
        else [ note "not finished yet (Right or Space)" (px + 16) 380 dimc 15 ])
  ++ [ panelBox 30 640 1220 124
     , note "Method: move the smallest nonzero entry of the rest to the top left, then clear its row and column by division with remainder (Euclid)." 46 668 ink 14
     , note "If a remainder is left, there is now a smaller entry: move it to the top left and repeat, until it divides everything else." 46 694 ink 14
     , note "Every operation has an integer inverse (swap, add an integer multiple, sign), so the divisibility information is not destroyed." 46 720 greenc 14
     , note "Example 2: no entry is divisible by 3, yet 3 appears as a divisor (05 has more). Example 3 is diagonal but not yet in normal form" 46 746 dimc 14
     , drawSelfTest env (wTest w) ] )
  where
    m0 = wMat w
    res = wRes w
    idx = wIdx w
    lst = lastIdx w
    done = idx == lst
    st = at' (snfSteps res) idx (Step "" m0 0 (-1) (-1))
    a = stA st
    n = length a
    nc = length (headOr [] a)
    cw = if n > 3 then 84 else 100
    ch = if n > 3 then 58 else 70
    mx = 470
    my = 190
    px = 930
    rc = if stKind st == 1 then "row" else "column"
    okUV = matMul (matMul (snfU res) m0) (snfV res) == snfD res
    hiOf i j
      | done = if i == j && matAt a i j /= 0 then Just greenc else Nothing
      | stKind st == 1 = if i == stI st then Just redc else if i == stJ st then Just goldc else Nothing
      | stKind st == 2 = if j == stI st then Just redc else if j == stJ st then Just goldc else Nothing
      | otherwise = Nothing

-- 単因子を仕込んだ 3 × 3 の行列（種つき）
randomMatrix4 :: Int -> Mat
randomMatrix4 seed = withSeed (400 + seed) $ do
  ks <- replicateR 3 (rndInt 6)
  let d = drop 1 (scanl (\cur k -> cur * at' [1, 1, 2, 2, 3, 5] k 1) 1 ks)
  plantedMatrix 3 d 7

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  KSpace -> let pl = not (wPlay w) in pure w { wPlay = pl, wIdx = if pl && wIdx w == lastIdx w then 0 else wIdx w }
  KRight -> pure w { wPlay = False, wIdx = min (lastIdx w) (wIdx w + 1) }
  KLeft -> pure w { wPlay = False, wIdx = max 0 (wIdx w - 1) }
  KChar c | c `elem` "1234" -> pure (load4 (matBig (at' presets4 (fromEnum c - fromEnum '1') [[1]])) w)
          | c == 'n' || c == 'N' -> pure (load4 (randomMatrix4 (wSeed w)) w { wSeed = wSeed w + 1 })
          | c == 'r' || c == 'R' -> pure w { wIdx = 0 }
  k | isSaveKey k -> saveSvg "smith_normal_form" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 例 1 を ← → で 1 手ずつ追い、どの手で「全成分の最大公約数 2」が左上に現れるかを見よう
-- 2. 例 3 の diag(4, 6) は、なぜ標準形ではない？ 完成形の 2 | 12 と、4 × 6 = 2 × 12 を確かめよう
-- 3. 例 4（対角が 2、となりが 1）の単因子は？ 行列式 5 はどこに出る？
-- 4. N で新しい行列を出し、完成する前に d_1（最大公約数）を当てよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let r1 = snfRun (matBig (at' presets4 0 []))
      r3 = snfRun (matBig (at' presets4 2 []))
      r2 = snfRun (matBig [[2, 0], [0, 3]])
      cases = withSeed 91 $ replicateR 30 $ do
        nn <- fmap (2 +) (rndInt 4)
        ks <- replicateR nn (rndInt 7)
        let d = drop 1 (scanl (\cur k -> cur * at' [1, 1, 2, 3, 4, 5, 6] k 1) 1 ks)
        m <- plantedMatrix nn d 12
        pure (nn, d, m)
      chk (nn, d, m) =
        let r = snfRun m
            g0 = entryGcd m
            det0 = abs (matDet m)
            dv = snfDivs r
        in ( matMul (matMul (snfU r) m) (snfV r) == snfD r
           , abs (matDet (snfU r)) == 1 && abs (matDet (snfV r)) == 1
           , and (zipWith (\x y -> y `rem` x == 0) dv (drop 1 dv))
           , product dv == det0
           , dv == map fromIntegral d
           , all (\s -> entryGcd (stA s) == g0 && abs (matDet (stA s)) == det0) (snfSteps r)
           , length (snfSteps r)
           , at' d (nn - 1) 1 > 1 )
      rs = map chk cases
      allOf f = all f rs
      stepsAll = sum [ k | (_, _, _, _, _, _, k, _) <- rs ]
      nontriv = length [ () | (_, _, _, _, _, _, _, t) <- rs, t ]
      mm = matBig [[1, 2, 3], [2, 4, 6]]
      rr = snfRun mm
  in [ ("例 1 の単因子は 2 | 6 | 12、diag(4, 6) → 2 | 12、diag(2, 3) → 1 | 6", snfDivs r1 == [2, 6, 12] && snfDivs r3 == [2, 12] && snfDivs r2 == [1, 6])
     , ("種つきの行列 30 個（2×2〜5×5、単因子が 1 だけでないもの " ++ show nontriv ++ " 個）：U·M·V = D がぴったり", allOf (\(a, _, _, _, _, _, _, _) -> a) && nontriv >= 20)
     , ("det U、det V は ±1（整数の逆をもつ）", allOf (\(_, b, _, _, _, _, _, _) -> b))
     , ("d_i は d_(i+1) を割り切る。積は行列式の絶対値", allOf (\(_, _, c, d, _, _, _, _) -> c && d))
     , ("仕込んだ単因子が、そのまま出てくる", allOf (\(_, _, _, _, e, _, _, _) -> e))
     , ("途中の全部の手（" ++ show stepsAll ++ " 手）で、最大公約数と行列式の絶対値が変わらない", allOf (\(_, _, _, _, _, f, _, _) -> f) && stepsAll > 300)
     , ("正方形でない・ランクが足りない行列でも：[[1,2,3],[2,4,6]] の単因子は 1 だけ（ランク 1）", snfDivs rr == [1] && matMul (matMul (snfU rr) mm) (snfV rr) == snfD rr) ]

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

-- ---- 整数行列（Integer の 2 次元リスト）とスミス標準形
type Mat = [[Integer]]

matBig :: [[Int]] -> Mat
matBig = map (map fromIntegral)

matEye :: Int -> Mat
matEye n = [[if i == j then 1 else 0 | j <- [0 .. n - 1]] | i <- [0 .. n - 1]]

matMul :: Mat -> Mat -> Mat
matMul a b = let bt = transposeM b in [[sum (zipWith (*) r c) | c <- bt] | r <- a]

transposeM :: [[a]] -> [[a]]
transposeM m = case m of
  [] -> []
  ([] : _) -> []
  _ -> map (headOr (error "transposeM")) m : transposeM (map (drop 1) m)

matAt :: Mat -> Int -> Int -> Integer
matAt m i j = at' (at' m i []) j 0

-- 行列式（割り算が必ず割り切れる消去法：バレイスの方法）
matDet :: Mat -> Integer
matDet m0 = go m0 1 1
  where
    go m sign prev = case m of
      [] -> 1
      [[v]] -> sign * v
      (r0 : rest) ->
        let piv = headOr 0 r0
        in if piv == 0
             then case break (\r -> headOr 0 r /= 0) rest of
                    (_, []) -> 0
                    (before, r1 : after) -> go (r1 : before ++ r0 : after) (negate sign) prev
             else let rest' = [ [ (x * piv - headOr 0 r * y) `quot` prev | (x, y) <- zip (drop 1 r) (drop 1 r0) ] | r <- rest ]
                  in go rest' sign piv

-- スミス標準形の 1 手：説明、そのときの行列、種類（0 なし・1 行・2 列）、変わった番号 i、使った番号 j
data Step = Step { stDesc :: String, stA :: Mat, stKind :: !Int, stI, stJ :: !Int }

-- 結果：U·M·V = D、divs = 0 でない単因子、steps = 途中の手
data Snf = Snf { snfD, snfU, snfV :: Mat, snfDivs :: [Integer], snfSteps :: [Step] }

data SS = SS { sA, sU, sV :: Mat, sSteps :: [Step] }   -- 計算の途中（steps は新しい順）

snfRun :: Mat -> Snf
snfRun m0 =
  let nr = length m0
      nc = length (headOr [] m0)
      rec desc kind i j s = s { sSteps = Step desc (sA s) kind i j : sSteps s }
      swapL i j xs = [ if k == i then at' xs j [] else if k == j then at' xs i [] else x | (k, x) <- zip [0 ..] xs ]
      swapC i j = map (\r -> [ if k == i then at' r j 0 else if k == j then at' r i 0 else x | (k, x) <- zip [0 ..] r ])
      addRow i j q xs = let rj = at' xs j [] in [ if k == i then zipWith (\a b -> a + q * b) x rj else x | (k, x) <- zip [0 ..] xs ]
      addCol i j q = map (\r -> let vj = at' r j 0 in [ if k == i then x + q * vj else x | (k, x) <- zip [0 ..] r ])
      rowSwap i j s = rec ("swap rows " ++ show (i + 1) ++ " and " ++ show (j + 1)) 1 i j s { sA = swapL i j (sA s), sU = swapL i j (sU s) }
      colSwap i j s = rec ("swap columns " ++ show (i + 1) ++ " and " ++ show (j + 1)) 2 i j s { sA = swapC i j (sA s), sV = swapC i j (sV s) }
      rowAdd i j q s = rec ("row " ++ show (i + 1) ++ " += " ++ bStr q ++ " x row " ++ show (j + 1)) 1 i j s { sA = addRow i j q (sA s), sU = addRow i j q (sU s) }
      colAdd i j q s = rec ("column " ++ show (i + 1) ++ " += " ++ bStr q ++ " x column " ++ show (j + 1)) 2 i j s { sA = addCol i j q (sA s), sV = addCol i j q (sV s) }
      a s i j = matAt (sA s) i j
      -- 1 回の「左上に運んで消す」。Left = 残りが全部 0、Right (続けるか, 状態)
      sweep t s0 =
        let cands = [ (i, j) | i <- [t .. nr - 1], j <- [t .. nc - 1], a s0 i j /= 0 ]
            best = foldl' (\b (i, j) -> case b of
                                          Nothing -> Just (i, j)
                                          Just (bi, bj) -> if abs (a s0 i j) < abs (a s0 bi bj) then Just (i, j) else b) Nothing cands
        in case best of
             Nothing -> Left s0
             Just (bi, bj) ->
               let s1 = if bi /= t then rowSwap t bi s0 else s0
                   s2 = if bj /= t then colSwap t bj s1 else s1
                   s3 = foldl' (\s i -> if a s i t /= 0 then rowAdd i t (negate (a s i t `quot` a s t t)) s else s) s2 [t + 1 .. nr - 1]
                   s4 = foldl' (\s j -> if a s t j /= 0 then colAdd j t (negate (a s t j `quot` a s t t)) s else s) s3 [t + 1 .. nc - 1]
                   clean = all (\i -> a s4 i t == 0) [t + 1 .. nr - 1] && all (\j -> a s4 t j == 0) [t + 1 .. nc - 1]
                   bads = [ i | i <- [t + 1 .. nr - 1], any (\j -> a s4 i j `rem` a s4 t t /= 0) [t + 1 .. nc - 1] ]
               in if not clean then Right (True, s4)
                  else case bads of
                         [] -> Right (False, s4)
                         (bad : _) -> Right (True, rowAdd t bad 1 s4)
      loopT t s
        | t >= min nr nc = s
        | otherwise =
            let go g st = if g >= 500 then Right st else case sweep t st of
                            Left st' -> Left st'
                            Right (True, st') -> go (g + 1) st'
                            Right (False, st') -> Right st'
            in case go (0 :: Int) s of
                 Left st -> st
                 Right st ->
                   let st' = if a st t t < 0
                               then rec ("change the sign of row " ++ show (t + 1)) 1 t t st { sA = negRow t (sA st), sU = negRow t (sU st) }
                               else st
                   in loopT (t + 1) st'
      negRow t xs = [ if k == t then map negate x else x | (k, x) <- zip [0 ..] xs ]
      s0 = rec "the starting matrix" 0 (-1) (-1) (SS m0 (matEye nr) (matEye nc) [])
      sf = loopT 0 s0
      divs = [ v | i <- [0 .. min nr nc - 1], let v = matAt (sA sf) i i, v /= 0 ]
  in Snf (sA sf) (sU sf) (sV sf) divs (reverse (sSteps sf))

modInv :: Integer -> Integer -> Integer       -- p は素数
modInv a p = powMod (a `mod` p) (p - 2)
  where powMod b e = if e == 0 then 1 else let h = powMod (b * b `mod` p) (e `div` 2) in if odd e then h * b `mod` p else h

-- p を法としたランク（F_p での消去法）
rankModP :: Mat -> Integer -> Int
rankModP m0 p = go (map (map (`mod` p)) m0) (length (headOr [] m0)) 0
  where
    go rows nc c = case rows of
      [] -> 0
      _ | c >= nc -> 0
      _ -> case break (\r -> at' r c 0 /= 0) rows of
             (_, []) -> go rows nc (c + 1)
             (before, pr : after) ->
               let inv = modInv (at' pr c 0) p
                   elim r = let f = at' r c 0 in if f == 0 then r else let ff = (f * inv) `mod` p in zipWith (\x y -> (x - ff * y) `mod` p) r pr
               in 1 + go (map elim (before ++ after)) nc (c + 1)

-- ふつうの（有理数での）ランク：分数を使わない消去法
rankQ :: Mat -> Int
rankQ m0 = go m0 (length (headOr [] m0)) 0
  where
    go rows nc c = case rows of
      [] -> 0
      _ | c >= nc -> 0
      _ -> case break (\r -> at' r c 0 /= 0) rows of
             (_, []) -> go rows nc (c + 1)
             (before, pr : after) ->
               let g = at' pr c 0
                   elim r = let f = at' r c 0 in if f == 0 then r else
                              let r1 = zipWith (\x y -> x * g - f * y) r pr
                                  gg = foldl' gcd 0 r1
                              in if gg > 1 then map (`quot` gg) r1 else r1
               in 1 + go (map elim (before ++ after)) nc (c + 1)

-- 単因子が dlist になる n × n の整数行列：対角行列に、整数の逆をもつ操作を mixes 回（乱数を使う）
plantedMatrix :: Int -> [Int] -> Int -> R Mat
plantedMatrix n dlist mixes = foldlR step [[if i == j then fromIntegral (at' dlist i 1) else 0 | j <- [0 .. n - 1]] | i <- [0 .. n - 1]] [1 .. mixes]
  where
    step m _ = do
      i <- rndInt n
      j0 <- rndInt (n - 1)
      q <- rndBetween (-2) 2
      u <- rnd
      let j = if j0 >= i then j0 + 1 else j0
          qq = fromIntegral q
          byRow = u < 0.5
          rj = at' m j []
      pure (if byRow then [ if k == i then zipWith (\a b -> a + qq * b) r rj else r | (k, r) <- zip [0 ..] m ]
            else map (\r -> let vj = at' r j 0 in [ if k == i then x + qq * vj else x | (k, x) <- zip [0 ..] r ]) m)

-- 行列を描く（成分は文字列）。hi i j = うすく塗る色、inkOf i j = 文字の色、sz = 文字の大きさ
drawMatrix :: [[String]] -> Float -> Float -> Float -> Float -> Float -> (Int -> Int -> Maybe RGB) -> (Int -> Int -> RGB) -> Picture
drawMatrix m x y cw ch sz hi inkOf =
  let nr = i2f (length m)
      nc = i2f (length (headOr [] m))
      xr = x + nc * cw
      br = Color (col ink) (Pictures
             [ thickPath 2 [(x - 6, y - 4), (x - 12, y - 4), (x - 12, y + nr * ch + 4), (x - 6, y + nr * ch + 4)]
             , thickPath 2 [(xr + 6, y - 4), (xr + 12, y - 4), (xr + 12, y + nr * ch + 4), (xr + 6, y + nr * ch + 4)] ])
      cells = [ Pictures [ maybe Blank (\c -> Color (colA 60 c) (rectTL (x + i2f j * cw + 2) (y + i2f i * ch + 2) (cw - 4) (ch - 4))) (hi i j)
                         , sayM s (x + i2f j * cw + cw / 2) (y + i2f i * ch + ch / 2) (max 14 (min sz ((cw * 1.4) / max 1 (i2f (length s))))) (col (inkOf i j)) ]
              | (i, row) <- zip [0 ..] m, (j, s) <- zip [0 ..] row ]
  in Pictures (br : cells)

matStr :: Mat -> [[String]]
matStr = map (map bStr)

noHi :: Int -> Int -> Maybe RGB
noHi _ _ = Nothing

inkAll :: Int -> Int -> RGB
inkAll _ _ = ink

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
