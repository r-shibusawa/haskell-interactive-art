-- ============================================
-- 04 直和とテンソル積 【古典】
-- 行列 A と B をななめに並べたものが直和 A ⊕ B、A の各成分を「その数 × B」に置きかえたものがクロネッカー積 A ⊗ B。
-- ランクは、直和で足し算（rank A + rank B）、積で掛け算（rank A × rank B）になる。
-- log を取ると、積のランクが足し算になる：log rank(A ⊗ B) = log rank A + log rank B。
-- → 「log ランク」は、テンソルを作るのにかかる「値段」のように足していける（次の回への入口）。
-- 操作：A / B それぞれのランクを変える（0〜3）　N 数を入れかえる　↑ ↓ コピーの数 n
-- ============================================
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Exception (evaluate)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl', sortBy, transpose)
import Data.Ord (comparing)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32, Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import Data.Ratio (numerator, denominator)

entry04 :: Int
entry04 = 2                                   -- ★ もとになる乱数の大きさ（−entry04 〜 entry04）

data World = World
  { wRa, wRb, wSeed, wCopies :: !Int
  , wA, wB :: Mat }

main :: IO ()
main = runSketch (sketch "89-04 Sum and product" world0)
  { skBack  = col paperC
  , skStart = \_ -> printSelfTest selfTest >> pure world0
  , skStep  = \_ _ w -> pure w
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = remake (World 2 3 11 3 [] [])

remake :: World -> World
remake w =
  let (a, b) = withSeed (wSeed w * 16 + wRa w * 4 + wRb w) ((,) <$> matOfRank 3 3 (wRa w) entry04 <*> matOfRank 3 3 (wRb w) entry04)
  in w { wA = a, wB = b }

draw :: Env -> World -> Picture
draw env w = view env
  ( [ paperBg env
    , hudTitle env "Direct sum and tensor product: ranks add and multiply" "A / B change the rank of A / B (0-3)   N new numbers   Up/Down number of copies n" "[classical]"
    , note ("A   rank " ++ show rA) 40 130 verm 16, drawMat (wA w) 40 142 40 verm
    , note ("B   rank " ++ show rB) 40 310 teal 16, drawMat (wB w) 40 322 40 teal
    , note "Direct sum A (+) B (6 x 6)" 220 130 ink 16
    , drawMatH s 220 142 40 teal (\i j -> if mAt s i j == 0 then Nothing else Just (if i < 3 then (236, 150, 128) else (130, 196, 196)))
    , note ("rank " ++ show rS ++ " = " ++ show rA ++ " + " ++ show rB) 220 410 (if rS == rA + rB then okc else badc) 18
    , note "Kronecker product A (x) B (9 x 9)" 500 130 ink 16
    , drawMat k 500 142 40 plum
    , Color (col ink) (Pictures [ frameTL 2 (500 + i2f j * 120) (142 + i2f i * 120) 120 120 | i <- [0 .. 2 :: Int], j <- [0 .. 2 :: Int] ])
    , note ("rank " ++ show rK ++ " = " ++ show rA ++ " x " ++ show rB) 500 530 (if rK == rA * rB then okc else badc) 18
    , note "Thick box (i, j) holds A[i][j] x B" 500 556 dimc 14
    -- log のグラフ
    , panelBox (px - 20) 100 370 640
    , note "Taking log turns products into sums" px 132 ink 15
    , note "(natural log, log 1 = 0)" px 154 dimc 14 ]
  ++ concat [ [ note (nmB ++ " = " ++ (if r > 0 then fmtN v 3 else "-inf (rank 0)")) px y ink 14
              , Color (col c) (rectTL px (y + 8) (f2 v * unit) 16) ]
              ++ (if b == 2 && rK > 0
                    then [ Color (col verm) (rectTL px (y + 28) (f2 (lg rA) * unit) 8), Color (col teal) (rectTL (px + f2 (lg rA) * unit) (y + 28) (f2 (lg rB) * unit) 8) ]
                    else [])
            | (b, (nmB, v, c, r)) <- zip [0 :: Int ..] bars, let y = by + i2f b * 54 ]
  ++ [ note "Thin strip = log rank A and log rank B joined" px (by + 180) dimc 14
     -- n 個のコピー
     , note ("Tensor product of n copies of A (n = " ++ show n ++ ")") px 420 ink 15
     , note ("rank(A (x) ... (x) A) = " ++ show rA ++ "^" ++ show n ++ " = " ++ show (toInteger rA ^ n)) px 450 verm 18
     , note ("size " ++ show (3 ^ n :: Integer) ++ " x " ++ show (3 ^ n :: Integer)) px 474 dimc 14
     , note ("log rank per copy = " ++ (if rA > 0 then fmtN (log (i2d rA)) 3 else "-inf") ++ " (any n)") px 500 ink 14
     , note "Direct sum of n copies of A" px 550 ink 15
     , note ("rank(A (+) ... (+) A) = " ++ show n ++ " x " ++ show rA ++ " = " ++ show (n * rA)) px 580 teal 18
     , note "Product = 'have both', sum = 'one or other'." px 640 dimc 14
     , note "In log, the product becomes a sum." px 660 dimc 14
     , note ("Direct sum: log(" ++ show rA ++ " + " ++ show rB ++ ") = " ++ (if rS > 0 then fmtN (log (i2d rS)) 3 else "-inf") ++ ".") px 680 dimc 14
     , note ("seed " ++ show (wSeed w)) px 722 dimc 14
     , drawSelfTest env selfTest ] )
  where
    s = dirSumMat (wA w) (wB w)
    k = kronMat (wA w) (wB w)
    rA = rankExact (wA w)
    rB = rankExact (wB w)
    rS = rankExact s
    rK = rankExact k
    n = wCopies w
    px = 900
    unit = 150
    by = 190
    lg r = if r > 0 then log (i2d r) else 0
    bars = [("log rank A", lg rA, verm, rA), ("log rank B", lg rB, teal, rB), ("log rank(A (x) B)", lg rK, plum, rK)]

event :: Env -> Event -> World -> IO World
event _ ev w = case ev of
  EventKey (Char c) Down _ _
    | c == 'a' || c == 'A' -> pure (remake w { wRa = (wRa w + 1) `mod` 4 })
    | c == 'b' || c == 'B' -> pure (remake w { wRb = (wRb w + 1) `mod` 4 })
    | c == 'n' || c == 'N' -> pure (remake w { wSeed = wSeed w + 1 })
  EventKey (SpecialKey KeyUp) Down _ _ -> pure w { wCopies = min 8 (wCopies w + 1) }
  EventKey (SpecialKey KeyDown) Down _ _ -> pure w { wCopies = max 1 (wCopies w - 1) }
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. A でランクを 1 にしよう。A ⊗ B のランクは B のランクと同じになる。9 × 9 の表のどこを見ると分かる？
-- 2. どちらかをランク 0（全部 0）にすると、積は 0、直和はもう片方のランクのまま
-- 3. A ⊕ B は左上と右下にしか数がない。左下・右上が 0 だから、行の独立さがそのまま足される
-- 4. log rank(A ⊗ B) の棒が、A と B の棒をつないだ長さと同じになることを確かめよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let (cases, (a2, b2, c2)) = withSeed 404 $ do
        cs <- mapM (\(a, b) -> (,,,) a b <$> matOfRank 3 3 a 2 <*> matOfRank 3 4 b 2)
                   [ (a, b) | a <- [0 .. 3], b <- [0 .. 3], _ <- [0, 1 :: Int] ]
        abc <- (,,) <$> matOfRank 2 2 2 2 <*> matOfRank 2 2 1 2 <*> matOfRank 2 2 2 2
        pure (cs, abc)
      n = length cases
      okS = and [ rankExact ma == a && rankExact mb == b && rankExact (dirSumMat ma mb) == a + b | (a, b, ma, mb) <- cases ]
      okK = and [ rankExact (kronMat ma mb) == a * b | (a, b, ma, mb) <- cases ]
      okL = and [ near (log (i2d (rankExact (kronMat ma mb)))) (log (i2d a) + log (i2d b)) 1e-12 | (a, b, ma, mb) <- cases, a > 0, b > 0 ]
  in [ ("rank(A ⊕ B) = rank A + rank B（ランク 0〜3 の全部の組 × 2、" ++ show n ++ " 例、正確な整数計算）", okS && n == 32)
     , ("rank(A ⊗ B) = rank A × rank B（同じ " ++ show n ++ " 例）", okK)
     , ("log rank(A ⊗ B) = log rank A + log rank B（誤差 1e-12 以下）", okL)
     , ("(A ⊗ B) ⊗ C = A ⊗ (B ⊗ C)（成分がすべて一致）", matEq (kronMat (kronMat a2 b2) c2) (kronMat a2 (kronMat b2 c2)))
     , ("A を 3 個テンソル積：ランク 2³ = 8、ランク 1 の B なら 1", rankExact (kronMat (kronMat a2 a2) a2) == 8 && rankExact (kronMat (kronMat b2 b2) b2) == 1)
     , ("(A ⊗ B)(C ⊗ C) = (A C) ⊗ (B C)（積と ⊗ は入れかえられる）", matEq (matMul (kronMat a2 b2) (kronMat c2 c2)) (kronMat (matMul a2 c2) (matMul b2 c2))) ]

-- ==================================================
-- ここから下は「テンソルの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 行列とテンソルの成分は Integer（いくらでも大きな整数。p5.js 版の BigInt）で、ランクと行列式は誤差なしで計算する
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（方眼紙：紺のインク、朱色と青緑のしるし）
type RGB = (Float, Float, Float)

type Vec = U.Vector Double                    -- 数の列（画像・ベクトル）

paperC, ink, verm, teal, okc, badc, dimc, panelc, linec, gold, plum, hiC :: RGB
paperC = (246, 244, 236)                      -- 背景（方眼紙）
ink = (24, 40, 72)                            -- 文字（紺）
verm = (214, 69, 40)                          -- 朱色
teal = (22, 130, 132)                         -- 青緑
okc = (30, 126, 88)
badc = (196, 52, 40)
dimc = (104, 114, 132)
panelc = (255, 254, 250)
linec = (203, 212, 222)
gold = (198, 148, 30)
plum = (126, 74, 150)
hiC = (255, 226, 150)                         -- 光らせるマスの色

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- 0〜255 の小数を画素の 1 バイトに（p5.js の pixels と同じく、丸めてはさむ）
w8 :: Double -> Word8
w8 v = if isNaN v then 0 else fromIntegral (max 0 (min 255 (round v :: Int)))

-- 方眼紙の背景（20 px ごとの細い線、100 px ごとに少し濃く。p5.js 版の paperBg）
paperBg :: Env -> Picture
paperBg env = Pictures
  ( Color (col paperC) (rectTL 0 0 (envW env) (envH env))
  : [ Color (colA (if x `mod` 100 == 0 then 150 else 70) linec) (Line [(i2f x, 0), (i2f x, envH env)]) | x <- [0, 20 .. floor (envW env) - 1 :: Int] ]
  ++ [ Color (colA (if y `mod` 100 == 0 then 150 else 70) linec) (Line [(0, i2f y), (envW env, i2f y)]) | y <- [0, 20 .. floor (envH env) - 1 :: Int] ] )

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


-- 長さ n の標準正規分布の列（p5.js 版の randnVec）
randnVec :: Int -> R Vec
randnVec n = fmap (U.fromListN n) (replicateR n randn)

-- ---- 整数の行列の正確な計算（Integer。分数を出さない消去法）
type Mat = [[Integer]]                        -- 整数の行列（行のリスト）

-- 行列の i 行 j 列（なければ 0）
mAt :: Num a => [[a]] -> Int -> Int -> a
mAt m i j = at' (at' m i []) j 0

-- ランク = 消去法で残る段の数。割り算は必ず割り切れるので、誤差はゼロ（p5.js 版の rankExact）
rankExact :: Mat -> Int
rankExact m0 = go m0 0 1 0
  where
    ncol = case m0 of { (r : _) -> length r; [] -> 0 }
    go rows c prev rk
      | c >= ncol || null rows = rk
      | otherwise = case break (\r -> at' r c 0 /= 0) rows of
          (_, []) -> go rows (c + 1) prev rk
          (pre, p : post) ->
            let piv = at' p c 0
                rest = drop 1 pre ++ take 1 pre ++ post      -- JavaScript と同じ行の入れかえ
                upd r = let f = at' r c 0
                        in [ if j <= c then 0 else (v * piv - f * pv) `quot` prev | (j, v, pv) <- zip3 [0 :: Int ..] r p ]
            in go (map upd rest) (c + 1) piv (rk + 1)

-- 正方行列の行列式（p5.js 版の detBig）
detBig :: Mat -> Integer
detBig m0 = if null m0 then 1 else go m0 0 1 1
  where
    go rows c prev sgn = case rows of
      [] -> sgn * prev
      _ -> case break (\r -> at' r c 0 /= 0) rows of
        (_, []) -> 0
        (pre, p : post) ->
          let piv = at' p c 0
              rest = drop 1 pre ++ take 1 pre ++ post
              sgn' = if null pre then sgn else negate sgn
              upd r = let f = at' r c 0
                      in [ if j <= c then 0 else (v * piv - f * pv) `quot` prev | (j, v, pv) <- zip3 [0 :: Int ..] r p ]
          in go (map upd rest) (c + 1) piv sgn'

-- p で割った余りの世界（有限体 F_p）でのランク。p は小さい素数
rankModP :: Mat -> Integer -> Int
rankModP m0 p = go (map (map (`mod` p)) m0) 0 0
  where
    ncol = case m0 of { (r : _) -> length r; [] -> 0 }
    go rows c rk
      | c >= ncol || null rows = rk
      | otherwise = case break (\r -> at' r c 0 /= 0) rows of
          (_, []) -> go rows (c + 1) rk
          (pre, q : post) ->
            let inv = powMod (at' q c 0) (p - 2) p           -- フェルマーの小定理で逆数
                rest = drop 1 pre ++ take 1 pre ++ post
                upd r = let f = (at' r c 0 * inv) `mod` p
                        in if f == 0 then r else zipWith (\v qv -> (v - f * qv) `mod` p) r q
            in go (map upd rest) (c + 1) (rk + 1)

powMod :: Integer -> Integer -> Integer -> Integer
powMod b0 e0 p = go (b0 `mod` p) e0 1
  where go b e acc = if e <= 0 then acc else go (b * b `mod` p) (e `div` 2) (if odd e then acc * b `mod` p else acc)

matMul :: Num a => [[a]] -> [[a]] -> [[a]]
matMul a b = let bt = transposeL b in [ [ foldl' (+) 0 (zipWith (*) r c) | c <- bt ] | r <- a ]

transposeL :: [[a]] -> [[a]]
transposeL = transpose

matEq :: Eq a => [[a]] -> [[a]] -> Bool
matEq = (==)

identMat :: Num a => Int -> [[a]]
identMat n = [ [ if i == j then 1 else 0 | j <- [0 .. n - 1] ] | i <- [0 .. n - 1] ]

-- 直和 A ⊕ B：ななめに並べる
dirSumMat :: Num a => [[a]] -> [[a]] -> [[a]]
dirSumMat a b =
  let ca = length (headOr [] a)
      cb = length (headOr [] b)
  in [ r ++ replicate cb 0 | r <- a ] ++ [ replicate ca 0 ++ r | r <- b ]

-- クロネッカー積 A ⊗ B：A の各成分を「その数 × B」のブロックに置きかえる
kronMat :: Num a => [[a]] -> [[a]] -> [[a]]
kronMat a b = [ [ x * y | x <- ra, y <- rb ] | ra <- a, rb <- b ]

rndSmall :: Int -> R Integer                  -- −a 〜 a の整数
rndSmall a = fmap (\k -> toInteger (k - a)) (rndInt (2 * a + 1))

rndMat :: Int -> Int -> Int -> R Mat          -- 成分が −a 〜 a の R × C 行列（行の順に引く）
rndMat r c a = replicateR r (replicateR c (rndSmall a))

-- ランクがちょうど r の R × C 整数行列（乱数で作り、ランクを確かめて、ちがえば作り直す）
matOfRank :: Int -> Int -> Int -> Int -> R Mat
matOfRank rr cc r a = go (0 :: Int)
  where
    go tries
      | tries >= 200 = do
          m <- rndMat rr cc 0
          pure [ [ if i == j && i < r then 1 else v | (j, v) <- zip [0 ..] row ] | (i, row) <- zip [0 ..] m ]
      | otherwise = do
          m <- if r == 0 then rndMat rr cc 0 else matMul <$> rndMat rr r a <*> rndMat r cc a
          if rankExact m == r then pure m else go (tries + 1)

-- 行列式が 0 でない n × n 整数行列
invertibleMat :: Int -> Int -> R Mat
invertibleMat n a = go (0 :: Int)
  where go tries = if tries >= 200 then pure (identMat n) else do
          m <- rndMat n n a
          if detBig m /= 0 then pure m else go (tries + 1)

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
          '⊗' -> "(x)"; '⊕' -> "(+)"; '⟨' -> "<"; '⟩' -> ">"; 'ᵀ' -> "^T"; '⁴' -> "^4"; '‖' -> "||"; '₂' -> "_2"; '⁻' -> "^-"; '¹' -> "1"
          '≅' -> "~="; '∈' -> " in "; '∑' -> "sum "; '∏' -> "prod "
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

-- 左上の見出し・確かさの札（[classical] など）・操作の説明（説明は幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> String -> Picture
hudTitle env t s tier = Pictures
  ( say t 30 38 22 (col ink) : say tier (30 + textW t 22 + 14) 37 15 (col teal)
  : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ] )

-- p5.js 版の noteC：中央揃え・上下も中央
noteC :: String -> Float -> Float -> RGB -> Float -> Picture
noteC s x y c sz = sayM s x y (max 14 sz) (col c)

-- 行列を方眼に描く（p5.js 版の drawMat）。マスの中身は (大きさ, 書く文字)。
-- mcol = 色、hi i j = 光らせる色（Nothing なら光らせない）、nums = 数字を書くか
drawMatS :: [[(Double, String)]] -> Float -> Float -> Float -> RGB -> (Int -> Int -> Maybe RGB) -> Bool -> Picture
drawMatS m x y cell (cr, cg, cb) hi nums = Pictures (cells ++ txt)
  where
    big = foldl' max 1 [ abs v | r <- m, (v, _) <- r ]
    cells = [ Pictures [ Color (fillOf i j v) (rectTL (x + i2f j * cell) (y + i2f i * cell) cell cell)
                       , Color (col linec) (frameTL 1 (x + i2f j * cell) (y + i2f i * cell) cell cell) ]
            | (i, r) <- zip [0 ..] m, (j, (v, _)) <- zip [0 ..] r ]
    fillOf i j v = case hi i j of
      Just h -> col h
      Nothing -> if v /= 0 then colA (40 + 150 * realToFrac (min 1 (abs v / big))) (cr, cg, cb) else col panelc
    txt = if nums && cell >= 18
            then [ sayM s (x + i2f j * cell + cell / 2) (y + i2f i * cell + cell / 2 + 1) (max 14 (min 15 (cell * 0.5))) (col ink)
                 | (i, r) <- zip [0 ..] m, (j, (_, s)) <- zip [0 ..] r ]
            else []

-- 整数の行列を描く（光らせるマスなし）
drawMat :: [[Integer]] -> Float -> Float -> Float -> RGB -> Picture
drawMat m x y cell c = drawMatS (intCells m) x y cell c (\_ _ -> Nothing) True

-- 整数の行列を描く（光らせるマスあり）
drawMatH :: [[Integer]] -> Float -> Float -> Float -> RGB -> (Int -> Int -> Maybe RGB) -> Picture
drawMatH m x y cell c hi = drawMatS (intCells m) x y cell c hi True

intCells :: [[Integer]] -> [[(Double, String)]]
intCells = map (map (\v -> (fromInteger v, show v)))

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
