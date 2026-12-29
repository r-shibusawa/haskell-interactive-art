-- ============================================
-- 04 軸はいくつ ─ 相関の表の固有値は、大きい順に並べると必ず下り坂になる。でたらめなデータでも、1 番目は 1 より大きく出る。
-- 平行分析：同じ人数・同じことばの数の「でたらめなデータ」をたくさん作り、その固有値の上から 5 % の線と、順番ごとにくらべる。上まわっている間だけを軸と数える。
-- 「1 より大きい固有値を数える」だけだと、でたらめなデータにも軸がいくつも見つかってしまう。固有値と主成分分析はシリーズ60。
-- ↑↓ 植えた軸の数（0〜4）　← → 評価の件数　スペース 新しいデータ　A 自動　R 最初から　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', intercalate, sort, sortBy)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

nWord, nulls :: Int                           -- ことばの数、でたらめなデータを作る回数
nWord = 12
nulls = 60

level04 :: Double                             -- ★ くらべる線：でたらめの固有値の 95 % がこれより下
level04 = 0.95

-- k 本の軸をもつ合成の評価 n 件（ことば i は軸 i mod k だけにつながる）
genData :: Int -> Int -> R Mat
genData k n = fmap build (randnV (n * step1))
  where
    ka = max 1 k
    step1 = ka + nWord
    lo = U.generate nWord (\i -> if k > 0 then at' [0.8, 0.7, 0.75, 0.65] ((i `div` k) `mod` 4) 0 else 0)
    build z = mat n nWord (\r i -> let l = ix lo i in l * ix z (r * step1 + (if k > 0 then i `mod` k else 0)) + sqrt (1 - l * l) * ix z (r * step1 + ka + i))

eigOf :: Mat -> Vec
eigOf = eVals . eigSym

nullEig :: Int -> Int -> Vec                  -- でたらめなデータ 1 回ぶんの固有値
nullEig n s = eigOf (corrMatrix (withSeed s (genData 0 n)))

lineAt :: V.Vector Vec -> Int -> Double       -- i 番目の固有値の、上から 5 % の線
lineAt list i = at' (sort (map (`ix` i) (V.toList list))) (min (n - 1) (ceilI (level04 * i2d n) - 1)) 0
  where n = V.length list

countAxes :: Vec -> V.Vector Vec -> Int       -- 線を上まわっている間だけ数える
countAxes ev list = length (takeWhile (\i -> ix ev i > lineAt list i) [0 .. U.length ev - 1])

countBig :: Vec -> Int
countBig = U.length . U.filter (> 1)

data World = World
  { wK, wN, wSeed :: !Int, wClock :: !Double, wAuto :: !Bool
  , wR, wQ :: !Mat, wEv :: !Vec               -- このデータの相関・でたらめの相関・このデータの固有値
  , wNull :: !(V.Vector Vec) }                -- でたらめなデータの固有値（作った順）

start04 :: World
start04 = begin (World 2 240 4 0 True V.empty V.empty U.empty V.empty)

begin :: World -> World
begin w = w { wClock = 0, wNull = V.empty, wR = r, wQ = q, wEv = eigOf r }
  where r = corrMatrix (withSeed (1000 * wK w + wSeed w) (genData (wK w) (wN w)))
        q = corrMatrix (withSeed (1000 * wK w + wSeed w + 500000) (genData 0 (wN w)))

main :: IO ()
main = runSketch (sketch "105-04 How many axes" start04)
  { skBack  = col paperC
  , skStart = \_ -> printSelfTest selfTest >> pure start04
  , skStep  = \_ dt w -> pure (step (secs dt) w)
  , skDraw  = draw
  , skEvent = event }

step :: Double -> World -> World
step dt w0
  | wAuto w && wClock w > 10 = begin w { wK = (wK w + 1) `mod` 5, wSeed = wSeed w + 1 }
  | otherwise = w
  where
    m = V.length (wNull w0)
    w1 = w0 { wClock = wClock w0 + dt }
    w = if m < nulls && wClock w1 > 1 + i2d m * 0.06 then let !v = nullEig (wN w1) (7000 + wSeed w1 * 97 + m) in w1 { wNull = V.snoc (wNull w1) v } else w1

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "How many axes? Compare with the eigenvalues of random data (parallel analysis)"
      ("up/down: planted axes (" ++ show (wK w) ++ ")   left/right: number of ratings (" ++ show (wN w) ++ ")   space: new data   A: auto " ++ onOff (wAuto w) ++ "   R: restart   S: save")
  , Pictures [ Pictures [ txt 14 c 40 (y - 12) t, sheetBox 40 y (s + 1) (s + 1), heatGrid 41 (y + 1) (s / 12) (s / 12) nWord nWord (\i j -> signCol (ixM m i j * u)) ]
             | (k, c, t, m) <- [(0, inkC, "data with " ++ show (wK w) ++ " planted axes", wR w), (1, dimC, "random data", wQ w)], let y = 140 + k * (s + 62) ]
  , plotAxes g "eigenvalues, largest first" "order" (map i2d [1 .. nWord]) (filter (<= top) [0, 1, 2, 3, 4])
  , Color (col dimC) (dashLine 1.2 (gx g, gY g 1) (gx g + gw g, gY g 1))
  , txtR 14 dimC (gx g + gw g - 6) (gY g 1 - 6) "line at 1"
  , Pictures [ curveA (if k == m - 1 then 220 else 34) slateC 1.3 v | (k, v) <- zip [0 ..] (V.toList (wNull w)) ]
  , if ready then Pictures [ curveA 255 ochreC 3 lineV, if n > 0 then Color (colA 26 plumC) (rectTL (gx g + 1) (gy g + 1) (gX g (i2d n + 0.5) - gx g) (gh g - 2)) else Blank ] else Blank
  , curveA 255 plumC 2.5 (wEv w)
  , Pictures [ dotRing 2 plumC (if ready && i < n then plumC else sheetC) (gX g (i2d i + 1)) (gY g q) 14 | (i, q) <- zip [0 ..] (U.toList (wEv w)) ]
  , legLn plumC x 158 "this data"
  , legLn slateC x 182 ("random (" ++ show m ++ " / " ++ show nulls ++ ")")
  , legLn ochreC x 206 "top 5 % of random"
  , box 0 "planted axes" (show (wK w)) inkC
  , box 1 "parallel analysis" (if ready then show n else "...") (if not ready then dimC else if n == wK w then mossC else badC)
  , box 2 "counting those > 1" (show kb) (if kb == wK w then mossC else badC)
  , para x 512 276 dimC (if wK w == 0 then "Even random data gives several eigenvalues above 1. Trust that alone and you will name axes that do not exist" else "With each added axis, one more eigenvalue rises above the orange line")
  , para x 630 276 dimC "Still no proof of the right number: can you read the axis? Does it come back in other data?"
  , footNote env "Synthetic ratings (12 words). At a 5 % line, random data counts as 1 axis about once in 20"
  , drawSelfTest env selfTest ]
  where
    s = min 250 ((envH env - 260) / 2)
    u = easeIO (wClock w / 0.8)
    m = V.length (wNull w)
    ready = m >= 20
    n = if ready then countAxes (wEv w) (wNull w) else 0
    kb = countBig (wEv w)
    top = max 4.2 (i2d (ceilI (ix (wEv w) 0 + 0.4)))
    g = G (s + 110) 140 (envW env - s - 460) (envH env - 270) 0.4 (i2d nWord + 0.6) 0 top
    curveA a c sw v = Color (colA a c) (polyline sw [ (gX g (i2d i + 1), gY g q) | (i, q) <- zip [0 ..] (U.toList v) ])
    lineV = U.generate nWord (lineAt (wNull w))
    x = envW env - 310
    box k a b c = let y = 236 + k * 84 in Pictures [sheetBox x y 270 70, txt 14 inkC (x + 14) (y + 26) a, txtR 30 c (x + 254) (y + 58) b]

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just KU -> new w { wK = min 4 (wK w + 1) }
  Just KD -> new w { wK = max 0 (wK w - 1) }
  Just KR -> new w { wN = min 480 (wN w * 2) }
  Just KL -> new w { wN = max 30 (wN w `div` 2) }
  Just (KC ' ') -> new w { wSeed = wSeed w + 1 }
  Just (KC 'a') -> pure w { wAuto = not (wAuto w) }
  Just (KC 'r') -> pure start04
  Just (KC 's') -> saveSvg "how_many_axes" env (draw env w) >> pure w
  _ -> pure w
  where new v = pure (if (wK v, wN v, wSeed v) == (wK w, wN w, wSeed w) then w else begin v { wAuto = False })

-- ---------- やってみよう ----------
-- 1. ↓ で植えた軸を 0 にしよう。「1 より大きい」を数えると、いくつと答える？
-- 2. ← で件数を 30 に減らすと、青い線（でたらめ）は平らに近づく？ それとも急になる？
-- 3. 植えた軸 4・件数 30 でスペースをくり返し押そう。答えはいつも当たる？
-- 4. ★ level04 を 0.5（でたらめの中央値）にすると、でたらめなデータに軸が見つかる回数はどうなる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("平行分析の答えは、植えた軸の数 0・1・2・3・4 と同じ（" ++ intercalate "・" (map show ans) ++ "）", ans == [0 .. 4])
  , ("固有値の合計は、ことばの数 12（どのデータでも）", all (\v -> near (U.sum v) (i2d nWord) 1e-8) (got ++ nul))
  , ("でたらめなデータでも、いちばん大きい固有値は必ず 1 より大きい", all (\v -> ix v 0 > 1.05 && ix v (nWord - 1) < 0.95) nul)
  , ("「1 より大きい」を数えると、軸のないデータに 3 本以上見つけてしまう（" ++ show (countBig g0) ++ " 本）", countBig g0 >= 3 && headOr 9 ans == 0)
  , ("件数が少ないほど、でたらめの 1 番目の固有値は大きい（60 件 " ++ fmtN (first few) 2 ++ " > 240 件 " ++ fmtN (first nul) 2 ++ "）", first few > first nul + 0.15)
  , ("くらべる線は順番とともに下がる", and [ lineAt nulV i < lineAt nulV (i - 1) | i <- [1 .. nWord - 1] ]) ]
  where
    nul = [ nullEig 240 (9000 + b) | b <- [0 .. 39] ]
    nulV = V.fromList nul
    got = [ eigOf (corrMatrix (withSeed (4100 + k) (genData k 240))) | k <- [0 .. 4] ]
    g0 = headOr U.empty got
    ans = map (`countAxes` nulV) got
    few = [ nullEig 60 (9500 + b) | b <- [0 .. 19] ]
    first = meanOf . map (`ix` 0)

-- ==================================================
-- ここから下は「感性データの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（植物標本：生成りの台紙、深い苔の緑、黄土、梅紫）
type Vec = U.Vector Double                    -- 数の列

type Mat = V.Vector Vec                       -- 数の表（行のならび）

type RGB = (Float, Float, Float)

paperC :: RGB
paperC = (246, 240, 224)                      -- 台紙

sheetC :: RGB
sheetC = (253, 250, 241)                      -- 標本カード

ruleC :: RGB
ruleC = (208, 198, 172)                       -- けい線

inkC :: RGB
inkC = (40, 48, 38)                           -- 文字

dimC :: RGB
dimC = (104, 106, 88)                         -- うすい文字

mossC :: RGB
mossC = (58, 94, 62)

ochreC :: RGB
ochreC = (190, 128, 34)

plumC :: RGB
plumC = (128, 54, 94)

slateC :: RGB
slateC = (70, 108, 128)

badC :: RGB
badC = (196, 50, 40)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

mixCol :: RGB -> RGB -> Double -> RGB         -- a から b へ t だけ混ぜる
mixCol (a, b, c) (x, y, z) t = (m a x, m b y, m c z)
  where m p q = p + (q - p) * d2f t

signCol :: Double -> RGB                      -- −1〜+1 → 苔の緑（−）・紙の色（0）・梅紫（+）
signCol v = if t < 0 then mixCol sheetC (44, 92, 66) (negate t) else mixCol sheetC (134, 44, 92) t
  where t = clampv v (-1) 1

-- はさむ（NaN なら a に戻す）
clampv :: Double -> Double -> Double -> Double
clampv v a b = if isNaN v then a else if v < a then a else if v > b then b else v

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

d2f :: Double -> Float                        -- 描くときの Float（NaN・∞ は 0）
d2f v = if isFin v then realToFrac v else 0

i2d :: Int -> Double
i2d = fromIntegral

i2f :: Int -> Float
i2f = fromIntegral

ceilI :: Double -> Int
ceilI v = ceiling (clampv v (-1e15) 1e15)

sq :: Double -> Double
sq v = v * v

sum' :: [Double] -> Double                    -- 前から順に足す
sum' = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sum' xs / i2d (length xs)

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

-- 配列の i 番目（なければ 0）
ix :: Vec -> Int -> Double
ix v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

ixM :: Mat -> Int -> Int -> Double            -- 表の i 行 j 列
ixM m i j = maybe 0 (`ix` j) (m V.!? i)

mat :: Int -> Int -> (Int -> Int -> Double) -> Mat   -- nr 行 nc 列の表をつくる
mat nr nc f = V.generate nr (\i -> U.generate nc (f i))

flatM :: Mat -> Vec                           -- 表の中身を 1 列に
flatM = U.concat . V.toList

colM :: Mat -> Int -> Vec                     -- 表の j 列目
colM m j = U.convert (V.map (`ix` j) m)

near :: Double -> Double -> Double -> Bool    -- a と b の差が tol 以内
near a b tol = isFin a && abs (a - b) <= tol

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

-- リストの要素を全部、今すぐ計算する
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs

-- 数を書く（小数 d 桁。"−0.00" は "0.00" に）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "−" else "") ++ (if d > 0 then ip ++ "." ++ fp else ip)
  where
    n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer
    ds = show n
    padded = replicate (d + 1 - length ds) '0' ++ ds
    (ip, fp) = splitAt (length padded - d) padded

-- 有効数字 k 桁の整数 n と 10 の指数 e（|v| ≈ n × 10^(e − k + 1)）
digitsOf :: Int -> Double -> (Integer, Int)
digitsOf k v
  | n1 >= top = (n1 `div` 10, e1 + 1)
  | otherwise = (n1, e1)
  where
    a = toRational (abs v)
    top = 10 ^ k :: Integer
    pick e = (floor (a / (10 ^^ (e - k + 1)) + 1 / 2) :: Integer, e)
    e0 = floor (logBase 10 (abs v)) :: Int
    (n1, e1) = case pick e0 of
      (n, e) | n >= top -> pick (e + 1)
             | n < top `div` 10 -> pick (e - 1)
             | otherwise -> (n, e)

-- 有効数字 k 桁に丸めた数（JavaScript の +v.toPrecision(k)）
roundPrec :: Int -> Double -> Double
roundPrec k v
  | not (isFin v) || v == 0 = 0
  | otherwise = let (n, e) = digitsOf k v in signum v * fromRational (fromIntegral n * 10 ^^ (e - k + 1))

-- 目もりの数字（有効数字 3 桁、小数 2 桁まで。うしろの 0 は書かない）
tickN :: Double -> String
tickN v = if '.' `elem` s then dropEnd (== '.') (dropEnd (== '0') s) else s
  where s = fmtN (roundPrec 3 v) 2
        dropEnd p = reverse . dropWhile p . reverse

secs :: Float -> Double                       -- 1 フレームの長さ（長すぎるときは 0.05 秒で切る）
secs dt = clampv (realToFrac dt) 0 0.05

easeIO :: Double -> Double                    -- なめらかな 0 → 1
easeIO v = t * t * (3 - 2 * t)
  where t = clampv v 0 1

onOff :: Bool -> String
onOff b = if b then "on" else "off"

-- ---- 種つきの乱数（mulberry32。同じ種なら毎回同じ列 → 同じ結果をくり返せる。p5.js 版と同じ列）
-- 状態は 32 ビットの数で、1 回引くごとに決まった数 rngStep だけ進む。だから k 回先の値へ直接とべる
rngStep :: Word32
rngStep = 0x6d2b79f5

seedOf :: Int -> Word32                       -- 種 s → はじめの状態（0 なら 1）
seedOf s = let w = fromIntegral s in if w == 0 then 1 else w

uniAt :: Word32 -> Int -> Double              -- 状態 s から k 番目（0 から数える）の 0〜1 の一様乱数
uniAt s k =
  let a = s + rngStep * fromIntegral (k + 1)
      t1 = (a `xor` (a `shiftR` 15)) * (a .|. 1)
      t2 = t1 `xor` (t1 + (t1 `xor` (t1 `shiftR` 7)) * (t1 .|. 61))
  in fromIntegral (t2 `xor` (t2 `shiftR` 14)) / 4294967296

-- 状態 s から k 番目の標準正規乱数（ボックス–ミュラー法。1 つに一様乱数を 2 つ使う）
gaussAt :: Word32 -> Int -> Double
gaussAt s k = sqrt (-2 * log (1 - uniAt s (2 * k))) * cos (2 * pi * uniAt s (2 * k + 1))

-- 乱数を順に引く計算（p5.js 版で rnd() を呼ぶ順をそのまま書ける）
newtype R a = R { runR :: Word32 -> (a, Word32) }

instance Functor R where
  fmap f (R g) = R (\s -> case g s of (a, !s') -> (f a, s'))

instance Applicative R where
  pure a = R (\s -> (a, s))
  R f <*> R g = R (\s -> case f s of (h, !s1) -> case g s1 of (a, !s2) -> (h a, s2))

instance Monad R where
  R g >>= k = R (\s -> case g s of (a, !s1) -> runR (k a) s1)

withSeed :: Int -> R a -> a                   -- 種 s から始めて結果だけ
withSeed s m = fst (runR m (seedOf s))

randnV :: Int -> R Vec                        -- 標準正規乱数を n 個
randnV n = R (\s -> (U.generate n (gaussAt s), s + 2 * fromIntegral n * rngStep))

-- ---- 統計の小さな道具
dotV :: Vec -> Vec -> Double
dotV a b = U.foldl' (+) 0 (U.zipWith (*) a b)

corrMatrix :: Mat -> Mat                      -- 行 = 評価 1 件、列 = ことば → ことばどうしの相関の表
corrMatrix rows = mat p p (\a b -> if a == b then 1 else let (i, j) = (max a b, min a b) in dotV (cs V.! i) (cs V.! j) / sqrt (ix s i * ix s j))
  where
    n = i2d (V.length rows)
    p = maybe 0 U.length (rows V.!? 0)
    cs = V.generate p (\j -> let { c = colM rows j; m = U.foldl' (\t v -> t + v / n) 0 c } in U.map (subtract m) c)   -- 平均を引いた列
    s = U.generate p (\j -> dotV (cs V.! j) (cs V.! j))

-- ---- 線形代数の小さな道具
data Eig = Eig { eVals :: !Vec, eVecs :: !Mat }   -- 固有値（大きい順）と固有ベクトル（k 行目が k 番目）

-- 対称行列の固有値と固有ベクトル（ヤコビ法：対角の外を 1 つずつ 0 にする回転をくり返す）
eigSym :: Mat -> Eig
eigSym m0 = Eig (U.fromList [ ix fa (j * n + j) | j <- ord ]) (V.fromList (forceList [ signed (U.generate n (\i -> ix fv (i * n + j))) | j <- ord ]))
  where
    n = V.length m0
    ord = sortBy (\i j -> compare (ix fa (j * n + j)) (ix fa (i * n + i)) <> compare i j) [0 .. n - 1]
    -- 向きの約束：絶対値が最大の成分を + に
    signed u = let b = foldl' (\k i -> if abs (ix u i) > abs (ix u k) + 1e-9 then i else k) 0 [1 .. n - 1]
               in if ix u b < 0 then U.map negate u else u
    (fa, fv) = runST $ do
      a <- U.thaw (flatM m0)
      v <- U.thaw (U.generate (n * n) (\k -> if k `quot` n == k `rem` n then 1 else 0))
      sweep a v (0 :: Int)
      (,) <$> U.unsafeFreeze a <*> U.unsafeFreeze v
    sweep a v s = when (s < 60) $ do
      now <- U.freeze a
      let dia = sum' [ sq (ix now (i * n + i)) | i <- [0 .. n - 1] ]
          off = sum' [ sq (ix now (i * n + j)) | i <- [1 .. n - 1], j <- [0 .. i - 1] ]
      when (off > 1e-26 * (dia + 1e-300)) $ do
        forM_ [0 .. n - 2] $ \p -> forM_ [p + 1 .. n - 1] $ \q -> turn a v p q
        sweep a v (s + 1)
    turn a v p q = do
      apq <- M.unsafeRead a (p * n + q)
      when (apq /= 0) $ do
        app <- M.unsafeRead a (p * n + p)
        aqq <- M.unsafeRead a (q * n + q)
        let th = (aqq - app) / (2 * apq)
            t = (if th >= 0 then 1 else -1) / (abs th + sqrt (th * th + 1))
            c = 1 / sqrt (t * t + 1)
            s = t * c
        spin a c s p q n                      -- 列 p と列 q
        spin a c s (p * n) (q * n) 1          -- 行 p と行 q
        spin v c s p q n
    -- i から step おきの n 個と、j から step おきの n 個を、角度 (c, s) で混ぜる
    spin :: M.MVector s Double -> Double -> Double -> Int -> Int -> Int -> ST s ()
    spin m !c !s i j step = go 0
      where go !k = when (k < n) $ do
              x <- M.unsafeRead m (i + k * step)
              y <- M.unsafeRead m (j + k * step)
              M.unsafeWrite m (i + k * step) (c * x - s * y)
              M.unsafeWrite m (j + k * step) (s * x + c * y)
              go (k + 1)

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

unitPos :: Double -> Double -> Double -> Float
unitPos v a b = d2f (clampv ((v - a) / (b - a)) (-0.02) 1.02)

gX, gY :: G -> Double -> Float
gX g v = gx g + unitPos v (gx0 g) (gx1 g) * gw g
gY g v = gy g + gh g - unitPos v (gy0 g) (gy1 g) * gh g

-- カード・題（左上）・横軸の名前（右下）・目もりの数字
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g ttl xl xt yt = Pictures
  [ sheetBox (gx g) (gy g) (gw g) (gh g)
  , Pictures [ txtC 14 dimC (gX g v) (gy g + gh g + 19) (tickN v) | v <- xt ]
  , Pictures [ txtR 14 dimC (gx g - 6) (gY g v + 5) (tickN v) | v <- yt ]
  , txt 14 inkC (gx g) (gy g - 10) ttl
  , txtR 14 dimC (gx g + gw g) (gy g + gh g + 38) xl ]

-- 折れ線。gloss の Line は細いので、太さ w のかわりに少しずつずらして重ねる（太い線は、線分ごとの四角）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) | w > 3.2 -> thickPath w pts
              | otherwise -> Pictures [ Translate dx dy (Line pts) | (dx, dy) <- shifts ]
  _ -> Blank
  where shifts | w <= 1.2 = [(0, 0)]
               | w <= 1.7 = [(0, 0), (0.4, 0.6)]
               | w <= 2.2 = [(-0.5, -0.5), (0.5, -0.5), (0.5, 0.5), (-0.5, 0.5)]
               | otherwise = [ (u, v) | u <- [-0.9, 0, 0.9], v <- [-0.9, 0, 0.9] ]

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env ps = Translate (negate (envW env) / 2) (envH env / 2) (Scale 1 (-1) (Pictures (Color (col paperC) (rectTL 0 0 (envW env) (envH env)) : ps)))

-- 押されたキー（文字は小文字にそろえる。スペースは ' '）
data K = KC Char | KU | KD | KL | KR deriving Eq

keyOf :: Event -> Maybe K
keyOf ev = case ev of
  EventKey (Char c) Down _ _ -> Just (KC (if c >= 'A' && c <= 'Z' then toEnum (fromEnum c + 32) else c))
  EventKey (SpecialKey k) Down _ _ -> case k of
    KeySpace -> Just (KC ' ')
    KeyUp -> Just KU
    KeyDown -> Just KD
    KeyLeft -> Just KL
    KeyRight -> Just KR
    _ -> Nothing
  _ -> Nothing

-- 画面の文字は ASCII だけ
asciiText :: String -> String
asciiText = concatMap (\c -> case c of { '∞' -> "inf"; '−' -> "-"; _ -> [c] })

-- 大きさ sz・色 c の文字。(x, y) は文字の下の線の左はし・まん中・右はし
txt, txtC, txtR :: Float -> RGB -> Float -> Float -> String -> Picture
txt sz c x y s = Translate x y (Scale 1 (-1) (label 0 0 sz (col c) (asciiText s)))
txtC sz c x y s = txt sz c (x - textW s sz / 2) y s
txtR sz c x y s = txt sz c (x - textW s sz) y s

textW :: String -> Float -> Float             -- 文字の幅（だいたい）
textW s size = i2f (length (asciiText s)) * size * 0.72

para :: Float -> Float -> Float -> RGB -> String -> Picture    -- 幅 w で折り返す文（大きさ 14）
para x y w c s = Pictures [ txt 14 c x (y + 20 * i2f i) l | (i, l) <- zip [0 ..] (wrapWords w (words s)) ]

wrapWords :: Float -> [String] -> [String]
wrapWords w = go ""
  where
    go cur [] = [ cur | not (null cur) ]
    go cur (t : ts)
      | null cur = go t ts
      | textW (cur ++ " " ++ t) 14 <= w = go (cur ++ " " ++ t) ts
      | otherwise = cur : go t ts

-- 左上の見出しと操作の説明（3 つの空白で区切った項目ごとに折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (Pictures [ txt 20 inkC (32 + d) 40 t | d <- [0, 0.7] ] : [ txt 14 dimC 32 (64 + 20 * i2f i) l | (i, l) <- zip [0 ..] (go "" (items s)) ])
  where
    items q = case q of
      "" -> []
      _ -> let (a, rest) = cut q in a : items rest
    cut q = case q of
      (' ' : ' ' : ' ' : rest) -> ("", dropWhile (== ' ') rest)
      (c : rest) -> let (a, r) = cut rest in (c : a, r)
      [] -> ("", "")
    go cur [] = [ cur | not (null cur) ]
    go cur (it : its)
      | null cur = go it its
      | textW (cur ++ "    " ++ it) 14 <= envW env - 64 = go (cur ++ "    " ++ it) its
      | otherwise = cur : go it its

footNote :: Env -> String -> Picture
footNote env = txt 14 dimC 32 (envH env - 16)

legSq, legLn, legDot :: RGB -> Float -> Float -> String -> Picture   -- 凡例：四角・線・丸のしるしと名前
legSq c x y s = Pictures [Color (col c) (rectTL x (y - 11) 11 11), txt 14 c (x + 17) y s]
legLn c x y s = Pictures [Color (col c) (rectTL x (y - 7) 16 3), txt 14 c (x + 22) y s]
legDot c x y s = Pictures [Color (col c) (circleAt (x + 5) (y - 5) 11), txt 14 c (x + 17) y s]

circleAt :: Float -> Float -> Float -> Picture -- 中心 (x, y)、直径 d の円
circleAt x y d = Translate x y (disc (max 0 d / 2))

ringAt :: Float -> Float -> Float -> Float -> Picture   -- 直径 d、太さ wt の輪
ringAt x y d wt = Translate x y (ring (max 0 d / 2) wt)

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

sheetBox :: Float -> Float -> Float -> Float -> Picture -- 標本カード（うすい影と、紙の色の四角）
sheetBox x y w h = Pictures [Color (colA 26 (120, 104, 70)) (rectTL (x + 3) (y + 4) w h), Color (col sheetC) (rectTL x y w h), Color (col ruleC) (frameTL 1 x y w h)]

dashLine :: Float -> (Float, Float) -> (Float, Float) -> Picture  -- 点線（線 5、すき間 5）
dashLine wt (x1, y1) (x2, y2) = Pictures [ lineW wt (p s) (p (min l (s + 5))) | l > 0, s <- takeWhile (< l) (iterate (+ 10) 0) ]
  where
    l = dist2 (x1, y1) (x2, y2)
    p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)

-- 色の表：左上 (x, y)、升目 cw × ch、nr 行 nc 列
heatGrid :: Float -> Float -> Float -> Float -> Int -> Int -> (Int -> Int -> RGB) -> Picture
heatGrid x y cw ch nr nc f = Pictures [ Color (col (f i j)) (rectTL (x + i2f j * cw) (y + i2f i * ch) (cw - 1) (ch - 1)) | i <- [0 .. nr - 1], j <- [0 .. nc - 1] ]

-- 縁どりのある円（中心 (x, y)、直径 d、縁の太さ wt）
dotRing :: Float -> RGB -> RGB -> Float -> Float -> Float -> Picture
dotRing wt edge inside x y d = Pictures [Color (col inside) (circleAt x y d), Color (col edge) (ringAt x y d wt)]

-- ---- 自己テストの道具
-- 結果を端末に出す（テストモードでは失敗した項目とまとめの 1 行だけ）
printSelfTest :: [(String, Bool)] -> IO ()
printSelfTest rs = do
  hSetEncoding stdout utf8
  quiet <- lookupEnv "ART_TEST"
  forM_ rs $ \(nm, ok) -> when (quiet == Nothing || not ok) (putStrLn ((if ok then "OK    " else "FAIL  ") ++ nm))
  putStrLn (selfTestLine rs)

selfTestLine :: [(String, Bool)] -> String
selfTestLine rs = "Self-test " ++ (if all snd rs then "OK " else "FAIL ") ++ show (length (filter snd rs)) ++ " / " ++ show (length rs)

drawSelfTest :: Env -> [(String, Bool)] -> Picture   -- 右下に小さく
drawSelfTest env rs = txtR 14 (if all snd rs then mossC else badC) (envW env - 32) (envH env - 16) (selfTestLine rs)
