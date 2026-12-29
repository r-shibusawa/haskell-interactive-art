-- ============================================
-- 01 ことばの相関 ─ 10 組のことばが、どれとどれがいっしょに動くか。相関係数（−1〜+1）を色の表にする。
-- ばらばらの順のままではただの模様。|相関| の大きいものどうしを順につないで（平均連結法の樹形図）並べ替えると、似たことばのかたまりが対角線の上に見えてくる。
-- ことばの左右（あたたかい ↔ つめたい）をどちらにするかは作り手が決めただけ。F でひっくり返すと、色（符号）は変わるが、つながりの強さは変わらない。
-- スペース 並べ替える／ばらす　F いくつかの左右をひっくり返す　マウス 2 つのことばをえらぶ　↑↓ 人数　A 自動　R 最初から　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', nub, sort, sortBy)
import Data.Maybe (fromMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

seed01 :: Int                                 -- ★ データの種
seed01 = 105

-- つなぎ方の木：葉（ことば 1 つ）か、つながり（そのときの |相関| の平均と、2 つの枝）
data Tree = Leaf !Int | Join !Double Tree Tree

leaves :: Tree -> [Int]
leaves t = case t of
  Leaf i -> [i]
  Join _ a b -> leaves a ++ leaves b

linkTree :: Mat -> Tree                       -- 平均連結法：グループどうしの |相関| の平均がいちばん大きい 2 つを、順につなぐ
linkTree r = go [ Leaf i | i <- [0 .. V.length r - 1] ]
  where
    go gs = case gs of
      [] -> Leaf 0
      [t] -> t
      _ -> let (v, i, j) = foldl' better (-1, 0, 1) [ (link a b, p, q) | (p, a) <- zip [0 :: Int ..] gs, (q, b) <- zip [0 ..] gs, q > p ]
               m = Join v (at' gs i (Leaf 0)) (at' gs j (Leaf 0))
           in go [ if k == i then m else g | (k, g) <- zip [0 ..] gs, k /= j ]
    better b@(v, _, _) c@(x, _, _) = if x > v then c else b
    link a b = meanOf [ abs (ixM r p q) | p <- leaves a, q <- leaves b ]

data World = World
  { wN :: !Int, wFlip :: !Vec, wSorted, wAuto :: !Bool, wClock :: !Double
  , wPos :: !Vec                              -- ことばの、いまの位置（0〜9。動いている間は小数）
  , wRows, wCorr :: !Mat, wTree :: !Tree }

orderA :: [Int]                               -- はじめの、ばらばらの順
orderA = withSeed 8 (shuffled 10)

start01 :: World
start01 = analyse (World 30 (U.replicate 10 1) False True 0 (U.replicate 10 0 U.// [ (w, i2d k) | (k, w) <- zip [0 :: Int ..] orderA ]) V.empty V.empty (Leaf 0))

analyse :: World -> World
analyse w = w { wRows = rows, wCorr = r, wTree = linkTree r }
  where rows = V.map (U.zipWith (*) (wFlip w)) (panelRows (makePanel seed01 (wN w)))
        r = corrMatrix rows

wordAt :: World -> Int -> Adj
wordAt w j = if ix (wFlip w) j < 0 then antiOf j else wordOf j

main :: IO ()
main = runSketch (sketch "105-01 Correlations of words" start01)
  { skBack  = col paperC
  , skStart = \_ -> printSelfTest selfTest >> pure start01
  , skStep  = \_ dt w -> pure (step (secs dt) w)
  , skDraw  = draw
  , skEvent = event }

orderNow :: World -> [Int]
orderNow w = if wSorted w then leaves (wTree w) else orderA

step :: Double -> World -> World
step dt w0 = w { wPos = U.accum (\p i -> p + (i - p) * follow 3.2 dt) (wPos w) [ (k, i2d i) | (i, k) <- zip [0 :: Int ..] (orderNow w) ] }
  where
    w1 = w0 { wClock = wClock w0 + dt }
    w = if wAuto w1 && wClock w1 > 7 then w1 { wClock = 0, wSorted = not (wSorted w1) } else w1

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Correlations of words: sorted, the families of similar words appear"
      ("space: sort / scatter   F: flip some words left-right   mouse: choose two words   up/down: people (" ++ show (wN w) ++ " x 12 cups = " ++ show (V.length (wRows w)) ++ " ratings)   A: auto " ++ onOff (wAuto w) ++ "   R: restart   S: save")
  , sheetBox (x - 2) (y - 2) (s + 3) (s + 3)
  , Pictures [ Color (col (signCol (r i j))) (rectTL (x + px j * c) (y + px i * c) (c - 1.5) (c - 1.5)) | i <- ws, j <- ws ]
  , if still then Pictures [ txtC 14 (cellText (r i j)) (x + (px j + 0.5) * c) (y + (px i + 0.5) * c + 5) (fmtN (r i j) 1) | i <- ws, j <- ws, i /= j ] else Blank   -- 動いている間は数字をかくす
  , Pictures [ Pictures [txtR 14 (nameCol i) (x - 10) (y + (px i + 0.5) * c + 5) (nm i), txtUp 43 (nameCol i) (x + (px i + 0.55) * c) (y - 10) (nm i)] | i <- ws ]
  , Color (col inkC) (frameTL 2.4 (x + px b * c - 1) (y + px a * c - 1) (c + 1) (c + 1))
  , if wSorted w then Pictures
      [ Color (colA (255 * al) ochreC) (Pictures [frameTL 4 (x - 1) (y - 1) (n1 * c) (n1 * c), frameTL 4 (x + n1 * c) (y + n1 * c) ((10 - n1) * c) ((10 - n1) * c)])
      , drawTree w (x + s + 14) y c 140 al ] else Blank
  , drawPair w (max 890 (x + s + 190)) 220 a b
  , footNote env "Synthetic ratings: the 10 word pairs are built from 2 hidden axes (finding them: 02-04)"
  , drawSelfTest env selfTest ]
  where
    (x, y) = (140, 200)
    s = min 520 (envH env - 280)
    c = s / 10
    ws = [0 .. 9]
    r = ixM (wCorr w)
    px i = d2f (ix (wPos w) i)
    nm = wGloss . wordAt w
    (mx, my) = mousePos env
    nearest q = foldl' (\m k -> if abs (px k - q) < abs (px m - q) then k else m) 0 [1 .. 9]
    (a, b) = if inBox (mx, my) (x, y, s, s) then (nearest (i2f (floor ((my - y) / c) :: Int)), nearest (i2f (floor ((mx - x) / c) :: Int))) else (5, 6)
    nameCol i | i == a || i == b = badC
              | ix (wFlip w) i < 0 = slateC
              | otherwise = inkC
    still = maximum (0 : [ abs (px k - i2f i) | (i, k) <- zip [0 :: Int ..] (orderNow w) ]) < 0.12
    al = if wAuto w then d2f (clampv ((wClock w - 1.5) * 1.5) 0 1) else 1
    n1 = case wTree w of
      Join _ t _ -> i2f (length (leaves t))
      _ -> 0

-- 樹形図：右へ行くほど |相関| が小さい所でつながる
drawTree :: World -> Float -> Float -> Float -> Float -> Float -> Picture
drawTree w x y c wd al = Pictures
  [ Color (colA (255 * al) mossC) (Pictures (snd (go (wTree w))))
  , if al > 0.5 then Pictures [txt 14 dimC x (y + 10 * c + 20) "|r| 1", txtR 14 dimC (x + wd) (y + 10 * c + 20) "0"] else Blank ]
  where
    at v = x + (1 - d2f v) * wd
    go t = case t of
      Leaf i -> ((at 1, y + (d2f (ix (wPos w) i) + 0.5) * c), [])
      Join v a b ->
        let ((x1, y1), p) = go a
            ((x2, y2), q) = go b
            g = at v
        in ((g, (y1 + y2) / 2), lineW 2 (x1, y1) (g, y1) : lineW 2 (x2, y2) (g, y2) : lineW 2 (g, y1) (g, y2) : p ++ q)

-- えらんだ 2 つのことばの散布図
drawPair :: World -> Float -> Float -> Int -> Int -> Picture
drawPair w x y a b = Pictures
  [ txt 14 inkC x (y - 32) ("up:     " ++ bothOf (wordAt w a))
  , plotAxes g ("across: " ++ bothOf (wordAt w b)) "" [-2, 0, 2] [-2, 0, 2]
  , Pictures [ dotAt g (colA 90 plumC) 6 (ix q b) (ix q a) | (i, q) <- zip [0 :: Int ..] (V.toList (wRows w)), i `mod` st == 0 ]
  , Color (col inkC) (lineW 2 (gX g (-3), gY g (-3 * r)) (gX g 3, gY g (3 * r)))
  , txt 20 (if r < 0 then mossC else plumC) x (y + s + 52) ("correlation r = " ++ fmtN r 2)
  , para x (y + s + 78) (s + 20) dimC
      (if a == b then "A word with itself: always 1" else if abs r > 0.45 then "Strongly linked: one answer nearly tells you the other" else if abs r > 0.2 then "Loosely linked" else "They move almost separately")
  , para x (y + s + 128) (s + 20) dimC "Moving together along a line is no proof of the same meaning" ]
  where
    s = 310
    g = G x y s s (-4.2) 4.2 (-4.2) 4.2
    r = ixM (wCorr w) a b
    st = max 1 (ceilI (i2d (V.length (wRows w)) / 720))

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just (KC ' ') -> pure w { wSorted = not (wSorted w), wAuto = False, wClock = 0 }
  Just (KC 'f') -> pure (analyse w { wFlip = U.imap (\i v -> if i `elem` [1, 4, 5, 8] then negate v else v) (wFlip w) })
  Just KU -> pure (analyse w { wN = min 120 (wN w * 2) })
  Just KD -> pure (analyse w { wN = max 4 (jsRound (i2d (wN w) / 2)) })
  Just (KC 'a') -> pure w { wAuto = not (wAuto w), wClock = 0 }
  Just (KC 'r') -> pure start01
  Just (KC 's') -> saveSvg "adjective_correlation" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. ばらばらの表をしばらく見て、かたまりを予想してから、スペースで並べ替えよう
-- 2. F で左右をひっくり返すと、どの升目の色が入れかわる？ 数の大きさ（絶対値）は変わる？
-- 3. 「落ち着いた」は 2 つのかたまりの両方とつながっている。どちらとは + で、どちらとは − ？
-- 4. ↓ で 4 人まで減らすと、かたまりは同じように見える？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("相関の表は対称、対角は 1、どれも −1〜+1", and [ ixM r i i == 1 && ixM r i j == ixM r j i && abs (ixM r i j) <= 1 | i <- ws, j <- ws ])
  , ("固有値はどれも 0 以上（−1e-9 まで許す）、合計はことばの数 10", U.all (>= -1e-9) ev && near (U.sum ev) 10 1e-9)
  , ("並べ替えても、入っている数の集まりは同じ（場所が変わるだけ）", sort (U.toList (flatM sorted)) == sort (U.toList (flatM r)) && sort od == ws && sorted /= r)
  , ("最後に残る 2 つのかたまりは、植えた 2 組（0〜4 番と 5〜9 番）と同じ", two)
  , ("かたまりの中の |相関| の平均 " ++ fmtN (meanOf win) 2 ++ " は、外の " ++ fmtN (meanOf out) 2 ++ " の 2 倍より大きい", meanOf win > 2 * meanOf out)
  , ("左右をひっくり返すと符号だけが変わる：r → ±r（1e-12 以内）", and [ near (ixM q i j) (ixM r i j * ix fl i * ix fl j) 1e-12 | i <- ws, j <- ws ] && leaves (linkTree q) == od)
  , ("並べ替えると、となりどうしの |相関| の合計がふえる（" ++ fmtN ad0 1 ++ " → " ++ fmtN ad 1 ++ "）", ad > ad0 + 0.5) ]
  where
    ws = [0 .. 9]
    rows = panelRows (makePanel seed01 30)
    r = corrMatrix rows
    t = linkTree r
    ev = eVals (eigSym r)
    od = leaves t
    nth i = at' od i 0
    sorted = mat 10 10 (\i j -> ixM r (nth i) (nth j))
    big k = k < 5
    two = case t of
      Join _ a b -> let { p = map big (leaves a); q = map big (leaves b) } in length p == 5 && length q == 5 && length (nub p) == 1 && length (nub q) == 1 && take 1 p /= take 1 q
      _ -> False
    pairs f = [ abs (ixM r i j) | i <- ws, j <- [0 .. i - 1], (big i == big j) == f ]
    win = pairs True
    out = pairs False
    fl = U.fromList [1, -1, 1, 1, -1, -1, 1, 1, -1, 1]
    q = corrMatrix (V.map (U.zipWith (*) fl) rows)
    ad = sum' [ abs (ixM sorted i (i - 1)) | i <- [1 .. 9] ]
    ad0 = sum' [ abs (ixM r ((i * 3) `mod` 10) (((i - 1) * 3) `mod` 10)) | i <- [1 .. 9] ]

-- ==================================================
-- ここから下は「感性データの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（植物標本：生成りの台紙、深い苔の緑、黄土、梅紫）
type Vec = U.Vector Double                    -- 数の列

type Mat = V.Vector Vec                       -- 数の表（行のならび）

type P2 = (Double, Double)                    -- 平面の点（負荷量なら、軸 1 と軸 2 の目もり）

type Pts = U.Vector P2                        -- 点の列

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

cellText :: Double -> RGB                     -- こい升目の上は白い文字
cellText t = if abs t > 0.55 then sheetC else inkC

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

floorI :: Double -> Int
floorI v = floor (clampv v (-1e15) 1e15)

ceilI :: Double -> Int
ceilI v = ceiling (clampv v (-1e15) 1e15)

-- JavaScript の Math.round（.5 は大きいほうへ）
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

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

pt :: Pts -> Int -> P2                        -- 点の列の i 番目
pt p i = fromMaybe (0, 0) (p U.!? i)

mat :: Int -> Int -> (Int -> Int -> Double) -> Mat   -- nr 行 nc 列の表をつくる
mat nr nc f = V.generate nr (\i -> U.generate nc (f i))

flatM :: Mat -> Vec                           -- 表の中身を 1 列に
flatM = U.concat . V.toList

colM :: Mat -> Int -> Vec                     -- 表の j 列目
colM m j = U.convert (V.map (`ix` j) m)

near :: Double -> Double -> Double -> Bool    -- a と b の差が tol 以内
near a b tol = isFin a && abs (a - b) <= tol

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

-- 目標へ近づく割合（1 秒あたり k の速さ。フレームの長さによらない）
follow :: Double -> Double -> Double
follow k dt = 1 - exp (negate dt * k)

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

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\s -> (uniAt s 0, s + rngStep))

rndInt :: Int -> R Int                        -- 0〜n−1 の整数
rndInt n = fmap (\u -> min (n - 1) (floorI (u * i2d n))) rnd

shuffled :: Int -> R [Int]                    -- 0〜n−1 をでたらめに並べる（後ろから順に入れかえる）
shuffled n = go (n - 1) (U.generate n id)
  where go i a | i <= 0 = pure (U.toList a)
               | otherwise = rndInt (i + 1) >>= \j -> go (i - 1) (a U.// [(i, a U.! j), (j, a U.! i)])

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

-- ---- 合成の評価データ：12 個のカップ × 10 組のことば × 30 人（この教材で決めた模型。人についての事実ではない）
data Adj = Adj { wRomaji, wGloss :: String }     -- 評価のことば：ローマ字と、短い英語の意味

wordsL, antisL :: [Adj]                     -- 左の語と、右の（反対の）語
wordsL =
  [ Adj "atatakai" "warm", Adj "yawarakai" "soft", Adj "shitashimiyasui" "friendly", Adj "soboku" "rustic", Adj "ochitsuita" "calm"
  , Adj "hanayaka" "showy", Adj "koseiteki" "unique", Adj "ugoki-no-aru" "lively", Adj "karoyaka" "airy", Adj "atarashii" "new" ]
antisL =
  [ Adj "tsumetai" "cold", Adj "katai" "hard", Adj "yosoyososhii" "distant", Adj "te-no-konda" "elaborate", Adj "ochitsukanai" "restless"
  , Adj "jimi" "plain", Adj "futsuu" "ordinary", Adj "shizuka" "quiet", Adj "omoomoshii" "heavy", Adj "kofuu" "old" ]

wordOf :: Int -> Adj                        -- i 番目の左の語
wordOf i = at' wordsL i (Adj "?" "?")

antiOf :: Int -> Adj
antiOf i = at' antisL i (Adj "?" "?")

bothOf :: Adj -> String                     -- "atatakai (warm)"
bothOf w = wRomaji w ++ " (" ++ wGloss w ++ ")"

loadT :: Pts                                  -- ★ 植えた答え：軸 1「温かみ」と軸 2「はなやかさ」への負荷量
loadT = U.fromList [(0.85, 0.05), (0.78, -0.05), (0.72, 0.15), (0.66, -0.2), (0.58, -0.45), (0.1, 0.84), (-0.1, 0.74), (0.05, 0.78), (0.35, 0.55), (-0.3, 0.62)]

data Cup = Cup { cForm, cColr, cMat :: !Int } deriving Eq   -- 形 0 丸い・1 まっすぐ・2 角ばった、色 0 淡い・1 深い、素材 0 土もの・1 ガラス

cupOf :: Int -> Cup                           -- カップの番号 0〜11 → 形・色・素材
cupOf o = Cup (o `div` 4) ((o `div` 2) `mod` 2) (o `mod` 2)

-- 植えた答え：12 個のカップの (温かみ, はなやかさ)。それぞれ平均 0・分散 1、たがいに無相関
cupTruth :: Pts
cupTruth = U.generate 12 one
  where
    one o = let Cup f c m = cupOf o
            in ((at' [1, 0, -1] f 0 + 0.8 * at' [1, -1] m 0) / sqrt (2 / 3 + 0.64), (at' [0.5, -1, 0.5] f 0 + at' [-1, 1] c 0) / sqrt (0.5 + 1))

type Panel = V.Vector Mat                     -- 評価の箱：[人][カップ][ことば]

-- 平均 0・分散 1 の連続の目もり。1 件ごとに正規乱数を 12 個使う（軸のずれ 2 個 + ことばだけの分 10 個）
makePanel :: Int -> Int -> Panel
makePanel seed nR = V.generate nR (\r -> V.generate 12 (one r))
  where
    s = seedOf seed
    h = sqrt 0.5
    one r o = U.generate 10 rate
      where
        z k = gaussAt s (12 * (12 * r + o) + k)
        (t0, t1) = pt cupTruth o
        !f0 = h * t0 + h * z 0                -- 共通の軸 = カップの印象（半分）+ その人がそのカップに感じたずれ（半分）
        !f1 = h * t1 + h * z 1
        rate w = let (a, b) = pt loadT w in a * f0 + b * f1 + sqrt (1 - a * a - b * b) * z (2 + w)

panelRows :: Panel -> Mat                     -- 人 × カップの 1 件ずつを縦に積む
panelRows = V.concat . V.toList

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

-- 値 (vx, vy) の位置に直径 d の点
dotAt :: G -> Color -> Float -> Double -> Double -> Picture
dotAt g c d vx vy = Color c (circleAt (gX g vx) (gY g vy) d)

-- ---- 名札の置き場所をさがす道具（重なりがいちばん小さい所へ。乱数なし）
type Box = (Float, Float, Float, Float)       -- 左上 (x, y)、幅、高さ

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

mousePos :: Env -> (Float, Float)             -- p5.js の mouseX, mouseY
mousePos env = let (mx, my) = envMouse env in (mx + envW env / 2, envH env / 2 - my)

inBox :: (Float, Float) -> Box -> Bool
inBox (px, py) (x, y, w, h) = px >= x && px < x + w && py >= y && py < y + h

-- 画面の文字は ASCII だけ
asciiText :: String -> String
asciiText = concatMap (\c -> case c of { '∞' -> "inf"; '−' -> "-"; _ -> [c] })

-- 大きさ sz・色 c の文字。(x, y) は文字の下の線の左はし・まん中・右はし
txt, txtC, txtR :: Float -> RGB -> Float -> Float -> String -> Picture
txt sz c x y s = Translate x y (Scale 1 (-1) (label 0 0 sz (col c) (asciiText s)))
txtC sz c x y s = txt sz c (x - textW s sz / 2) y s
txtR sz c x y s = txt sz c (x - textW s sz) y s

txtUp :: Float -> RGB -> Float -> Float -> String -> Picture   -- 右上がりにかたむけた文字（deg 度）
txtUp deg c x y s = Translate x y (Rotate deg (txt 14 c 0 0 s))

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

circleAt :: Float -> Float -> Float -> Picture -- 中心 (x, y)、直径 d の円
circleAt x y d = Translate x y (disc (max 0 d / 2))

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

sheetBox :: Float -> Float -> Float -> Float -> Picture -- 標本カード（うすい影と、紙の色の四角）
sheetBox x y w h = Pictures [Color (colA 26 (120, 104, 70)) (rectTL (x + 3) (y + 4) w h), Color (col sheetC) (rectTL x y w h), Color (col ruleC) (frameTL 1 x y w h)]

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
