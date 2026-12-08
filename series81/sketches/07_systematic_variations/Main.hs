-- ============================================
-- 81-07 組み合わせを全部並べる ─ 正方形の 4 本の辺を「ある・なし」で選ぶと 2⁴ = 16 通り。偶然ではなく「全部」を体系的に並べる作品。
-- 16 通りに 0〜15 の番号をつけ、4 けたの 2 進数の各けたを 1 本の線の「ある・なし」にする（1 けためが上、2 けためが右 …）。
-- 並べ方を 2 進数の順・線の本数の順・グレイコードの順で切り替える。グレイコードの順では、となりどうしで線が 1 本だけ変わる
-- 操作：1 2 3 並べ方 / T 線の種類（辺・中心から角・角の弧）/ ← → 1 つずつ見る / スペース 自動で進める / S 画像を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortBy)
import Data.Ord (comparing)
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32)
import Numeric (floatToDigits, showHex)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import Data.Bits ((.&.), complement, popCount)
orderNames, motifNames :: [String]
orderNames = ["binary order", "by number of lines", "Gray code order"]
motifNames = ["4 sides of a square", "centre to 4 corners", "arcs at 4 corners"]

cellW, gapW, vx, vy :: Float
cellW = 128
gapW = 22
vx = 50
vy = 130

data World = World
  { wOrd   :: !Int                            -- 並べ方 0〜2
  , wMotif :: !Int                            -- 線の種類 0〜2
  , wCur   :: !Int                            -- いま見ている 1 つ（0〜15）
  , wAuto  :: !Bool
  , wTest  :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "81-07 Systematic variations" (World 2 0 0 True []))
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure (World 2 0 0 True selfTest)
  , skStep  = \env _ w -> pure (if wAuto w && envFrame env `mod` 45 == 0 then w { wCur = (wCur w + 1) `mod` 16 } else w)
  , skDraw  = draw
  , skEvent = event }

popcount :: Int -> Int
popcount = popCount

-- 並べ方 k → 0〜15 の並び
sequenceOf :: Int -> [Int]
sequenceOf k = case k of
  1 -> sortBy (\x y -> compare (popcount x, x) (popcount y, y)) [0 .. 15]
  2 -> [ i `xor` (i `shiftR` 1) | i <- [0 .. 15] ]   -- グレイコード：i と i を 1 けた右にずらしたものの「排他的論理和」
  _ -> [0 .. 15]

-- 番号 v（4 けた）の絵：けた b が 1 なら b 番めの線を描く
motifPolys :: Int -> Int -> Double -> Double -> Double -> [[V2]]
motifPolys v m x y s =
  [ p | b <- [0 .. 3], (v `shiftR` b) .&. 1 == 1, let p = one b ]
  where
    c = [(x, y), (x + s, y), (x + s, y + s), (x, y + s)]
    one b = case m of
      0 -> [c !! b, c !! ((b + 1) `mod` 4)]                                     -- 上・右・下・左の辺
      1 -> [(x + s / 2, y + s / 2), c !! b]                                     -- 中心から 左上・右上・右下・左下 の角
      _ -> let (cx, cy) = c !! b                                                -- 角を中心にした四分円
               a0 = i2d b * pi / 2
           in [ (cx + s / 2 * cos a, cy + s / 2 * sin a) | j <- [0 .. 16 :: Int], let a = a0 + i2d j / 16 * (pi / 2) ]

changes :: [Int] -> Int
changes sq = sum [ popcount (a `xor` b) | (a, b) <- zip sq (drop 1 sq) ]

bin4 :: Int -> String
bin4 v = [ if (v `shiftR` b) .&. 1 == 1 then '1' else '0' | b <- [3, 2, 1, 0] ]

pad2 :: Int -> String
pad2 i = let s = show i in replicate (2 - length s) ' ' ++ s

-- 太い線（丸い端）
fatPolys :: Float -> [[V2]] -> Picture
fatPolys wt ps = Pictures [ Pictures (polyline wt q : [ circleAt px py wt | (px, py) <- q ]) | p <- ps, let q = [ (f2 a, f2 b) | (a, b) <- p ] ]

draw :: Env -> World -> Picture
draw env w = view env
  [ paperBoard env
  , hudTitle env "Systematic variations: all 16 on/off sets of 4 lines, in order"
      "1 2 3 order (binary / number of lines / Gray code)   T line type   <- -> step   space auto advance   S save image"
  , Pictures [ Pictures
                 [ Color (if i == cur then makeColorI 255 236 226 255 else col panelc) (rectTL (x - 8) (y - 8) (cellW + 16) (cellW + 16))
                 , Color (col gridc) (frameTL 1 x y cellW cellW)
                 , Color (col ink) (fatPolys 5 (motifPolys (v .&. complement (v `xor` pv)) m (r x) (r y) (r cellW)))
                 , Color (col (if wOrd w == 2 || i == cur then redc else ink)) (fatPolys 5 (motifPolys (v .&. (v `xor` pv)) m (r x) (r y) (r cellW)))   -- 前から増えた線を赤で
                 , memo (pad2 (i + 1) ++ "  " ++ bin4 v ++ " = " ++ show v) x (y + cellW + 22) (if i == cur then redc else dimc) 14 ]
             | i <- [0 .. 15], let x = vx + i2f (i `mod` 4) * (cellW + gapW), let y = vy + i2f (i `div` 4) * (cellW + gapW + 10)
             , let v = at' sq i 0, let pv = at' sq ((i + 15) `mod` 16) 0 ]
  -- ---- 右：いまの 1 つを大きく
  , panelBox rx (vy - 8) 540 300
  , Color (col gridc) (frameTL 1 (rx + 30) (vy + 22) 240 240)
  , Color (col ink) (fatPolys 9 (motifPolys (cv .&. complement (cv `xor` cpv)) m (r (rx + 30)) (r (vy + 22)) 240))
  , Color (col redc) (fatPolys 9 (motifPolys (cv .&. (cv `xor` cpv)) m (r (rx + 30)) (r (vy + 22)) 240))
  , Color (colA 140 redc) (Pictures [ dashPath 3 8 8 [ (f2 a, f2 b) | (a, b) <- p ] | p <- motifPolys (cpv .&. complement cv) m (r (rx + 30)) (r (vy + 22)) 240 ])   -- 前にあって消えた線（点線）
  , memo (show (cur + 1) ++ " / 16") (rx + 300) (vy + 40) ink 18
  , memo ("binary " ++ bin4 cv) (rx + 300) (vy + 76) redc 22
  , memo ("= " ++ show cv ++ " (" ++ show (popcount cv) ++ " lines)") (rx + 300) (vy + 106) ink 16
  , memo ("changed lines: " ++ show (popcount (cv `xor` cpv))) (rx + 300) (vy + 136) ink 16
  , memo "red = added" (rx + 300) (vy + 166) redc 14
  , memo "red dashed = removed" (rx + 300) (vy + 186) redc 14
  , memo ("bits: 1 = " ++ nm 0 ++ "  2 = " ++ nm 1) (rx + 300) (vy + 216) dimc 14
  , memo ("4 = " ++ nm 2 ++ "  8 = " ++ nm 3) (rx + 300) (vy + 236) dimc 14
  , memo ("order: " ++ at' orderNames (wOrd w) "" ++ "   lines: " ++ at' motifNames m "") rx ty ink 17
  , memo "lines changed over one full cycle (16 -> 1)" rx (ty + 36) ink 15
  , Pictures [ memo (at' orderNames k "" ++ ": " ++ show (changes s + popcount (at' s 15 0 `xor` at' s 0 0)) ++ " lines") (rx + 20) (ty + 62 + i2f k * 24) (if k == wOrd w then redc else dimc) 15
             | k <- [0 .. 2], let s = sequenceOf k ]
  , memo "Gray code: i XOR floor(i / 2); neighbours differ in one bit" rx (ty + 150) dimc 14
  , memo "Not chance but 'list them all in order' is also rule-made art" rx (ty + 172) dimc 14
  , drawSelfTest env (wTest w) ]
  where
    r = realToFrac :: Float -> Double
    sq = sequenceOf (wOrd w)
    m = wMotif w
    cur = wCur w
    cv = at' sq cur 0
    cpv = at' sq ((cur + 15) `mod` 16) 0
    rx = 700
    ty = vy + 330
    nm b = if m == 0 then ["top", "right", "bottom", "left"] !! b else ["top-left", "top-right", "bottom-right", "bottom-left"] !! b

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (Char c) Down _ _
    | c >= '1' && c <= '3' -> pure w { wOrd = fromEnum c - fromEnum '1' }
    | c == 't' || c == 'T' -> pure w { wMotif = (wMotif w + 1) `mod` 3 }
    | c == 's' || c == 'S' -> saveSvg ("systematic_" ++ show (wOrd w) ++ "_" ++ show (wMotif w)) env (draw env w) >> pure w
  EventKey (SpecialKey KeyRight) Down _ _ -> pure w { wCur = (wCur w + 1) `mod` 16, wAuto = False }
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure w { wCur = (wCur w + 15) `mod` 16, wAuto = False }
  EventKey (SpecialKey KeySpace) Down _ _ -> pure w { wAuto = not (wAuto w) }
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 3 つの並べ方で、16 個の見え方の「流れ」をくらべよう。どれがいちばん落ち着いて見える？
-- 2. 線を 5 本（例：正方形の 4 辺 + 対角線 1 本）にすると、何通り？ motifPolys と 16 を書きかえてみよう
-- 3. グレイコードの順で、赤い線（変わった線）は 4 か所のどこに多い？
-- 4. 3 × 3 の点のうち 2 点を結ぶ線から 4 本を選ぶ、など自分の「全部並べる」を考えよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let distinctN xs = length (dedup (sortBy compare xs))
      distinct = and [ distinctN [ (hashPolys ps, length ps) | v <- [0 .. 15], let ps = motifPolys v m 0 0 100 ] == 16 | m <- [0 .. 2] ]
      perm = and [ length s == 16 && distinctN s == 16 && all (\v -> v >= 0 && v < 16) s | k <- [0 .. 2], let s = sequenceOf k ]
      g = sequenceOf 2
      one = and [ popcount (at' g i 0 `xor` at' g ((i + 1) `mod` 16) 0) == 1 | i <- [0 .. 15] ]
      c = sequenceOf 1
      mono = and [ not (popcount b < popcount a || (popcount b == popcount a && b < a)) | (a, b) <- zip c (drop 1 c) ]
      counts = [ length (filter (\v -> popcount v == k) c) | k <- [0 .. 4] ]
  in [ ("3 種類の線のどれでも、16 通りの絵はすべて違う（指紋が 16 個）", distinct)
     , ("3 つの並べ方はどれも 0〜15 をちょうど 1 回ずつ並べる", perm)
     , ("グレイコードの順は、となりどうし（16 → 1 も）で線がちょうど 1 本だけ変わる", one)
     , ("線の本数の順は 0, 1, 1, 1, 1, 2, … 本と減らない（本数の数え 1, 4, 6, 4, 1）", mono && counts == [1, 4, 6, 4, 1])
     , ("2 進数の順で 1 → 16 まで変わる線の合計 = 15 + 11 = 26、グレイコードは 15（手計算）", changes (sequenceOf 0) == 26 && changes g == 15) ]

dedup :: Eq a => [a] -> [a]
dedup (a : b : xs) = if a == b then dedup (b : xs) else a : dedup (b : xs)
dedup xs = xs

-- ==================================================
-- ここから下は「ペンと方眼紙の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（方眼紙とペン：うすいクリーム色の紙、紺に近い黒のインク、プロッタの赤と青緑）
type RGB = (Float, Float, Float)

bgc, ink, redc, teal, ochre, plum, skyb, dimc, panelc, linec, gridc :: RGB
bgc = (246, 243, 234)                         -- 紙の色
ink = (30, 36, 58)                            -- インク（紺に近い黒）
redc = (206, 58, 46)                           -- プロッタの赤
teal = (14, 122, 126)                         -- 青緑
ochre = (190, 132, 20)
plum = (118, 70, 140)
skyb = (52, 110, 190)
dimc = (98, 104, 120)
panelc = (252, 250, 244)
linec = (178, 188, 202)
gridc = (218, 228, 238)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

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

-- ---- 絵の「指紋」：折れ線の座標を 1e-6 に丸めた整数から作る 32 ビットのハッシュ（同じ種 → 同じ指紋）
hashMix :: Word32 -> Word32 -> Word32
hashMix h v = (h `xor` v) * 16777619

-- 1 つの数を混ぜる：round(x × 1e6) の下の 32 ビットと上の部分
hashNum :: Word32 -> Double -> Word32
hashNum h x =
  let v = if isFin x then floor (x * 1e6 + 0.5) :: Integer else 0
      lo = fromIntegral (v `rem` 4294967296) :: Word32
      hi = fromIntegral (v `div` 4294967296) :: Word32
  in hashMix (hashMix h lo) hi

hashPolys :: [[V2]] -> Word32
hashPolys = foldl' (\h p -> foldl' (\h1 (x, y) -> hashNum (hashNum h1 x) y) (hashMix h (fromIntegral (length p))) p) 2166136261

hashNums :: [Double] -> Word32
hashNums = foldl' hashNum 2166136261

hex8 :: Word32 -> String
hex8 h = let s = showHex h "" in replicate (8 - length s) '0' ++ s

-- ---- 折れ線の道具：折れ線 = 点 (x, y) のリスト。絵 = 折れ線のリスト（ペンを下ろして、動かして、上げる）
polyLen :: [V2] -> Double
polyLen p = sumOf [ hypot (x1 - x0) (y1 - y0) | ((x0, y0), (x1, y1)) <- zip p (drop 1 p) ]

polysLen :: [[V2]] -> Double
polysLen ps = sumOf (map polyLen ps)

-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w。1 以下は細い線）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> if w <= 1 then Line pts else thickPath w pts
  _ -> Blank

-- 折れ線をまとめて描く：位置 (ox, oy)、倍率 sc、太さ w
strokePolys :: Float -> Float -> Float -> Float -> [[V2]] -> Picture
strokePolys ox oy sc w ps = Pictures [ polyline w [ (ox + sc * f2 x, oy + sc * f2 y) | (x, y) <- p ] | p <- ps ]

-- 角を丸める（チャイキン法）：各辺を 1/4 と 3/4 で切る。両端の点はそのまま
chaikin :: [V2] -> Int -> [V2]
chaikin p it
  | it <= 0 || length p < 3 = p
  | otherwise =
      let q = [ c | ((ax, ay), (bx, by)) <- zip p (drop 1 p), c <- [(0.75 * ax + 0.25 * bx, 0.75 * ay + 0.25 * by), (0.25 * ax + 0.75 * bx, 0.25 * ay + 0.75 * by)] ]
      in chaikin (take 1 p ++ q ++ [lastOr (0, 0) p]) (it - 1)

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- 紙にうすい方眼（20 px ごと。100 px ごとの線は濃く）
paperBoard :: Env -> Picture
paperBoard env =
  let w = envW env
      h = envH env
      xs = [ i2f k * 20 | k <- [0 .. floor (w / 20) :: Int] ]
      ys = [ i2f k * 20 | k <- [0 .. floor (h / 20) :: Int] ]
      strong v = (round v :: Int) `mod` 100 == 0
  in Pictures [ Color (col bgc) (rectTL 0 0 w h)
              , Color (colA 120 gridc) (Pictures ([ Line [(x, 0), (x, h)] | x <- xs, not (strong x) ] ++ [ Line [(0, y), (w, y)] | y <- ys, not (strong y) ]))
              , Color (col gridc) (Pictures ([ Line [(x, 0), (x, h)] | x <- xs, strong x ] ++ [ Line [(0, y), (w, y)] | y <- ys, strong y ])) ]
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

-- p5.js 版の memo(s, x, y, 色, 大きさ)：左揃え・BASELINE（大きさは 14 より小さくしない）
memo :: String -> Float -> Float -> RGB -> Float -> Picture
memo s x y c sz = say s x y (max 14 sz) (col c)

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
drawSelfTest env rs = drawSelfTestAt (envW env - 210) (envH env - 14) rs

drawSelfTestAt :: Float -> Float -> [(String, Bool)] -> Picture
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col teal else col redc)
