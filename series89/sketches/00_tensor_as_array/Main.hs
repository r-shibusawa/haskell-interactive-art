-- ============================================
-- 00 テンソルは数の立体 【古典】
-- 行列は「行と列」の 2 方向に数を並べた表。テンソルは 3 方向（もっと多くてもよい）に数を並べた箱。
-- 添字の方向のことを「足」と呼ぶ。足を 1 本選んで切ると、箱は行列の束（スライス）になる。
-- 選んだ足を行に、残りの 2 本をまとめて列にすると 3 × 9 の行列になる（平坦化）。そのランクも表示する。
-- 操作：ドラッグ 回す　1 2 3 切る足を選ぶ　スペース スライスを離す / 戻す　N 数を入れかえる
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

dim00, maxv00 :: Int
dim00 = 3                                     -- ★ 1 本の足の大きさ（2〜4）
maxv00 = 9                                    -- ★ 成分は 0〜maxv00 の整数

sliceC :: [RGB]
sliceC = [verm, teal, gold, plum]             -- スライスの色

data World = World
  { wSeed    :: !Int
  , wBox     :: !(Ten Integer)
  , wCut     :: !Int                          -- 切る足（0, 1, 2）
  , wApart   :: !Float                        -- スライスを離す（1）か戻す（0）か
  , wApartNow :: !Float                       -- いまの離れ具合（少しずつ wApart に近づく）
  , wYaw, wPitch :: !Float                    -- 回転
  , wPrev    :: !(Float, Float) }             -- 前のマウスの位置（ドラッグ用）

main :: IO ()
main = runSketch (sketch "89-00 Tensor as array" world0)
  { skBack  = col paperC
  , skStart = \_ -> printSelfTest selfTest >> pure world0
  , skStep  = \_ _ w -> pure w { wApartNow = wApartNow w + (wApart w - wApartNow w) * 0.15 }
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World 89 (makeBox 89) 0 1 1 (-0.6) 0.45 (0, 0)

-- 種から 3 × 3 × 3 の数の箱を作る
makeBox :: Int -> Ten Integer
makeBox seed = withSeed seed (tNewR [dim00, dim00, dim00] (\_ -> toInteger <$> rndInt (maxv00 + 1)))

-- 足 a の添字を r に固定したスライス（行列）
sliceOf :: Ten Integer -> Int -> Int -> [[Integer]]
sliceOf t a r =
  let rest = [ l | l <- [0, 1, 2], l /= a ]
      sh = tSh t
  in [ [ tGet t (ixOf a r rest p q) | q <- [0 .. sh !! (rest !! 1) - 1] ] | p <- [0 .. sh !! (rest !! 0) - 1] ]

-- 足 a = r、残りの 2 本 = (p, q) の添字
ixOf :: Int -> Int -> [Int] -> Int -> Int -> [Int]
ixOf a r rest p q = [ if l == a then r else if l == rest !! 0 then p else q | l <- [0, 1, 2] ]

-- 添字 (i, j, k) → 画面の位置。i は下向き、j は右向き、k は奥向き
project00 :: World -> [Int] -> Float -> (Float, Float, Float)
project00 w ix gap =
  let c = i2f (dim00 - 1) / 2
      cut = wCut w
      ax = if cut == 0 then 1 else if cut == 1 then 0 else 2 :: Int
      sh0 = (i2f (ix !! cut) - c) * gap
      p0 = i2f (ix !! 1) - c + (if ax == 0 then sh0 else 0)
      p1 = i2f (ix !! 0) - c + (if ax == 1 then sh0 else 0)
      p2 = i2f (ix !! 2) - c + (if ax == 2 then sh0 else 0)
      cy = cos (wYaw w); sy = sin (wYaw w); cp = cos (wPitch w); sp = sin (wPitch w)
      x = p0 * cy + p2 * sy
      z0 = -p0 * sy + p2 * cy
      y = p1 * cp - z0 * sp
      z = p1 * sp + z0 * cp
      sc = 78 * (1 + z * 0.04)
  in (370 + x * sc, 440 + y * sc, z)

-- マウスにいちばん近い成分（26 px より遠ければ -1）
hoverOf :: Env -> [(Int, [Int], Float, Float, Float)] -> Int
hoverOf env cells =
  let (mx, my) = mouseP env
  in fst (foldl' (\(bk, bd) (k, _, x, y, _) -> let d = (x - mx) ^ (2 :: Int) + (y - my) ^ (2 :: Int) in if d < bd then (k, d) else (bk, bd)) (-1, 26 * 26) cells)

draw :: Env -> World -> Picture
draw env w = view env
  ( [ paperBg env
    , hudTitle env "A tensor is a box of numbers: pick one leg and cut" "Drag rotate   1 2 3 pick the leg to cut   Space pull slices apart / together   N new numbers" "[classical]" ]
  ++ [ Color (colA 22 c) (Polygon cs) <> Color (colA 150 c) (thickPath 1.5 (cs ++ take 1 cs))
     | r <- [0 .. dim00 - 1]
     , let c = sliceC !! (r `mod` 4)
           cs = [ let (x, y, _) = project00 w (ixOf cut r rest p q) gap in (x, y) | (p, q) <- [(0, 0), (0, dim00 - 1), (dim00 - 1, dim00 - 1), (dim00 - 1, 0)] ] ]
  ++ [ Pictures [ Color (col panelc) (circleAt x y (rad * 2)), Color (col (if on then ink else c)) (ringAt x y (rad * 2) (if on then 3 else 1.5))
                , noteC (show (tD box V.! k)) x (y + 1) ink (15 * (1 + z * 0.04)) ]
     | (k, ix, x, y, z) <- sortBy (comparing (\(_, _, _, _, z) -> z)) cells
     , let c = sliceC !! ((ix !! cut) `mod` 4)
           rad = 17 * (1 + z * 0.04)
           on = k == hover ]
  ++ [ note ("Leg i (down), leg j (right), leg k (into the screen). " ++ show dim00 ++ " x " ++ show dim00 ++ " x " ++ show dim00 ++ " = " ++ show (V.length (tD box)) ++ " numbers") 40 720 ink 14 ]
  ++ [ note ("T[" ++ joinWith ", " (map show ix) ++ "] = " ++ show (tD box V.! hover) ++ "   (serial number " ++ show hover ++ " = " ++ show (ix !! 0) ++ "*" ++ show (dim00 * dim00) ++ " + " ++ show (ix !! 1) ++ "*" ++ show dim00 ++ " + " ++ show (ix !! 2) ++ ")") 40 744 verm 14
     | hover >= 0, let ix = tIdx (tSh box) hover ]
  -- 右：スライスと平坦化
  ++ [ panelBox (px - 20) 100 530 640
     , note ("Slices cut along leg " ++ nm cut ++ " (rows = " ++ nm (rest !! 0) ++ ", columns = " ++ nm (rest !! 1) ++ ")") px 130 ink 15 ]
  ++ concat [ [ note (nm cut ++ " = " ++ show r) x 160 (sliceC !! (r `mod` 4)) 14
              , drawMatH (sliceOf box cut r) x 170 cell (sliceC !! (r `mod` 4))
                  (\p q -> if hx /= [] && hx !! cut == r && hx !! (rest !! 0) == p && hx !! (rest !! 1) == q then Just hiC else Nothing) ]
            | r <- [0 .. dim00 - 1], let x = px + i2f r * 170; cell = min 44 (132 / i2f dim00) ]
  ++ [ note ("Flattening: leg " ++ nm cut ++ " as rows, pairs (" ++ nm (rest !! 0) ++ ", " ++ nm (rest !! 1) ++ ") as columns:") px 350 ink 15
     , note ("a " ++ show (length fl) ++ " x " ++ show (length (headOr [] fl)) ++ " matrix. Row r = slice " ++ nm cut ++ " = r read as one row") px 372 dimc 14 ]
  ++ [ drawMatH [rowv] px (392 + i2f r * cellF) cellF (sliceC !! (r `mod` 4))
         (\_ q -> if hx /= [] && hx !! cut == r && hx !! (rest !! 0) * dim00 + hx !! (rest !! 1) == q then Just hiC else Nothing)
     | (r, rowv) <- zip [0 ..] fl ]
  ++ [ note ("Rank of this matrix (independent rows) = " ++ show (fr !! cut)) px yR verm 17
     , note ("Ranks of the 3 cuts: leg i -> " ++ show (fr !! 0) ++ "   leg j -> " ++ show (fr !! 1) ++ "   leg k -> " ++ show (fr !! 2)) px (yR + 28) ink 14
     , note "Rank = number of rows you cannot build from the others" px (yR + 56) dimc 14
     , note "by adding and scaling. For a matrix, row rank = column rank;" px (yR + 76) dimc 14
     , note "for a tensor, each cut may give a different rank." px (yR + 96) dimc 14
     , note ("seed " ++ show (wSeed w)) px 722 dimc 14
     , drawSelfTest env selfTest ] )
  where
    box = wBox w
    cut = wCut w
    rest = [ l | l <- [0, 1, 2], l /= cut ]
    gap = wApartNow w * 0.9
    cells = [ (k, ix, x, y, z) | k <- [0 .. V.length (tD box) - 1], let ix = tIdx (tSh box) k; (x, y, z) = project00 w ix gap ]
    hover = hoverOf env cells
    hx = if hover >= 0 then tIdx (tSh box) hover else []
    px = 740
    nm a = ["i", "j", "k"] !! a
    fl = tFlatten box [cut]
    cellF = min 50 (480 / i2f (dim00 * dim00))
    fr = flatRanks box
    yR = 400 + i2f dim00 * cellF + 30

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventMotion pos ->
    let (mx, my) = toP5 env pos
        (px, py) = wPrev w
    in pure (if envDown env then w { wYaw = wYaw w + (mx - px) * 0.01, wPitch = clampF' (wPitch w + (my - py) * 0.01) (-1.3) 1.3, wPrev = (mx, my) }
             else w { wPrev = (mx, my) })
  EventKey (MouseButton LeftButton) Down _ pos -> pure w { wPrev = toP5 env pos }
  EventKey (SpecialKey KeySpace) Down _ _ -> pure w { wApart = if wApart w > 0.5 then 0 else 1 }
  EventKey (Char c) Down _ _
    | c `elem` "123" -> pure w { wCut = fromEnum c - fromEnum '1' }
    | c == 'n' || c == 'N' -> pure w { wSeed = wSeed w + 1, wBox = makeBox (wSeed w + 1) }
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 1・2・3 で切る足を変えよう。同じ 27 個の数が、3 通りの「行列の束」に見える
-- 2. マウスを数に近づけると、右の表のどこにあるかが光る。平坦化で数は動くだけで、増えも減りもしない
-- 3. N で数を入れかえても、切り口のランクはたいてい 3 のまま。ランクが下がるのはどんなとき？（ヒント：行が同じ、行が定数倍）
-- 4. ★ dim00 を 2 や 4 にしてみよう。平坦化した行列の大きさはいくつになる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let t = makeBox 7
      t2 = makeBox 7
      t3 = makeBox 8
      n = dim00 ^ (3 :: Int)
      ok1 = and [ tPos (tSh t) (tIdx (tSh t) k) == k | k <- [0 .. n - 1] ]
      ok2 = and [ concat (sliceOf t a r) == (tFlatten t [a] !! r) | a <- [0 .. 2], r <- [0 .. dim00 - 1] ]
      sm = sum (V.toList (tD t))
      one = tFromTerms [3, 3, 3] [[[1, 2, 3], [2, -1, 1], [1, 1, 4]]] :: Ten Integer
      fr = flatRanks t
  in [ ("同じ種なら同じ箱、種がちがえばちがう箱（成分 " ++ show n ++ " 個）", tEq t t2 && not (tEq t t3) && V.length (tD t) == n)
     , ("添字 ↔ 通し番号の行き来で、" ++ show n ++ " 個すべて元に戻る", ok1)
     , ("平坦化の行 r = スライス r を 1 行に読んだもの（3 本の足すべて）", ok2)
     , ("平坦化しても数は動くだけ：3 通りとも成分の和が同じ（" ++ show sm ++ "）", all (\a -> sum (concat (tFlatten t [a])) == sm) [0, 1, 2])
     , ("a ⊗ b ⊗ c の形の箱は、どの切り口でもランク 1", flatRanks one == [1, 1, 1])
     , ("切り口のランクは足の大きさ " ++ show dim00 ++ " 以下で、p = 10007 の余りで数えたランク以上", and [ r <= dim00 && r >= rankModP (tFlatten t [a]) 10007 | (a, r) <- zip [0 ..] fr ]) ]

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

-- ---- テンソル = 形（各足の大きさ）と、数を 1 列に並べたもの。Ten { tSh = [d0, d1, …], tD = [...] }
data Ten a = Ten { tSh :: [Int], tD :: !(V.Vector a) } deriving (Eq)

-- tNew sh f：f(添字のリスト) → 成分
tNew :: [Int] -> ([Int] -> a) -> Ten a
tNew sh f = Ten sh (V.generate (product sh) (f . tIdx sh))

-- 乱数を使って成分を順に作る（通し番号 0, 1, 2, … の順に引く）
tNewR :: [Int] -> ([Int] -> R a) -> R (Ten a)
tNewR sh f = Ten sh <$> V.generateM (product sh) (f . tIdx sh)

tZero :: Num a => [Int] -> Ten a
tZero sh = tNew sh (const 0)

-- 通し番号 → 添字
tIdx :: [Int] -> Int -> [Int]
tIdx sh k0 = snd (foldr (\s (k, acc) -> (k `div` s, k `mod` s : acc)) (k0, []) sh)

-- 添字 → 通し番号
tPos :: [Int] -> [Int] -> Int
tPos sh ix = foldl' (\k (s, i) -> k * s + i) 0 (zip sh ix)

-- 成分（添字で）
tGet :: Ten a -> [Int] -> a
tGet t ix = tD t V.! tPos (tSh t) ix

tEq :: Eq a => Ten a -> Ten a -> Bool
tEq = (==)

-- 平坦化：rowLegs の足を行の番号に、残りの足を列の番号にまとめて、行列とみなす
tFlatten :: Num a => Ten a -> [Int] -> [[a]]
tFlatten t rowLegs =
  let sh = tSh t
      n = length sh
      colLegs = [ a | a <- [0 .. n - 1], a `notElem` rowLegs ]
      rr = product [ sh !! a | a <- rowLegs ]
      cc = product [ sh !! a | a <- colLegs ]
      pos ix = let r = foldl' (\acc a -> acc * (sh !! a) + ix !! a) 0 rowLegs
                   c = foldl' (\acc a -> acc * (sh !! a) + ix !! a) 0 colLegs
               in r * cc + c
      flat = V.replicate (rr * cc) 0 V.// [ (pos (tIdx sh k), v) | (k, v) <- zip [0 ..] (V.toList (tD t)) ]
  in [ V.toList (V.slice (r * cc) cc flat) | r <- [0 .. rr - 1] ]

-- 足を 1 本だけ切りはなす切り口のランク
flatRanks :: Ten Integer -> [Int]
flatRanks t = [ rankExact (tFlatten t [a]) | a <- [0 .. length (tSh t) - 1] ]

-- 足 a に行列 M（新しい大きさ × 古い大きさ）をかける
tApplyLeg :: Num a => Ten a -> Int -> [[a]] -> Ten a
tApplyLeg t a m =
  let sh = setAt a (length m) (tSh t)
      old = tSh t !! a
  in tNew sh (\ix -> foldl' (+) 0 [ mAt m (ix !! a) j * tGet t (setAt a j ix) | j <- [0 .. old - 1] ])

-- テンソル積：足ごとに添字を組にする（足 a の大きさは掛け算）
tKron :: Num a => Ten a -> Ten a -> Ten a
tKron ta tb =
  let sh = zipWith (*) (tSh ta) (tSh tb)
  in tNew sh (\ix -> tGet ta (zipWith div ix (tSh tb)) * tGet tb (zipWith mod ix (tSh tb)))

-- 直和：足ごとに添字の範囲を並べる（足 a の大きさは足し算）
tSum :: Num a => Ten a -> Ten a -> Ten a
tSum ta tb =
  let sh = zipWith (+) (tSh ta) (tSh tb)
  in tNew sh (\ix -> if and (zipWith (<) ix (tSh ta)) then tGet ta ix
                     else if and (zipWith (>=) ix (tSh ta)) then tGet tb (zipWith (-) ix (tSh ta)) else 0)

-- ランク 1 の部品 a ⊗ b ⊗ c の和。terms = [[a, b, c], …]
tFromTerms :: Num a => [Int] -> [[[a]]] -> Ten a
tFromTerms sh terms = tNew sh (\ix -> foldl' (+) 0 [ foldl' (*) 1 [ at' v i 0 | (v, i) <- zip t ix ] | t <- terms ])

-- D(N)：3 本の足が同じ添字を共有
tShared :: Int -> Ten Integer
tShared n = tNew [n, n, n] (\ix -> case ix of { [i, j, k] | i == j && j == k -> 1; _ -> 0 })

-- ワイヤー：足 0 と足 1 が添字を共有（足 2 は何も持たない）
tWire :: Int -> Ten Integer
tWire n = tNew [n, n, 1] (\ix -> case ix of { (i : j : _) | i == j -> 1; _ -> 0 })

-- 足 a と足 b をつなぐワイヤー（残りの足は大きさ 1）
tWireOn :: Int -> Int -> Int -> Ten Integer
tWireOn n a b = tNew [ if l == a || l == b then n else 1 | l <- [0, 1, 2] ] (\ix -> if ix !! a == ix !! b then 1 else 0)

-- W テンソル
tWTensor :: Ten Integer
tWTensor = tNew [2, 2, 2] (\ix -> if sum ix == 1 then 1 else 0)

-- 行列の掛け算のテンソル ⟨n,n,n⟩：成分 (a_ij, b_jk, c_ki) だけが 1
tMatMul :: Int -> Ten Integer
tMatMul n = tNew [n * n, n * n, n * n] f
  where f ix = case ix of
          [x, y, z] -> let (i, j) = x `divMod` n
                           (j2, k) = y `divMod` n
                           (k2, i2) = z `divMod` n
                       in if i == i2 && j == j2 && k == k2 then 1 else 0
          _ -> 0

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
