-- ============================================
-- 83-12 形の文法 ─ 「正方形 → 4 つの小さな正方形と 1 本の線」のような置きかえの規則を決めて、何段もくり返す。
-- 1 段ごとに、まだ置きかえられる正方形（□）を全部、規則の右側に置きかえる。線や円（終わりの形）はそのまま残る。
-- 規則は数行でも、段を重ねると細かい模様になる。上に 0〜5 段目を並べ、下に選んだ段を大きく描く
-- 操作：1 2 3 規則を切りかえ / ← → 大きく描く段 / N 新しい種（規則 3）/ S 画像を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns, RankNTypes #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (foldM, forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import qualified Data.IntMap.Strict as IM
import Data.List (foldl', sortBy)
import Data.Ord (comparing)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Int (Int32)
import Data.Word (Word32, Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

gens :: Int
gens = 5                                      -- ★ 何段までくり返すか

keep3 :: Double
keep3 = 0.62                                  -- ★ 規則 3：小さな正方形が「まだ置きかえられる □」のままでいる確率

-- 形：□（まだ置きかえられる。d = 何段目）、線、○、塗った四角（終わりの形）
data Shp = Sq !Double !Double !Double !Int
         | Ln !Double !Double !Double !Double
         | Ci !Double !Double !Double
         | Fi !Double !Double !Double

ruleTxt :: [(String, String)]
ruleTxt =
  [ ("Square -> 4 small squares (side x0.45) + a middle line", "The line alternates vertical / horizontal by generation")
  , ("Square -> 3 squares (side x0.5, L shape) + a circle top right", "The circle is a final shape (never rewritten)")
  , ("Square -> 4 squares (side x0.5). Each stays a square with 62%", "Otherwise: circle, diagonal line or filled square (seeded random)") ]

data World = World
  { wRule, wSel, wSeed :: !Int
  , wGens  :: [[Shp]]              -- 0〜gens 段目
  , wTest  :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "83-12 Shape grammar" (rebuild (World 0 3 1 [] [])))
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure (rebuild (World 0 3 1 [] selfTest))
  , skStep  = \_ _ w -> pure w
  , skDraw  = draw
  , skEvent = event }

rebuild :: World -> World
rebuild w = w { wGens = fst (allGens (wRule w) (wSeed w)) }

-- 1 段ぶん置きかえる（□ だけ）→ (次の段, 乱数, 「子が親の外に出た」印)
rewrite :: Int -> ([Shp], Rng, Bool) -> ([Shp], Rng, Bool)
rewrite rule (shp, g0, bad0) =
  let go [] g bad acc = (concat (reverse acc), g, bad)
      go (q : qs) g bad acc = case q of
        Sq x y s d ->
          let (outs, kids, g') = expand x y s d g
              outside = or [ cx < x - 1e-12 || cy < y - 1e-12 || cx + cs > x + s + 1e-12 || cy + cs > y + s + 1e-12 | Sq cx cy cs _ <- kids ]
          in go qs g' (bad || outside) ((outs ++ kids) : acc)
        _ -> go qs g bad ([q] : acc)
      expand x y s d g
        | rule == 0 =
            let c = 0.45 * s
                m = 0.025 * s
                ln = if odd d then Ln x (y + s / 2) (x + s) (y + s / 2) else Ln (x + s / 2) y (x + s / 2) (y + s)
            in ([ln], [ Sq (x + m + u * s / 2) (y + m + v * s / 2) c (d + 1) | (u, v) <- [(0, 0), (1, 0), (0, 1), (1, 1)] ], g)
        | rule == 1 =
            ([Ci (x + 0.75 * s) (y + 0.25 * s) (0.2 * s)], [ Sq (x + u * s / 2) (y + v * s / 2) (s / 2) (d + 1) | (u, v) <- [(0, 0), (0, 1), (1, 1)] ], g)
        | otherwise =
            let one (os, ks, gg) (u, v) =
                  let cx = x + u * s / 2
                      cy = y + v * s / 2
                      h = s / 2
                      (p, g1) = rndOf gg
                  in if p < keep3 then (os, ks ++ [Sq cx cy h (d + 1)], g1)
                     else let (t, g2) = rndIntOf g1 3
                          in if t == 0 then (os ++ [Ci (cx + h / 2) (cy + h / 2) (0.38 * h)], ks, g2)
                             else if t == 1 then let (r, g3) = rndOf g2
                                                 in (os ++ [if r < 0.5 then Ln cx cy (cx + h) (cy + h) else Ln (cx + h) cy cx (cy + h)], ks, g3)
                             else (os ++ [Fi (cx + 0.15 * h) (cy + 0.15 * h) (0.7 * h)], ks, g2)
            in foldl' one ([], [], g) [(0, 0), (1, 0), (0, 1), (1, 1)]
  in go shp g0 bad0 []

-- 0〜gens 段目をすべて → (段のリスト, 外に出た印)
allGens :: Int -> Int -> ([[Shp]], Bool)
allGens rule sd =
  let go k cur g bad acc = if k >= gens then (reverse (cur : acc), bad)
                           else let (nxt, g', bad') = rewrite rule (cur, g, bad) in go (k + 1) nxt g' bad' (cur : acc)
  in go 0 [Sq 0 0 1 0] (rngOf sd) False []

kindOf :: Shp -> Char
kindOf q = case q of { Sq {} -> 'S'; Ln {} -> 'L'; Ci {} -> 'C'; Fi {} -> 'F' }

countK :: [Shp] -> Char -> Int
countK shp k = length (filter ((== k) . kindOf) shp)

-- 単位正方形 [0,1]² の形を、(x0, y0) から一辺 sz で描く
drawShapes :: [Shp] -> Float -> Float -> Float -> Bool -> Picture
drawShapes shp x0 y0 sz thin = Pictures (Color (col linec) (frameTL 1 x0 y0 sz sz) : map one shp)
  where
    p v = f2 v * sz
    one q = case q of
      Sq x y s _ -> Pictures [ Color (col (mixCol coral panelc 0.55)) (rectTL (x0 + p x) (y0 + p y) (p s) (p s))
                             , Color (col coral) (frameTL 1 (x0 + p x) (y0 + p y) (p s) (p s)) ]
      Ln a b c d -> Color (col ink) (lineW (if thin then 0.8 else 1.6) (x0 + p a, y0 + p b) (x0 + p c, y0 + p d))
      Ci x y r -> Color (col leaf) (circleAt (x0 + p x) (y0 + p y) (2 * p r))
      Fi x y s -> Color (col ochre) (rectTL (x0 + p x) (y0 + p y) (p s) (p s))

draw :: Env -> World -> Picture
draw env w =
  let width = envW env
      height = envH env
      tw = min 170 ((width - 100) / i2f (gens + 1) - 12)
      sBig = min (height - tw - 190) (width * 0.42)
      top = 112 + tw + 40
      gs = wGens w
      k = wSel w
      shp = at' gs k []
      rx = 80 + sBig
      ty = top
      (r1, r2) = at' ruleTxt (wRule w) ("", "")
      formula = case wRule w of
        0 -> [ ("Formula: squares = 4^k = " ++ show ((4 :: Int) ^ k) ++ ", lines = (4^k - 1)/3 = " ++ show (((4 :: Int) ^ k - 1) `div` 3))
             , ("Total square area = 0.81^k = " ++ fmtN (0.81 ^ k) 4 ++ " (x 4 x 0.45^2 per generation)") ]
        1 -> [ ("Formula: squares = 3^k = " ++ show ((3 :: Int) ^ k) ++ ", circles = (3^k - 1)/2 = " ++ show (((3 :: Int) ^ k - 1) `div` 2))
             , ("Total square area = (3/4)^k = " ++ fmtN (0.75 ^ k) 4) ]
        _ -> [ ("Squares kept depend on luck (on average x 4 x 0.62 = 2.48)   seed " ++ show (wSeed w))
             , "Same seed -> the same pattern every time" ]
  in view env
       [ paperBoard env
       , hudTitle env "Shape grammar: repeat a rewriting rule, generation after generation" "1 2 3 switch rule   <- -> generation drawn large   N new seed (rule 3)   S save image"
       , Pictures [ Pictures [ drawShapes g x 112 tw True, note ("gen " ++ show j) x (112 + tw + 20) (if j == k then coral else dimc) 14 ]
                  | (j, g) <- zip [0 :: Int ..] gs, let x = 40 + i2f j * (tw + 14) ]
       , drawShapes shp 40 top sBig False
       , panelBox rx ty (width - rx - 30) 300
       , note ("Rule " ++ show (wRule w + 1) ++ ": " ++ r1) (rx + 16) (ty + 30) coral 16
       , note r2 (rx + 16) (ty + 54) dimc 14
       , note ("gen " ++ show k ++ ": squares " ++ show (countK shp 'S') ++ "   lines " ++ show (countK shp 'L') ++ "   circles " ++ show (countK shp 'C') ++ "   filled " ++ show (countK shp 'F')) (rx + 16) (ty + 92) ink 15
       , Pictures [ note s (rx + 16) (ty + 120 + 26 * i2f i) leaf 14 | (i, s) <- zip [0 :: Int ..] formula ]
       , note "Coral squares = shapes that can still be rewritten" (rx + 16) (ty + 190) coral 14
       , note "Brown lines, green circles, ochre squares = final shapes (they stay)" (rx + 16) (ty + 214) dimc 14
       , note "Find the left side of a rule (a square), replace it with the right side. That is all" (rx + 16) (ty + 238) dimc 14
       , drawSelfTest env (wTest w) ]

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (Char ch) Down _ _
    | ch `elem` "123" -> pure (rebuild w { wRule = fromEnum ch - fromEnum '1' })
    | ch `elem` "nN" -> pure (rebuild w { wSeed = wSeed w + 1 })
    | ch `elem` "sS" -> do { saveSvg "shape_grammar" env (draw env w); pure w }
  EventKey (SpecialKey KeyRight) Down _ _ -> pure w { wSel = min gens (wSel w + 1) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure w { wSel = max 0 (wSel w - 1) }
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 規則 1 で、子の一辺を 0.45 → 0.5 にすると、すき間がなくなる。面積の合計の式はどう変わる？
-- 2. 規則 2 の L 字の置き方を変えて（[(0, 0), (0, 1), (1, 1)]）、ちがう模様を作ろう
-- 3. 規則 3 の keep3 を 0.4 と 0.8 にすると、模様の細かさはどう変わる？
-- 4. 正方形の代わりに三角形を置きかえる規則を作ってみよう

-- ---- 自己テスト（p5.js 版と同じ項目）
selfTest :: [(String, Bool)]
selfTest =
  let (g0, bad0) = allGens 0 1
      (g1, bad1) = allGens 1 1
      ks = zip3 [0 :: Int ..] g0 g1
      ok0 = and [ countK a 'S' == 4 ^ k && countK a 'L' == (4 ^ k - 1) `div` 3 | (k, a, _) <- ks ]
      ok1 = and [ countK b 'S' == 3 ^ k && countK b 'C' == (3 ^ k - 1) `div` 2 | (k, _, b) <- ks ]
      okA = and [ near (foldl' (+) 0 [ s * s | Sq _ _ s _ <- a ]) (0.81 ^ k) 1e-12 | (k, a, _) <- ks ]
      (g2, bad2) = allGens 2 4
      (g2b, _) = allGens 2 4
      (g2c, _) = allGens 2 5
      hh g = foldl' (\h q -> foldl' (\h' v -> hashInts h' (q6 v)) (hashInts h (fromEnum (kindOf q))) (vals q)) hashStart (lastOr [] g)
      vals q = case q of { Sq x y s _ -> [x, y, s]; Ln a b c d -> [a, b, c, d]; Ci x y r -> [x, y, r]; Fi x y s -> [x, y, s] }
      okRec = and [ sNext + termAdd == 4 * sNow | (a, b) <- zip g2 (drop 1 g2)
                  , let sNow = countK a 'S', let sNext = countK b 'S', let termAdd = length b - sNext - (length a - sNow) ]
      inR v = v >= -1e-12 && v <= 1 + 1e-12
      inside g = and [ ok q | q <- lastOr [] g ]
      ok q = case q of
        Sq x y s _ -> inR x && inR y && x + s <= 1 + 1e-12 && y + s <= 1 + 1e-12
        Ln a b c d -> all inR [a, b, c, d]
        Ci x y _ -> inR x && inR y
        Fi x y s -> inR x && inR y && x + s <= 1 + 1e-12 && y + s <= 1 + 1e-12
  in [ ("規則 1：k 段目の □ = 4^k 個、線 = (4^k − 1)/3 本（k = 0〜" ++ show gens ++ "）", ok0)
     , ("規則 2：k 段目の □ = 3^k 個、○ = (3^k − 1)/2 個", ok1)
     , ("規則 1：□ の面積の合計 = 0.81^k（閉じた式、1e-12）", okA)
     , ("規則 3：同じ種 → 同じ模様（ハッシュ）、ちがう種 → ちがう模様", hh g2 == hh g2b && hh g2 /= hh g2c)
     , ("規則 3：次の段の □ + 新しい終わりの形 = 4 × 今の段の □（1 つの □ から必ず 4 つ）", okRec && countK (lastOr [] g2) 'S' > 0)
     , ("どの規則でも、子の □ は親の □ の中に収まり、5 段目の形はすべてはじめの正方形の中", not bad0 && not bad1 && not bad2 && inside g0 && inside g1 && inside g2) ]

-- ==================================================
-- ここから下は「育てる道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32。育てるものごとに自分の乱数の列（Rng）を持つ
-- ==================================================
-- ---- 色と小さな道具（標本箱：あたたかいクリーム色の台紙に、こげ茶の文字。サンゴ色（明るめ）と葉の緑（暗め）で明るさを変える）
type RGB = (Float, Float, Float)

bgc, ink, coral, leaf, ochre, slate, plum, dimc, panelc, linec, gridc :: RGB
bgc = (244, 238, 224)                         -- 台紙（クリーム色）
ink = (62, 44, 32)                            -- 文字（こげ茶）
coral = (222, 104, 80)
leaf = (58, 122, 68)
ochre = (196, 146, 58)
slate = (78, 110, 140)
plum = (140, 84, 120)
dimc = (128, 108, 90)
panelc = (250, 246, 236)
linec = (204, 190, 168)
gridc = (235, 227, 210)

-- 2 つの色のあいだ（t は 0〜1 にはさむ）
mixCol :: RGB -> RGB -> Double -> RGB
mixCol (a0, a1, a2) (b0, b1, b2) t0 = let t = f2 (clampv t0 0 1) in (a0 + (b0 - a0) * t, a1 + (b1 - a1) * t, a2 + (b2 - a2) * t)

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

-- 2 つの数の Math.hypot（hypotJs [a, b] と同じ計算を、リストを作らずに）
hypot :: Double -> Double -> Double
hypot a b
  | isInfinite a || isInfinite b = 1 / 0
  | isNaN a || isNaN b = 0 / 0
  | mx == 0 = 0
  | otherwise = sqrt p2 * mx
  where
    aa = abs a
    ab = abs b
    mx = if ab > aa then ab else aa
    n1 = aa / mx
    su1 = n1 * n1 - 0
    p1 = 0 + su1
    c1 = (p1 - 0) - su1
    n2 = ab / mx
    su2 = n2 * n2 - c1
    p2 = p1 + su2
{-# INLINE hypot #-}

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
-- 1 つの乱数の列から 1 つ引く（p5.js 版の rndOf(r)）→ (0〜1 の値, 進んだ列)
rndOf :: Rng -> (Double, Rng)
rndOf (Rng s) = let a = s + 0x6d2b79f5 in (rndOut a, Rng a)

-- 0〜n−1 の整数（p5.js 版の rndIntOf）
rndIntOf :: Rng -> Int -> (Int, Rng)
rndIntOf g n = let (u, g') = rndOf g in (min (n - 1) (floorI (u * i2d n)), g')

rngW :: Rng -> Word32
rngW (Rng s) = s

-- 整数を 1 つずつ混ぜるハッシュ（FNV 風。p5.js 版の hashInts、hashStart）
hashInts :: Word32 -> Int -> Word32
hashInts h v = (h `xor` fromIntegral v) * 16777619

hashStart :: Word32
hashStart = 2166136261

-- 小数は 1e-6 に丸めてからハッシュに入れる（Math.round(v·1e6)）
q6 :: Double -> Int
q6 v = jsRound (v * 1e6)

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- クリーム色の台紙にうすい方眼（32 ピクセルごと）
paperBoard :: Env -> Picture
paperBoard env =
  let w = envW env
      h = envH env
      grid = [ Line [(x, 0), (x, h)] | k <- [0 .. floor (w / 32) :: Int], let x = i2f k * 32 ]
          ++ [ Line [(0, y), (w, y)] | k <- [0 .. floor (h / 32) :: Int], let y = i2f k * 32 ]
  in Pictures [Color (col bgc) (rectTL 0 0 w h), Color (col gridc) (Pictures grid)]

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
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (say t 30 38 22 (col ink) : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])

-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w。1 以下は細い線）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> if w <= 1 then Line pts else thickPath w pts
  _ -> Blank

-- 画素の道具（画面の道具のつづき）：小さな画像を配列で計算して、拡大して描く（たくさんの四角を 1 つずつ描くより速い）
-- pixPic iw ih f：iw × ih の画像（f x y = その画素の色 0〜255）。データが変わったときだけ作り直して World にしまう
pixPic :: Int -> Int -> (Int -> Int -> RGB) -> Picture
pixPic iw ih f = let q v = fromIntegral (c8 v) in pixelImage iw ih 1 (\i j -> let (r, g, b) = f i j in (q r, q g, q b))

-- 作っておいた iw × ih の画像を、左上 (x, y)・大きさ w × h で置く
placePix :: Float -> Float -> Float -> Float -> Int -> Int -> Picture -> Picture
placePix x y w h iw ih img = Translate (x + w / 2) (y + h / 2) (Scale (w / i2f iw) (negate (h / i2f ih)) img)

-- 閉じた多角形の中（偶奇の規則）を iw × ih のマスで塗った印。1 マスは k ピクセル、(ox, oy) が左上
-- （gloss の Polygon はへこんだ形を正しく塗れないので、行ごとに辺との交点を求めて塗る）
polyMask :: Int -> Int -> Double -> Double -> Double -> [(Double, Double)] -> U.Vector Bool
polyMask iw ih k ox oy pts = runST $ do
  m <- UM.replicate (iw * ih) False
  let es = zip pts (drop 1 pts ++ take 1 pts)
  forM_ [0 .. ih - 1] $ \j -> do
    let y = oy + (i2d j + 0.5) * k
        xs = sortBy compare [ x1 + (y - y1) * (x2 - x1) / (y2 - y1) | ((x1, y1), (x2, y2)) <- es, (y1 > y) /= (y2 > y) ]
        spans (a : b : more) = (a, b) : spans more
        spans _ = []
    forM_ (spans xs) $ \(a, b) -> do
      let i0 = max 0 (ceiling ((a - ox) / k - 0.5))
          i1 = min (iw - 1) (floor ((b - ox) / k - 0.5))
      forM_ [i0 .. i1] $ \i -> UM.write m (j * iw + i) True
  U.unsafeFreeze m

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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col leaf else col coral)
