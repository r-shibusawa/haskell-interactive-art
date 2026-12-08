-- ============================================
-- 81-08 再帰的な分割 ─ 長方形を縦か横に 2 つに分け、分けたそれぞれを、また同じ規則で分ける（再帰）。
-- 分けるかどうか・どちら向きか・どの比で分けるかを乱数で決め、いちばん小さい長方形を少ない色のパレットで塗る。
-- 分け方の記録は「木」になる。右に、その木（根 = 最初の長方形、葉 = 塗った長方形）を描く
-- 操作：↑↓ いちばん深い段 / ← → 分ける確率 / 1 2 3 分け方の比 / マウス 長方形と木の対応 / N 新しい種 / S 画像を保存（SVG）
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

ratios :: [[Double]]
ratios = [[0.5], [1 / 3, 0.5, 2 / 3], [0.382, 0.618]]   -- ★ 分け方の比の候補

rNames :: [String]
rNames = ["halves only", "1/3, 1/2, 2/3", "golden 0.382, 0.618"]

pSplits :: [Double]
pSplits = [0.5, 0.6, 0.7, 0.8, 0.9, 1]        -- ★ 分ける確率

-- ★ 塗る色（青緑・砂色・赤茶・紫の 7 色）
pal8 :: [RGB]
pal8 = [(236, 228, 210), (214, 226, 222), (150, 196, 190), (14, 122, 126), (224, 170, 110), (206, 96, 70), (118, 70, 140)]

ax8, ay8, as8 :: Float
ax8 = 50
ay8 = 120
as8 = 600

-- 木の節：長方形（0〜1 の単位）、段、子（0 か 2 つ）、色、木の絵での横の位置
data Nd = Nd { nX, nY, nW, nH :: !Double, nD :: !Int, nKids :: [Nd], nCol :: !Int, nTx :: !Double }

data World = World
  { wSeed8   :: !Int
  , wMaxD    :: !Int
  , wPs      :: !Int
  , wRat     :: !Int
  , wLeaves  :: [Nd]
  , wAll     :: [Nd]
  , wTest    :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "81-08 Recursive subdivision" (remake world0))
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure (remake world0 { wTest = selfTest })
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World 4 6 3 1 [] [] []

-- 長方形 1 つ → 節（分けたなら子が 2 つ）
subdivide :: Double -> Double -> Double -> Double -> Int -> Int -> Double -> [Double] -> R Nd
subdivide x y w h d maxD ps rats = do
  go <- if d >= maxD then pure False
        else if d < 1 then pure True
        else fmap (< ps) rnd
  if not (go && min w h > 0.02)
    then do
      u <- rnd
      pure (Nd x y w h d [] (min (length pal8 - 1) (floorI (u * i2d (length pal8)))) 0)
    else do
      vert <- if w > h * 1.3 then pure True else if h > w * 1.3 then pure False else fmap (< 0.5) rnd   -- 細長いときは長い方向を切る
      ri <- rndInt (length rats)
      let r = at' rats ri 0.5
      ks <- if vert
              then do
                a <- subdivide x y (w * r) h (d + 1) maxD ps rats
                b <- subdivide (x + w * r) y (w * (1 - r)) h (d + 1) maxD ps rats
                pure [a, b]
              else do
                a <- subdivide x y w (h * r) (d + 1) maxD ps rats
                b <- subdivide x (y + h * r) w (h * (1 - r)) (d + 1) maxD ps rats
                pure [a, b]
      pure (Nd x y w h d ks 0 0)

-- 木の絵の位置：葉は左から順に、節は子の真ん中
layoutNodes :: Nd -> Int -> (Nd, Int)
layoutNodes nd cnt = case nKids nd of
  [a, b] -> let (a', c1) = layoutNodes a cnt
                (b', c2) = layoutNodes b c1
            in (nd { nKids = [a', b'], nTx = (nTx a' + nTx b') / 2 }, c2)
  _ -> (nd { nTx = i2d cnt }, cnt + 1)

-- 根から順に全部の節（葉、全部）
collect :: Nd -> ([Nd], [Nd])
collect nd = let al = go nd in (filter (null . nKids) al, al)
  where go n = n : concatMap go (nKids n)

makeDivision :: Int -> Int -> Double -> [Double] -> ([Nd], [Nd])
makeDivision s maxD ps rats = collect (fst (layoutNodes (withSeed s (subdivide 0 0 1 1 0 maxD ps rats)) 0))

remake :: World -> World
remake w = let (lv, al) = makeDivision (wSeed8 w) (wMaxD w) (at' pSplits (wPs w) 0.8) (at' ratios (wRat w) [0.5])
           in w { wLeaves = lv, wAll = al }

leafHash :: [Nd] -> Word32
leafHash ls = hashNums (concat [ [nX l, nY l, nW l, nH l, i2d (nCol l)] | l <- ls ])

-- 線分を長方形の中だけに切る（リャン＝バルスキー法）
clipRect :: Float -> Float -> Float -> Float -> (Float, Float) -> (Float, Float) -> Picture
clipRect rx0 ry0 rw rh (x1, y1) (x2, y2) =
  let dx = x2 - x1
      dy = y2 - y1
      edges = [(-dx, x1 - rx0), (dx, rx0 + rw - x1), (-dy, y1 - ry0), (dy, ry0 + rh - y1)]
      step (t0, t1) (p, q)
        | p == 0 = if q < 0 then (1, 0) else (t0, t1)
        | p < 0 = (max t0 (q / p), t1)
        | otherwise = (t0, min t1 (q / p))
      (a, b) = foldl' step (0, 1) edges
  in if a < b then Line [(x1 + a * dx, y1 + a * dy), (x1 + b * dx, y1 + b * dy)] else Blank

draw :: Env -> World -> Picture
draw env w = view env
  [ paperBoard env
  , hudTitle env "Recursive subdivision: split a rectangle in 2, then split each part by the same rule"
      "Up/Down deepest level   <- -> split chance   1 2 3 split ratios   mouse: rectangle <-> tree   N new seed   S save image"
  , Pictures [ Pictures [ Color (col (at' pal8 (nCol lf) ink)) (rectTL (x + 2) (y + 2) (wd - 4) (ht - 4))
                        , if nCol lf `mod` 3 == 0 && wd > 12 && ht > 12        -- 3 つに 1 つは、ペンの斜線で塗る
                            then Color (colA 150 ink) (Pictures [ clipRect (x + 2) (y + 2) (wd - 4) (ht - 4) (x + s2, y + ht) (x + s2 + ht, y) | s2 <- takeWhile (< wd) (iterate (+ 7) (negate ht)) ])
                            else Blank ]
             | lf <- wLeaves w, let (x, y, wd, ht) = scr lf ]
  , case hov of
      Just h -> let (x, y, wd, ht) = scr h in Color (col redc) (frameTL 4 (x + 6) (y + 6) (wd - 12) (ht - 12))
      Nothing -> Blank
  -- ---- 右：分け方の木
  , panelBox (tx0 - 14) (ty0 - 24) (tw + 28) (th + 48)
  , Color (col linec) (Pictures [ lineW 1.5 (txp nd, typ nd) (txp k, typ k) | nd <- wAll w, k <- nKids nd ])
  , case hov of
      Just h -> let pathNodes = sortBy (comparing nD) [ nd | nd <- wAll w, nX nd <= nX h + 1e-12, nY nd <= nY h + 1e-12, nX nd + nW nd >= nX h + nW h - 1e-12, nY nd + nH nd >= nY h + nH h - 1e-12 ]
                in Color (col redc) (polyline 3 [ (txp nd, typ nd) | nd <- pathNodes ])
      Nothing -> Blank
  , Pictures [ if null (nKids nd) then Pictures [ Color (col (at' pal8 (nCol nd) ink)) (rectTL (txp nd - 4) (typ nd - 4) 8 8)
                                                , Color (col (if isHov nd then redc else ink)) (frameTL (if isHov nd then 3 else 1) (txp nd - 4) (typ nd - 4) 8 8) ]
               else Color (col dimc) (circleAt (txp nd) (typ nd) 6)
             | nd <- wAll w ]
  , memo "root (the first rectangle)" tx0 (ty0 - 6) dimc 14
  , memo ("leaves " ++ show nL ++ ", nodes " ++ show (length (wAll w)) ++ " (= 2 x leaves - 1), deepest " ++ show dmax) 700 ty ink 15
  , memo ("max level " ++ show (wMaxD w) ++ "   split chance " ++ jsNum (at' pSplits (wPs w) 0) ++ "   ratios: " ++ at' rNames (wRat w) "") 700 (ty + 26) ink 15
  , memo ("sum of leaf areas = " ++ fmtN area 12 ++ " (original = 1)") 700 (ty + 52) teal 15
  , case hov of
      Just h -> memo ("this rectangle: level " ++ show (nD h) ++ ", area " ++ fmtN (nW h * nH h) 4 ++ " (product of ratios)") 700 (ty + 78) redc 14
      Nothing -> memo "put the mouse on a rectangle to see its path (red)" 700 (ty + 78) dimc 14
  , memo ("seed " ++ show (wSeed8 w) ++ "   hash " ++ hex8 (leafHash (wLeaves w))) 700 (ty + 104) dimc 14
  , drawSelfTest env (wTest w) ]
  where
    scr lf = (ax8 + f2 (nX lf) * as8, ay8 + f2 (nY lf) * as8, f2 (nW lf) * as8, f2 (nH lf) * as8)
    (mx, my) = mouseP env
    hov = case [ lf | lf <- wLeaves w, let (x, y, wd, ht) = scr lf, mx >= x, mx < x + wd, my >= y, my < y + ht ] of
      [] -> Nothing
      hs -> Just (lastOr (headOr undefinedNd hs) hs)   -- p5.js 版と同じく、あとの葉が勝つ
    isHov nd = case hov of
      Just h -> null (nKids nd) && nX h == nX nd && nY h == nY nd && nW h == nW nd && nH h == nH nd
      Nothing -> False
    tx0 = 700
    ty0 = 150
    tw = 520
    th = 330
    nL = length (wLeaves w)
    dmax = maximum (1 : map nD (wLeaves w))
    txp nd = tx0 + f2 ((nTx nd + 0.5) / i2d (max 1 nL)) * tw
    typ nd = ty0 + i2f (nD nd) / i2f dmax * th
    ty = ty0 + th + 60
    area = sumOf [ nW l * nH l | l <- wLeaves w ]

undefinedNd :: Nd
undefinedNd = Nd 0 0 0 0 0 [] 0 0

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (SpecialKey k) Down _ _ -> pure (remake (case k of
    KeyUp -> w { wMaxD = min 9 (wMaxD w + 1) }
    KeyDown -> w { wMaxD = max 1 (wMaxD w - 1) }
    KeyRight -> w { wPs = min (length pSplits - 1) (wPs w + 1) }
    KeyLeft -> w { wPs = max 0 (wPs w - 1) }
    _ -> w))
  EventKey (Char c) Down _ _
    | c >= '1' && c <= '3' -> pure (remake w { wRat = fromEnum c - fromEnum '1' })
    | c == 'n' || c == 'N' -> pure (remake w { wSeed8 = wSeed8 w + 1 })
    | c == 's' || c == 'S' -> saveSvg ("subdivision_" ++ show (wSeed8 w)) env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 分ける確率を 1 にすると、どの長方形も同じ深さまで分かれる。0.5 にすると？
-- 2. 比を「半分だけ」にすると整った印象、「1/3・1/2・2/3」だと？ 黄金比は？
-- 3. ★ pal8 の色や、同じ色を何回入れるか（色の割合）を変えて、自分のパレットをつくろう
-- 4. 細長い長方形は長い方向を切る（1.3 倍）。この数を 1 にすると絵はどう変わる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let runs = [ makeDivision s 7 0.8 (at' ratios k [0.5]) | s <- [1 .. 6 :: Int], k <- [0 .. 2] ]
      okA = and [ abs (sumOf [ nW l * nH l | l <- lv ] - 1) <= 1e-9 | (lv, _) <- runs ]
      okN = and [ length al == 2 * length lv - 1 | (lv, al) <- runs ]
      okD = and [ all (\l -> nD l <= 7) lv | (lv, _) <- runs ]
      nLeaf = sum [ length lv | (lv, _) <- runs ]
      overlap a b = let ox = min (nX a + nW a) (nX b + nW b) - max (nX a) (nX b)
                        oy = min (nY a + nH a) (nY b + nH b) - max (nY a) (nY b)
                    in ox > 1e-9 && oy > 1e-9
      okO = and [ length lv >= 2 && not (or [ overlap a b | (i, a) <- zip [0 :: Int ..] lv, b <- drop (i + 1) lv ]) | (lv, _) <- runs ]
      hh s = leafHash (fst (makeDivision s 6 0.8 (at' ratios 1 [0.5])))
      one = fst (makeDivision 2 1 1 (at' ratios 0 [0.5]))
  in [ ("葉（塗った長方形）の面積の合計 = もとの長方形の面積 1（6 つの種 × 3 つの比、1e-9）", okA && length runs == 18)
     , ("どの 2 つの葉も重ならない（18 通りの葉 " ++ show nLeaf ++ " 個、どれも 2 個以上）", okO && nLeaf > 200)
     , ("節の数 = 2 × 葉の数 − 1（どの節も 0 か 2 つに分かれる）、葉の段 ≤ いちばん深い段", okN && okD)
     , ("同じ種なら同じ分け方と色（指紋が同じ）、種を変えると違う", hh 3 == hh 3 && hh 3 /= hh 4)
     , ("いちばん深い段 1・比 1/2 なら、ちょうど半分の 2 つ（面積 0.5 ずつ）", length one == 2 && all (\l -> near (nW l * nH l) 0.5 1e-15) one) ]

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
