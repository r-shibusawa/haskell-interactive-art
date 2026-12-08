-- ============================================
-- 83-09 細胞分裂で区切る ─ 1 つの大きな細胞（多角形）を、くり返し 2 つに分ける。分けるのは、いま いちばん大きな細胞。
-- 分け方の規則：1 いちばん長い向きに垂直な線で、重心を通して分ける（細長い細胞を短く切る）/ 2 縦と横を交互に / 3 ランダムな向き。
-- 規則を変えるだけで、模様ががらりと変わる。面積は分けても変わらない（点の集まりから区切るボロノイ図はシリーズ 22 へ）
-- 操作：1 2 3 分け方の規則 / A 選び方（大きい順 ⇔ ランダム）/ C 入れ物（長方形 ⇔ 円）/ ↑↓ 線のずれ / N 新しい種 / R 最初から / S 保存（SVG）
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

cap9 :: Int
cap9 = 700                                    -- ★ 細胞の数の上限

jits :: [Double]
jits = [0, 0.1, 0.25]                         -- ★ 分ける線を重心からずらす大きさ（細胞の大きさに対する割合）の候補

type Poly = [V2]

-- 細胞：形（凸多角形）、何回分かれたか、色の位置（0〜1）
data Cell = Cell { cP :: Poly, cGen :: !Int, cHue :: !Double }

-- 細胞の集まり：細胞のリスト、乱数、規則（0 1 2）、ランダムに選ぶか、線のずれ、分けた回数、記録（親の面積, 子 1, 子 2）
data Cells = Cells { clL :: [Cell], clR :: !Rng, clRule :: !Int, clPickRand :: !Bool, clJit :: !Double, clSplits :: !Int, clLog :: [(Double, Double, Double)] }

data World = World
  { wRule, wJitI, wSeed, wFrame :: !Int
  , wPickRand, wCirc :: !Bool
  , wCl     :: Cells
  , wTest   :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "83-09 Cell division" (restart 1280 800 world0))
  { skBack  = col bgc
  , skStart = \env -> do
      let rs = selfTest
      printSelfTest rs
      pure (restart (envW env) (envH env) world0 { wTest = rs })
  , skStep  = \_ _ w -> pure (step w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World 0 1 1 0 False False (makeCells [] 1 0 False 0) []

-- 符号つきの面積（反時計回りで正）
polyArea :: Poly -> Double
polyArea ps = foldl' (\a ((x0, y0), (x1, y1)) -> a + (x0 * y1 - x1 * y0)) 0 (zip ps (drop 1 ps ++ take 1 ps)) / 2

polyCentroid :: Poly -> V2
polyCentroid ps =
  let a = polyArea ps
      (cx, cy) = foldl' (\(sx, sy) ((x0, y0), (x1, y1)) -> let c = x0 * y1 - x1 * y0 in (sx + (x0 + x1) * c, sy + (y0 + y1) * c)) (0, 0) (zip ps (drop 1 ps ++ take 1 ps))
  in (cx / (6 * a), cy / (6 * a))

-- いちばん長い向き：面の 2 次モーメント（重心のまわり）の主軸
longAxis :: Poly -> Double
longAxis ps =
  let (gx, gy) = polyCentroid ps
      (xx, yy, xy) = foldl' (\(sxx, syy, sxy) ((a0, b0), (a1, b1)) ->
                        let x0 = a0 - gx; y0 = b0 - gy; x1 = a1 - gx; y1 = b1 - gy; c = x0 * y1 - x1 * y0
                        in (sxx + c * (x0 * x0 + x0 * x1 + x1 * x1), syy + c * (y0 * y0 + y0 * y1 + y1 * y1), sxy + c * (x0 * y1 + 2 * x0 * y0 + 2 * x1 * y1 + x1 * y0)))
                     (0, 0, 0) (zip ps (drop 1 ps ++ take 1 ps))
      ar = polyArea ps
      sg = if ar > 0 then 1 else if ar < 0 then -1 else 1      -- 回る向きが逆なら符号を直す
  in 0.5 * atan2 (sg * 2 * (xy / 24)) (sg * (xx / 12 - yy / 12))

-- 点 (px, py) を通り、向き n に垂直な線で、凸多角形を 2 つに分ける
cutPoly :: Poly -> Double -> Double -> Double -> Double -> Maybe (Poly, Poly)
cutPoly ps px py nx ny =
  let s = [ (x - px) * nx + (y - py) * ny | (x, y) <- ps ]
      sv = U.fromList s
      pv = V.fromList ps
      m = length ps
      go i (as, bs) | i >= m = (reverse as, reverse bs)
                    | otherwise =
                        let j = (i + 1) `mod` m
                            si = sv U.! i
                            sj = sv U.! j
                            pi' = pv V.! i
                            pj = pv V.! j
                            (as1, bs1) = if si <= 0 then (pi' : as, bs) else (as, pi' : bs)
                        in if (si < 0 && sj > 0) || (si > 0 && sj < 0)
                             then let t = si / (si - sj)
                                      q = (fst pi' + (fst pj - fst pi') * t, snd pi' + (snd pj - snd pi') * t)
                                  in go (i + 1) (q : as1, q : bs1)
                             else go (i + 1) (as1, bs1)
      (a, b) = go 0 ([], [])
  in if length a >= 3 && length b >= 3 then Just (a, b) else Nothing

makeCells :: Poly -> Int -> Int -> Bool -> Double -> Cells
makeCells p0 sd rule pr jit = Cells [Cell p0 0 0.5] (rngOf sd) rule pr jit 0 []

-- 細胞を 1 つ選んで 2 つに分ける →（分けられたか, 新しい状態）
divide :: Cells -> (Bool, Cells)
divide st =
  let cells = clL st
      areas = map (abs . polyArea . cP) cells
      av = U.fromList areas
      na = U.length av
      (k, g1) = if clPickRand st
                  then let (u0, g) = rndOf (clR st)                                 -- 面積に比例した確率
                           go kk u = if kk < na - 1 && u >= av U.! kk then go (kk + 1) (u - av U.! kk) else kk
                       in (go 0 (u0 * foldl' (+) 0 areas), g)
                  else (foldl' (\b i -> if av U.! i > av U.! b then i else b) 0 [1 .. na - 1], clR st)   -- いちばん大きい細胞
      c = cells !! k
      (gx, gy) = polyCentroid (cP c)
      (a, g2) = case clRule st of
                  0 -> (longAxis (cP c), g1)
                  1 -> (if odd (cGen c) then pi / 2 else 0, g1)
                  _ -> let (u, g) = rndOf g1 in (u * pi, g)
      (u2, g3) = rndOf g2
      off = (u2 * 2 - 1) * clJit st * sqrt (av U.! k)     -- 長い向き a に垂直な線 = 向き a を法線にした線
      nx = cos a
      ny = sin a
  in case cutPoly (cP c) (gx + nx * off) (gy + ny * off) nx ny of
       Nothing -> (False, st { clR = g3 })
       Just (pa, pb) ->
         let (u3, g4) = rndOf g3
             dh = (u3 - 0.5) * 0.3
             kids = [Cell pa (cGen c + 1) (clampv (cHue c + dh) 0 1), Cell pb (cGen c + 1) (clampv (cHue c - dh) 0 1)]
         in (True, st { clL = take k cells ++ kids ++ drop (k + 1) cells, clR = g4, clSplits = clSplits st + 1
                      , clLog = clLog st ++ [(av U.! k, abs (polyArea pa), abs (polyArea pb))] })

container9 :: Float -> Float -> Bool -> Poly
container9 width height circ =
  let x0 = 40
      y0 = 100
      w = realToFrac width - 420
      h = realToFrac height - 140
      r = min w h / 2
  in if not circ then [(x0, y0), (x0 + w, y0), (x0 + w, y0 + h), (x0, y0 + h)]
     else [ (x0 + w / 2 + r * cos t, y0 + h / 2 + r * sin t) | i <- [0 .. 71 :: Int], let t = (2 * pi * i2d i) / 72 ]

restart :: Float -> Float -> World -> World
restart width height w = w { wCl = makeCells (container9 width height (wCirc w)) (wSeed w) (wRule w) (wPickRand w) (jits !! wJitI w) }

cellCol :: Cell -> RGB
cellCol c =
  let h = cHue c
      base = if h < 0.5 then mixCol leaf ochre (h * 2) else mixCol ochre coral (h * 2 - 1)
  in mixCol base panelc (0.35 + 0.04 * i2d (min 8 (cGen c)))

step :: World -> World
step w =
  let fr = wFrame w + 1
      cl = if fr `mod` 2 == 0 && length (clL (wCl w)) < cap9 then snd (divide (wCl w)) else wCl w
  in w { wFrame = fr, wCl = cl }

draw :: Env -> World -> Picture
draw env w =
  let cells = clL (wCl w)
      pt (x, y) = (f2 x, f2 y)
      tot = foldl' (\s c -> s + abs (polyArea (cP c))) 0 cells
      rx = envW env - 360
      n = length cells
      info = [ ("cells " ++ show n ++ " / " ++ show cap9 ++ (if n >= cap9 then " (cap)" else ""), ink, 16)
             , ("rule: " ++ ["across the longest axis", "alternate | and -", "random direction"] !! wRule w, coral, 14)
             , ("pick: " ++ (if wPickRand w then "random (by area)" else "the largest cell"), coral, 14)
             , ("box " ++ (if wCirc w then "circle" else "rect") ++ ", offset " ++ jsNum (jits !! wJitI w) ++ ", seed " ++ show (wSeed w), dimc, 14)
             , ("total cell area " ++ fmtN tot 1, leaf, 15)
             , ("starting area   " ++ fmtN (abs (polyArea (container9 (envW env) (envH env) (wCirc w)))) 1, leaf, 15)
             , ("Splitting keeps the total area", dimc, 14)
             , ("Colour: drifts from the parent", dimc, 14) ]
  in view env
       [ paperBoard env
       , hudTitle env "Cell division: split the largest cell along a line chosen by a rule" "1 2 3 rule   A pick (largest <-> random)   C box (rectangle <-> circle)   Up/Down line offset   N new seed   R restart   S save"
       , Pictures [ Pictures [ Color (col (cellCol c)) (Polygon (map pt (cP c)))
                             , Color (col bgc) (polyline 3 (map pt (cP c ++ take 1 (cP c)))) ] | c <- cells ]
       , panelBox rx 100 330 320
       , Pictures [ note s (rx + 16) (134 + i2f i * 36) c z | (i, (s, c, z)) <- zip [0 :: Int ..] info ]
       , drawSelfTest env (wTest w) ]

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (SpecialKey KeyUp) Down _ _ -> re w { wJitI = min (length jits - 1) (wJitI w + 1) }
  EventKey (SpecialKey KeyDown) Down _ _ -> re w { wJitI = max 0 (wJitI w - 1) }
  EventKey (Char ch) Down _ _
    | ch `elem` "123" -> re w { wRule = fromEnum ch - fromEnum '1' }
    | ch `elem` "aA" -> re w { wPickRand = not (wPickRand w) }
    | ch `elem` "cC" -> re w { wCirc = not (wCirc w) }
    | ch `elem` "nN" -> re w { wSeed = wSeed w + 1 }
    | ch `elem` "rR" -> re w
    | ch `elem` "sS" -> do { saveSvg "cell_division" env (draw env w); pure w }
  _ -> pure w
  where re w' = pure (restart (envW env) (envH env) w')

-- ---------- やってみよう ----------
-- 1. 規則 1 と 2 をくらべよう。1 は細長い細胞ができにくい。なぜ？
-- 2. A でランダムな選び方にすると、大きな細胞と小さな細胞がまざる
-- 3. 線のずれを 0 にすると、規則 2 は完全な方眼になる（長方形の入れ物で）
-- 4. 細胞の色を「分けた回数」で決めると、どこがよく分かれたかが見える（cellCol）

-- ---- 自己テスト（p5.js 版と同じ項目）
selfTest :: [(String, Bool)]
selfTest =
  let rectP = [(0, 0), (500, 0), (500, 300), (0, 300)]
      a0 = abs (polyArea rectP)
      divN k st = iterate (snd . divide) st !! k
      runs = [ divN 300 (makeCells rectP 3 rule pr 0.2) | rule <- [0, 1, 2], pr <- [False, True] ]
      tot st = foldl' (\s c -> s + abs (polyArea (cP c))) 0 (clL st)
      ok = all (\st -> near (tot st / a0) 1 1e-9 && length (clL st) == 301) runs
      okEach = and [ near ((a + b) / p) 1 1e-9 | st <- runs, (p, a, b) <- clLog st ]
      sgn v = if v > 0 then 1 else if v < 0 then -1 else 0 :: Int
      convex ps = let pv = V.fromList ps
                      m = V.length pv
                      crs = [ cr | i <- [0 .. m - 1], let (ax, ay) = pv V.! i, let (bx, by) = pv V.! ((i + 1) `mod` m), let (dx, dy) = pv V.! ((i + 2) `mod` m)
                                 , let cr = (bx - ax) * (dy - by) - (by - ay) * (dx - bx), abs cr > 1e-7 ]
                  in all (== sgn (headOr 0 crs)) (map sgn crs)
      okConv = and [ convex (cP c) | st <- runs, c <- clL st ]
      s1 = snd (divide (makeCells [(0, 0), (400, 0), (400, 100), (0, 100)] 1 0 False 0))
      xsAll = [ x | c <- clL s1, (x, _) <- cP c ]
      sq = [(0, 0), (10, 0), (10, 10), (0, 10)]
      hh st = foldl' (\h (x, y) -> hashInts (hashInts h (q6 x)) (q6 y)) hashStart [ v | c <- clL st, v <- cP c ]
      ha = hh (divN 50 (makeCells rectP 5 2 True 0.2))
      hb = hh (divN 50 (makeCells rectP 5 2 True 0.2))
      hc = hh (divN 50 (makeCells rectP 6 2 True 0.2))
  in [ ("300 回分けたあとの面積の合計 = はじめの面積（相対 1e-9、3 つの規則 × 2 つの選び方）、細胞は 301 個", ok)
     , ("1 回ごとに：分けた 2 つの面積の和 = 親の面積（1e-9）", okEach)
     , ("細胞はいつも凸多角形（へこみがない）", okConv)
     , ("規則 1：横長 400 × 100 の細胞は、縦の線（x = 200）で半分ずつに分かれる", near (abs (polyArea (cP (headOr (Cell [] 0 0) (clL s1))))) 20000 1e-6 && all (\x -> near x 0 1e-6 || near x 200 1e-6 || near x 400 1e-6) xsAll)
     , ("重心と面積の式：10 × 10 の正方形 → 面積 100、重心 (5, 5)", near (polyArea sq) 100 1e-9 && near (fst (polyCentroid sq)) 5 1e-9 && near (snd (polyCentroid sq)) 5 1e-9)
     , ("同じ種 → 同じ区切り（座標を 1e-6 に丸めたハッシュ）、ちがう種 → ちがう区切り", ha == hb && ha /= hc) ]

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
