-- ============================================
-- 81-06 1 行で描く迷路 ─ 各マスに「/」か「\」を確率 p で置くだけ。それだけで迷路のような模様になる。
-- 線で仕切られた「通路」（つながった白い部分）を、ユニオン・ファインドでまとめて、大きさで色分けする。
-- マスを 4 つの三角（上・右・下・左）に分け、斜め線で切られていない三角どうしと、となりのマスの向かい合う三角をつなぐ
-- （正方形の中の模様を並べるトゥルシェ・タイルはシリーズ 32 の 11 へ）
-- 操作：← → 確率 p / ↑↓ マスの大きさ / C 色分け / マウス 通路を調べる / N 新しい種 / S 画像を保存（SVG）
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

csz :: [Int]
csz = [14, 20, 28, 40]                        -- ★ マスの大きさの候補（px）

mzW, mzH, mzX, mzY :: Float
mzW = 720
mzH = 600
mzX = 40
mzY = 118

-- 通路の大きさの色（小 → 大）
pal6 :: [RGB]
pal6 = [(228, 222, 208), (200, 214, 222), (150, 196, 196), (92, 166, 168), (214, 170, 92), (206, 112, 72), (178, 52, 46)]

-- 迷路：横 W マス、縦 H マス。bits の i 番目が 1 なら「/」（左下 → 右上）、0 なら「\」
data Mz = Mz { mW, mH :: !Int, mBits :: !(U.Vector Int) }

data World = World
  { wSeed6  :: !Int
  , wP      :: !Double                        -- 「/」になる確率
  , wCsI    :: !Int
  , wColor  :: !Bool
  , wMz     :: !Mz
  , wRoot   :: !(U.Vector Int)                -- 三角ごとの代表
  , wSize   :: !(U.Vector Int)                -- 代表ごとの三角の数（代表でなければ 0）
  , wCs     :: !Float
  , wPic    :: Picture                        -- 迷路の絵（作り直したときだけ描く）
  , wTest   :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "81-06 Ten-print maze" (remake world0))
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure (remake world0 { wTest = selfTest })
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World 1 0.5 1 True (Mz 0 0 U.empty) U.empty U.empty 20 Blank []

makeMaze :: Int -> Int -> Int -> Double -> Mz
makeMaze s w h p = Mz w h (U.fromList (withSeed s (replicateR (w * h) (fmap (\u -> if u < p then 1 else 0) rnd))))

-- 三角の番号：マス (x, y) の 上 = 4i、右 = 4i+1、下 = 4i+2、左 = 4i+3（i = y·W + x）
-- ユニオン・ファインド：つながった三角をまとめる → 代表の番号
ufComponents :: Mz -> U.Vector Int
ufComponents (Mz w h bits) = ufRoots (4 * w * h) prs
  where
    prs = concat [ (if bits U.! (y * w + x) == 1 then [(i, i + 3), (i + 1, i + 2)]    -- 「/」：上と左、右と下が同じ側
                    else [(i, i + 1), (i + 2, i + 3)])                                 -- 「\」：上と右、下と左
                   ++ [ (i + 1, 4 * (y * w + x + 1) + 3) | x + 1 < w ]                 -- 右のマスの左
                   ++ [ (i + 2, 4 * ((y + 1) * w + x)) | y + 1 < h ]                   -- 下のマスの上
                 | y <- [0 .. h - 1], x <- [0 .. w - 1], let i = 4 * (y * w + x) ]

-- 幅優先探索のための「となりの三角」（ユニオン・ファインドとは別に書いた）
neighborsOf :: Mz -> Int -> [Int]
neighborsOf (Mz w h bits) t =
  let c = t `div` 4
      d = t `mod` 4
      x = c `mod` w
      y = c `div` w
      slash = bits U.! c == 1
      mate = if slash then [3, 2, 1, 0] !! d else [1, 0, 3, 2] !! d
  in [4 * c + mate] ++ [ 4 * (c - w) + 2 | d == 0, y > 0 ] ++ [ 4 * (c + w) | d == 2, y < h - 1 ]
     ++ [ 4 * (c + 1) + 3 | d == 1, x < w - 1 ] ++ [ 4 * (c - 1) + 1 | d == 3, x > 0 ]

-- 幅優先の塗りつぶしで、通路に 0, 1, 2, … の番号 → (番号, 通路の数)
bfsComponents :: Mz -> (U.Vector Int, Int)
bfsComponents m = runST $ do
  let n = 4 * mW m * mH m
  lab <- UM.replicate n (-1)
  q <- UM.replicate (max 1 n) 0
  let flood k s = do
        UM.write lab s k
        UM.write q 0 s
        let loop hd tl = when (hd < tl) $ do
              t <- UM.read q hd
              tl' <- foldlM' (\tl1 u -> do
                        l <- UM.read lab u
                        if l < 0 then UM.write lab u k >> UM.write q tl1 u >> pure (tl1 + 1) else pure tl1) tl (neighborsOf m t)
              loop (hd + 1) tl'
        loop 0 1
      go s k | s >= n = pure k
             | otherwise = do
                 l <- UM.read lab s
                 if l >= 0 then go (s + 1) k else flood k s >> go (s + 1) (k + 1)
  cnt <- go 0 0
  v <- U.freeze lab
  pure (v, cnt)

foldlM' :: Monad m => (b -> a -> m b) -> b -> [a] -> m b
foldlM' _ !z [] = pure z
foldlM' f !z (x : xs) = f z x >>= \z' -> foldlM' f z' xs

-- 代表ごとの数
sizesOf :: U.Vector Int -> U.Vector Int
sizesOf root = U.accumulate (+) (U.replicate (U.length root) 0) (U.map (\r -> (r, 1)) root)

nonZero :: U.Vector Int -> [Int]
nonZero = filter (> 0) . U.toList

log2D :: Double -> Double
log2D v = logBase 2 v

remake :: World -> World
remake w =
  let cs = at' csz (wCsI w) 20
      gw = floor (mzW / i2f cs)
      gh = floor (mzH / i2f cs)
      m = makeMaze (wSeed6 w) gw gh (wP w)
      root = ufComponents m
      sz = sizesOf root
      c = i2f cs
      colOf t = at' pal6 (min 6 (floorI (log2D (i2d (sz U.! (root U.! t)) / 2) / 1.6))) (0, 0, 0)
      -- 同じ側の 2 つの三角は同じ通路なので、マスの半分（直角三角形）を 1 つの色でぬる
      halves = [ Color (col (colOf t)) (Polygon tri)
               | y <- [0 .. gh - 1], x <- [0 .. gw - 1], let i = y * gw + x, let x0 = mzX + i2f x * c, let y0 = mzY + i2f y * c
               , (t, tri) <- if mBits m U.! i == 1
                               then [(4 * i, [(x0, y0), (x0 + c, y0), (x0, y0 + c)]), (4 * i + 1, [(x0 + c, y0), (x0 + c, y0 + c), (x0, y0 + c)])]
                               else [(4 * i, [(x0, y0), (x0 + c, y0), (x0 + c, y0 + c)]), (4 * i + 2, [(x0, y0), (x0 + c, y0 + c), (x0, y0 + c)])] ]
      sw = max 1.5 (c / 9)
      strokes = [ if mBits m U.! (y * gw + x) == 1 then lineW sw (x0, y0 + c) (x0 + c, y0) else lineW sw (x0, y0) (x0 + c, y0 + c)
                | y <- [0 .. gh - 1], x <- [0 .. gw - 1], let x0 = mzX + i2f x * c, let y0 = mzY + i2f y * c ]
      pic = Pictures [ Color (col panelc) (rectTL mzX mzY (i2f gw * c) (i2f gh * c))
                     , if wColor w then Pictures halves else Blank
                     , Color (col ink) (Pictures strokes) ]
  in w { wMz = m, wRoot = root, wSize = sz, wCs = c, wPic = pic }

-- 画面の点 → 三角の番号（外なら −1）
triAt :: World -> (Float, Float) -> Int
triAt w (px, py) =
  let Mz gw gh _ = wMz w
      cs = wCs w
      x = floor ((px - mzX) / cs) :: Int
      y = floor ((py - mzY) / cs) :: Int
      u = (px - mzX) / cs - i2f x - 0.5
      v = (py - mzY) / cs - i2f y - 0.5
      d = if abs u > abs v then (if u > 0 then 1 else 3) else if v > 0 then 2 else 0
  in if x < 0 || y < 0 || x >= gw || y >= gh then -1 else 4 * (y * gw + x) + d

draw :: Env -> World -> Picture
draw env w = view env
  [ paperBoard env
  , hudTitle env "Ten-print maze: put '/' or '\\' in each cell with chance p"
      "<- -> chance p   Up/Down cell size   C colour by size   mouse: inspect a passage   N new seed   S save image"
  , wPic w
  , if hov >= 0
      then Color (col redc) (Pictures [ circleAt x y (max 3 (cs / 5))
                                      | k <- [0 .. U.length root - 1], root U.! k == hov
                                      , let c = k `div` 4, let d = k `mod` 4
                                      , let x = mzX + (i2f (c `mod` gw) + 0.5) * cs + [0, 0.25, 0, -0.25] !! d * cs
                                      , let y = mzY + (i2f (c `div` gw) + 0.5) * cs + [-0.25, 0, 0.25, 0] !! d * cs ])
      else Blank
  -- ---- 右：数とヒストグラム
  , memo ("chance p (of '/') = " ++ fmtN (wP w) 2) rx 140 redc 20
  , memo (show gw ++ " x " ++ show gH ++ " cells = " ++ show n ++ " triangles  seed " ++ show (wSeed6 w)) rx 170 ink 15
  , memo ("passages " ++ show (length sizes) ++ ", largest " ++ show big ++ " tri (" ++ fmtN (100 * i2d big / i2d n) 1 ++ "%)") rx 196 ink 15
  , if hov >= 0
      then memo ("passage under mouse: " ++ show hs ++ " tri (= " ++ fmtN (i2d hs / 4) 2 ++ " cells)") rx 222 redc 14
      else memo "put the mouse on the maze to mark a passage" rx 222 dimc 14
  , plotAxes g "passage size (2^k x 2 tri)" "number of passages" [0, 2, 4, 6, 8, 10] [0, i2d (jsRound (gy1 g / 2)), i2d (jsRound (gy1 g))]
  , Pictures [ Color (col (at' pal6 (min 6 (floorI (i2d i / 1.6))) ink)) (rectTL (gX g (i2d i) + 2) (gY g (i2d k)) (gX g (i2d i + 1) - gX g (i2d i) - 4) (gy g + gh g - gY g (i2d k)))
             | (i, k) <- zip [0 :: Int ..] cnt ]
  , memo "p = 0.5: big passages are rare;" rx 560 ink 14
  , memo ("p near 0 or 1: long diagonal passages") rx 582 ink 14
  , memo ("(p = 1: passages = width + height = " ++ show (gw + gH) ++ ")") rx 604 ink 14
  , memo "Union-find: just 'join' and 'find the" rx 636 dimc 14
  , memo "representative' groups every passage at once" rx 656 dimc 14
  , memo "(same answer as a breadth-first flood fill)" rx 676 dimc 14
  , drawSelfTest env (wTest w) ]
  where
    Mz gw gH _ = wMz w
    cs = wCs w
    root = wRoot w
    t = triAt w (mouseP env)
    hov = if t >= 0 then root U.! t else -1
    hs = if hov >= 0 then wSize w U.! hov else 0
    rx = 800
    sizes = nonZero (wSize w)
    big = maximum (0 : sizes)
    n = U.length root
    nb = 10
    cnt = [ length [ () | s <- sizes, min (nb - 1) (floorI (log2D (i2d s / 2))) == b ] | b <- [0 .. nb - 1] ]
    g = G (rx + 40) 280 380 220 0 (i2d nb) 0 (i2d (maximum (0 : cnt)) * 1.1)

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (SpecialKey k) Down _ _ -> pure (remake (case k of
    KeyRight -> w { wP = min 1 (i2d (jsRound (wP w * 20 + 1)) / 20) }
    KeyLeft -> w { wP = max 0 (i2d (jsRound (wP w * 20 - 1)) / 20) }
    KeyUp -> w { wCsI = min (length csz - 1) (wCsI w + 1) }
    KeyDown -> w { wCsI = max 0 (wCsI w - 1) }
    _ -> w))
  EventKey (Char c) Down _ _
    | c == 's' || c == 'S' -> saveSvg ("maze_" ++ show (wSeed6 w)) env (draw env w) >> pure w
    | c == 'c' || c == 'C' -> pure (remake w { wColor = not (wColor w) })
    | c == 'n' || c == 'N' -> pure (remake w { wSeed6 = wSeed6 w + 1 })
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. p を 0.5 → 0.8 → 1.0 と上げて、いちばん大きい通路の割合がどう変わるか見よう
-- 2. マスを小さくする（↓）と、いちばん大きい通路の割合は？（マスの数が増えると「つながる」はどう変わる？）
-- 3. 「/」「\」の代わりに、マスの中に四分円を 2 つ置く規則に変えてみよう（シリーズ 32 の 11 も見てみよう）
-- 4. いちばん大きい通路だけを塗る、通路の大きさで線の太さを変える、など自分の色分けを考えよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let same (s, p) =
        let m = makeMaze s 23 17 p
            root = ufComponents m
            (lab, k) = bfsComponents m
            prs = U.toList (U.zip root lab)
            distinct xs = length (dedup (sortBy compare xs))
        in distinct prs == k && distinct (map fst prs) == k && distinct (map snd prs) == k && k >= 2   -- 代表 ↔ 番号 が 1 対 1
      cases = [ (s, p) | s <- [1, 2, 3], p <- [0.3, 0.5, 0.8] ]
      m1 = makeMaze 1 23 17 1
      m0 = makeMaze 1 23 17 0
      tot = sum (nonZero (sizesOf (ufComponents (makeMaze 5 23 17 0.5))))
      hb s = hashNums (map i2d (U.toList (mBits (makeMaze s 30 20 0.5))))
  in [ ("ユニオン・ファインドの通路分け = 幅優先の塗りつぶし（3 つの種 × 3 つの p、どれも通路が 2 つ以上）", all same cases && length cases == 9)
     , ("全部「/」でも全部「\\」でも、通路の数 = 横 + 縦 = 40（閉じた式）", length (nonZero (sizesOf (ufComponents m1))) == 40 && length (nonZero (sizesOf (ufComponents m0))) == 40 && snd (bfsComponents m1) == 40)
     , ("通路の大きさを全部足すと、三角の数 4 × 23 × 17 にもどる", tot == 4 * 23 * 17)
     , ("同じ種なら同じ迷路（指紋が同じ）、種を変えると違う迷路", hb 7 == hb 7 && hb 7 /= hb 8) ]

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

-- ---- ユニオン・ファインド：「同じグループか」をすばやく調べる。つなぐ union、代表を探す find
-- n 個の点と、つなぐ組 (i, j) のリスト → 各点の代表（いちばん小さい番号）
ufFind :: UM.MVector s Int -> Int -> ST s Int
ufFind a i = do
  p <- UM.read a i
  if p == i then pure i else do
    gp <- UM.read a p
    UM.write a i gp                           -- 道を半分に縮める
    ufFind a gp

ufUnion :: UM.MVector s Int -> Int -> Int -> ST s ()
ufUnion a i j = do
  ri <- ufFind a i
  rj <- ufFind a j
  when (ri /= rj) (if ri < rj then UM.write a rj ri else UM.write a ri rj)   -- 小さい番号を代表に

ufRoots :: Int -> [(Int, Int)] -> U.Vector Int
ufRoots n prs = runST $ do
  a <- U.thaw (U.enumFromN 0 n)
  forM_ prs (\(i, j) -> when (i >= 0 && j >= 0 && i < n && j < n) (ufUnion a i j))
  forM_ [0 .. n - 1] (\i -> ufFind a i >>= UM.write a i)
  U.freeze a

-- ---- グラフの道具：G { 左上 x y, 幅 w, 高さ h, x の範囲 x0〜x1, y の範囲 y0〜y1 }
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX :: G -> Double -> Float
gX g v = gx g + f2 (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g

gY :: G -> Double -> Float
gY g v = gy g + gh g - f2 (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

-- 枠と目盛り（目盛りの数は有効数字 4 桁）、x 軸と y 軸の名前
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures
  [ Color (col panelc) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Color (col linec) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , Pictures [ sayT (precN 4 v) (gX g v) (gy g + gh g + 4) 14 (col dimc) True | v <- xt ]
  , Pictures [ sayRM (precN 4 v) (gx g - 5) (gY g v) 14 (col dimc) | v <- yt ]
  , sayR xl (gx g + gw g) (gy g + gh g + 34) 14 (col ink)
  , say yl (gx g) (gy g - 8) 14 (col ink) ]

-- arr !! i を x = xOf i に。長いときは間引いて 600 点まで
drawCurveX :: G -> [Double] -> Color -> Float -> (Int -> Double) -> Picture
drawCurveX g arr c sw xOf =
  let n = length arr
      stride = max 1 ((n + 599) `div` 600)
      pts = [ (gX g (xOf i), gY g v) | (i, v) <- zip [0 ..] arr, i `mod` stride == 0, isFin v ]
  in Color c (polyline sw pts)

-- arr !! i を x = i に
drawCurve :: G -> [Double] -> RGB -> Float -> Picture
drawCurve g arr c sw = drawCurveX g arr (col c) sw i2d

-- arr !! i を x = xs !! i に
drawCurveXs :: G -> [Double] -> [Double] -> RGB -> Float -> Picture
drawCurveXs g arr xs c sw = let xv = U.fromList xs in drawCurveX g arr (col c) sw (\i -> outAt xv i)

-- 凡例：items = [(色, 名前, 点線か)]
legend :: Float -> Float -> [(RGB, String, Bool)] -> Picture
legend x y items = Pictures
  [ Pictures [ Color (col c) (if dsh then dashLine 3 x yy (x + 18) yy 4 3 else lineW 3 (x, yy) (x + 18, yy)), sayLM s (x + 26) yy 14 (col ink) ]
  | (k, (c, s, dsh)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]

log10Safe :: Double -> Double
log10Safe v = logBase 10 (maxN 1e-12 v)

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
