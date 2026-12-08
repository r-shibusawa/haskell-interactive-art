-- ============================================
-- 81-04 乱数で多角形 ─ 点を乱数で置いて、置いた順に結ぶ。初期のコンピュータアートでもよく使われた、いちばん素朴な手順。
-- 点の置き方を「一様分布（どこも同じ確率）」と「正規分布（真ん中に集まる）」で切り替える。
-- 正規分布の乱数は、一様乱数 2 つからボックス＝ミュラー法でつくる：r = √(−2 log u)、z = r·cos(2πv)、r·sin(2πv)
-- 操作：1 一様 / 2 正規 / ← → 点の数 / ↑↓ 正規分布の広がり σ / P 点を表示 / N 新しい種 / S 画像を保存（SVG）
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
import Data.Word (Word8)
nPts :: [Int]
nPts = [3, 5, 8, 13, 21, 34, 55, 89]          -- ★ 点の数の候補

sigmas :: [Double]
sigmas = [0.08, 0.12, 0.18, 0.25]             -- ★ 正規分布の広がり（枠の幅に対する割合）

nSamp :: Int
nSamp = 20000                                 -- ヒストグラムに使う乱数の数

-- 絵の枠
bx, by, bw, bh :: Float
bx = 50
by = 120
bw = 600
bh = 600

-- ヒストグラムの結果
data Hist = Hist { hC :: [Int], hLo, hHi, hM, hVa :: !Double, hN :: !Int, hWithin1 :: !Double }

data World = World
  { wSeed  :: !Int
  , wGauss :: !Bool
  , wN     :: !Int
  , wS     :: !Int
  , wShow  :: !Bool
  , wPoly  :: [V2]                            -- 点（枠の中の座標 0〜1）
  , wFill  :: Picture                         -- 偶奇の規則でぬった中身（一度だけつくる）
  , wHist  :: Hist
  , wTest  :: [(String, Bool)] }

world0 :: [(String, Bool)] -> World
world0 t = remake (World 1 False 4 1 True [] Blank (Hist [] 0 1 0 0 0 0) t)

main :: IO ()
main = runSketch (sketch "81-04 Random polygons" (world0 []))
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure (world0 selfTest)
  , skDraw  = draw
  , skEvent = event }

-- 正規分布なら標準正規（平均 0、分散 1）の 2 つ、一様なら 0〜1 の 2 つ
samplePair :: Bool -> R (Double, Double)
samplePair g = if g then boxMuller else do { a <- rnd; b <- rnd; pure (a, b) }

-- 点 n 個（枠の中の座標 0〜1）。正規分布なら中心 0.5、広がり sig
makePolygon :: Int -> Int -> Bool -> Double -> [V2]
makePolygon s n g sig = withSeed s (replicateR n (do
  (z0, z1) <- samplePair g
  pure (if g then (0.5 + sig * z0, 0.5 + sig * z1) else (z0, z1))))

-- nSamp 個の数のヒストグラム（正規分布は −4〜4、一様は 0〜1 を bins 等分）
makeHist :: Int -> Bool -> Int -> Hist
makeHist s g bins =
  let prs = withSeed s (replicateR ((nSamp + 1) `div` 2) (samplePair g))
      allv = concat [ [a, b] | (a, b) <- prs ]
      lo = if g then -4 else 0
      hi = if g then 4 else 1
      ks = [ k | v <- allv, let k = floorI (((v - lo) / (hi - lo)) * i2d bins), k >= 0, k < bins ]
      cnt = U.toList (U.accum (+) (U.replicate bins 0) [ (k, 1) | k <- ks ])
      n = length allv
      m = sumOf allv / i2d n
      va = sumOf [ (v - m) * (v - m) | v <- allv ] / i2d n
      sd = sqrt va
  in Hist cnt lo hi m va n (i2d (length (filter (\v -> abs (v - m) < sd) allv)) / i2d n)

-- 偶奇の規則：点から右へのばした線が辺と奇数回交われば中（重なりが偶数回のところは抜く）
evenOdd :: [V2] -> V2 -> Bool
evenOdd ps (x, y) = odd (length [ () | ((x1, y1), (x2, y2)) <- zip ps (drop 1 ps ++ take 1 ps)
                                     , (y1 > y) /= (y2 > y), x < x1 + (y - y1) * (x2 - x1) / (y2 - y1) ])

-- 枠の中身：200 × 200 の点を 3 倍で（うすい青緑で偶奇ぬり）
fillPicture :: [V2] -> Picture
fillPicture ps =
  let n = 200 :: Int
      mix a b = fromIntegral (round (a * 0.84 + b * 0.16) :: Int) :: Word8
      (pr, pg, pb) = panelc
      (tr, tg, tb) = teal
      inC = (mix pr tr, mix pg tg, mix pb tb)
      outC = (fromIntegral (round pr :: Int), fromIntegral (round pg :: Int), fromIntegral (round pb :: Int))
  in Translate (bx + bw / 2) (by + bh / 2) (pixelImage n n 3 (\x y ->
       let yy = n - 1 - y                   -- 画面の道具は上下を反転して描くので、ここでもう一度反転
       in if evenOdd ps ((i2d x + 0.5) / i2d n, (i2d yy + 0.5) / i2d n) then inC else outC))

-- 線分を枠（0〜1 の正方形）の中だけに切る（リャン＝バースキー法）
clipUnit :: V2 -> V2 -> Maybe (V2, V2)
clipUnit (x0, y0) (x1, y1) =
  let dx = x1 - x0
      dy = y1 - y0
      step (t0, t1) (p, q)
        | p == 0 = if q < 0 then Nothing else Just (t0, t1)
        | otherwise = let r = q / p in if p < 0 then (if r > t1 then Nothing else Just (max t0 r, t1)) else (if r < t0 then Nothing else Just (t0, min t1 r))
      res = foldl' (\acc pq -> acc >>= \tt -> step tt pq) (Just (0, 1)) [(-dx, x0), (dx, 1 - x0), (-dy, y0), (dy, 1 - y0)]
  in case res of
       Just (t0, t1) | t0 <= t1 -> Just ((x0 + t0 * dx, y0 + t0 * dy), (x0 + t1 * dx, y0 + t1 * dy))
       _ -> Nothing

remake :: World -> World
remake w =
  let ps = makePolygon (wSeed w) (at' nPts (wN w) 21) (wGauss w) (at' sigmas (wS w) 0.12)
  in w { wPoly = ps, wFill = fillPicture ps, wHist = makeHist (wSeed w + 777) (wGauss w) 40 }

draw :: Env -> World -> Picture
draw env w = view env
  [ paperBoard env
  , hudTitle env "Random polygons: place points at random and join them in order"
      "1 uniform   2 normal (Box-Muller method)   <- -> number of points   Up/Down normal spread sigma   P show points   N new seed   S save image"
  , wFill w
  , Color (col linec) (frameTL 1 bx by bw bh)
  , Color (col ink) (Pictures [ lineW 1.6 (sp a) (sp b) | (p, q) <- zip ps (drop 1 ps ++ take 1 ps), Just (a, b) <- [clipUnit p q] ])
  , if wShow w then Pictures [ Color (col (if i == 0 then redc else ink)) (circleAt (sx x) (sy y) (if i == 0 then 10 else 6))
                             | (i, (x, y)) <- zip [0 :: Int ..] ps, x >= 0, x <= 1, y >= 0, y <= 1 ] else Blank
  , memo ((if wGauss w then "normal s = " ++ jsNum (at' sigmas (wS w) 0) else "uniform") ++ "   " ++ show (length ps) ++ " points"
          ++ (if out > 0 then " (" ++ show out ++ " outside the frame)" else "") ++ "   red = first point") bx (by + bh + 24) ink 14
  , memo ("seed " ++ show (wSeed w) ++ "   hash " ++ hex8 (hashPolys [ps])) bx (by + bh + 44) dimc 14
  -- ---- 右：ヒストグラム（乱数 20000 個）と理論の曲線
  , plotAxes g (if wGauss w then "z (standard normal value)" else "u (uniform 0-1)") "density (count / total / width)"
      (if wGauss w then [-4, -2, 0, 2, 4] else [0, 0.25, 0.5, 0.75, 1]) (if wGauss w then [0, 0.25, 0.5] else [0, 0.5, 1, 1.5])
  , Color (colA 150 teal) (Pictures [ rectTL (x0 + 0.5) yv (x1 - x0 - 1) (gy g + gh g - yv)
                                     | (i, k) <- zip [0 :: Int ..] (hC h), let x0 = gX g (hLo h + i2d i * hbw), let x1 = gX g (hLo h + i2d (i + 1) * hbw)
                                     , let yv = gY g (i2d k / i2d (hN h) / hbw) ])
  , Color (col redc) (polyline 2.5 [ (gX g x, gY g (if wGauss w then exp ((-x * x) / 2) / sqrt (2 * pi) else 1))
                                   | i <- [0 .. 200 :: Int], let x = hLo h + ((hHi h - hLo h) * i2d i) / 200 ])
  , memo (show (hN h) ++ " random numbers (teal) vs theory (red)") 720 ty ink 15
  , memo ("mean = " ++ fmtN (hM h) 4 ++ " (theory " ++ (if wGauss w then "0" else "0.5") ++ ")") 720 (ty + 28) ink 15
  , memo ("variance = " ++ fmtN (hVa h) 4 ++ " (theory " ++ (if wGauss w then "1" else "1/12 = 0.0833") ++ ")") 720 (ty + 54) ink 15
  , memo ("within mean +- 1 sd = " ++ fmtN (100 * hWithin1 h) 1 ++ "% (theory " ++ (if wGauss w then "68.3%" else "57.7%") ++ ")") 720 (ty + 80) ink 15
  , memo "Box-Muller method: u, v uniform random numbers" 720 (ty + 118) dimc 14
  , memo "z1 = sqrt(-2 log u) * cos(2 pi v)" 720 (ty + 140) dimc 14
  , memo "z2 = sqrt(-2 log u) * sin(2 pi v)" 720 (ty + 160) dimc 14
  , drawSelfTest env (wTest w) ]
  where
    ps = wPoly w
    sx x = bx + f2 x * bw
    sy y = by + f2 y * bh
    sp (x, y) = (sx x, sy y)
    out = length (filter (\(x, y) -> x < 0 || x > 1 || y < 0 || y > 1) ps)
    h = wHist w
    g = G 720 150 500 330 (hLo h) (hHi h) 0 (if wGauss w then 0.5 else 1.5)
    hbw = (hHi h - hLo h) / i2d (max 1 (length (hC h)))
    ty = gy g + gh g + 60

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (Char c) Down _ _
    | c == '1' -> pure (remake w { wGauss = False })
    | c == '2' -> pure (remake w { wGauss = True })
    | c == 'p' || c == 'P' -> pure w { wShow = not (wShow w) }
    | c == 'n' || c == 'N' -> pure (remake w { wSeed = wSeed w + 1 })
    | c == 's' || c == 'S' -> saveSvg ("random_polygon_" ++ show (wSeed w)) env (draw env w) >> pure w
  EventKey (SpecialKey KeyRight) Down _ _ -> pure (remake w { wN = min (length nPts - 1) (wN w + 1) })
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure (remake w { wN = max 0 (wN w - 1) })
  EventKey (SpecialKey KeyUp) Down _ _ -> pure (remake w { wS = min (length sigmas - 1) (wS w + 1) })
  EventKey (SpecialKey KeyDown) Down _ _ -> pure (remake w { wS = max 0 (wS w - 1) })
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 点 89 個で、一様と正規をくらべよう。正規分布の多角形は真ん中に線が集まる
-- 2. 点の数が少ないとき（3〜8 個）と多いとき、どちらが「作品」に見える？
-- 3. makePolygon で、点を置いた順ではなく、中心のまわりの角度の順に並べかえると？
-- 4. evenOdd を「交わった向きの合計が 0 でなければ中」（ノンゼロの規則）に変えると、ぬりはどう変わる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let hg = makeHist 123 True 40
      hu = makeHist 123 False 40
      a = makePolygon 8 21 True 0.12
      b = makePolygon 8 21 True 0.12
      c = makePolygon 9 21 True 0.12
  in [ ("ボックス＝ミュラー法の 20000 個：平均 " ++ fmtN (hM hg) 4 ++ " ≈ 0（± 0.03）", hN hg == nSamp && near (hM hg) 0 0.03)
     , ("ボックス＝ミュラー法の 20000 個：分散 " ++ fmtN (hVa hg) 4 ++ " ≈ 1（± 0.05）", near (hVa hg) 1 0.05)
     , ("平均 ± 1 標準偏差に入る割合 ≈ 68.27%（± 1.5%）、−4〜4 の外はほぼない", near (hWithin1 hg) 0.6827 0.015 && sum (hC hg) >= nSamp - 5)
     , ("一様乱数の 20000 個：平均 ≈ 1/2（± 0.01）、分散 ≈ 1/12（± 0.005）、全部が 0〜1 のヒストグラムに入る", near (hM hu) 0.5 0.01 && near (hVa hu) (1 / 12) 0.005 && sum (hC hu) == nSamp)
     , ("同じ種なら同じ多角形（指紋が同じ）、種を変えると変わる", length a == 21 && hashPolys [a] == hashPolys [b] && hashPolys [a] /= hashPolys [c]) ]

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

-- ---- ボックス＝ミュラー法：一様乱数 2 つ → 標準正規分布（平均 0、分散 1）の数 2 つ
boxMuller :: R (Double, Double)
boxMuller = do
  u0 <- rnd
  v <- rnd
  let u = 1 - u0                              -- u は (0, 1]（log(0) を避ける）
      r = sqrt (-2 * log u)
  pure (r * cos (2 * pi * v), r * sin (2 * pi * v))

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
