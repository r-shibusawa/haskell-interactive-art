-- ============================================
-- 15 ランクで絵を描く 🎨 【古典】
-- 32 × 32 の絵は、明るさの数を並べた 32 × 32 の行列。これを、ランク k の行列（部品 k 個の和）でいちばんよく近似する。
-- 行列 A に「Aᵀ·A をかけて長さを 1 に直す」ことをくり返す（べき乗法）と、A がいちばん大きく伸ばす向き v が見つかる。
-- 部品 (A·v)·vᵀ を取り、残りの向きで同じことをくり返すと、大事な順に部品が並ぶ（特異値分解。シリーズ 60 でくわしく）。
-- k を上げると絵が戻ってくる。覚える数は 1024 個ではなく k × 64 個で済む。
-- 操作：ドラッグ 絵を描く　E ペン / 消しゴム　← → ランク k　C 全部消す　R 最初の絵に戻す　S 画像を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
{-# OPTIONS_GHC -O2 #-}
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

res15, iters15 :: Int
res15 = 32                                    -- 絵の大きさ（32 × 32）
iters15 = 60                                  -- ★ べき乗法のくり返しの回数

-- 分解の結果：vs（たがいに直交する長さ 1 の向き 32 本）、us = A·v、sig（特異値）、errs !! k = ランク k の近似の誤差
data Dec = Dec { dVs, dUs :: [Vec], dSig :: [Double], dErrs :: [Double], dTotal :: !Double }

data World = World
  { wPic   :: !Vec                            -- もとの絵（0 = 紙、1 = インク）
  , wK     :: !Int                            -- ランク k
  , wDec   :: Dec
  , wApprox :: !Vec                           -- ランク k の近似
  , wErase :: !Bool }

main :: IO ()
main = runSketch (sketch "89-15 Low-rank picture" world0)
  { skBack  = col paperC
  , skStart = \_ -> printSelfTest selfTest >> pure world0
  , skStep  = \env _ w -> pure (paint env w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = setPic (seedPicture 15) (World U.empty 4 (decompose U.empty 0) U.empty False)

-- 絵を入れかえて、分解と近似を計算し直す
setPic :: Vec -> World -> World
setPic a w = let d = decompose a iters15 in w { wPic = a, wDec = d, wApprox = approxK d (wK w) }

setK :: Int -> World -> World
setK k w = w { wK = k, wApprox = approxK (wDec w) k }

-- 種から作る最初の絵：輪・ななめの線・四角（0 = 紙、1 = インク）
seedPicture :: Int -> Vec
seedPicture seed = withSeed seed $ do
  cx <- (10 +) <$> rndInt 5
  cy <- (11 +) <$> rndInt 5
  r <- (6 +) <$> rndInt 3
  bx <- (18 +) <$> rndInt 5
  by <- (18 +) <$> rndInt 5
  pure $ U.generate (res15 * res15) $ \q ->
    let (i, j) = q `divMod` res15
        d = hypot (i2d (j - cx)) (i2d (i - cy))
        v0 = if abs (d - i2d r) < 1.2 then 1 else 0
        v1 = if abs (i2d (i + j - 34)) < 1.5 && j > 12 then 1 else v0
    in if i >= by && i < by + 6 && j >= bx && j < bx + 6 then max v1 0.7 else v1

-- A·v
mulA :: Vec -> Vec -> Vec
mulA a v = U.generate res15 (\i -> let !o = i * res15 in goS o 0 0)
  where goS !o !j !s = if j >= res15 then s else goS o (j + 1) (s + U.unsafeIndex a (o + j) * U.unsafeIndex v j)

-- Aᵀ·u
mulAt :: Vec -> Vec -> Vec
mulAt a u = foldl' (\o i -> let ui = U.unsafeIndex u i
                            in if ui /= 0 then U.imap (\j x -> x + U.unsafeIndex a (i * res15 + j) * ui) o else o)
                   (U.replicate res15 0) [0 .. res15 - 1]

vecLen :: Vec -> Double
vecLen v = sqrt (U.foldl' (\s x -> s + x * x) 0 v)

-- これまでの向きの成分を引く（直交させる）
removeParts :: Vec -> [Vec] -> Vec
removeParts = foldl' (\v b -> let s = U.foldl' (+) 0 (U.zipWith (*) v b) in U.zipWith (\x bj -> x - s * bj) v b)

decompose :: Vec -> Int -> Dec
decompose a iters =
  let total = U.foldl' (\s x -> s + x * x) 0 a
      comps = withSeed 4242 (foldlR one [] [0 .. res15 - 1])   -- 新しいものが先頭
      one acc _ = do
        let vs = reverse (map fst acc)
        v0 <- U.fromList <$> replicateR res15 ((\x -> x - 0.5) <$> rnd)
        let v1 = removeParts v0 vs
            loop !it v l
              | it >= iters || not (l > 1e-12) = v
              | otherwise =
                  let vn = U.map (/ l) v
                      w = removeParts (removeParts (mulAt a (mulA a vn)) vs) vs
                      lw = vecLen w
                  in if lw < 1e-12 then vn else loop (it + 1) w lw   -- 残りは A が 0 にする向きだけ → 今の v をそのまま使う
            v2 = removeParts (loop 0 v1 (vecLen v1)) vs
            -- 万一 0 になったら、座標の向きから作り直す
            fixV v j0 = if vecLen v < 1e-9 && j0 < res15
                          then fixV (removeParts (removeParts (U.generate res15 (\j -> if j == j0 then 1 else 0)) vs) vs) (j0 + 1)
                          else v
            v3 = fixV v2 (0 :: Int)
            l3 = vecLen v3
            v4 = U.map (/ l3) v3
            u = mulA a v4
        pure ((v4, u) : acc)
      cs = reverse (comps :: [(Vec, Vec)])
      sig = map (vecLen . snd) cs
      errs = sqrt total : map (\r -> sqrt (max 0 r)) (tail (scanl (\r s -> r - s * s) total sig))
  in Dec (map fst cs) (map snd cs) sig errs (sqrt total)

-- ランク k の近似 = Σ (A·v_c)·v_cᵀ（c < k）
approxK :: Dec -> Int -> Vec
approxK d k = foldl' add (U.replicate (res15 * res15) 0) (take k (zip (dUs d) (dVs d)))
  where add b (u, v) = U.imap (\q x -> let ui = U.unsafeIndex u (q `div` res15) in if ui /= 0 then x + ui * U.unsafeIndex v (q `mod` res15) else x) b

directErr :: Vec -> Vec -> Double
directErr a b = sqrt (U.foldl' (+) 0 (U.zipWith (\x y -> (x - y) ^ (2 :: Int)) a b))

-- 絵の場所
x0, y0, sz, cell :: Float
x0 = 40
y0 = 130
sz = 384
cell = sz / i2f res15

-- マウスを押している間、太さ 1.5 マスの筆で描く（描いたら分解をやり直す）
paint :: Env -> World -> World
paint env w =
  let (mx, my) = mouseP env
      mj = (mx - x0) / cell
      mi = (my - y0) / cell
      val = if wErase w then 0 else 1
      hits = [ i * res15 + j | i <- [max 0 (floor (mi - 2)) .. min (res15 - 1) (floor (mi + 2))], j <- [max 0 (floor (mj - 2)) .. min (res15 - 1) (floor (mj + 2))]
                             , hyp (i2f i + 0.5 - mi) (i2f j + 0.5 - mj) < 1.5 ]
      changed = [ (q, val) | q <- hits, U.unsafeIndex (wPic w) q /= val ]
  in if envDown env && mx >= x0 && mx < x0 + sz && my >= y0 && my < y0 + sz && not (null changed)
       then setPic (wPic w U.// changed) w else w

-- 画像を (x, y) から幅 dw・高さ dh に広げて描く（f x y = 色）
imgPic :: Float -> Float -> Float -> Float -> Int -> Int -> (Int -> Int -> (Word8, Word8, Word8)) -> Picture
imgPic x y dw dh iw ih f =
  if iw <= 0 || ih <= 0 then Blank
  else Translate (x + dw / 2) (y + dh / 2) (Scale (dw / i2f iw) (negate dh / i2f ih) (pixelImage iw ih 1 f))

-- 0〜1 の明るさの数 → 紙とインクの色
picImage :: Vec -> Float -> Float -> Picture
picImage a x y = imgPic x y sz sz res15 res15 $ \j i ->
  let v = clampv (outAt a (i * res15 + j)) 0 1
  in (w8 (250 - 226 * v), w8 (248 - 208 * v), w8 (240 - 168 * v))

draw :: Env -> World -> Picture
draw env w = view env
  ( [ paperBg env
    , hudTitle env "Drawing with rank: approximate a 32 x 32 picture by a rank-k matrix"
        "Drag draw   E pen / eraser   Left/Right rank k   C clear   R original picture   S save (SVG)" "[classical]"
    , note ("Original picture A (draw here, " ++ (if wErase w then "eraser" else "pen") ++ ")") x0 (y0 - 10) ink 15
    , picImage (wPic w) x0 y0, Color (col ink) (frameTL 1.5 x0 y0 sz sz)
    , note ("Rank " ++ show k ++ " approximation (sum of " ++ show k ++ " pieces)") x1 (y0 - 10) verm 15
    , picImage (wApprox w) x1 y0, Color (col verm) (frameTL 1.5 x1 y0 sz sz)
    , note ("Numbers kept: " ++ show k ++ " x (32 + 32) = " ++ show (k * 64) ++ " (" ++ fmtN (100 * i2d (k * 64) / 1024) 0 ++ "% of 1024)") x0 (y0 + sz + 34) ink 15
    , note ("Error (root of sum of squared differences) = " ++ fmtN errK 3 ++ " (" ++ fmtN (100 * rel) 1 ++ "% of picture)") x0 (y0 + sz + 62) verm 15
    , note "Piece 1 is the overall darkness; fine lines live in later pieces." x0 (y0 + sz + 96) dimc 14
    , note "Upright rectangles need few pieces; diagonals and rings need many." x0 (y0 + sz + 118) dimc 14
    , note "Used in image compression and data analysis (PCA / SVD: series 60)." x0 (y0 + sz + 140) dimc 14
    -- 右：特異値と誤差
    , panelBox (px - 20) 100 390 640
    , note "Singular values s_1 >= s_2 >= ..." px 130 ink 14 ]
  ++ [ Color (col (if c < k then verm else linec)) (rectTL (px + i2f c * bw) (300 - hh) (bw - 2) hh)
     | (c, s) <- zip [0 :: Int ..] (dSig d), let hh = 150 * f2 (s / top) ]
  ++ [ note ("red = the " ++ show k ++ " used") px 322 verm 14
     , note ("s_1 = " ++ fmtN (headOr 0 (dSig d)) 2) (px + 200) 322 dimc 14
     , plotAxes g "rank k" "approximation error" [0, 8, 16, 24, 32] [0, roundPrec 2 (dTotal d / 2), roundPrec 2 (dTotal d)]
     , drawCurve g (dErrs d) teal 2.5
     , Color (col verm) (circleAt (gX g (i2d k)) (gY g errK) 10)
     , note "Error drops as k grows; 0 at k = 32." px 672 dimc 14
     , note "error^2 = sum of the unused s^2" px 694 dimc 14
     , note ("Rank (number of nonzero s) ~ " ++ show (length (filter (\s -> s > 1e-6 * top && s > 1e-9) (dSig d)))) px 718 ink 14
     , drawSelfTest env selfTest ] )
  where
    k = wK w
    d = wDec w
    x1 = 460
    px = 890
    bw = 10.5
    errK = at' (dErrs d) k 0
    rel = if dTotal d > 0 then errK / dTotal d else 0
    top = maximum (1e-9 : dSig d)
    g = G (px + 30) 390 310 220 0 32 0 (max 1e-9 (dTotal d) * 1.05)

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (SpecialKey KeyRight) Down _ _ -> pure (setK (min res15 (wK w + 1)) w)
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure (setK (max 0 (wK w - 1)) w)
  EventKey (Char c) Down _ _
    | c == 'c' || c == 'C' -> pure (setPic (U.replicate (res15 * res15) 0) w)
    | c == 'r' || c == 'R' -> pure (setPic (seedPicture 15) w)
    | c == 'e' || c == 'E' -> pure w { wErase = not (wErase w) }
    | c == 's' || c == 'S' -> saveSvg ("low_rank_k" ++ show (wK w)) env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. ← で k = 1 にしよう。絵は「縦の濃さ × 横の濃さ」だけになる。k = 2, 3, … と上げると、何が先に戻る？
-- 2. C で消して、縦と横の線だけで四角を描こう。ランクはいくつ？ ななめの線を 1 本足すとどうなる？
-- 3. 自分の名前の 1 文字を描いて、読めるようになる最小の k を探そう。そのとき覚える数は何個？
-- 4. 気に入った k の絵を S で保存しよう。k = 3 くらいの「ぼやけた絵」も作品になる

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let a = seedPicture 15
      d = decompose a iters15
      es = [ directErr a (approxK d k) | k <- [0 .. res15] ]
      ok = and (zipWith (\p e -> not (e > p + 1e-9)) (1 / 0 : es) es)
      okF = and (zipWith (\e f -> near e f 1e-6) es (dErrs d))
      worst = maximum (0 : [ abs (U.foldl' (+) 0 (U.zipWith (*) va vb) - (if ia == ib then 1 else 0))
                           | (ia, va) <- zip [0 :: Int ..] (dVs d), (ib, vb) <- zip [0 ..] (dVs d), ib >= ia ])
      unit n xs = U.generate res15 (\i -> maybe 0 id (lookup i (zip n xs)))
      p = unit [0, 1] [0.6, 0.8]
      q = unit [2] [1]
      r = unit [5] [1]
      t = unit [6, 7] [0.6, -0.8]
      m = U.generate (res15 * res15) (\ix -> let (i, j) = ix `divMod` res15 in 5 * (p U.! i) * (r U.! j) + 2 * (q U.! i) * (t U.! j))
      dm = decompose m iters15
      z = decompose (U.replicate (res15 * res15) 0) iters15
      d2 = decompose a iters15
  in [ ("ランク k の近似の誤差（成分から直接計算）は、k を上げると増えない（k = 0〜32）", ok)
     , ("k = 32 で誤差 0（1e-9 以下）、k = 0 で誤差 = 絵の大きさ", directErr a (approxK d res15) < 1e-9 && near (directErr a (approxK d 0)) (dTotal d) 1e-9 && dTotal d > 1)
     , ("誤差² = 絵の大きさ² − 使った σ² の和（直接計算と 1e-6 以内で一致、33 通り）", okF && length es == 33)
     , ("32 本の向き v はたがいに直交し、長さ 1（ずれ " ++ toExpN 1 worst ++ "）", worst < 1e-9)
     , ("手で作ったランク 2 の行列（σ = 5 と 2）：べき乗法の答えが 5、2、あとは 0（誤差 1e-6 以下）", near (at' (dSig dm) 0 0) 5 1e-6 && near (at' (dSig dm) 1 0) 2 1e-6 && all (< 1e-6) (drop 2 (dSig dm)) && at' (dErrs dm) 2 1 < 1e-6)
     , ("まっ白な絵でもこわれない（σ は全部 0、数は全部有限）。同じ絵なら同じ答え", all (== 0) (dSig z) && all (== 0) (dErrs z) && all (U.all isFin) (dVs z) && dSig d2 == dSig d) ]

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
-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w。1 以下は細い線）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> if w <= 1 then Line pts else thickPath w pts
  _ -> Blank
-- arr の i 番目を x = xOf i に。長いときは間引いて 800 点まで
drawCurveX :: G -> [Double] -> Color -> Float -> (Int -> Double) -> Picture
drawCurveX g arr c sw xOf =
  let n = length arr
      stride = max 1 ((n + 799) `div` 800)
      pts = [ (gX g (xOf i), gY g v) | (i, v) <- zip [0 ..] arr, i `mod` stride == 0, isFin v ]
  in Color c (polyline sw pts)
drawCurve :: G -> [Double] -> RGB -> Float -> Picture
drawCurve g arr c sw = drawCurveX g arr (col c) sw i2d
drawCurveXs :: G -> [Double] -> [Double] -> RGB -> Float -> Picture
drawCurveXs g arr xs c sw = let xv = U.fromList xs in drawCurveX g arr (col c) sw (\i -> outAt xv i)
-- 凡例：items = [(色, 名前, 点線か)]
legend :: Float -> Float -> [(RGB, String, Bool)] -> Picture
legend x y items = Pictures
  [ Pictures [ Color (col c) (if dsh then dashLine 3 x yy (x + 18) yy 4 3 else lineW 3 (x, yy) (x + 18, yy)), sayLM s (x + 26) yy 14 (col ink) ]
  | (k, (c, s, dsh)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]
-- 目盛りの書き方を変えられる版（xf・yf：数 → 文字）
plotAxesF :: G -> String -> String -> [Double] -> [Double] -> (Double -> String) -> (Double -> String) -> Picture
plotAxesF g xl yl xt yt xf yf = Pictures
  [ Color (col panelc) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Color (col linec) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , Pictures [ sayT (xf v) (gX g v) (gy g + gh g + 4) 14 (col dimc) True | v <- xt ]
  , Pictures [ sayRM (yf v) (gx g - 5) (gY g v) 14 (col dimc) | v <- yt ]
  , sayR xl (gx g + gw g) (gy g + gh g + 34) 14 (col ink)
  , say yl (gx g) (gy g - 8) 14 (col ink) ]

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
