-- ============================================
-- 01 小さな画像の拡散モデル ─ 12 × 12 の図形の画像（円・四角・三角・十字・線、ここで描いて作る）を 1000 枚用意し、
-- 「ノイズを足した画像 → もとの画像」を当てる小さなネット（MLP：かくれ層 128 × 2）を、毎フレーム少しずつ学習する。
-- 生成は逆向き：まっ白なノイズから 40 段かけて少しずつノイズを取りのぞく（DDPM）。右に、生成の途中の 10 段を並べる。
-- ネットは x0′（もとの画像の予想）を出し、そこから ε′（足されたノイズの予想）を計算する（道具の「拡散モデルの道具」）
-- 2 次元の点で同じしくみを見るのはシリーズ 75（拡散モデルで動きをつくる）。ここではそれを画像でやってみる
-- 操作：スペース 学習を止める／再開　↑↓ 1 フレームの学習の回数　N 新しい種で生成　R 最初から学習　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
{-# OPTIONS_GHC -O2 #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2, blue, orange)
import Control.Exception (evaluate)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl', sortBy)
import Data.Ord (comparing)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32, Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import qualified Data.Sequence as Seq

res1, ndata1, hid1, batch1 :: Int
res1 = 12                                     -- ★ 画像の大きさ
ndata1 = 1000                                 -- ★ 学習データの数
hid1 = 128                                    -- ★ かくれ層の大きさ
batch1 = 16                                   -- ★ 1 回に使う枚数

lr1 :: Double
lr1 = 2e-3                                    -- ★ 学習率

snapT :: [Int]
snapT = [40, 35, 30, 25, 20, 15, 10, 6, 3, 0] -- 途中のどの段を並べるか

nchain1 :: Int
nchain1 = 6                                   -- 同時に生成する枚数

-- 損失の記録：50 回の平均（なめらかにした列）と、その計算のための最後の 50 個
data Curve = Curve { cvSm :: !(Seq.Seq Double), cvWin :: !(Seq.Seq Double), cvSum, cvMax20 :: !Double }

data World = World
  { wSet    :: !ShapeSet
  , wNet    :: !Mlp
  , wRng    :: !Rng                           -- 学習で使う乱数の列
  , wCurve  :: !Curve
  , wSteps, wPer :: !Int
  , wRun    :: !Bool
  , wChains :: [(Chain, [Vec])]               -- 生成の鎖と、途中の絵
  , wGen    :: !Int                           -- 生成の種
  , wHold   :: !Float                         -- 全部終わったあと、いつまで見せるか（秒。0 = まだ）
  , wTest   :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "88-01 Pixel diffusion" (resetTraining world0))
  { skBack  = col wall
  , skStart = \_ -> do
      printSelfTest selfTest
      forceSet (wSet world0)
      pure (resetTraining world0) { wTest = selfTest }
  , skStep  = \env _ w -> pure (step env w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World (makeShapeSet ndata1 1 (setOpt res1)) (mlpNew [1] 0) (rngOf 1) curve0 0 3 True [] 1 0 []

curve0 :: Curve
curve0 = Curve Seq.empty Seq.empty 0 (-1 / 0)

resetTraining :: World -> World
resetTraining w = newChains w { wNet = mlpNew [res1 * res1 + tFeat, hid1, hid1, res1 * res1] 11, wCurve = curve0, wSteps = 0, wRng = rngOf 101 }

-- 種 wGen から、6 本の生成の鎖を作る
newChains :: World -> World
newChains w = w { wChains = [ (c, [chX c]) | k <- [0 .. nchain1 - 1], let c = chainFresh (res1 * res1) (wGen w * 1000 + k) ] }

eps1 :: Mlp -> Vec -> Int -> Vec
eps1 net x t = predEps net x t U.empty

-- 損失を 1 つ記録（JavaScript の smooth1 と同じ足し引き）
pushLoss :: Double -> Curve -> Curve
pushLoss l cv =
  let i = Seq.length (cvSm cv)
      win = cvWin cv Seq.|> l
      s1 = cvSum cv + l
      (s2, win') = if i >= 50 then case Seq.viewl win of
                                     (o Seq.:< rest) -> (s1 - o, rest)
                                     Seq.EmptyL -> (s1, win)
                   else (s1, win)
      v = s2 / i2d (min (i + 1) 50)
  in Curve (cvSm cv Seq.|> v) win' s2 (if i >= 20 then max (cvMax20 cv) v else cvMax20 cv)

step :: Env -> World -> World
step env w0 =
  let w1 = if wRun w0 then trainN (wPer w0) w0 else w0
      done = all ((== 0) . chT . fst) (wChains w1)
      now = envTime env
      net = wNet w1
      adv (c, snaps) = let c' = chainStep (eps1 net) c
                       in (c', if chT c' `elem` snapT && length snaps < length snapT then snaps ++ [chX c'] else snaps)
  in if not done then w1 { wChains = map (adv . adv) (wChains w1) }
     else if wHold w1 == 0 then w1 { wHold = now + 1.5 }
     else if now > wHold w1 then newChains w1 { wHold = 0, wGen = wGen w1 + 1 }
     else w1

trainN :: Int -> World -> World
trainN k w
  | k <= 0 = w
  | otherwise =
      let ((net, l, _), g) = runWith (wRng w) (diffTrainBatch (wNet w) (ssXs (wSet w)) Nothing batch1 (if wSteps w < 6000 then lr1 else lr1 / 3) tOpt)
      in trainN (k - 1) w { wNet = net, wRng = g, wCurve = pushLoss l (wCurve w), wSteps = wSteps w + 1 }

draw :: Env -> World -> Picture
draw env w = view env
  ( [ board env
    , hudTitle env "Pixel diffusion: pull shapes out of noise, a little at a time"
        ("Space pause/resume training   Up/Down trainings per frame (" ++ show (wPer w) ++ ")   N new seed   R restart training   S save")
    , note "Training data (16 of 1000 shapes drawn by the code)" 30 112 ink 14 ]
  ++ [ drawPix (ssXs (wSet w) V.! i) (30 + i2f (i `mod` 8) * 50) (124 + i2f (i `div` 8) * 50) 42 res1 False | i <- [0 .. 15] ]
  ++ [ plotAxes g "training steps" "loss (squared error, mean of 50)" [0, gx1 g] [0, ymT]
     , drawCurveSeq g sm (col blue) 2
     , note ("trained " ++ show (wSteps w) ++ " times (" ++ show (wSteps w * batch1) ++ " images)" ++ (if wRun w then "" else "  - paused")) 30 590 ink 14
     , note ("loss = " ++ fmtN (if n > 0 then Seq.index sm (n - 1) else 0 / 0) 4) 30 612 ink 14
     , progressBar 30 632 400 (i2d (wSteps w) / 8000) "Shapes appear after about 8000 steps"
     , note "Task: from a noisy image, guess the original image" 30 680 dimc 14
     , note "1 step = 16 random images + noise of random strength t" 30 700 dimc 14
     , note ("Generation (left: pure noise, then remove noise step by step)   seed " ++ show (wGen w)) x0 112 ink 14 ]
  ++ [ sayC ("t=" ++ show t) (x0 + i2f j * (cs + 8) + cs / 2) (y0 + 10) 14 (col dimc) | (j, t) <- zip [0 :: Int ..] snapT ]
  ++ [ drawPix s (x0 + i2f j * (cs + 8)) (y0 + 20 + i2f k * (cs + 10)) cs res1 False
     | (k, (_, snaps)) <- zip [0 :: Int ..] (wChains w), (j, s) <- zip [0 :: Int ..] snaps ]
  ++ [ note "1 step = guess the original with the net -> compute the added noise" x0 yb dimc 14
     , note "-> move a little toward the guess (+ small noise). 40 steps" x0 (yb + 20) dimc 14
     , note "Early in training it stays noise. Later every seed gives a shape (same seed -> same picture)" x0 (yb + 40) dimc 14
     , drawSelfTest env (wTest w) ] )
  where
    cv = wCurve w
    sm = cvSm cv
    n = Seq.length sm
    ym = if n == 0 then 0.05 else if n - 1 < 20 then max 0.05 (Seq.index sm (n - 1)) else max 0.05 (cvMax20 cv)
    ymT = read (fmtN ym 2) :: Double
    g = G 70 300 360 230 0 (i2d (max 500 n)) 0 ym
    x0 = 470
    y0 = 132
    cs = 64
    yb = y0 + 20 + i2f nchain1 * (cs + 10) + 18

-- 長い列を間引いて 800 点までで描く
drawCurveSeq :: G -> Seq.Seq Double -> Color -> Float -> Picture
drawCurveSeq g arr c sw =
  let n = Seq.length arr
      stride = max 1 ((n + 799) `div` 800)
      pts = [ (gX g (i2d i), gY g v) | i <- [0, stride .. n - 1], let v = Seq.index arr i, isFin v ]
  in Color c (polyline sw pts)

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (SpecialKey KeySpace) Down _ _ -> pure w { wRun = not (wRun w) }
  EventKey (SpecialKey KeyUp) Down _ _ -> pure w { wPer = min 6 (wPer w + 1) }
  EventKey (SpecialKey KeyDown) Down _ _ -> pure w { wPer = max 1 (wPer w - 1) }
  EventKey (Char c) Down _ _
    | c == 'n' || c == 'N' -> pure (newChains w { wGen = wGen w + 1, wHold = 0 })
    | c == 'r' || c == 'R' -> pure (resetTraining w { wGen = 1, wHold = 0 })
    | c == 's' || c == 'S' -> saveSvg "pixel_diffusion" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 学習の回数が 500・2000・8000 回のとき、生成される絵はどう変わる？（損失のグラフと見くらべよう）
-- 2. N で種を変えよう。同じ種に戻すと（R で最初から）、同じ絵になる？
-- 3. ★ tSteps（道具の中）を 10 にすると？ 段が少ないと、何がむずかしくなる？
-- 4. ★ hid1 を 32 にすると、学習の速さと絵はどうなる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let a = makeShapeSet 300 5 (setOpt res1)
      b = makeShapeSet 300 5 (setOpt res1)
      c = makeShapeSet 300 6 (setOpt res1)
      ha = intHash (V.toList (ssXs a))
      cnt = [ length [ () | s <- V.toList (ssSpecs a), spShape s == k ] | k <- [0 .. 4] ]
      dec = and [ abar t < abar (t - 1) && abar t > 0 | t <- [1 .. tSteps] ]
      -- 閉じた式 q(x_t | x0) と、1 段ずつノイズを足す方法をくらべる（4000 回の平均と分散）
      okq = withSeed 77 $ foldlR (\ok t -> do
              let m = 4000 :: Int
              (sm, sq) <- foldlR (\(!s1, !s2) _ -> do
                             v <- foldlR (\v s -> do { e <- randn; pure (sqrt (1 - beta s) * v + sqrt (beta s) * e) }) 0.8 [1 .. t]
                             pure (s1 + v, s2 + v * v)) (0, 0) [1 .. m]
              let mu = sm / i2d m
                  va = sq / i2d m - mu * mu
                  mu0 = sqrt (abar t) * 0.8
                  va0 = 1 - abar t
              pure (ok && abs (mu - mu0) < 5 * sqrt (va0 / i2d m) && abs (va - va0) < 0.08 * va0 + 0.002)) True [5, 20, 35]
      -- 逆伝播の勾配 = 差分
      tn = mlpNew [res1 * res1 + tFeat, 16, 16, res1 * res1] 3
      ep = withSeed 8 (randnVec (res1 * res1))
      x0 = ssXs a V.! 0
      inp = denoiserIn (noisyAt x0 12 ep) 12 U.empty
      lf net = U.sum (U.zipWith (\o v -> (o - v) ^ (2 :: Int)) (mlpOut net inp) x0)
      (gs, _, _) = mlpAccum tn [inp] (\_ o -> U.zipWith (\v xx -> 2 * (v - xx)) o x0)
      picks = [ (l, (q * 977 + l * 31) `mod` U.length (lW la)) | (l, la) <- zip [0 ..] (mLs tn), q <- [0 .. 5] ]
      ge = gradCheck tn lf gs picks
      -- 学習すると損失が下がる
      tn2 = mlpNew [res1 * res1 + tFeat, 48, 48, res1 * res1] 4
      ls = withSeed 9 $ fmap reverse $ snd <$> foldlR (\(net, acc) _ -> do
             (net', l, _) <- diffTrainBatch net (ssXs a) Nothing 8 2e-3 tOpt
             pure (net', l : acc)) (tn2, []) [1 .. 80 :: Int]
      l0 = meanOf (take 10 ls)
      l1 = meanOf (drop 70 ls)
      -- DDIM の 1 段を手計算と照合
      t = 20
      tp = 10
      xh = (0.5 - sqrt (1 - abar t) * 0.3) / sqrt (abar t)
      hand = sqrt (abar tp) * xh + sqrt (1 - abar tp) * 0.3
      got = outAt (ddimStep (vec [0.5]) (vec [0.3]) t tp) 0
      z1 = ddpmStep (vec [0.2]) (vec [0.1]) 1 (vec [5])
      z2 = ddpmStep (vec [0.2]) (vec [0.1]) 1 (vec [-5])
  in [ ("学習データ：同じ種なら同じ（整数のハッシュが一致）、ちがう種ならちがう", ha == intHash (V.toList (ssXs b)) && ha /= intHash (V.toList (ssXs c)))
     , ("5 種類の形がどれも入っている（300 枚で " ++ joinWith "・" (map show cnt) ++ "）", all (> 0) cnt && sum cnt == 300)
     , ("ᾱ_t は 1 から始まり、0 より大きいまま減っていく（t = 1〜" ++ show tSteps ++ "）", abar 0 == 1 && dec && abar tSteps < 0.01)
     , ("閉じた式 √ᾱ·x0 + √(1 − ᾱ)·ε と、1 段ずつ足したときの平均・分散が一致（t = 5, 20, 35、4000 回）", okq)
     , ("逆伝播の勾配 = 差分 (L(w + h) − L(w − h)) / 2h（相対誤差 " ++ toExpN 1 ge ++ " < 1e-4）", ge < 1e-4)
     , ("学習すると損失が下がる（最初の 10 回 " ++ fmtN l0 3 ++ " → 80 回目まで " ++ fmtN l1 3 ++ "、半分以下）", l1 < 0.5 * l0)
     , ("DDIM の 1 段 = 手計算 √ᾱ_10·x0′ + √(1 − ᾱ_10)·ε′（" ++ fmtN hand 6 ++ "）", near got hand 1e-12)
     , ("最後の段（t = 1）はノイズを足さない（ノイズを変えても同じ答え）", outAt z1 0 == outAt z2 0) ]

-- ==================================================
-- ここから下は「生成 AI の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（ギャラリーの白い壁：グラファイトの文字、作品ラベルの青、合図のオレンジ）
type RGB = (Float, Float, Float)

type Vec = U.Vector Double                    -- 数の列（画像・ベクトル）

wall, ink, blue, orange, okc, badc, dimc, panelc, linec, paper :: RGB
wall = (245, 243, 239)                        -- 背景（白い壁）
ink = (40, 42, 47)                            -- 文字（グラファイト）
blue = (47, 92, 154)                          -- 作品ラベルの青
orange = (226, 106, 28)                       -- 合図のオレンジ
okc = (38, 128, 84)
badc = (196, 52, 40)
dimc = (118, 121, 128)
panelc = (255, 255, 255)
linec = (214, 209, 200)
paper = (251, 250, 247)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- 0〜255 の小数を画素の 1 バイトに（p5.js の pixels と同じく、丸めてはさむ）
w8 :: Double -> Word8
w8 v = if isNaN v then 0 else fromIntegral (max 0 (min 255 (round v :: Int)))

-- 白い壁と、下に床のふち（p5.js 版の wallBg）
board :: Env -> Picture
board env = Pictures [Color (col wall) (rectTL 0 0 (envW env) (envH env)), Color (makeColorI 232 229 223 255) (rectTL 0 (envH env - 6) (envW env) 6)]

-- 枠だけの長方形（p5.js 版の frameBox）
frameBox :: Float -> Float -> Float -> Float -> Picture
frameBox x y w h = Color (col linec) (frameTL 1 x y w h)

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

-- ---- 小さな図形の画像（学習データ）。本物の画像は使わず、ここで 1 枚ずつ描いて作る
-- 値は −1（紙の白）〜 +1（インク）。色つきは R, G, B の 3 面（白い紙 = +1, +1, +1）
shapeNames, sizeNames, colorNames :: [String]
shapeNames = ["circle", "square", "triangle", "cross", "line"]
sizeNames = ["small", "big"]
colorNames = ["red", "blue", "green", "yellow"]

inkRGB :: [(Double, Double, Double)]          -- 0〜1
inkRGB = [(0.80, 0.16, 0.13), (0.14, 0.32, 0.74), (0.10, 0.56, 0.30), (0.94, 0.72, 0.06)]

inkCh :: Int -> Int -> Double                 -- 色 c の ch 番目の面（0 R、1 G、2 B）
inkCh c ch = let (r, g, b) = at' inkRGB c (0, 0, 0) in if ch == 0 then r else if ch == 1 then g else b

-- 図形の設計図：形、大きさ、色、ずれ x・y、向き
data Spec = Spec { spShape, spSize, spCol :: !Int, spJx, spJy :: !Double, spAng :: !Int }

-- 乱数を引く順番はいつも同じ：形 → 大きさ → 色 → ずれ x → ずれ y → 向き
randomSpec :: Int -> R Spec
randomSpec nShape = do
  sh <- rndInt nShape
  sz <- rndInt 2
  c <- rndInt 4
  jx <- rndRange (-1) 1
  jy <- rndRange (-1) 1
  an <- rndInt 4
  pure (Spec sh sz c jx jy an)

-- 中心からのずれ (dx, dy)（y は下向き）、半分の大きさ s
insideShape :: Spec -> Double -> Double -> Double -> Bool
insideShape sp dx dy s = case spShape sp of
  0 -> dx * dx + dy * dy <= s * s
  1 -> abs dx <= 0.82 * s && abs dy <= 0.82 * s
  2 -> dy >= negate s && dy <= 0.8 * s && abs dx <= (dy + s) / 1.8
  3 -> (abs dx <= 0.32 * s && abs dy <= s) || (abs dy <= 0.32 * s && abs dx <= s)
  5 -> let r2 = dx * dx + dy * dy in r2 <= s * s && r2 >= 0.36 * s * s   -- 輪（08 の「新しい作風」でだけ使う）
  _ -> let a = (i2d (spAng sp) * pi) / 4
           al = dx * cos a + dy * sin a
           pe = negate dx * sin a + dy * cos a
       in abs al <= 1.1 * s && abs pe <= max 0.6 (0.26 * s)

-- 各ピクセルのうち図形がおおう割合（4 × 4 の点で数える）→ 長さ res × res
coverOf :: Spec -> Int -> Vec
coverOf sp res =
  let rd = i2d res
      s = rd * (if spSize sp /= 0 then 0.36 else 0.23)
      cx = rd / 2 + spJx sp
      cy = rd / 2 + spJy sp
  in U.generate (res * res) $ \q ->
       let (y, x) = q `divMod` res
           n = length [ () | sy <- [0 .. 3 :: Int], sx <- [0 .. 3 :: Int]
                           , insideShape sp (i2d x + (i2d sx + 0.5) / 4 - cx) (i2d y + (i2d sy + 0.5) / 4 - cy) s ]
       in i2d n / 16

-- 1 枚の画像（rgb なら長さ 3·res²：R の面、G の面、B の面）
makeSprite :: Spec -> Int -> Bool -> Vec
makeSprite sp res rgb =
  let c = coverOf sp res
      p = res * res
  in if not rgb then U.map (\v -> 2 * v - 1) c
     else U.generate (3 * p) (\q -> let (ch, i) = q `divMod` p
                                        v = c U.! i
                                    in 2 * ((1 - v) + v * inkCh (spCol sp) ch) - 1)

-- 学習データの作り方：画像の大きさ、色つきか、形の種類の数、形ごとの割合、使うかどうかの決まり
data SetOpt = SetOpt { soRes :: !Int, soRgb :: !Bool, soNShape :: !Int, soWeights :: Maybe [Double], soAllow :: Spec -> Bool }

setOpt :: Int -> SetOpt
setOpt res = SetOpt res False 5 Nothing (const True)

data ShapeSet = ShapeSet { ssXs :: !(V.Vector Vec), ssSpecs :: !(V.Vector Spec), ssRes :: !Int }

-- 種 seed から n 枚（ふだんの乱数の列は動かさない）
makeShapeSet :: Int -> Int -> SetOpt -> ShapeSet
makeShapeSet n seed opt =
  let go !tries acc k
        | k >= n || tries >= n * 50 = pure (reverse acc)
        | otherwise = do
            sp0 <- randomSpec (soNShape opt)
            sp <- case soWeights opt of
              Nothing -> pure sp0
              Just ws -> do                   -- 形を割合で選び直す（乱数を 1 つ余分に引く）
                u <- rnd
                let tot = sumOf ws
                    pick kk acc' (w : rest) = let a = acc' + w / tot in if u < a || null rest then kk else pick (kk + 1) a rest
                    pick kk _ [] = kk
                pure sp0 { spShape = pick 0 0 ws }
            if soAllow opt sp then go (tries + 1) (sp : acc) (k + 1) else go (tries + 1) acc k
      specs = withSeed seed (go (0 :: Int) [] 0)
  in ShapeSet (V.fromList [ makeSprite s (soRes opt) (soRgb opt) | s <- specs ]) (V.fromList specs) (soRes opt)

-- 学習データを先に全部作っておく（最初のフレームが止まらないように）
forceSet :: ShapeSet -> IO ()
forceSet s = evaluate (V.foldl' (\a x -> a + U.sum x) 0 (ssXs s)) >> pure ()


-- 値を 1e-6 に丸めた整数の列のハッシュ（FNV-1a 32 ビット）。同じ中身なら同じ数
intHash :: [Vec] -> Word32
intHash = foldl' (\h a -> U.foldl' one h a) 0x811c9dc5
  where
    one h v = let q = fromIntegral (floorI (v * 1e6 + 0.5)) :: Word32
              in foldl' (\hh k -> (hh `xor` ((q `shiftR` (8 * k)) .&. 255)) * 16777619) h [0 .. 3]

-- ---- 小さな画像を大きく描く（1 ピクセル = 1 マス。ぼかさない）
drawPix :: Vec -> Float -> Float -> Float -> Int -> Bool -> Picture
drawPix arr x y sz res rgb =
  let p = res * res
      g i = outAt arr i
      px xx yy =
        let i = yy * res + xx
        in if rgb then (w8 ((g i + 1) * 127.5), w8 ((g (p + i) + 1) * 127.5), w8 ((g (2 * p + i) + 1) * 127.5))
           else let t = clampv ((g i + 1) / 2) 0 1
                    (pr, pg, pb) = paper
                    (ir, ig, ib) = ink
                    mix a b = w8 (realToFrac a + realToFrac (b - a) * t)
                in (mix pr ir, mix pg ig, mix pb ib)
  in Pictures [ imgPic x y sz sz res res px, Color (col linec) (frameTL 1 (x - 0.5) (y - 0.5) (sz + 1) (sz + 1)) ]

-- 画像を (x, y) から幅 dw・高さ dh に広げて描く（f x y = 色）
imgPic :: Float -> Float -> Float -> Float -> Int -> Int -> (Int -> Int -> (Word8, Word8, Word8)) -> Picture
imgPic x y dw dh iw ih f =
  if iw <= 0 || ih <= 0 then Blank
  else Translate (x + dw / 2) (y + dh / 2) (Scale (dw / i2f iw) (negate dh / i2f ih) (pixelImage iw ih 1 f))

-- 進み具合のバー（0〜1）
progressBar :: Float -> Float -> Float -> Double -> String -> Picture
progressBar x y w v lab = Pictures
  [ Color (col linec) (rectTL x y w 8), Color (col blue) (rectTL x y (w * f2 (clampv v 0 1)) 8)
  , if null lab then Blank else note lab x (y - 6) dimc 14 ]

-- ---- 小さなニューラルネット（全結合、かくれ層は ReLU、出力はそのまま）。逆伝播は手書き、学習は Adam
data Layer = Layer { lNi, lNo :: !Int, lW, lB, lMW, lVW, lMB, lVB :: !Vec }
data Mlp = Mlp { mLs :: ![Layer], mT :: !Int }

type Grads = [(Vec, Vec)]                     -- 層ごとの（W の勾配, b の勾配）

-- 大きさ [入力, かくれ…, 出力]、重みは種 seed の正規乱数 × √(2/入力)
mlpNew :: [Int] -> Int -> Mlp
mlpNew sizes seed = withSeed seed $ do
  ls <- mapM (\(ni, no) -> do
                ws <- replicateR (no * ni) randn
                let sc = sqrt (2 / i2d ni)
                    z k = U.replicate k 0
                pure (Layer ni no (U.fromListN (no * ni) (map (* sc) ws)) (z no) (z (no * ni)) (z (no * ni)) (z no) (z no)))
              (zip sizes (drop 1 sizes))
  pure (Mlp ls 0)

-- 戻り値：各層の出力の列（最初が入力、最後が答え）。逆伝播で使う
mlpForward :: Mlp -> Vec -> [Vec]
mlpForward m x0 = go x0 (mLs m)
  where
    go a [] = [a]
    go a (la : rest) =
      let ni = lNi la
          w = lW la
          b = lB la
          lastL = null rest
          o = U.generate (lNo la) $ \j ->
                let s0 = dotFrom (U.unsafeIndex b j) w (j * ni) a ni
                in if lastL || s0 > 0 then s0 else 0
      in a : go o rest

-- s0 + Σ w[r + i]·a[i]（i = 0〜n−1、左から順に足す）
dotFrom :: Double -> Vec -> Int -> Vec -> Int -> Double
dotFrom s0 w r a n = go 0 s0
  where go !i !s = if i >= n then s else go (i + 1) (s + U.unsafeIndex w (r + i) * U.unsafeIndex a i)
{-# INLINE dotFrom #-}

mlpOut :: Mlp -> Vec -> Vec
mlpOut m x = lastOr U.empty (mlpForward m x)

-- 何枚かの入力について、出力の勾配 dOut k 出力 から重みの勾配を足しこむ。戻り値：(勾配, 各入力の出力, 各入力の勾配)
mlpAccum :: Mlp -> [Vec] -> (Int -> Vec -> Vec) -> (Grads, [Vec], [Vec])
mlpAccum m inputs dOutOf = runST $ do
  gs <- mapM (\la -> (,) <$> UM.replicate (lNo la * lNi la) 0 <*> UM.replicate (lNo la) 0) (mLs m)
  res <- mapM (\(k, x) -> do
                 let acts = mlpForward m x
                     out = lastOr U.empty acts
                 dIn <- backInto m acts (dOutOf k out) gs
                 pure (out, dIn)) (zip [0 ..] inputs)
  gf <- mapM (\(a, b) -> (,) <$> U.freeze a <*> U.freeze b) gs
  pure (gf, map fst res, map snd res)

-- 逆伝播（1 枚分）：勾配を gs に足しこみ、入力の勾配を返す
backInto :: Mlp -> [Vec] -> Vec -> [(UM.MVector s Double, UM.MVector s Double)] -> ST s Vec
backInto m acts dOut gs = go (reverse (zip3 [0 :: Int ..] (mLs m) gs)) dOut
  where
    go [] d = pure d
    go ((l, la, (gW, gb)) : rest) d = do
      let ni = lNi la
          w = lW la
          a = at' acts l U.empty
      dIn <- UM.replicate ni 0
      let rows !j = when (j < lNo la) $ do
            let g = U.unsafeIndex d j
                r = j * ni
            when (g /= 0) $ do
              bj <- UM.unsafeRead gb j
              UM.unsafeWrite gb j (bj + g)
              let loop !i = when (i < ni) $ do
                    gw <- UM.unsafeRead gW (r + i)
                    UM.unsafeWrite gW (r + i) (gw + g * U.unsafeIndex a i)
                    di <- UM.unsafeRead dIn i
                    UM.unsafeWrite dIn i (di + g * U.unsafeIndex w (r + i))
                    loop (i + 1)
              loop 0
            rows (j + 1)
          relu !i = when (i < ni) $ do
            when (not (U.unsafeIndex a i > 0)) (UM.unsafeWrite dIn i 0)   -- ReLU
            relu (i + 1)
      rows 0
      when (l > 0) (relu 0)
      d' <- U.freeze dIn
      go rest d'

-- 1 つの配列を Adam で更新（sc = 勾配にかける数）→ (新しい値, m, v)
adamVec :: Double -> Int -> Double -> Vec -> Vec -> Vec -> Vec -> (Vec, Vec, Vec)
adamVec lr t sc p g mm vv =
  let b1 = 0.9
      b2 = 0.999
      c1 = 1 - b1 ** i2d t
      c2 = 1 - b2 ** i2d t
      m' = U.zipWith (\mi gi -> b1 * mi + (1 - b1) * (gi * sc)) mm g
      v' = U.zipWith (\vi gi -> let q = gi * sc in b2 * vi + (1 - b2) * q * q) vv g
      p' = U.zipWith3 (\pi' mi vi -> pi' - (lr * mi / c1) / (sqrt (vi / c2) + 1e-8)) p m' v'
  in (p', m', v')

-- ネット全体を Adam で 1 歩（t を 1 進める）
mlpAdam :: Double -> Double -> Grads -> Mlp -> Mlp
mlpAdam lr sc gs m =
  let t = mT m + 1
      upd la (gW, gb) =
        let (w', mw, vw) = adamVec lr t sc (lW la) gW (lMW la) (lVW la)
            (b', mb, vb) = adamVec lr t sc (lB la) gb (lMB la) (lVB la)
        in la { lW = w', lB = b', lMW = mw, lVW = vw, lMB = mb, lVB = vb }
      ls = zipWith upd (mLs m) gs
  in forceList ls `seq` Mlp ls t             -- 全部を今すぐ計算しておく（計算の予約がたまらないように）

-- l 層目の W の k 番目を v に（差分で勾配を確かめるとき）
setW :: Int -> Int -> Double -> Mlp -> Mlp
setW l k v m = m { mLs = modifyAt l (\la -> la { lW = lW la U.// [(k, v)] }) (mLs m) }

getW :: Int -> Int -> Mlp -> Double
getW l k m = case drop l (mLs m) of
  (la : _) -> outAt (lW la) k
  [] -> 0
-- 逆伝播の勾配 gs と、差分 (L(w + h) − L(w − h)) / 2h をくらべる → いちばん大きい相対誤差（picks = [(層, 番号)]）
gradCheck :: Mlp -> (Mlp -> Double) -> Grads -> [(Int, Int)] -> Double
gradCheck net lossFn gs picks = foldl' max 0
  [ relErr fd g
  | (l, k) <- picks
  , let w0 = getW l k net
        h = 1e-5
        fd = (lossFn (setW l k (w0 + h) net) - lossFn (setW l k (w0 - h) net)) / (2 * h)
        g = outAt (fst (at' gs l (U.empty, U.empty))) k
  , abs fd + abs g > 1e-7 ]

-- ---- 拡散モデルの道具：ノイズの予定表、時刻の特徴、学習 1 回、生成（DDPM と DDIM）
-- ネットは「もとの画像 x0′」を予想し、そこから ε′ = (x_t − √ᾱ_t·x0′) / √(1 − ᾱ_t) を計算する
-- （小さなネットでは、ε をそのまま当てるより、x0′ を当てるほうがずっと早く学習できる。式の上では同じもの）
tSteps :: Int
tSteps = 40                                   -- ★ ノイズを足す段数 T

tFeat :: Int
tFeat = 8                                     -- 時刻の特徴の数（sin と cos を 4 組）

betaT, abarT :: Vec                           -- abarT ! t = ᾱ_t = (1 − β_1)…(1 − β_t)
(betaT, abarT) =
  let f t = let c = cos (((i2d t / i2d tSteps + 0.008) / 1.008) * pi / 2) in c * c
      bs = [ min 0.999 (1 - f t / f (t - 1)) | t <- [1 .. tSteps] ]
  in (U.fromList (0 : bs), U.fromList (scanl (\a b -> a * (1 - b)) 1 bs))

abar, beta :: Int -> Double
abar t = outAt abarT t
beta t = outAt betaT t

timeFeat :: Int -> [Double]
timeFeat t = concat [ [sin w, cos w] | k <- [0 .. 3 :: Int], let w = pi * i2d (2 ^ k :: Int) * i2d t / i2d tSteps ]

-- ネットへの入力 = ノイズ入りの画像 + 時刻の特徴 + 条件（なければ空）
denoiserIn :: Vec -> Int -> Vec -> Vec
denoiserIn xt t cond = U.concat [xt, U.fromList (timeFeat t), cond]

-- 閉じた式：x_t = √ᾱ_t·x0 + √(1 − ᾱ_t)·ε
noisyAt :: Vec -> Int -> Vec -> Vec
noisyAt x0 t eps = let a = sqrt (abar t); s = sqrt (1 - abar t) in U.zipWith (\x e -> a * x + s * e) x0 eps

-- ε′ の予想（x0′ から計算）
predEps :: Mlp -> Vec -> Int -> Vec -> Vec
predEps net xt t cond =
  let x0 = mlpOut net (denoiserIn xt t cond)
      a = sqrt (abar t)
      s = sqrt (1 - abar t)
  in U.zipWith (\x y -> (x - a * y) / s) xt x0

-- 学習の選び方：pick（1 枚を選ぶ。なければ一様）、drop（条件を消す確率）
data TOpt = TOpt { toPick :: Maybe (R Int), toDrop :: !Double }

tOpt :: TOpt
tOpt = TOpt Nothing 0

-- 学習を 1 回（B 枚）。戻り値は（新しいネット, 平均の損失 |x0′ − x0|², 各枚の (番号, 条件の勾配)）
diffTrainBatch :: Mlp -> V.Vector Vec -> Maybe (V.Vector Vec) -> Int -> Double -> TOpt -> R (Mlp, Double, [(Int, Vec)])
diffTrainBatch net xs conds bsz lr opt = do
  let n = V.length xs
      d = U.length (V.head xs)
  draws <- replicateR bsz $ do
    i <- maybe (rndInt n) id (toPick opt)
    t <- fmap (1 +) (rndInt tSteps)
    eps <- randnVec d
    dr <- if toDrop opt > 0 then fmap (< toDrop opt) rnd else pure False
    pure (i, t, eps, dr)
  let condOf i dr = case conds of
        Nothing -> U.empty
        Just cs -> let c = cs V.! i in if dr then U.map (const 0) c else c
      ins = [ denoiserIn (noisyAt (xs V.! i) t eps) t (condOf i dr) | (i, t, eps, dr) <- draws ]
      targets = V.fromList [ xs V.! i | (i, _, _, _) <- draws ]
      dOut k out = let x = targets V.! k in U.zipWith (\o v -> 2 * (o - v) / i2d d) out x
      (gs, outs, dIns) = mlpAccum net ins dOut
      loss = sumOf [ U.foldl' (\s e -> s + e * e / i2d d) 0 (U.zipWith (-) o x) | (o, x) <- zip outs (V.toList targets) ]
      net' = mlpAdam lr (1 / i2d bsz) gs net
  pure (net', loss / max 1e-12 (i2d bsz), [ (i, U.drop (d + tFeat) g) | ((i, _, _, _), g) <- zip draws dIns ])

-- ε′ から、もとの画像の予想 x0′（−1〜1 に切りそろえる）
x0FromEps :: Vec -> Vec -> Int -> Vec
x0FromEps xt eps t = let a = sqrt (abar t); s = sqrt (1 - abar t) in U.zipWith (\x e -> max (-1) (min 1 ((x - s * e) / a))) xt eps

-- 1 段もどす（DDPM）：x0′ と x_t の重みつきの和 + ノイズ（t = 1 ならノイズなし）
ddpmStep :: Vec -> Vec -> Int -> Vec -> Vec
ddpmStep xt eps t z =
  let x0 = x0FromEps xt eps t
      ab = abar t
      abp = abar (t - 1)
      bt = beta t
      c0 = (sqrt abp * bt) / (1 - ab)
      ct = (sqrt (1 - bt) * (1 - abp)) / (1 - ab)
      sd = sqrt ((bt * (1 - abp)) / (1 - ab))
  in U.zipWith3 (\a x zz -> c0 * a + ct * x + (if t > 1 then sd * zz else 0)) x0 xt z

-- DDIM（ノイズを足さない）：t → tp（tp < t）へ一気に。tp = 0 なら x0′
ddimStep :: Vec -> Vec -> Int -> Int -> Vec
ddimStep xt eps t tp =
  let x0 = x0FromEps xt eps t
      a = sqrt (abar tp)
      s = sqrt (1 - abar tp)
  in if tp == 0 then x0 else U.zipWith (\x e -> a * x + s * e) x0 eps

-- ガイダンスの混ぜ方：ε = ε(条件なし) + w·(ε(条件あり) − ε(条件なし))
cfgEps :: Vec -> Vec -> Double -> Vec
cfgEps eu ec w = U.zipWith (\u c -> u + w * (c - u)) eu ec

-- 生成の鎖：x（いまの画像）、t（いまの段）、zs（段ごとのノイズ）
data Chain = Chain { chX :: !Vec, chT :: !Int, chZs :: !(V.Vector Vec) }

-- t = tStart から 1 段ずつもどす。x0 があれば「そこにノイズを足した点」から（07・09・15）
chainNew :: Int -> Int -> Int -> Maybe Vec -> Chain
chainNew d seed tStart mx0 =
  let (z, zs) = withSeed seed ((,) <$> randnVec d <*> replicateR (tSteps + 1) (randnVec d))
      x = case mx0 of
        Nothing -> z
        Just x0 -> if tStart > 0 then noisyAt x0 tStart z else x0
  in Chain x tStart (V.fromList zs)

chainFresh :: Int -> Int -> Chain               -- まっ白なノイズから（t = T）
chainFresh d seed = chainNew d seed tSteps Nothing

-- DDIM だけで使う鎖（最初のノイズ z だけを引く。z は chainFresh と同じ）
chainZ :: Int -> Int -> Chain
chainZ d seed = Chain (withSeed seed (randnVec d)) tSteps V.empty

-- 1 段もどす。epsFn x t → ε′。終わったら t = 0
chainStep :: (Vec -> Int -> Vec) -> Chain -> Chain
chainStep epsFn ch
  | chT ch <= 0 = ch
  | otherwise = let t = chT ch in ch { chX = ddpmStep (chX ch) (epsFn (chX ch) t) t (chZs ch V.! t), chT = t - 1 }

-- たくさんの鎖を、合わせて budget 段だけ進める（1 フレームに少しずつ）。全部終わったら True
-- tOf：鎖の今の段、stepOne：1 段進める
chainsAdvanceBy :: (a -> Int) -> (a -> a) -> Int -> [a] -> ([a], Bool)
chainsAdvanceBy tOf stepOne budget chs0 = go 0 chs0
  where
    go used chs =
      if used >= budget then (chs, all ((== 0) . tOf) chs) else
        let (chs', used', left) = pass used chs
        in if used' == used || not left then (chs', all ((== 0) . tOf) chs') else go used' chs'
    pass used [] = ([], used, False)
    pass used (c : cs) =
      let (c', u') = if tOf c > 0 && used < budget then (stepOne c, used + 1) else (c, used)
          (rest, u'', l) = pass u' cs
      in (c' : rest, u'', l || (tOf c' > 0 && u' > used))

chainsAdvance :: (Vec -> Int -> Vec) -> Int -> [Chain] -> ([Chain], Bool)
chainsAdvance epsFn = chainsAdvanceBy chT (chainStep epsFn)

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
