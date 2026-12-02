-- ============================================
-- 73-10 並列の試行で方策を学ぶ（進化戦略）─ 線形の方策 u = w·(x, v, θ, ω) で、台車の上の振り子を立てる
--   1 世代：w に雑音 ±σε を足した 32 通りを、32 個の並列の世界で同時に試す → 長く立っていた雑音の方向へ w を動かす
--   w ← w + α/(nσ) Σ F_i ε_i（F_i = 順位で −0.5〜0.5 にそろえた点数）。勾配の式を知らなくても、試行の結果だけで学べる
--   価値関数を使う強化学習（Q 学習・方策勾配・DQN）はシリーズ 63 へ
-- 操作：D 棒の長さのランダム化 / スペース 止める / ↑↓ 1 コマの世代数 / R やり直し
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM, forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.|.), (.&.))
import Data.List (foldl', sortBy)
import qualified Data.Map.Strict as M
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

nPair, epLen :: Int
nPair = 16                                    -- ★ 雑音のペアの数（試行は 2 倍の 32）
epLen = 400                                   -- ★ 1 回の試行の長さ（400 ステップ = 8 秒）

sigma, alpha :: Double
sigma = 1.0                                   -- ★ 雑音の大きさ σ
alpha = 3.0                                   -- ★ 学習の歩幅 α

data World = World
  { wWt    :: !W4
  , wGen   :: !Int
  , wHist  :: [(Double, Double)]
  , wRand  :: !Bool
  , wRun   :: !Bool
  , wGpf   :: !Int
  , wShow  :: CB
  , wShowT :: !Int
  , wLastF :: [Double]
  , wRng   :: !Rng
  , wTest  :: [(String, Bool)] }

world0 :: World
world0 = restart (World (0, 0, 0, 0) 0 [] True True 1 (cartBatch 6) 0 [] (rngOf 1) [])

main :: IO ()
main = runSketch (sketch "73-10 Evolution strategy policy" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \_ _ w -> pure (step w)
  , skDraw  = draw
  , skEvent = event }

restart :: World -> World
restart w = newShow w { wRng = rngOf 73, wWt = (0, 0, 0, 0), wGen = 0, wHist = [], wLastF = [] }

-- ★ 方策のリスト ws を並列の世界で同時に試す。戻り値 = 立っていた割合（0〜1）
evalPop :: [W4] -> Int -> Bool -> [Double]
evalPop ws sd rz =
  let n = length ws
      (u1, s1) = rndIn (seedOf sd)
      (u2, s2) = rndIn s1
      x0 = (u1 * 2 - 1) * 0.5
      th0 = (u2 * 2 - 1) * 0.15
      drawLens :: Int -> Word32 -> [Double]
      drawLens k s
        | k <= 0 = []
        | rz = let (u, s') = rndIn s in (0.3 + 0.5 * u) : drawLens (k - 1) s'
        | otherwise = 0.5 : drawLens (k - 1) s
      lens = U.fromList (drawLens ((n + 1) `div` 2) s2)
      c0 = (cartBatch n) { cbX = U.replicate n x0, cbTh = U.replicate n th0, cbLen = U.generate n (\i -> lens U.! (i `div` 2)) }   -- ペアの 2 つは同じ世界（くらべやすい）
      wv = V.fromList ws
      c = foldl' (\cb _ -> let cb' = cartStepAll cb (policyForces wv cb) in U.sum (cbX cb') `seq` cb') c0 [1 .. epLen]
  in map (\s -> i2d s / i2d epLen) (U.toList (cbSteps c))

-- 点数を順位に：いちばん悪い = −0.5、いちばん良い = +0.5（はずれ値に強い）
centeredRanks :: [Double] -> [Double]
centeredRanks f =
  let n = length f
      idx = map fst (sortBy (\(i, a) (j, b) -> compare a b <> compare i j) (zip [0 :: Int ..] f))
      rk = U.toList (U.replicate n 0 U.// [ (i, if n > 1 then i2d k / i2d (n - 1) - 0.5 else 0) | (k, i) <- zip [0 :: Int ..] idx ])
  in rk

-- ★ 進化戦略の 1 歩：w + α/(nσ) Σ F_i ε_i
esUpdate :: [Double] -> [[Double]] -> [Double] -> Double -> Double -> [Double]
esUpdate w eps f al sg =
  let n = length eps
  in [ clampv (wj + (al / (i2d n * sg)) * foldl' (+) 0 (zipWith (\fi e -> fi * at' e j 0) f eps)) (-100) 100 | (j, wj) <- zip [0 ..] w ]

toL :: W4 -> [Double]
toL (a, b, c, d) = [a, b, c, d]

fromL :: [Double] -> W4
fromL xs = (at' xs 0 0, at' xs 1 0, at' xs 2 0, at' xs 3 0)

generation :: World -> World
generation w =
  let (eps, g) = runWith (wRng w) (fmap concat (replicateR nPair (do
                   e <- replicateR 4 randn
                   pure [e, map negate e])))                          -- ±ε のペア
      ws = [ fromL (zipWith (\v ej -> v + sigma * ej) (toL (wWt w)) e) | e <- eps ]
      f = evalPop ws (wGen w * 7 + 1) (wRand w)
      wt' = fromL (esUpdate (toL (wWt w)) eps (centeredRanks f) alpha sigma)
      gen' = wGen w + 1
      test = evalPop (replicate 16 wt') (100000 + gen') (wRand w)   -- 今の w を、学習に使っていない 16 の世界でためす
      h = pushCap 400 (meanOf f, meanOf test) (wHist w)
  in meanOf test `seq` w { wRng = g, wLastF = f, wWt = wt', wGen = gen', wHist = h }

-- 下に動かして見せる 6 つの世界（今の w）
newShow :: World -> World
newShow w =
  let go :: Int -> Word32 -> [(Double, Double, Double)]
      go 0 _ = []
      go k s = let (a, s1) = rndIn s
                   (b, s2) = rndIn s1
                   (l, s3) = if wRand w then (let (u, s') = rndIn s2 in (0.3 + 0.5 * u, s')) else (0.5, s2)
               in ((a * 2 - 1) * 0.5, (b * 2 - 1) * 0.15, l) : go (k - 1) s3
      rows = go 6 (seedOf (wGen w + 5))
      c = (cartBatch 6) { cbX = U.fromList [ x | (x, _, _) <- rows ], cbTh = U.fromList [ t | (_, t, _) <- rows ], cbLen = U.fromList [ l | (_, _, l) <- rows ] }
  in w { wShow = c, wShowT = 0 }

step :: World -> World
step w0 =
  let w1 = if wRun w0 && wGen w0 < 400 then foldl' (\w _ -> generation w) w0 [1 .. wGpf w0] else w0
      sh = iterate (\c -> cartStepAll c (policyForces (V.replicate 6 (wWt w1)) c)) (wShow w1) !! 2
      w2 = w1 { wShow = sh, wShowT = wShowT w1 + 1 }
  in if wShowT w2 > 300 then newShow w2 else w2

draw :: Env -> World -> Picture
draw env w = view env
  ([ blueprint env
   , hudTitle env "Evolution strategy: learn to balance the pole from 32 parallel trials"
       "D randomize pole length   Space pause   Up/Down generations per frame   R restart"
   -- ---- 学習曲線
   , plotAxes g "generation" "fraction of time upright (1 = all 8 s)" [0, gx1 g] [0, 0.5, 1]
   , drawCurveX g xsArr (map fst (wHist w)) dimc 1.5
   , drawCurveX g xsArr (map snd (wHist w)) yel 2.5
   , legend (gx g + 10) (gy g + gh g + 50) [(dimc, "Mean of the 32 noisy tries"), (yel, "Current w in 16 new worlds")]
   -- ---- 動かして見せる
   , note ("With the current policy w (" ++ (if wRand w then "random pole lengths" else "pole length 0.5 m") ++ ")") (gx g) (by - 10) ink 14 ]
   ++ [ Pictures [ Color (col linec) (Line [(cx - bw / 2 + 6, cy + 14), (cx + bw / 2 - 6, cy + 14)])
                 , drawCartPole cx cy (bw / 3.2) (clampv (cbX sh U.! i) (-1.3) 1.3) (cbTh sh U.! i) (cbLen sh U.! i) (if dn then coral else sky) 2
                 , if dn then note "fell" (cx - 20) (cy + 40) coral 14 else Blank ]
      | i <- [0 .. 5], let cx = gx g + bw * i2f i + bw / 2, let cy = by + 120, let dn = cbDone sh U.! i ]
   ++
   -- ---- 右のパネル
   [ panelBox rx 110 390 420
   , note ("Generation " ++ show (wGen w) ++ " (1 gen = " ++ show (2 * nPair) ++ " tries x " ++ show epLen ++ " steps)") (rx + 16) 138 ink 15
   , note "Policy weights w" (rx + 16) 172 yel 14 ]
   ++ [ let y = 192 + i2f j * 30
            l = f2 (clampv (v / 30) (-1) 1) * 120
        in Pictures [ note nm (rx + 16) (y + 14) dimc 14
                    , Color (col (if v >= 0 then yel else coral)) (rectTL (rx + 230 + min 0 l) (y + 2) (abs l) 16)
                    , Color (col linec) (Line [(rx + 230, y), (rx + 230, y + 20)])
                    , note (fmtN v 2) (rx + 110) (y + 14) ink 14 ]
      | (j, nm, v) <- zip3 [0 :: Int ..] ["position x", "velocity v", "angle th", "ang. vel."] (toL (wWt w)) ]
   ++
   [ note "w <- w + a/(n s) Sum F_i e_i" (rx + 16) 346 sky 15
   , note ("sigma = " ++ jsNum sigma ++ ", alpha = " ++ jsNum alpha ++ ", n = " ++ show (2 * nPair) ++ " (+-e pairs)") (rx + 16) 372 dimc 14
   , note "F_i = scores turned into ranks (sum 0)" (rx + 16) 396 dimc 14
   , note ("Last gen: longest " ++ (if null lf then "-" else fmtN (maxOr 0 lf) 2) ++ ", shortest " ++ (if null lf then "-" else fmtN (minOr 0 lf) 2)) (rx + 16) 424 dimc 14
   , note ("Randomization " ++ (if wRand w then "on" else "off") ++ " (D)   " ++ show (wGpf w) ++ " gen/frame (Up/Down)") (rx + 16) 456 (if wRand w then yel else dimc) 14
   , note "No gradients: learns from trial scores only" (rx + 16) 488 mint 14
   , note "If every score is 0, nothing is learned (-> 11)" (rx + 16) 512 dimc 14
   , drawSelfTest env (wTest w) ])
  where
    g = G 70 120 (envW env - 540) 230 0 (i2d (max 40 (wGen w))) 0 1
    off = max 0 (wGen w - length (wHist w))
    xsArr = [ i2d (i + off) | i <- [0 .. length (wHist w) - 1] ]
    by = gy g + gh g + 120
    bw = (gw g - 20) / 6
    sh = wShow w
    rx = envW env - 420
    lf = wLastF w

event :: Env -> Event -> World -> IO World
event _ ev w = pure $ case ev of
  EventKey (SpecialKey KeySpace) Down _ _ -> w { wRun = not (wRun w) }
  EventKey (SpecialKey KeyUp) Down _ _ -> w { wGpf = min 4 (wGpf w + 1) }
  EventKey (SpecialKey KeyDown) Down _ _ -> w { wGpf = max 1 (wGpf w - 1) }
  EventKey (Char c) Down _ _
    | c `elem` "dD" -> newShow w { wRand = not (wRand w) }
    | c `elem` "rR" -> restart w
  _ -> w

-- ---------- やってみよう ----------
-- 1. 何世代で 8 秒ずっと立てられるようになる？ 学んだ w は 09 の手で決めた w = (1, 2, 25, 4) と似ている？
-- 2. sigma を 0.1 にすると？ 5 にすると？
-- 3. D でランダム化をオフにして学ぶと、短い棒・長い棒の世界で立てられる？
-- 4. nPair を 4 にすると、学習曲線はどうなる？（試行が少ないと、方向の見積もりがぶれる）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("2 次関数・決まった雑音：進化戦略の 1 歩 = 手計算のベクトル (0.5, 1)", near (at' w1 0 0) 0.5 1e-12 && near (at' w1 1 0) 1 1e-12)
  , ("順位の点数：合計 0、いちばん良い = 0.5、いちばん悪い = −0.5", near (sumOf r) 0 1e-12 && at' r 3 0 == 0.5 && at' r 1 0 == -0.5)
  , ("同じ種・同じ方策なら同じ結果、手で決めた w は 8 秒立つ、w = 0 はすぐ倒れる", a == b && at' a 0 0 == 1 && at' a 1 1 < 0.3)
  , ("25 世代で、新しい世界での成績が上がる（+0.3 以上）", snd (lastOr (0, 0) (wHist wt)) > start + 0.3) ]
  where
    eps = [[1, 0], [-1, 0], [0, 1], [0, -1]]
    w0 = [1, 2]
    sg = 0.1
    f = [ negate ((at' w0 0 0 + sg * at' e 0 0) ** 2 + (at' w0 1 0 + sg * at' e 1 0) ** 2) | e <- eps ]
    w1 = esUpdate w0 eps f 0.5 sg            -- 2 次関数 F(w) = −|w|² なら、手計算で w1 = w0 − α·w0 = (0.5, 1)
    r = centeredRanks [3, 1, 2, 5]
    a = evalPop [(1, 2, 25, 4), (0, 0, 0, 0)] 9 True
    b = evalPop [(1, 2, 25, 4), (0, 0, 0, 0)] 9 True
    start = meanOf (evalPop (replicate 16 (0, 0, 0, 0)) 100000 True)
    wt = iterate generation (World (0, 0, 0, 0) 0 [] True True 1 (cartBatch 6) 0 [] (rngOf 73) []) !! 25

-- ==================================================
-- ここから下は「シミュレータの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- シミュレーションの世界は m・kg・秒で、y が上（scrX・scrY で画面に直す）
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（設計図：濃い青の紙、白い線、工事の黄色とさんご色）
type RGB = (Float, Float, Float)

bgc, ink, yel, coral, sky, mint, lilac, orng, dimc, panelc, linec, gridc, errc :: RGB
bgc = (14, 38, 72)                            -- 背景（設計図の青）
ink = (226, 240, 250)                         -- 文字（うすい水色がかった白）
yel = (255, 204, 40)
coral = (240, 116, 96)
sky = (120, 196, 236)
mint = (130, 220, 170)
lilac = (184, 164, 240)
orng = (250, 160, 70)
dimc = (140, 168, 200)
panelc = (22, 54, 96)
linec = (56, 92, 140)
gridc = (30, 62, 104)
errc = (255, 90, 90)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

mixCol :: RGB -> RGB -> Float -> RGB
mixCol (a0, a1, a2) (b0, b1, b2) u = (a0 + (b0 - a0) * u, a1 + (b1 - a1) * u, a2 + (b2 - a2) * u)


-- clampv(v, a, b)：はさむ（NaN なら a に戻す）
clampv :: Double -> Double -> Double -> Double
clampv v a b = if v < a then a else if v > b then b else if isNaN v then a else v

clampF' :: Float -> Float -> Float -> Float
clampF' v a b = if v < a then a else if v > b then b else if isNaN v then a else v

sumOf :: [Double] -> Double                   -- 左から順に足す（JavaScript の for と同じ順番）
sumOf = foldl' (+) 0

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

ceilI :: Double -> Int
ceilI v = negate (floorI (negate v))

-- Math.max・Math.min と同じく NaN が混じったら NaN
maxN, minN :: Double -> Double -> Double
maxN a b = if isNaN a || isNaN b then 0 / 0 else max a b
minN a b = if isNaN a || isNaN b then 0 / 0 else min a b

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

hypot :: Double -> Double -> Double          -- Math.hypot(a, b)：hypotJs [a, b] と同じ計算を速く
hypot a b
  | isInfinite a || isInfinite b = 1 / 0
  | isNaN a || isNaN b = 0 / 0
  | mx == 0 = 0
  | otherwise = let n1 = aa / mx
                    p1 = n1 * n1
                    c1 = p1 - p1
                    n2 = bb / mx
                    s2 = n2 * n2 - c1
                in sqrt (p1 + s2) * mx
  where aa = abs a
        bb = abs b
        mx = if bb > aa then bb else aa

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

maxOr :: Ord a => a -> [a] -> a
maxOr d xs = if null xs then d else maximum xs

minOr :: Ord a => a -> [a] -> a
minOr d xs = if null xs then d else minimum xs

-- リストの i 番目を f で変える
modifyAt :: Int -> (a -> a) -> [a] -> [a]
modifyAt i f xs = [if k == i then f x else x | (k, x) <- zip [0 ..] xs]

setAt :: Int -> a -> [a] -> [a]
setAt i v = modifyAt i (const v)

-- 長さ n までに（古いものから捨てる。p5.js 版の push → shift）
pushCap :: Int -> a -> [a] -> [a]
pushCap n v xs = let ys = xs ++ [v] in if length ys > n then drop (length ys - n) ys else ys

-- 最初にいちばん大きい値の番号（同点なら小さい番号）
argMax :: [Double] -> Int
argMax xs = fst (foldl' (\(bi, bv) (i, v) -> if v > bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))

joinWith :: String -> [String] -> String
joinWith sep xs = case xs of
  [] -> ""
  (a : rest) -> a ++ concatMap (sep ++) rest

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

-- v.toFixed(d) そのまま（−0.0000 も残す）
toFixed :: Double -> Int -> String
toFixed v d
  | not (isFin v) = jsNum v
  | otherwise = (if v < 0 then "-" else "") ++ fixedDigits (floor (toRational (abs v) * 10 ^ d + 1 / 2)) d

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


meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

-- Math.sign（0 は 0、NaN は NaN）
jsSign :: Double -> Double
jsSign v = if v > 0 then 1 else if v < 0 then -1 else v

-- +v.toFixed(d)（小数 d 桁に丸めた数）
fixedNum :: Int -> Double -> Double
fixedNum d v
  | not (isFin v) = v
  | otherwise = let n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer
                    r = fromRational (fromIntegral n / 10 ^ d) :: Double
                in if v < 0 then negate r else r

-- 3 けたごとにコンマ（toLocaleString）
commas :: Int -> String
commas n
  | n < 0 = '-' : commas (negate n)
  | otherwise = let s = show n
                    grp xs = if length xs <= 3 then [xs] else let (a, b) = splitAt (length xs - 3) xs in grp a ++ [b]
                in joinWith "," (grp s)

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

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\(Rng s) -> let a = s + 0x6d2b79f5 in (rndOut a, Rng a))

rndInt :: Int -> Int -> R Int                 -- a〜b の整数
rndInt a b = do u <- rnd; pure (a + floor (u * i2d (b - a + 1)))

rndRange :: Double -> Double -> R Double      -- a〜b の小数（p5.js 版の rndRange）
rndRange a b = do u <- rnd; pure (a + (b - a) * u)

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

-- 世界ごとの乱数（p5.js 版の rndIn(st, i)）：状態 s（32 ビット）から (0〜1 の数, 次の状態)
rndIn :: Word32 -> (Double, Word32)
rndIn s = let a = s + 0x6d2b79f5 in (rndOut a, a)

-- [x >>> 0 || 1]：32 ビットに直して、0 なら 1
seedOf :: Int -> Word32
seedOf s = let w = fromIntegral s :: Word32 in if w == 0 then 1 else w

-- いまの列の状態を取り出す・入れる（世界ごとの乱数とまぜて使うとき）
getRng :: R Rng
getRng = R (\s -> (s, s))

putRng :: Rng -> R ()
putRng g = R (\_ -> ((), g))

-- ---- 台車の上の振り子（倒立振子）を n 個まとめて：unboxed な配列に「位置・速度・角度・角速度」を並べる
cartDt, cartG :: Double
cartDt = 0.02
cartG = 9.8

data CB = CB { cbN :: !Int, cbX, cbV, cbTh, cbOm, cbMc, cbMp, cbLen :: U.Vector Double
             , cbDone :: U.Vector Bool, cbSteps :: U.Vector Int, cbSeed :: U.Vector Word32 }

cartBatch :: Int -> CB
cartBatch n = let z = U.replicate n 0 in CB n z z z z (U.replicate n 1) (U.replicate n 0.1) (U.replicate n 0.5) (U.replicate n False) (U.replicate n 0) (U.replicate n 0)

type W4 = (Double, Double, Double, Double)

-- 運動方程式 → (台車の加速度, 振り子の角加速度)
cartAcc :: Double -> Double -> Double -> Double -> Double -> Double -> (Double, Double)
cartAcc th om f mc mp len =
  let s = sin th
      c = cos th
      tot = mc + mp
      tmp = (f + mp * len * om * om * s) / tot
      al = (cartG * s - c * tmp) / (len * (4 / 3 - (mp * c * c) / tot))
  in (tmp - (mp * len * al * c) / tot, al)

-- ★ 全部の世界を 1 ステップ（倒れた世界は止める）
cartStepAll :: CB -> U.Vector Double -> CB
cartStepAll cb force =
  let one i =
        let x = cbX cb U.! i; v = cbV cb U.! i; th = cbTh cb U.! i; om = cbOm cb U.! i
        in if cbDone cb U.! i then (x, v, th, om, True, cbSteps cb U.! i)
           else let f = clampv (force U.! i) (-10) 10
                    (a0, a1) = cartAcc th om f (cbMc cb U.! i) (cbMp cb U.! i) (cbLen cb U.! i)
                    v' = v + cartDt * a0
                    x' = x + cartDt * v'
                    om' = om + cartDt * a1
                    th' = th + cartDt * om'
                in (x', v', th', om', abs th' > 0.6 || abs x' > 2.4, cbSteps cb U.! i + 1)
      (xs, vs, ths, oms, dn, sts) = U.unzip6 (U.generate (cbN cb) one)
  in cb { cbX = xs, cbV = vs, cbTh = ths, cbOm = oms, cbDone = dn, cbSteps = sts }

-- 1 つだけの版（くらべる用）：(x, v, θ, ω)
cartStep1 :: (Double, Double, Double, Double) -> (Double, Double, Double) -> Double -> (Double, Double, Double, Double)
cartStep1 (x, v, th, om) (mc, mp, len) f =
  let (a0, a1) = cartAcc th om (clampv f (-10) 10) mc mp len
      v' = v + cartDt * a0
      om' = om + cartDt * a1
  in (x + cartDt * v', v', th + cartDt * om', om')

linPolicy :: W4 -> Double -> Double -> Double -> Double -> Double   -- 線形の方策 u = w·s
linPolicy (w0, w1, w2, w3) x v th om = clampv (w0 * x + w1 * v + w2 * th + w3 * om) (-10) 10

-- 方策のリストで力をまとめて計算
policyForces :: V.Vector W4 -> CB -> U.Vector Double
policyForces ws cb = U.generate (cbN cb) (\i -> linPolicy (ws V.! i) (cbX cb U.! i) (cbV cb U.! i) (cbTh cb U.! i) (cbOm cb U.! i))

-- 台車と棒を描く（s = 1 m の画素数）
drawCartPole :: Float -> Float -> Float -> Double -> Double -> Double -> RGB -> Float -> Picture
drawCartPole cx cy s x th len c wt =
  let px = cx + f2 x * s
      top = cy - 0.12 * s
  in Color (col c) (Pictures [ frameTL wt (px - 0.25 * s) (cy - 0.12 * s) (0.5 * s) (0.24 * s)
                             , lineW wt (px, top) (px + f2 (sin th) * 2 * f2 len * s, top - f2 (cos th) * 2 * f2 len * s) ])

-- ---- グラフの道具：G { 左上 x y, 幅 w, 高さ h, x の範囲 x0〜x1, y の範囲 y0〜y1 }
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX :: G -> Double -> Float
gX g v = gx g + f2 (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g

gY :: G -> Double -> Float
gY g v = gy g + gh g - f2 (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

-- 枠と目盛り（目盛りの数は有効数字 4 桁）、x 軸と y 軸の名前
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures
  [ Color (col linec) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , Pictures [ sayT (precN 4 v) (gX g v) (gy g + gh g + 4) 14 (col dimc) True | v <- xt ]
  , Pictures [ sayRM (precN 4 v) (gx g - 5) (gY g v) 14 (col dimc) | v <- yt ]
  , sayR xl (gx g + gw g) (gy g + gh g + 34) 14 (col ink)
  , say yl (gx g) (gy g - 8) 14 (col ink) ]

-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> thickPath w pts
  _ -> Blank

-- arr !! i を x = i に（drawCurveX は x = xs !! i）。長いときは間引いて 600 点まで
drawCurve :: G -> [Double] -> RGB -> Float -> Picture
drawCurve g arr = drawCurveX g (map i2d [0 :: Int ..]) arr

drawCurveX :: G -> [Double] -> [Double] -> RGB -> Float -> Picture
drawCurveX g xs arr c sw =
  let n = length arr
      stride = max 1 ((n + 599) `div` 600)
      pts = [ (gX g x, gY g v) | (i, x, v) <- zip3 [0 :: Int ..] xs arr, i `mod` stride == 0, isFin v ]
  in Color (col c) (polyline sw pts)

-- 凡例：items = [(色, 名前)]
legend :: Float -> Float -> [(RGB, String)] -> Picture
legend x y items = Pictures [ Pictures [ Color (col c) (rectTL x (yy - 5) 16 10), sayLM s (x + 22) yy 14 (col ink) ] | (k, (c, s)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]

-- 矢印（太さ sw、頭の大きさ hs）
arrowLine :: Float -> Color -> (Float, Float) -> (Float, Float) -> Float -> Picture
arrowLine sw c (x1, y1) (x2, y2) hs =
  let l0 = hyp (x2 - x1) (y2 - y1)
      l = if l0 == 0 then 1 else l0
      ux = (x2 - x1) / l
      uy = (y2 - y1) / l
  in Color c (Pictures [ lineW sw (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
                       , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ])

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- 画面の文字は ASCII だけ（∞ や − などは近い ASCII に直す）
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '∞' -> "inf"; '−' -> "-"; '×' -> "x"; '≈' -> "~"; '≤' -> "<="; '≥' -> ">="; '→' -> "->"; '←' -> "<-"
          '·' -> "."; '…' -> "..."; '✓' -> "OK"; '✗' -> "x"; 'π' -> "pi"; 'α' -> "a"; 'β' -> "b"; 'θ' -> "th"
          'ω' -> "w"; 'τ' -> "tau"; 'Δ' -> "d"; '°' -> " deg"; '²' -> "^2"; '³' -> "^3"; 'μ' -> "mu"; '±' -> "+-"
          'σ' -> "s"; 'λ' -> "lambda"; 'ᵀ' -> "^T"; '√' -> "sqrt"; '≠' -> "!="; '⁴' -> "^4"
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
frameTL wt x y w h = thickPath wt [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y - wt / 2)]

hyp :: Float -> Float -> Float
hyp a b = sqrt (a * a + b * b)

-- 太さ wt の線分
lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture
lineW = thickLine

-- 線分を長方形 (bx, by, bw, bh) の中だけに切る（はみ出す部分を描かない。リャン-バースキー法）
clipSeg :: (Float, Float, Float, Float) -> (Float, Float) -> (Float, Float) -> Maybe ((Float, Float), (Float, Float))
clipSeg (bx, by, bw, bh) (x1, y1) (x2, y2) =
  let dx = x2 - x1
      dy = y2 - y1
      edges = [(-dx, x1 - bx), (dx, bx + bw - x1), (-dy, y1 - by), (dy, by + bh - y1)]
      step Nothing _ = Nothing
      step (Just (t0, t1)) (p, q)
        | p == 0 = if q < 0 then Nothing else Just (t0, t1)
        | p < 0 = let r = q / p in if r > t1 then Nothing else Just (max t0 r, t1)
        | otherwise = let r = q / p in if r < t0 then Nothing else Just (t0, min t1 r)
  in case foldl' step (Just (0, 1)) edges of
       Just (t0, t1) | not (isNaN x1 || isNaN y1 || isNaN x2 || isNaN y2) -> Just ((x1 + t0 * dx, y1 + t0 * dy), (x1 + t1 * dx, y1 + t1 * dy))
       _ -> Nothing

-- 長方形の中だけに描く線分（太さ wt）
lineIn :: (Float, Float, Float, Float) -> Float -> (Float, Float) -> (Float, Float) -> Picture
lineIn box wt a b = maybe Blank (uncurry (lineW wt)) (clipSeg box a b)

-- 点 (x, y) が長方形 (bx, by, bw, bh) の中か（左上を含み、右下を含まない）
inBox :: (Float, Float) -> (Float, Float, Float, Float) -> Bool
inBox (mx, my) (bx, by, bw, bh) = mx >= bx && mx < bx + bw && my >= by && my < by + bh

-- パネル（p5.js 版の角の丸い長方形）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Color (col panelc) (rectTL x y w h)

-- 左上の見出しと操作の説明（説明は幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (say t 30 38 22 (col ink) : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])


-- 設計図の方眼（20 px ごと。100 px ごとに濃い線）
blueprint :: Env -> Picture
blueprint env =
  let w = envW env
      h = envH env
      c k = col (if k `mod` 100 == 0 then linec else gridc)
  in Pictures ([ Color (c x) (Line [(i2f x, 0), (i2f x, h)]) | x <- [0, 20 .. floor w - 1 :: Int] ]
               ++ [ Color (c y) (Line [(0, i2f y), (w, i2f y)]) | y <- [0, 20 .. floor h - 1 :: Int] ])

-- 点線（太さ wt、線 dash・すき間 gap の長さ）
dashLine :: Float -> Float -> Float -> (Float, Float) -> (Float, Float) -> Picture
dashLine wt dash gap (x1, y1) (x2, y2) =
  let l = hyp (x2 - x1) (y2 - y1)
      ux = (x2 - x1) / max 1e-6 l
      uy = (y2 - y1) / max 1e-6 l
      n = if isNaN l then 0 else min 400 (ceiling (l / (dash + gap)) :: Int)
  in Pictures [ lineW wt (x1 + ux * a, y1 + uy * a) (x1 + ux * b, y1 + uy * b)
              | k <- [0 .. n - 1], let a = i2f k * (dash + gap), let b = min l (a + dash), b > a ]

-- 点線の折れ線
dashPath :: Float -> Float -> Float -> [(Float, Float)] -> Picture
dashPath wt dash gap pts = Pictures (zipWith (dashLine wt dash gap) pts (drop 1 pts))

-- シミュレーションの世界 → 画面：vw = (ox, oy, s)（画面の原点と 1 m あたりの画素数）。y は上向き
type VW = (Double, Double, Double)

scrX :: VW -> Double -> Float
scrX (ox, _, s) x = f2 (ox + x * s)

scrY :: VW -> Double -> Float
scrY (_, oy, s) y = f2 (oy - y * s)

scrP :: VW -> (Double, Double) -> (Float, Float)
scrP vw (x, y) = (scrX vw x, scrY vw y)

-- ---- 自己テストの道具
near :: Double -> Double -> Double -> Bool
near a b tol = isFin a && abs (a - b) <= tol

noNaN :: [Double] -> Bool                     -- NaN がない（∞ はよい）
noNaN = not . any isNaN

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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col mint else col errc)
