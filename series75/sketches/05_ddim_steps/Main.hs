-- ============================================
-- 75-05 段数を減らす（DDIM）─ 04 と同じしくみで学んだ 1 つのネットを、2 つの作り方で使う。
--   DDPM：40 段すべてで少しずつノイズを足しながら戻る（確率的）。DDIM：ノイズを足さず、段を飛ばして k 段で戻る（決定的）。
--   DDIM の 1 段：いまの x と eps_hat から x_0 を予想 → その x_0 と同じ eps_hat で、前の段の位置を組み立てる。
--   同じノイズ x_T から始めると、DDIM は何度やっても同じ点になる。段数（= ネットを呼ぶ回数）と、データとのずれをくらべる。
-- 操作：1 2 3 データの形 / N 別のノイズ x_T / スペース 学習を止める・続ける / R 学習をやり直す
-- ============================================
{-# LANGUAGE BangPatterns #-}
{-# OPTIONS_GHC -O2 #-}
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
import GHC.Clock (getMonotonicTime)
nT, hid, bs, stepsPerFrame, trainMax :: Int
nT = 40                                       -- ★ 04 と同じ設定（1 コマの学習は 4 回）
hid = 64
bs = 64
stepsPerFrame = 4
trainMax = 6000

ks :: [Int]
ks = [1, 2, 5, 10, 20, 40]                    -- ★ くらべる DDIM の段数

nGen, callsPerFrame, warmChunk :: Int
nGen = 300                                    -- ★ 作る点の数
callsPerFrame = 3                             -- ★ 1 コマでネットを呼ぶ回数（生成）
warmChunk = 25                                -- R・1 2 3 の直後の 250 回の学習を、1 コマにこの回数ずつ（画面を止めないため）

-- 作り終えた結果：点、かかった時間 [ms]、データとのずれ、ネットを呼んだ回数
data Res = Res { rPts :: !Arr, rMs :: !Double, rD :: !Double, rCalls :: !Int }

-- いま進めている作り方：j = 0 は DDPM、1〜 は DDIM の ks !! (j − 1) 段
data Job = Job { jJ :: !Int, jX :: !Arr, jTs :: [Int], jI :: !Int, jMs :: !Double, jRng :: !Rng }

data World = World
  { wShape   :: !Int
  , wData    :: !Arr
  , wRef     :: !Arr
  , wNet     :: !Net
  , wOpt     :: !Adam
  , wSteps   :: !Int
  , wPaused  :: !Bool
  , wXtSeed  :: !Int
  , wXT      :: !Arr                          -- 共通のノイズ x_T
  , wResults :: [Maybe Res]
  , wJob     :: !Job
  , wWarm    :: !Int                          -- まだ残っている最初の学習の回数
  , wRng     :: !Rng
  , wTest    :: [(String, Bool)] }

sch :: Sched
sch = makeSched nT 1e-3 0.25

world0 :: World
world0 = finishWarm (rebuild (World 1 U.empty U.empty (Net []) (makeAdam (Net [])) 0 False 1 U.empty [] (Job 0 U.empty [] 0 0 (rngOf 1)) 0 (rngOf 1) []))

main :: IO ()
main = runSketch (sketch "75-05 DDIM: fewer steps" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      let w = world0 { wTest = selfTest }
      U.sum (wXT w) `seq` pure w
  , skStep  = \_ _ w -> step w
  , skDraw  = draw
  , skEvent = event }

withRng :: World -> R a -> (a, World)
withRng w m = let (a, g) = runWith (wRng w) m in (a, w { wRng = g })

rebuild :: World -> World
rebuild w0 =
  let ((d, r, n), w) = withRng w0 { wRng = rngOf (7505 + wShape w0) } ((,,) <$> makeShape (wShape w0) 2000 <*> makeShape (wShape w0) nGen <*> makeNet [2 + tembN, hid, hid, 2])
  in w { wData = d, wRef = r, wNet = n, wOpt = makeAdam n, wSteps = 0, wWarm = 250, wResults = replicate (length ks + 1) Nothing }

-- 別のノイズ x_T（いまの乱数の列は使わない：種 75050 + xtSeed から作って、もとの列にもどす）
newNoise :: World -> World
newNoise w = let x = withSeed (75050 + wXtSeed w) (U.fromList <$> replicateR (2 * nGen) randn)
             in startJob 0 w { wXT = x, wResults = replicate (length ks + 1) Nothing }

lrAt :: Int -> Double
lrAt s = 0.008 * (0.1 + 0.9 * 0.5 * (1 + cos (pi * min 1 (i2d s / i2d trainMax))))

trainSome :: Int -> World -> World
trainSome k w0 = go k w0
  where
    go 0 w = w
    go i w
      | wSteps w >= trainMax = w
      | otherwise =
          let (tr, w1) = withRng w (diffTrainStep (wNet w) (wOpt w) sch (wData w) 2 bs (lrAt (wSteps w)) noCond 0)
          in go (i - 1) w1 { wNet = trNet tr, wOpt = trOpt tr, wSteps = wSteps w + 1 }

finishWarm :: World -> World
finishWarm w = if wWarm w > 0 then newNoise (trainSome (wWarm w) w { wWarm = 0 }) else w

-- ★ k 段の DDIM（決定的）。ネットを k 回呼ぶ
ddimRun :: Net -> Arr -> Int -> Arr
ddimRun net x0 k = let ts = ddimTimes nT k
                   in foldl' (\x (t, tp) -> ddimStep sch t tp x (predEps net x (U.length x `div` 2) 2 t nT U.empty 0)) x0 (zip ts (drop 1 ts))

-- j = 0 は DDPM（40 → 0 の全部の段）、1〜 は DDIM。DDPM が足すノイズは、決まった種 7559 の列から
startJob :: Int -> World -> World
startJob j w = let ts = if j == 0 then [nT, nT - 1 .. 0] else ddimTimes nT (at' ks (j - 1) 1)
               in w { wJob = Job j (wXT w) ts 0 0 (Rng 7559) }

-- ★ ネットを calls 回まで呼んで、いまの作り方を進める
advanceJob :: Int -> World -> World
advanceJob calls w =
  let job = wJob w
      tsV = jTs job
      nLast = length tsV - 1
      go c jb
        | c >= calls || jI jb >= nLast = jb
        | otherwise =
            let t = at' tsV (jI jb) 0
                eh = predEps (wNet w) (jX jb) nGen 2 t nT U.empty 0
                (x', g') = if jJ jb == 0 then runWith (jRng jb) (ddpmStep sch t (jX jb) eh)
                           else (ddimStep sch t (at' tsV (jI jb + 1) 0) (jX jb) eh, jRng jb)
            in go (c + 1) jb { jX = x', jI = jI jb + 1, jRng = g' }
  in w { wJob = go 0 job }

-- 終わった作り方を結果にして、次の作り方へ
finishJob :: World -> World
finishJob w =
  let job = wJob w
  in if jI job >= length (jTs job) - 1
       then let r = Res (jX job) (jMs job) (swd (jX job) (wRef w)) (length (jTs job) - 1)
            in startJob ((jJ job + 1) `mod` (length ks + 1)) w { wResults = setAt (jJ job) (Just r) (wResults w) }
       else w

step :: World -> IO World
step w
  | wWarm w > 0 = let k = min warmChunk (wWarm w)
                      w1 = trainSome k w { wWarm = wWarm w - k }
                  in pure (if wWarm w1 == 0 then newNoise w1 else w1)
  | otherwise = do
      let w1 = if wPaused w then w else trainSome stepsPerFrame w
      _ <- pure $! (wSteps w1 `seq` U.sum (lB (lastOr (Layer 0 0 U.empty U.empty) (netL (wNet w1)))))
      t0 <- getMonotonicTime
      let w2 = advanceJob callsPerFrame w1
      _ <- pure $! U.sum (jX (wJob w2))
      t1 <- getMonotonicTime
      let job = wJob w2
          w3 = finishJob w2 { wJob = job { jMs = jMs job + (t1 - t0) * 1000 } }
      pure $! forceW w3

forceW :: World -> World
forceW w = U.sum (jX (wJob w)) `seq` wSteps w `seq` w

draw :: Env -> World -> Picture
draw env w = view env
  ( [ paper env
    , hudTitle env "Fewer steps: DDPM (40 steps, random) vs DDIM (k steps, deterministic)"
        ("1 2 3 data shape (" ++ at' shapeNames (wShape w) "" ++ ")   N other noise x_T   Space " ++ (if wPaused w then "resume" else "pause")
         ++ " training   R retrain   (training " ++ show (wSteps w) ++ " / " ++ show trainMax ++ ")") ]
    ++ [ panel j | j <- [-1 .. length ks] ]
    ++ (if gw > 200 then graphPart else [])
    ++ [ if wWarm w > 0 then note "training the first 250 steps ..." 40 100 indigo 14 else Blank
       , drawSelfTest env (wTest w) ] )
  where
    pw = min 170 ((envW env - 60) / 4 - 14)
    cols = 4 :: Int
    panel j =
      let c = (j + 1) `mod` cols
          r = (j + 1) `div` cols
          x0 = 40 + i2f c * (pw + 14)
          y0 = 110 + i2f r * (pw + 52)
          vw = VW (x0 + pw / 2) (y0 + pw / 2) (pw / 5.4)
      in if j < 0 then Pictures [ panelBox x0 y0 pw pw, dots (wRef w) verm 110 2.5 vw 2.65, note "data" x0 (y0 + pw + 18) verm 14 ]
         else case at' (wResults w) j Nothing of
           Nothing -> panelBox x0 y0 pw pw
           Just rs -> let c' = if j == 0 then plum else indigo
                      in Pictures [ panelBox x0 y0 pw pw, dots (rPts rs) c' 120 2.5 vw 2.65
                                  , note ((if j == 0 then "DDPM 40" else "DDIM " ++ show (at' ks (j - 1) 0)) ++ ": dist " ++ fmtN (rD rs) 3) x0 (y0 + pw + 18) c' 14
                                  , note (show (rCalls rs) ++ " calls, " ++ fmtN (rMs rs) 1 ++ " ms") x0 (y0 + pw + 36) dimc 14 ]
    gx' = 40 + i2f cols * (pw + 14) + 30
    gw = envW env - gx' - 40
    g = G gx' 140 gw (min 260 (envH env * 0.33)) 0 (logBase 10 40) 0 0.4
    ddimPts = [ (gX g (logBase 10 (i2d (at' ks (j - 1) 1))), gY g (rD rs)) | j <- [1 .. length ks], Just rs <- [at' (wResults w) j Nothing] ]
    ty = gy g + gh g + 60
    graphPart =
      [ plotAxes g "steps (= net calls, log)" "distance to data (same x_T)" [] [0, 0.2, 0.4]
      , Pictures [ sayT (show k) (gX g (logBase 10 (i2d k))) (gy g + gh g + 4) 14 (col dimc) True | k <- ks ]
      , Color (col indigo) (polyline 2 ddimPts)
      , Color (col indigo) (Pictures [ circleAt x y 8 | (x, y) <- ddimPts ])
      , case at' (wResults w) 0 Nothing of
          Just rs -> Pictures [ Color (col plum) (circleAt (gX g (logBase 10 40)) (gY g (rD rs)) 12)
                              , note "DDPM" (gX g (logBase 10 40) - 50) (gY g (rD rs) - 10) plum 14 ]
          Nothing -> Blank
      , panelBox gx' ty gw 190
      , note "One DDIM step (step t -> earlier step s)" (gx' + 14) (ty + 26) ink 14
      , note "x_0 guess = (x - sqrt(1-ab_t) eps_hat) / sqrt(ab_t)" (gx' + 14) (ty + 52) dimc 14
      , note "x <- sqrt(ab_s) x_0 guess + sqrt(1-ab_s) eps_hat" (gx' + 14) (ty + 74) dimc 14
      , note "No noise added: same x_T -> same answer" (gx' + 14) (ty + 106) indigo 14
      , note "Fewer steps = faster; 1 step blurs to the mean" (gx' + 14) (ty + 130) indigo 14
      , note "DDPM adds noise each step, so it can't skip" (gx' + 14) (ty + 154) plum 14 ]

event :: Env -> Event -> World -> IO World
event _ ev w0 = pure $ case ev of
  EventKey (Char c) Down _ _
    | c `elem` "123" -> rebuild w { wShape = fromEnum c - fromEnum '1' }
    | c `elem` "nN" -> newNoise w { wXtSeed = wXtSeed w + 1 }
    | c `elem` "rR" -> rebuild w
  EventKey (SpecialKey KeySpace) Down _ _ -> w { wPaused = not (wPaused w) }
  _ -> w0
  where w = finishWarm w0                     -- キーの前に、残っている最初の学習をすませる（乱数の順番を p5.js 版と同じに）

-- ---------- やってみよう ----------
-- 1. DDIM 1 段・2 段・5 段で、形がどう変わる？ 何段あれば DDPM 40 段と同じぐらい？
-- 2. N で x_T を変えても、各パネルの「ずれ」はあまり変わらない？ DDIM 10 段を 2 回くらべると？
-- 3. ks に 3 や 30 を足してグラフを細かくしよう
-- 4. ロボットの方策では、1 回の行動を決めるのに何 ms 使える？ 段数と速さのバランスを考えよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest = withSeed 1 $ do
  let x = U.fromList [0.08, -0.13]
      eh = U.fromList [0.05, -0.04]
      aT = abar sch nT
      hand = [(0.08 - sqrt (1 - aT) * 0.05) / sqrt aT, (-0.13 + sqrt (1 - aT) * 0.04) / sqrt aT]
      y = ddimStep sch nT 0 x eh
      ok1 = near (y U.! 0) (hand !! 0) 1e-12 && near (y U.! 1) (hand !! 1) 1e-12
      x0 = [0.3, -0.7]
      runK k = let ts = ddimTimes nT k
               in foldl' (\z (t, tp) -> let a = abar sch t
                                            e = U.fromList [ ((z U.! q) - sqrt a * (x0 !! q)) / sqrt (1 - a) | q <- [0, 1] ]
                                        in ddimStep sch t tp z e) (U.fromList [1.1, 0.2]) (zip ts (drop 1 ts))
      okX = and [ near (z U.! 0) (x0 !! 0) 1e-9 && near (z U.! 1) (x0 !! 1) 1e-9 | k <- [1, 5, 40], let z = runK k ]
      okT = and [ length ts == k + 1 && headOr (-1) ts == nT && at' ts k (-1) == 0 && and (zipWith (>) ts (drop 1 ts))
                | k <- ks, let ts = ddimTimes nT k ]
  seedRng 7516
  n1 <- makeNet [2 + tembN, 16, 16, 2]
  a1 <- U.fromList <$> replicateR 40 randn
  let r1 = ddimRun n1 a1 10
      r2 = ddimRun n1 a1 10
  d <- makeShape 1 400
  rows <- mapM (\k -> do
                  u <- rnd
                  let tt = 1 + floorI (u * i2d nT)
                      aa = abar sch tt
                  es <- replicateR 2 randn
                  pure (i2d tt / i2d nT, es, [ sqrt aa * (d U.! (2 * k + q)) + sqrt (1 - aa) * e | (q, e) <- zip [0 ..] es ])) [0 .. 199]
  let et = U.fromList [ a' | (a', _, _) <- rows ]
      ee = U.fromList (concat [ b | (_, b, _) <- rows ])
      ex = U.fromList (concat [ c | (_, _, c) <- rows ])
      bigX = buildIn ex 200 2 (et U.!) U.empty 0
      l0 = mseLoss n1 bigX ee 200
  Trained _ n1' _ <- foldlR (\(Trained _ n o) _ -> diffTrainStep n o sch d 2 32 0.006 noCond 0) (Trained 0 n1 (makeAdam n1)) [1 .. 300 :: Int]
  pure
    [ ("DDIM 1 段（x_T → x_0）= 手計算 (x − √(1 − alpha_bar)·eps_hat)/√alpha_bar（1e-12）", ok1)
    , ("正しい eps を当てる予測なら、DDIM は 1・5・40 段のどれでも x_0 にぴったり着く", okX)
    , ("k 段の DDIM が通る段：k + 1 個、40 から 0 へ減るだけ", okT)
    , ("DDIM は決定的：同じ x_T から 2 回 → まったく同じ点", r1 == r2)
    , ("300 回学習すると、決まった評価用の組でノイズを当てる損失が下がる", mseLoss n1' bigX ee 200 < l0) ]

-- ==================================================
-- ここから下は「生成モデルの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- 数の並び（点の集まり [x0, y0, x1, y1, …] やネットの入力）は Arr = U.Vector Double
-- ==================================================
-- ---- 色と小さな道具（インクのにじみ：生成りの紙、墨の文字、藍 = 生成したもの、朱 = お手本・データ）
type RGB = (Float, Float, Float)

bgc, ink, indigo, verm, moss, ochre, plum, teal, dimc, panelc, linec, okc, badc, obsc :: RGB
bgc = (245, 241, 232)                         -- 背景（生成りの紙）
ink = (30, 32, 44)                            -- 文字（墨）
indigo = (46, 64, 152)                        -- 藍 = 生成したもの
verm = (218, 72, 40)                          -- 朱 = お手本・データ
moss = (60, 126, 84)
ochre = (186, 132, 24)
plum = (126, 66, 140)
teal = (22, 122, 136)
dimc = (114, 108, 100)
panelc = (234, 228, 216)
linec = (192, 184, 170)
okc = (36, 128, 68)
badc = (200, 40, 50)
obsc = (60, 56, 70)                           -- 障害物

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

sq :: Double -> Double                        -- 2 乗（x ** 2）
sq v = v * v

type Arr = U.Vector Double                    -- 数の並び（点の集まり [x0, y0, x1, y1, …] など）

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

-- ---- 小さなニューラルネット（全結合、隠れ層は tanh、出力はそのまま）。誤差逆伝播は手書き、最適化は Adam
-- 層 Layer：重み lW（W[o * nin + i] = 入力 i → 出力 o の重み）とバイアス lB
-- まとめて計算：入力 X は B 行 × nin 列を 1 本の Arr に並べたもの（行 = 1 つの例）
data Layer = Layer { lNin, lNout :: !Int, lW, lB :: !Arr }
newtype Net = Net { netL :: [Layer] }
type Grads = [(Arr, Arr)]                     -- 層ごとの (∂損失/∂W, ∂損失/∂b)
data Adam = Adam { adT :: !Int, adM, adV :: Grads }

makeNet :: [Int] -> R Net                     -- 重みは randn() × √(1/入力の数)
makeNet sizes = makeNetG sizes 1

makeNetG :: [Int] -> Double -> R Net          -- gain 倍の重みで
makeNetG sizes gain = do
  ls <- mapM (\(nin, nout) -> do
                let sc = gain * sqrt (1 / i2d nin)
                ws <- replicateR (nin * nout) (fmap (* sc) randn)
                pure (Layer nin nout (U.fromList ws) (U.replicate nout 0))) (zip sizes (drop 1 sizes))
  pure (forceNet (Net ls))

forceNet :: Net -> Net                        -- 中身を計算しきる（遅延をためない）
forceNet n = foldr (\l acc -> lW l `seq` lB l `seq` acc) () (netL n) `seq` n

netSizes :: Net -> [Int]
netSizes (Net ls) = case ls of
  [] -> []
  (l : _) -> lNin l : map lNout ls

-- 1 つの層の前向き（B 行まとめて）。最後の層だけ tanh をかけない
-- 速くするため出力 4 つを同時に計算する（それぞれの足す順番は 1 つずつのときと同じ）
layerFwd :: Bool -> Layer -> Int -> Arr -> Arr
layerFwd lastL (Layer nin nout w b) bsz h = U.create $ do
  out <- UM.unsafeNew (bsz * nout)
  let act s = if lastL then s else tanh s
      ix = U.unsafeIndex
      goN n = when (n < bsz) $ goO n 0 >> goN (n + 1)
      goO n o
        | o + 3 < nout = do
            let hi = n * nin
                r0 = o * nin
                r1 = r0 + nin
                r2 = r1 + nin
                r3 = r2 + nin
                oi = n * nout + o
                sm !a0 !a1 !a2 !a3 i
                  | i >= nin = do
                      UM.unsafeWrite out oi (act a0)
                      UM.unsafeWrite out (oi + 1) (act a1)
                      UM.unsafeWrite out (oi + 2) (act a2)
                      UM.unsafeWrite out (oi + 3) (act a3)
                  | otherwise = let hv = ix h (hi + i)
                                in sm (a0 + ix w (r0 + i) * hv) (a1 + ix w (r1 + i) * hv) (a2 + ix w (r2 + i) * hv) (a3 + ix w (r3 + i) * hv) (i + 1)
            sm (ix b o) (ix b (o + 1)) (ix b (o + 2)) (ix b (o + 3)) 0
            goO n (o + 4)
        | o < nout = do
            let hi = n * nin
                r = o * nin
                sm !s i = if i >= nin then s else sm (s + ix w (r + i) * ix h (hi + i)) (i + 1)
            UM.unsafeWrite out (n * nout + o) (act (sm (ix b o) 0))
            goO n (o + 1)
        | otherwise = pure ()
  goN 0
  pure out

-- 前向き：各層の出力を順に（acts !! 0 = 入力、最後が答え）。逆伝播で使う
netRun :: Net -> Arr -> Int -> [Arr]
netRun (Net ls) x bsz = go x ls
  where nl = length ls
        go h [] = [h]
        go h (l : rest) = let o = layerFwd (length rest == 0) l bsz h in o `seq` (h : go o rest)
        _ = nl

netOut :: Net -> Arr -> Int -> Arr              -- 答えだけ（B 行）
netOut net x bsz = lastOr U.empty (netRun net x bsz)

zeroGrads :: Net -> Grads
zeroGrads (Net ls) = [ (U.replicate (U.length (lW l)) 0, U.replicate (U.length (lB l)) 0) | l <- ls ]

-- ★ 逆伝播：gOut = ∂損失/∂出力（B 行）を受け取り、層を逆にたどって ∂損失/∂W, ∂損失/∂b を grads に足す。
--   grads が Nothing なら重みの勾配は作らない。戻り値 = (足した grads, ∂損失/∂入力)
--   足す順番は p5.js 版と同じ（例の番号 n の順、出力 o の順。勾配が 0 の所はとばす）
netBack :: Net -> [Arr] -> Int -> Arr -> Maybe Grads -> (Maybe Grads, Arr)
netBack (Net ls) acts bsz gOut mg = go (reverse (zip3 [0 :: Int ..] ls acts)) gOut []
  where
    gsV = fmap V.fromList mg
    go [] g done = (fmap (const done) mg, g)
    go ((k, Layer nin nout w _, h) : rest) g done =
      let gin = backIn (k > 0) nin nout bsz w h g
          done' = case gsV of
            Nothing -> done
            Just gv -> let (gw0, gb0) = gv V.! k
                           gw = backW nin nout bsz h g gw0
                           gb = U.generate nout $ \o ->
                                  let sm !s n = if n >= bsz then s else
                                                  let gv' = U.unsafeIndex g (n * nout + o) in sm (if gv' == 0 then s else s + gv') (n + 1)
                                  in sm (U.unsafeIndex gb0 o) 0
                       in gw `seq` gb `seq` ((gw, gb) : done)
      in (if k > 0 then gin `seq` () else ()) `seq` go rest gin done'   -- 入力についての勾配は使うときだけ計算する

-- ∂損失/∂入力：gin[n, i] = Σ_o g[n, o] · W[o, i]（o の順に足す）。隠れ層なら tanh の微分 1 − tanh² を掛ける
backIn :: Bool -> Int -> Int -> Int -> Arr -> Arr -> Arr -> Arr
backIn hidden nin nout bsz w h g = U.create $ do
  out <- UM.unsafeNew (bsz * nin)
  let ix = U.unsafeIndex
      fin j v = if hidden then let hj = ix h j in v * (1 - hj * hj) else v
      goN n = when (n < bsz) $ goI n 0 >> goN (n + 1)
      goI n i
        | i + 3 < nin = do
            let oi = n * nout
                j = n * nin + i
                sm !a0 !a1 !a2 !a3 o
                  | o >= nout = do
                      UM.unsafeWrite out j (fin j a0)
                      UM.unsafeWrite out (j + 1) (fin (j + 1) a1)
                      UM.unsafeWrite out (j + 2) (fin (j + 2) a2)
                      UM.unsafeWrite out (j + 3) (fin (j + 3) a3)
                  | otherwise = let gv = ix g (oi + o)
                                    r = o * nin + i
                                in if gv == 0 then sm a0 a1 a2 a3 (o + 1)
                                   else sm (a0 + gv * ix w r) (a1 + gv * ix w (r + 1)) (a2 + gv * ix w (r + 2)) (a3 + gv * ix w (r + 3)) (o + 1)
            sm 0 0 0 0 0
            goI n (i + 4)
        | i < nin = do
            let oi = n * nout
                j = n * nin + i
                sm !s o = if o >= nout then s else let gv = ix g (oi + o) in sm (if gv == 0 then s else s + gv * ix w (o * nin + i)) (o + 1)
            UM.unsafeWrite out j (fin j (sm 0 0))
            goI n (i + 1)
        | otherwise = pure ()
  goN 0
  pure out

-- ∂損失/∂W：gW[o, i] = もとの値 + Σ_n g[n, o] · h[n, i]（n の順に足す）
backW :: Int -> Int -> Int -> Arr -> Arr -> Arr -> Arr
backW nin nout bsz h g gw0 = U.create $ do
  out <- UM.unsafeNew (nout * nin)
  let ix = U.unsafeIndex
      goO o = when (o < nout) $ goI o 0 >> goO (o + 1)
      goI o i
        | i + 3 < nin = do
            let j = o * nin + i
                sm !a0 !a1 !a2 !a3 n
                  | n >= bsz = do
                      UM.unsafeWrite out j a0
                      UM.unsafeWrite out (j + 1) a1
                      UM.unsafeWrite out (j + 2) a2
                      UM.unsafeWrite out (j + 3) a3
                  | otherwise = let gv = ix g (n * nout + o)
                                    hi = n * nin + i
                                in if gv == 0 then sm a0 a1 a2 a3 (n + 1)
                                   else sm (a0 + gv * ix h hi) (a1 + gv * ix h (hi + 1)) (a2 + gv * ix h (hi + 2)) (a3 + gv * ix h (hi + 3)) (n + 1)
            sm (ix gw0 j) (ix gw0 (j + 1)) (ix gw0 (j + 2)) (ix gw0 (j + 3)) 0
            goI o (i + 4)
        | i < nin = do
            let j = o * nin + i
                sm !s n = if n >= bsz then s else let gv = ix g (n * nout + o) in sm (if gv == 0 then s else s + gv * ix h (n * nin + i)) (n + 1)
            UM.unsafeWrite out j (sm (ix gw0 j) 0)
            goI o (i + 1)
        | otherwise = pure ()
  goO 0
  pure out

-- grads に足すとき（Nothing を渡さない版）
netBackG :: Net -> [Arr] -> Int -> Arr -> Grads -> (Grads, Arr)
netBackG net acts bsz g gs = let (m, gx) = netBack net acts bsz g (Just gs) in (maybe gs id m, gx)

makeAdam :: Net -> Adam
makeAdam net = Adam 0 (zeroGrads net) (zeroGrads net)

-- Adam：勾配の平均 m と 2 乗の平均 v で 1 歩ずつ大きさをそろえる
adamStep :: Net -> Adam -> Grads -> Double -> (Net, Adam)
adamStep (Net ls) (Adam t0 ms vs) grads lr =
  let t = t0 + 1
      b1 = 0.9
      b2 = 0.999
      c1 = 1 - b1 ** i2d t
      c2 = 1 - b2 ** i2d t
      upd p g m v = runST $ do
        let n = U.length p
        p' <- UM.unsafeNew n
        m' <- UM.unsafeNew n
        v' <- UM.unsafeNew n
        forM_ [0 .. n - 1] $ \j -> do
          let gj = clampv (U.unsafeIndex g j) (-1e3) 1e3
              mj = b1 * U.unsafeIndex m j + (1 - b1) * gj
              vj = b2 * U.unsafeIndex v j + (1 - b2) * gj * gj
          UM.unsafeWrite m' j mj
          UM.unsafeWrite v' j vj
          UM.unsafeWrite p' j (U.unsafeIndex p j - (lr * (mj / c1)) / (sqrt (vj / c2) + 1e-8))
        (,,) <$> U.unsafeFreeze p' <*> U.unsafeFreeze m' <*> U.unsafeFreeze v'
      one l (gw, gb) (mw, mb) (vw, vb) =
        let (w', mw', vw') = upd (lW l) gw mw vw
            (b', mb', vb') = upd (lB l) gb mb vb
        in (l { lW = w', lB = b' }, (mw', mb'), (vw', vb'))
      rs = zipWith4' one ls grads ms vs
      ls' = [ a | (a, _, _) <- rs ]
      ms' = [ b | (_, b, _) <- rs ]
      vs' = [ c | (_, _, c) <- rs ]
      net' = forceNet (Net ls')
  in foldr (\(a, b) acc -> a `seq` b `seq` acc) () (ms' ++ vs') `seq` (net', Adam t ms' vs')
  where zipWith4' f (a : as) (b : bs) (c : cs) (d : ds) = f a b c d : zipWith4' f as bs cs ds
        zipWith4' _ _ _ _ _ = []

-- ★ 回帰の損失：0.5 × Σ(出力 − 正解)² の平均（B 行）。勾配を grads に足して (損失, grads) を返す
mseStep :: Net -> Arr -> Arr -> Int -> Grads -> (Double, Grads)
mseStep net x y bsz gs =
  let acts = netRun net x bsz
      out = lastOr U.empty acts
      bd = i2d bsz
      e j = U.unsafeIndex out j - U.unsafeIndex y j
      loss = U.foldl' (\s j -> let ej = e j in s + 0.5 * ej * ej) 0 (U.enumFromN 0 (U.length out))
      g = U.generate (U.length out) (\j -> e j / bd)
      (gs', _) = netBackG net acts bsz g gs
  in (loss / bd, gs')

mseLoss :: Net -> Arr -> Arr -> Int -> Double
mseLoss net x y bsz =
  let out = netOut net x bsz
      s = U.ifoldl' (\a j o -> let e = o - U.unsafeIndex y j in a + 0.5 * (e * e)) 0 out
  in s / i2d bsz

-- 1 つの重みを書きかえたネット（勾配チェック用）。isB = バイアスなら True
setParam :: Net -> Int -> Bool -> Int -> Double -> Net
setParam (Net ls) k isB j v = Net [ if i /= k then l else if isB then l { lB = lB l U.// [(j, v)] } else l { lW = lW l U.// [(j, v)] } | (i, l) <- zip [0 ..] ls ]

-- ★ 勾配チェック：手で書いた勾配と、重みを ±h だけ動かした差分 (L(θ+h) − L(θ−h)) / 2h をくらべる（相対誤差の最大）
--   lossOf = 書きかえたネットでの損失。調べる重みは乱数で count 個ずつ選ぶ
gradCheck :: Net -> (Net -> Double) -> Grads -> Int -> R Double
gradCheck net@(Net ls) lossOf grads count = foldlR one 0 [ (k, isB) | k <- [0 .. length ls - 1], isB <- [False, True] ]
  where
    h = 1e-5
    one worst (k, isB) = do
      let l = at' ls k (Layer 0 0 U.empty U.empty)
          p = if isB then lB l else lW l
          (gw, gb) = at' grads k (U.empty, U.empty)
          g = if isB then gb else gw
          n = U.length p
      foldlR (\wst _ -> do
                u <- rnd
                let j = floorI (u * i2d n)
                    old = p U.! j
                    lp = lossOf (setParam net k isB j (old + h))
                    lm = lossOf (setParam net k isB j (old - h))
                    num = (lp - lm) / (2 * h)
                    err = abs (num - g U.! j) / maxN 1e-6 (abs num + abs (g U.! j))
                pure (maxN wst err)) worst [1 .. min count n]

-- ---- 時刻の埋め込み：t（0〜1）を sin と cos の特徴にして入力に足す（ネットが「いまどの段か」を知るため）
tembF :: [Double]
tembF = [1, 2, 4, 8]                          -- ★ 周波数（× π）

tembN :: Int
tembN = 1 + 2 * length tembF                  -- 特徴の数（t そのもの + sin・cos）

tEmb :: Double -> [Double]                    -- [t, sin(πt), cos(πt), sin(2πt), …]
tEmb t = t : concat [ [sin (f * pi * t), cos (f * pi * t)] | f <- tembF ]

-- 入力の行を組み立てる：[x（dim 個）, 時刻の特徴, 条件（cdim 個）]。tOf n = 行 n の時刻、cs = 条件（B × cdim、なければ空）
buildIn :: Arr -> Int -> Int -> (Int -> Double) -> Arr -> Int -> Arr
buildIn xs bsz dim tOf cs cdim =
  let w = dim + tembN + cdim
      rows = V.generate bsz (\n -> U.fromListN tembN (tEmb (tOf n)))
  in U.generate (bsz * w) $ \k ->
       let (n, c) = k `quotRem` w
       in if c < dim then xs U.! (n * dim + c)
          else if c < dim + tembN then (rows V.! n) U.! (c - dim)
          else cs U.! (n * cdim + c - dim - tembN)

-- ---- ノイズのスケジュール：x_t = √alpha_bar_t · x_0 + √(1 − alpha_bar_t) · eps
data Sched = Sched { schT :: !Int, schBeta, schAbar :: !Arr }

makeSched :: Int -> Double -> Double -> Sched  -- ★ β を b0 から b1 まで直線で増やす。alpha_bar_t = Π (1 − β_s)
makeSched nT b0 b1 =
  let betas = 0 : [ b0 + ((b1 - b0) * i2d (t - 1)) / i2d (max 1 (nT - 1)) | t <- [1 .. nT] ]
      abars = scanl (\a bt -> a * (1 - bt)) 1 (drop 1 betas)
  in Sched nT (U.fromList betas) (U.fromList abars)

beta, abar :: Sched -> Int -> Double
beta s t = schBeta s U.! t
abar s t = schAbar s U.! t

-- ★ 逆向きの 1 段（確率的）：x_{t−1} = (x_t − β_t/√(1 − alpha_bar_t) · eps_hat)/√(1 − β_t) + σ_t z
ddpmStep :: Sched -> Int -> Arr -> Arr -> R Arr
ddpmStep sch t x eh = do
  let bt = beta sch t
      a = 1 / sqrt (1 - bt)
      c = bt / sqrt (1 - abar sch t)
      sg = if t > 1 then sqrt ((bt * (1 - abar sch (t - 1))) / (1 - abar sch t)) else 0
  zs <- if sg > 0 then replicateR (U.length x) randn else pure []
  let zv = U.fromList zs
  pure (U.imap (\j xj -> clampv (a * (xj - c * (eh U.! j)) + (if sg > 0 then sg * (zv U.! j) else 0)) (-8) 8) x)

-- ★ DDIM の 1 段（決定的）：x_0 を予想 → 前の段 tp の位置へ。tp = 0 なら x_0 そのもの
ddimStep :: Sched -> Int -> Int -> Arr -> Arr -> Arr
ddimStep sch t tp x eh =
  let at = abar sch t
      ap = abar sch tp
  in U.imap (\j xj -> let e = eh U.! j
                          x0 = clampv ((xj - sqrt (1 - at) * e) / sqrt at) (-8) 8
                      in sqrt ap * x0 + sqrt (1 - ap) * e) x

ddimTimes :: Int -> Int -> [Int]              -- k 段の DDIM で通る段（nT → 0）
ddimTimes nT k = [ jsRound (i2d (nT * (k - i)) / i2d k) | i <- [0 .. k] ]

-- ---- 拡散モデル（DDPM）：ネットは x_t と段 t から、足されたノイズ eps を当てる
-- 学習の 1 歩の結果：(損失, ネット, Adam)
data Trained = Trained { trLoss :: !Double, trNet :: !Net, trOpt :: !Adam }

-- ★ 学習の 1 歩：データから bs 個、段 t、ノイズ eps を引き、x_t から eps を当てる二乗誤差。condOf i = データ i の条件（cdim = 0 ならなし）
diffTrainStep :: Net -> Adam -> Sched -> Arr -> Int -> Int -> Double -> (Int -> R [Double]) -> Int -> R Trained
diffTrainStep net opt sch xs dim bs lr condOf cdim = do
  let n = U.length xs `div` dim
  rows <- replicateR bs $ do
    u1 <- rnd
    u2 <- rnd
    let i = floorI (u1 * i2d n)
        t = 1 + floorI (u2 * i2d (schT sch))
        a = sqrt (abar sch t)
        s = sqrt (1 - abar sch t)
    es <- replicateR dim randn
    let xv = [ a * (xs U.! (i * dim + d)) + s * e | (d, e) <- zip [0 ..] es ]
    c <- if cdim > 0 then condOf i else pure []
    pure (xv, es, i2d t / i2d (schT sch), c)
  let x = U.fromList (concat [ a | (a, _, _, _) <- rows ])
      eps = U.fromList (concat [ b | (_, b, _, _) <- rows ])
      ts = U.fromList [ c | (_, _, c, _) <- rows ]
      cs = U.fromList (concat [ d | (_, _, _, d) <- rows ])
      (loss, gs) = mseStep net (buildIn x bs dim (ts U.!) cs cdim) eps bs (zeroGrads net)
      (net', opt') = adamStep net opt gs lr
  pure (Trained loss net' opt')

noCond :: Int -> R [Double]
noCond _ = pure []

predEps :: Net -> Arr -> Int -> Int -> Int -> Int -> Arr -> Int -> Arr   -- ネットの eps_hat（B 行）
predEps net x bsz dim t nT cs cdim = netOut net (buildIn x bsz dim (const (i2d t / i2d nT)) cs cdim) bsz

-- ---- 2 次元の点の形（データ）。どれも種つきの乱数で作る。n 点を [x0, y0, x1, y1, …] に
makeShape :: Int -> Int -> R Arr
makeShape kind n = U.fromList . concat <$> replicateR n one
  where
    one
      | kind == 0 = do                        -- 三日月 2 つ
          u0 <- rnd
          tp <- rnd
          let u = u0 * pi
              top = tp < 0.5
              x = if top then cos u - 0.5 else 0.5 - cos u
              y = if top then sin u - 0.25 else 0.25 - sin u
          zx <- randn
          zy <- randn
          pure [x * 1.1 + 0.06 * zx, y * 1.1 + 0.06 * zy]
      | kind == 1 = do                        -- 輪の上の 8 つの山
          u <- rnd
          let k = floorI (u * 8)
              a = (i2d k * pi) / 4
          zx <- randn
          zy <- randn
          pure [1.4 * cos a + 0.1 * zx, 1.4 * sin a + 0.1 * zy]
      | otherwise = do                        -- うずまき
          u <- rnd
          let r = 0.25 + 1.35 * u
              a = 4.2 * pi * u
          zx <- randn
          zy <- randn
          pure [r * cos a + 0.05 * zx, r * sin a + 0.05 * zy]

shapeNames :: [String]
shapeNames = ["two moons", "8 bumps on a ring", "spiral"]

-- ---- 分布どうしのずれ
-- 1 次元のワッサースタイン距離（並べた値を分位点ごとにくらべる。長さがちがってもよい）
w1Sorted :: [Double] -> [Double] -> Double
w1Sorted a b
  | null a || null b = 0
  | otherwise =
      let av = U.fromList (sortBy compare a)
          bv = U.fromList (sortBy compare b)
          m = 200 :: Int
          na = U.length av
          nb = U.length bv
          term k = let u = (i2d k + 0.5) / i2d m
                   in abs (av U.! min (na - 1) (floorI (u * i2d na)) - bv U.! min (nb - 1) (floorI (u * i2d nb)))
      in foldl' (\s k -> s + term k) 0 [0 .. m - 1] / i2d m

-- ★ スライス・ワッサースタイン：決まった nd 本の向きに影を落として 1 次元の距離を平均
swd :: Arr -> Arr -> Double
swd = swdN 12

swdN :: Int -> Arr -> Arr -> Double
swdN nd p q = foldl' (\s k -> let a = (i2d k * pi) / i2d nd
                                  c = cos a
                                  sn = sin a
                                  proj v = [ c * (v U.! (2 * i)) + sn * (v U.! (2 * i + 1)) | i <- [0 .. U.length v `div` 2 - 1] ]
                              in s + w1Sorted (proj p) (proj q)) 0 [0 .. nd - 1] / i2d nd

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


log10s :: Double -> Double
log10s v = logBase 10 (maxN 1e-9 v)

-- 矢印（線の色で先も塗る。長さ 0 なら描かない）
arrowTo :: Float -> Color -> (Float, Float) -> (Float, Float) -> Float -> Picture
arrowTo sw c (x1, y1) (x2, y2) hs0 =
  let l = hyp (x2 - x1) (y2 - y1)
      ux = (x2 - x1) / l
      uy = (y2 - y1) / l
      hs = min hs0 (l * 0.6)
  in if not (l >= 1e-6) then Blank else
     Color c (Pictures [ lineW sw (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
                       , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ])

-- 点の集まり [x0, y0, …] を画面に（y は上向き。r > 0 なら −r〜r の外は描かない）
dots :: Arr -> RGB -> Float -> Float -> VW -> Double -> Picture
dots pts c a d vw r = Color (colA a c) (Pictures [ circleAt (vX vw x) (vY vw y) d
                                                 | i <- [0 .. U.length pts `div` 2 - 1]
                                                 , let x = pts U.! (2 * i)
                                                       y = pts U.! (2 * i + 1)
                                                 , not (r > 0 && (abs x > r || abs y > r)), isFin x, isFin y ])

-- 正方形の窓（−r〜r）の枠と見出し
frameBox :: VW -> Double -> String -> Picture
frameBox vw r lab = Pictures [ Color (col linec) (frameTL 1 (vX vw (negate r)) (vY vw r) (2 * f2 r * vs vw) (2 * f2 r * vs vw))
                             , if null lab then Blank else note lab (vX vw (negate r)) (vY vw r - 8) ink 14 ]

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

-- 紙の地（にじみの点 260 個。乱数の列は使わない）
paper :: Env -> Picture
paper env = Pictures [ Color (colA 5 indigo) (circleAt (f2 hx * envW env) (f2 hy * envH env) (20 + 90 * f2 hr)) | k <- [0 .. 259 :: Int]
                     , let kd = i2d k
                           hx = fract1 (abs (sin (kd * 12.9898) * 43758.5453))
                           hy = fract1 (abs (sin (kd * 78.233) * 12345.678))
                           hr = fract1 (abs (sin (kd * 3.7))) ]
  where fract1 v = v - i2d (floorI v)

-- 数の世界 → 画面：VW 原点の画面の位置 (vox, voy) と 1 あたりの画素数 vs。y は上向き
data VW = VW { vox, voy, vs :: !Float }

vX :: VW -> Double -> Float
vX vw x = vox vw + f2 x * vs vw

vY :: VW -> Double -> Float
vY vw y = voy vw - f2 y * vs vw

vP :: VW -> (Double, Double) -> (Float, Float)
vP vw (x, y) = (vX vw x, vY vw y)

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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col okc else col badc)
