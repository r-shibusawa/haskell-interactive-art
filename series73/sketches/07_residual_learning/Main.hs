-- ============================================
-- 73-07 残差を学ぶ ─ シミュレータの予測と「現実」の差（残差）だけを小さなニューラルネットで学び、シミュレータに足す
--   ロボットの関節（モータつきの振り子）。シミュレータは理想の振り子。「現実」には摩擦と、関節の引っかかり（角度で変わる力）がある
--   「物理 + 残差」と「全部をネットで学ぶ」を、同じデータ・同じ大きさのネットでくらべる。データが少ないときほど物理を使う方が強い
--   「現実」= 隠れた力を足した別のシミュレーション（本物の関節ではない）
-- 操作：↑↓ データの数 / スペース 学習をやり直す / T 別のテスト / R 別のデータ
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

jtDt, grav, len :: Double
jtDt = 0.01                                   -- ★ 時間刻み [秒]
grav = 9.8
len = 0.5                                     -- ★ 振り子の長さ [m]（質量 1 kg、慣性 = L²）

dataSizes :: [Int]
dataSizes = [20, 50, 200, 1000]               -- ★ えらべるデータの数

type Set = (V.Vector (U.Vector Double), V.Vector (U.Vector Double), V.Vector (U.Vector Double))   -- 入力、残差、全部

data World = World
  { wDataIdx  :: !Int
  , wTrain    :: Set
  , wTestSet  :: Set
  , wNetRes   :: Net
  , wNetFull  :: Net
  , wLoss     :: ([Double], [Double])         -- テストの誤差の記録（新しい順）
  , wTestSeed :: !Int
  , wDataSeed :: !Int
  , wRoll     :: [[Double]]
  , wSteps    :: !Int
  , wFrame    :: !Int
  , wRng      :: !Rng
  , wTest     :: [(String, Bool)] }

world0 :: World
world0 = let w = restartTraining (makeData (World 1 emptySet emptySet (Net [] 0) (Net [] 0) ([], []) 1 73 [] 0 0 (rngOf 1) []))
         in makeRollout w
  where emptySet = (V.empty, V.empty, V.empty)

main :: IO ()
main = runSketch (sketch "73-07 Residual learning" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \_ _ w -> pure (step w)
  , skDraw  = draw
  , skEvent = event }

simAcc :: Double -> Double -> Double -> Double  -- ★ シミュレータの角加速度（理想の振り子 + 弱いダンパ）
simAcc th om u = negate (grav / len) * sin th - 0.1 * om + u / (len * len)

hiddenAcc :: Double -> Double -> Double       -- ★ 「現実」だけにある力（摩擦・引っかかり）。学ぶ側は知らない
hiddenAcc th om = -1.2 * tanh (4 * om) - 1.5 * sin (3 * th + 0.5)

realAcc :: Double -> Double -> Double -> Double
realAcc th om u = simAcc th om u + hiddenAcc th om

feat :: Double -> Double -> Double -> U.Vector Double   -- ネットの入力
feat th om u = U.fromList [sin th, cos th, om / 5, u / 3]

-- 「現実」から n 組のデータ：状態と力 → 角加速度（残差は /5、全部は /40 にして学ぶ）
sampleSet :: Int -> R Set
sampleSet n = do
  rows <- replicateR n $ do
    th <- rndRange (negate pi) pi
    om <- rndRange (-5) 5
    u <- rndRange (-3) 3
    r <- randn
    let aReal = realAcc th om u + 0.05 * r                  -- 少しだけ測定ノイズ
    pure (feat th om u, U.singleton ((aReal - simAcc th om u) / 5), U.singleton (aReal / 40))
  pure (V.fromList [ a | (a, _, _) <- rows ], V.fromList [ b | (_, b, _) <- rows ], V.fromList [ c | (_, _, c) <- rows ])

makeData :: World -> World
makeData w = let ((tr, te), g) = runWith (rngOf (wDataSeed w)) ((,) <$> sampleSet (at' dataSizes (wDataIdx w) 50) <*> sampleSet 300)
             in w { wTrain = tr, wTestSet = te, wRng = g }

restartTraining :: World -> World
restartTraining w = let ((a, b), g) = runWith (rngOf (wDataSeed w + 1)) ((,) <$> mlpNew [4, 24, 24, 1] 1 <*> mlpNew [4, 24, 24, 1] 1)
                    in w { wNetRes = a, wNetFull = b, wLoss = ([], []), wSteps = 0, wRng = g }

-- ★ 1 コマに k 回ずつ（ミニバッチ 16）。2 つのネットを同じ順番で
trainSome :: Int -> World -> World
trainSome k w0 = foldl' one w0 [1 .. k]
  where
    one w _ =
      let (xs, ysR, ysF) = wTrain w
          (idx, g) = runWith (wRng w) (replicateR 16 ((\u -> floorI (u * i2d (V.length xs))) <$> rnd))
          nr = mlpTrain (wNetRes w) xs ysR idx 0.003
          nf = mlpTrain (wNetFull w) xs ysF idx 0.003
      in nr `seq` nf `seq` w { wNetRes = nr, wNetFull = nf, wSteps = wSteps w + 1, wRng = g }   -- 毎コマ計算しきる

-- 0 = シミュレータだけ、1 = シミュレータ + 残差、2 = 全部ネット、3 = 「現実」
predAcc :: Net -> Net -> Int -> Double -> Double -> Double -> Double
predAcc netRes netFull which th om u
  | which == 3 = realAcc th om u
  | which == 0 = simAcc th om u
  | otherwise = let o = let v = mlpOut (if which == 1 then netRes else netFull) (feat th om u) in if U.null v then 0 else v U.! 0
                in if which == 1 then simAcc th om u + 5 * o else 40 * o

-- テスト：同じ力の列で n ステップ先まで予測（予測を次の入力に使う）。p5.js 版と同じく、乱数の列を種 testSeed·31 から始め直す
rollout :: World -> Int -> Int -> ([Double], Rng)
rollout w which n =
  let ((th0, ph), g) = runWith (rngOf (wTestSeed w * 31)) ((,) <$> rndRange (-1) 1 <*> rndRange 0 6)
      go k th om acc
        | k >= n = reverse acc
        | otherwise = let u = 2.2 * sin (2.3 * i2d k * jtDt + ph)
                          om' = clampv (om + jtDt * predAcc (wNetRes w) (wNetFull w) which th om u) (-40) 40
                      in go (k + 1) (th + jtDt * om') om' (th : acc)
  in (go 0 th0 0 [], g)

makeRollout :: World -> World
makeRollout w = let rs = [ rollout w k 300 | k <- [0 .. 3] ]
                in w { wRoll = map fst rs, wRng = maybe (wRng w) snd (lastMaybe rs) }
  where lastMaybe xs = if null xs then Nothing else Just (last xs)

rmse :: [Double] -> [Double] -> Double
rmse a b = sqrt (foldl' (+) 0 (zipWith (\x y -> (x - y) * (x - y)) a b) / i2d (length a))

step :: World -> World
step w0 =
  let w = w0 { wFrame = wFrame w0 + 1 }
  in if wSteps w < 4000
       then let w1 = trainSome 12 w
                (_, ter, tef) = wTestSet w1
                (tx, _, _) = wTestSet w1
            in if wFrame w1 `mod` 6 == 0
                 then makeRollout w1 { wLoss = (mlpLoss (wNetRes w1) (V.toList tx) (V.toList ter) * 25 : fst (wLoss w1), mlpLoss (wNetFull w1) (V.toList tx) (V.toList tef) * 1600 : snd (wLoss w1)) }
                 else w1
       else w

draw :: Env -> World -> Picture
draw env w = view env
  [ blueprint env
  , hudTitle env "Residual learning: learn only the sim-to-\"reality\" difference and add it"
      "Up/Down amount of data   Space restart training   T another test   R other data"
  , plotAxes g "step (predict 3 s ahead)" "angle th [rad]" [0, 100, 200, 300] [-3, 0, 3]
  , drawCurve g (at' rolls 3 []) coral 4
  , drawCurve g (at' rolls 0 []) dimc 1.5
  , drawCurve g (at' rolls 2 []) lilac 1.5
  , drawCurve g (at' rolls 1 []) yel 2
  , legend (gx g + 10) (gy g + gh g + 50) (zip cols names)
  , Pictures [ note ("error (RMS) " ++ fmtN (rmse (at' rolls i []) (at' rolls 3 [])) 3 ++ " rad") (gx g + 230) (gy g + gh g + 54 + i2f i * 20) (at' cols i dimc) 14
             | i <- [0 .. 2], not (null rolls) ]
  , note "Same forces, 300 steps ahead;" (gx g + 460) (gy g + gh g + 54) dimc 14
  , note "each prediction is the next input" (gx g + 460) (gy g + gh g + 74) dimc 14
  -- ---- 学習の様子
  , plotAxes g2 "training (x 72 minibatches)" "test error [(rad/s^2)^2] (log10)" [0, gx1 g2] [-3, -1, 1]
  , drawCurve g2 (map (logBase 10 . max 1e-6) (reverse (fst (wLoss w)))) yel 2
  , drawCurve g2 (map (logBase 10 . max 1e-6) (reverse (snd (wLoss w)))) lilac 2
  -- ---- 右のパネル
  , panelBox rx 110 370 330
  , note ("Data: " ++ show (V.length xs) ++ " pairs (Up/Down)") (rx + 16) 138 ink 16
  , note ("Training " ++ show (wSteps w) ++ " steps" ++ (if wSteps w >= 4000 then " (done)" else " (training)")) (rx + 16) 164 dimc 14
  , note "Residual net: inputs -> residual" (rx + 16) 196 yel 14
  , note "Full net: inputs -> acceleration" (rx + 16) 218 lilac 14
  , note "Both 4 -> 24 -> 24 -> 1 (tanh), Adam" (rx + 16) 240 dimc 14
  , note "The residual is small and simple:" (rx + 16) 274 dimc 14
  , note "easy to learn from little data" (rx + 16) 294 dimc 14
  , note "The full net must learn gravity and" (rx + 16) 324 dimc 14
  , note "inertia from the data alone" (rx + 16) 344 dimc 14
  , note "\"Reality\" = sim + friction + snag" (rx + 16) 384 dimc 14
  , note "Compare the errors with 20 pairs" (rx + 16) 414 mint 14
  , drawSelfTest env (wTest w) ]
  where
    rolls = wRoll w
    cols = [dimc, yel, lilac, coral]
    names = ["Simulator only", "Simulator + residual net", "Net learns everything", "\"Reality\""]
    g = G 70 120 (envW env - 520) 300 0 300 (-3.5) 3.5
    g2 = G 70 (gy g + gh g + 150) (min 520 (envW env - 540)) 130 0 (max 10 (i2d (length (fst (wLoss w))))) (-3) 2
    rx = envW env - 400
    (xs, _, _) = wTrain w

event :: Env -> Event -> World -> IO World
event _ ev w = pure $ case ev of
  EventKey (SpecialKey KeyUp) Down _ _ -> restartTraining (makeData w { wDataIdx = min (length dataSizes - 1) (wDataIdx w + 1) })
  EventKey (SpecialKey KeyDown) Down _ _ -> restartTraining (makeData w { wDataIdx = max 0 (wDataIdx w - 1) })
  EventKey (SpecialKey KeySpace) Down _ _ -> restartTraining w
  EventKey (Char c) Down _ _
    | c `elem` "tT" -> makeRollout w { wTestSeed = wTestSeed w + 1 }
    | c `elem` "rR" -> restartTraining (makeData w { wDataSeed = wDataSeed w + 1 })
  _ -> w

-- ---------- やってみよう ----------
-- 1. データ 20 組と 1000 組で、黄（残差）と紫（全部ネット）のずれをくらべよう
-- 2. hiddenAcc を 0 にすると（シミュレータが完ぺき）、残差ネットは何を学ぶ？
-- 3. hiddenAcc の摩擦を 3 倍にすると、「シミュレータだけ」のずれはどうなる？
-- 4. 予測を次の入力に使うと、小さなずれが積み重なる。何ステップ目からずれ始める？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("手で書いた逆伝播の勾配 = 中心差分（相対誤差 < 1e-4）", mlpGradCheck net7 x7 y7 < 1e-4)
  , ("300 回学習すると、訓練データの誤差が下がる", mlpLoss n2' sxL srL < 0.5 * l0)
  , ("残差 =「現実」− シミュレータ = 隠れた力（誤差 1e-12 以内）", okSame)
  , ("残差ネットの出力が 0 なら、予測はシミュレータと同じ", abs (predAcc z z 1 0.7 (-1.2) 0.5 - simAcc 0.7 (-1.2) 0.5) == 0)
  , ("ネットの形：入力 4 → 24 → 24 → 1、同じ入力なら同じ出力", length o1 == 4 && U.length (at' o1 1 U.empty) == 24 && U.length (at' o1 3 U.empty) == 1 && lastOr U.empty o1 == lastOr U.empty o2) ]
  where
    (net7, x7, y7) = withSeed 7 $ do
      net <- mlpNew [4, 6, 5, 1] 1
      rows <- replicateR 8 $ do
        a <- rnd; b <- rnd; c <- rnd; d <- rnd; e <- rnd
        pure (U.fromList [a, b - 0.5, c, negate d], U.singleton (e - 0.5))
      pure (net, map fst rows, map snd rows)
    (sx, sr, n2, n2', okSame, z) = withSeed 8 $ do
      (sxv, srv, _) <- sampleSet 50
      n <- mlpNew [4, 24, 24, 1] 1
      nt <- foldlR (\net _ -> do { idx <- replicateR 16 ((\u -> floorI (u * 50)) <$> rnd); pure (mlpTrain net sxv srv idx 0.003) }) n [1 .. 300 :: Int]
      oks <- replicateR 50 $ do
        th <- (\v -> v * 6 - 3) <$> rnd
        om <- (\v -> v * 10 - 5) <$> rnd
        u <- (\v -> v * 6 - 3) <$> rnd
        pure (near (realAcc th om u - simAcc th om u) (hiddenAcc th om) 1e-12)
      zn <- mlpNew [4, 24, 24, 1] 1
      let zero = zn { netLayers = [ l { lW = U.map (const 0) (lW l), lB = U.map (const 0) (lB l) } | l <- netLayers zn ] }
      pure (sxv, srv, n, nt, and oks, zero)
    sxL = V.toList sx
    srL = V.toList sr
    l0 = mlpLoss n2 sxL srL
    o1 = mlpForward n2' (feat 0.3 1 1)
    o2 = mlpForward n2' (feat 0.3 1 1)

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

-- ---- 小さなニューラルネット（tanh の隠れ層、出力は線形）。勾配は手で書いた逆伝播
-- 層 Layer：重み lW（lNout × lNin、i 行 j 列 = i * lNin + j）、バイアス lB、Adam の移動平均 lMW lVW lMb lVb
data Layer = Layer { lNin, lNout :: !Int, lW, lB, lMW, lVW, lMb, lVb :: !(U.Vector Double) }
data Net = Net { netLayers :: [Layer], netT :: !Int }

mlpNew :: [Int] -> Double -> R Net
mlpNew sizes wscale = do
  ls <- mapM (\(nin, nout) -> do
                let sc = wscale / sqrt (i2d nin)
                ws <- replicateR (nout * nin) (fmap (* sc) randn)
                let z k = U.replicate k 0
                pure (Layer nin nout (U.fromList ws) (z nout) (z (nout * nin)) (z (nout * nin)) (z nout) (z nout))) (zip sizes (drop 1 sizes))
  pure (Net ls 0)

-- 戻り値 acts：acts !! 0 = 入力、acts !! k = k 層目の出力（最後が答え）
mlpForward :: Net -> U.Vector Double -> [U.Vector Double]
mlpForward net x = reverse (go x [x] (zip [0 :: Int ..] (netLayers net)))
  where
    nl = length (netLayers net)
    go _ acc [] = acc
    go h acc ((li, l) : rest) =
      let o = U.generate (lNout l) (\i -> let r = i * lNin l
                                              sm !s j = if j >= lNin l then s else sm (s + (lW l U.! (r + j)) * (h U.! j)) (j + 1)
                                              s0 = sm (lB l U.! i) 0
                                          in if li < nl - 1 then tanh s0 else s0)
      in go o (o : acc) rest

mlpOut :: Net -> U.Vector Double -> U.Vector Double
mlpOut net x = lastOr U.empty (mlpForward net x)

-- 勾配を足しこむ：samples = [(入力, 出力から ∂損失/∂出力 を作る関数)]。層ごとの (gW, gb)
mlpGrads :: Net -> [(U.Vector Double, U.Vector Double -> U.Vector Double)] -> [(U.Vector Double, U.Vector Double)]
mlpGrads net samples = runST $ do
  let ls = V.fromList (netLayers net)
      nl = V.length ls
  gws <- V.mapM (\l -> UM.replicate (lNout l * lNin l) 0) ls
  gbs <- V.mapM (\l -> UM.replicate (lNout l) 0) ls
  forM_ samples $ \(x, dyOf) -> do
    let acts = V.fromList (mlpForward net x)
        back li g = when (li >= 0) $ do
          gin <- UM.replicate (lNin (ls V.! li)) 0
          let l = ls V.! li
              inp = acts V.! li
              nin = lNin l
              gw = gws V.! li
              gb = gbs V.! li
              wv = lW l
              loopI i = when (i < lNout l) $ do
                let gi = g U.! i
                    r = i * nin
                    loopJ j = when (j < nin) $ do
                      UM.unsafeModify gw (+ gi * U.unsafeIndex inp j) (r + j)
                      UM.unsafeModify gin (+ U.unsafeIndex wv (r + j) * gi) j
                      loopJ (j + 1)
                UM.unsafeModify gb (+ gi) i
                loopJ 0
                loopI (i + 1)
          loopI 0
          when (li > 0) $ forM_ [0 .. nin - 1] $ \j -> UM.modify gin (* (1 - (inp U.! j) * (inp U.! j))) j   -- tanh の微分 = 1 − tanh²
          g' <- U.freeze gin
          back (li - 1) g'
    back (nl - 1) (dyOf (acts V.! nl))
  forM [0 .. nl - 1] $ \li -> do
    gw <- U.freeze (gws V.! li)
    gb <- U.freeze (gbs V.! li)
    pure (gw, gb)

-- Adam（勾配は nb 個の平均にする）
adamStep :: Net -> [(U.Vector Double, U.Vector Double)] -> Double -> Double -> Net
adamStep net grads lr nb =
  let t = netT net + 1
      b1 = 0.9
      b2 = 0.999
      c1 = 1 - b1 ** i2d t
      c2 = 1 - b2 ** i2d t
      upd p g m v = let gi k = clampv ((g U.! k) / nb) (-50) 50
                        m' = U.imap (\k mk -> b1 * mk + (1 - b1) * gi k) m
                        v' = U.imap (\k vk -> b2 * vk + (1 - b2) * gi k * gi k) v
                        p' = U.imap (\k pk -> pk - (lr * (m' U.! k) / c1) / (sqrt ((v' U.! k) / c2) + 1e-8)) p
                    in (p', m', v')
      one l (gw, gb) = let (w', mw, vw) = upd (lW l) gw (lMW l) (lVW l)
                           (b', mb, vb) = upd (lB l) gb (lMb l) (lVb l)
                       in l { lW = w', lB = b', lMW = mw, lVW = vw, lMb = mb, lVb = vb }
  in let ls = zipWith one (netLayers net) grads in foldr seq () ls `seq` Net ls t   -- 毎回計算しきる（遅延をためない）

-- 平均二乗誤差 ½ mean (y − ŷ)²
mlpLoss :: Net -> [U.Vector Double] -> [U.Vector Double] -> Double
mlpLoss net xs ys =
  let s = foldl' (\acc (x, y) -> let o = mlpOut net x in U.ifoldl' (\a i oi -> let e = oi - y U.! i in a + 0.5 * (e * e)) acc o) 0 (zip xs ys)
  in if null xs then 0 else s / i2d (length xs)

-- ミニバッチ idx で 1 回学習
mlpTrain :: Net -> V.Vector (U.Vector Double) -> V.Vector (U.Vector Double) -> [Int] -> Double -> Net
mlpTrain net xs ys idx lr =
  let g = mlpGrads net [ (xs V.! k, \o -> U.zipWith (-) o (ys V.! k)) | k <- idx ]
  in adamStep net g lr (i2d (max 1 (length idx)))

-- 逆伝播の勾配 = 中心差分（相対誤差の最大）
mlpGradCheck :: Net -> [U.Vector Double] -> [U.Vector Double] -> Double
mlpGradCheck net xs ys = foldl' maxN 0 (concat [ checkP li isB | (li, _) <- zip [0 ..] (netLayers net), isB <- [False, True] ])
  where
    n = i2d (length xs)
    grads = mlpGrads net [ (x, \o -> U.map (/ n) (U.zipWith (-) o y)) | (x, y) <- zip xs ys ]
    h = 1e-5
    checkP li isB =
      let l = at' (netLayers net) li (Layer 0 0 U.empty U.empty U.empty U.empty U.empty U.empty)
          p = if isB then lB l else lW l
          gv = let (gw, gb) = at' grads li (U.empty, U.empty) in if isB then gb else gw
          withP k v = net { netLayers = modifyAt li (\q -> if isB then q { lB = p U.// [(k, v)] } else q { lW = p U.// [(k, v)] }) (netLayers net) }
          step = max 1 (U.length p `div` 7)
      in [ let keep = p U.! k
               lp = mlpLoss (withP k (keep + h)) xs ys
               lm = mlpLoss (withP k (keep - h)) xs ys
               fd = (lp - lm) / (2 * h)
               g = gv U.! k
           in abs (fd - g) / maxN 1e-6 (abs fd + abs g)
         | k <- takeWhile (< U.length p) (iterate (+ step) 0) ]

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
