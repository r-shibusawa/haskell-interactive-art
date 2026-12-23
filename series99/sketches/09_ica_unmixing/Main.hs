-- ============================================
-- 09 混ざった信号を分ける ─ 1 つの電極には、脳波（α）・まばたき・筋電（あごや首の筋肉）が混ざって届く。
-- 3 つの電極の信号 x = A·s（s が 3 つの源、A が混ざり方）から、A も s も知らずに s を取り出すのが独立成分分析（ICA）。
-- 手がかりは「源どうしは独立で、正規分布（ガウス）らしくない」こと。ここでは FastICA（tanh を使う形）を自分で書く：
-- ① 平均を引く ② 白色化（固有値分解で、分散 1・相関 0 にする）③ 回転 W を「ガウスらしくない向き」へくり返し直す。
-- ガウスらしい源が 2 つ以上あると分けられない（ここではガウスに近いのは α だけ）。取り出した成分の順番・符号・大きさは決まらない
-- 相関をなくすだけの主成分分析（PCA）はシリーズ 60。ICA は白色化のあとの「回転」まで決める
-- スペース 分け直す（別の初期値から）　N 混ざり方を変える　↑↓ くり返しの速さ　R 最初から　信号はすべて合成
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl', sort, sortBy)
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Int (Int32)
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

nLen :: Int                                   -- 記録の長さ（5000 点 = 20 秒、標本化 250 Hz）
nLen = 5000

srcNames, elecNames :: [String]
srcNames = ["EEG (alpha)", "blink", "muscle"]
elecNames = ["Fp1", "T3", "O1"]

srcCol :: Int -> RGB                          -- 源の色
srcCol j = bandCol (j + 2)

mixStart :: Mat                               -- ★ 混ざり方 A（行 = 電極 Fp1・T3・O1、列 = 源）
mixStart = map U.fromList [[0.3, 1.0, 0.3], [0.5, 0.3, 1.0], [1.0, 0.1, 0.3]]

-- ---- 源を作る（単位は µV）：脳波（α）・まばたき・筋電
makeSources :: Int -> [Vec]
makeSources seed = withSeed seed $ do
  z <- noises 1 (500 + nLen)
  let a = U.map (15 *) (U.drop 500 (fst (rhythmRun (bandRhythm 2) (z 0))))   -- α：RMS 15 µV（はじめの 500 点は捨てる）
  t0 <- fmap (1 +) rnd
  blinks <- blinkFrom t0
  (gains, whites) <- muscle False nLen
  let m = U.zipWith (*) (U.concat gains) (fst (bqRun (bqMake HP 20 0.707) (U.concat whites)))
  pure [a, U.accum (+) (U.replicate nLen 0) (concat blinks), m]
  where
    -- まばたき：0.3 秒の山が、ときどき（乱数の順番：大きさ → 次までの間）
    blinkFrom t
      | t >= i2d nLen / fsHz - 0.5 = pure []
      | otherwise = do
          amp <- fmap (100 *) (rndRange 0.8 1.2)
          gap <- rndRange 1.5 4
          rest <- blinkFrom (t + gap)
          let i0 = floorI (t * fsHz + 0.5)
              w = 75
          pure ([ (i0 + k, amp * 0.5 * (1 - cos ((2 * pi * i2d k) / i2d w))) | k <- [0 .. w - 1], i0 + k < nLen ] : rest)
    -- 筋電：20 Hz より上のノイズが、力を入れたときだけ大きくなる（大きさの列と、もとの白色ノイズ）
    muscle on left
      | left <= 0 = pure ([], [])
      | otherwise = do
          sec <- if on then rndRange 0.4 1.2 else rndRange 1 3
          let len = min left (floorI (fsHz * sec + 0.5))
          w <- randnV len
          (gs, ws) <- muscle (not on) (left - len)
          pure (U.replicate len (if on then 20 else 2) : gs, w : ws)

det3 :: Mat -> Double
det3 m = q 0 0 * (q 1 1 * q 2 2 - q 1 2 * q 2 1) - q 0 1 * (q 1 0 * q 2 2 - q 1 2 * q 2 0) + q 0 2 * (q 1 0 * q 2 1 - q 1 1 * q 2 0)
  where q i j = ix (at' m i U.empty) j

randomMix :: Int -> Mat                       -- 種から混ざり方を作る（ほとんど同じ行ができたら作り直す）
randomMix seed = withSeed (1000 + seed) (go (200 :: Int))
  where go k = do
          rows <- timesR 3 (timesR 3 (rndRange 0.1 1))
          let m = [ let v = U.fromList r in U.map (/ vecNorm v) v | r <- rows ]
          if abs (det3 m) > 0.25 || k <= 1 then pure m else go (k - 1)

mixSignals :: Mat -> [Vec] -> [Vec]           -- x = A·s（行列 × 信号の列）
mixSignals am s = [ mixV (U.length (headOr U.empty s)) (zip (U.toList r) s) | r <- am ]

-- ---- FastICA
covOf :: [Vec] -> Mat                         -- 平均を引いた共分散行列（3 × 3）
covOf x = [ U.fromList [ vecDot a b / i2d (U.length a) | b <- c ] | a <- c ]
  where c = [ U.map (subtract (meanV v)) v | v <- x ]

data White = White { hZ :: ![Vec], hV :: !Mat, hEig :: ![(Double, Vec)] }

whiten :: [Vec] -> White                      -- 白色化：z = V·(x − 平均)、V = D^(−1/2)·Eᵀ（E・D は共分散行列の固有ベクトル・固有値）
whiten x = White (forceList (mixSignals vm [ U.map (subtract (meanV v)) v | v <- x ])) vm eg
  where eg = symEig (covOf x)
        vm = [ U.map (/ sqrt (max l 1e-300)) e | (l, e) <- eg ]

symDecor :: Mat -> Mat                        -- 行どうしを直交させる：W ← (W·Wᵀ)^(−1/2)·W
symDecor w = forceList (matMul inv w)
  where eg = symEig (matMul w (matT w))
        inv = [ U.generate 3 (\j -> sum' [ (ix e i * ix e j) / sqrt (max l 1e-300) | (l, e) <- eg ]) | i <- [0 .. 2] ]

icaInit :: Int -> Mat
icaInit seed = symDecor (withSeed (2000 + seed) (timesR 3 (randnV 3)))

-- 1 回のくり返し：w ← E[z·g(wᵀz)] − E[g′(wᵀz)]·w（g = tanh）を 3 行ぶん、そのあと直交させる。向きがどれだけ変わったか（0 なら止まった）も返す
icaIter :: [Vec] -> Mat -> (Mat, Double)
icaIter z w = (nw, maximum (0 : zipWith (\a b -> 1 - abs (vecDot a b)) nw w))
  where
    nw = symDecor (map one w)
    one r = let g = U.map tanh (headOr U.empty (mixSignals [r] z))
                gp = U.foldl' (\s v -> s + (1 - v * v)) 0 g
                n = i2d (U.length g)
            in U.fromList [ (vecDot zj g - gp * wj) / n | (zj, wj) <- zip z (U.toList r) ]

icaRun :: [Vec] -> Int -> Int -> (Mat, Int)   -- 止まるまでくり返す（最大 maxIter 回）
icaRun z seed maxIter = go 0 (icaInit seed)
  where go k w | k >= maxIter = (w, k)
               | otherwise = let (w', ch) = icaIter z w in if ch < 1e-10 then (w', k) else go (k + 1) w'

data Match = Match { mC :: !Mat, mPick :: ![Int], mWorst :: !Double }   -- 相関の表、源ごとにいちばん似ている成分、いちばん低い相関

matchCorr :: [Vec] -> [Vec] -> Match          -- 成分 i と源 j の相関の大きさ
matchCorr y s = Match c pick (minimum (1 : [ cellOf c i j | (j, i) <- zip [0 ..] pick ]))
  where c = forceList [ U.fromList [ abs (corrOf yi sj) | sj <- s ] | yi <- y ]
        pick = forceList (map argMaxV (matT c))

cellOf :: Mat -> Int -> Int -> Double
cellOf m i j = ix (at' m i U.empty) j

distinct :: [Int] -> Bool
distinct ps = sort ps == [0, 1, 2]

kurtOf :: Vec -> Double                       -- 尖度 − 3（正規分布なら 0）
kurtOf a = let { m = meanV a; v = varOf a } in U.sum (U.map (\u -> sq (sq (u - m))) a) / i2d (U.length a) / (v * v) - 3

trueSrc :: [Vec]                              -- このスケッチの 3 つの源
trueSrc = forceList (makeSources 9)

data World = World { wMixSeed, wInit, wEvery :: !Int, wMix :: !Mat, wObs :: ![Vec], wWhite :: !White, wRot :: !Mat, wOut :: ![Vec], wMatch :: !Match, wIter :: !Int, wDone :: !Bool, wHist :: ![Double] }

newProblem :: Int -> Int -> Int -> World      -- 混ぜる → 白色化 → 回転の初期値
newProblem ms ini every = restart (World ms ini every m obs (whiten obs) [] [] (Match [] [] 0) 0 False [])
  where m = if ms == 0 then mixStart else randomMix ms
        obs = forceList (mixSignals m trueSrc)

restart :: World -> World
restart w = refresh w { wRot = icaInit (wInit w), wIter = 0, wDone = False, wHist = [] }

refresh :: World -> World
refresh w = w { wOut = out, wMatch = mt, wHist = mWorst mt `seq` (mWorst mt : wHist w) }
  where out = forceList (mixSignals (wRot w) (hZ (wWhite w)))
        mt = matchCorr out trueSrc

world0 :: World
world0 = newProblem 0 1 12

main :: IO ()
main = runSketch (sketch "99-09 ICA unmixing" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure world0
  , skStep  = \env _ w -> pure (if not (wDone w) && envFrame env `mod` wEvery w == 0 then iterateOnce w else w)
  , skDraw  = draw
  , skEvent = event }

iterateOnce :: World -> World
iterateOnce w = refresh w { wRot = rot', wIter = wIter w + 1, wDone = ch < 1e-9 || wIter w + 1 >= 60 }
  where (rot', ch) = icaIter (hZ (wWhite w)) (wRot w)

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Unmixing signals: independent component analysis (ICA)"
      "Space: again from another start   N: another mixture   up/down: speed   R: restart   all signals are synthetic"
  , note "electrodes (mixed)" (cx 0) 112 inkC
  , note ("ICA components (" ++ show (wIter w) ++ " iterations" ++ (if wDone w then ", done" else "") ++ ")") (cx 1) 112 inkC
  , note "true sources (unknown to ICA)" (cx 2) 112 inkC
  , Pictures (map row [0 .. 2])
  , scaleBar (cx 0 + 4) 400 100 4 1 (cw / 8)
  , note "8 s shown, sizes equalized" (cx 1) 400 dimC
  -- 左下：混ざり方
  , note ("mixing A (electrode = A x source)" ++ (if wMixSeed w > 0 then " #" ++ show (wMixSeed w) else "")) (cx 0) ty inkC
  , Pictures [ note nm (cx 0 + 80 + 80 * i2f j) (ty + 26) (srcCol j) | (j, nm) <- zip [0 ..] ["alpha", "blink", "muscle"] ]
  , Pictures [ Pictures (note nm (cx 0) y dimC : [ note (fmtN (cellOf (wMix w) i j) 2) (cx 0 + 80 + 80 * i2f j) y inkC | j <- [0 .. 2] ]) | (i, nm) <- zip [0 ..] elecNames, let y = ty + 50 + 24 * i2f i ]
  , notes (cx 0) (ty + 140) 20 dimC [ "after whitening only a rotation is left", "correlation 0 (PCA) is still mixed", "tanh turns it to the least Gaussian way" ]
  -- まん中下：成分と源の相関
  , note "|correlation|: 1 = same waveform" (cx 1) ty inkC
  , Pictures [ sayC nm (mx0 + cs * (i2f j + 0.5)) (my0 - 6) 14 (col (srcCol j)) | (j, nm) <- zip [0 ..] ["alpha", "blink", "musc"] ]
  , Pictures [ Pictures (note ("comp " ++ show (i + 1)) (cx 1) (my0 + cs * (i2f i + 0.5) + 5) dimC : map (cell i) [0 .. 2]) | i <- [0 .. 2] ]
  , notes (cx 1) (my0 + 3 * cs + 24) 20 dimC ["one large number in each row and column", "-> separated (order and sign may vary)"]
  -- 右下：くり返しで相関が上がるようす
  , plotAxes g "iterations" "|r| of the worst separated source" [0, gx1 g] [0, 0.5, 1]
  , hLine g (col lineC) 1 0.95
  , drawCurve g orangeC 2.5 (map i2d [0 .. length (wHist w) - 1]) (U.fromList (reverse (wHist w)))
  , note ("now " ++ fmtN (mWorst mt) 3 ++ (if wDone w then " (rotation stopped)" else "")) (gx g) (gy g + gh g + 62) inkC
  , drawSelfTest env selfTest ]
  where
    mt = wMatch w
    cw = min 360 ((envW env - 160) / 3)
    cx c = 40 + (cw + 40) * i2f (c :: Int)
    n = 2000
    row i =
      let y = 168 + 82 * i2f i
          c = case [ j | (j, p) <- zip [0 ..] (mPick mt), p == i ] of      -- 源に似てきたら、その源の色に
                (j : _) | cellOf (mC mt) i j > 0.9 -> srcCol j
                _ -> dimC
          s = at' trueSrc i U.empty
      in Pictures [ Pictures [ baseLine (cx k) y cw | k <- [0 .. 2] ]
                  , traceRow (at' (wObs w) i U.empty) (cx 0) y cw 4 inkC 1.2 0 n, note (at' ["Fp1 (forehead)", "T3 (temple)", "O1 (back)"] i "") (cx 0) (y - 28) dimC
                  , traceRow (at' (wOut w) i U.empty) (cx 1) y cw (1 / 7) c 1.2 0 n, note ("component " ++ show (i + 1)) (cx 1) (y - 28) dimC
                  , traceRow s (cx 2) y cw (rmsOf s / 7) (srcCol i) 1.2 0 n, note (at' srcNames i "") (cx 2) (y - 28) (srcCol i) ]
    ty = 462
    cs = 62
    mx0 = cx 1 + 80
    my0 = ty + 36
    cell i j =
      let v = cellOf (mC mt) i j
          f = d2f v
          (x, y) = (mx0 + cs * i2f j, my0 + cs * i2f i)
      in Pictures [ Color (col (30 + 148 * f, 33 + 127 * f, 62 + 193 * f)) (rectTL (x + 1) (y + 1) (cs - 2) (cs - 2)), sayC (fmtN v 2) (x + cs / 2) (y + cs / 2 + 6) 15 (col (if v > 0.6 then bgC else inkC)) ]
    g = graph (cx 2 + 36) (ty + 22) (cw - 46) 170 0 (i2d (max 10 (length (wHist w) - 1))) 0 1

event :: Env -> Event -> World -> IO World
event _ ev w = pure $ case keyOf ev of
  Just (KC ' ') -> restart w { wInit = wInit w + 1 }
  Just (KC 'n') -> newProblem (wMixSeed w + 1) (wInit w) (wEvery w)
  Just KU -> w { wEvery = max 2 (wEvery w - 4) }
  Just KD -> w { wEvery = min 40 (wEvery w + 4) }
  Just (KC 'r') -> world0
  _ -> w

-- ---------- やってみよう ----------
-- 1. スペースで何度か分け直そう。成分 1〜3 と源の対応（順番）や波形の上下（符号）は、毎回同じ？
-- 2. N で混ざり方を変えても分けられる？ 電極の波形を見て、自分の目で 3 つの源を言い当てられる？
-- 3. くり返し 0 回（白色化しただけ）のとき、相関の表はどうなっている？ 何回くらいで分かれる？
-- 4. ★ makeSources の筋電の (if on then 20 else 2) を 8 にして、いつも同じ大きさのノイズにすると？（ガウスらしい源が 2 つになる）

-- ---- 自己テスト（合成した信号だけ）
selfTest :: [(String, Bool)]
selfTest =
  [ ("白色化のあとの共分散行列は単位行列（分散 1・相関 0、誤差 1e-9 以内）", isEye (covOf (hZ wh)))
  , ("固有値分解 E·D·Eᵀ がもとの共分散行列にもどる（相対誤差 1e-9 以内）、固有値はどれも正", sqrt (recE / tot) < 1e-9 && length (hEig wh) == 3 && all ((> 0) . fst) (hEig wh))
  , ("取り出した成分は、順番と符号をのぞいて本当の源と相関 0.95 以上（いちばん低いもので " ++ fmtN (mWorst mt) 3 ++ "、くり返し " ++ show iters ++ " 回）。回転 W は直交行列"
    , mWorst mt > 0.95 && distinct (mPick mt) && iters > 0 && isEye (matMul rot (matT rot)))
  , ("（分ける行列）×（混ぜる行列）は、各行・各列に大きい数が 1 つだけ（ほかはその " ++ fmtN leak 3 ++ " 倍以下、0.15 未満）", leak < 0.15 && distinct (map argMaxV gm))
  , ("源の「ガウスらしくなさ」（尖度 − 3）：α " ++ fmtN k0 2 ++ "（0 に近い）、まばたき " ++ fmtN k1 1 ++ "・筋電 " ++ fmtN k2 1 ++ "（1 より大きい）", abs k0 < 0.6 && k1 > 1 && k2 > 1)
  , ("混ざり方と初期値を変えても分けられる（いちばん低い相関 " ++ fmtN (mWorst mt2) 3 ++ " > 0.95）", mWorst mt2 > 0.95 && distinct (mPick mt2))
  , ("分ける前の電極の信号は、どれかの源とは相関 0.9 未満（" ++ fmtN (mWorst raw) 2 ++ "）＝ まだ混ざっている", mWorst raw < 0.9)
  , ("同じ種なら同じ源（1e-6 に丸めたハッシュが一致）、ちがう種ならちがう", intHash (makeSources 9) == intHash s && intHash (makeSources 10) /= intHash s) ]
  where
    s = trueSrc
    x = mixSignals mixStart s
    wh = whiten x
    isEye m = length m == 3 && and [ near (cellOf m i j) (if i == j then 1 else 0) 1e-9 | i <- [0 .. 2], j <- [0 .. 2] ]
    c0 = covOf x
    cells = [ (cellOf c0 i j, sum' [ l * ix e i * ix e j | (l, e) <- hEig wh ]) | i <- [0 .. 2], j <- [0 .. 2] ]
    recE = sum' [ sq (v - c) | (c, v) <- cells ]
    tot = sum' [ sq c | (c, _) <- cells ]
    (rot, iters) = icaRun (hZ wh) 1 100
    mt = matchCorr (mixSignals rot (hZ wh)) s
    gm = map (U.map abs) (matMul (matMul rot (hV wh)) mixStart)
    leak = maximum (0 : [ maxV (U.ifilter (\j _ -> j /= argMaxV r) r) / maxV r | r <- gm ])
    (k0, k1, k2) = case map kurtOf s of { [a, b, c] -> (a, b, c); _ -> (9, 0, 0) }
    wh2 = whiten (mixSignals (randomMix 3) s)
    mt2 = matchCorr (mixSignals (fst (icaRun (hZ wh2) 2 100)) (hZ wh2)) s
    raw = matchCorr x s

-- ==================================================
-- ここから下は「脳をはかる道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（夜の記録室：藍色の部屋、ラベンダーの波形、オレンジの合図）
type Vec = U.Vector Double                    -- 信号や数の列

type RGB = (Float, Float, Float)

bgC :: RGB
bgC = (20, 22, 43)                            -- 背景（夜の藍色）

inkC :: RGB
inkC = (236, 232, 224)                        -- 文字（オフホワイト）

orangeC :: RGB
orangeC = (255, 160, 88)

okC :: RGB
okC = (112, 214, 152)

badC :: RGB
badC = (255, 112, 112)

dimC :: RGB
dimC = (156, 159, 194)

panelC :: RGB
panelC = (30, 33, 62)

lineC :: RGB
lineC = (70, 74, 116)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- はさむ（NaN なら a に戻す）
clampv :: Double -> Double -> Double -> Double
clampv v a b = if isNaN v then a else if v < a then a else if v > b then b else v

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

d2f :: Double -> Float                        -- 描くときの Float（NaN・∞ は 0）
d2f v = if isFin v then realToFrac v else 0

i2d :: Int -> Double
i2d = fromIntegral

i2f :: Int -> Float
i2f = fromIntegral

floorI :: Double -> Int
floorI v = floor (clampv v (-1e15) 1e15)

ceilI :: Double -> Int
ceilI v = ceiling (clampv v (-1e15) 1e15)

-- JavaScript の Math.round（.5 は大きいほうへ）
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

meanV :: U.Vector Double -> Double
meanV v = if U.null v then 0 else U.sum v / i2d (U.length v)

-- いちばん大きい値の番号（同点なら小さい番号）
argMaxV :: U.Vector Double -> Int
argMaxV v = if U.null v then 0 else U.maxIndexBy (\a b -> if a < b then LT else GT) v

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

-- 配列の i 番目（なければ 0）
ix :: U.Vector Double -> Int -> Double
ix v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

-- リストの要素を全部、今すぐ計算する
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs

-- 数を書く（小数 d 桁。"-0.00" は "0.00" に）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "-" else "") ++ (if d > 0 then ip ++ "." ++ fp else ip)
  where
    n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer
    ds = show n
    padded = replicate (d + 1 - length ds) '0' ++ ds
    (ip, fp) = splitAt (length padded - d) padded

-- 有効数字 k 桁の整数 n と 10 の指数 e（|v| ≈ n × 10^(e − k + 1)）
digitsOf :: Int -> Double -> (Integer, Int)
digitsOf k v
  | n1 >= top = (n1 `div` 10, e1 + 1)
  | otherwise = (n1, e1)
  where
    a = toRational (abs v)
    top = 10 ^ k :: Integer
    pick e = (floor (a / (10 ^^ (e - k + 1)) + 1 / 2) :: Integer, e)
    e0 = floor (logBase 10 (abs v)) :: Int
    (n1, e1) = case pick e0 of
      (n, e) | n >= top -> pick (e + 1)
             | n < top `div` 10 -> pick (e - 1)
             | otherwise -> (n, e)

-- 有効数字 k 桁に丸めた数（JavaScript の +v.toPrecision(k)）
roundPrec :: Int -> Double -> Double
roundPrec k v
  | not (isFin v) || v == 0 = 0
  | otherwise = let (n, e) = digitsOf k v in signum v * fromRational (fromIntegral n * 10 ^^ (e - k + 1))

-- いちばん短い 10 進数で書く（JavaScript の String(v)）
showNum :: Double -> String
showNum v
  | not (isFin v) = fmtN v 0
  | v == 0 = "0"
  | v < 0 = '-' : showNum (negate v)
  | e >= k && e <= 21 = ds ++ replicate (e - k) '0'
  | e > 0 && e <= 21 = take e ds ++ "." ++ drop e ds
  | e > -6 && e <= 0 = "0." ++ replicate (negate e) '0' ++ ds
  | otherwise = take 1 ds ++ (if k > 1 then "." ++ drop 1 ds else "") ++ "e" ++ (if e > 0 then "+" else "-") ++ show (abs (e - 1))
  where
    (ds0, e) = floatToDigits 10 v
    ds = concatMap show ds0
    k = length ds

sq :: Double -> Double
sq v = v * v

sum' :: [Double] -> Double                    -- 前から順に足す
sum' = foldl' (+) 0

maxV, minV :: Vec -> Double                   -- 最大と最小（空なら ∓∞）
maxV = U.foldl' max (-1 / 0)
minV = U.foldl' min (1 / 0)

-- ---- 種つきの乱数（mulberry32。同じ種なら毎回同じ列 → 同じ信号・同じ雑音をくり返せる。p5.js 版と同じ列）
-- 状態は 32 ビットの数で、1 回引くごとに決まった数 rngStep だけ進む。だから k 回先の値へ直接とべる
rngStep :: Word32
rngStep = 0x6d2b79f5

seedOf :: Int -> Word32                       -- 種 s → はじめの状態（0 なら 1）
seedOf s = let w = fromIntegral s in if w == 0 then 1 else w

uniAt :: Word32 -> Int -> Double              -- 状態 s から k 番目（0 から数える）の 0〜1 の一様乱数
uniAt s k =
  let a = s + rngStep * fromIntegral (k + 1)
      t1 = (a `xor` (a `shiftR` 15)) * (a .|. 1)
      t2 = t1 `xor` (t1 + (t1 `xor` (t1 `shiftR` 7)) * (t1 .|. 61))
  in fromIntegral (t2 `xor` (t2 `shiftR` 14)) / 4294967296

-- 状態 s から k 番目の標準正規乱数（ボックス–ミュラー法。1 つに一様乱数を 2 つ使う）
gaussAt :: Word32 -> Int -> Double
gaussAt s k = sqrt (-2 * log (1 - uniAt s (2 * k))) * cos (2 * pi * uniAt s (2 * k + 1))

-- 乱数を順に引く計算（p5.js 版で rnd() を呼ぶ順をそのまま書ける）
newtype R a = R { runR :: Word32 -> (a, Word32) }

instance Functor R where
  fmap f (R g) = R (\s -> case g s of (a, !s') -> (f a, s'))

instance Applicative R where
  pure a = R (\s -> (a, s))
  R f <*> R g = R (\s -> case f s of (h, !s1) -> case g s1 of (a, !s2) -> (h a, s2))

instance Monad R where
  R g >>= k = R (\s -> case g s of (a, !s1) -> runR (k a) s1)

withSeed :: Int -> R a -> a                   -- 種 s から始めて結果だけ
withSeed s m = fst (runR m (seedOf s))

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\s -> (uniAt s 0, s + rngStep))

randnV :: Int -> R (U.Vector Double)          -- 標準正規乱数を n 個
randnV n = R (\s -> (U.generate n (gaussAt s), s + 2 * fromIntegral n * rngStep))

rndRange :: Double -> Double -> R Double      -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd

timesR :: Int -> R a -> R [a]                 -- n 回くり返して結果を順に集める
timesR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else m >>= \x -> x `seq` go (k - 1) (x : acc)

-- 1 点ごとに正規乱数を m 個ずつ引く、を n 点ぶん。結果は「j 番目（0〜m−1）の乱数だけを集めた列」を返す関数
-- （p5.js 版の「1 点ごとに決まった順番で引く」と同じ列になる）
noises :: Int -> Int -> R (Int -> Vec)
noises m n = R (\s -> (\j -> U.generate n (\i -> gaussAt s (m * i + j)), s + 2 * fromIntegral (m * n) * rngStep))

-- ---- 統計の小さな道具
rmsOf :: Vec -> Double
rmsOf a = if U.null a then 0 else sqrt (U.foldl' (\s v -> s + v * v) 0 a / i2d (U.length a))

varOf :: Vec -> Double
varOf a = let m = meanV a in if U.null a then 0 else U.foldl' (\s v -> s + (v - m) * (v - m)) 0 a / i2d (U.length a)

corrOf :: Vec -> Vec -> Double                -- 相関係数（−1〜1）
corrOf a b = if saa > 0 && sbb > 0 then sab / sqrt (saa * sbb) else 0
  where
    x = U.map (subtract (meanV a)) a
    y = U.map (subtract (meanV b)) b
    sab = vecDot x y
    saa = vecDot x x
    sbb = vecDot y y

vecDot :: Vec -> Vec -> Double
vecDot a b = U.foldl' (+) 0 (U.zipWith (*) a b)

vecNorm :: Vec -> Double
vecNorm a = sqrt (vecDot a a)

-- ---- ディジタルフィルタ（2 次の IIR = バイカッド。係数は RBJ の「クックブック」の形）。標本化周波数 fsHz = 250 Hz
fsHz :: Double                                -- 脳波計の標本化周波数 [Hz]（1 秒に 250 点）
fsHz = 250

-- 係数 5 つと、1 つ前・2 つ前の入力と出力
data Bq = Bq { cb0, cb1, cb2, ca1, ca2, hx1, hx2, hy1, hy2 :: !Double }

data Kind = BP | HP                           -- 帯域通過（f0 で利得 1）、高域通過

bqMake :: Kind -> Double -> Double -> Bq
bqMake kind f0 q = Bq (n0 / d0) (n1 / d0) (n2 / d0) ((-2 * c) / d0) ((1 - al) / d0) 0 0 0 0
  where
    w0 = (2 * pi * f0) / fsHz
    c = cos w0
    al = sin w0 / (2 * q)
    d0 = 1 + al
    (n0, n1, n2) = case kind of
      BP -> (al, 0, negate al)
      HP -> ((1 + c) / 2, negate (1 + c), (1 + c) / 2)

data Mem = Mem !Int !Double !Double !Double !Double

-- 列を通す：y[n] = b0·x[n] + b1·x[n−1] + b2·x[n−2] − a1·y[n−1] − a2·y[n−2]。出力と、続きから始められる新しい状態を返す
bqRun :: Bq -> Vec -> (Vec, Bq)
bqRun f x = (y, f { hx1 = back x 0 (hx1 f) (hx2 f), hx2 = back x 1 (hx1 f) (hx2 f), hy1 = back y 0 (hy1 f) (hy2 f), hy2 = back y 1 (hy1 f) (hy2 f) })
  where
    n = U.length x
    y = U.unfoldrExactN n step (Mem 0 (hx1 f) (hx2 f) (hy1 f) (hy2 f))
    step (Mem i p1 p2 q1 q2) =
      let v = U.unsafeIndex x i
          o = cb0 f * v + cb1 f * p1 + cb2 f * p2 - ca1 f * q1 - ca2 f * q2
      in (o, Mem (i + 1) v p1 o q1)
    -- 新しい列の、うしろから k 番目（足りなければ前の記憶）
    back v k o1 o2 | n - 1 - k >= 0 = U.unsafeIndex v (n - 1 - k)
                   | k - n == 0 = o1
                   | otherwise = o2

impulse :: Int -> Vec                         -- 最初だけ 1、あとは 0
impulse n = U.generate n (\i -> if i == 0 then 1 else 0)

-- 白色ノイズ（RMS 1）を通したときの出力の RMS = √(Σ h[n]²)（h はインパルス応答）
bqNoiseGain :: Bq -> Double
bqNoiseGain f = vecNorm (fst (bqRun f (impulse 6000)))

-- ---- 合成の脳波：リズム = 白色ノイズを共振するバイカッド（帯域通過）に通したもの。背景 = 1/f に近いノイズ（本物の記録は使わない。単位は µV）
bandLo, bandHi, bandF0, bandQ :: [Double]
bandLo = [0.5, 4, 8, 13, 30]                  -- 帯域の境目 [Hz]（教科書によって少しちがう）
bandHi = [4, 8, 13, 30, 45]
bandF0 = [2, 6, 10, 20, 38]                   -- 各リズムの中心の周波数
bandQ = [1.5, 4, 6, 4, 6]                     -- ★ 各リズムの鋭さ Q

bandCol :: Int -> RGB
bandCol b = at' [(122, 150, 255), (104, 204, 222), (178, 160, 255), (255, 160, 88), (255, 118, 160)] b (110, 114, 150)

data Rhythm = Rhythm { rF :: !Bq, rG :: !Double }

rhythmNew :: Double -> Double -> Rhythm
rhythmNew f0 q = let f = bqMake BP f0 q in Rhythm f (1 / bqNoiseGain f)

-- 白色ノイズの列 → RMS がほぼ 1 のリズム（と、続きの状態）
rhythmRun :: Rhythm -> Vec -> (Vec, Rhythm)
rhythmRun (Rhythm f g) w = let (y, !f') = bqRun f w in (U.map (* g) y, Rhythm f' g)

bandRhythm :: Int -> Rhythm                   -- b 番目の帯域のリズム（0〜4 = δ〜γ）
bandRhythm b = at' bandRhythms b (rhythmNew 10 6)

bandRhythms :: [Rhythm]
bandRhythms = zipWith rhythmNew bandF0 bandQ

-- 何倍かして足し合わせる（列の長さは同じ）
mixV :: Int -> [(Double, Vec)] -> Vec
mixV n = foldl' (\s (k, v) -> U.zipWith (\a b -> a + k * b) s v) (U.replicate n 0)

-- ---- 小さな線形代数（行列は「行の列」のリスト）
type Mat = [Vec]

matT :: Mat -> Mat
matT a = [ U.fromList [ ix r j | r <- a ] | j <- [0 .. maximum (0 : map U.length a) - 1] ]

matMul :: Mat -> Mat -> Mat
matMul a b = [ U.fromList [ vecDot r c | c <- cs ] | r <- a ]
  where cs = matT b

-- 対称行列の固有値と固有ベクトル（ヤコビ法）。固有値は大きい順
symEig :: Mat -> [(Double, Vec)]
symEig a0 = sortBy (\p q -> compare (fst q) (fst p)) [ (af U.! (i * n + i), U.generate n (\r -> vf U.! (r * n + i))) | i <- [0 .. n - 1] ]
  where
    n = length a0
    (af, vf) = runST $ do
      a <- U.thaw (U.concat a0)
      v <- U.thaw (U.generate (n * n) (\k -> if k `div` n == k `mod` n then 1 else 0))
      let sweep k = when (k > 0) $ do
            m <- U.freeze a
            let off = sum' [ sq (m U.! (i * n + j)) | i <- [0 .. n - 1], j <- [i + 1 .. n - 1] ]
            when (off >= 1e-26) $ do
              forM_ [ (p, q) | p <- [0 .. n - 1], q <- [p + 1 .. n - 1] ] (turn a v)
              sweep (k - 1 :: Int)
      sweep 60
      (,) <$> U.freeze a <*> U.freeze v
    -- p 番目と q 番目の軸の面の中で回して、a[p][q] を 0 にする
    turn :: M.STVector s Double -> M.STVector s Double -> (Int, Int) -> ST s ()
    turn a v (p, q) = do
      pq <- M.read a (p * n + q)
      when (abs pq >= 1e-300) $ do
        pp <- M.read a (p * n + p)
        qq <- M.read a (q * n + q)
        let th = (qq - pp) / (2 * pq)
            t = (if th >= 0 then 1 else -1) / (abs th + sqrt (th * th + 1))
            c = 1 / sqrt (t * t + 1)
            s = t * c
            rot m i j = do
              x <- M.read m i
              y <- M.read m j
              M.write m i (c * x - s * y)
              M.write m j (s * x + c * y)
        forM_ [0 .. n - 1] (\k -> rot a (k * n + p) (k * n + q))
        forM_ [0 .. n - 1] (\k -> rot a (p * n + k) (q * n + k))
        forM_ [0 .. n - 1] (\k -> rot v (k * n + p) (k * n + q))

-- ---- 値を 1e-6 に丸めた整数の列のハッシュ（FNV-1a 32 ビット）。同じ中身なら同じ数
intHash :: [U.Vector Double] -> Word32
intHash = foldl' (U.foldl' byte4) 0x811c9dc5
  where byte4 h v = let q = fromIntegral (fromIntegral (jsRound (v * 1e6)) :: Int32) :: Word32
                    in foldl' (\g k -> (g `xor` ((q `shiftR` (8 * k)) .&. 255)) * 16777619) h [0 .. 3]

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

graph :: Float -> Float -> Float -> Float -> Double -> Double -> Double -> Double -> G
graph = G

unitPos :: Double -> Double -> Double -> Float
unitPos v a b = d2f (clampv ((v - a) / (b - a)) (-0.02) 1.02)

gX, gY :: G -> Double -> Float
gX g v = gx g + unitPos v (gx0 g) (gx1 g) * gw g
gY g v = gy g + gh g - unitPos v (gy0 g) (gy1 g) * gh g

-- 枠・目もりの線・数字・軸の名前（単位つき）
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures [plotPanel g xt yt, plotNames g xl yl xt yt]

plotPanel :: G -> [Double] -> [Double] -> Picture
plotPanel g xt yt = Pictures
  [ Color (col panelC) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Pictures [ vLine g (colA 130 lineC) 1 v | v <- xt ]
  , Pictures [ hLine g (colA 130 lineC) 1 v | v <- yt ]
  , Color (col lineC) (frameTL 1 (gx g) (gy g) (gw g) (gh g)) ]

plotNames :: G -> String -> String -> [Double] -> [Double] -> Picture
plotNames g xl yl xt yt = Pictures
  [ Pictures [ sayC (tick v) (gX g v) (gy g + gh g + 20) 14 (col dimC) | v <- xt ]
  , Pictures [ sayR (tick v) (gx g - 6) (gY g v + 5) 14 (col dimC) | v <- yt ]
  , sayR xl (gx g + gw g) (gy g + gh g + 37) 14 (col inkC)
  , say yl (gx g) (gy g - 8) 14 (col inkC) ]
  where tick = showNum . roundPrec 4

-- 値 v の位置に、枠いっぱいのたて線・横線
vLine, hLine :: G -> Color -> Float -> Double -> Picture
vLine g c sw v = Color c (lineW sw (gX g v, gy g) (gX g v, gy g + gh g))
hLine g c sw v = Color c (lineW sw (gx g, gY g v) (gx g + gw g, gY g v))

-- 折れ線。gloss の Line は細いので、太さ w のかわりに少しずつずらして重ねる（線分ごとに四角を作るより軽い）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> Pictures [ Translate dx dy (Line pts) | (dx, dy) <- shifts ]
  _ -> Blank
  where shifts | w <= 1.2 = [(0, 0)]
               | w <= 1.7 = [(0, 0), (0.4, 0.6)]
               | otherwise = [(-0.5, -0.5), (0.5, -0.5), (0.5, 0.5), (-0.5, 0.5)]

-- (横の値, たての値) の列を折れ線に
curveXY :: G -> RGB -> Float -> [(Double, Double)] -> Picture
curveXY g c sw ps = Color (col c) (polyline sw [ (gX g x, gY g y) | (x, y) <- ps, isFin y ])

-- 折れ線：xs の位置に ys。長いときは間引いて 700 点まで
drawCurve :: G -> RGB -> Float -> [Double] -> Vec -> Picture
drawCurve g c sw xs ys = curveXY g c sw [ p | (i, p) <- zip [0 :: Int ..] (zip xs (U.toList ys)), i `mod` stride == 0 ]
  where stride = max 1 (ceilI (i2d (U.length ys) / 700))

-- 脳波計の 1 行：arr[i0 .. i0+n) を、横幅 w に。たては uvPerPx [µV/ピクセル]、上がプラス
traceRow :: Vec -> Float -> Float -> Float -> Double -> RGB -> Float -> Int -> Int -> Picture
traceRow arr x y w uvPerPx c sw i0 n = Color (col c) (polyline sw
  [ (x + i2f i / i2f n * w, y - d2f (clampv (v / uvPerPx) (-400) 400)) | i <- [0, stride .. min n (U.length arr - i0) - 1], let v = ix arr (i0 + i), isFin v ])
  where stride = max 1 (floor (i2f n / w)) :: Int

baseLine :: Float -> Float -> Float -> Picture    -- 波形の 0 の線
baseLine x y w = Color (col lineC) (lineW 1 (x, y) (x + w, y))

-- めもり：たて uv [µV]、横 sec [秒]
scaleBar :: Float -> Float -> Double -> Double -> Double -> Float -> Picture
scaleBar x y uv uvPerPx sec pxPerSec = Pictures
  [ Color (col inkC) (Pictures [lineW 2 (x, y) (x, y - h), lineW 2 (x, y) (x + d2f sec * pxPerSec, y)])
  , note (showNum uv ++ " uV") (x + 6) (y - h / 2 + 5) inkC, note (showNum sec ++ " s") (x + 4) (y + 17) inkC ]
  where h = d2f (uv / uvPerPx)

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env ps = Translate (negate (envW env) / 2) (envH env / 2) (Scale 1 (-1) (Pictures (Color (col bgC) (rectTL 0 0 (envW env) (envH env)) : ps)))

-- 押されたキー（文字は小文字にそろえる。スペースは ' '）
data K = KC Char | KU | KD | KL | KR deriving Eq

keyOf :: Event -> Maybe K
keyOf ev = case ev of
  EventKey (Char c) Down _ _ -> Just (KC (if c >= 'A' && c <= 'Z' then toEnum (fromEnum c + 32) else c))
  EventKey (SpecialKey k) Down _ _ -> case k of
    KeySpace -> Just (KC ' ')
    KeyUp -> Just KU
    KeyDown -> Just KD
    KeyLeft -> Just KL
    KeyRight -> Just KR
    _ -> Nothing
  _ -> Nothing

-- 画面の文字は ASCII だけ
asciiText :: String -> String
asciiText = concatMap (\c -> case c of { '∞' -> "inf"; '−' -> "-"; 'µ' -> "u"; '°' -> " deg"; _ -> [c] })

-- 左下が (x, y) の文字（y は文字の下の線）。中央揃えと右揃え
say, sayC, sayR :: String -> Float -> Float -> Float -> Color -> Picture
say s x y size c = Translate x y (Scale 1 (-1) (label 0 0 size c (asciiText s)))
sayC s x y size c = say s (x - textW s size / 2) y size c
sayR s x y size c = say s (x - textW s size) y size c

textW :: String -> Float -> Float             -- 文字の幅（だいたい）
textW s size = i2f (length (asciiText s)) * size * 0.72

note :: String -> Float -> Float -> RGB -> Picture          -- 説明の文字（大きさ 14）
note s x y c = say s x y 14 (col c)

notes :: Float -> Float -> Float -> RGB -> [String] -> Picture -- 何行かの説明（行の間隔 lead）
notes x y lead c ls = Pictures [ note s x (y + lead * i2f i) c | (i, s) <- zip [0 ..] ls ]

-- 左上の見出しと操作の説明（幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [say t 30 36 20 (col inkC), notes 30 60 18 dimC (wrapText (envW env - 60) s)]

-- 3 つの空白で区切った項目ごとに折り返す（項目の途中では切らない）
wrapText :: Float -> String -> [String]
wrapText w = go "" . items
  where
    items s = case s of
      "" -> []
      _ -> let (a, rest) = cut s in a : items rest
    cut s = case s of
      (' ' : ' ' : ' ' : rest) -> ("", dropWhile (== ' ') rest)
      (c : rest) -> let (a, r) = cut rest in (c : a, r)
      [] -> ("", "")
    go cur [] = [cur | not (null cur)]
    go cur (it : its)
      | null cur = go it its
      | textW (cur ++ "    " ++ it) 14 <= w = go (cur ++ "    " ++ it) its
      | otherwise = cur : go it its

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

-- ---- 自己テストの道具
near :: Double -> Double -> Double -> Bool    -- a と b の差が tol 以内
near a b tol = isFin a && abs (a - b) <= tol

-- 結果を端末に出す（テストモードでは失敗した項目とまとめの 1 行だけ）
printSelfTest :: [(String, Bool)] -> IO ()
printSelfTest rs = do
  hSetEncoding stdout utf8
  quiet <- lookupEnv "ART_TEST"
  forM_ rs $ \(nm, ok) -> when (quiet == Nothing || not ok) (putStrLn ((if ok then "OK    " else "FAIL  ") ++ nm))
  putStrLn (selfTestLine rs)

selfTestLine :: [(String, Bool)] -> String
selfTestLine rs = "Self-test " ++ (if all snd rs then "OK " else "FAIL ") ++ show (length (filter snd rs)) ++ " / " ++ show (length rs)

drawSelfTest :: Env -> [(String, Bool)] -> Picture   -- 右下に小さく
drawSelfTest env rs = say (selfTestLine rs) (envW env - 210) (envH env - 14) 14 (col (if all snd rs then okC else badC))
