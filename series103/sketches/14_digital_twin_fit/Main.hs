-- ============================================
-- 14 自分用のモデルを合わせる ─ 血圧の波を、ふくらむ管（コンプライアンス C）と細い出口（抵抗 R）だけの小さなモデル（ウィンドケッセル）で表す。
-- 合成した「その人のデータ」に合うように、R と C を最小 2 乗法（ガウス–ニュートン法に、ふみ出しすぎを防ぐ減衰をつけたもの）でさがす。
-- 合わせたモデルで「次の場面」（脈が速くなったとき）を予測する。データが少ない・雑音が多いと、予測が外れやすい
-- モデル：C·dP/dt = Q(t) − P/R。Q は心臓が送り出す血流（半分の正弦波）。4 次のルンゲ–クッタ法、刻み 5 ms。心臓の話は series97 へ
-- ↑↓ 測った点の数　← → 測定の雑音　D 測り直す　T 別の「人」　スペース もう一度さがす　R 最初から　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl')
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Int (Int32)
import Data.Word (Word32, Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

dtSec, tEject :: Double
dtSec = 0.005                                 -- RK4 の刻み [秒]
tEject = 0.3                                  -- 心臓が血液を送り出している時間 [秒]

nowScene, nextScene :: Scene                  -- ★ いまの場面と次の場面：1 拍の長さ [秒]、1 拍の量 [mL]
nowScene = scene 0.85 70
nextScene = scene 0.65 65

nPts :: [Int]
nPts = [4, 6, 10, 20, 40, 80]                 -- ★ 測った点の数

noisesMm :: [Double]
noisesMm = [0, 1, 2, 4, 8, 12]                -- ★ 雑音 [mmHg]

type RC = (Double, Double)                    -- 抵抗 R [mmHg·s/mL] とやわらかさ C [mL/mmHg]

-- ---- 模型：場面 = 1 拍の長さ・量と、RK4 で使う時刻（刻みのはじめ・まん中・おわり）の血流の表
data Scene = Scene { sT, sSv :: !Double, sQ0, sQ1, sQ2 :: !Vec }

scene :: Double -> Double -> Scene
scene t sv = Scene t sv (tab 0) (tab (dtSec / 2)) (tab dtSec)
  where tab d = U.generate (jsRound (t / dtSec)) (\k -> flow (i2d k * dtSec + d))
        flow x = if x < tEject then sv * pi / (2 * tEject) * sin (pi * x / tEject) else 0   -- 血流 [mL/秒]。1 拍の合計が sv [mL]

solve :: Scene -> Double -> RC -> Vec         -- 初期値 p0 から 1 拍を RK4 で解く
solve s p0 (r, c) = U.scanl' go p0 (U.enumFromN 0 (U.length (sQ0 s)))
  where go p k = let a = (U.unsafeIndex (sQ0 s) k - p / r) / c
                     b = (U.unsafeIndex (sQ1 s) k - (p + dtSec / 2 * a) / r) / c
                     e = (U.unsafeIndex (sQ1 s) k - (p + dtSec / 2 * b) / r) / c
                     d = (U.unsafeIndex (sQ2 s) k - (p + dtSec * e) / r) / c
                 in p + dtSec / 6 * (a + 2 * b + 2 * e + d)

-- くり返しの拍（はじめ = おわり）になる初期値は、P の式が線形なので 2 回解けば求まる
beat :: Scene -> RC -> Vec
beat s rc = solve s (a / (1 - g)) rc
  where a = U.last (solve s 0 rc)             -- solve の結果はかならず 1 点以上
        g = U.last (solve s 1 rc) - a

curveAt :: Vec -> Double -> Double
curveAt c t = ix c i + (u - i2d i) * (ix c (i + 1) - ix c i)
  where u = clampv (t / dtSec) 0 (i2d (U.length c - 1))
        i = min (U.length c - 2) (floorI u)

-- 1 拍の中の n 点（少しずつずらした時刻）：[(時刻, 圧)]
measure :: RC -> Int -> Double -> Int -> [(Double, Double)]
measure rc n sd seed = withSeed (5000 + seed) (mapM (\k -> do { u <- rnd; e <- randn; let { t = (i2d k + u) / i2d n * sT nowScene; !p = curveAt c t + sd * e }; pure (t, p) }) [0 .. n - 1])
  where c = beat nowScene rc

resid :: [(Double, Double)] -> RC -> Vec
resid dat rc = U.fromList [ p - curveAt c t | (t, p) <- dat ]
  where c = beat nowScene rc

sse :: [(Double, Double)] -> RC -> Double
sse dat rc = let r = resid dat rc in vecDot r r

-- ---- 最小 2 乗：log R、log C を少しずつ直す（正の値のままにするため対数で）。傾きは数値微分
data Fit = Fit { fRC :: !RC, fTr :: ![(RC, Double)] }   -- 答えと、さがした道すじ（R と C、データとの差の 2 乗和）

fitRC :: [(Double, Double)] -> Fit
fitRC dat = go (60 :: Int) (log 0.6, log 3) 1e-2 s0 [((0.6, 3), s0)]
  where
    s0 = sse dat (0.6, 3)
    h = 1e-4
    go it u@(u0, u1) lam s tr
      | it <= 0 || not (abs det > 1e-30) = done
      | s2 <= s = let next = go' v (max 1e-9 (lam / 5)) s2 ((rc2, s2) : tr) in if hypot (fst v - u0) (snd v - u1) < 1e-9 then Fit rc2 (reverse ((rc2, s2) : tr)) else next
      | lam * 5 > 1e8 = done
      | otherwise = go' u (lam * 5) s tr
      where
        go' = go (it - 1)
        done = Fit (exp u0, exp u1) (reverse tr)
        rc = (exp u0, exp u1)
        r = resid dat rc
        j0 = U.zipWith (\p q -> (p - q) / h) r (resid dat (fst rc * exp h, snd rc))
        j1 = U.zipWith (\p q -> (p - q) / h) r (resid dat (fst rc, snd rc * exp h))
        a = vecDot j0 j0
        b = vecDot j0 j1
        d = vecDot j1 j1
        g0 = vecDot j0 r
        g1 = vecDot j1 r
        a' = a * (1 + lam) + 1e-12
        d' = d * (1 + lam) + 1e-12
        det = a' * d' - b * b
        !v = (clampv (u0 + clampv ((d' * g0 - b * g1) / det) (-1) 1) (-3) 3, clampv (u1 + clampv ((a' * g1 - b * g0) / det) (-1) 1) (-3) 4)
        rc2 = (exp (fst v), exp (snd v))
        s2 = sse dat rc2

nextErr :: RC -> RC -> Double                 -- 次の場面の予測の誤差 [mmHg]
nextErr rc f = sqrt (U.sum (U.zipWith (\p q -> sq (p - q)) a (beat nextScene f)) / i2d (U.length a))
  where a = beat nextScene rc

personOf :: Int -> RC
personOf k = if k == 1 then (1.1, 1.3) else withSeed (1400 + k) ((,) <$> rndRange 0.8 1.6 <*> rndRange 0.8 2)

mapR, mapC :: (Double, Double)                -- 地図の範囲（R と C）
mapR = (0.4, 2.2)
mapC = (0.4, 4)

data Guess = Guess { uRC :: !RC, uErr :: !Double, uNext :: !Vec }   -- 測り直したときの答え、予測の誤差、次の場面の予測

data World = World { wNi, wZi, wPs, wDs, wShow :: !Int, wClk :: !Double, wTruth :: !RC, wData :: ![(Double, Double)], wFit :: !Fit, wCloud :: ![Guess], wRows :: ![Vec], wMap :: !Picture }

nOf :: World -> Int
nOf w = at' nPts (wNi w) 10

sdOf :: World -> Double
sdOf w = at' noisesMm (wZi w) 4

newData :: World -> World
newData w = w { wTruth = truth, wData = dat, wFit = fitRC dat, wShow = 0, wClk = 0, wCloud = [], wRows = [], wMap = mapPic [] }
  where truth = personOf (wPs w)
        dat = forceList (measure truth (nOf w) (sdOf w) (100 * wPs w + wDs w))

mapPic :: [Vec] -> Picture                    -- 計算の済んだ行（下から順）だけを明るくした 48 × 40 の絵
mapPic rows = pixelImage 48 40 1 (\i j -> let v = maybe 0 (`ix` i) (rs V.!? (39 - j)) in (w8 (20 + 60 * v), w8 (30 + 130 * v), w8 (46 + 120 * v)))
  where rs = V.fromList rows

world0 :: World
world0 = newData World { wNi = 2, wZi = 3, wPs = 1, wDs = 1, wShow = 0, wClk = 0, wTruth = (1, 1), wData = [], wFit = Fit (1, 1) [], wCloud = [], wRows = [], wMap = Blank }

main :: IO ()
main = runSketch (sketch "103-14 Digital twin fit" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure world0
  , skStep  = \env dt w -> pure (step (envFrame env) dt w)
  , skDraw  = draw
  , skEvent = event }

step :: Int -> Float -> World -> World
step frame dt = rowsUp . cloudUp . follow
  where
    follow w = let clk = wClk w + min 0.1 (realToFrac dt) in if clk > 0.45 && wShow w < length (fTr (wFit w)) - 1 then w { wShow = wShow w + 1, wClk = 0 } else w { wClk = clk }
    cloudUp w | length (wCloud w) < 40 && frame `mod` 3 == 0 =   -- 同じ人を 40 回測り直したら？
                  let rc = fRC (fitRC (measure (wTruth w) (nOf w) (sdOf w) (9000 + 100 * wPs w + length (wCloud w))))
                  in w { wCloud = forceList (wCloud w ++ [Guess rc (nextErr (wTruth w) rc) (beat nextScene rc)]) }
              | otherwise = w
    rowsUp w | k < 40 = let rows = forceList (wRows w ++ map (row w) [k, k + 1]) in w { wRows = rows, wMap = mapPic rows }   -- 地図は 1 フレームに 2 行ずつ
             | otherwise = w
      where k = length (wRows w)
    row w j = U.generate 48 (\i -> exp (negate (sqrt (sse (wData w) (cellMid mapR i 48, cellMid mapC j 40) / i2d (nOf w))) / 12))
    cellMid (a, b) i n = a + (i2d i + 0.5) / n * (b - a)

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Fit a model to one person: find R and C, then predict the next scene (model)"
      ("up/down: measured points (" ++ show n ++ ")   left/right: noise (" ++ showNum (sdOf w) ++ " mmHg)   D: measure again   T: another \"person\"   space: search again   R: reset   S: save")
  -- 左上：いまの場面のデータと当てはめ
  , plotAxes g "time [s] (one beat)" ("pressure P now [mmHg] (one beat = " ++ showNum (sT nowScene) ++ " s)") [0, 0.3, 0.6] [40, 80, 120, 160]
  , line' g (dimC) 1.5 (beat nowScene truth), line' g mintC 2.5 (beat nowScene cur)
  , Pictures [ dotAt g mageC (if n > 40 then 5 else 8) t p | (t, p) <- wData w ]
  , legend 90 420 [(mageC, "measured (synthetic + noise)"), (mintC, "model after " ++ show (wShow w) ++ " corrections" ++ (if wShow w >= length tr - 1 then " (end)" else "")), (dimC, "true wave (usually unknown)")]
  -- 左下：次の場面の予測
  , plotAxes g2 "time [s]" ("next scene [mmHg] (beat " ++ showNum (sT nextScene) ++ " s, " ++ showNum (sSv nextScene) ++ " mL, same R and C)") [0, 0.2, 0.4, 0.6] [60, 80, 100, 120, 140]
  , Pictures [ Color (colA 50 skyC) (polyline 1 (points g2 (uNext c))) | c <- take 25 cloud ], line' g2 inkC 2 nT, line' g2 mintC 2.5 (beat nextScene cur)
  , note "white: true, green: predicted, pale blue: measured again" 80 742 dimC
  -- 右上：誤差の地図
  , plotAxes g3 "resistance R [mmHg s/mL]" "compliance C [mL/mmHg]" [0.5, 1, 1.5, 2] [1, 2, 3, 4], imageTL (gx g3) (gy g3) (gw g3) (gh g3) 48 40 (wMap w)
  , Color (colA 150 skyC) (Pictures [ circleAt (gX g3 r) (gY g3 c) 5 | u <- cloud, let (r, c) = uRC u, r < snd mapR, c < snd mapC ])
  , Color (col mintC) (Pictures [polyline 2 [ (gX g3 r, gY g3 c) | ((r, c), _) <- take (wShow w + 1) tr ], circleAt (gX g3 (fst cur)) (gY g3 (snd cur)) 12])
  , Color (col inkC) (ringAt (gX g3 (fst truth)) (gY g3 (snd truth)) 16 2.5)
  , note "bright: fits the data, white ring: truth, blue: 40 repeats" 680 518 dimC
  -- 右下：数字
  , noteS 16 ("R = " ++ fmtN (fst cur) 3 ++ " (true " ++ fmtN (fst truth) 3 ++ ")   C = " ++ fmtN (snd cur) 3 ++ " (true " ++ fmtN (snd truth) 3 ++ ")") tx 548 inkC
  , note ("difference from the data (RMS) " ++ fmtN (sqrt (s / i2d n)) 2 ++ " mmHg") tx 574 dimC
  , noteS 16 ("error of the prediction " ++ fmtN (nextErr truth cur) 2 ++ " mmHg") tx 600 mintC
  , note ("40 repeats: error of the prediction, mean " ++ fmtN (meanOf es) 2 ++ ", max " ++ fmtN (foldl' max 0 es) 2) tx 626 inkC
  , note ("spread of the answers (sd): R +-" ++ fmtN (spread fst) 3 ++ ", C +-" ++ fmtN (spread snd) 3) tx 650 dimC
  , notes tx 682 19 dimC ["A small model is not the whole person: in a real", "body R and C also change with the scene"]
  , note "For learning, not medical (not for health decisions)" tx 728 ambrC
  , drawSelfTest env selfTest ]
  where
    n = nOf w
    truth = wTruth w
    tr = fTr (wFit w)
    (cur, s) = at' tr (wShow w) ((1, 1), 0)
    cloud = wCloud w
    es = map uErr cloud
    spread f = sqrt (varOf (U.fromList (map (f . uRC) cloud)))
    points q v = [ (gX q (i2d i * dtSec), gY q p) | (i, p) <- zip [0 :: Int ..] (U.toList v) ]
    line' q c sw v = curveXY q c sw [ (i2d i * dtSec, p) | (i, p) <- zip [0 :: Int ..] (U.toList v) ]
    nT = beat nextScene truth
    g = graph 80 130 480 240 0 (sT nowScene) 40 160
    g2 = graph 80 510 480 180 0 (sT nextScene) 60 (max 160 (maxV nT + 20))
    g3 = graph 680 130 (max 320 (min 420 (envW env - 900))) 330 (fst mapR) (snd mapR) (fst mapC) (snd mapC)
    tx = 680

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just KU -> pure (newData w { wNi = min (length nPts - 1) (wNi w + 1) })
  Just KD -> pure (newData w { wNi = max 0 (wNi w - 1) })
  Just KR -> pure (newData w { wZi = min (length noisesMm - 1) (wZi w + 1) })
  Just KL -> pure (newData w { wZi = max 0 (wZi w - 1) })
  Just (KC 'd') -> pure (newData w { wDs = wDs w + 1 })
  Just (KC 't') -> pure (newData w { wPs = wPs w + 1 })
  Just (KC ' ') -> pure w { wShow = 0, wClk = 0 }
  Just (KC 'r') -> pure world0
  Just (KC 's') -> saveSvg "digital_twin_fit" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 点を 4 個・雑音を 12 mmHg にして D を何度も押そう。予測はどれくらいばらつく？
-- 2. 点を 80 個に増やすのと、雑音を半分にするのとでは、どちらが効く？
-- 3. 地図の明るい谷は、R の方向と C の方向のどちらに長い？ どちらが決まりにくい？
-- 4. ★ nextScene の 1 拍を 0.4 秒にすると（脈が速い場面）？ 測った場面から遠いほど、予測は信じられる？

-- ---- 自己テスト（合成したデータだけを使う）
selfTest :: [(String, Bool)]
selfTest =
  [ ("血流が止まっている間の圧は exp(−t/RC) で下がる（RK4 と式の差 1e-8 以内）", near (ix c (jsRound (0.8 / dtSec)) / ix c (jsRound (0.35 / dtSec))) (exp (-0.45 / (1.1 * 1.3))) 1e-8)
  , ("くり返しの拍では、平均の圧 = R × 平均の血流（" ++ fmtN m 2 ++ " mmHg）、はじめ = おわり", near m (1.1 * sSv nowScene / sT nowScene) 0.02 && near (ix c 0) (U.last c) 1e-9)
  , ("雑音が小さければ（0.2 mmHg、40 点）、R と C が 2 % 以内でもどる（R " ++ fmtN (fst (fRC f)) 3 ++ "、C " ++ fmtN (snd (fRC f)) 3 ++ "）", near (fst (fRC f) / 1.1) 1 0.02 && near (snd (fRC f) / 1.3) 1 0.02)
  , ("雑音がなければ、別の人の R = 1.5・C = 0.9 も 1e-5 以内でもどる", near (fst z) 1.5 1e-5 && near (snd z) 0.9 1e-5)
  , ("次の場面の予測の誤差（20 回の平均）：40 点・2 mmHg（" ++ fmtN a 2 ++ "）より、4 点（" ++ fmtN b 2 ++ "）や雑音 8 mmHg（" ++ fmtN d 2 ++ "）のほうが 1.5 倍以上大きい", b > 1.5 * a && d > 1.5 * a)
  , ("さがす途中で、データとの差は 1 回ごとに増えない", length (fTr f) > 2 && and (zipWith (\p q -> snd q <= snd p) (fTr f) (drop 1 (fTr f))))
  , ("同じ種なら同じデータ（1e-6 に丸めたハッシュが一致）、ちがう種ならちがう", hash 5 == hash 5 && hash 5 /= hash 6) ]
  where
    c = beat nowScene (1.1, 1.3)
    m = sum' [ (ix c i + ix c (i + 1)) / 2 / i2d (U.length c - 1) | i <- [0 .. U.length c - 2] ]
    f = fitRC (measure (1.1, 1.3) 40 0.2 1)
    z = fRC (fitRC (measure (1.5, 0.9) 20 0 2))
    avg n sd = sum' [ nextErr (1.1, 1.3) (fRC (fitRC (measure (1.1, 1.3) n sd (200 + k)))) / 20 | k <- [0 .. 19] ]
    a = avg 40 2
    b = avg 4 2
    d = avg 40 8
    hash s = intHash [U.fromList (map snd (measure (1, 1) 10 1 s))]

-- ==================================================
-- ここから下は「脳と機械をつなぐ道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（夜明けの実験室：青みがかった黒、ミントとやわらかいマゼンタ、オフホワイトの文字）
type Vec = U.Vector Double                    -- 信号や数の列

type RGB = (Float, Float, Float)

bgC :: RGB
bgC = (11, 17, 28)                            -- 背景（夜明け前の青みがかった黒）

inkC :: RGB
inkC = (240, 236, 226)                        -- 文字（オフホワイト）

mintC :: RGB
mintC = (122, 226, 190)

mageC :: RGB
mageC = (232, 138, 196)

ambrC :: RGB
ambrC = (246, 200, 110)

skyC :: RGB
skyC = (120, 180, 246)

okC :: RGB
okC = (122, 226, 150)

badC :: RGB
badC = (255, 116, 116)

dimC :: RGB
dimC = (150, 168, 186)

panelC :: RGB
panelC = (20, 30, 46)

lineC :: RGB
lineC = (52, 72, 96)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- 0〜255 の小数を画素の 1 バイトに
w8 :: Double -> Word8
w8 v = if isNaN v then 0 else fromIntegral (max 0 (min 255 (round v :: Int)))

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

-- JavaScript の Math.round（.5 は大きいほうへ）
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else foldl' (+) 0 xs / i2d (length xs)

meanV :: U.Vector Double -> Double
meanV v = if U.null v then 0 else U.sum v / i2d (U.length v)

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

-- 配列の i 番目（なければ 0）
ix :: U.Vector Double -> Int -> Double
ix v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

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

randn :: R Double                             -- 標準正規乱数
randn = R (\s -> (gaussAt s 0, s + 2 * rngStep))

rndRange :: Double -> Double -> R Double      -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd

-- ---- 統計の小さな道具
varOf :: Vec -> Double
varOf a = let m = meanV a in if U.null a then 0 else U.foldl' (\s v -> s + (v - m) * (v - m)) 0 a / i2d (U.length a)

vecDot :: Vec -> Vec -> Double
vecDot a b = U.foldl' (+) 0 (U.zipWith (*) a b)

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

-- 値 (vx, vy) の位置に直径 d の点
dotAt :: G -> RGB -> Float -> Double -> Double -> Picture
dotAt g c d vx vy = Color (col c) (circleAt (gX g vx) (gY g vy) d)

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

legend :: Float -> Float -> [(RGB, String)] -> Picture   -- 凡例：[(色, 名前)]
legend x y items = Pictures
  [ Pictures [Color (col c) (lineW 3 (x, yy) (x + 18, yy)), say s (x + 26) (yy + 5) 14 (col inkC)]
  | (k, (c, s)) <- zip [0 ..] items, let yy = y + 20 * i2f k ]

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

noteS :: Float -> String -> Float -> Float -> RGB -> Picture -- 大きさ sz の文字
noteS sz s x y c = say s x y sz (col c)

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

circleAt :: Float -> Float -> Float -> Picture -- 中心 (x, y)、直径 d の円
circleAt x y d = Translate x y (disc (max 0 d / 2))

ringAt :: Float -> Float -> Float -> Float -> Picture   -- 直径 d、太さ wt の輪
ringAt x y d wt = Translate x y (ring (max 0 d / 2) wt)

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

-- w × h の画素の絵（1 行目が上）を、左上 (x, y)・大きさ bw × bh に置く（view の中の上下の反転を元にもどす）
imageTL :: Float -> Float -> Float -> Float -> Int -> Int -> Picture -> Picture
imageTL x y bw bh w h pic = Translate (x + bw / 2) (y + bh / 2) (Scale (bw / i2f w) (negate bh / i2f h) pic)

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
