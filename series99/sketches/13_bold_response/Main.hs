-- ============================================
-- 13 遅れて来る血流の信号（BOLD）─ fMRI がはかるのは神経の電気そのものではなく、活動のあとに増える血流による信号の変化（BOLD）。
-- 短い活動のあと、信号は約 5 秒おくれて山になり、そのあと少し下がって（アンダーシュート）、20〜30 秒かけて元にもどる。
-- この形を血行動態応答関数（HRF）と呼ぶ。ここでは 2 つのガンマ関数の差の形 h(t) ∝ t⁵e^(−t)/5! − (1/6)·t¹⁵e^(−t)/15! を使う。
-- 課題のブロック（する／休む）と HRF のたたみこみで「予想される信号」を作り、ノイズ入りのデータに当てはめて（回帰）、
-- 活動の強さ β を推定する：y = β·x + 定数 + ゆっくりした変動 + ノイズ（一般線形モデル、最小 2 乗法）
-- MRI そのもののしくみ（磁気共鳴）はシリーズ 102。ここは信号の時間変化だけ。データはすべて合成
-- ↑↓ ノイズの大きさ　← → ブロックの長さ　N ノイズを引き直す　スペース はかり直す（1 枚ずつ）　R 最初から　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl')
import qualified Data.Vector.Unboxed as U
import Data.Int (Int32)
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

nScan, perScan :: Int
nScan = 240                                   -- ★ 撮像の枚数（1 秒に 1 枚、240 枚 = 4 分）
perScan = 10                                  -- 撮像 1 回 = たたみこみの刻み 10 個ぶん

dtC, ampTrue, drift :: Double
dtC = 0.1                                     -- たたみこみの時間の刻み [秒]
ampTrue = 1                                   -- ★ 本当の活動の強さ β [%]（信号の変化率）
drift = 0.5                                   -- ★ ゆっくりした変動（4 分で何 % ずれるか）

blocks, noiseSds :: [Double]
blocks = [2, 4, 8, 12, 20, 30]                -- ブロックの長さの候補 [秒]（する x 秒 → 休む x 秒）
noiseSds = [0.05, 0.1, 0.2, 0.4, 0.8, 1.6]    -- ノイズの標準偏差の候補 [%]

-- ---- モデル
-- 血行動態応答関数。面積が 1 になるように 5/6 で割る（長いブロックでは、信号がちょうど β に届く）。5! = 120、15! = 1307674368000
hrf :: Double -> Double
hrf t = if t > 0 then ((t ^ (5 :: Int) * e) / 120 - (t ^ (15 :: Int) * e) / 1307674368000 / 6) / (5 / 6) else 0
  where e = exp (negate t)

hrfPeak :: Double                             -- HRF の山の時刻 [秒]
hrfPeak = let ts = [ i2d k * 0.01 | k <- [0 .. 3000 :: Int] ] in at' ts (argMaxV (U.fromList (map hrf ts))) 0

boxcar :: Double -> Double -> Double          -- 休む → する → 休む → …（最初は休み）
boxcar blockSec t = if odd (floorI (t / blockSec + 1e-9)) then 1 else 0

convolveHrf :: Vec -> Vec                     -- u（刻み dtC）と HRF のたたみこみ：x[k] = Σ u[k − i]·h(i·dtC)·dtC
convolveHrf u = U.generate (U.length u) (\k -> let m = min (k + 1) nh in U.sum (U.zipWith (*) (U.slice (nh - m) m rev) (U.slice (k + 1 - m) m u)))
  where
    nh = 320                                  -- HRF は 32 秒まで
    rev = U.generate nh (\i -> hrf (i2d (nh - 1 - i) * dtC) * dtC)   -- 時間を逆にした HRF

regressor :: Double -> Int -> Vec             -- 予想される信号（撮像ごと、1 秒おき）
regressor blockSec n = U.generate n (\k -> ix x (k * perScan))
  where x = convolveHrf (U.generate (n * perScan) (\j -> boxcar blockSec (i2d j * dtC)))

makeData :: Vec -> Double -> Double -> Int -> Vec   -- データ = β·x + ゆっくりした変動（直線）+ ノイズ（白色。本物のノイズはもっと複雑）
makeData x amp sd seed = U.izipWith (\k v z -> amp * v + (drift * i2d k) / i2d (U.length x) + sd * z) x (whiteNoise (U.length x) (1300 + seed))

-- 当てはめの結果：[β′, 定数, 直線]、当てはめた線、残りのばらつき、β′ の標準誤差、β′ ÷ 標準誤差（大きいほど「たまたまではない」）
data Fit = Fit { fB, fPred :: !Vec, fSd, fSe, fRatio :: !Double }

glmFit :: Vec -> Vec -> Maybe Fit             -- 最小 2 乗法：説明変数は [x, 1, 時間]。正規方程式 (XᵀX)·b = Xᵀy を解く
glmFit x y = do
  let n = U.length x
      cols = [x, U.replicate n 1, U.generate n (\k -> i2d k / i2d n)]
      xtx = [ U.fromList (map (vecDot c) cols) | c <- cols ]
  b <- solveLin xtx (U.fromList (map (`vecDot` y) cols))
  iv <- solveLin xtx (U.fromList [1, 0, 0])
  let pr = mixV n (zip (U.toList b) cols)
      s2 = U.sum (U.map sq (U.zipWith (-) y pr)) / i2d (max 1 (n - 3))
      se = sqrt (max 0 (s2 * ix iv 0))
  pure (Fit b pr (sqrt s2) se (if se > 0 then ix b 0 / se else 1 / 0))

swing :: Vec -> Int -> Double                 -- 予想される信号のふれ幅（k0 番目からあと）
swing x k0 = let v = U.drop k0 x in maxV v - minV v

data World = World { wBlock, wNoise, wSeed, wShown :: !Int, wReg, wData :: !Vec, wFit :: !(Maybe Fit) }

remake :: World -> World                      -- 設定から、予想される信号とデータを作り直す
remake w = refit w { wReg = x, wData = makeData x ampTrue (at' noiseSds (wNoise w) 0.2) (wSeed w) }
  where x = regressor (at' blocks (wBlock w) 20) nScan

refit :: World -> World
refit w = w { wFit = fit }
  where !fit = if wShown w >= 12 then glmFit (U.take (wShown w) (wReg w)) (U.take (wShown w) (wData w)) else Nothing

world0 :: World
world0 = remake (World 4 2 1 nScan U.empty U.empty Nothing)

main :: IO ()
main = runSketch (sketch "99-13 BOLD response" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure world0
  , skStep  = \_ _ w -> pure (if wShown w < nScan then refit w { wShown = wShown w + 1 } else w)
  , skDraw  = draw
  , skEvent = event }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "BOLD, the blood signal that comes late: convolution of blocks and a response"
      "up/down: noise   left/right: block length   N: new noise   Space: measure again (scan by scan)   R: restart   S: save"
  -- 1 段目：課題（する = 1、休む = 0）
  , plotAxes g1 "" ("task blocks (" ++ showNum bs ++ " s off -> " ++ showNum bs ++ " s on)") [] [0, 1]
  , curveXY g1 orangeC 2 [ (t, boxcar bs t) | k <- [0 .. 2 * nScan], let t = i2d k / 2 ]
  -- 2 段目：予想される信号 x = ブロック ⊛ HRF
  , plotAxes g2 "" "predicted signal x (blocks convolved with the HRF, for an activity of 1 %)" [] [0, 1]
  , hLine g2 (col lineC) 1 0, drawCurve g2 lavC 2 ts (wReg w)
  -- 3 段目：データと当てはめ
  , plotAxes g3 "time [s] (1 scan per second)" "measured signal change [%] (dots) and the fitted line" [0, 60, 120, 180, 240] [-ym / 2, 0, ym]
  , hLine g3 (col lineC) 1 0
  , Color (col tealC) (Pictures [ circleAt (gX g3 t) (gY g3 v) 4 | (t, v) <- zip ts (U.toList (U.take (wShown w) (wData w))) ])
  , maybe Blank (drawCurve g3 inkC 2 ts . fPred) (wFit w)
  , legend (px + 12) (gy g3 + 16) [(tealC, "data (" ++ show (wShown w) ++ " scans)"), (inkC, "fit: b x + constant + straight line")]
  -- 右：HRF
  , plotAxes g4 "time after the activity [s]" "HRF: response to a brief activity" [0, 5, 10, 15, 20, 30] [0, 0.2]
  , hLine g4 (col lineC) 1 0
  , curveXY g4 lavC 2.5 [ (t, hrf t) | k <- [0 .. 300 :: Int], let t = i2d k / 10 ]
  , Color (col orangeC) (lineW 1.5 (gX g4 hrfPeak, gy g4 + 14) (gX g4 hrfPeak, gy g4 + gh g4))
  , note ("peak after " ++ fmtN hrfPeak 1 ++ " s") (gX g4 hrfPeak + 8) (gy g4 + 18) orangeC
  , note "undershoot" (gX g4 12) (gY g4 (-0.02) + 20) dimC
  -- 右下：推定の結果
  , note ("true strength b = " ++ fmtN ampTrue 2 ++ " % (of the model)") hx ty inkC
  , case wFit w of
      Just f -> Pictures
        [ noteS 16 ("fit: b = " ++ fmtN (ix (fB f) 0) 3 ++ " % +- " ++ fmtN (fSe f) 3 ++ " (error)") hx (ty + 28) orangeC
        , note ("b / std. error = " ++ fmtN (fRatio f) 1 ++ (if abs (fRatio f) < 2 then "  <- same as noise" else "")) hx (ty + 54) inkC
        , note ("rest " ++ fmtN (fSd f) 2 ++ " % (noise set to " ++ showNum (at' noiseSds (wNoise w) 0) ++ " %)") hx (ty + 78) dimC ]
      Nothing -> note "the fit starts after 12 scans" hx (ty + 28) dimC
  , note ("swing of the prediction " ++ fmtN (swing (wReg w) 40) 2 ++ " (block " ++ showNum bs ++ " s)") hx (ty + 112) inkC
  , notes hx (ty + 136) 20 dimC ["short blocks: smoothed by the slow HRF,", "small swing -> vague estimate"]
  , notes hx (ty + 186) 20 dimC ["more data -> smaller standard error", "synthetic data: white noise, linear drift"]
  , note ("noise seed " ++ show (wSeed w)) hx (ty + 236) dimC
  , drawSelfTest env selfTest ]
  where
    bs = at' blocks (wBlock w) 20
    px = 80
    gwid = min 700 (envW env - 520)
    n = i2d nScan
    ts = map i2d [0 .. nScan - 1]
    g1 = graph px 128 gwid 44 0 n (-0.1) 1.2
    g2 = graph px 222 gwid 90 0 n (-0.25) 1.2
    ym = i2d (ceilI (2.2 * U.foldl' (\m v -> max m (abs v)) 1.2 (wData w))) / 2
    g3 = graph px 362 gwid 290 0 n (-ym / 2) ym
    hx = px + gwid + 90
    g4 = graph hx 128 (max 240 (envW env - hx - 50)) 184 0 30 (-0.06) 0.24
    ty = 392

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just KU -> pure (remake w { wNoise = min (length noiseSds - 1) (wNoise w + 1) })
  Just KD -> pure (remake w { wNoise = max 0 (wNoise w - 1) })
  Just KR -> pure (remake w { wBlock = min (length blocks - 1) (wBlock w + 1) })
  Just KL -> pure (remake w { wBlock = max 0 (wBlock w - 1) })
  Just (KC 'n') -> pure (remake w { wSeed = wSeed w + 1 })
  Just (KC ' ') -> pure (refit w { wShown = 0 })
  Just (KC 'r') -> pure world0
  Just (KC 's') -> saveSvg "bold_response" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. ブロックが始まってから、予想される信号が上がりきるまで何秒かかる？ ブロックが終わってからは？
-- 2. ← でブロックを 2 秒にしよう。予想される信号のふれ幅と、β′ の標準誤差はどうなる？
-- 3. ↑ でノイズを 1.6 % にして、N で何度かノイズを引き直そう。β′ はどのくらいばらつく？ 標準誤差とくらべよう
-- 4. ★ nScan を 60（1 分）にすると、同じノイズでも推定はどのくらいあいまいになる？

-- ---- 自己テスト（合成データだけ）
selfTest :: [(String, Bool)]
selfTest =
  [ ("HRF の山は活動の 4〜6 秒後（" ++ fmtN hrfPeak 2 ++ " 秒）、そのあと 0 より下がる（" ++ fmtN mt 1 ++ " 秒で最小）、面積は 1（" ++ fmtN area 4 ++ "）", hrfPeak > 4 && hrfPeak < 6 && mn < 0 && mt > 10 && mt < 20 && near area 1 1e-3)
  , ("一瞬の活動（インパルス）と HRF のたたみこみは、HRF そのもの（3 秒おくれて始まる、誤差 1e-12 以内）", and [ near (ix ci (30 + i)) (hrf (i2d i * dtC)) 1e-12 | i <- [0 .. 299] ] && near (ix ci 20) 0 1e-15 && ix ci 80 > 0.1)
  , ("たたみこみは線形：2·a − 3·b のたたみこみ = 2·(a のたたみこみ) − 3·(b のたたみこみ)", and [ near (ix c3 j) (2 * ix c1 j - 3 * ix c2 j) 1e-9 | j <- [0 .. 599] ] && maxV c1 > 0.5)
  , ("ノイズなしのデータでは、当てはめが決めた値（β = 1.7、定数 0.4、直線 −0.9）を取りもどす（誤差 1e-9 以内）", near (coef 0 f0) 1.7 1e-9 && near (coef 1 f0) 0.4 1e-9 && near (coef 2 f0) (-0.9) 1e-9)
  , ("はじめの設定（ノイズ 0.2 %、240 枚）で β′ = " ++ fmtN (coef 0 f1) 3 ++ "（本当は 1、±5 % 以内）。種 30 通りの平均 " ++ fmtN (meanOf bs) 3 ++ "（±2 %）、いちばん外れても " ++ fmtN worst 3
    , abs (coef 0 f1 - 1) < 0.05 && abs (meanOf bs - 1) < 0.02 && worst < 0.15)
  , ("標準誤差の見積もり " ++ fmtN se1 3 ++ " は、決めたノイズから計算した値の ±25 % 以内。残りのばらつき " ++ fmtN sd1 3 ++ "（決めた値 0.2 の ±15 %）", abs (sd1 - 0.2) < 0.03 && se1 > 0.02 && se1 < 0.045)
  , ("2 秒のブロックのふれ幅（" ++ fmtN sw2 3 ++ "）は、20 秒のブロック（" ++ fmtN sw20 2 ++ "）の 1/5 未満", sw2 < 0.2 * sw20 && sw20 > 0.9 && sw20 < 1.3)
  , ("同じ種なら同じデータ（1e-6 に丸めたハッシュが一致）、ちがう種ならちがう", mk 4 == mk 4 && mk 4 /= mk 5) ]
  where
    ts = U.fromList (takeWhile (< 40) (iterate (+ 0.01) 0))
    tail' = U.map hrf ts
    area = 0.01 * U.sum tail'
    mn = minV tail'
    mt = ix ts (argMaxV (U.map negate tail'))
    ci = convolveHrf (U.generate 400 (\i -> if i == 30 then 1 / dtC else 0))
    u1 = U.generate 600 (\j -> boxcar 8 (i2d j * dtC))
    u2 = U.generate 600 (\j -> boxcar 3 (i2d j * dtC))
    (c1, c2, c3) = (convolveHrf u1, convolveHrf u2, convolveHrf (U.zipWith (\a b -> 2 * a - 3 * b) u1 u2))
    x = regressor 20 nScan
    f0 = glmFit x (U.imap (\k v -> 1.7 * v + 0.4 - (0.9 * i2d k) / i2d nScan) x)
    coef i = maybe (0 / 0) (\f -> ix (fB f) i)
    f1 = glmFit x (makeData x ampTrue 0.2 1)
    (se1, sd1) = maybe (0 / 0, 0 / 0) (\f -> (fSe f, fSd f)) f1
    bs = [ coef 0 (glmFit x (makeData x ampTrue 0.2 s)) | s <- [1 .. 30] ]
    worst = maximum (0 : [ abs (b - ampTrue) | b <- bs ])
    sw20 = swing x 40
    sw2 = swing (regressor 2 nScan) 40
    mk s = intHash [makeData x 1 0.2 s]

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

lavC :: RGB
lavC = (178, 160, 255)

orangeC :: RGB
orangeC = (255, 160, 88)

tealC :: RGB
tealC = (104, 204, 222)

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

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else foldl' (+) 0 xs / i2d (length xs)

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

whiteNoise :: Int -> Int -> U.Vector Double   -- 平均 0・分散 1 の白色雑音（n 点、種 seed）
whiteNoise n seed = U.generate n (gaussAt (seedOf seed))

-- ---- 統計の小さな道具
vecDot :: Vec -> Vec -> Double
vecDot a b = U.foldl' (+) 0 (U.zipWith (*) a b)

-- ---- 合成の脳波：リズム = 白色ノイズを共振するバイカッド（帯域通過）に通したもの。背景 = 1/f に近いノイズ（本物の記録は使わない。単位は µV）
-- 何倍かして足し合わせる（列の長さは同じ）
mixV :: Int -> [(Double, Vec)] -> Vec
mixV n = foldl' (\s (k, v) -> U.zipWith (\a b -> a + k * b) s v) (U.replicate n 0)

-- ---- 小さな線形代数（行列は「行の列」のリスト）
type Mat = [Vec]

-- a·x = b を解く（ガウスの消去法、部分ピボット選択）。解けないときは Nothing
solveLin :: Mat -> Vec -> Maybe Vec
solveLin a0 v0 = down 0 (zipWith U.snoc a0 (U.toList v0)) []
  where
    n = length a0
    down c rows done
      | c >= n = Just (up (n - 1) done U.empty)
      | otherwise = case pick c rows of
          Just (p, rest) | abs (ix p c) > 1e-300 -> down (c + 1) [ let f = ix r c / ix p c in if f == 0 then r else U.imap (\k v -> if k >= c then v - f * ix p k else v) r | r <- rest ] (p : done)
          _ -> Nothing
    -- c 列目がいちばん大きい行をえらび、のこりの行と分ける（いちばん上の行と入れかえる）
    pick _ [] = Nothing
    pick c rows@(r0 : rs) =
      let k = argMaxV (U.fromList [ abs (ix r c) | r <- rows ])
          p = at' rows k r0
      in Just (p, if k == 0 then rs else [ if i == k then r0 else r | (i, r) <- zip [1 ..] rs ])
    -- 下の行から順に代入（xs は r+1 番目から後ろの答え）
    up _ [] xs = xs
    up r (p : ps) xs = up (r - 1) ps (U.cons ((ix p n - U.sum (U.imap (\k x -> ix p (r + 1 + k) * x) xs)) / ix p r) xs)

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
