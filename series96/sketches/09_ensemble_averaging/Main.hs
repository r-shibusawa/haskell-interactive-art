-- ============================================
-- 09 加算平均 ─ 刺激（音や光）のあとに脳波に出る小さな応答（数 µV）は、背景の脳波（ここでは 20 µV RMS の雑音）に埋もれて 1 回では見えない。
-- 刺激の時刻をそろえて N 回ぶん足して平均すると、毎回同じ形の応答は残り、毎回ばらばらの雑音は 1/√N に小さくなる（64 回で 1/8）。
-- 応答も雑音も模型（応答 = 3 つの山の和、雑音 = 30 Hz までの種つき乱数）。fs = 1000 Hz、1 回 = 刺激の 100 ms 前から 500 ms 後まで
-- スペース 止める／動かす　← → 速さ　J 刺激の時刻のずれ（ジッタ）　R 最初から　N 新しい雑音　S 画面を保存（SVG）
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

fs09, sigma09, jit09 :: Double
fs09 = 1000                                   -- ★ サンプリング周波数（Hz）
sigma09 = 20                                  -- ★ 背景の雑音の RMS（µV）
jit09 = 30                                    -- ★ ジッタの標準偏差（ms）

len09, pre09, nMax09 :: Int
len09 = 600                                   -- ★ 1 回の長さ（点）
pre09 = 100                                   -- ★ 刺激より前の長さ（点）
nMax09 = 512                                  -- ★ 足す回数の上限

speeds09 :: [Double]                          -- ★ 1 秒に足す回数
speeds09 = [2, 8, 32, 128]

data World = World
  { wBg :: !(U.Vector Double), wShift :: !(U.Vector Int), wAvg, wCur :: !(U.Vector Double), wN :: !Int, wHist :: !(U.Vector Double)
  , wSeed :: !Int, wJit, wRun :: !Bool, wSpd :: !Int, wAcc :: !Double }

world0 :: World
world0 = fresh09 (World U.empty U.empty U.empty U.empty 0 U.empty 9 False True 1 0)

main :: IO ()
main = runSketch (sketch "96-09 Ensemble averaging" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure world0
  , skStep  = \_ dt w -> pure (if wRun w then grow (8 :: Int) w { wAcc = wAcc w + speedOf w * min (realToFrac dt) 0.1 } else w)
  , skDraw  = draw
  , skEvent = event }
  where grow k w | k > 0 && wAcc w >= 1 = grow (k - 1) (addTrial09 w) { wAcc = wAcc w - 1 }
                 | otherwise = w { wAcc = if wAcc w > 8 then 0 else wAcc w }

speedOf :: World -> Double
speedOf w = at' speeds09 (wSpd w) 8

-- 本当の応答（模型、µV）：100 ms に −4、180 ms に +6、300 ms に +8 の山
resp09 :: U.Vector Double
resp09 = U.generate len09 (\i -> let t = i2d (i - pre09) in -4 * bump t 100 18 + 6 * bump t 180 25 + 8 * bump t 300 45)
  where bump t c s = exp (-0.5 * ((t - c) / s) ^ (2 :: Int))

-- 背景（RMS = 1）。nT 回ぶんをつなげて作る
background09 :: Int -> Int -> U.Vector Double
background09 seed nT = unitRms (bqRun (bqMake LP fs09 30 (sqrt 0.5)) (whiteNoise (nT * len09) seed))

-- 回ごとの刺激の時刻のずれ（点）
shifts09 :: Int -> Int -> Double -> U.Vector Int
shifts09 seed nT sd = U.map (\z -> jsRound (sd * clampv z (-2.5) 2.5)) (whiteNoise nT (seed + 500))

-- k 回目の記録 = 応答（sh 点ずれる）+ 背景 × sigma09
trial09 :: U.Vector Double -> Int -> Int -> U.Vector Double
trial09 bg k sh = U.generate len09 (\i -> ix resp09 (i - sh) + sigma09 * U.unsafeIndex bg (k * len09 + i))

-- k0 回目から n 回ぶんの平均
meanTrials :: U.Vector Double -> Int -> Int -> (Int -> Int) -> U.Vector Double
meanTrials bg k0 n sh = foldl' (\a k -> U.zipWith (\s x -> s + x / i2d n) a (trial09 bg k (sh k))) (U.replicate len09 0) [k0 .. k0 + n - 1]

diffRms :: U.Vector Double -> U.Vector Double -> Double
diffRms a b = rmsOf (U.zipWith (-) a b)

fresh09 :: World -> World                     -- 新しい雑音で最初から
fresh09 w = restart09 w { wBg = background09 (wSeed w) nMax09, wShift = shifts09 (wSeed w) nMax09 jit09 }

restart09 :: World -> World
restart09 w = w { wAvg = U.replicate len09 0, wCur = U.replicate len09 0, wN = 0, wHist = U.empty, wAcc = 0 }

addTrial09 :: World -> World                  -- 1 回ぶん足す：平均 ← 平均 + (今回 − 平均) / n
addTrial09 w
  | wN w >= nMax09 = w
  | otherwise = w { wCur = cur, wN = n, wAvg = avg, wHist = U.snoc (wHist w) (diffRms avg resp09) }
  where
    cur = trial09 (wBg w) (wN w) (if wJit w then wShift w U.! wN w else 0)
    n = wN w + 1
    avg = U.zipWith (\a x -> a + (x - a) / i2d n) (wAvg w) cur

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Ensemble averaging: average N aligned trials, and noise falls as 1/sqrt N"
      ("Space: stop / go    <- ->: speed = " ++ showNum (speedOf w) ++ " trials / s    J: stimulus jitter = " ++ (if wJit w then "+- " ++ showNum jit09 ++ " ms (model)" else "off")
        ++ "    R: restart    N: new noise    S: save    fs = " ++ showNum fs09 ++ " Hz")
  , plotAxes gA "time from the stimulus (ms)" "one trial now (uV): the response is buried in noise" tk [-50, 0, 50]
  , plotAxes gB "time from the stimulus (ms)" ("average of N = " ++ show n ++ " trials (uV, 5 x taller)   grey = true response") tk [-10, -5, 0, 5, 10]
  , vLine gA (col amberC) 1 0, vLine gB (col amberC) 1 0
  , note "stimulus" (gX gA 0 + 4) (gy gA + 16) amberC
  , if n > 0 then Pictures [drawTrace gA (wCur w) cyanC 1.2 0 len09 1 tPre, drawTrace gA resp09 dimC 1.2 0 len09 1 tPre] else Blank
  , drawTrace gB resp09 dimC 2 0 len09 1 tPre
  , if n > 0 then drawTrace gB (wAvg w) greenC 2 0 len09 1 tPre else Blank
  -- 右：残った雑音と N（両対数）
  , plotAxes gN "number of trials N (log)" "RMS of average - true (uV, log)" [1, 4, 16, 64, 256] [1, 2.5, 5, 10, 20]
  , curveXY gN amberC 1.5 [ (k, sigma09 / sqrt k) | k <- [1, i2d nMax09] ]
  , curveXY gN greenC 2 (zip [1 ..] (U.toList (wHist w)))
  , if n > 0 then dotAt gN greenC 9 (i2d n) res else Blank
  , legend 1000 145 [(amberC, "sigma / sqrt N"), (greenC, "measured")]
  -- 数字
  , noteS 15 ("trials N = " ++ show n ++ (if n >= nMax09 then " (limit; R restarts)" else "")) tx ty inkC
  , noteS 15 ("noise left (RMS) " ++ (if n > 0 then fmtN res 2 else "-") ++ " uV") tx (ty + 28) greenC
  , note ("theory " ++ showNum sigma09 ++ " / sqrt " ++ show n ++ " = " ++ (if n > 0 then fmtN (sigma09 / sqrt (i2d n)) 2 else "-") ++ " uV") tx (ty + 54) amberC
  , notes tx (ty + 80) 20 inkC
      [ "better than one trial (" ++ showNum sigma09 ++ " uV) by"
      , (if n > 0 then fmtN (20 * log10 (sigma09 / res)) 1 ++ " dB (theory 10 log10 N = " ++ fmtN (10 * log10 (i2d n)) 1 ++ " dB)" else "-") ]
  , notes tx (ty + 130) 20 dimC
      [ "The response peak is 8 uV. To reach 2 uV of"
      , "noise: (20 / 2)^2 = 100 trials; half of that,"
      , "1 uV, needs 4 times more: 400 trials." ]
  , if wJit w then notes 70 720 20 roseC ["When the stimulus time jitters, the response itself is blurred and gets lower -> the remainder stops following 1/sqrt N."]
    else notes 70 720 20 dimC ["It works when the response has the same shape and timing every time and the noise is unrelated between trials."]
  , note "Evoked potentials (brainstem responses, P300 ...) are measured this way, with tens to thousands of trials." 70 742 dimC
  , drawSelfTest env selfTest ]
  where
    n = wN w
    tk = [-100, 0 .. 500]
    tPre = negate (i2d pre09)
    gA = graph 70 125 640 170 tPre (i2d (len09 - pre09)) (-70) 70
    gB = graph 70 380 640 280 tPre (i2d (len09 - pre09)) (-14) 14
    gN = logX (logY (graph 800 125 420 300 1 (i2d nMax09) 0.5 40))
    res = ix (wHist w) (U.length (wHist w) - 1)
    tx = 800
    ty = 496

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just (KC ' ') -> pure w { wRun = not (wRun w) }
  Just KR -> pure w { wSpd = min (length speeds09 - 1) (wSpd w + 1) }
  Just KL -> pure w { wSpd = max 0 (wSpd w - 1) }
  Just (KC 'j') -> pure (restart09 w { wJit = not (wJit w) })
  Just (KC 'r') -> pure (restart09 w)
  Just (KC 'n') -> pure (fresh09 w { wSeed = wSeed w + 1 })
  Just (KC 's') -> saveSvg "ensemble_averaging" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. N = 1、4、16、64、256 のとき、平均の波形の中に本当の応答（うすい線）は見える？ 何回めから山が 3 つ数えられる？
-- 2. 緑の線は理論の線（こはく色）のまわりをゆれながら下がる。N を 4 倍にすると雑音は何分の 1？
-- 3. J で刺激の時刻をずらそう。R でやり直して、300 ms の山の高さと、右のグラフの下がり方をくらべよう
-- 4. ★ sigma09 を 40 にすると、同じ雑音の大きさにするのに回数は何倍必要？ 予想してから確かめよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("1 回の記録の雑音は設定した " ++ showNum sigma09 ++ " µV RMS（± 1 %）", near single sigma09 0.2)
  , ("64 回の加算平均で雑音の RMS は 1/8 になる（測った比 " ++ fmtN r64 2 ++ "、8 ± 25 %。8 組の平均）", r64 > 6 && r64 < 10)
  , ("回数をさらに 4 倍（256 回）にすると、もう半分になる（比 " ++ fmtN r256 2 ++ "、2 ± 25 %）", r256 > 1.5 && r256 < 2.5)
  , ("雑音がなければ、平均は本当の応答そのもの（差 < 1e-9 µV）。応答の山は 300 ms に約 8 µV", diffRms (meanTrials zero 0 16 still) resp09 < 1e-9 && argMaxV resp09 == pre09 + 300 && near (ix resp09 (pre09 + 300)) 8 0.05)
  , ("1 回ずつ更新する式（平均 ← 平均 + (今回 − 平均) / n）= まとめて平均した値（40 回、差 < 1e-9）", diffRms running (meanTrials bg 0 40 still) < 1e-9)
  , ("刺激の時刻が ± 30 ms ずれると、平均した応答の山は低くなる（8 → " ++ fmtN pj 2 ++ " µV、7.5 未満で 5 より大きい）", U.length (U.filter (/= 0) sh) > 200 && pj < 7.5 && pj > 5)
  , ("同じ種なら同じ雑音（1e-6 に丸めたハッシュが一致）、ちがう種ならちがう雑音", intHash [background09 5 4] == intHash [background09 5 4] && intHash [background09 5 4] /= intHash [background09 6 4]) ]
  where
    bg = background09 77 512
    zero = U.replicate (512 * len09) 0
    still = const 0
    pooled m = sqrt (meanOf [ diffRms (meanTrials bg k0 m still) resp09 ^ (2 :: Int) | k0 <- [0, m .. 512 - m] ])
    single = pooled 1
    r64 = single / pooled 64
    r256 = pooled 64 / pooled 256
    running = foldl' (\a k -> U.zipWith (\s x -> s + (x - s) / i2d (k + 1)) a (trial09 bg k 0)) (U.replicate len09 0) [0 .. 39]
    sh = shifts09 77 512 jit09
    pj = U.maximum (meanTrials zero 0 256 (sh U.!))

-- ==================================================
-- ここから下は「生体信号の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（計測器の画面：暗い緑の地、蛍光の緑の波形、こはく色の合図）
type RGB = (Float, Float, Float)

bgC :: RGB
bgC = (9, 20, 16)                             -- 背景

inkC :: RGB
inkC = (228, 238, 231)                        -- 文字

greenC :: RGB
greenC = (84, 232, 142)

amberC :: RGB
amberC = (255, 186, 66)

cyanC :: RGB
cyanC = (102, 204, 238)

roseC :: RGB
roseC = (255, 112, 104)

dimC :: RGB
dimC = (146, 168, 156)

panelC :: RGB
panelC = (14, 30, 24)

lineC :: RGB
lineC = (44, 74, 62)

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

-- JavaScript の Math.round（.5 は大きいほうへ）
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

log10 :: Double -> Double
log10 v = logBase 10 v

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

-- ---- 2 次の IIR フィルタ（バイカッド）。係数は RBJ の式。y[n] = b0·x[n] + b1·x[n−1] + b2·x[n−2] − a1·y[n−1] − a2·y[n−2]
data BQ = BQ { b0, b1, b2, a1, a2 :: !Double }
data Kind = LP | HP | BP | Notch              -- ローパス、ハイパス、バンドパス（山の高さ 1）、ノッチ

bqMake :: Kind -> Double -> Double -> Double -> BQ
bqMake kind fs f0 q = BQ (n0 / d0) (n1 / d0) (n2 / d0) ((-2 * cw) / d0) ((1 - al) / d0)
  where
    w = (2 * pi * f0) / fs
    cw = cos w
    al = sin w / (2 * q)
    d0 = 1 + al
    (n0, n1, n2) = case kind of
      LP -> ((1 - cw) / 2, 1 - cw, (1 - cw) / 2)
      HP -> ((1 + cw) / 2, negate (1 + cw), (1 + cw) / 2)
      BP -> (al, 0, negate al)
      Notch -> (1, -2 * cw, 1)

data Delay = Delay !Int !Double !Double       -- 次の番号と、2 つの記憶

-- 1 サンプルずつ計算（転置直接形 II）。bqRun は 0 から、bqWarm は x[0] がずっと続いていたものとして始める
bqRun, bqWarm :: BQ -> U.Vector Double -> U.Vector Double
bqRun c = bqFrom c 0 0
bqWarm c x = bqFrom c z1 z2 x
  where
    x0 = ix x 0
    y0 = (b0 c + b1 c + b2 c) / (1 + a1 c + a2 c) * x0
    z1 = y0 - b0 c * x0
    z2 = z1 - b1 c * x0 + a1 c * y0

bqFrom :: BQ -> Double -> Double -> U.Vector Double -> U.Vector Double
bqFrom (BQ c0 c1 c2 d1 d2) s1 s2 x = U.unfoldrExactN (U.length x) step (Delay 0 s1 s2)
  where step (Delay i z1 z2) = let v = U.unsafeIndex x i
                                   o = c0 * v + z1
                               in (o, Delay (i + 1) (c1 * v - d1 * o + z2) (c2 * v - d2 * o))

-- ---- 大きさをはかる道具
rmsOf :: U.Vector Double -> Double
rmsOf a = if U.null a then 0 else sqrt (U.foldl' (\s v -> s + v * v) 0 a / i2d (U.length a))

unitRms :: U.Vector Double -> U.Vector Double      -- RMS = 1 にそろえる
unitRms a = let r = rmsOf a in if r > 0 then U.map (/ r) a else a

-- ---- 値を 1e-6 に丸めた整数の列のハッシュ（FNV-1a 32 ビット）。同じ中身なら同じ数
intHash :: [U.Vector Double] -> Word32
intHash = foldl' (U.foldl' byte4) 0x811c9dc5
  where byte4 h v = let q = fromIntegral (fromIntegral (jsRound (v * 1e6)) :: Int32) :: Word32
                    in foldl' (\g k -> (g `xor` ((q `shiftR` (8 * k)) .&. 255)) * 16777619) h [0 .. 3]

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1、横・たてを対数にするか
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double, glx, gly :: !Bool }

graph :: Float -> Float -> Float -> Float -> Double -> Double -> Double -> Double -> G
graph x y w h x0 x1 y0 y1 = G x y w h x0 x1 y0 y1 False False

logX, logY :: G -> G                          -- 横軸・たて軸を対数に
logX g = g { glx = True }
logY g = g { gly = True }

unitPos :: Bool -> Double -> Double -> Double -> Float
unitPos lg v a b = d2f (clampv (if lg then log (max v 1e-300 / a) / log (b / a) else (v - a) / (b - a)) (-0.02) 1.02)

gX, gY :: G -> Double -> Float
gX g v = gx g + unitPos (glx g) v (gx0 g) (gx1 g) * gw g
gY g v = gy g + gh g - unitPos (gly g) v (gy0 g) (gy1 g) * gh g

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

-- 波形：arr[i0 .. i0+n) を、時刻 t0 + k/fs の位置に。点が多いときは画面の 1 列ごとに最小と最大を描く（とがった山を落とさない）
drawTrace :: G -> U.Vector Double -> RGB -> Float -> Int -> Int -> Double -> Double -> Picture
drawTrace g arr c sw i0 n0 fs t0 = Color (col c) (polyline sw (go 0))
  where
    n = max 0 (min n0 (U.length arr - i0))
    per = max 1 (floor (i2f n / (gw g * 1.5))) :: Int
    go k | k >= n = []
         | per == 1 = (x, gY g (U.unsafeIndex arr (i0 + k))) : go (k + 1)
         | otherwise = (x, gY g lo) : (x, gY g hi) : go (k + per)
      where
        x = gX g (t0 + i2d k / fs)
        part = U.slice (i0 + k) (min per (n - k)) arr
        lo = U.foldl' min (1 / 0) part
        hi = U.foldl' max (-1 / 0) part

legend :: Float -> Float -> [(RGB, String)] -> Picture   -- 凡例：[(色, 名前)]
legend x y items = Pictures
  [ Pictures [Color (col c) (lineW 3 (x, yy) (x + 18, yy)), say s (x + 26) (yy + 6) 14 (col inkC)]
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
asciiText = concatMap (\c -> case c of { '∞' -> "inf"; '−' -> "-"; 'µ' -> "u"; _ -> [c] })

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

-- 左上の見出しと操作の説明（幅に合わせて単語の切れ目で折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [say t 30 36 20 (col inkC), notes 30 60 18 dimC (wrapText (envW env - 60) s)]

wrapText :: Float -> String -> [String]
wrapText w = go "" . words
  where
    go cur [] = [cur | not (null cur)]
    go cur (wd : ws)
      | null cur = go wd ws
      | textW (cur ++ " " ++ wd) 14 <= w = go (cur ++ " " ++ wd) ws
      | otherwise = cur : go wd ws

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
drawSelfTest env rs = say (selfTestLine rs) (envW env - 210) (envH env - 14) 14 (col (if all snd rs then greenC else roseC))
