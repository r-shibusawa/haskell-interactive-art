-- ============================================
-- 12 集団で表す ─ 好みの方向がちがう N 個の細胞のスパイク数から、もとの方向を読み出す（復号）。
-- 細胞 i の発火の速さ：r_i = b + a·cos(θ − θ_i)（好みの方向 θ_i は 360° を N 等分）。T 秒間のスパイク数 n_i はポアソン分布。
-- 集団ベクトル：各細胞の好みの方向の矢印を、スパイク数 n_i 倍して全部足す。その和の向きが、読み出した方向。
-- （サルの運動野の細胞で、腕を動かす方向をこの方法で読み出した報告が 1986 年にある：ゲオルゴポウロスら）
-- 誤差の目安は √(2b / (N·T)) / a [rad]。N や T を 4 倍にすると、誤差はおよそ半分。
-- マウス 本当の方向（円の中心から見た向き。動かすまでは自動で回る）　↑↓ 細胞の数 N　← → 観測時間 T　N キー 新しい種　スペース 止める　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Control.Monad.ST (runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.Fixed (mod')
import Data.List (foldl')
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Int (Int32)
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

base12, amp12 :: Double                       -- ★ b, a [Hz]（b ≥ a なので発火の速さは負にならない）
base12 = 20
amp12 = 15

nList12 :: [Int]                              -- 細胞の数の候補
nList12 = [4, 8, 16, 32, 64, 128]

tList12 :: [Double]                           -- 観測時間の候補 [s]
tList12 = [0.1, 0.25, 0.5, 1, 2]

mc12 :: Int                                   -- ★ 誤差のグラフ 1 点あたりの試行の数
mc12 = 300

prefDir :: Int -> Int -> Double               -- 細胞 i の好みの方向 [°]
prefDir i n = (360 * i2d i) / i2d n

cellRate :: Double -> Int -> Int -> Double    -- 方向 th のときの細胞 i の発火の速さ [Hz]
cellRate th n i = base12 + amp12 * cos (((th - prefDir i n) * pi) / 180)

data Draw = Draw !Int !Word32                 -- 引いた数と、乱数の次の状態

-- 平均 mu のポアソン分布の数（一様乱数をかけていき、e^(−mu) を下回るまでの回数）
poissonCount :: Double -> Word32 -> Draw
poissonCount mu s0 = go (uniAt s0 0) 0 (s0 + rngStep)
  where
    lim = exp (negate mu)
    go !p !k !s | p > lim && k < 2000 = go (p * uniAt s 0) (k + 1) (s + rngStep)
                | otherwise = Draw k s

-- N 個の細胞のスパイク数（乱数の状態を受けとり、次の状態も返す）
sampleCounts :: Double -> Int -> Double -> Word32 -> (U.Vector Double, Word32)
sampleCounts th n tObs s0 = runST $ do
  o <- M.new n
  let go !i !s | i >= n = pure s
               | otherwise = do
                   let Draw k s1 = poissonCount (cellRate th n i * tObs) s
                   M.unsafeWrite o i (i2d k)
                   go (i + 1) s1
  s <- go 0 s0
  v <- U.unsafeFreeze o
  pure (v, s)

popVector :: U.Vector Double -> Double        -- 集団ベクトルの向き [°]（0〜360）
popVector cs = ((atan2 y x * 180) / pi + 360) `mod'` 360
  where
    n = U.length cs
    ang i = (prefDir i n * pi) / 180
    x = U.sum (U.imap (\i c -> c * cos (ang i)) cs)
    y = U.sum (U.imap (\i c -> c * sin (ang i)) cs)

angDiff :: Double -> Double -> Double         -- 角度の差（−180〜180°）
angDiff a b = ((a - b + 540) `mod'` 360) - 180

-- 方向も毎回変えて、誤差の絶対値の平均と 2 乗平均の平方根 [°]
meanAbsError :: Int -> Double -> Int -> Int -> (Double, Double)
meanAbsError n tObs trials seed = go 0 (seedOf seed) 0 0
  where
    go !k !s !a !b
      | k >= trials = (a / i2d trials, sqrt (b / i2d trials))
      | otherwise =
          let th = uniAt s 0 * 360
              (cs, s1) = sampleCounts th n tObs (s + rngStep)
              e = angDiff (popVector cs) th
          in go (k + 1) s1 (a + abs e) (b + e * e)

theoryRms :: Int -> Double -> Double          -- 誤差が小さいときの目安 [°]
theoryRms n tObs = (sqrt ((2 * base12) / (i2d n * tObs)) / amp12) * (180 / pi)

data World = World { wN, wT, wSeed :: !Int, wTruth :: !Double, wMoved, wRun :: !Bool, wRng :: !Word32, wCounts :: !(U.Vector Double), wDec :: !Double, wTrial :: !Int, wCurve :: [Double] }

nOf :: World -> Int
nOf w = at' nList12 (wN w) 16

tOf :: World -> Double
tOf w = at' tList12 (wT w) 0.5

newTrial :: World -> World                    -- 新しい観測 1 回
newTrial w = w { wCounts = cs, wRng = s, wDec = popVector cs, wTrial = wTrial w + 1 }
  where (cs, s) = sampleCounts (wTruth w) (nOf w) (tOf w) (wRng w)

start12 :: World
start12 = newTrial (World 2 2 1 60 False True (seedOf 1201) U.empty 0 0 [])

main :: IO ()
main = runSketch (sketch "98-12 Population code" start12)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure start12
  , skStep  = \env _ w -> pure (curveStep (observe env w))
  , skDraw  = draw
  , skEvent = event }

ringPos :: Env -> (Float, Float, Float)       -- 細胞の輪の中心と半径
ringPos env = (envW env * 0.26, envH env * 0.5 + 20, min (envW env * 0.2) (envH env * 0.3) * 0.95)

observe :: Env -> World -> World              -- 本当の方向を動かし、20 フレームごとに新しい観測
observe env w
  | not (wRun w) = w
  | envFrame env `mod` 20 == 0 = newTrial w1
  | otherwise = w1
  where
    w1 = w { wTruth = if wMoved w then ((atan2 (realToFrac (cy - my)) (realToFrac (mx - cx)) * 180) / pi + 360) `mod'` 360 else (i2d (envFrame env) * 0.25) `mod'` 360 }
    (mx, my) = mouseXY env
    (cx, cy, _) = ringPos env

curveStep :: World -> World                   -- 誤差のグラフは 1 フレームに 1 点ずつ計算
curveStep w = case drop k nList12 of
  (m : _) -> let e = snd (meanAbsError m (tOf w) mc12 (5000 + wSeed w * 100 + k)) in e `seq` w { wCurve = wCurve w ++ [e] }
  [] -> w
  where k = length (wCurve w)

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Population code: read the direction from the spike counts of N cells"
      "mouse: true direction    Up / Down: number of cells N    Left / Right: observation time T    N: new seed    Space: stop / go    S: save"
  -- 左：細胞の輪。線の長さ = スパイク数
  , Color (col lineC) (ringAt cx cy (2 * rad) 1)
  , Color (col vioC) (Pictures (concat [ [lineW (if n > 64 then 2 else 3) (at2 a rad) (at2 a (rad + len)), uncurry circleAt (at2 a rad) (if n > 64 then 4 else 7)]
                                       | (i, c) <- zip [0 ..] (U.toList (wCounts w)), let a = prefDir i (U.length (wCounts w)), let len = d2f (clampv (c / top) 0 1) * rad * 0.55 ]))
  , hand cyaC (wTruth w) 0.9
  , hand yelC (wDec w) 0.75
  , legend 30 108 [(cyaC, "true direction " ++ fmtN (wTruth w) 0 ++ " deg"), (yelC, "decoded " ++ fmtN (wDec w) 0 ++ " deg"), (vioC, "cells (length = count)")]
  , noteS 16 ("error now " ++ fmtN (angDiff (wDec w) (wTruth w)) 1 ++ " deg") 30 182 inkC
  , note ("N = " ++ show n ++ " cells   T = " ++ showNum tObs ++ " s   " ++ showNum (U.sum (wCounts w)) ++ " spikes   observation " ++ show (wTrial w) ++ (if wRun w then "" else " (stopped)")) 30 (envH env - 38) inkC
  , note ("r_i = " ++ showNum base12 ++ " + " ++ showNum amp12 ++ " cos(theta - theta_i) Hz, counts are Poisson, seed " ++ show (wSeed w)) 30 (envH env - 14) dimC
  -- 右：誤差と細胞の数（両対数）
  , plotAxes g "number of cells N (power of 2)" "error, RMS (deg), as a power of 10" [ i2d k | k <- [2 .. 7 :: Int] ] [0, 0.5 .. 2]
  , curveXY g cyaC 1.5 [ (x, logBase 10 (theoryRms m tObs)) | (x, m) <- zip xs nList12 ]
  , curveXY g yelC 2.5 pts
  , Pictures [ dotAt g (if i == wN w then magC else yelC) (if i == wN w then 12 else 8) x y | (i, (x, y)) <- zip [0 ..] pts ]
  , legend (gx g + gw g - 284) (gy g + 18) [(yelC, "measured (" ++ show mc12 ++ " trials)"), (cyaC, "estimate sqrt(2b/(N T))/a")]
  , noteS 15 ("error at N = " ++ show n ++ ", T = " ++ showNum tObs ++ " s") (gx g) ty inkC
  , noteS 15 ("measured " ++ (if wN w < length (wCurve w) then fmtN (at' (wCurve w) (wN w) 0) 1 ++ " deg" else "...") ++ ", estimate " ++ fmtN (theoryRms n tObs) 1 ++ " deg") (gx g) (ty + 23) inkC
  , notes (gx g) (ty + 52) 21 dimC
      [ "4 times N (or T): about half the error (slope -1/2)"
      , "single cells are unreliable; many cells are accurate"
      , "small N and short T: the estimate (for small", "errors) no longer fits" ]
  , drawSelfTest env selfTest ]
  where
    n = nOf w
    tObs = tOf w
    (cx, cy, rad) = ringPos env
    top = max 1 ((base12 + amp12) * tObs * 1.6)
    at2 deg r = (cx + r * d2f (cos (deg * pi / 180)), cy - r * d2f (sin (deg * pi / 180)))
    hand c deg f = Color (col c) (Pictures [lineW 3 (cx, cy) (at2 deg (rad * f)), uncurry circleAt (at2 deg (rad * f)) 10])
    g = G (envW env * 0.56 + 40) 150 (envW env * 0.44 - 100) (envH env * 0.5) 2 7 0 2
    xs = map (logBase 2 . i2d) nList12
    pts = zip xs (map (logBase 10 . max 1e-3) (wCurve w))
    ty = gy g + gh g + 62

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventMotion _ -> pure w { wMoved = True }
  _ -> case keyOf ev of
    Just KU -> pure (newTrial w { wN = min (length nList12 - 1) (wN w + 1) })
    Just KD -> pure (newTrial w { wN = max 0 (wN w - 1) })
    Just KR -> pure (newTrial w { wT = min (length tList12 - 1) (wT w + 1), wCurve = [] })
    Just KL -> pure (newTrial w { wT = max 0 (wT w - 1), wCurve = [] })
    Just (KC 'n') -> let s = wSeed w + 1 in pure (newTrial w { wSeed = s, wRng = seedOf (1200 + s), wCurve = [] })
    Just (KC ' ') -> pure w { wRun = not (wRun w) }
    Just (KC 's') -> saveSvg "population_code" env (draw env w) >> pure w
    _ -> pure w

-- ---------- やってみよう ----------
-- 1. ↓ で N = 4 に。黄色の矢印（読み出し）はどれくらいふらつく？ ↑ で N = 128 にすると？
-- 2. ← で T = 0.1 秒に。スパイクが少ないと、読み出しはどうなる？
-- 3. 右のグラフで、N が 4 倍になると誤差は何分の 1？ 目安の式と合っている？
-- 4. ★ base12 を 40 にする（方向に関係ない発火が増える）と、誤差は増える？ 減る？ 式の b を見て予想してから試そう
-- 5. ★ amp12 を 5 にする（方向による差が小さい）と？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("ノイズがなければ（スパイク数 = 発火の速さそのもの）、集団ベクトルは本当の方向とぴったり同じ（N = 3、8、64）", and [ abs (angDiff (popVector (rates th n)) th) <= 1e-9 | n <- [3, 8, 64], th <- [0, 37.5, 181, 300] ])
  , ("発火の速さは負にならず、いちばん速い細胞の好みの方向は刺激の方向", U.all (>= 0) (rates 123 64) && near (ix (rates 90 8) 2) (base12 + amp12) 1e-9)
  , ("角度の差は −180〜180° に折り返す（350° と 10° の差は −20°）", angDiff 350 10 == -20 && angDiff 10 350 == 20 && angDiff 90 90 == 0)
  , ("N = 8 → 64 で誤差の平均が 1.8 倍以上小さくなる（" ++ fmtN e8 2 ++ "° → " ++ fmtN e64 2 ++ "°、目安は √8 ≈ 2.8 倍）", e8 > 1.8 * e64 && e64 > 0)
  , ("T = 0.25 → 2 秒でも誤差の平均が 1.8 倍以上小さくなる（" ++ fmtN ta 2 ++ "° → " ++ fmtN tb 2 ++ "°）", ta > 1.8 * tb && tb > 0)
  , ("N = 64、T = 1 秒の誤差は目安 √(2b/(N·T))/a と ± 25% で合う（" ++ fmtN r64 2 ++ "° と " ++ fmtN th64 2 ++ "°）", abs (r64 / th64 - 1) < 0.25)
  , ("ポアソン分布の数：平均 10 ± 0.3、分散 / 平均 = 1 ± 0.15（4000 個）", length pc == 4000 && near (meanOf pc) 10 0.3 && near (varOf pc / meanOf pc) 1 0.15)
  , ("同じ種なら同じスパイク数、ちがう種ならちがう", hash 31 == hash 31 && hash 31 /= hash 32) ]
  where
    rates th n = U.generate n (cellRate th n)
    e8 = fst (meanAbsError 8 0.5 400 11)
    e64 = fst (meanAbsError 64 0.5 400 12)
    ta = fst (meanAbsError 16 0.25 400 13)
    tb = fst (meanAbsError 16 2 400 14)
    r64 = snd (meanAbsError 64 1 600 15)
    th64 = theoryRms 64 1
    pc = go (4000 :: Int) (seedOf 21)
    go 0 _ = []
    go k s = let Draw c s1 = poissonCount 10 s in i2d c : go (k - 1) s1
    hash sd = intHash [fst (sampleCounts 50 32 1 (seedOf sd))]

-- ==================================================
-- ここから下は「神経の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（暗室のオシロスコープ：黄色の波形、水色の補助線、白っぽい文字）
type RGB = (Float, Float, Float)

bgC :: RGB
bgC = (17, 13, 27)                            -- 背景（暗室）

inkC :: RGB
inkC = (238, 234, 224)                        -- 文字

yelC :: RGB
yelC = (255, 214, 64)

cyaC :: RGB
cyaC = (104, 218, 232)

magC :: RGB
magC = (244, 114, 168)

okC :: RGB
okC = (126, 224, 150)

badC :: RGB
badC = (255, 112, 92)

dimC :: RGB
dimC = (158, 152, 182)

panelC :: RGB
panelC = (27, 22, 41)

lineC :: RGB
lineC = (66, 58, 92)

vioC :: RGB
vioC = (168, 140, 255)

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

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else foldl' (+) 0 xs / i2d (length xs)

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

-- 配列の i 番目（なければ 0）
ix :: U.Vector Double -> Int -> Double
ix v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

-- 数を書く（小数 d 桁。"-0.00" は "0.00" に。負の符号は −。画面では ASCII の - になる）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "−" else "") ++ (if d > 0 then ip ++ "." ++ fp else ip)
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

varOf :: [Double] -> Double                   -- 分散（空なら 0）
varOf xs = meanOf [ (x - m) * (x - m) | x <- xs ]
  where m = meanOf xs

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

-- ---- 値を 1e-6 に丸めた整数の列のハッシュ（FNV-1a 32 ビット）。同じ中身なら同じ数
intHash :: [U.Vector Double] -> Word32
intHash = foldl' (U.foldl' byte4) 0x811c9dc5
  where byte4 h v = let q = fromIntegral (fromIntegral (jsRound (v * 1e6)) :: Int32) :: Word32
                    in foldl' (\g k -> (g `xor` ((q `shiftR` (8 * k)) .&. 255)) * 16777619) h [0 .. 3]

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

unitPos :: Double -> Double -> Double -> Float
unitPos v a b = d2f (clampv ((v - a) / (b - a)) (-0.01) 1.01)

gX, gY :: G -> Double -> Float
gX g v = gx g + unitPos v (gx0 g) (gx1 g) * gw g
gY g v = gy g + gh g - unitPos v (gy0 g) (gy1 g) * gh g

-- 枠・目もりの線・数字・軸の名前（単位つき）
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures
  [ Color (col panelC) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Pictures [ vLine g (colA 110 lineC) 1 v | v <- xt ]
  , Pictures [ hLine g (colA 110 lineC) 1 v | v <- yt ]
  , Color (col lineC) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , Pictures [ sayC (tick v) (gX g v) (gy g + gh g + 19) 14 (col dimC) | v <- xt ]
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

ringAt :: Float -> Float -> Float -> Float -> Picture   -- 直径 d、太さ wt の輪
ringAt x y d wt = Translate x y (ring (max 0 d / 2) wt)

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

mouseXY :: Env -> (Float, Float)              -- マウスの位置（p5.js の mouseX, mouseY）
mouseXY env = let (mx, my) = envMouse env in (mx + envW env / 2, envH env / 2 - my)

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
