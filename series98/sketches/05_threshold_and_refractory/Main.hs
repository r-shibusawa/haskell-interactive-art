-- ============================================
-- 05 しきい値・全か無か・不応期 ─ ホジキン–ハクスリーのモデル（04 と同じ式、RK4、きざみ 0.01 ms）に、短い刺激（0.5 ms）を入れる実験。
-- 上の実験：刺激を少しずつ強くする。弱いうちは小さな山だけ。ある強さ（しきい値）をこえると、突然スパイクが出る。
--           出たスパイクの高さは、刺激を強くしてもほとんど同じ（全か無か）。
-- 下の実験：1 発目のあと、間隔をあけて 2 発目の刺激を入れる。間隔が短いと 2 発目は出ない（不応期）。
--           Na⁺ のゲート h がまだ閉じていて、K⁺ のゲート n がまだ開いているから。強い刺激なら、少し早くから出る。
-- ↑↓ 上の実験の刺激の強さ　← → 下の実験の間隔　A 2 発目の強さ（しきい値の 1.5 倍 ⇄ 3 倍）　R もどす　S 画面を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Control.Monad.ST (runST)
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

pw05, t0P :: Double
pw05 = 0.5                                    -- ★ 刺激の長さ [ms]
t0P = 2                                       -- 1 発目の刺激の時刻 [ms]

jobs05 :: [(Double, Int)]                     -- ★ 下のグラフで調べる強さ（しきい値の何倍か）と間隔 [ms]（4 ms まではまだ 1 発目のスパイクの最中）
jobs05 = [ (mu, g) | mu <- [1.5, 3], g <- [5 .. 24] ]

-- 刺激 1 発（amp2 = 0）または 2 発
pulseRun :: Double -> Double -> Double -> Double -> Int -> Run
pulseRun amp1 gapMs amp2 = hhRun (\t -> (if t >= t0P && t < t0P + pw05 then amp1 else 0) + (if amp2 > 0 && t >= t0P + gapMs && t < t0P + gapMs + pw05 then amp2 else 0))

-- しきい値：スパイクが出る最小の強さを 2 分法で（0.001 µA/cm² まで）
thr05 :: Double
thr05 = go (17 :: Int) 0 100
  where go k lo hi | k == 0 = hi
                   | null (times (pulseRun mid 0 0 14 0)) = go (k - 1) mid hi
                   | otherwise = go (k - 1) lo mid
          where mid = (lo + hi) / 2

-- 2 発目の刺激のあとの V の最大（刺激が終わって 0.3 ms たってから数える）
secondPeak :: Int -> Double -> Double
secondPeak gap mult = maxV (U.drop k0 (trace (pulseRun (1.5 * thr05) g (mult * thr05) (t0P + g + 14) 1)))
  where g = i2d gap
        k0 = jsRound ((t0P + g + pw05 + 0.3) / hhDt)

-- 上の実験の 13 本（しきい値の 0.45〜1.65 倍。先に計算しておく）
family05 :: [(Double, U.Vector Double)]
family05 = [ (m, trace (pulseRun (m * thr05) 0 0 14 5)) | k <- [0 .. 12 :: Int], let m = 0.45 + 0.1 * i2d k ]

-- wOne・wTwo・wPeak2 = 今の設定での計算の結果（設定が変わったときだけ計算し直す）、wTodo = まだ計算していないグラフの点、wCurve = 計算できた点
data World = World { wAmp :: !Double, wGap :: !Int, wMult :: !Double, wOne, wTwo :: Run, wPeak2 :: !Double, wTodo :: [(Double, Int)], wCurve :: [(Double, (Double, Double))] }

setup05 :: Double -> Int -> Double -> World -> World
setup05 a g m w = w { wAmp = a, wGap = g, wMult = m, wOne = one, wTwo = two, wPeak2 = secondPeak g m }
  where one = if a == wAmp w then wOne w else pulseRun a 0 0 14 5
        two = if g == wGap w && m == wMult w then wTwo w else pulseRun (1.5 * thr05) (i2d g) (m * thr05) 40 5

amp05 :: Double                               -- 最初の強さ（しきい値の 0.9 倍くらい、0.5 きざみ）
amp05 = i2d (jsRound (thr05 * 0.9 * 2)) / 2

start05 :: World
start05 = setup05 amp05 8 1.5 (World 0 0 0 e e 0 jobs05 [])
  where e = Run [] 0 0 0 U.empty

main :: IO ()
main = runSketch (sketch "98-05 Threshold and refractory period" start05)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> foldr (seq . snd) (pure ()) family05 >> pure start05
  -- 下のグラフは 1 フレームに 3 点ずつ計算
  , skStep  = \_ _ w -> let (now, rest) = splitAt 3 (wTodo w)
                        in pure (if null now then w else w { wTodo = rest, wCurve = wCurve w ++ forcePts [ (mu, (i2d g, secondPeak g mu)) | (mu, g) <- now ] })
  , skDraw  = draw
  , skEvent = event }

forcePts :: [(Double, (Double, Double))] -> [(Double, (Double, Double))]
forcePts ps = foldr (\(_, (_, v)) r -> v `seq` r) () ps `seq` ps

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Threshold, all or none, refractory period"
      "Up / Down: strength (upper experiment)    Left / Right: interval (lower experiment)    A: strength of the 2nd pulse (1.5 / 3 x threshold)    R: reset    S: save"
  -- 上：刺激の強さを変える
  , plotAxes g1 "time (ms)" "membrane potential V (mV)" [0, 2 .. 14] volts
  , Pictures [ drawCurve g1 (if m >= 1 then (120, 104, 50) else (70, 96, 110)) 1 ms5 tr | (m, tr) <- family05 ]
  , drawCurve g1 yelC 2.5 ms5 (trace one)
  , pulseMark g1 cyaC t0P (max 3 (gX g1 (t0P + pw05) - gX g1 t0P)) 8
  , notes (gX g1 5.6) (gy g1 + 20) 20 (if fired then yelC else cyaC)
      [ fmtN (wAmp w) 1 ++ " uA/cm2 for " ++ showNum pw05 ++ " ms (" ++ fmtN rel 2 ++ " x thr.)"
      , (if fired then "spike! peak " else "no spike, peak ") ++ fmtN (vMax one) 1 ++ " mV" ]
  , plotAxes g2 "strength (threshold = 1)" "peak height (mV)" [0.5, 1, 1.5] volts
  , Pictures [ dotAt g2 (if m >= 1 then yelC else cyaC) 7 m (maxV tr) | (m, tr) <- family05 ]
  , Color (col inkC) (ringAt (gX g2 rel) (gY g2 (vMax one)) 15 1.5)
  , notes (gx g2 + 10) (gy g2 + 20) 20 dimC ["threshold " ++ fmtN thr05 2, "uA/cm2", "all or none"]
  -- 下：2 発の間隔を変える
  , plotAxes g3 "time (ms)" "membrane potential V (mV)" [0, 5 .. 40] volts
  , drawCurve g3 yelC 2.5 ms5 (trace two)
  , pulseMark g3 cyaC t0P 3 8
  , pulseMark g3 magC (t0P + i2d (wGap w)) 3 (if strong then 16 else 8)
  , notes (gX g3 13) (gy g3 + 20) 20 (if again then yelC else magC)
      [ "interval " ++ show (wGap w) ++ " ms, 2nd = " ++ showNum (wMult w) ++ " x thr."
      , if again then "2nd spike too (peak " ++ fmtN (wPeak2 w) 1 ++ " mV)" else "no 2nd spike (refractory)" ]
  , plotAxes g4 "interval between the 2 pulses (ms)" "height of the 2nd peak (mV)" [0, 5 .. 25] volts
  , Pictures [ curveXY g4 (if mu == wMult w then magC else (110, 70, 100)) (if mu == wMult w then 2.5 else 1.5) [ p | (m, p) <- wCurve w, m == mu ] | mu <- [1.5, 3] ]
  , Color (colA 120 lineC) (rectTL (gx g4) (gy g4) (gX g4 4.5 - gx g4) (gh g4))
  , notes (gx g4 + 6) (gy g4 + gh g4 - 32) 18 dimC ["1st", "spike"]
  , if wGap w >= 5 then Color (col inkC) (ringAt (gX g4 (i2d (wGap w))) (gY g4 (wPeak2 w)) 15 1.5) else Blank
  , sayR ("thick: " ++ showNum (wMult w) ++ " x   thin: " ++ (if strong then "1.5" else "3") ++ " x") (gx g4 + gw g4 - 6) (gy g4 + gh g4 - 10) 14 (col dimC)
  , note "right after a spike nothing works (absolute); then only a strong pulse does (relative refractory)" 30 (envH env - 14) dimC
  , drawSelfTest env selfTest ]
  where
    one = wOne w
    two = wTwo w
    fired = not (null (times one))
    again = length (times two) >= 2
    strong = wMult w > 2
    rel = wAmp w / thr05
    volts = [-80, -40, 0, 40]
    ms5 i = i2d (i * 5) * hhDt
    lw = envW env * 0.56 - 90
    rx = envW env * 0.56 + 70
    rw = envW env * 0.44 - 110
    top = 118
    gH = (envH env - top - 160) / 2
    y2 = top + gH + 66
    g1 = G 70 top lw gH 0 14 (-90) 60
    g2 = G rx top rw gH 0.3 1.7 (-90) 60
    g3 = G 70 y2 lw gH 0 40 (-90) 60
    g4 = G rx y2 rw gH 0 25 (-90) 60
    pulseMark g c t pw ph = Color (col c) (rectTL (gX g t) (gy g + gh g - ph) pw ph)

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just KU -> pure (setup05 (clampv (wAmp w + 0.5) 1 40) (wGap w) (wMult w) w)
  Just KD -> pure (setup05 (clampv (wAmp w - 0.5) 1 40) (wGap w) (wMult w) w)
  Just KR -> pure (setup05 (wAmp w) (min 24 (wGap w + 1)) (wMult w) w)
  Just KL -> pure (setup05 (wAmp w) (max 1 (wGap w - 1)) (wMult w) w)
  Just (KC 'a') -> pure (setup05 (wAmp w) (wGap w) (if wMult w > 2 then 1.5 else 3) w)
  Just (KC 'r') -> pure (setup05 amp05 8 1.5 w)
  Just (KC 's') -> saveSvg "threshold_and_refractory" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. ↑ を 1 回ずつ押す。スパイクが出るのは何 µA/cm² から？ その 1 つ手前とくらべて、山の高さは何 mV ちがう？
-- 2. しきい値のすぐ上では、スパイクが出るまでの時間が長く、山も少しだけ低い。なぜ？（待つあいだに h が閉じ、n が開きはじめる）
-- 3. → で間隔を広げていく。2 発目が出るのは何 ms から？ A で 3 倍にすると何 ms から？
-- 4. 下の右のグラフで、2 発目の山が 1 発目より低い間隔がある。なぜ低い？（h がもどりきっていない）
-- 5. 不応期があると、1 秒に出せるスパイクの数には上限がある。間隔 10 ms なら最大で何 Hz？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("しきい値（0.5 ms の刺激）は 5〜30 µA/cm² の中：" ++ fmtN thr05 2, thr05 > 5 && thr05 < 30)
  , ("しきい値の 0.9 倍ではスパイクなし（山 " ++ fmtN (vMax sub) 1 ++ " mV < −50）", n sub == 0 && vMax sub < -50)
  , ("1.05 倍と 1.5 倍ではスパイクが 1 発ずつ、山は +20 mV より高い", n just == 1 && n over == 1 && vMax just > 20 && vMax over > 20)
  , ("全か無か：1.05 倍と 1.5 倍の山の高さの差は 5 mV 以内（" ++ fmtN (vMax over - vMax just) 2 ++ " mV）", abs (vMax over - vMax just) < 5)
  , ("しきい値に近いほど、スパイクが出るまでが長い", headOr 0 (times just) > headOr 99 (times over) + 0.2)
  , ("1 発目の 2 ms あとの刺激では 2 発目は出ない（1.5 倍でも 3 倍でも）", n (pair 2 1.5 30) == 1 && n (pair 2 3 30) == 1)
  , ("20 ms あとなら 2 発目も出る（不応期は終わっている）", n far == 2 && lastOr 0 (times far) > t0P + 20)
  , ("12 ms あと：1.5 倍では出ないが、3 倍なら出る（相対不応期）", n (pair 12 1.5 40) == 1 && n (pair 12 3 40) == 2) ]
  where
    n = length . times
    single m = pulseRun (m * thr05) 0 0 14 0
    pair gap m tEnd = pulseRun (1.5 * thr05) gap (m * thr05) tEnd 0
    sub = single 0.9
    just = single 1.05
    over = single 1.5
    far = pair 20 1.5 45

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

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

lastOr :: a -> [a] -> a
lastOr d xs = if null xs then d else last xs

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

-- 配列の最大（空なら −1e9）
maxV :: U.Vector Double -> Double
maxV = U.foldl' max (-1e9)

-- ---- ホジキン–ハクスリーのモデル（1952 年のヤリイカの巨大軸索の値。静止 ≈ −65 mV になる今の符号の書き方、6.3 °C）
-- C·dV/dt = I − gNa·m³h·(V − ENa) − gK·n⁴·(V − EK) − gL·(V − EL)　　dm/dt = αm(V)·(1 − m) − βm(V)·m（h, n も同じ形）
-- 単位：V は mV、時間は ms、電流は µA/cm²、コンダクタンスは mS/cm²、容量は µF/cm²
-- 積分：古典的な 4 次のルンゲ–クッタ（RK4）、きざみは固定で hhDt = 0.01 ms
hhC, hhGNa, hhGK, hhGL, hhENa, hhEK, hhEL, hhDt :: Double
hhC = 1
hhGNa = 120
hhGK = 36
hhGL = 0.3
hhENa = 50
hhEK = -77
hhEL = -54.4
hhDt = 0.01                                   -- ms

-- x / (e^(x/y) − 1)。x = 0 でも割り算で困らない
expRatio :: Double -> Double -> Double
expRatio x y = let q = x / y in if abs q < 1e-7 then y * (1 - q / 2) else x / (exp q - 1)

hhAm, hhBm, hhAh, hhBh, hhAn, hhBn :: Double -> Double   -- 6 つの速さ α・β [1/ms]
hhAm v = 0.1 * expRatio (negate (v + 40)) 10
hhBm v = 4 * exp (negate (v + 65) / 18)
hhAh v = 0.07 * exp (negate (v + 65) / 20)
hhBh v = 1 / (1 + exp (negate (v + 35) / 10))
hhAn v = 0.01 * expRatio (negate (v + 55)) 10
hhBn v = 0.125 * exp (negate (v + 65) / 80)

data HH = HH { hhV, hhM, hhH, hhN :: !Double }   -- 膜電位 V と、ゲート m・h・n

hhDeriv :: Double -> HH -> HH                 -- 時間微分
hhDeriv iInj (HH v m h n) = HH
  ((iInj - hhGNa * m * m * m * h * (v - hhENa) - hhGK * n * n * n * n * (v - hhEK) - hhGL * (v - hhEL)) / hhC)
  (hhAm v * (1 - m) - hhBm v * m)
  (hhAh v * (1 - h) - hhBh v * h)
  (hhAn v * (1 - n) - hhBn v * n)

hhStep :: Double -> Double -> HH -> HH        -- RK4 で dt だけ進める。電流 iInj は 1 きざみのあいだ一定
hhStep iInj dt s@(HH v m h n) = HH (clampv (up v a1 a2 a3 a4) (-200) 200) (clampv (up m b1 b2 b3 b4) 0 1) (clampv (up h c1 c2 c3 c4) 0 1) (clampv (up n d1 d2 d3 d4) 0 1)
  where
    k1@(HH a1 b1 c1 d1) = hhDeriv iInj s
    k2@(HH a2 b2 c2 d2) = hhDeriv iInj (go (0.5 * dt) k1)
    k3@(HH a3 b3 c3 d3) = hhDeriv iInj (go (0.5 * dt) k2)
    HH a4 b4 c4 d4 = hhDeriv iInj (go dt k3)
    go e (HH a b c d) = HH (v + e * a) (m + e * b) (h + e * c) (n + e * d)
    up x p q r t = x + (dt / 6) * (p + 2 * q + 2 * r + t)

hhGateInf :: Double -> (Double, Double, Double)   -- V をとめたときに落ち着くゲートの値
hhGateInf v = (hhAm v / (hhAm v + hhBm v), hhAh v / (hhAh v + hhBh v), hhAn v / (hhAn v + hhBn v))

hhRestV :: Double                             -- 静止膜電位：全部の電流の和が 0 になる V を 2 分法で
hhRestV = go (60 :: Int) (-80) (-50)
  where
    go k a b | k == 0 = (a + b) / 2
             | f c > 0 = go (k - 1) c b
             | otherwise = go (k - 1) a c
      where c = (a + b) / 2
    f v = let (m, h, n) = hhGateInf v
          in negate hhGNa * m ^ (3 :: Int) * h * (v - hhENa) - hhGK * n ^ (4 :: Int) * (v - hhEK) - hhGL * (v - hhEL)

hhRest :: HH                                  -- 静止の状態
hhRest = let (m, h, n) = hhGateInf hhRestV in HH hhRestV m h n

-- 静止から tEnd [ms] まで。iFn t = 電流。times = スパイクの時刻（−20 mV を上向きに横切り、−50 mV まで戻ったら次を数える）、
-- vMax = 最大の V、gMin・gMax = ゲートの最小と最大、trace = every きざみごとの V（every = 0 なら記録しない）
data Run = Run { times :: [Double], vMax, gMin, gMax :: !Double, trace :: !(U.Vector Double) }

hhRun :: (Double -> Double) -> Double -> Int -> Run
hhRun iFn tEnd every = runST $ do
  let n = jsRound (tEnd / hhDt)
  rec <- M.new (if every > 0 then (n + every - 1) `div` every else 0)
  let go !k !s !armed ts !vm !g0 !g1
        | k >= n = pure (reverse ts, vm, g0, g1)
        | otherwise = do
            let t = i2d k * hhDt
                s1@(HH v1 m1 h1 n1) = hhStep (iFn t) hhDt s
                v0 = hhV s
                hit = armed && v0 < -20 && v1 >= -20
                !tc = t + hhDt * (-20 - v0) / (v1 - v0)
            when (every > 0 && k `mod` every == 0) (M.unsafeWrite rec (k `div` every) v1)
            go (k + 1) s1 ((armed && not hit) || v1 < -50) (if hit then tc : ts else ts) (max vm v1) (min g0 (min m1 (min h1 n1))) (max g1 (max m1 (max h1 n1)))
  (ts, vm, g0, g1) <- go 0 hhRest True [] (-1e9) 1 0
  Run ts vm g0 g1 <$> U.unsafeFreeze rec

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

-- ys の i 番目を x = xOf i に。長いときは間引いて 700 点まで
drawCurve :: G -> RGB -> Float -> (Int -> Double) -> U.Vector Double -> Picture
drawCurve g c sw xOf ys = curveXY g c sw [ (xOf i, U.unsafeIndex ys i) | i <- [0, stride .. n - 1] ]
  where n = U.length ys
        stride = max 1 ((n + 699) `div` 700)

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

-- ---- 自己テストの道具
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
