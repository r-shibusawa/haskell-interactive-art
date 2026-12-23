-- ============================================
-- 04 ホジキン–ハクスリー ─ 活動電位（スパイク）を 4 つの式でつくる。膜電位 V と、3 種類のゲート m・h・n。
--   C·dV/dt = I − gNa·m³h·(V − ENa) − gK·n⁴·(V − EK) − gL·(V − EL)
-- m が開くと Na⁺ が流れこんで V が急に上がり、少し遅れて h が閉じ、n が開いて K⁺ が出ていき、V がもどる。
-- 値は 1952 年のヤリイカの巨大軸索（6.3 °C）のもの。EK = −77 mV は、00 のほ乳類の値（−89 mV）とは少しちがう。
-- 積分は RK4、きざみ 0.01 ms（固定）。式をつなげて「考える回路」にする話はシリーズ 68、ここでは 1 個の細胞の物理。
-- ↑↓ 電流 I（1 µA/cm² ずつ）　P 短い刺激（1 ms）を 1 発　スペース 止める／動かす　R 静止にもどす　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Control.Monad.ST (runST)
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

steps04 :: Int                                -- ★ 1 フレームに進める回数（20 回 × 0.01 ms = 0.2 ms）
steps04 = 20

win04, pulse04 :: Double
win04 = 80                                    -- ★ 画面に出す時間の幅 [ms]
pulse04 = 15                                  -- ★ P キーの短い刺激の強さ [µA/cm²]（1 ms のあいだ）

-- wPulse = 短い刺激の終わりの時刻、wSpikes = 最近の 2 発の時刻（新しい順）、
-- wT 以下の配列 = 記録（0.05 ms ごと。V・gNa・gK・m・h・n）
data World = World
  { wS :: !HH, wNow, wI, wPulse :: !Double, wRun, wArmed :: !Bool, wSpikes :: [Double]
  , wT, wV, wNa, wK, wM, wH, wN :: !(U.Vector Double) }

start04 :: World
start04 = reset04 (World hhRest 0 10 (-1) True True [] e e e e e e e)
  where e = U.empty

reset04 :: World -> World
reset04 w = w { wS = hhRest, wNow = 0, wPulse = -1, wArmed = True, wSpikes = [], wT = e, wV = e, wNa = e, wK = e, wM = e, wH = e, wN = e }
  where e = U.empty

main :: IO ()
main = runSketch (sketch "98-04 Hodgkin-Huxley" start04)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure start04
  , skStep  = \_ _ w -> pure (if wRun w then advance w else w)
  , skDraw  = draw
  , skEvent = event }

advance :: World -> World                     -- steps04 回だけ進め、5 回に 1 回（0.05 ms ごと）記録する
advance w0 = go 0 w0 []
  where
    go :: Int -> World -> [(Double, HH)] -> World
    go k !w acc
      | k >= steps04 = record w (reverse acc)
      | otherwise =
          let s = hhStep (wI w + (if wNow w < wPulse w then pulse04 else 0)) hhDt (wS w)
              t = wNow w + hhDt
              hit = wArmed w && hhV (wS w) < -20 && hhV s >= -20
              w1 = w { wS = s, wNow = t, wArmed = (wArmed w && not hit) || hhV s < -50, wSpikes = if hit then take 2 (t : wSpikes w) else wSpikes w }
          in go (k + 1) w1 (if k `mod` 5 == 4 then (t, s) : acc else acc)
    record w new =
      let old = U.length (U.takeWhile (< wNow w - win04) (wT w))   -- 窓から出た古い記録
          put f = slide old (f w)
      in w { wT = put wT (map fst new), wV = put wV [ hhV s | (_, s) <- new ]
           , wNa = put wNa [ hhGNa * hhM s ^ (3 :: Int) * hhH s | (_, s) <- new ], wK = put wK [ hhGK * hhN s ^ (4 :: Int) | (_, s) <- new ]
           , wM = put wM [ hhM s | (_, s) <- new ], wH = put wH [ hhH s | (_, s) <- new ], wN = put wN [ hhN s | (_, s) <- new ] }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Hodgkin-Huxley: four equations make an action potential" "Up / Down: current I    P: one short pulse    Space: stop / go    R: back to rest    S: save"
  , plotAxes g1 "" "membrane potential V (mV)" ticks [-80, -40, 0, 40]
  , hDash g1 cyaC hhENa "ENa = +50 mV"
  , hDash g1 magC hhEK "EK = -77 mV"
  , curve g1 yelC 2.5 wV
  , plotAxes g2 "" "conductance (mS/cm2)" ticks [0, 20, 40]
  , curve g2 cyaC 2 wNa, curve g2 magC 2 wK
  , plotAxes g3 "time (ms)" "how open the gates are (0-1)" ticks [0, 0.5, 1]
  , curve g3 cyaC 2 wM, curve g3 vioC 2 wH, curve g3 magC 2 wN
  -- 右の欄
  , bigNum rx (top + 14) yelC "current I" (fmtN (wI w) 0 ++ " uA/cm2")
  , bigNum rx (top + 78) inkC "potential V" (fmtN (hhV (wS w)) 1 ++ " mV")
  , bigNum rx (top + 142) inkC "firing rate" (if hz > 0 then fmtN hz 0 ++ " Hz" else "--")
  , note (if hz > 0 then "repetitive firing" else if abs (hhV (wS w) + 65) < 8 then "at rest (no spikes)" else "") rx (top + 196) okC
  , legend rx (gy g2 + 12) [(cyaC, "gNa m^3 h (Na+)"), (magC, "gK n^4 (K+)")]
  , legend rx (gy g3 + 12) [(cyaC, "m (opens Na)"), (vioC, "h (closes Na)"), (magC, "n (opens K)")]
  , note ("RK4, step " ++ showNum hhDt ++ " ms    t = " ++ fmtN (wNow w) 0 ++ " ms" ++ (if wRun w then "" else " (stopped)")) 30 (envH env - 36) dimC
  , note "Try I = 0, 2, 6, 7, 10: above about 6.3 uA/cm2 it switches to repetitive firing" 30 (envH env - 14) dimC
  , drawSelfTest env selfTest ]
  where
    top = 112
    hAll = envH env - top - 76
    gW = envW env - 330
    t1 = max win04 (wNow w)
    t0 = t1 - win04
    ticks = takeWhile (<= t1) (iterate (+ 10) (i2d (ceilI (t0 / 10)) * 10))
    g1 = G 80 top gW (hAll * 0.44) t0 t1 (-90) 60
    g2 = G 80 (top + hAll * 0.44 + 46) gW (hAll * 0.22) t0 t1 0 40
    g3 = G 80 (top + hAll * 0.66 + 92) gW (hAll * 0.34 - 118) t0 t1 0 1
    curve g c sw f = drawCurve g c sw (ix (wT w)) (f w)
    rx = 80 + gW + 24
    hz = case wSpikes w of
      (b : a : _) | wNow w - b < 60 -> 1000 / (b - a)
      _ -> 0

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just KU -> pure w { wI = clampv (wI w + 1) 0 40 }
  Just KD -> pure w { wI = clampv (wI w - 1) 0 40 }
  Just (KC 'p') -> pure w { wPulse = wNow w + 1 }
  Just (KC ' ') -> pure w { wRun = not (wRun w) }
  Just (KC 'r') -> pure (reset04 w)
  Just (KC 's') -> saveSvg "hodgkin_huxley" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. I = 0 にして P を押す。1 発だけスパイクが出る。山の高さは？ ENa（+50 mV）まで届く？
-- 2. スパイクのあいだ、gNa と gK はどちらが先に上がる？ m・h・n の順番で説明してみよう
-- 3. I を 1 ずつ上げていく。くり返し発火が始まるのはいくつ？ 始まったとたんに何 Hz？（0 からなめらかには上がらない）
-- 4. スパイクの直後に P を連打しても、すぐには次が出ない。なぜ？（h がまだ閉じ、n がまだ開いている → 05）
-- 5. ★ steps04 を 5 にすると、ゆっくり見られる

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("静止膜電位は −65 mV（± 0.5）：" ++ fmtN hhRestV 2 ++ " mV", near hhRestV (-65) 0.5)
  , ("静止の状態では 4 つの式の時間微分がすべて 0（1e-6 以内）", all (\d -> abs d < 1e-6) [dv, dm, dh, dn])
  , ("I = 2 µA/cm² ではスパイクなし（V の最大 " ++ fmtN (vMax lo) 1 ++ " mV < −50）", null (times lo) && vMax lo < -50)
  , ("I = 10 µA/cm² ではくり返し発火、50〜90 Hz（" ++ fmtN hz 1 ++ " Hz、" ++ show (length (times hi)) ++ " 発）", length (times hi) >= 8 && hz > 50 && hz < 90)
  , ("スパイクの山は +20 mV より高く、ENa = +50 mV はこえない（" ++ fmtN (vMax hi) 1 ++ " mV）", vMax hi > 20 && vMax hi < hhENa)
  , ("ゲート m・h・n はいつも 0〜1 の中（" ++ fmtN (gMin hi) 3 ++ "〜" ++ fmtN (gMax hi) 3 ++ "）", gMin hi >= 0 && gMax hi <= 1 && gMax hi > 0.9)
  , ("αm（V = −40）と αn（V = −55）は 0/0 にならない（1 と 0.1）", near (hhAm (-40)) 1 1e-9 && near (hhAn (-55)) 0.1 1e-9 && near (hhAm (-40 + 1e-9)) 1 1e-6)
  , ("きざみを半分にしても最初のスパイクの時刻は 0.001 ms 以内で同じ（RK4 は十分に細かい）", tHalf > 0 && near (headOr (-9) (times (hhRun (const 10) 30 0))) tHalf 1e-3) ]
  where
    HH dv dm dh dn = hhDeriv 0 hhRest
    lo = hhRun (const 2) 80 0
    hi = hhRun (const 10) 160 0
    late = filter (> 40) (times hi)
    hz = if length late >= 3 then 1000 * i2d (length late - 1) / (lastOr 0 late - headOr 0 late) else 0
    tHalf = half 0 hhRest
    half :: Int -> HH -> Double
    half k !s
      | k >= 6000 = -1
      | hhV s < -20 && hhV s1 >= -20 = (i2d k + (-20 - hhV s) / (hhV s1 - hhV s)) * hhDt / 2
      | otherwise = half (k + 1) s1
      where s1 = hhStep 10 (hhDt / 2) s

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

ceilI :: Double -> Int
ceilI v = ceiling (clampv v (-1e15) 1e15)

-- JavaScript の Math.round（.5 は大きいほうへ）
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

-- 配列の i 番目（なければ 0）
ix :: U.Vector Double -> Int -> Double
ix v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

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

-- 新しい値を後ろに足し、前から k 個すてる（流れるグラフの記録。長さは限りがある）
slide :: Int -> U.Vector Double -> [Double] -> U.Vector Double
slide k old new = U.force (U.drop k (old U.++ U.fromList new))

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

hDash :: G -> RGB -> Double -> String -> Picture
hDash g c v s = Pictures [ Color (col c) (dashLine 1 (gx g, gY g v) (gx g + gw g, gY g v)), sayR s (gx g + gw g - 4) (gY g v - 4) 14 (col c) ]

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

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

dashLine :: Float -> (Float, Float) -> (Float, Float) -> Picture  -- 点線（線 5、すき間 5）
dashLine wt (x1, y1) (x2, y2) = Pictures [ lineW wt (p s) (p (min l (s + 5))) | l > 0, s <- takeWhile (< l) (iterate (+ 10) 0) ]
  where
    l = dist2 (x1, y1) (x2, y2)
    p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)

-- 値の名前（小さい灰色）と、その下に大きな値
bigNum :: Float -> Float -> RGB -> String -> String -> Picture
bigNum x y c nm v = Pictures [note nm x y dimC, noteS 21 v x (y + 29) c]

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
