-- ============================================
-- 06 入力と発火の速さ（f–I 曲線）─ 電流 I を強くすると、スパイクは速くなる。その関係をグラフにする。
-- 積分発火（LIF）モデル：膜は RC 回路（02）。τ·dV/dt = −V + R·I（V は静止からの差）。V がしきい値 V_th に届いたら
-- スパイク 1 発と数えて V を 0 にもどし、不応期 t_ref のあいだ休む。このとき発火の速さは式で書ける：
--   f = 1 / (t_ref + τ·ln(RI / (RI − V_th)))　（RI ≤ V_th なら 0。RI = V_th になる電流を「基電流」という）
-- 下にホジキン–ハクスリー（04）の f–I も計算して重ねる。HH は 0 からなめらかには上がらず、約 6.3 µA/cm² でいきなり 50 Hz 台で始まる。
-- 積分：LIF は RK4（きざみ 0.05 ms、しきい値をこえた時刻は直線でおぎなう）、HH は RK4（きざみ 0.01 ms）。
-- 式をつなげて「考える回路」にする話はシリーズ 68・51。ここでは 1 個の細胞の入力と出力。
-- ← → LIF の電流 I　T 不応期（2 / 5 / 0 ms）　R HH を計算し直す　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Control.Monad.ST (runST)
import Data.List (foldl')
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

tau06, rm06, vth06, lifDt :: Double
tau06 = 10                                    -- ★ 膜の時定数 τ [ms]
rm06 = 10                                     -- ★ 膜の抵抗 R [MΩ]（電流 nA × MΩ = mV）
vth06 = 15                                    -- ★ しきい値 [mV]（静止 −65 mV から +15 mV = −50 mV）
lifDt = 0.05                                  -- LIF のきざみ [ms]

tRefs06 :: [Double]                           -- ★ 不応期 [ms]
tRefs06 = [2, 5, 0]

iMax06, hMax06, hhLen06, hhSkip06 :: Double
iMax06 = 6                                    -- グラフの横の端：LIF [nA]、HH [µA/cm²]
hMax06 = 20
hhLen06 = 300                                 -- HH：1 つの電流につき 300 ms、最初の 100 ms は数えない
hhSkip06 = 100

hhSteps06 :: Int                              -- ★ HH の f–I を 1 フレームに何きざみ計算するか
hhSteps06 = 6000

lifFormula :: Double -> Double -> Double      -- 式による発火の速さ [Hz]
lifFormula iInj tRef = if ri > vth06 then 1000 / (tRef + tau06 * log (ri / (ri - vth06))) else 0
  where ri = rm06 * iInj

lifNext :: Double -> Double -> Double         -- RK4 で lifDt だけ進めた V
lifNext iInj v = v + (h / 6) * (k1 + 2 * k2 + 2 * k3 + k4)
  where
    f u = (negate u + rm06 * iInj) / tau06
    h = lifDt
    k1 = f v
    k2 = f (v + 0.5 * h * k1)
    k3 = f (v + 0.5 * h * k2)
    k4 = f (v + h * k3)

-- シミュレーション：スパイクの時刻の列（最大 nMax 発）
lifSpikeTimes :: Double -> Double -> Double -> Int -> [Double]
lifSpikeTimes iInj tRef tEnd = go 0 0
  where
    go !v !t left
      | t >= tEnd || left <= 0 = []
      | v1 >= vth06 = let tc = t + (lifDt * (vth06 - v)) / (v1 - v) in tc : go 0 (tc + tRef) (left - 1)   -- こえた時刻を直線でおぎない、不応期のあと 0 から再開
      | otherwise = go v1 (t + lifDt) left
      where v1 = lifNext iInj v

rateFromTimes :: [Double] -> Double           -- 間隔の平均から [Hz]
rateFromTimes ts = if length ts >= 2 then 1000 * i2d (length ts - 1) / (lastOr 0 ts - headOr 0 ts) else 0

lifSimRate :: Double -> Double -> Double
lifSimRate iInj tRef = rateFromTimes (lifSpikeTimes iInj tRef 3000 21)

-- HH の f–I の計算のとちゅう：何番目の電流か、状態、何きざみ目か、スパイクの時刻（新しい順）
data Job = Job { jK :: !Int, jS :: !HH, jN :: !Int, jArmed :: !Bool, jTimes :: [Double] }

data World = World
  { wI :: !Double, wRef :: !Int, wSim :: [(Double, Double)], wSimNow :: !Double   -- LIF の電流、不応期の番号、f–I の点、今の電流での速さ
  , wV, wNow, wHold :: !Double, recT, recV :: !(U.Vector Double), wSpikes :: [Double]   -- 下の波形
  , wJob :: Maybe Job, wHH :: [(Double, Double, Int)] }                            -- HH の計算と、できた点（電流、速さ、発数）

newJob :: Int -> Maybe Job
newJob k = if i2d k * 0.5 > hMax06 then Nothing else Just (Job k hhRest 0 True [])

tRefOf :: World -> Double
tRefOf w = at' tRefs06 (wRef w) 2

rebuildLif :: World -> World                  -- 不応期が変わったら f–I の点を計算し直す
rebuildLif w = simNow w { wSim = forcePts [ (i, lifSimRate i (tRefOf w)) | k <- [0 .. 24 :: Int], let i = i2d k * 0.25 ] }
  where forcePts ps = foldr (seq . snd) () ps `seq` ps

simNow :: World -> World
simNow w = w { wSimNow = lifSimRate (wI w) (tRefOf w) }

start06 :: World
start06 = rebuildLif (World 2.5 0 [] 0 0 0 (-1) U.empty U.empty [] (newJob 0) [])

main :: IO ()
main = runSketch (sketch "98-06 Input and firing rate (f-I curve)" start06)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure start06
  , skStep  = \_ _ w -> pure (advanceLif (workHH w))
  , skDraw  = draw
  , skEvent = event }

workHH :: World -> World                      -- HH の f–I を少しずつ計算
workHH w = case wJob w of
  Nothing -> w
  Just j ->
    let total = jsRound (hhLen06 / hhDt)
        j1@(Job k _ n _ ts) = run (i2d (jK j) * 0.5) (min total (jN j + hhSteps06)) (jS j) (jN j) (jArmed j) (jTimes j) (jK j)
        late = filter (> hhSkip06) (reverse ts)
        !r = if length late >= 3 then rateFromTimes late else 0
    in if n >= total then w { wHH = wHH w ++ [(i2d k * 0.5, r, length ts)], wJob = newJob (k + 1) } else w { wJob = Just j1 }
  where
    run iNow end = go
      where
        go !s !n !armed ts k
          | n >= end = Job k s n armed ts
          | otherwise =
              let s1 = hhStep iNow hhDt s
                  hit = armed && hhV s < -20 && hhV s1 >= -20
              in go s1 (n + 1) ((armed && not hit) || hhV s1 < -50) (if hit then i2d n * hhDt : ts else ts) k

advanceLif :: World -> World                  -- 下の波形：LIF を 1 フレームに 0.5 ms 進める
advanceLif w = go (wV w) (wNow w) (wHold w) (wSpikes w) []
  where
    tEnd = wNow w + 0.5
    go !v !t !hold sp acc
      | t >= tEnd =
          let new = reverse acc
              old = U.length (U.takeWhile (< t - 100) (recT w))
          in w { wV = v, wNow = t, wHold = hold, wSpikes = takeWhile (>= t - 100) sp, recT = slide old (recT w) (map fst new), recV = slide old (recV w) (map snd new) }
      | t < hold = go 0 t1 hold sp ((t1, 0) : acc)
      | v1 >= vth06 = go 0 t1 (t + tRefOf w) (t : sp) ((t1, 0) : acc)
      | otherwise = go v1 t1 hold sp ((t1, v1) : acc)
      where t1 = t + lifDt
            v1 = lifNext (wI w) v

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Input and firing rate: f-I curves (integrate-and-fire and Hodgkin-Huxley)" "Left / Right: LIF current I    T: refractory period (2 / 5 / 0 ms)    R: compute the HH curve again    S: save"
  -- 左上：LIF の f–I（線 = 式、点 = シミュレーション）
  , plotAxes g1 "current I (nA)" "LIF firing rate f (Hz)" [0 .. 6] [0, 100, 200, 300]
  , curveXY g1 cyaC 2 [ (i, lifFormula i tRef) | k <- [0 .. 300 :: Int], let i = i2d k * iMax06 / 300 ]
  , Pictures [ dotAt g1 yelC 7 i f | (i, f) <- wSim w ]
  , vDash g1 magC rheo
  , note ("rheobase " ++ fmtN rheo 1 ++ " nA") (gX g1 rheo + 8) (gy g1 + gh g1 - 22) magC
  , if tRef > 0 && 1000 / tRef <= gy1 g1 then hDash g1 dimC (1000 / tRef) ("limit 1 / t_ref = " ++ fmtN (1000 / tRef) 0 ++ " Hz") else Blank
  , vLine g1 (col inkC) 1 (wI w)
  , legend (gx g1 + 14) (gy g1 + (if tRef == 5 then 128 else 18)) [(cyaC, "formula"), (yelC, "simulation (dots)")]
  -- 右上：HH の f–I（計算できたところから出てくる）
  , plotAxes g2 "current I (uA/cm2)" "Hodgkin-Huxley firing rate f (Hz)" [0, 5 .. 20] [0, 25 .. 100]
  , curveXY g2 yelC 2 [ (i, f) | (i, f, _) <- fired ]
  , Pictures [ if f > 0 then dotAt g2 yelC 7 i f else if n > 0 then Color (col vioC) (ringAt (gX g2 i) (gY g2 f) 8 2) else dotAt g2 dimC 7 i f | (i, f, n) <- wHH w ]
  , if null (wJob w) then legendHH else note ("computing ... " ++ show (length (wHH w)) ++ " / 41") (gx g2 + 14) (gy g2 + 22) okC
  , case fired of
      ((i, f, _) : _) -> note ("starts suddenly at " ++ fmtN f 0 ++ " Hz (I = " ++ fmtN i 1 ++ ")") (gX g2 i + 10) (gY g2 f + 34) yelC
      _ -> Blank
  -- 下：LIF の膜電位（静止からの差）
  , plotAxes g3 "time (the last 100 ms)" "LIF membrane potential, from rest (mV)    dashed: threshold V_th    white: spikes" [] [0, 15]
  , hDash g3 magC vth06 ""
  , Color (col inkC) (Pictures [ lineW 2 (gX g3 t, gY g3 vth06) (gX g3 t, gY g3 26) | t <- wSpikes w ])   -- スパイクは「しるし」の縦線（LIF は形をつくらない）
  , drawCurve g3 yelC 2 (ix (recT w)) (recV w)
  , bigNum rx ry yelC "LIF current I" (fmtN (wI w) 1 ++ " nA")
  , noteS 16 ("formula " ++ fmtN (lifFormula (wI w) tRef) 1 ++ " Hz") rx (ry + 58) cyaC
  , noteS 16 ("simulation " ++ fmtN (wSimNow w) 1 ++ " Hz") rx (ry + 82) yelC
  , notes rx (ry + 108) 20 dimC [ "tau = " ++ showNum tau06 ++ " ms, R = " ++ showNum rm06 ++ " MOhm", "V_th = " ++ showNum vth06 ++ " mV, t_ref = " ++ showNum tRef ++ " ms" ]
  , note ("LIF: RK4, step " ++ showNum lifDt ++ " ms    HH: RK4, step " ++ showNum hhDt ++ " ms (first " ++ showNum hhSkip06 ++ " ms not counted)") 30 (envH env - 14) dimC
  , drawSelfTest env selfTest ]
  where
    tRef = tRefOf w
    gW = (envW env - 200) / 2
    gH = envH env * 0.4
    g1 = G 70 124 gW gH 0 iMax06 0 300
    g2 = G (70 + gW + 80) 124 gW gH 0 hMax06 0 100
    y3 = gy g1 + gH + 74
    g3 = G 70 y3 (envW env - 420) (envH env - y3 - 72) (wNow w - 100) (wNow w) (-3) 28
    rheo = vth06 / rm06
    fired = [ p | p@(_, f, _) <- wHH w, f > 0 ]
    rx = gx g3 + gw g3 + 26
    ry = gy g3 + 10
    legendHH = Pictures
      [ Color (col yelC) (circleAt lx (ly 0) 8), Color (col vioC) (ringAt lx (ly 1) 8 2), Color (col dimC) (circleAt lx (ly 2) 8)
      , notes (lx + 14) (ly 0 + 5) 20 inkC ["repetitive firing", "a few spikes at first", "no spikes"] ]
    lx = gx g2 + 22
    ly k = gy g2 + 18 + 20 * k

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just KR -> pure (setI (wI w + 0.1))
  Just KL -> pure (setI (wI w - 0.1))
  Just (KC 't') -> pure (rebuildLif w { wRef = (wRef w + 1) `mod` length tRefs06 })
  Just (KC 'r') -> pure w { wJob = newJob 0, wHH = [] }
  Just (KC 's') -> saveSvg "firing_rate_curve" env (draw env w) >> pure w
  _ -> pure w
  where setI i = simNow w { wI = clampv (i2d (jsRound (i * 10)) / 10) 0 iMax06 }

-- ---------- やってみよう ----------
-- 1. LIF の電流を 1.4 → 1.5 → 1.6 nA と変える。発火が始まるのはどこ？ 始まりの速さは 0 に近い？
-- 2. T で不応期を 0 ms にすると、曲線の右のほうはどう変わる？ 5 ms では？（上限 1 / t_ref）
-- 3. HH の f–I は、LIF とちがって「いきなり」始まる。○（最初に数発だけ）の点は、04 で I = 3〜6 にしたときの何にあたる？
-- 4. ★ tau06 を 20 にすると、基電流は変わる？ 曲線の形は？（基電流 = V_th / R）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("LIF：I = 2・3・5 nA でシミュレーションの速さ = 式（2 % 以内、最大のずれ " ++ fmtN (worst * 100) 3 ++ " %）", all (\i -> lifFormula i 2 > 0) [2, 3, 5] && worst < 0.02)
  , ("基電流（V_th / R = 1.5 nA）より下では 0：式もシミュレーションも", lifFormula 1.4 2 == 0 && lifFormula 1.5 2 == 0 && null (lifSpikeTimes 1.4 2 3000 21) && length (lifSpikeTimes 1.6 2 3000 21) >= 2)
  , ("式の f は I とともに増え、上限 1 / t_ref = 500 Hz はこえない（I = 1000 nA で " ++ fmtN (lifFormula 1000 2) 0 ++ " Hz）", and (zipWith (<) (0 : fs) fs) && lifFormula 1000 2 < 500 && lifFormula 1000 2 > 450)
  , ("不応期 0 ms、I = 3 nA：周期は τ·ln 2 = 6.931 ms（± 0.01）", near (1000 / lifSimRate 3 0) (tau06 * log 2) 0.01)
  , ("しきい値より下の入力では、V は R·I·(1 − e^(−t/τ)) にしたがう（t = 10 ms で 6.321 mV ± 0.001）", near (iterate (lifNext 1) 0 !! 200) (10 * (1 - exp (-1))) 1e-3)
  , ("HH：I = 5 µA/cm² は最初に 1 発だけ（くり返さない）", length (times lo) == 1 && headOr 99 (times lo) < 20)
  , ("HH：I = 8 µA/cm² はくり返し発火で 50 Hz より速い（" ++ fmtN (rateFromTimes late) 1 ++ " Hz）→ 0 からなめらかには始まらない", length late >= 3 && rateFromTimes late > 50 && rateFromTimes late < 90) ]
  where
    worst = foldl' max 0 [ abs (lifSimRate i 2 - lifFormula i 2) / lifFormula i 2 | i <- [2, 3, 5] ]
    fs = [ lifFormula (i2d k / 10) 2 | k <- [16 .. 60 :: Int] ]
    lo = hhRun (const 5) 120 0
    late = filter (> 60) (times (hhRun (const 8) 160 0))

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

-- 点線のたて線・横線（しきい値など）。横線は右はしに名前
vDash :: G -> RGB -> Double -> Picture
vDash g c v = Color (col c) (dashLine 1 (gX g v, gy g) (gX g v, gy g + gh g))

hDash :: G -> RGB -> Double -> String -> Picture
hDash g c v s = Pictures [ Color (col c) (dashLine 1 (gx g, gY g v) (gx g + gw g, gY g v)), sayR s (gx g + gw g - 4) (gY g v - 4) 14 (col c) ]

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
