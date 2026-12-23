-- ============================================
-- 08 伝導と髄鞘 ─ 活動電位は、となりの膜を次つぎに興奮させながら軸索を伝わる（弱まらない。03 の受け身のケーブルとのちがい）。
-- 髄鞘（ミエリン）は軸索に巻きついた絶縁のさや。膜がむき出しなのは「節」（ランヴィエ絞輪）だけなので、
-- 興奮は節から節へ跳ぶように伝わる（跳躍伝導）。同じ太さでも、ずっと速い。
-- 上：髄鞘なし（0.2 mm ごとの区画がすべて興奮する）　下：髄鞘あり（節だけが興奮する。節の間は太さの 100 倍）
-- 模型：区画をつないだ鎖で、各区画は 04 と同じホジキン–ハクスリー。となりとは軸索の中の抵抗でつながる。
-- 髄鞘ありは「1 区画 = 節 1 個」で、節間の髄鞘の小さな容量を節にまとめて足した、いちばん簡単な区画モデル。
-- 値はヤリイカ（6.3 °C）のチャネルなので、速さの数字は体温のほ乳類の神経より小さい。見るのは「くらべたときの比」。
-- 積分は RK4、きざみ 0.0025 ms（固定）。
-- 1 2 3 太さ（5 / 10 / 20 µm）　スペース もう一度刺激　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

diams08 :: [Double]                           -- ★ 太さ [µm]
diams08 = [5, 10, 20]

len08 :: Double                               -- ★ 軸索の長さ [mm]
len08 = 40

steps08 :: Int                                -- ★ 1 フレームに進める回数（24 回 × 0.0025 ms = 0.06 ms）
steps08 = 24

-- ---- 軸索の模型：区画をつないだ鎖。各区画はホジキン–ハクスリー（04 と同じ式）。axY = [V…, m…, h…, n…]
axRi, axDt, axDx, nodeLen, internodePerD, myelinCap :: Double
axRi = 35.4                                   -- 軸索の中の液の抵抗率 [Ω·cm]
axDt = 0.0025                                 -- きざみ [ms]（固定、RK4）
axDx = 0.2                                    -- 髄鞘なし：1 区画の長さ [mm]
nodeLen = 5                                   -- ★ 髄鞘あり：節（ランヴィエ絞輪）の長さ [µm]（模型の値。実物は約 1 µm）
internodePerD = 100                           -- ★ 節と節の間隔 = 太さ × 100（太さ 10 µm なら 1 mm）
myelinCap = 2.5                               -- ★ 髄鞘の部分の容量を、節の容量の何倍ぶんとして節に足すか

-- axCross = 各区画が −20 mV を上向きにこえた時刻（まだなら −1）、axPeak = 最大の V
data Axon = Axon { axN :: !Int, axHop :: !Double, axMyelin :: !Bool, axG, axC, axStim, axT :: !Double, axY, axCross, axPeak :: !(U.Vector Double) }

-- dUm：太さ [µm]。結合 g = d / (4·Ri·区画の長さ·となりまでの距離) [mS/cm²]
axonNew :: Double -> Bool -> Double -> Axon
axonNew dUm myelin lenMm = Axon n hop myelin g (hhC * (if myelin then 1 + myelinCap else 1)) (10 * g) 0
    (U.concat [ U.replicate n (f hhRest) | f <- [hhV, hhM, hhH, hhN] ]) (U.replicate n (-1)) (U.replicate n (-100))
  where
    hop = if myelin then (internodePerD * dUm) / 1000 else axDx        -- となりの区画までの距離 [mm]
    patch = if myelin then nodeLen * 1e-4 else axDx * 0.1              -- 膜のある区画の長さ [cm]
    n = max 4 (jsRound (lenMm / hop))
    g = (1000 * dUm * 1e-4) / (4 * axRi * patch * hop * 0.1)

axonDeriv :: Axon -> Double -> M.MVector s Double -> M.MVector s Double -> ST s ()   -- y の時間微分を o に書く
axonDeriv ax iStim y o = go 0
  where
    n = axN ax
    go !i = when (i < n) $ do
      v <- M.unsafeRead y i
      m <- M.unsafeRead y (n + i)
      h <- M.unsafeRead y (2 * n + i)
      q <- M.unsafeRead y (3 * n + i)
      vl <- if i > 0 then M.unsafeRead y (i - 1) else pure v           -- 両はじは閉じている
      vr <- if i < n - 1 then M.unsafeRead y (i + 1) else pure v
      let HH dv dm dh dq = hhDeriv ((if i == 0 then iStim else 0) + axG ax * (vl - 2 * v + vr)) (HH v m h q)   -- となりとの電位の差で電流が流れこむ
      M.unsafeWrite o i (dv * hhC / axC ax)
      M.unsafeWrite o (n + i) dm
      M.unsafeWrite o (2 * n + i) dh
      M.unsafeWrite o (3 * n + i) dq
      go (i + 1)

-- RK4 で axDt ずつ、最大 kMax 回進める。区画 stop が −20 mV をこえたら、そこで終わる（stop < 0 なら止めない）
axonRun :: Int -> Int -> Axon -> Axon
axonRun kMax stop ax = runST $ do
  y <- U.thaw (axY ax)
  cross <- U.thaw (axCross ax)
  peak <- U.thaw (axPeak ax)
  let n = axN ax
      nn = 4 * n
      h = axDt
  k1 <- M.new nn
  k2 <- M.new nn
  k3 <- M.new nn
  k4 <- M.new nn
  tmp <- M.new nn
  let mix c k = forI nn $ \i -> do
        a <- M.unsafeRead y i
        b <- M.unsafeRead k i
        M.unsafeWrite tmp i (a + c * b)
      loop !j !t
        | j >= kMax = pure t
        | otherwise = do
            hit <- if stop >= 0 then M.read cross stop else pure (-1)
            if hit >= 0 then pure t else do
              let iStim = if t < 0.5 then axStim ax else 0
              axonDeriv ax iStim y k1
              mix (0.5 * h) k1
              axonDeriv ax iStim tmp k2
              mix (0.5 * h) k2
              axonDeriv ax iStim tmp k3
              mix h k3
              axonDeriv ax iStim tmp k4
              forI nn $ \i -> do
                a <- M.unsafeRead y i
                b1 <- M.unsafeRead k1 i
                b2 <- M.unsafeRead k2 i
                b3 <- M.unsafeRead k3 i
                b4 <- M.unsafeRead k4 i
                let u = a + (h / 6) * (b1 + 2 * b2 + 2 * b3 + b4)
                    v1 = clampv u (-200) 200
                if i < n
                  then do
                    c <- M.unsafeRead cross i
                    when (c < 0 && a < -20 && v1 >= -20) (M.unsafeWrite cross i (t + (h * (-20 - a)) / (v1 - a)))
                    p <- M.unsafeRead peak i
                    when (v1 > p) (M.unsafeWrite peak i v1)
                    M.unsafeWrite y i v1
                  else M.unsafeWrite y i (clampv u 0 1)
              loop (j + 1) (t + h)
  t1 <- loop 0 (axT ax)
  y1 <- U.unsafeFreeze y
  c1 <- U.unsafeFreeze cross
  p1 <- U.unsafeFreeze peak
  pure ax { axT = t1, axY = y1, axCross = c1, axPeak = p1 }

forI :: Int -> (Int -> ST s ()) -> ST s ()    -- i = 0 .. n−1 をくり返す
forI n f = go 0
  where go !i = when (i < n) (f i >> go (i + 1))
{-# INLINE forI #-}

axonSpeed :: Axon -> Int -> Int -> Double     -- 区画 ia から ib までの速さ [mm/ms] = [m/s]（まだ届いていなければ 0）
axonSpeed ax ia ib = if ta >= 0 && tb > ta then i2d (ib - ia) * axHop ax / (tb - ta) else 0
  where ta = ix (axCross ax) ia
        tb = ix (axCross ax) ib

-- 長さの 30 % から 70 % までで測る
midA, midB :: Axon -> Int
midA ax = jsRound (0.3 * i2d (axN ax))
midB ax = jsRound (0.7 * i2d (axN ax))

midSpeed :: Axon -> Double
midSpeed ax = axonSpeed ax (midA ax) (midB ax)

data World = World { wD :: !Int, wPlain, wMyel :: !Axon, wDone :: !Int, wSpP, wSpM :: !Double }

start08 :: World
start08 = pick08 1

pick08 :: Int -> World
pick08 k = World k (axonNew d False len08) (axonNew d True len08) 0 0 0
  where d = at' diams08 k 10

restart :: World -> World                     -- 測った速さは残して、もう一度
restart w = (pick08 (wD w)) { wSpP = wSpP w, wSpM = wSpM w }

main :: IO ()
main = runSketch (sketch "98-08 Conduction and myelin" start08)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure start08
  , skStep  = \env _ w -> pure (advance (envFrame env) w)
  , skDraw  = draw
  , skEvent = event }

advance :: Int -> World -> World
advance frame w
  | wDone w > 0 = if frame - wDone w > 120 then restart w else w       -- 2 秒待って、もう一度
  | otherwise = w { wPlain = p, wMyel = m, wDone = if arrived || axT p > 80 then frame else 0, wSpP = keep (midSpeed p) (wSpP w), wSpM = keep (midSpeed m) (wSpM w) }
  where
    p = axonRun steps08 (-1) (wPlain w)
    m = axonRun steps08 (-1) (wMyel w)
    tEnd = ix (axCross p) (axN p - 1)
    arrived = tEnd >= 0 && axT p > tEnd + 2
    keep new old = if new > 0 then new else old

voltColor :: Double -> RGB                    -- 電位 → 色（静止は暗い紫、山は黄色）
voltColor v = (r0 + (r1 - r0) * u + 30, g0 + (g1 - g0) * u + 24, b0 + (b1 - b0) * u * 0.6 + 50)
  where u = d2f (clampv ((v + 70) / 100) 0 1)
        (r0, g0, b0) = panelC
        (r1, g1, b1) = yelC

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Conduction and myelin: jumping from node to node is faster (saltatory conduction)" "1 2 3: diameter (5 / 10 / 20 um)    Space: stimulate again    S: save"
  , drawAxon p (G 80 top gW (hh - 70) 0 len08 (-90) 60) "without myelin" cyaC
  , drawAxon m (G 80 (top + hh + 40) gW (hh - 70) 0 len08 (-90) 60) "with myelin" yelC
  -- 右の欄
  , bigNum rx ry inkC "diameter" (showNum (at' diams08 (wD w) 10) ++ " um")
  , bigNum rx (ry + 62) inkC "time" (fmtN (axT p) 2 ++ " ms")
  , bigNum rx (ry + 132) cyaC "speed without myelin" (speed (wSpP w))
  , bigNum rx (ry + 194) yelC "speed with myelin" (speed (wSpM w))
  , if wSpP w > 0 && wSpM w > 0 then noteS 19 ("-> " ++ fmtN (wSpM w / wSpP w) 1 ++ " times") rx (ry + 258) okC else Blank
  , notes rx (ry + 296) 20 dimC [ "nodes every " ++ fmtN (axHop m) 1 ++ " mm (" ++ show (axN m) ++ ")", "plain: every " ++ showNum axDx ++ " mm (" ++ show (axN p) ++ ")" ]
  , note "twice the diameter gives" rx (ry + 352) inkC
  , note "plain: x 1.4 (sqrt 2)" rx (ry + 372) cyaC
  , notes rx (ry + 392) 20 yelC [ "myelin: x 2 (nodes are", "twice as far apart)" ]
  , note ("RK4, step " ++ showNum axDt ++ " ms. Squid channels (6.3 degC): slower than mammal nerves. Compare the ratio") 30 (envH env - 14) dimC
  , drawSelfTest env selfTest ]
  where
    p = wPlain w
    m = wMyel w
    gW = envW env - 370
    top = 120
    hh = (envH env - top - 70) / 2 - 20
    rx = 80 + gW + 28
    ry = top + 10
    speed v = if v > 0 then fmtN v 2 ++ " m/s" else "--"

drawAxon :: Axon -> G -> String -> RGB -> Picture   -- 上：場所ごとの膜電位、下：軸索の絵（色 = 電位）
drawAxon ax g name c = Pictures
  [ plotAxes g "place x (mm)" (name ++ ": membrane potential V (mV)") [0, 10 .. 40] [-80, -40, 0, 40]
  , Color (col c) (polyline 2 pts)
  , if axMyelin ax then Color (col c) (Pictures [ circleAt x y 6 | (x, y) <- pts ]) else Blank
  , Pictures (concat [ part i | i <- [0 .. n - 1] ])
  , Color (colA 70 c) (polyline 1 [ (xAt i, gY g pk) | i <- [0 .. n - 1], let pk = ix (axPeak ax) i, pk > -20 ])   -- うすい線 = 通りすぎた山の高さ（弱まっていない）
  , if tArr >= 0 then sayR ("reached the right end: " ++ fmtN tArr 2 ++ " ms") (gx g + gw g - 10) (gy g + gh g - 48) 14 (col okC) else Blank
  , note (if axMyelin ax then "pale sheath = myelin, gaps = nodes (only these are excited)" else "the membrane is excited everywhere") (gx g) (by + 34) dimC
  , Color (col dimC) (Pictures [ dashLine 1 (xAt i, gy g) (xAt i, gy g + gh g) | i <- [midA ax, midB ax] ])
  , note "speed is measured between these lines" (xAt (midA ax) + 8) (gy g + 16) dimC ]
  where
    n = axN ax
    xAt i = gX g ((i2d i + 0.5) * axHop ax)
    pts = [ (xAt i, gY g (ix (axY ax) i)) | i <- [0 .. n - 1] ]
    by = gy g + gh g + 50
    bw = gw g * d2f (axHop ax / len08)
    tArr = ix (axCross ax) (n - 1)
    part i
      | axMyelin ax =                         -- 細い軸索の上に、節（まん中）をはさんで左右に髄鞘の半分ずつ
          [ Color (col vc) (Pictures [rectTL bx (by + 4) (bw + 0.5) 4, rectTL (bx + bw / 2 - 2.5) (by - 1) 5 14])
          , Color (col (218, 212, 196)) (Pictures [sheath (bx - 0.5) (i == 0) True, sheath (bx + bw / 2 + 3.5) True (i == n - 1)]) ]
      | otherwise = [Color (col vc) (rectTL bx by (bw + 0.5) 12)]
      where vc = voltColor (ix (axY ax) i)
            bx = gx g + i2f i * bw
    -- 髄鞘の半分（l・r = 左・右の角をけずるか）
    sheath x l r = Polygon [(x, by - 4 + a), (x + a, by - 4), (x + sw - b, by - 4), (x + sw, by - 4 + b), (x + sw, by + 16 - b), (x + sw - b, by + 16), (x + a, by + 16), (x, by + 16 - a)]
      where sw = bw / 2 - 3
            a = if l then 5 else 0
            b = if r then 5 else 0

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just (KC c) | c >= '1' && c <= '3' -> pure (pick08 (fromEnum c - fromEnum '1'))
  Just (KC ' ') -> pure (restart w)
  Just (KC 's') -> saveSvg "conduction_and_myelin" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 髄鞘ありは、髄鞘なしの何倍速い？ 太さ 5・10・20 µm でくらべよう
-- 2. 太さを 2 倍にすると、髄鞘なしの速さは何倍？ 髄鞘ありは？（太い軸索で速くするより、髄鞘のほうが場所をとらない）
-- 3. 波の山の高さは、はじからはじまで同じ？ 03 の受け身のケーブル（exp(−x/λ) で弱まる）とくらべよう
-- 4. ★ myelinCap を 0 にすると（髄鞘の容量が 0 の理想的な絶縁）、速さはどうなる？ 8 にすると？
-- 5. ★ internodePerD を 200 にすると、節の間隔が 2 倍。速くなる？ もっと大きくすると、伝わらなくなる？

-- ---- 自己テスト（40 区画の鎖で、10 番から 30 番までの速さ [m/s] と、山の高さ）
data Trial = Trial { tV, tPa, tPb :: !Double, tOrdered :: !Bool }

measure :: Double -> Bool -> Double -> Trial
measure dUm myelin stimScale = Trial (axonSpeed ax 10 30) (ix (axPeak ax) 10) (ix (axPeak ax) 30) (and [ ix (axCross ax) i > ix (axCross ax) (i - 1) | i <- [6 .. 35] ])
  where
    a0 = axonNew dUm myelin (40 * (if myelin then (internodePerD * dUm) / 1000 else axDx))
    ax = axonRun 4000 39 a0 { axStim = axStim a0 * stimScale }

selfTest :: [(String, Bool)]
selfTest =
  [ ("髄鞘なし・10 µm：興奮がはじからはじへ順番に伝わる（" ++ fmtN (tV p10) 2 ++ " m/s、1〜3 m/s の範囲）", tOrdered p10 && tV p10 > 1 && tV p10 < 3)
  , ("髄鞘あり・10 µm：節から節へ順番に伝わり、髄鞘なしの 3 倍より速い（" ++ fmtN (tV m10) 2 ++ " m/s、" ++ fmtN (tV m10 / tV p10) 1 ++ " 倍）", tOrdered m10 && tV m10 > 3 * tV p10)
  , ("伝わっても弱まらない：10 番と 30 番の区画で山の高さが同じ（1 mV 以内。髄鞘なし " ++ fmtN (tPa p10) 1 ++ " mV、あり " ++ fmtN (tPa m10) 1 ++ " mV）", abs (tPa p10 - tPb p10) < 1 && abs (tPa m10 - tPb m10) < 1 && tPa p10 > 20 && tPa m10 > 0)
  , ("髄鞘なし：太さ 4 倍（5 → 20 µm）で速さは 2 倍（√4、± 10 %）：" ++ fmtN (tV p20 / tV p5) 3 ++ " 倍", tOrdered p5 && tOrdered p20 && near (tV p20 / tV p5) 2 0.2)
  , ("髄鞘あり：太さ 2 倍（10 → 20 µm）で速さは 2 倍（節の式は同じで、間隔だけが 2 倍）", tOrdered m20 && near (tV m20 / tV m10) 2 1e-6)
  , ("弱すぎる刺激（1/20）では伝わらない：10 番の区画の V の最大 " ++ fmtN (tPa weak) 1 ++ " mV < −60", tV weak == 0 && tPa weak < -60 && tPa weak > -66) ]
  where
    p10 = measure 10 False 1
    m10 = measure 10 True 1
    p5 = measure 5 False 1
    p20 = measure 20 False 1
    m20 = measure 20 True 1
    weak = measure 10 False 0.05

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

-- 折れ線。gloss の Line は細いので、太さ w のかわりに少しずつずらして重ねる（線分ごとに四角を作るより軽い）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> Pictures [ Translate dx dy (Line pts) | (dx, dy) <- shifts ]
  _ -> Blank
  where shifts | w <= 1.2 = [(0, 0)]
               | w <= 1.7 = [(0, 0), (0.4, 0.6)]
               | otherwise = [(-0.5, -0.5), (0.5, -0.5), (0.5, 0.5), (-0.5, 0.5)]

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
