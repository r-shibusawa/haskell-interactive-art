-- ============================================
-- 02 膜は RC 回路 ─ 膜はイオンを少し通す抵抗 R と、電気をためるコンデンサ C を並べた回路と同じはたらきをする。
--   C · dV/dt = −(V − V静止) / R + I(t)　　時定数 τ = R·C
-- 電流を流しても電位はすぐには上がらず、τ だけたって 63.2% に届く。短い入力は小さく、続けて入れると足し合わさる。
-- 値：R = 100 MΩ、C = 100 pF → τ = 10 ms。電流 0.1 nA で最後は R·I = 10 mV 上がる。積分は RK4、きざみ 0.05 ms（固定）。
-- マウスを押しているあいだ電流を流す　↑↓ 電流の大きさ　← → 容量 C（τ が変わる）　スペース 自動の入力を止める／動かす　R もどす　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Fixed (mod')
import qualified Data.Vector.Unboxed as U
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

rMem02, vRest02, dt02, win02 :: Double
rMem02 = 100                                  -- ★ 膜の抵抗 [MΩ]
vRest02 = -65                                 -- 静止膜電位 [mV]
dt02 = 0.05                                   -- RK4 のきざみ [ms]
win02 = 320                                   -- 画面に出す時間の幅 [ms]

steps02 :: Int                                -- ★ 1 フレームに進める回数（20 × 0.05 = 1 ms）
steps02 = 20

data World = World { wC, wI :: !Double, wAuto :: !Bool, wV, wNow :: !Double, recT, recV, recI :: !(U.Vector Double) }

start02 :: World
start02 = World 100 0.1 True vRest02 0 U.empty U.empty U.empty

tauOf :: Double -> Double -> Double           -- MΩ × pF = µs → ms
tauOf r c = r * c * 1e-3

rcDeriv :: Double -> Double -> Double -> Double -> Double   -- [mV/ms]（MΩ × nA = mV）
rcDeriv iNa r c v = (negate (v - vRest02) + r * iNa) / tauOf r c

rcStep :: Double -> Double -> Double -> Double -> Double -> Double   -- RK4 で dt だけ進める（電流は 1 きざみのあいだ一定）
rcStep iNa r c dt v = clampv (v + (dt / 6) * (k1 + 2 * k2 + 2 * k3 + k4)) (-500) 500
  where
    f = rcDeriv iNa r c
    k1 = f v
    k2 = f (v + 0.5 * dt * k1)
    k3 = f (v + 0.5 * dt * k2)
    k4 = f (v + dt * k3)

-- 自動の入力（320 ms でくり返す）：長い入力 → 短い入力 1 発 → 短い入力 6 連発
autoInput :: Double -> Double
autoInput t
  | u >= 20 && u < 90 = 1
  | u >= 150 && u < 152 = 1
  | or [ u >= 220 + 6 * k && u < 222 + 6 * k | k <- [0 .. 5] ] = 1
  | otherwise = 0
  where u = t `mod'` win02

-- 静止から tEnd まで。every きざみごとに V を記録
rcRun :: (Double -> Double) -> Double -> Double -> Double -> Int -> U.Vector Double
rcRun iFn tEnd r c every = U.ifilter (\k _ -> (k + 1) `mod` every == 0) (U.drop 1 (U.scanl' (\v k -> rcStep (iFn (i2d k * dt02)) r c dt02 v) vRest02 (U.enumFromN 0 n)))
  where n = jsRound (tEnd / dt02) :: Int

main :: IO ()
main = runSketch (sketch "98-02 The membrane is an RC circuit" start02)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure start02
  , skStep  = \env _ w -> pure (advance (envDown env) w)
  , skDraw  = draw
  , skEvent = event }

advance :: Bool -> World -> World             -- pressed = マウスを押しているか
advance pressed w = go 0 (wV w) (wNow w) []
  where
    go :: Int -> Double -> Double -> [(Double, Double, Double)] -> World
    go k !v !t acc
      | k >= steps02 =
          let old = U.length (U.takeWhile (< t - win02) (recT w))
              new = reverse acc
          in w { wV = v, wNow = t, recT = slide old (recT w) [ a | (a, _, _) <- new ], recV = slide old (recV w) [ b | (_, b, _) <- new ], recI = slide old (recI w) [ c | (_, _, c) <- new ] }
      | otherwise =
          let iNa = wI w * min 1 ((if pressed then 1 else 0) + (if wAuto w then autoInput t else 0))
              v1 = rcStep iNa rMem02 (wC w) dt02 v
              t1 = t + dt02
          in go (k + 1) v1 t1 (if k `mod` 4 == 3 then (t1, v1, iNa) : acc else acc)

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "The membrane is an RC circuit: it rises slowly and adds up"
      "hold the mouse: inject current    Up / Down: current    Left / Right: capacitance C (changes tau)    Space: automatic input on / off    R: reset    S: save"
  , plotAxes g1 "" "membrane potential V (mV)" ticks yt
  , hDash g1 cyaC (vRest02 + vInf) ("final value Vrest + R I = " ++ fmtN (vRest02 + vInf) 1 ++ " mV")
  , hDash g1 vioC (vRest02 + 0.632 * vInf) "63.2 % (reached after one tau)"
  , drawCurve g1 yelC 2.5 (ix (recT w)) (recV w)
  , plotAxes g2 "time (ms)" "current I (nA)" ticks [0, 0.2, 0.4]
  , drawCurve g2 cyaC 2 (ix (recT w)) (recI w)
  -- 右：回路の絵と数字
  , circuit rx ry 230 170
  , noteS 15 ("R = " ++ showNum rMem02 ++ " MOhm") rx (ry + 206) inkC
  , noteS 15 ("C = " ++ fmtN (wC w) 0 ++ " pF") rx (ry + 230) inkC
  , bigNum rx (ry + 266) yelC "time constant tau = R C" (fmtN tau 1 ++ " ms")
  , noteS 15 ("I = " ++ fmtN (wI w) 2 ++ " nA") rx (ry + 330) cyaC
  , noteS 15 ("R I = " ++ fmtN vInf 1 ++ " mV") rx (ry + 354) cyaC
  , noteS 15 ("V now = " ++ fmtN (wV w) 2 ++ " mV") rx (ry + 390) inkC
  , notes 30 (envH env - 36) 22 dimC
      [ if wAuto w then "automatic input: long, then one short, then six short pulses" else "automatic input is off (hold the mouse button)"
      , "one 2 ms pulse is small; six in a row add up before they fade (temporal summation)" ]
  , drawSelfTest env selfTest ]
  where
    tau = tauOf rMem02 (wC w)
    vInf = rMem02 * wI w
    t1 = max win02 (wNow w)
    t0 = t1 - win02
    top = 112
    gW = envW env - 400
    hAll = envH env - top - 80
    ticks = takeWhile (<= t1) (iterate (+ 40) (i2d (ceilI (t0 / 40)) * 40))
    yTop = max 12 (i2d (ceilI (vInf * 1.15 / 4)) * 4)
    yt = takeWhile (<= vRest02 + yTop) (iterate (+ (if yTop > 24 then 8 else 4)) vRest02)
    g1 = G 80 top gW (hAll * 0.66) t0 t1 (vRest02 - 2) (vRest02 + yTop)
    g2 = G 80 (top + hAll * 0.66 + 46) gW (hAll * 0.34 - 70) t0 t1 0 0.42
    rx = 80 + gW + 40
    ry = top + 10

-- 膜の回路：抵抗 R と電池（V静止）の枝、コンデンサ C の枝が、外と内のあいだに並ぶ
circuit :: Float -> Float -> Float -> Float -> Picture
circuit x y w h = Pictures
  [ panelBox x y w h
  , Color (col inkC) (Pictures
      [ ln (x + 20, yt) (x + w - 20, yt), ln (x + 20, yb) (x + w - 20, yb)
      , ln (xa, yt) (xa, yt + 12)
      , thickPath 2 [ (xa + (if k == 0 || k == 6 then 0 else if odd k then 8 else -8), yt + 12 + i2f k * 7) | k <- [0 .. 6 :: Int] ]   -- 抵抗
      , ln (xa, yt + 54) (xa, ym + 22), ln (xa - 12, ym + 22) (xa + 12, ym + 22), lineW 4 (xa - 6, ym + 30) (xa + 6, ym + 30), ln (xa, ym + 30) (xa, yb)   -- 電池
      , ln (xb, yt) (xb, ym - 5), ln (xb - 14, ym - 5) (xb + 14, ym - 5), ln (xb - 14, ym + 5) (xb + 14, ym + 5), ln (xb, ym + 5) (xb, yb) ])   -- コンデンサ
  , note "outside" (x + 8) (y + 20) dimC
  , note "inside" (x + 8) (y + h - 8) dimC
  , noteS 15 "R" (xa + 16) (yt + 38) yelC
  , note "Vrest" (xa + 18) (ym + 32) dimC
  , noteS 15 "C" (xb + 20) (ym + 5) yelC ]
  where
    ln = lineW 2
    xa = x + w * 0.3
    xb = x + w * 0.7
    yt = y + 30
    yb = y + h - 30
    ym = (yt + yb) / 2

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just KU -> pure w { wI = clampv (wI w + 0.02) 0.02 0.4 }
  Just KD -> pure w { wI = clampv (wI w - 0.02) 0.02 0.4 }
  Just KR -> pure w { wC = clampv (wC w + 20) 20 400 }
  Just KL -> pure w { wC = clampv (wC w - 20) 20 400 }
  Just (KC ' ') -> pure w { wAuto = not (wAuto w) }
  Just (KC 'r') -> pure start02
  Just (KC 's') -> saveSvg "membrane_rc" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 長い入力のとき、V が 63.2% の線に届くまでの時間を目盛りで読もう。τ と合っている？
-- 2. → で C を大きくすると、上がり方と下がり方はどう変わる？ 最後の値（R·I）は変わる？
-- 3. 短い 1 発と 6 連発で、山の高さは何倍ちがう？ C を小さく（τ を短く）すると、足し合わせはどうなる？
-- 4. スペースで自動を止めて、マウスを「トン・トン・トン」と押す。どのくらいの速さで押すと足し合わさる？
-- 5. ★ rMem02 を 50 にすると、τ と R·I はそれぞれどうなる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("R = 100 MΩ、C = 100 pF の時定数は 10 ms", near (tauOf 100 100) 10 1e-12)
  , ("入力を入れつづけると、t = τ で最後の値の 63.2%（± 0.5%）：" ++ fmtN (fr * 100) 2 ++ "%", near fr 0.632 0.005)
  , ("RK4 の答え = 式 R·I·(1 − e^(−t/τ))（差 1e-6 mV 未満）、最後は R·I = 10 mV 上がる", U.length up == 100 && worst < 1e-6 && near (ix up 99 - vRest02) 10 1e-3)
  , ("入力を切ると、τ だけたって 36.8%（1/e、± 0.5%）に下がる", near ((ix dn 109 - vRest02) / (ix dn 99 - vRest02)) (exp (-1)) 0.005)
  , ("短い入力（2 ms）の山は R·I·(1 − e^(−0.2)) = 1.813 mV（± 0.001）", near pk1 (10 * (1 - exp (-0.2))) 1e-3)
  , ("2 発の答え = 1 発ずつの答えの和（重ね合わせ、差 1e-9 未満）で、山は 1 発より高い", U.length two > 0 && sup < 1e-9 && maxV two - vRest02 > pk1 * 1.5)
  , ("自動の入力の 6 連発の山は、1 発の山の 2 倍より高く、R·I はこえない", maxV six - vRest02 > 2 * pk1 && maxV six - vRest02 < 10) ]
  where
    every = jsRound (1 / dt02)                -- 1 ms ごとに記録
    pulse c = if c then 0.1 else 0
    up = rcRun (const 0.1) 100 100 100 every
    fr = (ix up 9 - vRest02) / 10
    worst = maxV (U.imap (\k v -> abs (v - (vRest02 + 10 * (1 - exp (negate (i2d (k + 1)) / 10))))) up)
    dn = rcRun (\t -> pulse (t < 100)) 110 100 100 every
    one = rcRun (\t -> pulse (t < 2)) 40 100 100 1
    pk1 = maxV one - vRest02
    two = rcRun (\t -> pulse (t < 2 || (t >= 6 && t < 8))) 40 100 100 1
    late = rcRun (\t -> pulse (t >= 6 && t < 8)) 40 100 100 1
    sup = maxV (U.zipWith3 (\a b c -> abs (a - vRest02 - (b - vRest02) - (c - vRest02))) two one late)
    six = rcRun (\t -> pulse (autoInput (t + 200) > 0)) 80 100 100 1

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

-- 新しい値を後ろに足し、前から k 個すてる（流れるグラフの記録。長さは限りがある）
slide :: Int -> U.Vector Double -> [Double] -> U.Vector Double
slide k old new = U.force (U.drop k (old U.++ U.fromList new))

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

panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Pictures [Color (col panelC) (rectTL x y w h), Color (col lineC) (frameTL 1 x y w h)]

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
