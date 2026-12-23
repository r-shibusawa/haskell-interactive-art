-- ============================================
-- 04 単収縮と強縮 ─ 筋に短い電気の刺激を 1 回入れると、力がぴくっと出て消える（単収縮）。間隔をつめると、消える前に次が重なり、
-- 力は大きく、でこぼこは小さくなる。でこぼこが見えなくなるくらい重なった状態が強縮（融合した強縮）。
-- 模型：力 = 単収縮 f(t) = P·(t/T)·e^(1 − t/T) の和（足し算だけの模型）。平均の力 = 刺激の回数 × 単収縮の面積（P·e·T）
-- 本物の筋の力は頭打ちになる。Q で「頭打ちの模型」F = Fmax·(1 − e^(−和/Fmax)) に切りかえ
-- ← → 刺激の周波数　1 2 3 遅い・中くらい・速い筋　Q 頭打ち　R 1 回だけ　スペース 止める／動かす　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.List (foldl')
import qualified Data.Vector.Unboxed as U
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

pk04, fmax04, ripple04, span04 :: Double
pk04 = 1                                      -- 単収縮の山（これを 1 とする）
fmax04 = 8                                    -- ★ 頭打ちの模型の最大の力（単収縮の何倍か）
ripple04 = 0.05                               -- ★ でこぼこ（最大 − 最小）÷ 平均 がこれより小さければ「融合した」とする約束
span04 = 1.5                                  -- 画面に出す時間 [s]

kinds04 :: [(String, Double)]                 -- ★ 筋の種類の名前と、山までの時間 T [s]
kinds04 = [("slow muscle", 0.090), ("medium muscle", 0.050), ("fast muscle", 0.030)]

data World = World { wHz, wKind :: !Int, wSat, wPaused :: !Bool, wT :: !Double, wStims :: ![Double], wNext :: !Double }   -- 周波数（0 = 1 回だけ）、刺激の時刻（新しい順）、次の刺激

world0 :: World
world0 = go (World 12 1 False False 1.2 [] 0)
  where go w = if wNext w < 1.2 then go (stimulate w) else w

main :: IO ()
main = runSketch (sketch "100-04 Twitch and tetanus" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> (pure $! world0)
  , skStep  = \_ dt w -> pure (if wPaused w then w else advance w { wT = wT w + min 0.05 (realToFrac dt) })
  , skDraw  = draw
  , skEvent = event }

stimulate :: World -> World                   -- 刺激を 1 回入れて、次の時刻を決める
stimulate w = w { wStims = wNext w : wStims w, wNext = wNext w + 1 / i2d (max 1 (wHz w)) }

advance :: World -> World
advance w = v { wStims = forceList (filter (>= wT v - span04 - 12 * tcOf v) (wStims v)) }   -- 消えた単収縮は忘れる
  where v = until (\u -> wHz u <= 0 || wNext u > wT u) stimulate w

tcOf :: World -> Double
tcOf w = snd (kindOf (wKind w))

kindOf :: Int -> (String, Double)
kindOf k = at' kinds04 k ("medium muscle", 0.050)

capF04 :: Double -> Double                    -- 頭打ちの模型
capF04 x = fmax04 * (1 - exp (negate x / fmax04))

sumF04 :: Double -> [Double] -> Double -> Double   -- 時刻 t の力 = 単収縮の和
sumF04 t st tc = foldl' (\s a -> s + twitchF (t - a) pk04 tc) 0 st

steady04 :: Double -> Double -> Double -> Double   -- 刺激をずっと続けたときの力（刺激から t 秒後、0 ≤ t ≤ 1/hz）。等比級数の和の式
steady04 t hz tc = pk04 * exp 1 / tc * exp (negate t / tc) * (t / (1 - q) + p * q / ((1 - q) * (1 - q)))
  where
    p = 1 / hz
    q = exp (negate p / tc)

data Stat = Stat { stHi, stMean, stRip :: !Double }   -- 1 周期の最大・平均・でこぼこ

statsBy :: Int -> (Double -> Double) -> Double -> Double -> Stat   -- 1 周期を n 点で調べる（f = 力の変えかた）
statsBy n f hz tc = Stat hi m ((hi - lo) / m)
  where
    vs = U.generate n (\k -> f (steady04 ((i2d k + 0.5) / i2d n / hz) hz tc))
    (lo, hi) = rangeV vs
    m = U.sum vs / i2d n

stats04, statsCap04 :: Double -> Double -> Stat    -- 足し算の模型と、頭打ちの模型
stats04 = statsBy 200 id
statsCap04 = statsBy 40 capF04

meanCap04 :: Double -> Double -> Double
meanCap04 hz tc = stMean (statsBy 24 capF04 hz tc)

fusionHz :: Double -> Double                  -- でこぼこが 5 % になる周波数（二分法）
fusionHz tc = go (0 :: Int) 1 400
  where go k a b | k >= 50 = (a + b) / 2
                 | stRip (stats04 m tc) > ripple04 = go (k + 1) m b
                 | otherwise = go (k + 1) a m
          where m = (a + b) / 2

-- 右のグラフの表：1〜60 回/s の（周波数、平均の力、でこぼこ [%]）。前もって 1 回だけ計算する
tableOf :: Bool -> Int -> [(Double, Double, Double)]
tableOf sat k = at' (if sat then tabCap else tabSum) k []

tabSum, tabCap :: [[(Double, Double, Double)]]
tabSum = [ [ (f, f * pk04 * exp 1 * tc, 100 * stRip (stats04 f tc)) | f <- [1 .. 60] ] | (_, tc) <- kinds04 ]
tabCap = [ [ (f, meanCap04 f tc, 100 * stRip (statsCap04 f tc)) | f <- [1 .. 60] ] | (_, tc) <- kinds04 ]

fusions04 :: [Double]                         -- 3 つの筋の、融合する周波数
fusions04 = map (fusionHz . snd) kinds04

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Twitch and tetanus: closer stimuli overlap, so the force gets larger and smoother"
      ("<- ->: stimuli " ++ (if on then show (wHz w) ++ " /s (every " ++ fmtN (1000 / hz) 0 ++ " ms)" else "one only") ++ "    1 2 3: " ++ nm ++ " (T = " ++ fmtN (tc * 1000) 0 ++ " ms)    Q: saturating model " ++ (if sat then "ON" else "OFF") ++ "    R: one twitch    Space: stop / go    S: save")
  -- 左上：力の流れ
  , plotAxes g "time (s), right = now" "force (peak of one twitch = 1)" [-1.5, -1, -0.5, 0] [0, dy .. hi]
  , Pictures [ curveXY g (colA 110 skyC) 1.2 [ (a + d - now, twitchF d pk04 tc) | k <- [0 .. 84 :: Int], let d = i2d k * tc / 12 ] | a <- wStims w ]   -- 1 回ずつの単収縮
  , curveXY g (col orgC) 3 [ (t, cap (sumF04 (now + t) (wStims w) tc)) | k <- [0 .. 380 :: Int], let t = -span04 + span04 * i2d k / 380 ]
  , Color (col yelC) (Pictures [ lineW 2 (gX g t, gy g + gh g) (gX g t, gy g + gh g - 10) | a <- wStims w, let t = a - now, t >= -span04, t <= 0 ])
  , legend (gx g + 14) (gy g + 16) [(orgC, if sat then "force (sum, saturating)" else "force (sum)"), (skyC, "each twitch"), (yelC, "stimulus")]
  -- 左下：いまの状態
  , noteS 18 state 80 562 yelC
  , if on then notes 80 596 26 inkC ["mean force " ++ fmtN (if sat then meanCap04 hz tc else stMean st) 2 ++ " (x the peak of one twitch)", "ripple " ++ fmtN ripNow 1 ++ " %   ((max - min) / mean)"] else Blank
  , note ("this muscle fuses at (ripple 5 %, adding model) = " ++ fmtN fz 1 ++ " /s") 80 656 grnC
  , note "No sharp border: \"fused\" just means ripple below 5 % by our rule" 80 682 dimC
  , if sat then Blank else notes 80 702 18 dimC ["The adding model keeps growing after fusion.", "A real muscle saturates (try Q)"]
  -- 右：周波数と、力・でこぼこ
  , plotAxes g2 "stimuli per second" "mean force (x one twitch)" [0, 10 .. 60] (if sat then [0, 2 .. 10] else [0, 5 .. 25])
  , plotAxes g3 "stimuli per second" "ripple (%)" [0, 10 .. 60] [0, 50 .. 200]
  , Pictures [ Pictures [curveXY g2 c sw [ (f, a) | (f, a, _) <- tab ], curveXY g3 c sw [ (f, b) | (f, _, b) <- tab ]]
             | k <- [0 .. 2], let me = k == wKind w, let c = col (if me then orgC else lineC), let sw = if me then 2.5 else 1.5, let tab = tableOf sat k ]
  , if fz < 60 then vLine g3 (col grnC) 1 fz else Blank
  , if on then Pictures [dotAt g2 yelC 11 hz (if sat then meanCap04 hz tc else stMean st), dotAt g3 yelC 11 hz ripNow] else Blank
  , note "green line = fusion frequency" 920 716 dimC
  , toyNote env, drawSelfTest env selfTest ]
  where
    (nm, tc) = kindOf (wKind w)
    on = wHz w > 0
    hz = i2d (wHz w)
    sat = wSat w
    now = wT w
    cap = if sat then capF04 else id
    st = stats04 hz tc
    fz = at' fusions04 (wKind w) 0
    ripNow = 100 * stRip (if sat then statsCap04 hz tc else st)
    hi = max 3 (i2d (ceilI ((if on then cap (stHi st) else 1) * 1.15)))
    dy = if hi > 12 then 5 else if hi > 6 then 2 else 1
    g = graph 80 150 760 330 (-span04) 0 0 hi
    g2 = graph 920 150 310 210 0 60 0 (if sat then 10 else 25)
    g3 = graph 920 450 310 200 0 60 0 200
    state | not on = "one twitch only"
          | stRip st < ripple04 = "fused tetanus: ripple is below 5 %"
          | stRip st > 1.5 = "separate twitches"
          | otherwise = "unfused tetanus: twitches overlap but still wave"

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just KR -> let h = min 60 (wHz w + (if wHz w >= 20 then 2 else 1)) in pure w { wHz = h, wNext = min (wNext w) (wT w + 1 / i2d h) }
  Just KL -> pure w { wHz = max 1 (wHz w - (if wHz w > 20 then 2 else 1)) }
  Just (KC c) | c >= '1' && c <= '3' -> pure w { wKind = fromEnum c - fromEnum '1' }
  Just (KC 'q') -> pure w { wSat = not (wSat w) }
  Just (KC 'r') -> pure w { wHz = 0, wStims = [wT w + 0.05] }
  Just (KC ' ') -> pure w { wPaused = not (wPaused w) }
  Just (KC 's') -> saveSvg "twitch_and_tetanus" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. R で単収縮を 1 回見てから、→ で周波数を上げよう。単収縮どうしが重なり始めるのは何回/s？
-- 2. 1（遅い筋）と 3（速い筋）では、融合する周波数はどちらが低い？ T との関係は？（掛け算してみる）
-- 3. 01 では 1 つの単位は 8〜35 回/s でしか発火しない。それなのに体の力がなめらかなのはなぜ？（単位ごとに時刻がずれている）
-- 4. ★ ripple04 を 0.01 にすると、融合する周波数はどれだけ上がる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("単収縮を 60 回足した値 = 続けたときの式（差 " ++ toExpN 1 worst ++ " < 1e-9）", worst < 1e-9)
  , ("50 回/s の平均の力 " ++ fmtN (stMean a) 2 ++ " は、単収縮の山の 3 倍より大きい", stMean a > 3 * pk04)
  , ("平均の力 = 周波数 × 単収縮の面積 P·e·T（" ++ fmtN (50 * exp 1 * 0.05) 2 ++ "、0.1 % 以内）", abs (stMean a / (50 * exp 1 * 0.05) - 1) < 1e-3 && abs (stMean b / (10 * exp 1 * 0.05) - 1) < 1e-3)
  , ("でこぼこ：50 回/s（" ++ fmtN (stRip a * 100) 1 ++ " %）< 10 回/s（" ++ fmtN (stRip b * 100) 0 ++ " %）", stRip a < stRip b && stRip a < 0.05 && stRip b > 0.3)
  , ("周波数を上げると、でこぼこは減りつづける（1〜60 回/s）", and (zipWith (>) rips (drop 1 rips)))
  , ("遅い筋のほうが低い周波数で融合する（" ++ fmtN f1 1 ++ " < " ++ fmtN f3 1 ++ " 回/s）。周波数 × T は同じ", f1 < f3 && abs (f1 * 0.09 / (f3 * 0.03) - 1) < 1e-3)
  , ("頭打ちの模型では、力は Fmax = " ++ showNum fmax04 ++ " を超えない", meanCap04 60 0.09 < fmax04 && meanCap04 60 0.09 > 0.75 * fmax04 && meanCap04 5 0.05 < 5 * exp 1 * 0.05) ]
  where
    st = [ i2d k / 10 | k <- [0 .. 59 :: Int] ]
    worst = foldl' max 0 [ abs (sumF04 (5.9 + d) st 0.05 - steady04 d 10 0.05) | k <- [0 .. 50 :: Int], let d = i2d k / 500 ]
    a = stats04 50 0.05
    b = stats04 10 0.05
    rips = [ stRip (stats04 f 0.05) | f <- [1 .. 60] ]
    f1 = fusionHz 0.09
    f3 = fusionHz 0.03

-- ==================================================
-- ここから下は「筋肉と運動の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（体育館と黒板：深い緑がかった石板の地、チョークの白、あたたかいオレンジ = 筋・力、空色 = 電気・はかった値）
type RGB = (Float, Float, Float)

bgC, inkC, orgC, skyC, grnC, redC, yelC, vioC, dimC, panelC, lineC, faintC :: RGB
bgC = (20, 34, 32)                            -- 背景（黒板）
inkC = (240, 240, 230)                        -- 文字（チョークの白）
orgC = (255, 164, 84)
skyC = (122, 204, 246)
grnC = (150, 226, 150)
redC = (255, 116, 104)
yelC = (250, 222, 120)
vioC = (200, 176, 250)
dimC = (156, 176, 168)
panelC = (27, 45, 42)
lineC = (72, 98, 92)
faintC = (42, 64, 60)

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

ceilI :: Double -> Int
ceilI v = ceiling (clampv v (-1e15) 1e15)

-- 配列の最小と最大
rangeV :: U.Vector Double -> (Double, Double)
rangeV v = (U.foldl' min (1 / 0) v, U.foldl' max (-1 / 0) v)

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

-- リストの要素を全部、今すぐ計算する
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs

-- 数を書く（小数 d 桁。"-0.00" は "0.00" に。負の印 "−" は、画面では "-" になる）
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

-- 仮数と指数で書く（例 6.7e-9。JavaScript の v.toExponential(d)）
toExpN :: Int -> Double -> String
toExpN d v
  | not (isFin v) || v == 0 = fmtN v d
  | otherwise = (if v < 0 then "-" else "") ++ take 1 ds ++ (if d > 0 then "." ++ drop 1 ds else "") ++ "e" ++ (if e >= 0 then "+" else "-") ++ show (abs e)
  where
    (n, e) = digitsOf (d + 1) v
    ds = show n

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

-- ---- 単収縮（1 回の発火で生まれる小さな力）：f(t) = P·(t/T)·e^(1 − t/T)。t = T で山 P になる（2 次の臨界減衰の応答）
twitchF :: Double -> Double -> Double -> Double
twitchF t pk tc = if t <= 0 then 0 else pk * (t / tc) * exp (1 - t / tc)

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

graph :: Float -> Float -> Float -> Float -> Double -> Double -> Double -> Double -> G
graph x y w h x0 x1 y0 y1 = G x y w h x0 x1 y0 y1

unitPos :: Double -> Double -> Double -> Float
unitPos v a b = d2f (clampv ((v - a) / (b - a)) 0 1)   -- 枠からはみ出さない

gX, gY :: G -> Double -> Float
gX g v = gx g + unitPos v (gx0 g) (gx1 g) * gw g
gY g v = gy g + gh g - unitPos v (gy0 g) (gy1 g) * gh g

-- 枠・目もりの線・数字・軸の名前（単位つき）
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures [plotPanel g xt yt, plotNames g xl yl xt yt]

plotPanel :: G -> [Double] -> [Double] -> Picture
plotPanel g xt yt = Pictures
  [ Color (col panelC) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Pictures [ vLine g (col faintC) 1 v | v <- xt ]
  , Pictures [ hLine g (col faintC) 1 v | v <- yt ]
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
               | w <= 2.3 = [(-0.5, -0.5), (0.5, -0.5), (0.5, 0.5), (-0.5, 0.5)]
               | otherwise = [(0, 0), (-0.8, -0.8), (0.8, -0.8), (0.8, 0.8), (-0.8, 0.8)]

-- (横の値, たての値) の列を折れ線に。横が枠の外の点は描かない
curveXY :: G -> Color -> Float -> [(Double, Double)] -> Picture
curveXY g c sw ps = Color c (polyline sw [ (gX g x, gY g y) | (x, y) <- ps, isFin y, x >= gx0 g, x <= gx1 g ])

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

-- 左上の見出しと操作の説明（操作は 4 つの空白で区切って書く。幅に合わせて、その切れ目で折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [say t 30 36 20 (col inkC), notes 30 60 18 dimC (wrapText (envW env - 60) s)]

wrapText :: Float -> String -> [String]
wrapText w = go "" . items
  where
    items s = case breakGap s of
      (a, "") -> [a]
      (a, b) -> a : items (dropWhile (== ' ') b)
    breakGap s = if null s || take 4 s == "    " then ("", s) else let (a, b) = breakGap (drop 1 s) in (take 1 s ++ a, b)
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

toyNote :: Env -> Picture                     -- 左下の 1 行
toyNote env = note "a model for learning - not for diagnosis or health decisions" 30 (envH env - 14) dimC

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
drawSelfTest env rs = say (selfTestLine rs) (envW env - 210) (envH env - 14) 14 (col (if all snd rs then grnC else redC))
