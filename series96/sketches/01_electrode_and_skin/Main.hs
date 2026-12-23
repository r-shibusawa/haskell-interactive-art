-- ============================================
-- 01 電極と皮膚 ─ 電極と皮膚の境目を「半電池の電圧 E + （抵抗 Rp と容量 Cp の並列）+ 直列抵抗 Rs」の回路（模型）で表す。
-- インピーダンスは Z(f) = Rs + Rp / (1 + j·2πf·Rp·Cp)。低い周波数では Rs + Rp、高い周波数では Rs だけになる（低いほど通りにくい）。
-- 増幅器の入力インピーダンス Zin との分圧 Zin / (Zin + Z) で、信号がどれだけ増幅器に届くかも計算する。値は模型の目安
-- G ゲルあり／乾いた電極　↑↓ Rp　Z 増幅器の Zin　← → 読み取る周波数　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Fixed (mod')
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

data Elec = Elec { eRs, eRp, eCp :: !Double } -- 電極：Rs（kΩ）、Rp（kΩ）、Cp（nF）

pre01 :: [(String, Elec)]                     -- ★ 模型の目安
pre01 = [("gel (Ag/AgCl)", Elec 0.3 50 47), ("dry electrode", Elec 1 1000 10)]

zin01 :: [Double]                             -- ★ 増幅器の入力インピーダンス（MΩ）
zin01 = [1, 10, 100]

ehc01 :: Double                               -- 半電池の電圧（V）。Ag/AgCl 電極でおよそ 0.2 V
ehc01 = 0.22

data World = World { wPre :: !Int, wE :: !Elec, wZi :: !Int, wF :: !Double }

world0 :: World
world0 = World 0 (elec01 0) 1 10

elec01 :: Int -> Elec
elec01 k = snd (at' pre01 k ("", Elec 1 1 1))

main :: IO ()
main = runSketch (sketch "96-01 Electrode and skin" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure world0
  , skDraw  = draw
  , skEvent = event }

-- 電極と皮膚のインピーダンス（kΩ、複素数 = (実部, 虚部)）
zElec :: Double -> Elec -> (Double, Double)
zElec f (Elec rs rp cp) = (rs + rp / d, (-rp * wt) / d)
  where wt = 2 * pi * f * rp * 1e3 * cp * 1e-9
        d = 1 + wt * wt

absC :: (Double, Double) -> Double
absC (re, im) = hypot re im

zAbs :: Double -> Elec -> Double
zAbs f e = absC (zElec f e)

cornerHz :: Elec -> Double                    -- Rp と Cp の並列が Rp/√2 になる周波数
cornerHz (Elec _ rp cp) = 1 / (2 * pi * rp * 1e3 * cp * 1e-9)

-- 増幅器に届く割合 Zin / (Zin + Z)（複素数）。zinM は MΩ
reach01 :: Double -> Elec -> Double -> (Double, Double)
reach01 f e zinM = ((zin * dr) / den, (-zin * im) / den)
  where (re, im) = zElec f e
        zin = zinM * 1000
        dr = zin + re
        den = dr * dr + im * im

fmtR :: Double -> String
fmtR k = if k >= 1000 then fmtN (k / 1000) 2 ++ " Mohm" else fmtN k (if k < 10 then 2 else 1) ++ " kohm"

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Electrode and skin: low frequencies pass less easily (impedance |Z(f)|)"
      ("G: " ++ name ++ "    Up/Down: Rp = " ++ fmtR (eRp e) ++ "    Z: amplifier Zin = " ++ showNum zin ++ " Mohm    <- ->: read at " ++ fTxt ++ " Hz    S: save")
  , circuit (envFrame env)
  , note ("E = " ++ showNum ehc01 ++ " V (DC), Rs " ++ fmtR (eRs e) ++ ", Rp " ++ fmtR (eRp e)) 76 146 inkC
  , note ("Cp = " ++ showNum (eCp e) ++ " nF    corner fc = 1/(2pi Rp Cp) = " ++ fmtN (cornerHz e) 1 ++ " Hz") 76 164 inkC
  , note "Z(f) = Rs + Rp / (1 + j 2pi f Rp Cp)" 76 343 inkC
  -- 右上：|Z(f)|（両対数）
  , plotAxes gZ "frequency (Hz)" "|Z(f)| (kohm)  green = now, grey = the other one" decades [0.1, 1, 10, 100, 1000, 10000]
  , Color (colA 22 greenC) (rectTL (gx gZ) (gy gZ) (gX gZ 150 - gx gZ) (gh gZ))
  , note "ECG band (0.05-150 Hz)" (gx gZ + 8) (gy gZ + gh gZ - 8) dimC
  , curveXY gZ dimC 1.2 [ (f, zAbs f o) | f <- fs ]
  , curveXY gZ greenC 2.5 [ (f, zAbs f e) | f <- fs ]
  , vLine gZ (col amberC) 1 fq
  , dotAt gZ amberC 9 fq za
  -- 右下：増幅器に届く割合
  , plotAxes gR "frequency (Hz)" ("reaching the amplifier |Zin / (Zin + Z)| (%)  Zin = " ++ showNum zin ++ " Mohm") decades [0, 25, 50, 75, 100]
  , curveXY gR dimC 1.2 [ (f, 100 * absC (reach01 f o zin)) | f <- fs ]
  , curveXY gR greenC 2.5 [ (f, 100 * absC (reach01 f e zin)) | f <- fs ]
  , vLine gR (col amberC) 1 fq
  , dotAt gR amberC 9 fq (100 * ra)
  -- 左下：読み取る周波数の正弦波（からだの 1 mV → 増幅器の入口）
  , plotAxes gT "time (periods)" (fTxt ++ " Hz, 1 mV: grey = body, green = amplifier") [0, 1, 2, 3] [-1, 0, 1]
  , curveXY gT dimC 1.2 [ (u, sin (2 * pi * (u + sh))) | u <- us ]
  , curveXY gT greenC 2 [ (u, ra * sin (2 * pi * (u + sh) + rph)) | u <- us ]
  , note ("at " ++ fTxt ++ " Hz: |Z| = " ++ fmtR za ++ ", phase " ++ fmtN (atan2 (snd zc) (fst zc) * 180 / pi) 1 ++ " deg") 70 630 amberC
  , note ("reaches the amplifier: " ++ fmtN (100 * ra) 2 ++ " %") 70 650 amberC
  , note ("f -> 0: |Z| -> Rs + Rp = " ++ fmtR (eRs e + eRp e) ++ ",  f -> inf: |Z| -> Rs = " ++ fmtR (eRs e)) 70 678 inkC
  , notes 70 706 20 dimC
      [ "The half-cell voltage E is DC, about " ++ show (jsRound (ehc01 * 1000)) ++ " times the ECG (about 1 mV). What the difference of two electrodes leaves"
      , "is removed by a high-pass filter (06). A large Z that differs between electrodes turns common-mode hum into"
      , "a difference (02). Keep Zin much larger than Z." ]
  , drawSelfTest env selfTest ]
  where
    e = wE w
    fq = wF w
    name = fst (at' pre01 (wPre w) ("", e))
    o = elec01 (1 - wPre w)                   -- もう一方の電極
    zin = at' zin01 (wZi w) 1
    fTxt = fmtN fq (if fq < 10 then 2 else 0)
    decades = [0.1, 1, 10, 100, 1000, 10000]
    fs = [ 0.1 * 10 ** (i2d k / 40) | k <- [0 .. 200] ]
    gZ = logX (logY (graph 660 125 560 230 0.1 10000 0.1 10000))
    gR = logX (graph 660 440 560 200 0.1 10000 0 100)
    gT = graph 70 440 500 130 0 3 (-1.2) 1.2
    zc = zElec fq e
    za = absC zc
    rc = reach01 fq e zin
    ra = absC rc
    rph = atan2 (snd rc) (fst rc)
    us = [ 3 * i2d k / 240 | k <- [0 .. 240] ]
    sh = fromIntegral (envFrame env) * 0.01 `mod'` 1

-- 左上：電極と皮膚の境目の回路（模型）
circuit :: Int -> Picture
circuit frame = Pictures
  [ panelBox 60 125 510 230
  , note "circuit of the electrode-skin contact (model)" 60 117 inkC
  , Color (col inkC) (Pictures (ringAt 105 y 34 1.5 : map wire
      [ (122, y, 160, y), (160, y - 14, 160, y + 14), (168, y, 205, y), (265, y, 300, y), (300, y - 35, 300, y + 35), (300, y - 35, 330, y - 35)
      , (300, y + 35, 348, y + 35), (356, y + 35, 420, y + 35), (348, y + 23, 348, y + 47), (356, y + 23, 356, y + 47), (390, y - 35, 420, y - 35)
      , (420, y - 35, 420, y + 35), (420, y, 500, y), (460, y, 460, y + 30), (460, y + 66, 460, y + 84), (448, y + 84, 472, y + 84), (453, y + 89, 467, y + 89)
      , (500, y - 24, 500, y + 24), (500, y + 24, 544, y), (544, y, 500, y - 24) ] ++ [lineW 3 (168, y - 7) (168, y + 7)]))
  , Color (col greenC) (polyline 1.5 [ (94 + i2f k * 1.1, y - 6 * sin (i2f k / 20 * 2 * pi + i2f frame * 0.08)) | k <- [0 .. 20] ])
  , resBox 205 y 60 "Rs", resBox 330 (y - 35) 60 "Rp"
  , Color (col panelC) (rectTL 451 (y + 30) 18 36), Color (col inkC) (frameTL 1.5 451 (y + 30) 18 36)
  , note "Cp" 322 (y + 60) amberC, note "E" 158 (y - 18) amberC, note "Zin" 476 (y + 52) cyanC, note "amp" 510 (y - 28) dimC, note "body" 82 (y + 36) dimC ]
  where
    y = 235
    wire (x1, y1, x2, y2) = lineW 1.5 (x1, y1) (x2, y2)
    resBox x yy bw s = Pictures [Color (col panelC) (rectTL x (yy - 9) bw 18), Color (col inkC) (frameTL 1.5 x (yy - 9) bw 18), sayC s (x + bw / 2) (yy - 13) 14 (col amberC)]

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just (KC 'g') -> let k = 1 - wPre w in pure w { wPre = k, wE = elec01 k }
  Just KU -> pure w { wE = e { eRp = min 5000 (roundPrec 3 (eRp e * 2)) } }
  Just KD -> pure w { wE = e { eRp = max 5 (roundPrec 3 (eRp e / 2)) } }
  Just (KC 'z') -> pure w { wZi = (wZi w + 1) `mod` length zin01 }
  Just KR -> pure w { wF = min 10000 (roundPrec 3 (wF w * 10 ** 0.25)) }
  Just KL -> pure w { wF = max 0.1 (roundPrec 3 (wF w / 10 ** 0.25)) }
  Just (KC 's') -> saveSvg "electrode_and_skin" env (draw env w) >> pure w
  _ -> pure w
  where e = wE w

-- ---------- やってみよう ----------
-- 1. G でゲルあり・乾いた電極を切りかえよう。10 Hz での |Z| は何倍ちがう？ 1000 Hz では？
-- 2. 乾いた電極で Z を押して Zin を 1 MΩ にすると、低い周波数の信号は何 % しか届かない？ 100 MΩ なら？
-- 3. ↑↓ で Rp を変えると、折れ点 fc はどちらへ動く？ 式 fc = 1/(2π·Rp·Cp) で確かめよう
-- 4. ★ pre01 に自分の電極（たとえば Rp = 200 kΩ、Cp = 22 nF）を足して、心電図の帯でのようすをくらべよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("f → 0 で |Z| = Rs + Rp（相対誤差 1e-9 以内。ゲルあり・乾いた電極の両方）", length es == 2 && all (\q -> near (zAbs 1e-7 q / (eRs q + eRp q)) 1 1e-9) es)
  , ("f → ∞ で |Z| = Rs（相対誤差 1e-6 以内）", all (\q -> near (zAbs 1e10 q / eRs q) 1 1e-6) es)
  , ("|Z(f)| は周波数が上がると必ず小さくなる（0.01 Hz〜2 MHz の 101 点）", all (\q -> let v = [ zAbs (0.01 * 10 ** (i2d k / 12)) q | k <- [0 .. 100] ] in and (zipWith (>) v (drop 1 v))) es)
  , ("折れ点 fc = " ++ fmtN fc 1 ++ " Hz では、並列の部分が Rp/2 − j·Rp/2（大きさ Rp/√2、位相 −45°）", near (zr - eRs p) (eRp p / 2) 1e-9 && near zi (-eRp p / 2) 1e-9 && fc > 60 && fc < 75)
  , ("複素数の計算 = 閉じた式（3 Hz・68 Hz・900 Hz、相対誤差 1e-12 以内）", all (\f -> near (zAbs f p / closed f) 1 1e-12) [3, 68, 900])
  , ("乾いた電極・Zin = 1 MΩ：1 Hz では約半分（" ++ fmtN (100 * m1) 1 ++ " %）しか届かず、1000 Hz ではほぼ全部（" ++ fmtN (100 * m2) 1 ++ " %）", near m1 0.5 0.02 && m2 > 0.98 && m2 < 1)
  , ("直流での分圧 = Zin / (Zin + Rs + Rp)（1e-9 以内）、10 Hz では乾いた電極の |Z| がゲルありより大きい", near (fst (reach01 1e-7 d 10)) (10000 / (10000 + eRs d + eRp d)) 1e-9 && zAbs 10 d > 5 * zAbs 10 p) ]
  where
    es = map snd pre01
    p = elec01 0
    d = elec01 1
    fc = cornerHz p
    (zr, zi) = zElec fc p
    closed f = let u = 2 * pi * f * eRp p * eCp p * 1e-6 in sqrt ((eRs p + eRp p / (1 + u ^ (2 :: Int))) ^ (2 :: Int) + ((eRp p * u) / (1 + u ^ (2 :: Int))) ^ (2 :: Int))
    m1 = absC (reach01 1 d 1)
    m2 = absC (reach01 1000 d 1)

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

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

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

panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Pictures [Color (col panelC) (rectTL x y w h), Color (col lineC) (frameTL 1 x y w h)]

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
