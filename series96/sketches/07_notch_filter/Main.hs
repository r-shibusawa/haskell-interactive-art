-- ============================================
-- 07 ノッチフィルタ ─ 電源のハム（50 Hz か 60 Hz）だけをねらって取るフィルタ。心電図（模型、fs = 1000 Hz）にハム 0.3 mV を足し、
-- 2 次の IIR ノッチ（RBJ の式）に 1 サンプルずつ通す。Q が大きいほど取る幅（f0 / Q）はせまく、まわりの周波数は残るが、
-- 極が単位円に近づいて「鳴り（リンギング）」が長く続く。Q が小さいと、すぐ静まるかわりに心電図の成分までけずる
-- 1 / 2 ノッチを 50 / 60 Hz に　H ハムを 50 / 60 Hz に　↑↓ Q　スペース 止める／動かす　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.|.))
import Data.Fixed (mod')
import Data.List (foldl')
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

fs07, dur07, hum07 :: Double
fs07 = 1000                                   -- ★ サンプリング周波数（Hz）
dur07 = 10                                    -- ★ 長さ（秒）
hum07 = 0.3                                   -- ★ ハムの大きさ（mV）

qs07 :: [Double]                              -- ★ えらべる Q
qs07 = [1, 2, 5, 10, 20, 35, 60]

data World = World
  { wF0, wHumF :: !Double, wQi :: !Int, wRun :: !Bool, wT :: !Double
  , wC :: !BQ, wIn, wOut, wRes, wImp :: !(U.Vector Double) }   -- 係数、入力、出力、出力 − もと、鳴り

world0 :: World
world0 = rebuild07 (World 50 50 3 True 0 (BQ 1 0 0 0 0) U.empty U.empty U.empty U.empty)

main :: IO ()
main = runSketch (sketch "96-07 Notch filter" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure world0
  , skStep  = \_ dt w -> pure (if wRun w then w { wT = (wT w + realToFrac dt) `mod'` (dur07 - 3) } else w)
  , skDraw  = draw
  , skEvent = event }

clean07 :: U.Vector Double
clean07 = ecgWave (floorI (fs07 * dur07)) fs07 (beatTimes dur07 72 0.03 7)

qOf :: World -> Double
qOf w = at' qs07 (wQi w) 10

rebuild07 :: World -> World
rebuild07 w = w { wC = c, wIn = x, wOut = out, wRes = U.zipWith (-) out clean07, wImp = U.imap (\i v -> if i == 0 then v - b0 c else v) (bqRun c (impulse 400)) }
  where                                       -- wRes = 取りきれなかった分 + けずりすぎた分。wImp = インパルス応答（最初の 1 点をのぞく = 鳴りの部分）
    c = bqMake Notch fs07 (wF0 w) (qOf w)
    x = U.imap (\i v -> v + hum07 * sin ((2 * pi * wHumF w * i2d i) / fs07)) clean07
    out = bqRun c x

impulse :: Int -> U.Vector Double             -- 1 点だけ 1 の入力
impulse n = U.generate n (\i -> if i == 0 then 1 else 0)

poleRadius, poleAngle :: BQ -> Double         -- 極の半径（2 つの極は複素共役で、積が a2）と角度
poleRadius c = sqrt (a2 c)
poleAngle c = acos (clampv (negate (a1 c) / (2 * sqrt (a2 c))) (-1) 1)

ringTime :: BQ -> Double -> Double            -- 鳴りが 1/e になるまでの時間（秒）
ringTime c fs = -1 / (fs * log (poleRadius c))

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Notch filter: remove only the hum. Q sets the width and the ringing"
      ("1 / 2: notch f0 = " ++ showNum f0 ++ " Hz    H: hum = " ++ showNum fh ++ " Hz    Up/Down: Q = " ++ showNum q ++ "    Space: stop / go    S: save    (filters in general: series 5)")
  , plotAxes gA "time (s)" ("input: ECG model + " ++ showNum fh ++ " Hz hum (mV)") tk [-0.5, 0, 0.5, 1]
  , drawTrace gA (wIn w) amberC 1.2 i0 nW fs07 t0
  , plotAxes gB "time (s)" "output: after the notch (mV)   grey = the original ECG" tk [-0.5, 0, 0.5, 1]
  , drawTrace gB clean07 dimC 1 i0 nW fs07 t0
  , drawTrace gB (wOut w) greenC 1.5 i0 nW fs07 t0
  , plotAxes gC "time (s)" "output - original (mV, enlarged) = hum left + ringing" tk [-0.1, -0.05, 0, 0.05, 0.1]
  , drawTrace gC (wRes w) roseC 1.2 i0 nW fs07 t0
  -- 右上：周波数特性（同じ係数から）
  , plotAxes gH "frequency (Hz)" "gain 20 log10|H(f)| (dB)" [0, 50, 100, 150] [-40, -30, -20, -10, 0]
  , curveXY gH greenC 2 [ (f, 20 * log10 (max 1e-6 (bqMag c f fs07))) | k <- [0 .. 600 :: Int], let f = 150 * i2d k / 600 ]
  , vLine gH (col amberC) 1 fh
  , note "hum" (gX gH fh + 4) (gy gH + gh gH - 8) amberC
  -- 右中：極と零点（単位円）
  , note "poles (x), zeros (o)" 800 346 inkC
  , Color (col lineC) (Pictures [ringAt cx cy (2 * r0) 1, Line [(cx - r0 - 14, cy), (cx + r0 + 14, cy)], Line [(cx, cy - r0 - 14), (cx, cy + r0 + 14)]])
  , Pictures [ Pictures [Color (col greenC) (ringAt (cx + r0 * d2f (cos za)) (cy - s * r0 * d2f (sin za)) 11 2), cross 5 (cx + r0 * d2f (pr * cos pa)) (cy - s * r0 * d2f (pr * sin pa))] | s <- [1, -1] ]
  -- 拡大図：零点のまわり（0.14 の幅を拡大）
  , panelBox zx zy zw zw
  , note "zoom on the zero" zx (zy - 8) dimC
  , Color (col lineC) (polyline 1.5 [ (x, y) | k <- [-40 .. 40 :: Int], let a = za + i2d k * 0.002, let (x, y) = zoomAt (cos a) (sin a), x > zx, x < zx + zw, y > zy, y < zy + zw ])
  , Color (col greenC) (ringAt (zx + zw / 2) (zy + zw / 2) 12 2)
  , let (x, y) = zoomAt (pr * cos pa) (pr * sin pa) in cross 6 (clampF (zx + 6) (zx + zw - 6) x) (clampF (zy + 6) (zy + zw - 6) y)
  -- 右下：鳴り（インパルス応答）と数字
  , plotAxes gI "time (s)" "ringing: output after a one-point impulse" [0, 0.1, 0.2, 0.3, 0.4] [0]
  , drawTrace gI (wImp w) amberC 1.2 0 400 fs07 0
  , note ("width (-3 dB) ~ f0 / Q = " ++ fmtN (f0 / q) 1 ++ " Hz    pole radius r = " ++ fmtN pr 4 ++ "    ringing falls to 1/e in ~ " ++ fmtN (1000 * ringTime c fs07) 0 ++ " ms") 70 746 inkC
  , note ("RMS of output - original, last 2 s = " ++ fmtN (1000 * rmsIn (U.length (wRes w) - 2000) 2000 (wRes w)) 1 ++ " uV (hum alone " ++ fmtN (1000 * hum07 / sqrt 2) 0 ++ " uV)" ++ (if off then "  <- notch and hum differ" else "")) 70 768 (if off then roseC else dimC)
  , drawSelfTest env selfTest ]
  where
    f0 = wF0 w
    fh = wHumF w
    q = qOf w
    c = wC w
    off = f0 /= fh
    i0 = floorI (wT w * fs07)
    nW = 3000
    t0 = i2d i0 / fs07
    tk = [ i2d (ceilI t0) + k | k <- [0, 1, 2] ]
    gA = graph 70 125 640 150 t0 (t0 + 3) (-0.7) 1.4
    gB = graph 70 335 640 150 t0 (t0 + 3) (-0.7) 1.4
    gC = graph 70 545 640 130 t0 (t0 + 3) (-0.1) 0.1
    gH = graph 800 125 420 170 0 150 (-40) 5
    pk = U.foldl' (\m v -> max m (abs v)) 1e-6 (wImp w)
    gI = graph 800 616 420 74 0 0.4 (-pk * 1.1) (pk * 1.1)
    (cx, cy, r0) = (900, 470, 105)
    pr = poleRadius c
    pa = poleAngle c
    za = (2 * pi * f0) / fs07
    (zx, zy, zw) = (1040, 380, 180)
    zoomAt x y = (zx + zw / 2 + d2f (x - cos za) * zw / 0.14, zy + zw / 2 - d2f (y - sin za) * zw / 0.14)
    cross h x y = Color (col amberC) (Pictures [lineW 2 (x - h, y - h) (x + h, y + h), lineW 2 (x - h, y + h) (x + h, y - h)])

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just (KC '1') -> new w { wF0 = 50 }
  Just (KC '2') -> new w { wF0 = 60 }
  Just (KC 'h') -> new w { wHumF = if wHumF w == 50 then 60 else 50 }
  Just KU -> new w { wQi = min (length qs07 - 1) (wQi w + 1) }
  Just KD -> new w { wQi = max 0 (wQi w - 1) }
  Just (KC ' ') -> pure w { wRun = not (wRun w) }
  Just (KC 's') -> saveSvg "notch_filter" env (draw env w) >> pure w
  _ -> pure w
  where new = pure . rebuild07

-- ---------- やってみよう ----------
-- 1. Q を 1 にすると、R 波の高さや形はどうなる？ Q を 60 にすると、最初の何秒かに何が見える？
-- 2. H でハムを 60 Hz に変えて、ノッチは 50 Hz のままにしよう。ハムは取れる？（東日本は 50 Hz、西日本は 60 Hz）
-- 3. Q を上げると、極（×）は零点（○）にどう近づく？ 極が単位円の外に出たら何が起きるだろう
-- 4. ★ hum07 を 1.0（心電図と同じ大きさ）にしても取れる？ 取れる理由を周波数特性の図で説明しよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("ノッチの中心では |H(f0)| < 1e-9（50 Hz と 60 Hz）", bqMag c50 50 1000 < 1e-9 && bqMag c60 60 1000 < 1e-9)
  , ("Q = 10 なら、2 オクターブはなれた 12.5 Hz と 200 Hz では |H| = 1 ± 0.01", near (bqMag c50 12.5 1000) 1 0.01 && near (bqMag c50 200 1000) 1 0.01 && near (bqMag c50 0 1000) 1 1e-9)
  , ("45 Hz の正弦波を実際に通したときの大きさの比 = 係数から計算した |H(45)|（" ++ fmtN g 4 ++ "、差 < 1e-3）", near g (bqMag c50 45 1000) 1e-3 && g > 0.5 && g < 0.99)
  , ("取る幅：f0 ± f0/(2Q) で |H| ≈ 0.707（−3 dB、± 0.03）", near (bqMag c50 47.5 1000) (sqrt 0.5) 0.03 && near (bqMag c50 52.5 1000) (sqrt 0.5) 0.03)
  , ("零点は単位円の上（b2 / b0 = 1）、極は内側で、Q が大きいほど円に近い", near (b2 c50 / b0 c50) 1 1e-12 && and (zipWith (<) rs (drop 1 rs ++ [1])))
  , ("ハムだけを入れると、最初は鳴りが出て（> 1 µV）、5 秒後には 1e-6 mV より小さい", rmsIn 5000 1000 yh < 1e-6 && rmsIn 0 50 yh > 1e-3)
  , ("鳴り：インパルスの 0.1 秒あとに残る出力は、Q = 35 のほうが Q = 2 より大きい。1/e の時間 ≈ Q / (π·f0)", ringE 35 > 100 * ringE 2 && near (ringTime c50 1000) (10 / (pi * 50)) 0.003) ]
  where
    c50 = bqMake Notch 1000 50 10
    c60 = bqMake Notch 1000 60 10
    tone a f = U.generate 6000 (\i -> a * sin ((2 * pi * f * i2d i) / 1000))
    g = rmsIn 3000 3000 (bqRun c50 (tone 1 45)) / rmsIn 3000 3000 (tone 1 45)
    rs = [ poleRadius (bqMake Notch 1000 50 q) | q <- [2, 10, 35] ]
    yh = bqRun c50 (tone 0.3 50)
    ringE q = rmsIn 100 500 (bqRun (bqMake Notch 1000 50 q) (impulse 600))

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

ceilI :: Double -> Int
ceilI v = ceiling (clampv v (-1e15) 1e15)

log10 :: Double -> Double
log10 v = logBase 10 v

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

-- 乱数を順に引く計算（p5.js 版で rnd() を呼ぶ順をそのまま書ける）
newtype R a = R { runR :: Word32 -> (a, Word32) }

instance Functor R where
  fmap f (R g) = R (\s -> case g s of (a, !s') -> (f a, s'))

instance Applicative R where
  pure a = R (\s -> (a, s))
  R f <*> R g = R (\s -> case f s of (h, !s1) -> case g s1 of (a, !s2) -> (h a, s2))

instance Monad R where
  R g >>= k = R (\s -> case g s of (a, !s1) -> runR (k a) s1)

withSeed :: Int -> R a -> a                   -- 種 s から始めて結果だけ
withSeed s m = fst (runR m (seedOf s))

randn :: R Double                             -- 標準正規乱数
randn = R (\s -> (gaussAt s 0, s + 2 * rngStep))

-- ---- 合成の心電図（模型）：1 拍 = P・Q・R・S・T の 5 つの山（ガウス関数）の和。高さは mV、時刻は R 波の頂点から（秒）
ecgBumps :: [(Double, Double, Double)]        -- (高さ, 中心, 幅 σ)
ecgBumps = [(0.15, -0.20, 0.025), (-0.10, -0.040, 0.010), (1.00, 0, 0.011), (-0.20, 0.035, 0.012), (0.30, 0.25, 0.045)]

ecgBeat :: Double -> Double
ecgBeat dt = foldl' (\v (a, c, s) -> let u = (dt - c) / s in if u > -6 && u < 6 then v + a * exp (-0.5 * u * u) else v) 0 ecgBumps

-- R 波の時刻の列（秒）。jitter = 間隔のゆらぎ（割合）。最初の拍は 0.5 秒
beatTimes :: Double -> Double -> Double -> Int -> [Double]
beatTimes dur bpm jitter seed = withSeed seed (go 0.5)
  where go t | t < dur - 0.45 = do
                 z <- randn
                 rest <- go (t + (60 / bpm) * (1 + jitter * clampv z (-2.5) 2.5))
                 pure (t : rest)
             | otherwise = pure []

ecgWave :: Int -> Double -> [Double] -> U.Vector Double   -- サンプリング周波数 fs で n 点（mV）
ecgWave n fs beats = U.accum (+) (U.replicate n 0)
  [ (i, ecgBeat (i2d i / fs - tb)) | tb <- beats, i <- [max 0 (ceilI ((tb - 0.4) * fs)) .. min (n - 1) (floorI ((tb + 0.6) * fs))] ]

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

-- 周波数 f での通しやすさ |H(f)|（上と同じ係数から計算）
bqMag :: BQ -> Double -> Double -> Double
bqMag c f fs = sqrt ((nr * nr + ni * ni) / (dr * dr + di * di))
  where
    w = (2 * pi * f) / fs
    nr = b0 c + b1 c * cos w + b2 c * cos (2 * w)
    ni = negate (b1 c * sin w + b2 c * sin (2 * w))
    dr = 1 + a1 c * cos w + a2 c * cos (2 * w)
    di = negate (a1 c * sin w + a2 c * sin (2 * w))

-- ---- 大きさをはかる道具
rmsOf :: U.Vector Double -> Double
rmsOf a = if U.null a then 0 else sqrt (U.foldl' (\s v -> s + v * v) 0 a / i2d (U.length a))

rmsIn :: Int -> Int -> U.Vector Double -> Double   -- i0 番目から n 点だけの RMS
rmsIn i0 n = rmsOf . U.take n . U.drop i0

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1、横・たてを対数にするか
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double, glx, gly :: !Bool }

graph :: Float -> Float -> Float -> Float -> Double -> Double -> Double -> Double -> G
graph x y w h x0 x1 y0 y1 = G x y w h x0 x1 y0 y1 False False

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
