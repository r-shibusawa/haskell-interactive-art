-- ============================================
-- 11 左右の耳で方向を知る 🔊 ─ 右から来る音は、右の耳に先に（時間差 ITD）、少し大きく（大きさの差 ILD）届く。
-- 簡単なモデル：ITD = d·sin θ / c（d = 耳の間隔、c = 音速）。脳のモデルは「遅延線と同時検出」：
-- 片方の耳の信号を少しずつおくらせて、もう片方といちばんよく一致するおくれをさがす。そのおくれ → 方向。
-- ILD は頭の影のせいで、高い音ほど大きい（ここでは学習用の近似の式）。低い音は時間差、高い音は大きさの差が手がかりになる。
-- マウス 音源の方向　A 自動で動かす　1 雑音　2 低い音 500 Hz　3 高い音 3000 Hz　クリック 音を出す（左の耳の大きさ → 右の耳の大きさ の順。モノラル）　Q 消音
-- ============================================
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

earD, soundC, fs11, master :: Double
earD = 0.2                                    -- ★ 左右の耳の間隔 [m]（頭を回りこむ分もふくめたおおよその値）
soundC = 343                                  -- 音速 [m/秒]（20 ℃ くらいの空気）
fs11 = 48000                                  -- 標本化周波数 [Hz] → 遅延線の 1 目もり = 20.8 µs
master = 0.05                                 -- ★ 全体の音量（0.1 以下にしておく）

nTap :: Int                                   -- 遅延線は −32〜+32 目もり
nTap = 32

itdOf, ildMax, delayToDeg :: Double -> Double
itdOf deg = (earD * sin ((deg * pi) / 180)) / soundC          -- 時間差 [秒]（+ = 右の耳が先）
ildMax f = (20 * f * f) / (f * f + 2500 * 2500)               -- 真横のときの大きさの差 [dB]（学習用の近似）
delayToDeg sec = asin (clampv ((sec * soundC) / earD) (-1) 1) * 180 / pi

ildOf :: Double -> Double -> Double
ildOf deg f = ildMax f * sin ((deg * pi) / 180)

centerF :: Int -> Double
centerF kind = at' [850, 500, 3000] kind 850

type Sound11 = [(Double, Double, Double)]     -- 音 = サイン波の足し算 [(周波数, 振幅, 位相)]

partials11 :: Int -> Sound11                  -- 雑音は 26 本（種つき、整数の周波数）
partials11 kind = case kind of
  1 -> [(500, 1, 0)]
  2 -> [(3000, 1, 0)]
  _ -> withSeed 111 (mapM (\i -> do { a <- rnd; b <- rnd; pure (i2d (jsRound (200 + 50 * i2d i + 50 * a)), 0.28, 2 * pi * b) }) [0 .. 25 :: Int])

soundWave :: Sound11 -> Double -> Double -> Int -> U.Vector Double   -- 大きさ gain・おくれ d [秒] の音を n 点
soundWave ps gain d n = U.map (gain *) (foldl' add (U.replicate n 0) ps)
  where add v (f, a, p) = U.imap (\i s -> s + a * cos (2 * pi * f * (i2d i / fs11 - d) + p)) v

earSignals :: Sound11 -> Double -> Int -> Double -> (U.Vector Double, U.Vector Double)   -- 左右の耳の信号：左 = ITD だけおくれる。ILD は左右に半分ずつ分ける
earSignals ps deg n f = (soundWave ps gl (itdOf deg) n, soundWave ps (1 / gl) 0 n)
  where gl = 10 ** (negate (ildOf deg f) / 40)

-- 遅延線と同時検出：右の信号を k 目もりおくらせて左とかけ算し、足す（神経のように、負の部分は 0 にしてから）
coincidence :: (U.Vector Double, U.Vector Double) -> U.Vector Double
coincidence (l, r) = if m > 0 then U.map (/ m) o else o
  where
    n = U.length l
    o = U.generate (2 * nTap + 1) (\j -> go (j - nTap) nTap 0)
    m = maxV o
    go !k !i !s | i >= n - nTap = s
                | otherwise = let { a = U.unsafeIndex l i; b = U.unsafeIndex r (i - k) } in go k (i + 1) (if a > 0 && b > 0 then s + a * b else s)

levelDb :: U.Vector Double -> Double
levelDb a = 20 * log10 (max 1e-9 (sqrt (U.foldl' (\s v -> s + v * v) 0 a / i2d (U.length a))))

countTops :: U.Vector Double -> Int
countTops c = length [ () | i <- [1 .. U.length c - 2], c U.! i > 0.9 && c U.! i > c U.! (i - 1) && c U.! i >= c U.! (i + 1) ]

-- wL・wR = 両耳の信号、wCo = 同時検出の細胞の活動、wSound = 音を始めたか、wNote = 前の音からの秒数、wRight = 次は右の耳の番か
data World = World { wSrc :: !Double, wAuto :: !Bool, wKind :: !Int, wMuted, wSeen, wSound, wRight :: !Bool, wNote :: !Double, wL, wR, wCo :: !(U.Vector Double) }

listen :: World -> World                      -- 音源の方向と種類から、両耳の信号と細胞の活動を計算する
listen w = w { wL = fst ears, wR = snd ears, wCo = coincidence ears }
  where ears = earSignals (at' parts11 (wKind w) []) (wSrc w) 1920 (centerF (wKind w))

parts11 :: [Sound11]
parts11 = map partials11 [0, 1, 2]

start11 :: World
start11 = listen (World 30 True 0 False False False False 9 U.empty U.empty U.empty)

headX, headY :: Float                         -- 頭の中心
headX = 230
headY = 390

main :: IO ()
main = runSketch (sketch "101-11 Sound localization" start11)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure start11
  , skStep  = step
  , skDraw  = draw
  , skEvent = event }

step :: Env -> Float -> World -> IO World
step env dt w = do
  let src | wAuto w = 75 * sin (realToFrac (envTime env) / 3)
          | otherwise = case pointer env (wSeen w) of
              Just (mx, my) -> clampv (atan2 (mx - realToFrac headX) (max 1 (realToFrac headY - my)) * 180 / pi) (-90) 90
              Nothing -> wSrc w
      w1 = if src == wSrc w then w else listen w { wSrc = src }
      due = wSound w && wNote w >= (if wRight w then 0.4 else 0.7)
  when (due && not (wMuted w)) (playEar w1)
  pure w1 { wNote = if due then 0 else min 9 (wNote w + realToFrac dt), wRight = wRight w /= due }

-- 片方の耳にとどく大きさで短く鳴らす（左の耳 → 右の耳 の順。遠いほうの耳は ILD だけ小さい。音量は 0.01 きざみ）。雑音は 4 本の音で代用
playEar :: World -> IO ()
playEar w = mapM_ (\f -> playTone f (d2f (i2d (max 1 (jsRound (100 * vol))) / 100)) 0.3 Sine) hz
  where
    ild = ildOf (wSrc w) (centerF (wKind w))
    far = if wRight w then max 0 (negate ild) else max 0 ild   -- この耳が遠いほうなら、その差 [dB]
    vol = min 0.1 (0.8 * master * 10 ** (negate far / 20) / i2d (length hz))
    hz = case wKind w of { 1 -> [500]; 2 -> [3000]; _ -> [270, 540, 850, 1290] }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Direction from two ears: time difference (ITD) and level difference (ILD)"
      ("Mouse: direction | A: move by itself (" ++ (if wAuto w then "on" else "off") ++ ") | 1 noise, 2 low, 3 high tone | Click: sound (left-ear level, then right-ear level) | Q: mute" ++ (if wMuted w then " (muted)" else ""))
  -- 左：上から見た頭と音源
  , Color (col lineC) (Translate cx cy (arcLine 1 (2 * rr) (2 * rr) pi (2 * pi)))
  , Pictures [ wavefront (ph + 40 * i2f q) | q <- [0 .. 5 :: Int] ]
  , Color (col panelC) (ellipseAt cx cy (2 * er) (2.3 * er))
  , Color (col dimC) (Pictures [ellipseRing 2.5 cx cy (2 * er) (2.3 * er), lineW 2.5 (cx - 8, cy - 1.13 * er) (cx, cy - 1.32 * er), lineW 2.5 (cx + 8, cy - 1.13 * er) (cx, cy - 1.32 * er)])
  , Color (col tealC) (ellipseAt (cx - er) cy 14 24)
  , Color (col coralC) (ellipseAt (cx + er) cy 14 24)
  , Color (colA 150 tealC) (lineW 1.5 (sx, sy) (cx - er, cy))
  , Color (colA 150 coralC) (lineW 1.5 (sx, sy) (cx + er, cy))
  , Color (col goldC) (circleAt sx sy 22)
  , note ("source " ++ fmtN src 0 ++ " deg (0 = front, + = right)") 70 130 goldC
  , note "left" (cx - er - 56) (cy + 34) tealC
  , note "right" (cx + er + 18) (cy + 34) coralC
  , note ("sound: " ++ at' ["noise (200-1500 Hz)", "low tone 500 Hz", "high tone 3000 Hz"] (wKind w) "") 70 500 inkC
  , note ("ITD = d sin(theta) / c = " ++ fmtN (itd * 1e6) 0 ++ " us") 70 530 inkC
  , notes 70 550 19 dimC ["(d = " ++ showNum (earD * 100) ++ " cm, c = " ++ showNum soundC ++ " m/s;", " " ++ fmtN (itdOf 90 * 1e6) 0 ++ " us from the side)"]
  , note ("ILD = " ++ fmtN ild 1 ++ " dB (right - left)") 70 600 inkC
  , note ("(" ++ fmtN (ildMax f) 1 ++ " dB from the side; rough)") 70 620 dimC
  -- 右上：両耳の波形
  , note "wave at the left ear" x0 112 tealC
  , wave (wL w) 170 tealC
  , note ("wave at the right ear (" ++ fmtN (240 / fs11 * 1000) 0 ++ " ms)") x0 236 coralC
  , wave (wR w) 294 coralC
  -- 右下：同時検出の細胞の列
  , plotAxes g ("delay of the right signal [taps] (1 tap = " ++ fmtN (1e6 / fs11) 1 ++ " us)") "coincidence detectors (1 bar = 1 cell)" [-32, -16 .. 32] [0, 1]
  , Pictures [ Color (col (if i - nTap == best then goldC else let t = d2f v in (60 + 120 * t, 84 + 30 * t, 88 + 14 * t))) (rectTL (gx g + i2f i * bw + 1) (gy g + gh g * d2f (1 - v / 1.08)) (bw - 2) (gh g * d2f (v / 1.08)))
             | (i, v) <- zip [0 ..] (U.toList (wCo w)) ]
  , vDash g inkC (itd * fs11)
  , noteS 15 ("from time: most active cell = " ++ show best ++ " taps (" ++ fmtN (dl * 1e6) 0 ++ " us) -> " ++ fmtN (delayToDeg dl) 0 ++ " deg") x0 y2 (if tops > 1 then coralC else okC)
  , note (if tops > 1 then show tops ++ " peaks: the match repeats every period (" ++ fmtN (1000 / 3) 0 ++ " us); which one is true?" else "one peak: time alone gives the direction (dashed = true ITD)") x0 (y2 + 24) dimC
  , noteS 15 ("from level: " ++ fmtN ild 1 ++ " dB -> " ++ fmtN estL 0 ++ " deg " ++ (if weak then "(small: hard to use in real ears)" else "(high tones: large and clear)")) x0 (y2 + 54) (if weak then coralC else okC)
  , notes x0 (y2 + 82) 20 dimC ["front and back look the same here (same ITD). Real ears also use the", "colour of the sound and head movements. Model, not a hearing test"]
  , if wSound w then Blank else note "click for sound (start quiet)" 70 650 goldC
  , drawSelfTest env selfTest ]
  where
    (cx, cy, rr, er) = (headX, headY, 170, 46)
    src = wSrc w
    f = centerF (wKind w)
    best = argMaxV (wCo w) - nTap
    dl = i2d best / fs11
    ild = ildOf src f                         -- 大きさの差は、長い時間の平均の値を式で出す（短い区間ではかると、雑音の強弱の分だけふらつく）
    estL = asin (clampv (ild / ildMax f) (-1) 1) * 180 / pi
    itd = itdOf src
    weak = ildMax f < 4
    tops = countTops (wCo w)
    th = d2f (src * pi / 180)
    (sx, sy) = (cx + rr * sin th, cy - rr * cos th)
    ph = d2f (mod' (realToFrac (envTime env) * 1000 / 14) 40)
    -- 音源から広がる波（枠 30〜460 × 140〜480 の中だけ）
    wavefront q = Color (colA (max 0 (120 - q * 0.5)) goldC) (Pictures [ Line [a, b] | (a, b) <- zip ring' (drop 1 ring'), inside a && inside b ])
      where ring' = [ (sx + q * cos a, sy + q * sin a) | k <- [0 .. 72 :: Int], let a = i2f k * pi / 36 ]
    inside (x, y) = x >= 30 && x <= 460 && y >= 140 && y <= 480
    x0 = 500
    wd = envW env - x0 - 50
    wave v y c = Color (col c) (polyline 2 [ (x0 + i2f i / 240 * wd, y - d2f (clampv (ix v (100 + i)) (-3) 3) * 17) | i <- [0 .. 239] ])
    g = G x0 372 wd 190 (i2d (- nTap) - 0.5) (i2d nTap + 0.5) 0 1.08
    bw = gw g / i2f (2 * nTap + 1)
    y2 = gy g + gh g + 66

event :: Env -> Event -> World -> IO World
event env ev w0 = case keyOf ev of
  Just (KC 'a') -> pure w { wAuto = not (wAuto w) }
  Just (KC c) | c >= '1' && c <= '3' -> pure (listen w { wKind = fromEnum c - fromEnum '1' })
  Just (KC 'q') -> pure w { wMuted = not (wMuted w) }
  _ -> pure (maybe w (const w { wSound = True }) (clickOf env ev))
  where w = w0 { wSeen = wSeen w0 || isMotion ev }

-- ---------- やってみよう ----------
-- 1. クリックして 3（高い音）を聞こう。左の耳 → 右の耳 の順に鳴る 2 つの音の大きさの差から、音源の方向がわかる？
-- 2. 2（低い音）と 3（高い音）で、同時検出の細胞の山の数はどうちがう？
-- 3. 正面の近くと真横の近くで、同じ 10° 動いたときの時間差の変化をくらべよう。どちらの方向が細かくわかる？
-- 4. ★ earD を 0.05（小さな動物）にすると、時間差はどのくらい小さくなる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("ITD = d·sin θ / c：正面で 0、真横で 0.2 / 343 = 583 µs、左右で符号が逆", near9 (itdOf 0) 0 && near (itdOf 90 * 1e6) 583.09 0.01 && near (itdOf (-40)) (negate (itdOf 40)) 1e-15)
  , ("雑音：いちばん活動する細胞のおくれが、本当の時間差と 1 目もり以内（最大のずれ " ++ fmtN worst 2 ++ " 目もり）", worst <= 1)
  , ("−50°〜60° の 5 つの方向を、6° 以内で当てる", and [ abs (delayToDeg (i2d (bestTap deg) / fs11) - deg) < 6 | deg <- [-50, -20, 0, 35, 60] ])
  , ("500 Hz では山は 1 つ、3000 Hz では周期が短いので山が " ++ show n2 ++ " つでき、方向が決まらない", topsOf 1 == 1 && n2 >= 3)
  , ("ILD は高い音ほど大きく（500 Hz で " ++ fmtN (ildMax 500) 1 ++ "、6000 Hz で " ++ fmtN (ildMax 6000) 0 ++ " dB）、いつも 20 dB 未満", and [ ildMax (f + 200) > ildMax f | f <- below 200 200 8000 ] && ildMax 500 < 1 && ildMax 6000 > 15 && ildMax 1e6 < 20)
  , ("両耳の信号の大きさの差が、式の ILD と 0.1 dB 以内で一致", near (levelDb r - levelDb l) (ildOf 30 3000) 0.1)
  , ("全体の音量は 0.1 以下", master <= 0.1) ]
  where
    ps = partials11 0
    bestTap deg = argMaxV (coincidence (earSignals ps deg 1000 850)) - nTap
    worst = maximum [ abs (i2d (bestTap deg) - itdOf deg * fs11) | deg <- [-80, -45, -10, 0, 20, 50, 85] ]
    topsOf k = countTops (coincidence (earSignals (partials11 k) 40 1000 (centerF k)))
    n2 = topsOf 2
    (l, r) = earSignals (partials11 2) 30 960 3000

-- ==================================================
-- ここから下は「感覚の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（標本と光：深い青緑の暗がり、サンゴ色の信号、淡い金色の刺激）
type RGB = (Float, Float, Float)

bgC :: RGB
bgC = (8, 26, 31)                             -- 背景（深い青緑の暗がり）

inkC :: RGB
inkC = (240, 234, 220)                        -- 文字（オフホワイト）

coralC :: RGB
coralC = (255, 127, 107)

goldC :: RGB
goldC = (240, 206, 130)

tealC :: RGB
tealC = (96, 200, 194)

okC :: RGB
okC = (122, 214, 150)

badC :: RGB
badC = (255, 92, 92)

dimC :: RGB
dimC = (146, 174, 176)

panelC :: RGB
panelC = (14, 40, 47)

lineC :: RGB
lineC = (48, 86, 92)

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

-- 数を書く（小数 d 桁。"-0.00" は "0.00" に。JavaScript の toFixed と同じ）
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

-- 配列の最大（空なら −1e9）
maxV :: U.Vector Double -> Double
maxV = U.foldl' max (-1e9)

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

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\s -> (uniAt s 0, s + rngStep))

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

unitPos :: Double -> Double -> Double -> Float
unitPos v a b = d2f (clampv ((v - a) / (b - a)) (-0.02) 1.02)

gX, gY :: G -> Double -> Float
gX g v = gx g + unitPos v (gx0 g) (gx1 g) * gw g
gY g v = gy g + gh g - unitPos v (gy0 g) (gy1 g) * gh g

-- 枠・数字・軸の名前（単位つき）
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures
  [ Color (col panelC) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Color (col lineC) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , Pictures [ sayC (tick v) (gX g v) (gy g + gh g + 19) 14 (col dimC) | v <- xt ]
  , Pictures [ sayR (tick v) (gx g - 6) (gY g v + 5) 14 (col dimC) | v <- yt ]
  , sayR xl (gx g + gw g) (gy g + gh g + 37) 14 (col inkC)
  , say yl (gx g) (gy g - 8) 14 (col inkC) ]
  where tick = showNum . roundPrec 4

-- 点線のたて線
vDash :: G -> RGB -> Double -> Picture
vDash g c v = Color (col c) (dashLine 1 (gX g v, gy g) (gX g v, gy g + gh g))

-- 折れ線。gloss の Line は細いので、太さ w のかわりに少しずつずらして重ねる（線分ごとに四角を作るより軽い）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> Pictures [ Translate dx dy (Line pts) | (dx, dy) <- shifts ]
  _ -> Blank
  where shifts | w <= 1.2 = [(0, 0)]
               | w <= 1.7 = [(0, 0), (0.4, 0.6)]
               | otherwise = [(-0.5, -0.5), (0.5, -0.5), (0.5, 0.5), (-0.5, 0.5)]

below :: Double -> Double -> Double -> [Double]   -- 同じく、b より小さいあいだ
below a step b = takeWhile (< b) (iterate (+ step) a)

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

-- 左クリックの位置（p5.js の mouseX, mouseY）
clickOf :: Env -> Event -> Maybe (Float, Float)
clickOf env ev = case ev of
  EventKey (MouseButton LeftButton) Down _ (mx, my) -> Just (mx + envW env / 2, envH env / 2 - my)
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

mouseXY :: Env -> (Float, Float)              -- マウスの位置（p5.js の mouseX, mouseY）
mouseXY env = let (mx, my) = envMouse env in (mx + envW env / 2, envH env / 2 - my)

-- マウスが 1 度でも動いたら、その位置（p5.js の mouseX, mouseY）。まだなら Nothing
pointer :: Env -> Bool -> Maybe (Double, Double)
pointer env seen = if seen then let (mx, my) = mouseXY env in Just (realToFrac mx, realToFrac my) else Nothing

isMotion :: Event -> Bool                     -- マウスが動いた・押された
isMotion ev = case ev of
  EventMotion _ -> True
  EventKey (MouseButton _) _ _ _ -> True
  _ -> False

ellipseAt :: Float -> Float -> Float -> Float -> Picture            -- 中心 (x, y)、幅 w、高さ h の塗りつぶした楕円
ellipseAt x y w h = Translate x y (Polygon [ (w / 2 * cos a, h / 2 * sin a) | k <- [0 .. 39 :: Int], let a = 2 * pi * i2f k / 40 ])

ellipseRing :: Float -> Float -> Float -> Float -> Float -> Picture -- 太さ wt の楕円の線
ellipseRing wt x y w h = Translate x y (arcLine wt w h 0 (2 * pi))

arcLine :: Float -> Float -> Float -> Float -> Float -> Picture     -- 原点中心の楕円の弧（角度 q0〜q1。p5.js と同じく時計回り）
arcLine wt w h q0 q1 = thickPath wt [ (w / 2 * cos a, h / 2 * sin a) | k <- [0 .. n], let a = q0 + (q1 - q0) * i2f k / i2f n ]
  where n = max 8 (round (abs (q1 - q0) * 10)) :: Int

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

near9 :: Double -> Double -> Bool             -- a と b の差が 1e-9 以内
near9 a b = near a b 1e-9
