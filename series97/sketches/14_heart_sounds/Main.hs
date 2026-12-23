-- ============================================
-- 14 心音を聞く 🔊 ─ 心臓の「ドッ・クン」は弁が閉じるときの音。I 音 = 心室が縮み始めて、心房との間の弁が閉じる（QRS のすぐあと）。
-- II 音 = 心室が血液を送り終えて、動脈との間の弁が閉じる（T 波の終わりごろ）。I 音から II 音までが収縮期、II 音から次の I 音までが拡張期。
-- 音は「短い減衰振動」= sin(2πft) × e^(−t/τ) を 2 つ重ねて合成する（I 音は低く長め、II 音は少し高く短め）。本物の録音は使わない。
-- 心拍数を上げると、収縮期より拡張期のほうが大きく縮む（Q 波から II 音までの時間 = 546 − 2.1 × 心拍数 [ms] という目安の式を使う）
-- 操作：クリック 音を出す（音量は小さめ）　↑↓ 心拍数　H 音の高さ（聞きやすい高さ ⇔ 本物に近い低さ）　スペース 止める　S 画面を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2, at)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST)
import Data.Char (toLower)
import Data.List (foldl')
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

data Sound = Sound { sName :: String, sF1, sF2, sTau, sDur, sAmp :: !Double, sCol :: !RGB }   -- 周波数 2 つ [Hz]、減衰の時定数 τ [s]、長さ [s]、大きさ

sound1, sound2 :: Sound                       -- ★ 音の成分
sound1 = Sound "S1" 50 100 0.035 0.14 1.0 ambc
sound2 = Sound "S2" 70 140 0.022 0.09 0.8 cyanc

fsA, qOn, qToS1, master :: Double
fsA = 8000                                    -- 自己テストで音の波形を調べるときの標本化周波数 [Hz]
qOn = -0.044                                  -- Q 波の始まり（R の頂点から）[s]
qToS1 = 0.060                                 -- Q 波の始まりから I 音まで [s]
master = 0.08                                 -- ★ 全体の音量（0.1 以下にしておく）

data Beat = Beat { bT :: !Double, bWv :: [Wv], bSt :: !(Double, Double) }     -- R の時刻、波の組、I 音・II 音の時刻（R から）

data World = World
  { wHr     :: !Int                           -- 心拍数 [/分]
  , wPitch  :: !Int                           -- 音の高さの倍率（1 = 本物に近い低さ）
  , wNow    :: !Double
  , wNextR  :: !Double
  , wBeats  :: ![Beat]                        -- 最近 7 秒と、少し先の拍
  , wPaused, wSound :: !Bool                  -- 止めているか、音を出すか
  , wTest   :: [(String, Bool)] }

world0 :: World
world0 = World 66 2 0 0.6 [] False False selfTest

main :: IO ()
main = runSketch (sketch "97-14 Heart sounds" world0)
  { skBack  = col bgc
  , skStart = \_ -> printSelfTest selfTest >> pure world0
  , skStep  = \_ dt w -> if wPaused w then pure w else do
      let w1 = plan w { wNow = wNow w + msOf dt / 1000 }
          due t = t > wNow w && t <= wNow w1                     -- このフレームのあいだに来た音
      when (wSound w1) (sequence_ [ playSound s (wPitch w1) | b <- wBeats w1, (s, t) <- soundsOf b, due t ])
      pure w1
  , skDraw  = draw
  , skEvent = event }

plan :: World -> World                        -- 少し先の拍を用意し、古い拍を忘れる
plan w
  | wNextR w - wNow w < 0.4 = plan w { wBeats = wBeats w ++ [Beat (wNextR w) (wavesFor hr) (soundTimes hr)], wNextR = wNextR w + 60 / hr }
  | otherwise = w { wBeats = dropWhile ((< wNow w - 7) . bT) (wBeats w) }
  where hr = i2d (wHr w)

soundsOf :: Beat -> [(Sound, Double)]
soundsOf b = [(sound1, bT b + fst (bSt b)), (sound2, bT b + snd (bSt b))]

-- 2 つのサイン波を同時に鳴らす。playTone の音は長さ dur で消えるので、時定数 τ の 2 倍の長さにして減衰をまねる
playSound :: Sound -> Int -> IO ()
playSound s pitch = tone (sF1 s) 1 >> tone (sF2 s) 0.5
  where tone f a = playTone (f2 (f * i2d pitch)) (f2 (min 0.1 master * sAmp s * a / 1.5)) (f2 (2 * sTau s)) Sine

-- ---- 模型
qToS2 :: Double -> Double                     -- Q 波の始まりから II 音まで [s]（目安の式）
qToS2 hr = (546 - 2.1 * hr) / 1000

soundTimes :: Double -> (Double, Double)      -- I 音・II 音の時刻（R の頂点から）[s]
soundTimes hr = (qOn + qToS1, qOn + qToS2 hr)

wavesFor :: Double -> [Wv]                    -- 心拍数に合わせて T 波を動かす：QT = 0.394 × √(RR)（目安の式）
wavesFor hr = wavesWith [('T', \v -> v { wC = qOn + qt - h, wH = h })]
  where rr = 60 / hr
        qt = 0.394 * sqrt rr
        h = 0.09 * sqrt rr

soundEnv :: Sound -> Double -> Double         -- 音の包絡線
soundEnv s t
  | t < 0 || t > sDur s = 0
  | otherwise = sAmp s * (1 - exp (-t / 0.004)) * exp (-t / sTau s) * min 1 ((sDur s - t) / 0.01)

soundAt :: Sound -> Double -> Double -> Double           -- 音の波形（−1〜1）：2 つの減衰振動の和
soundAt s t pitch = soundEnv s t * (sin (2 * pi * sF1 s * pitch * t) + 0.5 * sin (2 * pi * sF2 s * pitch * t)) / 1.5

soundWave :: Sound -> Double -> Sig           -- 波形の数の列（fsA Hz、単精度に丸める）
soundWave s pitch = U.generate (jsRound (sDur s * fsA)) (\i -> realToFrac (realToFrac (soundAt s (i2d i / fsA) pitch) :: Float))

mainFreq :: Sig -> Double                     -- いちばん強い周波数 [Hz]（2048 点の FFT、きざみ 3.9 Hz）
mainFreq v = i2d (argMaxOn power 1 (n `div` 2 - 1)) * fsA / i2d n
  where
    n = 2048
    (re, im) = fftRadix2 (U.generate n (outAt v)) (U.replicate n 0)
    power k = outAt re k * outAt re k + outAt im k * outAt im k

draw :: Env -> World -> Picture
draw env w = screen env (wTest w) "Heart sounds: where the two sounds fall in the ECG"
  "click: sound on (quiet)   up/down heart rate   H pitch (easy to hear / close to real)   space pause/run   S save (SVG)"
  [ -- 上：流れる心電図と心音図
    plotAxes ga "" "ECG (lead II, model) [mV]" [] [0, 1]
  , plotAxes gb "time (5 s shown)" "phonocardiogram (loudness, model)" [] [0]
  , Color (col grnc) (polyline 2 [ (gx ga + px, gY ga (sumOf [ ecgBeat (bWv b) (t - bT b) | b <- wBeats w, abs (t - bT b) < 0.9 ]))
                                 | i <- [0 .. 533 :: Int], let { px = 1.5 * i2f i; t = t0 + realToFrac (px / gw ga) * spanS } ])
  , Pictures [ burst s ts | b <- wBeats w, (s, ts) <- soundsOf b, ts <= wNow w, ts + sDur s >= t0 ]
  -- 下：1 拍をくわしく
  , plotAxes gc "time from the peak of R [s]" ("one beat: green = ECG [mV], below = sound wave (pitch x " ++ show (wPitch w) ++ ")") [-0.2, 0, 0.2, 0.4, 0.6, 0.8, 1.0] [0, 1]
  , drawFn gc (\t -> ecgBeat wv t + (if t > rr - 0.3 then ecgBeat wv (t - rr) else 0)) grnc 2 800
  , Pictures [ Color (col (sCol s)) (polyline 1.5 [ (gX gc (ts + t), gY gc (-0.75 + 0.42 * soundAt s t (i2d (wPitch w)))) | i <- [0 .. 260 :: Int], let t = i2d i / 260 * sDur s, ts + t <= gx1 gc ])
             | (s, t1) <- [(sound1, st1), (sound2, st2)], ts <- [t1, t1 + rr], ts <= gx1 gc ]
  , Pictures [ note (sName s) (gX gc t + 14) (gY gc (-0.75) - 28) (sCol s) 14 | (s, t) <- [(sound1, st1), (sound2, st2)] ]
  , seg redc 3 (x1, yb) (x2, yb)
  , seg vioc 3 (x2, yb) (x3, yb)
  , noteC ("systole " ++ fmtN (sys * 1000) 0 ++ " ms") ((x1 + x2) / 2) (yb - 7) redc 14
  , noteC ("diastole " ++ fmtN (dia * 1000) 0 ++ " ms") ((x2 + x3) / 2) (yb - 7) vioc 14
  -- 右：数値
  , panelBox px0 (py - 24) 340 304
  , note "heart rate" (px0 + 16) (py + 2) dimc 14
  , note (show (wHr w) ++ " /min (" ++ fmtN (rr * 1000) 0 ++ " ms)") (px0 + 16) (py + 30) ink 20
  , note "R wave -> S1" (px0 + 16) (py + 64) dimc 14
  , note (fmtN (st1 * 1000) 0 ++ " ms") (px0 + 16) (py + 90) ambc 20
  , note "R wave -> S2" (px0 + 176) (py + 64) dimc 14
  , note (fmtN (st2 * 1000) 0 ++ " ms") (px0 + 176) (py + 90) cyanc 20
  , note "share of systole and diastole" (px0 + 16) (py + 126) dimc 14
  , Color (col redc) (rectTL (px0 + 16) (py + 138) wSys 16)
  , Color (col vioc) (rectTL (px0 + 16 + wSys) (py + 138) (308 - wSys) 16)
  , note ("systole " ++ fmtN (100 * sys / rr) 0 ++ " %") (px0 + 16) (py + 176) redc 14
  , noteR ("diastole " ++ fmtN (100 * dia / rr) 0 ++ " %") (px0 + 324) (py + 176) vioc 14
  , Pictures [ note (sName s ++ ": " ++ hz (sF1 s) ++ " and " ++ hz (sF2 s) ++ " Hz") (px0 + 16) y dimc 14 | (s, y) <- [(sound1, py + 208), (sound2, py + 228)] ]
  , notes (px0 + 16) (py + 250) 18 dimc (if wPitch w == 1 then ["close to real, very low", "(use headphones)"] else ["2 x higher than real, so small", "speakers can play it"])
  , note (if wSound w then "sound is on (volume " ++ jsNum master ++ ")" else "click to hear it (quiet)") px0 470 (if wSound w then grnc else ambc) 15
  , notes px0 516 21 ink ["S1 comes just after the QRS, S2 near", "the end of the T wave. In between", "(systole) the ventricles contract."]
  , notes px0 594 19 dimc ["At a higher heart rate mainly the", "diastole gets shorter (the time in", "which the heart fills with blood)."]
  , notes px0 666 19 dimc ["The time formulas are rough; they", "differ by person and condition."] ]
  where
    hr = i2d (wHr w)
    rr = 60 / hr
    wv = wavesFor hr
    (st1, st2) = soundTimes hr
    sys = st2 - st1
    dia = rr - sys
    spanS = 5
    t0 = wNow w - spanS
    ga = G 70 150 800 130 t0 (wNow w) (-0.45) 1.3
    gb = G 70 320 800 110 t0 (wNow w) (-1.1) 1.1
    gc = G 70 500 800 190 (-0.25) 1.0 (-1.2) 1.5
    burst s ts =
      let xa = max 0 (f2 ((ts - t0) / spanS) * gw gb)
          xb = f2 ((min (ts + sDur s) (wNow w) - t0) / spanS) * gw gb
      in Pictures
           [ Pictures [ seg (sCol s) 1.5 (gx gb + px, gY gb e) (gx gb + px, gY gb (-e)) | px <- takeWhile (<= xb) [ xa + 1.5 * i2f i | i <- [0 .. 40 :: Int] ], let e = soundEnv s (t0 + realToFrac (px / gw gb) * spanS - ts) ]
           , if ts > t0 + 0.1 && ts < wNow w - 0.05 then note (sName s) (gX gb ts) (gy gb + 16) (sCol s) 14 else Blank ]
    yb = gy gc + 26
    (x1, x2, x3) = (gX gc st1, gX gc st2, gX gc (min (gx1 gc) (st1 + rr)))
    px0 = 910
    py = 150
    wSys = 308 * f2 (sys / rr)
    hz f = show (jsRound (f * i2d (wPitch w)))

event :: Env -> Event -> World -> IO World
event env ev w0
  | Just _ <- clickAt env ev = pure w
  | otherwise = case keyDown ev of
      Nothing -> pure w0
      Just KU -> pure w { wHr = min 138 (wHr w + 4) }
      Just KD -> pure w { wHr = max 42 (wHr w - 4) }
      Just (KC 'h') -> pure w { wPitch = 3 - wPitch w }
      Just (KC ' ') -> pure w { wPaused = not (wPaused w) }
      Just (KC 's') -> saveSvg "heart_sounds" env (draw env w) >> pure w
      _ -> pure w
  where w = w0 { wSound = True }              -- クリックかキー入力のあとに音を出す

-- ---------- やってみよう ----------
-- 1. 音を出して、心電図の R 波と「ドッ」（I 音）のどちらが先かを目と耳で確かめよう。「クン」（II 音）は T 波のどこ？
-- 2. ↑ で心拍数を 66 から 122 に上げよう。収縮期と拡張期は、それぞれ何 ms 短くなった？ 割合はどう変わった？
-- 3. H で本物に近い低さにすると、パソコンのスピーカーでは聞こえにくい。なぜ？ 聴診器はどんな工夫をしているだろう？
-- 4. ★ sound2 の τ（0.022）を 0.06 にすると、音はどう変わる？ 包絡線の式 e^(−t/τ) とくらべよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("心拍数 60：R 波 → I 音 = 16 ms、I 音 → II 音 = 546 − 126 − 60 = 360 ms、拡張期 640 ms（手計算）", near (fst (soundTimes 60)) 0.016 1e-12 && near sys60 0.360 1e-12 && near dia60 0.640 1e-12)
  , ("どの心拍数（42〜138）でも、R 波 → I 音 → II 音 → 次の I 音 の順で、音は重ならない", and [ a > 0 && b > a + 0.15 && b + sDur sound2 < 60 / hr + a | k <- [42, 46 .. 138], let { hr = i2d k; (a, b) = soundTimes hr } ])
  , ("心拍数を 60 → 120 にすると、収縮期（−" ++ fmtN ((sys60 - sys120) * 1000) 0 ++ " ms）より拡張期（−" ++ fmtN ((dia60 - dia120) * 1000) 0 ++ " ms）のほうが 2 倍以上縮む", sys60 > sys120 && dia60 - dia120 > 2 * (sys60 - sys120))
  , ("II 音は T 波の終わりから 40 ms 以内（心拍数 50〜130）", and [ abs (snd (soundTimes hr) - (wC v + wH v)) < 0.04 | k <- [50, 60 .. 130], let hr = i2d k, v <- wavesFor hr, wName v == 'T' ])
  , ("I 音の波形：0 から始まり 0 で終わる、最大は 1 以下、前半のエネルギーは後半の 5 倍以上（減衰振動）"
    , outAt w1 0 == 0 && abs (outAt w1 (n1 - 1)) < 0.01 && peak > 0.2 && peak <= 1 && energy (U.take (n1 `div` 2) w1) > 5 * energy (U.drop (n1 `div` 2) w1))
  , ("いちばん強い周波数：I 音 " ++ fmtN f1 0 ++ " Hz（50 ± 12）、II 音 " ++ fmtN f2' 0 ++ " Hz（70 ± 14）。II 音のほうが高い。高さ × 2 で 2 倍", near f1 50 12 && near f2' 70 14 && f2' > f1 && near (mainFreq (soundWave sound1 2)) (2 * f1) 16)
  , ("II 音は I 音より短い（時定数 22 ms と 35 ms）。全体の音量は 0.1 以下", sTau sound2 < sTau sound1 && sDur sound2 < sDur sound1 && master <= 0.1) ]
  where
    sysOf hr = let (a, b) = soundTimes hr in b - a
    (sys60, sys120) = (sysOf 60, sysOf 120)
    (dia60, dia120) = (1 - sys60, 0.5 - sys120)
    w1 = soundWave sound1 1
    n1 = U.length w1
    peak = U.maximum (U.map abs w1)
    energy = U.sum . U.map (\v -> v * v)
    f1 = mainFreq w1
    f2' = mainFreq (soundWave sound2 1)

-- ==================================================
-- ここから下は「心臓と循環の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする。乱数は p5.js 版と同じ mulberry32 を同じ順に引く
-- ==================================================
-- ---- 色と小さな道具（心電図モニタの画面：濃い紺の地、赤 = 心臓・拍、水色 = 測った値、緑 = 波形）
type RGB = (Float, Float, Float)

bgc, ink, redc, cyanc, grnc, ambc, vioc, okc, badc, dimc, panelc, linec, faintc :: RGB
bgc = (9, 14, 26)                             -- 背景（濃い紺）
ink = (232, 236, 242)                         -- 文字（オフホワイト）
redc = (255, 98, 98)
cyanc = (120, 220, 240)
grnc = (112, 232, 152)
ambc = (255, 198, 92)
vioc = (186, 160, 255)
okc = grnc
badc = redc
dimc = (132, 148, 170)
panelc = (15, 23, 40)
linec = (44, 60, 88)
faintc = (26, 38, 60)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

type Sig = U.Vector Double                    -- 信号（数の列）

clampv :: Double -> Double -> Double -> Double   -- はさむ（NaN なら a に戻す）
clampv v a b = if isNaN v then a else if v < a then a else if v > b then b else v

sumOf :: [Double] -> Double                   -- 左から順に足す
sumOf = foldl' (+) 0

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

f2 :: Double -> Float                         -- 描くときの Float（NaN は 0）
f2 v = if isFin v then realToFrac v else 0

i2f :: Int -> Float
i2f = fromIntegral

i2d :: Int -> Double
i2d = fromIntegral

jsRound :: Double -> Int                      -- 四捨五入（.5 は大きいほうへ。JavaScript の Math.round）
jsRound v = floorI (v + 0.5)

floorI, ceilI :: Double -> Int
floorI v = if isFin v then floor (clampv v (-1e15) 1e15) else 0
ceilI v = negate (floorI (negate v))

headOr, lastOr :: a -> [a] -> a               -- 先頭・最後（空なら d）
headOr d xs = case xs of { (x : _) -> x; [] -> d }
lastOr d xs = if null xs then d else last xs

at' :: [a] -> Int -> a -> a                   -- リストの i 番目（なければ d）
at' xs i d = if i < 0 then d else headOr d (drop i xs)

outAt :: Sig -> Int -> Double                 -- 信号の i 番目（なければ 0）
outAt v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

-- 数を書く（小数点以下 d 桁。"-0.00" は "0.00" に。マイナスは − で書き、画面では ASCII の - になる）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "−" else "") ++ fixedDigits n d
  where n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer

fixedDigits :: Integer -> Int -> String
fixedDigits n d =
  let ds = show n
      padded = replicate (d + 1 - length ds) '0' ++ ds
      (ip, fp) = splitAt (length padded - d) padded
  in if d > 0 then ip ++ "." ++ fp else ip

-- 数をいちばん短い 10 進数で書く（0.8、40 など）
jsNum :: Double -> String
jsNum v
  | not (isFin v) = "?"
  | v == 0 = "0"
  | v < 0 = '-' : jsNum (negate v)
  | otherwise =
      let (ds0, e) = floatToDigits 10 v
          ds = concatMap show ds0
          k = length ds
      in if e >= k then ds ++ replicate (e - k) '0'
         else if e > 0 then take e ds ++ "." ++ drop e ds
         else "0." ++ replicate (negate e) '0' ++ ds

precN :: Int -> Double -> String              -- 有効数字 k 桁に丸めて書く（目盛りの数）
precN k v
  | not (isFin v) || v == 0 = "0"
  | otherwise = let e = floor (logBase 10 (abs v)) + 1 :: Int
                    q = 10 ^^ (k - e) :: Rational
                in jsNum (fromRational (fromIntegral (floor (toRational v * q + 1 / 2) :: Integer) / q))

msOf :: Float -> Double                       -- 1 フレームで進める時間 [ms]（50 ms まで）
msOf dt = min 50 (realToFrac dt * 1000)

-- ---- 心電図を合成する道具（心臓ベクトルの模型）
-- 心臓の電気を、正面から見た平面の 1 本の矢印 H(t) で表す。H は P・Q・R・S・T の「なめらかな山」の和。
-- 山 = 0.5·(1 + cos(π·(t − c)/h))（|t − c| < h のときだけ。c = 山の中心の時刻、h = 半分の幅）
-- 時刻 t は R 波の頂点を 0 とする秒。a = 大きさ [mV]、ax = 向き [度]（右向きが 0°、下向きが +90°）
data Wv = Wv { wName :: !Char, wC, wH, wA, wAx :: !Double } deriving (Eq, Show)

ecgWaves :: [Wv]
ecgWaves =
  [ Wv 'P' (-0.160) 0.045 0.15 50
  , Wv 'Q' (-0.030) 0.014 0.12 (-130)
  , Wv 'R' 0.000 0.022 1.10 60
  , Wv 'S' 0.030 0.016 0.25 (-110)
  , Wv 'T' 0.260 0.090 0.32 45 ]

hannBump :: Double -> Double -> Double -> Double
hannBump t c h = let d = (t - c) / h in if d <= -1 || d >= 1 then 0 else 0.5 * (1 + cos (pi * d))

-- 時刻 t の心臓ベクトル [mV]。turnDeg で全体を回す（電気軸を変える）
heartVec :: Double -> [Wv] -> Double -> (Double, Double)
heartVec t wv turnDeg = go 0 0 wv
  where
    go !hx !hy [] = (hx, hy)
    go !hx !hy (w : ws) =
      let b = hannBump t (wC w) (wH w)
          th = (wAx w + turnDeg) * pi / 180
      in if b == 0 then go hx hy ws else go (hx + wA w * b * cos th) (hy + wA w * b * sin th) ws

-- アイントホーフェンの三角形：右手 RA・左手 LA・左足 LL を正三角形の頂点に置く。
-- 電極の電位は「心臓ベクトル · 電極の方向」に比例。誘導は電位の差なので、I + III = II は作り方から必ず成り立つ
limbDir :: [(Double, Double)]                 -- RA, LA, LL の方向（y は下向きが正）
limbDir = [(-(sqrt 3) / 2, -0.5), (sqrt 3 / 2, -0.5), (0, 1)]

leadsOf :: (Double, Double) -> [Double]       -- → [I, II, III, aVR, aVL, aVF]（mV）
leadsOf (hx, hy) = case [ (1 / sqrt 3) * (hx * ux + hy * uy) | (ux, uy) <- limbDir ] of
  [ra, la, ll] -> [la - ra, ll - ra, ll - la, ra - (la + ll) / 2, la - (ra + ll) / 2, ll - (ra + la) / 2]
  _ -> []

-- 1 拍ぶん（t は R からの秒、li は誘導の番号）
ecgLead :: Int -> [Wv] -> Double -> Double -> Double
ecgLead li wv turnDeg t = case heartVec t wv turnDeg of
  (0, 0) -> 0
  h -> at' (leadsOf h) li 0

ecgBeat :: [Wv] -> Double -> Double           -- II 誘導の 1 拍
ecgBeat wv = ecgLead 1 wv 0

-- もとの波の組を写して、一部だけ変える：wavesWith [('P', \w -> w { wA = 0 })]
wavesWith :: [(Char, Wv -> Wv)] -> [Wv]
wavesWith changes = [ maybe w ($ w) (lookup (wName w) changes) | w <- ecgWaves ]

-- ---- 信号処理の道具：2 次の IIR フィルタ（RBJ の式）、移動平均、FFT（基数 2）
fftRadix2 :: Sig -> Sig -> (Sig, Sig)         -- 長さは 2 のべき
fftRadix2 re0 im0 = (U.map fst out, U.map snd out)
  where
    n = U.length re0
    rev i = go i (n `div` 2) 0 1 where go k b r s = if b < 1 then r else go (k `div` 2) (b `div` 2) (if odd k then r + b else r) (s * 2 :: Int)
    start = U.generate n (\i -> let j = rev i in (outAt re0 j, outAt im0 j))
    out = U.create (do { v <- U.thaw start; stages v 2; pure v })
    stages :: M.MVector s (Double, Double) -> Int -> ST s ()
    stages v len = when (len <= n) $ do
      let ang = -2 * pi / i2d len
          half = len `div` 2
      forM_ [0 .. half - 1] $ \k -> do
        let !wr = cos (ang * i2d k)
            !wi = sin (ang * i2d k)
            go a | a >= n = pure ()
                 | otherwise = do
                     (ar, ai) <- M.read v a
                     (br, bi) <- M.read v (a + half)
                     let !xr = br * wr - bi * wi
                         !xi = br * wi + bi * wr
                     M.write v (a + half) (ar - xr, ai - xi)
                     M.write v a (ar + xr, ai + xi)
                     go (a + len)
        go k
      stages v (len * 2)

-- ---- QRS を見つける道具（パン–トンプキンス法の考え方：帯域通過 → 微分 → 2 乗 → 移動積分 → 自動で変わるしきい値）
argMaxOn :: (Int -> Double) -> Int -> Int -> Int      -- a〜b の番号で f がいちばん大きいところ（同点なら小さい番号）
argMaxOn f a b = foldl' (\k i -> if f i > f k then i else k) a [a .. b]

-- ---- グラフの道具：G { 左上 x y, 幅 w, 高さ h, x の範囲 x0〜x1, y の範囲 y0〜y1 }
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX, gY :: G -> Double -> Float                -- 値 → 画面の位置（枠の中にはさむ）
gX g v = gx g + f2 (clampv ((v - gx0 g) / (gx1 g - gx0 g)) 0 1) * gw g
gY g v = gy g + gh g - f2 (clampv ((v - gy0 g) / (gy1 g - gy0 g)) 0 1) * gh g

-- 枠、目盛り（xt, yt の値）、軸の名前（単位つき）
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures
  [ Color (col panelc) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Color (col faintc) (Pictures ([ Line [(gX g v, gy g + 1), (gX g v, gy g + gh g - 1)] | v <- xt ] ++ [ Line [(gx g + 1, gY g v), (gx g + gw g - 1, gY g v)] | v <- yt ]))
  , Color (col linec) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , Pictures [ sayC (precN 4 v) (gX g v) (gy g + gh g + 17) 14 (col dimc) | v <- xt ]
  , Pictures [ sayR (precN 4 v) (gx g - 5) (gY g v + 5) 14 (col dimc) | v <- yt ]
  , sayR xl (gx g + gw g) (gy g + gh g + 34) 14 (col dimc)
  , say yl (gx g) (gy g - 7) 14 (col dimc) ]

-- 折れ線（太さ w）。点が多いときは、細い線を少しずらして重ねて太く見せる（速い）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _)
    | w <= 1 -> Line pts
    | null (drop 60 pts) -> thickPath w pts
    | otherwise -> let d = min 1 (w * 0.32) in Pictures [ Translate dx dy (Line pts) | (dx, dy) <- [(-d, 0), (d, 0), (0, -d), (0, d)] ]
  _ -> Blank

drawFn :: G -> (Double -> Double) -> RGB -> Float -> Int -> Picture   -- 関数 fn(x) を n 点で描く
drawFn g fn c sw n = Color (col c) (polyline sw
  [ (gX g x, gY g y) | i <- [0 .. n], let { x = gx0 g + (gx1 g - gx0 g) * i2d i / i2d n; y = fn x }, isFin y ])

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

toP5 :: Env -> (Float, Float) -> (Float, Float)           -- gloss の座標 → p5.js の mouseX, mouseY
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

data K = KL | KR | KU | KD | KC Char | KOther deriving Eq  -- ← → ↑ ↓、文字（小文字にそろえる。スペースは KC ' '）、その他のキー

keyDown :: Event -> Maybe K                   -- キーが押されたイベントなら、そのキー
keyDown ev = case ev of
  EventKey (Char c) Down _ _ -> Just (KC (toLower c))
  EventKey (SpecialKey k) Down _ _ -> Just (case k of
    KeyLeft -> KL
    KeyRight -> KR
    KeyUp -> KU
    KeyDown -> KD
    KeySpace -> KC ' '
    _ -> KOther)
  _ -> Nothing

clickAt :: Env -> Event -> Maybe (Float, Float)           -- 左クリックされたイベントなら、その場所
clickAt env ev = case ev of
  EventKey (MouseButton LeftButton) Down _ p -> Just (toP5 env p)
  _ -> Nothing

asciiText :: String -> String                 -- 画面の文字は ASCII だけ
asciiText = concatMap f
  where f c = case c of { '−' -> "-"; '∞' -> "inf"; _ -> [c] }

-- 左下が (x, y) の文字（y は文字の下の線 = BASELINE）と、中央揃え・右揃え
say, sayC, sayR :: String -> Float -> Float -> Float -> Color -> Picture
say s x y size c = if null s then Blank else Translate x y (Scale 1 (-1) (label 0 0 size c (asciiText s)))
sayC s x y size c = say s (x - textW s size / 2) y size c
sayR s x y size c = say s (x - textW s size) y size c

textW :: String -> Float -> Float             -- 文字の幅（だいたい）
textW s size = i2f (length (asciiText s)) * size * 0.72

-- 左揃え・中央揃え・右揃えの文字（色、大きさ。14 より小さくしない）
note, noteC, noteR :: String -> Float -> Float -> RGB -> Float -> Picture
note s x y c sz = say s x y (max 14 sz) (col c)
noteC s x y c sz = sayC s x y (max 14 sz) (col c)
noteR s x y c sz = sayR s x y (max 14 sz) (col c)

notes :: Float -> Float -> Float -> RGB -> [String] -> Picture        -- 何行かの文字（行の間隔 lead）
notes x y lead c ls = Pictures [ note s x (y + lead * i2f i) c 14 | (i, s) <- zip [0 ..] ls ]

wrapText :: Float -> Float -> String -> [String]                     -- 幅 w に収まるように単語の切れ目で折り返す
wrapText w size s = go [] (words' s)
  where
    words' str = case break (== ' ') str of
      (a, []) -> [a]
      (a, rest) -> let (sp, r) = span (== ' ') rest in (a ++ sp) : words' r
    go cur [] = [cur | not (null cur)]
    go cur (t : ts) = if null cur || textW (cur ++ t) size <= w then go (cur ++ t) ts else cur : go t ts

rectTL :: Float -> Float -> Float -> Float -> Picture     -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture       -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = let p = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)] in if wt <= 1 then Line p else thickPath wt p

seg :: RGB -> Float -> (Float, Float) -> (Float, Float) -> Picture    -- 太さ wt の線分（1 以下は細い線）
seg c wt a b = Color (col c) (if wt <= 1 then Line [a, b] else thickLine wt a b)

panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Pictures [Color (col panelc) (rectTL x y w h), Color (col linec) (frameTL 1 x y w h)]

-- 画面のまとめ：背景、左上の見出しと操作の説明、中身、左下の 1 行、右下の自己テスト
screen :: Env -> [(String, Bool)] -> String -> String -> [Picture] -> Picture
screen env tests title keys body = view env
  ( [ Color (col bgc) (rectTL 0 0 (envW env) (envH env))
    , say title 30 38 22 (col ink)
    , Pictures [ note ln 30 (62 + 19 * i2f i) dimc 14 | (i, ln) <- zip [0 ..] (wrapText (envW env - 60) 14 keys) ] ]
  ++ body
  ++ [ note "Simplified model for learning, not medical: not for diagnosis or health decisions" 30 (envH env - 14) dimc 14
     , drawSelfTest env tests ] )

-- ---- 自己テストの道具
near :: Double -> Double -> Double -> Bool
near a b tol = isFin a && abs (a - b) <= tol

-- 結果を端末に出す（テスト中は失敗した項目とまとめの 1 行だけ）
printSelfTest :: [(String, Bool)] -> IO ()
printSelfTest rs = do
  hSetEncoding stdout utf8
  quiet <- lookupEnv "ART_TEST"
  let shown = if quiet == Nothing then rs else filter (not . snd) rs
  mapM_ (\(nm, ok) -> putStrLn ((if ok then "OK    " else "FAIL  ") ++ nm)) shown
  putStrLn (selfTestLine rs)

selfTestLine :: [(String, Bool)] -> String
selfTestLine rs = "Self-test " ++ (if all snd rs then "OK " else "FAIL ") ++ show (length (filter snd rs)) ++ " / " ++ show (length rs)

drawSelfTest :: Env -> [(String, Bool)] -> Picture        -- 右下に小さく
drawSelfTest env rs = sayR (selfTestLine rs) (envW env - 30) (envH env - 14) 14 (col (if all snd rs then okc else badc))
