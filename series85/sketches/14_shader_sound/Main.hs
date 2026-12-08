-- ============================================
-- 14 音と同期するシェーダー 🔊 ─ 小さなシンセで、種から決めた 16 音のメロディをくり返し鳴らす。鳴っている音を測り、
-- 音量（波の 2 乗平均 RMS）と高さ（周波数のいちばん大きな山）をユニフォームとして「シェーダー」に渡す。
-- 音量で花の形がふくらみ、高さで花びらの数と色が変わる。音が鳴るたびに輪が広がる。音を出す前は、楽譜から計算した値で動く
-- Haskell 版では鳴らした音の波形を取り出せないので、いま鳴っている音（周波数・音量・長さ・波形）から同じ波形を計算で作り、
-- それを測る（RMS と、窓をかけた離散フーリエ変換の山）。画面は CPU で 7 × 7 画素のマスごとに計算する
-- 操作：クリック 音を出す（音量は小さめ）/ スペース 演奏 止める ⇔ 続ける / ↑↓ テンポ / N 種（メロディ）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortBy)
import Data.Ord (comparing)
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word8, Word32)
import Numeric (floatToDigits, showHex)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import GHC.Clock (getMonotonicTime)

scaleNotes :: [Int]
scaleNotes = [57, 60, 62, 64, 67, 69, 72, 74, 76, 79]   -- ★ 使う音（5 音音階、69 = ラ 440 Hz）

tempos :: [Double]
tempos = [72, 96, 120, 144]                   -- ★ テンポ（1 分に 4 分音符いくつ）。1 音は 8 分音符

cellPx :: Int
cellPx = 7                                    -- ★ 画面を何画素ずつのマスで計算するか

-- 測るときの波形：24000 Hz で 1024 個（1 目もり = 24000 ÷ 1024 ≈ 23 Hz、p5.js 版の 48000 Hz・2048 個と同じ細かさ）
srate :: Double
srate = 24000

nWin :: Int
nWin = 1024

-- 鳴っている音：周波数、音量、鳴り始めの時刻、長さ、三角波か
data Voice = Voice { vFreq, vVol, vStart, vDur :: !Double, vTri :: !Bool }

data World = World
  { wSeed    :: !Int
  , wMelody  :: [Maybe Int]                   -- 16 拍：音の番号か Nothing（休み）
  , wStep    :: !Int                          -- いまの拍（−1 = まだ）
  , wClock   :: !Double
  , wTempo   :: !Int
  , wPlay    :: !Bool
  , wTime    :: !Double
  , wOnset   :: !Double                       -- 最後に音が鳴った時刻
  , wNote    :: !(Maybe Int)
  , wLevel   :: !Double                       -- uLevel
  , wPitchHz :: !Double
  , wAudio   :: !Bool                         -- 音を出し始めたか（クリックかキー）
  , wVoices  :: [Voice]
  , wTest    :: [(String, Bool)] }

world0 :: World
world0 = newSeed 6 (World 6 [] (-1) 0 1 True 0 (-10) Nothing 0 0 False [] [])

main :: IO ()
main = runSketch (sketch "85-14 Shader and sound" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = step
  , skDraw  = draw
  , skEvent = event }

-- 16 拍のメロディ：乱数を決まった順に引く
makeMelody :: Int -> [Maybe Int]
makeMelody sd = withSeed sd (go (0 :: Int) 4 [])
  where
    nS = length scaleNotes
    go i idx acc
      | i >= 16 = pure (reverse acc)
      | otherwise = do
          u <- rnd
          if u < 0.2 then go (i + 1) idx (Nothing : acc) else do
            k <- rndInt 5
            let idx' = max 0 (min (nS - 1) (idx + k - 2))   -- となりに近い音へ歩く
            go (i + 1) idx' (Just (at' scaleNotes idx' 69) : acc)

newSeed :: Int -> World -> World
newSeed sd w = w { wSeed = sd, wMelody = makeMelody sd, wStep = -1 }

midiHz :: Int -> Double                       -- 音の番号（69 = ラ 440 Hz）→ 周波数
midiHz m = 440 * 2 ** ((i2d m - 69) / 12)

pitchNorm :: Double -> Double                 -- 200 Hz → 0、800 Hz → 1
pitchNorm f = clampv (logBase 2 (max f 1 / 200) / 2) 0 1

envLevel :: Double -> Double                  -- 楽譜から計算する音量（音を出す前に使う）
envLevel since = if since < 0 then 0 else exp (-6 * since)

rmsOf :: [Double] -> Double
rmsOf xs = if null xs then 0 else sqrt (foldl' (\s v -> s + v * v) 0 xs / i2d (length xs))

peakBin :: [Double] -> Int                    -- いちばん大きい山（0 番＝直流は除く）
peakBin mag = let v = U.fromList mag
                  n = U.length v
              in foldl' (\b i -> if U.unsafeIndex v i > U.unsafeIndex v b then i else b) 1 [2 .. n - 2]

dftMag :: [Double] -> [Double]                -- 離散フーリエ変換の大きさ（そのまま計算：N² 回）。0〜N/2 番
dftMag xs =
  let x = U.fromList xs
      n = U.length x
      bin k = let (re, im) = U.ifoldl' (\(!r, !m) j v -> let a = 2 * pi * i2d k * i2d j / i2d n in (r + v * cos a, m - v * sin a)) (0, 0) x
              in sqrt (re * re + im * im)
  in [ bin k | k <- [0 .. n `div` 2] ]

-- 1 つの音の波形の値（時刻 t）。音量は Web Audio の指数カーブと同じ形：0.02 秒で立ち上がり、長さ dur で 0.0005 まで消える
voiceAt :: Voice -> Double -> Double
voiceAt vc t =
  let tt = t - vStart vc
      v = clampv (vVol vc) 0.001 1
      dur = vDur vc
      g | tt < 0 || tt > dur = 0
        | tt < 0.02 = 0.0005 * (v / 0.0005) ** (tt / 0.02)
        | otherwise = v * (0.0005 / v) ** ((tt - 0.02) / max 1e-3 (dur - 0.02))
      ph = vFreq vc * tt
      wave = if vTri vc then 1 - 4 * abs (fract1 (ph + 0.25) - 0.5) else sin (2 * pi * ph)
  in g * wave

-- いま鳴っている音から、最後の nWin 個の標本を作る（全体の音量 master をかける）
synthWindow :: [Voice] -> Double -> U.Vector Double
synthWindow vs tNow = foldl' (\acc v -> U.zipWith (+) acc (U.generate nWin (\n -> realToFrac master * voiceAt v (tNow - i2d (nWin - 1 - n) / srate)))) (U.replicate nWin 0) vs

-- 窓（ブラックマン）をかけて 0〜199 番の山の大きさ（ゲルツェル法：1 つの周波数だけの DFT）
spectrum200 :: U.Vector Double -> [Double]
spectrum200 x =
  let n = U.length x
      xw = U.imap (\j v -> v * (0.42 - 0.5 * cos (2 * pi * i2d j / i2d (n - 1)) + 0.08 * cos (4 * pi * i2d j / i2d (n - 1)))) x
      bin k = let c = 2 * cos (2 * pi * i2d k / i2d n)
                  go :: Int -> Double -> Double -> Double
                  go !j !s1 !s2 = if j >= n then sqrt (max 0 (s1 * s1 + s2 * s2 - c * s1 * s2))
                                  else go (j + 1) (U.unsafeIndex xw j + c * s1 - s2) s1
              in go 0 0 0
  in [ bin k | k <- [0 .. 199] ]

step :: Env -> Float -> World -> IO World
step _ dtF w0 = do
  let dt = realToFrac dtF
      t = wTime w0 + dt
      w1 = w0 { wTime = t }
      stepLen = 30 / at' tempos (wTempo w1) 96
  -- ---- 演奏：8 分音符ごとに次の拍へ
  w2 <- if not (wPlay w1) then pure w1 else do
    let clk = wClock w1 + dt
    if wStep w1 < 0 || clk >= stepLen then do
      let sNo = (wStep w1 + 1) `mod` 16
          clk' = if wStep w1 < 0 then 0 else clk - stepLen
          base = w1 { wClock = clk', wStep = sNo }
      case at' (wMelody w1) sNo Nothing of
        Nothing -> pure base
        Just m -> do
          let f = midiHz m
              dur = min 0.6 (stepLen * 1.6)
          when (wAudio w1) $ do
            playHit (realToFrac f) 0.5 (realToFrac dur) Triangle
            playHit (realToFrac f / 2) 0.25 (realToFrac dur) Sine
          let vs = if wAudio w1 then [Voice f 0.5 t dur True, Voice (f / 2) 0.25 t dur False] else []
          pure base { wOnset = t, wNote = Just m, wVoices = vs ++ wVoices w1 }
    else pure w1 { wClock = clk }
  -- ---- 音を測る（音を出す前は、楽譜から計算した値）
  let vs = [ v | v <- wVoices w2, t - vStart v < vDur v + 0.1 ]
  if wAudio w2 then do
    let x = synthWindow vs t
        rms = sqrt (U.foldl' (\s v -> s + v * v) 0 x / i2d (U.length x))
        b = peakBin (spectrum200 x)
        lv = mixv (wLevel w2) (clampv (rms / 0.02) 0 1) 0.3
        hz = if rms > 0.002 then i2d b * srate / i2d nWin else wPitchHz w2
    pure w2 { wVoices = vs, wLevel = lv, wPitchHz = hz }
  else pure w2 { wVoices = vs, wLevel = envLevel (t - wOnset w2), wPitchHz = maybe 0 midiHz (wNote w2) }

-- ---- シェーダーの main と同じ式（u, v は 0〜1、下が v = 0）
flower :: Double -> Double -> Double -> Double -> Double -> Double -> Double -> C3
flower aspect tm level pitch since = \u v ->
  let px = (u - 0.5) * aspect * 2.4
      py = (v - 0.5) * 2.4
      r = sqrt (px * px + py * py)
      a = atan2 py px
      bigR = 0.45 * (1 + 0.6 * level) + 0.1 * (1 + level) * cos (petals * a + tm)
      d = (r - bigR) * 0.8                                   -- 花のふちまでの「およその」距離
      c0 = add3c (0.03, 0.045, 0.13) (sc3 (0.05 * (1 + cos (40 * r - 4 * tm))) hue)
      ring = abs (r - 0.25 - since * 1.4) - 0.01             -- 音が鳴るたびに広がる輪
      c1 = add3c c0 (sc3 (0.8 * exp (-2.5 * since) * (1 - smoothStep 0 0.01 ring)) hue)
      c2 = mix3 c1 (sc3 (0.55 + 0.6 * level) hue) (1 - smoothStep (-0.01) 0.01 d)
      c3 = mix3 c2 (1, 1, 1) ((1 - smoothStep 0 0.012 (abs d)) * 0.8)
  in add3c c3 (sc3 (0.25 * level * exp (-3 * max d 0)) hue)   -- まわりの光
  where
    petals = 3 + floorD (pitch * 6 + 0.5)                     -- 高い音ほど花びらが多い
    hue = mix3 (0.25, 0.85, 1.0) (1.0, 0.62, 0.22) pitch      -- 低い音 = シアン、高い音 = アンバー

draw :: Env -> World -> Picture
draw env w =
  let wd = envW env
      ht = envH env
      pn = pitchNorm (if wPitchHz w > 0 then wPitchHz w else 200)
      fn = flower (realToFrac (wd / ht)) (wTime w) (wLevel w) pn (min 10 (wTime w - wOnset w))
      bx = wd - 470
      by = ht - 120
      nS = length scaleNotes
      idxOf m = length (takeWhile (/= m) scaleNotes)
  in Pictures
       [ shadeFull env cellPx fn
       , view env
           [ hudTitle env 760 "Shader and sound: loudness and pitch as uniforms"
               "click: start sound (quiet) | space: stop / continue | up/down tempo | N new seed (melody)"
           , hudPanel 20 (ht - 176) 600 146 215
           , hudNote (if wAudio w then "Measuring: RMS and spectrum peak of the synthesised wave" else "No sound yet (click to start): values come from the score") 36 (ht - 146) (if wAudio w then grn else amb) 14
           , hudNote ("level uLevel = " ++ fmtN (wLevel w) 2 ++ "   pitch " ++ fmtN (wPitchHz w) 0 ++ " Hz -> uPitch = " ++ fmtN pn 2) 36 (ht - 120) cyn 15
           , hudNote ("score note: " ++ maybe "-" (\m -> show m ++ " = " ++ fmtN (midiHz m) 1 ++ " Hz") (wNote w) ++ "   tempo " ++ jsNum (at' tempos (wTempo w) 96) ++ "   seed " ++ show (wSeed w) ++ (if wPlay w then "" else " (stopped)")) 36 (ht - 94) ink 14
           , hudNote "peak frequency = bin x sample rate / window (1 bin ~ 23 Hz)" 36 (ht - 68) dimc 14
           , hudNote "200 Hz -> 0, 400 Hz -> 0.5, 800 Hz -> 1 (log);  petals = 3 + round(6 uPitch)" 36 (ht - 46) dimc 14
           , hudPanel (bx - 14) (by - 70) 450 110 215
           , hudNote ("Melody (16 beats, seed " ++ show (wSeed w) ++ ")") bx (by - 48) ink 14
           , Pictures [ Color (col (if i == wStep w then amb else if m == Nothing then linec else cyn)) (rectTL x (by + 20 - max 3 h) 20 (max 3 h))
                      | (i, m) <- zip [0 :: Int ..] (wMelody w), let x = bx + i2f i * 26
                      , let h = maybe 0 (\n -> 8 + i2f (idxOf n) / i2f (nS - 1) * 40) m ]
           , drawSelfTest env (wTest w) ] ]

event :: Env -> Event -> World -> IO World
event _ ev w = case ev of
  EventKey (MouseButton LeftButton) Down _ _ -> pure w { wAudio = True }
  EventKey (SpecialKey KeySpace) Down _ _ -> pure w { wAudio = True, wPlay = not (wPlay w) }
  EventKey (SpecialKey KeyUp) Down _ _ -> pure w { wAudio = True, wTempo = min (length tempos - 1) (wTempo w + 1) }
  EventKey (SpecialKey KeyDown) Down _ _ -> pure w { wAudio = True, wTempo = max 0 (wTempo w - 1) }
  EventKey (Char c) Down _ _
    | c == 'n' || c == 'N' -> pure (newSeed (wSeed w + 1) w { wAudio = True })
    | otherwise -> pure w { wAudio = True }
  EventKey (SpecialKey _) Down _ _ -> pure w { wAudio = True }
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. N でメロディを変えて、花びらの数が音の高さで変わるのを見よう（低い音 = 少ない、高い音 = 多い）
-- 2. flower の 0.6 * level を 2.0 * level にすると、音量でもっと大きくふくらむ
-- 3. ★ scaleNotes を別の音の並び（例：[60, 62, 64, 65, 67, 69, 71, 72]）にすると、雰囲気はどう変わる？
-- 4. 輪の速さ since * 1.4 をテンポに合わせて変えてみよう

-- ---- 自己テスト（同じ式で）
selfTest :: [(String, Bool)]
selfTest =
  let a = 0.3
      sine = [ a * sin (2 * pi * 500 * i2d n / 48000) | n <- [0 .. 4799 :: Int] ]
      nN = 1024 :: Int
      sr = 48000
      x = [ sin (2 * pi * 440 * i2d n / sr) | n <- [0 .. nN - 1] ]
      pk = peakBin (dftMag x)
      fEst = i2d pk * sr / i2d nN
      m1 = makeMelody 17
      m2 = makeMelody 17
      m3 = makeMelody 18
      pns = map (pitchNorm . midiHz) scaleNotes
      pnOk = all (\p -> p >= 0 && p <= 1) pns && and (zipWith (<) pns (drop 1 pns)) && near (pitchNorm 400) 0.5 1e-12
      ts = [ i2d i * 0.01 | i <- [0 .. 299 :: Int] ]
      envOk = near (envLevel 0) 1 1e-9 && envLevel (-1) == 0 && and [ envLevel (t + 0.01) < envLevel t && envLevel t <= 1 | t <- ts ]
      probe = renderProbe (flower 1.6 1 0.5 0.5 0.3)
  in [ ("音の番号 → 周波数：69 番 = 440 Hz、81 番 = 880 Hz（1 オクターブ上は 2 倍）、57 番 = 220 Hz", near (midiHz 69) 440 1e-9 && near (midiHz 81) 880 1e-9 && near (midiHz 57) 220 1e-9)
     , ("振幅 0.3 のサイン波（ちょうど 50 周期）の RMS = 0.3/√2（1e-12）", near (rmsOf sine) (a / sqrt 2) 1e-12)
     , ("440 Hz のサイン波を DFT すると、いちばん大きな山は 440 Hz から 1 目もり（" ++ fmtN (sr / i2d nN) 1 ++ " Hz）以内：" ++ fmtN fEst 1 ++ " Hz", abs (fEst - 440) <= sr / i2d nN)
     , ("同じ種なら同じメロディ、ちがう種ならちがう。音はどれも 5 音音階の中", m1 == m2 && m1 /= m3 && all (maybe True (`elem` scaleNotes)) m1 && any (/= Nothing) m1)
     , ("高さの値 uPitch：使う音はどれも 0〜1 で、高い音ほど大きい。400 Hz はちょうど 0.5", pnOk)
     , ("楽譜から計算する音量：鳴った瞬間 1、そのあと減るだけ、鳴る前は 0", envOk)
     , ("CPU の描画関数（シェーダーの代わり）が、画用紙 8 × 6 の全部の画素を有限の色で塗った（真っ黒ではない）", probe) ]

-- ==================================================
-- ここから下は「シェーダーの道具」（中身は読まなくても OK。消さないでね）
-- Haskell にはシェーダー（GPU）がないので、p5.js 版の「JS 版の同じ式」を CPU で画素ごとに計算し、
-- 粗い画素の絵（pixelImage）にして拡大する。座標は p5.js 版と同じ（左上が原点、y は下向き）、
-- シェーダーの uv は左下が (0, 0)、右上が (1, 1)。計算は Double（倍精度）、描くときだけ Float
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列
-- ==================================================
-- ---- 色と小さな道具（夜のスクリーン：濃い紺の地に明るい文字、アクセントは電気のシアンと温かいアンバー）
type RGB = (Float, Float, Float)

bgc, ink, cyn, amb, grn, coral, lilac, dimc, panelc, linec :: RGB
bgc = (9, 13, 32)                             -- 背景（濃い紺）
ink = (232, 238, 250)                         -- 文字（白に近い）
cyn = (64, 222, 255)
amb = (255, 178, 64)
grn = (110, 226, 160)
coral = (255, 112, 112)
lilac = (184, 154, 255)
dimc = (150, 162, 196)
panelc = (12, 18, 42)
linec = (60, 76, 124)
col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- clampv(v, a, b)：はさむ（NaN なら a に戻す）
clampv :: Double -> Double -> Double -> Double
clampv v a b = if isNaN v then a else if v < a then a else if v > b then b else v

clampF' :: Float -> Float -> Float -> Float
clampF' v a b = if isNaN v then a else if v < a then a else if v > b then b else v

sumOf :: [Double] -> Double                   -- 左から順に足す（JavaScript の for と同じ順番）
sumOf = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

f2 :: Double -> Float                         -- 描くときの Float（NaN は 0）
f2 v = if isFin v then realToFrac v else 0

i2f :: Int -> Float
i2f = fromIntegral

i2d :: Int -> Double
i2d = fromIntegral

-- JavaScript の Math.round（.5 は大きいほうへ）と Math.floor
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

floorI :: Double -> Int
floorI v = if isNaN v || isInfinite v then 0 else floor (clampv v (-1e15) 1e15)

-- Math.max・Math.min と同じく NaN が混じったら NaN
maxN, minN :: Double -> Double -> Double
maxN a b = if isNaN a || isNaN b then 0 / 0 else max a b
minN a b = if isNaN a || isNaN b then 0 / 0 else min a b

-- Math.max(...a)・Math.min(...a)（NaN が混じれば NaN、空なら −∞・+∞）
maxL, minL :: [Double] -> Double
maxL = foldl' maxN (-1 / 0)
minL = foldl' minN (1 / 0)

-- Math.hypot(a, b, …)（JavaScript エンジンと同じ計算：最大で割ってから足す）
hypotJs :: [Double] -> Double
hypotJs xs
  | any isInfinite xs = 1 / 0
  | any isNaN xs = 0 / 0
  | mx == 0 = 0
  | otherwise = sqrt s * mx
  where
    mx = foldl' (\m v -> let a = abs v in if a > m then a else m) 0 xs
    (s, _) = foldl' (\(sm, c) v -> let n = abs v / mx
                                       su = n * n - c
                                       p = sm + su
                                   in (p, (p - sm) - su)) (0, 0) xs

hypot :: Double -> Double -> Double
hypot a b = hypotJs [a, b]

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

lastOr :: a -> [a] -> a
lastOr d xs = if null xs then d else last xs

-- リストの i 番目を f で変える
modifyAt :: Int -> (a -> a) -> [a] -> [a]
modifyAt i f xs = [if k == i then f x else x | (k, x) <- zip [0 ..] xs]

setAt :: Int -> a -> [a] -> [a]
setAt i v = modifyAt i (const v)

-- 長さ n までに（古いものから捨てる。p5.js 版の push → shift）
pushCap :: Int -> a -> [a] -> [a]
pushCap n v xs = let ys = xs ++ [v] in if length ys > n then drop (length ys - n) ys else ys

-- いちばん小さい値の番号（同点なら小さい番号）
argMin :: [Double] -> Int
argMin xs = fst (foldl' (\(bi, bv) (i, v) -> if v < bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))

-- 1 次元の配列の i 番目（なければ 0）
outAt :: U.Vector Double -> Int -> Double
outAt v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

vec :: [Double] -> U.Vector Double
vec = U.fromList

-- 数を書く（p5.js 版の fmtN：toFixed(d)、"-0.00" は "0.00" に。∞ は画面では inf）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "-" else "") ++ fixedDigits n d
  where n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer

fixedDigits :: Integer -> Int -> String
fixedDigits n d =
  let ds = show n
      padded = replicate (d + 1 - length ds) '0' ++ ds
      (ip, fp) = splitAt (length padded - d) padded
  in if d > 0 then ip ++ "." ++ fp else ip

-- v.toExponential(d)（例 6.7e-9）
toExpN :: Int -> Double -> String
toExpN d v
  | not (isFin v) = jsNum v
  | v == 0 = "0" ++ (if d > 0 then "." ++ replicate d '0' else "") ++ "e+0"
  | otherwise =
      let a = toRational (abs v)
          top = 10 ^ (d + 1) :: Integer
          e0 = floor (logBase 10 (abs v)) :: Int
          pick e = (floor (a / (10 ^^ (e - d)) + 1 / 2) :: Integer, e)
          (n1, e1) = let (n, e) = pick e0 in if n >= top then pick (e0 + 1) else if n < top `div` 10 then pick (e0 - 1) else (n, e)
          (n2, e2) = if n1 >= top then (n1 `div` 10, e1 + 1) else (n1, e1)
          ds = show n2
      in (if v < 0 then "-" else "") ++ take 1 ds ++ (if d > 0 then "." ++ drop 1 ds else "") ++ "e" ++ (if e2 >= 0 then "+" else "-") ++ show (abs e2)

-- JavaScript の数の書き方（String(v)：いちばん短い 10 進数）
jsNum :: Double -> String
jsNum v
  | isNaN v = "NaN"
  | isInfinite v = if v > 0 then "Infinity" else "-Infinity"
  | v == 0 = "0"
  | v < 0 = '-' : jsNum (negate v)
  | otherwise =
      let (ds0, e) = floatToDigits 10 v
          ds = concatMap show ds0
          k = length ds
      in if e >= k && e <= 21 then ds ++ replicate (e - k) '0'
         else if e > 0 && e <= 21 then take e ds ++ "." ++ drop e ds
         else if e > -6 && e <= 0 then "0." ++ replicate (negate e) '0' ++ ds
         else take 1 ds ++ (if k > 1 then "." ++ drop 1 ds else "") ++ "e" ++ (if e - 1 >= 0 then "+" else "-") ++ show (abs (e - 1))

-- +v.toPrecision(k)（有効数字 k 桁に丸めた数）と、その書き方（目盛りの数）
roundPrec :: Int -> Double -> Double
roundPrec k v
  | not (isFin v) || v == 0 = 0
  | otherwise =
      let a = toRational (abs v)
          e0 = floor (logBase 10 (abs v)) :: Int
          top = 10 ^ k :: Integer
          pick e = (floor (a / (10 ^^ (e - k + 1)) + 1 / 2) :: Integer, e)
          (n1, e1) = let (n, e) = pick e0 in if n >= top then pick (e0 + 1) else if n < top `div` 10 then pick (e0 - 1) else (n, e)
          (n2, e2) = if n1 >= top then (n1 `div` 10, e1 + 1) else (n1, e1)
          r = fromRational (fromIntegral n2 * 10 ^^ (e2 - k + 1)) :: Double
      in if v < 0 then negate r else r

precN :: Int -> Double -> String
precN k = jsNum . roundPrec k

type V2 = (Double, Double)                    -- 2 次元の点・ベクトル

-- いちばん大きい値の番号（同点なら小さい番号。p5.js 版の argMax）
argMax :: [Double] -> Int
argMax xs = fst (foldl' (\(bi, bv) (i, v) -> if v > bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))

-- JavaScript の a % b（小数でもちょうど。符号は a と同じ）
jsMod :: Double -> Double -> Double
jsMod a b
  | not (isFin a) || isNaN b || b == 0 = 0 / 0
  | isInfinite b = a
  | abs a < abs b = a
  | otherwise = let ra = toRational a
                    rb = toRational b
                    q = truncate (ra / rb) :: Integer
                in fromRational (ra - rb * fromIntegral q)

-- GLSL と同じ名前・同じ定義の関数（p5.js 版の JS 版と同じ式）
type C3 = (Double, Double, Double)            -- 色（0〜1）。GLSL の vec3

fract1 :: Double -> Double                    -- GLSL の fract
fract1 x = x - floorD x

floorD :: Double -> Double                    -- GLSL の floor（小数のまま。NaN なら 0）
floorD x
  | abs x < 1e15 = fromIntegral (floor x :: Int)
  | isNaN x = 0
  | otherwise = x

modGL :: Double -> Double -> Double           -- GLSL の mod（負の数でも 0〜y）
modGL x y = x - y * floorD (x / y)

mixv :: Double -> Double -> Double -> Double  -- GLSL の mix
mixv a b t = a + (b - a) * t

mix3 :: C3 -> C3 -> Double -> C3
mix3 (a1, a2, a3) (b1, b2, b3) t = (mixv a1 b1 t, mixv a2 b2 t, mixv a3 b3 t)

sc3 :: Double -> C3 -> C3
sc3 k (a, b, c) = (k * a, k * b, k * c)

add3c :: C3 -> C3 -> C3
add3c (a1, a2, a3) (b1, b2, b3) = (a1 + b1, a2 + b2, a3 + b3)

stepFn :: Double -> Double -> Double          -- GLSL の step
stepFn e x = if x < e then 0 else 1

smoothStep :: Double -> Double -> Double -> Double   -- GLSL の smoothstep
smoothStep e0 e1 x = let t = clampv ((x - e0) / (e1 - e0)) 0 1 in t * t * (3 - 2 * t)

signD :: Double -> Double                     -- Math.sign
signD v = if v > 0 then 1 else if v < 0 then -1 else v

-- ---- 種つきの乱数（同じ種なら毎回同じ列 → 実験をくり返せる。p5.js 版の mulberry32 と同じ）
newtype Rng = Rng Word32

rndOut :: Word32 -> Double
rndOut a =
  let t1 = (a `xor` (a `shiftR` 15)) * (a .|. 1)
      t2 = t1 `xor` (t1 + (t1 `xor` (t1 `shiftR` 7)) * (t1 .|. 61))
  in fromIntegral (t2 `xor` (t2 `shiftR` 14)) / 4294967296

-- 乱数を順に引く計算（p5.js 版で rnd() を呼ぶ順をそのまま書ける）。状態 = いまの乱数の列
newtype R a = R { runR :: Rng -> (a, Rng) }

instance Functor R where
  fmap f (R g) = R (\s -> case g s of (a, !s') -> (f a, s'))
instance Applicative R where

  pure a = R (\s -> (a, s))
  R f <*> R g = R (\s -> case f s of (h, !s1) -> case g s1 of (a, !s2) -> (h a, s2))
instance Monad R where
  R g >>= k = R (\s -> case g s of (a, !s1) -> runR (k a) s1)

-- seedRng(s)：列を種 s から始め直す（0 なら 1）
seedRng :: Int -> R ()
seedRng s = R (\_ -> ((), rngOf s))

rngOf :: Int -> Rng
rngOf s = let w = fromIntegral s :: Word32 in Rng (if w == 0 then 1 else w)

-- 種 s から始めて結果だけ
withSeed :: Int -> R a -> a
withSeed s m = fst (runR m (rngOf s))

-- 乱数の列 g で計算して、(結果, 進んだ列)
runWith :: Rng -> R a -> (a, Rng)
runWith g m = runR m g

-- いまの列を覚えておいて、あとで戻す（p5.js 版の keep = rngState … rngState = keep）
keepRng :: R a -> R a
keepRng m = R (\s -> (fst (runR m s), s))

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\(Rng s) -> let a = s + 0x6d2b79f5 in (rndOut a, Rng a))

-- 別の用事で乱数を使うときは、今の位置を預けて、あとで戻す（p5.js 版の rngPush(s) … rngPop()）
withRngPush :: Int -> R a -> R a
withRngPush s m = R (\g -> (fst (runR m (rngOf s)), g))

rndRange :: Double -> Double -> R Double      -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd

rndInt :: Int -> R Int                        -- 0〜n−1 の整数
rndInt n = fmap (\u -> min (n - 1) (floorI (u * i2d n))) rnd

-- 標準正規分布（ボックス-ミュラー、u = 1 − rnd() なので log(0) にならない）
randn :: R Double
randn = do
  u0 <- rnd
  v <- rnd
  let u = 1 - u0
  pure (sqrt (-2 * log u) * cos (2 * pi * v))

-- n 回くり返して結果を順に集める（1 回ずつ状態を進める）
replicateR :: Int -> R a -> R [a]
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

-- 乱数を使う左たたみ込み（JavaScript の for で状態を書きかえていく計算）
foldlR :: (b -> a -> R b) -> b -> [a] -> R b
foldlR f = go
  where go !acc [] = pure acc
        go !acc (x : xs) = f acc x >>= \a -> go a xs

-- ---- 音の道具（Art.Sound）。全体の音量 master は小さめ（0.1 以下）
master :: Float
master = 0.06                                 -- ★ 全体の音量（0.1 以下にしておく）

-- 1 つの短い音：周波数、音量（0〜1、master を掛ける）、長さ（秒）、波形
playHit :: Float -> Float -> Float -> Wave -> IO ()
playHit freq vol dur wv = playTone (clampF' freq 60 4000) (min 0.1 master * clampF' vol 0.001 1) dur wv

-- ---- CPU の「シェーダー」：画面を k × k 画素のマスに分け、マスのまん中の uv で式を計算して塗る
-- fn u v → 色（0〜1）。u は左 0〜右 1、v は下 0〜上 1（GLSL の vUv と同じ向き）
shadeGrid :: Int -> Int -> (Double -> Double -> C3) -> Int -> Int -> (Word8, Word8, Word8)
shadeGrid gw gh fn i j =
  let (r, g, b) = fn ((i2d i + 0.5) / i2d gw) (1 - (i2d j + 0.5) / i2d gh)
  in (q8 r, q8 g, q8 b)

q8 :: Double -> Word8                         -- 0〜1 → 0〜255 に四捨五入（はみ出しと NaN は切りつめ。8 ビットの画面と同じ）
q8 v = if isNaN v then 0 else fromIntegral (floorI (clampv v 0 1 * 255 + 0.5))

-- 画面いっぱい（gloss の座標でまん中に置く）。k = 1 マスの画素数
shadeFull :: Env -> Int -> (Double -> Double -> C3) -> Picture
shadeFull env k fn =
  let (gw, gh) = gridSize env k
  in Scale (envW env / i2f gw) (envH env / i2f gh) (pixelImage gw gh 1 (shadeGrid gw gh fn))

gridSize :: Env -> Int -> (Int, Int)
gridSize env k = (max 8 (ceiling (envW env / i2f k)), max 6 (ceiling (envH env / i2f k)))

-- p5.js 座標の左上 (x, y)、大きさ w × h に、gw × gh 画素の絵を拡大して置く（view の中で使う）
shadeAt :: Float -> Float -> Float -> Float -> Int -> Int -> (Double -> Double -> C3) -> Picture
shadeAt x y w h gw gh fn =
  Translate (x + w / 2) (y + h / 2) (Scale (w / i2f gw) (negate h / i2f gh) (pixelImage gw gh 1 (shadeGrid gw gh fn)))

-- 少しずつ描く絵（レイマーチングは重いので、1 フレームに数行ずつ計算して、ためておく）
data Prog = Prog { pgW :: !Int, pgH :: !Int, pgRow :: !Int, pgDone :: !Bool, pgBuf :: !(U.Vector Word8) }

progNew :: Int -> Int -> Prog
progNew w h = Prog w h 0 False (U.replicate (w * h * 3) 0)

-- 上から 1 行ずつ、ms ミリ秒たつまで計算する（少なくとも 1 行。最後まで行ったら上に戻って描き直す）
-- fn i j は画素 (i, j)（上が j = 0）の色。pgRow pg == 0 のときが新しい 1 枚の始まり
progStep :: Double -> (Int -> Int -> C3) -> Prog -> IO Prog
progStep ms fn pg
  | w <= 0 || h <= 0 = pure pg
  | otherwise = do
      t0 <- getMonotonicTime
      mb <- U.thaw (pgBuf pg)
      let row j = forM_ [0 .. w - 1] (\i -> do
                    let (a, b, c) = fn i j
                        o = 3 * (j * w + i)
                    UM.unsafeWrite mb o (q8 a)
                    UM.unsafeWrite mb (o + 1) (q8 b)
                    UM.unsafeWrite mb (o + 2) (q8 c))
          go j = do
            row j
            t <- getMonotonicTime
            if j + 1 >= h || (t - t0) * 1000 >= ms then pure (j + 1) else go (j + 1)
      r1 <- go (pgRow pg)
      buf <- U.unsafeFreeze mb
      pure pg { pgRow = if r1 >= h then 0 else r1, pgDone = pgDone pg || r1 >= h, pgBuf = buf }
  where
    w = pgW pg
    h = pgH pg

-- 描き直しを上から始める（設定を変えたとき）
progRestart :: Prog -> Prog
progRestart pg = pg { pgRow = 0 }

-- 画面いっぱいに置く（gloss の座標）
progFull :: Env -> Prog -> Picture
progFull env pg = Scale (envW env / i2f (pgW pg)) (envH env / i2f (pgH pg)) (progImage pg)

progImage :: Prog -> Picture
progImage pg =
  let w = pgW pg
      b = pgBuf pg
  in pixelImage w (pgH pg) 1 (\i j -> let o = 3 * (j * w + i) in (U.unsafeIndex b o, U.unsafeIndex b (o + 1), U.unsafeIndex b (o + 2)))

-- 画素 (i, j) の uv（GLSL の vUv）
pixUv :: Int -> Int -> Int -> Int -> V2
pixUv w h i j = ((i2d i + 0.5) / i2d w, 1 - (i2d j + 0.5) / i2d h)

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- 矢印（太さ wt、先の大きさ hs。長さ 0.5 以下なら描かない）
arrowLine :: Float -> Float -> Float -> Float -> Float -> Float -> Picture
arrowLine wt x1 y1 x2 y2 hs =
  let l = hyp (x2 - x1) (y2 - y1)
      ux = (x2 - x1) / l
      uy = (y2 - y1) / l
  in if not (l > 0.5) then Blank else
       Pictures [ lineW wt (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
                , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ]

-- 点線（太さ wt、線 on、すき間 off ピクセル）
dashLine :: Float -> Float -> Float -> Float -> Float -> Float -> Float -> Picture
dashLine wt x1 y1 x2 y2 on off =
  let l = hyp (x2 - x1) (y2 - y1)
      per = on + off
      p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)
  in if not (l > 0) || not (per > 0) then Blank else
       Pictures [ lineW wt (p s) (p (min l (s + on))) | s <- takeWhile (< l) (iterate (+ per) 0) ]

-- 点線の折れ線
dashPath :: Float -> Float -> Float -> [(Float, Float)] -> Picture
dashPath wt on off pts = Pictures [ dashLine wt x1 y1 x2 y2 on off | ((x1, y1), (x2, y2)) <- zip pts (drop 1 pts) ]

-- 画面の文字は ASCII だけ（∞ や − などは近い ASCII に直す）
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '∞' -> "inf"; '−' -> "-"; '×' -> "x"; '≈' -> "~"; '≤' -> "<="; '≥' -> ">="; '→' -> "->"; '←' -> "<-"
          '·' -> "."; '…' -> "..."; '✓' -> "OK"; '✗' -> "x"; 'π' -> "pi"; 'α' -> "alpha"; 'β' -> "beta"; 'θ' -> "theta"
          'ω' -> "omega"; 'τ' -> "tau"; 'Δ' -> "d"; '°' -> " deg"; '²' -> "^2"; '³' -> "^3"; 'μ' -> "mu"; '±' -> "+-"
          'σ' -> "s"; 'φ' -> "phi"; 'ψ' -> "psi"; 'ε' -> "eps"; 'γ' -> "gamma"; 'λ' -> "lambda"; 'η' -> "eta"
          'Σ' -> "sum "; '√' -> "sqrt"; '≠' -> "!="; '↑' -> "^"; '↓' -> "v"; '≪' -> "<<"; '⇔' -> "<->"
          _ -> [c]

-- 左下が (x, y) の文字（y は文字の下の線 = BASELINE）
say :: String -> Float -> Float -> Float -> Color -> Picture
say s x y size c = Translate x y (Scale 1 (-1) (label 0 0 size c (asciiText s)))

-- 中央揃え・右揃えの文字（y は文字の下の線）
sayC, sayR :: String -> Float -> Float -> Float -> Color -> Picture
sayC s x y size c = say s (x - textW s size / 2) y size c
sayR s x y size c = say s (x - textW s size) y size c

-- 上下も中央に（textAlign(CENTER, CENTER)）
sayM :: String -> Float -> Float -> Float -> Color -> Picture
sayM s x y size c = sayC s x (y + size * 0.4) size c

-- 左揃え・右揃えで上下は中央（textAlign(LEFT, CENTER)、(RIGHT, CENTER)）
sayLM, sayRM :: String -> Float -> Float -> Float -> Color -> Picture
sayLM s x y size c = say s x (y + size * 0.4) size c
sayRM s x y size c = sayR s x (y + size * 0.4) size c

-- 上が y の文字（textAlign(…, TOP)）。center = True なら中央揃え
sayT :: String -> Float -> Float -> Float -> Color -> Bool -> Picture
sayT s x y size c center = (if center then sayC else say) s x (y + size * 0.85) size c

-- p5.js 版の memo(s, x, y, 色, 大きさ)：左揃え・BASELINE（大きさは 14 より小さくしない）
memo :: String -> Float -> Float -> RGB -> Float -> Picture
memo s x y c sz = say s x y (max 14 sz) (col c)

textW :: String -> Float -> Float             -- 文字の幅（だいたい）
textW s size = fromIntegral (length (asciiText s)) * size * 0.72

-- 幅 w に収まるように単語の切れ目で折り返す
wrapText :: Float -> Float -> String -> [String]
wrapText w size s = concatMap wrapLine (lines s)
  where
    wrapLine ln = go "" (toks (dropWhile (== ' ') ln))
    toks str = case break (== ' ') str of
      ("", _) -> []
      (wd, rest) -> let (sp, rest') = span (== ' ') rest in (wd, sp) : toks rest'
    go cur [] = [cur | not (null cur)]
    go cur ((wd, sp) : ts) =
      let cand = cur ++ wd
      in if null cur || textW cand size <= w then go' cand sp ts else trimR cur : go' wd sp ts
    go' cur sp ts = if null ts then [cur] else go (cur ++ sp) ts
    trimR = reverse . dropWhile (== ' ') . reverse

-- 中心 (x, y)、直径 d の円（p5.js の circle）
circleAt :: Float -> Float -> Float -> Picture
circleAt x y d = Translate x y (disc (max 0 d / 2))

-- 直径 d、太さ wt の輪
ringAt :: Float -> Float -> Float -> Float -> Picture
ringAt x y d wt = Translate x y (ring (max 0 d / 2) wt)

-- 左上が (x, y) の塗りつぶした長方形
rectTL :: Float -> Float -> Float -> Float -> Picture
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

-- 左上が (x, y) の長方形の枠（太さ wt）
frameTL :: Float -> Float -> Float -> Float -> Float -> Picture
frameTL wt x y w h = if wt <= 1 then Line [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]
                     else thickPath wt [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y - wt / 2)]

hyp :: Float -> Float -> Float
hyp a b = sqrt (a * a + b * b)

-- 太さ wt の線分（1 以下は細い線）
lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

-- パネル（p5.js 版の枠つきの長方形）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Pictures [Color (col panelc) (rectTL x y w h), Color (col linec) (frameTL 1 x y w h)]

-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w。1 以下は細い線）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> if w <= 1 then Line pts else thickPath w pts
  _ -> Blank

-- 半透明の板（p5.js 版の hudPanel：角の丸い枠つきの四角。a = 不透明さ 0〜255）
hudPanel :: Float -> Float -> Float -> Float -> Float -> Picture
hudPanel x y w h a = Pictures [Color (colA a panelc) (rectTL x y w h), Color (col linec) (frameTL 1 x y w h)]

-- 文字（左揃え、y は文字の下の線。大きさは 14 より小さくしない）
hudNote :: String -> Float -> Float -> RGB -> Float -> Picture
hudNote s x y c sz = say s x y (max 14 sz) (col c)

-- 左上の見出しと操作の説明（うす暗い板の上に。説明は幅に合わせて折り返す）
hudTitle :: Env -> Float -> String -> String -> Picture
hudTitle env w0 t s =
  let w = min (envW env - 40) w0
      ls = wrapText (w - 30) 14 s
  in Pictures ( hudPanel 20 14 w (58 + 19 * i2f (length ls)) 200
              : say t 34 42 20 (col ink)
              : [ say ln 34 (66 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] ls ] )

-- 小さな絵を板の上に拡大して貼る（画素がわかるように、ぼかさない）
showInset :: Float -> Float -> Float -> Float -> String -> Picture -> Picture
showInset x y w h title img = Pictures [hudPanel (x - 8) (y - 30) (w + 16) (h + 40) 225, hudNote title x (y - 10) ink 14, img]

-- 背景（濃い紺）
nightBoard :: Env -> Picture
nightBoard env = Color (col bgc) (rectTL 0 0 (envW env) (envH env))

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

-- 右下に小さく（p5.js 版の drawSelfTest）
drawSelfTest :: Env -> [(String, Bool)] -> Picture
drawSelfTest env rs = drawSelfTestAt (envW env - 210) (envH env - 14) rs

drawSelfTestAt :: Float -> Float -> [(String, Bool)] -> Picture
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col grn else col coral)

-- シェーダーの代わりの確認：CPU の描画関数で 8 × 6 の画用紙を塗る → 48 画素すべてが有限の色で、全部が真っ黒ではない
renderProbe :: (Double -> Double -> C3) -> Bool
renderProbe fn =
  let px = [ fn ((i2d i + 0.5) / 8) (1 - (i2d j + 0.5) / 6) | j <- [0 .. 5 :: Int], i <- [0 .. 7 :: Int] ]
      fin = [ () | (r, g, b) <- px, all isFin [r, g, b] ]
      lit = [ () | (r, g, b) <- px, q8 r > 0 || q8 g > 0 || q8 b > 0 ]
  in length fin == 48 && not (null lit)
