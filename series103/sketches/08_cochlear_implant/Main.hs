-- ============================================
-- 08 人工内耳のしくみ 🔊 ─ 音を数本の周波数の帯域に分け、帯域ごとの「強さの変化」（包絡）だけを取り出して、それぞれの電極に送る。
-- 細かい波の形は捨てる。その様子を耳で確かめるのがボコーダ：帯域ごとのノイズを、包絡で大きくしたり小さくしたりして足す。
-- チャンネルの数を 1 → 16 に増やすと、音の高さの動きや和音のちがいが分かりやすくなる。どの音もこの中で合成したもの
-- しくみの模型です。本物の機器や、使っている人の聞こえ方は、これよりずっと複雑で、人によってちがいます
-- クリック／スペース 元の音 → 変えた音を鳴らす（音量は小さめ）　↑↓ チャンネル数　Z X C V 音の種類　M ノイズ／正弦波（Haskell 版の音は短い正弦波の連なり）　Q 消音　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Control.Monad.ST (runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.Fixed (mod')
import Data.List (foldl', sortBy)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word32, Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

fsA, durSec, bandLo, bandHi, envHz, master, gapS :: Double
fsA = 16000                                   -- 音の標本化周波数 [Hz]
durSec = 1.6                                  -- 長さ [秒]
bandLo = 200                                  -- ★ 使う周波数の範囲 [Hz]（ちょうど 5 オクターブ）
bandHi = 6400
envHz = 60                                    -- ★ 包絡のなめらかさ [Hz]（1 次の低域通過の遮断周波数）
master = 0.06                                 -- ★ 全体の音量（0.1 以下にしておく）
gapS = 0.4                                    -- 元の音と変えた音のあいだの休み [秒]

nS :: Int
nS = 25600                                    -- 点の数 = fsA × durSec

chans :: [Int]
chans = [1, 2, 4, 8, 16]                      -- ★ チャンネルの数

sndNames :: [String]                          -- 上がる音、和音 2 つ、あ→い→う の模型、ミレドレ
sndNames = ["rising tone", "two chords", "vowels a-i-u (model)", "melody E D C D"]

-- ---- 元の音（倍音のある音を式で作る）
sound :: Int -> Vec
sound k = level (U.imap (\i v -> v * min 1 (min (i2d i / 400) (i2d (nS - i) / 800))) raw)
  where
    at f = U.generate nS (\i -> let t = i2d i / fsA in f t (t / durSec))
    tone f0 tt m = go 1 0 where go h !s = if h > m then s else go (h + 1) (s + sin (2 * pi * f0 * i2d h * tt) / i2d h) :: Double
    phase f = U.postscanl' (+) 0 (at (\_ u -> f u / fsA))          -- 周波数を足していった位相 [回転]
    raw = case k of
      0 -> U.map (\p -> sin (2 * pi * p) + 0.4 * sin (4 * pi * p)) (phase (\u -> 220 * 8 ** u))      -- 220 → 1760 Hz（3 オクターブ）
      1 -> at (\t u -> let (a, b, c) = if u < 0.5 then (262, 330, 392) else (262, 349, 440)
                           tt = t `mod'` (durSec / 2)
                       in (tone a t (6 :: Int) + tone b t 6 + tone c t 6) * min 1 (tt * 40) * exp (-1.5 * tt))
      2 -> vowels (U.map (\p -> if p `mod'` 1 < 0.08 then 1 else 0) (phase (\u -> 130 - 15 * u)))    -- 声帯のパルス列の模型
      _ -> at (\t u -> let q = min 3 (floorI (u * 4))
                           tt = t - i2d q * durSec / 4
                       in tone (at' [330, 294, 262, 294] q 294) t 8 * min 1 (tt * 60) * exp (-3 * tt))

-- 3 つの母音：声帯のパルスを、母音の共鳴の周波数（おおよその値）の帯域フィルタに通す
vowels :: Vec -> Vec
vowels y = U.concat (zipWith part [0 ..] [[800, 1200, 2500], [300, 2300, 3000], [330, 1300, 2300]])
  where
    part s fs = let a = s * nS `div` 3
                    b = (s + 1) * nS `div` 3
                    seg = U.slice a (b - a) y
                    outs = [ (g, fst (bqRun (bqMakeAt fsA BP f (f / w)) seg)) | (f, w, g) <- zip3 fs [80, 120, 160] [1, 0.7, 0.4] ]
                in U.imap (\i v -> v * min 1 (min (i2d i / 800) (i2d (b - a - i) / 800))) (sumScaled (b - a) outs)

level :: Vec -> Vec                           -- 大きさ（RMS）を 0.2 にそろえる
level y = if pk > 1 then U.map (/ pk) o else o
  where r = let v = rmsOf y in if v > 0 then v else 1
        o = U.map (\v -> 0.2 * v / r) y
        pk = U.foldl' (\a v -> max a (abs v)) 0 o

-- ---- 帯域フィルタ：等比の間隔の境目で、高域通過 × 低域通過（どちらも 4 次のバターワース = バイカッド 2 段、Q = 0.541 と 1.307）
edges :: Int -> [Double]
edges n = [ bandLo * (bandHi / bandLo) ** (i2d i / i2d n) | i <- [0 .. n] ]

data Band = Band { bFs :: ![Bq], bMid :: !Double }

bank :: Int -> [Band]
bank n = [ Band [ bqMakeAt fsA kind f q | q <- [0.5412, 1.3066], (kind, f) <- [(HP, a), (LP, b)] ] (sqrt (a * b)) | (a, b) <- zip (edges n) (drop 1 (edges n)) ]

bankPower :: [Band] -> Double -> Double       -- 全部の帯域の |H|² の和
bankPower bk f = sum' [ sq (product [ bqGainAt fsA q f | q <- bFs b ]) | b <- bk ]

through :: Band -> Vec -> Vec                 -- 1 つの帯域に通す
through b x = foldl' (\y q -> fst (bqRun q y)) x (bFs b)

noiseBands :: V.Vector [Vec]                  -- チャンネル数ごとの、帯域に分けたノイズ（RMS 1。1 度だけ計算する）
noiseBands = V.fromList [ [ let c = through b white in U.map (/ max 1e-300 (rmsOf c)) c | b <- bank n ] | n <- chans ]
  where white = whiteNoise nS 1038

-- 音 → 帯域 → 全波整流 + 1 次の低域通過 = 包絡（0 以上）→ 帯域のノイズ（または正弦波）にかけて足す。返り値は（合成した音, 包絡）
vocode :: Vec -> Int -> Bool -> (Vec, [Vec])
vocode x ci sine = (level out, envs)
  where
    bk = bank (at' chans ci 8)
    a = 1 - exp (-2 * pi * envHz / fsA)
    envs = [ U.postscanl' (\e v -> e + a * (abs v - e)) 0 (through b x) | b <- bk ]
    carriers = if sine then [ U.generate nS (\i -> sqrt 2 * sin (2 * pi * bMid b * i2d i / fsA)) | b <- bk ] else noiseBands V.! ci
    out = foldl' (\acc (e, c) -> U.zipWith3 (\o p q -> o + p * q) acc e c) (U.replicate nS 0) (zip envs carriers)

-- ---- スペクトログラム（1024 点 = 64 ms のハン窓、160 点 = 10 ms ごと。32 本の等比の帯に集める）。[列 × 32 + 帯] の dB
nCols :: Int
nCols = (nS - 1024) `div` 160 + 1

bandOfBin :: U.Vector Int                     -- FFT の k 番目 → 帯の番号（範囲の外は −1）
bandOfBin = U.generate 512 (\k -> if k < 2 then -1 else let j = floorI (32 * log (i2d k * fsA / 1024 / bandLo) / log (bandHi / bandLo)) in if j >= 0 && j < 32 then j else -1)

powerAt :: Vec -> Int -> Vec                  -- s 番目の点からの 1024 点のパワースペクトル
powerAt y s = U.zipWith (\a b -> a * a + b * b) (U.take 512 re) (U.take 512 im)
  where (re, im) = fft (U.zipWith (*) (U.slice (max 0 (min (nS - 1024) s)) 1024 y) (hannWin 1024)) (U.replicate 1024 0)

spec :: Vec -> Vec
spec y = U.concat [ U.map (\v -> 10 * log10 v) (U.accumulate (+) (U.replicate 32 1e-7) (U.filter ((>= 0) . fst) (U.zipWith (\j p -> (j, p / 65536)) bandOfBin (powerAt y (c * 160))))) | c <- [0 .. nCols - 1] ]

specLike :: Vec -> Vec -> Double              -- 2 枚の似ている度合い（振幅の相関）
specLike a b = corrOf (U.map amp a) (U.map amp b)
  where amp v = 10 ** (v / 20)

specPic :: Vec -> Picture                     -- 154 × 32 画素の絵（上が高い音）
specPic s = pixelImage nCols 32 1 (\c r -> let v = clampv ((ix s (c * 32 + 31 - r) + 45) / 35) 0 1 in (w8 (20 + 110 * v), w8 (30 + 196 * v), w8 (46 + 144 * v)))

-- ---- 計算の結果はとっておく（音 4 つ × チャンネル数 5 通り × ノイズ／正弦波）。必要になったときに 1 度だけ計算される
data Src = Src { sY, sSpec :: !Vec, sPic :: !Picture }

srcs :: V.Vector Src
srcs = V.fromList [ let y = sound k; s = spec y in Src y s (specPic s) | k <- [0 .. 3] ]

-- 合成した音の絵、包絡（20 点に 1 点に間引いたもの）とその最大、包絡の絵（横幅 1）、元の音との似ている度合い
data Voc = Voc { vPic :: !Picture, vEnv :: ![Vec], vMax :: !Double, vEnvPic :: !Picture, vLike :: !Double }

vocs :: V.Vector Voc
vocs = V.fromList [ makeVoc (srcs V.! k) ci sine | k <- [0 .. 3], ci <- [0 .. 4], sine <- [False, True] ]

makeVoc :: Src -> Int -> Bool -> Voc
makeVoc src ci sine = Voc (specPic s) thin mx pic (specLike (sSpec src) s)
  where
    (out, envs) = vocode (sY src) ci sine
    s = spec out
    thin = forceList [ U.generate (nS `div` 20) (\i -> U.unsafeIndex e (20 * i)) | e <- envs ]
    mx = foldl' (\m e -> U.foldl' max m (U.ifilter (\i _ -> i `mod` 5 == 0) e)) 1e-9 thin
    n = length envs
    rh = 200 / i2f n
    jump = if n > 8 then 16 else 8
    pic = Pictures [ Color (colA 170 (chanCol n k)) (Pictures [ Polygon [(p i, yb), (p (i + jump), yb), (p (i + jump), h (i + jump)), (p i, h i)] | i <- [0, jump .. nS `div` 20 - jump] ]) | (k, e) <- zip [0 ..] thin
                   , let yb = 200 - i2f k * rh - 1, let h i = yb - d2f (ix e (min (U.length e - 1) i) / mx) * rh * 0.9, let p i = i2f i / i2f (nS `div` 20) ]

chanCol :: Int -> Int -> RGB                  -- 低い音の帯域 = ミント → 高い音の帯域 = マゼンタ
chanCol n k = let f = i2f k / i2f (max 1 (n - 1)) in (122 + 110 * f, 226 - 88 * f, 190)

data World = World { wCi, wSnd :: !Int, wSine, wMute :: !Bool, wPlay :: !(Maybe Double), wNext :: !Int, wShown :: !Int }   -- 鳴らし始めてからの秒数、次に出す音の番号、右下の曲線に出した点の数

vocOf :: World -> Int -> Voc
vocOf w ci = vocs V.! ((wSnd w * 5 + ci) * 2 + fromEnum (wSine w))

world0 :: World
world0 = World 3 0 False False Nothing 0 0

main :: IO ()
main = runSketch (sketch "103-08 Cochlear implant" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> (vMax (vocOf world0 3) `seq` pure world0)
  , skStep  = step
  , skDraw  = draw
  , skEvent = event }

-- ---------- 音を出す：Art.Sound は短い正弦波しか鳴らせないので、0.1 秒ごとに「今の音に近い正弦波」を 4 つまで選んで鳴らす
chunkS :: Double
chunkS = 0.1

nChunk :: Int
nChunk = 16                                   -- 1 つの音 = 0.1 秒 × 16

step :: Env -> Float -> World -> IO World
step env dt w0 = case wPlay w of
  Nothing -> pure w
  Just t
    | t > 2 * durSec + gapS -> pure w { wPlay = Nothing }
    | wNext w < 2 * nChunk && t >= startOf (wNext w) -> do
        forM_ (tonesAt w (wNext w)) (\(f, v) -> playTone (d2f f) (d2f v) (d2f (chunkS * 1.3)) Sine)
        pure w { wPlay = Just (t + realToFrac dt), wNext = wNext w + 1 }
    | otherwise -> pure w { wPlay = Just (t + realToFrac dt) }
  where
    w | wShown w0 < length chans && envFrame env `mod` 6 == 0 = vLike (vocOf w0 (wShown w0)) `seq` w0 { wShown = wShown w0 + 1 }   -- 1 回に 1 つずつ計算
      | otherwise = w0
    startOf k = i2d (k `mod` nChunk) * chunkS + (if k >= nChunk then durSec + gapS else 0)

-- k 番目（0〜15 = 元の音、16〜31 = 変えた音）の 0.1 秒に鳴らす音 [(周波数, 音量)]。いちばん大きいところが master になるようにする
tonesAt :: World -> Int -> [(Double, Double)]
tonesAt w k
  | k < nChunk = share (rmsOf (part k) / max 1e-9 (foldl' max 0 (map (rmsOf . part) [0 .. nChunk - 1]))) peaks
  | otherwise = share (sqrt (sum' [ sq (envAt e j) | e <- vEnv v ]) / max 1e-9 (foldl' max 0 [ sqrt (sum' [ sq (envAt e i) | e <- vEnv v ]) | i <- [0 .. nChunk - 1] ])) chanTones
  where
    y = sY (srcs V.! wSnd w)
    v = vocOf w (wCi w)
    j = k - nChunk
    part i = U.slice (i * 1600) 1600 y
    -- 元の音：スペクトルの山
    p = powerAt y (k * 1600 + 288)
    peaks = [ (ix p i, i2d i * fsA / 1024) | i <- [6 .. 510], ix p i >= ix p (i - 1), ix p i > ix p (i + 1) ]
    -- 変えた音：帯域ごとに、正弦波ならまん中の高さ、ノイズなら帯域の中のでたらめな高さ（チャンネルが少ないときは数を増やす）
    envAt e i = ix e (i * 80 + 40)
    bk = zip (edges (length (vEnv v))) (drop 1 (edges (length (vEnv v))))
    m = if wSine w then 1 else max 1 (4 `div` length (vEnv v))
    chanTones = [ (sq (envAt e j) / i2d m, if wSine w then sqrt (a * b) else a * (b / a) ** uniAt 77 (k * 64 + c * 4 + q)) | (c, (e, (a, b))) <- zip [0 ..] (zip (vEnv v) bk), q <- [0 .. m - 1] ]
    share amp cand = let top = take 4 (sortBy (\a b -> compare (fst b) (fst a)) cand)
                         total = sum' (map fst top)
                     in [ (tidy f, a) | (pw, f) <- top, total > 0, let a = loud (master * amp * sqrt (pw / total)), a >= 0.01 ]
    loud a = min 0.1 (i2d (jsRound (100 * a)) / 100)                     -- Art.Sound の音量は 0.01 きざみ
    tidy f = 440 * 2 ** (i2d (jsRound (24 * logBase 2 (f / 440))) / 24)   -- 高さを 1/4 音にそろえる（音のファイルを使い回すため）

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "How a cochlear implant works (model): only the strength of each band is sent"
      ("click / space: play   up/down: channels (" ++ show n ++ ")   Z X C V: sound (" ++ at' sndNames (wSnd w) "" ++ ")   M: made of " ++ (if wSine w then "sines" else "noise") ++ "   Q: mute (" ++ (if wMute w then "on" else "off") ++ ")   S: save")
  -- 上から：元の音、電極の包絡、合成した音
  , note "(1) original sound, 200 to 6400 Hz (log scale)" x 116 (if on == 0 then ambrC else inkC), imageTL x 126 w' 150 nCols 32 (sPic (srcs V.! wSnd w)), headAt 126 150 (on == 0)
  , note ("(2) strength sent to each electrode (" ++ show n ++ " channels, top = high)") x 308 inkC, panelBox x 318 w' 200
  , Translate x 318 (Scale w' 1 (vEnvPic v))
  , Pictures [ sayR (fmtN e 0 ++ "-") (x - 4) (318 + 200 - (i2f k + 0.5) * rh + 5) 14 (col dimC) | (k, e) <- zip [0 .. n - 1] (edges n), n <= 8 || even k ]
  , headAt 318 200 (on >= 0)
  , note "(3) sound made from the envelopes (vocoder)" x 550 (if on == 1 then ambrC else inkC), imageTL x 560 w' 150 nCols 32 (vPic v), headAt 560 150 (on == 1)
  , note "0 s" x 730 dimC, note (showNum durSec ++ " s") (x + w' - 46) 730 dimC
  -- 右：蝸牛に並ぶ電極の図
  , note "cochlea and electrodes (drawing)" (x + w' + 50) 116 inkC
  , Color (col lineC) (Pictures [ circleAt a b 16 | k <- [0 .. 160 :: Int], let (a, b) = spiral (i2f k / 160) ])
  , Pictures [ Color (col (60 + 172 * q, 80 + 58 * q, 110 + 86 * q)) (circleAt a b (if n > 8 then 11 else 15)) | (k, e) <- zip [0 ..] (vEnv v), let (a, b) = spiral (0.04 + 0.62 * (1 - (i2f k + 0.5) / i2f n)), let q = d2f (ix e pos / vMax v) ]
  , notes (x + w' + 50) 366 20 dimC ["nearer the entrance = higher", "color: strength of the electrode"]
  -- 右下：チャンネル数と似ている度合い
  , plotAxes g "channels" "likeness of (1) and (3)" [] [0, 0.5, 1]
  , Pictures [ sayC (show c) (gX g i) (gy g + gh g + 20) 14 (col dimC) | (i, c) <- zip [0 ..] chans ]
  , curveXY g mintC 2.5 [ (i2d i, vLike (vocOf w i)) | i <- [0 .. wShown w - 1] ]
  , vLine g (col inkC) 1 (i2d (wCi w))
  , notes (gx g - 50) 650 19 dimC ["(correlation of the pictures, not of", "hearing.) In real implants currents", "spread, and hearing differs a lot", "from person to person"]
  , note (if on == 0 then "playing: original" else if on == 1 then "playing: " ++ show n ++ " channels" else "click to play (quiet)") (gx g - 50) 740 (if on >= 0 then ambrC else mintC)
  , drawSelfTest env selfTest ]
  where
    n = at' chans (wCi w) 8
    v = vocOf w (wCi w)
    x = 90
    w' = min 700 (envW env - 480)
    rh = 200 / i2f n
    tt = maybe (-1) id (wPlay w)
    on | tt < 0 = -1
       | tt < durSec = 0
       | tt > durSec + gapS && tt < 2 * durSec + gapS = 1
       | otherwise = -1 :: Int
    u = if on == 1 then tt - durSec - gapS else tt
    headAt yy h act = if act && u >= 0 then let hx = x + d2f (u / durSec) * w' in Color (col ambrC) (lineW 2 (hx, yy) (hx, yy + h)) else Blank
    pos = max 0 (min (nS `div` 20 - 1) (floorI ((if on >= 0 then u else 0.5) * fsA / 20)))
    spiral s = let a = -pi / 2 + s * 2.3 * 2 * pi
                   r = 100 - 78 * s
               in (x + w' + 170 + r * cos a, 236 + r * sin a)
    g = graph (x + w' + 80) 440 (max 200 (envW env - x - w' - 130)) 150 0 4 0 1

event :: Env -> Event -> World -> IO World
event env ev w
  | Just _ <- clickOf env ev = pure play
  | otherwise = case keyOf ev of
      Just (KC ' ') -> pure play
      Just KU -> pure (ready w { wCi = min 4 (wCi w + 1), wPlay = Nothing })
      Just KD -> pure (ready w { wCi = max 0 (wCi w - 1), wPlay = Nothing })
      Just (KC 'z') -> pure (pick 0)
      Just (KC 'x') -> pure (pick 1)
      Just (KC 'c') -> pure (pick 2)
      Just (KC 'v') -> pure (pick 3)
      Just (KC 'm') -> pure (ready w { wSine = not (wSine w), wPlay = Nothing, wShown = 0 })
      Just (KC 'q') -> pure w { wMute = not (wMute w), wPlay = if wMute w then wPlay w else Nothing }
      Just (KC 's') -> saveSvg "cochlear_implant" env (draw env w) >> pure w
      _ -> pure w
  where
    play = if wMute w then w else w { wPlay = Just 0, wNext = 0 }
    pick k = if k == wSnd w then w else ready w { wSnd = k, wPlay = Nothing, wShown = 0 }
    ready v = vMax (vocOf v (wCi v)) `seq` v

-- ---------- やってみよう ----------
-- 1. ↓ で 1 チャンネルにして鳴らそう。「上がる音」だと分かる？ 2、4、8 と増やすと、いつ分かる？
-- 2. V の「ミレドレ」のメロディは、C の「あ→い→う」の模型より、たくさんのチャンネルがいる？
-- 3. M で正弦波に変えると、どう聞こえる？ どちらが元の音に近い感じ？
-- 4. ★ envHz を 5 にすると、音の出だしはどうなる？

-- ---- 自己テスト（合成した信号だけを使う。音は鳴らさない）
selfTest :: [(String, Bool)]
selfTest =
  [ ("8 チャンネルの包絡は、どの時刻でも 0 以上で、ちゃんと動いている", length env8 == 8 && all (\e -> U.all (>= 0) e && maxV e > 1e-4) env8)
  , ("1〜16 のどのチャンネル数でも、帯域のパワーの和は 220〜5818 Hz で ±3 dB 以内（" ++ fmtN lo 2 ++ "〜" ++ fmtN hi 2 ++ " dB）", lo > -3 && hi < 3)
  , ("境目は等比：となりとの比はどこも 2^(5/16)、両はしは 200 Hz と 6400 Hz", length e16 == 17 && near (headOr 0 e16) 200 1e-9 && near (lastOr 0 e16) 6400 1e-6 && and (zipWith (\a b -> near (b / a) (2 ** (5 / 16)) 1e-9) e16 (drop 1 e16)))
  , ("上がる音の図の相関は、16 チャンネル（" ++ fmtN c16 2 ++ "）が 1 チャンネル（" ++ fmtN c1 2 ++ "）より 0.3 以上高い", c16 > c1 + 0.3)
  , ("1000 Hz の純音では、1000 Hz をふくむ帯域（" ++ fmtN f0 0 ++ "〜" ++ fmtN f1 0 ++ " Hz）の電極がいちばん強い", f0 <= 1000 && f1 > 1000)
  , ("音の大きさ：4 つの音とも振幅は 1 以下、全体の音量は 0.1 以下", V.all (U.all (\v -> abs v <= 1) . sY) srcs && master <= 0.1) ]
  where
    src0 = srcs V.! 0
    env8 = snd (vocode (sY src0) 3 False)
    db = [ 10 * log10 (bankPower bk (bandLo * 1.1 * (bandHi / bandLo / 1.21) ** (i2d k / 100))) | n <- chans, let bk = bank n, k <- [0 .. 100 :: Int] ]
    lo = foldl' min (1 / 0) db
    hi = foldl' max (-1 / 0) db
    e16 = edges 16
    like ci = specLike (sSpec src0) (spec (fst (vocode (sY src0) ci False)))
    c1 = like 0
    c16 = like 4
    pure1k = U.generate nS (\i -> sin (2 * pi * 1000 * i2d i / fsA))
    top = argMaxV (U.fromList [ ix e (nS `div` 2) | e <- snd (vocode pure1k 3 False) ])
    f0 = at' (edges 8) top 0
    f1 = at' (edges 8) (top + 1) 0

-- ==================================================
-- ここから下は「脳と機械をつなぐ道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（夜明けの実験室：青みがかった黒、ミントとやわらかいマゼンタ、オフホワイトの文字）
type Vec = U.Vector Double                    -- 信号や数の列

type RGB = (Float, Float, Float)

bgC :: RGB
bgC = (11, 17, 28)                            -- 背景（夜明け前の青みがかった黒）

inkC :: RGB
inkC = (240, 236, 226)                        -- 文字（オフホワイト）

mintC :: RGB
mintC = (122, 226, 190)

ambrC :: RGB
ambrC = (246, 200, 110)

okC :: RGB
okC = (122, 226, 150)

badC :: RGB
badC = (255, 116, 116)

dimC :: RGB
dimC = (150, 168, 186)

panelC :: RGB
panelC = (20, 30, 46)

lineC :: RGB
lineC = (52, 72, 96)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- 0〜255 の小数を画素の 1 バイトに
w8 :: Double -> Word8
w8 v = if isNaN v then 0 else fromIntegral (max 0 (min 255 (round v :: Int)))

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

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

meanV :: U.Vector Double -> Double
meanV v = if U.null v then 0 else U.sum v / i2d (U.length v)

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

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

lastOr :: a -> [a] -> a
lastOr d xs = if null xs then d else last xs

-- リストの要素を全部、今すぐ計算する
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs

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

sq :: Double -> Double
sq v = v * v

sum' :: [Double] -> Double                    -- 前から順に足す
sum' = foldl' (+) 0

maxV, minV :: Vec -> Double                   -- 最大と最小（空なら ∓∞）
maxV = U.foldl' max (-1 / 0)
minV = U.foldl' min (1 / 0)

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

whiteNoise :: Int -> Int -> U.Vector Double   -- 平均 0・分散 1 の白色雑音（n 点、種 seed）
whiteNoise n seed = U.generate n (gaussAt (seedOf seed))

-- ---- 統計の小さな道具
rmsOf :: Vec -> Double
rmsOf a = if U.null a then 0 else sqrt (U.foldl' (\s v -> s + v * v) 0 a / i2d (U.length a))

corrOf :: Vec -> Vec -> Double                -- 相関係数（−1〜1）
corrOf a b = if saa > 0 && sbb > 0 then sab / sqrt (saa * sbb) else 0
  where
    x = U.map (subtract (meanV a)) a
    y = U.map (subtract (meanV b)) b
    sab = vecDot x y
    saa = vecDot x x
    sbb = vecDot y y

vecDot :: Vec -> Vec -> Double
vecDot a b = U.foldl' (+) 0 (U.zipWith (*) a b)

-- ---- ディジタルフィルタ（2 次の IIR = バイカッド。係数は RBJ の「クックブック」の形）。標本化周波数 fsHz = 250 Hz
-- 係数 5 つと、1 つ前・2 つ前の入力と出力
data Bq = Bq { cb0, cb1, cb2, ca1, ca2, hx1, hx2, hy1, hy2 :: !Double }

data Kind = BP | HP | LP                      -- 帯域通過（f0 で利得 1）、高域通過、低域通過

bqMakeAt :: Double -> Kind -> Double -> Double -> Bq   -- 標本化周波数 fs [Hz] を決めて作る
bqMakeAt fs kind f0 q = Bq (n0 / d0) (n1 / d0) (n2 / d0) ((-2 * c) / d0) ((1 - al) / d0) 0 0 0 0
  where
    w0 = (2 * pi * f0) / fs
    c = cos w0
    al = sin w0 / (2 * q)
    d0 = 1 + al
    (n0, n1, n2) = case kind of
      BP -> (al, 0, negate al)
      HP -> ((1 + c) / 2, negate (1 + c), (1 + c) / 2)
      LP -> ((1 - c) / 2, 1 - c, (1 - c) / 2)

data Mem = Mem !Int !Double !Double !Double !Double

-- 列を通す：y[n] = b0·x[n] + b1·x[n−1] + b2·x[n−2] − a1·y[n−1] − a2·y[n−2]。出力と、続きから始められる新しい状態を返す
bqRun :: Bq -> Vec -> (Vec, Bq)
bqRun f x = (y, f { hx1 = back x 0 (hx1 f) (hx2 f), hx2 = back x 1 (hx1 f) (hx2 f), hy1 = back y 0 (hy1 f) (hy2 f), hy2 = back y 1 (hy1 f) (hy2 f) })
  where
    n = U.length x
    y = U.unfoldrExactN n step (Mem 0 (hx1 f) (hx2 f) (hy1 f) (hy2 f))
    step (Mem i p1 p2 q1 q2) =
      let v = U.unsafeIndex x i
          o = cb0 f * v + cb1 f * p1 + cb2 f * p2 - ca1 f * q1 - ca2 f * q2
      in (o, Mem (i + 1) v p1 o q1)
    -- 新しい列の、うしろから k 番目（足りなければ前の記憶）
    back v k o1 o2 | n - 1 - k >= 0 = U.unsafeIndex v (n - 1 - k)
                   | k - n == 0 = o1
                   | otherwise = o2

bqGainAt :: Double -> Bq -> Double -> Double  -- 標本化周波数 fs のとき、周波数 freq [Hz] での利得 |H|
bqGainAt fs f freq = hypot nr ni / hypot dr di
  where
    w = (2 * pi * freq) / fs
    nr = cb0 f + cb1 f * cos w + cb2 f * cos (2 * w)
    ni = negate (cb1 f * sin w + cb2 f * sin (2 * w))
    dr = 1 + ca1 f * cos w + ca2 f * cos (2 * w)
    di = negate (ca1 f * sin w + ca2 f * sin (2 * w))

-- ---- 高速フーリエ変換（基数 2。長さは 2 のべき）。X[k] = Σ x[n]·exp(−2πi·kn/N)
fft :: U.Vector Double -> U.Vector Double -> (U.Vector Double, U.Vector Double)
fft re0 im0 = runST $ do
  re <- U.thaw re0
  im <- U.thaw im0
  let n = U.length re0
      -- ビットを逆順にした番号へ並べかえる
      reorder !i !j = when (i < n) $ do
        let next bit k = if k .&. bit /= 0 then next (bit `shiftR` 1) (k `xor` bit) else k `xor` bit
            j' = next (n `shiftR` 1) j
        when (i < j') (M.unsafeSwap re i j' >> M.unsafeSwap im i j')
        reorder (i + 1) j'
      -- 長さ len の変換を、半分の長さの変換 2 つから作る
      stage len = when (len <= n) $ do
        let ang = (-2 * pi) / i2d len
        blocks len (len `shiftR` 1) (cos ang) (sin ang) 0
        stage (len * 2)
      blocks !len !half !wr !wi !i = when (i < n) $ do
        fly half wr wi i 0 1 0
        blocks len half wr wi (i + len)
      fly !half !wr !wi !i !k !cr !ci = when (k < half) $ do
        ur <- M.unsafeRead re (i + k)
        ui <- M.unsafeRead im (i + k)
        pr <- M.unsafeRead re (i + k + half)
        qi <- M.unsafeRead im (i + k + half)
        let vr = pr * cr - qi * ci
            vi = pr * ci + qi * cr
        M.unsafeWrite re (i + k) (ur + vr)
        M.unsafeWrite im (i + k) (ui + vi)
        M.unsafeWrite re (i + k + half) (ur - vr)
        M.unsafeWrite im (i + k + half) (ui - vi)
        fly half wr wi i (k + 1) (cr * wr - ci * wi) (cr * wi + ci * wr)
  reorder 1 0
  stage 2
  (,) <$> U.unsafeFreeze re <*> U.unsafeFreeze im

hannWin :: Int -> U.Vector Double
hannWin n = U.generate n (\i -> 0.5 - 0.5 * cos ((2 * pi * i2d i) / i2d n))

-- ---- 小さな線形代数（行列は「行の列」のリスト）
-- Σ s·v（長さ n の列を、何倍かして足す）
sumScaled :: Int -> [(Double, Vec)] -> Vec
sumScaled n = foldl' (\acc (s, v) -> U.zipWith (\p q -> p + s * q) acc v) (U.replicate n 0)

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

graph :: Float -> Float -> Float -> Float -> Double -> Double -> Double -> Double -> G
graph = G

unitPos :: Double -> Double -> Double -> Float
unitPos v a b = d2f (clampv ((v - a) / (b - a)) (-0.02) 1.02)

gX, gY :: G -> Double -> Float
gX g v = gx g + unitPos v (gx0 g) (gx1 g) * gw g
gY g v = gy g + gh g - unitPos v (gy0 g) (gy1 g) * gh g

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
asciiText = concatMap (\c -> case c of { '∞' -> "inf"; '−' -> "-"; 'µ' -> "u"; '°' -> " deg"; _ -> [c] })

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

-- 左上の見出しと操作の説明（幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [say t 30 36 20 (col inkC), notes 30 60 18 dimC (wrapText (envW env - 60) s)]

-- 3 つの空白で区切った項目ごとに折り返す（項目の途中では切らない）
wrapText :: Float -> String -> [String]
wrapText w = go "" . items
  where
    items s = case s of
      "" -> []
      _ -> let (a, rest) = cut s in a : items rest
    cut s = case s of
      (' ' : ' ' : ' ' : rest) -> ("", dropWhile (== ' ') rest)
      (c : rest) -> let (a, r) = cut rest in (c : a, r)
      [] -> ("", "")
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

panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Pictures [Color (col panelC) (rectTL x y w h), Color (col lineC) (frameTL 1 x y w h)]

-- w × h の画素の絵（1 行目が上）を、左上 (x, y)・大きさ bw × bh に置く（view の中の上下の反転を元にもどす）
imageTL :: Float -> Float -> Float -> Float -> Int -> Int -> Picture -> Picture
imageTL x y bw bh w h pic = Translate (x + bw / 2) (y + bh / 2) (Scale (bw / i2f w) (negate bh / i2f h) pic)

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
