-- ============================================
-- 14 信号を音で聞く ─ 合成した心電図・筋電図・脳波（模型、8 秒）を、3 つのやり方で音にする。
-- ① そのまま：1 秒を 1 秒で鳴らす。筋電図（20〜450 Hz）はザーッと聞こえるが、心電図や脳波は周波数が低すぎてほとんど聞こえない。
-- ② 速度を上げる：k 倍の速さで鳴らすと、周波数も k 倍になる（10 Hz のアルファ波 × 40 = 400 Hz）。
-- ③ 音の高さに変える：値が大きいほど高い音（220〜880 Hz）にする。速さはそのまま
-- 🔊 音が出ます。音量は小さめ（master）。音は短い正弦波のつながりで近い音にしたもの
-- クリック / スペース 鳴らす・止める　1〜3 信号　← → 聞き方　↑↓ 速度 k　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Control.Monad.ST (runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.Fixed (mod')
import Data.List (foldl', sortBy)
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Int (Int32)
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

sr14, dur14 :: Double
sr14 = 16000                                  -- ★ 音のサンプリング周波数（Hz）
dur14 = 8                                     -- ★ 信号の長さ（秒）

speeds14 :: [Double]                          -- ★ えらべる速度
speeds14 = [5, 10, 20, 40, 80]

pitch14 :: (Double, Double)                   -- ★ ③ の音の高さの範囲（Hz）
pitch14 = (220, 880)

master :: Double                              -- ★ 全体の音量（0.1 以下にしておく）
master = 0.06

names14, ways14 :: [String]
names14 = ["ECG (fs = 1000 Hz, mV)", "EMG (fs = 1000 Hz, mV)", "EEG (fs = 250 Hz, uV)"]
ways14 = ["1. as it is (x 1)", "2. speed it up", "3. value to pitch"]

data World = World
  { wSrc, wWay, wSi :: !Int, wOn :: !Bool
  , wX, wAud :: !(U.Vector Double), wPts :: [(Float, Float)], wPeak, wFrac :: !Double   -- 信号、音、スペクトルの点、いちばん強い周波数、20 Hz より上の割合
  , wClock, wNext :: !Double }                -- 鳴らし始めてからの秒数、次に音を出す時刻

world0 :: World
world0 = rebuild14 (World 0 0 2 False U.empty U.empty [] 0 0 0 0)

main :: IO ()
main = runSketch (sketch "96-14 Listen to signals" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure world0
  , skStep  = step
  , skDraw  = draw
  , skEvent = event }

fsAt :: Int -> Double
fsAt k = if k == 2 then 250 else 1000

synth14 :: Int -> U.Vector Double             -- k 番目の信号（模型）
synth14 k = case k of
  0 -> ecgWave n fs (beatTimes dur14 70 0.05 14)
  1 -> U.imap (\i e -> let ph = ((i2d i / fs) `mod'` 2) / 2 in 0.5 * (0.05 + 0.95 * clampv (min (ph - 0.1) (0.6 - ph) / 0.1) 0 1) * e) (emgNoise n fs 141)   -- 2 秒ごとに力を入れる
  _ -> U.map (15 *) (eegNoise n fs 142 0.8)
  where fs = fsAt k
        n = floorI (fs * dur14)

-- 位置 p（小数）の値。あいだは直線でつなぐ
between :: U.Vector Double -> Double -> Double
between x p0 = (1 - u) * U.unsafeIndex x j + u * U.unsafeIndex x (j + 1)
  where p = min (i2d (U.length x) - 1.000001) p0
        j = truncate p
        u = p - i2d j

-- k 倍の速さで鳴らす音（−0.9〜0.9）
speedUp :: U.Vector Double -> Double -> Double -> U.Vector Double
speedUp x fs k = U.generate m (\i -> 0.9 * (between x (i2d i * k * fs / sr14) - mean) / pk)
  where m = max 1 (floorI (i2d (U.length x) / fs / k * sr14))
        mean = meanV x
        pk = U.foldl' (\a v -> max a (abs (v - mean))) 1e-12 x

-- 値 → 音の高さ（いちばん小さい値 = 220 Hz、いちばん大きい値 = 880 Hz、あいだは音程で等間隔）。位相を足していく
pitchMap :: U.Vector Double -> Double -> U.Vector Double
pitchMap x fs = U.map (\ph -> 0.5 * sin ph) (U.postscanl' (+) 0 (U.generate m (\i -> 2 * pi * pitchOf (between x (i2d i * fs / sr14)) / sr14)))
  where m = floorI (i2d (U.length x) / fs * sr14)
        pitchOf = pitchFor (rangeV x)

pitchFor :: (Double, Double) -> Double -> Double
pitchFor (lo, hi) v = fst pitch14 * 2 ** (logBase 2 (snd pitch14 / fst pitch14) * (v - lo) / max (hi - lo) 1e-12)

makeAudio14 :: Int -> Int -> Double -> U.Vector Double -> U.Vector Double   -- 信号 src の値 x を、聞き方 way で音に
makeAudio14 src way k x = if way == 2 then pitchMap x (fsAt src) else speedUp x (fsAt src) (if way == 1 then k else 1)

data Psd = Psd !(U.Vector Double) !Double     -- スペクトルと、1 目もりの周波数（Hz）

audioPsd :: U.Vector Double -> Psd            -- 音のスペクトル（長さを 2 のべきにそろえて FFT）
audioPsd a = Psd (periodogram a 0 n sr14 U.empty) (sr14 / i2d n)
  where n = until (>= U.length a) (* 2) 1

fracAbove :: Double -> Psd -> Double          -- f0 より上にあるパワーの割合
fracAbove f0 (Psd p df) = if t > 0 then U.sum (U.ifilter (\k _ -> k >= 1 && i2d k * df >= f0) p) / t else 0
  where t = U.sum (U.drop 1 p)

peakFreq :: Psd -> Double
peakFreq (Psd p df) = i2d (argMaxV p) * df

specG :: G
specG = logX (graph 70 480 640 220 5 8000 (-70) 3)

speedOf :: World -> Double                    -- もとの信号の何倍の速さか
speedOf w = if wWay w == 1 then at' speeds14 (wSi w) 20 else 1

rebuild14 :: World -> World
rebuild14 w = w { wX = x, wAud = aud, wPts = forceList (filter ((>= gx specG) . fst) (specPoints specG p df)), wPeak = peakFreq ps, wFrac = fracAbove 20 ps, wClock = 0, wNext = 0 }
  where x = synth14 (wSrc w)
        aud = makeAudio14 (wSrc w) (wWay w) (at' speeds14 (wSi w) 20) x
        ps@(Psd p df) = audioPsd aud

-- ---------- 音を出す：Art.Sound は短い正弦波しか鳴らせないので、chunk 秒ごとに「今の音に近い正弦波」を選んで鳴らす
chunk :: World -> Double
chunk w = if wWay w == 2 then 0.1 else 0.2

step :: Env -> Float -> World -> IO World
step _ dt w
  | not (wOn w) = pure w
  | wClock w >= wNext w = do
      forM_ (tonesAt w (wClock w)) $ \(f, v) -> playTone (d2f f) (d2f v) (d2f (chunk w * 1.3)) Sine
      pure w { wClock = t, wNext = wNext w + chunk w }
  | otherwise = pure w { wClock = t }
  where t = wClock w + realToFrac dt

-- 時刻 t に鳴らす音：[(周波数, 音量)]。
-- ③ は chunk 秒の中で平均からいちばんはなれた値（R 波のような細い山を飛ばさないため）の高さを 1 つ。
-- ①② は 0.128 秒ぶんを FFT して強い山を 3 つまで選び、聞こえる帯（23 Hz より上）のパワーを 3 つに分ける。小さすぎれば鳴らさない
tonesAt :: World -> Double -> [(Double, Double)]
tonesAt w t
  | wWay w == 2 = [(tidy (pitchFor (rangeV x) far), loud (0.5 * master))]
  | total < 0.005 = []
  | null split = [ (tidy f, loud total) | (_, f) <- take 1 strong ]
  | otherwise = split
  where
    x = wX w
    fs = fsAt (wSrc w)
    mean = meanV x
    here = U.generate (floorI (chunk w * fs)) (\i -> ix x ((floorI (t * fs) + i) `mod` max 1 (U.length x)))
    far = U.foldl' (\a v -> if abs (v - mean) > abs (a - mean) then v else a) mean here
    n = 2048
    m = U.length (wAud w)
    i0 = floorI (t * sr14)
    part = U.generate n (\i -> ix (wAud w) ((i0 + i) `mod` max 1 m))
    p = periodogram part 0 n sr14 (hannWin n)
    df = sr14 / i2d n
    strong = take 3 (sortBy (\a b -> compare b a) [ (ix p k, i2d k * df) | k <- [3 .. n `div` 2 - 1], k == 3 || ix p k >= ix p (k - 1), ix p k > ix p (k + 1) ])
    total = master * sqrt (2 * df * U.sum (U.drop 3 p))                  -- 同じパワーの正弦波 1 つの振幅
    split = [ (tidy f, v) | (pw, f) <- strong, let v = loud (total * sqrt (pw / max 1e-30 (sum (map fst strong)))), v >= 0.01 ]
    loud a = min 0.1 (i2d (jsRound (100 * a)) / 100)                     -- Art.Sound の音量は 0.01 きざみ
    tidy f = 440 * 2 ** (i2d (jsRound (24 * logBase 2 (f / 440))) / 24)   -- 高さを 1/4 音にそろえる（音のファイルを使い回すため）

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Listen to signals: as they are / sped up / value to pitch"
      ("click / Space: play, stop    1-3: signal    <- ->: way of listening    Up/Down: speed k = " ++ kTxt ++ " (for way 2)    S: save    sound is quiet (master = " ++ showNum master ++ ")")
  , plotAxes gA "time (s)" ("signal (model): " ++ at' names14 (wSrc w) "") [0, 2, 4, 6, 8] [roundPrec 2 lo, 0, roundPrec 2 hi]
  , drawTrace gA (wX w) greenC 1.3 0 (U.length (wX w)) fs 0
  , if wOn w then vLine gA (col amberC) 2 ((wClock w * speedOf w) `mod'` dur14) else Blank
  , Pictures [ way (i2f k) s (k == wWay w) (if k == 1 then " (x " ++ kTxt ++ ")" else "") | (k, s) <- zip [0 ..] ways14 ]
  , note (if wOn w then "playing (repeats every " ++ fmtN (i2d (U.length (wAud w)) / sr14) 2 ++ " s)" else "click or Space to play") 840 405 (if wOn w then greenC else amberC)
  -- 下：音のスペクトル
  , plotAxes specG "sound frequency (Hz)" "spectrum of the sound (highest = 0 dB)" [10, 20, 100, 1000, 8000] [-60, -40, -20, 0]
  , Color (colA 36 roseC) (rectTL (gx specG) (gy specG) (gX specG 20 - gx specG) (gh specG))
  , note "below 20 Hz: almost inaudible" (gx specG + 6) (gy specG + gh specG - 10) roseC
  , Color (col greenC) (polyline 1.4 (wPts w))
  , noteS 15 ("way " ++ at' ways14 (wWay w) "") tx 500 inkC
  , notes tx 526 20 dimC (if wWay w == 2
      then [ "larger value = higher tone: " ++ showNum (fst pitch14) ++ " Hz (min) to", showNum (snd pitch14) ++ " Hz (max). You hear the shape of the", "waveform as a melody going up and down." ]
      else [ "sound frequency = original x " ++ showNum (speedOf w) ++ ".", "8 s of signal are played in " ++ fmtN (dur14 / speedOf w) 2 ++ " s."
           , if wWay w == 0 then "Low components cannot be heard." else "A 10 Hz rhythm becomes a " ++ showNum (10 * speedOf w) ++ " Hz tone." ])
  , noteS 16 ("power above 20 Hz = " ++ fmtN (100 * wFrac w) 1 ++ " %") tx 604 (if wFrac w > 0.5 then greenC else roseC)
  , note ("strongest frequency = " ++ fmtN (wPeak w) 0 ++ " Hz") tx 630 inkC
  , notes tx 660 20 dimC
      [ "Small speakers can hardly play below 100 Hz."
      , "Do not turn up the volume: change the way."
      , "Here the sound is imitated with a few short"
      , "sine tones (every 0.1-0.2 s)." ]
  , drawSelfTest env selfTest ]
  where
    fs = fsAt (wSrc w)
    kTxt = showNum (at' speeds14 (wSi w) 20)
    (lo, hi) = rangeV (wX w)
    pad = 0.1 * (hi - lo)
    gA = graph 70 150 1150 170 0 dur14 (lo - pad) (hi + pad)
    way k s on extra = Pictures
      [ panelBox (70 + k * 250) 380 240 40, note (s ++ extra) (80 + k * 250) 405 (if on then amberC else dimC)
      , if on then Color (col amberC) (frameTL 2 (70 + k * 250) 380 240 40) else Blank ]
    tx = 760

event :: Env -> Event -> World -> IO World
event env ev w
  | Just _ <- clickOf env ev = pure toggle
  | otherwise = case keyOf ev of
      Just (KC ' ') -> pure toggle
      Just (KC c) | c >= '1' && c <= '3' -> new w { wSrc = fromEnum c - fromEnum '1' }
      Just KR -> new w { wWay = (wWay w + 1) `mod` 3 }
      Just KL -> new w { wWay = (wWay w + 2) `mod` 3 }
      Just KU -> new w { wSi = min (length speeds14 - 1) (wSi w + 1) }
      Just KD -> new w { wSi = max 0 (wSi w - 1) }
      Just (KC 's') -> saveSvg "listen_to_signals" env (draw env w) >> pure w
      _ -> pure w
  where toggle = w { wOn = not (wOn w), wClock = 0, wNext = 0 }
        new = pure . rebuild14

-- ---------- やってみよう ----------
-- 1. 3 つの信号を ① そのまま で聞きくらべよう。聞こえるのはどれ？「20 Hz より上にあるパワー」の数字とくらべよう
-- 2. 脳波を ② で 40 倍にすると、アルファ波（10 Hz）は何 Hz の音になる？ 80 倍では？
-- 3. 心電図を ③ で聞こう。R 波はどんな音？ 拍の間隔のゆらぎは聞き取れる？
-- 4. ★ pitch14 を (110, 1760) にすると、聞き分けやすくなる？ 耳は音の高さを「比」で感じる（シリーズ 52）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("5 Hz の正弦波を 40 倍の速さで鳴らすと 200 Hz の音になる（" ++ fmtN f40 1 ++ " Hz、± 4 Hz）", near f40 200 4)
  , ("音の長さ = 8 秒 ÷ k（k = 40 で 0.2 秒 = 3200 点、k = 1 で 128000 点）", U.length a40 == 3200 && U.length (speedUp sn 250 1) == 128000)
  , ("3 つの信号 × 3 つの聞き方：どの音も大きさが 0.45〜0.9 におさまる（1 をこえない）。全体の音量 MASTER ≤ 0.1", length peaks == 9 && all (\p -> p <= 0.9 + 1e-9 && p >= 0.45) peaks && master <= 0.1)
  , ("③ 音の高さ：いちばん小さい値は " ++ showNum pLo ++ " Hz、いちばん大きい値は " ++ showNum pHi ++ " Hz（ゼロ交差で数えて ± 1 %）", near (toneIn 16000 32000) pLo (0.01 * pLo) && near (toneIn 80000 32000) pHi (0.01 * pHi))
  , ("20 Hz より上のパワー：心電図はそのままだと半分以下（" ++ fmtN (100 * fe1) 0 ++ " %）、20 倍にすると 90 % 以上（" ++ fmtN (100 * fe20) 0 ++ " %）。筋電図はそのままで 95 % 以上", fe1 < 0.5 && fe20 > 0.9 && above 1 1 > 0.95)
  , ("脳波はそのままだとほとんど 20 Hz より下（" ++ fmtN (100 * fg) 0 ++ " %）、40 倍で 90 % 以上が聞こえる帯に入る", fg < 0.2 && above 2 40 > 0.9)
  , ("同じ信号・同じ聞き方なら、同じ音（ハッシュが一致）。聞き方を変えると変わる", hashAt 20 == hashAt 20 && hashAt 20 /= hashAt 40) ]
  where
    sn = U.generate 2000 (\i -> sin ((2 * pi * 5 * i2d i) / 250))   -- 5 Hz、fs = 250 Hz、8 秒
    a40 = speedUp sn 250 40
    f40 = peakFreq (audioPsd a40)
    peaks = [ U.foldl' (\m v -> max m (abs v)) 0 (makeAudio14 s way 20 (synth14 s)) | s <- [0 .. 2], way <- [0 .. 2] ]
    (pLo, pHi) = pitch14
    pm = pitchMap (U.generate 2000 (\i -> if i >= 1000 then 1 else 0)) 250   -- 前半 0、後半 1
    toneIn i0 n = let v = U.slice i0 n pm in i2d (U.length (U.filter id (U.zipWith (\a b -> (a < 0) /= (b < 0)) v (U.drop 1 v)))) * sr14 / i2d n / 2
    above s k = fracAbove 20 (audioPsd (speedUp (synth14 s) (fsAt s) k))
    fe1 = above 0 1
    fe20 = above 0 20
    fg = above 2 1
    hashAt k = intHash [makeAudio14 0 1 k (synth14 0)]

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

-- JavaScript の Math.round（.5 は大きいほうへ）
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

log10 :: Double -> Double
log10 v = logBase 10 v

meanV :: U.Vector Double -> Double
meanV v = if U.null v then 0 else U.sum v / i2d (U.length v)

-- 配列の最小と最大
rangeV :: U.Vector Double -> (Double, Double)
rangeV v = (U.foldl' min (1 / 0) v, U.foldl' max (-1 / 0) v)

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

-- ---- 大きさをはかる道具
rmsOf :: U.Vector Double -> Double
rmsOf a = if U.null a then 0 else sqrt (U.foldl' (\s v -> s + v * v) 0 a / i2d (U.length a))

unitRms :: U.Vector Double -> U.Vector Double      -- RMS = 1 にそろえる
unitRms a = let r = rmsOf a in if r > 0 then U.map (/ r) a else a

-- ---- ほかの合成信号（模型）。どれも RMS = 1 にそろえて返すので、使う側で大きさ（mV・µV）を掛ける
emgNoise :: Int -> Double -> Int -> U.Vector Double   -- 筋電図らしい雑音：白色雑音を 20 Hz〜（fs の 0.45 倍か 450 Hz）の帯だけ通す
emgNoise n fs seed = unitRms (bqRun (bqMake LP fs (min 450 (0.45 * fs)) 0.707) (bqRun (bqMake HP fs 20 0.707) (whiteNoise n seed)))

-- 脳波らしい信号：低い周波数ほど大きい雑音 + 10 Hz のアルファ波（alpha = 混ぜる強さ 0〜1）
eegNoise :: Int -> Double -> Int -> Double -> U.Vector Double
eegNoise n fs seed alpha = unitRms (U.zipWith3 (\w hi al -> w + 0.35 * hi + 2 * alpha * al) slow fast rhythm)
  where
    slow = unitRms (bqRun (bqMake HP fs 0.5 0.707) (bqRun (bqMake LP fs 4 0.5) (whiteNoise n seed)))
    fast = unitRms (bqRun (bqMake LP fs 30 0.707) (whiteNoise n (seed + 1)))
    rhythm = unitRms (bqRun (bqMake BP fs 10 8) (whiteNoise n (seed + 2)))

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

-- x[i0 .. i0+n) に窓 win（空なら窓なし）を掛けたパワースペクトル密度（片側、単位² / Hz）。長さ n/2 + 1、k 番目の周波数は k·fs/n
periodogram :: U.Vector Double -> Int -> Int -> Double -> U.Vector Double -> U.Vector Double
periodogram x i0 n fs win = U.generate (half + 1) (\k -> let r = U.unsafeIndex re k; m = U.unsafeIndex im k in (if k == 0 || k == half then 1 else 2) * (r * r + m * m) / (fs * ws))
  where
    half = n `div` 2
    seg = U.generate n (\i -> ix x (i0 + i))
    (xw, ws) = if U.null win then (seg, i2d n) else (U.zipWith (*) seg win, U.foldl' (\s w -> s + w * w) 0 win)
    (re, im) = fft xw (U.replicate n 0)

-- ---- 値を 1e-6 に丸めた整数の列のハッシュ（FNV-1a 32 ビット）。同じ中身なら同じ数
intHash :: [U.Vector Double] -> Word32
intHash = foldl' (U.foldl' byte4) 0x811c9dc5
  where byte4 h v = let q = fromIntegral (fromIntegral (jsRound (v * 1e6)) :: Int32) :: Word32
                    in foldl' (\g k -> (g `xor` ((q `shiftR` (8 * k)) .&. 255)) * 16777619) h [0 .. 3]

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

-- 折れ線。gloss の Line は細いので、太さ w のかわりに少しずつずらして重ねる（線分ごとに四角を作るより軽い）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> Pictures [ Translate dx dy (Line pts) | (dx, dy) <- shifts ]
  _ -> Blank
  where shifts | w <= 1.2 = [(0, 0)]
               | w <= 1.7 = [(0, 0), (0.4, 0.6)]
               | otherwise = [(-0.5, -0.5), (0.5, -0.5), (0.5, 0.5), (-0.5, 0.5)]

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

-- スペクトルの折れ線の点（いちばん大きい山を 0 dB）。画面の同じ列に入る点は、いちばん大きいものだけ
specPoints :: G -> U.Vector Double -> Double -> [(Float, Float)]
specPoints g p df = go (-9) (-999) [ (gX g (i2d k * df), 10 * log10 (max (ix p k / pm) 1e-12)) | k <- [1 .. U.length p - 1] ]
  where
    pm = U.foldl' max 1e-30 (U.drop 1 p)
    go _ _ [] = []
    go lastX best ((x, d) : rest)
      | x - lastX < 1.5 = go lastX (max best d) rest
      | lastX > 0 = (lastX, gY g best) : go x d rest
      | otherwise = go x d rest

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
