-- ============================================
-- 14 リズムを音で返す 🔊 ─ ニューロフィードバックの模型。脳波の α の強さを、その場で音にして本人に返すしくみ。
-- ここでは本物の脳波は測らない：マウスの高さを「リラックスの度合い」の代わりにして、合成の脳波の α の量を変える。
-- 合成の脳波 → 8〜13 Hz の帯域通過フィルタ → 2 乗して約 1 秒でならす → α の強さ（RMS）→ 音の高さ（または大きさ）
-- α が目標の線をこえているあいだ、2 秒ごとに小さなベルが鳴る。ならす時間が長いほど、音は遅れてついてくる
-- クリック 音を始める　マウスの上下 リラックスの度合い　M 高さ／大きさで返す　↑↓ 目標の線　← → ならす時間　Q 音を消す　R 最初から
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl')
import qualified Data.Vector.Unboxed as U
import Data.Int (Int32)
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

thStart, tauStart, bgUv, master, noteEvery :: Double
thStart = 24                                  -- ★ 目標の線 [µV]（α の RMS）
tauStart = 1.0                                -- ★ ならす時間（時定数）[秒]
bgUv = 6                                      -- ★ 背景ノイズ [µV]
master = 0.06                                 -- ★ 全体の音量（0.1 以下にしておく）
noteEvery = 0.25                              -- この秒数ごとに短い音を 1 つ鳴らす（続けて鳴って聞こえる）

nBuf, nHist :: Int
nBuf = 1000                                   -- 波形 4 秒
nHist = 600                                   -- α の強さの記録 30 秒（1 秒に約 20 点）

-- ---- 模型：リラックスの度合い r（0〜1）→ α と β の量
alphaUv, betaUv :: Double -> Double
alphaUv r = 6 + 34 * clampv r 0 1             -- α：6〜40 µV（r が大きいほど強い）
betaUv r = 12 - 7 * clampv r 0 1              -- β：12〜5 µV

data Sig = Sig { sA, sB :: !Rhythm, sP :: !Pink }

sigNew :: Sig
sigNew = Sig (bandRhythm 2) (bandRhythm 3) pinkNew

sigRun :: Double -> Int -> Sig -> R (Vec, Sig)   -- n 点作る（1 点ごとの乱数の順番：α → β → 背景）
sigRun r n s = do
  w <- noises 3 n
  let (a, !a') = rhythmRun (sA s) (w 0)
      (b, !b') = rhythmRun (sB s) (w 1)
      (p, !p') = pinkRun (sP s) (w 2)
  pure (mixV n [(alphaUv r, a), (betaUv r, b), (bgUv, p)], Sig a' b' p')

-- ---- α の強さを推定：帯域通過 → 2 乗 → 1 次のならし（時定数 tau）→ 平方根
-- ならしは指数移動平均：1 点（1/250 秒）ごとに、差の 1/(250·tau) を足す。決まった刻みの離散時間の計算で、微分方程式の積分器は使っていない
data Est = Est { eF :: !Bq, eMs :: !Double }

estNew :: Est
estNew = Est (bqMake BP 10 2) 0

estRun :: Double -> Vec -> Est -> (Vec, Vec, Est)   -- (フィルタを通した波, α の強さ [µV], 続きの状態)
estRun tau x (Est f ms) = (y, U.map sqrt m, Est f' (if U.null m then ms else U.last m))
  where (y, !f') = bqRun f x
        m = U.postscanl' (\s v -> s + (v * v - s) / (fsHz * tau)) ms y

-- ---- α の強さ → 音
toneHz, toneVol :: Double -> Double
toneHz a = 220 * 2 ** (1.5 * clampv ((a - 5) / 35) 0 1)   -- 220 Hz（ラ）から 1 オクターブ半上まで
toneVol a = clampv ((a - 5) / 35) 0 1         -- 0〜1（このあと全体の音量 master がかかる）

data World = World
  { wRng :: !Word32, wSig :: !Sig, wEst :: !Est, wRelax, wTarget, wTau :: !Double, wPitch, wMuted, wMoved, wAudio :: !Bool   -- wAudio = クリックかキーで音を始めたか
  , wEeg, wAlp, wHist :: !Vec, wCnt :: !Int, wAcc, wAbove, wNote, wBell :: !Double }   -- 波形 2 つ、強さの記録、点の数、余り、目標をこえた時間、音とベルを最後に鳴らしてからの秒数

resetAll :: World -> World
resetAll w = w { wRng = seedOf 1400, wSig = sigNew, wEst = estNew, wRelax = 0.3, wTarget = thStart, wTau = tauStart
               , wEeg = U.replicate nBuf 0, wAlp = U.replicate nBuf 0, wHist = U.empty, wCnt = 0, wAbove = 0 }

world0 :: World
world0 = resetAll (World 1 sigNew estNew 0.3 thStart tauStart True False False False U.empty U.empty U.empty 0 0 0 0 10)

main :: IO ()
main = runSketch (sketch "99-14 Neurofeedback tone" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure world0
  , skStep  = \env dt w -> sound (realToFrac dt) (stepAll env dt w)
  , skDraw  = draw
  , skEvent = event }

strength :: World -> Double                   -- 今の α の強さ [µV]
strength w = sqrt (eMs (wEst w))

barY, barH' :: Env -> Float                   -- 「リラックスの度合い」のつまみの上のはしと長さ
barY _ = 140
barH' env = max 100 (envH env - 240)

stepAll :: Env -> Float -> World -> World
stepAll env dt w = w
  { wRng = rng', wSig = sig', wEst = est', wRelax = r, wAcc = acc, wEeg = slide (wEeg w) x, wAlp = slide (wAlp w) y, wCnt = wCnt w + n
  , wHist = if U.null new then wHist w else U.force (U.drop (U.length hist - nHist) hist)
  , wAbove = wAbove w + i2d (U.length (U.filter (>= wTarget w) a)) / fsHz }
  where
    want = clampv (1 - d2d ((snd (mousePos env) - barY env) / barH' env)) 0 1
    d2d = realToFrac :: Float -> Double
    r = if wMoved w then wRelax w + (want - wRelax w) * 0.08 else wRelax w
    (n, acc) = ticksOf fsHz (wAcc w) dt
    ((x, !sig'), rng') = runSeed (wRng w) (sigRun r n (wSig w))
    (y, a, est') = estRun (wTau w) x (wEst w)
    new = U.ifilter (\i _ -> (wCnt w + i + 1) `mod` 12 == 0) a
    hist = wHist w U.++ new

-- 今の音：(周波数 [Hz], 大きさ 0〜1)。高さで返すか、大きさで返すか
toneNow :: World -> (Double, Double)
toneNow w = if wPitch w then (toneHz (strength w), 0.5) else (330, toneVol (strength w))

-- 短い音をくり返して「鳴りつづける音」のかわりにする。高さは 1/4 音きざみ、音量は 0.01 きざみ（音のファイルを使い回すため）
sound :: Double -> World -> IO World
sound dt w0
  | not (wAudio w) = pure w
  | otherwise = do
      let (hz, vol) = toneNow w
          tidy f = 440 * 2 ** (i2d (jsRound (24 * logBase 2 (f / 440))) / 24)
          loud v = i2d (jsRound (100 * min 0.1 (v * master))) / 100
          due = wNote w >= noteEvery
          bell = strength w >= wTarget w && wBell w > 2
      when (due && not (wMuted w) && loud vol > 0) (playTone (d2f (tidy (clampv hz 100 1000))) (d2f (loud vol)) 0.35 Sine)
      when (bell && not (wMuted w)) (playTone 880 (d2f (loud 0.5)) 0.5 Sine)   -- 目標をこえているあいだ、2 秒ごとに小さなベル
      pure w { wNote = if due then 0 else wNote w, wBell = if bell then 0 else wBell w }
  where w = w0 { wNote = min 10 (wNote w0 + dt), wBell = min 10 (wBell w0 + dt) }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "A rhythm returned as sound: alpha strength -> tone (neurofeedback model)"
      "click: start the sound   mouse height: how relaxed   M: answer by pitch / loudness   up/down: target   left/right: smoothing time   Q: mute   R: restart"
  -- 左：「リラックスの度合い」のつまみ（マウスの高さ）
  , Color (col lineC) (rectTL (sx - 4) sy 8 sh), Color (col lavC) (rectTL (sx - 4) knob 8 (sy + sh - knob)), Color (col inkC) (circleAt sx knob 22)
  , note "relaxed" (sx - 26) (sy - 34) dimC, note "(model knob)" (sx - 40) (sy - 16) dimC, note "tense" (sx - 18) (sy + sh + 24) dimC
  -- 中：波形と α の強さ
  , note ("synthetic EEG (4 s): alpha " ++ fmtN (alphaUv (wRelax w)) 0 ++ " uV, beta " ++ fmtN (betaUv (wRelax w)) 0 ++ " uV, background " ++ showNum bgUv ++ " uV") x0 126 inkC
  , baseLine x0 190 tw, traceRow (wEeg w) x0 190 tw uvpp inkC 1.3 0 nBuf
  , note "after the 8-13 Hz band-pass filter (alpha only)" x0 270 inkC
  , baseLine x0 330 tw, traceRow (wAlp w) x0 330 tw uvpp lavC 1.3 0 nBuf
  , scaleBar (x0 + tw - 170) 400 50 uvpp 1 (tw / 4)
  , plotAxes g "time (right end = now, 30 s wide)" ("alpha strength [uV] (RMS, smoothing time " ++ showNum (wTau w) ++ " s)") [] [0, 25, 50]
  , Color (colA 30 orangeC) (rectTL (gx g) (gy g) (gw g) (gY g tgt - gy g)), hLine g (col orangeC) 1.5 tgt
  , sayR ("target " ++ showNum tgt ++ " uV") (gx g + gw g - 6) (gY g tgt - 5) 14 (col orangeC)
  , drawCurve g lavC 2 [ i2d (nHist - U.length (wHist w) + i) | i <- [0 .. U.length (wHist w) - 1] ] (wHist w)
  -- 右：音のようす
  , Color (colA 60 hot) (circleAt cx 280 (2 * rad + 26)), Color (col hot) (circleAt cx 280 (2 * rad)), sayC (fmtN a 0 ++ " uV") (cx + 8) 288 22 (col bgC)
  , noteS 15 ("answer by (M): " ++ (if wPitch w then "pitch" else "loudness")) rx ty inkC
  , note ("tone now: " ++ fmtN hz 0 ++ " Hz, loudness " ++ fmtN vol 2 ++ (if wMuted w then " (muted)" else "")) rx (ty + 26) inkC
  , if wAudio w then note ("sound: on (overall volume " ++ showNum master ++ ")") rx (ty + 52) okC else note "sound: click to start" rx (ty + 52) orangeC
  , note ("time above the target: " ++ fmtN (wAbove w) 1 ++ " s" ++ (if on then "  * above now" else "")) rx (ty + 86) (if on then orangeC else inkC)
  , note "for learning, not medical" rx (ty + 124) orangeC
  , notes rx (ty + 148) 20 dimC ["No real EEG: the mouse height stands", "for \"how relaxed\" (synthetic signal)"]
  , drawSelfTest env selfTest ]
  where
    a = strength w
    on = a >= tgt
    hot = if on then orangeC else lavC
    tgt = wTarget w
    (hz, vol) = toneNow w
    (sx, sy, sh) = (70, barY env, barH' env)
    knob = sy + sh * (1 - d2f (wRelax w))
    x0 = 170
    tw = min 640 (envW env - 560)
    uvpp = 2.6
    g = graph (x0 + 30) 450 (tw - 30) (max 120 (envH env - 560)) 0 (i2d (nHist - 1)) 0 50
    rx = x0 + tw + 70
    cx = rx + 150
    rad = 30 + 2.6 * d2f a
    ty = 450

event :: Env -> Event -> World -> IO World
event _ ev w0 = pure $ case ev of
  EventMotion _ -> w0 { wMoved = True }
  EventKey (MouseButton _) Down _ _ -> w0 { wAudio = True }
  _ -> case keyOf ev of
    Nothing -> w0
    Just k -> let w = w0 { wAudio = True } in case k of
      KC 'm' -> w { wPitch = not (wPitch w) }
      KU -> w { wTarget = min 40 (wTarget w + 2) }
      KD -> w { wTarget = max 8 (wTarget w - 2) }
      KR -> w { wTau = min 4 (wTau w * 2) }
      KL -> w { wTau = max 0.25 (wTau w / 2) }
      KC 'q' -> w { wMuted = not (wMuted w) }
      KC 'r' -> (resetAll w) { wPitch = True, wMuted = False }
      _ -> w

-- ---------- やってみよう ----------
-- 1. マウスをゆっくり上げ下げして、音の高さがどのくらい遅れてついてくるか聞こう。← → でならす時間を変えると？
-- 2. ならす時間を 0.25 秒にすると、マウスを動かさなくても音がふらつく。なぜ？（α の波そのものが、強くなったり弱くなったりしている）
-- 3. M で「大きさで返す」にしよう。高さと大きさ、どちらが変化に気づきやすい？
-- 4. ★ toneHz の 1.5（オクターブ）を 3 にすると？ ★ estNew の Q = 2 を 8 にすると、推定はどう変わる？

-- ---- 自己テスト（音は鳴らさない）
selfTest :: [(String, Bool)]
selfTest =
  [ ("模型：リラックスの度合いが上がると α は増え、β は減る（α " ++ showNum (alphaUv 0) ++ " → " ++ showNum (alphaUv 1) ++ " µV）"
    , and [ alphaUv ((k + 1) / 10) > alphaUv (k / 10) && betaUv ((k + 1) / 10) < betaUv (k / 10) | k <- map i2d [0 .. 9] ] && alphaUv 0 == 6 && alphaUv 1 == 40)
  , ("音の高さは α とともに上がり、いつも 220〜660 Hz。大きさは 0〜1、全体の音量は 0.1 以下"
    , and [ f >= 220 - 1e-9 && f <= 660 && v >= 0 && v <= 1 && toneHz (a + 0.5) >= f | k <- [0 .. 120], let a = i2d k / 2, let f = toneHz a, let v = toneVol a ] && near (toneHz 40) (220 * 2 ** 1.5) 1e-9 && master <= 0.1)
  , ("α の強さの推定が、決めた量の ±20 % 以内（r = 0.9：推定 " ++ fmtN hi 1 ++ " µV、決めた量 " ++ fmtN (alphaUv 0.9) 1 ++ " µV）", abs (hi - alphaUv 0.9) < 0.2 * alphaUv 0.9)
  , ("リラックスの度合いが高いほうが、推定も大きい（r = 0.1：" ++ fmtN lo 1 ++ " µV、r = 0.9：" ++ fmtN hi 1 ++ " µV、2 倍以上）", hi > 2 * lo && lo > 0)
  , ("ならす時間が長いほど、音は遅れる（度合いを 0 → 1 に変えてから 63 % に届くまで：0.5 秒なら " ++ fmtN l1 1 ++ " 秒、4 秒なら " ++ fmtN l2 1 ++ " 秒）", l1 > 0 && l2 > 2 * l1 && l2 < 15)
  , ("同じ種なら同じ信号（1e-6 に丸めたハッシュが一致）、ちがう種ならちがう", mk 2 == mk 2 && mk 2 /= mk 3) ]
  where
    average r = withSeed 3 $ do               -- 40 秒ぶんの推定の平均（はじめの 5 秒は捨てる）
      (x, _) <- sigRun r 10000 sigNew
      let (_, a, _) = estRun 1 x estNew
      pure (meanV (U.drop 1250 a))
    (hi, lo) = (average 0.9, average 0.1)
    lag tau = withSeed 9 $ do
      (x0, s) <- sigRun 0 5000 sigNew
      let (_, a0, e) = estRun tau x0 estNew
          start = ix a0 4999
      (x1, _) <- sigRun 1 5000 s
      let (_, a1, _) = estRun tau x1 e
      pure (maybe (-1) (\i -> i2d i / fsHz) (U.findIndex (> start + 0.63 * (alphaUv 1 * 0.9 - start)) a1))
    (l1, l2) = (lag 0.5, lag 4)
    mk s = intHash [withSeed s (fmap fst (sigRun 0.5 300 sigNew))]

-- ==================================================
-- ここから下は「脳をはかる道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（夜の記録室：藍色の部屋、ラベンダーの波形、オレンジの合図）
type Vec = U.Vector Double                    -- 信号や数の列

type RGB = (Float, Float, Float)

bgC :: RGB
bgC = (20, 22, 43)                            -- 背景（夜の藍色）

inkC :: RGB
inkC = (236, 232, 224)                        -- 文字（オフホワイト）

lavC :: RGB
lavC = (178, 160, 255)

orangeC :: RGB
orangeC = (255, 160, 88)

okC :: RGB
okC = (112, 214, 152)

badC :: RGB
badC = (255, 112, 112)

dimC :: RGB
dimC = (156, 159, 194)

panelC :: RGB
panelC = (30, 33, 62)

lineC :: RGB
lineC = (70, 74, 116)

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

meanV :: U.Vector Double -> Double
meanV v = if U.null v then 0 else U.sum v / i2d (U.length v)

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

-- 古い点を捨てて、新しい点を右につなぐ（長さはそのまま）
slide :: Vec -> Vec -> Vec
slide buf new = U.drop (U.length new) buf U.++ new

-- 時間 dt [秒] ぶんで進める点の数と、余り（1 秒に rate 点）
ticksOf :: Double -> Double -> Float -> (Int, Double)
ticksOf rate acc dt = let a = acc + rate * min 0.1 (realToFrac dt); n = max 0 (floorI a) in (n, a - i2d n)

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

runSeed :: Word32 -> R a -> (a, Word32)       -- 状態 s から続けて引き、結果と次の状態
runSeed s m = runR m s

-- 1 点ごとに正規乱数を m 個ずつ引く、を n 点ぶん。結果は「j 番目（0〜m−1）の乱数だけを集めた列」を返す関数
-- （p5.js 版の「1 点ごとに決まった順番で引く」と同じ列になる）
noises :: Int -> Int -> R (Int -> Vec)
noises m n = R (\s -> (\j -> U.generate n (\i -> gaussAt s (m * i + j)), s + 2 * fromIntegral (m * n) * rngStep))

-- ---- 統計の小さな道具
vecDot :: Vec -> Vec -> Double
vecDot a b = U.foldl' (+) 0 (U.zipWith (*) a b)

vecNorm :: Vec -> Double
vecNorm a = sqrt (vecDot a a)

-- ---- ディジタルフィルタ（2 次の IIR = バイカッド。係数は RBJ の「クックブック」の形）。標本化周波数 fsHz = 250 Hz
fsHz :: Double                                -- 脳波計の標本化周波数 [Hz]（1 秒に 250 点）
fsHz = 250

-- 係数 5 つと、1 つ前・2 つ前の入力と出力
data Bq = Bq { cb0, cb1, cb2, ca1, ca2, hx1, hx2, hy1, hy2 :: !Double }

data Kind = BP | HP                           -- 帯域通過（f0 で利得 1）、高域通過

bqMake :: Kind -> Double -> Double -> Bq
bqMake kind f0 q = Bq (n0 / d0) (n1 / d0) (n2 / d0) ((-2 * c) / d0) ((1 - al) / d0) 0 0 0 0
  where
    w0 = (2 * pi * f0) / fsHz
    c = cos w0
    al = sin w0 / (2 * q)
    d0 = 1 + al
    (n0, n1, n2) = case kind of
      BP -> (al, 0, negate al)
      HP -> ((1 + c) / 2, negate (1 + c), (1 + c) / 2)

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

impulse :: Int -> Vec                         -- 最初だけ 1、あとは 0
impulse n = U.generate n (\i -> if i == 0 then 1 else 0)

-- 白色ノイズ（RMS 1）を通したときの出力の RMS = √(Σ h[n]²)（h はインパルス応答）
bqNoiseGain :: Bq -> Double
bqNoiseGain f = vecNorm (fst (bqRun f (impulse 6000)))

-- ---- 合成の脳波：リズム = 白色ノイズを共振するバイカッド（帯域通過）に通したもの。背景 = 1/f に近いノイズ（本物の記録は使わない。単位は µV）
bandLo, bandHi, bandF0, bandQ :: [Double]
bandLo = [0.5, 4, 8, 13, 30]                  -- 帯域の境目 [Hz]（教科書によって少しちがう）
bandHi = [4, 8, 13, 30, 45]
bandF0 = [2, 6, 10, 20, 38]                   -- 各リズムの中心の周波数
bandQ = [1.5, 4, 6, 4, 6]                     -- ★ 各リズムの鋭さ Q

data Rhythm = Rhythm { rF :: !Bq, rG :: !Double }

rhythmNew :: Double -> Double -> Rhythm
rhythmNew f0 q = let f = bqMake BP f0 q in Rhythm f (1 / bqNoiseGain f)

-- 白色ノイズの列 → RMS がほぼ 1 のリズム（と、続きの状態）
rhythmRun :: Rhythm -> Vec -> (Vec, Rhythm)
rhythmRun (Rhythm f g) w = let (y, !f') = bqRun f w in (U.map (* g) y, Rhythm f' g)

bandRhythm :: Int -> Rhythm                   -- b 番目の帯域のリズム（0〜4 = δ〜γ）
bandRhythm b = at' bandRhythms b (rhythmNew 10 6)

bandRhythms :: [Rhythm]
bandRhythms = zipWith rhythmNew bandF0 bandQ

-- 1/f に近いノイズ（1 次の低域通過 3 つの和）+ 0.5 Hz の高域通過（アンプの時定数のかわり）
data Pink = Pink { ps0, ps1, ps2 :: !Double, pHp :: !Bq }

pinkNew :: Pink
pinkNew = Pink 0 0 0 (bqMake HP 0.5 0.707)

pinkRaw :: Pink -> Vec -> (Vec, Pink)
pinkRaw (Pink s0 s1 s2 hp) w = (y, Pink (lastV s0 a) (lastV s1 b) (lastV s2 c) hp')
  where
    pole k m = U.postscanl' (\s v -> k * s + v * m)
    a = pole 0.99765 0.099046 s0 w
    b = pole 0.963 0.2965164 s1 w
    c = pole 0.57 1.0526913 s2 w
    (y, !hp') = bqRun hp (U.zipWith4 (\p q r v -> p + q + r + v * 0.1848) a b c w)
    lastV d v = if U.null v then d else U.last v

pinkGain :: Double                            -- 出力の RMS がほぼ 1 になる倍率
pinkGain = 1 / vecNorm (fst (pinkRaw pinkNew (impulse 20000)))

pinkRun :: Pink -> Vec -> (Vec, Pink)
pinkRun p w = let (y, !p') = pinkRaw p w in (U.map (* pinkGain) y, p')

-- 何倍かして足し合わせる（列の長さは同じ）
mixV :: Int -> [(Double, Vec)] -> Vec
mixV n = foldl' (\s (k, v) -> U.zipWith (\a b -> a + k * b) s v) (U.replicate n 0)

-- ---- 値を 1e-6 に丸めた整数の列のハッシュ（FNV-1a 32 ビット）。同じ中身なら同じ数
intHash :: [U.Vector Double] -> Word32
intHash = foldl' (U.foldl' byte4) 0x811c9dc5
  where byte4 h v = let q = fromIntegral (fromIntegral (jsRound (v * 1e6)) :: Int32) :: Word32
                    in foldl' (\g k -> (g `xor` ((q `shiftR` (8 * k)) .&. 255)) * 16777619) h [0 .. 3]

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

-- 折れ線：xs の位置に ys。長いときは間引いて 700 点まで
drawCurve :: G -> RGB -> Float -> [Double] -> Vec -> Picture
drawCurve g c sw xs ys = curveXY g c sw [ p | (i, p) <- zip [0 :: Int ..] (zip xs (U.toList ys)), i `mod` stride == 0 ]
  where stride = max 1 (ceilI (i2d (U.length ys) / 700))

-- 脳波計の 1 行：arr[i0 .. i0+n) を、横幅 w に。たては uvPerPx [µV/ピクセル]、上がプラス
traceRow :: Vec -> Float -> Float -> Float -> Double -> RGB -> Float -> Int -> Int -> Picture
traceRow arr x y w uvPerPx c sw i0 n = Color (col c) (polyline sw
  [ (x + i2f i / i2f n * w, y - d2f (clampv (v / uvPerPx) (-400) 400)) | i <- [0, stride .. min n (U.length arr - i0) - 1], let v = ix arr (i0 + i), isFin v ])
  where stride = max 1 (floor (i2f n / w)) :: Int

baseLine :: Float -> Float -> Float -> Picture    -- 波形の 0 の線
baseLine x y w = Color (col lineC) (lineW 1 (x, y) (x + w, y))

-- めもり：たて uv [µV]、横 sec [秒]
scaleBar :: Float -> Float -> Double -> Double -> Double -> Float -> Picture
scaleBar x y uv uvPerPx sec pxPerSec = Pictures
  [ Color (col inkC) (Pictures [lineW 2 (x, y) (x, y - h), lineW 2 (x, y) (x + d2f sec * pxPerSec, y)])
  , note (showNum uv ++ " uV") (x + 6) (y - h / 2 + 5) inkC, note (showNum sec ++ " s") (x + 4) (y + 17) inkC ]
  where h = d2f (uv / uvPerPx)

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

noteS :: Float -> String -> Float -> Float -> RGB -> Picture -- 大きさ sz の文字
noteS sz s x y c = say s x y sz (col c)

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

mousePos :: Env -> (Float, Float)             -- p5.js の mouseX, mouseY
mousePos env = let (mx, my) = envMouse env in (mx + envW env / 2, envH env / 2 - my)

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
