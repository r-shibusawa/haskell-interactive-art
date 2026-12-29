-- ============================================
-- 09 声の調子 🔊 ─ 「あ」に似た音を、高さ・ゆれ・速さ・大きさの 4 つの数から合成する。ことばの意味は使わない
-- 起きぐあい（覚醒）と 快・不快 を 4 つの数に植え、合成した 160 の声から逆にあてる実験。どちらのほうが、あてやすい？
-- ↑↓ 覚醒　← → 快・不快　1〜4 見本　B 声のもとの高さ　スペース 鳴らす　Q 音の入・切　A 自動　R 最初から　S 画像を保存
-- （音は最初のクリックか Q から。小さめの音量で。気持ち → 声 の対応は、この教材で決めた模型。だれの声も録音しない）
-- 絵・自己テスト・実験は、計算した波形と数そのもの。鳴らす音は近い音：1 拍ごとに、声の高さと、響きの山に近い倍音の、2 本の正弦波を重ねる
-- ============================================
module Main (main) where

import Art hiding (Path, label)
import qualified Art as A
import Control.Exception (evaluate)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl', nub, sortBy, transpose)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Ord (comparing)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

fs, durS :: Double                            -- 標本化周波数 [Hz]、長さ [秒]
fs = 16000
durS = 1.7

volume :: Double                              -- ★ 音量（0.05 以下にしておく）
volume = 0.04

presets :: [(String, Double, Double)]         -- ★ 見本 (ことば, 快・不快, 覚醒)：元気に・いらいらと・やさしく・しょんぼりと
presets = [("genki ni (lively)", 0.7, 0.75), ("iraira to (irritated)", -0.7, 0.75), ("yasashiku (gentle)", 0.6, -0.6), ("shonbori to (gloomy)", -0.7, -0.6)]

data Cue = Cue { cName :: String, cBase, cAr, cVal, cSd :: !Double, cUnit :: String }

plant :: [Cue]                                -- ★ 植えた模型：名前, ふつう, 覚醒の効き目, 快・不快の効き目, 人によるばらつき, 単位
plant = [Cue "pitch" 0 5 0.6 2.4 "semitones", Cue "swing" 3.4 1.5 0.7 1.2 "semit.", Cue "speed" 4.2 1.4 0.1 0.6 "beats/s", Cue "loudness" 0 5 0 3 "dB"]

tune :: U.Vector Double                       -- 拍ごとの上がり下がり
tune = U.fromList [0.2, 0.9, -0.3, 0.5, -0.8, 0.3, -0.5, 1, 0, -1]

data World = World
  { autoOn :: !Bool, va, ar :: !Double, base, preset :: !Int, tm :: !Double
  , wave :: U.Vector Double, t0 :: !Double                          -- いまの波と、鳴らしはじめた時刻
  , soundOn, everOn :: !Bool, queue :: [(Double, Double, Double, Double)] }    -- 音の入・切、これから鳴らす (時刻, 周波数, 音量, 長さ)

main :: IO ()
main = runSketch (sketch "109-09 Tone of voice" startW)
  { skBack = col night
  , skStart = \_ -> printSelfTest selfTest >> evaluate (rA result) >> pure startW
  , skStep = \env dt w -> playDue env (step env (frameDt dt) w)
  , skDraw = \env w -> view env (duskBg env : draw env w)
  , skEvent = event }

startW :: World
startW = World True 0.7 0.75 1 0 0 (synth (cues 0.7 0.75) 170) 0 False False []

cues :: Double -> Double -> [Double]          -- 気持ちの 2 つの数（快・不快、覚醒）→ 声の 4 つの数
cues v a = [ cBase p + cAr p * a + cVal p * v | p <- plant ]

-- 時刻 t の高さ [Hz]：もとの高さ × 2^(半音/12)。拍ごとの上がり下がり + 細かいふるえ
f0at :: [Double] -> Double -> Double -> Double
f0at c hz t = hz * 2 ** ((at' c 0 0 + 0.5 * at' c 1 0 * m + 0.12 * sin (2 * pi * 5.5 * t)) / 12)
  where k = t * at' c 2 0
        i = floorI k
        m = mixv (tune U.! (i `mod` 10)) (tune U.! ((i + 1) `mod` 10)) (easeT (k - i2d i))

beatsIn :: [Double] -> Int                    -- 拍の数（端数は切り捨て）
beatsIn c = floorI (durS * at' c 2 0)

envAt :: [Double] -> Double -> Double         -- 1 拍ごとの音の山
envAt c t = if t >= i2d (beatsIn c) / sp then 0 else max 0 (sin (pi * fmod1 (t * sp))) ** 0.6
  where sp = at' c 2 1

formant :: Double -> Double                   -- 「あ」に似た響き（のどと口の共鳴）
formant f = pk 1 750 110 + pk 0.6 1200 130 + pk 0.25 2600 200 + 0.03
  where pk a c b = a / (1 + ((f - c) / b) ^ (2 :: Int))

formTable :: U.Vector Double
formTable = U.generate 361 (\i -> formant (i2d i * 10))

synth :: [Double] -> Double -> U.Vector Double     -- 倍音の足し算で、声に似た波を作る
synth c hz = U.unfoldrExactN (jsRound (fs * durS)) one (0, 0 :: Double)
  where
    amp = 10 ** ((at' c 3 0 - 8) / 20)
    one (!i, !ph) =
      let t = i / fs
          f = f0at c hz t
          e = envAt c t
          p0 = ph + f / fs
          p = if p0 > 1 then p0 - 1 else p0
          go !h !s | h * f >= 3500 = s
                   | otherwise = go (h + 1) (s + U.unsafeIndex formTable (min 360 (jsRound (h * f / 10))) / sqrt h * sin (2 * pi * h * p))
      in (if e < 1e-4 then 0 else 0.35 * amp * e * go 1 0, (i + 1, p))

-- 波だけから高さをはかる（自己相関：自分をずらして、いちばんよく重なる周期）
pitchOf :: U.Vector Double -> Int -> Double
pitchOf x i0 = fs / (i2d bl + (if d /= 0 then 0.5 * (a - c) / d else 0))
  where
    n = 700
    r = U.generate 195 (\q -> corr (q + 36))
    corr l = let (s, p2, q2) = foldl' (\(!s0, !u, !v) i -> let { p = x U.! (i0 + i); q = x U.! (i0 + i + l) } in (s0 + p * q, u + p * p, v + q * q)) (0, 0, 0) [0 .. n - 1] in s / sqrt (p2 * q2 + 1e-12)
    (_, bl) = U.ifoldl' (\(b, k) q v -> if v > b + 0.02 then (v, q + 36) else (b, k)) (0, 36) r
    rAt l = fromMaybe 0 (r U.!? (l - 36))
    (a, b', c) = (rAt (bl - 1), rAt bl, rAt (bl + 1))
    d = a - 2 * b' + c

countBeats :: U.Vector Double -> Int          -- 音の山を数える
countBeats x = snd (foldl' (\(up, k) v -> let { on = v > m && not up; u1 = up || v > m } in (if v < m * 0.75 then False else u1, if on then k + 1 else k)) (False, 0 :: Int) e)
  where e = [ sqrt (U.sum (U.map (^ (2 :: Int)) (U.slice i 320 x)) / 320) | i <- [0, 160 .. U.length x - 320] ]
        m = maxOf e * 0.4

-- 合成実験：n の声で重みを学び、別の n の声であてる
data Voice = Voice { vV, vA :: !Double, vX :: [Double] }

data Trial = Trial { tShow :: [((Double, Double), (Double, Double))], rA, rV :: !Double }    -- ((植えた覚醒, あてた覚醒), (植えた快・不快, あてた快・不快))、相関

trial :: Int -> Int -> Trial
trial n s = Trial (zip (zip as ps) (zip vs qs)) (corrOf as ps) (corrOf vs qs)
  where
    (tr, te) = withSeed s ((,) <$> replicateR n mk <*> replicateR n mk)
    mk = do { v <- rndRange (-1) 1; a <- rndRange (-1) 1; zs <- replicateR 4 randn; pure (Voice v a (1 : zipWith3 (\c p z -> c + cSd p * z) (cues v a) plant zs)) }
    fitTo f = lsFit (map vX tr) (map f tr)
    guess w e = sumOf (zipWith (*) w (vX e))
    (as, vs) = (map vA te, map vV te)
    (ps, qs) = (map (guess (fitTo vA)) te, map (guess (fitTo vV)) te)

result :: Trial
result = trial 160 21

baseHz :: World -> Double
baseHz w = at' [120, 170, 230] (base w) 170

now :: World -> [Double]
now w = cues (va w) (ar w)

-- 声を作り直して、はじめから鳴らす
make :: Env -> World -> World
make env w = w { wave = synth c hz, t0 = secs env, queue = if soundOn w then concatMap beat [0 .. beatsIn c - 1] else [] }
  where
    (c, hz) = (now w, baseHz w)
    len = 1 / at' c 2 1
    beat k = let { t = (i2d k + 0.5) * len; f = i2d (jsRound (f0at c hz t)); hs = nub (1 : [ max 1 (i2d (jsRound (g / f))) | g <- [750 :: Double] ]); ws = [ formant (h * f) / sqrt h | h <- hs ]; v = volume * 10 ** ((at' c 3 0 - 5) / 20) }
             in [ (secs env + i2d k * len, h * f, max 0.01 (i2d (jsRound (100 * v * (0.3 + q / sumOf ws))) / 100), len) | (h, q) <- zip hs ws ]

usePreset :: Int -> World -> World
usePreset k w = case drop k presets of { ((_, v, a) : _) -> w { preset = k, va = v, ar = a }; _ -> w }

step :: Env -> Double -> World -> World
step env dt w | not (autoOn w) = w
              | tm w + dt > 4 = make env (usePreset ((preset w + 1) `mod` 4) w { tm = 0 })
              | otherwise = w { tm = tm w + dt }

playDue :: Env -> World -> IO World              -- 時刻が来た音を鳴らす
playDue env w = do
  let (due, rest) = span (\(t, _, _, _) -> t <= secs env) (queue w)
  mapM_ (\(_, f, v, d) -> playTone (d2f f) (d2f (min 0.05 v)) (d2f d) Sine) due
  pure w { queue = rest }

draw :: Env -> World -> [Picture]
draw env w =
  [ hudTitle env "Tone of voice: what shows in a voice, and what hardly shows?"
      ("UP DOWN arousal " ++ fmtN (ar w) 1 ++ "   LEFT RIGHT pleasant " ++ fmtN (va w) 1 ++ "   1-4 samples   B base pitch " ++ fmtN hz 0 ++ " Hz   SPACE play   Q sound   A auto   R restart   S save")
  , panelBox x0 y0 wd h
  , Pictures [ Pictures [linePA 130 1 linec [(xp 0, yp f), (xp durS, yp f)], note (fmtN f 0 ++ " Hz") (xp 0 - 8) (yp f + 4) dimc 14 R] | f <- [100, 200, 400] ]
  -- リボン：高さ = 声の高さ、太さ = 大きさ
  , Pictures [ polyA (if on then 200 else 130) (if on then c else linec) [(xp t, y1 - a), (xp t2, y2 - b), (xp t2, y2 + b), (xp t, y1 + a)]
             | i <- [0 .. jsRound (durS / 0.008) - 1], let { t = i2d i * 0.008; t2 = t + 0.008; (y1, a) = band t; (y2, b) = band t2; on = t < el }, envAt cs t >= 0.03 || envAt cs t2 >= 0.03 ]
  , if el < durS then glowAt (xp el) (fst (band el)) 60 cream 0.7 else Blank
  , linePA 255 1 dimc [ (xp (i2d i / fs), y0 + h - 24 + d2f (wave w U.! i) * 40) | i <- [0, 24 .. U.length (wave w) - 1] ], note "wave" (xp 0 - 8) (y0 + h - 18) dimc 14 R
  , lampCritter (x0 + 32) (y0 + h * 0.5) 50 (va w) (ar w) (secs env)
  , note (case [ (i, nm) | (i, (nm, v, a)) <- ixs presets, v == va w, a == ar w ] of { ((i, nm) : _) -> "sample " ++ show (i + 1) ++ ": " ++ nm; _ -> "your own voice setting" }) (x0 + 150) (y0 + 28) cream 17 L
  , note "height of the ribbon = pitch, width = loudness" (x0 + wd - 16) (y0 + 26) dimc 14 R
  -- ---- 左下：4 つの数
  , note "4 numbers:" x0 (yb - 4) cream 14 L, boxR 255 2 coral (x0 + 106) (yb - 15) 11 11, note "by arousal" (x0 + 122) (yb - 4) coral 14 L, boxR 255 2 lilac (x0 + 226) (yb - 15) 11 11, note "by pleasantness" (x0 + 242) (yb - 4) lilac 14 L
  , Pictures [ Pictures
      [ note (cName p) x0 (y + 16) cream 14 L, box linec (mid - half) (y + 9) (2 * half) 3, bar mid y 13 coral (cAr p * ar w * u), bar mid (y + 15) 9 lilac (cVal p * va w * u)
      , noteFit (if k == 0 then fmtN (hz * 2 ** (n / 12)) 0 ++ " Hz" else fmtN n 1 ++ " " ++ cUnit p) (x0 + lw) (y + 17) dimc 14 R 96 ]
      | (k, (p, n)) <- ixs (zip plant cs), let { y = yb + 14 + i2f k * 46; u = realToFrac half / (abs (cAr p) + abs (cVal p)) } ]
  , note "'genki ni' and 'iraira to': nearly the same numbers" x0 (yb + 214) amberc 14 L, if envH env > 780 then note "Base pitch differs by person: 1 voice is too few" x0 (yb + 236) dimc 14 L else Blank
  -- ---- 右下：あてる実験
  , scatter 0 "arousal" (rA result) coral (map fst (tShow result)), scatter 1 "pleasantness" (rV result) lilac (map snd (tShow result))
  , note "learned from 160 synthetic voices, tested on 160 others" (envW env - 40) (yb - 10) dimc 14 R
  , autoBadge env (autoOn w), note (if soundOn w then "sound ON (Q: off)" else if everOn w then "sound off (Q: on)" else "sound off (click or Q: on; start with a low volume)") 330 (envH env - 12) (if soundOn w then amberc else dimc) 14 L, drawSelfTest env ]
  where
    (hz, cs) = (baseHz w, now w)
    (x0, y0, wd, h) = (40, 104, envW env - 80, envH env * 0.4)
    el = secs env - t0 w
    yp f = y0 + h * 0.86 - h * 0.72 * d2f (logBase 2 (f / 80) / logBase 2 (500 / 80))
    xp t = x0 + 130 + d2f (t / durS) * (wd - 160)
    loud = d2f (10 ** (at' cs 3 0 / 20))
    band t = (yp (f0at cs hz t), (6 + 44 * d2f (envAt cs t) * loud) / 2)
    c = moodCol (va w)
    yb = y0 + h + 40
    lw = envW env * 0.33
    half = (lw - 190) / 2
    mid = x0 + 90 + half
    bar m y hh cc v = let l = d2f v in boxR 255 3 cc (min m (m + l)) y (max 1 (abs l)) hh
    bx = x0 + lw + 84
    sz = min (envH env - yb - 100) ((envW env - bx - 90) / 2)
    scatter k nm r cc ps = Pictures (plotAxes g "planted" (nm ++ ": r = " ++ fmtN r 2) [-1, 0, 1] [-1, 0, 1] : seg 1 dimc (gX g (-1)) (gY g (-1)) (gX g 1) (gY g 1) : [ dotA 190 cc (gX g a) (gY g (clampv b (-1.08) 1.08)) 6 | (a, b) <- ps ])
      where g = G (bx + i2f (k :: Int) * (sz + 80)) (yb + 22) sz (sz - 10) (-1.1) 1.1 (-1.1) 1.1

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Ch 'q' -> pure (if soundOn w then w { soundOn = False, queue = [] } else make env w { soundOn = True, everOn = True })
  Ch 's' -> saveSvg "voice_prosody" env (view env (duskBg env : draw env w)) >> pure w
  Ch 'a' -> pure w { autoOn = not (autoOn w) }
  Ch 'r' -> pure (make env startW { soundOn = soundOn w, everOn = everOn w })
  Ch c | c >= '1' && c <= '4' -> go (usePreset (fromEnum c - 49) w)
  ArrL -> go w { va = nudge (va w) (-2) }
  ArrR -> go w { va = nudge (va w) 2 }
  ArrU -> go w { ar = nudge (ar w) 2 }
  ArrD -> go w { ar = nudge (ar w) (-2) }
  Ch 'b' -> go w { base = (base w + 1) `mod` 3 }
  Spc -> go w
  _ | Just _ <- clickOf env ev -> pure (if not (everOn w) then make env w { soundOn = True, everOn = True } else if autoOn w then w else make env w)      -- 最初のクリックで音が入る
  _ -> pure w
  where go u = pure (make env u { autoOn = False })
        nudge v d = clampv (i2d (jsRound (v * 10 + d)) / 10) (-1) 1

-- ---------- やってみよう ----------
-- 1. 1（元気に）と 2（いらいらと）を聞きくらべよう。目をとじても、どちらか分かる？
-- 2. ↑↓ で覚醒だけ、← → で快・不快だけを動かそう。4 つの数は、どちらで大きく動く？
-- 3. B で声のもとの高さをかえよう。「高い声 = 起きぐあいが高い」と決めると、何をまちがえる？
-- 4. ★ plant の「快・不快の効き目」を大きくすると、右の散らばりはどう変わる？　それは本当の人にも言える？

-- ---- 自己テスト（計算した波形だけを調べる。音は出さない）
selfTest :: [(String, Bool)]
selfTest =
  [ ("合成した波の高さを、波だけからはかり直すと 200 Hz（誤差 2 % 以内）", abs (pitchOf x i0 / 200 - 1) < 0.02)
  , ("12 半音上げると、はかった高さは 2 倍（110 → 220 Hz）", abs (pitchOf (synth [12, 0, 4, 0] 110) i0 / 220 - 1) < 0.02)
  , ("音の山を数えると、植えた速さ × 時間（端数は切り捨て）になる", countBeats z == beatsIn c && countBeats x == floorI (durS * 4) && countBeats x >= 5)
  , ("大きさを 6 dB 上げると、波の大きさは 10^(6/20) ≒ 2 倍", near (rmsOf (U.toList (synth [0, 0, 4, 6] 200)) / rmsOf (U.toList x)) (10 ** 0.3) 1e-3 && U.maximum (U.map abs z) < 1)
  , ("覚醒は、快・不快よりずっとよくあたる（別の声でためした相関の差が 0.25 より大きい、種 2 つ）", rA result > rV result + 0.25 && rA r2 > rV r2 + 0.25)
  , ("覚醒の相関は 0.85 より上。快・不快も、でたらめ（0）よりは上", rA result > 0.85 && rV result > 0.1 && length (tShow result) == 160)
  , ("「元気に」と「いらいらと」の声の差は、「元気に」と「やさしく」の差の半分より小さい", d 0 1 < 0.5 * d 0 2 && d 0 1 > 0) ]
  where
    x = synth [0, 0, 4, 0] 200
    i0 = jsRound (fs * 0.09)
    c = cues 0 0.75
    z = synth c 170
    r2 = trial 160 22
    cueOf k = case drop k presets of { ((_, v, a) : _) -> cues v a; _ -> [] }
    d p q = sqrt (sumOf [ ((u - v) / cSd e) ^ (2 :: Int) | (u, v, e) <- zip3 (cueOf p) (cueOf q) plant ])

-- ==================================================
-- ここから下は「感情の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（夕暮れと灯り：すみれ色の空、こはく・さんご・うすい空色）
type RGB = (Float, Float, Float)

night, dusk, cream, amberc, coral, skyc, lilac, okc, badc, dimc, panelc, linec, paperc, plumc :: RGB
night = (30, 24, 54)                          -- 背景の上
dusk = (74, 48, 92)                           -- 背景の下
cream = (250, 241, 228)                       -- 文字
amberc = (255, 192, 96)
coral = (255, 134, 116)
skyc = (150, 204, 242)
lilac = (190, 160, 232)
okc = (150, 224, 180)
badc = (255, 110, 110)
dimc = (196, 184, 210)
panelc = (44, 35, 72)
linec = (100, 86, 130)
paperc = (250, 244, 232)                      -- 紙の札と、その上の文字
plumc = (60, 40, 80)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColor (c1 r) (c1 g) (c1 b) (c1 a)
  where c1 v = if isNaN v then 0 else max 0 (min 1 (v / 255))

mixCol :: RGB -> RGB -> Double -> RGB         -- 2 つの色のあいだ
mixCol (a, b, c) (d, e, f) t = (m a d, m b e, m c f)
  where m p q = p + (q - p) * d2f (clampv t 0 1)

clampv :: Double -> Double -> Double -> Double   -- はさむ（NaN なら a に戻す）
clampv v a b = if isNaN v || v < a then a else if v > b then b else v

sumOf :: [Double] -> Double                   -- 左から順に足す
sumOf = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

d2f :: Double -> Float                        -- 描くときの Float（NaN と ∞ は 0）
d2f v = if isFin v then realToFrac v else 0

i2f :: Int -> Float
i2f = fromIntegral

i2d :: Int -> Double
i2d = fromIntegral

jsRound :: Double -> Int                      -- 四捨五入（.5 は大きいほうへ。Haskell の round は偶数へ丸めるので使わない）
jsRound v = floorI (v + 0.5)

floorI :: Double -> Int
floorI v = if isFin v then floor v else 0

at' :: [a] -> Int -> a -> a                   -- リストの i 番目（なければ d）
at' xs i d = if i < 0 then d else fromMaybe d (listToMaybe (drop i xs))

ixs :: [a] -> [(Int, a)]                      -- 番号をつける
ixs = zip [0 ..]

modifyAt :: Int -> (a -> a) -> [a] -> [a]     -- i 番目だけ変える
modifyAt i f xs = [ if k == i then f x else x | (k, x) <- ixs xs ]

maxOf :: [Double] -> Double                   -- 最大（空なら 0）
maxOf xs = case xs of { [] -> 0; (y : ys) -> foldl' max y ys }

orderBy :: Ord b => (a -> b) -> [a] -> [a]    -- 小さい順（同じ値なら、もとの順）
orderBy f = sortBy (comparing f)

fmtN :: Double -> Int -> String               -- 小数 d 桁で書く（負の数の記号は −）
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "−" else "") ++ digits
  where
    n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer
    s = show n
    padded = replicate (d + 1 - length s) '0' ++ s
    (ip, fp) = splitAt (length padded - d) padded
    digits = if d > 0 then ip ++ "." ++ fp else ip

joinWith :: String -> [String] -> String
joinWith sep xs = case xs of
  [] -> ""
  (x : rest) -> x ++ concatMap (sep ++) rest

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env ps = Translate (negate (envW env) / 2) (envH env / 2) (Scale 1 (-1) (Pictures ps))

-- 押されたキー（文字は小文字にそろえる）
data Btn = Ch Char | ArrL | ArrR | ArrU | ArrD | Spc | NoBtn deriving Eq

keyOf :: Event -> Btn
keyOf ev = case ev of
  EventKey (Char c) Down _ _ -> Ch (if c >= 'A' && c <= 'Z' then toEnum (fromEnum c + 32) else c)
  EventKey (SpecialKey k) Down _ _ -> case k of
    KeyLeft -> ArrL
    KeyRight -> ArrR
    KeyUp -> ArrU
    KeyDown -> ArrD
    KeySpace -> Spc
    _ -> NoBtn
  _ -> NoBtn

clickOf :: Env -> Event -> Maybe (Float, Float)   -- 左ボタンを押した位置（p5.js の mouseX, mouseY）
clickOf env ev = case ev of
  EventKey (MouseButton LeftButton) Down _ (mx, my) -> Just (mx + envW env / 2, envH env / 2 - my)
  _ -> Nothing

dragOf :: Env -> Event -> Maybe (Float, Float)    -- 左ボタンを押した、または押したまま動かした位置
dragOf env ev = case ev of
  EventMotion (mx, my) | envDown env -> Just (mx + envW env / 2, envH env / 2 - my)
  _ -> clickOf env ev

frameDt :: Float -> Double                    -- 1 コマの時間 [秒]（長くても 0.05）
frameDt dt = realToFrac (max 0 (min 0.05 dt))

secs :: Env -> Double                         -- 起動してからの秒数
secs env = realToFrac (envTime env)

-- 夕暮れの空（たてのグラデーション）
duskBg :: Env -> Picture
duskBg env = if envW env == 1280 && envH env == 800 then dusk1280 else sky (envW env) (envH env)

dusk1280 :: Picture                           -- ふつうの大きさのときは 1 回だけ作って使いまわす
dusk1280 = sky 1280 800

sky :: Float -> Float -> Picture
sky w h = Pictures [ box (mixCol night dusk ((i2d i + 0.5) / 64)) 0 (i2f i * h / 64) w (h / 64 + 0.5) | i <- [0 .. 63 :: Int] ]

-- 画面の文字は ASCII だけ
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '−' -> "-"
          '∞' -> "inf"
          _ -> if c >= ' ' && c <= '~' then [c] else "?"

-- 文字の幅（gloss の線の文字の、1 文字ごとの幅の表から。空白から ~ まで）
textW :: String -> Float -> Float
textW s size = i2f (sum [ glyphW U.! (fromEnum c - 32) | c <- asciiText s ]) * size / 100

glyphW :: U.Vector Int
glyphW = U.fromList
  [ 104, 26, 51, 79, 76, 96, 101, 13, 47, 47, 59, 97, 26, 100, 26, 82, 77, 66, 77, 77, 80, 77, 73, 77, 77, 74, 26, 26, 81, 97, 81, 73, 74, 80, 83, 84, 85, 78, 78, 89, 89, 21, 59, 79, 71, 97, 88, 88
  , 85, 88, 82, 80, 71, 89, 81, 100, 72, 79, 73, 46, 78, 46, 90, 104, 83, 66, 70, 68, 70, 68, 38, 70, 71, 28, 36, 62, 19, 123, 70, 71, 70, 70, 49, 62, 39, 71, 60, 80, 56, 66, 61, 41, 23, 41, 91 ]

data Align = L | C | R deriving Eq

-- 文字を書く（y は文字の下の線）。大きさは 14 より小さくしない
note :: String -> Float -> Float -> RGB -> Float -> Align -> Picture
note s x y c sz al = noteFit s x y c sz al 1e9

-- 幅が wMax をこえるときは、横に縮めて書く
noteFit :: String -> Float -> Float -> RGB -> Float -> Align -> Float -> Picture
noteFit s x y c sz0 al wMax =
  let sz = max 14 sz0
      w0 = textW s sz
      k = if w0 > wMax then wMax / w0 else 1
      x' = case al of { L -> x; C -> x - w0 * k / 2; R -> x - w0 * k }
  in Translate x' y (Scale k (-1) (A.label 0 0 sz (col c) (asciiText s)))

-- 幅 w で折り返して書く（行の間隔 lead）
para :: [String] -> Float -> Float -> Float -> RGB -> Float -> Float -> Picture
para ss x y w c sz lead = Pictures [ note ln x (y + i2f i * lead) c sz L | (i, ln) <- ixs (concatMap (wrapText w (max 14 sz)) ss) ]

wrapText :: Float -> Float -> String -> [String]   -- 単語の切れ目で折り返す（空白 2 つは大きな切れ目）
wrapText w size s = go "" (words' s)
  where
    words' str = case break (== ' ') str of
      ("", "") -> []
      (wd, rest) -> let (sp, r) = span (== ' ') rest in (wd, sp) : words' r
    go cur [] = [ cur | not (null cur) ]
    go cur ((wd, sp) : ts)
      | null cur || textW (cur ++ wd) size <= w = go (cur ++ wd ++ sp) ts
      | otherwise = reverse (dropWhile (== ' ') (reverse cur)) : go (wd ++ sp) ts

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures
  [ box amberc 0 18 14 26
  , noteFit t 30 38 cream 22 L (envW env - 60)
  , para [s] 30 62 (envW env - 60) dimc 14 20 ]

boxA :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture     -- 透明度 a、左上が (x, y) の長方形
boxA a c x y w h = Color (colA a c) (rect (x + w / 2) (y + h / 2) w h)

box :: RGB -> Float -> Float -> Float -> Float -> Picture
box = boxA 255

frameBox :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture -- 太さ wt の枠
frameBox wt c x y w h = lineP wt c [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y - (if wt > 1 then wt / 2 else 0))]

cell :: RGB -> RGB -> Float -> Float -> Float -> Float -> Picture       -- 細い枠つきのます
cell edge c x y w h = Pictures [box c x y w h, frameBox 1 edge x y w h]

dot :: RGB -> Float -> Float -> Float -> Picture                        -- 直径 d の円
dot = dotA 255

dotA :: Float -> RGB -> Float -> Float -> Float -> Picture
dotA a c x y d = Translate x y (Color (colA a c) (disc (max 0 d / 2)))

ringAt :: Float -> RGB -> Float -> Float -> Float -> Picture            -- 直径 d、太さ wt の輪
ringAt wt c x y d = Translate x y (Color (col c) (ring (max 0 d / 2) wt))

lineP :: Float -> RGB -> [(Float, Float)] -> Picture                    -- 折れ線（太さ 1 以下は細い線）
lineP = linePA 255

linePA :: Float -> Float -> RGB -> [(Float, Float)] -> Picture
linePA a wt c pts = case pts of
  (_ : _ : _) -> Color (colA a c) (if wt <= 1.2 then Line pts else thickPath wt pts)
  _ -> Blank

seg :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture      -- 線分
seg wt c x1 y1 x2 y2 = lineP wt c [(x1, y1), (x2, y2)]

dashSeg :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture  -- 点線
dashSeg wt c x1 y1 x2 y2 =
  let l = sqrt ((x2 - x1) ^ (2 :: Int) + (y2 - y1) ^ (2 :: Int))
      p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)
  in if not (l > 0) then Blank else Pictures [ lineP wt c [p s, p (min l (s + 7))] | s <- takeWhile (< l) (iterate (+ 12) 0) ]

arrowSeg :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Float -> Picture   -- 矢印（透明度 a、太さ wt、先の大きさ hs）
arrowSeg a wt c x1 y1 x2 y2 hs =
  let l = sqrt ((x2 - x1) ^ (2 :: Int) + (y2 - y1) ^ (2 :: Int))
      (ux, uy) = ((x2 - x1) / l, (y2 - y1) / l)
  in if not (l > 0.5) then Blank else Pictures
       [ linePA a wt c [(x1, y1), (x2 - ux * hs * 0.8, y2 - uy * hs * 0.8)]
       , Color (colA a c) (Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)]) ]

hbar :: Float -> Float -> Float -> Float -> Double -> RGB -> Picture    -- 横の棒（0〜1）
hbar x y w h frac c = Pictures [boxR 255 (h / 2) linec x y w h, boxR 255 (h / 2) c x y (max 2 (w * d2f (clampv frac 0 1))) h]

mixv :: Double -> Double -> Double -> Double
mixv a b t = a + (b - a) * t

easeT :: Double -> Double                     -- なめらかに 0 → 1
easeT u = let t = clampv u 0 1 in t * t * (3 - 2 * t)

fmod1 :: Double -> Double                     -- 小数部分
fmod1 v = v - i2d (floorI v)

argMax :: [Double] -> Int                     -- いちばん大きいものの番号（同点なら小さい番号）
argMax xs = case ixs xs of { [] -> 0; (p : ps) -> fst (foldl' (\(i, a) (j, b) -> if b > a then (j, b) else (i, a)) p ps) }

minOf :: [Double] -> Double                   -- 最小（空なら 0）
minOf xs = case xs of { [] -> 0; (y : ys) -> foldl' min y ys }

polyA :: Float -> RGB -> [(Float, Float)] -> Picture                    -- へこみのない多角形
polyA a c pts = if length pts < 3 then Blank else Color (colA a c) (Polygon pts)

boxR :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture    -- 角の丸い長方形（透明度 a、丸みの半径 r0）
boxR a r0 c x y w h = if w <= 0 || h <= 0 then Blank else polyA a c (roundPts r0 x y w h)

roundPts :: Float -> Float -> Float -> Float -> Float -> [(Float, Float)]
roundPts r0 x y w h = [ (cx + r * cos t, cy + r * sin t) | (cx, cy, q) <- [(x + w - r, y + h - r, 0), (x + r, y + h - r, 1), (x + r, y + r, 2), (x + w - r, y + r, 3)], k <- [0 .. 4 :: Int], let t = (q + i2f k / 4) * pi / 2 ]
  where r = max 0 (minimum [r0, w / 2, h / 2])

panelBox :: Float -> Float -> Float -> Float -> Picture                 -- 枠つきの板
panelBox x y w h = Pictures [polyA 225 panelc ps, Color (col linec) (poly ps)]
  where ps = roundPts 10 x y w h

ellPts :: Float -> Float -> Float -> Float -> [(Float, Float)]          -- だ円（中心、幅、高さ）
ellPts x y w h = [ (x + w / 2 * cos t, y + h / 2 * sin t) | k <- [0 .. n - 1], let t = 2 * pi * i2f k / i2f n ]
  where n = max 10 (min 48 (round (sqrt (max w h) * 3.2))) :: Int

ell :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture
ell a c x y w h = polyA a c (ellPts x y w h)

-- ぼんやり光る円（中心の濃さ a は 0〜1、ふちで 0）。円を重ねて、中心からの距離に比例してうすくする
glowAt :: Float -> Float -> Float -> RGB -> Double -> Picture
glowAt x y r c a0
  | not (r > 0.5) || not (a0 > 0) = Blank
  | otherwise = Translate x y (Pictures [ Color (colA (255 * b) c) (disc q) | (q, b) <- glowRings r a0 ])

glowRings :: Float -> Double -> [(Float, Float)]    -- （半径, 1 枚の濃さ）を外から順に
glowRings r a0 = [ (r * (1 - i2f k / i2f n), 1 - (1 - al (k + 1)) / (1 - al k)) | k <- [0 .. n - 1] ]
  where
    a = min 0.96 (d2f a0)
    n = max 5 (min 22 (ceiling (6 + a * r / 4))) :: Int
    al k = a * i2f k / i2f n * (1 - 0.5 / i2f n)

moodCol :: Double -> RGB                      -- −1（空色）〜 +1（こはく色）。色の意味は、この教材の決めごと
moodCol v = if v >= 0 then mixCol (222, 210, 226) amberc v else mixCol (222, 210, 226) skyc (negate v)

autoBadge :: Env -> Bool -> Picture           -- 左下：自動デモ中かどうか
autoBadge env on = note (if on then "auto demo (A: stop)" else "manual (A: back to auto)") 30 (envH env - 12) (if on then amberc else dimc) 14 L
-- ---- 灯りの生きもの（ちょうちんのような体。顔の表情ではなく、灯りの色・明るさ・体ののびで気分を表す：この教材の決めごと）
lampCritter :: Float -> Float -> Float -> Double -> Double -> Double -> Picture    -- s 大きさ、v 快・不快、a 覚醒（−1〜1）、t 時刻
lampCritter x y s v a t = lampCol x y s a t (moodCol (clampv v (-1) 1))

lampCol :: Float -> Float -> Float -> Double -> Double -> RGB -> Picture           -- 色を決めて描く
lampCol x y s a t c = Pictures
  [ glowAt x yy (s * d2f (1.1 + 0.7 * k)) c (0.25 + 0.35 * k)
  , ell 90 (16, 12, 34) x (y + s * 0.56) (s * (0.8 - 0.2 * hop / s)) (s * 0.12)
  , ell 255 (mixCol c (255, 255, 255) 0.15) x yy w (s * st)
  , lineP lw edge (closed (ellPts x yy (w * 0.5) (s * st * 0.98))), lineP lw edge [(x, yy - s * st * 0.49), (x, yy + s * st * 0.49)]
  , boxR 255 3 (mixCol c night 0.6) (x - s * 0.17) (yy - s * st * 0.55) (s * 0.34) (s * 0.09)
  , boxR 255 3 (mixCol c night 0.6) (x - s * 0.15) (yy + s * st * 0.46) (s * 0.3) (s * 0.08)
  , dot (40, 28, 56) (x - s * 0.14) (yy - s * 0.02) (s * 0.075), dot (40, 28, 56) (x + s * 0.14) (yy - s * 0.02) (s * 0.075) ]
  where
    k = 0.5 + 0.5 * clampv a (-1) 1
    hop = d2f (abs (sin (t * (1.5 + 2 * k))) * 0.16 * k) * s
    st = d2f (1 + 0.12 * (k - 0.5) + 0.03 * sin (t * (1.5 + 3 * k)))
    yy = y - hop
    w = s * 0.86 / st
    lw = max 1 (s * 0.012)
    edge = mixCol c night 0.35
    closed ps = ps ++ take 1 ps
-- ---- 種つきの乱数（mulberry32。同じ種なら毎回同じ列 → 同じ結果をくり返せる）
newtype Rng = Rng Word32

-- 乱数を順に引く計算（p5.js 版で rnd() を呼ぶ順をそのまま書ける）
newtype Rand a = Rand { runRand :: Rng -> (a, Rng) }

instance Functor Rand where
  fmap f (Rand g) = Rand (\s -> case g s of (a, !s') -> (f a, s'))
instance Applicative Rand where
  pure a = Rand (\s -> (a, s))
  Rand f <*> Rand g = Rand (\s -> case f s of (h, !s1) -> case g s1 of (a, !s2) -> (h a, s2))
instance Monad Rand where
  Rand g >>= k = Rand (\s -> case g s of (a, !s1) -> runRand (k a) s1)

rngOf :: Int -> Rng                           -- 種 s の列（0 なら 1）
rngOf s = let w = fromIntegral s :: Word32 in Rng (if w == 0 then 1 else w)

withSeed :: Int -> Rand a -> a                -- 種 s から始めて、結果だけ
withSeed s m = fst (runRand m (rngOf s))

rndOut :: Word32 -> Double                    -- 列の中の位置 a の乱数
rndOut a =
  let t1 = (a `xor` (a `shiftR` 15)) * (a .|. 1)
      t2 = t1 `xor` (t1 + (t1 `xor` (t1 `shiftR` 7)) * (t1 .|. 61))
  in fromIntegral (t2 `xor` (t2 `shiftR` 14)) / 4294967296

rnd :: Rand Double                            -- 0〜1 の一様乱数
rnd = Rand (\(Rng s) -> let { !a = s + 0x6d2b79f5; !v = rndOut a } in (v, Rng a))

rndInt :: Int -> Rand Int                     -- 0〜n−1 の整数
rndInt n = fmap (\u -> min (n - 1) (floorI (u * i2d n))) rnd

randn :: Rand Double                          -- 標準正規分布（ボックス–ミュラー法）
randn = do
  a <- rnd
  b <- rnd
  let !v = sqrt (-2 * log (1 - a)) * cos (2 * pi * b)
  pure v

rndRange :: Double -> Double -> Rand Double
rndRange a b = fmap (\u -> a + (b - a) * u) rnd

replicateR :: Int -> Rand a -> Rand [a]       -- n 回くり返して結果を順に集める
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

-- ---- 統計の小さな道具
varOf :: [Double] -> Double                   -- 分散（n で割る）
varOf a = let m = meanOf a in if null a then 0 else sumOf [ (v - m) * (v - m) | v <- a ] / i2d (length a)

corrOf :: [Double] -> [Double] -> Double      -- 相関係数（−1〜1）
corrOf a b =
  let (ma, mb) = (meanOf a, meanOf b)
      (sab, saa, sbb) = foldl' (\(!p, !q, !r) (u, v) -> let { x = u - ma; y = v - mb } in (p + x * y, q + x * x, r + y * y)) (0, 0, 0) (zip a b)
  in if saa > 0 && sbb > 0 then sab / sqrt (saa * sbb) else 0

intHash :: [[Double]] -> Word32               -- 値を 1e-6 に丸めた整数の列のハッシュ（FNV-1a 32 ビット）。同じ中身なら同じ数
intHash = foldl' (foldl' one) 0x811c9dc5
  where one h v = let q = fromIntegral (jsRound (v * 1e6)) :: Word32
                  in foldl' (\g k -> (g `xor` ((q `shiftR` (8 * k)) .&. 255)) * 16777619) h [0 .. 3]

rmsOf :: [Double] -> Double                   -- 2 乗の平均の平方根
rmsOf a = if null a then 0 else sqrt (sumOf (map (^ (2 :: Int)) a) / i2d (length a))
-- ---- 連立一次方程式（部分ピボットつきの消去法）と最小二乗法
solveLin :: [[Double]] -> [Double] -> [Double]
solveLin a b = go 0 (V.fromList [ U.fromList (r ++ [v]) | (r, v) <- zip a b ])
  where
    n = length b
    go c m
      | c >= n = [ (m V.! i) U.! n / (m V.! i) U.! i | i <- [0 .. n - 1] ]
      | abs (row U.! c) < 1e-12 = replicate n 0
      | otherwise = go (c + 1) (V.imap (\r u -> if r == c then u else let f = u U.! c / row U.! c in U.zipWith (\x y -> x - f * y) u row) m1)
      where p = foldl' (\q r -> if abs ((m V.! r) U.! c) > abs ((m V.! q) U.! c) then r else q) c [c + 1 .. n - 1]
            m1 = m V.// [(c, m V.! p), (p, m V.! c)]
            row = m1 V.! c

lsFit :: [[Double]] -> [Double] -> [Double]   -- X·w ≒ y の w（正規方程式）
lsFit x y = solveLin [ [ sumOf (zipWith (*) a b) | b <- cs ] | a <- cs ] [ sumOf (zipWith (*) a y) | a <- cs ]
  where cs = transpose x
-- ---- グラフの道具：左上 (gx, gy)、幅 gw、高さ gh、x の範囲 gx0〜gx1、y の範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX, gY :: G -> Double -> Float
gX g v = gx g + d2f (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g
gY g v = gy g + gh g - d2f (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture   -- 枠、目盛り、横と縦の名前
plotAxes g xl yl xt yt = Pictures (
  [ boxA 225 panelc (gx g) (gy g) (gw g) (gh g), frameBox 1 linec (gx g) (gy g) (gw g) (gh g) ]
  ++ [ note (tick v) (gX g v) (gy g + gh g + 18) dimc 14 C | v <- xt ]
  ++ [ note (tick v) (gx g - 5) (gY g v + 5) dimc 14 R | v <- yt ]
  ++ [ note xl (gx g + gw g) (gy g + gh g + 38) cream 14 R, noteFit yl (gx g) (gy g - 9) cream 14 L (gw g + 30) ])
  where tick v = headOr' [ s | d <- [0, 1, 2], let s = fmtN v d, abs (v * 10 ^ d - i2d (jsRound (v * 10 ^ d))) < 1e-6 ] (fmtN v 2)
        headOr' xs d = fromMaybe d (listToMaybe xs)

drawCurve :: G -> [(Double, Double)] -> RGB -> Float -> Picture
drawCurve g ps c sw = lineP sw c [ (gX g x, gY g y) | (x, y) <- ps, isFin y ]

legend :: Float -> Float -> [(RGB, String)] -> Picture                 -- 色と名前をたてに並べる
legend x y its = Pictures [ Pictures [seg 3 c x (yy - 5) (x + 18) (yy - 5), note s (x + 26) yy cream 14 L] | (i, (c, s)) <- ixs its, let yy = y + i2f i * 20 ]
-- ---- 自己テストの道具
near :: Double -> Double -> Double -> Bool
near a b tol = isFin a && abs (a - b) <= tol

printSelfTest :: [(String, Bool)] -> IO ()    -- 結果を端末に出す（自動テスト中は、失敗した項目とまとめだけ）
printSelfTest rs = do
  hSetEncoding stdout utf8
  quiet <- lookupEnv "ART_TEST"
  mapM_ (\(nm, ok) -> putStrLn ((if ok then "OK    " else "FAIL  ") ++ nm)) (if quiet == Nothing then rs else filter (not . snd) rs)
  putStrLn (selfTestLine rs)

selfTestLine :: [(String, Bool)] -> String
selfTestLine rs = "Self-test " ++ (if all snd rs then "OK " else "FAIL ") ++ show (length (filter snd rs)) ++ " / " ++ show (length rs)

drawSelfTest :: Env -> Picture                -- 右下に小さく
drawSelfTest env = note (selfTestLine selfTest) (envW env - 24) (envH env - 12) (if all snd selfTest then okc else badc) 14 R
