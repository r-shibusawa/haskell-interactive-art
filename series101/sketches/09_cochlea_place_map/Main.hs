-- ============================================
-- 09 蝸牛は周波数の物差し 🔊 ─ 内耳の「蝸牛」の中には、長さ約 35 mm の基底膜がのびている。
-- 入口（基部）は高い音で、奥（頂部）は低い音でよくゆれる。場所と周波数の対応（ヒトの近似式）：
--   f = 165.4 · (10^(2.1x) − 0.88) Hz　（x = 奥のはしからの距離 ÷ 全長、0〜1）
-- モデル：場所ごとに、その周波数で共振するフィルタ（2 次の帯域通過を 4 段）を置く。ゆれは約 1/数百 のスローモーションで表示。
-- マウスの左右 音の高さ　2 もう 1 つの音　← → もう 1 つの音の高さ　W 自動で上げ下げ　クリック 音を出す　Q 消音
-- （本物の基底膜の応答は、低い音の側へ長くすそを引く非対称な形で、小さい音ほどするどい。ここは対称に近い簡単な模型）
-- ============================================
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Fixed (mod')
import qualified Data.Vector.Unboxed as U
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

fs9, bmLen, q9, master :: Double
fs9 = 96000                                   -- フィルタの標本化周波数 [Hz]（20 kHz まで正しく扱えるように高くする）
bmLen = 35                                    -- 基底膜の長さ [mm]（おおよそ）
q9 = 2.5                                      -- ★ 1 段の鋭さ（4 段つなぐと、全体の Q は約 5.7）
master = 0.05                                 -- ★ 全体の音量（0.1 以下にしておく）

nPl9 :: Int                                   -- ★ 場所の数
nPl9 = 160

greenHz, greenX :: Double -> Double
greenHz x = 165.4 * (10 ** (2.1 * x) - 0.88)  -- 場所 x（0 = 奥、1 = 入口）→ よくゆれる周波数 [Hz]
greenX f = log10 (f / 165.4 + 0.88) / 2.1     -- 周波数 → 場所（上の逆）

data Place = Place { plX :: !Double, plBq :: !BQ }

placeFilter :: Double -> Place
placeFilter x = Place x (bqMake BP (greenHz x) q9 fs9)

placeResp :: Place -> Double -> (Double, Double)   -- 同じフィルタを 4 段：利得は 4 乗、位相は 4 倍
placeResp p f = let (g, a) = bqResp (plBq p) f in (g ** 4, 4 * a)

bank9 :: [Place]
bank9 = [ placeFilter (i2d i / i2d (nPl9 - 1)) | i <- [0 .. nPl9 - 1] ]

-- wPhs = スローモーションの位相、wSound = 音を始めたか、wNote = 前の音からの秒数
data World = World { wToneA, wToneB :: !Double, wTwo, wSweep, wMuted, wSeen, wSound :: !Bool, wPhs, wNote :: !Double }

start09 :: World
start09 = World 1000 4000 False False False False False 0 9

tonesOf :: World -> [(Double, RGB)]
tonesOf w = (wToneA w, goldC) : [ (wToneB w, violC) | wTwo w ]

main :: IO ()
main = runSketch (sketch "101-09 Place map of the cochlea" start09)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure start09
  , skStep  = step
  , skDraw  = draw
  , skEvent = event }

step :: Env -> Float -> World -> IO World
step env dt w = do
  let a | wSweep w = greenHz (0.5 - 0.42 * cos (realToFrac (envTime env) / 4))
        | otherwise = case pointer env (wSeen w) of
            Just (mx, _) -> greenHz (clampv (1 - (mx - 70) / (realToFrac (envW env) - 140)) 0.03 0.97)
            Nothing -> wToneA w
      w1 = w { wToneA = a, wPhs = mod' (wPhs w + 2 * pi * 0.9 * min (realToFrac dt) 0.06) (2000 * pi) }
      due = wSound w && wNote w >= 0.25
  when (due && not (wMuted w)) (mapM_ (playSine . fst) (tonesOf w1))
  pure w1 { wNote = if due then 0 else min 9 (wNote w + realToFrac dt) }

-- 短いサイン波。高さは 1/12 オクターブきざみ、音量は 0.01 きざみ。10 kHz より高い音は再生の標本化周波数（22050 Hz）では正しく出せないので鳴らさない
playSine :: Double -> IO ()
playSine f = when (f <= 10000) (playTone (d2f (440 * 2 ** (i2d (jsRound (12 * logBase 2 (max 40 f / 440))) / 12))) (d2f (i2d (jsRound (100 * vol)) / 100)) 0.35 Sine)
  where vol = min 0.1 (master * (if f > 2000 then 0.25 else 0.5))

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "The cochlea is a ruler of frequency: high tones at the entrance, low tones deep inside"
      ("Mouse left / right: pitch | 2: second tone (" ++ onOff (wTwo w) ++ ") | Left / Right: pitch of the 2nd | W: sweep (" ++ onOff (wSweep w) ++ ") | Click: sound | Q: mute" ++ (if wMuted w then " (muted)" else ""))
  -- 基底膜のゆれ（全部の音のぶんを足す）
  , Color (col (20, 50, 57)) (Polygon [(x0, ym - 72), (x0 + wd, ym - 104), (x0 + wd, ym + 104), (x0, ym + 72)])
  , Color (col lineC) (Pictures [ polyline 1.5 [ (toX (plX p), ym + s * d2f e * 62) | (p, (_, e, _)) <- zip bank9 waves ] | s <- [-1, 1] ])
  , Color (col coralC) (polyline 3 [ (toX (plX p), ym - d2f s * 62) | (p, (s, _, _)) <- zip bank9 waves ])
  , note ("motion of the basilar membrane (stretched out, height exaggerated, about 1/" ++ fmtN (fmin / 0.9) 0 ++ " slow motion" ++ (if wTwo w then "; speeds up to 3 : 1" else "") ++ ")") x0 (ym - 116) inkC
  , note "entrance (base): high tones. narrow and stiff" (x0 + 6) (ym + 122) inkC
  , sayR "wide and soft. deep end (apex): low tones" (x0 + wd) (ym + 122) 14 (col inkC)
  , Pictures [ Color (col c) (lineW 1.5 (toX (greenX f), ym - 100) (toX (greenX f), 640)) | (f, c) <- tones ]
  -- 場所ごとの興奮（どの神経が働くか）
  , Pictures [ Color (col (signColor m)) (rectTL (toX (plX p) - wd / i2f nPl9 / 2) 392 (wd / i2f nPl9 + 1) 20) | (p, (_, _, m)) <- zip bank9 waves ]
  , note "excitation of the nerves at each place -> the brain knows the pitch from \"which place is strong\" (use of phase: sketch 10)" x0 432 dimC
  -- 場所と周波数の対応（たては対数）
  , plotAxes g "distance from the entrance [mm]" "best frequency [Hz] (log scale)" [0, 5 .. 35] []
  , Pictures [ Pictures [hLine g lineC 1 (log10 f), sayR s (gx g - 5) (gY g (log10 f) + 5) 14 (col dimC)] | (f, s) <- [(100, "100"), (1000, "1k"), (10000, "10k")] ]
  , curveXY g tealC 2.5 [ ((1 - x) * bmLen, log10 (greenHz x)) | x <- upTo 0 0.01 1.0001 ]
  , Pictures [ Pictures [ dotAt g c 13 mm (log10 f), note ((if i == 0 then "tone " else "2nd tone ") ++ fmtN f 0 ++ " Hz -> " ++ fmtN mm 1 ++ " mm from the entrance") (gx g + gw g * 0.58) (gy g + 24 + 24 * i2f i) c ]
             | (i, (f, c)) <- zip [0 :: Int ..] tones, let mm = (1 - greenX f) * bmLen ]
  , note ("f = 165.4 (10^(2.1x) - 0.88); above 1 kHz 1 octave = " ++ fmtN (log10 2 / 2.1 * bmLen) 1 ++ " mm. Learning model, not a hearing test") x0 (envH env - 26) dimC
  , if wSound w then Blank else note "click for sound (start quiet)" (envW env - 330) 104 goldC
  , drawSelfTest env selfTest ]
  where
    onOff c = if c then "on" else "off"
    x0 = 70
    wd = envW env - 140
    toX x = x0 + d2f (1 - x) * wd             -- 左が入口（x = 1）、右が奥（x = 0）
    ym = 250
    tones = tonesOf w
    fmin = minimum (map fst tones)            -- スローモーション：いちばん低い音が 1 秒に約 0.9 回ゆれて見える速さ
    waves = [ (sum [ r * cos (wPhs w * sp + a) | (r, a, sp) <- rs ], sum [ r | (r, _, _) <- rs ], maximum [ r | (r, _, _) <- rs ])
            | p <- bank9, let rs = [ (r, a, clampv (f / fmin) 1 3) | (f, _) <- tones, let (r, a) = placeResp p f ] ]
    g = G x0 470 wd (max 110 (envH env - 570)) 0 bmLen (log10 20) (log10 21000)

event :: Env -> Event -> World -> IO World
event env ev w0 = case keyOf ev of
  Just (KC '2') -> pure w { wTwo = not (wTwo w) }
  Just KR -> pure w { wToneB = greenHz (clampv (greenX (wToneB w) - 0.02) 0.05 0.95) }
  Just KL -> pure w { wToneB = greenHz (clampv (greenX (wToneB w) + 0.02) 0.05 0.95) }
  Just (KC 'w') -> pure w { wSweep = not (wSweep w) }
  Just (KC 'q') -> pure w { wMuted = not (wMuted w) }
  _ -> pure (maybe w (const w { wSound = True }) (clickOf env ev))
  where w = w0 { wSeen = wSeen w0 || isMotion ev }

-- ---------- やってみよう ----------
-- 1. マウスを左右に動かそう。低い音と高い音で、ゆれる場所はどう動く？
-- 2. 2 を押して音を 2 つにし、← → で近づけよう。山が 1 つにつながるのはどのくらい近いとき？
-- 3. 100 → 200 Hz と 4000 → 8000 Hz で、場所の動く長さをくらべよう。同じ 1 オクターブでも、低い音ではどうなる？
-- 4. ★ q9 を 6 にすると、近い 2 つの音は見分けやすくなる？ ゆれが落ち着くまでの時間はどうなる？（series103 の人工内耳へつづく）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("奥のはし（x = 0）は 165.4 × 0.12 = 19.8 Hz、入口（x = 1）は約 20.7 kHz", near9 (greenHz 0) 19.848 && near (greenHz 1) 20677.07 0.01)
  , ("周波数は奥から入口へずっと上がり、逆の式で場所にもどる", and [ greenHz (x + 0.01) > greenHz x && near9 (greenX (greenHz x)) x | x <- below 0 0.01 1 ])
  , ("高い音では 1 オクターブがほぼ同じ長さ、低い音では短くなる", near (oct 4000) (log10 2 / 2.1) 0.005 && oct 100 < 0.75 * oct 4000)
  , ("音を入れると、いちばんゆれる場所は式の場所と一致（5 つの音で確認）", and [ abs (i2d i / 199 - greenX f) < 0.006 && e U.! i > 0.9 | f <- [100, 440, 1000, 4000, 12000], let { e = U.generate 200 (\k -> fst (placeResp (placeFilter (i2d k / 199)) f)); i = argMaxV e } ])
  , ("実際に 4 段のフィルタへサイン波を通した大きさが、計算した利得と一致（1000 と 1300 Hz、±1 %）", near (run 1000) (gain 1000) 0.01 && near (run 1300 / gain 1300) 1 0.01)
  , ("1 kHz の場所の鋭さ Q = 中心 ÷ 幅 = " ++ fmtN sharp 1 ++ "（4 段の式 Q / √(2^(1/4) − 1) = " ++ fmtN theory 1 ++ "）", near sharp theory 0.15) ]
  where
    oct f = greenX (2 * f) - greenX f
    p = placeFilter (greenX 1000)
    gain f = fst (placeResp p f)
    run f = maxV (U.map abs (U.drop 3801 (iterate (bqRun (plBq p)) (U.generate 4800 (\n -> sin ((2 * pi * f * i2d n) / fs9))) `nth` 4)))
    nth xs k = at' xs k U.empty
    hi = lastOr 0 [ f | f <- below 1000 0.5 2000, gain f >= sqrt 0.5 ]
    lo = lastOr 0 [ f | f <- takeWhile (> 500) (iterate (subtract 0.5) 1000), gain f >= sqrt 0.5 ]
    sharp = 1000 / (hi - lo)
    theory = q9 / sqrt (2 ** 0.25 - 1)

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

violC :: RGB
violC = (178, 158, 240)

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

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

-- いちばん大きい値の番号（同点なら小さい番号）
argMaxV :: U.Vector Double -> Int
argMaxV v = if U.null v then 0 else U.maxIndexBy (\a b -> if a < b then LT else GT) v

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

lastOr :: a -> [a] -> a
lastOr d xs = if null xs then d else last xs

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

-- ---- 画像の道具：Img = 幅、高さ、明るさの配列。ガウスのぼかしは横 → たての 2 回のたたみこみ
signColor :: Double -> RGB                    -- −1〜+1 → 青緑（−）・暗い色（0）・サンゴ色（+）
signColor v = mixC (d2f (abs t)) (14, 34, 40) (if t >= 0 then (255, 140, 110) else (70, 190, 215))
  where t = clampv v (-1) 1

mixC :: Float -> RGB -> RGB -> RGB            -- 2 つの色のあいだ（t = 0〜1）
mixC t (a, b, c) (d, e, f) = (a + (d - a) * t, b + (e - b) * t, c + (f - c) * t)

-- ---- ディジタルフィルタ（2 次の IIR = バイカッド。係数は RBJ の「クックブック」の形）。標本化周波数 fsOf [Hz]
data BQ = BQ { b0, b1, b2, a1, a2, fsOf :: !Double }
data Kind = LP | BP                           -- 低域通過、帯域通過（f0 で利得 1）

bqMake :: Kind -> Double -> Double -> Double -> BQ
bqMake kind f0 q fs = case kind of
  BP -> BQ (al / a0) (0 / a0) (negate al / a0) ((-2 * c) / a0) ((1 - al) / a0) fs
  LP -> BQ (((1 - c) / 2) / a0) ((1 - c) / a0) (((1 - c) / 2) / a0) ((-2 * c) / a0) ((1 - al) / a0) fs
  where
    w0 = (2 * pi * f0) / fs
    c = cos w0
    al = sin w0 / (2 * q)
    a0 = 1 + al

data Mem = Mem !Int !Double !Double !Double !Double   -- 次の番号と、前の入力 2 つ・前の出力 2 つ

bqRun :: BQ -> U.Vector Double -> U.Vector Double     -- 信号をフィルタに通す（はじめの記憶は 0）
bqRun (BQ c0 c1 c2 d1 d2 _) v = U.unfoldrExactN (U.length v) step (Mem 0 0 0 0 0)
  where step (Mem i x1 x2 y1 y2) = let x = U.unsafeIndex v i
                                       y = c0 * x + c1 * x1 + c2 * x2 - d1 * y1 - d2 * y2
                                   in (y, Mem (i + 1) x x1 y y1)

bqResp :: BQ -> Double -> (Double, Double)    -- 周波数 f [Hz] での (利得, 位相)
bqResp q f = (hypot nr ni / hypot dr di, atan2 ni nr - atan2 di dr)
  where
    w = (2 * pi * f) / fsOf q
    nr = b0 q + b1 q * cos w + b2 q * cos (2 * w)
    ni = negate (b1 q * sin w + b2 q * sin (2 * w))
    dr = 1 + a1 q * cos w + a2 q * cos (2 * w)
    di = negate (a1 q * sin w + a2 q * sin (2 * w))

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

-- 値 v の位置に、枠いっぱいのたて線・横線
vLine, hLine :: G -> RGB -> Float -> Double -> Picture
vLine g c sw v = Color (col c) (lineW sw (gX g v, gy g) (gX g v, gy g + gh g))
hLine g c sw v = Color (col c) (lineW sw (gx g, gY g v) (gx g + gw g, gY g v))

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

-- a から step ずつ足して、b をこえない所まで（足し算をくり返す。p5.js 版の for と同じ値）
upTo :: Double -> Double -> Double -> [Double]
upTo a step b = takeWhile (<= b) (iterate (+ step) a)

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
