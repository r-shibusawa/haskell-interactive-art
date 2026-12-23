-- ============================================
-- 01 順応 ─ 同じ刺激がつづくと、受容器の応答は弱まっていく。弱まり方は受容器の型でちがう。
-- ゆっくり順応する型：弱まるが 0 にはならない → 「どのくらい強いか」を伝えつづける。
-- 速く順応する型：すぐ 0 にもどる → 「変わった」ことだけを伝える（押したときと、離したときの両方で応える）。
-- モデル：慣れの量 a が刺激 s を時定数 τ で追いかける（da/dt = (s − a) / τ、RK4、dt = 1 ms）。
--   ゆっくり型の応答 = G · max(0, s − K·a)、速い型の応答 = G · |s − a|（1 次の高域通過フィルタの絶対値）
-- 1〜4 刺激の形　↑↓ 刺激の強さ　← → 速い型の τ　スペース 最初から描き直す　S 画面を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import qualified Data.Vector.Unboxed as U
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

dt1, tauSlow, keep1, gain1, dur1 :: Double
dt1 = 0.001                                   -- 刻み [秒]
tauSlow = 0.6                                 -- ★ ゆっくり順応する型の時定数 [秒]
keep1 = 0.6                                   -- ★ 慣れの効き方 K（1 にすると、ゆっくり型も 0 までもどる）
gain1 = 100                                   -- 刺激 1 あたりの応答 [回/秒]
dur1 = 4                                      -- 1 回の長さ [秒]

stimAt :: Int -> Double -> Double -> Double   -- 刺激の強さ s(t)（0.5〜3 秒のあいだ与える）
stimAt shape t amp = case shape of
  0 -> if t > 0.5 && t < 3 then amp else 0
  1 | t < 0.5 -> 0
    | t < 2 -> (amp * (t - 0.5)) / 1.5
    | otherwise -> if t < 3 then amp else 0
  2 -> if t > 0.5 && t < 3 then amp * (0.5 - 0.5 * cos (2 * pi * 4 * (t - 0.5))) else 0
  _ -> if t < 0.5 || t >= 3.5 then 0 else (amp * i2d (floorI (1 + (t - 0.5) / 0.75))) / 4

-- 慣れの量 a を RK4 で n 刻み進める → 刺激 s と慣れ a の列（使う状態は 1 つだけ）
simulate1 :: (Double -> Double) -> Double -> Int -> (U.Vector Double, U.Vector Double)
simulate1 sf tau n = (s, U.postscanl' (\a u -> sA (rk4Step (\y inp -> S2 ((inp - sA y) / tau) 0) (S2 a 0) u dt1)) 0 s)
  where s = U.generate n (\i -> sf ((i2d i + 0.5) * dt1))   -- 1 刻みのあいだ、まん中の時刻の値で一定とみなす

slowRate, fastRate :: (U.Vector Double, U.Vector Double) -> U.Vector Double
slowRate (s, a) = U.zipWith (\v x -> gain1 * max 0 (v - keep1 * x)) s a
fastRate (s, a) = U.zipWith (\v x -> gain1 * abs (v - x)) s a

data World = World { wShape :: !Int, wAmp, wTau, wT :: !Double, wS, wSlow, wFast :: !(U.Vector Double), wSpS, wSpF :: [Double] }

rebuild :: Int -> Double -> Double -> World
rebuild shape amp tau = World shape amp tau 0 (fst rs) slow fast (rateToSpikes slow dt1) (rateToSpikes fast dt1)
  where
    n = jsRound (dur1 / dt1)
    f t = stimAt shape t amp
    rs = simulate1 f tauSlow n
    slow = slowRate rs
    fast = fastRate (simulate1 f tau n)

main :: IO ()
main = runSketch (sketch "101-01 Adaptation" (rebuild 0 1 0.05))
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure (rebuild 0 1 0.05)
  , skStep  = \_ dt w -> pure w { wT = min dur1 (wT w + min (realToFrac dt) 0.06) }
  , skDraw  = draw
  , skEvent = event }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Adaptation: one type keeps telling the strength, the other only the change"
      "1-4: shape of the stimulus    Up / Down: strength    Left / Right: tau of the fast type    Space: draw again from the start    S: save"
  , plotAxes gs "" ("stimulus s: " ++ shapeName) [] [0, 1]
  , curve gs goldC (wS w)
  , plotAxes ga "" "slowly adapting type [spikes/s]" [] [0, 80, 160]
  , curve ga coralC (wSlow w)
  , drawRaster spS x (gy ga + gh ga + 10) wd 24 0 dur1 coralC
  , plotAxes gb "" "fast adapting type [spikes/s]" [0 .. 4] [0, 80, 160]
  , sayR "time [s]" (x - 10) (gy gb + gh gb + 19) 14 (col inkC)
  , curve gb tealC (wFast w)
  , drawRaster spF x (gy gb + gh gb + 36) wd 24 0 dur1 tealC
  , Color (col inkC) (lineW 1 (gX gs t, gy gs) (gX gs t, gy gb + gh gb))
  -- 右：数字
  , note ("now (" ++ fmtN t 2 ++ " s)") rx 130 inkC
  , note ("stimulus " ++ fmtN (ix (wS w) i) 2) rx 156 goldC
  , note ("slow type " ++ fmtN (ix (wSlow w) i) 0 ++ " /s") rx 300 coralC
  , notes rx 324 19 dimC ["time constant " ++ showNum tauSlow ++ " s", "a lasting stimulus leaves", "(1 - K) = " ++ fmtN (1 - keep1) 1 ++ " of the response"]
  , note ("spikes so far: " ++ show (length spS)) rx 392 coralC
  , note ("fast type " ++ fmtN (ix (wFast w) i) 0 ++ " /s") rx 535 tealC
  , notes rx 559 19 dimC ["time constant " ++ fmtN (wTau w * 1000) 0 ++ " ms", "answers only while something", "changes (press, release)"]
  , note ("spikes so far: " ++ show (length spF)) rx 627 tealC
  , note message x (envH env - 50) inkC
  , drawSelfTest env selfTest ]
  where
    t = wT w
    x = 110
    wd = min 820 (envW env - 420)
    n = max 2 (floorI (t / dt1))
    i = min (U.length (wS w) - 1) (floorI (t / dt1))
    gs = G x 110 wd 110 0 dur1 0 1.6
    ga = G x 275 wd 130 0 dur1 0 (gain1 * 1.6)
    gb = G x 510 wd 130 0 dur1 0 (gain1 * 1.6)
    curve g c v = curveXY g c 2.5 [ (i2d k * dt1, ix v k) | k <- [0, 4 .. n - 1] ]
    spS = takeWhile (<= t) (wSpS w)
    spF = takeWhile (<= t) (wSpF w)
    rx = x + wd + 40
    (shapeName, message) = case wShape w of
      0 -> ("step (press and hold)", "you soon stop feeling your clothes: one reason is that the change-telling type goes quiet")
      1 -> ("ramp (press slowly)", "in a slow press, the fast type answers in proportion to the speed of pressing (slope)")
      2 -> ("vibration (4 Hz)", "in a vibration, the fast type answers both when it gets stronger and when it gets weaker")
      _ -> ("stairs (stronger and stronger)", "at each step up the fast type answers once; the slow type tells the height of the step")

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just (KC c) | c >= '1' && c <= '4' -> pure (rebuild (fromEnum c - fromEnum '1') (wAmp w) (wTau w))
  Just KU -> pure (rebuild (wShape w) (min 1.5 (wAmp w + 0.1)) (wTau w))
  Just KD -> pure (rebuild (wShape w) (max 0.2 (wAmp w - 0.1)) (wTau w))
  Just KR -> pure (rebuild (wShape w) (wAmp w) (min 0.4 (wTau w * 1.5)))
  Just KL -> pure (rebuild (wShape w) (wAmp w) (max 0.015 (wTau w / 1.5)))
  Just (KC ' ') -> pure w { wT = 0 }
  Just (KC 's') -> saveSvg "adaptation" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 刺激 1（ステップ）で、2 つの型が最後まで伝えている情報は何？
-- 2. 刺激 2（ランプ）で ↑ を押すと、速い型の応答の高さはどうなる？
-- 3. 刺激 3（振動）では、どちらの型が振動をよく伝えている？
-- 4. ★ keep1 を 1 にすると、ゆっくり型は何を伝えられなくなる？ 0 にすると？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("RK4 の答えが、ステップの厳密な式 exp(−t/τ) と 1e-7 以内で一致", worst < 1e-7)
  , ("押した瞬間は、どちらの型も強く応える（" ++ fmtN (sl U.! 500) 0 ++ " と " ++ fmtN (fa U.! 500) 0 ++ " 回/秒）", sl U.! 500 > 95 && fa U.! 500 > 95)
  , ("ゆっくり型は 2.5 秒押しつづけても残る（" ++ fmtN (sl U.! 2999) 1 ++ " 回/秒、式の値と一致）", near (sl U.! 2999) (gain1 * (1 - keep1 * (1 - exp (-2.5 / tauSlow)))) 1e-4 && sl U.! 2999 > 0.35 * gain1)
  , ("速い型は、押しつづけているあいだに 0 へもどる（" ++ fmtN (fa U.! 2999) 3 ++ " 回/秒）", fa U.! 2999 < 0.01)
  , ("速い型は、離した瞬間にも応える（" ++ fmtN (fa U.! 3000) 0 ++ " 回/秒）。ゆっくり型は離すと 0", fa U.! 3000 > 95 && sl U.! 3000 == 0)
  , ("ランプでは、速い型の応答 = G·τ·傾き（傾き 2 倍で応答も 2 倍）", near f1 (gain1 * 0.05 * 0.5) 0.06 && near (f2 / f1) 2 1e-6)
  , ("刺激の後半（1.5〜3 秒）のスパイク：ゆっくり型 " ++ show nS ++ " 回、速い型 " ++ show nF ++ " 回", nS > 40 && nF == 0) ]
  where
    st t = if t > 0.5 && t < 3 then 1 else 0
    rf = simulate1 st 0.05 5000
    sl = slowRate (simulate1 st tauSlow 5000)
    fa = fastRate rf
    worst = maximum [ abs (1 - snd rf U.! i - exp (-((i2d (i + 1) * dt1 - 0.5) / 0.05))) | i <- [500 .. 2999] ]
    f1 = fastRate (simulate1 (0.5 *) 0.05 2000) U.! 1999
    f2 = fastRate (simulate1 (1.0 *) 0.05 2000) U.! 1999
    count v = length (rateToSpikes (U.slice 1500 1500 v) dt1)
    nS = count sl
    nF = count fa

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

-- ---- 発火の速さ [回/秒] → スパイクの時刻。速さを足しこんで、1 たまるごとに 1 回発火する
rateToSpikes :: U.Vector Double -> Double -> [Double]   -- rate の i 番目は i·dt 秒の速さ → 時刻 [秒] のリスト
rateToSpikes rate dt = go 0 0
  where
    go !i !acc
      | i >= U.length rate = []
      | acc1 >= 1 = i2d (i + 1) * dt : go (i + 1) (acc1 - i2d (floorI acc1))
      | otherwise = go (i + 1) acc1
      where acc1 = acc + max 0 (U.unsafeIndex rate i) * dt

-- スパイクの時刻をたて線で並べる（枠の左上 (x, y)、大きさ w × h、横は時刻 t0〜t1）
drawRaster :: [Double] -> Float -> Float -> Float -> Float -> Double -> Double -> RGB -> Picture
drawRaster ts x y w h t0 t1 c = Color (col c) (Pictures [ rectTL (x + d2f ((t - t0) / (t1 - t0)) * w - 0.8) y 1.6 h | t <- ts, t >= t0 && t <= t1 ])

-- ---- 微分方程式を解く：4 次のルンゲ–クッタ法（RK4、刻み dt は固定）
-- 入力（刺激）u は 1 刻みのあいだ一定とみなし、刻みのまん中の時刻の値を使う。f 状態 入力 = 時間微分
data S2 = S2 { sA, sB :: !Double }            -- 状態（2 つの数）

rk4Step :: (S2 -> Double -> S2) -> S2 -> Double -> Double -> S2
rk4Step f y@(S2 a b) u dt = S2 (up a a1 a2 a3 a4) (up b b1 b2 b3 b4)
  where
    k1@(S2 a1 b1) = f y u
    k2@(S2 a2 b2) = f (go (dt / 2) k1) u
    k3@(S2 a3 b3) = f (go (dt / 2) k2) u
    S2 a4 b4 = f (go dt k3) u
    go h (S2 p q) = S2 (a + h * p) (b + h * q)
    up v p q r s = v + (dt / 6) * (p + 2 * q + 2 * r + s)

-- ---- ディジタルフィルタ（2 次の IIR = バイカッド。係数は RBJ の「クックブック」の形）。標本化周波数 fsOf [Hz]
data BQ = BQ { b0, b1, b2, a1, a2, fsOf :: !Double }
data Kind = LP | BP                           -- 低域通過、帯域通過（f0 で利得 1）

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

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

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
