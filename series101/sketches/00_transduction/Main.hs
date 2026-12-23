-- ============================================
-- 00 刺激を電気に変える ─ 受容器（センサ細胞）は、刺激の強さを「受容器電位」に変え、それがスパイクの速さになる。
-- 刺激が強くなると電位は頭打ちになる：V = Vmax · Iⁿ / (Iⁿ + I50ⁿ)（圧縮）。
-- おかげで、とても広い範囲の強さを、数十 mV のせまい範囲の信号に収められる。まっすぐな（線形の）センサとくらべてみよう。
-- マウスの左右 刺激の強さ（対数めもり）　← → 半分の応答になる強さ I50　↑↓ 曲線の急さ n　S 画面を保存（SVG）
-- （強さと感じ方の法則 ─ ウェーバー、フェヒナー、スティーブンス ─ は series52。ここはセンサの側の話）
-- ============================================
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.List (foldl')
import qualified Data.Vector.Unboxed as U
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

vmax0, vth0, rgain0, taum0 :: Double
vmax0 = 40                                    -- ★ 受容器電位の最大値 [mV]
vth0 = 4                                      -- ★ この電位をこえるとスパイクが出はじめる [mV]
rgain0 = 5                                    -- ★ 1 mV あたりのスパイクの速さ [回/秒]
taum0 = 0.02                                  -- 膜の時定数 [秒]（電位は 20 ms くらいおくれて追いつく）

receptorV :: Double -> Double -> Double -> Double   -- 圧縮する受容器：刺激の強さ i → 受容器電位 [mV]
receptorV i i50 n = if i > 0 then (vmax0 * a) / (a + 1) else 0
  where a = (i / i50) ** n

linearV :: Double -> Double -> Double         -- くらべる相手：まっすぐなセンサ（上限で振り切れる）
linearV i i50 = min vmax0 ((vmax0 * 0.5 * i) / i50)

spikeRate :: Double -> Double                 -- 受容器電位 → スパイクの速さ [回/秒]
spikeRate v = max 0 (rgain0 * (v - vth0))

rangeDecades :: Double -> Double              -- 応答が 10 % → 90 % になる強さの幅（10 の何乗倍か）
rangeDecades n = log10 81 / n

-- wVolt = 今の受容器電位、wPhase = スパイクまでのたまり、wTrace = 5 ms ごとの (時刻, 電位, 強さ)、wSpikes = スパイクの時刻（どちらも新しい順、3 秒ぶん）
data World = World { wI50, wExpo, wStim, wVolt, wPhase, wClock :: !Double, wTrace :: [(Double, Double, Double)], wSpikes :: [Double], wSeen :: !Bool }

main :: IO ()
main = runSketch (sketch "101-00 Transduction" (World 1 1 1 0 0 0 [] [] False))
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure (World 1 1 1 0 0 0 [] [] False)
  , skStep  = \env dt w -> pure (step env dt w)
  , skDraw  = draw
  , skEvent = event }

-- 時間を進める（1 ms 刻み。1 次おくれは厳密な式で更新）
step :: Env -> Float -> World -> World
step env dt w0 = w1 { wTrace = forceList (takeWhile (\(t, _, _) -> t >= wClock w1 - 3) (wTrace w1)), wSpikes = forceList (takeWhile (>= wClock w1 - 3) (wSpikes w1)) }
  where
    stim = case pointer env (wSeen w0) of
      Just (mx, _) -> 10 ** clampv (-3 + ((mx - realToFrac (gx (gMain env))) / realToFrac (gw (gMain env))) * 6) (-3) 3
      Nothing -> 10 ** (2.2 * sin (wClock w0 * 1.3))   -- マウスがまだ来ていないあいだは、自動で強くしたり弱くしたり
    goal = receptorV stim (wI50 w0) (wExpo w0)
    w1 = foldl' (\w _ -> tick w) w0 { wStim = stim } [1 .. jsRound (min (realToFrac dt * 1000) 60)]
    tick w = w { wVolt = v, wClock = t, wPhase = if hit then ph - 1 else ph
               , wSpikes = if hit then t : wSpikes w else wSpikes w
               , wTrace = if jsRound (t * 1000) `mod` 5 == 0 then (t, v, stim) : wTrace w else wTrace w }
      where v = wVolt w + (goal - wVolt w) * (1 - exp (-0.001 / taum0))
            t = wClock w + 0.001
            ph = wPhase w + spikeRate v * 0.001
            hit = ph >= 1

gMain :: Env -> G
gMain env = G 90 130 (min 560 (envW env * 0.46)) 270 (-3) 3 0 (vmax0 * 1.05)

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Stimulus to electricity: a wide range of strengths in a narrow signal"
      "Mouse left / right: stimulus strength (log scale)    Left / Right: half-response strength I50    Up / Down: steepness n    S: save"
  -- 左上：強さ → 電位の曲線
  , plotAxes g "stimulus strength I (power of 10)" "receptor potential V [mV]" [-3 .. 3] [0, 20, 40]
  , Color (colA 26 coralC) (rectTL (gX g lo) (gy g) (gX g hi - gX g lo) (gh g))
  , plotFn g tealC 2 qs (\q -> linearV (10 ** q) i50)
  , plotFn g coralC 3 qs (\q -> receptorV (10 ** q) i50 n)
  , vLine g goldC 1.5 lx
  , dotAt g coralC 13 lx (receptorV stim i50 n)
  , dotAt g tealC 10 lx (linearV stim i50)
  , legend rx 140 [(coralC, "receptor: V = Vmax I^n / (I^n + I50^n)"), (tealC, "straight sensor (goes off the scale)"), (goldC, "stimulus now")]
  , note ("stimulus I = " ++ showNum (roundPrec 3 stim) ++ "  (I50 = " ++ showNum (roundPrec 2 i50) ++ ", relative unit)") rx 226 goldC
  , note ("receptor potential V = " ++ fmtN volt 1 ++ " mV (max " ++ showNum vmax0 ++ " mV)") rx 252 coralC
  , note ("spike rate " ++ fmtN (spikeRate volt) 0 ++ " /s = " ++ showNum rgain0 ++ " x (V - " ++ showNum vth0 ++ " mV)") rx 278 inkC
  , note ("n = " ++ fmtN n 1 ++ ": 10 % -> 90 % needs 81^(1/n) = " ++ fmtN (10 ** rangeDecades n) 0 ++ " times") rx 312 inkC
  , notes rx 334 20 dimC ["(coloured band). A smaller n covers a wider range,", "but one step of strength is then a smaller step of V"]
  , notes rx 384 20 tealC (if stim > 2 * i50 then ["straight sensor: off the scale,", "differences are lost"] else ["straight sensor: a weak stimulus", "is almost the same as 0"])
  -- 下：時間の流れ（3 秒）
  , Pictures [ Pictures [ Color (col lineC) (lineW 1 (x0, y + hh) (x0 + tw, y + hh)), note nm 16 (y + 34) c
                        , Color (col c) (polyline 2 [ (tx t, y + hh - d2f (clampv (f p) 0 1) * hh) | p@(t, _, _) <- wTrace w ]) ]
             | (k, (nm, c, f)) <- zip [0 ..] rows, let y = y1 + 82 * i2f k ]
  , note "spikes" 16 (y1 + 194) inkC
  , drawRaster (wSpikes w) x0 (y1 + 166) tw 44 (now - 3) now inkC
  , note "last 3 s (now = right end). stimulus -> receptor potential (smooth) -> spike rate. Model of a type that goes plus;" x0 (y1 + 238) dimC
  , note "in the eye, light makes the photoreceptor potential go down" x0 (y1 + 258) dimC
  , drawSelfTest env selfTest ]
  where
    g = gMain env
    (i50, n, stim, volt, now) = (wI50 w, wExpo w, wStim w, wVolt w, wClock w)
    qs = upTo (-3) 0.03 3.0001
    lo = log10 i50 - rangeDecades n / 2
    hi = log10 i50 + rangeDecades n / 2
    lx = log10 stim
    rx = gx g + gw g + 40
    (x0, y1, hh) = (110, 480, 56)
    tw = envW env - 170
    tx t = x0 + d2f ((t - now + 3) / 3) * tw
    rows = [("log I", goldC, \(_, _, s) -> (log10 s + 3) / 6), ("V", coralC, \(_, v, _) -> v / vmax0)]

event :: Env -> Event -> World -> IO World
event env ev w0 = case keyOf ev of
  Just KL -> pure w { wI50 = max 0.01 (wI50 w / sqrt 10) }
  Just KR -> pure w { wI50 = min 100 (wI50 w * sqrt 10) }
  Just KU -> pure w { wExpo = min 3 (i2d (jsRound (wExpo w * 10 + 1)) / 10) }
  Just KD -> pure w { wExpo = max 0.4 (i2d (jsRound (wExpo w * 10 - 1)) / 10) }
  Just (KC 's') -> saveSvg "transduction" env (draw env w) >> pure w
  _ -> pure w
  where w = w0 { wSeen = wSeen w0 || isMotion ev }

-- ---------- やってみよう ----------
-- 1. マウスを左から右へゆっくり動かそう。スパイクの速さは、どこでいちばん大きく変わる？
-- 2. → で I50 を右へ動かすと、同じ曲線が横にずれる（明るい所・暗い所に「慣れる」しくみの 1 つ）。まっすぐなセンサはどうなる？
-- 3. ↓ で n を 0.5 にすると、収められる強さの幅は何倍になる？
-- 4. ★ vth0 を 15 にすると、弱い刺激はどうなる？（しきい値）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("曲線はいつも右上がりで、最大値 " ++ showNum vmax0 ++ " mV をこえない", and (zipWith (<) (-1 : vs) vs) && all (\v -> v > 0 && v < vmax0) vs && lastOr 0 vs > 0.999 * vmax0)
  , ("n = 1：I50 で半分、10 倍の強さで 10/11 = 0.909、1/10 の強さで 1/11 = 0.091", near9 (part 1 1) 0.5 && near9 (part 10 1) (10 / 11) && near9 (part 0.1 1) (1 / 11))
  , ("n = 0.5 はゆるやか：10 倍の強さでも √10/(√10 + 1) = 0.760（0.9 には届かない）", near9 (part 10 0.5) (a / (a + 1)) && part 10 0.5 < 0.9)
  , ("応答 10 % → 90 % の強さの幅は 81^(1/n) 倍（n = 0.5、1、2 で確認）", and [ near9 (part i1 n) 0.1 && near9 (part (i1 * 81 ** (1 / n)) n) 0.9 | n <- [0.5, 1, 2], let i1 = (1 / 9) ** (1 / n) ])
  , ("強さを何倍かしても I50 を同じだけ何倍かすれば、応答は同じ（曲線は対数めもりで平行移動）", and [ near9 (receptorV (i * 7) 7 1.3) (receptorV i 1 1.3) | i <- [0.03, 0.7, 40] ])
  , ("スパイクの数 = 速さ × 時間（" ++ fmtN r 0 ++ " 回/秒 × 20 秒 = " ++ fmtN (r * 20) 0 ++ "、数えると " ++ show n20 ++ "）、しきい値の下では 0", n20 > 100 && abs (i2d n20 - r * 20) <= 1 && spikeRate (vth0 - 1) == 0)
  , ("まっすぐなセンサは 2·I50 から先で振り切れる。圧縮する受容器はまだ差をつける", linearV 3 1 == linearV 30 1 && receptorV 30 1 1 - receptorV 3 1 1 > 5) ]
  where
    vs = [ receptorV (10 ** q) 1 1 | q <- upTo (-4) 0.05 4 ]
    part i n = receptorV i 1 n / vmax0
    a = 10 ** 0.5
    r = spikeRate (receptorV 3 1 1)
    n20 = length (rateToSpikes (U.replicate 20000 r) 0.001)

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

lastOr :: a -> [a] -> a
lastOr d xs = if null xs then d else last xs

-- リストの要素を全部、今すぐ計算する
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs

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

legend :: Float -> Float -> [(RGB, String)] -> Picture   -- 凡例：[(色, 名前)]
legend x y items = Pictures
  [ Pictures [Color (col c) (lineW 3 (x, yy) (x + 18, yy)), say s (x + 26) (yy + 5) 14 (col inkC)]
  | (k, (c, s)) <- zip [0 ..] items, let yy = y + 20 * i2f k ]

-- 横の値のリスト xs と、f で計算したたての値を折れ線に
plotFn :: G -> RGB -> Float -> [Double] -> (Double -> Double) -> Picture
plotFn g c sw xs f = curveXY g c sw [ (x, f x) | x <- xs ]

-- a から step ずつ足して、b をこえない所まで（足し算をくり返す。p5.js 版の for と同じ値）
upTo :: Double -> Double -> Double -> [Double]
upTo a step b = takeWhile (<= b) (iterate (+ step) a)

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
