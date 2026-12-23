-- ============================================
-- 12 触覚の 4 種類のセンサ ─ 指先の皮膚には、応える刺激のちがう 4 種類の機械受容器がある。
--   メルケル：ゆっくりした押しこみ（形・圧力）　ルフィニ：皮膚の伸び
--   マイスナー：低い振動（〜数十 Hz、すべりやふるえ）　パチニ：高い振動（数百 Hz、とても小さなゆれ）
-- モデル：それぞれを「フィルタ + しきい値」とみなす。メルケル・ルフィニ = 低域通過、マイスナー・パチニ = 帯域通過。
-- ゆっくり順応する 2 種類は強さに応じた速さで、速く順応する 2 種類は「波がしきい値をこえるたびに 1 回」発火する。
-- マウス（左の図の上）振動の周波数と振幅　P 押しこむ　T 皮膚を伸ばす　0 振動なし　1〜3 例　S 画面を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Fixed (mod')
import Data.List (foldl', minimumBy)
import Data.Ord (comparing)
import qualified Data.Vector.Unboxed as U
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

fs12 :: Double                                -- 標本化周波数 [Hz]
fs12 = 4000

ns12 :: Int                                   -- 1 回の長さ（1 秒ぶん）
ns12 = 4000

data Touch = Touch { tName, tKind :: String, tThr :: !Double, tCol :: !RGB }

touch4 :: [Touch]                             -- ★ 名前、型と役目、しきい値 µm（ルフィニは伸び %）、色（学習用のおおよその値）
touch4 =
  [ Touch "Merkel"   "slow: depth, shape"   40  (240, 206, 130)
  , Touch "Ruffini"  "slow: skin stretch"   1   (178, 158, 240)
  , Touch "Meissner" "fast: low vibration"  6   (96, 200, 194)
  , Touch "Pacini"   "fast: high vibration" 0.5 (255, 127, 107) ]

touchOf :: Int -> Touch
touchOf c = at' touch4 c (Touch "" "" 1 inkC)

data Stim = Stim { vibF, vibA, press, stretch :: !Double } deriving Eq   -- 振動の周波数 [Hz] と振幅 [µm]、押しこみ [µm]、伸び [%]

touchFilters :: Int -> [BQ]                   -- 種類 c のフィルタの列（どれも通りやすい所で利得 1）
touchFilters c
  | c < 2 = [bqMake LP 5 0.5 fs12]
  | c == 2 = [bqMake BP 35 0.6 fs12]
  | otherwise = [bqMake BP 250 1 fs12, bqMake BP 250 1 fs12]

touchGain, touchThresh :: Int -> Double -> Double
touchGain c f = product [ fst (bqResp b f) | b <- touchFilters c ]
touchThresh c f = tThr (touchOf c) / max 1e-6 (touchGain c f)   -- 振動 f [Hz] に応えるのに必要な振幅 [µm]

skinInput :: Int -> Stim -> Int -> Double     -- i 番の時刻の入力。0.1〜0.9 秒のあいだ刺激する（始めと終わりは 20 ms かけて変える）
skinInput c (Stim f a p s) i = if c == 1 then s * on else on * (p + (if f > 0 then a * sin (2 * pi * f * (t - 0.1)) else 0))
  where t = i2d i / fs12
        on = clampv ((t - 0.1) / 0.02) 0 1 * clampv ((0.92 - t) / 0.02) 0 1

touchRun :: Int -> Stim -> [Double]           -- 種類 c のスパイクの時刻 [秒]
touchRun c st
  | c < 2 = rateToSpikes (U.map (\x -> let u = max 0 (x - 1) in (100 * u) / (u + 8)) v) (1 / fs12)   -- ゆっくり順応：頭打ちになる速さ（最大 100 回/秒）
  | otherwise = go 0 0 (-1)                   -- 速く順応：上向きにこえた瞬間
  where
    v = U.map (/ tThr (touchOf c)) (foldl' (flip bqRun) (U.generate ns12 (skinInput c st)) (touchFilters c))   -- しきい値の何倍か
    go !i !prev !final
      | i >= ns12 = []
      | x > 1 && prev <= 1 && t - final >= 0.001 = t : go (i + 1) x t
      | otherwise = go (i + 1) x final
      where x = U.unsafeIndex v i
            t = i2d i / fs12

countIn :: Double -> Double -> [Double] -> Int
countIn a b ts = length (filter (\t -> t >= a && t < b) ts)

data World = World { wStim :: !Stim, wRes :: [[Double]], wClk :: !Double }

apply :: Stim -> World -> World               -- 刺激が変わったら 4 種類のスパイクを計算し直す
apply s w = if s == wStim w then w else w { wStim = s, wRes = [ touchRun c s | c <- [0 .. 3] ] }

start12 :: World
start12 = apply (Stim 40 25 300 0) (World (Stim 0 0 0 0) [] 0)

gMain :: Env -> G                             -- 左上のグラフ（両方の軸が対数）
gMain env = G 90 116 (min 520 (envW env * 0.42)) 300 0 3 (-1) 3

main :: IO ()
main = runSketch (sketch "101-12 Four touch receptors" start12)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure start12
  , skStep  = \_ dt w -> pure w { wClk = mod' (wClk w + min (realToFrac dt) 0.06) 1000 }
  , skDraw  = draw
  , skEvent = event }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Four kinds of touch sensors: which one answers tells what you touch"
      ("Mouse (on the left graph): frequency and amplitude | P: press (" ++ onOff (p > 0) ++ ") | T: stretch the skin (" ++ onOff (s > 0) ++ ") | 0: no vibration | 1-3: examples | S: save")
  -- 左上：しきい値の曲線
  , plotAxes g "vibration frequency [Hz]" "amplitude needed [um] (lower = more sensitive)" [] []
  , Pictures [ sayC (showNum (10 ** k)) (gX g k) (gy g + gh g + 19) 14 (col dimC) | k <- [0 .. 3] ]
  , Pictures [ sayR (showNum (roundTo 1 (10 ** k))) (gx g - 6) (gY g k + 5) 14 (col dimC) | k <- [-1 .. 3] ]
  , Pictures [ curveXY g (tCol (touchOf c)) 2.5 [ (q, v) | q <- upTo 0 0.02 3, let v = log10 (touchThresh c (10 ** q)), v <= 3 ] | c <- [0, 2, 3] ]
  , Pictures [ note (tName (touchOf c)) (gX g q) (gY g v) (tCol (touchOf c)) | (c, q, v) <- [(0, 0.08, 1.38), (2, 0.6, 0.62), (3, 2.45, -0.55)] ]
  , if f > 0 then dotAt g inkC 13 (log10 (max 1 f)) (log10 (max 0.1 a)) else Blank
  -- 右上：皮膚の断面
  , Color (col (74, 60, 56)) (Pictures [ Polygon [(xa, 420), (xa, skin xa), (xb, skin xb), (xb, 420)] | q <- [0 .. 59 :: Int], let { xa = x0 + wd * i2f q / 60; xb = min (x0 + wd) (x0 + wd * i2f (q + 1) / 60 + 0.6) } ])
  , Color (col dimC) (Pictures [rectTL (px' - 13) (ys + dep - 74) 26 61, circleAt px' (ys + dep - 13) 26])
  , if s > 0 then Color (col violC) (Pictures [arrowLine 3 (px' - 60, ys + 24) (px' - 150, ys + 24) 12, arrowLine 3 (px' + 60, ys + 24) (px' + 150, ys + 24) 12]) else Blank
  , Pictures [ Pictures [Color (colA (60 + 195 * d2f (clampv (i2d (countIn 0.2 0.9 ts) / 60) 0 1)) (tCol t)) (ellipseAt x y ew eh), note (tName t) (x + 32) (y + 6) (tCol t)]
             | (t, ts, (q, y, ew, eh)) <- zip3 touch4 (wRes w) [(0.14, 226, 24, 20), (0.72, 306, 54, 14), (0.45, 240, 24, 20), (0.52, 372, 46, 28)], let x = x0 + wd * q ]
  , note "section of the skin (exaggerated, slow motion)" x0 440 dimC
  -- 下：スパイクの列（1 秒ぶん）
  , note "stimulus" 40 (yb + 6) inkC
  , Color (col inkC) (polyline 1.4 [ (xr + wr * i2f i / 800, yb + 6 - d2f (clampv (skinInput 0 (wStim w) { stretch = 0 } (min (ns12 - 1) (i * 5)) / max 30 (p + a)) (-1) 1) * 22) | i <- [0 .. 800] ])
  , note "(1 s)" (xr + wr + 14) (yb + 6) dimC
  , Pictures [ train (yb + 28 + 46 * i2f c) t ts | (c, t, ts) <- zip3 [0 :: Int ..] touch4 (wRes w) ]
  , note ((if f > 0 then "vibration " ++ fmtN f (if f < 10 then 1 else 0) ++ " Hz, " ++ fmtN a 1 ++ " um" else "no vibration") ++ "   press " ++ showNum p ++ " um   stretch " ++ showNum s ++ " %   ->   keep answering: " ++ (if null on then "none" else unwords on)) 40 (yb + 236) inkC
  , drawSelfTest env selfTest ]
  where
    onOff c = if c then "on" else "off"
    Stim f a p s = wStim w
    g = gMain env
    x0 = gx g + gw g + 70
    wd = envW env - x0 - 50
    ys = 190
    px' = x0 + wd * 0.5
    dep = (if p > 0 then 26 else 0) + (if f > 0 then d2f (min 14 (3 + 4 * log10 (1 + a)) * sin (wClk w * 2 * pi * clampv (1 + 1.6 * logBase 2 (max 1 f) / 2) 1 8)) else 0)
    skin x = ys + dep * exp (negate (((x - px') / 46) ^ (2 :: Int)))
    (yb, xr) = (496, 250)
    wr = envW env - xr - 170
    train y t ts = Pictures
      [ note (tName t) 40 (y + 14) (tCol t), note (tKind t) 40 (y + 33) dimC, Color (col lineC) (lineW 1 (xr, y + 30) (xr + wr, y + 30))
      , drawRaster ts xr (y + 2) wr 26 0 1 (tCol t), note (fmtN r 0 ++ " /s") (xr + wr + 14) (y + 22) (if r > 0 then tCol t else dimC) ]
      where r = i2d (countIn 0.2 0.9 ts) / 0.7
    on = [ tName t | (t, ts) <- zip touch4 (wRes w), countIn 0.2 0.9 ts > 0 ]

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just (KC 'p') -> pure (apply st { press = if press st > 0 then 0 else 300 } w)
  Just (KC 't') -> pure (apply st { stretch = if stretch st > 0 then 0 else 5 } w)
  Just (KC '0') -> pure (apply st { vibF = 0, vibA = 0 } w)
  Just (KC '1') -> pure (apply (Stim 8 60 300 0) w)      -- ゆっくりなでる
  Just (KC '2') -> pure (apply (Stim 40 25 150 0) w)     -- ざらざらをこする
  Just (KC '3') -> pure (apply (Stim 250 3 100 0) w)     -- 道具の細かいふるえ
  Just (KC 's') -> saveSvg "touch_receptors" env (draw env w) >> pure w
  _ | isMotion ev && u > 0 && u < 1 && v > 0 && v < 1 -> pure (apply st { vibF = 10 ** (realToFrac u * 3), vibA = 10 ** (3 - realToFrac v * 4) } w)
    | otherwise -> pure w
  where
    st = wStim w
    g = gMain env
    (mx, my) = mouseXY env
    u = (mx - gx g) / gw g
    v = (my - gy g) / gh g

-- ---------- やってみよう ----------
-- 1. 0 で振動をなくし、P で押しこもう。押した瞬間だけ応えるのはどれ？ 応えつづけるのはどれ？
-- 2. 振幅を 10 µm くらいにして、周波数を 5 → 500 Hz へ動かそう。応えるセンサはどう入れかわる？
-- 3. スマートフォンの振動は 200 Hz 前後のものが多い。どのセンサに向けて作られている？
-- 4. ★ パチニのしきい値 0.5 を 20 にすると、どんな刺激がわからなくなる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("押しこんだまま（振動なし）：応えつづけるのはメルケルだけ（" ++ show (cnt 0 hold) ++ " 回）", cnt 0 hold > 15 && all (\c -> cnt c hold == 0) [1, 2, 3])
  , ("速く順応する 2 種類も、押した瞬間（0.1〜0.2 秒）には応える", all (\c -> countIn 0.09 0.2 (touchRun c hold) >= 1) [2, 3])
  , ("皮膚の伸びに応えつづけるのはルフィニだけ", cnt 1 pull > 10 && all (\c -> cnt c pull == 0) [0, 2, 3])
  , ("30 Hz・10 µm ではマイスナーだけ、250 Hz・2 µm ではパチニだけが応え、どちらも 1 波に 1 回（" ++ show lo ++ " と " ++ show hi ++ " 回 / 0.7 秒）", abs (lo - 21) <= 1 && cnt 3 (vib 30 10) == 0 && abs (hi - 175) <= 1 && cnt 2 (vib 250 2) == 0)
  , ("いちばん敏感な周波数：マイスナー 約 " ++ fmtN bM 0 ++ " Hz、パチニ 約 " ++ fmtN bP 0 ++ " Hz", near bM 35 2 && near bP 250 8)
  , ("計算したしきい値の 1.1 倍なら応え、0.9 倍なら応えない（時間の計算と一致）", and [ i2d (cnt c (vib f (1.1 * t))) > 0.8 * f * 0.7 && cnt c (vib f (0.9 * t)) == 0 | (c, f) <- [(2, 20), (2, 60), (3, 100), (3, 400)], let t = touchThresh c f ])
  , ("マイスナーとパチニの受けもちは " ++ show cross ++ " Hz あたりで入れかわる", cross > 40 && cross < 100) ]
  where
    cnt c st = countIn 0.2 0.9 (touchRun c st)
    hold = Stim 0 0 300 0
    pull = Stim 0 0 0 5
    vib f a = Stim f a 0 0
    lo = cnt 2 (vib 30 10)
    hi = cnt 3 (vib 250 2)
    best c = snd (minimumBy (comparing fst) [ (touchThresh c f, f) | f <- takeWhile (< 1000) (iterate (* 1.02) 2) ])
    bM = best 2
    bP = best 3
    cross = headOr (-1) [ f | f <- [10 .. 399 :: Int], touchThresh 3 (i2d f) < touchThresh 2 (i2d f) ]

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

log10 :: Double -> Double
log10 v = logBase 10 v

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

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

-- 小数 d 桁に丸めた数（JavaScript の +v.toFixed(d)）
roundTo :: Int -> Double -> Double
roundTo d v = if isFin v then signum v * fromRational (fromIntegral (floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer) / 10 ^ d) else 0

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

isMotion :: Event -> Bool                     -- マウスが動いた・押された
isMotion ev = case ev of
  EventMotion _ -> True
  EventKey (MouseButton _) _ _ _ -> True
  _ -> False

ellipseAt :: Float -> Float -> Float -> Float -> Picture            -- 中心 (x, y)、幅 w、高さ h の塗りつぶした楕円
ellipseAt x y w h = Translate x y (Polygon [ (w / 2 * cos a, h / 2 * sin a) | k <- [0 .. 39 :: Int], let a = 2 * pi * i2f k / 40 ])

arrowLine :: Float -> (Float, Float) -> (Float, Float) -> Float -> Picture   -- 矢印（線の太さ wt、先の大きさ hs）
arrowLine wt (x1, y1) (x2, y2) hs
  | l > 0.5 = Pictures [ lineW wt (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
                       , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ]
  | otherwise = Blank
  where
    l = dist2 (x1, y1) (x2, y2)
    ux = (x2 - x1) / l
    uy = (y2 - y1) / l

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
