-- ============================================
-- 08 向きに応える細胞 ─ 大脳の最初の視覚野（V1）の細胞には、特定の向きの線にだけ強く応えるものがある。
-- モデル：ガボール関数 = 細長いガウス × 縞。明るい線がプラスの帯に重なると強く応え、向きがずれるとプラスとマイナスが打ち消し合う。
-- 線の向きを 0〜180° 回して応答を並べたものが「チューニング曲線」。山の位置が、その細胞の好きな向き。
-- マウス 線の向き（窓の中心から見た方向）　A 自動で回す　↑↓ 細胞の好きな向き　← → 受容野の細長さ　G 線／縞　S 画面を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Fixed (mod')
import Data.List (foldl')
import qualified Data.Vector.Unboxed as U
import Data.Word (Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

n8 :: Int                                     -- 受容野の図の 1 辺 [点]
n8 = 48

lambda8, sigX8 :: Double
lambda8 = 14                                  -- ★ 縞の 1 周期 [点]
sigX8 = 5.6                                   -- ガウスの広がり（縞と直角の方向）[点]（= 0.4 周期）

-- 向き deg（0° = 横、反時計回り）の座標で、f 線に沿った位置 線と直角の位置 を n8 × n8 の点で計算する
onGrid :: Double -> (Double -> Double -> Double) -> U.Vector Double
onGrid deg f = U.generate (n8 * n8) (\i -> let { (y, x) = i `quotRem` n8; dx = i2d x - c; dy = c - i2d y }
                                           in f (dx * cos th + dy * sin th) (negate dx * sin th + dy * cos th))
  where th = (deg * pi) / 180
        c = i2d (n8 - 1) / 2

gabor :: Double -> Double -> U.Vector Double  -- 好きな向き deg のガボール関数。合計 0、強さ（2 乗の合計）1 にそろえる
gabor deg elong = U.map (/ sqrt (U.foldl' (\s v -> s + v * v) 0 k)) k
  where
    env along across = exp (negate (across * across) / (2 * sigX8 * sigX8) - (along * along) / (2 * sigX8 * sigX8 * elong * elong))
    e = onGrid deg env
    k0 = onGrid deg (\along across -> env along across * cos ((2 * pi * across) / lambda8))
    m = U.foldl' (+) 0 k0 / U.foldl' (+) 0 e
    k = U.zipWith (\v q -> v - m * q) k0 e    -- 合計を 0 にする（一様な光に応えない）

stimPic :: Double -> Bool -> U.Vector Double  -- 刺激：向き deg の明るい線（ふちはなめらか）か、同じ向きの縞
stimPic deg grating = onGrid deg (\_ across -> if grating then 0.5 + 0.5 * cos ((2 * pi * across) / lambda8) else 1 / (1 + exp ((abs across - 3) * 2.5)))

respond8 :: U.Vector Double -> U.Vector Double -> Double   -- かけて足して、負は 0（発火の速さは負にならない）
respond8 k st = max 0 (U.foldl' (+) 0 (U.zipWith (*) k st))

tuneCurve :: U.Vector Double -> Bool -> Int -> U.Vector Double
tuneCurve k grating inc = U.fromList [ respond8 k (stimPic (i2d d) grating) | d <- [0, inc .. 179] ]

halfWidth8 :: U.Vector Double -> Int -> Double   -- 山の高さの半分になるまでの角度 [°]（右と左の平均。途中は直線で補間）
halfWidth8 c inc = (side 1 + side (-1)) / 2
  where
    n = U.length c
    p = argMaxV c
    h = c U.! p / 2
    val sg j = c U.! ((p + sg * j) `mod` n)
    side sg = headOr (0 / 0) [ (i2d (j - 1) + (a - h) / (a - b)) * i2d inc | j <- takeWhile (\q -> i2d q < i2d n / 2 + 1) [1 ..], let { a = val sg (j - 1); b = val sg j }, b <= h ]

angDiff :: Double -> Double -> Double         -- 向きの差（0〜90°）
angDiff a b = let d = mod' (a - b) 180 in min d (180 - d)

readOut :: [Double] -> Double                 -- 好きな向きが 15° ずつちがう 12 個の細胞の応答 → 線の向き [°]
readOut rs = atan2 vy vx * 90 / pi
  where S2 vx vy = foldl' (\(S2 x y) (q, v) -> let a = i2d q * pi / 12 in S2 (x + v * cos (2 * a)) (y + v * sin (2 * a))) (S2 0 0) (zip [0 :: Int ..] rs)

-- wKern = 受容野、wKernP = その絵、wTune = チューニング曲線、wBank = 12 個の細胞、wTop = その最大の応答、wAcc = スパイクまでのたまり、wRec = スパイクの時刻（新しい順、6 秒ぶん）
data World = World { wPref :: !Int, wElong, wBar :: !Double, wAuto, wGrating, wSeen :: !Bool, wKern, wTune :: !(U.Vector Double), wKernP :: Picture
                   , wBank :: [U.Vector Double], wTop, wAcc :: !Double, wRec :: [Double] }

rebuild :: World -> World
rebuild w = w { wKern = k, wTune = tuneCurve k (wGrating w) 5, wKernP = imgPic 0 0 1 1 (\v -> signColor (v / top)) (Img n8 n8 k), wBank = bank
              , wTop = maximum (1e-9 : [ respond8 b (stimPic (i2d (q * 15)) (wGrating w)) | (q, b) <- zip [0 :: Int ..] bank ]) }
  where
    k = gabor (i2d (wPref w)) (wElong w)
    top = maxV k
    bank = [ gabor (i2d (q * 15)) (wElong w) | q <- [0 .. 11 :: Int] ]

start08 :: World
start08 = rebuild (World 45 1.7 20 True False False U.empty U.empty Blank [] 0 0 [])

size8, left8, top8, midX8 :: Float            -- 図の大きさと位置（midX8 = 刺激の窓の中心）
size8 = 250
left8 = 60
top8 = 120
midX8 = left8 + size8 + 40 + size8 / 2

main :: IO ()
main = runSketch (sketch "101-08 Orientation selectivity" start08)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure start08
  , skStep  = \env dt w -> pure (step env dt w)
  , skDraw  = draw
  , skEvent = event }

step :: Env -> Float -> World -> World
step env dt w = w { wBar = bar, wAcc = if fire then acc - i2d (floorI acc) else acc, wRec = forceList (takeWhile (>= now - 6) ([ now | fire ] ++ wRec w)) }
  where
    ms = min (realToFrac dt * 1000) 60
    now = realToFrac (envTime env)
    bar | wAuto w = mod' (wBar w + ms * 0.03) 180
        | otherwise = case pointer env (wSeen w) of
            Just (mx, my) -> mod' (atan2 (realToFrac (top8 + size8 / 2) - my) (mx - realToFrac midX8) * 180 / pi) 180
            Nothing -> wBar w
    acc = wAcc w + rateOf w { wBar = bar } * ms / 1000
    fire = acc >= 1

rateOf :: World -> Double                     -- 今の刺激でのスパイクの速さ（最大 60 回/秒）
rateOf w = 60 * respond8 (wKern w) (stimPic (wBar w) (wGrating w)) / max 1e-9 (maxV (wTune w))

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Cells for orientation: turn the line and draw the tuning curve"
      ("Mouse: angle of the line | A: turn by itself (" ++ (if wAuto w then "on" else "off") ++ ") | Up / Down: preferred angle | Left / Right: length of the field | G: line / grating | S: save")
  , Translate (left8 + size8 / 2) (top8 + size8 / 2) (Scale size8 size8 (Translate (-0.5) (-0.5) (wKernP w)))
  , imgPic (midX8 - size8 / 2) top8 size8 size8 grayOf (Img n8 n8 st)
  , Color (col coralC) (Translate midX8 (top8 + size8 / 2) (turned (negate pref) (ellipseRing 2 0 0 (4 * d2f (sigX8 * wElong w) * u) (4 * d2f sigX8 * u))))
  , note "field (coral +, teal -)" left8 (top8 - 8) inkC
  , note (if wGrating w then "grating shown" else "line shown") (midX8 - size8 / 2) (top8 - 8) inkC
  , note ("best " ++ show (wPref w) ++ " deg, length " ++ fmtN (wElong w) 1) left8 (top8 + size8 + 22) coralC
  , note ("angle " ++ fmtN bar 0 ++ " deg (0 = horizontal)") (midX8 - size8 / 2) (top8 + size8 + 22) goldC
  -- チューニング曲線
  , plotAxes g "angle of the line [deg]" "response [% of the maximum]" [0, 45 .. 180] [0, 50, 100]
  , hLine g lineC 1 50
  , curveXY g coralC 2.5 [ (i2d (i * 5), 100 * ix (wTune w) (i `mod` 36) / best) | i <- [0 .. 36] ]
  , dotAt g goldC 13 bar (100 * rate / 60)
  , note ("peak at " ++ show (argMaxV (wTune w) * 5) ++ " deg, down to half at +-" ++ fmtN (halfWidth8 (wTune w) 5) 0 ++ " deg") (gx g) (gy g + gh g + 60) inkC
  -- スパイク
  , note ("spikes of this cell (6 s, " ++ fmtN rate 0 ++ " /s)") left8 (yr - 8) inkC
  , drawRaster (wRec w) left8 yr wide 36 (now - 6) now coralC
  -- 下：好きな向きのちがう 12 個の細胞（それぞれの応答）
  , Pictures [ cell q (d2f (clampv (v / wTop w) 0 1)) | (q, v) <- zip [0 ..] rs ]
  , note ("12 cells, preferred angles 15 deg apart: together they read " ++ fmtN (mod' (readOut rs) 180) 0 ++ " deg (true: " ++ fmtN bar 0 ++ " deg)") left8 (envH env - 26) tealC
  , drawSelfTest env selfTest ]
  where
    pref = i2d (wPref w)
    bar = wBar w
    st = stimPic bar (wGrating w)
    best = max 1e-9 (maxV (wTune w))
    rate = rateOf w
    now = realToFrac (envTime env)
    u = size8 / i2f n8
    g = let x = midX8 + size8 / 2 + 70 in G x top8 (max 280 (envW env - x - 40)) size8 0 180 0 105
    yr = top8 + size8 + 100
    wide = envW env - 2 * left8
    yb = yr + 90
    bw = wide / 12
    h = max 0 (envH env - yb - 110)
    rs = [ respond8 k st | k <- wBank w ]
    cell q t = Pictures
      [ Color (col (signColor (realToFrac (0.15 + 0.85 * t)))) (rectTL (x - bw * 0.3) (yb + h * (1 - t)) (bw * 0.6) (h * t + 2))
      , Color (col (if t > 0.6 then coralC else dimC)) (lineW 3 (x - 16 * cos a, yb + h + 24 + 16 * sin a) (x + 16 * cos a, yb + h + 24 - 16 * sin a)) ]
      where x = left8 + (i2f q + 0.5) * bw
            a = i2f q * pi / 12

event :: Env -> Event -> World -> IO World
event env ev w0 = case keyOf ev of
  Just (KC 'a') -> pure w { wAuto = not (wAuto w) }
  Just KU -> pure (rebuild w { wPref = (wPref w + 15) `mod` 180 })
  Just KD -> pure (rebuild w { wPref = (wPref w + 165) `mod` 180 })
  Just KR -> pure (rebuild w { wElong = min 2.4 (i2d (jsRound (wElong w * 10 + 2)) / 10) })
  Just KL -> pure (rebuild w { wElong = max 0.7 (i2d (jsRound (wElong w * 10 - 2)) / 10) })
  Just (KC 'g') -> pure (rebuild w { wGrating = not (wGrating w) })
  Just (KC 's') -> saveSvg "orientation_selectivity" env (draw env w) >> pure w
  _ -> pure w
  where w = w0 { wSeen = wSeen w0 || isMotion ev }

-- ---------- やってみよう ----------
-- 1. A を切って、マウスで線を回そう。スパイクがいちばん速くなる向きは、受容野の図の帯の向きと同じ？
-- 2. → で受容野を細長くすると、チューニング曲線の幅はどうなる？
-- 3. 1 つの細胞だけでは「山の左側の向きか、右側の向きか」がわからない。12 個いっしょだとわかるのはなぜ？
-- 4. ★ lambda8 を 9 にすると、線（太さ約 6 点）への応答はどう変わる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("ガボール関数の合計は 0（一様な光には応えない）、2 乗の合計は 1", near9 (U.sum k) 0 && near9 (U.sum (U.map (\v -> v * v) k)) 1)
  , ("チューニング曲線の山は、好きな向きと一致（線でも縞でも、5 つの細胞で確認）", and [ angDiff (i2d (argMaxV (tuneCurve (gabor p 1.7) gr 5) * 5)) p == 0 | p <- [0, 30, 45, 90, 150], gr <- [True, False] ])
  , ("縞への幅（半分の高さまで）±" ++ fmtN hw 1 ++ "° は、ガウスの式から出した ±" ++ fmtN th 1 ++ "° と 2° 以内で一致", near hw th 2 && hw > 10 && hw < 30)
  , ("細長い受容野ほど、向きの好みがするどい（±" ++ fmtN hw1 0 ++ "° → ±" ++ fmtN hw2 0 ++ "°）", hw2 < 0.7 * hw1)
  , ("直角の向きの縞には、ほとんど応えない（最大の 5 % 未満）", r0 > 1 && rr < 0.05 * r0)
  , ("12 個の細胞の応答を合わせると、縞の向きが 3° 以内で読める（最大の誤差 " ++ fmtN worst 1 ++ "°）", worst < 3) ]
  where
    k = gabor 30 1.7
    width g inc = halfWidth8 (tuneCurve g True inc) inc
    hw = width (gabor 90 1.7) 2
    q = sigX8 / lambda8
    th = lastOr 0 [ d | d <- below 0 0.01 60, let { s = sin (d * pi / 180); c1 = 1 - cos (d * pi / 180) }, exp (-2 * pi * pi * q * q * (c1 * c1 + 1.7 * 1.7 * s * s)) >= 0.5 ]
    hw1 = width (gabor 90 1) 3
    hw2 = width (gabor 90 2.2) 3
    rr = respond8 (gabor 0 1.7) (stimPic 90 True)
    r0 = respond8 (gabor 0 1.7) (stimPic 0 True)
    bank = [ gabor (i2d (p * 15)) 1.7 | p <- [0 .. 11 :: Int] ]
    worst = maximum [ angDiff (readOut [ respond8 b st | b <- bank ]) (i2d d) | d <- [3, 19 .. 179 :: Int], let st = stimPic (i2d d) True ]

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

-- いちばん大きい値の番号（同点なら小さい番号）
argMaxV :: U.Vector Double -> Int
argMaxV v = if U.null v then 0 else U.maxIndexBy (\a b -> if a < b then LT else GT) v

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

-- ---- 発火の速さ [回/秒] → スパイクの時刻。速さを足しこんで、1 たまるごとに 1 回発火する
-- スパイクの時刻をたて線で並べる（枠の左上 (x, y)、大きさ w × h、横は時刻 t0〜t1）
drawRaster :: [Double] -> Float -> Float -> Float -> Float -> Double -> Double -> RGB -> Picture
drawRaster ts x y w h t0 t1 c = Color (col c) (Pictures [ rectTL (x + d2f ((t - t0) / (t1 - t0)) * w - 0.8) y 1.6 h | t <- ts, t >= t0 && t <= t1 ])

-- ---- 微分方程式を解く：4 次のルンゲ–クッタ法（RK4、刻み dt は固定）
-- 入力（刺激）u は 1 刻みのあいだ一定とみなし、刻みのまん中の時刻の値を使う。f 状態 入力 = 時間微分
data S2 = S2 { sA, sB :: !Double }            -- 状態（2 つの数）

-- ---- 画像の道具：Img = 幅、高さ、明るさの配列。ガウスのぼかしは横 → たての 2 回のたたみこみ
data Img = Img { iw, ih :: !Int, px :: !(U.Vector Double) }

-- 明るさの配列を、左上 (x, y)・大きさ bw × bh の絵に（f 値 = 色）
imgPic :: Float -> Float -> Float -> Float -> (Double -> RGB) -> Img -> Picture
imgPic x y bw bh f (Img w h d) = imageTL x y bw bh w h (pixelImage w h 1 (\i j -> let (r, g, b) = f (U.unsafeIndex d (j * w + i)) in (b8 r, b8 g, b8 b)))
  where b8 v = fromIntegral (c8 v) :: Word8

grayOf :: Double -> RGB
grayOf v = let g = d2f (255 * clampv v 0 1) in (g, g, g)

signColor :: Double -> RGB                    -- −1〜+1 → 青緑（−）・暗い色（0）・サンゴ色（+）
signColor v = mixC (d2f (abs t)) (14, 34, 40) (if t >= 0 then (255, 140, 110) else (70, 190, 215))
  where t = clampv v (-1) 1

mixC :: Float -> RGB -> RGB -> RGB            -- 2 つの色のあいだ（t = 0〜1）
mixC t (a, b, c) (d, e, f) = (a + (d - a) * t, b + (e - b) * t, c + (f - c) * t)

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

-- w × h の画素の絵（1 行目が上）を、左上 (x, y)・大きさ bw × bh に置く（view の中の上下の反転を元にもどす）
imageTL :: Float -> Float -> Float -> Float -> Int -> Int -> Picture -> Picture
imageTL x y bw bh w h pic = Translate (x + bw / 2) (y + bh / 2) (Scale (bw / i2f w) (negate bh / i2f h) pic)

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

ellipseRing :: Float -> Float -> Float -> Float -> Float -> Picture -- 太さ wt の楕円の線
ellipseRing wt x y w h = Translate x y (arcLine wt w h 0 (2 * pi))

arcLine :: Float -> Float -> Float -> Float -> Float -> Picture     -- 原点中心の楕円の弧（角度 q0〜q1。p5.js と同じく時計回り）
arcLine wt w h q0 q1 = thickPath wt [ (w / 2 * cos a, h / 2 * sin a) | k <- [0 .. n], let a = q0 + (q1 - q0) * i2f k / i2f n ]
  where n = max 8 (round (abs (q1 - q0) * 10)) :: Int

turned :: Double -> Picture -> Picture        -- p5.js の rotate(角度 [°])。y が下向きなので、プラスで時計回り
turned deg = Rotate (negate (d2f deg))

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
