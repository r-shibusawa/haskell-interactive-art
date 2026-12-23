-- ============================================
-- 01 電流の向きと頭皮の電位 ─ 大脳皮質の神経細胞がそろって働くと、小さな電流の矢印（電流双極子）ができる。
-- 矢印の先の側の頭皮はプラス、反対側はマイナスになる。これを頭のまわりの電極ではかったものが脳波。
-- 頭を輪切りにした図で、双極子の位置（ドラッグ）と向き（← →）を変えて、まわりの 32 個の電極の電位を見る。
-- 計算は「頭を均一な導体とみなした簡単なモデル」：V = p·(e − s) / (4πσ|e − s|³)（頭蓋骨は無視。本物はもっとぼやける）
-- ドラッグ 双極子を動かす　← → 向きを回す　↑↓ 強さ　T 向きを「外向き／横向き」にそろえる　R 最初から　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

nElec :: Int                                  -- ★ 電極の数（頭のまわりに等間隔）
nElec = 32

pStart :: Double                              -- ★ 双極子の強さ [nA·m]（皮質の数 cm² がそろって働いたくらい）
pStart = 20

-- 双極子の位置 [m]（x = 右、y = 上）、向き [rad]、強さ [nA·m]
data World = World { wX, wY, wAng, wP :: !Double }

world0 :: World
world0 = World 0 0.045 (pi / 2) pStart

main :: IO ()
main = runSketch (sketch "99-01 Dipole to scalp" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure world0
  , skStep  = \env _ w -> pure (if envDown env then dragTo env w else w)
  , skDraw  = draw
  , skEvent = event }

-- 断面の中の点 (ex, ey) の電位 [µV]
potAt :: Double -> Double -> World -> Double
potAt ex ey (World sx sy ang p) = dipoleUv (p * cos ang, p * sin ang, 0) (sx, sy, 0) (ex, ey, 0)

-- 頭のまわりの nel 個の電極の電位。0 番は頭のてっぺん、時計回り
ringPot :: Int -> World -> Vec
ringPot nel w = U.generate nel (\i -> let a = (2 * pi * i2d i) / i2d nel in potAt (headR * sin a) (headR * cos a) w)

-- プラスの山の「半分の高さでの幅」[°]（山の半分以上の電位になっている角度の範囲）
halfWidthDeg :: Vec -> Double
halfWidthDeg v = (360 * i2d (U.length (U.filter (>= maxV v / 2) v))) / i2d (U.length v)

headAt :: Env -> (Float, Float)               -- 図の中心
headAt env = (330, min (envH env - 300) 440)

rp :: Float                                   -- 図の頭の半径 [ピクセル]
rp = 240

dragTo :: Env -> World -> World               -- 双極子をマウスへ（頭の半径の 0.8 倍より外へは出ない）
dragTo env w
  | dist2 (mx, my) (cx, cy) < rp * 1.05 = w { wX = x * k, wY = y * k }
  | otherwise = w
  where
    (mx, my) = mousePos env
    (cx, cy) = headAt env
    toM v = realToFrac (v / rp) * headR
    x = toM (mx - cx)
    y = toM (cy - my)
    lim = 0.8 * headR
    r = hypot x y
    k = if r > lim then lim / r else 1

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Current direction and scalp potential: + ahead of the arrow, - behind it"
      "drag: move the dipole   left/right: turn it   up/down: strength   T: point outward / sideways   R: restart   S: save"
  -- 頭の中の電位（色）。電極の電位がちょうど見える色のめもりにする（双極子のすぐ近くは色が上限に達する）
  , imageTL (cx - rp) (cy - rp) (2 * rp) (2 * rp) 96 96 (pixelImage 96 96 1 field)
  , Color (col dimC) (ringAt cx cy (2 * rp) 2)
  , Pictures (map elec [0 .. nElec - 1])
  , let (px, py) = (cx + d2f (wX w) * sc, cy - d2f (wY w) * sc)       -- 双極子の矢印
        (ux, uy) = (34 * d2f (cos (wAng w)), -34 * d2f (sin (wAng w)))
    in Color (col inkC) (arrowLine 4 14 (px - ux, py - uy) (px + ux, py + uy))
  , note "slice of the head. Colour = potential (orange +, blue -)" (cx - rp) (cy + rp + 62) inkC
  , note ("circles: " ++ show nElec ++ " electrodes (0 = top of the head, clockwise)") (cx - rp) (cy + rp + 82) dimC
  -- 右：電極の電位のグラフ
  , plotAxes g "electrode angle [deg] (0 = top, + = clockwise)" "scalp potential [uV]" [-180, -90, 0, 90, 180] (map (roundPrec 2) [-ym, 0, ym])
  , hLine g (col lineC) 1 0
  , drawCurve g lavC 2 [ i2d i / 2 - 180 | i <- [0 .. 720 :: Int] ] (U.generate 721 (\i -> ix fine ((i + 360) `mod` 720)))
  , Pictures [ dotRing 1 inkC (tint (ix ringV i)) (gX g (if d > 180 then d - 360 else d)) (gY g (ix ringV i)) 9 | i <- [0 .. nElec - 1], let d = 360 * i2d i / i2d nElec ]
  -- 数字
  , notes gxx ty 26 inkC
      [ "dipole " ++ showNum (wP w) ++ " nA m, depth " ++ fmtN (dep * 100) 1 ++ " cm, " ++ way
      , "+ peak " ++ fmtN vmax 2 ++ " uV    - valley " ++ fmtN vmin 2 ++ " uV"
      , "width of the + peak (above half): " ++ fmtN hw 0 ++ " deg = " ++ fmtN (hw / 360 * 2 * pi * headR * 100) 1 ++ " cm" ]
  , notes gxx (ty + 88) 20 dimC
      [ "deeper -> the peak is lower and wider (blurred from afar)", "outward: one + peak right above", "sideways: 0 right above, + and - on the two sides" ]
  , notes gxx (ty + 158) 20 dimC
      [ "model: the head is a uniform conductor", "(" ++ showNum sigmaS ++ " S/m, radius " ++ showNum (roundTo 1 (headR * 100)) ++ " cm)", "a real skull makes it even smaller and more blurred" ]
  , drawSelfTest env selfTest ]
  where
    (cx, cy) = headAt env
    sc = rp / d2f headR
    ringV = ringPot nElec w
    fine = ringPot 720 w
    vmax = maxV fine
    vmin = minV fine
    top = max 1e-6 (max vmax (negate vmin))
    tint v = divColor (v / top)
    field i j
      | x * x + y * y > headR * headR = rgb8 bgC
      | otherwise = rgb8 (tint (potAt x y w))
      where x = ((i2d i + 0.5) / 96 * 2 - 1) * headR
            y = negate ((i2d j + 0.5) / 96 * 2 - 1) * headR
    elec i =
      let a = 2 * pi * i2f i / i2f nElec
          pos k = (cx + (rp + k) * sin a, cy - (rp + k) * cos a)
          (ex, ey) = pos 14
          (lx, ly) = pos 38
      in Pictures [ dotRing 1 inkC (tint (ix ringV i)) ex ey 17
                  , if i `mod` 4 == 0 then sayC (show i) lx (ly + 5) 14 (col dimC) else Blank ]
    gxx = 700
    ym = max 0.5 (top * 1.15)
    g = graph gxx 150 (max 300 (envW env - gxx - 50)) 250 (-180) 180 (-ym) ym
    ty = 470
    rad = hypot (wX w) (wY w)
    dep = headR - rad
    hw = halfWidthDeg fine
    facing = if rad > 1e-6 then abs (cos (wAng w - atan2 (wY w) (wX w))) else 1
    way | facing > 0.9 = "outward (vertical)"
        | facing < 0.2 = "sideways (parallel)"
        | otherwise = "oblique"

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just KL -> pure w { wAng = wAng w + pi / 12 }
  Just KR -> pure w { wAng = wAng w - pi / 12 }
  Just KU -> pure w { wP = min 100 (wP w + 5) }
  Just KD -> pure w { wP = max 5 (wP w - 5) }
  Just (KC 't') ->                            -- 外向き → 横向き → 外向き …
    let out = if hypot (wX w) (wY w) > 1e-6 then atan2 (wY w) (wX w) else pi / 2
    in pure w { wAng = if abs (cos (wAng w - out)) > 0.9 then out + pi / 2 else out }
  Just (KC 'r') -> pure world0
  Just (KC 's') -> saveSvg "dipole_to_scalp" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 双極子を頭の中心のほうへドラッグしよう。プラスの山の高さと幅はどう変わる？
-- 2. T で横向きにしよう。真上の電極（0 番）の電位は？ プラスとマイナスの山はどこにできる？
-- 3. 同じ深さで、外向きと横向きではどちらの山が高い？
-- 4. ★ nElec を 8 にすると、山の形はどのくらい正しくつかめる？（電極の数 = 空間の標本化）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("双極子の向きを逆にすると、どの電極でも電位の符号だけが逆になる", and [ near p (negate q) (1e-9 * (1 + abs p)) | (p, q) <- zip (U.toList a) (U.toList b) ] && U.length a == 64 && maxV a > 0.1)
  , ("手計算と一致：20 nA·m の真正面 3 cm で p / (4πσr²) = " ++ fmtN hand 3 ++ " µV", near v3 hand 1e-9 && near hand 5.359 0.001)
  , ("距離が 2 倍なら電位は 1/4（真正面で 3 cm と 6 cm）", near (potAt 0 0.06 centre * 4) v3 1e-9)
  , ("深いほど山は低く、幅は広い（深さ 2 cm：" ++ fmtN m1 1 ++ " µV・" ++ fmtN w1 0 ++ "°、5 cm：" ++ fmtN m2 1 ++ " µV・" ++ fmtN w2 0 ++ "°）", m2 < 0.5 * m1 && w2 > 1.5 * w1 && w1 > 0)
  , ("横向きの双極子：真上の電極は 0、左右は符号が逆で同じ大きさ", near (ix tg 0) 0 1e-12 && and [ near (ix tg i) (negate (ix tg (64 - i))) 1e-9 | i <- [1 .. 31] ] && ix tg 8 > 0.1)
  , ("重ね合わせ：強さを 2 倍にすると電位も 2 倍、2 つの双極子の電位は足し算", both && and [ near (ix dbl i) (2 * ix a i) 1e-9 | i <- [0 .. 63] ]) ]
  where
    d1 = World 0.01 0.04 1.1 20
    d2 = World (-0.02) 0.01 2.5 35
    a = ringPot 64 d1
    b = ringPot 64 d1 { wAng = 1.1 + pi }
    centre = World 0 0 (pi / 2) 20
    hand = (20e-9 / (4 * pi * 0.33 * 0.03 * 0.03)) * 1e6
    v3 = potAt 0 0.03 centre
    sh = ringPot 720 (World 0 (headR - 0.02) (pi / 2) 20)
    dp = ringPot 720 (World 0 (headR - 0.05) (pi / 2) 20)
    (m1, m2, w1, w2) = (maxV sh, maxV dp, halfWidthDeg sh, halfWidthDeg dp)
    tg = ringPot 64 (World 0 0.05 0 20)
    c = ringPot 64 d2
    both = and [ near (potAt ex ey d2 + potAt ex ey d1) (ix c i + ix a i) 1e-12 | i <- [0 .. 63], let t = 2 * pi * i2d i / 64, let ex = headR * sin t, let ey = headR * cos t ]
    dbl = ringPot 64 d1 { wP = 40 }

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

ceilI :: Double -> Int
ceilI v = ceiling (clampv v (-1e15) 1e15)

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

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

maxV, minV :: Vec -> Double                   -- 最大と最小（空なら ∓∞）
maxV = U.foldl' max (-1 / 0)
minV = U.foldl' min (1 / 0)

-- ---- 頭のモデル：頭を「均一な導体が無限に広がったもの」とみなした簡単なモデル（頭蓋骨や空気との境目は無視）
sigmaS, headR :: Double
sigmaS = 0.33                                 -- 導電率 σ [S/m]（脳の組織のおおよその値）
headR = 0.09                                  -- 頭の半径 [m]（9 cm の球とみなす）

type P3 = (Double, Double, Double)            -- 位置や向き（x = 右、y = 前、z = 上）

-- 電流双極子 p [nA·m]（位置 s [m]）が点 e につくる電位 [µV]：V = p·(e − s) / (4πσ |e − s|³)
dipoleUv :: P3 -> P3 -> P3 -> Double
dipoleUv (px, py, pz) (sx, sy, sz) (ex, ey, ez) = ((px * dx + py * dy + pz * dz) * 1e-3) / (4 * pi * sigmaS * r * r * r)   -- 1 nA·m = 1e-9 A·m、1 V = 1e6 µV
  where
    dx = ex - sx
    dy = ey - sy
    dz = ez - sz
    r = sqrt (max (dx * dx + dy * dy + dz * dz) 1e-8)

divColor :: Double -> RGB                     -- −1〜+1 → 青（−）・暗い色（0）・オレンジ（+）
divColor t0 = (mix 34 cr, mix 37 cg, mix 68 cb)
  where
    t = clampv t0 (-1) 1
    a = realToFrac (abs t) :: Float
    (cr, cg, cb) = if t >= 0 then (255, 150, 70) else (90, 150, 255)
    mix z c = z + (c - z) * a

rgb8 :: RGB -> (Word8, Word8, Word8)          -- 画素の 3 バイトに（小数は切り捨て）
rgb8 (r, g, b) = (f r, f g, f b)
  where f v = fromIntegral (max 0 (min 255 (floor v :: Int)))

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

ringAt :: Float -> Float -> Float -> Float -> Picture   -- 直径 d、太さ wt の輪
ringAt x y d wt = Translate x y (ring (max 0 d / 2) wt)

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

-- 矢印（太さ sw、先の大きさ hs）
arrowLine :: Float -> Float -> (Float, Float) -> (Float, Float) -> Picture
arrowLine sw hs (x1, y1) (x2, y2)
  | not (l > 0.5) = Blank
  | otherwise = Pictures [ lineW sw (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
                         , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ]
  where
    l = dist2 (x1, y1) (x2, y2)
    ux = (x2 - x1) / l
    uy = (y2 - y1) / l

-- 縁どりのある円（中心 (x, y)、直径 d、縁の太さ wt）
dotRing :: Float -> RGB -> RGB -> Float -> Float -> Float -> Picture
dotRing wt edge inside x y d = Pictures [Color (col inside) (circleAt x y d), Color (col edge) (ringAt x y d wt)]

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
