-- ============================================
-- 05 視細胞の並び ─ 網膜の中心（中心窩）では錐体がびっしり並び、周辺へ行くほどまばらになる。
-- 錐体は、その場所の明るさを 1 点ずつ取り込むセンサ。間隔 d で並ぶと、1/(2d) より細かい縞は正しく取り込めない（標本化の限界）。
-- 限界をこえた縞は、周辺では消えたり、別のあらい縞に化けたりする（エイリアシング）：見かけの細かさ = |f − n/d|（n は f·d に近い整数）
-- マウスの左右 縞の細かさ f　← → 見る場所（中心からの角度）　↑↓ 縞の向き　J 並びの乱れ　S 画面を保存（SVG）
-- （ふだんは、眼の光学のぼけと、そのあとの細胞の集め方も細かさを決める。ここは錐体の並びだけの模型。標本化は series05）
-- ============================================
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl')
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32, Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

d0Deg, e2Deg, patch5 :: Double
d0Deg = 1 / 120                               -- ★ 中心窩の錐体の間隔 [°]（1° に約 120 個 → 限界は約 60 本/°）
e2Deg = 2.5                                   -- ★ 間隔が 2 倍になる場所 [°]（学習用の近似。中心から 10° で 5 倍）
patch5 = 0.5                                  -- 正方形の窓の 1 辺 [°]

views5 :: [Double]                            -- 3 つの窓の場所 [°]
views5 = [0, 5, 15]

coneGap, nyquist5 :: Double -> Double
coneGap e = d0Deg * (1 + e / e2Deg)           -- 中心から e° の場所の錐体の間隔 [°]
nyquist5 e = 1 / (2 * coneGap e)              -- 正しく取り込める限界 [本/°]

aliasFreq :: Double -> Double -> Double       -- 間隔 d で取り込んだときの見かけの細かさ
aliasFreq f d = abs (f - i2d (jsRound (f * d)) / d)

grating5 :: Double -> Double -> Double -> Double -> Double
grating5 x y f th = 0.5 + 0.5 * cos (2 * pi * f * (x * cos th + y * sin th))

nPix :: Int                                   -- 窓の画素の数（1 辺）
nPix = 200

paintCells :: (Int -> Int -> Double) -> Picture   -- 明るさ → 金色の濃淡
paintCells f = pixelImage nPix nPix 1 (\x y -> let v = f x y in (w8 (20 + 220 * v), w8 (30 + 176 * v), w8 (34 + 100 * v)))

originalPatch :: Double -> Double -> Picture  -- もとの縞（1 画素の中で平均）
originalPatch f th = paintCells (\x y -> sum4 [ grating5 ((i2d x + 0.125 + q * 0.25) * ps) (i2d y * ps) f th / 4 | q <- [0 .. 3] ])
  where ps = patch5 / i2d nPix
        sum4 = foldl' (+) 0

conePatch :: Double -> Double -> Double -> Double -> Picture   -- e° の場所の窓：錐体 1 つ = 1 マス。マスの明るさ = その錐体の位置の明るさ
conePatch e f th jitter = paintCells (\x y -> U.unsafeIndex cell (min (m - 1) (floor (i2d y * ps / d)) * m + min (m - 1) (floor (i2d x * ps / d))))
  where
    ps = patch5 / i2d nPix
    d = coneGap e
    m = ceilI (patch5 / d) + 1
    s = seedOf (500 + jsRound (e * 10))
    cell = U.generate (m * m) (\i -> let { jx = jitter * (uniAt s (2 * i) - 0.5); jy = jitter * (uniAt s (2 * i + 1) - 0.5); (q, r) = i `quotRem` m }
                                     in grating5 ((i2d r + 0.5 + jx) * d) ((i2d q + 0.5 + jy) * d) f th)

data World = World { wFreq, wEcc, wTilt :: !Double, wJit, wSeen :: !Bool, wPics :: [Picture] }

repaint :: World -> World                     -- 4 つの窓を描き直す
repaint w = w { wPics = originalPatch (wFreq w) (wTilt w) : [ conePatch e (wFreq w) (wTilt w) (if wJit w then 0.6 else 0) | e <- views5 ] }

start05 :: World
start05 = repaint (World 12 15 0 True False [])

main :: IO ()
main = runSketch (sketch "101-05 Mosaic of photoreceptors" start05)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure start05
  , skStep  = \env _ w -> pure $ case pointer env (wSeen w) of
      Just (mx, _) | f /= wFreq w -> repaint w { wFreq = f }
        where f = i2d (jsRound (clampv (1 + mx / realToFrac (envW env) * 59) 1 60 * 2)) / 2
      _ -> w
  , skDraw  = draw
  , skEvent = event }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Mosaic of photoreceptors: sparse sampling turns a grating into another"
      ("Mouse left / right: fineness | Left / Right: place on the retina | Up / Down: angle | J: jitter (" ++ (if wJit w then "on: like the real one" else "off: regular grid") ++ ") | S: save")
  -- 上：4 つの窓
  , Pictures [ imageTL (colX k) y0 sz sz nPix nPix p | (k, p) <- zip [0 ..] (wPics w) ]
  , note ("original (" ++ showNum patch5 ++ " x " ++ showNum patch5 ++ " deg)") (colX 0) (y0 - 10) goldC
  , note ("f = " ++ fmtN f 1 ++ " cycles/deg") (colX 0) (y0 + sz + 22) goldC
  , Pictures [ caption (colX k) e | (k, e) <- zip [1 ..] views5 ]
  -- 左下：1 列の錐体で取り込む（格子が整っているとき）
  , plotAxes g ("place on the retina [deg] (" ++ show nS ++ " cones)") "" (map (roundTo 2) [0, wide / 2, wide]) [0, 1]
  , note ("one row of cones, " ++ showNum ecc ++ " deg from the centre (gap d = " ++ fmtN (d * 60) 2 ++ " arcmin)") (gx g) (gy g - 8) inkC
  , Color (colA 120 goldC) (polyline 1.5 [ (gX g x, gY g (grating5 x 0 f 0)) | x <- xs ])
  , if f > ny then plotFn g coralC 2.5 xs (\x -> grating5 x 0 fa 0) else Blank
  , Pictures [ dotAt g tealC 9 (i2d k * d) (grating5 (i2d k * d) 0 f 0) | k <- [0 .. nS] ]
  -- 右下：場所ごとの限界
  , plotAxes gr "angle from the centre [deg]" "limit of fineness [cycles/deg]" [0, 5 .. 20] [0, 30, 60]
  , plotFn gr tealC 2.5 (upTo 0 0.2 20) nyquist5
  , hLine gr goldC 1.5 f
  , dotAt gr coralC 11 ecc ny
  , note (if f > ny then "coral = false grating: " ++ fmtN fa 1 ++ " cycles/deg" else "the dots still tell the original") (gx gr) (gy gr + gh gr + 58) (if f > ny then coralC else okC)
  , note "numbers of this mosaic: for learning" (gx gr) (gy gr + gh gr + 78) dimC
  , drawSelfTest env selfTest ]
  where
    (f, ecc) = (wFreq w, wEcc w)
    sz = min 270 ((envW env - 120 - 72) / 4)
    y0 = 122
    colX k = 60 + i2f k * (sz + 24)
    caption x e = Pictures
      [ note (if e == 0 then "fovea (0 deg)" else showNum e ++ " deg from the centre") x (y0 - 10) inkC
      , note ("limit 1/(2d) = " ++ fmtN lim 1 ++ " c/deg") x (y0 + sz + 22) inkC
      , note status x (y0 + sz + 42) c ]
      where
        lim = nyquist5 e
        (status, c) | f < lim = if f > 0.75 * lim then ("near the limit (hard to see)", goldC) else ("sampled correctly", okC)
                    | wJit w = ("over the limit: rough noise", coralC)
                    | otherwise = ("over: false grating " ++ fmtN (aliasFreq f (coneGap e)) 1 ++ " c/d", coralC)
    nS = 16 :: Int
    d = coneGap ecc
    wide = i2d nS * d
    fa = aliasFreq f d
    ny = nyquist5 ecc
    yg = y0 + sz + 90
    g = G 60 yg (min 680 (envW env * 0.55)) (max 100 (envH env - yg - 90)) 0 wide (-0.12) 1.12
    xs = [ wide * i2d i / 640 | i <- [0 .. 640 :: Int] ]
    gr = let x = gx g + gw g + 70 in G x yg (max 220 (envW env - x - 40)) (max 80 (gh g - 70)) 0 20 0 62

event :: Env -> Event -> World -> IO World
event env ev w0 = case keyOf ev of
  Just KL -> pure w { wEcc = max 0 (wEcc w - 1) }
  Just KR -> pure w { wEcc = min 20 (wEcc w + 1) }
  Just KU -> pure (repaint w { wTilt = wTilt w + pi / 24 })
  Just KD -> pure (repaint w { wTilt = wTilt w - pi / 24 })
  Just (KC 'j') -> pure (repaint w { wJit = not (wJit w) })
  Just (KC 's') -> saveSvg "photoreceptor_mosaic" env (draw env w) >> pure w
  _ -> pure w
  where w = w0 { wSeen = wSeen w0 || isMotion ev }

-- ---------- やってみよう ----------
-- 1. マウスを右へ動かして縞を細かくしよう。3 つの窓のうち、どこから先に縞がこわれる？
-- 2. J で並びをきれいな格子にすると、にせの縞はどう見える？ 本物の網膜の乱れた並びには、どんな得がある？
-- 3. ← → で場所を変え、左下の点とサンゴ色の線を見よう。限界のちょうど 2 倍の細かさでは、何が見える？
-- 4. ★ e2Deg を 1 にすると、限界のグラフはどう変わる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("中心窩の間隔 1/120° では、限界はちょうど 60 本/°。10° の場所では 1/5 の 12 本/°", near9 (nyquist5 0) 60 && near9 (nyquist5 10) 12)
  , ("限界は、中心から離れるほど低くなる", and [ nyquist5 (e + 1) < nyquist5 e | e <- [0 .. 19] ])
  , ("限界をこえた縞と、予想した「にせの縞」は、錐体の位置ではまったく同じ値（あいだの位置ではちがう）", same && diff > 0.5)
  , ("取り込んだ点からさがした細かさ：33 本/° は " ++ fmtN e1 1 ++ " 本/° に化け（予想 " ++ fmtN (aliasFreq 33 d) 1 ++ "）、12 本/° は正しい", near e1 (aliasFreq 33 d) 0.2 && e1 < nyquist5 5 && near e2 12 0.2)
  , ("見かけの細かさはいつも限界以下。限界より下の縞は変わらない", and [ a <= nyquist5 5 + 1e-9 && (f >= nyquist5 5 || near9 a f) | f <- upTo 0.5 0.5 60, let a = aliasFreq f d ])
  , ("細かさが 1/d ちょうどだと、縞は消えて一様に見える", near9 (aliasFreq (1 / d) d) 0 && near9 (grating5 (7 * d) 0 (1 / d) 0) 1) ]
  where
    d = coneGap 5
    at2 k f = grating5 (k * d) 0 f 0
    same = and [ near9 (at2 (i2d k) f) (at2 (i2d k) (aliasFreq f d)) | f <- [25, 33, 41, 57], k <- [0 .. 59 :: Int] ]
    diff = maximum [ abs (at2 (i2d k + 0.5) 33 - at2 (i2d k + 0.5) (aliasFreq 33 d)) | k <- [0 .. 59 :: Int] ]
    -- 241 通りの細かさの波とくらべて、いちばん合うもの
    fq q = i2d q / 240 * nyquist5 5
    est f = fq (argMaxV (U.generate 241 (power (U.generate 200 (\k -> at2 (i2d k) f - 0.5)))))
    power v q = let part wv = U.sum (U.imap (\k x -> x * wv (2 * pi * fq q * i2d k * d)) v) in part cos ^ (2 :: Int) + part sin ^ (2 :: Int)
    e1 = est 33
    e2 = est 12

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

ceilI :: Double -> Int
ceilI v = ceiling (clampv v (-1e15) 1e15)

-- JavaScript の Math.round（.5 は大きいほうへ）
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

-- いちばん大きい値の番号（同点なら小さい番号）
argMaxV :: U.Vector Double -> Int
argMaxV v = if U.null v then 0 else U.maxIndexBy (\a b -> if a < b then LT else GT) v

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
