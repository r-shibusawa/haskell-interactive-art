-- ============================================
-- 04 投影切断面定理 ─ 断面を角度 θ から透かした投影の「1 次元フーリエ変換」は、
-- 断面の「2 次元フーリエ変換」を、中心を通る角度 θ の直線で切った値と同じになる。
-- だから、角度を変えて測ることは、周波数の世界を直線で 1 本ずつ埋めていくこと。全部埋まれば、逆変換で断面にもどせる。
-- 右のグラフ：線 = 断面の 2 次元フーリエ変換（だ円の閉じた式、ベッセル関数 J1）、点 = 投影の FFT。2 つは重なる
-- （フーリエ変換そのものの話は series5 へ）
-- ← → 角度　スペース 回す／止める　1 円　2 円 2 つ　3 頭の模型　C 埋めた線を消す　R 最初から　S 保存
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.&.))
import Data.Fixed (mod')
import Data.List (foldl')
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

nS, nG, nLine :: Int
nS = 128                                      -- 検出器 128 個（−1〜1）
nG = 128                                      -- 断面のマス
nLine = 36                                    -- ★ 1 周（180°）で埋める直線の数

kMax :: Double                                -- 表示する周波数は 16 まで（座標 1 = 10 cm あたりの波の数）
kMax = 16

shapeOf :: Int -> [Ell]                       -- 1 円、2 円 2 つ、3 頭の模型
shapeOf k = case k of
  1 -> [roundEll 0 0 0.3 0.4]
  2 -> [roundEll (-0.35) 0 0.12 0.5, roundEll 0.35 0 0.12 0.5]
  _ -> headModel

data World = World
  { wShape :: !Int, wTh :: !Double, wRun :: !Bool, wSeen :: [Int]   -- wSeen = 埋めた直線の番号
  , wBody, wFreq :: !Picture }

restart :: World -> World
restart w = w { wSeen = [], wBody = grayPic nG nG 0 0.5 im, wFreq = grayPic 64 64 (-4) 0 (U.generate 4096 size) }
  where
    im = rasterEll (shapeOf (wShape w)) nG 3
    (re, ii) = fft2d False nG im (U.replicate (nG * nG) 0)      -- 絵のマスから計算した 2 次元 FFT（大きさの対数を表示）
    size p = let (j, i) = p `quotRem` 64
                 u = (i - 32 + nG) `mod` nG
                 v = (32 - j + nG) `mod` nG                     -- たての周波数は上がプラス（絵の行は下向きなので、符号を逆に）
                 q = ((nG - v) `mod` nG) * nG + u
             in log10 (1e-5 + hypot (ix re q) (ix ii q) * 4 / i2d (nG * nG))

-- ---- 式
besJ1 :: Double -> Double                     -- ベッセル関数 J1（有理式の近似、誤差 1e-7 くらい）
besJ1 x
  | a < 8 = let y = x * x
            in x * (72362614232 + y * (-7895059235 + y * (242396853.1 + y * (-2972611.439 + y * (15704.4826 + y * (-30.16036606))))))
               / (144725228442 + y * (2300535178 + y * (18583304.74 + y * (99447.43394 + y * (376.9991397 + y)))))
  | x < 0 = negate far
  | otherwise = far
  where
    a = abs x
    z = 8 / a
    xx = a - 2.356194491
    y2 = z * z
    far = sqrt (0.636619772 / a) * (cos xx * (1 + y2 * (0.00183105 + y2 * (-0.00003516396496 + y2 * (0.000002457520174 + y2 * (-0.000000240337019)))))
          - z * sin xx * (0.04687499995 + y2 * (-0.0002002690873 + y2 * (0.000008449199096 + y2 * (-0.00000088228987 + y2 * 0.000000105787412)))))

-- だ円の 2 次元フーリエ変換（閉じた式）：μ·a·b·J1(2πq)/q、中心のずれは位相になる
exactFt :: [Ell] -> Double -> Double -> (Double, Double)
exactFt es kx ky = foldl' add (0, 0) es
  where
    add (!re, !im) e =
      let c = cos (ePhi e)
          s = sin (ePhi e)
          q = hypot (eA e * (kx * c + ky * s)) (eB e * (negate kx * s + ky * c))
          m = eMu e * eA e * eB e * (if q < 1e-9 then pi else besJ1 (2 * pi * q) / q)
          p = -2 * pi * (kx * eX e + ky * eY e)
      in (re + m * cos p, im + m * sin p)

-- 投影の FFT を、位置と幅をそろえた「フーリエ変換」に直す。m 番目の周波数は m / 2（検出器の幅の平均の影響 sinc も割って直す）
rowFt :: Vec -> [(Double, Double)]
rowFt row = [ fixUp m | m <- [0 .. n `div` 4 - 1] ]
  where
    n = U.length row
    ds = 2 / i2d n
    (re, im) = fftRun False row (U.replicate n 0)
    fixUp m =
      let k = i2d m / 2
          p = -2 * pi * k * (ds / 2 - 1)
          sc = if m > 0 then sin (pi * k * ds) / (pi * k * ds) else 1
          c = cos p * ds / sc
          s = sin p * ds / sc
      in (ix re m * c - ix im m * s, ix re m * s + ix im m * c)

gap :: (Double, Double) -> (Double, Double) -> Double   -- 2 つの複素数の差の大きさ
gap (a, b) (c, d) = hypot (a - c) (b - d)

start04 :: World
start04 = restart (World 3 0.35 True [] Blank Blank)

main :: IO ()
main = runSketch (sketch "102-04 Fourier slice theorem" start04)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure start04
  , skStep  = \_ dt w -> pure (advance (secs dt) w)
  , skDraw  = draw
  , skEvent = event }

advance :: Double -> World -> World
advance dt w = w { wTh = th, wSeen = if k `elem` wSeen w then wSeen w else k : wSeen w }
  where
    th = if wRun w then (wTh w + 0.35 * dt) `mod'` pi else wTh w
    !k = floorI (th / pi * i2d nLine)

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Fourier slice theorem: FFT of a projection = a slice of the 2D Fourier transform"
      "left/right: angle   space: turn / stop   1: disk   2: two disks   3: head model   C: clear lines   R: restart   S: save"
  , putPic (wBody w) nG nG x1 y0 sz sz
  , note "slice (X-rays: amber lines)" x1 (y0 - 10) inkC
  , Color (colA 130 ambC) (Pictures [ lineW 1 (cx + u * c + h * s, cy - u * s + h * c) (cx + u * c - h * s, cy - u * s - h * c)
                                    | q <- [-5 .. 5 :: Int], let u = i2f q / 5.5 * r, let h = sqrt (max 0 (r * r - u * u)) ])
  , Color (col mintC) (arrowLine 2.5 12 (cx - r * c, cy + r * s) (cx + r * c, cy - r * s))
  , noteS 16 "s" (cx + r * c * 0.84 + 16 * s - 5) (cy - r * s * 0.84 + 16 * c + 5) mintC
  -- 周波数の世界
  , putPic (wFreq w) 64 64 x2 y0 sz sz
  , note "2D Fourier transform (log size)" x2 (y0 - 10) inkC
  , Color (colA 90 mintC) (Pictures [ through 1 (realToFrac ((i2d q + 0.5) * pi / i2d nLine)) | q <- wSeen w ])
  , Color (col ambC) (through 3 t)
  , tagNote ("lines filled " ++ show (length (wSeen w)) ++ " / " ++ show nLine) (x2 + 14) (y0 + sz - 14) mintC
  -- 右：説明
  , noteS 18 ("theta = " ++ fmtN (th * 180 / pi) 0 ++ " deg") tx (y0 + 16) ambC
  , notes tx (y0 + 50) 24 inkC
      [ "1. measure a projection of the slice"
      , "2. take its FFT (dots below)"
      , "3. the same as the 2D transform on the"
      , "   amber line (curve below)" ]
  , noteS 15 ("largest gap: " ++ fmtN (worst / f0 * 100) 2 ++ " % of the value at 0") tx (y0 + 160) iceC
  , notes tx (y0 + 196) 21 dimC
      [ "the lines crowd near the centre and leave"
      , "wide gaps outside: so high frequencies"
      , "must be boosted = the ramp filter of 03" ]
  -- 下：投影と、フーリエ変換の比べ
  , plotAxes g1 "detector position s (cm)" "projection" [-10, 0, 10] [0, gy1 g1]
  , drawCurve g1 mintC 2 [ cellX nS j * cmPer | j <- [0 .. nS - 1] ] (U.map (* cmPer) row)
  , plotAxes g2 "frequency (waves per 10 cm)" "real part of the Fourier transform" [0, 4, 8, 12, 16] [0]
  , hLine g2 (col lineC) 1 0
  , curveXY g2 ambC 2 [ (u, fst (exactFt es (u * cd) (u * sd))) | u <- map (* 0.08) (map i2d [0 .. floorI (kMax / 0.08) :: Int]) ]
  , Pictures [ dotAt g2 iceC 7 (i2d m / 2) re | (m, (re, _)) <- zip [0 :: Int ..] ft ]
  , legend (gx g2 + gw g2 - 330) (gy g2 + 18) [(ambC, "slice of the 2D transform"), (iceC, "FFT of the projection")]
  , drawSelfTest env selfTest ]
  where
    es = shapeOf (wShape w)
    th = wTh w
    t = d2f th
    (c, s) = (cos t, sin t)
    (cd, sd) = (cos th, sin th)
    sz = min 330 (min ((envW env - 180) / 3) (envH env - 440))
    y0 = 128
    x1 = 50
    x2 = x1 + sz + 60
    r = sz / 2
    cx = x1 + r
    cy = y0 + r
    fx = x2 + r + sz / 128
    fy = y0 + r + sz / 128
    through sw a = lineW sw (fx - r * 0.97 * cos a, fy + r * 0.97 * sin a) (fx + r * 0.97 * cos a, fy - r * 0.97 * sin a)
    tx = x2 + sz + 44
    row = sinoRow es th nS
    ft = rowFt row
    f0 = max 1e-9 (abs (fst (headOr (1, 0) ft)))
    worst = foldl' max 0 [ gap v (exactFt es (i2d m / 2 * cd) (i2d m / 2 * sd)) | (m, v) <- zip [0 :: Int ..] ft ]
    top = topV 0.05 row * 1.1
    gt = y0 + sz + 56
    gb = max 110 (envH env - gt - 90)
    g1 = G 80 gt (sz - 30) gb (-cmPer) cmPer 0 (i2d (ceilI (top * cmPer)))
    g2 = G (x2 + 20) gt (envW env - x2 - 80) gb 0 kMax (-0.5 * f0) (f0 * 1.05)

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just (KC ' ') -> pure w { wRun = not (wRun w) }
  Just KR -> pure w { wRun = False, wTh = (wTh w + pi / 36) `mod'` pi }
  Just KL -> pure w { wRun = False, wTh = (wTh w + pi - pi / 36) `mod'` pi }
  Just (KC c) | c >= '1' && c <= '3' -> pure (restart w { wShape = fromEnum c - 48 })
  Just (KC 'c') -> pure w { wSeen = [] }
  Just (KC 'r') -> pure start04
  Just (KC 's') -> saveSvg "fourier_slice" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 2 の「円 2 つ」で、θ = 0° と 90° の切り口をくらべよう。波うち方がちがうのはなぜ？
-- 2. 1 の「円」では、角度を変えても切り口が変わらない。なぜ？
-- 3. 回しながら、埋めた直線の外側のすきまを見よう。細かい部品を見分けるには、角度をどれだけ増やせばよい？
-- 4. ★ nLine を 12 にすると、埋まらないすきまはどのくらい残る？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("ベッセル関数 J1 の近似 = 積分の定義 (1/π)∫cos(t − x·sin t)dt（0〜60、誤差 < 1e-6）", and [ abs (besJ1 x - byIntegral x) < 1e-6 | x <- takeWhile (<= 60) (iterate (+ 0.7) 0) ] && besJ1 1 > 0.4)
  , ("円：投影の FFT = 2 次元フーリエ変換の切り口（J1 の式）。差は周波数 0 の値の " ++ fmtN (d * 100) 2 ++ " %（1 % 未満）", d < 0.01)
  , ("頭の模型でも、3 つの角度で差は " ++ fmtN (h * 100) 2 ++ " %（1 % 未満）", h < 0.01 && h > 0)
  , ("周波数 0 の値 = 断面の合計（投影の面積）", near (fst (exactFt headModel 0 0)) total 1e-9 && near (fst (headOr (0, 0) (rowFt (sinoRow headModel 1 nS)))) total 1e-9)
  , ("マスの絵でも成り立つ：たてに足した列の FFT = 2 次元 FFT の 0 行目（1e-9）", and [ gap (ix cr i, ix ci i) (ix re i, ix ii i) < 1e-9 | i <- [0 .. n - 1] ] && abs (ix cr 1) > 0.01)
  , ("実数の絵なので、反対側の周波数は複素共役（実部が同じ、虚部が逆）", let { (a, b) = exactFt headModel 3 2; (p, q) = exactFt headModel (-3) (-2) } in near a p 1e-12 && near b (negate q) 1e-12) ]
  where
    byIntegral x = sum' [ (if i == 0 || i == 400 then 0.5 else 1) * cos (t - x * sin t) | i <- [0 .. 400 :: Int], let t = pi * i2d i / 400 ] / 400
    cmp es th = let f = rowFt (sinoRow es th nS)
                in foldl' max 0 [ gap v (exactFt es (i2d m / 2 * cos th) (i2d m / 2 * sin th)) | (m, v) <- zip [0 .. 23 :: Int] f ] / abs (fst (headOr (1, 0) f))
    d = foldl' max 0 (map (cmp [roundEll 0.2 (-0.1) 0.3 0.4]) [0, 0.6, 1.9])
    h = foldl' max 0 (map (cmp headModel) [0.2, 1.3, 2.5])
    total = sum' [ pi * eA e * eB e * eMu e | e <- headModel ]
    n = 32
    im = rasterEll headModel n 2
    (re, ii) = fft2d False n im (U.replicate (n * n) 0)
    (cr, ci) = fftRun False (U.generate n (\i -> sum' [ ix im (j * n + i) | j <- [0 .. n - 1] ])) (U.replicate n 0)

-- ==================================================
-- ここから下は「画像をつくる道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（読影室：炭色の部屋、青白い画像の光、こはく色の印）
type Vec = U.Vector Double                    -- 信号や数の列

type RGB = (Float, Float, Float)

bgC :: RGB
bgC = (22, 24, 28)                            -- 背景（炭色）

inkC :: RGB
inkC = (238, 236, 228)                        -- 文字（オフホワイト）

iceC :: RGB
iceC = (158, 204, 240)                        -- 青白い

ambC :: RGB
ambC = (255, 186, 92)                         -- こはく色

mintC :: RGB
mintC = (140, 220, 176)

okC :: RGB
okC = (112, 214, 152)

badC :: RGB
badC = (255, 112, 112)

dimC :: RGB
dimC = (160, 168, 182)

panelC :: RGB
panelC = (33, 37, 44)

lineC :: RGB
lineC = (78, 86, 100)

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

log10 :: Double -> Double
log10 v = logBase 10 v

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

-- 配列の i 番目（なければ 0）
ix :: U.Vector Double -> Int -> Double
ix v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

-- リストの要素を全部、今すぐ計算する
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs

-- 数を書く（小数 d 桁。"-0.00" は "0.00" に）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "-∞"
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

sum' :: [Double] -> Double                    -- 前から順に足す
sum' = foldl' (+) 0

secs :: Float -> Double                       -- 1 フレームの長さ（使いすぎないよう 0.05 秒まで）
secs dt = clampv (realToFrac dt) 0 0.05

topV :: Double -> Vec -> Double               -- 配列の最大（lo より小さければ lo）
topV = U.foldl' max

-- ---- 数の列 → 白黒の絵（w × h のマス、0 行目が上。色は作るときに 1 回だけ計算し、できた絵を使い回す）
-- a の値 lo → 黒、hi → 青白い白
grayPic :: Int -> Int -> Double -> Double -> Vec -> Picture
grayPic w h lo hi a = pixelImage w h 1 (\i j -> let v = clampv ((ix a (j * w + i) - lo) * k) 0 255 in (w8 (v * 0.95), w8 (v * 0.985), w8 v))
  where k = 255 / (if hi == lo then 1 else hi - lo)

-- w × h の絵を、左上 (x, y)、大きさ bw × bh に、枠をつけて置く
putPic :: Picture -> Int -> Int -> Float -> Float -> Float -> Float -> Picture
putPic pic w h x y bw bh = Pictures [imageTL x y bw bh w h pic, Color (col lineC) (frameTL 1 x y bw bh)]

-- ---- 断面の模型：だ円を重ねたもの（自作の形と値。本物の体のデータではない）
-- 座標は −1〜1（1 = 10 cm、たては上がプラス）。中心 (eX, eY)、2 つの半径 eA・eB、傾き ePhi [rad]、足す弱まり方 eMu = μ [1/cm]
data Ell = Ell { eX, eY, eA, eB, ePhi, eMu :: !Double }

cmPer :: Double                               -- 座標の 1 が何 cm か
cmPer = 10

headModel :: [Ell]                            -- 頭のような形：骨の輪の中に、水に近い中身と、いくつかの部品
headModel =
  [ Ell 0 0 0.68 0.86 0 0.5, Ell 0 0 0.6 0.78 0 (-0.3)
  , Ell 0.23 0.26 0.17 0.17 0 0.1, Ell (-0.24) 0.14 0.12 0.3 0.5 (-0.1)
  , Ell 0.08 (-0.2) 0.24 0.08 0.25 (-0.07)
  , Ell (-0.2) (-0.48) 0.06 0.06 0 0.12, Ell 0.01 (-0.52) 0.045 0.045 0 0.12, Ell 0.18 (-0.48) 0.03 0.03 0 0.12 ]

roundEll :: Double -> Double -> Double -> Double -> Ell   -- 円：中心 (x, y)、半径 r、μ
roundEll x y r m = Ell x y r r 0 m

insideCS :: Ell -> Double -> Double -> Double -> Double -> Bool   -- cos・sin を先に計算しておく形
insideCS e c s x y =
  let u = ((x - eX e) * c + (y - eY e) * s) / eA e
      v = (negate (x - eX e) * s + (y - eY e) * c) / eB e
  in u * u + v * v <= 1

-- 幅のある検出器のための積分（√ の積分も閉じた式）。binEll は s0〜s1 の平均
binEdge :: Ell -> Double -> Double -> Double
binEdge e th = \s -> let u = clampv ((s - m) / a) (-1) 1 in asin u + u * sqrt (1 - u * u)
  where
    c = cos (th - ePhi e)
    q = sin (th - ePhi e)
    !a = sqrt (eA e * eA e * c * c + eB e * eB e * q * q)
    !m = eX e * cos th + eY e * sin th

sinoRow :: [Ell] -> Double -> Int -> Vec      -- 1 つの角度の投影（検出器 nS 個、−1〜1）
sinoRow es th nS = foldl' (\o e -> U.zipWith (+) o (one e)) (U.replicate nS 0) es
  where
    ds = 2 / i2d nS
    edge j = -1 + i2d j * ds
    one e = let g = U.generate (nS + 1) (binEdge e th . edge)
            in U.generate nS (\j -> (eMu e * eA e * eB e * (U.unsafeIndex g (j + 1) - U.unsafeIndex g j)) / (edge (j + 1) - edge j))

rasterEll :: [Ell] -> Int -> Int -> Vec       -- 断面を n × n のマスに塗る（1 マスを sub × sub 点の平均で。0 行目が上）
rasterEll es n sub = U.generate (n * n) cell
  where
    parts = forceList [ (e, cos (ePhi e), sin (ePhi e)) | e <- es ]
    mu x y = go 0 parts
      where go !m ps = case ps of
              [] -> m
              ((e, c, s) : rest) -> go (if insideCS e c s x y then m + eMu e else m) rest
    pos i p = (i2d i + (i2d p + 0.5) / i2d sub) / i2d n * 2
    cell k = let (j, i) = k `quotRem` n in loop i j 0 0 0 / i2d (sub * sub)
    loop !i !j !q !p !m
      | q >= sub = m
      | p >= sub = loop i j (q + 1) 0 m
      | otherwise = loop i j q (p + 1) (m + mu (pos i p - 1) (1 - pos j q))

-- ---- 断面を計算する道具（平行な線の CT）。1 つの角度の投影 → ランプフィルタ → 塗り戻し
cellX, cellY :: Int -> Int -> Double          -- n マスのうち i 番目（右へ）・j 番目（下へ）の中心の座標
cellX n i = ((i2d i + 0.5) / i2d n) * 2 - 1
cellY n j = 1 - ((i2d j + 0.5) / i2d n) * 2

-- ---- 高速フーリエ変換（基数 2。長さは 2 のべき）。inv = True で逆変換（1/n つき）
fftOn :: Bool -> M.MVector s Double -> M.MVector s Double -> ST s ()
fftOn inv re im = do
  let n = M.length re
      -- ビットを逆順にした番号へ並べかえる
      reorder !i !j = when (i < n) $ do
        let next bit k = if k .&. bit /= 0 then next (bit `shiftR` 1) (k `xor` bit) else k `xor` bit
            j' = next (n `shiftR` 1) j
        when (i < j') (M.unsafeSwap re i j' >> M.unsafeSwap im i j')
        reorder (i + 1) j'
      -- 長さ len の変換を、半分の長さの変換 2 つから作る
      stage len = when (len <= n) $ do
        let ang = ((if inv then 2 else -2) * pi) / i2d len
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
  when inv $ forM_ [0 .. n - 1] $ \i -> M.unsafeModify re (/ i2d n) i >> M.unsafeModify im (/ i2d n) i

fftRun :: Bool -> Vec -> Vec -> (Vec, Vec)
fftRun inv re0 im0 = runST $ do
  re <- U.thaw re0
  im <- U.thaw im0
  fftOn inv re im
  (,) <$> U.unsafeFreeze re <*> U.unsafeFreeze im

fft2d :: Bool -> Int -> Vec -> Vec -> (Vec, Vec)   -- 2 次元（n × n）：行ごとに 1 次元、つぎに列ごとに 1 次元
fft2d inv n re0 im0 = runST $ do
  re <- U.thaw re0
  im <- U.thaw im0
  a <- M.new n
  b <- M.new n
  let line at0 step = do                      -- at0 から step おきの n 個を取り出し、変換して、もどす
        forM_ [0 .. n - 1] $ \i -> M.unsafeRead re (at0 + i * step) >>= M.unsafeWrite a i
        forM_ [0 .. n - 1] $ \i -> M.unsafeRead im (at0 + i * step) >>= M.unsafeWrite b i
        fftOn inv a b
        forM_ [0 .. n - 1] $ \i -> M.unsafeRead a i >>= M.unsafeWrite re (at0 + i * step)
        forM_ [0 .. n - 1] $ \i -> M.unsafeRead b i >>= M.unsafeWrite im (at0 + i * step)
  forM_ [0 .. n - 1] $ \j -> line (j * n) 1
  forM_ [0 .. n - 1] $ \i -> line i n
  (,) <$> U.unsafeFreeze re <*> U.unsafeFreeze im

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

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

-- 折れ線：xs の位置に ys。長いときは間引いて 700 点まで
drawCurve :: G -> RGB -> Float -> [Double] -> Vec -> Picture
drawCurve g c sw xs ys = curveXY g c sw [ p | (i, p) <- zip [0 :: Int ..] (zip xs (U.toList ys)), i `mod` stride == 0 ]
  where stride = max 1 (ceilI (i2d (U.length ys) / 700))

legend :: Float -> Float -> [(RGB, String)] -> Picture   -- 凡例：[(色, 名前)]
legend x y items = Pictures
  [ Pictures [Color (col c) (lineW 3 (x, yy) (x + 18, yy)), say s (x + 26) (yy + 5) 14 (col inkC)]
  | (k, (c, s)) <- zip [0 ..] items, let yy = y + 20 * i2f k ]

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

-- 絵の上に重ねる文字（うしろに暗い板）
tagNote :: String -> Float -> Float -> RGB -> Picture
tagNote s x y c = Pictures [Color (colA 215 bgC) (rectTL (x - 6) (y - 17) (textW s 14 + 10) 25), note s x y c]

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
