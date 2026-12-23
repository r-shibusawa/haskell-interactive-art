-- ============================================
-- 03 フィルタ補正逆投影 ─ 塗り戻す前に、投影にランプフィルタ（周波数に比例して強める）をかけると、02 のぼけが消える。
-- 1/r のぼけは、周波数の世界では「1/周波数」をかけたことにあたる。だから、周波数をかけ直せば元にもどる。
-- フィルタ後の投影にはマイナスの所ができる：塗り戻したとき、よけいな明るさを打ち消す役目をする。
-- F フィルタ（なし／ランプ／ランプ + ハン窓）　↑↓ 角度の数　スペース 止める／進める　D 差の絵　R 最初から　S 保存
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST)
import Data.List (foldl')
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

nList03 :: [Int]                              -- ★ 角度の数の選びかた
nList03 = [6, 12, 24, 45, 90, 180]

nG, nS :: Int                                 -- 断面 128 × 128、検出器 128 個
nG = 128
nS = 128

ds03 :: Double                                -- 検出器 1 つのはば
ds03 = 2 / i2d nS

ramp03, hann03 :: Vec
ramp03 = rampKernel nS ds03
hann03 = hannKernel nS ds03

kernelOf :: Int -> Maybe Vec                  -- 0 フィルタなし、1 ランプ、2 ランプ + ハン窓
kernelOf k = if k == 1 then Just ramp03 else if k == 2 then Just hann03 else Nothing

true03 :: Vec                                 -- もとの断面
true03 = rasterEll headModel nG 3

pTrue03 :: Double -> Picture                  -- 本当の断面の絵（white = 白にする値）
pTrue03 white = grayPic nG nG 0 white true03

gainOf :: Vec -> Double -> Double             -- 周波数 f での強め方（たたみこみの核のフーリエ変換）
gainOf h f = U.ifoldl' (\s k v -> if k == 0 then s else s + 2 * v * cos (2 * pi * f * i2d k * ds03)) (ix h 0) h * ds03

gains03 :: [(Int, [(Double, Double)])]        -- グラフ用：2 つのフィルタの強め方
gains03 = [ (k, forceList [ (u, max 0 (gainOf h u)) | u <- map i2d [0 .. 32 :: Int] ]) | (k, h) <- [(1, ramp03), (2, hann03)] ]

data World = World
  { wNi, wKind, wDone :: !Int, wAcc :: !Double, wRun, wDiff :: !Bool
  , wRows, wFilt :: !(V.Vector Vec)           -- 投影と、フィルタ後の投影
  , wPlain, wFbp :: !Vec                      -- 塗り戻し中の絵（フィルタなし・あり）
  , wErrs :: [(Double, Double)]               -- (塗り戻した角度の数, 誤差)。新しい順
  , wPicA, wPicB :: !Picture
  , wWhite :: !Double, wPicT :: !Picture }

restart :: World -> World
restart w = repaint w { wRows = rows, wFilt = V.map (\r -> maybe r (\h -> filterRow r h ds03) (kernelOf (wKind w))) rows
                      , wPlain = zero, wFbp = zero, wDone = 0, wAcc = 0, wErrs = [] }
  where
    rows = V.fromList (sinoAll headModel (at' nList03 (wNi w) 90) nS)
    zero = U.replicate (nG * nG) 0

repaint :: World -> World                     -- 絵を作り直す
repaint w = w { wPicA = grayPic nG nG 0 top (wPlain w), wPicB = picB }
  where
    top = topV 1e-9 (wPlain w)
    picB | wDiff w = diffPic nG nG 0.15 (U.zipWith (-) (wFbp w) true03)
         | wKind w > 0 = grayPic nG nG 0 0.5 (wFbp w)
         | otherwise = grayPic nG nG 0 top (wFbp w)

start03 :: World
start03 = restart (World 4 1 0 0 True False V.empty V.empty U.empty U.empty [] Blank Blank 0.5 (pTrue03 0.5))

main :: IO ()
main = runSketch (sketch "102-03 Filtered backprojection" start03)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure start03
  , skStep  = \_ dt w -> pure (if wRun w then advance (secs dt) w else w)
  , skDraw  = draw
  , skEvent = event }

advance :: Double -> World -> World           -- 全部で約 3.5 秒。1 コマに 4 つの角度まで
advance dt w0
  | wDone w == wDone w0 = w
  | otherwise = repaint w { wErrs = (i2d (wDone w), errDisk (wFbp w) true03 nG 0.95) : wErrs w }
  where
    nA = V.length (wRows w0)
    w = go (4 :: Int) w0 { wAcc = wAcc w0 + i2d nA / 3.5 * dt }
    go !k q = if k > 0 && wAcc q >= 1 then go (k - 1) (addOne q) { wAcc = wAcc q - 1 } else q

addOne :: World -> World                      -- 1 つの角度ぶんを塗り戻す
addOne w = case (wRows w V.!? wDone w, wFilt w V.!? wDone w) of
  (Just r, Just f) -> let nA = i2d (V.length (wRows w))
                          th = pi * i2d (wDone w) / nA
                      in w { wPlain = smearRow nG r th (pi / nA) (wPlain w), wFbp = smearRow nG f th (pi / nA) (wFbp w), wDone = wDone w + 1 }
  _ -> w

-- 保存の前に、絵を作り直す（SVG に入れる画素の記録は、古いものから消えるため）
fresh :: World -> World
fresh w = (repaint w) { wPicT = pTrue03 (wWhite w) }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Filtered backprojection (FBP): apply a ramp filter, then smear back"
      "F: filter (none / ramp / ramp + Hann)   up/down: number of angles   space: pause   D: difference   R: restart   S: save"
  , putPic (wPicT w) nG nG (px 0) y0 sz sz
  , putPic (wPicA w) nG nG (px 1) y0 sz sz
  , putPic (wPicB w) nG nG (px 2) y0 sz sz
  , note "original slice" (px 0) (y0 - 10) inkC
  , note "backprojection, no filter (blurred)" (px 1) (y0 - 10) inkC
  , note (if wDiff w then "reconstruction - original (+-0.15/cm)" else "filter: " ++ at' ["none", "ramp", "ramp + Hann window"] kind "") (px 2) (y0 - 10) ambC
  , tagNote ("angle " ++ show (wDone w) ++ " / " ++ show nA) (px 2 + 14) (y0 + sz - 14) ambC
  -- 下左：投影とフィルタ後
  , plotAxes g1 "detector position (cm)" "projection now (max = 1)" [-10, 0, 10] [-1, 0, 1]
  , hLine g1 (col lineC) 1 0
  , drawCurve g1 dimC 1.5 xs (U.map (/ topV 1e-9 r) r)
  , drawCurve g1 ambC 2 xs (U.map (/ topV 1e-9 (U.map abs f)) f)
  , legend (gx g1 + gw g1 * 0.3) (gy g1 + gh g1 - 46) [(dimC, "measured"), (ambC, "filtered")]
  -- 下中：フィルタの周波数特性
  , plotAxes g2 "frequency (waves per 10 cm)" "gain of the filter" [0, 8, 16, 24, 32] [0, 16, 32]
  , Pictures [ curveXY g2 (if on then ambC else dimC) (if on then 3 else 1.2) c | (k, c) <- gains03, let on = k == kind ]
  , note "ramp" (gX g2 14) (gY g2 22) (if kind == 1 then ambC else dimC)
  , note "with Hann" (gX g2 21) (gY g2 8) (if kind == 2 then ambC else dimC)
  -- 下右：誤差
  , plotAxes g3 "angles smeared back" "RMS error from the original (1/cm)" [0, i2d nA / 2, i2d nA] [0, 0.1, 0.2]
  , if kind > 0 then curveXY g3 iceC 2.5 (reverse (wErrs w)) else Blank
  , if kind > 0 then note ("error " ++ fmtN (snd (headOr (0, 0) (wErrs w))) 3 ++ (if wDone w == nA then " (done)" else "")) (gx g3 + 12) (gy g3 + gh g3 - 14) iceC
    else notes (gx g3 + 12) (gy g3 + gh g3 - 34) 20 dimC ["no filter: other units,", "so no comparison"]
  , drawSelfTest env selfTest ]
  where
    kind = wKind w
    nA = V.length (wRows w)
    sz = min 340 (min ((envW env - 160) / 3) (envH env - 440))
    y0 = 130
    px k = 40 + k * (sz + 40)
    top = y0 + sz + 56
    h = max 110 (envH env - top - 90)
    w3 = (envW env - 260) / 3
    now v = maybe (U.replicate nS 0) id (v V.!? max 0 (wDone w - 1))
    r = now (wRows w)
    f = now (wFilt w)
    xs = [ cellX nS j * cmPer | j <- [0 .. nS - 1] ]
    g1 = G 70 top w3 h (-cmPer) cmPer (-1) 1
    g2 = G (70 + w3 + 60) top w3 h 0 32 0 34
    g3 = G (70 + 2 * (w3 + 60)) top w3 h 0 (i2d nA) 0 0.25

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just (KC 'f') -> let k = (wKind w + 1) `mod` 3 in pure (restart w { wKind = k, wDiff = wDiff w && k > 0 })
  Just KU -> pure (restart w { wNi = min (length nList03 - 1) (wNi w + 1) })
  Just KD -> pure (restart w { wNi = max 0 (wNi w - 1) })
  Just (KC ' ') -> pure w { wRun = not (wRun w) }
  Just (KC 'd') | wKind w > 0 -> pure (repaint w { wDiff = not (wDiff w) })
  Just (KC 'r') -> pure start03
  Just (KC 's') -> saveSvg "fbp" env (draw env (fresh w)) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. F でフィルタなしとランプを切りかえよう。中の部品の境目はどう変わる？
-- 2. 角度の数を 6 → 180 と増やそう。誤差はどこまで減る？ 途中からあまり減らないのはなぜ？（マスと検出器の細かさの限界）
-- 3. フィルタ後の投影のマイナスは、絵のどこに効いている？
-- 4. ★ rampKernel の 1 / (4 * ds * ds) を 0.9 倍にすると、絵の明るさはどうなる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("円の中心の μ = 0.2 を 5 % 以内で復元（90 の角度：" ++ fmtN c 4 ++ "）。外側はほぼ 0（" ++ fmtN o 4 ++ "）", abs (c - 0.2) < 0.01 && abs o < 0.01)
  , ("頭の模型の誤差は、角度を 12 → 90 に増やすと減る（" ++ fmtN e12 3 ++ " → " ++ fmtN e90 3 ++ "、半分以下）", e90 < 0.5 * e12 && e90 > 0)
  , ("ランプフィルタの強め方は周波数に比例する（4〜28 で ±3 %）、周波数 0 はほぼ 0（" ++ fmtN (gainOf ramp03 0) 2 ++ "）"
    , and [ abs (gainOf ramp03 u - u) <= 0.03 * u | u <- [4, 8, 12, 16, 20, 24, 28] ] && abs (gainOf ramp03 0) < 0.1)
  , ("ハン窓つきは、高い周波数をおさえる（周波数 28 でランプの 1/5 以下、2 ではほぼ同じ）", gainOf hann03 28 < 0.2 * gainOf ramp03 28 && abs (gainOf hann03 2 - gainOf ramp03 2) < 0.1)
  , ("フィルタ後の投影は、物の中でプラス、外でマイナス", ix fr 64 > 0 && ix fr 20 < 0 && ix fr 108 < 0)
  , ("μ を 3 倍にすると、フィルタ後の投影も 3 倍（線形、1e-9）", U.length r3 == nS && U.and (U.zipWith (\a b -> near a (3 * b) 1e-9) r3 r1)) ]
  where
    n = 64
    disk = [roundEll 0 0 0.3 0.2]
    f = reconAll (sinoAll disk 90 nS) n (Just ramp03)
    c = ix f (32 * n + 32)
    o = ix f (32 * n + 51)
    t = rasterEll headModel n 3
    err nA = errDisk (reconAll (sinoAll headModel nA nS) n (Just ramp03)) t n 0.95
    e12 = err 12
    e90 = err 90
    fr = filterRow (sinoRow disk 0 nS) ramp03 ds03
    r1 = filterRow (sinoRow headModel 0.5 nS) ramp03 ds03
    r3 = filterRow (sinoRow [ e { eMu = eMu e * 3 } | e <- headModel ] 0.5 nS) ramp03 ds03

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

ceilI :: Double -> Int
ceilI v = ceiling (clampv v (-1e15) 1e15)

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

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

secs :: Float -> Double                       -- 1 フレームの長さ（使いすぎないよう 0.05 秒まで）
secs dt = clampv (realToFrac dt) 0 0.05

topV :: Double -> Vec -> Double               -- 配列の最大（lo より小さければ lo）
topV = U.foldl' max

-- ---- 数の列 → 白黒の絵（w × h のマス、0 行目が上。色は作るときに 1 回だけ計算し、できた絵を使い回す）
-- a の値 lo → 黒、hi → 青白い白
grayPic :: Int -> Int -> Double -> Double -> Vec -> Picture
grayPic w h lo hi a = pixelImage w h 1 (\i j -> let v = clampv ((ix a (j * w + i) - lo) * k) 0 255 in (w8 (v * 0.95), w8 (v * 0.985), w8 v))
  where k = 255 / (if hi == lo then 1 else hi - lo)

-- 差の絵：プラスは こはく色、マイナスは 青、0 は黒（±m で一杯）
diffPic :: Int -> Int -> Double -> Vec -> Picture
diffPic w h m a = pixelImage w h 1 pixel
  where
    pixel i j = let t = clampv (ix a (j * w + i) / m) (-1) 1
                    q = abs t
                in if t > 0 then (w8 (q * 255), w8 (q * 180), w8 (q * 80)) else (w8 (q * 80), w8 (q * 150), w8 (q * 255))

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

sinoAll :: [Ell] -> Int -> Int -> [Vec]       -- 角度 nA 個（0〜180° を等分）ぶん
sinoAll es nA nS = forceList [ sinoRow es ((pi * i2d k) / i2d nA) nS | k <- [0 .. nA - 1] ]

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
-- ランプフィルタ（|周波数| に比例）を位置の世界で書いたもの：0 番目 1/(4ds²)、奇数 −1/(π²k²ds²)、偶数 0
rampKernel :: Int -> Double -> Vec
rampKernel n ds = U.generate n (\k -> if k == 0 then 1 / (4 * ds * ds) else if odd k then -1 / (pi * pi * i2d k * i2d k * ds * ds) else 0)

hannKernel :: Int -> Double -> Vec            -- ランプ × ハン窓（高い周波数をおさえる）
hannKernel n ds = U.generate n (\k -> 0.5 * ix h k + 0.25 * (ix h (abs (k - 1)) + ix h (k + 1)))
  where h = rampKernel (n + 1) ds

filterRow :: Vec -> Vec -> Double -> Vec      -- たたみこみ
filterRow row h ds = U.generate n (\i -> go i 0 0 * ds)
  where
    n = U.length row
    go !i !j !s | j >= n = s
                | otherwise = go i (j + 1) (s + U.unsafeIndex row j * U.unsafeIndex h (abs (i - j)))

-- 塗り戻し：各マスに、そのマスを通った線の値（となりの検出器と直線で補間）× wt を足す
smearOn :: M.MVector s Double -> Int -> Vec -> Double -> Double -> ST s ()
smearOn img n row th wt = goY 0
  where
    nS = U.length row
    !c = cos th
    !s = sin th
    !k = i2d nS / 2
    !dx = 2 / i2d n
    !du = dx * c * k
    goY !j = when (j < n) $ do
      let y = 1 - (i2d j + 0.5) * dx
      goX (j * n) (j * n + n) (((0.5 * dx - 1) * c + y * s + 1) * k - 0.5)
      goY (j + 1)
    goX !p !end !u = when (p < end) $ do
      let q = if u < 0 then -1 else truncate u :: Int
      when (q >= 0 && q < nS - 1) $ do
        let f = u - i2d q
        v <- M.unsafeRead img p
        M.unsafeWrite img p (v + wt * (U.unsafeIndex row q * (1 - f) + U.unsafeIndex row (q + 1) * f))
      goX (p + 1) end (u + du)

smearRow :: Int -> Vec -> Double -> Double -> Vec -> Vec
smearRow n row th wt = U.modify (\m -> smearOn m n row th wt)

-- 投影の組（角度は 0〜π を等分）→ n × n の断面。フィルタ h がなければ、そのまま塗り戻す
reconAll :: [Vec] -> Int -> Maybe Vec -> Vec
reconAll rows n h = U.create $ do
  img <- M.replicate (n * n) 0
  let nA = length rows
  forM_ (zip [0 :: Int ..] rows) $ \(k, r) ->
    smearOn img n (maybe r (\q -> filterRow r q (2 / i2d (U.length r))) h) ((pi * i2d k) / i2d nA) (pi / i2d nA)
  pure img

cellX, cellY :: Int -> Int -> Double          -- n マスのうち i 番目（右へ）・j 番目（下へ）の中心の座標
cellX n i = ((i2d i + 0.5) / i2d n) * 2 - 1
cellY n j = 1 - ((i2d j + 0.5) / i2d n) * 2

-- keep x y が真のマスだけでの、2 乗平均の誤差（RMS）
errWhere :: (Double -> Double -> Bool) -> Int -> Vec -> Vec -> Double
errWhere keep n a b = go 0 0 (0 :: Int)
  where
    go !k !s !c
      | k >= n * n = if c > 0 then sqrt (s / i2d c) else 0
      | keep (cellX n (k `rem` n)) (cellY n (k `quot` n)) = let d = ix a k - ix b k in go (k + 1) (s + d * d) (c + 1)
      | otherwise = go (k + 1) s c

errDisk :: Vec -> Vec -> Int -> Double -> Double   -- 半径 r の円の中での誤差
errDisk a b n r = errWhere (\x y -> x * x + y * y < r * r) n a b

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
