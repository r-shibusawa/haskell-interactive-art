-- ============================================
-- 02 逆投影 ─ 測った値を、X 線が通ってきた線に沿って断面に塗り戻し、角度を変えながら重ねる。
-- たくさんの線が交わるところが明るくなり、もとの形が浮かぶ。でも、線は何もない所も通るので、全体にぼける。
-- 1 つの点を逆投影すると、点からの距離 r に対して 1/r の「にじみ」になる（どんな断面も、これでぼけた絵になる）
-- ↑↓ 角度の数　1 円　2 点　3 頭の模型　スペース 止める／進める　N 1 つだけ進める　R 最初から　S 保存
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

nList02 :: [Int]                              -- ★ 角度の数の選びかた
nList02 = [2, 4, 8, 16, 32, 64, 128]

nG, nS :: Int                                 -- 断面のマス 96 × 96、検出器 128 個
nG = 96
nS = 128

shapeList :: Int -> [Ell]                     -- 1 円、2 点、3 頭の模型
shapeList k = case k of
  1 -> [roundEll 0 0 0.3 0.4]
  2 -> [roundEll 0 0 0.04 0.5]
  _ -> headModel

data World = World
  { wShape, wNi, wDone :: !Int, wAcc :: !Double, wRun :: !Bool
  , wRows :: !(V.Vector Vec), wTrue, wImg :: !Vec
  , wPicT, wPicOne, wPicSum :: !Picture }

restart :: World -> World
restart w = w { wRows = V.fromList (sinoAll es (at' nList02 (wNi w) 64) nS), wTrue = t, wImg = zero, wDone = 0, wAcc = 0
              , wPicT = grayPic nG nG 0 0.5 t, wPicOne = black, wPicSum = black }
  where
    es = shapeList (wShape w)
    t = rasterEll es nG 3
    zero = U.replicate (nG * nG) 0
    black = grayPic nG nG 0 1 zero

start02 :: World
start02 = restart (World 3 5 0 0 True V.empty U.empty U.empty Blank Blank Blank)

main :: IO ()
main = runSketch (sketch "102-02 Backprojection" start02)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure start02
  , skStep  = \_ dt w -> pure (if wRun w then advance (secs dt) w else w)
  , skDraw  = draw
  , skEvent = event }

advance :: Double -> World -> World           -- 全部で約 3.5 秒。1 コマに 4 つの角度まで
advance dt w = go (4 :: Int) w { wAcc = wAcc w + i2d (V.length (wRows w)) / 3.5 * dt }
  where go !k q = if k > 0 && wAcc q >= 1 then go (k - 1) (addOne q) { wAcc = wAcc q - 1 } else q

addOne :: World -> World                      -- 1 つの角度ぶんを塗り戻す
addOne w = case wRows w V.!? wDone w of
  Nothing -> w
  Just row ->
    let nA = i2d (V.length (wRows w))
        one = smearRow nG row (pi * i2d (wDone w) / nA) 1 (U.replicate (nG * nG) 0)
        img = U.zipWith (\a b -> a + b * pi / nA) (wImg w) one
    in w { wImg = img, wDone = wDone w + 1, wPicOne = grayPic nG nG 0 (topV 1e-9 one) one, wPicSum = grayPic nG nG 0 (topV 1e-9 img) img }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Backprojection: smear each value back along its line, and add up"
      "up/down: number of angles   1: disk   2: point   3: head model   space: pause   N: one step   R: restart   S: save"
  , putPic (wPicT w) nG nG (px 0) y0 sz sz
  , putPic (wPicOne w) nG nG (px 1) y0 sz sz
  , putPic (wPicSum w) nG nG (px 2) y0 sz sz
  , note "original slice" (px 0) (y0 - 10) inkC
  , note "this angle, smeared back" (px 1) (y0 - 10) inkC
  , note "sum so far (scaled to its maximum)" (px 2) (y0 - 10) inkC
  , if wDone w == 0 then Blank else Pictures
      [ Color (col ambC) (arrowLine 2 10 (cx + sin t * r * 0.98, cy + cos t * r * 0.98) (cx + sin t * r * 0.62, cy + cos t * r * 0.62))
      , tagNote ("theta = " ++ fmtN (th * 180 / pi) 0 ++ " deg") (px 1 + 14) (y0 + sz - 14) ambC ]
  , tagNote ("angle " ++ show (wDone w) ++ " / " ++ show nA) (px 2 + 14) (y0 + sz - 14) ambC
  -- 下：真ん中の横の線に沿った明るさ
  , plotAxes g "position x on the middle line (cm)" "brightness (each scaled to 1)" [-10, -5, 0, 5, 10] [0, 0.5, 1]
  , drawCurve g inkC 1.5 xs (U.map (/ topV 1e-9 a) a)
  , drawCurve g iceC 2.5 xs (U.map (/ mb) b)
  , if blurOn then curveXY g ambC 1.5 [ (x, min 1.04 (0.5 * pi * 0.04 * 0.04 / max 1e-6 (abs (x / cmPer)) / mb)) | x <- xs ] else Blank
  , legend (gx g + gw g * 0.56) (gy g + gh g - 58) ([(inkC, "original slice"), (iceC, "backprojection (sum)")] ++ [ (ambC, "1/r curve") | blurOn ])
  , noteS 16 (if wShape w == 2 then "a 1/r blur around the point" else "the shape appears, but blurred") tx ty ambC
  , notes tx (ty + 28) 22 inkC ["empty places are bright too:", "the smeared lines cross them as well", "few angles: streaks like a star"]
  , note "the cure for the blur: see sketch 03" tx (ty + 106) dimC
  , drawSelfTest env selfTest ]
  where
    nA = V.length (wRows w)
    sz = min 360 (min ((envW env - 160) / 3) (envH env - 420))
    y0 = 130
    px k = 40 + k * (sz + 40)
    th = pi * i2d (wDone w - 1) / i2d (max 1 nA)
    t = d2f th
    r = sz / 2
    cx = px 1 + r
    cy = y0 + r
    g = G 90 (y0 + sz + 50) (max 300 (envW env - 560)) (max 120 (envH env - y0 - sz - 120)) (-cmPer) cmPer 0 1.05
    xs = [ cellX nG i * cmPer | i <- [0 .. nG - 1] ]
    middle v = U.generate nG (\i -> ix v (nG `div` 2 * nG + i))
    a = middle (wTrue w)
    b = middle (wImg w)
    mb = topV 1e-9 b
    blurOn = wShape w == 2 && wDone w == nA
    tx = gx g + gw g + 40
    ty = gy g + 10

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just KU -> pure (restart w { wNi = min (length nList02 - 1) (wNi w + 1) })
  Just KD -> pure (restart w { wNi = max 0 (wNi w - 1) })
  Just (KC c) | c >= '1' && c <= '3' -> pure (restart w { wShape = fromEnum c - 48 })
  Just (KC ' ') -> pure w { wRun = not (wRun w) }
  Just (KC 'n') -> pure (addOne (if wDone w >= V.length (wRows w) then restart w { wRun = False } else w { wRun = False }))
  Just (KC 'r') -> pure start02
  Just (KC 's') -> saveSvg "backprojection" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 角度の数を 2 → 4 → 8 と増やそう。いくつから形が分かる？
-- 2. 2 の「点」で、にじみの形を 1/r の曲線とくらべよう
-- 3. 1 の「円」では、円の外の明るさは中心の何割くらい残っている？
-- 4. ★ addOne の one を U.map (\v -> v * v) one にすると、絵はどう変わる？（正しい再構成ではないが、交わる所が強まる）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("円の外（r ≒ 0.61）では、フィルタなしの逆投影のほうがずっと明るい（" ++ fmtN (ix b out) 3 ++ " と " ++ fmtN (ix f out) 3 ++ "）= ぼけ", ix b out > 0.05 && abs (ix f out) < 0.2 * ix b out)
  , ("小さな円の逆投影は、離れた所で 面積 × μ / r（1/r のにじみ、4 か所で ±4 %）", and [ abs (ix bp (32 * n + i) - v) <= 0.04 * v | i <- [44, 48, 52, 58], let v = pi * 0.01 / hypot ((i2d i + 0.5) / 32 - 1) (0.5 / 32) ])
  , ("円の中心の値 = 直径 × μ × π（どの角度でも、直径の線が通るから。±2 %）", abs (ix b (32 * n + 32) - 0.6 * 0.2 * pi) < 0.02 * 0.6 * 0.2 * pi)
  , ("角度が 4 つだと、線の上だけ明るい筋になる（筋の上 " ++ fmtN on 3 ++ "、すきま " ++ fmtN off 3 ++ "）", on > 0.05 && off < 0.02)
  , ("逆投影は線形：2 つの物の逆投影 = それぞれの逆投影の足し算（1e-9）", U.and (U.zipWith (\a c -> near a c 1e-9) (small (disk ++ dot)) (U.zipWith (+) (small disk) (small dot))) && ix (small (disk ++ dot)) (16 * 32 + 16) > 0.1)
  , ("円の逆投影は、たて横どちらで見ても同じ（回しても変わらない、±1 %）", abs (ix b (32 * n + 45) - ix b (45 * n + 32)) < 0.01 * ix b (32 * n + 45)) ]
  where
    n = 64
    disk = [roundEll 0 0 0.3 0.2]
    dot = [roundEll 0 0 0.1 1]
    b = reconAll (sinoAll disk 90 128) n Nothing
    f = reconAll (sinoAll disk 90 128) n (Just (rampKernel 128 (2 / 128)))
    out = 32 * n + 51
    bp = reconAll (sinoAll dot 128 128) n Nothing
    few = reconAll (sinoAll dot 4 128) n Nothing
    on = ix few (32 * n + 58)
    off = ix few (jsRound (32 - 26 * sin 0.39) * n + jsRound (32 + 26 * cos 0.39))
    small es = reconAll (sinoAll es 24 64) 32 Nothing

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

floorI :: Double -> Int
floorI v = floor (clampv v (-1e15) 1e15)

ceilI :: Double -> Int
ceilI v = ceiling (clampv v (-1e15) 1e15)

-- JavaScript の Math.round（.5 は大きいほうへ）
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

-- 配列の i 番目（なければ 0）
ix :: U.Vector Double -> Int -> Double
ix v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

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
