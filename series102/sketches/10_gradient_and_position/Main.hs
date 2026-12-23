-- ============================================
-- 10 場所を周波数に変える ─ 磁場にわざと傾きをつけると、場所 x ごとに磁場の強さがちがい、回る速さがちがう：
--   f(x) = γ/2π · G · x　（G = 傾き [mT/m]。平均の速さからのずれ）
-- コイルが受けるのは、全部の場所の信号を足した 1 本の波。それをフーリエ変換すると、周波数 → 場所 と読みかえられて、
-- どこにどれだけ水があるかが出る（1 次元の撮像。フーリエ変換の話は series5 へ）
-- 先に逆向きの傾きをかけておくので、受ける時間のちょうど真ん中（t = 0）で全部の矢印がそろい、信号がいちばん大きくなる
-- ドラッグ 試験管を動かす　↑↓ 傾き G　N 雑音　T 試験管の数　R 最初から　S 保存
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl')
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

nT :: Int                                     -- 受ける点の数（2 のべき）
nT = 128

dt10 :: Double                                -- 1 点の間かく [ms]（約 11.7 µs。G = 10 mT/m のとき、見える範囲がちょうど 20 cm）
dt10 = 1 / 85.154

gList10 :: [Double]                           -- ★ 傾きの選びかた [mT/m]
gList10 = [0, 2.5, 5, 10, 15, 20]

data Tube = Tube { tX, tW, tM :: !Double }    -- 試験管：中心 [cm]、はば [cm]、水の濃さ

freqAt :: Double -> Double -> Double          -- [kHz]（42.577 kHz/mT × mT/m × m）
freqAt gr xcm = gammaMHz * gr * xcm * 0.01

density10 :: [Tube] -> Double -> Double
density10 ts x = foldl' (\s t -> if abs (x - tX t) <= tW t / 2 then s + tM t else s) 0 ts

-- 受ける信号（回る座標）：s(t) = Σ 濃さ × exp(i·2π·f(x)·t)、t は −N/2 〜 N/2 − 1 点目。x は 0.05 cm 刻み
signal10 :: [Tube] -> Double -> (Vec, Vec)
signal10 ts gr = runST $ do
  re <- M.replicate nT 0
  im <- M.replicate nT 0
  forM_ [0 .. 399 :: Int] $ \k -> do
    let x = -10 + (i2d k + 0.5) * 0.05
        m = density10 ts x * 0.05
        p = 2 * pi * freqAt gr x * dt10
        !c = cos p
        !s = sin p
        go !n !a !b = when (n < nT) $ do
          M.unsafeModify re (+ a) n
          M.unsafeModify im (+ b) n
          go (n + 1) (a * c - b * s) (a * s + b * c)
    when (m /= 0) (go 0 (m * cos (p * i2d nT / 2)) (negate m * sin (p * i2d nT / 2)))
  (,) <$> U.unsafeFreeze re <*> U.unsafeFreeze im

-- FFT して、周波数の小さい順（−N/2 〜 N/2 − 1）にならべ直した大きさ
spectrum10 :: (Vec, Vec) -> Vec
spectrum10 (re, im) = U.generate nT (\k -> let q = (k + nT `div` 2) `mod` nT in hypot (ix a q) (ix b q) / i2d nT)
  where (a, b) = fftRun False re im

binCm :: Int -> Double -> Double              -- k 番目の周波数が表す場所 [cm]
binCm k gr = i2d (k - nT `div` 2) / (i2d nT * dt10) / (gammaMHz * gr * 0.01)

data World = World { wIg :: !Int, wTubes :: [Tube], wHeld :: !Int, wNoise :: !Double, wSeed :: !Int, wClock :: !Double }

start10 :: World
start10 = World 3 [Tube (-5) 1.4 1, Tube 3 2.4 0.6] (-1) 0 1 0

main :: IO ()
main = runSketch (sketch "102-10 Gradient and position" start10)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure start10
  , skStep  = \_ dt w -> pure w { wClock = wClock w + secs dt }
  , skDraw  = draw
  , skEvent = event }

screenX :: Env -> Double -> Float
screenX env x = 90 + d2f ((x + 10) / 20) * (envW env - 180)

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Position becomes frequency: a sloped magnetic field and 1D imaging"
      "drag: move a tube   up/down: gradient G   N: noise   T: number of tubes   R: restart   S: save"
  -- 上：磁場の傾きと、試験管の中で回る矢印
  , Color (col lineC) (lineW 1 (90, ty - 60) (90 + ww, ty - 60))
  , Color (col ambC) (lineW 3 (90, ty - 60 + d2f gr * 2.2) (90 + ww, ty - 60 - d2f gr * 2.2))
  , note ("field offset (gradient G = " ++ showNum gr ++ " mT/m)") 90 98 ambC
  , Pictures [ Pictures [Color (colA (d2f (60 + 130 * tM t)) (80, 140, 200)) (rectTL (sx (tX t) - wd / 2) ty wd 78), sayC ("amount " ++ fmtN (tM t) 1) (sx (tX t)) (ty + 96) 14 (col dimC)]
             | t <- tubes, let wd = d2f (tW t / 20) * ww ]
  , Pictures [ Color (col (if on then ambC else lineC)) (arrowLine (if on then 3 else 1.5) 7 (sx x, ty + 39) (sx x + 19 * d2f (cos p), ty + 39 - 19 * d2f (sin p)))
             | k <- [0 .. 20 :: Int], let x = -10 + i2d k, let p = 2 * pi * freqAt gr x * wClock w * 0.06, let on = density10 tubes x > 0 ]
  , Pictures [ sayC (show x ++ " cm") (sx (i2d x)) (ty + 118) 14 (col dimC) | x <- [-10, -5, 0, 5, 10 :: Int] ]
  -- 中：受けた信号
  , plotAxes g1 "time (ms)" "signal in the coil: sum over all positions (blue: real, gray: imaginary)" [-0.6, -0.3, 0, 0.3, 0.6] [0]
  , drawCurve g1 dimC 1.2 ts im
  , drawCurve g1 iceC 2.2 ts re
  -- 下：スペクトル = 場所ごとの量
  , if gr > 0 then Pictures
      [ plotAxes g2 "position read from the frequency (cm)" "FFT of the signal (amber) and the true amount (white)" [-10, -5, 0, 5, 10] [0, 0.5, 1]
      , curveXY g2 inkC 1 [ (x, density10 tubes x) | k <- [0 .. 400 :: Int], let x = -10 + 0.05 * i2d k ]
      , curveXY g2 ambC 2.5 [ (x, ix sp k / dx) | k <- [0 .. nT - 1], let x = binCm k gr, abs x <= 10 ]
      , if fov < 20 then Color (colA 26 roseC) (Pictures [rectTL (gx g2) (gy g2) (gX g2 (-fov / 2) - gx g2) (gh g2), rectTL (gX g2 (fov / 2)) (gy g2) (gx g2 + gw g2 - gX g2 (fov / 2)) (gh g2)]) else Blank
      , note ("1 cm = " ++ fmtN (freqAt gr 1) 2 ++ " kHz   one point = " ++ fmtN (dx * 10) 1 ++ " mm   field of view " ++ fmtN fov 1 ++ " cm" ++ (if small then "  <- things in the red zones fold to the other side" else "")) 90 (envH env - 34) (if small then roseC else iceC) ]
    else Pictures
      [ panelBox (gx g2) (gy g2) (gw g2) (gh g2)
      , notes (gx g2 + 24) (gy g2 + gh g2 / 2) 22 roseC ["no gradient: every position turns at the same speed", "-> the signal has one frequency, and the position is unknown"] ]
  , if wNoise w > 0 then note ("noise " ++ fmtN (wNoise w * 100) 0 ++ " % (steeper G: narrower points, more noise)") (envW env - 600) 98 roseC else Blank
  , drawSelfTest env selfTest ]
  where
    gr = at' gList10 (wIg w) 10
    tubes = wTubes w
    ty = 210
    ww = envW env - 180
    sx = screenX env
    total = sum' [ tM t * tW t | t <- tubes ]
    clean = signal10 tubes gr
    noisy = withSeed (100 + wSeed w) (mapR (\n -> do { a <- randn; b <- randn; pure (ix (fst clean) n + wNoise w * total * a, ix (snd clean) n + wNoise w * total * b) }) [0 .. nT - 1])
    (re, im) = if wNoise w > 0 then U.unzip (U.fromList noisy) else clean
    mid = ty + 158
    gb = max 90 ((envH env - mid - 200) / 2)
    half = i2d (nT `div` 2) * dt10
    g1 = G 90 mid ww gb (negate half) half (-total * 1.05) (total * 1.05)
    ts = [ i2d (n - nT `div` 2) * dt10 | n <- [0 .. nT - 1] ]
    sp = spectrum10 (re, im)
    g2 = G 90 (mid + gb + 74) ww gb (-10) 10 0 1.2
    dx = binCm 1 gr - binCm 0 gr
    fov = dx * i2d nT
    small = fov < 19.9

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventMotion _ | wHeld w >= 0 -> pure w { wTubes = [ if i == wHeld w then t { tX = clampv (realToFrac ((mx - 90) / (envW env - 180)) * 20 - 10) (-9) 9 } else t | (i, t) <- zip [0 ..] (wTubes w) ] }
  EventKey (MouseButton LeftButton) Down _ _ -> pure w { wHeld = if my > 195 && my < 300 then lastOr (-1) [ i | (i, t) <- zip [0 ..] (wTubes w), abs (mx - screenX env (tX t)) < d2f (tW t / 40) * (envW env - 180) + 8 ] else -1 }
  EventKey (MouseButton LeftButton) Up _ _ -> pure w { wHeld = -1 }
  _ -> case keyOf ev of
    Just KU -> pure w { wIg = min (length gList10 - 1) (wIg w + 1) }
    Just KD -> pure w { wIg = max 0 (wIg w - 1) }
    Just (KC 'n') -> pure w { wNoise = if wNoise w >= 0.2 then 0 else wNoise w + 0.05, wSeed = wSeed w + 1 }
    Just (KC 't') -> let ts = wTubes w; n = length ts in pure w { wHeld = -1, wTubes = if n < 4 then ts ++ [Tube (at' [0, 0, -0.8, 7] n 0) 0.8 0.9] else take 1 ts }
    Just (KC 'r') -> pure start10 { wClock = wClock w, wSeed = wSeed w }
    Just (KC 's') -> saveSvg "gradient_position" env (draw env w) >> pure w
    _ -> pure w
  where (mx, my) = mousePos env

-- ---------- やってみよう ----------
-- 1. 試験管をドラッグしよう。受けた信号の形は複雑でも、FFT の山はちゃんと動く？
-- 2. 傾きを 2.5 に弱めると、山がぼける。なぜ？（周波数の差が小さいと、見分けるのに長い時間がいる）
-- 3. 傾きを 20 に強めると、はしの試験管が反対側に現れる。サンプリングの「折り返し」と同じ
-- 4. ★ nT を 256 にすると、細かさはどうなる？（受ける時間が 2 倍になる）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("10 mT/m なら 1 cm で 4.258 kHz ずれる（±0.001）、見える範囲は 20 cm", near (freqAt 10 1) 4.258 0.001 && near ((binCm 1 10 - binCm 0 10) * i2d nT) 20 0.01)
  , ("2 本の試験管の場所を、FFT の山から ±1 点で取りもどす（" ++ fmtN (binCm a 10) 2 ++ "、" ++ fmtN (binCm b 10) 2 ++ " cm）", close a (-5) 10 && close b 3.4 10)
  , ("山の高さの比 = 濃さの比 0.7（±15 %）", abs (ix sp b / ix sp a - 0.7) < 0.105)
  , ("傾きが 0 だと、信号は周波数 0 だけに集まる", ix flat h > 0.3 && and [ v < 1e-9 | (k, v) <- zip [0 ..] (U.toList flat), k /= h ])
  , ("傾き 20 mT/m（範囲 10 cm）では、7 cm の物が −3 cm に折り返して写る（±1 点）", close (argMaxV (spectrum10 (signal10 [Tube 7 0.1 1] 20))) (-3) 20)
  , ("t = 0（受ける時間の真ん中）の信号 = 全部の量の合計。2 乗の合計は、FFT の前とあとで一致（パーセバル）", near (ix re h) (0.2 + 0.14) 1e-9 && near (U.sum (U.map sq sp)) (U.sum (U.zipWith (\p q -> p * p + q * q) re im) / i2d nT) 1e-9) ]
  where
    h = nT `div` 2
    two = [Tube (-5) 0.2 1, Tube 3.4 0.2 0.7]
    (re, im) = signal10 two 10
    sp = spectrum10 (re, im)
    a = argMaxV (U.take h sp)
    b = h + argMaxV (U.drop h sp)
    close k x gr = abs (binCm k gr - x) <= (binCm 1 gr - binCm 0 gr) * 1.0001
    flat = spectrum10 (signal10 two 0)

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

roseC :: RGB
roseC = (255, 134, 134)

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

-- いちばん大きい値の番号（同点なら小さい番号）
argMaxV :: Vec -> Int
argMaxV v = fst (U.ifoldl' (\(b, m) k x -> if x > m then (k, x) else (b, m)) (0, ix v 0) v)

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

-- 配列の i 番目（なければ 0）
ix :: U.Vector Double -> Int -> Double
ix v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

lastOr :: a -> [a] -> a
lastOr d xs = if null xs then d else last xs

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

sq :: Double -> Double
sq v = v * v

sum' :: [Double] -> Double                    -- 前から順に足す
sum' = foldl' (+) 0

secs :: Float -> Double                       -- 1 フレームの長さ（使いすぎないよう 0.05 秒まで）
secs dt = clampv (realToFrac dt) 0 0.05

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

-- 状態 s から k 番目の標準正規乱数（ボックス–ミュラー法。1 つに一様乱数を 2 つ使う）
gaussAt :: Word32 -> Int -> Double
gaussAt s k = sqrt (-2 * log (1 - uniAt s (2 * k))) * cos (2 * pi * uniAt s (2 * k + 1))

-- 乱数を順に引く計算（p5.js 版で rnd() を呼ぶ順をそのまま書ける）
newtype R a = R { runR :: Word32 -> (a, Word32) }

instance Functor R where
  fmap f (R g) = R (\s -> case g s of (a, !s') -> (f a, s'))

instance Applicative R where
  pure a = R (\s -> (a, s))
  R f <*> R g = R (\s -> case f s of (h, !s1) -> case g s1 of (a, !s2) -> (h a, s2))

instance Monad R where
  R g >>= k = R (\s -> case g s of (a, !s1) -> runR (k a) s1)

withSeed :: Int -> R a -> a                   -- 種 s から始めて結果だけ
withSeed s m = fst (runR m (seedOf s))

randn :: R Double                             -- 標準正規乱数
randn = R (\s -> (gaussAt s 0, s + 2 * rngStep))

mapR :: (a -> R b) -> [a] -> R [b]            -- 前から順に引いて、結果を集める
mapR f = go []
  where go acc xs = case xs of
          [] -> pure (reverse acc)
          (x : rest) -> f x >>= \y -> y `seq` go (y : acc) rest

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

-- ---- 磁化の道具（ブロッホ方程式を、磁場といっしょに回る座標で）。つり合いの磁化は (0, 0, 1)
gammaMHz :: Double                            -- 水素の原子核の γ/2π [MHz/T]
gammaMHz = 42.577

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

panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Pictures [Color (col panelC) (rectTL x y w h), Color (col lineC) (frameTL 1 x y w h)]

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
