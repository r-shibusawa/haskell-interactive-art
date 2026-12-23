-- ============================================
-- 11 k 空間 ─ MRI が測っているのは、絵そのものではなく、絵の 2 次元フーリエ変換（k 空間）。逆変換すると絵になる。
-- 中心 = ゆっくり変わる明るさ（全体の形）、外側 = 細かい変化（輪郭）。1 つの点は、1 つのしま模様にあたる。
-- 行を 1 本おきに間引くと、測る時間は半分になるが、絵は「元の絵と、半分ずらした絵」が重なって折り返す（それぞれ半分の明るさ）
-- ドラッグ k 空間に描く／消す　E 描く・消すの切りかえ　1 全部　2 中心だけ　3 外側だけ　4 行を間引く　5 空にする　↑↓ 大きさ／間引き方　S 保存
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.&.))
import Data.List (foldl')
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

nK, radStart :: Int
nK = 128                                      -- 128 × 128
radStart = 14                                 -- ★ 中心だけ／外側だけ の境目の半径（はじめの値）

type Keep = U.Vector Bool                     -- 使う点（True）と、使わない点

-- ---- 絵 ⇄ k 空間。k 空間は中心が周波数 0 になるように並べる（列 i ↔ 周波数 i − n/2、行 j ↔ j − n/2）
toK :: Int -> Vec -> (Vec, Vec)
toK n im = (shiftK n a, shiftK n b)
  where (a, b) = fft2d False n im (U.replicate (n * n) 0)

shiftK :: Int -> Vec -> Vec                   -- たて横に半分ずらす（2 回で元どおり）
shiftK n a = U.generate (n * n) (\p -> let (j, i) = p `quotRem` n in U.unsafeIndex a (((j + h) `mod` n) * n + (i + h) `mod` n))
  where h = n `div` 2

fromK :: Int -> (Vec, Vec) -> Keep -> (Vec, Vec)   -- 残した点だけで逆変換 → (実部, 虚部)
fromK n (kr, ki) keep = fft2d True n (cut kr) (cut ki)
  where cut v = shiftK n (U.zipWith (\k x -> if k then x else 0) keep v)

-- 1 全部、2 中心だけ（半径 r）、3 外側だけ、4 skip 行に 1 行だけ、それ以外は空
makeKeep :: Int -> Int -> Int -> Int -> Keep
makeKeep mode n r skip = U.generate (n * n) (\p ->
  let (j, i) = p `quotRem` n
      d = hypot (i2d (i - h)) (i2d (j - h))
  in case mode of
       1 -> True
       2 -> d <= i2d r
       3 -> d > i2d r
       4 -> (j - h) `mod` skip == 0
       _ -> False)
  where h = n `div` 2

ref11 :: Vec
ref11 = rasterEll headModel nK 3

pRef11 :: Double -> Picture                   -- 全部の点から作った絵（white = 白にする値）
pRef11 white = grayPic nK nK 0 white ref11

k11 :: (Vec, Vec)
k11 = toK nK ref11

amp11, pow11 :: Vec                           -- k 空間の大きさの対数と、2 乗
amp11 = U.zipWith (\a b -> log10 (1e-4 + hypot a b)) (fst k11) (snd k11)
pow11 = U.zipWith (\a b -> a * a + b * b) (fst k11) (snd k11)

data World = World
  { wMode, wRad, wSkip, wBrush :: !Int, wErase :: !Bool, wKeep :: !Keep
  , wCount :: !Int, wPower :: !Double         -- 使っている点の数と、エネルギーの割合
  , wPicK, wPicI :: !Picture
  , wWhite :: !Double, wPicT :: !Picture }

repaint :: World -> World                     -- 使う点が変わったので、逆変換し直す
repaint w = w { wCount = U.length (U.filter id keep), wPower = U.sum (U.zipWith (\k v -> if k then v else 0) keep pow11) / U.sum pow11
              , wPicI = grayPic nK nK 0 white im, wPicK = grayPic nK nK (-1.6) 3.4 (U.zipWith (\k v -> if k then v + 1 else -9) keep amp11) }
  where
    keep = wKeep w
    (a, b) = fromK nK k11 keep
    im = U.zipWith hypot a b
    top = topV 1e-9 im
    white | wMode w == 3 || top < 0.2 = top * 0.7
          | wMode w == 4 = 0.5 / i2d (wSkip w)
          | otherwise = 0.5

setMode :: Int -> World -> World
setMode m w = repaint w { wMode = m, wKeep = makeKeep m nK (wRad w) (wSkip w), wErase = if m == 5 then False else if m == 1 then True else wErase w }

start11 :: World
start11 = setMode 2 (World 2 radStart 2 5 True U.empty 0 0 Blank Blank 0.5 (pRef11 0.5))

main :: IO ()
main = runSketch (sketch "102-11 k-space" start11)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure start11
  , skStep  = \env _ w -> pure (if envDown env then paint env w else w)
  , skDraw  = draw
  , skEvent = event }

geo11 :: Env -> Float                         -- 絵の大きさ
geo11 env = min 390 (min ((envW env - 160) / 3) (envH env - 380))

left, topY :: Float                           -- k 空間の絵の左上
left = 40
topY = 128

cellAt :: Env -> Maybe (Int, Int)             -- マウスの下の点（列, 行）
cellAt env = if i >= 0 && i < nK && j >= 0 && j < nK then Just (i, j) else Nothing
  where
    (mx, my) = mousePos env
    sz = geo11 env
    i = floor ((mx - left) / sz * i2f nK)
    j = floor ((my - topY) / sz * i2f nK)

paint :: Env -> World -> World                -- 筆の中の点を、描く／消す
paint env w = case cellAt env of
  Just (i, j) | keep /= wKeep w || wMode w /= 0 -> repaint w { wKeep = keep, wMode = 0 }
    where
      b = wBrush w
      keep = wKeep w U.// [ (y * nK + x, not (wErase w)) | q <- [-b .. b], p <- [-b .. b], p * p + q * q <= b * b, let x = i + p, let y = j + q, x >= 0, x < nK, y >= 0, y < nK ]
  _ -> w

-- 保存の前に、絵を作り直す（SVG に入れる画素の記録は、古いものから消えるため）
fresh :: World -> World
fresh w = (repaint w) { wPicT = pRef11 (wWhite w) }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "k-space: MRI measures the Fourier transform of the image"
      "drag: draw / erase in k-space   E: draw or erase   1: all   2: centre   3: outside   4: skip rows   5: empty   up/down: size / skip   R: restart   S: save"
  , putPic (wPicK w) nK nK (px 0) topY sz sz
  , putPic (wPicI w) nK nK (px 1) topY sz sz
  , putPic (wPicT w) nK nK (px 2) topY sz sz
  , note "k-space (log size, black: unused)" (px 0) (topY - 10) inkC
  , note "image from the inverse transform" (px 1) (topY - 10) ambC
  , note "image from all points (compare)" (px 2) (topY - 10) inkC
  , if here == Nothing then Blank else Color (col (if wErase w then roseC else mintC)) (ringAt mx my (i2f (2 * wBrush w + 1) / i2f nK * sz) 2)
  -- 下左：1 点 = 1 つのしま模様
  , putPic (grayPic 64 64 (-1.2) 1.2 (U.generate 4096 (\p -> let (y, x) = p `quotRem` 64 in cos (2 * pi * i2d (kx * x + ky * y) / 64)))) 64 64 (px 0) gt ws ws
  , note (if here == Nothing then "example point" else "point at mouse") (px 0 + ws + 14) (gt + 16) ambC
  , notes (px 0 + ws + 14) (gt + 40) 20 inkC ["waves across " ++ show kx, "waves down " ++ show ky, "= one stripe image"]
  , notes (px 0 + ws + 14) (gt + 108) 18 dimC ["image = sum of", "all the stripes", "(beyond 32: too", "fine to see here)"]
  -- 下中・下右
  , noteS 18 name (px 1) (gt + 20) ambC
  , noteS 15 why (px 1) (gt + 48) inkC
  , note ("points used: " ++ fmtN (i2d (wCount w) / i2d (nK * nK) * 100) 1 ++ " %    dragging will " ++ (if wErase w then "erase" else "draw") ++ " (E), brush " ++ show (wBrush w)) (px 1) (gt + 76) iceC
  , if wMode w == 4 then note ("image = (original + copies shifted by " ++ (if wSkip w == 2 then "1/2" else "1/4 each") ++ ") / " ++ show (wSkip w) ++ ", shown " ++ show (wSkip w) ++ " times brighter") (px 1) (gt + 100) dimC else Blank
  , note ("energy used (sum of squares): " ++ fmtN (wPower w * 100) 1 ++ " %") (px 1) (gt + 126) iceC
  , note "most of the energy sits near the centre" (px 1) (gt + 148) dimC
  , drawSelfTest env selfTest ]
  where
    sz = geo11 env
    px k = left + k * (sz + 40)
    (mx, my) = mousePos env
    here = cellAt env
    (kx, ky) = maybe (3, 2) (\(i, j) -> (i - nK `div` 2, j - nK `div` 2)) here
    gt = topY + sz + 34
    ws = max 110 (envH env - gt - 66)
    r = show (wRad w)
    s = show (wSkip w)
    (name, why) = at'
      [ ("your own shape", "which points change what in the image?"), ("all points", "the image comes back perfectly")
      , ("centre only (radius " ++ r ++ ")", "overall brightness and shape, but blurred"), ("outside only (beyond radius " ++ r ++ ")", "only the edges stay (the mean brightness is 0)")
      , ("only 1 row in " ++ s, s ++ " copies, shifted up and down, overlap (folding)"), ("empty (drag to draw)", "nothing is used yet") ] (wMode w) ("", "")

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (MouseButton LeftButton) Down _ _ -> pure (paint env w)
  _ -> case keyOf ev of
    Just (KC c) | c >= '1' && c <= '5' -> pure (setMode (fromEnum c - 48) w)
    Just (KC 'e') -> pure w { wErase = not (wErase w) }
    Just KU -> pure (size 1)
    Just KD -> pure (size (-1))
    Just (KC 'r') -> pure start11
    Just (KC 's') -> saveSvg "k_space" env (draw env (fresh w)) >> pure w
    _ -> pure w
  where
    size d | wMode w == 4 = setMode 4 w { wSkip = if d > 0 then 4 else 2 }
           | wMode w == 2 || wMode w == 3 = setMode (wMode w) w { wRad = max 2 (min 60 (wRad w + 2 * d)) }
           | otherwise = w { wBrush = max 1 (min 16 (wBrush w + d)) }

-- ---------- やってみよう ----------
-- 1. 1 で全部にもどし、E で「消す」にして、中心の小さな 1 点だけ消そう。絵はどう変わる？ 外側を消すと？
-- 2. 5 で空にして、中心の近くから少しずつ描いてみよう。いくつの点で頭の形が見える？
-- 3. 4 の間引きで、↑ を押すと 4 行に 1 行。測る時間は 1/4 になるが、絵は？
-- 4. ★ makeKeep に「上半分だけ」を足してみよう。絵が実数なら、残り半分は対称から作れるはず

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("全部の k 空間を逆変換すると、元の絵にもどる（誤差 < 1e-9）", same (fst full) im && same (snd full) (U.replicate (n * n) 0) && topV 0 im > 0.4)
  , ("中心だけ：輪郭のエネルギー（となりとの差の 2 乗）が減る（" ++ fmtN (e * 100) 0 ++ " % に）、平均の明るさは同じ", e < 0.5 && e > 0 && near (meanV low) (meanV im) 1e-9)
  , ("外側だけ：平均の明るさは 0。中心だけの絵と足すと、元にもどる（1e-9）", near (meanV high) 0 1e-9 && same (U.zipWith (+) low high) im)
  , ("1 行おき（偶数の行）：絵 = (元の絵 + 半分ずらした絵) ÷ 2（誤差 < 1e-9）", same half (U.generate (n * n) (\p -> 0.5 * (ix im p + ix im ((p + h * n) `mod` (n * n))))) && abs (ix half h - ix im h) > 1e-3)
  , ("パーセバルの等式：絵の 2 乗の合計 = k 空間の 2 乗の合計 ÷ マスの数", near ((U.sum (U.map sq (fst k)) + U.sum (U.map sq (snd k))) / i2d (n * n)) ei (1e-9 * ei) && ei > 1)
  , ("k 空間の 1 点 (3, 2) は、横に 3 回・たてに 2 回波うつ しま模様", and [ near (ix wave (j * n + i)) (cos (2 * pi * i2d (3 * i + 2 * j) / i2d n)) 1e-9 | j <- [0, 5 .. n - 1], i <- [0, 3 .. n - 1] ]) ]
  where
    n = 64
    h = 32
    im = rasterEll headModel n 2
    k = toK n im
    same a b = U.length a == n * n && U.and (U.zipWith (\p q -> near p q 1e-9) a b)
    use mode r skip = fst (fromK n k (makeKeep mode n r skip))
    full = fromK n k (makeKeep 1 n 0 1)
    low = use 2 8 1
    high = use 3 8 1
    half = use 4 0 2
    edge a = sum' [ sq (ix a (j * n + i) - ix a (j * n + i - 1)) | j <- [0 .. n - 1], i <- [1 .. n - 1] ]
    e = edge low / edge im
    ei = U.sum (U.map sq im)
    at0 = (h + 2) * n + h + 3
    wave = fst (fromK n (U.generate (n * n) (\p -> if p == at0 then i2d (n * n) else 0), U.replicate (n * n) 0) (U.generate (n * n) (== at0)))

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

roseC :: RGB
roseC = (255, 134, 134)

okC :: RGB
okC = (112, 214, 152)

badC :: RGB
badC = (255, 112, 112)

dimC :: RGB
dimC = (160, 168, 182)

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

i2d :: Int -> Double
i2d = fromIntegral

i2f :: Int -> Float
i2f = fromIntegral

log10 :: Double -> Double
log10 v = logBase 10 v

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

meanV :: U.Vector Double -> Double
meanV v = if U.null v then 0 else U.sum v / i2d (U.length v)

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

sq :: Double -> Double
sq v = v * v

sum' :: [Double] -> Double                    -- 前から順に足す
sum' = foldl' (+) 0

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

headModel :: [Ell]                            -- 頭のような形：骨の輪の中に、水に近い中身と、いくつかの部品
headModel =
  [ Ell 0 0 0.68 0.86 0 0.5, Ell 0 0 0.6 0.78 0 (-0.3)
  , Ell 0.23 0.26 0.17 0.17 0 0.1, Ell (-0.24) 0.14 0.12 0.3 0.5 (-0.1)
  , Ell 0.08 (-0.2) 0.24 0.08 0.25 (-0.07)
  , Ell (-0.2) (-0.48) 0.06 0.06 0 0.12, Ell 0.01 (-0.52) 0.045 0.045 0 0.12, Ell 0.18 (-0.48) 0.03 0.03 0 0.12 ]

insideCS :: Ell -> Double -> Double -> Double -> Double -> Bool   -- cos・sin を先に計算しておく形
insideCS e c s x y =
  let u = ((x - eX e) * c + (y - eY e) * s) / eA e
      v = (negate (x - eX e) * s + (y - eY e) * c) / eB e
  in u * u + v * v <= 1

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
