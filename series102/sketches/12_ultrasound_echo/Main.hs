-- ============================================
-- 12 超音波のこだま ─ 皮ふの上の探触子から短い音のパルス（数 MHz）を出し、境目で跳ね返ったこだまを待つ。
-- 帰ってくるまでの時間 t から、深さ = 音速 × t ÷ 2（行って帰ってくるので 2 で割る。音速は 1540 m/s とみなす）。
-- 跳ね返る割合は、音響インピーダンス Z（= 密度 × 音速）の差で決まる：R = ((Z2 − Z1) / (Z2 + Z1))²
-- こだまの強さを明るさにして、探触子を動かしながら 1 列ずつ並べると、断面の絵（B モード）になる
-- ドラッグ 探触子を動かす　スペース 自動で動かす　↑↓ 周波数　T 深さの補正　R 最初から　S 保存
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Control.Monad.ST (runST)
import Data.Bits (shiftR, xor, (.|.))
import Data.Fixed (mod')
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word32, Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

sound12, wCm, dCm :: Double
sound12 = 0.154                               -- 音速 [cm/µs]（= 1540 m/s）
wCm = 6                                       -- 断面のはばと深さ [cm]
dCm = 8

nX, nZ, nRow :: Int
nX = 120                                      -- 列の数
nZ = 800                                      -- 深さの刻み（0.01 cm）
nRow = nZ `div` 4                             -- B モードの絵のたての画素

fList12 :: [Double]                           -- ★ 周波数の選びかた [MHz]
fList12 = [2, 3.5, 5, 7.5]

-- 学習用の代表的な値：名前、Z（10⁶ kg/m²s）、弱まり方 dB/(cm·MHz)、細かい粒の跳ね返り、絵の色
mat12 :: [(String, Double, Double, Double, RGB)]
mat12 = [ ("skin", 1.62, 0.5, 0.012, (196, 160, 140)), ("fat", 1.36, 0.5, 0.004, (214, 190, 120)), ("muscle", 1.70, 0.6, 0.008, (170, 84, 84))
        , ("fluid", 1.50, 0.0, 0.0, (70, 120, 180)), ("organ", 1.65, 0.5, 0.012, (140, 96, 120)), ("bone", 7.0, 12, 0.02, (226, 220, 200)) ]

matZ, matLoss, matGrain :: Vec                -- 計算用：物質の番号 → 値
matZ = U.fromList [ z | (_, z, _, _, _) <- mat12 ]
matLoss = U.fromList [ a | (_, _, a, _, _) <- mat12 ]
matGrain = U.fromList [ g | (_, _, _, g, _) <- mat12 ]

matName :: Int -> String
matName m = let (s, _, _, _, _) = at' mat12 m ("", 0, 0, 0, inkC) in s

matAt :: Double -> Double -> Int              -- 断面の模型（自作の形）：上から 皮ふ → 脂肪 → 筋肉 → 臓器。中に液体のふくろと骨
matAt x z
  | sq ((x + 1.1) / 0.95) + sq ((z - 3.9) / 0.75) < 1 = 3
  | sq ((x - 1.5) / 0.85) + sq ((z - 4.6) / 0.4) < 1 = 5
  | z < 0.25 = 0
  | z < 1.15 + 0.15 * sin (1.7 * x) = 1
  | z < 2.7 + 0.2 * sin (1.1 * x + 1) = 2
  | otherwise = 4

reflR :: Double -> Double -> Double           -- 跳ね返るエネルギーの割合
reflR z1 z2 = sq ((z2 - z1) / (z2 + z1))

depthOf :: Double -> Double                   -- 時間 [µs] → 深さ [cm]
depthOf tUs = sound12 * tUs / 2

type Scene = Double -> Double -> Int          -- 場所 (x, 深さ z) → 物質の番号

bounds12 :: Scene -> Double -> [(Double, Int, Int)]   -- 境目：（深さ、上の物質、下の物質）
bounds12 mat x = [ (i2d k * 0.01, a, b) | (k, a, b) <- zip3 [1 :: Int ..] ms (drop 1 ms), a /= b ]
  where ms = [ mat x ((i2d k + 0.5) * 0.01) | k <- [0 .. nZ - 1] ]

sigmaCm :: Double -> Double                   -- パルスの長さのめやす（波長 = 音速 / 周波数 の 0.7 倍）
sigmaCm f = 0.7 * sound12 / f

-- 1 本の線のこだまの大きさ（包絡線）。跳ね返る点ごとに、短い波束を足し合わせる。grain が空なら、細かい粒はなし
aLine :: Scene -> Double -> Double -> Vec -> Vec
aLine mat x f grain = runST $ do
  re <- M.replicate nZ 0
  im <- M.replicate nZ 0
  let add !k !r = forM_ [max 0 (k - wd) .. min (nZ - 1) (k + wd)] $ \t -> do
        M.unsafeModify re (+ r * U.unsafeIndex wRe (t - k + wd)) t
        M.unsafeModify im (+ r * U.unsafeIndex wIm (t - k + wd)) t
      go !k !m !amp = when (k < nZ) $ do
        let n = mat x ((i2d k + 0.5) * 0.01)
            (za, zb) = (ix matZ m, ix matZ n)
            speck = if U.null grain then 0 else ix matGrain n * ix grain k
            r = speck + (if n /= m then (zb - za) / (zb + za) else 0)        -- 境目：圧力の跳ね返り（2 乗すると R）
            amp1 = if n /= m then amp * (1 - reflR za zb) else amp           -- 行きと帰りで境目を 2 回通る：1 − R
        when (r /= 0) (add k (amp * r))
        go (k + 1) n (amp1 * 10 ** (-2 * ix matLoss n * f * 0.01 / 20))      -- 往復の弱まり
  go 0 (mat x 0.005) 1
  U.zipWith hypot <$> U.unsafeFreeze re <*> U.unsafeFreeze im
  where
    sg = sigmaCm f / sqrt 2
    wd = ceilI (3.5 * sg / 0.01)
    packet h = U.generate (2 * wd + 1) (\q -> let z = i2d (q - wd) * 0.01 in exp (negate (z * z) / (2 * sg * sg)) * h (4 * pi * f * z / sound12))
    wRe = packet cos
    wIm = packet sin

toDb :: Bool -> Double -> Double -> Int -> Double   -- 深さの補正（TGC）：0.5 dB/(cm·MHz) ぶんを足しもどす
toDb tgc f v k = 20 * log10 (max 1e-7 v) + (if tgc then 2 * 0.5 * f * i2d k * 0.01 else 0)

grain12 :: Vec                                -- 組織の細かい粒（ざらざら模様のもと。p5.js 版と同じく Float に丸める）
grain12 = U.map (\v -> realToFrac (realToFrac v :: Float)) (withSeed 1200 (randnV (nX * nZ)))

pScene12 :: Double -> Picture                 -- 断面の模型の絵（shade = 暗さ）
pScene12 shade = pixelImage 180 240 1 (\i j ->
  let (_, _, _, _, (r, g, b)) = at' mat12 (matAt (((i2d i + 0.5) / 180 - 0.5) * wCm) ((i2d j + 0.5) / 240 * dCm)) ("", 0, 0, 0, inkC)
      dark v = w8 (realToFrac v * shade)
  in (dark r, dark g, dark b))

data World = World
  { wX, wDir :: !Double, wAuto :: !Bool, wIf :: !Int, wTgc, wDrag :: !Bool, wClock :: !Double
  , wLine, wB :: !Vec                         -- 今の 1 列のこだまと、B モードの絵 [dB]
  , wPic :: !Picture
  , wShade :: !Double, wPicT :: !Picture }

start12 :: World
start12 = World (-wCm / 2) 1 True 1 True False 0 (U.replicate nZ 0) (U.replicate (nX * nRow) (-99)) Blank 0.75 (pScene12 0.75)

freq12 :: World -> Double
freq12 w = at' fList12 (wIf w) 3.5

colNo :: World -> Int                         -- 探触子の下の列と、その真ん中の x [cm]
colNo w = max 0 (min (nX - 1) (floorI ((wX w / wCm + 0.5) * i2d nX)))

colX :: World -> Double
colX w = ((i2d (colNo w) + 0.5) / i2d nX - 0.5) * wCm

main :: IO ()
main = runSketch (sketch "102-12 Ultrasound echo" start12)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure start12
  , skStep  = \_ dt w -> pure (listen (move (secs dt) w))
  , skDraw  = draw
  , skEvent = event }

move :: Double -> World -> World              -- 探触子を自動で往復させる
move dt w0
  | not (wAuto w) = w
  | x > wCm / 2 = w { wX = wCm / 2, wDir = -1 }
  | x < -wCm / 2 = w { wX = -wCm / 2, wDir = 1 }
  | otherwise = w { wX = x }
  where
    w = w0 { wClock = (wClock w0 + dt) `mod'` 5.4 }
    x = wX w + wDir w * wCm / i2d nX * 0.75

listen :: World -> World                      -- 今の列のこだまを計算し、B モードの絵の 1 列を書きかえる
listen w = w { wLine = line, wB = b, wPic = grayPic nX nRow (-66) (-12) b }
  where
    c = colNo w
    f = freq12 w
    line = aLine matAt (colX w) f (U.slice (c * nZ) nZ grain12)
    b = U.unsafeUpd (wB w) [ (j * nX + c, toDb (wTgc w) f (topV 0 (U.slice (4 * j) 4 line)) (4 * j + 2)) | j <- [0 .. nRow - 1] ]

geo12 :: Env -> (Float, Float, Float, Float, Float, Float)   -- 高さ、幅、上の y、3 つの図の左の x
geo12 env = let { h = min 500 (envH env - 290); w = h * d2f (wCm / dCm) } in (h, w, 132, 76, 76 + w + 76, 76 + 2 * w + 160)

-- 保存の前に、絵を作り直す（SVG に入れる画素の記録は、古いものから消えるため）
fresh :: World -> World
fresh w = (listen w) { wPicT = pScene12 (wShade w) }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Ultrasound echo: depth = speed of sound x time / 2"
      "drag: move the probe   space: automatic   up/down: frequency   T: depth compensation   R: restart   S: save"
  , putPic (wPicT w) 180 240 x1 y wd h
  , putPic (wPic w) nX nRow x2 y wd h
  , note "slice model (true shape)" x1 (y - 34) inkC
  , note "B-mode (echo -> brightness)" x2 (y - 34) ambC
  , note "A-mode: this column" x3 (y - 34) inkC
  , Pictures [ Pictures [sayR (show z ++ " cm") (x1 - 6) (zy (i2d z) + 5) 14 (col dimC), sayR (show z ++ " cm") (x2 - 6) (zy (i2d z) + 5) 14 (col dimC), sayR (fmtN (2 * i2d z / sound12) 0 ++ " us") (x3 - 6) (zy (i2d z) + 5) 14 (col dimC)] | z <- [0, 2 .. 8 :: Int] ]
  , Color (col mintC) (rectTL (probe - 16) (y - 24) 32 22)
  , Color (colA 150 mintC) (Pictures [lineW 1 (probe, y) (probe, y + h), lineW 1 (probe - x1 + x2, y) (probe - x1 + x2, y + h)])
  -- 進むパルスと、もどるこだま（ゆっくり）
  , if far < dCm then Color (col ambC) (lineW 4 (probe - 14, zy far) (probe + 14, zy far)) else Blank
  , Pictures [ Color (colA (d2f (90 + 165 * min 1 (3 * sqrt (refl a b)))) iceC) (lineW 2.5 (probe - 11, zy z) (probe + 11, zy z)) | (zb, a, b) <- bs, let z = 2 * zb - far, far > zb, z > 0 ]
  -- A モード
  , plotAxes g ("echo (dB, " ++ (if wTgc w then "" else "not ") ++ "compensated)") "" [-60, -40, -20, 0] []
  , curveXY g iceC 1.5 [ (toDb (wTgc w) f (max (ix (wLine w) k) (ix (wLine w) (k + 1))) k, i2d k * 0.01) | k <- [0, 2 .. nZ - 1] ]
  -- 下：境目の表
  , noteS 15 ("frequency " ++ showNum f ++ " MHz (wavelength " ++ fmtN (sound12 / f * 10) 2 ++ " mm)   higher: finer detail, but less depth") 50 ty ambC
  , Pictures [ note (matName a ++ "-" ++ matName b ++ " " ++ fmtN (2 * z / sound12) 1 ++ " us " ++ fmtN z 2 ++ " cm R " ++ fmtN (refl a b * 100) 2 ++ " %") (50 + i2f (k `mod` 3) * ((envW env - 80) / 3)) (ty + 26 + i2f (k `div` 3) * 22) inkC
             | (k, (z, a, b)) <- zip [0 :: Int ..] (take 6 bs) ]
  , notes 50 (ty + 74) 18 dimC [ "fluid: black inside, bright behind it (no loss inside)   bone: a shadow behind it", "typical values for learning; no sideways blur, no slanted reflections" ]
  , drawSelfTest env selfTest ]
  where
    (h, wd, y, x1, x2, x3) = geo12 env
    f = freq12 w
    zy z = y + d2f (z / dCm) * h
    probe = x1 + (i2f (colNo w) + 0.5) / i2f nX * wd
    bs = bounds12 matAt (colX w)
    refl a b = reflR (ix matZ a) (ix matZ b)
    far = wClock w * 3
    g = G x3 y (max 160 (envW env - x3 - 50)) h (-70) 0 dCm 0
    ty = y + h + 54

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventMotion _ | wDrag w -> pure (follow w)
  EventKey (MouseButton LeftButton) Down _ _ | mx > x1 - 20 && mx < x1 + wd + 20 && my > y - 40 && my < y + h -> pure (follow w { wDrag = True })
  EventKey (MouseButton LeftButton) Up _ _ -> pure w { wDrag = False }
  _ -> case keyOf ev of
    Just (KC ' ') -> pure w { wAuto = not (wAuto w) }
    Just KU -> pure w { wIf = min (length fList12 - 1) (wIf w + 1) }
    Just KD -> pure w { wIf = max 0 (wIf w - 1) }
    Just (KC 't') -> pure w { wTgc = not (wTgc w) }
    Just (KC 'r') -> pure start12 { wClock = wClock w }
    Just (KC 's') -> saveSvg "ultrasound" env (draw env (fresh w)) >> pure w
    _ -> pure w
  where
    (mx, my) = mousePos env
    (h, wd, y, x1, _, _) = geo12 env
    follow q = q { wAuto = False, wX = clampv ((realToFrac ((mx - x1) / wd) - 0.5) * wCm) (-wCm / 2) (wCm / 2) }

-- ---------- やってみよう ----------
-- 1. 骨の上に探触子を置こう。骨のうしろのこだまはどうなる？ 液体のふくろのうしろは？
-- 2. ↑↓ で周波数を変えて 1 往復させよう。境目の線の細さと、深い所の見え方は？
-- 3. T で深さの補正を切ると、どこが暗くなる？
-- 4. ★ mat12 の筋肉の Z を 0.0004（空気）にすると、その先は見える？（検査でゼリーを塗る理由）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("深さ = 音速 × 時間 ÷ 2：100 µs で 7.7 cm、往復の計算で元にもどる", near (depthOf 100) 7.7 1e-9 && near (depthOf (2 * 3.21 / sound12)) 3.21 1e-12)
  , ("R は Z1 と Z2 を入れかえても同じ。跳ね返る分 R + 通る分 4Z1Z2/(Z1 + Z2)² = 1", and [ reflR a b == reflR b a && near (reflR a b + 4 * a * b / sq (a + b)) 1 1e-12 | a <- zs, b <- zs ])
  , ("同じ物質なら R = 0、筋肉と空気では 99.9 % 以上が跳ね返る、筋肉と骨は 30〜50 %", reflR 1.7 1.7 == 0 && reflR 1.7 0.0004 > 0.999 && reflR 1.7 7 > 0.3 && reflR 1.7 7 < 0.5)
  , ("境目が 3 cm にあると、こだまの山も 3 cm（±0.02 cm）。高さ = √R × 往復の弱まり（±2 %）", abs ((i2d pk + 0.5) * 0.01 - 3) < 0.02 && abs (ix e pk / (sqrt (reflR 1.36 1.7) * 10 ** (-2 * 0.5 * 3.5 * 3 / 20)) - 1) < 0.02)
  , ("周波数が高いほど、こだまの山は細い（2 MHz：" ++ show (width 2) ++ " 点、7.5 MHz：" ++ show (width 7.5) ++ " 点）", width 2 > 2 * width 7.5 && width 7.5 > 0)
  , ("周波数が高いほど、深い所（6 cm）のこだまは弱い", deep 7.5 < 0.1 * deep 2 && deep 7.5 > 0) ]
  where
    zs = U.toList matZ
    layer d _ z = if z < d then 1 else 2
    line d f = aLine (layer d) 0 f U.empty
    e = line 3 3.5
    pk = argMaxV e
    width f = let v = line 3 f in U.length (U.filter (> topV 0 v / 2) v)
    deep f = topV 0 (line 6 f)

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

secs :: Float -> Double                       -- 1 フレームの長さ（使いすぎないよう 0.05 秒まで）
secs dt = clampv (realToFrac dt) 0 0.05

topV :: Double -> Vec -> Double               -- 配列の最大（lo より小さければ lo）
topV = U.foldl' max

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

randnV :: Int -> R (U.Vector Double)          -- 標準正規乱数を n 個
randnV n = R (\s -> (U.generate n (gaussAt s), s + 2 * fromIntegral n * rngStep))

-- ---- 数の列 → 白黒の絵（w × h のマス、0 行目が上。色は作るときに 1 回だけ計算し、できた絵を使い回す）
-- a の値 lo → 黒、hi → 青白い白
grayPic :: Int -> Int -> Double -> Double -> Vec -> Picture
grayPic w h lo hi a = pixelImage w h 1 (\i j -> let v = clampv ((ix a (j * w + i) - lo) * k) 0 255 in (w8 (v * 0.95), w8 (v * 0.985), w8 v))
  where k = 255 / (if hi == lo then 1 else hi - lo)

-- w × h の絵を、左上 (x, y)、大きさ bw × bh に、枠をつけて置く
putPic :: Picture -> Int -> Int -> Float -> Float -> Float -> Float -> Picture
putPic pic w h x y bw bh = Pictures [imageTL x y bw bh w h pic, Color (col lineC) (frameTL 1 x y bw bh)]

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
