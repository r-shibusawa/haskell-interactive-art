-- ============================================
-- 07 スピンの歳差運動 ─ 水素の原子核は小さな磁石のようにふるまう。強い磁場 B0 の中で、たくさんの核を合わせた「磁化 M」は、
-- ふつうは磁場の向き（z）にそろっている。90°パルスで横に倒すと、ラーモア周波数 f = 42.58 MHz/T × B0 で首を振りながら回り、
-- まわりのコイルに信号を出す。そして 横の成分は T2 で消え、縦の成分は T1 でもとにもどる（ブロッホ方程式）。
-- ここでは 1 本の矢印（古典的な磁化ベクトル）で考える。量子の「スピン」とブロッホ球は series25 へ
-- スペース 90°パルス　1 30°　2 180°　↑↓ 磁場 B0　V いっしょに回る座標　A 自動　R 最初から　S 保存
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.|.))
import Data.Fixed (mod')
import Data.List (foldl')
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

t1A, t2A :: Double                            -- ★ 緩和の時間 [ms]（学習用の値。いつも T2 ≦ T1）
t1A = 900
t2A = 200

bList07 :: [Double]                           -- 磁場の強さ [T]
bList07 = [0.5, 1, 1.5, 3, 7]

slow07, turn07 :: Double
slow07 = 0.1                                  -- ★ 緩和の時間の進み方（画面の 1 秒 = 100 ms）
turn07 = 1.5                                  -- 1.5 T のとき、画面で 1 秒に何回まわすか（本物は 1 秒に約 6400 万回）

larmorMHz :: Double -> Double
larmorMHz b = gammaMHz * b

data Rec = Rec { rT, rXY, rZ, rSig :: !Double }   -- 記録：時刻、横、縦、コイルの信号

data World = World
  { wIb :: !Int, wMag :: !Mag, wTime, wTurn, wSince :: !Double
  , wTrace :: [Rec]                           -- 最近の 1500 ms。新しい順
  , wFlip :: !(Maybe (Double, Double))        -- パルスの途中なら（倒す角度、もう倒した角度）[°]
  , wCorot, wAuto :: !Bool }

start07 :: World
start07 = World 2 restM 0 0 0 [] (Just (90, 0)) False True

startFlip :: Double -> World -> World         -- パルス。画面では 0.5 秒かけて倒して見せる（本物は 1 ミリ秒ほどで、そのあいだの緩和は無視する）
startFlip deg w = case wFlip w of
  Nothing -> w { wFlip = Just (deg, 0) }
  Just _ -> w

fieldT :: World -> Double
fieldT w = at' bList07 (wIb w) 1.5

main :: IO ()
main = runSketch (sketch "102-07 Spin precession" start07)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure start07
  , skStep  = \_ dt w -> pure (stepAll (secs dt) w)
  , skDraw  = draw
  , skEvent = event }

stepAll :: Double -> World -> World
stepAll dt w0 = if wAuto w1 && wSince w1 > 1100 then startFlip 90 w1 else w1
  where
    turn = (wTurn w0 + 2 * pi * turn07 * fieldT w0 * dt / 1.5) `mod'` (2 * pi)
    w = w0 { wTurn = turn }
    w1 = case wFlip w of
      Just (deg, done) ->
        let d = min (deg - done) (deg * dt / 0.5)
            over = done + d >= deg - 1e-9
        in w { wMag = rotMy (d * pi / 180) (wMag w), wFlip = if over then Nothing else Just (deg, done + d), wSince = if over then 0 else wSince w }
      Nothing ->
        let ms = dt * 1000 * slow07
            m = freeM ms t1A t2A 0 (wMag w)
            t = wTime w + ms
            !r = Rec t (magXY m) (mZ m) (mX m * cos turn + mY m * sin turn)
        in w { wMag = m, wTime = t, wSince = wSince w + ms, wTrace = forceList (r : takeWhile ((>= t - 1500) . rT) (wTrace w)) }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Spin precession: the tipped magnetisation comes back while turning"
      "space: 90 deg pulse   1: 30 deg   2: 180 deg   up/down: field B0   V: turn with it   A: automatic   R: restart   S: save"
  , Color (col lineC) (Pictures [ellipseAt 1.5 cx cy r r 0, polyline 1.5 [ p (Mag (cos a) (sin a) 0) | k <- [0 .. 72 :: Int], let a = i2d k * pi / 36 ]])
  , Color (col dimC) (Pictures [arrowLine 1.5 12 (p (Mag 0 0 (-1.1))) (p (Mag 0 0 1.25)), arrowLine 1.5 9 (cx, cy) (p (Mag 1.15 0 0)), arrowLine 1.5 9 (cx, cy) (p (Mag 0 1.15 0))])
  , name "z (field B0)" (Mag 0 0 1.32) 10 8
  , name (if wCorot w then "x'" else "x") (Mag 1.27 0 0) (-4) 5
  , name (if wCorot w then "y'" else "y") (Mag 0 1.27 0) (-8) 4
  , Color (colA 150 iceC) (lineW 2 (cx, cy) shade)
  , Color (colA 70 iceC) (lineW 2 shade tip)
  , Color (col ambC) (arrowLine 5 16 (cx, cy) tip)
  -- コイル：横の成分が回ると電圧が出る
  , Color (col mintC) (Pictures [ ellipseAt 2.5 (coX + 7 * k) (coY + 4) 8 27 0 | k <- [0, 1, 2] ])
  , note "coil" (coX - 14) (coY + 50) mintC
  , noteS 17 ("field " ++ showNum b0 ++ " T (up/down) -> Larmor " ++ fmtN f 2 ++ " MHz") 50 (bottom - 168) ambC
  , note ("Mxy = " ++ fmtN (magXY m) 2 ++ "   Mz = " ++ fmtN (mZ m) 2 ++ "   length |M| = " ++ fmtN (lenM m) 2) 50 (bottom - 142) inkC
  , note ("T1 = " ++ showNum t1A ++ " ms, T2 = " ++ showNum t2A ++ " ms (model)  " ++ maybe "free recovery" (\(deg, _) -> showNum deg ++ " deg pulse") (wFlip w)) 50 (bottom - 118) inkC
  , notes 50 (bottom - 94) 20 dimC
      [ "turning is drawn about " ++ fmtN (f / (turn07 * b0 / 1.5)) 0 ++ " million times too slow,"
      , "relaxation 10 times too slow"
      , if wCorot w then "x', y' turn with M: the precession seems to stop" else "V: use axes that turn together with M" ]
  -- 右：時間の変化
  , plotAxes ga "time (ms)" "signal in the coil (Mxy turning, slowed down)" ticks [-1, 0, 1]
  , plotAxes gc "time (ms)" "Mxy and Mz (equilibrium M0 = 1)" ticks [-1, 0, 1]
  , Pictures [ hLine g (col lineC) 1 0 | g <- [ga, gc] ]
  , curve ga mintC 1.8 rSig
  , curve ga iceC 1 rXY
  , curve ga iceC 1 (negate . rXY)
  , curve gc iceC 2.5 rXY
  , curve gc ambC 2.5 rZ
  , legend (gx gc + gw gc - 270) (gy gc + gh gc - 42) [(iceC, "Mxy: fades with T2"), (ambC, "Mz: returns with T1")]
  , drawSelfTest env selfTest ]
  where
    bottom = envH env
    cx = envW env * 0.23
    cy = envH env * 0.46
    r = min 200 (min (envW env * 0.18) (envH env * 0.28))
    -- 斜め上から見た絵にする（az だけ回して、el だけ見下ろす）
    p (Mag a b c) = let { az = 0.6; el = 0.35; x = a * cos az - b * sin az; y = a * sin az + b * cos az }
                    in (cx + r * d2f x, cy - r * d2f (c * cos el - y * sin el))
    name s v dx dy = let (x, y) = p v in note s (x + dx) (y + dy) dimC
    m = wMag w
    -- 水素の磁化は、磁場の先（+z）から見て時計まわりに首を振る
    ph = if wCorot w then 0 else negate (wTurn w)
    seen = Mag (mX m * cos ph - mY m * sin ph) (mX m * sin ph + mY m * cos ph) (mZ m)
    tip = p seen
    shade = p seen { mZ = 0 }
    (coX, coY) = p (Mag 1.5 0 0)
    b0 = fieldT w
    f = larmorMHz b0
    left = envW env * 0.5
    gb = (envH env - 320) / 2
    t0 = max 0 (wTime w - 1500)
    ga = G left 130 (envW env - left - 50) gb t0 (t0 + 1500) (-1) 1.05
    gc = ga { gy = 130 + gb + 80 }
    ticks = takeWhile (<= t0 + 1500) (iterate (+ 300) (i2d (ceilI (t0 / 300)) * 300))
    curve g c sw get = curveXY g c sw [ (rT q, get q) | q <- wTrace w ]

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just (KC ' ') -> pure (startFlip 90 w { wAuto = False })
  Just (KC '1') -> pure (startFlip 30 w { wAuto = False })
  Just (KC '2') -> pure (startFlip 180 w { wAuto = False })
  Just KU -> pure w { wIb = min (length bList07 - 1) (wIb w + 1) }
  Just KD -> pure w { wIb = max 0 (wIb w - 1) }
  Just (KC 'v') -> pure w { wCorot = not (wCorot w) }
  Just (KC 'a') -> pure w { wAuto = not (wAuto w) }
  Just (KC 'r') -> pure start07
  Just (KC 's') -> saveSvg "precession" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. スペースで倒してから、Mz が 0.63 になるまで何 ms？（T1 と同じはず）Mxy が 0.37 になるのは？（T2）
-- 2. Mz がもどりきる前にもう一度 90°パルスを打つと、信号の大きさはどうなる？（08 の TR の話）
-- 3. V で「いっしょに回る座標」にすると、何が見えなくなって、何が見やすくなる？
-- 4. ★ t2A を 60 にすると？ 矢印の長さ |M| は、とちゅうで 1 より短くなる。なぜ？（向きがばらばらになるから）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("ラーモア周波数：1 T で 42.58 MHz、1.5 T で 63.87 MHz（±0.01）、磁場に比例", near (larmorMHz 1) 42.58 0.01 && near (larmorMHz 1.5) 63.87 0.01 && near (larmorMHz 3) (2 * larmorMHz 1.5) 1e-9)
  , ("90°パルスのあと：Mz = 0、Mxy = 1（1e-9）", near (mZ m) 0 1e-9 && near (magXY m) 1 1e-9)
  , ("t = T1 で Mz = 63.2 %、t = T2 で Mxy = 36.8 %", near (mZ (freeM t1A t1A t2A 0.3 m)) (1 - exp (-1)) 1e-12 && near (magXY (freeM t2A t1A t2A 0.3 m)) (exp (-1)) 1e-12)
  , ("500 回に刻んで進めても、1 回で進めても同じ（厳密な解だから。1e-9）", same many once && lenM many > 0.2)
  , ("でたらめなパルスと待ち時間を 3000 回くり返しても、長さ |M| は 1 をこえない（最大 " ++ fmtN top 3 ++ "）", top <= 1 + 1e-9 && top > 0.5 && t2A <= t1A)
  , ("式はブロッホ方程式を満たす（微小な時間の変化 = 右辺、差 < 1e-5）", near ((mX d - 0.3) / h) (-0.3 / t2A + 0.05) 1e-5 && near ((mY d + 0.5) / h) (0.5 / t2A + 0.03) 1e-5 && near ((mZ d - 0.2) / h) (0.8 / t1A) 1e-5) ]
  where
    m = rotMy (pi / 2) restM
    many = foldl' (\s _ -> freeM 0.7 t1A t2A 0.05 s) m [1 .. 500 :: Int]
    once = freeM 350 t1A t2A 0.05 m
    same a b = near (mX a) (mX b) 1e-9 && near (mY a) (mY b) 1e-9 && near (mZ a) (mZ b) 1e-9
    top = withSeed 77 (loop (3000 :: Int) restM 0)
    loop k q !best
      | k <= 0 = pure best
      | otherwise = do
          u <- rnd
          a <- rndRange (-3) 3
          t <- rndRange 0 300
          v <- rndRange (-1) 1
          let q1 = freeM t t1A t2A v ((if u < 0.5 then rotMx a else rotMy a) q)
          loop (k - 1) q1 (max best (lenM q1))
    h = 1e-4
    d = freeM h t1A t2A 0.1 (Mag 0.3 (-0.5) 0.2)

-- ==================================================
-- ここから下は「画像をつくる道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（読影室：炭色の部屋、青白い画像の光、こはく色の印）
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

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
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

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\s -> (uniAt s 0, s + rngStep))

rndRange :: Double -> Double -> R Double      -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd

-- ---- 磁化の道具（ブロッホ方程式を、磁場といっしょに回る座標で）。つり合いの磁化は (0, 0, 1)
-- 積分器は使わない：パルスは一瞬の回転、パルスのあいだは「厳密な解」（回転 + 指数関数の緩和）で進める
data Mag = Mag { mX, mY, mZ :: !Double }

restM :: Mag
restM = Mag 0 0 1

gammaMHz :: Double                            -- 水素の原子核の γ/2π [MHz/T]
gammaMHz = 42.577

rotMx, rotMy :: Double -> Mag -> Mag          -- x 軸・y 軸のまわりに a [rad] 回す
rotMx a (Mag x y z) = let { c = cos a; s = sin a } in Mag x (c * y - s * z) (s * y + c * z)
rotMy a (Mag x y z) = let { c = cos a; s = sin a } in Mag (c * x + s * z) y (negate s * x + c * z)

-- 時間 t [ms] の自由な動き：横は角速度 w [rad/ms] で回りながら T2 で消え、縦は T1 で 1 にもどる
freeM :: Double -> Double -> Double -> Double -> Mag -> Mag
freeM t t1 t2 w (Mag x y z) = Mag (e2 * (c * x - s * y)) (e2 * (s * x + c * y)) (1 + (z - 1) * e1)
  where
    e1 = exp (negate t / t1)
    e2 = exp (negate t / t2)
    c = cos (w * t)
    s = sin (w * t)

magXY, lenM :: Mag -> Double                  -- 横の成分の大きさと、全体の長さ
magXY m = hypot (mX m) (mY m)
lenM (Mag x y z) = sqrt (x * x + y * y + z * z)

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

-- 傾いただ円の輪郭：中心 (x, y)、半径 rx・ry、傾き phi（上がプラスの向き）
ellipseAt :: Float -> Float -> Float -> Float -> Float -> Float -> Picture
ellipseAt sw x y rx ry phi = polyline sw
  [ (x + a * cos phi + b * sin phi, y - a * sin phi + b * cos phi) | k <- [0 .. 48 :: Int], let t = 2 * pi * i2f k / 48, let a = rx * cos t, let b = ry * sin t ]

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
