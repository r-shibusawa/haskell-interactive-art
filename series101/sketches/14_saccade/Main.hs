-- ============================================
-- 14 視線の跳び方 ─ 目は 1 秒に数回、すばやく跳ぶ（サッカード）。細かく見えるのは視線の中心だけなので、跳んで見てまわる。
-- 跳ぶ角度が大きいほど最高速度は上がるが、やがて頭打ちになる。この関係を「主系列」という。
-- モデル：脳の指令 = Vm·(1 − exp(−残りの角度 / C))（残りが大きいと頭打ち）を、目が時定数 Tp でおくれて追う。
--   de/dt = v、dv/dt = (指令 − v) / Tp　（RK4、dt = 0.5 ms）。まとが動いてから約 0.2 秒の反応時間のあとに跳ぶ。
-- マウス まと　A 自動のまと　M スローモーション　C 記録を消す　S 画面を保存（SVG）
-- （視線をはかってはいません。まとを追う「視線の模型」です）
-- ============================================
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.|.))
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

vm14, cc14, tp14, dt14, react14 :: Double
vm14 = 600                                    -- ★ 指令の速さの上限 [°/秒]
cc14 = 12                                     -- ★ 頭打ちになりはじめる角度 [°]
tp14 = 0.004                                  -- 目の動きのおくれの時定数 [秒]
dt14 = 0.0005                                 -- RK4 の刻み [秒]
react14 = 0.2                                 -- ★ 反応時間 [秒]

pxd :: Float                                  -- 画面の 1° の大きさ [ピクセル]
pxd = 22

saccStep :: Double -> S2 -> S2                -- まと goal へ 1 刻み（sA = 位置、sB = 速さ）
saccStep goal s = rk4Step (\(S2 e v) q -> let { m = q - e; cmd = signum m * vm14 * (1 - exp (negate (abs m) / cc14)) } in S2 v ((cmd - v) / tp14)) s goal dt14

data Run = Run { rAmp, rPeak, rDur :: !Double, rPos, rVel :: !(U.Vector Double) }

-- 角度 amp のサッカードを最後まで計算 → 位置・速さの列、最高速度、つづいた時間（30 °/秒 をこえていた長さ）
saccade :: Double -> Run
saccade amp = Run amp (max 0 (maxV vel)) (if U.null fast then 0 else i2d (U.last fast - U.head fast) * dt14) pos vel
  where
    states = take 601 (iterate (saccStep amp) (S2 0 0))
    pos = U.fromListN 601 (map sA states)
    vel = U.fromListN 601 (map sB states)
    fast = U.findIndices (> 30) vel

type P = (Double, Double)
data Jump = Jump { jFrom, jTo :: !P, jRun :: !Run, jK :: !Double }

-- wAim = まと、wGaze = 視線、wJump = 跳んでいる途中なら その記録、wWait = 反応時間のたまり、wTick = 自動のまとの時計、wTrail = 視線の跡（新しい順）、wRec = 跳んだ記録 (角度, 最高速度)、wRng = 乱数の状態
data World = World { wAim, wGaze :: !P, wJump :: !(Maybe Jump), wWait, wTick :: !Double, wAuto, wSlow, wSeen :: !Bool, wTrail :: [P], wRec :: [P], wLast :: !(Maybe Run), wRng :: !Word32 }

start14 :: World
start14 = World (0, 0) (0, 0) Nothing 0 0 True False False [] [] Nothing (seedOf 14)

main14 :: [P]                                 -- 主系列：モデルの曲線
main14 = [ (a, rPeak (saccade a)) | a <- [1, 3 .. 45] ]

main :: IO ()
main = runSketch (sketch "101-14 Saccades" start14)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure start14
  , skStep  = \env dt w -> pure (step env dt w)
  , skDraw  = draw
  , skEvent = event }

field :: Env -> (Float, Float)                -- 視野の枠の上の位置と高さ
field env = (90, max 200 (envH env - 420))

step :: Env -> Float -> World -> World
step env dt0 w0 = w2 { wTrail = forceList (take 90 (wGaze w2 : wTrail w2)) }
  where
    dt = min (realToFrac dt0) 0.06
    speed w = if wSlow w && maybe False (const True) (wJump w) then 0.1 else 1
    adv = dt * speed w0
    (fy, fh) = field env
    hx = realToFrac (envW env / 2 / pxd) - 2
    hy = realToFrac (fh / 2 / pxd) - 1
    w1 | wAuto w0 = let t = wTick w0 + adv
                        ((ax, ay), s) = runR ((,) <$> rndRange (negate hx) hx <*> rndRange (negate hy) hy) (wRng w0)
                    in if t > 1.1 then w0 { wTick = 0, wAim = (ax, ay), wRng = s } else w0 { wTick = t }
       | otherwise = case pointer env (wSeen w0) of
           Just (mx, my) | my > realToFrac fy && my < realToFrac (fy + fh) -> w0 { wAim = ((mx - realToFrac (envW env / 2)) / realToFrac pxd, (my - realToFrac (fy + fh / 2)) / realToFrac pxd) }
           _ -> w0
    -- 視線の模型
    w2 = case wJump w1 of
      Just j ->
        let k = min 600 (jK j + adv / dt14)
            q = ix (rPos (jRun j)) (floorI k) / rAmp (jRun j)
            mix f = f (jFrom j) + (f (jTo j) - f (jFrom j)) * q
        in if k * dt14 > rDur (jRun j) + 0.06
             then w1 { wGaze = jTo j, wRec = take 80 ((rAmp (jRun j), rPeak (jRun j)) : wRec w1), wJump = Nothing, wWait = 0 }
             else w1 { wGaze = (mix fst, mix snd), wJump = Just j { jK = k } }
      Nothing ->
        let d = hypot (fst (wAim w1) - fst (wGaze w1)) (snd (wAim w1) - snd (wGaze w1))
            wait = if d > 1.2 then wWait w1 + adv else 0
            run = saccade d
        in if wait > react14 then w1 { wWait = wait, wLast = Just run, wJump = Just (Jump (wGaze w1) (wAim w1) run 0) } else w1 { wWait = wait }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "How the eyes jump: a longer jump is faster (up to a limit)"
      ("Mouse: target | A: automatic target (" ++ (if wAuto w then "on" else "off") ++ ") | M: slow motion (" ++ (if wSlow w then "1/10" else "off") ++ ") | C: clear the dots | S: save")
  , Color (col panelC) (rectTL 20 fy (envW env - 40) fh)
  , Pictures [ Color (colA (200 * (1 - i2f i / i2f n)) coralC) (lineW 2 (spot p) (spot q)) | (i, p, q) <- zip3 [0 :: Int ..] (wTrail w) (drop 1 (wTrail w)), dist2 (spot p) (spot q) > 0.01 ]
  , Color (col goldC) (Pictures [ringAt ax ay 26 2, circleAt ax ay 7])
  , Color (colA 50 coralC) (circleAt ex ey (2 * pxd))
  , Color (col coralC) (circleAt ex ey 11)
  , note "gold = target   coral = model of the gaze (circle: the sharp centre, about 2 deg)" 34 (fy + 22) inkC
  , Color (col inkC) (lineW 2 (34, fy + fh - 16) (34 + 10 * pxd, fy + fh - 16))
  , note "10 deg" (34 + 10 * pxd + 8) (fy + fh - 11) inkC
  -- 左下：いちばん新しいサッカード
  , plotAxes g1 "time from the start [ms]" "last jump: position [deg] (gold), speed (coral)" [0, 40 .. 160] [0, 20, 40]
  , case wLast w of
      Nothing -> Blank
      Just r -> Pictures
        [ drawCurve g1 goldC 2.5 ms (U.take 321 (rPos r))
        , drawCurve g1 { gy1 = 650 } coralC 2.5 ms (U.take 321 (rVel r))
        , notes (gx g1 + gw g1 * 0.5) (gy g1 + 22) 20 inkC ["angle " ++ fmtN (rAmp r) 1 ++ " deg", "peak " ++ fmtN (rPeak r) 0 ++ " deg/s", "lasted " ++ fmtN (rDur r * 1000) 0 ++ " ms"] ]
  -- 右下：主系列
  , plotAxes g "angle of the jump [deg]" "main sequence: peak speed [deg/s]" [0, 10 .. 40] [0, 200 .. 600]
  , curveXY g tealC 2 main14
  , Color (colA 200 coralC) (Pictures [ circleAt (gX g a) (gY g v) 8 | (a, v) <- wRec w ])
  , note "teal = model curve" tx (gy g + 16) tealC
  , note ("dots = " ++ show (length (wRec w)) ++ " jumps") tx (gy g + 36) coralC
  , notes tx (gy g + 74) 20 inkC ["5 deg: " ++ fmtN v5 0 ++ " deg/s", "41 deg: " ++ fmtN v41 0 ++ " deg/s", "about 8 x the angle,", "only " ++ fmtN (v41 / v5) 1 ++ " x the speed"]
  , note "real big saccades often stop short and jump again. Learning model; it does not measure your gaze" 80 (envH env - 22) dimC
  , drawSelfTest env selfTest ]
  where
    (fy, fh) = field env
    spot (x, y) = (envW env / 2 + d2f x * pxd, fy + fh / 2 + d2f y * pxd)
    (ax, ay) = spot (wAim w)
    (ex, ey) = spot (wGaze w)
    n = max 1 (length (wTrail w))
    ms i = i2d i * dt14 * 1000
    yy = fy + fh + 44
    g1 = G 80 yy (envW env * 0.36) (envH env - yy - 86) 0 160 0 45
    g = let x = gx g1 + gw g1 + 90 in G x yy (envW env - x - 260) (gh g1) 0 45 0 650
    tx = gx g + gw g + 16
    v5 = snd (at' main14 2 (0, 1))
    v41 = snd (at' main14 20 (0, 1))

event :: Env -> Event -> World -> IO World
event env ev w0 = case keyOf ev of
  Just (KC 'a') -> pure w { wAuto = not (wAuto w) }
  Just (KC 'm') -> pure w { wSlow = not (wSlow w) }
  Just (KC 'c') -> pure w { wRec = [] }
  Just (KC 's') -> saveSvg "saccade" env (draw env w) >> pure w
  _ -> pure w
  where w = w0 { wSeen = wSeen w0 || isMotion ev }

-- ---------- やってみよう ----------
-- 1. A を切って、まとをゆっくり動かそう。視線はなめらかに追う？ それとも小さく跳ぶ？（この模型には、なめらかに追う動きは入っていない）
-- 2. M のスローモーションで、大きく跳ぶときと小さく跳ぶときの速さの形をくらべよう
-- 3. 10° と 40° では、つづく時間はどのくらいちがう？
-- 4. ★ vm14 を 300 にすると、主系列の曲線はどう変わる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("どの角度でも、まとの位置で止まる（1° 〜 40°、ずれ 0.1 % 以内、行きすぎなし）", and [ near (ix (rPos r) 600 / rAmp r) 1 1e-3 && maxV (rPos r) <= rAmp r * 1.001 | r <- rs ])
  , ("最高速度は、跳ぶ角度が大きいほど高い（" ++ fmtN (peak 0) 0 ++ " → " ++ fmtN (peak 7) 0 ++ " °/秒）", rising (map rPeak rs))
  , ("ふえ方はだんだん小さくなり（頭打ち）、上限 " ++ showNum vm14 ++ " °/秒 をこえない", rising (map negate slopes) && peak 7 < vm14 && peak 7 / peak 6 < 1.12)
  , ("つづく時間は角度とともに長くなり、10° で " ++ fmtN (dur 3 * 1000) 0 ++ " ms、40° でも 0.2 秒より短い", rising (map rDur rs) && dur 3 > 0.03 && dur 3 < 0.1 && dur 7 < 0.2)
  , ("最高速度は、最初の指令 Vm·(1 − exp(−角度/C)) をこえない（目のおくれの分だけ低い）", and [ rPeak r <= vm14 * (1 - exp (negate (rAmp r) / cc14)) + 1e-9 | r <- rs ])
  , ("左右は対称：−10° は +10° の符号を逆にしたもの", near9 (ix (rPos (saccade (-10))) 600) (negate (ix (rPos (saccade 10)) 600))) ]
  where
    am = [1, 2, 5, 10, 15, 20, 30, 40]
    rs = map saccade am
    peak i = at' (map rPeak rs) i 0
    dur i = at' (map rDur rs) i 0
    rising xs = and (zipWith (<) xs (drop 1 xs))
    slopes = zipWith (/) (zipWith (-) (drop 1 (map rPeak rs)) (map rPeak rs)) (zipWith (-) (drop 1 am) am)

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

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\s -> (uniAt s 0, s + rngStep))

rndRange :: Double -> Double -> R Double      -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd

-- ---- 微分方程式を解く：4 次のルンゲ–クッタ法（RK4、刻み dt は固定）
-- 入力（刺激）u は 1 刻みのあいだ一定とみなし、刻みのまん中の時刻の値を使う。f 状態 入力 = 時間微分
data S2 = S2 { sA, sB :: !Double }            -- 状態（2 つの数）

rk4Step :: (S2 -> Double -> S2) -> S2 -> Double -> Double -> S2
rk4Step f y@(S2 a b) u dt = S2 (up a a1 a2 a3 a4) (up b b1 b2 b3 b4)
  where
    k1@(S2 a1 b1) = f y u
    k2@(S2 a2 b2) = f (go (dt / 2) k1) u
    k3@(S2 a3 b3) = f (go (dt / 2) k2) u
    S2 a4 b4 = f (go dt k3) u
    go h (S2 p q) = S2 (a + h * p) (b + h * q)
    up v p q r s = v + (dt / 6) * (p + 2 * q + 2 * r + s)

-- ---- ディジタルフィルタ（2 次の IIR = バイカッド。係数は RBJ の「クックブック」の形）。標本化周波数 fsOf [Hz]
data BQ = BQ { b0, b1, b2, a1, a2, fsOf :: !Double }
data Kind = LP | BP                           -- 低域通過、帯域通過（f0 で利得 1）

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

-- ys の i 番目を x = xOf i に。長いときは間引いて 700 点まで
drawCurve :: G -> RGB -> Float -> (Int -> Double) -> U.Vector Double -> Picture
drawCurve g c sw xOf ys = curveXY g c sw [ (xOf i, U.unsafeIndex ys i) | i <- [0, stride .. n - 1] ]
  where n = U.length ys
        stride = max 1 ((n + 699) `div` 700)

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

ringAt :: Float -> Float -> Float -> Float -> Picture   -- 直径 d、太さ wt の輪
ringAt x y d wt = Translate x y (ring (max 0 d / 2) wt)

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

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
