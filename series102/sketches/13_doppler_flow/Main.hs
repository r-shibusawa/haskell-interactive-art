-- ============================================
-- 13 ドップラーで血流を聞く 🔊 ─ 動いている血液の粒（赤血球）から跳ね返る超音波は、周波数が少しずれる：
--   Δf = 2 · f · v · cos θ / c　（f = 出した周波数、v = 血液の速さ、θ = 音の線と流れの角度、c = 1540 m/s）
-- 2 がつくのは「受けるとき」と「跳ね返すとき」の 2 回ずれるから。ずれは数百 Hz〜数 kHz で、ちょうど耳に聞こえる。
-- θ = 90° だと cos θ = 0 で、流れていても ずれは 0（聞こえない）
-- クリック 音を始める（音量は小さめ）　← → 角度　↑↓ 速さ　F 周波数　スペース 脈打つ／一定　M ざわざわ／純音　Q 音を消す　R 最初から
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.Fixed (mod')
import Data.List (foldl')
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word32, Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

csnd :: Double
csnd = 1540                                   -- 音速 [m/s]

fList13 :: [Double]                           -- ★ 出す周波数 [MHz]
fList13 = [2, 4, 8]

beat13 :: Double                              -- ★ 脈の間かく [秒]（模型）
beat13 = 0.9

master13 :: Double                            -- 全体の音量（0.1 以下にしておく）
master13 = 0.06

nH, nF :: Int                                 -- ずれの記録：横 260 列（約 5 秒）、たて 120
nH = 260
nF = 120

shiftHz :: Double -> Double -> Double -> Double          -- f [MHz]、v [m/s]、角度 [°] → Δf [Hz]
shiftHz fMHz v deg = 2 * fMHz * 1e6 * v * cos (deg * pi / 180) / csnd

exactShift :: Double -> Double -> Double -> Double       -- 2 回ぶんの正確な式（受ける側が動く + 出す側が動く）
exactShift fMHz v deg = let u = v * cos (deg * pi / 180) / csnd in fMHz * 1e6 * ((1 + u) / (1 - u) - 1)

pulseShape :: Double -> Double                -- 脈の形（模型）
pulseShape t = 0.25 + 0.75 * exp (negate (sq ((p - 0.18) / 0.09))) + 0.12 * exp (negate (sq ((p - 0.5) / 0.1)))
  where p = (t `mod'` beat13) / beat13

data World = World
  { wDeg, wSpeed :: !Double, wIf :: !Int, wBeat, wTone, wMute, wSound :: !Bool
  , wClock, wAcc :: !Double
  , wCells :: [(Double, Double)]              -- 血液の粒：横の位置 0〜1、中心からの距離 −1〜1
  , wHist :: !Vec                             -- 真ん中の速さの記録（古い順）
  , wNext :: !Double, wRng :: !Word32 }       -- 次に音を出す時刻と、音の乱数

grain13 :: Vec                                -- 帯のざらざら
cells13 :: [(Double, Double)]
(cells13, grain13) = withSeed 1300 $ do
  cs <- timesR 170 ((,) <$> rnd <*> rndRange (-0.95) 0.95)
  gs <- timesR 4096 (fmap (\u -> 0.35 + 0.65 * u) rnd)
  pure (forceList cs, U.fromList gs)

peakSpeed :: World -> Double -> Double        -- 管の真ん中の速さ
peakSpeed w t = wSpeed w * (if wBeat w then pulseShape t else 1)

start13 :: World
start13 = w0 { wClock = lastOr 0 ts, wHist = U.fromList (map (peakSpeed w0) ts) }
  where
    w0 = World 60 0.5 1 True False False False 0 0 cells13 U.empty 0 1313
    ts = take nH (drop 1 (iterate (+ 1 / 50) 0))

freq13 :: World -> Double
freq13 w = at' fList13 (wIf w) 4

main :: IO ()
main = runSketch (sketch "102-13 Doppler blood flow" start13)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure start13
  , skStep  = \_ dt w -> playFlow (flow (secs dt) w)
  , skDraw  = draw
  , skEvent = event }

flow :: Double -> World -> World
flow dt w = w { wClock = t, wAcc = acc - i2d n, wHist = if n > 0 then U.drop n (wHist w) U.++ U.replicate n v else wHist w
              , wCells = forceList [ (x', y) | (x, y) <- wCells w, let !x' = (x + v * (1 - y * y) * dt * 0.55) `mod'` 1 ] }
  where
    t = wClock w + dt
    v = peakSpeed w t
    acc = wAcc w + dt * 50
    n = max 0 (floorI acc)

-- 短い音を続けて鳴らす（重なっても、合計が全体の音量をこえない大きさにする）。純音 = ずれそのものの高さ。ざわざわ = 0 から「最大のずれ」までの、でたらめな高さの音を重ねる
playFlow :: World -> IO World
playFlow w
  | not (wSound w) || wMute w || a < 40 || wClock w < wNext w = pure w
  | wTone w = tone a (0.4 * master13) 0.24 >> pure w { wNext = wClock w + 0.12 }
  | otherwise = do
      let (us, s) = runSeed (wRng w) (timesR 2 rnd)
          loud = clampv (0.35 + 0.65 * sqrt (800 / max 200 a)) 0 1
      mapM_ (\u -> tone (u * a) (master13 * loud / 3.4) 0.35) us
      pure w { wNext = wClock w + 0.16, wRng = s }
  where
    a = abs (shiftHz (freq13 w) (peakSpeed w (wClock w)) (wDeg w))
    -- 高さは 1/24 オクターブごとにそろえる（作った音のファイルを使い回すため）
    tone hz vol len = playTone (d2f (2 ** (i2d (jsRound (24 * logBase 2 (clampv hz 60 10000))) / 24))) (d2f (min 0.1 vol)) len Sine

topHz :: World -> Double                      -- グラフのたての範囲
topHz w = headOr 32000 [ q | q <- [500, 1000, 2000, 4000, 8000, 16000, 32000], abs (shiftHz (freq13 w) (wSpeed w) (wDeg w)) * 1.15 <= q ]

-- ずれの記録の絵：速さのちがう粒がまざるので、0 から最大のずれまでの帯になる
bandPic :: World -> Picture
bandPic w = grayPic nH nF 0 1.1 (U.generate (nH * nF) cell)
  where
    top = topHz w
    ms = U.map (\v -> shiftHz (freq13 w) v (wDeg w)) (wHist w)
    base = floorI (wClock w * 50 - i2d nH)
    cell p | abs m > top / i2d nF && q * m > 0 && abs q <= abs m = U.unsafeIndex grain13 ((i * 131 + j * 57 + (base + i) * 17) .&. 4095)
           | otherwise = 0
      where (j, i) = p `quotRem` nH
            m = ix ms i
            q = (1 - (i2d j + 0.5) / i2d nF) * 2 * top - top

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Hearing blood flow with the Doppler effect: shift = 2 f v cos(angle) / c"
      "click: start the sound   left/right: angle   up/down: speed   F: frequency   space: pulsing / steady   M: whoosh / pure tone   Q: mute   R: restart"
  -- 左：血管と探触子
  , Color (col (60, 44, 50)) (rectTL x0 130 bw (envH env - 330))
  , Color (col (110, 40, 48)) (rectTL x0 (vy - vr) bw (2 * vr))
  , Color (col (214, 130, 130)) (Pictures [lineW 4 (x0, vy - vr) (x0 + bw, vy - vr), lineW 4 (x0, vy + vr) (x0 + bw, vy + vr)])
  , Pictures [ Color (col (236, d2f (110 + 60 * (1 - y * y)), 110)) (Translate (x0 + 8 + d2f x * (bw - 16)) (vy + d2f y * (vr - 8)) (Scale 1 0.67 (circleAt 0 0 9))) | (x, y) <- wCells w ]
  , Color (col inkC) (arrowLine 2.5 12 (cx + 80, vy + vr + 26) (cx + 120 + 100 * d2f v, vy + vr + 26))
  , note ("flow: centre v = " ++ fmtN (v * 100) 0 ++ " cm/s") (cx - 200) (vy + vr + 31) inkC
  , Color (colA 60 mintC) (lineW 22 (cx, vy) (prx, pry))
  , Pictures [ Color (col (if back then ambC else mintC)) (lineW 2.5 (x - 11 * si, y - 11 * co) (x + 11 * si, y + 11 * co))
             | k <- [0 .. 6 :: Int], let q = ((i2d k + wClock w * 0.8) / 7) `mod'` 1, let back = odd k, let s = d2f (if back then q else 1 - q)
             , let x = cx + (prx - cx) * s, let y = vy + (pry - vy) * s ]
  , Color (col mintC) (Polygon [ (prx + p * co + q * si, pry - p * si + q * co) | (p, q) <- [(-4, -17), (42, -17), (42, 17), (-4, 17)] ])
  , note "probe" (max (x0 + 8) (min (x0 + bw - 60) (prx - 90))) (max 180 (pry + 4)) mintC
  , Color (col inkC) (arcAt 2 cx vy 84 84 (-a) 0)
  , noteS 16 (showNum (wDeg w) ++ " deg") (cx + 50) (vy - 14) inkC
  , note "green: sound sent   amber: echo" (x0 + 12) (vy + vr + 74) dimC
  -- 右上：ずれの時間変化
  , plotAxes g "time (s), right end = now" "shift (kHz); brightness = how many cells" [-5, -4, -3, -2, -1, 0] [-top / 1000, 0, top / 1000]
  , putPic (bandPic w) nH nF (gx g) (gy g) (gw g) (gh g)
  , Color (col dimC) (lineW 1 (gx g, gy g + gh g / 2) (gx g + gw g, gy g + gh g / 2))
  , drawCurve g ambC 2 [ i2d (i - nH) / 50 | i <- [0 .. nH - 1] ] (U.map (\q -> shiftHz f q (wDeg w) / 1000) (wHist w))
  , tagNote "above 0: toward the probe   below: away" (gx g + 14) (gy g + gh g - 12) dimC
  -- 右下：角度とずれ
  , plotAxes h "angle (deg)" "cos(angle) sets the shift" [0, 45, 90, 135, 180] [-1, 0, 1]
  , hLine h (col lineC) 1 0
  , curveXY h iceC 2.5 [ (q, cos (q * pi / 180)) | k <- [0 .. 60 :: Int], let q = 3 * i2d k ]
  , dotAt h ambC 12 (wDeg w) (cos (wDeg w * pi / 180))
  , noteS 17 ("now " ++ fmtN hz 0 ++ " Hz") tx ty ambC
  , note ("at top speed " ++ fmtN hzTop 0 ++ " Hz") tx (ty + 28) inkC
  , note ("= " ++ fmtN (abs hzTop / (f * 1e6) * 100) 3 ++ " % of f") tx (ty + 52) dimC
  , notes tx (ty + 80) 20 (if wDeg w == 90 then roseC else iceC)
      (if wDeg w == 90 then ["at 90 deg: it flows,", "but the shift is 0"] else if wDeg w < 90 then ["flow toward the probe:", "higher pitch"] else ["flow away from the probe:", "lower pitch"])
  -- 下の説明
  , note ("f = " ++ showNum f ++ " MHz   top speed " ++ fmtN (wSpeed w * 100) 0 ++ " cm/s   " ++ (if wBeat w then "pulsing flow (model)" else "steady flow")) x0 by ambC
  , note (if not (wSound w) then "sound: click to start (quiet)" else if wMute w then "sound: muted (Q)" else "sound: " ++ (if wTone w then "pure tone (shift at the centre)" else "whoosh (many speeds mixed)") ++ "   volume " ++ showNum master13) x0 (by + 26) (if wSound w then okC else ambC)
  , notes x0 (by + 50) 19 dimC ["fast in the middle, slow near the wall (parabola model)", "round tube: all speeds 0..max equally often -> a band"]
  , note "for learning, not medical: every signal is a computed model" x0 (by + 94) ambC
  , drawSelfTest env selfTest ]
  where
    f = freq13 w
    v = peakSpeed w (wClock w)
    hz = shiftHz f v (wDeg w)
    hzTop = shiftHz f (wSpeed w) (wDeg w)
    top = topHz w
    x0 = 50
    bw = envW env * 0.44
    vy = 440
    vr = 62
    cx = x0 + bw / 2
    a = d2f (wDeg w * pi / 180)
    (si, co) = (sin a, cos a)
    len = min 290 (270 / max 0.35 si)
    (prx, pry) = (cx + len * co, vy - len * si)
    left = x0 + bw + 90
    wide = envW env - left - 50
    g = G left 140 wide (max 180 (envH env * 0.33)) (-i2d nH / 50) 0 (-top / 1000) (top / 1000)
    h = G left (gy g + gh g + 84) (wide * 0.5) (max 110 (envH env - gy g - gh g - 180)) 0 180 (-1) 1
    tx = gx h + gw h + 26
    ty = gy h + 14
    by = envH env - 178

event :: Env -> Event -> World -> IO World
event _ ev w0 = case ev of
  EventKey (MouseButton _) Down _ _ -> pure w
  _ -> case keyOf ev of
    Nothing -> pure w0
    Just KR -> pure w { wDeg = min 180 (wDeg w + 5) }
    Just KL -> pure w { wDeg = max 0 (wDeg w - 5) }
    Just KU -> pure w { wSpeed = min 1.5 (tenth (wSpeed w + 0.1)) }
    Just KD -> pure w { wSpeed = max 0 (tenth (wSpeed w - 0.1)) }
    Just (KC 'f') -> pure w { wIf = (wIf w + 1) `mod` length fList13 }
    Just (KC ' ') -> pure w { wBeat = not (wBeat w) }
    Just (KC 'm') -> pure w { wTone = not (wTone w) }
    Just (KC 'q') -> pure w { wMute = not (wMute w) }
    Just (KC 'r') -> pure w { wDeg = 60, wSpeed = 0.5, wIf = 1, wBeat = True, wTone = False, wMute = False }
    _ -> pure w
  where
    w = w0 { wSound = True }                  -- 音は、クリックかキー入力のあとに出す
    tenth x = i2d (jsRound (x * 10)) / 10

-- ---------- やってみよう ----------
-- 1. → で角度を 60° から 90° に近づけよう。音はどうなる？ 90° をこえると、グラフは？
-- 2. M で純音にして、脈に合わせて高さが変わるのを聞こう
-- 3. Δf から速さを計算するには、角度が必要。60° のつもりが 65° だったら、速さは何 % ずれる？（80° のときの 85° は？）
-- 4. ★ beat13 を 0.6 にすると？ ★ pulseShape の形を変えて、別の「模型の脈」を作ろう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("手計算と一致：4 MHz、50 cm/s、60° で Δf = 2 × 4e6 × 0.5 × 0.5 / 1540 = 1298.7 Hz", near (shiftHz 4 0.5 60) (2e6 / 1540) 1e-6)
  , ("90° ではずれが 0、角度 θ と 180° − θ では逆向きの同じ大きさ", abs (shiftHz 4 1.5 90) < 1e-9 && and [ near (shiftHz 4 1 d) (negate (shiftHz 4 1 (180 - d))) 1e-9 | d <- [0, 20, 45, 70] ] && shiftHz 4 1 0 > 5000)
  , ("2 回ずれる正確な式との差は 0.1 % 以下（血液の速さは音速よりずっとおそいから。" ++ fmtN (worst * 100) 3 ++ " %）", worst < 1e-3 && worst > 0)
  , ("ずれは、速さにも周波数にも比例", near (shiftHz 4 1 30) (2 * shiftHz 4 0.5 30) 1e-9 && near (shiftHz 8 1 30) (4 * shiftHz 2 1 30) 1e-9)
  , ("近づく 1 つの粒の往復の位相を FFT した山（" ++ fmtN pk 0 ++ " Hz）が、式の Δf と 1 目もり以内で一致", abs (pk - shiftHz 4 0.5 60) <= 1 / (i2d n * dt))
  , ("脈の模型は同じ形をくり返し、いつも正。全体の音量は 0.1 以下", and [ q > 0.2 && q <= 1.05 && near q (pulseShape (t + beat13)) 1e-9 | t <- takeWhile (< 3) (iterate (+ 0.01) 0), let q = pulseShape t ] && master13 <= 0.1) ]
  where
    worst = foldl' max 0 [ abs (shiftHz 8 v d / exactShift 8 v d - 1) | v <- [0.1, 0.5, 1.5], d <- [0, 40, 120] ]
    n = 1024
    dt = 5e-5
    u = 0.5 * cos (pi / 3)
    phase k = -4 * pi * 4e6 * ((0.03 - u * i2d k * dt) / csnd)
    (re, im) = fftRun False (U.generate n (cos . phase)) (U.generate n (sin . phase))
    pk = i2d (argMaxV (U.take (n `div` 2) (U.zipWith hypot re im))) / (i2d n * dt)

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

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

lastOr :: a -> [a] -> a
lastOr d xs = if null xs then d else last xs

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

sq :: Double -> Double
sq v = v * v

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

timesR :: Int -> R a -> R [a]                 -- n 回くり返して結果を順に集める
timesR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else m >>= \x -> x `seq` go (k - 1) (x : acc)

runSeed :: Word32 -> R a -> (a, Word32)       -- 状態 s から続けて引き、結果と次の状態
runSeed s m = runR m s

-- ---- 数の列 → 白黒の絵（w × h のマス、0 行目が上。色は作るときに 1 回だけ計算し、できた絵を使い回す）
-- a の値 lo → 黒、hi → 青白い白
grayPic :: Int -> Int -> Double -> Double -> Vec -> Picture
grayPic w h lo hi a = pixelImage w h 1 (\i j -> let v = clampv ((ix a (j * w + i) - lo) * k) 0 255 in (w8 (v * 0.95), w8 (v * 0.985), w8 v))
  where k = 255 / (if hi == lo then 1 else hi - lo)

-- w × h の絵を、左上 (x, y)、大きさ bw × bh に、枠をつけて置く
putPic :: Picture -> Int -> Int -> Float -> Float -> Float -> Float -> Picture
putPic pic w h x y bw bh = Pictures [imageTL x y bw bh w h pic, Color (col lineC) (frameTL 1 x y bw bh)]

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

-- 円弧（中心 (x, y)、幅 w、高さ h のだ円の、角 a0〜a1。p5.js の arc と同じ向き）
arcAt :: Float -> Float -> Float -> Float -> Float -> Float -> Float -> Picture
arcAt sw x y w h a0 a1 = polyline sw [ (x + w / 2 * cos t, y + h / 2 * sin t) | k <- [0 .. 40 :: Int], let t = a0 + (a1 - a0) * i2f k / 40 ]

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
