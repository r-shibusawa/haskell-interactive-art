-- ============================================
-- 05 ざらざらは振動になる ─ 溝の並んだ面を指でなでると、指の皮ふは「指の速さ ÷ 溝の間隔」の回数だけゆれる。
--   周波数 f [Hz] = v [mm/s] ÷ λ [mm]
-- 指を速く動かすと周波数は上がる。それなのに、「粗さ」の印象は、速さではあまり変わらないとされる。なぜだろう？
-- 画面は手ざわりを出せない。見えるのは振動の計算、聞こえるのは同じ周波数の音（低い音は、小さなスピーカーでは聞こえない）。
-- ← → 指の速さ　↑↓ 溝の間隔　Z X 溝の角ばり　A 自動　R はじめから　Q 音　S 画面を保存（SVG）
-- （皮ふの受容器は series101、すべりを感じるロボットの指は series78）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Art.Runtime (isTestMode)
import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (SomeException, try)
import Control.Monad (forM_, unless, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.&.))
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (foldl')
import Data.Maybe (fromMaybe)
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

fsV :: Int                                    -- 1 秒 = 4096 点 → 周波数のめもりは 1 Hz ずつ
fsV = 4096

lams :: [Double]                              -- ★ 溝の間隔 [mm]
lams = [0.5, 1, 1.5, 2, 3, 4]

data World = World
  { wCom :: !Com, wLi :: !Int, wV, wSh, wClock, wPos, wPh :: !Double   -- 間隔の番号、速さ、角ばり、指の場所、振動の位相
  , wSpec :: !Spec, wPeak, wNext :: !Double }                           -- スペクトルと、いちばん強い周波数、次に音を足す時刻

start05 :: World
start05 = look (World com0 3 80 0.45 0 8 0 (Spec U.empty U.empty) 0 0)

lamOf :: World -> Double
lamOf w = at' lams (wLi w) 2

peakHz :: Vec -> (Double, Spec)               -- 波だけを見て、いちばん強い周波数
peakHz x = let s = powerSpec x (i2d fsV) in (ix (spHz s) (U.maxIndex (spP s)), s)

look :: World -> World
look w = let (f, s) = peakHz (grooveVib (lamOf w) (wV w) (wSh w) (i2d fsV) fsV) in w { wSpec = s, wPeak = f }

roughOf :: Double -> Double -> Double         -- ★ 粗さの印象（この教材で決めた模型）：間隔で大きく、速さではわずかに変わる
roughOf v lam = clampv (0.18 + 0.2 * logBase 2 (lam / 0.5) + 0.02 * logBase 2 (v / 80)) 0 1

main :: IO ()
main = runSketch (sketch "108-05 Roughness as vibration" start05)
  { skBack  = col linenC
  , skStart = \_ -> printSelfTest selfTest >> pure start05
  , skStep  = \env dt w -> runW wCom w (step (f2d (envTime env)) (secs dt) w)
  , skDraw  = draw
  , skEvent = event }

step :: Double -> Double -> World -> (World, [Snd])
step now dt w0 = (w3 { wNext = if ring then now + 0.3 else if cOn (wCom w3) then wNext w3 else 0 }, [ Bank [ (f * i2d k, wSh w3 ^ (k - 1)) | k <- [1 .. 5 :: Int] ] now 0.3 0.5 | ring ])
  where
    c = wClock w0 + dt
    w1 | cAuto (wCom w0) = w0 { wClock = c, wV = 10 * i2d (jsRound (8 * 2 ** (-1.6 * cos (2 * pi * c / 9) + 0.1))), wLi = at' [3, 1, 4, 2, 5] (floorI (c / 9) `mod` 5) 3 }
       | otherwise = w0
    w2 = if wV w1 /= wV w0 || wLi w1 /= wLi w0 then look w1 else w1
    f = wV w2 / lamOf w2
    pos = wPos w2 + wV w2 * dt / 10
    w3 = w2 { wPos = if pos >= 60 then pos - 60 else pos, wPh = let p = wPh w2 + f * dt / 10 in p - i2d (floorI p) }
    ring = cOn (wCom w3) && now >= wNext w3   -- 音のかけら（0.3 秒）を順に足して、鳴りつづける音にする

draw :: Env -> World -> Picture
draw env w = view env
  [ -- 上：指と溝の断面（10 倍ゆっくり）
    panelBox x0 y0 wd h
  , finger
  , fillArea (col slateC) [ (x0 + i, base - ground (i / px), y0 + h) | i <- takeWhile (< wd) [0, 3 ..] ++ [wd] ]
  , Color (col (mixCol slateC inkC 0.5)) (rectTL x0 (base + amp + 14) wd (y0 + h - base - amp - 14))
  , Color (col terraC) (if ax + al < x0 + wd then arrowR ax (y0 + 36) al 6 else Blank)
  , Color white (Pictures [lineW 2 (mx, ym) (mx + lam * px, ym), lineW 2 (mx, ym - 6) (mx, ym + 6), lineW 2 (mx + lam * px, ym - 6) (mx + lam * px, ym + 6)])
  , txt 14 whiteC (mx + lam * px + 12) (ym + 5) ("spacing " ++ plainN (lamOf w) ++ " mm")
  , txtR 14 whiteC (x0 + wd - 14) (ym + 5) "60 mm across. 10x slower, grooves drawn too high"
  , hudTitle env "Roughness becomes vibration"
      ("left/right: finger speed " ++ fmtN (wV w) 0 ++ " mm/s   up/down: spacing " ++ plainN (lamOf w) ++ " mm   Z X: sharp edges " ++ fmtN (wSh w) 2 ++ "   A: auto   R: restart   Q: sound   S: save")
    -- 中：振動の波、スペクトル、速さと周波数
  , plotAxes g1 "fingertip (0.1 s)" "time [s]" [0, 0.05, 0.1] []
  , drawCurve g1 terraC 2.5 [ (t, grooveH (wPh w + f * t) (wSh w)) | i <- [0 .. 500 :: Int], let t = i2d i / 5000 ]
  , plotAxes g2 "spectrum" "frequency [Hz]" [0, 100, 200, 300, 400] []
  , Color (col deepC) (Pictures [ rectTL (gX g2 (i2d i) - 1.5) (gY g2 v) 3 (gy g2 + gh g2 - gY g2 v) | i <- [1 .. 399], let v = sqrt (ix (spP (wSpec w)) i) / top, v > 0.02 ])
  , txtR 14 deepC (gx g2 + gw g2 - 8) (gy g2 + 20) ("strongest: " ++ fmtN (wPeak w) 0 ++ " Hz")
  , plotAxes g3 "frequency [Hz]" "finger speed [mm/s]" [0, 50, 100, 150, 200] [0, 100, 200, 300, 400]
  , Pictures [ Color (colA (if on then 255 else 120) (if on then terraC else slateC)) (lineW (if on then 3.5 else 1.5) (gX g3 0, gY g3 0) (gX g3 e, gY g3 (e / l))) | (i, l) <- zip [0 ..] lams, let { on = i == wLi w; e = min 200 (400 * l) } ]
  , dotAt g3 (col terraC) 14 (wV w) f
    -- 下：周波数と粗さの印象
  , txt 20 terraC x0 (y3 + 12) ("f = " ++ fmtN (wV w) 0 ++ " / " ++ plainN (lamOf w) ++ " = " ++ fmtN f 0 ++ " Hz")
  , bar 0 "frequency" (logBase 2 (f / 5) / logBase 2 80) terraC (fmtN f 0 ++ " Hz")
  , bar 1 "roughness (our model)" (roughOf (wV w) (lamOf w)) slateC (fmtN (roughOf (wV w) (lamOf w)) 2)
  , txt 14 dimC x0 (y3 + 60) "Speed moves the frequency a lot, the felt roughness only a little. Does the brain allow for its own finger speed?"
  , soundBadge env (wCom w), autoBadge env (wCom w), drawSelfTest env selfTest ]
  where
    lam = d2f (lamOf w)
    f = wV w / lamOf w
    (x0, y0) = (30, 96)
    wd = envW env - 60
    h = max 190 (envH env * 0.3)
    px = wd / 60
    base = y0 + h * 0.72
    amp = min 26 (9 + lam * 4)
    ground x = amp * d2f (grooveH (f2d x / lamOf w) (wSh w))
    -- 指：下は丸く、上はまっすぐ（カードの上の辺で切る）
    fx = x0 + d2f (wPos w) * px
    fy = base - (ground (d2f (wPos w)) * 0.55 + amp * 0.75) + 6
    fw = 118
    finger = Pictures
      [ Color (col skinC) (Polygon ((fx + fw / 2, y0) : [ (fx + fw / 2 * abs (cos a) ** 0.7 * signum (cos a), fy - 62 + 62 * sin a) | i <- [0 .. 40 :: Int], let a = pi * i2f i / 40 ] ++ [(fx - fw / 2, y0)]))
      , Color (col skinLiteC) (Pictures [rectTL (fx - 26) y0 52 (max 0 (fy - 112 - y0)), Polygon (clipHalf (\(_, y) -> y - max y0 (fy - 112)) (ellPts fx (fy - 112) 26 20))])
      , Color (colA 150 (186, 116, 92)) (Pictures [ arcLine 1.5 fx (fy - 40 - i2f k * 9) (37 - i2f k * 5) 25 0.4 (pi - 0.4) | k <- [0 .. 3 :: Int] ])
      , Color (col linenC) (Pictures [rectTL (x0 - 60) (y0 - 1) 60 h, rectTL (x0 + wd) (y0 - 1) 60 h]) ]
    ax = fx + fw / 2 + 12
    al = 20 + d2f (wV w) * 0.35
    mx = x0 + 24
    ym = y0 + h - 16
    y1 = y0 + h + 46
    colw = (wd - 60) / 3
    gh1 = envH env - y1 - 190
    g1 = G (x0 + 14) y1 (colw - 14) gh1 0 0.1 (-1.15) 1.15
    g2 = G (x0 + colw + 44) y1 (colw - 14) gh1 0 400 0 1.1
    g3 = G (x0 + 2 * colw + 78) y1 (colw - 18) gh1 0 200 0 400
    top = let p = spP (wSpec w) in if U.null p then 1 else sqrt (max 1e-12 (U.maximum p))
    y3 = y1 + gh1 + 68
    bx = x0 + 370
    bar :: Int -> String -> Double -> RGB -> String -> Picture
    bar i nm v c s = let y = y3 + 26 * i2f i in Pictures [txt 14 inkC bx y nm, hbar (bx + 230) (y - 12) (x0 + wd - bx - 310) 14 v c, txtR 14 inkC (x0 + wd) y s]

event :: Env -> Event -> World -> IO World
event env ev w = case (clickOf env ev, keyOf ev) of
  (Just _, _) -> done (if cUsed (wCom w) then w { wCom = (wCom w) { cAuto = not (cAuto (wCom w)) } } else w { wCom = firstClick (wCom w) })
  (_, Just (KC 'q')) -> done w { wCom = toggleSound (wCom w) }
  (_, Just k) -> fromMaybe (pure (key k)) (commonKey "roughness_vibration" env k wCom (\c q -> q { wCom = c }) (const start05) draw w)
  _ -> pure w
  where
    done q = runW wCom w (q, [])
    hand q = look q { wCom = manual (wCom q) }
    key k = case k of
      KL -> hand w { wV = max 20 (wV w - 10) }
      KR -> hand w { wV = min 200 (wV w + 10) }
      KU -> hand w { wLi = min (length lams - 1) (wLi w + 1) }
      KD -> hand w { wLi = max 0 (wLi w - 1) }
      KC 'z' -> hand w { wSh = max 0 (wSh w - 0.05) }
      KC 'x' -> hand w { wSh = min 0.8 (wSh w + 0.05) }
      _ -> w

-- ---------- やってみよう ----------
-- 1. 間隔 2 mm を 100 mm/s でなでるのと、間隔 1 mm を 50 mm/s でなでるのは、同じ周波数。手ざわりも同じだと思う？
-- 2. 洋服の生地やコームの歯を、ゆっくり・速くなでてみよう。「粗さ」は変わる？　音は変わる？
-- 3. Z で角ばりを 0 にすると、スペクトルの棒は何本になる？
-- 4. ★ roughOf の 0.02 を 0.2 にすると、「速さで粗さが変わる人」の模型になる。どちらが自分に近い？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("作った振動のいちばん強い周波数 = 速さ ÷ 間隔（18 通り、±1 Hz）", length runs == 18 && and runs)
  , ("速さを 2 倍にしても、間隔を半分にしても、周波数は 2 倍", near (hz 2 120 / hz 2 60) 2 0.05 && near (hz 1 60 / hz 2 60) 2 0.05)
  , ("角ばった溝には、2 倍・3 倍の周波数の成分もある（比は 0.45 ずつ）", near (h 2 / h 1) 0.45 0.01 && near (h 3 / h 2) 0.45 0.01 && sqrt (ix s 75) < 0.01 * h 1)
  , ("角ばり 0（正弦波の形）なら、成分は 1 つだけ", sqrt (ix q 100) < 1e-6 * sqrt (ix q 50))
  , ("粗さの模型：速さ 10 倍の変化より、間隔 8 倍の変化のほうがずっと大きい", dv > 0 && dl > 5 * dv)
  , ("溝の形は 1 間隔でくり返し、高さは ±1 の中", near (grooveH 0.3 0.6) (grooveH 5.3 0.6) 1e-9 && maxOf [ abs (grooveH (0.01 * i2d u) 0.6) | u <- [0 .. 99] ] <= 1 + 1e-9 && near (grooveH 0 0.6) 1 1e-12) ]
  where
    vibOf lam v sh = peakHz (grooveVib lam v sh (i2d fsV) fsV)
    hz lam v = fst (vibOf lam v 0.45)
    runs = [ near (hz lam v) (v / lam) 1 | lam <- lams, v <- [20, 90, 200] ]
    s = spP (snd (vibOf 2 100 0.45))
    h k = sqrt (ix s (50 * k))
    q = spP (snd (vibOf 2 100 0))
    dv = roughOf 200 2 - roughOf 20 2
    dl = roughOf 80 4 - roughOf 80 0.5

-- ==================================================
-- ここから下は「質感の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（布と石：生成りの麻、石板のねずみ色、素焼きの赤茶、うす青の釉薬）
type Vec = U.Vector Double                    -- 数の列

type P2 = (Double, Double)                    -- 平面の点（負荷量なら、軸 1 と軸 2 の目もり）

type RGB = (Float, Float, Float)

linenC, panelC, lineC, inkC, dimC, terraC, glazeC, deepC, slateC, ochreC, okC, badC, skinC, skinLiteC, whiteC :: RGB
linenC = (233, 226, 212)                      -- 背景（生成りの麻）
panelC = (248, 244, 236)
lineC = (208, 198, 181)
inkC = (46, 54, 64)                           -- 文字（石板の濃いねずみ色）
dimC = (104, 99, 92)
terraC = (178, 88, 56)
glazeC = (132, 176, 190)
deepC = (40, 108, 128)
slateC = (98, 112, 126)
ochreC = (192, 144, 70)
okC = (46, 112, 92)
badC = (186, 40, 40)
skinC = (222, 166, 140)
skinLiteC = (240, 206, 188)
whiteC = (255, 255, 255)

mixCol :: RGB -> RGB -> Double -> RGB         -- a から b へ t だけ混ぜる（t は 0〜1 にはさむ）
mixCol (a, b, c) (x, y, z) t0 = (m a x, m b y, m c z)
  where { t = d2f (clampv t0 0 1); m p q = p + (q - p) * t }

sq :: Double -> Double
sq v = v * v

secs :: Float -> Double                       -- 1 フレームの長さ（長すぎるときは 0.05 秒で切る）
secs dt = clampv (realToFrac dt) 0 0.05

plainN :: Double -> String                    -- 0.5 や 2 のような短い数（うしろの 0 は書かない）
plainN = tickN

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

f2d :: Float -> Double
f2d = realToFrac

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

sum' :: [Double] -> Double                    -- 前から順に足す
sum' = foldl' (+) 0

maxOf, minOf :: [Double] -> Double            -- 最大と最小（空なら ∓∞）
maxOf = foldl' max (-1 / 0)
minOf = foldl' min (1 / 0)

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

-- 配列の i 番目（なければ 0）
ix :: Vec -> Int -> Double
ix v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

near :: Double -> Double -> Double -> Bool    -- a と b の差が tol 以内
near a b tol = isFin a && abs (a - b) <= tol

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

-- 数を書く（小数 d 桁。"−0.00" は "0.00" に）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "−" else "") ++ (if d > 0 then ip ++ "." ++ fp else ip)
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

-- 目もりの数字（有効数字 3 桁、小数 2 桁まで。うしろの 0 は書かない）
tickN :: Double -> String
tickN v = if '.' `elem` s then dropEnd (== '.') (dropEnd (== '0') s) else s
  where s = fmtN (roundPrec 3 v) 2
        dropEnd p = reverse . dropWhile p . reverse

-- ---- 信号の道具：高速フーリエ変換（長さは 2 のべき乗）、スペクトル
-- 回転の表：長さ n（2 のべき乗）の cos と −sin
twiddle :: Int -> (Vec, Vec)
twiddle n = (U.generate h (\k -> cos (2 * pi * i2d k / i2d n)), U.generate h (\k -> negate (sin (2 * pi * i2d k / i2d n))))
  where h = n `div` 2

-- 高速フーリエ変換（re と im を、その場で書きかえる）
fftM :: (Vec, Vec) -> M.MVector s Double -> M.MVector s Double -> ST s ()
fftM (wr, wi) re im = rev 1 0 >> stage 2
  where
    n = M.length re
    rev !i !j = when (i < n) $ do
      let j' = flipBit (n `shiftR` 1) j
      when (i < j') (M.unsafeSwap re i j' >> M.unsafeSwap im i j')
      rev (i + 1) j'
    flipBit b j = if j .&. b /= 0 then flipBit (b `shiftR` 1) (j `xor` b) else j `xor` b
    stage !len = when (len <= n) $ do
      let h = len `shiftR` 1
          sk = n `quot` len
          block !i = when (i < n) (fly i 0 >> block (i + len))
          fly !i !k = when (k < h) $ do
            let a = i + k
                b = a + h
                c = U.unsafeIndex wr (k * sk)
                s = U.unsafeIndex wi (k * sk)
            rb <- M.unsafeRead re b
            ib <- M.unsafeRead im b
            ra <- M.unsafeRead re a
            ia <- M.unsafeRead im a
            let xr = rb * c - ib * s
                xi = rb * s + ib * c
            M.unsafeWrite re b (ra - xr)
            M.unsafeWrite im b (ia - xi)
            M.unsafeWrite re a (ra + xr)
            M.unsafeWrite im a (ia + xi)
            fly i (k + 1)
      block 0
      stage (len * 2)

data Spec = Spec { spHz, spP :: !Vec }        -- 周波数とパワー

powerSpec :: Vec -> Double -> Spec            -- ハン窓をかけたパワースペクトル（fs = 1 秒あたりの点の数）
powerSpec x fs = Spec (U.generate h (\i -> i2d i * fs / i2d n)) (U.generate h (\i -> if i == 0 then 0 else sq (ix re i) + sq (ix im i)))
  where
    len = U.length x
    n = headOr 1 (dropWhile (< len) (iterate (* 2) 1))
    h = n `div` 2
    (re, im) = runST $ do
      r <- U.thaw (U.generate n (\i -> if i < len then ix x i * (0.5 - 0.5 * cos (2 * pi * i2d i / i2d len)) else 0))
      m <- M.replicate n 0
      fftM (twiddle n) r m
      (,) <$> U.unsafeFreeze r <*> U.unsafeFreeze m

-- ---- 溝の並んだ面を指でなでたときの振動。間隔 lam [mm]、速さ v [mm/s] → 周波数 v/lam [Hz]
grooveH :: Double -> Double -> Double         -- 溝の形（1 周期 = 1、山が 1）
grooveH u sharp = go 1 1 0 0
  where go !k !a !s !n | k > (5 :: Int) = s / n
                       | otherwise = go (k + 1) (a * sharp) (s + a * cos (2 * pi * i2d k * u)) (n + a)

grooveVib :: Double -> Double -> Double -> Double -> Int -> Vec
grooveVib lam v sharp fs n = U.generate n (\i -> grooveH (i2d i / fs * v / lam) sharp)

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

unitPos :: Double -> Double -> Double -> Float
unitPos v a b = d2f (clampv ((v - a) / (b - a)) (-0.02) 1.02)

gX, gY :: G -> Double -> Float
gX g v = gx g + unitPos v (gx0 g) (gx1 g) * gw g
gY g v = gy g + gh g - unitPos v (gy0 g) (gy1 g) * gh g

-- カード・題（左上）・横軸の名前（右下）・目もりの数字
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g ttl xl xt yt = Pictures
  [ panelBox (gx g) (gy g) (gw g) (gh g)
  , Pictures [ txtC 14 dimC (gX g v) (gy g + gh g + 19) (tickN v) | v <- xt ]
  , Pictures [ txtR 14 dimC (gx g - 6) (gY g v + 5) (tickN v) | v <- yt ]
  , txt 14 inkC (gx g) (gy g - 10) ttl
  , txtR 14 dimC (gx g + gw g) (gy g + gh g + 38) xl ]

-- 折れ線。gloss の Line は細いので、太さ w のかわりに少しずつずらして重ねる（太い線は、線分ごとの四角）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) | w > 3.2 -> thickPath w pts
              | otherwise -> Pictures [ Translate dx dy (Line pts) | (dx, dy) <- shifts ]
  _ -> Blank
  where shifts | w <= 1.2 = [(0, 0)]
               | w <= 1.7 = [(0, 0), (0.4, 0.6)]
               | w <= 2.2 = [(-0.5, -0.5), (0.5, -0.5), (0.5, 0.5), (-0.5, 0.5)]
               | otherwise = [ (u, v) | u <- [-0.9, 0, 0.9], v <- [-0.9, 0, 0.9] ]

-- 値 (vx, vy) の位置に直径 d の点
dotAt :: G -> Color -> Float -> Double -> Double -> Picture
dotAt g c d vx vy = Color c (circleAt (gX g vx) (gY g vy) d)

-- (横の値, たての値) の列を折れ線に（長いときは間引いて 700 点まで）
drawCurve :: G -> RGB -> Float -> [P2] -> Picture
drawCurve g c sw ps = Color (col c) (polyline sw [ (gX g x, gY g y) | (k, (x, y)) <- zip [0 :: Int ..] ps, k `mod` stride == 0, isFin y ])
  where stride = max 1 (ceilI (i2d (length ps) / 700))

-- (x, 上の y, 下の y) の列の間をぬる（へこんだ形でも正しく出るように、たての帯に分ける）
fillArea :: Color -> [(Float, Float, Float)] -> Picture
fillArea c ps = Color c (Pictures [ Polygon [(x0, a0), (x1, a1), (x1, b1), (x0, b0)] | ((x0, a0, b0), (x1, a1, b1)) <- zip ps (drop 1 ps) ])

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env ps = Translate (negate (envW env) / 2) (envH env / 2) (Scale 1 (-1) (Pictures (Color (col linenC) (rectTL 0 0 (envW env) (envH env)) : ps)))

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

-- 左クリックの位置（p5.js の mouseX, mouseY）
clickOf :: Env -> Event -> Maybe (Float, Float)
clickOf env ev = case ev of
  EventKey (MouseButton LeftButton) Down _ (mx, my) -> Just (mx + envW env / 2, envH env / 2 - my)
  _ -> Nothing

-- 画面の文字は ASCII だけ
asciiText :: String -> String
asciiText = concatMap (\c -> case c of { '∞' -> "inf"; '−' -> "-"; _ -> [c] })

-- 大きさ sz・色 c の文字。(x, y) は文字の下の線の左はし・まん中・右はし
txt, txtC, txtR :: Float -> RGB -> Float -> Float -> String -> Picture
txt sz c x y s = Translate x y (Scale 1 (-1) (label 0 0 sz (col c) (asciiText s)))
txtC sz c x y s = txt sz c (x - textW s sz / 2) y s
txtR sz c x y s = txt sz c (x - textW s sz) y s

textW :: String -> Float -> Float             -- 文字の幅（だいたい）
textW s size = i2f (length (asciiText s)) * size * 0.72

-- 左上の見出しと操作の説明（3 つの空白で区切った項目ごとに折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (Pictures [ txt 20 inkC (32 + d) 40 t | d <- [0, 0.7] ] : [ txt 14 dimC 32 (64 + 20 * i2f i) l | (i, l) <- zip [0 ..] (go "" (items s)) ])
  where
    items q = case q of
      "" -> []
      _ -> let (a, rest) = cut q in a : items rest
    cut q = case q of
      (' ' : ' ' : ' ' : rest) -> ("", dropWhile (== ' ') rest)
      (c : rest) -> let (a, r) = cut rest in (c : a, r)
      [] -> ("", "")
    go cur [] = [ cur | not (null cur) ]
    go cur (it : its)
      | null cur = go it its
      | textW (cur ++ "    " ++ it) 14 <= envW env - 64 = go (cur ++ "    " ++ it) its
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

panelBox :: Float -> Float -> Float -> Float -> Picture -- うすい枠のついたカード
panelBox x y w h = Pictures [Color (col panelC) (rectTL x y w h), Color (col lineC) (frameTL 1 x y w h)]

pill :: Float -> Float -> Float -> Float -> Picture     -- 両はしの丸い棒（左上 x y、幅 w、高さ h）
pill x y w h = Pictures [rectTL (x + h / 2) y (max 0 (w - h)) h, circleAt (x + h / 2) (y + h / 2) h, circleAt (x + max h w - h / 2) (y + h / 2) h]

hbar :: Float -> Float -> Float -> Float -> Double -> RGB -> Picture   -- 横の棒（0〜1）
hbar x y w h f c = Pictures [Color (col lineC) (pill x y w h), Color (col c) (pill x y (max h (w * d2f (clampv f 0 1))) h)]

arcLine :: Float -> Float -> Float -> Float -> Float -> Float -> Float -> Picture   -- だ円の弧（中心、半径 rx ry、角度 a〜b、太さ）
arcLine wt cx cy rx ry a b = polyline wt [ (cx + rx * cos t, cy + ry * sin t) | k <- [0 .. 16 :: Int], let t = a + (b - a) * i2f k / 16 ]

arrowR :: Float -> Float -> Float -> Float -> Picture   -- 右向きの矢印（長さ l、先の大きさ s、太さ 3）
arrowR x y l s = Pictures [lineW 3 (x, y) (x + l, y), lineW 3 (x + l, y) (x + l - s * 1.3, y - s), lineW 3 (x + l, y) (x + l - s * 1.3, y + s)]

-- へこみのない多角形を、f >= 0 の側だけに切る
clipHalf :: (Point -> Float) -> [Point] -> [Point]
clipHalf f ps = concat (zipWith edge ps (drop 1 ps ++ take 1 ps))
  where
    edge p@(x0, y0) q@(x1, y1)
      | a >= 0 && b >= 0 = [p]
      | a >= 0 = [p, cut]
      | b >= 0 = [cut]
      | otherwise = []
      where { a = f p; b = f q; t = a / (a - b); cut = (x0 + (x1 - x0) * t, y0 + (y1 - y0) * t) }

ellPts :: Float -> Float -> Float -> Float -> [Point]   -- だ円の輪郭
ellPts cx cy rx ry = [ (cx + rx * cos t, cy + ry * sin t) | k <- [0 .. 47 :: Int], let t = 2 * pi * i2f k / 48 ]

-- ---- 音の道具：波を計算して、一時フォルダーの WAV に書いてから鳴らす（Art.Sound の再生コマンドを使う）。全体の音量は小さめ
-- Buf 波・標本化周波数・音量・何秒後か　　Tone 成分・何秒後か・長さ・立ち上がり・音量
-- Bank 成分・いまの時刻・長さ・音量：鳴りつづける音の 1 かけら（かけらを順に鳴らす）
data Snd = Buf Vec Double Double Double | Tone [P2] Double Double Double Double | Bank [P2] Double Double Double

master :: Double                              -- ★ 全体の音量（0.1 以下にしておく）
master = 0.08

fadeC :: Double                               -- 鳴りつづける音のかけらの、はじめと終わりの、なめらかな部分 [秒]
fadeC = 0.06

sndCount :: IORef Int                         -- WAV は 48 個を順番に使いまわす（ファイルがふえつづけないように）
sndCount = unsafePerformIO (newIORef 0)
{-# NOINLINE sndCount #-}

-- 音が入っているときだけ鳴らす（自動テスト中は何もしない）。1 回に渡された音は、時刻のずれもふくめて 1 つの波にまぜてから鳴らす
playAll :: Com -> [Snd] -> IO ()
playAll c ss = unless (isTestMode || not (cOn c) || null ss) (playMix ss)

wakeSound :: Com -> Com -> IO ()              -- 音が入ったとき：無音を 1 つ鳴らして、一時フォルダーを用意する
wakeSound a b = when (cOn b && not (cOn a)) (playTone 22050 0 0.01 Sine)

runW :: (w -> Com) -> w -> (w, [Snd]) -> IO w  -- 新しい世界と、鳴らす音の一覧を受け取って、音を鳴らす
runW com old (w, ss) = w `seq` (wakeSound (com old) (com w) >> playAll (com w) ss >> pure w)

playMix :: [Snd] -> IO ()
playMix ss = do
  k <- atomicModifyIORef' sndCount (\n -> ((n + 1) `mod` 48, n + 1))
  tmp <- fmap (fromMaybe "/tmp") (lookupEnv "TMPDIR")
  -- playTone は「波形_周波数_音量_長さ.wav」があればそれを鳴らすので、同じ名前で自分の波を置く。
  -- 22050 Hz の正弦波は 22050 Hz の標本化では無音なので、置けなかったときも変な音は出ない
  let vk = i2f k / 100
      q v = show (round (v * 100 :: Float) :: Int)
      path = tmp ++ "/haskell-art-sound/Sine_" ++ q 22050 ++ "_" ++ q vk ++ "_" ++ q 0.01 ++ ".wav"
      put n = do                              -- 一時フォルダーがまだないときは、少し待ってやりなおす
        r <- try (BL.writeFile path (BB.toLazyByteString (mixWav ss))) :: IO (Either SomeException ())
        case r of { Left _ | n > (0 :: Int) -> threadDelay 60000 >> put (n - 1); _ -> pure () }
  _ <- forkIO (put 5 >> playTone 22050 vk 0.01 Sine)
  pure ()

mixWav :: [Snd] -> BB.Builder                 -- まぜる（標本化周波数は、はじめの音のものにそろえる。ちがうときは近い点を使う）
mixWav ss = case map render ss of
  [] -> mempty
  rs@((_, fs, _, _) : _) ->
    let ones = [ (U.length x, x, r / fs, vol, floorI (late * fs)) | (x, r, vol, late) <- rs ]
        n = foldl' max 0 [ d + floorI (i2d l / st) | (l, _, st, _, d) <- ones ]
        get l x st i = let j = if st == 1 then i else floorI (i2d i * st) in if j >= 0 && j < l then U.unsafeIndex x j else 0
    in wavOf (U.generate n (\i -> sum' [ vol * get l x st (i - d) | (l, x, st, vol, d) <- ones ])) fs

render :: Snd -> (Vec, Double, Double, Double)   -- (波, 標本化周波数, 音量, 何秒後か)
render s = case s of
  Buf x fs vol late -> (x, fs, min 0.8 vol, late)
  Tone ps late dur atk vol ->                 -- atk 秒で立ち上がり、ゆっくり半分へ、最後は 0 へ
    let n = floorI (22050 * (dur * 1.4 + 0.1))
        tot = sum' (map snd ps)
        t1 = max atk (dur * 0.8)
        body t = if t < atk then t / atk else 0.5 + 0.5 * exp ((atk - t) / (dur * 0.3))
        env t = if t < t1 then body t else body t1 * exp ((t1 - t) / (dur * 0.06 + 0.01))
        qs = U.fromList [ (2 * pi * f / 22050, a / tot) | (f, a) <- ps, f <= 9000 ]
    in (U.generate n (\i -> env (i2d i / 22050) * mixAt qs (i2d i)), 22050, if tot > 0 then min 0.6 vol else 0, late)
  Bank ps now len vol ->
    let n = floorI (22050 * (len + fadeC))
        tot = sum' (map snd ps)
        qs = U.fromList [ (2 * pi * f / 22050, a / tot) | (f, a) <- ps, f <= 9000 ]
        i0 = i2d (floorI (now * 22050))       -- 時刻にそろえた位相なので、うなりの続きが次のかけらにつながる
    in (U.generate n (\i -> seam n 22050 i * mixAt qs (i0 + i2d i)), 22050, if tot > 0 then min 0.6 vol else 0, 0)
  where
    mixAt qs i = U.foldl' (\q (w, a) -> q + a * sin (w * i)) 0 qs
    seam n fs i = clampv (min (i2d i) (i2d (n - 1 - i)) / (fadeC * fs)) 0 1

wavOf :: Vec -> Double -> BB.Builder          -- 16 ビット・モノラルの WAV
wavOf x fs = mconcat
  [ BB.string7 "RIFF", w32 (36 + bytes), BB.string7 "WAVEfmt ", w32 16, BB.word16LE 1, BB.word16LE 1, w32 rate, w32 (rate * 2), BB.word16LE 2, BB.word16LE 16
  , BB.string7 "data", w32 bytes, U.foldr (\v r -> BB.int16LE (fromIntegral (jsRound (32000 * soft (v * master)))) <> r) mempty x ]
  where
    rate = floorI fs
    bytes = 2 * U.length x
    w32 = BB.word32LE . fromIntegral
    soft v = clampv v (-0.1) 0.1

-- ---- 共通のキーと、音の入り切り
data Com = Com { cAuto, cOn, cUsed :: !Bool }   -- 自動デモ中か、音が入っているか、音を 1 度でも入れたか

com0 :: Com
com0 = Com True False False

manual :: Com -> Com                          -- 何かを動かしたら、自動デモを止める
manual c = c { cAuto = False }

-- A 自動　R はじめから　S 画面を保存（どれかなら Just）
commonKey :: String -> Env -> K -> (w -> Com) -> (Com -> w -> w) -> (w -> w) -> (Env -> w -> Picture) -> w -> Maybe (IO w)
commonKey file env k get put restart drawIt w = case k of
  KC 's' -> Just (saveSvg file env (drawIt env w) >> pure w)
  KC 'a' -> Just (pure (put (get w) { cAuto = not (cAuto (get w)) } w))
  KC 'r' -> Just (pure (let q = restart w in put (get w) { cAuto = True } q))
  _ -> Nothing

autoBadge :: Env -> Com -> Picture
autoBadge env c = txtR 14 (if cAuto c then terraC else dimC) (envW env - 230) (envH env - 14) (if cAuto c then "Auto demo (A: stop)" else "Manual (A: auto demo)")

firstClick :: Com -> Com                      -- 最初のクリックで音が入る
firstClick c = if cUsed c then c else c { cOn = True, cUsed = True }

toggleSound :: Com -> Com
toggleSound c = c { cOn = not (cOn c), cUsed = True }

soundBadge :: Env -> Com -> Picture
soundBadge env c = txt 14 (if cOn c then deepC else dimC) 30 (envH env - 14) (if cOn c then "Sound: on (Q: off)" else "Sound: off (click or Q: on; start with a low volume)")

-- ---- 自己テストの道具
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
drawSelfTest env rs = txtR 14 (if all snd rs then okC else badC) (envW env - 30) (envH env - 14) (selfTestLine rs)
