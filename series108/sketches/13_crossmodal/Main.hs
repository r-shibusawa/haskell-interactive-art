-- ============================================
-- 13 高い音は明るく小さい？ ─ 音の高さと、見えるものの明るさ・大きさ・位置。感覚をまたいだ「合う組」がある。
-- 合成の評価者が「見えた円はどちら？」と急いで答える実験。音は答えに関係ない。それでも、合わない音だと少し遅くなる。
--   反応時間 = その人の速さ + (合わない組なら + 植えた遅れ) + ばらつき
-- 遅れの大きさ（40・25・35・0 ミリ秒）は、この教材で決めた模型。最後の「かたむき」は、対応を植えていない、くらべる相手。
-- 1〜4 くらべるもの　← → 音の高さ　C 合う / 合わない　N 別の評価者　A 自動　R はじめから　Q 音　S 画面を保存（SVG）
-- （視覚と聴覚のタイミングは series52、手がかりの統合は series101）
-- ============================================
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Art.Runtime (isTestMode)
import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (SomeException, try)
import Control.Monad (forM_, unless, when)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (foldl')
import Data.Maybe (fromMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Int (Int32)
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

dims :: [(String, Double)]                    -- ★ 名前と、植えた遅れ [ミリ秒]（明るさ・大きさ・位置・かたむき）
dims = [("bright", 40), ("size", 25), ("height", 35), ("tilt", 0)]

nameOf :: Int -> String
nameOf k = at' (map fst dims) k ""

nRat, nTry :: Int                             -- 評価者の人数と、1 人が 1 条件で答える回数
nRat = 24
nTry = 40

type Trials = [(Vec, Vec)]                    -- 1 人ずつ：(合う組の反応時間の列, 合わない組の列)

data Res = Res { rMean, rSe :: !Double }      -- 平均の遅れと、標準誤差

data Set1 = Set1 { sT :: !(V.Vector (Vec, Vec)), sR :: !Res, sH0, sH1 :: !Vec, sM0, sM1 :: !Double }   -- 実験 1 つぶんと、まとめた数・度数

data World = World { wCom :: !Com, wDim, wPit, wSeed, wBeat, wTurn :: !Int, wCon :: !Bool, wClock, wFlash, wRace, wRt :: !Double, wData :: !(V.Vector Set1) }

start13 :: World
start13 = World com0 0 7 50 (-1) 0 True 0 0 0 400 (runAll 50)

runAll :: Int -> V.Vector Set1
runAll seed = V.fromList (forceList [ sumUp (trial d nRat nTry (seed + k)) | (k, (_, d)) <- zip [0 ..] dims ])

sumUp :: Trials -> Set1
sumUp t = Set1 (V.fromList t) (result t) (hist (map fst t)) (hist (map snd t)) (meanOf (map (meanV . fst) t)) (meanOf (map (meanV . snd) t))
  where hist vs = U.accum (+) (U.replicate 35 0) [ (floorI (clampv ((v - 150) / 20) 0 34), 1) | q <- vs, v <- U.toList q ]

hzOf :: Int -> Double                         -- 音の高さの番号 0〜8 → 220〜3520 Hz
hzOf p = 220 * 2 ** (i2d p / 2)

data Look1 = Look1 { kLight, kSize, kHigh, kTilt :: !Double }

matchOf :: Int -> Look1                       -- この教材で決めた対応：高いほど、明るく・小さく・上
matchOf p = let u = i2d p / 8 in Look1 (0.12 + 0.88 * u) (1 - 0.68 * u) u 0

trial :: Double -> Int -> Int -> Int -> Trials
trial delay np nt seed = withSeed seed (mapR (const one) [1 .. np])
  where
    one = do
      b0 <- fmap (\z -> 430 + 45 * z) randn
      d <- if delay /= 0 then fmap (\z -> delay + 12 * z) randn else pure delay
      ps <- mapR (const (pair b0 d)) [1 .. nt]
      pure (U.unzip (U.fromList ps))
    pair b0 d = do
      a <- fmap (\z -> max 150 (b0 + 85 * z)) randn
      b <- fmap (\z -> max 150 (b0 + d + 85 * z)) randn
      pure (a, b)

result :: Trials -> Res                       -- 1 人ずつの差（合わない − 合う）の平均と、その誤差の大きさ（標準誤差）
result t = Res m (sqrt (sum' [ sq (q - m) | q <- d ] / (n - 1) / n))
  where { d = [ meanV b - meanV a | (a, b) <- t ]; m = meanOf d; n = i2d (length d) }

lookNow :: World -> Look1                     -- いま見せている円：合う組なら音のとおり、合わない組なら反対の音のもの
lookNow w = Look1 (if wDim w == 0 then kLight q else 0.6) (if wDim w == 1 then kSize q else 0.6) (if wDim w == 2 then kHigh q else 0.5) (if wDim w == 3 then i2d (p - 4) * 0.18 else 0)
  where { p = if wCon w then wPit w else 8 - wPit w; q = matchOf p }

fire :: World -> (World, [Snd])               -- 1 回分：音と円を同時に出して、評価者 1 人が答える
fire w = (w { wFlash = 1, wRace = 0, wRt = rt, wTurn = wTurn w + 1 }, [Tone [(f, 1), (2 * f, 0.15)] 0 0.4 0.02 0.35])
  where
    f = hzOf (wPit w)
    rt = case wData w V.!? wDim w >>= \s -> sT s V.!? (wTurn w `mod` nRat) of
      Just (a, b) -> ix (if wCon w then a else b) ((wTurn w * 7) `mod` nTry)
      Nothing -> 400

main :: IO ()
main = runSketch (sketch "108-13 Crossmodal pairs" start13)
  { skBack  = col linenC
  , skStart = \_ -> printSelfTest selfTest >> pure start13
  , skStep  = \_ dt w -> runW wCom w (step (secs dt) w)
  , skDraw  = draw
  , skEvent = event }

step :: Double -> World -> (World, [Snd])
step dt w0 = (w2 { wRace = wRace w2 + dt, wFlash = wFlash w2 * exp (negate dt * 2.2) }, ss)
  where
    w1 = w0 { wClock = wClock w0 + dt }
    k = floorI (wClock w1 / 1.6)
    (w2, ss) | cAuto (wCom w1) = if k /= wBeat w1 then fire w1 { wBeat = k, wDim = (k `div` 4) `mod` 4, wCon = k `mod` 4 < 2, wPit = at' [7, 1, 6, 0] (k `mod` 4) 7 } else (w1, [])
             | wRace w1 * 1000 > wRt w1 + 1100 = fire w1
             | otherwise = (w1, [])

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Are high sounds bright and small?"
      ("1-4: what to compare (" ++ nameOf dim ++ ")   left/right: pitch " ++ fmtN (hzOf (wPit w)) 0 ++ " Hz   C: " ++ (if wCon w then "matching" else "mismatched") ++ "   N: other raters   A: auto   R: restart   Q: sound   S: save")
    -- 左上：舞台
  , Color (col stage) (rectTL x0 y0 wd h)
  , if dim == 3 then Color (col c) (Polygon [ (cx + a * cos ti - b * sin ti, cy + a * sin ti + b * cos ti) | (sa, sb) <- [(-1, -1), (1, -1), (1, 1), (-1, 1)], let { a = sa * r * 0.45; b = sb * r * 1.2 } ])
    else Pictures (Pictures [ Color (colA (16 * d2f (kLight l)) c) (circleAt cx cy (2 * r * (1 + k * 0.16))) | k <- [4, 3, 2, 1] ] : [Color (col c) (circleAt cx cy (2 * r))])
  , Color (colA 70 whiteC) (lineW 2 (sx, y0 + 34) (sx, y0 + h - 34))
  , Pictures [ Color (colA (200 * fl) amber) (arcLine 2.5 sx py q q (-0.8) 0.8) | k <- [3, 2, 1], let q = (26 + k * 18 * (1.6 - fl)) / 2 ]
  , Color (col amber) (circleAt sx py 20)
  , txtC 14 pale sx (y0 + 24) "high", txtC 14 pale sx (y0 + h - 12) "low"
  , txtR 16 (if dim == 3 then pale else if wCon w then (160, 222, 196) else (255, 176, 150)) (x0 + wd - 18) (y0 + 32) (if dim == 3 then "no link planted" else if wCon w then "matching" else "mismatched")
    -- 舞台の下：この回の反応時間
  , txt 14 dimC x0 y1 ("synthetic rater " ++ show ((wTurn w + nRat - 1) `mod` nRat + 1))
  , hbar (x0 + 190) (y1 - 12) (wd - 290) 14 (ms / 800) (if wCon w || dim == 3 then deepC else terraC)
  , txtR 16 inkC (x0 + wd) y1 (fmtN ms 0 ++ " ms")
    -- 右上：反応時間の分布
  , plotAxes g ("reaction times for \"" ++ nameOf dim ++ "\" (960 each)") "reaction time [ms]" [200, 400, 600, 800] []
  , case wData w V.!? dim of
      Just s -> Pictures (zipWith3 (curve (max 1 (max (U.maximum (sH0 s)) (U.maximum (sH1 s))))) [deepC, terraC] [sH0 s, sH1 s] [sM0 s, sM1 s])
      Nothing -> Blank
  , legend (gx g + gw g - 150) (gy g + 18) [(deepC, "matching"), (terraC, "mismatched")]
    -- 右下：4 つの差
  , plotAxes g2 "" "delay: mismatched - matching [ms]" [-20, 0, 20, 40, 60] []
  , txt 14 inkC (gx g) (y2 + 18) "mean delay (bar = +-2 std. errors), triangle = planted"
  , Color (col dimC) (lineW 1.5 (gX g2 0, gy g2) (gX g2 0, gy g2 + gh g2))
  , Pictures (zipWith3 row [0 ..] dims (V.toList (wData w)))
    -- 左下：この模型で「合う」音と円
  , txt 14 inkC x0 y3 "\"matching\" in this model: low sound -> high sound"
  , Color (col stage) (rectTL x0 (y3 + 12) wd bh)
  , Pictures [ Pictures [Color (col (lightC (kLight m))) (circleAt px qy (d + (if on then 5 else 0))), if on then Color (col amber) (ringAt px qy (d + 16) 2.5) else Blank]
             | p <- [0 .. 8], let { m = matchOf p; on = p == wPit w; px = x0 + 34 + (wd - 68) * i2f p / 8; qy = y3 + 12 + bh * (0.8 - 0.6 * d2f (kHigh m)); d = min (bh * 0.34) (wd / 11) * d2f (kSize m) } ]
  , para x0 (y3 + bh + 36) wd dimC "Not every pair shows a clear effect. People, culture and order matter too. Here: synthetic data only."
  , soundBadge env (wCom w), autoBadge env (wCom w), drawSelfTest env selfTest ]
  where
    dim = wDim w
    stage = (52, 60, 70)
    amber = (240, 190, 120)
    pale = (230, 226, 216)
    lightC = mixCol (70, 78, 86) (255, 246, 222)
    (x0, y0) = (30, 98)
    wd = envW env * 0.44
    h = envH env * 0.42
    l = lookNow w
    c = lightC (kLight l)
    ti = d2f (kTilt l)
    cx = x0 + wd * 0.62
    cy = y0 + h * (0.82 - 0.64 * d2f (kHigh l))
    r = h * 0.24 * d2f (kSize l) + 8
    fl = d2f (wFlash w)
    sx = x0 + 62
    py = y0 + h - 34 - (h - 68) * i2f (wPit w) / 8
    y1 = y0 + h + 30
    ms = min (wRt w) (wRace w * 1000)
    g = G (x0 + wd + 62) (y0 + 24) (envW env - x0 - wd - 98) (h - 26) 100 850 0 1.08
    curve top cc b m = Pictures
      [ fillArea (colA 60 cc) [ (x, y, gy g + gh g) | (x, y) <- (gx g, gy g + gh g) : ps ++ [(gx g + gw g, gy g + gh g)] ]
      , Color (col cc) (polyline 2.5 ps), Color (col cc) (dashLine 2 (gX g m, gy g) (gX g m, gy g + gh g)) ]
      where ps = [ (gX g (160 + 20 * i2d i), gY g (v / top)) | (i, v) <- zip [0 :: Int ..] (U.toList b) ]
    y2 = y0 + h + 62
    g2 = G (gx g + 104) (y2 + 30) (gw g - 104) (envH env - y2 - 150) (-20) 70 0 4
    row i (nm, planted) s = Pictures
      [ txtR 14 (if i == dim then inkC else dimC) (gx g2 - 8) (y + 5) (show (i + 1) ++ " " ++ nm)
      , Color (col cc) (Pictures [lineW 4 (gX g2 (m - 2 * se), y) (gX g2 (m + 2 * se), y), circleAt (gX g2 m) y 14])
      , Color (col deepC) (let q = gX g2 planted in Polygon [(q - 6, y - 17), (q + 6, y - 17), (q, y - 8)]) ]
      where { Res m se = sR s; y = gy g2 + (i2f i + 0.6) * gh g2 / 4; cc = if i == dim then terraC else slateC }
    y3 = y1 + 40
    bh = envH env - y3 - 120

event :: Env -> Event -> World -> IO World
event env ev w = case (clickOf env ev, keyOf ev) of
  (Just _, _) -> let { c0 = wCom w; c = firstClick (if cUsed c0 then manual c0 else c0); q = w { wCom = c } } in done (if cAuto c then (q, []) else fire q)
  (_, Just (KC 'q')) -> done (w { wCom = toggleSound (wCom w) }, [])
  (_, Just k) -> fromMaybe (key k) (commonKey "crossmodal" env k wCom (\c q -> q { wCom = c }) (const start13) draw w)
  _ -> pure w
  where
    done = runW wCom w
    hand q = done (fire q { wCom = manual (wCom q) })
    key k = case k of
      KC c | c >= '1' && c <= '4' -> hand w { wDim = fromEnum c - fromEnum '1' }
      KL -> hand w { wPit = max 0 (wPit w - 1) }
      KR -> hand w { wPit = min 8 (wPit w + 1) }
      KC 'c' -> hand w { wCon = not (wCon w) }
      KC 'n' -> hand w { wSeed = wSeed w + 10, wData = runAll (wSeed w + 10) }
      _ -> pure w

-- ---------- やってみよう ----------
-- 1. 1 回ごとの反応時間は、合わない組のほうが速いこともある。何回くらい見れば、遅れがわかる？
-- 2. N を何度か押そう。4 の「かたむき」の棒は、いつも 0 をまたいでいる？
-- 3. 目をつぶって高い音と低い音を聞き、大きさ・色・重さ・味を思いうかべよう。となりの人と同じ？
-- 4. ★ dims の 40 を 10 にすると、24 人では遅れが見つけにくくなる。何人いれば見つかる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("植えた遅れを取りもどせる（4 つとも、標準誤差の 4 倍以内）", length rs == 4 && and [ se > 1 && se < 9 && near m d (4 * se) | (Res m se, (_, d)) <- zip rs dims ])
  , ("遅れを植えた 3 つは、合う組のほうがはっきり速い", and [ m > 2.5 * se | Res m se <- take 3 rs ])
  , ("遅れ 0 を植えた 40 回の実験で、「差がある」とまちがうのは少ない（8 回以下）", length [ () | s <- [0 .. 39], let Res m se = result (trial 0 nRat nTry (500 + s)), abs m > 2 * se ] <= 8)
  , ("人数を 16 倍にすると、標準誤差は約 4 分の 1", near (rSe (result (trial 30 12 40 5)) / rSe (result (trial 30 192 40 5))) 4 1.6)
  , ("対応の模型：高い音ほど、明るく・小さく・上", let m = map matchOf [0, 2, 4, 6, 8] in and (zipWith (\a b -> kLight b > kLight a && kSize b < kSize a && kHigh b > kHigh a) m (drop 1 m)))
  , ("音の高さは 2 つごとに 1 オクターブ（2 倍）", near (hzOf 4 / hzOf 2) 2 1e-9 && near (hzOf 8) 3520 1e-6)
  , ("同じ種なら、同じ実験結果", hashOf 7 == hashOf 7 && hashOf 7 /= hashOf 8) ]
  where
    rs = [ result (trial d nRat nTry (50 + k)) | (k, (_, d)) <- zip [0 ..] dims ]
    hashOf s = intHash (concat [ [a, b] | (a, b) <- trial 40 3 5 s ])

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

-- JavaScript の Math.round（.5 は大きいほうへ）
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

sum' :: [Double] -> Double                    -- 前から順に足す
sum' = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sum' xs / i2d (length xs)

meanV :: Vec -> Double
meanV v = if U.null v then 0 else U.sum v / i2d (U.length v)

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

-- リストの要素を全部、今すぐ計算する
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs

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

-- ---- 種つきの乱数（mulberry32。同じ種なら毎回同じ列 → 同じ結果をくり返せる。p5.js 版と同じ列）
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

-- ---- 値を 1e-6 に丸めた整数の列のハッシュ（FNV-1a 32 ビット）。同じ中身なら同じ数
intHash :: [Vec] -> Word32
intHash = foldl' (U.foldl' byte4) 0x811c9dc5
  where byte4 h v = let q = fromIntegral (fromIntegral (jsRound (v * 1e6)) :: Int32) :: Word32
                    in foldl' (\g k -> (g `xor` ((q `shiftR` (8 * k)) .&. 255)) * 16777619) h [0 .. 3]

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

legend :: Float -> Float -> [(RGB, String)] -> Picture
legend x y its = Pictures [ Pictures [Color (col c) (rectTL x (v - 1.5) 18 3), txt 14 inkC (x + 26) (v + 5) s] | (i, (c, s)) <- zip [0 ..] its, let v = y + 20 * i2f i ]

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

para :: Float -> Float -> Float -> RGB -> String -> Picture    -- 幅 w で折り返す文（大きさ 14）
para x y w c s = Pictures [ txt 14 c x (y + 20 * i2f i) l | (i, l) <- zip [0 ..] (wrapWords w (words s)) ]

wrapWords :: Float -> [String] -> [String]
wrapWords w = go ""
  where
    go cur [] = [ cur | not (null cur) ]
    go cur (t : ts)
      | null cur = go t ts
      | textW (cur ++ " " ++ t) 14 <= w = go (cur ++ " " ++ t) ts
      | otherwise = cur : go t ts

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

ringAt :: Float -> Float -> Float -> Float -> Picture   -- 直径 d、太さ wt の輪
ringAt x y d wt = Translate x y (ring (max 0 d / 2) wt)

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

dashLine :: Float -> (Float, Float) -> (Float, Float) -> Picture  -- 点線（線 5、すき間 5）
dashLine wt (x1, y1) (x2, y2) = Pictures [ lineW wt (p s) (p (min l (s + 5))) | l > 0, s <- takeWhile (< l) (iterate (+ 10) 0) ]
  where
    l = dist2 (x1, y1) (x2, y2)
    p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)

panelBox :: Float -> Float -> Float -> Float -> Picture -- うすい枠のついたカード
panelBox x y w h = Pictures [Color (col panelC) (rectTL x y w h), Color (col lineC) (frameTL 1 x y w h)]

pill :: Float -> Float -> Float -> Float -> Picture     -- 両はしの丸い棒（左上 x y、幅 w、高さ h）
pill x y w h = Pictures [rectTL (x + h / 2) y (max 0 (w - h)) h, circleAt (x + h / 2) (y + h / 2) h, circleAt (x + max h w - h / 2) (y + h / 2) h]

hbar :: Float -> Float -> Float -> Float -> Double -> RGB -> Picture   -- 横の棒（0〜1）
hbar x y w h f c = Pictures [Color (col lineC) (pill x y w h), Color (col c) (pill x y (max h (w * d2f (clampv f 0 1))) h)]

arcLine :: Float -> Float -> Float -> Float -> Float -> Float -> Float -> Picture   -- だ円の弧（中心、半径 rx ry、角度 a〜b、太さ）
arcLine wt cx cy rx ry a b = polyline wt [ (cx + rx * cos t, cy + ry * sin t) | k <- [0 .. 16 :: Int], let t = a + (b - a) * i2f k / 16 ]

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
