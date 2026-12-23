-- ============================================
-- 08 位相のそろい方 ─ はなれた 2 つの電極の α 波が「いつも同じだけずれて」ゆれているなら、その 2 か所はつながって働いているかもしれない。
-- それを数字にする 2 つの方法：
--   位相同期指数 PLV = | 位相差 Δφ の向きの矢印 e^{iΔφ} の平均 |（いつも同じ位相差なら 1、ばらばらなら 0 に近い。
--   時間のおくれが一定でも、位相差は周波数ごとに少しちがうので、帯域に幅があると 1 より少し小さくなる）
--   コヒーレンス = 周波数ごとの「2 つの信号の関係の強さ」（0〜1。区間に分けて平均するウェルチ法で求める）
-- 模型：電極 X = 共通の α、電極 Y = 結合 c ×（少しおくれた共通の α）+ √(1 − c²) ×（Y だけの α）。どちらにも背景ノイズ
-- ← → 結合の強さ c　↑↓ おくれ（点の数）　N 新しい種　スペース 止める　R 最初から　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Control.Monad.ST (runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl')
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Int (Int32)
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

coupStart, aUv, bgUv :: Double
coupStart = 0.7                               -- ★ 結合の強さ c（0 = 無関係、1 = Y は X のおくれた写し）
aUv = 20                                      -- α の量 [µV]
bgUv = 6                                      -- 背景ノイズ [µV]

lagStart, nBuf, nSeg :: Int
lagStart = 5                                  -- ★ おくれ [点]（5 点 = 20 ms。10 Hz なら位相差 72°）
nBuf = 2048                                   -- 解析に使う長さ（2048 点 = 約 8.2 秒）
nSeg = 256                                    -- コヒーレンスの 1 区間（256 点 = 約 1 秒、半分ずつ重ねて 15 区間）

-- ---- 模型：共通の α、Y だけの α、X と Y の背景、共通の α の最近の 64 点（おくれを作るため）
data Pair = Pair { pCom, pOwn :: !Sharp, pX, pY :: !Pink, pLine :: !Vec }

alphaGen :: Sharp                             -- 鋭い α：帯域通過（10 Hz、Q = 4）を 2 回
alphaGen = sharpNew 4

pairNew :: R Pair
pairNew = fmap snd (pairRun 0 0 500 (Pair alphaGen alphaGen pinkNew pinkNew (U.replicate 64 0)))

-- n 点進める → X, Y [µV]。乱数は 1 点ごとに 共通の α → Y だけの α → X の背景 → Y の背景
pairRun :: Double -> Int -> Int -> Pair -> R ((Vec, Vec), Pair)
pairRun c lag n g = do
  white <- noises 4 n
  let (d, !com') = sharpRun (pCom g) (white 0)
      (o, !own') = sharpRun (pOwn g) (white 1)
      (bx, !px') = pinkRun (pX g) (white 2)
      (by, !py') = pinkRun (pY g) (white 3)
      long = pLine g U.++ d
      late = U.generate n (\i -> ix long (64 + i - lag))   -- lag 点前の共通の α
      x = U.zipWith (\a b -> aUv * a + bgUv * b) d bx
      y = U.zipWith3 (\a u b -> aUv * (c * a + sqrt (1 - c * c) * u) + bgUv * b) late o by
  pure ((x, y), Pair com' own' px' py' (U.force (U.drop n long)))

-- ---- 解析。解析信号（帯域 f1〜f2 だけ）：FFT して、正の周波数の f1〜f2 だけを 2 倍して残し、逆 FFT する
-- → 実部 = 帯域通過した波、虚部 = そのヒルベルト変換。位相 = atan2(虚部, 実部)
analytic :: Vec -> Double -> Double -> (Vec, Vec)
analytic x f1 f2 = (U.map (/ i2d n) br, U.map (\v -> negate v / i2d n) bi)
  where
    n = U.length x
    (re, im) = fft x (U.replicate n 0)
    keep s = U.imap (\k v -> let f = i2d k * fsHz / i2d n in if k < n `div` 2 && f >= f1 && f <= f2 then s * v else 0)
    (br, bi) = fft (keep 2 re) (keep (-2) im)  -- 逆 FFT = 共役 → FFT → 共役 → 1/n

data Lock = Lock { lPlv, lLag :: !Double, lPhi :: !Vec }   -- PLV、平均の位相差 [rad]（X が先なら +）、位相差の見本

phaseLock :: Vec -> Vec -> Lock               -- 両はしの 1/16 ずつは使わない。帯域は 8〜13 Hz
phaseLock x y = Lock (hypot sr si / i2d (n - 2 * e)) (atan2 si sr) (U.ifilter (\i _ -> i `mod` 8 == 0) d)
  where
    n = U.length x
    e = n `div` 16
    phase v = let (re, im) = analytic v 8 13 in U.slice e (n - 2 * e) (U.zipWith atan2 im re)
    d = U.zipWith (-) (phase x) (phase y)
    sr = U.sum (U.map cos d)
    si = U.sum (U.map sin d)

-- 2 乗コヒーレンス |Σ X·Y*|² / (Σ|X|²·Σ|Y|²)（Σ は区間についての和）と区間の数。区間が 1 つだけだと必ず 1 になってしまう
coherence :: Vec -> Vec -> Int -> (Vec, Int)
coherence x y nseg = (U.zipWith3 (\sx sy c -> if sx > 0 && sy > 0 then c / (sx * sy) else 0) sxx syy (U.zipWith (\a b -> a * a + b * b) cr ci), length segs)
  where
    h = nseg `div` 2
    win = hannWin nseg
    segs = takeWhile (\s -> s + nseg <= U.length x) [0, h ..]
    spec v s = let (re, im) = fft (U.zipWith (*) win (U.slice s nseg v)) (U.replicate nseg 0) in (U.take (h + 1) re, U.take (h + 1) im)
    pairs = [ (spec x s, spec y s) | s <- segs ]
    total f = foldl' (U.zipWith (+)) (U.replicate (h + 1) 0) (map f pairs)
    sxx = total (\((a, b), _) -> U.zipWith (\p q -> p * p + q * q) a b)
    syy = total (\(_, (a, b)) -> U.zipWith (\p q -> p * p + q * q) a b)
    cr = total (\((a, b), (p, q)) -> U.zipWith4 (\xr xi yr yi -> xr * yr + xi * yi) a b p q)
    ci = total (\((a, b), (p, q)) -> U.zipWith4 (\xr xi yr yi -> xi * yr - xr * yi) a b p q)

bandMean :: Vec -> Int -> Double -> Double -> Double   -- f1〜f2 の平均
bandMean c nseg f1 f2 = meanV (U.ifilter (\k _ -> let f = i2d k * fsHz / i2d nseg in f >= f1 && f <= f2) c)

data World = World { wCoup :: !Double, wLag, wSeed :: !Int, wRun :: !Bool, wAcc :: !Double, wRng :: !Word32, wPair :: !Pair, wX, wY :: !Vec, wLock :: !Lock, wCoh :: !Vec, wCnt :: !Int }

analyze :: World -> World
analyze w = let (c, k) = coherence (wX w) (wY w) nSeg in w { wLock = phaseLock (wX w) (wY w), wCoh = c, wCnt = k }

reset :: Double -> Int -> Int -> Bool -> World
reset c lag seed run = analyze (advance nBuf (World c lag seed run 0 rng p zeros zeros (Lock 0 0 U.empty) U.empty 1))
  where (p, rng) = runSeed (seedOf seed) pairNew
        zeros = U.replicate nBuf 0

world0 :: World
world0 = reset coupStart lagStart 808 True

advance :: Int -> World -> World
advance n w = w { wRng = rng', wPair = p', wX = slide (wX w) x, wY = slide (wY w) y }
  where (((x, y), !p'), rng') = runSeed (wRng w) (pairRun (wCoup w) (wLag w) n (wPair w))

main :: IO ()
main = runSketch (sketch "99-08 Phase synchrony" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure world0
  , skStep  = \env dt w -> let (n, acc) = ticksOf fsHz (wAcc w) dt
                               w1 = if wRun w then advance n w { wAcc = acc } else w
                           in pure (if envFrame env `mod` 8 == 1 then analyze w1 else w1)
  , skDraw  = draw
  , skEvent = event }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Phase synchrony: phase-locking value (PLV) and coherence"
      "left/right: coupling c   up/down: delay (points)   N: new seed   Space: stop   R: restart   S: save"
  -- 左上：2 つの電極の波形（いちばん新しい 2 秒）
  , Pictures [ Pictures [noteS 16 nm 30 (y + 6) c, baseLine tx y tw, traceRow v tx y tw 1.6 c 1.5 (nBuf - 500) 500] | (nm, y, c, v) <- [("site X", 160, lavC, wX w), ("site Y", 250, orangeC, wY w)] ]
  , scaleBar (tx + 6) 330 50 1.6 0.5 (tw / 2)
  , note ("c = " ++ fmtN (wCoup w) 1 ++ "   delay " ++ show (wLag w) ++ " points = " ++ show (wLag w * 4) ++ " ms (" ++ fmtN (i2d (wLag w) * 14.4) 0 ++ " deg at 10 Hz)" ++ (if wRun w then "" else " - stopped")) (tx + 170) 330 inkC
  -- 左下：コヒーレンスのスペクトル
  , plotAxes g "frequency [Hz]" ("coherence squared (0-1), mean of " ++ show (wCnt w) ++ " segments of " ++ show nSeg) [0, 8, 13, 20, 30, 40] [0, 0.5, 1]
  , Color (colA 40 lavC) (rectTL (gX g 8) (gy g) (gX g 13 - gX g 8) (gh g))
  , curveXY g tealC 2 [ (f, v) | (k, v) <- zip [0 :: Int ..] (U.toList (wCoh w)), let f = i2d k * fsHz / i2d nSeg, f <= 40 ]
  , Color (col dimC) (dashLine 1 (gx g, gY g lvl) (gx g + gw g, gY g lvl))
  , sayR "dashed: reached by chance even if unrelated" (gx g + gw g - 6) (gY g lvl - 6) 14 (col dimC)
  -- 右：位相差の円
  , Color (col lineC) (Pictures [ringAt cx cy (2 * rr) 1, Line [(cx - rr, cy), (cx + rr, cy)], Line [(cx, cy - rr), (cx, cy + rr)]])
  , note "0" (cx + rr + 8) (cy + 5) dimC, sayC "+90 deg (X first)" cx (cy - rr - 8) 14 (col dimC), sayC "-90 deg" cx (cy + rr + 20) 14 (col dimC)
  , Color (colA 110 lavC) (Pictures [ circleAt (cx + rr * cos a) (cy - rr * sin a) 6 | d <- U.toList (lPhi lock), let a = d2f d ])
  , let a = d2f (lLag lock)
        len = rr * d2f (lPlv lock)
    in Color (col orangeC) (arrowLine 4 14 (cx, cy) (cx + len * cos a, cy - len * sin a))
  , note "phase difference X - Y (8-13 Hz), 1 dot = 1 moment" lx (cy - rr - 34) inkC
  , noteS 18 ("PLV (arrow length) = " ++ fmtN (lPlv lock) 2) lx ty orangeC
  , note ("mean phase difference = " ++ fmtN (lLag lock * 180 / pi) 0 ++ " deg") lx (ty + 28) inkC
  , note ("mean coherence in 8-13 Hz = " ++ fmtN (bandMean (wCoh w) nSeg 8 13) 2) lx (ty + 52) tealC
  , notes lx (ty + 86) 20 dimC
      [ "dots gather in one place -> long arrow, PLV near 1", "PLV ignores amplitude; coherence uses it too", "On a real scalp, one source reaching two sites", "at once also looks in phase (delay 0)", "synthetic model" ]
  , drawSelfTest env selfTest ]
  where
    lock = wLock w
    tx = 110
    tw = min 600 (envW env * 0.48)
    g = graph 80 420 (tw + 30) 250 0 40 0 1
    lvl = 1 - 0.05 ** (1 / (i2d (wCnt w) / 2 - 1))   -- 目安：無関係な 2 つの信号でも、たまたまこのくらいは出る（区間の数を半分に数えた 95 % の線）
    cx = 940
    cy = 300
    rr = 150
    lx = cx - rr - 40
    ty = cy + rr + 54

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just KR -> pure w { wCoup = min 1 (roundTo 1 (wCoup w + 0.1)) }
  Just KL -> pure w { wCoup = max 0 (roundTo 1 (wCoup w - 0.1)) }
  Just KU -> pure w { wLag = min 24 (wLag w + 1) }
  Just KD -> pure w { wLag = max 0 (wLag w - 1) }
  Just (KC 'n') -> pure (reset (wCoup w) (wLag w) (wSeed w + 1) (wRun w))
  Just (KC ' ') -> pure w { wRun = not (wRun w) }
  Just (KC 'r') -> pure (reset coupStart lagStart 808 (wRun w))
  Just (KC 's') -> saveSvg "phase_synchrony" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. ← で c を 0 にしよう（数秒待つ）。円の上の点はどう散らばる？ PLV は 0 になる？ ならないのはなぜ？
-- 2. → で c を 1 にして、↑↓ でおくれを変えよう。矢印の向きはどう変わる？ 25 点（1 周期）おくれると？
-- 3. c = 0.5 のとき、波形を目で見て「関係がある」と分かる？ PLV とコヒーレンスは？
-- 4. ★ nSeg を 1024 にすると、区間は 3 個だけ。c = 0 のコヒーレンスはどうなる？（平均が少ないと、無関係でも高く出る）

-- ---- 自己テスト（合成した信号だけを使う）
selfTest :: [(String, Bool)]
selfTest =
  [ ("位相をどの時刻でも同じ 1.2 rad だけおくらせた波となら PLV = 1（" ++ fmtN (lPlv pc) 6 ++ "、誤差 1e-6）、平均の位相差 = 1.2 rad", near (lPlv pc) 1 1e-6 && near (lLag pc) 1.2 1e-6 && U.length (lPhi pc) > 100)
  , ("時間を 5 点（20 ms）おくらせた波とは PLV = " ++ fmtN (lPlv pl) 3 ++ "（0.9 より大きいが 1 より小さい：位相差は周波数ごとにちがう）、平均の位相差 " ++ fmtN (lLag pl * 180 / pi) 1 ++ "° は 2π·10 Hz·20 ms = 72° の ±8° 以内"
    , lPlv pl > 0.9 && lPlv pl < 0.9999 && abs (lLag pl - 2 * pi * 10 * 5 / fsHz) < 8 * pi / 180)
  , ("無関係な 2 つの α（16384 点 = 約 66 秒）なら PLV < 0.2（" ++ fmtN (lPlv pi2) 3 ++ "。0 ちょうどにはならない）", lPlv pi2 < 0.2 && lPlv pi2 > 0)
  , ("コヒーレンスは 0〜1 の中。同じ信号どうしなら全部の周波数で 1（誤差 1e-9）、無関係なら α の帯域で小さい（" ++ fmtN mci 3 ++ " < 0.1）"
    , U.all (\v -> v >= 0 && v <= 1 + 1e-12) ci && U.all (\v -> near v 1 1e-9) (fst (coherence ia ia 256)) && nci > 100 && mci < 0.1)
  , ("区間が 1 つだけだと、無関係な信号でもコヒーレンスは 1 になってしまう（だから平均がいる）", n1 == 1 && U.all (\v -> near v 1 1e-9) (U.slice 1 99 c1))
  , ("結合を強くすると PLV もコヒーレンスも上がる（c = 0.2：" ++ fmtN pLo 2 ++ "・" ++ fmtN cLo 2 ++ "、c = 0.8：" ++ fmtN pHi 2 ++ "・" ++ fmtN cHi 2 ++ "）", pHi > pLo + 0.2 && cHi > cLo + 0.2)
  , ("解析信号：FFT の刻みにちょうど合う余弦波（振幅 3、約 10 Hz）では、実部 = もとの波、大きさ = 3（誤差 1e-9）", U.length sn == 1024 && U.and (U.zipWith3 (\a b s -> near (hypot a b) 3 1e-9 && near a s 1e-9) ar ai sn))
  , ("同じ種なら同じ波形（1e-6 に丸めたハッシュが一致）、ちがう種ならちがう", mk 5 == mk 5 && mk 5 /= mk 6) ]
  where
    n = 2048
    big = 16384
    (src, ia, ib, (pLo, cLo), (pHi, cHi)) = withSeed 81 $ do
      z <- noises 1 (500 + n + 5)
      ab <- noises 2 big
      lo <- strength 0.2
      hi <- strength 0.8
      pure (U.drop 500 (fst (sharpRun alphaGen (z 0))), fst (sharpRun alphaGen (ab 0)), fst (sharpRun alphaGen (ab 1)), lo, hi)
    strength c = do
      ((a, b), _) <- pairNew >>= pairRun c 5 8192
      pure (lPlv (phaseLock a b), bandMean (fst (coherence a b 256)) 256 8 13)
    pl = phaseLock (U.drop 5 src) (U.take n src)
    (xr, xi) = analytic (U.drop 5 src) 8 13
    pc = phaseLock xr (U.zipWith (\a b -> a * cos 1.2 + b * sin 1.2) xr xi)
    pi2 = phaseLock ia ib
    (ci, nci) = coherence ia ib 256
    mci = bandMean ci 256 8 13
    (c1, n1) = coherence (U.take 256 ia) (U.take 256 ib) 256
    sn = U.generate 1024 (\i -> 3 * cos ((2 * pi * 41 * i2d i) / 1024))
    (ar, ai) = analytic sn 5 15
    mk s = intHash [withSeed s (fmap (snd . fst) (pairNew >>= pairRun 0.7 5 300))]

-- ==================================================
-- ここから下は「脳をはかる道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（夜の記録室：藍色の部屋、ラベンダーの波形、オレンジの合図）
type Vec = U.Vector Double                    -- 信号や数の列

type RGB = (Float, Float, Float)

bgC :: RGB
bgC = (20, 22, 43)                            -- 背景（夜の藍色）

inkC :: RGB
inkC = (236, 232, 224)                        -- 文字（オフホワイト）

lavC :: RGB
lavC = (178, 160, 255)

orangeC :: RGB
orangeC = (255, 160, 88)

tealC :: RGB
tealC = (104, 204, 222)

okC :: RGB
okC = (112, 214, 152)

badC :: RGB
badC = (255, 112, 112)

dimC :: RGB
dimC = (156, 159, 194)

panelC :: RGB
panelC = (30, 33, 62)

lineC :: RGB
lineC = (70, 74, 116)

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

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

meanV :: U.Vector Double -> Double
meanV v = if U.null v then 0 else U.sum v / i2d (U.length v)

-- 配列の i 番目（なければ 0）
ix :: U.Vector Double -> Int -> Double
ix v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

-- 数を書く（小数 d 桁。"-0.00" は "0.00" に）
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

-- 小数 d 桁に丸めた数（JavaScript の +v.toFixed(d)）
roundTo :: Int -> Double -> Double
roundTo d v = if isFin v then signum v * fromRational (fromIntegral (floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer) / 10 ^ d) else 0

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

-- 古い点を捨てて、新しい点を右につなぐ（長さはそのまま）
slide :: Vec -> Vec -> Vec
slide buf new = U.drop (U.length new) buf U.++ new

-- 時間 dt [秒] ぶんで進める点の数と、余り（1 秒に rate 点）
ticksOf :: Double -> Double -> Float -> (Int, Double)
ticksOf rate acc dt = let a = acc + rate * min 0.1 (realToFrac dt); n = max 0 (floorI a) in (n, a - i2d n)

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

runSeed :: Word32 -> R a -> (a, Word32)       -- 状態 s から続けて引き、結果と次の状態
runSeed s m = runR m s

-- 1 点ごとに正規乱数を m 個ずつ引く、を n 点ぶん。結果は「j 番目（0〜m−1）の乱数だけを集めた列」を返す関数
-- （p5.js 版の「1 点ごとに決まった順番で引く」と同じ列になる）
noises :: Int -> Int -> R (Int -> Vec)
noises m n = R (\s -> (\j -> U.generate n (\i -> gaussAt s (m * i + j)), s + 2 * fromIntegral (m * n) * rngStep))

-- ---- 統計の小さな道具
vecDot :: Vec -> Vec -> Double
vecDot a b = U.foldl' (+) 0 (U.zipWith (*) a b)

vecNorm :: Vec -> Double
vecNorm a = sqrt (vecDot a a)

-- ---- ディジタルフィルタ（2 次の IIR = バイカッド。係数は RBJ の「クックブック」の形）。標本化周波数 fsHz = 250 Hz
fsHz :: Double                                -- 脳波計の標本化周波数 [Hz]（1 秒に 250 点）
fsHz = 250

-- 係数 5 つと、1 つ前・2 つ前の入力と出力
data Bq = Bq { cb0, cb1, cb2, ca1, ca2, hx1, hx2, hy1, hy2 :: !Double }

data Kind = BP | HP                           -- 帯域通過（f0 で利得 1）、高域通過

bqMake :: Kind -> Double -> Double -> Bq
bqMake kind f0 q = Bq (n0 / d0) (n1 / d0) (n2 / d0) ((-2 * c) / d0) ((1 - al) / d0) 0 0 0 0
  where
    w0 = (2 * pi * f0) / fsHz
    c = cos w0
    al = sin w0 / (2 * q)
    d0 = 1 + al
    (n0, n1, n2) = case kind of
      BP -> (al, 0, negate al)
      HP -> ((1 + c) / 2, negate (1 + c), (1 + c) / 2)

data Mem = Mem !Int !Double !Double !Double !Double

-- 列を通す：y[n] = b0·x[n] + b1·x[n−1] + b2·x[n−2] − a1·y[n−1] − a2·y[n−2]。出力と、続きから始められる新しい状態を返す
bqRun :: Bq -> Vec -> (Vec, Bq)
bqRun f x = (y, f { hx1 = back x 0 (hx1 f) (hx2 f), hx2 = back x 1 (hx1 f) (hx2 f), hy1 = back y 0 (hy1 f) (hy2 f), hy2 = back y 1 (hy1 f) (hy2 f) })
  where
    n = U.length x
    y = U.unfoldrExactN n step (Mem 0 (hx1 f) (hx2 f) (hy1 f) (hy2 f))
    step (Mem i p1 p2 q1 q2) =
      let v = U.unsafeIndex x i
          o = cb0 f * v + cb1 f * p1 + cb2 f * p2 - ca1 f * q1 - ca2 f * q2
      in (o, Mem (i + 1) v p1 o q1)
    -- 新しい列の、うしろから k 番目（足りなければ前の記憶）
    back v k o1 o2 | n - 1 - k >= 0 = U.unsafeIndex v (n - 1 - k)
                   | k - n == 0 = o1
                   | otherwise = o2

impulse :: Int -> Vec                         -- 最初だけ 1、あとは 0
impulse n = U.generate n (\i -> if i == 0 then 1 else 0)

-- ---- 高速フーリエ変換（基数 2。長さは 2 のべき）。X[k] = Σ x[n]·exp(−2πi·kn/N)
fft :: U.Vector Double -> U.Vector Double -> (U.Vector Double, U.Vector Double)
fft re0 im0 = runST $ do
  re <- U.thaw re0
  im <- U.thaw im0
  let n = U.length re0
      -- ビットを逆順にした番号へ並べかえる
      reorder !i !j = when (i < n) $ do
        let next bit k = if k .&. bit /= 0 then next (bit `shiftR` 1) (k `xor` bit) else k `xor` bit
            j' = next (n `shiftR` 1) j
        when (i < j') (M.unsafeSwap re i j' >> M.unsafeSwap im i j')
        reorder (i + 1) j'
      -- 長さ len の変換を、半分の長さの変換 2 つから作る
      stage len = when (len <= n) $ do
        let ang = (-2 * pi) / i2d len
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
  (,) <$> U.unsafeFreeze re <*> U.unsafeFreeze im

hannWin :: Int -> U.Vector Double
hannWin n = U.generate n (\i -> 0.5 - 0.5 * cos ((2 * pi * i2d i) / i2d n))

-- ---- 合成の脳波：リズム = 白色ノイズを共振するバイカッド（帯域通過）に通したもの。背景 = 1/f に近いノイズ（本物の記録は使わない。単位は µV）
data Sharp = Sharp !Bq !Bq !Double            -- 鋭い α：帯域通過（10 Hz）を 2 回。帯域の外へのもれが小さい

sharpNew :: Double -> Sharp                   -- 出力の RMS が 1 になるように大きさを決める
sharpNew q = Sharp f f (1 / vecNorm (fst (bqRun f (fst (bqRun f (impulse 8000))))))
  where f = bqMake BP 10 q

sharpRun :: Sharp -> Vec -> (Vec, Sharp)
sharpRun (Sharp f1 f2 g) w =
  let (y1, !f1') = bqRun f1 w
      (y2, !f2') = bqRun f2 y1
  in (U.map (* g) y2, Sharp f1' f2' g)

-- 1/f に近いノイズ（1 次の低域通過 3 つの和）+ 0.5 Hz の高域通過（アンプの時定数のかわり）
data Pink = Pink { ps0, ps1, ps2 :: !Double, pHp :: !Bq }

pinkNew :: Pink
pinkNew = Pink 0 0 0 (bqMake HP 0.5 0.707)

pinkRaw :: Pink -> Vec -> (Vec, Pink)
pinkRaw (Pink s0 s1 s2 hp) w = (y, Pink (lastV s0 a) (lastV s1 b) (lastV s2 c) hp')
  where
    pole k m = U.postscanl' (\s v -> k * s + v * m)
    a = pole 0.99765 0.099046 s0 w
    b = pole 0.963 0.2965164 s1 w
    c = pole 0.57 1.0526913 s2 w
    (y, !hp') = bqRun hp (U.zipWith4 (\p q r v -> p + q + r + v * 0.1848) a b c w)
    lastV d v = if U.null v then d else U.last v

pinkGain :: Double                            -- 出力の RMS がほぼ 1 になる倍率
pinkGain = 1 / vecNorm (fst (pinkRaw pinkNew (impulse 20000)))

pinkRun :: Pink -> Vec -> (Vec, Pink)
pinkRun p w = let (y, !p') = pinkRaw p w in (U.map (* pinkGain) y, p')

-- ---- 値を 1e-6 に丸めた整数の列のハッシュ（FNV-1a 32 ビット）。同じ中身なら同じ数
intHash :: [U.Vector Double] -> Word32
intHash = foldl' (U.foldl' byte4) 0x811c9dc5
  where byte4 h v = let q = fromIntegral (fromIntegral (jsRound (v * 1e6)) :: Int32) :: Word32
                    in foldl' (\g k -> (g `xor` ((q `shiftR` (8 * k)) .&. 255)) * 16777619) h [0 .. 3]

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

graph :: Float -> Float -> Float -> Float -> Double -> Double -> Double -> Double -> G
graph = G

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

-- 脳波計の 1 行：arr[i0 .. i0+n) を、横幅 w に。たては uvPerPx [µV/ピクセル]、上がプラス
traceRow :: Vec -> Float -> Float -> Float -> Double -> RGB -> Float -> Int -> Int -> Picture
traceRow arr x y w uvPerPx c sw i0 n = Color (col c) (polyline sw
  [ (x + i2f i / i2f n * w, y - d2f (clampv (v / uvPerPx) (-400) 400)) | i <- [0, stride .. min n (U.length arr - i0) - 1], let v = ix arr (i0 + i), isFin v ])
  where stride = max 1 (floor (i2f n / w)) :: Int

baseLine :: Float -> Float -> Float -> Picture    -- 波形の 0 の線
baseLine x y w = Color (col lineC) (lineW 1 (x, y) (x + w, y))

-- めもり：たて uv [µV]、横 sec [秒]
scaleBar :: Float -> Float -> Double -> Double -> Double -> Float -> Picture
scaleBar x y uv uvPerPx sec pxPerSec = Pictures
  [ Color (col inkC) (Pictures [lineW 2 (x, y) (x, y - h), lineW 2 (x, y) (x + d2f sec * pxPerSec, y)])
  , note (showNum uv ++ " uV") (x + 6) (y - h / 2 + 5) inkC, note (showNum sec ++ " s") (x + 4) (y + 17) inkC ]
  where h = d2f (uv / uvPerPx)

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
