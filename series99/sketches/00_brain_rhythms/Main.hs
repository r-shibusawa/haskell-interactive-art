-- ============================================
-- 00 脳波のリズム ─ 頭皮の上の電極には、数十 µV（1 µV = 100 万分の 1 ボルト）の小さなゆれが出る。これが脳波。
-- ゆれの速さで δ（0.5〜4 Hz）・θ（4〜8）・α（8〜13）・β（13〜30）・γ（30 Hz〜）と呼び分ける。
-- ここでは 5 つのリズムを「白色ノイズを共振するフィルタに通したもの」として合成し、混ぜる量を変える（本物の記録ではない）。
-- 左：それぞれのリズムと、足し合わせた「脳波」。右：足し合わせた波のパワースペクトル（どの速さのゆれが強いか）
-- 1〜5 リズムを選ぶ　↑↓ 選んだリズムの量　0 背景ノイズの入／切　Z X C 模型の例（安静・ねむり・考えごと）　スペース 止める　R 最初から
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

ampStart :: [Double]                          -- ★ はじめの量 [µV]（RMS）：δ θ α β γ
ampStart = [12, 8, 30, 6, 2]

bgUv :: Double                                -- ★ 背景ノイズ（1/f に近い）の量 [µV]
bgUv = 6

nBuf, nSeg :: Int
nBuf = 2048                                   -- 画面とスペクトルに使う長さ（2048 点 = 約 8.2 秒）
nSeg = 512                                    -- スペクトルの 1 区間（512 点 = 約 2 秒 → 周波数の刻み 約 0.49 Hz）

data World = World
  { wAmp :: ![Double], wSel :: !Int, wBg, wRun :: !Bool, wAcc :: !Double   -- 量、選んだリズム、背景、動いているか、時間の余り
  , wRng :: !Word32, wGens :: ![Rhythm], wPink :: !Pink                    -- 乱数の位置と、フィルタの状態
  , wBufs :: ![Vec], wSum, wPsd :: !Vec, wTop :: !Double }                 -- リズムごとの波、足した波、スペクトル、たての目もり

world0 :: World
world0 = reset World { wAmp = ampStart, wSel = 2, wBg = True, wRun = True, wAcc = 0, wRng = 1, wGens = [], wPink = pinkNew, wBufs = [], wSum = U.empty, wPsd = U.empty, wTop = 1 }

reset :: World -> World
reset w = advance nBuf w { wAmp = ampStart, wBg = True, wRng = seedOf 99, wGens = map bandRhythm [0 .. 4], wPink = pinkNew
                         , wBufs = replicate 5 zeros, wSum = zeros, wPsd = U.empty }
  where zeros = U.replicate nBuf 0            -- はじめから画面いっぱいに作る

main :: IO ()
main = runSketch (sketch "99-00 Brain rhythms" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure world0
  , skStep  = \env dt w -> pure (step (envFrame env) dt w)
  , skDraw  = draw
  , skEvent = event }

step :: Int -> Float -> World -> World
step frame dt w = w2 { wTop = wTop w2 + (peak * 1.15 - wTop w2) * 0.08 }
  where
    (n, acc) = ticksOf fsHz (wAcc w) dt
    w1 = if wRun w then advance n w { wAcc = acc } else w
    w2 = if frame `mod` 6 == 1 || U.null (wPsd w1) then w1 { wPsd = welchPsd (wSum w1) nSeg } else w1
    peak = max 1 (maxV (U.slice 1 102 (wPsd w2)))        -- 50 Hz まででいちばん強いところ

-- n 点（1 点 = 1/250 秒）進める：背景 + 5 つのリズムを作って、古い点を捨てる（1 点ごとに 背景 → δ → … → γ の順に乱数を引く）
advance :: Int -> World -> World
advance n w = w { wRng = rng', wGens = forceList gens', wPink = pink', wBufs = forceList (zipWith slide (wBufs w) waves), wSum = slide (wSum w) total }
  where
    (white, rng') = runSeed (wRng w) (noises 6 n)
    (bg, pink') = pinkRun (wPink w) (white 0)
    (units, gens') = unzip (zipWith rhythmRun (wGens w) (map white [1 .. 5]))
    waves = zipWith (\a u -> U.map (a *) u) (wAmp w) units
    total = mixV n ((if wBg w then bgUv else 0, bg) : map ((,) 1) waves)

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Brain rhythms: mix delta, theta, alpha, beta and gamma"
      "1-5: choose a rhythm   up/down: its amount   0: background noise on/off   Z X C: model examples (rest, sleep, thinking)   Space: stop   R: restart"
  , Pictures (map row [0 .. 4])
  -- 足した波
  , noteS 16 "sum" 30 (ys - 14) inkC, note "= the EEG" 30 (ys + 6) dimC, note ("RMS " ++ fmtN (rmsOf (wSum w)) 1 ++ " uV") 30 (ys + 26) dimC
  , baseLine x0 ys tw, traceRow (wSum w) x0 ys tw uvpp inkC 1.5 i0 n4
  , scaleBar (x0 + 8) (ys + 96) 50 uvpp 1 (tw / 4)
  , note ("sampling 250 Hz, 4 s shown" ++ (if wRun w then "" else "  - stopped")) (x0 + 160) (ys + 96) dimC
  -- 右：パワースペクトル
  , plotPanel g [0, 4, 8, 13, 30, 50] []
  , Pictures (map bandBox [0 .. 4])
  , plotNames g "frequency [Hz]" "power spectrum [uV^2/Hz] (sum, last 8 s)" [0, 4, 8, 13, 30, 50] [0, roundPrec 2 (wTop w)]
  , drawCurve g inkC 2 [ i2d k * df | k <- [0 .. 102 :: Int] ] (U.take 103 (wPsd w))
  -- 右下：帯域ごとのパワー（スペクトルを帯域の中で足したもの）
  , note "power in each band [uV^2], and share of the 5" gxx by inkC
  , Pictures [ bar b p | (b, p) <- zip [0 ..] bp ]
  , note "amount (RMS) x 2 -> power x 4 (amplitude^2)" gxx (by + 152) dimC
  , note "synthetic signals, not a real recording" gxx (by + 172) dimC
  , drawSelfTest env selfTest ]
  where
    x0 = 180
    tw = min 530 (envW env * 0.42)
    n4 = 1000
    i0 = nBuf - n4
    uvpp = 1.6
    ys = 580
    df = fsHz / i2d nSeg
    gxx = x0 + tw + 80
    g = graph gxx 140 (envW env - gxx - 40) 360 0 50 0 (wTop w)
    by = 570
    bp = [ psdBand (wPsd w) nSeg lo hi | (lo, hi) <- zip bandLo bandHi ]
    tot = max 1e-9 (sum' bp)
    row b =
      let y = 150 + i2f b * 78
          on = b == wSel w
          a = at' (wAmp w) b 0
          c = bandCol b
      in Pictures [ if on then Color (col pickC) (rectTL 24 (y - 36) (x0 + tw - 14) 72) else Blank
                  , noteS 16 (show (b + 1) ++ " " ++ at' bandNames b "") 30 (y - 14) c
                  , note (showNum (at' bandLo b 0) ++ "-" ++ showNum (at' bandHi b 0) ++ " Hz") 30 (y + 6) (if on then inkC else dimC)
                  , note (showNum a ++ " uV") 30 (y + 25) (if on then inkC else dimC)
                  , barH c 88 (y + 16) 76 6 (a / 60)
                  , baseLine x0 y tw, traceRow (at' (wBufs w) b U.empty) x0 y tw uvpp c 1.5 i0 n4 ]
    bandBox b =
      let xa = gX g (at' bandLo b 0)
          xb = gX g (at' bandHi b 0)
      in Pictures [ Color (colA (if b == wSel w then 60 else 26) (bandCol b)) (rectTL xa (gy g) (xb - xa) (gh g))
                  , sayC (at' ["d", "th", "al", "beta", "gamma"] b "") ((xa + xb) / 2) (gy g + 20) 14 (col (bandCol b)) ]
    bar b p =
      let yy = by + 14 + i2f b * 24
      in Pictures [ note (at' bandNames b "") gxx (yy + 13) (bandCol b), barH (bandCol b) (gxx + 62) (yy + 3) 200 11 (p / tot)
                  , note (fmtN p 0 ++ " uV^2  " ++ fmtN (100 * p / tot) 0 ++ " %") (gxx + 272) (yy + 14) inkC ]

event :: Env -> Event -> World -> IO World
event _ ev w = pure $ case keyOf ev of
  Just (KC c) | c >= '1' && c <= '5' -> w { wSel = fromEnum c - fromEnum '1' }
  Just KU -> change 2
  Just KD -> change (-2)
  Just (KC '0') -> w { wBg = not (wBg w) }
  Just (KC 'z') -> w { wAmp = [8, 6, 40, 6, 2] }         -- 模型：目を閉じて安静（α が強い）
  Just (KC 'x') -> w { wAmp = [50, 12, 4, 2, 0] }        -- 模型：深いねむり（δ が強い）
  Just (KC 'c') -> w { wAmp = [6, 6, 6, 16, 6] }         -- 模型：考えごと（β・γ が相対的に強い）
  Just (KC ' ') -> w { wRun = not (wRun w) }
  Just (KC 'r') -> reset w
  _ -> w
  where change d = w { wAmp = forceList [ if b == wSel w then clampv (a + d) 0 60 else a | (b, a) <- zip [0 ..] (wAmp w) ] }

-- ---------- やってみよう ----------
-- 1. 3（α）を選んで ↑ で量を増やそう。足した波の中に、1 秒に約 10 回のゆれが見えてくる？ スペクトルの山はどこ？
-- 2. Z・X・C の 3 つの模型で、足した波の「見た目」とスペクトルはどう変わる？
-- 3. 0 で背景ノイズを切ると、スペクトルの低い周波数のところはどう変わる？
-- 4. ★ bandQ（道具の中）の α の 6 を 20 にすると、α の波はどう変わる？（山が鋭い = 周波数がそろう）

-- ---- 自己テスト（合成した信号だけを使う）
selfTest :: [(String, Bool)]
selfTest =
  [ ("5 つのリズムのスペクトルの山が、それぞれの帯域の中にある（" ++ dots 1 peaks ++ " Hz、60 秒の記録）", length peaks == 5 && and [ f > lo && f < hi | (f, lo, hi) <- zip3 peaks bandLo bandHi ])
  , ("リズムの大きさ（RMS）が、決めた量の ±15 % 以内（量 1 に対して " ++ dots 2 rmss ++ "）", all (\v -> abs (v - 1) < 0.15) rmss)
  , ("帯域通過フィルタの利得は中心の周波数で 1（誤差 1e-9 以内）、となりの帯域（6 Hz・20 Hz）では 0.3 未満"
    , and [ near (bqGain (bqMake BP f q) f) 1 1e-9 | (f, q) <- zip bandF0 bandQ ] && bqGain (bqMake BP 10 6) 6 < 0.3 && bqGain (bqMake BP 10 6) 20 < 0.3)
  , ("別々のリズムを足すと、パワーはほぼ足し算になる（" ++ fmtN got 0 ++ " と " ++ fmtN want 0 ++ " µV²、±10 %）", abs (got - want) < 0.1 * want)
  , ("FFT のパーセバルの等式：Σ x² = (1/N) Σ |X|²（相対誤差 1e-9 以内）", abs (e1 - e2) < 1e-9 * e1 && e1 > 0)
  , ("背景ノイズは 1/f に近い：周波数が 10 倍（3 → 30 Hz）で密度が約 1/10（傾き " ++ fmtN slope 2 ++ "、−1.4〜−0.6）", slope > -1.4 && slope < -0.6 && abs (rmsOf px - 1) < 0.2)
  , ("同じ種なら同じ波形（1e-6 に丸めたハッシュが一致）、ちがう種ならちがう", mk 5 == mk 5 && mk 5 /= mk 6) ]
  where
    n = 15000
    dots d vs = drop 1 (concatMap (\v -> '・' : fmtN v d) vs)
    (recs, px) = withSeed 7 $ do
      rs <- mapM (\b -> fmap (\z -> fst (rhythmRun (bandRhythm b) (z 0))) (noises 1 n)) [0 .. 4]
      z <- noises 1 n
      pure (rs, fst (pinkRun pinkNew (z 0)))
    rmss = map rmsOf recs
    peaks = [ psdPeak (welchPsd x 1024) 1024 0 125 | x <- recs ]
    want = sum' [ sq (a * r) | (a, r) <- zip ampStart rmss ]
    got = sq (rmsOf (mixV n (zip ampStart recs)))
    x256 = U.slice 500 256 (at' recs 2 U.empty)
    (fr, fi) = fft x256 (U.replicate 256 0)
    e1 = vecDot x256 x256
    e2 = (vecDot fr fr + vecDot fi fi) / 256
    pp = welchPsd px 1024
    slope = log ((psdBand pp 1024 20 40 / 20) / (psdBand pp 1024 2 4 / 2)) / log 10
    mk s = intHash [withSeed s (fmap (\z -> fst (rhythmRun (bandRhythm 2) (z 0))) (noises 1 400))]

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

pickC :: RGB
pickC = (40, 44, 82)                          -- 選んだ行の明るい帯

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

sq :: Double -> Double
sq v = v * v

sum' :: [Double] -> Double                    -- 前から順に足す
sum' = foldl' (+) 0

maxV, minV :: Vec -> Double                   -- 最大と最小（空なら ∓∞）
maxV = U.foldl' max (-1 / 0)
minV = U.foldl' min (1 / 0)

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
rmsOf :: Vec -> Double
rmsOf a = if U.null a then 0 else sqrt (U.foldl' (\s v -> s + v * v) 0 a / i2d (U.length a))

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

bqGain :: Bq -> Double -> Double              -- 周波数 freq [Hz] での利得 |H|
bqGain f freq = hypot nr ni / hypot dr di
  where
    w = (2 * pi * freq) / fsHz
    nr = cb0 f + cb1 f * cos w + cb2 f * cos (2 * w)
    ni = negate (cb1 f * sin w + cb2 f * sin (2 * w))
    dr = 1 + ca1 f * cos w + ca2 f * cos (2 * w)
    di = negate (ca1 f * sin w + ca2 f * sin (2 * w))

impulse :: Int -> Vec                         -- 最初だけ 1、あとは 0
impulse n = U.generate n (\i -> if i == 0 then 1 else 0)

-- 白色ノイズ（RMS 1）を通したときの出力の RMS = √(Σ h[n]²)（h はインパルス応答）
bqNoiseGain :: Bq -> Double
bqNoiseGain f = vecNorm (fst (bqRun f (impulse 6000)))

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

-- 1 区間（x の start から nseg 点）の片側パワースペクトル密度 [単位²/Hz]。全部の周波数で足して df をかけると、区間の 2 乗平均（窓の重みつき）
segPsd :: Vec -> Int -> Int -> Bool -> Vec
segPsd x start nseg useHann = U.generate (h + 1) (\k -> (if k == 0 || k == h then 1 else 2) * (sq (U.unsafeIndex re k) + sq (U.unsafeIndex im k)) / (ws * fsHz))
  where
    h = nseg `div` 2
    seg = U.generate nseg (\i -> ix x (start + i))
    win = hannWin nseg
    ws = if useHann then vecDot win win else i2d nseg
    (re, im) = fft (if useHann then U.zipWith (*) seg win else seg) (U.replicate nseg 0)

-- 長い記録を nseg 点の区間（半分ずつ重ねる）に分け、スペクトルを平均する（ウェルチ法）。k 番目は周波数 k·fs/nseg
welchPsd :: Vec -> Int -> Vec
welchPsd x nseg = if null segs then U.replicate (h + 1) 0 else U.map (/ i2d (length segs)) (foldl' (U.zipWith (+)) (U.replicate (h + 1) 0) segs)
  where
    h = nseg `div` 2
    segs = [ segPsd x s nseg True | s <- takeWhile (\s -> s + nseg <= U.length x) [0, h ..] ]

-- f1 ≤ f < f2 の帯域のパワー [単位²]（密度 × 周波数の刻み df の和）
psdBand :: Vec -> Int -> Double -> Double -> Double
psdBand p nseg f1 f2 = U.ifoldl' (\s k v -> let f = i2d k * df in if f >= f1 && f < f2 then s + v * df else s) 0 p
  where df = fsHz / i2d nseg

-- f1〜f2 でいちばん強い周波数 [Hz]
psdPeak :: Vec -> Int -> Double -> Double -> Double
psdPeak p nseg f1 f2 = i2d (fst (U.ifoldl' pick (-1, 0) p)) * df
  where
    df = fsHz / i2d nseg
    pick (b, best) k v = let f = i2d k * df in if f >= f1 && f <= f2 && (b < 0 || v > best) then (k, v) else (b, best)

-- ---- 合成の脳波：リズム = 白色ノイズを共振するバイカッド（帯域通過）に通したもの。背景 = 1/f に近いノイズ（本物の記録は使わない。単位は µV）
bandNames :: [String]                         -- δ θ α β γ（画面は ASCII だけなので英語で書く）
bandNames = ["delta", "theta", "alpha", "beta", "gamma"]

bandLo, bandHi, bandF0, bandQ :: [Double]
bandLo = [0.5, 4, 8, 13, 30]                  -- 帯域の境目 [Hz]（教科書によって少しちがう）
bandHi = [4, 8, 13, 30, 45]
bandF0 = [2, 6, 10, 20, 38]                   -- 各リズムの中心の周波数
bandQ = [1.5, 4, 6, 4, 6]                     -- ★ 各リズムの鋭さ Q

bandCol :: Int -> RGB
bandCol b = at' [(122, 150, 255), (104, 204, 222), (178, 160, 255), (255, 160, 88), (255, 118, 160)] b (110, 114, 150)

data Rhythm = Rhythm { rF :: !Bq, rG :: !Double }

rhythmNew :: Double -> Double -> Rhythm
rhythmNew f0 q = let f = bqMake BP f0 q in Rhythm f (1 / bqNoiseGain f)

-- 白色ノイズの列 → RMS がほぼ 1 のリズム（と、続きの状態）
rhythmRun :: Rhythm -> Vec -> (Vec, Rhythm)
rhythmRun (Rhythm f g) w = let (y, !f') = bqRun f w in (U.map (* g) y, Rhythm f' g)

bandRhythm :: Int -> Rhythm                   -- b 番目の帯域のリズム（0〜4 = δ〜γ）
bandRhythm b = at' bandRhythms b (rhythmNew 10 6)

bandRhythms :: [Rhythm]
bandRhythms = zipWith rhythmNew bandF0 bandQ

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

-- 何倍かして足し合わせる（列の長さは同じ）
mixV :: Int -> [(Double, Vec)] -> Vec
mixV n = foldl' (\s (k, v) -> U.zipWith (\a b -> a + k * b) s v) (U.replicate n 0)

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

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

-- 横棒：左上 (x, y)、長さ w、高さ h のうち、割合 frac だけ塗る
barH :: RGB -> Float -> Float -> Float -> Float -> Double -> Picture
barH c x y w h frac = Pictures [Color (col lineC) (rectTL x y w h), Color (col c) (rectTL x y (w * d2f (clampv frac 0 1)) h)]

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
