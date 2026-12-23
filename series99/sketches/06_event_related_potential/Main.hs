-- ============================================
-- 06 事象関連電位 ─ 同じ音（よくある刺激）の中に、ときどきちがう音（まれな刺激）がまじる。まれな刺激に気づくと、
-- 約 300 ms あとに数 µV の小さな山が出る（P300 の模型）。でも 1 回ぶんの波形では、背景の脳波（十数 µV）に埋もれて見えない。
-- 刺激の時刻でそろえて N 回ぶんを足して平均すると、刺激と関係のない背景は打ち消し合って約 1/√N になり、山が見えてくる（加算平均）。
-- 左：いちばん新しい 1 回と、まれ／よくある刺激ごとの平均。右：残ったノイズが 1/√N で減るようす。合成データの模型
-- スペース 止める　↑↓ 刺激を出す速さ　P 山の大きさ（0 にもできる）　N 新しい種で最初から　R 最初から　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl')
import qualified Data.Vector.Unboxed as U
import Data.Int (Int32)
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

p3Uv, p3Ms, p3Sd, n1Uv, n1Ms, n1Sd, rareP, bgA, bgP :: Double
p3Uv = 9                                      -- ★ まれな刺激のあとの山の高さ [µV]
p3Ms = 300                                    -- ★ 山の中心 [ms]
p3Sd = 50                                     -- ★ 山の広がり [ms]
n1Uv = -3                                     -- どちらの刺激にも出る小さな谷（音が聞こえたことへの反応の模型）
n1Ms = 100
n1Sd = 25
rareP = 0.2                                   -- ★ まれな刺激の割合
bgA = 8                                       -- 背景の脳波：α の量 [µV]
bgP = 8                                       -- 背景の脳波：1/f ノイズの量 [µV]

nEp, nPre, nSmooth :: Int
nEp = 250                                     -- 1 回ぶん = 250 点（刺激の 200 ms 前から 800 ms あとまで）
nPre = 50                                     -- 刺激は 50 点目
nSmooth = 25                                  -- 山の時刻を読む前の移動平均（25 点 = 100 ms = α のちょうど 1 周期ぶん）

-- 実験 1 回ぶん：背景の状態、よくある（0）／まれ（1）の合計と回数、最新の 1 回、刺激の列（新しい順）、残ったノイズの記録（新しい順）
data Run = Run { rAl :: !Rhythm, rPk :: !Pink, rSum0, rSum1 :: !Vec, rCnt0, rCnt1 :: !Int, rLast :: !Vec, rRare :: !Bool, rSeq :: ![Bool], rCurve :: ![(Int, Double)], rSingle :: !Double }

data World = World { wSeed :: !Int, wAmp :: !Double, wRun :: !Bool, wRate, wAcc :: !Double, wRng :: !Word32, wExp :: !Run }

reset :: Int -> Double -> World -> World
reset seed amp w = w { wSeed = seed, wAmp = amp, wRng = rng, wExp = r }
  where (r, rng) = runSeed (seedOf seed) (runNew >>= addMany amp 5)

world0 :: World
world0 = reset 606 p3Uv (World 606 p3Uv True 6 0 1 (withSeed 1 runNew))

main :: IO ()
main = runSketch (sketch "99-06 Event-related potential" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure world0
  , skStep  = \_ dt w -> let (n, acc) = ticksOf (wRate w) (wAcc w) dt
                             (r', rng') = runSeed (wRng w) (addMany (wAmp w) n (wExp w))
                         in pure (if wRun w && rCnt0 (wExp w) + rCnt1 (wExp w) < 5000 then w { wAcc = acc, wRng = rng', wExp = r' } else w)
  , skDraw  = draw
  , skEvent = event }

-- ---- 模型
epochMs :: Int -> Double                      -- 点の番号 → 刺激からの時間 [ms]
epochMs i = i2d ((i - nPre) * 1000) / fsHz

template :: Bool -> Double -> Vec             -- 背景がないときの「本当の」反応（まれ：谷 + 山、よくある：谷だけ）
template rare amp = U.generate nEp (\i -> let ms = epochMs i in bump ms n1Uv n1Ms n1Sd + (if rare then bump ms amp p3Ms p3Sd else 0))
  where bump ms a c sd = a * exp (-0.5 * sq ((ms - c) / sd))

-- 背景の脳波を n 点（止めずに作りつづけ、刺激のたびに 250 点を切り出す）
backRun :: Int -> Rhythm -> Pink -> R (Vec, Vec, Rhythm, Pink)
backRun n al pk = do
  white <- noises 2 n
  let (a, !al') = rhythmRun al (white 0)
      (p, !pk') = pinkRun pk (white 1)
  pure (a, p, al', pk')

runNew :: R Run
runNew = do
  (_, _, al, pk) <- backRun 500 (bandRhythm 2) pinkNew
  pure (Run al pk zeros zeros 0 0 zeros False [] [] 0)
  where zeros = U.replicate nEp 0

-- 刺激を 1 回出す。乱数の順番：まれかどうか → 刺激の間のすきま → 背景
runAdd :: Double -> Run -> R Run
runAdd amp r = do
  rare <- fmap (< rareP) rnd
  gap <- fmap (50 +) (rndInt 100)
  (a, p, al', pk') <- backRun (gap + nEp) (rAl r) (rPk r)
  let tp = template rare amp
      x = U.zipWith3 (\t u v -> t + bgA * u + bgP * v) tp (U.drop gap a) (U.drop gap p)
      base = r { rAl = al', rPk = pk', rLast = x, rRare = rare, rSeq = forceList (take 40 (rare : rSeq r)) }
      c = rCnt1 r + 1
      s1 = U.zipWith (+) (rSum1 r) x
  pure $ if not rare then base { rSum0 = U.zipWith (+) (rSum0 r) x, rCnt0 = rCnt0 r + 1 } else
    let nz = resid (U.map (/ i2d c) s1) tp    -- ノイズ = 平均と「本当の反応」の差の RMS（模型なので本当の反応が分かる）
    in base { rSum1 = s1, rCnt1 = c, rSingle = if c == 1 then resid x tp else rSingle r
            , rCurve = if c .&. (c - 1) == 0 || c `mod` 50 == 0 then nz `seq` ((c, nz) : rCurve r) else rCurve r }

addMany :: Double -> Int -> Run -> R Run
addMany amp n r = if n <= 0 then pure r else runAdd amp r >>= \r' -> r' `seq` addMany amp (n - 1) r'

avg0, avg1 :: Run -> Vec                      -- よくある刺激・まれな刺激の加算平均
avg0 r = U.map (/ i2d (max 1 (rCnt0 r))) (rSum0 r)
avg1 r = U.map (/ i2d (max 1 (rCnt1 r))) (rSum1 r)

resid :: Vec -> Vec -> Double                 -- 差の RMS
resid a tp = rmsOf (U.zipWith (-) a tp)

smooth :: Vec -> Vec                          -- 前後 12 点ずつの移動平均（位相がずれない）。10 Hz の α の残りをちょうど消す
smooth a = U.generate n (\i -> let { lo = max 0 (i - h); hi = min (n - 1) (i + h) } in U.sum (U.slice lo (hi - lo + 1) a) / i2d (hi - lo + 1))
  where n = U.length a
        h = (nSmooth - 1) `div` 2

peakMs :: Vec -> Double                       -- 平均波形をならしてから、150〜500 ms でいちばん高い点の時刻 [ms]
peakMs a = epochMs (argMaxV (U.imap (\i v -> if epochMs i >= 150 && epochMs i <= 500 then v else -1e9) (smooth a)))

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Event-related potential: averaging N trials reveals a buried bump (P300 model)"
      ("Space: stop   up/down: speed (" ++ showNum (wRate w) ++ " per s)   P: bump size (" ++ showNum amp ++ " uV)   N: new seed   R: restart   S: save")
  -- 刺激の列
  , note "stimuli (newest right):" 30 118 inkC
  , Pictures [ if rr then Color (col orangeC) (circleAt x 113 11) else Color (col lineC) (circleAt x 113 7) | (i, rr) <- zip [0 ..] (reverse (rSeq r)), let x = 280 + 14 * i2f i ]
  , note ("big = rare (" ++ show n1 ++ ")  small = common (" ++ show n0 ++ ")") 860 118 dimC
  -- 左上：いちばん新しい 1 回
  , plotAxes g1 "" ("newest single trial [uV] (" ++ (if rRare r then "rare" else "common") ++ " stimulus)") [-200, 0, 300, 800] [-40, 0, 40]
  , axes g1
  , drawCurve g1 (if rRare r then orangeC else dimC) 1.5 xs (rLast r)
  , if rRare r then drawCurve g1 inkC 1 xs truth else Blank
  -- 左下：加算平均
  , plotAxes g2 "time from the stimulus [ms]" "average [uV] (vertical scale about 4 x the upper one)" [-200, 0, 100, 300, 500, 800] [-8, 0, 7, 14]
  , axes g2
  , drawCurve g2 inkC 1 xs truth
  , if n0 > 0 then drawCurve g2 lavC 2 xs (avg0 r) else Blank
  , if n1 > 0 then drawCurve g2 orangeC 2.5 xs (avg1 r) else Blank
  -- 右：ノイズと N
  , plotAxes g3 "number of rare trials N" "noise left in the average [uV] (RMS)" [0, gx1 g3 / 2, gx1 g3] [0, gy1 g3 / 2, gy1 g3]
  , if rSingle r > 0 then Pictures
      [ Color (col dimC) (polyline 1.5 [ (gX g3 nn, gY g3 (rSingle r / sqrt nn)) | k <- [1 .. 100 :: Int], let nn = 1 + ((gx1 g3 - 1) * i2d (k - 1)) / 99 ])
      , Pictures [ dotRing 1 inkC orangeC (gX g3 (i2d c)) (gY g3 nz) 9 | (c, nz) <- rCurve r ] ] else Blank
  , legend (gx g3 + gw g3 - 200) (gy g3 + 16) [(dimC, "single / sqrt(N)"), (orangeC, "measured (dots)")]
  , notes gxx ty 24 inkC
      [ "single trial: noise " ++ fmtN (rSingle r) 1 ++ " uV, bump " ++ showNum amp ++ " uV"
      , "average of " ++ show n1 ++ ": noise " ++ (if n1 > 0 then fmtN left 2 else "?") ++ " uV"
      , "  = " ++ fmtN (left / max 1e-9 (rSingle r)) 2 ++ " x single   (1/sqrt(N) = " ++ fmtN (1 / sqrt (i2d (max 1 n1))) 2 ++ ")"
      , if n1 >= 10 then "peak of the average: " ++ fmtN (peakMs (avg1 r)) 0 ++ " ms (smoothed)" else "peak of the average: - (too few trials)" ]
  , notes gxx (ty + 108) 20 dimC
      [ "half the noise needs 4 times the trials", "P: with bump 0, averaging shows nothing", "synthetic model, sampling 250 Hz" ++ (if wRun w then "" else "  - stopped") ]
  , note "lines in the lower left graph:" gxx (ty + 184) inkC
  , legend gxx (ty + 204) [(orangeC, "average, rare (N = " ++ show n1 ++ ")"), (lavC, "average, common (N = " ++ show n0 ++ ")"), (inkC, "true response of the model")]
  , drawSelfTest env selfTest ]
  where
    r = wExp w
    amp = wAmp w
    (n0, n1) = (rCnt0 r, rCnt1 r)
    xs = map epochMs [0 .. nEp - 1]
    truth = template True amp
    gwid = min 620 (envW env * 0.5)
    g1 = graph 80 165 gwid 200 (-200) 800 (-40) 40
    g2 = graph 80 440 gwid 250 (-200) 800 (-8) 14
    axes g = Pictures [hLine g (col lineC) 1 0, vLine g (col dimC) 1 0]
    gxx = 80 + gwid + 90
    g3 = graph gxx 165 (max 240 (envW env - gxx - 60)) 200 0 (i2d (max 100 n1)) 0 (max 4 (i2d (ceilI (rSingle r * 1.1))))
    ty = 430
    left = resid (avg1 r) truth

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just (KC ' ') -> pure w { wRun = not (wRun w) }
  Just KU -> pure w { wRate = min 30 (wRate w + 2) }
  Just KD -> pure w { wRate = max 2 (wRate w - 2) }
  Just (KC 'p') -> pure (reset (wSeed w) (if wAmp w == p3Uv then 0 else if wAmp w == 0 then 3 else p3Uv) w)
  Just (KC 'n') -> pure (reset (wSeed w + 1) (wAmp w) w)
  Just (KC 'r') -> pure (reset 606 p3Uv w)
  Just (KC 's') -> saveSvg "event_related_potential" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. R で最初からにして、まれな刺激の平均（オレンジ）を見よう。N がいくつくらいで「山がある」と言える？
-- 2. 右のグラフで、N = 25 と N = 100 のノイズをくらべよう。回数が 4 倍で、ノイズは何倍？
-- 3. P で山を 3 µV にすると、同じ N で見える？ 0 µV にすると、まれな刺激とよくある刺激の平均に差は出る？
-- 4. ★ bgA（背景の α）を 30 にすると？ 目を閉じてうとうとした人の記録では、なぜ回数がたくさんいる？

-- ---- 自己テスト（合成した信号だけを使う）
selfTest :: [(String, Bool)]
selfTest =
  [ ("100 回の加算平均に残るノイズ（" ++ fmtN nz 2 ++ " µV）は、1 回のノイズ（" ++ fmtN s1 1 ++ " µV）の 0.15 倍以下（理論は 1/√100 = 0.1）", s1 > 5 && nz <= 0.15 * s1)
  , ("100 回の平均の山の時刻（100 ms の移動平均のあと）は " ++ fmtN pm 0 ++ " ms：300 ms の ±20 ms 以内", abs (pm - p3Ms) <= 20)
  , ("まれな刺激の平均には 300 ms に山がある（" ++ fmtN sm1 1 ++ " µV）が、よくある刺激の平均にはない（" ++ fmtN sm0 1 ++ " µV）", sm1 > 0.6 * p3Uv && abs sm0 < 0.2 * p3Uv && rCnt0 r > 200)
  , ("まれな刺激の割合は約 20 %（" ++ show tot ++ " 回のうち " ++ show (rCnt1 r) ++ " 回 = " ++ fmtN (100 * share) 0 ++ " %、12〜28 %）", share > 0.12 && share < 0.28)
  , ("模型の「本当の」反応：山は 300 ms で高さ " ++ showNum p3Uv ++ " µV、刺激の前（−200〜0 ms）はほぼ 0", near (epochMs bi) p3Ms 4 && near (ix tp bi) p3Uv 0.01 && abs (ix tp 0) < 1e-3 && near (epochMs nPre) 0 1e-12)
  , ("山を 0 µV にすると、50 回平均しても 200〜400 ms に山は出ない（最大 " ++ fmtN zm 2 ++ " µV < 2 µV）", zm < 2)
  , ("同じ種なら同じ実験（1e-6 に丸めたハッシュが一致）、ちがう種ならちがう", mk 5 == mk 5 && mk 5 /= mk 6) ]
  where
    tp = template True p3Uv
    -- まれな刺激が n 回になるまで続ける（まれな 1 回ごとのノイズも集める）
    untilRare amp n q acc
      | rCnt1 q >= n = pure (q, acc)
      | otherwise = runAdd amp q >>= \q' -> untilRare amp n q' (if rRare q' then resid (rLast q') tp : acc else acc)
    (r, singles) = withSeed 61 (runNew >>= \q -> untilRare p3Uv 100 q [])
    s1 = sqrt (meanOf (map sq (reverse singles)))
    nz = resid (avg1 r) tp
    tot = rCnt0 r + rCnt1 r
    share = i2d (rCnt1 r) / i2d (max 1 tot)
    pm = peakMs (avg1 r)
    i300 = nPre + floorI (p3Ms * fsHz / 1000 + 0.5)
    sm1 = ix (smooth (avg1 r)) i300
    sm0 = ix (smooth (avg0 r)) i300
    bi = argMaxV tp
    z = smooth (avg1 (fst (withSeed 62 (runNew >>= \q -> untilRare 0 50 q []))))
    zm = maximum (0 : [ abs (ix z i) | i <- [0 .. nEp - 1], epochMs i >= 200, epochMs i <= 400 ])
    mk s = let q = withSeed s (runNew >>= addMany p3Uv 30) in intHash [rSum0 q, rSum1 q, U.fromList [i2d (rCnt0 q), i2d (rCnt1 q)]]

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

ceilI :: Double -> Int
ceilI v = ceiling (clampv v (-1e15) 1e15)

-- JavaScript の Math.round（.5 は大きいほうへ）
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else foldl' (+) 0 xs / i2d (length xs)

-- いちばん大きい値の番号（同点なら小さい番号）
argMaxV :: U.Vector Double -> Int
argMaxV v = if U.null v then 0 else U.maxIndexBy (\a b -> if a < b then LT else GT) v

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

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\s -> (uniAt s 0, s + rngStep))

rndInt :: Int -> R Int                        -- 0〜n−1 の整数
rndInt n = fmap (\u -> min (n - 1) (floorI (u * i2d n))) rnd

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

impulse :: Int -> Vec                         -- 最初だけ 1、あとは 0
impulse n = U.generate n (\i -> if i == 0 then 1 else 0)

-- 白色ノイズ（RMS 1）を通したときの出力の RMS = √(Σ h[n]²)（h はインパルス応答）
bqNoiseGain :: Bq -> Double
bqNoiseGain f = vecNorm (fst (bqRun f (impulse 6000)))

-- ---- 合成の脳波：リズム = 白色ノイズを共振するバイカッド（帯域通過）に通したもの。背景 = 1/f に近いノイズ（本物の記録は使わない。単位は µV）
bandLo, bandHi, bandF0, bandQ :: [Double]
bandLo = [0.5, 4, 8, 13, 30]                  -- 帯域の境目 [Hz]（教科書によって少しちがう）
bandHi = [4, 8, 13, 30, 45]
bandF0 = [2, 6, 10, 20, 38]                   -- 各リズムの中心の周波数
bandQ = [1.5, 4, 6, 4, 6]                     -- ★ 各リズムの鋭さ Q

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

-- 折れ線：xs の位置に ys。長いときは間引いて 700 点まで
drawCurve :: G -> RGB -> Float -> [Double] -> Vec -> Picture
drawCurve g c sw xs ys = curveXY g c sw [ p | (i, p) <- zip [0 :: Int ..] (zip xs (U.toList ys)), i `mod` stride == 0 ]
  where stride = max 1 (ceilI (i2d (U.length ys) / 700))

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

-- 縁どりのある円（中心 (x, y)、直径 d、縁の太さ wt）
dotRing :: Float -> RGB -> RGB -> Float -> Float -> Float -> Picture
dotRing wt edge inside x y d = Pictures [Color (col inside) (circleAt x y d), Color (col edge) (ringAt x y d wt)]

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
