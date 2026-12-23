-- ============================================
-- 08 移動平均とメディアン ─ 心電図（模型、fs = 1000 Hz）に、体の動きによる「とがった雑音」（スパイク、± 1.5 mV、模型）を乗せる。
-- 移動平均（まわり L 点の平均）はスパイクを 1/L の高さにして L 点に広げるだけ。メディアン（まわり L 点を並べたまん中の値）は、
-- スパイクの幅が L の半分より短ければ消してしまう。ただし L を長くしすぎると、どちらも R 波までけずる（R 波もとがっているから）
-- ↑↓ 長さ L　W スパイクの幅　N 新しい雑音　スペース 止める／動かす　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.|.))
import Data.Fixed (mod')
import Data.List (foldl', sort)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

fs08, dur08, spike08 :: Double
fs08 = 1000                                   -- ★ サンプリング周波数（Hz）
dur08 = 10                                    -- ★ 長さ（秒）
spike08 = 1.5                                 -- ★ スパイクの高さ（mV）

nSpike08 :: Int
nSpike08 = 14                                 -- ★ スパイクの個数

ls08, ws08 :: [Int]
ls08 = [3, 5, 9, 15, 31, 61, 121]             -- ★ えらべる長さ L（点。fs = 1000 Hz なので ms と同じ。奇数にする）
ws08 = [1, 2, 4, 8]                           -- ★ スパイクの幅（点）

data World = World
  { wLi, wWi, wSeed :: !Int, wRun :: !Bool, wT :: !Double
  , wIn :: !(U.Vector Double), wSpikes :: [Int], wAvg, wMed :: !(U.Vector Double), wErrA, wErrM :: !(U.Vector Double), wErrIn :: !Double }

world0 :: World
world0 = rebuild08 (World 2 1 8 True 0 U.empty [] U.empty U.empty U.empty U.empty 0)

main :: IO ()
main = runSketch (sketch "96-08 Average or median" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure world0
  , skStep  = \_ dt w -> pure (if wRun w then w { wT = (wT w + realToFrac dt) `mod'` (dur08 - 3) } else w)
  , skDraw  = draw
  , skEvent = event }

n08 :: Int
n08 = floorI (fs08 * dur08)

beats08 :: [Double]
beats08 = beatTimes dur08 72 0.03 8

clean08 :: U.Vector Double
clean08 = ecgWave n08 fs08 beats08

-- i 番目の値（端は端の値をくり返す）
edge :: U.Vector Double -> Int -> Double
edge x i = U.unsafeIndex x (max 0 (min (U.length x - 1) i))

-- 移動平均：まん中の点の前後 (L − 1)/2 点ずつの平均
movAvg :: Int -> U.Vector Double -> U.Vector Double
movAvg len x = U.generate (U.length x) (\i -> foldl' (\s j -> s + edge x j) 0 [i - h .. i + h] / i2d len)
  where h = (len - 1) `div` 2

-- メディアン：同じ L 点を小さい順に並べて、まん中の値を取る。
-- 窓を 1 点ずらすときは、並べ終わった列から出ていく値を 1 つ抜き、入ってくる値を 1 つ入れるだけでよい
movMed :: Int -> U.Vector Double -> U.Vector Double
movMed len x = U.unfoldrExactN (U.length x) step (0, U.fromList (sort [ edge x j | j <- [-h .. h] ]))
  where
    h = (len - 1) `div` 2
    step (!i, !w) = (U.unsafeIndex w h, (i + 1, insertS (edge x (i + 1 + h)) (removeS (edge x (i - h)) w)))
    removeS v w = let k = lowerB v w in U.take k w U.++ U.drop (k + 1) w
    insertS v w = let k = lowerB v w in U.concat [U.take k w, U.singleton v, U.drop k w]

lowerB :: Double -> U.Vector Double -> Int    -- 小さい順の列で、v 以上になる最初の番号（2 分探索）
lowerB v w = go 0 (U.length w)
  where go a z | a >= z = a
               | U.unsafeIndex w m < v = go (m + 1) z
               | otherwise = go a m
          where m = (a + z) `div` 2

-- 心電図 + 小さな白色雑音（0.02 mV）+ スパイク（幅 wid 点）。スパイクの位置も返す
spiky08 :: Int -> Int -> (U.Vector Double, [Int])
spiky08 seed wid = (U.accum (+) base [ (i + j, sg * spike08) | (i, sg) <- sp, j <- [0 .. wid - 1] ], map fst sp)
  where
    base = U.zipWith (\c z -> c + 0.02 * z) clean08 (whiteNoise n08 (seed + 100))
    sp = withSeed seed (timesR nSpike08 (do { i <- rndInt (n08 - 600); u <- rnd; pure (300 + i, if u < 0.5 then -1 else 1) }))

errRms08 :: U.Vector Double -> Double         -- きれいな心電図との差の RMS（mV。両はしの 0.2 秒はのぞく）
errRms08 y = rmsIn 200 (n08 - 400) (U.zipWith (-) y clean08)

rHeight08 :: U.Vector Double -> Double        -- R 波の高さ（拍の平均）
rHeight08 y = meanOf [ U.maximum (U.slice (i - 20) 41 y) | tb <- beats08, let i = jsRound (tb * fs08) ]

-- 新しい信号を作り、全部の L での誤差（グラフ用）も計算する
rebuild08 :: World -> World
rebuild08 w = pick08 w { wIn = x, wSpikes = sort at, wErrA = errs movAvg, wErrM = errs movMed, wErrIn = errRms08 x }
  where (x, at) = spiky08 (wSeed w) (at' ws08 (wWi w) 1)
        errs f = U.fromList [ errRms08 (f len x) | len <- ls08 ]

pick08 :: World -> World                      -- いまの L での結果
pick08 w = w { wAvg = movAvg (lenOf w) (wIn w), wMed = movMed (lenOf w) (wIn w) }

lenOf :: World -> Int
lenOf w = at' ls08 (wLi w) 9

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Moving average or median: spread the spike, or erase it"
      ("Up/Down: length L = " ++ show len ++ " points (" ++ show len ++ " ms)    W: spike width = " ++ show wid ++ " points    N: new noise    Space: stop / go    S: save    fs = " ++ showNum fs08 ++ " Hz")
  , Pictures (zipWith strip [0 ..]
      [ (wIn w, amberC, "input: ECG model + spikes (motion model, +- " ++ showNum spike08 ++ " mV)")
      , (wAvg w, cyanC, "after the moving average, L = " ++ show len ++ " (mV)   grey = original")
      , (wMed w, greenC, "after the median, L = " ++ show len ++ " (mV)   grey = original") ])
  -- 右上：画面の中のスパイク 1 つのまわりを拡大
  , plotAxes gZ "time from the spike (ms)" "one spike (mV)" [-hw, -hw / 2, 0, hw / 2, hw] [-1.5, -1, -0.5, 0, 0.5, 1, 1.5]
  , Pictures [ drawTrace gZ v c sw a nz 1 (i2d (a - sp)) | (v, c, sw) <- [(clean08, dimC, 1), (wIn w, amberC, 1.2), (wAvg w, cyanC, 2), (wMed w, greenC, 2)] ]
  , legend 812 300 [(amberC, "input"), (cyanC, "average"), (greenC, "median")]
  -- 右中：L ごとの誤差
  , plotAxes gE "length L" "RMS of the difference from the clean ECG" [] [0.01, 0.03, 0.1]
  , Pictures [ sayC (show l) (gX gE k) (gy gE + gh gE + 20) 14 (col dimC) | (k, l) <- zip [0 ..] ls08 ]
  , hLine gE (col amberC) 1 (wErrIn w)
  , note "input as it is (mV, log scale)" (gx gE + 8) (gY gE (wErrIn w) - 6) amberC
  , Pictures [ Pictures [curveXY gE c 2 (zip [0 ..] (U.toList e)), dotAt gE c 9 (i2d (wLi w)) (ix e (wLi w))] | (e, c) <- [(wErrA w, cyanC), (wErrM w, greenC)] ]
  -- 数字
  , notes 800 666 20 inkC
      [ "RMS difference (input " ++ fmtN (1000 * wErrIn w) 1 ++ " uV):"
      , "average " ++ fmtN (1000 * ix (wErrA w) (wLi w)) 1 ++ " uV, median " ++ fmtN (1000 * ix (wErrM w) (wLi w)) 1 ++ " uV" ]
  , note ("R wave " ++ fmtN rC 2 ++ " -> avg " ++ fmtN rA 2 ++ ", median " ++ fmtN rM 2 ++ " mV") 800 710 (if rM < 0.9 * rC || rA < 0.9 * rC then roseC else inkC)
  , note ("average: a spike becomes " ++ showNum spike08 ++ " x " ++ show wid ++ " / " ++ show len ++ " = " ++ fmtN (spike08 * i2d (min wid len) / i2d len) 3 ++ " mV, spread over " ++ show (len + wid - 1) ++ " points") 70 722 cyanC
  , note ("median: width " ++ show wid ++ (if small then " <= " else " > ") ++ "(L - 1)/2 = " ++ show half ++ (if small then " -> a spike on a flat part disappears" else " -> the spike stays (at least half of the window)")) 70 744 (if small then greenC else roseC)
  , note "The R wave is about 25 ms wide: with a longer L the median shaves it like a spike." 70 766 dimC
  , drawSelfTest env selfTest ]
  where
    len = lenOf w
    wid = at' ws08 (wWi w) 1
    half = (len - 1) `div` 2
    small = wid <= half
    i0 = floorI (wT w * fs08)
    nW = 3000
    t0 = i2d i0 / fs08
    tk = [ i2d (ceilI t0) + k | k <- [0, 1, 2] ]
    strip k (v, c, title) =
      let g = graph 70 (125 + i2f k * 190) 640 125 t0 (t0 + 3) (-1.7) 1.9
      in Pictures [plotAxes g "time (s)" title tk [-1, 0, 1], if k > (0 :: Int) then drawTrace g clean08 dimC 1 i0 nW fs08 t0 else Blank, drawTrace g v c 1.4 i0 nW fs08 t0]
    -- 画面の中で、心電図がいちばん平らなところにあるスパイクをえらぶ
    flatness i = abs (ix clean08 (i - 20) - ix clean08 i) + abs (ix clean08 (i + 20) - ix clean08 i)
    sp = case [ (flatness i, i) | i <- wSpikes w, i > i0 + 60, i < i0 + nW - 60 ] of
      [] -> headOr 300 (wSpikes w)
      xs -> snd (minimum xs)
    hwI = max 20 len
    hw = i2d hwI
    gZ = graph 800 125 420 230 (-hw) hw (-1.8) 1.8
    a = max 0 (sp - hwI)
    nz = min (n08 - a) (2 * hwI + 1)
    gE = logY (graph 800 440 420 165 (-0.4) (i2d (length ls08) - 0.6) 0.003 0.6)
    rC = rHeight08 clean08
    rA = rHeight08 (wAvg w)
    rM = rHeight08 (wMed w)

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just KU -> pure (pick08 w { wLi = min (length ls08 - 1) (wLi w + 1) })
  Just KD -> pure (pick08 w { wLi = max 0 (wLi w - 1) })
  Just (KC 'w') -> pure (rebuild08 w { wWi = (wWi w + 1) `mod` length ws08 })
  Just (KC 'n') -> pure (rebuild08 w { wSeed = wSeed w + 1 })
  Just (KC ' ') -> pure w { wRun = not (wRun w) }
  Just (KC 's') -> saveSvg "average_or_median" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. L = 3 でスパイクの幅を 1 点 → 2 点（W）にしよう。メディアンが急に効かなくなるのはなぜ？
-- 2. L を 61、121 と長くすると、メディアンのあとの R 波はどうなる？ 誤差のグラフがいちばん低い L はどこ？
-- 3. 移動平均でスパイクを 1/10 の高さにするには L はいくつ必要？ そのとき R 波の高さは？
-- 4. ★ spike08 を 0.2 にして、スパイクではなく小さな白色雑音だけにしたら、移動平均とメディアンのどちらが誤差が小さい？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("平らな背景の上の 1 点のスパイク：メディアン（L = 5）は完全に消す（差は 0）", U.all (== 0.2) (movMed 5 x))
  , ("同じスパイクを移動平均（L = 5）に通すと、高さ 1.5 / 5 = 0.3 が 5 点に広がり、合計は 1.5 のまま", near (ix a 30 - 0.2) 0.3 1e-12 && U.length (U.filter (\v -> abs (v - 0.2) > 1e-12) a) == 5 && near (U.sum (U.map (subtract 0.2) a)) 1.5 1e-12)
  , ("メディアン（L = 5）は幅 2 点 ≤ (L − 1)/2 のスパイクを消し、幅 3 点のスパイクは消せない", U.maximum (movMed 5 (block 30 32)) == 0 && U.maximum (movMed 5 (block 30 33)) == 1)
  , ("かたむいた背景では完全には消えない：メディアンのあとに 1 点ぶんのかたむき（0.01）以下のずれが残る", U.maximum slope <= 0.01 + 1e-12 && U.any (> 1e-12) slope)
  , ("段差：メディアン（L = 9）はそのまま通し、移動平均は 8 点の坂にする", movMed 9 st == st && U.length (U.filter (\v -> v > 1e-9 && v < 1 - 1e-9) (movAvg 9 st)) == 8)
  , ("きれいな心電図の R 波：メディアン L = 5 では 98 % 以上残り、L = 61 では 50 % 未満になる（" ++ fmtN r5 3 ++ " / " ++ fmtN r61 3 ++ " mV）", length beats08 >= 8 && r5 > 0.98 * rc && r61 < 0.5 * rc && r61 > 0)
  , ("スパイク入りの心電図（幅 2 点、L = 9）：差の RMS はメディアン < 移動平均の半分 < 入力のまま", eM < 0.5 * eA && eA < errRms08 px && eM > 0)
  , ("同じ種なら同じスパイクの位置、ちがう種ならちがう位置（" ++ show nSpike08 ++ " 個）", length pat == nSpike08 && pat == snd (spiky08 8 2) && pat /= snd (spiky08 9 2)) ]
  where
    x = U.generate 60 (\i -> if i == 30 then 0.2 + 1.5 else 0.2)
    a = movAvg 5 x
    block p q = U.generate 60 (\i -> if i >= p && i < q then 1 else 0)
    ramp i = 0.01 * i2d i
    slope = U.imap (\i v -> if i >= 3 && i < 57 then abs (v - ramp i) else 0) (movMed 5 (U.generate 60 (\i -> ramp i + (if i == 30 then 2 else 0))))
    st = block 30 60
    rc = rHeight08 clean08
    r5 = rHeight08 (movMed 5 clean08)
    r61 = rHeight08 (movMed 61 clean08)
    (px, pat) = spiky08 8 2
    eM = errRms08 (movMed 9 px)
    eA = errRms08 (movAvg 9 px)

-- ==================================================
-- ここから下は「生体信号の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（計測器の画面：暗い緑の地、蛍光の緑の波形、こはく色の合図）
type RGB = (Float, Float, Float)

bgC :: RGB
bgC = (9, 20, 16)                             -- 背景

inkC :: RGB
inkC = (228, 238, 231)                        -- 文字

greenC :: RGB
greenC = (84, 232, 142)

amberC :: RGB
amberC = (255, 186, 66)

cyanC :: RGB
cyanC = (102, 204, 238)

roseC :: RGB
roseC = (255, 112, 104)

dimC :: RGB
dimC = (146, 168, 156)

panelC :: RGB
panelC = (14, 30, 24)

lineC :: RGB
lineC = (44, 74, 62)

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

whiteNoise :: Int -> Int -> U.Vector Double   -- 平均 0・分散 1 の白色雑音（n 点、種 seed）
whiteNoise n seed = U.generate n (gaussAt (seedOf seed))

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

randn :: R Double                             -- 標準正規乱数
randn = R (\s -> (gaussAt s 0, s + 2 * rngStep))

rndInt :: Int -> R Int                        -- 0〜n−1 の整数
rndInt n = fmap (\u -> min (n - 1) (floorI (u * i2d n))) rnd

timesR :: Int -> R a -> R [a]                 -- n 回くり返して結果を順に集める
timesR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else m >>= \x -> x `seq` go (k - 1) (x : acc)

-- ---- 合成の心電図（模型）：1 拍 = P・Q・R・S・T の 5 つの山（ガウス関数）の和。高さは mV、時刻は R 波の頂点から（秒）
ecgBumps :: [(Double, Double, Double)]        -- (高さ, 中心, 幅 σ)
ecgBumps = [(0.15, -0.20, 0.025), (-0.10, -0.040, 0.010), (1.00, 0, 0.011), (-0.20, 0.035, 0.012), (0.30, 0.25, 0.045)]

ecgBeat :: Double -> Double
ecgBeat dt = foldl' (\v (a, c, s) -> let u = (dt - c) / s in if u > -6 && u < 6 then v + a * exp (-0.5 * u * u) else v) 0 ecgBumps

-- R 波の時刻の列（秒）。jitter = 間隔のゆらぎ（割合）。最初の拍は 0.5 秒
beatTimes :: Double -> Double -> Double -> Int -> [Double]
beatTimes dur bpm jitter seed = withSeed seed (go 0.5)
  where go t | t < dur - 0.45 = do
                 z <- randn
                 rest <- go (t + (60 / bpm) * (1 + jitter * clampv z (-2.5) 2.5))
                 pure (t : rest)
             | otherwise = pure []

ecgWave :: Int -> Double -> [Double] -> U.Vector Double   -- サンプリング周波数 fs で n 点（mV）
ecgWave n fs beats = U.accum (+) (U.replicate n 0)
  [ (i, ecgBeat (i2d i / fs - tb)) | tb <- beats, i <- [max 0 (ceilI ((tb - 0.4) * fs)) .. min (n - 1) (floorI ((tb + 0.6) * fs))] ]

-- ---- 大きさをはかる道具
rmsOf :: U.Vector Double -> Double
rmsOf a = if U.null a then 0 else sqrt (U.foldl' (\s v -> s + v * v) 0 a / i2d (U.length a))

rmsIn :: Int -> Int -> U.Vector Double -> Double   -- i0 番目から n 点だけの RMS
rmsIn i0 n = rmsOf . U.take n . U.drop i0

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1、横・たてを対数にするか
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double, glx, gly :: !Bool }

graph :: Float -> Float -> Float -> Float -> Double -> Double -> Double -> Double -> G
graph x y w h x0 x1 y0 y1 = G x y w h x0 x1 y0 y1 False False

logX, logY :: G -> G                          -- 横軸・たて軸を対数に
logX g = g { glx = True }
logY g = g { gly = True }

unitPos :: Bool -> Double -> Double -> Double -> Float
unitPos lg v a b = d2f (clampv (if lg then log (max v 1e-300 / a) / log (b / a) else (v - a) / (b - a)) (-0.02) 1.02)

gX, gY :: G -> Double -> Float
gX g v = gx g + unitPos (glx g) v (gx0 g) (gx1 g) * gw g
gY g v = gy g + gh g - unitPos (gly g) v (gy0 g) (gy1 g) * gh g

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

-- 波形：arr[i0 .. i0+n) を、時刻 t0 + k/fs の位置に。点が多いときは画面の 1 列ごとに最小と最大を描く（とがった山を落とさない）
drawTrace :: G -> U.Vector Double -> RGB -> Float -> Int -> Int -> Double -> Double -> Picture
drawTrace g arr c sw i0 n0 fs t0 = Color (col c) (polyline sw (go 0))
  where
    n = max 0 (min n0 (U.length arr - i0))
    per = max 1 (floor (i2f n / (gw g * 1.5))) :: Int
    go k | k >= n = []
         | per == 1 = (x, gY g (U.unsafeIndex arr (i0 + k))) : go (k + 1)
         | otherwise = (x, gY g lo) : (x, gY g hi) : go (k + per)
      where
        x = gX g (t0 + i2d k / fs)
        part = U.slice (i0 + k) (min per (n - k)) arr
        lo = U.foldl' min (1 / 0) part
        hi = U.foldl' max (-1 / 0) part

legend :: Float -> Float -> [(RGB, String)] -> Picture   -- 凡例：[(色, 名前)]
legend x y items = Pictures
  [ Pictures [Color (col c) (lineW 3 (x, yy) (x + 18, yy)), say s (x + 26) (yy + 6) 14 (col inkC)]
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

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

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
drawSelfTest env rs = say (selfTestLine rs) (envW env - 210) (envH env - 14) 14 (col (if all snd rs then greenC else roseC))
