-- ============================================
-- 10 スパイク列の統計 ─ 同じ刺激でも、スパイクの時刻は毎回ばらつく。そのばらつき方を数字にする。
-- 上：ポアソン過程（どの瞬間も同じ確率 r·dt でスパイクが出る。前のスパイクを覚えていない）
-- 下：不応期つき（スパイクのあと t_ref のあいだは出ない。そのあとはポアソン。平均の速さは同じ r にそろえる）
-- 発火間隔（ISI）のヒストグラム：ポアソンなら指数分布 r·e^(−r·t)。不応期つきは t_ref だけ右にずれる。
-- 変動係数 CV = ISI の標準偏差 / 平均（ポアソンは 1、不応期つきは 1 − r·t_ref）
-- ファノ因子 F = 窓の中のスパイク数の分散 / 平均（ポアソンは 1。長い窓では CV² に近づく）
-- 乱数は種つき（mulberry32）。信号はすべて、この式から作った合成のスパイク列。
-- ↑↓ 平均の速さ r　← → 不応期 t_ref　N 新しい種　S 画面を保存（SVG）
-- ============================================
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

nSpk10 :: Int                                 -- ★ 1 本の列のスパイクの数
nSpk10 = 6000

fanoWin10, bin10, histMax10 :: Double
fanoWin10 = 0.1                               -- ★ ファノ因子を数える窓 [s]
bin10 = 2                                     -- ヒストグラムの幅 [ms] と右はし [ms]
histMax10 = 100

-- n 発のスパイクの時刻 [s]。ISI = t_ref + 指数分布（平均が 1/hz になるように）
makeTrain :: Double -> Double -> Int -> R (U.Vector Double)
makeTrain hz tRefMs n = fmap (\es -> U.scanl1' (+) (U.map (tRef +) (U.fromListN n es))) (timesR n (rndExp lam))
  where tRef = tRefMs / 1000
        lam = 1 / (1 / hz - tRef)

isis :: U.Vector Double -> U.Vector Double    -- 発火間隔の列 [s]
isis ts = U.zipWith (-) (U.drop 1 ts) ts

isiStats :: U.Vector Double -> (Double, Double, Double)   -- ISI の平均 [s]、CV、いちばん短い ISI
isiStats ts = (m, sqrt (U.foldl' (\s d -> s + (d - m) * (d - m)) 0 ds / n) / m, U.foldl' min (1 / 0) ds)
  where ds = isis ts
        n = i2d (U.length ds)
        m = (ix ts (U.length ts - 1) - ix ts 0) / n

fanoFactor :: U.Vector Double -> Double -> (Double, Int)  -- 長さ win の窓にならべて、スパイク数の分散 / 平均。窓の数も
fanoFactor ts win = (v / i2d nWin / m, nWin)
  where
    nWin = floorI (ix ts (U.length ts - 1) / win)
    ks = U.filter (< nWin) (U.map (\t -> floorI (t / win)) ts)
    cnt = U.accumulate (+) (U.replicate nWin 0) (U.map (\k -> (k, 1)) ks) :: U.Vector Double
    m = U.sum cnt / i2d nWin
    v = U.foldl' (\s c -> s + (c - m) * (c - m)) 0 cnt

isiHistogram :: U.Vector Double -> U.Vector Double        -- 密度 [1/ms]（全体の面積が 1）
isiHistogram ts = U.map (/ (i2d (U.length ds) * bin10)) (U.accumulate (+) (U.replicate nb 0) (U.map (\k -> (k, 1)) ks))
  where nb = floorI (histMax10 / bin10)
        ds = isis ts
        ks = U.filter (< nb) (U.map (\d -> floorI ((d * 1000) / bin10)) ds)

isiDensity :: Double -> Double -> Double -> Double        -- 理論の密度 [1/ms]
isiDensity hz tRefMs tMs = if tMs < tRefMs then 0 else lam * exp (negate lam * (tMs - tRefMs))
  where lam = 1 / (1000 / hz - tRefMs)

data Train = Train { tTimes, tHist :: !(U.Vector Double), tCv, tMean, tFano, tRefOf :: !Double }

buildTrain :: Double -> Double -> Int -> Train
buildTrain hz tRefMs seed = Train ts (isiHistogram ts) cv m (fst (fanoFactor ts fanoWin10)) tRefMs
  where ts = withSeed seed (makeTrain hz tRefMs nSpk10)
        (m, cv, _) = isiStats ts

data World = World { wHz, wRef :: !Double, wSeed :: !Int, wPlay :: !Double, wPois, wRefr :: !Train }

rebuild :: Double -> Double -> Int -> World
rebuild hz tr0 seed = World hz tr seed 0 (buildTrain hz 0 (1000 + seed)) (buildTrain hz tr (2000 + seed))
  where tr = clampv tr0 0 (i2d (floorI (800 / hz)))       -- r·t_ref は 0.8 まで

start10 :: World
start10 = rebuild 40 5 1

main :: IO ()
main = runSketch (sketch "98-10 Spike train statistics" start10)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure start10
  , skStep  = \_ _ w -> let t = wPlay w + 1 / 120
                            end q = ix (tTimes q) (nSpk10 - 1) - 2
                        in pure w { wPlay = if t > end (wPois w) || t > end (wRefr w) then 0 else t }
  , skDraw  = draw
  , skEvent = event }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Spike train statistics: interval histogram, CV, Fano factor" "Up / Down: mean rate r    Left / Right: refractory period t_ref    N: new seed    S: save"
  , one 0 (wPois w) yelC "Poisson process (no refractory period)"
  , one 1 (wRefr w) cyaC ("with a refractory period (t_ref = " ++ showNum (wRef w) ++ " ms)")
  , note ("r = " ++ showNum hz ++ " Hz    " ++ show nSpk10 ++ " spikes each    seed " ++ show (wSeed w) ++ "    white line = theory    (synthetic spike trains)") 30 (envH env - 14) dimC
  , drawSelfTest env selfTest ]
  where
    hz = wHz w
    x = 80
    gW = envW env - 400
    rowH = (envH env - 150) / 2
    one :: Int -> Train -> RGB -> String -> Picture
    one k tr c name = Pictures
      [ noteS 16 name x (y + 12) c
      -- ラスター：1.5 秒の窓がゆっくり流れる
      , panelBox x (y + 22) gW 46
      , Color (col c) (Pictures [ lineW 1.5 (sx, y + 28) (sx, y + 62) | t <- U.toList (U.takeWhile (< wPlay w + 1.5) (U.drop (firstAfter (tTimes tr) (wPlay w)) (tTimes tr))), let sx = x + d2f ((t - wPlay w) / 1.5) * gW ])
      , sayR "time -> (1.5 s)" (x + gW) (y + 86) 14 (col dimC)
      -- ISI のヒストグラム + 理論の曲線
      , plotAxes g "interval between spikes ISI (ms)" "density (1/ms)" [0, 20 .. 100] [0, roundPrec 2 (gy1 g / 2)]
      , Color (colA 110 c) (Pictures [ rectTL (gX g (i2d b * bin10) + 0.5) (gy g + gh g - h) (gw g / i2f nb - 1) h | b <- [0 .. nb - 1], let h = d2f (clampv (ix (tHist tr) b / gy1 g) 0 1) * gh g ])
      , curveXY g inkC 1.5 [ (t, isiDensity hz (tRefOf tr) t) | q <- [0 .. 400 :: Int], let t = i2d q * 0.25 ]
      -- 数字
      , noteS 15 ("mean rate " ++ fmtN (1 / tMean tr) 1 ++ " Hz") rx ry inkC
      , noteS 22 ("CV = " ++ fmtN (tCv tr) 3) rx (ry + 36) c
      , note ("theory " ++ fmtN (1 - hz * tRefOf tr / 1000) 2) rx (ry + 58) dimC
      , noteS 19 ("Fano F = " ++ fmtN (tFano tr) 3) rx (ry + 92) c
      , note ("window " ++ showNum (fanoWin10 * 1000) ++ " ms, CV^2 = " ++ fmtN (tCv tr * tCv tr) 2) rx (ry + 114) dimC
      , notes rx (ry + 144) 20 dimC (if k == 0 then ["the shorter the interval,", "the more often it occurs"] else ["no interval is shorter than", "t_ref: more regular"]) ]
      where
        y = 104 + i2f k * rowH
        g = G x (y + 112) gW (rowH - 172) 0 histMax10 0 (max 0.05 (hz / 1000 * 1.9))
        nb = U.length (tHist tr)
        rx = x + gW + 26
        ry = y + 40

firstAfter :: U.Vector Double -> Double -> Int   -- t 以後の最初の番号（2 分法）
firstAfter ts t = go 0 (U.length ts)
  where go lo hi | lo >= hi = lo
                 | ix ts mid < t = go (mid + 1) hi
                 | otherwise = go lo mid
          where mid = (lo + hi) `div` 2

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just KU -> pure (rebuild (clampv (wHz w + 5) 5 100) (wRef w) (wSeed w))
  Just KD -> pure (rebuild (clampv (wHz w - 5) 5 100) (wRef w) (wSeed w))
  Just KR -> pure (rebuild (wHz w) (wRef w + 1) (wSeed w))
  Just KL -> pure (rebuild (wHz w) (wRef w - 1) (wSeed w))
  Just (KC 'n') -> pure (rebuild (wHz w) (wRef w) (wSeed w + 1))
  Just (KC 's') -> saveSvg "spike_train_statistics" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. ポアソン過程の CV と F は 1 に近い？ N で種を変えても、だいたい同じ？
-- 2. → で不応期を長くすると、CV はどう変わる？ 1 − r·t_ref とくらべよう。ラスターの見た目は？
-- 3. ↑ で r を上げると、同じ t_ref でも CV が下がる。なぜ？（間隔のうち、不応期がしめる割合）
-- 4. ★ nSpk10 を 200 にすると、CV や F は種ごとにどれくらいばらつく？
-- 5. ★ fanoWin10 を 0.01 にすると、不応期つきの F は CV² から離れて 1 に近づく。なぜ？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("ポアソン列 6000 発：CV = " ++ fmtN cvP 3 ++ "（1 ± 0.15）", U.length p == 6000 && near cvP 1 0.15)
  , ("ポアソン列：ファノ因子 = " ++ fmtN fP 3 ++ "（1 ± 0.15、窓 " ++ show nWin ++ " 個）", nWin > 1000 && near fP 1 0.15)
  , ("平均の速さは、どちらの列も 40 Hz（± 5 %）", near (1 / mP) 40 2 && near (1 / mR) 40 2)
  , ("不応期 5 ms の列：5 ms より短い間隔は 1 つもなく、CV = " ++ fmtN cvR 3 ++ " < 1（理論 1 − r·t_ref = 0.8、± 0.05）", minR >= 0.005 && cvR < 1 && near cvR 0.8 0.05)
  , ("不応期つきのファノ因子 " ++ fmtN fR 3 ++ " はポアソンより小さく、CV² = 0.64 に近い（± 0.15）", fR < fP && near fR 0.64 0.15)
  , ("ポアソンの ISI は指数分布：平均より短い間隔の割合は 1 − 1/e = 0.632（± 0.03）：" ++ fmtN below 3, near below (1 - exp (-1)) 0.03)
  , ("ヒストグラムの面積は、100 ms までにおさまる割合 1 − e^(−4) = 0.982（± 0.01）", near (U.sum (isiHistogram p) * bin10) (1 - exp (-4)) 0.01)
  , ("同じ種なら同じ列、ちがう種ならちがう列。乱数の位置はテストの前と同じ", intHash [a] == intHash [b] && intHash [a] /= intHash [c] && after == seedOf 98) ]
  where
    p = withSeed 11 (makeTrain 40 0 6000)
    r = withSeed 12 (makeTrain 40 5 6000)
    (mP, cvP, _) = isiStats p
    (mR, cvR, minR) = isiStats r
    (fP, nWin) = fanoFactor p 0.1
    (fR, _) = fanoFactor r 0.1
    below = i2d (U.length (U.filter (< 0.025) (isis p))) / 5999
    -- 種 98 の列のとちゅうで別の種を使っても、もとの列の位置は動かない
    ((a, b, c), after) = runR ((,,) <$> pushed 7 (makeTrain 40 5 500) <*> pushed 7 (makeTrain 40 5 500) <*> pushed 8 (makeTrain 40 5 500)) (seedOf 98)

-- ==================================================
-- ここから下は「神経の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（暗室のオシロスコープ：黄色の波形、水色の補助線、白っぽい文字）
type RGB = (Float, Float, Float)

bgC :: RGB
bgC = (17, 13, 27)                            -- 背景（暗室）

inkC :: RGB
inkC = (238, 234, 224)                        -- 文字

yelC :: RGB
yelC = (255, 214, 64)

cyaC :: RGB
cyaC = (104, 218, 232)

okC :: RGB
okC = (126, 224, 150)

badC :: RGB
badC = (255, 112, 92)

dimC :: RGB
dimC = (158, 152, 182)

panelC :: RGB
panelC = (27, 22, 41)

lineC :: RGB
lineC = (66, 58, 92)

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

-- 配列の i 番目（なければ 0）
ix :: U.Vector Double -> Int -> Double
ix v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

-- 数を書く（小数 d 桁。"-0.00" は "0.00" に。負の符号は −。画面では ASCII の - になる）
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

timesR :: Int -> R a -> R [a]                 -- n 回くり返して結果を順に集める
timesR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else m >>= \x -> x `seq` go (k - 1) (x : acc)

rndExp :: Double -> R Double                  -- 指数分布（平均 1/lam）
rndExp lam = fmap (\u -> negate (log (1 - u)) / lam) rnd

pushed :: Int -> R a -> R a                   -- 別の用事で種 seed の乱数を使う。今の位置は動かない
pushed seed m = R (\s -> (withSeed seed m, s))

-- ---- 値を 1e-6 に丸めた整数の列のハッシュ（FNV-1a 32 ビット）。同じ中身なら同じ数
intHash :: [U.Vector Double] -> Word32
intHash = foldl' (U.foldl' byte4) 0x811c9dc5
  where byte4 h v = let q = fromIntegral (fromIntegral (jsRound (v * 1e6)) :: Int32) :: Word32
                    in foldl' (\g k -> (g `xor` ((q `shiftR` (8 * k)) .&. 255)) * 16777619) h [0 .. 3]

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

unitPos :: Double -> Double -> Double -> Float
unitPos v a b = d2f (clampv ((v - a) / (b - a)) (-0.01) 1.01)

gX, gY :: G -> Double -> Float
gX g v = gx g + unitPos v (gx0 g) (gx1 g) * gw g
gY g v = gy g + gh g - unitPos v (gy0 g) (gy1 g) * gh g

-- 枠・目もりの線・数字・軸の名前（単位つき）
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures
  [ Color (col panelC) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Pictures [ vLine g (colA 110 lineC) 1 v | v <- xt ]
  , Pictures [ hLine g (colA 110 lineC) 1 v | v <- yt ]
  , Color (col lineC) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , Pictures [ sayC (tick v) (gX g v) (gy g + gh g + 19) 14 (col dimC) | v <- xt ]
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

panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Pictures [Color (col panelC) (rectTL x y w h), Color (col lineC) (frameTL 1 x y w h)]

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
