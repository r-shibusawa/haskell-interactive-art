-- ============================================
-- 02 筋電図ができるまで ─ 表面筋電図は、働いているたくさんの運動単位の MUAP の列を「ただ足した」もの。
-- 単位が 1 個なら波の形が見える。数が増えると重なり合って、ざわざわした雑音のような波になる（でも元は決まった形の波の和）。
-- 単位どうしは別々の時刻に発火するので、大きさ（RMS）は「それぞれの RMS の 2 乗の和」の平方根に近い。山と谷は打ち消し合うこともある
-- 合成信号：標本化 1000 Hz、単位 mV、MUAP は山と谷 1 つずつの二相性（道具の muap）
-- ← → 足す単位の数　↑ ↓ 指令の強さ　N 種を変える　スペース 止める／動かす　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Control.Monad.ST (runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (find, foldl', sort)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Maybe (fromMaybe)
import Data.Int (Int32)
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

pool02, show02 :: Int
pool02 = 120                                  -- ★ 筋の中の単位の数
show02 = 6                                    -- 上に 1 本ずつ見せる単位の数

dur02 :: Double
dur02 = 8                                     -- ★ 記録の長さ [s]

counts02 :: [Int]
counts02 = [1, 2, 5, 10, 20, 40, 80, 120]     -- 足す単位の数

data World = World { wCi :: !Int, wDrive :: !Double, wSeed :: !Int, wT :: !Double, wPaused :: !Bool, wRec :: !Rec }

-- 筋電図：単位ごとの列、和 [mV]、発火した単位の数
data Emg = Emg { eWaves :: ![U.Vector Double], eSum :: !(U.Vector Double), eOn :: !Int }

-- 筋電図と、そこから計算した数：RMS、RMS² の和の平方根、とがり具合、スペクトル、いちばん高い点、値の分布
data Rec = Rec { rEmg :: !Emg, rIds :: ![Int], rRms, rPw, rKu :: !Double, rSp :: !Spec, rMdf, rPk :: !Double, rBins :: !(U.Vector Double) }

world0 :: World
world0 = World 5 0.7 2 1 False (rebuild02 5 0.7 2)

main :: IO ()
main = runSketch (sketch "100-02 EMG from motor units" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> (pure $! world0)
  , skStep  = \_ dt w -> pure (if wPaused w then w else w { wT = wT w + min 0.05 (realToFrac dt) * 0.5 })
  , skDraw  = draw
  , skEvent = event }

units02 :: V.Vector Unit
units02 = V.fromList (makePool pool02 21)

pickUnits02 :: Int -> [Int]                   -- 120 個から cnt 個を、大小かたよらないように決まった順で選ぶ（49 とびに回る）
pickUnits02 cnt = [ (60 + 49 * k) `mod` pool02 | k <- [0 .. cnt - 1] ]

makeEmg :: [Int] -> Double -> Int -> Int -> Emg   -- 選んだ単位 ids、指令 e、標本の数、種
makeEmg ids e nSamp seed = Emg waves (foldl' addV (U.replicate nSamp 0) waves) (length (filter (not . U.null . (trains V.!)) ids))
  where
    -- 選び方によらず、同じ単位は同じ発火になるように、いつも全部の単位の列を順に作る
    trains = V.fromList (withSeed seed (mapM (\u -> let r = rateOf u e in spikeTrain (const r) nSamp) (V.toList units02)))
    waves = forceList [ trainWave (units02 V.! i) (trains V.! i) nSamp | i <- ids ]

kurt02 :: U.Vector Double -> Double           -- とがり具合（正規分布なら 3）
kurt02 a = if s2 > 0 then s4 / (s2 * s2) else 0
  where
    n = i2d (U.length a)
    s2 = U.foldl' (\s v -> s + v * v) 0 a / n
    s4 = U.foldl' (\s v -> s + v * v * v * v) 0 a / n

sumRms :: [U.Vector Double] -> Double         -- 1 個ずつの RMS の、2 乗の和の平方根
sumRms ws = sqrt (foldl' (+) 0 [ rmsOf w * rmsOf w | w <- ws ])

rebuild02 :: Int -> Double -> Int -> Rec
rebuild02 ci e seed = Rec emg ids rms (sumRms (eWaves emg)) (kurt02 y) sp (medianFreq sp) (U.foldl' (\m v -> max m (abs v)) 0 y) bins
  where
    ids = pickUnits02 (at' counts02 ci 1)
    emg = makeEmg ids e (floorI (dur02 * fsMu)) seed
    y = eSum emg
    rms = rmsOf y
    sp = powerSpec y fsMu
    bins = U.accumulate (+) (U.replicate 41 0) (if rms > 0 then U.filter (\(b, _) -> b >= 0 && b <= 40) (U.map (\v -> (jsRound (20 + v / rms * 5), 1)) y) else U.empty)

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "How a surface EMG is made: adding up the waves of motor units"
      ("<- ->: units added = " ++ show c ++ "    Up/Down: command = " ++ fmtN (wDrive w * 100) 0 ++ " %    N: seed " ++ show (wSeed w) ++ "    Space: stop / go    S: save    (played at half speed)")
  , note ("MUAP train of each unit (" ++ show n ++ " of " ++ show c ++ " shown, same scale, +-0.4 mV)") ox 128 dimC
  , Pictures (map row [0 .. show02 - 1])
  , noteC 14 (if c > n then "+ " ++ show (c - n) ++ " more units, then add them all" else "add them") (ox + gW / 2) 446 yelC
  , plotAxes gS "time (s), one second" "the sum = surface EMG (mV)" [0, 0.2, 0.4, 0.6, 0.8, 1] [-top, 0, top]
  , drawStrip gS (eSum emg) fsMu (wT w) (col orgC) 1.6
  -- 右：値の分布とスペクトル
  , plotAxes g2 "value / RMS" "distribution (grey = normal)" [-4, -2, 0, 2, 4] []
  , Color (colA 150 orgC) (Pictures [ rectTL (gX g2 (i2d (b - 20) / 5) - 3) (gy g2 + gh g2 - h) 6 h | b <- [0 .. 40], let h = d2f (min 0.6 (rBins r U.! b / tot / 0.2) / 0.6) * gh g2 ])
  , fnCurve g2 (col dimC) 1.5 100 (\x -> exp (-x * x / 2) / sqrt (2 * pi))
  , note ("kurtosis " ++ fmtN (rKu r) 1 ++ " (normal = 3)") 930 392 inkC
  , plotAxes g3 "frequency (Hz)" "power spectrum" [0, 100, 200, 300, 400, 500] []
  , specCurve g3 (col grnC) (rSp r) (U.foldl' max 1e-30 (spP (rSp r)))
  , note ("median frequency " ++ fmtN (rMdf r) 0 ++ " Hz") 930 640 grnC
  , noteS 15 ("RMS " ++ fmtN (rRms r) 3 ++ " mV") 930 666 inkC
  , note ("sqrt(sum of each RMS^2) = " ++ fmtN (rPw r) 3 ++ " mV") 930 690 dimC
  , note ("active units " ++ show (eOn emg) ++ " / " ++ show c) 930 712 dimC
  , toyNote env, drawSelfTest env selfTest ]
  where
    r = wRec w
    emg = rEmg r
    c = at' counts02 (wCi w) 1
    n = min show02 c
    ox = 90
    gW = 760
    top = fromMaybe 8 (find (>= rPk r * 1.02) [0.2, 0.5, 1, 2, 4, 6])
    gS = graph ox 480 gW 190 0 1 (-top) top
    g2 = graph 930 150 300 180 (-4) 4 0 0.6
    g3 = graph 930 440 300 140 0 500 0 1.05
    tot = max 1 (U.sum (rBins r))
    row k =
      let g = graph ox (140 + i2f k * 48) gW 42 0 1 (-0.4) 0.4
          u = at' (rIds r) k 0
      in Pictures
        [ panelBox (gx g) (gy g) (gw g) (gh g)
        , if k >= n then Blank else Pictures
            [ drawStrip g (at' (eWaves emg) k U.empty) fsMu (wT w) (col skyC) 1.5
            , noteR 14 ("#" ++ show (u + 1)) (ox - 8) (gy g + 26) dimC
            , if rateOf (units02 V.! u) (wDrive w) == 0 then note "not recruited at this command" (ox + 10) (gy g + 17) dimC else Blank ] ]

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just KR -> new w { wCi = min (length counts02 - 1) (wCi w + 1) }
  Just KL -> new w { wCi = max 0 (wCi w - 1) }
  Just KU -> new w { wDrive = min 1 (roundTo 1 (wDrive w + 0.1)) }
  Just KD -> new w { wDrive = max 0.1 (roundTo 1 (wDrive w - 0.1)) }
  Just (KC 'n') -> new w { wSeed = wSeed w `mod` 9 + 1 }
  Just (KC ' ') -> pure w { wPaused = not (wPaused w) }
  Just (KC 's') -> saveSvg "emg_from_units" env (draw env w) >> pure w
  _ -> pure w
  where new v = pure $! v { wRec = rebuild02 (wCi v) (wDrive v) (wSeed v) }

-- ---------- やってみよう ----------
-- 1. ← で 1 個にして、→ で増やそう。何個くらいで「1 つずつの波」が見分けられなくなる？
-- 2. 単位を 4 倍（20 → 80 個）にすると、RMS は 4 倍になる？（右下の数字と平方根に注目）
-- 3. 筋電図の波が 0 の瞬間、筋は休んでいる？（山と谷の打ち消し合い）
-- 4. ★ 道具の makePool の wid を 2 倍にすると、スペクトルの山はどちらへ動く？（07 の疲労につながる）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("120 個の選び方に重なりがない", length (dedup (sort ids)) == pool02)
  , ("MUAP の列の和 = 筋電図（標本ごとに 1e-12 以内）", worst < 1e-12 && rmsOf (eSum r) > 0.1)
  , ("指令を強くすると RMS が大きくなる（5 段：" ++ joinWith " < " [ fmtN v 2 | v <- lv ] ++ " mV）", and (zipWith (\a b -> b > a * 1.05) lv (drop 1 lv)))
  , ("別々に発火するので、和の RMS ≒ RMS² の和の平方根（比 " ++ fmtN (rmsOf (eSum r) / pw) 3 ++ "、1 ± 0.12）", near (rmsOf (eSum r) / pw) 1 0.12)
  , ("ゆっくり発火する 1 個ならとがった分布（" ++ fmtN k1 0 ++ "）、120 個なら正規分布（3）に近い（" ++ fmtN k2 1 ++ "）", k1 > 6 && k2 < 5 && k2 > 2.3)
  , ("MUAP は山と谷が 1 つずつで、面積 0", abs (U.sum tb) < 1e-9 && hi > 0.9 * uAmp u && hi <= uAmp u + 1e-12)
  , ("中央周波数 " ++ fmtN md 0 ++ " Hz は表面筋電図の帯域（20〜500 Hz）の中", md > 40 && md < 200)
  , ("同じ種 → 同じ波、ちがう種 → ちがう波", hashOf 2 == valHash (eSum (makeEmg ids 0.7 1000 2)) && hashOf 3 /= hashOf 2) ]
  where
    ids = pickUnits02 pool02
    n = 4000
    r = makeEmg ids 0.7 n 2
    dedup (a : b : xs) = if a == b then dedup (b : xs) else a : dedup (b : xs)
    dedup xs = xs
    worst = foldl' max 0 [ abs (foldl' (+) 0 [ v U.! i | v <- eWaves r ] - eSum r U.! i) | i <- [0, 7 .. n - 1] ]
    lv = [ rmsOf (eSum (makeEmg ids e n 2)) | e <- [0.1, 0.3, 0.5, 0.7, 0.9] ]
    pw = sumRms (eWaves r)
    k1 = kurt02 (eSum (makeEmg (pickUnits02 1) 0.15 (2 * n) 2))   -- 指令 15 %：ゆっくり発火する 1 個
    k2 = kurt02 (eSum r)
    u = units02 V.! 60
    tb = muapTable u
    hi = U.maximum tb
    md = medianFreq (powerSpec (eSum r) fsMu)
    hashOf s = valHash (eSum (makeEmg ids 0.7 1000 s))

-- ==================================================
-- ここから下は「筋肉と運動の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（体育館と黒板：深い緑がかった石板の地、チョークの白、あたたかいオレンジ = 筋・力、空色 = 電気・はかった値）
type RGB = (Float, Float, Float)

bgC, inkC, orgC, skyC, grnC, redC, yelC, vioC, dimC, panelC, lineC, faintC :: RGB
bgC = (20, 34, 32)                            -- 背景（黒板）
inkC = (240, 240, 230)                        -- 文字（チョークの白）
orgC = (255, 164, 84)
skyC = (122, 204, 246)
grnC = (150, 226, 150)
redC = (255, 116, 104)
yelC = (250, 222, 120)
vioC = (200, 176, 250)
dimC = (156, 176, 168)
panelC = (27, 45, 42)
lineC = (72, 98, 92)
faintC = (42, 64, 60)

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

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

-- リストの要素を全部、今すぐ計算する
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs

-- 数を書く（小数 d 桁。"-0.00" は "0.00" に。負の印 "−" は、画面では "-" になる）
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

joinWith :: String -> [String] -> String      -- 間に s をはさんでつなぐ
joinWith s xs = drop (length s) (concatMap (s ++) xs)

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

-- ---- 運動単位の道具（模型）：番号 i = 0（小さい）〜 n − 1（大きい）。指令の強さ e は 0〜1
-- 参加するしきい値、単収縮の大きさ、MUAP の大きさは、番号とともに指数関数で大きくなる。大きい単位ほど数が少ない、を表す決まった形
fsMu, thrLo, thrHi, rateMin, rateMax, rateGain, isiCv :: Double
fsMu = 1000                                   -- 標本化周波数 [Hz]
thrLo = 0.02                                  -- ★ いちばん小さい単位が参加する指令の強さ
thrHi = 0.60                                  -- ★ いちばん大きい単位が参加する指令の強さ
rateMin = 8                                   -- ★ 参加した直後の発火 [回/s]
rateMax = 35                                  -- ★ 発火の上限 [回/s]
rateGain = 45                                 -- ★ 指令 1 あたりの発火の増え方
isiCv = 0.15                                  -- ★ 発火の間隔のばらつき（標準偏差 ÷ 平均）

-- 運動単位：参加する指令、単収縮の山の力 [mN]、山までの時間 [s]、MUAP の高さ [mV]、幅 [s]、山が先（1）か谷が先（−1）か
data Unit = Unit { uThr, uTw, uTc, uAmp, uWid, uSgn :: !Double }

makePool :: Int -> Int -> [Unit]              -- n 個の運動単位の表（種 seed）
makePool n seed = forceList (withSeed seed (mapM one [0 .. n - 1]))
  where
    one i = do
      let q = if n > 1 then i2d i / i2d (n - 1) else 0
      a <- rnd                                -- 電極までの距離のちがいで ± 20 %
      w <- rnd
      s <- rnd
      pure $! Unit { uThr = thrLo * (thrHi / thrLo) ** q, uTw = 5 * 40 ** q, uTc = 0.090 * (1 / 3) ** q
                   , uAmp = 0.03 * 12 ** q * (0.8 + 0.4 * a), uWid = 0.0016 + 0.0010 * w, uSgn = if s < 0.5 then 1 else -1 }

rateOf :: Unit -> Double -> Double            -- 指令 e での発火 [回/s]
rateOf u e = if e < uThr u then 0 else min rateMax (rateMin + rateGain * (e - uThr u))

muap :: Unit -> Double -> Double              -- MUAP の形 [mV]：山と谷が 1 つずつの二相性の波（ガウス関数の微分）。面積は 0
muap u t = let z = t / uWid u in negate (uSgn u) * uAmp u * z * exp (0.5 - 0.5 * z * z)

muapTable :: Unit -> U.Vector Double          -- 1 ms ごとの表。まん中が t = 0
muapTable u = U.generate (2 * m + 1) (\k -> muap u (i2d (k - m) / fsMu))
  where m = ceilI (5 * uWid u * fsMu)

-- 発火した標本の番号の列。「発火の速さ」を足していき、1（± ばらつき）に届いたら発火。rate i = i 番目の標本での発火の速さ [回/s]
spikeTrain :: (Int -> Double) -> Int -> R (U.Vector Int)
spikeTrain rate nSamp = R (\s0 -> go 0 (uniAt s0 0) 1 (s0 + rngStep) [])
  where
    go :: Int -> Double -> Double -> Word32 -> [Int] -> (U.Vector Int, Word32)
    go !i !ph !nxt !s out
      | i >= nSamp = (U.fromList (reverse out), s)
      | ph' >= nxt = go (i + 1) (ph' - nxt) (nextIsi s) (s + 2 * rngStep) (i : out)
      | otherwise = go (i + 1) ph' nxt s out
      where ph' = ph + rate i / fsMu
{-# INLINE spikeTrain #-}

nextIsi :: Word32 -> Double                   -- 次の発火までにためる量（1 ± ばらつき。± 3σ まで。正規乱数を 1 つ使う）
nextIsi s = 1 + isiCv * clampv (gaussAt s 0) (-3) 3

trainWave :: Unit -> U.Vector Int -> Int -> U.Vector Double   -- 1 つの単位の MUAP の列 [mV]
trainWave u spikes nSamp = U.create $ do
  y <- M.replicate nSamp 0
  let tb = muapTable u
      m = (U.length tb - 1) `div` 2
  U.forM_ spikes $ \s -> U.iforM_ tb $ \k v -> let i = s + k - m in when (i >= 0 && i < nSamp) (M.unsafeModify y (+ v) i)
  pure y

addV :: U.Vector Double -> U.Vector Double -> U.Vector Double
addV = U.zipWith (+)

rmsOf :: U.Vector Double -> Double
rmsOf a = if U.null a then 0 else sqrt (U.foldl' (\s v -> s + v * v) 0 a / i2d (U.length a))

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
        let half = len `shiftR` 1
            ang = (-2 * pi) / i2d len
            wr = U.generate half (\k -> cos (ang * i2d k))
            wi = U.generate half (\k -> sin (ang * i2d k))
        forM_ [0, len .. n - 1] $ \i -> fly half wr wi i 0
        stage (len * 2)
      fly !half !wr !wi !i !k = when (k < half) $ do
        let a = i + k
            b = a + half
            cr = U.unsafeIndex wr k
            ci = U.unsafeIndex wi k
        ar <- M.unsafeRead re a
        ai <- M.unsafeRead im a
        br <- M.unsafeRead re b
        bi <- M.unsafeRead im b
        let xr = br * cr - bi * ci
            xi = br * ci + bi * cr
        M.unsafeWrite re b (ar - xr)
        M.unsafeWrite im b (ai - xi)
        M.unsafeWrite re a (ar + xr)
        M.unsafeWrite im a (ai + xi)
        fly half wr wi i (k + 1)
  reorder 1 0
  stage 2
  (,) <$> U.unsafeFreeze re <*> U.unsafeFreeze im

-- ---- パワースペクトル（ハン窓、256 点、半分ずつ重ねて平均）と、中央周波数（パワーを左右半分ずつに分ける周波数）
data Spec = Spec { spP :: !(U.Vector Double), spDf :: !Double }   -- パワーと、周波数のきざみ [Hz]

powerSpec :: U.Vector Double -> Double -> Spec
powerSpec x fs = Spec (U.map (/ i2d (max 1 (length starts))) (foldl' addV (U.replicate (nw `div` 2 + 1) 0) (map one starts))) (fs / i2d nw)
  where
    nw = 256
    starts = [0, nw `div` 2 .. U.length x - nw]
    win = U.generate nw (\i -> 0.5 - 0.5 * cos (2 * pi * i2d i / i2d nw))
    one i0 = let (re, im) = fft (U.zipWith (*) win (U.slice i0 nw x)) (U.replicate nw 0)
             in U.generate (nw `div` 2 + 1) (\k -> re U.! k * re U.! k + im U.! k * im U.! k)

medianFreq :: Spec -> Double
medianFreq (Spec p df) = go 0 0
  where
    tot = U.sum p
    go k c | not (tot > 0) || k >= U.length p = 0
           | c + p U.! k >= tot / 2 = (i2d k - 0.5 + (tot / 2 - c) / p U.! k) * df
           | otherwise = go (k + 1) (c + p U.! k)

specCurve :: G -> Color -> Spec -> Double -> Picture   -- スペクトルの折れ線（pm = 1 にする大きさ）
specCurve g c (Spec p df) pm = curveXY g c 2 [ (i2d k * df, v / pm) | (k, v) <- zip [0 ..] (U.toList p) ]

-- ---- 数の列を 1e-6 に丸めて作る整数のハッシュ（FNV-1a 32 ビット。同じ種 → 同じ値、を確かめる）
valHash :: U.Vector Double -> Word32
valHash = U.foldl' byte4 0x811c9dc5
  where byte4 h v = let q = fromIntegral (fromIntegral (jsRound (v * 1e6)) :: Int32) :: Word32
                    in foldl' (\g k -> (g `xor` ((q `shiftR` (8 * k)) .&. 255)) * 16777619) h [0 .. 3]

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

graph :: Float -> Float -> Float -> Float -> Double -> Double -> Double -> Double -> G
graph x y w h x0 x1 y0 y1 = G x y w h x0 x1 y0 y1

unitPos :: Double -> Double -> Double -> Float
unitPos v a b = d2f (clampv ((v - a) / (b - a)) 0 1)   -- 枠からはみ出さない

gX, gY :: G -> Double -> Float
gX g v = gx g + unitPos v (gx0 g) (gx1 g) * gw g
gY g v = gy g + gh g - unitPos v (gy0 g) (gy1 g) * gh g

-- 枠・目もりの線・数字・軸の名前（単位つき）
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures [plotPanel g xt yt, plotNames g xl yl xt yt]

plotPanel :: G -> [Double] -> [Double] -> Picture
plotPanel g xt yt = Pictures
  [ Color (col panelC) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Pictures [ vLine g (col faintC) 1 v | v <- xt ]
  , Pictures [ hLine g (col faintC) 1 v | v <- yt ]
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
               | w <= 2.3 = [(-0.5, -0.5), (0.5, -0.5), (0.5, 0.5), (-0.5, 0.5)]
               | otherwise = [(0, 0), (-0.8, -0.8), (0.8, -0.8), (0.8, 0.8), (-0.8, 0.8)]

-- (横の値, たての値) の列を折れ線に。横が枠の外の点は描かない
curveXY :: G -> Color -> Float -> [(Double, Double)] -> Picture
curveXY g c sw ps = Color c (polyline sw [ (gX g x, gY g y) | (x, y) <- ps, isFin y, x >= gx0 g, x <= gx1 g ])

-- 関数 fn(x) を n 点で描く（NaN のところは描かない）
fnCurve :: G -> Color -> Float -> Int -> (Double -> Double) -> Picture
fnCurve g c sw n fn = curveXY g c sw [ (x, fn x) | i <- [0 .. n], let x = gx0 g + (gx1 g - gx0 g) * i2d i / i2d n ]

-- 流れる波形：記録 arr（fs Hz、くり返し）の、時刻 tNow までの (gx1 − gx0) 秒を描く
drawStrip :: G -> U.Vector Double -> Double -> Double -> Color -> Float -> Picture
drawStrip g arr fs tNow c sw = Color c (polyline sw [ (gx g + d2f (i2d (i - i0) / (sp * fs)) * gw g, gY g (U.unsafeIndex arr (i `mod` n))) | n > 0, i <- [i0, i0 + every .. i1] ])
  where
    sp = gx1 g - gx0 g
    n = U.length arr
    every = max 1 (floorI (sp * fs / (realToFrac (gw g) * 1.5)))
    i1 = floorI (tNow * fs)
    i0 = i1 - floorI (sp * fs)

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

noteC, noteR :: Float -> String -> Float -> Float -> RGB -> Picture   -- 中央揃え・右揃えの文字（大きさ sz）
noteC sz s x y c = sayC s x y sz (col c)
noteR sz s x y c = sayR s x y sz (col c)

toyNote :: Env -> Picture                     -- 左下の 1 行
toyNote env = note "a model for learning - not for diagnosis or health decisions" 30 (envH env - 14) dimC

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
drawSelfTest env rs = say (selfTestLine rs) (envW env - 210) (envH env - 14) 14 (col (if all snd rs then grnC else redC))
