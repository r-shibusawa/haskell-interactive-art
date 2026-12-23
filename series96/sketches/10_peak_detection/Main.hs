-- ============================================
-- 10 ピークを数える ─ 心電図（模型、fs = 500 Hz、30 秒）の R 波を、「しきい値をこえたら 1 拍」と数える。
-- 数えた直後の少しの間は次を探さない（不応期）ことで、同じ拍の 2 度数えや T 波の数えすぎを防ぐ。本当の拍の時刻（模型なので分かっている）と
-- ± 50 ms で照らし合わせ、当たり TP・数えすぎ FP・見逃し FN から、感度 = TP / (TP + FN) と陽性的中率 = TP / (TP + FP) を計算する。
-- 本物の検出器（パン–トンプキンス法 1985 など）は、バンドパス・微分・二乗・移動平均の前処理のあと、しきい値を自動で動かしている
-- ↑↓ しきい値　← → 不応期　1 / 2 / 3 記録をえらぶ　F 前処理（5〜15 Hz のバンドパス）　N 新しい記録　スペース 止める／動かす　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.Fixed (mod')
import Data.List (foldl')
import qualified Data.Vector.Unboxed as U
import Data.Int (Int32)
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

fs10, dur10, tol10 :: Double
fs10 = 500                                    -- ★ サンプリング周波数（Hz）
dur10 = 30                                    -- ★ 長さ（秒）
tol10 = 0.05                                  -- ★ 「当たり」とみなす時刻の差（秒）

kind10 :: [String]
kind10 = ["clean", "baseline wander + muscle noise (model)", "tall T waves + motion spikes (model)"]

data World = World
  { wTh, wRefr :: !Double, wKind, wSeed :: !Int, wPre, wRun :: !Bool, wT :: !Double
  , wRaw, wX :: !(U.Vector Double), wBeats, wDet :: [Double], wM :: Match, wCurve :: [(Double, Double, Double)] }   -- 曲線 = (しきい値, 感度, 陽性的中率)

data Match = Match { mTp, mFp, mFn :: !Int, mOk, mUsed :: [Bool] }   -- 検出ごとの当たり、本当の拍ごとの見つかったか

world0 :: World
world0 = fresh10 (World 0.6 0.2 1 10 False True 0 U.empty U.empty [] [] (Match 0 0 0 [] []) [])

main :: IO ()
main = runSketch (sketch "96-10 Counting peaks" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure world0
  , skStep  = \_ dt w -> pure (if wRun w then w { wT = (wT w + realToFrac dt) `mod'` (dur10 - 8) } else w)
  , skDraw  = draw
  , skEvent = event }

-- 記録を作る。本当の R 波の時刻も返す
record10 :: Int -> Int -> (U.Vector Double, [Double])
record10 kind seed = (addSpikes (addT (addNoise (ecgWave n fs10 beats))), beats)
  where
    n = floorI (fs10 * dur10)
    beats = beatTimes dur10 72 0.05 seed
    addNoise x = if kind < 1 then x else U.izipWith (\i v e -> v + 0.15 * sin ((2 * pi * 0.3 * i2d i) / fs10) + 0.04 * e) x (emgNoise n fs10 (seed + 50))
    bumpsAt x a s spans = U.accum (+) x [ (i, a * exp (-0.5 * u * u)) | (c, t0, t1) <- spans, i <- [max 0 (jsRound (t0 * fs10)) .. min n (jsRound (t1 * fs10)) - 1], let u = (i2d i / fs10 - c) / s ]
    addT x = if kind < 2 then x else bumpsAt x 0.45 0.045 [ (tb + 0.25, tb + 0.05, tb + 0.45) | tb <- beats ]           -- T 波を 0.75 mV に
    addSpikes x = if kind < 2 then x else bumpsAt x 0.9 0.01 [ (tc, tc - 0.05, tc + 0.05) | u <- withSeed (seed + 99) (timesR 5 rnd), let tc = 2 + u * (dur10 - 4) ]   -- スパイク 5 個

prefilter10 :: U.Vector Double -> U.Vector Double   -- 5〜15 Hz だけ通す（R 波のあたり）
prefilter10 = bqWarm (bqMake LP fs10 15 (sqrt 0.5)) . bqWarm (bqMake HP fs10 5 (sqrt 0.5))

-- しきい値 th を下から上にこえたら、その先 60 ms の中のいちばん高い点を 1 拍とする。そこから refr 秒は探さない
detectBeats :: Double -> Double -> U.Vector Double -> [Double]
detectBeats th refr x = go 1 (-1e9)
  where
    n = U.length x
    hold = jsRound (0.06 * fs10)
    go !i !lastB
      | i >= n = []
      | U.unsafeIndex x i >= th && U.unsafeIndex x (i - 1) < th && i2d i - lastB >= refr * fs10 =
          let b = i + argMaxV (U.slice i (min hold (n - i)) x) in i2d b / fs10 : go (i + 1) (i2d b)
      | otherwise = go (i + 1) lastB

-- 検出と本当の拍を 1 対 1 で組にする（差が tol 以内でいちばん近いもの）
matchBeats :: [Double] -> [Double] -> Match
matchBeats det truth = Match tp (length det - tp) (length truth - tp) (reverse oks) [ k `elem` used | (k, _) <- zip [0 ..] truth ]
  where
    (used, oks) = foldl' one ([], []) det
    tp = length used
    one (us, ok) d = case foldl' (closer us d) Nothing (zip [0 :: Int ..] truth) of
      Just (k, _) -> (k : us, True : ok)
      Nothing -> (us, False : ok)
    closer us d best (k, t) = let e = abs (d - t) in if e <= maybe tol10 snd best && k `notElem` us then Just (k, e) else best

sensOf, ppvOf :: Match -> Double              -- 感度：本当の拍のうち見つけた割合。陽性的中率：数えたもののうち本当の拍だった割合
sensOf m = i2d (mTp m) / i2d (mTp m + mFn m)
ppvOf m = i2d (mTp m) / i2d (mTp m + mFp m)

fresh10 :: World -> World                     -- 新しい記録
fresh10 w = let (x, beats) = record10 (wKind w) (wSeed w) in rebuild10 w { wRaw = x, wBeats = beats }

rebuild10 :: World -> World
rebuild10 w = w { wX = x, wDet = det, wM = matchBeats det (wBeats w), wCurve = forceList [ se `seq` pp `seq` (th, se, pp) | k <- [2 .. 30 :: Int], let th = i2d k * 0.05, let m = matchBeats (detectBeats th (wRefr w) x) (wBeats w), let se = sensOf m, let pp = ppvOf m ] }
  where x = if wPre w then prefilter10 (wRaw w) else wRaw w
        det = detectBeats (wTh w) (wRefr w) x

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Counting peaks: threshold and refractory time change what is missed and overcounted"
      ("Up/Down: threshold = " ++ fmtN (wTh w) 2 ++ " mV    <- ->: refractory = " ++ show (jsRound (wRefr w * 1000)) ++ " ms    1 / 2 / 3: record    F: prefilter = " ++ (if wPre w then "5-15 Hz" else "off")
        ++ "    N: new record    Space: stop / go    S: save    fs = " ++ showNum fs10 ++ " Hz")
  , plotAxes gA "time (s)" ("record " ++ show (wKind w + 1) ++ ": " ++ at' kind10 (wKind w) "" ++ (if wPre w then "  -> after the prefilter" else "") ++ " (mV)") (takeWhile (< t0 + 8) [ i2d (ceilI t0) + k | k <- [0 ..] ]) [-0.5, 0, 0.5, 1, 1.5]
  , drawTrace gA (wX w) greenC 1.4 i0 (floorI (8 * fs10)) fs10 t0
  , hLine gA (col amberC) 1.5 (wTh w)
  , note "threshold" (gx gA + 6) (gY gA (wTh w) - 5) amberC
  , Pictures [ detected x (gX gA (min (t0 + 8) (d + wRefr w))) ok | (d, ok) <- zip (wDet w) (mOk m), seen d, let x = gX gA d ]
  , Pictures [ note "FP" (x - 9) (gy gA + 34) roseC | x <- spaced (-100) [ gX gA d | (d, False) <- zip (wDet w) (mOk m), seen d ] ]
  , Pictures [ Pictures [Color (col amberC) (ringAt x (gy gA + 12) 13 2), note "FN" (x - 9) (gy gA + 36) amberC] | (t, False) <- zip (wBeats w) (mUsed m), seen t, let x = gX gA t ]
  -- 30 秒ぜんたいの帯
  , panelBox bx by bw bh
  , note "all 30 s: green = hit (TP), red = overcount (FP), amber ring = missed (FN), white frame = the 8 s above" bx (by - 8) inkC
  , Color (col inkC) (frameTL 1 (barX t0) by (bw * 8 / d2f dur10) bh)
  , Pictures [ Color (col (if ok then greenC else roseC)) (lineW 2 (barX d, by + 5) (barX d, by + bh - 5)) | (d, ok) <- zip (wDet w) (mOk m) ]
  , Pictures [ Color (col amberC) (ringAt (barX t) (by + bh / 2) 10 2) | (t, False) <- zip (wBeats w) (mUsed m) ]
  -- 左下：しきい値を動かしたときの感度と陽性的中率
  , plotAxes gS "threshold (mV)" "sensitivity and PPV against the threshold" [0.2, 0.4 .. 1.41] [0, 0.5, 1]
  , curveXY gS cyanC 2 [ (th, se) | (th, se, _) <- wCurve w ]
  , curveXY gS roseC 2 [ (th, pp) | (th, _, pp) <- wCurve w ]
  , vLine gS (col amberC) 1 (wTh w)
  , legend (gx gS + 370) (gy gS + gh gS - 44) [(cyanC, "sensitivity"), (roseC, "PPV")]
  -- 右下：数字
  , noteS 15 ("true beats " ++ show (length (wBeats w)) ++ "    counted " ++ show (length (wDet w))) tx ty inkC
  , noteS 15 ("hits TP = " ++ show (mTp m) ++ "   overcount FP = " ++ show (mFp m) ++ "   missed FN = " ++ show (mFn m)) tx (ty + 28) (if mFp m + mFn m == 0 then greenC else amberC)
  , note ("sensitivity = TP / (TP + FN) = " ++ show (mTp m) ++ " / " ++ show (mTp m + mFn m) ++ " = " ++ pct (sensOf m)) tx (ty + 58) cyanC
  , note ("PPV = TP / (TP + FP) = " ++ show (mTp m) ++ " / " ++ show (mTp m + mFp m) ++ " = " ++ pct (ppvOf m)) tx (ty + 82) roseC
  , note ("counted rate " ++ rateOf (wDet w) ++ " beats/min (true for this model " ++ rateOf (wBeats w) ++ ")") tx (ty + 112) inkC
  , notes tx (ty + 142) 20 dimC
      [ "low threshold -> noise and T waves count (FP)"
      , "high threshold -> small R waves are missed (FN)"
      , "short refractory -> T waves of the same beat count"
      , "too long -> the next beat is missed as well" ]
  , note "Refractory time (band at the bottom) = no search just after a beat. We know the truth" 70 746 dimC
  , note "because the record is synthetic. A model for learning, not for diagnosis." 70 766 dimC
  , drawSelfTest env selfTest ]
  where
    m = wM w
    i0 = floorI (wT w * fs10)
    t0 = i2d i0 / fs10
    seen t = t >= t0 && t <= t0 + 8
    gA = graph 70 135 1150 210 t0 (t0 + 8) (-0.6) 1.7
    -- 検出：▼（当たり = 緑、数えすぎ = 赤）と不応期の帯
    detected x x2 ok = let c = if ok then greenC else roseC in Pictures
      [ Color (colA 36 c) (rectTL x (gy gA + gh gA - 12) (max 0 (x2 - x)) 12), Color (col c) (Polygon [(x - 6, gy gA + 6), (x + 6, gy gA + 6), (x, gy gA + 17)]) ]
    -- 「FP」の文字は、重ならないように 24 ピクセル以上はなれたものだけに付ける
    spaced lastX xs = case xs of
      [] -> []
      x : rest | x - lastX >= 24 -> x : spaced x rest
               | otherwise -> spaced lastX rest
    (bx, by, bw, bh) = (70, 412, 1150, 34)
    barX t = bx + bw * d2f (t / dur10)
    gS = graph 70 520 520 165 0.1 1.5 0 1.05
    tx = 660
    ty = 520
    pct v = if isFin v then fmtN (100 * v) 1 ++ " %" else "- (counted 0)"
    rateOf ts = if length ts >= 2 then fmtN (60 * i2d (length ts - 1) / (lastOr 0 ts - headOr 0 ts)) 1 else "?"

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just KU -> new w { wTh = min 1.5 (roundTo 2 (wTh w + 0.05)) }
  Just KD -> new w { wTh = max 0.1 (roundTo 2 (wTh w - 0.05)) }
  Just KR -> new w { wRefr = min 1 (roundTo 2 (wRefr w + 0.05)) }
  Just KL -> new w { wRefr = max 0 (roundTo 2 (wRefr w - 0.05)) }
  Just (KC c) | c >= '1' && c <= '3' -> pure (fresh10 w { wKind = fromEnum c - fromEnum '1' })
  Just (KC 'f') -> new w { wPre = not (wPre w) }
  Just (KC 'n') -> pure (fresh10 w { wSeed = wSeed w + 1 })
  Just (KC ' ') -> pure w { wRun = not (wRun w) }
  Just (KC 's') -> saveSvg "peak_detection" env (draw env w) >> pure w
  _ -> pure w
  where new = pure . rebuild10

-- ---------- やってみよう ----------
-- 1. 記録 1（きれい）で、しきい値を 0.2 mV、不応期を 100 ms にしよう。何を数えすぎた？ 不応期を 350 ms にすると？
-- 2. 記録 2 で、感度も陽性的中率も 100 % になるしきい値の範囲をさがそう。記録 3 ではどう？
-- 3. 不応期を 1000 ms にすると何が起きる？ 拍の間かく（約 830 ms）とくらべて説明しよう
-- 4. F で前処理を入れると、基線のゆれと T 波が小さくなる。しきい値はいくつにすればよい？ 体の動きのスパイクは消える？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("きれいな記録（しきい値 0.5 mV、不応期 200 ms）：数えた拍 = 作った拍 = " ++ show nb ++ "、FP = FN = 0", nb >= 30 && length d0 == nb && mTp m0 == nb && mFp m0 == 0 && mFn m0 == 0)
  , ("そのとき、見つけた時刻は本当の R 波の時刻から 1 サンプル（2 ms）以内、感度も陽性的中率も 1", and (zipWith (\d t -> abs (d - t) <= 1 / fs10 + 1e-9) d0 b0s) && sensOf m0 == 1 && ppvOf m0 == 1)
  , ("数え方のつじつま：TP + FN = 本当の拍、TP + FP = 数えた拍、感度と陽性的中率は式どおり（記録 3）", mTp m2 + mFn m2 == length b2s && mTp m2 + mFp m2 == length d2 && mFp m2 > 0 && near (sensOf m2) (i2d (mTp m2) / i2d (length b2s)) 1e-12 && near (ppvOf m2) (i2d (mTp m2) / i2d (length d2)) 1e-12)
  , ("しきい値が低すぎる（0.2 mV、不応期 100 ms）と T 波を数えて FP = " ++ show (mFp mLo) ++ "。不応期を 350 ms にすると FP = 0", mFp mLo >= nb - 1 && ppvOf mLo < 0.6 && mFn mLo == 0 && mFp mLo2 == 0 && mFn mLo2 == 0)
  , ("しきい値が高すぎる（1.3 mV）と全部見逃す：FN = 本当の拍の数、感度 0、陽性的中率は計算できない", mFn mHi == nb && sensOf mHi == 0 && isNaN (ppvOf mHi))
  , ("不応期が拍の間かくより長い（1000 ms）と、1 つおきに見逃す（FN = " ++ show (mFn mLong) ++ "、FP = 0）", mFn mLong >= 10 && mFp mLong == 0)
  , ("記録 2（しきい値 0.3 mV）：そのままでは数えすぎ（FP = " ++ show (mFp mRaw) ++ "）、5〜15 Hz の前処理のあとは FP = FN = 0", mFp mRaw > 5 && mFp mPre == 0 && mFn mPre == 0)
  , ("同じ種なら同じ記録（1e-6 に丸めたハッシュが一致）、ちがう種ならちがう記録", intHash [x2] == intHash [fst (record10 2 10)] && intHash [x2] /= intHash [fst (record10 2 11)]) ]
  where
    (x0, b0s) = record10 0 10
    (x1, b1s) = record10 1 10
    (x2, b2s) = record10 2 10
    nb = length b0s
    d0 = detectBeats 0.5 0.2 x0
    m0 = matchBeats d0 b0s
    d2 = detectBeats 0.6 0.2 x2
    m2 = matchBeats d2 b2s
    clean th refr = matchBeats (detectBeats th refr x0) b0s
    mLo = clean 0.2 0.1
    mLo2 = clean 0.2 0.35
    mHi = clean 1.3 0.2
    mLong = clean 0.5 1.0
    mRaw = matchBeats (detectBeats 0.3 0.2 x1) b1s
    mPre = matchBeats (detectBeats 0.3 0.2 (prefilter10 x1)) b1s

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

-- ---- 2 次の IIR フィルタ（バイカッド）。係数は RBJ の式。y[n] = b0·x[n] + b1·x[n−1] + b2·x[n−2] − a1·y[n−1] − a2·y[n−2]
data BQ = BQ { b0, b1, b2, a1, a2 :: !Double }
data Kind = LP | HP | BP | Notch              -- ローパス、ハイパス、バンドパス（山の高さ 1）、ノッチ

bqMake :: Kind -> Double -> Double -> Double -> BQ
bqMake kind fs f0 q = BQ (n0 / d0) (n1 / d0) (n2 / d0) ((-2 * cw) / d0) ((1 - al) / d0)
  where
    w = (2 * pi * f0) / fs
    cw = cos w
    al = sin w / (2 * q)
    d0 = 1 + al
    (n0, n1, n2) = case kind of
      LP -> ((1 - cw) / 2, 1 - cw, (1 - cw) / 2)
      HP -> ((1 + cw) / 2, negate (1 + cw), (1 + cw) / 2)
      BP -> (al, 0, negate al)
      Notch -> (1, -2 * cw, 1)

data Delay = Delay !Int !Double !Double       -- 次の番号と、2 つの記憶

-- 1 サンプルずつ計算（転置直接形 II）。bqRun は 0 から、bqWarm は x[0] がずっと続いていたものとして始める
bqRun, bqWarm :: BQ -> U.Vector Double -> U.Vector Double
bqRun c = bqFrom c 0 0
bqWarm c x = bqFrom c z1 z2 x
  where
    x0 = ix x 0
    y0 = (b0 c + b1 c + b2 c) / (1 + a1 c + a2 c) * x0
    z1 = y0 - b0 c * x0
    z2 = z1 - b1 c * x0 + a1 c * y0

bqFrom :: BQ -> Double -> Double -> U.Vector Double -> U.Vector Double
bqFrom (BQ c0 c1 c2 d1 d2) s1 s2 x = U.unfoldrExactN (U.length x) step (Delay 0 s1 s2)
  where step (Delay i z1 z2) = let v = U.unsafeIndex x i
                                   o = c0 * v + z1
                               in (o, Delay (i + 1) (c1 * v - d1 * o + z2) (c2 * v - d2 * o))

-- ---- 大きさをはかる道具
rmsOf :: U.Vector Double -> Double
rmsOf a = if U.null a then 0 else sqrt (U.foldl' (\s v -> s + v * v) 0 a / i2d (U.length a))

unitRms :: U.Vector Double -> U.Vector Double      -- RMS = 1 にそろえる
unitRms a = let r = rmsOf a in if r > 0 then U.map (/ r) a else a

-- ---- ほかの合成信号（模型）。どれも RMS = 1 にそろえて返すので、使う側で大きさ（mV・µV）を掛ける
emgNoise :: Int -> Double -> Int -> U.Vector Double   -- 筋電図らしい雑音：白色雑音を 20 Hz〜（fs の 0.45 倍か 450 Hz）の帯だけ通す
emgNoise n fs seed = unitRms (bqRun (bqMake LP fs (min 450 (0.45 * fs)) 0.707) (bqRun (bqMake HP fs 20 0.707) (whiteNoise n seed)))

-- ---- 値を 1e-6 に丸めた整数の列のハッシュ（FNV-1a 32 ビット）。同じ中身なら同じ数
intHash :: [U.Vector Double] -> Word32
intHash = foldl' (U.foldl' byte4) 0x811c9dc5
  where byte4 h v = let q = fromIntegral (fromIntegral (jsRound (v * 1e6)) :: Int32) :: Word32
                    in foldl' (\g k -> (g `xor` ((q `shiftR` (8 * k)) .&. 255)) * 16777619) h [0 .. 3]

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1、横・たてを対数にするか
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double, glx, gly :: !Bool }

graph :: Float -> Float -> Float -> Float -> Double -> Double -> Double -> Double -> G
graph x y w h x0 x1 y0 y1 = G x y w h x0 x1 y0 y1 False False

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

ringAt :: Float -> Float -> Float -> Float -> Picture   -- 直径 d、太さ wt の輪
ringAt x y d wt = Translate x y (ring (max 0 d / 2) wt)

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
drawSelfTest env rs = say (selfTestLine rs) (envW env - 210) (envH env - 14) 14 (col (if all snd rs then greenC else roseC))
