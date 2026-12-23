-- ============================================
-- 13 特徴量と判別 ─ 波形そのものではなく、波形から取り出した数（特徴量）で 2 種類を見分ける。
-- 筋電図の模型を 2 種類（A：疲れていない筋、B：疲れた筋。疲れると振幅が少し増え、低い周波数へ寄る という傾向の模型）100 本ずつ合成し、
-- RMS・平均周波数・ゼロ交差数を計算して散布図に置く。フィッシャーの線形判別で 1 本の軸に射影し、しきい値を動かすと
-- 「B を B と言えた割合（感度）」と「A を B とまちがえた割合」が動く。しきい値を全部ためした曲線が ROC 曲線、その下の面積が AUC
-- ← → しきい値　X / Y 軸の特徴量を変える　クリック その 1 本の波形を見る　↑↓ 2 種類の差　N 乱数の種　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Control.Monad.ST (runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl', sortBy)
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Int (Int32)
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

fs13 :: Double
fs13 = 1000                                   -- ★ サンプリング周波数（Hz）

len13, nPer13 :: Int
len13 = 256                                   -- ★ 1 本の長さ（点）
nPer13 = 100                                  -- ★ 1 種類あたりの本数

feat13 :: [String]
feat13 = ["RMS (mV)", "mean frequency (Hz)", "zero crossings (per s)"]

-- 1 本の記録：種類（0 = A、1 = B）、波形、特徴量、判別の点数
data Seg = Seg { sCls :: !Int, sX :: !(U.Vector Double), sF :: [Double], sScore :: !Double }

-- フィッシャーの判別の軸：平均、標準偏差、向き
data Lda = Lda { lMu, lMv, lSu, lSv, lWa, lWb :: !Double }

data World = World { wFx, wFy :: !Int, wSep :: !Double, wSeed :: !Int, wData :: [Seg], wLda :: !Lda, wRoc :: Roc, wThr :: !Double, wPick :: !Int }

world0 :: World
world0 = newData13 (World 0 1 1 1 [] (Lda 0 0 1 1 1 0) (Roc [] 0) 0 0)

main :: IO ()
main = runSketch (sketch "96-13 Features and decision" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure world0
  , skDraw  = draw
  , skEvent = event }

-- 1 本を合成（mV）。sep = 2 種類の差の大きさ（0 なら同じ分布）。乱数を引く順：大きさ → 中心周波数 → 雑音
makeSeg13 :: Int -> Double -> R (U.Vector Double)
makeSeg13 cls sep = do
  za <- randn
  zf <- randn
  nz <- randnV (len13 + 200)
  let b = cls == 1
      a = 0.22 * exp (0.28 * za) * (if b then 1 + 0.55 * sep else 1)
      fc = (if b then 110 - 22 * sep else 110) + 14 * zf
      y = U.drop 200 (bqRun (bqMake BP fs13 (clampv fc 40 300) 0.9) (bqRun (bqMake HP fs13 20 0.707) nz))   -- 最初の 200 点（フィルタの立ち上がり）は捨てる
  pure (U.map (* a) (unitRms y))

featMeanFreq, featZeroCross :: U.Vector Double -> Double -> Double
featMeanFreq x fs = if t > 0 then s / t else 0   -- 平均周波数 = Σ f·P(f) ÷ Σ P(f)（直流はのぞく）
  where p = U.drop 1 (periodogram x 0 (U.length x) fs U.empty)
        s = U.sum (U.imap (\k v -> i2d (k + 1) * fs / i2d (U.length x) * v) p)
        t = U.sum p
featZeroCross x fs = i2d (U.length (U.filter id (U.zipWith (\a b -> (a < 0) /= (b < 0)) x (U.drop 1 x)))) * fs / i2d (U.length x - 1)   -- 符号が変わった回数 ÷ 時間

features13 :: U.Vector Double -> [Double]
features13 x = [rmsOf x, featMeanFreq x fs13, featZeroCross x fs13]

featAt :: Int -> Seg -> Double
featAt k d = at' (sF d) k 0

makeData13 :: Int -> Double -> Int -> [Seg]
makeData13 seed sep nPer = withSeed (1300 + seed) (concat <$> mapM group [0, 1])
  where group c = timesR nPer (fmap (\x -> Seg c x (forceList (features13 x)) 0) (makeSeg13 c sep))

-- フィッシャーの線形判別（2 次元）：w = Sw⁻¹ (mB − mA)。pts = (u, v, 種類)。軸ごとに標準偏差でそろえてから計算
fisher2 :: [(Double, Double, Int)] -> Lda
fisher2 pts = Lda mu mv su sv (wa / nr) (wb / nr)
  where
    mu = meanOf [ u | (u, _, _) <- pts ]
    mv = meanOf [ v | (_, v, _) <- pts ]
    orOne x = if x > 0 then x else 1
    su = orOne (sqrt (meanOf [ (u - mu) ^ (2 :: Int) | (u, _, _) <- pts ]))
    sv = orOne (sqrt (meanOf [ (v - mv) ^ (2 :: Int) | (_, v, _) <- pts ]))
    z = [ ((u - mu) / su, (v - mv) / sv, c) | (u, v, c) <- pts ]
    mean c = (meanOf [ a | (a, _, k) <- z, k == c ], meanOf [ b | (_, b, k) <- z, k == c ])
    (a0, b0') = mean 0
    (a1', b1') = mean 1
    dev = [ if c == 1 then (a - a1', b - b1') else (a - a0, b - b0') | (a, b, c) <- z ]
    s0 = 1e-9 + sum [ a * a | (a, _) <- dev ]
    s1 = sum [ a * b | (a, b) <- dev ]
    s2 = 1e-9 + sum [ b * b | (_, b) <- dev ]
    det = s0 * s2 - s1 * s1
    (d0, d1) = (a1' - a0, b1' - b0')
    wa = (s2 * d0 - s1 * d1) / det
    wb = (s0 * d1 - s1 * d0) / det
    nr = orOne (hypot wa wb)

score :: Lda -> Double -> Double -> Double
score l u v = lWa l * (u - lMu l) / lSu l + lWb l * (v - lMv l) / lSv l

data Roc = Roc { rPts :: [(Double, Double)], rAuc :: !Double }   -- 点 = (まちがえて B と言った割合, 感度)

-- しきい値を高いほうから下げていく。同じ点数はまとめて動かす。面積は台形で
rocCurve :: [(Double, Int)] -> Roc
rocCurve sl = Roc pts (sum (zipWith (\(x0, y0) (x1, y1) -> (x1 - x0) * (y1 + y0) / 2) pts (drop 1 pts)))
  where
    sorted = sortBy (\(a, _) (b, _) -> compare b a) sl
    np = length [ () | (_, 1) <- sl ]
    nn = length sl - np
    ratio a b = if b > 0 then i2d a / i2d b else 0
    pts = forceList ((0, 0) : go 0 0 sorted)
    go _ _ [] = []
    go !tp !fp ((s, c) : rest) =
      let tp' = if c == 1 then tp + 1 else tp
          fp' = if c == 1 then fp else fp + 1
          p = (ratio fp' nn, ratio tp' np)
      in case rest of
           ((s', _) : _) | s' == s -> go tp' fp' rest
           _ -> fst p `seq` snd p `seq` (p : go tp' fp' rest)

-- AUC のもう 1 つの意味：B から 1 本、A から 1 本選んだとき、B の点数のほうが高い割合（同点は半分）
aucByPairs :: [(Double, Int)] -> Double
aucByPairs sl = meanOf [ if b > a then 1 else if b == a then 0.5 else 0 | (b, 1) <- sl, (a, 0) <- sl ]

confusion :: [(Double, Int)] -> Double -> (Int, Int, Int, Int)   -- (TP, FP, FN, TN)
confusion sl thr = (count True 1, count True 0, count False 1, count False 0)
  where count say' c = length [ () | (s, k) <- sl, k == c, (s >= thr) == say' ]

newData13, rebuild13 :: World -> World
newData13 w = rebuild13 w { wData = makeData13 (wSeed w) (wSep w) nPer13, wPick = 0 }
rebuild13 w = w { wData = scored, wLda = lda, wRoc = rocCurve (labelled scored), wThr = clampv (wThr w) (-4) 4 }
  where lda = fisher2 [ (featAt (wFx w) d, featAt (wFy w) d, sCls d) | d <- wData w ]
        scored = forceList [ d { sScore = score lda (featAt (wFx w) d) (featAt (wFy w) d) } | d <- wData w ]

labelled :: [Seg] -> [(Double, Int)]
labelled ds = [ (sScore d, sCls d) | d <- ds ]

plotOf :: World -> G                          -- 散布図の枠（データの範囲に少し余白）
plotOf w = graph 80 130 520 400 x0 x1 y0 y1
  where
    (x0, x1) = range (wFx w)
    (y0, y1) = range (wFy w)
    range k = let (lo, hi) = rangeV (U.fromList (map (featAt k) (wData w)))
                  p = 0.08 * (if hi > lo then hi - lo else 1)
              in (lo - p, hi + p)

nice13 :: Double -> Double -> [Double]        -- きりのよい目もり
nice13 lo hi = map (roundPrec 6) (takeWhile (<= hi) [ i2d (ceilI (lo / (q * st))) * q * st + i2d k * q * st | k <- [0 .. 40 :: Int] ])
  where st = 10 ** i2d (floorI (log10 ((hi - lo) / 3)))
        m = (hi - lo) / st
        q = if m > 15 then 5 else if m > 6 then 2 else 1

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Features and decision: waveform -> numbers -> a separating line -> ROC curve"
      ("<- ->: threshold    X / Y: feature of each axis    click: see that waveform    Up/Down: difference of the two kinds = " ++ fmtN (wSep w) 2 ++ "    N: seed = " ++ show (wSeed w) ++ "    S: save    (PCA, clustering: series 60, 61)")
  , plotAxes g (at' feat13 (wFx w) "") (at' feat13 (wFy w) "") (nice13 (gx0 g) (gx1 g)) (nice13 (gy0 g) (gy1 g))
  , Color (col cyanC) (circleAt 318 117 8), note "A fresh muscle" 328 122 cyanC
  , Color (col amberC) (circleAt 484 117 8), note "B tired one" 494 122 amberC
  , Color (col inkC) (polyline 1.5 border)
  , Pictures [ point d (i == wPick w) | (i, d) <- zip [0 ..] ds ]
  , note "white line = border (its B side is called B), red ring = wrong" 80 588 dimC
  -- 左下：選んだ 1 本の波形
  , plotAxes gW "time (ms)" ((if isB pick then "B" else "A") ++ " (model): RMS " ++ fmtN (featAt 0 pick) 3 ++ " mV, mean f " ++ fmtN (featAt 1 pick) 0 ++ " Hz, crossings " ++ fmtN (featAt 2 pick) 0 ++ "/s") [0, 100, 200] [-0.5, 0, 0.5]
  , drawTrace gW (sX pick) (colorOf pick) 1.2 0 len13 1 0
  -- 右上：射影した点数のヒストグラム
  , plotAxes gH "decision score (projection across the border)" "number at each score" [-4, -2, 0, 2, 4] [0, i2d (jsRound (i2d top / 2)), i2d top]
  , Pictures [ Pictures [bar hA 0 cyanC 150 b, bar hB 1 amberC 170 b] | b <- [0 .. bins - 1] ]
  , vLine gH (col inkC) 1.5 thr
  , note ("threshold " ++ fmtN thr 2) (min (gX gH thr + 6) (gx gH + gw gH - 155)) (gy gH + 16) inkC
  -- 右下：ROC 曲線と数
  , plotAxes gR "A wrongly called B" "ROC curve: B called B" [0, 0.5, 1] [0, 0.5, 1]
  , Color (col lineC) (Line [(gX gR 0, gY gR 0), (gX gR 1, gY gR 1)])
  , curveXY gR greenC 2 (rPts (wRoc w))
  , dotAt gR inkC 10 fpr sens
  , noteS 16 ("AUC (area) = " ++ fmtN (rAuc (wRoc w)) 3) tx 396 greenC
  , notes tx 420 18 dimC ["0.5 = guessing,", "1 = fully separated"]
  , note ("at this threshold (" ++ show (length ds) ++ ")") tx 468 inkC
  , notes tx 490 20 amberC ["B called B " ++ show tp, "B called A " ++ show fn]
  , notes tx 530 20 cyanC ["A called B " ++ show fp, "A called A " ++ show tn]
  , notes tx 580 22 inkC ["sensitivity " ++ fmtN (100 * sens) 1 ++ " %", "specificity " ++ fmtN (100 * (1 - fpr)) 1 ++ " %", "accuracy " ++ fmtN (100 * i2d (tp + tn) / i2d (max 1 (length ds))) 1 ++ " %"]
  , notes 690 698 20 dimC ["A lower threshold raises the sensitivity, but more A are", "called B. Where to put it depends on the purpose."]
  , drawSelfTest env selfTest ]
  where
    ds = wData w
    l = wLda w
    thr = wThr w
    g = plotOf w
    pick = at' ds (wPick w) (Seg 0 U.empty [0, 0, 0] 0)
    isB d = sCls d == 1
    colorOf d = if isB d then amberC else cyanC
    point d on =
      let x = gX g (featAt (wFx w) d)
          y = gY g (featAt (wFy w) d)
          wrong = (sScore d >= thr) /= isB d
      in Pictures [Color (colA (if wrong then 255 else 150) (colorOf d)) (circleAt x y (if on then 12 else 7)), if wrong then Color (col roseC) (ringAt x y 12 1.2) else Blank]
    -- 判別の境界：score(u, v) = thr の直線を、枠の中だけ描く（たてに近いときは v から u を求める）
    safe x = if abs x < 1e-9 then 1e-9 else x
    along lo hi = [ lo + (hi - lo) * i2d k / 200 | k <- [0 .. 200 :: Int] ]
    byU = [ (gX g u, gY g v) | u <- along (gx0 g) (gx1 g), let v = lMv l + lSv l * (thr - lWa l * (u - lMu l) / lSu l) / safe (lWb l), v >= gy0 g, v <= gy1 g ]
    byV = [ (gX g u, gY g v) | v <- along (gy0 g) (gy1 g), let u = lMu l + lSu l * (thr - lWb l * (v - lMv l) / lSv l) / safe (lWa l), u >= gx0 g, u <= gx1 g ]
    border = if length byU < 2 then byV else byU
    gW = graph 80 632 520 86 0 (i2d len13) (-0.9) 0.9
    bins = 32 :: Int
    histOf c = U.accum (+) (U.replicate bins (0 :: Int)) [ (b, 1) | d <- ds, sCls d == c, let b = floorI ((sScore d + 4) / 8 * i2d bins), b >= 0, b < bins ]
    hA = histOf 0
    hB = histOf 1
    top = max 1 (max (U.maximum hA) (U.maximum hB))
    gH = graph 690 130 530 170 (-4) 4 0 (i2d top * 1.15)
    bar h side c a b = let bw = gw gH / i2f bins
                           y = gY gH (i2d (h U.! b))
                       in Color (colA a c) (rectTL (gX gH (-4 + 8 * i2d b / i2d bins) + side * bw / 2) y (bw / 2 - 1) (gy gH + gh gH - y))
    gR = graph 690 380 250 250 0 1 0 1
    (tp, fp, fn, tn) = confusion (labelled ds) thr
    sens = i2d tp / i2d (max 1 (tp + fn))
    fpr = i2d fp / i2d (max 1 (fp + tn))
    tx = 975

event :: Env -> Event -> World -> IO World
event env ev w
  | Just (mx, my) <- clickOf env ev =         -- いちばん近い点（20 ピクセル以内）
      let g = plotOf w
          near' = [ (dd, i) | (i, d) <- zip [0 ..] (wData w), let dd = dist2 (gX g (featAt (wFx w) d), gY g (featAt (wFy w) d)) (mx, my), dd < 20 ]
      in pure (if null near' then w else w { wPick = snd (minimum near') })
  | otherwise = case keyOf ev of
      Just KR -> pure (rebuild13 w { wThr = wThr w + 0.1 })
      Just KL -> pure (rebuild13 w { wThr = wThr w - 0.1 })
      Just (KC 'x') -> pure (rebuild13 w { wFx = other (wFx w) (wFy w) })
      Just (KC 'y') -> pure (rebuild13 w { wFy = other (wFy w) (wFx w) })
      Just KU -> pure (newData13 w { wSep = min 2 (roundTo 2 (wSep w + 0.25)) })
      Just KD -> pure (newData13 w { wSep = max 0 (roundTo 2 (wSep w - 0.25)) })
      Just (KC 'n') -> pure (newData13 w { wSeed = wSeed w `mod` 99 + 1 })
      Just (KC 's') -> saveSvg "features_and_decision" env (draw env w) >> pure w
      _ -> pure w
  where other k avoid = let k' = (k + 1) `mod` 3 in if k' == avoid then (k' + 1) `mod` 3 else k'   -- もう一方の軸と同じにはしない

-- ---------- やってみよう ----------
-- 1. ↓ で「2 種類の差」を 0 にしよう。AUC はいくつになる？ 散布図はどう見える？
-- 2. X・Y で特徴量の組を変えよう。平均周波数とゼロ交差数の組だと、点はどう並ぶ？ なぜ？（似た情報を持つ特徴量）
-- 3. 感度を 95 % 以上にしたい。しきい値をどこに置く？ そのとき A を「B」とまちがえる割合は？
-- 4. ★ features13 に自分の特徴量（たとえば 山から谷までの大きさ）を足して、feat13 に名前を足そう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("正弦波（振幅 0.8、50 Hz、1 秒）：RMS = 0.8/√2、ゼロ交差 = 100 ± 1 回 / 秒", near (rmsOf sn) (0.8 / sqrt 2) 1e-9 && near (featZeroCross sn 1000) 100 1.2)
  , ("32 周期ちょうどの正弦波の平均周波数 = 32 × fs / 256 = 125 Hz", near (featMeanFreq (U.generate 256 (\i -> sin ((2 * pi * 32 * i2d i) / 256))) 1000) 125 1e-6)
  , ("2 種類が同じ分布（差 0、200 本ずつ）なら AUC ≈ 0.5（" ++ fmtN (rAuc r0) 3 ++ "、± 0.08）", near (rAuc r0) 0.5 0.08)
  , ("はっきり差をつける（差 2）と AUC > 0.95（" ++ fmtN (rAuc rf) 3 ++ "）", rAuc rf > 0.95 && rAuc rf <= 1)
  , ("台形で求めた面積 = 「B の点数が A より高い組の割合」（差 < 1e-12）", near (rAuc rf) (aucByPairs sf) 1e-12 && near (rAuc r0) (aucByPairs s0) 1e-12)
  , ("ROC 曲線は (0, 0) から (1, 1) まで、右か上にしか進まない", and (zipWith (\(a, b) (c, d) -> c >= a && d >= b) (rPts rf) (drop 1 (rPts rf))) && headOr (9, 9) (rPts rf) == (0, 0) && lastOr (9, 9) (rPts rf) == (1, 1) && length (rPts rf) > 20)
  , ("しきい値で数えた 4 つの数の合計 = 200 本、その点は ROC 曲線の上にある", tp + fp + fn + tn == 200 && tp + fn == 100 && any (\(a, b) -> near a (i2d fp / 100) 1e-12 && near b (i2d tp / 100) 1e-12) (rPts rf))
  , ("線形判別：B の点数の平均 > A の点数の平均。同じ種なら同じデータ", meanOf [ s | (s, 1) <- sf ] > meanOf [ s | (s, 0) <- sf ] + 1 && hashOf far == hashOf (makeData13 5 2 100) && hashOf far /= hashOf (makeData13 6 2 100)) ]
  where
    sn = U.generate 1000 (\i -> 0.8 * sin ((2 * pi * 50 * i2d i) / 1000 + 0.3))
    s0 = [ (featAt 0 d, sCls d) | d <- makeData13 3 0 200 ]
    r0 = rocCurve s0
    far = makeData13 5 2 100
    l = fisher2 [ (featAt 0 d, featAt 1 d, sCls d) | d <- far ]
    sf = [ (score l (featAt 0 d) (featAt 1 d), sCls d) | d <- far ]
    rf = rocCurve sf
    (tp, fp, fn, tn) = confusion sf 0.2
    hashOf ds = intHash (map (U.fromList . sF) ds)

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

log10 :: Double -> Double
log10 v = logBase 10 v

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else foldl' (+) 0 xs / i2d (length xs)

-- 配列の最小と最大
rangeV :: U.Vector Double -> (Double, Double)
rangeV v = (U.foldl' min (1 / 0) v, U.foldl' max (-1 / 0) v)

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

randnV :: Int -> R (U.Vector Double)          -- 標準正規乱数を n 個
randnV n = R (\s -> (U.generate n (gaussAt s), s + 2 * fromIntegral n * rngStep))

timesR :: Int -> R a -> R [a]                 -- n 回くり返して結果を順に集める
timesR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else m >>= \x -> x `seq` go (k - 1) (x : acc)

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

-- x[i0 .. i0+n) に窓 win（空なら窓なし）を掛けたパワースペクトル密度（片側、単位² / Hz）。長さ n/2 + 1、k 番目の周波数は k·fs/n
periodogram :: U.Vector Double -> Int -> Int -> Double -> U.Vector Double -> U.Vector Double
periodogram x i0 n fs win = U.generate (half + 1) (\k -> let r = U.unsafeIndex re k; m = U.unsafeIndex im k in (if k == 0 || k == half then 1 else 2) * (r * r + m * m) / (fs * ws))
  where
    half = n `div` 2
    seg = U.generate n (\i -> ix x (i0 + i))
    (xw, ws) = if U.null win then (seg, i2d n) else (U.zipWith (*) seg win, U.foldl' (\s w -> s + w * w) 0 win)
    (re, im) = fft xw (U.replicate n 0)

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

-- 左クリックの位置（p5.js の mouseX, mouseY）
clickOf :: Env -> Event -> Maybe (Float, Float)
clickOf env ev = case ev of
  EventKey (MouseButton LeftButton) Down _ (mx, my) -> Just (mx + envW env / 2, envH env / 2 - my)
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
