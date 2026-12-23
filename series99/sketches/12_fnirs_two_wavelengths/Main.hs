-- ============================================
-- 12 光で血の色を読む（fNIRS）─ 近赤外の光（700〜900 nm）は、皮ふや骨をある程度通りぬける。
-- 頭皮に光源と検出器を 3 cm はなして置くと、脳の表面をかすめてもどってきた光がはかれる。
-- 脳が働くと血流が増え、酸素化ヘモグロビン（HbO）が増えて、脱酸素化ヘモグロビン（HbR）が少し減る。
-- HbO と HbR は「色」（波長ごとの光の吸い方 ε）がちがうので、2 つの波長の光の弱まり方から、2 つの変化を連立方程式で解ける：
--   ΔOD(λ) = (ε_HbO(λ)·ΔHbO + ε_HbR(λ)·ΔHbR)·d·DPF　（修正ランベルト–ベール則。ΔOD = −log10(I / I0)）
-- ε の表は学習用のおおよその値。信号はすべて合成（本物の計測ではない）
-- スペース 課題の開始／終了　← → 波長 1　↑↓ 波長 2　N ノイズの大きさ　R 最初から
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl')
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

-- 学習用の表：(波長 nm, ε_HbO, ε_HbR)（単位 mM⁻¹·cm⁻¹、おおよその値）。約 800 nm より短いと HbR、長いと HbO のほうがよく吸う
extTable :: [(Double, Double, Double)]
extTable = [(690, 0.28, 2.05), (730, 0.39, 1.10), (760, 0.59, 1.55), (780, 0.71, 1.08), (800, 0.82, 0.76), (830, 0.97, 0.69), (850, 1.06, 0.69)]

nLam :: Int
nLam = length extTable

ext :: Int -> (Double, Double, Double)        -- 表の i 番目
ext i = at' extTable i (800, 0.82, 0.76)

distCm, dpf, fsN, tauH, targetO, targetR :: Double
distCm = 3                                    -- ★ 光源と検出器の距離 d [cm]
dpf = 6                                       -- ★ 光が散乱で遠回りする倍率（光路長因子 DPF）
fsN = 10                                      -- 標本化 [Hz]（血流の変化はゆっくりなので 10 Hz で足りる）
tauH = 2.5                                     -- ★ 血流の応答のおそさ [秒]（1 次おくれを 2 段）
targetO = 1.5                                 -- ★ 課題中の ΔHbO のめやす [µM]
targetR = -0.5                                -- ★ 課題中の ΔHbR のめやす [µM]

noiseLevels :: [Double]                       -- ★ 光の強さのノイズ（割合）
noiseLevels = [0.002, 0.0005, 0.006]

colO, colR :: RGB
colO = (255, 132, 110)
colR = (122, 150, 255)

nBuf :: Int                                   -- 画面に出す長さ（60 秒）
nBuf = 600

-- ---- モデル
odFromConc :: Int -> Double -> Double -> Double   -- 濃度の変化 [µM] → ΔOD（1 µM = 0.001 mM）
odFromConc i dO dR = let (_, eo, er) = ext i in ((eo * dO + er * dR) / 1000) * distCm * dpf

-- 2 つの波長の ΔOD → (ΔHbO, ΔHbR)（µM）。2 × 2 の連立方程式をクラメルの公式で解く
solveConc :: Int -> Int -> Double -> Double -> (Double, Double)
solveConc ia ib odA odB
  | abs det > 1e-300 = ((odA * d - b * odB) / det, (a * odB - odA * c) / det)
  | otherwise = (0 / 0, 0 / 0)
  where
    k = (distCm * dpf) / 1000
    ((_, a0, b0), (_, c0, d0)) = (ext ia, ext ib)
    (a, b, c, d) = (a0 * k, b0 * k, c0 * k, d0 * k)
    det = a * d - b * c

condPair :: Int -> Int -> Double              -- 2 × 2 の行列の条件数（大きいほど、ノイズが大きく増える）
condPair ia ib = sqrt ((t + rt) / max 1e-300 (t - rt))
  where
    ((_, a, b), (_, c, d)) = (ext ia, ext ib)
    t = a * a + b * b + c * c + d * d
    det = abs (a * d - b * c)
    rt = sqrt (max 0 (t * t - 4 * det * det))

data Hemo = Hemo { hO1, hO2, hR1, hR2 :: !Double }

-- 血流の応答：目標へ向かう 1 次おくれを 2 段（入力が一定のあいだの厳密な式 1 − exp(−dt/τ) で 1 歩ずつ）
hemoStep :: Bool -> Double -> Hemo -> Hemo
hemoStep on dt (Hemo o1 o2 r1 r2) = Hemo o1' (o2 + (o1' - o2) * k) r1' (r2 + (r1' - r2) * k)
  where
    k = 1 - exp (negate dt / tauH)
    o1' = o1 + ((if on then targetO else 0) - o1) * k
    r1' = r1 + ((if on then targetR else 0) - r1) * k

measure :: Int -> Double -> Double -> Double -> R Double   -- 検出器に届く光の強さ I / I0（ノイズつき）
measure i dO dR sd = fmap (\z -> 10 ** negate (odFromConc i dO dR) * (1 + sd * z)) randn

solveLight :: Int -> Int -> Double -> Double -> (Double, Double)   -- 光の強さ 2 つ → ΔOD → 濃度の変化
solveLight ia ib ma mb = solveConc ia ib (negate (log10 ma)) (negate (log10 mb))

noiseRms :: Int -> Int -> Double -> Int -> R Double   -- 変化がないときに、ノイズだけで ΔHbO がどれだけゆれるか [µM]（n 回の RMS）
noiseRms ia ib sd n = fmap (sqrt . meanOf) (timesR n (do
  ma <- measure ia 0 0 sd
  mb <- measure ib 0 0 sd
  pure (sq (fst (solveLight ia ib ma mb)))))

-- 記録（どれも最近の 60 秒）：光の強さの変化 [%] 2 つ、解いた ΔHbO・ΔHbR、本当の値 2 つ、課題中か
data Bufs = Bufs { bI1, bI2, bRecO, bRecR, bTruO, bTruR, bTask :: !Vec }

noBufs :: Bufs
noBufs = Bufs U.empty U.empty U.empty U.empty U.empty U.empty U.empty

data World = World { wLam1, wLam2 :: !Int, wTask :: !Bool, wNoise :: !Int, wAcc, wNow :: !Double, wHemo :: !Hemo, wBufs :: !Bufs, wRng :: !Word32 }

-- はじめに 60 秒ぶん（課題 20 秒を 1 回ふくむ）を作っておく
world0 :: World
world0 = (foldl' (\w i -> stepSample w { wTask = i >= 150 && i < 350 }) start [0 .. nBuf - 1]) { wTask = False }
  where start = World 2 6 False 0 0 0 (Hemo 0 0 0 0) noBufs (seedOf 12)

stepSample :: World -> World                  -- 1 点（0.1 秒）進める
stepSample w = w { wNow = t, wHemo = h, wRng = rng', wBufs = Bufs (add bI1 ((ma - 1) * 100)) (add bI2 ((mb - 1) * 100)) (add bRecO recO) (add bRecR recR) (add bTruO dO) (add bTruR dR) (add bTask (if wTask w then 1 else 0)) }
  where
    h = hemoStep (wTask w) (1 / fsN) (wHemo w)
    t = wNow w + 1 / fsN
    dO = hO2 h + 0.05 * sin (2 * pi * 1.1 * t)   -- 心拍による小さなゆれ（約 1.1 Hz）
    dR = hR2 h
    sd = at' noiseLevels (wNoise w) 0.002
    ((ma, mb), rng') = runSeed (wRng w) ((,) <$> measure (wLam1 w) dO dR sd <*> measure (wLam2 w) dO dR sd)
    (recO, recR) = solveLight (wLam1 w) (wLam2 w) ma mb
    add get v = let b = get (wBufs w) in U.snoc (if U.length b >= nBuf then U.drop 1 b else b) v

main :: IO ()
main = runSketch (sketch "99-12 fNIRS two wavelengths" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure world0
  , skStep  = \_ dt w -> let (n, acc) = ticksOf fsN (wAcc w) dt in pure (foldl' (\v _ -> stepSample v) w { wAcc = acc } [1 .. n])
  , skDraw  = draw
  , skEvent = event }

taskShade :: G -> Vec -> Picture              -- 課題をしていた時間を、うすい帯で示す
taskShade g t = Color (colA 30 orangeC) (Pictures [ rectTL (xAt a) (gy g) (xAt b - xAt a) (gh g) | (a, b) <- spans 0 ])
  where
    xAt i = gx g + i2f i / i2f nBuf * gw g
    spans i | i >= U.length t = []
            | otherwise = let a = i + U.length (U.takeWhile (< 0.5) (U.drop i t))
                              b = a + U.length (U.takeWhile (> 0.5) (U.drop a t))
                          in if b > a then (a, b) : spans b else []

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Reading blood colour with light (fNIRS): 2 wavelengths give HbO and HbR"
      "Space: start / stop the task   left/right: wavelength 1   up/down: wavelength 2   N: noise   R: restart   all signals are synthetic"
  -- 左上：頭皮の上の光源と検出器、光の通り道（バナナの形）
  , Color (col dimC) (lineW 2 (dx, dy) (dx + 380, dy)), note "scalp" (dx + 386) (dy + 5) dimC
  , Color (col lineC) (lineW 1 (dx, dy + 58) (dx + 380, dy + 58)), note "brain surface" (dx + 386) (dy + 63) dimC
  , Color (colA (40 + 150 * d2f (clampv (hO2 (wHemo w) / targetO) 0 1)) colO) (Translate (dx + 190) (dy + 74) (Scale 1 (44 / 150) (disc 75)))
  , Pictures [ Color (colA 150 c) (thickPath 7 [ (dx + 190 + 90 * cos a, dy + h / 2 * sin a) | k <- [0 .. 40 :: Int], let a = pi * i2f k / 40 ]) | (c, h) <- [(colO, 150), (colR, 124)] ]
  , Color (col orangeC) (rectTL (dx + 88) (dy - 26) 24 26), Color (col tealC) (rectTL (dx + 268) (dy - 26) 24 26)
  , note "light source" (dx + 60) (dy - 34) orangeC, note "detector" (dx + 252) (dy - 34) tealC
  , sayC ("d = " ++ showNum distCm ++ " cm") (dx + 190) (dy - 8) 14 (col inkC)
  , note (if wTask w then "task: blood flow increases (HbO up, HbR down)" else "rest: after the task it slowly returns") dx (dy + 124) (if wTask w then orangeC else dimC)
  -- 左下：吸い方 ε の表（学習用）をグラフに
  , plotAxes g "wavelength [nm]" "absorption [1/(mM cm)] (rough values)" [690, 730, 760, 800, 830, 860] [0, 1, 2]
  , vLine g (colA 120 inkC) 2 la, vLine g (colA 120 inkC) 1 lb
  , Pictures [ Pictures [curveXY g c 2.5 [ (l, f r) | r@(l, _, _) <- extTable ], Pictures [ Color (col c) (circleAt (gX g l) (gY g (f r)) 7) | r@(l, _, _) <- extTable ]]
             | (c, f) <- [(colO, \(_, o, _) -> o), (colR, \(_, _, r) -> r)] ]
  , note "HbO" (gX g 850 - 34) (gY g 1.06 - 10) colO, note "HbR" (gX g 690 + 10) (gY g 2.05 + 4) colR
  , notes 40 ty 24 inkC [lamLine 1 (ext (wLam1 w)), lamLine 2 (ext (wLam2 w))]
  , note ("condition number " ++ fmtN cn 1 ++ (if cn > 8 then "  <- colours too similar" else "  (small is good)")) 40 (ty + 50) (if cn > 8 then orangeC else inkC)
  , note "the curves cross near 800 nm: take one from each side" 40 (ty + 78) dimC
  , note ("light noise " ++ fmtN (at' noiseLevels (wNoise w) 0 * 100) 2 ++ " %, path d x DPF = " ++ showNum (distCm * dpf) ++ " cm") 40 (ty + 98) dimC
  -- 右上：検出器に届く光の強さ
  , plotAxes g1 "time (60 s wide)" "change of the light at the detector [%] (rest = 0)" [] [-im, 0, im]
  , taskShade g1 (bTask b), hLine g1 (col lineC) 1 0
  , drawCurve g1 lavC 1.5 xs (bI1 b), drawCurve g1 tealC 1.5 xs (bI2 b)
  , legend (px + 12) (gy g1 + 16) [(lavC, showNum la ++ " nm"), (tealC, showNum lb ++ " nm")]
  -- 右下：解いた ΔHbO・ΔHbR
  , plotAxes g2 "time (orange band = task)" "haemoglobin changes solved from the 2 equations [uM]" [] [-cm, 0, cm]
  , taskShade g2 (bTask b), hLine g2 (col lineC) 1 0
  , drawCurve g2 colO 1.5 xs (bRecO b), drawCurve g2 colR 1.5 xs (bRecR b), drawCurve g2 inkC 1 xs (bTruO b), drawCurve g2 inkC 1 xs (bTruR b)
  , legend (px + 12) (gy g2 + 16) [(colO, "HbO change (solved)"), (colR, "HbR change (solved)"), (inkC, "true values of the model")]
  , if n > 0 then note ("now: HbO " ++ lastOf bRecO ++ " uM (true " ++ lastOf bTruO ++ ")   HbR " ++ lastOf bRecR ++ " uM (true " ++ lastOf bTruR ++ ")") px (gy g2 + gh g2 + 58) inkC else Blank
  , note ("small ripples: heartbeat (synthetic). Sampling " ++ showNum fsN ++ " Hz") px (gy g2 + gh g2 + 80) dimC
  , drawSelfTest env selfTest ]
  where
    b = wBufs w
    n = U.length (bI1 b)
    xs = map i2d [0 .. n - 1]
    lastOf f = fmtN (ix (f b) (n - 1)) 2
    (dx, dy) = (60, 210)
    ((la, _, _), (lb, _, _)) = (ext (wLam1 w), ext (wLam2 w))
    lamLine k (l, o, r) = "wavelength " ++ show (k :: Int) ++ ": " ++ showNum l ++ " nm (HbO " ++ fmtN o 2 ++ ", HbR " ++ fmtN r 2 ++ ")"
    g = graph 70 400 380 170 680 860 0 2.2
    ty = 636
    cn = condPair (wLam1 w) (wLam2 w)
    px = 590
    gwid = max 300 (envW env - px - 50)
    top v = U.foldl' (\m x -> max m (abs x)) 0 v
    im = i2d (ceilI (1.1 * maximum [1, top (bI1 b), top (bI2 b)]))
    g1 = graph px 130 gwid 180 0 (i2d (nBuf - 1)) (-im) im
    cm = min 12 (i2d (ceilI (2 * maximum [2.5, 0.8 * top (bRecO b), 0.8 * top (bRecR b)])) / 2)
    g2 = graph px 400 gwid 270 0 (i2d (nBuf - 1)) (-cm) cm

event :: Env -> Event -> World -> IO World
event _ ev w = pure $ case keyOf ev of
  Just (KC ' ') -> w { wTask = not (wTask w) }
  Just KR -> lam1 1
  Just KL -> lam1 (-1)
  Just KU -> lam2 1
  Just KD -> lam2 (-1)
  Just (KC 'n') -> w { wNoise = (wNoise w + 1) `mod` length noiseLevels }
  Just (KC 'r') -> world0
  _ -> w
  where                                       -- 波長を変えたら、グラフは描き直し
    lam1 dir = w { wLam1 = nextLam (wLam1 w) dir (wLam2 w), wBufs = noBufs }
    lam2 dir = w { wLam2 = nextLam (wLam2 w) dir (wLam1 w), wBufs = noBufs }

nextLam :: Int -> Int -> Int -> Int           -- となりの波長へ。もう一方と同じ波長は選ばない
nextLam i dir other = headOr i [ k | t <- [1 .. nLam], let k = (i + dir * t) `mod` nLam, k /= other ]

-- ---------- やってみよう ----------
-- 1. スペースで課題を始めよう。2 つの波長の光の強さは、それぞれ増える？ 減る？ なぜ波長で動き方がちがう？
-- 2. 課題を始めてから ΔHbO が上がりきるまで、何秒くらいかかる？（脳の電気の活動はミリ秒、血流は秒の単位）
-- 3. ← → と ↑↓ で 830 nm と 850 nm の組にしよう。解いた値のノイズはどうなる？ 条件数は？
-- 4. ★ dpf を 3 にすると（光があまり遠回りしない）、光の強さの変化と、解いた値のノイズはどう変わる？

-- ---- 自己テスト（合成した値だけ）
selfTest :: [(String, Bool)]
selfTest =
  [ ("2 × 2 の連立方程式が、決めた ΔHbO = 1.5・ΔHbR = −0.5 µM を取りもどす（波長の組 " ++ show (length errs) ++ " 通り、誤差 " ++ toExpN 1 worst ++ " < 1e-9）", worst < 1e-9 && length errs == 42)
  , ("学習用の表の大小：800 nm より短い波長では HbR、800 nm 以上では HbO のほうがよく吸う", and [ if l < 800 then r > o else o > r | (l, o, r) <- extTable ] && nLam == 7)
  , ("手計算と一致：850 nm で ΔHbO = 1 µM だけなら ΔOD = 1.06 × 0.001 × 3 × 6 = " ++ fmtN hand 5, near (odFromConc 6 1 0) hand 1e-12)
  , ("変化がなければ答えも 0、濃度の変化と ΔOD は比例して足し算できる（線形）", solveConc 2 6 0 0 == (0, 0) && near (odFromConc 2 (2 * 1.5 + 3 * 0.2) (2 * (-0.5) + 3 * 0.7)) (2 * odFromConc 2 1.5 (-0.5) + 3 * odFromConc 2 0.2 0.7) 1e-12)
  , ("光の強さ → ΔOD → 濃度の往復で元にもどる（HbO が増えると 850 nm の光は弱まる：I / I0 = " ++ fmtN i2 4 ++ "）", near ro 0.8 1e-9 && near rr (-0.3) 1e-9 && i2 < 1)
  , ("760 と 850 nm の組は、830 と 850 nm の組より条件数が小さく（" ++ fmtN c1 1 ++ " < " ++ fmtN c2 1 ++ "）、ノイズによるゆれも 1/3 未満（" ++ fmtN n1 3 ++ " と " ++ fmtN n2 3 ++ " µM）", c1 < c2 && n1 < n2 / 3 && n1 > 0)
  , ("血流の応答はおそい：課題の開始から 1 秒では " ++ fmtN (100 * at1 / targetO) 0 ++ " %（30 % 未満）、30 秒でめやすの ±1 % 以内"
    , at1 < 0.3 * targetO && at1 > 0 && abs (hO2 hEnd - targetO) < 0.01 * targetO && abs (hR2 hEnd - targetR) < 0.01 * abs targetR) ]
  where
    errs = [ max (abs (o - 1.5)) (abs (r + 0.5)) | a <- [0 .. nLam - 1], b <- [0 .. nLam - 1], a /= b, let (o, r) = solveConc a b (odFromConc a 1.5 (-0.5)) (odFromConc b 1.5 (-0.5)) ]
    worst = maximum (0 : errs)
    hand = 1.06e-3 * 18
    i1 = 10 ** negate (odFromConc 2 0.8 (-0.3))
    i2 = 10 ** negate (odFromConc 6 0.8 (-0.3))
    (ro, rr) = solveLight 2 6 i1 i2
    (c1, c2) = (condPair 2 6, condPair 5 6)
    (n1, n2) = withSeed 121 ((,) <$> noiseRms 2 6 0.002 2000 <*> noiseRms 5 6 0.002 2000)
    walk k = foldl' (\h _ -> hemoStep True 0.1 h) (Hemo 0 0 0 0) [1 .. k :: Int]
    at1 = hO2 (walk 10)
    hEnd = walk 300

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

ceilI :: Double -> Int
ceilI v = ceiling (clampv v (-1e15) 1e15)

log10 :: Double -> Double
log10 v = logBase 10 v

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

-- 仮数と指数で書く（例 6.7e-9。JavaScript の v.toExponential(d)）
toExpN :: Int -> Double -> String
toExpN d v
  | not (isFin v) || v == 0 = fmtN v d
  | otherwise = (if v < 0 then "-" else "") ++ take 1 ds ++ (if d > 0 then "." ++ drop 1 ds else "") ++ "e" ++ (if e >= 0 then "+" else "-") ++ show (abs e)
  where
    (n, e) = digitsOf (d + 1) v
    ds = show n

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

randn :: R Double                             -- 標準正規乱数
randn = R (\s -> (gaussAt s 0, s + 2 * rngStep))

timesR :: Int -> R a -> R [a]                 -- n 回くり返して結果を順に集める
timesR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else m >>= \x -> x `seq` go (k - 1) (x : acc)

runSeed :: Word32 -> R a -> (a, Word32)       -- 状態 s から続けて引き、結果と次の状態
runSeed s m = runR m s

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
drawSelfTest env rs = say (selfTestLine rs) (envW env - 210) (envH env - 14) 14 (col (if all snd rs then okC else badC))
