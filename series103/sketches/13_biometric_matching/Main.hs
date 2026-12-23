-- ============================================
-- 13 生体認証の誤り ─ 指紋・顔・脈の形などの「特徴」は、同じ人でもはかるたびに少し変わる。登録した特徴との距離が、しきい値より近ければ「本人」とする。
-- しきい値をゆるめる（大きくする）と、他人を受け入れる誤り（他人受入率 FAR）が増え、きびしくする（小さくする）と、本人を断る誤り（本人拒否率 FRR）が増える。
-- 2 つが等しくなる点の誤り率を EER（等価エラー率）と呼び、方式どうしをくらべるめやすにする
-- 注意：パスワードは変えられるが、生体情報は変えられない。もれた特徴を差し出されたら？（L）　データはすべて合成した「人」
-- ← → しきい値　↑↓ はかるときのばらつき　E EER の点へ　L もれた特徴で入ろうとする　スペース 止める　R 最初から　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl', sort)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Int (Int32)
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

nDim, nPair :: Int
nDim = 8                                      -- 特徴の数
nPair = 4000                                  -- くらべる組の数（本人どうし・他人どうし それぞれ）

sds :: [Double]
sds = [0.2, 0.3, 0.4, 0.5, 0.6, 0.7]          -- ★ はかるときのばらつき（人と人のちがいを 1 としたとき）

-- ---- 模型：人 = 8 個の特徴の中心（標準正規）、1 回の計測 = 中心 + ばらつき
center :: R Vec
center = randnV nDim

measure :: Double -> Vec -> R Vec
measure sd c = fmap (U.zipWith (\v e -> v + sd * e) c) (randnV nDim)

gap :: Vec -> Vec -> Double                   -- 距離 = 差の 2 乗平均の平方根
gap a b = sqrt (U.sum (U.zipWith (\p q -> sq (p - q)) a b) / i2d (U.length a))

-- 本人どうしの距離と他人どうしの距離（小さい順）、EER のしきい値と誤り率、画面用のヒストグラム（幅 0.05、本人・他人）と FAR・FRR の曲線
data Dat = Dat { dGen, dImp :: !Vec, dT, dE :: !Double, dHist :: ![[Int]], dFar, dFrr :: ![(Double, Double)] }

pairs :: Int -> Double -> Dat
pairs seed sd = dat
  where
    ps = withSeed seed (timesR nPair (do { a <- center; b <- center; ta <- measure sd a; g <- fmap (gap ta) (measure sd a); i <- fmap (gap ta) (measure sd b); pure $! g `seq` i `seq` (g, i) }))
    gen = U.fromList (sort (map fst ps))
    imp = U.fromList (sort (map snd ps))
    hist v = U.toList (U.accum (+) (U.replicate 60 0) [ (min 59 (floorI (x / 0.05)), 1) | x <- U.toList v ])
    curve f = forceList [ let t = i2d k * 0.02; !y = min 0.5 (f t) in (t, y) | k <- [0 .. 100 :: Int] ]
    dat = Dat gen imp t e [hist gen, hist imp] (curve (below imp)) (curve (\x -> 1 - below gen x))
    (t, e) = eer gen imp

below :: Vec -> Double -> Double              -- t より小さいものの割合（二分探索）
below a t = go 0 (U.length a)
  where go lo hi | lo < hi = let m = (lo + hi) `div` 2 in if ix a m < t then go (m + 1) hi else go lo m
                 | otherwise = i2d lo / i2d (max 1 (U.length a))

far, frr :: Dat -> Double -> Double
far d t = below (dImp d) t                    -- 他人受入率：他人なのに距離 < しきい値
frr d t = 1 - below (dGen d) t                -- 本人拒否率：本人なのに距離 ≥ しきい値

eer :: Vec -> Vec -> (Double, Double)         -- FAR と FRR が等しくなるしきい値（50 回の二分法）と、そこでの誤り率
eer gen imp = (t, (below imp t + 1 - below gen t) / 2)
  where t = go (50 :: Int) 0 4
        go k lo hi | k <= 0 = hi
                   | otherwise = let m = (lo + hi) / 2 in if below imp m < 1 - below gen m then go (k - 1) m hi else go (k - 1) lo m

chi8 :: Double -> Double                      -- 自由度 8 のカイ 2 乗分布の累積（閉じた式）
chi8 x = if x <= 0 then 0 else 1 - exp (negate h) * (1 + h + (h * h) / 2 + (h * h * h) / 6)
  where h = x / 2

farTheory, frrTheory :: Double -> Double -> Double
farTheory sd t = chi8 (i2d nDim * t * t / (2 * (1 + sd * sd)))      -- 他人：差の分散は 2(1 + sd²)
frrTheory sd t = 1 - chi8 (i2d nDim * t * t / (2 * sd * sd))        -- 本人：差の分散は 2·sd²

dats :: V.Vector Dat                          -- ばらつきごとの結果（必要になったときに 1 度だけ計算される）
dats = V.fromList [ pairs 1043 sd | sd <- sds ]

data Probe = Probe { bWho, bKind :: !Int, bX :: !Vec, bD :: !Double }   -- 名乗った人、来た人（0 本人・1 他人・2 もれた特徴の写し）、特徴、距離

data World = World { wSi :: !Int, wThr, wClk :: !Double, wDat :: !Dat, wLeak, wRun :: !Bool, wRng :: !Word32, wPeople :: ![(Vec, Vec)], wProbe :: !Probe, wGen, wFrr, wImp, wFar :: !Int }   -- wPeople は（中心, 登録した特徴）、右の 4 つは回数

nextProbe :: World -> World                   -- 6 人の登録者の 1 人を名乗って、本人か他人（または、もれた特徴の写し）が来る
nextProbe w = w { wProbe = p, wRng = rng }
  where
    sd = at' sds (wSi w) 0.4
    (p, rng) = runSeed (wRng w) $ do
      who <- rndInt 6
      kind <- if wLeak w then pure 2 else rndInt 2
      let (c, tpl) = at' (wPeople w) who (U.replicate nDim 0, U.replicate nDim 0)
      x <- case kind of
        0 -> measure sd c
        1 -> center >>= measure sd
        _ -> measure 0.02 tpl
      pure (Probe who kind x (gap tpl x))

rebuild :: World -> World
rebuild w = nextProbe w { wDat = maybe (wDat w) id (dats V.!? wSi w), wPeople = forceList people, wRng = rng, wGen = 0, wFrr = 0, wImp = 0, wFar = 0 }
  where (people, rng) = runSeed (seedOf 1044) (timesR 6 (center >>= \c -> fmap ((,) c) (measure (at' sds (wSi w) 0.4) c)))

world0 :: World
world0 = rebuild World { wSi = 2, wThr = roundTo 2 (dT d), wClk = 0, wDat = d, wLeak = False, wRun = True, wRng = 1, wPeople = [], wProbe = Probe 0 0 U.empty 0, wGen = 0, wFrr = 0, wImp = 0, wFar = 0 }
  where d = dats V.! 2

main :: IO ()
main = runSketch (sketch "103-13 Biometric matching" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> (wThr world0 `seq` pure world0)
  , skStep  = \_ dt w -> pure (step dt w)
  , skDraw  = draw
  , skEvent = event }

step :: Float -> World -> World
step dt w | not (wRun w) = w
          | clk <= 1.6 = w { wClk = clk }
          | otherwise = nextProbe (count w { wClk = 0 })
  where
    clk = wClk w + min 0.1 (realToFrac dt)
    ok = bD (wProbe w) < wThr w
    count v = case bKind (wProbe w) of
      0 -> v { wGen = wGen v + 1, wFrr = wFrr v + fromEnum (not ok) }
      1 -> v { wImp = wImp v + 1, wFar = wFar v + fromEnum ok }
      _ -> v

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Errors of biometrics: moving the threshold trades one error for the other"
      ("left/right: threshold (" ++ fmtN thr 2 ++ ")   up/down: spread of a measurement (" ++ showNum sd ++ ")   E: to the EER point   L: " ++ (if wLeak w then "copy of leaked features" else "ordinary tries") ++ "   space: " ++ (if wRun w then "stop" else "go on") ++ "   R: reset   S: save")
  -- 左上：いまの挑戦
  , noteS 16 ("claims to be " ++ take 1 (drop (bWho p) "ABCDEF") ++ "; really: " ++ at' ["the same person", "another person", "a leaked copy"] kind "") 50 118 inkC
  , Pictures [ Pictures [Color (col lineC) (lineW 1 (x - 6, 205) (x + 34, 205)), stick skyC x a, stick (at' [mintC, ambrC, mageC] kind mintC) (x + 15) b] | (i, a, b) <- zip3 [0 :: Int ..] (U.toList tpl) (U.toList (bX p)), let x = 70 + i2f i * 48 ]
  , note "blue: stored, other color: measured now (8 features)" 50 296 dimC
  , noteS 18 ("distance " ++ fmtN (bD p) 2 ++ (if ok then " < " else " >= ") ++ fmtN thr 2 ++ " -> " ++ (if ok then "accepted" else "refused")) 50 328 judgeC
  , note (if kind == 0 then (if ok then "right" else "error: refused the right person (false rejection)") else if ok then (if kind == 2 then "error: a copy was accepted" else "error: accepted another person (false acceptance)") else "right") 50 354 judgeC
  , note ("so far: refused " ++ show (wFrr w) ++ " of " ++ show (wGen w) ++ " same, accepted " ++ show (wFar w) ++ " of " ++ show (wImp w) ++ " others") 50 380 dimC
  -- 右上：距離の分布
  , plotAxes g "distance from the stored features" ("distribution of distances (" ++ show nPair ++ " synthetic pairs each)") [0, 0.5, 1, 1.5, 2, 2.5, 3] []
  , Pictures [ Color (colA (if wrong then 230 else 90) c) (rectTL (gX g x) (gy g + gh g - h) (gw g / 60 - 1) h)
             | (k, (c, hs)) <- zip [0 :: Int ..] (zip [mintC, ambrC] (dHist d)), (i, n) <- zip [0 :: Int ..] hs, n > 0, let x = i2d i * 0.05, let wrong = if k == 1 then x < thr - 1e-9 else x >= thr - 1e-9, let h = i2f n / mx * gh g * 0.92 ]
  , vLine g (col inkC) 2 thr, sayR "<- accepted" (gX g thr - 8) (gy g + 18) 14 (col inkC), note "refused ->" (gX g thr + 8) (gy g + 18) inkC
  , note "green: same person, yellow: other people, strong color: errors" 560 410 dimC
  -- 左下：FAR と FRR
  , plotAxes g2 "threshold (distance)" "rate of errors (top 50 %)" [0, 0.5, 1, 1.5, 2] [0, 0.25, 0.5], curveXY g2 ambrC 2.5 (dFar d), curveXY g2 mintC 2.5 (dFrr d), vLine g2 (col inkC) 1 thr
  , Color (col mageC) (ringAt (gX g2 (dT d)) (gY g2 (dE d)) 14 3), note "EER" (gX g2 (dT d) + 14) (gY g2 (dE d) + 4) mageC
  , legend 90 714 [(ambrC, "false acceptance FAR (looser = more)"), (mintC, "false rejection FRR (stricter = more)")]
  -- 右下：数字と注意
  , noteS 17 ("FAR " ++ fmtN (100 * fa) 2 ++ " %     FRR " ++ fmtN (100 * frr d thr) 2 ++ " %") tx 448 inkC
  , note ("EER " ++ fmtN (100 * dE d) 2 ++ " % (threshold " ++ fmtN (dT d) 2 ++ ")   by formula: FAR " ++ fmtN (100 * farTheory sd thr) 2 ++ " %, FRR " ++ fmtN (100 * frrTheory sd thr) 2 ++ " %") tx 474 dimC
  , note "Looking for \"someone among these\": more people, more false matches" tx 512 inkC
  , Pictures [ Pictures [note (show n) tx (y + 13) dimC, barH ambrC (tx + 70) (y + 2) 300 13 v, note (fmtN (100 * v) 1 ++ " %") (tx + 384) (y + 13) inkC] | (i, n) <- zip [0 :: Int ..] [1, 10, 100, 1000 :: Int], let v = 1 - (1 - fa) ** i2d n, let y = 526 + i2f i * 24 ]
  , note "1 - (1 - FAR)^people (taking the comparisons as independent)" tx 638 dimC
  , notes tx 666 20 mageC ["A leaked password can be changed.", "Features of a finger, a face or a brain cannot."]
  , notes tx 712 19 dimC ["Press L: a copy of leaked features. Against it: do not let", "features out, detect copies, combine with other methods"]
  , drawSelfTest env selfTest ]
  where
    d = wDat w
    sd = at' sds (wSi w) 0.4
    thr = wThr w
    fa = far d thr
    p = wProbe w
    kind = bKind p
    ok = bD p < thr
    tpl = snd (at' (wPeople w) (bWho p) (U.empty, U.empty))
    judgeC = if ok == (kind == 0) then okC else badC
    stick c x v = let h = d2f (clampv (v * 26) (-64) 64) in Color (col c) (rectTL x (min 205 (205 - h)) 13 (abs h))
    g = graph 560 130 (max 320 (envW env - 620)) 220 0 3 0 1
    mx = i2f (foldl' max 1 (concat (dHist d)))
    g2 = graph 80 440 400 220 0 2 0 0.5
    tx = 560

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just KR -> pure w { wThr = min 2 (roundTo 2 (wThr w + 0.02)) }
  Just KL -> pure w { wThr = max 0 (roundTo 2 (wThr w - 0.02)) }
  Just KU -> pure (rebuild w { wSi = min (length sds - 1) (wSi w + 1) })
  Just KD -> pure (rebuild w { wSi = max 0 (wSi w - 1) })
  Just (KC 'e') -> pure w { wThr = roundTo 2 (dT (wDat w)) }
  Just (KC 'l') -> pure (nextProbe w { wLeak = not (wLeak w), wClk = 0 })
  Just (KC ' ') -> pure w { wRun = not (wRun w) }
  Just (KC 'r') -> pure world0
  Just (KC 's') -> saveSvg "biometric_matching" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. ← でしきい値をきびしくすると、2 つの誤りはどう動く？ 両方を同時に 0 にできる？
-- 2. スマートフォンのロックと、金庫のとびら。FAR と FRR のどちらを小さくしたい？
-- 3. ↑ でばらつきを大きくすると、EER はどうなる？ 指がぬれている、マスクをしている、はどれにあたる？
-- 4. ★ nDim は 8 のまま（式のテストが 8 個用）。nPair を 200 にすると、曲線はどう変わる？

-- ---- 自己テスト（合成した特徴だけを使う）
selfTest :: [(String, Bool)]
selfTest =
  [ ("距離のしきい値を大きくすると、FAR は減らず、FRR は増えない（0〜4 の 81 点）。両はしでは FAR 0・FRR 1 と、FAR 1・FRR 0", and (zipWith (\a b -> far d b >= far d a && frr d b <= frr d a) ts (drop 1 ts)) && far d 0 == 0 && frr d 0 == 1 && far d 4 == 1 && frr d 4 == 0)
  , ("EER の点で、FAR（" ++ fmtN (100 * far d t) 2 ++ " %）と FRR（" ++ fmtN (100 * frr d t) 2 ++ " %）の差は 1 % 以内", abs (far d t - frr d t) < 0.01 && dE d > 0.001 && dE d < 0.2)
  , ("数えた割合は、カイ 2 乗分布の式（自由度 8）と 3 % 以内で一致（最大の差 " ++ fmtN (100 * mxd) 2 ++ " %）", mxd < 0.03)
  , ("はかるときのばらつきが大きいほど EER は大きい（" ++ joinWith " < " [ fmtN (100 * v) 1 | v <- es ] ++ " %）", length es == 3 && and (zipWith (<) es (drop 1 es)))
  , ("同じ特徴の距離は 0、全部の特徴が 1 ずつずれると距離 1", gap c c == 0 && near (gap c (U.map (+ 1) c)) 1 1e-12)
  , ("もれた特徴の写しは、EER のしきい値を 50 回とも通ってしまう", hit == 50)
  , ("同じ種なら同じ距離（1e-6 に丸めたハッシュが一致）、ちがう種ならちがう", hash d == hash (pairs 61 0.4) && hash d /= hash (pairs 64 0.4)) ]
  where
    d = pairs 61 0.4
    t = dT d
    ts = [ i2d k * 0.05 | k <- [0 .. 80 :: Int] ]
    mxd = foldl' max 0 (concat [ [abs (far d x - farTheory 0.4 x), abs (frr d x - frrTheory 0.4 x)] | x <- ts ])
    es = [ dE (pairs 62 s) | s <- [0.2, 0.4, 0.6] ]
    joinWith s xs = drop (length s) (concatMap (s ++) xs)
    c = U.fromList [1, -1, 0.5, 0, 0, 2, 1, 0]
    hit = length (filter id (withSeed 63 (timesR 50 (do { x <- center >>= measure 0.4; y <- measure 0.02 x; pure (gap x y < t) }))))
    hash q = intHash [dGen q]

-- ==================================================
-- ここから下は「脳と機械をつなぐ道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（夜明けの実験室：青みがかった黒、ミントとやわらかいマゼンタ、オフホワイトの文字）
type Vec = U.Vector Double                    -- 信号や数の列

type RGB = (Float, Float, Float)

bgC :: RGB
bgC = (11, 17, 28)                            -- 背景（夜明け前の青みがかった黒）

inkC :: RGB
inkC = (240, 236, 226)                        -- 文字（オフホワイト）

mintC :: RGB
mintC = (122, 226, 190)

mageC :: RGB
mageC = (232, 138, 196)

ambrC :: RGB
ambrC = (246, 200, 110)

skyC :: RGB
skyC = (120, 180, 246)

okC :: RGB
okC = (122, 226, 150)

badC :: RGB
badC = (255, 116, 116)

dimC :: RGB
dimC = (150, 168, 186)

panelC :: RGB
panelC = (20, 30, 46)

lineC :: RGB
lineC = (52, 72, 96)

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

sq :: Double -> Double
sq v = v * v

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

randnV :: Int -> R (U.Vector Double)          -- 標準正規乱数を n 個
randnV n = R (\s -> (U.generate n (gaussAt s), s + 2 * fromIntegral n * rngStep))

rndInt :: Int -> R Int                        -- 0〜n−1 の整数
rndInt n = fmap (\u -> min (n - 1) (floorI (u * i2d n))) rnd

timesR :: Int -> R a -> R [a]                 -- n 回くり返して結果を順に集める
timesR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else m >>= \x -> x `seq` go (k - 1) (x : acc)

runSeed :: Word32 -> R a -> (a, Word32)       -- 状態 s から続けて引き、結果と次の状態
runSeed s m = runR m s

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

ringAt :: Float -> Float -> Float -> Float -> Picture   -- 直径 d、太さ wt の輪
ringAt x y d wt = Translate x y (ring (max 0 d / 2) wt)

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
