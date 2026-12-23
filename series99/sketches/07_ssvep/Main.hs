-- ============================================
-- 07 点滅に引きこまれる脳波 ─ 一定の速さで点滅する光を見つめると、後頭部の脳波に、同じ周波数（とその 2 倍）の成分が出る
-- （定常状態視覚誘発電位 SSVEP の模型）。4 つのまとが別々の速さで点滅していれば、脳波から「どれを見ているか」を当てられる。
-- 当て方：候補の周波数 f ごとに、脳波に sin・cos（f と 2f）を最小 2 乗で当てはめ、説明できたパワーがいちばん大きい f を選ぶ。
-- 配慮：光の点滅が苦手な人のために、画面のまとは本当の速さでは点滅させない（ゆっくり・うすく明るさが変わるだけ）
-- 1〜4 見つめるまとを選ぶ　↑↓ 引きこまれた成分の振幅　← → はかる時間の長さ　A まとを自動で変える　R 最初から　S 画面を保存（SVG）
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

freqs :: [Double]                             -- ★ 4 つのまとの点滅の周波数 [Hz]（背景の α の山 10 Hz を避け、たがいの 2 倍にもならない組）
freqs = [13, 15, 17, 19]

ampStart, harm, bgA, bgP, winStart :: Double
ampStart = 3                                  -- ★ 引きこまれた成分の振幅 [µV]（はじめの値）
harm = 0.4                                    -- 2 倍の周波数の成分の大きさ（1 倍に対する比）
bgA = 6                                       -- 背景の脳波：α の量 [µV]
bgP = 8                                       -- 背景の脳波：1/f ノイズの量 [µV]
winStart = 3                                  -- ★ 1 回の判定に使う長さ [秒]（はじめの値）

-- ---- 模型：後頭部の電極 1 つ。背景（α + 1/f ノイズ）+ 見つめているまとの周波数の正弦波 + その 2 倍
data Gen = Gen { gAl :: !Rhythm, gPk :: !Pink, gN :: !Int, gPh, gPh2 :: !Double }   -- 背景の状態、点の番号、2 つの位相

genNew :: R Gen
genNew = do
  white <- noises 2 500
  let (_, !al) = rhythmRun (bandRhythm 2) (white 0)
      (_, !pk) = pinkRun pinkNew (white 1)
  pure (Gen al pk 0 0 0)

-- 1 回の記録のはじめに、位相を乱数で決める（順番：1 倍の位相 → 2 倍の位相）
newPhase :: Gen -> R Gen
newPhase s = do
  p1 <- rndRange 0 (2 * pi)
  p2 <- rndRange 0 (2 * pi)
  pure s { gPh = p1, gPh2 = p2 }

genRun :: Double -> Double -> Int -> Gen -> R (Vec, Gen)   -- n 点進める。f = 見つめているまとの周波数
genRun f amp n s = do
  white <- noises 2 n
  let (a, !al) = rhythmRun (gAl s) (white 0)
      (p, !pk) = pinkRun (gPk s) (white 1)
      flick i = let t = i2d (gN s + i) / fsHz in amp * sin (2 * pi * f * t + gPh s) + harm * amp * sin (4 * pi * f * t + gPh2 s)
  pure (U.izipWith (\i u v -> bgA * u + bgP * v + flick i) a p, s { gAl = al, gPk = pk, gN = gN s + n })

genTrial :: Double -> Double -> Int -> Gen -> R (Vec, Gen)  -- n 点ぶんの 1 回の記録
genTrial f amp n s = newPhase s >>= genRun f amp n

-- ---- 当て方。最小 2 乗：y ≈ Σ (a_k·sin 2πf_k t + b_k·cos 2πf_k t)。正規方程式 (XᵀX)·c = Xᵀy を解く。係数と、説明できたパワー [µV²]
fitSines :: Vec -> [Double] -> (Vec, Double)
fitSines y fr = (coef, vecDot coef b / i2d (max 1 n))
  where
    n = U.length y
    wave h f = U.generate n (\i -> h ((2 * pi * f * i2d i) / fsHz))
    cols = concat [ [wave sin f, wave cos f] | f <- fr ]
    dev = U.map (subtract (meanV y)) y
    b = U.fromList (map (`vecDot` dev) cols)
    coef = case solveLin [ U.fromList (map (vecDot c) cols) | c <- cols ] b of
      Just c -> c
      Nothing -> U.replicate (length cols) 0

scoreAll :: Vec -> Vec                        -- 4 つの候補それぞれの点数
scoreAll y = U.fromList [ snd (fitSines y [f, 2 * f]) | f <- freqs ]

freqOf :: Int -> Double
freqOf k = at' freqs k 10

-- 種つきの nTrial 回で、正しく当てた回数（まとは 0, 1, 2, 3, 0, … の順）
accuracy :: Int -> Double -> Int -> Int -> Int
accuracy seed amp n nTrial = withSeed seed (genNew >>= go 0 0)
  where go k ok s | k >= nTrial = pure (ok :: Int)
                  | otherwise = do
                      (y, s') <- genTrial (freqOf (k `mod` 4)) amp n s
                      let ok' = if argMaxV (scoreAll y) == k `mod` 4 then ok + 1 else ok
                      ok' `seq` go (k + 1) ok' s'

data World = World
  { wGen :: !Gen, wRng :: !Word32, wAmp, wSec, wAcc :: !Double, wTarget :: !Int, wAuto :: !Bool
  , wCur, wLast, wScore :: !Vec, wGuess, wOk, wAll :: !Int, wLog :: ![Bool] }   -- 集めている記録、前の 1 回、点数、判定、正解の数、回数、履歴（新しい順）

clearCount :: World -> World
clearCount w = w { wCur = U.empty, wLast = U.empty, wScore = U.replicate 4 0, wGuess = -1, wOk = 0, wAll = 0, wLog = [] }

world0 :: World
world0 = clearCount (World g rng ampStart winStart 0 1 False U.empty U.empty U.empty (-1) 0 0 [])
  where (g, rng) = runSeed (seedOf 707) genNew

main :: IO ()
main = runSketch (sketch "99-07 SSVEP" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure world0
  , skStep  = \_ dt w -> let (n, acc) = ticksOf fsHz (wAcc w) dt in pure (advance n w { wAcc = acc })
  , skDraw  = draw
  , skEvent = event }

winPoints :: World -> Int                     -- 1 回ぶんの点の数
winPoints w = floorI (wSec w * fsHz + 0.5)

-- n 点進める。1 回ぶんたまったら判定（自動なら次のまとを乱数で選ぶ）
advance :: Int -> World -> World
advance n w
  | n <= 0 = w
  | U.length cur' < winPoints w = w1
  | otherwise = advance (n - m) w1 { wRng = rng2, wTarget = target', wCur = U.empty, wLast = cur', wScore = sc, wGuess = argMaxV sc, wOk = wOk w + fromEnum ok, wAll = wAll w + 1, wLog = forceList (take 30 (ok : wLog w)) }
  where
    m = min n (max 1 (winPoints w - U.length (wCur w)))
    ((y, !g'), rng') = runSeed (wRng w) ((if U.null (wCur w) then newPhase (wGen w) else pure (wGen w)) >>= genRun (freqOf (wTarget w)) (wAmp w) m)
    cur' = wCur w U.++ y
    w1 = w { wRng = rng', wGen = g', wCur = cur' }
    sc = scoreAll cur'
    ok = argMaxV sc == wTarget w
    (target', rng2) = if wAuto w then runSeed rng' (rndInt 4) else (wTarget w, rng')

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "SSVEP model: which flickering target is being watched? Fit sines and cosines"
      ("1-4: target to watch   up/down: amplitude   left/right: length of a trial   A: change targets by itself (" ++ (if wAuto w then "on" else "off") ++ ")   R: restart   S: save")
  -- 左上：4 つのまと（本当の速さでは点滅させない。明るさは 0.4 Hz でゆっくり・うすく変わるだけ）
  , Pictures (map target [0 .. 3])
  , notes 40 440 19 dimC ["Targets do NOT flicker at the real speed", "(square wave = 0.25 s of the flicker)"]
  -- 右上：いま集めている脳波
  , note ("EEG at the back (model): collecting " ++ fmtN (i2d (U.length (wCur w)) / fsHz) 1 ++ " / " ++ fmtN (wSec w) 1 ++ " s") tx 122 inkC
  , baseLine tx 190 tw
  , traceRow (wCur w U.++ U.replicate (nWin - U.length (wCur w)) (0 / 0)) tx 190 tw 1.0 lavC 1.4 0 nWin
  , scaleBar (tx + 6) 252 20 1.0 1 (tw / d2f (wSec w))
  , note ("a " ++ showNum (freqOf tg) ++ " Hz part of " ++ fmtN (wAmp w) 1 ++ " uV hides in a background of about " ++ fmtN (hypot bgA bgP) 0 ++ " uV") tx 292 dimC
  -- 右中：前の 1 回のスペクトル（0 を足して 1024 点にしてから FFT）
  , plotAxes g "frequency [Hz]" "spectrum of the last trial (lines: f, dashed: 2f)" [5, 10, 13, 15, 17, 19, 26, 30, 34, 38, 45] []
  , Pictures [ Pictures [vLine g c sw f, Color c (dashLine 1 (gX g (2 * f), gy g) (gX g (2 * f), gy g + gh g))]
             | (k, f) <- zip [0 ..] freqs, let hit = k == wGuess w, let c = col (if hit then okC else dimC), let sw = if hit then 2 else 1 ]
  , if U.null (wLast w) then Blank else curveXY g inkC 1.5 spec
  -- 下：点数と成績
  , note "power explained by the fit [uV^2]: the largest wins" 40 by inkC
  , Pictures (map score [0 .. 3])
  , note ("result: " ++ show (wOk w) ++ " correct of " ++ show (wAll w) ++ (if wAll w > 0 then " (" ++ fmtN (100 * i2d (wOk w) / i2d (wAll w)) 0 ++ " %)" else "") ++ "   random choice: 25 %") rx by inkC
  , Pictures [ Color (col (if ok then okC else badC)) (rectTL (rx + 16 * i2f i) (by + 14) 12 12) | (i, ok) <- zip [0 :: Int ..] (reverse (wLog w)) ]
  , notes rx (by + 58) 20 dimC
      [ "trial length " ++ fmtN (wSec w) 1 ++ " s (" ++ show nWin ++ " points). Longer = safer but slower", fmtN (60 / wSec w) 0 ++ " choices per minute: speed trades with accuracy"
      , "changing amplitude or length restarts the count", "synthetic model, sampling 250 Hz" ]
  , drawSelfTest env selfTest ]
  where
    tg = wTarget w
    nWin = winPoints w
    target k =
      let bx = 40 + 170 * i2f (k `mod` 2)
          y = 120 + 150 * i2f (k `div` 2)
          slow = 0.5 + 0.5 * sin (2 * pi * 0.4 * envTime env + i2f k * 1.6)
          on = k == tg
          c = if on then orangeC else dimC
      in Pictures [ Color (col (46 + 14 * slow, 50 + 14 * slow, 92 + 18 * slow)) (rectTL bx y 150 130), Color (col (if on then orangeC else lineC)) (frameTL (if on then 4 else 1) bx y 150 130)
                  , sayR ("#" ++ show (k + 1)) (bx + 140) (y + 22) 14 (col dimC), sayC (showNum (freqOf k) ++ " Hz") (bx + 75) (y + 54) 20 (col inkC)
                  , Color (col c) (polyline 1.5 [ (bx + 20 + 110 * i2f i / 60, y + 84 - 12 * d2f (signum (sin ((2 * pi * freqOf k * i2d i) / 60 / 4)))) | i <- [0 .. 60 :: Int] ])
                  , if on then sayC "watching" (bx + 75) (y + 118) 14 (col orangeC) else Blank
                  , if k == wGuess w then note "judged" (bx + 10) (y + 22) okC else Blank ]
    tx = 430
    tw = envW env - tx - 50
    lastW = wLast w
    padded = let mu = meanV lastW in U.generate 1024 (\i -> if i < U.length lastW then ix lastW i - mu else 0)
    spec = [ (f, v) | (k, v) <- zip [0 :: Int ..] (U.toList (segPsd padded 0 1024 False)), let f = i2d k * fsHz / 1024, f >= 5, f <= 45 ]
    g = graph (tx + 30) 340 (tw - 30) 160 5 45 0 (1.1 * maximum (1e-6 : map snd spec))
    by = 570
    smx = max 1e-6 (maxV (wScore w))
    score k =
      let yy = by + 18 + 30 * i2f k
          v = ix (wScore w) k
          won = k == wGuess w
      in Pictures [ note (showNum (freqOf k) ++ " Hz") 40 (yy + 14) (if k == tg then orangeC else dimC), barH (if won then okC else lavC) 105 (yy + 2) 300 14 (v / smx)
                  , note (fmtN v 2 ++ (if won then "  <- judged" else "")) 415 (yy + 14) inkC ]
    rx = 640

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just (KC c) | c >= '1' && c <= '4' -> pure w { wTarget = fromEnum c - fromEnum '1', wCur = U.empty }
  Just KU -> pure (clearCount w { wAmp = min 8 (roundTo 1 (wAmp w + 0.5)) })
  Just KD -> pure (clearCount w { wAmp = max 0 (roundTo 1 (wAmp w - 0.5)) })
  Just KR -> pure (clearCount w { wSec = min 4 (roundTo 1 (wSec w + 0.5)) })
  Just KL -> pure (clearCount w { wSec = max 0.5 (roundTo 1 (wSec w - 0.5)) })
  Just (KC 'a') -> pure w { wAuto = not (wAuto w) }
  Just (KC 'r') -> pure world0
  Just (KC 's') -> saveSvg "ssvep" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 1〜4 でまとを変えよう。波形を見て分かる？ スペクトルと点数の棒では？
-- 2. ← で 1 回の長さを 0.5 秒にすると、成績はどうなる？ → で 4 秒にすると？（A で自動にして 30 回ぶん見よう）
-- 3. ↓ で振幅を 0 にすると、成績は何 % くらいになる？ どの周波数が選ばれやすい？（α のすそに近いのはどれ？）
-- 4. ★ freqs を [10, 15, 20, 30] にすると、何が困る？（10 Hz は背景の α と、20 と 30 は 10 と 15 の 2 倍と重なる）

-- ---- 自己テスト（合成した信号だけを使う）
selfTest :: [(String, Bool)]
selfTest =
  [ ("種つきの 40 回（振幅 " ++ showNum ampStart ++ " µV、" ++ showNum winStart ++ " 秒）で、見ているまとを 90 % 以上当てる（" ++ show ok40 ++ " / 40）", ok40 >= 36)
  , ("きれいな正弦波（振幅 2.5、位相 0.7 rad、15 Hz）を当てはめると、振幅と位相がもどる（誤差 1e-9 以内）、2 倍の成分は 0"
    , near (hypot (ix cf 0) (ix cf 1)) 2.5 1e-9 && near (atan2 (ix cf 1) (ix cf 0)) 0.7 1e-9 && hypot (ix cf 2) (ix cf 3) < 1e-9 && near pw (2.5 * 2.5 / 2) 1e-9)
  , ("振幅 0（どのまとも見ていない）なら、当たるのはでたらめと同じくらい（" ++ show ok0 ++ " / 40、60 % 未満）", ok0 < 24)
  , ("弱い信号（1.5 µV）では、長くはかるほうが当たる（0.5 秒：" ++ show okS ++ " / 40、4 秒：" ++ show okL ++ " / 40）", okL > okS && okL >= 26)
  , ("候補の周波数は、α の山（10 Hz）から 3 Hz 以上はなれ、たがいに 1 Hz 以上ちがい、どれも別の候補の 2 倍ではない"
    , length freqs == 4 && not clash && all (\f -> abs (f - 10) >= 3 && 2 * f < fsHz / 2) freqs)
  , ("点数は 0 以上で、強い信号（6 µV・17 Hz）では正しい候補の点数（" ++ fmtN (ix sc 2) 1 ++ " µV²）がほかの 3 倍より大きい", U.all (>= 0) sc && ix sc 2 > 3 * maximum [ix sc 0, ix sc 1, ix sc 3])
  , ("同じ種なら同じ記録（1e-6 に丸めたハッシュが一致）、ちがう種ならちがう", mk 5 == mk 5 && mk 5 /= mk 6) ]
  where
    nDef = floorI (winStart * fsHz + 0.5)
    ok40 = accuracy 71 ampStart nDef 40
    ok0 = accuracy 72 0 nDef 40
    okS = accuracy 73 1.5 125 40
    okL = accuracy 73 1.5 1000 40
    (cf, pw) = fitSines (U.generate 500 (\i -> 2.5 * sin ((2 * pi * 15 * i2d i) / fsHz + 0.7))) [15, 30]
    clash = or ([ a >= 8 && a < 12 | a <- freqs ] ++ [ near b (2 * a) 0.5 || abs (a - b) < 1 | a <- freqs, b <- freqs, a /= b ])
    trial s f amp n = withSeed s (fmap fst (genNew >>= genTrial f amp n))
    sc = scoreAll (trial 74 17 6 1000)
    mk s = intHash [trial s 15 3 300]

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

-- JavaScript の Math.round（.5 は大きいほうへ）
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

meanV :: U.Vector Double -> Double
meanV v = if U.null v then 0 else U.sum v / i2d (U.length v)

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

maxV, minV :: Vec -> Double                   -- 最大と最小（空なら ∓∞）
maxV = U.foldl' max (-1 / 0)
minV = U.foldl' min (1 / 0)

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

rndRange :: Double -> Double -> R Double      -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd

rndInt :: Int -> R Int                        -- 0〜n−1 の整数
rndInt n = fmap (\u -> min (n - 1) (floorI (u * i2d n))) rnd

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

-- ---- 小さな線形代数（行列は「行の列」のリスト）
type Mat = [Vec]

-- a·x = b を解く（ガウスの消去法、部分ピボット選択）。解けないときは Nothing
solveLin :: Mat -> Vec -> Maybe Vec
solveLin a0 v0 = down 0 (zipWith U.snoc a0 (U.toList v0)) []
  where
    n = length a0
    down c rows done
      | c >= n = Just (up (n - 1) done U.empty)
      | otherwise = case pick c rows of
          Just (p, rest) | abs (ix p c) > 1e-300 -> down (c + 1) [ let f = ix r c / ix p c in if f == 0 then r else U.imap (\k v -> if k >= c then v - f * ix p k else v) r | r <- rest ] (p : done)
          _ -> Nothing
    -- c 列目がいちばん大きい行をえらび、のこりの行と分ける（いちばん上の行と入れかえる）
    pick _ [] = Nothing
    pick c rows@(r0 : rs) =
      let k = argMaxV (U.fromList [ abs (ix r c) | r <- rows ])
          p = at' rows k r0
      in Just (p, if k == 0 then rs else [ if i == k then r0 else r | (i, r) <- zip [1 ..] rs ])
    -- 下の行から順に代入（xs は r+1 番目から後ろの答え）
    up _ [] xs = xs
    up r (p : ps) xs = up (r - 1) ps (U.cons ((ix p n - U.sum (U.imap (\k x -> ix p (r + 1 + k) * x) xs)) / ix p r) xs)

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
