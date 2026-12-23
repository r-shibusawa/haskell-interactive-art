-- ============================================
-- 06 使いながら直す ─ 電極がとらえる細胞の信号は、日ごとに少しずつ変わる（好みの向きや強さがずれていく模型）。
-- 1 日目に練習した重みのまま（固定）だと、成績がだんだん落ちる。使うたびに重みを少し直す（適応）と、成績を保てる。
-- 適応の方法：忘却係数 λ つきの逐次最小 2 乗法（RLS）。λ が小さいほど早く昔を忘れて新しい信号に合わせるが、ノイズにも合わせてしまう。
-- 本物では「本当の意図」は分からない。ここでは、課題のねらい（光ったまと）を本当の意図とみなして直す、という簡単な設定
-- ↑↓ 信号の変わる速さ　← → 直す速さ λ　スペース 止める　N 別の細胞たち　R 最初から　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl', sortBy)
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Int (Int32)
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

trialSec :: Double
trialSec = 0.5                                -- 1 回の試行 [秒]

nCell, perDay, nDays :: Int
nCell = 24                                    -- 細胞の数
perDay = 40                                   -- 1 日の試行の数
nDays = 24                                    -- 日数

drifts, lams :: [Double]
drifts = [0, 5, 10, 15, 25, 40]               -- ★ 1 日に好みの向きがずれる大きさ [°]（標準偏差）
lams = [0.9, 0.95, 0.98, 0.99, 0.995, 1]      -- ★ 忘却係数 λ（1 = 忘れない）

inVec :: Vec -> Vec                           -- 入力：基準からのずれ + 切片の 1
inVec cnt = U.snoc (normRates trialSec cnt) 1

dirVec :: Int -> Vec                          -- 8 方向の k 番目の矢印
dirVec k = let a = 2 * pi * i2d k / 8 in U.fromList [cos a, sin a]

pickDir :: Vec -> Int                         -- 復号した向き → いちばん近い 8 方向
pickDir v = jsRound (atan2 (ix v 1) (ix v 0) * 8 / (2 * pi)) `mod` 8

data One = One { oK :: !Int, oVf, oVa :: !Vec }   -- 1 回の例：意図、固定の復号、適応の復号

-- 細胞、1 日めの向き、1 回ごとのずれ、λ、固定の重み、適応の重み、逐次最小 2 乗法の P、回数、日ごとの正答率（固定・適応）、今日の正解の数
data Sim = Sim { sCells :: ![Cell], sTh0 :: ![Double], sDrift, sLam :: !Double, sWf, sWa, sP :: !Mat, sN :: !Int, sOkF, sOkA :: ![Double], sCf, sCa :: !Int, sLast :: !(Maybe One) }

-- 1 日目の朝に 160 回の練習で重みを求める（固定・適応とも同じ重みから始める）
simNew :: Int -> Double -> Double -> R Sim
simNew m driftDeg lam = do
  cs <- cellsNew m
  xs <- mapM (\k -> let d = dirVec (k `mod` 8) in fmap inVec (cellCounts cs (ix d 0) (ix d 1) trialSec)) [0 .. 159]
  let ys = [ dirVec (k `mod` 8) | k <- [0 .. 159] ]
      a = [ U.imap (\j v -> if i == j then v + 1 else v) (sumScaled (m + 1) [ (ix x i, x) | x <- xs ]) | i <- [0 .. m] ]
      w = forceList (fitLinear xs ys 1)
  pure (Sim cs (map cTh cs) (driftDeg * pi / 180 / sqrt (i2d perDay)) lam w w (forceList (matInv a)) 0 [] [] 0 0 Nothing)

-- 逐次最小 2 乗：g = P·x / (λ + xᵀPx)、w ← w + g·(y − w·x)、P ← (P − g·xᵀP) / λ
rlsStep :: Double -> (Mat, Mat) -> Vec -> Vec -> (Mat, Mat)
rlsStep lam (w, p) x y = (w', p')
  where
    n = U.length x
    px = matVec p x
    den = lam + vecDot x px
    !w' = forceList [ let e = (ix y k - vecDot r x) / den in U.zipWith (\v g -> v + g * e) r px | (k, r) <- zip [0 ..] w ]
    p1 = forceList [ let pi' = ix px i in U.zipWith (\v pj -> (v - pi' * pj / den) / lam) r px | (i, r) <- zip [0 ..] p ]
    tr = sum' [ ix r i | (i, r) <- zip [0 ..] p1 ]
    !p' = if tr > 50 * i2d n then forceList (map (U.map (* (50 * i2d n / tr))) p1) else p1   -- P がふくらみすぎないように

-- 1 回：信号が少しずれる → 意図（8 方向の 1 つ）→ 発火 → 2 つの復号器の判定 → 適応だけ重みを直す
simTrial :: Sim -> R Sim
simTrial s = do
  cs <- mapM (\c -> do { a <- randn; b <- randn; pure $! mkCell (cTh c + sDrift s * a) (clampv (cGn c + 0.3 * sDrift s * b) 0.3 1.6) }) (sCells s)
  k <- rndInt 8
  let d = dirVec k
  x <- fmap inVec (cellCounts cs (ix d 0) (ix d 1) trialSec)
  let vf = matVec (sWf s) x
      va = matVec (sWa s) x
      cf = sCf s + fromEnum (pickDir vf == k)
      ca = sCa s + fromEnum (pickDir va == k)
      (w', p') = rlsStep (sLam s) (sWa s, sP s) x d
      n = sN s + 1
      s1 = s { sCells = forceList cs, sWa = w', sP = p', sN = n, sCf = cf, sCa = ca, sLast = Just (One k vf va) }
  pure $! if n `mod` perDay /= 0 then s1
          else s1 { sOkF = forceList (sOkF s ++ [i2d cf / i2d perDay]), sOkA = forceList (sOkA s ++ [i2d ca / i2d perDay]), sCf = 0, sCa = 0 }

data Run = Run { rFix, rAda :: !Double, rSim :: !Sim }

runAll :: Int -> Double -> Double -> Int -> Run    -- 後半の日の平均の正答率
runAll seed driftDeg lam days = Run (late (sOkF s)) (late (sOkA s)) s
  where
    s = withSeed seed (simNew nCell driftDeg lam >>= go (days * perDay))
    go k v = if k <= 0 then pure v else simTrial v >>= \v' -> v' `seq` go (k - 1 :: Int) v'
    late = meanOf . drop (days `div` 2)

data World = World { wDi, wLi, wSeed, wWait :: !Int, wRun :: !Bool, wRng :: !Word32, wSim :: !Sim, wSweep :: ![(Double, Double)], wSee :: !(Maybe One), wSeeAge :: !Double }   -- wSweep は λ ごとの（固定, 適応）

rebuild :: World -> World
rebuild w = w { wSim = s, wRng = rng, wSweep = [], wWait = 0 }
  where (s, rng) = runSeed (seedOf (wSeed w)) (simNew nCell (at' drifts (wDi w) 0) (at' lams (wLi w) 1))

world0 :: World
world0 = rebuild World { wDi = 4, wLi = 2, wSeed = 1036, wWait = 0, wRun = True, wRng = 1, wSim = Sim [] [] 0 1 [] [] [] 0 [] [] 0 0 Nothing, wSweep = [], wSee = Nothing, wSeeAge = 9 }

main :: IO ()
main = runSketch (sketch "103-06 Closed-loop adaptation" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure world0
  , skStep  = \env dt w -> pure (step (envFrame env) dt w)
  , skDraw  = draw
  , skEvent = event }

step :: Int -> Float -> World -> World
step frame dt w0 = look (sweep (trialUp w0))
  where
    trialUp w | not (wRun w) || sN (wSim w) >= nDays * perDay = w
              | (wWait w + 1) `mod` 4 /= 0 = w { wWait = wWait w + 1 }
              | otherwise = let (!s, rng) = runSeed (wRng w) (simTrial (wSim w)) in w { wWait = wWait w + 1, wSim = s, wRng = rng }
    sweep w | length (wSweep w) < length lams && frame `mod` 3 == 0 =   -- λ を 1 つずつためす
                let r = runAll 91 (at' drifts (wDi w) 0) (at' lams (length (wSweep w)) 1) 16
                in rFix r `seq` rAda r `seq` w { wSweep = wSweep w ++ [(rFix r, rAda r)] }
            | otherwise = w
    -- 計算は 1 秒に 15 回進むが、例の図はちらつかないように 0.8 秒に 1 回だけ描きかえる
    look w | wSeeAge w > 0.8 || maybe True (const False) (wSee w) = w { wSee = sLast (wSim w), wSeeAge = 0 }
           | otherwise = w { wSeeAge = wSeeAge w + realToFrac dt }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Correct while using: keep the decoder fitted to a changing signal (model)"
      ("up/down: change of the signal (" ++ showNum (at' drifts (wDi w) 0) ++ " deg a day)   left/right: speed of correcting, lambda (" ++ showNum (at' lams (wLi w) 1) ++ ")   space: pause   N: other cells   R: reset   S: save")
  -- 上：日ごとの成績
  , plotAxes g "days of use" ("accuracy for 8 directions (" ++ show perDay ++ " trials a day)") [0, 6, 12, 18, 24] [0, 0.5, 1]
  , hLine g (col lineC) 2 0.125, note "chance (1/8)" (gx g + 6) (gY g 0.125 - 5) dimC
  , Pictures [ Pictures [curveXY g c 2.5 ps, Pictures [ dotAt g c 7 x y | (x, y) <- ps ]] | (c, os) <- [(ambrC, sOkF s), (mintC, sOkA s)], let ps = zip [0.5 ..] os ]
  , vLine g (col inkC) 1 (i2d (sN s) / i2d perDay)
  -- 右上：いまの数字
  , noteS 15 ("day " ++ show (min nDays (sN s `div` perDay + 1)) ++ (if sN s >= nDays * perDay then ": the end (R or N)" else " (trial " ++ show (sN s `mod` perDay) ++ " / " ++ show perDay ++ ")")) tx 146 inkC
  , legend tx 176 [(ambrC, "fixed decoder (weights of day 1)"), (mintC, "adaptive (corrected every trial)")]
  , note ("the day before (" ++ showNum (trialSec + 1) ++ " s per trial)") tx 240 dimC
  , noteS 16 ("fixed    " ++ lastDay (sOkF s)) tx 268 ambrC, noteS 16 ("adaptive " ++ lastDay (sOkA s)) tx 294 mintC
  , notes tx 330 19 dimC ["To correct, the lit target of the", "task is taken as the true intention"]
  -- 左下：細胞の好みの向きのずれ
  , note "preferred directions" 90 446 inkC, note "(inside: day 1, outside: now)" 60 464 dimC
  , Color (col lineC) (Pictures [ringAt cx cy (2 * r) 1, ringAt cx cy (1.3 * r) 1])
  , Pictures [ Pictures [Color (colA 130 skyC) (lineW 1.5 p q), Color (col dimC) (uncurry circleAt p 6), Color (col skyC) (uncurry circleAt q 8)]
             | (a, c) <- zip (sTh0 s) (sCells s), let p = (cx + 0.65 * r * cos (d2f a), cy + 0.65 * r * sin (d2f a)), let q = (cx + r * d2f (cCos c), cy + r * d2f (cSin c)) ]
  -- 中下：1 回の例
  , note "one trial: intention, 2 decodes" 380 456 inkC, Color (col lineC) (ringAt ux cy (2 * r) 1)
  , Pictures [ Color (col (if on then mageC else lineC)) (circleAt (ux + r * d2f (ix d 0)) (cy + r * d2f (ix d 1)) (if on then 16 else 9)) | k <- [0 .. 7], let d = dirVec k, let on = fmap oK (wSee w) == Just k ]
  , maybe Blank (\o -> Pictures [arrowTo ambrC (oVf o), arrowTo mintC (oVa o)]) (wSee w)
  -- 右下：λ を変えたときの成績
  , plotAxes g2 "forgetting factor lambda" "mean accuracy, last 8 of 16 days" [] [0, 0.5, 1]
  , Pictures [ sayC (showNum l) (gX g2 i) (gy g2 + gh g2 + 20) 14 (col dimC) | (i, l) <- zip [0 ..] lams ]
  , curveXY g2 mintC 2.5 (zip [0 ..] (map snd (wSweep w))), curveXY g2 ambrC 1.5 (zip [0 ..] (map fst (wSweep w)))
  , Pictures [ dotAt g2 mintC 8 i a | (i, (_, a)) <- zip [0 ..] (wSweep w) ]
  , vLine g2 (col inkC) 1 (i2d (wLi w))
  , notes 710 726 19 dimC ["<- forgets fast (weak against noise)", "   never forgets (weak against change) ->"]
  , note "model with synthetic spikes" 90 748 dimC
  , drawSelfTest env selfTest ]
  where
    s = wSim w
    g = graph 90 130 (envW env - 500) 250 0 (i2d nDays) 0 1
    tx = envW env - 370
    lastDay os = case drop (length os - 1) os of
      (p : _) -> fmtN (100 * p) 0 ++ " %  " ++ fmtN (itrPerMin 8 p (trialSec + 1)) 0 ++ " bit/min"
      [] -> "-"
    cx = 200
    cy = 590
    r = 112
    ux = 480
    arrowTo c v = let l = max 1 (hypot (ix v 0) (ix v 1) / 1.1) in Color (col c) (arrowLine 3 10 (ux, cy) (ux + 90 * d2f (ix v 0 / l), cy + 90 * d2f (ix v 1 / l)))
    g2 = graph 710 480 (max 240 (envW env - 790)) 190 0 (i2d (length lams - 1)) 0 1

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just KU -> pure (rebuild w { wDi = min (length drifts - 1) (wDi w + 1) })
  Just KD -> pure (rebuild w { wDi = max 0 (wDi w - 1) })
  Just KR -> pure (rebuild w { wLi = min (length lams - 1) (wLi w + 1) })
  Just KL -> pure (rebuild w { wLi = max 0 (wLi w - 1) })
  Just (KC ' ') -> pure w { wRun = not (wRun w) }
  Just (KC 'n') -> pure (rebuild w { wSeed = wSeed w + 1 })
  Just (KC 'r') -> pure world0
  Just (KC 's') -> saveSvg "closed_loop_adaptation" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 固定の復号器の成績は、何日めにでたらめ（1/8）の近くまで落ちる？
-- 2. ↓ で変化を 0° にすると、固定と適応はどちらがよい？ λ が 0.9 だと？
-- 3. 変化の速さを変えて、右下のグラフで一番よい λ がどう動くか見よう
-- 4. ★ rlsStep に渡す d（本当の意図）を、復号した向き dirVec (pickDir va) に変えると？（自分の答えを正解とみなす）

-- ---- 自己テスト（合成した信号だけを使う）
selfTest :: [(String, Bool)]
selfTest =
  [ ("信号が変わると（1 日 15°、後半 10 日）、適応の誤り（" ++ pct (1 - rAda r) ++ " %）は固定（" ++ pct (1 - rFix r) ++ " %）の半分より少ない", 1 - rAda r < 0.5 * (1 - rFix r) && rAda r > 0.6)
  , ("信号が変わらなければ、固定のままでもよく当たる（固定 " ++ pct (rFix z) ++ " %、忘れない適応 " ++ pct (rAda z) ++ " %）", rFix z > 0.75 && rAda z >= rFix z - 0.05)
  , ("λ = 1 の逐次の更新は、全部のデータをまとめて解いた答え（リッジ 1）と同じ（1e-9 以内）", and (zipWith (\a b -> near a b 1e-9) (concatMap U.toList online) (concatMap U.toList (fitLinear xs ys 1))) && length online == 2)
  , ("速く変わるとき（1 日 40°）は、忘れない（" ++ pct (rAda c) ++ " %）より忘れる（λ = 0.95、" ++ pct (rAda a') ++ " %）ほうがよい", rAda a' > rAda c + 0.1)
  , ("向きの丸め：8 方向の矢印は自分の番号に、間の 20° 以内のずれも同じ番号に", and [ pickDir (dirVec k) == k && pickDir (U.fromList [cos t, sin t]) == k | k <- [0 .. 7], let t = 2 * pi * i2d k / 8 + 0.34 ])
  , ("同じ種なら同じ成績、ちがう種なら別の記録", oks r == oks (runAll 71 15 0.98 20) && ths r /= ths a') ]
  where
    pct v = fmtN (100 * v) 0
    r = runAll 71 15 0.98 20
    z = runAll 72 0 1 10
    a' = runAll 74 40 0.95 16
    c = runAll 74 40 1 16
    dat = withSeed 73 (timesR 40 (do { x <- randnV 6; e1 <- randn; e2 <- randn; pure (x, U.fromList [ix x 0 - 2 * ix x 3 + 0.1 * e1, ix x 1 + 0.1 * e2]) }))
    xs = map fst dat
    ys = map snd dat
    zeroW = replicate 2 (U.replicate 6 0)
    eye = [ U.generate 6 (\j -> if i == j then 1 else 0) | i <- [0 .. 5] ]
    online = fst (foldl' (\wp (x, y) -> rlsStep 1 wp x y) (zeroW, eye) dat)
    oks v = intHash [U.fromList (sOkA (rSim v))]
    ths v = intHash [U.fromList (map cTh (sCells (rSim v)))]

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

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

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

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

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

randn :: R Double                             -- 標準正規乱数
randn = R (\s -> (gaussAt s 0, s + 2 * rngStep))

randnV :: Int -> R (U.Vector Double)          -- 標準正規乱数を n 個
randnV n = R (\s -> (U.generate n (gaussAt s), s + 2 * fromIntegral n * rngStep))

rndRange :: Double -> Double -> R Double      -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd

rndInt :: Int -> R Int                        -- 0〜n−1 の整数
rndInt n = fmap (\u -> min (n - 1) (floorI (u * i2d n))) rnd

timesR :: Int -> R a -> R [a]                 -- n 回くり返して結果を順に集める
timesR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else m >>= \x -> x `seq` go (k - 1) (x : acc)

runSeed :: Word32 -> R a -> (a, Word32)       -- 状態 s から続けて引き、結果と次の状態
runSeed s m = runR m s

-- ---- 統計の小さな道具
vecDot :: Vec -> Vec -> Double
vecDot a b = U.foldl' (+) 0 (U.zipWith (*) a b)

-- ---- 小さな線形代数（行列は「行の列」のリスト）
type Mat = [Vec]

matT :: Mat -> Mat
matT a = [ U.fromList [ ix r j | r <- a ] | j <- [0 .. maximum (0 : map U.length a) - 1] ]

matVec :: Mat -> Vec -> Vec
matVec a x = U.fromList [ vecDot r x | r <- a ]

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

-- 対称行列の固有値と固有ベクトル（ヤコビ法）。固有値は大きい順
symEig :: Mat -> [(Double, Vec)]
symEig a0 = sortBy (\p q -> compare (fst q) (fst p)) [ (af U.! (i * n + i), U.generate n (\r -> vf U.! (r * n + i))) | i <- [0 .. n - 1] ]
  where
    n = length a0
    (af, vf) = runST $ do
      a <- U.thaw (U.concat a0)
      v <- U.thaw (U.generate (n * n) (\k -> if k `div` n == k `mod` n then 1 else 0))
      let sweep k = when (k > 0) $ do
            m <- U.freeze a
            let off = sum' [ sq (m U.! (i * n + j)) | i <- [0 .. n - 1], j <- [i + 1 .. n - 1] ]
            when (off >= 1e-26) $ do
              forM_ [ (p, q) | p <- [0 .. n - 1], q <- [p + 1 .. n - 1] ] (turn a v)
              sweep (k - 1 :: Int)
      sweep 60
      (,) <$> U.freeze a <*> U.freeze v
    -- p 番目と q 番目の軸の面の中で回して、a[p][q] を 0 にする
    turn :: M.STVector s Double -> M.STVector s Double -> (Int, Int) -> ST s ()
    turn a v (p, q) = do
      pq <- M.read a (p * n + q)
      when (abs pq >= 1e-300) $ do
        pp <- M.read a (p * n + p)
        qq <- M.read a (q * n + q)
        let th = (qq - pp) / (2 * pq)
            t = (if th >= 0 then 1 else -1) / (abs th + sqrt (th * th + 1))
            c = 1 / sqrt (t * t + 1)
            s = t * c
            rot m i j = do
              x <- M.read m i
              y <- M.read m j
              M.write m i (c * x - s * y)
              M.write m j (s * x + c * y)
        forM_ [0 .. n - 1] (\k -> rot a (k * n + p) (k * n + q))
        forM_ [0 .. n - 1] (\k -> rot a (p * n + k) (q * n + k))
        forM_ [0 .. n - 1] (\k -> rot v (k * n + p) (k * n + q))
matInv :: Mat -> Mat                          -- 逆行列（1 列ずつ連立方程式を解く）
matInv a = matT [ orZero n (solveLin a (U.generate n (\i -> if i == j then 1 else 0))) | j <- [0 .. n - 1] ]
  where n = length a

orZero :: Int -> Maybe Vec -> Vec             -- 解けなかったら 0 の列
orZero n = maybe (U.replicate n 0) id

-- Σ s·v（長さ n の列を、何倍かして足す）
sumScaled :: Int -> [(Double, Vec)] -> Vec
sumScaled n = foldl' (\acc (s, v) -> U.zipWith (\p q -> p + s * q) acc v) (U.replicate n 0)

-- 線形回帰：ys の各列 ≈ xs·w（リッジ lam つき正規方程式）。返り値は [出力の番号][入力の番号]
fitLinear :: [Vec] -> [Vec] -> Double -> Mat
fitLinear xs ys lam = [ orZero n (solveLin a (U.fromList [ ix r k | r <- b ])) | k <- [0 .. m - 1] ]
  where
    n = U.length (headOr U.empty xs)
    m = U.length (headOr U.empty ys)
    a = [ U.imap (\j v -> if i == j then v + lam else v) (sumScaled n [ (ix x i, x) | x <- xs ]) | i <- [0 .. n - 1] ]
    b = [ sumScaled m [ (ix x i, y) | (x, y) <- zip xs ys ] | i <- [0 .. n - 1] ]

-- ---- 情報転送率（ウォルポーの式）：N 個から 1 つを選ぶとき、正答率 P の 1 回の選択が運ぶ情報 [ビット]
-- B = log2 N + P·log2 P + (1 − P)·log2((1 − P)/(N − 1))　（どの選択肢も同じ確率で選ばれ、まちがいも残りに均等、という仮定）
itrBits :: Int -> Double -> Double
itrBits n p
  | n < 2 || not (p > 1 / i2d n) = 0          -- でたらめ（P = 1/N）以下は 0 とみなす（式そのものは、P が 1/N より下がるとまた増える）
  | p >= 1 = log2 (i2d n)                     -- 0·log 0 = 0 とみなす
  | otherwise = log2 (i2d n) + p * log2 p + (1 - p) * log2 ((1 - p) / (i2d n - 1))

log2 :: Double -> Double
log2 v = log v / log 2

itrPerMin :: Int -> Double -> Double -> Double   -- 1 回に sec 秒かかるときの [ビット/分]
itrPerMin n p sec = if sec > 0 then itrBits n p * 60 / sec else 0

-- ---- 向きの好みをもつ細胞の集団（模型）：発火率 = 基準 + 深さ × |v| × cos(動きの向き − 好みの向き)、発火の数はポアソン分布
fBase, fMod :: Double                         -- 基準の発火率と、向きによる変化の大きさ [スパイク/秒]（|v| = 1 のとき）
fBase = 20
fMod = 16

poissonW :: Double -> Word32 -> (Double, Word32)
poissonW lam s0
  | not (lam > 0) = (0, s0)
  | lam > 30 = let (a, !s1) = poissonW (lam / 2) s0
                   (b, !s2) = poissonW (lam / 2) s1
                   !c = a + b
               in (c, s2)
  | otherwise = go 0 (uniAt s0 0) (s0 + rngStep)
  where
    l = exp (negate lam)
    go !k !p !s = if p > l then go (k + 1) (p * uniAt s 0) (s + rngStep) else (k, s)

data Cell = Cell { cTh, cGn, cCos, cSin :: !Double }   -- 好みの向き θ、個性（変化の大きさの倍率）、cos θ と sin θ

mkCell :: Double -> Double -> Cell
mkCell th gn = Cell th gn (cos th) (sin th)

cellsNew :: Int -> R [Cell]
cellsNew m = timesR m (do { u <- rnd; g <- rndRange 0.7 1.3; pure (mkCell (2 * pi * u) g) })

cellHz :: Cell -> Double -> Double -> Double  -- 速度 (vx, vy) のときの発火率
cellHz c vx vy = max 0 (fBase + fMod * cGn c * (vx * cCos c + vy * cSin c))

-- dt 秒のあいだの発火の数（細胞の順に引く）
cellCounts :: [Cell] -> Double -> Double -> Double -> R Vec
cellCounts cs vx vy dt = R (go cs [])
  where go rest acc !s = case rest of
          [] -> let !v = U.fromList (reverse acc) in (v, s)
          (c : more) -> let (!k, !s') = poissonW (cellHz c vx vy * dt) s in go more (k : acc) s'

normRates :: Double -> Vec -> Vec             -- 発火の数 → 基準からのずれ（だいたい −1〜1）
normRates dt = U.map (\c -> (c / dt - fBase) / fMod)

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

-- 矢印（太さ sw、先の大きさ hs）
arrowLine :: Float -> Float -> (Float, Float) -> (Float, Float) -> Picture
arrowLine sw hs (x1, y1) (x2, y2)
  | not (l > 0.5) = Blank
  | otherwise = Pictures [ lineW sw (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
                         , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ]
  where
    l = dist2 (x1, y1) (x2, y2)
    ux = (x2 - x1) / l
    uy = (y2 - y1) / l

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
