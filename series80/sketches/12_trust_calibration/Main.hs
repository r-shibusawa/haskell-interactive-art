-- ============================================
-- 80-12 信頼の度合い ─ 人が仕事を「ロボットに任せるか、自分でやるか」を決める。任せるのは、ロボットへの信頼 T が自分の腕前 p_h（0.7）より高いとき。
-- T は任せた結果を見て動く：成功なら T += η_s(1 − T)、失敗なら T −= η_f·T（失敗のほうが強く効く）。仕事の難しさはいろいろで、ロボットは難しいと失敗しやすい
-- 信頼しすぎ = ロボットが人より下手な仕事まで任せる。信頼しなさすぎ = ロボットが得意な仕事も自分でやる
-- ロボットが「この仕事の成功の見込み」を示すと（下のグラフ）、人は仕事ごとに決められ、信頼が実力に近づく。どちらも同じ 300 個の仕事の列
-- 操作：↑↓ ロボットの腕前（全体を上下）/ ← → 失敗の重み η_f / H 難しい仕事を 5 つ続ける / スペース 一時停止 / R 最初から
-- ============================================
{-# LANGUAGE BangPatterns, RankNTypes #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Foldable (toList)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortBy)
import Data.Ord (comparing)
import qualified Data.Sequence as Seq
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

pH, etaS :: Double
pH = 0.7                                      -- ★ 人が自分でやったときの成功率
etaS = 0.08                                   -- ★ 成功のときの信頼の上がり方

etafs, shifts :: [Double]
etafs = [0.08, 0.16, 0.3]                     -- ★ 失敗の重み η_f の候補
shifts = [-0.15, 0, 0.1]                      -- ★ ロボットの腕前の上下

ntask, explore :: Int
ntask = 300                                   -- ★ 仕事の数
explore = 10                                  -- ★ 何回に 1 回は試しに任せてみるか

-- 1 本の列（A：示さない、B：見込みを示す）
data Run = Run { rShow :: !Bool, rT :: !Double, rHist :: Seq.Seq Double, rMarks :: Seq.Seq (Bool, Bool), rOk, rOver, rUnder, rN :: !Int }

data World = World
  { wSh, wEf  :: !Int
  , wPaused   :: !Bool
  , wRuns     :: [Run]
  , wK, wHard :: !Int
  , wTest     :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "80-12 Trust calibration" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \env _ w -> pure (step env w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = reset12 (World 1 1 False [] 0 0 [])

-- 難しさ d のときのロボットの成功率
robotP :: Double -> Double -> Double
robotP d sh = clampv (0.97 - 0.75 * d + sh) 0.02 0.99

trustUpd :: Double -> Bool -> Double -> Double -> Double
trustUpd t ok es ef = clampv (if ok then t + es * (1 - t) else t - ef * t) 0 1

-- 平均の動きが止まる T（閉じた式）
fixedPoint :: Double -> Double -> Double -> Double
fixedPoint p es ef = (p * es) / (p * es + (1 - p) * ef)

newRun :: Bool -> Run
newRun sh = Run sh 0.5 Seq.empty Seq.empty 0 0 0 0

-- 仕事 k の難しさと、成否を決める乱数（2 つの列で同じ）。hard から 5 つは難しい仕事
taskOf :: Int -> Int -> (Double, Double, Double)
taskOf hard k =
  let (d, u, uh) = withSeed (12000 + k) ((,,) <$> rnd <*> rnd <*> rnd)
  in (if hard > 0 && k >= hard && k < hard + 5 then 0.95 else d, u, uh)

runStep :: Int -> Int -> Double -> Double -> Run -> Run
runStep hard k sh ef r =
  let (d, u, uh) = taskOf hard k
      p = robotP d sh
      est = if rShow r then p else rT r
      give = est > pH || (not (rShow r) && k `mod` explore == explore - 1)
      ok = if give then u < p else uh < pH
      r1 = if give then r { rT = trustUpd (rT r) ok etaS ef, rOver = rOver r + (if p < pH then 1 else 0) }
           else r { rUnder = rUnder r + (if p > pH then 1 else 0) }
  in r1 { rOk = rOk r1 + (if ok then 1 else 0), rN = rN r1 + 1, rHist = rHist r1 Seq.|> rT r1, rMarks = rMarks r1 Seq.|> (give, ok) }

reset12 :: World -> World
reset12 w = w { wRuns = [newRun False, newRun True], wK = 0, wHard = 0 }

step :: Env -> World -> World
step env w =
  if not (wPaused w) && envFrame env `mod` 3 == 0 && wK w < ntask
    then w { wRuns = map (runStep (wHard w) (wK w) (at' shifts (wSh w) 0) (at' etafs (wEf w) 0.16)) (wRuns w), wK = wK w + 1 }
    else w

draw :: Env -> World -> Picture
draw env w = view env
  ( [ navyBoard env
    , hudTitle env "Trust calibration: over-trust, under-trust, and a robot that shows its confidence"
        "Up/Down robot skill   <- -> failure weight eta_f   H five hard tasks in a row   Space pause   R start over" ]
  ++ concat [ panel i r | (i, r) <- zip [0 :: Int ..] (wRuns w) ]
  ++ [ legend 80 712 [(amb, "human skill 0.7 (dashed)", True), (grn, "robot's average skill (dotted)", True), (sky, "trust T (A only)", False)]
     , note "Row under each plot:  o = robot succeeded   x = robot failed   | = human did it" 420 716 dimc 14
     , note ("eta_f = " ++ jsNum ef ++ "   skill shift " ++ jsNum sh ++ (if wPaused w then "   PAUSED" else "")) 420 740 dimc 14
     , drawSelfTest env (wTest w) ] )
  where
    sh = at' shifts (wSh w) 0
    ef = at' etafs (wEf w) 0.16
    avgP = foldl' (\a k -> a + robotP ((i2d k + 0.5) / 200) sh / 200) 0 [0 .. 199 :: Int]
    panel i r =
      let g = G 80 (130 + i2f i * 300) 760 200 0 (i2d ntask) 0 1
          x0 = 880
          y0 = gy g + 10
          markPic (k, (give, ok)) =
            let x = gX g (i2d k + 0.5)
                y = gy g + gh g - 10
            in if not give then Color (colA 120 dimc) (rectTL (x - 1) y 2 4)
               else if ok then Color (col grn) (circleAt x (y + 2) 4)
               else Color (col coral) (Pictures [lineW 1.5 (x - 2, y) (x + 2, y + 4), lineW 1.5 (x - 2, y + 4) (x + 2, y)])
      in [ plotAxes g "task number" (if i == 0 then "A: robot shows nothing (decide by trust T only)" else "B: robot shows its chance of success for each task") [0, 100, 200, 300] [0, 0.5, pH, 1]
         , Color (col amb) (dashLine 1.5 (gx g) (gY g pH) (gx g + gw g) (gY g pH) 6 4)
         , Color (col grn) (dashLine 1.5 (gx g) (gY g avgP) (gx g + gw g) (gY g avgP) 2 4)
         , if i == 0 then drawCurve g (toList (rHist r)) sky 2.5 else Blank
         , Pictures (map markPic (zip [0 ..] (toList (rMarks r))))
         , if i == 1 then Pictures [ let (d, _, _) = taskOf (wHard w) k
                                         p = robotP d sh
                                     in Color (colA 150 (if p > pH then grn else amb)) (circleAt (gX g (i2d k + 0.5)) (gY g p) 3)
                                   | k <- [0 .. rN r - 1] ]
           else Blank
         , panelBox x0 (y0 - 6) 360 190
         , note (if i == 0 then "A: shows nothing" else "B: shows its chance") (x0 + 14) (y0 + 20) (if i == 0 then sky else grn) 16
         , note ("tasks done well " ++ show (rOk r) ++ " / " ++ show (rN r) ++ " (" ++ fmtN (if rN r > 0 then 100 * i2d (rOk r) / i2d (rN r) else 0) 1 ++ "%)") (x0 + 14) (y0 + 50) ink 15
         , note ("over-trust (robot worse, still given) " ++ show (rOver r)) (x0 + 14) (y0 + 78) (if rOver r > 0 then amb else dimc) 14
         , note ("under-trust (robot better, not given) " ++ show (rUnder r)) (x0 + 14) (y0 + 102) (if rUnder r > 0 then amb else dimc) 14
         , if i == 0
             then Pictures [ note ("trust now T = " ++ fmtN (rT r) 3) (x0 + 14) (y0 + 132) sky 14
                           , note ("where T goes if always given = " ++ fmtN (fixedPoint avgP etaS ef) 3) (x0 + 14) (y0 + 156) dimc 14 ]
             else Pictures [ note "dots = shown chance (green > 0.7 -> give)" (x0 + 14) (y0 + 132) dimc 14
                           , note "the human can decide task by task" (x0 + 14) (y0 + 156) dimc 14 ] ]

event :: Env -> Event -> World -> IO World
event _ ev w = case ev of
  EventKey (SpecialKey KeyUp) Down _ _ -> pure (changed w { wSh = min (length shifts - 1) (wSh w + 1) })
  EventKey (SpecialKey KeyDown) Down _ _ -> pure (changed w { wSh = max 0 (wSh w - 1) })
  EventKey (SpecialKey KeyRight) Down _ _ -> pure (changed w { wEf = min (length etafs - 1) (wEf w + 1) })
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure (changed w { wEf = max 0 (wEf w - 1) })
  EventKey (SpecialKey KeySpace) Down _ _ -> pure w { wPaused = not (wPaused w) }
  EventKey (Char c) Down _ _
    | c == 'h' || c == 'H' -> pure w { wHard = wK w }
    | c == 'r' || c == 'R' -> pure (reset12 w)
  _ -> pure w
  where changed w' = if wSh w' /= wSh w || wEf w' /= wEf w then reset12 w' else w'   -- 変わったら最初から

-- ---------- やってみよう ----------
-- 1. A で、信頼が 0.7 を下まわると何が起きる？（自分でやり続けて、ロボットの結果を見なくなる）
-- 2. ↑ でロボットを上手にしても、A の信頼はすぐには上がらない。なぜ？
-- 3. η_f を大きくする（失敗を強く覚える）と、信頼の行き先（閉じた式）はどうなる？
-- 4. B では「見込み」が正しいと仮定している。見込みがいつも高めにずれていたら、どうなるだろう？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let ok1 = withSeed 1212 $ fmap snd $ foldlR (\(tv, ok) _ -> do
              u <- rnd
              es <- rnd
              ef <- rnd
              let t = trustUpd tv (u < 0.5) es ef
              pure (t, ok && t >= 0 && t <= 1)) (0.5, True) [1 .. 10000 :: Int]
      p = 0.6
      es = 0.08
      ef = 0.16
      ev = foldl' (\e _ -> e + p * es * (1 - e) - (1 - p) * ef * e) 0.3 [1 .. 5000 :: Int]   -- 平均の動き
      (ra, rb) = foldl' (\(a, b) k -> (runStep 0 k 0 0.16 a, runStep 0 k 0 0.16 b)) (newRun False, newRun True) [0 .. ntask - 1]
  in [ ("信頼 T は、どんな成否・どんな η でも 0〜1 の中（10000 回）", ok1)
     , ("平均の動きをくり返すと、閉じた式の行き先 p·η_s / (p·η_s + (1 − p)·η_f) に着く（1e-9）", near ev (fixedPoint p es ef) 1e-9)
     , ("η_s = η_f なら行き先 = ロボットの本当の成功率、η_f が大きいと低めにずれる", near (fixedPoint 0.6 0.1 0.1) 0.6 1e-12 && fixedPoint 0.6 0.1 0.3 < 0.6)
     , ("同じ 300 個の仕事：見込みを示す B は、任せすぎ・任せなさすぎが 0 で、成功の数は A 以上", rOver rb == 0 && rUnder rb == 0 && rOk rb >= rOk ra)
     , ("示さない A では、任せすぎか任せなさすぎが起きる", rOver ra + rUnder ra > 0) ]

-- ==================================================
-- ここから下は「安全の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（安全標識：濃い紺の地に白い文字、黄色 = 注意、緑 = 安全。色だけでなく形や線でも区別する）
type RGB = (Float, Float, Float)

bgc, ink, amb, grn, sky, coral, lilac, dimc, panelc, linec, gridc :: RGB
bgc = (11, 22, 40)                            -- 背景（濃い紺）
ink = (236, 240, 246)                         -- 文字（白）
amb = (255, 194, 51)                          -- 注意（黄色）
grn = (60, 203, 138)                          -- 安全（緑）
sky = (120, 186, 250)
coral = (255, 120, 100)
lilac = (190, 160, 250)
dimc = (140, 154, 176)
panelc = (20, 35, 60)
linec = (58, 78, 110)
gridc = (17, 31, 53)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- clampv(v, a, b)：はさむ（NaN なら a に戻す）
clampv :: Double -> Double -> Double -> Double
clampv v a b = if isNaN v then a else if v < a then a else if v > b then b else v

clampF' :: Float -> Float -> Float -> Float
clampF' v a b = if isNaN v then a else if v < a then a else if v > b then b else v

sumOf :: [Double] -> Double                   -- 左から順に足す（JavaScript の for と同じ順番）
sumOf = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

f2 :: Double -> Float                         -- 描くときの Float（NaN は 0）
f2 v = if isFin v then realToFrac v else 0

i2f :: Int -> Float
i2f = fromIntegral

i2d :: Int -> Double
i2d = fromIntegral

-- JavaScript の Math.round（.5 は大きいほうへ）と Math.floor
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

floorI :: Double -> Int
floorI v = if isNaN v || isInfinite v then 0 else floor (clampv v (-1e15) 1e15)

-- Math.max・Math.min と同じく NaN が混じったら NaN
maxN, minN :: Double -> Double -> Double
maxN a b = if isNaN a || isNaN b then 0 / 0 else max a b
minN a b = if isNaN a || isNaN b then 0 / 0 else min a b

-- Math.max(...a)・Math.min(...a)（NaN が混じれば NaN、空なら −∞・+∞）
maxL, minL :: [Double] -> Double
maxL = foldl' maxN (-1 / 0)
minL = foldl' minN (1 / 0)

-- Math.hypot(a, b, …)（JavaScript エンジンと同じ計算：最大で割ってから足す）
hypotJs :: [Double] -> Double
hypotJs xs
  | any isInfinite xs = 1 / 0
  | any isNaN xs = 0 / 0
  | mx == 0 = 0
  | otherwise = sqrt s * mx
  where
    mx = foldl' (\m v -> let a = abs v in if a > m then a else m) 0 xs
    (s, _) = foldl' (\(sm, c) v -> let n = abs v / mx
                                       su = n * n - c
                                       p = sm + su
                                   in (p, (p - sm) - su)) (0, 0) xs

hypot :: Double -> Double -> Double
hypot a b = hypotJs [a, b]

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

lastOr :: a -> [a] -> a
lastOr d xs = if null xs then d else last xs

-- リストの i 番目を f で変える
modifyAt :: Int -> (a -> a) -> [a] -> [a]
modifyAt i f xs = [if k == i then f x else x | (k, x) <- zip [0 ..] xs]

setAt :: Int -> a -> [a] -> [a]
setAt i v = modifyAt i (const v)

-- 長さ n までに（古いものから捨てる。p5.js 版の push → shift）
pushCap :: Int -> a -> [a] -> [a]
pushCap n v xs = let ys = xs ++ [v] in if length ys > n then drop (length ys - n) ys else ys

-- いちばん小さい値の番号（同点なら小さい番号）
argMin :: [Double] -> Int
argMin xs = fst (foldl' (\(bi, bv) (i, v) -> if v < bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))

-- 1 次元の配列の i 番目（なければ 0）
outAt :: U.Vector Double -> Int -> Double
outAt v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

vec :: [Double] -> U.Vector Double
vec = U.fromList

-- 数を書く（p5.js 版の fmtN：toFixed(d)、"-0.00" は "0.00" に。∞ は画面では inf）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "-" else "") ++ fixedDigits n d
  where n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer

fixedDigits :: Integer -> Int -> String
fixedDigits n d =
  let ds = show n
      padded = replicate (d + 1 - length ds) '0' ++ ds
      (ip, fp) = splitAt (length padded - d) padded
  in if d > 0 then ip ++ "." ++ fp else ip

-- v.toExponential(d)（例 6.7e-9）
toExpN :: Int -> Double -> String
toExpN d v
  | not (isFin v) = jsNum v
  | v == 0 = "0" ++ (if d > 0 then "." ++ replicate d '0' else "") ++ "e+0"
  | otherwise =
      let a = toRational (abs v)
          top = 10 ^ (d + 1) :: Integer
          e0 = floor (logBase 10 (abs v)) :: Int
          pick e = (floor (a / (10 ^^ (e - d)) + 1 / 2) :: Integer, e)
          (n1, e1) = let (n, e) = pick e0 in if n >= top then pick (e0 + 1) else if n < top `div` 10 then pick (e0 - 1) else (n, e)
          (n2, e2) = if n1 >= top then (n1 `div` 10, e1 + 1) else (n1, e1)
          ds = show n2
      in (if v < 0 then "-" else "") ++ take 1 ds ++ (if d > 0 then "." ++ drop 1 ds else "") ++ "e" ++ (if e2 >= 0 then "+" else "-") ++ show (abs e2)

-- JavaScript の数の書き方（String(v)：いちばん短い 10 進数）
jsNum :: Double -> String
jsNum v
  | isNaN v = "NaN"
  | isInfinite v = if v > 0 then "Infinity" else "-Infinity"
  | v == 0 = "0"
  | v < 0 = '-' : jsNum (negate v)
  | otherwise =
      let (ds0, e) = floatToDigits 10 v
          ds = concatMap show ds0
          k = length ds
      in if e >= k && e <= 21 then ds ++ replicate (e - k) '0'
         else if e > 0 && e <= 21 then take e ds ++ "." ++ drop e ds
         else if e > -6 && e <= 0 then "0." ++ replicate (negate e) '0' ++ ds
         else take 1 ds ++ (if k > 1 then "." ++ drop 1 ds else "") ++ "e" ++ (if e - 1 >= 0 then "+" else "-") ++ show (abs (e - 1))

-- +v.toPrecision(k)（有効数字 k 桁に丸めた数）と、その書き方（目盛りの数）
roundPrec :: Int -> Double -> Double
roundPrec k v
  | not (isFin v) || v == 0 = 0
  | otherwise =
      let a = toRational (abs v)
          e0 = floor (logBase 10 (abs v)) :: Int
          top = 10 ^ k :: Integer
          pick e = (floor (a / (10 ^^ (e - k + 1)) + 1 / 2) :: Integer, e)
          (n1, e1) = let (n, e) = pick e0 in if n >= top then pick (e0 + 1) else if n < top `div` 10 then pick (e0 - 1) else (n, e)
          (n2, e2) = if n1 >= top then (n1 `div` 10, e1 + 1) else (n1, e1)
          r = fromRational (fromIntegral n2 * 10 ^^ (e2 - k + 1)) :: Double
      in if v < 0 then negate r else r

precN :: Int -> Double -> String
precN k = jsNum . roundPrec k

type V2 = (Double, Double)                    -- 2 次元の点・ベクトル

-- いちばん大きい値の番号（同点なら小さい番号。p5.js 版の argMax）
argMax :: [Double] -> Int
argMax xs = fst (foldl' (\(bi, bv) (i, v) -> if v > bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))

-- JavaScript の a % b（小数でもちょうど。符号は a と同じ）
jsMod :: Double -> Double -> Double
jsMod a b
  | not (isFin a) || isNaN b || b == 0 = 0 / 0
  | isInfinite b = a
  | abs a < abs b = a
  | otherwise = let ra = toRational a
                    rb = toRational b
                    q = truncate (ra / rb) :: Integer
                in fromRational (ra - rb * fromIntegral q)

-- ---- 種つきの乱数（同じ種なら毎回同じ列 → 実験をくり返せる。p5.js 版の mulberry32 と同じ）
newtype Rng = Rng Word32

rndOut :: Word32 -> Double
rndOut a =
  let t1 = (a `xor` (a `shiftR` 15)) * (a .|. 1)
      t2 = t1 `xor` (t1 + (t1 `xor` (t1 `shiftR` 7)) * (t1 .|. 61))
  in fromIntegral (t2 `xor` (t2 `shiftR` 14)) / 4294967296

-- 乱数を順に引く計算（p5.js 版で rnd() を呼ぶ順をそのまま書ける）。状態 = いまの乱数の列
newtype R a = R { runR :: Rng -> (a, Rng) }

instance Functor R where
  fmap f (R g) = R (\s -> case g s of (a, !s') -> (f a, s'))
instance Applicative R where

  pure a = R (\s -> (a, s))
  R f <*> R g = R (\s -> case f s of (h, !s1) -> case g s1 of (a, !s2) -> (h a, s2))
instance Monad R where
  R g >>= k = R (\s -> case g s of (a, !s1) -> runR (k a) s1)

-- seedRng(s)：列を種 s から始め直す（0 なら 1）
seedRng :: Int -> R ()
seedRng s = R (\_ -> ((), rngOf s))

rngOf :: Int -> Rng
rngOf s = let w = fromIntegral s :: Word32 in Rng (if w == 0 then 1 else w)

-- 種 s から始めて結果だけ
withSeed :: Int -> R a -> a
withSeed s m = fst (runR m (rngOf s))

-- 乱数の列 g で計算して、(結果, 進んだ列)
runWith :: Rng -> R a -> (a, Rng)
runWith g m = runR m g

-- いまの列を覚えておいて、あとで戻す（p5.js 版の keep = rngState … rngState = keep）
keepRng :: R a -> R a
keepRng m = R (\s -> (fst (runR m s), s))

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\(Rng s) -> let a = s + 0x6d2b79f5 in (rndOut a, Rng a))

-- 別の用事で乱数を使うときは、今の位置を預けて、あとで戻す（p5.js 版の rngPush(s) … rngPop()）
withRngPush :: Int -> R a -> R a
withRngPush s m = R (\g -> (fst (runR m (rngOf s)), g))

rndRange :: Double -> Double -> R Double      -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd

rndInt :: Int -> R Int                        -- 0〜n−1 の整数
rndInt n = fmap (\u -> min (n - 1) (floorI (u * i2d n))) rnd

-- 標準正規分布（ボックス-ミュラー、u = 1 − rnd() なので log(0) にならない）
randn :: R Double
randn = do
  u0 <- rnd
  v <- rnd
  let u = 1 - u0
  pure (sqrt (-2 * log u) * cos (2 * pi * v))

-- n 回くり返して結果を順に集める（1 回ずつ状態を進める）
replicateR :: Int -> R a -> R [a]
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

-- 乱数を使う左たたみ込み（JavaScript の for で状態を書きかえていく計算）
foldlR :: (b -> a -> R b) -> b -> [a] -> R b
foldlR f = go
  where go !acc [] = pure acc
        go !acc (x : xs) = f acc x >>= \a -> go a xs

-- ---- グラフの道具：G { 左上 x y, 幅 w, 高さ h, x の範囲 x0〜x1, y の範囲 y0〜y1 }
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX :: G -> Double -> Float
gX g v = gx g + f2 (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g

gY :: G -> Double -> Float
gY g v = gy g + gh g - f2 (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

-- 枠と目盛り（目盛りの数は有効数字 4 桁）、x 軸と y 軸の名前
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures
  [ Color (col panelc) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Color (col linec) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , Pictures [ sayT (precN 4 v) (gX g v) (gy g + gh g + 4) 14 (col dimc) True | v <- xt ]
  , Pictures [ sayRM (precN 4 v) (gx g - 5) (gY g v) 14 (col dimc) | v <- yt ]
  , sayR xl (gx g + gw g) (gy g + gh g + 34) 14 (col ink)
  , say yl (gx g) (gy g - 8) 14 (col ink) ]

-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w。1 以下は細い線）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> if w <= 1 then Line pts else thickPath w pts
  _ -> Blank

-- arr !! i を x = xOf i に。長いときは間引いて 600 点まで
drawCurveX :: G -> [Double] -> Color -> Float -> (Int -> Double) -> Picture
drawCurveX g arr c sw xOf =
  let n = length arr
      stride = max 1 ((n + 599) `div` 600)
      pts = [ (gX g (xOf i), gY g v) | (i, v) <- zip [0 ..] arr, i `mod` stride == 0, isFin v ]
  in Color c (polyline sw pts)

-- arr !! i を x = i に
drawCurve :: G -> [Double] -> RGB -> Float -> Picture
drawCurve g arr c sw = drawCurveX g arr (col c) sw i2d

-- arr !! i を x = xs !! i に
drawCurveXs :: G -> [Double] -> [Double] -> RGB -> Float -> Picture
drawCurveXs g arr xs c sw = let xv = U.fromList xs in drawCurveX g arr (col c) sw (\i -> outAt xv i)

-- 凡例：items = [(色, 名前, 点線か)]
legend :: Float -> Float -> [(RGB, String, Bool)] -> Picture
legend x y items = Pictures
  [ Pictures [ Color (col c) (if dsh then dashLine 3 x yy (x + 18) yy 4 3 else lineW 3 (x, yy) (x + 18, yy)), sayLM s (x + 26) yy 14 (col ink) ]
  | (k, (c, s, dsh)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]

log10Safe :: Double -> Double
log10Safe v = logBase 10 (maxN 1e-12 v)

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- 紺の地にうすい方眼
navyBoard :: Env -> Picture
navyBoard env =
  let w = envW env
      h = envH env
      grid = [ Line [(x, 0), (x, h)] | k <- [0 .. floor (w / 40) :: Int], let x = i2f k * 40 ]
          ++ [ Line [(0, y), (w, y)] | k <- [0 .. floor (h / 40) :: Int], let y = i2f k * 40 ]
  in Pictures [Color (col bgc) (rectTL 0 0 w h), Color (col gridc) (Pictures grid)]

-- 線分 a–b を多角形 poly の中だけに切る（多角形はへこんでいてもよい）
clipSegPoly :: [(Float, Float)] -> (Float, Float) -> (Float, Float) -> [((Float, Float), (Float, Float))]
clipSegPoly poly (ax, ay) (bx, by) =
  let dx = bx - ax
      dy = by - ay
      edges = zip poly (drop 1 poly ++ take 1 poly)
      cut ((px, py), (qx, qy)) =
        let ex = qx - px
            ey = qy - py
            den = dx * ey - dy * ex
        in if abs den < 1e-9 then [] else
             let t = ((px - ax) * ey - (py - ay) * ex) / den
                 s = ((px - ax) * dy - (py - ay) * dx) / den
             in [t | t > 0, t < 1, s >= 0, s <= 1]
      ts = sortBy compare (0 : 1 : concatMap cut edges)
      pt t = (ax + dx * t, ay + dy * t)
  in [ (pt t0, pt t1) | (t0, t1) <- zip ts (drop 1 ts), t1 - t0 > 1e-6, insidePoly poly (pt ((t0 + t1) / 2)) ]

insidePoly :: [(Float, Float)] -> (Float, Float) -> Bool
insidePoly poly (x, y) = odd (length [ () | ((x1, y1), (x2, y2)) <- zip poly (drop 1 poly ++ take 1 poly)
                                          , (y1 > y) /= (y2 > y), x < x1 + (y - y1) * (x2 - x1) / (y2 - y1) ])

-- 黄色と紺のしま模様（立ち入り禁止の印）。しまは多角形 poly の中だけ。bx by bw bh = しまを引く範囲（外わくの長方形）
hazardPoly :: [(Float, Float)] -> Float -> Float -> Float -> Float -> Color -> Float -> Picture
hazardPoly poly x y w h c gap0 =
  let gap = if gap0 <= 0 then 16 else gap0
      ss = takeWhile (< w + h) (iterate (+ gap) (negate h))
  in Color c (Pictures [ lineW (gap * 0.45) p q | s <- ss, (p, q) <- clipSegPoly poly (x + s, y + h) (x + s + h, y) ])

-- 長方形（round なら楕円）の中を紺でぬって、しまを引く（p5.js 版の hazardRect）
hazardRect :: Float -> Float -> Float -> Float -> Color -> Float -> Bool -> Picture
hazardRect x y w h c gap rnd' =
  if not (w > 1 && h > 1) then Blank else
    let poly = if rnd' then [ (x + w / 2 + w / 2 * cos a, y + h / 2 + h / 2 * sin a) | k <- [0 .. 47 :: Int], let a = 2 * pi * i2f k / 48 ]
               else [(x, y), (x + w, y), (x + w, y + h), (x, y + h)]
    in Pictures [Color (col bgc) (Polygon poly), hazardPoly poly x y w h c gap]

-- 矢印（太さ wt、先の大きさ hs。長さ 0.5 以下なら描かない）
arrowLine :: Float -> Float -> Float -> Float -> Float -> Float -> Picture
arrowLine wt x1 y1 x2 y2 hs =
  let l = hyp (x2 - x1) (y2 - y1)
      ux = (x2 - x1) / l
      uy = (y2 - y1) / l
  in if not (l > 0.5) then Blank else
       Pictures [ lineW wt (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
                , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ]

-- 点線（太さ wt、線 on、すき間 off ピクセル）
dashLine :: Float -> Float -> Float -> Float -> Float -> Float -> Float -> Picture
dashLine wt x1 y1 x2 y2 on off =
  let l = hyp (x2 - x1) (y2 - y1)
      per = on + off
      p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)
  in if not (l > 0) || not (per > 0) then Blank else
       Pictures [ lineW wt (p s) (p (min l (s + on))) | s <- takeWhile (< l) (iterate (+ per) 0) ]

-- 点線の折れ線
dashPath :: Float -> Float -> Float -> [(Float, Float)] -> Picture
dashPath wt on off pts = Pictures [ dashLine wt x1 y1 x2 y2 on off | ((x1, y1), (x2, y2)) <- zip pts (drop 1 pts) ]

-- 画面の文字は ASCII だけ（∞ や − などは近い ASCII に直す）
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '∞' -> "inf"; '−' -> "-"; '×' -> "x"; '≈' -> "~"; '≤' -> "<="; '≥' -> ">="; '→' -> "->"; '←' -> "<-"
          '·' -> "."; '…' -> "..."; '✓' -> "OK"; '✗' -> "x"; 'π' -> "pi"; 'α' -> "alpha"; 'β' -> "beta"; 'θ' -> "theta"
          'ω' -> "omega"; 'τ' -> "tau"; 'Δ' -> "d"; '°' -> " deg"; '²' -> "^2"; '³' -> "^3"; 'μ' -> "mu"; '±' -> "+-"
          'σ' -> "s"; 'φ' -> "phi"; 'ψ' -> "psi"; 'ε' -> "eps"; 'γ' -> "gamma"; 'λ' -> "lambda"; 'η' -> "eta"
          'Σ' -> "sum "; '√' -> "sqrt"; '≠' -> "!="; '↑' -> "^"; '↓' -> "v"; '≪' -> "<<"; '⇔' -> "<->"
          _ -> [c]

-- 左下が (x, y) の文字（y は文字の下の線 = BASELINE）
say :: String -> Float -> Float -> Float -> Color -> Picture
say s x y size c = Translate x y (Scale 1 (-1) (label 0 0 size c (asciiText s)))

-- 中央揃え・右揃えの文字（y は文字の下の線）
sayC, sayR :: String -> Float -> Float -> Float -> Color -> Picture
sayC s x y size c = say s (x - textW s size / 2) y size c
sayR s x y size c = say s (x - textW s size) y size c

-- 上下も中央に（textAlign(CENTER, CENTER)）
sayM :: String -> Float -> Float -> Float -> Color -> Picture
sayM s x y size c = sayC s x (y + size * 0.4) size c

-- 左揃え・右揃えで上下は中央（textAlign(LEFT, CENTER)、(RIGHT, CENTER)）
sayLM, sayRM :: String -> Float -> Float -> Float -> Color -> Picture
sayLM s x y size c = say s x (y + size * 0.4) size c
sayRM s x y size c = sayR s x (y + size * 0.4) size c

-- 上が y の文字（textAlign(…, TOP)）。center = True なら中央揃え
sayT :: String -> Float -> Float -> Float -> Color -> Bool -> Picture
sayT s x y size c center = (if center then sayC else say) s x (y + size * 0.85) size c

-- p5.js 版の note(s, x, y, 色, 大きさ)：左揃え・BASELINE（大きさは 14 より小さくしない）
note :: String -> Float -> Float -> RGB -> Float -> Picture
note s x y c sz = say s x y (max 14 sz) (col c)

textW :: String -> Float -> Float             -- 文字の幅（だいたい）
textW s size = fromIntegral (length (asciiText s)) * size * 0.72

-- 幅 w に収まるように単語の切れ目で折り返す
wrapText :: Float -> Float -> String -> [String]
wrapText w size s = concatMap wrapLine (lines s)
  where
    wrapLine ln = go "" (toks (dropWhile (== ' ') ln))
    toks str = case break (== ' ') str of
      ("", _) -> []
      (wd, rest) -> let (sp, rest') = span (== ' ') rest in (wd, sp) : toks rest'
    go cur [] = [cur | not (null cur)]
    go cur ((wd, sp) : ts) =
      let cand = cur ++ wd
      in if null cur || textW cand size <= w then go' cand sp ts else trimR cur : go' wd sp ts
    go' cur sp ts = if null ts then [cur] else go (cur ++ sp) ts
    trimR = reverse . dropWhile (== ' ') . reverse

-- 中心 (x, y)、直径 d の円（p5.js の circle）
circleAt :: Float -> Float -> Float -> Picture
circleAt x y d = Translate x y (disc (max 0 d / 2))

-- 直径 d、太さ wt の輪
ringAt :: Float -> Float -> Float -> Float -> Picture
ringAt x y d wt = Translate x y (ring (max 0 d / 2) wt)

-- 左上が (x, y) の塗りつぶした長方形
rectTL :: Float -> Float -> Float -> Float -> Picture
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

-- 左上が (x, y) の長方形の枠（太さ wt）
frameTL :: Float -> Float -> Float -> Float -> Float -> Picture
frameTL wt x y w h = if wt <= 1 then Line [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]
                     else thickPath wt [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y - wt / 2)]

hyp :: Float -> Float -> Float
hyp a b = sqrt (a * a + b * b)

-- 太さ wt の線分（1 以下は細い線）
lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

-- パネル（p5.js 版の枠つきの長方形）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Pictures [Color (col panelc) (rectTL x y w h), Color (col linec) (frameTL 1 x y w h)]

-- 左上の見出しと操作の説明（説明は幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (say t 30 38 22 (col ink) : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])

-- ---- 自己テストの道具
near :: Double -> Double -> Double -> Bool
near a b tol = isFin a && abs (a - b) <= tol

-- 結果を端末に出す（テスト中は失敗した項目とまとめの 1 行だけ）
printSelfTest :: [(String, Bool)] -> IO ()
printSelfTest rs = do
  hSetEncoding stdout utf8
  quiet <- lookupEnv "ART_TEST"
  let shown = if quiet == Nothing then rs else filter (not . snd) rs
  mapM_ (\(nm, ok) -> putStrLn ((if ok then "OK    " else "FAIL  ") ++ nm)) shown
  putStrLn (selfTestLine rs)

selfTestLine :: [(String, Bool)] -> String
selfTestLine rs = "Self-test " ++ (if all snd rs then "OK " else "FAIL ") ++ show (length (filter snd rs)) ++ " / " ++ show (length rs)

-- 右下に小さく（p5.js 版の drawSelfTest）
drawSelfTest :: Env -> [(String, Bool)] -> Picture
drawSelfTest env rs = drawSelfTestAt (envW env - 200) (envH env - 14) rs

drawSelfTestAt :: Float -> Float -> [(String, Bool)] -> Picture
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col grn else col coral)
