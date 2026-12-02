-- ============================================
-- 71-12 成功率をどう測るか ─ 「10 回中 8 回成功」は本当に 80%？
-- ロボットの試行を n 回くり返す実験を何度も行い、成功の割合 p_hat がどれだけばらつくかを見る。
-- ウィルソンの信頼区間（95%）：p_hat のまわりに、本当の成功率がたぶん入る範囲をつける。2 つの方法をくらべるには何回試すべきか
-- 操作：← → 本当の成功率 p / ↑↓ 1 回の実験の試行数 n / W ふつうの区間（ワルド）も表示 / スペース 止める / R やり直し
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortBy)
import qualified Data.Sequence as Seq
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

z95 :: Double
z95 = 1.959963984540054                       -- 95% の z（標準正規分布）

nsList :: [Int]
nsList = [5, 10, 20, 50, 100, 200]            -- ★ 1 回の実験の試行数の候補

cmpA, cmpB :: Double
cmpA = 0.7                                    -- ★ くらべる 2 つの方法の本当の成功率
cmpB = 0.8

cmpNs :: [Int]
cmpNs = [10, 20, 50, 100, 200, 400]

-- 1 回の実験：n 回中 k 回成功、ウィルソンの区間、ワルドの区間
data Ex = Ex { eK, eN :: !Int, eWi, eWa :: !(Double, Double) }

data World = World
  { wP      :: !Double                        -- 本当の成功率
  , wNIx    :: !Int
  , wWald   :: !Bool
  , wRun    :: !Bool
  , wExps   :: Seq.Seq Ex                     -- 最近 400 回の実験
  , wTally  :: !(Int, Int, Int)               -- (実験の数, ウィルソンがふくんだ数, ワルドがふくんだ数)
  , wCmp    :: [Double]
  , wRng    :: !Rng
  , wFrame  :: !Int
  , wTest   :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "71-12 Success rate and confidence intervals" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      let w = world0 { wTest = selfTest }
      sum (wCmp w) `seq` pure w
  , skStep  = step
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = restart (World 0.8 1 False True Seq.empty (0, 0, 0) [ sepProb m cmpA cmpB | m <- cmpNs ] (rngOf 712) 0 [])

restart :: World -> World
restart w = w { wExps = Seq.empty, wTally = (0, 0, 0) }

curN :: World -> Int
curN w = at' nsList (wNIx w) 10

-- ★ ウィルソンの区間：中心 (p_hat + z²/2n) / (1 + z²/n)、半幅 z √(p_hat(1 − p_hat)/n + z²/4n²) / (1 + z²/n)
wilson :: Int -> Int -> (Double, Double)
wilson k n0 =
  let n = i2d n0
      ph = i2d k / n
      z2 = z95 * z95
      den = 1 + z2 / n
      c = (ph + z2 / (2 * n)) / den
      h = (z95 * sqrt ((ph * (1 - ph)) / n + z2 / (4 * n * n))) / den
  in (max 0 (c - h), min 1 (c + h))

-- ふつうの区間（p_hat ± z√(p_hat(1−p_hat)/n)）
wald :: Int -> Int -> (Double, Double)
wald k n0 = let n = i2d n0
                ph = i2d k / n
                h = z95 * sqrt ((ph * (1 - ph)) / n)
            in (max 0 (ph - h), min 1 (ph + h))

-- 二項分布 P(k 回成功)、k = 0..n（対数で計算して桁あふれを防ぐ）
binomPmf :: Int -> Double -> [Double]
binomPmf n p = go 0 0
  where
    go k !lc
      | k > n = []
      | otherwise =
          let lc' = if k > 0 then lc + (log (i2d (n - k + 1)) - log (i2d k)) else lc
              v = exp (lc' + (if k > 0 then i2d k * log p else 0) + (if k < n then i2d (n - k) * log (1 - p) else 0))
          in v : go (k + 1) lc'

-- 区間が本当の p を含む確率（ちょうど計算）
coverage :: Int -> Double -> (Int -> Int -> (Double, Double)) -> Double
coverage n p fn = foldl' (\c (k, pk) -> let (lo, hi) = fn k n in if lo <= p && p <= hi then c + pk else c) 0 (zip [0 ..] (binomPmf n p))

-- ★ A と B を n 回ずつ試したとき、「B の区間の下 > A の区間の上」と言える確率（ちょうど計算）
sepProb :: Int -> Double -> Double -> Double
sepProb n pa pb =
  let ma = U.fromList (binomPmf n pa)
      mb = U.fromList (binomPmf n pb)
      ua = U.generate (n + 1) (\k -> snd (wilson k n))
      lb = U.generate (n + 1) (\k -> fst (wilson k n))
      goI !s i | i > n = s
               | otherwise = goI (goJ s i 0) (i + 1)
      goJ !s i j | j > n = s
                 | lb U.! j > ua U.! i = goJ (s + (ma U.! i) * (mb U.! j)) i (j + 1)
                 | otherwise = goJ s i (j + 1)
  in goI 0 0

-- 1 回の実験：n 回ためして、成功を数える
runExperiment :: World -> World
runExperiment w =
  let n = curN w
      p = wP w
      (k, g') = runWith (wRng w) (foldlR (\c _ -> do u <- rnd; pure (if u < p then c + 1 else c)) (0 :: Int) [1 .. n])
      wi = wilson k n
      wa = wald k n
      ex = wExps w Seq.|> Ex k n wi wa
      (tn, twi, twa) = wTally w
      inside (lo, hi) = lo <= p && p <= hi
  in w { wRng = g', wExps = if Seq.length ex > 400 then Seq.drop 1 ex else ex
       , wTally = (tn + 1, twi + (if inside wi then 1 else 0), twa + (if inside wa then 1 else 0)) }

step :: Env -> Float -> World -> IO World
step _ _ w0 = let w = w0 { wFrame = wFrame w0 + 1 }
              in pure (if wRun w && wFrame w `mod` 6 == 0 then runExperiment w else w)

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Success rate: k successes in n trials - what is the true rate?"
      ("Left/Right true rate p = " ++ fmtN p 2 ++ "   Up/Down trials per experiment n = " ++ show n ++ "   W Wald interval too " ++ (if wWald w then "ON" else "OFF") ++ "   Space " ++ (if wRun w then "pause" else "resume") ++ "   R restart")
  -- ---- 区間の束（最近 30 回の実験）
  , note "Recent experiments (1 row = n trials). Line = Wilson 95 %," lx ly0 ink 14
  , note "dot = p_hat = k/n" lx (ly0 + 18) ink 14
  , Color (col linec) (Pictures [ lineW 1 (xOf v, ly + 10) (xOf v, ly + 14 + rows * rh) | i <- [0 .. 10 :: Int], let v = i2d i / 10 ])
  , Pictures [ sayT (fmtN v 1) (xOf v) (ly + 18 + rows * rh) 14 (col dimc) True | i <- [0 .. 5 :: Int], let v = i2d i * 0.2 ]
  , Color (col ink) (lineW 2 (xOf p, ly + 6) (xOf p, ly + 16 + rows * rh))
  , Pictures [ let y = ly + 18 + i2f i * rh
                   ok = fst (eWi e) <= p && p <= snd (eWi e)
               in Pictures [ if wWald w then Color (colA 140 plum) (lineW 2 (xOf (fst (eWa e)), y + 4) (xOf (snd (eWa e)), y + 4)) else Blank
                           , Color (col (if ok then teal else crim)) (lineW 3 (xOf (fst (eWi e)), y) (xOf (snd (eWi e)), y))
                           , Color (col ink) (circleAt (xOf (i2d (eK e) / i2d (eN e))) y 6) ]
             | (i, e) <- zip [0 :: Int ..] recent ]
  , case Seq.viewr (wExps w) of
      _ Seq.:> e -> note ("Now: " ++ show (eK e) ++ " of " ++ show (eN e) ++ " succeeded -> p_hat = " ++ fmtN (i2d (eK e) / i2d (eN e)) 2 ++ ", Wilson [" ++ fmtN (fst (eWi e)) 3 ++ ", " ++ fmtN (snd (eWi e)) 3 ++ "]") lx ty ink 15
      Seq.EmptyR -> Blank
  , note ("Contains the true p: Wilson " ++ pct twi ++ " %" ++ (if wWald w then ", Wald " ++ pct twa ++ " %" else "")) lx (ty + 24) teal 14
  , note ("(" ++ show tn ++ " experiments; the goal is 95 %)") lx (ty + 44) teal 14
  , note ("Exact: Wilson " ++ fmtN (100 * coverage n p wilson) 1 ++ " %, Wald " ++ fmtN (100 * coverage n p wald) 1 ++ " %") lx (ty + 68) dimc 14
  , note "(with small n, Wald does not reach 95 %)" lx (ty + 88) dimc 14
  -- ---- p_hat のヒストグラムと二項分布
  , plotAxes g "successes k" "share of k: bars = experiments, dots = binomial (exact)" [0, i2d (jsRound (i2d n / 2)), i2d n] [0, roundTo2 top]
  , Pictures [ let bw = max 1 (gw g / i2f (n + 1) - 1)
                   h = f2 (c / tot / top) * gh g
               in Pictures [ Color (colA 160 steel) (rectTL (gX g (i2d k) - bw / 2) (gy g + gh g - h) bw h)
                           , Color (col orng) (circleAt (gX g (i2d k)) (gY g pk) (min 8 (3 + 200 / i2f n))) ]
             | (k, pk, c) <- zip3 [0 :: Int ..] pm counts ]
  -- ---- 2 つの方法をくらべる
  , note ("Method A (true " ++ jsNum cmpA ++ ") and method B (true " ++ jsNum cmpB ++ "), n trials each:") hx cy ink 14
  , note "chance that B's interval is fully above A's (exact)" hx (cy + 20) ink 14
  , Pictures [ let y = cy + 36 + i2f i * 28
               in Pictures [ Color (col panelc) (rectTL (hx + 90) y (hw - 160) 20)
                           , Color (col orng) (rectTL (hx + 90) y ((hw - 160) * f2 v) 20)
                           , note ("n = " ++ show m) hx (y + 15) ink 14
                           , note (fmtN (100 * v) 0 ++ " %") (hx + hw - 60) (y + 15) ink 14 ]
             | (i, m, v) <- zip3 [0 :: Int ..] cmpNs (wCmp w) ]
  , note "With 10 each, two different methods are hard to tell apart" hx (cy + 36 + i2f (length cmpNs) * 28 + 14) dimc 14
  , drawSelfTest env (wTest w) ]
  where
    p = wP w
    n = curN w
    lx = 40
    gwL = envW env * 0.46
    ly0 = 110
    ly = ly0 + 18
    rows = 30
    rh = min 16 ((envH env - 350) / rows)
    xOf v = lx + f2 v * gwL
    recent = let es = foldr (:) [] (wExps w) in drop (length es - 30) es
    ty = ly + 56 + rows * rh
    (tn, twi, twa) = wTally w
    pct c = if tn > 0 then fmtN ((100 * i2d c) / i2d tn) 1 else "-"
    hx = envW env * 0.55
    hw = envW env - hx - 40
    pm = binomPmf n p
    counts = U.toList (U.accum (+) (U.replicate (n + 1) (0 :: Double)) [ (eK e, 1) | e <- foldr (:) [] (wExps w), eN e == n, eK e >= 0, eK e <= n ])
    tot0 = sumOf counts
    tot = if tot0 == 0 then 1 else tot0
    top = foldl' maxN 0 (pm ++ map (/ tot) counts) * 1.1
    g = G (hx + 20) 120 (hw - 20) (envH env * 0.3) (-0.5) (i2d n + 0.5) 0 top
    cy = gy g + gh g + 80
    roundTo2 v = fromIntegral (jsRound (v * 100)) / 100

event :: Env -> Event -> World -> IO World
event _ ev w = pure $ case ev of
  EventKey (SpecialKey KeyRight) Down _ _ -> restart w { wP = min 0.99 (i2d (jsRound ((wP w + 0.05) * 100)) / 100) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> restart w { wP = max 0.01 (i2d (jsRound ((wP w - 0.05) * 100)) / 100) }
  EventKey (SpecialKey KeyUp) Down _ _ -> restart w { wNIx = min (length nsList - 1) (wNIx w + 1) }
  EventKey (SpecialKey KeyDown) Down _ _ -> restart w { wNIx = max 0 (wNIx w - 1) }
  EventKey (SpecialKey KeySpace) Down _ _ -> w { wRun = not (wRun w) }
  EventKey (Char c) Down _ _
    | c == 'w' || c == 'W' -> w { wWald = not (wWald w) }
    | c == 'r' || c == 'R' -> restart w
  _ -> w

-- ---------- やってみよう ----------
-- 1. n = 10、p = 0.8 で実験を続けよう。p_hat が 0.6 や 1.0 になることは何回ある？
-- 2. W でワルドの区間も出し、p = 0.95、n = 10 にしてみよう。10 回とも成功したときのワルドの区間は？
-- 3. ↑ で n を 100 にすると、区間の幅はどのくらい細くなる？（だいたい 1/√n）
-- 4. 自分のロボットの改良が「本当に良くなった」と言うには何回ためす？ 右下の表から考えよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("ウィルソンの区間は p_hat をふくむ（n ≤ 50 の全部の k）", okC)
  , ("区間はいつも [0, 1] の中で、幅は正（0 回成功・全部成功でも）", okB)
  , ("同じ p_hat = 0.8 なら、n が増えるほど区間は細い（" ++ joinGt [ fmtN (wd x) 3 | x <- [w1, w2, w3, w4] ] ++ "）", wd w1 > wd w2 && wd w2 > wd w3 && wd w3 > wd w4)
  , ("8/10 の区間 [" ++ fmtN (fst w1) 4 ++ ", " ++ fmtN (snd w1) 4 ++ "] = 2 次方程式 (p_hat − p)² = z² p(1 − p)/n の 2 つの解", near (fst w1) ((-b - disc) / (2 * a)) 1e-12 && near (snd w1) ((-b + disc) / (2 * a)) 1e-12)
  , ("二項分布の確率の合計 = 1（n = 10, 200）", near (sumOf (binomPmf 10 0.8)) 1 1e-12 && near (sumOf (binomPmf 200 0.3)) 1 1e-10)
  , ("10 回とも成功：ワルドの区間は幅 0（[1, 1]）になってしまうが、ウィルソンは [" ++ fmtN (fst (wilson 10 10)) 3 ++ ", 1]", fst wa == 1 && snd wa == 1 && fst (wilson 10 10) < 0.75)
  , ("ちょうど計算した「ふくむ確率」：ウィルソン（n = 20, p = 0.5）" ++ fmtN (100 * cw) 1 ++ " % ≥ 90 %、ワルド（n = 10, p = 0.9）は " ++ fmtN (100 * cwa) 1 ++ " % < 90 %", cw >= 0.9 && cwa < 0.9)
  , ("2 つの方法の見分けやすさは n とともに増える", sepProb 10 cmpA cmpB < sepProb 100 cmpA cmpB && sepProb 100 cmpA cmpB < sepProb 400 cmpA cmpB) ]
  where
    pairs = [ (k, n) | n <- [1 .. 50], k <- [0 .. n] ]
    okC = and [ lo <= i2d k / i2d n + 1e-12 && i2d k / i2d n <= hi + 1e-12 | (k, n) <- pairs, let (lo, hi) = wilson k n ]
    okB = and [ lo >= 0 && hi <= 1 && lo < hi | (k, n) <- pairs, let (lo, hi) = wilson k n ]
    w1 = wilson 8 10
    w2 = wilson 16 20
    w3 = wilson 80 100
    w4 = wilson 800 1000
    wd (lo, hi) = hi - lo
    joinGt xs = case xs of
      [] -> ""
      (x : rest) -> x ++ concatMap (" > " ++) rest
    ph = 0.8
    nn = 10
    z2 = z95 * z95
    a = 1 + z2 / nn
    b = negate (2 * ph + z2 / nn)
    c = ph * ph
    disc = sqrt (b * b - 4 * a * c)
    wa = wald 10 10
    cw = coverage 20 0.5 wilson
    cwa = coverage 10 0.9 wald

-- ==================================================
-- ここから下は「フィジカル AI の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（工房の朝：明るい灰色の作業台、信号のオレンジ = 行動・命令、鋼の青 = 知覚・センサ）
type RGB = (Float, Float, Float)

bgc, ink, orng, steel, teal, plum, gold, crim, dimc, panelc, linec, okc :: RGB
bgc = (236, 233, 227)                         -- 背景（あたたかい明るい灰色）
ink = (34, 36, 42)                            -- 文字（濃い墨色）
orng = (226, 100, 28)                         -- 信号のオレンジ（行動・命令）
steel = (44, 98, 150)                         -- 鋼の青（知覚・センサ）
teal = (20, 130, 112)
plum = (132, 72, 156)
gold = (184, 134, 10)
crim = (200, 50, 60)
dimc = (112, 108, 102)
panelc = (224, 220, 212)
linec = (184, 178, 168)
okc = (34, 136, 70)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- clampv(v, a, b)：はさむ（NaN なら a に戻す）
clampv :: Double -> Double -> Double -> Double
clampv v a b = if v < a then a else if v > b then b else if isNaN v then a else v

clampF' :: Float -> Float -> Float -> Float
clampF' v a b = if v < a then a else if v > b then b else if isNaN v then a else v

sumOf :: [Double] -> Double                   -- 左から順に足す（JavaScript の for と同じ順番）
sumOf = foldl' (+) 0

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

-- 角度を −π〜π に（p5.js 版の wrapPi と同じ計算）
wrapPi :: Double -> Double
wrapPi a = let m = jsMod (a + pi) (2 * pi)
               m' = if m < 0 then m + 2 * pi else m
           in m' - pi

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

maxOr :: Ord a => a -> [a] -> a
maxOr d xs = if null xs then d else maximum xs

minOr :: Ord a => a -> [a] -> a
minOr d xs = if null xs then d else minimum xs

-- リストの i 番目を f で変える
modifyAt :: Int -> (a -> a) -> [a] -> [a]
modifyAt i f xs = [if k == i then f x else x | (k, x) <- zip [0 ..] xs]

setAt :: Int -> a -> [a] -> [a]
setAt i v = modifyAt i (const v)

-- 長さ n までに（古いものから捨てる。p5.js 版の push → shift）
pushCap :: Int -> a -> [a] -> [a]
pushCap n v xs = let ys = xs ++ [v] in if length ys > n then drop (length ys - n) ys else ys

zip4' :: [a] -> [b] -> [c] -> [d] -> [(a, b, c, d)]
zip4' (a : as) (b : bs) (c : cs) (d : ds) = (a, b, c, d) : zip4' as bs cs ds
zip4' _ _ _ _ = []

zipWith4' :: (a -> b -> c -> d -> e) -> [a] -> [b] -> [c] -> [d] -> [e]
zipWith4' f as bs cs ds = [ f a b c d | (a, b, c, d) <- zip4' as bs cs ds ]

forceL :: [Double] -> [Double]
forceL xs = foldl' (flip seq) () xs `seq` xs

-- 最初にいちばん大きい値の番号（同点なら小さい番号）
argMax :: [Double] -> Int
argMax xs = fst (foldl' (\(bi, bv) (i, v) -> if v > bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))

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

-- v.toFixed(d) そのまま（−0.0000 も残す）
toFixed :: Double -> Int -> String
toFixed v d
  | not (isFin v) = jsNum v
  | otherwise = (if v < 0 then "-" else "") ++ fixedDigits (floor (toRational (abs v) * 10 ^ d + 1 / 2)) d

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

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\(Rng s) -> let a = s + 0x6d2b79f5 in (rndOut a, Rng a))

rndInt :: Int -> Int -> R Int                 -- a〜b の整数
rndInt a b = do u <- rnd; pure (a + floor (u * i2d (b - a + 1)))

-- 標準正規分布（ボックス-ミュラー、u = 1 − rnd() なので log(0) にならない）
randn :: R Double
randn = do
  u0 <- rnd
  v <- rnd
  let u = 1 - u0
  pure (sqrt (-2 * log u) * cos (2 * pi * v))

-- 確率 p !! i で i を返す（rnd() を 1 回だけ引く）
sampleFrom :: [Double] -> R Int
sampleFrom p = do
  u0 <- rnd
  let u = u0 * sumOf p
      go _ _ [] = length p - 1
      go i c (v : vs) = let c' = c + v in if u < c' then i else go (i + 1) c' vs
  pure (go 0 0 p)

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
  [ Color (col linec) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , Pictures [ sayT (precN 4 v) (gX g v) (gy g + gh g + 4) 14 (col dimc) True | v <- xt ]
  , Pictures [ sayRM (precN 4 v) (gx g - 5) (gY g v) 14 (col dimc) | v <- yt ]
  , sayR xl (gx g + gw g) (gy g + gh g + 34) 14 (col ink)
  , say yl (gx g) (gy g - 8) 14 (col ink) ]

-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> thickPath w pts
  _ -> Blank

-- arr !! i を x = i に。長いときは間引いて 600 点まで
drawCurve :: G -> [Double] -> RGB -> Float -> Picture
drawCurve g arr c sw = drawCurveX g arr c sw i2d

-- arr !! i を x = xOf i に
drawCurveX :: G -> [Double] -> RGB -> Float -> (Int -> Double) -> Picture
drawCurveX g arr c sw xOf =
  let n = length arr
      stride = max 1 ((n + 599) `div` 600)
      pts = [ (gX g (xOf i), gY g v) | (i, v) <- zip [0 ..] arr, i `mod` stride == 0, isFin v ]
  in Color (col c) (polyline sw pts)

-- 凡例：items = [(色, 名前)]
legend :: Float -> Float -> [(RGB, String)] -> Picture
legend x y items = Pictures [ Pictures [ Color (col c) (rectTL x (yy - 5) 16 10), sayLM s (x + 22) yy 14 (col ink) ] | (k, (c, s)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]

-- 矢印（太さ sw、頭の大きさ hs）
arrowLine :: Float -> Color -> (Float, Float) -> (Float, Float) -> Float -> Picture
arrowLine sw c (x1, y1) (x2, y2) hs =
  let l0 = hyp (x2 - x1) (y2 - y1)
      l = if l0 == 0 then 1 else l0
      ux = (x2 - x1) / l
      uy = (y2 - y1) / l
  in Color c (Pictures [ lineW sw (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
                       , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ])

hyp :: Float -> Float -> Float
hyp a b = sqrt (a * a + b * b)

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- 画面の文字は ASCII だけ（∞ や − などは近い ASCII に直す）
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '∞' -> "inf"; '−' -> "-"; '×' -> "x"; '≈' -> "~"; '≤' -> "<="; '≥' -> ">="; '→' -> "->"; '←' -> "<-"
          '·' -> "."; '…' -> "..."; '✓' -> "OK"; '✗' -> "x"; 'π' -> "pi"; 'α' -> "a"; 'β' -> "b"; 'θ' -> "th"
          'ω' -> "w"; 'τ' -> "tau"; 'Δ' -> "d"; '°' -> " deg"; '²' -> "^2"; 'μ' -> "mu"; '±' -> "+-"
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

-- 幅 w に収まるように単語の切れ目で折り返す（単語の間の空白の数はそのまま）
wrapText :: Float -> Float -> String -> [String]
wrapText w size s = concatMap wrapLine (lines s)
  where
    wrapLine ln = go "" (toks (dropWhile (== ' ') ln))
    -- (単語, うしろの空白)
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
frameTL wt x y w h = thickPath wt [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y - wt / 2)]

-- 太さ wt の線分
lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture
lineW = thickLine

-- 点 (x, y) が長方形 (bx, by, bw, bh) の中か（左上を含み、右下を含まない）
inBox :: (Float, Float) -> (Float, Float, Float, Float) -> Bool
inBox (mx, my) (bx, by, bw, bh) = mx >= bx && mx < bx + bw && my >= by && my < by + bh

-- パネル（p5.js 版の角の丸い長方形）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Color (col panelc) (rectTL x y w h)

-- 左上の見出しと操作の説明（説明は幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (say t 30 38 22 (col ink) : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])

-- ---- 自己テストの道具
near :: Double -> Double -> Double -> Bool
near a b tol = isFin a && abs (a - b) <= tol

noNaN :: [Double] -> Bool                     -- NaN がない（∞ はよい）
noNaN = not . any isNaN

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
drawSelfTest env rs = drawSelfTestAt (envW env - 210) (envH env - 14) rs

drawSelfTestAt :: Float -> Float -> [(String, Bool)] -> Picture
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col okc else col crim)
