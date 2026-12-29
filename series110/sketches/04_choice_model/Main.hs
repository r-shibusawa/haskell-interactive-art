-- ============================================
-- 04 選ぶ行動から価値を（多項ロジット）─ 点数は聞かない。3 つのランプから 1 つ選んでもらう記録だけから、部品の価値を見積もる。
-- 模型：それぞれのランプの「ひかれ度」= 部品の価値の合計 + その場のゆらぎ。いちばん高いものを選ぶ → 選ぶ確率 = e^(価値) ÷ Σ e^(価値)
-- 記録がいちばん起こりやすくなる価値をさがす（最尤推定。ニュートン法）。対数尤度は山が 1 つだけなので、頂上は 1 つに決まる。
-- 限界：この模型では、2 つのランプの「選ばれやすさの比」は、ほかに何が並んでいても変わらない（IIA）。そっくりなランプを足すと、これがおかしくなる。
-- M 見積もる／似たものを足す　↑↓ 記録の数　← →（足す画面）そっくりさ　スペース 別の記録　A 自動　R 最初から　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', nub, sortBy)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word32, Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

cm :: [(String, [String])]                    -- 調べる項目と種類
cm = [("shade", ["round", "flared", "drum"]), ("colour", ["cream", "brick", "ink"]), ("light", ["warm", "between", "white"])]

plantM :: [[Double]]                          -- ★ 植えた価値（この教材で決めた模型）。項目ごとの合計は 0
plantM = [[0.7, 0.1, -0.8], [0.2, 0.5, -0.7], [0.9, 0, -0.9]]

maxN :: Int                                   -- 記録の数
maxN = 1200

nSet :: [Int]
nSet = [30, 100, 300, 600, 1200]

data Choice = Choice { kDs :: [[Int]], kC :: !Int }     -- 1 回の記録：見せた 3 つのランプと、選ばれた番号

soft :: [Double] -> [Double]                  -- 価値 → 選ぶ確率
soft vs = map (/ sum' e) e
  where m = maxOf vs
        e = map (\v -> exp (v - m)) vs

-- 合成の記録：3 つの別々のランプを見せ、確率 soft(価値) で 1 つ選ぶ
makeChoices :: [[Double]] -> Int -> Int -> [Choice]
makeChoices pw n seed = withSeed seed (go n [])
  where
    go k acc | k <= 0 = pure (reverse acc)
             | otherwise = mapR (const (mapR rndInt [3, 3, 3])) [1, 2, 3 :: Int] >>= \ds ->
                 if length (nub ds) < 3 then go k acc else rnd >>= \r ->
                   let c = case soft (map (sumParts pw) ds) of { (a : b : _) -> if r < a then 0 else if r < a + b then 1 else 2; _ -> 0 }
                   in c `seq` go (k - 1) (Choice ds c : acc)

type Rec = (Vec, Int)                         -- 計算用の記録：3 つ × 6 個の 0/1（0 番の種類が基準で価値 0）と、選ばれた番号

recOf :: Choice -> Rec
recOf (Choice ds c) = (U.fromList [ if at' d k 0 == j then 1 else 0 | d <- ds, k <- [0 .. 2], j <- [1, 2] ], c)

data Slope = Slope { sLl :: !Double, sG :: !Vec, sH :: !Vec }          -- 対数尤度と、その傾き・曲がり（−2 階微分、6 × 6）

slopeOf :: [Rec] -> Vec -> Slope
slopeOf recs b = runST $ do
  g <- M.replicate 6 0
  h <- M.replicate 36 0
  let one !ll (xs, c) = do
        let v k = go 0 0 where go !i !s | i >= 6 = s
                                        | otherwise = go (i + 1) (s + U.unsafeIndex xs (6 * k + i) * U.unsafeIndex b i)
            (!v0, !v1, !v2) = (v 0, v 1, v 2)
            !m = max v0 (max v1 v2)
            (!e0, !e1, !e2) = (exp (v0 - m), exp (v1 - m), exp (v2 - m))
            !t = e0 + e1 + e2
            (!p0, !p1, !p2) = (e0 / t, e1 / t, e2 / t)
            x k i = U.unsafeIndex xs (6 * k + i)
            mean i = p0 * x 0 i + p1 * x 1 i + p2 * x 2 i
        forM_ [0 .. 5] $ \i -> do
          let !mi = mean i
          M.unsafeRead g i >>= M.unsafeWrite g i . (+ (x c i - mi))
          forM_ [0 .. i] $ \j -> M.unsafeRead h (6 * i + j) >>= M.unsafeWrite h (6 * i + j) . (+ (p0 * x 0 i * x 0 j + p1 * x 1 i * x 1 j + p2 * x 2 i * x 2 j - mi * mean j))
        pure (ll + log (if c == 0 then p0 else if c == 1 then p1 else p2))
      loop !ll rs = case rs of
        (r : rest) -> one ll r >>= \l -> loop l rest
        [] -> pure ll
  ll <- loop 0 recs
  Slope ll <$> U.freeze g <*> U.freeze h

data Mnl = Mnl { mB :: !Vec, mPw :: [[Double]], mTop :: !Slope, mIt :: !Int }

fitMnl :: [Choice] -> Mnl                     -- ニュートン法：b ← b + H⁻¹ g。上がらないときは歩幅を半分に
fitMnl rows = go 0 (U.replicate 6 0) (slopeOf recs (U.replicate 6 0))
  where
    recs = map recOf rows
    n = i2d (length rows)
    done it b s = Mnl b [ centre0 [0, ix b i, ix b (i + 1)] | i <- [0, 2, 4] ] s it
    go it b s
      | it >= 30 || U.foldl' (\m v -> max m (abs v)) 0 (sG s) < 1e-9 * n = done it b s
      | otherwise = case solveLin (mat 6 6 (\i j -> ix (sH s) (6 * max i j + min i j) + (if i == j then 1e-9 else 0))) (sG s) of
          Nothing -> done it b s
          Just d -> let half t = let { nb = U.zipWith (\v e -> clampv (v + t * e) (-8) 8) b d; ns = slopeOf recs nb } in if sLl ns < sLl s - 1e-12 && t / 2 > 1e-6 then half (t / 2) else (nb, ns)
                        (b', s') = half 1
                    in go (it + 1 :: Int) b' s'

far4 :: [[Double]] -> [[Double]] -> Double    -- 価値のずれ（2 乗平均の平方根）
far4 a b = let q = concat (zipWith (zipWith (\v u -> sq (v - u))) a b) in sqrt (sum' q / i2d (max 1 (length q)))

-- そっくりな A と A' を 1 つの「なかま」にまとめる模型。lam = 1 なら多項ロジット、0 に近いほど「同じもの」扱い
nested :: Double -> Double -> Double -> [Double]
nested vA vB lam = [a / (a + b) / 2, a / (a + b) / 2, b / (a + b)]
  where a = (2 * exp (vA / lam)) ** lam
        b = exp vB

lamp4 :: [Int] -> Lamp
lamp4 d = lampOfD [at' d 0 0, 1, at' [0, 2, 3] (at' d 1 0) 0, at' d 2 0, 1, 1]

data World = World { wMode, wN, wSeed, wPage :: !Int, wLam, wClock :: !Double, wAuto :: !Bool, wLog :: !(V.Vector Choice), wFit :: !Mnl, wTrail :: [(Int, Double)], wShow :: [[Double]] }

start4 :: World
start4 = begin4 (World 0 30 1 0 1 0 True V.empty (Mnl U.empty [] (Slope 0 U.empty U.empty) 0) [] [])

begin4 :: World -> World
begin4 w = let v = newLog 30 w in v { wShow = mPw (wFit v) }

newLog :: Int -> World -> World               -- 種 wSeed の記録を作り直して、はじめの n 回から見積もる
newLog n w = setN n w { wLog = V.fromList (makeChoices plantM maxN (400 + wSeed w)), wTrail = [] }

setN :: Int -> World -> World
setN n w = w { wN = n, wFit = f, wTrail = forceList (filter ((< n) . fst) (wTrail w) ++ [(n, far4 (mPw f) plantM)]) }
  where f = fitMnl (V.toList (V.take n (wLog w)))

main :: IO ()
main = runSketch (sketch "110-04 Choices and worth" start4)
  { skBack  = col walnutC
  , skStart = \_ -> printSelfTest selfTest >> pure start4
  , skStep  = \_ dt w -> pure (step (secs dt) w)
  , skDraw  = draw
  , skEvent = event }

step :: Double -> World -> World
step dt w0 = v { wShow = forceList [ forceList (zipWith (\s t -> s + (t - s) * follow 6 dt) r t0) | (r, t0) <- zip (wShow v) (mPw (wFit v)) ] }
  where
    w = w0 { wClock = wClock w0 + dt }
    n = wN w
    v | not (wAuto w) = w
      | wMode w == 1 = if wClock w > 14 then begin4 w { wClock = 0, wMode = 0, wSeed = wSeed w + 1 } else w { wLam = 0.02 + 0.98 * (0.5 + 0.5 * cos (wClock w * 0.7)) }
      | wClock w <= 0.32 = w
      | n < 600 = setN (min maxN (n + max 6 (jsRound (i2d n * 0.09)))) w { wClock = 0 }
      | wPage w + 1 > 12 = w { wClock = 0, wPage = 0, wMode = 1 }
      | otherwise = w { wClock = 0, wPage = wPage w + 1 }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env (if clone then "Worth from choices: what if we add a look-alike?" else "From choices to the worth of parts (multinomial logit)")
      ("M: screen (" ++ (if clone then "add a look-alike" else "estimate") ++ ")   " ++ (if clone then "left/right: similarity" else "up/down: records (" ++ show (wN w) ++ ")   space: other records") ++ "   A: auto " ++ onOff (wAuto w) ++ "   R: restart   S: save")
  , if clone then drawClone env w else drawFit env w
  , footNote env "Synthetic records of choices. The worths are our own model"
  , drawSelfTest env selfTest ]
  where clone = wMode w == 1

drawFit :: Env -> World -> Picture
drawFit env w = Pictures
  [ txt 14 inkC 32 (y - 10) ("choice no. " ++ show (wN w) ++ ": which one do you want?")
  , wallBox (32, y, w1, h) (Just (y + h - 54)) [ (put (lamp4 d) (32 + (i2f i + 0.5) * cw) (y + h - 36) (min (cw * 1.05) (h * 0.72))) { uAl = if i == c then 1 else 0.55 } | (i, d) <- zip [0 ..] ds ]
  , frameSel 3 glowC (32 + i2f c * cw + 6, y + 6, cw - 12, h - 12)
  , Pictures [ Pictures [if i == c then txtC 16 glowC (32 + (i2f i + 0.5) * cw) (y + 30) "chosen" else Blank, txtC 14 inkC (32 + (i2f i + 0.5) * cw) (y + h - 14) ("model " ++ fmtN (100 * p) 0 ++ " %")] | (i, p) <- zip [0 ..] (soft (map (sumParts (mPw f)) ds)) ]
  , boardBox (gx g) (gy g) (gw g) (gh g), txt 14 inkC (gx g) (gy g - 10) "gap from the planted worth (more records, smaller)"
  , Pictures [ txtC 14 dimC (gX g (logBase 10 (i2d n))) (gy g + gh g + 19) (show n) | n <- nSet ], txtR 14 dimC (gx g + gw g) (gy g + gh g + 38) "records"
  , txtR 14 dimC (gx g - 6) (gy g + gh g) "0", txtR 14 dimC (gx g - 6) (gy g + 12) "0.6"
  , curveXY g glowC 2.5 [ (logBase 10 (i2d n), e) | (n, e) <- wTrail w ]
  , dotAt g (col glowC) 11 (logBase 10 (i2d ln)) le, txtC 14 inkC (max (gx g + 24) (gX g (logBase 10 (i2d ln)) - 12)) (max (gy g + 18) (gY g le - 12)) (fmtN le 2)
  , txt 14 inkC x (y - 10) "worth of parts, estimated from the records", bars
  , legSq glowC x (yy + 12) "estimate", Color (col clayC) (rectTL (x + 130) (yy + 1) 3 12), txt 14 clayC (x + 140) (yy + 12) "planted"
  , txt 14 inkC x (yy + 40) ("log-likelihood " ++ fmtN (sLl (mTop f)) 1 ++ " (random choice " ++ fmtN (i2d (wN w) * log (1 / 3)) 1 ++ ")")
  , para x (yy + 62) wd dimC ("At the top the slope is 0; Newton's method needed " ++ show (mIt f) ++ " steps. Only differences are fixed, so each mean is set to 0")
  , if h3 > 100 then Pictures [wallBox (x, y3, wd, h3) (Just (y3 + h3 - 34)) [ put (lamp4 d) (x + (i2f i + 0.5) * wd / 5) (y3 + h3 - 24) (min (wd / 5) (h3 * 0.72)) | (i, d) <- zip [0 :: Int ..] best ], txt 14 inkC (x + 10) (y3 + 18) "highest total worth (top 5 of 27)"] else Blank ]
  where
    f = wFit w
    (y, h) = (128, envH env * 0.4)
    w1 = envW env * 0.5
    cw = w1 / 3
    (ds, c) = maybe ([], 0) (\r -> (kDs r, kC r)) (wLog w V.!? (wN w - 1))
    y2 = y + h + 46
    g = G 74 y2 (w1 - 42) (envH env - y2 - 76) (logBase 10 25) (logBase 10 (i2d maxN)) 0 0.6
    (ln, le) = lastOr (30, 0) (wTrail w)
    x = 68 + w1
    wd = envW env - x - 32
    (bars, yy) = partBars x y wd (min 36 ((envH env - 330) / 9)) 10 8 92 1.6 cm (Just (wShow w)) plantM
    y3 = yy + 116
    h3 = envH env - 52 - y3
    best = take 5 (sortBy (\a b -> compare (sumParts (mPw f) b) (sumParts (mPw f) a)) [ [i, j, k] | i <- [0 .. 2], j <- [0 .. 2], k <- [0 .. 2] ])

drawClone :: Env -> World -> Picture
drawClone env w = Pictures
  [ txt 14 inkC 32 (y - 10) "first there are two: A and B", txt 14 inkC x2 (y - 10) "add A', a look-alike of A (a slightly other colour)"
  , wallBox (32, y, wd, h) (Just (y + h - 54)) [ put lA (32 + wd * 0.3) (y + h - 36) (h * 0.7), put lB (32 + wd * 0.7) (y + h - 36) (h * 0.7) ]
  , wallBox (x2, y, wd, h) (Just (y + h - 54)) [ put lA (x2 + wd * 0.18) (y + h - 36) (h * 0.7), put twin (x2 + wd * 0.5) (y + h - 36) (h * 0.7), put lB (x2 + wd * 0.82) (y + h - 36) (h * 0.7) ]
  , txt 14 inkC 32 (y2 - 12) "share of choices (A and B have the same worth)", bar 32 y2 (soft [0, 0]) ["A", "B"] [glowC, mistC]
  , txt 14 inkC x2 (y2 - 12) "what the multinomial logit predicts", bar x2 y2 (soft [0, 0, 0]) names3 cols3
  , txt 14 inkC x2 (y2 + 74) "a model that knows A and A' are one family", bar x2 (y2 + 86) q names3 cols3
  , txt 14 dimC 32 (y2 + 74) "ratio of A to B"
  , txt 14 inkC 32 (y2 + 100) "logit: always 1 : 1, whatever you add (IIA)"
  , txt 14 glowC 32 (y2 + 126) ("family model: it becomes 1 : " ++ fmtN (at' q 2 0 / at' q 0 1) 2)
  , txt 14 dimC x2 (y2 + 166) "different", txtR 14 dimC (x2 + wd) (y2 + 166) "look-alike"
  , Color (col rimC) (rectTL (x2 + 104) (y2 + 159) (wd - 224) 4), Color (col glowC) (circleAt (x2 + 104 + (wd - 224) * d2f (1 - wLam w)) (y2 + 161) 14)
  , para 32 (y2 + 150) wd dimC "Only a look-alike was added, yet the logit cuts the share of B from 50 % to 33 %. The real rivals should be A and A'. Where similar things stand side by side, put the similarity into the model" ]
  where
    (y, h) = (128, envH env * 0.36)
    wd = (envW env - 96) / 2
    x2 = 64 + wd
    y2 = y + h + 46
    lA = lamp4 [0, 0, 0]
    lB = lamp4 [2, 2, 2]
    twin = lA { lCol = mixCol (240, 226, 196) (196, 92, 58) (0.55 * wLam w) }
    q = nested 0 0 (wLam w)
    names3 = ["A", "A'", "B"]
    cols3 = [glowC, mixCol glowC clayC 0.5, mistC]
    bar x yy ps ns cs = Pictures [ Pictures [Color (col c) (rrect x0 yy (d2f p * wd - 2) 40 4), txtC 16 walnutC (x0 + d2f p * wd / 2) (yy + 26) (n ++ " " ++ fmtN (100 * p) 0 ++ " %")] | (p, (n, (c, x0))) <- zip ps (zip ns (zip cs (scanl (\a p -> a + d2f p * wd) x ps))) ]

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just (KC 'm') -> pure w { wMode = 1 - wMode w, wAuto = False, wLam = if wMode w == 0 then 0.05 else wLam w }
  Just KU -> pure (more (if at' nSet here 0 == wN w then here + 1 else here))
  Just KD -> pure (more (here - 1))
  Just KR -> pure (alike (-0.07))
  Just KL -> pure (alike 0.07)
  Just (KC ' ') -> pure (newLog (wN w) w { wSeed = wSeed w + 1, wMode = 0, wAuto = False })
  Just (KC 'a') -> pure w { wAuto = not (wAuto w), wClock = 0 }
  Just (KC 'r') -> pure start4
  Just (KC 's') -> saveSvg "choice_model" env (draw env w) >> pure w
  _ -> pure w
  where here = min 4 (length (takeWhile (< wN w) nSet))
        more i = setN (at' nSet (max 0 (min 4 i)) 30) w { wMode = 0, wAuto = False }
        alike d = w { wMode = 1, wAuto = False, wLam = clampv (wLam w + d) 0.02 1 }

-- ---------- やってみよう ----------
-- 1. ↑↓ で記録を 30 回と 1200 回にして、棒と ┃ のずれをくらべよう
-- 2. スペースで別の 30 回にすると、価値はどれくらい変わる？
-- 3. M の画面で → を押し、A′ を A とそっくりにしていくと、B の割合はどうなる？　どちらの模型が自然？
-- 4. ★ plantM の光の色を全部 0 にすると、記録からそれが読みとれる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("選ぶ確率の合計は 1。2 つの比は e^(価値の差) で、3 つめがあってもなくても同じ（IIA）", withSeed 4 (fmap and (mapR (const (fmap iia (mapR (const (fmap (3 *) randn)) [1, 2, 3 :: Int]))) [1 .. 50 :: Int])))
  , ("頂上で、対数尤度の傾きは 0（1 件あたり 1e-8 以内）", U.all (\v -> abs v < 1e-8 * i2d maxN) (sG (mTop f)) && mIt f < 20)
  , (show maxN ++ " 回の記録から、植えた価値が 0.2 以内で戻る（最大のずれ " ++ fmtN mx 2 ++ "）", mx < 0.2 && mx > 0)
  , ("対数尤度は上にふくらんだ形（まん中 ≧ 両はしの平均）", all fst hills)
  , ("頂上から少しずらすと、どの向きでも対数尤度は下がる", all snd hills)
  , ("記録が 8 倍なら、ずれは平均で半分以下（" ++ fmtN e1 2 ++ " → " ++ fmtN e2 2 ++ "）", e2 < e1 / 2)
  , ("なかま模型は、そっくりさ 0 なら多項ロジットと同じ。そっくりなら B はほぼ 50 % のまま", and (zipWith (\a b -> near a b 1e-12) (nested 0.4 (-0.2) 1) (soft [0.4, 0.4, -0.2])) && near (at' c 2 0) 0.5 0.001 && near (sum' c) 1 1e-12) ]
  where
    iia v = case (v, soft v, soft (take 2 v)) of
      ([a, b, _], p@[p0, p1, _], [q0, q1]) -> near (sum' p) 1 1e-12 && all (>= 0) p && abs (log (p0 / p1) - (a - b)) <= 1e-9 && abs (log (q0 / q1) - (a - b)) <= 1e-9
      _ -> False
    ls = makeChoices plantM maxN 444
    f = fitMnl ls
    recs = map recOf ls
    r300 = take 300 recs
    mx = maxOf (concat (zipWith (zipWith (\v u -> abs (v - u))) (mPw f) plantM))
    hills = withSeed 5 (mapR (const hill) [1 .. 12 :: Int])
    hill = fmap (U.map (1.5 *)) (randnV 6) >>= \a -> fmap (U.map (1.5 *)) (randnV 6) >>= \b -> randnV 6 >>= \z ->
      pure (sLl (slopeOf r300 (U.zipWith (\u v -> (u + v) / 2) a b)) >= (sLl (slopeOf r300 a) + sLl (slopeOf r300 b)) / 2 - 1e-9, sLl (slopeOf recs (U.zipWith (\v e -> v + 0.2 * e) (mB f) z)) < sLl (mTop f))
    qs = [ makeChoices plantM 400 (600 + s) | s <- [0 .. 7] ]
    e1 = sum' [ far4 (mPw (fitMnl (take 50 q))) plantM / 8 | q <- qs ]
    e2 = sum' [ far4 (mPw (fitMnl q)) plantM / 8 | q <- qs ]
    c = nested 0 0 0.001

-- ==================================================
-- ここから下は「ランプ工房の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（工房のランプ：くるみの木、電球のあかり、真ちゅう、夕方のしっくいの壁）
type Vec = U.Vector Double                    -- 数の列

type Mat = V.Vector Vec                       -- 数の表（行のならび）

type P2 = (Double, Double)                    -- 平面の点（負荷量なら、軸 1 と軸 2 の目もり）

type RGB = (Float, Float, Float)

walnutC :: RGB
walnutC = (35, 26, 21)                        -- 背景（くるみの木）

boardC :: RGB
boardC = (51, 39, 32)                         -- グラフや表の下の板

rimC :: RGB
rimC = (96, 76, 60)                           -- けい線

wallC :: RGB
wallC = (62, 71, 78)                          -- しっくいの壁（まん中あたり）

inkC :: RGB
inkC = (246, 236, 218)                        -- 文字

dimC :: RGB
dimC = (190, 172, 150)                        -- うすい文字

glowC :: RGB
glowC = (255, 200, 116)                       -- 電球のあかり

clayC :: RGB
clayC = (226, 124, 88)                        -- れんが

mistC :: RGB
mistC = (158, 190, 212)                       -- 夕方の空

badC :: RGB
badC = (255, 112, 100)                        -- まちがい・注意

okC :: RGB
okC = (150, 210, 160)                         -- よい

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

mixCol :: RGB -> RGB -> Double -> RGB         -- a から b へ t だけ混ぜる
mixCol (a, b, c) (x, y, z) t = (m a x, m b y, m c z)
  where m p q = p + (q - p) * d2f t

-- はさむ（NaN なら a に戻す）
clampv :: Double -> Double -> Double -> Double
clampv v a b = if isNaN v then a else if v < a then a else if v > b then b else v

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

d2f :: Double -> Float                        -- 描くときの Float（NaN・∞ は 0）
d2f v = if isFin v then realToFrac v else 0

f2d :: Float -> Double
f2d = realToFrac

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

sq :: Double -> Double
sq v = v * v

sum' :: [Double] -> Double                    -- 前から順に足す
sum' = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sum' xs / i2d (length xs)

maxOf, minOf :: [Double] -> Double            -- 最大と最小（空なら ∓∞）
maxOf = foldl' max (-1 / 0)
minOf = foldl' min (1 / 0)

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

-- 配列の i 番目（なければ 0）
ix :: Vec -> Int -> Double
ix v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

ixM :: Mat -> Int -> Int -> Double            -- 表の i 行 j 列
ixM m i j = maybe 0 (`ix` j) (m V.!? i)

mat :: Int -> Int -> (Int -> Int -> Double) -> Mat   -- nr 行 nc 列の表をつくる
mat nr nc f = V.generate nr (\i -> U.generate nc (f i))

near :: Double -> Double -> Double -> Bool    -- a と b の差が tol 以内
near a b tol = isFin a && abs (a - b) <= tol

lastOr :: a -> [a] -> a
lastOr d xs = if null xs then d else last xs

-- リストの要素を全部、今すぐ計算する
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs

-- 数を書く（小数 d 桁。"−0.00" は "0.00" に）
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

secs :: Float -> Double                       -- 1 フレームの長さ（長すぎるときは 0.05 秒で切る）
secs dt = clampv (realToFrac dt) 0 0.05

-- 目標へ近づく割合（1 秒あたり k の速さ。フレームの長さによらない）
follow :: Double -> Double -> Double
follow k dt = 1 - exp (negate dt * k)

onOff :: Bool -> String
onOff b = if b then "on" else "off"

-- ---- 種つきの乱数（mulberry32。同じ種なら毎回同じ列 → 同じ結果をくり返せる。p5.js 版と同じ列）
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

randnV :: Int -> R Vec                        -- 標準正規乱数を n 個
randnV n = R (\s -> (U.generate n (gaussAt s), s + 2 * fromIntegral n * rngStep))

rndInt :: Int -> R Int                        -- 0〜n−1 の整数
rndInt n = fmap (\u -> min (n - 1) (floorI (u * i2d n))) rnd

mapR :: (a -> R b) -> [a] -> R [b]            -- 前から順に引いて、結果を集める
mapR f = go []
  where go acc xs = case xs of
          [] -> pure (reverse acc)
          (x : rest) -> f x >>= \y -> y `seq` go (y : acc) rest

-- ---- 線形代数の小さな道具
-- 連立 1 次方程式 A x = b（ピボットつきのガウスの消去法）。解けないときは Nothing
solveLin :: Mat -> Vec -> Maybe Vec
solveLin a b = fmap back (down 0 (V.zipWith U.snoc a (U.convert b)))
  where
    n = U.length b
    down c m
      | c >= n = Just m
      | abs (ixM m p c) < 1e-10 = Nothing
      | otherwise = down (c + 1) (V.imap (\i r -> if i <= c then r else clear r) m')
      where
        p = foldl' (\k i -> if abs (ixM m i c) > abs (ixM m k c) then i else k) c [c + 1 .. n - 1]
        m' = m V.// [(c, m V.! p), (p, m V.! c)]
        top = m' V.! c
        clear r = let f = ix r c / ix top c in if f == 0 then r else U.imap (\j v -> if j < c then v else v - f * U.unsafeIndex top j) r
    back m = foldl' (\x i -> x U.// [(i, foldl' (\s j -> s - ixM m i j * ix x j) (ixM m i n) [i + 1 .. n - 1] / ixM m i i)]) (U.replicate n 0) [n - 1, n - 2 .. 0]

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

unitPos :: Double -> Double -> Double -> Float
unitPos v a b = d2f (clampv ((v - a) / (b - a)) (-0.02) 1.02)

gX, gY :: G -> Double -> Float
gX g v = gx g + unitPos v (gx0 g) (gx1 g) * gw g
gY g v = gy g + gh g - unitPos v (gy0 g) (gy1 g) * gh g

-- 折れ線。gloss の Line は細いので、太さ w のかわりに少しずつずらして重ねる（太い線は、線分ごとの四角）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) | w > 3.2 -> thickPath w pts
              | otherwise -> Pictures [ Translate dx dy (Line pts) | (dx, dy) <- shifts ]
  _ -> Blank
  where shifts | w <= 1.2 = [(0, 0)]
               | w <= 1.7 = [(0, 0), (0.4, 0.6)]
               | w <= 2.2 = [(-0.5, -0.5), (0.5, -0.5), (0.5, 0.5), (-0.5, 0.5)]
               | otherwise = [ (u, v) | u <- [-0.9, 0, 0.9], v <- [-0.9, 0, 0.9] ]

curveXY :: G -> RGB -> Float -> [P2] -> Picture         -- (横の値, たての値) の列を折れ線に
curveXY g c sw ps = Color (col c) (polyline sw [ (gX g x, gY g y) | (x, y) <- ps, isFin y ])

-- 値 (vx, vy) の位置に直径 d の点
dotAt :: G -> Color -> Float -> Double -> Double -> Picture
dotAt g c d vx vy = Color c (circleAt (gX g vx) (gY g vy) d)

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env ps = Translate (negate (envW env) / 2) (envH env / 2) (Scale 1 (-1) (Pictures (Color (col walnutC) (rectTL 0 0 (envW env) (envH env)) : ps)))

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

type Box = (Float, Float, Float, Float)       -- 左上 (x, y)、幅、高さ

-- 画面の文字は ASCII だけ
asciiText :: String -> String
asciiText = concatMap (\c -> case c of { '∞' -> "inf"; '−' -> "-"; _ -> [c] })

-- 大きさ sz・色 c の文字。(x, y) は文字の下の線の左はし・まん中・右はし
txt, txtC, txtR :: Float -> RGB -> Float -> Float -> String -> Picture
txt sz c x y s = Translate x y (Scale 1 (-1) (label 0 0 sz (col c) (asciiText s)))
txtC sz c x y s = txt sz c (x - textW s sz / 2) y s
txtR sz c x y s = txt sz c (x - textW s sz) y s

textW :: String -> Float -> Float             -- 文字の幅（だいたい）
textW s size = i2f (length (asciiText s)) * size * 0.72

para :: Float -> Float -> Float -> RGB -> String -> Picture    -- 幅 w で折り返す文（大きさ 14）
para x y w c s = Pictures [ txt 14 c x (y + 20 * i2f i) l | (i, l) <- zip [0 ..] (wrapWords w (words s)) ]

wrapWords :: Float -> [String] -> [String]
wrapWords w = go ""
  where
    go cur [] = [ cur | not (null cur) ]
    go cur (t : ts)
      | null cur = go t ts
      | textW (cur ++ " " ++ t) 14 <= w = go (cur ++ " " ++ t) ts
      | otherwise = cur : go t ts

-- 左上の見出しと操作の説明（3 つの空白で区切った項目ごとに折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (Pictures [ txt 20 inkC (32 + d) 40 t | d <- [0, 0.7] ] : [ txt 14 dimC 32 (64 + 20 * i2f i) l | (i, l) <- zip [0 ..] (go "" (items s)) ])
  where
    items q = case q of
      "" -> []
      _ -> let (a, rest) = cut q in a : items rest
    cut q = case q of
      (' ' : ' ' : ' ' : rest) -> ("", dropWhile (== ' ') rest)
      (c : rest) -> let (a, r) = cut rest in (c : a, r)
      [] -> ("", "")
    go cur [] = [ cur | not (null cur) ]
    go cur (it : its)
      | null cur = go it its
      | textW (cur ++ "    " ++ it) 14 <= envW env - 64 = go (cur ++ "    " ++ it) its
      | otherwise = cur : go it its

footNote :: Env -> String -> Picture
footNote env = txt 14 dimC 32 (envH env - 16)

legSq, legLn, legDot :: RGB -> Float -> Float -> String -> Picture   -- 凡例：四角・線・丸のしるしと名前
legSq c x y s = Pictures [Color (col c) (rectTL x (y - 11) 11 11), txt 14 c (x + 17) y s]
legLn c x y s = Pictures [Color (col c) (rectTL x (y - 7) 16 3), txt 14 c (x + 22) y s]
legDot c x y s = Pictures [Color (col c) (circleAt (x + 5) (y - 5) 11), txt 14 c (x + 17) y s]

circleAt :: Float -> Float -> Float -> Picture -- 中心 (x, y)、直径 d の円
circleAt x y d = Translate x y (disc (max 0 d / 2))

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

boardBox :: Float -> Float -> Float -> Float -> Picture -- グラフや表の下にしく板
boardBox x y w h = Pictures [Color (col boardC) (rectTL x y w h), Color (col rimC) (frameTL 1 x y w h)]

-- ---- 自己テストの道具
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
drawSelfTest env rs = txtR 14 (if all snd rs then okC else badC) (envW env - 32) (envH env - 16) (selfTestLine rs)

-- ---- 角の丸い長方形
-- 角の丸い長方形（左上 (x, y)、角の半径 r）
rrect :: Float -> Float -> Float -> Float -> Float -> Picture
rrect x y w h r = if w <= 0 || h <= 0 then Blank else Polygon (rrPts x y w h r)

rrPts :: Float -> Float -> Float -> Float -> Float -> [Point]
rrPts x y w h r0 = concat [ corner cx cy a | (cx, cy, a) <- [(x + w - r, y + r, -90), (x + w - r, y + h - r, 0), (x + r, y + h - r, 90), (x + r, y + r, 180)] ]
  where
    r = max 0 (min r0 (min w h / 2))
    n = if r > 7 then 5 else 3 :: Int
    corner cx cy a = [ (cx + r * cos t, cy + r * sin t) | k <- [0 .. n], let t = (a + 90 * i2f k / i2f n) * pi / 180 ]

-- ---- ランプの絵：1 個のランプは 9 つの数で決まる
--   lWt・lWb かさの上と下の半分の幅、lBu ふくらみ、lHs かさの高さ、lHt 全体の高さ、lCol かさの色
--   lWm 光のあたたかさ（0 白 〜 1 電球色）、lLum 明るさ、lSt 台（0 三脚・1 真ちゅうの棒・2 石の台）
data Lamp = Lamp { lWt, lWb, lBu, lHs, lHt :: !Double, lCol :: !RGB, lWm, lLum :: !Double, lSt :: !Int } deriving (Eq, Ord)

shadeCols :: [RGB]                            -- かさの色：生成り・青磁・れんが・墨
shadeCols = [(240, 226, 196), (146, 180, 168), (196, 92, 58), (78, 70, 82)]

lightCol :: Double -> RGB
lightCol t = mixCol (206, 224, 255) (255, 170, 84) (clampv t 0 1)

-- 色のうつり変わり：[(位置 0〜1, 色)] の間を混ぜる
rampCol :: [(Double, RGB)] -> Double -> RGB
rampCol stops t = case stops of
  ((a, c) : rest@((b, e) : _)) | t <= a -> c
                               | t <= b -> mixCol c e ((t - a) / (b - a))
                               | otherwise -> rampCol rest t
  [(_, c)] -> c
  [] -> walnutC

-- たてに nr 段、横に nc 列の升目で面を塗る（gloss には色のグラデーションがないので、升目ごとに色を変える）
--   hw q：上から q（0〜1）の所の半分の幅、yy u q：横 u（−1〜1）・たて q の高さ、shade x y：その場所の色
meshFill :: Int -> Int -> (Double -> Double) -> (Double -> Double -> Double) -> (Double -> Double -> Color) -> Picture
meshFill nc nr hw yy shade = Pictures
  [ Color (shade ((u0 + u1) / 2 * hw qm) (yy ((u0 + u1) / 2) qm)) (Polygon [p u0 q0, p u2 q0, p u2 q2, p u0 q2])
  | j <- [0 .. nr - 1], i <- [0 .. nc - 1]
  , let { u0 = cut i; u1 = cut (i + 1); u2 = min 1 (u1 + 0.3 * (u1 - u0)); q0 = i2d j / i2d nr; q1 = i2d (j + 1) / i2d nr; q2 = min 1 (q1 + 0.3 * (q1 - q0)); qm = (q0 + q1) / 2 } ]
  where cut i = 2 * i2d i / i2d nc - 1
        p u q = (d2f (100 * u * hw q), d2f (100 * yy u q))

-- 台の下のまん中が (0, 0)、高さ 1 を 100 とした大きさのランプ（あかりの広がりは wallBox が描く）。q：細かさ 0〜3、fade：色のうすめ方
paintLamp :: Int -> (RGB -> RGB) -> Lamp -> Picture
paintLamp q fade p = Pictures [stand, opening, meshFill nc nr hw yy body, edge]
  where
    pick a b c d = case q of { 0 -> a; 1 -> b; 2 -> c; _ -> d }
    (nc, nr) = pick (4, 1) (8, 2) (14, 5) (28, 9) :: (Int, Int)
    f v = d2f (100 * v)
    light = lightCol (lWm p)
    lum = lLum p
    t = negate (lHt p)
    b = t + lHs p
    mid = (t + b) / 2
    (wt, wb, bu) = (lWt p, lWb p, lBu p)
    bez a c d e z = let y = 1 - z in y * y * y * a + 3 * y * y * z * c + 3 * y * z * z * d + z * z * z * e
    hw = bez wt (wt + (wb - wt) / 3 + 1.5 * bu) (wt + (wb - wt) * 2 / 3 + 1.25 * bu) wb
    yy u z = bez t (t + lHs p / 3 - 0.42 * bu) (t + lHs p * 2 / 3 + 0.1 * bu) b z + (1 - u * u) * (0.045 * z - 0.015)
    lit = let { (r, g, e) = lCol p; (x, y, z) = light; h c l = d2f (clampv (f2d c * (0.42 + 0.5 * lum) * (0.55 + 0.45 * (f2d l / 255)) + 26 * lum) 0 255) } in (h r x, h g y, h e z)
    hot = mixCol lit light (0.62 * lum)
    dark = mixCol lit (24, 16, 14) 0.42
    wide = max wt wb + bu
    body x y = col (fade (mixCol (rampCol [(0, dark), (0.28, lit), (0.5, hot), (0.74, lit), (1, dark)] ((x + wide) / (2 * wide))) (mixCol (mixCol light (255, 255, 240) 0.55) light near0) (0.62 * lum * (1 - near0))))
      where near0 = clampv ((hypot x (y - mid - 0.05) - 0.01) / 0.25) 0 1
    opening = if q == 0 then Blank else Color (withA (d2f (0.35 + 0.65 * lum)) (col (fade (mixCol light (255, 255, 255) 0.5)))) (oval 0 (f b) (f (wb * 0.97)) 3.6)
    oval cx cy rx ry = Polygon [ (cx + rx * cos a, cy + ry * sin a) | k <- [0 .. 23 :: Int], let a = 2 * pi * i2f k / 24 ]
    rim = [ (u * hw 0, yy u 0) | u <- steps ] ++ [ (hw z, yy 1 z) | z <- zs ] ++ [ (u * hw 1, yy u 1) | u <- reverse steps ] ++ [ (negate (hw z), yy (-1) z) | z <- reverse zs ]
    steps = [ i2d k / 5 - 1 | k <- [0 .. 10 :: Int] ]
    zs = [ i2d k / i2d nr | k <- [1 .. nr] ]
    edge | q == 0 = Blank
         | q == 3 = Color rimCol (thickPath 0.9 ring0)
         | otherwise = Color rimCol (Line ring0)
      where rimCol = colA 217 (fade (mixCol lit (255, 244, 220) 0.35))
            ring0 = [ (f x, f y) | (x, y) <- rim ++ take 1 rim ]
    metal w x = col (fade (rampCol [(0, (104, 72, 34)), (0.35, (248, 216, 150)), (0.6, (196, 146, 72)), (1, (92, 62, 30))] ((x + w) / (2 * w))))
    rod r w y0 y1 = meshFill (pick 1 2 4 5) 1 (const r) (\_ z -> y0 + (y1 - y0) * z) (\x _ -> metal w x)
    stand = case lSt p of
      0 -> Pictures [ Color (col (fade c)) (thickLine 3.4 (f (x * 0.1), f (b + 0.02)) (f x, if x == 0 then -3 else 0.5)) | (x, c) <- [(0, (84, 54, 34)), (-0.19, (150, 102, 64)), (0.19, (122, 80, 50))] ]
      1 -> Pictures [rod 0.013 0.018 (b - 0.04) (-0.01), Pictures [ slice i | i <- [0 .. ne - 1] ], if q < 2 then Blank else Color (withA 0.35 (col (fade (255, 240, 205)))) (oval (-2) (-0.8) 12 1.6)]
      _ -> Pictures [rod 0.012 0.016 (b - 0.04) (b + 0.06), meshFill (pick 3 5 8 14) (pick 1 3 5 8) (quad 0.045 0.17 0.1) (\u z -> quad th (th * 0.45) 0.012 z + (1 - u * u) * 0.011 * z) (\x _ -> col (fade (rampCol [(0, (98, 104, 108)), (0.35, (206, 208, 204)), (1, (84, 88, 94))] ((x + 0.12) / 0.25))))]
    th = min (-0.03) (b + 0.045)
    quad a c e z = (1 - z) * (1 - z) * a + 2 * z * (1 - z) * c + z * z * e
    ne = pick 2 6 10 18 :: Int
    slice i | q == 0 = if i == 0 then Color (metal 0.16 (-0.04)) (oval 0 0 15.5 3) else Blank
            | otherwise = let { a0 = pi * i2d i / i2d ne; a1 = pi * i2d (i + 1) / i2d ne; x0 = negate 0.155 * cos a0; x1 = negate 0.155 * cos a1 }
                          in Color (metal 0.16 ((x0 + x1) / 2)) (Polygon [(f x0, f (-0.03 * sin a0)), (f x1, f (-0.03 * sin a1)), (f x1, f (0.03 * sin a1)), (f x0, f (0.03 * sin a0))])

fineOf :: Float -> Int                        -- 画面での大きさ → 絵の細かさ
fineOf s | s < 34 = 0
         | s < 80 = 1
         | s < 170 = 2
         | otherwise = 3

lampFade :: RGB -> Double -> Lamp -> Float -> Float -> Float -> Picture   -- 濃さ al だけ、地の色 bg へうすめる
lampFade bg al p x y s = Translate x y (Scale (s / 100) (s / 100) (paintLamp (fineOf s) (\c -> mixCol bg c al) p))

data Put = Put { uLamp :: !Lamp, uX, uY, uS :: !Float, uAl :: !Double }   -- 壁の前に置くランプ 1 個（場所、大きさ、濃さ）

put :: Lamp -> Float -> Float -> Float -> Put
put p x y s = Put p x y s 1

-- しっくいの壁と木の棚（fl = 棚の面の高さ）に、ランプを置く。壁と棚に広がるあかりは、枠の外にはみ出さない
wallBox :: Box -> Maybe Float -> [Put] -> Picture
wallBox bx fl ps = Pictures (wallBack bx fl ps : [ lampFade wallC (uAl u) (uLamp u) (uX u) (uY u) (uS u) | u <- ps ])

wallBack :: Box -> Maybe Float -> [Put] -> Picture     -- 壁とあかりだけ
wallBack (x, y, w, h) fl ps
  | w < 8 || h < 8 = Blank
  | otherwise = case fl of
      Just q | q > y + 8 && q < y + h - 2 -> Pictures [ glowImage (x, y, w, q - y) (52, 60, 67) (mixCol (52, 60, 67) (76, 85, 91) (f2d ((q - y) / h))) ps
                                                      , glowImage (x, q, w, y + h - q) (122, 86, 58) (70, 48, 34) ps, Color (colA 64 (255, 220, 170)) (rectTL x q w 1.5) ]
      _ -> glowImage (x, y, w, h) (52, 60, 67) (76, 85, 91) ps

-- 上の色 top から下の色 end へ変わる面に、ランプのあかりを足した絵
glowImage :: Box -> RGB -> RGB -> [Put] -> Picture
glowImage (x, y, w, h) top end ps = imageAt iw ih x y w h (pixelImage iw ih 1 (\i j -> let k = 3 * (j * iw + i) in (w8 (U.unsafeIndex buf k), w8 (U.unsafeIndex buf (k + 1)), w8 (U.unsafeIndex buf (k + 2)))))
  where
    k0 = if w * h > 260000 then 5 else 4 :: Float      -- 1 画素の大きさ（なめらかな面なので、粗くてよい）。縦横の画素数は偶数にそろえる
    iw = 2 * max 1 (ceiling (w / k0 / 2)) :: Int
    ih = 2 * max 1 (ceiling (h / k0 / 2)) :: Int
    (sx, sy) = (w / i2f iw, h / i2f ih)
    buf = U.create $ do                       -- 赤・緑・青の順。あかりは足し算で明るくする
      m <- M.new (3 * iw * ih)
      forM_ [0 .. ih - 1] $ \j -> do
        let (r, g, b) = mixCol top end ((i2d j + 0.5) / i2d ih)
        forM_ [0 .. iw - 1] $ \i -> let k = 3 * (j * iw + i) in M.unsafeWrite m k r >> M.unsafeWrite m (k + 1) g >> M.unsafeWrite m (k + 2) b
      forM_ ps $ \u -> do
        let { p = uLamp u; s = uS u; lum = d2f (lLum p * uAl u); my = uY u + d2f (lHs p / 2 - lHt p) * s }
        glow m (lightCol (lWm p)) (uX u) my (0.78 * s) (0.78 * s) (\r -> let v = (r * 0.78 - 0.05) / 0.73 in lum * (if v < 0 then 0.5 else if v < 0.35 then 0.5 - 0.3 * v / 0.35 else 0.2 * (1 - v) / 0.65)) (uY u)
        glow m (lightCol (lWm p)) (uX u) (uY u + 0.015 * s) (0.6 * s) (0.078 * s) (\r -> 0.55 * lum * min 1 ((1 - r) * 0.6 / 0.58)) 1e9
      pure m
    glow :: M.MVector s Float -> RGB -> Float -> Float -> Float -> Float -> (Float -> Float) -> Float -> ST s ()
    glow m (r, g, b) cx cy rx ry f yMax = forM_ [max 0 (toI ((cy - ry - y) / sy)) .. min (ih - 1) (toI ((min (cy + ry) yMax - y) / sy))] $ \j -> do
      let !v = (y + (i2f j + 0.5) * sy - cy) / ry
          go !i | i > iHi = pure ()
                | otherwise = do
                    let !q = (x + (i2f i + 0.5) * sx - cx) / rx
                        !d = q * q + v * v
                    when (d < 1) $ do
                      let { !a = f (sqrt d); k = 3 * (j * iw + i) }
                      add k (a * r) >> add (k + 1) (a * g) >> add (k + 2) (a * b)
                    go (i + 1)
          add k e = M.unsafeRead m k >>= \o -> M.unsafeWrite m k (o + e)
          iHi = min (iw - 1) (toI ((cx + rx - x) / sx))
      go (max 0 (toI ((cx - rx - x) / sx)))
    toI v = if isNaN v then 0 else max (-1) (min 100000 (floor v)) :: Int

-- 画像 pic（pixelImage で作った iw × ih 画素）を、左上 (x, y)・大きさ w × h に置く
imageAt :: Int -> Int -> Float -> Float -> Float -> Float -> Picture -> Picture
imageAt iw ih x y w h pic = Translate (x + w / 2) (y + h / 2) (Scale (w / i2f iw) (negate h / i2f ih) pic)

w8 :: Float -> Word8
w8 v = fromIntegral (c8 v)

-- ---- デザインの部品表：6 つの項目 × 2〜4 種類 = 648 通り。デザイン d = [形, 高さ, 色, 光, 明るさ, 台] の番号の列
lampOfD :: [Int] -> Lamp
lampOfD d = Lamp wt wb bu 0.35 (pick 1 [0.62, 0.8, 1]) (at' shadeCols (at' d 2 0) walnutC) (pick 3 [1, 0.5, 0]) (pick 4 [0.42, 0.95]) (at' d 5 0)
  where
    (wt, wb, bu) = at' [(0.15, 0.31, 0.12), (0.11, 0.4, 0), (0.26, 0.26, 0)] (at' d 0 0) (0.2, 0.2, 0)
    pick k xs = at' xs (at' d k 0) 0.5

-- ---- 植えた答え：ことばごとの、部品の点数（この教材で決めた模型。人についての事実ではない）。項目ごとの合計は 0
sumParts :: [[Double]] -> [Int] -> Double     -- 部品の点数の合計
sumParts pw d = foldl' (+) 0 (zipWith (\r v -> at' r v 0) pw d)

centre0 :: [Double] -> [Double]               -- 平均を 0 にそろえる
centre0 r = map (subtract (meanOf r)) r

-- 部品ごとの横の棒グラフ（項目ごとに 1 枚の板）。show1 = 計算した点数、true1 = 植えた点数の印。下の端も返す
partBars :: Float -> Float -> Float -> Float -> Float -> Float -> Float -> Double -> [(String, [String])] -> Maybe [[Double]] -> [[Double]] -> (Picture, Float)
partBars x y w st gap pad lead lim tab vals truth = (Pictures (concat pics), yEnd)
  where
    zx = x + lead + (w - lead) / 2
    unitW = (w - lead - 12) / 2 / d2f lim
    (yEnd, pics) = foldl' one (y, []) (zip3 [0 :: Int ..] tab truth)
    one (yy, acc) (k, (n, lv), tr) = (yy + hh + gap, acc ++ [[boardBox x yy w hh, Color (col rimC) (Line [(zx, yy + 2), (zx, yy + hh - 2)]), txtR 14 dimC (x + w - 6) (yy + hh - 7) n] ++ concat (zipWith3 (row yy) [0 :: Int ..] lv tr)])
      where
        hh = i2f (length lv) * st + pad
        row y0 j t q = [ txtR 14 inkC (x + lead - 6) (cy + 5) t, maybe Blank bar vals, Color (col clayC) (rectTL (px q - 1.5) (cy - st * 0.4) 3 (st * 0.8)) ]
          where cy = y0 + pad / 2 + (i2f j + 0.5) * st
                bar vs = let v = at' (at' vs k []) j 0 in barH zx (cy - st * 0.28) (px v - zx) (st * 0.56) (if v > 0 then glowC else mistC)
        px v = zx + d2f (clampv v (negate lim) lim) * unitW

barH :: Float -> Float -> Float -> Float -> RGB -> Picture   -- 横の棒（マイナスなら左へのびる）
barH x y w h c = Color (col c) (rectTL (if w < 0 then x + w else x) y (abs w) h)

frameSel :: Float -> RGB -> Box -> Picture    -- えらばれた枠
frameSel sw c (x, y, w, h) = Color (col c) (frameTL sw x y w h)
