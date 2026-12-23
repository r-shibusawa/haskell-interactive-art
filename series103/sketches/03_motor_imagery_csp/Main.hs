-- ============================================
-- 03 動かす想像で選ぶ ─ 手を動かすところを想像すると、反対側の運動野の上のリズム（μ 波、約 11 Hz）が弱まる（模型）。
-- 右手の想像 → 左の C3 のあたりが弱まる、左手の想像 → 右の C4 のあたりが弱まる。でも頭皮では、後頭の強い α などが全部の電極に混ざる。
-- 共通空間パターン（CSP）：2 つの条件の分散の比がいちばん大きく（小さく）なる重みを、一般化固有値問題 C1·w = λ(C1 + C2)·w で求める。
-- 分けた 2 つの成分の強さ（対数パワー）を、線形判別（LDA）の直線で分ける
-- ← → 左手・右手を想像する　A 自動　↑↓ リズムの弱まり方　Z X 混ざりの強さ　N 新しい人（種）　R 最初から　S 画面を保存（SVG）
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

electrodes :: [(String, Double, Double)]      -- 電極の名前と頭の図での位置（左右は −/+）
electrodes = [("FC3", -0.45, 0.35), ("FC4", 0.45, 0.35), ("C3", -0.5, 0), ("C4", 0.5, 0), ("CP3", -0.45, -0.35), ("CP4", 0.45, -0.35)]

nCh, nLen, nTrain :: Int
nCh = 6
nLen = 500                                    -- 1 回 = 2 秒（250 Hz）
nTrain = 40                                   -- ★ 1 条件の練習の回数

erdStart, mixStart :: Double
erdStart = 0.4                                -- ★ 弱まり方：想像した手の反対側の μ が (1 − この値) 倍になる
mixStart = 15                                 -- ★ 全部の電極に混ざるリズム（後頭の α など）の大きさ [µV]

sources :: [(Double, Double)]                 -- 源の位置：左の μ、右の μ、後頭の α、前頭の θ〜α
sources = [(-0.5, 0.02), (0.5, 0.02), (0, -0.9), (0, 0.8)]

-- ---- 模型：4 つの源が、近い電極ほど強く届く。μ の振幅だけが想像で変わる。順番：源 → 電極のノイズ
lead :: Int -> (Double, Double) -> (String, Double, Double) -> Double   -- 源 s から電極への届きやすさ
lead s (sx, sy) (_, ex, ey) = exp (negate (sq (sx - ex) + sq (sy - ey)) / (if s < 2 then 0.35 else 1.6))

srcRhythms :: [Rhythm]                        -- 源ごとのリズム（周波数 [Hz]）
srcRhythms = [ rhythmNew f 4 | f <- [11, 11.5, 10, 9] ]

-- cls 0 = 左手の想像、1 = 右手の想像。結果は電極ごとの [時間] の µV
trial :: Int -> Double -> Double -> R [Vec]
trial cls erd mix = do
  src <- mapM source (zip srcRhythms [if cls == 1 then 5 * (1 - erd) else 5, if cls == 0 then 5 * (1 - erd) else 5, mix, mix * 0.6])
  mapM (\e -> do
    noise <- randnV nLen
    let !x = foldl' (\acc (s, pos, v) -> let l = lead s pos e in U.zipWith (\p q -> p + l * q) acc v) (U.map (* 1.2) noise) (zip3 [0 ..] sources src)
    pure x) electrodes
  where
    source (r, am) = do
      warm <- randnV 100
      k <- rndRange 0.8 1.2
      white <- randnV nLen
      let (_, r') = rhythmRun r warm
          !o = U.map (* (am * k)) (fst (rhythmRun r' white))
      pure o

trialDraws :: Int                             -- trial が引く一様乱数の数（いつも同じ → 何回めの試行へも直接とべる）
trialDraws = 4 * (2 * 100 + 1 + 2 * nLen) + nCh * 2 * nLen

muBand :: Bq
muBand = bqMake BP 11 2.5

covOf :: [Vec] -> Mat                         -- 帯域通過（11 Hz のまわり）してから、共分散 ÷ トレース（1 回ごとの大きさをそろえる）
covOf x = [ U.map (/ tr) r | r <- c ]
  where
    y = map (fst . bqRun muBand) x
    c = [ U.fromList [ vecDot a b / i2d nLen | b <- y ] | a <- y ]
    tr = sum' [ ix r i | (i, r) <- zip [0 ..] c ]

meanCov :: [Mat] -> Mat
meanCov cs = foldl' (\o c -> forceList (matAdd (1 / i2d (length cs)) o c)) (replicate nCh (U.replicate nCh 0)) cs

data Csp = Csp { cspW :: !Mat, cspLam :: !Vec }   -- 重み（1 行 = 1 成分）と固有値

-- 白色化 P·(C1 + C2)·Pᵀ = I → S = P·C1·Pᵀ の固有ベクトル → w。λ は条件 1 の分散の割合（0〜1、大きい順）
csp :: Mat -> Mat -> Csp
csp c1 c2 = Csp (matMul (map snd s) p) (U.fromList (map fst s))
  where
    p = [ U.map (/ sqrt (max 1e-12 l)) v | (l, v) <- symEig (matAdd 1 c1 c2) ]
    s = symEig (matMul (matMul p c1) (matT p))

power :: Vec -> Mat -> Double                 -- 重み w の成分の分散 wᵀCw
power w c = vecDot w (matVec c w)

logVar :: Vec -> Mat -> Double                -- その対数（共分散から直接）
logVar w c = log (max 1e-12 (power w c))

type F2 = (Double, Double)                    -- 2 つの特徴

data Lda = Lda !Double !Double !Double        -- a1·x + a2·y > b なら条件 1

isRight :: Lda -> F2 -> Bool
isRight (Lda a1 a2 b) (x, y) = a1 * x + a2 * y > b

lda :: [F2] -> [F2] -> Lda                    -- 2 次元の線形判別
lda f0 f1 = Lda a1 a2 ((a1 * (m0x + m1x) + a2 * (m0y + m1y)) / 2)
  where
    mean2 f = (meanOf (map fst f), meanOf (map snd f))
    (m0x, m0y) = mean2 f0
    (m1x, m1y) = mean2 f1
    dev = [ (x - m0x, y - m0y) | (x, y) <- f0 ] ++ [ (x - m1x, y - m1y) | (x, y) <- f1 ]
    sxy = sum' [ x * y | (x, y) <- dev ]
    s = mat2 (1e-9 + sum' [ x * x | (x, _) <- dev ]) sxy sxy (1e-9 + sum' [ y * y | (_, y) <- dev ])
    a = orZero 2 (solveLin s (U.fromList [m1x - m0x, m1y - m0y]))
    (a1, a2) = (ix a 0, ix a 1)

-- 学習の結果：条件ごとの共分散、CSP、両はしの重み、2 つの直線、試験の点（左手, 右手）、正答率
data Model = Model { mC0, mC1 :: !Mat, mCsp :: !Csp, mWa, mWb :: !Vec, mLc, mLr :: !Lda, mPtC, mPtR :: !([F2], [F2]), mAccC, mAccR :: !Double }

feats :: Vec -> Vec -> Mat -> F2
feats a b c = (logVar a c, logVar b c)

unitV :: Int -> Vec
unitV k = U.generate nCh (\i -> if i == k then 1 else 0)

-- 練習 40 回 × 2 で重みと直線を作り、別の 40 回 × 2 でためす。
-- 1 つめの答えは 160 回ぶんの共分散（まだ計算していないリスト）。画面を止めないよう、少しずつ計算してから Model を使う
train :: Int -> Double -> Double -> ([Mat], Model)
train seed erd mix = (covs, Model c0 c1 cp wa wb lc lr ptC ptR (acc lc ptC) (acc lr ptR))
  where
    covs = [ covOf (fst (runSeed (seedOf seed + rngStep * fromIntegral (k * trialDraws)) (trial ((k `div` nTrain) `mod` 2) erd mix))) | k <- [0 .. 4 * nTrain - 1] ]
    part i = take nTrain (drop (i * nTrain) covs)
    c0 = meanCov (part 0)
    c1 = meanCov (part 1)
    cp = csp c0 c1
    wa = headOr U.empty (cspW cp)
    wb = lastOr U.empty (cspW cp)
    fc = feats wa wb
    fr = feats (unitV 2) (unitV 3)
    lc = lda (map fc (part 0)) (map fc (part 1))
    lr = lda (map fr (part 0)) (map fr (part 1))
    ptC = (forceF (map fc (part 2)), forceF (map fc (part 3)))
    ptR = (forceF (map fr (part 2)), forceF (map fr (part 3)))
    acc l (p0, p1) = i2d (length (filter (not . isRight l) p0) + length (filter (isRight l) p1)) / i2d (2 * nTrain)

forceF :: [F2] -> [F2]
forceF ps = foldr (\(x, y) r -> x `seq` y `seq` r) () ps `seq` ps

data Judge = Judge { jRight :: !Bool, jC, jR :: !F2 }   -- いまの 1 回の判定と、2 つの図での位置

data World = World
  { wErd, wMix, wT :: !Double, wSeed, wWant, wOk, wAll, wBall :: !Int, wAuto :: !Bool, wRng :: !Word32, wLive :: ![Vec], wJudge :: !(Maybe Judge)
  , wModel :: !Model, wTodo :: ![Mat], wNext :: !(Maybe Model) }   -- いまの学習の結果、計算待ちの共分散、次の学習の結果

setLive :: Int -> World -> World              -- 次の 1 回を作る
setLive want w = w { wWant = want, wLive = forceList x, wRng = rng, wT = 0, wJudge = Nothing }
  where (x, rng) = runSeed (wRng w) (trial want (wErd w) (wMix w))

rebuild :: World -> World
rebuild w = setLive 0 w { wRng = seedOf (wSeed w + 7), wOk = 0, wAll = 0, wBall = 0, wTodo = covs, wNext = Just m }
  where (covs, m) = train (wSeed w) (wErd w) (wMix w)

model0 :: Model
model0 = snd (train 1033 erdStart mixStart)

world0 :: World
world0 = (rebuild World { wErd = erdStart, wMix = mixStart, wT = 0, wSeed = 1033, wWant = 0, wOk = 0, wAll = 0, wBall = 0, wAuto = True, wRng = 1, wLive = [], wJudge = Nothing
                        , wModel = model0, wTodo = [], wNext = Nothing }) { wTodo = [], wNext = Nothing }

main :: IO ()
main = runSketch (sketch "103-03 Motor imagery CSP" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> (mAccC model0 `seq` pure world0)
  , skStep  = \_ dt w -> pure (step dt w)
  , skDraw  = draw
  , skEvent = event }

step :: Float -> World -> World
step dt w = case wNext w of
  Just m | null (wTodo w) -> w { wModel = m, wNext = Nothing }
         | otherwise -> let (now, rest) = splitAt 12 (wTodo w) in map forceList now `seqAll` w { wTodo = rest }   -- 1 フレームに 12 回ぶんずつ学習
  Nothing
    | t > 3 -> let ok = fmap jRight judged == Just (wWant w == 1)
                   ball = max (-4) (min 4 (wBall w + (if fmap jRight judged == Just True then 1 else -1)))
                   w1 = w { wAll = wAll w + 1, wOk = wOk w + fromEnum ok, wBall = ball }
                   (want, rng) = if wAuto w then runSeed (wRng w) (rndInt 2) else (wWant w, wRng w)
               in setLive want w1 { wRng = rng }
    | otherwise -> w { wT = t, wJudge = judged }
  where
    t = wT w + min 0.1 (realToFrac dt)
    seqAll xs v = foldr seq () xs `seq` v
    judged | maybe False (const True) (wJudge w) = wJudge w
           | t * fsHz < i2d nLen = Nothing
           | otherwise = let c = covOf (wLive w)
                             m = wModel w
                             p = feats (mWa m) (mWb m) c
                         in Just (Judge (isRight (mLc m) p) p (feats (unitV 2) (unitV 3) c))

-- 重みではなく「源の広がり方」（パターン = C·w）
patternOf :: Model -> Vec -> Vec
patternOf m w = U.map (/ max 1e-300 (U.foldl' (\a v -> max a (abs v)) 0 p)) p
  where p = matVec (matAdd 1 (mC0 m) (mC1 m)) w

-- 2 つの条件の点と、線形判別の直線
scatter :: (Float, Float, Float, Float) -> ([F2], [F2]) -> Lda -> Maybe F2 -> String -> String -> String -> Picture
scatter (x, y, w, h) (p0, p1) (Lda a1 a2 b) now xl yl ttl = Pictures
  [ plotAxes g xl ttl [] [], dots skyC p0, dots mageC p1
  , Color (col inkC) (polyline 1.5 ln), maybe Blank (\(u, v) -> Color (col ambrC) (ringAt (gX g u) (gY g v) 15 3)) now, note yl (gx g + 6) (gy g + 18) dimC ]
  where
    xs = U.fromList (map fst (p0 ++ p1))
    ys = U.fromList (map snd (p0 ++ p1))
    g = graph x y w h (minV xs - 0.2) (maxV xs + 0.2) (minV ys - 0.2) (maxV ys + 0.2)
    dots c ps = Color (colA 190 c) (Pictures [ circleAt (gX g u) (gY g v) 7 | (u, v) <- ps ])
    ln = [ (gX g u, gY g v) | k <- [0 .. 200 :: Int], let u = gx0 g + (gx1 g - gx0 g) * i2d k / 200, let v = (b - a1 * u) / (if abs a2 < 1e-9 then 1e-9 else a2), v >= gy0 g, v <= gy1 g ]

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Choose by imagined movement (model): CSP finds the weights that split two conditions best"
      ("left/right: imagine left/right hand   A: by itself (" ++ (if wAuto w then "on" else "off") ++ ")   up/down: weakening (" ++ fmtN (100 * wErd w) 0 ++ " %)   Z X: mixing (" ++ showNum (wMix w) ++ " uV)   N: new person   R: reset   S: save")
  -- 左：6 本の電極の波形
  , noteS 15 ("6 electrodes (model)   imagine: " ++ hand (wWant w)) 40 116 (if wWant w == 1 then mageC else skyC)
  , Pictures [ Pictures [ note nm 36 (y + 4) dimC, baseLine 80 y 400, traceRow (U.take shown v) 80 y (400 * i2f shown / i2f nLen) 2.4 (if e == 2 || e == 3 then inkC else dimC) 1 0 shown ]
             | (e, (nm, _, _), v) <- zip3 [0 :: Int ..] electrodes (wLive w), let y = 146 + i2f e * 36 ]
  , scaleBar 86 384 40 2.4 0.5 200
  -- 左下：CSP の 2 つの成分
  , note "two CSP components (weighted sums of the same EEG)" 40 428 inkC
  , Pictures [ Pictures [note nm 40 (y + 4) c, traceRow (compo ws) 90 y (390 * i2f shown / i2f nLen) 0.5 c 1.2 0 shown] | (nm, ws, y, c) <- [("c1", mWa m, 462, skyC), ("c6", mWb m, 510, mageC)] ]
  , notes 40 552 18 dimC ["c1 stays strong for the left-hand image,", "c6 for the right-hand image"]
  -- 左下：動かすもの
  , note "ball moved by the decision: left <- -> right" 40 606 inkC, Color (col lineC) (lineW 3 (60, 634) (460, 634)), Color (col mintC) (circleAt (260 + i2f (wBall w) * 48) 634 26)
  , case wJudge w of
      Nothing -> noteS 15 (if learning then "learning ..." else "measuring ...") 40 682 dimC
      Just j -> let ok = jRight j == (wWant w == 1) in noteS 15 ("judged: " ++ hand (fromEnum (jRight j)) ++ (if ok then " (ok)" else " (wrong)")) 40 682 (if ok then okC else badC)
  , note ("score " ++ show (wOk w) ++ " / " ++ show (wAll w) ++ "  chance 50 %") 300 682 inkC
  , notes 40 710 20 mintC [ "3 s per choice of 2: " ++ fmtN (itrPerMin 2 (mAccC m) 3) 1 ++ " bit/min (CSP),", fmtN (itrPerMin 2 (mAccR m) 3) 1 ++ " bit/min (only C3 and C4)" ]
  -- 右上：2 つの散布図
  , scatter (550, 130, gw', 250) (mPtR m) (mLr m) (fmap jR (wJudge w)) "log power of C3" "^ C4" ("only C3 and C4: " ++ fmtN (100 * mAccR m) 0 ++ " %")
  , scatter (620 + gw', 130, gw', 250) (mPtC m) (mLc m) (fmap jC (wJudge w)) "log power of c1" "^ c6" ("two CSP components: " ++ fmtN (100 * mAccC m) 0 ++ " %")
  , note "blue: left, magenta: right (new 40 + 40). line: LDA. ring: this trial" 550 440 dimC
  -- 右下：成分の広がり方と固有値
  , Pictures [ headMap (640 + i2f k * 190) 580 68 c nm (patternOf m ws) | (k, nm, ws, c) <- [(0 :: Int, "c1", mWa m, skyC), (1, "c6", mWb m, mageC)] ]
  , note "eigenvalue = share of the variance" 940 464 inkC, note "in the left-hand condition" 940 482 inkC
  , Pictures [ Pictures [ note ("c" ++ show (i + 1)) 950 (y + 14) dimC, barH (if i == 0 then skyC else if i == nCh - 1 then mageC else dimC) 1000 (y + 3) 160 13 l, note (fmtN l 3) 1172 (y + 14) inkC ]
             | (i, l) <- zip [0 ..] (U.toList (cspLam (mCsp m))), let y = 492 + i2f i * 30 ]
  , Color (col inkC) (lineW 1 (1080, 490) (1080, 668))
  , notes 940 694 19 dimC ["farther from 0.5 = larger", "difference of the conditions"]
  , drawSelfTest env selfTest ]
  where
    m = wModel w
    learning = maybe False (const True) (wNext w)
    hand k = if k == 1 then "RIGHT hand" else "LEFT hand"
    shown = max 0 (min nLen (floorI (wT w * fsHz)))
    gw' = (envW env - 670) / 2
    compo ws = let sc = let q = vecNorm ws in if q > 0 then q else 1
               in foldl' (\acc (k, v) -> U.zipWith (\p q -> p + (k / sc) * q) acc (U.take shown v)) (U.replicate shown 0) (zip (U.toList ws) (wLive w))

-- 上から見た頭（上が鼻）と、成分の届き方
headMap :: Float -> Float -> Float -> RGB -> String -> Vec -> Picture
headMap cx cy r c nm p = Pictures
  [ Color (col dimC) (Pictures [ringAt cx cy (2 * r) 2, lineW 2 (cx - 7, cy - r) (cx, cy - r - 9), lineW 2 (cx + 7, cy - r) (cx, cy - r - 9)])
  , Pictures [ Pictures [Color (colA (40 + 215 * d2f (abs v)) c) (circleAt x y 30), sayC en x (y + 5) 14 (col inkC)] | ((en, ex, ey), v) <- zip electrodes (U.toList p), let x = cx + d2f ex * r * 1.3, let y = cy - d2f ey * r * 1.3 ]
  , note ("reach of " ++ nm) (cx - 46) (cy + 98) c ]

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just KL -> pure (setLive 0 w { wAuto = False })
  Just KR -> pure (setLive 1 w { wAuto = False })
  Just KU -> pure (rebuild w { wErd = min 0.9 (roundTo 1 (wErd w + 0.1)) })
  Just KD -> pure (rebuild w { wErd = max 0 (roundTo 1 (wErd w - 0.1)) })
  Just (KC 'x') -> pure (rebuild w { wMix = min 24 (wMix w + 3) })
  Just (KC 'z') -> pure (rebuild w { wMix = max 0 (wMix w - 3) })
  Just (KC 'n') -> pure (rebuild w { wSeed = wSeed w + 1 })
  Just (KC 'a') -> pure w { wAuto = not (wAuto w) }
  Just (KC 'r') -> pure world0
  Just (KC 's') -> saveSvg "motor_imagery_csp" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. ← と → で想像する手を変えよう。6 本の波形を見て分かる？ CSP の 2 つの成分では？
-- 2. Z で混ざりを 0 にすると、C3・C4 だけの成績と CSP の成績の差はどうなる？ X で増やすと？
-- 3. ↓ で弱まり方を 0 % にすると、固有値はいくつに近づく？ 成績は？
-- 4. ★ nTrain（練習の回数）を 5 にすると、CSP の成績はどうなる？（練習が少ないと、たまたまの差を拾う）

-- ---- 自己テスト（合成した信号だけを使う）
selfTest :: [(String, Bool)]
selfTest =
  [ ("CSP の重みは、両方の条件の共分散を同時に対角にする（対角でない成分 < 1e-8）", length ws == nCh && and [ abs (mAt d i j) < 1e-8 | d <- [d1, d2], i <- ks, j <- ks, i /= j ])
  , ("対角の成分は λ と 1 − λ（足して 1）", and [ near (mAt d1 i i + mAt d2 i i) 1 1e-8 && near (mAt d1 i i) (ix lam i) 1e-8 && ix lam i > 0 && ix lam i < 1 | i <- ks ])
  , ("成分 1 の分散の割合は最大の固有値（" ++ fmtN (ix lam 0) 3 ++ "）で、でたらめな 3000 通りの重み（最大 " ++ fmtN best 3 ++ "）はこえない", near (share (mWa m)) (ix lam 0) 1e-8 && best <= ix lam 0 + 1e-9 && best > 0.5)
  , ("混ざりがあるとき、CSP（" ++ fmtN (100 * mAccC m) 0 ++ " %）は C3・C4 だけ（" ++ fmtN (100 * mAccR m) 0 ++ " %）より当たる", mAccC m > mAccR m + 0.05 && mAccC m >= 0.8)
  , ("リズムが弱まらない（0 %）なら、でたらめと同じくらい（" ++ fmtN (100 * mAccC z) 0 ++ " %、30〜70 %）", mAccC z > 0.3 && mAccC z < 0.7)
  , ("左手の想像では C4 が弱まり、右手の想像では C3 が弱まる（反対側）：C3 − C4 の差の平均は 左手 > 右手", gap (fst (mPtR m)) > gap (snd (mPtR m)))
  , ("同じ種なら同じ記録（1e-6 に丸めたハッシュが一致）、ちがう種ならちがう", mk 5 == mk 5 && mk 5 /= mk 6) ]
  where
    m = snd (train 41 erdStart mixStart)
    z = snd (train 43 0 mixStart)
    ws = cspW (mCsp m)
    lam = cspLam (mCsp m)
    ks = [0 .. nCh - 1]
    d1 = matMul (matMul ws (mC0 m)) (matT ws)
    d2 = matMul (matMul ws (mC1 m)) (matT ws)
    share v = let a = power v (mC0 m) in a / (a + power v (mC1 m))
    best = foldl' (\b v -> max b (share v)) 0 (withSeed 42 (timesR 3000 (randnV nCh)))
    gap ps = meanOf [ a - b | (a, b) <- ps ]
    mk s = intHash (withSeed s (trial 0 0.5 6))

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

sq :: Double -> Double
sq v = v * v

sum' :: [Double] -> Double                    -- 前から順に足す
sum' = foldl' (+) 0

maxV, minV :: Vec -> Double                   -- 最大と最小（空なら ∓∞）
maxV = U.foldl' max (-1 / 0)
minV = U.foldl' min (1 / 0)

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

vecNorm :: Vec -> Double
vecNorm a = sqrt (vecDot a a)

-- ---- ディジタルフィルタ（2 次の IIR = バイカッド。係数は RBJ の「クックブック」の形）。標本化周波数 fsHz = 250 Hz
fsHz :: Double                                -- 脳波計の標本化周波数 [Hz]（1 秒に 250 点）
fsHz = 250

-- 係数 5 つと、1 つ前・2 つ前の入力と出力
data Bq = Bq { cb0, cb1, cb2, ca1, ca2, hx1, hx2, hy1, hy2 :: !Double }

data Kind = BP | HP | LP                      -- 帯域通過（f0 で利得 1）、高域通過、低域通過

bqMake :: Kind -> Double -> Double -> Bq      -- 脳波用（250 Hz）
bqMake = bqMakeAt fsHz

bqMakeAt :: Double -> Kind -> Double -> Double -> Bq   -- 標本化周波数 fs [Hz] を決めて作る
bqMakeAt fs kind f0 q = Bq (n0 / d0) (n1 / d0) (n2 / d0) ((-2 * c) / d0) ((1 - al) / d0) 0 0 0 0
  where
    w0 = (2 * pi * f0) / fs
    c = cos w0
    al = sin w0 / (2 * q)
    d0 = 1 + al
    (n0, n1, n2) = case kind of
      BP -> (al, 0, negate al)
      HP -> ((1 + c) / 2, negate (1 + c), (1 + c) / 2)
      LP -> ((1 - c) / 2, 1 - c, (1 - c) / 2)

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

-- ---- 合成の脳波：リズム = 白色ノイズを共振するバイカッド（帯域通過）に通したもの。背景 = 1/f に近いノイズ（本物の記録は使わない。単位は µV）
data Rhythm = Rhythm { rF :: !Bq, rG :: !Double }

rhythmNew :: Double -> Double -> Rhythm
rhythmNew f0 q = let f = bqMake BP f0 q in Rhythm f (1 / bqNoiseGain f)

-- 白色ノイズの列 → RMS がほぼ 1 のリズム（と、続きの状態）
rhythmRun :: Rhythm -> Vec -> (Vec, Rhythm)
rhythmRun (Rhythm f g) w = let (y, !f') = bqRun f w in (U.map (* g) y, Rhythm f' g)

-- ---- 小さな線形代数（行列は「行の列」のリスト）
type Mat = [Vec]

matT :: Mat -> Mat
matT a = [ U.fromList [ ix r j | r <- a ] | j <- [0 .. maximum (0 : map U.length a) - 1] ]

matMul :: Mat -> Mat -> Mat
matMul a b = [ U.fromList [ vecDot r c | c <- cs ] | r <- a ]
  where cs = matT b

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

matAdd :: Double -> Mat -> Mat -> Mat         -- a + s·b
matAdd s = zipWith (U.zipWith (\p q -> p + s * q))

mat2 :: Double -> Double -> Double -> Double -> Mat   -- 2 × 2 の行列
mat2 a b c d = [U.fromList [a, b], U.fromList [c, d]]

mAt :: Mat -> Int -> Int -> Double            -- i 行 j 列
mAt m i j = ix (at' m i U.empty) j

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
