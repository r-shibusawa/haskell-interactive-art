-- ============================================
-- 79-08 まわりの車の行き先 ─ 交差点に下から来る車が、まっすぐ・左折・右折のどれをするか。過去 1 秒の動きから、次の 3 秒を予測する
-- 等速の予測（灰）は 1 本だけ。学習した予測器（MLP）は K = 3 本の軌跡と、それぞれの確率を出す。
-- 学び方は「勝者だけ学ぶ」（winner-takes-all）：正解にいちばん近い 1 本だけを正解に寄せ、確率はその 1 本が当たるように学ぶ。
-- 3 本の出発点は、3 秒後の点の向きで未来の軌跡を k 平均法で 3 つに分けた平均（アンカー）にしておく（答えのラベルは使わない）
-- 測り方：minADE = K 本のうちいちばん近い 1 本の、平均のずれ。minFDE = 3 秒後のずれ（いちばん近い 1 本で）。左側通行の道
-- 操作：スペース 次の例 / ← → 例をもどる・進む / P 学習の一時停止 / T 学習をやり直す
-- ============================================
{-# LANGUAGE BangPatterns, RankNTypes #-}
{-# OPTIONS_GHC -O2 #-}                         -- 学習が重いので最適化を強く
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortBy)
import Data.Ord (comparing)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import Control.Exception (evaluate)
km, npast, nfut :: Int
km = 3                                        -- ★ 候補の数 K
npast = 5                                     -- ★ 過去 5 点
nfut = 15                                     -- ★ 未来 15 点（0.2 秒ごと = 3 秒）

dtp :: Double
dtp = 0.2

hid8, perFrame8, batch8, nTrain8, nTest8 :: Int
hid8 = 48                                     -- ★ ネットの幅
perFrame8 = 4                                 -- ★ 1 コマに学ぶ回数
batch8 = 16                                   -- ★ ミニバッチ
nTrain8 = 600
nTest8 = 150

lr8 :: Double
lr8 = 0.003                                   -- ★ 学習率

-- 1 つの例：曲がり方 man（0 まっすぐ、1 左折、2 右折）、過去 5 点、未来 15 点、今の位置 c、ネットへの入力 x と答え y（c から見た位置 ÷ 10）
data Ep = Ep { eMan :: !Int, ePast, eFut :: [(Double, Double)], eC :: !(Double, Double), eX, eY :: !(U.Vector Double) }

-- テストの成績（学習の回数、minADE、minFDE、等速の ADE・FDE）
data Ev = Ev { evIt :: !Int, evAde, evFde, evCvA, evCvF :: !Double }

data World = World
  { wNet     :: !Net
  , wIt      :: !Int
  , wLossH   :: [Double]                      -- 25 回ごとの損失の平均
  , wLossAcc :: !Double
  , wEvalH   :: [Ev]                          -- 300 回ごとのテストの成績
  , wEx      :: !Int                          -- 見ている例の番号
  , wPaused  :: !Bool
  , wRng     :: !Rng
  , wTest    :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "79-08 Trajectory prediction" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      _ <- evaluate (V.length train8 + V.length test8 + length anchors8)
      let w = initNet8 18 world0
      _ <- evaluate (wNet w)
      _ <- evaluate (evAde (headOr (Ev 0 0 0 0 0) (wEvalH w)))
      pure w { wTest = selfTest }
  , skStep  = \_ _ w -> pure (step w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World (Net [] 0) 0 [] 0 [] 0 False (rngOf 1) []

-- 学習用 600 例とテスト用 150 例（種 808）
train8, test8 :: V.Vector Ep
(train8, test8) = withSeed 808 $ do
  a <- replicateR nTrain8 makeEpisode
  b <- replicateR nTest8 makeEpisode
  pure (V.fromList a, V.fromList b)

initNet8 :: Int -> World -> World
initNet8 sd w =
  let (net0, g) = runWith (rngOf sd) (mlpNew [2 * npast, hid8, hid8, km * nfut * 2 + km])
      net = setAnchors net0
  in w { wNet = net, wIt = 0, wLossH = [], wLossAcc = 0, wEvalH = [evalAll net 0], wRng = g }

-- ---- 交差点の道すじ（左側通行：北へ向かう車は x = −1.75。左折は小さく、右折は大きく回る）
-- man 0 = まっすぐ、1 = 左折、2 = 右折。s = 出発点 (−1.75, −40) からの道のり
pathPoint :: Int -> Double -> (Double, Double)
pathPoint man s =
  let x0 = -1.75
      y0 = -40
      r = if man == 1 then 4.25 else 8.25
      ys = if man == 1 then -6 else -6.5
      l1 = ys - y0
      arc = r * pi / 2
      u = min (s - l1) arc / r
      extra = max 0 (s - l1 - arc)
  in if man == 0 || s <= l1 then (x0, y0 + s)
     else if man == 1 then (x0 - r + r * cos u - extra, ys + r * sin u)
     else (x0 + r - r * cos u + extra, ys + r * sin u)

-- 1 つの例：過去 5 点（今をふくむ）と未来 15 点。曲がる車は手前で減速する
makeEpisode :: R Ep
makeEpisode = do
  man <- rndInt 3
  v0 <- rndRange 7 11
  vt <- if man == 0 then pure v0 else rndRange 3.5 5.5
  brakeS <- rndRange 10 22
  now <- rndRange 1.6 3.2
  let k0 = jsRound (now / dtp)
      sub (s, v) _ = let a = if s > brakeS && v > vt then -2.5 else 0
                         v' = max vt (v + a * dtp / 10)
                     in (s + v' * dtp / 10, v')
      go k sv = if k > k0 + nfut then [] else pathPoint man (fst sv) : go (k + 1) (foldl' sub sv [1 .. 10 :: Int])
      pts = V.fromList (go 0 (0, v0))
  past <- mapM (\k -> do
    let (px, py) = pts V.! k
    nx <- randn
    ny <- randn
    pure (px + nx * 0.05, py + ny * 0.05)) [k0 - npast + 1 .. k0]
  let fut = [ pts V.! k | k <- [k0 + 1 .. k0 + nfut] ]
      c@(cx, cy) = lastOr (0, 0) past
      rel ps = vec (concat [ [(x - cx) / 10, (y - cy) / 10] | (x, y) <- ps ])
  pure (Ep man past fut c (rel past) (rel fut))

-- ---- 最初の K 本を、未来の軌跡を k 平均法で 3 つに分けた平均（アンカー）にしておく
endAng :: U.Vector Double -> Double           -- 3 秒後の点の向き（まっすぐ前が 0、右が +）
endAng y = atan2 (outAt y (2 * nfut - 2)) (outAt y (2 * nfut - 1))

-- 3 秒後の点の向きで k 平均法（いちばん遠い例から始める）→ 組ごとの平均の軌跡
anchorsOf :: V.Vector Ep -> [[Double]]
anchorsOf dat =
  let a = map (endAng . eY) (V.toList dat)
      grow c = if length c >= km then c else
        let (_, bi) = foldl' (\(bd, b) (i, v) -> let m = minL [ abs (q - v) | q <- c ] in if m > bd then (m, i) else (bd, b)) (-1, 0) (zip [0 :: Int ..] a)
        in grow (c ++ [at' a bi 0])
      c0 = grow (take 1 a)
      labOf c = map (\v -> argMin [ abs (q - v) | q <- c ]) a
      iter (c, _) _ = let lab = labOf c
                          c' = [ let m = [ v | (v, l) <- zip a lab, l == k ] in if null m then q else meanOf m | (k, q) <- zip [0 ..] c ]
                      in (c', lab)
      (_, labF) = foldl' iter (c0, map (const 0) a) [1 .. 15 :: Int]
      meanTraj k = let ms = [ eY d | (d, l) <- zip (V.toList dat) labF, l == k ]
                       s = foldl' (U.zipWith (+)) (U.replicate (nfut * 2) 0) ms
                   in map (/ max 1 (i2d (length ms))) (U.toList s)
  in map meanTraj [0 .. km - 1]
  where minL = foldl' minN (1 / 0)

anchors8 :: [[Double]]
anchors8 = anchorsOf train8

-- 最後の層の重みを 0.1 倍、バイアスをアンカーに
setAnchors :: Net -> Net
setAnchors net =
  let ls = nL net
      l = lastOr (headOr undefined ls) ls
      bs = [ (k * nfut * 2 + i, v) | (k, c) <- zip [0 ..] anchors8, (i, v) <- zip [0 .. nfut * 2 - 1] c ]
      l' = l { lW = U.map (* 0.1) (lW l), lB = lB l U.// bs }
  in forceNet net { nL = take (length ls - 1) ls ++ [l'] }

-- ---- 出力 → K 本の軌跡と確率
splitOut :: U.Vector Double -> ([U.Vector Double], [Double])
splitOut o = ( [ U.slice (k * nfut * 2) (nfut * 2) o | k <- [0 .. km - 1] ]
             , softmaxArr [ outAt o (km * nfut * 2 + k) | k <- [0 .. km - 1] ] )

softmaxArr :: [Double] -> [Double]
softmaxArr z = let m = foldl' maxN (-1 / 0) z
                   e = map (\v -> exp (v - m)) z
                   s = sumOf e
               in map (/ s) e

adeOf :: U.Vector Double -> U.Vector Double -> Double
adeOf a y = 10 * foldl' (\s t -> s + hypot (outAt a (2 * t) - outAt y (2 * t)) (outAt a (2 * t + 1) - outAt y (2 * t + 1))) 0 [0 .. nfut - 1] / i2d nfut

fdeOf :: U.Vector Double -> U.Vector Double -> Double
fdeOf a y = let t = nfut - 1 in 10 * hypot (outAt a (2 * t) - outAt y (2 * t)) (outAt a (2 * t + 1) - outAt y (2 * t + 1))

winnerOf :: [U.Vector Double] -> U.Vector Double -> Int
winnerOf tr y = argMin (map (`adeOf` y) tr)

-- 勝者 k*（kfix があればそれ）の軌跡の二乗誤差 + 確率の交差エントロピー −log p(k*) → (損失, k*, ∂損失/∂出力)
wtaLD :: Maybe Int -> Ep -> U.Vector Double -> (Double, Int, U.Vector Double)
wtaLD kfix ex o =
  let (tr, pr) = splitOut o
      k = maybe (winnerOf tr (eY ex)) id kfix
      tk = at' tr k U.empty
      ds = [ outAt tk i - outAt (eY ex) i | i <- [0 .. nfut * 2 - 1] ]
      l0 = foldl' (\s d -> s + 0.5 * d * d) 0 ds
      l = l0 + negate (log (max 1e-12 (at' pr k 0)))
      dy = U.fromList (replicate (k * nfut * 2) 0 ++ ds ++ replicate ((km - k - 1) * nfut * 2) 0
                       ++ [ p - (if j == k then 1 else 0) | (j, p) <- zip [0 ..] pr ])
  in (l, k, dy)

wtaLoss :: Net -> Maybe Int -> Ep -> (Double, Int)
wtaLoss net kfix ex = let (l, k, _) = wtaLD kfix ex (mlpOut net (eX ex)) in (l, k)

-- 例をいくつか逆伝播して、(損失の列, 勾配の合計)
wtaGrad :: Net -> [(Maybe Int, Ep)] -> ([Double], Grads)
wtaGrad net samples = runST $ do
  mg <- newMG net
  ls <- mapM (\(kf, ex) -> do
    let acts = mlpForward net (eX ex)
        (l, _, dy) = wtaLD kf ex (lastOr U.empty acts)
    _ <- mlpBackward net (Just mg) acts dy
    pure l) samples
  gs <- mapM (\(a1, b1) -> (,) <$> U.freeze a1 <*> U.freeze b1) mg
  pure (ls, gs)

-- 1 回の学習：ミニバッチ 16 例
trainStep8 :: World -> R World
trainStep8 w = do
  idx <- replicateR batch8 (rndInt (V.length train8))
  let (ls, g) = wtaGrad (wNet w) [ (Nothing, train8 V.! i) | i <- idx ]
      net = adamStep (wNet w) g lr8 (i2d batch8)
      it = wIt w + 1
      acc = wLossAcc w + sumOf ls / i2d batch8
      (lh, acc') = if it `mod` 25 == 0 then (wLossH w ++ [acc / 25], 0) else (wLossH w, acc)
      eh = if it `mod` 300 == 0 then wEvalH w ++ [evalAll net it] else wEvalH w
  pure w { wNet = net, wIt = it, wLossH = lh, wLossAcc = acc', wEvalH = eh }

-- 等速の予測（最後の 2 点の速さのまま）
cvPred :: [(Double, Double)] -> U.Vector Double
cvPred p =
  let (ax, ay) = at' p (npast - 1) (0, 0)
      (bx, by) = at' p (npast - 2) (0, 0)
      vx = (ax - bx) / dtp
      vy = (ay - by) / dtp
  in vec (concat [ [vx * i2d t * dtp / 10, vy * i2d t * dtp / 10] | t <- [1 .. nfut] ])

-- テストの例で minADE・minFDE（学習した K 本）と等速の ADE・FDE
evalAll :: Net -> Int -> Ev
evalAll net it =
  let one (a, f, ca, cf) ex =
        let (tr, _) = splitOut (mlpOut net (eX ex))
            k = winnerOf tr (eY ex)
            cv = cvPred (ePast ex)
        in (a + adeOf (at' tr k U.empty) (eY ex), f + foldl' minN (1 / 0) (map (`fdeOf` eY ex) tr), ca + adeOf cv (eY ex), cf + fdeOf cv (eY ex))
      (sa, sf, sca, scf) = V.foldl' one (0, 0, 0, 0) test8
      n = i2d (max 1 (V.length test8))
  in Ev it (sa / n) (sf / n) (sca / n) (scf / n)

step :: World -> World
step w =
  if wPaused w || wIt w >= 20000 then w else
    let (w', g) = runWith (wRng w) (foldlR (\ww _ -> trainStep8 ww) w [1 .. perFrame8])
    in w' { wRng = g }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Where will that car go? 1 constant-velocity guess vs K = 3 learned guesses"
      ("Space next example   <- -> previous / next (now " ++ show (wEx w + 1) ++ " / " ++ show nTest8 ++ ")   P pause training"
       ++ (if wPaused w then " (paused)" else "") ++ "   T restart training")
  -- ---- 左：交差点
  , Color (col groundc) (rectTL 30 100 size0 size0)
  , Color (col roadc) (Pictures [rectTL (wX vw (-3.5)) 100 (7 * sc) size0, rectTL 30 (wY vw 3.5) size0 (7 * sc)])
  , Color (col laney) (Pictures [ dashPath 2 8 8 [(wX vw 0, 100), (wX vw 0, wY vw 3.5)], dashPath 2 8 8 [(wX vw 0, wY vw (-3.5)), (wX vw 0, 100 + size0)]
                                , dashPath 2 8 8 [(30, wY vw 0), (wX vw (-3.5), wY vw 0)], dashPath 2 8 8 [(wX vw 3.5, wY vw 0), (30 + size0, wY vw 0)] ])
  , insetDraw 30 100 size0 size0 $ Pictures
      [ wPath vw (toW (eY ex)) mint 4 200
      , wPath vw (toW (cvPred (ePast ex))) dimc 2 255
      , Pictures [ let pts = toW a
                       (exx, eyy) = lastOr (0, 0) pts
                   in Pictures [ wPath vw pts c (1 + 5 * f2 p) 255, Color (col c) (circleAt (wX vw exx) (wY vw eyy) 8)
                               , note (fmtN (p * 100) 0 ++ "%") (wX vw exx + 8) (wY vw eyy - 6) c 14 ]
                 | (a, p, c) <- zip3 tr pr cols ]
      , Color (col ink) (Pictures [ circleAt (wX vw px) (wY vw py) 7 | (px, py) <- ePast ex ])
      , drawVeh vw (vehNew (fst (eC ex)) (snd (eC ex) - vehRear - 1) (pi / 2) 0 wbase) (200, 206, 216) False ]
  , note ("Truth: " ++ at' ["straight", "left turn", "right turn"] (eMan ex) "" ++ "   closest guess = " ++ at' ["blue", "purple", "orange"] kw ""
          ++ "   ADE " ++ fmtN (adeOf (at' tr kw U.empty) (eY ex)) 2 ++ " m") 30 (100 + size0 + 22) ink 14
  , legend 40 118 [(ink, "past 1 s (white dots)"), (mint, "true future 3 s"), (dimc, "constant-velocity guess")]
  -- ---- 右：学習の様子と成績
  , lossPlot (G (rx + 10) 130 (gwd - 20) 150 0 1 0 1) (wLossH w) laney "winner-takes-all loss (log, per 25 steps)"
  , plotAxes g "training steps" ("error on " ++ show nTest8 ++ " test examples (m)") [0, gx1 g] [0, 2, 4, 6]
  , Color (col dimc) (dashPath 1.5 6 5 [(gx g, gY g (evCvA lastE)), (gx g + gw g, gY g (evCvA lastE))])
  , Color (col tailr) (dashPath 1.5 6 5 [(gx g, gY g (evCvF lastE)), (gx g + gw g, gY g (evCvF lastE))])
  , Color (col laney) (polyline 2.5 [ (gX g (i2d (evIt r)), gY g (evAde r)) | r <- wEvalH w ])
  , Color (col orng) (polyline 2.5 [ (gX g (i2d (evIt r)), gY g (evFde r)) | r <- wEvalH w ])
  , note "mean error (ADE)" (rx + 150) ty dimc 14
  , note "error at 3 s (FDE)" (rx + 320) ty dimc 14
  , note "constant 1" rx (ty + 24) dimc 15
  , note (fmtN (evCvA lastE) 2 ++ " m") (rx + 150) (ty + 24) dimc 15
  , note (fmtN (evCvF lastE) 2 ++ " m") (rx + 320) (ty + 24) dimc 15
  , note "learned K = 3" rx (ty + 48) laney 15
  , note ("min " ++ fmtN (evAde lastE) 2 ++ " m") (rx + 150) (ty + 48) laney 15
  , note ("min " ++ fmtN (evFde lastE) 2 ++ " m") (rx + 320) (ty + 48) laney 15
  , note (show (wIt w) ++ " steps. Dashed = constant velocity (gray ADE, red FDE)") rx (ty + 76) dimc 14
  , note "Yellow / orange lines = learned (minADE / minFDE)" rx (ty + 96) dimc 14
  , note "Turning cars slow down before the turn:" rx (ty + 120) dimc 14
  , note "the speed change in the past 1 s is the clue" rx (ty + 140) dimc 14
  , drawSelfTest env (wTest w) ]
  where
    size0 = min (envH env - 130) (envW env - 560)
    sc = size0 / 50
    vw = VW (realToFrac (30 + size0 / 2)) (realToFrac (105 + size0 * 0.62)) (realToFrac sc)
    ex = test8 V.! (wEx w `mod` V.length test8)
    (tr, pr) = splitOut (mlpOut (wNet w) (eX ex))
    (cx, cy) = eC ex
    toW a = (cx, cy) : [ (cx + 10 * outAt a (2 * t), cy + 10 * outAt a (2 * t + 1)) | t <- [0 .. nfut - 1] ]
    cols = [headc, lilac, orng]
    kw = winnerOf tr (eY ex)
    rx = 30 + size0 + 50
    gwd = envW env - rx - 30
    g = G (rx + 10) 340 (gwd - 20) 170 0 (max 3000 (i2d (wIt w))) 0 6
    lastE = lastOr (Ev 0 0 0 0 0) (wEvalH w)
    ty = gy g + gh g + 50

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (SpecialKey KeySpace) Down _ _ -> pure w { wEx = (wEx w + 1) `mod` nTest8 }
  EventKey (SpecialKey KeyRight) Down _ _ -> pure w { wEx = (wEx w + 1) `mod` nTest8 }
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure w { wEx = (wEx w + nTest8 - 1) `mod` nTest8 }
  EventKey (Char c) Down _ _
    | c == 'p' || c == 'P' -> pure w { wPaused = not (wPaused w) }
    | c == 't' || c == 'T' -> pure (initNet8 (18 + envFrame env) w)
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 学習の前（T の直後）と 10 秒後で、3 本の候補はどう変わる？ それぞれ何を担当するようになった？
-- 2. スペースで例を進め、まだ減速していない車では確率がどう分かれるか見よう
-- 3. km を 1 にすると（候補 1 本）、曲がるかどうかわからない車の予測はどうなる？（平均 = まん中を通る）
-- 4. minADE は「K 本のどれかが当たれば OK」の測り方。どんなときに甘い測り方になる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest = withSeed 888 $ do
  eps <- replicateR 6 makeEpisode
  net <- mlpNew [2 * npast, 8, 8, km * nfut * 2 + km]
  let ex = headOr undefined eps
      k0 = snd (wtaLoss net Nothing ex)
      (_, gs) = wtaGrad net [(Just k0, ex)]
      hh = 1e-5
      cases = [ (k, isB, i, p, gg)
              | (k, l, (gw', gb')) <- zip3 [0 ..] (nL net) gs
              , (isB, p, gg) <- [(False, lW l, gw'), (True, lB l, gb')]
              , i <- [0, max 1 (U.length p `div` 7) .. U.length p - 1] ]
      one worst (k, isB, i, p, gg) =
        let keep = p U.! i
            lp = fst (wtaLoss (setParam net k isB i (keep + hh)) (Just k0) ex)
            lm = fst (wtaLoss (setParam net k isB i (keep - hh)) (Just k0) ex)
            fd = (lp - lm) / (2 * hh)
            gi = outAt gg i
        in maxN worst (abs (fd - gi) / maxN 1e-6 (abs fd + abs gi))
      worst1 = foldl' one 0 cases
      l0 = sumOf [ fst (wtaLoss net Nothing e) | e <- eps ]
      net2 = foldl' (\n _ -> adamStep n (snd (wtaGrad n [ (Nothing, e) | e <- eps ])) 0.01 (i2d (length eps))) net [1 .. 80 :: Int]
      l1 = sumOf [ fst (wtaLoss net2 Nothing e) | e <- eps ]
      stPast = [ (-1.75, -30 + 8 * i2d k * dtp) | k <- [0 .. npast - 1] ]
      yv = vec (concat [ [0, 8 * i2d t * dtp / 10] | t <- [1 .. nfut] ])
      (tr, pr) = splitOut (mlpOut net2 (eX ex))
      best = argMax pr
      (p1x, p1y) = pathPoint 1 (34 + 4.25 * pi / 2)
      (p2x, p2y) = pathPoint 2 (33.5 + 8.25 * pi / 2)
  pure
    [ ("勝者だけ学ぶ損失の勾配（勝者を固定）= 中心差分（相対誤差 < 1e-4）", worst1 < 1e-4)
    , ("K 本の確率（ソフトマックス）の合計 = 1", near (sumOf (snd (splitOut (mlpOut net (eX ex))))) 1 1e-12)
    , ("80 回の学習で損失が下がる", l1 < l0)
    , ("まっすぐ・等速の車なら、等速の予測のずれ = 0", adeOf (cvPred stPast) yv < 1e-9 && fdeOf (cvPred stPast) yv < 1e-9)
    , ("minADE（K 本のいちばん近い 1 本）≤ いちばん確率の高い 1 本の ADE", adeOf (at' tr (winnerOf tr (eY ex)) U.empty) (eY ex) <= adeOf (at' tr best U.empty) (eY ex) + 1e-12)
    , ("道すじ：左折の終わりは (−6, −1.75)、右折の終わりは (6.5, 1.75)", near p1x (-6) 1e-9 && near p1y (-1.75) 1e-9 && near p2x 6.5 1e-9 && near p2y 1.75 1e-9) ]

-- ==================================================
-- ここから下は「自動運転の道具」（中身は読まなくても OK。消さないでね）
-- 画面の座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 地面の座標はメートルで y は上が +（wX, wY で画面へ）
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（夜の高速道路：アスファルトの濃い灰色、白い文字、車線の黄色、テールランプの赤）
type RGB = (Float, Float, Float)

bgc, ink, laney, tailr, headc, mint, lilac, orng, dimc, panelc, linec, roadc, edgec, groundc :: RGB
bgc = (34, 36, 40)                            -- 背景（夜のアスファルト）
ink = (236, 236, 230)                         -- 文字（白）
laney = (246, 198, 56)                        -- 車線の黄色
tailr = (238, 70, 64)                         -- テールランプの赤
headc = (120, 196, 246)                       -- ヘッドライトの水色
mint = (120, 216, 150)
lilac = (184, 160, 240)
orng = (246, 146, 60)
dimc = (150, 152, 160)
panelc = (48, 51, 57)
linec = (84, 88, 98)
roadc = (62, 65, 71)
edgec = (214, 214, 206)
groundc = (26, 29, 32)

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

f2 :: Double -> Float                         -- 描くときの Float（NaN は 0、大きすぎる数ははさむ）
f2 v = if isFin v then realToFrac (clampv v (-1e7) 1e7) else 0

i2f :: Int -> Float
i2f = fromIntegral

i2d :: Int -> Double
i2d = fromIntegral

-- JavaScript の Math.round（.5 は大きいほうへ）と Math.floor・Math.ceil
jsRound :: Double -> Int
jsRound v = let r = floorI v in if v - i2d r >= 0.5 then r + 1 else r

floorI :: Double -> Int
floorI v = if isNaN v || isInfinite v then 0 else floor (clampv v (-1e15) 1e15)

ceilI :: Double -> Int
ceilI v = negate (floorI (negate v))

-- Math.max・Math.min と同じく NaN が混じったら NaN
maxN, minN :: Double -> Double -> Double
maxN a b = if isNaN a || isNaN b then 0 / 0 else max a b
minN a b = if isNaN a || isNaN b then 0 / 0 else min a b

-- JavaScript の a % b（割った余り。符号は a と同じ。丸めの誤差なしで計算）
jsMod :: Double -> Double -> Double
jsMod a b
  | not (isFin a) || isNaN b || b == 0 = 0 / 0
  | isInfinite b = a
  | abs a < abs b = a
  | abs a < 2 * abs b = if a > 0 then a - abs b else a + abs b      -- ちょうど引ける（丸めなし）
  | otherwise = let ra = toRational a
                    rb = toRational b
                    q = truncate (ra / rb) :: Integer
                in fromRational (ra - rb * fromIntegral q)

-- 角度を −π〜π に（p5.js 版の wrapAng と同じ計算）
wrapAng :: Double -> Double
wrapAng a0
  | not (isFin a0) = 0
  | otherwise = let a = jsMod (a0 + pi) (2 * pi)
                    a' = if a < 0 then a + 2 * pi else a
                in a' - pi

toDeg :: Double -> Double
toDeg a = a * 180 / pi

-- Math.hypot(a, b)（JavaScript エンジンと同じ計算：大きいほうで割ってから足す）
hypot :: Double -> Double -> Double
hypot a b
  | isInfinite a || isInfinite b = 1 / 0
  | isNaN a || isNaN b = 0 / 0
  | mx == 0 = 0
  | otherwise = let p = a / mx
                    q = b / mx
                in sqrt (p * p + q * q) * mx
  where mx = max (abs a) (abs b)

-- Math.sign
signum' :: Double -> Double
signum' v = if v > 0 then 1 else if v < 0 then -1 else v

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

-- 4 つのリストを並べて f をかける
zipWith4' :: (a -> b -> c -> d -> e) -> [a] -> [b] -> [c] -> [d] -> [e]
zipWith4' f (a : as) (b : bs) (c : cs) (d : ds) = f a b c d : zipWith4' f as bs cs ds
zipWith4' _ _ _ _ _ = []

-- いちばん小さい・大きい値の番号（同点なら小さい番号。p5.js 版の argMin・argMax）
argMin, argMax :: [Double] -> Int
argMin xs = fst (foldl' (\(bi, bv) (i, v) -> if v < bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))
argMax xs = fst (foldl' (\(bi, bv) (i, v) -> if v > bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))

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

-- ---- 地面の座標（メートル、y は上が +）→ 画面。VW { 原点の画面の位置 cx cy, 1 m あたりの画素 sc }
data VW = VW { vcx, vcy, vsc :: !Double }

wX :: VW -> Double -> Float
wX vw x = f2 (vcx vw + x * vsc vw)

wY :: VW -> Double -> Float
wY vw y = f2 (vcy vw - y * vsc vw)

wP :: VW -> (Double, Double) -> (Float, Float)
wP vw (x, y) = (wX vw x, wY vw y)

-- ワールド座標の点列を折れ線で（2 点以上のときだけ。al = 透明度）
wPath :: VW -> [(Double, Double)] -> RGB -> Float -> Float -> Picture
wPath vw pts c sw al = Color (colA al c) (polyline sw (map (wP vw) pts))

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

-- 種 s から始めて結果だけ（p5.js 版の rngPush(s) … rngPop() と同じく、外の列は変わらない）
withSeed :: Int -> R a -> a
withSeed s m = fst (runR m (rngOf s))

-- 乱数の列 g で計算して、(結果, 進んだ列)
runWith :: Rng -> R a -> (a, Rng)
runWith g m = runR m g

-- rngPush(s) … rngPop()：種 s の列で計算して、終わったら元の列に戻す
pushSeed :: Int -> R a -> R a
pushSeed s m = R (\g -> (withSeed s m, g))

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\(Rng s) -> let a = s + 0x6d2b79f5 in (rndOut a, Rng a))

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

-- ---- 運動学の自転車モデル：前の 2 輪を 1 輪、後ろの 2 輪を 1 輪にまとめた車。位置 (x, y) は後ろの車軸のまん中
--   dx/dt = v cos θ、dy/dt = v sin θ、dθ/dt = v tan δ / L（δ = 前輪の角度、L = ホイールベース = 前後の車軸の距離）
wbase, dmax, drate, vehLen, vehWid, vehRear :: Double
wbase = 2.7                                   -- ★ ホイールベース L（m）
dmax = 0.6                                    -- ★ 前輪の最大の角度（rad、約 34°）
drate = 1.2                                   -- ★ ハンドルを切る速さの上限（rad/s）
vehLen = 4.5                                  -- 車体の長さ・幅・後ろの車軸から後ろの端まで（m）
vehWid = 1.8
vehRear = 0.9

-- 車：位置 (x, y)、向き th、速さ v、前輪の角度 dl、ホイールベース l、ハンドルの遅れ tau、コースのどこの近くか（hint, hintF。−1 = 知らない）
data Veh = Veh { cX, cY, cTh, cV, cDl, cL, cTau :: !Double, cHint, cHintF :: !Int }

vehNew :: Double -> Double -> Double -> Double -> Double -> Veh
vehNew x y th v l = Veh x y th v 0 (if l == 0 then wbase else l) 0 (-1) (-1)

bikeDeriv :: Double -> (Double, Double, Double, Double) -> Double -> (Double, Double, Double)
bikeDeriv l (_, _, th, v) dl = (v * cos th, v * sin th, v * tan dl / l)

-- 1 歩：ハンドルの指令 dcmd に、遅れ tau と速さの上限つきで近づけ、RK4 で進める（速さは vmin〜vmax）
vehStepV :: Double -> Double -> Double -> Double -> Double -> Veh -> Veh
vehStepV dcmd acc dt vmin vmax c =
  let tgt = clampv dcmd (negate dmax) dmax
      want = if cTau c > 0 then cDl c + (tgt - cDl c) * min 1 (dt / cTau c) else tgt
      dl = clampv (cDl c + clampv (want - cDl c) (negate drate * dt) (drate * dt)) (negate dmax) dmax
      s = (cX c, cY c, cTh c, cV c)
      add (p0, p1, p2, p3) (k0, k1', k2', _) h = (p0 + k0 * h, p1 + k1' * h, p2 + k2' * h, p3)
      d3 (a, b, e) = (a, b, e, 0 :: Double)
      k1 = bikeDeriv (cL c) s dl
      k2 = bikeDeriv (cL c) (add s (d3 k1) (dt / 2)) dl
      k3 = bikeDeriv (cL c) (add s (d3 k2) (dt / 2)) dl
      k4 = bikeDeriv (cL c) (add s (d3 k3) dt) dl
      comb f = dt / 6 * (f k1 + 2 * f k2 + 2 * f k3 + f k4)
      x = cX c + comb (\(a, _, _) -> a)
      y = cY c + comb (\(_, b, _) -> b)
      th = wrapAng (cTh c + comb (\(_, _, e) -> e))
      v = clampv (cV c + acc * dt) vmin vmax
      c' = c { cDl = dl, cX = x, cY = y, cTh = th, cV = v }
  in if not (isFin x) || not (isFin y) then c' { cX = 0, cY = 0, cV = 0 } else c'

-- 速さの範囲を決めないとき（−5〜40 m/s）
vehStep :: Double -> Double -> Double -> Veh -> Veh
vehStep dcmd acc dt = vehStepV dcmd acc dt (-5) 40

frontOf :: Veh -> (Double, Double)           -- 前の車軸のまん中
frontOf c = (cX c + cL c * cos (cTh c), cY c + cL c * sin (cTh c))

turnRadius :: Double -> Double -> Double     -- 後ろの車軸が描く円の半径
turnRadius l dl = if abs dl < 1e-9 then 1 / 0 else l / tan (abs dl)

-- 上から見た車（ロゴなどは描かない、ただの箱）。ghost なら半透明
drawVeh :: VW -> Veh -> RGB -> Bool -> Picture
drawVeh vw c (cr, cg, cb) ghost =
  Translate (wX vw (cX c)) (wY vw (cY c)) (rotP5 (f2 (negate (cTh c))) (Pictures (tyres ++ body)))
  where
    s = f2 (vsc vw)
    al = if ghost then 110 else 255 :: Float
    l = f2 (cL c)
    len = max (f2 vehLen) (l + 1.6)
    r0 = negate (f2 vehRear)
    w = f2 vehWid
    tyres = [ Color (colA al (16, 16, 18)) (Translate (px * s) (sy * w * 0.42 * s) (rotP5 ang (rectTL (-0.36 * s) (-0.12 * s) (0.72 * s) (0.24 * s))))
            | (px, ang) <- [(0, 0), (l, negate (f2 (cDl c)))], sy <- [-1, 1] ]
    body = [ Color (colA al (cr, cg, cb)) (rectTL (r0 * s) (negate w / 2 * s) (len * s) (w * s))
           , Color (colA (al * 0.6) (0, 0, 0)) (frameTL 1 (r0 * s) (negate w / 2 * s) (len * s) (w * s))
           , Color (colA (al * 0.7) (20, 26, 34)) (rectTL ((l - 0.2) * s) (negate w * 0.4 * s) (0.7 * s) (w * 0.8 * s))   -- 前の窓
           , Color (colA al tailr) (Pictures [rectTL (r0 * s) (negate w * 0.45 * s) (0.18 * s) (0.4 * s), rectTL (r0 * s) (w * 0.05 * s) (0.18 * s) (0.4 * s)])   -- テールランプ
           , Color (colA al (250, 246, 220)) (Pictures [rectTL ((r0 + len - 0.16) * s) (negate w * 0.45 * s) (0.16 * s) (0.36 * s), rectTL ((r0 + len - 0.16) * s) (w * 0.09 * s) (0.16 * s) (0.36 * s)]) ]

-- ---- 小さなニューラルネット（tanh の隠れ層、出力は線形）。勾配は手で書いた逆伝播、最適化は Adam
-- 層の重み lW の (o · 入力の数 + i) 番目 = 入力 i → 出力 o。lMW lVW lMB lVB は Adam の平均と 2 乗の平均
data Layer = Layer { lIn, lOut :: !Int, lW, lB, lMW, lVW, lMB, lVB :: !(U.Vector Double) }

data Net = Net { nL :: [Layer], nT :: !Int }

type Grads = [(U.Vector Double, U.Vector Double)]   -- 層ごとの (∂損失/∂W, ∂損失/∂b)

type DS = V.Vector (U.Vector Double)                 -- データ（入力や答えの列）

-- 重みは種つきの乱数で（wscale / √入力の数 倍の正規分布）、バイアスは 0
mlpNew :: [Int] -> R Net
mlpNew = mlpNewS 1

mlpNewS :: Double -> [Int] -> R Net
mlpNewS wscale sizes = do
  ls <- mapM mk (zip sizes (drop 1 sizes))
  pure (forceNet (Net ls 0))
  where
    mk (nin, nout) = do
      let sc = (if wscale == 0 then 1 else wscale) / sqrt (i2d nin)
          z n = U.replicate n 0
      ws <- replicateR (nin * nout) randn
      pure (Layer nin nout (U.fromList (map (* sc) ws)) (z nout) (z (nin * nout)) (z (nin * nout)) (z nout) (z nout))

-- 各層の出力を全部返す（acts !! 0 = 入力、最後 = 答え。逆伝播で使う）
mlpForward :: Net -> U.Vector Double -> [U.Vector Double]
mlpForward net x = x : go x (nL net)
  where
    go _ [] = []
    go h (l : rest) = let o = layerFwd (null rest) l h in o `seq` (o : go o rest)

-- 1 つの層：o_i = b_i + Σ_j W(i·入力 + j) h_j（最後の層以外は tanh）
layerFwd :: Bool -> Layer -> U.Vector Double -> U.Vector Double
layerFwd lastL l h =
  let nin = lIn l
      w = lW l
      hh = U.take nin (h U.++ U.replicate nin 0)
  in U.generate (lOut l) $ \i ->
       let r = i * nin
           go !s !j = if j >= nin then s else go (s + U.unsafeIndex w (r + j) * U.unsafeIndex hh j) (j + 1)
           s = go (U.unsafeIndex (lB l) i) 0
       in if lastL then s else tanh s

mlpOut :: Net -> U.Vector Double -> U.Vector Double
mlpOut net x = lastOr U.empty (mlpForward net x)

-- 勾配をためる箱（p5.js 版の gW, gb）
type MG s = [(UM.MVector s Double, UM.MVector s Double)]

newMG :: Net -> ST s (MG s)
newMG net = mapM (\l -> (,) <$> UM.replicate (lIn l * lOut l) 0 <*> UM.replicate (lOut l) 0) (nL net)

-- ★ 逆伝播：dy = ∂損失/∂答え。勾配を箱 mg に足し込み、∂損失/∂入力 を返す
mlpBackward :: Net -> Maybe (MG s) -> [U.Vector Double] -> U.Vector Double -> ST s (U.Vector Double)
mlpBackward net mg acts dy = go (reverse (zip3 [0 :: Int ..] (nL net) boxes)) dy
  where
    boxes = maybe (repeat Nothing) (map Just) mg
    go [] g = pure g
    go ((li, l, box) : rest) g0 = do
      let nin = lIn l
          nout = lOut l
          w = lW l
          inp = U.take nin (at' acts li U.empty U.++ U.replicate nin 0)   -- 長さを nin にそろえる
          g = U.take nout (g0 U.++ U.replicate nout 0)
      gin <- UM.replicate nin 0
      let goI !i = when (i < nout) $ do
            let gi = U.unsafeIndex g i
                r = i * nin
            case box of
              Just (gw, gb) -> do
                v0 <- UM.unsafeRead gb i
                UM.unsafeWrite gb i (v0 + gi)
              Nothing -> pure ()
            let goJ !j = when (j < nin) $ do
                  case box of
                    Just (gw, _) -> do
                      v <- UM.unsafeRead gw (r + j)
                      UM.unsafeWrite gw (r + j) (v + gi * U.unsafeIndex inp j)
                    Nothing -> pure ()
                  v <- UM.unsafeRead gin j
                  UM.unsafeWrite gin j (v + U.unsafeIndex w (r + j) * gi)
                  goJ (j + 1)
            goJ 0
            goI (i + 1)
          goT !j = when (j < nin) $ do                   -- tanh の微分 = 1 − tanh²
            let hj = U.unsafeIndex inp j
            v <- UM.unsafeRead gin j
            UM.unsafeWrite gin j (v * (1 - hj * hj))
            goT (j + 1)
      goI 0
      when (li > 0) (goT 0)
      g' <- U.unsafeFreeze gin
      go rest g'

-- 1 つのネットで、例ごとに (入力, ∂損失/∂答え を作る関数) を逆伝播して勾配を集める
gradsOf :: Net -> [(U.Vector Double, U.Vector Double -> U.Vector Double)] -> Grads
gradsOf net samples = runST $ do
  mg <- newMG net
  forM_ samples $ \(x, dyOf) -> do
    let acts = mlpForward net x
    _ <- mlpBackward net (Just mg) acts (dyOf (lastOr U.empty acts))
    pure ()
  mapM (\(a1, b1) -> (,) <$> U.freeze a1 <*> U.freeze b1) mg

-- Adam（勾配は nb 個の平均にする。±50 で切る）
adamStep :: Net -> Grads -> Double -> Double -> Net
adamStep net gs lr nb = forceNet (Net (zipWith upd (nL net) (gs ++ repeat (U.empty, U.empty))) t)
  where
    t = nT net + 1
    b1 = 0.9
    b2 = 0.999
    c1 = 1 - b1 ** i2d t
    c2 = 1 - b2 ** i2d t
    upd l (gw, gb) =
      let (w', mw', vw') = one (lW l) gw (lMW l) (lVW l)
          (b', mb', vb') = one (lB l) gb (lMB l) (lVB l)
      in l { lW = w', lB = b', lMW = mw', lVW = vw', lMB = mb', lVB = vb' }
    one p g m v =
      let gi k = clampv (outAt g k / nb) (-50) 50
          m' = U.imap (\k mk -> b1 * mk + (1 - b1) * gi k) m
          v' = U.imap (\k vk -> let q = gi k in b2 * vk + (1 - b2) * q * q) v
          p' = U.izipWith (\k pk mk -> pk - (lr * mk / c1) / (sqrt (U.unsafeIndex v' k / c2) + 1e-8)) p m'
      in (p', m', v')

forceNet :: Net -> Net
forceNet n = foldr (\l u -> lW l `seq` lB l `seq` lMW l `seq` lVW l `seq` lMB l `seq` lVB l `seq` u) () (nL n) `seq` n

-- 平均二乗誤差 ½ mean Σ (y − ŷ)²
mlpLoss :: Net -> DS -> DS -> Double
mlpLoss net xs ys =
  let n = V.length xs
      one !s k = let o = mlpOut net (xs V.! k)
                     y = ys V.! k
                 in foldl' (\a i -> let d = U.unsafeIndex o i - outAt y i in a + 0.5 * (d * d)) s [0 .. U.length o - 1]
  in if n == 0 then 0 else foldl' one 0 [0 .. n - 1] / i2d n

-- ミニバッチ idx で 1 回学習
mlpTrain :: Net -> DS -> DS -> [Int] -> Double -> Net
mlpTrain net xs ys idx lr =
  let g = gradsOf net [ (xs V.! k, \o -> U.imap (\i v -> v - outAt (ys V.! k) i) o) | k <- idx ]
  in adamStep net g lr (i2d (max 1 (length idx)))

-- 数 1 つ（層 k の W か b の i 番目）を v にしたネット
setParam :: Net -> Int -> Bool -> Int -> Double -> Net
setParam net k isB i v = net { nL = modifyAt k (\l -> if isB then l { lB = lB l U.// [(i, v)] } else l { lW = lW l U.// [(i, v)] }) (nL net) }

-- ★ 勾配チェック：手で書いた勾配と、数を ±h ずらした中心差分 (L(θ+h) − L(θ−h)) / 2h の相対誤差の最大
--   W と b のそれぞれから、長さ ÷ 7 ごとに 1 つずつ（p5.js 版と同じ番号）。損失は平均二乗誤差
mlpGradCheck :: Net -> DS -> DS -> Double
mlpGradCheck net xs ys =
  let n = i2d (V.length xs)
      gs = gradsOf net [ (xs V.! k, \o -> U.imap (\i v -> (v - outAt (ys V.! k) i) / n) o) | k <- [0 .. V.length xs - 1] ]
      hh = 1e-5
      cases = [ (k, isB, i, p, g)
              | (k, l, (gw, gb)) <- zip3 [0 ..] (nL net) gs
              , (isB, p, g) <- [(False, lW l, gw), (True, lB l, gb)]
              , i <- [0, max 1 (U.length p `div` 7) .. U.length p - 1] ]
      one worst (k, isB, i, p, g) =
        let keep = p U.! i
            lp = mlpLoss (setParam net k isB i (keep + hh)) xs ys
            lm = mlpLoss (setParam net k isB i (keep - hh)) xs ys
            fd = (lp - lm) / (2 * hh)
            gi = outAt g i
        in maxN worst (abs (fd - gi) / maxN 1e-6 (abs fd + abs gi))
  in foldl' one 0 cases

-- ---- グラフの道具：G { 左上 x y, 幅 w, 高さ h, x の範囲 x0〜x1, y の範囲 y0〜y1 }
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX :: G -> Double -> Float
gX g v = gx g + f2 (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g

gY :: G -> Double -> Float
gY g v = gy g + gh g - f2 (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

-- 枠と目盛り（目盛りの数は有効数字 4 桁）、0 の線、x 軸と y 軸の名前
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures
  [ Color (col panelc) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Color (col linec) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , Pictures [ sayT (precN 4 v) (gX g v) (gy g + gh g + 4) 14 (col dimc) True | v <- xt ]
  , Pictures [ sayRM (precN 4 v) (gx g - 5) (gY g v) 14 (col dimc) | v <- yt ]
  , if gy0 g < 0 && gy1 g > 0 then Color (col linec) (Line [(gx g, gY g 0), (gx g + gw g, gY g 0)]) else Blank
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

-- 凡例：items = [(色, 名前)]
legend :: Float -> Float -> [(RGB, String)] -> Picture
legend x y items = Pictures [ Pictures [ Color (col c) (rectTL x (yy - 5) 16 10), sayLM s (x + 22) yy 14 (col ink) ] | (k, (c, s)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]

-- 矢印（太さ wt、先の大きさ hs）
arrowLine :: Float -> Float -> Float -> Float -> Float -> Float -> Picture
arrowLine wt x1 y1 x2 y2 hs =
  let l0 = hyp (x2 - x1) (y2 - y1)
      l = if l0 == 0 || isNaN l0 then 1 else l0
      ux = (x2 - x1) / l
      uy = (y2 - y1) / l
  in Pictures [ lineW wt (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
              , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ]

-- 学習曲線（縦は対数）
lossPlot :: G -> [Double] -> RGB -> String -> Picture
lossPlot g hist c lab =
  let good = [ v | v <- hist, v > 0, isFin v ]
      (lo, hi) = if null good then (0.01, 1) else (minimum good, maximum good)
      l0 = floorI (logBase 10 lo)
      l1 = max (l0 + 1) (ceilI (logBase 10 hi))
      gg = g { gx0 = 0, gx1 = max 10 (i2d (length hist)), gy0 = i2d l0, gy1 = i2d l1 }
  in Pictures
       [ plotAxes gg "training steps" (if null lab then "loss (log)" else lab) [0, gx1 gg] []
       , Pictures [ sayRM ("1e" ++ show e) (gx g - 4) (gY gg (i2d e)) 14 (col dimc) | e <- [l0 .. l1] ]
       , drawCurve gg (map (\v -> logBase 10 (maxN v 1e-12)) hist) c 2 ]

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- p5.js の rotate(a)（y が下向きの画面で、時計回りに a ラジアン）
rotP5 :: Float -> Picture -> Picture
rotP5 a = Rotate (negate (a * 180 / pi))

-- 画面の文字は ASCII だけ（∞ や − などは近い ASCII に直す）
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '∞' -> "inf"; '−' -> "-"; '×' -> "x"; '≈' -> "~"; '≤' -> "<="; '≥' -> ">="; '→' -> "->"; '←' -> "<-"
          '·' -> "."; '…' -> "..."; '✓' -> "OK"; '✗' -> "x"; 'π' -> "pi"; 'α' -> "alpha"; 'β' -> "b"; 'θ' -> "theta"
          'ω' -> "omega"; 'τ' -> "tau"; 'Δ' -> "d"; '°' -> " deg"; '²' -> "^2"; '³' -> "^3"; 'μ' -> "mu"; '±' -> "+-"
          'σ' -> "s"; 'φ' -> "phi"; 'ψ' -> "psi"; 'ε' -> "eps"; 'γ' -> "gamma"; 'λ' -> "lambda"; 'η' -> "eta"
          'Σ' -> "sum "; '√' -> "sqrt"; '≠' -> "!="; '↑' -> "^"; '↓' -> "v"; 'δ' -> "delta"; 'Π' -> "prod "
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

-- 中心 (x, y)、直径 d の点線の輪（太さ wt、線 on、すき間 off）
dashCircle :: Float -> Float -> Float -> Float -> Float -> Float -> Picture
dashCircle x y d wt on off =
  let r = max 0 d / 2
      k = max 24 (min 720 (ceiling (r * 2 * pi / 4))) :: Int
  in dashPath wt on off [ (x + r * cos t, y + r * sin t) | i <- [0 .. k], let t = 2 * pi * i2f i / i2f k ]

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

-- パネル（p5.js 版の角の丸い長方形）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Pictures [Color (col panelc) (rectTL x y w h), Color (col linec) (frameTL 1 x y w h)]

-- 左上の見出しと操作の説明（説明は幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (say t 30 38 22 (col ink) : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])

-- 点線の折れ線（太さ wt、線 on、すき間 off ピクセル）
dashPath :: Float -> Float -> Float -> [(Float, Float)] -> Picture
dashPath wt on off pts = Pictures (go 0 (zip pts (drop 1 pts)))
  where
    per = max 1 (on + off)
    go _ [] = []
    go ph (((x1, y1), (x2, y2)) : rest) =
      let l = hyp (x2 - x1) (y2 - y1)
          pieces = [ lineW wt (lerpP a) (lerpP b)
                   | k <- [0 .. ceiling ((l + ph) / per) :: Int]
                   , let s0 = i2f k * per - ph
                   , let a = max 0 s0
                   , let b = min l (s0 + on)
                   , b > a ]
          lerpP s = if l <= 0 then (x1, y1) else (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)
          ph' = let q = ph + l in q - per * i2f (floor (q / per) :: Int)
      in pieces ++ go ph' rest

-- ---- 四角の中だけに描く（p5.js 版の insetDraw。はみ出した部分を切りとる）
-- 絵の中の多角形・線・円を、画面の長方形 (x, y, w, h) で切る。文字は置く点が中にあるときだけ
insetDraw :: Float -> Float -> Float -> Float -> Picture -> Picture
insetDraw x y w h = clipGo (1, 0, 0, 1, 0, 0)
  where
    -- いまの座標 → 画面の座標 の変換 (a, b, c, d, e, f)：X = a u + b v + e、Y = c u + d v + f
    toS (a, b, c, d, e, f) (u, v) = (a * u + b * v + e, c * u + d * v + f)
    inside (px, py) = px >= x && px <= x + w && py >= y && py <= y + h
    clipGo m pic = case pic of
      Blank -> Blank
      Color c p -> Color c (clipGo m p)
      Pictures ps -> Pictures (map (clipGo m) ps)
      Translate tx ty p -> Translate tx ty (clipGo (comp m (1, 0, 0, 1, tx, ty)) p)
      Rotate deg p -> let r = deg * pi / 180 in Rotate deg (clipGo (comp m (cos r, sin r, negate (sin r), cos r, 0, 0)) p)
      Scale sx sy p -> Scale sx sy (clipGo (comp m (sx, 0, 0, sy, 0, 0)) p)
      Polygon ps -> polyIn m ps
      Line ps -> lineIn m ps
      Circle r -> lineIn m (circPts r)
      ThickCircle r wt -> if wt <= 0 then lineIn m (circPts r) else
        let o = circPts (r + wt / 2); i = circPts (max 0 (r - wt / 2))
        in Pictures (zipWith4' (\p1 p2 p3 p4 -> polyIn m [p1, p2, p3, p4]) o (drop 1 o) (drop 1 i) i)
      _ -> if inside (toS m (0, 0)) then pic else Blank
    comp (a, b, c, d, e, f) (a2, b2, c2, d2, e2, f2') = (a * a2 + b * c2, a * b2 + b * d2, c * a2 + d * c2, c * b2 + d * d2, a * e2 + b * f2' + e, c * e2 + d * f2' + f)
    circPts r = [ (r * cos t, r * sin t) | i <- [0 .. 48 :: Int], let t = 2 * pi * i2f i / 48 ]
    -- 多角形：画面の座標で切ってから、いまの座標に戻す
    polyIn m ps =
      let sp = map (toS m) ps
      in if all inside sp then Polygon ps else
           let cl = foldl' clipEdge sp [ (\(px, _) -> px >= x, \p q -> cross p q 0 x), (\(px, _) -> px <= x + w, \p q -> cross p q 0 (x + w))
                                       , (\(_, py) -> py >= y, \p q -> cross p q 1 y), (\(_, py) -> py <= y + h, \p q -> cross p q 1 (y + h)) ]
           in if length cl < 3 then Blank else Polygon (map (fromS m) cl)
    clipEdge pts (inP, isect) = if null pts then [] else
      concat [ if inP q then (if inP p then [q] else [isect p q, q]) else (if inP p then [isect p q] else [])
             | (p, q) <- zip (last pts : pts) pts ]
    cross (x1, y1) (x2, y2) axis v =
      let t = if axis == (0 :: Int) then (v - x1) / (x2 - x1) else (v - y1) / (y2 - y1)
          t' = if isNaN t || isInfinite t then 0 else t
      in (x1 + (x2 - x1) * t', y1 + (y2 - y1) * t')
    -- 線：線分ごとに切る
    lineIn m ps =
      let sp = map (toS m) ps
      in if all inside sp then Line ps else
           Pictures [ Line [fromS m a, fromS m b] | (p, q) <- zip sp (drop 1 sp), Just (a, b) <- [clipSeg p q] ]
    clipSeg (x1, y1) (x2, y2) =
      let dx = x2 - x1
          dy = y2 - y1
          edges = [(negate dx, x1 - x), (dx, x + w - x1), (negate dy, y1 - y), (dy, y + h - y1)]
          st Nothing _ = Nothing
          st (Just (t0, t1)) (p, q)
            | p == 0 = if q < 0 then Nothing else Just (t0, t1)
            | p < 0 = let r = q / p in if r > t1 then Nothing else Just (max t0 r, t1)
            | otherwise = let r = q / p in if r < t0 then Nothing else Just (t0, min t1 r)
      in case foldl' st (Just (0, 1)) edges of
           Just (t0, t1) | t1 > t0 -> Just ((x1 + t0 * dx, y1 + t0 * dy), (x1 + t1 * dx, y1 + t1 * dy))
           _ -> Nothing
    -- 画面の座標 → いまの座標（逆の変換）
    fromS (a, b, c, d, e, f) (px, py) =
      let det = a * d - b * c
          u = px - e
          v = py - f
      in if det == 0 then (0, 0) else ((d * u - b * v) / det, (a * v - c * u) / det)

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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col mint else col tailr)
