-- ============================================
-- 77-10 体がちがうロボットで共有 ─ 腕 A（関節 2 つ）のお手本だけで方策を学び、腕 B（関節 3 つ、長さもちがう）にも使う。
-- 上の段：方策の出力を「手先をどちらへ動かすか」（手先の空間）にしておき、各ロボットが自分のヤコビアンで関節の動きに直す → 両方とも届く。
-- 下の段：方策の出力を「関節をどう回すか」にすると、A ではうまくいっても、関節の数も長さもちがう B ではうまく移らない
-- 操作：クリック 目標を置く / スペース 次の目標 / R 腕を最初の姿勢に戻す / T 学習をやり直す
-- ============================================
{-# LANGUAGE BangPatterns #-}
{-# OPTIONS_GHC -O2 #-}                         -- 学習が重いので最適化を強く
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', isPrefixOf, sortBy)
import qualified Data.Sequence as Seq
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

linksA, linksB :: [Double]
linksA = [0.5, 0.42]                          -- ★ 腕 A の長さ（関節 2 つ）
linksB = [0.34, 0.3, 0.28]                    -- ★ 腕 B の長さ（関節 3 つ）

damp, vstep :: Double
damp = 0.05                                   -- ★ ヤコビアンで直すときの「ダンピング」（特異姿勢で暴れない）
vstep = 0.015                                 -- ★ 1 コマで手先が動ける距離

goals10 :: [(Double, Double)]
goals10 = [(0.45, 0.5), (-0.5, 0.4), (0.15, 0.78), (-0.2, 0.3), (0.65, 0.15)]   -- ★ 順番に出す目標（根元からの位置）

data World = World
  { wE, wJ   :: Seq.Seq (Vec, Vec)            -- お手本のデータ（手先の空間、関節の空間）
  , wNetE    :: !Mlp
  , wNetJ    :: !Mlp
  , wIt      :: !Int
  , wArms    :: [[Double]]                    -- 4 本の腕の関節の角度
  , wGoal    :: !(Double, Double)
  , wGIdx    :: !Int
  , wGTimer  :: !Int
  , wLossE   :: [Double]
  , wLossJ   :: [Double]
  , wTest    :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "77-10 Cross-embodiment" world1)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      let w = world1
          forced = sum (fmap (U.sum . fst) (wE w)) + sum (fmap (U.sum . fst) (wJ w))
      forced `seq` pure w { wTest = selfTest }
  , skStep  = \_ _ w -> pure (step w)
  , skDraw  = draw
  , skEvent = event }

world1 :: World
world1 =
  let (e, j) = makeData10 3
      (ne, nj) = initNets10 4
  in resetArms (World e j ne nj 0 [] (0.45, 0.5) 0 0 [] [] [])

-- 順運動学：根元 (0, 0) から、関節の点の列（最後が手先）
fk :: [Double] -> [Double] -> [(Double, Double)]
fk ls q = (0, 0) : go 0 0 0 (zip ls q)
  where go _ _ _ [] = []
        go a x y ((l, qi) : rest) = let a' = a + qi; x' = x + l * cos a'; y' = y + l * sin a' in (x', y') : go a' x' y' rest

tipOf :: [Double] -> [Double] -> (Double, Double)
tipOf ls q = lastOr (0, 0) (fk ls q)

-- ヤコビアン（2 × 関節の数）：手先の速さ = J × 関節の速さ
jac :: [Double] -> [Double] -> ([Double], [Double])
jac ls q =
  let n = length ls
      th = drop 1 (scanl (+) 0 (take n q))
      lt = zip ls th
      col0 j = foldl' (\s (l, t) -> s - l * sin t) 0 (drop j lt)
      col1 j = foldl' (\s (l, t) -> s + l * cos t) 0 (drop j lt)
  in ([ col0 j | j <- [0 .. n - 1] ], [ col1 j | j <- [0 .. n - 1] ])

-- ダンピングつき最小二乗：dq = Jᵀ (J Jᵀ + λ² I)⁻¹ v
dls :: ([Double], [Double]) -> (Double, Double) -> [Double]
dls (j0, j1) (v0, v1) =
  let a = foldl' (\s x -> s + x * x) (damp * damp) j0
      b = foldl' (\s (x, y) -> s + x * y) 0 (zip j0 j1)
      d = foldl' (\s x -> s + x * x) (damp * damp) j1
      det = a * d - b * b
      u0 = (d * v0 - b * v1) / det
      u1 = (negate b * v0 + a * v1) / det
  in zipWith (\x y -> x * u0 + y * u1) j0 j1

-- お手本：まっすぐ目標へ
expertV :: (Double, Double) -> (Double, Double) -> (Double, Double)
expertV (ex, ey) (gx', gy') =
  let dx = gx' - ex; dy = gy' - ey; l = hypot dx dy
  in if l > vstep then (dx / l * vstep, dy / l * vstep) else (dx, dy)

randGoal :: R (Double, Double)
randGoal = do
  r <- rndRange 0.25 0.85
  a <- rndRange 0.1 (pi - 0.1)
  pure (r * cos a, r * sin a)

-- 腕 A を動かしたお手本から 2 種類のデータを作る
makeData10 :: Int -> (Seq.Seq (Vec, Vec), Seq.Seq (Vec, Vec))
makeData10 sd = withSeed sd (foldlR episode (Seq.empty, Seq.empty) [1 .. 300 :: Int])
  where
    episode (de, dj) _ = do
      q0 <- rndRange (-0.3) 2.6
      q1 <- rndRange 0.3 2.4
      g@(g0, g1) <- randGoal
      let go (ae, aj) q t
            | t >= (30 :: Int) = (ae, aj)
            | otherwise =
                let ee@(e0, e1) = tipOf linksA q
                    v@(v0, v1) = expertV ee g
                    dq = dls (jac linksA q) v
                    q' = zipWith (+) q dq
                    qa = at' q 0 0; qb = at' q 1 0
                in go (ae Seq.|> (vec2 ((g0 - e0) * 3) ((g1 - e1) * 3), vec2 (v0 / vstep) (v1 / vstep)),     -- 手先の空間：目標までの差 → 手先の速さ
                       aj Seq.|> (U.fromList [qa - 1.2, qb - 1.2, g0 * 2, g1 * 2], vec2 (at' dq 0 0 / vstep) (at' dq 1 0 / vstep))) q' (t + 1)   -- 関節の空間
      pure (go (de, dj) [q0, q1] 0)

vec2 :: Double -> Double -> Vec
vec2 a b = U.fromList [a, b]

initNets10 :: Int -> (Mlp, Mlp)
initNets10 sd = withSeed sd $ do
  a <- mlpNew [2, 16, 16, 2] 1
  b <- mlpNew [4, 32, 32, 2] 1
  pure (a, b)

-- 手先の空間の方策 → 自分のヤコビアンで関節の動きに
actEE :: Mlp -> [Double] -> [Double] -> (Double, Double) -> [Double]
actEE net ls q (g0, g1) =
  let (e0, e1) = tipOf ls q
      o = mlpOutF net (vec2 ((g0 - e0) * 3) ((g1 - e1) * 3))
  in dls (jac ls q) (vecAt o 0 * vstep, vecAt o 1 * vstep)

-- 関節の空間の方策（関節 3 つめは方策に出力がない → 0）
actJ :: Mlp -> [Double] -> [Double] -> (Double, Double) -> [Double]
actJ net ls q (g0, g1) =
  let o = mlpOutF net (U.fromList [at' q 0 0 - 1.2, at' q 1 0 - 1.2, g0 * 2, g1 * 2])
  in [ if i < 2 then vecAt o i * vstep else 0 | i <- [0 .. length ls - 1] ]

stepArm :: [Double] -> [Double] -> [Double]
stepArm = zipWith (\v d -> v + clampv d (-0.1) 0.1)

resetArms :: World -> World
resetArms w = w { wArms = [[0.9, 1.4], [0.6, 0.9, 0.8], [0.9, 1.4], [0.6, 0.9, 0.8]], wGTimer = -150 }   -- 最初の目標は少し長めに

train10 :: World -> Int -> World
train10 w0 k = foldl' one w0 [1 .. k]
  where
    one w _ =
      let ne = Seq.length (wE w); nj = Seq.length (wJ w)
          pairs = withSeed (777 + wIt w) (replicateR 32 (do { a <- rndInt ne; b <- rndInt nj; pure (a, b) }))
          netE = mlpTrainF (wNetE w) (seqPick (wE w) (map fst pairs)) 0.005
          netJ = mlpTrainF (wNetJ w) (seqPick (wJ w) (map snd pairs)) 0.005
          it = wIt w + 1
          first300 d = take 300 (foldr (:) [] d)
          w' = w { wNetE = netE, wNetJ = netJ, wIt = it }
      in if it `mod` 50 == 0 then w' { wLossE = wLossE w ++ [mlpLoss netE (first300 (wE w))], wLossJ = wLossJ w ++ [mlpLoss netJ (first300 (wJ w))] } else w'

armLs :: [[Double]]
armLs = [linksA, linksB, linksA, linksB]

step :: World -> World
step w0 =
  let w1 = if wIt w0 < 4000 then train10 w0 12 else w0
      gt = wGTimer w1 + 1
      w2 = if gt > 300 then let gi = (wGIdx w1 + 1) `mod` length goals10 in w1 { wGIdx = gi, wGoal = at' goals10 gi (0, 0), wGTimer = 0 } else w1 { wGTimer = gt }
      arms = [ stepArm q (if k < 2 then actEE (wNetE w2) ls q (wGoal w2) else actJ (wNetJ w2) ls q (wGoal w2)) | (k, ls, q) <- zip3 [0 :: Int ..] armLs (wArms w2) ]
  in w2 { wArms = arms }

panelXY :: Int -> (Float, Float)
panelXY k = (30 + i2f (k `mod` 2) * 330, 100 + i2f (k `div` 2) * 340)

draw :: Env -> World -> Picture
draw env w = view env (
  [ whiteboard env
  , hudTitle env "Sharing across bodies: one end-effector-space policy on two arms with different joints"
      "click place a goal   Space next goal   R arms back to the start pose   T retrain   (trained only on arm A's demos)" ]
  ++ [ panel k | k <- [0 .. 3] ]
  ++ [ lossPlot (G (rx + 30) 130 480 110 0 1 0 1) (wLossE w) mblue "end-effector policy loss (arm A demos, log)"
     , lossPlot (G (rx + 30) 300 480 110 0 1 0 1) (wLossJ w) mred "joint-space policy loss (arm A demos, log)"
     , note ("Trained " ++ show (wIt w) ++ " steps (both only on arm A's " ++ show (Seq.length (wE w)) ++ " demo pairs)") (rx + 30) 472 ink 14 ]
  ++ paras (rx + 30) 500
       [ ("End-effector (hand) space: the policy only learns \"gap to goal -> which way to move the hand\". It does not know the arm's shape, so any arm can use it. "
          ++ "Each robot turns it into joint motion with its own body: Jacobian J, dq = J^T (J J^T + lambda^2 I)^-1 v.", dimc)
       , ("Joint space: the policy learns \"A's joint angles -> how to turn A's joints\", so it is tied to A's lengths and number of joints. "
          ++ "On B there is no output for the 3rd joint, and the same angles put the hand elsewhere -> it does not head to the goal.", dimc)
       , ("When one model learns from many robots' data (cross-embodiment), a shared way of writing actions matters.", ink) ]
  ++ [ drawSelfTest env (wTest w) ])
  where
    rx = 720
    titles = ["Arm A (2 joints), hand space", "Arm B (3 joints), same policy", "Arm A, joint-space policy", "Arm B, same (joints 1-2 only)"]
    cols = [mblue, mblue, mred, mred]
    paras x y0 ps = snd (foldl' (\(y, acc) (t, c) -> let ls = wrapText 490 14 t in (y + 18.2 * i2f (length ls) + 10, acc ++ [ note l x (y + 18.2 * i2f i) c 14 | (i, l) <- zip [0 :: Int ..] ls ])) (y0, []) ps)
    panel k =
      let (px, py) = panelXY k
          s = 300
          ox = px + s / 2
          oy = py + s - 30
          sc = s * 0.5
          ls = at' armLs k linksA
          pts = fk ls (at' (wArms w) k [])
          (e0, e1) = lastOr (0, 0) pts
          (g0, g1) = wGoal w
          d = hypot (e0 - g0) (e1 - g1)
          sp (x, y) = (ox + f2 x * sc, oy - f2 y * sc)
          c = at' cols k ink
      in Pictures (
           [ Color (col whiteC) (rectTL px py s s), Color (col linec) (frameTL 1 px py s s) ]
           ++ [ Color (col gridc) (thickPath 1 [ (ox + r * sc * cos a, oy - r * sc * sin a) | j <- [0 .. 40 :: Int], let a = pi * i2f j / 40 ]) | r <- [0.25, 0.5, 0.75, 1] ]
           ++ [ Color (col c) (Pictures (zipWith (\a b -> lineW 7 (sp a) (sp b)) pts (drop 1 pts))) ]
           ++ [ Color (col ink) (Pictures [ let (x, y) = sp p in circleAt x y 10 | p <- pts ]) ]
           ++ [ let (x, y) = sp (g0, g1) in Color (col mgreen) (ringAt x y 22 3)
              , note (at' titles k "") (px + 10) (py + 22) c 14
              , note ("distance to goal " ++ fmtN d 3 ++ (if d < 0.03 then "   reached" else "")) (px + 10) (py + 44) (if d < 0.03 then mgreen else dimc) 14 ])

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (MouseButton LeftButton) Down _ pos ->
    let (mx, my) = toP5 env pos
        hit = [ (px, py) | k <- [0 .. 3], let (px, py) = panelXY k, mx > px && mx < px + 300 && my > py && my < py + 300 ]
        setGoal ww (px, py) =
          let g0 = realToFrac ((mx - px - 150) / 150) :: Double
              g1 = realToFrac ((py + 270 - my) / 150)
              r = hypot g0 g1
              g = if r > 0.9 then (g0 * 0.9 / r, g1 * 0.9 / r) else (g0, g1)
          in ww { wGoal = g, wGTimer = 0 }
    in pure (foldl' setGoal w hit)
  EventKey (SpecialKey KeySpace) Down _ _ -> let gi = (wGIdx w + 1) `mod` length goals10 in pure w { wGIdx = gi, wGoal = at' goals10 gi (0, 0), wGTimer = 0 }
  EventKey (Char c) Down _ _
    | c == 'r' || c == 'R' -> pure (resetArms w)
    | c == 't' || c == 'T' -> let (ne, nj) = initNets10 (4 + envFrame env) in pure (resetArms w { wNetE = ne, wNetJ = nj, wIt = 0, wLossE = [], wLossJ = [] })
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 学習が進んでから、腕 B の目標をいろいろな所にクリックしよう。手先の空間の方策は届く？
-- 2. linksB を [0.2, 0.2, 0.2, 0.2]（関節 4 つ）にすると？（上の段はそのまま動く。下の段は？ resetArms の最初の姿勢も 4 つに）
-- 3. damp を 0 にして、腕をまっすぐ伸ばした所に目標を置くとどうなる？
-- 4. 関節の空間の方策を B でも使うには、何が必要だろう？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let worst = withSeed 1 $ foldlR (\wst ls -> foldlR (\wst2 _ -> do
                  q <- mapM (const (rndRange (-2) 2)) ls
                  let (j0, j1) = jac ls q
                      h = 1e-6
                      n = length ls
                      one acc j = let qp = modifyAt j (+ h) q
                                      qm = modifyAt j (subtract h) q
                                      (a0, a1) = tipOf ls qp
                                      (b0, b1) = tipOf ls qm
                                  in maxN (maxN acc (abs ((a0 - b0) / (2 * h) - at' j0 j 0))) (abs ((a1 - b1) / (2 * h) - at' j1 j 0))
                  pure (foldl' one wst2 [0 .. n - 1])) wst [1 .. 5 :: Int]) 0 [linksA, linksB]
      q2 = [0.7, 1.1, 0.5]
      jb@(jb0, jb1) = jac linksB q2
      v = (0.01, -0.005)
      dq = dls jb v
      jdq0 = foldl' (\s (x, d) -> s + x * d) 0 (zip jb0 dq)
      jdq1 = foldl' (\s (x, d) -> s + x * d) 0 (zip jb1 dq)
      g0 = at' goals10 0 (0, 0)
      reachArm act = [ let qq = nTimes 400 (\q -> stepArm q (act ls q)) q0
                           (e0, e1) = tipOf ls qq
                       in hypot (e0 - fst g0) (e1 - snd g0)
                     | (i, q0) <- zip [0 :: Int ..] [[0.9, 1.4], [0.6, 0.9, 0.8]], let ls = if i == 1 then linksB else linksA ]
      reachBoth = all (< 0.01) (reachArm (\ls q -> dls (jac ls q) (expertV (tipOf ls q) g0)))
      (de, _) = makeData10 3
      (ne0, _) = initNets10 4
      (netE, gc) = withSeed 5 $ do
        n <- foldlR (\nn _ -> do { i1 <- replicateR 32 (rndInt (Seq.length de)); pure (mlpTrainF nn (seqPick de i1) 0.005) }) ne0 [1 .. 600 :: Int]
        small <- mlpNew [2, 6, 6, 2] 1
        pure (n, mlpGradCheck small (take 5 (foldr (:) [] de)))
      dist = reachArm (\ls q -> actEE netE ls q g0)
  in [ ("両方の腕：ヤコビアン = 手先の位置の中心差分（誤差 < 1e-6）", worst < 1e-6)
     , ("ダンピングつき最小二乗：J × dq がほぼ v（曲がった姿勢で相対誤差 < 3%）", jb `seq` hypot (jdq0 - fst v) (jdq1 - snd v) < 0.03 * hypot (fst v) (snd v))
     , ("お手本の手先の動き（まっすぐ目標へ）を、両方の腕が自分のヤコビアンで実行すると届く", reachBoth)
     , ("腕 A のお手本で学んだ手先の空間の方策が、決まった目標に A も B も届く（0.03 以内）", at' dist 0 1 < 0.03 && at' dist 1 1 < 0.03)
     , ("手先の空間の方策の勾配 = 中心差分（相対誤差 < 1e-4）", gc < 1e-4) ]

-- ---- 道具（速い版の小さなネット：道具の mlpOut・mlpGrads・mlpTrain と同じ計算・同じ足す順番で、ループを直接書いたもの）
sumFrom :: Int -> Int -> Double -> (Int -> Double) -> Double   -- acc + f a + f (a+1) + … + f (b−1)（左から順に）
sumFrom a b acc0 f = go a acc0
  where go !j !acc = if j >= b then acc else go (j + 1) (acc + f j)
{-# INLINE sumFrom #-}

forN :: Monad m => Int -> (Int -> m ()) -> m ()
forN n f = go 0 where go !i = when (i < n) (f i >> go (i + 1))
{-# INLINE forN #-}

mlpForwardF :: Mlp -> Vec -> [Vec]
mlpForwardF net x = scanl one x (zip [0 ..] (mlLayers net))
  where
    nl = length (mlLayers net)
    one h (li, l) = let ni = mlNin l; w = mlW l; b = mlB l
                    in if U.length h < ni then U.replicate (mlNout l) 0 else
                       U.generate (mlNout l) (\i -> let s = sumFrom 0 ni (U.unsafeIndex b i) (\j -> U.unsafeIndex w (i * ni + j) * U.unsafeIndex h j)
                                                    in if li < nl - 1 then tanh s else s)

mlpOutF :: Mlp -> Vec -> Vec
mlpOutF net x = lastOr x (mlpForwardF net x)

mlpGradsF :: Mlp -> [(Vec, Vec)] -> (Vec -> Vec -> Vec) -> [(Vec, Vec)]
mlpGradsF net samples dyOf = runST $ do
  let ls = mlLayers net
      nL = length ls
  gs <- mapM (\l -> do { a <- UM.replicate (mlNin l * mlNout l) 0; b <- UM.replicate (mlNout l) 0; pure (a, b) }) ls
  let lgs = zip ls gs
  forM_ samples $ \(x, y) -> do
    let acts = mlpForwardF net x
        dy = dyOf (lastOr x acts) y
        back _ [] = pure ()
        back g ((li, inp, (l, (gW, gb))) : rest) = do
          let ni = mlNin l; w = mlW l
          gin <- UM.replicate ni 0
          forN (mlNout l) $ \i -> do
            let r = i * ni
                gi = vecAt g i
            UM.unsafeModify gb (+ gi) i
            forN ni $ \j -> do
              UM.unsafeModify gW (+ gi * vecAt inp j) (r + j)
              UM.unsafeModify gin (+ U.unsafeIndex w (r + j) * gi) j
          when (li > 0) $ forN ni $ \j -> UM.unsafeModify gin (* (1 - vecAt inp j * vecAt inp j)) j
          g' <- U.freeze gin
          back g' rest
    back dy (reverse (zip3 [0 :: Int ..] acts lgs))
  _ <- pure nL
  mapM (\(a, b) -> do { a' <- U.freeze a; b' <- U.freeze b; pure (a', b') }) gs

mlpTrainF :: Mlp -> [(Vec, Vec)] -> Double -> Mlp
mlpTrainF net batch lr = mlpAdam net (mlpGradsF net batch (\o y -> U.imap (\i v -> v - vecAt y i) o)) lr (i2d (max 1 (length batch)))

seqPick :: Seq.Seq a -> [Int] -> [a]          -- 番号の列で取り出す（範囲の外の番号は飛ばす）
seqPick d ks = [ x | k <- ks, Just x <- [Seq.lookup k d] ]

nTimes :: Int -> (a -> a) -> a -> a           -- f を n 回（1 回ずつ計算しながら）
nTimes n f x0 = go n x0 where go !k !x = if k <= 0 then x else go (k - 1) (f x)

-- ==================================================
-- ここから下は「VLA の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- 日本語の単語は画面では英語（つなぎの語はローマ字）で書く（glossTok）
-- ==================================================
-- ---- 色と小さな道具（研究室のホワイトボード：白い板、黒っぽいマーカー、青・赤・緑のマーカー）
type RGB = (Float, Float, Float)

bgc, ink, mblue, mred, mgreen, morng, mpurp, dimc, panelc, linec, gridc, whiteC :: RGB
bgc = (250, 250, 246)                         -- 背景（ホワイトボード）
ink = (38, 42, 50)                            -- 文字（黒っぽいマーカー）
mblue = (30, 86, 196)
mred = (210, 52, 44)
mgreen = (46, 160, 86)
morng = (226, 128, 24)
mpurp = (126, 70, 176)
dimc = (112, 118, 128)
panelc = (240, 242, 246)
linec = (196, 202, 212)
gridc = (236, 239, 244)
whiteC = (255, 255, 255)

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

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

f2 :: Double -> Float                         -- 描くときの Float（NaN は 0）
f2 v = if isFin v then realToFrac v else 0

i2f :: Int -> Float
i2f = fromIntegral

i2d :: Int -> Double
i2d = fromIntegral

-- ホワイトボードの薄い方眼（40 ピクセルごと）
whiteboard :: Env -> Picture
whiteboard env = Color (col gridc) (Pictures (
  [ Line [(x, 0), (x, envH env)] | k <- [0 .. floor (envW env / 40) :: Int], let x = 40 * i2f k, x < envW env ] ++
  [ Line [(0, y), (envW env, y)] | k <- [0 .. floor (envH env / 40) :: Int], let y = 40 * i2f k, y < envH env ]))

-- 0〜1 → 白 → 青（注意の重みの色）
heatCol :: Double -> RGB
heatCol v0 = let v = f2 (clampv v0 0 1) in (250 - 220 * v, 250 - 164 * v, 246 - 50 * v)

-- −1〜1 → 赤 ・ 白 ・ 青（符号のある数）
divCol :: Double -> RGB
divCol v0 = let v = f2 (clampv v0 (-1) 1) in
  if v >= 0 then (250 - 220 * v, 250 - 164 * v, 246 - 50 * v) else (250 + 40 * v, 250 + 198 * v, 246 + 202 * v)

-- JavaScript の Math.round（.5 は大きいほうへ）と Math.floor
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

floorI :: Double -> Int
floorI v = if isNaN v || isInfinite v then 0 else floor (clampv v (-1e15) 1e15)

-- Math.max・Math.min と同じく NaN が混じったら NaN
maxN, minN :: Double -> Double -> Double
maxN a b = if isNaN a || isNaN b then 0 / 0 else max a b
minN a b = if isNaN a || isNaN b then 0 / 0 else min a b

-- 角度を −π〜π に（p5.js 版の wrapAng と同じく、2π を引く・足すをくり返す）
wrapAng :: Double -> Double
wrapAng a0
  | not (isFin a0) = a0
  | otherwise = up (down a0)
  where
    down a = if a > pi then down (a - 2 * pi) else a
    up a = if a < -pi then up (a + 2 * pi) else a

-- 平均（空なら 0）
meanOf :: [Double] -> Double
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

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


-- 1 つの並びの Adam：(新しい P, M, V)
adamVec :: Double -> Double -> Double -> Double -> Vec -> Vec -> Vec -> Vec -> (Vec, Vec, Vec)
adamVec c1 c2 lr nb p g m v =
  let gi i = clampv (vecAt g i / nb) (-50) 50
      m' = U.imap (\i mi -> 0.9 * mi + (1 - 0.9) * gi i) m
      v' = U.imap (\i vi -> let q = gi i in 0.999 * vi + (1 - 0.999) * q * q) v
      p' = U.imap (\i pi' -> pi' - (lr * U.unsafeIndex m' i / c1) / (sqrt (U.unsafeIndex v' i / c2) + 1e-8)) p
  in (p', m', v')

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


rndRange :: Double -> Double -> R Double       -- a〜b の一様乱数
rndRange a b = do u <- rnd; pure (a + (b - a) * u)

rndInt :: Int -> R Int                       -- 0〜n−1 の整数（p5.js 版の rndInt(n)）
rndInt n = do u <- rnd; pure (min (n - 1) (floor (u * i2d n)))

-- 並びをまぜる（後ろから、0〜i の番号と入れかえる）
shuffleArr :: [a] -> R [a]
shuffleArr xs0 = go (Seq.fromList xs0) (length xs0 - 1)
  where
    go s i | i <= 0 = pure (foldr (:) [] s)
           | otherwise = do
               j <- rndInt (i + 1)
               let a = Seq.index s i
                   b = Seq.index s j
               go (Seq.update j a (Seq.update i b s)) (i - 1)

-- 別の用事で乱数を使う（p5.js 版の rngPush(s) … rngPop()）：種 s の列で計算して、今の列は進めない
rngLocal :: Int -> R a -> R a
rngLocal s m = R (\g -> (fst (runR m (rngOf s)), g))

-- 長さ n、sc 倍の正規分布の乱数の並び
randArr :: Int -> Double -> R Vec
randArr n sc = fmap U.fromList (replicateR n (fmap (* sc) randn))

type Vec = U.Vector Double

vecAt :: Vec -> Int -> Double                 -- i 番目（はみ出したら 0）
vecAt v i = if i >= 0 && i < U.length v then U.unsafeIndex v i else 0

-- ---- 小さなニューラルネット（tanh の隠れ層、出力は線形）。勾配は手で書いた逆伝播、最適化は Adam
-- 層の重み mlW の i * 入力の数 + j 番目 = 入力 j → 出力 i。mlMW … は Adam の m・v
data MLayer = MLayer { mlNin, mlNout :: !Int, mlW, mlB, mlMW, mlVW, mlMB, mlVB :: !Vec }

data Mlp = Mlp { mlLayers :: [MLayer], mlT :: !Int }

mlpNew :: [Int] -> Double -> R Mlp
mlpNew sizes wscale = do
  ls <- mapM (\(nin, nout) -> do
                 let sc = wscale / sqrt (i2d nin)
                 w <- randArr (nout * nin) sc
                 let z n = U.replicate n 0
                 pure (MLayer nin nout w (z nout) (z (nout * nin)) (z (nout * nin)) (z nout) (z nout)))
             (zip sizes (drop 1 sizes))
  pure (Mlp ls 0)

-- 戻り値 acts：acts !! 0 = 入力、acts !! k = k 層目の出力（最後が答え）
mlpForward :: Mlp -> Vec -> [Vec]
mlpForward net x = scanl one x (zip [0 ..] (mlLayers net))
  where
    nl = length (mlLayers net)
    one h (li, l) = U.generate (mlNout l) (\i ->
      let r = i * mlNin l
          s = foldl' (\acc j -> acc + U.unsafeIndex (mlW l) (r + j) * vecAt h j) (U.unsafeIndex (mlB l) i) [0 .. mlNin l - 1]
      in if li < nl - 1 then tanh s else s)

mlpOut :: Mlp -> Vec -> Vec
mlpOut net x = lastOr x (mlpForward net x)

-- 勾配：サンプル (x, y) を順に。dyOf 出力 y = ∂損失/∂出力。層ごとの (∂W, ∂b)
mlpGrads :: Mlp -> [(Vec, Vec)] -> (Vec -> Vec -> Vec) -> [(Vec, Vec)]
mlpGrads net samples dyOf = runST $ do
  let ls = mlLayers net
  gs <- mapM (\l -> do { a <- UM.replicate (mlNin l * mlNout l) 0; b <- UM.replicate (mlNout l) 0; pure (a, b) }) ls
  forM_ samples $ \(x, y) -> do
    let acts = mlpForward net x
        dy = dyOf (lastOr x acts) y
        back g li = when (li >= 0) $ do
          let l = at' ls li (headOr undefinedLayer ls)
              inp = at' acts li U.empty
              (gW, gb) = at' gs li (headOr (error "mlp") gs)
          gin <- UM.replicate (mlNin l) 0
          forM_ [0 .. mlNout l - 1] $ \i -> do
            let r = i * mlNin l
                gi = vecAt g i
            UM.modify gb (+ gi) i
            forM_ [0 .. mlNin l - 1] $ \j -> do
              UM.modify gW (+ gi * vecAt inp j) (r + j)
              UM.modify gin (+ U.unsafeIndex (mlW l) (r + j) * gi) j
          when (li > 0) $ forM_ [0 .. mlNin l - 1] $ \j -> UM.modify gin (* (1 - vecAt inp j * vecAt inp j)) j
          g' <- U.freeze gin
          back g' (li - 1)
    back dy (length ls - 1)
  mapM (\(a, b) -> do { a' <- U.freeze a; b' <- U.freeze b; pure (a', b') }) gs
  where undefinedLayer = MLayer 0 0 U.empty U.empty U.empty U.empty U.empty U.empty

-- Adam（勾配は nb 個の平均にする）
mlpAdam :: Mlp -> [(Vec, Vec)] -> Double -> Double -> Mlp
mlpAdam net gs lr nb =
  let t = mlT net + 1
      c1 = 1 - 0.9 ** i2d t
      c2 = 1 - 0.999 ** i2d t
      upd l (gW, gb) =
        let (w', mw', vw') = adamVec c1 c2 lr nb (mlW l) gW (mlMW l) (mlVW l)
            (b', mb', vb') = adamVec c1 c2 lr nb (mlB l) gb (mlMB l) (mlVB l)
        in l { mlW = w', mlB = b', mlMW = mw', mlVW = vw', mlMB = mb', mlVB = vb' }
  in Mlp (zipWith upd (mlLayers net) gs) t

-- 平均二乗誤差 ½ mean (y − ŷ)²
mlpLoss :: Mlp -> [(Vec, Vec)] -> Double
mlpLoss net xys =
  let s = foldl' (\acc (x, y) -> let o = mlpOut net x in foldl' (\a i -> let e = vecAt o i - vecAt y i in a + 0.5 * (e * e)) acc [0 .. U.length o - 1]) 0 xys
  in if null xys then 0 else s / i2d (length xys)

-- ミニバッチ（サンプルの並び）で 1 回学習
mlpTrain :: Mlp -> [(Vec, Vec)] -> Double -> Mlp
mlpTrain net batch lr = mlpAdam net (mlpGrads net batch (\o y -> U.imap (\i v -> v - vecAt y i) o)) lr (i2d (max 1 (length batch)))

-- 逆伝播の勾配 = 中心差分（相対誤差の最大）
mlpGradCheck :: Mlp -> [(Vec, Vec)] -> Double
mlpGradCheck net xys =
  let n = i2d (length xys)
      gs = mlpGrads net xys (\o y -> U.imap (\i v -> (v - vecAt y i) / n) o)
      h = 1e-5
      ls = mlLayers net
      withL li l' = net { mlLayers = setAt li l' ls }
      one worst (li, l, isB) =
        let p = if isB then mlB l else mlW l
            g = (if isB then snd else fst) (at' gs li (U.empty, U.empty))
            setP v = if isB then l { mlB = v } else l { mlW = v }
            st = max 1 (U.length p `div` 7)
        in foldl' (\wst i -> let k = U.unsafeIndex p i
                                 lp = mlpLoss (withL li (setP (p U.// [(i, k + h)]))) xys
                                 lm = mlpLoss (withL li (setP (p U.// [(i, k - h)]))) xys
                                 fd = (lp - lm) / (2 * h)
                                 gi = vecAt g i
                             in maxN wst (abs (fd - gi) / maxN 1e-6 (abs fd + abs gi))) worst [0, st .. U.length p - 1]
  in foldl' one 0 [ (li, l, isB) | (li, l) <- zip [0 ..] ls, isB <- [False, True] ]

-- ---- グラフの道具：G { 左上 x y, 幅 w, 高さ h, x の範囲 x0〜x1, y の範囲 y0〜y1 }
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX :: G -> Double -> Float
gX g v = gx g + f2 (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g

gY :: G -> Double -> Float
gY g v = gy g + gh g - f2 (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

-- 白い枠と目盛り（目盛りの数は有効数字 4 桁）、x 軸と y 軸の名前
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures
  [ Color (col whiteC) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Color (col linec) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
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
drawCurve g arr c sw = drawCurveXs g arr (col c) sw i2d

-- arr !! i を x = xOf i に
drawCurveXs :: G -> [Double] -> Color -> Float -> (Int -> Double) -> Picture
drawCurveXs g arr c sw xOf =
  let n = length arr
      stride = max 1 ((n + 599) `div` 600)
      pts = [ (gX g (xOf i), gY g v) | (i, v) <- zip [0 ..] arr, i `mod` stride == 0, isFin v ]
  in Color c (if sw <= 1 then (case pts of { (_ : _ : _) -> Line pts; _ -> Blank }) else polyline sw pts)

-- 凡例：items = [(色, 名前)]
legend :: Float -> Float -> [(RGB, String)] -> Picture
legend x y items = Pictures [ Pictures [ Color (col c) (rectTL x (yy - 5) 16 10), sayLM s (x + 22) yy 14 (col ink) ] | (k, (c, s)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]

-- 矢印（色 c、太さ sw、矢じりの大きさ hs）
arrowLine :: RGB -> Float -> (Float, Float) -> (Float, Float) -> Float -> Picture
arrowLine c sw (x1, y1) (x2, y2) hs =
  let l0 = hyp (x2 - x1) (y2 - y1)
      l = if l0 == 0 || isNaN l0 then 1 else l0
      ux = (x2 - x1) / l
      uy = (y2 - y1) / l
  in Color (col c) (Pictures
       [ lineW sw (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
       , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ])

-- Math.log10（10 のべきはぴったり）
log10J :: Double -> Double
log10J v = let r = log v / log 10
               k = i2d (jsRound r)
           in if isFin r && 10 ** k == v then k else r

-- 学習曲線（縦は対数）
lossPlot :: G -> [Double] -> RGB -> String -> Picture
lossPlot g hist c lbl =
  let pos = [ v | v <- hist, v > 0, isFin v ]
      (lo, hi) = if null pos then (0.01, 1) else (minimum pos, maximum pos)
      l0 = i2d (floorI (log10J lo))
      l1 = max (l0 + 1) (i2d (ceiling' (log10J hi)))
      ceiling' v = negate (floorI (negate v))
      gg = g { gx0 = 0, gx1 = max 10 (i2d (length hist)), gy0 = l0, gy1 = l1 }
  in Pictures
       [ plotAxes gg "training steps" lbl [0, gx1 gg] []
       , Pictures [ sayRM ("1e" ++ show (e :: Int)) (gx g - 4) (gY gg (i2d e)) 14 (col dimc) | e <- [round l0 .. round l1] ]
       , drawCurve gg (map (\v -> log10J (maxN v 1e-12)) hist) c 2 ]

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
          'ω' -> "w"; 'τ' -> "tau"; 'Δ' -> "d"; '°' -> " deg"; '²' -> "^2"; '³' -> "^3"; 'μ' -> "mu"; '±' -> "+-"
          'σ' -> "s"; 'φ' -> "phi"; 'ψ' -> "psi"; 'ε' -> "eps"; 'γ' -> "gamma"; 'λ' -> "lambda"; 'ᵀ' -> "^T"; '√' -> "sqrt"; '≠' -> "!="; '⁴' -> "^4"; '⇔' -> "<->"; '▶' -> ">"; '「' -> "\""; '」' -> "\""; '（' -> "("; '）' -> ")"; '：' -> ":"; '、' -> ","; '。' -> "."; '　' -> "  "; '⊙' -> "*"; '↑' -> "Up"; '↓' -> "Down"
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

-- 幅 w で折り返す note（行の間は大きさ × 1.3）
noteWrap :: String -> Float -> Float -> Float -> RGB -> Float -> Picture
noteWrap s x y w c sz = Pictures [ note ln x (y + i2f i * max 14 sz * 1.3) c sz | (i, ln) <- zip [0 :: Int ..] (wrapText w (max 14 sz) s) ]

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
frameTL wt x y w h = thickPath wt [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y - wt / 2)]

hyp :: Float -> Float -> Float
hyp a b = sqrt (a * a + b * b)

-- 太さ wt の線分
lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture
lineW = thickLine

-- 線分を長方形 (bx, by, bw, bh) の中だけに切る（はみ出す部分を描かない。リャン-バースキー法）
clipSeg :: (Float, Float, Float, Float) -> (Float, Float) -> (Float, Float) -> Maybe ((Float, Float), (Float, Float))
clipSeg (bx, by, bw, bh) (x1, y1) (x2, y2) =
  let dx = x2 - x1
      dy = y2 - y1
      edges = [(-dx, x1 - bx), (dx, bx + bw - x1), (-dy, y1 - by), (dy, by + bh - y1)]
      step Nothing _ = Nothing
      step (Just (t0, t1)) (p, q)
        | p == 0 = if q < 0 then Nothing else Just (t0, t1)
        | p < 0 = let r = q / p in if r > t1 then Nothing else Just (max t0 r, t1)
        | otherwise = let r = q / p in if r < t0 then Nothing else Just (t0, min t1 r)
  in case foldl' step (Just (0, 1)) edges of
       Just (t0, t1) | not (isNaN x1 || isNaN y1 || isNaN x2 || isNaN y2) -> Just ((x1 + t0 * dx, y1 + t0 * dy), (x1 + t1 * dx, y1 + t1 * dy))
       _ -> Nothing

-- 長方形の中だけに描く線分（太さ wt）
lineIn :: (Float, Float, Float, Float) -> Float -> (Float, Float) -> (Float, Float) -> Picture
lineIn box wt a b = maybe Blank (uncurry (lineW wt)) (clipSeg box a b)

-- 点 (x, y) が長方形 (bx, by, bw, bh) の中か（左上を含み、右下を含まない）
inBox :: (Float, Float) -> (Float, Float, Float, Float) -> Bool
inBox (mx, my) (bx, by, bw, bh) = mx >= bx && mx < bx + bw && my >= by && my < by + bh

-- パネル（p5.js 版の角の丸い長方形）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Pictures [Color (col panelc) (rectTL x y w h), Color (col linec) (frameTL 1 x y w h)]

-- 左上の見出しと操作の説明（説明は幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (say t 30 38 22 (col ink) : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])

-- p5.js の rotate(a)（y が下向きの画面で、時計回りに a ラジアン）
rotP5 :: Float -> Picture -> Picture
rotP5 a = Rotate (negate (a * 180 / pi))

-- 点線の折れ線（太さ wt、線 on、すき間 off ピクセル）
dashPath :: Float -> Float -> Float -> [(Float, Float)] -> Picture
dashPath wt on off pts = Pictures (go 0 (zip pts (drop 1 pts)))
  where
    per = on + off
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

-- 中心 (x, y)、幅 w、高さ h のだ円の枠（太さ wt）
ellipseRing :: Float -> Float -> Float -> Float -> Float -> Picture
ellipseRing x y w h wt = thickPath wt [ (x + w / 2 * cos t, y + h / 2 * sin t) | k <- [0 .. 48 :: Int], let t = i2f k / 48 * 2 * pi ]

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
drawSelfTest env rs = drawSelfTestAt (envW env - 200) (envH env - 14) rs

drawSelfTestAt :: Float -> Float -> [(String, Bool)] -> Picture
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col mgreen else col mred)
