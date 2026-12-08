-- ============================================
-- 08 自分の作風を少しだけ足す（LoRA）─ まず 5 つの形（条件 1〜5）を描く拡散モデルを学習する（もとのモデル）。
-- つぎに、もとの重み W は固定したまま、条件が入る最初の層に小さな差分 ΔW = B·A（B は 出力 × r、A は r × 入力。r はとても小さい）だけを足して、
-- 新しい作風「輪」（条件 6）の例 6 枚だけで学習する。B は 0 から始めるので、学習の前はもとのモデルとまったく同じ。
-- 学習する数は全部の重みのごく一部。F で「全部の重みを学習」に切りかえると、6 枚に引っぱられて、もとの形がくずれやすい
-- 操作：L 今すぐ微調整を始める　1〜4 ランク r（1・2・4・8）　F LoRA ／ 全部を学習　R 微調整をやり直す　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
{-# OPTIONS_GHC -O2 #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2, blue, orange)
import Control.Exception (evaluate)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl', sortBy)
import Data.Ord (comparing)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32, Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

res8, hid8, base8n, tune8n, new8, ncond8 :: Int
res8 = 12                                     -- ★ 画像の大きさ
hid8 = 128                                    -- ★ かくれ層
base8n = 6000                                 -- ★ もとのモデルの学習回数
tune8n = 1200                                 -- ★ 微調整の回数
new8 = 6                                      -- ★ 新しい例の数
ncond8 = 6                                    -- 条件の数（5 つの形 + 新しい作風）

lr8, lrl8, lrf8, gw8 :: Double
lr8 = 2e-3                                    -- ★ 学習率
lrl8 = 2e-3                                   -- ★ 微調整の学習率（LoRA）
lrf8 = 1e-3                                   -- ★ 微調整の学習率（全部を学習）
gw8 = 2                                       -- ★ 生成のガイダンスの強さ

basePerFrame :: Int
basePerFrame = 2                              -- ★ もとのモデルの 1 フレームの学習の回数（p5.js 版は 3。画面を止めないために 2）

ranks8 :: [Int]
ranks8 = [1, 2, 4, 8]                         -- ★ ランクの候補

-- LoRA：もとの重み W0（預ける）と、小さな A（r × 入力）・B（出力 × r）、その Adam の状態
data Lora = Lora { loR :: !Int, loW0, loA, loB, loMA, loVA, loMB, loVB :: !Vec, loT :: !Int }

-- 微調整したモデル：全部を学習（Nothing）か LoRA（Just）。tnNet の最初の層の W = W0 + B·A
data Tuned = Tuned { tnNet :: !Mlp, tnLora :: Maybe Lora }

-- 生成の鎖と、その条件（0〜5）
data GCh = GCh { gcCh :: !Chain, gcC :: !Int }

-- 確かめる 64 組（画像, 条件, t, ノイズ）
data Probe = Probe { pbX, pbC :: !Vec, pbT :: !Int, pbE :: !Vec }

data World = World
  { wSet    :: !ShapeSet
  , wConds  :: !(V.Vector Vec)
  , wNew    :: !(V.Vector Vec)
  , wNewC   :: !(V.Vector Vec)
  , wBase   :: !Mlp
  , wTuned  :: Maybe Tuned
  , wPhase, wSteps, wTSteps, wRk :: !Int
  , wFull   :: !Bool
  , wRng    :: !Rng
  , wHist   :: [Double]                       -- 微調整の損失（新しいものが先頭、最大 1200）
  , wOld    :: [Double]                       -- もとの 5 つの形での損失（古いものから）
  , wOldRef :: !Double
  , wProbe  :: [Probe]
  , wGenB, wGenT :: [GCh]
  , wTest   :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "88-08 LoRA fine-tuning" world0)
  { skBack  = col wall
  , skStart = \_ -> do
      printSelfTest selfTest
      forceSet (wSet world0)
      pure world0 { wTest = selfTest }
  , skStep  = \env _ w -> pure (step env w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 =
  let set = makeShapeSet 1000 8 (setOpt res8)
      conds = V.map (hot8 . spShape) (ssSpecs set)
      sp = withSeed 808 (replicateR new8 (fmap (\s -> s { spShape = 5 }) (randomSpec 5)))   -- 新しい作風：輪
      probe = withSeed 809 (replicateR 64 (do { i <- rndInt 1000; t <- fmap (1 +) (rndInt tSteps); e <- randnVec (res8 * res8); pure (Probe (ssXs set V.! i) (conds V.! i) t e) }))
  in World set conds (V.fromList [ makeSprite s res8 False | s <- sp ]) (V.replicate new8 (hot8 5))
           (mlpNew [res8 * res8 + tFeat + ncond8, hid8, hid8, res8 * res8] 81) Nothing 0 0 0 1 False (rngOf 880) [] [] 0 probe (startGen8) [] []

hot8 :: Int -> Vec
hot8 k = U.generate ncond8 (\i -> if i == k then 1 else 0)

-- LoRA は条件が入る最初の層だけに入れる。もとの重みを W0 として預け、A（小さな乱数）と B（0）を用意する
loraNew :: Mlp -> Int -> Int -> Tuned
loraNew base r seed =
  let la = headOr (Layer 0 0 U.empty U.empty U.empty U.empty U.empty U.empty) (mLs base)
      ni = lNi la
      no = lNo la
      a = U.fromListN (r * ni) (map (/ sqrt (i2d ni)) (withSeed seed (replicateR (r * ni) randn)))
      z n = U.replicate n 0
      lo = Lora r (lW la) a (z (no * r)) (z (r * ni)) (z (r * ni)) (z (no * r)) (z (no * r)) 0
  in Tuned (loraApply lo base) (Just lo)

-- 最初の層の W = W0 + B·A（ほかの層はもとのまま）
loraApply :: Lora -> Mlp -> Mlp
loraApply lo net = net { mLs = modifyAt 0 (\la -> let ni = lNi la; r = loR lo in
                     la { lW = U.generate (lNo la * ni) (\q -> let (j, i) = q `divMod` ni
                                                                   s = foldl' (\acc k -> acc + loB lo U.! (j * r + k) * loA lo U.! (k * ni + i)) 0 [0 .. r - 1]
                                                               in loW0 lo U.! q + s) }) (mLs net) }

-- W の勾配 G から：B の勾配 = G·Aᵀ、A の勾配 = Bᵀ·G
loraGrads :: Lora -> Int -> Int -> Vec -> (Vec, Vec)
loraGrads lo ni no gW =
  let r = loR lo
      gB = U.generate (no * r) (\q -> let (j, k) = q `divMod` r in sumOf [ gW U.! (j * ni + i) * loA lo U.! (k * ni + i) | i <- [0 .. ni - 1] ])
      gA = U.generate (r * ni) (\q -> let (k, i) = q `divMod` ni in sumOf [ loB lo U.! (j * r + k) * gW U.! (j * ni + i) | j <- [0 .. no - 1] ])
  in (gA, gB)

-- B 枚の損失と、W の勾配（重みはまだ動かさない）
lossBatch8 :: Mlp -> V.Vector Vec -> V.Vector Vec -> Int -> R (Double, Grads)
lossBatch8 net xs cs b = do
  let d = U.length (V.head xs)
  draws <- replicateR b $ do
    i <- rndInt (V.length xs)
    t <- fmap (1 +) (rndInt tSteps)
    e <- randnVec d
    pure (i, t, e)
  let ins = [ denoiserIn (noisyAt (xs V.! i) t e) t (cs V.! i) | (i, t, e) <- draws ]
      tg = V.fromList [ xs V.! i | (i, _, _) <- draws ]
      (gs, outs, _) = mlpAccum net ins (\k o -> U.zipWith (\v x -> 2 * (v - x) / i2d d) o (tg V.! k))
      l = foldl' (\s (o, x) -> U.foldl' (\a e -> a + (e * e) / i2d d / i2d b) s (U.zipWith (-) o x)) 0 (zip outs (V.toList tg))
  pure (l, gs)

-- 1 回の微調整（LoRA なら A と B だけを Adam で動かし、W を作り直す。全部なら全部の重みを Adam で）
tuneStep :: Tuned -> V.Vector Vec -> V.Vector Vec -> Int -> Double -> R (Tuned, Double)
tuneStep tn xs cs b lr = do
  (l, gs) <- lossBatch8 (tnNet tn) xs cs b
  case tnLora tn of
    Nothing -> pure (tn { tnNet = mlpAdam lr (1 / i2d b) gs (tnNet tn) }, l)
    Just lo -> do
      let la = headOr (Layer 0 0 U.empty U.empty U.empty U.empty U.empty U.empty) (mLs (tnNet tn))
          (gA, gB) = loraGrads lo (lNi la) (lNo la) (fst (headOr (U.empty, U.empty) gs))
          t = loT lo + 1
          (a', ma, va) = adamVec lr t (1 / i2d b) (loA lo) gA (loMA lo) (loVA lo)
          (b', mb, vb) = adamVec lr t (1 / i2d b) (loB lo) gB (loMB lo) (loVB lo)
          lo' = lo { loA = a', loB = b', loMA = ma, loVA = va, loMB = mb, loVB = vb, loT = t }
      pure (Tuned (loraApply lo' (tnNet tn)) (Just lo'), l)

countParams8 :: Mlp -> Int -> (Int, Int)
countParams8 net r =
  let la = headOr (Layer 0 0 U.empty U.empty U.empty U.empty U.empty U.empty) (mLs net)
  in (sum [ lNo l * lNi l + lNo l | l <- mLs net ], r * (lNi la + lNo la))

probeLoss8 :: [Probe] -> Mlp -> Double
probeLoss8 ps net = sumOf [ U.foldl' (\s e -> s + e * e / i2d (U.length o)) 0 (U.zipWith (-) o (pbX p))
                          | p <- ps, let o = mlpOut net (denoiserIn (noisyAt (pbX p) (pbT p) (pbE p)) (pbT p) (pbC p)) ] / i2d (length ps)

-- 6 行（条件 1〜6）× 4 枚
startGen8 :: [GCh]
startGen8 = [ GCh (chainFresh (res8 * res8) (800 + c * 10 + k)) c | c <- [0 .. ncond8 - 1], k <- [0 .. 3] ]

startTune :: World -> World
startTune w = w { wTuned = Just (if wFull w then Tuned (wBase w) Nothing else loraNew (wBase w) (wRk w) 820), wTSteps = 0, wHist = [], wOld = []
                , wOldRef = probeLoss8 (wProbe w) (wBase w), wPhase = 1, wGenT = startGen8 }

-- n 段だけ進める（ガイダンス w = gw8）。全部終わったら True
adv8 :: Mlp -> Int -> [GCh] -> ([GCh], Bool)
adv8 net n g =
  let go _ [] = []
      go k (c : cs) = if chT (gcCh c) > 0 && k < n
                        then c { gcCh = chainStep (\x t -> cfgEps (predEps net x t (hot8 (-1))) (predEps net x t (hot8 (gcC c))) gw8) (gcCh c) } : go (k + 1) cs
                        else c : go k cs
      g' = go (0 :: Int) g
  in (g', all ((== 0) . chT . gcCh) g')

step :: Env -> World -> World
step env w0 =
  let w1 = if wPhase w0 == 0
             then let tr ww _ = let ((net, _, _), g) = runWith (wRng ww) (diffTrainBatch (wBase ww) (ssXs (wSet ww)) (Just (wConds ww)) 16 (if wSteps ww < 4500 then lr8 else lr8 / 3) tOpt { toDrop = 0.15 })
                                in ww { wBase = net, wRng = g, wSteps = wSteps ww + 1 }
                      ww = foldl' tr w0 [1 .. basePerFrame]
                  in if wSteps ww >= base8n then startTune ww else ww
             else case wTuned w0 of
               Just tn | wTSteps w0 < tune8n ->
                 let tr (t0, ww) _ = let ((t1, l), g) = runWith (wRng ww) (tuneStep t0 (wNew ww) (wNewC ww) 6 (if wFull ww then lrf8 else lrl8))
                                     in (t1, ww { wRng = g, wHist = take tune8n (l : wHist ww), wTSteps = wTSteps ww + 1 })
                     (tn', ww) = foldl' tr (tn, w0) [1 .. 3 :: Int]
                 in ww { wTuned = Just tn', wOld = if envFrame env `mod` 20 == 0 then wOld ww ++ [probeLoss8 (wProbe ww) (tnNet tn')] else wOld ww }
               _ -> w0
      (gb, doneB) = adv8 (wBase w1) (if wPhase w1 == 0 then 24 else 12) (wGenB w1)
      w2 = w1 { wGenB = if doneB && wPhase w1 == 0 then startGen8 else gb }
  in case wTuned w2 of
       Just tn | wPhase w2 == 1 -> let (gt, doneT) = adv8 (tnNet tn) 16 (wGenT w2) in w2 { wGenT = if doneT then startGen8 else gt }
       _ -> w2

-- JavaScript の toLocaleString（3 けたごとにカンマ）
commas :: Int -> String
commas n = let s = show n
               grp = reverse (go (reverse s))
               go xs = case splitAt 3 xs of
                 (a, []) -> a
                 (a, rest) -> a ++ "," ++ go rest
           in grp

smooth8 :: [Double] -> Int -> [Double]
smooth8 a w = let av = V.fromList a
                  go i s = if i >= V.length av then [] else
                    let s1 = s + av V.! i
                        s2 = if i >= w then s1 - av V.! (i - w) else s1
                    in s2 / i2d (min (i + 1) w) : go (i + 1) s2
              in go 0 0

draw :: Env -> World -> Picture
draw env w = view env
  ( [ board env
    , hudTitle env "Add your own style a little (LoRA): keep the weights, train only a small difference B.A"
        ("L start fine-tuning now   1-4 rank r (now " ++ show (wRk w) ++ ")   F LoRA / train all (now: " ++ (if wFull w then "train all" else "LoRA") ++ ")   R redo fine-tuning   S save") ]
  ++ concat [ note (if side == 1 then (if wPhase w == 1 then (if wFull w then "Model with all weights trained" else "Model fine-tuned with LoRA") else "Not fine-tuned yet") else "Base model") x0 (y0 - 14) (if side == 1 then orange else blue) 14 :
              (if side == 1 && wPhase w == 0 then [] else
                 [ drawPix (chX (gcCh c)) (x0 + i2f (k `mod` 4) * (cs + 6)) (y0 + i2f (k `div` 4) * (cs + 10)) cs res8 False | (k, c) <- zip [0 :: Int ..] g ])
            | side <- [0 :: Int, 1], let g = if side == 1 then wGenT w else wGenB w, let x0 = 140 + i2f side * 250, let y0 = 140 ]
  ++ [ note ("cond " ++ show (c + 1)) 20 (140 + i2f c * 54 + 20) (if c == 5 then orange else ink) 14 | c <- [0 .. ncond8 - 1] ]
  ++ [ note (at' rowsName c "") 20 (140 + i2f c * 54 + 38) (if c == 5 then orange else dimc) 14 | c <- [0 .. ncond8 - 1] ]
  ++ [ note "Examples of the new style (only these are used)" 140 482 ink 14 ]
  ++ [ drawPix x (140 + i2f k * 50) 492 42 res8 False | (k, x) <- zip [0 :: Int ..] (V.toList (wNew w)) ]
  ++ (if wPhase w == 0
        then [ note ("1. Training the base model: " ++ show (wSteps w) ++ " / " ++ show base8n ++ " (5 shapes; condition 6 never used)") rx 150 ink 14
             , progressBar rx 164 500 (i2d (wSteps w) / i2d base8n) ""
             , note "When done it moves to 2. fine-tuning (L to go now)" rx 196 dimc 14 ]
        else [ note ("2. Fine-tuning: " ++ show (wTSteps w) ++ " / " ++ show tune8n ++ " (only the " ++ show new8 ++ " new examples)" ++ (if wTSteps w >= tune8n then "  done" else "")) rx 150 ink 14
             , note ("trained numbers: " ++ (if wFull w then commas pcFull ++ " (all)" else commas pcLo ++ " (" ++ fmtN (100 * i2d pcLo / i2d pcFull) 2 ++ "% of " ++ commas pcFull ++ ")")) rx 174 (if wFull w then orange else blue) 15
             , note (if wFull w then "All layers' weights move" else "r = " ++ show (wRk w) ++ ": r x (in + out) numbers in the first layer. The base W never changes") rx 196 dimc 14 ])
  ++ [ plotAxes g1 "fine-tuning steps" "loss on the new examples (ring)" [0, gx1 g1] [0, 0.2, 0.4]
     , drawCurve g1 (smooth8 (reverse (wHist w)) 30) orange 2
     , plotAxes g2 "time" "loss on the 5 base shapes (old skill)" [0, gx1 g2] [0, read (fmtN (gy1 g2) 2)] ]
  ++ (if wPhase w == 1
        then [ Color (col blue) (Line [(gx g2, gY g2 (wOldRef w)), (gx g2 + gw g2, gY g2 (wOldRef w))])
             , drawCurve g2 (wOld w) orange 2
             , note "blue line = before fine-tuning" (gx g2 + 8) (gY g2 (wOldRef w) - 6) blue 14 ]
        else [])
  ++ [ note "LoRA is W + B.A. B starts at 0, so before training it is exactly the base model" rx 664 ink 14
     , note "Few numbers move, so the old skill is hard to break" rx 686 dimc 14
     , note "Larger r learns more but breaks more (compare with F = train all)" rx 706 dimc 14
     , note "Real models often put LoRA in the attention layers" rx 726 dimc 14
     , drawSelfTest env (wTest w) ] )
  where
    cs = 44
    rx = 680
    rowsName = ["circle", "square", "triangle", "cross", "line", "ring (new)"]
    (pcFull, pcLo) = countParams8 (wBase w) (wRk w)
    g1 = G (rx + 40) 240 480 150 0 (i2d tune8n) 0 0.4
    g2 = G (rx + 40) 450 480 150 0 (i2d (max 10 ((tune8n + 59) `div` 60))) 0 (maxL ([0.1, wOldRef w * 2.5] ++ wOld w))

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (Char c) Down _ _
    | (c == 'l' || c == 'L') && wPhase w == 0 -> pure (startTune w)
    | c >= '1' && c <= '4' -> let w1 = w { wRk = at' ranks8 (fromEnum c - fromEnum '1') 1 } in pure (if wPhase w == 1 then startTune w1 else w1)
    | c == 'f' || c == 'F' -> let w1 = w { wFull = not (wFull w) } in pure (if wPhase w == 1 then startTune w1 else w1)
    | (c == 'r' || c == 'R') && wPhase w == 1 -> pure (startTune w)
    | c == 's' || c == 'S' -> saveSvg "lora_finetune" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. r = 1 と r = 8 で、「輪」の描け方と、もとの 5 つの形の損失をくらべよう
-- 2. F で全部を学習にすると、もとの形（とくに円）はどうなる？ 学習する数は何倍？
-- 3. ★ new8 を 2 にすると？ 例が少なすぎると、何が起きる？
-- 4. 作家が「自分の絵」だけで小さな差分を学習する ─ 便利だが、他人の絵で同じことをすると？（スライドの「作品・データ・権利」）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let ds = makeShapeSet 60 80 (setOpt res8)
      cs = V.map (hot8 . spShape) (ssSpecs ds)
      bn = mlpNew [res8 * res8 + tFeat + ncond8, 16, 16, res8 * res8] 9
      tn = loraNew bn 2 3
      inp = denoiserIn (ssXs ds V.! 0) 10 (cs V.! 0)
      o1 = mlpOut bn inp
      o2 = mlpOut (tnNet tn) inp
      lw net l = maybe U.empty lW (headOr Nothing (map Just (drop l (mLs net))))
      wb = intHash [lw bn 0]
      loOf t = maybe (Lora 0 U.empty U.empty U.empty U.empty U.empty U.empty U.empty 0) id (tnLora t)
      w0 = intHash [loW0 (loOf tn)]
      biases t = intHash (map lB (mLs (tnNet t)))
      w12 t = intHash [lw (tnNet t) 1, lw (tnNet t) 2]
      xs6 = V.take 6 (ssXs ds)
      cs6 = V.take 6 cs
      (tn', ls) = withSeed 81 $ foldlR (\(t, acc) _ -> do { (t', l) <- tuneStep t xs6 cs6 6 3e-3; pure (t', acc ++ [l]) }) (tn, []) [1 .. 40 :: Int]
      l0 = take 5 ls
      l1 = drop 5 ls
      lo' = loOf tn'
      ni = lNi (headOr (Layer 0 0 U.empty U.empty U.empty U.empty U.empty U.empty) (mLs bn))
      we = foldl' max 0 [ abs (lw (tnNet tn') 0 U.! i - loW0 lo' U.! i - s) | i <- [0, 7 .. 399], let j = i `div` ni, let c = i `mod` ni
                                                                        , let s = sumOf [ loB lo' U.! (j * 2 + q) * loA lo' U.! (q * ni + c) | q <- [0, 1] ] ]
      -- A・B の勾配 = 差分
      lo2a = loOf (loraNew bn 2 4)
      lo2 = lo2a { loB = U.generate (U.length (loB lo2a)) (\i -> 0.05 * sin (i2d i)) }
      net2 = loraApply lo2 bn
      ep = withSeed 82 (randnVec (res8 * res8))
      x1 = ssXs ds V.! 1
      xin = denoiserIn (noisyAt x1 9 ep) 9 (cs V.! 1)
      lf lo = U.sum (U.map (\e -> e * e) (U.zipWith (-) (mlpOut (loraApply lo bn) xin) x1))
      (gs, _, _) = mlpAccum net2 [xin] (\_ o -> U.zipWith (\v x -> 2 * (v - x)) o x1)
      (gA, gB) = loraGrads lo2 ni 16 (fst (headOr (U.empty, U.empty) gs))
      bumpA k h = lo2 { loA = loA lo2 U.// [(k, loA lo2 U.! k + h)] }
      bumpB k h = lo2 { loB = loB lo2 U.// [(k, loB lo2 U.! k + h)] }
      ge = foldl' max 0 [ relErr fd g | (isA, k) <- [(True, 7), (True, 150), (False, 11), (False, 3), (True, 300)]
                                      , let bump = if isA then bumpA else bumpB
                                      , let fd = (lf (bump k 1e-6) - lf (bump k (-1e-6))) / 2e-6
                                      , let g = (if isA then gA else gB) U.! k, abs fd + abs g > 1e-8 ]
      (pcFull, pcLo) = countParams8 bn 2
      want = 2 * (res8 * res8 + tFeat + ncond8 + 16)
  in [ ("B = 0 のとき、LoRA のモデルの出力はもとのモデルとまったく同じ", intHash [o1] == intHash [o2] && U.and (U.zipWith (==) o1 o2))
     , ("微調整で動くのは A と B だけ（もとの W0・ほかの層・かたよりは同じ、A と B は変わる）"
       , intHash [loW0 lo'] == w0 && biases tn' == biases tn && w12 tn' == w12 tn && intHash [loA lo'] /= intHash [loA (loOf tn)] && intHash [loB lo'] /= intHash [loB (loOf tn)])
     , ("使う重み W = W0 + B·A（ずれ " ++ toExpN 1 we ++ "）。もとのモデルの W は書きかわらない", we < 1e-12 && wb == intHash [lw bn 0])
     , ("微調整すると、新しい例での損失が下がる（" ++ fmtN (meanOf l0) 3 ++ " → " ++ fmtN (meanOf (drop (length l1 - 5) l1)) 3 ++ "）", meanOf (drop (length l1 - 5) l1) < 0.8 * meanOf l0)
     , ("A と B の勾配（G·Aᵀ と Bᵀ·G）= 差分（相対誤差 " ++ toExpN 1 ge ++ " < 1e-4）", ge < 1e-4)
     , ("学習する数 = r ×（最初の層の入力 + 出力）= " ++ show want ++ "（全部の " ++ show pcFull ++ " よりずっと少ない）", pcLo == want && pcLo * 3 < pcFull) ]

-- ==================================================
-- ここから下は「生成 AI の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（ギャラリーの白い壁：グラファイトの文字、作品ラベルの青、合図のオレンジ）
type RGB = (Float, Float, Float)

type Vec = U.Vector Double                    -- 数の列（画像・ベクトル）

wall, ink, blue, orange, okc, badc, dimc, panelc, linec, paper :: RGB
wall = (245, 243, 239)                        -- 背景（白い壁）
ink = (40, 42, 47)                            -- 文字（グラファイト）
blue = (47, 92, 154)                          -- 作品ラベルの青
orange = (226, 106, 28)                       -- 合図のオレンジ
okc = (38, 128, 84)
badc = (196, 52, 40)
dimc = (118, 121, 128)
panelc = (255, 255, 255)
linec = (214, 209, 200)
paper = (251, 250, 247)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- 0〜255 の小数を画素の 1 バイトに（p5.js の pixels と同じく、丸めてはさむ）
w8 :: Double -> Word8
w8 v = if isNaN v then 0 else fromIntegral (max 0 (min 255 (round v :: Int)))

-- 白い壁と、下に床のふち（p5.js 版の wallBg）
board :: Env -> Picture
board env = Pictures [Color (col wall) (rectTL 0 0 (envW env) (envH env)), Color (makeColorI 232 229 223 255) (rectTL 0 (envH env - 6) (envW env) 6)]

-- 枠だけの長方形（p5.js 版の frameBox）
frameBox :: Float -> Float -> Float -> Float -> Picture
frameBox x y w h = Color (col linec) (frameTL 1 x y w h)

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


-- 文字列を sep でつなぐ（JavaScript の join）
joinWith :: String -> [String] -> String
joinWith sep xs = case xs of
  [] -> ""
  (x : rest) -> x ++ concatMap (sep ++) rest

-- 最後の n 個だけ覚える（新しいものが先頭）。平均は meanOf
pushLast :: Int -> a -> [a] -> [a]
pushLast n v xs = take n (v : xs)

-- リストの要素を全部、今すぐ計算する
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs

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


-- 長さ n の標準正規分布の列（p5.js 版の randnVec）
randnVec :: Int -> R Vec
randnVec n = fmap (U.fromListN n) (replicateR n randn)

-- ---- 小さな図形の画像（学習データ）。本物の画像は使わず、ここで 1 枚ずつ描いて作る
-- 値は −1（紙の白）〜 +1（インク）。色つきは R, G, B の 3 面（白い紙 = +1, +1, +1）
shapeNames, sizeNames, colorNames :: [String]
shapeNames = ["circle", "square", "triangle", "cross", "line"]
sizeNames = ["small", "big"]
colorNames = ["red", "blue", "green", "yellow"]

inkRGB :: [(Double, Double, Double)]          -- 0〜1
inkRGB = [(0.80, 0.16, 0.13), (0.14, 0.32, 0.74), (0.10, 0.56, 0.30), (0.94, 0.72, 0.06)]

inkCh :: Int -> Int -> Double                 -- 色 c の ch 番目の面（0 R、1 G、2 B）
inkCh c ch = let (r, g, b) = at' inkRGB c (0, 0, 0) in if ch == 0 then r else if ch == 1 then g else b

-- 図形の設計図：形、大きさ、色、ずれ x・y、向き
data Spec = Spec { spShape, spSize, spCol :: !Int, spJx, spJy :: !Double, spAng :: !Int }

-- 乱数を引く順番はいつも同じ：形 → 大きさ → 色 → ずれ x → ずれ y → 向き
randomSpec :: Int -> R Spec
randomSpec nShape = do
  sh <- rndInt nShape
  sz <- rndInt 2
  c <- rndInt 4
  jx <- rndRange (-1) 1
  jy <- rndRange (-1) 1
  an <- rndInt 4
  pure (Spec sh sz c jx jy an)

-- 中心からのずれ (dx, dy)（y は下向き）、半分の大きさ s
insideShape :: Spec -> Double -> Double -> Double -> Bool
insideShape sp dx dy s = case spShape sp of
  0 -> dx * dx + dy * dy <= s * s
  1 -> abs dx <= 0.82 * s && abs dy <= 0.82 * s
  2 -> dy >= negate s && dy <= 0.8 * s && abs dx <= (dy + s) / 1.8
  3 -> (abs dx <= 0.32 * s && abs dy <= s) || (abs dy <= 0.32 * s && abs dx <= s)
  5 -> let r2 = dx * dx + dy * dy in r2 <= s * s && r2 >= 0.36 * s * s   -- 輪（08 の「新しい作風」でだけ使う）
  _ -> let a = (i2d (spAng sp) * pi) / 4
           al = dx * cos a + dy * sin a
           pe = negate dx * sin a + dy * cos a
       in abs al <= 1.1 * s && abs pe <= max 0.6 (0.26 * s)

-- 各ピクセルのうち図形がおおう割合（4 × 4 の点で数える）→ 長さ res × res
coverOf :: Spec -> Int -> Vec
coverOf sp res =
  let rd = i2d res
      s = rd * (if spSize sp /= 0 then 0.36 else 0.23)
      cx = rd / 2 + spJx sp
      cy = rd / 2 + spJy sp
  in U.generate (res * res) $ \q ->
       let (y, x) = q `divMod` res
           n = length [ () | sy <- [0 .. 3 :: Int], sx <- [0 .. 3 :: Int]
                           , insideShape sp (i2d x + (i2d sx + 0.5) / 4 - cx) (i2d y + (i2d sy + 0.5) / 4 - cy) s ]
       in i2d n / 16

-- 1 枚の画像（rgb なら長さ 3·res²：R の面、G の面、B の面）
makeSprite :: Spec -> Int -> Bool -> Vec
makeSprite sp res rgb =
  let c = coverOf sp res
      p = res * res
  in if not rgb then U.map (\v -> 2 * v - 1) c
     else U.generate (3 * p) (\q -> let (ch, i) = q `divMod` p
                                        v = c U.! i
                                    in 2 * ((1 - v) + v * inkCh (spCol sp) ch) - 1)

-- 学習データの作り方：画像の大きさ、色つきか、形の種類の数、形ごとの割合、使うかどうかの決まり
data SetOpt = SetOpt { soRes :: !Int, soRgb :: !Bool, soNShape :: !Int, soWeights :: Maybe [Double], soAllow :: Spec -> Bool }

setOpt :: Int -> SetOpt
setOpt res = SetOpt res False 5 Nothing (const True)

data ShapeSet = ShapeSet { ssXs :: !(V.Vector Vec), ssSpecs :: !(V.Vector Spec), ssRes :: !Int }

-- 種 seed から n 枚（ふだんの乱数の列は動かさない）
makeShapeSet :: Int -> Int -> SetOpt -> ShapeSet
makeShapeSet n seed opt =
  let go !tries acc k
        | k >= n || tries >= n * 50 = pure (reverse acc)
        | otherwise = do
            sp0 <- randomSpec (soNShape opt)
            sp <- case soWeights opt of
              Nothing -> pure sp0
              Just ws -> do                   -- 形を割合で選び直す（乱数を 1 つ余分に引く）
                u <- rnd
                let tot = sumOf ws
                    pick kk acc' (w : rest) = let a = acc' + w / tot in if u < a || null rest then kk else pick (kk + 1) a rest
                    pick kk _ [] = kk
                pure sp0 { spShape = pick 0 0 ws }
            if soAllow opt sp then go (tries + 1) (sp : acc) (k + 1) else go (tries + 1) acc k
      specs = withSeed seed (go (0 :: Int) [] 0)
  in ShapeSet (V.fromList [ makeSprite s (soRes opt) (soRgb opt) | s <- specs ]) (V.fromList specs) (soRes opt)

-- 学習データを先に全部作っておく（最初のフレームが止まらないように）
forceSet :: ShapeSet -> IO ()
forceSet s = evaluate (V.foldl' (\a x -> a + U.sum x) 0 (ssXs s)) >> pure ()


-- 値を 1e-6 に丸めた整数の列のハッシュ（FNV-1a 32 ビット）。同じ中身なら同じ数
intHash :: [Vec] -> Word32
intHash = foldl' (\h a -> U.foldl' one h a) 0x811c9dc5
  where
    one h v = let q = fromIntegral (floorI (v * 1e6 + 0.5)) :: Word32
              in foldl' (\hh k -> (hh `xor` ((q `shiftR` (8 * k)) .&. 255)) * 16777619) h [0 .. 3]

-- ---- 小さな画像を大きく描く（1 ピクセル = 1 マス。ぼかさない）
drawPix :: Vec -> Float -> Float -> Float -> Int -> Bool -> Picture
drawPix arr x y sz res rgb =
  let p = res * res
      g i = outAt arr i
      px xx yy =
        let i = yy * res + xx
        in if rgb then (w8 ((g i + 1) * 127.5), w8 ((g (p + i) + 1) * 127.5), w8 ((g (2 * p + i) + 1) * 127.5))
           else let t = clampv ((g i + 1) / 2) 0 1
                    (pr, pg, pb) = paper
                    (ir, ig, ib) = ink
                    mix a b = w8 (realToFrac a + realToFrac (b - a) * t)
                in (mix pr ir, mix pg ig, mix pb ib)
  in Pictures [ imgPic x y sz sz res res px, Color (col linec) (frameTL 1 (x - 0.5) (y - 0.5) (sz + 1) (sz + 1)) ]

-- 画像を (x, y) から幅 dw・高さ dh に広げて描く（f x y = 色）
imgPic :: Float -> Float -> Float -> Float -> Int -> Int -> (Int -> Int -> (Word8, Word8, Word8)) -> Picture
imgPic x y dw dh iw ih f =
  if iw <= 0 || ih <= 0 then Blank
  else Translate (x + dw / 2) (y + dh / 2) (Scale (dw / i2f iw) (negate dh / i2f ih) (pixelImage iw ih 1 f))

-- 進み具合のバー（0〜1）
progressBar :: Float -> Float -> Float -> Double -> String -> Picture
progressBar x y w v lab = Pictures
  [ Color (col linec) (rectTL x y w 8), Color (col blue) (rectTL x y (w * f2 (clampv v 0 1)) 8)
  , if null lab then Blank else note lab x (y - 6) dimc 14 ]

-- ---- 小さなニューラルネット（全結合、かくれ層は ReLU、出力はそのまま）。逆伝播は手書き、学習は Adam
data Layer = Layer { lNi, lNo :: !Int, lW, lB, lMW, lVW, lMB, lVB :: !Vec }
data Mlp = Mlp { mLs :: ![Layer], mT :: !Int }

type Grads = [(Vec, Vec)]                     -- 層ごとの（W の勾配, b の勾配）

-- 大きさ [入力, かくれ…, 出力]、重みは種 seed の正規乱数 × √(2/入力)
mlpNew :: [Int] -> Int -> Mlp
mlpNew sizes seed = withSeed seed $ do
  ls <- mapM (\(ni, no) -> do
                ws <- replicateR (no * ni) randn
                let sc = sqrt (2 / i2d ni)
                    z k = U.replicate k 0
                pure (Layer ni no (U.fromListN (no * ni) (map (* sc) ws)) (z no) (z (no * ni)) (z (no * ni)) (z no) (z no)))
              (zip sizes (drop 1 sizes))
  pure (Mlp ls 0)

-- 戻り値：各層の出力の列（最初が入力、最後が答え）。逆伝播で使う
mlpForward :: Mlp -> Vec -> [Vec]
mlpForward m x0 = go x0 (mLs m)
  where
    go a [] = [a]
    go a (la : rest) =
      let ni = lNi la
          w = lW la
          b = lB la
          lastL = null rest
          o = U.generate (lNo la) $ \j ->
                let s0 = dotFrom (U.unsafeIndex b j) w (j * ni) a ni
                in if lastL || s0 > 0 then s0 else 0
      in a : go o rest

-- s0 + Σ w[r + i]·a[i]（i = 0〜n−1、左から順に足す）
dotFrom :: Double -> Vec -> Int -> Vec -> Int -> Double
dotFrom s0 w r a n = go 0 s0
  where go !i !s = if i >= n then s else go (i + 1) (s + U.unsafeIndex w (r + i) * U.unsafeIndex a i)
{-# INLINE dotFrom #-}

mlpOut :: Mlp -> Vec -> Vec
mlpOut m x = lastOr U.empty (mlpForward m x)

-- 何枚かの入力について、出力の勾配 dOut k 出力 から重みの勾配を足しこむ。戻り値：(勾配, 各入力の出力, 各入力の勾配)
mlpAccum :: Mlp -> [Vec] -> (Int -> Vec -> Vec) -> (Grads, [Vec], [Vec])
mlpAccum m inputs dOutOf = runST $ do
  gs <- mapM (\la -> (,) <$> UM.replicate (lNo la * lNi la) 0 <*> UM.replicate (lNo la) 0) (mLs m)
  res <- mapM (\(k, x) -> do
                 let acts = mlpForward m x
                     out = lastOr U.empty acts
                 dIn <- backInto m acts (dOutOf k out) gs
                 pure (out, dIn)) (zip [0 ..] inputs)
  gf <- mapM (\(a, b) -> (,) <$> U.freeze a <*> U.freeze b) gs
  pure (gf, map fst res, map snd res)

-- 逆伝播（1 枚分）：勾配を gs に足しこみ、入力の勾配を返す
backInto :: Mlp -> [Vec] -> Vec -> [(UM.MVector s Double, UM.MVector s Double)] -> ST s Vec
backInto m acts dOut gs = go (reverse (zip3 [0 :: Int ..] (mLs m) gs)) dOut
  where
    go [] d = pure d
    go ((l, la, (gW, gb)) : rest) d = do
      let ni = lNi la
          w = lW la
          a = at' acts l U.empty
      dIn <- UM.replicate ni 0
      let rows !j = when (j < lNo la) $ do
            let g = U.unsafeIndex d j
                r = j * ni
            when (g /= 0) $ do
              bj <- UM.unsafeRead gb j
              UM.unsafeWrite gb j (bj + g)
              let loop !i = when (i < ni) $ do
                    gw <- UM.unsafeRead gW (r + i)
                    UM.unsafeWrite gW (r + i) (gw + g * U.unsafeIndex a i)
                    di <- UM.unsafeRead dIn i
                    UM.unsafeWrite dIn i (di + g * U.unsafeIndex w (r + i))
                    loop (i + 1)
              loop 0
            rows (j + 1)
          relu !i = when (i < ni) $ do
            when (not (U.unsafeIndex a i > 0)) (UM.unsafeWrite dIn i 0)   -- ReLU
            relu (i + 1)
      rows 0
      when (l > 0) (relu 0)
      d' <- U.freeze dIn
      go rest d'

-- 1 つの配列を Adam で更新（sc = 勾配にかける数）→ (新しい値, m, v)
adamVec :: Double -> Int -> Double -> Vec -> Vec -> Vec -> Vec -> (Vec, Vec, Vec)
adamVec lr t sc p g mm vv =
  let b1 = 0.9
      b2 = 0.999
      c1 = 1 - b1 ** i2d t
      c2 = 1 - b2 ** i2d t
      m' = U.zipWith (\mi gi -> b1 * mi + (1 - b1) * (gi * sc)) mm g
      v' = U.zipWith (\vi gi -> let q = gi * sc in b2 * vi + (1 - b2) * q * q) vv g
      p' = U.zipWith3 (\pi' mi vi -> pi' - (lr * mi / c1) / (sqrt (vi / c2) + 1e-8)) p m' v'
  in (p', m', v')

-- ネット全体を Adam で 1 歩（t を 1 進める）
mlpAdam :: Double -> Double -> Grads -> Mlp -> Mlp
mlpAdam lr sc gs m =
  let t = mT m + 1
      upd la (gW, gb) =
        let (w', mw, vw) = adamVec lr t sc (lW la) gW (lMW la) (lVW la)
            (b', mb, vb) = adamVec lr t sc (lB la) gb (lMB la) (lVB la)
        in la { lW = w', lB = b', lMW = mw, lVW = vw, lMB = mb, lVB = vb }
      ls = zipWith upd (mLs m) gs
  in forceList ls `seq` Mlp ls t             -- 全部を今すぐ計算しておく（計算の予約がたまらないように）

-- l 層目の W の k 番目を v に（差分で勾配を確かめるとき）
setW :: Int -> Int -> Double -> Mlp -> Mlp
setW l k v m = m { mLs = modifyAt l (\la -> la { lW = lW la U.// [(k, v)] }) (mLs m) }

getW :: Int -> Int -> Mlp -> Double
getW l k m = case drop l (mLs m) of
  (la : _) -> outAt (lW la) k
  [] -> 0
-- 逆伝播の勾配 gs と、差分 (L(w + h) − L(w − h)) / 2h をくらべる → いちばん大きい相対誤差（picks = [(層, 番号)]）
gradCheck :: Mlp -> (Mlp -> Double) -> Grads -> [(Int, Int)] -> Double
gradCheck net lossFn gs picks = foldl' max 0
  [ relErr fd g
  | (l, k) <- picks
  , let w0 = getW l k net
        h = 1e-5
        fd = (lossFn (setW l k (w0 + h) net) - lossFn (setW l k (w0 - h) net)) / (2 * h)
        g = outAt (fst (at' gs l (U.empty, U.empty))) k
  , abs fd + abs g > 1e-7 ]

-- ---- 拡散モデルの道具：ノイズの予定表、時刻の特徴、学習 1 回、生成（DDPM と DDIM）
-- ネットは「もとの画像 x0′」を予想し、そこから ε′ = (x_t − √ᾱ_t·x0′) / √(1 − ᾱ_t) を計算する
-- （小さなネットでは、ε をそのまま当てるより、x0′ を当てるほうがずっと早く学習できる。式の上では同じもの）
tSteps :: Int
tSteps = 40                                   -- ★ ノイズを足す段数 T

tFeat :: Int
tFeat = 8                                     -- 時刻の特徴の数（sin と cos を 4 組）

betaT, abarT :: Vec                           -- abarT ! t = ᾱ_t = (1 − β_1)…(1 − β_t)
(betaT, abarT) =
  let f t = let c = cos (((i2d t / i2d tSteps + 0.008) / 1.008) * pi / 2) in c * c
      bs = [ min 0.999 (1 - f t / f (t - 1)) | t <- [1 .. tSteps] ]
  in (U.fromList (0 : bs), U.fromList (scanl (\a b -> a * (1 - b)) 1 bs))

abar, beta :: Int -> Double
abar t = outAt abarT t
beta t = outAt betaT t

timeFeat :: Int -> [Double]
timeFeat t = concat [ [sin w, cos w] | k <- [0 .. 3 :: Int], let w = pi * i2d (2 ^ k :: Int) * i2d t / i2d tSteps ]

-- ネットへの入力 = ノイズ入りの画像 + 時刻の特徴 + 条件（なければ空）
denoiserIn :: Vec -> Int -> Vec -> Vec
denoiserIn xt t cond = U.concat [xt, U.fromList (timeFeat t), cond]

-- 閉じた式：x_t = √ᾱ_t·x0 + √(1 − ᾱ_t)·ε
noisyAt :: Vec -> Int -> Vec -> Vec
noisyAt x0 t eps = let a = sqrt (abar t); s = sqrt (1 - abar t) in U.zipWith (\x e -> a * x + s * e) x0 eps

-- ε′ の予想（x0′ から計算）
predEps :: Mlp -> Vec -> Int -> Vec -> Vec
predEps net xt t cond =
  let x0 = mlpOut net (denoiserIn xt t cond)
      a = sqrt (abar t)
      s = sqrt (1 - abar t)
  in U.zipWith (\x y -> (x - a * y) / s) xt x0

-- 学習の選び方：pick（1 枚を選ぶ。なければ一様）、drop（条件を消す確率）
data TOpt = TOpt { toPick :: Maybe (R Int), toDrop :: !Double }

tOpt :: TOpt
tOpt = TOpt Nothing 0

-- 学習を 1 回（B 枚）。戻り値は（新しいネット, 平均の損失 |x0′ − x0|², 各枚の (番号, 条件の勾配)）
diffTrainBatch :: Mlp -> V.Vector Vec -> Maybe (V.Vector Vec) -> Int -> Double -> TOpt -> R (Mlp, Double, [(Int, Vec)])
diffTrainBatch net xs conds bsz lr opt = do
  let n = V.length xs
      d = U.length (V.head xs)
  draws <- replicateR bsz $ do
    i <- maybe (rndInt n) id (toPick opt)
    t <- fmap (1 +) (rndInt tSteps)
    eps <- randnVec d
    dr <- if toDrop opt > 0 then fmap (< toDrop opt) rnd else pure False
    pure (i, t, eps, dr)
  let condOf i dr = case conds of
        Nothing -> U.empty
        Just cs -> let c = cs V.! i in if dr then U.map (const 0) c else c
      ins = [ denoiserIn (noisyAt (xs V.! i) t eps) t (condOf i dr) | (i, t, eps, dr) <- draws ]
      targets = V.fromList [ xs V.! i | (i, _, _, _) <- draws ]
      dOut k out = let x = targets V.! k in U.zipWith (\o v -> 2 * (o - v) / i2d d) out x
      (gs, outs, dIns) = mlpAccum net ins dOut
      loss = sumOf [ U.foldl' (\s e -> s + e * e / i2d d) 0 (U.zipWith (-) o x) | (o, x) <- zip outs (V.toList targets) ]
      net' = mlpAdam lr (1 / i2d bsz) gs net
  pure (net', loss / max 1e-12 (i2d bsz), [ (i, U.drop (d + tFeat) g) | ((i, _, _, _), g) <- zip draws dIns ])

-- ε′ から、もとの画像の予想 x0′（−1〜1 に切りそろえる）
x0FromEps :: Vec -> Vec -> Int -> Vec
x0FromEps xt eps t = let a = sqrt (abar t); s = sqrt (1 - abar t) in U.zipWith (\x e -> max (-1) (min 1 ((x - s * e) / a))) xt eps

-- 1 段もどす（DDPM）：x0′ と x_t の重みつきの和 + ノイズ（t = 1 ならノイズなし）
ddpmStep :: Vec -> Vec -> Int -> Vec -> Vec
ddpmStep xt eps t z =
  let x0 = x0FromEps xt eps t
      ab = abar t
      abp = abar (t - 1)
      bt = beta t
      c0 = (sqrt abp * bt) / (1 - ab)
      ct = (sqrt (1 - bt) * (1 - abp)) / (1 - ab)
      sd = sqrt ((bt * (1 - abp)) / (1 - ab))
  in U.zipWith3 (\a x zz -> c0 * a + ct * x + (if t > 1 then sd * zz else 0)) x0 xt z

-- DDIM（ノイズを足さない）：t → tp（tp < t）へ一気に。tp = 0 なら x0′
ddimStep :: Vec -> Vec -> Int -> Int -> Vec
ddimStep xt eps t tp =
  let x0 = x0FromEps xt eps t
      a = sqrt (abar tp)
      s = sqrt (1 - abar tp)
  in if tp == 0 then x0 else U.zipWith (\x e -> a * x + s * e) x0 eps

-- ガイダンスの混ぜ方：ε = ε(条件なし) + w·(ε(条件あり) − ε(条件なし))
cfgEps :: Vec -> Vec -> Double -> Vec
cfgEps eu ec w = U.zipWith (\u c -> u + w * (c - u)) eu ec

-- 生成の鎖：x（いまの画像）、t（いまの段）、zs（段ごとのノイズ）
data Chain = Chain { chX :: !Vec, chT :: !Int, chZs :: !(V.Vector Vec) }

-- t = tStart から 1 段ずつもどす。x0 があれば「そこにノイズを足した点」から（07・09・15）
chainNew :: Int -> Int -> Int -> Maybe Vec -> Chain
chainNew d seed tStart mx0 =
  let (z, zs) = withSeed seed ((,) <$> randnVec d <*> replicateR (tSteps + 1) (randnVec d))
      x = case mx0 of
        Nothing -> z
        Just x0 -> if tStart > 0 then noisyAt x0 tStart z else x0
  in Chain x tStart (V.fromList zs)

chainFresh :: Int -> Int -> Chain               -- まっ白なノイズから（t = T）
chainFresh d seed = chainNew d seed tSteps Nothing

-- DDIM だけで使う鎖（最初のノイズ z だけを引く。z は chainFresh と同じ）
chainZ :: Int -> Int -> Chain
chainZ d seed = Chain (withSeed seed (randnVec d)) tSteps V.empty

-- 1 段もどす。epsFn x t → ε′。終わったら t = 0
chainStep :: (Vec -> Int -> Vec) -> Chain -> Chain
chainStep epsFn ch
  | chT ch <= 0 = ch
  | otherwise = let t = chT ch in ch { chX = ddpmStep (chX ch) (epsFn (chX ch) t) t (chZs ch V.! t), chT = t - 1 }

-- たくさんの鎖を、合わせて budget 段だけ進める（1 フレームに少しずつ）。全部終わったら True
-- tOf：鎖の今の段、stepOne：1 段進める
chainsAdvanceBy :: (a -> Int) -> (a -> a) -> Int -> [a] -> ([a], Bool)
chainsAdvanceBy tOf stepOne budget chs0 = go 0 chs0
  where
    go used chs =
      if used >= budget then (chs, all ((== 0) . tOf) chs) else
        let (chs', used', left) = pass used chs
        in if used' == used || not left then (chs', all ((== 0) . tOf) chs') else go used' chs'
    pass used [] = ([], used, False)
    pass used (c : cs) =
      let (c', u') = if tOf c > 0 && used < budget then (stepOne c, used + 1) else (c, used)
          (rest, u'', l) = pass u' cs
      in (c' : rest, u'', l || (tOf c' > 0 && u' > used))

chainsAdvance :: (Vec -> Int -> Vec) -> Int -> [Chain] -> ([Chain], Bool)
chainsAdvance epsFn = chainsAdvanceBy chT (chainStep epsFn)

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
-- arr の i 番目を x = xOf i に。長いときは間引いて 800 点まで
drawCurveX :: G -> [Double] -> Color -> Float -> (Int -> Double) -> Picture
drawCurveX g arr c sw xOf =
  let n = length arr
      stride = max 1 ((n + 799) `div` 800)
      pts = [ (gX g (xOf i), gY g v) | (i, v) <- zip [0 ..] arr, i `mod` stride == 0, isFin v ]
  in Color c (polyline sw pts)
drawCurve :: G -> [Double] -> RGB -> Float -> Picture
drawCurve g arr c sw = drawCurveX g arr (col c) sw i2d
drawCurveXs :: G -> [Double] -> [Double] -> RGB -> Float -> Picture
drawCurveXs g arr xs c sw = let xv = U.fromList xs in drawCurveX g arr (col c) sw (\i -> outAt xv i)
-- 凡例：items = [(色, 名前, 点線か)]
legend :: Float -> Float -> [(RGB, String, Bool)] -> Picture
legend x y items = Pictures
  [ Pictures [ Color (col c) (if dsh then dashLine 3 x yy (x + 18) yy 4 3 else lineW 3 (x, yy) (x + 18, yy)), sayLM s (x + 26) yy 14 (col ink) ]
  | (k, (c, s, dsh)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col okc else col badc)

-- 相対誤差 |a − b| / (|a| + |b|)（差分で勾配を確かめるとき）
relErr :: Double -> Double -> Double
relErr a b = abs (a - b) / max 1e-8 (abs a + abs b)
