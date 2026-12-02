-- ============================================
-- 77-07 小さな VLA を動かす ─ 机を 4 × 4 のマスにした世界。画像の 16 パッチ（= 16 マス）・指示の単語・腕の状態・「行動」トークンを 1 列に並べ、
-- 注意の層を 2 つ通す。1 層目：行動トークンが単語と状態を読む。2 層目：行動トークンのクエリと各パッチのキーの内積 = 「どのマスへ手を動かすか」
-- の 16 個の行動トークンの点数（ソフトマックスで確率）。着いたら、つかむ / はなす は自動。お手本をまねて全部の重みを手書きの逆伝播で学習する
-- （行動トークンの行だけを計算する、うんと小さなおもちゃ版。本物の VLA は、ずっと多くの層を重ねた大きな Transformer）
-- 操作：1 2 3 ブロックの色（赤・緑・黄）/ ← → 箱の色（青・紫）/ スペース もう一度 / R 別の場面 / T 学習をやり直す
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

dm :: Int
dm = 16                                       -- ★ トークンのベクトルの長さ

nEp7 :: Int
nEp7 = 400                                    -- ★ お手本の数

lr7 :: Double
lr7 = 0.003                                   -- ★ 学習率

batch7, steps7, moveFr :: Int
batch7 = 16                                   -- ★ ミニバッチ
steps7 = 2                                    -- ★ 1 コマに学習する回数
moveFr = 14                                   -- ★ 1 マス動くのにかけるコマ数

-- ---- マスの世界：マス番号 = 行 × 4 + 列（行 0 が奥）。ブロック 3 個・箱 2 個は別々のマス
data GB = GB { gbCol, gbCell, gbIn :: !Int }   -- ブロック（色、マス、入った箱）
data GX = GX { gxCol, gxCell :: !Int }          -- 箱（色、マス）
data GridW = GridW { gwBlocks :: [GB], gwBoxes :: [GX], gwEe :: !Int, gwHeld :: !Int }

-- お手本の 1 組：画像（机の色を引いたパッチ 16 × 48）、単語、状態、答えのマス
data S7 = S7 { sImg :: Vec, sD :: Vec, sIds :: [Int], sSt :: Vec, sY :: !Int }

-- 前向きの途中の値
data F7 = F7 { fN, fNw :: !Int, fC1 :: Attn, fX1 :: Vec, fQ :: Vec, fK :: Vec, fP :: Vec }

-- 動き：(どこから, どこへ, 何コマめ)
data Anim = Anim { anFrom, anTo, anF :: !Int }

data World = World
  { wData    :: Seq.Seq S7
  , wOpt     :: !Opt                          -- 重み [Wp, bp, E, Ws, eAct, Wq1, Wk1, Wv1, Wq2, Wk2] と Adam
  , wIt      :: !Int
  , wLoss    :: [Double]
  , wAcc     :: [Double]
  , wGw      :: GridW
  , wGwStart :: GridW
  , wCol     :: !Int
  , wBox     :: !Int
  , wSeed    :: !Int
  , wAnim    :: Maybe Anim
  , wDec     :: !Int
  , wFwd     :: F7
  , wPause   :: !Int
  , wTest    :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "77-07 Tiny VLA forward pass" world1)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      let w = world1
          forced = sum (fmap (U.sum . sD) (wData w)) + U.sum (fP (wFwd w))
      forced `seq` pure w { wTest = selfTest }
  , skStep  = \_ _ w -> pure (step w)
  , skDraw  = draw
  , skEvent = event }

world1 :: World
world1 =
  let d = buildData7 7
      o = initModel7 3
      g0 = GridW [] [] 0 (-1)
  in newGrid (World d o 0 [] [] g0 g0 0 0 70 Nothing 0 (fwd7 o (sample7 g0 [])) 0 []) 70

-- 位置の情報（固定）：パッチは (列, 行) のサイン・コサイン、単語は順番
ppos :: Vec
ppos = U.concat [ posEnc (p `mod` 4) (dm `div` 2) U.++ posEnc (p `div` 4) (dm `div` 2) | p <- [0 .. 15 :: Int] ]

wpos :: Int -> Vec
wpos w = posEnc w dm

gridRand :: R GridW
gridRand = do
  c <- shuffleArr [0 .. 15]
  let cc i = at' c i 0
  pure (GridW [ GB k (cc k) (-1) | k <- [0 .. 2] ] [ GX (3 + i) (cc (3 + i)) | i <- [0, 1] ] (cc 5) (-1))

gbAt :: GridW -> Int -> GB
gbAt w i = at' (gwBlocks w) i (GB 0 0 (-1))

gridTarget :: GridW -> Int -> Int -> Int     -- お手本の答え：次に手を動かすマス
gridTarget w bi xi = if gwHeld w == bi then gxCell (at' (gwBoxes w) xi (GX 3 0)) else gbCell (gbAt w bi)

-- マスへ着いた：持っていなければ そこのブロックをつかむ、持っていれば はなす（箱のマスなら箱に入る）
gridArrive :: GridW -> Int -> GridW
gridArrive w cell
  | gwHeld w >= 0 =
      let h = gwHeld w
          k = foldl' (\kk (i, x) -> if gxCell x == cell then i else kk) (gbIn (gbAt w h)) (zip [0 ..] (gwBoxes w))
      in w { gwEe = cell, gwHeld = -1, gwBlocks = modifyAt h (\b -> b { gbCell = cell, gbIn = k }) (gwBlocks w) }
  | otherwise = w { gwEe = cell, gwHeld = headOr (-1) [ i | (i, b) <- zip [0 ..] (gwBlocks w), gbCell b == cell, gbIn b < 0 ] }

-- 16 × 16 の画像：マス = 4 × 4 画素。箱 = 枠、ブロック = まん中の 2 × 2、手先 = 4 すみの黒
gridRender :: GridW -> Vec
gridRender w = runST $ do
  img <- UM.new 768
  let (tr, tg, tb) = rgbD tableRgb
  forM_ [0 .. 255] $ \p -> do { UM.write img (p * 3) (tr / 255); UM.write img (p * 3 + 1) (tg / 255); UM.write img (p * 3 + 2) (tb / 255) }
  let put x y c = when (x >= 0 && y >= 0 && x < 16 && y < 16) $ do
        let (r, g, b) = rgbD c
            o = (y * 16 + x) * 3
        UM.write img o (r / 255); UM.write img (o + 1) (g / 255); UM.write img (o + 2) (b / 255)
  forM_ (gwBoxes w) $ \x -> do
    let cx = (gxCell x `mod` 4) * 4; cy = (gxCell x `div` 4) * 4
    forM_ [0 .. 3] $ \i -> forM_ [0 .. 3] $ \j -> when (i == 0 || j == 0 || i == 3 || j == 3) (put (cx + i) (cy + j) (colRgb (gxCol x)))
  forM_ (gwBlocks w) $ \b -> do
    let cx = (gbCell b `mod` 4) * 4; cy = (gbCell b `div` 4) * 4
    forM_ [1, 2] $ \i -> forM_ [1, 2] $ \j -> put (cx + i) (cy + j) (colRgb (gbCol b))
  let cx = (gwEe w `mod` 4) * 4; cy = (gwEe w `div` 4) * 4
  mapM_ (\(i, j) -> put (cx + i) (cy + j) ink) [(0, 0), (3, 0), (0, 3), (3, 3)]
  U.freeze img

instr7 :: Int -> Int -> String                -- 「赤いブロックを青い箱に入れて」
instr7 bi xi = at' colName bi "" ++ "ブロックを" ++ at' colName (3 + xi) "" ++ "箱に入れて"

instr7En :: Int -> Int -> String
instr7En bi xi = "put the " ++ at' colEn bi "" ++ " block in the " ++ at' colEn (3 + xi) "" ++ " box"

sample7 :: GridW -> [Int] -> S7
sample7 w ids =
  let img = gridRender w
      pat = cutPatches img 4
      tbl = let (r, g, b) = rgbD tableRgb in [r / 255, g / 255, b / 255]
      d = U.concat [ U.imap (\k v -> v - at' tbl (k `mod` 3) 0) p | p <- pat ]
  in S7 img d ids (U.fromList [if gwHeld w >= 0 then 1 else 0, i2d (gwEe w `mod` 4) / 3 - 0.5, i2d (gwEe w `div` 4) / 3 - 0.5]) 0

sgn :: Int -> Int
sgn v = if v > 0 then 1 else if v < 0 then -1 else 0

-- お手本：手先は 1 マスずつ動き、各時刻に「次に行くマス」を答えとして記録
buildData7 :: Int -> Seq.Seq S7
buildData7 sd = withSeed sd (foldlR episode Seq.empty [1 .. nEp7])
  where
    episode acc _ = do
      w <- gridRand
      bi <- rndInt 3
      xi <- rndInt 2
      let ids = toIds (instr7 bi xi)
          go a g t
            | t >= (20 :: Int) || gbIn (gbAt g bi) == xi = pure a
            | otherwise = do
                let tg = gridTarget g bi xi
                    s = (sample7 g ids) { sY = tg }
                if gwEe g == tg then go (a Seq.|> s) (gridArrive g tg) (t + 1) else do
                  u <- rnd
                  let ex = gwEe g `mod` 4; ey = gwEe g `div` 4; tx = tg `mod` 4; ty = tg `div` 4
                      (ex', ey') = if u < 0.5 && ex /= tx then (ex + sgn (tx - ex), ey) else if ey /= ty then (ex, ey + sgn (ty - ey)) else (ex + sgn (tx - ex), ey)
                      ee = ey' * 4 + ex'
                      g' = g { gwEe = ee, gwBlocks = if gwHeld g >= 0 then modifyAt (gwHeld g) (\b -> b { gbCell = ee }) (gwBlocks g) else gwBlocks g }
                  go (a Seq.|> s) g' (t + 1)
      go acc w 0

initModel7 :: Int -> Opt
initModel7 sd = withSeed sd $ do
  let r = 1 / sqrt (i2d dm)
  wp <- randArr (48 * dm) (1 / sqrt 48)
  e <- randArr (vocabN * dm) 0.5
  ws <- randArr (3 * dm) 0.5
  ea <- randArr dm 0.5
  ms <- replicateR 5 (randArr (dm * dm) r)
  pure (optNew ([wp, U.replicate dm 0, e, ws, ea] ++ ms))

pAt :: Opt -> Int -> Vec
pAt o k = at' (oP o) k U.empty

-- 前向き：トークンの列 X → 1 層目（行動トークンの行だけ）→ 2 層目のクエリ・キー → 16 マスの確率
fwd7 :: Opt -> S7 -> F7
fwd7 o s =
  let wp = pAt o 0; bp = pAt o 1; e = pAt o 2; ws = pAt o 3; ea = pAt o 4; wq2 = pAt o 8; wk2 = pAt o 9
      ix = U.unsafeIndex
      dd = sD s
      nw = length (sIds s)
      n = 16 + nw + 2
      patRows = U.generate (16 * dm) (\pt -> let (p, t) = pt `divMod` dm in sumFrom 0 48 (ix bp t + ix ppos (p * dm + t)) (\k -> ix dd (p * 48 + k) * ix wp (k * dm + t)))
      wordRows = U.concat [ U.generate dm (\t -> vecAt e (i * dm + t) + vecAt (wpos wi) t) | (wi, i) <- zip [0 ..] (sIds s) ]
      stRow = U.generate dm (\t -> sumFrom 0 3 0 (\k -> ix (sSt s) k * ix ws (k * dm + t)))
      x = U.concat [patRows, wordRows, stRow, ea]
      c1 = attnFwdF x n dm (pAt o 5) (pAt o 6) (pAt o 7) False (Just [n - 1])
      x1 = U.take ((n - 1) * dm) x U.++ atY c1
      q = U.generate dm (\t -> sumFrom 0 dm 0 (\u -> ix x1 ((n - 1) * dm + u) * ix wq2 (u * dm + t)))
      kk = U.generate (16 * dm) (\kt -> let (k, t) = kt `divMod` dm in sumFrom 0 dm 0 (\u -> ix x1 (k * dm + u) * ix wk2 (u * dm + t)))
      lg = U.generate 16 (\k -> sumFrom 0 dm 0 (\t -> ix q t * ix kk (k * dm + t)) / sqrt (i2d dm))
  in F7 n nw c1 x1 q kk (softmaxOf lg)

-- 逆伝播：交差エントロピー −log p[答え] の勾配を gs（10 個の並び）に足す
bwd7 :: Opt -> [Vec] -> (S7, F7, Double) -> [Vec]
bwd7 o gs0 (s, f, sc) = runST $ do
  let n = fN f; nw = fNw f
      ix = U.unsafeIndex
      wq2 = pAt o 8; wk2 = pAt o 9
      x1 = fX1 f; q = fQ f; kk = fK f; p = fP f
  gs <- mapM U.thaw gs0
  spare <- UM.replicate 1 0
  let g k = case drop k gs of { (v : _) -> v; [] -> spare }   -- （gs はいつも 10 個）
      gWp = g 0; gbp = g 1; gE = g 2; gWs = g 3; geAct = g 4; gWq2 = g 8; gWk2 = g 9
      md v fn i = UM.unsafeModify v fn i
  dX1 <- UM.replicate (n * dm) 0
  dq <- UM.replicate dm 0
  forN 16 $ \k -> do
    let gk = (ix p k - (if k == sY s then 1 else 0)) * sc / sqrt (i2d dm)
    forN dm $ \t -> do
      md dq (+ gk * ix kk (k * dm + t)) t
      let dk = gk * ix q t
      forN dm $ \u -> do
        md gWk2 (+ ix x1 (k * dm + u) * dk) (u * dm + t)
        md dX1 (+ ix wk2 (u * dm + t) * dk) (k * dm + u)
  forN dm $ \t -> do
    dqt <- UM.unsafeRead dq t
    forN dm $ \u -> do
      md gWq2 (+ ix x1 ((n - 1) * dm + u) * dqt) (u * dm + t)
      md dX1 (+ ix wq2 (u * dm + t) * dqt) ((n - 1) * dm + u)
  dX1f <- U.freeze dX1
  gq1 <- U.freeze (g 5)
  gk1 <- U.freeze (g 6)
  gv1 <- U.freeze (g 7)
  let (dX0, (gq1', gk1', gv1')) = attnBwdF (fC1 f) (U.drop ((n - 1) * dm) dX1f) (gq1, gk1, gv1)
      dX = U.imap (\i v -> if i < (n - 1) * dm then v + ix dX1f i else v) dX0   -- 1 層目で変わらない行は、そのまま通る
      dd = sD s
  forN 16 $ \pp -> forN dm $ \t -> do
    let gv = ix dX (pp * dm + t)
    when (gv /= 0 && not (isNaN gv)) $ do
      md gbp (+ gv) t
      forN 48 $ \k -> md gWp (+ ix dd (pp * 48 + k) * gv) (k * dm + t)
  forM_ (zip [0 ..] (sIds s)) $ \(wi, i) -> forN dm $ \t -> UM.modify gE (+ ix dX ((16 + wi) * dm + t)) (i * dm + t)
  forN dm $ \t -> do
    forN 3 $ \k -> md gWs (+ ix (sSt s) k * ix dX ((16 + nw) * dm + t)) (k * dm + t)
    md geAct (+ ix dX ((n - 1) * dm + t)) t
  out <- mapM U.freeze gs
  pure (take 5 out ++ [gq1', gk1', gv1'] ++ drop 8 out)

zeroGs :: Opt -> [Vec]
zeroGs o = map (\v -> U.replicate (U.length v) 0) (oP o)

loss7Of :: Opt -> [S7] -> Double
loss7Of o set = foldl' (\l s -> l - log (vecAt (fP (fwd7 o s)) (sY s) + 1e-12)) 0 set / i2d (max 1 (length set))

-- 種 sd で選んだミニバッチで 1 回学習。戻り値 (損失, 新しい重み)
train7 :: Seq.Seq S7 -> Opt -> Int -> (Double, Opt)
train7 dat o sd =
  let idx = withSeed sd (replicateR batch7 (rndInt (Seq.length dat)))
      one (la, ga) s = let f = fwd7 o s
                       in (la - log (vecAt (fP f) (sY s) + 1e-12), bwd7 o ga (s, f, 1))
      (l, gs) = foldl' one (0, zeroGs o) (seqPick dat idx)
  in (l / i2d batch7, optStep o gs lr7 (i2d batch7))

newGrid :: World -> Int -> World
newGrid w sd = restart7 w { wSeed = sd, wGwStart = withSeed sd gridRand }

restart7 :: World -> World
restart7 w = let g = wGwStart w in w { wGw = g, wAnim = Nothing, wDec = 0, wPause = 0, wFwd = fwd7 (wOpt w) (sample7 g (toIds (instr7 (wCol w) (wBox w)))) }

manhattan :: Int -> Int -> Int
manhattan a b = abs (a `mod` 4 - b `mod` 4) + abs (a `div` 4 - b `div` 4)

step :: World -> World
step w0 =
  let w1 = if wIt w0 < 6000 then foldl' trainOne w0 [1 .. steps7] else w0
      ids = toIds (instr7 (wCol w1) (wBox w1))
      gw = wGw w1
      done = gbIn (gbAt gw (wCol w1)) == wBox w1
      w2 = case wAnim w1 of
             Nothing | not done && wDec w1 < 8 -> let f = fwd7 (wOpt w1) (sample7 gw ids)
                                                  in w1 { wFwd = f, wAnim = Just (Anim (gwEe gw) (argMax (U.toList (fP f))) 0), wDec = wDec w1 + 1 }
             _ -> w1
      w3 = case wAnim w2 of
             Just a -> let a' = a { anF = anF a + 1 }
                       in if anF a' >= max 1 (manhattan (anFrom a) (anTo a)) * moveFr then w2 { wGw = gridArrive (wGw w2) (anTo a), wAnim = Nothing } else w2 { wAnim = Just a' }
             Nothing -> w2
  in if (done || wDec w3 >= 8) && null' (wAnim w3)
       then let pz = wPause w3 + 1 in if pz > 100 then restart7 w3 else w3 { wPause = pz }
       else w3
  where
    null' = maybe True (const False)
    trainOne w _ =
      let (l, o) = train7 (wData w) (wOpt w) (500 + wIt w)
          it = wIt w + 1
          nd = Seq.length (wData w)
          acc = if it `mod` 50 == 0
                  then [ i2d (length [ () | s <- seqPick (wData w) [ (j * 37) `mod` nd | j <- [0 .. 99 :: Int] ], argMax (U.toList (fP (fwd7 o s))) == sY s ]) / 100 ]
                  else []
      in w { wOpt = o, wIt = it, wLoss = if it `mod` 10 == 0 then wLoss w ++ [l] else wLoss w, wAcc = wAcc w ++ acc }

draw :: Env -> World -> Picture
draw env w = view env (
  [ whiteboard env
  , hudTitle env "Tiny VLA: image + instruction + arm state -> 2 attention layers -> action token"
      "1 2 3 block color   Left/Right box color   Space again   R new scene   T retrain   (toy: only the action-token row)"
  , drawPix (gridRender gw) ox oy (4 * cs)
  , case wAnim w of
      Just a -> let dist = max 1 (manhattan (anFrom a) (anTo a))
                    t = i2d (anF a) / i2d (dist * moveFr)
                    fx = lerpN (i2d (anFrom a `mod` 4)) (i2d (anTo a `mod` 4)) t
                    fy = lerpN (i2d (anFrom a `div` 4)) (i2d (anTo a `div` 4)) t
                in Color (col morng) (frameTL 4 (ox + f2 fx * cs + 4) (oy + f2 fy * cs + 4) (cs - 8) (cs - 8))
      Nothing -> Blank ]
  ++ concat [ [ Color (colA (40 + 200 * f2 p) mblue) (rectTL (ox + i2f (k `mod` 4) * cs + cs - 44) (oy + i2f (k `div` 4) * cs + 4) 40 20)
              , sayM (fmtN p 2) (ox + i2f (k `mod` 4) * cs + cs - 24) (oy + i2f (k `div` 4) * cs + 14) 14 (col whiteC) ]
            | k <- [0 .. 15], let p = vecAt (fP fv) k, p > 0.02 ]
  ++ [ note ("Instruction: \"" ++ glossText (instr7 bi xi) ++ "\"") ox 100 ink 17
     , note ("(= " ++ instr7En bi xi ++ ")") ox 120 dimc 14
     , noteWrap (if done then "Success! (" ++ show (wDec w) ++ " decisions)" else if wDec w >= 8 then "Not done in 8 decisions"
                 else "Decision " ++ show (wDec w) ++ ": blue = layer-2 attention = P(next cell)") ox (oy + 4 * cs + 24) 420 (if done then mgreen else ink) 14
     , noteWrap "At the arrival cell: grab if empty-handed, release if holding (automatic)" ox (oy + 4 * cs + 66) 420 dimc 14
  -- ---- まん中：1 層目の注意（行動トークンが何を読んだか）
     , note "Layer 1: what the action token read (sum 1)" mx my ink 15
     , note "16 patches" mx (my + 26) mblue 14 ]
  ++ concat [ [ Color (col (heatCol (vecAt a1 k * 4))) (rectTL (mx + i2f (k `mod` 4) * 40) (my + 34 + i2f (k `div` 4) * 40) 38 38)
              , sayM (fmtN (vecAt a1 k) 2) (mx + i2f (k `mod` 4) * 40 + 19) (my + 53 + i2f (k `div` 4) * 40) 14 (col ink) ]
            | k <- [0 .. 15] ]
  ++ concat [ [ note lb mx (y + 14) (if j < nw then mred else if j == nw then mgreen else morng) 14
              , Color (col (heatCol (a * 4))) (rectTL (mx + 80) y (200 * f2 (clampv (a * 2) 0 1) + 2) 18)
              , note (fmtN a 3) (mx + 290) (y + 14) dimc 14 ]
            | (j, lb) <- zip [0 ..] (map glossTok ids ++ ["state", "action"]), let a = vecAt a1 (16 + j), let y = my + 210 + i2f j * 24 ]
  ++ [ note "The layer-2 query is made from what was read here" mx (my + 236 + i2f (nw + 2) * 24) dimc 14
  -- ---- 右：学習
     , lossPlot (G (rx + 40) 130 360 140 0 1 0 1) (wLoss w) mblue "cross-entropy (every 10, log)"
     , plotAxes g "training (every 50)" "share choosing the demo's cell" [0, gx1 g] [0, 0.5, 1]
     , drawCurve g (wAcc w) mgreen 2
     , note ("Trained " ++ show (wIt w) ++ " steps (" ++ show nEp7 ++ " demos, " ++ show (Seq.length (wData w)) ++ " pairs)") (rx + 40) 544 ink 14
     , noteWrap "With training, layer 2 focuses on the cell of the instructed color (empty-handed: the block; holding: the box)" (rx + 40) 570 370 dimc 14
     , drawSelfTest env (wTest w) ])
  where
    gw = wGw w
    fv = wFwd w
    bi = wCol w
    xi = wBox w
    ids = toIds (instr7 bi xi)
    nw = fNw fv
    done = gbIn (gbAt gw bi) == xi
    ox = 30
    oy = 140
    cs = 96
    mx = 470
    my = 120
    a1 = at' (atA (fC1 fv)) 0 U.empty
    rx = 840
    g = G (rx + 40) 340 360 140 0 (i2d (max 10 (length (wAcc w)))) 0 1

lerpN :: Double -> Double -> Double -> Double
lerpN a b t0 = let t = clampv t0 0 1 in a + (b - a) * t

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (Char c) Down _ _
    | c >= '1' && c <= '3' -> pure (restart7 w { wCol = fromEnum c - fromEnum '1' })
    | c == 'r' || c == 'R' -> pure (newGrid w (wSeed w + 1))
    | c == 't' || c == 'T' -> pure (restart7 w { wOpt = initModel7 (3 + envFrame env), wIt = 0, wLoss = [], wAcc = [] })
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure (restart7 w { wBox = 0 })
  EventKey (SpecialKey KeyRight) Down _ _ -> pure (restart7 w { wBox = 1 })
  EventKey (SpecialKey KeySpace) Down _ _ -> pure (restart7 w)
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 学習の最初（数秒）と 10 秒後で、左の青い数（どのマスへ動くか）はどう変わる？
-- 2. 1 層目の注意は、色の単語・「状態」のどれを多く読んでいる？ ブロックを持つと変わる？
-- 3. dm を 8 にすると学習はどうなる？ 32 にすると？
-- 4. 指示の文を「赤いのを青へ」のように変えると？（学習で見ていない言い方。13 で調べる）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let w = withSeed 70 gridRand
      ok = and [ gbIn (gbAt v b) == x | b <- [0 .. 2], x <- [0, 1], let v = nTimes 2 (\g -> gridArrive g (gridTarget g b x)) w ]
      dat = buildData7 7
      small = take 3 (foldr (:) [] dat)
      o = initModel7 3
      s0 = headOr (sample7 w []) small
      f = fwd7 o s0
      worst = optGradCheck (oP o) (\ps -> loss7Of o { oP = ps } small)
                (foldl' (\ga s -> bwd7 o ga (s, fwd7 o s, 1 / i2d (length small))) (zeroGs o) small)
      fixed = take 64 (foldr (:) [] dat)
      l0 = loss7Of o fixed
      o2 = foldl' (\oo k -> snd (train7 dat oo (90 + k))) o [0 .. 39]
  in [ ("お手本の答え（次のマス）に 2 回動けば、6 つの指示が全部できる", ok)
     , ("トークンの数 = パッチ 16 + 単語 + 状態 + 行動、行動の確率は 16 マスで合計 1", fN f == 16 + length (sIds s0) + 2 && U.length (fP f) == 16 && near (U.sum (fP f)) 1 1e-12 && near (sumOf (U.toList (at' (atA (fC1 f)) 0 U.empty))) 1 1e-12)
     , ("全部の重み（パッチ・単語・状態・2 つの注意の層）の勾配 = 中心差分（相対誤差 < 1e-4）", worst < 1e-4)
     , ("40 回の学習で、決まった 64 組の交差エントロピーが下がる", loss7Of o2 fixed < l0)
     , ("お手本の答えは、いつも 16 マスのどれか", all (\s -> sY s >= 0 && sY s < 16) (foldr (:) [] dat)) ]

-- ---- 道具（ループを直接書く）
sumFrom :: Int -> Int -> Double -> (Int -> Double) -> Double   -- acc + f a + f (a+1) + … + f (b−1)（左から順に）
sumFrom a b acc0 f = go a acc0
  where go !j !acc = if j >= b then acc else go (j + 1) (acc + f j)
{-# INLINE sumFrom #-}

forN :: Monad m => Int -> (Int -> m ()) -> m ()
forN n f = go 0 where go !i = when (i < n) (f i >> go (i + 1))
{-# INLINE forN #-}

-- ---- 道具（速い版の注意：道具の matMul・attnFwd・attnBwd と同じ計算・同じ足す順番で、ループを直接書いたもの）
matMulF :: Vec -> Vec -> Int -> Int -> Int -> Vec
matMulF a b n k m = U.generate (n * m) (\ij ->
  let (i, j) = ij `divMod` m
      go !t !c = if t >= k then c else let av = U.unsafeIndex a (i * k + t) in go (t + 1) (if av == 0 then c else c + av * U.unsafeIndex b (t * m + j))
  in go 0 0)

attnFwdF :: Vec -> Int -> Int -> Vec -> Vec -> Vec -> Bool -> Maybe [Int] -> Attn
attnFwdF x n d wq wk wv causal mrows =
  let rows = maybe [0 .. n - 1] id mrows
      q = matMulF x wq n d d
      k = matMulF x wk n d d
      v = matMulF x wv n d d
      sc = 1 / sqrt (i2d d)
      aOf i = softmaxOf (U.generate n (\j -> if causal && j > i then negInf
                                            else sumFrom 0 d 0 (\t -> U.unsafeIndex q (i * d + t) * U.unsafeIndex k (j * d + t)) * sc))
      as = map aOf rows
      y = U.concat [ U.generate d (\t -> sumFrom 0 n (U.unsafeIndex x (i * d + t)) (\j -> U.unsafeIndex a j * U.unsafeIndex v (j * d + t))) | (i, a) <- zip rows as ]
  in Attn x q k v y as rows n d wq wk wv

attnBwdF :: Attn -> Vec -> (Vec, Vec, Vec) -> (Vec, (Vec, Vec, Vec))
attnBwdF c dy (gq0, gk0, gv0) = runST $ do
  let n = atN c; d = atD c
      x = atX c; q = atQ c; k = atK c; v = atV c
      sc = 1 / sqrt (i2d d)
      ix vec i = U.unsafeIndex vec i
  dQ <- UM.replicate (n * d) 0
  dK <- UM.replicate (n * d) 0
  dV <- UM.replicate (n * d) 0
  dX <- UM.replicate (n * d) 0
  forM_ (zip3 [0 ..] (atRows c) (atA c)) $ \(r, i, a) -> do
    dA <- UM.replicate n 0
    forN d $ \t -> UM.unsafeModify dX (+ ix dy (r * d + t)) (i * d + t)
    dotR <- UM.replicate 1 (0 :: Double)
    forN n $ \j -> do
      let aj = ix a j
      when (aj /= 0) $ do
        let z = sumFrom 0 d 0 (\t -> ix dy (r * d + t) * ix v (j * d + t))
        forN d $ \t -> UM.unsafeModify dV (+ aj * ix dy (r * d + t)) (j * d + t)
        UM.unsafeWrite dA j z
        UM.unsafeModify dotR (+ aj * z) 0
    dot <- UM.unsafeRead dotR 0
    forN n $ \j -> do
      let aj = ix a j
      when (aj /= 0) $ do
        daj <- UM.unsafeRead dA j
        let ds = aj * (daj - dot) * sc
        forN d $ \t -> do
          UM.unsafeModify dQ (+ ds * ix k (j * d + t)) (i * d + t)
          UM.unsafeModify dK (+ ds * ix q (i * d + t)) (j * d + t)
  gq <- U.thaw gq0
  gk <- U.thaw gk0
  gv <- U.thaw gv0
  forM_ [(dQ, atWq c, gq), (dK, atWk c, gk), (dV, atWv c, gv)] $ \(dM, w, gW) ->
    forN n $ \i -> forN d $ \t -> do
      g <- UM.unsafeRead dM (i * d + t)
      when (g /= 0) $ forN d $ \s -> do
        UM.unsafeModify gW (+ ix x (i * d + s) * g) (s * d + t)
        UM.unsafeModify dX (+ ix w (s * d + t) * g) (i * d + s)
  dx' <- U.freeze dX
  gq' <- U.freeze gq
  gk' <- U.freeze gk
  gv' <- U.freeze gv
  pure (dx', (gq', gk', gv'))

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

-- ---- 小さな語彙（この教材のために作った 32 語）。番号 = 並びの位置
vocab :: [String]
vocab = [ "<始>", "<?>", "<終>"
        , "赤い", "緑の", "黄色い", "青い", "紫の"                 -- 色（ブロックは赤・緑・黄、箱は青・紫）
        , "ブロック", "箱", "もの", "机", "全部"                    -- もの
        , "左", "右", "まん中"                                       -- 場所
        , "を", "に", "へ", "の", "と", "、", "。"                  -- つなぎ
        , "つかんで", "入れて", "置いて", "押して", "運んで", "片づけて"   -- 動き
        , "まず", "次に", "それから" ]                               -- 順番

-- 画面に出すときの書き方（gloss は日本語を出せないので、英語・つなぎの語はローマ字）
vocabEn :: [String]
vocabEn = [ "<BOS>", "<?>", "<EOS>"
          , "red", "green", "yellow", "blue", "purple"
          , "block", "box", "thing", "table", "all"
          , "left", "right", "middle"
          , "wo", "ni", "e", "no", "to", ",", "."
          , "grab", "put-in", "place", "push", "carry", "clear-up"
          , "first", "next", "then" ]

-- ローマ字（日本語の単語そのものを見せたいとき：01 の単語分けなど）
vocabRo :: [String]
vocabRo = [ "<BOS>", "<?>", "<EOS>"
          , "akai", "midori-no", "kiiroi", "aoi", "murasaki-no"
          , "burokku", "hako", "mono", "tsukue", "zenbu"
          , "hidari", "migi", "mannaka"
          , "wo", "ni", "e", "no", "to", ",", "."
          , "tsukande", "irete", "oite", "oshite", "hakonde", "katazukete"
          , "mazu", "tsugini", "sorekara" ]

romaTok :: Int -> String
romaTok k = at' vocabRo k "<?>"

vocabN, unkId :: Int
vocabN = 32
unkId = 1

vocabAt :: Int -> String                      -- 番号の語（なければ "<?>"）
vocabAt k = at' vocab k "<?>"

glossTok :: Int -> String                     -- 番号の語を画面用に
glossTok k = at' vocabEn k "<?>"

wordId :: String -> Int                       -- 語の番号（なければ <?> = 1）
wordId w = headOr unkId [ i | (i, v) <- zip [0 ..] vocab, v == w ]

-- 文 → 番号の列（いちばん長く一致する語から取る「最長一致」）。知らない文字は <?> 1 つにまとめる
toIds :: String -> [Int]
toIds = go False
  where
    go _ [] = []
    go unk s@(c : rest)
      | c == ' ' = go unk rest
      | otherwise = case longest s of
          Nothing -> if unk then go True rest else unkId : go True rest
          Just (k, n) -> k : go False (drop n s)
    longest s = foldl' (\b (k, w) -> let n = length w in if n > maybe 0 snd b && w `isPrefixOf` s then Just (k, n) else b) Nothing (drop 3 (zip [0 ..] vocab))

fromIds :: [Int] -> String                    -- 番号の列 → 文
fromIds = concatMap vocabAt

-- 文を画面用に：語は glossTok、知らない語は unkWords の書き方（なければ <?>）、語のあいだは空白
glossIds :: [Int] -> String
glossIds = unwords . map glossTok

glossText :: String -> String
glossText = unwords . go
  where
    go [] = []
    go s@(c : rest)
      | c == ' ' = go rest
      | otherwise = case [ (k, length w) | (k, w) <- drop 3 (zip [0 ..] vocab), w `isPrefixOf` s ] of
          [] -> let (u, r) = spanUnk s in (headOr "<?>" [ e | (j, e) <- unkWords, j == u ]) : go r
          ms -> let (k, n) = foldl' (\(bk, bn) (k', n') -> if n' > bn then (k', n') else (bk, bn)) (0, 0) ms in glossTok k : go (drop n s)
    spanUnk s = case s of
      [] -> ([], [])
      (c : r) | c == ' ' || any (`isPrefixOf` s) (drop 3 vocab) -> ([], s)
              | otherwise -> let (a, b) = spanUnk r in (c : a, b)

unkWords :: [(String, String)]                -- 語彙にない語の画面での書き方
unkWords = [("ボール", "booru(ball)"), ("棚", "tana(shelf)")]

colName, colEn :: [String]
colName = ["赤い", "緑の", "黄色い", "青い", "紫の"]   -- 色の番号 0〜4（0〜2 = ブロック、3・4 = 箱）
colEn = ["red", "green", "yellow", "blue", "purple"]

colRgb :: Int -> RGB
colRgb k = at' [(214, 52, 44), (52, 164, 80), (236, 196, 36), (40, 92, 214), (140, 70, 184)] k ink

tableRgb :: RGB                               -- 机の色
tableRgb = (226, 210, 180)

-- 画像に描く物：Item { 種類 0 ブロック / 1 箱 / 2 手先, 色, x, y }
data Item = Item { itKind, itCol :: !Int, itX, itY :: !Double }

-- ---- 16 × 16 の机の画像を作る。物 = Item { 種類 0 ブロック（3 × 3 の四角）/ 1 箱（5 × 5 の枠）/ 2 手先, 色, x, y }。x, y は 0〜1（y は奥が 1）
imgN :: Int
imgN = 16

pxOf, pyOf :: Double -> Int
pxOf x = max 0 (min (imgN - 1) (jsRound (x * i2d (imgN - 1))))
pyOf y = if isNaN y then 0 else max 0 (min (imgN - 1) (jsRound ((1 - y) * i2d (imgN - 1))))

rgbD :: RGB -> (Double, Double, Double)
rgbD (r, g, b) = (realToFrac r, realToFrac g, realToFrac b)

-- 画像：長さ 16 × 16 × 3、値は 0〜1。番号 = (行 × 16 + 列) × 3 + 色
renderScene :: [Item] -> Vec
renderScene items = runST $ do
  img <- UM.new (imgN * imgN * 3)
  let (tr, tg, tb) = rgbD tableRgb
  forM_ [0 .. imgN * imgN - 1] $ \p -> do
    UM.write img (p * 3) (tr / 255); UM.write img (p * 3 + 1) (tg / 255); UM.write img (p * 3 + 2) (tb / 255)
  let put px py c = when (px >= 0 && py >= 0 && px < imgN && py < imgN) $ do
        let (r, g, b) = rgbD c
            o = (py * imgN + px) * 3
        UM.write img o (r / 255); UM.write img (o + 1) (g / 255); UM.write img (o + 2) (b / 255)
  forM_ [1, 0, 2] $ \kind -> forM_ [ it | it <- items, itKind it == kind ] $ \it -> do   -- 箱 → ブロック → 手先 の順に上書き
    let cx = pxOf (itX it)
        cy = pyOf (itY it)
    case kind of
      1 -> forM_ [-2 .. 2] $ \dx -> forM_ [-2 .. 2] $ \dy -> when (abs dx == 2 || abs dy == 2) (put (cx + dx) (cy + dy) (colRgb (itCol it)))
      0 -> forM_ [-1 .. 1] $ \dx -> forM_ [-1 .. 1] $ \dy -> put (cx + dx) (cy + dy) (colRgb (itCol it))
      _ -> mapM_ (\(dx, dy) -> put (cx + dx) (cy + dy) ink) [(-1, -1), (1, -1), (-1, 1), (1, 1)]
  U.freeze img

-- 画像（0〜1、n × n）を左上 (x, y)、1 辺 w ピクセルで描く（1 画素 = 1 つの四角）
drawPixN :: Int -> Vec -> Float -> Float -> Float -> Picture
drawPixN n img x y w =
  let c = w / i2f n
      px p = let v k = f2 (clampv (vecAt img (p * 3 + k)) 0 1) * 255 in (v 0, v 1, v 2)
  in Pictures ([ Color (col (px (r * n + q))) (rectTL (x + i2f q * c) (y + i2f r * c) (c + 0.6) (c + 0.6)) | r <- [0 .. n - 1], q <- [0 .. n - 1] ]
               ++ [Color (col linec) (frameTL 1 x y w w)])

drawPix :: Vec -> Float -> Float -> Float -> Picture
drawPix = drawPixN imgN

-- 画像を ps × ps のパッチに切る。パッチ k = (行 r, 列 c) の中身を 1 列に並べたベクトル（長さ ps·ps·3）
cutPatches :: Vec -> Int -> [Vec]
cutPatches img ps =
  let n = imgN `div` ps
  in [ U.fromList [ vecAt img (((r * ps + y) * imgN + c * ps + x) * 3 + ch) | y <- [0 .. ps - 1], x <- [0 .. ps - 1], ch <- [0 .. 2] ]
     | r <- [0 .. n - 1], c <- [0 .. n - 1] ]

-- サイン・コサインの位置の情報（Transformer と同じ形の式）。長さ d
posEnc :: Int -> Int -> Vec
posEnc pos d = U.generate d (\i -> let i0 = i - i `mod` 2
                                       f = 100 ** (negate (i2d i0) / i2d d)
                                   in if even i then sin (i2d pos * f) else cos (i2d pos * f))

-- ---- いろいろな形のパラメータ（Double の並び）をまとめて Adam で動かす道具
-- Opt { oP = パラメータの並びのリスト, oM・oV = Adam の m・v, oT = 回数 }
data Opt = Opt { oP, oM, oV :: [Vec], oT :: !Int }

optNew :: [Vec] -> Opt
optNew ps = Opt ps (map zeroLike ps) (map zeroLike ps) 0
  where zeroLike p = U.replicate (U.length p) 0

-- 勾配 gs（nb 個の和）で 1 回動かす
optStep :: Opt -> [Vec] -> Double -> Double -> Opt
optStep o gs lr nb =
  let t = oT o + 1
      c1 = 1 - 0.9 ** i2d t
      c2 = 1 - 0.999 ** i2d t
      r = zipWith4' (adamVec c1 c2 lr nb) (oP o) gs (oM o) (oV o)
  in Opt [ p | (p, _, _) <- r ] [ m | (_, m, _) <- r ] [ v | (_, _, v) <- r ] t

-- 勾配 gs と、lossFn（パラメータ → 損失）の中心差分をくらべ、相対誤差の最大を返す（各並びの 6 か所くらい）
optGradCheck :: [Vec] -> ([Vec] -> Double) -> [Vec] -> Double
optGradCheck ps lossFn gs =
  let h = 1e-5
      one worst (k, p) =
        let g = at' gs k U.empty
            st = max 1 (U.length p `div` 6)
        in foldl' (\wst i -> let kp = U.unsafeIndex p i
                                 lp = lossFn (setAt k (p U.// [(i, kp + h)]) ps)
                                 lm = lossFn (setAt k (p U.// [(i, kp - h)]) ps)
                                 fd = (lp - lm) / (2 * h)
                                 gi = vecAt g i
                             in maxN wst (abs (fd - gi) / maxN 1e-7 (abs fd + abs gi))) worst [0, st .. U.length p - 1]
  in foldl' one 0 (zip [0 ..] ps)

-- ---- 注意（アテンション）の道具。行列は Double の並びに行ごとに並べる（n 行 × d 列なら [i * d + j]）
negInf :: Double
negInf = -1 / 0

-- ソフトマックス：exp(v − 最大) / 合計（いちばん大きい値を引いておくとあふれない）。−∞ は重み 0
softmaxOf :: Vec -> Vec
softmaxOf v =
  let m = U.foldl' (\a x -> if x > a then x else a) negInf v
      e = U.map (\x -> if x == negInf then 0 else exp (x - m)) v
      s = U.foldl' (+) 0 e
      s' = if s == 0 || isNaN s then 1 else s
  in U.map (/ s') e

-- (n × k) · (k × m)
matMul :: Vec -> Vec -> Int -> Int -> Int -> Vec
matMul a b n k m = U.generate (n * m) (\ij ->
  let (i, j) = ij `divMod` m
  in foldl' (\c t -> let av = U.unsafeIndex a (i * k + t) in if av == 0 then c else c + av * vecAt b (t * m + j)) 0 [0 .. k - 1])

-- 1 つの頭の注意の途中の値（逆伝播で使う）
data Attn = Attn { atX, atQ, atK, atV, atY :: !Vec, atA :: [Vec], atRows :: [Int], atN, atD :: !Int, atWq, atWk, atWv :: !Vec }

-- Q = XWq, K = XWk, V = XWv, A = softmax(QKᵀ/√d)（causal なら未来に −∞）, Y = X + AV。rows = 計算する行（クエリ）、Nothing なら全部
attnFwd :: Vec -> Int -> Int -> Vec -> Vec -> Vec -> Bool -> Maybe [Int] -> Attn
attnFwd x n d wq wk wv causal mrows =
  let rows = maybe [0 .. n - 1] id mrows
      q = matMul x wq n d d
      k = matMul x wk n d d
      v = matMul x wv n d d
      sc = 1 / sqrt (i2d d)
      aOf i = softmaxOf (U.generate n (\j -> if causal && j > i then negInf
                                            else foldl' (\z t -> z + U.unsafeIndex q (i * d + t) * U.unsafeIndex k (j * d + t)) 0 [0 .. d - 1] * sc))
      as = map aOf rows
      y = U.concat [ U.generate d (\t -> foldl' (\z j -> z + U.unsafeIndex a j * U.unsafeIndex v (j * d + t)) (U.unsafeIndex x (i * d + t)) [0 .. n - 1]) | (i, a) <- zip rows as ]
  in Attn x q k v y as rows n d wq wk wv

-- 逆伝播：dY（rows × d）から、重みの勾配 (gWq, gWk, gWv) に足し込み、(dX（n × d）, 新しい勾配) を返す
attnBwd :: Attn -> Vec -> (Vec, Vec, Vec) -> (Vec, (Vec, Vec, Vec))
attnBwd c dy (gq0, gk0, gv0) = runST $ do
  let n = atN c; d = atD c
      x = atX c; q = atQ c; k = atK c; v = atV c
      sc = 1 / sqrt (i2d d)
      ix vec i = U.unsafeIndex vec i
  dQ <- UM.replicate (n * d) 0
  dK <- UM.replicate (n * d) 0
  dV <- UM.replicate (n * d) 0
  dX <- UM.replicate (n * d) 0
  forM_ (zip3 [0 ..] (atRows c) (atA c)) $ \(r, i, a) -> do
    dA <- UM.replicate n 0
    forM_ [0 .. d - 1] $ \t -> UM.unsafeModify dX (+ vecAt dy (r * d + t)) (i * d + t)     -- 足し算の近道（残差）
    dotR <- newSTRef' 0
    forM_ [0 .. n - 1] $ \j -> do
      let aj = ix a j
      when (aj /= 0) $ do
        let z = foldl' (\zz t -> zz + vecAt dy (r * d + t) * ix v (j * d + t)) 0 [0 .. d - 1]
        forM_ [0 .. d - 1] $ \t -> UM.unsafeModify dV (+ aj * vecAt dy (r * d + t)) (j * d + t)
        UM.unsafeWrite dA j z
        UM.unsafeModify dotR (+ aj * z) 0
    dot <- UM.unsafeRead dotR 0
    forM_ [0 .. n - 1] $ \j -> do
      let aj = ix a j
      when (aj /= 0) $ do
        daj <- UM.unsafeRead dA j
        let ds = aj * (daj - dot) * sc                                                 -- ソフトマックスの微分
        forM_ [0 .. d - 1] $ \t -> do
          UM.unsafeModify dQ (+ ds * ix k (j * d + t)) (i * d + t)
          UM.unsafeModify dK (+ ds * ix q (i * d + t)) (j * d + t)
  gq <- U.thaw gq0
  gk <- U.thaw gk0
  gv <- U.thaw gv0
  forM_ [(dQ, atWq c, gq), (dK, atWk c, gk), (dV, atWv c, gv)] $ \(dM, w, gW) ->
    forM_ [0 .. n - 1] $ \i -> forM_ [0 .. d - 1] $ \t -> do
      g <- UM.unsafeRead dM (i * d + t)
      when (g /= 0) $ forM_ [0 .. d - 1] $ \s -> do
        UM.unsafeModify gW (+ ix x (i * d + s) * g) (s * d + t)
        UM.unsafeModify dX (+ ix w (s * d + t) * g) (i * d + s)
  dx' <- U.freeze dX
  gq' <- U.freeze gq
  gk' <- U.freeze gk
  gv' <- U.freeze gv
  pure (dx', (gq', gk', gv'))
  where newSTRef' z = UM.replicate 1 (z :: Double)

-- レイヤー正規化：平均 0・分散 1 にそろえる（学習する倍率とずらしは省略）
layerNormOf :: Vec -> Vec
layerNormOf v =
  let m = meanOf (U.toList v)
      s = sqrt (U.foldl' (\a x -> a + (x - m) * (x - m)) 0 v / i2d (U.length v) + 1e-5)
  in U.map (\x -> (x - m) / s) v

-- 行列の i 行目（d 列）
rowOf :: Vec -> Int -> Int -> Vec
rowOf m d i = U.generate d (\t -> vecAt m (i * d + t))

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
