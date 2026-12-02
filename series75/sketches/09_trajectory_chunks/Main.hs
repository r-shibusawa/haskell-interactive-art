-- ============================================
-- 75-09 軌跡ごと生成する ─ 1 歩ずつではなく、先の 16 点の軌跡（チャンク）をまとめて生成し、最初の k 点だけ実行して作り直す（後退ホライズン）。
--   ロボット（墨の点）は障害物を上か下から回ってゴール（緑）へ。条件 = いまの位置。生成はフローマッチング。
--   16 点（32 個の数）をそのまま作るのは小さなネットには重いので、軌跡を「なめらかな形 4 つの重ね合わせ」× x・y の 8 個の数で表して生成する。
--   k = 1：毎歩作り直すので反応は速いが、上と下を行ったり来たりして迷うことがある。k が大きいとなめらかだが、作り直すまで変化に気づかない。
-- 操作：← → 実行する点の数 k / スペース 新しいスタート / クリック スタートの位置 / R 学習をやり直す　（行動チャンクの話はシリーズ 74 の 05 へ）
-- ============================================
{-# LANGUAGE BangPatterns #-}
{-# OPTIONS_GHC -O2 #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM, forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.|.), (.&.))
import Data.List (foldl', sortBy)
import qualified Data.Map.Strict as M
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

hzn, nb, dimC :: Int
hzn = 16                                      -- ★ チャンクの点の数
nb = 4                                        -- ★ 形の数（x・y それぞれ）
dimC = 2 * nb

spd, obR, lane, sc :: Double
spd = 0.07                                    -- ★ 1 歩の長さ
obR = 0.26                                    -- ★ 障害物の半径
lane = 0.62                                   -- ★ 上下の通り道の高さ
sc = spd * 8

goal :: (Double, Double)
goal = (0.95, 0)                              -- ★ ゴール

kS :: [Int]
kS = [1, 2, 4, 8, 16]                         -- ★ えらべる k

hid, bs, stepsPerFrame, trainMax, nEx, odeSteps, nAlt, warmChunk :: Int
hid = 64
bs = 64
stepsPerFrame = 4
trainMax = 7000
nEx = 4000                                    -- ★ お手本から切り出す例の数
odeSteps = 6
nAlt = 8                                      -- ★ ほかに引いて見せる計画の数
warmChunk = 25                                -- R の直後の 250 回の学習を、1 コマにこの回数ずつ（画面を止めないため）

type P = (Double, Double)

-- ロボット：位置、通った道（新しい点が先頭）、いまの計画、ほかの計画、残りの実行数、…
data Agent = Agent { aP :: !P, aPath :: [P], aPlan :: Maybe [P], aAlts :: [[P]], aLeft :: !Int, aDone, aHit :: !Bool
                   , aReplans, aFlips, aLastSide, aWait :: !Int }

-- k ごとの成績：回数、ぶつかった回数、がたつきの合計、迷いの合計
data Tally = Tally { tN, tHit :: !Int, tJerk :: !Double, tFlips :: !Int }

data World = World
  { wExC      :: !Arr                         -- 例の係数（8 個ずつ）
  , wExP      :: !Arr                         -- 例の条件（いまの位置）
  , wNet      :: !Net
  , wOpt      :: !Adam
  , wSteps    :: !Int
  , wLossAcc  :: !Double
  , wLossHist :: [Double]
  , wKIdx     :: !Int
  , wAgent    :: !Agent
  , wRunSeed  :: !Int
  , wTally    :: M.Map Int Tally
  , wFrame    :: !Int                         -- p5.js 版の frameCount
  , wWarm     :: !Int                         -- まだ残っている最初の学習の回数
  , wRng      :: !Rng
  , wTest     :: [(String, Bool)] }

agent0 :: P -> Agent
agent0 p = Agent p [p] Nothing [] 0 False False 0 0 0 0

world0 :: World
world0 = finishWarm (rebuild (World U.empty U.empty (Net []) (makeAdam (Net [])) 0 0 [] 2 (agent0 (0, 0)) 1 M.empty 0 0 (rngOf 1) []))

main :: IO ()
main = runSketch (sketch "75-09 Trajectory chunks" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      let w = world0 { wTest = selfTest }
      U.sum (wExC w) `seq` pure w
  , skStep  = \_ _ w -> pure (step w)
  , skDraw  = draw
  , skEvent = event }

withRng :: World -> R a -> (a, World)
withRng w m = let (a, g) = runWith (wRng w) m in (a, w { wRng = g })

-- ---- 軌跡の形：φ_0(s) = s（まっすぐ進む）、φ_k(s) = sin(πks)（ふくらみ）、s = (i + 1)/16
basisAt :: Int -> Int -> Double
basisAt k i = let s = i2d (i + 1) / i2d hzn in if k == 0 then s else sin (pi * i2d k * s)

gram :: [[Double]]
gram = [ [ foldl' (+) 0 [ basisAt a i * basisAt b i | i <- [0 .. hzn - 1] ] | b <- [0 .. nb - 1] ] | a <- [0 .. nb - 1] ]

-- 小さな連立方程式（ガウスの消去法、部分ピボット）
solveLin :: [[Double]] -> [Double] -> [Double]
solveLin a y = let n = length y
                   m0 = zipWith (\r v -> r ++ [v]) a y
                   mf = foldl' elim m0 [0 .. n - 1]
               in [ (r !! n) / (r !! i) | (i, r) <- zip [0 ..] mf ]
  where
    elim m c =
      let p = foldl' (\pb r -> if abs (m !! r !! c) > abs (m !! pb !! c) then r else pb) c [c + 1 .. length m - 1]
          ms = [ if r == c then m !! p else if r == p then m !! c else m !! r | r <- [0 .. length m - 1] ]
          rc = ms !! c
          piv = rc !! c
      in [ if r == c then row else let f = (row !! c) / piv in [ if k < c then v else v - f * (rc !! k) | (k, v) <- zip [0 ..] row ]
         | (r, row) <- zip [0 ..] ms ]

-- ★ 16 点のずれ（÷ sc）→ 8 個の係数（最小二乗）
encodeChunk :: [P] -> [Double]
encodeChunk off = concat [ solveLin gram [ foldl' (+) 0 [ basisAt a i * comp q | (i, q) <- zip [0 ..] off ] | a <- [0 .. nb - 1] ] | comp <- [fst, snd] ]

-- 係数 → 16 点の位置（いまの位置 p から）
decodeChunk :: Arr -> Int -> P -> [P]
decodeChunk c at (px, py) =
  [ let x = foldl' (\s a -> s + (c U.! (at + a)) * basisAt a i) 0 [0 .. nb - 1]
        y = foldl' (\s a -> s + (c U.! (at + nb + a)) * basisAt a i) 0 [0 .. nb - 1]
    in (px + sc * x, py + sc * y)
  | i <- [0 .. hzn - 1] ]

-- ---- お手本：左から、障害物の上か下の通路を通ってゴールへ（折れ線の上を 1 歩 spd ずつ）
demoRoute :: Double -> Double -> Double -> [P]
demoRoute px py side =
  [(px, py)] ++ [ (-0.45, side * lane) | px < -0.45 ]
  ++ [ (0.45, if px < -0.45 then side * lane else if py >= 0 then lane else negate lane) | px < 0.45 ] ++ [goal]

walkRoute :: [P] -> Int -> [P]
walkRoute r n = go n 0 (headOr (0, 0) r)
  where
    rv = V.fromList r
    nr = V.length rv
    go 0 _ _ = []
    go k seg cur = let (seg', cur') = walk spd seg cur in cur' : go (k - 1) seg' cur'
    walk rem seg cur@(cx, cy)
      | rem > 0 && seg < nr - 1 =
          let (nx, ny) = rv V.! (seg + 1)
              tx = nx - cx
              ty = ny - cy
              d = hypot tx ty
          in if d <= rem then walk (rem - d) (seg + 1) (nx, ny)
             else (seg, (cx + (tx / d) * rem, cy + (ty / d) * rem))
      | otherwise = (seg, cur)

-- お手本の途中の 1 か所：条件 = そこにいる位置、正解 = 次の 16 点の係数、その 16 点
makeExample :: R (P, [Double], [P])
makeExample = do
  sx <- (\u -> -1 + 0.4 * u) <$> rnd
  sy <- (\u -> -0.7 + 1.4 * u) <$> rnd
  u3 <- rnd
  let side = if abs sy > 0.25 then (if u3 < 0.9 then jsSign sy else negate (jsSign sy)) else if u3 < 0.5 then 1 else -1
      full = walkRoute (demoRoute sx sy side) 60
  u4 <- rnd
  let k = floorI (u4 * 40)
      p@(px, py) = if k == 0 then (sx, sy) else at' full (k - 1) (sx, sy)
      ch0 = take hzn (drop k full)
      ch = ch0 ++ replicate (hzn - length ch0) (lastOr p ch0)
  pure (p, encodeChunk [ ((qx - px) / sc, (qy - py) / sc) | (qx, qy) <- ch ], ch)

-- 例を作り、ネットを最初から（最初の 250 回の学習は wWarm に入れて、何コマかに分けて進める）
rebuild :: World -> World
rebuild w0 =
  let ((exs, n), w) = withRng w0 { wRng = rngOf 7509 } ((,) <$> replicateR nEx makeExample <*> makeNet [dimC + tembN + 2, hid, hid, dimC])
  in w { wExC = U.fromList (concat [ c | (_, c, _) <- exs ]), wExP = U.fromList (concat [ [x, y] | ((x, y), _, _) <- exs ])
       , wNet = n, wOpt = makeAdam n, wSteps = 0, wLossAcc = 0, wLossHist = [], wTally = M.empty, wWarm = 250 }

lrAt :: Int -> Double
lrAt s = 0.006 * (0.15 + 0.85 * 0.5 * (1 + cos (pi * min 1 (i2d s / i2d trainMax))))

trainSome :: Int -> World -> World
trainSome k w0 = go k w0
  where
    go 0 w = w
    go i w
      | wSteps w >= trainMax = w
      | otherwise =
          let condOf j = pure [wExP w U.! (2 * j), wExP w U.! (2 * j + 1)]
              ((loss, n, o), w1) = withRng w (fmTrainStep (wNet w) (wOpt w) (wExC w) dimC bs (lrAt (wSteps w)) condOf 2 Nothing)
              st = wSteps w + 1
              acc = wLossAcc w + loss
              w2 = if st `mod` 50 == 0 then w1 { wLossHist = wLossHist w ++ [acc / 50], wLossAcc = 0 } else w1 { wLossAcc = acc }
          in go (i - 1) w2 { wNet = n, wOpt = o, wSteps = st }

finishWarm :: World -> World
finishWarm w = if wWarm w > 0 then newAgent Nothing (trainSome (wWarm w) w { wWarm = 0 }) else w

-- ★ いまの位置 p を条件に、n 本のチャンクを生成（係数の空間でノイズ → ODE）
genChunks :: Net -> P -> Int -> R [[P]]
genChunks net p@(px, py) n = do
  x0 <- U.fromList <$> replicateR (dimC * n) randn
  let cs = U.generate (2 * n) (\j -> if even j then px else py)
      h = 1 / i2d odeSteps
      x = foldl' (\xx s -> odeStep (\v t -> predVel net v n dimC t cs 2) xx (i2d s * h) h True) x0 [0 .. odeSteps - 1]
  pure [ decodeChunk x (k * dimC) p | k <- [0 .. n - 1] ]

-- 新しいスタート（いまの乱数の列は使わない：種 75090 + runSeed から作って、もとの列にもどす）
newAgent :: Maybe P -> World -> World
newAgent start w =
  let p = case start of
            Just q -> q
            Nothing -> withSeed (75090 + wRunSeed w) ((\a b -> (-1 + 0.3 * a, -0.15 + 0.3 * b)) <$> rnd <*> rnd)
  in w { wAgent = agent0 p, wRunSeed = wRunSeed w + 1 }

-- ★ 後退ホライズン：計画の最初の k 点だけ進む（1 回の呼び出しで 1 点）
execute :: Agent -> Agent
execute ag = case aPlan ag of
  Just ((qx, qy) : rest) ->
    let p@(x, y) = (clampv qx (-1.4) 1.4, clampv qy (-1.2) 1.2)
        path = p : aPath ag
        hit = hypot x y < obR
        a1 = ag { aP = p, aPath = path, aPlan = Just rest, aLeft = aLeft ag - 1 }
        a2 = if hit then a1 { aHit = True, aDone = True } else a1
    in if hypot (x - fst goal) (y - snd goal) < 0.13 || length path > 90 then a2 { aDone = True } else a2
  _ -> ag

sideOf :: [P] -> Int
sideOf plan = let s = foldl' (\a (x, y) -> if abs x < 0.45 then a + y else a) 0 plan
              in if s > 0.05 then 1 else if s < -0.05 then -1 else 0

jerk :: [P] -> Double                         -- 道の 2 階差分の 2 乗平均（path は古い順）
jerk path = let v = V.fromList path
                n = V.length v
                s = foldl' (+) 0 [ sq (c - 2 * b + a) | i <- [1 .. n - 2], let (a0, a1') = v V.! (i - 1), let (b0, b1) = v V.! i, let (c0, c1) = v V.! (i + 1)
                                                      , (a, b, c) <- [(a0, b0, c0), (a1', b1, c1)] ]
            in if n > 2 then s / i2d (n - 2) else 0

tick :: World -> World
tick w =
  let k = at' kS (wKIdx w) 4
      ag = wAgent w
  in if aDone ag
       then let ag' = ag { aWait = aWait ag + 1 }
            in if aWait ag' > 40
                 then let t0 = M.findWithDefault (Tally 0 0 0 0) k (wTally w)
                          t1 = Tally (tN t0 + 1) (tHit t0 + (if aHit ag then 1 else 0)) (tJerk t0 + jerk (reverse (aPath ag))) (tFlips t0 + aFlips ag)
                      in newAgent Nothing w { wTally = M.insert k t1 (wTally w) }
                 else w { wAgent = ag' }
       else let (ag1, w1) = if maybe True (const False) (aPlan ag) || aLeft ag <= 0
                              then let (ch, ww) = withRng w (genChunks (wNet w) (aP ag) (1 + nAlt))
                                       c0 = headOr [] ch
                                       sd = sideOf c0
                                       fl = if sd /= 0 && aLastSide ag /= 0 && sd /= aLastSide ag then 1 else 0
                                   in (ag { aPlan = Just c0, aAlts = drop 1 ch, aLeft = k, aReplans = aReplans ag + 1, aFlips = aFlips ag + fl
                                          , aLastSide = if sd /= 0 then sd else aLastSide ag }, ww)
                              else (ag, w)
            in w1 { wAgent = execute ag1 }

step :: World -> World
step w
  | wWarm w > 0 = let k = min warmChunk (wWarm w)
                      w1 = trainSome k w { wWarm = wWarm w - k }
                  in if wWarm w1 == 0 then newAgent Nothing w1 else w1
  | otherwise =
      let w1 = trainSome stepsPerFrame w { wFrame = wFrame w + 1 }
          w2 = if wFrame w1 `mod` 3 == 0 then tick w1 else w1
      in forceW w2

forceW :: World -> World
forceW w = wLossAcc w `seq` aP (wAgent w) `seq` length (aPath (wAgent w)) `seq` w

-- 画面の配置
layout :: Env -> (Float, Float, VW)
layout env = let s = min (envH env - 190) (envW env * 0.52)
                 ws = s * 1.25
             in (s, ws, VW (40 + ws / 2) (110 + s / 2) (s / 2.5))

draw :: Env -> World -> Picture
draw env w = view env
  [ paper env
  , hudTitle env "Generate whole trajectories: make a 16-point chunk, run the first k points, then replan"
      ("Left/Right points run k = " ++ show k ++ "   Space new start   Click start position   R retrain   (training " ++ show (wSteps w) ++ " / " ++ show trainMax ++ ")")
  , panelBox 40 110 ws s
  , Color (col obsc) (uncurry circleAt (vP vw (0, 0)) (2 * f2 obR * vs vw))
  , Color (col moss) (uncurry circleAt (vP vw goal) 20)
  , Color (colA 60 indigo) (Pictures [ polyline 1.5 (map (vP vw) (aP ag : al)) | al <- aAlts ag ])
  , case aPlan ag of
      Just pl@(_ : _) -> Pictures [ Color (col indigo) (polyline 3 (map (vP vw) (aP ag : pl)))
                                  , Color (col verm) (Pictures [ uncurry circleAt (vP vw q) 8 | q <- take (aLeft ag) pl ]) ]
      _ -> Blank
  , Color (col ink) (polyline 2.5 (map (vP vw) (reverse (aPath ag))))
  , Color (col (if aHit ag then badc else ink)) (uncurry circleAt (vP vw (aP ag)) 14)
  , if aHit ag then note "hit!" (vX vw (fst (aP ag)) + 12) (vY vw (snd (aP ag)) - 10) badc 15 else Blank
  , if wWarm w > 0 then note "training the first 250 steps ..." 56 136 indigo 14 else Blank
  , legend 40 (110 + s + 22) [(indigo, "current plan (16 points); faint = other plans it could draw"), (verm, "the k points to run next"), (ink, "path actually taken")]
  -- ---- 右：成績
  , panelBox px 110 pw 300
  , note "Scores for each k (mean over finished runs)" (px + 14) 136 ink 14
  , Pictures [ let c = if kk == k then indigo else dimc
               in note ("k=" ++ show kk ++ ": " ++ case M.lookup kk (wTally w) of
                          Just t -> show (tN t) ++ " runs, hit " ++ show (tHit t) ++ ", flip " ++ fmtN (i2d (tFlips t) / i2d (tN t)) 1 ++ ", jerk " ++ fmtN (tJerk t / i2d (tN t) * 1000) 2
                          Nothing -> "not yet") (px + 14) (166 + 24 * i2f j) c 14
             | (j, kk) <- zip [0 :: Int ..] kS ]
  , note "flip = plan switched up <-> down" (px + 14) (yb + 10) dimc 14
  , note "jerk = mean squared 2nd diff x 1000" (px + 14) (yb + 30) dimc 14
  , note ("now: " ++ show (aReplans ag) ++ " replans, " ++ show (aFlips ag) ++ " flips") (px + 14) (yb + 58) ink 14
  , if gh g > 45 then Pictures [ plotAxes g "training (x 50 steps)" "loss of guessing the velocity" [0, 70, 140] [0, 1, 2], drawCurve g (wLossHist w) indigo 2 ] else Blank
  , drawSelfTest env (wTest w) ]
  where
    k = at' kS (wKIdx w) 4
    ag = wAgent w
    (s, ws, vw) = layout env
    px = 40 + ws + 30
    pw = envW env - px - 30
    yb = 166 + 24 * i2f (length kS)
    g = G px 460 pw (max 50 (min 130 (envH env - 560))) 0 (i2d trainMax / 50) 0 2

event :: Env -> Event -> World -> IO World
event env ev w0 = pure $ case ev of
  EventKey (SpecialKey KeyLeft) Down _ _ -> newAgent Nothing w { wKIdx = max 0 (wKIdx w - 1) }
  EventKey (SpecialKey KeyRight) Down _ _ -> newAgent Nothing w { wKIdx = min (length kS - 1) (wKIdx w + 1) }
  EventKey (SpecialKey KeySpace) Down _ _ -> newAgent Nothing w
  EventKey (Char c) Down _ _ | c `elem` "rR" -> rebuild w
  EventKey (MouseButton LeftButton) Down _ pos ->
    let (_, _, vw) = layout env
        (mx, my) = toP5 env pos
        x = realToFrac ((mx - vox vw) / vs vw)
        y = realToFrac ((voy vw - my) / vs vw)
    in if x > -1.25 && x < 1.25 && abs y < 1.2 && hypot x y > obR + 0.05 then newAgent (Just (x, y)) w else w0
  _ -> w0
  where w = finishWarm w0                     -- キーの前に、残っている最初の学習をすませる（乱数の順番を p5.js 版と同じに）

-- ---------- やってみよう ----------
-- 1. スタートを障害物のまっすぐ左（y = 0）にクリックして、k = 1 と k = 8 で「迷い」をくらべよう
-- 2. k = 16 にすると、計画を作り直すのは何歩ごと？ ゴールの近くで何が起きる？
-- 3. nb を 2 にすると（形が 2 つ）、作れる道はどう変わる？ 6 にすると学習はおそくなる？
-- 4. お手本の side（上か下か）を全部 1 にすると、迷いはなくなる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest = withSeed 1 $ do
  seedRng 7520
  c <- U.fromList <$> replicateR dimC randn
  let pts = decodeChunk c 0 (0, 0)
      back = encodeChunk [ (x / sc, y / sc) | (x, y) <- pts ]
      err = foldl' maxN 0 [ abs (b - (c U.! j)) | (j, b) <- zip [0 ..] back ]
  exs <- replicateR 400 makeExample
  let worst = foldl' maxN 0 [ hypot (dx - ex) (dy - ey) | ((p, cf, epts)) <- exs, ((dx, dy), (ex, ey)) <- zip (decodeChunk (U.fromList cf) 0 p) epts ]
      bad = length [ () | (_, _, epts) <- exs, (ex, ey) <- epts, hypot ex ey < obR ]
      ag0 = Agent (0, 0) [(0, 0)] (Just [(0.1, 0), (0.2, 0), (0.3, 0), (0.4, 0)]) [] 2 False False 0 0 0 0
      ag = execute (execute ag0)
  n0 <- makeNet [dimC + tembN + 2, 6, 5, dimC]
  xy <- replicateR (dimC * 3) ((,) <$> randn <*> randn)
  let bx = buildIn (U.fromList (map fst xy)) 3 dimC ([0.1, 0.5, 0.9] !!) (U.fromList [-0.8, 0.1, -0.2, 0.5, 0.3, -0.4]) 2
      by = U.fromList (map snd xy)
      (_, gr) = mseStep n0 bx by 3 (zeroGrads n0)
  gc <- gradCheck n0 (\n -> mseLoss n bx by 3) gr 6
  let n = 300
  exs2 <- replicateR n makeExample
  let ec = U.fromList (concat [ cf | (_, cf, _) <- exs2 ])
      ep = U.fromList (concat [ [x, y] | ((x, y), _, _) <- exs2 ])
  n1 <- makeNet [dimC + tembN + 2, 32, 32, dimC]
  rows <- mapM (\k -> do
                  t <- rnd
                  zs <- replicateR dimC randn
                  pure (t, [ (1 - t) * z + t * (ec U.! (dimC * k + q)) | (q, z) <- zip [0 ..] zs ], [ ec U.! (dimC * k + q) - z | (q, z) <- zip [0 ..] zs ])) [0 .. n - 1]
  let et = U.fromList [ t | (t, _, _) <- rows ]
      bigX = buildIn (U.fromList (concatMap (\(_, a, _) -> a) rows)) n dimC (et U.!) ep 2
      ev = U.fromList (concatMap (\(_, _, b) -> b) rows)
      l0 = mseLoss n1 bigX ev n
      condOf i = pure [ep U.! (2 * i), ep U.! (2 * i + 1)]
  (n1', _) <- foldlR (\(nn, o) _ -> do { (_, nn', o') <- fmTrainStep nn o ec dimC 32 0.006 condOf 2 Nothing; pure (nn', o') }) (n1, makeAdam n1) [1 .. 300 :: Int]
  pure
    [ ("形の重ね合わせ：係数 → 16 点 → 係数 がもとにもどる（1e-9）", err < 1e-9 && length pts == hzn)
    , ("お手本の 16 点を 8 個の係数で表したときのずれ < 0.08（1 歩 = 0.07）", worst < 0.08)
    , ("お手本の軌跡は障害物に入らない（400 本 × 16 点）", bad == 0)
    , ("後退ホライズン：k = 2 なら計画の最初の 2 点だけ進み、残りは捨てられるのを待つ", aLeft ag == 0 && fst (aP ag) == 0.2 && length (aPath ag) == 3 && maybe 0 length (aPlan ag) == 2)
    , ("チャンク（8 個の数）+ 条件の入力で、逆伝播の勾配 = 中心差分（相対誤差 < 1e-4）", gc < 1e-4)
    , ("300 回学習すると、決まった評価用の組で速度を当てる損失が下がる", mseLoss n1' bigX ev n < l0) ]

-- ==================================================
-- ここから下は「生成モデルの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- 数の並び（点の集まり [x0, y0, x1, y1, …] やネットの入力）は Arr = U.Vector Double
-- ==================================================
-- ---- 色と小さな道具（インクのにじみ：生成りの紙、墨の文字、藍 = 生成したもの、朱 = お手本・データ）
type RGB = (Float, Float, Float)

bgc, ink, indigo, verm, moss, ochre, plum, teal, dimc, panelc, linec, okc, badc, obsc :: RGB
bgc = (245, 241, 232)                         -- 背景（生成りの紙）
ink = (30, 32, 44)                            -- 文字（墨）
indigo = (46, 64, 152)                        -- 藍 = 生成したもの
verm = (218, 72, 40)                          -- 朱 = お手本・データ
moss = (60, 126, 84)
ochre = (186, 132, 24)
plum = (126, 66, 140)
teal = (22, 122, 136)
dimc = (114, 108, 100)
panelc = (234, 228, 216)
linec = (192, 184, 170)
okc = (36, 128, 68)
badc = (200, 40, 50)
obsc = (60, 56, 70)                           -- 障害物

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

mixCol :: RGB -> RGB -> Float -> RGB
mixCol (a0, a1, a2) (b0, b1, b2) u = (a0 + (b0 - a0) * u, a1 + (b1 - a1) * u, a2 + (b2 - a2) * u)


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

ceilI :: Double -> Int
ceilI v = negate (floorI (negate v))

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

hypot :: Double -> Double -> Double          -- Math.hypot(a, b)：hypotJs [a, b] と同じ計算を速く
hypot a b
  | isInfinite a || isInfinite b = 1 / 0
  | isNaN a || isNaN b = 0 / 0
  | mx == 0 = 0
  | otherwise = let n1 = aa / mx
                    p1 = n1 * n1
                    c1 = p1 - p1
                    n2 = bb / mx
                    s2 = n2 * n2 - c1
                in sqrt (p1 + s2) * mx
  where aa = abs a
        bb = abs b
        mx = if bb > aa then bb else aa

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

-- 最初にいちばん大きい値の番号（同点なら小さい番号）
argMax :: [Double] -> Int
argMax xs = fst (foldl' (\(bi, bv) (i, v) -> if v > bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))

joinWith :: String -> [String] -> String
joinWith sep xs = case xs of
  [] -> ""
  (a : rest) -> a ++ concatMap (sep ++) rest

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


meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

-- Math.sign（0 は 0、NaN は NaN）
jsSign :: Double -> Double
jsSign v = if v > 0 then 1 else if v < 0 then -1 else v

-- +v.toFixed(d)（小数 d 桁に丸めた数）
fixedNum :: Int -> Double -> Double
fixedNum d v
  | not (isFin v) = v
  | otherwise = let n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer
                    r = fromRational (fromIntegral n / 10 ^ d) :: Double
                in if v < 0 then negate r else r

-- 3 けたごとにコンマ（toLocaleString）
commas :: Int -> String
commas n
  | n < 0 = '-' : commas (negate n)
  | otherwise = let s = show n
                    grp xs = if length xs <= 3 then [xs] else let (a, b) = splitAt (length xs - 3) xs in grp a ++ [b]
                in joinWith "," (grp s)

sq :: Double -> Double                        -- 2 乗（x ** 2）
sq v = v * v

type Arr = U.Vector Double                    -- 数の並び（点の集まり [x0, y0, x1, y1, …] など）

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

rndRange :: Double -> Double -> R Double      -- a〜b の小数（p5.js 版の rndRange）
rndRange a b = do u <- rnd; pure (a + (b - a) * u)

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

-- 世界ごとの乱数（p5.js 版の rndIn(st, i)）：状態 s（32 ビット）から (0〜1 の数, 次の状態)
rndIn :: Word32 -> (Double, Word32)
rndIn s = let a = s + 0x6d2b79f5 in (rndOut a, a)

-- [x >>> 0 || 1]：32 ビットに直して、0 なら 1
seedOf :: Int -> Word32
seedOf s = let w = fromIntegral s :: Word32 in if w == 0 then 1 else w

-- いまの列の状態を取り出す・入れる（世界ごとの乱数とまぜて使うとき）
getRng :: R Rng
getRng = R (\s -> (s, s))

putRng :: Rng -> R ()
putRng g = R (\_ -> ((), g))

-- ---- 小さなニューラルネット（全結合、隠れ層は tanh、出力はそのまま）。誤差逆伝播は手書き、最適化は Adam
-- 層 Layer：重み lW（W[o * nin + i] = 入力 i → 出力 o の重み）とバイアス lB
-- まとめて計算：入力 X は B 行 × nin 列を 1 本の Arr に並べたもの（行 = 1 つの例）
data Layer = Layer { lNin, lNout :: !Int, lW, lB :: !Arr }
newtype Net = Net { netL :: [Layer] }
type Grads = [(Arr, Arr)]                     -- 層ごとの (∂損失/∂W, ∂損失/∂b)
data Adam = Adam { adT :: !Int, adM, adV :: Grads }

makeNet :: [Int] -> R Net                     -- 重みは randn() × √(1/入力の数)
makeNet sizes = makeNetG sizes 1

makeNetG :: [Int] -> Double -> R Net          -- gain 倍の重みで
makeNetG sizes gain = do
  ls <- mapM (\(nin, nout) -> do
                let sc = gain * sqrt (1 / i2d nin)
                ws <- replicateR (nin * nout) (fmap (* sc) randn)
                pure (Layer nin nout (U.fromList ws) (U.replicate nout 0))) (zip sizes (drop 1 sizes))
  pure (forceNet (Net ls))

forceNet :: Net -> Net                        -- 中身を計算しきる（遅延をためない）
forceNet n = foldr (\l acc -> lW l `seq` lB l `seq` acc) () (netL n) `seq` n

netSizes :: Net -> [Int]
netSizes (Net ls) = case ls of
  [] -> []
  (l : _) -> lNin l : map lNout ls

-- 1 つの層の前向き（B 行まとめて）。最後の層だけ tanh をかけない
-- 速くするため出力 4 つを同時に計算する（それぞれの足す順番は 1 つずつのときと同じ）
layerFwd :: Bool -> Layer -> Int -> Arr -> Arr
layerFwd lastL (Layer nin nout w b) bsz h = U.create $ do
  out <- UM.unsafeNew (bsz * nout)
  let act s = if lastL then s else tanh s
      ix = U.unsafeIndex
      goN n = when (n < bsz) $ goO n 0 >> goN (n + 1)
      goO n o
        | o + 3 < nout = do
            let hi = n * nin
                r0 = o * nin
                r1 = r0 + nin
                r2 = r1 + nin
                r3 = r2 + nin
                oi = n * nout + o
                sm !a0 !a1 !a2 !a3 i
                  | i >= nin = do
                      UM.unsafeWrite out oi (act a0)
                      UM.unsafeWrite out (oi + 1) (act a1)
                      UM.unsafeWrite out (oi + 2) (act a2)
                      UM.unsafeWrite out (oi + 3) (act a3)
                  | otherwise = let hv = ix h (hi + i)
                                in sm (a0 + ix w (r0 + i) * hv) (a1 + ix w (r1 + i) * hv) (a2 + ix w (r2 + i) * hv) (a3 + ix w (r3 + i) * hv) (i + 1)
            sm (ix b o) (ix b (o + 1)) (ix b (o + 2)) (ix b (o + 3)) 0
            goO n (o + 4)
        | o < nout = do
            let hi = n * nin
                r = o * nin
                sm !s i = if i >= nin then s else sm (s + ix w (r + i) * ix h (hi + i)) (i + 1)
            UM.unsafeWrite out (n * nout + o) (act (sm (ix b o) 0))
            goO n (o + 1)
        | otherwise = pure ()
  goN 0
  pure out

-- 前向き：各層の出力を順に（acts !! 0 = 入力、最後が答え）。逆伝播で使う
netRun :: Net -> Arr -> Int -> [Arr]
netRun (Net ls) x bsz = go x ls
  where nl = length ls
        go h [] = [h]
        go h (l : rest) = let o = layerFwd (length rest == 0) l bsz h in o `seq` (h : go o rest)
        _ = nl

netOut :: Net -> Arr -> Int -> Arr              -- 答えだけ（B 行）
netOut net x bsz = lastOr U.empty (netRun net x bsz)

zeroGrads :: Net -> Grads
zeroGrads (Net ls) = [ (U.replicate (U.length (lW l)) 0, U.replicate (U.length (lB l)) 0) | l <- ls ]

-- ★ 逆伝播：gOut = ∂損失/∂出力（B 行）を受け取り、層を逆にたどって ∂損失/∂W, ∂損失/∂b を grads に足す。
--   grads が Nothing なら重みの勾配は作らない。戻り値 = (足した grads, ∂損失/∂入力)
--   足す順番は p5.js 版と同じ（例の番号 n の順、出力 o の順。勾配が 0 の所はとばす）
netBack :: Net -> [Arr] -> Int -> Arr -> Maybe Grads -> (Maybe Grads, Arr)
netBack (Net ls) acts bsz gOut mg = go (reverse (zip3 [0 :: Int ..] ls acts)) gOut []
  where
    gsV = fmap V.fromList mg
    go [] g done = (fmap (const done) mg, g)
    go ((k, Layer nin nout w _, h) : rest) g done =
      let gin = backIn (k > 0) nin nout bsz w h g
          done' = case gsV of
            Nothing -> done
            Just gv -> let (gw0, gb0) = gv V.! k
                           gw = backW nin nout bsz h g gw0
                           gb = U.generate nout $ \o ->
                                  let sm !s n = if n >= bsz then s else
                                                  let gv' = U.unsafeIndex g (n * nout + o) in sm (if gv' == 0 then s else s + gv') (n + 1)
                                  in sm (U.unsafeIndex gb0 o) 0
                       in gw `seq` gb `seq` ((gw, gb) : done)
      in (if k > 0 then gin `seq` () else ()) `seq` go rest gin done'   -- 入力についての勾配は使うときだけ計算する

-- ∂損失/∂入力：gin[n, i] = Σ_o g[n, o] · W[o, i]（o の順に足す）。隠れ層なら tanh の微分 1 − tanh² を掛ける
backIn :: Bool -> Int -> Int -> Int -> Arr -> Arr -> Arr -> Arr
backIn hidden nin nout bsz w h g = U.create $ do
  out <- UM.unsafeNew (bsz * nin)
  let ix = U.unsafeIndex
      fin j v = if hidden then let hj = ix h j in v * (1 - hj * hj) else v
      goN n = when (n < bsz) $ goI n 0 >> goN (n + 1)
      goI n i
        | i + 3 < nin = do
            let oi = n * nout
                j = n * nin + i
                sm !a0 !a1 !a2 !a3 o
                  | o >= nout = do
                      UM.unsafeWrite out j (fin j a0)
                      UM.unsafeWrite out (j + 1) (fin (j + 1) a1)
                      UM.unsafeWrite out (j + 2) (fin (j + 2) a2)
                      UM.unsafeWrite out (j + 3) (fin (j + 3) a3)
                  | otherwise = let gv = ix g (oi + o)
                                    r = o * nin + i
                                in if gv == 0 then sm a0 a1 a2 a3 (o + 1)
                                   else sm (a0 + gv * ix w r) (a1 + gv * ix w (r + 1)) (a2 + gv * ix w (r + 2)) (a3 + gv * ix w (r + 3)) (o + 1)
            sm 0 0 0 0 0
            goI n (i + 4)
        | i < nin = do
            let oi = n * nout
                j = n * nin + i
                sm !s o = if o >= nout then s else let gv = ix g (oi + o) in sm (if gv == 0 then s else s + gv * ix w (o * nin + i)) (o + 1)
            UM.unsafeWrite out j (fin j (sm 0 0))
            goI n (i + 1)
        | otherwise = pure ()
  goN 0
  pure out

-- ∂損失/∂W：gW[o, i] = もとの値 + Σ_n g[n, o] · h[n, i]（n の順に足す）
backW :: Int -> Int -> Int -> Arr -> Arr -> Arr -> Arr
backW nin nout bsz h g gw0 = U.create $ do
  out <- UM.unsafeNew (nout * nin)
  let ix = U.unsafeIndex
      goO o = when (o < nout) $ goI o 0 >> goO (o + 1)
      goI o i
        | i + 3 < nin = do
            let j = o * nin + i
                sm !a0 !a1 !a2 !a3 n
                  | n >= bsz = do
                      UM.unsafeWrite out j a0
                      UM.unsafeWrite out (j + 1) a1
                      UM.unsafeWrite out (j + 2) a2
                      UM.unsafeWrite out (j + 3) a3
                  | otherwise = let gv = ix g (n * nout + o)
                                    hi = n * nin + i
                                in if gv == 0 then sm a0 a1 a2 a3 (n + 1)
                                   else sm (a0 + gv * ix h hi) (a1 + gv * ix h (hi + 1)) (a2 + gv * ix h (hi + 2)) (a3 + gv * ix h (hi + 3)) (n + 1)
            sm (ix gw0 j) (ix gw0 (j + 1)) (ix gw0 (j + 2)) (ix gw0 (j + 3)) 0
            goI o (i + 4)
        | i < nin = do
            let j = o * nin + i
                sm !s n = if n >= bsz then s else let gv = ix g (n * nout + o) in sm (if gv == 0 then s else s + gv * ix h (n * nin + i)) (n + 1)
            UM.unsafeWrite out j (sm (ix gw0 j) 0)
            goI o (i + 1)
        | otherwise = pure ()
  goO 0
  pure out

-- grads に足すとき（Nothing を渡さない版）
netBackG :: Net -> [Arr] -> Int -> Arr -> Grads -> (Grads, Arr)
netBackG net acts bsz g gs = let (m, gx) = netBack net acts bsz g (Just gs) in (maybe gs id m, gx)

makeAdam :: Net -> Adam
makeAdam net = Adam 0 (zeroGrads net) (zeroGrads net)

-- Adam：勾配の平均 m と 2 乗の平均 v で 1 歩ずつ大きさをそろえる
adamStep :: Net -> Adam -> Grads -> Double -> (Net, Adam)
adamStep (Net ls) (Adam t0 ms vs) grads lr =
  let t = t0 + 1
      b1 = 0.9
      b2 = 0.999
      c1 = 1 - b1 ** i2d t
      c2 = 1 - b2 ** i2d t
      upd p g m v = runST $ do
        let n = U.length p
        p' <- UM.unsafeNew n
        m' <- UM.unsafeNew n
        v' <- UM.unsafeNew n
        forM_ [0 .. n - 1] $ \j -> do
          let gj = clampv (U.unsafeIndex g j) (-1e3) 1e3
              mj = b1 * U.unsafeIndex m j + (1 - b1) * gj
              vj = b2 * U.unsafeIndex v j + (1 - b2) * gj * gj
          UM.unsafeWrite m' j mj
          UM.unsafeWrite v' j vj
          UM.unsafeWrite p' j (U.unsafeIndex p j - (lr * (mj / c1)) / (sqrt (vj / c2) + 1e-8))
        (,,) <$> U.unsafeFreeze p' <*> U.unsafeFreeze m' <*> U.unsafeFreeze v'
      one l (gw, gb) (mw, mb) (vw, vb) =
        let (w', mw', vw') = upd (lW l) gw mw vw
            (b', mb', vb') = upd (lB l) gb mb vb
        in (l { lW = w', lB = b' }, (mw', mb'), (vw', vb'))
      rs = zipWith4' one ls grads ms vs
      ls' = [ a | (a, _, _) <- rs ]
      ms' = [ b | (_, b, _) <- rs ]
      vs' = [ c | (_, _, c) <- rs ]
      net' = forceNet (Net ls')
  in foldr (\(a, b) acc -> a `seq` b `seq` acc) () (ms' ++ vs') `seq` (net', Adam t ms' vs')
  where zipWith4' f (a : as) (b : bs) (c : cs) (d : ds) = f a b c d : zipWith4' f as bs cs ds
        zipWith4' _ _ _ _ _ = []

-- ★ 回帰の損失：0.5 × Σ(出力 − 正解)² の平均（B 行）。勾配を grads に足して (損失, grads) を返す
mseStep :: Net -> Arr -> Arr -> Int -> Grads -> (Double, Grads)
mseStep net x y bsz gs =
  let acts = netRun net x bsz
      out = lastOr U.empty acts
      bd = i2d bsz
      e j = U.unsafeIndex out j - U.unsafeIndex y j
      loss = U.foldl' (\s j -> let ej = e j in s + 0.5 * ej * ej) 0 (U.enumFromN 0 (U.length out))
      g = U.generate (U.length out) (\j -> e j / bd)
      (gs', _) = netBackG net acts bsz g gs
  in (loss / bd, gs')

mseLoss :: Net -> Arr -> Arr -> Int -> Double
mseLoss net x y bsz =
  let out = netOut net x bsz
      s = U.ifoldl' (\a j o -> let e = o - U.unsafeIndex y j in a + 0.5 * (e * e)) 0 out
  in s / i2d bsz

-- 1 つの重みを書きかえたネット（勾配チェック用）。isB = バイアスなら True
setParam :: Net -> Int -> Bool -> Int -> Double -> Net
setParam (Net ls) k isB j v = Net [ if i /= k then l else if isB then l { lB = lB l U.// [(j, v)] } else l { lW = lW l U.// [(j, v)] } | (i, l) <- zip [0 ..] ls ]

-- ★ 勾配チェック：手で書いた勾配と、重みを ±h だけ動かした差分 (L(θ+h) − L(θ−h)) / 2h をくらべる（相対誤差の最大）
--   lossOf = 書きかえたネットでの損失。調べる重みは乱数で count 個ずつ選ぶ
gradCheck :: Net -> (Net -> Double) -> Grads -> Int -> R Double
gradCheck net@(Net ls) lossOf grads count = foldlR one 0 [ (k, isB) | k <- [0 .. length ls - 1], isB <- [False, True] ]
  where
    h = 1e-5
    one worst (k, isB) = do
      let l = at' ls k (Layer 0 0 U.empty U.empty)
          p = if isB then lB l else lW l
          (gw, gb) = at' grads k (U.empty, U.empty)
          g = if isB then gb else gw
          n = U.length p
      foldlR (\wst _ -> do
                u <- rnd
                let j = floorI (u * i2d n)
                    old = p U.! j
                    lp = lossOf (setParam net k isB j (old + h))
                    lm = lossOf (setParam net k isB j (old - h))
                    num = (lp - lm) / (2 * h)
                    err = abs (num - g U.! j) / maxN 1e-6 (abs num + abs (g U.! j))
                pure (maxN wst err)) worst [1 .. min count n]

-- ---- 時刻の埋め込み：t（0〜1）を sin と cos の特徴にして入力に足す（ネットが「いまどの段か」を知るため）
tembF :: [Double]
tembF = [1, 2, 4, 8]                          -- ★ 周波数（× π）

tembN :: Int
tembN = 1 + 2 * length tembF                  -- 特徴の数（t そのもの + sin・cos）

tEmb :: Double -> [Double]                    -- [t, sin(πt), cos(πt), sin(2πt), …]
tEmb t = t : concat [ [sin (f * pi * t), cos (f * pi * t)] | f <- tembF ]

-- 入力の行を組み立てる：[x（dim 個）, 時刻の特徴, 条件（cdim 個）]。tOf n = 行 n の時刻、cs = 条件（B × cdim、なければ空）
buildIn :: Arr -> Int -> Int -> (Int -> Double) -> Arr -> Int -> Arr
buildIn xs bsz dim tOf cs cdim =
  let w = dim + tembN + cdim
      rows = V.generate bsz (\n -> U.fromListN tembN (tEmb (tOf n)))
  in U.generate (bsz * w) $ \k ->
       let (n, c) = k `quotRem` w
       in if c < dim then xs U.! (n * dim + c)
          else if c < dim + tembN then (rows V.! n) U.! (c - dim)
          else cs U.! (n * cdim + c - dim - tembN)

-- ---- フローマッチング：x_t = (1 − t) · x_0 + t · x_1（x_0 = ノイズ、x_1 = データ）。ネットは速度 x_1 − x_0 を当てる
-- pairs があれば（ノイズ, データ）の組をそのまま使う（リフロー）
fmTrainStep :: Net -> Adam -> Arr -> Int -> Int -> Double -> (Int -> R [Double]) -> Int -> Maybe Arr -> R (Double, Net, Adam)
fmTrainStep net opt xs dim bs lr condOf cdim pairs = do
  let n = U.length xs `div` dim
  rows <- replicateR bs $ do
    u1 <- rnd
    t <- rnd
    let i = floorI (u1 * i2d n)
    zs <- case pairs of
      Just pz -> pure [ pz U.! (i * dim + d) | d <- [0 .. dim - 1] ]
      Nothing -> replicateR dim randn
    let x1s = [ xs U.! (i * dim + d) | d <- [0 .. dim - 1] ]
        xv = [ (1 - t) * z + t * x1 | (z, x1) <- zip zs x1s ]
        vv = [ x1 - z | (z, x1) <- zip zs x1s ]
    c <- if cdim > 0 then condOf i else pure []
    pure (xv, vv, t, c)
  let x = U.fromList (concat [ a | (a, _, _, _) <- rows ])
      v = U.fromList (concat [ b | (_, b, _, _) <- rows ])
      ts = U.fromList [ c | (_, _, c, _) <- rows ]
      cs = U.fromList (concat [ d | (_, _, _, d) <- rows ])
      (loss, gs) = mseStep net (buildIn x bs dim (ts U.!) cs cdim) v bs (zeroGrads net)
      (net', opt') = adamStep net opt gs lr
  pure (loss, net', opt')

predVel :: Net -> Arr -> Int -> Int -> Double -> Arr -> Int -> Arr   -- ネットの速度（B 行）
predVel net x bsz dim t cs cdim = netOut net (buildIn x bsz dim (const t) cs cdim) bsz

-- ★ 常微分方程式 dx/dt = v(x, t) を 1 歩：オイラー法 / ホイン法（2 回聞いて平均）。velFn x t は速度の並びを返す
odeStep :: (Arr -> Double -> Arr) -> Arr -> Double -> Double -> Bool -> Arr
odeStep velFn x t h heun =
  let v1 = velFn x t
  in if not heun then U.imap (\j xj -> clampv (xj + h * (v1 U.! j)) (-8) 8) x
     else let xe = U.imap (\j xj -> xj + h * (v1 U.! j)) x
              v2 = velFn xe (t + h)
          in U.imap (\j xj -> clampv (xj + 0.5 * h * ((v1 U.! j) + (v2 U.! j))) (-8) 8) x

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

-- arr !! i を x = i に（drawCurveX は x = xs !! i）。長いときは間引いて 600 点まで
drawCurve :: G -> [Double] -> RGB -> Float -> Picture
drawCurve g arr = drawCurveX g (map i2d [0 :: Int ..]) arr

drawCurveX :: G -> [Double] -> [Double] -> RGB -> Float -> Picture
drawCurveX g xs arr c sw =
  let n = length arr
      stride = max 1 ((n + 599) `div` 600)
      pts = [ (gX g x, gY g v) | (i, x, v) <- zip3 [0 :: Int ..] xs arr, i `mod` stride == 0, isFin v ]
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


log10s :: Double -> Double
log10s v = logBase 10 (maxN 1e-9 v)

-- 矢印（線の色で先も塗る。長さ 0 なら描かない）
arrowTo :: Float -> Color -> (Float, Float) -> (Float, Float) -> Float -> Picture
arrowTo sw c (x1, y1) (x2, y2) hs0 =
  let l = hyp (x2 - x1) (y2 - y1)
      ux = (x2 - x1) / l
      uy = (y2 - y1) / l
      hs = min hs0 (l * 0.6)
  in if not (l >= 1e-6) then Blank else
     Color c (Pictures [ lineW sw (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
                       , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ])

-- 点の集まり [x0, y0, …] を画面に（y は上向き。r > 0 なら −r〜r の外は描かない）
dots :: Arr -> RGB -> Float -> Float -> VW -> Double -> Picture
dots pts c a d vw r = Color (colA a c) (Pictures [ circleAt (vX vw x) (vY vw y) d
                                                 | i <- [0 .. U.length pts `div` 2 - 1]
                                                 , let x = pts U.! (2 * i)
                                                       y = pts U.! (2 * i + 1)
                                                 , not (r > 0 && (abs x > r || abs y > r)), isFin x, isFin y ])

-- 正方形の窓（−r〜r）の枠と見出し
frameBox :: VW -> Double -> String -> Picture
frameBox vw r lab = Pictures [ Color (col linec) (frameTL 1 (vX vw (negate r)) (vY vw r) (2 * f2 r * vs vw) (2 * f2 r * vs vw))
                             , if null lab then Blank else note lab (vX vw (negate r)) (vY vw r - 8) ink 14 ]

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
          'σ' -> "s"; 'λ' -> "lambda"; 'ᵀ' -> "^T"; '√' -> "sqrt"; '≠' -> "!="; '⁴' -> "^4"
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
panelBox x y w h = Color (col panelc) (rectTL x y w h)

-- 左上の見出しと操作の説明（説明は幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (say t 30 38 22 (col ink) : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])


-- 点線（太さ wt、線 dash・すき間 gap の長さ）
dashLine :: Float -> Float -> Float -> (Float, Float) -> (Float, Float) -> Picture
dashLine wt dash gap (x1, y1) (x2, y2) =
  let l = hyp (x2 - x1) (y2 - y1)
      ux = (x2 - x1) / max 1e-6 l
      uy = (y2 - y1) / max 1e-6 l
      n = if isNaN l then 0 else min 400 (ceiling (l / (dash + gap)) :: Int)
  in Pictures [ lineW wt (x1 + ux * a, y1 + uy * a) (x1 + ux * b, y1 + uy * b)
              | k <- [0 .. n - 1], let a = i2f k * (dash + gap), let b = min l (a + dash), b > a ]

-- 点線の折れ線
dashPath :: Float -> Float -> Float -> [(Float, Float)] -> Picture
dashPath wt dash gap pts = Pictures (zipWith (dashLine wt dash gap) pts (drop 1 pts))

-- 紙の地（にじみの点 260 個。乱数の列は使わない）
paper :: Env -> Picture
paper env = Pictures [ Color (colA 5 indigo) (circleAt (f2 hx * envW env) (f2 hy * envH env) (20 + 90 * f2 hr)) | k <- [0 .. 259 :: Int]
                     , let kd = i2d k
                           hx = fract1 (abs (sin (kd * 12.9898) * 43758.5453))
                           hy = fract1 (abs (sin (kd * 78.233) * 12345.678))
                           hr = fract1 (abs (sin (kd * 3.7))) ]
  where fract1 v = v - i2d (floorI v)

-- 数の世界 → 画面：VW 原点の画面の位置 (vox, voy) と 1 あたりの画素数 vs。y は上向き
data VW = VW { vox, voy, vs :: !Float }

vX :: VW -> Double -> Float
vX vw x = vox vw + f2 x * vs vw

vY :: VW -> Double -> Float
vY vw y = voy vw - f2 y * vs vw

vP :: VW -> (Double, Double) -> (Float, Float)
vP vw (x, y) = (vX vw x, vY vw y)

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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col okc else col badc)
