-- ============================================
-- 76-07 夢の中で練習する ─ 潜在空間の世界モデルの中だけで方策（どう動くか）を練習し、本物で試す（Dreamer の考え方を小さくしたおもちゃ版）
-- ① 本物でランダムに動いて 600 歩だけ集める → ② 世界モデルを学ぶ：センサー 8 個 → 潜在 z（4 個）、z と行動 → 次の z、z → 報酬
-- ③ 夢の中で練習：本物は使わず、モデルの中で 25 歩先まで想像し、想像した報酬の合計の勾配で方策を直す（想像の中を逆伝播）
-- 右のグラフ：夢で練習した方策は、本物を 600 歩しか使っていない。本物だけで練習する方法（ランダムに直してためす）とくらべる
-- 操作：スペース 最初から（新しいデータ）/ ↑↓ 夢の長さ / D 想像の道 表示 ⇔ 消す / R 最初から（同じ種）
-- 考え方は Dyna（シリーズ 63 の 09：本物の経験を思い出して学ぶ）にも近い。ここでは想像したまったく新しい未来で学ぶ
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
import Control.Monad (foldM)
od, zd, ad, epLen :: Int
od = 8                                        -- ★ センサーの数
zd = 4                                        -- ★ 潜在の数
ad = 2                                        -- ★ 行動の数
epLen = 30                                    -- ★ 1 回の長さ

dt7 :: Double
dt7 = 0.1                                     -- ★ 刻み

goal7 :: (Double, Double)
goal7 = (0.5, 0.4)                            -- ★ 目標

nRandEp, wmSteps, actorSteps, wmPerFrame :: Int
nRandEp = 20                                  -- ★ 集める回数（× 30 歩）
wmSteps = 6000                                -- ★ 世界モデルを学ぶ回数
actorSteps = 600                              -- ★ 方策を学ぶ回数
wmPerFrame = 60                               -- ★ 1 コマに世界モデルを学ぶ回数

hzList :: [Int]
hzList = [5, 10, 25]                          -- ★ 夢の長さ

-- 1 つのデータ：(センサー, 行動, 報酬, 次のセンサー)
type Sample = (U.Vector Double, U.Vector Double, Double, U.Vector Double)

-- 世界モデル：enc（8 → 4、直線）、dec（4 → 8）、dyn（z と a → Δz、隠れ 32）、rew（z → 報酬、隠れ 16）
data Models = Models { mEnc, mDec, mDyn, mRew :: !Net }

-- 本物だけで練習する方（センサーをそのまま使う直線の方策）
data MF = MF { mfW :: !(U.Vector Double), mfBest, mfSig :: !Double, mfN :: !Int }

data Demo = Demo { dS :: [Double], dT :: !Int, dTrail :: [(Double, Double)] }

data World = World
  { wHz        :: !Int
  , wMix       :: !(U.Vector Double)          -- 状態 → センサー の混ぜる行列（8 × 4）
  , wData      :: V.Vector Sample
  , wStates    :: [[Double]]
  , wM         :: Models
  , wActor     :: !Net
  , wReadW     :: Maybe [[Double]]
  , wWmDone, wAcDone :: !Int
  , wCurveDream, wCurveReal :: [(Double, Double)]
  , wRealSteps :: !Int
  , wMf        :: MF
  , wShowDream :: !Bool
  , wDemo      :: Maybe Demo
  , wDemoZ     :: U.Vector Double
  , wSeed      :: !Int
  , wRng       :: !Rng
  , wTest      :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "76-07 Practice in a dream" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \env _ w -> pure (step env w)
  , skDraw  = draw
  , skEvent = event }

emptyNet :: Net
emptyNet = Net [] 0

world0 :: World
world0 = restart 76 (World 2 U.empty V.empty [] (Models emptyNet emptyNet emptyNet emptyNet) emptyNet Nothing 0 0 [] [] 0
                     (MF U.empty 0 0.3 0) True Nothing U.empty 76 (rngOf 1) [])

-- ---- 本物の世界：平面の上の点。行動 = 押す力（−1〜1）。報酬 = −（目標との距離）²。観測 = 状態を混ぜた 8 個のセンサー
envStep :: [Double] -> [Double] -> [Double]
envStep s a =
  let ax = clampv (at' a 0 0) (-1) 1
      ay = clampv (at' a 1 0) (-1) 1
      vx0 = at' s 2 0 + dt7 * (3 * ax - 1.5 * at' s 2 0)
      vy0 = at' s 3 0 + dt7 * (3 * ay - 1.5 * at' s 3 0)
      x0 = at' s 0 0 + dt7 * vx0
      y0 = at' s 1 0 + dt7 * vy0
      (x, vx) = if x0 < -1 || x0 > 1 then (clampv x0 (-1) 1, 0) else (x0, vx0)
      (y, vy) = if y0 < -1 || y0 > 1 then (clampv y0 (-1) 1, 0) else (y0, vy0)
  in [x, y, vx, vy]

envRew :: [Double] -> Double
envRew s = let dx = at' s 0 0 - fst goal7
               dy = at' s 1 0 - snd goal7
           in negate (dx * dx + dy * dy)

envObs :: U.Vector Double -> [Double] -> U.Vector Double
envObs mix s = U.generate od (\i -> foldl' (\o j -> o + outAt mix (i * 4 + j) * at' s j 0) 0 [0 .. 3])

envStart :: R [Double]
envStart = do { x <- rndRange (-0.9) 0.9; y <- rndRange (-0.9) 0.9; pure [x, y, 0, 0] }

newModels :: R (Models, Net)
newModels = do
  e <- mlpNew [od, zd]
  d <- mlpNew [zd, od]
  y <- mlpNew [zd + ad, 32, zd]
  r <- mlpNew [zd, 16, 1]
  a <- mlpNewS 0.1 [zd, ad]
  pure (Models e d y r, a)

zaIn :: U.Vector Double -> U.Vector Double -> U.Vector Double
zaIn z a = U.take zd z U.++ U.take ad a

-- 復元（センサーに戻す）+ 次の z の予測 + 報酬の予測、を一度に
wmTrain :: Models -> V.Vector Sample -> Int -> Double -> R Models
wmTrain m dat b lr = do
  idx <- randBatch (V.length dat) b
  let Models enc dec dyn rew = m
      (_, gs) = withGrads [enc, dec, dyn, rew] $ \mgs -> case mgs of
        [ge, gd, gy, gr] -> forM_ idx $ \k -> do
          let (o, a, r, o2) = dat V.! k
              ae = mlpForward enc o
              z = lastOr U.empty ae
              adc = mlpForward dec z
          g1 <- mlpBackward dec (Just gd) adc (U.imap (\i v -> v - outAt o i) (lastOr U.empty adc))
          let z2 = mlpOut enc o2
              an = mlpForward dyn (zaIn z a)
          g2 <- mlpBackward dyn (Just gy) an (U.imap (\i v -> v - (outAt z2 i - outAt z i)) (lastOr U.empty an))
          let gz = U.generate zd (\i -> (0 + outAt g1 i) + outAt g2 i)
              ar = mlpForward rew z2
          _ <- mlpBackward rew (Just gr) ar (vec [outAt (lastOr U.empty ar) 0 - r])
          _ <- mlpBackward enc (Just ge) ae gz
          pure ()
        _ -> pure ()
      gOf i = at' gs i []
      nb = i2d b
  pure (Models (adamStep enc (gOf 0) lr nb) (adamStep dec (gOf 1) lr nb) (adamStep dyn (gOf 2) lr nb) (adamStep rew (gOf 3) lr nb))

wmLoss :: Models -> [Sample] -> Double
wmLoss (Models enc dec dyn rew) set =
  let one s0 (o, a, r, o2) =
        let z = mlpOut enc o
            y = mlpOut dec z
            z2 = mlpOut enc o2
            d = mlpOut dyn (zaIn z a)
            s1 = foldl' (\s i -> let e = outAt y i - outAt o i in s + 0.5 * (e * e)) s0 [0 .. od - 1]
            s2 = foldl' (\s i -> let e = outAt d i - (outAt z2 i - outAt z i) in s + 0.5 * (e * e)) s1 [0 .. zd - 1]
            er = outAt (mlpOut rew z2) 0 - r
        in s2 + 0.5 * (er * er)
  in foldl' one 0 set / i2d (length set)

-- 方策：a = tanh(W z + b)
actOf :: Net -> U.Vector Double -> ([U.Vector Double], U.Vector Double)
actOf net z = let acts = mlpForward net z in (acts, U.map tanh (lastOr U.empty acts))

-- 夢の 1 歩の記録（方策・dyn・rew の各層の出力と行動）
data Tape = Tape { tAA :: [U.Vector Double], tA :: U.Vector Double, tAN, tAR :: [U.Vector Double] }

-- z0 から hz 歩、モデルの中だけで進める：(報酬の列, 通った z, 記録)
dreamOne :: Models -> Net -> U.Vector Double -> Int -> ([Double], [U.Vector Double], [Tape])
dreamOne m actor z0 hz = go 0 z0 [] [z0] []
  where
    go t z rs path tape
      | t >= hz = (reverse rs, reverse path, reverse tape)
      | otherwise =
          let (aa, a) = actOf actor z
              an = mlpForward (mDyn m) (zaIn z a)
              d = lastOr U.empty an
              zn = U.imap (\i v -> v + outAt d i) z
              ar = mlpForward (mRew m) zn
          in go (t + 1) zn (outAt (lastOr U.empty ar) 0 : rs) (zn : path) (Tape aa a an ar : tape)

-- ★ 夢：報酬の合計の平均と、想像の道。grad なら方策の勾配（−報酬の）も（想像した未来をさかのぼって逆伝播。世界モデルは動かさず、方策だけ直す）
imagineRun :: Models -> Net -> [U.Vector Double] -> Int -> (Double, [[U.Vector Double]], Grads)
imagineRun m actor starts hz =
  let runs = map (\z -> dreamOne m actor z hz) starts
      n = i2d (length starts)
      tot = foldl' (+) 0 (concat [ rs | (rs, _, _) <- runs ])
      grads = headOr [] (snd (withGrads [actor] (\mgs -> do
        let mg = headOr [] mgs
        forM_ runs $ \(_, _, tape) ->
          foldM (\gz (Tape aa a an ar) -> do
                    gr <- mlpBackward (mRew m) Nothing ar (vec [-1 / n])
                    let gz1 = U.generate zd (\i -> outAt gz i + outAt gr i)
                    gin <- mlpBackward (mDyn m) Nothing an gz1
                    let ga = U.generate ad (\i -> outAt gin (zd + i) * (1 - outAt a i * outAt a i))
                    gzA <- mlpBackward actor (Just mg) aa ga
                    pure (U.generate zd (\i -> outAt gz1 i + outAt gin i + outAt gzA i))) (U.replicate zd 0) (reverse tape))))
  in (tot / n, [ p | (_, p, _) <- runs ], grads)

-- 本物での成績（乱数の列は使わない：種 sd で別に引く）
realReturn :: U.Vector Double -> Net -> Net -> Int -> Int -> Double
realReturn mix enc actor n sd = withSeed sd $ do
  tots <- replicateR n $ do
    s0 <- envStart
    let go (s, tot) _ = let s' = envStep s (U.toList (snd (actOf actor (mlpOut enc (envObs mix s))))) in (s', tot + envRew s')
    pure (snd (foldl' go (s0, 0) [1 .. epLen]))
  pure (foldl' (+) 0 tots / i2d n)

-- 本物だけで練習する方の評価（センサーをそのまま使う直線の方策）
realReturnNoEnc :: U.Vector Double -> U.Vector Double -> Int -> Int -> Double
realReturnNoEnc mix w n sd = withSeed sd $ do
  tots <- replicateR n $ do
    s0 <- envStart
    let polA s = let o = envObs mix s
                 in [ tanh (foldl' (\v i -> v + outAt w (k * (od + 1) + i) * outAt o i) (outAt w (k * (od + 1) + od)) [0 .. od - 1]) | k <- [0 .. ad - 1] ]
        go (s, tot) _ = let s' = envStep s (polA s) in (s', tot + envRew s')
    pure (snd (foldl' go (s0, 0) [1 .. epLen]))
  pure (foldl' (+) 0 tots / i2d n)

restart :: Int -> World -> World
restart sd w =
  let ((mix, dat, sts, ms, actor), g) = runWith (rngOf sd) $ do
        mr <- replicateR (od * 4) randn
        let mx = U.fromList (map (* 0.6) mr)
        eps <- replicateR nRandEp $ do
          s0 <- envStart
          let go (_, _, []) = pure []
              go (s, a, t : ts) = do
                a' <- if t `mod` 3 == 0 then do { x <- rndRange (-1) 1; y <- rndRange (-1) 1; pure [x, y] } else pure a
                let s2 = envStep s a'
                rest <- go (s2, a', ts)
                pure (((envObs mx s, vec a', envRew s2, envObs mx s2), s) : rest)
          go (s0, [0, 0], [0 .. epLen - 1])
        (m, a) <- newModels
        let ds = concat eps
        pure (mx, V.fromList (map fst ds), map snd ds, m, a)
      w0 = U.replicate (ad * (od + 1)) 0
      best = realReturnNoEnc mix w0 4 900
  in w { wSeed = sd, wMix = mix, wData = dat, wStates = sts, wM = ms, wActor = actor, wWmDone = 0, wAcDone = 0, wCurveDream = []
       , wRealSteps = 4 * epLen, wCurveReal = [(i2d (4 * epLen), realReturnNoEnc mix w0 8 999)], wReadW = Nothing, wDemo = Nothing
       , wMf = MF w0 best 0.3 0, wRng = g }

-- 絵にするためだけ：z → (x, y) の直線の読み出し（最小二乗）
fitReadout :: World -> Maybe [[Double]]
fitReadout w = lstsq [ U.toList (mlpOut (mEnc (wM w)) o) ++ [1] | (o, _, _, _) <- V.toList (wData w) ] [ [at' s 0 0, at' s 1 0] | s <- wStates w ] 1e-6

zToXY :: World -> U.Vector Double -> (Double, Double)
zToXY w z = case wReadW w of
  Just rw -> let p = linApply rw (U.toList z ++ [1]) in (at' p 0 0, at' p 1 0)
  Nothing -> (0, 0)

hzOf :: World -> Int
hzOf w = at' hzList (wHz w) 25

step :: Env -> World -> World
step env w0 = w5 { wRng = g }
  where
    hz = hzOf w0
    (w5, g) = runWith (wRng w0) $ do
      -- ---- 学ぶ（1 コマに少しずつ）
      w1 <- if wWmDone w0 < wmSteps
              then do
                let k = min wmPerFrame (wmSteps - wWmDone w0)
                m <- foldlR (\m _ -> wmTrain m (wData w0) 16 3e-3) (wM w0) [1 .. k]
                let wa = w0 { wM = m, wWmDone = wWmDone w0 + k }
                pure (if wWmDone wa >= wmSteps
                        then let wb = wa { wReadW = fitReadout wa }
                             in wb { wCurveDream = wCurveDream wb ++ [(i2d (wAcDone wb), realReturn (wMix wb) (mEnc m) (wActor wb) 8 999)] }
                        else wa)
              else if wAcDone w0 < actorSteps
                then do
                  let k = min 4 (actorSteps - wAcDone w0)
                  actor <- foldlR (\a _ -> do
                             idx <- randBatch (V.length (wData w0)) 8
                             let st = [ mlpOut (mEnc (wM w0)) o | i <- idx, let (o, _, _, _) = wData w0 V.! i ]
                                 (_, _, gr) = imagineRun (wM w0) a st hz
                             pure (adamStep a gr 1e-2 1)) (wActor w0) [1 .. k]
                  let wa = w0 { wActor = actor, wAcDone = wAcDone w0 + k }
                  pure (if wAcDone wa `mod` 20 == 0
                          then wa { wCurveDream = wCurveDream wa ++ [(i2d (wAcDone wa), realReturn (wMix wa) (mEnc (wM wa)) actor 8 999)] }
                          else wa)
                else pure w0
      -- ---- 本物だけで練習：方策の数をランダムにずらし、本物で 4 回ためして良ければ採用（2 コマに 1 回）
      w2 <- if wRealSteps w1 < 40000 && envFrame env `mod` 2 == 0
              then do
                let mf = wMf w1
                zs <- replicateR (U.length (mfW mf)) randn
                let cand = U.fromList (zipWith (\v z -> v + mfSig mf * z) (U.toList (mfW mf)) zs)
                    r = realReturnNoEnc (wMix w1) cand 4 900
                    mf1 = if r > mfBest mf then mf { mfW = cand, mfBest = r, mfSig = min 1 (mfSig mf * 1.3), mfN = mfN mf + 1 }
                          else mf { mfSig = max 0.02 (mfSig mf * 0.93), mfN = mfN mf + 1 }
                    rs = wRealSteps w1 + 4 * epLen
                pure w1 { wMf = mf1, wRealSteps = rs
                        , wCurveReal = if mfN mf1 `mod` 4 == 0 then wCurveReal w1 ++ [(i2d rs, realReturnNoEnc (wMix w1) (mfW mf1) 8 999)] else wCurveReal w1 }
              else pure w1
      -- ---- 本物の世界で、いまの方策を動かす
      if wWmDone w2 >= wmSteps
        then do
          demo <- case wDemo w2 of
                    Just d | dT d < epLen -> pure d
                    _ -> do { s <- envStart; pure (Demo s 0 []) }
          let z = mlpOut (mEnc (wM w2)) (envObs (wMix w2) (dS demo))
              demo' = if envFrame env `mod` 3 == 0
                        then let s' = envStep (dS demo) (U.toList (snd (actOf (wActor w2) z))) in Demo s' (dT demo + 1) (dTrail demo ++ [(at' s' 0 0, at' s' 1 0)])
                        else demo
          pure w2 { wDemo = Just demo', wDemoZ = z }
        else pure w2

draw :: Env -> World -> Picture
draw env w = view env
  ( [ tankBg env
    , hudTitle env "Practice in a dream: train the policy only on futures imagined inside the world model (toy version)"
        "Space restart (new data)   Up/Down dream length   D show / hide the imagined path   R restart (same seed)"
    , panelBox ox oy tt tt
    , let (gx', gy') = toS goal7 in Color (col mint) (Pictures [ringAt gx' gy' 34 3, ringAt gx' gy' 10 3]) ]
  ++ (case wDemo w of
        Just demo | wWmDone w >= wmSteps ->
          [ if wShowDream w
              then let (_, ps, _) = imagineRun (wM w) (wActor w) [wDemoZ w] hz
                   in Color (colA 200 coral) (dashPath 2 4 5 (map (toS . zToXY w) (headOr [] ps)))
              else Blank
          , Color (colA 150 gold) (polyline 2 (map toS (dTrail demo)))
          , let (bx, by) = toS (at' (dS demo) 0 0, at' (dS demo) 1 0) in Color (col gold) (circleAt bx by 18)
          , drawBars (U.toList (wDemoZ w)) (ox + tt + 20) (oy + 20) "latent z" lilac
          , drawBars (U.toList (envObs (wMix w) (dS demo))) (ox + tt + 20) (oy + 170) "8 sensors" aqua ]
        _ -> [])
  ++ [ note ("Gold = real point (current policy)   dashed = " ++ show hz ++ " dream steps from there") ox (oy + tt + 26) ink 13
     , note "Green ring = goal. Reward = -(distance to the goal)^2" ox (oy + tt + 48) dimc 13
     , panelBox ox (oy + tt + 70) (tt + 130) 100
     , note ("1. Collected only " ++ show (V.length (wData w)) ++ " random real steps") (ox + 16) (oy + tt + 96) ink 14
     , note phase (ox + 16) (oy + tt + 122) (if wWmDone w < wmSteps then aqua else gold) 15
     , note ("Dream length " ++ show hz ++ " steps (Up/Down)") (ox + 16) (oy + tt + 148) dimc 13
     -- ---- 右：本物での成績と、使った本物の歩数
     , plotAxes g "real steps used (log10: 2 = 100, 3 = 1000, 4 = 10000)" "real score (sum of 30 rewards, mean of 8 runs)" [2, 3, 4] [-40, -30, -20, -10, 0]
     , Color (col aqua) (polyline 2 [ (gX g (log10Safe (maxN 100 s)), gY g v) | (s, v) <- wCurveReal w ])
     , Color (col gold) (polyline 4 [ (dx + f2 a / i2f actorSteps * 6, gY g v) | (a, v) <- wCurveDream w ])
     , Pictures [ Color (col gold) (circleAt (dx + f2 a / i2f actorSteps * 6) (gY g v) 10) | (a, v) <- take 1 (reverse (wCurveDream w)) ]
     , legend (rx + 10) 505 [(gold, "Dream practice (only " ++ show (V.length (wData w)) ++ " real steps)"), (aqua, "Real-only practice (random tweaks, 4 real tries)")]
     , panelBox rx 555 gwid 130
     , note ("Dream: score " ++ fmtN lastD 1 ++ "   real steps " ++ show (V.length (wData w))) (rx + 16) 583 gold 15
     , note ("Real only: score " ++ fmtN (snd (lastOr (0, 0 / 0) (wCurveReal w))) 1 ++ "   real steps " ++ show (wRealSteps w)) (rx + 16) 609 aqua 15
     , note "Doing nothing ~ -31. A hand-made straight-to-goal policy ~ -6" (rx + 16) 637 dimc 13
     , note "In a dream you can practise thousands of times without the robot" (rx + 16) 661 dimc 13
     , drawSelfTest env (wTest w) ] )
  where
    hz = hzOf w
    tt = min 440 (envH env - 260)
    ox = 40
    oy = 120
    toS (x, y) = (ox + f2 (x + 1) * tt / 2, oy + f2 (1 - y) * tt / 2)
    phase | wWmDone w < wmSteps = "2. Learning the world model " ++ show (wWmDone w) ++ " / " ++ show wmSteps
          | wAcDone w < actorSteps = "3. Practising in the dream " ++ show (wAcDone w) ++ " / " ++ show actorSteps
          | otherwise = "4. Practice done: trying it in the real world"
    rx = ox + tt + 190
    gwid = max 240 (envW env - rx - 40)
    g = G (rx + 10) 140 (gwid - 10) 300 2 4.7 (-40) 0
    dx = gX g (log10Safe (i2d (V.length (wData w))))
    lastD = if null (wCurveDream w) then 0 / 0 else snd (last (wCurveDream w))

drawBars :: [Double] -> Float -> Float -> String -> RGB -> Picture
drawBars v x y ttl c = Pictures
  [ note ttl x y ink 13
  , Color (col c) (Pictures [ let h = f2 (clampv vi (-2) 2) * 25 in rectTL (x + i2f i * 18) (y + 70 - max 0 h) 12 (abs h) | (i, vi) <- zip [0 :: Int ..] v ])
  , Color (col linec) (Line [(x - 2, y + 70), (x + i2f (length v) * 18, y + 70)]) ]

event :: Env -> Event -> World -> IO World
event _ ev w = case ev of
  EventKey (SpecialKey KeySpace) Down _ _ -> pure (restart (wSeed w + 1) w)
  EventKey (SpecialKey KeyUp) Down _ _ -> pure (changeHz 1 w)
  EventKey (SpecialKey KeyDown) Down _ _ -> pure (changeHz (-1) w)
  EventKey (Char c) Down _ _
    | c == 'r' || c == 'R' -> pure (restart 76 w { wHz = 2 })
    | c == 'd' || c == 'D' -> pure w { wShowDream = not (wShowDream w) }
  _ -> pure w

-- 夢の長さを変えたら、方策だけ最初から練習し直す
changeHz :: Int -> World -> World
changeHz dlt w =
  let w1 = w { wHz = max 0 (min (length hzList - 1) (wHz w + dlt)) }
  in if wWmDone w1 >= wmSteps
       then let (actor, g) = runWith (rngOf (wSeed w1 + 5)) (mlpNewS 0.1 [zd, ad])
            in w1 { wActor = actor, wAcDone = 0, wRng = g, wCurveDream = [(0, realReturn (wMix w1) (mEnc (wM w1)) actor 8 999)] }
       else w1

-- ---------- やってみよう ----------
-- 1. 夢の長さを 5 歩にすると、本物での成績はどうなる？（遠い目標の良さが見えない）
-- 2. nRandEp を 5 にすると（集めるデータが少ない）、夢の練習は本物でうまくいく？
-- 3. 本物だけで練習する方は、夢と同じ成績になるまでに本物を何歩使った？
-- 4. 想像の道（点線）と、本当に進んだ道（金）は合っている？ 合わない所はどこ？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest = withSeed 1 $ do
  seedRng 71
  mr <- replicateR (od * 4) randn
  let mix = U.fromList (map (* 0.6) mr)
      s = [0.2, -0.3, 0.5, 0.1]
      o = envObs mix s
      m k = mix U.! k
      okObs = U.length o == od && near (o U.! 3) (m 12 * 0.2 + m 13 * (-0.3) + m 14 * 0.5 + m 15 * 0.1) 1e-12
      okStep = near (at' (envStep s [1, 0]) 2 0) (0.5 + dt7 * (3 - 1.5 * 0.5)) 1e-12
  eps <- replicateR 4 $ do
    st0 <- envStart
    foldlR (\(st, acc) _ -> do
              x <- rndRange (-1) 1
              y <- rndRange (-1) 1
              let a = [x, y]
                  s2 = envStep st a
              pure (s2, acc ++ [(envObs mix st, vec a, envRew s2, envObs mix s2)])) (st0, []) [1 .. 20 :: Int]
  let dat = V.fromList (concatMap snd eps)
  (ms0, actor0) <- newModels
  let set = take 40 (V.toList dat)
      l0 = wmLoss ms0 set
  ms <- foldlR (\mm _ -> wmTrain mm dat 8 3e-3) ms0 [1 .. 300 :: Int]
  let st = [ mlpOut (mEnc ms) o' | i <- [0, 1, 2 :: Int], let (o', _, _, _) = dat V.! (i * 9) ]
      (_, _, gr) = imagineRun ms actor0 st 6
      err = gradAgree [actor0] [gr] (\ns -> let (r, _, _) = imagineRun ms (headOr actor0 ns) st 6 in negate r)
      (r0, _, _) = imagineRun ms actor0 st 10
      actor1 = foldl' (\a _ -> let (_, _, g1) = imagineRun ms a st 10 in adamStep a g1 1e-2 1) actor0 [1 .. 100 :: Int]
      (r1, _, _) = imagineRun ms actor1 st 10
      (_, ps, _) = imagineRun ms actor1 st 7
  pure
    [ ("センサー = 混ぜる行列 × 状態（8 個）", okObs)
    , ("本物の 1 歩 = 式（壁から遠いとき）", okStep)
    , ("世界モデル：300 回学ぶと損失が半分より小さくなる", wmLoss ms set < 0.5 * l0)
    , ("夢の報酬の合計の勾配（想像の中を逆伝播）= 中心差分（相対 1e-4）", err < 1e-4)
    , ("夢の中で 100 回練習すると、想像の中の報酬の合計が増える", r1 > r0)
    , ("想像の道は 3 本 × 8 個の z（はじめ + 7 歩）", length ps == 3 && all (\q -> length q == 8 && U.length (at' q 7 U.empty) == zd) ps) ]

-- ==================================================
-- ここから下は「世界モデルの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（夢の水槽：深い青緑の水、うすい水色の文字、さんご色と金色）
type RGB = (Float, Float, Float)

bgc, ink, gold, coral, aqua, mint, lilac, rose, dimc, panelc, linec, gridc, redc :: RGB
bgc = (8, 44, 54)                             -- 背景（深い青緑）
ink = (226, 246, 244)                         -- 文字（うすい水色がかった白）
gold = (255, 204, 80)
coral = (255, 120, 100)
aqua = (110, 220, 226)
mint = (140, 232, 172)
lilac = (190, 172, 250)
rose = (250, 150, 190)
dimc = (130, 178, 184)
panelc = (12, 62, 74)
linec = (44, 104, 116)
gridc = (20, 70, 82)
redc = (255, 90, 90)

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

-- いちばん小さい値の番号（同点なら小さい番号。p5.js 版の argMin）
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

rndRange :: Double -> Double -> R Double      -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd

rndInt :: Int -> R Int                        -- 0〜n−1 の整数
rndInt n = fmap (\u -> floorI (u * i2d n)) rnd

-- 標準正規分布（ボックス-ミュラー、u = 1 − rnd() なので log(0) にならない）
randn :: R Double
randn = do
  u0 <- rnd
  v <- rnd
  let u = 1 - u0
  pure (sqrt (-2 * log u) * cos (2 * pi * v))

-- 0〜n−1 から b 個（重なりあり）
randBatch :: Int -> Int -> R [Int]
randBatch n b = replicateR b (rndInt n)

-- n 回くり返して結果を順に集める（1 回ずつ状態を進める）
replicateR :: Int -> R a -> R [a]
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

-- 乱数を使う左たたみ込み（JavaScript の for で状態を書きかえていく計算）
foldlR :: (b -> a -> R b) -> b -> [a] -> R b
foldlR f = go
  where go !acc [] = pure acc
        go !acc (x : xs) = f acc x >>= \a -> go a xs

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

-- 1 つの層：o_i = Σ_j W(i·入力 + j) h_j + b_i（最後の層以外は tanh）。0 の入力は飛ばす（画像は 0 が多い）
layerFwd :: Bool -> Layer -> U.Vector Double -> U.Vector Double
layerFwd lastL l h = U.create $ do
  let nin = min (lIn l) (U.length h)
      nout = lOut l
      w = lW l
  o <- UM.replicate nout 0
  let goJ !j = when (j < nin) $ do
        let hj = U.unsafeIndex h j
        when (hj /= 0) (goI j hj 0)
        goJ (j + 1)
      goI !j !hj !i = when (i < nout) $ do
        v <- UM.unsafeRead o i
        UM.unsafeWrite o i (v + U.unsafeIndex w (i * lIn l + j) * hj)
        goI j hj (i + 1)
      fin !i = when (i < nout) $ do
        v <- UM.unsafeRead o i
        let s = v + U.unsafeIndex (lB l) i
        UM.unsafeWrite o i (if lastL then s else tanh s)
        fin (i + 1)
  goJ 0
  fin 0
  pure o

mlpOut :: Net -> U.Vector Double -> U.Vector Double
mlpOut net x = lastOr U.empty (mlpForward net x)

-- 勾配をためる箱（p5.js 版の gW, gb）
type MG s = [(UM.MVector s Double, UM.MVector s Double)]

newMG :: Net -> ST s (MG s)
newMG net = mapM (\l -> (,) <$> UM.replicate (lIn l * lOut l) 0 <*> UM.replicate (lOut l) 0) (nL net)

-- ★ 逆伝播：dy = ∂損失/∂答え。勾配を箱 mg に足し込み、∂損失/∂入力 を返す（mg が Nothing なら足し込まない = noParam）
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
            when (gi /= 0) $ do
              case box of
                Just (gw, gb) -> do
                  v0 <- UM.unsafeRead gb i
                  UM.unsafeWrite gb i (v0 + gi)
                  let goW !j = when (j < nin) $ do
                        let hj = U.unsafeIndex inp j
                        when (hj /= 0) $ do
                          v <- UM.unsafeRead gw (r + j)
                          UM.unsafeWrite gw (r + j) (v + gi * hj)
                        goW (j + 1)
                  goW 0
                Nothing -> pure ()
              let goG !j = when (j < nin) $ do
                    v <- UM.unsafeRead gin j
                    UM.unsafeWrite gin j (v + U.unsafeIndex w (r + j) * gi)
                    goG (j + 1)
              goG 0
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

-- 箱をいくつか用意して body を走らせ、(body の結果, ネットごとの勾配) を返す（p5.js 版の mlpZero → mlpBackward … → gW, gb）
withGrads :: [Net] -> (forall s. [MG s] -> ST s a) -> (a, [Grads])
withGrads nets body = runST $ do
  mgs <- mapM newMG nets
  a <- body mgs
  gs <- mapM (mapM (\(a1, b1) -> (,) <$> U.freeze a1 <*> U.freeze b1)) mgs
  pure (a, gs)

-- 1 つのネットで、例ごとに (入力, ∂損失/∂答え を作る関数) を逆伝播して勾配を集める
gradsOf :: Net -> [(U.Vector Double, U.Vector Double -> U.Vector Double)] -> Grads
gradsOf net samples = headOr [] (snd (withGrads [net] (\mgs -> forM_ samples (\(x, dyOf) -> do
  let acts = mlpForward net x
  _ <- mlpBackward net (Just (headOr [] mgs)) acts (dyOf (lastOr U.empty acts))
  pure ()))))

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

-- 数 1 つ（ネット n の層 k の W か b の i 番目）を v にしたネットたち
setParam :: [Net] -> Int -> Int -> Bool -> Int -> Double -> [Net]
setParam nets n k isB i v = modifyAt n (\net -> net { nL = modifyAt k (\l -> if isB then l { lB = lB l U.// [(i, v)] } else l { lW = lW l U.// [(i, v)] }) (nL net) }) nets

-- ★ 勾配チェック：手で書いた勾配と、数を ±h ずらした中心差分 (L(θ+h) − L(θ−h)) / 2h の相対誤差の最大
--   W と b のそれぞれから、長さ ÷ every ごとに 1 つずつ（p5.js 版と同じ番号）
gradAgreeN :: Int -> [Net] -> [Grads] -> ([Net] -> Double) -> Double
gradAgreeN every nets gss lossFn = foldl' one 0 cases
  where
    hh = 1e-5
    cases = [ (n, k, isB, i, p, g)
            | (n, net, gs) <- zip3 [0 ..] nets gss
            , (k, l, (gw, gb)) <- zip3 [0 ..] (nL net) gs
            , (isB, p, g) <- [(False, lW l, gw), (True, lB l, gb)]
            , i <- [0, max 1 (U.length p `div` every) .. U.length p - 1] ]
    one worst (n, k, isB, i, p, g) =
      let keep = p U.! i
          lp = lossFn (setParam nets n k isB i (keep + hh))
          lm = lossFn (setParam nets n k isB i (keep - hh))
          fd = (lp - lm) / (2 * hh)
          gi = outAt g i
      in maxN worst (abs (fd - gi) / maxN 1e-6 (abs fd + abs gi))

gradAgree :: [Net] -> [Grads] -> ([Net] -> Double) -> Double
gradAgree = gradAgreeN 5

-- 逆伝播の勾配 = 中心差分（相対誤差の最大）。損失は平均二乗誤差
mlpGradCheck :: Net -> DS -> DS -> Double
mlpGradCheck net xs ys =
  let n = i2d (V.length xs)
      g = gradsOf net [ (xs V.! k, \o -> U.imap (\i v -> (v - outAt (ys V.! k) i) / n) o) | k <- [0 .. V.length xs - 1] ]
  in gradAgreeN 7 [net] [g] (\ns -> mlpLoss (headOr net ns) xs ys)

-- ---- 最小二乗：連立 1 次方程式（ガウスの消去法、ピボット選択つき）と正規方程式
-- A は n × n（リストのリスト）。解けなければ Nothing
solveLin :: [[Double]] -> [Double] -> Maybe [Double]
solveLin a y = fmap fin (foldl' stepC (Just (zipWith (\r v -> r ++ [v]) a y)) [0 .. n - 1])
  where
    n = length y
    stepC Nothing _ = Nothing
    stepC (Just m) c =
      let colc r = abs (at' (at' m r []) c 0)
          p = foldl' (\pb r -> if colc r > colc pb then r else pb) c [c + 1 .. n - 1]
      in if colc p < 1e-12 then Nothing else
           let rc = at' m p []
               rp = at' m c []
               m1 = [ if r == c then rc else if r == p then rp else row | (r, row) <- zip [0 ..] m ]
               piv = at' rc c 0
               elim r row = if r == c then row else
                 let f = at' row c 0 / piv
                 in [ if k < c then v else v - f * at' rc k 0 | (k, v) <- zip [0 ..] row ]
           in Just [ elim r row | (r, row) <- zip [0 ..] m1 ]
    fin m = [ at' row n 0 / at' row i 0 | (i, row) <- zip [0 ..] m ]

-- ★ Y ≈ X W を最小にする W（X の行 = 1 つのデータ）。W !! j !! i：出力 i への入力 j の係数
lstsq :: [[Double]] -> [[Double]] -> Double -> Maybe [[Double]]
lstsq xs ys ridge =
  let d = length (headOr [] xs)
      m = length (headOr [] ys)
      a = [ [ foldl' (\s x -> s + at' x i 0 * at' x j 0) (if i == j then ridge else 0) xs | j <- [0 .. d - 1] ] | i <- [0 .. d - 1] ]
      bOf o = [ foldl' (\s (x, y) -> s + at' x i 0 * at' y o 0) 0 (zip xs ys) | i <- [0 .. d - 1] ]
      ws = mapM (\o -> solveLin a (bOf o)) [0 .. m - 1]
  in fmap (\w -> [ [ at' wo j 0 | wo <- w ] | j <- [0 .. d - 1] ]) ws

-- o_i = Σ_j W[j][i] x_j
linApply :: [[Double]] -> [Double] -> [Double]
linApply w x =
  let m = length (headOr [] w)
  in [ foldl' (\s (wj, xj) -> s + at' wj i 0 * xj) 0 (zip w x) | i <- [0 .. m - 1] ]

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

-- 水槽の背景（上が少し明るい水と、40 ピクセルの格子）
tankBg :: Env -> Picture
tankBg env =
  let w = envW env
      h = envH env
      (r0, g0, b0) = bgc
      bands = [ Color (col (r0 + 10 * (1 - t), g0 + 22 * (1 - t), b0 + 22 * (1 - t))) (rectTL 0 y w 24)
              | k <- [0 .. ceiling (h / 24) :: Int], let y = i2f k * 24, let t = y / max 1 h ]
      grid = [ Line [(x, 0), (x, h)] | k <- [0 .. floor (w / 40) :: Int], let x = i2f k * 40 ]
          ++ [ Line [(0, y), (w, y)] | k <- [0 .. floor (h / 40) :: Int], let y = i2f k * 40 ]
  in Pictures (bands ++ [Color (col gridc) (Pictures grid)])

-- 画面の文字は ASCII だけ（∞ や − などは近い ASCII に直す）
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '∞' -> "inf"; '−' -> "-"; '×' -> "x"; '≈' -> "~"; '≤' -> "<="; '≥' -> ">="; '→' -> "->"; '←' -> "<-"
          '·' -> "."; '…' -> "..."; '✓' -> "OK"; '✗' -> "x"; 'π' -> "pi"; 'α' -> "alpha"; 'β' -> "b"; 'θ' -> "theta"
          'ω' -> "omega"; 'τ' -> "tau"; 'Δ' -> "d"; '°' -> " deg"; '²' -> "^2"; '³' -> "^3"; 'μ' -> "mu"; '±' -> "+-"
          'σ' -> "s"; 'φ' -> "phi"; 'ψ' -> "psi"; 'ε' -> "eps"; 'γ' -> "gamma"; 'λ' -> "lambda"; 'η' -> "eta"
          'Σ' -> "sum "; '√' -> "sqrt"; '≠' -> "!="; '↑' -> "^"; '↓' -> "v"; '≪' -> "<<"; 'Î' -> "I^"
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

-- パネル（p5.js 版の角の丸い長方形）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Color (col panelc) (rectTL x y w h)

-- 左上の見出しと操作の説明（説明は幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (say t 30 38 22 (col ink) : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])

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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col mint else col redc)
