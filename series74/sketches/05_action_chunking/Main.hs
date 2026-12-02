-- ============================================
-- 74-05 行動チャンク ─ 1 歩ずつ行動を決めるのではなく、先の H = 16 歩ぶんの行動をまとめて予測する方策（ACT の考え方のおもちゃ版）。
-- 手先（白い点）がゴール（黄）へ動く。お手本 = なめらかな PD 制御。方策が見るゴールの位置にはカメラのノイズが乗る。
-- k 歩ごとに予測して k 歩そのまま実行：k = 1 はノイズでガタガタ、k が大きいとなめらかだがゴールが動いても気づくのが遅い。
-- 時間アンサンブル：毎歩予測し、「いまの歩」について重なった予測を指数の重みで平均する（ノイズが平均されてなめらか）。
-- 重みを古い予測ほど重くすると（ACT と同じ向き）さらに落ち着くが反応は遅く、新しい予測ほど重くすると反応が速い。
-- 操作：← → チャンクの長さ k / E 時間アンサンブル / M 重みの向き / ↑↓ カメラのノイズ / クリック ゴールを動かす / スペース 自動でゴールが動く
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortBy)
import qualified Data.Sequence as Seq
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

hz :: Int
hz = 16                                       -- ★ 予測する歩数 H

dt, kp, kDamp, vMax :: Double
dt = 0.05                                     -- ★ 時間のきざみ
kp = 6                                        -- ★ お手本の PD のゲイン
kDamp = 4.6
vMax = 1.6                                    -- ★ 最高速度

ensMs :: [Double]
ensMs = [0.1, -0.3]                           -- ★ 時間アンサンブルの重み exp(−m i) の m（i = 0 がいちばん古い予測）。+ なら古いほど重い、− なら新しいほど重い

ks :: [Int]
ks = [1, 2, 4, 8, 16]

nData, trainSteps, stepsPerFrame :: Int
nData = 3000
trainSteps = 2500
stepsPerFrame = 20

type P = (Double, Double)

-- 手先の状態：位置、速度、ゴール、いまのチャンク（予測）と何歩め、重なった予測（予測した時刻, 予測）、時刻
data St = St { stP, stV, stG :: !P, stPlan :: U.Vector Double, stPlanT :: !Int, stPreds :: [(Int, U.Vector Double)], stT :: !Int }

-- くらべる表の 1 行
data Row = Row { rwK :: !Int, rwEns :: !Bool, rwE :: !Int, rwJerk, rwDelay :: !Double }

data World = World
  { wNet      :: !Net
  , wOpt      :: !Adam
  , wTX, wTY  :: DS
  , wSteps    :: !Int
  , wLoss     :: [Double]
  , wLossAcc  :: !Double
  , wKIdx     :: !Int
  , wUseEns   :: !Bool
  , wEnsIdx   :: !Int
  , wObsSd    :: !Double
  , wAuto     :: !Bool
  , wHand     :: !St
  , wLastJump :: !Int
  , wTrail    :: Seq.Seq P
  , wSpeed    :: Seq.Seq Double
  , wJerkAcc  :: !Double
  , wJerkN    :: !Int
  , wDelays   :: [Int]
  , wWaiting  :: !Bool
  , wTable    :: Maybe [Row]
  , wRng      :: !Rng
  , wTest     :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "74-05 Action chunking" world1)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world1 { wTest = selfTest }
  , skStep  = \_ _ w -> pure (step w)
  , skDraw  = draw
  , skEvent = event }

hand0 :: St
hand0 = St (-0.6, 0) (0, 0) (0.6, 0.3) U.empty 0 [] 0

world1 :: World
world1 =
  let ((xs, ys, net), g) = runWith (rngOf 7450) $ do
        (a, b) <- makeData nData 0.25
        n <- makeNet [4, 32, 32, 2 * hz]
        pure (a, b, n)
  in resetHand (World net (makeAdam net) xs ys 0 [] 0 2 False 0 0.25 True hand0 0 Seq.empty Seq.empty 0 0 [] False Nothing g [])

-- ★ お手本：PD 制御で速度を少しずつ変える（なめらか）。次の速度 = 行動
expertNext :: P -> P -> P -> P
expertNext (p0, p1) (v0, v1) (g0, g1) =
  let ax = kp * (g0 - p0) - kDamp * v0
      ay = kp * (g1 - p1) - kDamp * v1
      n0 = v0 + dt * ax
      n1 = v1 + dt * ay
      s = hypot n0 n1
  in if s > vMax then ((n0 * vMax) / s, (n1 * vMax) / s) else (n0, n1)

-- お手本の先 H 歩の行動（正解のチャンク）
expertChunk :: P -> P -> P -> U.Vector Double
expertChunk p v g = U.fromList (go hz p v)
  where
    go 0 _ _ = []
    go h (q0, q1) vv = let nv@(a, b) = expertNext (q0, q1) vv g in a : b : go (h - 1 :: Int) (q0 + dt * a, q1 + dt * b) nv

-- ★ 観測：ノイズの乗ったゴールまでの差と、いまの速度
obsVec :: P -> P -> P -> Double -> R (U.Vector Double)
obsVec (p0, p1) (v0, v1) (g0, g1) sd = do
  z0 <- randn
  z1 <- randn
  pure (U.fromList [g0 - p0 + sd * z0, g1 - p1 + sd * z1, v0 / vMax, v1 / vMax])

makeData :: Int -> Double -> R (DS, DS)
makeData n sd = foldlR one (Seq.empty, Seq.empty) [1 .. n]
  where
    one (xs, ys) _ = do
      a <- rnd; b <- rnd; c <- rnd; d <- rnd
      e <- randn; f <- randn
      let p = (a * 2 - 1, b * 2 - 1)
          g = (c * 2 - 1, d * 2 - 1)
          v = (e * 0.5, f * 0.5)
      o <- obsVec p v g sd
      pure (xs Seq.|> o, ys Seq.|> expertChunk p v g)

-- ★ 時間アンサンブルの重み：重なった n 個の予測（古い順）に w_i = exp(−m i) をつけて合計 1 に
ensWeights :: Int -> Double -> [Double]
ensWeights n m = let ws = [ exp (negate m * i2d i) | i <- [0 .. n - 1] ]
                     s = sumOf ws
                 in map (/ s) ws

-- 1 歩ぶんの行動を決める。k = チャンクの長さ、ens = 時間アンサンブル（重み m）、predFn = 予測する関数
chooseAction :: St -> Int -> Bool -> Double -> (P -> P -> P -> R (U.Vector Double)) -> R (P, St)
chooseAction st k ens m predFn
  | ens = do
      pr <- predFn (stP st) (stV st) (stG st)
      let preds = dropWhile (\(t0, _) -> t0 <= stT st - hz) (stPreds st ++ [(stT st, pr)])
          ws = ensWeights (length preds) m
          a = foldl' (\(a0, a1) (wi, (t0, v)) -> let h = stT st - t0 in (a0 + wi * outAt v (2 * h), a1 + wi * outAt v (2 * h + 1))) (0, 0) (zip ws preds)
      pure (a, st { stPreds = preds })
  | otherwise = do
      (plan, pt) <- if stPlanT st >= k || U.null (stPlan st) then do { p <- predFn (stP st) (stV st) (stG st); pure (p, 0) } else pure (stPlan st, stPlanT st)
      pure ((outAt plan (2 * pt), outAt plan (2 * pt + 1)), st { stPlan = plan, stPlanT = pt + 1 })

applyAction :: St -> P -> St
applyAction st (a0, a1) =
  let v@(v0, v1) = (clampv a0 (-vMax) vMax, clampv a1 (-vMax) vMax)
      (p0, p1) = stP st
  in st { stV = v, stP = (clampv (p0 + dt * v0) (-1.2) 1.2, clampv (p1 + dt * v1) (-1.2) 1.2), stT = stT st + 1 }

predictWith :: Net -> Double -> P -> P -> P -> R (U.Vector Double)
predictWith net sd p v g = fmap (netOut net) (obsVec p v g sd)

resetHand :: World -> World
resetHand w = w { wHand = hand0, wSpeed = Seq.empty, wJerkAcc = 0, wJerkN = 0, wDelays = [], wLastJump = 0 }

jumpGoal :: World -> P -> World
jumpGoal w g = w { wHand = (wHand w) { stG = g }, wLastJump = stT (wHand w), wWaiting = True }

-- 向かう速さ：行動のうちゴールの向きの成分
towardGoal :: St -> P -> Double
towardGoal st (a0, a1) =
  let gx = fst (stG st) - fst (stP st)
      gy = snd (stG st) - snd (stP st)
      gl = orOne (hypot gx gy)
  in (a0 * gx + a1 * gy) / gl

orOne :: Double -> Double
orOne v = if v == 0 || isNaN v then 1 else v

-- 測る：決まった 4 回のゴールの移動で「ガタつき」と「反応の遅れ」
measure :: Net -> Double -> Int -> Bool -> Double -> R (Double, Double)
measure net sd k ens m = do
  seedRng 7459
  let goals = [(0.6, 0.4), (-0.5, -0.4), (0.4, -0.6), (-0.6, 0.5)]
      go t st prev jerk dl t0 waiting
        | t >= 4 * 60 = pure (jerk / 240, if null dl then 60 else meanOf (map i2d dl))
        | otherwise = do
            let (st1, t0', w1) = if t `mod` 60 == 0 then (st { stG = at' goals (t `div` 60) (0, 0) }, t, True) else (st, t0, waiting)
            (a, st2) <- chooseAction st1 k ens m (predictWith net sd)
            let (dl', w2) = if w1 && towardGoal st2 a > 0.5 then (dl ++ [t - t0'], False) else (dl, w1)
                jerk' = if t > 0 then jerk + (fst a - fst prev) * (fst a - fst prev) + (snd a - snd prev) * (snd a - snd prev) else jerk
            go (t + 1) (applyAction st2 a) a jerk' dl' t0' w2
  go (0 :: Int) (St (0, 0) (0, 0) (0.6, 0.4) U.empty 0 [] 0) (0, 0) 0 [] 0 False

step :: World -> World
step w0 = let (w', g) = runWith (wRng w0) (act w0) in w' { wRng = g }
  where
    act w = do
      w1 <- if wSteps w < trainSteps
              then do
                seedRng (7451 + wSteps w)
                foldlR trainOne w [1 .. stepsPerFrame]
              else case wTable w of
                Just _ -> pure w
                Nothing -> do
                  rows1 <- mapM (\k -> do { (j, d) <- measure (wNet w) (wObsSd w) k False (ensMs !! wEnsIdx w); pure (Row k False 0 j d) }) ks
                  rows2 <- mapM (\e -> do { (j, d) <- measure (wNet w) (wObsSd w) 1 True (at' ensMs e 0); pure (Row 1 True e j d) }) [0, 1]
                  pure (resetHand w { wTable = Just (rows1 ++ rows2) })
      -- ---- 手先を動かす（1 フレーム 1 歩）
      w2 <- if wAuto w1 && stT (wHand w1) - wLastJump w1 > 75
              then do { a <- rnd; b <- rnd; pure (jumpGoal w1 (a * 1.6 - 0.8, b * 1.6 - 0.8)) }
              else pure w1
      let k = at' ks (wKIdx w2) 1
      (a, hd) <- chooseAction (wHand w2) k (wUseEns w2) (at' ensMs (wEnsIdx w2) 0) (predictWith (wNet w2) (wObsSd w2))
      let (dls, waiting) = if wWaiting w2 && towardGoal hd a > 0.5
                             then (let d = wDelays w2 ++ [stT hd - wLastJump w2] in if length d > 8 then drop 1 d else d, False)
                             else (wDelays w2, wWaiting w2)
          (v0, v1) = stV hd
          jerk = wJerkAcc w2 + (fst a - v0) * (fst a - v0) + (snd a - v1) * (snd a - v1)
          hd' = applyAction hd a
          sp = wSpeed w2 Seq.|> uncurry hypot (stV hd')
          tr = wTrail w2 Seq.|> stP hd'
      pure w2 { wHand = hd', wDelays = dls, wWaiting = waiting, wJerkAcc = jerk, wJerkN = wJerkN w2 + 1
              , wSpeed = if Seq.length sp > 240 then Seq.drop 1 sp else sp, wTrail = if Seq.length tr > 200 then Seq.drop 1 tr else tr }
    trainOne w _ = do
      (l, n, o) <- fitStep (wNet w) (wOpt w) (wTX w) (wTY w) 32 0.002 Nothing
      let s = wSteps w + 1
          acc = wLossAcc w + l
      pure (if s `mod` 25 == 0 then w { wNet = n, wOpt = o, wSteps = s, wLoss = wLoss w ++ [acc / 25], wLossAcc = 0 }
            else w { wNet = n, wOpt = o, wSteps = s, wLossAcc = acc })

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env ("Action chunking: predict the next " ++ show hz ++ " steps at once")
      ("Left/Right chunk length k = " ++ show k ++ "   E temporal ensemble " ++ onOff (wUseEns w) ++ "   M weights: " ++ (if wEnsIdx w == 0 then "older predictions heavier" else "newer predictions heavier")
       ++ "   Up/Down camera noise " ++ fmtN (wObsSd w) 2 ++ "   click move the goal   Space auto " ++ onOff (wAuto w))
  -- ---- 場
  , panelBox 30 100 s s
  , Color (colA 110 ink) (polyline 1.5 [ sp q | q <- foldr (:) [] (wTrail w) ])
  , Color (col chalk) (circleAt (sx (fst (stG hd))) (sy (snd (stG hd))) 22)
  , Color (colA 140 pink) (Pictures [ circleAt (sx x) (sy y) 5 | (x, y) <- chunkPts ])
  , Color (col ink) (circleAt (sx (fst (stP hd))) (sy (snd (stP hd))) 16)
  , note ("White = hand   yellow = goal   pink dots = predicted next " ++ show hz ++ " steps") 30 (100 + s + 26) ink 14
  , if wSteps w < trainSteps then note ("training... " ++ show (wSteps w) ++ " / " ++ show trainSteps ++ " (until then the half-trained policy moves)") 30 (100 + s + 50) chalk 14 else Blank
  -- ---- 速さのグラフ
  , plotAxes g "last 240 steps" "hand speed (jagged = direction keeps changing)" [0, 120, 240] [0, 0.8, 1.6]
  , drawCurve g (foldr (:) [] (wSpeed w)) pink 2 0
  , note ("Now: jerk " ++ fmtN (if wJerkN w > 0 then wJerkAcc w / i2d (wJerkN w) else 0) 3 ++ "   reaction delay " ++ (if null (wDelays w) then "-" else fmtN (meanOf (map i2d (wDelays w))) 1 ++ " steps")) (gx g) (gy g + gh g + 50) ink 14
  -- ---- くらべる表
  , note "Measured with 4 fixed goal moves (after training)" (gx g) ty ink 14
  , note "method" (gx g) (ty + 26) dimc 14, note "jerk (d action^2)" (gx g + c1) (ty + 26) dimc 14, note "delay" (gx g + c2) (ty + 26) dimc 14
  , case wTable w of
      Just rows -> Pictures [ let cur = (wUseEns w && rwEns r && rwE r == wEnsIdx w) || (not (wUseEns w) && not (rwEns r) && rwK r == k)
                                  c = if cur then chalk else ink
                                  y = ty + 50 + i2f i * 22
                              in Pictures [ note (if rwEns r then (if rwE r == 0 then "ensemble (older heavier)" else "ensemble (newer heavier)") else "k = " ++ show (rwK r) ++ " steps") (gx g) y c 14
                                          , note (fmtN (rwJerk r) 4) (gx g + c1) y c 14, note (fmtN (rwDelay r) 1 ++ " steps") (gx g + c2) y c 14 ]
                            | (i, r) <- zip [0 :: Int ..] rows ]
      Nothing -> note "computed after training" (gx g) (ty + 50) dimc 14
  , plotAxes lg "training (x 25)" "loss log10" [0, 50, 100] [-3, -2, -1, 0]
  , drawCurve lg (map log10s (wLoss w)) sky 2 0
  , drawSelfTest env (wTest w) ]
  where
    onOff b = if b then "ON" else "OFF"
    hd = wHand w
    k = at' ks (wKIdx w) 1
    s = min (envH env - 150) (envW env * 0.45)
    ox = 30 + s / 2
    oy = 100 + s / 2
    sc = s / 2.6
    sx v = ox + f2 v * sc
    sy v = oy - f2 v * sc
    sp (x, y) = (sx x, sy y)
    pr = if wUseEns w then (case stPreds hd of { [] -> U.empty; ps -> snd (last ps) }) else stPlan hd
    chunkPts = if U.null pr then [] else drop 1 (scanl (\(x, y) h -> (x + dt * outAt pr (2 * h), y + dt * outAt pr (2 * h + 1))) (stP hd) [0 .. hz - 1])
    px0 = 30 + s + 50
    pw = envW env - px0 - 40
    g = G (px0 + 20) 130 (pw - 20) (min 150 (envH env * 0.2)) 0 240 0 vMax
    ty = gy g + gh g + 90
    c1 = 300
    c2 = 440
    ly = ty + 50 + 7 * 22 + 20
    lg = G (gx g) ly (gw g) (max 60 (envH env - ly - 70)) 0 (i2d trainSteps / 25) (-3) 0

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (MouseButton LeftButton) Down _ pos ->
    let (mx, my) = toP5 env pos
        s = min (envH env - 150) (envW env * 0.45)
        sc = s / 2.6
    in pure (if mx > 30 && mx < 30 + s && my > 100 && my < 100 + s
               then jumpGoal w (clampv (realToFrac ((mx - 30 - s / 2) / sc)) (-1) 1, clampv (realToFrac (negate (my - 100 - s / 2) / sc)) (-1) 1)
               else w)
  EventKey (SpecialKey KeyLeft) Down _ _ | wKIdx w > 0 -> pure (clearStats w { wKIdx = wKIdx w - 1, wHand = (wHand w) { stPlan = U.empty } })
  EventKey (SpecialKey KeyRight) Down _ _ | wKIdx w < length ks - 1 -> pure (clearStats w { wKIdx = wKIdx w + 1, wHand = (wHand w) { stPlan = U.empty } })
  EventKey (SpecialKey KeyUp) Down _ _ -> pure (retable w { wObsSd = min 0.4 (i2d (jsRound ((wObsSd w + 0.04) * 100)) / 100) })
  EventKey (SpecialKey KeyDown) Down _ _ -> pure (retable w { wObsSd = max 0 (i2d (jsRound ((wObsSd w - 0.04) * 100)) / 100) })
  EventKey (SpecialKey KeySpace) Down _ _ -> pure w { wAuto = not (wAuto w) }
  EventKey (Char c) Down _ _
    | c == 'm' || c == 'M' -> pure (clearStats w { wEnsIdx = 1 - wEnsIdx w, wHand = (wHand w) { stPreds = [] } })
    | c == 'e' || c == 'E' -> pure (clearStats w { wUseEns = not (wUseEns w), wHand = (wHand w) { stPreds = [], stPlan = U.empty } })
  _ -> pure w
  where
    clearStats x = x { wJerkAcc = 0, wJerkN = 0, wDelays = [] }
    retable x = if wSteps x >= trainSteps then x { wTable = Nothing } else x

-- ---------- やってみよう ----------
-- 1. k = 1 → 16 と変えて、速さのグラフのガタガタと、ゴールが動いてから向きを変えるまでの歩数を見よう
-- 2. E で時間アンサンブル。ガタつきはどれだけ小さくなる？ M で重みの向きを変えると、反応の遅れは？ ensMs を 0（ただの平均）にすると？
-- 3. ノイズを 0 にすると、k = 1 でもなめらか？ チャンクが役に立つのはどんなとき？
-- 4. 人のお手本は「ためらい」や「止まる」があって 1 歩ずつではまねにくい。チャンクはそれをどう助ける？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest = withSeed 7405 $ do
  let okW = and [ near (sumOf (ensWeights n m)) 1 1e-12 | n <- [1 .. hz], m <- [0, 0.1, 1] ]
      e4 = ensWeights 4 0.1
      p = (-0.5, 0.2)
      v = (0, 0)
      g = (0.5, -0.3)
      c = expertChunk p v g
      n1 = expertNext p v g
      (ppE, _) = foldl' (\(pp, vv) _ -> let nv = expertNext pp vv g in ((fst pp + dt * fst nv, snd pp + dt * snd nv), nv)) (p, v) [1 .. 50 :: Int]
      dEnd = hypot (fst ppE - fst g) (snd ppE - snd g)
      fn q w' h = pure (expertChunk q w' h)
      st0 = St (0, 0) (0, 0) (0.4, 0.4) U.empty 0 [] 0
      walk ens (sa, sb, ok) _ =
        let (a, sa') = withSeed 1 (chooseAction sa 1 ens (at' ensMs 0 0) fn)
            sa2 = applyAction sa' a
            b = expertChunk (stP sb) (stV sb) (stG sb)
            sb2 = applyAction sb (outAt b 0, outAt b 1)
            ok' = if ens then ok && abs (fst (stP sa2) - fst (stP sb2)) <= 1e-9 else ok && stP sa2 == stP sb2
        in (sa2, sb2, ok')
      (_, _, same) = foldl' (walk False) (st0, st0, True) [1 .. 30 :: Int]
      (_, _, same2) = foldl' (walk True) (st0, st0, True) [1 .. 30 :: Int]
  (xs, ys) <- makeData 64 0.1
  nt <- makeNet [4, 8, 2 * hz]
  let idx = [0, 9, 18, 27]
      (_, gr) = mseLossGrad nt xs ys idx Nothing
  err <- gradCheck nt (\n -> mseLoss n xs ys idx Nothing) gr 6
  let l0 = datasetLoss nt xs ys Nothing
  (nt2, _) <- foldlR (\(a, b) _ -> do { (_, a', b') <- fitStep a b xs ys 16 0.003 Nothing; pure (a', b') }) (nt, makeAdam nt) [1 .. 200 :: Int]
  let l1 = datasetLoss nt2 xs ys Nothing
  pure
    [ ("時間アンサンブルの重みの合計 = 1（重なり 1〜" ++ show hz ++ " 個、m = 0, 0.1, 1）", okW)
    , ("重み exp(−m i)：m > 0 なら古い予測ほど重い、m = 0 ならただの平均", at' e4 0 0 > at' e4 3 0 && near (at' (ensWeights 4 0) 2 0) 0.25 1e-12)
    , ("正解のチャンクの 1 歩め = お手本の次の行動、長さ = 2 × " ++ show hz, U.length c == 2 * hz && outAt c 0 == fst n1 && outAt c 1 == snd n1)
    , ("お手本（PD 制御）は 50 歩でゴールに着く（残り " ++ fmtN dEnd 3 ++ "）", dEnd < 0.05)
    , ("k = 1 のチャンク実行 = 毎歩予測して 1 歩めだけ使う（30 歩ぴったり同じ）", same)
    , ("予測がいつも正確（お手本そのもの）なら、時間アンサンブルしても同じ動き", same2)
    , ("チャンクを出すネットの勾配 = 差分の勾配（相対誤差 " ++ toExpN 1 err ++ "）", err < 1e-4)
    , ("損失が下がる（" ++ toExpN 1 l0 ++ " → " ++ toExpN 1 l1 ++ "）", l1 < l0) ]

-- ==================================================
-- ここから下は「模倣学習の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（黒板とチョーク：黄 = お手本（専門家）、桃 = まねした方策（学習したロボット））
type RGB = (Float, Float, Float)

bgc, ink, chalk, pink, sky, leaf, orng, lilac, dimc, panelc, linec, redc :: RGB
bgc = (24, 36, 31)                            -- 背景（深い緑の黒板）
ink = (238, 238, 228)                         -- 文字（チョークの白）
chalk = (246, 220, 110)                       -- 黄 = お手本（専門家）
pink = (242, 140, 168)                        -- 桃 = まねした方策
sky = (128, 196, 232)
leaf = (150, 214, 134)
orng = (240, 168, 96)
lilac = (184, 164, 236)
dimc = (150, 166, 158)
panelc = (34, 50, 44)
linec = (72, 94, 84)
redc = (255, 90, 90)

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

-- ---- 小さなニューラルネット（全結合、隠れ層は tanh、出力はそのまま）。誤差逆伝播は手書き、最適化は Adam
-- Net { nSizes = [入力, 隠れ, …, 出力], nL = 層のリスト }。層の重み lW の o * 入力 + i 番目 = 入力 i → 出力 o
data Layer = Layer { lW :: !(U.Vector Double), lB :: !(U.Vector Double), lIn :: !Int, lOut :: !Int }

data Net = Net { nSizes :: [Int], nL :: [Layer] }

type Grads = [(U.Vector Double, U.Vector Double)]   -- 層ごとの (∂損失/∂W, ∂損失/∂b)

type DS = Seq.Seq (U.Vector Double)                  -- データ（観測や行動の列）

data Adam = Adam { adT :: !Int, adM :: Grads, adV :: Grads }

-- 重みは種つきの乱数で（√(1/入力の数) 倍の正規分布）、バイアスは 0
makeNet :: [Int] -> R Net
makeNet sizes = do
  ls <- mapM (\(nin, nout) -> do
                let sc = sqrt (1 / i2d nin)
                ws <- replicateR (nin * nout) randn
                pure (Layer (U.fromList (map (* sc) ws)) (U.replicate nout 0) nin nout)) (zip sizes (drop 1 sizes))
  pure (forceNet (Net sizes ls))

-- 各層の出力を全部返す（hs !! 0 = 入力、最後 = 出力。逆伝播で使う）
netForward :: Net -> U.Vector Double -> [U.Vector Double]
netForward net x = go x (nL net)
  where
    go h [] = [h]
    go h (l : rest) = let o = layerOut (null rest) l h in o `seq` (h : go o rest)

-- 1 つの層：out_o = b_o + Σ_i W(o·入力 + i) h_i（最後の層以外は tanh）
layerOut :: Bool -> Layer -> U.Vector Double -> U.Vector Double
layerOut lastL (Layer w b nin nout) h = U.generate nout (\o -> let s = dotRow w h (o * nin) nin (U.unsafeIndex b o) in if lastL then s else tanh s)

-- Σ_i w(r + i) h_i を acc に左から順に足す（4 つずつまとめて回すと速い。足す順番は同じ）
dotRow :: U.Vector Double -> U.Vector Double -> Int -> Int -> Double -> Double
dotRow w h !r !nin0 = go 0
  where
    nin = min nin0 (U.length h)
    ix = U.unsafeIndex
    go !i !acc
      | i + 4 <= nin = go (i + 4) (acc + ix w (r + i) * ix h i + ix w (r + i + 1) * ix h (i + 1) + ix w (r + i + 2) * ix h (i + 2) + ix w (r + i + 3) * ix h (i + 3))
      | i < nin = go (i + 1) (acc + ix w (r + i) * ix h i)
      | otherwise = acc

netOut :: Net -> U.Vector Double -> U.Vector Double
netOut net x = lastOr U.empty (netForward net x)

-- 出力の k 番目（なければ 0）
outAt :: U.Vector Double -> Int -> Double
outAt v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

zeroGrads :: Net -> Grads
zeroGrads net = [ (U.replicate (U.length (lW l)) 0, U.replicate (lOut l) 0) | l <- nL net ]

-- ★ 逆伝播：例ごとの (各層の出力 hs, ∂損失/∂出力) を受け取り、層を逆にたどって ∂損失/∂W, ∂損失/∂b を足していく
--   （JavaScript 版と同じ順番で足す。tanh の微分 = 1 − tanh²）
accumGrads :: Net -> [([U.Vector Double], U.Vector Double)] -> Grads
accumGrads net samples = runST $ do
  gws <- mapM (\l -> UM.replicate (U.length (lW l)) 0) (nL net)
  gbs <- mapM (\l -> UM.replicate (lOut l) 0) (nL net)
  let layers = reverse (zip3 [0 :: Int ..] (nL net) (zip gws gbs))
  forM_ samples $ \(hs, gOut) -> do
    let back g (k, l, (gw, gb)) = do
          let h = at' hs k U.empty
          addOuter gw gb g h (lIn l) (lOut l)
          pure (U.generate (lIn l) (\i -> let s = colDot (lW l) g i (lIn l) (lOut l)
                                              hi = outAt h i
                                          in if k > 0 then s * (1 - hi * hi) else s))
        loop _ [] = pure ()
        loop g (ly : rest) = do { g' <- back g ly; g' `seq` loop g' rest }
    loop gOut layers
  gw' <- mapM U.freeze gws
  gb' <- mapM U.freeze gbs
  pure (zip gw' gb')

-- gb_o += g_o、gW(o·入力 + i) += g_o h_i
addOuter :: UM.MVector s Double -> UM.MVector s Double -> U.Vector Double -> U.Vector Double -> Int -> Int -> ST s ()
addOuter gw gb d h !nin !nout = goO 0
  where
    ix = U.unsafeIndex
    goO !o = if o >= nout then pure () else do
      let go = ix d o
          r = o * nin
          add k = do { v <- UM.unsafeRead gw (r + k); UM.unsafeWrite gw (r + k) (v + go * ix h k) }
          goI !i
            | i + 4 <= nin = do { add i; add (i + 1); add (i + 2); add (i + 3); goI (i + 4) }
            | i < nin = add i >> goI (i + 1)
            | otherwise = pure ()
      UM.unsafeModify gb (+ go) o
      goI 0
      goO (o + 1)

-- Σ_o g_o W(o·入力 + i)（o の順に足す）
colDot :: U.Vector Double -> U.Vector Double -> Int -> Int -> Int -> Double
colDot w d !i !nin !nout = go 0 0
  where
    ix = U.unsafeIndex
    go !o !acc
      | o + 4 <= nout = go (o + 4) (acc + ix d o * ix w (o * nin + i) + ix d (o + 1) * ix w ((o + 1) * nin + i)
                                        + ix d (o + 2) * ix w ((o + 2) * nin + i) + ix d (o + 3) * ix w ((o + 3) * nin + i))
      | o < nout = go (o + 1) (acc + ix d o * ix w (o * nin + i))
      | otherwise = acc

-- ★ 回帰の損失：0.5 × Σ(出力 − 正解)² の重みつき平均と勾配。idx = 使う例の番号、wt = 例ごとの重み（Nothing なら 1）
mseLossGrad :: Net -> DS -> DS -> [Int] -> Maybe (Seq.Seq Double) -> (Double, Grads)
mseLossGrad net xs ys idx wt =
  let wOf n = maybe 1 (`Seq.index` n) wt
      wsum = foldl' (\s n -> s + wOf n) 0 idx
      one (!loss, acc) n =
        let w = wOf n / wsum
            hs = netForward net (Seq.index xs n)
            out = lastOr U.empty hs
            es = U.zipWith (-) out (Seq.index ys n)
            loss' = U.foldl' (\s e -> s + 0.5 * w * e * e) loss es
        in (loss', (hs, U.map (\e -> w * e) es) : acc)
      (lossT, smp) = foldl' one (0, []) idx
  in if not (wsum > 0) then (0, zeroGrads net) else (lossT, accumGrads net (reverse smp))

-- 損失だけ（勾配は作らない。足す順番は mseLossGrad と同じ）
mseLoss :: Net -> DS -> DS -> [Int] -> Maybe (Seq.Seq Double) -> Double
mseLoss net xs ys idx wt =
  let wOf n = maybe 1 (`Seq.index` n) wt
      wsum = foldl' (\s n -> s + wOf n) 0 idx
      one !loss n = let w = wOf n / wsum
                    in U.foldl' (\s e -> s + 0.5 * w * e * e) loss (U.zipWith (-) (netOut net (Seq.index xs n)) (Seq.index ys n))
  in if not (wsum > 0) then 0 else foldl' one 0 idx

makeAdam :: Net -> Adam
makeAdam net = Adam 0 (zeroGrads net) (zeroGrads net)

-- Adam：勾配の平均 m と 2 乗の平均 v で 1 歩ずつ大きさをそろえる（勾配は ±1000 で切る）
adamStep :: Net -> Adam -> Grads -> Double -> (Net, Adam)
adamStep net (Adam t0 ms vs) gs lr =
  let t = t0 + 1
      b1 = 0.9
      b2 = 0.999
      c1 = 1 - b1 ** i2d t
      c2 = 1 - b2 ** i2d t
      upd p g m v =
        let gj = U.map (\x -> clampv x (-1e3) 1e3) g
            m' = U.zipWith (\mk gk -> b1 * mk + (1 - b1) * gk) m gj
            v' = U.zipWith (\vk gk -> b2 * vk + (1 - b2) * gk * gk) v gj
            p' = U.zipWith3 (\pk mk vk -> pk - (lr * (mk / c1)) / (sqrt (vk / c2) + 1e-8)) p m' v'
        in (p', m', v')
      res = [ (upd (lW l) gw mw vw, upd (lB l) gb mb vb) | (l, (gw, gb), (mw, mb), (vw, vb)) <- zip4' (nL net) gs ms vs ]
      ls' = [ l { lW = pw, lB = pb } | (l, ((pw, _, _), (pb, _, _))) <- zip (nL net) res ]
      ms' = [ (a, b) | ((_, a, _), (_, b, _)) <- res ]
      vs' = [ (a, b) | ((_, _, a), (_, _, b)) <- res ]
  in (forceNet net { nL = ls' }, forceAdam (Adam t ms' vs'))

forceNet :: Net -> Net
forceNet n = foldr (\l u -> lW l `seq` lB l `seq` u) () (nL n) `seq` n

forceAdam :: Adam -> Adam
forceAdam o = foldr (\(a, b) u -> a `seq` b `seq` u) () (adM o ++ adV o) `seq` o

-- ミニバッチの番号（0〜n−1 から bs 個、重なってもよい）
pickBatch :: Int -> Int -> R [Int]
pickBatch n bs = replicateR bs (fmap (\u -> floorI (u * i2d n)) rnd)

-- ミニバッチ 1 回ぶん学習して、(そのバッチの損失, 新しいネット, 新しい Adam)。データが空なら何もしない
fitStep :: Net -> Adam -> DS -> DS -> Int -> Double -> Maybe (Seq.Seq Double) -> R (Double, Net, Adam)
fitStep net opt xs ys bs lr wt
  | Seq.null xs = pure (0, net, opt)
  | otherwise = do
      idx <- pickBatch (Seq.length xs) bs
      let (loss, g) = mseLossGrad net xs ys idx wt
          (net', opt') = adamStep net opt g lr
      loss `seq` pure (loss, net', opt')

-- データ全部での損失
datasetLoss :: Net -> DS -> DS -> Maybe (Seq.Seq Double) -> Double
datasetLoss net xs ys wt = mseLoss net xs ys [0 .. Seq.length xs - 1] wt

-- ★ 勾配チェック：手で書いた勾配と、パラメータを ±h だけ動かした差分 (L(θ+h) − L(θ−h)) / 2h をくらべる（相対誤差の最大）
gradCheck :: Net -> (Net -> Double) -> Grads -> Int -> R Double
gradCheck net lossOnly gs count = foldlR one 0 [ (k, isB) | k <- [0 .. length (nL net) - 1], isB <- [False, True] ]
  where
    hh = 1e-5
    one worst (k, isB) = do
      let l = at' (nL net) k (Layer U.empty U.empty 0 0)
          p = if isB then lB l else lW l
          g = (if isB then snd else fst) (at' gs k (U.empty, U.empty))
          len = U.length p
      foldlR (\wst _ -> do
                u <- rnd
                let j = floorI (u * i2d len)
                    old = p U.! j
                    withV v = let p' = p U.// [(j, v)]
                              in net { nL = setAt k (if isB then l { lB = p' } else l { lW = p' }) (nL net) }
                    lp = lossOnly (withV (old + hh))
                    lm = lossOnly (withV (old - hh))
                    num = (lp - lm) / (2 * hh)
                    gj = outAt g j
                    err = abs (num - gj) / maxN 1e-6 (abs num + abs gj)
                pure (maxN wst err)) worst [1 .. min count len]

-- 観測などを 1 つの配列に
vec :: [Double] -> U.Vector Double
vec = U.fromList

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

-- 点を間引く（最後の点は残す）
thin :: Int -> [a] -> [a]
thin mx ps =
  let n = length ps
      st = max 1 ((n + mx - 1) `div` mx)
  in if st == 1 then ps else [ q | (i, q) <- zip [0 :: Int ..] ps, i `mod` st == 0 || i == n - 1 ]

-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> thickPath w pts
  _ -> Blank

-- arr !! i を x = i + xOff に。長いときは間引いて 600 点まで
drawCurve :: G -> [Double] -> RGB -> Float -> Double -> Picture
drawCurve g arr c = drawCurveC g arr (col c)

drawCurveC :: G -> [Double] -> Color -> Float -> Double -> Picture
drawCurveC g arr c sw xOff = drawCurveXs g arr c sw (\i -> i2d i + xOff)

-- arr !! i を x = xOf i に
drawCurveXs :: G -> [Double] -> Color -> Float -> (Int -> Double) -> Picture
drawCurveXs g arr c sw xOf =
  let n = length arr
      stride = max 1 ((n + 599) `div` 600)
      pts = [ (gX g (xOf i), gY g v) | (i, v) <- zip [0 ..] arr, i `mod` stride == 0, isFin v ]
  in Color c (if sw <= 1 then (case pts of { (_ : _ : _) -> Line pts; _ -> Blank }) else polyline sw pts)   -- 太さ 1 以下は細い線 1 本で

-- 凡例：items = [(色, 名前)]
legend :: Float -> Float -> [(RGB, String)] -> Picture
legend x y items = Pictures [ Pictures [ Color (col c) (rectTL x (yy - 5) 16 10), sayLM s (x + 22) yy 14 (col ink) ] | (k, (c, s)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]

log10s :: Double -> Double
log10s v = logBase 10 (max 1e-9 v)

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
          'σ' -> "s"; 'φ' -> "phi"; 'ψ' -> "psi"; 'ε' -> "eps"; 'γ' -> "gamma"; 'λ' -> "lambda"; 'ᵀ' -> "^T"; '√' -> "sqrt"; '≠' -> "!="; '⁴' -> "^4"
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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col leaf else col redc)
