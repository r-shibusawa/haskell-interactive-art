-- ============================================
-- 76-06 モデルが間違っていると ─ 世界モデルの「穴」を、計画はわざと突いてしまう
-- ロボット（金）は左から右の旗へ。間に「ぬかるみ」（ほとんど進めない帯）がある。上にすき間がある
-- 学んだモデル（場所ごとの「進める速さ」の地図。データのない所は「ふつうに進める」と思う）は、左側を動いたデータしか知らない
-- → ぬかるみを知らないので「まっすぐ行ける」と予測する（ありえない近道）。計画はそこへ吸いこまれる
-- 本物で動いた記録も学ぶ（L）と、ぬかるみで止まった経験から地図が直り、すき間を通る計画に変わる（20 歩で 2 cm も進まなければ、その回は失敗）
-- 操作：T 計画のモデル：学んだ地図 ⇔ 本物の式 / L 本物の経験も学ぶ ON ⇔ OFF / スペース モデルを最初の状態（左側だけ）に戻す / R やり直し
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

dt6, speed6, mud :: Double
dt6 = 0.05                                    -- ★ 刻み
speed6 = 1.0                                  -- ★ 速さ [m/s]
mud = 0.04                                    -- ★ ぬかるみで出せる速さの割合

nc6, h6, epMax :: Int
nc6 = 96                                      -- ★ 候補の数
h6 = 30                                       -- ★ 先読みの歩数
epMax = 160                                   -- ★ 1 回の最大歩数

start6, goal6 :: (Double, Double)
start6 = (-0.75, 0)                           -- ★ スタート
goal6 = (0.75, 0)                             -- ★ 旗

nb :: Int
nb = 16                                       -- ★ 地図のこぶの数（16 × 16）

sig6, lr6 :: Double
sig6 = 0.08                                   -- ★ こぶの幅
lr6 = 1.5                                     -- ★ 学ぶ速さ

type P = (Double, Double)

-- 計画の候補：h = (向き h1, 向き h2, 何歩 h1 で進むか, 後半の速さ v2)
data Plan = Plan { plSeq :: [P], plC :: !Double, plH :: (Double, Double, Int, Double) }

data Bot = Bot { bP :: P, bT :: !Int, bTrail :: Seq.Seq P, bPrev :: Maybe Plan }

data World = World
  { wUseTrue, wLearnReal :: !Bool
  , wWts     :: !(U.Vector Double)          -- 地図のこぶの重み
  , wDX      :: Seq.Seq P                    -- データ：場所
  , wDY      :: Seq.Seq Double               -- データ：その場所で出せた速さの割合
  , wBot     :: Bot
  , wEpN, wEpOk :: !Int
  , wResults :: [Int]                        -- 着くまでの歩数（−1 = 着かなかった）
  , wHeat    :: !(U.Vector Double)
  , wPred    :: [P]                          -- 計画が予測した道
  , wPlan    :: [P]                          -- いまの計画の行動の列
  , wRng     :: !Rng
  , wTest    :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "76-06 When the model is wrong" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \env _ w -> pure (step env w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = restart (World False True (U.replicate (nb * nb) 0) Seq.empty Seq.empty newEpisode 0 0 [] (U.replicate 576 0) [] [] (rngOf 1) [])

-- ---- 本物の世界：ぬかるみの帯（x が −0.06〜0.12、y が 0.35 より下）では速さが mud 倍
inMud :: Double -> Double -> Bool
inMud x y = x > -0.06 && x < 0.12 && y < 0.35

speedAt :: Double -> Double -> Double
speedAt x y = if inMud x y then mud else 1

trueStep :: P -> P -> P
trueStep (px, py) (ax, ay) =
  let n = hypot ax ay
      k = if n > 1 then 1 / n else 1
      f = speedAt px py
  in (clampv (px + dt6 * speed6 * f * ax * k) (-1) 1, clampv (py + dt6 * speed6 * f * ay * k) (-1) 1)

-- ---- 学んだモデル：場所 p → 「そこで出せる速さの割合」f(p) = 1 + Σ w_k φ_k(p)。φ_k = 16 × 16 個の山形のこぶ（ガウス）
-- データのない所は w = 0 のまま → f = 1（「ふつうに進める」と思いこむ）
bumpsAt :: P -> [(Int, Double)]
bumpsAt (x, y) =
  let i0 = jsRound ((x + 1) * i2d (nb - 1) / 2)
      j0 = jsRound ((y + 1) * i2d (nb - 1) / 2)
  in [ (j * nb + i, exp (negate d2 / (2 * sig6 * sig6)))
     | i <- [i0 - 2 .. i0 + 2], j <- [j0 - 2 .. j0 + 2]
     , not (i < 0 || j < 0 || i >= nb || j >= nb)
     , let cx = -1 + (2 * i2d i) / i2d (nb - 1)
     , let cy = -1 + (2 * i2d j) / i2d (nb - 1)
     , let d2 = (x - cx) * (x - cx) + (y - cy) * (y - cy) ]

fModel :: U.Vector Double -> P -> Double
fModel wts p = foldl' (\f (k, v) -> f + outAt wts k * v) 1 (bumpsAt p)

fLoss :: U.Vector Double -> [P] -> [Double] -> Double
fLoss wts xs ys = if null xs then 0 else foldl' (\s (p, y) -> let e = fModel wts p - y in s + 0.5 * (e * e)) 0 (zip xs ys) / i2d (length xs)

-- ★ 損失の w についての勾配（手で微分）
fGrad :: U.Vector Double -> (Int -> P) -> (Int -> Double) -> [Int] -> U.Vector Double
fGrad wts xOf yOf idx = U.accum (+) (U.replicate (nb * nb) 0)
  [ (k, e * v / len) | n <- idx, let e = fModel wts (xOf n) - yOf n, (k, v) <- bumpsAt (xOf n) ]
  where len = i2d (length idx)

unitA :: P -> P
unitA (ax, ay) = let n = hypot ax ay
                     k = if n > 1 then 1 / n else 1
                 in (ax * k, ay * k)

modelStep :: U.Vector Double -> P -> P -> P
modelStep wts p@(px, py) a =
  let f = fModel wts p
      (ux, uy) = unitA a
  in (clampv (px + dt6 * speed6 * f * ux) (-1) 1, clampv (py + dt6 * speed6 * f * uy) (-1) 1)

-- 進んだ量を行動の向きに投影して、速さの割合 f の答えにする
addData :: P -> P -> P -> World -> World
addData p@(px, py) a (qx, qy) w =
  let (ux, uy) = unitA a
      n2 = ux * ux + uy * uy
  in if n2 < 0.04 then w else w { wDX = wDX w Seq.|> p, wDY = wDY w Seq.|> (((qx - px) * ux + (qy - py) * uy) / (dt6 * speed6 * n2)) }

-- 最初のデータ：左側（x < −0.25）でばらばらに動いた記録だけ
leftData :: Int -> World -> R World
leftData n w0 = foldlR (\w _ -> do
    x <- rndRange (-1) (-0.25)
    y <- rndRange (-1) 1
    h <- rndRange 0 (2 * pi)
    let a = (cos h, sin h)
    pure (addData (x, y) a (trueStep (x, y) a) w)) w0 { wDX = Seq.empty, wDY = Seq.empty } [1 .. n]

-- 勾配降下（少しずつ 0 に戻す力つき）
trainOnce :: World -> R World
trainOnce w = do
  idx <- randBatch (Seq.length (wDX w)) 32
  let g = fGrad (wWts w) (Seq.index (wDX w)) (Seq.index (wDY w)) idx
      wts = U.zipWith (\v gk -> 0.999 * v - lr6 * gk) (wWts w) g
  pure (wts `seq` w { wWts = wts })

-- ---- 計画：候補 = 「向き h1 で k 歩、そのあと向き h2 を速さ v2 で」。モデルの中で走らせ、旗との距離の合計が小さいものをえらぶ
candSeq :: (Double, Double, Int, Double) -> [P]
candSeq (a1, a2, k, v) = [ if t < k then (cos a1, sin a1) else (v * cos a2, v * sin a2) | t <- [0 .. h6 - 1] ]

distG :: P -> Double
distG (x, y) = hypot (x - fst goal6) (y - snd goal6)

-- ★ 費用 = 旗との距離の平均 + 3 × 最後の距離（と、通った道）
seqCost :: (P -> P -> P) -> P -> [P] -> (Double, [P])
seqCost stepFn p0 sq =
  let n = i2d (length sq)
      (pe, c, path) = foldl' (\(p, cc, acc) a -> let p' = stepFn p a in (p', cc + distG p' / n, p' : acc)) (p0, 0, [p0]) sq
  in (c + 3 * distG pe, reverse path)

-- prev = 前の歩でえらんだ候補（1 歩進めて、候補の 1 つに入れる）
planBest :: (P -> P -> P) -> P -> Maybe Plan -> R Plan
planBest stepFn p0 prev = do
  best <- foldlR (\b n -> do
      h <- case (n, prev) of
             (0, Just pv) -> let (a1, a2, k, v) = plH pv in pure (a1, a2, max 1 (k - 1), v)
             _ -> do { a1 <- rndRange (-pi) pi; a2 <- rndRange (-pi) pi; k <- rndInt (h6 - 1); v <- rnd; pure (a1, a2, 1 + k, v) }
      let sq = candSeq h
          c = fst (seqCost stepFn p0 sq)
      pure (case b of
              Just bb | not (c < plC bb) -> Just bb
              _ -> Just (Plan sq c h))) Nothing [0 .. nc6 - 1]
  pure (maybe (Plan (candSeq (0, 0, 1, 0)) 0 (0, 0, 1, 0)) id best)

freshModel :: World -> R World
freshModel w = do
  w1 <- leftData 600 w { wWts = U.replicate (nb * nb) 0 }
  foldlR (\x _ -> trainOnce x) w1 [1 .. 200 :: Int]

restart :: World -> World
restart w =
  let (w1, g) = runWith (rngOf 76) (freshModel w)
  in w1 { wBot = newEpisode, wResults = [], wEpN = 0, wEpOk = 0, wRng = g }

newEpisode :: Bot
newEpisode = Bot start6 0 (Seq.singleton start6) Nothing

-- モデルが思う「速さの割合 f」の地図（24 × 24）
computeHeat :: U.Vector Double -> U.Vector Double
computeHeat wts = U.generate 576 (\k -> let i = k `mod` 24
                                            j = k `div` 24
                                        in clampv (fModel wts (-1 + (i2d i + 0.5) / 12, 1 - (i2d j + 0.5) / 12)) 0 1.2)

step :: Env -> World -> World
step env w0 =
  let (w4, g) = runWith (wRng w0) $ do
        w1 <- foldlR (\x _ -> trainOnce x) w0 [1 .. 6 :: Int]
        -- 1 歩：計画して最初の 1 歩だけ本物で
        let bot = wBot w1
            stepFn = if wUseTrue w1 then trueStep else modelStep (wWts w1)
        plan <- planBest stepFn (bP bot) (bPrev bot)
        let pred = snd (seqCost stepFn (bP bot) (plSeq plan))
            a0 = headOr (0, 0) (plSeq plan)
            p2 = trueStep (bP bot) a0
            w2 = if wLearnReal w1 && not (wUseTrue w1)
                   then let wa = addData (bP bot) a0 p2 w1
                        in if Seq.length (wDX wa) > 5000 then wa { wDX = Seq.deleteAt 600 (wDX wa), wDY = Seq.deleteAt 600 (wDY wa) } else wa   -- 古い経験から捨てる（最初の 600 個は残す）
                   else w1
            t = bT bot + 1
            trail = bTrail bot Seq.|> p2
            reached = distG p2 < 0.08
            back = Seq.index trail (t - 20)
            stuck = t > 20 && hypot (fst p2 - fst back) (snd p2 - snd back) < 0.02   -- 20 歩で 2 cm も進まない = 動けなくなった
            w3 = w2 { wBot = Bot p2 t trail (Just plan), wPred = pred, wPlan = plSeq plan }
        pure (if reached || stuck || t >= epMax
                then w3 { wEpN = wEpN w3 + 1, wEpOk = wEpOk w3 + (if reached then 1 else 0)
                        , wResults = pushCap 24 (if reached then t else -1) (wResults w3), wBot = newEpisode }
                else w3)
      heat = if envFrame env `mod` 20 == 1 then computeHeat (wWts w4) else wHeat w4
  in w4 { wRng = g, wHeat = heat }

trueEndDist :: P -> [P] -> Double
trueEndDist p0 sq = distG (foldl' trueStep p0 sq)

draw :: Env -> World -> Picture
draw env w = view env
  [ tankBg env
  , hudTitle env "When the model is wrong: the planner thinks the model's 'hole' (unknown place) is a shortcut"
      "T planning model: learned map / true formula   L also learn from real experience ON / OFF   Space reset the model to the left side only   R restart"
  -- ---- 地図
  , Translate (ox + tt / 2) (oy + tt / 2) (Scale 1 (-1) (pixelImage 24 24 (tt / 24) heatPix))
  , let (m0x, m0y) = toS (-0.06, 0.35)
        (m1x, m1y) = toS (0.12, -1)
    in Pictures [ Color (colA 60 coral) (rectTL m0x m0y (m1x - m0x) (m1y - m0y)), Color (col coral) (frameTL 2 m0x m0y (m1x - m0x) (m1y - m0y)) ]
  , let (lx, _) = toS (-0.25, 1) in Color (colA 120 dimc) (Line [(lx, oy), (lx, oy + tt)])
  , Color (colA 110 gold) (polyline 2 (map toS (toList (bTrail bot))))
  , Color (col ink) (dashPath 1.5 5 5 (map toS (wPred w)))
  , let (fx, fy) = toS goal6
    in Pictures [ Color (col ink) (lineW 2 (fx, fy) (fx, fy - 30)), Color (col mint) (Polygon [(fx, fy - 30), (fx + 20, fy - 24), (fx, fy - 18)]) ]
  , let (bx, by) = toS (bP bot) in Color (col gold) (circleAt bx by 18)
  , note "Red band = the real mud (gap at the top)   dashed = path the plan predicted   gold = path really taken" ox (oy + tt + 24) ink 13
  , note "Brightness = speed factor f the model believes (dark = can't move)   left of the line = first data" ox (oy + tt + 46) dimc 13
  -- ---- 右のパネル
  , panelBox rx 110 gwid 250
  , note ("Planning model: " ++ (if wUseTrue w then "true formula (T)" else "learned map (T)")) (rx + 16) 140 (if wUseTrue w then ink else gold) 16
  , note ("Learn real experience: " ++ (if wLearnReal w then "ON" else "OFF") ++ " (L)   data " ++ show (Seq.length (wDX w))) (rx + 16) 168 ink 14
  , note ("This run " ++ show (bT bot) ++ " / " ++ show epMax ++ " steps   success " ++ show (wEpOk w) ++ " / " ++ show (wEpN w)) (rx + 16) 196 ink 14
  , note ("Predicted distance to flag after " ++ show h6 ++ " steps: " ++ fmtN (distG (lastOr start6 (wPred w))) 2 ++ " m") (rx + 16) 226 dimc 13
  , note ("Same actions in the real world: " ++ fmtN (trueEndDist (bP bot) (wPlan w)) 2 ++ " m") (rx + 16) 246 dimc 13
  , note "prediction << real means the plan exploits a hole" (rx + 16) 274 coral 13
  , note "The planner looks for the best path inside the model," (rx + 16) 302 dimc 13
  , note "so it is drawn to places the model wrongly finds easy" (rx + 16) 322 dimc 13
  , plotAxes g "run (newest on the right)" "steps to reach the flag (red = did not reach)" [] [0, 80, 160]
  , Pictures [ let x = gX g (i2d i)
                   y = gY g (i2d (if v < 0 then epMax else v))
               in Color (col (if v < 0 then coral else mint)) (rectTL (x - 5) y 10 (gy g + gh g - y)) | (i, v) <- zip [0 :: Int ..] (wResults w) ]
  , drawSelfTest env (wTest w) ]
  where
    bot = wBot w
    tt = min 560 (envH env - 180)
    ox = 40
    oy = 110
    toS (x, y) = (ox + f2 (x + 1) * tt / 2, oy + f2 (1 - y) * tt / 2)
    heatPix i j = let v = clampF' (f2 (outAt (wHeat w) (j * 24 + i))) 0 1
                      q c = fromIntegral (c8 c)
                  in (q (12 + 40 * v), q (40 + 60 * v), q (50 + 50 * v))
    rx = ox + tt + 50
    gwid = max 260 (envW env - rx - 40)
    g = G rx 420 gwid 150 (-0.5) 23.5 0 (i2d epMax)

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (SpecialKey KeySpace) Down _ _ ->
    let (w1, g) = runWith (rngOf (76 + envFrame env)) (freshModel w) in pure w1 { wRng = g, wBot = newEpisode }
  EventKey (Char c) Down _ _
    | c == 't' || c == 'T' -> pure w { wUseTrue = not (wUseTrue w), wBot = newEpisode }
    | c == 'l' || c == 'L' -> pure w { wLearnReal = not (wLearnReal w) }
    | c == 'r' || c == 'R' -> pure (restart w { wUseTrue = False, wLearnReal = True })
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. L を OFF にして学んだ地図で計画すると、ロボットはどこで止まる？ 点線（予測）と金（本物）をくらべよう
-- 2. L を ON にすると、何回目くらいからすき間を通るようになる？ 背景の地図はどう変わる？
-- 3. T で本物の式にすると、最初から成功する？
-- 4. mud を 0.5 にすると（ぬかるみが浅い）、まっすぐ行くのもありになる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest = withSeed 1 $ do
  let q = trueStep (0, 0) (1, 0)
      okMud = near (fst q) (dt6 * speed6 * mud) 1e-12 && near (fst (trueStep (-0.5, 0) (1, 0))) (-0.5 + dt6 * speed6) 1e-12
  seedRng 61
  (pEnd, _) <- foldlR (\(p, pv) _ -> do { pl <- planBest trueStep p pv; pure (trueStep p (headOr (0, 0) (plSeq pl)), Just pl) }) (start6, Nothing) [1 .. 50 :: Int]
  -- 地図のモデルの勾配
  seedRng 62
  wr <- replicateR (nb * nb) randn
  let wts = U.fromList (map (0.3 *) wr)
  xs <- replicateR 8 (do { x <- rndRange (-0.3) 0.3; y <- rndRange (-0.5) 0.5; pure (x, y) })
  let ys = map (uncurry speedAt) xs
      xv = V.fromList xs
      yv = V.fromList ys
      g = fGrad wts (xv V.!) (yv V.!) [0 .. 7]
      worst = foldl' (\wst n -> let k = fst (headOr (0, 0) (bumpsAt (xv V.! n)))
                                    keep = wts U.! k
                                    lp = fLoss (wts U.// [(k, keep + 1e-5)]) xs ys
                                    lm = fLoss (wts U.// [(k, keep - 1e-5)]) xs ys
                                    fd = (lp - lm) / (2 * 1e-5)
                                    gk = g U.! k
                                in maxN wst (abs (fd - gk) / maxN 1e-6 (abs fd + abs gk))) 0 [0 .. 3]
  -- ぬかるみを含むデータで学ぶ
  seedRng 63
  let wz = world0 { wWts = U.replicate (nb * nb) 0, wDX = Seq.empty, wDY = Seq.empty }
  wa <- foldlR (\w _ -> do
          x <- rndRange (-1) 1
          y <- rndRange (-1) 1
          h <- rndRange 0 (2 * pi)
          let a = (cos h, sin h)
          pure (addData (x, y) a (trueStep (x, y) a) w)) wz [1 .. 400 :: Int]
  let lossOf w = fLoss (wWts w) (toList (wDX w)) (toList (wDY w))
      l0 = lossOf wa
  wb <- foldlR (\w _ -> trainOnce w) wa [1 .. 300 :: Int]
  -- 左側だけで学んだモデル
  seedRng 64
  wc0 <- leftData 300 wz
  wc <- foldlR (\w _ -> trainOnce w) wc0 [1 .. 200 :: Int]
  let mv = fst (modelStep (wWts wc) (0.03, -0.3) (1, 0)) - 0.03
      tv = fst (trueStep (0.03, -0.3) (1, 0)) - 0.03
  plan <- planBest (modelStep (wWts wc)) start6 Nothing
  let pe = fst (seqCost (modelStep (wWts wc)) start6 (plSeq plan))
      te = fst (seqCost trueStep start6 (plSeq plan))
  pure
    [ ("本物：ぬかるみの中では MUD 倍しか進まない", okMud)
    , ("本物の式で計画：50 歩以内に旗から 0.1 m 以内（すき間を通る）", distG pEnd < 0.1)
    , ("地図のモデルの勾配（手で微分）= 中心差分（相対 1e-4）", worst < 1e-4)
    , ("ぬかるみを含むデータで 300 回学ぶと、損失が半分より小さくなる", lossOf wb < 0.5 * l0)
    , ("左側だけで学んだモデルは、ぬかるみの中でも本物の 5 倍以上進めると思いこむ（モデルの穴）", mv > 5 * tv)
    , ("そのモデルの計画：予測した費用 < 同じ行動の本物の費用（穴を突く）", pe < te) ]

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

-- ---- 画素の配列を拡大して描く（0〜1 → 色）。左上 (x, y)、1 画素 = s ピクセル。signed なら + は赤、− は青
drawPixels :: Int -> Int -> U.Vector Double -> Float -> Float -> Float -> RGB -> Bool -> Picture
drawPixels w h px x y s (tr, tg, tb) signed = Pictures
  [ Translate (x + i2f w * s / 2) (y + i2f h * s / 2) (Scale 1 (-1) (pixelImage w h s pixel))
  , Color (col linec) (frameTL 1 x y (s * i2f w) (s * i2f h)) ]
  where
    q v = fromIntegral (c8 v)
    pixel i j =
      let v = f2 (outAt px (j * w + i))
          a = clampF' (abs v) 0 1
          u = clampF' v 0 1
      in if signed
           then (if v > 0 then (q (40 + a * 215), q (50 + a * 70), q (60 + a * 40)) else (q (20 + a * 60), q (50 + a * 170), q (60 + a * 190)))
           else (q (6 + u * (tr - 6)), q (30 + u * (tg - 30)), q (40 + u * (tb - 40)))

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
