-- ============================================
-- 76-05 候補を賢く絞る ─ 交差エントロピー法（CEM）で計画する。円盤を押して、穴（さんご色の輪）に入れる
-- CEM：候補をばらまく → 良かった上位（エリート）の平均と広がりを測る → そのまわりにまたばらまく、を 4 回。前の回のエリートも残す
-- 左 = CEM、右 = ランダムシューティング（04 と同じ）。2 つとも同じ場面・同じ「ためす回数」。どちらが早く穴に入れられる？
-- ここでは本物の式の中で計画する（学んだモデルで計画するのは 04・06）
-- 操作：↑↓ 1 歩あたりのためす回数 / スペース 新しい場面 / R 最初から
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

dt5, pushV, roll, rPush, rPuck, rHole :: Double
dt5 = 0.05                                    -- ★ 刻み
pushV = 1.6                                   -- ★ 押す棒の速さ
roll = 0.92                                   -- ★ 円盤の転がり（1 歩で速さ × 0.92）
rPush = 0.08                                  -- ★ 棒の半径
rPuck = 0.1                                   -- ★ 円盤の半径
rHole = 0.11                                  -- ★ 穴の半径

hor5, cemIters :: Int
hor5 = 16                                     -- ★ 先読み
cemIters = 4                                  -- ★ CEM のくり返し

eliteFrac :: Double
eliteFrac = 0.2                               -- ★ エリートの割合

budgetList :: [Int]
budgetList = [32, 64, 128, 256]               -- ★ 1 歩あたりのためす回数

type Seq2 = [[Double]]                        -- 行動の列（16 歩 × [ax, ay]）

-- 1 つの台：状態 s = [棒の x, y, 円盤の x, y, vx, vy]、前の計画、歩数、入った歩数（−1 = まだ）、円盤の通り道
data Run = Run { rS :: [Double], rPlan :: Maybe Seq2, rT :: !Int, rDone :: !Int, rTrail :: [(Double, Double)] }

-- CEM の 1 回：ためした全部の費用と、エリートの費用の平均
data Iter = Iter { itAll :: [Double], itMean :: !Double }

data World = World
  { wBud      :: !Int
  , wScene    :: !Int
  , wHole     :: (Double, Double)
  , wRuns     :: [Run]
  , wLast     :: [Iter]
  , wWins     :: (Int, Int)
  , wWait     :: !Int
  , wRng      :: !Rng
  , wTest     :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "76-05 CEM planning" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \_ _ w -> pure (step w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = newScene 1 (World 1 1 (0.55, 0.45) [] [] (0, 0) 0 (rngOf 1) [])

-- ---- 本物の世界：a = 棒を動かす向き（−1〜1）
pushStep :: [Double] -> [Double] -> [Double]
pushStep s a =
  let [s0, s1, s2, s3, s4, s5] = take 6 (s ++ repeat 0)
      px = clampv (s0 + dt5 * pushV * clampv (at' a 0 0) (-1) 1) (-1) 1
      py = clampv (s1 + dt5 * pushV * clampv (at' a 1 0) (-1) 1) (-1) 1
      qx0 = s2 + dt5 * s4
      qy0 = s3 + dt5 * s5
      vx0 = s4 * roll
      vy0 = s5 * roll
      dx = qx0 - px
      dy = qy0 - py
      d = hypot dx dy
      md = rPush + rPuck
      -- 重なったら：円盤を押し出し、棒の速さのうち押す向きの分を円盤に渡す
      (qx1, qy1, vx1, vy1) =
        if d < md && d > 1e-9
          then let nx = dx / d
                   ny = dy / d
                   rel = (px - s0) / dt5 * nx + (py - s1) / dt5 * ny - (vx0 * nx + vy0 * ny)
               in (px + nx * md, py + ny * md, if rel > 0 then vx0 + rel * nx else vx0, if rel > 0 then vy0 + rel * ny else vy0)
          else (qx0, qy0, vx0, vy0)
      (qx, vx) = if qx1 < -1 + rPuck || qx1 > 1 - rPuck then (clampv qx1 (-1 + rPuck) (1 - rPuck), -0.5 * vx1) else (qx1, vx1)
      (qy, vy) = if qy1 < -1 + rPuck || qy1 > 1 - rPuck then (clampv qy1 (-1 + rPuck) (1 - rPuck), -0.5 * vy1) else (qy1, vy1)
  in [px, py, qx, qy, clampv vx (-4) 4, clampv vy (-4) 4]

inHole :: (Double, Double) -> [Double] -> Bool
inHole (hx, hy) s = hypot (at' s 2 0 - hx) (at' s 3 0 - hy) < rHole

-- ★ 費用：円盤と穴の距離 + 棒と円盤の距離（近づかないと押せない）の少し。入ったら、そこから先の費用は 0（早く入るほど安い）
seqCost :: (Double, Double) -> [Double] -> Seq2 -> Double
seqCost (hx, hy) s0 sq = go s0 0 sq
  where
    go _ !c [] = c
    go s !c (a : as) =
      let s' = pushStep s a
          dh = hypot (at' s' 2 0 - hx) (at' s' 3 0 - hy)
          c' = c + (dh + 0.2 * max 0 (hypot (at' s' 0 0 - at' s' 2 0) (at' s' 1 0 - at' s' 3 0) - 0.18))
      in if dh < rHole then c' else go s' c' as

randSeq :: R Seq2
randSeq = replicateR hor5 (do { u <- rndRange (-1) 1; v <- rndRange (-1) 1; pure [u, v] })

-- ランダムシューティング：budget 本ためして、いちばん安いもの
shootPlan :: (Double, Double) -> [Double] -> Int -> R (Seq2, Double)
shootPlan hole s0 budget = foldlR (\(best, bc) _ -> do
                                     q <- randSeq
                                     let c = seqCost hole s0 q
                                     pure (if c < bc then (q, c) else (best, bc))) ([], 1 / 0) [1 .. budget]

-- ★ CEM：平均 mu と広がり sd のまわりにばらまき、上位で mu, sd を作り直す（エリートは次の回にも残す）
cemPlan :: (Double, Double) -> [Double] -> Int -> Maybe Seq2 -> Int -> R (Seq2, Double, [Iter])
cemPlan hole s0 budget warm iters = do
  let per = max 4 (budget `div` iters)
      ne = max 2 (jsRound (i2d per * eliteFrac))
      -- 前のコマの計画を 1 歩ずらして出発点に
      mu0 = [ maybe [0, 0] (\wm -> at' wm (t + 1) [0, 0]) warm | t <- [0 .. hor5 - 1] ]
      sd0 = replicate hor5 [0.7, 0.7]
  (_, _, elites, hist) <- foldlR (\(mu, sd, el, hs) _ -> do
      fresh <- replicateR per $ do
        q <- mapM (\(m, s) -> do { z1 <- randn; z2 <- randn; pure [clampv (at' m 0 0 + at' s 0 0 * z1) (-1) 1, clampv (at' m 1 0 + at' s 1 0 * z2) (-1) 1] }) (zip mu sd)
        pure (q, seqCost hole s0 q)
      let pop = sortBy (comparing snd) (el ++ fresh)
          el' = take ne pop
          stat t j = let xs = [ at' (at' q t []) j 0 | (q, _) <- el' ]
                         m = meanOf xs
                     in (m, maxN 0.05 (sqrt (meanOf [ (x - m) * (x - m) | x <- xs ])))
          ms = [ [stat t 0, stat t 1] | t <- [0 .. hor5 - 1] ]
      pure (map (map fst) ms, map (map snd) ms, el', hs ++ [Iter (map snd pop) (meanOf (map snd el'))])) (mu0, sd0, [], []) [1 .. iters]
  let (bs, bc) = headOr ([], 0) elites
  pure (bs, bc, hist)

newScene :: Int -> World -> World
newScene sd w =
  let ((s, hole), g) = runWith (wRng w) $ do
        seedRng (sd * 977)
        q0 <- rndRange (-0.5) 0
        q1 <- rndRange (-0.5) 0.5
        a <- rndRange (-1.2) 1.2
        h0 <- rndRange 0.45 0.8
        h1 <- rndRange (-0.7) 0.7
        -- 棒は円盤の右側（穴の側）にいることが多い → 回りこむ必要がある
        pure ([clampv (q0 + 0.6 * cos a) (-0.9) 0.9, clampv (q1 + 0.6 * sin a) (-0.9) 0.9, q0, q1, 0, 0], (h0, h1))
  in w { wScene = sd, wHole = hole, wRuns = replicate 2 (Run s Nothing 0 (-1) []), wWait = 0, wRng = g }

-- 1 コマに 1 歩ずつ。計画し直して、最初の 1 歩だけ実行
step :: World -> World
step w0 =
  let budget = at' budgetList (wBud w0) 64
      hole = wHole w0
      one (w, i) r
        | rDone r >= 0 || rT r >= 300 = pure (w { wRuns = wRuns w ++ [r] }, i + 1)
        | otherwise = do
            (sq, c, hist) <- if i == 0 then cemPlan hole (rS r) budget (rPlan r) cemIters
                             else do { (q, cc) <- shootPlan hole (rS r) budget; pure (q, cc, []) }
            let s' = pushStep (rS r) (headOr [0, 0] sq)
                t' = rT r + 1
                ok = inHole hole s'
                r' = r { rPlan = Just sq, rS = s', rT = t', rTrail = rTrail r ++ [(at' s' 2 0, at' s' 3 0)], rDone = if ok then t' else rDone r }
                wins = if ok then (if i == 0 then (fst (wWins w) + 1, snd (wWins w)) else (fst (wWins w), snd (wWins w) + 1)) else wWins w
            -- 入る直前の、費用がほぼ 0 のコマはグラフにしない
            pure (w { wRuns = wRuns w ++ [r'], wWins = wins, wLast = if i == 0 && c > 0.05 then hist else wLast w }, i + 1)
      ((w1, _), g) = runWith (wRng w0) (foldlR one (w0 { wRuns = [] }, 0 :: Int) (wRuns w0))
      w2 = w1 { wRng = g }
  in if all (\r -> rDone r >= 0 || rT r >= 300) (wRuns w2)
       then (if wWait w2 + 1 > 90 then newScene (wScene w2 + 1) w2 else w2 { wWait = wWait w2 + 1 })
       else w2

draw :: Env -> World -> Picture
draw env w = view env
  ( [ tankBg env
    , hudTitle env "Narrowing candidates smartly: plan with the cross-entropy method (CEM) to push a puck into the hole"
        "Up/Down tries per step   Space new scene   R start over   (left = CEM, right = random shooting; same scene, same budget)" ]
  ++ [ drawTable (wHole w) r (40 + i2f i * (tt + 40)) y0 tt (if i == 0 then "CEM (" ++ show cemIters ++ " rounds)" else "Random shooting") (if i == 0 then gold else aqua)
     | (i, r) <- zip [0 :: Int ..] (wRuns w) ]
  ++ [ -- ---- 右：CEM の 4 回の中身
       plotAxes g "CEM round" "costs of tried futures (this frame)" [0, 1, 2, 3] [0, hi / 2, hi]
     , Color (colA 90 aqua) (Pictures [ let v = abs (c * 997) in circleAt (gX g (i2d it) + f2 (v - i2d (floorI v)) * 30 - 15) (gY g c) 5
                                      | (it, h) <- zip [0 :: Int ..] (wLast w), c <- itAll h ])
     , Color (col gold) (polyline 3 [ (gX g (i2d it), gY g (itMean h)) | (it, h) <- zip [0 :: Int ..] (wLast w) ])
     , Color (col gold) (Pictures [ circleAt (gX g (i2d it)) (gY g (itMean h)) 9 | (it, h) <- zip [0 :: Int ..] (wLast w) ])
     , note "Dot = one candidate" rx (y0 + 330) ink 13
     , note ("Gold = mean cost of the elites (top " ++ show (jsRound (eliteFrac * 100)) ++ "%)") rx (y0 + 350) ink 13
     , note "Elites are kept, so gold goes down or stays" rx (y0 + 370) dimc 13
     , panelBox rx (y0 + 390) gwid 170
     , note (show budget ++ " tries per step (Up/Down)") (rx + 16) (y0 + 418) ink 15
     , note ("Holed: CEM " ++ show (fst (wWins w)) ++ "   random " ++ show (snd (wWins w))) (rx + 16) (y0 + 446) ink 15
     , note ("A future = " ++ show hor5 ++ " steps x 2 = " ++ show (2 * hor5) ++ " numbers.") (rx + 16) (y0 + 476) dimc 13
     , note "With that many, random draws rarely" (rx + 16) (y0 + 496) dimc 13
     , note "hit a good sequence" (rx + 16) (y0 + 516) dimc 13
     , note "CEM also starts from last frame's plan" (rx + 16) (y0 + 540) dimc 13
     , drawSelfTest env (wTest w) ] )
  where
    budget = at' budgetList (wBud w) 64
    tt = min 340 ((envW env - 600) / 2)
    y0 = 130
    rx = 40 + 2 * (tt + 40) + 20
    gwid = max 220 (envW env - rx - 40)
    hi = case wLast w of
      (h : _) -> maxN 0.5 (i2d (negate (floorI (negate (maxL (itAll h) * 2)))) / 2)
      [] -> 1
    g = G (rx + 30) (y0 + 10) (gwid - 30) 260 (-0.5) (i2d cemIters - 0.5) 0 hi

-- 台の絵（左上 (x, y)、大きさ tt）
drawTable :: (Double, Double) -> Run -> Float -> Float -> Float -> String -> RGB -> Picture
drawTable (hx, hy) r x y tt ttl c = Pictures
  [ Color (col panelc) (rectTL x y tt tt)
  , let (a, b) = toS hx hy in Pictures [Color (col (4, 20, 26)) (circleAt a b (f2 rHole * tt)), Color (col coral) (ringAt a b (f2 rHole * tt) 3)]
  , Color (colA 120 c) (polyline 2 [ toS a b | (a, b) <- rTrail r ])
  , case rPlan r of
      Just pl | rDone r < 0 -> Color (colA 110 ink) (polyline 1 [ toS (at' s 0 0) (at' s 1 0) | s <- scanl pushStep (rS r) pl ])
      _ -> Blank
  , let (a, b) = toS (at' (rS r) 2 0) (at' (rS r) 3 0) in Color (col (if rDone r >= 0 then mint else ink)) (circleAt a b (2 * f2 rPuck * tt / 2))
  , let (a, b) = toS (at' (rS r) 0 0) (at' (rS r) 1 0) in Color (col c) (circleAt a b (2 * f2 rPush * tt / 2))
  , note ttl x (y - 12) c 15
  , note (if rDone r >= 0 then "In! " ++ show (rDone r) ++ " steps" else if rT r >= 300 then "Time up (300 steps)" else "step " ++ show (rT r)) x (y + tt + 24) (if rDone r >= 0 then mint else ink) 14 ]
  where toS a b = (x + f2 (a + 1) * tt / 2, y + f2 (1 - b) * tt / 2)

event :: Env -> Event -> World -> IO World
event _ ev w = case ev of
  EventKey (SpecialKey KeyUp) Down _ _ -> pure (newScene (wScene w) w { wBud = min (length budgetList - 1) (wBud w + 1) })
  EventKey (SpecialKey KeyDown) Down _ _ -> pure (newScene (wScene w) w { wBud = max 0 (wBud w - 1) })
  EventKey (SpecialKey KeySpace) Down _ _ -> pure (newScene (wScene w + 1) w)
  EventKey (Char c) Down _ _
    | c == 'r' || c == 'R' -> pure (newScene 1 w { wBud = 1, wWins = (0, 0) })
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. ためす回数を 32 にすると、ランダムシューティングはどうなる？ CEM は？
-- 2. cemIters を 1 にすると（しぼらない）、ランダムシューティングとくらべてどう？
-- 3. 右のグラフで、1 回目から 4 回目へ、点の広がりはどう変わる？
-- 4. 費用の 0.2（棒と円盤の距離）を 0 にすると、棒は円盤に近づける？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest = withSeed 1 $ do
  let s1 = pushStep [0, 0, 0.5, 0, 0, 0] [-1, 0]
      s2 = pushStep [0, 0, 0.17, 0, 0, 0] [1, 0]
      s3 = pushStep [0, 0, 0.5, 0, 1, 0] [0, 0]
      hole = (0.55, 0.45)
      s0 = [-0.6, 0.2, -0.2, 0.1, 0, 0]
  seedRng 51
  (_, pc, hist) <- cemPlan hole s0 128 Nothing 4
  seedRng 52
  (aq, ac) <- shootPlan hole s0 64
  seedRng 52
  (bq, bc) <- shootPlan hole s0 64
  let means = map itMean hist
      first q = at' (headOr [] q) 0 (0 / 0)
  pure
    [ ("離れていく棒は円盤を動かさない", at' s1 2 0 == 0.5 && at' s1 4 0 == 0)
    , ("ぶつかると円盤は押す向きに動き出し、重ならない位置に出る", at' s2 4 0 > 0 && hypot (at' s2 2 0 - at' s2 0 0) (at' s2 3 0 - at' s2 1 0) >= rPush + rPuck - 1e-12)
    , ("転がりで速さは 1 歩ごとに × " ++ jsNum roll, near (at' s3 4 0) roll 1e-12)
    , ("CEM：エリートの費用の平均は、回を重ねても増えない", and (zipWith (\a b -> b <= a + 1e-12) means (drop 1 means)))
    , ("CEM：最後のエリート 1 位の費用 ≤ 1 回目のエリートの平均", pc <= headOr (0 / 0) means)
    , ("同じ種なら、ランダムシューティングも同じ計画（くり返せる）", ac == bc && first aq == first bq) ]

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
