-- ============================================
-- 74-04 右から避けても左から避けてもよい ─ 障害物の右からも左からも避けるお手本（ポテンシャル場の計画、回る向きは毎回くじ）。
-- 平均二乗誤差の回帰（水色）は「同じ場所での行動の平均」を学ぶので、右と左の平均 = まっすぐ → ぶつかる。
-- 混合密度ネットワーク（MDN、桃）は行動の「分布」を K 個の正規分布の重ね合わせで出すので、2 つの道を両方表せる。
-- 正規分布の混合を EM で当てはめる話はシリーズ 61 の 08、拡散モデル・フローで行動を作る方策はシリーズ 75 で。
-- 操作：マウス 調べる場所 / スペース 新しく走らせる / ↑↓ 山の数 K / R 種を変える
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

nDemo, nRun :: Int
nDemo = 30                                    -- ★ お手本の本数
nRun = 8                                      -- ★ 走らせる台数

trainSteps, stepsPerFrame :: Int
trainSteps = 2000                             -- ★ 学習の回数（それぞれ）
stepsPerFrame = 8                             -- ★ 1 フレームの回数

-- 走っているロボット：場所、道すじ、MDN で選んだ山（−1 = まだ選んでいない）
data Run = Run { rP :: !FP, rPath :: Seq.Seq (Double, Double), rComp :: !Int }

data World = World
  { wDX, wDY   :: DS
  , wDemos     :: [([(Double, Double)], Double)]   -- お手本の道すじと回る向き
  , wNetS      :: !Net                        -- 平均二乗誤差の回帰
  , wOptS      :: !Adam
  , wNetM      :: !Net                        -- 混合密度ネットワーク
  , wOptM      :: !Adam
  , wSteps     :: !Int
  , wLossS, wLossM :: [Double]
  , wAccS, wAccM :: !Double
  , wRunsS, wRunsM :: [Run]
  , wSeedNo    :: !Int
  , wMix       :: !Int                        -- ★ 混合の山の数 K
  , wOkS, wOkM, wTries :: !Int
  , wRng       :: !Rng
  , wTest      :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "74-04 Multimodal demos" (rebuild world0))
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure (rebuild world0) { wTest = selfTest }
  , skStep  = \env _ w -> pure (step (envFrame env) w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World Seq.empty Seq.empty [] (Net [] []) (Adam 0 [] []) (Net [] []) (Adam 0 [] []) 0 [] [] 0 0 [] [] 1 3 0 0 0 (rngOf 1) []

obsOf :: Double -> Double -> U.Vector Double  -- 観測：位置（−1〜1 に）
obsOf x y = U.fromList [x * 2, y * 2 - 1]

rebuild :: World -> World
rebuild w =
  let ((demos, ns, nm), g) = runWith (rngOf (7440 + wSeedNo w * 13)) $ do
        ds <- replicateR nDemo $ do
          u <- rnd
          v <- rnd
          let side = if u < 0.5 then 1 else -1
              x0 = (v - 0.5) * 0.2
              (path, _, _) = fieldRun (\p -> fieldPhi (fpX p) (fpY p) side) x0 200
          pure (path, side)
        a <- makeNet [2, 24, 24, 1]
        b <- makeMdn [2, 24, 24] (wMix w)
        pure (ds, a, b)
      pairs = [ (obsOf qx qy, U.singleton (fieldPhi qx qy side)) | (path, side) <- demos, (qx, qy) <- take (length path - 1) path ]
  in w { wDX = Seq.fromList (map fst pairs), wDY = Seq.fromList (map snd pairs), wDemos = demos
       , wNetS = ns, wOptS = makeAdam ns, wNetM = nm, wOptM = makeAdam nm, wSteps = 0, wLossS = [], wLossM = [], wAccS = 0, wAccM = 0
       , wOkS = 0, wOkM = 0, wTries = 0, wRunsS = [], wRunsM = [], wRng = g }

mseU :: World -> FP -> Double
mseU w p = outAt (netOut (wNetS w) (obsOf (fpX p) (fpY p))) 0

-- 同じスタート位置から、回帰と MDN を nRun 台ずつ
newRuns :: World -> R World
newRuns w = do
  xs <- replicateR nRun (fmap (\u -> (u - 0.5) * 0.2) rnd)
  let mk x0 = Run (FP x0 0 False) (Seq.singleton (x0, 0)) (-1)
  pure w { wRunsS = map mk xs, wRunsM = map mk xs, wTries = wTries w + nRun }

-- ★ MDN の方策：山を 1 つくじで選び、その平均の向きへ進む（選んだ山の重みが小さくなったら選び直す）
mdnU :: World -> Run -> R (Double, Run)
mdnU w r = do
  let pp = mdnParts (netOut (wNetM w) (obsOf (fpX (rP r)) (fpY (rP r)))) (wMix w)
  c <- if rComp r < 0 || at' (mxPi pp) (rComp r) 0 < 0.2 then mdnSample pp else pure (rComp r)
  pure (at' (mxMu pp) c 0, r { rComp = c })

finished :: Run -> Bool
finished r = fpHit (rP r) || fpY (rP r) >= goalY

stepRuns :: World -> R World
stepRuns w = do
  let moveS r = if finished r then r else let p = fieldStep (rP r) (mseU w (rP r)) in r { rP = p, rPath = rPath r Seq.|> (fpX p, fpY p) }
      rsS = map moveS (wRunsS w)
      okS = length [ () | (a, b) <- zip (wRunsS w) rsS, not (finished a), finished b, not (fpHit (rP b)) ]
  rsM <- mapM (\r -> if finished r then pure r else do
                  (phi, r') <- mdnU w r
                  let p = fieldStep (rP r') phi
                  pure r' { rP = p, rPath = rPath r' Seq.|> (fpX p, fpY p) }) (wRunsM w)
  let okM = length [ () | (a, b) <- zip (wRunsM w) rsM, not (finished a), finished b, not (fpHit (rP b)) ]
  pure w { wRunsS = rsS, wRunsM = rsM, wOkS = wOkS w + okS, wOkM = wOkM w + okM }

step :: Int -> World -> World
step frame w0 = let (w', g) = runWith (wRng w0) act in w' { wRng = g }
  where
    act | wSteps w0 < trainSteps = do
            seedRng (7449 + wSteps w0)
            w1 <- foldlR trainOne w0 [1 .. stepsPerFrame]
            if wSteps w1 >= trainSteps then newRuns w1 else pure w1
        | otherwise = do
            w1 <- foldlR (\w _ -> stepRuns w) w0 [1 .. 3 :: Int]
            if all finished (wRunsS w1 ++ wRunsM w1) && frame `mod` 40 == 0 then newRuns w1 else pure w1
    trainOne w _ = do
      (ls, ns, os) <- fitStep (wNetS w) (wOptS w) (wDX w) (wDY w) 32 0.003 Nothing
      idx <- pickBatch (Seq.length (wDX w)) 32
      let (lm, g) = mdnLossGrad (wNetM w) (wMix w) (wDX w) (wDY w) idx
          (nm, om) = adamStep (wNetM w) (wOptM w) g 0.003
          aS = wAccS w + ls
          aM = wAccM w + lm
          s = wSteps w + 1
          w' = w { wNetS = ns, wOptS = os, wNetM = nm, wOptM = om, wSteps = s }
      pure (if s `mod` 25 == 0 then w' { wLossS = wLossS w ++ [aS / 25], wLossM = wLossM w ++ [aM / 25], wAccS = 0, wAccM = 0 }
            else w' { wAccS = aS, wAccM = aM })

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Avoid on the right or on the left: averaging the two makes you crash"
      ("Mouse probe point   Space new runs   Up/Down number of bumps K = " ++ show (wMix w) ++ "   R new seed   (training " ++ show (wSteps w) ++ " / " ++ show trainSteps ++ ")")
  -- ---- 場
  , panelBox fx fy fs fs
  , Color (col leaf) (lineW 3 (fx, toY goalY) (fx + fs, toY goalY))
  , Color (col (90, 70, 70)) (circleAt (toX obX) (toY obY) (2 * f2 obR * fs)), sayM "obstacle" (toX obX) (toY obY) 14 (col ink)
  , Pictures [ Color (colA 110 (if side > 0 then chalk else orng)) (polyline 1.5 (map toP path)) | (path, side) <- wDemos w ]
  , runsPic (wRunsS w) sky, runsPic (wRunsM w) pink
  , legend fx (fy + fs + 22) [(chalk, "expert (yellow = right side, orange = left side)"), (sky, "mean squared error regression"), (pink, "mixture density network (K = " ++ show (wMix w) ++ ")")]
  -- ---- 調べる場所での行動の分布
  , Color (col ink) (ringAt (toX qx) (toY qy) (0.1 * fs) 2)
  , plotAxes g "direction phi (left <- 0 -> right)" "actions inside the circle: expert count (bars), MDN density (pink), regression (blue)" [-1, 0, 1] []
  , Color (colA 120 chalk) (Pictures [ let hgt = (i2f b / i2f hm) * gh g * 0.9 in rectTL (gx g + (i2f k / 26) * gw g + 1) (gy g + gh g - hgt) (gw g / 26 - 2) hgt | (k, b) <- zip [0 :: Int ..] hist ])
  , drawCurveXs g (map (\d -> if mxd > 0 then (0.9 * d) / mxd else 0) dens) (col pink) 3 (\i -> at' xsA i 0)
  , Color (col sky) (lineW 3 (gX g ms, gy g) (gX g ms, gy g + gh g))
  , Pictures [ note (if k == 0 then "MDN bumps: " ++ ln else "           " ++ ln) (gx g) (ty + 20 * i2f k) pink 14 | (k, ln) <- zip [0 :: Int ..] bumpLines ]
  , note ("regression answer phi = " ++ fmtN ms 2 ++ " (close to the mean of right and left)") (gx g) (ty + 20 * i2f (length bumpLines)) sky 14
  -- ---- 学習曲線と成績
  , plotAxes h "training (x 25)" "loss (regression: log10, MDN: NLL / 2)" [0, 40, 80] [-2, -1, 0, 1]
  , drawCurve h (map log10s (wLossS w)) sky 2 0, drawCurve h (map (/ 2) (wLossM w)) pink 2 0
  , note "reached the top" sx (gy h + 14) ink 14
  , note ("regression  " ++ show (wOkS w) ++ " / " ++ show (wTries w)) sx (gy h + 40) sky 15
  , note ("MDN  " ++ show (wOkM w) ++ " / " ++ show (wTries w)) sx (gy h + 64) pink 15
  , if wSteps w < trainSteps then note "training..." sx (gy h + 96) chalk 14 else Blank
  , drawSelfTest env (wTest w) ]
  where
    fs = min (envH env - 150) (envW env * 0.42)
    fx = 40
    fy = 100
    toX x = fx + f2 (x + 0.5) * fs
    toY y = fy + f2 (1 - y) * fs
    toP (x, y) = (toX x, toY y)
    runsPic rs c = Pictures [ Pictures [ Color (col c) (polyline 2.5 (map toP (thin 200 (foldr (:) [] (rPath r)))))
                                       , if fpHit (rP r) then Color (col redc) (circleAt (toX (fpX (rP r))) (toY (fpY (rP r))) 9) else Blank ] | r <- rs ]
    (mx, my) = mouseP env
    inField = mx > fx && mx < fx + fs && my > fy && my < fy + fs
    qx = if inField then realToFrac ((mx - fx) / fs) - 0.5 else 0
    qy = if inField then 1 - realToFrac ((my - fy) / fs) else 0.32
    px = fx + fs + 60
    pw = envW env - px - 40
    g = G (px + 20) 130 (pw - 20) (min 230 (envH env * 0.3)) (-phiMax) phiMax 0 1
    pp = mdnParts (netOut (wNetM w) (obsOf qx qy)) (wMix w)
    xsA = [ -phiMax + (2 * phiMax * i2d i) / 120 | i <- [0 .. 120 :: Int] ]
    dens = [ sumOf [ (pk * exp (-0.5 * ((a - mu) / sg) * ((a - mu) / sg))) / (sg * sqrt (2 * pi)) | (pk, mu, sg) <- zip3 (mxPi pp) (mxMu pp) (mxSg pp) ] | a <- xsA ]
    mxd = foldl' max 0 dens
    hist = U.toList (U.accum (+) (U.replicate 26 (0 :: Int))
             [ (floorI (clampv (i2d (floorI (((outAt y 0 + phiMax) / (2 * phiMax)) * 26))) 0 25), 1)
             | (x, y) <- zip (foldr (:) [] (wDX w)) (foldr (:) [] (wDY w)), hypot (outAt x 0 / 2 - qx) ((outAt x 1 + 1) / 2 - qy) < 0.05 ])
    hm = max 1 (maxOr 0 hist)
    ms = outAt (netOut (wNetS w) (obsOf qx qy)) 0
    bumps = [ "pi=" ++ fmtN pk 2 ++ " mu=" ++ fmtN mu 2 | (pk, mu) <- zip (mxPi pp) (mxMu pp) ]
    bumpLines = map unwords (chunks3 bumps)
    chunks3 xs = if null xs then [] else take 3 xs : chunks3 (drop 3 xs)
    ty = gy g + gh g + 56
    hty = ty + 20 * i2f (length bumpLines) + 50
    h = G (px + 20) hty ((pw - 20) * 0.55) (max 80 (envH env - hty - 80)) 0 (i2d trainSteps / 25) (-2) 1
    sx = gx h + gw h + 30

event :: Env -> Event -> World -> IO World
event _ ev w = case ev of
  EventKey (SpecialKey KeySpace) Down _ _ | wSteps w >= trainSteps -> pure (let (w', g) = runWith (wRng w) (newRuns w) in w' { wRng = g })
  EventKey (SpecialKey KeyUp) Down _ _ | wMix w < 6 -> pure (rebuild w { wMix = wMix w + 1 })
  EventKey (SpecialKey KeyDown) Down _ _ | wMix w > 1 -> pure (rebuild w { wMix = wMix w - 1 })
  EventKey (Char c) Down _ _
    | c == 'r' || c == 'R' -> pure (rebuild w { wSeedNo = wSeedNo w + 1 })
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. マウスを障害物のすぐ下に置くと、棒（お手本）と桃の曲線（MDN）は山が 2 つ。水色の線（回帰）はどこ？
-- 2. K = 1 にすると MDN は 1 つの正規分布 = 回帰と同じ失敗をする？
-- 3. お手本を全部「右回り」にすると（rebuild の side を 1 に）、回帰でも避けられる？
-- 4. 山を選んだあと μ だけでなく σ の分ゆらすとどうなる？ 拡散モデルの方策（シリーズ 75）は山の形を何で表す？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest = withSeed 7404 $ do
  okW <- foldlR (\ok _ -> do
                   out <- replicateR 9 (fmap (* 5) randn)
                   let p = mdnParts (U.fromList out) 3
                   pure (ok && near (sumOf (mxPi p)) 1 1e-12 && all (>= sigMin) (mxSg p))) True [1 .. 50 :: Int]
  let o1 = U.fromList [0, 0.3, log (0.5 - sigMin)]
      p1 = mdnParts o1 1
      (nll1, _, _) = mdnNll o1 1 0.8
      pairs = concat [ let side = if odd d then 1 else -1
                           (path, _, _) = fieldRun (\p -> fieldPhi (fpX p) (fpY p) side) (0.02 * i2d (d - 3)) 200
                       in [ (obsOf qx qy, U.singleton (fieldPhi qx qy side)) | (qx, qy) <- path ] | d <- [0 .. 5 :: Int] ]
      xs = Seq.fromList (map fst pairs)
      ys = Seq.fromList (map snd pairs)
      okRun = and [ let (_, _, ok) = fieldRun (\p -> fieldPhi (fpX p) (fpY p) s) 0 300 in ok | s <- [1, -1] ]
  nm <- makeMdn [2, 8] 3
  let idx = [0, 40, 80, 120, 160]
      (_, gr) = mdnLossGrad nm 3 xs ys idx
  err <- gradCheck nm (\n -> fst (mdnLossGrad n 3 xs ys idx)) gr 6
  let a = 0.6
  tys <- mapM (\n -> fmap (\z -> U.singleton ((if odd n then a else -a) + 0.05 * z)) randn) [0 .. 199 :: Int]
  let tx = Seq.fromList (replicate 200 (U.singleton 0.5))
      ty = Seq.fromList tys
  ns <- makeNet [1, 8, 1]
  nd <- makeMdn [1, 8] 3
  (ns', _, nd', _) <- foldlR (\(n1, o1', n2, o2) _ -> do
                               (_, n1', o1'') <- fitStep n1 o1' tx ty 32 0.01 Nothing
                               bi <- pickBatch 200 32
                               let (n2', o2') = adamStep n2 o2 (snd (mdnLossGrad n2 3 tx ty bi)) 0.01
                               pure (n1', o1'', n2', o2')) (ns, makeAdam ns, nd, makeAdam nd) [1 .. 400 :: Int]
  let ms = outAt (netOut ns' (U.singleton 0.5)) 0
      pd = mdnParts (netOut nd' (U.singleton 0.5)) 3
      ord = sortBy (\i j -> compare (at' (mxPi pd) j 0) (at' (mxPi pd) i 0)) [0, 1, 2 :: Int]
      m2 = sortBy compare [ at' (mxMu pd) (at' ord 0 0) 0, at' (mxMu pd) (at' ord 1 0) 0 ]
      m0 = at' m2 0 0
      m1 = at' m2 1 0
  pure
    [ ("MDN の混合の重み π の合計 = 1、幅 σ ≥ 下限（でたらめな出力 50 通り）", okW)
    , ("log-sum-exp は大きな数でもあふれない：log(e^1000 + e^1000) = 1000 + log 2", near (logSumExp [1000, 1000]) (1000 + log 2) 1e-9)
    , ("K = 1 の負の対数尤度 = 正規分布の式 (y − μ)²/2σ² + log σ + log√(2π)", near nll1 ((0.5 * 0.25) / 0.25 + log 0.5 + 0.5 * log (2 * pi)) 1e-9 && near (at' (mxSg p1) 0 0) 0.5 1e-12)
    , ("MDN の負の対数尤度の勾配 = 差分の勾配（相対誤差 " ++ toExpN 1 err ++ "）", err < 1e-4)
    , ("お手本（ポテンシャル場）は右回りでも左回りでも障害物にぶつからない", okRun)
    , ("答えが ±" ++ jsNum a ++ " 半分ずつ：平均二乗誤差の回帰は ≈ 0（平均）を出す（" ++ fmtN ms 3 ++ "）", abs ms < 0.15)
    , ("MDN の重みの大きい 2 つの山の平均 ≈ ±" ++ jsNum a ++ "（" ++ fmtN m0 2 ++ ", " ++ fmtN m1 2 ++ "）", abs (m0 + a) < 0.15 && abs (m1 - a) < 0.15) ]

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

-- ---- 混合密度ネットワーク（MDN）：ネットの出力 3K 個 = [重みのロジット K, 平均 K, log 幅 K]
sigMin :: Double
sigMin = 0.02                                 -- ★ 幅の下限（1 つの点に幅 0 で張り付かないように）

-- 出力 → 混合の重み π（ソフトマックス、合計 1）、平均 μ、幅 σ
data Mix = Mix { mxPi, mxMu, mxSg :: [Double] }

mdnParts :: U.Vector Double -> Int -> Mix
mdnParts out k =
  let ks = [0 .. k - 1]
      m = foldl' (\a j -> maxN a (outAt out j)) (-1 / 0) ks
      e = [ exp (outAt out j - m) | j <- ks ]
      s = sumOf e
  in Mix (map (/ s) e) [ outAt out (k + j) | j <- ks ] [ sigMin + exp (clampv (outAt out (2 * k + j)) (-8) 3) | j <- ks ]

-- log Σ e^a（いちばん大きい数を先に引くので、あふれない）
logSumExp :: [Double] -> Double
logSumExp a =
  let m = foldl' (\mm v -> if v > mm then v else mm) (-1 / 0) a
  in if m == -1 / 0 then -1 / 0 else m + log (sumOf [ exp (v - m) | v <- a ])

-- ★ 負の対数尤度 −log Σ_k π_k N(y; μ_k, σ_k)（log-sum-exp で計算）と、出力についての勾配
mdnNll :: U.Vector Double -> Int -> Double -> (Double, U.Vector Double, Mix)
mdnNll out k y =
  let p = mdnParts out k
      zs = [ (y - mu) / sg | (mu, sg) <- zip (mxMu p) (mxSg p) ]
      lp = [ log pk - 0.5 * z * z - log sg - 0.5 * log (2 * pi) | (pk, z, sg) <- zip3 (mxPi p) zs (mxSg p) ]
      l = logSumExp lp
      rs = [ exp (v - l) | v <- lp ]
      gl = [ pk - r | (pk, r) <- zip (mxPi p) rs ]
      gm = [ (-r) * z / sg | (r, z, sg) <- zip3 rs zs (mxSg p) ]
      gs = [ let raw = outAt out (2 * k + j)
                 ls = clampv raw (-8) 3
             in if raw > -8 && raw < 3 then r * (1 - z * z) * exp ls / sg else 0
           | (j, r, (z, sg)) <- zip3 [0 ..] rs (zip zs (mxSg p)) ]
  in (negate l, U.fromList (gl ++ gm ++ gs), p)

mdnLossGrad :: Net -> Int -> DS -> DS -> [Int] -> (Double, Grads)
mdnLossGrad net k xs ys idx =
  let len = i2d (length idx)
      one (!loss, acc) n =
        let hs = netForward net (Seq.index xs n)
            (nll, g, _) = mdnNll (lastOr U.empty hs) k (outAt (Seq.index ys n) 0)
        in (loss + nll / len, (hs, U.map (/ len) g) : acc)
      (lossT, smp) = foldl' one (0, []) idx
  in (lossT, accumGrads net (reverse smp))

-- 平均の初期値を −1〜1 に広げておく（全部が同じ山に集まらないように）
makeMdn :: [Int] -> Int -> R Net
makeMdn sizesIn k = do
  net <- makeNet (sizesIn ++ [3 * k])
  let ls = nL net
      n = length ls
      fixB l = l { lB = U.imap (\j v -> if j >= k && j < 2 * k then (if k == 1 then 0 else -1 + (2 * i2d (j - k)) / i2d (k - 1)) else v) (lB l) }
  pure (forceNet net { nL = [ if i == n - 1 then fixB l else l | (i, l) <- zip [0 ..] ls ] })

-- 重み π で山を 1 つくじで選ぶ（rnd() を 1 回）
mdnSample :: Mix -> R Int
mdnSample p = do
  u <- rnd
  let go _ _ [] = length (mxPi p) - 1
      go i c (v : vs) = let c' = c + v in if u < c' then i else go (i + 1) c' vs
  pure (go 0 0 (mxPi p))

-- ---- 障害物をよける 2D の場（よこ x ∈ [−0.5, 0.5]、たて y ∈ [0, 1]）。ロボットは一定の速さで、向き φ（0 = まっすぐ上）に進む
obX, obY, obR, goalY, spd, phiMax :: Double
obX = 0
obY = 0.5
obR = 0.15
goalY = 1
spd = 0.012
phiMax = 1.3

-- 場の中のロボット：位置と、ぶつかったか
data FP = FP { fpX, fpY :: !Double, fpHit :: !Bool }

-- ★ お手本（ポテンシャル場の計画）：ゴールに引かれ、障害物に押し返され、障害物のまわりを side（+1 右回り / −1 左回り）に回る流れ
fieldPhi :: Double -> Double -> Double -> Double
fieldPhi x y side =
  let ax0 = negate x * 0.8
      ay0 = goalY + 0.2 - y
      al = orOne (hypot ax0 ay0)
      ax = ax0 / al
      ay = ay0 / al
      dx = x - obX
      dy = y - obY
      d = let h = hypot dx dy in if h == 0 || isNaN h then 1e-9 else h
      nx = dx / d
      ny = dy / d
      reach = 0.12
      q = (obR + reach - d) / reach
      w = if d < obR + reach then q * q else 0
      fx = ax + w * (1.2 * nx + 2.5 * side * negate ny)
      fy = ay + w * (1.2 * ny + 2.5 * side * nx)
  in clampv (atan2 fx fy) (-phiMax) phiMax

orOne :: Double -> Double                     -- JavaScript の「v || 1」（0 か NaN なら 1）
orOne v = if v == 0 || isNaN v then 1 else v

fieldStep :: FP -> Double -> FP
fieldStep p phi =
  let x = clampv (fpX p + spd * sin phi) (-0.5) 0.5
      y = fpY p + spd * cos phi
  in FP x y (fpHit p || hypot (x - obX) (y - obY) < obR)

-- 方策 pol（場所 → 向き φ）で、障害物にぶつかるか上に着くまで走らせる。(道すじ, ぶつかったか, 着いたか)
fieldRun :: (FP -> Double) -> Double -> Int -> ([(Double, Double)], Bool, Bool)
fieldRun pol x0 maxT = go 0 (FP x0 0 False) [(x0, 0)]
  where
    go !t p acc
      | t < maxT && fpY p < goalY && not (fpHit p) = let p' = fieldStep p (pol p) in go (t + 1) p' ((fpX p', fpY p') : acc)
      | otherwise = (reverse acc, fpHit p, not (fpHit p) && fpY p >= goalY)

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
