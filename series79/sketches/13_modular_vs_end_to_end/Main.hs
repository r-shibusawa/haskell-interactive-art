-- ============================================
-- 79-13 部品に分けるか、まとめて学ぶか ─ 同じ 32 本の光線を見て走る 2 台をくらべる
-- 青 = モジュール式：知覚（光線が当たった点に、左右の道の端の 2 次式を最小二乗で当てはめる）→ 予測（端の式から外れた点 = 障害物）
--      → 計画（道のまん中の 6 m 先、障害物があればよける）→ 制御（純追従法）。途中の答えが全部見えるので、どこで失敗したかがわかる
-- オレンジ = エンドツーエンド：12 と同じ MLP（光線 → ハンドル）。コース 1 だけで、お手本（純追従法）と DAgger で学ぶ
-- 操作：1 学習したコース / 2 見たことのないコース（せまく、急）/ 3 見たことのないコース + 道の上の障害物 / スペース 学習の一時停止 / T 学習をやり直す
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
nray :: Int
nray = 32                                     -- ★ 光線（12 と同じ）

rayMax, rayFov, v13, ld13, outlier, lr13 :: Double
rayMax = 25
rayFov = pi
v13 = 8                                       -- ★ 速さ（m/s）
ld13 = 6                                      -- ★ 計画で目標にする先の距離（m）
outlier = 0.8                                 -- ★ 端の式からこれ以上はなれた点は「障害物」（m）
lr13 = 0.003

hid13, perFrame13 :: Int
hid13 = 32
perFrame13 = 6

-- コース：道と、道の上の障害物 [(x, y, 半径)]
data Course = Course { crT :: !Trk, crObs :: [(Double, Double, Double)] }

-- 走る車：車、コースアウトと障害物にぶつかった回数、軌跡、横ずれの記録、歩数
data Run = Run { rC :: !Veh, rOffs, rHits :: !Int, rTrail :: [(Double, Double)], rErrs :: [Double], rN :: !Int }

-- 知覚の答え：当たった点（車から見て x = 前、y = 左。左の端の点か、何番目の光線か、端から外れたか）と左右の端の 2 次式
data Pt = Pt { ptX, ptY :: !Double, ptLeft :: !Bool, ptK :: !Int, ptOut :: !Bool }
data Per = Per { pPts :: [Pt], pL, pR :: Maybe [Double] }

-- 計画の答え：目標の点 (tx, ty)、道のまん中の式、障害物の点の数、まん中がわかったか
data Plan = Plan { plTx, plTy :: !Double, plMid :: Double -> Double, plNObs :: !Int, plOk :: !Bool }

data World = World
  { wSel      :: !Int                         -- いまのコース（0〜2）
  , wMod, wE2e :: !Run
  , wNet      :: !Net
  , wDX, wDY  :: !DS                          -- エンドツーエンドのデータ
  , wIt       :: !Int
  , wPaused   :: !Bool
  , wLast     :: Maybe (Per, Plan)            -- モジュール式の最後の途中の答え
  , wRng      :: !Rng
  , wTest     :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "79-13 Modular vs end-to-end" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      _ <- evaluate (sum (map (tN . crT) courses))
      let w = restart13 13 world0
      _ <- evaluate (V.length (wDX w) + length (nL (wNet w)))
      pure w { wTest = selfTest }
  , skStep  = \env _ w -> pure (step env w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = let r = Run (vehNew 0 0 0 0 wbase) 0 0 [] [] 0
         in World 0 r r (Net [] 0) V.empty V.empty 0 False Nothing (rngOf 1) []

courses :: [Course]
courses = makeCourses

makeCourses :: [Course]
makeCourses =
  let a = trkMake 23 9 70 45 0.25 4
      b = trkMake 41 11 60 42 0.32 3.2
      c = trkMake 41 11 60 42 0.32 3.2
      (p0, p1, p2, _) = trkAt c 70
      (q0, q1, q2, _) = trkAt c 190
  in [ Course a [], Course b [], Course c [(p0 - sin p2 * 1.2, p1 + cos p2 * 1.2, 1.1), (q0 + sin q2 * 1.2, q1 - cos q2 * 1.2, 1.1)] ]

courseAt :: Int -> Course
courseAt i = at' courses i (headOr undefined courses)

raysOf :: Course -> Veh -> U.Vector Double
raysOf cr c = U.generate nray (\k -> rayDist (crT cr) (cX c) (cY c) (cTh c - rayFov / 2 + rayFov * i2d k / i2d (nray - 1)) rayMax (crObs cr) / rayMax)

-- ---- モジュール式
-- y = c0 + c1 x + c2 x² の最小二乗（点が 3 つ未満なら Nothing）
quadFit :: [(Double, Double)] -> Maybe [Double]
quadFit pts
  | length pts < 3 = Nothing
  | otherwise =
      let rows = [ ([1, x, x * x], y) | (x, y) <- pts ]
          a = [ [ foldl' (\s (r, _) -> s + at' r i 0 * at' r j 0) 0 rows + (if i == j then 1e-6 else 0) | j <- [0 .. 2] ] | i <- [0 .. 2 :: Int] ]
          b = [ foldl' (\s (r, y) -> s + at' r i 0 * y) 0 rows | i <- [0 .. 2] ]
      in mSolve a b

qAt :: [Double] -> Double -> Double
qAt c x = at' c 0 0 + at' c 1 0 * x + at' c 2 0 * x * x

-- 知覚：当たった点 → いちばん遠くまで届いた光線で左右に分ける → 2 次式
perceive :: U.Vector Double -> Per
perceive obs =
  let far = argMax (U.toList obs)
      pts0 = [ Pt (d * cos a) (d * sin a) (k > far) k False
             | k <- [0 .. nray - 1], outAt obs k < 0.999
             , let a = negate rayFov / 2 + rayFov * i2d k / i2d (nray - 1), let d = outAt obs k * rayMax ]
      fit1 left =
        let p = [ (ptX q, ptY q) | q <- pts0, ptLeft q == left ]
        in case quadFit p of
             Nothing -> Nothing
             Just c -> let keep = [ q | q@(x, y) <- p, abs (qAt c x - y) < outlier ]
                       in if length keep >= 3 && length keep < length p then quadFit keep else Just c   -- 外れた点を除いてもう 1 回
      l = fit1 True
      r = fit1 False
      pts = [ q { ptOut = maybe False (\c -> abs (qAt c (ptX q) - ptY q) > outlier) (if ptLeft q then l else r) } | q <- pts0 ]
  in Per pts l r

-- 計画：道のまん中の ld13 先 → 障害物の点が近ければ、空いている側へよける
plan13 :: Per -> Double -> Plan
plan13 per hwGuess =
  let mid x = case (pL per, pR per) of
        (Just l, Just r) -> (qAt l x + qAt r x) / 2
        (Just l, Nothing) -> qAt l x - hwGuess
        (Nothing, Just r) -> qAt r x + hwGuess
        _ -> 0
      ty = mid ld13
      obsPts = [ p | p <- pPts per, ptOut p, ptX p > 0, ptX p < 14, abs (ptY p - mid (ptX p)) < 2.5 ]
      shift = if null obsPts then 0 else if meanOf [ ptY p - mid (ptX p) | p <- obsPts ] > 0 then -1.6 else 1.6
  in Plan ld13 (ty + shift) mid (length obsPts) (pL per /= Nothing || pR per /= Nothing)

-- 制御：純追従法（目標の点へ円弧で）。途中の答えも返す
modularDl :: Course -> Veh -> (Double, (Per, Plan))
modularDl cr c =
  let per = perceive (raysOf cr c)
      pl = plan13 per (tHw (crT cr))
  in (ppAngle (cL c) (atan2 (plTy pl) (plTx pl)) (hypot (plTx pl) (plTy pl)), (per, pl))

-- ---- エンドツーエンド
expertDl :: Trk -> Veh -> Double
expertDl tr c = ppDl (fst (ppSteer c tr ld13))

runner :: Course -> Double -> Run
runner cr s0 = Run ((trkStart (crT cr) s0 0) { cV = v13, cTau = 0.1 }) 0 0 [] [] 0

restart13 :: Int -> World -> World
restart13 sd w =
  let (net, g) = runWith (rngOf sd) (mlpNew [nray, hid13, hid13, 1])
      cr = courseAt 0
      t = crT cr
      n = jsRound (tLen t / v13 * 60)
      go k c xs ys = if k >= n then (reverse xs, reverse ys) else
        let (r, c1) = ppSteer c t ld13
            (xs', ys') = if k `mod` 6 == 0 then (raysOf cr c1 : xs, vec [ppDl r / dmax] : ys) else (xs, ys)
        in go (k + 1) (vehStep (ppDl r) 0 (1 / 60) c1) xs' ys'
      (xl, yl) = go (0 :: Int) ((trkStart t 0 0) { cV = v13, cTau = 0.1 }) [] []
  in newRun13 w { wNet = net, wRng = g, wIt = 0, wDX = V.fromList xl, wDY = V.fromList yl }

newRun13 :: World -> World
newRun13 w = let cr = courseAt (wSel w) in w { wMod = runner cr 0, wE2e = runner cr (tLen (crT cr) / 2) }

stepRunner :: Course -> Double -> Run -> Run
stepRunner cr dl rn =
  let tr = crT cr
      c1 = vehStep dl 0 (1 / 60) (rC rn)
      q = trkNear tr (cX c1) (cY c1) (cHint c1)
      c2 = c1 { cHint = nI q }
      n = rN rn + 1
      trail = if n `mod` 3 == 0 then pushCap 120 (cX c2, cY c2) (rTrail rn) else rTrail rn
      r1 = rn { rC = c2, rErrs = pushCap 600 (abs (nEy q)) (rErrs rn), rN = n, rTrail = trail }
      hit = any (\(ox, oy, orr) -> hypot (ox - cX c2 - cos (cTh c2) * 1.35) (oy - cY c2 - sin (cTh c2) * 1.35) < orr + 1.0) (crObs cr)
  in if abs (nEy q) > tHw tr + 0.5 || hit
       then r1 { rHits = rHits r1 + (if hit then 1 else 0), rOffs = rOffs r1 + (if hit then 0 else 1)
               , rC = (trkStart tr (nS q + (if hit then 8 else 3)) 0) { cV = v13, cTau = 0.1 }, rTrail = [] }
       else r1

step :: Env -> World -> World
step env w0 =
  let fc = envFrame env
      cr = courseAt (wSel w0)
      tr = crT cr
      (w1, g1) = if not (wPaused w0) && wSel w0 == 0 && wIt w0 < 20000
                   then runWith (wRng w0) (foldlR (\w _ -> do
                          idx <- replicateR 32 (rndInt (V.length (wDX w)))
                          pure w { wNet = mlpTrain (wNet w) (wDX w) (wDY w) idx lr13, wIt = wIt w + 1 }) w0 [1 .. perFrame13])
                   else (w0, wRng w0)
      learn = wSel w1 == 0 && not (wPaused w1)
      o = raysOf cr (rC (wE2e w1))
      (xs, ys) = if learn && fc `mod` 6 == 0 && V.length (wDX w1) < 6000
                   then (V.snoc (wDX w1) o, V.snoc (wDY w1) (vec [expertDl tr (rC (wE2e w1)) / dmax])) else (wDX w1, wDY w1)
      dlE = clampv (outAt (mlpOut (wNet w1) o) 0) (-1) 1 * dmax
      e2e = stepRunner cr dlE (wE2e w1)
      (dlM, lp) = modularDl cr (rC (wMod w1))
      md = stepRunner cr dlM (wMod w1)
  in w1 { wRng = g1, wDX = xs, wDY = ys, wE2e = e2e, wMod = md, wLast = Just lp }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Modules or one learned net? modular (blue) vs end-to-end (orange)"
      ("1 trained course   2 unseen course   3 unseen course + obstacles (now " ++ show (wSel w + 1) ++ ")   Space pause training"
       ++ (if wPaused w then " (paused)" else "") ++ "   T restart training")
  , drawTrk tr vw
  , Color (col tailr) (Pictures [ circleAt (wX vw ox') (wY vw oy') (f2 (2 * orr * vsc vw)) | (ox', oy', orr) <- crObs cr ])
  , wPath vw (rTrail (wMod w)) headc 2 150
  , wPath vw (rTrail (wE2e w)) orng 2 150
  , drawVeh vw (rC (wMod w)) headc False
  , drawVeh vw (rC (wE2e w)) orng False
  -- ---- 右：モジュール式の頭の中（車から見た図：上 = 前）
  , panelBox bx by bw bh
  , note "Inside the modular driver (seen from the car)" (bx + 10) (by + 20) ink 14
  , case wLast w of
      Nothing -> Blank
      Just (per, pl) -> insetDraw bx (by + 26) bw (bh - 26) $ Pictures
        [ Pictures [ Pictures [ Color (colA 50 headc) (Line [(ox, oy), toS (ptX p) (ptY p)])
                              , Color (col (if ptOut p then tailr else if ptLeft p then laney else mint)) (uncurry circleAt (toS (ptX p) (ptY p)) 7) ]
                   | p <- pPts per ]
        , Pictures [ case mc of
                       Just c -> Color (col cc) (polyline 2 [ toS px (qAt c px) | k <- [0 .. 24 :: Int], let px = i2d k ])
                       Nothing -> Blank
                   | (mc, cc) <- [(pL per, laney), (pR per, mint)] ]
        , Color (colA 120 ink) (dashPath 1.5 5 5 [ toS px (plMid pl px) | k <- [0 .. 20 :: Int], let px = i2d k ])
        , Color (col headc) (uncurry circleAt (toS (plTx pl) (plTy pl)) 12)
        , Color (col ink) (rectTL (ox - 5) (oy - 9) 10 18) ]
  , case wLast w of
      Nothing -> Blank
      Just (per, pl) ->
        let items = [ ("sense: left edge", if pL per /= Nothing then "OK" else "not seen", pL per /= Nothing)
                    , ("sense: right edge", if pR per /= Nothing then "OK" else "not seen", pR per /= Nothing)
                    , ("predict: obstacle pts", show (plNObs pl) ++ (if plNObs pl > 0 then " -> avoid" else ""), True)
                    , ("plan: target point", if plOk pl then fmtN (plTx pl) 0 ++ " m ahead, left " ++ fmtN (plTy pl) 1 ++ " m" else "middle unknown", plOk pl) ]
        in Pictures [ Pictures [note a x (ty0 + i2f i * 20) dimc 14, note b (x + 200) (ty0 + i2f i * 20) (if ok then mint else tailr) 14] | (i, (a, b, ok)) <- zip [0 :: Int ..] items ]
  , Pictures [ Pictures [ note nm x ty c 14
                        , note ("off road " ++ show (rOffs r) ++ "   hits " ++ show (rHits r) ++ "   mean lateral error " ++ fmtN (meanOf (rErrs r)) 2 ++ " m") x (ty + 20) ink 14 ]
             | (i, (r, nm, c)) <- zip [0 :: Int ..] [ (wMod w, "modular", headc)
                                                    , (wE2e w, "end-to-end (training steps " ++ show (wIt w) ++ ", data " ++ show (V.length (wDX w)) ++ " pairs)", orng) ]
             , let ty = ty1 + 46 * i2f i ]
  , note (if wSel w == 0 then "Course 1: end-to-end learns here (DAgger)" else "Course " ++ show (wSel w + 1) ++ ": end-to-end does not learn (unseen)") x (ty1 + 96) (if wSel w == 0 then dimc else orng) 14
  , note "Dots: yellow / green = left / right edge," x (ty1 + 116) dimc 14
  , note "red = off the edge (obstacle), blue = target" x (ty1 + 136) dimc 14
  , drawSelfTest env (wTest w) ]
  where
    cr = courseAt (wSel w)
    tr = crT cr
    vw = fitView tr 20 92 (realToFrac (envW env) - 500) (realToFrac (envH env) - 100)
    x = envW env - 460
    bx = x + 10
    by = 100
    bw = 420
    bh = 300
    s2 = 10
    ox = bx + bw / 2
    oy = by + bh - 20
    toS px py = (ox - f2 py * s2, oy - f2 px * s2)
    ty0 = by + bh + 24
    ty1 = ty0 + 96

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (SpecialKey KeySpace) Down _ _ -> pure w { wPaused = not (wPaused w) }
  EventKey (Char c) Down _ _
    | c `elem` "123" -> pure (newRun13 w { wSel = fromEnum c - fromEnum '1' })
    | c == 't' || c == 'T' -> pure (restart13 (13 + envFrame env) w)
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. コース 1 で 20 秒ほど学ばせてから 2 を押そう。どちらがよく走る？ 3 では？
-- 2. モジュール式が失敗したとき、右の図のどこ（知覚・予測・計画）がおかしくなっている？
-- 3. エンドツーエンドが失敗したとき、なぜ失敗したか説明できる？（途中の答えがない）
-- 4. outlier を 0.3 にすると、障害物でない点まで障害物になる？ モジュール式の弱点はどこ？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let pts = [ (x, 0.5 + 0.1 * x + 0.02 * x * x) | x <- takeWhile (< 20) (iterate (+ 1.5) 1) ]
      qc = quadFit pts
      cs = makeCourses
      run cr n = foldl' (\r _ -> stepRunner cr (fst (modularDl cr (rC r))) r) (runner cr 0) [1 .. n :: Int]
      r1 = run (at' cs 0 undefined) 1200
      r2 = run (at' cs 1 undefined) 1200
      r3 = run (at' cs 2 undefined) 2400
      cr0 = at' cs 0 undefined
      t = crT cr0
      collect k c xs ys = if k >= (1800 :: Int) then (V.fromList (reverse xs), V.fromList (reverse ys)) else
        let (r, c1) = ppSteer c t ld13
            (xs', ys') = if k `mod` 6 == 0 then (raysOf cr0 c1 : xs, vec [ppDl r / dmax] : ys) else (xs, ys)
        in collect (k + 1) (vehStep (ppDl r) 0 (1 / 60) c1) xs' ys'
      (ex, ey) = collect 0 ((trkStart t 0 0) { cV = v13, cTau = 0.1 }) [] []
      (l0, l1) = withSeed 1313 $ do
        nb <- mlpNew [nray, hid13, hid13, 1]
        nb2 <- foldlR (\n _ -> do { idx <- replicateR 32 (rndInt (V.length ex)); pure (mlpTrain n ex ey idx lr13) }) nb [1 .. 150 :: Int]
        pure (mlpLoss nb ex ey, mlpLoss nb2 ex ey)
      per = perceive (raysOf cr0 (trkStart t 30 0))
  in [ ("知覚：放物線の上の点から 2 次式の係数（0.5, 0.1, 0.02）が戻る", maybe False (\c -> near (at' c 0 0) 0.5 1e-4 && near (at' c 1 0) 0.1 1e-5 && near (at' c 2 0) 0.02 1e-6) qc)
     , ("モジュール式は学習なしで、コース 1 とコース 2 をそれぞれ 20 秒、はみ出さずに走る", rOffs r1 == 0 && rOffs r2 == 0)
     , ("コース 3 の障害物を、40 秒でぶつからずによける", rHits r3 == 0 && rOffs r3 == 0)
     , ("エンドツーエンド：お手本のデータで 150 回学ぶと損失が下がる", l1 < l0)
     , ("途中の答えの形：左右の端は 3 つの係数、点は 32 個以下", maybe True ((== 3) . length) (pL per) && maybe True ((== 3) . length) (pR per) && length (pPts per) <= nray) ]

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

-- ---- 種つきの閉じたコース：まわりに置いた点をカトマル・ロム曲線（3 次の補間）でなめらかにつなぎ、0.5 m ごとの点に並べ直す
-- Trk { 点の数 n, 間隔 ds, 一周の長さ len, 道の半分の幅 hw, 点 px py, 向き ang, 曲率 kap（1/半径、左に曲がると +）, 道の地図 }
data Trk = Trk { tN :: !Int, tDs, tLen, tHw :: !Double, tPx, tPy, tAng, tKap :: !(U.Vector Double), tMask :: !Mask }

-- 道の地図（0.5 m の升目。道の上なら True）
data Mask = Mask { mkM :: !(U.Vector Bool), mkGx, mkGy :: !Int, mkX0, mkY0, mkRes :: !Double }

trkMake :: Int -> Int -> Double -> Double -> Double -> Double -> Trk
trkMake seed nCtrl rx ry amp hw =
  let cp = withSeed seed (mapM (\i -> do
             u <- rnd
             let a = 2 * pi * i2d i / i2d nCtrl
                 r = 1 + amp * (u * 2 - 1)
             pure (rx * r * cos a, ry * r * sin a)) [0 .. nCtrl - 1])
  in trkFromCtrl cp hw

trkFromCtrl :: [(Double, Double)] -> Double -> Trk
trkFromCtrl cpl hw0 =
  let cp = V.fromList cpl
      m = V.length cp
      sub = 40 :: Int
      cpAt i = cp V.! (((i `mod` m) + m) `mod` m)
      dense = U.fromList
        [ (f a0 b0 c0 d0, f a1 b1 c1 d1)
        | i <- [0 .. m - 1], k <- [0 .. sub - 1]
        , let (a0, a1) = cpAt (i - 1); (b0, b1) = cpAt i; (c0, c1) = cpAt (i + 1); (d0, d1) = cpAt (i + 2)
              t = i2d k / i2d sub; t2 = t * t; t3 = t2 * t
              f a b c d = 0.5 * (2 * b + (negate a + c) * t + (2 * a - 5 * b + 4 * c - d) * t2 + (negate a + 3 * b - 3 * c + d) * t3) ]
      nd = U.length dense
      cum = U.scanl' (+) 0 (U.generate nd (\i -> let (ax, ay) = dense U.! i; (bx, by) = dense U.! ((i + 1) `mod` nd) in hypot (bx - ax) (by - ay)))
      total = cum U.! nd
      n = max 8 (jsRound (total / 0.5))
      ds = total / i2d n
      pts = U.fromList (go 0 0)
        where go i j = if i >= n then [] else
                let s = i2d i * ds
                    j' = adv j s
                    (ax, ay) = dense U.! j'
                    (bx, by) = dense U.! ((j' + 1) `mod` nd)
                    u = (s - cum U.! j') / max 1e-9 (cum U.! (j' + 1) - cum U.! j')
                in (ax + (bx - ax) * u, ay + (by - ay) * u) : go (i + 1) j'
              adv j s = if j < nd - 1 && cum U.! (j + 1) < s then adv (j + 1) s else j
      px = U.map fst pts
      py = U.map snd pts
      ang = U.generate n (\i -> let a = (i - 1 + n) `mod` n; b = (i + 1) `mod` n in atan2 (py U.! b - py U.! a) (px U.! b - px U.! a))
      kap = U.generate n (\i -> let a = (i - 1 + n) `mod` n; b = (i + 1) `mod` n in wrapAng (ang U.! b - ang U.! a) / (2 * ds))
      hw = if hw0 == 0 then 4 else hw0
  in Trk n ds total hw px py ang kap (trkBuildMask n px py hw)

trkBuildMask :: Int -> U.Vector Double -> U.Vector Double -> Double -> Mask
trkBuildMask n px py hw =
  let x0 = U.foldl' min (1 / 0) px
      x1 = U.foldl' max (-1 / 0) px
      y0 = U.foldl' min (1 / 0) py
      y1 = U.foldl' max (-1 / 0) py
      res = 0.5
      pad = hw + 30
      gx = ceilI ((x1 - x0 + 2 * pad) / res)
      gy = ceilI ((y1 - y0 + 2 * pad) / res)
      r = ceilI (hw / res)
      m = U.create $ do
        mv <- UM.replicate (gx * gy) False
        forM_ [0 .. n - 1] $ \i -> do
          let cx = jsRound ((px U.! i - x0 + pad) / res)
              cy = jsRound ((py U.! i - y0 + pad) / res)
          forM_ [negate r .. r] $ \dy -> forM_ [negate r .. r] $ \dx ->
            when (i2d (dx * dx + dy * dy) * res * res <= hw * hw) $ do
              let xx = cx + dx
                  yy = cy + dy
              when (xx >= 0 && yy >= 0 && xx < gx && yy < gy) $ UM.unsafeWrite mv (yy * gx + xx) True
        pure mv
  in Mask m gx gy (x0 - pad) (y0 - pad) res

trkIdx :: Trk -> Int -> Int
trkIdx tr i = ((i `rem` tN tr) + tN tr) `rem` tN tr

-- いちばん近い中心線の点 i、左を + とした横ずれ ey、道に沿った距離 s、その点の向きと曲率
data Near = Near { nI :: !Int, nEy, nS, nAng, nKap :: !Double }

-- hint（−1 = 知らない）があればその近くだけさがす
trkNear :: Trk -> Double -> Double -> Int -> Near
trkNear tr x y hint =
  let n = tN tr
      px = tPx tr
      py = tPy tr
      dist i = let dx = U.unsafeIndex px i - x; dy = U.unsafeIndex py i - y in dx * dx + dy * dy
      scan is = foldl' (\(bi, bd) i -> let d = dist i in if d < bd then (i, d) else (bi, bd)) (0, 1 / 0) is
      okHint = hint >= 0 && hint < n
      (b1, d1) = if okHint then scan [ (hint + k + n) `rem` n | k <- [-60 .. 60] ] else (0, 1 / 0)
      (best, _) = if not okHint || not (d1 <= 36) then scan [0 .. n - 1] else (b1, d1)
      a = tAng tr U.! best
      ex = x - px U.! best
      ey' = y - py U.! best
  in Near best (negate ex * sin a + ey' * cos a) (i2d best * tDs tr + (ex * cos a + ey' * sin a)) a (tKap tr U.! best)

-- 道に沿った距離 s の点（間を直線で補う）→ (x, y, 向き, 曲率)
trkAt :: Trk -> Double -> (Double, Double, Double, Double)
trkAt tr s0 =
  let l = tLen tr
      s = jsMod (jsMod s0 l + l) l
      f = s / tDs tr
      i = floorI f `mod` tN tr
      j = (i + 1) `mod` tN tr
      u = f - i2d (floorI f)
      g v = (v U.! i, v U.! j)
      (xi, xj) = g (tPx tr)
      (yi, yj) = g (tPy tr)
      (ai, aj) = g (tAng tr)
      (ki, kj) = g (tKap tr)
  in if not (isFin s) then (xi, yi, ai, ki) else (xi + (xj - xi) * u, yi + (yj - yi) * u, ai + wrapAng (aj - ai) * u, ki + (kj - ki) * u)

-- 道に沿った距離 s0、左へ ey ずらした位置に、道の向きで止まった車
trkStart :: Trk -> Double -> Double -> Veh
trkStart tr s0 ey = let (x, y, a, _) = trkAt tr s0 in vehNew (x - sin a * ey) (y + cos a * ey) a 0 wbase

-- (x, y) は道の上？
trkOnRoad :: Trk -> Double -> Double -> Bool
trkOnRoad tr x y =
  let k = tMask tr
      xx = jsRound ((x - mkX0 k) / mkRes k)
      yy = jsRound ((y - mkY0 k) / mkRes k)
  in xx >= 0 && yy >= 0 && xx < mkGx k && yy < mkGy k && U.unsafeIndex (mkM k) (yy * mkGx k + xx)

-- (x, y) から向き a へ、道の外か障害物（obs = [(x, y, 半径)]）に当たるまでの距離（最大 maxR）
rayDist :: Trk -> Double -> Double -> Double -> Double -> [(Double, Double, Double)] -> Double
rayDist tr x y a maxR obs = go 0.25
  where
    c = cos a
    s = sin a
    go d
      | d > maxR = maxR
      | otherwise =
          let px = x + c * d
              py = y + s * d
          in if not (trkOnRoad tr px py) then d
             else if any (\(ox, oy, orr) -> (px - ox) * (px - ox) + (py - oy) * (py - oy) < orr * orr) obs then d
             else go (d + 0.25)

-- 中心線から左へ off ずらした点の列（i0 から i1 まで）
trkOffset :: Trk -> VW -> Double -> [Int] -> [(Float, Float)]
trkOffset tr vw off is = [ (wX vw (tPx tr U.! k - sin a * off), wY vw (tPy tr U.! k + cos a * off)) | i <- is, let k = trkIdx tr i, let a = tAng tr U.! k ]

-- 道の帯（左の端と右の端の間を四角でうめる）
roadStrip :: Trk -> VW -> Double -> [Int] -> Picture
roadStrip tr vw hw is =
  let l = trkOffset tr vw hw is
      r = trkOffset tr vw (negate hw) is
  in Pictures (zipWith4' (\a b c d -> Polygon [a, b, c, d]) l (drop 1 l) (drop 1 r) r)

-- コースを描く（灰色の道、白い端の線、黄色の点線の中心線）
drawTrk :: Trk -> VW -> Picture
drawTrk tr vw =
  let is = [0 .. tN tr]
      sc = f2 (vsc vw)
      ew = max 1 (0.15 * sc)
  in Pictures
       [ Color (col roadc) (roadStrip tr vw (tHw tr + 1 / vsc vw) is)
       , Color (col edgec) (polyline ew (trkOffset tr vw (tHw tr - 0.15) is))
       , Color (col edgec) (polyline ew (trkOffset tr vw (negate (tHw tr) + 0.15) is))
       , Color (col laney) (dashPath (max 1 (0.12 * sc)) (3 * sc) (3 * sc) (trkOffset tr vw 0 is)) ]

-- コースの一部（点 i0 の前後 span 点）だけを描く（拡大図用）
drawTrkLocal :: Trk -> VW -> Int -> Int -> Picture
drawTrkLocal tr vw i0 sp =
  let is = [i0 - sp .. i0 + sp]
      sc = f2 (vsc vw)
  in Pictures
       [ Color (col roadc) (roadStrip tr vw (tHw tr) is)
       , Color (col edgec) (polyline 2 (trkOffset tr vw (tHw tr - 0.15) is))
       , Color (col edgec) (polyline 2 (trkOffset tr vw (negate (tHw tr) + 0.15) is))
       , Color (col laney) (dashPath 2 (3 * sc) (3 * sc) (trkOffset tr vw 0 is)) ]

-- コース全体が (x, y, w, h) に入る VW
fitView :: Trk -> Double -> Double -> Double -> Double -> VW
fitView tr x y w h =
  let x0 = U.foldl' min (1 / 0) (tPx tr)
      x1 = U.foldl' max (-1 / 0) (tPx tr)
      y0 = U.foldl' min (1 / 0) (tPy tr)
      y1 = U.foldl' max (-1 / 0) (tPy tr)
      m = tHw tr + 2
      sc = min (w / (x1 - x0 + 2 * m)) (h / (y1 - y0 + 2 * m))
  in VW (i2d (jsRound (x + w / 2 - sc * (x0 + x1) / 2))) (i2d (jsRound (y + h / 2 + sc * (y0 + y1) / 2))) sc

-- ---- 道に沿って走る制御：純追従法（先読みの点へ円弧で向かう）とスタンレー法（前輪の横ずれと向きのずれ）
-- 後ろの車軸と目標の点を通る円弧の曲率 2 sin α / ld → δ = atan(L × 曲率)
ppAngle :: Double -> Double -> Double -> Double
ppAngle l alpha ld = atan (2 * l * sin alpha / max 0.1 ld)

-- 純追従法の答え：前輪の角度 dl、目標の点 (tx, ty)、α、横ずれ ey、いちばん近い点
data PP = PP { ppDl, ppTx, ppTy, ppAlpha, ppEy :: !Double, ppNear :: !Near }

-- 純追従法：道の上で、いま近い点から ld 先の点を目標にする（車の hint も新しくして返す）
ppSteer :: Veh -> Trk -> Double -> (PP, Veh)
ppSteer c tr ld =
  let q = trkNear tr (cX c) (cY c) (cHint c)
      (px, py, _, _) = trkAt tr (nS q + ld)
      dx = px - cX c
      dy = py - cY c
      alpha = wrapAng (atan2 dy dx - cTh c)
      d = hypot dx dy
  in (PP (clampv (ppAngle (cL c) alpha d) (negate dmax) dmax) px py alpha (nEy q) q, c { cHint = nI q })

-- ef = 前輪の横ずれ（道の左が +）、epsi = 道の向き − 車の向き
stanleyAngle :: Double -> Double -> Double -> Double -> Double -> Double
stanleyAngle epsi ef v k ks = epsi - atan (k * ef / (ks + abs v))

-- スタンレー法の答え：前輪の角度 dl、前輪の横ずれ ef、向きのずれ epsi、いちばん近い点
data Stan = Stan { stDl, stEf, stEpsi :: !Double, stNear :: !Near }

stanleySteer :: Veh -> Trk -> Double -> Double -> (Stan, Veh)
stanleySteer c tr k ks =
  let (fx, fy) = frontOf c
      q = trkNear tr fx fy (cHintF c)
      epsi = wrapAng (nAng q - cTh c)
  in (Stan (clampv (stanleyAngle epsi (nEy q) (cV c) k ks) (negate dmax) dmax) (nEy q) epsi q, c { cHintF = nI q })

-- ---- 小さな行列の道具（リストのリスト）。カルマンフィルタと最小二乗で使う
type Mat = [[Double]]

mZeros :: Int -> Int -> Mat
mZeros n m = replicate n (replicate m 0)

mEye :: Int -> Mat
mEye n = [ [ if i == j then 1 else 0 | j <- [0 .. n - 1] ] | i <- [0 .. n - 1] ]

-- C = A B（p5.js 版と同じ順に足す。A の 0 は飛ばす）
mMul :: Mat -> Mat -> Mat
mMul a b =
  let m = length (headOr [] b)
      bv = V.fromList (map U.fromList b)
  in [ U.toList (foldl' (\acc (t, at) -> if at == 0 then acc else U.zipWith (\cv bvv -> cv + at * bvv) acc (bv V.! t)) (U.replicate m 0) (zip [0 .. V.length bv - 1] row)) | row <- a ]

mT :: Mat -> Mat
mT a = if null a then [] else [ map (\r -> at' r j 0) a | j <- [0 .. length (headOr [] a) - 1] ]

-- A + s B
mAdd :: Mat -> Mat -> Double -> Mat
mAdd a b s = zipWith (zipWith (\v w -> v + s * w)) a b

mVec :: Mat -> [Double] -> [Double]
mVec a x = [ foldl' (\acc (v, xj) -> acc + v * xj) 0 (zip r x) | r <- a ]

-- A x = b をガウスの消去法（行の入れかえつき）で解く。b は行列（列がいくつも）。解けなければ Nothing
mSolveM :: Mat -> Mat -> Maybe Mat
mSolveM a b = runST $ do
  let n = length a
      rows = zipWith (++) a b
      w = length (headOr [] rows)
  mm <- UM.replicate (n * w) 0
  forM_ (zip [0 ..] rows) $ \(i, r) -> forM_ (zip [0 ..] r) $ \(j, v) -> UM.unsafeWrite mm (i * w + j) v
  let rd i j = UM.unsafeRead mm (i * w + j)
      colLoop c
        | c >= n = pure True
        | otherwise = do
            let pick p r = if r >= n then pure p else do
                  vr <- rd r c
                  vp <- rd p c
                  pick (if abs vr > abs vp then r else p) (r + 1)
            p <- pick c (c + 1)
            vp <- rd p c
            if abs vp < 1e-12 || isNaN vp then pure False else do
              when (p /= c) $ forM_ [0 .. w - 1] $ \j -> do
                x1 <- rd c j
                x2 <- rd p j
                UM.unsafeWrite mm (c * w + j) x2
                UM.unsafeWrite mm (p * w + j) x1
              forM_ [0 .. n - 1] $ \r -> when (r /= c) $ do
                rc <- rd r c
                cc <- rd c c
                let f = rc / cc
                when (f /= 0) $ forM_ [c .. w - 1] $ \j -> do
                  cj <- rd c j
                  rj <- rd r j
                  UM.unsafeWrite mm (r * w + j) (rj - f * cj)
              colLoop (c + 1)
  ok <- colLoop 0
  if not ok then pure Nothing else do
    xs <- mapM (\i -> do
      d <- rd i i
      mapM (\j -> fmap (/ d) (rd i j)) [n .. w - 1]) [0 .. n - 1]
    pure (Just xs)

-- b が数の列のとき
mSolve :: Mat -> [Double] -> Maybe [Double]
mSolve a b = fmap (map (headOr 0)) (mSolveM a (map (: []) b))

mInv :: Mat -> Maybe Mat
mInv a = mSolveM a (mEye (length a))

mSym :: Mat -> Mat                            -- 丸めの誤差で崩れた対称性を戻す
mSym a = let t = mT a in zipWith (zipWith (\v w -> 0.5 * (v + w))) a t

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
