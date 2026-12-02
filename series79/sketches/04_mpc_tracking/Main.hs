-- ============================================
-- 79-04 先を見て制御する ─ モデル予測制御（MPC）。道の曲がり方（曲率）を数秒先まで読み、横ずれ ey と向きのずれ eψ の予測から
-- 「これからのハンドルの列」を、ずれ・ハンドルの変化の 2 乗の和が最小になるように選ぶ（最小二乗 → 連立方程式 1 回）
--   ey(k+1) = ey + v dt eψ + v² dt²/2 (u − κ)、eψ(k+1) = eψ + v dt (u − κ)　（u = tan δ / L = 車が描く曲率、κ = 道の曲率）
-- ハンドルの角度の制限は、射影勾配法（はみ出したら箱の中に戻す、をくり返す）で守る。最初の 1 つだけ使い、次のコマで解き直す
-- 緑 = MPC、黄 = 純追従法（01）。急なカーブの手前で、MPC は早めに曲がり始める（ランダムに試す MPC はシリーズ 76 の 04）
-- 操作：↑↓ 先を読む歩数 N / ← → 速さ / C ハンドルの角度の制限を厳しく ⇔ ふつう / P 純追従法の車を表示 / R 最初から
-- ============================================
{-# LANGUAGE BangPatterns #-}
{-# OPTIONS_GHC -O2 #-}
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

dtm, qy, qpsi, ru, rd, dmaxTight :: Double
dtm = 0.1                                     -- ★ 予測の 1 歩（s）
qy = 1                                        -- ★ 重み：横ずれ
qpsi = 3                                      -- ★ 重み：向きのずれ
ru = 0.5                                      -- ★ 重み：道の曲率との差
rd = 300                                      -- ★ 重み：ハンドルの変化（なめらかさ）
dmaxTight = 0.25                              -- ★ C で使う厳しいハンドルの制限（rad）

nList :: [Int]
nList = [3, 5, 10, 20, 30]                    -- ★ 先を読む歩数（× 0.1 s）

-- MPC の問題：H（N × N、行ごとに並べた配列）、g、道の曲率、いまのずれ x0 = (ey, eψ)、速さ、道の上の位置、前のハンドル
data MP = MP { mpN :: !Int, mpH :: !(U.Vector Double), mpG, mpKap :: [Double], mpX0 :: (Double, Double), mpV, mpS0, mpUPrev :: !Double }

-- 解いた結果：問題、使う列 u、制限なしの答え uc、上限、いまの横ずれ
data Plan = Plan { plP :: MP, plU, plUc :: [Double], plUmax, plEy :: !Double }

data World = World
  { wTrk           :: !Trk
  , wMpc, wPp      :: !Veh
  , wNSel          :: !Int
  , wV             :: !Double
  , wTight, wShowPP :: !Bool
  , wPlan          :: Maybe Plan
  , wHist          :: [(Double, Double)]      -- (MPC の横ずれ, 純追従法の横ずれ)
  , wTrailM, wTrailP :: [(Double, Double)]
  , wTest          :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "79-04 Model predictive control" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      let !w = world0 { wTest = selfTest }
      pure w
  , skStep  = \env _ w -> pure (step env w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = restart4 (World (trkMake 7 9 70 45 0.3 4) (vehNew 0 0 0 0 wbase) (vehNew 0 0 0 0 wbase) 3 10 False True Nothing [] [] [] [])

restart4 :: World -> World
restart4 w =
  let c = (trkStart (wTrk w) 0 1.0) { cV = wV w, cTau = 0.1 }
  in w { wMpc = c, wPp = c, wHist = [], wTrailM = [], wTrailP = [], wPlan = Nothing }

-- ---- MPC の行列を作る：予測 x = c + Γ u（x = [ey1, eψ1, ey2, eψ2, …]）
mpcBuild :: (Double, Double) -> [Double] -> Double -> Double -> MP
mpcBuild x0@(ey0, ep0) kapL v uPrev =
  let kap = U.fromList kapL
      n = U.length kap
      a = v * dtm
      b = v * v * dtm * dtm / 2
      -- u = 0 のときの予測
      cv = U.fromList (predict0 ey0 ep0 0)
      predict0 ey ep k = if k >= n then [] else
        let ey' = ey + a * ep - b * kap U.! k
            ep' = ep - a * kap U.! k
        in ey' : ep' : predict0 ey' ep' (k + 1)
      -- u_j を 1 増やしたときの影響：G(r, j) は gm U.! (r * n + j)
      gm = U.create $ do
        m <- UM.replicate (2 * n * n) 0
        forM_ [0 .. n - 1] $ \j ->
          let go !k !gyv = when (k < n) $ do
                UM.unsafeWrite m ((2 * k) * n + j) gyv
                UM.unsafeWrite m ((2 * k + 1) * n + j) a
                go (k + 1) (gyv + a * a)
          in go j b
        pure m
      q r = if even r then qy else qpsi
      gAt r j = U.unsafeIndex gm (r * n + j)
      h0 = U.generate (n * n) (\ij -> let (i, j) = ij `divMod` n
                                          go !s !r = if r >= 2 * n then s else go (s + gAt r i * q r * gAt r j) (r + 1)
                                      in go 0 0)
      g0 = [ let go !s !r = if r >= 2 * n then s else go (s + gAt r i * q r * U.unsafeIndex cv r) (r + 1)
             in go 0 0 - ru * kap U.! i | i <- [0 .. n - 1] ]
      -- なめらかさの項
      h1 = U.modify (\m -> forM_ [0 .. n - 1] $ \i -> do
             UM.modify m (+ (ru + rd * (if i + 1 < n then 2 else 1))) (i * n + i)
             when (i + 1 < n) $ do
               UM.modify m (subtract rd) (i * n + i + 1)
               UM.modify m (subtract rd) ((i + 1) * n + i)) h0
      g1 = case g0 of
             (x : xs) -> (x - rd * uPrev) : xs
             [] -> []
  in MP n h1 g1 kapL x0 v 0 uPrev

-- H x（p5.js 版の mVec と同じ順に足す）
hVec :: MP -> [Double] -> [Double]
hVec p x = let n = mpN p
               xv = U.fromList x
           in [ let go !s !j = if j >= n then s else go (s + U.unsafeIndex (mpH p) (i * n + j) * U.unsafeIndex xv j) (j + 1) in go 0 0 | i <- [0 .. n - 1] ]

-- 予測を 1 歩ずつたどって測る損失（式とは別の計算で確かめる用）
mpcCost :: MP -> [Double] -> Double
mpcCost p u =
  let a = mpV p * dtm
      b = a * a / 2
      (ey0, ep0) = mpX0 p
      one (ey, ep, jj, prev) (uk, kk) =
        let ey' = ey + a * ep + b * (uk - kk)
            ep' = ep + a * (uk - kk)
            d = uk - kk
            e = uk - prev
        in (ey', ep', jj + (qy * ey' * ey' + qpsi * ep' * ep' + ru * (d * d) + rd * (e * e)), uk)
      (_, _, j, _) = foldl' one (ey0, ep0, 0, mpUPrev p) (zip u (mpKap p))
  in j / 2

-- 制限なし：H u = −g を解く（最小二乗の答え）
mpcClosed :: MP -> Maybe [Double]
mpcClosed p = let n = mpN p in mSolve [ [ mpH p U.! (i * n + j) | j <- [0 .. n - 1] ] | i <- [0 .. n - 1] ] (map negate (mpG p))

-- 制限つき：加速つきの射影勾配法（FISTA）。歩幅は 1 / H のいちばん大きい固有値
mpcBox :: MP -> Double -> Int -> Maybe [Double] -> [Double]
mpcBox p umax iters u0 =
  let n = mpN p
      power (w, _) _ = let z = hVec p w
                           nn = hypotJs z
                       in (map (\x -> x / (if nn == 0 || isNaN nn then 1 else nn)) z, nn)
      (_, lam) = foldl' power (replicate n 1, 1) [1 .. 30 :: Int]
      uI = map (\x -> clampv x (negate umax) umax) (maybe (replicate n 0) id u0)
      it (u, y, t) _ =
        let gr = zipWith (+) (hVec p y) (mpG p)
            un = zipWith (\x gi -> clampv (x - gi / lam) (negate umax) umax) y gr
            tn = (1 + sqrt (1 + 4 * t * t)) / 2
            y' = zipWith (\x ui -> x + (t - 1) / tn * (x - ui)) un u
        in forceL un `seq` forceL y' `seq` (un, y', tn)
      (uF, _, _) = foldl' it (uI, uI, 1) [1 .. iters]
  in uF

forceL :: [Double] -> ()
forceL = foldl' (\_ x -> x `seq` ()) ()

-- Math.hypot(a, b, c, …)（JavaScript エンジンと同じ計算：最大で割ってから、誤差を補いながら足す）
hypotJs :: [Double] -> Double
hypotJs xs
  | any isInfinite xs = 1 / 0
  | any isNaN xs = 0 / 0
  | mx == 0 = 0
  | otherwise = sqrt s * mx
  where
    mx = foldl' (\m v -> let a = abs v in if a > m then a else m) 0 xs
    (s, _) = foldl' (\(sm, c) v -> let nv = abs v / mx
                                       su = nv * nv - c
                                       pp = sm + su
                                   in (pp, (pp - sm) - su)) (0, 0) xs

-- いまの車から問題を作って解く（車の hint も新しくして返す）
mpcPlan :: Veh -> Trk -> Int -> Double -> (Plan, Veh)
mpcPlan c tr n dm =
  let q = trkNear tr (cX c) (cY c) (cHint c)
      kap = [ let (_, _, _, k') = trkAt tr (nS q + cV c * dtm * (i2d k + 0.5)) in k' | k <- [0 .. n - 1] ]
      x0 = (nEy q, wrapAng (cTh c - nAng q))
      p = (mpcBuild x0 kap (cV c) (tan (cDl c) / cL c)) { mpS0 = nS q }
      umax = tan dm / cL c
      uc = maybe (replicate n 0) id (mpcClosed p)
      u = if all (\x -> abs x <= umax) uc then uc else mpcBox p umax 150 (Just uc)
  in (Plan p u uc umax (nEy q), c { cHint = nI q })

step :: Env -> World -> World
step env w =
  let tr = wTrk w
      dm = if wTight w then dmaxTight else dmax
      n = at' nList (wNSel w) 20
      m0 = (wMpc w) { cV = wV w }
      p0 = (wPp w) { cV = wV w }
      (pl, m1) = mpcPlan m0 tr n dm
      m2 = vehStep (clampv (atan (cL m1 * headOr 0 (plU pl))) (negate dm) dm) 0 (1 / 60) m1
      (r, p1) = ppSteer p0 tr 6
      p2 = vehStep (clampv (ppDl r) (negate dm) dm) 0 (1 / 60) p1
      hist = pushCap 600 (plEy pl, ppEy r) (wHist w)
      (tm, tp) = if envFrame env `mod` 3 == 0 then (pushCap 150 (cX m2, cY m2) (wTrailM w), pushCap 150 (cX p2, cY p2) (wTrailP w)) else (wTrailM w, wTrailP w)
      back c = let q = trkNear tr (cX c) (cY c) (cHint c)
               in if abs (nEy q) > tHw tr + 2 then (trkStart tr (nS q + 5) 0) { cV = wV w, cTau = 0.1 } else c
  in w { wMpc = back m2, wPp = back p2, wPlan = Just pl, wHist = hist, wTrailM = tm, wTrailP = tp }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Look ahead and control: model predictive control (MPC)"
      ("^v steps to look ahead (now " ++ show n ++ " = " ++ fmtN (i2d n * dtm) 1 ++ " s)   <- -> speed (now " ++ jsNum (wV w) ++ " m/s)   C steering limit (now "
       ++ fmtN (toDeg dm) 0 ++ " deg)   P pure-pursuit car " ++ (if wShowPP w then "shown" else "hidden") ++ "   R restart")
  , drawTrk tr vw
  , if wShowPP w then Pictures [wPath vw (wTrailP w) laney 2 140, drawVeh vw (wPp w) laney False] else Blank
  , wPath vw (wTrailM w) mint 2 140
  , case wPlan w of
      Nothing -> Blank
      Just pl -> let pts = predicted pl
                 in Pictures [ wPath vw ((cX (wMpc w), cY (wMpc w)) : pts) tailr 3 255
                             , Color (col tailr) (Pictures [ circleAt (wX vw x) (wY vw y) 5 | (x, y) <- pts ]) ]
  , drawVeh vw (wMpc w) mint False
  -- ---- 右：これからの曲率（道）と、MPC が選んだハンドルの列
  , plotAxes g "steps ahead (x 0.1 s)" "curvature (1/m): white road, red MPC" [0, i2d n] [-0.4, 0, 0.4]
  , case wPlan w of
      Nothing -> Blank
      Just pl -> let p = plP pl
                     clipped = any (\x -> abs x > plUmax pl + 1e-12) (plUc pl)
                 in Pictures
                      [ Color (col ink) (polyline 2 [ (gX g (i2d k + 0.5), gY g kk) | (k, kk) <- zip [0 :: Int ..] (take n (mpKap p)) ])
                      , Color (col tailr) (polyline 2.5 [ (gX g (i2d k + 0.5), gY g uk) | (k, uk) <- zip [0 :: Int ..] (take n (plU pl)) ])
                      , Color (col orng) (Pictures [ dashPath 1 4 4 [(gx g, gY g v), (gx g + gw g, gY g v)] | v <- [plUmax pl, negate (plUmax pl)] ])
                      , note (if clipped then "Hit the limit -> solved by projected gradient" else "Within the limit -> the linear-system answer")
                             (px + 10) (gy g + gh g + 92) (if clipped then orng else mint) 14 ]
  , note "Orange dashes = steering limit" (px + 10) (gy g + gh g + 50) dimc 14
  , note "Red (steering) moves before white (road)" (px + 10) (gy g + gh g + 70) dimc 14
  , plotAxes g2 "last 10 s" "lateral offset (m): green MPC, yellow PP" [] [-3, 0, 3]
  , drawCurve g2 (map fst (wHist w)) mint 2
  , if wShowPP w then drawCurve g2 (map snd (wHist w)) laney 1.5 else Blank
  , note ("RMS offset: MPC " ++ fmtN (rms (map fst (wHist w))) 2 ++ " m / pure pursuit " ++ fmtN (rms (map snd (wHist w))) 2 ++ " m") (px + 10) (gy g2 + gh g2 + 52) ink 14
  , drawSelfTest env (wTest w) ]
  where
    tr = wTrk w
    dm = if wTight w then dmaxTight else dmax
    n = at' nList (wNSel w) 20
    vw = fitView tr 20 92 (realToFrac (envW env) - 500) (realToFrac (envH env) - 100)
    px = envW env - 460
    g = G (px + 50) 130 390 210 0 (i2d (max n 1)) (-0.4) 0.4
    g2 = G (px + 50) 490 390 150 0 600 (-3) 3
    rms xs = sqrt (meanOf (map (\e -> e * e) xs))
    -- 予測した道すじ（横ずれの予測を、道の上の点に戻す）
    predicted pl =
      let p = plP pl
          a = mpV p * dtm
          (e0, p0) = mpX0 p
          go _ _ [] = []
          go ey ep ((k, uk, kk) : rest) =
            let ey' = ey + a * ep + a * a / 2 * (uk - kk)
                ep' = ep + a * (uk - kk)
                (x, y, ang, _) = trkAt tr (mpS0 p + mpV p * dtm * (i2d k + 1))
            in (x - sin ang * ey', y + cos ang * ey') : go ey' ep' rest
      in go e0 p0 (zip3 [0 :: Int ..] (plU pl) (mpKap p))

event :: Env -> Event -> World -> IO World
event _ ev w = case ev of
  EventKey (SpecialKey KeyUp) Down _ _ -> pure w { wNSel = min (length nList - 1) (wNSel w + 1) }
  EventKey (SpecialKey KeyDown) Down _ _ -> pure w { wNSel = max 0 (wNSel w - 1) }
  EventKey (SpecialKey KeyRight) Down _ _ -> pure w { wV = min 20 (wV w + 2) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure w { wV = max 2 (wV w - 2) }
  EventKey (Char ch) Down _ _
    | ch == 'c' || ch == 'C' -> pure w { wTight = not (wTight w) }
    | ch == 'p' || ch == 'P' -> pure w { wShowPP = not (wShowPP w) }
    | ch == 'r' || ch == 'R' -> pure (restart4 w)
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. ↓ で先を読む歩数を 3（0.3 秒）にすると、急なカーブでどうなる？ 30 歩（3 秒）では？
-- 2. 右上のグラフ：赤（MPC のハンドル）は、白（道の曲率）が変わる何歩くらい前から動く？
-- 3. C で制限を厳しくすると、カーブの手前でどう走り方を変える？ 純追従法（P）とくらべよう
-- 4. ★ の rd（ハンドルの変化の重み）を 10 や 3000 にすると、動き方は？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let n = 20
      kap = [ if k < 8 then 0 else 0.12 | k <- [0 .. n - 1 :: Int] ]
      p = mpcBuild (0.8, -0.1) kap 10 0.02
      u = maybe (replicate n 0) id (mpcClosed p)
      res = foldl' maxN (-1 / 0) (zipWith (\x gi -> abs (x + gi)) (hVec p u) (mpG p))
      hh = 1e-6
      worst = foldl' (\wv i -> let up = modifyAt i (+ hh) u
                                   um = modifyAt i (subtract hh) u
                               in maxN wv (abs (mpcCost p up - mpcCost p um) / (2 * hh))) 0 [0, 3 .. n - 1]
      du = zipWith (\i x -> x + 0.01 * sin (i2d i)) [0 :: Int ..] u
      ub = mpcBox p 10 3000 Nothing
      diff = foldl' maxN (-1 / 0) (zipWith (\x y -> abs (x - y)) ub u)
      um2 = tan dmaxTight / wbase * 0.5
      ut = mpcBox p um2 3000 Nothing
      naive = map (\x -> clampv x (negate um2) um2) u
      t = trkMake 7 9 70 45 0.3 4
      c0 = (trkStart t 0 1.0) { cV = 10, cTau = 0.1 }
      one (c, mx) k = let (pl, c1) = mpcPlan c t 20 dmax
                          c2 = vehStep (atan (cL c1 * headOr 0 (plU pl))) 0 (1 / 60) c1
                      in (c2, if k > 120 then maxN mx (abs (plEy pl)) else mx)
      (_, mxE) = foldl' one (c0, 0) [0 .. 899 :: Int]
  in [ ("制限なしの答え：H u = −g を満たす（残差 < 1e-8）", res < 1e-8)
     , ("1 歩ずつたどって測った損失の勾配が、その答えで 0（中心差分 < 1e-4）= 最小二乗の閉じた式と一致", worst < 1e-4)
     , ("少しずらした列より損失が小さい", mpcCost p u < mpcCost p du)
     , ("制限がゆるい（箱が大きい）とき、射影勾配法の答え = 閉じた式の答え（差 < 1e-4）", diff < 1e-4)
     , ("制限がきついとき：全部の |u| ≤ 上限、損失は「答えをただ切った列」以下", all (\x -> abs x <= um2 + 1e-12) ut && mpcCost p ut <= mpcCost p naive + 1e-12)
     , ("コースを 10 m/s で 15 秒：MPC の横ずれはいつも < 1 m", mxE < 1) ]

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
