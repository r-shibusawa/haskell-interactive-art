-- ============================================
-- 74-15 カメラでしぐさをまねる ─ 明るい物（スマホのライトなど）をカメラの前で動かして形を描き、ロボットのアームにまねさせる。
-- 覚え方は「動きの素（DMP）」：ばね（目標へ戻る力）+ 学んだ押し方 f(s)。f は 20 個の山（ガウス）の重ねで、重みは最小二乗で一度に求める。
-- だから右の枠をクリックして始点を変えても、同じ形を描いて、ずらした目標にきちんと着く。はじめから 8 の字のお手本が入っている。
-- カメラが使えないとき（C で切りかえ）はマウスでドラッグして描く。
-- 操作：スペース 記録開始 / 終了（マウスのときはドラッグでも）/ クリック（右の枠）始点を変える / P もう一度描く / ↑↓ 山の数
--       C カメラ ⇔ マウス / R 8 の字に戻す / S 保存（SVG）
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
import qualified Data.ByteString as B
camW', camH', nS :: Int
camW' = 64                                    -- ★ カメラの粗さ
camH' = 48
nS = 100                                      -- ★ お手本を何点にそろえるか

aZ, bZ, aS, tEnd :: Double
aZ = 25                                       -- ★ ばねの強さ
bZ = aZ / 4                                   -- ★ 減衰
aS = 4                                        -- ★ s の減り方
tEnd = 1.4                                    -- ★ 描く時間（1 = お手本の長さ）

sub :: Int
sub = 10                                      -- ★ 1 区間の細かい刻み

type P = (Double, Double)

-- 1 つの向き（x か y）の重みと、はじめの速さ
data DmpDim = DmpDim { ddW :: [Double], ddV0 :: !Double }

-- 学んだ DMP：2 つの向き、山の表 Φ、お手本の始点と目標
data Dmp = Dmp { dmDims :: [DmpDim], dmPhi :: [[Double]], dmY0, dmG :: !P }

data Repro = Repro { rpPts :: [P], rpGoal :: !P }

data World = World
  { wCam      :: Maybe Camera
  , wLive     :: !Bool
  , wFrame    :: B.ByteString
  , wNBasis   :: !Int
  , wUseCam   :: !Bool
  , wRec      :: !Bool
  , wRaw      :: [P]                          -- 記録中の点（新しい順）
  , wDemo     :: [P]
  , wDmp      :: Dmp
  , wRepro    :: Repro
  , wStart    :: !P
  , wPlayK    :: !Int
  , wPtr      :: Maybe P
  , wPtrSeen  :: !Bool
  , wDragRec  :: !Bool
  , wTest     :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "74-15 Webcam gesture imitation" world1)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      cam <- startCamera camW' camH'
      pure world1 { wCam = Just cam, wTest = selfTest }
  , skStep  = \env _ w -> step env w
  , skDraw  = draw
  , skEvent = event }

world1 :: World
world1 = learnDemo (World Nothing False B.empty 20 True False [] [] (Dmp [] [] (0, 0) (0, 0)) (Repro [] (0, 0)) (0, 0) 0 Nothing False False []) figure8

-- カメラの映像を使うか（C でマウスに切りかえ、映像が来ていなければマウス）
camOnNow :: World -> Bool
camOnNow w = wUseCam w && wLive w && B.length (wFrame w) >= camW' * camH' * 3

-- ゆっくり始まりゆっくり止まる 8 の字
figure8 :: [P]
figure8 = [ let t = i2d i / i2d (nS - 1)
                u = t * t * (3 - 2 * t)
            in (0.5 + 0.28 * sin (2 * pi * u), 0.5 + 0.2 * sin (4 * pi * u)) | i <- [0 .. nS - 1] ]

-- ★ いちばん明るい所：最大の明るさ − 20 以上の画素の重心（0〜1）。暗すぎたら Nothing
brightSpot :: U.Vector Double -> Int -> Int -> Maybe P
brightSpot gray w h =
  let mx = U.foldl' (\m v -> if v > m then v else m) 0 gray
      (sx, sy, n) = foldl' (\(a, b, c) k -> if gray U.! k >= mx - 20 then (a + i2d (k `mod` w), b + i2d (k `div` w), c + 1) else (a, b, c)) (0, 0, 0 :: Int) [0 .. w * h - 1]
  in if mx < 150 then Nothing else Just ((sx / i2d n + 0.5) / i2d w, (sy / i2d n + 0.5) / i2d h)

resample :: [P] -> Int -> [P]
resample pts n =
  let a = Seq.fromList pts
      m = Seq.length a
  in [ let u = (i2d i / i2d (n - 1)) * i2d (m - 1)
           k = min (m - 2) (floorI u)
           f = u - i2d k
           (x0, y0) = Seq.index a k
           (x1, y1) = Seq.index a (k + 1)
       in (x0 * (1 - f) + x1 * f, y0 * (1 - f) + y1 * f) | i <- [0 .. n - 1] ]

-- ---- 動きの素（DMP）：時間 t（0〜1）のかわりに s = e^(−A_S t) を使う。f(s) = Σ wᵢ ψᵢ(s) s / Σ ψᵢ(s)
basisRow :: Double -> Int -> [Double]
basisRow s nb =
  let ps = [ let c = exp ((negate aS * i2d i) / i2d (nb - 1))
                 hw = ((i2d nb * i2d nb) / (aS * aS)) * 1.5
             in exp ((((negate hw * (s - c)) * (s - c)) / (c * c)) * 0.5) | i <- [0 .. nb - 1] ]
      tot = sumOf ps
  in map (\v -> (v * s) / (tot + 1e-12)) ps

-- ★ 押し方の目標：お手本の加速度 − ばねの力（そこを f が埋めればお手本どおりに動く）
forceTargets :: [P] -> Int -> ([Double], Double)
forceTargets xy dim =
  let ys = U.fromList (map (if dim == 0 then fst else snd) xy)
      n = U.length ys
      dt = 1 / i2d (n - 1)
      g = ys U.! (n - 1)
      diffOf arr i = let hi = min (n - 1) (i + 1)
                         lo = max 0 (i - 1)
                     in (arr U.! hi - arr U.! lo) / (i2d (hi - lo) * dt)
      v = U.generate n (diffOf ys)
      a = U.generate n (diffOf v)
  in ([ a U.! i - aZ * (bZ * (g - ys U.! i) - v U.! i) | i <- [0 .. n - 1] ], v U.! 0)

-- ★ 最小二乗：(ΦᵀΦ + λI) w = ΦᵀF をガウスの消去法で解く
solveLS :: [[Double]] -> [Double] -> Double -> [Double]
solveLS phi fs lam = runST $ do
  let n = length (headOr [] phi)
      rows = zip phi fs
  m <- UM.replicate (n * n) 0
  r <- UM.replicate n 0
  forM_ [0 .. n - 1] $ \i -> do
    forM_ rows $ \(row, fk) -> do
      let pi' = at' row i 0
      UM.modify r (+ pi' * fk) i
      forM_ (zip [0 ..] row) $ \(j, pj) -> UM.modify m (+ pi' * pj) (i * n + j)
    UM.modify m (+ lam) (i * n + i)
  forM_ [0 .. n - 1] $ \c -> do
    p <- foldlMs (\p i -> do { a <- UM.read m (i * n + c); b <- UM.read m (p * n + c); pure (if abs a > abs b then i else p) }) c [c + 1 .. n - 1]
    forM_ [0 .. n - 1] $ \j -> UM.swap m (c * n + j) (p * n + j)
    UM.swap r c p
    forM_ [c + 1 .. n - 1] $ \i -> do
      mic <- UM.read m (i * n + c)
      mcc <- UM.read m (c * n + c)
      let f = mic / mcc
      forM_ [c .. n - 1] $ \j -> do { mcj <- UM.read m (c * n + j); UM.modify m (subtract (f * mcj)) (i * n + j) }
      rc <- UM.read r c
      UM.modify r (subtract (f * rc)) i
  wv <- UM.replicate n 0
  forM_ [n - 1, n - 2 .. 0] $ \i -> do
    s0 <- UM.read r i
    s <- foldlMs (\s j -> do { mij <- UM.read m (i * n + j); wj <- UM.read wv j; pure (s - mij * wj) }) s0 [i + 1 .. n - 1]
    mii <- UM.read m (i * n + i)
    UM.write wv i (s / mii)
  fmap U.toList (U.freeze wv)
  where
    foldlMs f z xs = foldr (\x k acc -> f acc x >>= k) pure xs z

fitDmp :: [P] -> Int -> Dmp
fitDmp xy nb =
  let len = length xy
      phi = [ basisRow (exp ((negate aS * i2d i) / i2d (len - 1))) nb | i <- [0 .. len - 1] ]
      dims = [ let (fts, v0) = forceTargets xy d in DmpDim (solveLS phi fts 1e-8) v0 | d <- [0, 1] ]
  in Dmp dims phi (headOr (0, 0) xy) (lastOr (0, 0) xy)

-- ★ 動かす：始点 st、目標 = st + (お手本の目標 − お手本の始点)。小さな刻みで積分
runDmp :: Dmp -> P -> Double -> Repro
runDmp dm (s0, s1) te =
  let g0 = s0 + fst (dmG dm) - fst (dmY0 dm)
      g1 = s1 + snd (dmG dm) - snd (dmY0 dm)
      [d0, d1] = take 2 (dmDims dm ++ repeat (DmpDim [] 0))
      dt = 1 / i2d (nS - 1) / i2d sub
      steps = jsRound (te * i2d (nS - 1))
      nw = length (ddW d0)
      one ((y0, y1, v0, v1), out) (k, m) =
        let t = i2d (k * sub + m) * dt
            row = basisRow (exp (negate aS * t)) nw
            upd y v g dd = let f = foldl' (\a (ri, wi) -> a + ri * wi) 0 (zip row (ddW dd))
                               acc = aZ * (bZ * (g - y) - v) + f
                               v' = v + acc * dt
                           in (y + v' * dt, v')
            (y0', v0') = upd y0 v0 g0 d0
            (y1', v1') = upd y1 v1 g1 d1
            out' = if m == sub - 1 then (y0', y1') : out else out
        in out' `seq` ((y0', y1', v0', v1'), out')
      (_, outs) = foldl' one ((s0, s1, ddV0 d0, ddV0 d1), [(s0, s1)]) [ (k, m) | k <- [0 .. steps - 1], m <- [0 .. sub - 1] ]
  in Repro (reverse outs) (g0, g1)

learnDemo :: World -> [P] -> World
learnDemo w pts = let d = resample pts nS in replay w { wDemo = d, wDmp = fitDmp d (wNBasis w), wStart = headOr (0, 0) d }

replay :: World -> World
replay w = w { wRepro = runDmp (wDmp w) (wStart w) tEnd, wPlayK = 0 }

loadFigure8 :: World -> World
loadFigure8 w = learnDemo w figure8

finishRec :: World -> World
finishRec w = let w1 = w { wRec = False, wRaw = [] } in if length (wRaw w) >= 10 then learnDemo w1 (reverse (wRaw w)) else w1

-- 画面の枠：カメラ (x, y, w, h) とロボット
boxes :: Env -> ((Float, Float, Float, Float), (Float, Float, Float, Float))
boxes env = let bs = min ((envW env - 120) / 2) (envH env - 230) in ((30, 110, bs, bs * 0.75), (30 + bs + 60, 110, bs, bs))

step :: Env -> World -> IO World
step env w0 = do
  (live, frame) <- case wCam w0 of
    Just cam -> do { l <- camLive cam; f <- if l then cameraFrame cam else pure B.empty; pure (l, f) }
    Nothing -> pure (False, B.empty)
  let w1 = w0 { wLive = live, wFrame = frame }
      ((cx, cy, cw, ch), _) = boxes env
      -- ---- 入力：カメラの明るい点、またはマウス
      w2 = if camOnNow w1
             then let gray = U.generate (camW' * camH') (\i -> (i2d (fromIntegral (B.index frame (3 * i))) + i2d (fromIntegral (B.index frame (3 * i + 1))) + i2d (fromIntegral (B.index frame (3 * i + 2)))) / 3)
                      sp = brightSpot gray camW' camH'
                  in w1 { wPtrSeen = maybe False (const True) sp
                        , wPtr = case sp of
                                   Just (a, b) -> Just (maybe (a, b) (\(p0, p1) -> (p0 * 0.5 + a * 0.5, p1 * 0.5 + b * 0.5)) (wPtr w1))
                                   Nothing -> wPtr w1 }
             else let (mx0, my0) = mouseP env
                      mx = realToFrac ((mx0 - cx) / cw)
                      my = realToFrac ((my0 - cy) / ch)
                      seen = mx >= 0 && mx <= 1 && my >= 0 && my <= 1
                      a = w1 { wPtrSeen = seen, wPtr = if seen then Just (mx, my) else wPtr w1 }
                      b = if envDown env && seen && not (wRec a) then a { wRec = True, wRaw = [], wDragRec = True } else a   -- ドラッグで記録
                  in if not (envDown env) && wRec b && wDragRec b then finishRec b { wDragRec = False } else b
      w3 = case wPtr w2 of
             Just p@(p0, p1) | wRec w2 && wPtrSeen w2 ->
               case wRaw w2 of
                 ((l0, l1) : _) | hypot (p0 - l0) (p1 - l1) <= 0.002 -> w2
                 _ -> w2 { wRaw = p : wRaw w2 }
             _ -> w2
  pure w3 { wPlayK = min (length (rpPts (wRepro w3)) - 1) (wPlayK w3 + 1) }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Imitate a gesture from the camera: learn the shape with a movement primitive (DMP)"
      ("Space " ++ (if wRec w then "recording (press again to stop)" else "start recording") ++ "   click (right box) change the start   P draw again   Up/Down bumps "
       ++ show (wNBasis w) ++ "   C " ++ (if camOnNow w then "camera" else "mouse") ++ "   R figure eight   S save")
  -- ---- 入力：カメラの明るい点、またはマウス
  , case wCam w of
      Just cam | camOnNow w -> Translate (bx + bw / 2) (by + bh / 2) (Scale 1 (-1) (camImage cam (wFrame w) (bw / i2f camW')))
      _ -> panelBox bx by bw bh
  , if not (wRec w) then Color (col chalk) (polyline 3 (map cp (wDemo w))) else Blank
  , if wRec w then Color (col pink) (polyline 3 (map cp (reverse (wRaw w)))) else Blank
  , case wPtr w of
      Just p | wPtrSeen w -> let (x, y) = cp p in Color (col (if wRec w then pink else sky)) (ringAt x y 22 2.5)
      _ -> Blank
  , note (if wRec w then "Recording... " ++ show (length (wRaw w)) ++ " points (Space to stop)"
          else if camOnNow w then (if wPtrSeen w then "Following the bright spot. Space to record" else "No bright object seen (point a light at the camera)")
          else "Mouse: drag to draw") bx (by + bh + 24) (if wRec w then pink else ink) 14
  , note ("Yellow = current demo (resampled to " ++ show nS ++ " points)") bx (by + bh + 48) chalk 14
  -- ---- ロボット：アームが DMP の動きをなぞる
  , panelBox rx ry rw rh
  , let d0 = headOr (0, 0) (wDemo w)
        (st0, st1) = wStart w
    in Color (colA 70 chalk) (polyline 2 [ (fst (rp (p0 - fst d0 + st0, 0)), snd (rp (0, p1 - snd d0 + st1))) | (p0, p1) <- wDemo w ])
  , Color (col pink) (polyline 3 (map rp (take (wPlayK w + 1) (rpPts rep))))
  , let (gx', gy') = rp (rpGoal rep) in Color (col leaf) (ringAt gx' gy' 18 2)
  , let (sx', sy') = rp (wStart w) in Color (col sky) (circleAt sx' sy' 10)
  , let arm = Arm (realToFrac (rx + rw / 2)) (realToFrac (ry + rh * 0.97)) (realToFrac (rh * 0.52)) (realToFrac (rh * 0.5))
        (tx, ty) = rp (at' (rpPts rep) (wPlayK w) (wStart w))
        (q1, q2) = armIkUp arm (realToFrac tx) (realToFrac ty)
    in drawArm arm q1 q2 sky
  , note "Pink = line the robot drew   faint yellow = shifted demo   blue = start   green = goal" rx (ry + rh + 24) ink 14
  , note "Click inside the box to draw the same shape from there" rx (ry + rh + 48) dimc 14
  , drawSelfTest env (wTest w) ]
  where
    ((bx, by, bw, bh), (rx, ry, rw, rh)) = boxes env
    cp (a, b) = (bx + f2 a * bw, by + f2 b * bh)
    rp (a, b) = (rx + (0.1 + f2 a * 0.8) * rw, ry + (0.05 + f2 b * 0.6) * rh)
    rep = wRepro w

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (MouseButton LeftButton) Down _ pos ->
    let (mx, my) = toP5 env pos
        (_, (rx, ry, rw, rh)) = boxes env
    in pure (if mx > rx && mx < rx + rw && my > ry && my < ry + rh
               then replay w { wStart = (clampv (realToFrac (((mx - rx) / rw - 0.1) / 0.8)) (-0.1) 1.1, clampv (realToFrac (((my - ry) / rh - 0.05) / 0.6)) (-0.1) 1.4) }
               else w)
  EventKey (SpecialKey KeySpace) Down _ _ -> pure (if wRec w then finishRec w else w { wRec = True, wRaw = [], wDragRec = False })
  EventKey (SpecialKey KeyUp) Down _ _ | wNBasis w < 40 -> pure (refit w { wNBasis = wNBasis w + 5 })
  EventKey (SpecialKey KeyDown) Down _ _ | wNBasis w > 5 -> pure (refit w { wNBasis = wNBasis w - 5 })
  EventKey (Char c) Down _ _
    | c == 'p' || c == 'P' -> pure (replay w)
    | c == 'c' || c == 'C' -> pure w { wUseCam = not (wUseCam w), wRec = False, wRaw = [] }
    | c == 'r' || c == 'R' -> pure (loadFigure8 w { wRec = False, wRaw = [] })
    | c == 's' || c == 'S' -> saveSvg "gesture_imitation" env (draw env w) >> pure w
  _ -> pure w
  where refit x = replay x { wDmp = fitDmp (wDemo x) (wNBasis x) }

-- ---------- やってみよう ----------
-- 1. 山の数を 5 にすると、細かい形はどうなる？ 40 にすると？（学ぶ力 ↔ なめらかさ）
-- 2. 右の枠をいろいろな所でクリック。形はくずれずに動く？ アームが届かない所では？
-- 3. 円や星を描いてまねさせよう。速く描いた所・ゆっくり描いた所は、ロボットでも同じ速さ？
-- 4. 物の位置に合わせて目標を変える（つかむ・置く）にはどうする？ DMP はロボットの実験で広く使われてきた

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest = withSeed 7415 $ do
  let d8 = figure8
      dm = fitDmp d8 20
      rp = runDmp dm (headOr (0, 0) d8) 1
      worst = foldl' max 0 [ hypot (a0 - b0) (a1 - b1) | ((a0, a1), (b0, b1)) <- zip (take nS (rpPts rp)) d8 ]
      ln = runDmp dm (headOr (0, 0) d8) 2.5
      (e0, e1) = lastOr (0, 0) (rpPts ln)
      rest = hypot (e0 - fst (rpGoal ln)) (e1 - snd (rpGoal ln))
      (h0, h1) = headOr (0, 0) d8
      sh = runDmp dm (h0 + 0.2, h1 - 0.1) 1
      w2 = foldl' max 0 [ hypot (a0 - b0 - 0.2) (a1 - b1 + 0.1) | ((a0, a1), (b0, b1)) <- take nS (zip (rpPts sh) (rpPts rp)) ]
      (ft, _) = forceTargets d8 0
      wd = ddW (headOr (DmpDim [] 0) (dmDims dm))
      res = [ sumOf (zipWith (*) r wd) - fk | (r, fk) <- zip (dmPhi dm) ft ]
      worstG = foldl' max 0 [ abs (sumOf [ at' r i 0 * rk | (r, rk) <- zip (dmPhi dm) res ] + 1e-8 * at' wd i 0) | i <- [0 .. 19] ]
      grImg = U.generate (camW' * camH') (\k -> let x = k `mod` camW'
                                                    y = k `div` camW'
                                                in if y >= 30 && y < 34 && x >= 10 && x < 14 then 250 else 40)
      sp = brightSpot grImg camW' camH'
      (spx, spy) = maybe (0 / 0, 0 / 0) id sp
      dark = brightSpot (U.replicate (camW' * camH') 60) camW' camH'
      rs = resample [(0, 0), (1, 2), (3, 2)] 5
      arm = Arm 0 0 0.52 0.5
  we <- foldlR (\m k -> do
                  a <- fmap (\u -> u * pi * 2) rnd
                  r <- fmap (\u -> 0.1 + u * 0.85) rnd
                  let (q1, q2, _) = armIk arm (r * cos a) (r * sin a) (if odd k then 1 else -1)
                      f = armFk arm q1 q2
                  pure (max m (hypot (fkX f - r * cos a) (fkY f - r * sin a)))) 0 [0 .. 39 :: Int]
  pure
    [ ("DMP がお手本の 8 の字をなぞる（いちばん大きいずれ " ++ fmtN worst 4 ++ " < 0.01）", worst < 0.01)
    , ("時間がたつと目標に着いて止まる（残り " ++ toExpN 1 rest ++ "）", rest < 1e-3)
    , ("始点をずらすと、同じ形がそのままずれる（差 " ++ toExpN 1 w2 ++ "）", w2 < 1e-9)
    , ("最小二乗の答え：残差は山の形と直交 Φᵀ(Φw − F) + λw = 0（" ++ toExpN 1 worstG ++ "）", worstG < 1e-6 * max 1 (maxOr 0 (map abs ft)))
    , ("いちばん明るい所の重心 = 置いた光の中心（" ++ fmtN (spx * i2d camW') 2 ++ ", " ++ fmtN (spy * i2d camH') 2 ++ "）、暗い画像 → なし"
      , near (spx * i2d camW') 12 1e-9 && near (spy * i2d camH') 32 1e-9 && maybe True (const False) dark)
    , ("お手本を等間隔にそろえる：点の数・はじめと終わりが変わらない", length rs == 5 && headOr (1, 1) rs == (0, 0) && lastOr (0, 0) rs == (3, 2) && near (fst (at' rs 2 (0, 0))) 1 1e-12)
    , ("アームの逆運動学 → 順運動学（ひじの向き 2 通り、誤差 " ++ toExpN 1 we ++ "）", we < 1e-9) ]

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

-- ---- 2 関節のアーム（長さ L1, L2、根もと bx, by）。順運動学と逆運動学（ひじは片側だけ）
data Arm = Arm { armBx, armBy, armL1, armL2 :: !Double }

-- 順運動学：ひじ (x1, y1) と手先 (x, y)
data Fk = Fk { fkX1, fkY1, fkX, fkY :: !Double }

armFk :: Arm -> Double -> Double -> Fk
armFk arm q1 q2 =
  let x1 = armBx arm + armL1 arm * cos q1
      y1 = armBy arm + armL1 arm * sin q1
  in Fk x1 y1 (x1 + armL2 arm * cos (q1 + q2)) (y1 + armL2 arm * sin (q1 + q2))

-- 逆運動学：(q1, q2, 届いたか)。届かない点は届くところまで縮める。elbow = −1 でひじを反対側に
armIk :: Arm -> Double -> Double -> Double -> (Double, Double, Bool)
armIk arm x y elbow =
  let l1 = armL1 arm
      l2 = armL2 arm
      dx0 = x - armBx arm
      dy0 = y - armBy arm
      r0 = hypot dx0 dy0
      rMax = l1 + l2 - 1e-6
      rMin = abs (l1 - l2) + 1e-6
      (dx1, dy1, r) = if r0 < 1e-9 then (rMin, 0, rMin) else (dx0, dy0, r0)
      rr = clampv r rMin rMax
      dx = dx1 * (rr / r)
      dy = dy1 * (rr / r)
      c2 = clampv ((rr * rr - l1 * l1 - l2 * l2) / (2 * l1 * l2)) (-1) 1
      q2 = (if elbow == 0 || isNaN elbow then 1 else elbow) * acos c2
      q1 = atan2 dy dx - atan2 (l2 * sin q2) (l1 + l2 * c2)
  in (q1, q2, rr == r)

-- アームを描く（画面の座標で）
drawArm :: Arm -> Double -> Double -> RGB -> Picture
drawArm arm q1 q2 c =
  let f = armFk arm q1 q2
      p a b = (f2 a, f2 b)
  in Pictures
       [ Color (col c) (Pictures [ lineW 12 (p (armBx arm) (armBy arm)) (p (fkX1 f) (fkY1 f)), circleAt (f2 (fkX1 f)) (f2 (fkY1 f)) 12
                                 , lineW 9 (p (fkX1 f) (fkY1 f)) (p (fkX f) (fkY f)) ])
       , Color (col ink) (Pictures [circleAt (f2 (armBx arm)) (f2 (armBy arm)) 18, circleAt (f2 (fkX1 f)) (f2 (fkY1 f)) 12])
       , Color (col c) (circleAt (f2 (fkX f)) (f2 (fkY f)) 14) ]

-- ひじが上になるほうを選ぶ（p5.js 版と同じ選び方）
armIkUp :: Arm -> Double -> Double -> (Double, Double)
armIkUp arm x y =
  let (a1, a2, _) = armIk arm x y 1
      (b1, b2, _) = armIk arm x y (-1)
  in if fkY1 (armFk arm b1 b2) < fkY1 (armFk arm a1 a2) then (b1, b2) else (a1, a2)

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
