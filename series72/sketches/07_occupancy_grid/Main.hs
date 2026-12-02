-- ============================================
-- 72-07 占有格子地図 ─ 部屋を小さなマスに分けて、マスごとに「壁がある確率」を持つ。ロボットは自分の位置を知っているとする
--   LiDAR の光線が通りぬけたマス → 空きらしい（l += l_free < 0）、光線が止まったマス → 壁らしい（l += l_occ > 0）
--   l は対数オッズ log(p / (1 − p))：足し算だけで更新できる。p = 1 / (1 + e^(−l))。1 回のスキャンでは 1 マス 1 回だけ足す
--   歩く人は一度「壁」と書かれても、いなくなると通りぬける光線で消えていく。ノイズはまばらな点として出る
-- 操作：スペース 走る/止まる / ↑↓ 距離のノイズ / ← → l_occ の大きさ / P 歩く人 / C 地図を消す / クリック ロボットをそこへ
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM_, when)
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
import qualified Data.IntSet as IS
cell :: Double
cell = 0.1                                    -- ★ マスの大きさ（m）

gridW, gridH :: Int
gridW = 100                                      -- ★ マスの数
gridH = 70

nBeams :: Int
nBeams = 90                                   -- ★ 光線の数

maxR, lFree, lClamp :: Double
maxR = 6                                      -- ★ 光線の届く距離
lFree = -0.4                                  -- ★ 空きのとき足す量
lClamp = 6                                    -- ★ 対数オッズの上限

wps :: [(Double, Double)]
wps = [(2, 2), (8, 2), (8, 5.2), (5.2, 5.2), (5.2, 3.6), (2, 3.6), (2, 5.8), (3.6, 5.8)]   -- ロボットが回る点

walls7 :: [(Double, Double, Double, Double)]
walls7 = [ (0.3, 0.3, 9.7, 0.3), (9.7, 0.3, 9.7, 6.7), (9.7, 6.7, 0.3, 6.7), (0.3, 6.7, 0.3, 0.3), (0.3, 2.8, 4.2, 2.8), (6.2, 2.8, 9.7, 2.8)
         , (6.8, 4.2, 6.8, 6.7), (3.0, 4.6, 4.2, 4.6), (4.2, 4.6, 4.2, 5.6), (8.3, 1.0, 8.9, 1.0), (8.9, 1.0, 8.9, 1.6), (8.9, 1.6, 8.3, 1.6), (8.3, 1.6, 8.3, 1.0) ]

data Pose = Pose { rx', ry', rth :: !Double }

data World = World
  { wLOcc    :: !Double                       -- ★ 壁のとき足す量
  , wNoise   :: !Double                       -- ★ 距離のノイズ（m）
  , wRunning :: !Bool
  , wPerson  :: !Bool
  , wLog     :: !(U.Vector Double)            -- 対数オッズ（j * gridW + i）
  , wRobot   :: !Pose
  , wWp      :: !Int
  , wT       :: !Double
  , wScans   :: !Int
  , wRays    :: [(Double, Double, Bool)]      -- 最後のスキャンの光線の先と、当たったか
  , wRng     :: !Rng
  , wTest    :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "72-07 Occupancy grid" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \env _ w -> pure (step env w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World 0.85 0.02 True True (U.replicate (gridW * gridH) 0) (Pose 2 2 0) 0 0 0 [] (rngOf 7) []

personPos :: Double -> (Double, Double)
personPos tt = (5 + 2.2 * sin (tt * 0.35), 1.5 + 0.4 * cos (tt * 0.7))

castRay :: Double -> Double -> Double -> Double -> Maybe (Double, Double) -> Double
castRay ox oy dx dy pp =
  let one best (x1, y1, x2, y2) =
        let ex = x2 - x1
            ey = y2 - y1
            den = dx * ey - dy * ex
            s = ((x1 - ox) * ey - (y1 - oy) * ex) / den
            u = ((x1 - ox) * dy - (y1 - oy) * dx) / den
        in if abs den < 1e-12 then best else if s > 1e-9 && u >= 0 && u <= 1 && s < best then s else best
      bw = foldl' one maxR walls7
  in case pp of
       Just (px, py) ->                       -- 人 = 半径 0.25 m の円
         let fx = ox - px
             fy = oy - py
             b = fx * dx + fy * dy
             c = fx * fx + fy * fy - 0.25 * 0.25
             h = b * b - c
             s = negate b - sqrt h
         in if h >= 0 && s > 1e-9 && s < bw then s else bw
       Nothing -> bw

-- ★ ブレゼンハムの方法：マス (x0, y0) から (x1, y1) までの直線が通るマスを順に（両はしを含む）
lineCells :: Int -> Int -> Int -> Int -> [(Int, Int)]
lineCells xa ya x1 y1 = go (0 :: Int) xa ya (dx + dy)
  where
    dx = abs (x1 - xa)
    dy = negate (abs (y1 - ya))
    sx = if xa < x1 then 1 else -1
    sy = if ya < y1 then 1 else -1
    go guard x0 y0 err
      | guard >= 1000 = []
      | x0 == x1 && y0 == y1 = [(x0, y0)]
      | otherwise =
          let e2 = 2 * err
              (err1, x0') = if e2 >= dy then (err + dy, x0 + sx) else (err, x0)
              (err2, y0') = if e2 <= dx then (err1 + dx, y0 + sy) else (err1, y0)
          in (x0, y0) : go (guard + 1) x0' y0' err2

cellIdx :: Double -> Double -> Maybe (Int, Int)
cellIdx x y = let i = floorI (x / cell)
                  j = floorI (y / cell)
              in if i >= 0 && j >= 0 && i < gridW && j < gridH then Just (i, j) else Nothing

-- ★ 1 回のスキャンで地図を更新：まず「壁」と「空き」のマスの集合を作り、1 マス 1 回だけ足す
integrateScan :: U.Vector Double -> Pose -> [Double] -> Double -> Double -> Double -> U.Vector Double
integrateScan l pose ranges lo lf clampL = case cellIdx (rx' pose) (ry' pose) of
  Nothing -> l
  Just (c0x, c0y) ->
    let nr = length ranges
        one (hit, free) (k, r) =
          let a = rth pose + (2 * pi * i2d k) / i2d nr
              ex = rx' pose + r * cos a
              ey = ry' pose + r * sin a
          in case cellIdx ex ey of
               Nothing -> (hit, free)
               Just (c1x, c1y) ->
                 let cells = lineCells c0x c0y c1x c1y
                     free' = foldl' (\s (cx, cy) -> IS.insert (cy * gridW + cx) s) free (take (length cells - 1) cells)
                     idx = c1y * gridW + c1x
                 in if r < maxR - 1e-9 then (IS.insert idx hit, free') else (hit, IS.insert idx free')   -- 届かなかった光線は最後まで空き
        (hits, frees) = foldl' one (IS.empty, IS.empty) (zip [0 :: Int ..] ranges)
        upd = [ (i, lo) | i <- IS.toList hits ] ++ [ (i, lf) | i <- IS.toList (IS.difference frees hits) ]
    in U.accum (\v d -> clampv (v + d) (negate clampL) clampL) l upd

probOf :: Double -> Double
probOf v = 1 / (1 + exp (negate v))

-- ---- 走る
step :: Env -> World -> World
step env w
  | not (wRunning w) = w
  | otherwise =
      let tN = wT w + 1 / 60
          rb = wRobot w
          (wx, wy) = at' wps (wWp w) (2, 2)
          dx = wx - rx' rb
          dy = wy - ry' rb
          d = hypot dx dy
          (wp', rb') = if d < 0.08 then ((wWp w + 1) `mod` length wps, rb)
                       else (wWp w, Pose (rx' rb + (dx / d) * 0.025) (ry' rb + (dy / d) * 0.025) (atan2 dy dx))
          w1 = w { wT = tN, wWp = wp', wRobot = rb' }
      in if envFrame env `mod` 3 == 0 then doScan w1 else w1

doScan :: World -> World
doScan w =
  let rb = wRobot w
      pp = if wPerson w then Just (personPos (wT w)) else Nothing
      one k = do
        let a = rth rb + (2 * pi * i2d k) / i2d nBeams
            r0 = castRay (rx' rb) (ry' rb) (cos a) (sin a) pp
        r <- if r0 < maxR then (\n -> clampv (r0 + wNoise w * n) 0.05 (maxR - 0.01)) <$> randn else pure r0
        pure (r, (rx' rb + r * cos a, ry' rb + r * sin a, r < maxR - 1e-9))
      (res, g) = runWith (wRng w) (mapM one [0 .. nBeams - 1])
      l' = integrateScan (wLog w) rb (map fst res) (wLOcc w) lFree lClamp
  in l' `seq` w { wRng = g, wRays = map snd res, wLog = l', wScans = wScans w + 1 }

scaleS :: Env -> Float
scaleS env = min ((envW env * 0.62) / (i2f gridW * f2 cell)) ((envH env - 150) / (i2f gridH * f2 cell))

-- ---- 描く
draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Occupancy grid: cells a beam passes are free, cells where it stops are walls (log-odds sums)"
      ("Space run " ++ (if wRunning w then "ON" else "OFF") ++ "   Up/Down range noise " ++ fmtN (wNoise w * 100) 0 ++ " cm   Left/Right l_occ = "
       ++ fmtN (wLOcc w) 2 ++ "   P walking person " ++ (if wPerson w then "ON" else "OFF") ++ "   C clear map   click = put robot there")
  , showPix ox oy (i2f gridW * f2 cell * s) (i2f gridH * f2 cell * s) gridW gridH
      (\i jj -> let p = probOf (wLog w U.! ((gridH - 1 - jj) * gridW + i))
                in if p > 0.5 then mixCol (110, 116, 130) mag (f2 ((p - 0.5) * 2)) else mixCol (110, 116, 130) bgc (f2 ((0.5 - p) * 2)))
  , Color (makeColorI 255 255 255 40) (Pictures [ lineW 1 (toS x1 y1) (toS x2 y2) | (x1, y1, x2, y2) <- walls7 ])
  , Color (colA 60 lid) (Pictures [ lineW 1 rp (toS x y) | (x, y, _) <- wRays w ])
  , Color (col lid) (Pictures [ uncurry circleAt (toS x y) 4 | (x, y, hit) <- wRays w, hit ])
  , Color (col amb) (Pictures [ uncurry circleAt rp 14, lineW 2 rp (fst rp + 14 * f2 (cos (rth rb)), snd rp - 14 * f2 (sin (rth rb))) ])
  , if wPerson w
      then let (px, py) = personPos (wT w)
               (qx, qy) = toS px py
           in Color (col sky) (Pictures [ ringAt qx qy (0.5 * s) 2, sayC "person" qx (qy - 0.3 * s - 3) 14 (col sky) ])
      else Blank
  -- ---- 右：説明とマスの値
  , note "Black = free, gray = unknown (p = 0.5)," rx ty ink 14
  , note "magenta = wall" rx (ty + 18) ink 14
  , note ("Scans " ++ show (wScans w) ++ " (" ++ show nBeams ++ " beams each)") rx (ty + 40) dimc 14
  , case hv of
      Just (hi, hj) -> let l = wLog w U.! (hj * gridW + hi) in
        note ("Cell (" ++ show hi ++ ", " ++ show hj ++ "): l = " ++ fmtN l 2 ++ "  p = " ++ fmtN (probOf l) 3) rx (ty + 66) amb 14
      Nothing -> note "Mouse over the map = l and p of that cell" rx (ty + 66) dimc 14
  , plotAxes g "log-odds l" "probability p = 1 / (1 + e^(-l))" [-6, -3, 0, 3, 6] [0, 0.5, 1]
  , Color (col lid) (polyline 2 [ (gX g l, gY g (probOf l)) | l <- takeWhile (<= 6) (iterate (+ 0.1) (-6)) ])
  , note ("Hit a wall k times -> l = k x l_occ (" ++ fmtN (wLOcc w) 2 ++ ")") rx ty2 ink 14
  , note ("Pass m times -> l = m x l_free (" ++ fmtN lFree 2 ++ ")") rx (ty2 + 22) ink 14
  , note ("Clamp +-" ++ jsNum lClamp ++ ": don't get stuck on old data") rx (ty2 + 44) dimc 14
  , note "Where the person walked turns magenta," rx (ty2 + 74) sky 14
  , note "then fades away" rx (ty2 + 92) sky 14
  , note "If the robot's pose drifts, so does the map" rx (ty2 + 116) dimc 14
  , note "-> SLAM (09)" rx (ty2 + 134) dimc 14
  , drawSelfTest env (wTest w) ]
  where
    s = scaleS env
    ox = 30
    oy = 110
    toS x y = (ox + f2 x * s, oy + (i2f gridH * f2 cell - f2 y) * s)
    rb = wRobot w
    rp = toS (rx' rb) (ry' rb)
    rx = ox + i2f gridW * f2 cell * s + 30
    ty = 130
    (mx, my) = mouseP env
    mi = floor ((mx - ox) / s / f2 cell) :: Int
    mj = floor ((i2f gridH * f2 cell - (my - oy) / s) / f2 cell) :: Int
    hv = if mi >= 0 && mi < gridW && mj >= 0 && mj < gridH then Just (mi, mj) else Nothing
    g = G (rx + 30) (ty + 120) (envW env - rx - 70) 150 (-6) 6 0 1
    ty2 = gy g + graphH + 56
    graphH = 150

-- ---- 操作
event :: Env -> Event -> World -> IO World
event env ev w = pure $ case ev of
  EventKey (MouseButton LeftButton) Down _ pos ->
    let (mx, my) = toP5 env pos
        s = realToFrac (scaleS env)
        x = realToFrac (mx - 30) / s
        y = i2d gridH * cell - realToFrac (my - 110) / s
    in if x > 0.5 && x < i2d gridW * cell - 0.5 && y > 0.5 && y < i2d gridH * cell - 0.5 then w { wRobot = (wRobot w) { rx' = x, ry' = y } } else w
  EventKey (SpecialKey KeySpace) Down _ _ -> w { wRunning = not (wRunning w) }
  EventKey (SpecialKey KeyUp) Down _ _ -> w { wNoise = min 0.3 (i2d (jsRound ((wNoise w + 0.02) * 100)) / 100) }
  EventKey (SpecialKey KeyDown) Down _ _ -> w { wNoise = max 0 (i2d (jsRound ((wNoise w - 0.02) * 100)) / 100) }
  EventKey (SpecialKey KeyRight) Down _ _ -> w { wLOcc = min 3 (i2d (jsRound ((wLOcc w + 0.25) * 100)) / 100) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> w { wLOcc = max 0.1 (i2d (jsRound ((wLOcc w - 0.25) * 100)) / 100) }
  EventKey (Char c) Down _ _
    | c `elem` "pP" -> w { wPerson = not (wPerson w) }
    | c `elem` "cC" -> w { wLog = U.replicate (gridW * gridH) 0, wScans = 0 }
  _ -> w

-- ---------- やってみよう ----------
-- 1. ノイズを 20 cm にすると、壁はどう写る？ 何回もスキャンするとどうなる？
-- 2. l_occ を大きくすると、人の「あと」は消えにくくなる？ lClamp を 2 にすると？
-- 3. C で消してから、ロボットをクリックで 1 か所に置いて止めよう（スペース）。壁の裏はずっと灰色のまま
-- 4. lineCells の代わりに、光線の上を 0.05 m ずつ進んでマスを集めるとどうなる？（同じマスを 2 回数えないように）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("同じマスに " ++ show k ++ " 回当たる → l = " ++ show k ++ " × l_occ（上限なし、1e-12）", near (cellVal l1 7 3.5) (i2d k * 0.85) 1e-12)
  , ("光線が " ++ show k ++ " 回通りぬけたマス → l = " ++ show k ++ " × l_free", near (cellVal l1 6 3.5) (i2d k * (-0.4)) 1e-12)
  , ("1 回のスキャンでは、たくさんの光線が通っても 1 マスに 1 回だけ足す（最大 l_occ、最小 l_free）", near (U.foldl' max 0 l2) 0.85 1e-12 && near (U.foldl' min 0 l2) (-0.4) 1e-12)
  , ("l = 0 は p = 0.5（わからない）、p は l について増える", near (probOf 0) 0.5 1e-15 && probOf 1 > probOf 0.5 && near (log (probOf 2 / (1 - probOf 2))) 2 1e-12)
  , ("ブレゼンハム：両はしを含み、となりのマスへ 1 歩ずつ（200 本）", okLine)
  , ("上限：30 回当たっても l は ±6 におさまる", U.maximum l3 == 6 && U.minimum l3 == -6)
  , ("光線の距離：(5, 2) から右へ → 右の壁まで " ++ fmtN r0 2 ++ " m", near r0 4.7 1e-9) ]
  where
    k = 7 :: Int
    pose = Pose 5 3.5 0
    twos = replicate nBeams 2
    empty = U.replicate (gridW * gridH) 0
    scanN n cl = iterate (\l -> integrateScan l pose twos 0.85 (-0.4) cl) empty !! n
    l1 = scanN k 1e9
    l2 = scanN 1 1e9
    l3 = scanN 30 6
    cellVal l x y = case cellIdx x y of
      Just (i, j) -> l U.! (j * gridW + i)
      Nothing -> 0 / 0
    okLine = withSeed 720 $ foldlR (\ok _ -> do
      a0 <- rndInt 0 60
      a1 <- rndInt 0 60
      b0 <- rndInt 0 60
      b1 <- rndInt 0 60
      let c = lineCells a0 a1 b0 b1
          ends = headOr (-1, -1) c == (a0, a1) && lastOr (-1, -1) c == (b0, b1) && length c == max (abs (a0 - b0)) (abs (a1 - b1)) + 1
          steps = and (zipWith (\(p0, p1) (q0, q1) -> max (abs (q0 - p0)) (abs (q1 - p1)) == 1) c (drop 1 c))
      pure (ok && ends && steps)) True [1 .. 200 :: Int]
    r0 = castRay 5 2 1 0 Nothing

-- ==================================================
-- ここから下は「空間知覚の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（点群の夜：黒い夜空に、LiDAR の緑と深さのマゼンタ）
type RGB = (Float, Float, Float)

bgc, ink, lid, mag, sky, amb, vio, coral, dimc, panelc, linec, errc :: RGB
bgc = (10, 12, 17)                            -- 背景（ほぼ黒）
ink = (236, 240, 245)                         -- 文字（白）
lid = (70, 236, 140)                          -- LiDAR の緑
mag = (226, 72, 176)                          -- 深さのマゼンタ
sky = (90, 180, 245)
amb = (250, 196, 84)
vio = (160, 132, 245)
coral = (250, 120, 100)
dimc = (140, 148, 162)
panelc = (24, 28, 37)
linec = (58, 66, 82)
errc = (255, 90, 90)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

mixCol :: RGB -> RGB -> Float -> RGB
mixCol (a0, a1, a2) (b0, b1, b2) u = (a0 + (b0 - a0) * u, a1 + (b1 - a1) * u, a2 + (b2 - a2) * u)

-- ★ 深さの色：近い = マゼンタ → 紫 → 青 → 遠い = 緑（u = 0〜1）
depthStops :: [RGB]
depthStops = [(255, 80, 190), (170, 90, 245), (70, 150, 245), (50, 210, 190), (90, 240, 120)]

depthCol :: Double -> RGB
depthCol u0 =
  let n = length depthStops
      u = clampv u0 0 1 * i2d (n - 1)
      i = min (n - 2) (floorI u)
  in mixCol (at' depthStops i bgc) (at' depthStops (i + 1) bgc) (f2 (u - i2d i))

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

rndIn :: Double -> Double -> R Double         -- a〜b の小数
rndIn a b = do u <- rnd; pure (a + (b - a) * u)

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

-- arr !! i を x = i + xOff に。長いときは間引いて 600 点まで
drawCurve :: G -> [Double] -> RGB -> Float -> Double -> Picture
drawCurve g arr c sw xOff =
  let n = length arr
      stride = max 1 ((n + 599) `div` 600)
      pts = [ (gX g (i2d i + xOff), gY g v) | (i, v) <- zip [0 ..] arr, i `mod` stride == 0, isFin v ]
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

-- ---- 画素の道具：小さな画像を配列で計算して、拡大して描く（たくさんの点を 1 つずつ描くより速い）
-- showPix x y w h iw ih f：iw × ih の画像（f x y = その画素の色 0〜255）を、左上 (x, y)・大きさ w × h で描く
showPix :: Float -> Float -> Float -> Float -> Int -> Int -> (Int -> Int -> RGB) -> Picture
showPix x y w h iw ih f = placePix x y w h iw ih (pixPic iw ih f)

-- 画像だけ先に作っておく（データが変わったときだけ作り直して World にしまう）
pixPic :: Int -> Int -> (Int -> Int -> RGB) -> Picture
pixPic iw ih f = let q v = fromIntegral (c8 v) in pixelImage iw ih 1 (\i j -> let (r, g, b) = f i j in (q r, q g, q b))

-- 作っておいた iw × ih の画像を、左上 (x, y)・大きさ w × h で置く
placePix :: Float -> Float -> Float -> Float -> Int -> Int -> Picture -> Picture
placePix x y w h iw ih img = Translate (x + w / 2) (y + h / 2) (Scale (w / i2f iw) (negate (h / i2f ih)) img)

-- 0〜1 の明るさ（長さ iw × ih の配列）を灰色の画像で
showGray :: Float -> Float -> Float -> Float -> Int -> Int -> U.Vector Double -> Picture
showGray x y w h iw ih v = showPix x y w h iw ih (\i j -> let g = f2 (255 * (v U.! (j * iw + i))) in (g, g, g))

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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col lid else col errc)
