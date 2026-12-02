-- ============================================
-- 80-02 届きうる範囲（到達可能集合）─ 今の位置と速度から、1〜3 秒後にロボットが「いるかもしれない」場所の全部。
-- ロボットは加速度で動く（2 重積分器）。加速度は x・y それぞれ ±A まで、速さは ±V まで。0.25 秒ごとに加速度を変えられる。
-- ① たくさんのサンプル：加速度の列を乱数で 400 通り引いて、行き先の点を描く（どこまで届くかの「例」）
-- ② 箱の伝播：区間（下限と上限）のまま 0.25 秒ずつ計算すると、全部をふくむ箱が一度で求まる（もれがない「保証」）
-- 人（マウス）の届く範囲 = 腕の長さ + 歩く速さ × 時間。ロボットの箱と重なる時間があれば危ない → ロボットは減速する
-- （「何 % の確率でいるか」の地図はシリーズ 79 の 07。ここは「確率 0 ではない場所の全部」を集合で囲む）
-- 操作：1 2 3 何秒後まで / ↑↓ 加速の上限 A / ← → 人の歩く速さ / マウス 人の位置 / スペース 一時停止 / R 最初から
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

dt2 :: Double
dt2 = 0.25                                    -- ★ 加速度を変える間隔（秒）

nSamp :: Int
nSamp = 400                                   -- ★ サンプルの数

accs, hspd :: [Double]
accs = [0.5, 1, 2, 3]                         -- ★ 加速の上限 A の候補（m/s²）
hspd = [0.5, 1.0, 1.6]                        -- ★ 人の歩く速さの見積もり（m/s）

vlim, reach, w2, h2 :: Double
vlim = 1.2                                    -- ★ ロボットの速さの上限（各軸、m/s）
reach = 0.7                                   -- ★ 人の腕の長さ（m）
w2 = 7                                        -- 床（m）
h2 = 5.6

px2, ox2, oy2 :: Float
px2 = 105                                     -- 画面の置き場所
ox2 = 30
oy2 = 120

-- 箱 [x 下限, x 上限, y 下限, y 上限]
data Box = Box { bxl, bxh, byl, byh :: !Double }

data World = World
  { wHor    :: !Int
  , wAcc    :: !Int
  , wHs     :: !Int
  , wPaused :: !Bool
  , wP, wV  :: !V2                            -- ロボットの位置と速度
  , wT      :: !Double
  , wPerson :: !V2
  , wPts    :: [V2]
  , wBoxes  :: [Box]
  , wDanger :: [Bool]
  , wHist   :: Seq.Seq Double
  , wTest   :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "80-02 Reachable sets" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \env _ w -> pure (step env w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = resetBot (World 2 1 1 False (0, 0) (0, 0) 0 (5.3, 2.4) [] [] [] Seq.empty [])

resetBot :: World -> World
resetBot w = w { wP = (1.2, 1.4), wV = (0.6, 0.2), wT = 0, wHist = Seq.empty }

-- ロボットのふだんの見回りの道（だ円）
patrolPt :: Double -> V2
patrolPt t = (3.5 + 2.4 * cos (t * 0.35), 2.8 + 1.7 * sin (t * 0.35))

-- 1 軸・0.25 秒：速さの上限で切ってから進む（台形の公式）。サンプルも箱も同じ式を使う
axisStep :: Double -> Double -> Double -> (Double, Double)
axisStep x v a = let v1 = clampv (v + a * dt2) (negate vlim) vlim in (x + ((v + v1) / 2) * dt2, v1)

nSteps :: Double -> Int
nSteps t = jsRound (t / dt2)

-- 箱の伝播：[下限, 上限] を軸ごとに。上限は「ずっと +A」、下限は「ずっと −A」でちょうど届く。0.25 秒ごとの箱
boxProp :: V2 -> V2 -> Double -> Double -> [Box]
boxProp (p0, p1) (v0, v1) a t = drop 1 (map toBox (take (nSteps t + 1) (iterate stepB ((p0, p0, v0, v0), (p1, p1, v1, v1)))))
  where
    one (xl, xh, vl, vh) = let (lo0, lo1) = axisStep xl vl (negate a)
                               (hi0, hi1) = axisStep xh vh a
                           in (lo0, hi0, lo1, hi1)
    stepB (bx, by) = (one bx, one by)
    toBox ((xl, xh, _, _), (yl, yh, _, _)) = Box xl xh yl yh

-- 乱数で加速度の列を引いて、行き先を集める（4 回に 1 回は ±A の端だけの列）
sampleReach :: V2 -> V2 -> Double -> Double -> Int -> R [V2]
sampleReach (p0, p1) (v0, v1) a t n = mapM one [0 .. n - 1]
  where
    one s = do
      let edge = s `mod` 4 == 0
          pick = if edge then fmap (\u -> if u < 0.5 then negate a else a) rnd else rndRange (negate a) a
      ((x, _), (y, _)) <- foldlR (\(xs, ys) _ -> do
                             ax <- pick
                             ay <- pick
                             pure (uncurry axisStep xs ax, uncurry axisStep ys ay)) ((p0, v0), (p1, v1)) [1 .. nSteps t]
      pure (x, y)

-- 箱と円が重なるか（箱の中で円の中心にいちばん近い点）
boxDiskHit :: Box -> V2 -> Double -> Bool
boxDiskHit b (c0, c1) r = let qx = clampv c0 (bxl b) (bxh b)
                              qy = clampv c1 (byl b) (byh b)
                          in hypot (qx - c0) (qy - c1) <= r

step :: Env -> World -> World
step env w0 =
  let a = at' accs (wAcc w0) 1
      hs = at' hspd (wHs w0) 1
      (mx, my) = mouseP env
      person = if mx > ox2 && mx < ox2 + f2 w2 * px2 && my > oy2 && my < oy2 + f2 h2 * px2
                 then (realToFrac ((mx - ox2) / px2), h2 - realToFrac ((my - oy2) / px2)) else wPerson w0
      hor = i2d (wHor w0)
      boxes = boxProp (wP w0) (wV w0) a hor
      danger = [ boxDiskHit b person (reach + hs * i2d (k + 1) * dt2) | (k, b) <- zip [0 :: Int ..] boxes ]
      hit = or danger
      w1 = if wPaused w0 then w0 else
             -- ロボット：見回りの道の点を追う。届きうる範囲が人と重なるときは、ゆっくり
             let t = wT w0 + 1 / 60
                 (tg0, tg1) = patrolPt t
                 sl = if hit then 0.25 else 1
                 axis tg p v = let want = clampv (1.2 * (tg - p)) (negate vlim * sl) (vlim * sl)
                                   dv = clampv (want - v) (negate a / 60) (a / 60)
                                   v' = clampv (v + dv) (negate vlim) vlim
                               in (clampv (p + v' / 60) 0 w2, v')
                 (px', vx') = axis tg0 (fst (wP w0)) (fst (wV w0))
                 (py', vy') = axis tg1 (snd (wP w0)) (snd (wV w0))
                 h0 = wHist w0 Seq.|> (if hit then 1 else 0)
             in w0 { wT = t, wP = (px', clampv py' 0 h2), wV = (vx', vy'), wHist = if Seq.length h0 > 600 then Seq.drop 1 h0 else h0 }
      -- 毎コマ同じ乱数の列 → 点がなめらかに動く
      pts = withSeed 2024 (sampleReach (wP w1) (wV w1) a hor nSamp)
  in w1 { wPerson = person, wBoxes = boxes, wDanger = danger, wPts = pts }

draw :: Env -> World -> Picture
draw env w = view env
  [ navyBoard env
  , hudTitle env "Reachable sets: where the robot might be 1-3 s from now, by samples and by boxes"
      "1 2 3 how many seconds ahead   Up/Down acceleration limit A   <- -> human walking speed   Mouse human position   Space pause   R start over"
  -- ---- 床
  , panelBox ox2 oy2 (f2 w2 * px2) (f2 h2 * px2)
  , Color (colA 120 dimc) (Pictures [ Line [p, q] | (k, p, q) <- zip3 [0 :: Int ..] pp (drop 1 pp), even k ])
  , Pictures (reverse [ boxPic (at' (wDanger w) k False) (k == nb - 1) b | (k, b) <- zip [0 ..] (wBoxes w) ])
  , Color (colA 160 sky) (Pictures [ circleAt (sx q0) (sy q1) 4 | (q0, q1) <- wPts w ])
  , Color (col lilac) (clippedCircle 2 (sx pe0) (sy pe1) (f2 pr * px2))
  , Color (colA 140 lilac) (clippedCircle 1 (sx pe0) (sy pe1) (f2 reach * px2))
  , Color (col lilac) (circleAt (sx pe0) (sy pe1) 20)
  , sayM "H" (sx pe0) (sy pe1) 14 (col bgc)
  , Color (col bgc) (circleAt (sx b0) (sy b1) 26)
  , Color (col ink) (circleAt (sx b0) (sy b1) 22)
  , Color (col amb) (arrowLine 3 (sx b0) (sy b1) (sx (b0 + fst (wV w))) (sy (b1 + snd (wV w))) 9)
  , legend (ox2 + 10) (oy2 + f2 h2 * px2 + 22)
      [ (sky, show nSamp ++ " random destinations (" ++ show (wHor w) ++ " s ahead)", False)
      , (grn, "box propagation (thick = " ++ show (wHor w) ++ " s ahead, dashed = on the way)", False)
      , (lilac, "where the human can reach in " ++ show (wHor w) ++ " s (arm + walking speed x time)", False) ]
  -- ---- 右：数と重なり
  , panelBox rx 120 450 220
  , note (show (wHor w) ++ " s box: " ++ fmtN (bxh lb - bxl lb) 2 ++ " m wide x " ++ fmtN (byh lb - byl lb) 2 ++ " m tall") (rx + 16) 150 ink 16
  , note ("A = " ++ jsNum a ++ " m/s^2   speed limit " ++ jsNum vlim ++ " m/s per axis") (rx + 16) 178 ink 14
  , note ("human walking speed = " ++ jsNum hs ++ " m/s, arm " ++ jsNum reach ++ " m") (rx + 16) 204 ink 14
  , note (if hit then "Overlap ahead -> danger: robot slows down" else "No overlap at any time -> normal speed") (rx + 16) 238 (if hit then amb else grn) 16
  , note ("all sample points are inside the box: " ++ (if inside then "OK" else "x")) (rx + 16) 268 (if inside then grn else coral) 14
  , note "Samples = examples; box = guarantee that covers all" (rx + 16) 296 dimc 14
  , note "Overlap per time (circle = no, square = yes)" (rx + 16) 322 dimc 14
  , Pictures [ if d then Color (col amb) (rectTL x 330 20 20) else Color (col grn) (ringAt (x + 10) 340 18 2)
             | (k, d) <- zip [0 :: Int ..] (wDanger w), let x = rx + 20 + i2f k * 34 ]
  , Pictures [ note (fmtN (i2d (k + 1) * dt2) 2) (rx + 16 + i2f k * 34) 368 dimc 14
             | k <- [0 .. length (wDanger w) - 1], length (wDanger w) <= 8 || odd k ]
  , plotAxes g "last 10 s" "overlap yes (1) / no (0)" [] [0, 1]
  , drawCurve g (toList (wHist w)) amb 2
  , note "Box width = gap between always +A and always -A." rx 610 ink 14
  , note "It grows about like A.t^2 over time t (until the speed limit)." rx 632 ink 14
  , note "Even a standing human can walk: reach grows as speed x t." rx 654 ink 14
  , if wPaused w then note "paused" rx 690 amb 16 else Blank
  , drawSelfTest env (wTest w) ]
  where
    a = at' accs (wAcc w) 1
    hs = at' hspd (wHs w) 1
    sx x = ox2 + f2 x * px2
    sy y = oy2 + f2 (h2 - y) * px2
    pp = [ (sx q0, sy q1) | i <- [0 .. 90 :: Int], let (q0, q1) = patrolPt ((i2d i / 90) * (2 * pi) / 0.35) ]
    nb = length (wBoxes w)
    boxPic d lst b =
      let c = if d then amb else grn
          (x1, x2, y1, y2) = (sx (bxl b), sx (bxh b), sy (byl b), sy (byh b))
      in if lst then Color (col c) (frameTL 3 x1 y2 (x2 - x1) (y1 - y2))
         else Color (colA 110 c) (Pictures [dashLine 1 x1 y1 x2 y1 4 4, dashLine 1 x1 y2 x2 y2 4 4, dashLine 1 x1 y1 x1 y2 4 4, dashLine 1 x2 y1 x2 y2 4 4])
    (pe0, pe1) = wPerson w
    pr = reach + hs * i2d (wHor w)
    floorPoly = [(ox2, oy2), (ox2 + f2 w2 * px2, oy2), (ox2 + f2 w2 * px2, oy2 + f2 h2 * px2), (ox2, oy2 + f2 h2 * px2)]
    -- 人の円は床の中だけに描く
    clippedCircle wt cx cy r =
      let ps = [ (cx + r * cos t, cy + r * sin t) | k <- [0 .. 72 :: Int], let t = 2 * pi * i2f k / 72 ]
      in Pictures [ lineW wt p q | (p0, q0) <- zip ps (drop 1 ps), (p, q) <- clipSegPoly floorPoly p0 q0 ]
    (b0, b1) = wP w
    rx = 800
    lb = lastOr (Box 0 0 0 0) (wBoxes w)
    hit = or (wDanger w)
    inside = all (\(q0, q1) -> q0 >= bxl lb - 1e-9 && q0 <= bxh lb + 1e-9 && q1 >= byl lb - 1e-9 && q1 <= byh lb + 1e-9) (wPts w)
    g = G (rx + 40) 430 410 120 0 600 0 1

event :: Env -> Event -> World -> IO World
event _ ev w = case ev of
  EventKey (Char ch) Down _ _
    | ch `elem` "123" -> pure w { wHor = fromEnum ch - fromEnum '0' }
    | ch == 'r' || ch == 'R' -> pure (resetBot w)
  EventKey (SpecialKey KeyUp) Down _ _ -> pure w { wAcc = min (length accs - 1) (wAcc w + 1) }
  EventKey (SpecialKey KeyDown) Down _ _ -> pure w { wAcc = max 0 (wAcc w - 1) }
  EventKey (SpecialKey KeyRight) Down _ _ -> pure w { wHs = min (length hspd - 1) (wHs w + 1) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure w { wHs = max 0 (wHs w - 1) }
  EventKey (SpecialKey KeySpace) Down _ _ -> pure w { wPaused = not (wPaused w) }
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 1 → 3 秒にすると、箱はどれくらい大きくなる？ 2 倍？ 4 倍？
-- 2. A を大きくすると、すばやく向きを変えられる → 届きうる範囲も広い。危なさとの関係は？
-- 3. 人の歩く速さを 1.6 m/s にすると、ロボットが減速する時間はどれくらい増える？
-- 4. nSamp を 20 にすると、箱の角のあたりの点がなくなる。サンプルだけで「安全」と言うと何がまずい？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let p = (2, 3)
      v = (0.5, -0.3)
      a = 1
      bx = boxProp p v a 3
      b = lastOr (Box 0 0 0 0) bx
      s = withSeed 21 (sampleReach p v a 3 2000)
      (xe, ye) = foldl' (\(x, y) _ -> (uncurry axisStep x a, uncurry axisStep y (negate a))) ((fst p, fst v), (snd p, snd v)) [1 .. 12 :: Int]
      grows = and [ bxh q - bxl q >= bxh q0 - bxl q0 && byh q - byl q >= byh q0 - byl q0 | (q0, q) <- zip bx (drop 1 bx) ]
      zl = lastOr (Box 0 0 0 0) (boxProp p v 0 2)
      -- 箱と円の重なりの判定 = 細かい格子の総当たり
      ok = withSeed 22 (foldlR (\acc _ -> do
             l0 <- rndRange 0 3
             l2 <- rndRange 0 3
             d1 <- rndRange 0.1 2
             d3 <- rndRange 0.1 2
             c0 <- rndRange (-1) 5
             c1 <- rndRange (-1) 5
             r <- rndRange 0.1 1.5
             let bb = Box l0 (l0 + d1) l2 (l2 + d3)
                 brute = or [ hypot (qx - c0) (qy - c1) <= r | i <- [0 .. 60 :: Int], j <- [0 .. 60 :: Int]
                            , let qx = bxl bb + (bxh bb - bxl bb) * i2d i / 60, let qy = byl bb + (byh bb - byl bb) * i2d j / 60 ]
                 fast = boxDiskHit bb (c0, c1) r
                 dmin = hypot (clampv c0 (bxl bb) (bxh bb) - c0) (clampv c1 (byl bb) (byh bb) - c1)
             pure (acc && not (fast /= brute && abs (dmin - r) > 0.05))) True [1 .. 300 :: Int])   -- 境目ぎりぎり（格子の目の中）だけは許す
  in [ ("乱数で引いた 2000 通りの 3 秒後の行き先は、全部 箱の伝播の箱の中（1e-9）", all (\(q0, q1) -> q0 >= bxl b - 1e-9 && q0 <= bxh b + 1e-9 && q1 >= byl b - 1e-9 && q1 <= byh b + 1e-9) s)
     , ("ずっと (+A, −A) で走ると、箱の角（x 上限, y 下限）にちょうど着く（箱はもれもむだもない）", near (fst xe) (bxh b) 1e-12 && near (fst ye) (byl b) 1e-12)
     , ("箱は時間とともに大きくなる（0.25 秒ごとに、横も縦も前より広い）", grows)
     , ("加速の上限 0 なら、箱は 1 点 = 今の位置 + 速度 × 2 秒", near (bxl zl) (fst p + fst v * 2) 1e-12 && near (bxh zl) (bxl zl) 1e-12 && near (byl zl) (snd p + snd v * 2) 1e-12 && near (byh zl) (byl zl) 1e-12)
     , ("箱と人の円の重なり判定 = 格子の総当たり（300 通り）", ok) ]

-- ==================================================
-- ここから下は「安全の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（安全標識：濃い紺の地に白い文字、黄色 = 注意、緑 = 安全。色だけでなく形や線でも区別する）
type RGB = (Float, Float, Float)

bgc, ink, amb, grn, sky, coral, lilac, dimc, panelc, linec, gridc :: RGB
bgc = (11, 22, 40)                            -- 背景（濃い紺）
ink = (236, 240, 246)                         -- 文字（白）
amb = (255, 194, 51)                          -- 注意（黄色）
grn = (60, 203, 138)                          -- 安全（緑）
sky = (120, 186, 250)
coral = (255, 120, 100)
lilac = (190, 160, 250)
dimc = (140, 154, 176)
panelc = (20, 35, 60)
linec = (58, 78, 110)
gridc = (17, 31, 53)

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

-- いちばん小さい値の番号（同点なら小さい番号）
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

type V2 = (Double, Double)                    -- 2 次元の点・ベクトル

-- いちばん大きい値の番号（同点なら小さい番号。p5.js 版の argMax）
argMax :: [Double] -> Int
argMax xs = fst (foldl' (\(bi, bv) (i, v) -> if v > bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))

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

-- 別の用事で乱数を使うときは、今の位置を預けて、あとで戻す（p5.js 版の rngPush(s) … rngPop()）
withRngPush :: Int -> R a -> R a
withRngPush s m = R (\g -> (fst (runR m (rngOf s)), g))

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

-- ---- グラフの道具：G { 左上 x y, 幅 w, 高さ h, x の範囲 x0〜x1, y の範囲 y0〜y1 }
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX :: G -> Double -> Float
gX g v = gx g + f2 (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g

gY :: G -> Double -> Float
gY g v = gy g + gh g - f2 (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

-- 枠と目盛り（目盛りの数は有効数字 4 桁）、x 軸と y 軸の名前
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures
  [ Color (col panelc) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Color (col linec) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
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

-- 凡例：items = [(色, 名前, 点線か)]
legend :: Float -> Float -> [(RGB, String, Bool)] -> Picture
legend x y items = Pictures
  [ Pictures [ Color (col c) (if dsh then dashLine 3 x yy (x + 18) yy 4 3 else lineW 3 (x, yy) (x + 18, yy)), sayLM s (x + 26) yy 14 (col ink) ]
  | (k, (c, s, dsh)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]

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

-- 紺の地にうすい方眼
navyBoard :: Env -> Picture
navyBoard env =
  let w = envW env
      h = envH env
      grid = [ Line [(x, 0), (x, h)] | k <- [0 .. floor (w / 40) :: Int], let x = i2f k * 40 ]
          ++ [ Line [(0, y), (w, y)] | k <- [0 .. floor (h / 40) :: Int], let y = i2f k * 40 ]
  in Pictures [Color (col bgc) (rectTL 0 0 w h), Color (col gridc) (Pictures grid)]

-- 線分 a–b を多角形 poly の中だけに切る（多角形はへこんでいてもよい）
clipSegPoly :: [(Float, Float)] -> (Float, Float) -> (Float, Float) -> [((Float, Float), (Float, Float))]
clipSegPoly poly (ax, ay) (bx, by) =
  let dx = bx - ax
      dy = by - ay
      edges = zip poly (drop 1 poly ++ take 1 poly)
      cut ((px, py), (qx, qy)) =
        let ex = qx - px
            ey = qy - py
            den = dx * ey - dy * ex
        in if abs den < 1e-9 then [] else
             let t = ((px - ax) * ey - (py - ay) * ex) / den
                 s = ((px - ax) * dy - (py - ay) * dx) / den
             in [t | t > 0, t < 1, s >= 0, s <= 1]
      ts = sortBy compare (0 : 1 : concatMap cut edges)
      pt t = (ax + dx * t, ay + dy * t)
  in [ (pt t0, pt t1) | (t0, t1) <- zip ts (drop 1 ts), t1 - t0 > 1e-6, insidePoly poly (pt ((t0 + t1) / 2)) ]

insidePoly :: [(Float, Float)] -> (Float, Float) -> Bool
insidePoly poly (x, y) = odd (length [ () | ((x1, y1), (x2, y2)) <- zip poly (drop 1 poly ++ take 1 poly)
                                          , (y1 > y) /= (y2 > y), x < x1 + (y - y1) * (x2 - x1) / (y2 - y1) ])

-- 黄色と紺のしま模様（立ち入り禁止の印）。しまは多角形 poly の中だけ。bx by bw bh = しまを引く範囲（外わくの長方形）
hazardPoly :: [(Float, Float)] -> Float -> Float -> Float -> Float -> Color -> Float -> Picture
hazardPoly poly x y w h c gap0 =
  let gap = if gap0 <= 0 then 16 else gap0
      ss = takeWhile (< w + h) (iterate (+ gap) (negate h))
  in Color c (Pictures [ lineW (gap * 0.45) p q | s <- ss, (p, q) <- clipSegPoly poly (x + s, y + h) (x + s + h, y) ])

-- 長方形（round なら楕円）の中を紺でぬって、しまを引く（p5.js 版の hazardRect）
hazardRect :: Float -> Float -> Float -> Float -> Color -> Float -> Bool -> Picture
hazardRect x y w h c gap rnd' =
  if not (w > 1 && h > 1) then Blank else
    let poly = if rnd' then [ (x + w / 2 + w / 2 * cos a, y + h / 2 + h / 2 * sin a) | k <- [0 .. 47 :: Int], let a = 2 * pi * i2f k / 48 ]
               else [(x, y), (x + w, y), (x + w, y + h), (x, y + h)]
    in Pictures [Color (col bgc) (Polygon poly), hazardPoly poly x y w h c gap]

-- 矢印（太さ wt、先の大きさ hs。長さ 0.5 以下なら描かない）
arrowLine :: Float -> Float -> Float -> Float -> Float -> Float -> Picture
arrowLine wt x1 y1 x2 y2 hs =
  let l = hyp (x2 - x1) (y2 - y1)
      ux = (x2 - x1) / l
      uy = (y2 - y1) / l
  in if not (l > 0.5) then Blank else
       Pictures [ lineW wt (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
                , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ]

-- 点線（太さ wt、線 on、すき間 off ピクセル）
dashLine :: Float -> Float -> Float -> Float -> Float -> Float -> Float -> Picture
dashLine wt x1 y1 x2 y2 on off =
  let l = hyp (x2 - x1) (y2 - y1)
      per = on + off
      p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)
  in if not (l > 0) || not (per > 0) then Blank else
       Pictures [ lineW wt (p s) (p (min l (s + on))) | s <- takeWhile (< l) (iterate (+ per) 0) ]

-- 点線の折れ線
dashPath :: Float -> Float -> Float -> [(Float, Float)] -> Picture
dashPath wt on off pts = Pictures [ dashLine wt x1 y1 x2 y2 on off | ((x1, y1), (x2, y2)) <- zip pts (drop 1 pts) ]

-- 画面の文字は ASCII だけ（∞ や − などは近い ASCII に直す）
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '∞' -> "inf"; '−' -> "-"; '×' -> "x"; '≈' -> "~"; '≤' -> "<="; '≥' -> ">="; '→' -> "->"; '←' -> "<-"
          '·' -> "."; '…' -> "..."; '✓' -> "OK"; '✗' -> "x"; 'π' -> "pi"; 'α' -> "alpha"; 'β' -> "beta"; 'θ' -> "theta"
          'ω' -> "omega"; 'τ' -> "tau"; 'Δ' -> "d"; '°' -> " deg"; '²' -> "^2"; '³' -> "^3"; 'μ' -> "mu"; '±' -> "+-"
          'σ' -> "s"; 'φ' -> "phi"; 'ψ' -> "psi"; 'ε' -> "eps"; 'γ' -> "gamma"; 'λ' -> "lambda"; 'η' -> "eta"
          'Σ' -> "sum "; '√' -> "sqrt"; '≠' -> "!="; '↑' -> "^"; '↓' -> "v"; '≪' -> "<<"; '⇔' -> "<->"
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

-- パネル（p5.js 版の枠つきの長方形）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Pictures [Color (col panelc) (rectTL x y w h), Color (col linec) (frameTL 1 x y w h)]

-- 左上の見出しと操作の説明（説明は幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (say t 30 38 22 (col ink) : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])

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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col grn else col coral)
