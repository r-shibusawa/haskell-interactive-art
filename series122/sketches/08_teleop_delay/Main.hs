-- ============================================
-- 08 遅れのある遠隔操作 ─ 遠い部屋のロボットの手を、画面を見て動かす。画面に見えるのは、いつも少し前の姿（往復の遅れ T 秒）。
-- 見たままを追いかけつづけると、行きすぎてゆれる。ずれに比例して動かす強さを k とすると、k × T が π/2（約 1.57）をこえると、ゆれが育つ。
-- 人は自然に「少し動かして、画面が落ちつくのを待つ」やり方に変える。ゆれないが、時間がかかる。もう 1 つの道：送った命令から「今の姿」を計算して重ねる。
-- 遅れは行きと帰りをまとめて 1 つにした。操作する人は合成で、この教材で決めた模型。きざみ 1/200 秒（命令はきざみの間は一定なので、式どおりに進む）。
-- 1〜3 やり方　← → 遅れ　↑↓ 動かす強さ k　M 計算の模型をずらす　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Exception (evaluate)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.|.))
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (find, foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

ways :: [String]
ways = ["keep chasing", "move and wait", "show the prediction"]

dt0, topV, hitR :: Double                     -- きざみ（秒）、いちばん速い手の動き（m/秒）、入ったとみなすずれ（m）
dt0 = 1 / 200
topV = 0.5
hitR = 0.02

type V2 = (Double, Double)

pegs :: [V2]                                  -- ★ 木の輪をかける棒の場所（m）
pegs = [(0.18, 0.25), (0.82, 0.18), (0.3, 0.62), (0.86, 0.6), (0.55, 0.36)]

-- ---- 遠くの手と、T 秒ぶんの昔の姿・命令（buf は 1 きざみにつき x, y, 命令 x, 命令 y の 4 つ）
data Op = Op { oX, oY :: !Double, oN, oI :: !Int, sumX, sumY, seeX, seeY, ghX, ghY :: !Double, plV :: !Moving, oWait, oT, oCalm :: !Double, oRng :: !Rng }
data Moving = Still | Moving !Double !Double !Double          -- 「動かして待つ」の、動かしている速さと残りの時間
type Buf = U.Vector Double

newOp :: V2 -> Double -> Rng -> Op
newOp (x, y) late = Op x y (max 1 (jsRound (late / dt0))) 0 0 0 x y x y Still (late + 0.3) 0 0

newBuf :: Op -> Buf
newBuf o = U.concat (replicate (oN o) (U.fromList [oX o, oY o, 0, 0]))

stepOp :: M.MVector s Double -> V2 -> Int -> Double -> Double -> Op -> ST s Op      -- 目ざす所、やり方、強さ k、本当の動き ÷ 計算の模型の動き（1 なら模型どおり）
stepOp buf (tx, ty) way k wrong o = do
  let i = 4 * oI o
  sx <- M.unsafeRead buf i
  sy <- M.unsafeRead buf (i + 1)
  cx <- M.unsafeRead buf (i + 2)
  cy <- M.unsafeRead buf (i + 3)
  let gx' = sx + sumX o                       -- 見えている姿 + まだ画面に出ていない命令ぜんぶ
      gy' = sy + sumY o
      chase px py = let { a = k * (tx - px); b = k * (ty - py); l = hypD a b } in if l > topV then Vel (a * topV / l) (b * topV / l) else Vel a b
      still = Still
      Act (Vel ux uy) pl wt rg
        | way == 1 = case plV o of
            Moving vx' vy' left -> let { d = min dt0 left / dt0; left' = left - dt0 } in Act (Vel (vx' * d) (vy' * d)) (if left' <= 1e-9 then still else Moving vx' vy' left') (if left' <= 1e-9 then 0 else oWait o) (oRng o)
            Still ->
              let { w = oWait o + dt0; dx = tx - sx; dy = ty - sy; l = hypD dx dy }
              in if w > i2d (oN o) * dt0 + 0.5 && l > hitR * 0.7
                   then let { (z, r) = runRand randn (oRng o); miss = 1 + 0.18 * z; tm = max 0.15 (l / topV * 1.25) } in Act (Vel 0 0) (Moving (dx * miss / tm) (dy * miss / tm) tm) w r
                   else Act (Vel 0 0) still w (oRng o)
        | way == 2 = Act (chase gx' gy') still (oWait o) (oRng o)
        | otherwise = Act (chase sx sy) still (oWait o) (oRng o)
      px' = oX o + wrong * ux * dt0
      py' = oY o + wrong * uy * dt0
  M.unsafeWrite buf i (oX o)
  M.unsafeWrite buf (i + 1) (oY o)
  M.unsafeWrite buf (i + 2) ux
  M.unsafeWrite buf (i + 3) uy
  pure $! Op px' py' (oN o) (if oI o + 1 >= oN o then 0 else oI o + 1) (sumX o + (ux - cx) * dt0) (sumY o + (uy - cy) * dt0) sx sy gx' gy' pl wt (oT o + dt0) (if hypD (tx - px') (ty - py') < hitR then oCalm o + dt0 else 0) rg

data Vel = Vel !Double !Double                  -- 命令（手の速さ）
data Act = Act !Vel !Moving !Double !Rng       -- 1 きざみで決めること：命令、動かし方、待った時間、乱数

hypD :: Double -> Double -> Double
hypD a b = sqrt (a * a + b * b)

timeTo :: Int -> Double -> Double -> Double -> Double          -- 0.5 m 先に入って、0.4 秒とどまるまでの時間（20 秒で打ち切り）
timeTo way late k wrong = go (0 :: Int) (rngOf 801) 0
  where
    n = if way == 1 then 4 else 1
    go q r !s | q >= n = s / i2d n
              | otherwise = let o = trial r in go (q + 1) (oRng o) (s + oT o)
    trial r = runST (do { let { o0 = newOp (0, 0) late r }; b <- U.thaw (newBuf o0); loop b o0 })
    loop :: M.MVector s Double -> Op -> ST s Op
    loop b o | oT o < 20 && oCalm o < 0.4 = stepOp b (0.4, 0.3) way k wrong o >>= loop b
             | otherwise = pure o

type Curves = [U.Vector Double]               -- やり方ごとの、遅れ 0〜1.6 秒の 17 点

curvesOf :: Double -> Double -> Curves
curvesOf k wrong = forceV [ U.generate 17 (\i -> timeTo q (max dt0 (0.1 * i2d i)) k wrong) | q <- [0, 1, 2] ]
  where forceV vs = foldr (\v r -> U.sum v `seq` r) () vs `seq` vs

data World = World { way :: !Int, late, gain, wrong :: !Double, op :: !Op, buf :: !Buf, goal :: !Int, clock, rest :: !Double, trail :: ![V2], took :: ![Double], rings :: ![Int], curves :: !Curves, held :: !Int, auto :: !Bool }   -- trail と took は新しい順

start08 :: World
start08 = fresh (World 0 1 1.6 1 o0 (newBuf o0) 0 0 0 [] [] [] (curvesOf 1.6 1) 0 True) where o0 = newOp (0.5, 0.42) 1 (rngOf 88)

fresh :: World -> World
fresh w = w { goal = 0, op = o, buf = newBuf o, trail = [], took = [], rings = map (const 0) pegs, rest = 0 } where o = newOp (0.5, 0.42) (late w) (rngOf 88)

setLate, setGain :: Double -> World -> World
setLate v w = w { late = t, op = o, buf = newBuf o, took = [] } where { t = clampv (r1 v) 0 1.6; o = newOp (oX (op w), oY (op w)) t (oRng (op w)) }
setGain v w = w { gain = v, curves = curvesOf v (wrong w) }

main :: IO ()
main = runSketch (sketch "122-08 Remote work with a delay" start08)
  { skBack = col buna
  , skStart = \_ -> printSelfTest selfTest >> evaluate start08
  , skStep = \_ dt w -> evaluate (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "teleop-delay" env (scene env w) >> pure w
      k -> evaluate (onEvent env ev k w) }

goalOf :: World -> V2
goalOf w = at' pegs (goal w) (0.5, 0.4)

step :: Double -> World -> World
step dt w0 = go (1 :: Int) w1 { rest = rest w1 + dt }
  where
    w1 = (case turnOf 14 (clock w0) dt of { Just k | auto w0 -> fresh w0 { way = k `mod` 3 }; _ -> w0 }) { clock = clock w0 + dt }
    go n w
      | rest w < dt0 || n > 40 = w
      | oCalm o > 0.4 = go (n + 1) w' { op = o { oT = 0, oCalm = 0 }, took = take 5 (oT o : took w), rings = modifyAt (goal w) (\r -> r `mod` 3 + 1) (rings w), goal = (goal w + 1) `mod` length pegs }
      | otherwise = go (n + 1) w'
      where { (o, b) = runST (do { m <- U.thaw (buf w); q <- stepOp m (goalOf w) (way w) (gain w) (wrong w) (op w); v <- U.unsafeFreeze m; pure (q, v) })
            ; w' = w { rest = rest w - dt0, op = o, buf = b, trail = if n `mod` 3 == 0 then take 500 ((oX o, oY o) : trail w) else trail w } }

scene :: Env -> World -> Picture
scene env w = screen env "Remote work with a delay" "1-3 ways to steer   LEFT RIGHT delay   UP DOWN strength k   M make the prediction wrong   A auto   R restart   S save" "How the operator steers is a model made up for this lesson" (auto w) b (room b w) (side env w)
  where (b, _) = stage env 0.62

claw :: Float -> RGB -> (Float, Float) -> Picture             -- ロボットの手（大きさ 44）
claw a c (x, y) = Pictures [ bandArc a c x y 44 7 0.6 (2 * pi - 0.6), ell a c (x - 22) y 16 16 ]

room :: Box -> World -> [Picture]
room b@(x, y, w, h) wd =
  [ boxA 255 (44, 54, 66) x y w h, roundA 255 (236, 216, 184) 8 (mX v (-0.23)) (mY v (-0.22)) (1.5 * k) (1.24 * k) ]
  ++ [ seg 255 1 (214, 188, 148) p (mY v (-0.22)) p (mY v 1.02) | i <- [-2 .. 12 :: Int], let p = mX v (i2d i / 10) ] ++ [ seg 255 1 (214, 188, 148) (mX v (-0.23)) p (mX v 1.27) p | i <- [-2 .. 10 :: Int], let p = mY v (i2d i / 10) ]
  ++ concat [ [ dotA (90 + 50 * d2f (sin (clock wd * 4))) oudo px py 74 | i == goal wd ] ++ [ ringAt 255 6 c px py (44 - i2f r * 11) | (r, c) <- take n (ixs [(190, 120, 70), (222, 160, 96), (150, 96, 60)]) ] ++ [ dotA 255 bunad px py 14, dotA 255 (120, 84, 50) px py 6 ] | (i, (q, n)) <- ixs (zip pegs (rings wd)), let (px, py) = pt q ]
  ++ [ linePA 120 2.5 tetsu (map pt (trail wd)), seg 200 9 tetsu (rx - 22) ry (min (rx - 22) (mX v (-0.23))) ry, claw 255 tetsud real ]
  ++ [ dashP 255 5 5 3 oudo (arcPts gx' gy' 58 58 0 (2 * pi)) | way wd == 2 ] ++ [ claw 140 aka old ]
  ++ (if hypF (rx - ox) (ry - oy) > 34 then [ sayTag b "really now" rx (ry - 24) tetsud, sayTag b "seen on the screen" ox (oy + 62) akad ] else [])
  ++ [ say "the far room, from above" (x + 18) (y + 28) panelc 14 L, sayFit msg (x + w - 18) (y + 28) mc 14 R (w - 230), uncurry (drawChips ways (way wd)) (chipsAt b) ]
  where
    v0 = fitView (x + 16, y + 40, w - 32, h - 96) 1.5 1.24        -- 棒のまわりに、行きすぎてもよい広さを取る
    k = vk v0
    v = v0 { vx = vx v0 + 0.23 * k, vy = vy v0 + 0.22 * k }
    pt (p, q) = (mX v p, mY v q)
    o = op wd
    real@(rx, ry) = pt (oX o, oY o)
    old@(ox, oy) = pt (seeX o, seeY o)
    (gx', gy') = pt (ghX o, ghY o)
    kt = gain wd * i2d (oN o) * dt0
    (msg, mc) = case (way wd, plV o) of
      (1, Moving {}) -> ("moving", (255, 214, 130))
      (1, _) -> ("waiting for the screen to settle", panelc)
      (2, _) -> ("steers by the predicted position", panelc)
      _ -> if kt > pi / 2 then ("k x T = " ++ fmtN kt 2 ++ " > 1.57: the swing grows", (255, 160, 130)) else ("k x T = " ++ fmtN kt 2 ++ " < 1.57", panelc)

chipsAt :: Box -> (Float, Float)
chipsAt (x, y, _, h) = (x + 16, y + h - 42)

knobs :: Env -> [Knob]
knobs env = [ Knob (x + 20) yy (w - 40) 0 1.6, Knob (x + 20) (yy + 48) (w - 40) 0.4 4 ] where { (_, (x, y, w, h)) = stage env 0.62; yy = y + 56 + h * 0.33 + 170 }

side :: Env -> World -> Picture
side env wd = Pictures (
  [ sheet x y w h "Time to get in, 0.5 m away", plotAxes g "round-trip delay T (s)" "time (s)" [0, 0.4, 0.8, 1.2, 1.6] [0, 5, 10, 15, 20] ]
  ++ (if lim < 1.6 then [ dashL aka 1.5 (gX g lim) (gy g) (gX g lim) (gy g + gh g), say "k T = pi/2" (gX g lim + (if lim > 1.1 then -5 else 5)) (gy g + gh g - 8) akad 14 (if lim > 1.1 then R else L) ] else [])
  ++ [ drawCurve g c (if q == way wd then 4 else 2) [ (0.1 * i2d i, t) | (i, t) <- ixs (U.toList ts) ] | (q, (c, ts)) <- ixs (zip cs (curves wd)) ]
  ++ [ dotA 255 (at' cs (way wd) aka) (gX g (late wd)) (gY g here) 13, legend (x + 18) (gy g + gh g + 52) (zip cs ways), say "cut at 20 s" (x + w - 16) (gy g + gh g + 57) dimc 14 R
     , sayFit "time for one ring (recent)" (x + 16) yy ink 14 L (w - 90), say (if null (took wd) then "-" else fmtN (meanOf (took wd)) 1 ++ " s") (x + w - 16) yy ink 15 R ]
  ++ [ drawKnob k (held wd == i) v nm s | (i, (k, (v, nm, s))) <- zip [1 ..] (zip (knobs env) [(late wd, "round-trip delay T", fmtN (late wd) 1 ++ " s"), (gain wd, "strength k", fmtN (gain wd) 1 ++ " /s")]) ]
  ++ [ sayFit (if wrong wd == 1 then "prediction model: exactly like the real one" else "wrong model: the real one moves 35 % more") (x + 16) (yy + 126) (if wrong wd == 1 then dimc else akad) 14 L (w - 32) ])
  where
    (_, (x, y, w, h)) = stage env 0.62
    g = G { gx = x + 46, gy = y + 56, gw = w - 66, gh = h * 0.33, gx0 = 0, gx1 = 1.6, gy0 = 0, gy1 = 20 }
    cs = [aka, ink, oudo]
    lim = pi / 2 / gain wd
    yy = gy g + gh g + 126
    here = let { i = clampv (late wd / 0.1) 0 16; a = floorI i; c = at' (curves wd) (way wd) (U.replicate 17 0); p = c U.! a; q = c U.! min 16 (a + 1) } in p + (q - p) * (i - i2d a)

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start08
  Ch 'm' -> let u = if wrong w == 1 then 1.35 else 1 in (fresh m { wrong = u }) { curves = curvesOf (gain w) u }
  ArrR -> setLate (late w + 0.1) m
  ArrL -> setLate (late w - 0.1) m
  ArrU -> setGain (min 4 (gain w + 0.2)) m
  ArrD -> setGain (max 0.4 (gain w - 0.2)) m
  _ | d >= 1 && d <= 3 -> fresh m { way = d - 1 }
    | Just c <- clickOf env ev >>= uncurry (chipHit ways) (chipsAt (fst (stage env 0.62))) -> fresh m { way = c }
  _ -> case knobEvent (knobs env) env ev (held w) of
    Grab i v -> turn i v m { held = i }
    Slide i v -> turn i v w
    Drop -> w { held = 0 }
    NoKnob -> w
  where
    d = digitOf k
    m = w { auto = False }
    turn i v q | i == 1 = if r1 v == late q then q else setLate v q
               | otherwise = if r1 v == gain q then q else setGain (r1 v) q

-- ---------- やってみよう ----------
-- 1. 1（keep chasing）で、遅れを 0.1 秒ずつふやそう。急に入らなくなるのは何秒？ k を下げると？
-- 2. 遅れがどれだけ小さければ、「動かして待つ」より「追いかけつづける」が早い？
-- 3. M で計算の模型をずらすと、3 の黄色い輪と本物は、どうずれる？
-- 4. 月は往復で 2.6 秒くらい。火星は何分もかかる。遠いほど、何を任せるしかない？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("k × T が 1.35 なら、ゆれは消える", and [ ring 0 1.35 k < 0.8 | k <- [0.8, 1.6, 3] ])
  , ("k × T が 1.8 なら、ゆれが育つ", and [ ring 0 1.8 k > 1.2 | k <- [0.8, 1.6, 3] ])
  , ("先の姿を見れば、k × T が大きくても落ちつく", and [ ring 2 kt 1.6 < 0.8 | kt <- [1.8, 3, 5] ])
  , ("模型がぴったりなら、計算した姿は本当の今と同じ（ずれ 0）", off 1 < 1e-9)
  , ("模型がずれていると、計算した姿もずれる", off 1.35 > 0.02)
  , ("動かして待つ：遅れがのびるほど、時間がのびる（ゆれはしない）", let a = [ timeTo 1 t 1.6 1 | t <- [0.2, 0.6, 1, 1.4] ] in all (< 20) a && and (zipWith (<) a (drop 1 a)))
  , ("遅れが小さいと追いかけるほうが早く、大きいと入らない", timeTo 0 0.2 1.6 1 < timeTo 1 0.2 1.6 1 && timeTo 0 1.4 1.6 1 >= 20)
  , ("見えている姿は、ちょうど T 秒前の本物", let { os = path 400 (const (0.5, 0.2)) 0 1 1 (newOp (0, 0) 0.5 (rngOf 1)); v = V.fromList (map fst os) } in and [ hypD (seeX q - oX p) (seeY q - oY p) <= 1e-12 | (i, (_, q)) <- drop 100 (ixs os), let p = v V.! (i - 100) ]) ]
  where
    path :: Int -> (Int -> V2) -> Int -> Double -> Double -> Op -> [(Op, Op)]          -- 動く前と動いた後
    path n g w k wr o0 = runST (do { b <- U.thaw (newBuf o0); let { go i o = if i >= n then pure [] else do { q <- stepOp b (g i) w k wr o; r <- go (i + 1) q; pure ((o, q) : r) } }; go 0 o0 })
    ring w kt k = c / max 1e-300 a            -- あとのゆれ ÷ 前のゆれ
      where { late' = kt / k; n = jsRound (26 * late' / dt0); rs = [ (i2d i / i2d n, hypD (oX q) (oY q)) | (i, (_, q)) <- ixs (path n (const (0, 0)) w k 1 (newOp (0.02, 0.01) late' (rngOf 1))) ]
            ; a = maxOf (0 : [ r | (u, r) <- rs, u > 0.25, u < 0.45 ]); c = maxOf (0 : [ r | (u, r) <- rs, u > 0.8 ]) }
    off wr = maxOf [ hypD (ghX q - oX p) (ghY q - oY p) | (p, q) <- path 1500 (\i -> at' pegs ((i `div` 300) `mod` 5) (0, 0)) 2 2 wr (newOp (0.2, 0.3) 0.7 (rngOf 1)) ]

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（木工室：ブナの板、チョークの白、工房の赤 = 人、鉄の青 = ロボット、黄土 = 注意）
type RGB = (Float, Float, Float)

buna, bunal, bunad, panelc, ink, dimc, linec, aka, akad, akal, tetsu, tetsud, tetsul, oudo, oudod, skinc, hairc, legc, okc, badc, white0 :: RGB
buna = (224, 198, 160)                        -- 木の色（中・明・暗）
bunal = (240, 224, 198)
bunad = (176, 136, 92)
panelc = (252, 250, 243)                      -- チョークの白
ink = (48, 38, 32)                            -- 文字
dimc = (98, 82, 68)                           -- 小さい文字
linec = (221, 208, 187)
aka = (196, 66, 46)                           -- 工房の赤（人）
akad = (156, 40, 26)
akal = (246, 214, 203)
tetsu = (58, 98, 138)                         -- 鉄の青（ロボット）
tetsud = (30, 66, 104)
tetsul = (206, 220, 232)
oudo = (220, 156, 44)                         -- 黄土（注意）
oudod = (136, 86, 8)
skinc = (236, 196, 160)                       -- 人の絵の、はだ・髪・ズボン
hairc = (86, 62, 50)
legc = (92, 78, 72)
okc = (30, 104, 70)                           -- よい、だめ
badc = (150, 20, 90)
white0 = (255, 255, 255)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)
  where c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

mixCol :: RGB -> RGB -> Double -> RGB         -- 2 つの色のあいだ（t は 0〜1）
mixCol (a, b, c) (d, e, f) t = (m a d, m b e, m c f)
  where m p q = p + (q - p) * d2f (clampv t 0 1)

clampv :: Double -> Double -> Double -> Double   -- はさむ（NaN なら a に戻す）
clampv v a b = if isNaN v || v < a then a else if v > b then b else v

clampI :: Int -> Int -> Int -> Int
clampI v a b = max a (min b v)

sumOf :: [Double] -> Double                   -- 左から順に足す
sumOf = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

maxOf :: [Double] -> Double                   -- 最大（空なら 0）
maxOf xs = case xs of { [] -> 0; (y : ys) -> foldl' max y ys }

minOf :: [Double] -> Double                   -- 最小（空なら 0）
minOf = negate . maxOf . map negate

argMax :: [Double] -> Int                     -- 最大の番号（同点なら小さい番号。空なら 0）
argMax xs = case ixs xs of { [] -> 0; (y : ys) -> fst (foldl' (\p q -> if snd q > snd p then q else p) y ys) }

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

d2f :: Double -> Float                        -- 描くときの Float（NaN と ∞ は 0）
d2f v = if isFin v then realToFrac v else 0

f2d :: Float -> Double
f2d = realToFrac

i2f :: Int -> Float
i2f = fromIntegral

i2d :: Int -> Double
i2d = fromIntegral

jsRound :: Double -> Int                      -- 四捨五入（.5 は大きいほうへ。Haskell の round は偶数へ丸めるので使わない）
jsRound v = floorI (v + 0.5)

floorI :: Double -> Int
floorI v = if isFin v then floor v else 0

at' :: [a] -> Int -> a -> a                   -- リストの i 番目（なければ d）
at' xs i d = if i < 0 then d else fromMaybe d (listToMaybe (drop i xs))

ixs :: [a] -> [(Int, a)]                      -- 番号をつける
ixs = zip [0 ..]

modifyAt :: Int -> (a -> a) -> [a] -> [a]     -- i 番目だけ変える
modifyAt i f xs = [ if k == i then f x else x | (k, x) <- ixs xs ]

range' :: Double -> Double -> Double -> [Double]  -- a から b まで h ずつ（端もふくむ）
range' a b h = [ a + h * i2d i | i <- [0 .. floorI ((b - a) / h + 1e-6)] ]

ease :: Double -> Double -> Double            -- 時定数 tc 秒で目標へ近づくときの、dt 秒ぶんの割合
ease dt tc = 1 - exp (-dt / tc)

fmtN :: Double -> Int -> String               -- 小数 d 桁で書く
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "-" else "") ++ digits
  where
    n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer
    s = show n
    padded = replicate (d + 1 - length s) '0' ++ s
    (ip, fp) = splitAt (length padded - d) padded
    digits = if d > 0 then ip ++ "." ++ fp else ip

joinWith :: String -> [String] -> String
joinWith sep xs = case xs of
  [] -> ""
  (x : rest) -> x ++ concatMap (sep ++) rest

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env ps = Translate (negate (envW env) / 2) (envH env / 2) (Scale 1 (-1) (Pictures ps))

nowS :: Env -> Double                         -- 起動してからの時刻 [秒]
nowS = f2d . envTime

-- 押されたキー（文字は小文字にそろえる）
data Btn = Ch Char | ArrL | ArrR | ArrU | ArrD | Spc | NoBtn deriving Eq

keyOf :: Event -> Btn
keyOf ev = case ev of
  EventKey (Char c) Down _ _ -> Ch (if c >= 'A' && c <= 'Z' then toEnum (fromEnum c + 32) else c)
  EventKey (SpecialKey k) Down _ _ -> case k of
    KeyLeft -> ArrL
    KeyRight -> ArrR
    KeyUp -> ArrU
    KeyDown -> ArrD
    KeySpace -> Spc
    _ -> NoBtn
  _ -> NoBtn

digitOf :: Btn -> Int                         -- 数字キー（ちがえば 0）
digitOf b = case b of { Ch c | c >= '1' && c <= '9' -> fromEnum c - 48; _ -> 0 }

clickOf :: Env -> Event -> Maybe (Float, Float)   -- 左ボタンを押した位置（p5.js の mouseX, mouseY）
clickOf env ev = case ev of
  EventKey (MouseButton LeftButton) Down _ p -> Just (mouseXY env p)
  _ -> Nothing

mouseXY :: Env -> (Float, Float) -> (Float, Float)
mouseXY env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

frameDt :: Float -> Double                    -- 1 コマの時間 [秒]（長くても 0.1）
frameDt dt = f2d (min 0.1 dt)

-- 画面の文字は ASCII だけ
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '−' -> "-"
          '∞' -> "inf"
          _ -> if c >= ' ' && c <= '~' then [c] else "?"

-- 文字の幅（gloss の線の文字の、1 文字ごとの幅の表から。空白から ~ まで）
textW :: String -> Float -> Float
textW s size = i2f (sum [ glyphW U.! (fromEnum c - 32) | c <- asciiText s ]) * size / 100

glyphW :: U.Vector Int
glyphW = U.fromList
  [ 104, 26, 51, 79, 76, 96, 101, 13, 47, 47, 59, 97, 26, 100, 26, 82, 77, 66, 77, 77, 80, 77, 73, 77, 77, 74, 26, 26, 81, 97, 81, 73, 74, 80, 83, 84, 85, 78, 78, 89, 89, 21, 59, 79, 71, 97, 88, 88
  , 85, 88, 82, 80, 71, 89, 81, 100, 72, 79, 73, 46, 78, 46, 90, 104, 83, 66, 70, 68, 70, 68, 38, 70, 71, 28, 36, 62, 19, 123, 70, 71, 70, 70, 49, 62, 39, 71, 60, 80, 56, 66, 61, 41, 23, 41, 91 ]

data Align = L | C | R deriving Eq

-- 文字を書く（y は文字の下の線）。大きさは 14 より小さくしない
say :: String -> Float -> Float -> RGB -> Float -> Align -> Picture
say s x y c sz al = sayFit s x y c sz al 1e9

-- 幅が wMax をこえるときは、横に縮めて書く
sayFit :: String -> Float -> Float -> RGB -> Float -> Align -> Float -> Picture
sayFit s x y c sz0 al wMax =
  let sz = max 14 sz0
      w0 = textW s sz
      k = if w0 > wMax then wMax / w0 else 1
      x' = case al of { L -> x; C -> x - w0 * k / 2; R -> x - w0 * k }
  in Translate x' y (Scale k (-1) (A.label 0 0 sz (col c) (asciiText s)))

-- 幅 w で折り返して書く
sayBox :: String -> Float -> Float -> Float -> RGB -> Picture
sayBox s x y w c = Pictures [ say ln x (y + i2f i * 21) c 14 L | (i, ln) <- ixs (concatMap (wrapText w 14) (lines s)) ]

wrapText :: Float -> Float -> String -> [String]   -- 単語の切れ目で折り返す（空白 2 つは大きな切れ目）
wrapText w size s = go "" (words' s)
  where
    words' str = case break (== ' ') str of
      ("", "") -> []
      (wd, rest) -> let (sp, r) = span (== ' ') rest in (wd, sp) : words' r
    go cur [] = [ cur | not (null cur) ]
    go cur ((wd, sp) : ts)
      | null cur || textW (cur ++ wd) size <= w = go (cur ++ wd ++ sp) ts
      | otherwise = cur : go (wd ++ sp) ts

box, panelBox :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の、角のまるいパネル
box x y w h = panelR 6 x y w h
panelBox x y w h = panelR 6 x y w h

panelR :: Float -> Float -> Float -> Float -> Float -> Picture
panelR r x y w h = Pictures [Color (col panelc) (Polygon ps), Color (col linec) (poly ps)]
  where ps = roundPts r x y w h

roundPts :: Float -> Float -> Float -> Float -> Float -> [(Float, Float)]
roundPts r0 x y w h = [ (cx + r * cos a, cy + r * sin a)
    | (cx, cy, q) <- [(x + w - r, y + h - r, 0), (x + r, y + h - r, 1), (x + r, y + r, 2), (x + w - r, y + r, 3)], k <- [0 .. m], let a = (q + i2f k / i2f m) * pi / 2 ]
  where { r = max 0 (min r0 (min w h / 2)); m = if r > 14 then 9 else 5 :: Int }

roundA :: Float -> RGB -> Float -> Float -> Float -> Float -> Float -> Picture   -- 透明度 a、角の半径 r
roundA a c r x y w h = Color (colA a c) (Polygon (roundPts r x y w h))

frameR :: Float -> RGB -> Float -> Float -> Float -> Float -> Float -> Picture   -- 太さ wt の、角のまるい枠
frameR wt c r x y w h = lineP wt c (let ps = roundPts r x y w h in ps ++ take 1 ps)

boxA :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture     -- 透明度 a、左上が (x, y) の長方形
boxA a c x y w h = Color (colA a c) (rect (x + w / 2) (y + h / 2) w h)

dotA :: Float -> RGB -> Float -> Float -> Float -> Picture              -- 直径 d の円
dotA a c x y d = Translate x y (Color (colA a c) (disc (max 0 d / 2)))

ringAt :: Float -> Float -> RGB -> Float -> Float -> Float -> Picture   -- 透明度 a、太さ wt、直径 d の輪
ringAt a wt c x y d = Translate x y (Color (colA a c) (ring (max 0 d / 2) wt))

lineP :: Float -> RGB -> [(Float, Float)] -> Picture                    -- 折れ線（太さ 1.2 以下は細い線）
lineP = linePA 255

linePA :: Float -> Float -> RGB -> [(Float, Float)] -> Picture
linePA a wt c pts = case pts of
  (_ : _ : _) -> Color (colA a c) (if wt <= 1.2 then Line pts else thickPath wt pts)
  _ -> Blank

seg :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture   -- 透明度 a、太さ wt の線分
seg a wt c x1 y1 x2 y2 = linePA a wt c [(x1, y1), (x2, y2)]

dashSeg :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture  -- 点線
dashSeg a wt c x1 y1 x2 y2 =
  let l = sqrt ((x2 - x1) ^ (2 :: Int) + (y2 - y1) ^ (2 :: Int))
      p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)
  in if not (l > 0) then Blank else Pictures [ linePA a wt c [p s, p (min l (s + 5))] | s <- takeWhile (< l) (iterate (+ 10) 0) ]

fanA :: Float -> RGB -> (Float, Float) -> [(Float, Float)] -> Picture   -- 中心 p から見た形を、三角形に分けて塗る（へこんだ形でもよい）
fanA a c p qs = Color (colA a c) (Pictures (zipWith (\u v -> Polygon [p, u, v]) qs (drop 1 qs)))

hbar :: Float -> Float -> Float -> Float -> Double -> RGB -> Picture    -- 横の棒（0〜1）
hbar x y w h frac c = Pictures [roundA 255 linec (h / 2) x y w h, roundA 255 c (h / 2) x y (max h (w * d2f (clampv frac 0 1))) h]

argMin :: [Double] -> Int                     -- 最小の番号（同点なら小さい番号）
argMin = argMax . map negate

fmod :: Double -> Double -> Double            -- 割った余り（正の数どうし）
fmod a b = a - b * i2d (floorI (a / b))

smooth01 :: Double -> Double                  -- なめらかに 0 → 1
smooth01 u0 = let u = clampv u0 0 1 in u * u * (3 - 2 * u)

-- 時間のかかる絵を、名前をつけて取っておく（同じ大きさなら 1 回だけ作る。40 枚まで）
picBox :: IORef [(String, Picture)]
picBox = unsafePerformIO (newIORef [])
{-# NOINLINE picBox #-}

keepPic :: String -> Picture -> Picture
keepPic k p = unsafePerformIO (atomicModifyIORef' picBox (\m -> case lookup k m of { Just q -> (m, q); Nothing -> (take 40 ((k, p) : m), p) }))
{-# NOINLINE keepPic #-}

-- 作業台：ブナの板を横に並べる（1 回だけ作って取っておく）
woodBg :: Env -> Picture
woodBg env = keepPic (show ("wood", w, h)) (Pictures (go 0 (7 :: Int)))
  where
    (w, h) = (envW env, envH env)
    next q = let q' = (q * 16807) `mod` 2147483647 in (i2f q' / 2147483647, q')
    go y q0
      | y >= h = []
      | otherwise =
          let (t, q1) = next q0
              (gs, q2) = grains (9 :: Int) q1
          in boxA 255 (mixCol (238, 222, 196) (230, 210, 180) (f2d t)) 0 y w 92 : [ linePA 33 1.2 bunad [ (x, y + p + a * sin (x / 170 + f)) | i <- [0 .. ceiling (w / 24) :: Int], let x = i2f i * 24 ] | (p, a, f) <- gs ]
             ++ boxA 56 (120, 86, 50) 0 (y + 90.5) w 1.5 : go (y + 92) q2
    grains n q
      | n <= 0 = ([], q)
      | otherwise = let { (a, q1) = next q; (b, q2) = next q1; (c, q3) = next q2; (r, q4) = grains (n - 1) q3 } in ((6 + a * 80, 2 + b * 5, c * 7) : r, q4)

-- 左上の見出し（木のだぼ 2 本 = 人とロボット）と操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ roundA 255 aka 4 28 20 10 25, roundA 255 tetsu 4 40 20 10 25, say t 60 40 ink 22 L, sayFit s 30 65 dimc 14 L (envW env - 60) ]

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 206) (envH env - 14) (if on then akad else dimc) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> Picture     -- 1 枚の白い板（最後は見出し）
sheet x y w h ttl = Pictures [ roundA 50 (90, 60, 30) 7 (x + 3) (y + 4) w h, roundA 255 panelc 7 x y w h, if null ttl then Blank else sayFit ttl (x + 16) (y + 25) ink 15 L (w - 28) ]

-- 画面の割りつけ：左の窓（幅は画面の fr 倍）と、右の板
stage :: Env -> Float -> (Box, Box)
stage env fr = ((30, 82, w, h), (w + 50, 82, envW env - w - 80, h))
  where { w = envW env * fr; h = envH env - 130 }

-- 画面ぜんたい：見出し、操作、下の注、自動かどうか、窓とその中の絵、右の板
screen :: Env -> String -> String -> String -> Bool -> Box -> [Picture] -> Picture -> Picture
screen env ttl help note au (x, y, w, h) pics side = view env [ woodBg env, hudTitle env ttl help, clipBox x y w h 10 pics, side, say note 30 (envH env - 14) dimc 14 L, autoBadge env au, drawSelfTest env ]

type Box = (Float, Float, Float, Float)       -- 左・上・幅・高さ

inBox :: (Float, Float) -> Box -> Bool        -- 点が四角の中か
inBox (mx, my) (x, y, w, h) = mx >= x && my >= y && mx < x + w && my < y + h

mouseP :: Env -> (Float, Float)               -- いまのマウスの位置（p5.js の mouseX, mouseY）
mouseP env = mouseXY env (envMouse env)

motionOf, releaseOf :: Event -> Bool          -- マウスが動いた、左ボタンを離した
motionOf ev = case ev of { EventMotion _ -> True; _ -> False }
releaseOf ev = case ev of { EventKey (MouseButton LeftButton) Up _ _ -> True; _ -> False }

legend :: Float -> Float -> [(RGB, String)] -> Picture     -- 線の色と名前
legend x y its = Pictures [ Pictures [seg 255 3 c x yy (x + 18) yy, say s (x + 26) (yy + 5) ink 14 L] | (i, (c, s)) <- ixs its, let yy = y + 20 * i2f i ]

pc :: Double -> String                        -- 割合をパーセントで（四捨五入）
pc v = show (jsRound (100 * v)) ++ " %"

pct :: Double -> String                       -- パーセントの数だけ
pct v = show (jsRound (100 * v))

rowKV :: Float -> Float -> Float -> String -> String -> RGB -> Picture      -- 左に名前、右に値（左はし、右はし、文字の線）
rowKV x r y nm v c = Pictures [ sayFit nm x y dimc 14 L (r - x - textW v 15 - 10), say v r y c 15 R ]

triA :: Float -> RGB -> Float -> Float -> Float -> Float -> Float -> Float -> Picture   -- 三角
triA a c x1 y1 x2 y2 x3 y3 = Color (colA a c) (Polygon [(x1, y1), (x2, y2), (x3, y3)])

turnOf :: Double -> Double -> Double -> Maybe Int   -- 自動デモの番：per 秒ごとの切りかわりを、いまの dt 秒でまたいだら、次の番号
turnOf per clock dt = let r = floorI ((clock + dt) / per) in if r /= floorI (clock / per) then Just r else Nothing

r1, r2 :: Double -> Double                    -- 小数 1 桁、2 桁に丸める
r1 v = i2d (jsRound (v * 10)) / 10
r2 v = i2d (jsRound (v * 100)) / 100

sgn :: Double -> Int -> String                -- ＋の符号つきの数
sgn v d = (if v >= 0 then "+" else "") ++ fmtN v d

cutBy :: ((Float, Float) -> Float) -> [(Float, Float)] -> [(Float, Float)]    -- へこみのない形のうち、f ≥ 0 の側だけを残す
cutBy f ps
  | all (\(_, v) -> v >= 0) qs = ps
  | otherwise = concat (zipWith edge qs (drop 1 qs ++ take 1 qs))
  where
    qs = [ (p, f p) | p <- ps ]
    edge (p@(x1, y1), a) ((x2, y2), b)
      | a >= 0 = if b >= 0 then [p] else [p, mid]
      | b >= 0 = [mid]
      | otherwise = []
      where t = a / (a - b)
            mid = (x1 + (x2 - x1) * t, y1 + (y2 - y1) * t)
-- ---- 種つきの乱数（mulberry32。同じ種なら毎回同じ列 → 同じ結果をくり返せる）
newtype Rng = Rng Word32

-- 乱数を順に引く計算（p5.js 版で rnd() を呼ぶ順をそのまま書ける）
newtype Rand a = Rand { runRand :: Rng -> (a, Rng) }

instance Functor Rand where
  fmap f (Rand g) = Rand (\s -> case g s of (a, !s') -> (f a, s'))
instance Applicative Rand where
  pure a = Rand (\s -> (a, s))
  Rand f <*> Rand g = Rand (\s -> case f s of (h, !s1) -> case g s1 of (a, !s2) -> (h a, s2))
instance Monad Rand where
  Rand g >>= k = Rand (\s -> case g s of (a, !s1) -> runRand (k a) s1)

rngOf :: Int -> Rng                           -- 種 s の列（0 なら 1）
rngOf s = let w = fromIntegral s :: Word32 in Rng (if w == 0 then 1 else w)

withSeed :: Int -> Rand a -> a                -- 種 s から始めて、結果だけ
withSeed s m = fst (runRand m (rngOf s))

rndOut :: Word32 -> Double                    -- 列の中の位置 a の乱数
rndOut a =
  let t1 = (a `xor` (a `shiftR` 15)) * (a .|. 1)
      t2 = t1 `xor` (t1 + (t1 `xor` (t1 `shiftR` 7)) * (t1 .|. 61))
  in fromIntegral (t2 `xor` (t2 `shiftR` 14)) / 4294967296

rnd :: Rand Double                            -- 0〜1 の一様乱数
rnd = Rand (\(Rng s) -> let { !a = s + 0x6d2b79f5; !v = rndOut a } in (v, Rng a))

rndInt :: Int -> Rand Int                     -- 0〜n−1 の整数
rndInt n = fmap (\u -> min (n - 1) (floorI (u * i2d n))) rnd

randn :: Rand Double                          -- 標準正規分布（ボックス–ミュラー法）
randn = do
  a <- rnd
  b <- rnd
  let !v = sqrt (-2 * log (1 - a)) * cos (2 * pi * b)
  pure v

replicateR :: Int -> Rand a -> Rand [a]       -- n 回くり返して結果を順に集める
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

rndRange :: Double -> Double -> Rand Double   -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd
-- ---- えらぶ札（クリックでも選べる。番号つき）
chipBoxes :: [String] -> Float -> Float -> [Box]
chipBoxes items x y = [ (l, y, w, 28) | (l, w) <- zip (scanl (\a w -> a + w + 8) x ws) ws ]
  where ws = [ textW (show i ++ " " ++ s) 14 + 24 | (i, s) <- zip [1 :: Int ..] items ]

drawChips :: [String] -> Int -> Float -> Float -> Picture     -- sel = 選んでいる番号（0 から）
drawChips items sel x y = Pictures [ Pictures [ roundA 255 (if i == sel then ink else panelc) 14 l t w h, say (show (i + 1) ++ " " ++ s) (l + 12) (t + 19) (if i == sel then panelc else ink) 14 L ] | (i, (s, (l, t, w, h))) <- ixs (zip items (chipBoxes items x y)) ]

chipHit :: [String] -> Float -> Float -> (Float, Float) -> Maybe Int     -- クリックした札
chipHit items x y p = listToMaybe [ i | (i, b) <- ixs (chipBoxes items x y), inBox p b ]
-- ---- 横のつまみ。(kx, ky) = 線の左はし
data Knob = Knob { kx, ky, kw :: !Float, kLo, kHi :: !Double }

drawKnob :: Knob -> Bool -> Double -> String -> String -> Picture        -- つかんでいるか、値、名前、値の文字
drawKnob k hold v nm shown = Pictures
  [ sayFit nm (kx k) (ky k - 13) dimc 14 L (kw k - textW shown 14 - 8), say shown (kx k + kw k) (ky k - 13) ink 14 R
  , capSeg 255 5 linec (kx k) (ky k) (kx k + kw k) (ky k), capSeg 255 5 tetsu (kx k) (ky k) x (ky k), dotA 255 (if hold then aka else tetsu) x (ky k) 16 ]
  where x = kx k + kw k * d2f (clampv ((v - kLo k) / (kHi k - kLo k)) 0 1)

knobHit :: Knob -> (Float, Float) -> Bool
knobHit k (mx, my) = mx > kx k - 10 && mx < kx k + kw k + 10 && abs (my - ky k) < 12

knobValue :: Knob -> (Float, Float) -> Double
knobValue k (mx, _) = kLo k + (kHi k - kLo k) * clampv (f2d ((mx - kx k) / kw k)) 0 1
-- つまみのできごと：つかんだ、うごかした（つまみの番号 1〜 と値）、はなした
data KnobEv = Grab !Int !Double | Slide !Int !Double | Drop | NoKnob

knobEvent :: [Knob] -> Env -> Event -> Int -> KnobEv     -- 最後の数は、いまつかんでいる番号（なければ 0）
knobEvent ks env ev held
  | Just p <- clickOf env ev = maybe NoKnob (\(i, k) -> Grab i (knobValue k p)) (find (\(_, k) -> knobHit k p) (zip [1 ..] ks))
  | releaseOf ev = Drop
  | motionOf ev, held > 0, Just k <- listToMaybe (drop (held - 1) ks) = Slide held (knobValue k (mouseP env))
  | otherwise = NoKnob
-- ---- 形の道具（だ円・弧・曲線・ぼけた光）
ell :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture      -- 塗っただ円（透明度、色、中心、横と縦の直径）
ell a c x y w h = if w > 0.01 && h > 0.01 then Color (colA a c) (Translate x y (Scale 1 (h / w) (disc (w / 2)))) else Blank

arcPts :: Float -> Float -> Float -> Float -> Double -> Double -> [(Float, Float)]   -- だ円の弧の点（角度 a → b、y は下向き）
arcPts x y w h a b = [ (x + w / 2 * d2f (cos t), y + h / 2 * d2f (sin t)) | k <- [0 .. n], let t = a + (b - a) * i2d k / i2d n ]
  where n = max 6 (min 48 (ceiling (abs (b - a) * (4 + sqrt (max 1 (f2d (max w h) / 2))) / 2.2))) :: Int

ellL :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture         -- だ円の線（透明度、太さ、色）
ellL a wt c x y w h = linePA a wt c (arcPts x y w h 0 (2 * pi))

bez :: Int -> (Float, Float) -> (Float, Float) -> (Float, Float) -> (Float, Float) -> [(Float, Float)]   -- 3 次のベジエ曲線の点（n + 1 個）
bez n (x0, y0) (x1, y1) (x2, y2) (x3, y3) = [ (f x0 x1 x2 x3, f y0 y1 y2 y3) | k <- [0 .. n], let { u = i2f k / i2f n; v = 1 - u; f p q r s = v * v * v * p + 3 * v * v * u * q + 3 * v * u * u * r + u * u * u * s } ]

polyA :: Float -> RGB -> [(Float, Float)] -> Picture                     -- 塗った多角形（へこみのない形）
polyA a c ps = Color (colA a c) (Polygon ps)

capSeg :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture       -- 端のまるい太い線
capSeg a wt c x1 y1 x2 y2 = Pictures [ seg a wt c x1 y1 x2 y2, dotA a c x1 y1 wt, dotA a c x2 y2 wt ]

turnAt :: Float -> Float -> Double -> [Picture] -> Picture               -- (x, y) へ動かして、角度 th だけ回す（p5.js の translate と rotate）
turnAt x y th ps = Translate x y (Rotate (d2f (negate th * 180 / pi)) (Pictures ps))

softDot :: Float -> Float -> Float -> RGB -> Double -> Picture           -- ふちのぼけた光（中心の強さ a 0〜1、半径 r）
softDot x y r c a = if r < 0.5 || not (a > 0.003) then Blank else Translate x y (Pictures [ Color (withA (d2f al) (col c)) (disc (r * i2f (n - k) / i2f n)) | k <- [0 .. n - 1], let { t j = min 0.98 a * (i2d j + 0.5) / i2d n; before = if k == 0 then 0 else t (k - 1); al = (t k - before) / (1 - before) } ])
  where n = max 8 (min 22 (floor (r / 7))) :: Int

gradBox :: Float -> Float -> Float -> Float -> RGB -> RGB -> Picture     -- 上から下へ色の変わる四角
gradBox x y w h a b = Pictures [ Color (col (mixCol a b ((i2d k + 0.5) / i2d n))) (Polygon [(x, t), (x + w, t), (x + w, t + dh + e), (x, t + dh + e)]) | k <- [0 .. n - 1], let { t = y + dh * i2f k; e = if k == n - 1 then 0 else 0.6 } ]
  where n = max 4 (min 28 (floor (h / 9))) :: Int
        dh = h / i2f n

under :: RGB -> Float -> [(Float, Float)] -> Picture                     -- 曲線 ps（左から右）より下、y = yb までを塗る
under c yb ps = Color (col c) (Pictures (zipWith (\(x1, y1) (x2, y2) -> Polygon [(x1, y1), (x2 + 0.5, y2), (x2 + 0.5, yb), (x1, yb)]) ps (drop 1 ps)))
-- ---- 切りぬき：絵を、へこみのない枠の中だけに（gloss には切りぬきがないので、形を 1 つずつ枠で切る）
clipBox :: Float -> Float -> Float -> Float -> Float -> [Picture] -> Picture         -- 角のまるい枠
clipBox x y w h r = clipTo (x + r, y + r, x + w - r, y + h - r) (roundPts r x y w h)

type Aff = (Float, Float, Float, Float, Float, Float)                    -- 点の移し方 (x, y) → (a·x + c·y + e, b·x + d·y + f)

clipTo :: (Float, Float, Float, Float) -> [(Float, Float)] -> [Picture] -> Picture   -- safe：かならず中にある四角、region：枠の点（どちら回りでもよい）
clipTo (sx0, sy0, sx1, sy1) region pics = Pictures (concatMap (go (1, 0, 0, 1, 0, 0) id black) pics)
  where
    (mx, my) = (sum (map fst region) / i2f (max 1 (length region)), sum (map snd region) / i2f (max 1 (length region)))
    sides = [ \(px, py) -> s * (nx * (px - x1) + ny * (py - y1)) + 0.01
            | ((x1, y1), (x2, y2)) <- zip region (drop 1 region ++ take 1 region), let { nx = y1 - y2; ny = x2 - x1 }, nx * nx + ny * ny > 1e-6, let s = if nx * (mx - x1) + ny * (my - y1) >= 0 then 1 else -1 ]
    inner (px, py) = px >= sx0 && px <= sx1 && py >= sy0 && py <= sy1 || all (\f -> f (px, py) >= 0) sides
    cut ps = foldl' (\q f -> if null q then q else cutBy f q) ps sides
    ap (a, b, c, d, e, f) (x, y) = (a * x + c * y + e, b * x + d * y + f)
    fillC c ps = [ Color c (Polygon q) | let q = cut ps, length q > 2 ]
    go :: Aff -> (Picture -> Picture) -> Color -> Picture -> [Picture]
    go m@(a, b, c, d, e, f) wrap co p = case p of
      Pictures ps -> concatMap (go m wrap co) ps
      Color co' q -> go m (wrap . Color co') co' q
      Translate x y q -> go (let (e', f') = ap m (x, y) in (a, b, c, d, e', f')) (wrap . Translate x y) co q
      Scale x y q -> go (a * x, b * x, c * y, d * y, e, f) (wrap . Scale x y) co q
      Rotate t q -> let { th = t * pi / 180; cs = cos th; sn = sin th } in go (a * cs - c * sn, b * cs - d * sn, a * sn + c * cs, b * sn + d * cs, e, f) (wrap . Rotate t) co q
      Polygon ps -> let qs = map (ap m) ps in if all inner qs then [wrap p] else fillC co qs
      Line ps -> let qs = map (ap m) ps in if all inner qs then [wrap p] else [ Color co (Line [u, v]) | (u0, v0) <- zip qs (drop 1 qs), (u, v) <- cutLine u0 v0 ]
      ThickCircle r t ->
        let ro = r + t / 2
            ri = r - t / 2
            ex = ro * sqrt (a * a + c * c)
            ey = ro * sqrt (b * b + d * d)
            n = max 12 (min 56 (round (2.2 * sqrt (max ex ey) + 8))) :: Int
            pt q k = let th = 2 * pi * i2f k / i2f n in ap m (q * cos th, q * sin th)
        in if all inner [(e - ex, f - ey), (e + ex, f - ey), (e + ex, f + ey), (e - ex, f + ey)] then [wrap p]
           else if ri < 0.3 then fillC co [ pt ro k | k <- [0 .. n - 1] ]
           else concat [ fillC co [pt ro k, pt ro (k + 1), pt ri (k + 1), pt ri k] | k <- [0 .. n - 1] ]
      Blank -> []
      _ -> [wrap p]
    cutLine u v = case foldl' part (0, 1) sides of
      (t0, t1) | t0 < t1 -> [(on t0, on t1)]
      _ -> []
      where
        on t = (fst u + (fst v - fst u) * t, snd u + (snd v - snd u) * t)
        part (t0, t1) s = let { p = s u; q = s v; t = p / (p - q) } in if p >= 0 && q >= 0 then (t0, t1) else if p < 0 && q < 0 then (1, 0) else if p < 0 then (max t0 t, t1) else (t0, min t1 t)
-- ---- グラフの道具：左上 (gx, gy)、幅 gw、高さ gh、x の範囲 gx0〜gx1、y の範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX, gY :: G -> Double -> Float
gX g v = gx g + d2f (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g
gY g v = gy g + gh g - d2f (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture   -- 枠、目盛り、横と縦の名前
plotAxes g xl yl xt yt = Pictures (
  [ roundA 255 (247, 242, 230) 6 (gx g) (gy g) (gw g) (gh g), frameR 1 linec 6 (gx g) (gy g) (gw g) (gh g) ]
  ++ [ say (tick v) (gX g v) (gy g + gh g + 18) dimc 14 C | v <- xt ]
  ++ [ say (tick v) (gx g - 5) (gY g v + 5) dimc 14 R | v <- yt ]
  ++ [ say xl (gx g + gw g) (gy g + gh g + 37) ink 14 R, sayFit yl (gx g) (gy g - 9) ink 14 L (gw g + 24) ])
  where tick v = fromMaybe (fmtN v 2) (listToMaybe [ fmtN v d | d <- [0, 1, 2], abs (v * 10 ^ d - i2d (jsRound (v * 10 ^ d))) < 1e-6 ])

drawCurve :: G -> RGB -> Float -> [(Double, Double)] -> Picture
drawCurve = drawCurveA 255

drawCurveA :: Float -> G -> RGB -> Float -> [(Double, Double)] -> Picture
drawCurveA a g c sw ps = linePA a sw c [ (gX g x, gY g y) | (x, y) <- ps, isFin y ]
-- ---- 絵の道具：工房の壁、木の板、点線、札
wallBg :: Box -> Float -> Picture             -- 工房の壁と床。2 つめは床の高さ
wallBg (x, y, w, h) fy = Pictures (boxA 255 (246, 238, 222) x y w h : [ seg 255 1 (228, 214, 190) p y p fy | i <- [1 .. floor (w / 46) :: Int], let p = x + 46 * i2f i, p < x + w ] ++ [ boxA 255 buna x fy w (y + h - fy), boxA 120 bunad x fy w 3 ])

plank :: RGB -> Float -> Float -> Float -> Float -> Picture    -- 1 枚の木の板（木目つき）
plank c x y w h = Pictures (roundA 40 (90, 60, 30) 3 (x + 2) (y + 3) w h : roundA 255 c 3 x y w h : [ linePA 82 1 (140, 98, 56) [ if v then (x + a, y + u) else (x + u, y + a) | k <- [0 .. m], let { u = l * i2f k / i2f m; a = q + 1.6 * sin (u / 28 + i2f i * 1.7) } ] | i <- [0 .. n - 1], let q = (i2f i + 0.5) / i2f n * d ])
  where { v = w < h; (l, d) = if v then (h, w) else (w, h); n = max 1 (round (d / 9)) :: Int; m = max 1 (ceiling (l / 14)) :: Int }

dashP :: Float -> Float -> Float -> Float -> RGB -> [(Float, Float)] -> Picture      -- 点線の折れ線（透明度、線の長さ、間、太さ、色）
dashP a on off wt c ps0 = Pictures (go True on ps0 [])
  where
    out cur = [ linePA a wt c (reverse cur) | length cur > 1 ]
    go pen left ps cur = case ps of
      (p@(x1, y1) : q@(x2, y2) : rest) ->
        let { l = sqrt ((x2 - x1) * (x2 - x1) + (y2 - y1) * (y2 - y1)); cur' = if pen && null cur then [p] else cur }
        in if l <= left then go pen (left - l) (q : rest) (if pen then q : cur' else [])
           else let m = (x1 + (x2 - x1) * left / l, y1 + (y2 - y1) * left / l) in (if pen then out (m : cur') else []) ++ go (not pen) (if pen then off else on) (m : q : rest) []
      _ -> out cur

dashL :: RGB -> Float -> Float -> Float -> Float -> Float -> Picture   -- 点線（色、太さ、両はし）
dashL c wt x1 y1 x2 y2 = dashP 255 6 6 wt c [(x1, y1), (x2, y2)]

sayTag :: Box -> String -> Float -> Float -> RGB -> Picture    -- ふきだしの札。(x, y) = 下のまん中。窓からはみ出さないように寄せる
sayTag (bx, _, bw, _) s x y c = Pictures [ roundA 255 panelc 12 (cx - w / 2) (y - 30) w 24, triA 255 panelc (px - 5) (y - 7) (px + 5) (y - 7) px y, say s cx (y - 13) c 14 C ]
  where { w = textW s 14 + 20; cx = max (bx + w / 2 + 4) (min (bx + bw - w / 2 - 4) x); px = max (cx - w / 2 + 12) (min (cx + w / 2 - 12) x) }
-- ---- 絵の道具：人とロボットを横から
hypF :: Float -> Float -> Float
hypF a b = sqrt (a * a + b * b)

elbowOf :: Float -> Float -> Float -> Float -> Float -> Float -> (Float, Float)      -- 同じ長さ a の 2 本の腕でつなぐときの、ひじの位置（最後は曲がる向き ±1）
elbowOf x0 y0 x1 y1 a bend = ((x0 + x1) / 2 - dy / d * h * bend, (y0 + y1) / 2 + dx / d * h * bend)
  where { dx = x1 - x0; dy = y1 - y0; d = max 1e-6 (hypF dx dy); h = sqrt (max 0 (a * a - d * d / 4)) }

limb :: Float -> Float -> Float -> Float -> Float -> Float -> Float -> RGB -> Picture  -- 2 本の腕（長さ、曲がる向き、太さ、色）
limb x0 y0 x1 y1 a bend wt c = let (ex, ey) = elbowOf x0 y0 x1 y1 a bend in Pictures [ capSeg 255 wt c x0 y0 ex ey, capSeg 255 wt c ex ey x1 y1 ]

personSide :: Float -> Float -> Float -> Float -> Float -> Float -> Float -> Picture   -- (x, y) = 足もと、s = 背の高さ、(hx, hy) = 手、dir = 向き ±1、前かがみ（ラジアン）
personSide x y s hx hy dir lean0 = Pictures
  [ capSeg 255 (s * 0.075) legc x py (x - s * 0.06) (y - 4), capSeg 255 (s * 0.075) legc x py (x + s * 0.06) (y - 4), capSeg 255 (s * 0.15) aka x py sx sy
  , ell 255 skinc qx qy (s * 0.14) (s * 0.15), polyA 255 hairc (arcPts qx (qy - s * 0.015) (s * 0.155) (s * 0.15) pi (2 * pi))
  , limb sx sy hx hy (max (s * 0.2) (hypF (hx - sx) (hy - sy) / 2 + 0.5)) dir (s * 0.055) akad, dotA 255 skinc hx hy (s * 0.065) ]
  where { lean = lean0 * dir; py = y - s * 0.47; up r = (x + sin lean * s * r, py - cos lean * s * r); (sx, sy) = up 0.33; (qx, qy) = up 0.46 }

robotSide :: Float -> Float -> Float -> Float -> Float -> Float -> Bool -> Picture     -- 台・柱・2 本の腕・灯り。(x, y) = 床の上のまん中、dir = 腕の曲がる向き
robotSide x y s hx hy dir lit = Pictures
  [ roundA 255 tetsud (s * 0.03) (x - s * 0.17) (y - s * 0.12) (s * 0.34) (s * 0.12), roundA 255 tetsu (s * 0.03) (x - s * 0.075) (y - s * 0.62) (s * 0.15) (s * 0.52), limb x sy hx hy a dir (s * 0.07) tetsu
  , roundA 255 tetsud (s * 0.04) (x - s * 0.11) (y - s * 0.76) (s * 0.22) (s * 0.17), dotA 255 (if lit then oudo else (150, 160, 168)) (x + (if hx > x then 1 else -1) * s * 0.04) (y - s * 0.675) (s * 0.07)
  , dotA 255 tetsul x sy (s * 0.05), dotA 255 tetsul ex ey (s * 0.05), roundA 255 tetsud 3 (hx - s * 0.045) (hy - s * 0.03) (s * 0.09) (s * 0.06) ]
  where { sy = y - s * 0.6; a = max (s * 0.34) (hypF (hx - x) (hy - sy) / 2 + 0.5); (ex, ey) = elbowOf x sy hx hy a dir }
-- ---- 上から見る床：(vx, vy) = 床の原点が画面のどこか、vk = 1 m が何ピクセルか
data Vw = Vw { vx, vy, vk :: !Float }

mX, mY :: Vw -> Double -> Float               -- 床（m）→ 画面
mX v x = vx v + d2f x * vk v
mY v y = vy v + d2f y * vk v

unXY :: Vw -> (Float, Float) -> (Double, Double)      -- 画面 → 床（m）
unXY v (sx, sy) = (f2d ((sx - vx v) / vk v), f2d ((sy - vy v) / vk v))

fitView :: Box -> Double -> Double -> Vw      -- 広さ wm × hm メートルを、窓にちょうど入れる
fitView (x, y, w, h) wm hm = Vw (x + (w - d2f wm * k) / 2) (y + (h - d2f hm * k) / 2) k
  where k = min (w / d2f wm) (h / d2f hm)
bandArc :: Float -> RGB -> Float -> Float -> Float -> Float -> Double -> Double -> Picture        -- 太い弧（透明度、色、中心、直径、太さ、角度 a → b）。すき間も重なりもない
bandArc a c x y d wt t0 t1 = Pictures (zipWith (\(p, q) (p', q') -> Color (colA a c) (Polygon [p, p', q', q])) sides (drop 1 sides))
  where { n = max 1 (ceiling (abs (t1 - t0) / 0.12)) :: Int; at0 r t = (x + r * d2f (cos t), y + r * d2f (sin t)); sides = [ (at0 ((d - wt) / 2) t, at0 ((d + wt) / 2) t) | i <- [0 .. n], let t = t0 + (t1 - t0) * i2d i / i2d n ] }
-- ---- 自己テストの道具
near :: Double -> Double -> Double -> Bool
near a b tol = isFin a && abs (a - b) <= tol

printSelfTest :: [(String, Bool)] -> IO ()    -- 結果を端末に出す（自動テスト中は、失敗した項目とまとめだけ）
printSelfTest rs = do
  hSetEncoding stdout utf8
  quiet <- lookupEnv "ART_TEST"
  mapM_ (\(nm, ok) -> putStrLn ((if ok then "OK    " else "FAIL  ") ++ nm)) (if quiet == Nothing then rs else filter (not . snd) rs)
  putStrLn (selfTestLine rs)

selfTestLine :: [(String, Bool)] -> String
selfTestLine rs = "Self-test " ++ (if all snd rs then "OK " else "NG ") ++ show (length (filter snd rs)) ++ " / " ++ show (length rs)

drawSelfTest :: Env -> Picture
drawSelfTest env = say (selfTestLine selfTest) (envW env - 22) (envH env - 14) (if all snd selfTest then okc else badc) 14 R
