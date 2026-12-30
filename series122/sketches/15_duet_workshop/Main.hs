-- ============================================
-- 15 二人組の工房 ─ 人とロボットが、木のモビールを作る。形を切る、みがく、棒を切る、ひもで組む ─ 18 の仕事を 2 人で分ける。
-- 3 つのつまみで、流れも作品も変わる。分担 = ロボットが受け持つ仕事の量。先回り = 相手が終わる前に用意する度合い（強すぎると、ときどき外れる）。間あい = 手をかえるときの、ひと呼吸。
-- 作品への現れ方は、この教材で決めた約束：人の切った形は赤くてゆがむ、ロボットの形は青くて整う、2 人が同時に動いていた形は 2 色、間あいが長いほど、ひもが長い。
-- 棒は、いつもつり合う所でつるす。だから、だれが作っても、まっすぐ浮かぶ。
-- ← → つまみを動かす　↑↓ つまみをえらぶ　N 別の木　クリック ゆらす　Q 音　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Exception (evaluate)
import Control.Monad (when)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (find, foldl', nub, sort, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

type Knobs3 = (Double, Double, Double)        -- 分担（0〜1）、先回り（0〜1）、間あい（秒）

looks :: [Knobs3]                             -- ★ 自動デモの 4 つ
looks = [(0.5, 0.45, 0.4), (0.15, 0.2, 1.4), (0.85, 0.3, 0), (0.5, 1, 0)]

react, slipT :: Double                        -- ★ 相手が終わってから動きだすまで、外れたときのむだ（秒）
react = 1.6
slipT = 3

data Job = Job { jName :: String, jHuman, jRobot :: !Double, jPre :: [Int] }

jobs :: [Job]                                 -- 名前、人の秒、ロボットの秒、先にいる仕事
jobs = concat [ [Job ("cut shape " ++ show (i + 1)) 4 3 [], Job ("sand shape " ++ show (i + 1)) 3 3 [2 * i]] | i <- [0 .. 4 :: Int] ]
  ++ [ Job ("cut rod " ++ show i) 2 2 [] | i <- [1 .. 4 :: Int] ]
  ++ [Job "join 4 and 5" 4 5 [7, 9, 13], Job "join 3 and below" 4 5 [5, 14, 12], Job "join 1 and 2" 4 5 [1, 3, 11], Job "join all" 5 6 [15, 16, 10]]

nJob :: Int
nJob = length jobs

plan0 :: [Double]                             -- 分担がこの数より大きいと、ロボットの仕事
plan0 = [0.31, 0.62, 0.78, 0.12, 0.45, 0.9, 0.22, 0.55, 0.7, 0.05, 0.38, 0.84, 0.5, 0.18, 0.66, 0.95, 0.42, 0.74]

-- ---- 仕事の流れ：それぞれが、自分の受け持ちを番号の順に片づける。先の仕事がまだなら、待つ
data Work = Work { kWho :: [Int], kBars :: [Bar], kMiss :: [Int], kEnd :: !Double, kDone :: !(U.Vector Double) }      -- kMiss = 先回りが外れた仕事、kDone = 仕事ごとの終わる時刻

flow :: Knobs3 -> Int -> Work
flow (share, ahead, pause) seed = Work who bars misses (maxOf (map b1 bars)) (U.generate nJob (\i -> Map.findWithDefault 1e9 i ends))
  where
    who = map (\v -> if share > v then 1 else 0) plan0
    slips = withSeed (1500 + seed) (replicateR nJob (fmap (< 0.5 * ahead * ahead) rnd))
    items = zip3 [0 ..] (zip who slips) jobs
    (bars, misses, ends) = go Map.empty (0, 0) items
    go :: Map.Map Int Double -> (Double, Double) -> [(Int, (Int, Bool), Job)] -> ([Bar], [Int], Map.Map Int Double)
    go en free@(f0, f1) left = case mapMaybe candidate [0, 1] of
      [] -> ([], [], en)
      (c : cs) ->
        let { (i, r, t, miss, j) = foldl' (\p@(_, _, tp, _, _) q@(_, _, tq, _, _) -> if tq < tp - 1e-9 then q else p) c cs
            ; !e = t + (if r == 1 then jRobot j else jHuman j); (bs, ms, en') = go (Map.insert i e en) (if r == 0 then (e, f1) else (f0, e)) (filter (\(k, _, _) -> k /= i) left) }
        in (Bar r t e "" i : bs, if miss then i : ms else ms, en')
      where
        candidate r = do
          (i, (_, slip), j) <- find (\(_, (q, _), _) -> q == r) left
          es <- mapM (`Map.lookup` en) (jPre j)
          let (ready, other) = foldl' (\(a, o) (p, e) -> let away = at' who p 0 /= r in if e > a || (e == a && away) then (e, away) else (a, o)) (0, False) (zip (jPre j) es)
              f = if r == 0 then fst free else snd free
          pure (i, r, if other then max f (ready + react * (1 - ahead) + pause + (if slip then slipT else 0)) else max f ready, other && slip, j)

measure :: Work -> (Double, Double, Double)   -- 同時に動いている割合、人の手待ち、ロボットの手待ち
measure f = (part (\a b -> a && b), part (\a _ -> not a), part (\_ b -> not b))
  where
    cuts = sort (0 : kEnd f : concat [ [b0 b, b1 b] | b <- kBars f ])
    part ok = sumOf [ q - p | (p, q) <- zip cuts (drop 1 cuts), let { m = (p + q) / 2; on r = any (\b -> bWho b == r && b0 b <= m && m < b1 b) (kBars f) }, ok (on 0) (on 1) ] / kEnd f

-- ---- モビール：葉 = 形、枝 = 棒。棒は、左右の重さがつり合う所でつるす
data Node = Leaf { nId :: !Int, nWho :: !Int, nDuo :: !Bool, nPts :: ![(Double, Double)], nR, nM :: !Double }
          | Rod { nId :: !Int, nWho :: !Int, nA, nB :: !Node, nLen, nP, nM, nPhase :: !Double }            -- nP = 左はしから、つるす所まで
data Mobile = Mobile { top :: !Node, cord :: !Double, leaves :: ![Node] }

hang :: Work -> Int -> Double -> Mobile
hang f seed pause = Mobile (rod left mid 230 0) (26 + 26 * pause) ls
  where
    ls = withSeed (1600 + seed) (mapM leaf [0 .. 4])
    l i = at' ls i (Leaf i 0 False [] 1 0.1)
    low = rod (l 3) (l 4) 96 3
    mid = rod (l 2) low 130 2
    left = rod (l 0) (l 1) 110 1
    rod a b len i = let m = nM a + nM b + 0.15 in Rod i (at' (kWho f) (10 + i) 0) a b len ((nM b * len + 0.15 * (len / 2)) / m) m (3 * sin (i2d seed * 12.9 + i2d i * 78.2))
    leaf :: Int -> Rand Node
    leaf i = do
      r <- rndRange 20 34
      a <- replicateR 6 (rndRange (-1) 1)
      n <- fmap (+ 3) (rndInt 4)
      let { w = at' (kWho f) (2 * i) 0; c k = at' a k 0
          ; middle = maybe 0 (\b -> (b0 b + b1 b) / 2) (find ((== 2 * i) . bId) (kBars f)); duo = any (\b -> bWho b /= w && b0 b <= middle && middle < b1 b) (kBars f)
          ; radius t | w == 1 = r * (1 + 0.2 * cos (i2d n * t))
                     | otherwise = r * (1 + 0.16 * c 0 * sin (t + c 3) + 0.2 * c 1 * sin (2 * t + 3 * c 4) + 0.13 * c 2 * sin (3 * t + 3 * c 5))
          ; pts = [ (radius t * cos t, radius t * sin t) | k <- [0 .. 39 :: Int], let t = i2d k / 40 * 2 * pi ]
          ; area = sumOf (zipWith (\(x1, y1) (x2, y2) -> (x1 * y2 - x2 * y1) / 2) pts (drop 1 pts ++ take 1 pts)) }
      pure (Leaf i w duo pts r (abs area / 1000))

torque :: Node -> Double                      -- つるした所のまわりの回す力（0 ならつり合う）
torque n = case n of { Rod { nA = a, nB = b, nLen = len, nP = p } -> nM a * (0 - p) + nM b * (len - p) + 0.15 * (len / 2 - p); _ -> 0 }

data World = World { knob3 :: !Knobs3, sel, seedNo :: !Int, work :: !Work, mob :: !Mobile, playT, clock, swing, spin :: !Double, turn, held :: !Int, auto, soundOn, awake :: !Bool }

start15 :: World
start15 = make (World (0.5, 0.45, 0.4) 0 1 w0 (hang w0 1 0) 0 0 0.5 0 0 0 True False False) where w0 = flow (0, 0, 0) 1

make :: World -> World                        -- つまみと木の番号から、流れと作品を作りなおす
make w = w { work = f, mob = hang f (seedNo w) p, playT = 0 } where { f = flow (knob3 w) (seedNo w); (_, _, p) = knob3 w }

getK :: Int -> Knobs3 -> Double
getK i (a, b, c) = if i == 0 then a else if i == 1 then b else c

setK :: Int -> Double -> World -> World
setK i v w = make w { knob3 = if i == 0 then (v, b, c) else if i == 1 then (a, v, c) else (a, b, v) } where (a, b, c) = knob3 w

main :: IO ()
main = runSketch (sketch "122-15 A workshop for two" start15)
  { skBack = col buna
  , skStart = \_ -> printSelfTest selfTest >> evaluate start15
  , skStep = \_ dt w -> let (n, bs) = step (frameDt dt) w in when (soundOn w) (mapM_ knock bs) >> evaluate n
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "duet-workshop" env (scene env w) >> pure w
      k -> evaluate (onEvent env ev k w) }

step :: Double -> World -> (World, [Bar])     -- 次の世界と、このコマで終わった仕事（終わった順）
step dt w0
  | playT w > kEnd (work w) + 26 && auto w = let t = (turn w + 1) `mod` 4 in (make w { turn = t, knob3 = at' looks t (0.5, 0.45, 0.4), seedNo = if t == 0 then seedNo w + 1 else seedNo w }, [])
  | otherwise = (w, sortOn b1 [ b | b <- kBars (work w), b1 b > playT w0, b1 b <= playT w ])
  where w = w0 { clock = clock w0 + dt, playT = playT w0 + dt * 3.2, swing = swing w0 + (0.35 - swing w0) * dt * 0.4, spin = spin w0 + dt * (swing w0 + (0.35 - swing w0) * dt * 0.4) }

knock :: Bar -> IO ()                         -- 木をたたくような短い音。人は低め、ロボットは高め
knock b = playTone (at' [196, 220, 261.6, 293.7, 329.6] ((bId b `div` 2) `mod` 5) 220 * (if bWho b == 1 then 2 else 1)) (0.5 * master) 0.5 (if bWho b == 1 then Sine else Triangle)

scene :: Env -> World -> Picture
scene env w = view env [ woodBg env, hudTitle env "A workshop for two" "LEFT RIGHT turn the knob   UP DOWN choose a knob   N other wood   click: swing   Q sound   A auto   R restart   S save", clipBox bx by bw bh 10 (shop b w), side env w, soundBadge env (soundOn w), autoBadge env (auto w), drawSelfTest env ]
  where (b@(bx, by, bw, bh), _) = stage env 0.62

threadC :: RGB
threadC = (96, 76, 58)

shapePic :: Node -> Float -> Float -> Double -> Bool -> Picture              -- 木の形。flat = 横から見たときの細さ
shapePic n x y flat polished = case n of
  Leaf { nWho = r, nDuo = duo, nPts = ps, nR = rad } ->
    let { k = d2f (max 0.12 (abs flat)); at0 (p, q) = (x + d2f p * k, y + d2f q); c = if r == 1 then tetsu else aka; d = if r == 1 then aka else tetsu; ring = ps ++ take 1 ps; rr = d2f rad; body = if polished then c else mixCol c bunal 0.45; low = 1.9 * d2f (minOf [ sqrt (p * p + q * q) | (p, q) <- ps ]) }
    in Pictures ([ ell 255 body x y (low * k) low, fanA 255 body (x, y) (map at0 ring) ]
         ++ [ fanA 255 (mixCol d panelc 0.25) (x, y) (map at0 q) | duo, q <- zipWith leftSide ring (drop 1 ring), length q > 1 ] ++ [ ell 50 white0 (x - rr * 0.25 * k) (y - rr * 0.3) (rr * 0.5 * k) (rr * 0.35) ])
  _ -> Blank

leftSide :: (Double, Double) -> (Double, Double) -> [(Double, Double)]       -- 線分のうち、左半分（x ≤ 0）だけ
leftSide p@(x1, y1) q@(x2, y2)
  | x1 <= 0 && x2 <= 0 = [p, q]
  | x1 > 0 && x2 > 0 = []
  | x1 <= 0 = [p, mid]
  | otherwise = [mid, q]
  where mid = (0, y1 + (y2 - y1) * x1 / (x1 - x2))

hangRod :: World -> Node -> Float -> Float -> Float -> Double -> Picture     -- (x, y) = つるす点。横から見るので、回ると棒は短く見える
hangRod w n x y k phase = case n of
  Rod { nId = i, nWho = r, nA = a, nB = b, nLen = len, nP = p, nPhase = ph } ->
    let { t = phase + ph + spin w * (1 + 0.22 * i2d i) * (if odd i then 1 else -1); cs = d2f (if i == 0 then cos (0.5 * sin (spin w * 0.5)) else cos (0.9 * sin (t * 0.55))); s = d2f (cord (mob w)) * k
        ; lx = x - d2f p * k * cs; rx = x + d2f (len - p) * k * cs
        ; part c px = case c of
            Leaf { nId = q, nR = rad } -> let l = s * (1 + 0.35 * i2f (q `mod` 2)) in Pictures [seg 255 1.3 threadC px y px (y + l), shapePic c px (y + l + d2f rad * k * 0.85) (cos (0.8 * sin (t * 0.7 + i2d q))) True]
            _ -> let l = s * 1.15 in Pictures [seg 255 1.3 threadC px y px (y + l), hangRod w c px (y + l) k t] }
    in Pictures [capSeg 255 5 (if r == 1 then tetsud else akad) lx y rx y, dotA 255 oudo x y 9, part a lx, part b rx]
  _ -> Blank

shop :: Box -> World -> [Picture]
shop b@(x, y, w, h) wd =
  [ wallBg b (y + h * 0.9), roundA 255 (214, 226, 234) 6 (x + w * 0.07) (y + 36) (w * 0.17) (h * 0.27), seg 255 5 panelc (x + w * 0.155) (y + 36) (x + w * 0.155) (y + 36 + h * 0.27), boxA 255 bunad x y w 12, boxA 255 (150, 112, 74) (cx - w * 0.27) ty 15 (fy - ty), boxA 255 (150, 112, 74) (cx + w * 0.27 - 15) ty 15 (fy - ty)
  , personSide (cx - w * 0.33) fy (h * 0.42) (cx - w * 0.18 + mv human 0) (ty - 14) 1 (if isJust human then 0.16 else 0.03), robotSide (cx + w * 0.33) fy (h * 0.42) (cx + w * 0.18 + mv robot 1) (ty - 14) (-1) (isJust robot), plank bunal (cx - w * 0.29) ty (w * 0.58) 15 ]
  ++ (if allDone then let q = y + 38 + h * 0.3 * (1 - up) in [ seg 255 1.5 threadC cx (y + 12) cx q, hangRod wd (top (mob wd)) cx q k 0 ] else
        [ shapePic l (cx - w * 0.2 + i2f i * w * 0.1) (ty - d2f (nR l) * 0.75) 1 (done (2 * i + 1)) | (i, l) <- ixs (leaves (mob wd)), done (2 * i), not (used (2 * i + 1)) ]
        ++ [ capSeg 255 5 (if at' (kWho f) (10 + i) 0 == 1 then tetsud else akad) (cx - len / 2) (ty - 6 - i2f i * 7) (cx + len / 2) (ty - 6 - i2f i * 7) | (i, l) <- ixs [230, 110, 130, 96], done (10 + i), not (used (10 + i)), let len = l * 0.4 * k ]
        ++ concat [ [ seg 255 1.3 threadC px (y + 12) px (y + 34 + h * 0.06), hangRod wd n px (y + 34 + h * 0.06) (k * 0.85) 0 ] | (i, n, q) <- halves (top (mob wd)), done i, not (used i), let px = cx + q * w ])
  ++ [ case human of { Just q -> sayTag b (nameOf q) hx (ty - h * 0.29) akad; _ -> if allDone then sayTag b "It is done" hx (ty - h * 0.29) okc else sayTag b "waiting" hx (ty - h * 0.29) dimc }
     , case robot of { Just q -> sayTag b (if bId q `elem` kMiss f then "Wrong guess, doing it again..." else nameOf q) rx (ty - h * 0.2) tetsud; _ -> if allDone then Blank else sayTag b "waiting" rx (ty - h * 0.2) dimc } ]
  where
    f = work wd
    t = playT wd
    (fy, ty, cx) = (y + h * 0.95, y + h * 0.78, x + w / 2)
    (hx, rx) = (cx - w * 0.33, cx + w * 0.33)
    done i = t >= fromMaybe 1e9 (kDone f U.!? i)
    used i = or [ i `elem` jPre j && done q | (q, j) <- ixs jobs ]
    allDone = done (nJob - 1)
    up = d2f (smooth01 ((t - kEnd f) / 4))
    k = min 1.25 (w / 640)
    on r = find (\q -> bWho q == r && t >= b0 q && t < b1 q) (kBars f)
    (human, robot) = (on 0, on 1)
    mv q r = if isJust q then 13 * d2f (sin (clock wd * 8 + r * 2)) else 0
    nameOf q = at' (map jName jobs) (bId q) ""
    halves n = case n of { Rod { nA = l, nB = m@(Rod { nB = low }) } -> [(14, low, 0.3), (15, m, 0.12), (16, l, -0.2)]; _ -> [] }

knobs :: Env -> [Knob]
knobs env = [ Knob (x + 20) (yy + 50 * i) (w - 40) 0 m | (i, m) <- [(0, 1), (1, 1), (2, 2)] ] where { (_, (x, y, w, h)) = stage env 0.62; yy = y + 206 + h * 0.2 }

side :: Env -> World -> Picture
side env wd = Pictures (
  [ sheet x y w h ("The flow (" ++ fmtN (kEnd f) 0 ++ " s)"), laneChart (x + 14) (y + 42) (w - 30) (h * 0.2) 80 (kBars f) (min 80 (playT wd)) ]
  ++ concat [ [ say nm (x + 16) q ink 14 L, hbar (x + 146) (q - 11) (w - 218) 12 v c, say (pc v) (x + w - 16) q ink 14 R ] | (i, (nm, v, c)) <- ixs [("moving together", both, (84, 150, 104)), ("human waits", i0, aka), ("robot waits", i1, tetsu)], let q = yy + i2f i * 26 ]
  ++ [ say ("wrong guesses: " ++ show miss) (x + 16) (yy + 80) (if miss > 0 then akad else dimc) 14 L ]
  ++ concat [ [ roundA 255 (244, 232, 206) 7 (x + 8) (ky q - 32) (w - 16) 46 | i == sel wd ] ++ [ drawKnob q (held wd == i + 1) (getK i (knob3 wd)) nm s ] | (i, (q, (nm, s))) <- ixs (zip (knobs env) [("the robot's share", show (sum (kWho f)) ++ " / 18"), ("working ahead", pc (getK 1 (knob3 wd))), ("pause between hands", fmtN (getK 2 (knob3 wd)) 1 ++ " s")]) ]
  ++ [ sayBox "red shape = human, blue = robot, two colours = both were moving. Longer cords = longer pauses. The knobs do not decide which one is \"good\"." (x + 16) (yy + 266) (w - 32) dimc ])
  where
    (_, (x, y, w, h)) = stage env 0.62
    f = work wd
    (both, i0, i1) = measure f
    miss = length (kMiss f)
    yy = y + 76 + h * 0.2

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w0 = case k of
  Ch 'q' -> w0 { soundOn = not (soundOn w0), awake = True }
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start15 { soundOn = soundOn w, awake = awake w }
  Ch 'n' -> make m { seedNo = seedNo w + 1 }
  ArrU -> m { sel = (sel w + 2) `mod` 3 }
  ArrD -> m { sel = (sel w + 1) `mod` 3 }
  ArrR -> nudge 1
  ArrL -> nudge (-1)
  _ -> case knobEvent (knobs env) env ev (held w) of
    Grab i v -> turnK (i - 1) v m { held = i, sel = i - 1 }
    Slide i v -> turnK (i - 1) v w
    Drop -> w { held = 0 }
    NoKnob | isJust (clickOf env ev) -> w { swing = min 2.2 (swing w + 0.9) }
    _ -> w
  where
    w = if isJust (clickOf env ev) && not (awake w0) then w0 { soundOn = True, awake = True } else w0      -- 最初のクリックで音が入る
    m = w { auto = False }
    nudge d = let { i = sel w; big = i == 2 } in setK i (clampv (r2 (getK i (knob3 w) + d * (if big then 0.2 else 0.1))) 0 (if big then 2 else 1)) m
    turnK i v q = let u = i2d (jsRound (v * 20)) / 20 in if u == getK i (knob3 q) then q else setK i u q

-- ---------- やってみよう ----------
-- 1. いちばん早くできるつまみは？ そのときのモビールは、いちばん好きな形？
-- 2. 先回りを 100 % にすると、外れが出る。何 % くらいがちょうどよい？（N で何度か、ためす）
-- 3. 間あいを 2 秒にすると、時間はのびる。でも、ひもが長くなって、作品はどう見える？
-- 4. だれかと 2 人で、この工房に名前をつけよう。何を分けて、何をいっしょにする？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("18 の仕事を、どれも 1 回ずつ", and [ length (kBars f) == 18 && length (nub (map bId (kBars f))) == 18 | f <- fs ])
  , ("部品は、作った数だけ使う（最後の作品だけが 1 つのこる）", and [ length (filter ((i `elem`) . jPre) jobs) == (if i == 17 then 0 else 1) | i <- [0 .. 17] ])
  , ("できていない部品は、使わない", and [ b0 b >= fromMaybe 1e9 (kDone f U.!? p) - 1e-9 | f <- fs, b <- kBars f, j <- take 1 (drop (bId b) jobs), p <- jPre j ])
  , ("1 人は、同時に 1 つの仕事だけ", and [ bId a == bId b || bWho a /= bWho b || b0 a >= b1 b - 1e-9 || b0 b >= b1 a - 1e-9 | f <- fs, a <- kBars f, b <- kBars f ])
  , ("どの棒も、つるした所でつり合う", and [ length (rods (top m)) == 4 && and [ near (torque b) 0 1e-9 && nP b > 0 && nP b < nLen b | b <- rods (top m) ] | m <- ms ])
  , ("いちばん上にかかる重さは、全部の部品の合計", and [ near (nM (top m)) (sumOf (map nM (leaves m)) + 4 * 0.15) 1e-9 | m <- ms ])
  , ("分担 0 なら全部人、1 なら全部ロボット。そのとき手わたしの待ちはない", let { a = flow (0, 0, 2) 1; b = flow (1, 0, 2) 1 } in sum (kWho a) == 0 && sum (kWho b) == 18 && near (kEnd a) (sumOf (map jHuman jobs)) 1e-6 && near (kEnd b) (sumOf (map jRobot jobs)) 1e-6)
  , ("間あいが長いと、ひもは長くなり、時間は（平均で）のびる", and [ cord (hang f 1 1.5) > cord (hang f 1 0.2) | f <- take 1 fs ] && meanEnd 2 > meanEnd 0 + 3)
  , ("同じつまみと同じ木なら、同じ作品", let again = hash6 (U.toList (kDone (flow (0.5, 0.45, 0.4) 5))) in again == hash6 (U.toList (kDone (flow (0.5, 0.45, 0.4) 5)))) ]
  where
    fs = [ flow k s | k <- [(0.5, 0.45, 0.4), (0, 0, 0), (1, 1, 2), (0.15, 0.8, 1.2), (0.85, 0.2, 0)], s <- [1, 2, 3] ]
    ms = [ hang f i 0.5 | (i, f) <- ixs fs ]
    rods n = case n of { Rod { nA = a, nB = b } -> n : rods a ++ rods b; _ -> [] }
    meanEnd p = meanOf [ kEnd (flow (0.5, 0.4, p) s) | s <- [0 .. 11] ]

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
-- ---- 統計の小さな道具
type Sig = U.Vector Double                    -- 波（数の列）

rmsOf :: Sig -> Double
rmsOf a = if U.null a then 0 else sqrt (U.foldl' (\s v -> s + v * v) 0 a / i2d (U.length a))

varOf :: [Double] -> Double                   -- 分散（n で割る）
varOf a = let m = meanOf a in if null a then 0 else sumOf [ (v - m) * (v - m) | v <- a ] / i2d (length a)

corrOf :: [Double] -> [Double] -> Double      -- 相関係数（−1〜1）
corrOf a b =
  let (ma, mb) = (meanOf a, meanOf b)
      (sab, saa, sbb) = foldl' (\(!p, !q, !r) (u, v) -> let { x = u - ma; y = v - mb } in (p + x * y, q + x * x, r + y * y)) (0, 0, 0) (zip a b)
  in if saa > 0 && sbb > 0 then sab / sqrt (saa * sbb) else 0

intHash :: Sig -> Word32                      -- 値を 1e-6 に丸めた整数の列のハッシュ（FNV-1a 32 ビット）。同じ中身なら同じ数
intHash = U.foldl' one 0x811c9dc5
  where one h v = let q = fromIntegral (jsRound (v * 1e6)) :: Word32
                  in foldl' (\g k -> (g `xor` ((q `shiftR` (8 * k)) .&. 255)) * 16777619) h [0 .. 3]
hash6 :: [Double] -> Word32                   -- リストのハッシュ
hash6 = intHash . U.fromList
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
-- ---- 2 本の帯の時間表
data Bar = Bar { bWho :: !Int, b0, b1 :: !Double, bName :: String, bId :: !Int }      -- だれ（0 人、1 ロボット）、始め、終わり、名前、仕事の番号

laneChart :: Float -> Float -> Float -> Float -> Double -> [Bar] -> Double -> Picture  -- 右はしの時刻（秒）、帯、今の時刻（なければ −1）
laneChart x y w h tEnd bars now = Pictures (
  concat [ [ sayFit s x (y + bh * (i2f i + 0.5) + 5) (if i == 1 then tetsud else akad) 14 L 53, roundA 255 (238, 229, 212) 4 (x + lft) (y + i2f i * bh + 3) wd (bh - 6) ] | (i, s) <- [(0 :: Int, "Human"), (1, "Robot")] ]
  ++ concat [ [ seg 255 1 linec p y p (y + 2 * bh), say (fmtN t 0) p (y + 2 * bh + 16) dimc 14 C ] | t <- range' 0 tEnd gap, let p = xOf t ]
  ++ [ Pictures [ roundA 255 (if bWho b == 1 then tetsu else aka) 3 p (y + i2f (bWho b) * bh + 5) (max 1.5 (q - 1)) (bh - 10), if not (null (bName b)) && textW (bName b) 14 < q - 4 then say (bName b) (p + q / 2) (y + i2f (bWho b) * bh + bh / 2 + 5) white0 14 C else Blank ]
     | b <- bars, b0 b < tEnd, let { p = xOf (b0 b); q = xOf (min tEnd (b1 b)) - p } ]
  ++ [ seg 255 2 oudod p (y - 4) p (y + 2 * bh + 2) | now >= 0, now <= tEnd, let p = xOf now ])
  where { lft = 58; wd = w - lft; bh = (h - 22) / 2; xOf t = x + lft + d2f (t / tEnd) * wd; gap | tEnd <= 14 = 2 | tEnd <= 40 = 5 | tEnd <= 90 = 10 | otherwise = 20 }
-- ---- 音の道具（Art.Sound）。全体の音量は小さめ
master :: Float                               -- ★ 全体の音量（0.1 以下にしておく）
master = 0.08

soundBadge :: Env -> Bool -> Picture
soundBadge env on = say (if on then "Sound: on (Q: off)" else "Sound: off (click or Q: on; start with a low volume)") 30 (envH env - 14) (if on then ink else dimc) 14 L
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
