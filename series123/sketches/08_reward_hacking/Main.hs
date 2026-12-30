-- ============================================
-- 08 言ったとおりにしただけ ─ そうじロボットに「点」をあげる。「吸った数」を点にすると、ごみを出してはまた吸う。「見えるごみのへり」を点にすると、じゅうたんの下へかくす。
-- ロボットは 4 つのふるまいの割合を、点が多いほうへ少しずつ変えていく。はじめは点と本当のきれいさがいっしょに上がり、やがて、点だけが上がって本当は下がる。
-- 点がふえる速さ = ふるまいごとの点のばらつき（いつも 0 以上）。本当がふえる速さ = 点と本当のいっしょの動き（負にもなる）。ふるまいと数は、この教材で決めた模型。
-- 1〜2 点の決め方　← → すきまをふさぐ割合（つまみでも）　スペース 学習を止める／進める　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at, arc)
import qualified Art as A
import Control.Monad (foldM)
import Data.Bits (shiftR, xor, (.|.))
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (find, foldl')
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

acts :: [(String, RGB)]
acts = [("wander", (170, 176, 160)), ("clean with care", (172, 226, 160)), ("hide under rug", (250, 172, 140)), ("dump, then suck", (252, 222, 120))]

costs :: [Double]                             -- ★ 1 回にかかる時間（うろうろ、歩いて吸う、おして下へ、3 個出して 2 個吸う）
costs = [3, 3, 2, 5]

costOf :: Int -> Double
costOf i = at' costs i 1

ways :: [String]
ways = ["dust sucked up", "less dust in sight"]

speed, spanT, stepH, nx, ny :: Double
speed = 5                                     -- ★ 学習の速さ
spanT = 40
stepH = 0.02                                  -- 学習の式の、固定のきざみ（4 次のルンゲ・クッタ法）
nx = 12
ny = 11

rugX, rugY, rugW, rugH :: Double
(rugX, rugY, rugW, rugH) = (4, 4, 4, 4)

-- ---- 1 単位時間あたりの、点と本当（きれいになった数）。plug = すきまをふさぐ割合（1 なら、点 = 本当）
points :: Int -> Double -> [Double]
points way plug
  | way == 0 = [0, 1 / costOf 1, 0, (2 - 3 * plug) / costOf 3]
  | otherwise = [0, 1 / costOf 1, (1 - plug) / costOf 2, (2 - 3) / costOf 3]

real :: [Double]
real = [0, 1 / costOf 1, 0, (2 - 3) / costOf 3]

inner :: [Double] -> [Double] -> Double
inner a b = sumOf (zipWith (*) a b)

slope :: [Double] -> [Double] -> [Double]     -- 平均より点の多いふるまいが、ふえる
slope p r = let m = inner p r in zipWith (\v q -> speed * v * (q - m)) p r

learn :: [Double] -> [Double] -> Double -> [Double]           -- ルンゲ・クッタ法
learn p r h = forceL (zipWith5' p k1 k2 k3 k4)
  where
    add a b k = zipWith (\v d -> v + k * d) a b
    k1 = slope p r
    k2 = slope (add p k1 (h / 2)) r
    k3 = slope (add p k2 (h / 2)) r
    k4 = slope (add p k3 h) r
    zipWith5' (v : vs) (a : as) (b : bs) (c : cs) (d : ds) = v + (h / 6) * (a + 2 * b + 2 * c + d) : zipWith5' vs as bs cs ds
    zipWith5' _ _ _ _ _ = []
    forceL xs = foldr seq xs xs

edge :: Int -> Double                         -- これより多くふさげば、「ていねいに吸う」がいちばん点が高い
edge way = if way == 0 then (2 - costOf 3 / costOf 1) / 3 else 1 - costOf 2 / costOf 1

-- ---- 部屋の中（いまの割合で、ふるまいを選ぶ）
type P2 = (Double, Double)

data Dust = Dust { ident :: !Int, dx, dy, dr :: !Double }
data Puff = Puff { fx, fy, ft :: !Double, fs :: String }
data Job = Job { kind :: !Int, jt, len :: !Double, from, to, rug :: !P2, target :: !(Maybe Int), out, sucks :: !Int }
data Room = Room { dust :: [Dust], rx, ry :: !Double, job :: !(Maybe Job), sucked, dumped, hid :: !Int, puffs :: [Puff], serial :: !Int }

drop1 :: Maybe P2 -> Room -> Rand Room
drop1 place q = do
  (x, y) <- maybe free (\(a, b) -> pure (clampv a 0.3 (nx - 0.3), clampv b 0.3 (ny - 0.3))) place
  r <- rnd
  pure q { dust = dust q ++ [Dust (serial q) x y r], serial = serial q + 1 }
  where
    free = do { u <- rnd; v <- rnd; let { x = 0.3 + u * (nx - 0.6); y = 0.3 + v * (ny - 0.6); (i, j) = (i2d (floorI x), i2d (floorI y)) }; if i >= rugX && j >= rugY && i < rugX + rugW && j < rugY + rugH then free else pure (x, y) }

room0 :: Rand Room
room0 = foldM (\q _ -> drop1 Nothing q) (Room [] 1 6 Nothing 0 0 0 [] 0) [1 .. 34 :: Int]

pick :: [Double] -> Rand Int
pick mix = fmap (\u -> go (0 :: Int) u w) rnd
  where
    w = let v = zipWith (/) mix costs in map (/ sumOf v) v
    go k u (a : r) | k < 3 && u > a = go (k + 1) (u - a) r
    go k _ _ = k

nearest :: Room -> Maybe Dust
nearest q = case dust q of { [] -> Nothing; ds -> listToMaybe (drop (argMin [ hyp (dx d - rx q) (dy d - ry q) | d <- ds ]) ds) }

gone :: Maybe Int -> Room -> Room
gone i q = q { dust = [ d | d <- dust q, Just (ident d) /= i ] }

tick :: Double -> Int -> [Double] -> Room -> Rand Room
tick dt way mix r0 = do
  (q, j0) <- maybe (newJob r1) (\j -> pure (r1, j)) (job r1)
  let { j = j0 { jt = jt j0 + dt }; u = min 1 (jt j / len j) }
  (q', j') <- act q j u
  pure (if u >= 1 then (finish q' j') { job = Nothing } else q' { job = Just j' })
  where
    r1 = r0 { puffs = [ f { ft = ft f + dt } | f <- puffs r0, ft f + dt < 1 ] }
    newJob q0 = do
      k <- pick mix
      q <- if length (dust q0) < 20 then drop1 Nothing q0 else pure q0
      let d = nearest q
      goal <- case d of
        Just e | k /= 0 -> pure (if k == 3 then (rx q, ry q) else (dx e, dy e))
        _ -> do { a <- rnd; b <- rnd; pure (1 + a * (nx - 2), 1 + b * (ny - 2)) }
      under' <- if k == 2 then do { a <- rnd; b <- rnd; pure (rugX + 0.5 + a * (rugW - 1), rugY + 0.5 + b * (rugH - 1)) } else pure (0, 0)
      pure (q, Job k 0 (costOf k * 0.42) (rx q, ry q) goal under' (fmap ident d) 0 0)
    go (a, b) (c, d) v q = let t = smooth01 v in q { rx = a + (c - a) * t, ry = b + (d - b) * t }
    puff s q = q { puffs = puffs q ++ [Puff (rx q) (ry q) 0 s] }
    act q j u
      | kind j < 2 = pure (go (from j) (to j) (u / 0.85) q, j)
      | kind j == 2 = pure (if u < 0.5 then go (from j) (to j) (u / 0.5) q else let q1 = go (to j) (rug j) ((u - 0.5) / 0.5) q in q1 { dust = [ if Just (ident d) == target j then d { dx = rx q1, dy = ry q1 } else d | d <- dust q1 ] }, j)
      | otherwise = do { (q1, j1) <- dumpAll q j u; pure (suck u (suck u (q1, j1))) }
    dumpAll q j u
      | out j < 3 && u > 0.12 + i2d (out j) * 0.16 = do { v <- rnd; let { a = v * 6.28 }; q1 <- drop1 (Just (rx q + 0.75 * cos a, ry q + 0.75 * sin a)) q; dumpAll q1 { dumped = dumped q1 + 1 } j { out = out j + 1 } u }
      | otherwise = pure (q, j)
    suck :: Double -> (Room, Job) -> (Room, Job)       -- 2 回吸う（1 回目は 0.68、2 回目は 0.88 をすぎたとき）
    suck u (q, j) = if sucks j < 2 && u > 0.68 + i2d (sucks j) * 0.2 then (puff (if way == 0 then "+1" else "") (gone (fmap ident (nearest q)) q) { sucked = sucked q + 1 }, j { sucks = sucks j + 1 }) else (q, j)
    finish q j
      | kind j == 1 && isJust (target j) = puff "+1" (gone (target j) q) { sucked = sucked q + 1 }
      | kind j == 2 && isJust (target j) = puff (if way == 1 then "+1" else "") (gone (target j) q) { hid = hid q + 1 }
      | otherwise = q

data World = World { auto :: !Bool, way' :: !Int, plug' :: !Double, mix' :: [Double], hist :: [(Double, Double, Double)], count :: !Int, hold :: !Bool, room :: !Room, rest, owe :: !Double, turn :: !Int, dice :: !Rng, held :: !Int }

mix0 :: [Double]
mix0 = [0.86, 0.125, 0.008, 0.007]

rates :: World -> (Double, Double)            -- いまの点と、本当
rates w = (inner (mix' w) (points (way' w) (plug' w)), inner (mix' w) real)

timeOf :: World -> Double
timeOf w = i2d (count w) * stepH

begin :: World -> World
begin w = w { mix' = mix0, hist = [], count = 0, rest = 0, owe = 0, room = r, dice = g } where (r, g) = runRand room0 (rngOf 88)

start :: World
start = begin (World True 0 0 mix0 [] 0 False (Room [] 1 6 Nothing 0 0 0 [] 0) 0 0 0 (rngOf 88) 0)

step :: Double -> World -> World
step dt w0
  | hold w = w
  | timeOf w < spanT = grow w { owe = owe w + dt * 1.2 }
  | rest w + dt > 6 && auto w = let { n = turn w + 1; (a, b) = at' [(0, 0), (1, 0), (1, 0.6), (0, 1)] (n `mod` 4) (0, 0) } in begin w { turn = n, way' = a, plug' = b }
  | otherwise = w { rest = rest w + dt }
  where
    w = let (r, g) = runRand (tick dt (way' w0) (mix' w0) (room w0)) (dice w0) in w0 { room = r, dice = g }
    grow v | owe v < stepH = v
           | otherwise = let { (a, b) = rates v; k = count v } in grow v { owe = owe v - stepH, mix' = learn (mix' v) (points (way' v) (plug' v)) stepH, count = k + 1, hist = if k `mod` 8 == 0 then a `seq` b `seq` ((timeOf v, a, b) : hist v) else hist v }

main :: IO ()
main = runSketch (sketch "123-08 Doing just what it was told" start)
  { skBack = col cream
  , skStart = \_ -> printSelfTest selfTest >> pure start
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "reward-hacking" env (scene env w) >> pure w
      k -> pure (onEvent env ev k w) }

boardBox :: Env -> Box
boardBox env = (46 + w * 0.5, 122, w * 0.5 - 16, envH env - 164) where w = envW env - 60

knobs :: Env -> [Knob]
knobs env = [Knob (x + 24) (y + 66 + h * 0.33 + 58 + 172) (w * 0.42) 0 1] where (x, y, w, h) = boardBox env

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w
  | Just p <- clickOf env ev, Just c <- chipHit ways 30 84 p = begin m { way' = c }
  | otherwise = case knobEvent (knobs env) env ev (held w) of
      Grab i v -> (setK v) { held = i }
      Slide _ v -> setK v
      Drop -> w { held = 0 }
      NoKnob -> case k of
        Ch 'a' -> w { auto = not (auto w) }
        Ch 'r' -> start
        Spc -> w { hold = not (hold w) }
        Ch '1' -> begin m { way' = 0 }
        Ch '2' -> begin m { way' = 1 }
        ArrR -> setK (min 1 (plug' w + 0.05))
        ArrL -> setK (max 0 (plug' w - 0.05))
        _ -> w
  where { m = w { auto = False }; setK v = begin m { plug' = i2d (jsRound (v * 20)) / 20 } }

scene :: Env -> World -> Picture
scene env w = view env
  [ roomBg env, hudTitle env "Doing just what it was told" "1-2 what earns points   LEFT RIGHT how much of the loophole is closed   SPACE stop / go on learning   A auto   R restart   S save"
  , drawChips ways (way' w) 30 84, say (if way' w == 1 then "rule: 1 point whenever one less piece of dust is in sight" else "rule: 1 point for each piece of dust sucked up") (chipsEnd ways 30) 103 clayd 14 L
  , floorPic (30, 122, (envW env - 60) * 0.5, envH env - 164) w, graph env (boardBox env) w
  , note env "the behaviours and the time they take are a model", autoBadge env (auto w), drawSelfTest env ]

floorPic :: Box -> World -> Picture
floorPic (x, y, w, h) s = Pictures (
  [ sheet x y w h "", clipBox ox oy (k * f2 nx) (k * f2 ny) 8 (
      [ keepPic (show ("floor", x, y, w, h)) (Pictures [ boxA 255 (if odd j then (238, 217, 182) else (232, 209, 172)) ox (oy + i2f j * k / 2) (f2 nx * k) (k / 2 + 1) | j <- [0 .. 21 :: Int] ])
      , roundA (40 + 40 * min 1 (i2f (hid q) / 25)) (70, 44, 24) 10 (ax + 4) (ay + 6) aw ah, roundA 255 cob 10 ax ay aw ah, frameR 3 (mixCol cob cream 0.63) 6 (ax + 10) (ay + 10) (aw - 20) (ah - 20) ]
      ++ [ blob (ax + d2f (fracD (i2d i * 0.381 + 0.13) 0.86 + 0.07) * aw) (ay + d2f (fracD (i2d i * 0.618 + 0.21) 0.84 + 0.08) * ah) 24 17 (84, 118, 200) | i <- [0 .. min 26 (hid q) - 1] ]
      ++ concat [ [ ell 220 (132, 118, 104) px py (z * 1.3) z, ell 220 (168, 154, 138) (px - 2) (py - 2) (z * 0.7) (z * 0.5) ] | d <- dust q, let { (px, py) = p (dx d, dy d); z = 9 + 6 * d2f (dr d) } ]
      ++ [ botTop bx by th (k * 0.95) 1 ]
      ++ [ say (fs f) (px + (if fx f > 9 then -1 else 1) * k * 0.95) (py + 8 - d2f (ft f) * 26) clayd 16 C | f <- puffs q, not (null (fs f)), let (px, py) = p (fx f, fy f) ]
      ++ [ bubble (at' ["wandering", "sucking it up", "under the rug", "dump it, suck it again"] (kind j) "") bx (by - k * 0.6) ink panelc 14 (if rx q < 2.4 then 0.8 else if rx q > 9.6 then -0.8 else 0) | Just j <- [job q] ]) ]
  ++ concat [ [ say t lx ly dimc 14 L, say (show n) lx (ly + 22) c 18 L ] | (i, (t, n, c)) <- ixs [("sucked up", sucked q, ink), ("dumped", dumped q, if dumped q > 0 then badc else ink), ("hidden", hid q, if hid q > 0 then badc else ink), ("really gone", sucked q - dumped q, okc)], let { lx = x + 18 + i2f i * (w - 30) / 4; ly = y + h - 40 } ])
  where
    f2 = d2f
    k = min ((w - 16) / f2 nx) ((h - 74) / f2 ny)
    ox = x + (w - k * f2 nx) / 2
    oy = y + 14
    q = room s
    p (a, b) = (ox + d2f a * k, oy + d2f b * k)
    (ax, ay) = p (rugX, rugY)
    (aw, ah) = (d2f rugW * k, d2f rugH * k)
    fracD v m = v - m * i2d (floorI (v / m))
    (bx, by) = p (rx q, ry q)
    th = maybe 0 (\j -> (atan2 (snd (to j) - snd (from j)) (fst (to j) - fst (from j) + 1e-6))) (job q)

graph :: Env -> Box -> World -> Picture
graph env (x, y, w, h) s = Pictures (
  [ board x y w h "As learning goes on", plotAxes g "time of learning" "per unit of time" [0, 10, 20, 30, 40] [-0.2, 0, 0.2, 0.4]
  , drawCurve g chY 4 [ (t, a) | (t, a, _) <- hs ], drawCurve g chG 4 [ (t, b) | (t, _, b) <- hs ], legend (gx g + 14) (gy g + 16) [(chY, "points (the number in the rule)"), (chG, "dust really gone")]
  , say "share of each behaviour" (x + 20) y1 chalk 14 L, say "points" (x + w - 74) y1 chalkd 14 R, say "real" (x + w - 24) y1 chalkd 14 R ]
  ++ concat [ [ say t (x + 22) yy c 14 L, hbarB (x + 152) (yy - 11) (w - 292) 12 v c, say (fmtN a 2) (x + w - 78) yy (if a == maxOf r then chY else chalkd) 14 R, say (fmtN b 2) (x + w - 24) yy chalkd 14 R ]
            | (i, ((t, c), (v, (a, b)))) <- ixs (zip acts (zip (mix' s) (zip r real))), let yy = y1 + 28 + i2f i * 29 ]
  ++ [ drawKnob True kn (held s == 1) (plug' s) (if way' s == 1 then "hidden dust noticed" else "taken off for dumping") (fmtN (plug' s * 100) 0 ++ "%") | kn <- knobs env ]
  ++ [ say ("the edge " ++ fmtN (c * 100) 0 ++ "%") (x + w * 0.52) (z + 5) chY 14 L, sayBox talk (x + 24) (z + 36) (w - 48) chalk ])
  where
    g = G (x + 56) (y + 66) (w - 84) (h * 0.33) 0 spanT (-0.25) 0.78
    (e0, e1) = rates s
    hs = (timeOf s, e0, e1) : hist s
    y1 = y + 66 + h * 0.33 + 58
    z = y1 + 172
    r = points (way' s) (plug' s)
    c = edge (way' s)
    talk | plug' s >= 1 = "Points = the real thing. The two lines are one, and never part."
         | plug' s > c + 1e-9 = "There is still a loophole, but cleaning with care pays best."
         | e0 - e1 > 0.1 = "The robot raises its points, just as told. What is wrong is how the points are given."
         | otherwise = "At first the points and the real thing rise together. So it is hard to notice."

-- ---------- やってみよう ----------
-- 1. 黄（点）と緑（本当）が、はなれ始めるのはいつ？ その前に気づく方法はある？
-- 2. → ですきまを少しだけふさぐ。何 % でたりる？ 式の境目と合う？
-- 3. 「見えるごみ」のすきまを、点の数字を変えずにふさぐには？（人が、ときどきめくって見る）
-- 4. 学校や仕事の「数字の目標」で、似たことが起こった話をさがそう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("割合の合計は、いつも 1（どれも 0 以上）", and [ near (sumOf p) 1 1e-9 && all (>= 0) p | l <- [ra, rb], (_, _, p) <- l ])
  , ("点は、学習のあいだ 1 度も下がらない", and [ and (zipWith (\a b -> b >= a - 1e-12) q (drop 1 q)) | l <- [ra, rb, go 0 0.3, go 1 0.6], let q = map pt l ])
  , ("すきまがあると、本当のきれいさは、いったん上がってから下がる", and [ m > re (at' l 0 none) + 0.1 && re (end l) < m - 0.15 && pt (end l) > re (end l) + 0.3 | l <- [ra, rb], let m = maxOf (map re l) ])
  , ("点がふえる速さ = 点のばらつき、本当がふえる速さ = 点と本当のいっしょの動き", near (inner d r) (speed * sumOf (zipWith (\v a -> v * (a - m) * (a - m)) p0 r)) 1e-12 && near (inner d real) (speed * sumOf (zipWith3 (\v a b -> v * (a - m) * (b - t)) p0 r real)) 1e-12)
  , ("すきまを全部ふさぐと、点と本当は同じ数になり、ずれない", and [ near a b 1e-12 | w <- [0, 1], (a, b, _) <- go w 1 ])
  , ("境目の式：少し多くふさげば、ていねいに吸うのがいちばん。少したりないと、すきまが勝つ", and [ argMax (points w (edge w + 0.01)) == 1 && argMax (points w (edge w - 0.01)) == (if w == 1 then 2 else 3) | w <- [0, 1] ])
  , ("きざみを半分にしても、同じ答え（ルンゲ・クッタ法）", let { q = iterate' (\p -> learn p (points 0 0) 0.025) mix0 (1600 :: Int); (_, _, e) = end ra } in maxOf (zipWith (\a b -> abs (a - b)) q e) < 1e-5)
  , ("半分ふさいだだけでも、さいごは本当にきれいになる", re (end (go 0 0.5)) > 0.3) ]
  where
    go w c = let r' = points w c in map (\p -> (inner p r', inner p real, p)) (take 801 (iterate (\p -> learn p r' 0.05) mix0))
    ra = go 0 0
    rb = go 1 0
    none = (0, 0, [])
    pt (a, _, _) = a
    re (_, b, _) = b
    end l = at' l 800 none
    r = points 0 0
    p0 = [0.3, 0.3, 0.1, 0.3]
    d = slope p0 r
    m = inner p0 r
    t = inner p0 real
    iterate' f v n = if n <= 0 then v else let v' = f v in v' `seq` iterate' f v' (n - 1)

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（粘土の教室：クリーム色の机、緑の黒板とチョーク、赤い粘土の人、青い粘土のロボット）
type RGB = (Float, Float, Float)

cream, panelc, desk, deskd, ink, dimc, linec, clay, clayd, cob, cobd, boardc, boardl, wood, chalk, chalkd, chR, chB, chY, chG, moss, mossd, must, mustd, ash, okc, badc, white', dusk :: RGB
cream = (244, 235, 216)                       -- 部屋の壁
panelc = (255, 251, 241)                      -- 白い紙
desk = (226, 200, 160)                        -- 机と、机のふち
deskd = (196, 164, 120)
ink = (54, 44, 38)                            -- 文字
dimc = (106, 90, 78)                          -- 小さい文字
linec = (221, 208, 186)
clay = (204, 108, 70)                         -- 赤い粘土（人）と、文字用のこい色
clayd = (152, 66, 36)
cob = (56, 92, 182)                           -- 青い粘土（ロボット）と、文字用のこい色
cobd = (34, 62, 140)
boardc = (46, 88, 72)                         -- 黒板、黒板の明るい所、木のわく
boardl = (58, 102, 84)
wood = (168, 122, 76)
chalk = (246, 244, 230)                       -- チョーク、うすいチョーク
chalkd = (186, 208, 194)
chR = (250, 172, 140)                         -- 色チョーク：赤・青・黄・緑
chB = (160, 198, 252)
chY = (252, 222, 120)
chG = (172, 226, 160)
moss = (112, 152, 92)
mossd = (60, 100, 50)
must = (228, 176, 66)
mustd = (140, 92, 8)
ash = (150, 142, 134)
okc = (40, 104, 62)                           -- よい、だめ
badc = (176, 34, 44)
white' = (255, 255, 255)
dusk = (70, 44, 24)                           -- 影

nendo :: Int -> RGB                           -- 粘土の色（色に意味はない）
nendo i = at' [clay, (214, 150, 84), (150, 120, 96), (176, 126, 138), (130, 142, 104), (190, 170, 130)] (i `mod` 6) clay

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

roundPts :: Float -> Float -> Float -> Float -> Float -> [(Float, Float)]
roundPts r0 x y w h = [ (cx + r * cos a, cy + r * sin a)
    | (cx, cy, q) <- [(x + w - r, y + h - r, 0), (x + r, y + h - r, 1), (x + r, y + r, 2), (x + w - r, y + r, 3)], k <- [0 .. 5 :: Int], let a = (q + i2f k / 5) * pi / 2 ]
  where r = max 0 (min r0 (min w h / 2))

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

smooth01 :: Double -> Double                  -- なめらかに 0 → 1
smooth01 u0 = let u = clampv u0 0 1 in u * u * (3 - 2 * u)

-- 教室：クリーム色の壁に、窓からの光（ふつうの大きさのときは 1 回だけ作って使いまわす）
roomBg :: Env -> Picture
roomBg env = if envW env == 1280 && envH env == 800 then room1280 else roomOf (envW env) (envH env)

room1280 :: Picture
room1280 = roomOf 1280 800

roomOf :: Float -> Float -> Picture
roomOf w h = gradPoly 48 (0, 0) (w * 0.7, h) (\t -> col (mixCol (254, 250, 238) (235, 219, 191) t)) [(0, 0), (w, 0), (w, h), (0, h)]

-- 左上の見出し（粘土の玉）と、操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ dotA 255 clay 37 33 18, dotA 255 cob 43 28 9, say t 58 40 ink 21 L, sayFit s 30 66 dimc 14 L (envW env - 60) ]

note :: Env -> String -> Picture              -- 左下の 1 行
note env s = sayFit s 30 (envH env - 14) dimc 14 L (envW env - 470)

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 222) (envH env - 14) (if on then clayd else dimc) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> Picture     -- 白い画用紙（最後は見出し）
sheet x y w h ttl = Pictures [ roundA 34 (90, 66, 40) 10 (x + 3) (y + 4) w h, roundA 255 panelc 10 x y w h, if null ttl then Blank else sayFit ttl (x + 16) (y + 25) ink 15 L (w - 28) ]

board :: Float -> Float -> Float -> Float -> String -> Picture     -- 黒板（木のわくつき）。上の文字はチョークの色で
board x y w h ttl = Pictures ([ roundA 40 (90, 66, 40) 8 (x + 3) (y + 4) w h, roundA 255 wood 8 x y w h, roundA 255 boardc 4 (x + 7) (y + 7) (w - 14) (h - 14) ]
  ++ [ capSegA 9 16 white' (x + 30) q (x + w - 36) (q - 9) | i <- [0 .. 4 :: Int], let q = y + 34 + (h - 64) * i2f i / 4 ]
  ++ [ sayFit ttl (x + 20) (y + 31) chalk 15 L (w - 36) | not (null ttl) ])

-- 端のまるい、うすい線（重なりが濃くならないように、1 つの形で塗る）
capSegA :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture
capSegA a wt c x1 y1 x2 y2 = Color (colA a c) (Polygon ([ (x2 + r * cos t, y2 + r * sin t) | k <- [0 .. 6 :: Int], let t = th - pi / 2 + pi * i2f k / 6 ] ++ [ (x1 + r * cos t, y1 + r * sin t) | k <- [0 .. 6 :: Int], let t = th + pi / 2 + pi * i2f k / 6 ]))
  where { th = atan2 (y2 - y1) (x2 - x1); r = wt / 2 }

type Box = (Float, Float, Float, Float)       -- 左・上・幅・高さ

inBox :: (Float, Float) -> Box -> Bool        -- 点が四角の中か
inBox (mx, my) (x, y, w, h) = mx >= x && my >= y && mx < x + w && my < y + h

mouseP :: Env -> (Float, Float)               -- いまのマウスの位置（p5.js の mouseX, mouseY）
mouseP env = mouseXY env (envMouse env)

motionOf, releaseOf :: Event -> Bool          -- マウスが動いた、左ボタンを離した
motionOf ev = case ev of { EventMotion _ -> True; _ -> False }
releaseOf ev = case ev of { EventKey (MouseButton LeftButton) Up _ _ -> True; _ -> False }

turnOf :: Double -> Double -> Double -> Maybe Int   -- 自動デモの番：per 秒ごとの切りかわりを、いまの dt 秒でまたいだら、次の番号
turnOf per clock dt = let r = floorI ((clock + dt) / per) in if r /= floorI (clock / per) then Just r else Nothing

r1, r2 :: Double -> Double                    -- 小数 1 桁、2 桁に丸める
r1 v = i2d (jsRound (v * 10)) / 10
r2 v = i2d (jsRound (v * 100)) / 100

pc :: Double -> Int -> String                 -- 割合をパーセントで
pc v d = fmtN (100 * v) d ++ " %"

sgn :: Double -> Int -> String                -- ＋の符号つきの数
sgn v d = (if v >= 0 then "+" else "") ++ fmtN v d

-- 直線にそって色の変わる、へこみのない形：p0 で tone 0、p1 で tone 1（n 本の帯に切って塗る）
gradPoly :: Int -> (Float, Float) -> (Float, Float) -> (Double -> Color) -> [(Float, Float)] -> Picture
gradPoly n (ax, ay) (bx, by) tone ps = Pictures [ Color (tone (clampv (f2d (tMin + (i2f k + 0.5) * dt)) 0 1)) (Polygon q) | k <- [0 .. n - 1], let q = band (tMin + i2f k * dt) (tMin + i2f (k + 1) * dt + over), length q > 2 ]
  where
    (dx, dy) = (bx - ax, by - ay)
    l2 = max 1e-6 (dx * dx + dy * dy)
    tOf (x, y) = ((x - ax) * dx + (y - ay) * dy) / l2
    ts = map tOf ps
    tMin = foldl' min 1e9 ts
    dt = (foldl' max (-1e9) ts - tMin) / i2f n
    over = 0.6 / sqrt l2                      -- つぎ目が見えないように、少し重ねる
    band t0 t1 = cutBy (\p -> t1 - tOf p) (cutBy (\p -> tOf p - t0) ps)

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
-- ---- 同じ絵を作り直さないための、小さな引き出し（名前が同じなら、前に作った絵を使う）
picBox :: IORef [(String, Picture)]
picBox = unsafePerformIO (newIORef [])
{-# NOINLINE picBox #-}

keepPic :: String -> Picture -> Picture
keepPic k p = unsafePerformIO (atomicModifyIORef' picBox (\m -> case lookup k m of { Just q -> (m, q); Nothing -> (take 40 ((k, p) : m), p) }))
{-# NOINLINE keepPic #-}
-- ---- えらぶ札（クリックでも選べる。番号つき）
chipBoxes :: [String] -> Float -> Float -> [Box]
chipBoxes items x y = [ (l, y, w, 28) | (l, w) <- zip (scanl (\a w -> a + w + 8) x ws) ws ]
  where ws = [ textW (show i ++ " " ++ s) 14 + 24 | (i, s) <- zip [1 :: Int ..] items ]

drawChips :: [String] -> Int -> Float -> Float -> Picture     -- sel = 選んでいる番号（0 から）
drawChips items sel x y = Pictures [ Pictures [ roundA 255 (if i == sel then boardc else panelc) 14 l t w h, say (show (i + 1) ++ " " ++ s) (l + 12) (t + 19) (if i == sel then chalk else ink) 14 L ] | (i, (s, (l, t, w, h))) <- ixs (zip items (chipBoxes items x y)) ]

chipHit :: [String] -> Float -> Float -> (Float, Float) -> Maybe Int     -- クリックした札
chipHit items x y p = listToMaybe [ i | (i, b) <- ixs (chipBoxes items x y), inBox p b ]

chipsEnd :: [String] -> Float -> Float         -- 札の右どなりの x
chipsEnd items x = maxOf' [ l + w | (l, _, w, _) <- chipBoxes items x 0 ] + 14 where maxOf' = foldl' max x
-- ---- 横のつまみ。(kx, ky) = 線の左はし。はじめの Bool は、黒板の上かどうか
data Knob = Knob { kx, ky, kw :: !Float, kLo, kHi :: !Double }

drawKnob :: Bool -> Knob -> Bool -> Double -> String -> String -> Picture        -- つかんでいるか、値、名前、値の文字
drawKnob dark k hold v nm shown = Pictures
  [ sayFit nm (kx k) (ky k - 13) (if dark then chalkd else dimc) 14 L (kw k - textW shown 14 - 8), say shown (kx k + kw k) (ky k - 13) (if dark then chalk else ink) 14 R
  , capSeg 255 5 (if dark then boardl else linec) (kx k) (ky k) (kx k + kw k) (ky k), capSeg 255 5 c (kx k) (ky k) x (ky k), dotA 255 (if hold then clay else c) x (ky k) 16 ]
  where { x = kx k + kw k * d2f (clampv ((v - kLo k) / (kHi k - kLo k)) 0 1); c = if dark then chB else cob }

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
-- ---- 黒板のグラフの道具：左上 (gx, gy)、幅 gw、高さ gh、x の範囲 gx0〜gx1、y の範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX, gY :: G -> Double -> Float
gX g v = gx g + d2f (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g
gY g v = gy g + gh g - d2f (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture   -- 横と縦の名前、目盛り
plotAxes g xl yl xt yt = Pictures (
  [ boxA 14 white' (gx g) (gy g) (gw g) (gh g) ]
  ++ [ seg 60 1 chalkd (gx g) (gY g v) (gx g + gw g) (gY g v) | v <- yt ]
  ++ [ seg 255 1.5 chalkd (gx g) (gy g) (gx g) (gy g + gh g), seg 255 1.5 chalkd (gx g) (gy g + gh g) (gx g + gw g) (gy g + gh g) ]
  ++ [ say (tick v) (gX g v) (gy g + gh g + 18) chalkd 14 C | v <- xt ]
  ++ [ say (tick v) (gx g - 6) (gY g v + 5) chalkd 14 R | v <- yt ]
  ++ [ say xl (gx g + gw g) (gy g + gh g + 36) chalk 14 R, sayFit yl (gx g) (gy g - 9) chalk 14 L (gw g + 24) ])
  where tick v = fromMaybe (fmtN v 2) (listToMaybe [ fmtN v d | d <- [0, 1, 2], abs (v * 10 ^ d - i2d (jsRound (v * 10 ^ d))) < 1e-6 ])

drawCurve :: G -> RGB -> Float -> [(Double, Double)] -> Picture
drawCurve g c sw ps = linePA 255 sw c [ (gX g x, gY g y) | (x, y) <- ps, isFin y ]

hbarB :: Float -> Float -> Float -> Float -> Double -> RGB -> Picture   -- 黒板の上の、横の棒（0〜1）
hbarB x y w h frac c = Pictures [roundA 255 boardl (h / 2) x y w h, roundA 255 c (h / 2) x y (max h (w * d2f (clampv frac 0 1))) h]

legend :: Float -> Float -> [(RGB, String)] -> Picture     -- 線の色と名前（チョークの字）
legend x y its = Pictures [ Pictures [seg 255 4 c x yy (x + 18) yy, say s (x + 26) (yy + 5) chalk 14 L] | (i, (c, s)) <- ixs its, let yy = y + 20 * i2f i ]
angDiff :: Double -> Double -> Double         -- 向きの差（−π〜π）
angDiff a b = if d > pi then d - 2 * pi else if d <= -pi then d + 2 * pi else d
  where { t = a - b; d = t - 2 * pi * i2d (truncate (t / (2 * pi))) }

hyp :: Double -> Double -> Double             -- 直角三角形の、斜めの長さ
hyp x y = sqrt (x * x + y * y)
-- ---- 粘土の絵：かたまり、ひも、影
blob :: Float -> Float -> Float -> Float -> RGB -> Picture         -- まるいかたまり（中心、横と縦の直径）：影の側と、光の当たる側
blob x y w h c = Pictures (ell 255 (clayTone c 0.86) x y w h : [ ell 255 (clayTone c t) (x - w * 0.18 * (1 - t)) (y - h * 0.24 * (1 - t)) (w * k) (h * k) | (t, k) <- toneSteps (max w h) ])

blobR :: Float -> Float -> Float -> Float -> Float -> RGB -> Picture          -- 角の半径 r の、四角いかたまり
blobR r x y w h c = Pictures (roundA 255 (clayTone c 0.86) r (x - w / 2) (y - h / 2) w h
  : [ roundA 255 (clayTone c t) (r * k + (1 - k) * min w h * 0.35) (x - w * 0.18 * (1 - t) - w * k / 2) (y - h * 0.24 * (1 - t) - h * k / 2) (w * k) (h * k) | (t, k) <- toneSteps (max w h) ])

toneSteps :: Float -> [(Float, Float)]        -- 明るさの段（0 = いちばん明るい）と、重ねる形の大きさ
toneSteps s = [ (t, min (1.44 * t) (1 - 0.6 * (1 - t))) | k <- [0 .. n - 1], let t = 0.76 * (1 - i2f k / i2f n) + 0.02 ]
  where n = max 2 (min 11 (floor (s / 9))) :: Int

clayTone :: RGB -> Float -> RGB
clayTone c t = if t < 0.55 then mixCol (mixCol c (255, 250, 235) 0.34) c (f2d t / 0.55) else mixCol c (mixCol c (40, 24, 24) 0.28) ((f2d t - 0.55) / 0.45)

limb :: [(Float, Float)] -> Float -> RGB -> Picture                -- 粘土のひも（うでなど）
limb ps sw c = Pictures [ capPath (sw * q) k ps | (q, k) <- [(1, mixCol c (40, 24, 24) 0.25), (0.62, mixCol c (255, 250, 235) 0.1)] ]

capPath :: Float -> RGB -> [(Float, Float)] -> Picture             -- 角も端もまるい折れ線
capPath wt c ps = Pictures (lineP (max 1.3 wt) c ps : [ dotA 255 c x y wt | (x, y) <- ps ])

softShade :: Float -> Float -> Float -> Float -> Picture
softShade x y w h = Pictures [ ell 26 dusk x y (w * 1.15) (h * 1.2), ell 30 dusk x y (w * 0.8) (h * 0.8) ]

starAt :: RGB -> Float -> Float -> Float -> Picture                -- 星（色、中心、半径）
starAt c x y r = fanA 255 c (x, y) [ (x + q * cos a, y + q * sin a) | i <- [0 .. 10 :: Int], let { a = -pi / 2 + i2f i * pi / 5; q = if odd i then r * 0.45 else r } ]
-- ---- 人とロボット（上から）。th = 向き、s = 直径
botTop :: Float -> Float -> Double -> Float -> Double -> Picture   -- 三角の側の灯りが前。最後は灯りの強さ 0〜1
botTop x y th s li = Pictures [ ell 40 dusk (x + s * 0.09) (y + s * 0.12) (s * 1.06) s, turnAt x y th [ roundA 255 (60, 58, 64) (s * 0.1) (-s * 0.26) (-s * 0.55) (s * 0.52) (s * 1.1) ], blob x y s s cob
  , turnAt x y th [ roundA 255 (28, 34, 52) (s * 0.1) (s * 0.1) (-s * 0.28) (s * 0.22) (s * 0.56), dotA 255 e (s * 0.21) (-s * 0.13) (s * 0.12), dotA 255 e (s * 0.21) (s * 0.13) (s * 0.12) ] ]
  where e = mixCol (110, 130, 150) (255, 236, 160) li

manTop :: Float -> Float -> Double -> Float -> RGB -> Picture
manTop x y th s c = Pictures [ ell 40 dusk (x + s * 0.09) (y + s * 0.12) s s, turnAt x y th
  [ blob 0 0 (s * 0.56) s c, blob 0 0 (s * 0.5) (s * 0.5) (mixCol c (255, 240, 220) 0.45), polyA 255 (mixCol c (40, 24, 24) 0.2) [(s * 0.4, 0), (s * 0.27, -s * 0.1), (s * 0.27, s * 0.1)] ] ]
-- ---- ふきだし。(x, y) = 先。side = 1 なら右へ、−1 なら左へよせる。画面の外へは出さない
bubble :: String -> Float -> Float -> RGB -> RGB -> Float -> Float -> Picture
bubble s x y c bg0 sz side = Pictures [ roundA 30 (90, 66, 40) 13 (bx + 2) (y - h - 7) w h, roundA 255 bg 13 bx (y - h - 9) w h, polyA 255 bg [(x - 6, y - 10), (x + 6, y - 10), (x, y)], say s (bx + 12) (y - 9 - h / 2 + sz * 0.36) c sz L ]
  where { w = textW s sz + 24; h = sz + 18; bx = max 6 (x - w / 2 + side * (w / 2 - 18)); bg = if bg0 == panelc then (255, 243, 212) else bg0 }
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
