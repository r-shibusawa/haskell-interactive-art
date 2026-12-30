-- ============================================
-- 02 押して直す ─ お茶を運ぶロボットの道すじを、人がひょいと押す。「じゃま」として受け流して元の道にもどる？ それとも「望みを教えてくれた」と受けとる？
-- 道 = いちばん安い道（まっすぐでなめらかなほど安く、いやな物の近くほど高い）。押されて動いた道と、もとの道の特徴の差のぶんだけ、「近づきたくなさ」の重みを変えると、次の部屋からも道が変わる。
-- 押したずれは、となりへ、遠いほど小さく広がる（はじめと行き先は動かない）。望みは合成の先生が決めたもの。見積もりの式と数は、この教材で決めた小さな模型。
-- 1 望みを学ぶ　2 その場だけ　V 1 つの望みだけ直す　← → 学ぶ速さ　ドラッグ ロボットを押す　N 次の部屋　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at, arc)
import qualified Art as A
import Data.Bits (shiftR, xor, (.|.))
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

type P2 = (Double, Double)

wide, deep, reach :: Double                   -- 部屋（m）、★ 「近い」の広さ（m）
wide = 8
deep = 5
reach = 0.75

nP :: Int                                     -- 道の点の数
nP = 40

learn0, pushK, stiff, gapT :: Double
learn0 = 9                                    -- ★ 学ぶ速さ、押す強さ、道のかたさ
pushK = 0.08
stiff = 16
gapT = 0.85                                   -- ★ 先生（合成）の望み：ねこから 0.85 m より近い道は、押す。日だまりは気にしない

ways :: [String]
ways = ["learn the wish", "this time only"]

-- ---- 部屋と、いちばん安い道
data Room = Room { from, goal :: !P2, things :: [P2], side :: !Double }

makeRoom :: Int -> Room
makeRoom n = withSeed (n * 733) (do
  u <- rnd
  p <- rnd
  q <- rnd
  c <- rnd
  v <- rnd
  e <- rnd
  f <- rnd
  let { s = if u < 0.5 then 1 else -1; a = (0.5, 2.5 + 0.7 * (p - 0.5)); b = (7.5, 2.5 + 0.7 * (q - 0.5)); cx = 3 + 0.5 * c; vx = 5.2 + 0.5 * v
      ; on x = snd a + (snd b - snd a) * (x - fst a) / (fst b - fst a) }
  pure (Room a b [(cx, on cx + s * (0.2 + 0.15 * e)), (vx, on vx - s * (0.45 + 0.25 * f))] s))

closeness :: P2 -> P2 -> Double
closeness (x, y) (a, b) = let { dx = x - a; dy = y - b } in exp (-(dx * dx + dy * dy) / (2 * reach * reach))

feats :: [P2] -> [P2] -> [Double]             -- 特徴 = 道ぜんたいの「近さ」の平均（ねこ、日だまり）
feats path = map (\o -> meanOf [ closeness p o | p <- path ])

spread :: [Double] -> [Double]                -- となりとつながる行列（2, −1, −1）を解く：1 点を押すと、まわりもついてくる。両はしは動かない
spread us = foldr back [] (go 0 0 us)
  where
    go c d vs = case vs of { [] -> []; (u : r) -> let { m = 2 + c; c' = -1 / m; d' = (u + d) / m } in (c', d') : go c' d' r }
    back (c, d) r = case r of { [] -> [d]; (n : _) -> (d - c * n) : r }

bend :: [P2] -> [P2] -> [P2]                  -- 力 F で押したあとの道
bend path f = zipWith (\(x, y) (a, b) -> let { !p = x + a; !q = y + b } in (p, q)) path ([(0, 0)] ++ zip (spread (map fst inner)) (spread (map snd inner)) ++ [(0, 0)])
  where inner = take (length path - 2) (drop 1 f)

costOf :: [P2] -> [Double] -> [P2] -> Double  -- 道の値段
costOf path w ts = stiff * i2d n * s / 1600 + sumOf (zipWith (*) w (feats path ts))
  where { n = length path - 1; s = sumOf (zipWith (\(a, b) (c, d) -> (c - a) * (c - a) + (d - b) * (d - b)) path (drop 1 path)) }

plan :: P2 -> P2 -> [Double] -> [P2] -> Int -> [P2]   -- 値段の坂をくだる（1 歩ごとに、その行列でならす）
plan (ax, ay) (bx, by) w ts n
  | sumOf w < 1e-9 = line0
  | otherwise = go (0 :: Int) line0
  where
    line0 = [ (ax + (bx - ax) * i2d i / i2d n, ay + (by - ay) * i2d i / i2d n) | i <- [0 .. n] ]
    k = stiff * i2d n / 800
    go it p = if it >= 120 then p else go (it + 1) (bend p ([(0, 0)] ++ zipWith3 force p (drop 1 p) (drop 2 p) ++ [(0, 0)]))
    force (x0, y0) p@(x, y) (x1, y1) = (0.3 * (gx' + k * (x0 + x1 - 2 * x)) / k, 0.3 * (gy' + k * (y0 + y1 - 2 * y)) / k)
      where { cs = [ (c * (x - ox), c * (y - oy)) | (wj, o@(ox, oy)) <- zip w ts, let c = wj * closeness p o / (reach * reach * i2d (n + 1)) ]; gx' = sumOf (map fst cs); gy' = sumOf (map snd cs) }

shove :: [P2] -> Int -> P2 -> [P2]            -- 道の i 番目の点を、f の向きに押す
shove path i f = bend path [ if j == i then f else (0, 0) | (j, _) <- ixs path ]

learn :: [Double] -> [P2] -> [P2] -> [P2] -> Double -> Bool -> [Double]    -- 近さがへったぶんだけ、「近づきたくなさ」をふやす（ふえたら、へらす）
learn w before after ts rate single = zipWith (\v x -> clampv (v + rate * x) 0 3) w d
  where
    d0 = zipWith (-) (feats before ts) (feats after ts)
    d = if single then (let k = argMax (map abs d0) in [ if j == k then v else 0 | (j, v) <- ixs d0 ]) else d0

closest :: [P2] -> P2 -> (Int, Double)        -- いちばん近い点の番号と、距離
closest path (a, b) = let { ds = [ hyp (x - a) (y - b) | (x, y) <- path ]; i = argMin ds } in (i, at' ds i 1e9)

place :: [P2] -> Double -> P2                 -- 道の「at 番目」の場所
place path t = case drop i path of { ((a, b) : (c, d) : _) -> (a + (c - a) * u, b + (d - b) * u); ((a, b) : _) -> (a, b); _ -> (0, 0) }
  where { i = clampI (floorI t) 0 (length path - 2); u = t - i2d i }

-- ---- 1 つの部屋を通るロボット
data Trip = Trip { room :: !Room, path, first :: [P2], pos, age :: !Double, pushes :: !Int, flash, end :: !Double, trail :: [P2], shoveAt, dir :: !P2 }

data World = World { auto :: !Bool, way :: !Int, single :: !Bool, rate :: !Double, roomNo :: !Int, trip :: !Trip, want :: [Double], logs :: [[Int]], hist :: [[Double]], drag :: !(Maybe (Float, Float)) }

enter, begin :: World -> World
enter w = w { trip = Trip r p p 0 0 0 0 0 [] (0, 0) (0, 1) }
  where { r = makeRoom (roomNo w); p = plan (from r) (goal r) (want w) (things r) nP }
begin w = enter w { roomNo = 1, want = [0, 0], logs = modifyAt (way w) (const []) (logs w), hist = [[0, 0]] }

start :: World
start = begin (World True 0 False learn0 1 (Trip (makeRoom 1) [] [] 0 0 0 0 0 [] (0, 0) (0, 1)) [0, 0] [[], []] [] Nothing)

push :: Int -> P2 -> World -> World
push i0 f w
  | length rest < 6 = w
  | otherwise = w { want = want', hist = drop (length (hist w) - 39) (hist w) ++ [want'], trip = q { path = take k (path q) ++ new, pos = i2d k, pushes = pushes q + 1, flash = 1, shoveAt = at' after i (0, 0), dir = f } }
  where
    q = trip w
    r = room q
    k = floorI (pos q)
    here = place (path q) (pos q)
    rest = here : drop (k + 1) (path q)
    i = clampI (i0 - k) 1 (length rest - 2)
    after = shove rest i f
    want' = if way w == 0 then learn (want w) rest after (things r) (rate w) (single w) else want w
    new = if way w == 0 && sumOf want' > 0.02 then plan here (goal r) want' (things r) (length rest - 1) else after

step :: Double -> World -> World
step dt w0
  | age q < 0.6 = w
  | pos q < i2d nP = arrive (autoPush w { trip = moved })
  | end q + dt > 0.9 = let n = roomNo w + 1 in if auto w && n > 6 then begin w { way = 1 - way w } else enter w { roomNo = n }
  | otherwise = w { trip = q { end = end q + dt } }
  where
    q0 = trip w0
    q = q0 { age = age q0 + dt, flash = max 0 (flash q0 - dt * 0.7) }
    w = w0 { trip = q }
    p' = min (i2d nP) (pos q + dt * 7)
    moved = let !s@(!_, !_) = place (path q) p' in q { pos = p', trail = s : trail q }
    autoPush v | auto v && flash q < 0.5 && c1 < gapT && i2d c0 > p' + 1 && i2d c0 - p' < 9 = push c0 (0, negate (side (room q)) * pushK) v
               | otherwise = v
      where (c0, c1) = closest (path q) (at' (things (room q)) 0 (0, 0))
    arrive v = if pos (trip v) >= i2d nP then v { logs = modifyAt (way v) (\l -> drop (length l - 7) l ++ [pushes (trip v)]) (logs v) } else v

main :: IO ()
main = runSketch (sketch "123-02 Correcting by a push" start)
  { skBack = col cream
  , skStart = \_ -> printSelfTest selfTest >> pure start
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "physical-correction" env (scene env w) >> pure w
      k -> pure (onEvent env ev k w) }

floorBox :: Env -> Box
floorBox env = (30, 122, (envW env - 60) * 0.62, envH env - 164)

data View = View { vx, vy, vk :: !Float }

viewOf :: Box -> View
viewOf (x, y, w, h) = View (x + (w - d2f wide * k) / 2) (y + (h - d2f deep * k) / 2) k where k = min (w / d2f wide) (h / d2f deep)

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w
  | Just p <- clickOf env ev = case chipHit ways 30 84 p of
      Just c -> begin m { way = c }
      _ | inBox p (floorBox env) -> m { drag = Just p }
        | otherwise -> w
  | releaseOf ev = case drag w of
      Just s | pos (trip w) < i2d nP -> (pull s (mouseP env)) { drag = Nothing }
      _ -> w { drag = Nothing }
  | otherwise = case k of
      Ch 'a' -> w { auto = not (auto w) }
      Ch 'r' -> start
      Ch '1' -> begin m { way = 0 }
      Ch '2' -> begin m { way = 1 }
      Ch 'v' -> begin m { single = not (single w) }
      ArrR -> m { rate = min 20 (rate w + 1) }
      ArrL -> m { rate = max 0 (rate w - 1) }
      Ch 'n' -> enter m { roomNo = roomNo w + 1 }
      _ -> w
  where
    m = w { auto = False }
    v = viewOf (floorBox env)
    pull (ax, ay) (bx, by) =
      let { dx = f2d ((bx - ax) / vk v); dy = f2d ((by - ay) / vk v); l = hyp dx dy; s = min 1 (1.2 / l) * pushK; p = (f2d ((ax - vx v) / vk v), f2d ((ay - vy v) / vk v)) }
      in if l > 0.05 then push (max (floorI (pos (trip w)) + 2) (fst (closest (path (trip w)) p))) (dx * s, dy * s) w else w

scene :: Env -> World -> Picture
scene env w = view env
  [ roomBg env, hudTitle env "Correcting by a push" "1 learn the wish   2 this time only   V one wish only   LEFT RIGHT learning speed   drag: push the robot   N next room   A auto   R restart   S save"
  , drawChips ways (way w) 30 84, say ("change " ++ (if single w then "only the wish that changed most" else "every wish that changed") ++ " (V)") (chipsEnd ways 30) 103 clayd 14 L
  , floorPic b (mouseP env) w, sidePic (30 + wl + 16, 122, envW env - 76 - wl, envH env - 164) w
  , note env "synthetic teacher and rooms; the update rule is a small model", autoBadge env (auto w), drawSelfTest env ]
  where b@(_, _, wl, _) = floorBox env

floorPic :: Box -> (Float, Float) -> World -> Picture
floorPic b@(x, y, w, h) (mx, my) s = Pictures
  [ keepPic (show ("boards", b)) (clipBox x y w h 10 (concat [ boxA 255 (if odd j then (238, 217, 182) else (232, 209, 172)) x (y + i2f j * st) w (st + 1) : [ boxA 255 (206, 178, 138) (x + (i2f i * 1.9 + i2f (j `mod` 3) * 0.6) * k) (y + i2f j * st) 1.5 st | i <- [0 .. 4 :: Int] ] | j <- [0 .. ceiling (h / st) - 1 :: Int] ]))
  , clipBox x y w h 10 (
      [ softDot ox oy (1.8 * k) c (0.55 * min 1 (v / 2)) | (v, o, c) <- zip3 (want s) (things r) [clay, cob], v > 0.02, let (ox, oy) = p o ]
      ++ [ dashRing 1.5 clayd cx cy (2 * d2f gapT * k), uncurry sunny (p (thing 1)) (k * 0.8), cat cx cy (k * 0.55), keepPic (show ("things", b)) (Pictures
           [ shelf (x + 0.9 * k) (y + 0.5 * k) (2.6 * k) (0.36 * k) 14, shelf (x + 4.4 * k) (y + h - 0.85 * k) (2 * k) (0.36 * k) 11, plant (x + w - 0.6 * k) (y + 0.7 * k) (0.6 * k), plant (x + 0.6 * k) (y + h - k) (0.6 * k) ])
         , deskTop (bx - 0.05 * k) (by - 0.6 * k) (0.9 * k) (1.2 * k), dashPath 5.5 2.5 ash (map p (first q)) ]
      ++ [ linePA 90 9 cob (map p (trail q)), linePA 170 4 cob (map p (drop (floorI (pos q)) (path q)))
         , botTop rx ry (if arrived then 0 else atan2 (f2d (ny - ry)) (f2d (nx - rx))) (k * 0.62) 1, blob (rx - k * 0.06) ry (k * 0.2) (k * 0.2) must ])
  , if flash q > 0 then Pictures [ manTop (ex - 0.2 * k) (ey - d * k * (1.1 - 0.35 * (1 - d2f (flash q)))) (f2d d * pi / 2) (k * 0.62) (nendo 0), arrowTo ex (ey - d * k * 0.45) ex (ey + d * k * 0.3) clay 7 20
      , bubble (if way s == 0 then "so you want more distance" else "pushed. I give way this time") rx (ry - k * 0.36) ink panelc 15 (if rx < x + w * 0.35 then 0.8 else 0) ] else Blank
  , case drag s of { Just (a, c) -> arrowTo a c mx my clay 7 20; _ -> Blank }
  , if arrived then bubble (if pushes q > 0 then "pushed " ++ show (pushes q) ++ (if pushes q == 1 then " time" else " times") else "arrived with no push") (bx - 0.4 * k) (by - 0.4 * k) (if pushes q > 0 then ink else okc) panelc 16 (-0.4) else Blank
  , say ("room " ++ show (roomNo s)) (x + 16) (y + 28) ink 18 L, say "gray dots = the plan on entering this room" (x + 80) (y + h - 14) dimc 14 L ]
  where
    v' = viewOf b
    k = vk v'
    p (a, c) = (vx v' + d2f a * k, vy v' + d2f c * k)
    q = trip s
    r = room q
    st = k * 0.5
    thing i = at' (things r) i (0, 0)
    (cx, cy) = p (thing 0)
    (bx, by) = p (goal r)
    (rx, ry) = p (place (path q) (pos q))
    (nx, ny) = p (place (path q) (min (i2d nP) (pos q + 1)))
    arrived = pos q >= i2d nP
    (ex, ey) = p (shoveAt q)
    d = if snd (dir q) < 0 then -1 else 1

cat, sunny, plant :: Float -> Float -> Float -> Picture
cat x y s = Pictures [ ell 40 dusk (x + 3) (y + 6) (s * 1.25) s, blob x y (s * 1.15) (s * 0.92) c, limb [(x + s * 0.5, y + s * 0.1), (x + s * 0.3, y + s * 0.42), (x - s * 0.15, y + s * 0.4)] (s * 0.16) c
  , polyA 255 (196, 128, 66) [(x - s * 0.5, y - s * 0.12), (x - s * 0.52, y - s * 0.5), (x - s * 0.28, y - s * 0.34)], polyA 255 (196, 128, 66) [(x - s * 0.14, y - s * 0.34), (x + s * 0.06, y - s * 0.5), (x + s * 0.05, y - s * 0.1)]
  , blob (x - s * 0.22) (y - s * 0.12) (s * 0.62) (s * 0.5) (mixCol c (255, 250, 230) 0.25), say "z z" (x + s * 0.5) (y - s * 0.42) dimc 14 L ]
  where c = (226, 166, 96)
sunny x y s = Pictures [ polyA 200 (255, 246, 190) [(u + 3 + j * s * 0.16, q), (u + s * 0.62 + j * s * 0.16, q), (u + s * 0.62 + (j + 1) * s * 0.16, q + s * 0.48), (u + 3 + (j + 1) * s * 0.16, q + s * 0.48)]     -- 窓からの日だまり
  | i <- [0, 1], j <- [0, 1], let { u = x + (i - 1) * s * 0.66; q = y + (j - 1) * s * 0.52 + 2 } ]
plant x y s = Pictures ([ ell 40 dusk (x + 4) (y + 6) (s * 1.3) (s * 1.2), blob x y (s * 0.8) (s * 0.8) clay ] ++ [ blob (x + s * 0.4 * cos (i2f i * 2.4)) (y + s * 0.4 * sin (i2f i * 2.4)) (s * 0.5) (s * 0.36) (if odd i then moss else (140, 178, 104)) | i <- [0 .. 8 :: Int] ])

shelf :: Float -> Float -> Float -> Float -> Int -> Picture
shelf x y w h n = Pictures ([ roundA 40 dusk 5 (x + 4) (y + 5) w h, roundA 255 wood 5 x y w h ] ++ [ boxA 255 (nendo (i * 5)) (x + 6 + i2f i * (w - 12) / i2f n) (y + 6) ((w - 12) / i2f n - 2) (h - 12) | i <- [0 .. n - 1] ])

sidePic :: Box -> World -> Picture
sidePic (x, y, w, h) s = Pictures (
  [ board x y w h "What the robot thinks: keep away from" ]
  ++ concat [ [ say nm (x + 20) yy c 14 L, say (fmtN v 2) (x + w - 20) yy chalk 15 R, hbarB (x + 20) (yy + 9) (w - 40) 9 (v / 3) c ] | (j, (nm, c, v)) <- ixs (zip3 ["the cat (teacher dislikes it)", "the sunny spot (teacher is fine)"] [chR, chB] (want s)), let yy = y + 66 + i2f j * 44 ]
  ++ [ plotAxes g "number of pushes" "the weights" [0, gx1 g] [0, 1, 2, 3] ] ++ [ drawCurve g c sw [ (i2d i, at' v j 0) | (i, v) <- ixs (hist s) ] | (j, c, sw) <- [(0, chR, 3.5), (1, chB, 3)] ]
  ++ [ plotAxes g2 "" "pushes in each room" [] [0, 2, 4] ]
  ++ [ boxA 255 (if m == 0 then chG else chY) (gx g2 + (i2f i + 0.08 + i2f m * 0.42) * bw) yy (bw * 0.38) (gy g2 + gh g2 - yy) | (m, l) <- ixs (logs s), (i, n) <- ixs l, let yy = gY g2 (min 4 (i2d n)) - 3 ]
  ++ [ say (show i) (gx g2 + (i2f i - 0.5) * bw) (gy g2 + gh g2 + 17) chalkd 14 C | i <- [1 .. 8 :: Int] ]
  ++ [ legend (x + 24) (gy g2 + gh g2 + 40) [(chG, "learn the wish"), (chY, "this time only")], say ("speed " ++ fmtN (rate s) 0) (x + w - 20) (gy g2 + gh g2 + 45) chalk 14 R ]
  ++ [ sayBox "A push toward the sunny spot also teaches \"sun is fine\" (compare with V)." (x + 20) (y + h - 38) (w - 40) chalkd | h > 600 ])
  where
    g = G (x + 48) (y + 186) (w - 74) (h * 0.2) 0 (max 8 (i2d (length (hist s) - 1))) 0 3
    g2 = G (gx g) (gy g + gh g + 74) (gw g) (h * 0.18) 0 8 0 4
    bw = gw g2 / 8

-- ---------- やってみよう ----------
-- 1. 自動デモで、緑（学ぶ）と黄（その場だけ）の棒をくらべよう。何部屋目から、押さなくてよくなる？
-- 2. ← で学ぶ速さを 0 に、→ で 20 に。速すぎると、何が起こる？
-- 3. 自分でドラッグして、日だまりからはなれることを教えよう
-- 4. たまたまぶつかっただけの押しも、「望み」と思ってしまう。どう見分ける？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("押しても、道のはじめと行き先は動かない", and [ same (ends b) (ends p) | (p, b) <- zip ps bent ])
  , ("押した点がいちばん大きく、押した向きに動き、はしへ向かって小さくなる", and [ argMax d == c && at' d c 0 > 0.2 && all (>= -1e-12) d && and [ if j <= c then v >= u - 1e-12 else v <= u + 1e-12 | (j, (u, v)) <- zip [1 ..] (zip d (drop 1 d)) ]
      | (r, p, b) <- zip3 rs ps bent, let { c = fst (closest p (cat' r)); d = [ (v - u) * negate (side r) | ((_, u), (_, v)) <- zip p b ] } ])
  , ("押す力 0 なら、道も望みも変わらない", and [ same b p && and (zipWith (\u v -> near u v 1e-12) (learn [0.4, 0.2] p b (things r) 9 False) [0.4, 0.2]) | (r, p) <- zip rs ps, let b = shove p 15 (0, 0) ])
  , ("重みの変化は、特徴の変化とちょうど反対（ねこの近さがへったぶん、近づきたくなさがふえる）", and [ f0 > f1 && v > 0.8 && near (v - 0.8) (9 * (f0 - f1)) 1e-9 | (r, p, b, w) <- zip4' rs ps bent w8, let { f0 = hd (feats p (things r)); f1 = hd (feats b (things r)); v = hd w } ])
  , ("1 度押すと、まだ押されていない次の部屋でも、ねこからはなれる", and [ snd (closest (plan (from q) (goal q) (learn [0, 0] p b (things r) 9 False) (things q) nP) (cat' q)) > snd (closest pq (cat' q)) + 0.1
      | (r, p, b, (q, pq)) <- zip4' rs ps bent (drop 1 (zip rs ps) ++ take 1 (zip rs ps)) ])
  , ("重みをつけた計画は、まっすぐな道より安い", and [ costOf (plan (from r) (goal r) [2, 0.3] (things r) nP) [2, 0.3] (things r) < costOf p [2, 0.3] (things r) - 0.01 | (r, p) <- zip rs ps ])
  , ("「1 つだけ」なら、日だまりの重みは変わらない。全部なら、ついでに変わる", at' one 1 0 == 0.8 && hd one > 0.8 && abs (at' (at' w8 0 []) 1 0.8 - 0.8) > 0.005)
  , ("学ぶ速さ 0 なら、押しても望みは同じ", learn [0, 0] (nth ps 2) (nth bent 2) (things (makeRoom 3)) 0 False == [0, 0]) ]
  where
    rs = map makeRoom [1 .. 6]
    ps = [ plan (from r) (goal r) [0, 0] (things r) nP | r <- rs ]
    bent = [ shove p (fst (closest p (cat' r))) (0, negate (side r) * pushK) | (r, p) <- zip rs ps ]
    w8 = [ learn [0.8, 0.8] p b (things r) 9 False | (r, p, b) <- zip3 rs ps bent ]
    one = learn [0.8, 0.8] (nth ps 0) (nth bent 0) (things (makeRoom 1)) 9 True
    cat' r = at' (things r) 0 (0, 0)
    nth xs i = at' xs i []
    hd xs = at' xs 0 0
    ends p = [nth' p 0, nth' p nP] where nth' xs i = at' xs i (0, 0)
    same a b = length a == length b && and (zipWith (\(p, q) (r, s) -> near p r 1e-12 && near q s 1e-12) a b)
    zip4' a b c d = [ (p, q, r, s) | ((p, q), (r, s)) <- zip (zip a b) (zip c d) ]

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
-- ---- 木の机（上から）
deskTop :: Float -> Float -> Float -> Float -> Picture
deskTop x y w h = Pictures ([ roundA 40 (90, 66, 40) 12 (x + 4) (y + 6) w h, roundA 255 deskd 12 x y w h, roundA 255 desk 12 x y w (h - 7) ]
  ++ [ linePA 43 1.5 (150, 110, 66) (bez 14 (x + 2, q) (x + w * 0.3, q + 9) (x + w * 0.6, q - 9) (x + w - 2, q + 4)) | i <- [0 .. ceiling (h / 26) - 1 :: Int], let q = y + 14 + i2f i * 26, q < y + h - 12 ])
dashLine :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture     -- 点線（線と間の長さ d、太さ、色）
dashLine d wt c x1 y1 x2 y2 = dashPath d wt c [(x1, y1), (x2, y2)]

dashPath :: Float -> Float -> RGB -> [(Float, Float)] -> Picture   -- 折れ線にそった点線
dashPath d wt c ps0 = Pictures (go 0 True ps0)
  where
    go r on ((x1, y1) : (x2, y2) : ps)
      | l < 1e-3 = go r on ((x2, y2) : ps)
      | l <= left = pic (x2, y2) ++ go (r + l) on ((x2, y2) : ps)
      | otherwise = pic m ++ go 0 (not on) (m : (x2, y2) : ps)
      where
        l = sqrt ((x2 - x1) * (x2 - x1) + (y2 - y1) * (y2 - y1))
        left = max 0.01 (d - r)
        m = (x1 + (x2 - x1) * left / l, y1 + (y2 - y1) * left / l)
        pic q = [ lineP wt c [(x1, y1), q] | on ]
    go _ _ _ = []

dashRing :: Float -> RGB -> Float -> Float -> Float -> Picture     -- 点線の円（太さ、色、中心、直径）
dashRing wt c x y d = dashPath 5.5 wt c (arcPts x y d d 0 (2 * pi))
arrowTo :: Float -> Float -> Float -> Float -> RGB -> Float -> Float -> Picture      -- 矢印（太さ、先の大きさ）
arrowTo x1 y1 x2 y2 c wt s0
  | l < 1 = Blank
  | otherwise = Pictures [ seg 255 (max 1.3 wt) c x1 y1 (x2 - ux * s * 0.8) (y2 - uy * s * 0.8), polyA 255 c [(x2, y2), (x2 - ux * s - uy * s * 0.5, y2 - uy * s + ux * s * 0.5), (x2 - ux * s + uy * s * 0.5, y2 - uy * s - ux * s * 0.5)] ]
  where { l = sqrt ((x2 - x1) * (x2 - x1) + (y2 - y1) * (y2 - y1)); ux = (x2 - x1) / l; uy = (y2 - y1) / l; s = min s0 l }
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
