-- ============================================
-- 07 いじわるされるロボット ─ 広場でチラシをくばるロボット。人の少ないすみで、子どもが何人か集まると、通せんぼ遊びが始まりやすい。
-- 起きやすさ = 近くの子どもの数でふえ、近くの大人の数でへる（この教材で決めた模型）。珍しいものに集まるのは、ふつうのこと。だれかを責める話ではない。
-- ロボットが 4 秒先を予測して、起きそうなら人のいる所へ先に移ると、仕事をつづけながら、止められる回数がへる。
-- 1〜3 やり方　← → 子どもの数　↑↓ 大人の数　M 起きやすさの地図　F 早送り　N 別の日　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at, arc)
import qualified Art as A
import Art.Runtime (rememberBitmap)
import Control.Monad (forM_)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import qualified Data.ByteString.Internal as BI
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32, Word8)
import Foreign.Storable (pokeByteOff)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

hallW, hallH, dt07 :: Double                  -- 広場の広さ（m）、時間のきざみ（秒）
hallW = 16
hallH = 9
dt07 = 0.1

ways :: [String]                              -- そのまま、「通してね」と言う、先に、人のいる所へ
ways = ["Carry on", "Say \"let me pass\"", "Move near people first"]

spots :: [(Double, Double)]                   -- ★ チラシをくばる 6 か所（はじめの 3 つは、静かな側）
spots = [(2.4, 7.2), (5.4, 6.6), (2.8, 4.0), (9.2, 2.6), (12.4, 3.2), (13.2, 6.4)]

peak, half, calmA, edge :: Double
peak = 0.5                                    -- ★ 起きやすさの上限（回／秒）
half = 3                                      -- ★ 半分になる子どもの数
calmA = 1.5                                   -- ★ 大人が効く強さ
edge = 0.06                                   -- ★ 逃げる境目

stopSec :: Int -> Double                      -- ★ 止まる秒数
stopSec way = at' [6, 5, 6] way 6

-- ---- 模型：通せんぼの起きやすさ（1 秒あたり）
rate :: Double -> Double -> Double
rate k a = peak * k * k / (k * k + half * half) * exp (-a / calmA)

near2 :: Double -> Double -> Double -> [(Double, Double)] -> Double        -- (x, y) から r m より近い人の数
near2 x y r = foldl' (\c (px, py) -> if (px - x) * (px - x) + (py - y) * (py - y) < r * r then c + 1 else c) 0

-- ---- 広場（0.1 秒ずつ、場所 += 速さ × きざみ）
data Man = Man { level :: !Bool, moff, ms, mv, mx, my :: !Double, mcol, mdir :: !Int }   -- 大人。level = 上の通路（ちがえば右の通路）
data Bot = Bot { bx, by, bth, work, held :: !Double, goal, lastS :: !Int, run :: !Bool }
data Pack = Pack { px, py, pvx, pvy, ptx, pty, tired :: !Double }                       -- 子どもたちの集まり
data Hall = Hall { way, kidN, tickN, stops, jobs, calms :: !Int, time0 :: !Double, bot :: !Bot, pack :: !Pack, men :: ![Man], hr :: !Rng }

hallOf :: Int -> Int -> Int -> Int -> Hall
hallOf seed w k a = Hall w k 0 0 0 0 0 (Bot 8 5 0 0 0 0 (-1) False) (Pack 5 4 0 0 5 4 0) ms0 g
  where
    (ms0, g) = runRand (mapM one [0 .. a - 1]) (rngOf (7000 + seed))
    one i = do { o <- rndRange (-0.8) 0.8; s <- rndRange 0 20; v <- rndRange 0.8 1.3; u <- rnd; c <- rndInt 5; pure (walk 0 (Man (i `mod` 5 < 3) o s (v * (if u < 0.5 then -1 else 1)) 0 0 c 1)) }

walk :: Double -> Man -> Man                  -- 大人は、上の通路と右の通路を行き来する
walk dt m = if level m then n { mx = 0.5 + p, my = 2.2 + moff m } else n { mx = 13 + moff m, my = 0.5 + p }
  where
    s = ms m + mv m * dt
    l = if level m then 15 else 8
    u = jsRem (jsRem s (2 * l) + 2 * l) (2 * l)
    p = if u < l then u else 2 * l - u
    n = m { ms = s, mdir = (if u < l then 1 else -1) * (if mv m > 0 then 1 else -1) }

kidsAt :: Hall -> [(Double, Double, Double)]  -- 子どもたちの場所と、歩みの位相
kidsAt q = [ (px g + 0.75 * cos (ph + 0.5 * time0 q), py g + 0.75 * sin (ph + 0.5 * time0 q), ph) | i <- [0 .. kidN q - 1], let ph = i2d i / i2d (max 1 (kidN q)) * 6.283 ]
  where g = pack q

menAt :: Hall -> [(Double, Double)]
menAt q = [ (mx m, my m) | m <- men q ]

risk :: Hall -> Double -> Double -> Double -> Double      -- s 秒先に、(x, y) で起きやすさ
risk q x y s = rate (if hyp (px g + pvx g * s - x) (py g + pvy g * s - y) < 2.6 then i2d (kidN q) else 0) (near2 x y 4 (menAt q))
  where g = pack q

tick :: Hall -> Hall
tick q0 = let (!q, g) = runRand (tickR q0) (hr q0) in q { hr = g }

tickR :: Hall -> Rand Hall
tickR q0 = do
  let r = bot q0
      g = pack q0
      d = hyp (bx r - px g) (by r - py g)
      rest = if tired g > 0 then tired g - dt07 else tired g
      somewhere = do { a <- rndRange 1.5 11; b <- rndRange 2.5 8; pure (a, b) }
  (tx, ty) <- if d < 5 && rest <= 0 && kidN q0 > 0 then pure (bx r, by r) else do
    new <- if hyp (ptx g - px g) (pty g - py g) < 0.4 then pure True else fmap (< 0.004) rnd
    if new then somewhere else pure (ptx g, pty g)
  let gd = hyp (tx - px g) (ty - py g)
      gv = if gd > 0.9 then 0.95 else 0
      vx = if gd > 0 then (tx - px g) / gd * gv else 0
      vy = if gd > 0 then (ty - py g) / gd * gv else 0
      q1 = q0 { tickN = tickN q0 + 1, time0 = time0 q0 + dt07, men = map (walk dt07) (men q0), pack = Pack (px g + vx * dt07) (py g + vy * dt07) vx vy tx ty rest }
      now = rate (near2 (bx r) (by r) 2 [ (a, b) | (a, b, _) <- kidsAt q1 ]) (near2 (bx r) (by r) 4 (menAt q1))
  q2 <- if held r > 0
    then let h = held r - dt07 in if h <= 0 then do { (a, b) <- somewhere; pure q1 { bot = r { held = h }, pack = (pack q1) { tired = 14, ptx = a, pty = b } } } else pure q1 { bot = r { held = h } }
    else do { u <- rnd; pure (if u < now * dt07 then q1 { stops = stops q1 + 1, bot = r { held = stopSec (way q1) } } else q1) }
  pure (if held (bot q2) <= 0 then act q2 else q2)

act :: Hall -> Hall                           -- ロボットの仕事：先に移るか決めて、行き先へ進み、3 秒くばる
act q
  | l > 0.12 = let v = min l (0.95 * dt07) in q { bot = r { bx = bx r + dx / l * v, by = by r + dy / l * v, bth = bth r + clampv (angDiff (atan2 dy dx) (bth r)) (-0.3) 0.3 } }
  | work r + dt07 > 3 = q { jobs = jobs q + 1, calms = calms q + (if goal r < 3 then 1 else 0), bot = r { lastS = goal r, goal = (goal r + 1) `mod` 6, work = 0, run = False } }
  | otherwise = q { bot = r { work = work r + dt07 } }
  where
    r = if way q == 2 && tickN q `mod` 5 == 0 then think q (bot q) else bot q
    (sx, sy) = spotOf (goal r)
    (dx, dy) = (sx - bx r, sy - by r)
    l = hyp dx dy

spotOf :: Int -> (Double, Double)
spotOf i = at' spots i (8, 5)

think :: Hall -> Bot -> Bot                   -- 4 秒先を予測して、起きそうなら、いちばんよい所へ
think q r = if bad > edge && b /= goal r then r { goal = b, work = 0, run = True } else r
  where
    (sx, sy) = spotOf (goal r)
    (dx, dy) = (sx - bx r, sy - by r)
    l0 = hyp dx dy
    l = if l0 == 0 then 1 else l0
    f = min l 3.6 / l
    bad = max (risk q (bx r) (by r) 1) (risk q (bx r + dx * f) (by r + dy * f) 4)
    b = argMax [ if i == lastS r then -9 else -30 * risk q x y 4 + 0.3 * near2 x y 4 (menAt q) - 0.12 * hyp (x - bx r) (y - by r) + (if i == goal r then 0.4 else 0) | (i, (x, y)) <- ixs spots ]

whole :: Int -> Int -> Int -> Int -> Int -> Hall          -- sec 秒を、いっきに
whole seed w k a sec = go (sec * 10) (hallOf seed w k a)
  where go n !q = if n <= (0 :: Int) then q else go (n - 1) (tick q)

data Scan = Scan { sn, sStop, sJob, sCalm :: !Int }       -- 5 分間を何日もためした合計
data World = World { way0, kids0, adult0, seed0, frame :: !Int, sim :: !Hall, acc, clock :: !Double, fast, heat, auto :: !Bool, scan :: ![Scan] }

start07 :: World
start07 = clear (World 0 4 10 1 0 (hallOf 1 0 0 0) 0 0 False True True [])

clear, again :: World -> World
clear w = again w { acc = 0, scan = map (const (Scan 0 0 0 0)) ways }
again w = w { sim = hallOf (seed0 w) (way0 w) (kids0 w) (adult0 w) }

main :: IO ()
main = runSketch (sketch "124-07 The robot that gets teased" start07)
  { skBack = col sky
  , skStart = \_ -> printSelfTest selfTest >> pure start07
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "robot-teasing" env (scene env w) >> pure w
      k -> pure (maybe (onKey k w) (\p -> maybe w (\i -> again w { auto = False, way0 = i }) (chipHit ways 44 97 p)) (clickOf env ev)) }

step :: Double -> World -> World
step dt w0 = go w1 { acc = acc w1 + dt * (if fast w1 then 8 else 2), frame = frame w1 + 1, scan = if odd (frame w1) then more else scan w1 }
  where
    c = at' [0, 2, 1] (floorI ((clock w0 + dt) / 22) `mod` 3) 0
    w1 = (if auto w0 && c /= way0 w0 then again w0 { way0 = c } else w0) { clock = clock w0 + dt }
    go w = if acc w < dt07 then w else let !s = tick (sim w) in go w { acc = acc w - dt07, sim = s }
    more = let { ss = scan w1; i = argMax (map (negate . i2d . sn) ss); one s = let { !q = whole (300 + sn s) i (kids0 w1) (adult0 w1) 300 } in Scan (sn s + 1) (sStop s + stops q) (sJob s + jobs q) (sCalm s + calms q) }
           in if sn (at' ss i (Scan 30 0 0 0)) < 30 then forceS (modifyAt i one ss) else ss
    forceS xs = foldl' (\u v -> v `seq` u) () xs `seq` xs

onKey :: Btn -> World -> World
onKey k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start07
  ArrR -> clear m { kids0 = min 6 (kids0 w + 1) }
  ArrL -> clear m { kids0 = max 0 (kids0 w - 1) }
  ArrU -> clear m { adult0 = min 24 (adult0 w + 2) }
  ArrD -> clear m { adult0 = max 0 (adult0 w - 2) }
  Ch 'm' -> m { heat = not (heat w) }
  Ch 'f' -> m { fast = not (fast w) }
  Ch 'n' -> again m { seed0 = seed0 w + 1 }
  _ | digitOf k >= 1 && digitOf k <= 3 -> again m { way0 = digitOf k - 1 }
    | otherwise -> w
  where m = w { auto = False }

-- ---- 画面
scene :: Env -> World -> Picture
scene env w = view env
  [ townBg env, hudTitle env "The robot that gets teased" "1-3 what the robot does   LEFT RIGHT children   UP DOWN adults   M risk map   F fast   N another day   A auto   R restart   S save"
  , square env (30, 84, lw, h) w, side (48 + lw, 84, wd - lw - 18, h) w, autoBadge env (auto w), drawSelfTest env ]
  where { wd = envW env - 60; lw = wd * 0.64; h = envH env - 124 }

square :: Env -> Box -> World -> Picture
square env (x, y, w, h) st = Pictures (
  [ sheet x y w h "", drawChips ways (way0 st) (x + 14) (y + 13)
  , keepPic (show ("floor", b)) (clipBox b0 b1 b2 b3 10 ([ boxA 255 (238, 222, 190) b0 b1 b2 b3 ] ++ [ boxA 255 (232, 214, 178) (mX v (i2d i)) (mY v (i2d j)) k k | i <- [0 .. 15 :: Int], j <- [0 .. 8 :: Int], odd (i + j) ] ++ [ boxA 255 (246, 236, 212) b0 (mY v 1.3) b2 (1.9 * k), boxA 255 (246, 236, 212) (mX v 12.1) b1 (1.9 * k) b3 ]))
  , if heat st then heatMap b 32 18 (\i j -> let { x7 = (i2d i + 0.5) / 2; y7 = (i2d j + 0.5) / 2; kn = if hyp (px g - x7) (py g - y7) < 2.6 then i2d (kidN q) else 0; r = if kn > 0 then rate kn (near2 x7 y7 4 (menAt q)) else 0; (cr, cg, cb) = ren } in (f2d cr, f2d cg, f2d cb, min 150 (r * 420))) else Blank
  , keepPic (show ("trees", b)) (clipBox b0 b1 b2 b3 10 ([ treeAt (mX v (1 + i2d i * 2.6)) (mY v (if odd i then 9.2 else 9.5)) (k * 1.7) bin | i <- [0 .. 3 :: Int] ] ++ [ roundA 255 (mixCol ren ink 0.1) 6 (mX v 14.6) (mY v 0.3) (1.2 * k) (2.4 * k), roundA 255 panelc 4 (mX v 14.75) (mY v 0.5) (0.6 * k) (2 * k) ])) ]
  ++ [ ringAt 255 (if i == goal r then 3 else 1.5) (if i == goal r then karad else (190, 168, 130)) (mX v sx) (mY v sy) (0.8 * k) | (i, (sx, sy)) <- ixs spots ]
  ++ (if way0 st == 2 then let { ex = gsx + d2f (pvx g * 4) * k; ey = gsy + d2f (pvy g * 4) * k; (sx, sy) = spotOf (goal r) } in [ dashSeg 255 2 ren gsx gsy ex ey, ringAt 130 1.5 ren ex ey (2 * k), dashSeg 255 2.5 bin rsx rsy (mX v sx) (mY v sy) ] else [])
  ++ [ personTop (mX v (mx m)) (mY v (my m)) (if level m then (if mdir m > 0 then 0 else pi) else if mdir m > 0 then 1.57 else -1.57) k (at' [sora, bin, sumi, mixCol bin sora 0.5, mixCol ink sora 0.4] (mcol m) sora) (Just (time0 q * 7 + moff m * 9)) | m <- men q ]
  ++ [ personTop (mX v cx) (mY v cy) (if hyp (bx r - cx) (by r - cy) < 4 then atan2 (by r - cy) (bx r - cx) else atan2 (pvy g) (pvx g)) (k * 0.72) (at' [ren, kara, (214, 120, 80), (230, 150, 110), ren, kara] (i `mod` 6) ren) (Just (time0 q * 10 + ph)) | (i, (cx, cy, ph)) <- ixs (kidsAt q) ]
  ++ [ robotTop rsx rsy (bth r) (k * 1.1)
     , if held r > 0 then tag (if way0 st == 1 then "\"let me pass\"" else "blocked, waiting") rend else if run r then tag "going near people" bind else if work r > 0 then tag "a leaflet for you" dimc else Blank
     , say "info desk" (mX v 14.95) (mY v 3.05) ink 14 C, say "quiet corner" (mX v 1.5) (mY v 5.6) dimc 14 C, say "busy passage" (mX v 7.2) (mY v 1.05) dimc 14 C
     , sayFit (show (secs `div` 60) ++ " min " ++ show (secs `mod` 60) ++ " s    blocked " ++ show (stops q) ++ " times    served " ++ show (jobs q) ++ " spots (quiet side " ++ show (calms q) ++ ")") (x + 18) (y + h - 16) ink 15 L (w - 36) ])
  where
    v = fitView (x + 10, y + 52, w - 20, h - 92) hallW hallH
    k = d2f (oK v)
    b@(b0, b1, b2, b3) = (mX v 0, mY v 0, mL v hallW, mL v hallH)
    q = sim st
    r = bot q
    g = pack q
    (rsx, rsy) = (mX v (bx r), mY v (by r))
    (gsx, gsy) = (mX v (px g), mY v (py g))
    tag s = sayTag env s rsx (rsy - 0.45 * k)
    secs = floorI (time0 q)

side :: Box -> World -> Picture
side (x, y, w, h) st = Pictures (
  [ sheet x y w h "How easily blocking starts (model)", plotAxes g "children nearby" "per second" [0 .. 6] [0, 0.2, 0.4] ]
  ++ [ drawCurve g c 3.5 [ (k, rate k a) | i <- [0 .. 60 :: Int], let k = i2d i / 10 ] | (a, c) <- [(0, ren), (1, kara), (3, bin)] ]
  ++ [ legend (gx g + 12) (gy g + 14) [(ren, "no adult nearby"), (kara, "1 adult"), (bin, "3 adults")], dotA 255 ink (gX g kn) (gY g (rate kn an)) 11
     , say ("Now: children " ++ fmtN kn 0 ++ ", adults " ++ fmtN an 0) (x + 18) y1 ink 14 L, sayFit ("5 minutes, " ++ show (maybe 0 sn (listToMaybe (scan st))) ++ " synthetic days each (same seeds)") (x + 18) (y1 + 34) ink 14 L (w - 36) ]
  ++ concat [ [ if i == way0 st then roundA 255 palk 8 (x + 10) (yy - 2) (w - 20) 72 else Blank, say n (x + 18) (yy + 14) ink 14 L, hbar (x + 112) (yy + 24) (w - 176) 12 (a / top) ren, hbar (x + 112) (yy + 41) (w - 176) 12 (b / 45) bin
              , say "blocked" (x + 24) (yy + 35) dimc 14 L, say "served" (x + 24) (yy + 52) dimc 14 L, say (fmtN a 1) (x + w - 20) (yy + 35) ink 14 R, say (fmtN b 0) (x + w - 20) (yy + 52) ink 14 R, say ("quiet side " ++ fmtN c 1) (x + 112) (yy + 67) dimc 14 L ]
            | (i, (n, (a, b, c))) <- ixs (zip ways ms), let yy = y1 + 52 + i2f i * 76 ]
  ++ [ sayBox "Moving early avoids most blocking, but the quiet side gets less work. Words alone change little." (x + 18) (y1 + 298) (w - 32) dimc | y1 + 300 < y + h ])
  where
    g = G (x + 50) (y + 60) (w - 70) (h * 0.27) 0 6 0 0.45
    q = sim st
    r = bot q
    kn = near2 (bx r) (by r) 2 [ (a, b) | (a, b, _) <- kidsAt q ]
    an = near2 (bx r) (by r) 4 (menAt q)
    y1 = gy g + gh g + 56
    ms = [ (i2d (sStop s) / n, i2d (sJob s) / n, i2d (sCalm s) / n) | s <- scan st, let n = i2d (max 1 (sn s)) ]
    top = maxOf (1 : [ a | (a, _, _) <- ms ])

-- ---------- やってみよう ----------
-- 1. 1 のやり方で、止められるのは広場のどこ？
-- 2. ↓ で大人を 0 人にすると、3 のやり方はまだ役に立つ？
-- 3. 静かな側（quiet side）にもチラシを届けたい。時間帯や、いっしょに歩く人で、何が変えられる？
-- 4. ★ edge を 0.2 にすると、ロボットの「逃げ足」はどう変わる？
-- 5. 通せんぼを「いっしょに遊ぶ時間」にするなら、どんなふるまいを足す？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("子どもが多いほど、起きやすい", and [ rate (k + 1) a > rate k a | a <- [0 .. 5], k <- [0 .. 5] ] && rate 0 0 == 0)
  , ("大人が近くにいるほど、起きにくい", and [ rate k (a + 1) < rate k a | a <- [0 .. 5], k <- [1 .. 5] ])
  , ("先に移ると、止められる回数の合計が半分より少ない", i2d (total stops 2) < i2d (total stops 0) * 0.5 && total stops 0 > 12)
  , ("それでも、ロボットは仕事をつづける（くばる数は 9 割より多い）", i2d (total jobs 2) > i2d (total jobs 0) * 0.9)
  , ("引きかえ：静かな側の仕事は、へる", total calms 2 < total calms 0)
  , ("ロボットも子どもたちも、広場の中", and [ inHall (bx (bot q)) (by (bot q)) && inHall (px (pack q)) (py (pack q)) | qs <- runs, q <- qs ])
  , ("子どもがいない日は、1 度も止められない", stops (whole 3 0 0 10 120) == 0)
  , ("同じ種なら、同じ日", let f s = let q = whole s 2 4 10 60 in hash6 [bx (bot q), by (bot q), px (pack q), i2d (jobs q)] in f 4 == f 4 && f 4 /= f 5) ]
  where
    runs = [ [ whole s w 4 10 240 | s <- [1 .. 12] ] | w <- [0 .. 2] ]
    total f w = sum (map f (at' runs w []))
    inHall x y = x >= 0 && x <= hallW && y >= 0 && y <= hallH

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（絵本の町：クリーム色の空、れんが、びんの緑、からし色 = ロボット）
type RGB = (Float, Float, Float)

sky, panelc, ink, dimc, linec, ren, rend, palr, bin, bind, palg, kara, karad, palk, sora, pals, sumi, okc, badc :: RGB
sky = (250, 241, 220)                         -- 空
panelc = (255, 251, 241)                      -- 紙
ink = (60, 46, 42)                            -- 文字
dimc = (108, 92, 82)                          -- 小さい文字
linec = (228, 214, 188)
ren = (192, 88, 60)                           -- れんが
rend = (152, 56, 34)
palr = (246, 216, 200)
bin = (40, 96, 78)                            -- びんの緑
bind = (22, 72, 56)
palg = (208, 224, 208)
kara = (224, 168, 54)                         -- からし（ロボット）
karad = (138, 90, 8)
palk = (251, 232, 184)
sora = (104, 150, 176)                        -- 空の青
pals = (212, 228, 234)
sumi = (146, 98, 130)                         -- すみれ
okc = (30, 100, 70)
badc = (176, 44, 36)

five :: Int -> RGB                            -- 見分ける 5 色
five i = at' [ren, bin, sora, sumi, kara] (i `mod` 5) kara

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
box x y w h = Pictures [roundA 255 (250, 243, 228) 4 x y w h, Color (col linec) (poly (roundPts 4 x y w h))]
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

-- 絵本の町のうしろ絵：空、屋根の列、丘
townBg :: Env -> Picture
townBg env = keepPic (show ("town", w, h)) (Pictures (
  [ boxA 255 (mixCol (252, 246, 230) (244, 226, 190) ((i2d k + 0.5) / 60)) 0 (i2f k * h / 60) w (h / 60 + 0.6) | k <- [0 .. 59 :: Int] ]
  ++ [ dotA 60 kara (w - 70) 34 60 ]
  ++ concat [ [ boxA 24 c x (60 - q) d q, polyA 24 c [(x - 3, 60 - q), (x + d + 3, 60 - q), (x + d / 2, 48 - q)] ]
            | i <- [0 .. 25 :: Int], let { x = w * 0.42 + i2f i * w * 0.026; q = 14 + i2f ((i * 7) `mod` 5) * 5; d = w * 0.024; c = at' [ren, bin, kara, sora] ((i * 3) `mod` 4) ren } ]
  ++ [ under' 30 bin h [ (x, h - 34 - 16 * sin (x / 170) - 8 * sin (x / 61)) | i <- [0 .. ceiling (w / 20) :: Int], let x = 20 * i2f i ] ]))
  where { w = envW env; h = envH env }

-- 左上の見出し（小さな家の印）と、操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ boxA 255 kara 31 31 20 15, polyA 255 ren [(27, 32), (55, 32), (41, 18)], boxA 255 bin 37 37 8 9, say t 64 41 ink 21 L, sayFit s 30 68 dimc 14 L (envW env - 60) ]

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 206) (envH env - 14) (if on then rend else dimc) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> Picture     -- 切り紙のような 1 枚の紙（最後は見出し）
sheet x y w h ttl = Pictures [ roundA 30 ink 12 (x + 4) (y + 5) w h, roundA 255 panelc 12 x y w h, if null ttl then Blank else sayFit ttl (x + 16) (y + 25) ink 15 L (w - 28) ]

under' :: Float -> RGB -> Float -> [(Float, Float)] -> Picture     -- 折れ線（左から右）より下、y = yb までを塗る
under' a c yb ps = Color (colA a c) (Pictures (zipWith (\(x1, y1) (x2, y2) -> Polygon [(x1, y1), (x2 + e, y2), (x2 + e, yb), (x1, yb)]) ps (drop 1 ps)))
  where e = if a >= 255 then 0.6 else 0                              -- 不透明な色なら、少し重ねて、つぎ目を見えなくする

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

rndVec, randnVec :: Int -> Rand (U.Vector Double)  -- rnd、randn を n 回くり返したのと同じ（位置が決まった数だけ進むので、まとめて作れる）
rndVec n = Rand (\(Rng s) -> let !v = U.generate n (\i -> rndOut (s + (fromIntegral i + 1) * 0x6d2b79f5)) in (v, Rng (s + fromIntegral n * 0x6d2b79f5)))
randnVec n = Rand (\(Rng s) ->
  let one i = let k = 2 * fromIntegral i
              in sqrt (-2 * log (1 - rndOut (s + (k + 1) * 0x6d2b79f5))) * cos (2 * pi * rndOut (s + (k + 2) * 0x6d2b79f5))
      !v = U.generate n one
  in (v, Rng (s + 2 * fromIntegral n * 0x6d2b79f5)))

replicateR :: Int -> Rand a -> Rand [a]       -- n 回くり返して結果を順に集める
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

count :: Int -> Rand Bool -> Rand Int         -- n 回ためして、True になった回数
count n m = go n 0
  where go k !c = if k <= 0 then pure c else do { b <- m; go (k - 1) (if b then c + 1 else c) }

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
-- ---- えらぶ札（クリックでも選べる。番号つき）
chipBoxes :: [String] -> Float -> Float -> [Box]
chipBoxes items x y = [ (l, y, w, 28) | (l, w) <- zip (scanl (\a w -> a + w + 8) x ws) ws ]
  where ws = [ textW (show i ++ " " ++ s) 14 + 24 | (i, s) <- zip [1 :: Int ..] items ]

drawChips :: [String] -> Int -> Float -> Float -> Picture     -- sel = 選んでいる番号（0 から）
drawChips items sel x y = Pictures [ Pictures [ roundA 255 linec 14 (l - 0.5) (t - 0.5) (w + 1) (h + 1), roundA 255 (if i == sel then ink else panelc) 14 l t w h, say (show (i + 1) ++ " " ++ s) (l + 12) (t + 19) (if i == sel then panelc else ink) 14 L ] | (i, (s, (l, t, w, h))) <- ixs (zip items (chipBoxes items x y)) ]

chipHit :: [String] -> Float -> Float -> (Float, Float) -> Maybe Int     -- クリックした札
chipHit items x y p = listToMaybe [ i | (i, b) <- ixs (chipBoxes items x y), inBox p b ]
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
  [ box (gx g) (gy g) (gw g) (gh g) ]
  ++ [ say (tick v) (gX g v) (gy g + gh g + 18) dimc 14 C | v <- xt ]
  ++ [ say (tick v) (gx g - 5) (gY g v + 5) dimc 14 R | v <- yt ]
  ++ [ say xl (gx g + gw g) (gy g + gh g + 37) ink 14 R, sayFit yl (gx g) (gy g - 9) ink 14 L (gw g + 24) ])
  where tick v = fromMaybe (fmtN v 2) (listToMaybe [ fmtN v d | d <- [0, 1, 2], abs (v * 10 ^ d - i2d (jsRound (v * 10 ^ d))) < 1e-6 ])

drawCurve :: G -> RGB -> Float -> [(Double, Double)] -> Picture
drawCurve = drawCurveA 255

drawCurveA :: Float -> G -> RGB -> Float -> [(Double, Double)] -> Picture
drawCurveA a g c sw ps = linePA a sw c [ (gX g x, gY g y) | (x, y) <- ps, isFin y ]
-- ---- 部屋を上から見る：(oX, oY) = 部屋の原点が画面のどこか、oK = 1 m が何ピクセルか
data View = View { oX, oY, oK :: !Double }

mX, mY :: View -> Double -> Float             -- 部屋（m）→ 画面
mX v x = d2f (oX v + x * oK v)
mY v y = d2f (oY v + y * oK v)

unX, unY :: View -> Float -> Double           -- 画面 → 部屋（m）
unX v sx = (f2d sx - oX v) / oK v
unY v sy = (f2d sy - oY v) / oK v

mL :: View -> Double -> Float                 -- 長さ（m）→ ピクセル
mL v r = d2f (r * oK v)

fitView :: Box -> Double -> Double -> View    -- 広さ wm × hm メートルを、窓にちょうど入れる
fitView (x, y, w, h) wm hm = View (f2d x + (f2d w - wm * k) / 2) (f2d y + (f2d h - hm * k) / 2) k
  where k = min (f2d w / wm) (f2d h / hm)

clipB :: Box -> Float -> [Picture] -> Picture -- 絵を、窓の中だけに
clipB (x, y, w, h) r = clipBox x y w h r

angDiff :: Double -> Double -> Double         -- 向きの差（−π〜π）
angDiff a b = if d > pi then d - 2 * pi else if d <= -pi then d + 2 * pi else d
  where d = jsRem (a - b) (2 * pi)

hyp :: Double -> Double -> Double             -- 直角三角形の、斜めの長さ
hyp x y = sqrt (x * x + y * y)

-- 割った余り。符号は割られる数にそろう（p5.js の % と同じ。C の fmod を使う）
foreign import ccall unsafe "math.h fmod" cFmod :: Double -> Double -> Double

jsRem :: Double -> Double -> Double
jsRem = cFmod
-- ---- 地図の色ぬり：窓を nx × ny のますに分けて計算し、なめらかに引きのばす。色は (赤, 緑, 青, こさ 0〜255)
heatMap :: Box -> Int -> Int -> (Int -> Int -> (Double, Double, Double, Double)) -> Picture
heatMap (x, y, w, h) nx ny colAt = bs `seq` Translate (x + w / 2) (y + h / 2) (Scale (w / i2f px) (negate h / i2f py) (Bitmap (rememberBitmap (bitmapDataOfByteString px py (BitmapFormat TopToBottom PxRGBA) bs False) bs)))
  where
    shrink = max 3 (sqrt (w * h / 48000))     -- 1 画素の大きさ（ぜんぶで 5 万画素まで）
    px = max nx (floor (w / shrink)) :: Int
    py = max ny (floor (h / shrink)) :: Int
    cells = U.fromListN (nx * ny * 4) (concat [ [f r * a, f g * a, f b * a, a] | j <- [0 .. ny - 1], i <- [0 .. nx - 1], let { (r, g, b, a0) = colAt i j; a = f a0; f = d2f } ]) :: U.Vector Float
    axis n m = U.generate m (\p -> let { u = max 0 (min (i2f n - 1) ((i2f p + 0.5) * i2f n / i2f m - 0.5)); k = min (max 0 (n - 2)) (floor u) } in (k, u - i2f k)) :: U.Vector (Int, Float)
    (ax, ay) = (axis nx px, axis ny py)
    bs = BI.unsafeCreate (px * py * 4) (\ptr -> forM_ [0 .. py - 1] (\q -> do
      let { (j, v) = ay U.! q; j2 = min (ny - 1) (j + 1) }
      forM_ [0 .. px - 1] (\p -> do
        let { (i, u) = ax U.! p; i2 = min (nx - 1) (i + 1)
            ; g c = (1 - v) * ((1 - u) * U.unsafeIndex cells ((j * nx + i) * 4 + c) + u * U.unsafeIndex cells ((j * nx + i2) * 4 + c)) + v * ((1 - u) * U.unsafeIndex cells ((j2 * nx + i) * 4 + c) + u * U.unsafeIndex cells ((j2 * nx + i2) * 4 + c))
            ; !a = g 3; o = (q * px + p) * 4
            ; put c z = pokeByteOff ptr (o + c) (fromIntegral (max 0 (min 255 (truncate (z + 0.5) :: Int))) :: Word8) }
        if a <= 0.4 then put 0 0 >> put 1 0 >> put 2 0 >> put 3 0 else put 0 (g 0 / a) >> put 1 (g 1 / a) >> put 2 (g 2 / a) >> put 3 a)))
-- 上から見た人とロボット
personTop :: Float -> Float -> Double -> Float -> RGB -> Maybe Double -> Picture
personTop x y th k c gait = Pictures [ dotA 26 ink (x + 0.05 * k) (y + 0.07 * k) (0.5 * k), turnAt x y th (
  concat [ [ell 255 ink q (-0.09 * k) (0.22 * k) (0.1 * k), ell 255 ink (-q) (0.09 * k) (0.22 * k) (0.1 * k)] | Just g <- [gait], let q = d2f (sin g) * 0.13 * k ]
  ++ [ ell 255 c 0 0 (0.3 * k) (0.52 * k), dotA 255 (84, 60, 50) 0 0 (0.25 * k), polyA 255 (240, 210, 180) (arcPts (0.02 * k) 0 (0.24 * k) (0.22 * k) (-1.1) 1.1) ]) ]

robotTop :: Float -> Float -> Double -> Float -> Picture
robotTop x y th k = Pictures [ dotA 26 ink (x + 0.05 * k) (y + 0.07 * k) (0.62 * k), turnAt x y th
  [ roundA 255 ink (0.06 * k) (-0.2 * k) (-0.31 * k) (0.4 * k) (0.62 * k), roundA 255 kara (0.16 * k) (-0.26 * k) (-0.25 * k) (0.52 * k) (0.5 * k), roundA 255 panelc (0.06 * k) (0.04 * k) (-0.17 * k) (0.17 * k) (0.34 * k)
  , ell 255 ink (0.14 * k) (-0.08 * k) (0.05 * k) (0.07 * k), ell 255 ink (0.14 * k) (0.08 * k) (0.05 * k) (0.07 * k), ell 255 bin (-0.1 * k) 0 (0.14 * k) (0.08 * k) ] ]

sayTag :: Env -> String -> Float -> Float -> RGB -> Picture    -- ふきだし。(x, y) = 下のまん中。画面からはみ出さないように寄せる
sayTag env s x0 y c = Pictures [ roundA 26 ink 12 (x - w / 2 + 2) (y - 28) w 24, roundA 255 paper 12 (x - w / 2) (y - 31) w 25, polyA 255 paper [(x - 6, y - 8), (x + 6, y - 8), (x, y)], say s x (y - 13) c 14 C ]
  where { w = textW s 14 + 20; x = max (w / 2 + 4) (min (envW env - w / 2 - 4) x0); paper = (255, 255, 252) }

-- ---- 町の絵：家と木と丘
houseFront :: Float -> Float -> Float -> Float -> RGB -> RGB -> Double -> Picture   -- (x, y) = 左下のかど、壁と屋根の色、窓の明かり 0〜1
houseFront x y w h wall roofC lit = Pictures
  [ boxA 24 ink (x + 4) (y - h * 0.62 + 4) w (h * 0.62), boxA 255 (mixCol roofC ink 0.25) (x + w * 0.7) (y - h * 0.98) (w * 0.12) (h * 0.3), boxA 255 wall x (y - h * 0.64) w (h * 0.64)
  , polyA 255 roofC [(x - w * 0.08, y - h * 0.62), (x + w * 1.08, y - h * 0.62), (x + w / 2, y - h)]
  , roundA 255 door (w * 0.1) (x + w * 0.39) (y - h * 0.3) (w * 0.22) (h * 0.28), boxA 255 door (x + w * 0.39) (y - h * 0.15) (w * 0.22) (h * 0.15)
  , roundA 255 win 2 (x + w * 0.1) (y - h * 0.5) (w * 0.2) (h * 0.17), roundA 255 win 2 (x + w * 0.7) (y - h * 0.5) (w * 0.2) (h * 0.17) ]
  where { door = mixCol roofC ink 0.35; win = mixCol (92, 104, 118) (255, 222, 120) lit }

treeAt :: Float -> Float -> Float -> RGB -> Picture
treeAt x y s c = Pictures [ ell 24 ink x y (s * 0.6) (s * 0.1), boxA 255 (122, 84, 58) (x - s * 0.05) (y - s * 0.4) (s * 0.1) (s * 0.4), ell 255 c x (y - s * 0.66) (s * 0.56) (s * 0.7), ell 26 (255, 255, 255) (x - s * 0.08) (y - s * 0.74) (s * 0.26) (s * 0.36) ]

hillBand :: Float -> Float -> Float -> Float -> Float -> RGB -> Float -> Picture    -- 丘：左、幅、高さの線、起伏、下のはし、色、ずれ
hillBand x w y amp base c ph = under' 255 c base [ (x + w * i / 40, y - amp * sin (i / 7 + ph) - amp * 0.4 * sin (i / 3.1 + 2 * ph)) | k <- [0 .. 40 :: Int], let i = i2f k ]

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
