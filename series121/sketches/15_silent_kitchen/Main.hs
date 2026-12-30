-- ============================================
-- 15 無言の台所 ─ 人とロボットが、ひとことも話さずに、同じお膳を作る。読む（人の向かう先を推定する）・伝える（明かりで自分の行き先を見せる）・確かめる（手を出す前に、止まって目を合わせる）。
-- 3 つの強さを変えて、「ぶつかりそうになった回数」「手待ちの時間」「できあがるまでの時間」をくらべる。このシリーズのまとめ。
-- 読みすぎると、ゆずってばかりで手待ちがふえる。確かめすぎると、止まってばかりになる。人の好みや気づきやすさは、この教材で決めた模型。
-- 1〜3 つまみを選ぶ　← → 動かす（ドラッグでも）　N 別の日（人の好みが変わる）　F 早送り　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at, rose, arc, violet)
import qualified Art as A
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (find, foldl', zipWith4)
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

places :: [(Double, Double, String)]          -- 流し、まな板、かまど、棚、お膳
places = [(1.3, 1.25, "sink"), (3.4, 1.25, "board"), (5.5, 1.25, "stove"), (7.6, 1.5, "shelf"), (4.4, 4.5, "tray")]

placeXY :: Int -> (Double, Double)
placeXY s = let (a, b, _) = at' places s (0, 0, "") in (a, b)

data Job = Job { jName :: String, jPlace :: !Int, jSec :: !Double, jNeed :: [Int] }

jobs :: [Job]                                 -- ★ 手順：名前、場所、秒、先にすること
jobs =
  [ Job "wash veg" 0 2.5 [], Job "cut veg" 1 3 [0], Job "heat stock" 2 2.5 [], Job "simmer veg" 2 3 [1, 2], Job "take bowls" 3 1.5 [], Job "cut tofu" 1 3 [], Job "take plates" 3 1.5 []
  , Job "ladle soup" 2 2 [3, 4], Job "wash greens" 0 2 [], Job "cut greens" 1 2.5 [8], Job "chopsticks" 3 1.5 [], Job "serve tofu" 4 1.5 [5, 6], Job "serve soup" 4 1.5 [7], Job "serve greens" 4 1.5 [9, 10] ]

jobV :: V.Vector Job
jobV = V.fromList jobs

job :: Int -> Job
job i = jobV V.! i

nJob :: Int
nJob = length jobs

dtK, walkV, seeErr :: Double
dtK = 0.1                                     -- 計算のきざみ（秒）、歩く速さ（m/秒）
walkV = 1.2
seeErr = 0.8                                  -- ★ 人の向きの見まちがい（ラジアン）

data Care = Care { readK, showK, askK :: !Double } deriving Eq   -- 読む、伝える、確かめる（0〜1）

careList :: Care -> [Double]
careList c = [readK c, showK c, askK c]

cares :: [(String, Care)]                     -- くらべる設定
cares = [ ("no talking", Care 0 0 0), ("read", Care 0.5 0 0), ("over-read", Care 1 0 0), ("show", Care 0 1 0), ("check", Care 0 0 1), ("read + show", Care 0.5 0.5 0), ("half of all 3", Care 0.5 0.5 0.5) ]

-- ---- 台所の模型（0.1 秒ずつ進める）。人とロボット
data St = Idle | Work | Oops deriving Eq

data Who = Who { wx, wy, ox, oy, th :: !Double, aim :: !Int, st :: !St, left, hx, hy, look :: !Double, okJ, know, ban :: !Int, banT :: !Double, sure :: !Int, sureT :: !Double }     -- (ox, oy) = 1 きざみ前の場所、(hx, hy) = 歩く向き、know = 人が知っているロボットの行き先

data Kit = Kit { care :: !Care, tNow :: !Double, nTick :: !Int, done :: ![Bool], by, busy :: ![Int], like :: ![Double], bump :: !Int, wait, wob :: !Double, over :: !Bool, seenG :: ![Double], man, bot :: !Who, rng :: !Rng }

kitchen :: Int -> Care -> Kit
kitchen seed c = Kit c 0 0 (replicate nJob False) (replicate nJob (-1)) (replicate nJob (-1)) (forceD ls) 0 0 0 False (replicate 5 0) (who 3) (who 5.8) r
  where { (ls, r) = runRand (replicateR nJob (rndRange 0 2)) (rngOf (8000 + seed)); who a = Who a 3.1 a 3.1 (-1.57) (-1) Idle 0 0 0 0 (-1) (-1) (-1) 0 (-1) 0 }

roll :: Rand a -> Kit -> (a, Kit)
roll m k = let (a, g) = runRand m (rng k) in (a, k { rng = g })

ready :: Kit -> [Int]                         -- いま始められる手順
ready k = [ i | (i, j, d, b) <- zipWith4 (,,,) [0 ..] jobs (done k) (busy k), not d, b < 0, all (\q -> at' (done k) q False) (jNeed j) ]

hyp :: Double -> Double -> Double
hyp a b = sqrt (a * a + b * b)

guess :: Kit -> [Double]                      -- 読む：人の歩く向き（見まちがいつき）から、行き先の確率
guess k | st h == Work = [ if s == jPlace (job (aim h)) then 1 else 0 | s <- [0 .. 4] ]
        | z > 0 = map (/ z) w
        | otherwise = w
  where
    h = man k
    can = map (jPlace . job) (ready k)
    z = sumOf w
    moving = hx h /= 0 || hy h /= 0
    w = [ if s `notElem` can then 0 else exp (5 * c - 0.3 * d) | s <- [0 .. 4], let { (a, b) = placeXY s; dx = a - wx h; dy = b - wy h; d = let q = hyp dx dy in if q == 0 then 1e-6 else q
        ; c | d < 0.3 = 1
            | moving = (cos (wob k) * (hx h * dx + hy h * dy) + sin (wob k) * (hx h * dy - hy h * dx)) / d
            | otherwise = 0 } ]

choose :: Kit -> Bool -> Int                  -- 次の手順をえらぶ：近さ + 好み（人）− 相手とぶつかりそうな所。よい所がなければ −1（待つ）
choose k isBot
  | null o || maxOf' sc < -4.5 = -1
  | otherwise = at' o (argMax sc) (-1)
  where
    a = if isBot then bot k else man k
    o = ready k
    g = guess k
    maxOf' = foldl' max (-1 / 0)
    sc = [ -0.6 * hyp (px - wx a) (py - wy a) + (if isBot then 0 else at' (like k) t 0) + (if t == aim a then 0.8 else 0)
           - (if isBot then 8 * readK (care k) * at' g s 0 + (if sure a == s && tNow k < sureT a then 8 else 0) else if know a == s then 8 else 0) - (if ban a == s && tNow k < banT a then 8 else 0)
         | t <- o, let { s = jPlace (job t); (px, py) = placeXY s } ]

tickK :: Kit -> Kit
tickK k0
  | over k0 = k0
  | otherwise = let { k = act True (act False (notice k2)); g = forceD (guess k) } in g `seq` k { seenG = g, over = and (done k) }
  where
    k1 = k0 { tNow = tNow k0 + dtK, nTick = nTick k0 + 1, man = old (man k0), bot = old (bot k0) }
    old a = a { ox = wx a, oy = wy a }
    k2 = if nTick k1 `mod` 3 == 1 then let (z, q) = roll randn k1 in q { wob = z * seeErr } else k1

notice :: Kit -> Kit                          -- 人が、ロボットの明かりに気づく
notice k
  | aim r < 0 = put' k (-1)
  | st r == Work = put' k p
  | st h /= Work && nTick k `mod` 3 == 0 = let (u, q) = roll rnd k in put' q (if u < 0.6 * showK (care k) then p else keep)
  | otherwise = put' k keep
  where { h = man k; r = bot k; p = jPlace (job (aim r)); keep = if know h /= p then -1 else know h; put' q v = q { man = (man q) { know = v } } }

act :: Bool -> Kit -> Kit                     -- ひとり分を、1 きざみ動かす
act isBot k
  | st a == Work = let l = left a - dtK in if l <= 0 then (me a { left = l, st = Idle, aim = -1 } k) { done = modifyAt (aim a) (const True) (done k), by = modifyAt (aim a) (const i) (by k), busy = modifyAt (aim a) (const (-1)) (busy k) } else me a { left = l } k
  | st a == Oops = let l = left a - dtK in waits (me (if l <= 0 then a { left = l, st = Idle, aim = -1 } else a { left = l }) k)
  | goal < 0 = waits (me b { hx = 0, hy = 0 } k)
  | isBot && st o /= Work && d < 1.7 && d > 0.15 && okJ b /= goal = if look b > 0 then stare b k else let (u, q) = roll rnd k in if u < askK (care k) && at' (guess (me b k)) s 0 > 0.12 then stare b { look = 0.01 } q else go b { okJ = goal } q
  | otherwise = go b k
  where
    i = if isBot then 1 else 0 :: Int
    (a, o) = if isBot then (bot k, man k) else (man k, bot k)
    me v q = if isBot then q { bot = v } else q { man = v }
    you v q = if isBot then q { man = v } else q { bot = v }
    waits q = q { wait = wait q + dtK }
    again = aim a < 0 || at' (done k) (aim a) False || at' (busy k) (aim a) (-1) >= 0 || (if isBot then nTick k `mod` 3 == 0 && (readK (care k) > 0 || tNow k < sureT a) else know a == jPlace (job (aim a)))
    goal = if again then choose k isBot else aim a
    b = a { aim = goal }
    s = jPlace (job goal)
    (px, py) = placeXY s
    (dx, dy) = (px - wx a, py - wy a)
    d = hyp dx dy
    od = hyp (px - wx o) (py - wy o)
    same = aim o >= 0 && jPlace (job (aim o)) == s
    -- 確かめる：0.6 秒止まる。行き先がわかり、こちらの行き先も伝わる
    stare c q | look c + dtK > 0.6 = let sr = if aim o >= 0 then jPlace (job (aim o)) else -1 in waits (me c { look = 0, okJ = goal, sure = sr, sureT = tNow q + 3, hx = 0, hy = 0 } (if sr /= s then you o { know = s } q else q))
              | otherwise = waits (me c { look = look c + dtK, hx = 0, hy = 0 } q)
    oops c = c { st = Oops, left = 0.8, hx = 0, hy = 0 }
    barred c = c { ban = s, banT = tNow k + 2.5 }
    go c q
      | same && st o == Work && d < 0.8 = me (barred (oops c)) q { bump = bump q + 1 }
      | same && st o == Idle && d < 1 && od < 1 = me ((if d >= od then barred else id) (oops c)) (you ((if d >= od then id else barred) (oops o)) q { bump = bump q + 1 })
      | d < 0.15 = (me c { st = Work, left = jSec (job goal), hx = 0, hy = 0, look = 0, okJ = -1 } q) { busy = modifyAt goal (const i) (busy q) }
      | otherwise = let v = min d (walkV * dtK) in me c { hx = dx / d, hy = dy / d, wx = wx c + dx / d * v, wy = wy c + dy / d * v } q

whole :: Int -> Care -> Kit
whole seed c = until (\k -> over k || nTick k >= 3000) tickK (kitchen seed c)

data Scan = Scan { sN :: !Int, sBump, sWait, sTime :: !Double }

data World = World { cset :: !Care, sel, seed :: !Int, day :: !Kit, spare, rest :: !Double, fast :: !Bool, demo :: !Int, scan :: ![Scan], held :: !Int, auto :: !Bool }

start15 :: World
start15 = open (World (Care 0 0 0) 0 1 (kitchen 1 (Care 0 0 0)) 0 0 False 0 (replicate (length cares) (Scan 0 0 0 0)) 0 True)

open :: World -> World
open w = w { day = kitchen (seed w) (cset w), spare = 0, rest = 0 }

main :: IO ()
main = runSketch (sketch "121-15 The silent kitchen" start15)
  { skBack = col washi
  , skStart = \_ -> printSelfTest selfTest >> pure start15
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "silent-kitchen" env (scene env w) >> pure w
      k -> pure (onKey k (onMouse env ev w)) }

step :: Double -> World -> World
step dt w0
  | over k && rest w + dt > 2.6 = let q = w { seed = seed w + 1 } in open (if auto w then q { demo = demo w + 1, cset = snd (at' cares (at' [0, 5, 2, 3, 6] ((demo w + 1) `mod` 5) 0) ("", Care 0 0 0)) } else q)
  | over k = face w { rest = rest w + dt }
  | otherwise = face (go w { spare = spare w + dt * (if fast w then 6 else 1.3) })
  where
    w = foldl' (\q _ -> study q) w0 [1 .. 3 :: Int]
    k = day w
    go q = if spare q >= dtK then go q { spare = spare q - dtK, day = tickK (day q) } else q
    face q = let d = day q in q { day = d { man = turnTo (man d), bot = turnTo (bot d) } }
    turnTo a = a { th = th a + clampv (angDiff f (th a)) (-0.2) 0.2 }
      where f | st a == Work = if jPlace (job (aim a)) == 4 then 1.57 else -1.57
              | hx a /= 0 || hy a /= 0 = atan2 (hy a) (hx a)
              | otherwise = th a

study :: World -> World                       -- 設定ごとの平均を、合成の 60 日で少しずつ求める
study w = case [ i | (i, r) <- ixs (scan w), sN r < 60, sN r == low ] of
  (i : _) -> w { scan = modifyAt i (\r -> let z = whole (500 + sN r) (snd (at' cares i ("", Care 0 0 0))) in Scan (sN r + 1) (sBump r + i2d (bump z)) (sWait r + wait z) (sTime r + tNow z)) (scan w) }
  _ -> w
  where low = minimum (map sN (scan w))

slide :: Int -> Double -> World -> World
slide i v w = w { cset = c, day = (day w) { care = c } }
  where { q = i2d (jsRound (clampv v 0 1 * 10)) / 10; c0 = cset w; c = case i of { 0 -> c0 { readK = q }; 1 -> c0 { showK = q }; _ -> c0 { askK = q } } }

onMouse :: Env -> Event -> World -> World
onMouse env ev w = case knobEvent (knobs env) env ev (held w) of
  Grab i v -> slide (i - 1) v w { held = i, sel = i - 1, auto = False }
  Slide i v -> slide (i - 1) v w
  Drop -> w { held = 0 }
  NoKnob -> w

onKey :: Btn -> World -> World
onKey k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start15 { scan = scan w }
  ArrR -> slide (sel w) (val + 0.1) m
  ArrL -> slide (sel w) (val - 0.1) m
  Ch 'n' -> open m { seed = seed w + 1 }
  Ch 'f' -> m { fast = not (fast w) }
  _ | digitOf k >= 1 && digitOf k <= 3 -> m { sel = digitOf k - 1 }
    | otherwise -> w
  where { m = w { auto = False }; val = at' (careList (cset w)) (sel w) 0 }

-- ---- 画面
sideBox :: Env -> Box
sideBox env = let w = envW env - 60 in (48 + w * 0.62, 84, w * 0.38 - 18, envH env - 124)

knobs :: Env -> [Knob]
knobs env = let (x, y, w, _) = sideBox env in [ Knob (x + 22) (y + 72 + i * 50) (w - 44) 0 1 | i <- [0 .. 2] ]

roomW, roomH :: Double
roomW = 8.9
roomH = 5.7

scene :: Env -> World -> Picture
scene env w = view env
  [ shojiBg env, hudTitle env "The silent kitchen" "1-3 choose a knob   LEFT RIGHT move it (or drag)   N another day (other tastes)   F fast   A auto   R restart   S save"
  , room env (30, 84, lw, h * 0.74) w, recipe (30, 100 + h * 0.74, lw, h * 0.26 - 16) (day w), side env w, autoBadge env (auto w), drawSelfTest env ]
  where { lw = (envW env - 60) * 0.62; h = envH env - 124 }

tray :: Float -> Float -> Float -> [Bool] -> Picture            -- お膳：できたものから、のっていく
tray x y s dn = Pictures (
  [ roundA 60 kage 6 (x - s * 0.9 + 6) (y - s * 0.5 + 7) (s * 1.8) s, roundA 255 (mixCol (150, 60, 44) ink 0.25) 6 (x - s * 0.9) (y - s * 0.5) (s * 1.8) s, roundA 255 (mixCol (150, 60, 44) ink 0.05) 4 (x - s * 0.84) (y - s * 0.44) (s * 1.68) (s * 0.88) ]
  ++ (if d 12 then [ dotA 255 ink (x + s * 0.5) y (s * 0.5), dotA 255 (214, 170, 104) (x + s * 0.5) y (s * 0.4), ell 255 koke (x + s * 0.46) (y - 3) (s * 0.1) (s * 0.06), ell 255 kaki (x + s * 0.56) (y + 5) (s * 0.1) (s * 0.08) ] else [])
  ++ (if d 11 then [ dotA 255 pala (x - s * 0.5) y (s * 0.46), roundA 255 (255, 253, 244) 3 (x - s * 0.63) (y - s * 0.12) (s * 0.26) (s * 0.24) ] else [])
  ++ (if d 13 then [ dotA 255 panelc x (y - s * 0.04) (s * 0.4), ell 255 koke (x - 4) (y - s * 0.06) (s * 0.22) (s * 0.12), ell 255 koke (x + 5) y (s * 0.22) (s * 0.12) ] ++ [ seg 255 2 karashi (x - s * 0.3) (y + s * q) (x + s * 0.34) (y + s * q) | q <- [0.34, 0.39] ] else []))
  where d i = at' dn i False

room :: Env -> Box -> World -> Picture
room env (x, y, w, h) wd = Pictures (
  [ sheet x y w h "", inRoom v roomW roomH (
      keepPic (show ("floor", x0, y0, k)) (Pictures (
        [ boxA 255 (206, 184, 152) x0 y0 (8.9 * k) (5.7 * k) ] ++ [ boxA (9 + 9 * i2f (i `mod` 2)) ink x0 (y0 + i2f i * 0.42 * k) (8.9 * k) 1.6 | i <- [0 .. 13 :: Int] ]
        ++ [ polyA 46 (255, 250, 232) [ (mX v (roomW * (a + 0.13 * i) + (j + b) * roomH * 0.1), mY v (roomH * (c + 0.2 * j))) | (a, b, c) <- [(0.12, 0, 0.08), (0.235, 0, 0.08), (0.235, 0.9, 0.26), (0.12, 0.9, 0.26)] ] | i <- [0 .. 3], j <- [0 .. 2] ]
        ++ [ boxA 255 (mixCol kir ink 0.42) x0 y0 (6.75 * k) (0.95 * k), boxA 255 (mixCol kir ink 0.42) (mX v 6.95) y0 (2 * k) (1.12 * k), boxA 255 (mixCol kir panelc 0.25) x0 y0 (6.75 * k) (0.88 * k), boxA 255 (mixCol kir panelc 0.25) (mX v 6.95) y0 (2 * k) (1.05 * k)
           , roundA 255 (150, 160, 168) 8 (cx 0 - 0.42 * k) (cy - 0.27 * k) (0.84 * k) (0.54 * k), roundA 255 (168, 200, 220) 6 (cx 0 - 0.34 * k) (cy - 0.2 * k) (0.68 * k) (0.4 * k)
           , roundA 255 (238, 218, 178) 4 (cx 1 - 0.5 * k) (cy - 0.24 * k) k (0.48 * k) ] ++ [ ell 255 koke (cx 1 - 0.25 * k + i * 0.14 * k) cy (0.1 * k) (0.22 * k) | i <- [0 .. 3] ]
        ++ [ roundA 255 (170, 176, 184) 2 (cx 1 + 0.28 * k) (cy - 0.18 * k) (0.07 * k) (0.36 * k), roundA 255 ink 6 (cx 2 - 0.48 * k) (cy - 0.29 * k) (0.96 * k) (0.58 * k) ]
        ++ concat [ [ dotA 255 (five (i + 1)) q cy (0.32 * k), dotA 130 panelc q cy (0.2 * k) ] | i <- [0 .. 2], let q = cx 3 + (i2f i - 1) * 0.42 * k ]))
      : [ ell (150 + 60 * d2f (sin (nowS env * 5))) kaki (cx 2) cy (0.7 * k) (0.54 * k) | dn 2 ]
      ++ [ dotA 255 (110, 112, 122) (cx 2) cy (0.48 * k), dotA 255 (if dn 3 then (222, 176, 104) else if dn 2 then (236, 214, 166) else (140, 144, 152)) (cx 2) cy (0.38 * k) ]
      ++ [ ell (d2f (150 * p * min 1 (0.4 + readK c))) kage (mX v a) (mY v b) (1.25 * k * d2f (sqrt p)) (0.72 * k * d2f (sqrt p)) | readK c > 0, (s, p) <- ixs (seenG kt), p >= 0.04, let (a, b) = placeXY s ]
      ++ (if showK c > 0 && aim r >= 0 && st r /= Work then let { (a, b) = placeXY (jPlace (job (aim r))); q = d2f (showK c) } in [ capSeg (255 * (0.25 + 0.6 * q)) (0.22 * k) (255, 236, 170) rx ry (mX v a) (mY v b), ellL (120 + 130 * q) 5 (255, 236, 170) (mX v a) (mY v b) (0.7 * k) (0.42 * k) ] else [])) ]
  ++ [ say n (mX v a) (if i == 4 then mY v 5.52 else mY v 0 + 15) ink 14 C | (i, (a, _, n)) <- ixs places ]
  ++ [ tray (mX v 4.4) (mY v 5) (0.62 * k) (done kt), personTop px py (th m) k aoi (if hx m /= 0 || hy m /= 0 then Just (tNow kt * 9) else Nothing), robotTop rx ry (th r) (k * 0.95) (if showK c > 0 then 0.95 else 0.5) ]
  ++ concat [ [ sayTag env s ax (if near' && isBot then ay + 0.34 * k + 34 else ay - 0.34 * k) (if st a == Oops then badc else if isBot then kakid else aoid) (if isBot then palk else panelc) | not (null s) ]
              ++ [ lineP 4 (if isBot then kakid else aoid) (arcPts ax ay (0.78 * k) (0.78 * k) (-1.57) (-1.57 + 6.28 * clampv (1 - left a / jSec (job (aim a))) 0.01 1)) | st a == Work ]
            | (isBot, a, (ax, ay)) <- [(False, m, (px, py)), (True, r, (rx, ry))], let s | st a == Oops = "Oops" | look a > 0 = "(eye contact)" | st a == Work = jName (job (aim a)) | aim a < 0 && not (over kt) = "(waiting)" | otherwise = "" ]
  ++ [ sayTag env ("Done in " ++ fmtN (tNow kt) 0 ++ " s, near-collisions: " ++ show (bump kt)) (mX v 4.4) (mY v 3.6) okc panelc | over kt ])
  where
    v = fitView (x + 10, y + 10, w - 20, h - 20) roomW roomH
    (x0, y0, k) = (vx v, vy v, vk v)
    kt = day wd
    c = care kt
    (m, r) = (man kt, bot kt)
    dn i = at' (done kt) i False
    u = clampv (spare wd / dtK) 0 1
    at2 a = (mX v (ox a + (wx a - ox a) * u), mY v (oy a + (wy a - oy a) * u))
    (px, py) = at2 m
    (rx, ry) = at2 r
    near' = abs (px - rx) < 130 && abs (py - ry) < 44
    cx i = mX v (fst (placeXY i))
    cy = mY v 0.55

recipe :: Box -> Kit -> Picture               -- 手順の札：青 = 人、柿色 = ロボット
recipe (x, y, w, h) k = Pictures (sheet x y w h "" : concat
  [ [ roundA 255 (if d then mixCol (hue b') panelc 0.45 else if b >= 0 then mixCol (hue b) panelc 0.75 else if can then (238, 236, 228) else (246, 245, 240)) 4 (l + 3) (t + 3) (cw - 6) (rh - 6) ]
    ++ [ frameR 2 (hue b) 4 (l + 3) (t + 3) (cw - 6) (rh - 6) | b >= 0 ] ++ [ sayFit (jName j) (l + cw / 2) (t + rh / 2 + 5) (if d || b >= 0 || can then ink else (150, 148, 146)) 14 C (cw - 12) ]
  | (i, (j, (d, b, b'))) <- ixs (zip jobs (zip3 (done k) (busy k) (by k))), let { l = x + 12 + i2f (i `mod` 7) * cw; t = y + 10 + i2f (i `div` 7) * rh; can = i `elem` o } ])
  where { cw = (w - 24) / 7; rh = (h - 20) / 2; o = ready k; hue q = if q > 0 then kaki else aoi }

side :: Env -> World -> Picture
side env w = Pictures (
  [ sheet x y wd h "Three kinds of care by the robot" ] ++ [ roundA 255 palk 4 (x + 10) (y + 40 + i2f (sel w) * 50) (wd - 20) 45 ]
  ++ [ drawKnob kn (held w == i) v (show i ++ " " ++ nm) (fmtN v 1) | (i, kn, v, nm) <- zipWith4 (,,,) [1 ..] (knobs env) (careList (cset w)) ["read: infer the goal, keep away", "show: light up its own goal", "check: stop and look before reaching"] ]
  ++ [ sayFit ("today: near-collisions " ++ show (bump k) ++ ", waiting " ++ fmtN (wait k) 1 ++ " s, " ++ fmtN (tNow k) 0 ++ " s") (x + 18) y2 ink 14 L (wd - 36), say ("Mean of each setting (" ++ show n ++ " synthetic days)") (x + 18) y3 ink 14 L ]
  ++ [ say s (c1 + i * cw) (y3 + 22) dimc 14 L | (i, s) <- zip [0 ..] ["near-coll.", "waiting (s)", "time (s)"] ]
  ++ concat [ [ roundA 255 palk 4 (x + 10) (yy - 16) (wd - 20) (rh - 3) | cset w == c ] ++ [ sayFit nm (x + 18) yy ink 14 L 98 ]
              ++ concat [ [ hbar (c1 + j * cw) (yy - 9) (cw - 50) 9 ((q - lo) / (hi - lo)) cl, say (fmtN q dg) (c1 + (j + 1) * cw - 8) yy ink 14 R ] | sN r > 0, (j, q, (lo, hi, cl, dg)) <- zip3 [0 ..] (map (/ i2d (sN r)) [sBump r, sWait r, sTime r]) [(0, 1.6, badc, 2), (0, 10, karashi, 1), (20, 34, aoi, 1)] ]
            | (i, ((nm, c), r)) <- ixs (zip cares (scan w)), let yy = y3 + 44 + i2f i * rh ]
  ++ [ sayBox "Shadow on the floor = the goal the robot reads. Light = the robot's goal. Time bars start at 20 s." (x + 18) (y + h - 52) (wd - 36) dimc ])
  where
    (x, y, wd, h) = sideBox env
    k = day w
    y2 = y + 216
    y3 = y2 + 32
    n = maybe 0 sN (listToMaybe (scan w))
    rh = min 38 ((h - (y3 - y) - 90) / 7)
    c1 = x + 122
    cw = (wd - 140) / 3

-- ---------- やってみよう ----------
-- 1. 3 つとも 0 で 1 日見よう。ぶつかりそうになるのは、どの場所？
-- 2. 「読む」を 0.5 と 1 で、ロボットの手待ちをくらべよう。ゆずりすぎると、だれが働いている？
-- 3. いちばん早くできる設定と、いちばんぶつからない設定は同じ？ どちらを選ぶ？
-- 4. jobs を、自分の家の朝ごはんに書きかえてみよう。1 人でしかできない所は、どこ？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("同じ場所に、2 人の手が同時に入ることはない（27 設定 × 3 日）", and [ not (st (man k) == Work && st (bot k) == Work && jPlace (job (aim (man k))) == jPlace (job (aim (bot k)))) | (_, k) <- moves ])
  , ("どの設定でも、お膳は最後までできあがる", all (over . last) days)
  , ("手順は、先にすることがすんでから始まる", and [ and [ all (\z -> at' (done k) z False) (jNeed (job (aim a))) | a <- [man k, bot k], st a == Work ] && and (zipWith (\p q -> not p || q) (done k') (done k)) | (k', k) <- moves ])
  , ("読んだ行き先の確率は、足すと 1（行き先がないときは 0）", and [ near g 1 1e-9 || near g 0 1e-12 | (_, k) <- moves, let g = sumOf (seenG k) ])
  , ("読むと、ぶつかりそうな回数がへる", at' rd 0 9 < at' no 0 0 * 0.4)
  , ("伝えても、へる", at' sh 0 9 < at' no 0 0 * 0.6)
  , ("読みすぎると、手待ちがふえる", at' deep 1 0 > at' rd 1 0 + 0.8)
  , ("同じ日なら、同じ動き", print' 7 == print' 7 && print' 7 /= print' 8) ]
  where
    days = [ run (kitchen (d * 31 + q) (Care (h (q `mod` 3)) (h (q `div` 3 `mod` 3)) (h (q `div` 9)))) | q <- [0 .. 26], d <- [1 .. 3] ]
    h v = i2d v / 2
    run k = k : (if over k || nTick k >= 3000 then [] else run (tickK k))
    moves = concatMap (\d -> zip d (drop 1 d)) days
    mean c = let ks = [ whole d c | d <- [1 .. 60] ] in [meanOf (map (i2d . bump) ks), meanOf (map wait ks), meanOf (map tNow ks)]
    (no, rd, deep, sh) = (mean (Care 0 0 0), mean (Care 0.5 0 0), mean (Care 1 0 0), mean (Care 0 1 0))
    print' d = let k = whole d (Care 0.5 0.5 0.5) in hash6 ([tNow k, wait k, i2d (bump k)] ++ map i2d (by k) ++ [wx (man k), wx (bot k)])

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（障子と影：紙の白、うすずみ、柿色 = ロボット、青ねずみ = 人）
type RGB = (Float, Float, Float)

washi, panelc, ink, dimc, linec, kaki, kakid, palk, aoi, aoid, pala, koke, sumire, karashi, kage, kir, okc, badc :: RGB
washi = (233, 230, 222)                       -- 障子紙
panelc = (252, 250, 245)                      -- 白い紙
ink = (44, 46, 58)                            -- すみ（文字）
dimc = (94, 95, 106)                          -- うすずみ（小さい文字）
linec = (213, 209, 199)
kaki = (228, 130, 68)                         -- 柿色（ロボット）
kakid = (162, 74, 20)
palk = (249, 222, 200)
aoi = (88, 114, 150)                          -- 青ねずみ（人）
aoid = (48, 74, 112)
pala = (212, 221, 234)
koke = (120, 144, 100)                        -- こけ、すみれ、からし
sumire = (146, 108, 140)
karashi = (196, 158, 78)
kage = (66, 72, 94)                           -- 影
kir = (196, 164, 124)                         -- 木
okc = (40, 108, 78)                           -- よい、だめ
badc = (178, 46, 46)

five :: Int -> RGB                            -- 行き先や品を見分ける 5 色
five i = at' [kaki, aoi, koke, sumire, karashi] (i `mod` 5) kaki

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

-- 障子ごしの光：紙、組子の影、枝の影（1 回だけ作って取っておく）
shojiBg :: Env -> Picture
shojiBg env = keepPic (show ("shoji", w, h)) (Pictures (
  [ gradPoly 26 (0, 0) (w, h) (\t -> col (mixCol (253, 250, 240) (213, 214, 215) t)) [(0, 0), (w, 0), (w, h), (0, h)] ]
  ++ [ boxA 19 kage (w * (0.045 + i2f i / 11)) 0 7 h | i <- [0 .. 10 :: Int] ]
  ++ [ boxA 19 kage 0 (24 + i2f i * h / 5.6) w 6 | i <- [0 .. 5 :: Int] ] ++ twig (w + 10) (h * 0.02) 2.75 (w * 0.12) 13))
  where
    (w, h) = (envW env, envH env)
    twig x y a l wt
      | l < 24 = []
      | otherwise = let { x2 = x + l * cos a; y2 = y + l * sin a } in seg 14 wt kage x y x2 y2 : [ Translate x2 y2 (Rotate (negate (a + 0.5) * 180 / pi) (Scale 1 (6 / 17) (Color (colA 14 kage) (disc 17)))) | l < 30 ]
                    ++ twig x2 y2 (a + 0.5) (l * 0.66) (wt * 0.66) ++ twig x2 y2 (a - 0.32) (l * 0.8) (wt * 0.66)

-- 左上の見出し（小さな障子の印）と操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures ([ boxA 255 ink 28 20 22 26 ] ++ [ boxA 255 (if i == 3 then kaki else panelc) (30.5 + i2f (i `mod` 2) * 9) (22.5 + i2f (i `div` 2) * 11) 8 10 | i <- [0 .. 3 :: Int] ]
  ++ [ say t 60 41 ink 21 L, sayFit s 30 66 dimc 14 L (envW env - 60) ])

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 206) (envH env - 14) (if on then kakid else dimc) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> Picture     -- 1 枚の白い紙と、やわらかい影（最後は見出し）
sheet x y w h ttl = Pictures [ roundA 22 kage 4 (x + 7) (y + 8) w h, roundA 26 kage 4 (x + 3) (y + 4) w h, roundA 255 panelc 4 x y w h, if null ttl then Blank else sayFit ttl (x + 16) (y + 25) ink 15 L (w - 28) ]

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

replicateR :: Int -> Rand a -> Rand [a]       -- n 回くり返して結果を順に集める
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

rndRange :: Double -> Double -> Rand Double   -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd
forceD :: [Double] -> [Double]                -- リストの中身まで計算しておく
forceD xs = foldl' (\u v -> v `seq` u) () xs `seq` xs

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
  , capSeg 255 5 linec (kx k) (ky k) (kx k + kw k) (ky k), capSeg 255 5 aoi (kx k) (ky k) x (ky k), dotA 255 (if hold then kaki else aoi) x (ky k) 16 ]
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
-- ---- 部屋を上から見る：(vx, vy) = 部屋の原点が画面のどこか、vk = 1 m が何ピクセルか
data Vw = Vw { vx, vy, vk :: !Float }

mX, mY :: Vw -> Double -> Float               -- 部屋（m）→ 画面
mX v x = vx v + d2f x * vk v
mY v y = vy v + d2f y * vk v

unXY :: Vw -> (Float, Float) -> (Double, Double)      -- 画面 → 部屋（m）
unXY v (sx, sy) = (f2d ((sx - vx v) / vk v), f2d ((sy - vy v) / vk v))

fitView :: Box -> Double -> Double -> Vw      -- 広さ wm × hm メートルを、窓にちょうど入れる
fitView (x, y, w, h) wm hm = Vw (x + (w - d2f wm * k) / 2) (y + (h - d2f hm * k) / 2) k
  where k = min (w / d2f wm) (h / d2f hm)

inRoom :: Vw -> Double -> Double -> [Picture] -> Picture      -- 部屋の中だけに描く
inRoom v wm hm = clipBox (mX v 0) (mY v 0) (d2f wm * vk v) (d2f hm * vk v) 4

tatami :: Vw -> Double -> Double -> Picture   -- たたみの部屋（1 枚は 2 × 1 m）と、床に落ちる障子ごしの光
tatami v wm hm = keepPic (show ("tatami", vx v, vy v, vk v, wm, hm)) (inRoom v wm hm (
  boxA 255 (214, 214, 186) (mX v 0) (mY v 0) (d2f wm * k) (d2f hm * k)
  : concat [ [ if even (i + j) then boxA 13 (120, 128, 90) x y (2 * k) k else boxA 41 (255, 255, 240) x y (2 * k) k, boxA 107 (70, 84, 84) x y (2 * k) (0.045 * k), boxA 107 (70, 84, 84) x (y + 0.955 * k) (2 * k) (0.045 * k) ]
           | j <- [0 .. ceiling hm - 1 :: Int], i <- [-1 .. ceiling (wm / 2) :: Int], let { x = mX v (i2d (i * 2 + j `mod` 2)); y = mY v (i2d j) } ]
  ++ [ Color (colA 46 (255, 250, 232)) (Polygon [ (mX v (wm * (a + 0.13 * i2d i) + (i2d j + b) * hm * 0.1), mY v (hm * (c + 0.2 * i2d j))) | (a, b, c) <- [(0.12, 0, 0.08), (0.235, 0, 0.08), (0.235, 0.9, 0.26), (0.12, 0.9, 0.26)] ])
     | i <- [0 .. 3 :: Int], j <- [0 .. 2 :: Int] ]))
  where k = vk v
-- ---- 絵の道具：人（青ねずみ）とロボット（あんどんの形）。Top = 上から、Side = 横から。th = 向き（ラジアン）
personTop :: Float -> Float -> Double -> Float -> RGB -> Maybe Double -> Picture     -- k = 1 m のピクセル数、最後は足の動き
personTop x y th k c gait = Pictures [ castShade x y (0.18 * k), turnAt x y th (
  [ ell 255 ink (s * q) (s * 0.09 * k * (-1)) (0.24 * k) (0.1 * k) | Just g <- [gait], let q = d2f (sin g) * 0.14 * k, s <- [1, -1] ]
  ++ [ ell 255 c 0 0 (0.29 * k) (0.54 * k), ell 255 (56, 52, 56) (0.01 * k) 0 (0.25 * k) (0.24 * k), triA 255 panelc (0.22 * k) 0 (0.1 * k) (-0.06 * k) (0.1 * k) (0.06 * k) ]) ]

castShade :: Float -> Float -> Float -> Picture       -- 上から見た影
castShade x y r = polyA 51 kage ([ p (a0 + pi / 2 + i2f i * pi / 8) 0 | i <- [0 .. 8 :: Int] ] ++ [ p (a0 - pi / 2 + i2f i * pi / 8) 1 | i <- [0 .. 8 :: Int] ])
  where { a0 = atan2 1.8 2.6; p a t = (x + t * r * 2.6 + 0.85 * r * cos a, y + t * r * 1.8 + 0.85 * r * sin a) }

robotTop :: Float -> Float -> Double -> Float -> Double -> Picture     -- 最後は明かりの強さ 0〜1
robotTop x y th k lit = Pictures [ castShade x y (0.25 * k), softDot x y (0.62 * k) (255, 190, 110) (0.6 * lit), turnAt x y th
  [ roundA 255 ink (0.09 * k) (-0.27 * k) (-0.27 * k) (0.54 * k) (0.54 * k), roundA 255 (mixCol kaki (255, 214, 150) (lit * 0.5)) (0.05 * k) (-0.22 * k) (-0.22 * k) (0.44 * k) (0.44 * k)
  , boxA 255 ink (-0.22 * k) (-0.02 * k) (0.3 * k) (0.04 * k), boxA 255 ink (0.08 * k) (-0.22 * k) (0.05 * k) (0.44 * k), ell 255 (255, 250, 230) (0.17 * k) (-0.1 * k) (0.07 * k) (0.1 * k), ell 255 (255, 250, 230) (0.17 * k) (0.1 * k) (0.07 * k) (0.1 * k) ] ]

personSide :: Float -> Float -> Float -> RGB -> Int -> Maybe Double -> Picture       -- (x, y) = 足もと、s = 高さ、−1 左向き、1 右向き、0 正面、2 うしろ姿
personSide x y s c dir gait = Pictures (
  [ ell 34 kage x y (s * 0.5) (s * 0.08), capSeg 255 (s * 0.075) ink (x - s * 0.03) (y - s * 0.36) (x - s * 0.05 - q) (y - s * 0.03), capSeg 255 (s * 0.075) ink (x + s * 0.03) (y - s * 0.36) (x + s * 0.05 + q) (y - s * 0.03)
  , polyA 255 c [(x - s * 0.1, y - s * 0.76), (x + s * 0.1, y - s * 0.76), (x + s * 0.16, y - s * 0.28), (x - s * 0.16, y - s * 0.28)], capSeg 255 (s * 0.06) (mixCol c ink 0.25) (x + d * s * 0.02) (y - s * 0.68) (x + d * s * 0.09 + q * 0.6) (y - s * 0.4)
  , ell 255 (238, 208, 182) x (y - s * 0.87) (s * 0.2) (s * 0.23) ]
  ++ [ ell 255 hair x (y - s * 0.88) (s * 0.22) (s * 0.23) | dir == 2 ]
  ++ [ polyA 255 hair (arcPts (x - d * s * 0.012) (y - s * 0.885) (s * 0.22) (s * 0.23) pi (2 * pi)) ]
  ++ [ triA 255 hair (x - d * s * 0.108) (y - s * 0.885) (x - d * s * 0.108) (y - s * 0.78) (x - d * s * 0.01) (y - s * 0.885) | d /= 0 ])
  where { q = maybe 0 (\g -> d2f (sin g) * s * 0.11) gait; d = if dir == 2 then 0 else i2f dir; hair = (56, 52, 56) }

robotSide :: Float -> Float -> Float -> Int -> Double -> Picture       -- 車のついた、あんどん
robotSide x y s dir lit = Pictures (
  [ ell 34 kage x y (s * 0.6) (s * 0.08), softDot x (y - s * 0.5) (s * 0.75) (255, 186, 104) (0.5 * lit) ]
  ++ [ ell 255 ink (x + k * w * 0.3) (y - s * 0.05) (s * 0.12) (s * 0.12) | k <- [-1, 1] ]
  ++ [ roundA 255 ink 3 (x - w * 0.56) (y - s * 0.16) (w * 1.12) (s * 0.08), roundA 255 ink 4 (x - w * 0.5) (y - s * 0.86) w (s * 0.72), roundA 255 ink 3 (x - w * 0.6) (y - s * 0.9) (w * 1.2) (s * 0.07)
     , roundA 255 (mixCol kaki (255, 216, 156) (lit * 0.75)) 2 (x - w * 0.42) (y - s * 0.81) (w * 0.84) (s * 0.62), seg 120 1.3 ink (x - w * 0.42) (y - s * 0.4) (x + w * 0.42) (y - s * 0.4) ]
  ++ [ seg 120 1.3 ink (x + k * w * 0.14) (y - s * 0.4) (x + k * w * 0.14) (y - s * 0.19) | k <- [-1, 1] ]
  ++ [ ell 255 ink (x + i2f dir * w * 0.16 + k * w * 0.16) (y - s * 0.6) (s * 0.05) (s * 0.1) | k <- [-1, 1] ])
  where w = s * 0.46
sayTag :: Env -> String -> Float -> Float -> RGB -> RGB -> Picture      -- ふきだしの札。(x, y) = 下のまん中
sayTag env s x0 y c bg = Pictures [ roundA 255 bg 4 (x - w / 2) (y - 31) w 25, triA 255 bg (x - 5) (y - 7) (x + 5) (y - 7) x y, say s x (y - 13) c 14 C ]
  where { w = textW s 14 + 18; x = max (w / 2 + 4) (min (envW env - w / 2 - 4) x0) }
angDiff :: Double -> Double -> Double         -- 向きの差（−π〜π）
angDiff a b = if d > pi then d - 2 * pi else if d <= -pi then d + 2 * pi else d
  where { t = a - b; d = t - 2 * pi * i2d (truncate (t / (2 * pi))) }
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
