-- ============================================
-- 15 広場 ─ 朝の駅前。36 人が門から門へ歩き、配達のロボットたちが店のあいだを走る。人の流れ（03）、不快さの地図（00）、よけ方（05）を 1 つに集めた作品。
-- 台数・速さ・人からあける間を変えると、広場の気持ちよさと、仕事の速さが変わる。この 3 つの設定では、片方を上げると、もう片方が下がる。どこがちょうどよいかは、広場を使う人が決める。
-- 歩いた跡は、足あとの絵になる。人の足あとの色は、行き先の門。ロボットは、だいだいの線。気持ちよさ = 1 − 不快さの平均、は、この教材で決めた模型。
-- 1 いそぐ　2 ほどほど　3 ひかえめ　← → 台数　↑↓ 速さ　Z X あける間　P 足あとだけ　C 足あとを消す　N 別の朝　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Art.Runtime (rememberBitmap)
import Control.Monad (foldM, forM_, unless, when)
import Control.Monad.ST (runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import qualified Data.ByteString as B
import qualified Data.ByteString.Internal as BI
import qualified Data.ByteString.Unsafe as BU
import Data.List (foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word32, Word8)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (castPtr)
import Foreign.Storable (peekByteOff, pokeByteOff)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

wide, deep, dtS :: Double                     -- 広場（m）と、固定のきざみ（秒。先に速さ、次に位置）
wide = 18
deep = 11
dtS = 1 / 60

nP :: Int                                     -- ★ 人の数
nP = 36

data Rule = Rule { bots :: !Int, spd, room :: !Double }

rules :: [Rule]
rules = [Rule 8 1.5 0.7, Rule 5 1.0 0.95, Rule 4 0.7 1.2]

names :: [String]
names = ["in a hurry", "moderate", "reserved"]

gates, shops :: [P2]
gates = [(0.4, 3), (0.4, 8.4), (17.6, 2.6), (17.6, 8), (9, 10.6)]
shops = [(3.4, 1.1), (8.9, 1.1), (14.4, 1.1), (4.2, 9.9), (13.8, 9.9)]

rocks :: [(Double, Double, Double)]           -- 噴水と、2 本の木（x, y, 半径）
rocks = [(9, 5.4, 1.35), (4.8, 5.6, 0.45), (13.3, 5.2, 0.45)]

gateCol :: Int -> RGB
gateCol i = at' [(66, 128, 182), (92, 150, 90), (198, 74, 112), (130, 104, 160), (40, 150, 150)] i sora

-- ---- 広場の模型：0〜35 番が人、36 番からロボット
type Vec = U.Vector Double

data Sim = Sim { px, py, vx, vy, th, v0, aim, walk, wait :: !Vec, goal :: !(U.Vector Int), load :: !(U.Vector Bool), time, bad, now :: !Double, jobs :: !Int, dice :: !Rng }

data Man = Man { m0x, m0y, m0v :: !Double, m0g :: !Int, m0a, m0t, m0w :: !Double }

makeSim :: Int -> Rule -> Sim
makeSim seed rule = setBots (bots rule) (Sim (f m0x) (f m0y) z z (f m0t) (f m0v) (f m0a) (f m0w) z (U.fromList (map m0g men)) (U.replicate nP False) 0 0 0 0 st)
  where
    (men, st) = runRand (people [] (0 :: Int)) (rngOf (seed * 401))
    f g = U.fromList (map g men)
    z = U.replicate nP 0
    people acc k = if k >= nP then pure (reverse acc) else do { (x, y) <- place acc (0 :: Int); v <- rnd; g <- rndInt 5; a <- rnd; t <- rnd; w <- rnd; people (Man x y (1.0 + 0.4 * v) g (1.6 * (a - 0.5)) (t * 6.2832) (w * 0.6) : acc) (k + 1) }
    place acc k = do { a <- rnd; b <- rnd; let { x = 1 + 16 * a; y = 1.6 + 7.8 * b }
                     ; if k >= 299 || (and [ hyp (rx - x) (ry - y) > r + 0.4 | (rx, ry, r) <- rocks ] && and [ hyp (m0x o - x) (m0y o - y) > 0.6 | o <- acc ]) then pure (x, y) else place acc (k + 1) }

setBots :: Int -> Sim -> Sim                  -- ロボットの台数を合わせる
setBots n s
  | k == n = s
  | k > n = let { c :: U.Unbox a => U.Vector a -> U.Vector a; c = U.take (nP + n) } in s { px = c (px s), py = c (py s), vx = c (vx s), vy = c (vy s), th = c (th s), v0 = c (v0 s), aim = c (aim s), walk = c (walk s), wait = c (wait s), goal = c (goal s), load = c (load s) }
  | otherwise = setBots n s { px = U.snoc (px s) (dx + (if k > 4 then 0.9 else 0)), py = U.snoc (py s) (dy + (if dy < 5 then 0.5 else -0.5)), vx = o (vx s), vy = o (vy s), th = o (th s), v0 = o (v0 s), aim = o (aim s), walk = o (walk s)
                            , wait = U.snoc (wait s) (0.3 * i2d k), goal = U.snoc (goal s) ((k + 2) `mod` 5), load = U.snoc (load s) True }
  where
    k = U.length (px s) - nP
    (dx, dy) = at' shops (k `mod` 5) (0, 0)
    o v = U.snoc v 0

steer :: Double -> Double -> Double -> Double -> Double -> P2  -- 行きたい速度。噴水や木が前にあれば、わきへ回る
steer ax ay gx' gy' sp = let (ux, uy) = foldl' turn (dx / l, dy / l) rocks in (ux * sp, uy * sp)
  where
    (dx, dy) = (gx' - ax, gy' - ay)
    l = let q = hyp dx dy in if q > 0 then q else 1
    turn (ux, uy) (rx, ry, r)
      | f > 0 && f < min l (big + 2) && abs c < big = (nx / m, ny / m)
      | otherwise = (ux, uy)
      where { p = rx - ax; q = ry - ay; f = p * ux + q * uy; c = ux * q - uy * p; big = r + 0.55
            ; k = (1 - abs c / big) * 1.4; sg = if c >= 0 then 1 else -1; nx = ux + uy * sg * k; ny = uy - ux * sg * k; m = hyp nx ny }

stepSim :: Double -> Rule -> Sim -> Sim
stepSim dt rule s = s2 { now = u, bad = bad s + u * dt }
  where
    n = U.length (px s)
    !u = uneasy s2
    s2 = runST (do
      { fx <- M.replicate n 0; fy <- M.replicate n 0
      ; let { add v i d = M.unsafeRead v i >>= \q -> M.unsafeWrite v i (q + d) }
      ; pairs (\i j -> do                     -- ロボットは、人から room だけあけようとする
          { let { dx = U.unsafeIndex (px s) i - U.unsafeIndex (px s) j; dy = U.unsafeIndex (py s) i - U.unsafeIndex (py s) j }
          ; when (dx * dx + dy * dy <= 6.5) (do
              { let { (ax, ay) = pairPush dx dy 0 0 0.5; (bx, by) = if j >= nP then pairPush dx dy 0 0 (if i < nP then room rule else 0.75) else (ax, ay) }
              ; add fx i ax; add fy i ay; add fx j (-bx); add fy j (-by) }) })
      ; x <- U.thaw (px s); y <- U.thaw (py s); wx <- U.thaw (vx s); wy <- U.thaw (vy s); t <- U.thaw (th s); ww <- U.thaw (walk s); wt <- U.thaw (wait s); am <- U.thaw (aim s)
      ; go <- U.thaw (goal s); ld <- U.thaw (load s)
      ; (jobs', st) <- foldM (\(jb, r0) i -> do
          { let { bot = i >= nP; g0 = U.unsafeIndex (goal s) i; am0 = U.unsafeIndex (aim s) i; (gx0', gy0') = at' (if bot then shops else gates) g0 (0, 0)
                ; ax = U.unsafeIndex (px s) i; ay = U.unsafeIndex (py s) i; w0 = U.unsafeIndex (wait s) i
                ; gx' = if bot || gy0' < 10 then gx0' else gx0' + am0
                ; gy' = if bot then gy0' + (if gy0' < 5 then 0.45 else -0.45) else if gy0' < 10 then gy0' + am0 * 0.6 else gy0'
                ; d = hyp (gx' - ax) (gy' - ay); resting = bot && w0 > 0; w1 = if resting then w0 - dt else w0
                ; (ux, uy) = if resting then (0, 0) else steer ax ay gx' gy' (if bot then min (spd rule) (0.25 + d * 1.2) else U.unsafeIndex (v0 s) i) }
          ; f0 <- M.unsafeRead fx i; f1 <- M.unsafeRead fy i
          ; let { (hx, hy) = foldl' (\(a, b) (rx, ry, r) -> let { q0 = hyp (ax - rx) (ay - ry); q = if q0 > 0 then q0 else 1; f = pushA * exp ((r + 0.25 - q) / 0.2) } in (a + f * (ax - rx) / q, b + f * (ay - ry) / q)) (f0, f1) rocks
                ; ox = U.unsafeIndex (vx s) i; oy = U.unsafeIndex (vy s) i; v1 = ox + ((ux - ox) / tau0 + hx) * dt; v2 = oy + ((uy - oy) / tau0 + hy) * dt
                ; v = hyp v1 v2; top = if bot then spd rule else 1.8; c = if v > top then top / v else 1; (a1, a2) = (v1 * c, v2 * c); v' = min v top
                ; t0 = U.unsafeIndex (th s) i }
          ; M.unsafeWrite wx i a1; M.unsafeWrite wy i a2; M.unsafeWrite x i (ax + a1 * dt); M.unsafeWrite y i (ay + a2 * dt); M.unsafeWrite wt i w1
          ; when (v' > 0.1) (M.unsafeWrite t i (t0 + clampv (angDiff (atan2 a2 a1) t0) (-5 * dt) (5 * dt)))
          ; unless bot (add ww i (v' * dt))
          ; if bot && d < 0.45 && w1 <= 0 then do
              { let { was = U.unsafeIndex (load s) i; (k, r1') = runRand (rndInt 4) r0 }
              ; M.unsafeWrite ld i (not was); M.unsafeWrite wt i 0.7; M.unsafeWrite go i ((g0 + 1 + k) `mod` 5); pure (if was then jb + 1 else jb, r1') }
            else if not bot && d < 0.7 then do
              { let { ((k, a), r1') = runRand ((,) <$> rndInt 4 <*> rnd) r0 }
              ; M.unsafeWrite go i ((g0 + 1 + k) `mod` 5); M.unsafeWrite am i (1.6 * (a - 0.5)); pure (jb, r1') }
            else pure (jb, r0) }) (jobs s, dice s) [0 .. n - 1]
      ; forM_ [1 .. 3 :: Int] (\_ -> do       -- 重なりをほどく
          { pairs (\i j -> do
              { ax <- M.unsafeRead x i; bx <- M.unsafeRead x j; ay <- M.unsafeRead y i; by <- M.unsafeRead y j
              ; let { dx = ax - bx; dy = ay - by; lim = if j < nP then 0.4 else if i < nP then 0.48 else 0.58; d2 = dx * dx + dy * dy }
              ; when (d2 < lim * lim) (do
                  { let { q = sqrt d2; d = if q > 0 then q else 1e-6; m = (lim - d) / 2 / d }
                  ; M.unsafeWrite x i (ax + dx * m); M.unsafeWrite y i (ay + dy * m); M.unsafeWrite x j (bx - dx * m); M.unsafeWrite y j (by - dy * m) }) })
          ; forM_ [0 .. n - 1] (\i -> do
              { ax <- M.unsafeRead x i; ay <- M.unsafeRead y i
              ; let (bx, by) = foldl' (\(a, b) (rx, ry, r) -> let { q0 = hyp (a - rx) (b - ry); q = if q0 > 0 then q0 else 1; big = r + 0.2 } in if q < big then (rx + (a - rx) / q * big, ry + (b - ry) / q * big) else (a, b)) (ax, ay) rocks
              ; M.unsafeWrite x i (clampv bx 0.25 (wide - 0.25)); M.unsafeWrite y i (clampv by 0.25 (deep - 0.25)) }) })
      ; x' <- U.unsafeFreeze x; y' <- U.unsafeFreeze y; wx' <- U.unsafeFreeze wx; wy' <- U.unsafeFreeze wy; t' <- U.unsafeFreeze t; ww' <- U.unsafeFreeze ww; wt' <- U.unsafeFreeze wt; am' <- U.unsafeFreeze am; go' <- U.unsafeFreeze go; ld' <- U.unsafeFreeze ld
      ; pure s { px = x', py = y', vx = wx', vy = wy', th = t', walk = ww', wait = wt', aim = am', goal = go', load = ld', time = time s + dt, jobs = jobs', dice = st } })
    pairs act = outer 0
      where
        outer i = if i >= n then pure () else inner i (i + 1)
        inner i j = if j >= n then outer (i + 1) else act i j >> inner i (j + 1)
    {-# INLINE pairs #-}

uneasy :: Sim -> Double                       -- 不快さの平均。速く動くロボットのほうが気になる
uneasy s = sumOf (map one [0 .. nP - 1]) / i2d nP
  where
    fast = [ (at px j, at py j, 0.5 + 0.5 * min 1 (hyp (at vx j) (at vy j) / 1.2)) | j <- [nP .. U.length (px s) - 1] ]
    at f i = f s U.! i
    one i = foldl' (\m (bx, by, g) -> let { x = at px i; y = at py i; dx = bx - x; dy = by - y } in if dx * dx + dy * dy < 25 then max m (discomfort x y (at th i) (frontFactor (hyp (at vx i) (at vy i))) bx by * g) else m) 0 fast

marksOf :: Sim -> (Double, Double)            -- （気持ちよさ, 1 分あたりの配達）
marksOf s = if time s > 0 then (1 - bad s / time s, i2d (jobs s) / time s * 60) else (1, 0)

-- ---- 足あとの絵：1 m = 40 画素の、すきとおった紙に重ねていく
dotsM, artW, artH :: Int
dotsM = 40
artW = 18 * dotsM
artH = 11 * dotsM

type Stamp = (Double, Double, Double, Double, Double, RGB, Double)     -- 中心、向き、長い半径、短い半径（m）、色、こさ 0〜255

noArt :: B.ByteString
noArt = B.replicate (artW * artH * 4) 0

press :: [Stamp] -> B.ByteString -> B.ByteString
press [] old = old
press ss old = BI.unsafeCreate (B.length old) (\p -> BU.unsafeUseAsCStringLen old (\(q, l) -> copyBytes p (castPtr q) l) >> forM_ ss (one p))
  where
    k = i2d dotsM
    one p (x, y, t, a, b, (r, g, bl), al) = forM_ [max 0 (floorI ((y - a) * k) - 1) .. min (artH - 1) (floorI ((y + a) * k) + 1)] (\j -> forM_ [max 0 (floorI ((x - a) * k) - 1) .. min (artW - 1) (floorI ((x + a) * k) + 1)] (\i -> do
      { let { dx = (i2d i + 0.5) / k - x; dy = (i2d j + 0.5) / k - y; u = (dx * cos t + dy * sin t) / a; v = (dy * cos t - dx * sin t) / b
            ; cover = clampv ((1 - hyp u v) * b * k + 0.5) 0 1; as = al / 255 * cover; o = (j * artW + i) * 4 }
      ; when (as > 0.004) (do
          { let get c = fmap (\w -> fromIntegral (w :: Word8)) (peekByteOff p (o + c)) :: IO Double
          ; ad <- fmap (/ 255) (get 3)
          ; let { ao = as + ad * (1 - as); put c z = pokeByteOff p (o + c) (fromIntegral (max 0 (min 255 (jsRound z))) :: Word8)
                ; mix c z = get c >>= \e -> put c ((d2 z * as + e * ad * (1 - as)) / ao); d2 = realToFrac }
          ; mix 0 r; mix 1 g; mix 2 bl; put 3 (ao * 255) }) }))

stepsOf :: Sim -> U.Vector Int -> ([Stamp], U.Vector Int)      -- 人は 0.55 m ごとに左右の足、ロボットは細い線
stepsOf s old = ([ foot i k | (i, k) <- ixs (U.toList new), k /= old U.! i ] ++ [ (px s U.! j, py s U.! j, 0, 0.065, 0.065, orng, 60) | j <- [nP .. U.length (px s) - 1], hyp (vx s U.! j) (vy s U.! j) > 0.05 ], new)
  where
    new = U.generate nP (\i -> floorI (walk s U.! i / 0.55))
    foot i k = let { sg = if odd k then 1 else -1; t = th s U.! i } in (px s U.! i - 0.09 * sg * sin t, py s U.! i + 0.09 * sg * cos t, t, 0.12, 0.05, gateCol (goal s U.! i), 90)

data World = World { rule :: !Rule, pick, seedN :: !Int, sim :: !Sim, clock, left :: !Double, art :: !B.ByteString, trod :: !(U.Vector Int), only :: !Bool, bench :: [Sim], held :: !Int, auto :: !Bool }

start15 :: World
start15 = fresh (World ruleM 1 1 (makeSim 1 ruleM) 0 0 noArt U.empty False (map (makeSim 77) rules) (-1) True) where ruleM = at' rules 1 (Rule 5 1 0.95)

fresh, own, zero :: World -> World
fresh w = w { sim = makeSim (seedN w) (rule w), left = 0, art = noArt, trod = U.replicate nP (-1) }
own w = zero w { pick = -1 }                  -- 自分で決めた設定
zero w = w { sim = (setBots (bots (rule w)) (sim w)) { time = 0, bad = 0, jobs = 0 } }

use :: Int -> World -> World
use i w = zero w { pick = i, rule = at' rules i (rule w) }

main :: IO ()
main = runSketch (sketch "119-15 The plaza" start15)
  { skBack = col conc
  , skStart = \_ -> printSelfTest selfTest >> pure start15
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "plaza" env (scene env w) >> pure w
      k -> pure (onEvent env ev k w) }

step :: Double -> World -> World
step dt w0 = go w2
  where
    t = clock w0 + dt
    w1 = w0 { clock = t, left = min (left w0 + dt) 0.1 }
    w2 = (if auto w1 && floorI (clock w0 / 18) /= floorI (t / 18) then use ((pick w1 + 1) `mod` 3) w1 else w1) { bench = lazyOne (zip rules (bench w1)) }
    lazyOne qs = case qs of                   -- 別に計算する 1 分ぶんを、1 コマに 24 きざみずつ
      [] -> []
      ((r, s) : rest) | time s < 60 -> let !s' = more (24 :: Int) r s in s' : map snd rest
                      | otherwise -> let !u = lazyOne rest in s : u
    more k r s = if k <= 0 || time s >= 60 then s else (let !s' = stepSim dtS r s in more (k - 1) r s')
    go w | left w < dtS = w
         | otherwise = let { !s = stepSim dtS (rule w) (sim w); (ss, new) = stepsOf s (trod w); u = w { sim = s, left = left w - dtS } } in go (if jsRound (time s * 60) `mod` 4 == 0 then u { art = press ss (art w), trod = new } else u)

layout :: Env -> (Box, View, Box)
layout env = ((30, 120, w, h), View (30 + (f2d w - wide * k) / 2) (120 + (f2d h - deep * k) / 2) k, (46 + w, 120, envW env - 76 - w, h))
  where { h = envH env - 166; w = min ((envW env - 60) * 0.72) (h * 18 / 11); k = min (f2d w / wide) (f2d h / deep) }

knobs :: Env -> [Knob]
knobs env = [Knob (x + 20) yy (w - 40) 0 10, Knob (x + 20) (yy + 44) (w - 40) 0.3 1.8, Knob (x + 20) (yy + 88) (w - 40) 0.5 2] where { (_, _, (x, y, w, h)) = layout env; yy = y + 180 + h * 0.32 }

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w
  | Just p <- clickOf env ev = case (chipHit names 30 80 p, knobAt (knobs env) p) of
      (Just c, _) -> use c m
      (_, Just i) -> drag p m { held = i }
      _ -> w
  | releaseOf ev = w { held = -1 }
  | motionOf ev = if held w >= 0 then drag (mouseP env) w else w
  | digitOf k >= 1 && digitOf k <= 3 = use (digitOf k - 1) m
  | otherwise = case k of
      Ch 'a' -> w { auto = not (auto w) }
      Ch 'r' -> start15 { bench = bench w }
      Ch 'p' -> w { only = not (only w) }
      Ch 'c' -> w { art = noArt }
      Ch 'n' -> fresh m { seedN = seedN w + 1 }
      ArrR -> own m { rule = r { bots = min 10 (bots r + 1) } }
      ArrL -> own m { rule = r { bots = max 0 (bots r - 1) } }
      ArrU -> own m { rule = r { spd = min 1.8 (spd r + 0.1) } }
      ArrD -> own m { rule = r { spd = max 0.3 (spd r - 0.1) } }
      Ch 'x' -> own m { rule = r { room = min 2 (room r + 0.1) } }
      Ch 'z' -> own m { rule = r { room = max 0.5 (room r - 0.1) } }
      _ -> w
  where
    m = w { auto = False }
    r = rule w
    drag p u = case drop (held u) (knobs env) of
      (q : _) -> let { v = knobValue q p; o = rule u } in own u { rule = case held u of { 0 -> o { bots = jsRound v }; 1 -> o { spd = v }; _ -> o { room = v } } }
      _ -> u

scene :: Env -> World -> Picture
scene env w = view env
  [ asaBg env
  , hudTitle env "The plaza" "1-3 setting   LEFT RIGHT robots   UP DOWN speed   Z X gap   P footprints only   C clear them   N another morning   A auto   R restart   S save"
  , drawChips names (pick w) 30 80, place b v w, side env p w
  , note env "Comfort is a value of the model. It is not a measurement of people's feelings"
  , autoBadge env (auto w), drawSelfTest env ]
  where (b, v, p) = layout env

place :: Box -> View -> World -> Picture
place b@(x0, y0, w0, h0) v w = clipB b 10 (
  [ boxA 255 (206, 212, 212) x0 y0 w0 h0, clipB fb 6 [floorTilesC (240, 239, 232) fb v]
  , Translate (mX v (wide / 2)) (mY v (deep / 2)) (Scale (mL v wide / i2f artW) (negate (mL v deep) / i2f artH) (Bitmap (rememberBitmap (bitmapDataOfByteString artW artH (BitmapFormat TopToBottom PxRGBA) (art w) False) (art w)))) ]
  ++ [ if y > 10 then boxA 255 c (mX v (x - 1.2)) (mY v 10.8) (mL v 2.4) (mL v 0.2) else boxA 255 c (mX v (if x < 1 then 0 else 17.8)) (mY v (y - 1.1)) (mL v 0.2) (mL v 2.2) | (i, (x, y)) <- ixs gates, let c = gateCol i ]
  ++ concat [ roundA 40 (52, 76, 108) 5 (mX v (x - 0.9) + 5) (mY v t + 4) (mL v 1.8) (mL v 0.65) : [ boxA 255 (if odd q then panelc else (236, 170, 120)) (mX v (x - 0.9 + 0.3 * i2d q)) (mY v t) (mL v 0.3 + 0.5) (mL v 0.65) | q <- [0 .. 5 :: Int] ] | (x, y) <- shops, let t = if y < 5 then 0 else 10.35 ]
  ++ concat [ [ dotA 255 (206, 210, 210) (mX v x) (mY v y) (mL v (2 * r)), dotA 255 (150, 200, 224) (mX v x) (mY v y) (mL v (1.6 * r)) ]
              ++ [ ringAt (d2f (200 * (1 - u))) 2 (255, 255, 255) (mX v x) (mY v y) (mL v (1.55 * r * u)) | i <- [0 .. 3 :: Int], let u = jsRem (clock w * 0.35 + i2d i / 4) 1 ] | (x, y, r) <- take 1 rocks ]
  ++ [ treeTop v x y 0.8 | (x, y, _) <- drop 1 rocks ]
  ++ (if only w then [] else
      [ personTop v (at px i) (at py i) (at th i) (gateCol (goal s U.! i)) (Just (at walk i * 5.5)) | i <- [0 .. nP - 1] ]
      ++ concat [ robotTop v (at px j) (at py j) (at th j) : [ roundA 255 (188, 142, 92) 2 (mX v (at px j - 0.12)) (mY v (at py j - 0.12)) (mL v 0.2) (mL v 0.2) | load s U.! j ] | j <- [nP .. U.length (px s) - 1] ]))
  where { fb = (mX v 0, mY v 0, mL v wide, mL v deep); s = sim w; at f i = f s U.! i }

side :: Env -> Box -> World -> Picture
side env (x, y, w, h) s = Pictures (
  [ sheet x y w h "Comfort and speed of work", plotAxes g "deliveries per minute" "comfort (value of the model)" [0, 10, 20, 30] [0.9, 0.95, 1] ]
  ++ [ linePA 130 1.5 dimc [ (gX g b, gY g a) | (a, b) <- ms ] | all ((>= 60) . time) (bench s) ]
  ++ concat [ [ dotA (if time q >= 60 then 255 else 110) sora (gX g b) (gY g a) 11, if b > 20 then say nm (gX g b - 8) (gY g a + 20) ink 14 R else say nm (gX g b + 10) (gY g a - 9) ink 14 L ] | (nm, q, (a, b)) <- zip3 names (bench s) ms, time q >= 8 ]
  ++ [ ringAt 255 3 orng (gX g work) (gY g calm) 17 | time (sim s) > 6 ]
  ++ [ dotA 255 sora (x + 22) (yy - 4) 10, say "one minute, computed apart" (x + 34) yy ink 14 L, ringAt 255 3 orng (x + 22) (yy + 17) 12
     , sayFit ("the plaza now" ++ (if time (sim s) > 6 then " (" ++ fmtN work 0 ++ " per min, " ++ fmtN calm 2 ++ ")" else " (measuring)")) (x + 34) (yy + 22) ink 14 L (w - 50) ]
  ++ [ drawKnob k (held s == i) v nm t | (i, (k, (v, nm, t))) <- ixs (zip (knobs env) [(i2d (bots r), "robots", show (bots r)), (spd r, "speed of the robots", fmtN (spd r) 1 ++ " m/s"), (room r, "gap kept from people", fmtN (room r) 2 ++ " m")]) ]
  ++ [ sayBox "P: with only the footprints, the plaza becomes a picture of the morning." (x + 16) (yy + 178) (w - 32) dimc | yy + 232 < y + h ])
  where
    g = G (x + 46) (y + 56) (w - 66) (h * 0.32) 0 32 0.88 1
    ms = map marksOf (bench s)
    (calm, work) = marksOf (sim s)
    r = rule s
    yy = gy g + gh g + 62

-- ---------- やってみよう ----------
-- 1. 1・2・3 で、だいだいの輪が、どこへ動く？
-- 2. 台数だけ、速さだけ、あける間だけ。どれが気持ちよさにいちばん効く？
-- 3. 配達を 1 分に 10 個にしたい。いちばん気持ちよい設定は？ 友だちの答えとくらべよう
-- 4. しばらく動かして P。N で別の朝にすると、足あとの絵はどう変わる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("人もロボットも、ふえたり消えたりしない", U.length (px a) == nP + 8 && U.length (px c) == nP + 4)
  , ("だれも重ならない（決めた間より 5 cm 以上は近づかない）", l0 > 0.35 && l1 > 0.43 && l2 > 0.53)
  , ("広場の外や、噴水の中に入らない", okA && okC)
  , ("仕事は「いそぐ」が、気持ちよさは「ひかえめ」が上", workA > workC && calmC > calmA)
  , ("気持ちよさは 0〜1 の中。ロボットがいなければ、ちょうど 1", calmA > 0 && calmA < 1 && (let (s, _, _) = run (Rule 0 1 1) 5 2 in fst (marksOf s) == 1))
  , ("同じ種なら同じ広場", print' (run (nth 1) 8 3) == print' (run (nth 1) 8 3))
  , ("決めた速さより速いロボットはいない", and [ hyp (vx a U.! j) (vy a U.! j) <= spd (nth 0) + 1e-9 | j <- [nP .. nP + 7] ]) ]
  where
    nth i = at' rules i (Rule 0 1 1)
    (a, okA, lowA) = run (nth 0) 5 24
    (c, okC, lowC) = run (nth 2) 5 24
    (l0, l1, l2) = least lowA lowC
    ((calmA, workA), (calmC, workC)) = (marksOf a, marksOf c)
    print' (s, _, _) = hash6 (U.toList (U.take nP (px s)) ++ U.toList (U.drop nP (py s)))
    least (p, q, r) (p', q', r') = (min p p', min q q', min r r')
    run :: Rule -> Int -> Int -> (Sim, Bool, (Double, Double, Double))
    run r seed sec = go (0 :: Int) (makeSim seed r) True (9, 9, 9)
      where
        go k s ok low
          | k >= sec * 60 = (s, ok, low)
          | k `mod` 30 /= 0 = go (k + 1) s' ok low
          | otherwise = let { !ok' = ok && inside s'; !low' = foldl' gap low [ (i, j) | i <- [0 .. U.length (px s') - 1], j <- [0 .. i - 1] ] } in go (k + 1) s' ok' low'
          where
            !s' = stepSim dtS r s
            gap (p, q, u) (i, j) = let !d = hyp (px s' U.! i - px s' U.! j) (py s' U.! i - py s' U.! j) in if i < nP then (min p d, q, u) else if j < nP then (p, min q d, u) else (p, q, min u d)
        inside s = and [ x > 0.2 && x < wide - 0.2 && y > 0.2 && y < deep - 0.2 && and [ hyp (x - rx) (y - ry) >= q + 0.1 | (rx, ry, q) <- rocks ] | (x, y) <- zip (U.toList (px s)) (U.toList (py s)) ]

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（朝の駅前：うすいコンクリート、洗った空、だいだいのロボット、街路樹）
type RGB = (Float, Float, Float)

conc, skyw, panelc, ink, dimc, linec, orng, ornd, leaf, leafd, sora, sorad, ume, umed, yama, okc, badc :: RGB
conc = (230, 230, 224)                        -- 広場の床
skyw = (196, 222, 240)                        -- 朝の空
panelc = (252, 252, 249)                      -- 白い板
ink = (38, 50, 66)                            -- 文字
dimc = (88, 98, 108)                          -- 小さい文字
linec = (207, 211, 208)
orng = (238, 110, 30)                         -- ロボットのだいだいと、文字用のこいだいだい
ornd = (178, 72, 8)
leaf = (92, 150, 90)
leafd = (48, 104, 58)
sora = (66, 128, 182)
sorad = (36, 92, 148)
ume = (198, 74, 112)
umed = (160, 40, 80)
yama = (230, 176, 50)
okc = (30, 108, 66)
badc = (180, 32, 40)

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

box, cardBox :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の、角のまるいパネル
box x y w h = Pictures [roundA 255 (244, 246, 244) 6 x y w h, Color (col linec) (poly (roundPts 6 x y w h))]
cardBox x y w h = panelR 14 x y w h

panelR :: Float -> Float -> Float -> Float -> Float -> Picture
panelR r x y w h = Pictures [Color (col panelc) (Polygon ps), Color (col linec) (poly ps)]
  where ps = roundPts r x y w h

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

-- 朝の広場：左上から空の色がうすくかかる（ふつうの大きさのときは 1 回だけ作って使いまわす）
asaBg :: Env -> Picture
asaBg env = if envW env == 1280 && envH env == 800 then asa1280 else asaOf (envW env) (envH env)

asa1280 :: Picture
asa1280 = asaOf 1280 800

asaOf :: Float -> Float -> Picture
asaOf w h = gradPoly 72 (0, 0) (w * 0.5, h * 0.8) (\t -> col (mixCol skyw conc t)) [(0, 0), (w, 0), (w, h), (0, h)]

-- 左上の見出し（駅の案内板のように）と、操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ dotA 255 orng 38 31 18, dotA 255 panelc 38 31 8, say t 56 39 ink 20 L, sayFit s 30 66 dimc 14 L (envW env - 60) ]

note :: Env -> String -> Picture              -- 左下の 1 行
note env s = sayFit s 30 (envH env - 14) dimc 14 L (envW env - 450)

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 222) (envH env - 14) (if on then ornd else dimc) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> Picture     -- 1 枚の白い板（最後は見出し）
sheet x y w h ttl = sheetW x y w h ttl (w - 28)

sheetW :: Float -> Float -> Float -> Float -> String -> Float -> Picture     -- 見出しの幅も決める
sheetW x y w h ttl tw = Pictures
  [ roundA 34 (60, 80, 100) 10 (x + 3) (y + 4) w h, roundA 255 panelc 10 x y w h
  , if null ttl then Blank else sayFit ttl (x + 16) (y + 25) ink 15 L tw ]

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
drawChips items sel x y = Pictures [ Pictures [ roundA 255 (if i == sel then ink else panelc) 14 l t w h, say (show (i + 1) ++ " " ++ s) (l + 12) (t + 19) (if i == sel then panelc else ink) 14 L ] | (i, (s, (l, t, w, h))) <- ixs (zip items (chipBoxes items x y)) ]

chipHit :: [String] -> Float -> Float -> (Float, Float) -> Maybe Int     -- クリックした札
chipHit items x y p = listToMaybe [ i | (i, b) <- ixs (chipBoxes items x y), inBox p b ]
-- ---- 横のつまみ。(kx, ky) = 線の左はし
data Knob = Knob { kx, ky, kw :: !Float, kLo, kHi :: !Double }

drawKnob :: Knob -> Bool -> Double -> String -> String -> Picture        -- つかんでいるか、値、名前、値の文字
drawKnob k hold v nm shown = Pictures
  [ sayFit nm (kx k) (ky k - 13) dimc 14 L (kw k - textW shown 14 - 8), say shown (kx k + kw k) (ky k - 13) ink 14 R
  , capSeg 255 5 linec (kx k) (ky k) (kx k + kw k) (ky k), capSeg 255 5 sora (kx k) (ky k) x (ky k), dotA 255 (if hold then orng else sora) x (ky k) 16 ]
  where x = kx k + kw k * d2f (clampv ((v - kLo k) / (kHi k - kLo k)) 0 1)

knobHit :: Knob -> (Float, Float) -> Bool
knobHit k (mx, my) = mx > kx k - 10 && mx < kx k + kw k + 10 && abs (my - ky k) < 12

knobValue :: Knob -> (Float, Float) -> Double
knobValue k (mx, _) = kLo k + (kHi k - kLo k) * clampv (f2d ((mx - kx k) / kw k)) 0 1

knobAt :: [Knob] -> (Float, Float) -> Maybe Int      -- つかんだつまみの番号
knobAt ks p = listToMaybe (reverse [ i | (i, k) <- ixs ks, knobHit k p ])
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
-- ---- 広場を上から見る：(oX, oY) = 広場の原点が画面のどこか、oK = 1 m が何ピクセルか
data View = View { oX, oY, oK :: !Double }

mX, mY :: View -> Double -> Float             -- 広場（m）→ 画面
mX v x = d2f (oX v + x * oK v)
mY v y = d2f (oY v + y * oK v)

unX, unY :: View -> Float -> Double           -- 画面 → 広場（m）
unX v sx = (f2d sx - oX v) / oK v
unY v sy = (f2d sy - oY v) / oK v

mL :: View -> Double -> Float                 -- 長さ（m）→ ピクセル
mL v r = d2f (r * oK v)

fitView :: Box -> Double -> Double -> View    -- 広さ wm × hm メートルを、窓にちょうど入れる
fitView (x, y, w, h) wm hm = View (f2d x + (f2d w - wm * k) / 2) (f2d y + (f2d h - hm * k) / 2) k
  where k = min (f2d w / wm) (f2d h / hm)

clipB :: Box -> Float -> [Picture] -> Picture -- 絵を、窓の中だけに
clipB (x, y, w, h) r = clipBox x y w h r

floorTiles :: Box -> View -> Picture          -- 1 m ごとの敷石
floorTiles = floorTilesC (238, 238, 232)

floorTilesC :: RGB -> Box -> View -> Picture
floorTilesC c (x, y, w, h) v = Pictures (
  boxA 255 c x y w h
  : [ ln [(p, y), (p, y + h)] | i <- [ceiling (unX v x) .. ceiling (unX v (x + w)) - 1 :: Int], let p = mX v (i2d i) ]
  ++ [ ln [(x, p), (x + w, p)] | j <- [ceiling (unY v y) .. ceiling (unY v (y + h)) - 1 :: Int], let p = mY v (i2d j) ])
  where ln = Color (colA 41 (120, 130, 135)) . Line

-- ---- 絵の道具：人・ロボット・木（上から見た形）。th = 向き（ラジアン）
fukuOf :: Int -> RGB                          -- 服の色（色に意味はない）
fukuOf i = at' [(92, 126, 160), (150, 120, 160), (196, 150, 96), (108, 150, 134), (172, 108, 104), (120, 128, 140), (206, 180, 110), (88, 110, 118)] (i `mod` 8) ink

dropShade :: View -> Double -> Double -> Double -> Picture     -- 朝の長い影
dropShade v x y r = Color (colA 43 (52, 76, 108)) (Polygon ([ (a + q * cos t, b + q * sin t) | k <- [0 .. 6 :: Int], let t = th + pi / 2 + pi * i2f k / 6 ] ++ [ (a + dx + q * cos t, b + dy + q * sin t) | k <- [0 .. 6 :: Int], let t = th - pi / 2 + pi * i2f k / 6 ]))
  where { a = mX v x; b = mY v y; q = mL v (r * 0.85); dx = mL v (r * 2.6); dy = mL v (r * 1.7); th = atan2 dy dx }

personTop :: View -> Double -> Double -> Double -> RGB -> Maybe Double -> Picture    -- 人：足・肩・頭。明るい三角が前。最後は歩みの位相
personTop v x y th c gait = Pictures [dropShade v x y 0.17, personBody v x y th c gait]

personBody :: View -> Double -> Double -> Double -> RGB -> Maybe Double -> Picture   -- 影なし
personBody v x y th c gait = turnAt (mX v x) (mY v y) th (
  concat [ [ell 255 foot q (-0.09 * k) (0.24 * k) (0.1 * k), ell 255 foot (-q) (0.09 * k) (0.24 * k) (0.1 * k)] | Just g <- [gait], let q = d2f (sin g) * 0.13 * k ]
  ++ [ ell 255 c 0 0 (0.27 * k) (0.5 * k), ell 255 (74, 62, 58) (0.01 * k) 0 (0.23 * k) (0.22 * k), polyA 255 (255, 240, 214) [(0.2 * k, 0), (0.09 * k, -0.06 * k), (0.09 * k, 0.06 * k)] ])
  where { k = d2f (oK v); foot = (70, 76, 86) }

robotTop :: View -> Double -> Double -> Double -> Picture      -- ロボット：まるい体と、前の 2 つの灯り
robotTop v x y th = robotLit v x y th 1 1

robotLit :: View -> Double -> Double -> Double -> Double -> Double -> Picture        -- 灯りの明るさ 0〜1 と、大きさの倍率つき
robotLit v x y th lit sz = Pictures [ dropShade v x y (0.24 * sz), turnAt (mX v x) (mY v y) th
  [ roundA 255 (60, 66, 76) (0.05 * k) (-0.14 * k) (-0.31 * k) (0.28 * k) (0.62 * k), dotA 255 orng 0 0 (0.56 * k), dotA 255 (255, 246, 232) (-0.03 * k) 0 (0.36 * k)
  , roundA 255 ink (0.05 * k) (0.06 * k) (-0.15 * k) (0.12 * k) (0.3 * k), dotA 255 eye (0.12 * k) (-0.075 * k) (0.07 * k), dotA 255 eye (0.12 * k) (0.075 * k) (0.07 * k) ] ]
  where { k = d2f (oK v * sz); eye = mixCol (120, 160, 170) (150, 240, 255) lit }

treeTop :: View -> Double -> Double -> Double -> Picture       -- 街路樹
treeTop v x y r = Pictures (dropShade v x y (r * 0.6)
  : [ ell 225 (mixCol leaf (if odd i then (150, 188, 110) else leafd) 0.35) (mX v (x + q * cos a)) (mY v (y + q * sin a)) (mL v (r * 1.05)) (mL v r)
    | i <- [0 .. 8 :: Int], let { a = i2d i * 2.4 + x * 3; q = r * (0.25 + 0.5 * jsRem (i2d i * 0.37 + y) 1) } ])

benchTop :: View -> Double -> Double -> Double -> Double -> Picture
benchTop v x y w h = Pictures [ roundA 40 (52, 76, 108) 4 (a + 5) (b + 4) p q, roundA 255 (188, 152, 108) 4 a b p q, if w > h then ln a (b + q / 2) (a + p) (b + q / 2) else ln (a + p / 2) b (a + p / 2) (b + q) ]
  where { a = mX v x; b = mY v y; p = mL v w; q = mL v h; ln = seg 255 1 (150, 116, 78) }

sayTag :: Box -> String -> Float -> Float -> RGB -> Picture    -- ふきだしの札。(x, y) = 下のまん中。窓からはみ出さないように寄せる
sayTag (bx, _, bw, _) s x y c = Pictures [ roundA 255 panelc 12 (cx - w / 2) (y - 30) w 24, polyA 255 panelc [(cx - 5, y - 7), (cx + 5, y - 7), (cx, y)], say s cx (y - 13) c 14 C ]
  where { w = textW s 14 + 18; cx = max (bx + w / 2 + 3) (min (bx + bw - w / 2 - 3) x) }

arrowTo :: Float -> Float -> Float -> Float -> RGB -> Float -> Float -> Picture      -- 矢印（太さ、先の大きさ）
arrowTo x1 y1 x2 y2 c wt s0
  | l < 1 = Blank
  | otherwise = Pictures [ seg 255 (max 1.3 wt) c x1 y1 (x2 - ux * s * 0.8) (y2 - uy * s * 0.8), polyA 255 c [(x2, y2), (x2 - ux * s - uy * s * 0.5, y2 - uy * s + ux * s * 0.5), (x2 - ux * s + uy * s * 0.5, y2 - uy * s - ux * s * 0.5)] ]
  where { l = sqrt ((x2 - x1) * (x2 - x1) + (y2 - y1) * (y2 - y1)); ux = (x2 - x1) / l; uy = (y2 - y1) / l; s = min s0 l }

dashRing :: Float -> Float -> RGB -> Float -> Float -> Float -> Picture              -- 点線の円（透明度、太さ、色、中心、直径）
dashRing a wt c x y d = dashArc a wt c x y d 0 (2 * pi)

dashArc :: Float -> Float -> RGB -> Float -> Float -> Float -> Double -> Double -> Picture
dashArc a wt c x y d t0 t1 = Pictures [ linePA a wt c [ (x + d / 2 * d2f (cos t), y + d / 2 * d2f (sin t)) | q <- [0, 0.27, 0.55 :: Double], let t = t0 + (i2d i + q) * h ] | i <- [0 .. n - 1] ]
  where { n = max 3 (min 90 (jsRound (f2d d / 2 * abs (t1 - t0) / 12))); h = (t1 - t0) / i2d n }
angDiff :: Double -> Double -> Double         -- 向きの差（−π〜π）
angDiff a b = if d > pi then d - 2 * pi else if d <= -pi then d + 2 * pi else d
  where d = jsRem (a - b) (2 * pi)

hyp :: Double -> Double -> Double             -- 直角三角形の、斜めの長さ
hyp x y = sqrt (x * x + y * y)

-- 割った余り。符号は割られる数にそろう（p5.js の % と同じ。C の fmod を使う）
foreign import ccall unsafe "math.h fmod" cFmod :: Double -> Double -> Double

jsRem :: Double -> Double -> Double
jsRem = cFmod
-- ---- 不快さの地図（この教材で決めた模型）：人の前だけ ff 倍に長い、たまご形の山。人の場所で 1、遠くで 0
sig0 :: Double                                -- ★ 横と後ろの広がり（m）
sig0 = 0.55

discomfort :: Double -> Double -> Double -> Double -> Double -> Double -> Double   -- 人の場所、向き、前の長さ、しらべる場所
discomfort px py th ff x y = exp (-0.5 * (u * u / (su * su) + w * w / (sig0 * sig0)))
  where { dx = x - px; dy = y - py; c = cos th; s = sin th; u = dx * c + dy * s; w = dy * c - dx * s; su = if u > 0 then sig0 * ff else sig0 }

heatCol :: Double -> (Double, Double, Double, Double)          -- 不快さ 0〜1 の色（うすい桃 → 梅）
heatCol u0 = if u < 0.5 then (244 - 20 * u, 190 - 90 * u, 150 + 10 * u, 300 * u) else (244 - 60 * u, 178 - 130 * (u - 0.1), 160 - 40 * u, 130 + 80 * u)
  where u = clampv u0 0 1
frontFactor :: Double -> Double               -- 速く歩く人ほど、前が長い
frontFactor spd = 1.6 + 0.7 * max 0 spd
-- ---- 人の流れの力（円形にした簡単な形）：行きたい速さへもどる力 (v0·e − v)/τ と、近い人から押される力 A·exp((r − d)/B)
tau0, pushA, pushB :: Double                  -- ★ もどる時間 τ（秒）、押す強さ A（m/s²）と、とどく長さ B（m）。A と B は、この教材で決めた数
tau0 = 0.5
pushA = 2.0
pushB = 0.4

pairPush :: Double -> Double -> Double -> Double -> Double -> (Double, Double)     -- a が b から受ける力。入れかえると、ちょうど逆向き
pairPush ax ay bx by r = if d < 1e-6 then (pushA * exp (r / pushB), 0) else (f * dx / d, f * dy / d)
  where { dx = ax - bx; dy = ay - by; d = hyp dx dy; f = pushA * exp ((r - d) / pushB) }
type P2 = (Double, Double)

alongPts :: [P2] -> Double -> (Double, Double, Double)         -- 折れ線にそって s 進んだ所（場所と向き）
alongPts pts s0 = case pts of
  [] -> (0, 0, 0)
  [(x, y)] -> (x, y, 0)
  _ -> go (zip pts (drop 1 pts)) s0
  where
    go ((((ax, ay)), (bx, by)) : r) s
      | s <= l || null r = let u = if l > 0 then clampv (s / l) 0 1 else 1 in (ax + (bx - ax) * u, ay + (by - ay) * u, atan2 (by - ay) (bx - ax))
      | otherwise = go r (s - l)
      where l = hyp (bx - ax) (by - ay)
    go [] _ = (0, 0, 0)

lenPts :: [P2] -> Double                      -- 折れ線の長さ
lenPts pts = sumOf (zipWith (\(ax, ay) (bx, by) -> hyp (bx - ax) (by - ay)) pts (drop 1 pts))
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
