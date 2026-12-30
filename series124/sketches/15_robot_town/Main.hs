-- ============================================
-- 15 ロボットのいる町 ─ 24 軒の町に、ロボットがやってきた。1 年を早回しで見よう。使っている家、休んでいる家、まだの家。
-- つまみは 4 つ：正直に伝える（失敗しても、信頼がへりにくい）・新しいふるまい（あきを防ぐ。多すぎると覚え直し）・ひとりずつ合わせる（少ないグループの外れをへらす）・決まり（こわい思いをへらす。きつすぎると手間）。
-- このブロックの 6 回をまとめた町。家の色と音は、オルゴールのように左から右へ：使っている家だけが鳴る。町の動き方は、この教材で決めた模型。
-- 1〜4 つまみをえらぶ　← → 動かす（ドラッグでも）　5〜7 できあいの町　N 別の町　F 早送り　Q 音　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at, arc)
import qualified Art as A
import Art.Runtime (isTestMode)
import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (SomeException, try)
import Control.Monad (foldM, forM_, unless, when)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

data Dials = Dials { honest, fresh, fit, ruled :: !Double }     -- 正直に伝える、新しいふるまい、ひとりずつ合わせる、決まり

dialNames :: [String]
dialNames = ["Honest talk", "New behaviours", "Fit each person", "Rules"]

ready :: [(String, Dials)]                    -- ★ できあいの町：置いただけの町、決まりだらけの町、話し合う町
ready = [("Just placed", Dials 0.1 0 0 0), ("All rules", Dials 0.6 0.2 0.3 1), ("Talking town", Dials 0.8 0.5 0.8 0.6)]

readyOf :: Int -> Dials
readyOf i = snd (at' ready i ("", Dials 0.5 0.5 0.5 0.5))

sideN :: [Int]                                -- ★ グループ A・B・C の家の数
sideN = [14, 7, 3]

missOf :: Int -> Double                       -- ★ 合わせないときの外れ（グループごと）
missOf g = if g == 0 then 0.05 else if g == 1 then 0.16 else 0.32

yearN, houseN :: Int                          -- 1 年の日数、家の数
yearN = 364
houseN = 24

song :: [Double]                              -- 五音の音階（Hz）
song = [196.0, 220.0, 261.6, 293.7, 329.6, 392.0, 440.0, 523.3]

nextTo :: V.Vector [Int]                      -- となりの家（左右上下）
nextTo = V.generate houseN (\i -> filter (>= 0) [if i `mod` 8 > 0 then i - 1 else -1, if i `mod` 8 < 7 then i + 1 else -1, i - 8, if i + 8 < houseN then i + 8 else -1])

-- ---- 町の模型（1 日ずつ）。st：0 まだ、1 使う、2 休む
data House = House { hg, st :: !Int, trust, habit, nov, like, wishes :: !Double, failed :: !Bool }
data Town = Town { today :: !Int, homes :: !(V.Vector House), oops :: !Int, hist :: ![(Int, Int, Int)], bad :: ![Int], trng :: !Rng }     -- hist（まだ、使う、休む）と bad は、新しい日が先

beginTown :: Int -> Town
beginTown seed = Town 0 hs 0 [countOf hs] [] g
  where
    gs0 = U.fromList (concat [ replicate n k | (k, n) <- ixs sideN ])
    (hs, g) = runRand (do
      gs <- foldM (\v i -> do { j <- rndInt (i + 1); pure (v U.// [(i, v U.! j), (j, v U.! i)]) }) gs0 [houseN - 1, houseN - 2 .. 1]
      fmap V.fromList (mapM (\k -> fmap (\z -> House k 0 0.5 0 1 (0.08 * z) 0.5 False) randn) (U.toList gs))) (rngOf (15000 + seed))

countOf :: V.Vector House -> (Int, Int, Int)
countOf = V.foldl' (\(!a, !b, !c) h -> case st h of { 0 -> (a + 1, b, c); 1 -> (a, b + 1, c); _ -> (a, b, c + 1) }) (0, 0, 0)

wishOf :: House -> Dials -> Double -> Double  -- 使いたさ 0〜1。next = 使っている、となりの家の数
wishOf a s next = clampv (0.12 + 0.36 * trust a + 0.34 * habit a + 0.3 * nov a - 0.9 * miss - 0.2 * ruled s * ruled s + 0.06 * next + like a) 0 1
  where miss = missOf (hg a) * (1 - 0.8 * fit s)

nextDay :: Dials -> Town -> Town
nextDay s t0
  | today t0 >= yearN = t0
  | otherwise = t0 { today = d, homes = hs, oops = oops t0 + (if scare then 1 else 0), bad = if scare then d : bad t0 else bad t0, hist = countOf hs : hist t0, trng = g }
  where
    d = today t0 + 1
    using = V.length (V.filter ((== 1) . st) (homes t0))
    ((scare, hs), g) = runRand (do
      c <- if using > 0 then fmap (< 0.004 * i2d using * (1 - 0.85 * ruled s)) rnd else pure False       -- 町で、だれかがこわい思いをした日
      v <- live c 0 (U.convert (V.map st (homes t0))) []
      pure (c, V.fromList v)) (trng t0)
    live :: Bool -> Int -> U.Vector Int -> [House] -> Rand [House]
    live c i sts done
      | i >= houseN = pure (reverse done)
      | otherwise = do { !h <- one c i sts (homes t0 V.! i); live c (i + 1) (if sts U.! i == st h then sts else sts U.// [(i, st h)]) (h : done) }       -- 前の家の変わったようすも、すぐ見える
    one c i sts a0 = do
      let { near' = i2d (length (filter (\j -> sts U.! j == 1) (nextTo V.! i))); miss = missOf (hg a0) * (1 - 0.8 * fit s); good = 1 - miss; tr = if c then trust a0 * 0.94 else trust a0 }
      a1 <- if st a0 == 1
        then do
          ok <- fmap (< good) rnd
          let { ha = habit a0 + 0.02 * (1 - 0.6 * ruled s) * (1 - miss * 2) * (1 - habit a0); no = nov a0 * exp (-1 / 25); new = d `mod` 42 == i `mod` 42 && fresh s > 0 }
          pure a0 { failed = not ok, trust = tr + (if ok then 0.03 * (good - tr) + 0.004 * (1 - tr) else -0.16 * (1 - 0.8 * honest s) * tr), habit = if new then ha * (1 - 0.25 * fresh s * fresh s) else ha, nov = if new then min 1 (no + 0.7 * fresh s) else no }
        else pure a0 { failed = False, habit = habit a0 * 0.99, nov = min 1 (nov a0 + 0.002), trust = tr + 0.004 * (0.5 - tr) }
      let { a2 = a1 { trust = clampv (trust a1) 0 1, habit = clampv (habit a1) 0 1, nov = clampv (nov a1) 0 1 }; w = wishOf a2 s near' }
      u <- rnd
      let s' | st a2 == 1 = if u < 0.09 / (1 + exp ((w - 0.4) / 0.05)) then 2 else 1
             | u < (if st a2 /= 0 then 0.035 else 0.012 + 0.012 * near') / (1 + exp ((0.5 - w) / 0.05)) = 1
             | otherwise = st a2
      pure a2 { wishes = w, st = s' }

yearOf :: Int -> Dials -> Town
yearOf seed s = go (beginTown seed)
  where go !t = if today t >= yearN then t else go (nextDay s t)

shareOf :: Maybe Int -> Town -> Double        -- 使っている家の割合（グループだけ、または全部）
shareOf g t = let a = filter (\h -> maybe True (== hg h) g) (V.toList (homes t)) in i2d (length (filter ((== 1) . st) a)) / i2d (max 1 (length a))

data Scan = Scan { sn, sOops :: !Int, sUse, sC :: !Double }
data World = World { dials :: !Dials, sel, seed0, col0 :: !Int, town :: !Town, days, clock, beat :: !Double, fast :: !Bool, glow :: !(U.Vector Double), scan :: ![Scan], held :: !(Maybe Int), com :: !Com }

start15 :: World
start15 = World (readyOf 0) 0 1 0 (beginTown 1) 0 0 0 False (U.replicate houseN 0) (map (const (Scan 0 0 0 0)) ready) Nothing com0

open :: World -> World
open w = w { town = beginTown (seed0 w), days = 0 }

main :: IO ()
main = runSketch (sketch "124-15 A town with robots" start15)
  { skBack = col sky
  , skStart = \_ -> printSelfTest selfTest >> pure start15
  , skStep = \_ dt w -> let (w', ns) = step (frameDt dt) w in w' `seq` (playChime (com w') ns >> pure w')
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "robot-town" env (scene env w) >> pure w
      k -> do
        let w' = handle env ev k w
        wakeSound (com w) (com w')
        pure w' }

handle :: Env -> Event -> Btn -> World -> World
handle env ev k w
  | Just p <- clickOf env ev = let v = if cOn (com w) then w else w { com = toggleSound (com w) } in maybe v (\i -> turnTo i (knobValue (at' ks i k0) p) (manual v) { sel = i, held = Just i }) (knobAt ks p)
  | Just i <- held w, EventMotion q <- ev = turnTo i (knobValue (at' ks i k0) (mouseXY env q)) w
  | releaseOf ev = w { held = Nothing }
  | otherwise = onKey k w
  where { ks = knobsOf (sideBox env); k0 = Knob 0 0 1 0 1 }

manual :: World -> World
manual w = w { com = (com w) { cAuto = False } }

turnTo :: Int -> Double -> World -> World     -- つまみを動かす（0.1 きざみ）
turnTo i v0 w = w { dials = case i of { 0 -> s { honest = v }; 1 -> s { fresh = v }; 2 -> s { fit = v }; _ -> s { ruled = v } } }
  where { s = dials w; v = i2d (jsRound (clampv v0 0 1 * 10)) / 10 }

dialList :: Dials -> [Double]
dialList s = [honest s, fresh s, fit s, ruled s]

step :: Double -> World -> (World, [(Double, Double)])    -- 次のコマと、鳴らす音（高さ、大きさ）
step dt w0 = (w4 { glow = U.map (\v -> max 0 (v - dt * 2)) (glow w4) }, notes)
  where
    t = clock w0 + dt
    c = floorI (t / 20) `mod` 3
    r = readyOf c
    w1 = (if cAuto (com w0) && (honest r /= honest (dials w0) || ruled r /= ruled (dials w0)) then open w0 { dials = r } else w0) { clock = t }
    w2 = run w1 { days = days w1 + dt * (if fast w1 then 90 else 20) }
    run w = if days w < 1 then w else let !q = nextDay (dials w) (town w) in run w { days = days w - 1, town = q }
    i0 = argMax (map (negate . i2d . sn) (scan w2))
    add q = let !y = yearOf (700 + sn q) (readyOf i0) in Scan (sn q + 1) (sOops q + oops y) (sUse q + shareOf Nothing y) (sC q + shareOf (Just 2) y)
    w3 = if sn (at' (scan w2) i0 (Scan 60 0 0 0)) < 60 then let { q = modifyAt i0 add (scan w2); !_ = foldl' (\n a -> n + sn a) 0 q } in w2 { scan = q } else w2
    ring = beat w3 + dt > 0.36
    k = (col0 w3 + 1) `mod` 8
    on = [ (j * 8 + k, (at' song ((k * 2 + j * 3) `mod` 8) 220 * at' [2, 1, 0.5] j 1, 0.16 + 0.1 * habit h)) | ring, j <- [0 .. 2], let h = homes (town w3) V.! (j * 8 + k), st h == 1 ]
    notes = map snd on
    w4 = if ring then w3 { beat = 0, col0 = k, glow = glow w3 U.// [ (i, 1) | (i, _) <- on ] } else w3 { beat = beat w3 + dt }

chime :: [(Double, Double)] -> U.Vector Double            -- オルゴールの 1 拍：三角波が、だんだん消える（同時の音はまぜる）
chime ns = U.generate (floorI (22050 * 0.95)) (\i -> let t = i2d i / 22050 in 0.6 * sumOf [ env t v * tri (t * f) | (f, v) <- ns ])
  where
    env t v0 = let v = min 0.3 v0 in if t < 0.012 then v * t / 0.012 else v * (0.0008 / v) ** ((t - 0.012) / 0.888)
    tri p = let q = p - i2d (floorI p) in if q < 0.25 then 4 * q else if q < 0.75 then 2 - 4 * q else 4 * q - 4

playChime :: Com -> [(Double, Double)] -> IO ()           -- 音が入っているときだけ鳴らす（自動テスト中は何もしない）
playChime c ns = when (cOn c && not (null ns)) (let v = chime ns in playEars (v, v) 22050)

onKey :: Btn -> World -> World
onKey k w = case k of
  Ch 'q' -> w { com = toggleSound (com w) }
  Ch 'a' -> let c = com w in w { com = c { cAuto = not (cAuto c) } }
  Ch 'r' -> start15 { com = (com w) { cAuto = True } }
  ArrR -> turnTo (sel w) (at' (dialList (dials w)) (sel w) 0 + 0.1) m
  ArrL -> turnTo (sel w) (at' (dialList (dials w)) (sel w) 0 - 0.1) m
  Ch 'n' -> open m { seed0 = seed0 w + 1 }
  Ch 'f' -> m { fast = not (fast w) }
  _ | digitOf k >= 1 && digitOf k <= 4 -> m { sel = digitOf k - 1 }
    | digitOf k >= 5 && digitOf k <= 7 -> open m { dials = readyOf (digitOf k - 5) }
    | otherwise -> w
  where m = manual w

-- ---- 画面
sideBox :: Env -> Box
sideBox env = (48 + lw, 84, wd - lw - 18, envH env - 124)
  where { wd = envW env - 60; lw = wd * 0.62 }

knobsOf :: Box -> [Knob]
knobsOf (x, y, w, _) = [ Knob (x + 22) (y + 66 + i2f i * 48) (w - 44) 0 1 | i <- [0 .. 3] ]

scene :: Env -> World -> Picture
scene env w = view env
  [ townBg env, hudTitle env "A town with robots" "1-4 choose a dial   LEFT RIGHT turn it (or drag)   5-7 ready-made towns   N other town   F fast   Q sound   A auto   R restart   S save"
  , townMap env (30, 84, (envW env - 60) * 0.62, envH env - 124) w, side (sideBox env) w, soundBadge env (com w), autoBadge env (cAuto (com w)), drawSelfTest env ]

townMap :: Env -> Box -> World -> Picture     -- 丘の町。季節で、空と木の色がかわる
townMap env (x, y, w, h) st0 = Pictures (
  [ sheet x y w h "", clipBox (x + 8) (y + 8) (w - 16) (h - 16) 8 (
      [ boxA 255 skyC x y w h, dotA 150 kara (x + w * (0.1 + 0.8 * i2f (d `mod` 91) / 91)) (y + 70 - 26 * sin (pi * i2f (d `mod` 91) / 91)) 44 ] ++ concatMap row [0 .. 2]) ]
  ++ [ Pictures [ robotSide (bx + v * 7) (by' - 4 * d2f gl) (rh * 0.36) (if v > 0 then 1 else -1) (0.4 + 0.6 * gl), if failed m && i `mod` 3 == 0 then say "?" (bx + v * 7 + rh * 0.36 * 0.34) (by' - rh * 0.36 * 0.9) rend 15 C else Blank ]
     | (i, m) <- hs, st m == 1, let { bx = x + 34 + i2f (i `mod` 8) * cw + cw * 0.72; by' = lineY (i `div` 8) + 8; v = d2f (sin (clock st0 * 0.8 + i2d i * 2)); gl = glow st0 U.! i } ]
  ++ [ if hot then sayTag env "A scary moment in the street" (x + w / 2) (y + 108) badc else Blank, say (at' ["Spring", "Summer", "Autumn", "Winter"] a "" ++ "   day " ++ show d) (x + 24) (y + 38) ink 19 L, say "roofs: blue A 14, mustard B 7, brick C 3" (x + w - 22) (y + 36) ink 14 R
     , roundA 225 panelc 10 (x + 18) (y + h - 44) (w - 36) 28, sayFit ("using " ++ show c1 ++ "   resting " ++ show c2 ++ "   not yet " ++ show c0 ++ "   scary days " ++ show (oops t) ++ (if d >= yearN then "   One year is over (N: other town)" else "")) (x + 30) (y + h - 25) ink 14 L (w - 60) ])
  where
    t = town st0
    d = today t
    hs = ixs (V.toList (homes t))
    q = i2d d / i2d yearN * 4
    a = floorI q `mod` 4
    b = (a + 1) `mod` 4
    u = smooth01 (fmod q 1 * 3 - 2)
    cols i = at' [((250, 226, 226), (236, 178, 190)), ((204, 230, 238), (54, 118, 84)), ((250, 232, 206), (206, 120, 50)), ((222, 230, 240), (150, 160, 158))] i (sky, bin)
    skyC = mixCol (fst (cols a)) (fst (cols b)) u
    leaf = mixCol (snd (cols a)) (snd (cols b)) u
    snow = if a == 3 then 1 - u else if a == 2 then clampv u 0 1 else 0
    rh = (h - 150) / 3
    cw = (w - 60) / 8
    lineY r = y + 96 + rh * i2f (r + 1)
    (c0, c1, c2) = fromMaybe (0, 0, 0) (listToMaybe (hist t))
    hot = d < yearN && maybe False (\z -> d - z < 8) (listToMaybe (bad t))
    row r = [ hillBand x w (by - rh * 0.42) 9 (y + h) (mixCol (at' [(196, 212, 172), (178, 200, 156), (160, 188, 140)] r bin) (240, 242, 244) (snow * 0.8)) (i2f r * 1.7) ]
      ++ [ polyA 255 (mixCol (232, 212, 172) (236, 238, 242) (snow * 0.7)) [(xa, ya - 6), (xb, yb - 6), (xb, yb + 12), (xa, ya + 12)] | i <- [0 .. 29 :: Int], let { xa = x + w * i2f i / 30; xb = x + w * (i2f i + 1.02) / 30; ya = by + 5 * sin (i2f i / 4 + i2f r); yb = by + 5 * sin ((i2f i + 1) / 4 + i2f r) } ]
      ++ [ treeAt (x + 14 + i2f i * cw) (by - 14) (rh * 0.42) leaf | i <- [0 .. 8], odd (i + r) ]
      ++ concat [ [ houseFront hx (by - 4) (cw * 0.62) (rh * 0.72) (at' [(238, 232, 220), (252, 236, 204), (226, 214, 200)] (st m) panelc) (if st m == 1 then roof m else mixCol (roof m) (200, 192, 180) 0.7) (if st m == 1 then 0.55 + 0.45 * gl else 0)
                  , if gl > 0 then ringAt (220 * d2f gl) 3 (255, 240, 180) (hx + cw * 0.31) (by - rh * 0.3) (cw * (0.9 + 0.5 * (1 - d2f gl))) else Blank ]
                | (i, m) <- take 8 (drop (r * 8) hs), let { hx = x + 34 + i2f (i `mod` 8) * cw; gl = glow st0 U.! i } ]
      where by = lineY r
    roof m = at' [sora, kara, ren] (hg m) ren

side :: Box -> World -> Picture
side box@(x, y, w, h) st0 = Pictures (
  sheet x y w h "The 4 dials of the town" : [ Pictures [ if i == sel st0 then roundA 255 palk 6 (x + 10) (ky k - 31) (w - 20) 44 else Blank, drawKnob k (held st0 == Just i) v (show (i + 1) ++ " " ++ n) (fmtN v 1) ] | (i, (k, (n, v))) <- ixs (zip (knobsOf box) (zip dialNames (dialList (dials st0)))) ]
  ++ [ plotAxes g "day" "one year of 24 homes" [0, 91 .. 364] [0, 12, 24] ]
  ++ [ polyA 255 c [(gX g (i2d i), gY g lo), (gX g (i2d i), gY g hi), (gX g (i2d j) + 1.2, gY g hi'), (gX g (i2d j) + 1.2, gY g lo')] | (c, f) <- [(bin, \(_, p, _) -> (0, i2d p)), (mixCol bin panelc 0.62, \(_, p, r) -> (i2d p, i2d (p + r)))], ((i, p), (j, r)) <- zip rows (drop 1 rows), let { (lo, hi) = f p; (lo', hi') = f r }, hi > lo || hi' > lo' ]
  ++ [ seg 255 2 badc (gX g (i2d d)) (gy g + gh g - 9) (gX g (i2d d)) (gy g + gh g) | d <- bad t ]
  ++ [ sayFit "dark = using, light = resting, red marks = scary days" (x + 18) (gy g + gh g + 50) dimc 14 L (w - 36), say ("Ready-made towns, " ++ show (maybe 0 sn (listToMaybe (scan st0))) ++ " model years each") (x + 18) y2 ink 14 L ]
  ++ [ say s (cs i) (y2 + 24) dimc 14 L | (i, s) <- ixs ["using (all)", "using (C)", "scary"] ]
  ++ concat [ sayFit (show (5 + i) ++ " " ++ n) (x + 18) yy ink 14 L 130 : concat [ [ hbar (cs k) (yy + 4) bw 9 v c, say s (cs k) (yy - 2) ink 14 L ] | (k, (v, c, s)) <- ixs [(sUse q / m, bin, pc (sUse q / m)), (sC q / m, ren, pc (sC q / m)), (i2d (sOops q) / m / 24, badc, fmtN (i2d (sOops q) / m) 1 ++ " x")] ]
            | (i, ((n, _), q)) <- ixs (zip ready (scan st0)), let { yy = y2 + 50 + i2f i * 38; m = i2d (max 1 (sn q)) } ])
  where
    t = town st0
    g = G (x + 40) (y + 268) (w - 58) (h * 0.2) 0 (i2d yearN) 0 (i2d houseN)
    rows = let { hh = zip [0 :: Int ..] (reverse (hist t)); sx = max 1 (length hh `div` 180) } in filter (\(i, _) -> i `mod` sx == 0) hh
    y2 = gy g + gh g + 80
    cs i = x + 154 + i2f i * (w - 172) / 3
    bw = (w - 172) / 3 - 12

-- ---------- やってみよう ----------
-- 1. 5・6・7 の町を 1 年ずつ見て、音のちがいを聞こう。にぎやかなのは、いつ？
-- 2. 「決まり」（Rules）だけを 1 にすると、ひやっとした日（scary days）はへる。使う家は？
-- 3. C の 3 軒が使いつづける町にするには、どのつまみが効く？
-- 4. ★ song の数を変えて、自分の町の音階を作ろう
-- 5. 使わない家があるのは、失敗？　ロボットがいなくても困らない町に、何が要る？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("どの日も、使う + 休む + まだ = 24 軒", and [ length (hist t) == yearN + 1 && all (\(a, b, c) -> a + b + c == houseN) (hist t) | t <- ends ])
  , ("信頼・習慣・めずらしさ・使いたさは、いつも 0〜1", and [ inside (trust a) && inside (habit a) && inside (nov a) && inside (wishes a) | ts <- runs, t <- ts, a <- V.toList (homes t) ])
  , ("どの設定でも、町は動く", all (\t -> maybe False (\(a, _, _) -> a < houseN) (listToMaybe (hist t))) ends)
  , ("同じ種なら、同じ 1 年", let f s = let t = yearOf s talk in hash6 (map trust (V.toList (homes t)) ++ concat [ [i2d a, i2d b, i2d c] | (a, b, c) <- reverse (hist t) ]) in f 3 == f 3 && f 3 /= f 4)
  , ("話し合う町が、置いただけの町より、長く使われる", use (avg talk) > use (avg (readyOf 0)) + 0.1)
  , ("決まりを強くすると、ひやっとした日がへる", scary (avg talk { ruled = 1 }) < scary (avg talk { ruled = 0 }) * 0.5)
  , ("ひとりずつ合わせると、C の家の使う割合が上がる", useC (avg talk { fit = 1 }) > useC (avg talk { fit = 0 }) + 0.15)
  , ("決まりだけがきつい町は、話し合う町より使われない", use (avg (readyOf 1)) < use (avg talk) - 0.1) ]
  where
    talk = readyOf 2
    runs = [ take yearN (drop 1 (iterate (nextDay s) (beginTown (k + 1)))) | k <- [0 .. 5], let { o = i2d (k `mod` 2); s = if k < 3 then readyOf k else Dials o (1 - o) 1 (if k == 5 then 1 else 0) } ]
    ends = [ t | ts <- runs, t <- take 1 (reverse ts) ]
    inside v = v >= 0 && v <= 1
    avg s = let ys = [ yearOf (100 + i) s | i <- [0 .. 11] ] in (meanOf (map (shareOf Nothing) ys), meanOf (map (shareOf (Just 2)) ys), meanOf (map (i2d . oops) ys))
    use (a, _, _) = a
    useC (_, a, _) = a
    scary (_, _, a) = a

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
-- ---- 横のつまみ。(kx, ky) = 線の左はし
data Knob = Knob { kx, ky, kw :: !Float, kLo, kHi :: !Double }

drawKnob :: Knob -> Bool -> Double -> String -> String -> Picture        -- つかんでいるか、値、名前、値の文字
drawKnob k hold v nm shown = Pictures
  [ sayFit nm (kx k) (ky k - 13) dimc 14 L (kw k - textW shown 14 - 8), say shown (kx k + kw k) (ky k - 13) ink 14 R
  , capSeg 255 5 linec (kx k) (ky k) (kx k + kw k) (ky k), capSeg 255 5 bin (kx k) (ky k) x (ky k), dotA 255 (if hold then ren else bin) x (ky k) 16 ]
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
-- ---- 絵の道具：町の人とロボット。Side = 横から（(x, y) = 足もと、s = 高さ）、Top = 上から（k = 1 m のピクセル数、th = 向き）
hair, skin :: RGB
hair = (84, 60, 50)
skin = (240, 210, 180)

personSide :: Float -> Float -> Float -> RGB -> Int -> Maybe Double -> Picture   -- 横から見た人。dir = −1 左向き、1 右向き、0 正面、最後は足の動き
personSide x y s c dir gait = Pictures
  [ ell 28 ink x y (s * 0.5) (s * 0.08)
  , capSeg 255 (s * 0.07) ink (x - s * 0.045) (y - s * 0.3) (x - s * 0.055 - q) (y - s * 0.03), capSeg 255 (s * 0.07) ink (x + s * 0.045) (y - s * 0.3) (x + s * 0.055 + q) (y - s * 0.03)
  , polyA 255 c [(x - s * 0.085, y - s * 0.7), (x + s * 0.085, y - s * 0.7), (x + s * 0.19, y - s * 0.24), (x - s * 0.19, y - s * 0.24)]
  , roundA 255 dk (s * 0.02) (x - s * 0.1) (y - s * 0.715) (s * 0.2) (s * 0.05), capSeg 255 (s * 0.05) dk (x + d * s * 0.03) (y - s * 0.62) (x + d * s * 0.1 + q * 0.5) (y - s * 0.4)
  , ell 255 skin x (y - s * 0.84) (s * 0.25) (s * 0.26), polyA 255 hair (arcPts (x - d * s * 0.015) (y - s * 0.86) (s * 0.28) (s * 0.27) pi (2 * pi))
  , ell 255 ink (x + d * s * 0.05 - s * 0.035) (y - s * 0.83) (s * 0.022) (s * 0.03), ell 255 ink (x + d * s * 0.05 + s * 0.035) (y - s * 0.83) (s * 0.022) (s * 0.03) ]
  where { q = maybe 0 (d2f . sin) gait * s * 0.1; d = i2f dir; dk = mixCol c ink 0.3 }

robotSide :: Float -> Float -> Float -> Int -> Double -> Picture     -- 横から見たロボット：からし色のポストのような形に、葉っぱのアンテナ。lit = むねの明かり 0〜1
robotSide x y s dir lit = Pictures
  [ ell 28 ink x y (s * 0.62) (s * 0.08), dotA 255 ink (x - w * 0.28) (y - s * 0.06) (s * 0.13), dotA 255 ink (x + w * 0.28) (y - s * 0.06) (s * 0.13)
  , seg 255 (max 1.3 (s * 0.022)) ink x (y - s * 0.86) x (y - s * 0.96), turnAt x (y - s * 0.96) (-0.5) [ell 255 bin (s * 0.05) 0 (s * 0.12) (s * 0.06)]
  , roundA 255 kara (w * 0.42) (x - w / 2) (y - s * 0.86) w (s * 0.7), roundA 255 kara (s * 0.05) (x - w / 2) (y - s * 0.4) w (s * 0.3)
  , boxA 255 (mixCol kara ink 0.18) (x - w / 2) (y - s * 0.4) w (s * 0.035), roundA 255 panelc (s * 0.09) (x - w * 0.36 + d * w * 0.06) (y - s * 0.74) (w * 0.72) (s * 0.27)
  , ell 255 ink (x + d * w * 0.14 - w * 0.15) (y - s * 0.61) (s * 0.045) (s * 0.075), ell 255 ink (x + d * w * 0.14 + w * 0.15) (y - s * 0.61) (s * 0.045) (s * 0.075)
  , dotA 255 (mixCol (mixCol kara ink 0.45) (255, 246, 190) lit) x (y - s * 0.27) (s * 0.1)
  , capSeg 255 (s * 0.05) arm (x - w * 0.5) (y - s * 0.36) (x - w * 0.62) (y - s * 0.22), capSeg 255 (s * 0.05) arm (x + w * 0.5) (y - s * 0.36) (x + w * 0.62) (y - s * 0.22) ]
  where { d = i2f dir; w = s * 0.5; arm = mixCol kara ink 0.25 }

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

-- ---- 音の道具：波を計算して、一時フォルダーの WAV に書いてから鳴らす（Art.Sound の再生コマンドを使う）。全体の音量は小さめ
data Com = Com { cAuto, cOn :: !Bool }        -- 自動デモ中か、音が入っているか

com0 :: Com
com0 = Com True False

toggleSound :: Com -> Com
toggleSound c = c { cOn = not (cOn c) }

soundBadge :: Env -> Com -> Picture
soundBadge env c = say (if cOn c then "Sound: on (Q: off)" else "Sound: off (click or Q: on; start with a low volume)") 30 (envH env - 14) (if cOn c then ink else dimc) 14 L

master :: Double                              -- ★ 全体の音量（0.12 より大きくしても 0.12 で止まる）
master = 0.09

-- 高さの列（Hz）を sec 秒で鳴らす：（列、秒、音量、波形）
data Tune = Tune [Double] Double Double Wave

contour :: Tune -> U.Vector Double            -- 22050 Hz の波。高さは直線でつなぎ、はじめと終わりはなめらかに
contour (Tune hz sec0 vol0 kind) = U.fromList (go 0 0)
  where
    sec = max 0.08 sec0
    vol = min 0.8 vol0
    n = floorI (22050 * sec)
    fs = U.fromList [ clampv f 80 2000 | f <- hz ]
    m = U.length fs
    pitch t = let { q = t / sec * i2d (max 1 (m - 1)); k = min (m - 1) (floorI q); a = fs U.! k; b = fs U.! min (m - 1) (k + 1) } in a + (b - a) * clampv (q - i2d k) 0 1
    env t | t < atk = vol * t / atk
          | t > sec * 0.7 = vol * (sec - t) / (sec * 0.3)
          | otherwise = vol
    atk = min 0.03 (sec / 3)
    osc p = case kind of { Sine -> sin (2 * pi * p); Triangle -> if p < 0.25 then 4 * p else if p < 0.75 then 2 - 4 * p else 4 * p - 4; Square -> if p < 0.5 then 1 else -1; Sawtooth -> 2 * p - 1 }
    go :: Int -> Double -> [Double]
    go i !p | i >= n || m == 0 = []
            | otherwise = let { t = i2d i / 22050; p' = p + pitch t / 22050 } in env t * osc p : go (i + 1) (p' - i2d (floorI p'))

sndCount :: IORef Int                         -- WAV は 48 個を順番に使いまわす（ファイルがふえつづけないように）
sndCount = unsafePerformIO (newIORef 0)
{-# NOINLINE sndCount #-}

wakeSound :: Com -> Com -> IO ()              -- 音が入ったとき：無音を 1 つ鳴らして、一時フォルダーを用意する
wakeSound a b = when (cOn b && not (cOn a)) (playTone 22050 0 0.01 Sine)

playTunes :: Com -> [Tune] -> IO ()           -- 音が入っているときだけ鳴らす（自動テスト中は何もしない）
playTunes c ts = when (cOn c) (forM_ ts (\t -> let v = contour t in playEars (v, v) 22050))

playEars :: (U.Vector Double, U.Vector Double) -> Double -> IO ()         -- 左の波と右の波、標本化周波数
playEars (l, r) fs = unless isTestMode $ do
  k <- atomicModifyIORef' sndCount (\n -> ((n + 1) `mod` 48, n + 1))
  tmp <- fmap (fromMaybe "/tmp") (lookupEnv "TMPDIR")
  -- playTone は「波形_周波数_音量_長さ.wav」があればそれを鳴らすので、同じ名前で自分の波を置く。
  -- 22050 Hz の正弦波は 22050 Hz の標本化では無音なので、置けなかったときも変な音は出ない
  let vk = i2f k / 100
      q v = show (round (v * 100 :: Float) :: Int)
      path = tmp ++ "/haskell-art-sound/Sine_" ++ q 22050 ++ "_" ++ q vk ++ "_" ++ q 0.02 ++ ".wav"
      put n = do                              -- 一時フォルダーがまだないときは、少し待ってやりなおす
        e <- try (BL.writeFile path (BB.toLazyByteString (wavEars l r fs))) :: IO (Either SomeException ())
        case e of { Left _ | n > (0 :: Int) -> threadDelay 60000 >> put (n - 1); _ -> pure () }
  _ <- forkIO (put 5 >> playTone 22050 vk 0.02 Sine)
  pure ()

wavEars :: U.Vector Double -> U.Vector Double -> Double -> BB.Builder     -- 16 ビット・2 チャンネルの WAV
wavEars l r fs = mconcat
  [ BB.string7 "RIFF", w32 (36 + bytes), BB.string7 "WAVEfmt ", w32 16, BB.word16LE 1, BB.word16LE 2, w32 rate, w32 (rate * 4), BB.word16LE 4, BB.word16LE 16
  , BB.string7 "data", w32 bytes, U.foldr (\(a, b) z -> one a <> one b <> z) mempty (U.zip l r) ]
  where
    rate = floorI fs
    bytes = 4 * min (U.length l) (U.length r)
    w32 = BB.word32LE . fromIntegral
    one v = BB.int16LE (fromIntegral (jsRound (32000 * clampv (v * min 0.12 master) (-0.12) 0.12)))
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
