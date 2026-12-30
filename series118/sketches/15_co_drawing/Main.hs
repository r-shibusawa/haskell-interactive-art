-- ============================================
-- 15 いっしょに描く相棒 ─ だいだいの線は自分、青い線はしくみの提案。描き終わるたびに、しくみが 1 つだけ、控えめに重ねて見せる。受ける・半分だけ・動かす・断る・戻す。自分の線は、決して変えられない。
-- 提案は 4 種類：まっすぐに整える・まるく整える・鏡に写す・くり返す。自信は、線がその形にどれだけ近いかから計算し、好みの重み（受けると上がり、断ると下がる）をかける。自信がうすさに出て、境目より小さければ黙っている（00 の考え方）。
-- まとめの作品：00 の黙る境目、03 の取り消し、04 の自信の見せ方、10 の部分だけ、11 の「ひろげておく」を 1 枚の絵に。
-- ドラッグ = 描く　Y 受ける　E 半分だけ　X 断る　提案をドラッグ = 動かす　Z 戻す　C 白紙　← → 口出しの境目　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Exception (evaluate)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl')
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32, Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

helps :: [String]
helps = ["make it straight", "make it round", "mirror it", "repeat it"]     -- ★ 提案の種類

rough :: Double
rough = 0.045                                 -- ★ どれくらいのゆがみまで「その形」とみなすか

type P = (Double, Double)                     -- 紙の上の点（0〜1.4 × 0〜1）
data Stroke = Stroke { mine :: !Bool, route :: ![P] } deriving Eq
data Fit = Fit { fit :: !Double, shape :: ![P], extra :: !(Double, Double, Double) }     -- 形の近さ、整えた線、見つけた値
data Offer = Offer { kind :: !Int, conf :: !Double, pts :: ![P], allConf :: ![Double], halved, shown :: !Bool, from :: ![P], age :: !Double }
data Play = Play { script :: ![[P]], at :: !Int, time :: !Double, drawing :: !Bool }

data World = World { auto :: !Bool, page :: ![Stroke], offer :: !(Maybe Offer), taste :: ![Double], quiet :: !Double, held :: !(Maybe [P]), grab :: !(Maybe P), demo :: !Play, sceneN :: !Int, tally :: !(Int, Int, Int), msg :: !String }     -- page・held：新しい順

start15 :: World
start15 = iterate one (newPage (World True [] Nothing [] 0.25 Nothing Nothing (Play [] 0 0 True) 1 (0, 0, 0) "")) !! 5
  where one w = decide (drawNext w)

newPage :: World -> World
newPage w = w { page = [], offer = Nothing, taste = [0, 0, 0, 0], held = Nothing, grab = Nothing, tally = (0, 0, 0), msg = "Draw a line and the machine thinks of an offer", demo = Play (garden (sceneN w)) 0 0 True }

drawNext :: World -> World                    -- 台本の次の線を描く
drawNext w = (putLine (at' (script (demo w)) (at (demo w)) []) w) { demo = (demo w) { at = at (demo w) + 1 } }

-- ---- 線 = 点の列。長さで等間隔の 48 点に直してから考える
dist :: P -> P -> Double
dist (a, b) (c, d) = sqrt ((a - c) * (a - c) + (b - d) * (b - d))

even' :: Int -> [P] -> [P]
even' n p0 = case p0 of
  [] -> []
  (p1 : _) | total <= 0 -> replicate n p1
           | otherwise -> go 0 0
  where
    p = V.fromList p0
    l = V.fromList (scanl (+) 0 (zipWith dist p0 (drop 1 p0)))
    (m, total) = (V.length p, V.last l)
    go k j | k >= n = []
           | otherwise = (x0 + (x1 - x0) * u, y0 + (y1 - y0) * u) : go (k + 1) j'
      where
        s = total * i2d k / i2d (n - 1)
        j' = until (\i -> i >= m - 2 || l V.! (i + 1) >= s) (+ 1) j
        (a, b) = (l V.! j', l V.! (j' + 1))
        u = if b > a then clampv ((s - a) / (b - a)) 0 1 else 0
        ((x0, y0), (x1, y1)) = (p V.! j', p V.! (j' + 1))

long :: [P] -> Double
long p = sumOf (zipWith dist p (drop 1 p))

close :: Double -> Double -> Double           -- ゆがみ → 形の近さ（0〜1）
close r len = exp (negate ((r / (rough * len)) ** 2))

centre :: [P] -> P
centre p = (meanOf (map fst p), meanOf (map snd p))

straight :: [P] -> Fit                        -- いちばん近い直線（主成分の向き）
straight p = Fit (close r (abs (t1 - t0) * 0.45 + 1e-9)) [ (mx + s * ux, my + s * uy) | i <- rangeN n, let s = t0 + (t1 - t0) * i2d i / i2d (n - 1) ] (0, 0, 0)
  where
    n = length p
    (mx, my) = centre p
    qs = [ (x - mx, y - my) | (x, y) <- p ]
    th = 0.5 * atan2 (2 * sumOf [ x * y | (x, y) <- qs ]) (sumOf [ x * x | (x, _) <- qs ] - sumOf [ y * y | (_, y) <- qs ])
    (ux, uy) = (cos th, sin th)
    t = [ x * ux + y * uy | (x, y) <- qs ]
    r = sqrt (meanOf [ (x * uy - y * ux) ** 2 | (x, y) <- qs ])
    (t0, t1) = (at' t 0 0, at' t (n - 1) 0)

circle' :: [P] -> Fit                         -- いちばん近い円（x² + y² を 1 次式で合わせる最小 2 乗）。端と端が近くないと、円とはみなさない
circle' p
  | det < 1e-14 = Fit 0 p (0, 0, 0)
  | otherwise = Fit (close rms (2.2 * r) * exp (negate (gap ** 2)) * (if abs turn > 4.5 then 1 else 0)) [ (cx + r * cos q, cy + r * sin q) | i <- rangeN n, let q = ang first + signum turn * 2 * pi * i2d i / i2d (n - 1) ] (cx, cy, r)
  where
    n = length p
    (mx, my) = centre p
    qs = [ (u, v, u * u + v * v) | (x, y) <- p, let { u = x - mx; v = y - my } ]
    s f = sumOf (map f qs)
    (a, b, c, d, e) = (s (\(u, _, _) -> u * u), s (\(u, v, _) -> u * v), s (\(_, v, _) -> v * v), s (\(u, _, w) -> u * w), s (\(_, v, w) -> v * w))
    det = a * c - b * b
    (u0, v0) = ((d * c - e * b) / det / 2, (e * a - d * b) / det / 2)
    r = sqrt (u0 * u0 + v0 * v0 + (a + c) / i2d n)
    (cx, cy) = (mx + u0, my + v0)
    (first, final) = (at' p 0 (0, 0), at' p (n - 1) (0, 0))
    rms = sqrt (meanOf [ (dist q (cx, cy) - r) ** 2 | q <- p ])
    gap = dist first final / max 1e-9 r
    ang (x, y) = atan2 (y - cy) (x - cx)
    turn = sumOf (zipWith (\u v -> let w = ang v - ang u in atan2 (sin w) (cos w)) p (drop 1 p))

twin :: [P] -> [P] -> Fit                     -- 2 本の線は、ずらすと重なる？（くり返しの手がかり）
twin p q = Fit (close r (long p * 0.7) * (if far > 0.04 && far < 0.7 then 1 else 0)) [] (dx, dy, 0)
  where
    ds = zipWith (\(a, b) (c, d) -> (a - c, b - d)) p q
    (dx, dy) = centre ds
    r = sqrt (meanOf [ (a - dx) ** 2 + (b - dy) ** 2 | (a, b) <- ds ])
    far = sqrt (dx * dx + dy * dy)

weight :: Double -> Double                    -- 好みの重み（この教材で決めた模型）
weight t = 1 / (1 + exp (-0.7 * t - 1.1))

offers :: [[P]] -> [Double] -> [(Double, [P])]            -- 最後の線（own の先頭）への、4 つの提案と自信
offers own t = [ (v * weight (at' t k 0), q) | (k, (v, q)) <- ixs [(fit l * (if long p > 0.05 then 1 else 0), shape l), (fit c, shape c), (if side1 then 0.55 else 0, [ (1.4 - x, y) | (x, y) <- p ]), (if inner then tw else 0, out)] ]
  where
    p = concat (take 1 own)
    (l, c) = (straight p, circle' p)
    side1 = minimum (map fst p) > 0.72 || maximum (map fst p) < 0.68
    (tw, dx, dy) = case drop 1 own of { (q : _) | f <- twin p q, fit f > 0 -> let (a, b, _) = extra f in (fit f, a, b); _ -> (0, 0, 0) }
    out = [ (x + dx, y + dy) | (x, y) <- p ]
    inner = all (\(x, y) -> x > 0 && x < 1.4 && y > 0 && y < 1) out

own :: World -> [[P]]
own w = [ route s | s <- page w, mine s ]

putLine :: [P] -> World -> World
putLine p w = forceP q `seq` w { page = Stroke True q : page w, offer = Just o, msg = if shown o then "Offer: " ++ at' helps k "" ++ " (confidence " ++ fmtN (conf o * 100) 0 ++ " %)" else "Confidence is under the threshold, so it stays silent" }
  where
    q = even' 48 p
    os = offers (q : own w) (taste w)
    k = argMax (map fst os)
    (v, r) = at' os k (0, [])
    o = Offer { kind = k, conf = v, pts = forceP r, allConf = map fst os, halved = False, shown = v >= quiet w, from = q, age = 0 }

forceP :: [P] -> [P]                          -- 点の中身まで計算しておく
forceP p = foldl' (\u (x, y) -> x `seq` y `seq` u) () p `seq` p

live :: World -> Maybe Offer                  -- いま見せている提案
live w = case offer w of { Just o | shown o -> Just o; _ -> Nothing }

accept, refuse, halve, undo :: World -> World
accept w = maybe w (\o -> let (a, b, c) = tally w in w { page = Stroke False (pts o) : page w, taste = modifyAt (kind o) (+ 1) (taste w), tally = if halved o then (a, b + 1, c) else (a + 1, b, c), msg = "Accepted: " ++ at' helps (kind o) "", offer = Nothing }) (live w)
refuse w = maybe w (\o -> let (a, b, c) = tally w in w { taste = modifyAt (kind o) (subtract 1) (taste w), tally = (a, b, c + 1), msg = "Refused. It will offer this kind less often", offer = Nothing }) (live w)
halve w = case live w of
  Just o | not (halved o) -> w { offer = Just o { halved = True, pts = forceP (if kind o < 2 then zipWith (\(a, b) (c, d) -> ((a + c) / 2, (b + d) / 2)) (pts o) (from o) else even' 48 (take 24 (pts o))) }, msg = if kind o < 2 then "Halfway to your own line" else "Only the first half" }
  _ -> w
undo w = case page w of { [] -> w { offer = Nothing }; (s : r) -> w { page = r, offer = Nothing, msg = if mine s then "Took back your line" else "Took back the machine's line" } }

-- ---- 自動デモの手（合成の描き手）：少しふるえた線で、庭の絵を描く
garden :: Int -> [[P]]
garden seed = withSeed (seed * 271 + 3) (do
  e <- rndRange (-0.02) 0.02
  sequence
    [ li 0.08 (0.8 + e) 1.32 (0.8 - e), ci 1.08 0.24 0.11, arcs 0.08 0.79 0.5 0.26, li 0.32 0.8 0.32 (0.44 + e), ci 0.32 0.37 0.055, petal 0.35 0.33 (-0.7) 0.1, petal 0.32 0.31 (-1.57) 0.1, petal 0.28 0.34 (-2.4) 0.1
    , arcs 0.62 0.86 0.12 0.05, arcs 0.78 0.86 0.12 0.05, arcs 1.1 0.87 0.12 0.05, li 0.5 0.25 0.62 0.2, arcs 0.52 0.17 0.1 0.05, arcs 0.62 0.17 0.1 0.05, li 0.44 0.8 0.44 0.58, ci 0.44 0.52 0.045 ])
  where
    wob f n a = do
      c <- replicateR 6 (do { p <- randn; q <- randn; pure (p * a, q * a) })
      pure (forceP [ (x + sumOf [ p * sin ((k + 1) * pi * u * 1.3 + k) / (k + 1) | (k, (p, _)) <- zip [0 ..] c ], y + sumOf [ q * sin ((k + 1) * pi * u * 1.7 + 2 * k) / (k + 1) | (k, (_, q)) <- zip [0 ..] c ])
                   | i <- [0 .. n], let { u = i2d i / i2d n; (x, y) = f u } ])
    ci x y r = wob (\u -> (x + r * cos (2 * pi * u - 1.5), y + r * sin (2 * pi * u - 1.5))) 60 0.007
    li a b c d = wob (\u -> (a + (c - a) * u, b + (d - b) * u)) 30 0.006
    arcs x y w h = wob (\u -> (x + w * u, y - h * sin (pi * u))) 40 (0.01 * w)
    petal x y a s = wob (\u -> let { q = sin (pi * u); v = 2 * pi * u } in (x + s * (cos a * q * 1.2 - sin a * 0.35 * sin v), y + s * (sin a * q * 1.2 + cos a * 0.35 * sin v))) 40 0.003

decide :: World -> World                      -- 合成の人：自信が高い提案ほど受けやすい（模型）
decide w = case live w of
  Nothing -> w { offer = Nothing }
  Just o -> let { u = withSeed (sceneN w * 97 + at (demo w) * 13) rnd; w' = if kind o == 0 && at (demo w) == 4 then halve w else w } in if u < 0.35 + 0.6 * conf o then accept w' else refuse w'

main :: IO ()
main = runSketch (sketch "118-15 A partner to draw with" start15)
  { skBack = col paper
  , skStart = \_ -> printSelfTest selfTest >> evaluate start15
  , skStep = \_ dt w -> evaluate (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "co-drawing" env (scene env w) >> pure w
      k -> evaluate (onEvent env ev k w) }

step :: Double -> World -> World
step dt w0
  | not (auto w0) = w
  | at q >= length (script q) = if t > 6 then newPage w { sceneN = sceneN w + 1 } else w { demo = q { time = t } }
  | drawing q = if u >= 1 then let v = drawNext w { held = Nothing } in v { demo = (demo v) { time = 0, drawing = False } } else w { held = Just (reverse (take n p)), demo = q { time = t } }
  | t > maybe 0.7 (const 1.9) (live w) = let v = decide w in v { demo = (demo v) { time = 0, drawing = True } }
  | otherwise = w { demo = q { time = t } }
  where
    w = w0 { offer = fmap (\o -> o { age = age o + dt }) (offer w0) }
    q = demo w
    t = time q + dt
    u = t / 1.1
    p = at' (script q) (at q) []
    n = max 2 (ceiling (clampv u 0 1 * i2d (length p)))

-- ---- 画面
sheetBox :: Env -> Box
sheetBox env = (30, 84, (envW env - 60) * 0.7, envH env - 124)

toScreen :: Box -> P -> (Float, Float)        -- 紙の点 → 画面、画面 → 紙の点
toScreen (x, y, w, h) (a, b) = (x + (w - 1.4 * k) / 2 + d2f a * k, y + (h - k) / 2 + d2f b * k)
  where k = min (w / 1.4) h

toPaper :: Box -> (Float, Float) -> P
toPaper (x, y, w, h) (mx, my) = (f2d ((mx - x - (w - 1.4 * k) / 2) / k), f2d ((my - y - (h - k) / 2) / k))
  where k = min (w / 1.4) h

ribbon :: Float -> RGB -> Float -> [(Float, Float)] -> Picture     -- 太さ wt の線。すきとおる色でも、つぎ目がこくならない
ribbon a c wt ps = case ps of
  (p0@(x0, y0) : p1@(x1, y1) : _) -> Pictures (cap (x0, y0) (atan2 (x1 - x0) (y0 - y1) + pi) : cap pz (atan2 (xz - xy) (yy - yz)) : zipWith quad sides (drop 1 sides))
    where
      _ = (p0, p1)
      rev = reverse ps
      pz@(xz, yz) = at' rev 0 p0
      (xy, yy) = at' rev 1 p0
      sides = zipWith3 (\q p r -> edges p (atan2 (snd r - snd q) (fst r - fst q))) (p0 : ps) ps (drop 1 ps ++ [pz])
      edges (x, y) th = ((x - sin th * wt / 2, y + cos th * wt / 2), (x + sin th * wt / 2, y - cos th * wt / 2))
      quad (l0, r0) (l1, r1) = polyA a c [l0, l1, r1, r0]
      cap (x, y) th = polyA a c [ (x + cos t * wt / 2, y + sin t * wt / 2) | i <- [0 .. 6 :: Int], let t = th - pi + i2f i * pi / 6 ]
  _ -> Blank

paperDots :: Picture                          -- 紙の網点
paperDots = halftone 210 168 1.2 15 kami (232, 222, 202)

scene :: Env -> World -> Picture
scene env w = view env (
  [ printBg env, hudTitle env "A partner to draw with" "drag = draw   Y accept   E half   X refuse   drag the offer = move it   Z undo   C clear   LEFT RIGHT threshold to speak   A auto   R restart   S save"
  , sheet x y pw h "" ] ++ [ imgBox 210 168 paperDots (x + 4 + i * (pw - 8) / 4, y + 4 + j * (h - 8) / 4, (pw - 8) / 4, (h - 8) / 4) | i <- [0 .. 3], j <- [0 .. 3] ]
  ++ [ clipBox x y pw h 8 (
         [ if mine s then ribbon ao co 6 (scr (route s)) else ribbon ab cb 7 (scr (route s)) | s <- reverse (page w) ]
         ++ maybe [] (\p -> [ribbon ao co 6 (scr p)]) (held w)
         ++ maybe [] (\o -> let a = d2f (conf o * smooth01 (age o / 0.5)) in [ dotA (255 * (0.25 + 0.75 * a)) inkb u v 5 | (u, v) <- beads (scr (pts o)) ] ++ [ribbon (89 * a) inkb 9 (scr (pts o))]) (live w)
         ++ [ handMark u v 20 inko | Just (p : _) <- [held w], let (u, v) = toScreen b p ]) ]
  ++ [ say "draw here" (x + pw / 2) (y + h / 2) (150, 142, 130) 20 C | null (page w), isNothing (held w) ]
  ++ [ sayFit (msg w) (x + 18) (y + h - 18) ink 15 L (pw * 0.7), side (x + pw + 18, y, envW env - x - pw - 48, h) w, autoBadge env (auto w), drawSelfTest env ])
  where
    b@(x, y, pw, h) = sheetBox env
    scr = map (toScreen b)
    (ao, co) = overA 1 (246, 160, 84)
    (ab, cb) = overA 1 (116, 152, 214)

beads :: [(Float, Float)] -> [(Float, Float)] -- 線にそって、11 ごとの点
beads ps = go 0 (zip ps (drop 1 ps))
  where
    go _ [] = []
    go s (((x0, y0), (x1, y1)) : r)
      | s > l || not (l > 0) = go (max 0 (s - l)) r
      | otherwise = (x0 + (x1 - x0) * s / l, y0 + (y1 - y0) * s / l) : go (s + 11) (((x0, y0), (x1, y1)) : r)
      where l = sqrt ((x1 - x0) * (x1 - x0) + (y1 - y0) * (y1 - y0))

side :: Box -> World -> Picture
side (x, y, w, h) wd = Pictures (
  [ sheet x y w h "what the machine thinks", say (maybe "waiting" (\q -> if shown q then "offering" else "staying silent") o) x1 (y + 54) (if isJust (live wd) then inkb else dimc) 15 L ]
  ++ concat [ [ if me then roundA 255 palb 8 (x + 10) (ly - 18) (w - 20) 44 else Blank, say s x1 ly ink 14 L, say (maybe "-" (const (fmtN (c * 100) 0 ++ " %")) o) (x + w - 18) ly (if me then inkb else dimc) 14 R, roundA 255 linec 5 x1 (ly + 7) bw 11
              , if c > 0.01 then roundA 255 (if c >= quiet wd then inkb else (168, 184, 212)) 5 x1 (ly + 7) (bw * d2f c) 11 else Blank, seg 255 2 inko (x1 + bw * d2f (quiet wd)) (ly + 4) (x1 + bw * d2f (quiet wd)) (ly + 21) ]
            | (k, s) <- ixs helps, let { ly = y + 88 + i2f k * 48; c = maybe 0 (\q -> at' (allConf q) k 0) o; me = fmap kind (live wd) == Just k } ]
  ++ [ sayFit ("threshold to speak " ++ fmtN (quiet wd * 100) 0 ++ " % (orange mark)") x1 y1 txo 14 L bw, say "weight of taste" x1 (y1 + 36) ink 14 L ]
  ++ concat [ [say s x1 ly dimc 14 L, hbar (x1 + 124) (ly - 10) (bw - 172) 11 v inkm, say (fmtN v 2) (x + w - 18) ly ink 14 R] | (k, (s, t)) <- ixs (zip helps (taste wd)), let { ly = y1 + 60 + i2f k * 24; v = weight t } ]
  ++ [ say ("your lines " ++ show n ++ "   accepted lines " ++ show (length (page wd) - n)) x1 y2 ink 14 L, say ("accepted " ++ show ya ++ "   half " ++ show yh ++ "   refused " ++ show yn) x1 (y2 + 24) dimc 14 L
     , if y2 + 150 < y + h then sayBox "A small sum that only looks for near shapes. It does not know what is drawn. The person who draws decides what a line means." x1 (y2 + 58) bw dimc else Blank ])
  where
    o = offer wd
    (x1, bw, y1) = (x + 18, w - 36, y + 296)
    y2 = y1 + 186
    n = length (own wd)
    (ya, yh, yn) = tally wd

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w = case k of
  Ch 'a' | auto w -> w { auto = False, held = Nothing, demo = if drawing (demo w) then (demo w) { time = 0 } else demo w }
         | otherwise -> (newPage w) { auto = True }
  Ch 'r' -> start15
  Ch 'y' -> accept m
  Ch 'e' -> halve m
  Ch 'x' -> refuse m
  Ch 'z' -> undo m
  Ch 'c' -> newPage m
  ArrR -> m { quiet = min 0.95 (quiet w + 0.05) }
  ArrL -> m { quiet = max 0 (quiet w - 0.05) }
  _ | EventKey (SpecialKey KeyEnter) Down _ _ <- ev -> accept m
    | Just p <- clickOf env ev, inBox p b -> press (toPaper b p) (if auto w then m { offer = Nothing } else w)
    | motionOf ev && not (auto w) -> pull (toPaper b (mouseP env))
    | releaseOf ev -> letGo
  _ -> w
  where
    m = w { auto = False, held = Nothing }
    b = sheetBox env
    press q v | Just o <- live v, any ((< 0.02) . dist q) (pts o) = v { grab = Just q }
              | otherwise = v { offer = Nothing, held = Just [q] }
    pull q@(qx, qy)
      | Just (gx', gy') <- grab w, Just o <- offer w = w { offer = Just o { pts = forceP [ (x + qx - gx', y + qy - gy') | (x, y) <- pts o ] }, grab = Just q }
      | Just l@(p : _) <- held w, dist q p > 0.004, length l < 1500 = let { !x = clampv qx (-0.1) 1.5; !y = clampv qy (-0.05) 1.05 } in w { held = Just ((x, y) : l) }
      | otherwise = w
    letGo = case held w of
      Just l | not (auto w) -> let v = w { held = Nothing, grab = Nothing } in if length l > 4 && long l > 0.03 then putLine (reverse l) v else v
      _ -> w { grab = Nothing }

-- ---------- やってみよう ----------
-- 1. わざとゆがんだ丸と、ていねいな丸を描いて、自信（青い線のこさ）をくらべよう
-- 2. 同じ形をとなりにもう 1 つ描くと、「くり返す」（repeat it）が出る？ 3 つめ、4 つめは？
-- 3. 同じ種類の提案を何度も断ると、いつ黙る？ その学び方は、うれしい？ 困る？（14 へ）
-- 4. ★ 5 つめの提案を offers に足そう。自信は、何から計算する？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("受けても、直しても、断っても、自分の線は 1 点も変わらない", safe && nLock > 15)
  , ("円をさがす計算が、植えたまん中と半径をもどす", let (cx, cy, r) = extra c0 in near cx 0.5 0.004 && near cy 0.4 0.004 && near r 0.15 0.002 && fit c0 > 0.95)
  , ("線がゆがむほど、自信は下がる（円も直線も）", r1 > r2 + 0.1 && l1 > l2 + 0.1 && fit (straight s0) > 0.99 && fit (straight o0) < 0.05 && fit (circle' s0) == 0)
  , ("同じ形をずらして描くと、ずれの大きさがもどり、次はその先に出る", let { t = twin q p; (dx, dy, _) = extra t } in near dx 0.16 1e-9 && near dy 0.02 1e-9 && fit t > 0.999 && near (fst (at' (snd (at' (offers [q, p] zero) 3 (0, []))) 0 (0, 0))) (fst (at' p 0 (0, 0)) + 0.32) 1e-9)
  , ("鏡に 2 回写すと、もとの線", let { a = even' 48 (pick 4); mr = snd (at' (offers [a] zero) 2 (0, [])) } in length mr == 48 && and (zipWith (\(x, _) (x', _) -> near (1.4 - x) x' 1e-9) mr a))
  , ("受けてから戻すと、受ける前の絵にもどる", maybe False shown (offer w1) && length (page w2) == 2 && page w3 == page w1)
  , ("断ると、その種類の自信だけが下がる", let { a = conf4 zero; b = conf4 [0, -3, 0, 0] } in at' b 1 0 < at' a 1 0 * 0.7 && and [ at' a k 0 == at' b k 0 | k <- [0, 2, 3] ])
  , ("境目を上げるほど、口を出す回数は減る", and (zipWith (>=) counts (drop 1 counts)) && at' counts 0 0 > at' counts 3 0) ]
  where
    zero = [0, 0, 0, 0]
    w0 = newPage start15 { sceneN = 3 }
    ls = script (demo w0)
    pick i = at' ls i []
    (safe, nLock, c0, (r1, r2, l1, l2), o0, s0) = withSeed 15 (do
      (ok, n) <- hands (60 :: Int) w0 [] True
      a <- ringy 0
      p1 <- ringy' 0.004
      p2 <- ringy' 0.02
      p3 <- meanR (fmap (fit . straight) (slanted 0.003))
      p4 <- meanR (fmap (fit . straight) (slanted 0.02))
      o <- ringy 0
      s <- slanted 0
      pure (ok, n, circle' a, (p1, p2, p3, p4), o, s))
    ringy' a = meanR (fmap (fit . circle') (ringy a))
    meanR = fmap meanOf . replicateR 12
    hands n w lock ok
      | n <= 0 = pure (ok, length lock)
      | otherwise = do
          u <- rnd
          w' <- if u < 0.35 || isNothing (offer w) then fmap (\i -> putLine (pick i) w) (rndInt (length ls))
                else pure (if u < 0.5 then halve w else if u < 0.75 then accept w else if u < 0.95 then refuse w else w { offer = fmap (\o -> o { pts = [ (x + 0.1, y) | (x, y) <- pts o ] }) (offer w) })
          let lock' = if u < 0.35 || isNothing (offer w) then take 1 (own w') ++ lock else lock
          hands (n - 1) w' lock' (ok && own w' == lock')
    ringy a = do { c <- randnVec 48; pure (even' 48 [ (0.5 + r * cos q, 0.4 + r * sin q) | i <- [0 .. 60 :: Int], let { q = 2 * pi * i2d i / 60; r = 0.15 + a * c U.! (i `mod` 48) } ]) }
    slanted a = do { c <- randnVec 31; pure (even' 48 [ (0.1 + 0.02 * i2d i, 0.2 + 0.015 * i2d i + a * c U.! i) | i <- [0 .. 30] ]) }
    p = even' 48 (pick 8)
    q = [ (x + 0.16, y + 0.02) | (x, y) <- p ]
    conf4 t = map fst (offers [even' 48 (pick 1)] t)
    w1 = putLine (pick 1) w0
    w2 = accept w1
    w3 = undo w2
    counts = go w3 [0, 0.3, 0.6, 0.9 :: Double]
      where
        go _ [] = []
        go w (v : vs) = let (n, w') = foldl' (\(k, u) l -> let u' = putLine l u in (if isJust (live u') then k + 1 else k, u')) (0 :: Int, w { quiet = v }) ls in n : go w' vs

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（二色刷り：だいだい = 人、青 = しくみ（機械）、重なり = 茶）
type RGB = (Float, Float, Float)

paper, kami, panelc, ink, inkb, inko, inkm, txo, palb, palo, palm, dimc, linec, okc, badc :: RGB
paper = (243, 237, 223)                       -- 背景の紙
kami = (254, 251, 243)                        -- 上に置く白い紙
panelc = kami
ink = (26, 34, 62)                            -- 文字
inkb = (44, 86, 164)                          -- 青のインク
inko = (238, 128, 46)                         -- だいだいのインク
inkm = (124, 74, 50)                          -- 重なりの茶
txo = (178, 80, 14)                           -- 小さな文字のだいだい
palb = (208, 220, 240)                        -- うすい青
palo = (252, 222, 190)                        -- うすいだいだい
palm = (224, 206, 190)                        -- うすい茶
dimc = (96, 92, 96)                           -- 小さい文字
linec = (218, 208, 188)
okc = (30, 110, 84)
badc = (196, 44, 40)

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
panelBox x y w h = panelR 14 x y w h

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

fmod :: Double -> Double -> Double            -- 割った余り（正の数どうし）
fmod a b = a - b * i2d (floorI (a / b))

smooth01 :: Double -> Double                  -- なめらかに 0 → 1
smooth01 u0 = let u = clampv u0 0 1 in u * u * (3 - 2 * u)

-- 刷りものの紙：左下に青、右上にだいだいの網点（ふつうの大きさのときは 1 回だけ作って使いまわす）
printBg :: Env -> Picture
printBg env = if envW env == 1280 && envH env == 800 then print1280 else printOf (envW env) (envH env)

print1280 :: Picture
print1280 = printOf 1280 800

printOf :: Float -> Float -> Picture
printOf w h = Pictures (boxA 255 paper 0 0 w h : concat [ dots c ox oy a | (c, ox, oy, a) <- [(inkb, 0, h, 0.26), (inko, w, 0, 1.31)] ])
  where
    d = sqrt (w * w + h * h)
    n = ceiling (d * 0.34 / 14) :: Int
    dots c ox oy a = [ Color (colA 51 c) (Polygon [ (x + r * cos t, y + r * sin t) | q <- [0 .. 7 :: Int], let t = i2f q * pi / 4 ])
      | i <- [-n .. n], j <- [-n .. n], let { u = i2f i * 14; v = i2f j * 14; x = ox + u * cos a - v * sin a; y = oy + u * sin a + v * cos a; r = 5.6 * (1 - sqrt (u * u + v * v) / (d * 0.34)) }, r > 0.6, x > -6, y > -6, x < w + 6, y < h + 6 ]

-- 左上の見出しと操作の説明（2 色の版が少しずれて重なる）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ boxA 255 (130, 160, 216) 0 15 14 30, boxA 255 (247, 172, 104) 5 20 14 30, boxA 255 (126, 108, 88) 5 20 9 25, say t 30 41 ink 22 L, sayFit s 30 67 dimc 14 L (envW env - 60) ]

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 226) (envH env - 14) (if on then txo else dimc) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> Picture     -- 1 枚の紙（最後は見出し）
sheet x y w h ttl = Pictures [ roundA 46 (80, 60, 40) 8 (x + 3) (y + 4) w h, roundA 255 kami 8 x y w h, if null ttl then Blank else sayFit ttl (x + 16) (y + 25) ink 15 L (w - 30) ]

type Box = (Float, Float, Float, Float)       -- 左・上・幅・高さ

inBox :: (Float, Float) -> Box -> Bool        -- 点が四角の中か
inBox (mx, my) (x, y, w, h) = mx >= x && my >= y && mx < x + w && my < y + h

mouseP :: Env -> (Float, Float)               -- いまのマウスの位置（p5.js の mouseX, mouseY）
mouseP env = mouseXY env (envMouse env)

motionOf, releaseOf :: Event -> Bool          -- マウスが動いた、左ボタンを離した
motionOf ev = case ev of { EventMotion _ -> True; _ -> False }
releaseOf ev = case ev of { EventKey (MouseButton LeftButton) Up _ _ -> True; _ -> False }

rangeN :: Int -> [Int]                        -- 0, 1, …, n − 1
rangeN n = [0 .. n - 1]

sayN :: Float -> [String] -> Float -> Float -> RGB -> Picture     -- 折り返さない何行か（行の高さ lh）
sayN lh ls x y c = Pictures [ say s x (y + lh * i2f i) c 14 L | (i, s) <- ixs ls ]

rowsLR :: Float -> Float -> Float -> Float -> [(String, String, RGB)] -> Picture     -- 左に名前、右に値（x = 左はし、r = 右はし、行の高さ lh）
rowsLR x r y lh qs = Pictures [ Pictures [ sayFit a x (y + lh * i2f i) dimc 14 L (r - x - textW b 14 - 8), say b r (y + lh * i2f i) c 14 R ] | (i, (a, b, c)) <- ixs qs ]

overA :: Float -> RGB -> (Float, RGB)         -- かけ算の刷り方のかわり：白い紙の上では色 c、こい色の上ではもっとこくなる、透明度と色
overA k (r, g, b) = (255 * a * k, (f r, f g, f b))
  where { a = 1 - minimum [r, g, b, 254] / 255; f v = max 0 (255 - (255 - v) / a) }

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
-- ---- 網点（1 回だけ絵にして、使いまわす）。横 w・縦 h ピクセル、点の半径 r、間 gap、地の色と点の色
halftone :: Int -> Int -> Double -> Double -> RGB -> RGB -> Picture
halftone w h r gap bg c = pixelImage w h 1 (\px py ->
  let { x = i2d px + 0.5; y = i2d py + 0.5; j0 = floorI (y / (gap * 0.8) + 0.5)
      ; near1 j = let { dy = y - i2d j * gap * 0.8; u = x / gap - (if odd j then 0.5 else 0); dx = (u - i2d (floorI (u + 0.5))) * gap } in sqrt (dx * dx + dy * dy)
      ; d = min (near1 j0) (min (near1 (j0 - 1)) (near1 (j0 + 1))); (a, b, e) = mixCol bg c (r - d + 0.5); q v = fromIntegral (jsRound (f2d v)) :: Word8 }
  in (q a, q b, q e))

imgBox :: Int -> Int -> Picture -> Box -> Picture     -- 点の絵（横 nx、縦 ny）を、左上 (x, y)、幅 w、高さ h に
imgBox nx ny pic (x, y, w, h) = Translate (x + w / 2) (y + h / 2) (Scale (w / i2f nx) (negate h / i2f ny) pic)
handMark :: Float -> Float -> Float -> RGB -> Picture                    -- 矢印のしるし（合成の利用者の手もと。へこんだ形なので 3 つに分けて塗る）
handMark x y s c = Pictures (map (Color (col c) . Polygon . map p) [[(0, 0), (0, 1), (0.26, 0.77), (0.43, 0.7)], [(0, 0), (0.43, 0.7), (0.76, 0.69)], [(0.26, 0.77), (0.45, 1.14), (0.61, 1.06), (0.43, 0.7)]]
  ++ [ Color (col ink) (poly (map p [(0, 0), (0, 1), (0.26, 0.77), (0.45, 1.14), (0.61, 1.06), (0.43, 0.7), (0.76, 0.69)])) ])
  where p (a, b) = (x + a * s, y + b * s)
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
