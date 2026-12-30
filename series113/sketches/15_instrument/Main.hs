-- ============================================
-- 15 入力で楽器を作る ─ このシリーズの部品をつなぐ：なめらかさ（1€ フィルタ）・速さ・見つめる時間（注視のかわりに、とどまる）・一筆の身ぶり（$1）→ 音と光。
-- 「どの動きを、どの音に」を決めるのは、対応の表。1 つずつ（一対一）・たくさんから 1 つ（多対一）・たくさんからたくさん（多対多）で、同じ手が別の楽器になる。
-- 音 = 0.5 + 0.5 × Σ 重み × (2 × 動き − 1) ÷ max(1, Σ|重み|)。だから、どんな表でも 0〜1 をはみ出さない。
-- 音は 0.3 秒ずつのかけらにして、つなげて鳴らす（手の動きより少しおくれて聞こえる）。
-- マウス 動かす・とどまる　押してなぞる 身ぶり　1〜3 表　← → ます目　↑ ↓ 重み　Q 音 入／切（クリックでも入る）　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Art.Runtime (isTestMode)
import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (SomeException, try)
import Control.Monad (unless, when)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (foldl', sortBy)
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import Data.Ord (comparing)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

insN, outsN :: [String]                       -- 手の動きと、音・光
insN = ["across", "height", "speed", "turning", "staying"]
outsN = ["pitch", "brightness", "loudness", "vibrato", "light colour", "light spread"]

type Mat = [[Double]]

maps :: [(String, Mat)]                       -- ★ 対応の表（行 = 音と光、列 = 手の動き。−1〜1）
maps =
  [ ("one to one", [[1, 0, 0, 0, 0], [0, 1, 0, 0, 0], [0, 0, 1, 0, 0], [0, 0, 0, 1, 0], [1, 0, 0, 0, 0], [0, 0, 0, 0, 1]])
  , ("many to one", [[0.7, 0.3, 0, 0, 0], [0, 0.5, 0.5, 0, 0], [0, 0.3, 0.4, 0, 0.5], [0, 0, 0, 0.5, 0.5], [0.6, 0, 0.4, 0, 0], [0, 0, 0.4, 0.4, 0.4]])
  , ("many to many", [[0.8, 0.2, 0, -0.2, 0], [-0.3, 0.6, 0.4, 0.2, 0], [0.2, 0.2, 0.6, 0, 0.5], [0, -0.3, 0.2, 0.7, 0.4], [0.5, -0.4, 0.3, 0, 0.3], [0.2, 0, 0.5, 0.3, 0.8]]) ]

matOf :: Int -> Mat
matOf k = snd (at' maps k ("", []))

scales :: [(String, [Int])]                   -- ★ 身ぶりで変わる音の並び（1 オクターブを 12 に分けた番号）
scales = [("circle", [0, 2, 4, 7, 9]), ("V", [0, 3, 5, 7, 10]), ("triangle", [0, 2, 3, 7, 8]), ("wave", [0, 2, 5, 7, 10])]

mixOf :: Mat -> [Double] -> [Double]          -- 対応の表 × 手の動き → 音と光（0〜1）
mixOf m f = [ 0.5 + 0.5 * sumOf (zipWith (\v u -> v * (2 * clampv u 0 1 - 1)) r f) / max 1 (sumOf (map abs r)) | r <- m ]

rawG :: String -> [Pt]
rawG n = case n of
  "V" -> [(0, 0), (0.5, 1), (1, 0)]
  "triangle" -> [(0.5, 0), (0, 1), (1, 1), (0.5, 0)]
  "circle" -> [ let a = -pi / 2 - i / 48 * 2 * pi in (0.5 + 0.5 * cos a, 0.5 + 0.5 * sin a) | i <- [0 .. 48] ]
  _ -> [ (i / 48, 0.5 - 0.28 * sin (i / 48 * 4 * pi)) | i <- [0 .. 48] ]

tplsG :: [Tpl]                                -- 逆まわりの手本も足しておく（回転は消さない）
tplsG = concat [ Tpl n (norm (rawG n)) : [ Tpl n (norm (reverse (rawG n))) | n /= "V" ] | (n, _) <- scales ]

norm :: [Pt] -> Stroke
norm = dollarNorm False . U.fromList

pitchOf :: Double -> String -> Double         -- 0〜1 → 音の並びの中の高さ（ヘルツ）
pitchOf v sc = 196 * 2 ** (i2d (n `div` 5) + i2d (at' (fromMaybe [0] (lookup sc scales)) (n `mod` 5) 0) / 12)
  where n = jsRound (clampv v 0 1 * 12) :: Int

autoHand :: Double -> (Pt, Bool)              -- 合成の手：24 秒でひと回り。ただよう → 身ぶり → とどまる（場所と、身ぶりの途中か）
autoHand t
  | u < 3 = (base (i2d k * 6 + u), False)
  | u < 4.6 = let { r = at' strokesA k U.empty; v = smooth01 ((u - 3) / 1.6) * 59; i = min 58 (floorI v) } in (if U.length r < 60 then (0.5, 0.5) else place (mixPt (r U.! i) (r U.! (i + 1)) (v - i2d i)), u > 3.02)
  | otherwise = (maybe (0.5, 0.5) place (listToMaybe (reverse (rawG name))), False)
  where
    c = fmod t 24
    k = floorI (c / 6)
    u = c - 6 * i2d k
    name = at' gesturesA k "V"
    base q = (0.5 + 0.34 * sin (0.9 * q) + 0.09 * sin (2.9 * q), 0.5 + 0.28 * sin (1.3 * q + 1) + 0.1 * sin (3.7 * q))
    place (a, b) = (0.32 + a * 0.36, 0.27 + b * 0.46)

gesturesA :: [String]
gesturesA = ["V", "wave", "triangle", "circle"]

strokesA :: [Stroke]
strokesA = [ resampleN (U.fromList (rawG n)) 60 | n <- gesturesA ]

-- ---- 1/120 秒ごと：なめらかにして、5 つの動きをはかる
data Hand = Hand { fx, fy :: !Euro, hpos, spot :: !Pt, dir, stay :: !Double, i0, i1, i2, i3, i4 :: !Double }

hand0 :: Hand
hand0 = Hand euroNew euroNew (0.5, 0.5) (0.5, 0.5) 0 0 0.5 0.5 0 0 0

insOf :: Hand -> [Double]
insOf z = [i0 z, i1 z, i2 z, i3 z, i4 z]

moveHand :: Double -> Hand -> Pt -> Hand
moveHand te z (px, py) = Hand ex ey q sp a st (clampv (fst q) 0 1) (clampv (1 - snd q) 0 1) (to i2 (v / 1.6) 0.12) (to i3 (turn / 9) 0.25) (to i4 ((st - 0.35) / 1.2) 0.1)
  where
    ex = euroNext te 1.5 6 (fx z) px
    ey = euroNext te 1.5 6 (fy z) py
    q = (euX ex, euX ey)
    (dx, dy) = (fst q - fst (hpos z), snd q - snd (hpos z))
    v = hyp q (hpos z) / te
    a = if v > 0.05 then atan2 dy dx else dir z
    turn = abs (atan2 (sin (a - dir z)) (cos (a - dir z))) / te
    (sp, st) = if hyp q (spot z) > 0.035 then (q, 0) else (spot z, stay z + te)
    to f goal tau = f z + (clampv goal 0 1 - f z) * (1 - exp (negate te / tau))

data World = World
  { mapN :: !Int, mat :: !Mat, cell :: !(Int, Int), scaleN :: !String, hand :: !Hand, outs :: ![Double], trail :: ![(Pt, Double, Double)], tm, acc :: !Double   -- trail（場所, 色, 大きさ）は新しい順
  , said :: !(Maybe (String, Double)), gest :: !(Maybe [Pt]), rings :: ![(Double, Pt)], tPlay :: !Double, auto :: !Bool, com :: !Com }   -- gest = 描いている身ぶり（新しい順）

start15 :: Com -> World
start15 = World 0 (matOf 0) (0, 0) "circle" hand0 (replicate 6 0.5) [] 0 0 Nothing Nothing [] 0 True

main :: IO ()
main = runSketch (sketch "113-15 An instrument made of input" (start15 com0))
  { skBack = col milk
  , skStart = \_ -> printSelfTest selfTest >> pure (start15 com0)
  , skStep = \env dt w -> runW com w (step env (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "instrument" env (scene env w) >> pure w
      k -> runW com w (onEvent env ev k w, []) }

boxOf :: Env -> (Float, Float, Float, Float)  -- 手を動かす所
boxOf env = let (x, y, w, h) = plateOf env in (x, y, w, h * 0.7)

here :: Env -> Pt
here env = let { (mx, my) = mouseP env; (x, y, w, h) = boxOf env } in (f2d ((mx - x) / w), f2d ((my - y) / h))

setMap :: Int -> World -> World
setMap k w = w { mapN = k, mat = matOf k }

finish :: [Pt] -> World -> World              -- 身ぶりが終わった → 音の並びを変える（点数が低ければ、変えない）
finish p w
  | length p < 5 || pathLen s < 0.25 = w
  | ((n, v) : _) <- dollarRank False tplsG s = if v < 0.72 then w { said = Just ("?", tm w) } else w { scaleN = n, said = Just (n, tm w), rings = take 6 ((tm w, hpos (hand w)) : rings w) }
  | otherwise = w
  where s = U.fromList (reverse p)

step :: Env -> Double -> World -> (World, [Snd])
step env dt w0 = (w4 { tPlay = if play then now + piece else tPlay w4 }, [ Buf (voice now f0 (outs w4) (i4 (hand w4))) 22050 (0.12 + 0.4 * at' (outs w4) 2 0) 0 | play ])
  where
    now = nowS env
    w1 = w0 { tm = tm w0 + dt, acc = acc w0 + dt }
    k = floorI (tm w1 / 24) `mod` 3
    w2 = ticks (if auto w1 && mapN w1 /= k then setMap k w1 else w1)
    (mx, my) = here env
    ticks w | acc w < 1 / 120 = w
            | otherwise = ticks (tick w { acc = acc w - 1 / 120 })
    tick w
      | auto w = let { (p, g) = autoHand (tm w - acc w); v = if g then w { gest = Just (p : fromMaybe [] (gest w)) } else maybe w (\q -> (finish q w) { gest = Nothing }) (gest w) } in v { hand = moveHand (1 / 120) (hand v) p }
      | otherwise = w { hand = moveHand (1 / 120) (hand w) (clampv mx 0 1, clampv my 0 1) }
    o = zipWith (\v t -> v + (t - v) * ease dt 0.06) (outs w2) (mixOf (mat w2) (insOf (hand w2)))
    tr = take 160 ((hpos (hand w2), at' o 4 0.5, at' o 2 0.5) : trail w2)
    w4 = sumOf o `seq` length tr `seq` w2 { outs = o, trail = tr, rings = filter (\(t, _) -> tm w2 - t < 1.6) (rings w2) }
    f0 = pitchOf (at' o 0 0.5) (scaleN w2)
    play = cOn (com w4) && now >= tPlay w4

piece :: Double                               -- 音のかけら 1 つの長さ（秒）
piece = 0.3

voice :: Double -> Double -> [Double] -> Double -> Sig   -- 高さ f0 の音のかけら：倍音 5 つ（明るさで変わる）、ゆれ、とどまると 1.5 倍の音も。位相は時刻にそろえる
voice now f0 o st = U.generate n (\i -> let { t = now + i2d i / 22050; s = t - deep / (2 * pi * 5.5) * cos (2 * pi * 5.5 * t) } in edge i * U.foldl' (\q (m, a) -> q + a / tot * sin (2 * pi * f0 * m * s)) 0 ps)
  where
    n = floorI (22050 * (piece + 0.06))
    b = at' o 1 0.5
    deep = 0.012 * at' o 3 0
    ps = U.fromList ([ (m, (0.12 + 0.6 * b) ** (m - 1)) | m <- [1 .. 5] ] ++ [ (1.5, 0.5 * st) | st > 0.5 ])
    tot = U.sum (U.map snd ps)
    edge i = clampv (min (i2d i) (i2d (n - 1 - i)) / (0.06 * 22050)) 0 1

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w
  | Just p <- clickOf env ev = let v = w { com = firstClick (com w) } in if inBox p (boxOf env) then v { auto = False, gest = Just [here env] } else v
  | motionOf ev = if auto w then (if envFrame env > 5 && inBox (mouseP env) (boxOf env) then w { auto = False, gest = Nothing } else w) else maybe w (\q -> w { gest = Just (take 600 (here env : q)) }) (gest w)
  | releaseOf ev = if auto w then w else maybe w (\q -> (finish q w) { gest = Nothing }) (gest w)
  | otherwise = case k of
      Ch 'q' -> w { com = toggleSound (com w) }
      Ch 'a' -> w { auto = not (auto w), gest = Nothing }
      Ch 'r' -> start15 (com w)
      ArrL -> m { cell = move 29 }
      ArrR -> m { cell = move 1 }
      ArrU -> m { mat = nudge 0.1 }
      ArrD -> m { mat = nudge (-0.1) }
      _ | digitOf k >= 1 && digitOf k <= 3 -> setMap (digitOf k - 1) m
      _ -> w
  where
    m = if auto w then w { auto = False, gest = Nothing } else w
    (ci, cj) = cell w
    move d = ((ci * 5 + cj + d) `mod` 30) `divMod` 5
    nudge d = modifyAt ci (modifyAt cj (\v -> clampv (i2d (jsRound ((v + d) * 10)) / 10) (-1) 1)) (mat w)

tint :: Double -> RGB                         -- 0〜1 → 青・緑・だいだい
tint v = if v < 0.5 then mixCol (90, 170, 230) (150, 224, 190) (v * 2) else mixCol (150, 224, 190) (250, 170, 90) (v * 2 - 1)

scene :: Env -> World -> Picture
scene env w = view env (
  [ milkBg env
  , hudTitle env "An instrument made of input" "MOUSE move, stay   PRESS AND DRAW gesture   1-3 table   LEFT RIGHT cell   UP DOWN weight   Q sound on / off   A auto   R restart   S save"
  , boardBox x y wd h (
      [ clipBox x y wd ph' 16 (
          concat [ [ softDot lx (y + ph' / 2) 90 c (0.35 + 0.4 * at' o 2 0) | on ] ++ [ linePA (if on then 255 else 70) (if on then 4 else 2) (if on then c else (120, 176, 176)) [ (lx + bend * sin (u * pi), y + 24 + u * (ph' - 48)) | u <- if on then [0, 0.05 .. 1] else [0, 1] ] ]
                 | i <- [0 .. 12 :: Int], let { lx = x + 24 + i2f i * (wd - 48) / 12; on = jsRound (clampv (at' o 0 0) 0 1 * 12) == i; bend = if on then d2f (7 * at' o 2 0 * sin (tm w * 38)) else 0 } ]
          ++ [ softDot hx hy (50 + 210 * d2f (at' o 5 0)) c 0.85 ]
          ++ [ seg (200 * u) (2 + 9 * d2f v * u) (tint q) (fst a) (snd a) (fst b) (snd b) | (i, ((p1, _, _), (p2, q, v))) <- zip [1 :: Int ..] (zip old (drop 1 old)), let { a = onB p1; b = onB p2; u = i2f i / i2f (length old) } ]
          ++ [ ringAt (255 * (1 - u)) 4 lemon a b (60 + 420 * u) | (t, p) <- rings w, let { u = d2f (min 1 ((tm w - t) / 1.6)); (a, b) = onB p } ]
          ++ [ dashA 230 4 (255, 255, 255) 9 7 (map onB (reverse q)) | Just q <- [gest w], length q > 1 ]
          ++ [ pieRing 6 lemon hx hy 58 (i4 z) | i4 z > 0.02 ] ++ [ fingerAt hx hy (isJust (gest w)) 1 ])
      , say ((if auto w then "synthetic hand" else "your hand") ++ (if isJust (gest w) then ": drawing a gesture" else if i4 z > 0.3 then ": staying" else "")) (x + 22) (y + 30) pale 14 L ]
      ++ [ say (if n == "?" then "gesture: not recognized" else "gesture \"" ++ n ++ "\" -> new scale") (x + wd - 22) (y + 30) lemon 16 R | Just (n, t) <- [said w], tm w - t < 2.4 ]
      -- ---- 下：動き（左）→ 音と光（右）を結ぶ線。太さ = 重み
      ++ [ roundA 170 (4, 26, 32) 16 x py wd (h * 0.3) ]
      ++ [ linePA (255 * (if (i, j) == cell w then 1 else 0.3 + 0.5 * d2f (abs (2 * at' f j 0 - 1)))) (1 + 7 * d2f (abs v)) (if v > 0 then lemon else (244, 140, 96)) (bez 20 (lx, yi j) ((lx + ox) / 2, yi j) ((lx + ox) / 2, yo i) (ox, yo i)) | (i, r) <- ixs (mat w), (j, v) <- ixs r, abs v >= 0.01 ]
      ++ [ Pictures [say s (x + 22) (yi j + 5) pale 14 L, hbar (x + 90) (yi j - 6) 84 12 (at' f j 0) (130, 200, 200)] | (j, s) <- ixs insN ]
      ++ [ Pictures [say s (ox + 14) (yo i + 5) pale 14 L, hbar (ox + 104) (yo i - 6) 122 12 (at' o i 0) (if i > 3 then c else lemon)] | (i, s) <- ixs outsN ])
  , say (show (mapN w + 1) ++ "  " ++ fst (at' maps (mapN w) ("", [])) ++ (if mat w /= matOf (mapN w) then " (edited)" else "")) rx 114 copper 19 L, sayFit "table (rows = sound and light, columns = hand)" rx 140 dimc 14 L rw ]
  ++ [ sayFit s (rx + 82 + cw * (i2f j + 0.5)) (my - 9) dimc 14 C (cw - 4) | (j, s) <- ixs insN ]
  ++ [ Pictures (sayFit s rx (my + ch * (i2f i + 0.62)) ink 14 L 78 : [ Pictures ([ roundA 255 (mixCol panelc (if v >= 0 then teal else copper) (abs v)) 5 a b (cw - 4) (ch - 4), frameR (if on then 2.5 else 1) (if on then ink else linec) 5 a b (cw - 4) (ch - 4) ] ++ [ say (fmtN v 1) (rx + 82 + cw * (i2f j + 0.5)) (my + ch * (i2f i + 0.62)) (if abs v > 0.55 then panelc else ink) 14 C | abs v > 0.01 ])
         | (j, v) <- ixs r, let { on = (i, j) == cell w; a = rx + 82 + cw * i2f j + 2; b = my + ch * i2f i + 2 } ]) | (i, (s, r)) <- ixs (zip outsN (mat w)) ]
  ++ [ say ("sound " ++ fmtN (pitchOf (at' o 0 0.5) (scaleN w)) 0 ++ " Hz     scale \"" ++ scaleN w ++ "\"") rx yy ink 16 L ]
  ++ [ Pictures [glassKey (bx + 2) (yy + 14) (rw / 4 - 8) 62 (if n == scaleN w then 1 else 0) 9, lineP 3 teal [ (bx + rw / 8 - 2 + (d2f a - 0.5) * 32, yy + 36 + (d2f b - 0.5) * 28) | (a, b) <- rawG n ], say n (bx + rw / 8 - 2) (yy + 71) ink 14 C] | (k, (n, _)) <- ixs scales, let bx = rx + i2f k * rw / 4 ]
  ++ [ sayBox "A gesture is an event (it changes the scale). The others are values that go on (they always act on the sound). One to one is easy to understand. Many to many takes time to learn, but may feel richer in the hand." rx (yy + 108) rw dimc
     , soundBadge env (com w), autoBadge env (auto w), drawSelfTest env ])
  where
    (x, y, wd, h) = plateOf env
    (rx, rw) = sideOf env
    ph' = h * 0.7
    py = y + ph'
    o = outs w
    z = hand w
    f = insOf z
    c = tint (at' o 4 0.5)
    onB (a, b) = (x + d2f a * wd, y + d2f b * ph')
    (hx, hy) = onB (hpos z)
    old = reverse (trail w)
    (lx, ox) = (x + 180, x + wd - 250)
    yi j = py + 14 + (h * 0.3 - 26) / 5 * (i2f j + 0.5)
    yo i = py + 14 + (h * 0.3 - 26) / 6 * (i2f i + 0.5)
    (cw, ch, my) = ((rw - 82) / 5, min 38 (envH env * 0.34 / 6), 176)
    yy = my + 6 * ch + 34

-- ---------- やってみよう ----------
-- 1. 1・2・3 の表で、同じ動きをしてみよう。どれが、すぐわかる？ どれが、あきない？
-- 2. 光だけを見て、音を止めて（Q）遊んでみよう。音が聞こえにくい人にも、楽器の様子が伝わる？
-- 3. ← → でます目をえらび、↑ ↓ で重みを変えて、自分の楽器を作ろう。重みを − にすると？
-- 4. ★ scales の並びを変えよう。小さな動きしかしない人・大きく動く人のために、どの動きを使う？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("どんな表・どんな動きでも、音と光の値は 0〜1 の中", and (withSeed 15 (replicateR 400 (do { m <- replicateR 6 (fmap (map (\v -> 2 * v - 1)) (replicateR 5 rnd)); q <- replicateR 5 rnd; pure (all (\v -> v >= -1e-12 && v <= 1 + 1e-12) (mixOf m (map (\v -> 3 * v - 1) q))) }))))
  , ("一対一の表では、動きの値が、そのまま出てくる", and [ near (at' (mixOf (matOf 0) f) i 9) (at' f i 0) 1e-9 | i <- [0 .. 3] ] && near (at' (mixOf (matOf 0) f) 5 9) 0.1 1e-9)
  , ("動きがどれもまん中なら、どの表でも、まん中の音", and [ near v 0.5 1e-9 | (_, m) <- maps, v <- mixOf m (replicate 5 0.5) ])
  , ("一対一は、1 つの音に効く動きが 1 つだけ。多対多では、1 つの動きが 4 つ以上の音と光に効く", rows (matOf 0) == 1 && rows (matOf 2) >= 4 && affect (matOf 2) >= 4)
  , ("4 つの身ぶりは、場所と大きさを変えても、逆まわりでも見分けられる", and [ top tplsG p == Just n && top (tplsG ++ [ Tpl "V" (norm (reverse (rawG "V"))) | n == "V" ]) (U.reverse p) == Just n | (n, _) <- scales, let p = U.map (\(a, b) -> (a * 0.3 + 0.2, b * 0.35 + 0.1)) (resampleN (U.fromList (rawG n)) 50) ])
  , ("音の高さは、右へ行くほど高く、いつも、えらんだ並びの中にある", and [ and (zipWith (<) vs (drop 1 vs)) && all (\v -> (jsRound (12 * logBase 2 (v / 196)) `mod` 12) `elem` sc) vs | (n, sc) <- scales, let vs = [ pitchOf (i2d i / 12) n | i <- [0 .. 12 :: Int] ] ] && pitchOf 9 "circle" < 1000)
  , ("とどまると「とどまる」が上がり、動くと下がって「速さ」が上がる", i4 a > 0.8 && i2 a < 0.02 && i4 b < 0.2 && i2 b > 0.4) ]
  where
    f = [0.2, 0.9, 0.4, 0.7, 0.1]
    rows = foldl' max 0 . map (length . filter (/= 0))
    affect m = foldl' max 0 [ length (filter id (zipWith (\p q -> abs (p - q) > 1e-9) (mixOf m (modifyAt j (+ 0.05) f)) (mixOf m f))) | j <- [0 .. 4] ]
    top ts p = fmap fst (listToMaybe (dollarRank False ts p))
    go = foldl' (moveHand (1 / 120))
    a = go hand0 (replicate 240 (0.3, 0.4))
    b = go a [ (0.3 + i2d i * 0.01, 0.4) | i <- [0 .. 59 :: Int] ]

-- ==================================================
-- ここから下は「入力の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（電子部品とガラス：深い青緑の基板、銅の線、乳白のガラス、レモン色の信号）
type RGB = (Float, Float, Float)

milk, pale, ink, teal, copper, orange', lemon, plum, skyb, okc, badc, dimc, panelc, linec :: RGB
milk = (226, 237, 234)                        -- 背景（乳白のガラス）
pale = (222, 240, 236)                        -- 暗い所の文字
ink = (14, 50, 58)                            -- 文字
teal = (16, 108, 114)
copper = (184, 92, 44)
orange' = (244, 160, 108)                     -- 暗い所の銅色
lemon = (240, 214, 66)
plum = (126, 82, 140)
skyb = (56, 122, 178)
okc = (16, 116, 78)
badc = (192, 40, 46)
dimc = (76, 100, 104)
panelc = (247, 252, 250)
linec = (184, 207, 203)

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

-- 乳白のガラスの机（ふつうの大きさのときは 1 回だけ作って使いまわす）
milkBg :: Env -> Picture
milkBg env = if envW env == 1280 && envH env == 800 then milk1280 else milkOf (envW env) (envH env)

milk1280 :: Picture
milk1280 = milkOf 1280 800

milkOf :: Float -> Float -> Picture
milkOf w h = gradPoly 60 (0, 0) (w, h) (col . tone) [(0, 0), (w, 0), (w, h), (0, h)]
  where c0 = mixCol milk (255, 255, 255) 0.85
        c1 = mixCol milk (232, 242, 239) 0.2
        c2 = mixCol milk (176, 204, 200) 0.55
        tone t = if t < 0.5 then mixCol c0 c1 (t * 2) else mixCol c1 c2 (t * 2 - 1)

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ boxA 255 copper 0 20 12 26, say t 30 41 ink 21 L, sayFit s 30 66 dimc 14 L (envW env - 60) ]

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: back to auto)") (envW env - 40) (envH env - 14) (if on then copper else dimc) 14 R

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

motionOf, releaseOf :: Event -> Bool          -- マウスが動いた、左ボタンを離した
motionOf ev = case ev of { EventMotion _ -> True; _ -> False }
releaseOf ev = case ev of { EventKey (MouseButton LeftButton) Up _ _ -> True; _ -> False }

mouseP :: Env -> (Float, Float)               -- いまのマウスの位置（p5.js の mouseX, mouseY）
mouseP env = mouseXY env (envMouse env)

plateOf :: Env -> (Float, Float, Float, Float)   -- 左の基板の、左・上・幅・高さ
plateOf env = (40, 90, envW env * 0.6, envH env - 138)

sideOf :: Env -> (Float, Float)               -- 右の列の、左の端と幅
sideOf env = let x = 40 + envW env * 0.6 + 46 in (x, envW env - x - 40)

putSide :: Float -> Float -> Float -> RGB -> Float -> String -> RGB -> Float -> String -> Picture   -- 左に名前、右に値
putSide rx rw y c1 s1 a c2 s2 b = Pictures [sayFit a rx y c1 s1 L (rw - textW b (max 14 s2) - 8), say b (rx + rw) y c2 s2 R]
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
-- ---- 絵の道具：基板・ガラスのボタン・指・矢印
boardBox :: Float -> Float -> Float -> Float -> [Picture] -> Picture      -- 基板の上に絵 ps を描く
boardBox x y w h ps = Pictures (bg : ps ++ [frameR 1.5 linec 16 x y w h])
  where bg = if abs (x - 40) + abs (y - 90) + abs (w - 768) + abs (h - 662) < 0.1 then boardBig else boardBg x y w h

boardBig :: Picture                           -- ふつうの大きさのときは、1 回だけ作って使いまわす
boardBig = boardBg 40 90 768 662

boardBg :: Float -> Float -> Float -> Float -> Picture   -- 深い青緑の板と、銅の配線、はんだの点
boardBg x y w h = Pictures [ gradPoly 40 (x, y) (x + w, y + h) (col . mixCol (16, 76, 82) (6, 40, 48)) (roundPts 16 x y w h), clipBox x y w h 16 (concatMap wire [0 .. 8]) ]
  where
    wire :: Int -> [Picture]
    wire i = [ linePA 43 3 cu [(x - 5, b), (a, b), (a + 39, b + d * 39), (a + 39, if d > 0 then y + h + 5 else y - 5)], dotA 61 cu a b 12 ]
      where { a = x + w * d2f (fmod (i2d i * 0.618 + 0.05) 1); b = y + h * d2f (fmod (i2d i * 0.382 + 0.12) 1); d = if odd i then 1 else -1 }
    cu = (206, 132, 82)

glassKey :: Float -> Float -> Float -> Float -> Double -> Float -> Picture   -- ガラスのボタン（on = 光り方 0〜1、r = 角のまるみ）
glassKey x y w h on r = Pictures (
  [ roundA (d2f (34 * on)) lemon (r + g) (x - g) (y - g) (w + 2 * g) (h + 2 * g) | on > 0.02, g <- [12, 9, 6, 3] ]
  ++ [ roundA 236 (mixCol (206, 228, 224) lemon on) r x y w h, roundA 110 (255, 255, 255) (r - 2) (x + 3) (y + 3) (w - 6) (max 2 (h * 0.3)) ])

fingerAt :: Float -> Float -> Bool -> Float -> Picture   -- ガラスごしに見る指先（down = 押している、s = 大きさ）
fingerAt x y down s = Pictures (
  (if down then [ softDot x y (46 * s) lemon 0.75, ringAt 255 2.5 lemon x y (42 * s) ] else [])
  ++ [ ell 60 (0, 20, 24) (x + 3) (y + (if down then 2 else 8)) (28 * s) (30 * s), ell (if down then 245 else 190) (238, 196, 160) x y (27 * s) (30 * s), ell 170 (255, 236, 220) x (y - 5 * s) (15 * s) (13 * s) ])

arrowCur :: Float -> Float -> Float -> RGB -> Picture    -- 矢印のカーソル（先が (x, y)）。へこんだ形なので、3 角と 4 角に分けて塗る
arrowCur x y s c = Pictures [ Color (col c) (Pictures (map (Polygon . map p) [[o, b, e], [o, e, k], [o, k, m], [e, f, g, k]])), lineP 1.6 ink (map p [o, b, e, f, g, k, m, o]) ]
  where { p (a, q) = (x + a * s, y + q * s); o = (0, 0); b = (0, 17); e = (4, 13.4); f = (7, 19.6); g = (9.8, 18.3); k = (6.9, 12.3); m = (12.3, 12) }

inBox :: (Float, Float) -> (Float, Float, Float, Float) -> Bool
inBox (px, py) (x, y, w, h) = px >= x && px <= x + w && py >= y && py <= y + h

dashA :: Float -> Float -> RGB -> Float -> Float -> [(Float, Float)] -> Picture   -- 点線の折れ線（線 on、すき間 off）
dashA a wt c on off = Pictures . go 0
  where
    go ph (p@(x1, y1) : q@(x2, y2) : rest)
      | l < 1e-4 = go ph (p : rest)
      | otherwise = [ seg a wt c (x1 + (x2 - x1) * u / l) (y1 + (y2 - y1) * u / l) (x1 + (x2 - x1) * v / l) (y1 + (y2 - y1) * v / l) | k <- [0 .. floor ((ph + l) / per) :: Int], let { u = max 0 (i2f k * per - ph); v = min l (i2f k * per + on - ph) }, v > u ] ++ go (wrapF per (ph + l)) (q : rest)
      where l = dist2 p q
    go _ _ = []
    per = on + off

roundLine :: Float -> RGB -> [(Float, Float)] -> Picture  -- 角のまるい太い折れ線
roundLine wt c ps = Pictures (lineP wt c ps : [ dotA 255 c x y wt | (x, y) <- ps ])

pieRing :: Float -> RGB -> Float -> Float -> Float -> Double -> Picture   -- 上から右まわりに、frac（0〜1）だけうまる輪（直径 d）
pieRing wt c x y d frac = if frac > 0.01 then linePA 255 wt c (arcPts x y d d (-pi / 2) (-pi / 2 + 2 * pi * min 1 frac)) else Blank

legend :: Float -> Float -> [(RGB, String)] -> Picture
legend x y its = Pictures [ Pictures [seg 255 3 c x yy (x + 18) yy, sayFit s (x + 26) (yy + 5) ink 14 L 360] | (i, (c, s)) <- ixs its, let yy = y + 20 * i2f i ]

minJerk :: Double -> Double                   -- なめらかな動き 0 → 1（10u³ − 15u⁴ + 6u⁵）
minJerk u0 = let u = clampv u0 0 1 in u * u * u * (10 - 15 * u + 6 * u * u)
-- ---- 点と線（計算は Double。線は Stroke = 点の並び）
type Pt = (Double, Double)
type Stroke = U.Vector Pt

hyp :: Pt -> Pt -> Double                     -- 2 点のへだたり
hyp (a, b) (c, d) = sqrt ((a - c) * (a - c) + (b - d) * (b - d))

mixPt :: Pt -> Pt -> Double -> Pt             -- 2 点のあいだ
mixPt (a, b) (c, d) u = (a + (c - a) * u, b + (d - b) * u)
-- ---- 線の道具：長さ・等しい間隔の点・重心
pathLen :: Stroke -> Double
pathLen p = if U.length p < 2 then 0 else U.sum (U.zipWith hyp (U.tail p) p)

resampleN :: Stroke -> Int -> Stroke          -- 折れ線を、道のりが等しい n 点に置きかえる（描いた速さは消える）
resampleN p n
  | U.null p = p
  | tot <= 0 = U.replicate n (U.head p)
  | otherwise = U.concat [U.take 1 p, U.unfoldrN (n - 2) next (1, 0, 1), U.singleton (U.last p)]
  where
    tot = pathLen p
    len = U.length p
    d j = hyp (p U.! j) (p U.! (j - 1))
    next (i, acc0, j0) =
      let goal = tot * i2d i / i2d (n - 1)
          walk !acc !j = if j < len - 1 && acc + d j < goal then walk (acc + d j) (j + 1) else (acc, j)
          (acc1, j1) = walk acc0 j0 :: (Double, Int)
          dj = d j1
          u = if dj > 0 then clampv ((goal - acc1) / dj) 0 1 else 0
      in Just (mixPt (p U.! (j1 - 1)) (p U.! j1) u, (i + 1 :: Int, acc1, j1))

centerOf :: Stroke -> Pt
centerOf p = let { n = i2d (max 1 (U.length p)); (a, b) = U.foldl' (\(!u, !v) (x, y) -> (u + x, v + y)) (0, 0) p } in (a / n, b / n)

turnPts :: Stroke -> Double -> Pt -> Stroke   -- 点 c のまわりに a だけ回す
turnPts p a (cx, cy) = U.map (\(x, y) -> (cx + (x - cx) * cs - (y - cy) * sn, cy + (x - cx) * sn + (y - cy) * cs)) p
  where { cs = cos a; sn = sin a }

meanGap :: Stroke -> Stroke -> Double         -- 同じ番号の点どうしの、へだたりの平均
meanGap p q = U.sum (U.zipWith hyp p q) / i2d (max 1 (U.length p))

boundsOf :: Stroke -> (Double, Double, Double, Double)   -- 左・右・上・下の端
boundsOf = U.foldl' (\(!a, !b, !c, !d) (x, y) -> (min a x, max b x, min c y, max d y)) (1e18, -1e18, 1e18, -1e18)

smoothPts :: Stroke -> Stroke                 -- となりとの平均で、角をまるくする（端は動かさない）
smoothPts p = U.imap (\i q -> if i > 0 && i < n - 1 then let { (a, b) = p U.! (i - 1); (x, y) = q; (c, d) = p U.! (i + 1) } in ((a + 2 * x + c) / 4, (b + 2 * y + d) / 4) else q) p
  where n = U.length p
-- ---- $1 認識器：点をそろえる → 回す → 大きさをそろえる → 比べる
dbox :: Double                                -- 正方形の大きさ
dbox = 250

dpts :: Int                                   -- そろえる点の数
dpts = 64

data Tpl = Tpl { tName :: !String, tPts :: !Stroke }

headAngle :: Stroke -> Double                 -- 重心から見た、始点の向き
headAngle q = if U.null q then 0 else let { (cx, cy) = centerOf q; (x, y) = U.head q } in atan2 (y - cy) (x - cx)

dollarNorm :: Bool -> Stroke -> Stroke        -- spin なら、始点の向きが 0 になるように回す
dollarNorm spin p = U.map (\(x, y) -> (x - cx, y - cy)) q2
  where
    q0 = resampleN p dpts
    q1 = if spin then turnPts q0 (negate (headAngle q0)) (centerOf q0) else q0
    (x0, x1, y0, y1) = boundsOf q1
    m = maximum [x1 - x0, y1 - y0, 1e-9]
    w = max (x1 - x0) (m * 0.02)
    h = max (y1 - y0) (m * 0.02)
    q2 = U.map (\(x, y) -> (x * dbox / w, y * dbox / h)) q1
    (cx, cy) = centerOf q2

dollarDist :: Stroke -> Stroke -> Double      -- いちばん合う角度（±45°、2° まで）を黄金分割でさがしたときの、へだたり
dollarDist p t = go (-pi / 4) (pi / 4) xa xb (f xa) (f xb)
  where
    g = (sqrt 5 - 1) / 2
    f r = meanGap (turnPts p r (0, 0)) t
    one a b = g * a + (1 - g) * b
    two a b = (1 - g) * a + g * b
    xa = one (-pi / 4) (pi / 4)
    xb = two (-pi / 4) (pi / 4)
    go !a !b !x1 !x2 !f1 !f2
      | abs (b - a) <= pi / 90 = min f1 f2
      | f1 < f2 = let x = one a x2 in go a x2 x x1 (f x) f1
      | otherwise = let x = two x1 b in go x1 b x2 x f2 (f x)

dollarRank :: Bool -> [Tpl] -> Stroke -> [(String, Double)]   -- 手本ごとの点数を、高い順に
dollarRank spin ts p = sortBy (comparing (negate . snd)) [ (tName t, 1 - dollarDist q (tPts t) / (0.5 * sqrt 2 * dbox)) | t <- ts ]
  where q = dollarNorm spin p
-- ---- 1€ フィルタ（β = 0 なら、ただの一定の低域フィルタ）
alphaFc :: Double -> Double -> Double         -- 境目の周波数 fc と、測る間隔 te [秒] → 新しい値をまぜる割合
alphaFc fc te = let tau' = 1 / (2 * pi * fc) in 1 / (1 + tau' / te)

data Euro = Euro { euOn :: !Bool, euX, euRaw, euDx :: !Double }

euroNew :: Euro
euroNew = Euro False 0 0 0

euroNext :: Double -> Double -> Double -> Euro -> Double -> Euro   -- 間隔、はじめの fc、β、いまの状態、測った値 → 次の状態（euX がならした値）
euroNext te mincut beta f x
  | not (euOn f) = Euro True x x 0
  | otherwise = Euro True (euX f + alphaFc fc te * (x - euX f)) x dx
  where
    dx = euDx f + alphaFc 1 te * ((x - euRaw f) / te - euDx f)
    fc = mincut + beta * abs dx
-- ---- 共通のキーと、音の入り切り
data Com = Com { cAuto, cOn, cUsed, cQuit :: !Bool }     -- 自動デモ中か、音が入っているか、音を 1 度でも入れたか

com0 :: Com
com0 = Com True False False False

firstClick :: Com -> Com                      -- 最初のクリックで音が入る
firstClick c = if cUsed c then c else c { cOn = True, cUsed = True }

toggleSound :: Com -> Com
toggleSound c = c { cOn = not (cOn c), cUsed = True }

soundBadge :: Env -> Com -> Picture
soundBadge env c = say (if cOn c then "Sound: on (Q: off)" else if cUsed c then "Sound: off (Q: on)" else "Sound: off (click or Q: on; start with a low volume)") 250 (envH env - 14) (if cOn c then copper else dimc) 14 L

-- ---- 音の道具：波を計算して、一時フォルダーの WAV に書いてから鳴らす（Art.Sound の再生コマンドを使う）。全体の音量は小さめ
-- Buf 波・標本化周波数・音量・何秒後か　　Tone 成分・何秒後か・長さ・立ち上がり・音量
-- Bank 成分・いまの時刻・長さ・音量：鳴りつづける音の 1 かけら（かけらを順に鳴らす）　　Loop 波・標本化周波数・いまの時刻・長さ・音量：くり返す波の 1 かけら
data Snd = Buf Sig Double Double Double
         | Tone [(Double, Double)] Double Double Double Double
         | Bank [(Double, Double)] Double Double Double
         | Loop Sig Double Double Double Double

master :: Double                              -- ★ 全体の音量（0.1 以下にしておく）
master = 0.08

fadeC :: Double                               -- 鳴りつづける音のかけらの、はじめと終わりの、なめらかな部分 [秒]
fadeC = 0.06

sndCount :: IORef Int                         -- WAV は 48 個を順番に使いまわす（ファイルがふえつづけないように）
sndCount = unsafePerformIO (newIORef 0)
{-# NOINLINE sndCount #-}

-- 音が入っているときだけ鳴らす（自動テスト中は何もしない）。1 回に渡された音は、時刻のずれもふくめて 1 つの波にまぜてから鳴らす
playAll :: Com -> [Snd] -> IO ()
playAll c ss = unless (isTestMode || not (cOn c) || null ss) (playMix ss)

wakeSound :: Com -> Com -> IO ()              -- 音が入ったとき：無音を 1 つ鳴らして、一時フォルダーを用意する
wakeSound a b = when (cOn b && not (cOn a)) (playTone 22050 0 0.01 Sine)

runW :: (w -> Com) -> w -> (w, [Snd]) -> IO w  -- 新しい世界と、鳴らす音の一覧を受け取って、音を鳴らす
runW com old (w, ss) = w `seq` (wakeSound (com old) (com w) >> playAll (com w) ss >> pure w)

playMix :: [Snd] -> IO ()
playMix ss = do
  k <- atomicModifyIORef' sndCount (\n -> ((n + 1) `mod` 48, n + 1))
  tmp <- fmap (fromMaybe "/tmp") (lookupEnv "TMPDIR")
  -- playTone は「波形_周波数_音量_長さ.wav」があればそれを鳴らすので、同じ名前で自分の波を置く。
  -- 22050 Hz の正弦波は 22050 Hz の標本化では無音なので、置けなかったときも変な音は出ない
  let vk = i2f k / 100
      q v = show (round (v * 100 :: Float) :: Int)
      path = tmp ++ "/haskell-art-sound/Sine_" ++ q 22050 ++ "_" ++ q vk ++ "_" ++ q 0.01 ++ ".wav"
      put n = do                              -- 一時フォルダーがまだないときは、少し待ってやりなおす
        r <- try (BL.writeFile path (BB.toLazyByteString (mixWav ss))) :: IO (Either SomeException ())
        case r of { Left _ | n > (0 :: Int) -> threadDelay 60000 >> put (n - 1); _ -> pure () }
  _ <- forkIO (put 5 >> playTone 22050 vk 0.01 Sine)
  pure ()

mixWav :: [Snd] -> BB.Builder                 -- まぜる（標本化周波数は、はじめの音のものにそろえる。ちがうときは近い点を使う）
mixWav ss = case map render ss of
  [] -> mempty
  rs@((_, fs, _, _) : _) ->
    let ones = [ (U.length x, x, r / fs, vol, floorI (late * fs)) | (x, r, vol, late) <- rs ]
        n = foldl' max 0 [ d + floorI (i2d l / st) | (l, _, st, _, d) <- ones ]
        get l x st i = let j = if st == 1 then i else floorI (i2d i * st) in if j >= 0 && j < l then U.unsafeIndex x j else 0
        y = U.generate n (\i -> sumOf [ vol * get l x st (i - d) | (l, x, st, vol, d) <- ones ])
        top = U.foldl' (\a v -> max a (abs v)) 1.2 y     -- 大きくなりすぎるときは、割れないように全体を小さくする
    in wavOf (U.map (* (1.2 / top)) y) fs

render :: Snd -> (Sig, Double, Double, Double)   -- (波, 標本化周波数, 音量, 何秒後か)
render s = case s of
  Buf x fs vol late -> (x, fs, min 0.8 vol, late)
  Tone ps late dur atk vol ->                 -- atk 秒で立ち上がり、ゆっくり半分へ、最後は 0 へ
    let n = floorI (22050 * (dur * 1.4 + 0.1))
        tot = sumOf (map snd ps)
        t1 = max atk (dur * 0.8)
        body t = if t < atk then t / atk else 0.5 + 0.5 * exp ((atk - t) / (dur * 0.3))
        env t = if t < t1 then body t else body t1 * exp ((t1 - t) / (dur * 0.06 + 0.01))
        qs = U.fromList [ (2 * pi * f / 22050, a / tot) | (f, a) <- ps, f <= 9000 ]
    in (U.generate n (\i -> env (i2d i / 22050) * mixAt qs (i2d i)), 22050, if tot > 0 then min 0.6 vol else 0, late)
  Bank ps now len vol ->
    let n = floorI (22050 * (len + fadeC))
        tot = sumOf (map snd ps)
        qs = U.fromList [ (2 * pi * f / 22050, a / tot) | (f, a) <- ps, f <= 9000 ]
        i0 = i2d (floorI (now * 22050))       -- 時刻にそろえた位相なので、うなりの続きが次のかけらにつながる
    in (U.generate n (\i -> seam n 22050 i * mixAt qs (i0 + i2d i)), 22050, if tot > 0 then min 0.6 vol else 0, 0)
  Loop x fs now len vol ->
    let { n = floorI (fs * (len + fadeC)); m = max 1 (U.length x); i0 = floorI (now * fs) } in (U.generate n (\i -> if U.null x then 0 else seam n fs i * x U.! ((i0 + i) `mod` m)), fs, min 0.8 vol, 0)
  where
    mixAt qs i = U.foldl' (\q (w, a) -> q + a * sin (w * i)) 0 qs
    seam n fs i = clampv (min (i2d i) (i2d (n - 1 - i)) / (fadeC * fs)) 0 1

wavOf :: Sig -> Double -> BB.Builder          -- 16 ビット・モノラルの WAV
wavOf x fs = mconcat
  [ BB.string7 "RIFF", w32 (36 + bytes), BB.string7 "WAVEfmt ", w32 16, BB.word16LE 1, BB.word16LE 1, w32 rate, w32 (rate * 2), BB.word16LE 2, BB.word16LE 16
  , BB.string7 "data", w32 bytes, U.foldr (\v r -> BB.int16LE (fromIntegral (jsRound (32000 * soft (v * master)))) <> r) mempty x ]
  where
    rate = floorI fs
    bytes = 2 * U.length x
    w32 = BB.word32LE . fromIntegral
    soft v = clampv v (-0.1) 0.1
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
drawSelfTest env = say (selfTestLine selfTest) 30 (envH env - 14) (if all snd selfTest then okc else badc) 14 L
