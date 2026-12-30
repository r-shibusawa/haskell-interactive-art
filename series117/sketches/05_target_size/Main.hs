-- ============================================
-- 05 押せる大きさ ─ 手のふるえとねらいのずれで、指の着く所は散らばる。ボタンの大きさと間隔で、そこね方がどう変わるか。
-- 着く所のずれ = ねらいのずれ（正規分布、ばらつき σ）+ ふるえ（振れ幅 A の、行ったり来たり）。どちらも、この教材で決めた模型。
-- 「離したときに決まる」方式なら、ちがうボタンが光ったのを見て、指をずらしてやめられる。幅 24 と 44 は、WCAG 2.2 の AA と AAA の目安。
-- 1〜4 大きさ 16・24・32・44　← → 大きさ　↑↓ 間隔　Z X ふるえ　P 決まり方　左の画面をクリック 自分でも押す　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Monad (foldM, when)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl')
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

type P2 = (Double, Double)

aimS, saveP :: Double                         -- ★ ねらいのずれ σ（CSS ピクセル）、離す前に気づいてやめる割合（模型）
aimS = 5
saveP = 0.8

zoom :: Double                                -- 画面では 2.3 倍に拡大
zoom = 2.3

items :: [String]                             -- 朝市・図書・バス・天気・ごみ・公園・行事・防災・電話・地図・体操・相談
items = ["Market", "Library", "Bus", "Weather", "Waste", "Park", "Events", "Safety", "Phone", "Map", "Exercise", "Advice"]

-- ---- 着く所と、結果の割合
land :: Double -> Double -> Rand P2           -- ふるえのどの時に着くかは、くじ
land s a = do { x <- one; y <- one; pure (x, y) }
  where one = do { z <- randn; u <- rnd; pure (s * z + a * sin (2 * pi * u)) }

inside :: Double -> Double -> Double -> Double -> Double     -- 1 つの方向で、中心 c・幅 w の間に入る割合（ふるえの 1 往復で平均）
inside c w s a = sumOf [ normCdf ((c + w / 2 - m) / s) - normCdf ((c - w / 2 - m) / s) | i <- [0 .. 63 :: Int], let m = a * sin (2 * pi * (i2d i + 0.5) / 64) ] / 64

data Rates = Rates { rOk, rWrong, rNone, rStop :: !Double }     -- ねらいどおり・となり・すきま・離す前にやめた

rates :: Double -> Double -> Double -> Double -> Bool -> Rates
rates w gap s a up = if up then Rates ok (wrong * (1 - saveP)) none (wrong * saveP) else Rates ok wrong none 0
  where
    hit = inside 0 w s a
    anyB = sumOf [ inside (i2d k * (w + gap)) w s a | k <- [-6 .. 6 :: Int] ]
    ok = hit * hit
    wrong = anyB * anyB - ok
    none = 1 - anyB * anyB

whereIs :: P2 -> Double -> Double -> Int      -- 0 ねらい　1 となり　2 すきま
whereIs (x, y) w gap
  | abs (x - i2d i * p) > w / 2 || abs (y - i2d j * p) > w / 2 = 2
  | otherwise = if i == 0 && j == 0 then 0 else 1
  where { p = w + gap; i = jsRound (x / p); j = jsRound (y / p) }

result :: P2 -> Double -> Double -> Bool -> Rand Int     -- 3 = 離す前にやめた
result d w gap up = let k = whereIs d w gap in if k == 1 && up then fmap (\u -> if u < saveP then 3 else k) rnd else pure k

rule24 :: Double -> Double -> Bool            -- 24 の目安：小さくても、中心に置いた直径 24 の円が、となりのボタンや円に重ならなければよい（同じ大きさが並ぶとき）
rule24 w gap = w >= 24 || w + gap >= 24

shakeOf :: [P2] -> Double                     -- 散らばりから、ふるえの振れ幅を逆に求める（σ が分かっているとき）
shakeOf ds = sqrt (max 0 (2 * (meanOf [ (x * x + y * y) / 2 | (x, y) <- ds ] - aimS * aimS)))

data World = World
  { size0, gap0, shake0 :: !Double, up0 :: !Bool, dots :: ![(P2, Int)], nDot :: !Int, tally :: ![Int], mine :: ![P2], goal :: !(Int, Int)
  , clock, next :: !Double, rng :: !Rng, auto :: !Bool, curve :: [(Double, Rates)], nowR :: Rates }

wipe :: World -> World                        -- 設定が変わったら、記録を消して、曲線を計算し直す
wipe w = w { dots = [], nDot = 0, tally = [0, 0, 0, 0], next = 0, curve = [ (v, r v) | i <- [0 .. 24 :: Int], let v = 12 + 2 * i2d i ], nowR = r (size0 w) }
  where r v = rates v (gap0 w) aimS (shake0 w) (up0 w)

start05 :: World
start05 = wipe (World 24 8 8 True [] 0 [] [] (1, 1) 0 0 (rngOf 505) True [] (Rates 0 0 0 0))

main :: IO ()
main = runSketch (sketch "117-05 Target size" start05)
  { skBack = col board
  , skStart = \_ -> printSelfTest selfTest >> pure start05
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "target-size" env (scene env w) >> pure w
      k -> pure (onEvent env ev k w) }

step :: Double -> World -> World
step dt w0 = if next w2 <= 0 && nDot w2 < 400 then drop1 w2 else w2
  where
    t = clock w0 + dt
    v@(a, b, c, d) = at' [(24, 8, 8, True), (16, 2, 8, False), (16, 2, 8, True), (44, 8, 8, True), (16, 16, 8, True)] (phase t 6 5) (24, 8, 8, True)
    w1 | not (auto w0) = w0
       | v /= (size0 w0, gap0 w0, shake0 w0, up0 w0) = wipe w0 { clock = t, size0 = a, gap0 = b, shake0 = c, up0 = d }
       | otherwise = w0 { clock = t }
    w2 = w1 { next = next w1 - dt }

drop1 :: World -> World                       -- 合成の指が 1 回押す
drop1 w = w { next = 0.11, dots = (p, k) : dots w, nDot = n, tally = modifyAt k (+ 1) (tally w), goal = g, rng = r }
  where
    n = nDot w + 1
    ((p, k, g), r) = runRand (do { q <- land aimS (shake0 w); j <- result q (size0 w) (gap0 w) (up0 w); h <- if n `mod` 6 == 0 then (do { a <- rndInt 3; b <- rndInt 4; pure (a, b) }) else pure (goal w); pure (q, j, h) }) (rng w)

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w
  | Just (mx, my) <- clickOf env ev =
      let { v = viewOf env w; (cx, cy) = vC v; d = (f2d (mx - cx) / zoom, f2d (my - cy) / zoom); half = 2 * f2d (vP v) / zoom }
      in if abs (fst d) < half && abs (snd d) < half && mx < envW env * 0.44 + 14 then w { auto = False, mine = take 60 (d : (if auto w then [] else mine w)) } else w
  | otherwise = case k of
      Ch 'a' -> w { auto = not (auto w) }
      Ch 'r' -> start05
      ArrR -> set m { size0 = min 60 (size0 w + 4) }
      ArrL -> set m { size0 = max 12 (size0 w - 4) }
      ArrU -> set m { gap0 = min 24 (gap0 w + 2) }
      ArrD -> set m { gap0 = max 0 (gap0 w - 2) }
      Ch 'x' -> set m { shake0 = min 20 (shake0 w + 2) }
      Ch 'z' -> set m { shake0 = max 0 (shake0 w - 2) }
      Ch 'p' -> set m { up0 = not (up0 w) }
      _ | digitOf k >= 1 && digitOf k <= 4 -> set m { size0 = at' [16, 24, 32, 44] (digitOf k - 1) 24 }
      _ -> w
  where { m = w { auto = False }; set = wipe }

data View = View { vO, vC :: !(Float, Float), vP :: !Float, vNx, vNy, vR, vQ :: !Int }     -- 左上のボタン、ねらいのボタン、間かく、列と行の数、ねらいの行と列

viewOf :: Env -> World -> View
viewOf env w = View (ox, oy) (ox + i2f gc * p, oy + i2f gr * p) p nx ny gr gc
  where
    (sx, sy, sw, sh) = (46, 104, envW env * 0.44 - 32, envH env - 166)
    p = d2f ((size0 w + gap0 w) * zoom)
    g = d2f (gap0 w * zoom)
    fit v = clampI (floorI (f2d ((v + g) / p))) 2 6
    (nx, ny) = (fit (sw - 30), fit (sh - 210))
    ox = sx + sw / 2 - i2f (nx - 1) * p / 2
    oy = sy + 78 + (sh - 210) / 2 - i2f (ny - 1) * p / 2
    (gr, gc) = (fst (goal w) `mod` ny, snd (goal w) `mod` nx)

scene :: Env -> World -> Picture
scene env w = view env
  [ boardBg env
  , hudTitle env "Target size" "1-4 size 16, 24, 32, 44   LEFT RIGHT size   UP DOWN gap   Z X tremor   P when it counts   click the left screen to press too   A auto   R restart   S save"
  , drawTablet env w, drawSide env w (envW env * 0.44 + 52) 88 (envW env * 0.56 - 82) (envH env - 134)
  , note env "Sizes are CSS pixels. Aim error and tremor are a model made for this sketch, not anyone's hand.", autoBadge env (auto w), drawSelfTest env ]

n0 :: Double -> String
n0 v = fmtN v 0

drawTablet :: Env -> World -> Picture         -- 町の案内の画面（2.3 倍に拡大）
drawTablet env w = Pictures
  [ roundA 60 (60, 46, 30) 26 34 94 wd h, roundA 255 (mixCol ink kuri 0.2) 26 30 88 wd h
  , clipBox sx sy sw sh 14 (
      [ boxA 255 kami sx sy sw sh, boxA 255 mori sx sy sw 46, say "Town guide" (sx + 18) (sy + 31) kami 20 L, say ("size " ++ n0 (size0 w) ++ "   gap " ++ n0 (gap0 w)) (sx + sw - 16) (sy + 30) kami 14 R ]
      ++ [ button r q | r <- [0 .. vNy v - 1], q <- [0 .. vNx v - 1] ]
      ++ [ dot k (at2 d) | (d, k) <- reverse (take 90 (dots w)) ] ++ [ markEdge 3 x y 7 kuri kami | (x, y) <- map at2 (reverse (mine w)) ]
      ++ [ linePA 170 2 coral [ tip (t - i2d i / 90) | i <- [0 .. 39 :: Int] ], roundA 225 (238, 208, 178) 13 (tx - 13) ty 26 92, roundA 255 (250, 228, 208) 8 (tx - 9) (ty + 5) 18 18 ]
      ++ [ boxA 255 kami sx (sy + sh - 84) sw 84, seg 255 1 linec sx (sy + sh - 84) (sx + sw) (sy + sh - 84) ]
      ++ [ Pictures [dot k (lx, ly), say (s ++ "  " ++ show (at' (tally w) k 0)) (lx + 14) (ly + 5) ink 14 L]
         | (i, (k, s)) <- ixs [(0, "as aimed"), (1, "a neighbour is chosen"), (2, "gap (nothing happens)"), (3, "stopped before lifting")], let { lx = sx + 24 + i2f (i `mod` 2) * sw * 0.5; ly = sy + sh - 58 + i2f (i `div` 2) * 26 } ]
      ++ [ say ("diamond = your " ++ show (length (mine w)) ++ " presses (not saved)") (sx + sw / 2) (sy + sh - 92) kuri 14 C | not (null (mine w)) ]) ]
  where
    (wd, h) = (envW env * 0.44, envH env - 134)
    (sx, sy, sw, sh) = (46, 104, wd - 32, h - 32)
    v = viewOf env w
    ((ox, oy), (cx0, cy0)) = (vO v, vC v)
    z = d2f zoom
    s0 = d2f (size0 w) * z
    p0 = size0 w + gap0 w
    at2 (a, b) = (cx0 + d2f a * z, cy0 + d2f b * z)
    lit = case dots w of { (((a, b), k) : _) | next w > 0.02 && k /= 2 -> Just (jsRound (a / p0), jsRound (b / p0)); _ -> Nothing }
    button r q =
      let { cx = ox + i2f q * vP v; cy = oy + i2f r * vP v; g = r == vR v && q == vQ v; hot = lit == Just (q - vQ v, r - vR v); n = r * vNx v + q }
      in Pictures (
        [ roundA 255 (if g then hima else if hot then (240, 196, 184) else (230, 224, 212)) (s0 * 0.16) (cx - s0 / 2) (cy - s0 / 2) s0 s0 ]
        ++ [ frameR 2.5 ink (s0 * 0.16) (cx - s0 / 2) (cy - s0 / 2) s0 s0 | g ] ++ [ markShape (n `mod` 5) cx (cy - (if s0 > 60 then s0 * 0.12 else 0)) (s0 * 0.2) (if g then ink else (120, 112, 102)) ]
        ++ [ sayFit (at' items (n `mod` 12) "") cx (cy + s0 * 0.36) ink (max 14 (min 16 (s0 * 0.2))) C (s0 - 6) | s0 > 60 ]
        ++ [ ringAt 255 1.4 (if rule24 (size0 w) (gap0 w) then okc else badc) cx cy (24 * z) | size0 w < 24 ])
    dot k (x, y) = case k of { 0 -> markShape 0 x y 4 okc; 1 -> markShape 5 x y 6 badc; 2 -> ringO 1.5 7 dimc x y; _ -> markShape 2 x y 5 sora }
    t = nowS env
    amp = shake0 w
    tip u = at2 (amp * sin (2 * pi * 1.6 * u), amp * sin (2 * pi * 1.13 * u + 1))
    (tx, ty) = tip t

drawSide :: Env -> World -> Float -> Float -> Float -> Float -> Picture
drawSide _ w x y wd h = Pictures (
  [ sheet x y wd h1 ("Size and the rate of missing (gap " ++ n0 (gap0 w) ++ ", tremor " ++ n0 (shake0 w) ++ ")") hima, plotAxes g "size (CSS pixels)" "rate" [16, 24, 32, 44, 60] [0, 0.5, 1]
  , drawCurve g ink 3 [ (v, 1 - rOk r) | (v, r) <- curve w ], drawCurve g badc 3 [ (v, rWrong r) | (v, r) <- curve w ] ]
  ++ [ Pictures [dashSeg 255 1.5 mori (gX g v) (gy g) (gX g v) (gy g + gh g), say s (gX g v + 5) (gy g + 16) okc 14 L] | (v, s) <- [(24, "AA"), (44, "AAA")] ]
  ++ [ markEdge 0 mx (gY g (1 - rOk r0)) 7 ink kami, markEdge 5 mx (gY g (rWrong r0)) 8 badc kami
     , say "not as aimed" lx (y + 74) dimc 14 L, say "on one press" lx (y + 92) dimc 14 L, say (fmtN ((1 - rOk r0) * 100) 0 ++ " %") lx (y + 122) ink 26 L
     , say "neighbour hit" lx (y + 162) badc 14 L, say (fmtN (rWrong r0 * 100) 1 ++ " %") lx (y + 192) badc 26 L ]
  ++ (if n > 20 then [say "recorded so far" lx (y + 232) dimc 14 L, say (show (at' (tally w) 1 0) ++ " of " ++ show n) lx (y + 252) ink 14 L] else [])
  ++ [ sheet x yy hw h2 "When it counts (P)" coral ]
  ++ [ Pictures [roundA 255 (if on then mori else (236, 230, 220)) 6 bx (yy + 42) bw 34, say s (bx + bw / 2) (yy + 64) (if on then kami else ink) 14 C] | (i, s) <- ixs ["on touch", "on lift"], let { on = (i == 1) == up0 w; bx = x + 16 + i2f i * (hw - 32) / 2; bw = (hw - 32) / 2 - 6 } ]
  ++ [ sayBox (if up0 w then "Nothing is chosen until the finger lifts. If the wrong button lights, slide off and lift: it never happened." else "Chosen the moment it is touched. Noticing the mistake does not take it back.") (x + 16) (yy + 102) (hw - 32) ink ]
  ++ [ sayFit ("tremor from the spread: " ++ fmtN (shakeOf (map fst (dots w))) 1 ++ " (planted " ++ n0 (shake0 w) ++ ")") (x + 16) (yy + h2 - 18) dimc 14 L (hw - 32) | n > 40 ]
  ++ [ sheet zx yy hw h2 "Compared with WCAG 2.2" sora ]
  ++ [ Pictures [markShape (if ok then 0 else 5) (zx + 28) (yy + 58 + i2f i * 34) 8 (if ok then okc else badc), say (s ++ (if ok then "  met" else "  not met")) (zx + 46) (yy + 63 + i2f i * 34) (if ok then okc else badc) 15 L] | (i, (s, ok)) <- ixs [("24 x 24 (AA)", pass), ("44 x 44 (AAA)", size0 w >= 44)] ]
  ++ [ sayBox (if size0 w >= 24 then "At 24 or wider, this AA item is met at any gap. Meeting it does not make misses zero." else if pass then "Small, but far enough apart that circles of diameter 24 do not overlap: an exception allowed at AA."
                 else "Small, and so close that circles of diameter 24 overlap. Make the gap " ++ n0 (24 - size0 w) ++ " or more, or enlarge it.") (zx + 16) (yy + 128) (hw - 32) ink ])
  where
    h1 = h * 0.58
    h2 = h - h1 - 16
    g = G (x + 54) (y + 56) (wd - 200) (h1 - 112) 12 60 0 1
    r0 = nowR w
    mx = gX g (size0 w)
    lx = x + wd - 134
    n = nDot w
    yy = y + h1 + 16
    hw = (wd - 16) / 2
    zx = x + hw + 16
    pass = rule24 (size0 w) (gap0 w)

-- ---------- やってみよう ----------
-- 1. 大きさ 16 のまま、間隔だけ広げると、「neighbour hit」はどう減る？ すきまに落ちる割合は？
-- 2. P で「on touch」に変えると、赤い線はどれだけ上がる？
-- 3. ふるえを 16 にしたとき、そこねる割合が 1 割になる大きさは？
-- 4. ★ saveP（離す前に気づいてやめる割合）を 0.4 にすると？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("ねらい・となり・すきま・やめた の割合を足すと 1", and [ near (sum q) 1 1e-9 && minimum q > -1e-9 | w <- ws, g <- [0, 8], u <- [True, False], let q = four (rates w g aimS 8 u) ])
  , ("大きいほど、そこねる割合は減る", and [ rOk (rates b 8 aimS a True) > rOk (rates c 8 aimS a True) | a <- [0, 4, 12], (c, b) <- zip ws (drop 1 ws) ])
  , ("ふるえが大きいほど、そこねやすい", and [ rOk (rates w 8 aimS b True) < rOk (rates w 8 aimS a True) | w <- [16, 24, 44], (a, b) <- zip [2, 4, 8, 16] [4, 8, 16] ])
  , ("式の割合と、12000 回の種つきの試しが合う（3 通り）", fst seeded)
  , ("植えたふるえの振れ幅が、散らばりからもどる", snd seeded)
  , ("離したときに決まるほうが、となりが決まる割合は小さい。間隔を広げても減る", and [ rWrong b < rWrong a && near (rWrong b) (rWrong a * (1 - saveP)) 1e-12 && near (rOk b) (rOk a) 1e-9 && rWrong c < rWrong b | w <- [16, 24], let { a = rates w 4 aimS 8 False; b = rates w 4 aimS 8 True; c = rates w 16 aimS 8 True } ])
  , ("24 の目安の判定は、円の重なりを 1 つずつ調べた答えと同じ", and [ circ w g == rule24 w g | w <- map i2d [12 .. 30], g <- map i2d [0 .. 24] ] && not (rule24 16 4) && rule24 16 8) ]
  where
    ws = [12, 16, 24, 32, 44, 60]
    four r = [rOk r, rWrong r, rNone r, rStop r]
    seeded = withSeed 55 (do { a <- mapM try' [(16, 2, 8), (24, 8, 8), (44, 8, 14)]; b <- mapM (\s -> fmap (\v -> near v s 0.45) (spread s)) [4, 8, 14]; c <- spread 0; pure (and a, and b && c < 1) })
    try' (w, g, a) = do
      n <- foldM (\ !m _ -> do { d <- land aimS a; k <- result d w g True; pure (Map.insertWith (+) k (1 :: Int) m) }) Map.empty [1 .. 12000 :: Int]
      pure (and [ near (i2d (Map.findWithDefault 0 i n) / 12000) v 0.02 | (i, v) <- ixs (four (rates w g aimS a True)) ])
    spread s = do
      t <- foldM (\ !m _ -> fmap (\(p, q) -> m + (p * p + q * q) / 2) (land aimS s)) 0 [1 .. 12000 :: Int]
      pure (sqrt (max 0 (2 * (t / 12000 - aimS * aimS))))
    circ w g = w >= 24 || and [ not (hyp (i * p) (j * p) < 24 - 1e-9 || hyp (max 0 (abs i * p - w / 2)) (max 0 (abs j * p - w / 2)) < 12 - 1e-9) | i <- map i2d [-2 .. 2], j <- map i2d [-2 .. 2], i /= 0 || j /= 0 ] where p = w + g
    hyp a b = sqrt (a * a + b * b :: Double)

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（町の掲示板：あたたかい灰色、さんご色、深い緑、ひまわり色）
type RGB = (Float, Float, Float)

board, kami, ink, coral, mori, hima, sora, kuri, aka, dimc, linec, okc, badc, panelc :: RGB
board = (226, 220, 209)                       -- 掲示板
kami = (255, 252, 245)                        -- 紙
panelc = kami
ink = (44, 42, 40)                            -- 文字
coral = (224, 98, 76)                         -- さんご
mori = (28, 98, 76)                           -- 深緑
hima = (244, 186, 44)                         -- ひまわり
sora = (62, 114, 168)                         -- 空
kuri = (128, 90, 66)                          -- 栗
aka = (172, 46, 32)                           -- 強い文字
dimc = (88, 82, 76)                           -- 小さい文字
linec = (212, 204, 192)
okc = (18, 96, 62)
badc = (170, 36, 24)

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

-- 掲示板の地：うすい丸・三角・四角の模様（ふつうの大きさのときは 1 回だけ作って使いまわす）
boardBg :: Env -> Picture
boardBg env = if envW env == 1280 && envH env == 800 then board1280 else boardOf (envW env) (envH env)

board1280 :: Picture
board1280 = boardOf 1280 800

boardOf :: Float -> Float -> Picture
boardOf w h = Pictures (boxA 255 board 0 0 w h : [ Translate x y tile | x <- takeWhile (< w) (iterate (+ 120) 0), y <- takeWhile (< h) (iterate (+ 80) 0) ])
  where
    g = colA 26 (120, 100, 76)
    tile = Color g (Pictures [Translate 20 20 (disc 5), Polygon [(56, 56), (65, 56), (65, 65), (56, 65)], Polygon [(100, 14), (106, 25), (94, 25)], Polygon [(20, 54), (26, 60), (20, 66), (14, 60)]])

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ boxA 255 coral 0 18 12 28, say t 30 41 ink 21 L, sayFit s 30 66 dimc 14 L (envW env - 60) ]

note :: Env -> String -> Picture              -- 左下の 1 行
note env s = sayFit s 30 (envH env - 14) dimc 14 L (envW env - 456)

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 226) (envH env - 14) (if on then aka else dimc) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> RGB -> Picture     -- 1 枚の張り紙（見出しと、画びょうの色）
sheet x y w h ttl pin = Pictures
  [ roundA 46 (60, 46, 30) 6 (x + 3) (y + 5) w h, roundA 255 kami 6 x y w h
  , dotA 60 (60, 46, 30) (x + w - 16) (y + 17) 12, dotA 255 pin (x + w - 18) (y + 14) 12, dotA 150 (255, 255, 255) (x + w - 20) (y + 12) 4
  , if null ttl then Blank else sayFit ttl (x + 16) (y + 26) ink 15 L (w - 50) ]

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

phase :: Double -> Double -> Int -> Int       -- 自動デモの番：時刻 t、1 つ per 秒、n 通りをくり返す
phase t per n = floorI (t / per) `mod` n

sayN :: Float -> [String] -> Float -> Float -> RGB -> Picture     -- 折り返さない何行か（行の高さ lh）
sayN lh ls x y c = Pictures [ say s x (y + lh * i2f i) c 14 L | (i, s) <- ixs ls ]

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
-- ---- 形と模様（色だけに頼らないしるし）
markShape :: Int -> Float -> Float -> Float -> RGB -> Picture     -- k = 0 丸　1 四角　2 三角　3 ひし形　4 星　5 十字
markShape k x y r c = Pictures (map (Color (col c)) (markPolys k x y r))

markPolys :: Int -> Float -> Float -> Float -> [Picture]          -- しるしの形（へこんだ形は、へこみのない形に分ける）
markPolys k x y r = case k `mod` 6 of
  0 -> [Translate x y (disc r)]
  1 -> [Polygon (roundPts (r * 0.15) (x - r * 0.88) (y - r * 0.88) (r * 1.76) (r * 1.76))]
  4 -> [ Polygon (map at4 [(0, 0), star (2 * i - 1), star (2 * i), star (2 * i + 1)]) | i <- [0 .. 4] ]
  5 -> [Polygon (map at4 [(-1, -0.36), (1, -0.36), (1, 0.36), (-1, 0.36)]), Polygon (map at4 [(-0.36, -1), (0.36, -1), (0.36, 1), (-0.36, 1)])]
  q -> [Polygon (map at4 (if q == 2 then [(0, -1.1), (1.06, 0.8), (-1.06, 0.8)] else [(0, -1.2), (1.05, 0), (0, 1.2), (-1.05, 0)]))]
  where
    at4 (a, b) = (x + a * r, y + b * r)
    star :: Int -> (Float, Float)
    star i = let { q = if odd i then 0.52 else 1.2; a = i2f i * pi / 5 } in (q * sin a, -q * cos a)

markEdge :: Int -> Float -> Float -> Float -> RGB -> RGB -> Picture  -- ふちどりのある、しるし
markEdge k x y r c edge = Pictures [markShape k x y (r + max 1 (r * 0.16) * (if k `mod` 6 >= 2 then 1.4 else 0.7)) edge, markShape k x y (r - 0.3) c]

ringO :: Float -> Float -> RGB -> Float -> Float -> Picture       -- 中の空いた丸（太さ wt、直径 d）
ringO wt d c x y = ringAt 255 wt c x y d

patBox :: Int -> Float -> Float -> Float -> Float -> RGB -> Picture  -- 模様つきの四角。k = 0 無地　1 ななめ線　2 点　3 横線　4 格子　5 逆のななめ線
patBox k x y w h c = patBoxG k x y w h c (mixCol c kami 0.62)

patBoxG :: Int -> Float -> Float -> Float -> Float -> RGB -> RGB -> Picture   -- 地の色も決める
patBoxG k0 x y w h c ground
  | w <= 0 || h <= 0 = Blank
  | k == 0 = boxA 255 c x y w h
  | otherwise = Pictures [boxA 255 ground x y w h, Color (col c) (Pictures (case k of { 1 -> up; 5 -> down; 4 -> up ++ down; 3 -> rows; _ -> dots }))]
  where
    k = k0 `mod` 6
    e = 2.12                                  -- 太さ 3 のななめ線の、横の半分の幅
    clipP ps = foldl' (flip cutBy) ps [\(a, _) -> a - x, \(a, _) -> x + w - a, \(_, b) -> b - y, \(_, b) -> y + h - b]
    poly' ps = [ Polygon q | let q = clipP ps, length q > 2 ]
    steps = takeWhile (< w + e) (iterate (+ 9) (-h))
    up = concat [ poly' [(x + i - e, y + h), (x + i + e, y + h), (x + i + h + e, y), (x + i + h - e, y)] | i <- steps ]
    down = concat [ poly' [(x + i - e, y), (x + i + e, y), (x + i + h + e, y + h), (x + i + h - e, y + h)] | i <- steps ]
    rows = concat [ poly' [(x, y + j - 1.5), (x + w, y + j - 1.5), (x + w, y + j + 1.5), (x, y + j + 1.5)] | j <- takeWhile (< h) (iterate (+ 8) 4) ]
    dots = concat [ poly' [ (x + i + 2.4 * cos a, y + j + 2.4 * sin a) | q <- [0 .. 7 :: Int], let a = i2f q * pi / 4 ]
                  | (r, j) <- zip [0 :: Int ..] (takeWhile (< h + 4) (iterate (+ 8) 5)), i <- takeWhile (< w + 4) (iterate (+ 10) (if odd r then 9 else 4)) ]
-- ---- 標準正規分布の、z より下の確率（誤差関数の近似。誤差は 1e-7 くらい）と、その逆（2 分探索）
normCdf :: Double -> Double
normCdf z = if z >= 0 then 1 - e / 2 else e / 2
  where
    x = abs z / sqrt 2
    t = 1 / (1 + 0.5 * x)
    e = t * exp (-x * x - 1.26551223 + t * foldr (\c s -> c + t * s) 0 [1.00002368, 0.37409196, 0.09678418, -0.18628806, 0.27886807, -1.13520398, 1.48851587, -0.82215223, 0.17087277])

normInv :: Double -> Double
normInv p = go (0 :: Int) (-8) 8
  where go i a b = let m = (a + b) / 2 in if i >= 60 then m else if normCdf m < p then go (i + 1) m b else go (i + 1) a m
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
  [ roundA 255 (250, 246, 237) 6 (gx g) (gy g) (gw g) (gh g), frameR 1 linec 6 (gx g) (gy g) (gw g) (gh g) ]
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
