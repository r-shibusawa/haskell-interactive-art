-- ============================================
-- 10 線をたばねる ─ 80 冊の本の「いっしょに借りられた」つながりが 280 本。まっすぐ結ぶと、もつれた毛糸玉になる。分野ごとに線をたばねると、流れが見えてくる。
-- 1 本の線は、本 → 分野 → まん中 → 分野 → 本 を通る、なめらかな曲線（B スプライン）。たばねる強さ β を 0 にすると、点を直線の上に引きもどして、まっすぐになる。
-- その代わり、重なった線は 1 本ずつ追えなくなる。追える割合（線のまん中の近くにいる線の数から計算）は、この教材で決めた模型。
-- ← → たばねる強さ　マウス 分野か本を選ぶとその線だけ　↑↓ 分野をえらぶ　N 新しいつながり　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Exception (evaluate)
import Control.Monad (forM_)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortBy)
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word32, Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

nGroup, nLeaf, nLink :: Int
nGroup = 8                                    -- 分野、
nLeaf = 10                                    -- 分野ごとの本、
nLink = 280                                   -- ★ 線の数

fields :: [String]
fields = ["stories", "nature", "history", "life", "arts", "maps", "science", "travel"]

tints :: [RGB]
tints = [(232, 116, 96), (136, 196, 116), (122, 170, 226), (236, 190, 92), (196, 150, 214), (104, 186, 184), (226, 150, 120), (170, 190, 120)]

type P2 = (Double, Double)
type Link = (Int, Int)

makeLinks :: Int -> [Link]                    -- 太い流れを 4 組植える。残りはでたらめ
makeLinks s = withSeed (2200 + s) (replicateR nLink (do
  u <- rnd
  (g, h) <- if u < 0.6 then fmap (\i -> at' [(0, 3), (1, 6), (2, 5), (4, 7)] i (0, 3)) (rndInt 4) else do { p <- rndInt nGroup; q <- rndInt nGroup; pure (p, q) }
  a <- rndInt nLeaf
  b <- rndInt nLeaf
  let { p = g * nLeaf + a; q = h * nLeaf + b }
  pure (p, if p == q then h * nLeaf + (q + 1) `mod` nLeaf else q)))

-- ---- 円の上の場所と、たばねた曲線（円の半径を 1 とする）
angOf :: Int -> Double
angOf i = (i2d (i `div` nLeaf) + 0.08 + 0.84 * (i2d (i `mod` nLeaf) + 0.5) / i2d nLeaf) / i2d nGroup * 2 * pi - pi / 2

leafAt, hubAt :: Int -> P2
leafAt i = let a = angOf i in (cos a, sin a)
hubAt g = let a = midAng g in (0.55 * cos a, 0.55 * sin a)       -- ★ 0.55 = 分野の点の、まん中からの遠さ

midAng :: Int -> Double
midAng g = (i2d g + 0.5) / i2d nGroup * 2 * pi - pi / 2

bendTo :: Link -> Double -> [P2]                -- 通り道の点を、β の分だけ残し、のこりは直線の上へ
bendTo (a, b) beta' = [ if i == 0 || i == n then v else (beta' * x + (1 - beta') * (px + (qx - px) * u), beta' * y + (1 - beta') * (py + (qy - py) * u)) | (i, v@(x, y)) <- ixs c, let u = i2d i / i2d n ]
  where
    (g, h) = (a `div` nLeaf, b `div` nLeaf)
    (p@(px, py), q@(qx, qy)) = (leafAt a, leafAt b)
    c = if g == h then [p, hubAt g, q] else [p, hubAt g, (0, 0), hubAt h, q]
    n = length c - 1

spline :: [P2] -> Double -> P2                -- はしを通る B スプライン（となりの点を、くり返しまぜて求める。点が 3 つなら 2 次、5 つなら 3 次）
spline c t = go 1 [ at' c j (0, 0) | j <- [k - p .. k] ]
  where
    n = length c
    p = min 3 (n - 1)
    kn i = clampv (i2d (i - p)) 0 (i2d (n - p)) / i2d (n - p)
    k = grow p
    grow m = if m < n - 1 && t >= kn (m + 1) then grow (m + 1) else m
    go r d | r > p = case d of { (v : _) -> v; [] -> (0, 0) }
           | otherwise = go (r + 1) (zipWith3 (mix r) [r ..] d (drop 1 d))
    mix r j (x0, y0) (x1, y1) = let { a = kn (j + k - p); b = kn (j + 1 + k - r); u = if b > a then (t - a) / (b - a) else 0 } in (x0 * (1 - u) + x1 * u, y0 * (1 - u) + y1 * u)

mixTab :: Int -> Int -> [[Double]]             -- 曲線の点は、通り道の点を決まった重みでまぜたもの。重みは、n 個の点ごとに 1 度だけ計算しておく
mixTab n m = at' (at' mixTabs (if m == 17 then 0 else 1) []) (if n == 3 then 0 else 1) []

mixTabs :: [[[[Double]]]]
mixTabs = [ [ mixS n m | n <- [3, 5] ] | m <- [17, 25] ]

mixS :: Int -> Int -> [[Double]]
mixS n m = [ [ fst (spline [ (if j == q then 1 else 0, 0) | q <- [0 .. n - 1] ] (i2d i / i2d (m - 1))) | j <- [0 .. n - 1] ] | i <- [0 .. m - 1] ]

pathOf :: Double -> Int -> Link -> [P2]       -- 曲線の上の n 個の点（17 か 25）
pathOf beta' n l = [ blend ws c 0 0 | ws <- mixTab (length c) n ]
  where
    c = bendTo l beta'
    blend (u : us) ((x, y) : ps) !p !q = blend us ps (p + u * x) (q + u * y)
    blend _ _ p q = (p, q)

-- ---- はかる：ぬられたます目の割合、いちばんこい 5 % のます目に入る線の割合、まん中で見分けられる割合
data Met = Met { inkM, topM, traceM :: !Double }

measure :: [[P2]] -> Met
measure ps = Met (i2d (length v) / disc) (sumOf (take (jsRound (disc * 0.05)) v) / U.sum cell) (U.sum (U.map near' mid) / i2d (length ps))
  where
    m = 90 :: Int
    cell = U.create (do
      c <- M.replicate (m * m) (0 :: Double)
      forM_ ps (\p -> forM_ (zip p (drop 1 p)) (\((x0, y0), (x1, y1)) -> do
        let { len = sqrt ((x1 - x0) * (x1 - x0) + (y1 - y0) * (y1 - y0)); k = max 1 (ceiling (len * 45)) :: Int; spot u = max 0 (min (m - 1) (floorI ((u + 1.01) / 2.02 * i2d m))) }
        forM_ [0 .. k - 1] (\i -> let u = (i2d i + 0.5) / i2d k in M.modify c (+ len / i2d k) (spot (y0 + (y1 - y0) * u) * m + spot (x0 + (x1 - x0) * u)))))
      pure c)
    v = sortBy (flip compare) (U.toList (U.filter (> 0) cell))
    disc = pi / 4 * i2d (m * m)
    mid = U.fromList [ q | p <- ps, q <- take 1 (drop ((length p - 1) `div` 2) p) ]
    near' (x, y) = 1 / i2d (U.length (U.filter (\(a, b) -> (a - x) * (a - x) + (b - y) * (b - y) < 0.03 * 0.03) mid))

betas :: [Double]                             -- グラフにする 11 通りの強さ
betas = [ i2d i / 10 * 0.99 | i <- [0 .. 10] ]

data World = World { auto :: !Bool, beta, goal, clock, made :: !Double, sel, seed :: !Int, grip :: !Bool, links :: ![Link], mets :: ![Met], curves :: ![[P2]], now :: !Met }

start10 :: World
start10 = load (World True 0 0.85 0 (-1) (-1) 1 False [] [] [] (Met 0 0 0))

load :: World -> World
load w = foldl' (\s q -> inkM q `seq` s) () ms `seq` w { links = ls, mets = ms, made = -1, now = measure (map (pathOf (beta w) 17) ls) }
  where { ls = makeLinks (seed w); ms = [ measure (map (pathOf b 17) ls) | b <- betas ] }

main :: IO ()
main = runSketch (sketch "114-10 Edge bundling" start10)
  { skBack = col yoru
  , skStart = \_ -> printSelfTest selfTest >> evaluate start10
  , skStep = \env dt w -> evaluate (step env (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "edge_bundling" env (scene env w) >> pure w
      k -> evaluate (onEvent env ev k w) }

step :: Env -> Double -> World -> World
step env dt w0
  | made w1 == b = w1
  | otherwise = w1 { made = b, curves = map (pathOf b 25) (links w1), now = if envFrame env `mod` 6 == 0 || b == goal w1 then measure (map (pathOf b 17) (links w1)) else now w1 }
  where
    c = clock w0 + dt
    t = fmod c 15
    w | auto w0 = w0 { clock = c, goal = if t < 2 then 0 else if t < 6 then 0.92 * (t - 2) / 4 else 0.92
                     , sel = if t > 9 && t < 14 then at' [0, 2, 4] (floorI (c / 15) `mod` 3) 0 + (if t > 11.5 then 1 else 0) else -1 }
      | otherwise = w0
    b0 = beta w + (goal w - beta w) * ease dt 0.12
    b = if abs (goal w - b0) < 0.002 then goal w else b0
    w1 = w { beta = b }

area :: Env -> Box
area env = (30, 84, envW env * 0.62, envH env - 130)

circleAt :: Env -> (Float, Float, Float)          -- 円の中心と半径
circleAt env = let (x, y, w, h) = area env in (x + w / 2, y + h / 2, min w h / 2 - 58)

data Hot = HotGroup !Int | HotLeaf !Int | HotNone

hotOf :: Env -> Hot                           -- マウスの下の分野か本
hotOf env
  | not (md > 0.93 && md < 1.25) = HotNone
  | md > 1.07 = HotGroup (clampI (floorI (fmod (atan2 my mx + pi / 2 + 2 * pi) (2 * pi) / (2 * pi) * i2d nGroup)) 0 (nGroup - 1))
  | otherwise = HotLeaf (argMin [ (x - mx) * (x - mx) + (y - my) * (y - my) | i <- [0 .. nGroup * nLeaf - 1], let (x, y) = leafAt i ])
  where { (cx, cy, r) = circleAt env; (px, py) = mouseP env; mx = f2d ((px - cx) / r); my = f2d ((py - cy) / r); md = sqrt (mx * mx + my * my) }

scene :: Env -> World -> Picture
scene env w = view env (
  [ yoruBg env, hudTitle env "Edge bundling" "LEFT RIGHT strength   mouse or UP DOWN: choose a field   N new links   A auto   R restart   S save"
  , roundA 255 (10, 15, 30) 8 x y bw h, softDot cx cy (r * 1.2) (90, 110, 170) 0.16 ]
  ++ [ draw1 l p f | top <- [False, True], (l, p) <- zip (links w) (curves w), let f = on l, f == top ]
  ++ [ turnAt (cx + d2f u * r * 1.03) (cy + d2f v * r * 1.03) (angOf i) [boxA (case hot of { HotLeaf q | q == i -> 255; _ -> 200 }) (tint (i `div` nLeaf)) 0 (-r * 0.028) (r * 0.055) (r * 0.05)] | i <- [0 .. nGroup * nLeaf - 1], let (u, v) = leafAt i ]
  ++ [ say s (cx + d2f (cos (midAng g)) * r * 1.21) (cy + d2f (sin (midAng g)) * r * 1.16 + 5) (if lit then hoshi else tint g) 15 C | (g, s) <- ixs fields, let lit = sel w == g || (case hot of { HotGroup q -> q == g; _ -> False }) ]
  ++ [ side env w
     , note env dimy (if picked then "links lit now: " ++ show (length (filter on (links w))) else "Four thick flows are planted. Can you tell which, once bundled?"), autoBadge env (auto w), drawSelfTest env ])
  where
    (x, y, bw, h) = area env
    (cx, cy, r) = circleAt env
    hot = hotOf env
    tint g = at' tints g enji
    on (a, b) = case hot of
      HotGroup g -> a `div` nLeaf == g || b `div` nLeaf == g
      HotLeaf i -> a == i || b == i
      HotNone -> sel w < 0 || a `div` nLeaf == sel w || b `div` nLeaf == sel w
    picked = case hot of { HotNone -> sel w >= 0; _ -> True }
    draw1 (a, b) p f =                        -- 色は、出発の分野から着く分野へ 3 段で変わる
      let { al = if f then (if picked then 217 else 87) else 13; wt = if f && picked then 1.8 else 1.2; pts = [ (cx + d2f u * r, cy + d2f v * r) | (u, v) <- p ] }
      in Pictures [ linePA al wt (mixCol (tint (a `div` nLeaf)) (tint (b `div` nLeaf)) (i2d q / 2)) (take 9 (drop (q * 8) pts)) | q <- [0 .. 2] ]

knobOf :: Env -> Knob
knobOf env = let (x, y, w, _) = area env in Knob (x + w + 42) (y + 66) (envW env - x - w - 92) 0 0.99

side :: Env -> World -> Picture
side env w = Pictures (
  [ sheet x y sw h "Bundling strength", drawKnob (knobOf env) (grip w) (goal w) "0 = straight" (fmtN (beta w) 2)
  , plotAxes g "strength" "share" [0, 0.5, 1] [0, 0.5, 1] ]
  ++ concat [ [ drawCurve g c 3 (zip betas (map f (mets w))), dotA 255 c (gX g (beta w)) (gY g (f (now w))) 11 ] | (_, f, c) <- rows ]
  ++ concat [ [ say s (x + 16) q c 14 L, say (fmtN (v * 100) 0 ++ " %") (x + sw - 16) q ink 15 R, hbar (x + 16) (q + 8) (sw - 32) 9 v c ] | (k, (s, f, c)) <- ixs rows, let { v = f (now w); q = yy + i2f k * 42 } ]
  ++ [ sayBox "Bundling shows the flows, but not where each link goes. Pair it with lighting up only the links you choose." (x + 16) (yy + 140) (sw - 32) dimc ])
  where
    (ax, y, aw, h) = area env
    x = ax + aw + 22
    sw = envW env - ax - aw - 52
    g = G { gx = x + 44, gy = y + 118, gw = sw - 64, gh = h * 0.3, gx0 = 0, gx1 = 1, gy0 = 0, gy1 = 1 }
    yy = gy g + gh g + 62
    rows = [("area covered with ink", inkM, aizome), ("links in the densest 5 %", topM, leafc), ("one link can be followed (model)", traceM, enji)]

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start10
  Ch 'n' -> load w { seed = seed w + 1 }
  ArrR -> hand { goal = min 0.99 (goal w + 0.1) }
  ArrL -> hand { goal = max 0 (goal w - 0.1) }
  ArrU -> hand { sel = if sel w >= nGroup - 1 then -1 else sel w + 1 }
  ArrD -> hand { sel = if sel w < 0 then nGroup - 1 else sel w - 1 }
  _ -> case ev of
    EventKey (MouseButton LeftButton) Down _ _
      | knobHit kn m -> hand { goal = knobValue kn m, grip = True }
      | otherwise -> case hotOf env of { HotGroup g -> hand { sel = g }; HotLeaf i -> hand { sel = i `div` nLeaf }; HotNone -> w }
    EventKey (MouseButton LeftButton) Up _ _ -> w { grip = False }
    EventMotion _ | grip w -> w { goal = knobValue kn m }
    _ -> w
  where { hand = w { auto = False }; kn = knobOf env; m = mouseP env }

-- ---------- やってみよう ----------
-- 1. β を 0 から上げて、4 組の太い流れが見えはじめる所をさがそう
-- 2. 1 冊の本にマウスをのせると、たばねたままでも行き先がわかる？
-- 3. 「線が多くて読めない」とき、たばねる・しぼる・数にまとめる。どれを選ぶ？
-- 4. ★ hubAt の 0.55 を 0.8 にすると、たばはどう変わる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("どの強さでも、線の両はしは本の場所のまま", and [ gap p0 (leafAt a) <= 1e-12 && gap p1 (leafAt b) <= 1e-12 | l@(a, b) <- ls, s <- [0, 0.5, 0.95], let { p = pathOf s 17 l; p0 = at' p 0 (9, 9); p1 = at' p 16 (9, 9) } ])
  , ("強さ 0 では、280 本とも完全にまっすぐ", and [ abs ((x - ax) * (zy - ay) - (y - ay) * (zx - ax)) / gap (leafAt a) (leafAt b) <= 1e-9 | l@(a, b) <- ls, let { (ax, ay) = leafAt a; (zx, zy) = leafAt b }, (x, y) <- pathOf 0 17 l ])
  , ("曲線の重みの合計は 1（同じ点だけなら、その点のまま）", and [ near x 2 1e-12 && near y (-3) 1e-12 | i <- [0 .. 20], n <- [3, 5], let (x, y) = spline (replicate n (2, -3)) (i2d i / 20) ])
  , ("強さ 1 では、分野の点とまん中をめざす", let { c = bendTo (0, 45) 1; px j = fst (at' c j (9, 9)) } in near (px 1) (fst (hubAt 0)) 1e-12 && near (px 2) 0 1e-12 && near (px 0) (fst (leafAt 0)) 1e-12)
  , ("たばねると、ぬる広さがへる", and [ inkM c < inkM a | (a, _, c) <- tries ])
  , ("たばねるほど、線はこい所に集まる", and [ topM c > topM b && topM b > topM a | (a, b, c) <- tries ])
  , ("たばねるほど、1 本を追える割合は下がる", and [ traceM c < traceM b && traceM b < traceM a | (a, b, c) <- tries ]) ]
  where
    ls = makeLinks 1
    gap (a, b) (c, d) = sqrt ((a - c) * (a - c) + (b - d) * (b - d))
    tries = [ (f 0, f 0.5, f 0.92) | s <- [1 .. 3], let { q = makeLinks s; f b = measure (map (pathOf b 17) q) } ]

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（夜の図書館：紺の夜、羊皮紙、真ちゅう、若葉）
type RGB = (Float, Float, Float)

yoru, kami, ink, hoshi, brass, leafc, enji, aizome, fuji, dimc, dimy, gold, linec, panelc, okc, badc :: RGB
yoru = (18, 26, 46)                           -- 背景の夜
kami = (245, 237, 218)                        -- 紙
ink = (26, 34, 56)                            -- 紙の上の文字
hoshi = (248, 238, 212)                       -- 夜の上の文字
brass = (190, 138, 48)
leafc = (92, 146, 84)
enji = (184, 80, 66)
aizome = (70, 116, 170)
fuji = (138, 102, 152)
dimc = (104, 98, 94)                          -- 紙の上のうすい文字
dimy = (176, 184, 198)                        -- 夜の上のうすい文字
gold = (236, 196, 110)
linec = (214, 202, 174)
panelc = (252, 247, 234)
okc = (146, 208, 134)
badc = (255, 130, 110)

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

-- 夜の図書館：うすい本棚の影と、右上のランプの明かり（1 回だけ作って、画面の大きさにのばす）
yoruBg :: Env -> Picture
yoruBg env = Translate (envW env / 2) (envH env / 2) (Scale (envW env / 320) (negate (envH env) / 200) nightWall)

nightWall :: Picture
nightWall = pixelImage 320 200 1 shade
  where
    books = scanl (\(_, b, _, _) i -> let w = 10 + (i * 37) `mod` 11 in (b, b + w, 46 + (i * 53) `mod` 34, 0.012 + i2d ((i * 29) `mod` 5) * 0.005)) (0, 0, 0, 0) [0 .. 130 :: Int]
    cols = V.generate 320 (\px -> let x = px * 4 + 2 in listToMaybe [ (h, a) | (l, r, h, a) <- books, x >= l, x < r - 2 ])
    shade px py = (q r3, q g3, q b3)
      where
        y = py * 4 + 2
        up = (900 - y) `mod` 100              -- 棚の板からの高さ
        c1 = case cols V.! px of { Just (h, a) | up < h -> mixCol yoru (255, 240, 210) a; _ -> yoru }
        d = sqrt ((i2d px * 4 + 2 - 1100.8) ** 2 + (i2d y + 40) ** 2) / 768
        (r3, g3, b3) = mixCol c1 (250, 206, 120) (0.2 * max 0 (1 - d))
        q v = fromIntegral (jsRound (f2d v)) :: Word8

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ boxA 255 brass 0 18 12 28, say t 30 41 hoshi 21 L, sayFit s 30 70 dimy 14 L (envW env - 60) ]

note :: Env -> RGB -> String -> Picture       -- 左下の 1 行
note env c s = sayFit s 30 (envH env - 14) c 14 L (envW env - 450)

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 222) (envH env - 14) (if on then gold else dimy) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> Picture     -- 1 枚の紙（最後は見出し）
sheet x y w h ttl = Pictures [ roundA 60 (0, 0, 0) 8 (x + 4) (y + 5) w h, roundA 255 kami 8 x y w h, if null ttl then Blank else sayFit ttl (x + 16) (y + 25) ink 14 L (w - 26) ]

type Box = (Float, Float, Float, Float)       -- 左・上・幅・高さ

inBox :: (Float, Float) -> Box -> Bool        -- 点が四角の中か
inBox (mx, my) (x, y, w, h) = mx >= x && my >= y && mx < x + w && my < y + h

mouseP :: Env -> (Float, Float)               -- いまのマウスの位置（p5.js の mouseX, mouseY）
mouseP env = mouseXY env (envMouse env)

flatBox :: Float -> RGB -> Box -> Picture     -- 塗った四角（かどはまるくない）
flatBox a c (x, y, w, h) = Color (colA a c) (Polygon [(x, y), (x + w, y), (x + w, y + h), (x, y + h)])

cutBox :: Box -> Box -> Maybe Box             -- 四角どうしの重なり
cutBox (x, y, w, h) (p, q, r, s) = let { l = max x p; t = max y q; e = min (x + w) (p + r); b = min (y + h) (q + s) } in if e > l && b > t then Just (l, t, e - l, b - t) else Nothing

frameBox :: Float -> Float -> RGB -> Box -> Picture     -- 四角の枠（透明度、太さ）
frameBox a wt c (x, y, w, h) = Color (colA a c) (Pictures [ Polygon [(p, q), (p + r, q), (p + r, q + s), (p, q + s)] | (p, q, r, s) <- [(x - k, y - k, w + wt, wt), (x - k, y + h - k, w + wt, wt), (x - k, y + k, wt, h - wt), (x + w - k, y + k, wt, h - wt)] ])
  where k = wt / 2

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
-- ---- 横のつまみ。(kx, ky) = 線の左はし
data Knob = Knob { kx, ky, kw :: !Float, kLo, kHi :: !Double }

drawKnob :: Knob -> Bool -> Double -> String -> String -> Picture        -- つかんでいるか、値、名前、値の文字
drawKnob k hold v nm shown = Pictures
  [ sayFit nm (kx k) (ky k - 13) dimc 14 L (kw k - textW shown 14 - 8), say shown (kx k + kw k) (ky k - 13) ink 14 R
  , capSeg 255 5 linec (kx k) (ky k) (kx k + kw k) (ky k), capSeg 255 5 brass (kx k) (ky k) x (ky k), dotA 255 (if hold then enji else brass) x (ky k) 16 ]
  where x = kx k + kw k * d2f (clampv ((v - kLo k) / (kHi k - kLo k)) 0 1)

knobHit :: Knob -> (Float, Float) -> Bool
knobHit k (mx, my) = mx > kx k - 10 && mx < kx k + kw k + 10 && abs (my - ky k) < 12

knobValue :: Knob -> (Float, Float) -> Double
knobValue k (mx, _) = kLo k + (kHi k - kLo k) * clampv (f2d ((mx - kx k) / kw k)) 0 1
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
