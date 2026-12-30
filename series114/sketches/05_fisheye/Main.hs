-- ============================================
-- 05 魚の目 ─ 見ている所だけを大きくして、まわりも残す。図書館の見取り図を、注目点のまわりだけふくらませる。
-- ゆがみの式：g(x) = (d + 1)·x ÷ (d·x + 1)。x は注目点からはしまでの割合（0〜1）、d は強さ。まん中は d + 1 倍、はしは 1 ÷ (d + 1) 倍。
-- 逆の式 x = g ÷ (d + 1 − d·g) があるので、画面の点から、もとの場所にもどれる。3 は、重要さで残す目次（ファーナスの魚の目の考え方）。
-- 1〜3 見せ方　← → 強さ（3 では残す量）　マウス 注目する所　↑↓ 目次を動く　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Exception (evaluate)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32, Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

wayNames, fields, shelfNames :: [String]
wayNames = ["x and y separately", "round lens", "contents kept by importance"]
fields = ["stories", "nature", "history", "life", "arts"]
shelfNames = ["beginners", "pictures", "classics", "small books"]

nCol, nRow :: Int
nCol = 16                                     -- 棚の列と段
nRow = 10

lensR :: Double
lensR = 0.3                                   -- レンズの半径（横幅を 1 として）

type P2 = (Double, Double)

-- ---- ゆがみ
bend, unbend, gainAt :: Double -> Double -> Double
bend x d = (d + 1) * x / (d * x + 1)
unbend y d = y / (d + 1 - d * y)
gainAt x d = (d + 1) / ((d * x + 1) * (d * x + 1))        -- 傾き = その場所の拡大率

axisWarp :: (Double -> Double -> Double) -> Double -> Double -> Double -> Double   -- 注目点 f の右と左を、別々に
axisWarp g d f x
  | x >= f = f + (1 - f) * (if f < 1 then g ((x - f) / (1 - f)) d else 0)
  | otherwise = f - f * g ((f - x) / f) d

lensWarp :: (Double -> Double -> Double) -> Double -> Double -> P2 -> P2 -> P2     -- asp = 高さ ÷ 幅
lensWarp g d asp (fx, fy) p@(x, y)
  | r < 1e-9 || r >= lensR = p
  | otherwise = (fx + dx * k, fy + dy * k / asp)
  where
    dx = x - fx
    dy = (y - fy) * asp
    r = sqrt (dx * dx + dy * dy)
    k = g (r / lensR) d * lensR / r

warp :: (Double -> Double -> Double) -> Int -> Double -> Double -> P2 -> P2 -> P2  -- g = bend で行き、unbend で帰り
warp g way d asp f@(fx, fy) p@(x, y) = if way == 1 then lensWarp g d asp f p else (axisWarp g d fx x, axisWarp g d fy y)

-- ---- 目次の木と、残す重要さ = −（根からの深さ）−（注目する項目からの距離）
data Node = Node { nm :: String, up, depth :: !Int }

tree :: V.Vector Node
tree = V.fromList (Node "night library" (-1) 0 : concat [ Node a 0 1 : concat [ Node (a ++ ": " ++ b) i 2 : [ Node (b ++ " vol. " ++ show c) (i + 1 + 6 * q) 3 | c <- [1 .. 5 :: Int] ] | (q, b) <- ixs shelfNames ] | (n, a) <- ixs fields, let i = 1 + 25 * n ])

nTree :: Int
nTree = V.length tree

hops :: Int -> Int -> Int                     -- 木の上の距離
hops a b | a == b = 0
         | depth (tree V.! a) >= depth (tree V.! b) = 1 + hops (up (tree V.! a)) b
         | otherwise = 1 + hops a (up (tree V.! b))

worth :: Int -> Int -> Int                    -- ★ 注目 f のときの、項目 i の重要さ
worth f i = negate (depth (tree V.! i)) - hops i f

kept :: Int -> Int -> [Int]
kept f thr = [ i | i <- [0 .. nTree - 1], worth f i >= negate thr ]

data World = World { auto :: !Bool, way :: !Int, dist :: !Double, foc, aim :: !P2, clock :: !Double, cur, thr :: !Int }

start05 :: World
start05 = World True 0 3 (0.5, 0.5) (0.5, 0.5) 0 40 5

main :: IO ()
main = runSketch (sketch "114-05 Fisheye" start05)
  { skBack = col yoru
  , skStart = \_ -> printSelfTest selfTest >> evaluate start05
  , skStep = \_ dt w -> evaluate (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "fisheye" env (scene env w) >> pure w
      k -> evaluate (onEvent env ev k w) }

step :: Double -> World -> World
step dt w0 = fx `seq` fy `seq` w { foc = (fx, fy) }
  where
    c = clock w0 + dt
    w | auto w0 = w0 { clock = c, way = floorI (c / 8) `mod` 3, aim = (0.5 + 0.36 * sin (c * 0.5), 0.5 + 0.34 * sin (c * 0.77 + 1)), cur = 6 + (floorI (c / 1.1) * 13) `mod` 120 }
      | otherwise = w0
    go v a = clampv (v + (a - v) * ease dt 0.09) 0.01 0.99
    fx = go (fst (foc w)) (fst (aim w))
    fy = go (snd (foc w)) (snd (aim w))

area :: Env -> Box
area env = (30, 124, envW env * 0.68, envH env - 170)

scene :: Env -> World -> Picture
scene env w = view env
  [ yoruBg env, hudTitle env "Fisheye" "1-3 view   LEFT RIGHT strength (3: how much to keep)   mouse: focus   UP DOWN move in the contents   A auto   R restart   S save"
  , drawChips wayNames (way w) 30 84, sheet x y aw ah ""
  , case way w of { 0 -> Pictures (floorMap w (area env)); 1 -> clipBox x y aw ah 8 (floorMap w (area env)); _ -> toc env w }
  , side env w
  , note env dimy (case way w of
      0 -> "No shelf leaves the screen; in return, shelves far from the focus get small."
      1 -> "Outside the circle nothing changes. Near an edge, some shelves are pushed out."
      _ -> "The path from the root to the focus always stays. gold row = focus")
  , autoBadge env (auto w), drawSelfTest env ]
  where (x, y, aw, ah) = area env

floorMap :: World -> Box -> [Picture]         -- 見取り図：大きく見える棚ほど、くわしくかく
floorMap w (ox, oy, ow, oh) =
  [ lineP wt aisle [ pt (i2d i / i2d nCol) (i2d j / i2d (nRow * cut)) | j <- [0 .. nRow * cut] ] | i <- [0 .. nCol] ]
  ++ [ lineP wt aisle [ pt (i2d i / i2d (nCol * cut)) (i2d j / i2d nRow) | i <- [0 .. nCol * cut] ] | j <- [0 .. nRow] ]
  ++ [ shelf i j (if lens then fitted i j else (pt ((i2d i + 0.14) / i2d nCol) ((i2d j + 0.2) / i2d nRow), pt ((i2d i + 0.86) / i2d nCol) ((i2d j + 0.86) / i2d nRow))) | j <- [0 .. nRow - 1], i <- [0 .. nCol - 1] ]
  ++ [ ringAt 255 3 enji cx cy 16 ] ++ [ ringAt 255 1.5 enji cx cy (2 * d2f lensR * mw) | lens ]
  where
    (x, y, mw, mh) = (ox + 10, oy + 10, ow - 20, oh - 20)
    lens = way w == 1
    cut = if lens then 6 else 1               -- 曲がる通路は細かく
    wt = if lens then 1.2 else 1.5
    aisle = mixCol kami brass 0.35
    asp = f2d (mh / mw)
    pt u v = let (a, b) = warp bend (way w) (dist w) asp (foc w) (u, v) in (x + d2f a * mw, y + d2f b * mh)
    (cx, cy) = (x + d2f (fst (foc w)) * mw, y + d2f (snd (foc w)) * mh)
    fitted i j =                              -- まるいレンズの中：ゆがんだますに入る、いちばん大きな棚
      let { c a b = pt ((i2d i + a) / i2d nCol) ((i2d j + b) / i2d nRow); (p, q, r, s) = (c 0 0, c 1 0, c 1 1, c 0 1); dd (a, b) (e, f) = sqrt ((a - e) * (a - e) + (b - f) * (b - f))
          ; cw = mw / i2f nCol; ch = mh / i2f nRow; dg = sqrt (cw * cw + ch * ch); k = foldl' min 1e9 [dd p q / cw, dd r s / cw, dd q r / ch, dd p s / ch, dd p r / dg, dd q s / dg]; (mx, my) = c 0.5 0.53 }
      in ((mx - 0.36 * cw * k, my - 0.33 * ch * k), (mx + 0.36 * cw * k, my + 0.33 * ch * k))
    shelf i j ((ax, ay), (bx, by))
      | bw < 1 || bh < 1 = Blank
      | bw < 34 = flatBox 255 (mixCol c kami 0.25) (ax, ay, bw, bh)
      | otherwise = Pictures (
          [ flatBox 255 (120, 88, 54) (ax, ay, bw, bh), flatBox 255 (60, 42, 30) (ax + bw * 0.05, ay + bh * 0.08, bw * 0.9, bh * 0.84) ]
          ++ [ flatBox 255 (mixCol c (if odd q then kami else ink) (0.12 + 0.08 * i2d (q `mod` 3))) (ax + bw * (0.07 + 0.86 * i2f q / i2f n), ay + bh * 0.9 - hh, bw * 0.86 / i2f n - 1, hh) | q <- [0 .. n - 1], let hh = bh * (0.5 + 0.09 * i2f ((q * 7 + i * 3 + j) `mod` 4)) ]
          ++ (if bw > 74 && bh > 40 && fst (inside tagL) && fst (inside (tagL + tw)) && snd (inside tagL) then [ roundA 255 kami 3 tagL (ay + bh * 0.9 - 17) tw 19, say tag (ax + bw / 2) (ay + bh * 0.9 - 3) ink 14 C ] else []))
      where
        (bw, bh) = (bx - ax, by - ay)
        f = i * 5 `div` nCol
        c = at' [enji, leafc, aizome, brass, fuji] f enji
        n = min 9 (floor (bw / 9)) :: Int
        full = at' fields f "" ++ " " ++ show (j + 1) ++ "-" ++ show (i + 1)
        tag = if textW full 14 + 10 < bw then full else show (j + 1) ++ "-" ++ show (i + 1)
        tw = textW tag 14 + 10
        tagL = ax + bw / 2 - tw / 2
        inside px = (px > ox + 2 && px < ox + ow - 2, ay > oy && by < oy + oh)

-- ---- 目次：残った項目だけを大きく、はぶいた所は数だけ
data Row = Row { item, hidden :: !Int, rb :: !Box }        -- 項目の番号（−1 なら、はぶいた所）、はぶいた数、場所

tocCols :: World -> Int
tocCols w = if thr w >= 9 then 4 else if thr w >= 7 then 2 else 1

tocRows :: Env -> World -> [Row]
tocRows env w = go (y + 22) (x + 20) out
  where
    (x, y, aw, h) = area env
    keep = U.fromList [ worth (cur w) i >= negate (thr w) | i <- [0 .. nTree - 1] ]
    out = gather 0 [0 .. nTree - 1]           -- (項目, 0) か (−1, はぶいた数)
    gather n is = case is of
      [] -> [ (-1, n) | n > 0 ]
      (i : rest) | keep U.! i -> [ (-1, n) | n > 0 ] ++ (i, 0) : gather 0 rest
                 | otherwise -> gather (n + 1) rest
    cols = tocCols w
    slim = if cols > 1 then 0.75 else 0.6
    cost = sum [ if i < 0 then slim else 1 | (i, _) <- out ] :: Float
    rh = min 30 ((h - 44) / (i2f (ceiling (cost / i2f cols)) + 1))
    cw = (aw - 30) / i2f cols
    go yy xx os = case os of
      [] -> []
      ((i, m) : rest) ->
        let { hh = if m > 0 then rh * slim else rh; over = yy + hh > y + h - 12; (yy', xx') = if over then (y + 22, xx + cw) else (yy, xx) }
        in Row i m (xx', yy', cw - 10, hh) : go (yy' + hh) xx' rest

toc :: Env -> World -> Picture
toc env w = Pictures (concatMap row (tocRows env w))
  where
    (x, _, aw, _) = area env
    cols = tocCols w
    row (Row i m (rx, ry, rw, hh))
      | i < 0 = let k = min m (if cols > 1 then 5 else 40) in [ boxA 255 linec (rx + 40 + i2f q * 7) (ry + hh * 0.3) 4 (max 3 (hh * 0.4)) | q <- [0 .. k - 1] ] ++ [ say (show m ++ " items") (rx + 48 + i2f k * 7) (ry + hh * 0.5 + 5) dimc 14 L ]
      | otherwise =
          [ if on then roundA 120 brass 5 (rx - 6) ry (rw + 4) hh else Blank
          , if d > 0 then lineP 1 dimc [(rx + ind + 3, ry + hh * 0.5 - 7), (rx + ind + 3, ry + hh * 0.5), (rx + ind + 11, ry + hh * 0.5)] else Blank
          , sayFit (nm q) (rx + ind + (if d > 0 then 16 else 0)) (ry + hh * 0.5 + 5) (if on then enji else ink) (if cols > 1 then 14 else 16) L (rw - ind - 18)
          , if cols == 1 then say ("importance " ++ show (worth (cur w) i)) (x + aw - 30) (ry + hh * 0.5 + 5) dimc 14 R else Blank ]
      where
        q = tree V.! max 0 i
        d = depth q
        on = i == cur w
        ind = i2f d * (if cols > 2 then 12 else if cols > 1 then 22 else 34)

side :: Env -> World -> Picture
side env w
  | way w == 2 = Pictures (
      [ sheet x y sw h "What is kept?", say (show (length (kept (cur w) (thr w))) ++ " / " ++ show nTree) (x + 16) (y + 66) enji 26 L
      , sayBox "importance = - (depth from the root) - (distance from the focus)" (x + 16) (y + 100) (sw - 32) ink, say ("keep if " ++ show (negate (thr w)) ++ " or more") (x + 16) (y + 180) ink 15 L ]
      ++ concat [ [ say (show (negate t)) (x + 40) yy (if on then enji else ink) 14 R, hbar (x + 52) (yy - 11) (sw - 120) 13 (i2d m / i2d nTree) (if on then brass else aizome), say (show m) (x + sw - 20) yy ink 14 R ]
                | (k, t) <- ixs [3, 5, 7, 9], let { m = length (kept (cur w) t); yy = y + 216 + i2f k * 30; on = t == thr w } ]
      ++ [ sayBox "Far fields keep only their names; near the focus even single books show. You can tell where you are in the whole." (x + 16) (y + 360) (sw - 32) dimc ])
  | otherwise = Pictures
      [ sheet x y sw h "The formula g(x)", plotAxes g "distance from the focus, x" "share on the screen" [0, 0.5, 1] [0, 0.5, 1]
      , drawCurve g linec 2 [(0, 0), (1, 1)], drawCurve g enji 4 [ (u, bend u (dist w)) | i <- [0 .. 60 :: Int], let u = i2d i / 60 ]
      , say ("strength d = " ++ fmtN (dist w) 1) (x + 16) yy ink 16 L, say ("at the focus  x " ++ fmtN (gainAt 0 (dist w)) 1) (x + 16) (yy + 30) enji 15 L, say ("at the edge  x " ++ fmtN (gainAt 1 (dist w)) 2) (x + 16) (yy + 54) aizome 15 L
      , say "edge to edge still adds to 1" (x + 16) (yy + 78) dimc 14 L
      , if not (auto w) && inBox (mouseP env) (area env) then say ("focus  x " ++ fmtN (fst (foc w)) 2 ++ "  y " ++ fmtN (snd (foc w)) 2) (x + 16) (yy + 108) ink 14 L else Blank
      , sayBox (if way w == 1 then "Outside the lens nothing moves. What the middle gains, the rim loses." else "x and y bend separately, so the aisles stay straight.") (x + 16) (y + h - 56) (sw - 32) dimc ]
  where
    (ax, y, aw, h) = area env
    x = ax + aw + 22
    sw = envW env - x - 30
    gs = min (sw - 76) (h * 0.42)
    g = G { gx = x + 46, gy = y + 56, gw = gs, gh = gs, gx0 = 0, gx1 = 1, gy0 = 0, gy1 = 1 }
    yy = gy g + gs + 68

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start05
  ArrR -> turn 1
  ArrL -> turn (-1)
  ArrU -> hand { cur = max 0 (cur w - 1) }
  ArrD -> hand { cur = min (nTree - 1) (cur w + 1) }
  _ | d >= 1 && d <= 3 -> hand { way = d - 1 }
  _ -> case ev of
    EventMotion _ | inBox m (area env) && way w < 2 -> hand { aim = (lim ((mx - x - 10) / (aw - 20)), lim ((my - y - 10) / (ah - 20))) }
    _ | Just p <- clickOf env ev, Just c <- chipHit wayNames 30 84 p -> hand { way = c }
      | Just p <- clickOf env ev, way w == 2, (r : _) <- [ r | r <- tocRows env w, item r >= 0, inBox p (rb r) ] -> hand { cur = item r }
    _ -> w
  where
    d = digitOf k
    m@(mx, my) = mouseP env
    (x, y, aw, ah) = area env
    lim v = clampv (f2d v) 0.01 0.99
    hand = w { auto = False }
    turn q | way w == 2 = hand { thr = clampI (thr w + 2 * q) 3 9 }
           | otherwise = hand { dist = clampv (dist w + 0.5 * i2d q) 0 8 }

-- ---------- やってみよう ----------
-- 1. d = 0 と d = 8 をくらべよう。はしの棚は何倍に縮む？
-- 2. 小さく見える棚をクリックしようとすると、注目点が動いて、棚も動く。困る場面は？
-- 3. 3 で、残す線を −3 から −9 まで。いちばん使いやすい量は？
-- 4. ★ worth の深さに 2 をかけると、残る項目はどう変わる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("g(0) = 0、g(1) = 1（注目点とはしは動かない）", and [ near (bend 0 d) 0 1e-9 && near (bend 1 d) 1 1e-12 | d <- ds ])
  , ("g はいつも増える（順番が入れかわらない）", and [ and (zipWith (\a b -> bend b d > bend a d) us (drop 1 us)) | d <- ds ])
  , ("逆の式で、もとの場所にもどる", and [ near (unbend (bend u d) d) u 1e-12 | d <- ds, u <- us ])
  , ("傾きの式は数値の微分と合う。まん中 d + 1、はし 1 ÷ (d + 1)", and [ near (gainAt 0 d) (d + 1) 1e-9 && near (gainAt 1 d) (1 / (d + 1)) 1e-9 && near ((bend (0.4 + 1e-5) d - bend (0.4 - 1e-5) d) / 2e-5) (gainAt 0.4 d) 1e-5 | d <- ds ])
  , ("地図全体でも、行って帰って同じ所", and [ near bx px 1e-9 && near by py 1e-9 | (way', f, p@(px, py)) <- tests, let (bx, by) = warp unbend way' 3 0.7 f (warp bend way' 3 0.7 f p) ])
  , ("まるいレンズの外は、動かない", and [ warp bend 1 3 0.7 f p == p | (1, f@(fx, fy), p@(px, py)) <- tests, sqrt ((px - fx) ^ (2 :: Int) + ((py - fy) * 0.7) ^ (2 :: Int)) >= lensR ])
  , ("目次：いちばんきびしい線でも、根から注目までの道がちょうど残る", and [ all (`elem` on) path && length on == depth (tree V.! f) + 1 | f <- [0, 7 .. nTree - 1], let { on = kept f (depth (tree V.! f)); path = takeWhile (>= 0) (iterate (\a -> if a < 0 then a else up (tree V.! a)) f) } ])
  , ("目次：線をゆるめると、項目は増えるだけ", and [ all (`elem` kept f (t + 2)) (kept f t) | f <- [0, 7 .. nTree - 1], t <- [3, 5, 7] ]) ]
  where
    ds = [0, 0.5, 3, 8]
    us = [ i2d i / 40 | i <- [0 .. 40 :: Int] ]
    tests = withSeed 8 (mapM (\i -> do { a <- rnd; b <- rnd; c <- rndRange 0.05 0.95; d <- rndRange 0.05 0.95; pure (i `mod` 2, (c, d), (a, b)) }) [0 .. 199 :: Int])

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
-- ---- えらぶ札（クリックでも選べる。番号つき）
chipBoxes :: [String] -> Float -> Float -> [Box]
chipBoxes items x y = [ (l, y, w, 28) | (l, w) <- zip (scanl (\a w -> a + w + 8) x ws) ws ]
  where ws = [ textW (show i ++ " " ++ s) 14 + 24 | (i, s) <- zip [1 :: Int ..] items ]

drawChips :: [String] -> Int -> Float -> Float -> Picture     -- sel = 選んでいる番号（0 から）
drawChips items sel x y = Pictures [ Pictures [ roundA 255 (if i == sel then brass else (44, 56, 86)) 14 l t w h, say (show (i + 1) ++ " " ++ s) (l + 12) (t + 19) (if i == sel then ink else hoshi) 14 L ] | (i, (s, (l, t, w, h))) <- ixs (zip items (chipBoxes items x y)) ]

chipHit :: [String] -> Float -> Float -> (Float, Float) -> Maybe Int     -- クリックした札
chipHit items x y p = listToMaybe [ i | (i, b) <- ixs (chipBoxes items x y), inBox p b ]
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
