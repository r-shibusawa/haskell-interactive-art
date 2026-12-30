-- ============================================
-- 04 全体から細部へ ─ 5000 冊の合成の本が、夜の街のように散らばる地図。遠くからは「かたまりの数」、近づくと 1 冊ずつ、もっと近づくと題名が出る。
-- 拡大は、マウスの下の点を動かさない。見えている本は、ます目の索引ですばやく数える（全部を調べた答えと同じになる）。
-- ホイール 拡大　ドラッグ 動かす　1〜5 種類でしぼる（もう一度で全部）　← → ↑↓ 動かす　Z / X 寄る・引く　クリック 詳しく　A 自動　R はじめから　S 画像を保存（SVG）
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

nBook, nCol, nRow, nAgg :: Int
nBook = 5000
nCol = 50                                     -- 索引のます目（大きさ 2）の列と段
nRow = 32
nAgg = 13                                     -- かたまりのます目（大きさ 8）の列

mapW, mapH :: Double
mapW = 100                                    -- 地図の大きさ
mapH = 64

kinds, heads, tails :: [String]
kinds = ["stories", "atlases", "poems", "maps", "cooking"]
heads = ["night", "small", "far", "blue", "old", "quiet", "winter", "bright"]
tails = ["garden", "harbor", "clock", "trail", "kitchen", "stars", "letter", "forest"]

cols :: [RGB]
cols = [(232, 116, 96), (136, 196, 116), (122, 170, 226), (236, 190, 92), (196, 150, 214)]

data Book = Book { px, py :: !Double, bk :: !Int, title :: String, pages :: !Int }
data Agg = Agg { gmx, gmy :: !Double, gn :: ![Int] }        -- かたまり：重心と、種類ごとの冊数
data City = City { books :: !(V.Vector Book), index :: !(V.Vector [Int]), aggs :: ![Agg], spots :: ![(Double, Double)] }

cellOf, aggOf :: Book -> Int
cellOf b = floorI (py b / 2) * nCol + floorI (px b / 2)
aggOf b = floorI (py b / 8) * nAgg + floorI (px b / 8)

makeCity :: Int -> City                       -- 12 のかたまり + うすい散らばり
makeCity s = City v (V.accumulate (flip (:)) (V.replicate (nCol * nRow) []) (V.reverse (V.imap (\i b -> (cellOf b, i)) v))) (map agg (V.toList groups)) [ (a, b) | (a, b, _, _) <- sp ]
  where
    v = V.fromList bs
    groups = V.accumulate (flip (:)) (V.replicate (nAgg * 8) []) (V.map (\b -> (aggOf b, b)) v)
    agg g = Agg (meanOf (map px g)) (meanOf (map py g)) [ length (filter ((== k) . bk) g) | k <- [0 .. 4] ]
    (sp, bs) = withSeed (4000 + s) (do
      ss <- mapM (\i -> do { a <- rndRange 10 90; b <- rndRange 8 56; r <- rndRange 2 5.5; pure (a, b, r, i `mod` 5) }) [0 .. 11 :: Int]
      let sv = V.fromList ss
      qs <- replicateR nBook (do
        (cx, cy, r, kd) <- fmap (sv V.!) (rndInt 12)
        far <- fmap (< 0.18) rnd
        x <- if far then fmap (* mapW) rnd else fmap (\z -> cx + r * z) randn
        y <- if far then fmap (* mapH) rnd else fmap (\z -> cy + r * 0.8 * z) randn
        own <- fmap (< 0.7) rnd
        k <- if own then pure kd else rndInt 5
        h <- rndInt 8
        t <- rndInt 8
        p <- rndInt 400
        pure (Book (clampv x 0.01 (mapW - 0.01)) (clampv y 0.01 (mapH - 0.01)) k (at' heads h "" ++ " " ++ at' tails t "") (60 + p)))
      pure (ss, qs))

city :: City
city = makeCity 1

type Rct = (Double, Double, Double, Double)   -- 地図の上の四角（左・上・右・下）

inRect :: Rct -> [Int]                        -- 四角の中の本を、索引で順に取り出す
inRect (x0, y0, x1, y1) = [ q | j <- [cl y0 nRow .. cl y1 nRow], i <- [cl x0 nCol .. cl x1 nCol], q <- index city V.! (j * nCol + i), let b = books city V.! q, px b >= x0, px b <= x1, py b >= y0, py b <= y1 ]
  where cl v n = clampI (floorI (v / 2)) 0 (n - 1)

viewRect :: Vw -> Win -> Rct
viewRect v b@(l, t, w, h) = let { (x0, y0) = toMap v b l t; (x1, y1) = toMap v b (l + w) (t + h) } in (x0, y0, x1, y1)

okKind :: Int -> Int -> Bool                  -- しぼりこみ（−1 なら全部）に合う本？
okKind k q = k < 0 || bk (books city V.! q) == k

countIn :: Rct -> Int -> Int
countIn r k = length (filter (okKind k) (inRect r))

data Stage = Stage { sAgg, sPts, sNames :: !Double }

stage :: Double -> Stage                      -- ★ 拡大率（全体が入る大きさの何倍か）→ 3 つの見せ方の濃さ
stage u = Stage (1 - smooth01 ((u - 1.5) / 0.9)) (smooth01 ((u - 1.4) / 0.9)) (smooth01 ((u - 8) / 3))

data World = World { auto :: !Bool, vw :: !Vw, kind, pick :: !Int, clock :: !Double, trip :: !(Maybe Trip), grab :: !(Maybe (Float, Float)) }

win :: Env -> Win
win env = (30, 84, f2d (envW env) * 0.72, f2d (envH env) - 130)

fitK :: Env -> Double                         -- 地図の全体が入る拡大率
fitK env = let (_, _, w, h) = win env in min (w / mapW) (h / mapH)

start04 :: Env -> World
start04 env = World True (Vw (mapW / 2) (mapH / 2) (fitK env)) (-1) (-1) 0 Nothing Nothing

main :: IO ()
main = runSketch (sketch "114-04 From overview to detail" (World True (Vw 50 32 7) (-1) (-1) 0 Nothing Nothing))
  { skBack = col yoru
  , skStart = \env -> printSelfTest selfTest >> evaluate (start04 env)
  , skStep = \env dt w -> evaluate (step env (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "overview_zoom" env (scene env w) >> pure w
      k -> evaluate (onEvent env ev k w) }

step :: Env -> Double -> World -> World
step env dt w0 = case trip w1 of
  Just t -> let (v, t') = tripStep ww (dt * 1.5) t in w1 { vw = v, trip = t', clock = if maybe True (const False) t' then 0 else clock w1 }
  Nothing -> w1
  where
    (_, _, ww, _) = win env
    f = fitK env
    w1 | not (auto w0) = w0
       | maybe False (const True) (trip w0) || c <= 1.6 = w0 { clock = c }
       | u < 1.3 = go (Vw sx sy (f * 3.4)) (-1)
       | u < 5 = go (Vw sx sy (f * 13)) (kind w0)
       | otherwise = go (Vw (mapW / 2) (mapH / 2) f) (r `mod` 5)
    c = clock w0 + dt
    u = vk (vw w0) / f
    r = (envFrame env `div` 7) `mod` 12
    (sx, sy) = at' (spots city) r (50, 32)
    go v k = w0 { clock = 0, kind = k, trip = Just (tripTo ww (vw w0) v) }

scene :: Env -> World -> Picture
scene env w = view env (
  [ yoruBg env, hudTitle env "From overview to detail" "wheel, Z, X zoom   drag, arrows move   1-5 filter by kind (again: all)   click details   A auto   R restart   S save"
  , roundA 255 (10, 15, 30) 8 bx by bw bh ]
  ++ [ Color (colA 26 (150, 170, 210)) (Pictures ([ Line [(gx', max by (d2f t)), (gx', min (by + bh) (d2f b))] | i <- [0 .. floorI (mapW / g)], let gx' = d2f (fst (scr (i2d i * g) 0)), gx' > bx, gx' < bx + bw ] ++ [ Line [(max bx (d2f l), gy'), (min (bx + bw) (d2f r), gy')] | i <- [0 .. floorI (mapH / g)], let gy' = d2f (snd (scr 0 (i2d i * g))), gy' > by, gy' < by + bh ])) ]
  ++ (if sPts st > 0 then dots ++ (if sNames st > 0.02 then names else []) else [])
  ++ (if sAgg st > 0 then concatMap agg (aggs city) else [])
  ++ [ let { q = books city V.! pick w; (x, y) = fp (scr (px q) (py q)) } in clipBox bx by bw bh 8 [ringAt 255 2 hoshi x y 26] | pick w >= 0 ]
  ++ [ side env w st rc (length vis), note env dimy "All 5000 books are synthetic. One light = one book. Titles that would overlap are left out.", autoBadge env (auto w), drawSelfTest env ])
  where
    b' = win env
    box'@(bx, by, bw, bh) = boxOf b'
    v = vw w
    k = vk v
    st = stage (k / fitK env)
    scr = toScr v b'
    fp (x, y) = (d2f x, d2f y)
    rc = viewRect v b'
    vis = filter (okKind (kind w)) (inRect rc)
    g = fromMaybe 1 (listToMaybe [ q | q <- [8, 4, 2, 1], q * k < 90 ])
    ((l, t), (r, b)) = (scr 0 0, scr mapW mapH)
    rr = d2f (clampv (k * 0.045) 1.1 9)
    byKind = [ [ q | i <- vis, let q = books city V.! i, bk q == j ] | j <- [0 .. 4] ]
    dots = [ Color (colA (230 * d2f (sPts st)) c) (Pictures [ Polygon [(x, y), (x + p, y), (x + p, y + s), (x, y + s)] | q <- qs, let (cx, cy) = fp (scr (px q) (py q)), Just (x, y, p, s) <- [cutBox box' (cx - rr * 0.7, cy - rr, rr * 1.4, rr * 2)] ]) | (c, qs) <- zip cols byKind ]
    names = [ sayIn box' (230 * d2f (sNames st)) s x y hoshi | (x, y, _, s) <- foldl' place [] (concat byKind) ]
    place put q                               -- ほかの題名と重なるなら、出さない
      | length put < 220 && all (\(x', y', h', _) -> abs (x' - x) > half + h' + 5 || abs (y' - y) > 22) put = (x, y, half, title q) : put
      | otherwise = put
      where { (x, y0) = fp (scr (px q) (py q)); y = y0 + rr + 16; half = textW (title q) 14 / 2 }
    agg q
      | m == 0 = []
      | x + rad < bx || x - rad > bx + bw || y + rad < by || y - rad > by + bh = []
      | otherwise = [ clipBox bx by bw bh 8 ([ pieA (217 * al) c x y rad a0 a1 | (c, n, a0, a1) <- zip4' cols ns angs (drop 1 angs), n > 0 ] ++ [dotA (217 * al) (14, 20, 38) x y (rad * 1.2)]), if rad > 16 then sayIn box' (255 * al) (show m) x (y + 5) hoshi else Blank ]
      where
        ns = if kind w < 0 then gn q else [ if j == kind w then n else 0 | (j, n) <- ixs (gn q) ]
        m = sum ns
        (x, y) = fp (scr (gmx q) (gmy q))
        rad = d2f (sqrt (i2d m) * fitK env * 0.26)
        al = d2f (sAgg st)
        angs = scanl (\a n -> a + 2 * pi * i2d n / i2d m) (-pi / 2) ns
        zip4' (a : as) (c : cs) (d : ds) (e : es) = (a, c, d, e) : zip4' as cs ds es
        zip4' _ _ _ _ = []

miniMap :: Picture                            -- 小さな全体図の点（1 回だけ作る）
miniMap = pixelImage 254 163 1 (\x y -> if lit U.! (y * 254 + x) then (125, 118, 100) else (10, 15, 30))
  where lit = U.accum (\_ q -> q) (U.replicate (254 * 163) False) [ (min 162 (floorI (py b / mapH * 163)) * 254 + min 253 (floorI (px b / mapW * 254)), True) | (i, b) <- ixs (V.toList (books city)), i `mod` 4 == 0 ]

side :: Env -> World -> Stage -> Rct -> Int -> Picture     -- 右：いまの見せ方・小さな全体図・詳しく
side env w st (x0, y0, x1, y1) n = Pictures (
  [ sheet x by sw bh "Where are we looking?", imgBox 254 163 miniMap mini
  , frameIn mini 3 enji (mx + d2f (x0 / mapW) * mw, my + d2f (y0 / mapH) * mh, d2f ((x1 - x0) / mapW) * mw, d2f ((y1 - y0) / mapH) * mh)
  , say ("zoom x " ++ fmtN (vk (vw w) / fitK env) 1) (x + 16) y ink 15 L, say ("books in view  " ++ show n) (x + 16) (y + 24) ink 15 L ]
  ++ concat [ [ say s (x + 16) (y + 56 + i2f i * 24) (if v > 0.5 then enji else dimc) 14 L, hbar (x + 126) (y + 46 + i2f i * 24) (sw - 142) 10 v brass ] | (i, (s, v)) <- ixs [("clusters", sAgg st), ("single books", sPts st * (1 - 0.6 * sNames st)), ("titles", sNames st)] ]
  ++ concat [ [ roundA 255 (mixCol kami (mixCol c ink 0.2) (if on then 1 else 0.25)) 3 (x + 16) (yy - 11) 14 14, say (show (k + 1) ++ " " ++ s) (x + 38) (yy + 2) (if on then ink else (170, 164, 150)) 14 L ] | (k, (s, c)) <- ixs (zip kinds cols), let { yy = y + 144 + i2f k * 22; on = kind w < 0 || kind w == k } ]
  ++ (if yy' < by + bh - 60 then seg 255 1 linec (x + 16) (yy' - 12) (x + sw - 16) (yy' - 12) : detail else []))
  where
    (bx, by, bw, bh) = boxOf (win env)
    x = bx + bw + 20
    sw = envW env - x - 30
    mini@(mx, my, mw, mh) = (x + 12, by + 38, sw - 24, (sw - 24) * d2f (mapH / mapW))
    y = my + mh + 30
    yy' = y + 270
    detail | pick w >= 0 = let q = books city V.! pick w in [ sayFit ("\"" ++ title q ++ "\"") (x + 14) (yy' + 14) ink 18 L (sw - 28), say (at' kinds (bk q) "" ++ "   " ++ show (pages q) ++ " pages") (x + 16) (yy' + 40) dimc 14 L ]
           | otherwise = [ sayBox "Click a book for details. Overview first, then filter, then details." (x + 16) (yy' + 14) (sw - 32) dimc ]

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start04 env
  Ch 'z' -> centre 1.4
  Ch 'x' -> centre (1 / 1.4)
  ArrL -> shift (-60) 0
  ArrR -> shift 60 0
  ArrU -> shift 0 (-60)
  ArrD -> shift 0 60
  _ | d >= 1 && d <= 5 -> hand { kind = if kind w == d - 1 then -1 else d - 1 }
  _ | Just f <- wheelOf ev, inWin -> hand { vw = zoomAt v b (f2d mx) (f2d my) f lo hi }
  _ -> case ev of
    EventKey (MouseButton LeftButton) Down _ _ | inWin -> hand { pick = nearest, grab = Just m }
    EventKey (MouseButton LeftButton) Up _ _ -> w { grab = Nothing }
    EventMotion _ | Just (ox, oy) <- grab w, inWin -> hand { vw = keep v { vx = vx v - f2d (mx - ox) / vk v, vy = vy v - f2d (my - oy) / vk v }, grab = Just m }
    _ -> w
  where
    d = digitOf k
    v = vw w
    b@(l, t, ww, hh) = win env
    m@(mx, my) = mouseP env
    inWin = inBox m (boxOf b)
    hand = w { auto = False, trip = Nothing }
    (lo, hi) = (fitK env * 0.8, fitK env * 26)
    keep q = q { vx = clampv (vx q) 0 mapW, vy = clampv (vy q) 0 mapH }
    centre f = hand { vw = keep (zoomAt v b (l + ww / 2) (t + hh / 2) f lo hi) }
    shift p q = hand { vw = keep v { vx = vx v + p / vk v, vy = vy v + q / vk v } }
    nearest                                   -- 14 ピクセルより近い、いちばん近い本
      | sPts (stage (vk v / fitK env)) <= 0.3 = -1
      | otherwise =
          let { (x, y) = toMap v b (f2d mx) (f2d my); q = 14 / vk v }
          in fst (foldl' (\(i0, d0) i -> let { a = books city V.! i; e = sqrt ((px a - x) ^ (2 :: Int) + (py a - y) ^ (2 :: Int)) * vk v } in if e < d0 then (i, e) else (i0, d0)) (-1, 14) (filter (okKind (kind w)) (inRect (x - q, y - q, x + q, y + q))))

-- ---------- やってみよう ----------
-- 1. 円の中の数は、寄っていくと、いつ 1 冊ずつの点に変わる？
-- 2. 見えている冊数が 100 くらいになる拡大率は、何倍？
-- 3. ★ stage の 1.5 と 8 を変えて、切り替わりを早くしよう。読みやすくなる？
-- 4. 題名を全部いつも出したら、何が起きる？（sNames をいつも 1 に）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("画面 → 地図 → 画面 で、元にもどる", and [ i | (i, _) <- zs ])
  , ("どこで拡大しても、マウスの下の点は動かない（200 回つづけても）", and [ o | (_, o) <- zs ])
  , ("索引で数えた冊数は、5000 冊を全部調べた答えと同じ", and [ s | (s, _) <- cs ])
  , ("種類ごとの冊数を足すと、全部の冊数", and [ t | (_, t) <- cs ])
  , ("かたまりの数の合計は 5000、索引の合計も 5000", sum (concatMap gn (aggs city)) == nBook && V.sum (V.map length (index city)) == nBook)
  , ("遠くではかたまりだけ、近くでは点、もっと近くで題名", let { a = stage 1; b = stage 3; c = stage 14 } in sAgg a == 1 && sPts a == 0 && sAgg b == 0 && sPts b == 1 && sNames b == 0 && sNames c == 1) ]
  where
    b0 = (30, 84, 900, 670)
    (zs, cs) = withSeed 11 (do { p <- zoomRun (200 :: Int) (Vw 50 32 9); q <- replicateR 120 countOnce; pure (p, q) })
    zoomRun n v
      | n == 0 = pure []
      | otherwise = do
          sx <- rndRange 30 930
          sy <- rndRange 84 754
          f <- rndRange 0.5 2
          let { (x, y) = toMap v b0 sx sy; (qx, qy) = toScr v b0 x y; u = zoomAt v b0 sx sy f 4 200; (ax, ay) = toMap u b0 sx sy }
          rest <- zoomRun (n - 1) u
          pure ((near qx sx 1e-6 && near qy sy 1e-6, near ax x 1e-7 && near ay y 1e-7) : rest)
    countOnce = do
      x <- rndRange (-5) 100
      y <- rndRange (-5) 64
      ww <- rndRange 0.5 60
      hh <- rndRange 0.5 40
      k <- fmap (subtract 1) (rndInt 6)
      let { r = (x, y, x + ww, y + hh); brute = V.length (V.filter (\p -> px p >= x && px p <= x + ww && py p >= y && py p <= y + hh && (k < 0 || bk p == k)) (books city)) }
      pure (brute == countIn r k, sum [ countIn r q | q <- [0 .. 4] ] == countIn r (-1))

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
-- 点の絵（横 nx、縦 ny）を、左上 (x, y)、幅 w、高さ h に
imgBox :: Int -> Int -> Picture -> Box -> Picture
imgBox nx ny pic (x, y, w, h) = Translate (x + w / 2) (y + h / 2) (Scale (w / i2f nx) (negate h / i2f ny) pic)
-- ---- 地図の見え方：画面のまん中に見える点 (vx, vy) と、拡大率 vk（1 の長さが何ピクセルか）。Win = 窓（左・上・幅・高さ）
data Vw = Vw { vx, vy, vk :: !Double }
type Win = (Double, Double, Double, Double)

toScr, toMap :: Vw -> Win -> Double -> Double -> (Double, Double)
toScr v (l, t, w, h) x y = (l + w / 2 + (x - vx v) * vk v, t + h / 2 + (y - vy v) * vk v)
toMap v (l, t, w, h) sx sy = (vx v + (sx - l - w / 2) / vk v, vy v + (sy - t - h / 2) / vk v)

zoomAt :: Vw -> Win -> Double -> Double -> Double -> Double -> Double -> Vw   -- 画面の点 (sx, sy) の下にある所を動かさずに、f 倍に拡大（拡大率は lo〜hi）
zoomAt v b@(l, t, w, h) sx sy f lo hi = Vw (px - (sx - l - w / 2) / k) (py - (sy - t - h / 2) / k) k
  where { (px, py) = toMap v b sx sy; k = clampv (vk v * f) lo hi }

boxOf :: Win -> Box
boxOf (x, y, w, h) = (d2f x, d2f y, d2f w, d2f h)

wheelOf :: Event -> Maybe Double              -- ホイール 1 目盛りぶんの拡大
wheelOf ev = case ev of
  EventKey (MouseButton WheelUp) Down _ _ -> Just (exp 0.12)
  EventKey (MouseButton WheelDown) Down _ _ -> Just (exp (-0.12))
  _ -> Nothing
-- ---- 楽な移動の道：引きながら動き、寄りながら着く（ファンワイクとヌイの考え方）
-- 見た目の動きの長さ ds² = (ρ²·du² + dw²/ρ²) / w²　（u = 横の位置、w = 見えている幅、ρ = 引き具合の好み）を最小にする道
data ZPath = ZPath { zLen :: !Double, zAt :: Double -> (Double, Double) }   -- 道の長さと、s だけ進んだ所の (u, w)

zoomPath :: Double -> Double -> Double -> Double -> ZPath     -- 幅 w0 で u = 0 → 幅 w1 で u = d
zoomPath w0 w1 d rho
  | d < 1e-9 * min w0 w1 = let len = abs (log (w1 / w0)) / rho in ZPath len (\s -> (d * (if len > 0 then s / len else 1), w0 * exp ((if w1 < w0 then -1 else 1) * rho * s)))   -- 同じ場所なら、拡大だけ
  | otherwise = ZPath ((r1 - r0) / rho) (\s -> (w0 / r2 * (cosh r0 * tanh (rho * s + r0) - sinh r0), w0 * cosh r0 / cosh (rho * s + r0)))
  where
    r2 = rho * rho
    b0 = (w1 * w1 - w0 * w0 + r2 * r2 * d * d) / (2 * w0 * r2 * d)
    b1 = (w1 * w1 - w0 * w0 - r2 * r2 * d * d) / (2 * w1 * r2 * d)
    r0 = negate (arsinh b0)
    r1 = negate (arsinh b1)

arsinh :: Double -> Double                    -- 逆双曲線正弦（大きな負の数でも桁が落ちない形）
arsinh x = signum x * log (abs x + sqrt (x * x + 1))
-- ---- 移動中の状態：道、進んだ長さ、はじめとおわりの見え方
data Trip = Trip { tPath :: !ZPath, tS :: !Double, tFrom, tTo :: !Vw }

tripTo :: Double -> Vw -> Vw -> Trip          -- 窓の幅 w で、a から b へ
tripTo w a b = Trip (zoomPath (w / vk a) (w / vk b) (sqrt ((vx b - vx a) ^ (2 :: Int) + (vy b - vy a) ^ (2 :: Int))) 1.4) 0 a b

tripStep :: Double -> Double -> Trip -> (Vw, Maybe Trip)      -- ds だけ進める。着いたら Nothing
tripStep w ds t
  | s >= zLen (tPath t) = (tTo t, Nothing)
  | otherwise = (Vw (vx a + (vx b - vx a) * u) (vy a + (vy b - vy a) * u) (w / wide), Just t { tS = s })
  where
    s = tS t + ds
    (a, b) = (tFrom t, tTo t)
    d = sqrt ((vx b - vx a) ^ (2 :: Int) + (vy b - vy a) ^ (2 :: Int))
    (e, wide) = zAt (tPath t) s
    u = if d > 1e-9 then e / d else 1
-- 円の一部（中心、半径、角度 a → b）。半分より大きいときは 2 つに分けて塗る
pieA :: Float -> RGB -> Float -> Float -> Float -> Double -> Double -> Picture
pieA al c x y r a b
  | b - a > pi = Pictures [pieA al c x y r a m, pieA al c x y r m b]
  | otherwise = Color (colA al c) (Polygon ((x, y) : arcPts x y (2 * r) (2 * r) a b))
  where m = (a + b) / 2
-- ---- 窓の中だけに描く（四角どうしの重なりを計算して切る）
boxIn :: Box -> Float -> RGB -> Box -> Picture                           -- 塗った四角（透明度、色）
boxIn b a c q = maybe Blank (flatBox a c) (cutBox b q)

frameIn :: Box -> Float -> RGB -> Box -> Picture                         -- 太さ wt の枠
frameIn b wt c (x, y, w, h) = Pictures (map (boxIn b 255 c) [(x - k, y - k, w + wt, wt), (x - k, y + h - k, w + wt, wt), (x - k, y + k, wt, h - wt), (x + w - k, y + k, wt, h - wt)])
  where k = wt / 2

sayIn :: Box -> Float -> String -> Float -> Float -> RGB -> Picture      -- まん中ぞろえの文字（透明度つき）。窓からはみ出すなら書かない
sayIn (x, y, w, h) a s cx cy c
  | cx - k < x + 3 || cx + k > x + w - 3 || cy - 12 < y || cy + 4 > y + h = Blank
  | otherwise = Translate (cx - k) cy (Scale 1 (-1) (A.label 0 0 14 (colA a c) (asciiText s)))
  where k = textW s 14 / 2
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
