-- ============================================
-- 12 視線の地図 ─ 目は、止まる（注視）と飛ぶ（サッカード）をくり返す。点の列から「止まっている所」を取り出し、熱の地図と、順番つきの道を描く。
-- 取り出し方は、速さのしきい値：となりの点との動きが、しきい値より遅ければ注視。続いた点を 1 つにまとめ、短すぎるものは捨てる。
-- 左と右は、同じ場所を同じ長さだけ見た、順番だけがちがう 2 つの読み方。熱の地図はまったく同じになり、順番は消える。
-- （カメラは使わない。視線は計算で作った合成データ）
-- 1〜3 見せ方　← → しきい値　↑↓ 熱のぼかし　N 別の記録　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (elemIndex, foldl', nub, sortBy)
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Ord (comparing)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

views :: [String]
views = ["raw points", "fixations and path", "heat map"]

pageW, pageH, hz :: Double                    -- 見ているページの大きさ、1 秒の点の数
pageW = 480
pageH = 684
hz = 60

areas :: [(String, Double, Double, Double, Double)]   -- ★ 区画の場所（名前、x、y、幅、高さ）
areas = [("title", 40, 60, 400, 56), ("photo", 40, 146, 190, 230), ("price", 262, 152, 178, 74), ("text", 262, 250, 178, 126), ("date", 40, 410, 250, 180), ("button", 320, 520, 120, 60)]

data Plan = Plan { pArea :: !Int, px0, py0, pms :: !Double }          -- 注視の計画：区画、場所、長さ（ミリ秒）
data Fix = Fix { fx, fy, fms :: !Double, fa, fb :: !Int }              -- 取り出した注視：場所、長さ、何番の点から何番まで
type Gaze = U.Vector (Double, Double, Int)                             -- 点の列（3 つ目は注視の番号。飛んでいるあいだは −1）

-- ---- 合成の視線
plan12 :: Int -> [Plan]                       -- はじめは上から順に、ときどきもどる。前の注視から、なるべく離れた所（24 回のくじの中で）
plan12 s = withSeed s (go [] [0, 0, 1, 1, 0, 2, 3, 3, 3, 4, 4, 2, 4, 4, 5, 3, 5, 1])
  where
    go out [] = pure (reverse out)
    go out (a : r) = do
      let (_, ax, ay, aw, ah) = at' areas a ("", 0, 0, 1, 1)
          far x y = minimum (1e3 : [ hyp (px0 v - x) (py0 v - y) | v <- out ])
      c <- replicateR 24 (do { u <- rnd; v <- rnd; let { x = ax + aw * (0.08 + 0.84 * u); y = ay + ah * (0.1 + 0.8 * v) }; pure (far x y, x, y) })
      let (_, bx, by) = foldl' (\p@(d, _, _) q@(e, _, _) -> if e > d then q else p) (-1, 0, 0) c
      u <- rnd
      go (Plan a bx by (200 + 330 * u) : out) r

hyp :: Double -> Double -> Double
hyp a b = sqrt (a * a + b * b)

gaze :: [Plan] -> Int -> Gaze                 -- 計画 → 1 秒 60 点の列。注視中は小さくゆれ、あいだは 3 点で飛ぶ
gaze fs s = U.fromList (concat (withSeed s (mapM one (zip3 [0 ..] (Nothing : map Just fs) fs))))
  where
    one (i, g, f) = do
      let fly = maybe [] (\q -> [ (px0 q + (px0 f - px0 q) * u, py0 q + (py0 f - py0 q) * u, -1) | k <- [1, 2, 3], let u = smooth01 (k / 4) ]) g
      z <- replicateR (jsRound (pms f / 1000 * hz)) (do { a <- randn; b <- randn; pure (px0 f + 1.7 * a, py0 f + 1.7 * b, i) })
      pure (fly ++ z)

-- ---- 注視の取り出し（速さのしきい値）と、熱の地図
fixOf :: Double -> Gaze -> [Fix]              -- となりとの距離が cut 以下の続きを 1 つの注視に。4 点（約 0.07 秒）より短いものは捨てる
fixOf cut p = go 0 1
  where
    n = U.length p
    go a i | i >= n = end a n
           | (x, y, _) <- p U.! i, (u, v, _) <- p U.! (i - 1), hyp (x - u) (y - v) <= cut = go a (i + 1)
           | otherwise = end a i ++ go i (i + 1)
    end a b | b - a < 4 = []
            | otherwise = let { q = U.slice a (b - a) p; m = i2d (b - a) } in [Fix (U.sum (U.map (\(x, _, _) -> x) q) / m) (U.sum (U.map (\(_, y, _) -> y) q) / m) (m / hz * 1000) a (b - 1)]

heatW, heatH :: Int
heatW = 40
heatH = 57

heatOf :: Double -> [Fix] -> U.Vector Double  -- 注視の長さを重みにした、ガウスの山の足し算（12 px きざみ）
heatOf sd fs = foldl' (\m f -> U.imap (\c v -> let { (j, i) = c `divMod` heatW; dx = i2d i * 12 + 6 - fx f; dy = i2d j * 12 + 6 - fy f; d = (dx * dx + dy * dy) / (2 * sd * sd) } in if d < 14 then v + fms f * exp (-d) else v) m) (U.replicate (heatW * heatH) 0) fs

heatCol :: Double -> RGB                      -- 数 → 色（明るさが一方向に変わる：クリーム → 黄土 → 赤 → こい赤）
heatCol v | v < 0.35 = mixCol (250, 226, 150) (238, 160, 70) (v / 0.35)
          | v < 0.75 = mixCol (238, 160, 70) (208, 60, 50) ((v - 0.35) / 0.4)
          | otherwise = mixCol (208, 60, 50) (110, 20, 50) ((v - 0.75) / 0.25)

areaAt :: Double -> Double -> Maybe Int       -- いちばん近い区画（40 px より近いもの）
areaAt x y = fmap snd (foldl' near1 Nothing [ (hyp (maximum [ax - x, 0, x - ax - aw]) (maximum [ay - y, 0, y - ay - ah]), k) | (k, (_, ax, ay, aw, ah)) <- ixs areas ])
  where near1 b (q, k) = if q < maybe 40 fst b then Just (q, k) else b

routeOf :: [(Double, Double)] -> [Int]        -- 見た区画の順番（同じ区画が続いたら 1 つに）
routeOf = foldr (\a r -> if take 1 r == [a] then r else a : r) [] . mapMaybe (uncurry areaAt)

pairsOf :: [Int] -> [(Int, Int)]              -- 「次に見る所」の組
pairsOf r = nub (zip r (drop 1 r))

data Read' = Read' { pts :: !Gaze, fixes :: ![Fix], heat :: !(U.Vector Double), route :: ![Int] }

data World = World { view0, seed :: !Int, cut0, blur, clock, play' :: !Double, reads' :: ![Read'], sweep :: ![(Double, Double)], top, simHeat, simPath :: !Double, auto :: !Bool }

start12 :: World
start12 = fresh (World 0 1 11 26 0 0 [] [] 1 0 0 True)

fresh :: World -> World                       -- 同じ注視の集まりを、2 つの順番で
fresh w = found w { reads' = [ Read' (gaze f (500 + seed w + k)) [] U.empty [] | (k, f) <- [(0, fs), (1, sortBy (comparing (\q -> elemIndex (pArea q) [3, 4, 2, 5, 1, 0])) fs)] ], play' = 0
                  } `with` \v -> v { sweep = [ (i * 2, i2d (length (fixOf (i * 2) (maybe U.empty pts (listToMaybe (reads' v)))))) | i <- [0 .. 30] ] }
  where { fs = plan12 (120 + seed w); with v f = f v }

found :: World -> World
found w = w { reads' = rs, top = maximum (1e-9 : map (\r -> if U.null (heat r) then 0 else U.maximum (heat r)) rs), simHeat = hs, simPath = ps }
  where
    rs = [ let f = fixOf (cut0 w) (pts r) in r { fixes = f, heat = heatOf (blur w) f, route = routeOf [ (fx v, fy v) | v <- f ] } | r <- reads' w ]
    (hs, ps) = case rs of
      [a, b] -> let { s1 = pairsOf (route a); s2 = pairsOf (route b); both = length (filter (`elem` s2) s1) }
                in (1 - U.sum (U.zipWith (\u v -> abs (u - v)) (heat a) (heat b)) / max 1e-9 (U.sum (U.zipWith max (heat a) (heat b))), i2d both / i2d (max 1 (length s1 + length s2 - both)))
      _ -> (0, 0)

main :: IO ()
main = runSketch (sketch "116-12 Map of the gaze" start12)
  { skBack = col kami
  , skStart = \_ -> printSelfTest selfTest >> pure start12
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "gaze-heatmap" env (scene env w) >> pure w
      k -> pure (onEvent env ev k w) }

longest :: World -> Double
longest w = i2d (maximum (1 : map (U.length . pts) (reads' w)))

step :: Double -> World -> World
step dt w0 = w1 { play' = min (longest w1) (play' w1 + dt * longest w1 / 4) }
  where
    w1 | auto w0 = let c = clock w0 + dt in (maybe id change (turnOf 5 (clock w0) dt) w0) { clock = c, view0 = floorI (c / 5) `mod` 3 }
       | otherwise = w0
    change r w = if r `mod` 3 == 0 then fresh w { seed = seed w + 1 } else w { play' = 0 }

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w
  | Just p <- clickOf env ev = maybe w (\c -> m { view0 = c, play' = 0 }) (chipHit views 32 80 p)
  | digitOf k >= 1 && digitOf k <= 3 = m { view0 = digitOf k - 1, play' = 0 }
  | otherwise = case k of
      Ch 'a' -> w { auto = not (auto w) }
      Ch 'r' -> start12
      Ch 'n' -> fresh m { seed = seed w + 1 }
      ArrR -> found m { cut0 = clampv (cut0 w + 2) 1 59 }
      ArrL -> found m { cut0 = clampv (cut0 w - 2) 1 59 }
      ArrU -> found m { blur = clampv (blur w + 6) 14 62 }
      ArrD -> found m { blur = clampv (blur w - 6) 14 62 }
      _ -> w
  where m = w { auto = False }

pagePic :: Picture                            -- 見ているページ（作りものの「植物園のきっぷ」）
pagePic = Pictures (
  [ roundA 255 linec 8 (-2) (-2) 484 688, roundA 255 wh 8 0 0 480 684, roundA 255 yuka 8 0 0 480 36, boxA 255 yuka 0 18 480 18, roundA 255 wh 4 18 14 120 8
  , roundA 200 ink 4 40 66 330 16, roundA 110 ink 4 40 92 250 10, roundA 255 paleg 8 40 146 190 230, sprig 135 360 170 (-0.3) yuka, sprig 135 360 185 0.35 yuka
  , roundA 255 kara 5 262 160 120 32, roundA 120 dimc 4 262 206 150 9 ]
  ++ [ roundA 120 dimc 4 262 (258 + i2f k * 20) (178 - i2f ((k * 37) `mod` 60)) 8 | k <- [0 .. 5 :: Int] ]
  ++ [ roundA 255 (if r == 2 && c == 3 then yuka else if (r + c) `mod` 4 /= 0 then paleb else (232, 230, 224)) 4 (40 + i2f c * 36) (410 + i2f r * 45) 31 38 | r <- [0 .. 3 :: Int], c <- [0 .. 6 :: Int] ]
  ++ [ roundA 255 aka 28 320 520 120 60, roundA 255 wh 4 350 545 60 10, roundA 70 dimc 4 40 625 300 8, roundA 70 dimc 4 40 645 220 8 ])
  where wh = (255, 255, 255)

scene :: Env -> World -> Picture
scene env w = view env (
  [ noteBg env
  , hudTitle env "Map of the gaze" "1-3 how to show it   LEFT RIGHT threshold   UP DOWN blur of the heat   N another record   A auto   R restart   S save   (no camera is used)"
  , drawChips views (view0 w) 32 80 ]
  ++ concat [ reading i r | (i, r) <- ixs (reads' w) ]
  -- ---- 右：しきい値と、熱の地図のちがい
  ++ [ sheet sx y sw h1 "Threshold and fixations found", plotAxes g "movement per point (px)" "fixations" [0, 20, 40, 60] [0, 18, 36]
  , seg 255 2 yuka (gx g) (gY g 18) (gx g + gw g) (gY g 18), drawCurve g aoi 3 [ (a, min 45 b) | (a, b) <- sweep w ], seg 255 2.5 aka (gX g (cut0 w)) (gy g) (gX g (cut0 w)) (gy g + gh g)
  , say ("truly 18. Now " ++ show nf) (sx + 16) (y + h1 - 34) (if nf == 18 then okc else aka) 15 L, sayFit "too small: cut up. too large: merged" (sx + 16) (y + h1 - 11) dimc 14 L (sw - 28)
  , sheet sx y2 sw h2 "How alike are P and Q?" ]
  ++ concat [ [say s (sx + 16) b ink 14 L, say (pc v 0) (sx + sw - 16) b c 17 R, hbar (sx + 16) (b + 8) (sw - 32) 12 v c] | (q, (s, v, c)) <- ixs [("heat map", simHeat w, aka), ("where next (order)", simPath w, aoi)], let b = y2 + 62 + i2f q * 46 ]
  ++ [ sayBox "A heat map adds up \"where\" and \"how long\". The order is not in it, so show the path (2) as well." (sx + 16) (y2 + 160) (sw - 30) ink
  , sayBox "Long looking is not always liking. Maybe it was hard to read." (sx + 16) (y2 + 254) (sw - 30) dimc
  , note env "Synthetic gaze (no camera). Yellow = while jumping. Circle area = roughly the time spent looking"
  , autoBadge env (auto w), drawSelfTest env ])
  where
    y = 122
    h = envH env - y - 34
    bw = (envW env - 62) * 0.7
    wd = (bw - 18) / 2
    k0 = min ((wd - 32) / d2f pageW) ((h - 86) / d2f pageH)
    n = floorI (play' w)
    reading i r =
      [ sheet x y wd h ("Reading " ++ take 1 (drop i "PQ") ++ (if i == 0 then ": from top to bottom" else ": same places, other order")), Translate ox oy (Scale k0 k0 pagePic) ]
      ++ (case view0 w of
            0 -> [ dotA (if q < 0 then 230 else 102) (if q < 0 then kara else aoi) (mx a) (my b) ((if q < 0 then 6 else 6.8) * k0) | (a, b, q) <- U.toList (U.take n (pts r)) ]
                 ++ [ ringAt 255 (4 * k0) aka (mx a) (my b) (40 * k0) | Just (a, b, _) <- [pts r U.!? n] ]
            1 -> let f = filter ((<= n) . fa) (fixes r)
                 in linePA 190 (3 * k0) aka [ (mx (fx v), my (fy v)) | v <- f ]
                    : concat [ [dotA 255 panelc (mx (fx v)) (my (fy v)) (d + 2), dotA 215 aoi (mx (fx v)) (my (fy v)) d, say (show (q + 1)) (mx (fx v)) (my (fy v) + 5) panelc 14 C] | (q, v) <- ixs f, let d = (2 * d2f (sqrt (fms v)) * 0.78 + 8) * k0 ]
            _ -> [ boxA (d2f a) (heatCol u) (mx (i2d (c `mod` heatW) * 12)) (my (i2d (c `div` heatW) * 12)) cell cell
                 | (c, v) <- ixs (U.toList (heat r)), let { u = clampv (v / top w) 0 1; a = 225 * clampv (u * 5) 0 1 * fade }, a > 3 ])
      ++ [ sayFit ("order: " ++ joinWith " > " (map nm (take 6 (route r))) ++ (if length (route r) > 6 then " ..." else "")) (x + 14) (y + h - 14) ink 14 L (wd - 26) ]
      where
        x = 32 + i2f i * (wd + 18)
        ox = x + (wd - d2f pageW * k0) / 2
        oy = y + 42
        mx v = ox + d2f v * k0
        my v = oy + d2f v * k0
    nm a = let (s, _, _, _, _) = at' areas a ("", 0, 0, 0, 0) in s
    cell = 12 * k0
    fade = clampv (play' w / (longest w * 0.3)) 0 1 * 0.85
    nf = maybe 0 (length . fixes) (listToMaybe (reads' w))
    sx = 32 + bw + 18
    sw = envW env - sx - 30
    h1 = h * 0.42
    g = G (sx + 48) (y + 56) (sw - 68) (h1 - 152) 0 60 0 45
    y2 = y + h1 + 16
    h2 = h - h1 - 16

-- ---------- やってみよう ----------
-- 1. 3 の熱の地図だけを見て、どちらが P か当てられる？ 2 ならどう？
-- 2. ← → で、注視が 18 個になる範囲をさがそう。どれくらい広い？
-- 3. ↑ でぼかしを大きくすると、熱の地図の印象はどう変わる？ 正しいぼかしはある？
-- 4. ★ areas のボタン（button）を左上に動かすと、2 つの読み方はどう変わる？（区画をまわる順番の計画は同じ）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("植えつけた 18 の注視が、18 個見つかる", length f == 18)
  , ("場所のずれは 3 px 以内、長さのずれは 0.05 秒以内", and [ hyp (fx v - px0 q) (fy v - py0 q) < 3 && abs (fms v - pms q) < 50 | (v, q) <- zip f ps ])
  , ("しきい値を小さくしすぎると切れ、とても大きくすると全部が 1 つになる", length (fixOf 0.01 p) < 18 && length (fixOf 1e4 p) == 1 && length (fixOf 3.5 p) > 18)
  , ("熱の地図は、見た順番を変えても同じ", U.and (U.zipWith (\a b -> near a b 1e-6) h (heatOf 26 (reverse fs))) && U.maximum h > 0)
  , ("でも、順番（次に見る所）は変わる", rt fs /= rt (reverse fs) && rt fs == reverse (rt (reverse fs)))
  , ("1 つの注視の山の合計 = 長さ × 2πσ² ÷ ます目の面積", near (U.sum (heatOf 26 [Fix 246 342 300 0 0]) / (300 * 2 * pi * 26 * 26 / 144)) 1 0.01)
  , ("点の列から取り出しても、2 つの順番の熱の地図はほぼ同じ", corrOf (U.toList (heatOf 26 f)) (U.toList (heatOf 26 (fixOf 11 (gaze (reverse ps) 9)))) > 0.99) ]
  where
    ps = plan12 1
    fs = [ Fix (px0 q) (py0 q) (pms q) 0 0 | q <- ps ]
    p = gaze ps 2
    f = fixOf 11 p
    h = heatOf 26 fs
    rt v = routeOf [ (fx q, fy q) | q <- v ]

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（実験ノート：クリーム色の紙、青いインク、赤えんぴつ、ユーカリの葉）
type RGB = (Float, Float, Float)

kami, panelc, ink, dimc, aoi, aka, yuka, kara, sumi, linec, paleb, paleg, paler, okc, badc :: RGB
kami = (247, 240, 221)                        -- ノートの紙
panelc = (255, 253, 246)                      -- はった紙
ink = (30, 44, 92)                            -- 文字（青インク）
dimc = (98, 96, 112)                          -- 小さい文字（えんぴつ）
aoi = (48, 88, 168)
aka = (206, 66, 62)
yuka = (94, 146, 124)                         -- ユーカリの葉
kara = (200, 146, 58)
sumi = (128, 106, 160)
linec = (219, 212, 194)
paleb = (203, 217, 236)
paleg = (207, 224, 212)
paler = (246, 214, 206)
okc = (28, 112, 82)
badc = (186, 30, 40)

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

-- 実験ノートのページ：方眼と、赤い線と、とじ穴（ふつうの大きさのときは 1 回だけ作って使いまわす）
noteBg :: Env -> Picture
noteBg env = if envW env == 1280 && envH env == 800 then note1280 else noteOf (envW env) (envH env)

note1280 :: Picture
note1280 = noteOf 1280 800

noteOf :: Float -> Float -> Picture
noteOf w h = Pictures (
  boxA 255 kami 0 0 w h
  : [ Color (colA 33 (88, 128, 190)) (Line [(x, 0), (x, h)]) | x <- takeWhile (< w) (iterate (+ 24) 32.5) ]
  ++ [ Color (colA 33 (88, 128, 190)) (Line [(0, y), (w, y)]) | y <- takeWhile (< h) (iterate (+ 24) 8.5) ]
  ++ [ Color (colA 90 aka) (Line [(20.5, 0), (20.5, h)]) ]
  ++ [ dotA 56 (70, 60, 50) 10 (h * (i2f k + 0.5) / 6) 10 | k <- [0 .. 5] ])

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ say t 30 36 ink 20 L, seg 255 2.5 aka 30 45 (30 + textW t 20) 44, sayFit s 30 66 dimc 14 L (envW env - 60) ]

note :: Env -> String -> Picture              -- 左下の 1 行
note env s = sayFit s 32 (envH env - 12) dimc 14 L (envW env - 430)

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 206) (envH env - 14) (if on then yuka else dimc) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> Picture     -- ノートにはった 1 枚の紙（最後は見出し）
sheet x y w h ttl = sheetW x y w h ttl (w - 28)

sheetW :: Float -> Float -> Float -> Float -> String -> Float -> Picture     -- 見出しの幅も決める
sheetW x y w h ttl tw = Pictures
  [ roundA 34 (70, 60, 40) 5 (x + 3) (y + 4) w h, panelR 5 x y w h, boxA 90 yuka (x + w - 70) (y - 6) 46 13
  , if null ttl then Blank else sayFit ttl (x + 16) (y + 26) ink 15 L tw ]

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
-- ---- えらぶ札（クリックでも選べる。番号つき）
chipBoxes :: [String] -> Float -> Float -> [Box]
chipBoxes items x y = [ (l, y, w, 28) | (l, w) <- zip (scanl (\a w -> a + w + 8) x ws) ws ]
  where ws = [ textW (show i ++ " " ++ s) 14 + 24 | (i, s) <- zip [1 :: Int ..] items ]

drawChips :: [String] -> Int -> Float -> Float -> Picture     -- sel = 選んでいる番号（0 から）
drawChips items sel x y = Pictures [ Pictures [ roundA 255 (if i == sel then aoi else paleb) 14 l t w h, say (show (i + 1) ++ " " ++ s) (l + 12) (t + 19) (if i == sel then panelc else ink) 14 L ] | (i, (s, (l, t, w, h))) <- ixs (zip items (chipBoxes items x y)) ]

chipHit :: [String] -> Float -> Float -> (Float, Float) -> Maybe Int     -- クリックした札
chipHit items x y p = listToMaybe [ i | (i, b) <- ixs (chipBoxes items x y), inBox p b ]
sprig :: Float -> Float -> Float -> Double -> RGB -> Picture          -- ユーカリの小枝。(x, y) = 根もと、a = 向き
sprig x y s a c = turnAt x y a (
  seg 255 (max 1 (s * 0.02)) c 0 0 0 (-s)
  : [ Translate 0 (-s * i2f k / 5.4) (turnAt 0 0 (q * 0.95) [ell 255 (mixCol c panelc (0.1 + 0.07 * i2d k)) 0 (-s * 0.12) (s * (0.17 - 0.014 * i2f k)) (s * (0.25 - 0.018 * i2f k))]) | k <- [1 .. 5 :: Int], q <- [-1, 1] ])

scrs :: [String]                              -- 6 つの画面の名前
scrs = ["entrance", "date", "people", "name", "payment", "done"]

appPic :: Float -> Float -> Float -> Float -> Int -> RGB -> Double -> Picture   -- ためす画面 1 枚。scr = scrs の番号、tone = 色、busy = ごちゃごちゃさ 0〜1
appPic x y w h scr tone busy = Pictures ([roundA 255 (50, 54, 70) 9 (x - 4) (y - 4) (w + 8) (h + 8), roundA 255 wh 6 x y w h, Translate x y (Scale u u (Pictures inner))])
  where
    u = w / 100
    hh = h / u
    wh = (255, 255, 255)
    pale = mixCol tone panelc 0.78
    mid = mixCol tone panelc 0.45
    b1 c a b p q = boxA 255 c a b p q
    b2 c a b p q r = roundA 255 c r a b p q
    rr = min 8 (6 / u)
    bar = polyA 255 tone ([ (rr - rr * cos t, rr - rr * sin t) | k <- [0 .. 4 :: Int], let t = i2f k * pi / 8 ] ++ [ (100 - rr + rr * sin t, rr - rr * cos t) | k <- [0 .. 4 :: Int], let t = i2f k * pi / 8 ] ++ [(100, 15), (0, 15)])
    t0 = if busy > 0 then 28 else 22
    go = [ b2 tone 18 (hh - 19) 64 11 5, b2 wh 38 (hh - 15.2) 24 3 1 ]
    inner = [ bar, b2 wh 6 6 30 3.4 1.5, b1 wh 86 4.5 8 1.6, b1 wh 86 7.5 8 1.6 ]
      ++ [ boxA 150 kara (6 + i2f k * 23) 17 20 7 | busy > 0, k <- [0 .. jsRound (busy * 4) - 1] ] ++ body
    body = case scr of
      0 -> [ b2 pale 8 t0 84 44 4, sprig 50 (t0 + 42) 36 (-0.35) tone, sprig 50 (t0 + 42) 38 0.4 tone, b1 mid 8 (t0 + 50) 60 4, b1 mid 8 (t0 + 58) 74 3, b1 mid 8 (t0 + 64) 48 3 ] ++ go
      1 -> [ b1 (if r * 7 + c == 17 then tone else if (r * 5 + c * 3) `mod` 7 < 2 then (228, 226, 220) else pale) (8 + i2f c * 12.2) (t0 + 8 + i2f r * 13) 10.4 11 | r <- [0 .. 4], c <- [0 .. 6 :: Int] ] ++ [ b1 mid 30 t0 40 4 ] ++ go
      2 -> concat [ [ b1 mid 8 (a + 6) 30 5, dotA 255 pale 54 (a + 8) 14, dotA 255 pale 86 (a + 8) 14, b1 tone 50.5 (a + 7.2) 7 1.7, b1 tone 82.5 (a + 7.2) 7 1.7, b1 tone 85.2 (a + 4.5) 1.7 7, b1 tone 67 (a + 3) 6 10 ] | r <- [0 .. 2 :: Int], let a = t0 + 24 * i2f r ] ++ go
      5 -> [ dotA 255 tone 50 (hh * 0.42) 46, lineP 5 wh [(39, hh * 0.42), (47, hh * 0.42 + 9), (62, hh * 0.42 - 9)], b1 mid 20 (hh * 0.42 + 32) 60 5, b1 mid 30 (hh * 0.42 + 42) 40 3 ]
      _ -> [ p | scr == 4, p <- [b2 mid 14 t0 72 32 4, b1 kara 20 (t0 + 8) 11 8, b1 wh 20 (t0 + 21) 46 3] ]
           ++ concat [ [b1 mid 8 (b + i2f r * 18) 26 3, b1 pale 8 (b + 5 + i2f r * 18) 84 9] | let b = if scr == 4 then t0 + 38 else t0, r <- [0 .. (if scr == 3 then 3 else 2) :: Int] ] ++ go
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
