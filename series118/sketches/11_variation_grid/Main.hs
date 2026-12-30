-- ============================================
-- 11 案をひろげる ─ 花びんの案が 90 こ。点の高い順に 6 こ選ぶと、似た案ばかりになる。1 つ選ぶたびに「まだ似た案がない所」を大事にすると、案がひろがる。
-- よさ F(選んだ組)= 全部の案について「選んだ中でいちばん似ているものとの似かた」の平均 + λ × 点の平均。足すほど、得する量はへっていく（劣モジュラ）。そういう F では、1 つずつ欲ばりに選んでも、かならず最高の (1 − 1/e) ≒ 63 % 以上になる。
-- 引きずられる模型（この教材で決めた模型）：合成の作り手 40 人の次の案は、見せられた案のうち近いものへ、強さ w だけ引きよせられる。
-- 1〜3 選び方　← → 点の重み λ　↑↓ 見せる数　Z X 引きずられる強さ　N 別の案　花びんをクリック = はじめの 1 つに　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Exception (evaluate)
import Data.Bits (setBit, shiftR, testBit, xor, (.&.), (.|.))
import Data.List (findIndex, foldl', sort, sortBy)
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Ord (comparing)
import qualified Data.Set as Set
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

many :: Int
many = 90                                     -- ★ 案の数

alike :: Double
alike = 0.16                                  -- ★ 似ているとみなす広さ

ways :: [String]
ways = ["highest score", "spread out too", "at random"]

data Idea = Idea { iu, iv, score :: !Double, tint :: !Int } deriving Eq     -- 細い〜ふっくら、口がせまい〜広い（0〜1）、点、色
data Ideas = Ideas { ideas :: !(V.Vector Idea), sim :: !(U.Vector Double) }        -- 案と、2 つずつの似かた

data World = World { auto :: !Bool, way :: !Int, lam :: !Double, showN :: !Int, pull :: !Double, seedN :: !Int, clock, age :: !Double
                   , pool :: !Ideas, first :: !(Maybe Int), picks :: ![Int], after :: ![Idea], table :: ![(Double, Double, Double)] }

start11 :: World
start11 = fresh (World True 0 0.3 6 0.6 1 0 0 (pack []) Nothing [] [] [])

fresh, pick :: World -> World
fresh w = pick w { first = Nothing, pool = pack (makeIdeas many (seedN w)) }
pick w = foldl' (\u (a, b, c) -> a `seq` b `seq` c `seq` u) () t `seq` w { picks = p, after = nextIdeas (chosen a p) (pull w) 5, table = t, age = 0 }
  where
    a = pool w
    pickBy k = choose a (showN w) k (lam w) (first w) (showN w) (seedN w)
    p = pickBy (way w)
    t = [ (cover a q, meanOf (map score (chosen a q)), spread (nextIdeas (chosen a q) (pull w) 5)) | k <- [0, 1, 2], let q = pickBy k ]

-- ---- 案と、似かた
makeIdeas :: Int -> Int -> [Idea]             -- 点は、この教材で決めた 2 つの山
makeIdeas n seed = withSeed (seed * 41 + 2) (replicateR n (do
  u <- rnd
  v <- rnd
  e <- randn
  c <- rndInt 3
  let g a b s = exp (negate ((u - a) ** 2 + (v - b) ** 2) / (2 * s * s))
  pure (Idea u v (clampv (0.95 * g 0.72 0.3 0.17 + 0.72 * g 0.2 0.75 0.14 + 0.15 + 0.08 * e) 0 1) c)))

like :: Idea -> Idea -> Double                -- 似かた 0〜1
like a b = exp (negate ((iu a - iu b) ** 2 + (iv a - iv b) ** 2) / (2 * alike * alike))

pack :: [Idea] -> Ideas
pack l = Ideas v (U.fromList [ like a b | a <- l, b <- l ])
  where v = V.fromList l

size :: Ideas -> Int
size = V.length . ideas

simOf :: Ideas -> Int -> U.Vector Double      -- 案 i と、全部の案との似かた
simOf a i = U.slice (i * size a) (size a) (sim a)

chosen :: Ideas -> [Int] -> [Idea]
chosen a = mapMaybe (ideas a V.!?)

nearest :: Ideas -> [Int] -> U.Vector Double  -- 案ごとに、選んだ中でいちばん似ているものとの似かた
nearest a = foldl' (\t i -> U.zipWith max t (simOf a i)) (U.replicate (size a) 0)

cover :: Ideas -> [Int] -> Double
cover a s = U.sum (nearest a s) / i2d (max 1 (size a))

worth :: Ideas -> [Int] -> Double -> Int -> Double        -- よさ F（n = 見せる数）
worth a s l n = cover a s + l * sumOf (map score (chosen a s)) / i2d (max 1 n)

choose :: Ideas -> Int -> Int -> Double -> Maybe Int -> Int -> Int -> [Int]     -- 選ぶ番号の列：k こ、選び方、λ、はじめの 1 つ、見せる数、種
choose a k0 how l start n seed = case how of
  0 -> take k (s0 ++ filter (`notElem` s0) (map snd (sortBy (comparing (\(q, i) -> (negate q, i))) [ (score q, i) | (i, q) <- ixs (V.toList (ideas a)) ])))
  2 -> withSeed (seed * 7 + 1) (lots s0)
  _ -> greedy s0 (nearest a s0)
  where
    k = min k0 (size a)
    s0 = maybe [] pure start
    lots s | length s >= k = pure s
           | otherwise = do { i <- rndInt (size a); lots (if i `elem` s then s else s ++ [i]) }
    greedy s t
      | length s >= k = s
      | otherwise = greedy (s ++ [b]) (U.zipWith max t (simOf a b))
      where
        b = fst (foldl' better (-1, -1) [ (i, gain i) | i <- rangeN (size a), i `notElem` s ])
        better (i, m) (j, g) = if g > m + 1e-12 then (j, g) else (i, m)
        gain i = U.sum (U.zipWith (\p q -> max 0 (p - q)) (simOf a i) t) / i2d (size a) + l * maybe 0 score (ideas a V.!? i) / i2d (max 1 n)

-- ---- 合成の作り手：自分の案（一様なくじ）が、いちばん近い見本へ w だけ引きよせられる
nextIdeas :: [Idea] -> Double -> Int -> [Idea]
nextIdeas shown w seed = withSeed (seed * 1009) (replicateR 40 (do
  u <- rnd
  v <- rnd
  e <- randn
  f <- randn
  let { o = Idea u v 0 0; b = at' shown (argMax [ like o s + 1e-9 / (1e-9 + (iu s - u) ** 2 + (iv s - v) ** 2) | s <- shown ]) o }
  pure (Idea (clampv (u + (iu b - u) * w + 0.03 * e) 0 1) (clampv (v + (iv b - v) * w + 0.03 * f) 0 1) 0 0)))

spread :: [Idea] -> Double                    -- 6 × 6 の区画のうち、案のある区画の割合
spread ps = i2d (Set.size (Set.fromList [ min 5 (floorI (iu p * 6)) + 6 * min 5 (floorI (iv p * 6)) | p <- ps ])) / 36

main :: IO ()
main = runSketch (sketch "118-11 Spreading the ideas" start11)
  { skBack = col paper
  , skStart = \_ -> printSelfTest selfTest >> evaluate start11
  , skStep = \_ dt w -> evaluate (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "variation-grid" env (scene env w) >> pure w
      k -> evaluate (onEvent env ev k w) }

step :: Double -> World -> World
step dt w0
  | not (auto w0) = w
  | k /= way w || l /= lam w = pick w { clock = c, way = k, lam = l }
  | otherwise = w { clock = c }
  where
    w = w0 { age = age w0 + dt }
    c = clock w + dt
    q = floorI (c / 6) `mod` 4
    (k, l) = (at' [0, 1, 1, 2] q 0, if q == 2 then 1.5 else 0.3)

scene :: Env -> World -> Picture
scene env w = view env
  [ printBg env, hudTitle env "Spreading the ideas" "1-3 way to choose   LEFT RIGHT weight of score   UP DOWN how many   Z X pull   N other ideas   click a vase = start from it   A auto   R restart   S save"
  , drawChips ways (way w) 30 80, shelf (30, 118, lw, h * 0.44) w, wall (wallBox env) w, side (48 + lw, 84, bw - lw - 18, h) w, autoBadge env (auto w), drawSelfTest env ]
  where { bw = envW env - 60; lw = bw * 0.6; h = envH env - 124 }

wallBox :: Env -> Box
wallBox env = let { h = envH env - 124; gh = h * 0.44 } in (30, 118 + gh + 14, (envW env - 60) * 0.6, h - gh - 48)

tiles :: Box -> [Box]                         -- 下の表の、ますの場所
tiles (x, y, w, h) = [ (x + 14 + i2f (i `mod` 18) * cw, y + 38 + i2f (i `div` 18) * ch, cw, ch) | i <- rangeN many ]
  where { cw = (w - 28) / 18; ch = (h - 48) / 5 }

vase :: Idea -> Float -> Float -> Float -> RGB -> Picture     -- 花びん。(x, y) = 底のまん中、s = 高さ。u と v から輪かくを作る
vase a x y s c = Pictures ([ polyA 255 c [(x + p, yp), (x + q, yq), (x - q, yq), (x - p, yp)] | (i, (p, q)) <- ixs (zip rs (drop 1 rs)), let { yp = y - s * i2f i / i2f n; yq = y - s * i2f (i + 1) / i2f n - (if i == n - 1 then 0 else 0.4) } ]
  ++ (if s > 60 then [ boxA 70 (255, 255, 255) (x - r t) (y - s * d2f t) (2 * r t) (s * 0.035) | t <- [0.3, 0.42, 0.72] ] ++ [ell 255 (mixCol c ink 0.35) x (y - s) (2 * r 1) (s * 0.05)] else []))
  where
    n = if s > 60 then 24 else 12 :: Int
    rs = [ r (i2d i / i2d n) | i <- [0 .. n] ]
    r t = let b = sin (pi * t ** 0.85) in s * d2f ((0.11 + 0.06 * iu a) * (1 - t) ** 3 + (0.1 + 0.3 * iu a) * b * (1 - 0.35 * t) + (0.05 + 0.24 * iv a) * t ** 5 + 0.045 * (1 - b))

inkOf :: Idea -> RGB
inkOf a = at' [inko, inkb, inkm] (tint a) inko

shelf :: Box -> World -> Picture              -- 上：見せる案
shelf (x, y, w, h) wd = Pictures (
  [ sheet x y w h ("the " ++ show (length (picks wd)) ++ " ideas shown to people (" ++ at' ways (way wd) "" ++ ")"), roundA 255 palm 3 (x + 14) (y + h - 42) (w - 28) 8 ]
  ++ concat [ [ vase a px (y + h - 42 - (1 - u) * 14) (s * (0.7 + 0.3 * u)) (inkOf a), say ("score " ++ fmtN (score a * 100) 0) px (y + h - 14) dimc 14 C ] ++ [ say "start" px (y + 46) txo 14 C | first wd == Just i ]
            | (k, i) <- ixs (picks wd), Just a <- [ideas (pool wd) V.!? i], let { u = d2f (smooth01 ((age wd - i2d k * 0.12) / 0.3)); px = x + 18 + (i2f k + 0.5) * cw } ])
  where { cw = (w - 36) / i2f (max 1 (length (picks wd))); s = min (h - 96) (cw * 1.25) }

wall :: Box -> World -> Picture               -- 下：全部の案
wall b@(x, y, w, h) wd = Pictures (
  sheet x y w h "all ideas (orange tile = shown; the bluer, the more like a shown one)"
  : [ Pictures [if on then roundA 255 palo 5 (tx + 1) (ty + 1) (cw - 2) (ch - 2) else Blank, vase a (tx + cw / 2) (ty + ch - 5) (min (ch - 12) (cw * 1.3)) (if on then inkOf a else mixCol (228, 222, 208) (130, 150, 186) c)]
    | (i, ((tx, ty, cw, ch), (a, c))) <- ixs (zip (tiles b) (zip (V.toList (ideas (pool wd))) (U.toList (nearest (pool wd) (picks wd))))), let on = i `elem` picks wd ])

side :: Box -> World -> Picture
side (x, y, w, h) wd = Pictures (
  [ sheet x y w h "map of ideas, and the ideas that come next", roundA 255 (250, 246, 235) 6 x0 y0 s s, frameR 1 linec 6 x0 y0 s s
  , clipBox x0 y0 s s 6 [ dotA 34 inkb px py (d2f alike * 2.6 * s) | a <- shown, let (px, py) = p a ] ]
  ++ [ dotA 255 (mixCol (214, 208, 196) (110, 104, 110) (score a)) px py 5 | a <- V.toList (ideas (pool wd)), let (px, py) = p a ]
  ++ [ ringAt 255 1.6 inko px py 9 | a <- after wd, let (px, py) = p a ] ++ [ dotA 255 inkb px py 13 | a <- shown, let (px, py) = p a ]
  ++ [ say "thin -> full" (x0 + s) (y0 + s + 18) dimc 14 R, turnAt (x0 - 10) (y0 + s) (-pi / 2) [say "narrow mouth -> wide" 0 0 dimc 14 L]
     , dotA 255 inkb (x0 + 6) (y0 + s + 34) 11, say "shown" (x0 + 18) (y0 + s + 39) inkb 14 L, ringAt 255 1.6 inko (x0 + 92) (y0 + s + 34) 9, say "next ideas of 40 makers" (x0 + 104) (y0 + s + 39) txo 14 L
     , say "score / spread of shown / spread of next" (x + 18) y1 ink 14 L ]
  ++ [ Pictures ((if k == way wd then roundA 255 palo 8 (x + 10) (yy - 16) (w - 20) 44 else Blank) : say nm (x + 18) yy ink 14 L
         : [ Pictures [hbar bx (yy + 8) (bw - 48) 11 v c, say (fmtN (v * 100) 0) (bx + bw - 42) (yy + 19) ink 14 L] | (j, (v, c)) <- ixs [(good, inkm), (cov, inkb), (nxt, inko)], let bx = x + 18 + i2f j * bw ])
     | (k, (nm, (cov, good, nxt))) <- ixs (zip ways (table wd)), let yy = y1 + 26 + i2f k * 48 ]
  ++ [ sayFit ("weight of score " ++ fmtN (lam wd) 1 ++ "   shown " ++ show (showN wd) ++ "   pull " ++ fmtN (pull wd) 1) (x + 18) y2 ink 14 L (w - 36)
     , if y2 + 60 < y + h then sayBox "The first ideas people see pull their next ones. So spread out what is shown first." (x + 18) (y2 + 24) (w - 36) dimc else Blank ])
  where
    s = min (w - 70) (h * 0.42)
    (x0, y0, bw) = (x + 44, y + 42, (w - 36) / 3)
    y1 = y0 + s + 68
    y2 = y1 + 190
    p a = (x0 + d2f (iu a) * s, y0 + s - d2f (iv a) * s)
    shown = chosen (pool wd) (picks wd)

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start11
  Ch 'n' -> fresh m { seedN = seedN w + 1 }
  Ch 'x' -> pick m { pull = min 1 (tenth (pull w + 0.1)) }
  Ch 'z' -> pick m { pull = max 0 (tenth (pull w - 0.1)) }
  ArrR -> pick m { lam = min 3 (tenth (lam w + 0.3)) }
  ArrL -> pick m { lam = max 0 (tenth (lam w - 0.3)) }
  ArrU -> pick m { showN = min 10 (showN w + 1) }
  ArrD -> pick m { showN = max 2 (showN w - 1) }
  _ | d >= 1 && d <= 3 -> pick m { way = d - 1 }
    | Just p <- clickOf env ev -> case (chipHit ways 30 80 p, findIndex (inBox p) (tiles (wallBox env))) of
        (Just c, _) -> pick m { way = c }
        (_, Just i) -> pick m { first = if first w == Just i then Nothing else Just i }
        _ -> w
  _ -> w
  where { m = w { auto = False }; d = digitOf k; tenth v = i2d (jsRound (v * 10)) / 10 }

-- ---------- やってみよう ----------
-- 1. 1 と 2 を切りかえて、見せる 6 案の点とひろがりをくらべよう。点はどれだけ下がる？
-- 2. λ（weight of score）を 3 まで上げると、2 は何に近づく？ 0 では？
-- 3. X で引きずられる強さを 1 にすると、だいだいの輪はどこに集まる？
-- 4. 自分の案を先に出してから、しくみの案を見る。順番を変えると、何がちがうだろう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("1 つずつ欲ばりに選んだ F は、全部の組をためした最高の 63 % 以上で、最高はこえない（12 回）", and [ g >= (1 - 1 / exp 1) * best - 1e-9 && g <= best + 1e-9 | (g, best) <- greedy3 ])
  , ("じっさいには、最高の 90 % 以上に届いている", minimum (map (uncurry (/)) greedy3) > 0.9)
  , ("F は、足すほど増えるが、増え方はへっていく（7 案の部分の組を全部調べた）", sub && mono)
  , ("ひろがりは「ひろがりも大事に」、点は「点の高い順」がいちばん", sizes && wd 1 > wd 0 + 0.1 && wd 1 > wd 2 && qu 0 > qu 1 && qu 0 > qu 2)
  , ("点の重みをとても大きくすると、点の高い順と同じ組になる", sort (pickB 1 1000 Nothing) == sort tp)
  , ("引きずられる強さが 0 なら、何を見せても次の案は同じ", nextIdeas s0 0 4 == nextIdeas s1 0 4)
  , ("強く引きずられるほど次の案はせまく、ひろげて見せるとせばまりにくい", m s0 0.8 < m s0 0.2 - 0.1 && m s1 0.8 > m s0 0.8)
  , ("はじめの 1 つを決めると、それは残り、似た案はよけられる", take 1 p17 == [17] && all (\i -> simOf b17 i U.! 17 < 0.9) (drop 1 p17)) ]
  where
    greedy3 = [ (worth a (choose a 3 1 l Nothing 3 1) l 3, maxOf [ worth a [i, j, k] l 3 | i <- [0 .. 12], j <- [i + 1 .. 12], k <- [j + 1 .. 12] ]) | t <- [0 .. 11], let { a = pack (makeIdeas 13 (500 + t)); l = at' [0, 0.3, 2] (t `mod` 3) 0 } ]
    small = pack (makeIdeas 7 9)
    f = U.fromList [ worth small (filter (testBit mk) [0 .. 6]) 0.5 3 | mk <- [0 .. 127 :: Int] ]
    steps = [ (f U.! setBit s i - f U.! s, f U.! setBit t i - f U.! t) | s <- [0 .. 127 :: Int], t <- [0 .. 127], s .&. t == s, i <- [0 .. 6], not (testBit t i) ]
    sub = all (\(a, b) -> b <= a + 1e-9) steps
    mono = all (\(a, _) -> a >= -1e-12) steps
    trials = [ [ (cover b p, meanOf (map score (chosen b p)), Set.size (Set.fromList p)) | k <- [0, 1, 2], let p = choose b 6 k 0.3 Nothing 6 s ] | s <- [1 .. 10], let b = pack (makeIdeas many s) ]
    sizes = and [ n == 6 | t <- trials, (_, _, n) <- t ]
    wd k = meanOf [ c | t <- trials, (c, _, _) <- take 1 (drop k t) ]
    qu k = meanOf [ q | t <- trials, (_, q, _) <- take 1 (drop k t) ]
    b17 = pack (makeIdeas many 3)
    pickB k l st = choose b17 6 k l st 6 10
    tp = pickB 0 0 Nothing
    (s0, s1) = (chosen b17 tp, chosen b17 (pickB 1 0.3 Nothing))
    m s w = meanOf [ spread (nextIdeas s w k) | k <- [1 .. 6] ]
    p17 = pickB 1 0.3 (Just 17)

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
-- ---- えらぶ札（クリックでも選べる。番号つき）
chipBoxes :: [String] -> Float -> Float -> [Box]
chipBoxes items x y = [ (l, y, w, 28) | (l, w) <- zip (scanl (\a w -> a + w + 8) x ws) ws ]
  where ws = [ textW (show i ++ " " ++ s) 14 + 24 | (i, s) <- zip [1 :: Int ..] items ]

drawChips :: [String] -> Int -> Float -> Float -> Picture     -- sel = 選んでいる番号（0 から）
drawChips items sel x y = Pictures [ Pictures [ roundA 255 (if i == sel then ink else kami) 14 l t w h, say (show (i + 1) ++ " " ++ s) (l + 12) (t + 19) (if i == sel then kami else ink) 14 L ] | (i, (s, (l, t, w, h))) <- ixs (zip items (chipBoxes items x y)) ]

chipHit :: [String] -> Float -> Float -> (Float, Float) -> Maybe Int     -- クリックした札
chipHit items x y p = listToMaybe [ i | (i, b) <- ixs (chipBoxes items x y), inBox p b ]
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
  [ roundA 255 (249, 245, 234) 6 (gx g) (gy g) (gw g) (gh g), frameR 1 linec 6 (gx g) (gy g) (gw g) (gh g) ]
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
