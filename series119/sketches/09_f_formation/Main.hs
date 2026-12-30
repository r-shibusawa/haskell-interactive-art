-- ============================================
-- 09 輪に入る ─ 立ち話の人たちは、まん中の空いた場所をかこんで立つ。この立ち方を F 陣形、まん中を o 空間、人の立つ輪を p 空間とよぶ（ケンドン 1990）。
-- ロボットは、1 人ずつの向きから「その人が見ている先」に印をつけ、印の集まりから輪のまん中を見つける。いちばん広く空いた所へ回り、まん中を向いて立つ。
-- 1 人だけの人や、通りすぎる人は、輪ではない。まん中を通りぬけたり、せまい所に割りこんだりしない。向きのゆらぎと、場所のあけ方は、この教材で決めた模型。
-- 1 空いた所から入る　2 いちばん近い所へ行く　← → 行く輪　↑↓ 向きのゆらぎ　N 別の広場　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', nub, sort)
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

reach :: Double                               -- ★ 見ている先までの長さ（m）。輪の半径の、おおよその見こみ
reach = 0.85

-- 人：場所、向き、どの輪か（−1 は輪でない人）、服
data Man = Man { mx, my, mth :: !Double, grp, wear :: !Int }

data Truth = Truth { tc :: !P2, tn :: !Int }  -- 植えた輪：まん中と人数

data Ring = Ring { mem :: [Int], rc :: !P2, rr, gapA, mid :: !Double }           -- 見つけた輪：人の番号、まん中、半径、いちばん広い空きと、その向き

-- ---- 広場：3 つの輪と、輪でない 3 人。輪の人の間には、わざと広い所を 1 つ作る
makeHall :: Int -> Double -> ([Man], [Truth])
makeHall seed shake = withSeed (seed * 53) (do
  rs <- mapM ring (ixs [(3.6, 2.3, 4), (8.4, 5.4, 3), (11.3, 1.9, 2)])
  ls <- mapM lone [(6.1, 1.2), (5.6, 6.7), (12.6, 6)]
  pure (concatMap fst rs ++ ls, map snd rs))
  where
    ring (g, (x0, y0, n)) = do
      { a <- rnd; b <- rnd; u <- rnd; o <- rnd; t0 <- rnd; c <- rndInt 8
      ; let { cx = x0 + 0.5 * (a - 0.5); cy = y0 + 0.5 * (b - 0.5); r = 0.75 + 0.2 * u; open = 2.0 + 0.5 * o; turn = t0 * 6.2832
            ; one i = do { z <- randn; let { t = if n == 2 then turn + pi / 2 + i2d i * pi else turn + open / 2 + (2 * pi - open) * i2d i / i2d (n - 1) }
                         ; pure (Man (cx + r * cos t) (cy + r * sin t) (t + pi + shake * z) g ((c + i * 3) `mod` 8)) } }
      ; ps <- mapM one [0 .. n - 1]
      ; pure (ps, Truth (cx, cy) n) }
    lone (x, y) = do { a <- rnd; b <- rnd; t <- rnd; c <- rndInt 8; pure (Man (x + 0.4 * a) (y + 0.4 * b) (t * 6.2832) (-1) c) }

-- ---- 輪を見つける：見ている先の印が 0.7 m 以内に集まる人どうしを 1 つの輪に。まん中は最小 2 乗
gazeTip :: Man -> P2
gazeTip p = (mx p + reach * cos (mth p), my p + reach * sin (mth p))

centreOf :: [Man] -> P2                       -- 「目の前の線から近く」（重み 1）、「見ている先の印からも近い」（重み 0.15）点。2 元の連立方程式
centreOf ps = case solveLin [[f a11, f a12], [f a12, f a22]] [f b1, f b2] of { [x, y] -> (x, y); _ -> (0, 0) }
  where
    f g = sumOf [ g p (cos (mth p)) (sin (mth p)) (gazeTip p) | p <- ps ]
    a11 _ c _ _ = 1 - c * c + 0.15
    a12 _ c s _ = -c * s
    a22 _ _ s _ = 1 - s * s + 0.15
    b1 p c s (tx, _) = (1 - c * c) * mx p - c * s * my p + 0.15 * tx
    b2 p c s (_, ty) = -c * s * mx p + (1 - s * s) * my p + 0.15 * ty

findRings :: [Man] -> [Ring]
findRings a = [ Ring m c (meanOf [ hyp (mx p - fst c) (my p - snd c) | p <- ps ]) g t | r <- sort (nub roots), let m = [ i | (i, q) <- ixs roots, q == r ], length m > 1, let { ps = [ p | (i, p) <- ixs a, i `elem` m ]; c = centreOf ps; (g, t) = widest ps c } ]
  where
    tips = map gazeTip a
    pairs = [ (i, j) | (i, (x, y)) <- ixs tips, (j, (u, v)) <- take i (ixs tips), hyp (x - u) (y - v) < 0.7 ]
    roots = foldl' (\ids (i, j) -> let { p = at' ids i 0; q = at' ids j 0 } in map (\k -> if k == p then q else k) ids) [0 .. length a - 1] pairs

widest :: [Man] -> P2 -> (Double, Double)     -- まわりを一回りして、いちばん広く空いた所の（広さ、まん中の向き）
widest ps (cx, cy) = foldl' (\(b, m) (u, v) -> let g = v - u in if g > b + 1e-9 then (g, u + g / 2) else (b, m)) (-1, 0) (zip t (drop 1 t ++ map (+ 2 * pi) (take 1 t)))
  where t = sort [ atan2 (my p - cy) (mx p - cx) | p <- ps ]

wayIn :: Ring -> P2 -> Int -> [P2]            -- 道：まず輪の外（半径 + 1.1 m）へ、外を回って、空いた所からまっすぐ中へ
wayIn q (fx, fy) way = (fx, fy) : [ p (rr q + 1.1) (a0 + d * i2d i / 24) | i <- [0 .. 24 :: Int] ] ++ [p (rr q) to]
  where
    (cx, cy) = rc q
    a0 = atan2 (fy - cy) (fx - cx)
    to = if way == 0 then mid q else a0
    d = angDiff to a0
    p r t = (cx + r * cos t, cy + r * sin t)

nearest :: [Man] -> P2 -> Double              -- いちばん近い人までの距離
nearest a (x, y) = foldl' min 99 [ hyp (mx q - x) (my q - y) | q <- a ]

data World = World { way, aim :: !Int, shake :: !Double, seedN :: !Int, men :: [Man], truths :: [Truth], rings :: [Ring], bx, by, bth :: !Double, pts :: [P2], pos, len, rest :: !Double, auto :: !Bool }

start09 :: World
start09 = fresh (World 0 0 0.12 1 [] [] [] 0 0 0 [] 0 0 0 True)

fresh, send :: World -> World
fresh w = send w { men = a, truths = t, rings = r, aim = aim w `mod` max 1 (length r), bx = 0.8, by = 4, bth = 0 } where { (a, t) = makeHall (seedN w) (shake w); r = findRings a }
send w = w { pts = p, pos = 0, len = lenPts p, rest = 0 } where p = maybe [(bx w, by w)] (\q -> wayIn q (bx w, by w) (way w)) (target w)

target :: World -> Maybe Ring
target w = listToMaybe (drop (aim w) (rings w))

main :: IO ()
main = runSketch (sketch "119-09 Joining the ring" start09)
  { skBack = col conc
  , skStart = \_ -> printSelfTest selfTest >> pure start09
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "f-formation" env (scene env w) >> pure w
      k -> pure (onEvent env ev k w) }

step :: Double -> World -> World
step dt w
  | not done = w1
  | rest w1 + dt <= 3.4 = w1 { rest = rest w1 + dt }
  | not (auto w1) = send w1
  | aim w1 + 1 < length (rings w1) = send w1 { aim = aim w1 + 1 }
  | way w1 == 0 = send w1 { aim = 0, way = 1 }
  | otherwise = fresh w1 { aim = 0, way = 0, seedN = seedN w1 + 1 }
  where
    s = min (len w) (pos w + dt * (if len w - pos w < 1.1 then 0.45 else 1.15))
    (x, y, th) = alongPts (pts w) s
    done = s >= len w
    want = case target w of { Just q | done -> atan2 (snd (rc q) - y) (fst (rc q) - x); _ -> th }
    w1 = w { pos = s, bx = x, by = y, bth = bth w + clampv (angDiff want (bth w)) (-3 * dt) (3 * dt) }

wayNames :: [String]
wayNames = ["enter at the open place", "go to the nearest place"]

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w
  | Just p <- clickOf env ev = maybe w (\c -> send m { way = c }) (chipHit wayNames 30 80 p)
  | digitOf k == 1 || digitOf k == 2 = send m { way = digitOf k - 1 }
  | otherwise = case k of
      Ch 'a' -> w { auto = not (auto w) }
      Ch 'r' -> start09
      ArrR -> send m { aim = (aim w + 1) `mod` n }
      ArrL -> send m { aim = (aim w + n - 1) `mod` n }
      ArrU -> fresh m { shake = clampv (shake w + 0.04) 0 0.6 }
      ArrD -> fresh m { shake = clampv (shake w - 0.04) 0 0.6 }
      Ch 'n' -> fresh m { seedN = seedN w + 1 }
      _ -> w
  where { m = w { auto = False }; n = max 1 (length (rings w)) }

scene :: Env -> World -> Picture
scene env w = view env
  [ asaBg env
  , hudTitle env "Joining the ring" "1-2 way of entering   LEFT RIGHT which ring   UP DOWN wobble of directions   N another plaza   A auto   R restart   S save"
  , drawChips wayNames (way w) 30 80
  , hallPic (30, 120, ww, h1) w, ringPic (30, y2, ww * 0.5 - 7, h2) w, score (30 + ww * 0.5 + 7, y2, ww * 0.5 - 7, h2) w
  , note env "The wobble of directions and the thresholds for finding rings are a model"
  , autoBadge env (auto w), drawSelfTest env ]
  where { ww = envW env - 60; h1 = (envH env - 166) * 0.68; y2 = 134 + h1; h2 = envH env - 44 - y2 }

hallPic :: Box -> World -> Picture
hallPic b w = Pictures
  [ clipB b 10 (
      [ floorTiles b v, treeTop v 0.7 0.8 0.7, treeTop v 13.4 7.4 0.8, treeTop v 0.9 7.3 0.6 ]
      ++ concat [ [ dotA (if on then 46 else 22) leaf cx cy (mL v (2 * (rr q + 0.32))), dotA (if on then 130 else 60) yama cx cy (mL v (2 * (rr q - 0.3))) ]
                  ++ [ linePA 255 5 leafd (arcPts cx cy (mL v (2 * (rr q + 0.32))) (mL v (2 * (rr q + 0.32))) (mid q - gapA q / 2 + 0.35) (mid q + gapA q / 2 - 0.35)) | on ]
                | (i, q) <- ixs (rings w), let { on = i == aim w; cx = mX v (fst (rc q)); cy = mY v (snd (rc q)) } ]
      ++ concat [ [ dashSeg 204 1.3 sora (mX v (mx p)) (mY v (my p)) (mX v tx) (mY v ty), dotA 255 sora (mX v tx) (mY v ty) 7 ] | p <- men w, let (tx, ty) = gazeTip p ]
      ++ [ linePA 130 4 orng [ (mX v p, mY v q) | (p, q) <- pts w ] ]
      ++ [ personTop v x y t (fukuOf (wear p)) Nothing | (p, (x, y, t)) <- zip (men w) (joined w) ]
      ++ concat [ [ seg 255 2.5 ornd (x - 7) y (x + 7) y, seg 255 2.5 ornd x (y - 7) x (y + 7) ] | q <- rings w, let { x = mX v (fst (rc q)); y = mY v (snd (rc q)) } ]
      ++ [ robotTop v (bx w) (by w) (bth w) ])
  , case target w of
      Just q | pos w >= len w -> let ok = nearest [ p | (i, p) <- ixs (men w), i `elem` mem q ] (bx w, by w) > 0.68 in sayTag b (if ok then "joined the ring" else "squeezed into a narrow place") (mX v (bx w)) (mY v (by w) - mL v 0.36) (if ok then okc else badc)
      _ -> Blank ]
  where v = fitView b 14 8

-- ロボットが広い所に立つと、輪の人がまん中を向き直し、少しだけ場所をあける（模型）
joined :: World -> [(Double, Double, Double)]
joined w = [ move i p | (i, p) <- ixs (men w) ]
  where
    u = if pos w >= len w then clampv (rest w / 1.2) 0 1 else 0
    move i p = case target w of
      Just q | u > 0, way w == 0, i `elem` mem q ->
        let { (cx, cy) = rc q; t = atan2 (my p - cy) (mx p - cx); r = hyp (mx p - cx) (my p - cy); n = t + 0.12 * signum (angDiff t (mid q)) * u }
        in (cx + r * cos n, cy + r * sin n, mth p + angDiff (n + pi) (mth p) * u)
      _ -> (mx p, my p, mth p)

ringPic :: Box -> World -> Picture
ringPic (x, y, w, h) s = Pictures (sheet x y w h "The ring unrolled (blue = people, green = widest place)" : maybe [] pic (target s))
  where
    pic q =
      let { cy = y + min 92 (h * 0.52); half = d2f (gapA q / 2 / (2 * pi)) * (w - 48); m = x + w / 2; (cx0, cy0) = rc q
          ; xOf t = x + 24 + d2f (jsRem (jsRem (t - mid q + pi) (2 * pi) + 2 * pi) (2 * pi) / (2 * pi)) * (w - 48) }
      in [ roundA 255 (214, 234, 212) 6 (m - half) (cy - 26) (2 * half) 52, seg 255 3 linec (x + 24) cy (x + w - 24) cy ]
         ++ [ dotA 255 sora (xOf (atan2 (my p - cy0) (mx p - cx0))) cy 22 | (i, p) <- ixs (men s), i `elem` mem q ]
         ++ [ dotA 255 orng (xOf (atan2 (by s - cy0) (bx s - cx0))) cy 14, say ("open " ++ show (jsRound (gapA q * 180 / pi)) ++ " deg") m (cy - 34) okc 14 C ]
         ++ [ say "from end to end = one turn (360 deg)" (x + 16) (y + h - 14) dimc 14 L | h > 130 ]

score :: Box -> World -> Picture
score (x, y, w, h) s = Pictures (
  [ sheet x y w h "Rings it found" ]
  ++ concat [ [ polyA 255 ornd [(x + 14, yy - 11), (x + 14, yy + 1), (x + 23, yy - 5)] | i == aim s ]
              ++ [ say (show (length (mem q)) ++ " people") (x + 28) yy (if i == aim s then ornd else ink) 14 L, say ("centre is off by " ++ fmtN (e * 100) 0 ++ " cm") (x + 0.22 * w) yy ink 14 L ]
            | (i, q) <- ixs (rings s), let { yy = y + 50 + i2f i * 24; e = foldl' min 99 [ hyp (fst (tc t) - fst (rc q)) (snd (tc t) - snd (rc q)) | t <- truths s ] } ]
  ++ [ say "wobble" (x + 0.62 * w) (y + 50) dimc 14 L, say ("about " ++ show (jsRound (shake s * 180 / pi)) ++ " deg") (x + w - 16) (y + 50) ink 14 R
     , sayBox "off by = between the planted centre and the one found only from directions." (x + 0.62 * w) (y + 74) (w * 0.38 - 16) dimc ])

-- ---------- やってみよう ----------
-- 1. 青い点が集まる所と、輪のまん中をくらべよう
-- 2. ↑ で向きのゆらぎを大きくすると、輪をいくつ見つけられる？
-- 3. 2 の入り方では、どこに立つ？ 何がよくない？
-- 4. ロボットが体の向きを変えると、人の立ち方も変わる。どんなときに役立つ？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("ゆらぎがなければ、まん中がぴったりもどる（半径 = 見こみのとき）", and [ same 3 4 (centreOf (ring (3, 4) reach ts)) | ts <- [[0, 1, 2.5], [0.3, 3.4], [1, 2, 3, 4, 5]] ])
  , ("ぐるりと同じ間で立つなら、見こみの半径がちがっても、まん中はぴったり", and [ same 1 2 (centreOf (ring (1, 2) 1.1 [ i2d i * 2 * pi / i2d n | i <- [0 .. n - 1] ])) | n <- [2, 3, 5 :: Int] ])
  , ("40 の広場の 9 割より多くで、3 つの輪を人までぴったり当てる", length [ () | (a, t, f) <- halls, length f == 3, all (exact a t) f ] > 36)
  , ("向きがゆらいでも、まん中のずれは平均 0.15 m より小さい", length errs > 110 && meanOf errs < 0.15)
  , ("選んだ所は、どの向きよりも、となりの人から遠い（全部調べる）", and (withSeed 8 (replicateR 60 (do
      { n <- fmap (+ 2) (rndInt 4); ts <- replicateR n (fmap (* 6.2832) rnd)
      ; let { ps = ring (0, 0) 1 ts; (_, m) = widest ps (0, 0); low t = foldl' min 9 [ abs (angDiff t (atan2 (my p) (mx p))) | p <- ps ] }
      ; pure (and [ low (i2d k / 90 * 6.2832) <= low m + 1e-9 | k <- [0 .. 89 :: Int] ]) }))))
  , ("道は、輪の中へは最後の 1 歩だけ。まん中を通りぬけない", and [ hyp (x - fst (rc r)) (y - snd (rc r)) >= rr r - 1e-9 | (_, _, f) <- take 1 halls, r <- f, (x, y) <- drop 1 (wayIn r (0.8, 4) 0) ])
  , ("空いた所から入ると、となりの人と 0.7 m より離れて立てる", and [ nearest [ p | (i, p) <- ixs a, i `elem` mem r ] (at' (wayIn r (0.8, 4) 0) 26 (0, 0)) > 0.7 | (a, _, f) <- halls, r <- f ]) ]
  where
    ring (cx, cy) r ts = [ Man (cx + r * cos t) (cy + r * sin t) (t + pi) 0 0 | t <- ts ]
    same x y (a, b) = near a x 1e-9 && near b y 1e-9
    halls = [ (a, t, findRings a) | i <- [1 .. 40], let (a, t) = makeHall i 0.08 ]
    exact a t r = case [ grp p | (i, p) <- ixs a, i `elem` mem r ] of
      gs@(g : _) -> g >= 0 && all (== g) gs && maybe False (\q -> tn q == length gs) (listToMaybe (drop g t))
      _ -> False
    errs = [ e | (_, t, f) <- halls, q <- t, let e = foldl' min 99 [ hyp (fst (rc r) - fst (tc q)) (snd (rc r) - snd (tc q)) | r <- f ], e < 1 ]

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
-- ---- えらぶ札（クリックでも選べる。番号つき）
chipBoxes :: [String] -> Float -> Float -> [Box]
chipBoxes items x y = [ (l, y, w, 28) | (l, w) <- zip (scanl (\a w -> a + w + 8) x ws) ws ]
  where ws = [ textW (show i ++ " " ++ s) 14 + 24 | (i, s) <- zip [1 :: Int ..] items ]

drawChips :: [String] -> Int -> Float -> Float -> Picture     -- sel = 選んでいる番号（0 から）
drawChips items sel x y = Pictures [ Pictures [ roundA 255 (if i == sel then ink else panelc) 14 l t w h, say (show (i + 1) ++ " " ++ s) (l + 12) (t + 19) (if i == sel then panelc else ink) 14 L ] | (i, (s, (l, t, w, h))) <- ixs (zip items (chipBoxes items x y)) ]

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
-- ---- 連立方程式
solveLin :: [[Double]] -> [Double] -> [Double]      -- 連立 1 次方程式（ガウスの消去法、行の入れかえつき）
solveLin m0 b0 = go 0 (zipWith (\r b -> r ++ [b]) m0 b0)
  where
    n = length b0
    go c m
      | c >= n = [ at' r n 0 / at' r i 1 | (i, r) <- ixs m ]
      | otherwise =
          let p = c + argMax [ abs (at' r c 0) | r <- drop c m ]
              rowP = at' m p []
              m1 = [ if i == c then rowP else if i == p then at' m c [] else r | (i, r) <- ixs m ]
              elim r = let g = at' r c 0 / at' rowP c 1 in forceD (zipWith (\u v -> u - g * v) r rowP)
          in go (c + 1) [ if i == c then r else elim r | (i, r) <- ixs m1 ]

forceD :: [Double] -> [Double]                -- リストの中身まで計算しておく
forceD xs = foldl' (\u v -> v `seq` u) () xs `seq` xs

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
