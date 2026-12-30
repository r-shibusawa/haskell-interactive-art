-- ============================================
-- 10 列に並ぶ ─ 屋台の前に、曲がった列がある。最後尾はどこ？ 店からいちばん遠い人とはかぎらない。
-- 1 では、1 人ずつ「この人の前にいるのはだれ？」を、向きと距離から決めて、店から順にたどる。だれの前にもいない人が、最後尾。
-- 2 は「店からいちばん遠い人のうしろ」、3 は「いちばん近いすき間」。どこで失敗するかを見くらべよう。人と人の間は、壁だと思って通らない。
-- 前の人の決め方のしきい値は、この教材で決めた模型。
-- 1 つながりをたどる　2 いちばん遠い人　3 いちばん近いすき間　← → 人数　↑↓ 曲がり　N 別の列　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Monad (foldM, unless, when)
import Control.Monad.ST (runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl', sortBy)
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Ord (comparing)
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

nX, nY :: Int                                 -- 14 m × 8 m の広場
nX = 56
nY = 32

cellS, shopX, shopY, pitch :: Double
cellS = 0.25
shopX = 12.6                                  -- 店の窓口
shopY = 1.4
pitch = 0.85                                  -- 前の人との間（m）

ways :: [String]
ways = ["follow the links", "farthest person", "nearest gap"]

-- 人：場所、向き、列の何番目か（−1 は並んでいない人）、服
data Man = Man { mx, my, mth :: !Double, no, wear :: !Int }

data Line' = Line' { folk :: [Man], size :: !Int, tailEnd :: !P2 }

-- ---- 列：窓口から左へのび、U の字に折り返す。まわりに、並んでいない人が 4 人
spine :: Int -> [P2]                          -- bend = 折り返しの回数（0〜2）
spine bend = (x0, shopY) : go (0 :: Int) x0 shopY (-1)
  where
    r = 1.15
    x0 = shopX - 0.9
    go k x y d
      | k >= 4 = []
      | k < bend = (x', y) : [ (x' + d * r * sin t, y + r * (1 - cos t)) | i <- [1 .. 8 :: Int], let t = i2d i / 8 * pi ] ++ go (k + 1) x' (y + 2 * r) (-d)
      | otherwise = (x', y) : go (k + 1) x' y d
      where x' = x + d * 3.6

makeLine :: Int -> Int -> Int -> Line'
makeLine seed n bend = withSeed (seed * 71 + n) (do
  { (ps, s) <- foldM one ([], 0) [0 .. n - 1]
  ; let { a = reverse ps; (ex, ey, _) = alongPts sp s }
  ; side <- others (ex, ey) a [] (0 :: Int)
  ; tagged <- mapM (\p -> fmap (\u -> (u, p)) rnd) (a ++ reverse side)
  ; pure (Line' (map snd (sortBy (comparing fst) tagged)) n (ex, ey)) })
  where
    sp = spine bend
    one (acc, s) i = do { let { (x, y, t) = alongPts sp s }; a <- randn; b <- randn; c <- randn; w <- rndInt 8; u <- rnd; pure (Man (x + 0.05 * a) (y + 0.05 * b) (t + pi + 0.12 * c) i w : acc, s + pitch + 0.12 * (u - 0.5)) }
    others e a side k
      | length side >= 4 || k >= 400 = pure side
      | otherwise = do
          { u <- rnd; v <- rnd; t <- rnd; w <- rndInt 8
          ; let { x = 0.8 + u * 12.4; y = 0.7 + v * 6.8; ok = and [ hyp (mx p - x) (my p - y) > 1.9 | p <- a ++ side ] && hyp (x - shopX) (y - shopY) > 2 && hyp (x - 1) (y - 7) > 1.5 && hyp (x - fst e) (y - snd e) > 1.2 }
          ; others e a (if ok then Man x y (t * 6.2832) (-1) w : side else side) (k + 1) }

bestBy :: Double -> [(Double, Int)] -> Maybe Int       -- top より小さいもののうち、いちばん小さい番号（同点なら先のもの）
bestBy top = fmap snd . foldl' (\b (c, i) -> case b of { Just (m, _) | c >= m -> b; Nothing | c >= top -> b; _ -> Just (c, i) }) Nothing

aheadOf :: [Man] -> Int -> Man -> Maybe Int   -- この人の前にいる人：向いている先の左右 50°、1.3 m 以内で、まっすぐ前に近い人
aheadOf a i p = bestBy (1 / 0) [ (d + 0.6 * e, j) | (j, q) <- ixs a, j /= i, let { d = hyp (mx q - mx p) (my q - my p); e = abs (angDiff (atan2 (my q - my p) (mx q - mx p)) (mth p)) }, d <= 1.3, e <= 0.87 ]

follow :: [Man] -> [Int]                      -- 店にいちばん近い人から、「その人を前に持つ人」を順にたどる
follow a = maybe [] (\h -> go h [h]) (bestBy 1.8 [ (hyp (mx p - shopX) (my p - shopY), i) | (i, p) <- ixs a ])
  where
    front = [ (i, p, aheadOf a i p) | (i, p) <- ixs a ]
    go now seen = now : case [ p | (i, p, _) <- front, i == now ] of
      (m : _) -> maybe [] (\n -> go n (n : seen)) (bestBy (1 / 0) [ (hyp (mx p - mx m) (my p - my m), i) | (i, p, f) <- front, f == Just now, i `notElem` seen ])
      _ -> []

manAt :: [Man] -> Int -> Maybe Man
manAt a i = if i < 0 then Nothing else listToMaybe (drop i a)

farthest :: [Man] -> [Int] -> Int             -- 店からいちばん遠い人（いなければ −1）
farthest a list = fromMaybe (-1) (bestBy (1 / 0) [ (negate (hyp (mx p - shopX) (my p - shopY)), i) | i <- list, Just p <- [manAt a i] ])

data Spot = Spot { spX, spY, spTh :: !Double, after' :: !Int }           -- 立つ場所、向き、うしろに付く人

spotOf :: [Man] -> [Int] -> Int -> P2 -> Spot
spotOf a list way (fx, fy)
  | null list = Spot fx fy 0 (-1)
  | way == 2, (_ : _) <- gaps, Just k <- bestBy (1 / 0) [ (hyp (x - fx) (y - fy), i) | (i, (x, y, _, _)) <- ixs gaps ], Just (x, y, p, i) <- listToMaybe (drop k gaps) = Spot x y (atan2 (my p - y) (mx p - x)) i
  | otherwise = case manAt a t of
      Nothing -> Spot fx fy 0 (-1)
      Just p ->                               -- 前の人からの向きと、その人の背中の向きの、まん中
        let { (gx', gy') = case [ g | (u, v) <- zip list (drop 1 list), v == t, Just g <- [manAt a u] ] of { (g : _) -> (mx g, my g); _ -> (shopX, shopY) }
            ; l = max 1e-9 (hyp (mx p - gx') (my p - gy')); bx = (mx p - gx') / l + cos (mth p + pi); by = (my p - gy') / l + sin (mth p + pi); m = let h = hyp bx by in if h > 0 then h else 1 }
        in Spot (mx p + bx / m * pitch) (my p + by / m * pitch) (atan2 (-by) (-bx)) t
  where
    gaps = [ ((mx p + mx q) / 2, (my p + my q) / 2, p, u) | (u, v) <- zip list (drop 1 list), Just p <- [manAt a u], Just q <- [manAt a v] ]
    t = if way == 1 then farthest a list else fromMaybe (-1) (listToMaybe (reverse list))

segGap :: Double -> Double -> Man -> Man -> Double     -- 点から、2 人をむすぶ線分までの距離
segGap x y p q = hyp (x - mx p - u * dx) (y - my p - u * dy)
  where { dx = mx q - mx p; dy = my q - my p; u = clampv (((x - mx p) * dx + (y - my p) * dy) / (dx * dx + dy * dy)) 0 1 }

road :: [Man] -> [Int] -> P2 -> P2 -> Bool -> Maybe [P2]      -- 人と、列の人どうしの間（すき間）を壁にした A*
road a list from to wallOn = fmap (\r -> map centre (take (length (wP r) - 1) (wP r)) ++ [to]) (gridPath nX nY cellS extra shut s g True)
  where
    centre c = let (j, i) = c `divMod` nX in ((i2d i + 0.5) * cellS, (i2d j + 0.5) * cellS)
    idx (x, y) = clampI (floorI (y / cellS)) 0 (nY - 1) * nX + clampI (floorI (x / cellS)) 0 (nX - 1)
    (s, g) = (idx from, idx to)
    links = [ (p, q) | wallOn, (u, v) <- zip list (drop 1 list), Just p <- [manAt a u], Just q <- [manAt a v] ]
    extra = U.generate (nX * nY) (\c -> let (x, y) = centre c in sumOf [ 1.5 * exp (-d * d / 0.5) | p <- a, let d = hyp (mx p - x) (my p - y) ])
    shut = U.generate (nX * nY) (\c -> let (x, y) = centre c in or [ hyp (mx p - x) (my p - y) < 0.5 | p <- a ] || or [ segGap x y p q < 0.42 | (p, q) <- links ] || (x > 11.9 && y < 2.2)) U.// [(s, False), (g, False)]

tally :: Int -> Int -> (Double, Double)       -- 200 通りの列で、最後尾を当てた割合（1 の方法、2 の方法）
tally n bend = (share [ maybe (-1) id (listToMaybe (reverse r)) | (_, r) <- ls ], share [ farthest a r | (a, r) <- ls ])
  where
    ls = [ (a, follow a) | s <- [1 .. 200], let a = folk (makeLine (s + 500) n bend) ]
    share is = i2d (length [ () | (i, (a, _)) <- zip is ls, fmap no (manAt a i) == Just (n - 1) ]) / 200

data World = World { way, many, bend, seedN :: !Int, line' :: !Line', found :: [Int], bx, by, bth :: !Double, goal :: !Spot, pts :: [P2], pos, len, rest :: !Double, rates :: (Double, Double), auto :: !Bool }

start10 :: World
start10 = count (fresh (World 0 10 2 1 (Line' [] 0 (0, 0)) [] 0 0 0 (Spot 0 0 0 0) [] 0 0 0 (0, 0) True))

fresh, count :: World -> World
fresh w = w { line' = l, found = r, bx = 1, by = 7, bth = 0, goal = g, pts = p, pos = 0, len = lenPts p, rest = 0 }
  where
    l = makeLine (seedN w) (many w) (bend w)
    r = follow (folk l)
    g = spotOf (folk l) r (way w) (1, 7)
    ask = road (folk l) r (1, 7) (spX g, spY g)
    p = fromMaybe (fromMaybe [(1, 7)] (ask False)) (ask True)
count w = w { rates = tally (many w) (bend w) }        -- 人数か曲がりが変わったときだけ計算し直す

data Verdict = CutIn | Tail | Middle deriving Eq

verdict :: World -> Verdict
verdict w | way w == 2 = CutIn
          | fmap no (manAt (folk (line' w)) (after' (goal w))) == Just (size (line' w) - 1) = Tail
          | otherwise = Middle

main :: IO ()
main = runSketch (sketch "119-10 Joining the queue" start10)
  { skBack = col conc
  , skStart = \_ -> printSelfTest selfTest >> pure start10
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "queue" env (scene env w) >> pure w
      k -> pure (onEvent env ev k w) }

step :: Double -> World -> World
step dt w
  | not done = w1
  | rest w1 + dt <= 2.8 = w1 { rest = rest w1 + dt }
  | not (auto w1) = fresh w1
  | way w1 < 2 = fresh w1 { way = way w1 + 1 }
  | otherwise = let s1 = seedN w1 + 1 in count (fresh w1 { way = 0, seedN = s1, many = 7 + (s1 * 3) `mod` 7, bend = 1 + s1 `mod` 2 })
  where
    s = min (len w) (pos w + 1.5 * dt)
    (x, y, _) = alongPts (pts w) s
    (qx, qy, _) = alongPts (pts w) (min (len w) (s + 0.4))
    done = s >= len w
    want = if done then spTh (goal w) else atan2 (qy - y) (qx - x)
    w1 = w { pos = s, bx = x, by = y, bth = bth w + clampv (angDiff want (bth w)) (-4 * dt) (4 * dt) }

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w
  | Just p <- clickOf env ev = maybe w (\c -> fresh m { way = c }) (chipHit ways 30 80 p)
  | digitOf k >= 1 && digitOf k <= 3 = fresh m { way = digitOf k - 1 }
  | otherwise = case k of
      Ch 'a' -> w { auto = not (auto w) }
      Ch 'r' -> start10
      ArrR -> count (fresh m { many = min 14 (many w + 1) })
      ArrL -> count (fresh m { many = max 3 (many w - 1) })
      ArrU -> count (fresh m { bend = min 2 (bend w + 1) })
      ArrD -> count (fresh m { bend = max 0 (bend w - 1) })
      Ch 'n' -> fresh m { seedN = seedN w + 1 }
      _ -> w
  where m = w { auto = False }

scene :: Env -> World -> Picture
scene env w = view env
  [ asaBg env
  , hudTitle env "Joining the queue" "1-3 way of searching   LEFT RIGHT number of people   UP DOWN bends   N another queue   A auto   R restart   S save"
  , drawChips ways (way w) 30 80
  , square (30, 120, w1, h) w, side (30 + w1 + 16, 120, envW env - 76 - w1, h) w
  , note env "All people are synthetic. How it decides who is in front is a model"
  , autoBadge env (auto w), drawSelfTest env ]
  where { h = envH env - 166; w1 = min ((envW env - 60) * 0.72) (h * 14 / 8) }

square :: Box -> World -> Picture
square b w = Pictures (
  [ clipB b 10 (
      [ floorTiles b v, roundA 40 (52, 76, 108) 8 (x0 + 8) (y0 + 7) sw sh, roundA 255 panelc 8 x0 y0 sw sh ]
      ++ [ boxA 255 (if odd i then orng else panelc) (x0 + i2f i * sw / 7) (mY v 1.35) (sw / 7) (mL v 0.6) | i <- [0 .. 6 :: Int] ]
      ++ [ treeTop v 0.7 0.9 0.8, treeTop v 13.3 7.3 0.8 ]
      ++ [ linePA 150 (mL v 0.34) leaf [ (mX v (mx p), mY v (my p)) | p <- ps ] | way w /= 2 ]
      ++ [ linePA 130 4 orng [ (mX v p, mY v q) | (p, q) <- pts w ] ]
      ++ [ personTop v (mx p) (my p) (mth p) (fukuOf (wear p)) Nothing | p <- a ])
  , say "BREAD" (mX v 12.95) (mY v 0.92) ornd 18 C ]
  ++ concat [ [ dotA 235 panelc (mX v (mx p)) (mY v (my p)) 21, say (show n) (mX v (mx p)) (mY v (my p) + 5) (if n == length ps then okc else ink) 14 C ] | (n, p) <- zip [1 ..] ps ]
  ++ [ robotTop v (bx w) (by w) (bth w) ]
  ++ [ sayTag b (case verdict w of { Tail -> "at the end of the queue"; CutIn -> "it cut in"; Middle -> "this is the middle of the queue" }) (mX v (bx w)) (mY v (by w) - mL v 0.38) (if verdict w == Tail then okc else badc) | pos w >= len w ])
  where
    v = fitView b 14 8
    a = folk (line' w)
    ps = mapMaybe (manAt a) (found w)
    (x0, y0, sw, sh) = (mX v 12, mY v 0.2, mL v 1.9, mL v 1.75)

side :: Box -> World -> Picture
side (x, y, w, h) s = Pictures (
  [ sheet x y w h "Tried on 200 queues", say "how often it found the end" (x + 16) (y + 48) dimc 14 L ]
  ++ concat [ [ say nm (x + 16) yy (if i == way s then ornd else ink) 14 L, say (show (jsRound (t * 100)) ++ " %") (x + w - 16) yy ink 15 R, hbar (x + 16) (yy + 8) (w - 32) 11 t (if i == 0 then leaf else ume) ] | (i, (nm, t)) <- ixs (zip ways [fst (rates s), snd (rates s)]), let yy = y + 76 + i2f i * 46 ]
  ++ [ say "3 always cuts in" (x + 16) (y + 168) (if way s == 2 then ornd else dimc) 14 L, say "This queue" (x + 16) y1 ink 15 L ]
  ++ concat [ [ say t (x + 16) (y1 + 26 + 24 * i2f i) dimc 14 L, say v (x + w - 16) (y1 + 26 + 24 * i2f i) c 14 R ]
            | (i, (t, v, c)) <- ixs [("people in the queue", show n, ink), ("people it could follow", show (length (found s)), if length (found s) == n then okc else badc), ("bends", show (bend s), ink)] ]
  ++ [ sayBox "Numbers count from the shop. The green band links the people in the queue. The robot never crosses it." (x + 16) (y1 + 106) (w - 32) dimc ]
  ++ [ sayBox "When a queue turns back, the farthest person is often at a bend in the middle." (x + 16) (y1 + 206) (w - 32) dimc | h > 480 ])
  where { y1 = y + 204; n = size (line' s) }

-- ---------- やってみよう ----------
-- 1. 2 が失敗するのは、どんな列？ ↓ で折り返しをなくすと？
-- 2. 列のそばに立っているだけの人を、並んでいる人とまちがえないのはなぜ？
-- 3. 人数を 14 人に。列どうしが近づくと、たどり方はまちがえる？
-- 4. 最後尾がわからないとき、ロボットは何と言って聞けばよい？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("植えた順番が、120 の列の 95 % より多くで、ぴったりもどる", length (filter good cases) > 114)
  , ("並んでいない人を、列に入れない", and [ no p >= 0 | (_, l, r) <- cases, j <- r, Just p <- [manAt (folk l) j] ])
  , ("まっすぐな列では「いちばん遠い人」でも当たり、折り返すと外れることが多い", far 0 > 0.95 && far 1 < 0.7)
  , ("最後尾への道は、いつも見つかり、列のすき間を通らない", length roads > 15 && and roads)
  , ("立つ場所は、最後の人から 1 人ぶん（0.85 m）うしろ", and [ near (hyp (spX t - mx e) (spY t - my e)) pitch 1e-9 && hyp (spX t - fst (tailEnd l)) (spY t - snd (tailEnd l)) < 0.7 | c@(_, l, r) <- cases, good c, let t = spotOf (folk l) r 0 (1, 7), Just e <- [manAt (folk l) (after' t)] ])
  , ("「近いすき間」は、2 人の間に立ってしまう", and [ length [ () | i <- r, Just p <- [manAt (folk l) i], hyp (mx p - spX t) (my p - spY t) < 0.6 ] == 2 | (_, l, r) <- take 1 (drop 45 cases), let t = spotOf (folk l) r 2 (1, 7) ])
  , ("同じ種なら同じ列", hash6 (map mx (folk (makeLine 9 8 2))) == hash6 (map mx (folk (makeLine 9 8 2)))) ]
  where
    cases = [ (b, l, follow (folk l)) | b <- [0 .. 2 :: Int], s <- [1 .. 40], let l = makeLine s (6 + s `mod` 8) b ]
    good (_, l, r) = map (fmap no . manAt (folk l)) r == map Just [0 .. size l - 1]
    far b = let k = [ c | c@(q, _, _) <- cases, q == b, good c ] in i2d (length [ () | (_, l, r) <- k, fmap no (manAt (folk l) (farthest (folk l) r)) == Just (size l - 1) ]) / i2d (max 1 (length k))
    roads = [ maybe False (clear l r t) (road (folk l) r (1, 7) (spX t, spY t) True) | (i, c@(_, l, r)) <- ixs cases, i `mod` 6 == 0, good c, let t = spotOf (folk l) r 0 (1, 7) ]
    clear l r t p = and [ segGap x y a b >= 0.4 || hyp (x - spX t) (y - spY t) <= 0.5 | (x, y) <- take (length p - 2) p, (u, v) <- zip r (drop 1 r), Just a <- [manAt (folk l) u], Just b <- [manAt (folk l) v] ]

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
-- ---- 格子の上の、費用がいちばん小さい道（A*。useH = False ならダイクストラ法と同じ）
data Way = Way { wP :: [Int], wCost, wLen, wSum :: !Double, wSeen :: !Int }        -- ますの番号の列、費用、長さ、上のせ費用の合計、しらべた数

gridPath :: Int -> Int -> Double -> U.Vector Double -> U.Vector Bool -> Int -> Int -> Bool -> Maybe Way
gridPath nx ny cell extra shut si gi useH   -- cell = ます目の幅（m）、extra = そのますの 1 m あたりの上のせ費用、shut = 通れない
  | gCost == 1 / 0 = Nothing
  | otherwise = Just (Way path gCost (sumOf (map fst legs)) (sumOf (map snd legs)) seen)
  where
    n = nx * ny
    (gy', gx') = gi `divMod` nx
    est i = if not useH then 0 else let { (y, x) = i `divMod` nx; a = i2d (abs (x - gx')); b = i2d (abs (y - gy')) } in cell * (max a b + (sqrt 2 - 1) * min a b)   -- 8 方向の格子での、まっすぐな長さ（多く見積もらない）
    (gCost, from, seen) = runST (do
      gs <- M.replicate n (1 / 0)
      fr <- M.replicate n (-1 :: Int)
      done <- M.replicate n False
      hf <- M.replicate (8 * n + 8) (0 :: Double)     -- 費用の小さい順に取り出す山（ヒープ）：費用と番号
      hi <- M.replicate (8 * n + 8) (0 :: Int)
      let swap a b = M.unsafeSwap hf a b >> M.unsafeSwap hi a b
          push m f i = M.unsafeWrite hf m f >> M.unsafeWrite hi m i >> up m
          up i = when (i > 0) (do { let { p = (i - 1) `div` 2 }; a <- M.unsafeRead hf p; b <- M.unsafeRead hf i; unless (a <= b) (swap p i >> up p) })
          down m i = do
            let { a = 2 * i + 1; b = a + 1; less p q = if p < m then (<) <$> M.unsafeRead hf p <*> M.unsafeRead hf q else pure False }
            l <- less a i
            let k1 = if l then a else i
            r <- less b k1
            let k2 = if r then b else k1
            unless (k2 == i) (swap i k2 >> down m k2)
          go !m !cnt
            | m == 0 = pure cnt
            | otherwise = do
                i <- M.unsafeRead hi 0
                swap 0 (m - 1)
                down (m - 1) 0
                d <- M.unsafeRead done i
                if d then go (m - 1) cnt else do
                  M.unsafeWrite done i True
                  if i == gi then pure (cnt + 1) else do
                    g0 <- M.unsafeRead gs i
                    m' <- foldM (relax i g0) (m - 1) around
                    go m' (cnt + 1)
          relax i g0 m (dx, dy)
            | bx < 0 || by < 0 || bx >= nx || by >= ny || U.unsafeIndex shut j || (diag && (U.unsafeIndex shut (y * nx + bx) || U.unsafeIndex shut (by * nx + x))) = pure m
            | otherwise = do
                d <- M.unsafeRead done j
                old <- M.unsafeRead gs j
                let c = g0 + cell * (if diag then sqrt 2 else 1) * (1 + (U.unsafeIndex extra i + U.unsafeIndex extra j) / 2)
                if d || c >= old then pure m else M.unsafeWrite gs j c >> M.unsafeWrite fr j i >> push m (c + est j) j >> pure (m + 1)
            where { (y, x) = i `divMod` nx; bx = x + dx; by = y + dy; j = by * nx + bx; diag = dx /= 0 && dy /= 0 }
      M.write gs si 0
      push 0 (est si) si
      cnt <- go 1 (0 :: Int)
      g <- M.read gs gi
      f <- U.freeze fr
      pure (g, f, cnt))
    around = [ (dx, dy) | dy <- [-1, 0, 1], dx <- [-1, 0, 1], dx /= 0 || dy /= 0 ]
    path = reverse (takeWhile (>= 0) (iterate (\i -> if i < 0 then -1 else from U.! i) gi))
    legs = [ (l, l * (extra U.! a + extra U.! b) / 2) | (a, b) <- zip path (drop 1 path), let l = cell * (if a `mod` nx /= b `mod` nx && a `div` nx /= b `div` nx then sqrt 2 else 1) ]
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
