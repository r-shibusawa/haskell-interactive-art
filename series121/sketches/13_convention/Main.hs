-- ============================================
-- 13 合図を育てる ─ ロボットは、ほしい品を ▲ ● ■ の明かりで伝えたい。人は、明かりを見て品をわたす。どの形がどの品か、だれも決めていない。
-- 当たったときだけ、使った「品 → 形」と「形 → 品」のくせを 1 ずつ強める（つぼに玉を足す学習）。はじめは 3 回に 1 回のまぐれ。それだけで、2 人の約束が育つ。
-- 約束は、組ごとにちがう。いつも 1 対 1 になるとはかぎらず、2 つの品に同じ形を使って、当たりが 3 回に 2 回で止まる組もある。少しずつ忘れると、ぬけ出しやすい。
-- クリック 組を選ぶ（1〜9 でも）　← → 速さ　スペース 1 回だけ　F 少し忘れる　N 新しい 12 組　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at, rose, arc, violet)
import qualified Art as A
import Control.Monad (foldM)
import Data.Bits (shiftR, xor, (.|.))
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (foldl', nub)
import Data.Maybe (fromMaybe, isNothing, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

speeds :: [Double]                            -- 速さ = 1 秒に何回か
speeds = [1, 8, 60, 500]

nPairs, maxT :: Int
nPairs = 12
maxT = 8000                                   -- ★ 止める回数

ball0, fadeR :: Double
ball0 = 1                                     -- ★ はじめの玉の数、1 回ごとに忘れる割合（F のとき）
fadeR = 0.01

-- ---- 合図の遊び：says[品 × 3 + 形] と takes[形 × 3 + 品] は、つぼの玉の数。出る確率は、玉の数の割合
data Pair = Pair { rng :: !Rng, rounds, wins :: !Int, says, takes :: !(U.Vector Double), logs :: ![(Double, Double)] }     -- logs は新しい順の (回数, 当たる確率)

pair13 :: Int -> Pair
pair13 s = Pair (rngOf s) 0 0 (U.replicate 9 ball0) (U.replicate 9 ball0) []

rowSum :: U.Vector Double -> Int -> Double
rowSum v i = U.unsafeIndex v (3 * i) + U.unsafeIndex v (3 * i + 1) + U.unsafeIndex v (3 * i + 2)

drawBall :: U.Vector Double -> Int -> Rand Int                  -- つぼ i から、玉を 1 つ引く
drawBall v i = do { r <- rnd; let { u = r * rowSum v i; a = v U.! (3 * i); b = v U.! (3 * i + 1) }; pure (if u < a then 0 else if u - a < b then 1 else 2) }

round13 :: Bool -> Pair -> (Pair, (Int, Int, Int))              -- 1 回ぶん。品 g → 形 m → わたされた品 a
round13 fade p = (q { logs = if t `mod` 40 == 0 || t < 3 then let !c = chance q in (i2d t, c) : logs p else logs p }, (g, m, a))
  where
    ((g, m, a), r) = runRand (do { g' <- rndInt 3; m' <- drawBall (says p) g'; a' <- drawBall (takes p) m'; pure (g', m', a') }) (rng p)
    t = rounds p + 1
    hit = a == g
    put i j = U.imap (\k v -> let v1 = if fade && k `div` 3 == i then max 0.02 (v * (1 - fadeR)) else v in if hit && k == 3 * i + j then v1 + 1 else v1)
    q = p { rng = r, rounds = t, wins = wins p + (if hit then 1 else 0), says = if fade || hit then put g m (says p) else says p, takes = if fade || hit then put m a (takes p) else takes p }

chanceOf :: U.Vector Double -> U.Vector Double -> Double        -- いまのくせで、当たる確率（ちょうどの計算）
chanceOf s t = sumOf [ (s U.! (3 * g + m) / rowSum s g) * (t U.! (3 * m + g)) / rowSum t m / 3 | g <- [0 .. 2], m <- [0 .. 2] ]

chance :: Pair -> Double
chance p = chanceOf (says p) (takes p)

habit :: Pair -> [Int]                        -- 品ごとの、いちばん出やすい形
habit p = [ argMax (U.toList (U.slice (3 * g) 3 (says p))) | g <- [0 .. 2] ]

kind :: Pair -> Int                           -- 2 = 1 対 1 の約束、1 = 途中で止まり気味、0 = 育っている途中
kind p | c > 0.85 && length (nub (habit p)) == 3 = 2
       | rounds p > 1500 && c < 0.75 = 1
       | otherwise = 0
  where c = chance p

data World = World { pairs :: ![Pair], sel :: !Int, fading :: !Bool, fast, seed :: !Int, owe, clock, hold :: !Double, lastR :: !(Maybe (Int, Int, Int)), anim :: !Double, auto :: !Bool }

start13 :: World
start13 = fresh (World [] 0 False 0 1 0 0 0 Nothing 0 True)

fresh, once :: World -> World
fresh w = w { pairs = [ pair13 (i + (seed w - 1) * nPairs) | i <- [1 .. nPairs] ], owe = 0, clock = 0, hold = 0, lastR = Nothing, anim = 0 }
once w = foldr seq w { pairs = ps, lastR = Just (at' (map snd rs) (sel w) (0, 0, 0)) } ps          -- 全部の組が 1 回ずつ
  where { rs = map (round13 (fading w)) (pairs w); ps = map fst rs }

full :: World -> Bool
full w = rounds (at' (pairs w) 0 (pair13 1)) >= maxT

main :: IO ()
main = runSketch (sketch "121-13 Growing a signal" start13)
  { skBack = col washi
  , skStart = \_ -> printSelfTest selfTest >> pure start13
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "convention" env (scene env w) >> pure w
      k -> pure (onKey k (maybe w (\i -> w { sel = i, auto = False }) (clickOf env ev >>= \p -> listToMaybe [ i | (i, b) <- ixs (cells env), inBox p b ]))) }

step :: Double -> World -> World
step dt w0
  | fast w == 0 = let q = w { anim = anim w + dt } in if anim q > 1.9 || isNothing (lastR q) then (if full q then id else once) q { anim = 0 } else q
  | otherwise = (go w { owe = min (owe w + dt * at' speeds (fast w) 1) 60 }) { anim = if fast w == 1 then 1.2 else 1.5 }
  where
    w | auto w0 = let { c = clock w0 + dt; w1 = w0 { clock = c, fast = if c < 7 then 0 else if c < 11 then 1 else if c < 16 then 2 else 3 } } in
          if not (full w1) then w1 else if hold w1 + dt > 5 then fresh w1 { seed = seed w1 + 1, fading = odd (seed w1), sel = 0 } else w1 { hold = hold w1 + dt }
      | otherwise = w0
    go q | owe q < 1 = q
         | otherwise = go ((if full q then id else once) q { owe = owe q - 1 })

onKey :: Btn -> World -> World
onKey k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start13
  ArrR -> m { fast = min 3 (fast w + 1) }
  ArrL -> m { fast = max 0 (fast w - 1) }
  Spc -> once m { fast = 0, anim = 0 }
  Ch 'f' -> m { fading = not (fading w) }
  Ch 'n' -> fresh m { seed = seed w + 1 }
  _ | digitOf k >= 1 -> m { sel = digitOf k - 1 }
    | otherwise -> w
  where m = w { auto = False }

-- ---- 画面
manyBox :: Env -> Box
manyBox env = let w = envW env - 60 in (48 + w * 0.6, 84, w * 0.4 - 18, envH env - 124)

cells :: Env -> [Box]
cells env = [ (x + 14 + i2f (i `mod` 3) * cw + 3, y + 40 + i2f (i `div` 3) * ch + 3, cw - 6, ch - 6) | i <- [0 .. nPairs - 1] ]
  where { (x, y, w, h) = manyBox env; cw = (w - 28) / 3; ch = (h - 172) / 4 }

scene :: Env -> World -> Picture
scene env w = view env
  [ shojiBg env, hudTitle env "Growing a signal" "Click or 1-9 choose a pair   LEFT RIGHT speed   SPACE one round   F forget a little   N 12 new pairs   A auto   R restart   S save"
  , night (30, 84, lw, h * 0.5) w, graph (30, 100 + h * 0.5, lw, h * 0.5 - 16) w, many env w, autoBadge env (auto w), drawSelfTest env ]
  where { lw = (envW env - 60) * 0.6; h = envH env - 124 }

sign :: Int -> Float -> Float -> Float -> RGB -> Picture        -- 形：▲ ● ■
sign i x y s c = case i of
  0 -> triA 255 c x (y - s * 0.55) (x - s * 0.55) (y + s * 0.42) (x + s * 0.55) (y + s * 0.42)
  1 -> dotA 255 c x y s
  _ -> boxA 255 c (x - s * 0.46) (y - s * 0.46) (s * 0.92) (s * 0.92)

good :: Int -> Float -> Float -> Float -> Picture               -- 品：お茶、柿、本
good i x y s = Pictures (case i of
  0 -> [roundA 255 koke (s * 0.12) (x - s * 0.36) (y - s * 0.42) (s * 0.72) (s * 0.84), boxA 255 panelc (x - s * 0.36) (y - s * 0.2) (s * 0.72) (s * 0.1)]
  1 -> [ell 255 kaki x (y + s * 0.04) (s * 0.95) (s * 0.82), ell 255 koke (x - s * 0.13) (y - s * 0.34) (s * 0.3) (s * 0.14), ell 255 koke (x + s * 0.13) (y - s * 0.34) (s * 0.3) (s * 0.14)]
  _ -> [roundA 255 aoi (s * 0.06) (x - s * 0.5) (y - s * 0.38) s (s * 0.76), boxA 255 panelc (x - s * 0.42) (y - s * 0.3) (s * 0.39) (s * 0.6), boxA 255 panelc (x + s * 0.03) (y - s * 0.3) (s * 0.39) (s * 0.6)])

night :: Box -> World -> Picture              -- 夜の座敷：ロボットの明かりと、人のわたす品
night (x, y, w, h) st = Pictures (
  [ sheet x y w h "", clipBox (x + 10) (y + 10) (w - 20) (h - 20) 4 (
      [ boxA 255 (58, 62, 84) x y w h ] ++ [ boxA 255 (74, 78, 102) (x + 16 + i * w / 8) (y + 14 + j * h * 0.2) (w / 8 - 8) (h * 0.2 - 7) | i <- [0 .. 7], j <- [0 .. 2] ]
      ++ [ boxA 255 (92, 88, 84) x (base - 6) w h ] ++ [ softDot rx (base - s * 0.5) (w * 0.5) (255, 200, 120) 0.55 | t > 0.3 ])
  , robotSide rx base s 1 (if t > 0.3 then 1 else 0.3) ]
  ++ (if t > 0.3 then [ dotA 255 (255, 246, 220) lx ly (s * 0.5), sign m lx ly (s * 0.26) kakid ] else [])
  ++ [ roundA 235 panelc 25 (rx - 42) (y + 22) 84 50, ell 235 panelc rx (y + 79) 9 8, good g rx (y + 47) 30, say "wants" (rx - 50) (y + 52) (226, 226, 232) 14 R ]
  ++ concat [ roundA 255 kir 2 (gxx i - 24) (base - 8) 48 12 : [ good i (gxx i) (base - 24) 30 | not (t > 0.95 && i == a) ] | i <- [0 .. 2] ]
  ++ [ personSide (x + w * 0.8) base (s * 1.12) aoi (-1) Nothing ]
  ++ [ good a (gxx a + (lx - gxx a) * u) (base - 24 - 34 * sin (pi * u) - 10 * u) 30 | t > 0.95, let u = d2f (smooth01 ((t - 0.95) / 0.45)) ]
  ++ [ say (if a == g then "Right: this habit grows" else "Wrong") (x + w * 0.5) (y + h * 0.24) (if a == g then (190, 226, 180) else (246, 180, 170)) 17 C | t > 1.4 ]
  ++ [ say ("pair " ++ show (sel st + 1) ++ "   round " ++ show (rounds (chosen st))) (x + w - 24) (y + 36) panelc 14 R ])
  where
    (g, m, a) = fromMaybe (0, 0, 0) (lastR st)
    t = anim st
    base = y + h * 0.86
    rx = x + w * 0.2
    s = h * 0.5
    (lx, ly) = (rx + s * 0.62, base - s * 0.62)
    gxx i = x + w * (0.43 + 0.09 * i2f i)

chosen :: World -> Pair
chosen w = at' (pairs w) (sel w) (pair13 1)

web :: Pair -> Float -> Float -> Float -> Float -> Float -> Float -> Picture      -- 品 → 形 → 品 の線。太さ = その確率
web p x y w h s thick = Pictures (
  concat [ [ seg (60 + 190 * d2f a) (thick * d2f a + 0.4) kaki (x1 + s * 0.6) (yy g) (x2 - s * 0.6) (yy m) | a > 0.03 ] ++ [ seg (60 + 190 * d2f b) (thick * d2f b + 0.4) aoi (x2 + s * 0.6) (yy m) (x3 - s * 0.6) (yy g) | b > 0.03 ]
         | g <- [0 .. 2], m <- [0 .. 2], let { a = says p U.! (3 * g + m) / rowSum (says p) g; b = takes p U.! (3 * m + g) / rowSum (takes p) m } ]
  ++ concat [ [good i x1 (yy i) s, sign i x2 (yy i) (s * 0.85) ink, good i x3 (yy i) s] | i <- [0 .. 2] ])
  where { yy i = y + (i2f i + 0.5) * h / 3; (x1, x2, x3) = (x + s * 0.7, x + w / 2, x + w - s * 0.7) }

graph :: Box -> World -> Picture
graph (x, y, w, h) st = Pictures (
  [ sheet x y w h ("The habits of pair " ++ show (sel st + 1)), web p (x + 22) (y + 58) (w * 0.42) (h - 84) (min 30 (h * 0.1)) 11, say "robot" (x + 24) (y + 52) kakid 14 L, say "person" (x + 22 + w * 0.42) (y + 52) aoid 14 R
  , plotAxes g "rounds" "chance of being right (pale = other pairs)" [0, i2d (jsRound (gx1 g / 2)), gx1 g] [0, 0.33, 0.67, 1] ]
  ++ [ dashSeg 255 1.2 linec (gx g) (gY g v) (gx g + gw g) (gY g v) | v <- [1 / 3, 2 / 3] ]
  ++ [ drawCurve g (200, 198, 196) 1.2 (logs q) | (i, q) <- ixs (pairs st), i /= sel st ] ++ [ drawCurve g kaki 3.5 (logs p), say ("now " ++ pc (chance p)) (gx g) (gy g + gh g + 36) ink 14 L ])
  where { p = chosen st; g = G (x + w * 0.42 + 78) (y + 52) (w * 0.58 - 104) (h - 104) 0 (max 200 (i2d (rounds p))) 0 1 }

many :: Env -> World -> Picture
many env st = Pictures (
  [ sheet x y w h "The promises of 12 pairs (thick line = likely)" ]
  ++ concat [ [ roundA 255 (case k of { 2 -> (226, 234, 220); 1 -> (248, 224, 216); _ -> (241, 239, 233) }) 4 l t bw bh ] ++ [ frameR 2.5 ink 4 l t bw bh | i == sel st ]
              ++ [ say (show (i + 1)) (l + 7) (t + 17) ink 14 L, say (pc (chance p)) (l + bw - 7) (t + 17) ink 14 R, web p (l + 8) (t + 22) (bw - 16) (bh - 28) (min 15 (bh * 0.13)) 5 ]
            | (i, ((l, t, bw, bh), p, k)) <- ixs (zip3 (cells env) (pairs st) ks) ]
  ++ [ say ("one-to-one promises: " ++ show (count 2) ++ " pairs (" ++ show (length (nub [ habit p | (p, 2) <- zip (pairs st) ks ])) ++ " kinds)") (x + 18) y2 okc 14 L, say ("stuck half way: " ++ show (count 1) ++ " pairs") (x + 18) (y2 + 22) badc 14 L
     , say (show (round (at' speeds (fast st) 1) :: Int) ++ " rounds per second      F forgetting: " ++ (if fading st then "on" else "off")) (x + 18) (y2 + 46) ink 14 L
     , sayBox "Every kind of promise works equally well. What matters is that the two agree." (x + 18) (y2 + 68) (w - 36) dimc ])
  where { (x, y, w, h) = manyBox env; ks = map kind (pairs st); count k = length (filter (== k) ks); y2 = y + h - 110 }

-- ---------- やってみよう ----------
-- 1. 12 組のうち、同じ約束になった組はいくつ？ 組を入れかえて話したら、通じる？
-- 2. 「途中で止まり気味」の組の線を見よう。どの 2 つの品に、同じ形を使っている？
-- 3. F で少し忘れるようにして N。止まる組はへる？ まったく忘れないのは、よいこと？
-- 4. 友だちと、声を出さずに「お茶・柿・本」の合図を作ってみよう。何回で決まる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("はじめは、3 回に 1 回のまぐれ", near (chance (pair13 5)) (1 / 3) 1e-12)
  , ("つぼの玉は、当たった回数だけ増える（忘れないとき）", and [ near (U.sum (says p)) (i2d (9 + wins p)) 1e-9 && near (U.sum (takes p)) (i2d (9 + wins p)) 1e-9 | s <- [1 .. 20], let p = go 500 False s ])
  , ("40 組の 6 割より多くが、1 対 1 の約束になる", length one > 24)
  , ("途中で止まり気味の組もある（全部がうまくいくわけではない）", let n = length (filter ((== 1) . kind) ts) in n >= 2 && n < 14)
  , ("約束の中身は、組ごとにちがう（6 種類のうち 4 つ以上）", length (nub (map habit one)) >= 4)
  , ("2 つの品に同じ形なら 3 分の 2、1 対 1 なら、どの約束でも 1", near (chanceOf (U.fromList [1, 0, 0, 1, 0, 0, 0, 1, 0]) (U.fromList [1, 0, 0, 0, 0, 1, 1, 1, 1])) (2 / 3) 1e-12 && near (chanceOf (U.fromList [0, 1, 0, 0, 0, 1, 1, 0, 0]) (U.fromList [0, 0, 1, 1, 0, 0, 0, 1, 0])) 1 1e-12)
  , ("当たる確率の式が、2 万回ためした割合と合う", near (i2d hits / 20000) (chance p3) 0.015)
  , ("少し忘れるほうが、止まる組は少ない", let low = length . filter ((< 0.75) . chance) in low (map (go 5000 True) [1 .. 40]) < low ts) ]
  where
    go :: Int -> Bool -> Int -> Pair
    go n fade s = foldl' (\p _ -> fst (round13 fade p)) (pair13 s) [1 .. n]
    ts = map (go 5000 False) [1 .. 40]
    one = filter ((== 2) . kind) ts
    p3 = go 3000 False 3
    hits = withSeed 4 (foldM (\n _ -> do { g <- rndInt 3; m <- drawBall (says p3) g; a <- drawBall (takes p3) m; let { !k = if a == g then n + 1 else n }; pure k }) (0 :: Int) [1 .. 20000 :: Int])

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（障子と影：紙の白、うすずみ、柿色 = ロボット、青ねずみ = 人）
type RGB = (Float, Float, Float)

washi, panelc, ink, dimc, linec, kaki, kakid, palk, aoi, aoid, pala, koke, sumire, karashi, kage, kir, okc, badc :: RGB
washi = (233, 230, 222)                       -- 障子紙
panelc = (252, 250, 245)                      -- 白い紙
ink = (44, 46, 58)                            -- すみ（文字）
dimc = (94, 95, 106)                          -- うすずみ（小さい文字）
linec = (213, 209, 199)
kaki = (228, 130, 68)                         -- 柿色（ロボット）
kakid = (162, 74, 20)
palk = (249, 222, 200)
aoi = (88, 114, 150)                          -- 青ねずみ（人）
aoid = (48, 74, 112)
pala = (212, 221, 234)
koke = (120, 144, 100)                        -- こけ、すみれ、からし
sumire = (146, 108, 140)
karashi = (196, 158, 78)
kage = (66, 72, 94)                           -- 影
kir = (196, 164, 124)                         -- 木
okc = (40, 108, 78)                           -- よい、だめ
badc = (178, 46, 46)

five :: Int -> RGB                            -- 行き先や品を見分ける 5 色
five i = at' [kaki, aoi, koke, sumire, karashi] (i `mod` 5) kaki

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
panelBox x y w h = panelR 6 x y w h

panelR :: Float -> Float -> Float -> Float -> Float -> Picture
panelR r x y w h = Pictures [Color (col panelc) (Polygon ps), Color (col linec) (poly ps)]
  where ps = roundPts r x y w h

roundPts :: Float -> Float -> Float -> Float -> Float -> [(Float, Float)]
roundPts r0 x y w h = [ (cx + r * cos a, cy + r * sin a)
    | (cx, cy, q) <- [(x + w - r, y + h - r, 0), (x + r, y + h - r, 1), (x + r, y + r, 2), (x + w - r, y + r, 3)], k <- [0 .. m], let a = (q + i2f k / i2f m) * pi / 2 ]
  where { r = max 0 (min r0 (min w h / 2)); m = if r > 14 then 9 else 5 :: Int }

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

-- 時間のかかる絵を、名前をつけて取っておく（同じ大きさなら 1 回だけ作る。40 枚まで）
picBox :: IORef [(String, Picture)]
picBox = unsafePerformIO (newIORef [])
{-# NOINLINE picBox #-}

keepPic :: String -> Picture -> Picture
keepPic k p = unsafePerformIO (atomicModifyIORef' picBox (\m -> case lookup k m of { Just q -> (m, q); Nothing -> (take 40 ((k, p) : m), p) }))
{-# NOINLINE keepPic #-}

-- 障子ごしの光：紙、組子の影、枝の影（1 回だけ作って取っておく）
shojiBg :: Env -> Picture
shojiBg env = keepPic (show ("shoji", w, h)) (Pictures (
  [ gradPoly 26 (0, 0) (w, h) (\t -> col (mixCol (253, 250, 240) (213, 214, 215) t)) [(0, 0), (w, 0), (w, h), (0, h)] ]
  ++ [ boxA 19 kage (w * (0.045 + i2f i / 11)) 0 7 h | i <- [0 .. 10 :: Int] ]
  ++ [ boxA 19 kage 0 (24 + i2f i * h / 5.6) w 6 | i <- [0 .. 5 :: Int] ] ++ twig (w + 10) (h * 0.02) 2.75 (w * 0.12) 13))
  where
    (w, h) = (envW env, envH env)
    twig x y a l wt
      | l < 24 = []
      | otherwise = let { x2 = x + l * cos a; y2 = y + l * sin a } in seg 14 wt kage x y x2 y2 : [ Translate x2 y2 (Rotate (negate (a + 0.5) * 180 / pi) (Scale 1 (6 / 17) (Color (colA 14 kage) (disc 17)))) | l < 30 ]
                    ++ twig x2 y2 (a + 0.5) (l * 0.66) (wt * 0.66) ++ twig x2 y2 (a - 0.32) (l * 0.8) (wt * 0.66)

-- 左上の見出し（小さな障子の印）と操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures ([ boxA 255 ink 28 20 22 26 ] ++ [ boxA 255 (if i == 3 then kaki else panelc) (30.5 + i2f (i `mod` 2) * 9) (22.5 + i2f (i `div` 2) * 11) 8 10 | i <- [0 .. 3 :: Int] ]
  ++ [ say t 60 41 ink 21 L, sayFit s 30 66 dimc 14 L (envW env - 60) ])

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 206) (envH env - 14) (if on then kakid else dimc) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> Picture     -- 1 枚の白い紙と、やわらかい影（最後は見出し）
sheet x y w h ttl = Pictures [ roundA 22 kage 4 (x + 7) (y + 8) w h, roundA 26 kage 4 (x + 3) (y + 4) w h, roundA 255 panelc 4 x y w h, if null ttl then Blank else sayFit ttl (x + 16) (y + 25) ink 15 L (w - 28) ]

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

pc :: Double -> String                        -- 割合をパーセントで（四捨五入）
pc v = show (jsRound (100 * v)) ++ " %"

pct :: Double -> String                       -- パーセントの数だけ
pct v = show (jsRound (100 * v))

rowKV :: Float -> Float -> Float -> String -> String -> RGB -> Picture      -- 左に名前、右に値（左はし、右はし、文字の線）
rowKV x r y nm v c = Pictures [ sayFit nm x y dimc 14 L (r - x - textW v 15 - 10), say v r y c 15 R ]

triA :: Float -> RGB -> Float -> Float -> Float -> Float -> Float -> Float -> Picture   -- 三角
triA a c x1 y1 x2 y2 x3 y3 = Color (colA a c) (Polygon [(x1, y1), (x2, y2), (x3, y3)])

turnOf :: Double -> Double -> Double -> Maybe Int   -- 自動デモの番：per 秒ごとの切りかわりを、いまの dt 秒でまたいだら、次の番号
turnOf per clock dt = let r = floorI ((clock + dt) / per) in if r /= floorI (clock / per) then Just r else Nothing

r1, r2 :: Double -> Double                    -- 小数 1 桁、2 桁に丸める
r1 v = i2d (jsRound (v * 10)) / 10
r2 v = i2d (jsRound (v * 100)) / 100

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

replicateR :: Int -> Rand a -> Rand [a]       -- n 回くり返して結果を順に集める
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

rndRange :: Double -> Double -> Rand Double   -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd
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
  [ box (gx g) (gy g) (gw g) (gh g) ]
  ++ [ say (tick v) (gX g v) (gy g + gh g + 18) dimc 14 C | v <- xt ]
  ++ [ say (tick v) (gx g - 5) (gY g v + 5) dimc 14 R | v <- yt ]
  ++ [ say xl (gx g + gw g) (gy g + gh g + 37) ink 14 R, sayFit yl (gx g) (gy g - 9) ink 14 L (gw g + 24) ])
  where tick v = fromMaybe (fmtN v 2) (listToMaybe [ fmtN v d | d <- [0, 1, 2], abs (v * 10 ^ d - i2d (jsRound (v * 10 ^ d))) < 1e-6 ])

drawCurve :: G -> RGB -> Float -> [(Double, Double)] -> Picture
drawCurve = drawCurveA 255

drawCurveA :: Float -> G -> RGB -> Float -> [(Double, Double)] -> Picture
drawCurveA a g c sw ps = linePA a sw c [ (gX g x, gY g y) | (x, y) <- ps, isFin y ]
-- ---- 絵の道具：人（青ねずみ）とロボット（あんどんの形）。Top = 上から、Side = 横から。th = 向き（ラジアン）
personTop :: Float -> Float -> Double -> Float -> RGB -> Maybe Double -> Picture     -- k = 1 m のピクセル数、最後は足の動き
personTop x y th k c gait = Pictures [ castShade x y (0.18 * k), turnAt x y th (
  [ ell 255 ink (s * q) (s * 0.09 * k * (-1)) (0.24 * k) (0.1 * k) | Just g <- [gait], let q = d2f (sin g) * 0.14 * k, s <- [1, -1] ]
  ++ [ ell 255 c 0 0 (0.29 * k) (0.54 * k), ell 255 (56, 52, 56) (0.01 * k) 0 (0.25 * k) (0.24 * k), triA 255 panelc (0.22 * k) 0 (0.1 * k) (-0.06 * k) (0.1 * k) (0.06 * k) ]) ]

castShade :: Float -> Float -> Float -> Picture       -- 上から見た影
castShade x y r = polyA 51 kage ([ p (a0 + pi / 2 + i2f i * pi / 8) 0 | i <- [0 .. 8 :: Int] ] ++ [ p (a0 - pi / 2 + i2f i * pi / 8) 1 | i <- [0 .. 8 :: Int] ])
  where { a0 = atan2 1.8 2.6; p a t = (x + t * r * 2.6 + 0.85 * r * cos a, y + t * r * 1.8 + 0.85 * r * sin a) }

robotTop :: Float -> Float -> Double -> Float -> Double -> Picture     -- 最後は明かりの強さ 0〜1
robotTop x y th k lit = Pictures [ castShade x y (0.25 * k), softDot x y (0.62 * k) (255, 190, 110) (0.6 * lit), turnAt x y th
  [ roundA 255 ink (0.09 * k) (-0.27 * k) (-0.27 * k) (0.54 * k) (0.54 * k), roundA 255 (mixCol kaki (255, 214, 150) (lit * 0.5)) (0.05 * k) (-0.22 * k) (-0.22 * k) (0.44 * k) (0.44 * k)
  , boxA 255 ink (-0.22 * k) (-0.02 * k) (0.3 * k) (0.04 * k), boxA 255 ink (0.08 * k) (-0.22 * k) (0.05 * k) (0.44 * k), ell 255 (255, 250, 230) (0.17 * k) (-0.1 * k) (0.07 * k) (0.1 * k), ell 255 (255, 250, 230) (0.17 * k) (0.1 * k) (0.07 * k) (0.1 * k) ] ]

personSide :: Float -> Float -> Float -> RGB -> Int -> Maybe Double -> Picture       -- (x, y) = 足もと、s = 高さ、−1 左向き、1 右向き、0 正面、2 うしろ姿
personSide x y s c dir gait = Pictures (
  [ ell 34 kage x y (s * 0.5) (s * 0.08), capSeg 255 (s * 0.075) ink (x - s * 0.03) (y - s * 0.36) (x - s * 0.05 - q) (y - s * 0.03), capSeg 255 (s * 0.075) ink (x + s * 0.03) (y - s * 0.36) (x + s * 0.05 + q) (y - s * 0.03)
  , polyA 255 c [(x - s * 0.1, y - s * 0.76), (x + s * 0.1, y - s * 0.76), (x + s * 0.16, y - s * 0.28), (x - s * 0.16, y - s * 0.28)], capSeg 255 (s * 0.06) (mixCol c ink 0.25) (x + d * s * 0.02) (y - s * 0.68) (x + d * s * 0.09 + q * 0.6) (y - s * 0.4)
  , ell 255 (238, 208, 182) x (y - s * 0.87) (s * 0.2) (s * 0.23) ]
  ++ [ ell 255 hair x (y - s * 0.88) (s * 0.22) (s * 0.23) | dir == 2 ]
  ++ [ polyA 255 hair (arcPts (x - d * s * 0.012) (y - s * 0.885) (s * 0.22) (s * 0.23) pi (2 * pi)) ]
  ++ [ triA 255 hair (x - d * s * 0.108) (y - s * 0.885) (x - d * s * 0.108) (y - s * 0.78) (x - d * s * 0.01) (y - s * 0.885) | d /= 0 ])
  where { q = maybe 0 (\g -> d2f (sin g) * s * 0.11) gait; d = if dir == 2 then 0 else i2f dir; hair = (56, 52, 56) }

robotSide :: Float -> Float -> Float -> Int -> Double -> Picture       -- 車のついた、あんどん
robotSide x y s dir lit = Pictures (
  [ ell 34 kage x y (s * 0.6) (s * 0.08), softDot x (y - s * 0.5) (s * 0.75) (255, 186, 104) (0.5 * lit) ]
  ++ [ ell 255 ink (x + k * w * 0.3) (y - s * 0.05) (s * 0.12) (s * 0.12) | k <- [-1, 1] ]
  ++ [ roundA 255 ink 3 (x - w * 0.56) (y - s * 0.16) (w * 1.12) (s * 0.08), roundA 255 ink 4 (x - w * 0.5) (y - s * 0.86) w (s * 0.72), roundA 255 ink 3 (x - w * 0.6) (y - s * 0.9) (w * 1.2) (s * 0.07)
     , roundA 255 (mixCol kaki (255, 216, 156) (lit * 0.75)) 2 (x - w * 0.42) (y - s * 0.81) (w * 0.84) (s * 0.62), seg 120 1.3 ink (x - w * 0.42) (y - s * 0.4) (x + w * 0.42) (y - s * 0.4) ]
  ++ [ seg 120 1.3 ink (x + k * w * 0.14) (y - s * 0.4) (x + k * w * 0.14) (y - s * 0.19) | k <- [-1, 1] ]
  ++ [ ell 255 ink (x + i2f dir * w * 0.16 + k * w * 0.16) (y - s * 0.6) (s * 0.05) (s * 0.1) | k <- [-1, 1] ])
  where w = s * 0.46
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
