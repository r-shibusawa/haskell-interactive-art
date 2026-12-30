-- ============================================
-- 00 1 つの望み、6 つの伝え方 ─ コップの運び方に、先生（合成）だけが知っている望みがある。お手本・手直し・比べる・点・止める・ことば。どれも、同じ望みの手がかりになる。
-- 望み = 2 つの重み（手前／奥、高く／低く）の向き。6 つの伝え方それぞれに「この望みの人なら、こう答えやすい」という式を置き、ベイズの式で、輪の上の確からしさをしぼる。
-- 答えには迷いがある（ロジスティックの形）。式の形も数も、この教材で決めた模型。
-- 0 全部まぜる　1〜6 伝え方を 1 つに（札のクリックでも）　← → 答えのはっきりさ　N 別の望み　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at, arc)
import qualified Art as A
import Control.Monad (foldM, forM)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

kinds, notes, spoken :: [String]
kinds = ["Show", "Correct", "Compare", "Score", "Stop", "Words"]
notes = ["the teacher does it", "push the motion", "answer: which is better?", "give 1 to 5 points", "stop it if you dislike it", "\"higher, please\" and so on"]
spoken = ["more to the front", "higher, please", "more to the back", "lower, please"]

ease0 :: Double                               -- ★ 答えのはっきりさ（大きいほど、迷わない）
ease0 = 3

tint :: Int -> RGB
tint k = at' [(204, 108, 70), (214, 150, 60), (112, 152, 92), (56, 92, 182), (186, 70, 90), (130, 96, 160)] k clay

-- ---- 伝え方ごとの場面と、答えの確率
type Way = (Double, Double)                   -- 動き = 2 つの特徴（手前、高さ）の点

data Scene = Scene { motA, motB :: !Way }     -- そのとき見せる動き

wayAt :: Double -> Double -> Way
wayAt a r = (r * cos a, r * sin a)

demos, pushes, talks :: [Way]
demos = [ wayAt (i2d i * pi / 8) 1 | i <- [0 .. 15 :: Int] ]
pushes = [ wayAt (i2d i * pi / 4) 0.8 | i <- [0 .. 7 :: Int] ]
talks = [(1, 0), (0, 1), (-1, 0), (0, -1)]

sceneR :: Rand Scene
sceneR = do { a <- rnd; b <- rnd; r <- rnd; s <- rnd; pure (Scene (wayAt (2 * pi * a) (0.45 + 0.55 * r)) (wayAt (2 * pi * b) (0.45 + 0.55 * s))) }

tableOf :: Int -> Scene -> Double -> Double -> [Ring]   -- [答え] ごとに、望みの向きごとの確率。base = どの動きにも足す一定の点
tableOf k sc e base = case k of
  0 -> soft demos
  1 -> soft pushes
  2 -> soft [motA sc, motB sc]
  3 -> let cdf c = U.map (\w -> normCdf ((c - (val (motA sc) w + base)) * e / 1.05)) rdir
           cs = [U.replicate ringN 0] ++ map cdf [-0.6, -0.2, 0.2, 0.6] ++ [U.replicate ringN 1]
       in zipWith (U.zipWith (-)) (drop 1 cs) cs
  5 -> soft [ (0.7 * a, 0.7 * b) | (a, b) <- talks ]
  _ -> let go = U.map (\w -> sigm (e * 1.3 * (val (motA sc) w + base))) rdir in [U.map (1 -) go, go]     -- 止める、見まもる
  where
    val (f, g) (a, b) = a * f + b * g
    soft fs = let { es = [ U.map (\w -> exp (e * (val f w + base))) rdir | f <- fs ]; s = foldl' (U.zipWith (+)) (U.replicate ringN 0) es } in map (\v -> U.zipWith (/) v s) es

expectInfo :: Ring -> [Ring] -> Double        -- 答えを聞く前に見こむ、へるビット数
expectInfo p t = bitsOf p - sumOf [ q * bitsOf (bayes p l) | l <- t, let q = U.sum (U.zipWith (*) p l), q > 1e-12 ]

typical :: Int -> Double -> Double
typical k e = withSeed (500 + k) (fmap meanOf (replicateR n (fmap (\sc -> expectInfo flatRing (tableOf k sc e 0)) sceneR)))
  where n = if k >= 2 && k <= 4 then 24 else 1

answerR :: [Ring] -> Double -> Rand Int       -- 植えた望みの人の答え
answerR t way = fmap (go 0 [ l U.! i | l <- t ]) rnd
  where
    i = jsRound (way / (2 * pi) * i2d ringN) `mod` ringN
    go o ps u = case ps of { (p : rest@(_ : _)) | u > p -> go (o + 1) rest (u - p); _ -> o :: Int }

data Now = Now { kind :: !Int, scn :: !Scene, ans :: !Int, tm :: !Double, like :: !Ring, done :: !Bool }

data World = World { auto :: !Bool, sharp :: !Double, only, wish :: !Int, truth :: !Double, allR :: !Ring, mine :: [Ring], used :: [Int], now :: !Now, turn :: !Int, gain :: [Double], dice :: !Rng }

fresh :: Bool -> Double -> Int -> Int -> World
fresh a e o n = next (World a e o n (2 * pi * u) flatRing (replicate 6 flatRing) (replicate 6 0) (Now 0 (Scene (0, 0) (0, 0)) 0 0 flatRing True) 0 [ typical k e | k <- [0 .. 5] ] g)
  where (u, g) = runRand rnd (rngOf (n * 131 + 7))

start :: World
start = fresh True ease0 (-1) 1

next :: World -> World
next w = w { now = ev, dice = g }
  where
    k = if only w < 0 then turn w `mod` 6 else only w
    (ev, g) = runRand (do { sc <- sceneR; let { t = tableOf k sc (sharp w) 0 }; o <- answerR t (truth w); pure (Now k sc o 0 (at' t o flatRing) False) }) (dice w)

step :: Double -> World -> World
step dt w0
  | tm e > 2.1 = if turn w1 + 1 >= 48 then fresh (auto w1) (sharp w1) (only w1) (wish w1 + 1) else next w1 { turn = turn w1 + 1 }
  | otherwise = w1
  where
    e = (now w0) { tm = tm (now w0) + dt }
    w = w0 { now = e }
    w1 = if tm e > 1.3 && not (done e) then w { allR = bayes (allR w) (like e), mine = modifyAt (kind e) (`bayes` like e) (mine w), used = modifyAt (kind e) (+ 1) (used w), now = e { done = True } } else w

main :: IO ()
main = runSketch (sketch "123-00 One wish, six ways to tell it" start)
  { skBack = col cream
  , skStart = \_ -> printSelfTest selfTest >> pure start
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "feedback-types" env (scene env w) >> pure w
      k -> pure (onEvent env ev k w) }

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w
  | Just (mx, my) <- clickOf env ev = let i = floorI (f2d ((mx - 30) / (cardW env + 10))) in if my > envH env - 206 && my < envH env - 40 && i >= 0 && i < 6 then fresh False (sharp w) i (wish w) else w
  | digitOf k >= 1 && digitOf k <= 6 = re (digitOf k - 1) (sharp w) (wish w)
  | otherwise = case k of
      Ch 'a' -> if not (auto w) && only w >= 0 then fresh True (sharp w) (-1) (wish w) else w { auto = not (auto w) }
      Ch 'r' -> start
      Ch '0' -> re (-1) (sharp w) (wish w)
      ArrR -> re (only w) (min 8 (sharp w + 1)) (wish w)
      ArrL -> re (only w) (max 0 (sharp w - 1)) (wish w)
      Ch 'n' -> re (only w) (sharp w) (wish w + 1)
      _ -> w
  where re o e n = fresh False e o n

cardW :: Env -> Float
cardW env = (envW env - 110) / 6

scene :: Env -> World -> Picture
scene env w = view env (
  [ roomBg env, hudTitle env "One wish, six ways to tell it" "0 mix all   1-6 only one way   LEFT RIGHT clearness of the answers   N another wish   A auto   R restart   S save"
  , desk' (30, 84, wl, h) (now w), belief (30 + wl + 16, 84, ww - wl - 16, h) w ]
  ++ [ card k (30 + i2f k * (cw + 10)) (84 + h + 12) cw 162 w | k <- [0 .. 5] ]
  ++ [ note env ("synthetic teacher and wish; the answer rules are a model   clearness " ++ fmtN (sharp w) 0), autoBadge env (auto w), drawSelfTest env ])
  where { h = envH env - 300; ww = envW env - 60; wl = ww * 0.6; cw = cardW env }

data Floor = Floor { x0, x1, fy, fdy, fdz :: !Float }

trace' :: Floor -> Way -> Double -> (Float, Float, Float)      -- 動きの線（画面の x、机の上の y、高さ）
trace' b (f, g) u = (x0 b + (x1 b - x0 b) * d2f u, fy b + d2f (f * a) * fdy b, d2f ((0.3 + 0.7 * (g + 1) / 2) * a) * fdz b + 4)
  where a = sin (pi * u)

pathOf :: Floor -> Way -> RGB -> Float -> Double -> Picture
pathOf b f c sw upto = Pictures [ linePA 60 3 dusk [ (x, y) | (x, y, _) <- ps ], lineP sw c [ (x, y - z) | (x, y, z) <- ps ] ]
  where ps = [ trace' b f (i2d i / 40 * upto) | i <- [0 .. 40 :: Int] ]

desk' :: Box -> Now -> Picture
desk' (x, y, w, h) e = Pictures (
  [ sheet x y w h "", polyA 255 desk [(x + w * 0.13, top), (x + w * 0.9, top), (x + w * 0.97, y + h * 0.9), (x + w * 0.05, y + h * 0.9)], boxA 255 deskd (x + w * 0.05) (y + h * 0.9) (w * 0.92) 10
  , say "back" (x + w * 0.53) (top + 18) mustd 14 C, say "front" (x + w * 0.53) (y + h * 0.9 - 8) mustd 14 C, ell 255 panelc (x1 b) (fy b) 62 26, ellL 255 2 cob (x1 b) (fy b) 50 20
  , clayMan (x + w * 0.9) (y + h * 0.66) (h * 0.52) (nendo 0) (if tm e > 0.4 then 1.1 else 0.4) 0.3 ]
  ++ motion
  ++ [ clayBot (x + w * 0.16) (y + h * 0.72) (h * 0.46) pose0 { armR = 1, armL = 0.3, look = 0.8 }, ell 50 dusk ex ey 26 10, blobR 6 ex (ey - ez - 12) 24 26 must, ell 255 (120, 70, 40) ex (ey - ez - 23) 18 6 ]
  ++ [ bubble words' (x + w * 0.88) (y + h * 0.2) ink (if k == 4 && ans e == 0 then (250, 210, 204) else (255, 240, 206)) 17 (-0.7) | tm e > 0.35 ]
  ++ [ say (at' kinds k "" ++ ": " ++ at' notes k "") (x + 18) (y + 30) ink 17 L ])
  where
    k = kind e
    c = tint k
    top = y + h * 0.44
    b = Floor (x + w * 0.3) (x + w * 0.76) (y + h * 0.66) (h * 0.17) (h * 0.42)
    u = clampv (tm e / 1.3) 0 1
    (fa, ga) = motA (scn e)
    f = case k of { 5 -> (0, 0); 1 -> (fa * 0.5, ga * 0.5); _ -> (fa, ga) }
    demo = at' demos (ans e) (1, 0)
    cut = if k == 4 && ans e == 0 then 0.55 else 1
    (ex, ey, ez) = case k of { 0 -> trace' b demo u; 2 -> trace' b (if ans e == 1 then motB (scn e) else motA (scn e)) u; _ -> trace' b f (min u cut) }
    motion = case k of
      0 -> [pathOf b demo c 5 1]
      2 -> [ pathOf b (motA (scn e)) (if ans e == 0 then clay else (214, 190, 176)) (if ans e == 0 then 6 else 3) 1, pathOf b (motB (scn e)) (if ans e == 1 then cob else (180, 190, 214)) (if ans e == 1 then 6 else 3) 1 ]
           ++ concat [ [dotA 255 panelc px (py - pz) 24, say s px (py - pz + 6) q 16 C] | (m, s, q, v) <- [(motA (scn e), "A", clayd, 0.36), (motB (scn e), "B", cobd, 0.64)], let (px, py, pz) = trace' b m v ]
      _ -> pathOf b f cob 4 cut : (if k == 1 || k == 5 then
             (let { (d1, d2) = if k == 1 then at' pushes (ans e) (0, 0) else at' talks (ans e) (0, 0); g = (clampv (fst f + d1 * 0.8) (-1.1) 1.1, clampv (snd f + d2 * 0.8) (-1.1) 1.1); (mx, my, mz) = trace' b f 0.5; (nx, ny, nz) = trace' b g 0.5 }
              in [pathOf b g c 5 1, arrowTo mx (my - mz) nx (ny - nz + 0.01) c 5 16]) else [])
    words' = case k of
      0 -> "carry it like this"
      1 -> "here, move it this way"
      2 -> (if ans e == 1 then "B" else "A") ++ " is better"
      3 -> show (ans e + 1) ++ " of 5 points"
      5 -> at' spoken (ans e) ""
      _ -> if ans e == 0 then "Stop!" else "(just watching)"

belief :: Box -> World -> Picture
belief (x, y, w, h) s = Pictures
  [ board x y w h "The teacher's wish, as the robot sees it", drawRing True cx cy r (allR s) chB (Just (truth s)), say "high" cx (cy - r * 1.68) chalkd 14 C, say "low" cx (cy + r * 1.8) chalkd 14 C, say "front" (cx + r * 1.66) (cy + 5) chalkd 14 L, say "back" (cx - r * 1.66) (cy + 5) chalkd 14 R
  , sayFit ("doubt left " ++ fmtN hh 1 ++ " bits (it was " ++ fmtN top 1 ++ " at first)") (x + 20) yy chalk 14 L (w - 40), hbarB (x + 20) (yy + 9) (w - 40) 9 (hh / top) chB
  , sayFit ("star = planted wish   off by " ++ fmtN (turnGap (ringWay (allR s)) (truth s) * 180 / pi) 0 ++ " deg   " ++ show (sum (used s)) ++ " answers") (x + 20) (yy + 36) chalkd 14 L (w - 40) ]
  where { r = min (w * 0.22) (h * 0.21); cx = x + w / 2; cy = y + h * 0.45; hh = bitsOf (allR s); top = logBase 2 (i2d ringN); yy = y + h - 54 }

card :: Int -> Float -> Float -> Float -> Float -> World -> Picture
card k x y w h s = Pictures (
  sheet x y w h "" : [ frameR 3 (tint k) 10 x y w h | kind (now s) == k ]
  ++ [ say (show (k + 1) ++ " " ++ at' kinds k "") (x + 12) (y + 24) ink 15 L, say (show (at' (used s) k 0) ++ " x") (x + w - 12) (y + 24) dimc 14 R, drawRing False (x + w / 2) (y + 86) 30 (at' (mine s) k flatRing) (tint k) (Just (truth s))
     , sayFit ("mean " ++ fmtN (at' (gain s) k 0) 2 ++ " bits each") (x + w / 2) (y + h - 10) dimc 14 C (w - 14) ])

-- ---------- やってみよう ----------
-- 1. 5（止める）だけで 20 回と、1（お手本）だけで 20 回。輪のしぼられ方は、どうちがう？
-- 2. ← で「はっきりさ」を 0 に。どの伝え方も、手がかりにならなくなる
-- 3. → で 8 にして、6（ことば）だけ。4 つのことばしかないと、細かい向きはわかる？
-- 4. あなたなら、どの伝え方がいちばん楽？ 楽さと、伝わる量は同じ？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("どの伝え方も、答えの確率の合計は 1（どの望みでも）", all (\t -> U.all (\v -> near v 1 1e-9) (foldl' (U.zipWith (+)) (U.replicate ringN 0) t)) ts)
  , ("ベイズの式のあとも、輪の合計は 1", and [ near (sumU (bayes flatRing l)) 1 1e-9 | t <- ts, l <- t ])
  , ("6 つとも、平均ではあいまいさがへる（答えの種類の数のビットまで）", and [ g > 1e-4 && g <= logBase 2 (i2d (length t)) + 1e-9 | p <- [flatRing, bayes flatRing (at' (nth 0) 3 flatRing)], t <- ts, let g = expectInfo p t ])
  , ("でも、思いがけない答え 1 回では、あいまいさがふえることもある", bitsOf (bayes sharp' (at' (tableOf 2 (Scene (0, -1) (0, 1)) 3 0) 0 flatRing)) > bitsOf sharp' + 0.05)
  , ("80 回教えると、どの伝え方でも、植えた望みの向きにもどる", okBack)
  , ("全部の動きに同じ点を足しても、えらぶ形（お手本・手直し・比べる・ことば）は変わらず、点と止めるは変わる", all (\k -> gap k < 1e-9) [0, 1, 2, 5] && all (\k -> gap k > 0.05) [3, 4])
  , ("はっきりさ 0 なら、何も学べない", and [ abs (expectInfo flatRing (tableOf k (sc k) 0 0)) < 1e-9 | k <- [0, 1, 2, 4, 5] ])
  , ("同じ種なら、同じ結果", run 9 == run 9 && run 9 /= run 10) ]
  where
    (scs, okBack) = withSeed 5 (do
      s <- replicateR 6 sceneR
      rs <- forM [ (k, t) | k <- [0 .. 5], t <- [0.7, 2.6, 4.4] ] (\(k, t) -> fmap (\p -> turnGap (ringWay p) t <= 0.45) (teach (replicate 80 k) t))
      pure (s, and rs))
    teach ks t = foldM (\p k -> do { q <- sceneR; let { tb = tableOf k q 3 0 }; o <- answerR tb t; pure $! bayes p (at' tb o flatRing) }) flatRing ks
    sc k = at' scs k (Scene (0, 0) (0, 0))
    ts = [ tableOf k (sc k) 3 0 | k <- [0 .. 5] ]
    nth k = at' ts k []
    sharp' = bayes flatRing (at' (tableOf 5 (sc 0) 8 0) 1 flatRing)
    gap k = maxOf [ U.maximum (U.map abs (U.zipWith (-) a b)) | (a, b) <- zip (tableOf k (sc k) 3 0.4) (nth k) ]
    run sd = intHash (withSeed sd (teach [ i `mod` 6 | i <- [0 .. 11] ] 1))

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（粘土の教室：クリーム色の机、緑の黒板とチョーク、赤い粘土の人、青い粘土のロボット）
type RGB = (Float, Float, Float)

cream, panelc, desk, deskd, ink, dimc, linec, clay, clayd, cob, cobd, boardc, boardl, wood, chalk, chalkd, chR, chB, chY, chG, moss, mossd, must, mustd, ash, okc, badc, white', dusk :: RGB
cream = (244, 235, 216)                       -- 部屋の壁
panelc = (255, 251, 241)                      -- 白い紙
desk = (226, 200, 160)                        -- 机と、机のふち
deskd = (196, 164, 120)
ink = (54, 44, 38)                            -- 文字
dimc = (106, 90, 78)                          -- 小さい文字
linec = (221, 208, 186)
clay = (204, 108, 70)                         -- 赤い粘土（人）と、文字用のこい色
clayd = (152, 66, 36)
cob = (56, 92, 182)                           -- 青い粘土（ロボット）と、文字用のこい色
cobd = (34, 62, 140)
boardc = (46, 88, 72)                         -- 黒板、黒板の明るい所、木のわく
boardl = (58, 102, 84)
wood = (168, 122, 76)
chalk = (246, 244, 230)                       -- チョーク、うすいチョーク
chalkd = (186, 208, 194)
chR = (250, 172, 140)                         -- 色チョーク：赤・青・黄・緑
chB = (160, 198, 252)
chY = (252, 222, 120)
chG = (172, 226, 160)
moss = (112, 152, 92)
mossd = (60, 100, 50)
must = (228, 176, 66)
mustd = (140, 92, 8)
ash = (150, 142, 134)
okc = (40, 104, 62)                           -- よい、だめ
badc = (176, 34, 44)
white' = (255, 255, 255)
dusk = (70, 44, 24)                           -- 影

nendo :: Int -> RGB                           -- 粘土の色（色に意味はない）
nendo i = at' [clay, (214, 150, 84), (150, 120, 96), (176, 126, 138), (130, 142, 104), (190, 170, 130)] (i `mod` 6) clay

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

-- 教室：クリーム色の壁に、窓からの光（ふつうの大きさのときは 1 回だけ作って使いまわす）
roomBg :: Env -> Picture
roomBg env = if envW env == 1280 && envH env == 800 then room1280 else roomOf (envW env) (envH env)

room1280 :: Picture
room1280 = roomOf 1280 800

roomOf :: Float -> Float -> Picture
roomOf w h = gradPoly 48 (0, 0) (w * 0.7, h) (\t -> col (mixCol (254, 250, 238) (235, 219, 191) t)) [(0, 0), (w, 0), (w, h), (0, h)]

-- 左上の見出し（粘土の玉）と、操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ dotA 255 clay 37 33 18, dotA 255 cob 43 28 9, say t 58 40 ink 21 L, sayFit s 30 66 dimc 14 L (envW env - 60) ]

note :: Env -> String -> Picture              -- 左下の 1 行
note env s = sayFit s 30 (envH env - 14) dimc 14 L (envW env - 470)

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 222) (envH env - 14) (if on then clayd else dimc) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> Picture     -- 白い画用紙（最後は見出し）
sheet x y w h ttl = Pictures [ roundA 34 (90, 66, 40) 10 (x + 3) (y + 4) w h, roundA 255 panelc 10 x y w h, if null ttl then Blank else sayFit ttl (x + 16) (y + 25) ink 15 L (w - 28) ]

board :: Float -> Float -> Float -> Float -> String -> Picture     -- 黒板（木のわくつき）。上の文字はチョークの色で
board x y w h ttl = Pictures ([ roundA 40 (90, 66, 40) 8 (x + 3) (y + 4) w h, roundA 255 wood 8 x y w h, roundA 255 boardc 4 (x + 7) (y + 7) (w - 14) (h - 14) ]
  ++ [ capSegA 9 16 white' (x + 30) q (x + w - 36) (q - 9) | i <- [0 .. 4 :: Int], let q = y + 34 + (h - 64) * i2f i / 4 ]
  ++ [ sayFit ttl (x + 20) (y + 31) chalk 15 L (w - 36) | not (null ttl) ])

-- 端のまるい、うすい線（重なりが濃くならないように、1 つの形で塗る）
capSegA :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture
capSegA a wt c x1 y1 x2 y2 = Color (colA a c) (Polygon ([ (x2 + r * cos t, y2 + r * sin t) | k <- [0 .. 6 :: Int], let t = th - pi / 2 + pi * i2f k / 6 ] ++ [ (x1 + r * cos t, y1 + r * sin t) | k <- [0 .. 6 :: Int], let t = th + pi / 2 + pi * i2f k / 6 ]))
  where { th = atan2 (y2 - y1) (x2 - x1); r = wt / 2 }

type Box = (Float, Float, Float, Float)       -- 左・上・幅・高さ

inBox :: (Float, Float) -> Box -> Bool        -- 点が四角の中か
inBox (mx, my) (x, y, w, h) = mx >= x && my >= y && mx < x + w && my < y + h

mouseP :: Env -> (Float, Float)               -- いまのマウスの位置（p5.js の mouseX, mouseY）
mouseP env = mouseXY env (envMouse env)

motionOf, releaseOf :: Event -> Bool          -- マウスが動いた、左ボタンを離した
motionOf ev = case ev of { EventMotion _ -> True; _ -> False }
releaseOf ev = case ev of { EventKey (MouseButton LeftButton) Up _ _ -> True; _ -> False }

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
-- ---- 黒板のグラフの道具：左上 (gx, gy)、幅 gw、高さ gh、x の範囲 gx0〜gx1、y の範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX, gY :: G -> Double -> Float
gX g v = gx g + d2f (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g
gY g v = gy g + gh g - d2f (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture   -- 横と縦の名前、目盛り
plotAxes g xl yl xt yt = Pictures (
  [ boxA 14 white' (gx g) (gy g) (gw g) (gh g) ]
  ++ [ seg 60 1 chalkd (gx g) (gY g v) (gx g + gw g) (gY g v) | v <- yt ]
  ++ [ seg 255 1.5 chalkd (gx g) (gy g) (gx g) (gy g + gh g), seg 255 1.5 chalkd (gx g) (gy g + gh g) (gx g + gw g) (gy g + gh g) ]
  ++ [ say (tick v) (gX g v) (gy g + gh g + 18) chalkd 14 C | v <- xt ]
  ++ [ say (tick v) (gx g - 6) (gY g v + 5) chalkd 14 R | v <- yt ]
  ++ [ say xl (gx g + gw g) (gy g + gh g + 36) chalk 14 R, sayFit yl (gx g) (gy g - 9) chalk 14 L (gw g + 24) ])
  where tick v = fromMaybe (fmtN v 2) (listToMaybe [ fmtN v d | d <- [0, 1, 2], abs (v * 10 ^ d - i2d (jsRound (v * 10 ^ d))) < 1e-6 ])

drawCurve :: G -> RGB -> Float -> [(Double, Double)] -> Picture
drawCurve g c sw ps = linePA 255 sw c [ (gX g x, gY g y) | (x, y) <- ps, isFin y ]

hbarB :: Float -> Float -> Float -> Float -> Double -> RGB -> Picture   -- 黒板の上の、横の棒（0〜1）
hbarB x y w h frac c = Pictures [roundA 255 boardl (h / 2) x y w h, roundA 255 c (h / 2) x y (max h (w * d2f (clampv frac 0 1))) h]

legend :: Float -> Float -> [(RGB, String)] -> Picture     -- 線の色と名前（チョークの字）
legend x y its = Pictures [ Pictures [seg 255 4 c x yy (x + 18) yy, say s (x + 26) (yy + 5) chalk 14 L] | (i, (c, s)) <- ixs its, let yy = y + 20 * i2f i ]
angDiff :: Double -> Double -> Double         -- 向きの差（−π〜π）
angDiff a b = if d > pi then d - 2 * pi else if d <= -pi then d + 2 * pi else d
  where { t = a - b; d = t - 2 * pi * i2d (truncate (t / (2 * pi))) }

hyp :: Double -> Double -> Double             -- 直角三角形の、斜めの長さ
hyp x y = sqrt (x * x + y * y)
-- ---- 粘土の絵：かたまり、ひも、影
blob :: Float -> Float -> Float -> Float -> RGB -> Picture         -- まるいかたまり（中心、横と縦の直径）：影の側と、光の当たる側
blob x y w h c = Pictures (ell 255 (clayTone c 0.86) x y w h : [ ell 255 (clayTone c t) (x - w * 0.18 * (1 - t)) (y - h * 0.24 * (1 - t)) (w * k) (h * k) | (t, k) <- toneSteps (max w h) ])

blobR :: Float -> Float -> Float -> Float -> Float -> RGB -> Picture          -- 角の半径 r の、四角いかたまり
blobR r x y w h c = Pictures (roundA 255 (clayTone c 0.86) r (x - w / 2) (y - h / 2) w h
  : [ roundA 255 (clayTone c t) (r * k + (1 - k) * min w h * 0.35) (x - w * 0.18 * (1 - t) - w * k / 2) (y - h * 0.24 * (1 - t) - h * k / 2) (w * k) (h * k) | (t, k) <- toneSteps (max w h) ])

toneSteps :: Float -> [(Float, Float)]        -- 明るさの段（0 = いちばん明るい）と、重ねる形の大きさ
toneSteps s = [ (t, min (1.44 * t) (1 - 0.6 * (1 - t))) | k <- [0 .. n - 1], let t = 0.76 * (1 - i2f k / i2f n) + 0.02 ]
  where n = max 2 (min 11 (floor (s / 9))) :: Int

clayTone :: RGB -> Float -> RGB
clayTone c t = if t < 0.55 then mixCol (mixCol c (255, 250, 235) 0.34) c (f2d t / 0.55) else mixCol c (mixCol c (40, 24, 24) 0.28) ((f2d t - 0.55) / 0.45)

limb :: [(Float, Float)] -> Float -> RGB -> Picture                -- 粘土のひも（うでなど）
limb ps sw c = Pictures [ capPath (sw * q) k ps | (q, k) <- [(1, mixCol c (40, 24, 24) 0.25), (0.62, mixCol c (255, 250, 235) 0.1)] ]

capPath :: Float -> RGB -> [(Float, Float)] -> Picture             -- 角も端もまるい折れ線
capPath wt c ps = Pictures (lineP (max 1.3 wt) c ps : [ dotA 255 c x y wt | (x, y) <- ps ])

softShade :: Float -> Float -> Float -> Float -> Picture
softShade x y w h = Pictures [ ell 26 dusk x y (w * 1.15) (h * 1.2), ell 30 dusk x y (w * 0.8) (h * 0.8) ]

starAt :: RGB -> Float -> Float -> Float -> Picture                -- 星（色、中心、半径）
starAt c x y r = fanA 255 c (x, y) [ (x + q * cos a, y + q * sin a) | i <- [0 .. 10 :: Int], let { a = -pi / 2 + i2f i * pi / 5; q = if odd i then r * 0.45 else r } ]
-- ---- 人とロボット（前から）
data Pose = Pose { armL, armR, look, lit, tilt :: !Double }        -- うで：0 = 下、1 = 横、2 = 上。目の向き −1〜1、灯り 0〜1、かたむき

pose0 :: Pose
pose0 = Pose 0.35 0.35 0 1 0

botArm :: Float -> Double -> [(Float, Float)]                      -- うでの 3 点（高さ 100、足もとが原点）。d = −1 左、1 右
botArm d v = [(d * 20, -48), (ex, ey), (ex + d * 13 * cos (a - 0.25), ey + 13 * sin (a - 0.25))]
  where { a = pi / 2 - d2f v * pi / 2; ex = d * (22 + 14 * cos a); ey = -48 + 14 * sin a }

clayBot :: Float -> Float -> Float -> Pose -> Picture              -- (x, y) = 足もと、s = 高さ
clayBot x y s o = Pictures [ softShade x y (62 * u) (13 * u), turnAt x y (tilt o)
  [ blobR (7 * u) 0 (-7 * u) (40 * u) (14 * u) (70, 66, 70), arm (-1) (armL o), arm 1 (armR o), blobR (15 * u) 0 (-34 * u) (44 * u) (46 * u) cob, blobR (13 * u) 0 (-73 * u) (50 * u) (32 * u) (mixCol cob white' 0.12)
  , limb [(0, -88 * u), (0, -96 * u)] (3.5 * u) cob, blob 0 (-98 * u) (8 * u) (8 * u) clay, roundA 255 (28, 34, 52) (8 * u) (-19 * u) (-82 * u) (38 * u) (18 * u)
  , ell 255 eye ((-8 + 4 * k) * u) (-73 * u) (6.5 * u) (7.5 * u), ell 255 eye ((8 + 4 * k) * u) (-73 * u) (6.5 * u) (7.5 * u), ell 190 cream 0 (-36 * u) (13 * u) (13 * u) ] ]
  where { u = s / 100; k = d2f (look o); eye = mixCol (110, 130, 150) (255, 236, 160) (lit o); arm d v = limb [ (p * u, q * u) | (p, q) <- botArm d v ] (9 * u) cob }

clayMan :: Float -> Float -> Float -> RGB -> Double -> Double -> Picture       -- 粘土の人（顔は描かない）。最後は、左と右のうで
clayMan x y s c l r = Pictures ([ softShade x y (52 * u) (12 * u) ] ++ [ limb (manArm x y s d v) (9 * u) (mixCol c (40, 24, 24) 0.08) | (d, v) <- [(-1, l), (1, r)] ]
  ++ [ blobR (18 * u) x (y - 32 * u) (38 * u) (62 * u) c, blob x (y - 78 * u) (33 * u) (34 * u) (mixCol c (255, 240, 220) 0.45) ])
  where u = s / 100

manArm :: Float -> Float -> Float -> Float -> Double -> [(Float, Float)]
manArm x y s d v = [(x + d * 13 * u, y - 54 * u), (ex, ey), (ex + d * 12 * cos (a - 0.2) * u, ey + 12 * sin (a - 0.2) * u)]
  where { u = s / 100; a = pi / 2 - d2f v * pi / 2; ex = x + d * (15 + 15 * cos a) * u; ey = y + (-54 + 15 * sin a) * u }
-- ---- ふきだし。(x, y) = 先。side = 1 なら右へ、−1 なら左へよせる。画面の外へは出さない
bubble :: String -> Float -> Float -> RGB -> RGB -> Float -> Float -> Picture
bubble s x y c bg0 sz side = Pictures [ roundA 30 (90, 66, 40) 13 (bx + 2) (y - h - 7) w h, roundA 255 bg 13 bx (y - h - 9) w h, polyA 255 bg [(x - 6, y - 10), (x + 6, y - 10), (x, y)], say s (bx + 12) (y - 9 - h / 2 + sz * 0.36) c sz L ]
  where { w = textW s sz + 24; h = sz + 18; bx = max 6 (x - w / 2 + side * (w / 2 - 18)); bg = if bg0 == panelc then (255, 243, 212) else bg0 }
arrowTo :: Float -> Float -> Float -> Float -> RGB -> Float -> Float -> Picture      -- 矢印（太さ、先の大きさ）
arrowTo x1 y1 x2 y2 c wt s0
  | l < 1 = Blank
  | otherwise = Pictures [ seg 255 (max 1.3 wt) c x1 y1 (x2 - ux * s * 0.8) (y2 - uy * s * 0.8), polyA 255 c [(x2, y2), (x2 - ux * s - uy * s * 0.5, y2 - uy * s + ux * s * 0.5), (x2 - ux * s + uy * s * 0.5, y2 - uy * s - ux * s * 0.5)] ]
  where { l = sqrt ((x2 - x1) * (x2 - x1) + (y2 - y1) * (y2 - y1)); ux = (x2 - x1) / l; uy = (y2 - y1) / l; s = min s0 l }
sigm :: Double -> Double                      -- ロジスティック関数
sigm z = 1 / (1 + exp (negate (clampv z (-500) 500)))
-- ---- 望みの輪：望み = 2 つの重みの向き（長さは 1 に決める）。輪の上の ringN 個の向きに、確からしさを置く
type Ring = U.Vector Double

ringN :: Int
ringN = 120

rdir :: U.Vector (Double, Double)             -- 向き i の重み（横、たて）
rdir = U.generate ringN (\i -> let a = 2 * pi * i2d i / i2d ringN in (cos a, sin a))

flatRing :: Ring                              -- 何も知らないとき
flatRing = U.replicate ringN (1 / i2d ringN)

sumU :: Ring -> Double
sumU = U.foldl' (+) 0

bayes :: Ring -> Ring -> Ring                 -- ベイズの式：かけて、合計を 1 に
bayes p like = let { q = U.zipWith (*) p like; s = sumU q } in if s > 1e-300 then U.map (/ s) q else p

bitsOf :: Ring -> Double                      -- あいまいさ（エントロピー、ビット）
bitsOf = U.foldl' (\h v -> if v > 0 then h - v * logBase 2 v else h) 0

ringMean :: Ring -> (Double, Double)          -- 望みの平均（長さ ≤ 1。長いほど、はっきり）
ringMean p = U.foldl' (\(!x, !y) (v, (a, b)) -> (x + v * a, y + v * b)) (0, 0) (U.zip p rdir)

ringWay :: Ring -> Double
ringWay p = let (x, y) = ringMean p in atan2 y x

turnGap :: Double -> Double -> Double
turnGap a b = abs (angDiff a b)

drawRing :: Bool -> Float -> Float -> Float -> Ring -> RGB -> Maybe Double -> Picture   -- 輪の外へのびる棒 = 確からしさ。星 = 植えた望み。矢印 = 見積もり。はじめの Bool は、黒板の上か
drawRing dark cx cy r p c truth = Pictures (
  Color (col (if dark then chalkd else ash)) (poly (take 72 (arcPts72 cx cy r)))
  : [ seg 242 (max 1.5 (2 * pi * r / i2f ringN * 0.8)) c (cx + a * r) (cy - b * r) (cx + a * (r + h)) (cy - b * (r + h)) | (v, (a', b')) <- zip (U.toList p) (U.toList rdir), let { a = d2f a'; b = d2f b'; h = r * 0.55 * d2f (min 1 (v / max top 0.02)) }, h > 0.3 ]
  ++ [ starAt (if dark then chY else mustd) (cx + d2f (cos t) * r * 0.86) (cy - d2f (sin t) * r * 0.86) (max 6 (r * 0.13)) | Just t <- [truth] ]
  ++ [ arrowTo cx cy (cx + d2f mx * r * 0.74) (cy - d2f my * r * 0.74) c (max 2 (r * 0.035)) (max 8 (r * 0.13)) | hyp mx my > 0.02 ])
  where { top = U.foldl' max 0 p; (mx, my) = ringMean p; arcPts72 x y q = [ (x + q * cos t, y + q * sin t) | k <- [0 .. 71 :: Int], let t = 2 * pi * i2f k / 72 ] }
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
