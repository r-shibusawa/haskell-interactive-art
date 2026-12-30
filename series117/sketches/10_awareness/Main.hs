-- ============================================
-- 10 だれがどこにいる ─ みんなで 1 枚の板のメモを片づける。相手のカーソル、見ている所、動いた跡を、どこまで見せるか。
-- 何も見えないと、2 人が同じメモに手をのばして、むだ足になる。見せすぎると、動くものが気になって、手がおそくなる（どちらも模型）。
-- 「近くの人だけくっきり」は、ぶつかりそうな相手だけを見せる方法。使う人数で、よい見せ方は変わる。
-- 1〜5 見せ方　← → 人数　↑↓ 気の散りやすさ　クリック 自分も片づける　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Monad (foldM)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (findIndex, foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

ways, names :: [String]
ways = ["nothing", "cursors only", "+ area in view", "+ trails", "only those nearby"]
names = ["you", "Sora", "Umi", "Mori", "Tsuki", "Yuki", "Kaze", "Hoshi"]

knowOf, noiseOf :: Int -> Double              -- ★ 相手のめあてに気づく割合、1 人あたりの「動くもの」の量（模型）
knowOf k = case k of { 1 -> 0.6; 2 -> 0.85; 3 -> 0.92; 4 -> 0.85; _ -> 0 }
noiseOf k = case k of { 1 -> 1; 2 -> 2; 3 -> 3.5; 4 -> 2; _ -> 0 }

nearD :: Double                               -- ★ 近いとみなす距離（模型）
nearD = 300

colP :: Int -> RGB
colP i = at' [coral, sora, mori, hima, kuri, (160, 100, 150), (80, 150, 150), (190, 130, 60)] i ink

boardW, boardH, dtS, speedP, workT, oopsT :: Double     -- 板の大きさ、刻み（秒）、カーソルの速さ、片づける秒、むだ足のあとの立て直しの秒
boardW = 800
boardH = 560
dtS = 1 / 30
speedP = 260
workT = 1.6
oopsT = 1.8

nCard :: Int
nCard = 14

-- ---- 合成の共同作業（刻み 1/30 秒の足し算）。乱数は、この作業の中だけの列を使う
data Card = Card { cX, cY :: !Double, cK, cC, cBy :: !Int }
data Man = Man { mX, mY :: !Double, mGoal :: !Int, mWork, mOops :: !Double }
data Sim = Sim { sWay, sN :: !Int, sAnnoy, sT :: !Double, sDone, sHits :: !Int, sNoise :: !Double, ppl :: !(V.Vector Man), cards :: !(V.Vector Card), sRng :: !Rng }

makeSim :: Int -> Int -> Double -> Int -> Sim
makeSim way n annoy seed = Sim way n annoy 0 0 0 0 (V.fromList ps) cs g
  where ((cs, ps), g) = runRand (do { c <- foldM (\v _ -> fmap (V.snoc v) (newCard v)) V.empty [1 .. nCard]; p <- replicateR n (do { x <- rndRange 60 (boardW - 60); y <- rndRange 60 (boardH - 60); pure (Man x y (-1) 0 0) }); pure (c, p) }) (rngOf seed)

hyp :: Double -> Double -> Double
hyp a b = sqrt (a * a + b * b)

newCard :: V.Vector Card -> Rand Card         -- 6 つの候補から、ほかのメモといちばん離れた所
newCard old = do
  cs <- replicateR 6 (do { x <- rndRange 50 (boardW - 50); y <- rndRange 45 (boardH - 45); k <- rndInt 5; c <- rndInt 4; pure (Card x y k c (-1)) })
  let far p = V.foldl' (\m q -> min m (hyp (cX q - cX p) (cY q - cY p))) 1e9 old
  pure (at' cs (argMax (map far cs)) (Card 400 280 0 0 (-1)))

isNear :: Man -> Man -> Bool
isNear a b = hyp (mX a - mX b) (mY a - mY b) < nearD

noiseAt :: Sim -> Int -> Man -> Double        -- 目に入る「動くもの」の量
noiseAt s i me = V.ifoldl' (\v j q -> if j == i then v else v + (if sWay s /= 4 then noiseOf (sWay s) else if isNear q me then noiseOf 4 else 0.2)) 0 (ppl s)

pickCard :: Sim -> Int -> Man -> (Int, Rng)   -- 近いメモほど選びやすい。気づいた相手のめあては避ける
pickCard s i me = runRand (do
  avoid <- V.ifoldM' (\a j q -> fmap (\u -> if j /= i && mGoal q >= 0 && u < knows q then mGoal q : a else a) rnd) [] (ppl s)
  u <- rnd
  let { w = [ if k `elem` avoid then 0 else exp (negate (hyp (cX c - mX me) (cY c - mY me)) / 130) | (k, c) <- ixs (V.toList (cards s)) ]
      ; go _ [] = argMax w; go v ((k, a) : r) = let v' = v - a in if v' < 0 && a > 0 then k else go v' r }
  pure (go (u * sumOf w) (ixs w))) (sRng s)
  where
    knows q | sWay s == 4 && not (isNear q me) && maybe True (\c -> hyp (cX c - mX me) (cY c - mY me) > nearD) (cards s V.!? mGoal q) = 0
            | otherwise = knowOf (sWay s)

tick :: Sim -> Sim
tick s0 = foldl' one s0 { sT = sT s0 + dtS } [0 .. sN s0 - 1]

one :: Sim -> Int -> Sim                      -- 1 人が 1 刻み動く
one s i = case ppl s V.!? i of
  Nothing -> s
  Just p0 ->
    let { v = noiseAt s i p0; slow = 1 / (1 + sAnnoy s * v); s1 = s { sNoise = sNoise s + v * dtS } }
    in if mOops p0 > 0 then setP s1 i p0 { mOops = mOops p0 - dtS } else
       let { (p, s2) = if mGoal p0 < 0 then (let (k, g) = pickCard s1 i p0 in (p0 { mGoal = k, mWork = 0 }, s1 { sRng = g })) else (p0, s1) }
       in case cards s2 V.!? mGoal p of
            Nothing -> setP s2 i p { mGoal = -1 }
            Just c ->
              let { dx = cX c - mX p; dy = cY c - mY p; d = hyp dx dy; go = speedP * slow * dtS; other = cBy c >= 0 && cBy c /= i
                  ; q = p { mX = mX p + dx / d * go, mY = mY p + dy / d * go }; lose r = (setP s2 i r { mGoal = -1, mOops = oopsT }) { sHits = sHits s2 + 1 }; wk = mWork p + slow * dtS; g = mGoal p }
              in if d > go then (if other && d < 60 then lose q else setP s2 i q)
                 else if other then lose p
                 else if wk < workT then setP (if cBy c == i then s2 else s2 { cards = cards s2 V.// [(g, c { cBy = i })] }) i p { mWork = wk }
                 else let (c2, r) = runRand (newCard (cards s2)) (sRng s2) in (setP (drive g i s2 { cards = cards s2 V.// [(g, c2)], sRng = r }) i p { mWork = wk, mGoal = -1 }) { sDone = sDone s2 + 1 }

setP :: Sim -> Int -> Man -> Sim
setP s i p = s { ppl = ppl s V.// [(i, p)] }

drive :: Int -> Int -> Sim -> Sim             -- メモ g がなくなった：めざしていたほかの人は、むだ足
drive g i s = s { ppl = V.imap (\j q -> if hit j q then q { mGoal = -1, mOops = oopsT } else q) (ppl s), sHits = sHits s + V.length (V.filter id (V.imap hit (ppl s))) }
  where hit j q = j /= i && mGoal q == g

type Score = (Double, Double, Double)         -- 片づいた枚数、むだ足、動くものの量

trial :: Int -> Int -> Double -> Int -> Score -- 40 秒の試し 1 回
trial way n annoy k = let s = go (1200 :: Int) (makeSim way n annoy (50 + k)) in (i2d (sDone s), i2d (sHits s), sNoise s / 40 / i2d n)
  where go m !s = if m <= 0 then s else go (m - 1) (tick s)

score :: Int -> [Score] -> Score              -- 1 分あたりにそろえる
score seeds q = (f [ a | (a, _, _) <- q ] * 60 / 40, f [ a | (_, a, _) <- q ] * 60 / 40, f [ a | (_, _, a) <- q ])
  where f v = sumOf v / i2d seeds

batch :: Int -> Int -> Double -> Int -> Score
batch way n annoy seeds = score seeds [ trial way n annoy k | k <- [0 .. seeds - 1] ]

-- 棒グラフは、1 コマに 1 回ずつ試して、6 回たまったら 1 本できる
data World = World { way0, many :: !Int, annoy0 :: !Double, sim :: !Sim, trails :: ![[(Double, Double)]], acc, clock :: !Double, bars :: ![Score], part :: ![Score], mine :: !Int, auto :: !Bool }

renew :: World -> World
renew w = w { sim = makeSim (way0 w) (many w) (annoy0 w) (1000 + many w), acc = 0, trails = replicate (many w) [] }

start10 :: World
start10 = renew (World 0 5 0.03 (makeSim 0 1 0 1) [] 0 0 [] [] 0 True)

main :: IO ()
main = runSketch (sketch "117-10 Who is where" start10)
  { skBack = col board
  , skStart = \_ -> printSelfTest selfTest >> pure start10
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "awareness" env (scene env w) >> pure w
      k -> pure (onEvent env ev k w) }

step :: Double -> World -> World
step dt w0 = more (run w1 { acc = acc w1 + dt })
  where
    t = clock w0 + dt
    k = at' [0, 1, 3, 4, 2] (phase t 6 5) 0
    w1 | not (auto w0) = w0
       | k /= way0 w0 = renew w0 { clock = t, way0 = k }
       | otherwise = w0 { clock = t }
    run w | acc w < dtS = w
          | otherwise = let s = tick (sim w) in run w { acc = acc w - dtS, sim = s, trails = [ take 45 ((mX p, mY p) : q) | (p, q) <- zip (V.toList (ppl s)) (trails w) ] }
    more w | length (bars w) >= 5 = w
           | length q == 6 = w { bars = bars w ++ [score 6 q], part = [] }
           | otherwise = w { part = q }
      where { r@(a, b, c) = trial (length (bars w)) (many w) (annoy0 w) (length (part w)); q = a `seq` b `seq` c `seq` (part w ++ [r]) }

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w
  | Just p@(mx, my) <- clickOf env ev = case chipHit ways p of
      Just c -> renew m { way0 = c }
      _ | inBox p (bx, by, bw, bh) -> case V.findIndex (\q -> abs (bx + d2f (cX q) * z - mx) < 26 * z && abs (by + d2f (cY q) * z - my) < 22 * z && cBy q < 0) (cards (sim w)) of
            Just g -> let { s = sim w; (c, r) = runRand (newCard (cards s)) (sRng s) } in m { mine = mine w + 1, sim = s { cards = cards s V.// [(g, c)], sRng = r, ppl = V.map (\q -> if mGoal q == g then q { mGoal = -1, mOops = oopsT } else q) (ppl s) } }
            _ -> m
        | otherwise -> w
  | otherwise = case k of
      Ch 'a' -> w { auto = not (auto w) }
      Ch 'r' -> start10
      ArrR -> set m { many = min 8 (many w + 1) }
      ArrL -> set m { many = max 2 (many w - 1) }
      ArrU -> set m { annoy0 = min 0.2 (r2 (annoy0 w + 0.01)) }
      ArrD -> set m { annoy0 = max 0 (r2 (annoy0 w - 0.01)) }
      _ | digitOf k >= 1 && digitOf k <= 5 -> renew m { way0 = digitOf k - 1 }
      _ -> w
  where
    ((bx, by, bw, bh), z) = boardBox env
    m = w { auto = False }
    r2 v = i2d (jsRound (v * 100)) / 100
    set v = renew (if (many v, annoy0 v) == (many w, annoy0 w) then v else v { bars = [], part = [] })

boardBox :: Env -> (Box, Float)               -- 画面の中の板と、その倍率
boardBox env = ((30 + (w - 800 * k) / 2, 168, 800 * k, 560 * k), k)
  where { w = envW env * 0.62; h = envH env - 172; k = min ((w - 20) / 800) ((h - 58) / 560) }

scene :: Env -> World -> Picture
scene env w = view env
  [ boardBg env
  , hudTitle env "Who is where" "1-5 what is shown   LEFT RIGHT people   UP DOWN how easily distracted   click to clear notes yourself   A auto   R restart   S save"
  , drawChips ways (way0 w), drawBoard env w, drawBars w (envW env * 0.62 + 50) 126 (envW env * 0.38 - 80) (envH env - 172)
  , note env "Noticing and distraction are a model made for this sketch. Real work also has care and trust.", autoBadge env (auto w), drawSelfTest env ]

drawBoard :: Env -> World -> Picture
drawBoard env w = Pictures (
  [ sheet 30 126 wd h "Everyone's board (seen on Hana's screen: \"you\")" mori
  , clipBox ox oy bw bh 5 (
      boxA 255 (234, 226, 210) ox oy bw bh : [ seg 255 1 (218, 208, 190) (ox + i * 80 * k) oy (ox + i * 80 * k) (oy + bh) | i <- [1 .. 9] ] ++ [ seg 255 1 (218, 208, 190) ox (oy + i * 80 * k) (ox + bw) (oy + i * 80 * k) | i <- [1 .. 6] ]
      ++ concatMap card (ixs (V.toList (cards s))) ++ concatMap person (zip (ixs (V.toList (ppl s))) (trails w ++ repeat []))
      ++ [ handMark mx my 24 ink | not (auto w), let (mx, my) = mouseP env, inBox (mx, my) b ]) ]
  ++ [ if low - (oy + bh) > 14 then say ("cleared " ++ show (sDone s) ++ "   wasted trips " ++ show (sHits s) ++ "   (" ++ fmtN (sT s) 0 ++ " s)" ++ (if mine w > 0 then "   your record " ++ show (mine w) else "")) 48 low ink 14 L
       else say ("cleared " ++ show (sDone s) ++ "  wasted " ++ show (sHits s)) (wd - 10) 152 ink 14 R ])
  where
    (b@(ox, oy, bw, bh), k) = boardBox env
    (wd, h) = (envW env * 0.62, envH env - 172)
    low = 126 + h - 14
    s = sim w
    v = way0 w
    sc (a, c) = (ox + d2f a * k, oy + d2f c * k)
    me = fromMaybe (Man 0 0 (-1) 0 0) (ppl s V.!? 0)
    card (i, c) = let (x, y) = sc (cX c, cY c) in
      [ roundA 45 (60, 46, 30) 3 (x - 25 * k + 2) (y - 21 * k + 3) (52 * k) (44 * k), roundA 255 (at' [(255, 236, 168), (214, 232, 218), (250, 214, 200), (214, 226, 240)] (cC c) kami) 3 (x - 26 * k) (y - 22 * k) (52 * k) (44 * k), markShape (cK c) x (y - 3 * k) (8 * k) (120, 104, 86) ]
      ++ [ roundA 255 ink 2 (x - 20 * k) (y + 14 * k) (40 * k * d2f (clampv (mWork p / workT) 0 1)) (4 * k) | Just p <- [ppl s V.!? cBy c], mGoal p == i ]
    person ((i, p), path) =
      let { (x, y) = sc (mX p, mY p); self = i == 0; near1 = isNear p me; on = self || (v >= 1 && v <= 3) || (v == 4 && near1); c = colP i }
      in [ linePA 130 3 c (map sc path) | not self, v == 3 ]
         ++ [ dashBox 2 c 8 5 (x - 95 * k) (y - 65 * k) (190 * k) (130 * k) | not self, v == 2 || v == 3 || (v == 4 && near1) ]
         ++ [ markEdge 4 x (y - 20) 13 aka kami | mOops p > 0, on ]
         ++ (if on then [handMark x y 21 c, roundA 235 kami 5 (x + 15) (y + 15) 66 21, markShape i (x + 27) (y + 26) 5.5 c, say (at' names i "") (x + 37) (y + 30) ink 14 L] else if v == 4 then [dotA 120 c x y 8] else [dotA 60 (120, 110, 98) x y 7])

drawBars :: World -> Float -> Float -> Float -> Float -> Picture
drawBars w x y wd h = Pictures (
  sheet x y wd h ("Synthetic trials with " ++ show (many w) ++ " people (mean of 6)") hima
  : concat [ say s (x + 18) (y0 + 4) ink 14 L
             : concat [ [ say (show (i + 1)) (x + 24) (yy + 14) (if i == way0 w then aka else dimc) 14 L, patBox p (x + 42) yy (max 2 ((wd - 120) * d2f (v / mx))) (min 18 (rh - 4)) c, say (fmtN v 1) (x + 50 + (wd - 120) * d2f (v / mx)) (yy + 14) (if g == 0 && i == best then okc else ink) 14 L ]
                      | (i, v) <- ixs vs, let yy = y0 + 12 + i2f i * rh ]
           | (g, (s, f, c, p)) <- ixs [("notes cleared per minute", \(a, _, _) -> a, mori, 0), ("wasted trips per minute", \(_, a, _) -> a, coral, 1), ("moving things in view", \(_, _, a) -> a, kuri, 3 :: Int)], let { y0 = y + 52 + i2f g * (hh - 14); vs = map f (bars w); mx = max 1 (maxOf vs) } ]
  ++ [ say ("how easily distracted (UP DOWN)   " ++ fmtN (annoy0 w) 2) (x + 18) (y + h - 64) dimc 14 L
     , if best < 0 then Blank else sayBox ("Most is cleared with " ++ show (best + 1) ++ ": " ++ at' ways best "") (x + 18) (y + h - 36) (wd - 30) okc ])
  where
    hh = (h - 66) / 3
    rh = (hh - 44) / 5
    best = if length (bars w) == 5 then argMax [ a | (a, _, _) <- bars w ] else -1

-- ---------- やってみよう ----------
-- 1. 人数を 2 人と 8 人にすると、いちばん片づく見せ方は変わる？
-- 2. 気の散りやすさを 0 にすると？ 0.2 にすると？
-- 3. 相手の「見ている所」をずっと見せられるのは、いやな人もいる。どんなときに消せるとよい？
-- 4. ★ nearD（近いとみなす距離）を 150 や 600 にしてみよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("同じ種なら、作業はまったく同じ", batch 3 5 0.05 2 == score 2 (reverse [ trial 3 5 0.05 k | k <- [1, 0] ]))
  , ("相手に気づけるほど、むだ足は減る", hits 0 > hits 1 && hits 1 > hits 3 && hits 4 < hits 0)
  , ("見せるほど、動くものの量は増える。近くだけなら、全部見せるより少ない", loud 0 == 0 && loud 1 < loud 2 && loud 2 < loud 3 && loud 4 < loud 2)
  , ("動くものの量は、人数 − 1 に、1 人ぶんをかけた数", and [ near (loud k) (4 * noiseOf k) 1e-6 | k <- [1, 2, 3] ])
  , ("気が散らない模型（0）なら、見せるほうが、何も見せないより片づく", done 3 0 > done 0 0 && done 2 0 > done 0 0)
  , ("とても気が散る模型なら、全部を見せると、何も見せないより片づかない", done 3 0.2 < done 0 0.2)
  , ("1 人なら、むだ足は 0。人もメモも、板の外に出ない", (let (a, b, _) = batch 0 1 0.05 3 in b == 0 && a > 0) && all (\s -> V.all (\p -> mX p >= 0 && mX p <= boardW && mY p >= 0 && mY p <= boardH) (ppl s) && V.length (cards s) == nCard) (take 901 (iterate tick (makeSim 2 5 0.05 3)))) ]
  where
    bs = [ batch k 5 0.05 6 | k <- [0 .. 4] ]
    hits k = (\(_, b, _) -> b) (at' bs k (0, 0, 0))
    loud k = (\(_, _, c) -> c) (at' bs k (0, 0, 0))
    done k a = (\(d, _, _) -> d) (batch k 5 a 6)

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
-- ---- えらぶ札（クリックでも選べる。番号つき）
chipBoxes :: [String] -> [Box]
chipBoxes items = [ (l, 84, w, 28) | (l, w) <- zip (scanl (\a w -> a + w + 8) 30 ws) ws ]
  where ws = [ textW (show i ++ " " ++ s) 14 + 24 | (i, s) <- zip [1 :: Int ..] items ]

drawChips :: [String] -> Int -> Picture       -- 札を左から並べる（sel = 選んでいる番号。0 から）
drawChips items sel = Pictures [ Pictures [ roundA 255 (if i == sel then mori else kami) 14 l t w h, say (show (i + 1) ++ " " ++ s) (l + 12) (t + 19) (if i == sel then kami else ink) 14 L ] | (i, (s, (l, t, w, h))) <- ixs (zip items (chipBoxes items)) ]

chipHit :: [String] -> (Float, Float) -> Maybe Int     -- クリックした札
chipHit items p = listToMaybe [ i | (i, b) <- ixs (chipBoxes items), inBox p b ]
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
-- ---- 点線
dashA :: Float -> Float -> RGB -> Float -> Float -> [(Float, Float)] -> Picture   -- 点線の折れ線（透明度、太さ、色、線の長さ、すき間）
dashA a wt c on off ps = Pictures [ seg a wt c x1 y1 x2 y2 | ((x1, y1), (x2, y2)) <- dashPts [on, off] ps ]

dashPts :: [Float] -> [(Float, Float)] -> [((Float, Float), (Float, Float))]      -- 折れ線を、線・すき間・線・すき間…の長さの並び（偶数個）で切った、線の部分
dashPts pat = go (cycle (zip pat (cycle [True, False])))
  where
    go ((d, on) : ps) (p@(x1, y1) : q@(x2, y2) : rest)
      | l < 1e-4 = go ((d, on) : ps) (p : rest)
      | d < l = let m = (x1 + (x2 - x1) * d / l, y1 + (y2 - y1) * d / l) in [ (p, m) | on ] ++ go ps (m : q : rest)
      | otherwise = [ (p, q) | on ] ++ go ((d - l, on) : ps) (q : rest)
      where l = dist2 p q
    go _ _ = []

dashBox :: Float -> RGB -> Float -> Float -> Float -> Float -> Float -> Float -> Picture     -- 点線の四角
dashBox wt c on off x y w h = dashA 255 wt c on off [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

dashRing :: Float -> RGB -> Float -> Float -> Float -> Picture    -- 点線の輪（直径 d）
dashRing wt c x y d = Pictures [ linePA 255 wt c [ (x + r * cos (t + s * 0.09), y + r * sin (t + s * 0.09)) | s <- [0 .. 3] ] | k <- [0 .. 11 :: Int], let t = i2f k * pi / 6 ]
  where r = d / 2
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
-- ---- 絵の道具：人・ふきだし・矢印のしるし
folk :: Float -> Float -> Float -> RGB -> Int -> Float -> Picture     -- 合成の人（顔はかかない）。(x, y) = 足もと、s = 背の高さ、k = 胸のしるしの形、look = 向き（−1〜1）
folk x y s c k look = Pictures
  [ ell 40 (60, 46, 30) x y (s * 0.42) (s * 0.09), leg (-0.11), leg 0.025
  , roundA 255 c (s * 0.1) (x - s * 0.09) (y - s * 0.68) (s * 0.34) (s * 0.44)
  , ell 255 (236, 208, 178) hx (y - s * 0.82) (s * 0.27) (s * 0.29), polyA 255 (mixCol kuri ink 0.5) (arcPts hx (y - s * 0.85) (s * 0.3) (s * 0.28) pi (2 * pi)), markShape k x (y - s * 0.48) (s * 0.075) kami ]
  where { hx = x + look * s * 0.02; leg a = roundA 255 (mixCol c ink 0.45) (s * 0.03) (x + s * a) (y - s * 0.3) (s * 0.085) (s * 0.3) }

balloon :: Float -> Float -> Float -> Float -> RGB -> Float -> Float -> Picture     -- ふきだし。(tx, ty) = しっぽの先
balloon x y w h c tx ty = Pictures [polyA 255 c [(x + w * 0.36, y + h - 2), (x + w * 0.5, y + h - 2), (tx, ty)], roundA 255 c 12 x y w h]

handMark :: Float -> Float -> Float -> RGB -> Picture              -- 矢印のしるし（先が (x, y)）
handMark x y s c = Pictures [ Color (col c) (Pictures (map (Polygon . map p) [[a, b, d], [a, d, g], [a, g, i], [d, e, f, g]])), lineP 1.6 kami (map p [a, b, d, e, f, g, i, a]) ]
  where { p (u, v) = (x + u * s, y + v * s); a = (0, 0); b = (0, 1); d = (0.26, 0.77); e = (0.45, 1.14); f = (0.61, 1.06); g = (0.43, 0.7); i = (0.76, 0.69) }

arrowTo :: Float -> Float -> Float -> Float -> RGB -> Float -> Picture
arrowTo = arrowA 255

arrowA :: Float -> Float -> Float -> Float -> Float -> RGB -> Float -> Picture      -- 透明度つきの矢印
arrowA al x1 y1 x2 y2 c sw = Pictures [ seg al sw c x1 y1 (x2 - u * s) (y2 - v * s), polyA al c [(x2, y2), (x2 - u * s - v * s * 0.6, y2 - v * s + u * s * 0.6), (x2 - u * s + v * s * 0.6, y2 - v * s - u * s * 0.6)] ]
  where { d = max 0.001 (dist2 (x1, y1) (x2, y2)); u = (x2 - x1) / d; v = (y2 - y1) / d; s = 5 + sw * 2 }

voiceBars :: Float -> Float -> RGB -> Double -> Picture            -- 声のしるし（5 本の棒がゆれる）。t = 時刻
voiceBars x y c t = Pictures [ roundA 255 c 3 (x + i2f k * 12) (y - a / 2) 6 a | k <- [0 .. 4 :: Int], let a = d2f (5 + 9 * abs (sin (t * 7 + i2d k * 1.3))) ]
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
