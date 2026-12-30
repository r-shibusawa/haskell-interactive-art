-- ============================================
-- 12 だれの番？ ─ 5 人の話し合い。話したくなる回数、1 回の長さ、口をひらく速さは、人によってちがう（この教材で決めた模型）。
-- 早い者勝ちだと、速い人ばかりが話しやすい。順番に回す、手をあげた順、話した時間が少ない人から、と決め方を変えてくらべる。
-- 話した時間の片寄りは、ジニ係数ではかる。全員同じなら 0、1 人だけが話すと (n − 1) ÷ n。5 人なら 0.8。
-- 1〜4 決め方　↑↓ 1 回の長さの上限　← → 時間の速さ　SPACE 自分が手をあげる・話し終える　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Monad (when)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sort)
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

ways, names :: [String]
ways = ["fastest first", "in turn", "order of hands", "least talk first"]
names = ["Hana", "Sora", "Umi", "Mori", "Tsuki"]

colP :: Int -> RGB
colP i = at' [coral, sora, mori, hima, kuri] i ink

patP :: Int -> Int
patP i = at' [0, 1, 3, 4, 2] i 0

data Folk = Folk { rateF, longF, fastF :: !(U.Vector Double) }     -- 話したくなる割合（1 秒あたり）、1 回の長さの平均（秒）、口をひらく速さ

folk5, same5 :: Folk
folk5 = Folk (U.fromList [0.10, 0.07, 0.05, 0.035, 0.02]) (U.fromList [22, 17, 13, 10, 8]) (U.fromList [6, 3, 2, 1, 0.6])     -- ★ 5 人のちがい
same5 = Folk (U.replicate 5 0.05) (U.replicate 5 14) (U.replicate 5 1)                                                         -- 5 人が同じ場合

dtS :: Double                                 -- 刻み（秒）
dtS = 0.1

caps :: [Double]                              -- 1 回の長さの上限（0 = なし）
caps = [0, 30, 15, 8]

capOf :: Int -> Double
capOf i = at' caps i 0

-- ---- 合成の話し合い（刻み 0.1 秒）
data Sim = Sim
  { sWay :: !Int, sCap :: !Double, sWho :: !Folk, sRng :: !Rng, sT :: !Double, sOn :: !Int, sLeft, sGap :: !Double, sTurn :: !Int, want, talk :: !(U.Vector Double)
  , waitS :: !Double, waitN :: !Int, quiet :: !Double, logS :: ![(Int, Double, Double)] }     -- logS は新しい順（だれが、いつから、いつまで）

makeSim :: Int -> Double -> Folk -> Int -> Sim
makeSim way cap who seed = Sim way cap who (rngOf seed) 0 (-1) 0 0 0 (U.replicate 5 (-1)) (U.replicate 5 0) 0 0 0 []

choose :: Sim -> Rand Int                     -- 次の人。だれも話したくなければ −1、順番の人が話したくなければ −2
choose s
  | sWay s == 1 = pure (if want s U.! sTurn s >= 0 then sTurn s else -2)
  | null c = pure (-1)
  | sWay s == 0 = fmap (\u -> go (u * sumOf (map f c)) c) rnd
  | otherwise = pure (at' c (argMin (map (if sWay s == 2 then (want s U.!) else (talk s U.!)) c)) 0)
  where
    c = [ i | i <- [0 .. 4], want s U.! i >= 0 ]
    f i = fastF (sWho s) U.! i
    go u l = case l of { [] -> -1; [i] -> i; (i : r) -> let v = u - f i in if v < 0 then i else go v r }

tick :: Sim -> Sim
tick s0
  | sOn s >= 0 = let { l = sLeft s - dtS; q = s { talk = add (sOn s) (talk s), logS = case logS s of { ((i, a, _) : r) -> (i, a, t) : r; r -> r }, sLeft = l } } in if l <= 1e-9 then q { sOn = -1, sGap = 0.6 } else q
  | sGap s - dtS > 1e-9 = s { quiet = quiet s + dtS, sGap = sGap s - dtS }
  | otherwise = next (s { quiet = quiet s + dtS, sGap = sGap s - dtS })
  where
    t = sT s0 + dtS
    (us, g) = runRand (rndVec 5) (sRng s0)
    wants = U.izipWith (\i u w -> if u < rateF (sWho s0) U.! i * dtS && w < 0 && sOn s0 /= i then t else w) us (want s0)
    s = s0 { sT = t, sRng = g, want = wants }
    add i = U.imap (\j v -> if j == i then v + dtS else v)
    next q =
      let { (i, g1) = runRand (choose q) (sRng q); q1 = q { sRng = g1, sTurn = if sWay q == 1 then (sTurn q + 1) `mod` 5 else sTurn q } }
      in if i == -2 then q1 { sGap = 1 } else if i < 0 then q1 else
         let { (u, g2) = runRand rnd g1; len = longF (sWho q) U.! i * (0.4 + 1.2 * u) }
         in q1 { sRng = g2, sOn = i, waitS = waitS q + (t - want q U.! i), waitN = waitN q + 1, want = want q U.// [(i, -1)], sLeft = if sCap q > 0 then min (sCap q) len else len, logS = take 60 ((i, t, t) : logS q) }

gini :: [Double] -> Double                    -- 全部の 2 人組の差の平均 ÷ (2 × 平均)
gini v = if m <= 0 then 0 else sumOf [ abs (a - b) | a <- v, b <- v ] / (2 * i2d (length v) * m) where m = sumOf v

lorenz :: [Double] -> [Double]                -- 話した時間の少ない人から足していった割合
lorenz v = scanl (\c x -> c + x) 0 (map (/ t) a) where { a = sort v; t = let q = sumOf a in if q > 0 then q else 1 }

type Score = (Double, Double, Double)         -- 片寄り、だれも話さない割合、話すまで待つ秒

trial :: Int -> Double -> Folk -> Int -> Int -> Score        -- 話し合い 1 回
trial way cap who mins k = go (mins * 600) (makeSim way cap who (31 + k * 17))
  where go n !s = if n <= 0 then (gini (U.toList (talk s)), quiet s / sT s, if waitN s > 0 then waitS s / i2d (waitN s) else 0) else go (n - 1 :: Int) (tick s)

meanS :: [Score] -> Score
meanS q = (meanOf [ a | (a, _, _) <- q ], meanOf [ a | (_, a, _) <- q ], meanOf [ a | (_, _, a) <- q ])

batch :: Int -> Double -> Folk -> Int -> Int -> Score
batch way cap who seeds mins = meanS [ trial way cap who mins k | k <- [0 .. seeds - 1] ]

data World = World { way0, cap0, speed :: !Int, sim :: !Sim, acc, clock :: !Double, bars, part :: ![Score], auto :: !Bool }

renew :: World -> World
renew w = w { sim = makeSim (way0 w) (capOf (cap0 w)) folk5 1200, acc = 0 }

start12 :: World
start12 = renew (World 0 0 12 (makeSim 0 0 folk5 1) 0 0 [] [] True)

main :: IO ()
main = runSketch (sketch "117-12 Whose turn?" start12)
  { skBack = col board
  , skStart = \_ -> printSelfTest selfTest >> pure start12
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "floor-control" env (scene env w) >> pure w
      k -> pure (onEvent env ev k w) }

step :: Double -> World -> World
step dt w0 = more (go (400 :: Int) w1 { acc = acc w1 + dt * i2d (speed w1) })
  where
    t = clock w0 + dt
    k = phase t 8 4
    w1 | not (auto w0) = w0
       | k /= way0 w0 = renew w0 { clock = t, way0 = k }
       | otherwise = w0 { clock = t }
    go n w = if acc w < dtS || n <= 0 then w else go (n - 1) w { acc = acc w - dtS, sim = tick (sim w) }
    more w | length (bars w) >= 4 = w                         -- くらべる表は、1 コマに 1 回ずつ試して作る（15 分 × 2 回で 1 行）
           | length q == 2 = w { bars = bars w ++ [meanS q], part = [] }
           | otherwise = w { part = q }
      where { r@(a, b, c) = trial (length (bars w)) (capOf (cap0 w)) folk5 15 (length (part w)); q = a `seq` b `seq` c `seq` (part w ++ [r]) }

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w
  | Just p <- clickOf env ev = maybe w (\c -> renew m { way0 = c }) (chipHit ways p)
  | otherwise = case k of
      Ch 'a' -> w { auto = not (auto w) }
      Ch 'r' -> renew w { way0 = 0, speed = 12, clock = 0, auto = True, cap0 = 0, bars = if cap0 w == 0 then bars w else [], part = if cap0 w == 0 then part w else [] }
      ArrU -> setCap (min 3 (cap0 w + 1))
      ArrD -> setCap (max 0 (cap0 w - 1))
      ArrR -> m { speed = min 48 (speed w * 2) }
      ArrL -> m { speed = max 3 (speed w `div` 2) }
      Spc -> m { sim = if sOn s == 0 then s { sLeft = 0 } else s { want = want s U.// [(0, if want s U.! 0 < 0 then sT s else -1)] } }
      _ | digitOf k >= 1 && digitOf k <= 4 -> renew m { way0 = digitOf k - 1 }
      _ -> w
  where
    m = w { auto = False }
    s = sim w
    setCap c = renew (if c == cap0 w then m else m { cap0 = c, bars = [], part = [] })

scene :: Env -> World -> Picture
scene env w = view env
  [ boardBg env
  , hudTitle env "Whose turn?" "1-4 rule   UP DOWN limit of one turn   LEFT RIGHT speed of time   SPACE you (Hana) raise a hand / stop talking   A auto   R restart   S save"
  , drawChips ways (way0 w), drawTable env w 30 126 wd h, drawFair w (wd + 50) 126 (envW env - wd - 80) h
  , note env "The five are synthetic. Equal time is not always best: it depends on what the meeting is for.", autoBadge env (auto w), drawSelfTest env ]
  where (wd, h) = (envW env * 0.56, envH env - 172)

drawTable :: Env -> World -> Float -> Float -> Float -> Float -> Picture     -- 部屋と、丸い机
drawTable env w x y wd h = Pictures (
  [ sheet x y wd h ("Discussion   " ++ show (tI `div` 60) ++ " min " ++ show (tI `mod` 60) ++ " s   (" ++ show (speed w) ++ " x speed)") mori
  , clipBox (x + 12) (y + 40) (wd - 24) (h1 - 40) 6 (
      [ boxA 255 (238, 228, 208) x y wd h1, boxA 255 (222, 206, 178) x (y + h1 * 0.5) wd h1, roundA 255 (214, 226, 232) 5 (cx - 120) (y + 60) 240 84, boxA 255 kami (cx - 3) (y + 60) 6 84, boxA 255 kami (cx - 120) (y + 100) 240 5 ]
      ++ concatMap who [0, 1, 4]
      ++ [ ell 50 (60, 46, 30) cx (cy + 42) (wd * 0.5) (h1 * 0.27), ell 255 (mixCol kuri kami 0.2) cx (cy + 32) (wd * 0.5) (h1 * 0.26), ell 255 (mixCol kuri kami 0.36) cx (cy + 28) (wd * 0.46) (h1 * 0.23) ]
      ++ [ markEdge 3 (cx + wd * 0.17 * cos a) (cy + 28 + h1 * 0.08 * sin a) 13 hima ink | sWay s == 1, let a = ang (if sOn s >= 0 then sOn s else sTurn s) ]
      ++ concatMap who [2, 3]
      ++ concat [ [roundA 255 kami 5 (px - 32) (py + 16) 64 22, say n px (py + 32) (if sOn s == i then aka else ink) 14 C] | (i, n) <- ixs names, let (px, py) = at2 i ])
  , say "Who talked (last 4 minutes)" (x + 18) (ty - 10) ink 14 L ]
  ++ concat [ say n (x + 18) (yy + hh - 3) dimc 14 L : roundA 255 (240, 234, 222) 2 (x + 62) yy tw hh
              : [ patBox (patP i) (x + 62 + u * tw) yy (max 1.5 ((v - u) * tw)) hh (colP i) | (j, a, b) <- logS s, j == i, b > t0, let { u = max 0 (d2f ((a - t0) / 240)); v = d2f ((b - t0) / 240) } ]
            | (i, n) <- ixs names, let yy = ty + 4 + i2f i * (h - h1 - 62) / 5 ])
  where
    s = sim w
    tI = floorI (sT s)
    h1 = h * 0.72
    (cx, cy) = (x + wd / 2, y + h1 * 0.62)
    (ty, tw, hh) = (y + h1 + 34, wd - 90, (h - h1 - 62) / 5 - 3)
    t0 = max 0 (sT s - 240)
    ang i = -pi / 2 + i2f i * 2 * pi / 5 :: Float
    at2 i = (cx + wd * 0.34 * cos (ang i), cy + h1 * 0.2 * sin (ang i) + 34)
    sz = h1 * 0.36
    skin = (236, 208, 178)
    who i =
      let { (px, py) = at2 i; on = sOn s == i; bx = px + (if i == 1 || i == 2 then -104 else 18); by = py - sz - 26 }
      in folk px (py + 12) sz (colP i) i 0
         : (if want s U.! i >= 0 && not on then [capSeg 255 (sz * 0.07) skin (px + sz * 0.16) (py - sz * 0.5) (px + sz * 0.27) (py - sz * 0.95), dotA 255 skin (px + sz * 0.27) (py - sz * 0.98) (sz * 0.12)] else [])
         ++ (if on then [balloon bx by 88 36 kami px (py - sz * 0.86), voiceBars (bx + 17) (by + 18) (colP i) (nowS env)] else [])

drawFair :: World -> Float -> Float -> Float -> Float -> Picture
drawFair w x y wd h = Pictures (
  sheet x y wd h1 "Share of the talking time" coral
  : concat [ [markShape i (x + 26) (yy + 9) 7 (colP i), say n (x + 40) (yy + 14) ink 14 L, patBox (patP i) (x + 88) yy (max 2 bw) 18 (colP i), say (fmtN (100 * v / tt) 0 ++ " %") (x + 94 + bw) (yy + 14) ink 14 L] | (i, (n, v)) <- ixs (zip names tl), let { yy = y + 44 + i2f i * 27; bw = (wd * 0.52 - 110) * d2f (v / tt / 0.8) } ]
  ++ [ roundA 255 (250, 246, 237) 4 (gx g) (gy g) (gw g) (gh g), polyA 90 coral pts, seg 255 1.5 ink (gX g 0) (gY g 0) (gX g 1) (gY g 1), lineP 3 aka pts
     , say "people (least first)" (gx g + gw g) (gy g + gh g + 18) dimc 14 R, say "sum of shares" (gx g) (gy g - 7) dimc 14 L
     , say "Gini index" (x + 18) (y + h1 - 78) dimc 14 L, say (fmtN (gini tl) 2) (x + 18) (y + h1 - 40) aka 34 L
     , sayBox "0 = all the same, 0.8 = only one talks. It is set by the gap between the curve and the straight line." (x + 112) (y + h1 - 72) (wd - 130) dimc
     , sheet x yy0 wd h2 ("Compare the rules (2 x 15 min, turn limit " ++ (if capOf (cap0 w) > 0 then fmtN (capOf (cap0 w)) 0 ++ " s" else "none") ++ ")") hima ]
  ++ [ say q (x + 136 + (i2f i + 0.5) * cw) (yy0 + 52) dimc 14 C | (i, q) <- ixs ["unfair (Gini)", "silence", "wait to talk"] ]
  ++ concat [ [ roundA 110 hima 5 (x + 10) y0 (wd - 20) 38 | k == way0 w ] ++ [ say n (x + 18) (y0 + 24) (if k == way0 w then aka else ink) 14 L ]
              ++ concat [ [patBox p bx (y0 + 22) (max 2 ((cw - 14) * d2f (clampv v 0 1))) 10 c, say q bx (y0 + 16) ink 14 L] | (i, (v, q, p, c)) <- ixs [(a / 0.5, fmtN a 2, 1, coral), (b / 0.4, fmtN (b * 100) 0 ++ " %", 2, kuri), (d / 90, fmtN d 0 ++ " s", 3, sora)], let bx = x + 144 + i2f i * cw ]
            | (k, (n, (a, b, d))) <- ixs (zip ways (bars w)), let y0 = yy0 + 64 + i2f k * 42 ]
  ++ [ sayBox (at' ["Fast people speak first. Those who wait can wait forever.", "Everyone gets a turn. Even when the next person has nothing to say, asking takes time.", "Whoever raised a hand first. People who raise it often talk a lot.", "Whoever has talked least goes first. In exchange, frequent talkers wait long."] (way0 w) "") (x + 18) (yy0 + 256) (wd - 34) ink ])
  where
    s = sim w
    h1 = h * 0.47
    h2 = h - h1 - 16
    tl = U.toList (talk s)
    tt = let q = sumOf tl in if q > 0 then q else 1
    g = G (x + wd * 0.66) (y + 50) (wd * 0.3) (min (wd * 0.3) (h1 * 0.42)) 0 1 0 1
    pts = [ (gX g (i2d i / 5), gY g v) | (i, v) <- ixs (lorenz tl) ]
    yy0 = y + h1 + 16
    cw = (wd - 148) / 3

-- ---------- やってみよう ----------
-- 1. 上限を 8 秒にすると、早い者勝ちの片寄りはどう変わる？
-- 2. 「least talk first」で、いちばん困るのはだれ？
-- 3. 片寄りが 0 に近い話し合いは、よい話し合い？ 手をあげない人の声は、どう拾う？
-- 4. ★ folk5 の口をひらく速さを全部 1 にすると、早い者勝ちは、手をあげた順と同じになる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("全員同じならジニ係数は 0、1 人だけなら (n − 1) ÷ n", near (gini [3, 3, 3, 3, 3]) 0 1e-12 && and [ near (gini (7 : replicate (n - 1) 0)) (i2d (n - 1) / i2d n) 1e-12 | n <- [2, 3, 5, 9] ])
  , ("ジニ係数 = 1 − 2 × (曲線の下の広さ)。人を入れかえても、全部を 3 倍しても同じ", and [ near q (1 - 2 * sumOf (zipWith (\a b -> (a + b) / 10) l (drop 1 l))) 1e-9 && near (gini (map (* 3) v)) q 1e-9 && near (gini (reverse v)) q 1e-9 | v <- withSeed 12 (replicateR 40 (replicateR 5 (fmap (* 10) rnd))), let { q = gini v; l = lorenz v } ])
  , ("早い者勝ちが、いちばん片寄る。「少ない人から」が、いちばん片寄らない", and [ gi bs 0 > gi bs k | k <- [1, 2, 3] ] && and [ gi bs 3 < gi bs k | k <- [0, 1, 2] ])
  , ("5 人が同じなら、どの決め方でも片寄りは小さい", and [ gi ss k < 0.15 | k <- [0 .. 3] ] && gi ss 0 < gi bs 0 / 2)
  , ("順番に回すと、だれも話さない時間が、ほかの決め方より長い", and [ si 1 > si k | k <- [0, 2, 3] ])
  , ("同時に話すのは 1 人だけ。話した時間 + 静かな時間 = 全体", ok1 && near (total long1 + quiet long1) (sT long1) 1e-6)
  , ("1 回の長さは、上限をこえない", and [ b - a <= 15 + 2 * dtS | (_, a, b) <- logS long1 ] && or [ b - a > 14 | (_, a, b) <- logS long1 ])
  , ("上限を 8 秒にすると、早い者勝ちの片寄りは小さくなる", (let (a, _, _) = batch 0 8 folk5 4 20 in a) < gi bs 0) ]
  where
    bs = [ batch k 0 folk5 4 20 | k <- [0 .. 3] ]
    ss = [ batch k 0 same5 4 20 | k <- [0 .. 3] ]
    gi l k = (\(a, _, _) -> a) (at' l k (0, 0, 0))
    si k = (\(_, a, _) -> a) (at' bs k (0, 0, 0))
    total s = sumOf (U.toList (talk s))
    (long1, ok1) = foldl' (\(s, ok) _ -> let { s' = tick s; ok' = ok && total s' - total s <= dtS + 1e-9 } in s' `seq` ok' `seq` (s', ok')) (makeSim 0 15 folk5 5, True) [1 .. 9000 :: Int]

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
-- ---- グラフの道具：左上 (gx, gy)、幅 gw、高さ gh、x の範囲 gx0〜gx1、y の範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX, gY :: G -> Double -> Float
gX g v = gx g + d2f (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g
gY g v = gy g + gh g - d2f (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture   -- 枠、目盛り、横と縦の名前
plotAxes g xl yl xt yt = Pictures (
  [ roundA 255 (250, 246, 237) 6 (gx g) (gy g) (gw g) (gh g), frameR 1 linec 6 (gx g) (gy g) (gw g) (gh g) ]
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
