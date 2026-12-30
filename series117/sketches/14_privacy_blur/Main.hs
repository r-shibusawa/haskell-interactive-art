-- ============================================
-- 14 見せすぎない ─ みんなのことは知りたい、でも 1 人ずつのことは見せたくない。3 つのかくし方で、守りと役立ちの釣り合いを見る。
-- 1 位置を粗くする：ます目のまん中におきかえる。　2 くじで答える：確率 p で本当を、1 − p で逆を答える。全体の割合だけは計算でもどせる。
-- 3 数に雑音をまぜる：人数に、ちょうどよい大きさの雑音を足す。ε（イプシロン）が小さいほど、1 人がいてもいなくても、答えの出方が変わらない。
-- 1〜3 かくし方　← → 守りの強さ　↑↓ 同じことを聞く回数（3）　N 新しいくじ　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Monad (when)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (find, foldl')
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

type P2 = (Double, Double)

ways :: [String]
ways = ["blur the place", "answer by lot", "add noise to the count"]

cells, chances, epss :: [Double]              -- ★ ます目（km）、本当を答える確率、ε
cells = [0.25, 0.5, 1, 2, 4]
chances = [0.55, 0.6, 0.67, 0.75, 0.85, 0.95]
epss = [0.1, 0.2, 0.5, 1, 2]

mapW, mapH, yesR, realN :: Double             -- 町の広さ（km）、本当に「はい」の割合、数えたい人数（植えた値）
mapW = 8
mapH = 6
yesR = 0.3
realN = 27

nHome, nAsk :: Int                            -- 家の数、聞く人数
nHome = 90
nAsk = 400

num :: Double -> String                       -- いらない 0 を書かない
num v = fromMaybe (fmtN v 2) (find (\s -> abs (read s - v) < 1e-9) [ fmtN v d | d <- [0, 1, 2] ])

-- ---- 1 位置
town :: Int -> [P2]
town seed = withSeed seed (mapM one [0 .. nHome - 1])
  where
    one i | i `mod` 9 == 8 = do { x <- rndRange 0.2 (mapW - 0.2); y <- rndRange 0.2 (mapH - 0.2); pure (x, y) }
          | otherwise = let (a, b, s) = if i `mod` 5 < 2 then (2.1, 2.2, 0.62) else if i `mod` 5 < 4 then (5.6, 3.6, 0.8) else (4.1, 1.1, 0.4) in do { u <- randn; v <- randn; pure (clampv (a + s * u) 0.05 (mapW - 0.05), clampv (b + s * v) 0.05 (mapH - 0.05)) }

coarse :: Double -> P2 -> (Int, Int)          -- どのますか
coarse g (x, y) = (floorI (x / g), floorI (y / g))

middle :: Double -> (Int, Int) -> P2          -- ますのまん中 = 見せる位置
middle g (i, j) = ((i2d i + 0.5) * g, (i2d j + 0.5) * g)

crowd :: Double -> [P2] -> Map.Map (Int, Int) Int     -- ますごとの人数
crowd g hs = Map.fromListWith (+) [ (coarse g p, 1) | p <- hs ]

inCell :: Map.Map (Int, Int) Int -> Double -> P2 -> Int
inCell c g p = Map.findWithDefault 0 (coarse g p) c

alone :: [P2] -> Double -> Int                -- 同じますに、自分をふくめて 5 人いない人の数
alone hs g = length (filter ((< 5) . inCell c g) hs) where c = crowd g hs

off :: Double -> P2 -> Double                 -- 本当の位置からのずれ
off g p = let (a, b) = middle g (coarse g p) in sqrt ((fst p - a) ^ (2 :: Int) + (snd p - b) ^ (2 :: Int))

homes :: [P2]
homes = town 1400

alones :: [Int]
alones = map (alone homes) cells

offs :: [Double]
offs = [ meanOf (map (off g) homes) | g <- cells ]

-- ---- 2 くじで答える
askAll :: Int -> Double -> Int -> U.Vector Bool     -- n 人の答え（はじめの 3 割が、本当は「はい」）
askAll n p seed = withSeed seed (fmap (U.imap (\i u -> (u < p) == truly n i)) (rndVec n))

truly :: Int -> Int -> Bool
truly n i = i < jsRound (yesR * i2d n)

heard :: U.Vector Bool -> Double              -- 聞こえた「はい」の割合
heard a = i2d (U.length (U.filter id a)) / i2d (max 1 (U.length a))

undo :: Double -> Double -> Double            -- 「はい」の割合 y から、本当の割合を逆算
undo y p = (y - (1 - p)) / (2 * p - 1)

askEst :: Int -> Double -> Int -> Double
askEst n p seed = undo (heard (askAll n p seed)) p

varAsk :: Int -> Double -> Double             -- 逆算した割合の、くじによるばらつき（分散）
varAsk n p = p * (1 - p) / (i2d n * (2 * p - 1) * (2 * p - 1))

epsOf, belief :: Double -> Double
epsOf p = log (p / (1 - p))                   -- 守りの強さ ε（確率 p で本当、1 − p で逆、の決め方のとき）
belief p = p * yesR / (p * yesR + (1 - p) * (1 - yesR))     -- 「はい」と答えた人が、本当に「はい」である確率

-- ---- 3 雑音（ラプラス分布）
laplace :: Double -> Rand Double
laplace b = fmap (\r -> let u = r - 0.5 in negate b * signum u * log (max 1e-300 (1 - 2 * abs u))) rnd

dens :: Double -> Double -> Double -> Double  -- 分布の高さ
dens m b x = exp (negate (abs (x - m)) / b) / (2 * b)

bell :: Double -> Double -> Double -> Double  -- 正規分布の高さ
bell m s x = exp (-0.5 * (x - m) * (x - m) / (s * s)) / (s * sqrt (2 * pi))

data World = World { way0 :: !Int, levs :: ![Int], times, seed0 :: !Int, poll :: !(U.Vector Bool), noisy :: ![Double], spread :: !(U.Vector Double), clock, since :: !Double, auto :: !Bool }

levOf :: World -> Int -> Int
levOf w k = at' (levs w) k 0

renew :: World -> World
renew w = w { poll = askAll nAsk p (1410 + seed0 w), noisy = ns, spread = sp, since = 0 }
  where
    p = at' chances (levOf w 1) 0.75
    one = fmap (realN +) (laplace (1 / at' epss (levOf w 2) 1))
    (ns, sp) = withSeed (1420 + seed0 w) (do
      a <- replicateR (times w) one
      b <- if way0 w == 1 then pure [ askEst nAsk p (5000 + 311 * seed0 w + k) | k <- [0 .. 299] ] else replicateR 300 (fmap meanOf (replicateR (times w) one))
      pure (a, U.fromList b))

start14 :: World
start14 = renew (World 0 [1, 3, 2] 1 1 U.empty [] U.empty 0 0 True)

main :: IO ()
main = runSketch (sketch "117-14 Not showing too much" start14)
  { skBack = col board
  , skStart = \_ -> printSelfTest selfTest >> pure start14
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "privacy-blur" env (scene env w) >> pure w
      k -> pure (onEvent env ev k w) }

step :: Double -> World -> World
step dt w0 = w1 { since = since w1 + dt }
  where
    t = clock w0 + dt
    k = phase t 10 3
    u = fmod t 10
    l = at' (at' [[0, 1, 2, 3, 4], [0, 1, 3, 4, 5], [0, 2, 3, 3, 4]] k []) (floorI (u / 2)) 0
    tm = if k == 2 && u > 6 && u < 8 then 20 else 1
    w1 | not (auto w0) = w0
       | k /= way0 w0 || l /= levOf w0 k || tm /= times w0 = renew w0 { clock = t, way0 = k, levs = modifyAt k (const l) (levs w0), times = tm }
       | otherwise = w0 { clock = t }

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w
  | Just p <- clickOf env ev = maybe w (\c -> renew m { way0 = c, times = 1 }) (chipHit ways p)
  | otherwise = case k of
      Ch 'a' -> w { auto = not (auto w) }
      Ch 'r' -> start14
      Ch 'n' -> renew m { seed0 = seed0 w + 1 }
      ArrR -> lev 1
      ArrL -> lev (-1)
      ArrU | way0 w == 2 -> renew m { times = min 50 (if times w < 5 then times w + 2 else times w + 5) }
      ArrD | way0 w == 2 -> renew m { times = max 1 (if times w <= 5 then times w - 2 else times w - 5) }
      _ | digitOf k >= 1 && digitOf k <= 3 -> renew m { way0 = digitOf k - 1, times = 1 }
      _ -> w
  where
    m = w { auto = False }
    lev d = renew m { levs = modifyAt (way0 w) (\v -> clampI (v + (if way0 w == 0 then -d else d)) 0 (at' [4, 5, 4] (way0 w) 4)) (levs w) }

scene :: Env -> World -> Picture
scene env w = view env (
  [ boardBg env
  , hudTitle env "Not showing too much" "1-3 how to hide   LEFT protect more   RIGHT more useful   UP DOWN times the same thing is asked (3)   N new lots   A auto   R restart   S save"
  , drawChips ways (way0 w) ]
  ++ (case way0 w of { 0 -> [drawTown w 30 126 wd h, sideA w sx 126 sw h]; 1 -> [drawPoll w 30 126 wd h, sideB w sx 126 sw h]; _ -> [drawCount w 30 126 wd h, sideC w sx 126 sw h] })
  ++ [ note env "Town, people and answers are synthetic. Protecting real data needs experts to design and check.", autoBadge env (auto w), drawSelfTest env ])
  where { (wd, h) = (envW env * 0.58, envH env - 172); (sx, sw) = (wd + 50, envW env - wd - 80) }

drawTown :: World -> Float -> Float -> Float -> Float -> Picture
drawTown w x y wd h = Pictures
  [ sheet x y wd h ("Town map: cells of " ++ num g ++ " km") mori
  , clipBox ox oy (8 * k) (6 * k) 5 (
      boxA 255 (226, 232, 214) ox oy (8 * k) (6 * k)
      : [ polyA 255 (206, 222, 232) [(rx i, ry i 4.6), (rx (i + 1) + 0.4, ry (i + 1) 4.6), (rx (i + 1) + 0.4, ry (i + 1) 5), (rx i, ry i 5)] | i <- [0 .. 23] ]
      ++ [ seg 255 8 kami ox (oy + k * 3) (ox + k * 8) (oy + k * 2.4), seg 255 8 kami (ox + k * 3.8) oy (ox + k * 4.4) (oy + k * 6) ]
      ++ [ if n < 5 then patBoxG 1 a b (gf * k) (gf * k) (226, 150, 130) (246, 224, 214) else boxA 255 (150, 190, 170) a b (gf * k) (gf * k) | ((i, j), n) <- Map.toList c, let { a = ox + i2f i * gf * k; b = oy + i2f j * gf * k } ]
      ++ [ seg 90 1 kuri (ox + i2f i * gf * k) oy (ox + i2f i * gf * k) (oy + 6 * k) | i <- [0 .. floorI (mapW / g)] ] ++ [ seg 90 1 kuri ox (oy + i2f j * gf * k) (ox + 8 * k) (oy + i2f j * gf * k) | j <- [0 .. floorI (mapH / g)] ]
      ++ concat [ [ seg 70 1 kuri a b a2 b2, polyA 150 kuri [(a - 6, b), (a + 6, b), (a, b - 7)], boxA 150 kuri (a - 4.5) b 9 6, dotA 255 (if inCell c g p < 5 then aka else mori) a2 b2 7 ]
                | p <- homes, let { (a, b) = sc p; (a1, b1) = sc (middle g (coarse g p)); a2 = a + (a1 - a) * u; b2 = b + (b1 - b) * u } ]
      ++ concat [ [roundA 225 kami 5 (a - 15) (b - 11) 30 22, say (show n) a (b + 6) (if n < 5 then aka else ink) 15 C] | g >= 0.5, (q, n) <- Map.toList c, let { (mx, my) = middle g q; (a, b) = sc (min mx (mapW - 0.5), min my (mapH - 0.4)) } ])
  , sayFit "house = true place (not shown)    dot = place shown    hatched = cell with fewer than 5" (x + 18) (y + h - 18) ink 14 L (wd - 36) ]
  where
    g = at' cells (levOf w 0) 0.5
    gf = d2f g
    k = min ((wd - 28) / 8) ((h - 96) / 6)
    (ox, oy) = (x + (wd - k * 8) / 2, y + 42)
    c = crowd g homes
    rx i = ox + i2f i / 24 * k * 8
    ry i b = oy + k * (b + 0.5 * sin (i2f (i :: Int) * 0.45))
    sc (a, b) = (ox + k * d2f a, oy + k * d2f b)
    u = d2f (smooth01 (clampv (since w * 0.9 - 0.2) 0 1))

sideA :: World -> Float -> Float -> Float -> Float -> Picture
sideA w x y wd h = Pictures (
  [ sheet x y wd h "When it is blurred more" hima, say "people in cells under 5" (x + 18) (y + 58) badc 14 L, say "shift from true place" (x + 18 + wd / 2) (y + 58) (mixCol sora ink 0.3) 14 L ]
  ++ concat [ [ roundA 110 hima 5 (x + 10) (yy - 4) (wd - 20) 42 | i == levOf w 0 ]
              ++ [ say (num g ++ " km") (x + 18) (yy + 11) ink 14 L, patBox 1 (x + 18) (yy + 17) (max 2 wa) 13 aka, say (show a) (x + 26 + wa) (yy + 29) ink 14 L, patBox 3 (x + 18 + wd / 2) (yy + 17) (max 2 wo) 13 sora, say (fmtN o 2 ++ " km") (x + 26 + wd / 2 + wo) (yy + 29) ink 14 L ]
            | (i, (g, a, o)) <- ixs (zip3 cells alones offs), let { yy = y + 78 + i2f i * 46; wa = wd * 0.34 * i2f a / i2f nHome; wo = wd * 0.26 * d2f (o / 1.7) } ]
  ++ [ sayBox "Larger cells hide you among more people. But \"where is the nearest bus stop?\" becomes hard to answer." (x + 18) (y + 340) (wd - 36) ink
     , sayBox "Even blurred, a record of every day's moves can reveal who it is. A house standing alone is also hard to protect." (x + 18) (y + 422) (wd - 36) badc, say "The line \"5 people\" is this sketch's own." (x + 18) (y + h - 24) dimc 14 L ])

drawPoll :: World -> Float -> Float -> Float -> Float -> Picture     -- 400 人のくじ
drawPoll w x y wd h = Pictures (
  sheet x y wd h ("\"Ever put out waste without sorting it?\" asked to " ++ show nAsk ++ " people") coral
  : concat [ [ roundA 150 hima 3 (cx - cw * 0.42) (cy - rh * 0.44) (cw * 0.84) (rh * 0.88) | a /= truly nAsk i ] ++ [ if a then dotA 255 coral cx cy (rh * 0.56) else ringO 1.6 (rh * 0.5) dimc cx cy ]
           | (i, a) <- zip [0 ..] (U.toList (poll w)), let j = (i * 149) `mod` nAsk, j < upTo, let { cx = x + 20 + (i2f (j `mod` 25) + 0.5) * cw; cy = y + 54 + (i2f (j `div` 25) + 0.5) * rh } ]
  ++ [ dotA 255 coral (x + 28) (yy - 5) 12, say "yes" (x + 40) yy ink 14 L, ringO 1.6 11 dimc (x + 94) (yy - 5), say "no" (x + 106) yy ink 14 L, roundA 170 hima 3 (x + 164) (yy - 13) 16 16, say "the lot made them say the opposite (the asker cannot tell)" (x + 188) yy ink 14 L ]
  ++ concat [ [say s (x + 20) (y0 + 14) ink 14 L, patBox k (x + 200) y0 (max 2 bw) 18 c, say (fmtN (v * 100) 1 ++ " %") (x + 208 + bw) (y0 + 14) ink 14 L]
            | (i, (s, v, c, k)) <- ixs [("\"yes\" that was heard", got, coral, 1), ("share worked back", undo got p, mori, 0), ("true share (planted)", yesR, kuri, 3)], let { y0 = yy + 18 + i2f i * 27; bw = (wd - 290) * d2f (clampv v 0 1) }, y0 <= y + h - 20 ])
  where
    p = at' chances (levOf w 1) 0.75
    got = heard (poll w)
    cw = (wd - 40) / 25
    rh = min cw ((h - 200) / 16)
    upTo = min nAsk (floorI (since w * 260))
    yy = y + 54 + 16 * rh + 26

sideB :: World -> Float -> Float -> Float -> Float -> Picture
sideB w x y wd h = Pictures
  [ sheet x y wd h ("Chance of the true answer p = " ++ num p) hima, say ("epsilon = ln(p / (1 - p)) = " ++ fmtN (epsOf p) 2) (x + 18) (y + 64) aka 19 L
  , say ("Of those who said \"yes\", truly \"yes\": " ++ fmtN (belief p * 100) 0 ++ " %") (x + 18) (y + 96) ink 14 L, say ("(before asking anything: " ++ fmtN (yesR * 100) 0 ++ " %)") (x + 18) (y + 118) dimc 14 L
  , hist (x + 44) (y + 158) (wd - 66) (h * 0.3) (U.map (* 100) (spread w)) (yesR * 100) (-10) 70 "share worked back (%), 300 repeats" (bell (yesR * 100) (sd * 100)), say ("spread (standard deviation)   " ++ fmtN (sd * 100) 1 ++ " %") (x + 18) yy ink 15 L
  , sayBox (if p < 0.62 then "Strong protection. But 400 people are too few for a clear share: you must ask far more." else if p < 0.8 then "No single answer can be relied on, yet the overall share is roughly known." else "The share is clear. In exchange, nearly every single answer is known to be true as well.") (x + 18) (yy + 32) (wd - 36) ink
  , sayBox "At p = 0.5 protection is perfect, but nothing can be worked back." (x + 18) (y + h - 40) (wd - 36) dimc ]
  where { p = at' chances (levOf w 1) 0.75; sd = sqrt (varAsk nAsk p); yy = y + 158 + h * 0.3 + 66 }

-- 300 回のやり直しの分布（棒）と、式（線）
hist :: Float -> Float -> Float -> Float -> U.Vector Double -> Double -> Double -> Double -> String -> (Double -> Double) -> Picture
hist x y wd h vals mid lo hi name f = Pictures (
  plotAxes g name "" [lo, (lo + hi) / 2, hi] []
  : [ boxA 255 (mixCol mori kami 0.35) (x + i2f i * wd / 40 + 1) (y + h - q) (wd / 40 - 2) q | (i, v) <- ixs c, v > 0, let q = d2f (clampv (v / n / bw / top) 0 1) * h ]
  ++ [ drawCurve g aka 2.5 [ (v, f v / top) | i <- [0 .. 120 :: Int], let v = lo + (hi - lo) * i2d i / 120 ], seg 255 1.5 ink (gX g mid) y (gX g mid) (y + h) ])
  where
    g = G x y wd h lo hi 0 1
    bw = (hi - lo) / 40
    n = i2d (max 1 (U.length vals))
    c = U.toList (U.accum (+) (U.replicate 40 (0 :: Double)) [ (i, 1) | v <- U.toList vals, let i = floorI ((v - lo) / bw), i >= 0, i < 40 ])
    top = max 1e-9 (max (f mid) (maxOf c / n / bw) * 1.12)

drawCount :: World -> Float -> Float -> Float -> Float -> Picture    -- 「窓口に来た人」の数と、雑音つきの看板
drawCount w x y wd h = Pictures (
  [ sheet x y wd h "\"How many people came to the advice desk this morning?\"" sora
  , clipBox (x + 14) (y + 42) (wd - 28) (h * 0.44) 6 (
      [ boxA 255 (222, 230, 226) x y wd h, boxA 255 (214, 200, 176) x ground wd h, roundA 255 kuri 5 (x + wd - 150) (ground - 120) 110 126, roundA 255 kami 4 (x + wd - 140) (ground - 110) 90 50, say "advice" (x + wd - 95) (ground - 79) ink 18 C ]
      ++ [ folk (x + 44 + i2f (i `mod` 9) * (wd - 230) / 9 + i2f ((i `div` 9) `mod` 2) * 14) (ground - 22 + i2f (i `div` 9) * 34) 74 (mixCol (at' [coral, mori, sora, hima, kuri] (i `mod` 5) ink) kami (if i == 13 then 0 else 0.35)) (i `mod` 5) 0 | i <- [0 .. 26 :: Int] ])
  , say ("true count " ++ num realN ++ " (not shown)") (x + 20) yy dimc 14 L, say ("count announced" ++ (if times w > 1 then " (mean of " ++ show (times w) ++ ")" else "")) (x + wd * 0.4) yy ink 14 L, say (fmtN (meanOf (noisy w)) 1) (x + wd - 24) (yy + 4) aka 30 R
  , plotAxes g "count announced" "" [15, 20, 27, 35, 40] [], drawCurve g coral 4 [ (v, dens realN b v) | v <- xs ], drawCurve g sora 2.5 [ (v, dens (realN - 1) b v) | v <- xs ]
  , say "when 27 came" (gx g + gw g - 12) (gy g + 20) (mixCol coral ink 0.35) 14 R, say "when one stayed away: 26" (gx g + gw g - 12) (gy g + 40) (mixCol sora ink 0.3) 14 R ]
  ++ [ markShape 2 (gX g v) (gy g + gh g - 7) 6 ink | v <- noisy w, v > 11, v < 43 ])
  where
    b = 1 / at' epss (levOf w 2) 1
    ground = y + h * 0.4
    yy = y + 42 + h * 0.44 + 34
    g = G (x + 26) (yy + 34) (wd - 52) (y + h - yy - 88) 12 42 0 (0.58 / b)
    xs = [ 12 + i2d i / 8 | i <- [0 .. 240 :: Int] ]

sideC :: World -> Float -> Float -> Float -> Float -> Picture
sideC w x y wd h = Pictures (
  [ sheet x y wd h "How big the noise is" hima, say ("epsilon of one answer = " ++ num e) (x + 18) (y + 64) aka 19 L, say ("Curve heights differ by at most " ++ fmtN (exp e) 2 ++ " times") (x + 18) (y + 96) ink 14 L
  , say "(e to the epsilon: smaller hides one person better)" (x + 18) (y + 118) dimc 14 L, hist (x + 44) (y + 144) (wd - 66) (h * 0.24) (spread w) realN 12 42 "count announced (300 repeats)" f ]
  ++ concat [ [say a (x + 18) (yy + i2f i * 30) dimc 14 L, say b (x + wd - 18) (yy + i2f i * 30) c 17 R] | (i, (a, b, c)) <- ixs [("times asked (UP DOWN)", show (times w), ink), ("size of the error (std. dev.)", fmtN sd 1, ink), ("total epsilon leaked", fmtN tot 1, if tot > 2 then badc else okc)] ]
  ++ [ sayBox (if times w > 1 then "Ask many times and average, and the noise fades. Protection weakens by the same number of answers. So decide the total allowed first." else "The smaller the group, the larger the share of noise, and the less useful the count.") (x + 18) (yy + 100) (wd - 36) ink ])
  where
    e = at' epss (levOf w 2) 1
    n = i2d (times w)
    tot = e * n
    sd = sqrt 2 / e / sqrt n
    yy = y + 144 + h * 0.24 + 68
    f | times w > 4 = bell realN sd
      | times w == 1 = dens realN (1 / e)
      | otherwise = const 0

-- ---------- やってみよう ----------
-- 1. 5 人いないますの人を 1 人まで減らすには、何 km のますが要る？ 残る 1 人は、どこにいる？
-- 2. p = 0.6 で、もどした割合のばらつきを p = 0.75 と同じにするには、何人に聞けばよい？
-- 3. 雑音つきの数を何十回も聞くと、何が起きる？
-- 4. ★ yesR を 0.02 にすると、くじで答える方法は、まだ役に立つ？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("ますに分けても、人数の合計は同じ", and [ sum (Map.elems (crowd g homes)) == nHome | g <- cells ])
  , ("ますを 2 倍に広げると、どの人のますの人数も減らない。5 人いないますの人は減るだけ", and [ all (\p -> inCell (crowd b homes) b p >= inCell (crowd a homes) a p) homes && alone homes b <= alone homes a | (a, b) <- zip cells (drop 1 cells) ])
  , ("見せる位置のずれは、ますの対角線の半分まで", and [ off g p <= g / sqrt 2 + 1e-9 | g <- cells, p <- homes ])
  , ("くじ：もどした割合の平均は、本当の割合と合う（かたよらない）", and [ abs (meanOf e - yesR) <= 4 * sqrt (v / 1500) | (e, v) <- polls ] && near (undo (0.75 * 0.3 + 0.25 * 0.7) 0.75) 0.3 1e-12)
  , ("くじ：ばらつきは p(1 − p) ÷ (n(2p − 1)²) と合う", and [ abs (varOf e / v - 1) <= 0.15 | (e, v) <- polls ])
  , ("くじ：どちらの答えでも、出やすさの比は e の ε 乗まで。ε = ln(p ÷ (1 − p))", and [ near (exp (epsOf p)) (max (p / (1 - p)) ((1 - p) / p)) 1e-9 && near (belief p / (1 - belief p)) (exp (epsOf p) * yesR / (1 - yesR)) 1e-9 | p <- chances ])
  , ("雑音：1 人いてもいなくても、出やすさの比は e の ε 乗まで", and [ max r (1 / r) <= exp e * (1 + 1e-9) | (e, r) <- ratios ] && or [ near r (exp e) 1e-9 | (e, r) <- ratios ])
  , ("雑音：平均 0、分散 2 ÷ ε²。16 回の平均では、ばらつきが 4 分の 1（守りは 16 回ぶん弱くなる）", abs (meanOf ls) < 0.1 && abs (varOf ls / 8 - 1) < 0.08 && abs (varOf ms * 16 / 8 - 1) < 0.12) ]
  where
    polls = [ ([ askEst 200 p (9000 + k) | k <- [0 .. 1499] ], varAsk 200 p) | p <- [0.6, 0.75, 0.95] ]
    ratios = [ (e, dens 27 (1 / e) x / dens 26 (1 / e) x) | e <- epss, i <- [0 .. 119 :: Int], let x = i2d i / 2 ]
    (ls, ms) = withSeed 14 (do { a <- replicateR 20000 (laplace 2); b <- replicateR 3000 (fmap meanOf (replicateR 16 (laplace 2))); pure (a, b) })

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
