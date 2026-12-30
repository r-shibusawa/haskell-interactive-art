-- ============================================
-- 04 「80 % 自信」は本当か ─ 葉っぱの名前を当てるしくみ。「80 %」と言った葉を集めて、本当に 80 % 当たっていれば、その自信はちょうどよい。
-- びん = 自信の大きさごとに集めた葉。青 = 当たり、だいだい = 外れ。黒い線（口にした自信の平均）と青の高さがそろえば合格。そのずれを葉の数で平均したものが、期待較正誤差（ECE）。
-- 直し方：しくみの中の点数を温度 T で割ってから、確からしさに直す。1 番に選ぶ名前は変わらないので、当たる割合もそのまま。自信の大きさだけが変わる（このしくみは、点数を 2.2 倍におおげさにしてある）。
-- ← → 温度 T（ドラッグでも）　F ちょうどよい T をさがす　1〜3 自信の見せ方　N 別の葉　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Exception (evaluate)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (find, foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32, Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

leafNames :: [String]
leafNames = ["maple", "ginkgo", "cherry", "pine"]     -- ★ 葉の名前（モミジ・イチョウ・サクラ・マツ）

boast, own :: Double
boast = 2.2                                   -- ★ おおげさの強さ（植えた答え）
own = 0.62                                    -- ★ 合成の人が自分で当てる割合（この教材で決めた模型）

many :: Int
many = 2000                                   -- ★ 葉の数

shows' :: [String]
shows' = ["as a number", "as one of 3 words", "not shown"]

data Four = Four !Double !Double !Double !Double        -- 4 つの名前の数
data Leaf = Leaf { score :: !Four, answer :: !Int }
data Said = Said { conf :: !Double, hit :: !Bool, said :: !Int }          -- 1 枚への答え：自信、当たり？、言った名前
data Jar = Jar { jN :: !Int, jConf, jHit :: !Double }                     -- びん：枚数、自信の合計、当たりの数
data Judge = Judge { list :: !(V.Vector Said), jars :: ![Jar], ece, acc :: !Double }

data World = World { auto :: !Bool, heat :: !Double, way, seedN :: !Int, clock, face :: !Double, held :: !Bool, pool :: !(V.Vector Leaf), bestT :: !Double, now :: !Judge, nllNow :: !Double, teamRaw, teamFit :: ![Double] }

start04 :: World
start04 = pickLeaves (World True 1 0 1 0 0 False V.empty 1 (Judge V.empty [] 0 0) 0 [] [])

pickLeaves :: World -> World                  -- 新しい葉を集めて、ちょうどよい T もさがしておく
pickLeaves w = turn (heat w) w { pool = p, bestT = b, teamRaw = teams 1, teamFit = teams b }
  where { p = withSeed (400 + seedN w) (makeLeaves many boast); b = fitT p; teams t = let j = judge p t in map (team j) [0, 1, 2] }

turn :: Double -> World -> World              -- 温度を変える
turn t0 w = w { heat = t, now = judge (pool w) t, nllNow = nll (pool w) t }
  where t = clampv t0 0.5 5

-- ---- 合成のしくみ：4 つの名前の点数 z。答えは softmax(z) のくじなので、z のままなら自信はちょうどよい。口にするのは z × おおげさ
soft :: Four -> Double -> Four
soft (Four a b c d) t = Four (p / s) (q / s) (r / s) (u / s)
  where { m = max (max a b) (max c d); e v = exp ((v - m) / t); p = e a; q = e b; r = e c; u = e d; s = p + q + r + u }

nth :: Four -> Int -> Double
nth (Four a b c d) k = case k of { 0 -> a; 1 -> b; 2 -> c; _ -> d }

top :: Four -> Int                            -- いちばん大きいもの（同点なら小さい番号）
top f = foldl' (\k j -> if nth f j > nth f k then j else k) 0 [1, 2, 3]

makeLeaves :: Int -> Double -> Rand (V.Vector Leaf)
makeLeaves n k = fmap V.fromList (replicateR n one)
  where
    one = do
      a <- randn
      b <- randn
      c <- randn
      d <- randn
      u <- rnd
      let { f = 1.5; Four p q r _ = soft (Four (f * a) (f * b) (f * c) (f * d)) 1; ans | u - p <= 0 = 0 | u - p - q <= 0 = 1 | u - p - q - r <= 0 = 2 | otherwise = 3 }
      pure (Leaf (Four (f * a * k) (f * b * k) (f * c * k) (f * d * k)) ans)

nll :: V.Vector Leaf -> Double -> Double      -- 答えに付けた確からしさの、−log の平均（小さいほどよい）
nll p t = V.foldl' (\s q -> s - log (max 1e-300 (nth (soft (score q) t) (answer q)))) 0 p / i2d (max 1 (V.length p))

fitT :: V.Vector Leaf -> Double               -- 谷を、両側からはさんでさがす
fitT p = go (0 :: Int) 0.3 6
  where go i a b | i >= 30 = (a + b) / 2
                 | nll p m < nll p q = go (i + 1) a q
                 | otherwise = go (i + 1) m b
          where { m = a + (b - a) * 0.382; q = a + (b - a) * 0.618 }

judge :: V.Vector Leaf -> Double -> Judge     -- 1 枚ずつの [自信, 当たり] と、10 本のびん
judge p t = Judge l js (sumOf [ abs (jConf j - jHit j) | j <- js ] / n) (V.foldl' (\s r -> if hit r then s + 1 else s) 0 l / n)
  where
    n = i2d (max 1 (V.length p))
    l = V.map (\q -> let { f = soft (score q) t; k = top f } in Said (nth f k) (k == answer q) k) p
    js = V.toList (V.accum (\(Jar a b c) r -> Jar (a + 1) (b + conf r) (if hit r then c + 1 else c)) (V.replicate 10 (Jar 0 0 0)) [ (min 9 (floorI (conf r * 10)), r) | r <- V.toList l ])

-- ---- 人の任せ方の模型：見えた自信が自分の腕前より高いほど、しくみに合わせる。合わせないときは、自分の答え（当たる割合 own）
word :: Double -> Int
word c = if c < 0.55 then 0 else if c < 0.85 then 1 else 2

team :: Judge -> Int -> Double
team j k = V.foldl' (\s r -> s + one r) 0 (list j) / i2d (max 1 (V.length (list j)))
  where
    one r = let f = 1 / (1 + exp (negate (seen (conf r) - own) * 25)) in f * (if hit r then 1 else 0) + (1 - f) * own
    seen c = case k of { 0 -> c; 1 -> at' [0.42, 0.7, 0.93] (word c) 0; _ -> 0.72 }

main :: IO ()
main = runSketch (sketch "118-04 Is \"80 % sure\" true" start04)
  { skBack = col paper
  , skStart = \_ -> printSelfTest selfTest >> evaluate start04
  , skStep = \_ dt w -> evaluate (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "calibration" env (scene env w) >> pure w
      k -> evaluate (onEvent env ev k w) }

step :: Double -> World -> World
step dt w0
  | not (auto w) = w
  | abs (h - heat w) > 0.004 = turn h w'
  | otherwise = w'
  where
    w = w0 { face = face w0 + dt * 0.5 }
    c = clock w + dt
    w' = w { clock = c, way = floorI (c / 8) `mod` 3 }
    t = fmod c 24
    b = bestT w
    h | t < 4 = 1
      | t < 12 = 1 + (b - 1) * smooth01 ((t - 4) / 5)
      | t < 19 = b + (4 - b) * smooth01 ((t - 12) / 4)
      | otherwise = 4 - 3 * smooth01 ((t - 19) / 3)

-- ---- 画面の割りつけ
layout :: Env -> (Float, Float, Float, Float) -- 左の幅、右の左はし、右の幅、高さ
layout env = let { w = envW env - 60; lw = w * 0.6 } in (lw, 48 + lw, w - lw - 18, envH env - 124)

knob :: Env -> Knob
knob env = let (_, x, w, _) = layout env in Knob { kx = x + 24, ky = 84 + 76, kw = w - 48, kLo = 0.5, kHi = 5 }

scene :: Env -> World -> Picture
scene env w = view env
  [ printBg env, hudTitle env "Is \"80 % sure\" true?" "LEFT RIGHT temperature T (or drag)   F find the right T   1-3 how confidence is shown   N other leaves   A auto   R restart   S save"
  , guide (30, 84, lw, h * 0.32) w, jarPic (30, 84 + h * 0.32 + 14, lw, h * 0.68 - 14) w, side env w, autoBadge env (auto w), drawSelfTest env ]
  where (lw, _, _, h) = layout env

leafPic :: Int -> Float -> Float -> Float -> RGB -> Picture      -- 葉の絵（名前ごとに 1 つの式）
leafPic k x y s c = case k of
  3 -> Pictures [ seg 255 (s * 0.045) c x (y + s * 0.5) (x + s * 0.095 * i2f i) (y - s * 0.45 + i2f (abs i) * s * 0.05) | i <- [-5 .. 5] ]
  1 -> Pictures [fanA 255 c (x, y + s * 0.3) (map p [ (0.62 * sin b, 0.25 - 0.66 * cos b * (1 - 0.3 * exp (-b * b * 60) + 0.03 * cos (b * 20))) | u <- us, let b = (u - 0.5) * 2.3 ]), stem]
  0 -> Pictures [round' [ (r * sin a, -r * cos a) | u <- us, let { a = u * 2 * pi; r = 0.15 + 0.38 * (abs (part (5 * u) - 0.5) * 2) ** 1.7 } ], stem]
  _ -> Pictures [round' [ (r * 0.66 * sin a, -r * 1.12 * cos a * (1 + 0.1 * cos a)) | u <- us, let { a = u * 2 * pi; r = 0.42 + 0.018 * cos (26 * a) } ], stem]
  where
    us = [ i2f i / 80 | i <- [0 .. 80 :: Int] ]
    part v = v - i2f (floor v)
    p (a, b) = (x + s * a, y + s * b)
    round' = fanA 255 c (x, y) . map p
    stem = boxA 255 c (x - s * 0.018) (y + s * 0.2) (s * 0.036) (s * 0.36)

guide :: Box -> World -> Picture              -- 上：いま見ている葉と、しくみのことば
guide (x, y, w, h) wd = Pictures (sheet x y w h "" : clipBox x y w h 8 (map (\(cx, (q, r)) -> leafPic (answer q) cx (y + h * 0.36) (min 82 (h * 0.44)) (if hit r then inkb else inko)) shown) : concatMap talk shown)
  where
    first = floorI (face wd)
    u = d2f (face wd) - i2f first
    n = floor (w / 118) :: Int
    shown = [ (x + 62 + (i2f i - u) * 118, (q, r)) | i <- [0 .. n], let k = (first + i) `mod` max 1 (V.length (pool wd)), Just q <- [pool wd V.!? k], Just r <- [list (now wd) V.!? k] ]
    talk (cx, (q, r)) = [ inside (at' leafNames (said r) "" ++ "!") cx 0 ink
      , inside (case way wd of { 0 -> fmtN (conf r * 100) 0 ++ " %"; 1 -> at' ["maybe", "likely", "surely"] (word (conf r)) ""; _ -> "-" }) cx 20 dimc ] ++ [ inside ("really " ++ at' leafNames (answer q) "") cx 38 badc | not (hit r) ]
    inside s cx dy c = let k = textW s 14 / 2 in if cx - k < x + 3 || cx + k > x + w - 3 then Blank else say s cx (y + h * 0.75 + dy) c 14 C     -- 紙からはみ出す文字は書かない

jarDots :: Picture                            -- びんの網点
jarDots = halftone 56 333 1.8 7 palo inko

jarPic :: Box -> World -> Picture             -- 下：自信ごとのびん（信頼度の図）
jarPic (x, y, w, h) wd = Pictures (
  [ sheet x y w h "share right in each jar" ]
  ++ [ Pictures [seg 255 1 linec x0 ly (x0 + bw * 10) ly, say (fmtN (100 * v) 0 ++ " %") (x0 - 6) (ly + 5) dimc 14 R] | v <- [0, 0.5, 1], let ly = y0 + bh * (1 - d2f v) ]
  ++ concat [ say (show (i * 10) ++ "-") (jx + w2 / 2) (y0 + bh + 18) dimc 14 C : jar jx j | (i, j) <- ixs (jars (now wd)), let jx = x0 + i2f i * bw + 5 ]
  ++ [ say "blue = right" (x + w - 437) (y + 25) inkb 14 L, say "orange = wrong" (x + w - 315) (y + 25) txo 14 L, say "black = claimed" (x + w - 14) (y + 25) ink 14 R ])
  where
    (x0, y0, bw, bh) = (x + 58, y + 48, (w - 76) / 10, h - 112)
    w2 = bw - 10
    jar jx j
      | jN j == 0 = []
      | otherwise = [ imgBox 56 333 jarDots (jx, y0, w2, bh), boxA 255 inkb jx (y0 + bh * (1 - a)) w2 (bh * a), frameR 1.5 ink 3 jx y0 w2 bh, seg 255 4 ink (jx - 4) (y0 + bh * (1 - c)) (jx + w2 + 4) (y0 + bh * (1 - c)), say ("n " ++ show (jN j)) (jx + w2 / 2) (y0 + bh + 36) dimc 14 C ]
      where { a = d2f (jHit j / i2d (jN j)); c = d2f (jConf j / i2d (jN j)) }

side :: Env -> World -> Picture
side env wd = Pictures (
  [ sheet x y w h "correcting with the temperature", drawKnob k (held wd) (heat wd) "temperature T (1 = as it is)" (fmtN (heat wd) 2)
  , polyA 255 inko [(bx - 6, y + 94), (bx + 6, y + 94), (bx, y + 85)], say ("the right T = " ++ fmtN (bestT wd) 2) (max (x + 84) (min (x + w - 84) bx)) (y + 112) txo 14 C
  , rowsLR (x + 18) (x + w - 18) (y + 146) 27
      [ ("share right (never changes)", fmtN (acc (now wd) * 100) 1 ++ " %", ink), ("mean confidence claimed", fmtN (100 * V.foldl' (\s r -> s + conf r) 0 (list (now wd)) / i2d many) 1 ++ " %", ink)
      , ("expected calibration error, ECE", fmtN (ece (now wd)) 3, txo), ("surprise (mean of -log p)", fmtN (nllNow wd) 3, ink) ]
  , sayBox "The number of leaves in a jar is finite, so even perfect confidence gives ECE above 0 (about 0.02 to 0.04 with 2000 leaves)." (x + 18) (y + 256) (w - 36) dimc
  , seg 255 1 linec (x + 18) (y + 322) (x + w - 18) (y + 322), say "share right, person + machine" (x + 18) (y + 348) ink 15 L, say "(a model we made up)" (x + 18) (y + 369) dimc 14 L ]
  ++ [ if i == way wd then roundA 255 palo 8 (x + 10) (y + 380 + i2f i * 66) (w - 20) 62 else Blank | i <- [0 .. 2 :: Int] ]
  ++ [ say (show (i + 1) ++ " " ++ s) (x + 18) (y + 398 + i2f i * 66) ink 14 L | (i, s) <- ixs shows' ]
  ++ [ Pictures [say t (x + 30) ly dimc 14 L, hb (x + 132) (ly - 9) (w - 220) v c, say (fmtN (v * 100) 1 ++ " %") (x + w - 18) ly ink 14 R]
     | (i, (r, f)) <- ixs (zip (teamRaw wd) (teamFit wd)), (j, (t, v, c)) <- ixs [("exaggerated", r, inkm), ("corrected", f, inkb)], let ly = y + 416 + i2f i * 66 + i2f j * 18 ]
  ++ [ sayBox ("Alone the person gets " ++ fmtN (own * 100) 0 ++ " %. Honest confidence tells which leaves to leave to the machine.") (x + 18) (y + 606) (w - 36) dimc ])
  where
    (_, x, w, h) = layout env
    y = 84
    k = knob env
    bx = x + 24 + (w - 48) * d2f ((bestT wd - 0.5) / 4.5)
    hb px py len v c = Pictures [roundA 255 linec 4 px py len 9, roundA 255 c 4 px py (len * d2f (clampv ((v - 0.5) / 0.3) 0 1)) 9]

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start04
  Ch 'f' -> turn (bestT w) m
  Ch 'n' -> pickLeaves m { seedN = seedN w + 1 }
  ArrR -> turn (heat w + 0.1) m
  ArrL -> turn (heat w - 0.1) m
  _ | d >= 1 && d <= 3 -> m { way = d - 1 }
    | Just p <- clickOf env ev, knobHit (knob env) p -> turn (knobValue (knob env) p) m { held = True }
    | motionOf ev && held w -> turn (knobValue (knob env) (mouseP env)) w
    | releaseOf ev -> w { held = False }
  _ -> w
  where { m = w { auto = False }; d = digitOf k }

-- ---------- やってみよう ----------
-- 1. T = 1 では、「90〜100 %」のびんは本当に 9 割以上当たっている？
-- 2. T を 5 まで上げると、黒い線と青はどちら向きにずれる？ 自信がなさすぎる、とはどういうこと？
-- 3. 右下の棒：自信を直すと、どの見せ方がいちばん得をする？
-- 4. ★ boast を 1 にすると、ちょうどよい T はいくつになる？ 0.5 では？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest = withSeed 41 $ do
  a <- makeLeaves 12000 1
  b <- makeLeaves 6000 boast
  c <- makeLeaves 4000 boast
  let t = fitT b
      raw = judge b 1
      fixed = judge b t
      f4 (Four p q r s) = [p, q, r, s]
      both i = let q = score (c V.! i) in (soft q 1, soft q t)
      kept i = let { (p, q) = both i } in and [ (nth p j - nth p k) * (nth q j - nth q k) >= 0 | j <- [0 .. 3], k <- [0 .. 3] ]
      flips i = let { (p, q) = both i; (p', q') = both (i + 400); d x y = maxOf (f4 x) - maxOf (f4 y) } in d p p' * d q q' < 0
  pure
    [ ("点数のままのしくみは、ECE がほぼ 0（1.2 万枚で 0.02 より小さい）", ece (judge a 1) < 0.02), ("おおげさなしくみは、ECE が大きい", ece raw > 0.1), ("植えたおおげさの強さ 2.2 が、T としてもどってくる", near t boast 0.2)
    , ("温度は、1 番に選ぶ名前を変えない → 当たる割合も同じ", V.and (V.zipWith (\p q -> said p == said q) (list raw) (list fixed)) && acc raw == acc fixed)
    , ("直すと、合わせるのに使っていない葉でも、驚きも ECE も小さくなる", nll c t < nll c 1 - 0.05 && ece (judge c t) < ece (judge c 1) / 2)
    , ("T = 1 のまわりより、さがした T の驚きが小さい（谷）", nll b t <= nll b (t * 1.1) && nll b t <= nll b (t / 1.1))
    , ("1 枚の中の順番は変わらない。でも、葉どうしの自信の順番は変わることがある", all kept [0 .. 399] && any flips [0 .. 399])
    , ("びんの枚数の合計 = 葉の数", sum (map jN (jars raw)) == 6000)
    , ("自信を直すと、数字で見せたときの組の成績が上がる（この模型では）", team fixed 0 > team raw 0 + 0.01) ]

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
-- ---- 横のつまみ。(kx, ky) = 線の左はし
data Knob = Knob { kx, ky, kw :: !Float, kLo, kHi :: !Double }

drawKnob :: Knob -> Bool -> Double -> String -> String -> Picture        -- つかんでいるか、値、名前、値の文字
drawKnob k hold v nm shown = Pictures
  [ sayFit nm (kx k) (ky k - 13) dimc 14 L (kw k - textW shown 14 - 8), say shown (kx k + kw k) (ky k - 13) ink 14 R
  , capSeg 255 5 linec (kx k) (ky k) (kx k + kw k) (ky k), capSeg 255 5 inkb (kx k) (ky k) x (ky k), dotA 255 (if hold then ink else inkb) x (ky k) 16 ]
  where x = kx k + kw k * d2f (clampv ((v - kLo k) / (kHi k - kLo k)) 0 1)

knobRow :: Knob -> Picture                    -- 選んでいるつまみの地
knobRow k = roundA 255 palo 8 (kx k - 14) (ky k - 30) (kw k + 28) 40

knobHit :: Knob -> (Float, Float) -> Bool
knobHit k (mx, my) = mx > kx k - 10 && mx < kx k + kw k + 10 && abs (my - ky k) < 12

knobAt :: [Knob] -> (Float, Float) -> Maybe Int      -- つかんだつまみの番号
knobAt ks p = listToMaybe [ i | (i, k) <- ixs ks, knobHit k p ]

knobValue :: Knob -> (Float, Float) -> Double
knobValue k (mx, _) = kLo k + (kHi k - kLo k) * clampv (f2d ((mx - kx k) / kw k)) 0 1
-- ---- 網点（1 回だけ絵にして、使いまわす）。横 w・縦 h ピクセル、点の半径 r、間 gap、地の色と点の色
halftone :: Int -> Int -> Double -> Double -> RGB -> RGB -> Picture
halftone w h r gap bg c = pixelImage w h 1 (\px py ->
  let { x = i2d px + 0.5; y = i2d py + 0.5; j0 = floorI (y / (gap * 0.8) + 0.5)
      ; near1 j = let { dy = y - i2d j * gap * 0.8; u = x / gap - (if odd j then 0.5 else 0); dx = (u - i2d (floorI (u + 0.5))) * gap } in sqrt (dx * dx + dy * dy)
      ; d = min (near1 j0) (min (near1 (j0 - 1)) (near1 (j0 + 1))); (a, b, e) = mixCol bg c (r - d + 0.5); q v = fromIntegral (jsRound (f2d v)) :: Word8 }
  in (q a, q b, q e))

imgBox :: Int -> Int -> Picture -> Box -> Picture     -- 点の絵（横 nx、縦 ny）を、左上 (x, y)、幅 w、高さ h に
imgBox nx ny pic (x, y, w, h) = Translate (x + w / 2) (y + h / 2) (Scale (w / i2f nx) (negate h / i2f ny) pic)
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
