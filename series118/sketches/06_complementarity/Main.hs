-- ============================================
-- 06 組むと良くなる条件 ─ 780 のますの絵を、人（だいだいの版）と、しくみ（青の版）が刷る。当たったますだけ、インクがのる。
-- 得意がちがえば、2 つを重ねた絵は、どちらか 1 人よりずっとよくなれる。でも、それは「ますごとに、正しいほうへ任せられた」ときの話。
-- 2 人の答えが割れたますで、正しいほうを選べる割合を q とすると、組の当たり = 両方当たり + q ×（人だけ当たり + しくみだけ当たり）。よいほうをこえるのは q ＞ max(人だけ, しくみだけ) ÷（人だけ + しくみだけ）のとき。
-- 1〜4 つまみを選ぶ　← → 動かす（ドラッグでも）　N 別の得意・不得意　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Exception (evaluate)
import Control.Monad (when)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl', sort)
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

nx, ny, cells :: Int
nx = 30
ny = 26
cells = nx * ny

data Conf = Conf { cHum, cMac, cLike, cPick :: !Double }

start :: Conf
start = Conf { cHum = 0.68, cMac = 0.74, cLike = -0.2, cPick = 0.6 }     -- ★ 人の当たり、しくみの当たり、得意の似かた、正しいほうを選べる割合 q

type Plate = U.Vector Bool                    -- 当たったます

data Parts = Parts { pBoth, pOnlyH, pOnlyM, pNone :: !Double }
data Print = Print { plH, plM, plT :: !Plate, prt :: !Parts }          -- 人の版、しくみの版、組の仕上がり、内わけ

data World = World { auto :: !Bool, conf :: !Conf, sel, seedN :: !Int, clock :: !Double, held :: !Bool, fieldA, fieldB, luck :: !Sig, lay :: !Print }

start06 :: World
start06 = field (World True start 3 1 0 False U.empty U.empty U.empty (Print U.empty U.empty U.empty (Parts 0 0 0 1)))

field :: World -> World                       -- 得意・不得意をくじで決める
field w = printAll w { fieldA = blur (s + 1), fieldB = blur (s + 2), luck = withSeed s (rndVec cells) }
  where s = seedN w * 3

-- ---- 得意な所：なめらかなでこぼこ（種つきの乱数を 4 回ならす）。高い順に「当たり」にするので、当たりの数はぴったり決まる
blur :: Int -> Sig
blur seed = U.map (\v -> (v - m) / d) a
  where
    a = iterate smooth (withSeed (seed * 919) (randnVec cells)) !! 4
    m = U.sum a / i2d cells
    d = sqrt (U.sum (U.map (\v -> (v - m) * (v - m)) a) / i2d cells)
    smooth v = U.generate cells (\i ->
      let { (y, x) = i `divMod` nx; qs = [ v U.! (q * nx + p) | q <- [y - 1 .. y + 1], p <- [x - 1 .. x + 1], p >= 0, q >= 0, p < nx, q < ny ] } in sumOf qs / i2d (length qs))

tops :: Sig -> Double -> Plate
tops f share = U.replicate (U.length f) False U.// [ (i, True) | i <- take (jsRound (share * i2d (U.length f))) order ]
  where order = map snd (sort [ (negate v, i) | (i, v) <- ixs (U.toList f) ])

plates :: Sig -> Sig -> Conf -> (Plate, Plate)
plates a b s = (tops a (cHum s), tops (U.zipWith (\u v -> c * u + k * v) a b) (cMac s))
  where { c = clampv (cLike s) (-1) 1; k = sqrt (1 - c * c) }

partsOf :: Plate -> Plate -> Parts
partsOf h m = Parts (f b) (f p) (f q) (1 - i2d (b + p + q) / n)
  where
    n = i2d (U.length h)
    f v = i2d v / n
    (b, p, q) = U.foldl' (\(!x, !y, !z) (u, v) -> if u && v then (x + 1, y, z) else if u then (x, y + 1, z) else if v then (x, y, z + 1) else (x, y, z)) (0 :: Int, 0 :: Int, 0 :: Int) (U.zip h m)

teamOf :: Parts -> Double -> Double
teamOf p q = pBoth p + q * (pOnlyH p + pOnlyM p)

need :: Parts -> Double                       -- よいほうをこえるのに必要な q
need p = let s = pOnlyH p + pOnlyM p in if s > 0 then max (pOnlyH p) (pOnlyM p) / s else 1

phi :: Parts -> Double                        -- 当たり方の相関
phi p = if d > 0 then (pBoth p - h * m) / d else 0
  where { h = pBoth p + pOnlyH p; m = pBoth p + pOnlyM p; d = sqrt (h * (1 - h) * m * (1 - m)) }

printAll :: World -> World
printAll w = w { lay = Print h m (U.zipWith3 (\a b u -> (a && b) || (a /= b && u < cPick (conf w))) h m (luck w)) (partsOf h m) }
  where (h, m) = plates (fieldA w) (fieldB w) (conf w)

tone :: Double -> Double -> Double            -- 刷る絵：くじらと波と月（0〜1 のこさ）
tone u v = foldl' (\t (on, c) -> if on then c else t) (if v > 0.5 then 0.26 else 0.16)
  [ (e 0.8 0.2 0.1 0.15 && not (e 0.76 0.17 0.085 0.13), 0.95), (v > 0.52 + 0.03 * sin (u * 20), 0.42), (e 0.42 0.62 0.3 0.22 && v < 0.8, 0.95), (e 0.43 0.78 0.24 0.1, 0.6)
  , (abs (u - 0.78) < 0.1 && v > 0.32 && v < 0.6 && abs (u - 0.78) > (0.56 - v) * 0.12 && v < 0.62 - abs (u - 0.78) * 1.3, 0.95), (e 0.22 0.6 0.02 0.03, 0.1)
  , (abs (u - 0.4) < 0.015 && v > 0.2 && v < 0.38, 0.8), (v > 0.18 && v < 0.24 && abs (u - 0.4) < 0.07, 0.8) ]
  where e x y a b = ((u - x) / a) ** 2 + ((v - y) / b) ** 2 < 1

art :: [((Float, Float), Float)]              -- ますの場所と、網点の大きさ（1 ます = 1）
art = [ ((i2f x + 0.5, i2f y + 0.5), 1.24 * d2f (sqrt (tone ((i2d x + 0.5) / i2d nx) ((i2d y + 0.5) / i2d ny)))) | y <- [0 .. ny - 1], x <- [0 .. nx - 1] ]

main :: IO ()
main = runSketch (sketch "118-06 When a team is better" start06)
  { skBack = col paper
  , skStart = \_ -> printSelfTest selfTest >> evaluate start06
  , skStep = \_ dt w -> evaluate (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "complementarity" env (scene env w) >> pure w
      k -> evaluate (onEvent env ev k w) }

step :: Double -> World -> World
step dt w0
  | not (auto w0) = w0
  | abs (cPick s - cPick (conf w)) + abs (cLike s - cLike (conf w)) > 0.004 = printAll w { conf = s }
  | otherwise = w
  where
    c = clock w0 + dt
    t = fmod c 30
    w = w0 { clock = c, sel = if t < 10 then 3 else 2 }
    s | t < 10 = start { cPick = 0.5 + 0.5 * smooth01 ((t - 1) / 7) }
      | t < 20 = start { cPick = 1, cLike = -0.2 + 1.2 * smooth01 ((t - 10) / 7) }
      | otherwise = start { cPick = 0.5, cLike = 1 - 1.8 * smooth01 ((t - 20) / 6) }

-- ---- 画面の割りつけ
layout :: Env -> (Float, Float, Float, Float) -- 左の幅、右の左はし、右の幅、高さ
layout env = let { w = envW env - 60; lw = w * 0.62 } in (lw, 48 + lw, w - lw - 18, envH env - 124)

ranges :: [(Double, Double)]
ranges = [(0.3, 0.95), (0.3, 0.95), (-1, 1), (0, 1)]

knobs :: Env -> [Knob]
knobs env = [ Knob { kx = x + 24, ky = 84 + 56 + h * 0.28 + 54 + 146 + i2f i * 44, kw = w - 48, kLo = lo, kHi = hi } | (i, (lo, hi)) <- ixs ranges ]
  where (_, x, w, h) = layout env

knobGet :: Int -> Conf -> Double
knobGet i s = at' [cHum s, cMac s, cLike s, cPick s] i 0

knobSet :: Int -> Double -> World -> World
knobSet i v w = printAll w { auto = False, conf = case i of { 0 -> s { cHum = u }; 1 -> s { cMac = u }; 2 -> s { cLike = u }; _ -> s { cPick = u } } }
  where { s = conf w; (lo, hi) = at' ranges i (0, 1); u = clampv v lo hi }

scene :: Env -> World -> Picture
scene env w = view env (
  [ printBg env, hudTitle env "When a team is better" "1-4 choose a slider   LEFT RIGHT move it (or drag)   N other strengths   A auto   R restart   S save" ]
  ++ [ plate (30 + i2f a * (pw + 14), 84 + i2f b * (ph + 14), pw, ph) ttl cs
     | (a, b, ttl, cs) <- [ (0 :: Int, 0 :: Int, "person's plate   " ++ pc (pBoth p + pOnlyH p), map (\(u, _, _) -> if u then 1 else 0) hmt), (1, 0, "machine's plate   " ++ pc (pBoth p + pOnlyM p), map (\(_, v, _) -> if v then 2 else 0) hmt)
                          , (0, 1, "overprint: either one right   " ++ pc (1 - pNone p), map both hmt), (1, 1, "what the team prints   " ++ pc (i2d (U.length (U.filter id (plT l))) / i2d cells), map (\q@(_, _, t) -> if t then both q else 0) hmt) ] ]
  ++ [ side env w, autoBadge env (auto w), drawSelfTest env ])
  where
    (lw, _, _, h) = layout env
    (pw, ph) = ((lw - 14) / 2, (h - 14) / 2)
    l = lay w
    p = prt l
    pc v = fmtN (v * 100) 0 ++ " %"
    hmt = zip3 (U.toList (plH l)) (U.toList (plM l)) (U.toList (plT l))
    both (u, v, _) = (if u then 1 else 0) + (if v then 2 else 0) :: Int

plate :: Box -> String -> [Int] -> Picture    -- 網点で刷る。0 なし、1 だいだい、2 青、3 両方（茶）
plate (x, y, w, h) ttl cs = Pictures
  [ sheet x y w h ttl, boxA 255 (247, 241, 226) x0 y0 (s * i2f nx) (s * i2f ny), Translate x0 y0 (Scale s s (Pictures [ Translate a b (Color (at' inks k black) (disc (d / 2))) | (k, ((a, b), d)) <- zip cs art, k > 0 ])) ]
  where
    s = min ((w - 28) / i2f nx) ((h - 50) / i2f ny)
    (x0, y0) = (x + (w - s * i2f nx) / 2, y + 38)
    inks = map col [kami, inko, inkb, inkm]

side :: Env -> World -> Picture
side env wd = Pictures (
  [ sheet x y w h "power to choose q, and how often the team is right", plotAxes g "q" "" [0, 0.5, 1] [0.4, 0.6, 0.8, 1] ]
  ++ [ boxA 255 palb (gX g nd) (gy g) (gX g 1 - gX g nd) (gh g) | nd < 1 ]
  ++ [ seg 255 2 c (gx g) (gY g v) (gx g + gw g) (gY g v) | (c, v) <- [(inko, hum), (inkb, mac)] ]
  ++ [ seg 255 3.5 inkm (gX g 0) (gY g (teamOf p 0)) (gX g 1) (gY g (teamOf p 1)), dotA 255 inkm (gX g q) (gY g got) 13
     , say "person" (gx g + 6) (gY g hum + (if hum < mac then 16 else -5)) txo 14 L, say "machine" (gx g + 6) (gY g mac + (if hum < mac then -5 else 16)) inkb 14 L ]
  ++ [ sayFit "beats the better one" ((gX g nd + gx g + gw g) / 2) (gy g + gh g - 8) inkb 14 C (gX g 1 - gX g nd - 6) | nd < 0.62 ]
  ++ [ sayFit ("the 780 cells (correlation of being right " ++ fmtN (phi p) 2 ++ ")") x1 yy ink 14 L bw ]
  ++ [ Pictures [boxA 255 c (x1 + a * bw) (yy + 10) (d2f v * bw) 24, if d2f v * bw < 26 then Blank else say (if textW full 14 + 14 < d2f v * bw then full else fmtN (v * 100) 0) (x1 + (a + d2f v / 2) * bw) (yy + 27) tc 14 C]
     | (a, (v, c, s, tc)) <- zip (scanl (+) 0 (map (\(v, _, _, _) -> d2f v) bars)) bars, let full = s ++ " " ++ fmtN (v * 100) 0 ]
  ++ [ roundA 255 (if good then palb else palo) 8 (x1 - 4) (yy + 48) (bw + 8) 52, sayFit ("team " ++ fmtN (got * 100) 1 ++ " %   better one alone " ++ fmtN (best * 100) 1 ++ " %") (x1 + 8) (yy + 69) ink 15 L (bw - 16)
     , sayFit (if good then "q > " ++ fmtN nd 2 ++ ", so working together is better" else "q is not above " ++ fmtN nd 2 ++ ": worse than the better one alone") (x1 + 8) (yy + 90) (if good then inkb else txo) 14 L (bw - 16) ]
  ++ [ Pictures [ if i == sel wd then knobRow k else Blank, drawKnob k (held wd && i == sel wd) v (show (i + 1) ++ " " ++ nm) (fmtN v 2) ]
     | (i, (k, nm)) <- ixs (zip (knobs env) ["person alone", "machine alone", "alike strengths (-1 to 1)", "q: picks the right one when they differ"]), let v = knobGet i (conf wd) ]
  ++ [ sayBox "Bottom left is a ceiling: \"if we could choose after seeing the answers\". In real work nobody knows beforehand who is right." x1 (yy + 306) bw dimc ])
  where
    (_, x, w, h) = layout env
    y = 84
    p = prt (lay wd)
    q = cPick (conf wd)
    (hum, mac) = (pBoth p + pOnlyH p, pBoth p + pOnlyM p)
    best = max hum mac
    nd = need p
    got = teamOf p q
    good = got > best + 1e-9
    g = G { gx = x + 48, gy = y + 56, gw = w - 68, gh = h * 0.28, gx0 = 0, gx1 = 1, gy0 = 0.3, gy1 = 1 }
    (x1, bw, yy) = (x + 18, w - 36, gy g + gh g + 54)
    bars = [(pOnlyH p, inko, "person", ink), (pBoth p, inkm, "both", kami), (pOnlyM p, inkb, "machine", kami), (pNone p, (232, 226, 210), "none", dimc)]

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start06
  Ch 'n' -> field w { auto = False, seedN = seedN w + 1 }
  ArrR -> move 1
  ArrL -> move (-1)
  _ | d >= 1 && d <= 4 -> w { auto = False, sel = d - 1 }
    | Just p <- clickOf env ev, Just i <- knobAt (knobs env) p -> pull i p w { held = True, sel = i }
    | motionOf ev && held w -> pull (sel w) (mouseP env) w
    | releaseOf ev -> w { held = False }
  _ -> w
  where
    d = digitOf k
    move q = let (lo, hi) = at' ranges (sel w) (0, 1) in knobSet (sel w) (knobGet (sel w) (conf w) + q * (hi - lo) / 40) w
    pull i p q = maybe q (\kb -> knobSet i (knobValue kb p) q) (listToMaybe (drop i (knobs env)))

-- ---------- やってみよう ----------
-- 1. q = 0.5（コインで選ぶ）のとき、組は、人としくみのどこに来る？
-- 2. 得意の似かたを 1 にすると、q を上げても良くならない。なぜ？
-- 3. しくみを 0.95、人を 0.6 にすると、必要な q はいくつ？ 強い相手と組むほど、むずかしい？
-- 4. q を上げるには、何があるとよい？（04 の自信、05 の見分ける力、07 の説明）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest = withSeed 6 $ do
  runs <- replicateR 60 (do { a <- rndRange 0.3 0.95; b <- rndRange 0.3 0.95; c <- rndRange (-1) 1; q <- rnd; let { s = Conf a b c 0; (h, m) = plates fa fb s }; pure (s, partsOf h m, q) })
  let (hh, mm) = plates fa fb (Conf 0.7 0.7 (-0.2) 0)
      n = 40000 :: Int
      tries k c | k == 0 = pure (c :: Int)
                | otherwise = do { i <- rndInt cells; let { a = hh U.! i; b = mm U.! i }; ok <- if a && b then pure True else if a /= b then fmap (< 0.7) rnd else pure False; let { !c' = if ok then c + 1 else c }; tries (k - 1) c' }
  won <- tries n 0
  let hm p = (pBoth p + pOnlyH p, pBoth p + pOnlyM p)
      split = [ (teamOf p q > uncurry max (hm p), q > need p) | (_, p, q) <- runs, pOnlyH p + pOnlyM p > 0, abs (q - need p) > 1e-6 ]
      at4 c = let (a, b) = plates fa fb (Conf 0.7 0.7 c 0) in partsOf a b
      cor = [ teamOf (at4 c) 1 | c <- [-0.9, -0.3, 0.3, 0.9] ]
  pure
    [ ("4 つの割合の和は 1 で、当たりの割合はつまみのとおり", and [ near (pBoth p + pOnlyH p + pOnlyM p + pNone p) 1 1e-9 && abs (h - cHum s) <= 0.001 && abs (m - cMac s) <= 0.001 | (s, p, _) <- runs, let (h, m) = hm p ])
    , ("いつも正しいほうを選べるなら（q = 1）、組はよいほう以上", and [ teamOf p 1 >= uncurry max (hm p) - 1e-9 && near (teamOf p 1) (1 - pNone p) 1e-9 | (_, p, _) <- runs ])
    , ("よいほうをこえるのは、q が式の境目より大きいときだけ", and [ a == b | (a, b) <- split ] && length (filter snd split) > 5 && length (filter (not . snd) split) > 5)
    , ("コインで選ぶと（q = 0.5）、人としくみの平均になる", and [ near (teamOf p 0.5) ((h + m) / 2) 1e-9 | (_, p, _) <- runs, let (h, m) = hm p ])
    , ("両方当たりは、当たり方の相関からの式と合い、ありえる範囲に入る", and [ pBoth p >= max 0 (h + m - 1) - 1e-9 && pBoth p <= min h m + 1e-9 && near (pBoth p) (h * m + phi p * sqrt (h * (1 - h) * m * (1 - m))) 1e-9 | (_, p, _) <- runs, let (h, m) = hm p ])
    , ("得意がまったく同じなら、組む意味はない（上限もよいほうと同じ）", near (teamOf (at4 1) 1) 0.7 0.002)
    , ("得意がちがうほど、組の上限は高い", and (zipWith (>) cor (drop 1 cor)))
    , ("4 万回ためした組の当たりが、式と合う", near (i2d won / i2d n) (teamOf (at4 (-0.2)) 0.7) 0.012) ]
  where (fa, fb) = (blur 101, blur 102)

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
