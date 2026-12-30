-- ============================================
-- 14 目のすみで知らせる 🔊 ─ 読書のじゃまをせずに、「雨が近い」を伝えたい。窓の空・植木の葉・ランプの色が、見ていないあいだに、ゆっくり変わる。
-- 変わる速さが、気づく境目 θ より小さければ、目を奪わない。ちらっと見たときには、いまの様子がわかる。急ぎのときだけ、速く変えて気づかせる。
-- 気づきやすさの曲線と θ は、この教材で決めた模型。本当の気づきやすさは、人・場所・見ている所で変わり、きっぱりした境目もない。
-- 1〜3 変え方　← → 変える速さ　U 急な雨　Q 音の入／切　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Art.Runtime (isTestMode)
import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (SomeException, evaluate, try)
import Control.Monad (unless, when)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32, Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

limit :: Double
limit = 0.05                                  -- ★ 気づく境目 θ（1 秒に、全体の 5 % の変化。この教材で決めた数）

wayNames :: [String]
wayNames = ["change at once", "change quietly", "very slowly"]

speeds :: [Double]
speeds = [40, 0.8, 0.15]                      -- ★ θ の何倍の速さまで変えてよいか

lookEvery :: Double
lookEvery = 7                                 -- 読書中の人が、自分からちらっと見る間隔（秒）

-- ---- 模型。sx = 本当の情報（雨の近さ 0〜1）、sy = 画面に出ている量
data Why = Reading | Noticed | Glanced deriving Eq
data Sim = Sim { sx, sy, goal, time, next, urgent, speed, up, look :: !Double, why :: !Why, caught, seen :: !Int, gapSum :: !Double, rng :: !Rng }

begin :: Int -> Sim
begin s = Sim 0.2 0.2 0.2 0 1.5 0 0 0 lookEvery Reading 0 0 0 (rngOf s)

noticeP :: Double -> Double                   -- 変わる速さ v のとき、1 秒あたり気づくわりあい
noticeP v = 0.9 / (1 + exp (negate (v - limit) / (0.04 * limit)))

stepSim :: Double -> Double -> Sim -> Sim     -- 1 きざみ（固定 1/60 秒）。mult = θ の何倍まで
stepSim dt mult s0 = if l <= 0 then s2 { look = lookEvery, seen = seen s2 + 1, gapSum = gapSum s2 + abs (sy s2 - sx s2), up = if up s2 <= 0 then 0.9 else up s2, why = if up s2 <= 0 then Glanced else why s2 } else s2 { look = l }
  where
    t = time s0 + dt
    s1 | t >= next s0 = let ((a, b), g) = runRand (do { p <- rnd; q <- rnd; pure (p, q) }) (rng s0) in s0 { time = t, goal = a, next = t + 14 + 10 * b, rng = g }
       | otherwise = s0 { time = t }
    ur = max 0 (urgent s1 - dt)
    want = if ur > 0 then 1 else goal s1
    x = sx s1 + clampv (want - sx s1) (-0.25 * dt) (0.25 * dt)             -- 雨の近さは、数秒で変わる
    top = (if ur > 0 then 8 else mult) * limit * dt
    y = sy s1 + clampv (x - sy s1) (negate top) top
    v = abs (y - sy s1) / dt
    up' = max 0 (up s1 - dt)
    moved = s1 { sx = x, sy = y, urgent = ur, speed = v, up = up' }
    s2 | up' > 0 = moved                      -- 顔を上げているあいだは、乱数を使わない
       | otherwise = let (u, g) = runRand rnd (rng s1) in if u < noticeP v * dt then moved { rng = g, up = 2.2, caught = caught s1 + 1, why = Noticed } else moved { rng = g }
    l = look s1 - dt

report :: Double -> (Double, Double)          -- 10 分ぶん：1 分あたり気を取られた回数と、見たときのずれ
report mult = let s = go (36000 :: Int) (begin 41) in (i2d (caught s) / 10, gapSum s / i2d (max 1 (seen s)))
  where go n s = if n <= 0 then s else let !s' = stepSim (1 / 60) mult s in go (n - 1) s'

reports :: [(Double, Double)]
reports = map report speeds

data Smp = Smp { qx, qy :: !Double, hit :: !Bool }                         -- グラフの 1 点：本当、画面、気を取られていたか

data World = World { com :: !Com, way :: !Int, rate, clock :: !Double, sim :: !Sim, past :: ![Smp], left, tPlay :: !Double }

startW :: Com -> World
startW c = World c 1 0.8 0 (begin 6) [] 0 0

main :: IO ()
main = runSketch (sketch "114-14 Telling without disturbing" (startW com0))
  { skBack = col yoru
  , skStart = \_ -> printSelfTest selfTest >> evaluate (sumOf (map (uncurry (+)) reports) `seq` startW com0)
  , skStep = \env dt w -> runW com w (step env (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "ambient_display" env (scene env w) >> pure w
      k -> runW com w (onEvent env ev k w, []) }

step :: Env -> Double -> World -> (World, [Snd])
step env dt w0 = length (past w2) `seq` (w2 { tPlay = if play then now + 1.15 else tPlay w2 }, [ Bank (tones (sy (sim w2))) now 1 0.3 | play ])
  where
    now = nowS env
    play = cOn (com w2) && now >= tPlay w2
    c = clock w0 + dt
    b = floorI (c / 14)
    w1 | not (cAuto (com w0)) = w0
       | otherwise = (if floorI (clock w0 / 42) /= floorI (c / 42) then rush else id) (if floorI (clock w0 / 14) /= b then let k = at' [1, 0, 2] (b `mod` 3) 1 in w0 { clock = c, way = k, rate = at' speeds k 0.8 } else w0 { clock = c })
    w2 = ticks w1 { left = left w1 + dt }
    ticks w | left w < 1 / 60 = w
            | otherwise = let { !s = stepSim (1 / 60) (rate w) (sim w); keep = jsRound (time s * 60) `mod` 6 == 0 } in ticks w { sim = s, left = left w - 1 / 60, past = if keep then take 400 (Smp (sx s) (sy s) (up s > 0 && why s == Noticed) : past w) else past w }

tones :: Double -> [(Double, Double)]         -- 雨が近いほど、低い音が増える
tones y = [(196, 1), (294, 0.6 + 0.2 * (1 - y)), (392 - 24 * y, 0.35), (98, 0.3 + 0.7 * y)]

rush :: World -> World
rush w = w { sim = (sim w) { urgent = 5 } }

scene :: Env -> World -> Picture
scene env w = view env (
  [ yoruBg env, hudTitle env "Telling without disturbing" "1-3 way of changing   LEFT RIGHT speed   U sudden rain   Q or click: sound   A auto   R restart   S save"
  , drawChips wayNames (way w) 30 84 ] ++ room (30, 124, envW env * 0.6, envH env - 170) (sim w)
  ++ [ side env w, soundBadge env (com w), if cUsed (com w) then say "theta and the curve: a model" 440 (envH env - 14) dimy 14 L else Blank, autoBadge env (cAuto (com w)), drawSelfTest env ])

room :: Box -> Sim -> [Picture]
room (x, y, w, h) s =
  [ gradPoly 28 (x, y) (x, y + h) (\u -> col (mixCol (58, 50, 60) (44, 38, 48) u)) (roundPts 8 x y w h)
  -- ---- 窓の空：晴れた星空 → 雨雲
  , gradBox wx wy ww wh (mixCol (22, 34, 74) (58, 64, 78) v) (mixCol (70, 92, 140) (98, 104, 114) v) ]
  ++ [ dotA (220 * d2f (1 - v)) (255, 246, 220) (wx + d2f (frac (sin (i2d i * 12.9898) * 43758.5)) * ww) (wy + d2f (frac (sin (i2d i * 78.233) * 24634.6)) * wh * 0.7) (2 + i2f (i `mod` 3) * 0.6) | i <- [0 .. 45] ]
  ++ [ softDot (wx + ww * 0.8) (wy + wh * 0.22) 44 (255, 244, 210) (0.9 * (1 - v)), dotA (255 * d2f (1 - 0.9 * v)) (255, 246, 220) (wx + ww * 0.8) (wy + wh * 0.22) 32
     , clipBox wx wy ww wh 0 (
         [ softDot (wx + d2f (fmod (i2d i * 0.29 + time s * 0.004) 1.2 - 0.1) * ww) (wy + wh * (0.12 + 0.2 * d2f (frac (i2d i * 0.41)))) (wh * 0.34) (150, 156, 168) (0.62 * v) | i <- [0 .. 11] ]
         ++ [ ell 255 (mixCol (24, 40, 44) (40, 48, 50) v) (wx + ww * i2f i / 8) (wy + wh) (ww * 0.2) (wh * (0.3 + 0.12 * i2f ((i * 5) `mod` 3))) | i <- [0 .. 8] ]
         ++ [ linePA (170 * d2f (clampv ((v - 0.55) / 0.3) 0 1)) 1.2 (190, 206, 224) [(rx, ry), (rx - 3, ry + 13)] | v > 0.55, i <- [0 .. 59], let { rx = wx + d2f (frac (i2d i * 0.618)) * ww; ry = wy + d2f (frac (i2d i * 0.377 + time s * 0.7)) * wh } ])
     , frameR 9 (120, 90, 60) 6 wx wy ww wh, seg 255 5 (120, 90, 60) (wx + ww / 2) wy (wx + ww / 2) (wy + wh), seg 255 5 (120, 90, 60) wx (wy + wh / 2) (wx + ww) (wy + wh / 2)
     , boxA 255 (104, 74, 48) x fl w (h * 0.05), polyA 255 (74, 52, 38) (cutBy (\(_, q) -> q - fl - h * 0.05) (roundPts 8 x y w h))
  -- ---- 植木：雨が近いと、葉が開く
     , polyA 255 (170, 96, 66) [(px - 28, fl - 44), (px + 28, fl - 44), (px + 20, fl), (px - 20, fl)] ]
  ++ [ turnAt px (fl - 42) (-pi / 2 + u * (0.55 + 0.75 * v)) [polyA 255 (mixCol (96, 160, 88) (128, 138, 84) v) [(0, 0), (l * 0.45, -l * 0.13), (l, 0), (l * 0.45, l * 0.13)]] | i <- [0 .. 8 :: Int], let { u = (i2d i - 4) / 4; l = h * 0.19 * (1 - 0.2 * d2f (abs u)) } ]
  ++ [ clipBox x y w h 8 [lampShape (x + w * 0.88) fl (h * 0.34) 0.75 (mixCol (255, 204, 120) (140, 176, 236) v)] ]
  -- ---- 本を読む、ふくろう
  ++ [ oval (132, 104, 82) 0 0.42 0.66 0.86, oval (214, 190, 156) 0 0.3 0.4 0.52, oval (110, 84, 66) (-0.3) 0.38 0.16 0.5, oval (110, 84, 66) 0.3 0.38 0.16 0.5 ]
  ++ [ shape (110, 84, 66) [(q * 0.26, 0.72), (q * 0.22, 0.94), (q * 0.08, 0.8)] | q <- [-1, 1] ]
  ++ concat [ [ oval (246, 236, 212) ex ey 0.22 0.22, oval (40, 34, 40) (ex + lx * 0.045) (if awake then ey + 0.01 else ey - 0.055) 0.1 0.1 ] | q <- [-1, 1], let { ex = q * 0.13 + lx * 0.03; ey = if awake then 0.66 else 0.62 } ]
  ++ [ shape (226, 168, 70) [(-0.035 + lx * 0.04, 0.56), (0.035 + lx * 0.04, 0.56), (lx * 0.05, 0.48)] ]
  ++ [ shape enji [(q * 0.36, 0.26), (0, 0.18), (0, 0), (q * 0.36, 0.08)] | q <- [-1, 1] ] ++ [ shape kami [(q * 0.33, 0.29), (0, 0.21), (0, 0.17), (q * 0.33, 0.25)] | q <- [-1, 1] ]
  ++ [ Pictures [roundA 255 kami 15 (ox - z * 0.42) (fl - z * 1.22) 150 30, say (if why s == Noticed then "! distracted" else "... a glance") (ox - z * 0.42 + 75) (fl - z * 1.22 + 20) (if why s == Noticed then enji else leafc) 14 C] | awake ]
  ++ [ say "Urgent: rain is coming. Changing fast, to be noticed" (x + 18) (y + h - 16) (255, 214, 130) 15 L | urgent s > 0 ]
  where
    v = sy s
    frac u = u - i2d (floorI u)
    (wx, wy, ww, wh) = (x + w * 0.05, y + h * 0.08, w * 0.5, h * 0.52)
    fl = y + h * 0.84
    px = x + w * 0.16
    (ox, z) = (x + w * 0.62, h * 0.36)
    awake = up s > 0
    lx = if awake then -1 else 0
    oval c a b p q = ell 255 c (ox + a * z) (fl - b * z) (p * z) (q * z)   -- 足もとを (0, 0)、せの高さをおよそ 1 としてかく
    shape c ps = polyA 255 c [ (ox + a * z, fl - b * z) | (a, b) <- ps ]

side :: Env -> World -> Picture
side env w = Pictures (
  [ sheet x y sw h "Truth, and what is on the display", plotAxes g "" "how near the rain is" [] [0, 1] ]
  ++ [ seg 40 2 enji (gX g i) (gy g) (gX g i) (gy g + gh g) | (i, p) <- pts, hit p ]
  ++ [ drawCurve g dimc 1.5 [ (i, qx p) | (i, p) <- pts ], drawCurve g aizome 3.5 [ (i, qy p) | (i, p) <- pts ], say "gray: truth   blue: display   40 seconds" (x + 16) (gy g + gh g + 20) dimc 14 L
     , plotAxes g2 "speed of change / theta" "chance of noticing in 1 s (model)" [0, 0.5, 1, 1.5, 2] [0, 1], drawCurve g2 enji 3 [ (u, noticeP (u * limit)) | i <- [0 .. 96 :: Int], let u = i2d i / 40 ]
     , seg 255 1 ink (gX g2 1) (gy g2) (gX g2 1) (gy g2 + gh g2), dotA 255 aizome (gX g2 (min 2.4 (speed s / limit))) (gY g2 (noticeP (speed s))) 14
     , say "Compared over 10 synthetic minutes" (x + 16) yy ink 15 L, say "distracted / min" (x + 36) (yy + 23) enji 14 L, say "gap when seen" (x + sw * 0.6) (yy + 23) aizome 14 L ]
  ++ concat [ [ say (show (k + 1)) (x + 16) q (if k == way w then enji else ink) 15 L, hbar (x + 36) (q - 11) (sw * 0.4 - 30) 12 (a / 5) enji, say (fmtN a 1) (x + sw * 0.4 + 14) q ink 14 L, hbar (x + sw * 0.6) (q - 11) (sw * 0.4 - 62) 12 (e / 0.4) aizome, say (fmtN e 2) (x + sw - 12) q ink 14 R ]
            | (k, (a, e)) <- ixs reports, let q = yy + 48 + i2f k * 26 ]
  ++ [ say ("speed limit now: " ++ fmtN (rate w) 2 ++ " x theta") (x + 16) (yy + 130) ink 14 L, sayBox "Fast changes distract; too slow ones show an old state." (x + 16) (yy + 153) (sw - 32) dimc ])
  where
    s = sim w
    (y, h) = (124, envH env - 170)
    x = envW env * 0.6 + 52
    sw = envW env - x - 30
    g = G { gx = x + 40, gy = y + 58, gw = sw - 58, gh = h * 0.21, gx0 = 0, gx1 = 400, gy0 = 0, gy1 = 1 }
    g2 = g { gy = gy g + gh g + 58, gh = h * 0.16, gx1 = 2.4 }
    yy = gy g2 + gh g2 + 60
    pts = zip (map i2d [0 :: Int ..]) (reverse (past w))

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w = case k of
  Ch 'a' -> w { com = c { cAuto = not (cAuto c) } }
  Ch 'r' -> (startW c { cAuto = True }) { tPlay = tPlay w }
  Ch 'q' -> w { com = toggleSound c, tPlay = 0 }
  Ch 'u' -> rush w
  ArrR -> hand { rate = min 40 (rate w * 1.25), way = -1 }
  ArrL -> hand { rate = max 0.05 (rate w / 1.25), way = -1 }
  _ | d >= 1 && d <= 3 -> choose (d - 1) hand
  _ -> case clickOf env ev of
    Just p -> let q = case chipHit wayNames 30 84 p of { Just i -> choose i hand; Nothing -> w } in q { com = firstClick (com q) }
    Nothing -> w
  where
    c = com w
    d = digitOf k
    hand = w { com = c { cAuto = False } }
    choose i q = q { way = i, rate = at' speeds i 0.8 }

-- ---------- やってみよう ----------
-- 1. 1 と 2 で、ふくろうが本から目を上げる回数をくらべよう
-- 2. ← → で、気を取られず、ずれも小さい速さをさがそう
-- 3. U を押すと、なぜ速く変える？ 何でも「急ぎ」にすると、どうなる？
-- 4. 自分の部屋で、目のすみに置きたい知らせは何？ 何を使って見せる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("静かな変え方では、変わる速さがいつも境目 θ より小さい", top 0.8 200 (-1) < limit && top 0.15 200 (-1) < limit)
  , ("すぐに変えると、境目 θ をこえる", top 40 200 (-1) > 2 * limit)
  , ("急ぎのときだけは、静かな変え方でも境目をこえる", top 0.8 60 900 > 2 * limit)
  , ("気づきやすさは速いほど上がり、θ でちょうど半分", near (noticeP limit) 0.45 1e-9 && and [ noticeP (i2d i * 0.005) >= noticeP (i2d (i - 1) * 0.005) | i <- [1 .. 29 :: Int] ])
  , ("気を取られる回数は、すぐ ＞ 静か（5 分の 1 より少ない）", caughtOf 1 < 0.2 * caughtOf 0 && caughtOf 0 > 1)
  , ("見たときのずれは、すぐ ＜ 静か ＜ とてもゆっくり", errOf 0 < errOf 1 && errOf 1 < errOf 2 && errOf 0 < 0.02)
  , ("同じ種なら同じ結果。画面の量は 0〜1 の中", let { a = snd (run 0.8 50 (-1)); b = snd (run 0.8 50 (-1)) } in sy a == sy b && caught a == caught b && sy a >= 0 && sy a <= 1) ]
  where
    top m sec at0 = fst (run m sec at0)
    run :: Double -> Int -> Int -> (Double, Sim)      -- at0 = 急ぎの知らせが来るきざみ（−1 なら、来ない）
    run m sec at0 = go 0 0 (begin 8)
      where go i !t s = if i >= sec * 60 then (t, s) else let !s' = stepSim (1 / 60) m (if i == at0 then s { urgent = 5 } else s) in go (i + 1) (max t (speed s')) s'
    caughtOf i = fst (at' reports i (0, 0))
    errOf i = snd (at' reports i (0, 0))

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（夜の図書館：紺の夜、羊皮紙、真ちゅう、若葉）
type RGB = (Float, Float, Float)

yoru, kami, ink, hoshi, brass, leafc, enji, aizome, fuji, dimc, dimy, gold, linec, panelc, okc, badc :: RGB
yoru = (18, 26, 46)                           -- 背景の夜
kami = (245, 237, 218)                        -- 紙
ink = (26, 34, 56)                            -- 紙の上の文字
hoshi = (248, 238, 212)                       -- 夜の上の文字
brass = (190, 138, 48)
leafc = (92, 146, 84)
enji = (184, 80, 66)
aizome = (70, 116, 170)
fuji = (138, 102, 152)
dimc = (104, 98, 94)                          -- 紙の上のうすい文字
dimy = (176, 184, 198)                        -- 夜の上のうすい文字
gold = (236, 196, 110)
linec = (214, 202, 174)
panelc = (252, 247, 234)
okc = (146, 208, 134)
badc = (255, 130, 110)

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

-- 夜の図書館：うすい本棚の影と、右上のランプの明かり（1 回だけ作って、画面の大きさにのばす）
yoruBg :: Env -> Picture
yoruBg env = Translate (envW env / 2) (envH env / 2) (Scale (envW env / 320) (negate (envH env) / 200) nightWall)

nightWall :: Picture
nightWall = pixelImage 320 200 1 shade
  where
    books = scanl (\(_, b, _, _) i -> let w = 10 + (i * 37) `mod` 11 in (b, b + w, 46 + (i * 53) `mod` 34, 0.012 + i2d ((i * 29) `mod` 5) * 0.005)) (0, 0, 0, 0) [0 .. 130 :: Int]
    cols = V.generate 320 (\px -> let x = px * 4 + 2 in listToMaybe [ (h, a) | (l, r, h, a) <- books, x >= l, x < r - 2 ])
    shade px py = (q r3, q g3, q b3)
      where
        y = py * 4 + 2
        up = (900 - y) `mod` 100              -- 棚の板からの高さ
        c1 = case cols V.! px of { Just (h, a) | up < h -> mixCol yoru (255, 240, 210) a; _ -> yoru }
        d = sqrt ((i2d px * 4 + 2 - 1100.8) ** 2 + (i2d y + 40) ** 2) / 768
        (r3, g3, b3) = mixCol c1 (250, 206, 120) (0.2 * max 0 (1 - d))
        q v = fromIntegral (jsRound (f2d v)) :: Word8

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ boxA 255 brass 0 18 12 28, say t 30 41 hoshi 21 L, sayFit s 30 70 dimy 14 L (envW env - 60) ]

note :: Env -> RGB -> String -> Picture       -- 左下の 1 行
note env c s = sayFit s 30 (envH env - 14) c 14 L (envW env - 450)

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 222) (envH env - 14) (if on then gold else dimy) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> Picture     -- 1 枚の紙（最後は見出し）
sheet x y w h ttl = Pictures [ roundA 60 (0, 0, 0) 8 (x + 4) (y + 5) w h, roundA 255 kami 8 x y w h, if null ttl then Blank else sayFit ttl (x + 16) (y + 25) ink 14 L (w - 26) ]

type Box = (Float, Float, Float, Float)       -- 左・上・幅・高さ

inBox :: (Float, Float) -> Box -> Bool        -- 点が四角の中か
inBox (mx, my) (x, y, w, h) = mx >= x && my >= y && mx < x + w && my < y + h

mouseP :: Env -> (Float, Float)               -- いまのマウスの位置（p5.js の mouseX, mouseY）
mouseP env = mouseXY env (envMouse env)

flatBox :: Float -> RGB -> Box -> Picture     -- 塗った四角（かどはまるくない）
flatBox a c (x, y, w, h) = Color (colA a c) (Polygon [(x, y), (x + w, y), (x + w, y + h), (x, y + h)])

cutBox :: Box -> Box -> Maybe Box             -- 四角どうしの重なり
cutBox (x, y, w, h) (p, q, r, s) = let { l = max x p; t = max y q; e = min (x + w) (p + r); b = min (y + h) (q + s) } in if e > l && b > t then Just (l, t, e - l, b - t) else Nothing

frameBox :: Float -> Float -> RGB -> Box -> Picture     -- 四角の枠（透明度、太さ）
frameBox a wt c (x, y, w, h) = Color (colA a c) (Pictures [ Polygon [(p, q), (p + r, q), (p + r, q + s), (p, q + s)] | (p, q, r, s) <- [(x - k, y - k, w + wt, wt), (x - k, y + h - k, w + wt, wt), (x - k, y + k, wt, h - wt), (x + w - k, y + k, wt, h - wt)] ])
  where k = wt / 2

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
chipBoxes :: [String] -> Float -> Float -> [Box]
chipBoxes items x y = [ (l, y, w, 28) | (l, w) <- zip (scanl (\a w -> a + w + 8) x ws) ws ]
  where ws = [ textW (show i ++ " " ++ s) 14 + 24 | (i, s) <- zip [1 :: Int ..] items ]

drawChips :: [String] -> Int -> Float -> Float -> Picture     -- sel = 選んでいる番号（0 から）
drawChips items sel x y = Pictures [ Pictures [ roundA 255 (if i == sel then brass else (44, 56, 86)) 14 l t w h, say (show (i + 1) ++ " " ++ s) (l + 12) (t + 19) (if i == sel then ink else hoshi) 14 L ] | (i, (s, (l, t, w, h))) <- ixs (zip items (chipBoxes items x y)) ]

chipHit :: [String] -> Float -> Float -> (Float, Float) -> Maybe Int     -- クリックした札
chipHit items x y p = listToMaybe [ i | (i, b) <- ixs (chipBoxes items x y), inBox p b ]
-- ---- 地図の見え方：画面のまん中に見える点 (vx, vy) と、拡大率 vk（1 の長さが何ピクセルか）。Win = 窓（左・上・幅・高さ）
data Vw = Vw { vx, vy, vk :: !Double }
type Win = (Double, Double, Double, Double)

toScr, toMap :: Vw -> Win -> Double -> Double -> (Double, Double)
toScr v (l, t, w, h) x y = (l + w / 2 + (x - vx v) * vk v, t + h / 2 + (y - vy v) * vk v)
toMap v (l, t, w, h) sx sy = (vx v + (sx - l - w / 2) / vk v, vy v + (sy - t - h / 2) / vk v)

zoomAt :: Vw -> Win -> Double -> Double -> Double -> Double -> Double -> Vw   -- 画面の点 (sx, sy) の下にある所を動かさずに、f 倍に拡大（拡大率は lo〜hi）
zoomAt v b@(l, t, w, h) sx sy f lo hi = Vw (px - (sx - l - w / 2) / k) (py - (sy - t - h / 2) / k) k
  where { (px, py) = toMap v b sx sy; k = clampv (vk v * f) lo hi }

boxOf :: Win -> Box
boxOf (x, y, w, h) = (d2f x, d2f y, d2f w, d2f h)

wheelOf :: Event -> Maybe Double              -- ホイール 1 目盛りぶんの拡大
wheelOf ev = case ev of
  EventKey (MouseButton WheelUp) Down _ _ -> Just (exp 0.12)
  EventKey (MouseButton WheelDown) Down _ _ -> Just (exp (-0.12))
  _ -> Nothing
lampShape :: Float -> Float -> Float -> Double -> RGB -> Picture         -- 机のランプ。(x, y) = 台の下、s = 高さ、lit = 明るさ 0〜1
lampShape x y s lit c = Pictures
  [ softDot x (y - s * 0.66) (s * 1.5) c (0.55 * lit), seg 255 (s * 0.05) brass x y x (y - s * 0.7), ell 255 brass x y (s * 0.5) (s * 0.1)
  , polyA 255 (mixCol (40, 70, 58) c (0.25 + 0.6 * lit)) [(x - s * 0.2, y - s), (x + s * 0.2, y - s), (x + s * 0.36, y - s * 0.62), (x - s * 0.36, y - s * 0.62)], ell (60 + 195 * d2f lit) c x (y - s * 0.62) (s * 0.7) (s * 0.07) ]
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
-- ---- 共通のキーと、音の入り切り
data Com = Com { cAuto, cOn, cUsed, cQuit :: !Bool }     -- 自動デモ中か、音が入っているか、音を 1 度でも入れたか

com0 :: Com
com0 = Com True False False False

firstClick :: Com -> Com                      -- 最初のクリックで音が入る
firstClick c = if cUsed c then c else c { cOn = True, cUsed = True }

toggleSound :: Com -> Com
toggleSound c = c { cOn = not (cOn c), cUsed = True }

soundBadge :: Env -> Com -> Picture
soundBadge env c = say (if cOn c then "Sound: on (Q: off)" else if cUsed c then "Sound: off (Q: on)" else "Sound: off (click or Q: on; start with a low volume)") 30 (envH env - 14) (if cOn c then hoshi else dimy) 14 L

-- ---- 音の道具：波を計算して、一時フォルダーの WAV に書いてから鳴らす（Art.Sound の再生コマンドを使う）。全体の音量は小さめ
-- Buf 波・標本化周波数・音量・何秒後か　　Tone 成分・何秒後か・長さ・立ち上がり・音量
-- Bank 成分・いまの時刻・長さ・音量：鳴りつづける音の 1 かけら（かけらを順に鳴らす）　　Loop 波・標本化周波数・いまの時刻・長さ・音量：くり返す波の 1 かけら
data Snd = Buf Sig Double Double Double
         | Tone [(Double, Double)] Double Double Double Double
         | Bank [(Double, Double)] Double Double Double
         | Loop Sig Double Double Double Double

master :: Double                              -- ★ 全体の音量（0.1 以下にしておく）
master = 0.08

fadeC :: Double                               -- 鳴りつづける音のかけらの、はじめと終わりの、なめらかな部分 [秒]
fadeC = 0.06

sndCount :: IORef Int                         -- WAV は 48 個を順番に使いまわす（ファイルがふえつづけないように）
sndCount = unsafePerformIO (newIORef 0)
{-# NOINLINE sndCount #-}

-- 音が入っているときだけ鳴らす（自動テスト中は何もしない）。1 回に渡された音は、時刻のずれもふくめて 1 つの波にまぜてから鳴らす
playAll :: Com -> [Snd] -> IO ()
playAll c ss = unless (isTestMode || not (cOn c) || null ss) (playMix ss)

wakeSound :: Com -> Com -> IO ()              -- 音が入ったとき：無音を 1 つ鳴らして、一時フォルダーを用意する
wakeSound a b = when (cOn b && not (cOn a)) (playTone 22050 0 0.01 Sine)

runW :: (w -> Com) -> w -> (w, [Snd]) -> IO w  -- 新しい世界と、鳴らす音の一覧を受け取って、音を鳴らす
runW com old (w, ss) = w `seq` (wakeSound (com old) (com w) >> playAll (com w) ss >> pure w)

playMix :: [Snd] -> IO ()
playMix ss = do
  k <- atomicModifyIORef' sndCount (\n -> ((n + 1) `mod` 48, n + 1))
  tmp <- fmap (fromMaybe "/tmp") (lookupEnv "TMPDIR")
  -- playTone は「波形_周波数_音量_長さ.wav」があればそれを鳴らすので、同じ名前で自分の波を置く。
  -- 22050 Hz の正弦波は 22050 Hz の標本化では無音なので、置けなかったときも変な音は出ない
  let vk = i2f k / 100
      q v = show (round (v * 100 :: Float) :: Int)
      path = tmp ++ "/haskell-art-sound/Sine_" ++ q 22050 ++ "_" ++ q vk ++ "_" ++ q 0.01 ++ ".wav"
      put n = do                              -- 一時フォルダーがまだないときは、少し待ってやりなおす
        r <- try (BL.writeFile path (BB.toLazyByteString (mixWav ss))) :: IO (Either SomeException ())
        case r of { Left _ | n > (0 :: Int) -> threadDelay 60000 >> put (n - 1); _ -> pure () }
  _ <- forkIO (put 5 >> playTone 22050 vk 0.01 Sine)
  pure ()

mixWav :: [Snd] -> BB.Builder                 -- まぜる（標本化周波数は、はじめの音のものにそろえる。ちがうときは近い点を使う）
mixWav ss = case map render ss of
  [] -> mempty
  rs@((_, fs, _, _) : _) ->
    let ones = [ (U.length x, x, r / fs, vol, floorI (late * fs)) | (x, r, vol, late) <- rs ]
        n = foldl' max 0 [ d + floorI (i2d l / st) | (l, _, st, _, d) <- ones ]
        get l x st i = let j = if st == 1 then i else floorI (i2d i * st) in if j >= 0 && j < l then U.unsafeIndex x j else 0
        y = U.generate n (\i -> sumOf [ vol * get l x st (i - d) | (l, x, st, vol, d) <- ones ])
        top = U.foldl' (\a v -> max a (abs v)) 1.2 y     -- 大きくなりすぎるときは、割れないように全体を小さくする
    in wavOf (U.map (* (1.2 / top)) y) fs

render :: Snd -> (Sig, Double, Double, Double)   -- (波, 標本化周波数, 音量, 何秒後か)
render s = case s of
  Buf x fs vol late -> (x, fs, min 0.8 vol, late)
  Tone ps late dur atk vol ->                 -- atk 秒で立ち上がり、ゆっくり半分へ、最後は 0 へ
    let n = floorI (22050 * (dur * 1.4 + 0.1))
        tot = sumOf (map snd ps)
        t1 = max atk (dur * 0.8)
        body t = if t < atk then t / atk else 0.5 + 0.5 * exp ((atk - t) / (dur * 0.3))
        env t = if t < t1 then body t else body t1 * exp ((t1 - t) / (dur * 0.06 + 0.01))
        qs = U.fromList [ (2 * pi * f / 22050, a / tot) | (f, a) <- ps, f <= 9000 ]
    in (U.generate n (\i -> env (i2d i / 22050) * mixAt qs (i2d i)), 22050, if tot > 0 then min 0.6 vol else 0, late)
  Bank ps now len vol ->
    let n = floorI (22050 * (len + fadeC))
        tot = sumOf (map snd ps)
        qs = U.fromList [ (2 * pi * f / 22050, a / tot) | (f, a) <- ps, f <= 9000 ]
        i0 = i2d (floorI (now * 22050))       -- 時刻にそろえた位相なので、うなりの続きが次のかけらにつながる
    in (U.generate n (\i -> seam n 22050 i * mixAt qs (i0 + i2d i)), 22050, if tot > 0 then min 0.6 vol else 0, 0)
  Loop x fs now len vol ->
    let { n = floorI (fs * (len + fadeC)); m = max 1 (U.length x); i0 = floorI (now * fs) } in (U.generate n (\i -> if U.null x then 0 else seam n fs i * x U.! ((i0 + i) `mod` m)), fs, min 0.8 vol, 0)
  where
    mixAt qs i = U.foldl' (\q (w, a) -> q + a * sin (w * i)) 0 qs
    seam n fs i = clampv (min (i2d i) (i2d (n - 1 - i)) / (fadeC * fs)) 0 1

wavOf :: Sig -> Double -> BB.Builder          -- 16 ビット・モノラルの WAV
wavOf x fs = mconcat
  [ BB.string7 "RIFF", w32 (36 + bytes), BB.string7 "WAVEfmt ", w32 16, BB.word16LE 1, BB.word16LE 1, w32 rate, w32 (rate * 2), BB.word16LE 2, BB.word16LE 16
  , BB.string7 "data", w32 bytes, U.foldr (\v r -> BB.int16LE (fromIntegral (jsRound (32000 * soft (v * master)))) <> r) mempty x ]
  where
    rate = floorI fs
    bytes = 2 * U.length x
    w32 = BB.word32LE . fromIntegral
    soft v = clampv v (-0.1) 0.1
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
