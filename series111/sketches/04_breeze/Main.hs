-- ============================================
-- 04 そよ風のゆらぎ ─ 一定・でたらめ（白）・1/f の 3 種類の風で、すだれと風鈴をゆらす。平均の強さと、ゆれの大きさは同じにそろえた。
-- ちがうのは「ゆれの並び方」だけで、パワースペクトルの傾きが 0（白）と −1（1/f）になる。一定の風にはゆれがなく、傾きは決められない。
-- 「1/f の風は快い」と言えるかは、評価を集めて調べる問題。合成の世界 1（差がない）と世界 2（差がある）を、対応のある t 検定で見分ける。
-- すだれと風鈴は、風に押される振り子（RK4、刻み 1/120 秒）。
-- 1〜3 風　↑↓ 風の強さ　Z 世界を変える　N 評価をやり直す　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Exception (evaluate)
import Control.Monad.ST (runST)
import Data.Bits (setBit, shiftR, testBit, xor, (.&.), (.|.))
import Data.List (foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

windN, raters, blinds :: Int                  -- 風の列の長さ、評価者の数、すだれの縦の列の数
windN = 4096
raters = 16
blinds = 13

windFs, stepS, swing, effect, tCrit :: Double
windFs = 8                                    -- 1 秒あたりの数
stepS = 1 / 120                               -- 振り子の刻み [秒]
swing = 0.3                                   -- ★ ゆれの大きさ（平均 1 に対する標準偏差）
effect = 0.9                                  -- ★ 世界 2 で、1/f の風に植えつけた「好み」の上乗せ（−3〜3 の評価で）
tCrit = 2.131                                 -- t 検定の境目（自由度 15、両側 5 %）

windName :: Int -> String
windName k = at' ["steady wind", "random wind (white)", "1/f wind"] k ""

windCol :: Int -> RGB
windCol k = at' [mixCol kigi ink 0.2, aiiro, tatami] k ink

makeWind :: Int -> Int -> Sig                 -- 平均 1 の風。0 一定、1 白、2 1/f。周波数 f の成分に f^(−β/2) をかけて逆フーリエ変換
makeWind 0 _ = U.replicate windN 1
makeWind kind seed = U.map (\v -> 1 + swing * (v - m) / s) x
  where
    be = i2d (kind - 1)
    g = withSeed (400 + 10 * seed + kind) (randnVec (2 * (windN `div` 2 - 1)))
    amp k = i2d k ** (-be / 2)
    part o k | k == 0 || k == windN `div` 2 = 0
             | otherwise = let j = min k (windN - k) in amp j * g U.! (2 * (j - 1) + o)
    (x, _) = fftRun (U.generate windN (part 0)) (U.generate windN (\k -> if k > windN `div` 2 then negate (part 1 k) else part 1 k))
    m = U.foldl' (+) 0 x / i2d windN
    s = sqrt (U.foldl' (\q v -> q + (v - m) * (v - m)) 0 x / i2d windN)

data Slope = Slope { sPts :: ![(Double, Double)], sC, sB :: !Double }

slopeOf :: Sig -> Slope                       -- 両対数のパワースペクトルに直線をあてはめる
slopeOf w = Slope pts (at' b 0 0) (at' b 1 0)
  where
    m = U.foldl' (+) 0 w / i2d (U.length w)
    (re, im) = fftRun (U.map (subtract m) w) (U.replicate windN 0)
    pts = go 4
    go a | a >= windN `div` 4 = []
         | otherwise = let { e = min (windN `div` 4) (max (a + 1) (jsRound (i2d a * 1.4))); s = sumOf [ (re U.! k) ^ (2 :: Int) + (im U.! k) ^ (2 :: Int) | k <- [a .. e - 1] ] }
                       in (logBase 10 (sqrt (i2d (a * (e - 1))) * windFs / i2d windN), logBase 10 (s / i2d (e - a) / i2d windN)) : go e
    (b, _) = fitLsq [ [1, p] | (p, _) <- pts ] (map snd pts)

winds :: V.Vector Sig
winds = V.fromList [ makeWind k 5 | k <- [0, 1, 2] ]

slopes :: [Slope]                             -- 白と 1/f の傾き（1 回だけ計算）
slopes = [ slopeOf (winds V.! k) | k <- [1, 2] ]

windAt :: Int -> Double -> Double
windAt k t = max 0 ((w U.! (i `mod` windN)) * (1 - f) + (w U.! ((i + 1) `mod` windN)) * f)
  where { w = winds V.! k; u = max 0 t * windFs; i = floorI u; f = u - i2d i }

type St = (Double, Double)                    -- 振り子の角度と角速度

rk4 :: Double -> Double -> Double -> Double -> St -> St   -- 振り子 1 つを 1 刻み進める：θ'' = −w2·sinθ − c·θ' + push·cosθ
rk4 push w2 c dt (a0, b0) = (a0 + dt / 6 * (ka1 + 2 * ka2 + 2 * ka3 + ka4), b0 + dt / 6 * (kb1 + 2 * kb2 + 2 * kb3 + kb4))
  where
    f a b = (b, negate w2 * sin a - c * b + push * cos a)
    (ka1, kb1) = f a0 b0
    (ka2, kb2) = f (a0 + dt / 2 * ka1) (b0 + dt / 2 * kb1)
    (ka3, kb3) = f (a0 + dt / 2 * ka2) (b0 + dt / 2 * kb2)
    (ka4, kb4) = f (a0 + dt * ka3) (b0 + dt * kb3)

data Panel = Panel { pA, pB :: ![Double], pT :: !Double }

panel :: Int -> Int -> Panel                  -- 合成の評価者 16 人が、白と 1/f の風に点をつける
panel w seed = Panel a b (m / (s / sqrt n))
  where
    rs = withSeed (40000 + 13 * seed + w) (replicateR raters (do { me <- fmap (* 0.8) randn; p <- randn; q <- randn; pure (0.4 + me + 0.7 * p, 0.4 + me + 0.7 * q + (if w == 1 then effect else 0)) }))
    (a, b) = (map fst rs, map snd rs)
    d = zipWith (-) b a
    m = meanOf d
    n = i2d raters
    s = sqrt (varOf d * n / (n - 1))

hist :: [([Int], Double)]                     -- 世界ごとに、実験を 400 回したときの t の分布と、「差がある」と出る割合
hist = [ ([ length (filter ((== i) . binOf) ts) | i <- [0 .. 23] ], i2d (length (filter ((> tCrit) . abs) ts)) / 400) | w <- [0, 1], let ts = [ pT (panel w (5000 + s)) | s <- [0 .. 399] ] ]
  where binOf v = clampI (floorI ((v + 4) / 0.5)) 0 23

data World = World
  { sel, world, seed :: !Int, gust, clock, tm, acc :: !Double, sts :: ![St]   -- sts：すだれ 13 本と風鈴の短冊
  , rings :: ![Double], trace :: ![(Double, Double)], wasHit :: !Bool, pan :: !Panel, auto :: !Bool }

start04 :: World
start04 = foldl' (\w _ -> advance (1 / 60) w) (World 2 0 1 1 0 0 0 (replicate (blinds + 1) (0.1, 0)) [] [] False (panel 0 1) True) [1 .. 1200 :: Int]

advance :: Double -> World -> World           -- すだれと風鈴を dt 秒進める
advance dt w0 = w1 { rings = filter (> tm w1 - 20) (rings w1), trace = takeWhile ((> tm w1 - 20) . fst) ((tm w1, windAt (sel w1) (tm w1) * gust w1) : trace w1) }
  where
    w1 = sub w0 { acc = acc w0 + dt }
    sub w | acc w < stepS = w
          | otherwise =
              let t = tm w + stepS
                  st = forceS [ if i < blinds then rk4 (3.2 * v * v) 9 1.4 stepS s else rk4 (9 * v * v) 26 1.1 stepS s | (i, s) <- ixs (sts w), let v = windAt (sel w) (t - i2d i * 0.07) * gust w ]
                  hit = abs (fst (at' st blinds (0, 0)) - 0.33 * gust w * gust w) > 0.085
              in sub w { acc = acc w - stepS, tm = t, sts = st, wasHit = hit, rings = if hit && not (wasHit w) then t : rings w else rings w }
    forceS xs = foldl' (\u (a, b) -> a `seq` b `seq` u) () xs `seq` xs

main :: IO ()
main = runSketch (sketch "111-04 Breeze: does 1/f feel good?" start04)
  { skBack = col yuka
  , skStart = \_ -> do
      printSelfTest selfTest
      _ <- evaluate (sumOf (map sB slopes) + sumOf (map (\(b, r) -> r + i2d (sum b)) hist))
      evaluate start04
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "breeze" env (scene env w) >> pure w
      k -> pure (onKey k w) }

step :: Double -> World -> World
step dt w = advance dt (if auto w then setWorld ((floorI (c / 12)) `mod` 2) w { clock = c, sel = at' [2, 1, 0] (floorI (c / 8) `mod` 3) 2 } else w)
  where c = clock w + dt

setWorld :: Int -> World -> World
setWorld k w = if k == world w then w else w { world = k, pan = panel k (seed w) }

onKey :: Btn -> World -> World
onKey k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start04
  ArrU -> m { gust = min 1.4 (gust w + 0.1) }
  ArrD -> m { gust = max 0.4 (gust w - 0.1) }
  Ch 'z' -> setWorld (1 - world w) m
  Ch 'n' -> m { seed = seed w + 1, pan = panel (world w) (seed w + 1) }
  _ | d >= 1 && d <= 3 -> m { sel = d - 1 }
  _ -> w
  where { m = w { auto = False }; d = digitOf k }

scene :: Env -> World -> Picture
scene env w = view env (
  [ yukaBg env
  , hudTitle env "The flicker of a breeze" "1-3 wind   UP DOWN strength   Z change the world   N new ratings   A auto   R restart   S save"
  , porch x y wd h w, frameP x y wd h
  -- ---- 下：風の強さの記録（20 秒）
  , say (windName (sel w) ++ ": strength over the last 20 s") x (ty - 9) (windCol (sel w)) 15 L, panelR 10 x ty wd th
  , linePA 255 2.5 (windCol (sel w)) [ (tX t, ty + th - 8 - d2f (clampv (v / 3.2) 0 1) * (th - 16)) | (i, (t, v)) <- ixs (trace w), i `mod` 3 == 0 ] ]
  ++ [ dotA 255 kaki (tX r) (ty + 10) 7 | r <- rings w ]
  ++ [ say ("dots: the wind bell rang (" ++ show (length (rings w)) ++ " times in 20 s)") (x + wd - 12) (ty + th - 10) kaki 14 R
  -- ---- 右上：スペクトルの傾き
     , plotAxes g "" "power against swings per second (both log)" [] [] ]
  ++ [ Pictures ([ dotA a (windCol k) (gX g p) (gY g q) (if on then 8 else 5) | (p, q) <- sPts f ] ++ [seg a (if on then 3 else 1.5) (windCol k) (gX g (-2.1)) (gY g (sC f - 2.1 * sB f)) (gX g 0.3) (gY g (sC f + 0.3 * sB f))])
     | (k, f) <- zip [1, 2] slopes, let { on = k == sel w; a = if on then 255 else 90 } ]
  ++ [ say (if sel w > 0 then "measured slope " ++ fmtN (at' (map sB slopes) (sel w - 1) 0) 2 ++ " (design: " ++ (if sel w == 1 then "0" else "-1") ++ ")" else "steady: no swing, so the slope is undefined") rx (gy g + gh g + 26) (windCol (sel w)) 15 L
  -- ---- 右下：合成の評価と t 検定
     , say ("Synthetic world " ++ show (world w + 1) ++ ": " ++ (if world w == 1 then "a difference in liking" else "no difference in liking")) rx q kaki 16 L, panelR 10 rx (q + 14) half hh ]
  ++ [ Pictures [seg 170 1.5 (if b > a then tatami else kuwa) (rx + half * 0.25) (pY a) (rx + half * 0.75) (pY b), dotA 255 aiiro (rx + half * 0.25) (pY a) 7, dotA 255 tatami (rx + half * 0.75) (pY b) 7] | (a, b) <- zip (pA (pan w)) (pB (pan w)) ]
  ++ [ say "white" (rx + half * 0.25) (q + hh + 6) aiiro 14 C, say "1/f" (rx + half * 0.75) (q + hh + 6) tatami 14 C, panelR 10 hx (q + 14) hw hh ]
  ++ [ boxA 255 (if abs (-3.75 + 0.5 * i2d i) > tCrit then kaki else linec) (hx + 8 + i2f i * (hw - 16) / 24) (q + hh - 12 - bh) ((hw - 16) / 24 - 1) bh | (i, b) <- ixs bins, let bh = i2f b / i2f (max 1 (foldl' max 1 bins)) * (hh - 50) ]
  ++ [ seg 255 2.5 ink tx (q + 24) tx (q + hh - 12), sayFit "t in 400 experiments" (hx + 8) (q + hh + 6) dimc 14 L (hw - 14)
     , say ("this time: t = " ++ fmtN (pT (pan w)) 2 ++ (if abs (pT (pan w)) > tCrit then "  -> \"different\"" else "  -> cannot say different")) rx (q + hh + 40) ink 15 L
     , sayBox (if world w == 1 then "A real difference: found in " ++ pc ++ " % of 400 experiments. Sometimes it is missed."
               else "No difference, yet " ++ pc ++ " % of 400 experiments say \"different\" (the 5 % error we chose). One result is not enough.") rx (q + hh + 62) rw dimc
     , autoBadge env (auto w), drawSelfTest env ])
  where
    (x, y, wd, h) = (40, 90, envW env * 0.54, envH env * 0.62)
    ty = y + h + 34
    th = envH env - ty - 48
    tX t = x + wd - d2f ((tm w - t) / 20) * wd
    rx = x + wd + 60
    rw = envW env - rx - 40
    g = G rx 122 rw (envH env * 0.25) (-2.3) 0.4 (-4) 1.4
    q = gy g + gh g + 64
    hh = envH env * 0.2
    half = rw * 0.44
    pY v = q + 14 + hh - 28 - d2f ((clampv v (-2.5) 4 + 2.5) / 6.5) * (hh - 42)
    hx = rx + half + 16
    hw = rw - half - 16
    (bins, rate) = at' hist (world w) ([], 0)
    pc = fmtN (rate * 100) 0
    tx = hx + 8 + d2f (clampv ((pT (pan w) + 4) / 12) 0 1) * (hw - 16)

porch :: Float -> Float -> Float -> Float -> World -> Picture   -- 縁側・すだれ・風鈴・庭
porch x y w h wd = clipBox x y w h 16 (
  [ hills x y w (h * 0.78) 1, gradBox x (y + h * 0.76) w (h * 0.24) (214, 176, 122) (184, 142, 92) ]
  ++ [ seg 120 1.5 (150, 112, 70) x q (x + w) q | i <- [1 .. 4], let q = y + h * (0.76 + 0.05 * i) ]
  ++ [ linePA 255 3 (mixCol tatami (70, 100, 50) (i2d (i `mod` 3) / 3)) (bez 5 (px, base) (px, base - gl * 0.5) tip tip)
     | i <- [0 .. 25], let { px = x + w * (i2f i + 0.5) / 26; a = ang ((i * blinds) `div` 26); base = y + h * 0.77; gl = h * (0.1 + 0.05 * sin (i2f i * 2.4)); tip = (px + gl * sin (a * 1.3), base - gl * cos (a * 1.3)) } ]
  ++ [ linePA 205 4.2 (mixCol (206, 178, 122) (150, 120, 70) ((0.5 + 0.5 * sin (i2d r * 2.1)) * 0.5 + clampv (f2d (ang (blinds `div` 2)) - 0.3) 0 0.4))
         [ (x + w * 0.06 + w * 0.56 * i2f i / i2f (blinds - 1) + k * sin (a * sw) * 0.5, y + h * 0.04 + k * cos (a * sw)) | i <- [0 .. blinds - 1], let a = ang i ]
     | r <- [0 .. 33 :: Int], let { u = i2f r / 33; k = h * 0.64 * u; sw = 0.35 + 0.65 * u } ]
  ++ [ boxA 255 (mixCol kigi ink 0.3) x y w (h * 0.04), seg 255 1.5 ink cx (y + h * 0.04) cx (cy - 34) ]
  ++ [ ringAt (200 * d2f (1 - u / 1.6)) 2.5 kaki cx cy (80 + d2f u * 210) | ago < 1.6, k <- [0, 1, 2], let u = ago - k * 0.16, u > 0 ]
  ++ [ polyA 200 (214, 236, 240) bowl, linePA 255 2 (120, 160, 176) (bowl ++ take 1 bowl)
     , ell 255 (222, 90, 60) (cx - 13) (cy - 14) 17 9, polyA 255 (222, 90, 60) [(cx - 5, cy - 14), (cx + 3, cy - 20), (cx + 3, cy - 8)], ell 255 (222, 120, 60) (cx + 17) (cy - 1) 12 7
     , seg 255 1.5 ink cx cy tx ty
     , turnAt tx ty (f2d (negate aB)) [ roundA 255 (252, 247, 236) 3 (-15) 0 30 82, boxA 255 (windCol (sel wd)) (-15) 60 30 12 ]
     , critter (x + w * 0.73) (y + h * 0.965) (h * 0.25) (226, 184, 134) calm { look = (0.4, -1), blink = blinkAt (tm wd) 4 } ])
  where
    ang i = d2f (fst (at' (sts wd) i (0, 0)))
    (cx, cy) = (x + w * 0.8, y + h * 0.27)
    aB = ang blinds
    ago = maybe 9 (tm wd -) (listToMaybe (rings wd))
    bowl = arcPts cx cy 78 78 (pi * 0.86) (pi * 2.14)
    (tx, ty) = (cx + 84 * sin aB, cy + 84 * cos aB)

-- ---------- やってみよう ----------
-- 1. 1・2・3 で、すだれの動きをくらべよう。平均の強さは同じなのに、何がちがう？
-- 2. 世界 1（差がない）で N を何度も押そう。「差がある」と出てしまう回は、何回に 1 回？
-- 3. ★ effect を 0.3 にすると、世界 2 の差はどれくらい見つかる？ ★ raters を増やすなら、tCrit も表で調べて変えよう
-- 4. 「1/f だから快い」という宣伝を見たら、どんなデータを見せてもらいたい？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("白の傾きは 0、1/f の傾きは −1（それぞれ ±0.2。平均 " ++ joinWith "、" (map jsN b) ++ "）", near (at' b 0 9) 0 0.2 && near (at' b 1 9) (-1) 0.2)
  , ("3 つの風の平均は 1、白と 1/f のゆれの大きさは同じ", and [ near (mean1 w) 1 1e-9 && near (sqrt (var1 w)) swing 1e-9 | a <- ws, w <- a ] && var1 (makeWind 0 1) == 0)
  , ("差がない世界：1000 回のうち「差がある」と出るのは 5 % ± 2.5 %（" ++ fmtN (i2d (hits 0) / 10) 1 ++ " %）", near (i2d (hits 0) / 1000) 0.05 0.025)
  , ("差がある世界：75 % 以上で差が見つかる（" ++ fmtN (i2d (hits 1) / 10) 0 ++ " %）", hits 1 > 750)
  , ("小さなゆれの振り子は、式の答えと合う（RK4、5 秒）", maxOf (zipWith (\i (a, _) -> abs (a - free (i2d i * stepS))) [1 :: Int ..] small) < 1e-5 && length small == 600 && all ((> 0) . abs . fst) (take 1 (reverse small)))
  , ("一定の風では、tan θ = 押す力 ÷ もどす力 の角度で止まる", near (tan (fst still)) (3.2 / 9) 1e-6 && near (snd still) 0 1e-6)
  , ("同じ種なら同じ風、ちがう種ならちがう風", near (makeWind 2 3 U.! 77) (makeWind 2 3 U.! 77) 1e-12 && abs (makeWind 2 3 U.! 77 - makeWind 2 4 U.! 77) > 1e-6) ]
  where
    ws = [ [ makeWind k s | s <- [1 .. 4] ] | k <- [1, 2] ]
    b = [ meanOf (map (sB . slopeOf) a) | a <- ws ]
    jsN v = concatMap (\c -> if c == '-' then "−" else [c]) (fmtN v 2)
    mean1 w = U.foldl' (+) 0 w / i2d (U.length w)
    var1 w = let m = mean1 w in U.foldl' (\q v -> q + (v - m) * (v - m)) 0 w / i2d (U.length w)
    hits w = length [ () | s <- [0 .. 999 :: Int], abs (pT (panel w s)) > tCrit ]
    small = take 600 (drop 1 (iterate (rk4 0 9 1.4 stepS) (0.02, 0)))
    wd = sqrt (9 - 1.4 * 1.4 / 4)
    free t = 0.02 * exp (-1.4 * t / 2) * (cos (wd * t) + 1.4 / 2 / wd * sin (wd * t))
    still = foldl' (\s _ -> let r@(!_, !_) = rk4 3.2 9 1.4 stepS s in r) (0, 0) [1 .. 4000 :: Int]

-- ==================================================
-- ここから下は「心地よさの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（縁側の午後：日に焼けた木、畳のみどり、藍の日かげ、柿の実）
type RGB = (Float, Float, Float)

yuka, ink, tatami, kigi, aiiro, kaki, kuwa, okc, badc, dimc, panelc, linec :: RGB
yuka = (241, 231, 211)                        -- 背景（日に焼けた木）
ink = (40, 46, 70)                            -- 文字（濃い藍）
tatami = (116, 142, 78)
kigi = (188, 146, 96)
aiiro = (62, 86, 138)
kaki = (214, 102, 46)
kuwa = (146, 98, 120)
okc = (52, 116, 74)
badc = (190, 38, 38)
dimc = (110, 100, 92)
panelc = (252, 247, 236)
linec = (214, 199, 170)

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

-- 縁側の床板と、斜めに入る日ざし（ふつうの大きさのときは 1 回だけ作って使いまわす）
yukaBg :: Env -> Picture
yukaBg env = if envW env == 1280 && envH env == 800 then bg1280 else floorBg (envW env) (envH env)

bg1280 :: Picture
bg1280 = floorBg 1280 800

floorBg :: Float -> Float -> Picture
floorBg w h = Pictures (gradPoly 60 (0, 0) (w, h) (col . tone) [(0, 0), (w, 0), (w, h), (0, h)] : [ Color (colA 33 (170, 134, 88)) (Line [(0, y), (w, y)]) | y <- takeWhile (< h) (iterate (+ 62) 46) ])
  where over t c = mixCol yuka c t
        c0 = over 0.95 (255, 248, 226)
        c1 = over 0.3 (244, 230, 200)
        c2 = over 0.55 (206, 182, 142)
        tone t = if t < 0.55 then mixCol c0 c1 (t / 0.55) else mixCol c1 c2 ((t - 0.55) / 0.45)

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ boxA 255 kaki 0 20 12 26, say t 30 41 ink 21 L, sayFit s 30 66 dimc 14 L (envW env - 60) ]

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: back to auto)") (envW env - 234) (envH env - 14) (if on then kaki else dimc) 14 R

frameP :: Float -> Float -> Float -> Float -> Picture     -- 絵のまわりの細い枠
frameP = frameR 1 linec 16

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
-- ---- 高速フーリエ変換（長さは 2 のべき乗）
fftTab :: V.Vector (Sig, Sig)                 -- 回転の表：k 番目は長さ 2^k 用（使うときに 1 回だけ作られる）
fftTab = V.generate 20 (\k -> let { n = 2 ^ k :: Int; a j = 2 * pi * i2d j / i2d n } in (U.generate (n `div` 2) (cos . a), U.generate (n `div` 2) (negate . sin . a)))

fftRun :: Sig -> Sig -> (Sig, Sig)            -- 実部と虚部 → フーリエ変換の実部と虚部
fftRun re0 im0 = runST (do
  let n = U.length re0
      lg = length (takeWhile (< n) (iterate (* 2) 1))
      (wr, wi) = fftTab V.! lg
      rev i = foldl' (\r b -> if testBit i b then setBit r (lg - 1 - b) else r) 0 [0 .. lg - 1] :: Int
      perm = U.generate n rev
  re <- U.unsafeThaw (U.unsafeBackpermute re0 perm)
  im <- U.unsafeThaw (U.unsafeBackpermute im0 perm)
  let stage !h | h >= n = pure ()
               | otherwise = blocks h (n `div` (2 * h)) 0 >> stage (2 * h)
      blocks !h !sk !i | i >= n = pure ()
                       | otherwise = fly h sk i 0 >> blocks h sk (i + 2 * h)
      fly !h !sk !i !k
        | k >= h = pure ()
        | otherwise = do
            let { !a = i + k; !b = a + h; !q = k * sk; !c = U.unsafeIndex wr q; !s = U.unsafeIndex wi q }
            rb <- M.unsafeRead re b
            ib <- M.unsafeRead im b
            ra <- M.unsafeRead re a
            ia <- M.unsafeRead im a
            let { !xr = rb * c - ib * s; !xi = rb * s + ib * c }
            M.unsafeWrite re b (ra - xr)
            M.unsafeWrite im b (ia - xi)
            M.unsafeWrite re a (ra + xr)
            M.unsafeWrite im a (ia + xi)
            fly h sk i (k + 1)
  stage 1
  (,) <$> U.unsafeFreeze re <*> U.unsafeFreeze im)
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
-- ---- 絵の道具：生きもの・庭
-- まるい生きもの。(x, y) = 足もと、s = 体の高さ。look 目の向き、blink まばたき 0〜1、sq つぶれ、open 口、arm 左右の手の上がり
data Pose = Pose { look :: (Double, Double), blink, sq, open :: Double, arm :: (Double, Double) }

calm :: Pose
calm = Pose (0, 0) 0 0 0 (0, 0)

critter :: Float -> Float -> Float -> RGB -> Pose -> Picture
critter x y s c o = Pictures (
  [ ell 36 (60, 50, 60) x (y + s * 0.02) (w * 1.15) (s * 0.13)
  , ell 255 dk (x - w * 0.24) (y - s * 0.02) (w * 0.26) (s * 0.1), ell 255 dk (x + w * 0.24) (y - s * 0.02) (w * 0.26) (s * 0.1) ]
  ++ [ capSeg 255 (s * 0.1) (mixCol c ink 0.18) (x + d * w * 0.42) (y - h * 0.42) (x + d * w * (0.6 - 0.05 * u)) (y - h * (0.3 + 0.42 * u)) | (d, a) <- [(-1, fst (arm o)), (1, snd (arm o))], let u = d2f (clampv a (-1) 1.2) ]
  ++ [ Color (col (mixCol lt c t)) (Polygon [ (x + px * w, y + py * h) | (px, py) <- ps ]) | (t, ps) <- bodyBands ]
  ++ [ ell 120 (255, 250, 238) x (y - h * 0.24) (w * 0.56) (h * 0.36), eye (-0.16), eye 0.16 ]
  ++ (if b > 0.5 then [ ell 255 (255, 255, 255) (ex + q * w) (ey - s * 0.02) (s * 0.024) (s * 0.024) | q <- [-0.15, 0.17] ] else [])
  ++ [ if m > 0.05 then ell 255 (mixCol kaki ink 0.35) ex (ey + s * 0.13) (s * (0.06 + 0.04 * m)) (s * 0.09 * m)
       else seg 255 (max 1.3 (s * 0.014)) ink (ex - s * 0.022) (ey + s * 0.125) (ex + s * 0.022) (ey + s * 0.125) ])
  where
    q0 = d2f (sq o)
    w = s * 0.86 * (1 + q0 * 0.5)
    h = s * (1 - q0)
    dk = mixCol c ink 0.45
    lt = mixCol c (255, 250, 236) 0.45
    lx = d2f (clampv (fst (look o)) (-1) 1)
    ly = d2f (clampv (snd (look o)) (-1) 1)
    ex = x + lx * w * 0.09
    ey = y - h * (0.66 - ly * 0.05)
    b = 1 - d2f (clampv (blink o) 0 0.92)
    m = d2f (clampv (open o) 0 1)
    eye q = ell 255 ink (ex + q * w) ey (s * 0.075) (s * 0.095 * b)

bodyBands :: [(Double, [(Float, Float)])]     -- 体の形（幅 1、高さ 1）を、ななめの色の帯に切ったもの（1 回だけ作る）
bodyBands = [ (clampv (f2d (t + 0.5 / n)) 0 1, q) | k <- [-2 .. 14 :: Int], let { t = i2f k / n; q = cutBy (\p -> t + 1.1 / n - tOf p) (cutBy (\p -> tOf p - t) body) }, length q > 2 ]
  where
    n = 12 :: Float
    tOf (x, y) = ((0.86 * x + 0.258) * 0.516 + y + 1) / 1.266
    body = init (bez 10 (-0.5, -0.28) (-0.52, -0.82) (-0.3, -1) (0, -1)) ++ init (bez 10 (0, -1) (0.3, -1) (0.52, -0.82) (0.5, -0.28)) ++ init (bez 10 (0.5, -0.28) (0.46, 0.03) (-0.46, 0.03) (-0.5, -0.28))

blinkAt :: Double -> Double -> Double         -- 周期 p 秒で、一瞬だけまばたき
blinkAt t p = if fmod t p < 0.12 then 1 else 0

hills :: Float -> Float -> Float -> Float -> Double -> Picture     -- 庭のむこうの山と木（lit = 明るさ 0〜1）
hills x y w h lit = Pictures (gradBox x y w h (k (188, 214, 220)) (k (246, 232, 200)) :
  [ under (k c) (y + h) [ (x + w * u, y + h * d2f (0.52 + q * 0.15 - 0.1 * sin (v * (5 + 3 * q) + q * 2.1) - 0.04 * sin (v * 17 + q))) | i <- [0 .. 40 :: Int], let { u = i2f i / 40; v = f2d u } ]
  | (q, c) <- [(0, (150, 178, 168)), (1, (126, 156, 112)), (2, (98, 128, 74))] ])
  where k c = mixCol (44, 52, 86) c lit
-- ---- 直線や曲線のあてはめ（最小二乗法）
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

fitLsq :: [[Double]] -> [Double] -> ([Double], [Double])   -- 最小二乗法：y ≒ Σ b_k·x_k → (係数 b, 係数の標準誤差)
fitLsq xs y = (b, se)
  where
    k = length (concat (take 1 xs))
    cols = [ U.fromList [ at' r i 0 | r <- xs ] | i <- [0 .. k - 1] ]
    yv = U.fromList y
    dotU u v = U.foldl' (+) 0 (U.zipWith (*) u v)
    a = [ forceD [ dotU p q | q <- cols ] | p <- cols ]
    b = solveLin a [ dotU p yv | p <- cols ]
    pr = foldl' (U.zipWith (+)) (U.replicate (length y) 0) [ U.map (* c) p | (c, p) <- zip b cols ]
    rss = U.foldl' (\s e -> s + e * e) 0 (U.zipWith (-) yv pr)
    s2 = rss / i2d (max 1 (length xs - k))
    se = [ sqrt (max 0 (s2 * at' (solveLin a [ if i == j then 1 else 0 | j <- [0 .. k - 1] ]) i 0)) | i <- [0 .. k - 1] ]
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
drawSelfTest env = say (selfTestLine selfTest) (envW env - 24) (envH env - 14) (if all snd selfTest then okc else badc) 14 R
