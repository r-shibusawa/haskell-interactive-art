-- ============================================
-- 11 音の風景 ─ 水・風・鳥・車・人の声（すべて計算で作った音）を混ぜ、8 つの評価から「快さ × 出来事の多さ」の 2 本の軸へ。
-- 快さ P = [(快い − わずらわしい) + cos45°·(おだやか − 雑然) + cos45°·(活気 − 単調)] ÷ (4 + √32)
-- 出来事 E = [(出来事が多い − 少ない) + cos45°·(雑然 − おだやか) + cos45°·(活気 − 単調)] ÷ (4 + √32)　（ISO/TS 12913-3 の式。評価は 1〜5）
-- 音の量 → 8 つの評価 は、この教材で決めた模型。1〜5 音をえらぶ　↑↓ その音の量　← → 前・次の風景　A 自動　R はじめから　Q 音　S 画像を保存
-- ============================================
module Main (main) where

import Art hiding (Path, label, rose)
import qualified Art as A
import Art.Runtime (isTestMode)
import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (SomeException, try)
import Control.Monad (unless, when)
import Data.Bits (shiftR, testBit, xor, (.&.), (.|.))
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (foldl', nub)
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

att :: [String]                               -- 8 つの評価
att = ["pleasant", "annoying", "calm", "chaotic", "vibrant", "monotonous", "eventful", "uneventful"]

base :: [Double]                              -- 何も鳴っていないときの評価
base = [3, 1.8, 3.9, 1.4, 1.5, 3.4, 1.5, 4]

gain :: [[Double]]                            -- ★ 音の量が 0 → 1 になったときの、8 つの評価の変化（水、風、鳥、車、人の声。この教材で決めた模型）
gain =
  [ [1.4, -0.6, 0.8, -0.3, 0.3, 0, 0.3, -0.3], [0.5, -0.2, 0.5, 0, 0, 0.4, 0.1, 0], [1.5, -0.7, 0.2, -0.1, 1.6, -1.4, 1.2, -1], [-2, 2.4, -2, 2.2, -0.3, 0.8, 1.4, -1.2], [0.1, 0.5, -1.6, 1.1, 1.8, -1.4, 2, -1.8] ]

scenes :: [(String, String, [Double])]
scenes =
  [ ("River bank at night", "river", [0.8, 0.35, 0.1, 0, 0]), ("Park in the morning", "park", [0.35, 0.3, 0.9, 0.1, 0.25]), ("Lively square", "square", [0.2, 0.1, 0.35, 0.2, 0.95]), ("Main street", "street", [0, 0.1, 0, 1, 0.35]), ("Quiet hill", "hill", [0, 0.6, 0.05, 0, 0]) ]

mixOf :: Int -> [Double]
mixOf i = let (_, _, m) = at' scenes i ("", "", replicate 5 0) in m

rateOf :: [Double] -> [Double]                -- 音の量 → 8 つの評価
rateOf lv = [ clampv (b + sumOf [ l * at' g k 0 | (l, g) <- zip lv gain ]) 1 5 | (k, b) <- ixs base ]

axes2 :: [Double] -> (Double, Double)         -- 8 つの評価 → (快さ, 出来事の多さ)
axes2 r = (((v 0 - v 1) + c * (v 2 - v 3) + c * (v 4 - v 5)) / d, ((v 6 - v 7) + c * (v 3 - v 2) + c * (v 4 - v 5)) / d)
  where { v i = at' r i 0; c = sqrt 0.5; d = 4 + sqrt 32 }

panel :: [[Double]]                           -- 30 人：評価ごとの、その人のくせ
panel = withSeed 1103 (replicateR 30 (replicateR 8 (fmap (* 0.6) randn)))

people :: [Double] -> [(Double, Double)]      -- 1 人ずつ 1〜5 の整数で答えて、2 本の軸に
people r = [ axes2 [ clampv (i2d (jsRound (v + e))) 1 5 | (v, e) <- zip r d ] | d <- panel ]

data World = World { com :: !Com, lev, goal' :: ![Double], sel, sc :: !Int, tNext, tPlay :: !Double }

main :: IO ()
main = runSketch (sketch "107-11 Soundscape" (startW com0 0))
  { skBack = col hall
  , skStart = \_ -> printSelfTest selfTest >> pure (startW com0 0)
  , skStep = \env dt w -> runW com w (step env (f2d dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "soundscape" env (scene env w) >> pure w
      k -> runW com w (onEvent env ev k w, []) }

startW :: Com -> Double -> World
startW c now = World c { cAuto = True } (mixOf 0) (mixOf 0) 0 0 (now + 5) 0

waves :: V.Vector Sig                         -- 5 つの波（はじめて鳴らすときに計算する）
waves = V.fromList [ ambWave k 16000 (16000 * s) 0 | (k, s) <- zip [0 ..] [3, 5, 4, 6, 4] ]

step :: Env -> Double -> World -> (World, [Snd])
step env dt w0 = (w1 { lev = lv, tPlay = if go then now + 2 else tPlay w1 }, if go then [ Loop x 16000 now 2 g | (x, l, q) <- zip3 (V.toList waves) lv [0.6, 0.7, 0.35, 0.8, 0.5], let g = l ** 1.5 * q, g > 0.001 ] else [])
  where
    now = nowS env
    w1 = if cAuto (com w0) && now > tNext w0 then let s = (sc w0 + 1) `mod` 5 in w0 { sc = s, goal' = mixOf s, tNext = now + 6 } else w0
    lv = let r = [ v + (g - v) * ease dt 0.7 | (v, g) <- zip (lev w1) (goal' w1) ] in sumOf r `seq` r
    go = cOn (com w1) && now >= tPlay w1      -- 2 秒ごとに、いまの量で混ぜた 1 かけらを鳴らす

scene :: Env -> World -> Picture
scene env w = view env (
  [ hallBg env
  , hudTitle env "Soundscape: pleasant x eventful" "1-5 choose a sound (water, wind, birds, cars, voices)   UP DOWN its amount   LEFT RIGHT scene   A auto   R restart   Q sound   S save"
  , land (nowS env) (lev w) 30 88 ww lh ]
  -- ---- 左下：5 つの音の量
  ++ [ Pictures [ panelR 10 x y0 (bw - 10) 70, if i == sel w then frameR 2 brass 10 x y0 (bw - 10) 70 else Blank, say (show (i + 1) ++ "  " ++ nm) (x + 14) (y0 + 28) (if i == sel w then ink else dimc) 15 L, hbar (x + 14) (y0 + 44) (bw - 38) 11 v c ]
     | (i, (nm, v, c)) <- ixs (zip3 ambN (lev w) [mist, okc, brass, rose, plum]), let x = 30 + i2f i * bw ]
  ++ [ say "The 8 ratings (1 to 5, mean of the model)" 30 ty ink 14 L ]
  ++ [ Pictures [say nm x y dimc 14 L, hbar x (y + 7) (ww / 4 - 46) 7 ((v - 1) / 4) (if odd k then plum else brass), say (fmtN v 1) (x + ww / 4 - 40) (y + 15) ink 14 L] | (k, (nm, v)) <- ixs (zip att r), let { x = 30 + i2f (k `mod` 4) * ww / 4; y = ty + 28 + i2f (k `div` 4) * 34 } ]
  -- ---- 右：2 本の軸の平面。1〜5 の答えで届く範囲は八角形
  ++ [ Color (colA (242 - 153 * t) (mixCol panelc plum (f2d t))) (Pictures [ Polygon [toP (s q a), toP (s q b), toP (s (q + 1) b), toP (s (q + 1) a)] | (a, b) <- zip octo (drop 1 octo ++ take 1 octo) ]) | q <- [0 .. 13 :: Int], let { t = (i2f q + 0.5) / 14; s j (a, b) = (a * i2d j / 14, b * i2d j / 14) } ]
  ++ [ lineP 1.5 linec (map toP (octo ++ take 1 octo)), seg 255 1.5 linec (cx - r') cy (cx + r') cy, seg 255 1.5 linec cx (cy - r') cx (cy + r'), seg 110 1.5 linec (cx - q7) (cy - q7) (cx + q7) (cy + q7), seg 110 1.5 linec (cx - q7) (cy + q7) (cx + q7) (cy - q7)
     , say "pleasant ->" (cx + r' - 4) (cy - 8) dimc 14 R, say "<- annoying" (cx - r' + 4) (cy - 8) dimc 14 L, say "eventful (up)" (cx + 6) (cy - r' + 18) dimc 14 L, say "uneventful" (cx + 6) (cy + r' - 8) dimc 14 L ]
  ++ [ say nm (cx + a * r' * 0.88) (cy + b * r' * 0.92 + 5) c 16 C | (nm, a, b, c) <- [("vibrant", 1, -1, brass), ("chaotic", -1, -1, rose), ("monotonous", -1, 1, plum), ("calm", 1, 1, mist)] ]
  ++ [ Pictures [ringAt 150 1.5 dimc x y 13, say nm (x + 10) (y + 17) dimc 14 L] | (_, nm, m) <- scenes, let (x, y) = toP (axes2 (rateOf m)) ]
  ++ [ dotA 90 ink x y 6 | (x, y) <- map toP pp ]
  ++ [ glowDot (fst dot) (snd dot) 10 rose 90, say (let (nm, _, _) = at' scenes (sc w) ("", "", []) in nm ++ (if cAuto (com w) then "" else " (changed)")) (cx - r') yy ink 18 L
     , say ("pleasant " ++ fmtN (fst pe) 2 ++ "    eventful " ++ fmtN (snd pe) 2) (cx - r') (yy + 28) rose 17 L, say ("mean of 30 raters  " ++ fmtN (meanOf (map fst pp)) 2 ++ ", " ++ fmtN (meanOf (map snd pp)) 2) (cx - r') (yy + 53) dimc 14 L
     , sayBox "Small dots = single raters (synthetic ratings). Octagon = what answers from 1 to 5 can reach. Loud is not always bad, and quiet is not always good." (cx - r') (yy + 82) (2 * r') dimc
     , soundBadge env (com w), autoBadge env (com w), drawSelfTest env ])
  where
    r = rateOf (lev w)
    pe = axes2 r
    pp = people r
    (ww, lh) = (envW env * 0.57, envH env * 0.52)
    y0 = 88 + lh + 26
    bw = ww / 5
    ty = y0 + 100
    cx = 30 + ww + (envW env - 60 - ww) / 2 + 14
    r' = min ((envW env - 100 - ww) / 2) (envH env * 0.3)
    cy = 112 + r'
    q7 = r' * sqrt 0.5
    toP (a, b) = (cx + d2f a * r', cy - d2f b * r')
    octo = let k = sqrt 2 - 1 in [(1, k), (k, 1), (-k, 1), (-1, k), (-1, -k), (-k, -1), (k, -1), (1, -k)]
    dot = toP pe
    yy = cy + r' + 34

marks :: V.Vector (Double, Double, Double, Double)   -- 風景の中のものの、場所と大きさ
marks = V.fromList (withSeed 111 (replicateR 60 ((,,,) <$> rnd <*> rnd <*> rnd <*> rnd)))

land :: Double -> [Double] -> Float -> Float -> Float -> Float -> Picture   -- 音の量で動く、夜明けの風景
land t lv x0 y0 ww h = Pictures (
  [ boxA 255 (sky ((i2d k + 0.5) / 44)) x0 (y0 + h * 0.75 * i2f k / 44) ww (h * 0.75 / 44 + 0.6) | k <- [0 .. 43 :: Int] ]
  ++ [ dotA (if q > 0 then 26 else 235) (255, 226, 178) (x0 + ww * 0.72) (y0 + h * 0.4) (54 + i2f q * 46) | q <- [3, 2, 1, 0 :: Int] ]
  ++ [ hillP 0.55 0.06 5 0.5 191 (110, 60, 96) ]
  ++ concat [ boxA 230 (64, 36, 70) bx by (ww * 0.024) (bh + 10) : (if c < 0.35 + 0.6 * vo then [ boxA lamp (255, 214, 140) (bx + 4) (by + 7) 4 5 ] ++ [ boxA lamp (255, 214, 140) (bx + 11) (by + 16) 4 5 | d > 0.4 ] else [])      -- 町と窓あかり
            | (a, b, c, d) <- take 26 (V.toList marks), let { bx = x0 + ww * d2f (0.36 + 0.26 * a); bh = h * d2f (0.06 + 0.17 * b); by = y0 + h * 0.62 - bh; lamp = 120 + 120 * d2f vo } ]
  ++ [ hillP 0.66 0.045 7 2.2 255 (90, 50, 88) ]
  ++ concat [ lineP 5 (52, 29, 56) [ (bx + sw * u * u, by - hh * (1.2 * u * (1 - u) + u * u)) | u <- [0, 0.2 .. 1.01] ]               -- 風にゆれる木
              : [ oval 225 (70 + 14 * i2f k, 60 + 16 * i2f k, 84) (max (x0 + 20) (bx + sw * (0.75 + 0.1 * i2f k) + (i2f k - 1.5) * 9)) (by - hh + i2f (k `mod` 2) * 9) (38 - 3 * i2f k) (34 - 3 * i2f k) | k <- [0 .. 3 :: Int] ]
            | i <- [0 .. 8 :: Int], let { bx = x0 + ww * (0.04 + 0.034 * i2f i + (if i > 5 then 0.62 else 0)); by = y0 + h * (0.7 - 0.02 * i2f (i `mod` 3)); hh = h * d2f (0.15 + 0.05 * snd2 (mk i)); sw = d2f ((4 + 26 * wi) * sin (t * (0.7 + 0.8 * wi) + i2d i * 0.8)) } ]
  ++ [ boxA 255 (58, 36, 64) x0 (y0 + h * 0.74) ww (h * 0.07) ] ++ [ seg 60 1 (255, 230, 190) (x0 + ww * i2f i / 20) (y0 + h * 0.775) (x0 + ww * (i2f i + 0.5) / 20) (y0 + h * 0.775) | i <- [0 .. 19 :: Int] ]
  ++ [ seg (242 * (1 - (i2f s + 0.5) / 8)) 5 (if fwd then (255, 240, 200) else (255, 90, 90)) (inX (px - dr * 90 * i2f s / 8)) py (inX (px - dr * 90 * i2f (s + 1) / 8)) py      -- 車の灯り
     | i <- [0 .. jsRound (9 * ca) - 1], let { fwd = odd i; dr = if fwd then 1 else -1; (a, b, _, _) = mk i; px = x0 + ww * d2f (wrap (a + f2d dr * t * (0.07 + 0.05 * b)) 1.2 - 0.1); py = y0 + h * (if fwd then 0.792 else 0.757) }, s <- [0 .. 7 :: Int] ]
  ++ [ boxA 255 (mixCol (109, 90, 134) (44, 36, 68) ((i2d k + 0.5) / 10)) x0 (y0 + h * (0.81 + 0.019 * i2f k)) ww (h * 0.019 + 0.6) | k <- [0 .. 9 :: Int] ]
  ++ [ linePA (40 + 150 * d2f wa) (1 + 1.2 * d2f wa) (200, 220, 236) [ (x0 + ww * d2f u, y0 + h * (0.835 + 0.019 * i2f i) + d2f ((1 + 7 * wa) * sin (u * (18 + i2d i * 2) + t * (0.6 + 1.8 * wa) + i2d i) * (0.4 + i2d i * 0.09))) | u <- range' 0 1 0.025 ] | i <- [0 .. 8 :: Int] ]   -- 川
  ++ concat [ [ lineP 2.5 (40, 20, 44) (filter ((\x -> x >= x0 && x <= x0 + ww) . fst) [ (px + sd + 9 * cos a, py + (10 + fl) / 2 * sin a) | j <- [0 .. 8 :: Int], let a = pi + pi * i2f j / 8 ]) | sd <- [-9, 9] ]     -- 鳥
            | i <- [0 .. jsRound (12 * bi) - 1], let { (a, b, c, _) = mk (i + 12); px = x0 + ww * d2f (wrap (a + t * 0.03 * (0.6 + b)) 1.1 - 0.05); py = y0 + h * d2f (0.12 + 0.3 * c) + 10 * d2f (sin (t * 0.9 + i2d i)); fl = 7 * d2f (sin (t * 6 + i2d i * 2)) } ]
  ++ concat [ [ oval 255 (34, 18, 38) px (py - 25) 11 12, roundA 255 (34, 18, 38) 4 (px - 5) (py - 19) 10 20, linePA (150 * b) 1.5 (255, 224, 170) [ (px + 9 + (6 + 4.5 * b) * cos a, py - 26 + (6 + 4.5 * b) * sin a) | j <- [0 .. 6 :: Int], let a = -0.8 + 1.6 * i2f j / 6 ] ]        -- 話す人
            | i <- [0 .. jsRound (10 * vo) - 1], let { px = x0 + ww * (0.3 + 0.045 * i2f i); py = y0 + h * 0.735; b = d2f (0.5 + 0.5 * sin (t * 2.2 + i2d i * 1.7)) } ])
  where
    v k = at' lv k 0
    (wa, wi, bi, ca, vo) = (v 0, v 1, v 2, v 3, v 4)
    mk i = fromMaybe (0, 0, 0, 0) (marks V.!? i)
    snd2 (_, b, _, _) = b
    wrap a n = a - n * i2d (floorI (a / n))
    inX = max x0 . min (x0 + ww)
    sky q0 = let q = q0 * 0.75 in if q < 0.5 then mixCol (42, 26, 60) (138, 74, 108) (q / 0.5) else mixCol (138, 74, 108) (220, 154, 128) ((q - 0.5) / 0.22)
    oval a c x y dw dh = Translate x y (Scale (dw / 40) (dh / 40) (Color (colA a c) (disc 20)))
    hillP b a f s al c = gradFill 1 (const (colA al c)) y0 (y0 + h * 0.82) [ (x0 + ww * d2f u, y0 + h * d2f (b - a * sin (u * f + s) - a * 0.4 * sin (u * f * 2.3 + s * 2))) | i <- [0 .. 80 :: Int], let u = i2d i / 80 ]

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w = case k of
  Ch 'q' -> w { com = toggleSound c, tPlay = 0 }
  Ch 'a' -> w { com = c { cAuto = not (cAuto c) } }
  Ch 'r' -> (startW c (nowS env)) { tPlay = tPlay w }
  ArrU -> manual { goal' = change 0.1 }
  ArrD -> manual { goal' = change (-0.1) }
  ArrR -> go 1
  ArrL -> go 4
  _ | d >= 1 && d <= 5 -> manual { sel = d - 1 }
  _ -> case clickOf env ev of
    Just (mx, my) ->
      let { w1 = w { com = firstClick c }; y0 = 88 + envH env * 0.52 + 26; bw = envW env * 0.57 / 5; i = floorI (f2d ((mx - 30) / bw)); q = clampv (f2d ((mx - 30 - i2f i * bw - 14) / (bw - 38))) 0 1 }
      in if my > y0 && my < y0 + 70 && i >= 0 && i < 5 then w1 { com = (com w1) { cAuto = False }, sel = i, goal' = modifyAt i (const q) (goal' w) } else w1
    Nothing -> w
  where
    c = com w
    d = digitOf k
    manual = w { com = c { cAuto = False } }
    change s = modifyAt (sel w) (\v -> clampv (v + s) 0 1) (goal' w)
    go s = let i = (sc w + s) `mod` 5 in manual { sc = i, goal' = mixOf i }

-- ---------- やってみよう ----------
-- 1. 「大通り」に水の音を足すと、点はどちらへ動く？ 車の音の量は変えていないのに、なぜ？（模型の表 gain を見る）
-- 2. 「活気」の角にいちばん近づく混ぜ方をさがそう。「おだやか」の角は？
-- 3. ★ gain の「人の声」の行は、お祭りの日と試験の前の日で同じだろうか。場面に合わせて書きかえよう
-- 4. 目をとじて 1 分間、いまいる場所の音を数えよう。8 つのことばで評価すると、点はどこに来る？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("快い側に全部かたよると P = 1、反対なら −1（出来事はどちらも 0）", is (axes2 [5, 1, 5, 1, 5, 1, 3, 3]) (1, 0) 1e-12 && is (axes2 [1, 5, 1, 5, 1, 5, 3, 3]) (-1, 0) 1e-12)
  , ("「活気」のかど：P = E = (4 + 4·cos45°) ÷ (4 + √32) ≒ 0.71（1 にはならない）", let v = axes2 [5, 1, 3, 3, 5, 1, 5, 1] in near (fst v) ((4 + 4 * h) / (4 + sqrt 32)) 1e-12 && near (snd v) (fst v) 1e-12 && near (fst v) h 1e-9)
  , ("手計算：P = (2 + 1.414) ÷ 9.657 = 0.354、E = (4 + 0) ÷ 9.657 = 0.414", is (axes2 [4, 2, 3, 2, 4, 3, 5, 1]) (0.3536, 0.4142) 5e-4)
  , ("1〜5 のどんな答えでも −1〜1 の中で、|P| + |E| ≤ √2（届く範囲は八角形）", all (\(p, e) -> abs p + abs e <= sqrt 2 + 1e-9) corners && near (maxOf [ max (abs p) (abs e) | (p, e) <- corners ]) 1 1e-12)
  , ("模型：車だけ ≪ 水だけ（快さ）、人の声を増やすと出来事が増える", fst (at [1, 0, 0, 0, 0]) > fst (at [0, 0, 0, 1, 0]) + 0.5 && snd (at [0, 0, 0, 0, 1]) > snd (at [0, 0, 0, 0, 0]) + 0.5)
  , ("大通りに水の音を足すと、模型の快さは上がる", fst (at [1, 0.1, 0, 1, 0.35]) > fst (at (mixOf 3)) + 0.05)
  , ("30 人の平均は模型の点から 0.12 以内", is (meanOf (map fst pp), meanOf (map snd pp)) (at (mixOf 1)) 0.12 && length (nub [ fmtN p 3 | (p, _) <- pp ]) > 5)
  , ("合成の音は、同じ種なら同じ波で、どれも無音ではない", and [ let { x = ambWave k 8000 8000 0; m = U.maximum (U.map abs x) } in m > 0.05 && m < 3 && x == ambWave k 8000 8000 0 | k <- [0 .. 4] ]) ]
  where
    h = sqrt 0.5
    is (a, b) (c, d) e = near a c e && near b d e
    corners = [ axes2 [ if testBit m k then 5 else 1 | k <- [0 .. 7] ] | m <- [0 .. 255 :: Int] ]
    at = axes2 . rateOf
    pp = people (rateOf (mixOf 1))

-- ==================================================
-- ここから下は「音の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（夜のホール：なすび色の暗がり、真ちゅう、ばら色、うすい霧の色）
type RGB = (Float, Float, Float)

hall, ink, brass, rose, mist, plum, okc, badc, dimc, panelc, linec :: RGB
hall = (22, 13, 27)                           -- 背景（なすび色の暗がり）
ink = (246, 237, 226)                         -- 文字（オフホワイト）
brass = (224, 180, 100)
rose = (236, 126, 152)
mist = (160, 194, 214)
plum = (150, 104, 172)
okc = (150, 212, 172)
badc = (255, 96, 96)
dimc = (180, 164, 184)
panelc = (36, 23, 43)
linec = (84, 62, 92)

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

lastN :: Int -> [a] -> [a]                    -- うしろの n 個
lastN n xs = drop (length xs - n) xs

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

-- 舞台のあかりのような、まるくやわらかい背景
hallBg :: Env -> Picture
hallBg env = if envW env == 1280 && envH env == 800 then bg1280 else glowBg (envW env) (envH env)

bg1280 :: Picture                             -- ふつうの大きさのときは 1 回だけ作って使いまわす
bg1280 = glowBg 1280 800

glowBg :: Float -> Float -> Picture
glowBg w h = Translate (w / 2) (h * 1.05) (Pictures [ Color (col (tone ((i2d k + 0.5) / 48))) (disc (r1 * i2f (k + 1) / 48)) | k <- [47, 46 .. 0 :: Int] ])
  where r1 = max w h * 0.85
        tone t = if t < 0.5 then mixCol hall (at2 (t * 2)) (0.42 - 0.17 * t * 2) else mixCol hall (62, 32, 66) (0.25 * (2 - 2 * t))
        at2 = mixCol (112, 52, 86) (62, 32, 66)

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

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ sayFit t 30 38 ink 21 L (envW env - 60), sayFit s 30 64 dimc 14 L (envW env - 60) ]

box, panelBox :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の、角のまるいパネル
box x y w h = panelR 6 x y w h
panelBox x y w h = panelR 14 x y w h

panelR :: Float -> Float -> Float -> Float -> Float -> Picture
panelR r x y w h = Pictures [Color (colA 215 panelc) (Polygon ps), Color (col linec) (poly ps)]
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

glowDot :: Float -> Float -> Float -> RGB -> Float -> Picture           -- ぼんやり光る点（半径 r、光の強さ a）
glowDot x y r c a = Pictures ([ dotA (a / k) c x y (r * (2 + k * 1.1)) | k <- [3, 2, 1] ] ++ [dotA 255 c x y (2 * r)])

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

-- 上の線 ps（左から右）と、下の線 y = yb のあいだを、上 ya から下 yb への色の変化で塗る（n 段の横じま）
gradFill :: Int -> (Double -> Color) -> Float -> Float -> [(Float, Float)] -> Picture
gradFill n tone ya yb ps = Pictures [ Color (tone ((i2d k + 0.5) / i2d n)) (Pictures (band (ya + dh * i2f k) (ya + dh * i2f (k + 1)))) | k <- [0 .. n - 1] ]
  where
    dh = (yb - ya) / i2f n
    band t b = go Nothing (zip ps (drop 1 ps))
      where
        up v = if v < t then t else if v > b then b else v
        flush run = case run of { Just (x0, x1) -> [Polygon [(x0, t), (x1, t), (x1, b), (x0, b)]]; Nothing -> [] }
        go run [] = flush run
        go run (((x1, y1), (x2, y2)) : r)
          | u1 <= t && u2 <= t = go (case run of { Just (x0, _) -> Just (x0, x2); Nothing -> Just (x1, x2) }) r
          | u1 >= b && u2 >= b = flush run ++ go Nothing r
          | otherwise = flush run ++ Polygon [(x1, u1), (x2, u2), (x2, b), (x1, b)] : go Nothing r
          where { u1 = up y1; u2 = up y2 }

-- 円 (cx, cy, r) の中の、中心から外への色の変化（n 枚の輪）
radial :: Int -> (Double -> Color) -> Float -> Float -> Float -> Picture
radial n tone cx cy r = Translate cx cy (Pictures [ Color (tone ((i2d k + 0.5) / i2d n)) (let w = r / i2f n in ThickCircle (w * (i2f k + 0.5)) w) | k <- [0 .. n - 1] ])

-- ---- 共通のキーと、音の入り切り
data Com = Com { cAuto, cOn, cUsed, cQuit :: !Bool }     -- 自動デモ中か、音が入っているか、音を 1 度でも入れたか

com0 :: Com
com0 = Com True False False False

firstClick :: Com -> Com                      -- 最初のクリックで音が入る
firstClick c = if cUsed c then c else c { cOn = True, cUsed = True }

toggleSound :: Com -> Com
toggleSound c = c { cOn = not (cOn c), cUsed = True }

soundBadge :: Env -> Com -> Picture
soundBadge env c = say (if cOn c then "Sound: on (Q: off)" else if cUsed c then "Sound: off (Q: on)" else "Sound: off (click or Q: on; start with a low volume)") 30 (envH env - 14) (if cOn c then brass else dimc) 14 L

autoBadge :: Env -> Com -> Picture
autoBadge env c = say (if cAuto c then "Auto demo (A: stop)" else "Manual (A: back to auto)") (envW env - 234) (envH env - 14) (if cAuto c then rose else dimc) 14 R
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
-- ---- まわりの音を計算で作る：0 水 1 風 2 鳥 3 車 4 人の声（ことばのない、声のような音）。くり返してもつぎ目が目立たない n 点の波
ambN :: [String]
ambN = ["water", "wind", "birds", "cars", "voices"]

ambWave :: Int -> Int -> Int -> Int -> Sig    -- 種類、標本化周波数、点の数、種
ambWave kind fsI n seed = U.generate n (\i -> if i < f then let u = i2d i / i2d f in x U.! i * u + x U.! (n + i) * (1 - u) else x U.! i)
  where
    f = n `div` 8                             -- つぎ目を重ねる長さ
    m = n + f
    fs = i2d fsI
    tw = 2 * pi / i2d n
    x = withSeed (9000 + 31 * kind + seed) (do
      ps <- replicateR 3 (fmap (* 6.28) rnd)
      let ph k = at' ps k 0
      case kind of
        2 -> birds
        4 -> voices
        _ -> fmap (noiseOf ph) (rndVec m))
    -- 雑音から作る音：水（中くらいの細かさ）、風（ゆっくり強弱）、車（低いうなり + 通りすぎる強弱）
    noiseOf ph u = U.unfoldrExactN m go (0, 0, 0, 0)
      where
        go (!i, !a, !b, !c) =
          let w = 2 * U.unsafeIndex u i - 1
              t = i2d i
          in case kind of
            0 -> let { a' = a + 0.55 * (w - a); b' = b + 0.06 * (w - b) }
                 in ((a' - b') * (0.42 + 0.12 * sin (5 * tw * t + ph 0) + 0.1 * sin (13 * tw * t + ph 1) + 0.08 * sin (29 * tw * t + ph 2)), (i + 1, a', b', c))
            1 -> let { g = 0.55 + 0.45 * sin (tw * t + ph 0) * sin (2 * tw * t + ph 1); a' = a + (0.02 + 0.05 * g) * (w - a) } in (1.9 * a' * g, (i + 1, a', b, c))
            _ -> let { a' = a + 0.03 * (w - a); b' = b + 0.03 * (a' - b); c' = c + 0.25 * (w - c); g = exp (negate (((i2d (i `mod` n) / i2d n - 0.5) / 0.22) ^ (2 :: Int))) }
                 in (5.5 * b' * (0.5 + 0.7 * g) + 0.16 * c' * g + 0.09 * sin (2 * pi * 62 * t / fs), (i + 1, a', b', c'))
    addAll es = U.accumulate (+) (U.replicate m 0) (U.concat es)
    -- さえずり：短く上がり下がりする純音
    birds = fmap (addAll . concat) (replicateR 7 (do
      t0 <- fmap (\u -> floorI (u * i2d n * 0.85)) rnd
      l <- fmap (\u -> floorI (fs * (0.06 + 0.08 * u))) rnd
      f0 <- fmap (\u -> 2400 + 1600 * u) rnd
      rep <- fmap (+ 1) (rndInt 3)
      let bend i = sin (pi * i2d i / i2d l)
          phase = U.postscanl' (+) 0 (U.generate (rep * l) (\j -> 2 * pi * (f0 + 900 * bend (j `mod` l)) / fs))
      pure [ U.filter ((< m) . fst) (U.generate l (\i -> (t0 + floorI (i2d r * i2d l * 1.35) + i, 0.7 * sin (phase U.! (r * l + i)) * bend i ^ (2 :: Int)))) | r <- [0 .. rep - 1] ]))
    -- 声のような音：揺れる倍音に、2 つの共鳴の山をかけ、音節ごとに区切る
    voices = fmap addAll (mapM voice [0, 1, 2 :: Int])
    voice w = do
      f00 <- fmap (\u -> 110 + 60 * i2d w + 20 * u) rnd
      let syls i0 f0 acc | i0 >= m = pure (reverse acc)
                         | otherwise = do
                             l <- fmap (\u -> floorI (fs * (0.14 + 0.16 * u))) rnd
                             syl <- fmap (\u -> if u < 0.72 then 1 else 0) rnd
                             r1 <- fmap (\u -> 300 + 500 * u) rnd
                             r2 <- fmap (\u -> 900 + 1400 * u) rnd
                             g <- fmap (\u -> f0 * (0.97 + 0.06 * u)) rnd
                             syls (i0 + l) g ((i0, min l (m - i0), syl, r1, r2, g) : acc)
          run _ [] = []
          run (!p, !amp) ((i0, l, syl, r1, r2, g) : rest) =
            let gains = U.generate 14 (\h -> let { k = i2d (h + 1); q = k * g } in (exp (negate (((q - r1) / 170) ^ (2 :: Int))) + 0.6 * exp (negate (((q - r2) / 260) ^ (2 :: Int))) + 0.05) / sqrt k)
                st = U.postscanl' (\(!pp, !aa) _ -> (pp + 2 * pi * g / fs, aa + (syl - aa) * 0.004)) (p, amp) (U.replicate l ())
                out = U.imap (\i (pp, aa) -> (i0 + i, if aa > 0.01 then 0.28 * aa * U.sum (U.imap (\h c -> c * sin (i2d (h + 1) * pp)) gains) else 0)) st
            in out : run (if l > 0 then U.last st else (p, amp)) rest
      ss <- syls 0 f00 []
      pure (U.concat (run (0, 0) ss))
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
drawSelfTest env = say (selfTestLine selfTest) (envW env - 24) (envH env - 14) (if all snd selfTest then okc else badc) 14 R
