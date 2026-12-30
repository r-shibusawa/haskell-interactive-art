-- ============================================
-- 13 速さと正確さ ─ 証拠を少しずつためて、境界に届いたら決める。境界を遠くすると、遅く、正確になる（ドリフト拡散の模型）。
-- 証拠 x は 0 から出て、平均の速さ v、ゆれ s で動く。+a に届けば正解、−a に届けばまちがい（左右は同じ遠さ）。
-- まちがいの割合 = 1 ÷ (1 + e^(2av/s²))、決めるまでの平均の時間 = (a/v)·tanh(av/s²)（v = 0 なら a²/s²）。
-- 計算は、1 歩 δ = a/12 のでたらめな歩み。右へ進む確率を 1 ÷ (1 + e^(−2vδ/s²))、1 歩の時間を δ·tanh(vδ/s²)/v にすると、上の 2 つの式とぴったり合う。
-- 目と手にかかる 0.3 秒は別に足す。v・s・a と、まちがいの罰の秒数は、この教材で決めた模型。
-- ← → 境界 a　↑↓ 証拠のはっきりさ v　Z まちがいの罰　N 別の試行　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

walkN, runN :: Int
walkN = 12                                    -- 境界までの歩数（a = 12·δ）
runN = 400                                    -- 合成の試行の数

sd2, bodyT :: Double
sd2 = 1                                       -- ★ 証拠のゆれ s の 2 乗
bodyT = 0.3                                   -- ★ 目と手の時間 [秒]

fines :: [Double]
fines = [0.5, 2, 6]                           -- ★ まちがえた時に待たされる時間 [秒]

wrong, wait :: Double -> Double -> Double     -- まちがいの割合と、平均の時間（式）
wrong a v = 1 / (1 + exp (2 * a * v / sd2))
wait a v = if abs v < 1e-9 then a * a / sd2 else a / v * tanh (a * v / sd2)

data Pace = Pace { sizeP, rightP, dtP :: !Double }    -- 1 歩の大きさ、右へ進む確率、時間

pace :: Double -> Double -> Pace
pace a v = Pace d (1 / (1 + exp (-2 * q))) (if abs v < 1e-9 then d * d / sd2 else d * tanh q / v)
  where { d = a / i2d walkN; q = v * d / sd2 }

data Run = Run { ok :: !Bool, tR :: !Double, path :: !(U.Vector Double) }

walks :: Double -> Double -> Int -> Int -> Int -> [Run]       -- 合成の n 回。はじめの keep 回だけ、道すじも残す
walks a v n seed keep = go 0 (rngOf (1213 + seed * 11))
  where
    Pace d p dt = pace a v
    go i r | i >= n = []
           | otherwise = let { (x, k, ps, r') = one (i < keep) 0 0 [0] r; !q = Run (x > 0) (i2d k * dt) (if i < keep then U.fromList (reverse ps) else U.empty) } in q : go (i + 1) r'
    one :: Bool -> Int -> Int -> [Double] -> Rng -> (Int, Int, [Double], Rng)
    one kp !x !k ps !r
      | abs x >= walkN = (x, k, ps, r)
      | otherwise = let { (u, r') = runRand rnd r; x' = if u < p then x + 1 else x - 1; !y = i2d x' * d } in one kp x' (k + 1) (if kp then y : ps else ps) r'

gain :: Double -> Double -> Double -> Double  -- 1 秒あたりの正解の数（次の問題までの 0.7 秒と、罰を入れる）
gain a v f = (1 - e) / (wait a v + bodyT + 0.7 + e * f) where e = wrong a v

best :: Double -> Double -> Double            -- いちばん得な境界（0.01 きざみのしらみつぶし）
best v f = fst (foldl' (\(b, g) a -> let q = gain a v f in if q > g then (a, q) else (b, g)) (0.02, -1) (takeWhile (<= 3) (iterate (+ 0.01) 0.02)))

data World = World { bound, drift :: !Double, fine, seed, demo :: !Int, runs :: V.Vector Run, clock :: !Double, auto :: !Bool }

start13 :: World
start13 = renew (World 0.8 1 1 1 0 V.empty 0 True)

renew :: World -> World
renew w = w { runs = V.fromList (walks (bound w) (drift w) runN (seed w) 60), clock = 0 }

main :: IO ()
main = runSketch (sketch "112-13 Speed and accuracy" start13)
  { skBack = col kami
  , skStart = \_ -> printSelfTest selfTest >> pure start13
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "speed_accuracy" env (scene env w) >> pure w
      k -> pure (onKey k w) }

step :: Double -> World -> World
step dt w0
  | auto w && clock w > 12 = let { d = demo w + 1; q = d `mod` 4 } in renew w { demo = d, bound = at' [0.8, 0.35, 1.5, 0.8] q 0.8, drift = at' [1, 1, 1, 2] q 1, seed = seed w + 1 }
  | otherwise = w
  where w = w0 { clock = clock w0 + dt }

onKey :: Btn -> World -> World
onKey k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start13
  Ch 'z' -> hand w { fine = (fine w + 1) `mod` 3 }
  Ch 'n' -> hand w { seed = seed w + 1 }
  ArrL -> hand w { bound = max 0.15 (toFixed 2 (bound w - 0.1)) }
  ArrR -> hand w { bound = min 1.6 (toFixed 2 (bound w + 0.1)) }
  ArrU -> hand w { drift = min 3 (toFixed 1 (drift w + 0.2)) }
  ArrD -> hand w { drift = max 0 (toFixed 1 (drift w - 0.2)) }
  _ -> w
  where hand v = renew v { auto = False }

scene :: Env -> World -> Picture
scene env w = view env
  [ kamiBg env, hudTitle env "Speed and accuracy" "LEFT RIGHT boundary   UP DOWN clearness of evidence   Z penalty   N new trials   A auto   R restart   S save"
  , race w 40 92 wd (envH env - 134), side w (40 + wd + 24) 92 (envW env - wd - 104) (envH env - 134), autoBadge env (auto w), drawSelfTest env ]
  where wd = envW env * 0.62

race :: World -> Float -> Float -> Float -> Float -> Picture
race w x y wd h = Pictures (
  [ panelBox x y wd h, boxA 255 (236, 246, 248) (gx g) yT (gw g) (yB - yT), seg 255 1.5 linec (gx g) y0 (gx g + gw g) y0 ]
  ++ [ linePA 42 1.2 (if ok r then aoi else shu) (curve (path r) maxBound) | r <- V.toList (V.take (min 60 n) (runs w)) ]
  ++ [ seg 255 3.5 aoi (gx g) yT (gx g + gw g) yT, seg 255 3.5 shu (gx g) yB (gx g + gw g) yB, lineP 2.6 ink (curve (path run) (k + 1))
     , dotA 255 ink (min (gx g + gw g) (px k)) (gY g (fromMaybe 0 (path run U.!? k))) 12
     , say "boundary +a: right" (gx g + gw g - 8) (yT - 9) aoi 14 R, say "boundary -a: wrong" (gx g + gw g - 8) (yB + 21) shu 14 R, say "0" (gx g - 14) (y0 + 5) dimc 14 R, say "evidence" (gx g - 14) (y0 - 16) dimc 14 R
     , arrowTo (gx g + 6) y0 (gx g + 76) yv kin 3 11, say "v" (gx g + 84) (yv + 5) kin 15 L ]
  -- 上と下：決めるまでの時間の分布（正解とまちがい）
  ++ [ Pictures [bar aoi (gy g - 8 - u) u, bar shu (gy g + gh g + 8) d]
     | b <- [0 .. bins - 1], let { u = i2f (hs U.! b) / top * 78; d = i2f (hs U.! (bins + b)) / top * 78; bar c yy hh = if hh > 0 then boxA 190 c (gx g + i2f b * bw) yy (bw - 1.5) hh else Blank } ]
  ++ [ say "times, right" (gx g - 12) (gy g - 30) aoi 14 R, say "times, wrong" (gx g - 12) (gy g + gh g + 34) shu 14 R ]
  ++ [ say (fmtN t 1) (gX g t) (gy g + gh g + 106) dimc 14 C | t <- [0, 0.5 .. 2.5] ]
  ++ [ say "time until the decision [s] (played 1.6 times faster)" (gx g + gw g) (gy g + gh g + 128) dimc 14 R
     , say "Question: more arrows to the right, or left?" (x + 20) (y + 30) ink 16 L ]
  ++ [ arrowTo (ax + (if r then -9 else 9)) (y + 25) (ax + (if r then 9 else -9)) (y + 25) (if on then ink else linec) 3 10
     | (i, r) <- ixs (withSeed (77 + i0) (replicateR 9 (fmap (< 0.5 + 0.12 * drift w) rnd))), let { ax = x + wd - 268 + i2f i * 28; on = end || i2d i < tnow * 9 / max 0.2 (tR run) } ]
  ++ [ btn (x + 24) (gY g 1.2 - 17) 84 34 "right" aoi False 15, btn (x + 24) (gY g (-1.2) - 17) 84 34 "left" aoi False 15 ]
  ++ [ Pictures [frameR 4 c 9 (x + 21) (gY g q - 20) 90 40, say (if ok run then "right!" else "wrong") (x + 66) (gY g q + 40) c 14 C] | end, let { q = if ok run then 1.2 else -1.2; c = if ok run then okc else shu } ])
  where
    g = G { gx = x + 150, gy = y + 150, gw = wd - 176, gh = h - 310, gx0 = 0, gx1 = 2.5, gy0 = -1.7, gy1 = 1.7 }
    (y0, yT, yB) = (gY g 0, gY g (bound w), gY g (negate (bound w)))
    yv = gY g (drift w * 70 * 2.5 / f2d (gw g))
    n = min runN (floorI (clock w * 45))
    i0 = floorI (clock w / 2) `mod` 60
    dt = dtP (pace (bound w) (drift w))
    lim = floorI (2.5 / dt)
    run = fromMaybe (Run True 0 (U.singleton 0)) (runs w V.!? i0)
    tnow = (clock w - 2 * i2d (floorI (clock w / 2))) * 1.6
    lastK = U.length (path run) - 1
    k = min lastK (floorI (tnow / dt))
    end = k >= lastK
    px j = gX g (i2d j * dt)
    curve ps m = [ (px j, gY g v) | (j, v) <- ixs (U.toList (U.take (min m lim) ps)) ]
    bins = 40
    hs = U.accum (+) (U.replicate (2 * bins) 0) [ (if ok r then b else bins + b, 1) | r <- V.toList (V.take n (runs w)), let b = floorI (tR r / 2.5 * i2d bins), b < bins ] :: U.Vector Int
    top = i2f (max 12 (U.maximum hs))
    bw = gw g / i2f bins

side :: World -> Float -> Float -> Float -> Float -> Picture
side w x y wd h = Pictures
  [ panelBox x y wd h, say ("boundary a = " ++ fmtN a 2 ++ "    v = " ++ fmtN v 1) bx (y + 28) ink 16 L, say ("formula -> " ++ show runN ++ " synthetic trials") bx (y + 54) dimc 14 L
  , say "wrong" bx (y + 82) ink 15 L, say (fmtN (e * 100) 1 ++ " -> " ++ fmtN (er * 100) 1 ++ " %") (x + wd - 18) (y + 82) shu 16 R
  , say "mean time" bx (y + 108) ink 15 L, say (fmtN t 2 ++ " -> " ++ fmtN tm 2 ++ " s") (x + wd - 18) (y + 108) aoi 16 R
  , plotAxes g "mean time [s]" "share right" [0, 1, 2] [0.5, 0.75, 1], drawCurve g aoi 3 (takeWhile ((<= 2.4) . fst) [ (wait q v, 1 - wrong q v) | q <- as ])
  , if t <= 2.4 then dotA 255 shu (gX g t) (gY g (1 - e)) 12 else Blank
  , plotAxes g2 "boundary a" ("right answers per second (penalty " ++ fmtN f (if f < 1 then 1 else 0) ++ " s)") [0, 1, 2] [0, gy1 g2], drawCurve g2 kin 3 ys
  , dashSeg 255 1.5 kin (gX g2 b) (gy g2) (gX g2 b) (gy g2 + gh g2), dotA 255 shu (gX g2 a) (gY g2 (gain a v f)) 12
  , sayBox ("Best boundary: a = " ++ fmtN b 2 ++ ". Rushing loses, being too careful loses. A heavier penalty moves it further away.") bx (y + h - 54) (wd - 36) dimc ]
  where
    (bx, a, v) = (x + 18, bound w, drift w)
    (e, t) = (wrong a v, wait a v)
    er = i2d (V.length (V.filter (not . ok) (runs w))) / i2d runN
    tm = meanOf (map tR (V.toList (runs w)))
    gg = (h - 340) / 2
    g = G { gx = x + 48, gy = y + 150, gw = wd - 66, gh = gg, gx0 = 0, gx1 = 2.4, gy0 = 0.5, gy1 = 1 }
    as = [ i2d i / 50 | i <- [1 .. 120 :: Int] ]
    f = at' fines (fine w) 2
    b = best v f
    ys = [ (q, gain q v f) | q <- as ]
    g2 = g { gy = gy g + gg + 64, gy0 = 0, gy1 = i2d (ceiling (maxOf (map snd ys) * 11) :: Int) / 10 }

-- ---------- やってみよう ----------
-- 1. ← → で境界を動かし、右上の曲線の上を赤い点がすべるのを見よう。
-- 2. ↓ で v を 0 にすると、どんなに時間をかけても、正解は何 %？
-- 3. Z で罰を重くすると、いちばん得な境界はどう動く？ ゲームと、薬の入力画面では？
-- 4. ★ walkN を 4 にしても、平均の割合と時間は式と合う。なぜだろう。

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("まちがいの割合：2500 回の歩みと、式 1/(1 + e^(2av/s²)) が合う", and [ near e (wrong a v) 0.03 | (a, v, e, _) <- sims ])
  , ("平均の時間：2500 回の歩みと、式 (a/v)·tanh(av/s²) が合う", and [ near (t / wait a v) 1 0.05 | (a, v, _, t) <- sims ])
  , ("でたらめな歩みの答え（破産の問題の式）は、連続の式とぴったり一致", and [ near e (wrong a v) 1e-9 && near (n * dt) (wait a v) 1e-9 | (a, v) <- take 3 cs, let { Pace _ p dt = pace a v; r = (1 - p) / p; e = 1 / (1 + (1 / r) ^ walkN); n = i2d walkN * (1 - 2 * e) / (2 * p - 1) } ])
  , ("境界を遠くすると、必ず、遅く、正確になる", and [ wrong (a + 0.1) 1 < wrong a 1 && wait (a + 0.1) 1 > wait a 1 | a <- takeWhile (< 2) (iterate (+ 0.1) 0.2) ])
  , ("v = 0 なら、いつまでためても五分五分で、時間は a²/s²", and [ near (wrong a 0) 0.5 1e-12 && near (wait a 0) (a * a) 1e-12 && near (wait a 1e-6) (a * a) 1e-6 | a <- [0.3, 1, 2] ])
  , ("この模型では、正解とまちがいの平均の時間は同じ（6 % 以内）", let { r = walks 0.6 0.8 5000 7 0; m b = meanOf [ tR q | q <- r, ok q == b ] } in near (m False / m True) 1 0.06)
  , ("いちばん得な境界は、急ぎすぎと慎重すぎの間にあり、罰が重いほど遠い", case map (best 1) fines of { [b0, b1, b2] -> b0 > 0.05 && b2 < 2.9 && b0 < b1 && b1 < b2; _ -> False }) ]
  where
    cs = [(0.8, 1), (0.4, 1.5), (1.2, 0.5), (0.7, 0)]
    sims = [ (a, v, i2d (length (filter (not . ok) r)) / 2500, meanOf (map tR r)) | (i, (a, v)) <- ixs cs, let r = walks a v 2500 (300 + i) 0 ]

-- ==================================================
-- ここから下は「ふるまいの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（製図台：白い紙、黒鉛、朱、うすい水色）
type RGB = (Float, Float, Float)

kami, ink, shu, mizu, aoi, kin, namari, okc, badc, dimc, panelc, linec, shiro :: RGB
kami = (249, 248, 242)                        -- 背景（製図用紙）
ink = (46, 51, 59)                            -- 文字（黒鉛）
shu = (217, 72, 41)
mizu = (160, 212, 225)
aoi = (34, 116, 146)
kin = (198, 150, 58)
namari = (138, 145, 152)
okc = (30, 118, 88)
badc = (182, 28, 46)
dimc = (94, 101, 110)
panelc = (255, 255, 252)
linec = (205, 217, 222)
shiro = (255, 255, 255)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)
  where c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

clampv :: Double -> Double -> Double -> Double   -- はさむ（NaN なら a に戻す）
clampv v a b = if isNaN v || v < a then a else if v > b then b else v

sumOf :: [Double] -> Double                   -- 左から順に足す
sumOf = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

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

panelR :: Float -> Float -> Float -> Float -> Float -> Picture
panelR r x y w h = Pictures [Color (col panelc) (Polygon ps), Color (col linec) (poly ps)]
  where ps = roundPts r x y w h

roundPts :: Float -> Float -> Float -> Float -> Float -> [(Float, Float)]
roundPts r0 x y w h = [ (cx + r * cos a, cy + r * sin a)
    | (cx, cy, q) <- [(x + w - r, y + h - r, 0), (x + r, y + h - r, 1), (x + r, y + r, 2), (x + w - r, y + r, 3)], k <- [0 .. 5 :: Int], let a = (q + i2f k / 5) * pi / 2 ]
  where r = max 0 (min r0 (min w h / 2))

dotA :: Float -> RGB -> Float -> Float -> Float -> Picture              -- 直径 d の円
dotA a c x y d = Translate x y (Color (colA a c) (disc (max 0 d / 2)))

lineP :: Float -> RGB -> [(Float, Float)] -> Picture                    -- 折れ線（太さ 1.2 以下は細い線）
lineP = linePA 255

linePA :: Float -> Float -> RGB -> [(Float, Float)] -> Picture
linePA a wt c pts = case pts of
  (_ : _ : _) -> Color (colA a c) (if wt <= 1.2 then Line pts else thickPath wt pts)
  _ -> Blank

seg :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture   -- 透明度 a、太さ wt の線分
seg a wt c x1 y1 x2 y2 = linePA a wt c [(x1, y1), (x2, y2)]

kamiBg :: Env -> Picture                      -- 方眼の入った製図用紙（ふつうの大きさのときは 1 回だけ作って使いまわす）
kamiBg env = if envW env == 1280 && envH env == 800 then bg1280 else paper (envW env) (envH env)

bg1280 :: Picture
bg1280 = paper 1280 800

paper :: Float -> Float -> Picture
paper w h = Pictures [ Color (colA a (120, 190, 208)) (Line ps) | (a, d) <- [(28, 20), (66, 100)], ps <- [ [(x + 0.5, 0), (x + 0.5, h)] | x <- upto d w ] ++ [ [(0, y + 0.5), (w, y + 0.5)] | y <- upto d h ] ]
  where upto d m = takeWhile (<= m) (iterate (+ d) 0)

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ Color (col shu) (Polygon [(0, 20), (12, 20), (12, 46), (0, 46)]), say t 30 41 ink 21 L, sayFit s 30 66 dimc 14 L (envW env - 60) ]

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: back to auto)") (envW env - 234) (envH env - 14) (if on then shu else dimc) 14 R

panelBox :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の、角のまるいパネル
panelBox = panelR 12

rectSF :: Float -> RGB -> RGB -> Float -> Float -> Float -> Float -> Float -> Picture   -- 太さ wt の線 sc で囲み、fc で塗った、角の半径 r の四角
rectSF wt sc fc r x y w h = Pictures [Color (col fc) (Polygon ps), lineP wt sc (ps ++ take 1 ps)]
  where ps = roundPts r x y w h

maxOf :: [Double] -> Double                   -- 最大（空なら 0）
maxOf xs = case xs of { [] -> 0; (y : ys) -> foldl' max y ys }

boxA :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture     -- 透明度 a、左上が (x, y) の長方形
boxA a c x y w h = Color (colA a c) (rect (x + w / 2) (y + h / 2) w h)

frameR :: Float -> RGB -> Float -> Float -> Float -> Float -> Float -> Picture   -- 太さ wt の、角のまるい枠
frameR wt c r x y w h = lineP wt c (let ps = roundPts r x y w h in ps ++ take 1 ps)

dashSeg :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture  -- 点線
dashSeg a wt c x1 y1 x2 y2 =
  let l = sqrt ((x2 - x1) ^ (2 :: Int) + (y2 - y1) ^ (2 :: Int))
      p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)
  in if not (l > 0) then Blank else Pictures [ linePA a wt c [p s, p (min l (s + 5))] | s <- takeWhile (< l) (iterate (+ 10) 0) ]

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

replicateR :: Int -> Rand a -> Rand [a]       -- n 回くり返して結果を順に集める
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

toFixed :: Int -> Double -> Double            -- 小数 d 桁に丸める
toFixed d v = i2d (jsRound (v * 10 ^ d)) / 10 ^ d

btn :: Float -> Float -> Float -> Float -> String -> RGB -> Bool -> Float -> Picture   -- ボタン。on = 朱でぬる
btn x y w h s c on sz = Pictures [ rectSF (if on then 2.4 else 1.6) (if on then shu else c) (if on then (253, 226, 216) else panelc) (min 8 (h / 3)) x y w h
  , sayFit s (x + w / 2) (y + h / 2 + sz * 0.42) (if on then shu else ink) sz C (max 10 (w - 8)) ]

arrowTo :: Float -> Float -> Float -> Float -> RGB -> Float -> Float -> Picture        -- 矢印（太さ sw、頭の大きさ s）
arrowTo x1 y1 x2 y2 c sw s
  | d < 1e-6 = Blank
  | otherwise = Pictures [ seg 255 sw c x1 y1 (x2 - ux * s * 0.8) (y2 - uy * s * 0.8), Color (col c) (Polygon [(x2, y2), (x2 - ux * s - uy * s * 0.5, y2 - uy * s + ux * s * 0.5), (x2 - ux * s + uy * s * 0.5, y2 - uy * s - ux * s * 0.5)]) ]
  where { d = sqrt ((x2 - x1) * (x2 - x1) + (y2 - y1) * (y2 - y1)); ux = (x2 - x1) / d; uy = (y2 - y1) / d }

-- ---- グラフの道具：左上 (gx, gy)、幅 gw、高さ gh、x の範囲 gx0〜gx1、y の範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX, gY :: G -> Double -> Float
gX g v = gx g + d2f (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g
gY g v = gy g + gh g - d2f (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture   -- 枠、目盛り、横と縦の名前
plotAxes g xl yl xt yt = Pictures (
  [ panelR 6 (gx g) (gy g) (gw g) (gh g) ]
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
