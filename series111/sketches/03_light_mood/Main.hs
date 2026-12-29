-- ============================================
-- 03 光の色と明るさ ─ 色温度 [K]（低いとだいだい色、高いと青白い）と照度 [lx] を変えて、夜の部屋を照らす。
-- 光の色は、熱した黒い物体の光（黒体）を波長ごとに足して計算。「低い照度には低い色温度が快い」というクルーゾフの図（1941）は有名だが、のちの再分析は支持していない。
-- そこで 2 つの合成の世界を用意：世界 1 は「図のとおりの組み合わせの効果がある」、世界 2 は「明るさだけで決まる」。評価から見分けられる？
-- ← → 色温度　↑↓ 照度　Z 世界を変える　N 評価をやり直す　クリック 図の上の点へ　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

noiseSd :: Double                             -- ★ 合成の評価者の答えのばらつき（−3〜3 の評価に対して）
noiseSd = 0.9

type V3d = (Double, Double, Double)           -- 線形の（赤, 緑, 青）

hump :: Double -> Double -> Double -> Double -> Double
hump x m a b = let t = (x - m) * (if x < m then a else b) in exp (-0.5 * t * t)

-- 黒体の光 → (赤, 緑, 青)（sRGB の線形の値、明るさ Y = 1）。色を感じる 3 つの曲線は、山の足し算による近似
blackBody :: Double -> V3d
blackBody t = (3.2406 * x - 1.5372 - 0.4986 * z, -0.9689 * x + 1.8758 + 0.0415 * z, 0.0557 * x - 0.204 + 1.057 * z)
  where
    (sx, sy, sz) = foldl' add (0, 0, 0) (map i2d [380, 385 .. 780])
    add (!a, !b, !c) l =
      let p = 1e13 / (l * l * l * l * l * (exp (1.4388e7 / (l * t)) - 1))
      in ( a + p * (0.362 * hump l 442 0.0624 0.0374 + 1.056 * hump l 599.8 0.0264 0.0323 - 0.065 * hump l 501.1 0.049 0.0382)
         , b + p * (0.821 * hump l 568.8 0.0213 0.0247 + 0.286 * hump l 530.9 0.0613 0.0322)
         , c + p * (1.217 * hump l 437 0.0845 0.0278 + 0.681 * hump l 459 0.0385 0.0725) )
    x = sx / sy
    z = sz / sy

chroma :: Double -> (Double, Double)          -- 色度座標
chroma t = (x / (x + y + z), y / (x + y + z))
  where
    (r, g, b) = blackBody t
    x = 0.4124 * r + 0.3576 * g + 0.1805 * b
    y = 0.2126 * r + 0.7152 * g + 0.0722 * b
    z = 0.0193 * r + 0.1192 * g + 0.9505 * b

enc :: Double -> Float
enc v0 = d2f (255 * (if v <= 0.0031308 then 12.92 * v else 1.055 * v ** (1 / 2.4) - 0.055))
  where v = clampv v0 0 1

top3 :: V3d -> Double
top3 (a, b, c) = max a (max b c)

lampCol :: V3d -> RGB                         -- いちばん強い成分を 255 にそろえた色
lampCol q@(a, b, c) = let m = top3 q in (enc (a / m), enc (b / m), enc (c / m))

-- 物の色（0〜255）を光 c と明るさ e（0〜1）で照らす。目のなれを、光の色を少し白へ寄せて表す（この教材で決めた模型）
litCol :: V3d -> Double -> RGB -> RGB
litCol q@(a, b, c) e (r0, g0, b0) = (f r0 a, f g0 b, f b0 c)
  where { m = top3 q; f v k = enc ((f2d v / 255) ** 2.2 * (max 0 k / m) ** 0.7 * (0.03 + 1.1 * e)) }

normE, normT :: Double -> Double              -- 10^1.2〜10^3 lx → −1〜1、1800〜10000 K → −1〜1
normE e = (logBase 10 e - 2.1) / 0.9
normT t = (log t - log 4243) / log (10000 / 4243)

liking :: Int -> Double -> Double -> Double   -- 植えつけた「快さ」（−3〜3）。x = 照度、c = 色温度
liking w t e = if w == 0 then 0.6 + 0.4 * x + 1.6 * x * c - 0.8 * c * c else 1.0 + 1.0 * x - 0.9 * x * x
  where { x = normE e; c = normT t }

-- 部屋ごとの（照度, 色温度, 平均）、組み合わせの効果 b と確からしさ t、明るさの効果
data Survey = Survey { cells :: ![(Double, Double, Double)], effB, effT, effBright :: !Double }

survey :: Int -> Int -> Survey                -- 合成の評価者 24 人 × 25 の部屋（照度 5 × 色温度 5）→ 部屋ごとの平均と、あてはめ
survey w seed = Survey cs (at' b 5 0) (at' b 5 0 / at' se 5 1) (at' b 1 0)
  where
    rooms = [ (10 ** (1.2 + 0.45 * i2d i), 1800 * (10000 / 1800) ** (i2d j / 4)) | i <- [0 .. 4 :: Int], j <- [0 .. 4 :: Int] ]
    (who, zs) = withSeed (300 + 7 * seed + w) ((,) <$> replicateR 24 (fmap (* 0.5) randn) <*> replicateR 25 (replicateR 24 randn))
    votes = [ [ liking w t e + p + noiseSd * z | (p, z) <- zip who z1 ] | ((e, t), z1) <- zip rooms zs ]
    cs = [ let m = sumOf v / 24 in m `seq` (e, t, m) | ((e, t), v) <- zip rooms votes ]
    (b, se) = fitLsq [ [1, x, c, x * x, c * c, x * c] | (e, t) <- rooms, let { x = normE e; c = normT t }, _ <- who ] (concat [ zipWith (-) v who | v <- votes ])

-- クルーゾフの図の「形だけ」をまねた帯の (下の端, 上の端) K（e = 照度の目もり 0〜1。数値は読みとれない略図）
region :: Double -> (Double, Double)
region e = (1900 + 1000 * e, 2500 + 7500 * e ** 0.8)

strip :: [RGB]                                -- 1800〜10000 K の色の帯（1 回だけ計算）
strip = [ lampCol (blackBody (1800 * (10000 / 1800) ** (i2d i / 59))) | i <- [0 .. 59 :: Int] ]

data World = World { cct, lux :: !Double, world, seed :: !Int, clock, tm :: !Double, dat :: !Survey, auto :: !Bool }

start03 :: World
start03 = World 2700 150 0 1 0 0 (survey 0 1) True

main :: IO ()
main = runSketch (sketch "111-03 Colour and brightness of light" start03)
  { skBack = col yuka
  , skStart = \_ -> printSelfTest selfTest >> pure start03
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "light_mood" env (scene env w) >> pure w
      k -> pure (onEvent env ev k w) }

step :: Double -> World -> World
step dt w0
  | not (auto w) = w
  | otherwise = (if k == world w then w else ask k (seed w) w) { clock = c, cct = exp (log 4243 + log (10000 / 4243) * 0.9 * sin a), lux = 10 ** (2.1 + 0.8 * sin (2 * a + 0.6)) }
  where
    w = w0 { tm = tm w0 + dt }
    c = clock w + dt
    a = c * 2 * pi / 18
    k = floorI (c / 9) `mod` 2

ask :: Int -> Int -> World -> World           -- 評価を集めなおす
ask k s w = w { world = k, seed = s, dat = survey k s }

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w
  | Just (mx, my) <- clickOf env ev =
      let { g = chartG env; u = f2d ((mx - gx g) / gw g); v = 1 - f2d ((my - gy g) / gh g) }
      in if u >= 0 && u <= 1 && v >= 0 && v <= 1 then m { lux = 10 ** (1 + 2.2 * u), cct = clampv (1600 * (11500 / 1600) ** v) 1800 10000 } else w
  | otherwise = case k of
      Ch 'a' -> w { auto = not (auto w) }
      Ch 'r' -> start03
      ArrL -> m { cct = max 1800 (cct w / 1.06) }
      ArrR -> m { cct = min 10000 (cct w * 1.06) }
      ArrU -> m { lux = min 1500 (lux w * 1.25) }
      ArrD -> m { lux = max 10 (lux w / 1.25) }
      Ch 'z' -> ask (1 - world w) (seed w) m
      Ch 'n' -> ask (world w) (seed w + 1) m
      _ -> w
  where m = w { auto = False }

chartG :: Env -> G
chartG env = let rx = 40 + envW env * 0.55 + 60 in G rx 122 (envW env - rx - 40) (envH env * 0.45) 1 3.2 (log 1600) (log 11500)

scene :: Env -> World -> Picture
scene env w = view env (
  [ yukaBg env
  , hudTitle env "The colour and brightness of light" "LEFT RIGHT colour temp.   UP DOWN illuminance   Z change the world   N new ratings   click the chart   A auto   R restart   S save"
  , nightRoom w x y wd h, frameP x y wd h ]
  ++ [ boxA 255 q (x + wd * i2f i / 60) sy (wd / 60 + 0.7) 22 | (i, q) <- ixs strip ]
  ++ [ polyA 255 ink [(px, sy + 20), (px - 8, sy + 34), (px + 8, sy + 34)], say "1800 K" x (sy + 48) dimc 14 L, say "10000 K" (x + wd) (sy + 48) dimc 14 R
     , say (fmtN (cct w) 0 ++ " K    " ++ fmtN (lux w) 0 ++ " lx") (x + wd / 2) (sy + 56) ink 18 C
  -- ---- 右上：照度 × 色温度 の図
     , plotAxes g "" "colour temperature [K]:  dot = mean synthetic rating" [] [] ]
  ++ [ say (show v) (gX g (logBase 10 (i2d v))) (gy g + gh g + 18) dimc 14 C | v <- [10, 100, 1000 :: Int] ]
  ++ [ say (show v) (gx g - 5) (gY g (log (i2d v)) + 4) dimc 14 R | v <- [2000, 4000, 8000 :: Int] ]
  ++ [ say "illuminance [lx], log" (gx g + gw g) (gy g + gh g + 37) ink 14 R ]
  ++ [ polyA 60 kigi [(a, lo1), (b, lo2), (b, hi2), (a, hi1)] | ((a, lo1, hi1), (b, lo2, hi2)) <- zip band (drop 1 band) ]
  ++ [ say "shape of Kruithof's figure (sketch)" (gx g + gw g - 8) (gY g (log 2230) + 4) (mixCol kigi ink 0.4) 14 R ]
  ++ [ Pictures [dotA 255 (255, 255, 255) a b (s + 2), dotA 255 (if v > 0 then mixCol (240, 226, 190) kaki v else mixCol (226, 226, 224) aiiro (-v)) a b s]
     | (e, t, m) <- cells (dat w), let { v = clampv (m / 2) (-1) 1; s = 10 + 13 * d2f (abs v); a = gX g (logBase 10 e); b = gY g (log t) } ]
  ++ [ ringAt 255 3 ink (gX g (logBase 10 (lux w))) (gY g (log (cct w))) 32
     , sayFit ("Synthetic world " ++ show (world w + 1) ++ ": " ++ (if world w == 1 then "only brightness matters" else "the combination matters")) rx q kaki 16 L rw
     , panelBox rx (q + 14) rw 78, say "effect of illuminance x colour temperature" (rx + 14) (q + 38) ink 14 L
     , say (fmtN (effB (dat w)) 2) (rx + 14) (q + 76) ink 24 L, say ("certainty t = " ++ fmtN t1 1) (rx + rw - 14) (q + 72) (if abs t1 > 3 then kaki else dimc) 16 R
     , sayBox (if abs t1 > 3 then "|t| > 3: a clear combined effect. In this world, a band like the famous figure comes out of the data."
               else "|t| <= 3: no combined effect, only brightness (" ++ fmtN (effBright (dat w)) 2 ++ "). Later re-analyses do not support the famous band either.") rx (q + 118) rw dimc
     , autoBadge env (auto w), drawSelfTest env ])
  where
    (x, y, wd, h) = (40, 90, envW env * 0.55, envH env - 196)
    sy = y + h + 18
    px = x + wd * d2f (log (cct w / 1800) / log (10000 / 1800))
    g = chartG env
    (rx, rw) = (gx g, gw g)
    band = [ (gX g (1 + 2.2 * e), gY g (log lo), gY g (log (min 10000 hi))) | i <- [0 .. 20 :: Int], let { e = i2d i / 20; (lo, hi) = region e } ]
    q = gy g + gh g + 66
    t1 = effT (dat w)

nightRoom :: World -> Float -> Float -> Float -> Float -> Picture
nightRoom w x y wd h = clipBox x y wd h 16 (
  [ gradBox x y wd (h * 0.73) (lit (226, 214, 190)) (lit (240, 226, 198)), gradBox x (y + h * 0.72) wd (h * 0.28) (lit (172, 178, 120)) (lit (146, 152, 92))
  , gradBox (x + wd * 0.07) (y + h * 0.1) (wd * 0.27) (h * 0.42) (26, 34, 68) (58, 62, 100), dotA 255 (250, 244, 214) (x + wd * 0.27) (y + h * 0.2) 30
  , frameR 9 wood 2 (x + wd * 0.07) (y + h * 0.1) (wd * 0.27) (h * 0.42), seg 255 9 wood (x + wd * 0.205) (y + h * 0.1) (x + wd * 0.205) (y + h * 0.52)
  , softDot lx ly (h * 0.75) lc (0.18 + 0.5 * e), seg 255 2 (lit (70, 60, 50)) lx y lx (ly - 40), ell 255 (mixCol (60, 54, 50) lc (0.35 + 0.65 * e)) lx ly 132 92 ]
  ++ [ ellL 120 1 (mixCol lc ink 0.3) lx ly 132 (92 * k / 4) | k <- [1, 2, 3] ]
  ++ [ boxA 255 (lit (150, 104, 62)) (x + wd * 0.44) (y + h * 0.76) (wd * 0.02) (h * 0.13), boxA 255 (lit (150, 104, 62)) (x + wd * 0.76) (y + h * 0.76) (wd * 0.02) (h * 0.13), roundA 255 (lit (150, 104, 62)) 6 (x + wd * 0.4) (y + h * 0.72) (wd * 0.42) (h * 0.045)
     , roundA 255 (lit (236, 236, 230)) 6 (x + wd * 0.47) (y + h * 0.65) 44 (h * 0.07) ]
  ++ [ Pictures [ell 255 (lit c) (x + wd * (0.6 + 0.05 * k)) (y + h * 0.69) 44 38, ell 255 (lit (90, 130, 60)) (x + wd * (0.6 + 0.05 * k)) (y + h * 0.66) 18 8] | (k, c) <- zip [0 ..] [(222, 104, 40), (226, 140, 50), (212, 86, 40)] ]
  ++ [ roundA 255 (lit (74, 106, 160)) 8 (x + wd * 0.74) (y + h * 0.58) 32 (h * 0.14) ]
  ++ [ ell 255 (lit (110, 152, 84)) (x + wd * 0.74 + 16 + 34 * sin (k * 1.9)) (y + h * 0.52 + 16 * cos (k * 2.3)) 38 18 | k <- [0 .. 6] ]
  ++ [ critter (x + wd * 0.28) (y + h * 0.96) (h * 0.3) (lit (226, 186, 140)) calm { look = (0.7, -0.3), blink = blinkAt (tm w) 4 } ])
  where
    c0 = blackBody (cct w)
    e = clampv ((logBase 10 (lux w) - 0.8) / 2.4) 0 1
    lit = litCol c0 e
    lc = lampCol c0
    wood = lit (150, 112, 70)
    (lx, ly) = (x + wd * 0.6, y + h * 0.27)

-- ---------- やってみよう ----------
-- 1. 2700 K と 6500 K で、柿の色と青い花びんはどう変わる？ 光の色は、物の色も変える
-- 2. Z で世界を変えて、25 個の円の並び方をくらべよう。どちらが「斜め」？
-- 3. ★ noiseSd を 4 にすると、世界 1 の t はどうなる？ ばらつきが大きいと、ある効果も見えにくい
-- 4. 有名な図は、なぜ長く信じられるのだろう。だれが、どんな条件で、何人に聞いたかを確かめよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("色温度が上がると、赤 ÷ 青 はいつも下がる", and (zipWith (>) rb (drop 1 rb)) && length rb == 7)
  , ("6500 K の光はほぼ白：赤・緑・青が 1 から ±6 % 以内", near wr 1 0.06 && near wg 1 0.06 && near wb 1 0.06 && (let (r, _, _) = blackBody 1800 in r > 2))
  , ("色度座標：2856 K → (0.447, 0.408)、6500 K → (0.313, 0.324) から ±0.004", near (fst a) 0.4476 0.004 && near (snd a) 0.4074 0.004 && near (fst b) 0.3135 0.004 && near (snd b) 0.3237 0.004)
  , ("世界 1：植えつけた組み合わせの効果 1.6 を、10 回とも ±0.3 以内で取りもどす（t > 10）", all (\q -> near (effB q) 1.6 0.3 && effT q > 10) (many 0))
  , ("世界 2：組み合わせの効果はない。10 回のうち 9 回以上で |t| ≤ 3、平均は 0 ± 0.1", length (filter ((<= 3) . abs . effT) (many 1)) >= 9 && near (meanOf (map effB (many 1))) 0 0.1)
  , ("世界 2 でも、明るさの効果 1.0 は見つかる（±0.2）", all (\q -> near (effBright q) 1 0.2) (many 1))
  , ("6500 K・明るい部屋では、灰色の物はほぼ灰色に見える", let (r, g, u) = litCol white 0.6 (200, 200, 200) in maximum [r, g, u] - minimum [r, g, u] < 8 && r > 80) ]
  where
    rb = [ r / max 1e-4 u | t <- [1800, 2500, 3500, 5000, 6500, 8000, 10000], let (r, _, u) = blackBody t ]
    white@(wr, wg, wb) = blackBody 6500
    a = chroma 2856
    b = chroma 6500
    many w = [ survey w s | s <- [1 .. 10] ]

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
