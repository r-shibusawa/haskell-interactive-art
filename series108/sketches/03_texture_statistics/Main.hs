-- ============================================
-- 03 地紋の数 ─ 布や石の模様を、2 つの道具で数にする。
--   自己相関：模様を (dx, dy) だけずらして自分と重ね、どれだけ合うか（−1〜1）。しまなら、間隔ぶんずらすとまた合う
--   となり合う画素の表：左の画素の濃さ i と、右の画素の濃さ j の組が、どれだけ多いか（8 × 8 マス。全部足すと 1）
-- 植えた「細かさ・方向・規則正しさ」を、模様だけから読みとれるかをくらべる。
-- 1〜3 模様の種類　← → 細かさ　↑↓ 方向　Z X 規則正しさ　N 別の乱れ　A 自動　R はじめから　S 画面を保存（SVG）
-- （画像の特徴のつづきは series86、ノイズは series82）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl')
import Data.Maybe (fromMaybe)
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word32, Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

nT :: Int                                     -- 板の 1 辺の画素の数
nT = 128

kinds :: [String]
kinds = ["stripes", "checked weave", "stone"]

demos :: [(Int, Double, Double, Double)]      -- ★ 自動で見せる（種類, 横の回数, たての回数, 規則正しさ）
demos = [(0, 8, 0, 0.95), (0, 6, 4, 0.9), (0, 6, 4, 0.55), (1, 7, 3, 0.95), (1, 9, 0, 0.7), (2, 7, 4, 0), (0, 3, 12, 0.85)]

data Found = Found { fAcross :: !Int, fPeriod, fPeak :: !Double, fLine :: !Vec }   -- くり返す方向 [度]、間隔、山の高さ、その向きの自己相関

data Nums = Nums { nDiff, nSame, nFew :: !Double }     -- 差の大きさ・なめらかさ・かたより

data An = An { aF :: !Found, aP :: !Vec, aT :: !Nums, aKx, aKy :: !Int, aTex, aMap :: !Picture }

data World = World { wCom :: !Com, wKind :: !Int, wPer, wDir, wReg :: !Double, wSeed, wDemo :: !Int, wClock :: !Double, wAn :: !An }

start03 :: World
start03 = useDemo (World com0 0 8 0 0.95 5 0 0 (analyse 0 8 0 0.95 5))

useDemo :: World -> World
useDemo w = let (k, a, b, r) = at' demos (wDemo w) (0, 8, 0, 0.95) in renew w { wKind = k, wPer = hypot a b, wDir = atan2 b a, wReg = r }

renew :: World -> World                       -- 波の数は、板の中でちょうど整数回くり返すように丸める（はしがつながる）
renew w = w { wAn = analyse (wKind w) (jsRound (wPer w * cos (wDir w))) (jsRound (wPer w * sin (wDir w))) (wReg w) (wSeed w) }

-- 模様（0〜1）。規則正しさが低いほど、波がゆれて、ざらつきがまざる
patternOf :: Int -> Int -> Int -> Double -> Int -> Vec
patternOf kind kx ky reg seed = U.generate (nT * nT) one
  where
    len = hypot (i2d kx) (i2d ky)
    ws = if kind == 2 then bumpWaves seed 40 (len * 0.35) (len * 1.5) 1 else bumpWaves seed 10 1 5 1
    q = 1 - reg
    tot = sqrt (sum' [ sq (wvH v) | v <- ws ] / 2)
    n = i2d nT
    s = seedOf (seed + 1)
    -- 波の足し算 cos(a + b) = cos a cos b − sin a sin b を、横とたての表にしておく
    m = length ws
    tab f = U.concat [ U.generate nT (\i -> f (2 * pi * i2d (wvX v) * i2d i / n)) | v <- ws ]
    tabY f = U.concat [ U.generate nT (\j -> wvH v * f (2 * pi * i2d (wvY v) * i2d j / n + wvPh v)) | v <- ws ]
    (cx, sx, cy, sy) = (tab cos, tab sin, tabY cos, tabY sin)
    wave i j = go 0 0
      where go !k !acc | k >= m = acc / tot
                       | otherwise = go (k + 1) (acc + U.unsafeIndex cx (k * nT + i) * U.unsafeIndex cy (k * nT + j) - U.unsafeIndex sx (k * nT + i) * U.unsafeIndex sy (k * nT + j))
    one o = clampv (v + 0.12 * (if kind == 2 then 0.3 else q) * gaussAt s o) 0 1
      where
        (j, i) = o `quotRem` nT
        f = wave i j
        a = 2 * pi * i2d (kx * i + ky * j) / n + 2.2 * q * f
        b = 2 * pi * i2d (kx * j - ky * i) / n + 2.2 * q * f
        v | kind == 2 = 0.5 + 0.22 * f
          | kind == 0 = 0.5 + 0.38 * cos a
          | otherwise = 0.5 + 0.22 * cos a + 0.22 * cos b

-- 自己相関：フーリエ変換 → 大きさの 2 乗 → もどす（はしはつながっているとみなす）
autoCorr :: Vec -> Vec
autoCorr g = U.map (/ (if z == 0 then 1 else z)) out
  where
    m = meanV g
    tw = twiddle nT
    z = ix out 0
    out = runST $ do
      re <- U.thaw (U.map (subtract m) g)
      im <- M.replicate (nT * nT) 0
      a <- M.new nT
      b <- M.new nT
      let two = do
            forM_ [0 .. nT - 1] $ \j -> fftM tw (M.slice (j * nT) nT re) (M.slice (j * nT) nT im)
            forM_ [0 .. nT - 1] $ \i -> do
              forM_ [0 .. nT - 1] $ \j -> M.unsafeRead re (j * nT + i) >>= M.unsafeWrite a j >> M.unsafeRead im (j * nT + i) >>= M.unsafeWrite b j
              fftM tw a b
              forM_ [0 .. nT - 1] $ \j -> M.unsafeRead a j >>= M.unsafeWrite re (j * nT + i) >> M.unsafeRead b j >>= M.unsafeWrite im (j * nT + i)
      two
      forM_ [0 .. nT * nT - 1] $ \o -> do
        x <- M.unsafeRead re o
        y <- M.unsafeRead im o
        M.unsafeWrite re o (x * x + y * y)
        M.unsafeWrite im o 0
      two
      U.unsafeFreeze re

acAt :: Vec -> Double -> Double -> Double     -- 画素の間も読めるように、まわりの 4 点をまぜる
acAt c x y = (1 - v) * ((1 - u) * at2 i j + u * at2 (i + 1) j) + v * ((1 - u) * at2 i (j + 1) + u * at2 (i + 1) (j + 1))
  where
    i = floor x :: Int
    j = floor y :: Int
    u = x - i2d i
    v = y - i2d j
    at2 a b = U.unsafeIndex c ((b `mod` nT) * nT + a `mod` nT)

-- しまの走る方向（ずらしても合いつづける向き）→ それと直角の向きで、最初に「また合う」距離
findPeriod :: Vec -> Found
findPeriod c = Found ((along + 90) `mod` 180) (i2d end * 0.25) (if end < n - 2 then ix v end else 0) v
  where
    deg d = i2d d * pi / 180
    total d = sum' [ acAt c (r * cos (deg d)) (r * sin (deg d)) | r <- [2 .. 30] ]
    (_, along) = foldl' (\(b, a) d -> let s = total d in if s > b + 1e-9 then (s, d) else (b, a)) (-9, 0) [0 .. 179 :: Int]
    t = deg (along + 90)
    v = U.generate 241 (\k -> let r = i2d k * 0.25 in acAt c (r * cos t) (r * sin t))
    n = U.length v
    low = headOr (n - 2) [ i | i <- [1 .. n - 2], not (i < n - 2 && ix v (i + 1) < ix v i) ]
    end = headOr (n - 2) [ i | i <- [low .. n - 2], not (i < n - 2 && not (ix v i >= ix v (i - 1) && ix v i > ix v (i + 1) && ix v i > ix v low + 0.1)) ]

-- となり合う画素の表（8 段階の濃さ）。割合なので、全部足すと 1
pairTable :: Vec -> Int -> Int -> Vec
pairTable g dx dy = U.map (\k -> i2d k / i2d (nT * nT)) (U.accumulate (+) (U.replicate 64 (0 :: Int)) (U.generate (nT * nT) (\o -> let (j, i) = o `quotRem` nT in (8 * U.unsafeIndex q o + U.unsafeIndex q (((j + dy) `rem` nT) * nT + (i + dx) `rem` nT), 1))))
  where q = U.map (\v -> min 7 (floor (v * 8))) g :: U.Vector Int

tableNums :: Vec -> Nums
tableNums p = Nums (f (\d v -> v * d * d)) (f (\d v -> v / (1 + d * d))) (f (\_ v -> v * v))
  where f h = U.sum (U.imap (\k v -> h (i2d (k `quot` 8 - k `rem` 8)) v) p)

analyse :: Int -> Int -> Int -> Double -> Int -> An
analyse kind kx ky reg seed = An (findPeriod c) p (tableNums p) kx ky tex mp
  where
    g = patternOf kind kx ky reg seed
    c = autoCorr g
    p = pairTable g 2 0
    (ca, cb) = at' [((0.09, 0.13, 0.18), (0.8, 0.86, 0.86)), ((0.36, 0.1, 0.05), (0.85, 0.6, 0.4)), ((0.2, 0.2, 0.2), (0.8, 0.76, 0.68))] kind ((0, 0, 0), (1, 1, 1))
    tex = unitImg nT nT (\i j -> let { (r, h, b) = mixL ca cb (U.unsafeIndex g (j * nT + i)); s = if odd (i + j) then 1 else 0.82 } in lightPix (r * s) (h * s) (b * s))
    mp = unitImg 97 97 (\i j -> let { v = acAt c (i2d (i - 48)) (i2d (j - 48)); (r, h, b) = if v > 0 then mixL (0.86, 0.82, 0.74) (0.5, 0.1, 0.04) v else mixL (0.86, 0.82, 0.74) (0.03, 0.2, 0.28) (negate v) } in lightPix r h b)

main :: IO ()
main = runSketch (sketch "108-03 Texture statistics" start03)
  { skBack  = col linenC
  , skStart = \_ -> printSelfTest selfTest >> pure start03
  , skStep  = \_ dt w -> pure (step (secs dt) w)
  , skDraw  = draw
  , skEvent = event }

step :: Double -> World -> World
step dt w
  | not (cAuto (wCom w)) = w
  | c > 3.2 = useDemo w { wClock = 0, wDemo = (wDemo w + 1) `mod` length demos }
  | otherwise = w { wClock = c }
  where c = wClock w + dt

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Numbers of a texture: spacing, direction, regularity"
      ("1-3: pattern (" ++ at' kinds (wKind w) "" ++ ")   left/right: fineness   up/down: direction   Z X: regularity " ++ fmtN (wReg w) 2 ++ "   N: new noise   A: auto   R: restart   S: save")
  , placeImg x0 y0 sz sz (aTex an)
  , Pictures [ txt 14 (if k == 0 then dimC else if c == 2 then terraC else inkC) (x0 + at' [0, 130, 290] c 0) (y0 + sz + 34 + i2f k * 25) s | (k, r) <- zip [0 :: Int ..] table, (c, s) <- zip [0 :: Int ..] r ]
    -- 中：自己相関の地図（まん中 = ずらさない）
  , txt 14 inkC mx (y0 + 6) "autocorrelation"
  , placeImg mx (y0 + 18) ms ms (aMap an)
  , if clear then Pictures [Color white (Pictures [lineW 3 (cx, cy) (px, py), circleAt cx cy 7, circleAt px py 17]), Color (col deepC) (circleAt px py 12)] else Blank
  , txt 14 dimC mx (y0 + ms + 38) "red: match  blue: opposite"
    -- 右：となり合う画素の表
  , txt 14 inkC gxx (y0 + 6) "pixel pairs, 2 px apart"
  , Pictures [ Color (col (mixCol panelC terraC (sqrt (ix (aP an) (8 * i + j) / top)))) (rectTL (gxx + i2f j * cell) (y0 + 18 + i2f i * cell) (cell - 1.5) (cell - 1.5)) | i <- [0 .. 7], j <- [0 .. 7] ]
  , txt 14 dimC gxx (y0 + ms + 38) "down: left, across: right"
    -- 右下：読みとった方向の自己相関と 3 つの数
  , plotAxes g "autocorrelation along the found direction" "shift [pixels]" [0, 15, 30, 45, 60] [-1, 0, 1]
  , Color (col lineC) (Line [(gx g, gY g 0), (gx g + gw g, gY g 0)])
  , drawCurve g terraC 3 [ (i2d i * 0.25, v) | (i, v) <- zip [0 :: Int ..] (U.toList (fLine f)) ]
  , if clear then Pictures [dotAt g (col deepC) 13 (fPeriod f) (fPeak f), txt 14 deepC (gX g (fPeriod f) + 12) (gY g (fPeak f) - 4) "matches again"] else Blank
  , Pictures [ Pictures [txt 14 inkC mx y nm, hbar (mx + 190) (y - 11) (rest - 270) 12 v slateC, txtR 14 inkC (mx + rest) y (fmtN s 2)]
             | (i, (nm, v, s)) <- zip [0 ..] [("neighbour gap", nDiff t / 8, nDiff t), ("smoothness", nSame t, nSame t), ("few pairs only", nFew t * 4, nFew t)], let y = y3 + 25 * i ]
  , autoBadge env (wCom w), drawSelfTest env selfTest ]
  where
    an = wAn w
    f = aF an
    t = aT an
    (x0, y0) = (30, 100)
    sz = min (envH env - 260) (envW env * 0.42)
    clear = fPeak f > 0.2
    stone = wKind w == 2
    pl = i2d nT / max 1e-9 (hypot (i2d (aKx an)) (i2d (aKy an)))
    table = [ ["", "planted", "read from it"]
            , ["spacing", if stone then "none" else fmtN pl 1 ++ " px", if clear then fmtN (fPeriod f) 1 ++ " px" else "not clear"]
            , ["repeats at", if stone then "none" else fmtN (dirDeg (aKx an) (aKy an)) 0 ++ " deg" ++ (if wKind w == 1 then " (+90)" else ""), if clear then show (fAcross f) ++ " deg" else "-"]
            , ["regularity", if stone then "-" else fmtN (wReg w) 2, "peak height " ++ fmtN (fPeak f) 2] ]
    mx = x0 + sz + 48
    rest = envW env - mx - 36
    ms = min ((rest - 50) / 2) (envH env * 0.36)
    cx = mx + ms / 2
    cy = y0 + 18 + ms / 2
    a = i2d (fAcross f) * pi / 180
    r = d2f (fPeriod f) * ms / 97
    (px, py) = (cx + r * d2f (cos a), cy + r * d2f (sin a))
    gxx = mx + ms + 50
    cell = ms / 8
    top = max 1e-12 (U.maximum (aP an))
    g = G (mx + 24) (y0 + ms + 88) (rest - 24) (envH env - y0 - ms - 288) 0 60 (-1) 1.45
    y3 = gy g + gh g + 66

dirDeg :: Int -> Int -> Double                -- くり返す方向 [度]（0〜180）
dirDeg kx ky = let d = atan2 (i2d ky) (i2d kx) * 180 / pi in if d < 0 then d + 180 else if d >= 180 then d - 180 else d

event :: Env -> Event -> World -> IO World
event env ev w = case (clickOf env ev, keyOf ev) of
  (Just _, _) -> pure (hand w { wKind = (wKind w + 1) `mod` 3 })
  (_, Just k) -> fromMaybe (pure (key k)) (commonKey "texture_statistics" env k wCom (\c q -> q { wCom = c }) (const start03) draw w)
  _ -> pure w
  where
    hand q = renew q { wCom = manual (wCom q) }
    key k = case k of
      KC c | c >= '1' && c <= '3' -> hand w { wKind = fromEnum c - fromEnum '1' }
      KL -> hand w { wPer = max 3 (wPer w - 1) }
      KR -> hand w { wPer = min 18 (wPer w + 1) }
      KU -> hand w { wDir = wDir w - pi / 12 }
      KD -> hand w { wDir = wDir w + pi / 12 }
      KC 'z' -> hand w { wReg = max 0 (wReg w - 0.1) }
      KC 'x' -> hand w { wReg = min 1 (wReg w + 0.1) }
      KC 'n' -> hand w { wSeed = wSeed w `mod` 99 + 1 }
      _ -> w

-- ---------- やってみよう ----------
-- 1. Z で規則正しさを下げていこう。目で方向がわからなくなるのと、地図の山が消えるのは、どちらが先？
-- 2. 3 の石目では、間隔が読みとれない。それでも変わる数はどれ？　（← → で細かさを変えてみる）
-- 3. 「きちんとした布」「素朴な布」に見えるのは、規則正しさがいくつのとき？　となりの人とくらべよう
-- 4. ★ demos に自分の模様を足そう。(種類, 横の回数, たての回数, 規則正しさ)

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("植えた間隔が、自己相関から読める（5 つのしま、±1 画素）", length runs == 5 && and [ near (fPeriod f) (i2d nT / hypot (i2d a) (i2d b)) 1 | (a, b, f) <- runs ])
  , ("植えた方向も読める（±5°、180° まわしても同じ向き）", and [ min e (180 - e) <= 5 | (a, b, f) <- runs, let e = abs (i2d (fAcross f) - dirDeg a b) ])
  , ("フーリエ変換で求めた自己相関 = 1 つずつ掛けて足した値", near (ix c (3 * nT + 5)) (direct / U.sum (U.map (\v -> sq (v - m)) g)) 1e-9 && near (ix c 0) 1 1e-12 && U.all (\v -> abs v <= 1 + 1e-9) c)
  , ("となり合う画素の表は、足すと 1。左どなりの表は、たてと横を入れかえたもの", near (U.sum p) 1 1e-9 && and [ near (ix p (8 * i + j)) (ix q (8 * j + i)) 1e-12 | i <- [0 .. 7], j <- [0 .. 7] ] && U.length (U.filter (> 0) p) > 8)
  , ("規則正しさを下げるほど、1 間隔ずらしたときの相関が下がる", case [ acAt (autoCorr (patternOf 0 8 0 r 5)) 16 0 | r <- [0.95, 0.6, 0.3] ] of { [u, v, s] -> u > v + 0.1 && v > s + 0.1; _ -> False })
  , ("細かいしまほど、となりとの差が大きく、なめらかさは小さい", nDiff d2 > 2 * nDiff d1 && nSame d2 < nSame d1)
  , ("石目には、はっきりした間隔がない（山が低い）", and [ fPeak (findPeriod (autoCorr (patternOf 2 7 4 0 s))) < 0.4 | s <- [5, 6, 7] ] && fPeak (findPeriod (autoCorr (patternOf 0 7 4 0.95 5))) > 0.8) ]
  where
    runs = [ (a, b, findPeriod (autoCorr (patternOf 0 a b 0.9 5))) | (a, b) <- [(8, 0), (6, 4), (3, 12), (0, 9), (-7, 5)] ]
    g = patternOf 1 6 3 0.8 5
    c = autoCorr g
    m = meanV g
    direct = U.sum (U.imap (\o v -> let (j, i) = o `quotRem` nT in (v - m) * (ix g (((j + 3) `rem` nT) * nT + (i + 5) `rem` nT) - m)) g)
    p = pairTable g 2 0
    q = pairTable g (nT - 2) 0
    d1 = tableNums (pairTable (patternOf 0 4 0 0.95 5) 2 0)
    d2 = tableNums (pairTable (patternOf 0 12 0 0.95 5) 2 0)

-- ==================================================
-- ここから下は「質感の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（布と石：生成りの麻、石板のねずみ色、素焼きの赤茶、うす青の釉薬）
type Vec = U.Vector Double                    -- 数の列

type P2 = (Double, Double)                    -- 平面の点（負荷量なら、軸 1 と軸 2 の目もり）

type RGB = (Float, Float, Float)

linenC, panelC, lineC, inkC, dimC, terraC, glazeC, deepC, slateC, ochreC, okC, badC, skinC, skinLiteC, whiteC :: RGB
linenC = (233, 226, 212)                      -- 背景（生成りの麻）
panelC = (248, 244, 236)
lineC = (208, 198, 181)
inkC = (46, 54, 64)                           -- 文字（石板の濃いねずみ色）
dimC = (104, 99, 92)
terraC = (178, 88, 56)
glazeC = (132, 176, 190)
deepC = (40, 108, 128)
slateC = (98, 112, 126)
ochreC = (192, 144, 70)
okC = (46, 112, 92)
badC = (186, 40, 40)
skinC = (222, 166, 140)
skinLiteC = (240, 206, 188)
whiteC = (255, 255, 255)

mixCol :: RGB -> RGB -> Double -> RGB         -- a から b へ t だけ混ぜる（t は 0〜1 にはさむ）
mixCol (a, b, c) (x, y, z) t0 = (m a x, m b y, m c z)
  where { t = d2f (clampv t0 0 1); m p q = p + (q - p) * t }

type L3 = (Double, Double, Double)            -- 光の量（赤・緑・青。1 が白）や、向き (x, y, z)

mixL :: L3 -> L3 -> Double -> L3
mixL (a, b, c) (x, y, z) t0 = (mixv a x t, mixv b y t, mixv c z t)
  where t = clampv t0 0 1

mixv :: Double -> Double -> Double -> Double
mixv a b t = a + (b - a) * t

sq :: Double -> Double
sq v = v * v

secs :: Float -> Double                       -- 1 フレームの長さ（長すぎるときは 0.05 秒で切る）
secs dt = clampv (realToFrac dt) 0 0.05

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- はさむ（NaN なら a に戻す）
clampv :: Double -> Double -> Double -> Double
clampv v a b = if isNaN v then a else if v < a then a else if v > b then b else v

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

d2f :: Double -> Float                        -- 描くときの Float（NaN・∞ は 0）
d2f v = if isFin v then realToFrac v else 0

i2d :: Int -> Double
i2d = fromIntegral

i2f :: Int -> Float
i2f = fromIntegral

floorI :: Double -> Int
floorI v = floor (clampv v (-1e15) 1e15)

ceilI :: Double -> Int
ceilI v = ceiling (clampv v (-1e15) 1e15)

-- JavaScript の Math.round（.5 は大きいほうへ）
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

sum' :: [Double] -> Double                    -- 前から順に足す
sum' = foldl' (+) 0

meanV :: Vec -> Double
meanV v = if U.null v then 0 else U.sum v / i2d (U.length v)

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

-- 配列の i 番目（なければ 0）
ix :: Vec -> Int -> Double
ix v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

near :: Double -> Double -> Double -> Bool    -- a と b の差が tol 以内
near a b tol = isFin a && abs (a - b) <= tol

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

-- 数を書く（小数 d 桁。"−0.00" は "0.00" に）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "−" else "") ++ (if d > 0 then ip ++ "." ++ fp else ip)
  where
    n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer
    ds = show n
    padded = replicate (d + 1 - length ds) '0' ++ ds
    (ip, fp) = splitAt (length padded - d) padded

-- 有効数字 k 桁の整数 n と 10 の指数 e（|v| ≈ n × 10^(e − k + 1)）
digitsOf :: Int -> Double -> (Integer, Int)
digitsOf k v
  | n1 >= top = (n1 `div` 10, e1 + 1)
  | otherwise = (n1, e1)
  where
    a = toRational (abs v)
    top = 10 ^ k :: Integer
    pick e = (floor (a / (10 ^^ (e - k + 1)) + 1 / 2) :: Integer, e)
    e0 = floor (logBase 10 (abs v)) :: Int
    (n1, e1) = case pick e0 of
      (n, e) | n >= top -> pick (e + 1)
             | n < top `div` 10 -> pick (e - 1)
             | otherwise -> (n, e)

-- 有効数字 k 桁に丸めた数（JavaScript の +v.toPrecision(k)）
roundPrec :: Int -> Double -> Double
roundPrec k v
  | not (isFin v) || v == 0 = 0
  | otherwise = let (n, e) = digitsOf k v in signum v * fromRational (fromIntegral n * 10 ^^ (e - k + 1))

-- 目もりの数字（有効数字 3 桁、小数 2 桁まで。うしろの 0 は書かない）
tickN :: Double -> String
tickN v = if '.' `elem` s then dropEnd (== '.') (dropEnd (== '0') s) else s
  where s = fmtN (roundPrec 3 v) 2
        dropEnd p = reverse . dropWhile p . reverse

-- ---- 種つきの乱数（mulberry32。同じ種なら毎回同じ列 → 同じ結果をくり返せる。p5.js 版と同じ列）
-- 状態は 32 ビットの数で、1 回引くごとに決まった数 rngStep だけ進む。だから k 回先の値へ直接とべる
rngStep :: Word32
rngStep = 0x6d2b79f5

seedOf :: Int -> Word32                       -- 種 s → はじめの状態（0 なら 1）
seedOf s = let w = fromIntegral s in if w == 0 then 1 else w

uniAt :: Word32 -> Int -> Double              -- 状態 s から k 番目（0 から数える）の 0〜1 の一様乱数
uniAt s k =
  let a = s + rngStep * fromIntegral (k + 1)
      t1 = (a `xor` (a `shiftR` 15)) * (a .|. 1)
      t2 = t1 `xor` (t1 + (t1 `xor` (t1 `shiftR` 7)) * (t1 .|. 61))
  in fromIntegral (t2 `xor` (t2 `shiftR` 14)) / 4294967296

-- 状態 s から k 番目の標準正規乱数（ボックス–ミュラー法。1 つに一様乱数を 2 つ使う）
gaussAt :: Word32 -> Int -> Double
gaussAt s k = sqrt (-2 * log (1 - uniAt s (2 * k))) * cos (2 * pi * uniAt s (2 * k + 1))

-- 乱数を順に引く計算（p5.js 版で rnd() を呼ぶ順をそのまま書ける）
newtype R a = R { runR :: Word32 -> (a, Word32) }

instance Functor R where
  fmap f (R g) = R (\s -> case g s of (a, !s') -> (f a, s'))

instance Applicative R where
  pure a = R (\s -> (a, s))
  R f <*> R g = R (\s -> case f s of (h, !s1) -> case g s1 of (a, !s2) -> (h a, s2))

instance Monad R where
  R g >>= k = R (\s -> case g s of (a, !s1) -> runR (k a) s1)

withSeed :: Int -> R a -> a                   -- 種 s から始めて結果だけ
withSeed s m = fst (runR m (seedOf s))

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\s -> (uniAt s 0, s + rngStep))

rndRange :: Double -> Double -> R Double
rndRange a b = fmap (\u -> a + (b - a) * u) rnd

-- ---- 信号の道具：高速フーリエ変換（長さは 2 のべき乗）、スペクトル
-- 回転の表：長さ n（2 のべき乗）の cos と −sin
twiddle :: Int -> (Vec, Vec)
twiddle n = (U.generate h (\k -> cos (2 * pi * i2d k / i2d n)), U.generate h (\k -> negate (sin (2 * pi * i2d k / i2d n))))
  where h = n `div` 2

-- 高速フーリエ変換（re と im を、その場で書きかえる）
fftM :: (Vec, Vec) -> M.MVector s Double -> M.MVector s Double -> ST s ()
fftM (wr, wi) re im = rev 1 0 >> stage 2
  where
    n = M.length re
    rev !i !j = when (i < n) $ do
      let j' = flipBit (n `shiftR` 1) j
      when (i < j') (M.unsafeSwap re i j' >> M.unsafeSwap im i j')
      rev (i + 1) j'
    flipBit b j = if j .&. b /= 0 then flipBit (b `shiftR` 1) (j `xor` b) else j `xor` b
    stage !len = when (len <= n) $ do
      let h = len `shiftR` 1
          sk = n `quot` len
          block !i = when (i < n) (fly i 0 >> block (i + len))
          fly !i !k = when (k < h) $ do
            let a = i + k
                b = a + h
                c = U.unsafeIndex wr (k * sk)
                s = U.unsafeIndex wi (k * sk)
            rb <- M.unsafeRead re b
            ib <- M.unsafeRead im b
            ra <- M.unsafeRead re a
            ia <- M.unsafeRead im a
            let xr = rb * c - ib * s
                xi = rb * s + ib * c
            M.unsafeWrite re b (ra - xr)
            M.unsafeWrite im b (ia - xi)
            M.unsafeWrite re a (ra + xr)
            M.unsafeWrite im a (ia + xi)
            fly i (k + 1)
      block 0
      stage (len * 2)

-- ---- 小さな画素の板。光の量（0〜1）を画面の値に直して、引きのばして描く
type Pix = (Word8, Word8, Word8)

gamTab :: U.Vector Word8                      -- 光の量（0〜1）→ 画面の値の表
gamTab = U.generate 4097 (\i -> fromIntegral (jsRound (255 * (i2d i / 4096) ** (1 / 2.2))))

toByte :: Double -> Word8
toByte v = U.unsafeIndex gamTab (if not (v > 0) then 0 else if v >= 1 then 4096 else truncate (v * 4096))

lightPix :: Double -> Double -> Double -> Pix
lightPix r g b = let { !p = toByte r; !q = toByte g; !s = toByte b } in (p, q, s)

unitImg :: Int -> Int -> (Int -> Int -> Pix) -> Picture   -- 1 × 1 の大きさの絵（中心が原点）。使い回すときは、これを取っておく
unitImg pw ph f = let !p = pixelImage pw ph 1 f in Scale (1 / i2f pw) (-1 / i2f ph) p

placeImg :: Float -> Float -> Float -> Float -> Picture -> Picture
placeImg x y w h = Translate (x + w / 2) (y + h / 2) . Scale w h

-- ---- でこぼこの面と光。面の高さは、向きのちがう波の足し算（はしとはしがつながる）
data Wave4 = Wave4 { wvX, wvY :: !Int, wvPh, wvH :: !Double }   -- 横の回数、たての回数、ずれ、高さ

bumpWaves :: Int -> Int -> Double -> Double -> Double -> [Wave4]
bumpWaves seed n kLo kHi asp = withSeed seed (go n [])
  where
    go k acc
      | k <= (0 :: Int) = pure (reverse acc)
      | otherwise = do
          a <- fmap (2 * pi *) rnd
          q <- rndRange kLo kHi
          ph <- fmap (2 * pi *) rnd
          let kx = jsRound (q * cos a * asp)
              ky = jsRound (q * sin a)
          if kx /= 0 || ky /= 0 then go (k - 1) (Wave4 kx ky ph (1 / hypot (i2d kx / asp) (i2d ky)) : acc) else go k acc

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

unitPos :: Double -> Double -> Double -> Float
unitPos v a b = d2f (clampv ((v - a) / (b - a)) (-0.02) 1.02)

gX, gY :: G -> Double -> Float
gX g v = gx g + unitPos v (gx0 g) (gx1 g) * gw g
gY g v = gy g + gh g - unitPos v (gy0 g) (gy1 g) * gh g

-- カード・題（左上）・横軸の名前（右下）・目もりの数字
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g ttl xl xt yt = Pictures
  [ panelBox (gx g) (gy g) (gw g) (gh g)
  , Pictures [ txtC 14 dimC (gX g v) (gy g + gh g + 19) (tickN v) | v <- xt ]
  , Pictures [ txtR 14 dimC (gx g - 6) (gY g v + 5) (tickN v) | v <- yt ]
  , txt 14 inkC (gx g) (gy g - 10) ttl
  , txtR 14 dimC (gx g + gw g) (gy g + gh g + 38) xl ]

-- 折れ線。gloss の Line は細いので、太さ w のかわりに少しずつずらして重ねる（太い線は、線分ごとの四角）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) | w > 3.2 -> thickPath w pts
              | otherwise -> Pictures [ Translate dx dy (Line pts) | (dx, dy) <- shifts ]
  _ -> Blank
  where shifts | w <= 1.2 = [(0, 0)]
               | w <= 1.7 = [(0, 0), (0.4, 0.6)]
               | w <= 2.2 = [(-0.5, -0.5), (0.5, -0.5), (0.5, 0.5), (-0.5, 0.5)]
               | otherwise = [ (u, v) | u <- [-0.9, 0, 0.9], v <- [-0.9, 0, 0.9] ]

-- 値 (vx, vy) の位置に直径 d の点
dotAt :: G -> Color -> Float -> Double -> Double -> Picture
dotAt g c d vx vy = Color c (circleAt (gX g vx) (gY g vy) d)

-- (横の値, たての値) の列を折れ線に（長いときは間引いて 700 点まで）
drawCurve :: G -> RGB -> Float -> [P2] -> Picture
drawCurve g c sw ps = Color (col c) (polyline sw [ (gX g x, gY g y) | (k, (x, y)) <- zip [0 :: Int ..] ps, k `mod` stride == 0, isFin y ])
  where stride = max 1 (ceilI (i2d (length ps) / 700))

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env ps = Translate (negate (envW env) / 2) (envH env / 2) (Scale 1 (-1) (Pictures (Color (col linenC) (rectTL 0 0 (envW env) (envH env)) : ps)))

-- 押されたキー（文字は小文字にそろえる。スペースは ' '）
data K = KC Char | KU | KD | KL | KR deriving Eq

keyOf :: Event -> Maybe K
keyOf ev = case ev of
  EventKey (Char c) Down _ _ -> Just (KC (if c >= 'A' && c <= 'Z' then toEnum (fromEnum c + 32) else c))
  EventKey (SpecialKey k) Down _ _ -> case k of
    KeySpace -> Just (KC ' ')
    KeyUp -> Just KU
    KeyDown -> Just KD
    KeyLeft -> Just KL
    KeyRight -> Just KR
    _ -> Nothing
  _ -> Nothing

-- 左クリックの位置（p5.js の mouseX, mouseY）
clickOf :: Env -> Event -> Maybe (Float, Float)
clickOf env ev = case ev of
  EventKey (MouseButton LeftButton) Down _ (mx, my) -> Just (mx + envW env / 2, envH env / 2 - my)
  _ -> Nothing

-- 画面の文字は ASCII だけ
asciiText :: String -> String
asciiText = concatMap (\c -> case c of { '∞' -> "inf"; '−' -> "-"; _ -> [c] })

-- 大きさ sz・色 c の文字。(x, y) は文字の下の線の左はし・まん中・右はし
txt, txtC, txtR :: Float -> RGB -> Float -> Float -> String -> Picture
txt sz c x y s = Translate x y (Scale 1 (-1) (label 0 0 sz (col c) (asciiText s)))
txtC sz c x y s = txt sz c (x - textW s sz / 2) y s
txtR sz c x y s = txt sz c (x - textW s sz) y s

textW :: String -> Float -> Float             -- 文字の幅（だいたい）
textW s size = i2f (length (asciiText s)) * size * 0.72

-- 左上の見出しと操作の説明（3 つの空白で区切った項目ごとに折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (Pictures [ txt 20 inkC (32 + d) 40 t | d <- [0, 0.7] ] : [ txt 14 dimC 32 (64 + 20 * i2f i) l | (i, l) <- zip [0 ..] (go "" (items s)) ])
  where
    items q = case q of
      "" -> []
      _ -> let (a, rest) = cut q in a : items rest
    cut q = case q of
      (' ' : ' ' : ' ' : rest) -> ("", dropWhile (== ' ') rest)
      (c : rest) -> let (a, r) = cut rest in (c : a, r)
      [] -> ("", "")
    go cur [] = [ cur | not (null cur) ]
    go cur (it : its)
      | null cur = go it its
      | textW (cur ++ "    " ++ it) 14 <= envW env - 64 = go (cur ++ "    " ++ it) its
      | otherwise = cur : go it its

circleAt :: Float -> Float -> Float -> Picture -- 中心 (x, y)、直径 d の円
circleAt x y d = Translate x y (disc (max 0 d / 2))

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

panelBox :: Float -> Float -> Float -> Float -> Picture -- うすい枠のついたカード
panelBox x y w h = Pictures [Color (col panelC) (rectTL x y w h), Color (col lineC) (frameTL 1 x y w h)]

pill :: Float -> Float -> Float -> Float -> Picture     -- 両はしの丸い棒（左上 x y、幅 w、高さ h）
pill x y w h = Pictures [rectTL (x + h / 2) y (max 0 (w - h)) h, circleAt (x + h / 2) (y + h / 2) h, circleAt (x + max h w - h / 2) (y + h / 2) h]

hbar :: Float -> Float -> Float -> Float -> Double -> RGB -> Picture   -- 横の棒（0〜1）
hbar x y w h f c = Pictures [Color (col lineC) (pill x y w h), Color (col c) (pill x y (max h (w * d2f (clampv f 0 1))) h)]

-- ---- 共通のキーと、音の入り切り
data Com = Com { cAuto, cOn, cUsed :: !Bool }   -- 自動デモ中か、音が入っているか、音を 1 度でも入れたか

com0 :: Com
com0 = Com True False False

manual :: Com -> Com                          -- 何かを動かしたら、自動デモを止める
manual c = c { cAuto = False }

-- A 自動　R はじめから　S 画面を保存（どれかなら Just）
commonKey :: String -> Env -> K -> (w -> Com) -> (Com -> w -> w) -> (w -> w) -> (Env -> w -> Picture) -> w -> Maybe (IO w)
commonKey file env k get put restart drawIt w = case k of
  KC 's' -> Just (saveSvg file env (drawIt env w) >> pure w)
  KC 'a' -> Just (pure (put (get w) { cAuto = not (cAuto (get w)) } w))
  KC 'r' -> Just (pure (let q = restart w in put (get w) { cAuto = True } q))
  _ -> Nothing

autoBadge :: Env -> Com -> Picture
autoBadge env c = txtR 14 (if cAuto c then terraC else dimC) (envW env - 230) (envH env - 14) (if cAuto c then "Auto demo (A: stop)" else "Manual (A: auto demo)")

-- ---- 自己テストの道具
-- 結果を端末に出す（テストモードでは失敗した項目とまとめの 1 行だけ）
printSelfTest :: [(String, Bool)] -> IO ()
printSelfTest rs = do
  hSetEncoding stdout utf8
  quiet <- lookupEnv "ART_TEST"
  forM_ rs $ \(nm, ok) -> when (quiet == Nothing || not ok) (putStrLn ((if ok then "OK    " else "FAIL  ") ++ nm))
  putStrLn (selfTestLine rs)

selfTestLine :: [(String, Bool)] -> String
selfTestLine rs = "Self-test " ++ (if all snd rs then "OK " else "FAIL ") ++ show (length (filter snd rs)) ++ " / " ++ show (length rs)

drawSelfTest :: Env -> [(String, Bool)] -> Picture   -- 右下に小さく
drawSelfTest env rs = txtR 14 (if all snd rs then okC else badC) (envW env - 30) (envH env - 14) (selfTestLine rs)
