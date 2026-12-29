-- ============================================
-- 15 質感スタジオ ─ つや・粗さ・硬さ・冷たさの 4 つのつまみ。見た目・振動・へこみ・触れた温度・オノマトペが、いっしょに変わる。
-- 00〜10 の計算を 1 つにつないだもの。つまみ → 物理の数の対応と、ことばの点数は、この教材で決めた模型。
--   粗さ → 溝の間隔と深さ → 振動の周波数 f = v ÷ λ　　硬さ → E* → へこみ（ヘルツの式）　　冷たさ → 熱浸透率 → 境目の温度
-- 画面は手ざわりを出せない。だから、ここにあるのは「手ざわりの設計図」。
-- 1〜6 見本　↑↓ つまみをえらぶ　← → 動かす　マウス：面をなでる　A 自動　R はじめから　Q 音　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Art.Runtime (isTestMode)
import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (SomeException, try)
import Control.Monad (forM_, unless, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (foldl', intercalate)
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word32, Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

type Knobs = [Double]                         -- [つや, 粗さ, 硬さ, 冷たさ]（どれも 0〜1）

knobN :: [String]
knobN = ["gloss", "rough", "hard", "cold"]

presets :: [(String, Knobs)]                  -- ★ 名前と [つや, 粗さ, 硬さ, 冷たさ]
presets = [("river stone", [0.75, 0.12, 0.85, 0.62]), ("blanket", [0.05, 0.42, 0.08, 0.12]), ("sandpaper", [0.1, 1, 0.8, 0.55]), ("spoon", [1, 0.02, 1, 1]), ("jelly", [0.9, 0.08, 0.02, 0.6]), ("tree bark", [0.08, 0.85, 0.6, 0.3])]

presetOf :: Int -> Knobs
presetOf i = maybe [0, 0, 0, 0] snd (V.fromList presets V.!? i)

data Phys = Phys { pLam, pDeep, pSharp, pE, pEff, pDent, pTemp :: !Double }   -- 間隔 [mm]、深さ、角ばり、E* [Pa]、熱浸透率、へこみ [mm]、温度 [℃]

physOf :: Knobs -> Phys                       -- つまみ → 物理の数
physOf ks = Phys (mixv 0.4 4 (k 1)) (k 1 ** 1.5) (mixv 0.1 0.7 (k 2)) e eff ((3 * 0.5 / (4 * e * sqrt 0.012)) ** (2 / 3) * 1000) (contactT (effus skinM) 33 eff 23)
  where { k i = at' ks i 0; e = 10 ** (4.6 + 1.7 * k 2); eff = 10 ** (1.6 + 2.75 * k 3) }

goalOf :: Knobs -> S5                         -- ★ つまみ → 5 つの印象の点数
goalOf ks = [-0.95 + 2.2 * k 1, -0.5 + 0.5 * k 2 + 0.6 * k 1, -0.75 + 1.3 * k 0 - 0.3 * k 1, -1 + 1.9 * k 2, -0.5 + 1.1 * k 3]
  where k i = at' ks i 0

data Cand = Cand { cA, cB :: !Int, cD :: !Double }   -- ことばの候補：1 文字目、2 文字目、差の 2 乗の合計

wordsFor :: Knobs -> Int -> [Cand]            -- 印象の点数にいちばん近い、2 文字のくり返し（全部しらべる）
wordsFor ks n = foldl' put [] [ (a, b) | a <- [0 .. nMora - 1], b <- [0 .. nMora - 1], a /= b, not (Set.member (a * nMora + b) noUse) ]
  where
    t = U.fromList (goalOf ks)
    f0 = U.fromList (formS 0)
    put l (a, b)
      | length l < n || d < cD (lastOr (Cand 0 0 0) l) = let (p, q) = span (\c -> not (cD c > d)) l in forceList (take n (p ++ Cand a b d : q))
      | otherwise = l
      where !d = gap a b
    gap a b = go 0 0
      where go !k !s | k > (4 :: Int) = s
                     | otherwise = go (k + 1) (s + sq (ix scoresT (a * 5 + k) + second * ix scoresT (b * 5 + k) + ix f0 k - ix t k))

scoresT :: Vec                                -- 1 文字ごとの 5 つの点数を 1 列に
scoresT = U.fromList (concatMap moraScore [0 .. nMora - 1])

vibOf :: Phys -> Double -> Double -> Int -> Vec
vibOf p v fs n = U.map (* pDeep p) (grooveVib (pLam p) v (pSharp p) fs n)

data World = World
  { wCom :: !Com, wKn, wTo :: Knobs, wSel, wPre :: !Int, wClock, wAz :: !Double, wWords :: [String]
  , wRub :: !P2, wV, wPh, wNext :: !Double, wTrail :: [P2], wNorm :: !Norms, wNk :: !(Int, Int) }   -- なでる場所・速さ、振動の位相、軌跡、面の法線（と、そのときの粗さ・硬さ）

tileW, tileH :: Int
tileW = 240
tileH = 160

start15 :: World
start15 = rename (renorm (World com0 k k 0 0 0 (-2.2) [] (0.5, 0.5) 60 0 0 [] U.empty (-1, -1)))
  where k = presetOf 0

rename :: World -> World                      -- 目標のつまみが変わったら、ことばをさがし直す
rename w = w { wWords = forceList [ wordText (cA c) (cB c) 0 | c <- wordsFor (wTo w) 3 ] }

lookW :: World -> Look
lookW w = Look (k 1) (k 0) (k 2) (k 3) where k i = at' (wKn w) i 0

renorm :: World -> World                      -- 粗さか硬さが動いたときだけ、でこぼこを計算し直す
renorm w = if key == wNk w then w else w { wNk = key, wNorm = swatchNorms (lookW w) 12 tileW tileH }
  where { r v = jsRound (v * 1000); key = (r (at' (wKn w) 1 0), r (at' (wKn w) 2 0)) }

main :: IO ()
main = runSketch (sketch "108-15 Material studio" start15)
  { skBack  = col linenC
  , skStart = \_ -> printSelfTest selfTest >> pure start15
  , skStep  = \env dt w -> runW wCom w (step env (f2d (envTime env)) (secs dt) w)
  , skDraw  = draw
  , skEvent = event }

type Box = (Float, Float, Float, Float)       -- 左上 x y、幅、高さ

tileBox :: Env -> Box                         -- 質感の見本の場所
tileBox env = let w = envW env * 0.5 in (30, 98, w, min (w / 1.5) (envH env * 0.5))

step :: Env -> Double -> Double -> World -> (World, [Snd])
step env now dt w0 = (w4, [ Bank [ (max 20 (f * i2d k), pSharp p ^ (k - 1)) | k <- [1 .. 5 :: Int] ] now 0.3 (0.5 * pDeep p * clampv (v / 40) 0 1) | ring ])
  where
    c = wClock w0 + dt
    k0 = floorI (c / 5) `mod` length presets
    auto = cAuto (wCom w0)
    w1 | auto && (k0 /= wPre w0 || wTo w0 /= presetOf k0) = rename w0 { wPre = k0, wTo = presetOf k0 }
       | otherwise = w0
    w2 = renorm w1 { wClock = c, wAz = wAz w1 + dt * 0.3, wKn = forceList (zipWith (\a b -> mixv a b (follow 4 dt)) (wKn w1) (wTo w1)) }
    (bx, by, bw, bh) = tileBox env
    (mx, my) = mousePos env
    inside = not auto && inBox (d2f mx, d2f my) (tileBox env)
    nx = if inside then (mx - f2d bx) / f2d bw else 0.5 + 0.34 * sin (c * 1.3)
    ny = if inside then (my - f2d by) / f2d bh else 0.55 + 0.2 * sin (c * 0.83)
    (ox, oy) = wRub w2
    sp = if dt > 0 then hypot ((nx - ox) * f2d bw) ((ny - oy) * f2d bh) / dt * (60 / f2d bw) * (if inside then 1 else 2.4) else 0
    v = clampv (mixv (wV w2) sp 0.12) 0 220
    p = physOf (wKn w2)
    f = v / pLam p
    ring = cOn (wCom w2) && now >= wNext w2   -- 音のかけら（0.3 秒）を順に足して、鳴りつづける音にする
    w3 = w2 { wRub = (nx, ny), wV = v, wPh = let q = wPh w2 + dt * f / 10 in q - 1000 * i2d (floorI (q / 1000)), wTrail = forceList (take 26 ((nx, ny) : wTrail w2)) }
    w4 = w3 { wNext = if ring then now + 0.3 else if cOn (wCom w3) then wNext w3 else 0 }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Material studio: draw a plan for a feel with 4 knobs"
      ("1-6: sample (" ++ maybe "your own" fst (if wPre w >= 0 then V.fromList presets V.!? wPre w else Nothing) ++ ")   up/down: knob   left/right: move it   mouse: stroke the surface   A: auto   R: restart   Q: sound   S: save")
    -- 左上：面と、なでる指
  , placeImg x0 y0 wd h (shadeSwatch (lookW w) (wNorm w) (wAz w) tileW tileH)
  , Pictures [ Color (colA (3.2 * i) cream) (circleAt (x0 + d2f a * wd) (y0 + d2f b * h) (14 + i * 0.7)) | (i, (a, b)) <- zip [0 ..] (reverse (wTrail w)) ]
  , Color (col cream) (let (a, b) = wRub w in ringAt (x0 + d2f a * wd) (y0 + d2f b * h) 40 3)
    -- 右上：オノマトペと、つまみ
  , bigWord False fs inkC (rx + rw / 2) (y0 + 78) word
  , txtC 14 dimC (rx + rw / 2) (y0 + 114) ("or: " ++ intercalate ", " (drop 1 (wWords w)))
  , Pictures [ knobRow rx (y0 + 172 + i2f i * 38) rw n (at' kn i 0) (fmtN (at' kn i 0) 2) (i == wSel w) | (i, n) <- zip [0 ..] knobN ]
  , para rx (y0 + 172 + 4 * 38 + 4) rw dimC ("scores: " ++ unwords [ n ++ " " ++ fmtN v 1 | (n, v) <- zip axN (goalOf kn) ])
    -- 下：3 つの物理
  , plotAxes g ("fingertip (stroking " ++ fmtN (wV w) 0 ++ " mm/s)") "time [s]" [0, 0.05, 0.1] []
  , drawCurve g terraC 2.5 [ (t, pDeep p * grooveH (wPh w + f * t) (pSharp p)) | i <- [0 .. 500 :: Int], let t = i2d i / 5000 ]
  , txtR 14 terraC (gx g + gw g - 10) (gy g + gh g - 10) ("spacing " ++ fmtN (pLam p) 1 ++ " mm, " ++ fmtN f 0 ++ " Hz")
  , txt 14 inkC x2 (y1 - 10) "dent when pushed with 0.5 N", panelBox x2 y1 cw ghh
  , Color (col skinC) (Polygon (clipHalf (\(_, y) -> y - y1) (ellPts (x2 + cw / 2) (top + d2f (dep - 12) * mm) (12 * mm) (12 * mm))))
  , Color (col body) (rectTL x2 (min (y1 + ghh) (top + d2f dep * mm)) cw (max 0 (y1 + ghh - top - d2f dep * mm)))
  , fillArea (col body) [ (x2 + u, min (y1 + ghh) (top + d2f (sinkAt 12 dep (f2d (abs (u - cw / 2) / mm))) * mm), y1 + ghh) | u <- takeWhile (< cw) [0, 3 ..] ++ [cw] ]
  , txtR 14 whiteC (x2 + cw - 10) (y1 + ghh - 10) ("dent " ++ fmtN dep 2 ++ " mm")
  , txt 14 inkC x3 (y1 - 10) "contact temp. (room 23, skin 33 C)"
  , Pictures [ Color (col (mixCol (46, 104, 140) (190, 66, 34) (i2d i / 69))) (rectTL (x3 + 12 + (cw - 24) * i2f i / 70) (ty - 8) ((cw - 24) / 70 + 1) 16) | i <- [0 .. 69 :: Int] ]
  , Pictures [ txtC 14 dimC (tx v) (ty + 30) (fmtN v 0 ++ " C") | v <- [23, 28, 33] ]
  , Pictures [ Pictures [Color (col dimC) (lineW 1.5 (q, ty - 14) (q, ty - 8)), if i == 4 then Blank else (if i == 5 then txtR else txtC) 14 dimC (if i == 5 then q + 30 else q) (ty - 18 - (if odd i && i < 5 then 18 else 0)) (mName m)] | (i, m) <- zip [0 :: Int ..] mats, let q = tx (contactT (effus skinM) 33 (effus m) 23) ]
  , Color (col inkC) (circleAt (tx (pTemp p)) ty 22)
  , (if pTemp p < 24.5 then txt else if pTemp p > 31.5 then txtR else txtC) 20 inkC (tx (pTemp p)) (ty + 58) (fmtN (pTemp p) 1 ++ " C")
  , txt 14 dimC x0 (envH env - 40) "Make a set that does not fit together (glossy but rough). What does it look like? Is there a real one?"
  , soundBadge env (wCom w), autoBadge env (wCom w), drawSelfTest env selfTest ]
  where
    kn = wKn w
    p = physOf kn
    f = wV w / pLam p
    cream = (255, 252, 244)
    (x0, y0, wd, h) = tileBox env
    rx = x0 + wd + 44
    rw = envW env - rx - 36
    word = headOr "" (wWords w)
    fs = min 84 (rw * 0.94 / (0.72 * i2f (max 1 (length word))))
    y1 = y0 + h + 48
    ghh = envH env - y1 - 108
    cw = (envW env - 60 - 2 * 44) / 3
    g = G x0 y1 cw ghh 0 0.1 (-1.2) 1.2
    x2 = x0 + cw + 44
    top = y1 + ghh * 0.52
    mm = min (cw / 34) (ghh / 14)
    dep = pDent p
    body = mixCol glazeC slateC (at' kn 2 0)
    x3 = x2 + cw + 44
    ty = y1 + ghh * 0.42
    tx v = x3 + 12 + d2f ((v - 21) / 14) * (cw - 24)

event :: Env -> Event -> World -> IO World
event env ev w = case (clickOf env ev, keyOf ev) of
  (Just _, _) -> done w { wCom = let c = firstClick (wCom w) in if cOn (wCom w) then manual c else c }
  (_, Just (KC 'q')) -> done w { wCom = toggleSound (wCom w) }
  (_, Just k) -> fromMaybe (pure (key k)) (commonKey "material_studio" env k wCom (\c q -> q { wCom = c }) (const start15) draw w)
  _ -> pure w
  where
    done q = runW wCom w (q, [])
    hand q = q { wCom = manual (wCom q) }
    move d = hand (rename w { wPre = -1, wTo = forceList [ if i == wSel w then clampv (v + d) 0 1 else v | (i, v) <- zip [0 ..] (wTo w) ] })
    key k = case k of
      KC c | c >= '1' && c <= '6' -> let i = fromEnum c - fromEnum '1' in hand (rename w { wPre = i, wTo = presetOf i })
      KU -> hand w { wSel = (wSel w + 3) `mod` 4 }
      KD -> hand w { wSel = (wSel w + 1) `mod` 4 }
      KL -> move (-0.05)
      KR -> move 0.05
      _ -> w

-- ---------- やってみよう ----------
-- 1. 何も言わずに質感を 1 つ作り、となりの人に「何の材料？」と聞いてみよう
-- 2. 出てきたオノマトペは、あなたの感じ方と合う？　合わないとき、直すのはつまみ？　点数の表？
-- 3. 「つやつやで、やわらかくて、冷たい」「粗くて、あたたかい」など、ことばから逆に作ってみよう
-- 4. ★ presets に自分の材料を足そう。★ goalOf の係数を、自分の感じ方に書きかえよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("粗さを上げると、溝の間隔が広がり、同じ速さでの周波数が下がり、ゆれは大きくなる", up (sw 1 pLam) && dn (sw 1 (\p -> 80 / pLam p)) && up (sw 1 pDeep))
  , ("硬さを上げると、へこみが浅くなる", dn (sw 2 pDent) && pDent (physOf [0, 0, 0, 0]) < 6)
  , ("冷たさを上げると、触れた温度が下がる（23 ℃ と 33 ℃ の間）", dn (sw 3 pTemp) && all (\t -> t > 23 && t < 33) (sw 3 pTemp))
  , ("つやを上げると、ハイライトのまん中が明るくなる", let hv = halfVec (lightAt (-2.2) 0.85) in up [ 0.95 * g * g * specPart hv hv (mixv 6 90 g) | g <- five ])
  , ("作った振動のいちばん強い周波数 = 速さ ÷ 間隔（±1 Hz）", let { p = physOf [0.2, 0.6, 0.7, 0.5]; s = powerSpec (vibOf p 90 4096 4096) 4096 } in near (ix (spHz s) (U.maxIndex (spP s))) (90 / pLam p) 1)
  , ("ことばの差は 09 の点数表と合い、候補は近い順", length ws == 6 && and [ case r of { [a, b, c] -> near (sum' (zipWith (\v t -> sq (v - t)) (wordScore (cA a) (cB a) 0) (goalOf k))) (cD a) 1e-9 && cD a <= cD b && cD b <= cD c; _ -> False } | (k, r) <- ws ])
  , ("粗さを上げると、出てくることばの粗さの点数も上がる", up [ headOr 0 (wordScore (cA r) (cB r) 0) | v <- [0.05, 0.5, 1], r <- wordsFor [0.3, v, 0.5, 0.5] 1 ]) ]
  where
    five = [0, 0.25, 0.5, 0.75, 1]
    sw :: Int -> (Phys -> Double) -> [Double]
    sw i f = [ f (physOf [ if j == i then v else 0.5 | j <- [0 .. 3] ]) | v <- five ]
    up a = length a > 1 && and (zipWith (<) a (drop 1 a))
    dn a = length a > 1 && and (zipWith (>) a (drop 1 a))
    ws = [ (k, wordsFor k 3) | (_, k) <- presets ]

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

f2d :: Float -> Double
f2d = realToFrac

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

lastOr :: a -> [a] -> a
lastOr d xs = if null xs then d else last xs

-- リストの要素を全部、今すぐ計算する
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs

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

-- 目標へ近づく割合（1 秒あたり k の速さ。フレームの長さによらない）
follow :: Double -> Double -> Double
follow k dt = 1 - exp (negate dt * k)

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

data Spec = Spec { spHz, spP :: !Vec }        -- 周波数とパワー

powerSpec :: Vec -> Double -> Spec            -- ハン窓をかけたパワースペクトル（fs = 1 秒あたりの点の数）
powerSpec x fs = Spec (U.generate h (\i -> i2d i * fs / i2d n)) (U.generate h (\i -> if i == 0 then 0 else sq (ix re i) + sq (ix im i)))
  where
    len = U.length x
    n = headOr 1 (dropWhile (< len) (iterate (* 2) 1))
    h = n `div` 2
    (re, im) = runST $ do
      r <- U.thaw (U.generate n (\i -> if i < len then ix x i * (0.5 - 0.5 * cos (2 * pi * i2d i / i2d len)) else 0))
      m <- M.replicate n 0
      fftM (twiddle n) r m
      (,) <$> U.unsafeFreeze r <*> U.unsafeFreeze m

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

type Norms = U.Vector L3                      -- 画素ごとの法線（面に垂直な、長さ 1 の向き）

-- 面の傾き → 上向きの法線。amp = 傾きの大きさ
bumpNormals :: [Wave4] -> Int -> Int -> Double -> Double -> Norms
bumpNormals ws w h amp asp = U.generate (w * h) one
  where
    n = length ws
    sc = amp * sqrt 2 / sqrt (i2d n)
    xs = U.concat [ U.generate w (\i -> cos (2 * pi * i2d (wvX q) * i2d i / i2d w)) | q <- ws ]
    ys = U.concat [ U.generate w (\i -> sin (2 * pi * i2d (wvX q) * i2d i / i2d w)) | q <- ws ]
    ph q j = 2 * pi * i2d (wvY q) * i2d j / i2d h + wvPh q
    cs = U.concat [ U.generate h (cos . ph q) | q <- ws ]
    ss = U.concat [ U.generate h (sin . ph q) | q <- ws ]
    ax = U.fromList [ wvH q * i2d (wvX q) / asp | q <- ws ]
    ay = U.fromList [ wvH q * i2d (wvY q) | q <- ws ]
    one o = go 0 0 0
      where
        (j, i) = o `quotRem` w
        go !k !gx' !gy'
          | k >= n = let { a = negate gx' * sc; b = negate gy' * sc; q = 1 / sqrt (a * a + b * b + 1) } in (a * q, b * q, q)
          | otherwise =
              let v = U.unsafeIndex xs (k * w + i) * U.unsafeIndex cs (k * h + j) - U.unsafeIndex ys (k * w + i) * U.unsafeIndex ss (k * h + j)
              in go (k + 1) (gx' + U.unsafeIndex ax k * v) (gy' + U.unsafeIndex ay k * v)

unitV :: L3 -> L3
unitV (a, b, c) = let { r = sqrt (a * a + b * b + c * c); n = if r > 0 then r else 1 } in (a / n, b / n, c / n)

halfVec :: L3 -> L3                           -- 光の向き L と目の向き (0, 0, 1) のまん中
halfVec (a, b, c) = unitV (a, b, c + 1)

lightAt :: Double -> Double -> L3             -- 方位 az、高さ el [ラジアン]
lightAt az el = (cos el * cos az, cos el * sin az, sin el)

specPart :: L3 -> L3 -> Double -> Double      -- 鏡面：鏡の向きの近くだけ光る（p が大きいほど鋭い）
specPart (a, b, c) (x, y, z) p = let v = a * x + b * y + c * z in if v > 0 then exp (p * log v) else 0

-- 絵をかくときの鏡面。10^-6 より暗い所は 0 とみなして、計算を飛ばす（cut = specCut p）
specFast :: Double -> L3 -> L3 -> Double -> Double
specFast cut (a, b, c) (x, y, z) p = let v = a * x + b * y + c * z in if v > cut then exp (p * log v) else 0

specCut :: Double -> Double
specCut p = 1e-6 ** (1 / p)

-- ---- 印象の数 → 質感の見本（この教材で決めた模型）。粗さ・つや・硬さ・冷たさは、どれも 0〜1
data Look = Look { lkRough, lkGloss, lkHard, lkCold :: !Double }

swatchNorms :: Look -> Int -> Int -> Int -> Norms       -- 粗さと硬さ → 面のでこぼこ
swatchNorms f seed w h = bumpNormals (bumpWaves seed 16 (k * 0.6) (k * 1.2) asp) w h (mixv 0.16 0.85 (lkRough f) * mixv 0.75 1.1 (lkHard f)) asp
  where { asp = i2d w / i2d h; k = mixv 2.5 13 (lkRough f) }

shadeSwatch :: Look -> Norms -> Double -> Int -> Int -> Picture   -- でこぼこに、色・つや・やわらかい影をつける
shadeSwatch f ns az w h = unitImg w h (\i j -> px (U.unsafeIndex ns (j * w + i)))
  where
    l@(lx, ly, lz) = lightAt az 0.85
    hv = halfVec l
    (r0, g0, b0) = if lkCold f < 0.5 then mixL (0.68, 0.3, 0.15) (0.66, 0.57, 0.42) (lkCold f * 2) else mixL (0.66, 0.57, 0.42) (0.2, 0.46, 0.56) (lkCold f * 2 - 1)
    wrap = mixv 0.45 0.02 (lkHard f)
    ks = 0.95 * lkGloss f * lkGloss f
    p = mixv 6 90 (lkGloss f)
    cut = specCut p
    px n@(a, b, c) = let { d = max 0 ((a * lx + b * ly + c * lz + wrap) / (1 + wrap)); s = ks * specFast cut n hv p; e = 0.07 + 0.85 * d } in lightPix (r0 * e + s) (g0 * e + s) (b0 * e + s)

-- ---- 触れたときの温度。材料 = 名前、熱伝導率 k、密度 ρ、比熱 c、色（室温あたりの、おおよその値）
data Mater = Mater { mName :: String, mK, mRho, mC :: !Double, mCol :: !RGB }

skinM :: Mater
skinM = Mater "skin" 0.37 1100 3400 (214, 150, 122)

mats :: [Mater]
mats = [ Mater "aluminium" 237 2700 900 (176, 186, 194), Mater "steel" 16 7900 500 (140, 150, 160), Mater "ceramic" 1.5 2300 800 (132, 176, 190)
       , Mater "wood" 0.15 600 1700 (186, 138, 86), Mater "felt" 0.05 200 1400 (178, 98, 72), Mater "styrofoam" 0.035 30 1300 (236, 234, 228) ]

effus, diffus :: Mater -> Double
effus m = sqrt (mK m * mRho m * mC m)         -- 熱浸透率 e = √(kρc)
diffus m = mK m / (mRho m * mC m)             -- 温度伝導率 α = k/(ρc) [m²/s]

contactT :: Double -> Double -> Double -> Double -> Double   -- 触れた瞬間の境目の温度（どちらも厚いとき）
contactT ea ta eb tb = (ea * ta + eb * tb) / (ea + eb)

-- ---- 溝の並んだ面を指でなでたときの振動。間隔 lam [mm]、速さ v [mm/s] → 周波数 v/lam [Hz]
grooveH :: Double -> Double -> Double         -- 溝の形（1 周期 = 1、山が 1）
grooveH u sharp = go 1 1 0 0
  where go !k !a !s !n | k > (5 :: Int) = s / n
                       | otherwise = go (k + 1) (a * sharp) (s + a * cos (2 * pi * i2d k * u)) (n + a)

grooveVib :: Double -> Double -> Double -> Double -> Int -> Vec
grooveVib lam v sharp fs n = U.generate n (\i -> grooveH (i2d i / fs * v / lam) sharp)

-- ---- オノマトペの点数表（この教材で決めた模型）。5 つの印象：粗さ・重さ・しめり・かたさ・つめたさ
axN, axLo, axHi :: [String]
axN = ["roughness", "weight", "wetness", "hardness", "coldness"]
axLo = ["smooth", "light", "dry", "soft", "warm"]
axHi = ["rough", "heavy", "wet", "hard", "cold"]

type S5 = [Double]                            -- 5 つの点数

consS :: Char -> S5                           -- ★ 子音の点数
consS c = case c of
  'k' -> [0.2, -0.1, -0.5, 0.6, 0.1]
  's' -> [-0.2, -0.5, -0.5, -0.1, 0.2]
  't' -> [-0.4, 0.1, 0.1, 0.2, 0.2]
  'n' -> [-0.3, 0.2, 0.7, -0.4, 0]
  'h' -> [-0.1, -0.5, -0.2, -0.6, -0.2]
  'm' -> [-0.2, 0.1, 0.3, -0.5, -0.3]
  'y' -> [-0.3, -0.2, 0.1, -0.5, -0.1]
  'r' -> [-0.4, -0.2, 0.1, -0.1, 0.1]
  'w' -> [-0.1, 0, 0, -0.4, -0.3]
  _ -> [-0.2, -0.1, 0, -0.2, 0]               -- 子音なし

voicedS, halfVS :: S5                         -- ★ 濁音「゛」と半濁音「゜」で足す点数
voicedS = [0.9, 0.6, 0.1, 0.1, -0.1]
halfVS = [-0.1, 0.1, 0.4, 0.3, 0.2]

vowS :: Char -> S5                            -- ★ 母音の点数
vowS v = case v of
  'i' -> [-0.1, -0.3, 0, 0.3, 0.3]
  'u' -> [-0.2, 0, 0.2, -0.1, 0.1]
  'e' -> [0.1, 0.1, 0.3, 0, 0]
  'o' -> [0.1, 0.4, 0, 0, -0.2]
  _ -> [0.1, 0, -0.2, 0, -0.1]

formS :: Int -> S5                            -- ★ 形の点数：くり返し、っ…り、ん…り
formS f = case f of
  1 -> [0, 0.1, 0.1, 0.2, 0]
  2 -> [-0.1, 0.3, 0.2, -0.2, -0.2]
  _ -> [0.1, 0, 0, 0, 0]

second :: Double                              -- ★ 2 文字目の重み
second = 0.6

data Mora = Mora { moKana, moC, moV :: !Char } deriving Eq   -- かな、子音（なければ ' '）、母音

moras :: V.Vector Mora                        -- 67 文字
moras = V.fromList [ Mora k c v | (c, s) <- rows, (k, v) <- zip s "aiueo", k /= '・' ]
  where rows = [ (' ', "あいうえお"), ('k', "かきくけこ"), ('s', "さしすせそ"), ('t', "たちつてと"), ('n', "なにぬねの"), ('h', "はひふへほ"), ('m', "まみむめも"), ('y', "や・ゆ・よ")
               , ('r', "らりるれろ"), ('w', "わ・・・・"), ('g', "がぎぐげご"), ('z', "ざじずぜぞ"), ('d', "だ・・でど"), ('b', "ばびぶべぼ"), ('p', "ぱぴぷぺぽ") ]

nMora :: Int
nMora = V.length moras

moraAt :: Int -> Mora
moraAt i = fromMaybe (Mora 'あ' ' ' 'a') (moras V.!? i)

baseOf :: Char -> (Char, S5)                  -- 濁音・半濁音 → もとの子音と、足す点数
baseOf c = case c of
  'g' -> ('k', voicedS)
  'z' -> ('s', voicedS)
  'd' -> ('t', voicedS)
  'b' -> ('h', voicedS)
  'p' -> ('h', halfVS)
  _ -> (c, [])

data PartK = PCons | PVoice | PVow | PForm deriving Eq

moraParts :: Int -> [(PartK, S5)]             -- 1 文字 → [(部品の種類, 点数), …]
moraParts i = (PCons, consS b) : [ (PVoice, x) | not (null x) ] ++ [(PVow, vowS v)]
  where { Mora _ c v = moraAt i; (b, x) = baseOf c }

add5 :: Double -> S5 -> S5 -> S5              -- a + w × b
add5 w = zipWith (\p q -> p + q * w)

moraScore :: Int -> S5
moraScore i = foldl' (\s (_, p) -> add5 1 s p) [0, 0, 0, 0, 0] (moraParts i)

wordScore :: Int -> Int -> Int -> S5          -- 全部の部品の足し算
wordScore a b f = add5 1 (add5 second (moraScore a) (moraScore b)) (formS f)

roma :: Int -> String                         -- 1 文字のローマ字
roma i = case moKana (moraAt i) of
  'し' -> "shi"
  'ち' -> "chi"
  'つ' -> "tsu"
  'ふ' -> "fu"
  'じ' -> "ji"
  _ -> filter (/= ' ') [c, v]
  where Mora _ c v = moraAt i

wordBits :: Int -> Int -> Int -> [String]     -- ことばのローマ字を [1 文字目, 間, 2 文字目, 残り] に分けて
wordBits a b f = case f of
  1 -> [roma a, dbl (roma b), roma b, "ri"]
  2 -> [roma a, if take 1 (roma b) `elem` ["a", "i", "u", "e", "o", "y"] then "n'" else "n", roma b, "ri"]
  _ -> [roma a, "", roma b, roma a ++ roma b]
  where dbl s = case s of
          ('c' : _) -> "t"
          (c : _) | c `elem` "aiueo" -> "'"
                  | otherwise -> [c]
          _ -> ""

wordText :: Int -> Int -> Int -> String
wordText a b f = concat (wordBits a b f)

-- 太く見える大きな文字（まん中が x）。sh なら、うしろに暗い影
bigWord :: Bool -> Float -> RGB -> Float -> Float -> String -> Picture
bigWord sh sz c x y s = Pictures ([ txtCA 60 sz (20, 24, 30) (x + u) (y + v) s | sh, (u, v) <- [(3, 4), (-3, 3), (4, -2), (0, 6), (-4, -1), (6, 5)] ] ++ [ txtC sz c (x + u) (y + v) s | u <- [-1.5, 0, 1.5], v <- [-1.5, 0, 1.5] ])
  where txtCA a z k px py t = Translate (px - textW t z / 2) py (Scale 1 (-1) (label 0 0 z (colA a k) (asciiText t)))

-- ---- 使わない組の番号（1 文字目の番号 × 67 + 2 文字目の番号）
noUse :: Set.Set Int                          -- 授業で使いにくい組は番号で外す（この教材で決めた）
noUse = Set.fromList
  [ 29, 129, 183, 243, 347, 392, 424, 436, 479, 483, 520, 548, 553, 597, 614, 619, 633, 652, 665, 677, 729, 746, 758, 759, 760, 776, 809, 812, 826, 837,
  863, 945, 1064, 1081, 1089, 1130, 1138, 1147, 1155, 1418, 1472, 1480, 1485, 1486, 1552, 1650, 1708, 1722, 1932, 1943, 1977, 2019, 2048, 2111, 2125,
  2223, 2236, 2265, 2284, 2307, 2309, 2384, 2576, 2624, 2648, 2655, 2660, 2817, 2838, 2853, 3174, 3188, 3247, 3285, 3292, 3424, 3651, 3744, 3780, 3824,
  3902, 3963, 3965, 3968, 4008, 4095, 4155, 4163, 4376, 4438 ]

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

-- (横の値, たての値) の列を折れ線に（長いときは間引いて 700 点まで）
drawCurve :: G -> RGB -> Float -> [P2] -> Picture
drawCurve g c sw ps = Color (col c) (polyline sw [ (gX g x, gY g y) | (k, (x, y)) <- zip [0 :: Int ..] ps, k `mod` stride == 0, isFin y ])
  where stride = max 1 (ceilI (i2d (length ps) / 700))

-- (x, 上の y, 下の y) の列の間をぬる（へこんだ形でも正しく出るように、たての帯に分ける）
fillArea :: Color -> [(Float, Float, Float)] -> Picture
fillArea c ps = Color c (Pictures [ Polygon [(x0, a0), (x1, a1), (x1, b1), (x0, b0)] | ((x0, a0, b0), (x1, a1, b1)) <- zip ps (drop 1 ps) ])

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

inBox :: (Float, Float) -> Box -> Bool
inBox (px, py) (x, y, w, h) = px >= x && px < x + w && py >= y && py < y + h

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

para :: Float -> Float -> Float -> RGB -> String -> Picture    -- 幅 w で折り返す文（大きさ 14）
para x y w c s = Pictures [ txt 14 c x (y + 20 * i2f i) l | (i, l) <- zip [0 ..] (wrapWords w (words s)) ]

wrapWords :: Float -> [String] -> [String]
wrapWords w = go ""
  where
    go cur [] = [ cur | not (null cur) ]
    go cur (t : ts)
      | null cur = go t ts
      | textW (cur ++ " " ++ t) 14 <= w = go (cur ++ " " ++ t) ts
      | otherwise = cur : go t ts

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

ringAt :: Float -> Float -> Float -> Float -> Picture   -- 直径 d、太さ wt の輪
ringAt x y d wt = Translate x y (ring (max 0 d / 2) wt)

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

mousePos :: Env -> (Double, Double)           -- p5.js の mouseX, mouseY
mousePos env = let (mx, my) = envMouse env in (f2d (mx + envW env / 2), f2d (envH env / 2 - my))

panelBox :: Float -> Float -> Float -> Float -> Picture -- うすい枠のついたカード
panelBox x y w h = Pictures [Color (col panelC) (rectTL x y w h), Color (col lineC) (frameTL 1 x y w h)]

pill :: Float -> Float -> Float -> Float -> Picture     -- 両はしの丸い棒（左上 x y、幅 w、高さ h）
pill x y w h = Pictures [rectTL (x + h / 2) y (max 0 (w - h)) h, circleAt (x + h / 2) (y + h / 2) h, circleAt (x + max h w - h / 2) (y + h / 2) h]

-- つまみ 1 本：名前、棒、値（on = えらんでいるつまみ）
knobRow :: Float -> Float -> Float -> String -> Double -> String -> Bool -> Picture
knobRow x y w name f val on = Pictures
  [ if on then Color (col inkC) (Polygon [(x, y - 11), (x, y + 1), (x + 9, y - 5)]) else Blank
  , txt 14 c1 (x + 15) y name, Color (col lineC) (pill bx (y - 8) bw 6), Color (col c) (pill bx (y - 8) (max 6 q) 6), Color (col c) (circleAt (bx + q) (y - 5) (if on then 18 else 12)), txtR 14 c1 (x + w) y val ]
  where
    c1 = if on then inkC else dimC
    c = if on then terraC else slateC
    bx = x + 112
    bw = w - 180
    q = bw * d2f (clampv f 0 1)

-- 触れる物の面のへこみ（ヘルツの式）：深さ d、丸みの半径 rr のとき、まん中から r の所
sinkAt :: Double -> Double -> Double -> Double
sinkAt rr d r
  | d <= 0 = 0
  | r <= a = d - r * r / (2 * rr)
  | otherwise = let q = r / a in a * a / (pi * rr) * ((2 - q * q) * asin (1 / q) + sqrt (q * q - 1))
  where a = sqrt (rr * d)

-- へこみのない多角形を、f >= 0 の側だけに切る
clipHalf :: (Point -> Float) -> [Point] -> [Point]
clipHalf f ps = concat (zipWith edge ps (drop 1 ps ++ take 1 ps))
  where
    edge p@(x0, y0) q@(x1, y1)
      | a >= 0 && b >= 0 = [p]
      | a >= 0 = [p, cut]
      | b >= 0 = [cut]
      | otherwise = []
      where { a = f p; b = f q; t = a / (a - b); cut = (x0 + (x1 - x0) * t, y0 + (y1 - y0) * t) }

ellPts :: Float -> Float -> Float -> Float -> [Point]   -- だ円の輪郭
ellPts cx cy rx ry = [ (cx + rx * cos t, cy + ry * sin t) | k <- [0 .. 47 :: Int], let t = 2 * pi * i2f k / 48 ]

-- ---- 音の道具：波を計算して、一時フォルダーの WAV に書いてから鳴らす（Art.Sound の再生コマンドを使う）。全体の音量は小さめ
-- Buf 波・標本化周波数・音量・何秒後か　　Tone 成分・何秒後か・長さ・立ち上がり・音量
-- Bank 成分・いまの時刻・長さ・音量：鳴りつづける音の 1 かけら（かけらを順に鳴らす）
data Snd = Buf Vec Double Double Double | Tone [P2] Double Double Double Double | Bank [P2] Double Double Double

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
    in wavOf (U.generate n (\i -> sum' [ vol * get l x st (i - d) | (l, x, st, vol, d) <- ones ])) fs

render :: Snd -> (Vec, Double, Double, Double)   -- (波, 標本化周波数, 音量, 何秒後か)
render s = case s of
  Buf x fs vol late -> (x, fs, min 0.8 vol, late)
  Tone ps late dur atk vol ->                 -- atk 秒で立ち上がり、ゆっくり半分へ、最後は 0 へ
    let n = floorI (22050 * (dur * 1.4 + 0.1))
        tot = sum' (map snd ps)
        t1 = max atk (dur * 0.8)
        body t = if t < atk then t / atk else 0.5 + 0.5 * exp ((atk - t) / (dur * 0.3))
        env t = if t < t1 then body t else body t1 * exp ((t1 - t) / (dur * 0.06 + 0.01))
        qs = U.fromList [ (2 * pi * f / 22050, a / tot) | (f, a) <- ps, f <= 9000 ]
    in (U.generate n (\i -> env (i2d i / 22050) * mixAt qs (i2d i)), 22050, if tot > 0 then min 0.6 vol else 0, late)
  Bank ps now len vol ->
    let n = floorI (22050 * (len + fadeC))
        tot = sum' (map snd ps)
        qs = U.fromList [ (2 * pi * f / 22050, a / tot) | (f, a) <- ps, f <= 9000 ]
        i0 = i2d (floorI (now * 22050))       -- 時刻にそろえた位相なので、うなりの続きが次のかけらにつながる
    in (U.generate n (\i -> seam n 22050 i * mixAt qs (i0 + i2d i)), 22050, if tot > 0 then min 0.6 vol else 0, 0)
  where
    mixAt qs i = U.foldl' (\q (w, a) -> q + a * sin (w * i)) 0 qs
    seam n fs i = clampv (min (i2d i) (i2d (n - 1 - i)) / (fadeC * fs)) 0 1

wavOf :: Vec -> Double -> BB.Builder          -- 16 ビット・モノラルの WAV
wavOf x fs = mconcat
  [ BB.string7 "RIFF", w32 (36 + bytes), BB.string7 "WAVEfmt ", w32 16, BB.word16LE 1, BB.word16LE 1, w32 rate, w32 (rate * 2), BB.word16LE 2, BB.word16LE 16
  , BB.string7 "data", w32 bytes, U.foldr (\v r -> BB.int16LE (fromIntegral (jsRound (32000 * soft (v * master)))) <> r) mempty x ]
  where
    rate = floorI fs
    bytes = 2 * U.length x
    w32 = BB.word32LE . fromIntegral
    soft v = clampv v (-0.1) 0.1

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

firstClick :: Com -> Com                      -- 最初のクリックで音が入る
firstClick c = if cUsed c then c else c { cOn = True, cUsed = True }

toggleSound :: Com -> Com
toggleSound c = c { cOn = not (cOn c), cUsed = True }

soundBadge :: Env -> Com -> Picture
soundBadge env c = txt 14 (if cOn c then deepC else dimC) 30 (envH env - 14) (if cOn c then "Sound: on (Q: off)" else "Sound: off (click or Q: on; start with a low volume)")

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
