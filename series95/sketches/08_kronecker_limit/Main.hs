-- ============================================
-- 08 クロネッカーの極限公式 ─ 格子 Z + Zτ（τ = x + iy、y > 0）の点 mτ + n について、Z(s) = Σ y^s / |mτ + n|^(2s) を考える（(m, n) ≠ (0, 0) の全部の和）。
-- s → 1 で Z(s) = π/(s − 1) + C(τ) + … となり、定数項は C(τ) = 2π·(γ − log 2 − log(√y·|η(τ)|²))。η はデデキントのエータ関数（無限積）、γ はオイラーの定数。
-- ここでは C(τ) を 2 通りに計算する：① テータの反転公式（シリーズ 93 の 06）で和を 2 つに分ける方法　② η の無限積。2 つは 15 桁くらいまで合う。
--   ① C = π·( Σ [ e^(−πQ)/(πQ) + E1(πQ) ] − 1 + log π + γ )、Q = |mτ + n|² / y、E1(u) = ∫_1^∞ e^(−ut)/t dt（指数積分）
-- 【古典】クロネッカーの極限公式。【読み】Eto の解説では、テータの塔の証明で「大きさを最後の定数までぴったり合わせる」ために使われる、と説明されている。
-- 証明の比較は Eto の解説（2026-12-13）による読み方。どちらが優れているかは述べない
-- 計算は Double（倍精度）。τ = x + iy は実部と虚部の 2 つの数で持つ（p5.js 版と同じ式）
-- 画面の文字は英語（gloss の文字は ASCII だけなので）
-- 操作：ドラッグ τ を動かす　← → ↑ ↓ 少しずつ動かす　1 2 3 τ = i、e^(2πi/3)、0.3 + 1.2i　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2, blue, orange)
import Control.Exception (evaluate)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl', sortBy)
import Data.Ord (comparing)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32, Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import Data.Ratio (numerator, denominator, (%))

euler8 :: Double
euler8 = 0.5772156649015329                   -- オイラーの定数 γ

xRange8, yMin8, yMax8 :: Double
xRange8 = 1.6                                 -- ★ τ を動かせる範囲
yMin8 = 0.3
yMax8 = 2.7

data World = World
  { wTau  :: !(Double, Double)
  , wDrag :: !Bool
  , wHeat :: Picture                          -- 上半平面の模様（1 回だけ作る）
  , wTest :: [(String, Bool)] }

world0 :: World
world0 = World (0.3, 1.2) False Blank []

main :: IO ()
main = runSketch (sketch "95-08 Kronecker limit formula" world0)
  { skBack  = col paperc
  , skStart = \_ -> do
      printSelfTest selfTest
      _ <- evaluate (U.sum heatData)
      pure world0 { wTest = selfTest, wHeat = heatPic }
  , skStep  = \_ _ w -> pure w
  , skDraw  = draw
  , skEvent = event }

-- 指数積分 E1(u)（u > 0）。小さい u はべき級数、大きい u は連分数
expInt1 :: Double -> Double
expInt1 u
  | u < 1 = let go !s !t !k = if k >= 40 then s else let t' = t * (negate u / i2d k) in go (s - t' / i2d k) t' (k + 1)
            in go (negate euler8 - log u) 1 (1 :: Int)
  | otherwise =
      let cf !i !b !c !d !h
            | i >= 200 = h
            | otherwise =
                let an = negate (i2d i * i2d i)
                    b' = b + 2
                    d' = 1 / (an * d + b')
                    c' = b' + an / c
                    del = c' * d'
                    h' = h * del
                in if abs (del - 1) < 1e-16 then h' else cf (i + 1) b' c' d' h'
          b0 = u + 1
      in cf (1 :: Int) b0 1e300 (1 / b0) (1 / b0) * exp (negate u)

-- (m, n) ≠ (0, 0) について f(πQ) を足す。πQ > 44 の項は e^(−44) より小さいので省く（p5.js 版と同じ順番で足す）
latticeTerms8 :: Double -> Double -> (Double -> Double) -> Double
latticeTerms8 x y f =
  let r = ceiling (sqrt (14 / y)) + 1 :: Int
      w = sqrt (14 * y) + 1
      terms = [ f u | m <- [-r .. r], let mm = i2d m
                    , n <- [floor (negate mm * x - w) .. ceiling (negate mm * x + w) :: Int]
                    , not (m == 0 && n == 0)
                    , let nn = i2d n
                    , let u = pi * ((mm * x + nn) * (mm * x + nn) + mm * mm * y * y) / y
                    , u <= 60 ]
  in foldl' (+) 0 terms

-- ① 和を分ける方法
kronByTheta :: Double -> Double -> Double
kronByTheta x y = pi * (latticeTerms8 x y (\u -> exp (negate u) / u + expInt1 u) - 1 + log pi + euler8)

-- log|η(τ)|、η = q^(1/24)·Π(1 − q^n)、q = e^(2πiτ)
logAbsEta :: Double -> Double -> Double
logAbsEta x y = go (negate pi * y / 12) (1 :: Int)
  where go !s n | n >= 400 = s
                | otherwise = let r = exp (-2 * pi * i2d n * y)
                              in if r < 1e-18 then s else go (s + 0.5 * log (1 - 2 * r * cos (2 * pi * i2d n * x) + r * r)) (n + 1)

-- ② η の公式
kronByEta :: Double -> Double -> Double
kronByEta x y = 2 * pi * (euler8 - log 2 - 0.5 * log y - 2 * logAbsEta x y)

-- 同じ分け方で Z(2)
zetaAt2ByTheta :: Double -> Double -> Double
zetaAt2ByTheta x y = pi * pi * (latticeTerms8 x y (\u -> exp (negate u) * (1 / u + 1 / (u * u)) + exp (negate u) - u * expInt1 u) + 0.5)

zetaAt2Direct :: Double -> Double -> Int -> Double
zetaAt2Direct x y r = foldl' (+) 0 [ 1 / (q * q) | m <- [-r .. r], n <- [-r .. r], not (m == 0 && n == 0)
                                    , let mm = i2d m, let nn = i2d n, let q = ((mm * x + nn) * (mm * x + nn) + mm * mm * y * y) / y ]

-- 左の箱（上半平面）：(x, y, w, h)
halfBox8 :: Env -> (Float, Float, Float, Float)
halfBox8 env = let w = min (envW env - 470) ((envH env - 190) * 2 * f2 xRange8 / f2 yMax8) in (40, 120, w, w * f2 yMax8 / (2 * f2 xRange8))

toScreen8 :: Env -> Double -> Double -> (Float, Float)
toScreen8 env x y = let (bx, by, bw, bh) = halfBox8 env in (bx + f2 ((x + xRange8) / (2 * xRange8)) * bw, by + bh - f2 (y / yMax8) * bh)

-- 上半平面を C(τ) の値でうすく塗る（η の公式で。1 回だけ作る）。1 画素 = 3 バイト
heatW, heatH :: Int
heatW = 160
heatH = 135

heatData :: U.Vector Word8
heatData = U.concatMap px (U.enumFromN 0 (heatW * heatH))
  where
    px k =
      let i = k `mod` heatW
          j = k `div` heatW
          x = negate xRange8 + (i2d i + 0.5) / i2d heatW * 2 * xRange8
          y = yMax8 * (1 - (i2d j + 0.5) / i2d heatH)
          t0 = if y > 0.04 then let c = kronByEta x y in clampv ((c - 2.4) / 9) 0 1 * 0.5 + 0.35 * (0.5 + 0.5 * cos (c * 5)) else 1
          t = clampv t0 0 1
      in U.fromList [w8 (246 - 60 * t), w8 (244 - 60 * t), w8 (239 - 50 * t)]

heatPic :: Picture
heatPic = imgPic8 heatW heatH (\i j -> let k = 3 * (j * heatW + i) in (heatData U.! k, heatData U.! (k + 1), heatData U.! (k + 2)))

-- 画像を (0, 0) から幅 1・高さ 1 に（描くときに箱の大きさに広げる）
imgPic8 :: Int -> Int -> (Int -> Int -> (Word8, Word8, Word8)) -> Picture
imgPic8 iw ih f = Translate 0.5 0.5 (Scale (1 / i2f iw) (-1 / i2f ih) (pixelImage iw ih 1 f))

draw :: Env -> World -> Picture
draw env w = view env
  ( [ paperBg env
    , hudTitle env "Kronecker's limit formula: lattice-sum constant = log|eta(tau)| formula" "Drag: move tau    arrows: move a little    1 2 3: tau = i, e^(2 pi i/3), 0.3 + 1.2i    S: save (SVG)"
    , tierLine env "[classical] Kronecker's limit formula   [reading] used in the theta-tower proof to \"match the size exactly\" (Eto)"
    , Translate bx by (Scale bw bh (wHeat w))
    , Color (col linec) (frameTL 1 bx by bw bh) ]
  -- 基本領域（|x| ≤ 1/2、|τ| ≥ 1）の境界
  ++ [ Color (col ink) (lineW 1.5 (toScreen8 env (sg * 0.5) (sqrt 3 / 2)) (toScreen8 env (sg * 0.5) yMax8)) | sg <- [-1, 1] ]
  ++ [ Color (col ink) (thickPath 1.5 [ toScreen8 env (cos a) (sin a) | k <- [0 .. 40 :: Int], let a = pi / 3 + (pi / 3) * i2d k / 40 ])
     , Color (col ink) (lineW 1.5 (toScreen8 env (negate xRange8) 0) (toScreen8 env xRange8 0)) ]
  ++ [ let (qx, qy) = toScreen8 env t 0 in noteC (show (round t :: Int)) qx (qy + 18) dimc 14 | t <- [-1, 0, 1] ]
  ++ [ note "Upper half-plane (pattern = level lines of C(tau); unchanged by tau -> tau+1 and tau -> -1/tau)" bx (by - 8) ink 14 ]
  -- τ、τ + 1、−1/τ
  ++ concat [ let (qx, qy) = toScreen8 env mx my in [ Color (col ink) (ringAt qx qy 12 2), note nm (qx + 10) (qy - 8) ink 14 ]
            | (mx, my, nm) <- [(x + 1, y, "tau+1"), (x - 1, y, "tau-1"), (sx, sy, "-1/tau")], abs mx <= xRange8, my <= yMax8 ]
  ++ [ Color (col madder) (circleAt ptx pty 15), note "tau" (ptx + 11) (pty - 9) madder 16 ]
  -- 右：数
  ++ [ panelBox rx ry rw 330
     , note ("tau = " ++ fmtN x 3 ++ " + " ++ fmtN y 3 ++ " i") (rx + 16) (ry + 32) madder 19
     , note "(1) split the sum in two (theta inversion)" (rx + 16) (ry + 66) ink 14
     , note ("C(tau) = " ++ fmtN c1 12) (rx + 16) (ry + 90) ink 18
     , note "(2) 2 pi (gamma - log 2 - log(sqrt(y) |eta(tau)|^2))" (rx + 16) (ry + 124) ink 14
     , note ("C(tau) = " ++ fmtN c2 12) (rx + 16) (ry + 148) ink 18
     , note ("difference = " ++ toExpN 1 (abs (c1 - c2))) (rx + 16) (ry + 178) (if abs (c1 - c2) < 1e-9 then okc else badc) 15
     , note ("C(tau+1) - C(tau) = " ++ toExpN 1 (kronByTheta (x + 1) y - c1)) (rx + 16) (ry + 212) dimc 14
     , note ("C(-1/tau) - C(tau) = " ++ toExpN 1 (kronByTheta sx sy - c1)) (rx + 16) (ry + 236) dimc 14
     , note ("log|eta(tau)| = " ++ fmtN (logAbsEta x y) 6) (rx + 16) (ry + 266) dimc 14
     , paraP "(1) adds lattice points, (2) is an infinite product: two separate computations agree." (rx + 16) (ry + 292) (rw - 32) dimc 14 17
     -- 右下：格子 Z + Zτ
     , panelBox rx ly rw lh ]
  ++ [ Color (col (if m == 0 && n == 0 then madder else ink)) (circleAt px py (if m == 0 && n == 0 then 8 else 5))
     | m <- [-8 .. 8 :: Int], n <- [-10 .. 10 :: Int]
     , let px = cx + f2 (i2d m * x + i2d n) * sc, let py = cy - f2 (i2d m * y) * sc
     , px > rx + 4, px < rx + rw - 4, py > ly + 4, py < ly + lh - 4 ]
  ++ [ Color (col madder) (arrowLine 2 cx cy (cx + f2 x * sc) (cy - f2 y * sc) 8)
     , Color (col ink) (arrowLine 2 cx cy (cx + sc) cy 8)
     , note "Lattice Z + Z tau (black arrow = 1, red arrow = tau)" (rx + 12) (ly + 20) dimc 14
     , drawSelfTest env (wTest w) ] )
  where
    (bx, by, bw, bh) = halfBox8 env
    (x, y) = wTau w
    d = x * x + y * y
    sx = negate x / d
    sy = y / d
    (ptx, pty) = toScreen8 env x y
    rx = bx + bw + 30
    rw = envW env - rx - 30
    ry = 120
    c1 = kronByTheta x y
    c2 = kronByEta x y
    ly = ry + 346
    lh = envH env - ly - 44
    cx = rx + rw / 2
    cy = ly + lh / 2
    sc = min rw lh / 7

setTau8 :: Double -> Double -> World -> World
setTau8 x y w = w { wTau = (clampv x (negate xRange8) xRange8, clampv y yMin8 yMax8) }

mouseToTau8 :: Env -> (Float, Float) -> World -> World
mouseToTau8 env (mx, my) w =
  let (bx, by, bw, bh) = halfBox8 env
  in setTau8 (negate xRange8 + realToFrac ((mx - bx) / bw) * 2 * xRange8) (realToFrac ((by + bh - my) / bh) * yMax8) w

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (MouseButton LeftButton) Down _ pos ->
    let mp = toP5 env pos
        (bx, by, bw, bh) = halfBox8 env
        hit = hitBox mp bx by bw bh
    in pure (if hit then mouseToTau8 env mp w { wDrag = True } else w { wDrag = False })
  EventMotion pos | wDrag w -> pure (mouseToTau8 env (toP5 env pos) w)
  EventKey (MouseButton LeftButton) Up _ _ -> pure w { wDrag = False }
  EventKey (Char '1') Down _ _ -> pure (setTau8 0 1 w)
  EventKey (Char '2') Down _ _ -> pure (setTau8 (-0.5) (sqrt 3 / 2) w)
  EventKey (Char '3') Down _ _ -> pure (setTau8 0.3 1.2 w)
  EventKey (SpecialKey KeyRight) Down _ _ -> pure (setTau8 (fst (wTau w) + 0.02) (snd (wTau w)) w)
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure (setTau8 (fst (wTau w) - 0.02) (snd (wTau w)) w)
  EventKey (SpecialKey KeyUp) Down _ _ -> pure (setTau8 (fst (wTau w)) (snd (wTau w) + 0.02) w)
  EventKey (SpecialKey KeyDown) Down _ _ -> pure (setTau8 (fst (wTau w)) (snd (wTau w) - 0.02) w)
  EventKey (Char c) Down _ _
    | c == 's' || c == 'S' -> saveSvg "kronecker_limit" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. τ を動かして、① と ② の差がいつも 1e-12 くらいより小さいことを確かめよう
-- 2. 1 と 2 を押して、正方格子（τ = i）と六角格子（τ = e^(2πi/3)）の C をくらべよう。どちらが小さい？
-- 3. τ を実軸に近づける（y を小さくする）と C はどうなる？ 格子の絵はどう変わる？
-- 4. 白丸（τ + 1 や −1/τ）は τ と同じ格子を表す。右下の絵で、それを言葉で説明してみよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let pts = [(0, 1), (-0.5, sqrt 3 / 2), (0.3, 1.2)]
      worst = foldl' (\m (x, y) -> max m (abs (kronByTheta x y - kronByEta x y))) 0 pts
      inv = foldl' (\m (x, y) -> let d = x * x + y * y; c = kronByTheta x y in max m (max (abs (kronByTheta (x + 1) y - c)) (abs (kronByTheta (negate x / d) (y / d) - c)))) 0 pts
      h = 1e-6
      dE = (expInt1 (2 - h) - expInt1 (2 + h)) / (2 * h)
      zT = zetaAt2ByTheta 0.3 1.2
      zD = zetaAt2Direct 0.3 1.2 150
      far = withSeed 9508 (foldlR (\m _ -> do { x <- rndRange (negate xRange8) xRange8; y <- rndRange yMin8 yMax8; pure (max m (abs (kronByTheta x y - kronByEta x y))) }) 0 [1 .. 40 :: Int])
  in [ ("τ = i、e^(2πi/3)、0.3 + 1.2i：① 和を分ける方法と ② η の公式が 1e-6 以内で一致（差 " ++ toExpN 1 worst ++ "）", worst < 1e-6)
     , ("① は τ → τ + 1、τ → −1/τ で変わらない（1e-8 以内、ずれ " ++ toExpN 1 inv ++ "）", inv < 1e-8)
     , ("指数積分 E1：E1(1) = 0.2193839343…、E1(0.5) = 0.5597735947…、E1(3) = 0.0130483810…（1e-12）", near (expInt1 1) 0.21938393439552029 1e-12 && near (expInt1 0.5) 0.5597735947761608 1e-12 && near (expInt1 3) 0.013048381094197037 1e-12)
     , ("E1 の傾きは −e^(−u)/u（u = 2 で差分とくらべる）", near dE (exp (-2) / 2) 1e-8 && near (expInt1 0.999999) (expInt1 1.000001) 1e-5)
     , ("同じ分け方で s = 2 の値を計算し、直接の和（|m|, |n| ≤ 150）とくらべる：" ++ fmtN zT 4 ++ " ≈ " ++ fmtN zD 4, abs (zT - zD) < 2e-3 && zD > 1)
     , ("動かせる範囲の中の種つき 40 点でも ① = ②（1e-9 以内、差 " ++ toExpN 1 far ++ "）", far < 1e-9)
     , ("はじめの状態はそのまま（τ = 0.3 + 1.2i）", wTau world0 == (0.3, 1.2)) ]

-- ==================================================
-- ここから下は「読みくらべの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）か、正確な Integer・Rational。描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（二色刷り：あたたかい灰色の紙、黒に近い文字、コバルト = テンソルの証明の側、茜色 = テータの塔の証明の側）
type RGB = (Float, Float, Float)

paperc, ink, cobalt, madder, dimc, panelc, linec, okc, badc :: RGB
paperc = (233, 230, 224)                      -- 背景（紙）
ink = (30, 30, 34)                            -- 文字
cobalt = (0, 71, 171)                         -- テンソルの証明（OpenAI、12 月 11–12 日公開）の色
madder = (176, 40, 52)                        -- テータの塔の証明（Alpöge–Claude、11 月 20 日）の色
dimc = (108, 105, 100)
panelc = (246, 244, 239)
linec = (196, 192, 184)
okc = (36, 118, 80)
badc = (190, 96, 0)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- 0〜255 の小数を画素の 1 バイトに（p5.js の pixels と同じく、丸めてはさむ）
w8 :: Double -> Word8
w8 v = if isNaN v then 0 else fromIntegral (max 0 (min 255 (round v :: Int)))

-- 紙の背景（p5.js 版の paperBg）
paperBg :: Env -> Picture
paperBg env = Color (col paperc) (rectTL 0 0 (envW env) (envH env))

-- 枠だけの長方形（p5.js 版の frameBox）
frameBox :: Float -> Float -> Float -> Float -> Picture
frameBox x y w h = Color (col linec) (frameTL 1 x y w h)

-- clampv(v, a, b)：はさむ（NaN なら a に戻す）
clampv :: Double -> Double -> Double -> Double
clampv v a b = if isNaN v then a else if v < a then a else if v > b then b else v

clampF' :: Float -> Float -> Float -> Float
clampF' v a b = if isNaN v then a else if v < a then a else if v > b then b else v

sumOf :: [Double] -> Double                   -- 左から順に足す（JavaScript の for と同じ順番）
sumOf = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

f2 :: Double -> Float                         -- 描くときの Float（NaN は 0）
f2 v = if isFin v then realToFrac v else 0

i2f :: Int -> Float
i2f = fromIntegral

i2d :: Int -> Double
i2d = fromIntegral

-- JavaScript の Math.round（.5 は大きいほうへ）と Math.floor
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

floorI :: Double -> Int
floorI v = if isNaN v || isInfinite v then 0 else floor (clampv v (-1e15) 1e15)

-- Math.max・Math.min と同じく NaN が混じったら NaN
maxN, minN :: Double -> Double -> Double
maxN a b = if isNaN a || isNaN b then 0 / 0 else max a b
minN a b = if isNaN a || isNaN b then 0 / 0 else min a b

-- Math.max(...a)・Math.min(...a)（NaN が混じれば NaN、空なら −∞・+∞）
maxL, minL :: [Double] -> Double
maxL = foldl' maxN (-1 / 0)
minL = foldl' minN (1 / 0)

-- Math.hypot(a, b, …)（JavaScript エンジンと同じ計算：最大で割ってから足す）
hypotJs :: [Double] -> Double
hypotJs xs
  | any isInfinite xs = 1 / 0
  | any isNaN xs = 0 / 0
  | mx == 0 = 0
  | otherwise = sqrt s * mx
  where
    mx = foldl' (\m v -> let a = abs v in if a > m then a else m) 0 xs
    (s, _) = foldl' (\(sm, c) v -> let n = abs v / mx
                                       su = n * n - c
                                       p = sm + su
                                   in (p, (p - sm) - su)) (0, 0) xs

hypot :: Double -> Double -> Double
hypot a b = hypotJs [a, b]

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

lastOr :: a -> [a] -> a
lastOr d xs = if null xs then d else last xs

-- リストの i 番目を f で変える
modifyAt :: Int -> (a -> a) -> [a] -> [a]
modifyAt i f xs = [if k == i then f x else x | (k, x) <- zip [0 ..] xs]

setAt :: Int -> a -> [a] -> [a]
setAt i v = modifyAt i (const v)

-- 長さ n までに（古いものから捨てる。p5.js 版の push → shift）
pushCap :: Int -> a -> [a] -> [a]
pushCap n v xs = let ys = xs ++ [v] in if length ys > n then drop (length ys - n) ys else ys

-- いちばん小さい値の番号（同点なら小さい番号）
argMin :: [Double] -> Int
argMin xs = fst (foldl' (\(bi, bv) (i, v) -> if v < bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))

-- 1 次元の配列の i 番目（なければ 0）
outAt :: U.Vector Double -> Int -> Double
outAt v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

vec :: [Double] -> U.Vector Double
vec = U.fromList

-- 数を書く（p5.js 版の fmtN：toFixed(d)、"-0.00" は "0.00" に。∞ は画面では inf）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "-" else "") ++ fixedDigits n d
  where n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer

fixedDigits :: Integer -> Int -> String
fixedDigits n d =
  let ds = show n
      padded = replicate (d + 1 - length ds) '0' ++ ds
      (ip, fp) = splitAt (length padded - d) padded
  in if d > 0 then ip ++ "." ++ fp else ip

-- v.toExponential(d)（例 6.7e-9）
toExpN :: Int -> Double -> String
toExpN d v
  | not (isFin v) = jsNum v
  | v == 0 = "0" ++ (if d > 0 then "." ++ replicate d '0' else "") ++ "e+0"
  | otherwise =
      let a = toRational (abs v)
          top = 10 ^ (d + 1) :: Integer
          e0 = floor (logBase 10 (abs v)) :: Int
          pick e = (floor (a / (10 ^^ (e - d)) + 1 / 2) :: Integer, e)
          (n1, e1) = let (n, e) = pick e0 in if n >= top then pick (e0 + 1) else if n < top `div` 10 then pick (e0 - 1) else (n, e)
          (n2, e2) = if n1 >= top then (n1 `div` 10, e1 + 1) else (n1, e1)
          ds = show n2
      in (if v < 0 then "-" else "") ++ take 1 ds ++ (if d > 0 then "." ++ drop 1 ds else "") ++ "e" ++ (if e2 >= 0 then "+" else "-") ++ show (abs e2)

-- JavaScript の数の書き方（String(v)：いちばん短い 10 進数）
jsNum :: Double -> String
jsNum v
  | isNaN v = "NaN"
  | isInfinite v = if v > 0 then "Infinity" else "-Infinity"
  | v == 0 = "0"
  | v < 0 = '-' : jsNum (negate v)
  | otherwise =
      let (ds0, e) = floatToDigits 10 v
          ds = concatMap show ds0
          k = length ds
      in if e >= k && e <= 21 then ds ++ replicate (e - k) '0'
         else if e > 0 && e <= 21 then take e ds ++ "." ++ drop e ds
         else if e > -6 && e <= 0 then "0." ++ replicate (negate e) '0' ++ ds
         else take 1 ds ++ (if k > 1 then "." ++ drop 1 ds else "") ++ "e" ++ (if e - 1 >= 0 then "+" else "-") ++ show (abs (e - 1))

-- +v.toPrecision(k)（有効数字 k 桁に丸めた数）と、その書き方（目盛りの数）
roundPrec :: Int -> Double -> Double
roundPrec k v
  | not (isFin v) || v == 0 = 0
  | otherwise =
      let a = toRational (abs v)
          e0 = floor (logBase 10 (abs v)) :: Int
          top = 10 ^ k :: Integer
          pick e = (floor (a / (10 ^^ (e - k + 1)) + 1 / 2) :: Integer, e)
          (n1, e1) = let (n, e) = pick e0 in if n >= top then pick (e0 + 1) else if n < top `div` 10 then pick (e0 - 1) else (n, e)
          (n2, e2) = if n1 >= top then (n1 `div` 10, e1 + 1) else (n1, e1)
          r = fromRational (fromIntegral n2 * 10 ^^ (e2 - k + 1)) :: Double
      in if v < 0 then negate r else r

precN :: Int -> Double -> String
precN k = jsNum . roundPrec k

type V2 = (Double, Double)                    -- 2 次元の点・ベクトル

-- いちばん大きい値の番号（同点なら小さい番号。p5.js 版の argMax）
argMax :: [Double] -> Int
argMax xs = fst (foldl' (\(bi, bv) (i, v) -> if v > bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))

-- JavaScript の a % b（小数でもちょうど。符号は a と同じ）
jsMod :: Double -> Double -> Double
jsMod a b
  | not (isFin a) || isNaN b || b == 0 = 0 / 0
  | isInfinite b = a
  | abs a < abs b = a
  | otherwise = let ra = toRational a
                    rb = toRational b
                    q = truncate (ra / rb) :: Integer
                in fromRational (ra - rb * fromIntegral q)


-- 文字列を sep でつなぐ（JavaScript の join）
joinWith :: String -> [String] -> String
joinWith sep xs = case xs of
  [] -> ""
  (x : rest) -> x ++ concatMap (sep ++) rest

-- 最後の n 個だけ覚える（新しいものが先頭）。平均は meanOf
pushLast :: Int -> a -> [a] -> [a]
pushLast n v xs = take n (v : xs)

-- リストの要素を全部、今すぐ計算する
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs

-- ---- 種つきの乱数（同じ種なら毎回同じ列 → 実験をくり返せる。p5.js 版の mulberry32 と同じ）
newtype Rng = Rng Word32

rndOut :: Word32 -> Double
rndOut a =
  let t1 = (a `xor` (a `shiftR` 15)) * (a .|. 1)
      t2 = t1 `xor` (t1 + (t1 `xor` (t1 `shiftR` 7)) * (t1 .|. 61))
  in fromIntegral (t2 `xor` (t2 `shiftR` 14)) / 4294967296

-- 乱数を順に引く計算（p5.js 版で rnd() を呼ぶ順をそのまま書ける）。状態 = いまの乱数の列
newtype R a = R { runR :: Rng -> (a, Rng) }

instance Functor R where
  fmap f (R g) = R (\s -> case g s of (a, !s') -> (f a, s'))
instance Applicative R where

  pure a = R (\s -> (a, s))
  R f <*> R g = R (\s -> case f s of (h, !s1) -> case g s1 of (a, !s2) -> (h a, s2))
instance Monad R where
  R g >>= k = R (\s -> case g s of (a, !s1) -> runR (k a) s1)

-- seedRng(s)：列を種 s から始め直す（0 なら 1）
seedRng :: Int -> R ()
seedRng s = R (\_ -> ((), rngOf s))

rngOf :: Int -> Rng
rngOf s = let w = fromIntegral s :: Word32 in Rng (if w == 0 then 1 else w)

-- 種 s から始めて結果だけ
withSeed :: Int -> R a -> a
withSeed s m = fst (runR m (rngOf s))

-- 乱数の列 g で計算して、(結果, 進んだ列)
runWith :: Rng -> R a -> (a, Rng)
runWith g m = runR m g

-- いまの列を覚えておいて、あとで戻す（p5.js 版の keep = rngState … rngState = keep）
keepRng :: R a -> R a
keepRng m = R (\s -> (fst (runR m s), s))

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\(Rng s) -> let a = s + 0x6d2b79f5 in (rndOut a, Rng a))

-- 別の用事で乱数を使うときは、今の位置を預けて、あとで戻す（p5.js 版の rngPush(s) … rngPop()）
withRngPush :: Int -> R a -> R a
withRngPush s m = R (\g -> (fst (runR m (rngOf s)), g))

rndRange :: Double -> Double -> R Double      -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd

rndInt :: Int -> R Int                        -- 0〜n−1 の整数
rndInt n = fmap (\u -> min (n - 1) (floorI (u * i2d n))) rnd

-- 標準正規分布（ボックス-ミュラー、u = 1 − rnd() なので log(0) にならない）
randn :: R Double
randn = do
  u0 <- rnd
  v <- rnd
  let u = 1 - u0
  pure (sqrt (-2 * log u) * cos (2 * pi * v))

-- n 回くり返して結果を順に集める（1 回ずつ状態を進める）
replicateR :: Int -> R a -> R [a]
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

-- 乱数を使う左たたみ込み（JavaScript の for で状態を書きかえていく計算）
foldlR :: (b -> a -> R b) -> b -> [a] -> R b
foldlR f = go
  where go !acc [] = pure acc
        go !acc (x : xs) = f acc x >>= \a -> go a xs


-- a 以上 b 以下の整数（p5.js 版の rndIntIn）
rndIntIn :: Int -> Int -> R Int
rndIntIn a b = fmap (a +) (rndInt (b - a + 1))

-- ---- グラフの道具：G { 左上 x y, 幅 w, 高さ h, x の範囲 x0〜x1, y の範囲 y0〜y1 }
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }
gX :: G -> Double -> Float
gX g v = gx g + f2 (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g
gY :: G -> Double -> Float
gY g v = gy g + gh g - f2 (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g
-- 枠と目盛り（目盛りの数は有効数字 4 桁）、x 軸と y 軸の名前
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures
  [ Color (col panelc) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Color (col linec) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , Pictures [ sayT (precN 4 v) (gX g v) (gy g + gh g + 4) 14 (col dimc) True | v <- xt ]
  , Pictures [ sayRM (precN 4 v) (gx g - 5) (gY g v) 14 (col dimc) | v <- yt ]
  , sayR xl (gx g + gw g) (gy g + gh g + 34) 14 (col ink)
  , say yl (gx g) (gy g - 8) 14 (col ink) ]
-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w。1 以下は細い線）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> if w <= 1 then Line pts else thickPath w pts
  _ -> Blank
-- arr の i 番目を x = xOf i に。長いときは間引いて 800 点まで
drawCurveX :: G -> [Double] -> Color -> Float -> (Int -> Double) -> Picture
drawCurveX g arr c sw xOf =
  let n = length arr
      stride = max 1 ((n + 799) `div` 800)
      pts = [ (gX g (xOf i), gY g v) | (i, v) <- zip [0 ..] arr, i `mod` stride == 0, isFin v ]
  in Color c (polyline sw pts)
drawCurve :: G -> [Double] -> RGB -> Float -> Picture
drawCurve g arr c sw = drawCurveX g arr (col c) sw i2d
drawCurveXs :: G -> [Double] -> [Double] -> RGB -> Float -> Picture
drawCurveXs g arr xs c sw = let xv = U.fromList xs in drawCurveX g arr (col c) sw (\i -> outAt xv i)
-- 凡例：items = [(色, 名前, 点線か)]
legend :: Float -> Float -> [(RGB, String, Bool)] -> Picture
legend x y items = Pictures
  [ Pictures [ Color (col c) (if dsh then dashLine 3 x yy (x + 18) yy 4 3 else lineW 3 (x, yy) (x + 18, yy)), sayLM s (x + 26) yy 14 (col ink) ]
  | (k, (c, s, dsh)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- 矢印（太さ wt、先の大きさ hs。長さ 0.5 以下なら描かない）
arrowLine :: Float -> Float -> Float -> Float -> Float -> Float -> Picture
arrowLine wt x1 y1 x2 y2 hs =
  let l = hyp (x2 - x1) (y2 - y1)
      ux = (x2 - x1) / l
      uy = (y2 - y1) / l
  in if not (l > 0.5) then Blank else
       Pictures [ lineW wt (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
                , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ]

-- 点線（太さ wt、線 on、すき間 off ピクセル）
dashLine :: Float -> Float -> Float -> Float -> Float -> Float -> Float -> Picture
dashLine wt x1 y1 x2 y2 on off =
  let l = hyp (x2 - x1) (y2 - y1)
      per = on + off
      p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)
  in if not (l > 0) || not (per > 0) then Blank else
       Pictures [ lineW wt (p s) (p (min l (s + on))) | s <- takeWhile (< l) (iterate (+ per) 0) ]

-- 点線の折れ線
dashPath :: Float -> Float -> Float -> [(Float, Float)] -> Picture
dashPath wt on off pts = Pictures [ dashLine wt x1 y1 x2 y2 on off | ((x1, y1), (x2, y2)) <- zip pts (drop 1 pts) ]

-- 画面の文字は ASCII だけ（∞ や − などは近い ASCII に直す）
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '∞' -> "inf"; '−' -> "-"; '×' -> "x"; '≈' -> "~"; '≤' -> "<="; '≥' -> ">="; '→' -> "->"; '←' -> "<-"
          '·' -> "."; '…' -> "..."; '✓' -> "OK"; '✗' -> "x"; 'π' -> "pi"; 'α' -> "alpha"; 'β' -> "beta"; 'θ' -> "theta"
          'ω' -> "omega"; 'τ' -> "tau"; 'Δ' -> "d"; '°' -> " deg"; '²' -> "^2"; '³' -> "^3"; 'μ' -> "mu"; '±' -> "+-"
          'σ' -> "s"; 'φ' -> "phi"; 'ψ' -> "psi"; 'ε' -> "eps"; 'γ' -> "gamma"; 'λ' -> "lambda"; 'η' -> "eta"
          'Σ' -> "sum "; '√' -> "sqrt"; '≠' -> "!="; '↑' -> "^"; '↓' -> "v"; '≪' -> "<<"; '⇔' -> "<->"
          'κ' -> "kappa"; 'ϱ' -> "rho"; 'ρ' -> "rho"; 'ℓ' -> "l"; 'Π' -> "prod "; '∏' -> "prod "; '【' -> "["; '】' -> "]"
          'ö' -> "o"; 'é' -> "e"; '⌊' -> "floor("; '⌋' -> ")"; '⁴' -> "^4"; '₂' -> "2"; '“' -> "\""; '”' -> "\""; '’' -> "'"; '–' -> "-"; '—' -> "-"; '　' -> "  "
          _ -> [c]

-- 左下が (x, y) の文字（y は文字の下の線 = BASELINE）
say :: String -> Float -> Float -> Float -> Color -> Picture
say s x y size c = Translate x y (Scale 1 (-1) (label 0 0 size c (asciiText s)))

-- 中央揃え・右揃えの文字（y は文字の下の線）
sayC, sayR :: String -> Float -> Float -> Float -> Color -> Picture
sayC s x y size c = say s (x - textW s size / 2) y size c
sayR s x y size c = say s (x - textW s size) y size c

-- 上下も中央に（textAlign(CENTER, CENTER)）
sayM :: String -> Float -> Float -> Float -> Color -> Picture
sayM s x y size c = sayC s x (y + size * 0.4) size c

-- 左揃え・右揃えで上下は中央（textAlign(LEFT, CENTER)、(RIGHT, CENTER)）
sayLM, sayRM :: String -> Float -> Float -> Float -> Color -> Picture
sayLM s x y size c = say s x (y + size * 0.4) size c
sayRM s x y size c = sayR s x (y + size * 0.4) size c

-- 上が y の文字（textAlign(…, TOP)）。center = True なら中央揃え
sayT :: String -> Float -> Float -> Float -> Color -> Bool -> Picture
sayT s x y size c center = (if center then sayC else say) s x (y + size * 0.85) size c

-- p5.js 版の note(s, x, y, 色, 大きさ)：左揃え・BASELINE（大きさは 14 より小さくしない）
note :: String -> Float -> Float -> RGB -> Float -> Picture
note s x y c sz = say s x y (max 14 sz) (col c)

textW :: String -> Float -> Float             -- 文字の幅（だいたい）
textW s size = fromIntegral (length (asciiText s)) * size * 0.72

-- 幅 w に収まるように単語の切れ目で折り返す
wrapText :: Float -> Float -> String -> [String]
wrapText w size s = concatMap wrapLine (lines s)
  where
    wrapLine ln = go "" (toks (dropWhile (== ' ') ln))
    toks str = case break (== ' ') str of
      ("", _) -> []
      (wd, rest) -> let (sp, rest') = span (== ' ') rest in (wd, sp) : toks rest'
    go cur [] = [cur | not (null cur)]
    go cur ((wd, sp) : ts) =
      let cand = cur ++ wd
      in if null cur || textW cand size <= w then go' cand sp ts else trimR cur : go' wd sp ts
    go' cur sp ts = if null ts then [cur] else go (cur ++ sp) ts
    trimR = reverse . dropWhile (== ' ') . reverse

-- 中心 (x, y)、直径 d の円（p5.js の circle）
circleAt :: Float -> Float -> Float -> Picture
circleAt x y d = Translate x y (disc (max 0 d / 2))

-- 直径 d、太さ wt の輪
ringAt :: Float -> Float -> Float -> Float -> Picture
ringAt x y d wt = Translate x y (ring (max 0 d / 2) wt)

-- 左上が (x, y) の塗りつぶした長方形
rectTL :: Float -> Float -> Float -> Float -> Picture
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

-- 左上が (x, y) の長方形の枠（太さ wt）
frameTL :: Float -> Float -> Float -> Float -> Float -> Picture
frameTL wt x y w h = if wt <= 1 then Line [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]
                     else thickPath wt [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y - wt / 2)]

hyp :: Float -> Float -> Float
hyp a b = sqrt (a * a + b * b)

-- 太さ wt の線分（1 以下は細い線）
lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

-- パネル（p5.js 版の枠つきの長方形）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Pictures [Color (col panelc) (rectTL x y w h), Color (col linec) (frameTL 1 x y w h)]

-- 確かさの段のラベル（[classical] [claimed] [reading]）を 1 行で
tierLine :: Env -> String -> Picture
tierLine env s = tierLineAt env s 30 84

tierLineAt :: Env -> String -> Float -> Float -> Picture
tierLineAt env s x y = Pictures [ say ln x (y + 18 * i2f i) 14 (col ink) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - x - 30) 14 s) ]

-- 枠つきのパネル（色を渡すと太い色の枠）
panelBoxC :: Float -> Float -> Float -> Float -> Maybe RGB -> Picture
panelBoxC x y w h mc = case mc of
  Nothing -> panelBox x y w h
  Just c -> Pictures [Color (col panelc) (rectTL x y w h), Color (col c) (frameTL 2 x y w h)]

-- 折り返した段落を描く（左揃え・BASELINE、行の間隔 lead）。次の行の y も返す
para :: String -> Float -> Float -> Float -> RGB -> Float -> Float -> (Picture, Float)
para s x y w c sz lead =
  let ls = wrapText w (max 14 sz) s
  in (Pictures [ say ln x (y + i2f i * lead) (max 14 sz) (col c) | (i, ln) <- zip [0 :: Int ..] ls ], y + i2f (length ls) * lead)

paraP :: String -> Float -> Float -> Float -> RGB -> Float -> Float -> Picture
paraP s x y w c sz lead = fst (para s x y w c sz lead)

-- 中央揃えの note
noteC :: String -> Float -> Float -> RGB -> Float -> Picture
noteC s x y c sz = sayC s x y (max 14 sz) (col c)

-- 点 (mx, my) が長方形の中か
hitBox :: (Float, Float) -> Float -> Float -> Float -> Float -> Bool
hitBox (mx, my) x y w h = mx >= x && mx <= x + w && my >= y && my <= y + h

-- 左上の見出しと操作の説明（説明は幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (say t 30 38 22 (col ink) : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])

-- ---- 自己テストの道具
near :: Double -> Double -> Double -> Bool
near a b tol = isFin a && abs (a - b) <= tol

-- 結果を端末に出す（テスト中は失敗した項目とまとめの 1 行だけ）
printSelfTest :: [(String, Bool)] -> IO ()
printSelfTest rs = do
  hSetEncoding stdout utf8
  quiet <- lookupEnv "ART_TEST"
  let shown = if quiet == Nothing then rs else filter (not . snd) rs
  mapM_ (\(nm, ok) -> putStrLn ((if ok then "OK    " else "FAIL  ") ++ nm)) shown
  putStrLn (selfTestLine rs)

selfTestLine :: [(String, Bool)] -> String
selfTestLine rs = "Self-test " ++ (if all snd rs then "OK " else "FAIL ") ++ show (length (filter snd rs)) ++ " / " ++ show (length rs)

-- 右下に小さく（p5.js 版の drawSelfTest）
drawSelfTest :: Env -> [(String, Bool)] -> Picture
drawSelfTest env rs = drawSelfTestAt (envW env - 200) (envH env - 14) rs

drawSelfTestAt :: Float -> Float -> [(String, Bool)] -> Picture
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col okc else col badc)

-- 相対誤差 |a − b| / (|a| + |b|)（差分で勾配を確かめるとき）
relErr :: Double -> Double -> Double
relErr a b = abs (a - b) / max 1e-8 (abs a + abs b)
