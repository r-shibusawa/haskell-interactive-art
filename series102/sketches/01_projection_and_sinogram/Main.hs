-- ============================================
-- 01 投影とサイノグラム ─ 断面を、いろいろな角度から透かして測る。1 つの角度で測った「影の横の並び」が投影。
-- 投影を 角度（たて）× 検出器の位置（横）に並べた図をサイノグラムという。
-- 1 つの点 (x, y) は、角度 θ のとき s = x·cos θ + y·sin θ に写る → サイノグラムでは 1 本のサイン曲線になる。
-- だ円の投影は閉じた式で書ける（長さ × μ）。検出器には幅があるので、その幅の平均を使う
-- ドラッグ 部品を動かす　← → 角度　スペース 回す／止める　↑↓ 部品を選ぶ　P 点だけ　R 最初から　S 保存
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Fixed (mod')
import Data.List (foldl', sort)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

nA, nS :: Int                                 -- ★ 角度の数（0〜180° を等分）と、検出器の数
nA = 180
nS = 128

data World = World
  { wList :: [Ell], wSel :: !Int, wTh :: !Double, wRun, wDots, wHeld :: !Bool
  , wFilled :: !Int                           -- 測り終わった角度の数
  , wRows :: !(V.Vector Vec), wTop :: !Double -- 投影と、その最大
  , wBody, wSino :: !Picture }

firstPart :: World -> Int                     -- 動かせる最初の部品（頭の輪は動かさない）
firstPart w = if wDots w then 0 else 2

restart :: World -> World
restart w = redo w { wList = if wDots w then [roundEll 0.5 0.2 0.05 0.5] else headModel, wSel = firstPart w, wFilled = 0 }

redo :: World -> World                        -- 断面が変わったので、投影と絵を作り直す
redo w = showSino w { wRows = V.fromList rows, wTop = if top > 0 then top else 1, wBody = grayPic 128 128 0 0.5 (rasterEll (wList w) 128 2) }
  where
    rows = sinoAll (wList w) nA nS
    top = foldl' topV 0 rows

showSino :: World -> World                    -- 測り終わった角度だけ見せる
showSino w = w { wSino = grayPic nS nA 0 (wTop w) (U.concat [ if k <= wFilled w then r else U.replicate nS 0 | (k, r) <- zip [0 ..] (V.toList (wRows w)) ]) }

sPos :: Double -> Double -> Double -> Double  -- 点 (x, y) が写る検出器の位置
sPos x y th = x * cos th + y * sin th

start01 :: World
start01 = restart (World [] 2 0 True False False 0 V.empty 1 Blank Blank)

main :: IO ()
main = runSketch (sketch "102-01 Projection and sinogram" start01)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure start01
  , skStep  = \_ dt w -> pure (advance (secs dt) w)
  , skDraw  = draw
  , skEvent = event }

angleNo :: World -> Int                       -- 今の角度の番号
angleNo w = max 0 (min (nA - 1) (floorI (wTh w / pi * i2d nA)))

advance :: Double -> World -> World
advance dt w0
  | filled == wFilled w = w
  | otherwise = showSino w { wFilled = filled }
  where
    w = if wRun w0 then w0 { wTh = let t = wTh w0 + 0.55 * dt in if t >= pi then t - pi else t } else w0
    k = angleNo w
    filled = if k >= nA - 2 then nA else max (wFilled w) k

geo01 :: Env -> (Float, Float, Float)         -- 断面の中心と半径
geo01 env = let r = min 200 (min ((envW env - 200) / 5.2) ((envH env - 330) / 2.2)) in (60 + r * 1.35, 120 + r * 1.35, r)

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Projection and sinogram: look through the slice from every angle"
      "drag: move a part   left/right: angle   space: turn / stop   up/down: choose a part   P: one point / head model   R: restart   S: save"
  , putPic (wBody w) 128 128 (cx - r) (cy - r) (2 * r) (2 * r)
  , Color (col dimC) (ellipseAt 1 cx cy r r 0)
  , Color (col mintC) (ellipseAt 2 (cx + f (eX e)) (cy - f (eY e)) (f (eA e) + 3) (f (eB e) + 3) (d2f (ePhi e)))
  -- X 線の向き (−sin, cos) の線と、検出器の並び（s の向き = (cos, sin)）
  , Color (colA 90 ambC) (Pictures [ lineW 1 (p u (-1.12)) (p u 1.1) | q <- [-7 .. 7 :: Int], let u = i2d q / 7.5 ])
  , Color (col inkC) (lineW 3 (p (-1) 1.12) (p 1 1.12))
  , Color (col iceC) (polyline 2 [ p (cellX nS j) (1.12 + 0.24 * v / wTop w) | (j, v) <- zip [0 ..] (U.toList row) ])
  , Color (col mintC) (lineW 2 (p se (eY e * c - eX e * s)) (p se 1.12))
  , noteS 16 ("theta = " ++ fmtN (th * 180 / pi) 0 ++ " deg") 40 (envH env - 66) ambC
  , note ("green part: x = " ++ fmtN (eX e * cmPer) 1 ++ ", y = " ++ fmtN (eY e * cmPer) 1 ++ " cm, extra mu " ++ fmtN (eMu e) 2 ++ "/cm") 40 (envH env - 42) mintC
  , note "green curve: its centre, s = x cos(theta) + y sin(theta)" 40 (envH env - 18) dimC
  -- 右上：サイノグラム
  , putPic (wSino w) nS nA sx sy sw sh
  , note "sinogram (down: angle in deg, across: detector)" sx (sy - 10) inkC
  , Pictures [ sayR (show q) (sx - 6) (sy + i2f q / 180 * sh + 5) 14 (col dimC) | q <- [0, 45, 90, 135, 180 :: Int] ]
  , Color (colA 200 mintC) (polyline 1.5 [ (sx + d2f ((sPos (eX e) (eY e) (i2d q * pi / 90) + 1) / 2) * sw, sy + i2f q / 90 * sh) | q <- [0 .. 90 :: Int] ])
  , Color (col ambC) (lineW 1.5 (sx, sy + d2f (th / pi) * sh) (sx + sw, sy + d2f (th / pi) * sh))
  -- 右下：今の角度の投影
  , plotAxes g "detector position s (cm)" "projection at this angle (sum of mu x length)" [-10, -5, 0, 5, 10] [0, gy1 g / 2, gy1 g]
  , drawCurve g iceC 2 [ cellX nS j * cmPer | j <- [0 .. nS - 1] ] (U.map (* cmPer) row)
  , note ("area " ++ fmtN (U.sum row * 2 * cmPer * cmPer / i2d nS) 2 ++ ": the same at every angle") sx (envH env - 18) iceC
  , drawSelfTest env selfTest ]
  where
    (cx, cy, r) = geo01 env
    f v = d2f v * r
    th = wTh w
    c = cos th
    s = sin th
    e = ellAt (wList w) (wSel w)
    row = maybe (U.replicate nS 0) id (wRows w V.!? angleNo w)
    p a b = (cx + f (a * c - b * s), cy - f (a * s + b * c))   -- a = s の向き、b = 線の向き
    se = sPos (eX e) (eY e) th
    sx = cx + r * 1.35 + 90
    sw = max 260 (envW env - sx - 40)
    sh = max 200 ((envH env - 200) * 0.56)
    sy = 124
    g = G sx (sy + sh + 50) sw (max 90 (envH env - sy - sh - 140)) (-cmPer) cmPer 0 (max 1 (i2d (ceilI (wTop w * cmPer))))

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventMotion _ | wHeld w ->
    let e = ellAt (wList w) (wSel w)
        q = hypot x y
        lim = 0.93 - max (eA e) (eB e)
        k = if q > lim then lim / q else 1
    in pure (redo w { wList = [ if i == wSel w then a { eX = x * k, eY = y * k } else a | (i, a) <- zip [0 ..] (wList w) ] })
  EventKey (MouseButton LeftButton) Down _ _ | x * x + y * y <= 1 -> pure (pick w)
  EventKey (MouseButton LeftButton) Up _ _ -> pure w { wHeld = False }
  _ -> case keyOf ev of
    Just (KC ' ') -> pure w { wRun = not (wRun w) }
    Just KR -> pure w { wRun = False, wTh = (wTh w + pi / 36) `mod'` pi }
    Just KL -> pure w { wRun = False, wTh = (wTh w + pi - pi / 36) `mod'` pi }
    Just KU -> pure w { wSel = if wSel w + 1 >= n then lo else wSel w + 1 }
    Just KD -> pure w { wSel = if wSel w - 1 < lo then n - 1 else wSel w - 1 }
    Just (KC 'p') -> pure (restart w { wDots = not (wDots w) })
    Just (KC 'r') -> pure start01
    Just (KC 's') -> saveSvg "sinogram" env (draw env w) >> pure w
    _ -> pure w
  where
    (mx, my) = mousePos env
    (cx, cy, r) = geo01 env
    x = realToFrac ((mx - cx) / r) :: Double
    y = realToFrac (negate (my - cy) / r) :: Double
    n = length (wList w)
    lo = firstPart w
    -- 中にある部品（なければ 0.12 より近い部品）をつかむ
    pick q = case sort [ (d, i) | (i, e) <- zip [0 ..] (wList q), i >= lo, let d = if insideEll e x y then 0 else hypot (x - eX e) (y - eY e), d < 0.12 ] of
      ((_, i) : _) -> q { wSel = i, wHeld = True }
      [] -> q

-- ---------- やってみよう ----------
-- 1. P で「点だけ」にして、点を真ん中へ動かそう。サイン曲線はどうなる？ 中心から遠いほど振れ幅は？
-- 2. 部品を上下に動かすのと左右に動かすのとで、サイン曲線はどうちがう？
-- 3. どの角度でも「投影の面積」が変わらないのはなぜ？
-- 4. ★ nA（角度の数）を 20 にすると、サイノグラムはどう見える？ 断面を復元するには何が足りなくなる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("だ円の投影の式 = 線との交点を 2 次方程式で解いた長さ × μ（5 つの角度、" ++ show hit ++ " 本、誤差 < 1e-9）", worst < 1e-9 && hit > 300)
  , ("投影の面積は、どの角度でも断面の合計 Σ π·a·b·μ と同じ（24 の角度、誤差 < 1e-9）", total > 0.1 && and [ abs (U.sum (sinoRow hd (i2d k * pi / 24) nS) * 2 / i2d nS - total) < 1e-9 | k <- [0 .. 23 :: Int] ])
  , ("小さな点の投影は s = x·cos θ + y·sin θ に写る（20 の角度、検出器の幅の半分以内）", and [ dotOk (i2d k * pi / 20) | k <- [0 .. 19 :: Int] ])
  , ("反対側から透かすと左右が逆の同じ投影：p(θ + 180°, s) = p(θ, −s)（だから 180° ぶんで足りる）", and [ abs (projAt hd (0.7 + pi) s - projAt hd 0.7 (negate s)) < 1e-12 | s <- upTo (-0.9) 0.07 0.9 ])
  , ("幅のある検出器の平均（閉じた式）= 4000 点の数値の平均（誤差 < 1e-6）", near bin num 1e-6 && abs bin > 1e-3)
  , ("重ねた部品の投影は、部品ごとの投影の足し算（線形）", U.length r3 == 32 && U.and (U.zipWith (\a b -> near a b 1e-12) r3 (U.zipWith (+) r1 r2))) ]
  where
    hd = headModel
    upTo a d b = takeWhile (< b) (iterate (+ d) a)
    pairs = [ (chord e th s, projEll e th s) | th <- [0, 0.4, 1.1, 2, 2.9], e <- hd, s <- upTo (-0.95) 0.031 1 ]
    hit = length (filter ((/= 0) . fst) pairs)
    worst = foldl' max 0 [ abs (a - b) | (a, b) <- pairs ]
    -- べつの方法：線とだ円の交点を 2 次方程式で解く
    chord e th s =
      let c = cos (ePhi e); q = sin (ePhi e)
          px = s * cos th - eX e; py = s * sin th - eY e
          dx = negate (sin th); dy = cos th
          u = (px * c + py * q) / eA e; v = (negate px * q + py * c) / eB e
          du = (dx * c + dy * q) / eA e; dv = (negate dx * q + dy * c) / eB e
          a = du * du + dv * dv; b = u * du + v * dv; d = b * b - a * (u * u + v * v - 1)
      in if d > 0 then 2 * sqrt d / a * eMu e else 0
    total = sum' [ pi * eA e * eB e * eMu e | e <- hd ]
    dotOk th = let row = sinoRow [roundEll 0.5 (-0.3) 0.004 1] th nS
                   weight = U.sum row
               in weight > 0 && abs (U.sum (U.imap (\j v -> v * cellX nS j) row) / weight - (0.5 * cos th - 0.3 * sin th)) <= 1 / i2d nS
    part = ellAt hd 3
    bin = binEll part 0.9 0 0.05
    num = sum' [ projEll part 0.9 ((i2d i + 0.5) / 4000 * 0.05) / 4000 | i <- [0 .. 3999 :: Int] ]
    r1 = sinoRow (take 3 hd) 1.2 32
    r2 = sinoRow (drop 3 hd) 1.2 32
    r3 = sinoRow hd 1.2 32

-- ==================================================
-- ここから下は「画像をつくる道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（読影室：炭色の部屋、青白い画像の光、こはく色の印）
type Vec = U.Vector Double                    -- 信号や数の列

type RGB = (Float, Float, Float)

bgC :: RGB
bgC = (22, 24, 28)                            -- 背景（炭色）

inkC :: RGB
inkC = (238, 236, 228)                        -- 文字（オフホワイト）

iceC :: RGB
iceC = (158, 204, 240)                        -- 青白い

ambC :: RGB
ambC = (255, 186, 92)                         -- こはく色

mintC :: RGB
mintC = (140, 220, 176)

okC :: RGB
okC = (112, 214, 152)

badC :: RGB
badC = (255, 112, 112)

dimC :: RGB
dimC = (160, 168, 182)

panelC :: RGB
panelC = (33, 37, 44)

lineC :: RGB
lineC = (78, 86, 100)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- 0〜255 の小数を画素の 1 バイトに
w8 :: Double -> Word8
w8 v = if isNaN v then 0 else fromIntegral (max 0 (min 255 (round v :: Int)))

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

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

-- 配列の i 番目（なければ 0）
ix :: U.Vector Double -> Int -> Double
ix v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

-- リストの要素を全部、今すぐ計算する
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs

-- 数を書く（小数 d 桁。"-0.00" は "0.00" に）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "-∞"
  | otherwise = (if v < 0 && n > 0 then "-" else "") ++ (if d > 0 then ip ++ "." ++ fp else ip)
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

-- いちばん短い 10 進数で書く（JavaScript の String(v)）
showNum :: Double -> String
showNum v
  | not (isFin v) = fmtN v 0
  | v == 0 = "0"
  | v < 0 = '-' : showNum (negate v)
  | e >= k && e <= 21 = ds ++ replicate (e - k) '0'
  | e > 0 && e <= 21 = take e ds ++ "." ++ drop e ds
  | e > -6 && e <= 0 = "0." ++ replicate (negate e) '0' ++ ds
  | otherwise = take 1 ds ++ (if k > 1 then "." ++ drop 1 ds else "") ++ "e" ++ (if e > 0 then "+" else "-") ++ show (abs (e - 1))
  where
    (ds0, e) = floatToDigits 10 v
    ds = concatMap show ds0
    k = length ds

sum' :: [Double] -> Double                    -- 前から順に足す
sum' = foldl' (+) 0

secs :: Float -> Double                       -- 1 フレームの長さ（使いすぎないよう 0.05 秒まで）
secs dt = clampv (realToFrac dt) 0 0.05

topV :: Double -> Vec -> Double               -- 配列の最大（lo より小さければ lo）
topV = U.foldl' max

-- ---- 数の列 → 白黒の絵（w × h のマス、0 行目が上。色は作るときに 1 回だけ計算し、できた絵を使い回す）
-- a の値 lo → 黒、hi → 青白い白
grayPic :: Int -> Int -> Double -> Double -> Vec -> Picture
grayPic w h lo hi a = pixelImage w h 1 (\i j -> let v = clampv ((ix a (j * w + i) - lo) * k) 0 255 in (w8 (v * 0.95), w8 (v * 0.985), w8 v))
  where k = 255 / (if hi == lo then 1 else hi - lo)

-- w × h の絵を、左上 (x, y)、大きさ bw × bh に、枠をつけて置く
putPic :: Picture -> Int -> Int -> Float -> Float -> Float -> Float -> Picture
putPic pic w h x y bw bh = Pictures [imageTL x y bw bh w h pic, Color (col lineC) (frameTL 1 x y bw bh)]

-- ---- 断面の模型：だ円を重ねたもの（自作の形と値。本物の体のデータではない）
-- 座標は −1〜1（1 = 10 cm、たては上がプラス）。中心 (eX, eY)、2 つの半径 eA・eB、傾き ePhi [rad]、足す弱まり方 eMu = μ [1/cm]
data Ell = Ell { eX, eY, eA, eB, ePhi, eMu :: !Double }

cmPer :: Double                               -- 座標の 1 が何 cm か
cmPer = 10

headModel :: [Ell]                            -- 頭のような形：骨の輪の中に、水に近い中身と、いくつかの部品
headModel =
  [ Ell 0 0 0.68 0.86 0 0.5, Ell 0 0 0.6 0.78 0 (-0.3)
  , Ell 0.23 0.26 0.17 0.17 0 0.1, Ell (-0.24) 0.14 0.12 0.3 0.5 (-0.1)
  , Ell 0.08 (-0.2) 0.24 0.08 0.25 (-0.07)
  , Ell (-0.2) (-0.48) 0.06 0.06 0 0.12, Ell 0.01 (-0.52) 0.045 0.045 0 0.12, Ell 0.18 (-0.48) 0.03 0.03 0 0.12 ]

roundEll :: Double -> Double -> Double -> Double -> Ell   -- 円：中心 (x, y)、半径 r、μ
roundEll x y r m = Ell x y r r 0 m

ellAt :: [Ell] -> Int -> Ell                  -- i 番目の部品
ellAt es i = at' es i (roundEll 0 0 0.1 0)

insideEll :: Ell -> Double -> Double -> Bool
insideEll e = insideCS e (cos (ePhi e)) (sin (ePhi e))

insideCS :: Ell -> Double -> Double -> Double -> Double -> Bool   -- cos・sin を先に計算しておく形
insideCS e c s x y =
  let u = ((x - eX e) * c + (y - eY e) * s) / eA e
      v = (negate (x - eX e) * s + (y - eY e) * c) / eB e
  in u * u + v * v <= 1

-- 線 s = x·cos(th) + y·sin(th) がだ円を通る長さ × μ（閉じた式）：2ab√(A² − t²) / A²
projEll :: Ell -> Double -> Double -> Double
projEll e th s = if d > 0 then (2 * eA e * eB e * eMu e * sqrt d) / a2 else 0
  where
    c = cos (th - ePhi e)
    q = sin (th - ePhi e)
    a2 = eA e * eA e * c * c + eB e * eB e * q * q
    t = s - (eX e * cos th + eY e * sin th)
    d = a2 - t * t

projAt :: [Ell] -> Double -> Double -> Double
projAt es th s = foldl' (\p e -> p + projEll e th s) 0 es

-- 幅のある検出器のための積分（√ の積分も閉じた式）。binEll は s0〜s1 の平均
binEdge :: Ell -> Double -> Double -> Double
binEdge e th = \s -> let u = clampv ((s - m) / a) (-1) 1 in asin u + u * sqrt (1 - u * u)
  where
    c = cos (th - ePhi e)
    q = sin (th - ePhi e)
    !a = sqrt (eA e * eA e * c * c + eB e * eB e * q * q)
    !m = eX e * cos th + eY e * sin th

binEll :: Ell -> Double -> Double -> Double -> Double
binEll e th s0 s1 = (eMu e * eA e * eB e * (binEdge e th s1 - binEdge e th s0)) / (s1 - s0)

sinoRow :: [Ell] -> Double -> Int -> Vec      -- 1 つの角度の投影（検出器 nS 個、−1〜1）
sinoRow es th nS = foldl' (\o e -> U.zipWith (+) o (one e)) (U.replicate nS 0) es
  where
    ds = 2 / i2d nS
    edge j = -1 + i2d j * ds
    one e = let g = U.generate (nS + 1) (binEdge e th . edge)
            in U.generate nS (\j -> (eMu e * eA e * eB e * (U.unsafeIndex g (j + 1) - U.unsafeIndex g j)) / (edge (j + 1) - edge j))

sinoAll :: [Ell] -> Int -> Int -> [Vec]       -- 角度 nA 個（0〜180° を等分）ぶん
sinoAll es nA nS = forceList [ sinoRow es ((pi * i2d k) / i2d nA) nS | k <- [0 .. nA - 1] ]

rasterEll :: [Ell] -> Int -> Int -> Vec       -- 断面を n × n のマスに塗る（1 マスを sub × sub 点の平均で。0 行目が上）
rasterEll es n sub = U.generate (n * n) cell
  where
    parts = forceList [ (e, cos (ePhi e), sin (ePhi e)) | e <- es ]
    mu x y = go 0 parts
      where go !m ps = case ps of
              [] -> m
              ((e, c, s) : rest) -> go (if insideCS e c s x y then m + eMu e else m) rest
    pos i p = (i2d i + (i2d p + 0.5) / i2d sub) / i2d n * 2
    cell k = let (j, i) = k `quotRem` n in loop i j 0 0 0 / i2d (sub * sub)
    loop !i !j !q !p !m
      | q >= sub = m
      | p >= sub = loop i j (q + 1) 0 m
      | otherwise = loop i j q (p + 1) (m + mu (pos i p - 1) (1 - pos j q))

-- ---- 断面を計算する道具（平行な線の CT）。1 つの角度の投影 → ランプフィルタ → 塗り戻し
cellX, cellY :: Int -> Int -> Double          -- n マスのうち i 番目（右へ）・j 番目（下へ）の中心の座標
cellX n i = ((i2d i + 0.5) / i2d n) * 2 - 1
cellY n j = 1 - ((i2d j + 0.5) / i2d n) * 2

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

unitPos :: Double -> Double -> Double -> Float
unitPos v a b = d2f (clampv ((v - a) / (b - a)) (-0.02) 1.02)

gX, gY :: G -> Double -> Float
gX g v = gx g + unitPos v (gx0 g) (gx1 g) * gw g
gY g v = gy g + gh g - unitPos v (gy0 g) (gy1 g) * gh g

-- 枠・目もりの線・数字・軸の名前（単位つき）
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures [plotPanel g xt yt, plotNames g xl yl xt yt]

plotPanel :: G -> [Double] -> [Double] -> Picture
plotPanel g xt yt = Pictures
  [ Color (col panelC) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Pictures [ vLine g (colA 130 lineC) 1 v | v <- xt ]
  , Pictures [ hLine g (colA 130 lineC) 1 v | v <- yt ]
  , Color (col lineC) (frameTL 1 (gx g) (gy g) (gw g) (gh g)) ]

plotNames :: G -> String -> String -> [Double] -> [Double] -> Picture
plotNames g xl yl xt yt = Pictures
  [ Pictures [ sayC (tick v) (gX g v) (gy g + gh g + 20) 14 (col dimC) | v <- xt ]
  , Pictures [ sayR (tick v) (gx g - 6) (gY g v + 5) 14 (col dimC) | v <- yt ]
  , sayR xl (gx g + gw g) (gy g + gh g + 37) 14 (col inkC)
  , say yl (gx g) (gy g - 8) 14 (col inkC) ]
  where tick = showNum . roundPrec 4

-- 値 v の位置に、枠いっぱいのたて線・横線
vLine, hLine :: G -> Color -> Float -> Double -> Picture
vLine g c sw v = Color c (lineW sw (gX g v, gy g) (gX g v, gy g + gh g))
hLine g c sw v = Color c (lineW sw (gx g, gY g v) (gx g + gw g, gY g v))

-- 折れ線。gloss の Line は細いので、太さ w のかわりに少しずつずらして重ねる（線分ごとに四角を作るより軽い）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> Pictures [ Translate dx dy (Line pts) | (dx, dy) <- shifts ]
  _ -> Blank
  where shifts | w <= 1.2 = [(0, 0)]
               | w <= 1.7 = [(0, 0), (0.4, 0.6)]
               | otherwise = [(-0.5, -0.5), (0.5, -0.5), (0.5, 0.5), (-0.5, 0.5)]

-- (横の値, たての値) の列を折れ線に
curveXY :: G -> RGB -> Float -> [(Double, Double)] -> Picture
curveXY g c sw ps = Color (col c) (polyline sw [ (gX g x, gY g y) | (x, y) <- ps, isFin y ])

-- 折れ線：xs の位置に ys。長いときは間引いて 700 点まで
drawCurve :: G -> RGB -> Float -> [Double] -> Vec -> Picture
drawCurve g c sw xs ys = curveXY g c sw [ p | (i, p) <- zip [0 :: Int ..] (zip xs (U.toList ys)), i `mod` stride == 0 ]
  where stride = max 1 (ceilI (i2d (U.length ys) / 700))

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env ps = Translate (negate (envW env) / 2) (envH env / 2) (Scale 1 (-1) (Pictures (Color (col bgC) (rectTL 0 0 (envW env) (envH env)) : ps)))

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

-- 画面の文字は ASCII だけ
asciiText :: String -> String
asciiText = concatMap (\c -> case c of { '∞' -> "inf"; '−' -> "-"; 'µ' -> "u"; '°' -> " deg"; _ -> [c] })

-- 左下が (x, y) の文字（y は文字の下の線）。中央揃えと右揃え
say, sayC, sayR :: String -> Float -> Float -> Float -> Color -> Picture
say s x y size c = Translate x y (Scale 1 (-1) (label 0 0 size c (asciiText s)))
sayC s x y size c = say s (x - textW s size / 2) y size c
sayR s x y size c = say s (x - textW s size) y size c

textW :: String -> Float -> Float             -- 文字の幅（だいたい）
textW s size = i2f (length (asciiText s)) * size * 0.72

note :: String -> Float -> Float -> RGB -> Picture          -- 説明の文字（大きさ 14）
note s x y c = say s x y 14 (col c)

noteS :: Float -> String -> Float -> Float -> RGB -> Picture -- 大きさ sz の文字
noteS sz s x y c = say s x y sz (col c)

notes :: Float -> Float -> Float -> RGB -> [String] -> Picture -- 何行かの説明（行の間隔 lead）
notes x y lead c ls = Pictures [ note s x (y + lead * i2f i) c | (i, s) <- zip [0 ..] ls ]

-- 左上の見出しと操作の説明（幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [say t 30 36 20 (col inkC), notes 30 60 18 dimC (wrapText (envW env - 60) s)]

-- 3 つの空白で区切った項目ごとに折り返す（項目の途中では切らない）
wrapText :: Float -> String -> [String]
wrapText w = go "" . items
  where
    items s = case s of
      "" -> []
      _ -> let (a, rest) = cut s in a : items rest
    cut s = case s of
      (' ' : ' ' : ' ' : rest) -> ("", dropWhile (== ' ') rest)
      (c : rest) -> let (a, r) = cut rest in (c : a, r)
      [] -> ("", "")
    go cur [] = [cur | not (null cur)]
    go cur (it : its)
      | null cur = go it its
      | textW (cur ++ "    " ++ it) 14 <= w = go (cur ++ "    " ++ it) its
      | otherwise = cur : go it its

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

-- w × h の画素の絵（1 行目が上）を、左上 (x, y)・大きさ bw × bh に置く（view の中の上下の反転を元にもどす）
imageTL :: Float -> Float -> Float -> Float -> Int -> Int -> Picture -> Picture
imageTL x y bw bh w h pic = Translate (x + bw / 2) (y + bh / 2) (Scale (bw / i2f w) (negate bh / i2f h) pic)

mousePos :: Env -> (Float, Float)             -- p5.js の mouseX, mouseY
mousePos env = let (mx, my) = envMouse env in (mx + envW env / 2, envH env / 2 - my)

-- 傾いただ円の輪郭：中心 (x, y)、半径 rx・ry、傾き phi（上がプラスの向き）
ellipseAt :: Float -> Float -> Float -> Float -> Float -> Float -> Picture
ellipseAt sw x y rx ry phi = polyline sw
  [ (x + a * cos phi + b * sin phi, y - a * sin phi + b * cos phi) | k <- [0 .. 48 :: Int], let t = 2 * pi * i2f k / 48, let a = rx * cos t, let b = ry * sin t ]

-- ---- 自己テストの道具
near :: Double -> Double -> Double -> Bool    -- a と b の差が tol 以内
near a b tol = isFin a && abs (a - b) <= tol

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
drawSelfTest env rs = say (selfTestLine rs) (envW env - 210) (envH env - 14) 14 (col (if all snd rs then okC else badC))
