-- ============================================
-- 78-11 触覚で滑りを知る ─ 指先の 8 × 8 の触覚センサ（1 マス 4 mm）。丸い物を押しつけると、圧力は接触円の中で p(r) = (3N / 2πa²)·√(1 − r²/a²)（ヘルツの接触）
--   横向きの力 T（物の重さ）をかけると、接触円の「縁」から先にすべり始める：くっついている円の半径 c = a·(1 − T/μN)^(1/3)（カッタネオとミンドリンの式）
--   縁のすべりは、全体がすべり落ちる前の「前兆」。前兆が広がったら握る力 N を上げ、小さければ少しゆるめる（やさしく持つ）
-- 操作：マウス 接触の位置 / ↑↓ 物の重さ / ← → 摩擦係数 μ / スペース ゆらす ⇔ 止める / C 握る力の制御 ⇔ 一定 / R はじめから
-- ============================================
{-# LANGUAGE BangPatterns #-}
{-# OPTIONS_GHC -O2 #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM, forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.|.), (.&.))
import Data.List (foldl', sortBy)
import qualified Data.Map.Strict as M
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)


tax, subs :: Int
tax = 8                                       -- ★ 触覚センサのマス目の数
subs = 6                                      -- ★ 1 マスの中で圧力を足す点の数（1 辺）

pitch, a0, n0 :: Double
pitch = 4                                     -- ★ 1 マスの幅（mm）
a0 = 5                                        -- ★ 押す力 N0 = 5 N のときの接触円の半径 5 mm（半径は N の 1/3 乗に比例）
n0 = 5

slipHi, slipLo :: Double
slipHi = 0.35                                 -- ★ すべった面積の割合がこれをこえたら握る力を上げる
slipLo = 0.15                                 -- ★ これより小さければゆるめる

data World = World
  { wLoad    :: !Double                       -- 物の重さ（N）
  , wMu      :: !Double                       -- 摩擦係数
  , wGrip    :: !Double                       -- 握る力 N
  , wCtrl    :: !Bool
  , wShake   :: !Bool
  , wC       :: !(Double, Double)             -- 接触の中心（mm）
  , wT       :: !Double
  , wHist    :: [(Double, Double, Double, Double)]   -- (N, T, μN, すべりの割合)
  , wDropped :: !Int
  , wTest    :: [(String, Bool)] }

restart :: World -> World
restart w = w { wLoad = 3, wMu = 0.6, wGrip = 6, wCtrl = True, wShake = False, wC = (0, 0), wT = 0, wHist = [], wDropped = 0 }

world0 :: World
world0 = restart (World 3 0.6 6 True False (0, 0) 0 [] 0 [])

main :: IO ()
main = runSketch (sketch "78-11 Tactile slip" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \env _ w -> pure $! step env w
  , skDraw  = draw
  , skEvent = event }

cbrt :: Double -> Double                      -- 3 乗根（Math.cbrt）
cbrt x
  | x == 0 || isNaN x || isInfinite x = x
  | x < 0 = negate (cbrt (negate x))
  | otherwise = let r = x ** (1 / 3) in r - (r * r * r - x) / (3 * r * r)

radiusOf :: Double -> Double
radiusOf n = a0 * cbrt (maxN n 1e-6 / n0)

pressureAt :: Double -> Double -> Double -> Double   -- N/mm²
pressureAt n a r = if r >= a then 0 else ((3 * n) / (2 * pi * a * a)) * sqrt (1 - (r * r) / (a * a))

-- ★ 各マスの力（N）= マスの中の圧力を subs × subs 点で足して面積を掛ける
taxels :: Double -> (Double, Double) -> [Double]
taxels n (cx, cy) =
  let a = radiusOf n
      h = pitch / i2d subs
  in [ s * h * h
     | j <- [0 .. tax - 1], i <- [0 .. tax - 1]
     , let x0 = i2d (i - tax `div` 2) * pitch
           y0 = i2d (j - tax `div` 2) * pitch
           s = foldl' (\acc (u, v) -> acc + pressureAt n a (hypot (x0 + (i2d u + 0.5) * h - cx) (y0 + (i2d v + 0.5) * h - cy))) 0
                      [ (u, v) | u <- [0 .. subs - 1], v <- [0 .. subs - 1] ] ]

stickRadius :: Double -> Double -> Double -> Double   -- くっついている円の半径
stickRadius n t mu = let q = t / (mu * n) in if q >= 1 then 0 else radiusOf n * cbrt (1 - q)

slipFrac :: Double -> Double -> Double -> Double      -- すべっている面積の割合
slipFrac n t mu = let a = radiusOf n
                      c = stickRadius n t mu
                  in 1 - (c * c) / (a * a)

-- ★ 握る力の制御：前兆（すべった面積）が大きければ上げ、小さければ下げる
gripStep :: Double -> Double -> Double -> Double -> Bool -> Double
gripStep n t mu dt on
  | not on = n
  | otherwise = let s = slipFrac n t mu
                    n' = if s > slipHi then n + 40 * (s - slipHi) * dt * 10 else if s < slipLo then n - 2 * dt else n
                in clampv n' 1 40

px0, py0, cell, qx0 :: Float
px0 = 60
py0 = 140
cell = 46
qx0 = 480

sideT :: World -> Double                      -- 横向きの力（重さ + ゆれ）
sideT w = wLoad w * (1 + (if wShake w then 0.6 * sin (wT w * 9) else 0))

step :: Env -> World -> World
step env w0 =
  let (mx, my) = mouseP env
      tf = i2f tax
      w1 = if mx > px0 && mx < px0 + tf * cell && my > py0 && my < py0 + tf * cell
             then w0 { wC = ( clampv (realToFrac ((mx - px0) / cell) * pitch - (i2d tax * pitch) / 2) (-10) 10
                            , clampv (realToFrac ((my - py0) / cell) * pitch - (i2d tax * pitch) / 2) (-10) 10 ) }
             else w0
      w = w1 { wT = wT w1 + 1 / 60 }
      t = sideT w
      w2 = if wDropped w > 0
             then let d = wDropped w - 1 in w { wDropped = d, wGrip = if d == 0 then 6 else wGrip w }
             else let g = gripStep (wGrip w) t (wMu w) (1 / 60) (wCtrl w)
                  in w { wGrip = g, wDropped = if t >= wMu w * g then 90 else 0 }
      n = wGrip w2
      e = (n, t, wMu w2 * n, slipFrac n t (wMu w2))
  in n `seq` w2 { wHist = pushCap 360 e (wHist w2) }

draw :: Env -> World -> Picture
draw env w = view env
  [ gymFloor env
  , hudTitle env "Tactile slip: pressure on an 8 x 8 tactile sensor, slip starts at the rim"
      "Mouse contact position   Up/Down object weight   Left/Right friction mu   Space shake on/off   C grip control on/off   R restart"
  -- ---- 圧力のマス目（左）
  , note "Pressure (force per cell, N)" px0 (py0 - 12) ink 15
  , Pictures [ Pictures [ Color (col (250 - 220 * v, 240 - 156 * v, 220 - 50 * v)) (rectTL x y cell cell), Color (col linec) (frameTL 1 x y cell cell)
                        , if f > 0.005 then sayM (toFixed f 2) (x + cell / 2) (y + cell / 2) 14 (col (if v > 0.5 then bgc else ink)) else Blank ]
             | (k, f) <- zip [0 :: Int ..] tx, let (j, i) = k `divMod` tax, let x = px0 + i2f i * cell, let y = py0 + i2f j * cell
             , let v = f2 (f / (if mxT == 0 then 1 else mxT)) ]
  , Color (col ink) (ringAt cX cY (2 * f2 a * cell / f2 pitch) 1)
  -- ---- すべりのマス目（右）：くっつき（青）とすべり（赤）
  , note "Slip (blue = sticking, red = slipping)" qx0 (py0 - 12) ink 15
  , Pictures [ Pictures [ Color (col fc) (rectTL x y cell cell), Color (col linec) (frameTL 1 x y cell cell) ]
             | k <- [0 .. tax * tax - 1], let (j, i) = k `divMod` tax, let x = qx0 + i2f i * cell, let y = py0 + i2f j * cell
             , let r = hypot ((i2d (i - tax `div` 2) + 0.5) * pitch - fst (wC w)) ((i2d (j - tax `div` 2) + 0.5) * pitch - snd (wC w))
             , let fc = if r >= a then panelc else if wDropped w > 0 then lred else if r > c then (236, 120, 100) else (120, 160, 220) ]
  , Color (col ink) (ringAt dX cY (2 * f2 a * cell / f2 pitch) 1)
  , Color (col cblue) (ringAt dX cY (2 * f2 c * cell / f2 pitch) 2)
  , arrowLine 3 (col lred) (dX, cY) (dX, cY + 30 + f2 t * 6) 10
  -- ---- 数字
  , panelBox 880 120 370 250
  , note ("Grip force N = " ++ fmtN n 2 ++ " N (" ++ (if wCtrl w then "controlled" else "fixed") ++ ")") 896 150 cblue 16
  , note ("Side force T = " ++ fmtN t 2 ++ " N (weight " ++ fmtN (wLoad w) 1 ++ (if wShake w then " N, shaking)" else " N)")) 896 176 lred 15
  , note ("mu = " ++ fmtN (wMu w) 2 ++ "   slip limit muN = " ++ fmtN (wMu w * n) 2 ++ " N") 896 202 ink 14
  , note ("contact radius a = " ++ fmtN a 2 ++ " mm, stick c = " ++ fmtN c 2 ++ " mm") 896 228 ink 14
  , note ("slipped area (warning) = " ++ fmtN (sf * 100) 1 ++ " %") 896 254 (if sf > slipHi then lred else cgreen) 15
  , note ("sum of cell forces = " ++ fmtN (sumOf tx) 3 ++ " N (= N)") 896 280 dimc 14
  , if wDropped w > 0 then note "Whole contact slipped -> dropped!" 896 320 lred 18
    else note (if wCtrl w then "warning > " ++ jsNum (slipHi * 100) ++ "% -> grip harder" else "Press C to turn the control on") 896 320 dimc 14
  -- ---- グラフ
  , plotAxes g "time (last 6 s)" "force (N): blue = grip N, red = side force T, gray = slip limit muN" [] [0, fixedNum 0 (y1 / 2), fixedNum 0 y1]
  , drawCurve g [ l | (_, _, l, _) <- wHist w ] dimc 2
  , drawCurve g [ q | (q, _, _, _) <- wHist w ] cblue 2
  , drawCurve g [ q | (_, q, _, _) <- wHist w ] lred 2
  , plotAxes g2 "time" "slipped area (warning)" [] [0, 0.5, 1]
  , Color (col corng) (lineW 1 (gx g2, gY g2 slipHi) (gx g2 + gw g2, gY g2 slipHi))
  , drawCurve g2 [ q | (_, _, _, q) <- wHist w ] lred 2
  , drawSelfTest env (wTest w) ]
  where
    n = wGrip w
    t = sideT w
    tx = taxels n (wC w)
    a = radiusOf n
    c = stickRadius n t (wMu w)
    sf = slipFrac n t (wMu w)
    mxT = maxOr 0 tx
    tf = i2f tax
    cX = px0 + (f2 (fst (wC w) / pitch) + tf / 2) * cell
    cY = py0 + (f2 (snd (wC w) / pitch) + tf / 2) * cell
    dX = qx0 + (f2 (fst (wC w) / pitch) + tf / 2) * cell
    y1 = maxN 10 (maxOr 0 [ l | (_, _, l, _) <- wHist w ]) * 1.05
    g = G 70 560 760 170 0 360 0 y1
    g2 = G 900 560 (min 330 (envW env - 930)) 170 0 360 0 1

event :: Env -> Event -> World -> IO World
event _ ev w = pure $! case ev of
  EventKey (SpecialKey KeyUp) Down _ _ -> w { wLoad = min 12 (wLoad w + 0.5) }
  EventKey (SpecialKey KeyDown) Down _ _ -> w { wLoad = max 0 (wLoad w - 0.5) }
  EventKey (SpecialKey KeyRight) Down _ _ -> w { wMu = min 1.2 (i2d (jsRound ((wMu w + 0.05) * 100)) / 100) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> w { wMu = max 0.2 (i2d (jsRound ((wMu w - 0.05) * 100)) / 100) }
  EventKey (SpecialKey KeySpace) Down _ _ -> w { wShake = not (wShake w) }
  EventKey (Char ch) Down _ _
    | ch `elem` "cC" -> w { wCtrl = not (wCtrl w) }
    | ch `elem` "rR" -> restart w
  _ -> w

-- ---------- やってみよう ----------
-- 1. C で制御を切り、↑ で重さを増やす。赤い輪（すべり）は縁から内へ広がり、全部赤になると落ちる
-- 2. 制御を入れて同じことを。握る力は重さに合わせてどれくらい上がる？ ゆらす（スペース）と？
-- 3. ★ slipHi を小さくすると、すぐ強く握る（落としにくいが、物をつぶしやすい）。ちょうどよい値は？
-- 4. マウスで接触の位置をセンサの端に寄せると、マスの力の合計はどうなる？（センサの外の力は測れない）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let tx = taxels 6 (1.3, -0.7)
      s = sumOf tx
      (cx, cy) = foldl' (\(ax, ay) (k, f) -> (ax + f * (i2d (k `mod` tax) - i2d tax / 2 + 0.5) * pitch, ay + f * (i2d (k `div` tax) - i2d tax / 2 + 0.5) * pitch)) (0, 0) (zip [0 :: Int ..] tx)
      ts = takeWhile (<= 3) (iterate (+ 0.1) 0)
      fr = map (\t -> slipFrac 6 t 0.5) ts
      mono = and (zipWith (\p f -> not (f < p - 1e-12)) (-1 : fr) fr)
      (_, okAll) = foldl' (\(n, ok) k -> let t = (8 * i2d k) / 240
                                             n' = gripStep n t 0.6 (1 / 60) True
                                         in (n', ok && not (t >= 0.6 * n'))) (6, True) [0 .. 239 :: Int]
  in [ ("マスの力の合計 = 押す力 N（6 N、圧力をマスごとに足した値、誤差 < 2%）", abs (s - 6) < 0.12)
     , ("マスの力の重心 = 接触の中心（誤差 < 0.2 mm）", abs (cx / s - 1.3) < 0.2 && abs (cy / s + 0.7) < 0.2)
     , ("T = 0 ならすべりなし（c = a）、T = μN なら全部すべる（c = 0）", near (stickRadius 6 0 0.5) (radiusOf 6) 1e-12 && stickRadius 6 3 0.5 == 0)
     , ("横向きの力を増やすと、すべった面積は増える一方（0〜μN）", mono)
     , ("握る力の制御あり：重さを 4 秒で 0 → 8 N に増やしても、全体はすべらない", okAll) ]

-- ==================================================
-- ここから下は「歩く・つかむの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（体育館：明るい木の床、こげ茶の文字、コートの青い線と赤い線）
type RGB = (Float, Float, Float)

bgc, ink, cblue, lred, cgreen, corng, cpurp, dimc, panelc, linec, plank :: RGB
bgc = (238, 218, 182)                         -- 背景（体育館の床）
ink = (62, 40, 24)                            -- 文字（こげ茶）
cblue = (28, 84, 170)
lred = (198, 42, 38)
cgreen = (36, 128, 68)
corng = (214, 116, 16)
cpurp = (118, 64, 160)
dimc = (118, 92, 66)
panelc = (250, 240, 220)
linec = (196, 166, 124)
plank = (228, 204, 162)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

mixCol :: RGB -> RGB -> Float -> RGB
mixCol (a0, a1, a2) (b0, b1, b2) u = (a0 + (b0 - a0) * u, a1 + (b1 - a1) * u, a2 + (b2 - a2) * u)

-- −π〜π に（JavaScript の % と同じ）
wrapPi :: Double -> Double
wrapPi a0 = let a = jsMod a0 (2 * pi)
                a1 = if a > pi then a - 2 * pi else a
            in if a1 < negate pi then a1 + 2 * pi else a1

-- clampv(v, a, b)：はさむ（NaN なら a に戻す）
clampv :: Double -> Double -> Double -> Double
clampv v a b = if v < a then a else if v > b then b else if isNaN v then a else v

clampF' :: Float -> Float -> Float -> Float
clampF' v a b = if v < a then a else if v > b then b else if isNaN v then a else v

sumOf :: [Double] -> Double                   -- 左から順に足す（JavaScript の for と同じ順番）
sumOf = foldl' (+) 0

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

ceilI :: Double -> Int
ceilI v = negate (floorI (negate v))

-- Math.max・Math.min と同じく NaN が混じったら NaN
maxN, minN :: Double -> Double -> Double
maxN a b = if isNaN a || isNaN b then 0 / 0 else max a b
minN a b = if isNaN a || isNaN b then 0 / 0 else min a b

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

hypot :: Double -> Double -> Double          -- Math.hypot(a, b)：hypotJs [a, b] と同じ計算を速く
hypot a b
  | isInfinite a || isInfinite b = 1 / 0
  | isNaN a || isNaN b = 0 / 0
  | mx == 0 = 0
  | otherwise = let n1 = aa / mx
                    p1 = n1 * n1
                    c1 = p1 - p1
                    n2 = bb / mx
                    s2 = n2 * n2 - c1
                in sqrt (p1 + s2) * mx
  where aa = abs a
        bb = abs b
        mx = if bb > aa then bb else aa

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

maxOr :: Ord a => a -> [a] -> a
maxOr d xs = if null xs then d else maximum xs

minOr :: Ord a => a -> [a] -> a
minOr d xs = if null xs then d else minimum xs

-- リストの i 番目を f で変える
modifyAt :: Int -> (a -> a) -> [a] -> [a]
modifyAt i f xs = [if k == i then f x else x | (k, x) <- zip [0 ..] xs]

setAt :: Int -> a -> [a] -> [a]
setAt i v = modifyAt i (const v)

-- 長さ n までに（古いものから捨てる。p5.js 版の push → shift）
pushCap :: Int -> a -> [a] -> [a]
pushCap n v xs = let ys = xs ++ [v] in if length ys > n then drop (length ys - n) ys else ys

-- 最初にいちばん大きい値の番号（同点なら小さい番号）
argMax :: [Double] -> Int
argMax xs = fst (foldl' (\(bi, bv) (i, v) -> if v > bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))

joinWith :: String -> [String] -> String
joinWith sep xs = case xs of
  [] -> ""
  (a : rest) -> a ++ concatMap (sep ++) rest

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

-- v.toFixed(d) そのまま（−0.0000 も残す）
toFixed :: Double -> Int -> String
toFixed v d
  | not (isFin v) = jsNum v
  | otherwise = (if v < 0 then "-" else "") ++ fixedDigits (floor (toRational (abs v) * 10 ^ d + 1 / 2)) d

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


meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

-- Math.sign（0 は 0、NaN は NaN）
jsSign :: Double -> Double
jsSign v = if v > 0 then 1 else if v < 0 then -1 else v

-- +v.toFixed(d)（小数 d 桁に丸めた数）
fixedNum :: Int -> Double -> Double
fixedNum d v
  | not (isFin v) = v
  | otherwise = let n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer
                    r = fromRational (fromIntegral n / 10 ^ d) :: Double
                in if v < 0 then negate r else r

-- 3 けたごとにコンマ（toLocaleString）
commas :: Int -> String
commas n
  | n < 0 = '-' : commas (negate n)
  | otherwise = let s = show n
                    grp xs = if length xs <= 3 then [xs] else let (a, b) = splitAt (length xs - 3) xs in grp a ++ [b]
                in joinWith "," (grp s)

sq :: Double -> Double                        -- 2 乗（x ** 2）
sq v = v * v

type Arr = U.Vector Double                    -- 数の並び（点の集まり [x0, y0, x1, y1, …] など）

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

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\(Rng s) -> let a = s + 0x6d2b79f5 in (rndOut a, Rng a))

rndInt :: Int -> R Int                        -- 0〜n−1 の整数（p5.js 版の rndInt）
rndInt n = do u <- rnd; pure (min (n - 1) (floor (u * i2d n)))

rndRange :: Double -> Double -> R Double      -- a〜b の小数（p5.js 版の rndRange）
rndRange a b = do u <- rnd; pure (a + (b - a) * u)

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

-- いまの列の状態を取り出す・入れる（世界ごとの乱数とまぜて使うとき）
getRng :: R Rng
getRng = R (\s -> (s, s))

putRng :: Rng -> R ()
putRng g = R (\_ -> ((), g))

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

-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> thickPath w pts
  _ -> Blank

-- arr !! i を x = i に（drawCurveX は x = xs !! i）。長いときは間引いて 600 点まで
drawCurve :: G -> [Double] -> RGB -> Float -> Picture
drawCurve g arr = drawCurveX g (map i2d [0 :: Int ..]) arr

drawCurveX :: G -> [Double] -> [Double] -> RGB -> Float -> Picture
drawCurveX g xs arr c sw =
  let n = length arr
      stride = max 1 ((n + 599) `div` 600)
      pts = [ (gX g x, gY g v) | (i, x, v) <- zip3 [0 :: Int ..] xs arr, i `mod` stride == 0, isFin v ]
  in Color (col c) (polyline sw pts)

-- 凡例：items = [(色, 名前)]
legend :: Float -> Float -> [(RGB, String)] -> Picture
legend x y items = Pictures [ Pictures [ Color (col c) (rectTL x (yy - 5) 16 10), sayLM s (x + 22) yy 14 (col ink) ] | (k, (c, s)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]

-- 矢印（太さ sw、頭の大きさ hs）
arrowLine :: Float -> Color -> (Float, Float) -> (Float, Float) -> Float -> Picture
arrowLine sw c (x1, y1) (x2, y2) hs =
  let l0 = hyp (x2 - x1) (y2 - y1)
      l = if l0 == 0 then 1 else l0
      ux = (x2 - x1) / l
      uy = (y2 - y1) / l
  in Color c (Pictures [ lineW sw (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
                       , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ])


log10s :: Double -> Double
log10s v = logBase 10 (maxN 1e-9 v)

-- 矢印（線の色で先も塗る。長さ 0 なら描かない）
arrowTo :: Float -> Color -> (Float, Float) -> (Float, Float) -> Float -> Picture
arrowTo sw c (x1, y1) (x2, y2) hs0 =
  let l = hyp (x2 - x1) (y2 - y1)
      ux = (x2 - x1) / l
      uy = (y2 - y1) / l
      hs = min hs0 (l * 0.6)
  in if not (l >= 1e-6) then Blank else
     Color c (Pictures [ lineW sw (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
                       , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ])

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- 画面の文字は ASCII だけ（∞ や − などは近い ASCII に直す）
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '∞' -> "inf"; '−' -> "-"; '×' -> "x"; '≈' -> "~"; '≤' -> "<="; '≥' -> ">="; '→' -> "->"; '←' -> "<-"
          '·' -> "."; '…' -> "..."; '✓' -> "OK"; '✗' -> "x"; 'π' -> "pi"; 'α' -> "a"; 'β' -> "b"; 'θ' -> "th"
          'ω' -> "w"; 'τ' -> "tau"; 'Δ' -> "d"; '°' -> " deg"; '²' -> "^2"; '³' -> "^3"; 'μ' -> "mu"; '±' -> "+-"
          'σ' -> "s"; 'λ' -> "lambda"; 'ᵀ' -> "^T"; '√' -> "sqrt"; '≠' -> "!="; '⁴' -> "^4"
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
frameTL wt x y w h = thickPath wt [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y - wt / 2)]

hyp :: Float -> Float -> Float
hyp a b = sqrt (a * a + b * b)

-- 太さ wt の線分
lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture
lineW = thickLine

-- 線分を長方形 (bx, by, bw, bh) の中だけに切る（はみ出す部分を描かない。リャン-バースキー法）
clipSeg :: (Float, Float, Float, Float) -> (Float, Float) -> (Float, Float) -> Maybe ((Float, Float), (Float, Float))
clipSeg (bx, by, bw, bh) (x1, y1) (x2, y2) =
  let dx = x2 - x1
      dy = y2 - y1
      edges = [(-dx, x1 - bx), (dx, bx + bw - x1), (-dy, y1 - by), (dy, by + bh - y1)]
      step Nothing _ = Nothing
      step (Just (t0, t1)) (p, q)
        | p == 0 = if q < 0 then Nothing else Just (t0, t1)
        | p < 0 = let r = q / p in if r > t1 then Nothing else Just (max t0 r, t1)
        | otherwise = let r = q / p in if r < t0 then Nothing else Just (t0, min t1 r)
  in case foldl' step (Just (0, 1)) edges of
       Just (t0, t1) | not (isNaN x1 || isNaN y1 || isNaN x2 || isNaN y2) -> Just ((x1 + t0 * dx, y1 + t0 * dy), (x1 + t1 * dx, y1 + t1 * dy))
       _ -> Nothing

-- 長方形の中だけに描く線分（太さ wt）
lineIn :: (Float, Float, Float, Float) -> Float -> (Float, Float) -> (Float, Float) -> Picture
lineIn box wt a b = maybe Blank (uncurry (lineW wt)) (clipSeg box a b)

-- 点 (x, y) が長方形 (bx, by, bw, bh) の中か（左上を含み、右下を含まない）
inBox :: (Float, Float) -> (Float, Float, Float, Float) -> Bool
inBox (mx, my) (bx, by, bw, bh) = mx >= bx && mx < bx + bw && my >= by && my < by + bh

-- パネル（p5.js 版の角の丸い長方形）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Color (col panelc) (rectTL x y w h)

-- 左上の見出しと操作の説明（説明は幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (say t 30 38 22 (col ink) : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])


-- 点線（太さ wt、線 dash・すき間 gap の長さ）
dashLine :: Float -> Float -> Float -> (Float, Float) -> (Float, Float) -> Picture
dashLine wt dash gap (x1, y1) (x2, y2) =
  let l = hyp (x2 - x1) (y2 - y1)
      ux = (x2 - x1) / max 1e-6 l
      uy = (y2 - y1) / max 1e-6 l
      n = if isNaN l then 0 else min 400 (ceiling (l / (dash + gap)) :: Int)
  in Pictures [ lineW wt (x1 + ux * a, y1 + uy * a) (x1 + ux * b, y1 + uy * b)
              | k <- [0 .. n - 1], let a = i2f k * (dash + gap), let b = min l (a + dash), b > a ]

-- 点線の折れ線
dashPath :: Float -> Float -> Float -> [(Float, Float)] -> Picture
dashPath wt dash gap pts = Pictures (zipWith (dashLine wt dash gap) pts (drop 1 pts))

-- 体育館の床板（板ごとに少しだけ色をかえる。乱数は使わない）
gymFloor :: Env -> Picture
gymFloor env = Pictures (concat
  [ [ Color (col (r0 - 4 * k, g0 - 4 * k, b0 - 5 * k)) (rectTL x y 420 36) | x <- xs, let k = f2 (sin (i2d r * 12.9 + realToFrac x * 0.037) * 0.5 + 0.5) ]
    ++ [ Color (col plank) (rectTL x y 2 36) | x <- xs ] ++ [Color (col plank) (rectTL 0 y (envW env) 1)]
  | r <- [0 .. ceiling (envH env / 36) - 1 :: Int], let y = 36 * i2f r
  , let off = i2f ((r * 157) `mod` 420), let xs = takeWhile (< envW env) [negate off, 420 - off ..] ])
  where (r0, g0, b0) = bgc

-- 数の世界 → 画面：VW 原点の画面の位置 (vox, voy) と 1 あたりの画素数 vs。y は上向き
data VW = VW { vox, voy, vs :: !Float }

vX :: VW -> Double -> Float
vX vw x = vox vw + f2 x * vs vw

vY :: VW -> Double -> Float
vY vw y = voy vw - f2 y * vs vw

vP :: VW -> (Double, Double) -> (Float, Float)
vP vw (x, y) = (vX vw x, vY vw y)

-- ---- 自己テストの道具
near :: Double -> Double -> Double -> Bool
near a b tol = isFin a && abs (a - b) <= tol

noNaN :: [Double] -> Bool                     -- NaN がない（∞ はよい）
noNaN = not . any isNaN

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
drawSelfTest env rs = drawSelfTestAt (envW env - 210) (envH env - 14) rs

drawSelfTestAt :: Float -> Float -> [(String, Bool)] -> Picture
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col cgreen else col lred)
