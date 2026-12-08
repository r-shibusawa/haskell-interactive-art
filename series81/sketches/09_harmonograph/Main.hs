-- ============================================
-- 81-09 振り子で描く ─ ハーモノグラフ：ゆれる振り子でペンや紙を動かして描く機械。ゆれはだんだん小さくなる（減衰）。
-- x(t) = A₁·sin(f₁t + φ₁)·e^(−d·t) + A₂·sin(f₂t + φ₂)·e^(−d·t)、y(t) も同じ形の 2 つの和。周波数の比で形が決まる。
-- 周波数が整数で減衰 0 なら、t が 2π 進むと元の点にもどる（閉じた曲線）。少しずらす（D）と、図形がゆっくり回りながら重なる
-- （振り子の物理そのものはシリーズ 24 の 06 へ）
-- 操作：1〜5 周波数の比 / ↑↓ 減衰 / ← → 位相 φ₁ / D 少しずらす / N 振れ幅と位相を乱数で / R 描き直す / S 画像を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortBy)
import Data.Ord (comparing)
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32)
import Numeric (floatToDigits, showHex)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

-- ★ [x の f₁, f₂, y の f₁, f₂]（0 = 使わない）
presets :: [[Double]]
presets = [[2, 0, 3, 0], [3, 1, 2, 4], [1, 3, 1, 2], [3, 2, 2, 3], [4, 1, 3, 5]]

damps :: [Double]
damps = [0, 0.002, 0.005, 0.01, 0.02]         -- ★ 減衰の強さ d

dt9, tMax :: Double
dt9 = 0.01                                    -- 時間の刻み
tMax = 400                                    -- いちばん長い時間

perFrame :: Int
perFrame = 300                                -- 1 コマに描く点の数

hx, hy, hs :: Float
hx = 40
hy = 115
hs = 620

-- 振り子 1 つ：周波数 f、振れ幅 A、位相 ph、減衰 d
data Pend = Pend { pF, pA, pPh, pD :: !Double }

data World = World
  { wPre    :: !Int
  , wDI     :: !Int
  , wPh     :: !Int                           -- 位相 φ₁ = wPh · π/16
  , wDet    :: !Bool
  , wSeed9  :: !Int
  , wPrm    :: [Pend]
  , wK      :: !Int                           -- いままでに描いた刻みの数（時刻 t = wK × dt9）
  , wChunks :: [(Float, [(Float, Float)])]    -- 紙に描いた折れ線（透明度, 点）。新しいものが先頭。最大 135 本
  , wLast   :: !(Float, Float)
  , wHash   :: !Word32
  , wCurves :: [[(Float, Float)]]             -- 右の x(t)・y(t) と包絡線のグラフ（作り直したときだけ計算）
  , wTest   :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "81-09 Harmonograph" (restart world0))
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure (restart world0 { wTest = selfTest })
  , skStep  = \_ _ w -> pure (step w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World 1 2 4 False 0 [] 0 [] (0, 0) 0 [] []

-- 振り子 4 つ。種 0 なら決まった振れ幅、それ以外は乱数で
makeParams :: Int -> Double -> Int -> Bool -> Int -> [Pend]
makeParams pre d phStep det s =
  let ff = at' presets pre [1, 0, 1, 0]
      one i = do
        let fi = at' ff i 0
        a <- if fi == 0 then pure 0 else if s /= 0 then rndRange 0.3 1 else pure 1
        ph0 <- if s /= 0 then fmap (\u -> u * 2 * pi) rnd else pure (if i == 2 then pi / 2 else 0)
        let ph = if i == 0 then ph0 + i2d phStep * pi / 16 else ph0
        pure (Pend (fi + (if det && i == 0 then 0.006 else 0)) a ph d)
      ps = withSeed (if s /= 0 then s else 1) (mapM one [0 .. 3])
      sx = sum [ pA p | p <- take 2 ps ]      -- 振れ幅の合計を 1 にそろえる（枠からはみ出さない）
      sy = sum [ pA p | p <- drop 2 ps ]
  in [ p { pA = pA p / (if i < 2 then sx else sy) } | (i, p) <- zip [0 :: Int ..] ps ]

-- 時刻 t のペン先（−1〜1）
harmo :: [Pend] -> Double -> V2
harmo ps t =
  let term p = pA p * sin (pF p * t + pPh p) * exp (negate (pD p) * t)
  in (sumOf (map term (take 2 ps)), sumOf (map term (drop 2 ps)))

-- k0 番めの刻みから n 点（時刻 = 番号 × dt9。足し算をくり返さないので、分けても同じ数）
tracePoints :: [Pend] -> Int -> Int -> [V2]
tracePoints ps k0 n = [ harmo ps (i2d (k0 + k) * dt9) | k <- [0 .. n - 1] ]

toScr :: V2 -> (Float, Float)
toScr (x, y) = (hs / 2 + f2 x * hs * 0.45, hs / 2 + f2 y * hs * 0.45)

dampOf :: World -> Double
dampOf w = at' damps (wDI w) 0

restart :: World -> World
restart w =
  let prm = makeParams (wPre w) (dampOf w) (wPh w) (wDet w) (wSeed9 w)
      gr k = [ (i2d i / 800 * tMax, (if k == 0 then fst else snd) (harmo prm (i2d i / 800 * tMax))) | i <- [0 .. 800 :: Int] ]
      env = [ (i2d i / 40 * tMax, exp (negate (dampOf w) * (i2d i / 40 * tMax))) | i <- [0 .. 40 :: Int] ]
      curves = [ [ (gX g t, gY g v) | (t, v) <- c ] | (g, c) <- [(graphG 0, gr 0), (graphG 1, gr 1), (graphG 0, env), (graphG 1, env)] ]
  in w { wPrm = prm, wK = 0, wChunks = [], wLast = (0, 0), wHash = hashPolys [tracePoints prm 0 200], wCurves = curves }

t9 :: World -> Double
t9 w = i2d (wK w) * dt9

-- 1 コマに perFrame 点ずつ、紙に描き足す
step :: World -> World
step w
  | t9 w < tMax =
      let pts = map toScr (tracePoints (wPrm w) (wK w) (perFrame + 1))
          fade = exp (negate (dampOf w) * t9 w)
      in w { wChunks = (f2 (70 + 150 * fade), pts) : wChunks w, wK = wK w + perFrame, wLast = lastOr (0, 0) pts }
  | otherwise = w

graphG :: Int -> G
graphG k = G (700 + 30) (hy + 250 + i2f k * 190) 500 130 0 tMax (-1) 1

draw :: Env -> World -> Picture
draw env w = view env
  [ paperBoard env
  , hudTitle env "Harmonograph: x and y are sums of damped pendulums"
      "1-5 frequency ratio   Up/Down damping   <- -> phase phi1   D detune   N random amplitudes and phases   R redraw   S save image"
  , Color (col panelc) (rectTL hx hy hs hs)
  , Pictures [ Color (colA a ink) (Line [ (hx + x, hy + y) | (x, y) <- pts ]) | (a, pts) <- reverse (wChunks w) ]
  , Color (col linec) (frameTL 1 hx hy hs hs)
  , if wK w > 0 && t9 w < tMax then let (lx, ly) = wLast w in Color (col redc) (circleAt (hx + lx) (hy + ly) 10) else Blank
  , memo ("t = " ++ fmtN (min (t9 w) tMax) 0 ++ " / " ++ jsNum tMax ++ (if t9 w >= tMax then " (finished)" else "")) hx (hy + hs + 22) ink 14
  -- ---- 右：式と、x(t)・y(t) のグラフ
  , panelBox rx hy 540 200
  , memo ("x pendulums: f = " ++ fmtN (ff 0) 3 ++ ", " ++ jsNum (ff 1) ++ "   y: f = " ++ jsNum (ff 2) ++ ", " ++ jsNum (ff 3)) (rx + 16) (hy + 34) ink 16
  , memo ("damping d = " ++ jsNum dmp ++ " (half amplitude at t = " ++ (if dmp /= 0 then fmtN (log 2 / dmp) 0 else "inf") ++ ")") (rx + 16) (hy + 64) ink 15
  , memo ("phase phi1 = " ++ show (wPh w) ++ " pi/16   " ++ (if wDet w then "detuned: x f1 + 0.006" else "not detuned") ++ (if wSeed9 w /= 0 then "   seed " ++ show (wSeed9 w) else "")) (rx + 16) (hy + 92) ink 15
  , if closed then memo "d = 0, integer f -> back to the start after 2 pi (closed)" (rx + 16) (hy + 124) teal 14
    else memo "with damping or detuning it never returns to a point" (rx + 16) (hy + 124) redc 14
  , memo ("amplitudes A: " ++ commaSep [ fmtN (pA q) 2 | q <- wPrm w ] ++ " (x and y each sum to 1)") (rx + 16) (hy + 152) dimc 14
  , memo ("hash " ++ hex8 (wHash w)) (rx + 16) (hy + 176) dimc 14
  , Pictures [ Pictures [ plotAxes g "time t" (if k == 1 then "y(t)" else "x(t)") [0, 100, 200, 300, 400] [-1, 0, 1]
                        , Color (col (if k == 1 then teal else skyb)) (polyline 1 (at' (wCurves w) k []))
                        , Color (col redc) (polyline 2 (at' (wCurves w) (k + 2) []))
                        , Color (colA 120 redc) (Line [(gX g tt, gy g), (gX g tt, gy g + gh g)]) ]
             | k <- [0, 1], let g = graphG k, let tt = min (t9 w) tMax ]
  , drawSelfTest env (wTest w) ]
  where
    rx = 700
    ff i = at' (map pF (wPrm w)) i 0
    dmp = dampOf w
    closed = not (wDet w) && dmp == 0 && wSeed9 w >= 0

commaSep :: [String] -> String
commaSep xs = case xs of
  [] -> ""
  (a : rest) -> a ++ concatMap (", " ++) rest

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (SpecialKey k) Down _ _ -> pure (restart (case k of
    KeyUp -> w { wDI = min (length damps - 1) (wDI w + 1) }
    KeyDown -> w { wDI = max 0 (wDI w - 1) }
    KeyRight -> w { wPh = (wPh w + 1) `mod` 32 }
    KeyLeft -> w { wPh = (wPh w + 31) `mod` 32 }
    _ -> w))
  EventKey (Char c) Down _ _
    | c == 's' || c == 'S' -> saveSvg "harmonograph" env (draw env w) >> pure w
    | otherwise -> pure (restart (case c of
        _ | c >= '1' && c <= '5' -> w { wPre = fromEnum c - fromEnum '1', wSeed9 = 0 }
          | c == 'd' || c == 'D' -> w { wDet = not (wDet w) }
          | c == 'n' || c == 'N' -> w { wSeed9 = wSeed9 w + 1 }
          | otherwise -> w))                  -- R もほかのキーも描き直す（p5.js 版と同じ）
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 減衰 0（↓ を何回か）で 1〜5 をくらべよう。どれも閉じた曲線になる。f の比と形の関係は？
-- 2. D でずらすと、閉じない。ゆっくり回る図形が、紙の上に「面」をつくる
-- 3. 減衰を大きくすると、中心に向かって小さくなっていく。どの強さがいちばんきれい？
-- 4. ★ presets に自分の比（たとえば [5, 0, 4, 0]）を足そう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let pairsP = [ (a, b) | pre <- [0 .. length presets - 1], ph <- [0, 7 .. 31], let p = makeParams pre 0 ph False 0
                        , t <- [0, 0.37, 1.9, 5.5], let a = harmo p t, let b = harmo p (t + 2 * pi) ]
      okP = all (\((ax, ay), (bx, by)) -> hypot (ax - bx) (ay - by) <= 1e-9) pairsP
      p = makeParams 3 0.01 4 True 5
      okE = and [ abs qx <= e && abs qy <= e | i <- [0 .. 4000 :: Int], let t = i2d i * 0.1, let (qx, qy) = harmo p t, let e = exp (-0.01 * t) + 1e-12 ]
      pd = makeParams 3 0 4 True 0
      (a0x, a0y) = harmo pd 0
      (b0x, b0y) = harmo pd (2 * pi)
      whole = tracePoints p 0 (3 * 300)
      parts = concat [ tracePoints p (k * 300) 300 | k <- [0 .. 2] ]
      hh s = hashNums (concat [ [pF q, pA q, pPh q, pD q] | q <- makeParams 1 0.005 4 False s ])
  in [ ("減衰 0・整数の周波数なら、t と t + 2π で同じ点（5 つの比 × 5 つの位相、1e-9）", okP && length pairsP == 100)
     , ("どの時刻でも |x|, |y| ≤ e^(−d·t)（振れ幅の合計 1 × 減衰。4001 点）", okE)
     , ("少しずらす（f₁ + 0.006）と、2π 進んでも元の点にもどらない", hypot (a0x - b0x) (a0y - b0y) > 1e-3)
     , ("300 点ずつ 3 コマに分けて描いても、900 点を一度に計算したのと同じ点（指紋が同じ）", hashPolys [whole] == hashPolys [parts] && length whole == 900)
     , ("同じ種なら同じ振れ幅と位相、種を変えると違う", hh 3 == hh 3 && hh 3 /= hh 4) ]

-- ==================================================
-- ここから下は「ペンと方眼紙の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（方眼紙とペン：うすいクリーム色の紙、紺に近い黒のインク、プロッタの赤と青緑）
type RGB = (Float, Float, Float)

bgc, ink, redc, teal, ochre, plum, skyb, dimc, panelc, linec, gridc :: RGB
bgc = (246, 243, 234)                         -- 紙の色
ink = (30, 36, 58)                            -- インク（紺に近い黒）
redc = (206, 58, 46)                           -- プロッタの赤
teal = (14, 122, 126)                         -- 青緑
ochre = (190, 132, 20)
plum = (118, 70, 140)
skyb = (52, 110, 190)
dimc = (98, 104, 120)
panelc = (252, 250, 244)
linec = (178, 188, 202)
gridc = (218, 228, 238)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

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

-- ---- 絵の「指紋」：折れ線の座標を 1e-6 に丸めた整数から作る 32 ビットのハッシュ（同じ種 → 同じ指紋）
hashMix :: Word32 -> Word32 -> Word32
hashMix h v = (h `xor` v) * 16777619

-- 1 つの数を混ぜる：round(x × 1e6) の下の 32 ビットと上の部分
hashNum :: Word32 -> Double -> Word32
hashNum h x =
  let v = if isFin x then floor (x * 1e6 + 0.5) :: Integer else 0
      lo = fromIntegral (v `rem` 4294967296) :: Word32
      hi = fromIntegral (v `div` 4294967296) :: Word32
  in hashMix (hashMix h lo) hi

hashPolys :: [[V2]] -> Word32
hashPolys = foldl' (\h p -> foldl' (\h1 (x, y) -> hashNum (hashNum h1 x) y) (hashMix h (fromIntegral (length p))) p) 2166136261

hashNums :: [Double] -> Word32
hashNums = foldl' hashNum 2166136261

hex8 :: Word32 -> String
hex8 h = let s = showHex h "" in replicate (8 - length s) '0' ++ s

-- ---- 折れ線の道具：折れ線 = 点 (x, y) のリスト。絵 = 折れ線のリスト（ペンを下ろして、動かして、上げる）
polyLen :: [V2] -> Double
polyLen p = sumOf [ hypot (x1 - x0) (y1 - y0) | ((x0, y0), (x1, y1)) <- zip p (drop 1 p) ]

polysLen :: [[V2]] -> Double
polysLen ps = sumOf (map polyLen ps)

-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w。1 以下は細い線）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> if w <= 1 then Line pts else thickPath w pts
  _ -> Blank

-- 折れ線をまとめて描く：位置 (ox, oy)、倍率 sc、太さ w
strokePolys :: Float -> Float -> Float -> Float -> [[V2]] -> Picture
strokePolys ox oy sc w ps = Pictures [ polyline w [ (ox + sc * f2 x, oy + sc * f2 y) | (x, y) <- p ] | p <- ps ]

-- 角を丸める（チャイキン法）：各辺を 1/4 と 3/4 で切る。両端の点はそのまま
chaikin :: [V2] -> Int -> [V2]
chaikin p it
  | it <= 0 || length p < 3 = p
  | otherwise =
      let q = [ c | ((ax, ay), (bx, by)) <- zip p (drop 1 p), c <- [(0.75 * ax + 0.25 * bx, 0.75 * ay + 0.25 * by), (0.25 * ax + 0.75 * bx, 0.25 * ay + 0.75 * by)] ]
      in chaikin (take 1 p ++ q ++ [lastOr (0, 0) p]) (it - 1)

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

-- arr !! i を x = xOf i に。長いときは間引いて 600 点まで
drawCurveX :: G -> [Double] -> Color -> Float -> (Int -> Double) -> Picture
drawCurveX g arr c sw xOf =
  let n = length arr
      stride = max 1 ((n + 599) `div` 600)
      pts = [ (gX g (xOf i), gY g v) | (i, v) <- zip [0 ..] arr, i `mod` stride == 0, isFin v ]
  in Color c (polyline sw pts)

-- arr !! i を x = i に
drawCurve :: G -> [Double] -> RGB -> Float -> Picture
drawCurve g arr c sw = drawCurveX g arr (col c) sw i2d

-- arr !! i を x = xs !! i に
drawCurveXs :: G -> [Double] -> [Double] -> RGB -> Float -> Picture
drawCurveXs g arr xs c sw = let xv = U.fromList xs in drawCurveX g arr (col c) sw (\i -> outAt xv i)

-- 凡例：items = [(色, 名前, 点線か)]
legend :: Float -> Float -> [(RGB, String, Bool)] -> Picture
legend x y items = Pictures
  [ Pictures [ Color (col c) (if dsh then dashLine 3 x yy (x + 18) yy 4 3 else lineW 3 (x, yy) (x + 18, yy)), sayLM s (x + 26) yy 14 (col ink) ]
  | (k, (c, s, dsh)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]

log10Safe :: Double -> Double
log10Safe v = logBase 10 (maxN 1e-12 v)

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- 紙にうすい方眼（20 px ごと。100 px ごとの線は濃く）
paperBoard :: Env -> Picture
paperBoard env =
  let w = envW env
      h = envH env
      xs = [ i2f k * 20 | k <- [0 .. floor (w / 20) :: Int] ]
      ys = [ i2f k * 20 | k <- [0 .. floor (h / 20) :: Int] ]
      strong v = (round v :: Int) `mod` 100 == 0
  in Pictures [ Color (col bgc) (rectTL 0 0 w h)
              , Color (colA 120 gridc) (Pictures ([ Line [(x, 0), (x, h)] | x <- xs, not (strong x) ] ++ [ Line [(0, y), (w, y)] | y <- ys, not (strong y) ]))
              , Color (col gridc) (Pictures ([ Line [(x, 0), (x, h)] | x <- xs, strong x ] ++ [ Line [(0, y), (w, y)] | y <- ys, strong y ])) ]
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

-- p5.js 版の memo(s, x, y, 色, 大きさ)：左揃え・BASELINE（大きさは 14 より小さくしない）
memo :: String -> Float -> Float -> RGB -> Float -> Picture
memo s x y c sz = say s x y (max 14 sz) (col c)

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
drawSelfTest env rs = drawSelfTestAt (envW env - 210) (envH env - 14) rs

drawSelfTestAt :: Float -> Float -> [(String, Bool)] -> Picture
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col teal else col redc)
