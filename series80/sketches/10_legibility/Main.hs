-- ============================================
-- 80-10 意図が伝わる動き ─ ロボットの腕の先が、近くに並んだ物のどちらかを取りに行く。見ている人には、どちらを取るのかが早くわかってほしい。
-- 最短のまっすぐな動きは、途中まで「どちらにも見える」。早めに目標の側へふくらむ動きは、少し遠回りでも、意図が早く伝わる
-- 見ている人の推定は 08 と同じ計算（ボルツマン合理性 + ベイズ）。わかりやすさ = 動きの途中での「本当の目標の確率」の重みつき平均（はじめほど重い）
-- ふくらみ b を 0.01 刻みで全部ためし、「わかりやすさ − λ ×（長さの増えた割合）」がいちばん大きい b を選ぶ
-- （人が見て反応するまでの時間（反応時間）はシリーズ 52 の 09 へ）
-- 操作：← → 取りに行く物 / 1 2 物の並び / ↑↓ 遠回りの罰 λ / スペース もう一度
-- ============================================
{-# LANGUAGE BangPatterns, RankNTypes #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Foldable (toList)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortBy)
import Data.Ord (comparing)
import qualified Data.Sequence as Seq
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

layouts :: [[V2]]
layouts = [[(0.4, 0.85), (0.6, 0.85)], [(0.28, 0.82), (0.5, 0.9), (0.72, 0.82)]]   -- ★ 物の並び

start10 :: V2
start10 = (0.5, 0.1)                          -- ★ 出発点

beta10, spd10 :: Double
beta10 = 12                                   -- ★ 見ている人の β
spd10 = 0.25                                  -- ★ 腕の先の速さ（m/s）

npt :: Int
npt = 60                                      -- ★ 道の点の数

lams :: [Double]
lams = [0, 0.25, 0.5, 1, 2, 100]              -- ★ 遠回りの罰 λ の候補

-- 道：同じ長さの区間に並べた点、長さ、ベジェの制御点
data BPath = BPath { bPts :: [V2], bLen :: !Double, bC :: !V2 }

-- いちばんよい b：b、そのときの値、ためした (b, 値) の全部
data Opt = Opt { oB, oV :: !Double, oCurve :: [(Double, Double)] }

data Plan = Plan { pGl :: [V2], pOpt :: Opt, pSt, pLg :: BPath, pS, pL :: [[Double]] }

data World = World
  { wLay, wTg, wL :: !Int
  , wPlan :: Plan
  , wT    :: !Double
  , wTest :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "80-10 Legible motion" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \_ _ w -> pure (step w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = replan (World 0 0 2 (replanOf 0 0 2) 0 [])

-- 出発点 → 制御点（まん中 + b × 横向き）→ 目標 の 2 次ベジェ曲線を、同じ長さの NPT 区間に並べ直す
bezPath :: [V2] -> Int -> Double -> BPath
bezPath gl tg b = BPath out tot c
  where
    (sx0, sy0) = start10
    (gx', gy') = at' gl tg start10
    dx = gx' - sx0
    dy = gy' - sy0
    l = hypot dx dy
    (nx, ny) = (negate dy / l, dx / l)
    c@(cx, cy) = ((sx0 + gx') / 2 + b * nx, (sy0 + gy') / 2 + b * ny)
    fine = U.generate 401 (\i -> let s = i2d i / 400 in (1 - s) * (1 - s) * sx0 + 2 * s * (1 - s) * cx + s * s * gx')
    fineY = U.generate 401 (\i -> let s = i2d i / 400 in (1 - s) * (1 - s) * sy0 + 2 * s * (1 - s) * cy + s * s * gy')
    acc = U.scanl' (+) 0 (U.generate 400 (\i -> hypot (fine U.! (i + 1) - fine U.! i) (fineY U.! (i + 1) - fineY U.! i)))
    tot = acc U.! 400
    out = reverse (snd (foldl' pick (0, []) [0 .. npt]))
    pick (j0, ps) k =
      let want = (tot * i2d k) / i2d npt
          j = until (\jj -> not (jj < 399 && acc U.! (jj + 1) < want)) (+ 1) j0
          f = (want - acc U.! j) / maxN 1e-12 (acc U.! (j + 1) - acc U.! j)
      in (j, (fine U.! j + (fine U.! (j + 1) - fine U.! j) * f, fineY U.! j + (fineY U.! (j + 1) - fineY U.! j) * f) : ps)

-- 見ている人の推定（道の点ごとの、目標ごとの確率）
observer :: [V2] -> [V2] -> [[Double]]
observer gl pts =
  let ws = scanl (+) 0 [ hypot (x2 - x1) (y2 - y1) | ((x1, y1), (x2, y2)) <- zip pts (drop 1 pts) ]
  in [ goalPosterior start10 p w gl beta10 [] | (p, w) <- zip pts ws ]

-- わかりやすさ = 本当の目標の確率の重みつき平均（はじめほど重い）
legScore :: [V2] -> Int -> [V2] -> Double
legScore gl tg pts =
  let post = observer gl pts
      (s, ws) = foldl' (\(a, b) (k, q) -> let w = i2d (npt - k) in (a + at' q tg 0 * w, b + w)) (0, 0) (zip [0 ..] post)
  in s / ws

objective :: [V2] -> Int -> Double -> Double -> Double -> Double
objective gl tg b lam len0 = let p = bezPath gl tg b in legScore gl tg (bPts p) - lam * (bLen p / len0 - 1)

-- 格子で全部ためす
bestB :: [V2] -> Int -> Double -> Double -> Opt
bestB gl tg lam stp =
  let len0 = bLen (bezPath gl tg 0)
      n = jsRound (0.45 / stp)
      curve = [ (b, objective gl tg b lam len0) | i <- [negate n .. n], let b = i2d i * stp ]
      (best, bv) = foldl' (\(bb, bvv) (b, v) -> if v > bvv + 1e-15 then (b, v) else (bb, bvv)) (0, -1 / 0) curve
  in Opt best bv curve

-- 確率が 80% を越える時刻（越えなければ ∞）
time80 :: [[Double]] -> Int -> Double -> Double
time80 post tg len = headOr (1 / 0) [ ((i2d k / i2d npt) * len) / spd10 | (k, q) <- zip [0 :: Int ..] post, at' q tg 0 >= 0.8 ]

replanOf :: Int -> Int -> Int -> Plan
replanOf lay tg li =
  let gl = at' layouts lay []
      opt = bestB gl tg (at' lams li 0) 0.01
      s0 = bezPath gl tg 0
      l1 = bezPath gl tg (oB opt)
  in Plan gl opt s0 l1 (observer gl (bPts s0)) (observer gl (bPts l1))

replan :: World -> World
replan w = w { wPlan = replanOf (wLay w) (wTg w) (wL w), wT = 0 }

step :: World -> World
step w =
  let t = wT w + 1 / 60
      p = wPlan w
  in w { wT = if t > max (bLen (pLg p)) (bLen (pSt p)) / spd10 + 1.5 then 0 else t }

-- 道の上の時刻 t の位置
atPath :: BPath -> Double -> V2
atPath pl t =
  let k = clampv ((t * spd10 / bLen pl) * i2d npt) 0 (i2d npt)
      i = min (npt - 1) (floorI k)
      f = k - i2d i
      (x0, y0) = at' (bPts pl) i (0, 0)
      (x1, y1) = at' (bPts pl) (i + 1) (0, 0)
  in (x0 + (x1 - x0) * f, y0 + (y1 - y0) * f)

tbX, tbY, tbS :: Float
tbX = 40
tbY = 110
tbS = 540

sx, sy :: Double -> Float
sx x = tbX + f2 x * tbS
sy y = tbY + (1 - f2 y) * tbS

-- 点を 2 つずつ組にして線を引く（p5.js 版の点線）
pairLines :: Float -> [(Float, Float)] -> Picture
pairLines wt ps = Pictures [ lineW wt a b | (k, a, b) <- zip3 [0 :: Int ..] ps (drop 1 ps), even k ]

draw :: Env -> World -> Picture
draw env w = view env
  [ navyBoard env
  , hudTitle env "Legible motion: the shortest path vs. a path that bulges toward the goal"
      "<- -> object to take   1 2 layout   Up/Down detour penalty lambda   Space again"
  , panelBox tbX tbY tbS tbS
  , Pictures [ Pictures [ Color (col (if i == tg then amb else dimc)) (rectTL (sx gx' - 14) (sy gy' - 14) 28 28)
                        , note (if i == tg then "target" else "other") (sx gx' - 22) (sy gy' - 22) (if i == tg then amb else dimc) 14 ]
             | (i, (gx', gy')) <- zip [0 ..] (pGl p) ]
  , Color (col sky) (pairLines 2 [ (sx x, sy y) | (x, y) <- bPts (pSt p) ])
  , Color (col grn) (polyline 3 [ (sx x, sy y) | (x, y) <- bPts (pLg p) ])
  , Color (col sky) (circleAt (sx ax) (sy ay) 16)
  , Color (col grn) (rectTL (sx bx - 8) (sy by - 8) 16 16)
  , Color (col dimc) (ringAt (sx (fst start10)) (sy (snd start10)) 20 1)
  , legend (tbX + 10) (tbY + tbS + 22) [(sky, "shortest (straight, circle)", True), (grn, "legible motion (bulges, square)", False)]
  , note ("bulge b = " ++ fmtN (oB (pOpt p)) 2 ++ "   length " ++ fmtN (bLen (pSt p)) 3 ++ " -> " ++ fmtN (bLen (pLg p)) 3 ++ " m (" ++ fmtN ((bLen (pLg p) / bLen (pSt p) - 1) * 100) 1 ++ "% longer)")
         (tbX + 10) (tbY + tbS + 72) ink 14
  -- ---- 右上：見ている人の推定（本当の目標の確率）
  , plotAxes g "time [s]" "probability the observer gives to the target" [0, roundTo1 (tmax / 2), roundTo1 tmax] [0, 0.5, 0.8, 1]
  , Color (col dimc) (dashLine 1 (gx g) (gY g 0.8) (gx g + gw g) (gY g 0.8) 3 4)
  , Color (col sky) (pairLines 2 (curveOf (pSt p) (pS p)))
  , Color (col grn) (polyline 3 (curveOf (pLg p) (pL p)))
  , Color (col ink) (Line [(gX g (wT w), gy g), (gX g (wT w), gy g + gh g)])
  , note ("time to pass 80%: shortest " ++ (if isFin tS then fmtN tS 2 ++ " s" else "never") ++ "   legible " ++ (if isFin tL then fmtN tL 2 ++ " s" else "never")) 660 392 ink 15
  , note ("legibility: shortest " ++ fmtN (legScore (pGl p) tg (bPts (pSt p))) 3 ++ "  ->  " ++ fmtN (legScore (pGl p) tg (bPts (pLg p))) 3) 660 418 ink 15
  -- ---- 右下：ふくらみ b ごとの目的の値（格子でためした結果）
  , plotAxes g2 "bulge b [m]" ("legibility - lambda x (extra length ratio)   lambda = " ++ jsNum (at' lams (wL w) 0)) [-0.4, 0, 0.4] []
  , drawCurveXs g2 (map snd cv) (map fst cv) amb 2
  , Color (col grn) (circleAt (gX g2 (oB (pOpt p))) (gY g2 (oV (pOpt p))) 12)
  , Color (col sky) (circleAt (gX g2 0) (gY g2 (snd (at' cv (length cv `div` 2) (0, 0)))) 10)
  , note "green = best b, blue = straight (b = 0)" 660 720 dimc 14
  , drawSelfTest env (wTest w) ]
  where
    p = wPlan w
    tg = wTg w
    (ax, ay) = atPath (pSt p) (wT w)
    (bx, by) = atPath (pLg p) (wT w)
    tmax = (bLen (pLg p) / spd10) * 1.05
    g = G 660 130 560 220 0 tmax 0 1
    curveOf pl post = [ (gX g ((i2d k / i2d npt) * bLen pl / spd10), gY g (at' q tg 0)) | (k, q) <- zip [0 :: Int ..] post ]
    tS = time80 (pS p) tg (bLen (pSt p))
    tL = time80 (pL p) tg (bLen (pLg p))
    cv = oCurve (pOpt p)
    lo = minL (map snd cv)
    hi = maxL (map snd cv)
    g2 = G 660 480 560 180 (-0.45) 0.45 (lo - 0.02) (hi + 0.02)

-- +v.toFixed(1)
roundTo1 :: Double -> Double
roundTo1 v = read (fmtN v 1)

-- p5.js 版はどのキーでも計画し直す
event :: Env -> Event -> World -> IO World
event _ ev w = case ev of
  EventKey (SpecialKey KeyRight) Down _ _ -> pure (replan w { wTg = (wTg w + 1) `mod` n })
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure (replan w { wTg = (wTg w + n - 1) `mod` n })
  EventKey (SpecialKey KeyUp) Down _ _ -> pure (replan w { wL = min (length lams - 1) (wL w + 1) })
  EventKey (SpecialKey KeyDown) Down _ _ -> pure (replan w { wL = max 0 (wL w - 1) })
  EventKey (Char c) Down _ _
    | c == '1' || c == '2' -> pure (replan w { wLay = fromEnum c - fromEnum '1', wTg = 0 })
    | otherwise -> pure (replan w)
  EventKey (SpecialKey _) Down _ _ -> pure (replan w)
  _ -> pure w
  where n = length (at' layouts (wLay w) [])

-- ---------- やってみよう ----------
-- 1. λ = 0（遠回りしても罰なし）にすると、ふくらみはどこまで大きくなる？ それは見ていて自然？
-- 2. 2（3 つの並び）でまん中の物を取るとき、ふくらみはどうなる？ なぜ？
-- 3. 自分が見ている人になって、色を見ずに動きだけで当ててみよう。何秒でわかる？
-- 4. 人のそばで働くロボットで、わかりやすい動きが特に大事な場面を 3 つ考えよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let gl = at' layouts 0 []
      len0 = bLen (bezPath gl 0 0)
      lens = [ bLen (bezPath gl 0 (i2d i / 100)) | i <- [-45 .. 45 :: Int] ]
      opt = bestB gl 0 0.5 0.01
      fine = bestB gl 0 0.5 0.002
      (cx, _) = bC (bezPath gl 0 (oB opt))
      post = observer gl (bPts (bezPath gl 0 (oB opt)))
      ps0 = observer gl (bPts (bezPath gl 0 0))
      lb = bLen (bezPath gl 0 (oB opt))
  in [ ("まっすぐ（b = 0）がいちばん短い（ためした 91 通りの中で）", all (\l -> l >= len0 - 1e-12) lens)
     , ("わかりやすさ：選んだ動き ≥ まっすぐの動き", legScore gl 0 (bPts (bezPath gl 0 (oB opt))) >= legScore gl 0 (bPts (bezPath gl 0 0)))
     , ("0.01 刻みの最適と、0.002 刻みの最適は近い（b の差 0.01 以内、値の差 1e-3 以内）", abs (oB opt - oB fine) <= 0.01 + 1e-12 && oV fine - oV opt < 1e-3)
     , ("左の物を取るとき、ふくらみは右の物から離れる向き（左）", cx < (fst start10 + fst (at' gl 0 (0, 0))) / 2)
     , ("見ている人の確率はどの時刻も合計 1、着いたときには取る物が 50% を越える", all (\q -> near (sumOf q) 1 1e-12) post && at' (at' post npt []) 0 0 > 0.5)
     , ("遠回りの罰が大きい（λ = 100）と、まっすぐ（b = 0）が選ばれる", oB (bestB gl 0 100 0.01) == 0)
     , ("80% を越えるまでの時間：わかりやすい動きのほうが早い（遠回りしても）", time80 post 0 lb < time80 ps0 0 len0) ]

-- ==================================================
-- ここから下は「安全の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（安全標識：濃い紺の地に白い文字、黄色 = 注意、緑 = 安全。色だけでなく形や線でも区別する）
type RGB = (Float, Float, Float)

bgc, ink, amb, grn, sky, coral, lilac, dimc, panelc, linec, gridc :: RGB
bgc = (11, 22, 40)                            -- 背景（濃い紺）
ink = (236, 240, 246)                         -- 文字（白）
amb = (255, 194, 51)                          -- 注意（黄色）
grn = (60, 203, 138)                          -- 安全（緑）
sky = (120, 186, 250)
coral = (255, 120, 100)
lilac = (190, 160, 250)
dimc = (140, 154, 176)
panelc = (20, 35, 60)
linec = (58, 78, 110)
gridc = (17, 31, 53)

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

-- ---- 人の目標の推定：人は「だいたい合理的」（短い道を選びやすい）と仮定する（ボルツマン合理性）
-- P(ここまでの動き | 目標 g) ∝ exp(−β·(ここまで進んだ長さ + 今の場所から g まで)) / exp(−β·(出発点から g まで))
-- → ベイズの定理で、目標ごとの確率（事前確率 × 上の尤度、合計 1）。prior が [] なら一様
goalPosterior :: V2 -> V2 -> Double -> [V2] -> Double -> [Double] -> [Double]
goalPosterior (sx, sy) (cx, cy) walked gl betaR prior =
  let z = [ negate betaR * (walked + hypot (cx - gx') (cy - gy') - hypot (sx - gx') (sy - gy')) + log (if null prior then 1 else maxN (at' prior i 0) 1e-300)
          | (i, (gx', gy')) <- zip [0 ..] gl ]
      m = maxL z
      e = map (\v -> exp (v - m)) z
      s = sumOf e
  in map (/ s) e

pathLen :: [V2] -> Double
pathLen pts = foldl' (+) 0 [ hypot (x2 - x1) (y2 - y1) | ((x1, y1), (x2, y2)) <- zip pts (drop 1 pts) ]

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

-- 紺の地にうすい方眼
navyBoard :: Env -> Picture
navyBoard env =
  let w = envW env
      h = envH env
      grid = [ Line [(x, 0), (x, h)] | k <- [0 .. floor (w / 40) :: Int], let x = i2f k * 40 ]
          ++ [ Line [(0, y), (w, y)] | k <- [0 .. floor (h / 40) :: Int], let y = i2f k * 40 ]
  in Pictures [Color (col bgc) (rectTL 0 0 w h), Color (col gridc) (Pictures grid)]

-- 線分 a–b を多角形 poly の中だけに切る（多角形はへこんでいてもよい）
clipSegPoly :: [(Float, Float)] -> (Float, Float) -> (Float, Float) -> [((Float, Float), (Float, Float))]
clipSegPoly poly (ax, ay) (bx, by) =
  let dx = bx - ax
      dy = by - ay
      edges = zip poly (drop 1 poly ++ take 1 poly)
      cut ((px, py), (qx, qy)) =
        let ex = qx - px
            ey = qy - py
            den = dx * ey - dy * ex
        in if abs den < 1e-9 then [] else
             let t = ((px - ax) * ey - (py - ay) * ex) / den
                 s = ((px - ax) * dy - (py - ay) * dx) / den
             in [t | t > 0, t < 1, s >= 0, s <= 1]
      ts = sortBy compare (0 : 1 : concatMap cut edges)
      pt t = (ax + dx * t, ay + dy * t)
  in [ (pt t0, pt t1) | (t0, t1) <- zip ts (drop 1 ts), t1 - t0 > 1e-6, insidePoly poly (pt ((t0 + t1) / 2)) ]

insidePoly :: [(Float, Float)] -> (Float, Float) -> Bool
insidePoly poly (x, y) = odd (length [ () | ((x1, y1), (x2, y2)) <- zip poly (drop 1 poly ++ take 1 poly)
                                          , (y1 > y) /= (y2 > y), x < x1 + (y - y1) * (x2 - x1) / (y2 - y1) ])

-- 黄色と紺のしま模様（立ち入り禁止の印）。しまは多角形 poly の中だけ。bx by bw bh = しまを引く範囲（外わくの長方形）
hazardPoly :: [(Float, Float)] -> Float -> Float -> Float -> Float -> Color -> Float -> Picture
hazardPoly poly x y w h c gap0 =
  let gap = if gap0 <= 0 then 16 else gap0
      ss = takeWhile (< w + h) (iterate (+ gap) (negate h))
  in Color c (Pictures [ lineW (gap * 0.45) p q | s <- ss, (p, q) <- clipSegPoly poly (x + s, y + h) (x + s + h, y) ])

-- 長方形（round なら楕円）の中を紺でぬって、しまを引く（p5.js 版の hazardRect）
hazardRect :: Float -> Float -> Float -> Float -> Color -> Float -> Bool -> Picture
hazardRect x y w h c gap rnd' =
  if not (w > 1 && h > 1) then Blank else
    let poly = if rnd' then [ (x + w / 2 + w / 2 * cos a, y + h / 2 + h / 2 * sin a) | k <- [0 .. 47 :: Int], let a = 2 * pi * i2f k / 48 ]
               else [(x, y), (x + w, y), (x + w, y + h), (x, y + h)]
    in Pictures [Color (col bgc) (Polygon poly), hazardPoly poly x y w h c gap]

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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col grn else col coral)
