-- ============================================
-- 07 金属はなぜ冷たい ─ 部屋にあるものは、どれも同じ室温。それでも、触れると金属だけがひんやりする。
--   触れた瞬間の境目の温度 T = (e皮ふ·T皮ふ + e材料·T材料) / (e皮ふ + e材料)　　e = √(kρc)：熱のしみこみやすさ（熱浸透率）
-- 手と材料の温度の広がりを、差分法で計算する：T[i] ← T[i] + r·(T[i−1] − 2T[i] + T[i+1])、r = α·dt/dx² = 0.3（0.5 より大きいと、こわれる）
-- dt = 0.0075 秒の陽解法。マスの幅 dx は、手と材料で別々に √(α·dt/r) と決める。血の流れと、手の表面の空気は考えない。
-- 1〜6 えらぶ　↑↓ 材料の温度　スペース もう一度触れる　A 自動　R はじめから　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.List (foldl')
import Data.Maybe (fromMaybe)
import qualified Data.Vector.Unboxed as U
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

dtS, rStep, skinT, holdS :: Double
dtS = 0.0075                                  -- 時間のきざみ [秒]
rStep = 0.3                                   -- ★ r = α·dt/dx²
skinT = 33                                    -- 皮ふの温度 [℃]
holdS = 4                                     -- 触れている長さ [秒]

nC :: Int                                     -- マスの数
nC = 90

-- 手のマス a（境目から奥へ）と、材料のマス b。g = 境目までの熱の通りやすさ 2k/dx。ti = 境目の温度、q = 手から出た熱
data Rod = Rod { rA, rB :: !Vec, rDa, rDb, rGa, rGb, rR, rTi, rQ :: !Double }

data World = World { wCom :: !Com, wSel :: !Int, wRoom, wTime, wLeft, wClock :: !Double, wRuns :: [Rod] }

start07 :: World
start07 = touch (World com0 0 23 0 0 0 [])

touch :: World -> World
touch w = w { wTime = 0, wLeft = 0, wRuns = [ rodOf m (wRoom w) rStep | m <- mats ] }

rodOf :: Mater -> Double -> Double -> Rod
rodOf m tm r = Rod (U.replicate nC skinT) (U.replicate nC tm) da db (2 * mK skinM / da) (2 * mK m / db) r 0 0
  where
    dx q rr = sqrt (diffus q * dtS / rr)
    da = dx skinM rStep
    db = dx m r

stepRod :: Rod -> Rod                         -- 1 きざみ：境目の温度は「出る熱 = 入る熱」から決まる
stepRod w = w { rA = next rStep (rA w), rB = next (rR w) (rB w), rTi = ti, rQ = rQ w + rGa w * (ix (rA w) 0 - ti) * dtS }
  where
    !ti = (rGa w * ix (rA w) 0 + rGb w * ix (rB w) 0) / (rGa w + rGb w)
    next r t = U.imap (\i v -> v + r * ((if i > 0 then U.unsafeIndex t (i - 1) - v else 2 * (ti - v)) + (if i < nC - 1 then U.unsafeIndex t (i + 1) - v else 0))) t

erfOf :: Double -> Double                     -- 誤差関数（シンプソンの公式）
erfOf x = 2 / sqrt pi * h * sum' [ (e (i2d i * h) + 4 * e ((i2d i + 0.5) * h) + e (i2d (i + 1) * h)) / 6 | i <- [0 .. 199 :: Int] ]
  where { h = x / 200; e v = exp (negate (v * v)) }

heatCol :: Double -> RGB
heatCol t = if t < 28 then mixCol (46, 104, 140) (226, 218, 202) ((t - 8) / 20) else mixCol (226, 218, 202) (190, 66, 34) ((t - 28) / 14)

tempAt :: Rod -> Double -> Double             -- 境目から z [m]（−：手、＋：材料）
tempAt w z
  | k < 0 = mixv (rTi w) (ix t 0) (clampv (1 + 2 * k) 0 1)
  | otherwise = let i = min (nC - 1) (floorI k) in mixv (ix t i) (ix t (min (nC - 1) (i + 1))) (k - i2d i)
  where
    k = if z < 0 then negate z / rDa w - 0.5 else z / rDb w - 0.5
    t = if z < 0 then rA w else rB w

main :: IO ()
main = runSketch (sketch "108-07 Cool touch" start07)
  { skBack  = col linenC
  , skStart = \_ -> printSelfTest selfTest >> pure start07
  , skStep  = \_ dt w -> pure (step (secs dt) w)
  , skDraw  = draw
  , skEvent = event }

step :: Double -> World -> World
step dt w
  | wTime w < holdS = go w { wLeft = l }
  | cAuto (wCom w) = if l > 1.8 then let s = (wSel w + 1) `mod` 6 in touch w { wSel = s, wRoom = at' [23, 23, 5, 23, 23, 45] s 23 } else w { wLeft = l }
  | otherwise = w
  where
    l = wLeft w + dt
    go q | wLeft q >= dtS && wTime q < holdS = go q { wRuns = forceList (map stepRod (wRuns q)), wLeft = wLeft q - dtS, wTime = wTime q + dtS }
         | otherwise = q

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env ("Why does metal feel cold? Everything is at " ++ room ++ " C")
      ("1-6: choose (" ++ nm sel ++ ")   up/down: material " ++ room ++ " C   space: touch again   A: auto   R: restart   S: save")
  , Pictures (zipWith3 tile [0 ..] mats (wRuns w))
  , txt 14 inkC 36 (y0 + 18) "hand", txt 14 inkC 42 (y0 + h - 10) "material"
  , txt 14 dimC 30 (y0 + h + 50) ("top: 4 mm of the hand, bottom: 12 mm of material. The number = temperature at the contact, " ++ fmtN (wTime w) 1 ++ " s after touching")
    -- 左下：深さと温度
  , plotAxes g "temperature [C]" "depth [mm] (left: hand, right: material)" [-4, 0, 4, 8, 12] ticks
  , Color (colA 70 skinC) (rectTL (gx g) (gy g) (gX g 0 - gx g) (gh g))
  , Pictures [ drawCurve g (170, 160, 146) 1.5 (depthLine 0.1 r) | (i, r) <- zip [0 ..] (wRuns w), i /= sel ]
  , Pictures [ Pictures [drawCurve g terraC 4 (depthLine 0.05 r), dotAt g (col deepC) 13 0 (rTi r)] | (i, r) <- zip [0 ..] (wRuns w), i == sel ]
    -- 右下：熱のしみこみやすさと、境目の温度
  , plotAxes g2 "contact temp [C]: line = formula, dots = steps" "effusivity e, log scale (approx.)" [] ticks
  , Pictures [ txtC 14 dimC (gX g2 v) (gy g2 + gh g2 + 19) s | (v, s) <- [(2, "100"), (3, "1000"), (4, "10000")] ]
  , Color (col lineC) (Line [(xs, gy g2), (xs, gy g2 + gh g2)]), txt 14 dimC (xs + 5) (gy g2 + 17) "skin"
  , drawCurve g2 slateC 2.5 [ (v, contactT es skinT (10 ** v) (wRoom w)) | i <- [0 .. 64 :: Int], let v = 1.4 + 0.05 * i2d i ]
  , Pictures (zipWith3 dot [0 ..] mats (wRuns w))
  , txt 14 dimC 30 (envH env - 36) ("We feel how far and how fast the skin temperature moves, not the thermometer." ++ (if wRoom w > skinT then " Hotter than the hand: metal is hottest" else ""))
  , autoBadge env (wCom w), drawSelfTest env selfTest ]
  where
    sel = wSel w
    room = fmtN (wRoom w) 0
    nm i = at' (map mName mats) i ""
    cw = (envW env - 130) / 6
    h = envH env * 0.42
    y0 = 98
    mid = y0 + h * 0.46
    -- 上：6 つの材料に、同時に触れる。指の先は、なめらかな曲線（2 次ベジェ）で細くなる
    tile i m r = Pictures
      [ Color (col panelC) (rectTL x y0 cw h)
      , Pictures [ Color (col (heatCol (tempAt r (f2d (y - mid) / f2d (h * 0.54 / 0.012) + 1e-6)))) (rectTL x y cw (min 3.4 (y0 + h - y))) | y <- takeWhile (< y0 + h - 0.1) [mid, mid + 3 ..] ]
      , Color (colA 90 (mCol m)) (Pictures [rectTL x mid 9 (y0 + h - mid), rectTL (x + cw - 9) mid 9 (y0 + h - mid)])
      , Pictures [ Color (col (heatCol (tempAt r (f2d (y - mid) / f2d (h * 0.4 / 0.004) - 1e-6)))) (rectTL (x + s) y (cw - 2 * s) (min 3.4 (mid - y))) | y <- takeWhile (< mid - 0.1) [y0, y0 + 3 ..], let { v = max 0 (min 1 ((y + 1.5 - mid + 46) / 46)); t = 1 - sqrt (1 - v); s = cw * (0.17 + 0.19 * t * t) } ]
      , Color (col (if i == sel then deepC else lineC)) (frameTL (if i == sel then 4 else 1) x y0 cw h)
      , txtC 20 (if rTi r < 14 then whiteC else inkC) (x + cw / 2) (mid + 34) (fmtN (rTi r) 1 ++ " C")
      , txtC 14 (if i == sel then inkC else dimC) (x + cw / 2) (y0 + h + 24) (show (i + 1) ++ " " ++ mName m) ]
      where x = 30 + i2f i * (cw + 14)
    y1 = y0 + h + 92
    ghh = envH env - y1 - 100
    lo = min (wRoom w) 20 - 3
    hi = max 36 (wRoom w + 3)
    ticks = takeWhile (<= hi) [ 10 * i2d k | k <- [ceilI (lo / 10) ..] ]
    g = G 70 y1 (envW env * 0.4) ghh (-4) 12 lo hi
    depthLine s r = [ (z, tempAt r (z / 1000 + 1e-9)) | i <- [0 .. floorI (16 / s)], let z = -4 + s * i2d i ]
    g2 = G (gx g + gw g + 80) y1 (envW env - gx g - gw g - 110) ghh 1.4 4.6 lo hi
    es = effus skinM
    xs = gX g2 (logBase 10 es)
    dot i m r = Pictures [Color (col (if i == sel then terraC else deepC)) (circleAt px py (if i == sel then 15 else 10)), (if i == 0 then txtR else if i == 5 then txt else txtC) 14 (if i == sel then inkC else dimC) (px + at' [-4, -34, 0, 0, 0, -16] i 0) (py + (if above then -13 else 24)) (mName m)]
      where
        t = if rTi r == 0 then contactT es skinT (effus m) (wRoom w) else rTi r
        px = gX g2 (logBase 10 (effus m))
        py = gY g2 t
        above = if i == (5 :: Int) then wRoom w >= skinT else wRoom w < skinT

event :: Env -> Event -> World -> IO World
event env ev w = case (clickOf env ev, keyOf ev) of
  (Just _, _) -> pure (hand (touch w { wSel = (wSel w + 1) `mod` 6 }))
  (_, Just k) -> fromMaybe (pure (key k)) (commonKey "cool_touch" env k wCom (\c q -> q { wCom = c }) (const start07) draw w)
  _ -> pure w
  where
    hand q = q { wCom = manual (wCom q) }
    key k = case k of
      KC c | c >= '1' && c <= '6' -> hand w { wSel = fromEnum c - fromEnum '1' }
      KU -> hand (touch w { wRoom = min 60 (wRoom w + 2) })
      KD -> hand (touch w { wRoom = max 3 (wRoom w - 2) })
      KC ' ' -> hand (touch w)
      _ -> w

-- ---------- やってみよう ----------
-- 1. 机の脚（金属）と天板（木）に触れてみよう。同じ部屋にあるのに、温度がちがうと感じる？
-- 2. ↑ で材料を 33 ℃ にすると、6 つの差はどうなる？　45 ℃ では、順番はどう変わる？（熱い金属に本当に触れてはいけない）
-- 3. ステンレスのコップと陶器のカップ。同じ熱さのお茶で、持ちやすいのは？　式で説明しよう
-- 4. ★ rStep を 0.6 にすると、計算がこわれる。画面には何が起きる？　（見たら 0.3 にもどす）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("差分法の r は 0.5 以下（計算がこわれない）", rStep <= 0.5 && rStep > 0)
  , ("6 つの材料で、触れている間の境目の温度 = 式の値", and [ near (rTi (run m 23 0.3 200)) (form 23 m) 1e-6 | m <- mats ])
  , ("別の細かさのマスで計算しても同じ温度に落ち着く（最初の 1 歩だけは合わない）", err 1 > 0.2 && err 150 < 0.02)
  , ("手の中の温度の広がりが、誤差関数の式と合う（2 秒後、±0.01 ℃）", maxOf [ abs (ix (rA w) i - (tc + (skinT - tc) * erfOf ((i2d i + 0.5) * rDa w / (2 * sqrt (diffus skinM * 270 * dtS))))) | i <- [0 .. 59] ] < 0.01)
  , ("手から出た熱 = 材料に入った熱", out > 100 && near (out / inn) 1 1e-9 && near (rQ w / out) 1 1e-9)
  , ("室温ではアルミがいちばん冷たく、発泡スチロールがいちばん手の温度に近い。50 ℃ なら逆", rising (map (form 23) mats) && rising (reverse (map (form 50) mats)))
  , ("材料が皮ふと同じ温度なら、何も起きない", near (rTi (run cup { mK = 237, mRho = 2700, mC = 900 } skinT 0.3 50)) skinT 1e-9) ]
  where
    run m t r n = iterate' (n :: Int) (rodOf m t r)
    iterate' n q = if n <= 0 then q else let !q1 = stepRod q in iterate' (n - 1) q1
    form room m = contactT (effus skinM) skinT (effus m) room
    err n = maxOf [ abs (rTi (run m 23 0.1 n) - form 23 m) | m <- mats ]
    cup = headOr skinM (drop 2 mats)          -- 陶器
    w = run cup 23 0.3 270
    tc = form 23 cup
    out = U.sum (U.map (skinT -) (rA w)) * rDa w * mRho skinM * mC skinM
    inn = U.sum (U.map (subtract 23) (rB w)) * rDb w * mRho cup * mC cup
    rising v = and (zipWith (<) v (drop 1 v))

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

mixv :: Double -> Double -> Double -> Double
mixv a b t = a + (b - a) * t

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

sum' :: [Double] -> Double                    -- 前から順に足す
sum' = foldl' (+) 0

maxOf, minOf :: [Double] -> Double            -- 最大と最小（空なら ∓∞）
maxOf = foldl' max (-1 / 0)
minOf = foldl' min (1 / 0)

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
