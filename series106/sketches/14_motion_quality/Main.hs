-- ============================================
-- 14 動きの質感 ─ 同じ道を、同じ 2.4 秒で動く 4 つの点。ちがうのは「いつ・どれだけ速いか」だけ。
--   ていねい = 速さ ∝ t²(1 − t)²（なめらかさが最大：躍度最小の動き）　　重い = ゆっくり動き出し、あとで加速　　軽い = すぐ速くなり、ふわっと止まる
--   いらいら = 速さが細かく上下する
-- 躍度（ぎくしゃくの量）= 位置を時間で 3 回微分したもの。その 2 乗を足し合わせて、なめらかさをくらべる。
-- ことばとの結びつけは、この教材で決めた模型。
-- 1〜4 選ぶ　← → いらいらの強さ　↑↓ 速さ（表示だけ）　P 道を変える　A 自動　R 最初から　S 画面を保存（SVG）
-- （速さの形は式で決め、進みは 2000 等分の台形則で足し合わせている。動きの質感のつづきは series111）
-- ============================================
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.List (foldl')
import qualified Data.Vector.Unboxed as U
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

names14 :: [String]
names14 = ["heavy", "light", "careful", "irritated"]

expo :: [(Int, Int)]                          -- ★ 速さ ∝ tᵃ(1 − t)ᵇ の a と b
expo = [(4, 2), (2, 5), (2, 2), (2, 2)]

nT, nPath :: Int                              -- 時間の分け方と、道の分け方
nT = 2000
nPath = 800

lastTime :: Double                            -- 動きの長さ [秒]
lastTime = 2.4

data Prof = Prof { prV, prS :: !Vec, prJ, prTop :: !Double }     -- 速さの形、進み、躍度の 2 乗の合計、いちばん速いとき

data Path = Path { paX, paY, paL :: !Vec }    -- 道の点と、道にそった長さの表

data World = World { wShake, wSlow, wClock, wMove :: !Double, wPick, wRoad :: !Int, wAuto :: !Bool, wProf :: [Prof], wPath :: !Path }

start14 :: World
start14 = remake (World 0.75 1 0 0 2 0 True [] (pathOf 0))

remake :: World -> World
remake w = w { wProf = forceList [ profile k (wShake w) | k <- [0 .. 3] ] }

speedRaw :: Int -> Double -> Double -> Double
speedRaw k t0 amp = if k == 3 then v * (1 + amp * cos (2 * pi * 6 * t)) else v
  where t = clampv t0 0 1
        (a, b) = at' expo k (2, 2)
        v = t ^ a * (1 - t) ^ b

profile :: Int -> Double -> Prof              -- 速さの形 v（面積 1 にそろえる）、進み s（0 → 1）、躍度の 2 乗の合計（道の長さ 1、時間 1 のとき）
profile k amp = Prof v (U.map (/ z) s0) j (U.maximum v)
  where
    h = 1 / i2d nT
    v0 = U.generate (nT + 1) (\i -> speedRaw k (i2d i * h) amp)
    s0 = U.scanl (+) 0 (U.zipWith (\a b -> (b + a) / 2 * h) v0 (U.drop 1 v0))
    z = U.last s0
    v = U.map (/ z) v0
    j = sum' [ sq ((ix v (i + 1) - 2 * ix v i + ix v (i - 1)) / (h * h)) * h * (if i == 1 || i == nT - 1 then 1.5 else 1) | i <- [1 .. nT - 1] ]

peaks14 :: Prof -> Int                        -- 速さの山の数
peaks14 p = length [ () | i <- [1 .. nT - 1], let { a = ix (prV p) (i - 1); b = ix (prV p) i; c = ix (prV p) (i + 1) }, b > a && b >= c && b > 0.02 ]

curveAt :: Int -> Double -> P2                -- 道（u = 0〜1、x は 0〜1、y は 0〜1）
curveAt k u = case k of
  0 -> (0.12 + 0.76 * u - 0.16 * sin (4 * pi * u), 0.5 + 0.3 * cos (4 * pi * u))
  1 -> (0.08 + 0.84 * u, 0.55 - 0.34 * sin (3 * pi * u))
  _ -> let { a = 2.2 * 2 * pi * u; r = 0.4 * (1 - 0.8 * u) } in (0.5 + r * 1.1 * cos a, 0.5 + r * sin a)

pathOf :: Int -> Path                         -- 横 1.6：たて 1
pathOf k = Path xs ys (U.scanl (+) 0 (U.generate nPath (\i -> hypot (1.6 * (ix xs (i + 1) - ix xs i)) (ix ys (i + 1) - ix ys i))))
  where (xs, ys) = U.unzip (U.generate (nPath + 1) (\i -> curveAt k (i2d i / i2d nPath)))

onPath :: Path -> Double -> P2                -- 道の長さの割合 s → 場所（表を 2 分探索）
onPath w s = (mix (paX w), mix (paY w))
  where
    l = paL w
    g = clampv s 0 1 * ix l nPath
    (a, b) = go 0 nPath
    go i j | j - i <= 1 = (i, j)
           | ix l m <= g = go m j
           | otherwise = go i m
      where m = (i + j) `div` 2
    f = if ix l b > ix l a then (g - ix l a) / (ix l b - ix l a) else 0
    mix v = ix v a + (ix v b - ix v a) * f

progAt :: Prof -> Double -> Double            -- 時刻 t での進み
progAt p t = ix (prS p) i + (ix (prS p) (i + 1) - ix (prS p) i) * (x - i2d i)
  where x = clampv t 0 1 * i2d nT
        i = min (nT - 1) (floorI x)

main :: IO ()
main = runSketch (sketch "106-14 The quality of motion" start14)
  { skBack  = col paperC
  , skStart = \_ -> printSelfTest selfTest >> pure start14
  , skStep  = \_ dt w -> pure (step dt w)
  , skDraw  = draw
  , skEvent = event }

step :: Float -> World -> World
step dt w0
  | not (wAuto w) = w
  | t > 6.5 = let { p = (wPick w + 1) `mod` 4; r = (wRoad w + 1) `mod` 3; w' = w { wClock = 0, wPick = p } } in if p == 2 then w' { wRoad = r, wPath = pathOf r } else w'
  | otherwise = w { wClock = t }
  where
    c = wMove w0 + secs dt * wSlow w0 / lastTime
    w = w0 { wMove = if c > 1.35 then 0 else c }
    t = wClock w + secs dt

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "The quality of motion: same path, same time, different speed"
      ("1-4: choose (" ++ nm ++ ")   LEFT/RIGHT: shake " ++ fmtN (wShake w) 2 ++ "   UP/DOWN: playback x" ++ fmtN (wSlow w) 2 ++ "   P: path   A: auto " ++ onOff (wAuto w) ++ "   R: restart   S: save")
  -- 左：4 つの窓（同じ道）
  , Pictures (zipWith3 window [0 ..] names14 (wProf w))
  , txt 14 dimC 40 (envH env - 44) "The marks are 1/20 s apart: wide gaps = fast, big marks = slow"
  -- 右上：速さの形
  , plotAxes g "speed (each area is 1)" "time (0-1)" [0, 0.5, 1] [0, 1, 2, 3, 4]
  , Pictures [ Color (colA (if k == pick then 255 else 110) c) (polyline (if k == pick then 4 else 1.8) [ (gX g (i2d i / i2d nT), gY g (ix (prV p) i)) | i <- [0, 10 .. nT] ]) | (k, c, p) <- zip3 [0 ..] colours (wProf w) ]
  , Color (col dimC) (Line [(gX g t, gy g), (gX g t, gy g + gh g)]), dotAt g (col pc) 12 t (ix (prV pp) (jsRound (t * i2d nT)))
  -- 右中：躍度
  , txt 14 inkC x0 y1 "jerkiness: sum of jerk^2 (log scale)"
  , txt 14 dimC x0 (y1 + 19) "small = smooth. 720 is the least"
  , Pictures [ Pictures [txt 14 (if k == pick then inkC else dimC) x0 y n, Color (col ruleC) (rrect (x0 + 74) (y - 12) (wd - 154) 14 7), Color (colA (if k == pick then 255 else 140) c) (rrect (x0 + 74) (y - 12) (max 14 ((wd - 154) * l)) 14 7), txtR 14 inkC (x0 + wd) y (fmtN (prJ p) 0)]
             | (k, c, (n, p)) <- zip3 [0 ..] colours (zip names14 (wProf w)), let { y = y1 + 48 + 32 * i2f k; l = d2f (clampv ((logBase 10 (prJ p) - 2.5) / 4) 0 1) } ]
  -- 右下：数でみた動き
  , txt 17 pc x0 y2 ("the '" ++ nm ++ "' motion")
  , txt 14 inkC x0 (y2 + 26) ("top speed = " ++ fmtN (prTop pp) 1 ++ " x the mean speed")
  , txt 14 inkC x0 (y2 + 48) ("half way at time " ++ fmtN (i2d (U.length (U.takeWhile (< 0.5) (prS pp))) / i2d nT) 2 ++ "   speed peaks: " ++ show (peaks14 pp))
  , if y2 + 90 < envH env - 30 then Pictures [txt 14 dimC x0 (y2 + 76) "'heavy', 'irritated': our own model.", txt 14 dimC x0 (y2 + 95) "Other words may fit just as well"] else Blank
  , drawSelfTest env selfTest ]
  where
    pick = wPick w
    t = clampv (wMove w) 0 1
    colours = [inkC, celadonC, cobaltC, ironC]
    pc = at' colours pick inkC
    nm = at' names14 pick ""
    pp = at' (wProf w) pick (Prof U.empty U.empty 0 0)
    ww = envW env * 0.29
    hh = (envH env - 178) / 2
    x0 = 40 + 2 * ww + 16 + 80
    wd = envW env - x0 - 44
    g = G x0 118 wd (envH env * 0.27) 0 1 0 4.2
    y1 = gy g + gh g + 74
    y2 = y1 + 48 + 4 * 32 + 20
    window :: Int -> String -> Prof -> Picture
    window k n p = Pictures
      [ Color (col sheetC) (rrect x y ww hh 10), if k == pick then Color (col c) (rrLine 3 x y ww hh 10) else Blank
      , Color (col ruleC) (polyline 1.5 [ at2 (ix (paX road) i, ix (paY road) i) | i <- [0, 8 .. nPath] ])
      , Color (colA 150 c) (Pictures [ circleAt a b (15 / (1 + 0.8 * d2f (ix (prV p) (jsRound (u * i2d nT)))) + 3) | i <- [0 .. 48 :: Int], let u = i2d i / 48, u <= t, let (a, b) = at2 (onPath road (progAt p u)) ])   -- 1/20 秒ごとの跡：ゆっくりな所ほど太い
      , let (a, b) = at2 (onPath road (progAt p t)) in Color (col c) (circleAt a b 26)
      , txt 18 c (x + 14) (y + 26) (show (k + 1) ++ " " ++ n) ]
      where
        road = wPath w
        c = at' colours k inkC
        x = 40 + i2f (k `mod` 2) * (ww + 16)
        y = 98 + i2f (k `div` 2) * (hh + 16)
        sc = min (ww / 1.6) (hh - 20)
        at2 (a, b) = (x + ww / 2 + (d2f a - 0.5) * sc * 1.6, y + 16 + (hh - 16) / 2 + (d2f b - 0.5) * sc)

event :: Env -> Event -> World -> IO World
event env ev w
  | Just _ <- clickOf env ev = pure (choose ((wPick w + 1) `mod` 4))
  | otherwise = case keyOf ev of
      Just (KC c) | c `elem` "1234" -> pure (choose (fromEnum c - fromEnum '1'))
      Just KL -> pure (remake w { wShake = max 0.1 (wShake w - 0.05) })
      Just KR -> pure (remake w { wShake = min 0.95 (wShake w + 0.05) })
      Just KU -> pure w { wSlow = min 2 (wSlow w + 0.25) }
      Just KD -> pure w { wSlow = max 0.25 (wSlow w - 0.25) }
      Just (KC 'p') -> let r = (wRoad w + 1) `mod` 3 in pure w { wRoad = r, wPath = pathOf r, wMove = 0, wAuto = False }
      Just (KC 'a') -> pure w { wAuto = not (wAuto w), wClock = 0 }
      Just (KC 'r') -> pure start14
      Just (KC 's') -> saveSvg "motion_quality" env (draw env w) >> pure w
      _ -> pure w
  where choose k = w { wPick = k, wAuto = False, wMove = 0 }

-- ---------- やってみよう ----------
-- 1. 右のグラフをかくして、4 つの窓だけを見よう。名前をつけるなら、どんなことば？
-- 2. 重いと軽いは、道も時間も同じ。グラフのどこがちがう？　本当に「重さ」は関係している？
-- 3. 指で同じ道をなぞってみよう。「ていねいに」と「いらいらと」で、指の速さはどう変わる？
-- 4. ★ expo の (4, 2) を (2, 4) に変えると、重いはどう見える？　躍度の値は変わる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("4 つとも進みは 0 から 1 まで、とちゅうで戻らない", length ps == 4 && and [ ix s 0 == 0 && near (ix s nT) 1 1e-9 && U.and (U.zipWith (<=) s (U.drop 1 s)) | p <- ps, let s = prS p ])
  , ("4 つとも同じ道の上を動き（ずれ 0.005 以内）、同じ時刻に同じ終点に着く", dev < 0.005 && ends < 1e-6)
  , ("速さの形は、どの 2 つをくらべてもはっきりちがう", minOf [ maxOf [ abs (ix (prV a) t - ix (prV b) t) | t <- [0, 20 .. nT] ] | (i, a) <- zip [0 :: Int ..] ps, (j, b) <- zip [0 ..] ps, j < i ] > 0.4)
  , ("「ていねい」は 10t³ − 15t⁴ + 6t⁵ と同じ進み方で、躍度は 720", near (prJ (p' 2)) 720 1 && and [ near (progAt (p' 2) t) (10 * t ^ (3 :: Int) - 15 * t ^ (4 :: Int) + 6 * t ^ (5 :: Int)) 1e-5 | t <- [0.2, 0.5, 0.8] ])
  , ("ぎくしゃくの順：ていねい < 重い < 軽い < いらいら", prJ (p' 2) < prJ (p' 0) && prJ (p' 0) < prJ (p' 1) && prJ (p' 1) < prJ (p' 3))
  , ("速さの山：いらいらは 4 個以上、ほかは 1 個ずつ", peaks14 (p' 3) >= 4 && and [ peaks14 (p' k) == 1 | k <- [0, 1, 2] ])
  , ("時間が半分のとき、軽いは半分より先、重いは半分より手前", half 1 > 0.7 && half 0 < 0.35 && near (half 2) 0.5 1e-6) ]
  where
    ps = [ profile k 0.75 | k <- [0 .. 3] ]
    p' k = at' ps k (Prof U.empty U.empty 0 0)
    half k = ix (prS (p' k)) (nT `div` 2)
    w = pathOf 0
    spots = [ (i, onPath w (progAt p (i2d i / 60))) | p <- ps, i <- [0 .. 60 :: Int] ]
    away j (a, b) = hypot (ix (paX w) j - a) (ix (paY w) j - b)
    dev = maxOf [ minOf [ away j q | j <- [0 .. nPath] ] | (_, q) <- spots ]
    ends = maxOf [ away nPath q | (60, q) <- spots ]

-- ==================================================
-- ここから下は「印象の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（釉薬：灰白の地、鉄の茶色の文字、青磁とコバルト）
type Vec = U.Vector Double                    -- 数の列

type P2 = (Double, Double)                    -- 平面の点（負荷量なら、軸 1 と軸 2 の目もり）

type RGB = (Float, Float, Float)

paperC :: RGB
paperC = (238, 234, 224)                      -- 背景（灰白の釉薬）

sheetC :: RGB
sheetC = (249, 246, 239)                      -- うすい板

ruleC :: RGB
ruleC = (208, 200, 185)                       -- けい線

inkC :: RGB
inkC = (58, 42, 34)                           -- 文字（濃い鉄の茶色）

dimC :: RGB
dimC = (112, 97, 85)                          -- うすい文字

celadonC :: RGB
celadonC = (92, 142, 124)                     -- 青磁

cobaltC :: RGB
cobaltC = (40, 82, 150)                       -- コバルト

ironC :: RGB
ironC = (166, 88, 48)                         -- 鉄の茶色

okC :: RGB
okC = (46, 118, 86)

badC :: RGB
badC = (190, 40, 40)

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

-- JavaScript の Math.round（.5 は大きいほうへ）
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

sq :: Double -> Double
sq v = v * v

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

secs :: Float -> Double                       -- 1 フレームの長さ（長すぎるときは 0.05 秒で切る）
secs dt = clampv (realToFrac dt) 0 0.05

onOff :: Bool -> String
onOff b = if b then "on" else "off"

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
  [ sheetBox (gx g) (gy g) (gw g) (gh g)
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

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env ps = Translate (negate (envW env) / 2) (envH env / 2) (Scale 1 (-1) (Pictures (Color (col paperC) (rectTL 0 0 (envW env) (envH env)) : ps)))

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

sheetBox :: Float -> Float -> Float -> Float -> Picture -- うすい板（四角）
sheetBox x y w h = Pictures [Color (colA 26 (120, 104, 70)) (rectTL (x + 3) (y + 4) w h), Color (col sheetC) (rectTL x y w h), Color (col ruleC) (frameTL 1 x y w h)]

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
drawSelfTest env rs = txtR 14 (if all snd rs then okC else badC) (envW env - 32) (envH env - 16) (selfTestLine rs)

-- ---- 図形の道具
-- 角の丸い長方形（左上 (x, y)、角の半径 r）
rrect :: Float -> Float -> Float -> Float -> Float -> Picture
rrect x y w h r = if w <= 0 || h <= 0 then Blank else Polygon (rrPts x y w h r)

rrPts :: Float -> Float -> Float -> Float -> Float -> [Point]
rrPts x y w h r0 = concat [ corner cx cy a | (cx, cy, a) <- [(x + w - r, y + r, -90), (x + w - r, y + h - r, 0), (x + r, y + h - r, 90), (x + r, y + r, 180)] ]
  where
    r = max 0 (min r0 (min w h / 2))
    n = if r > 7 then 5 else 3 :: Int
    corner cx cy a = [ (cx + r * cos t, cy + r * sin t) | k <- [0 .. n], let t = (a + 90 * i2f k / i2f n) * pi / 180 ]

rrLine :: Float -> Float -> Float -> Float -> Float -> Float -> Picture   -- 角の丸い枠（太さ wt）
rrLine wt x y w h r = let ps = rrPts x y w h r in polyline wt (ps ++ take 1 ps)
