-- ============================================
-- 11 カップのかたち ─ 高さ・口の広さ・底の細さ・ふくらみ・取っ手の 5 つの数から輪郭を作る。
-- 5 つの数 → 3 つの印象（ほっこり・上品・どっしり）は、この教材で決めた模型。
-- 目標の印象を決めると、「印象のずれ」がいちばん小さくなる向きへ、5 つの数を少しずつ動かす（勾配降下法）。
-- 1〜5 数をえらぶ　← → その数を変える　T 目標の印象　スペース もう一度変形　A 自動　R 最初から　S 画面を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl')
import Data.Maybe (fromMaybe)
import qualified Data.Vector as V
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

pars :: [(String, Double, Double)]            -- 5 つの数：名前、最小、最大（cm。底の細さは口に対する比）
pars = [("height", 5.5, 13), ("mouth r", 3, 5.4), ("base", 0.4, 1), ("bulge", -0.12, 0.4), ("handle", 1.6, 4.4)]

imNames :: [String]                           -- ほっこり・上品・どっしり
imNames = ["cosy", "elegant", "weighty"]

-- ★ 模型の係数：印象 = 一次の項（まん中からの差 −1〜1）+ 「取っ手とふくらみの組み合わせ」
weightsI :: [[Double]]
weightsI = [[-0.5, 0.35, 0.1, 1.1, 0.25], [0.75, -0.35, -0.85, -0.2, -0.3], [-0.3, 0.8, 0.85, 0.3, 0.2]]

crossI :: [Double]
crossI = [0.25, -0.15, 0.1]

goals :: [(String, [Double], Lab)]            -- 目標の印象と、釉薬の色
goals =
  [ ("cosy (hokkori), like a yunomi", [1.3, -0.6, 0.6], safeLch 80 16 168), ("slim and elegant", [-0.6, 1.5, -1.1], safeLch 90 4 90)
  , ("weighty (dosshiri) and large", [0.2, -0.6, 1.6], safeLch 46 34 48), ("cosy, yet elegant", [0.8, 0.7, -0.4], safeLch 40 36 278) ]

nGoal :: Int
nGoal = length goals

goalOf :: Int -> [Double]
goalOf i = let (_, g, _) = at' goals i ("", [], Lab 0 0 0) in g

data World = World { wX :: ![Double], wPath :: !(V.Vector [Double]), wPt, wClock :: !Double, wGoal, wSel :: !Int, wAuto :: !Bool }

start11 :: World
start11 = go (World [0, 0, 0, 0, 0] V.empty 0 0 0 3 True)

go :: World -> World                          -- いまの形から、目標へ変形しなおす
go w = w { wPath = V.fromList (descend (wX w) (goalOf (wGoal w))), wPt = 0, wClock = 0 }

data Cup = Cup { cH, cR, cB, cU, cD :: !Double }   -- 高さ・口の半径・底の細さ・ふくらみ・取っ手 [cm]

real :: [Double] -> Cup                       -- −1〜1 → cm
real x = case zipWith (\(_, a, b) v -> (a + b) / 2 + v * (b - a) / 2) pars x of
  [h, r, b, u, d] -> Cup h r b u d
  _ -> Cup 9 4 0.7 0.1 3

radius :: Cup -> Double -> Double             -- 高さ t（0 底〜1 口）での半径
radius p t = cR p * (cB p + (1 - cB p) * t + cU p * 4 * t * (1 - t))

volume :: Cup -> Double                       -- 容積 = π∫r² dz を手で積分した式（1 cm³ = 1 mL。厚みは無視）
volume p = pi * cH p * (a * a + a * d + d * d / 3 + 2 * g * (a / 6 + d / 12) + g * g / 30)
  where a = cR p * cB p
        d = cR p * (1 - cB p)
        g = 4 * cR p * cU p

impr :: [Double] -> [Double]
impr x = [ sum' (zipWith (*) ws x) + c * at' x 3 0 * at' x 4 0 | (ws, c) <- zip weightsI crossI ]

gapTo :: [Double] -> [Double] -> Double       -- 目標とのずれ
gapTo g x = sqrt (sum' (zipWith (\a b -> sq (a - b)) (impr x) g))

-- 勾配降下：ずれ² の勾配の向きに動く。ずれが減らなければ歩幅を半分にする。はみ出したら範囲に戻す
descend :: [Double] -> [Double] -> [[Double]]
descend x0 g = x0 : loop (0 :: Int) x0 0.3
  where
    loop it x h
      | it >= 90 = []
      | otherwise = case try (0 :: Int) h of
          Nothing -> []
          Just (y, h') -> y : (if gapTo g y < 0.01 then [] else loop (it + 1) y h')
      where
        e = zipWith (-) (impr x) g
        (x3, x4) = (at' x 3 0, at' x 4 0)
        gr = [ sum' [ 2 * ek * (at' ws i 0 + (if i == 3 then c * x4 else if i == 4 then c * x3 else 0)) | (ek, ws, c) <- zip3 e weightsI crossI ] | i <- [0 .. 4] ]
        now = gapTo g x
        try t s | t >= 25 = Nothing
                | gapTo g y < now = Just (y, s * 1.2)
                | otherwise = try (t + 1) (s / 2)
          where y = forceList (zipWith (\q d -> clampv (q - s * d) (-1) 1) x gr)

-- cx = 中心、by = 底、s = 1 cm の長さ、nr × nc = 塗り分けの細かさ（gloss にはグラデーションがないので、小さな四角で塗る）
drawCup :: Cup -> Float -> Float -> Float -> Lab -> Bool -> Picture
drawCup p cx by s lab small = Pictures [Color (shade 0.9) handle, Pictures (map row [0 .. nr - 1]), base, rim]
  where
    (nr, nc) = if small then (12, 8) else (30, 28) :: (Int, Int)
    (r0, g0, b0) = labCol lab
    shade m = col (r0 * m, g0 * m, b0 * m)
    rad t = d2f (radius p t) * s
    big = d2f (cR p) * s
    -- 取っ手（3 次のベジエ曲線）
    (y0, y1) = (by - d2f (cH p) * s * 0.78, by - d2f (cH p) * s * 0.3)
    (xa, xb) = (cx + rad 0.78 - s * 0.15, cx + rad 0.3 - s * 0.15)
    dd = d2f (cD p) * s * 1.15
    hw = s * (if small then 0.5 else 0.62)
    hs = [ (bz xa (xa + dd) (xb + dd) xb u, bz y0 (y0 - s * 0.4) (y1 + s * 0.5) y1 u) | k <- [0 .. 20 :: Int], let u = i2f k / 20 ]
    bz a b c d u = let v = 1 - u in v * v * v * a + 3 * v * v * u * b + 3 * v * u * u * c + u * u * u * d
    handle = Pictures (thickPath hw hs : [ circleAt x y hw | (x, y) <- hs ])
    -- 横の位置 → 明るさ（左から 0.8、1.08、0.96、0.66）
    edge k = big * 1.2 * (2 * i2f k / i2f nc - 1)
    tone k | u < 0.3 = lerpF 0.8 1.08 (u / 0.3)
           | u < 0.62 = lerpF 1.08 0.96 ((u - 0.3) / 0.32)
           | otherwise = lerpF 0.96 0.66 ((u - 0.62) / 0.38)
      where u = (i2f k + 0.5) / i2f nc
    cols rMx = [ k | k <- [0 .. nc - 1], edge (k + 1) > -rMx, edge k < rMx ]
    row i = Pictures [ Color (shade (tone k)) (Polygon [(cx + cut ra (edge k), ya), (cx + cut ra (edge (k + 1) + lap), ya), (cx + cut rb (edge (k + 1) + lap), yb - lap), (cx + cut rb (edge k), yb - lap)]) | k <- cols (max ra rb) ]
      where t j = i2f j / i2f nr
            (ra, rb) = (rad (f2d (t i)), rad (f2d (t (i + 1))))
            (ya, yb) = (by - d2f (cH p) * s * t i, by - d2f (cH p) * s * t (i + 1))
    cut r = clampF (-r) r
    lap = if small then 0.3 else 0.8          -- すき間が見えないように、少し重ねる
    -- 底の丸み
    rB = rad 0
    base = Pictures [ Color (shade (tone k)) (Polygon ((cx + a, by) : (cx + b, by) : [ (cx + x, by + 0.3 * rB * 2 * q * (1 - q)) | j <- [3, 2, 1, 0 :: Int], let { x = a + (b - a) * i2f j / 3; q = (x + rB) / (2 * rB) } ])) | k <- cols rB, let { a = cut rB (edge k); b = cut rB (edge (k + 1) + lap) }, b - a > 0.01 ]
    ty = by - d2f (cH p) * s
    rim = Pictures [Color (col (f r0, f g0, f b0)) (ellP cx ty (2 * big) (big * 0.42)), Color (shade 0.62) (ellP cx (ty + s * 0.06) (1.86 * big) (big * 0.34))]
      where f v = min 255 (v * 1.12 + 10)

main :: IO ()
main = runSketch (sketch "106-11 The form of a cup" start11)
  { skBack  = col paperC
  , skStart = \_ -> printSelfTest selfTest >> pure start11
  , skStep  = \_ dt w -> pure (step dt w)
  , skDraw  = draw
  , skEvent = event }

lastPt :: World -> Double
lastPt w = i2d (V.length (wPath w) - 1)

step :: Float -> World -> World
step dt w0
  | wAuto w1 && wClock w1 > 7 = go w1 { wGoal = (wGoal w1 + 1) `mod` nGoal }
  | otherwise = w1
  where
    w = w0 { wClock = wClock w0 + secs dt }
    w1 | wPt w < lastPt w = w { wPt = pt', wX = forceList (zipWith (\a b -> a + (b - a) * (pt' - i2d i)) (pathAt i) (pathAt (min (V.length (wPath w) - 1) (i + 1)))) }
       | otherwise = w
    pt' = min (lastPt w) (wPt w + secs dt * max 8 (i2d (V.length (wPath w)) / 4))
    i = floorI pt'
    pathAt k = fromMaybe (wX w) (wPath w V.!? k)

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "The form of a cup: 5 numbers make the outline, then move to a goal"
      ("1-5: choose a number (" ++ parName (wSel w) ++ ")   LEFT/RIGHT: change it   T: goal   SPACE: move again   A: auto " ++ onOff (wAuto w) ++ "   R: restart   S: save")
  , Color (col (246, 243, 235)) (rrect 40 100 w0 (by - 100) 10), Color (col (226, 220, 206)) (rectTL 40 (by - 8) w0 60)
  , Color (colA 90 (150, 138, 120)) (ellP (40 + w0 * 0.46) (by + 6) (d2f (cR p) * 2.3 * s) 26)
  , drawCup p (40 + w0 * 0.45) by s lab False
  , txt 14 inkC 48 (by + 78) ("height " ++ fmtN (cH p) 1 ++ " cm   mouth " ++ fmtN (2 * cR p) 1 ++ " cm   about " ++ fmtN (volume p) 0 ++ " mL")
  -- 左下：変形のとちゅう
  , Pictures [ drawCup (real q) (40 + sw * (i2f i + 0.42)) (envH env - 54) (min (sw / 14) 6.4) lab True | i <- [0 .. 6 :: Int], Just q <- [wPath w V.!? jsRound (i2d i / 6 * lastPt w)] ]
  , txt 14 dimC 48 (envH env - 22) ("first shape  ->  here after " ++ fmtN (lastPt w) 0 ++ " steps")
  -- 右上：印象と目標
  , txt 17 ironC x0 118 ("goal: " ++ gname)
  , Pictures [ Pictures [ txt 15 inkC x0 (y + 5) nm, Color (col ruleC) (rrect (x0 + 90) (y - 3) (wd - 150) 6 3), Color (col dimC) (rectTL (at0 0 - 1) (y - 8) 2 16), Color (col celadonC) (circleAt (at0 v) y 17), Color (col ironC) (ringAt (at0 gv) y 24 2.5), txtR 15 inkC (x0 + wd) (y + 5) (fmtN v 2) ]
             | (k, (nm, v, gv)) <- zip [0 :: Int ..] (zip3 imNames (impr (wX w)) g), let y = 160 + 46 * i2f k ]
  , txt 14 dimC (x0 + 90) 296 "dot: now   ring: goal"
  -- 右中：5 つの数
  , Pictures [ Pictures [ txt 14 (if on then inkC else dimC) x0 (y + 5) (show (i + 1) ++ " " ++ nm), Color (col ruleC) (rrect (x0 + 100) (y - 2) (wd - 160) 5 2), Color (col (if on then ironC else cobaltC)) (circleAt (x0 + 100 + (wd - 160) * d2f ((v + 1) / 2)) y 14), txtR 14 inkC (x0 + wd) (y + 5) (fmtN q (if i == 2 || i == 3 then 2 else 1)) ]
             | (i, ((nm, _, _), v, q)) <- zip [0 ..] (zip3 pars (wX w) [cH p, cR p, cB p, cU p, cD p]), let { y = 332 + 32 * i2f i; on = i == wSel w } ]
  -- 右下：ずれの減り方
  , plotAxes gr "distance from the goal" "steps" (filter (<= gx1 gr) [0, 10, 20, 40, 60, 80]) [0, 1, 2, 3]
  , curveXY gr cobaltC 2.5 [ (i2d i, gapTo g q) | (i, q) <- zip [0 :: Int ..] (V.toList (wPath w)) ]
  , dotAt gr (col ironC) 13 (wPt w) (gapTo g (wX w))
  , txt 14 inkC x0 (envH env - 40) ("distance now " ++ fmtN (gapTo g (wX w)) 2 ++ ". More than one shape can get there")
  , txt 14 dimC x0 (envH env - 18) "impression formulas: our own model"
  , drawSelfTest env selfTest ]
  where
    (gname, g, lab) = at' goals (wGoal w) ("", [0, 0, 0], Lab 50 0 0)
    parName i = let (n, _, _) = at' pars i ("", 0, 0) in n
    p = real (wX w)
    w0 = envW env * 0.42
    by = envH env * 0.66
    s = min ((by - 130) / 13.5) (w0 / 17)
    sw = w0 / 7
    x0 = 40 + w0 + 70
    wd = envW env - x0 - 46
    at0 t = x0 + 90 + (wd - 150) * d2f (clampv (0.5 + t / 5) 0 1)
    gr = G (x0 + 40) 522 (wd - 50) (envH env - 526 - 102) 0 (max 10 (lastPt w)) 0 3

event :: Env -> Event -> World -> IO World
event env ev w
  | Just _ <- clickOf env ev = pure next
  | otherwise = case keyOf ev of
      Just (KC c) | c `elem` "12345" -> pure w { wSel = fromEnum c - fromEnum '1' }
      Just KL -> pure (nudge (-0.1))
      Just KR -> pure (nudge 0.1)
      Just (KC 't') -> pure next
      Just (KC ' ') -> pure (go man)
      Just (KC 'a') -> pure w { wAuto = not (wAuto w), wClock = 0 }
      Just (KC 'r') -> pure start11
      Just (KC 's') -> saveSvg "product_form" env (draw env w) >> pure w
      _ -> pure w
  where
    man = w { wAuto = False }
    next = go man { wGoal = (wGoal w + 1) `mod` nGoal }
    nudge d = let x = forceList [ if i == wSel w then clampv (v + d) (-1) 1 else v | (i, v) <- zip [0 ..] (wX w) ] in man { wX = x, wPath = V.singleton x, wPt = 0 }

-- ---------- やってみよう ----------
-- 1. ← → でふくらみを変えて、印象のどれが動くか見よう。容積はどう変わる？
-- 2. ちがう形から スペース を押すと、同じ目標でもちがう形に着く。なぜ？（数は 5 つ、印象は 3 つ）
-- 3. 目標まで届かない（ずれが 0 にならない）のは、どんなとき？　5 つの数の「範囲」を見よう
-- 4. ★ weightsI に「持ちやすさ」の行を足すとしたら、どの数をどう効かせる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("40 通りの出発点で、目標とのずれは 1 歩ごとに必ず減る", and [ length o >= 2 && and (zipWith (>) ds (drop 1 ds)) | (g, o) <- runs, let ds = map (gapTo g) o ])
  , ("5 つの数は、いつも決めた範囲の中", all (all (all (\t -> t >= -1 && t <= 1)) . snd) runs)
  , ("着いたときのずれは、平均で出発のときの 1/5 以下", arrive < far / 5 && far / 40 > 1)
  , ("容積の式が、2000 枚の円板の足し算と合う", length cups == 20 && and [ abs (sum' [ pi * sq (radius p ((i2d i + 0.5) / 2000)) * (cH p / 2000) | i <- [0 .. 1999 :: Int] ] / volume p - 1) <= 1e-5 | p <- cups ])
  , ("まっすぐな筒なら、容積は π·半径²·高さ", near (volume (Cup 10 4 1 0 2)) (pi * 160) 1e-9)
  , ("出発点がちがうと、同じ目標にちがう形でたどり着く", gapTo g3 a < 0.05 && gapTo g3 b < 0.05 && sqrt (sum' (zipWith (\u v -> sq (u - v)) a b)) > 0.3)
  , ("どの形も、すべての高さで半径が正", and [ radius (real [1, -1, x, y, z]) (i2d i / 50) >= 0.8 | x <- [-1, 1], y <- [-1, 1], z <- [-1, 1], i <- [0 .. 50 :: Int] ]) ]
  where
    five = mapR (const ((\u -> 2 * u - 1) <$> rnd)) [1 .. 5 :: Int]
    (starts, shapes) = withSeed 1100 ((,) <$> mapR (const five) [1 .. 40 :: Int] <*> mapR (const five) [1 .. 20 :: Int])
    runs = [ (g, descend s g) | (k, s) <- zip [0 ..] starts, let g = goalOf (k `mod` 4) ]
    far = sum' [ gapTo g (headOr [] o) | (g, o) <- runs ]
    arrive = sum' [ gapTo g (lastOr [] o) | (g, o) <- runs ]
    cups = map real shapes
    g3 = goalOf 3
    a = lastOr [] (descend [0.8, 0.8, 0.8, -0.8, 0.8] g3)
    b = lastOr [] (descend [-0.8, -0.8, -0.8, 0.8, -0.8] g3)

-- ==================================================
-- ここから下は「印象の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（釉薬：灰白の地、鉄の茶色の文字、青磁とコバルト）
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

f2d :: Float -> Double
f2d = realToFrac

i2d :: Int -> Double
i2d = fromIntegral

i2f :: Int -> Float
i2f = fromIntegral

floorI :: Double -> Int
floorI v = floor (clampv v (-1e15) 1e15)

-- JavaScript の Math.round（.5 は大きいほうへ）
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

sq :: Double -> Double
sq v = v * v

sum' :: [Double] -> Double                    -- 前から順に足す
sum' = foldl' (+) 0

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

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

secs :: Float -> Double                       -- 1 フレームの長さ（長すぎるときは 0.05 秒で切る）
secs dt = clampv (realToFrac dt) 0 0.05

onOff :: Bool -> String
onOff b = if b then "on" else "off"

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

mapR :: (a -> R b) -> [a] -> R [b]            -- 前から順に引いて、結果を集める
mapR f = go []
  where go acc xs = case xs of
          [] -> pure (reverse acc)
          (x : rest) -> f x >>= \y -> y `seq` go (y : acc) rest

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

curveXY :: G -> RGB -> Float -> [P2] -> Picture         -- (横の値, たての値) の列を折れ線に
curveXY g c sw ps = Color (col c) (polyline sw [ (gX g x, gY g y) | (x, y) <- ps, isFin y ])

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

ringAt :: Float -> Float -> Float -> Float -> Picture   -- 直径 d、太さ wt の輪
ringAt x y d wt = Translate x y (ring (max 0 d / 2) wt)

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

-- ---- 色の計算：sRGB（0〜1）↔ XYZ（D65）↔ CIELAB。画面で出せない色は切りつめず、そのまま返す（inGamut で調べる）
data Lab = Lab { lL, lA, lB :: !Double } deriving Eq   -- 明るさ L*、赤み a*、黄み b*

type D3 = (Double, Double, Double)

data M3 = M3 !D3 !D3 !D3                      -- 3 × 3 の行列（行が 3 つ）

mul3 :: M3 -> D3 -> D3
mul3 (M3 r s t) v = (d3 r v, d3 s v, d3 t v)
  where d3 (a, b, c) (x, y, z) = a * x + b * y + c * z

rgb2xyz, xyz2rgb :: M3
rgb2xyz = M3 (0.4124564, 0.3575761, 0.1804375) (0.2126729, 0.7151522, 0.072175) (0.0193339, 0.119192, 0.9503041)
xyz2rgb = M3 (q (e * i - f * h), q (c * h - b * i), q (b * f - c * e)) (q (f * g - d * i), q (a * i - c * g), q (c * d - a * f)) (q (d * h - e * g), q (b * g - a * h), q (a * e - b * d))
  where                                       -- 逆行列（余因子 ÷ 行列式）
    M3 (a, b, c) (d, e, f) (g, h, i) = rgb2xyz
    q v = v / (a * (e * i - f * h) - b * (d * i - f * g) + c * (d * h - e * g))

xyzW :: D3                                    -- 白 (1, 1, 1) の XYZ
xyzW = mul3 rgb2xyz (1, 1, 1)

toLin, fromLin :: Double -> Double
toLin v = if v <= 0.04045 then v / 12.92 else ((v + 0.055) / 1.055) ** 2.4
fromLin v = if v <= 0.0031308 then 12.92 * v else 1.055 * v ** (1 / 2.4) - 0.055

labToRgb :: Lab -> D3                         -- Lab → (r, g, b)。0〜1 の外なら、画面で出せない色
labToRgb (Lab l a b) = (fromLin r, fromLin g, fromLin e)
  where
    fy = (l + 16) / 116
    (xw, yw, zw) = xyzW
    k f = if f > 6 / 29 then f * f * f else (116 * f - 16) / (24389 / 27)
    (r, g, e) = mul3 xyz2rgb (k (fy + a / 500) * xw, k fy * yw, k (fy - b / 200) * zw)

inGamut :: Lab -> Bool                        -- 画面で出せる色か
inGamut q = ok r && ok g && ok b
  where { (r, g, b) = labToRgb q; ok v = v >= -1e-6 && v <= 1 + 1e-6 }

lchLab :: Double -> Double -> Double -> Lab   -- 明るさ・あざやかさ・色あい → Lab
lchLab l c h = Lab l (c * cos (h * pi / 180)) (c * sin (h * pi / 180))

-- 出せない色なら、明るさと色あいはそのままで、あざやかさだけを下げる（二分法）
safeLch :: Double -> Double -> Double -> Lab
safeLch l c h
  | inGamut (lchLab l c h) = lchLab l c h
  | otherwise = go (24 :: Int) 0 c
  where go k lo hi | k == 0 = lchLab l lo h
                   | inGamut (lchLab l m h) = go (k - 1) m hi
                   | otherwise = go (k - 1) lo m
          where m = (lo + hi) / 2

labCol :: Lab -> RGB                          -- 塗る色（0〜255）
labCol q = let (r, g, b) = labToRgb q in (f r, f g, f b)
  where f v = d2f (255 * clampv v 0 1)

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

ellP :: Float -> Float -> Float -> Float -> Picture     -- 塗っただ円（中心と、横・たての直径）
ellP cx cy dx dy = Polygon [ (cx + dx / 2 * cos t, cy + dy / 2 * sin t) | k <- [0 .. 31 :: Int], let t = 2 * pi * i2f k / 32 ]
