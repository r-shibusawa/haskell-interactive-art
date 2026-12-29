-- ============================================
-- 06 対称らしさ ─ 模様を鏡に映して、もとの模様とどれだけ合うかを相関係数ではかる。
--   対称らしさ = マスの値と、鏡に映した相手のマスの値の相関（ぴったり同じなら 1、でたらめならほぼ 0）
-- 右半分のマスを、割合 q だけ乱数に置きかえて「わざと崩す」と、左右の対称らしさは平均して 1 − q になる。
-- 1 左右対称　2 上下も左右も　3 半回転　4 でたらめ　← → 崩す割合　N 新しい模様　A 自動　R 最初から　S 画面を保存（SVG）
-- （「少し崩したほうが好き」というグループ B は、この教材で決めた模型）
-- ============================================
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl')
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

nC, nLev :: Int                               -- 24 × 24 マス、値は 0〜4
nC = 24
nLev = 5

kindNames, axisNames :: [String]
kindNames = ["left-right mirror", "both mirrors", "half turn", "random"]
axisNames = ["left-right", "up-down", "diagonal \\", "diagonal /", "half turn"]

peaks :: [Double]                             -- ★ 模型：グループ A・B がいちばん好む「崩す割合」
peaks = [0, 0.18]

data World = World { wKind, wSeed :: !Int, wQ, wClock :: !Double, wAuto :: !Bool, wBase, wCells :: !Vec, wHist :: [P2] }

start06 :: World
start06 = rebuild (World 0 1 0 0 True U.empty U.empty [])

rebuild :: World -> World
rebuild w = w { wBase = base, wCells = breakPat base (wQ w) (wSeed w), wHist = forceList [ (q, scoreOf (breakPat base q (wSeed w)) 0) | i <- [0 .. 20 :: Int], let q = i2d i / 20 ] }
  where base = makePat (wKind w) (wSeed w)

mate :: Int -> Int -> Int -> (Int, Int)       -- 動かし方 k での、相手のマス
mate k i j = case k of
  0 -> (n - i, j)
  1 -> (i, n - j)
  2 -> (j, i)
  3 -> (n - j, n - i)
  _ -> (n - i, n - j)
  where n = nC - 1

level :: Word32 -> Int -> Double              -- 状態 s から k 番目の乱数を 0〜4 の整数に
level s k = i2d (min (nLev - 1) (floorI (uniAt s k * i2d nLev)))

makePat :: Int -> Int -> Vec                  -- 値はどのマスも同じ分布の乱数。対称な型では、相手のマスに写す
makePat kind seed = U.generate (nC * nC) (\p -> let (j, i) = p `divMod` nC; (x, y) = from i j in level s (y * nC + x))
  where
    s = seedOf (600 + seed)
    from i j = case kind of
      0 -> (min i (nC - 1 - i), j)
      1 -> (min i (nC - 1 - i), min j (nC - 1 - j))
      2 | i >= nC `div` 2 -> (nC - 1 - i, nC - 1 - j)
      _ -> (i, j)

-- 右半分のマスを、確率 q で新しい乱数に。同じ種なら、q を増やすと崩れるマスが増えていく
breakPat :: Vec -> Double -> Int -> Vec
breakPat p q seed = U.imap one p
  where
    s = seedOf (6600 + seed)
    h = nC `div` 2
    one k v = let (j, i) = k `divMod` nC; t = 2 * (j * h + i - h) in if i >= h && uniAt s t < q then level s (t + 1) else v

scoreOf :: Vec -> Int -> Double               -- 動かして重ねたときの相関係数
scoreOf p k = corrOf p (U.generate (nC * nC) (\t -> let { (j, i) = t `divMod` nC; (a, b) = mate k i j } in ix p (b * nC + a)))

scores :: Vec -> [Double]
scores p = map (scoreOf p) [0 .. 4]

like :: Double -> Int -> Double               -- 模型：好みは山の場所からはなれるほど下がる
like q g = 6 - 9 * d * d / (0.5 + abs d)
  where d = q - at' peaks g 0

main :: IO ()
main = runSketch (sketch "106-06 Symmetry" start06)
  { skBack  = col paperC
  , skStart = \_ -> printSelfTest selfTest >> pure start06
  , skStep  = \_ dt w -> pure (step dt w)
  , skDraw  = draw
  , skEvent = event }

step :: Float -> World -> World
step dt w
  | not (wAuto w) = w
  | t > 2 * pi / 0.6 = rebuild w { wClock = 0, wKind = (wKind w + 1) `mod` 3, wSeed = wSeed w + 1, wQ = 0 }
  | q /= wQ w = w { wClock = t, wQ = q, wCells = breakPat (wBase w) q (wSeed w) }
  | otherwise = w { wClock = t }
  where t = wClock w + secs dt
        q = i2d (jsRound (50 * (0.35 - 0.35 * cos (t * 0.6)))) / 50

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Symmetry: how well does a pattern match its mirror image?"
      ("1-4: type (" ++ at' kindNames (wKind w) "" ++ ")   LEFT/RIGHT: broken share " ++ fmtN (wQ w * 100) 0 ++ " %   N: new pattern   A: auto " ++ onOff (wAuto w) ++ "   R: restart   S: save")
  , Color (col sheetC) (rrect (x0 - 8) (y0 - 8) (s + 16) (s + 16) 10)
  , Pictures [ cellPic (x0 + (i2f i + 0.5) * c) (y0 + (i2f j + 0.5) * c) (round v :: Int) | (k, v) <- zip [0 ..] (U.toList (wCells w)), v > 0, let (j, i) = k `divMod` nC ]
  , Color (col inkC) (dashLine 1 (x0 + s / 2, y0 - 8) (x0 + s / 2, y0 + s + 8))
  , txt 14 dimC x0 (y0 + s + 34) ("only the right half is broken (" ++ show changed ++ " cells changed)")
  -- 右上：5 つの動かし方で合わせてみた値
  , txt 15 inkC gx1 118 "match after moving (correlation)"
  , Pictures [ Pictures [ txt 14 (if hot then ironC else inkC) gx1 y nm, Color (col ruleC) (rrect bx (y - 12) bw 14 7), Color (col (if hot then ironC else celadonC)) (rectTL (min z (z + d2f v * bw * 0.8)) (y - 12) (max 2 (abs (d2f v) * bw * 0.8)) 14)
                        , Color (col dimC) (Line [(z, y - 15), (z, y + 5)]), txtR 15 inkC (gx1 + wd) y (fmtN v 2) ]
             | (k, nm, v) <- zip3 [0 ..] axisNames sc, let { y = 150 + 32 * i2f k; bx = gx1 + 112; bw = wd - 172; z = bx + bw * 0.2; hot = k == argMax sc && v > 0.3 } ]
  -- 右中：崩す割合と、左右の対称らしさ
  , plotAxes g "left-right symmetry" "" [] [0, 0.5, 1]
  , if wKind w < 2 then Pictures [Color (col dimC) (dashLine 1.5 (gX g 0, gY g 1) (gX g 1, gY g 0)), txtR 14 dimC (gX g 0.98) (gY g 0.8) "1 - q on average"] else Blank
  , curveXY g cobaltC 2.5 (wHist w), dotAt g (col ironC) 13 (wQ w) (headOr 0 sc)
  , plotAxes e "liking (model)" "broken share q" [0, 0.25, 0.5, 0.75, 1] [1, 4, 7]
  , Pictures [ Pictures [drawCurve e cc 2.5 50 (`like` k), dotAt e (col cc) 10 (at' peaks k 0) 6, Color (col cc) (thickLine 3 (gx1 + wd - 310, y - 5) (gx1 + wd - 292, y - 5)), txt 14 inkC (gx1 + wd - 284) y nm]
             | (k, cc, nm) <- [(0, celadonC, "group A: exact is best"), (1, amberC, "group B: slightly broken")], let y = gy e + 20 + 20 * i2f k ]
  , Color (col ironC) (polyline 1.5 [(gX e (wQ w), gy e), (gX e (wQ w), gy e + gh e)])
  , txt 14 dimC gx1 (envH env - 36) "The groups' tastes are our own model"
  , drawSelfTest env selfTest ]
  where
    s = min (envH env - 190) (envW env * 0.46)
    (x0, y0) = (46, 104)
    c = s / i2f nC
    sc = scores (wCells w)
    changed = U.length (U.filter id (U.zipWith (/=) (wCells w) (wBase w)))
    gx1 = x0 + s + 60
    wd = envW env - gx1 - 40
    h2 = (envH env - 520) / 2 + 30
    g = G (gx1 + 40) 342 (wd - 50) h2 0 1 (-0.2) 1.05
    e = G (gx1 + 40) (gy g + gh g + 44) (wd - 50) h2 0 1 1 7
    cellPic x y v = case v of
      1 -> Color (col (150, 184, 168)) (circleAt x y (c * 0.42))
      2 -> Color (col celadonC) (rectTL (x - c / 2) (y - c / 2) c c)
      3 -> Color (col cobaltC) (circleAt x y (c * 0.92))
      _ -> Color (col ironC) (Polygon [(x, y - c / 2), (x + c / 2, y), (x, y + c / 2), (x - c / 2, y)])

event :: Env -> Event -> World -> IO World
event env ev w
  | Just _ <- clickOf env ev = pure (rebuild man { wSeed = wSeed w + 1 })
  | otherwise = case keyOf ev of
      Just (KC c) | c `elem` "1234" -> pure (rebuild man { wKind = fromEnum c - fromEnum '1' })
      Just KL -> pure (rebuild man { wQ = max 0 (i2d (jsRound (wQ w * 50 - 1)) / 50) })
      Just KR -> pure (rebuild man { wQ = min 1 (i2d (jsRound (wQ w * 50 + 1)) / 50) })
      Just (KC 'n') -> pure (rebuild w { wSeed = wSeed w + 1 })
      Just (KC 'a') | wAuto w -> pure man
                    | otherwise -> pure (rebuild w { wAuto = True, wClock = 0, wQ = 0, wKind = if wKind w > 2 then 0 else wKind w, wSeed = if wKind w > 2 then wSeed w + 1 else wSeed w })
      Just (KC 'r') -> pure start06
      Just (KC 's') -> saveSvg "symmetry" env (draw env w) >> pure w
      _ -> pure w
  where man = w { wAuto = False }

-- ---------- やってみよう ----------
-- 1. 左右対称の模様を少しずつ崩そう。何 % くらいで「崩れている」と気づく？　数ではどれだけ下がっている？
-- 2. 3（半回転）は、左右の鏡ではほぼ 0 なのに、でたらめには見えない？　どの動かし方で合う？
-- 3. 4（でたらめ）で N を何度か押そう。ぴったり 0 にならないのはなぜ？
-- 4. ★ peaks を変えて、自分の好みに近い山の場所をさがそう。理由をことばにできる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("左右対称の模様は、左右の対称らしさが 1。ほかの向きは 0.3 未満", near (at' a 0 0) 1 1e-12 && all (\v -> abs v < 0.3) (drop 1 a))
  , ("上下も左右も対称なら、半回転でも必ず 1 になる", all (\k -> near (at' b k 0) 1 1e-12) [0, 1, 4])
  , ("半回転の模様は、半回転だけが 1 で、左右の鏡では 0.3 未満", near (at' c 4 0) 1 1e-12 && abs (at' c 0 0) < 0.3)
  , ("でたらめな模様 40 枚：平均は 0 ± 0.05、どれも ±0.3 の中", abs (meanOf r) < 0.05 && all (\v -> abs v < 0.3) r && varOf r > 1e-5)
  , ("割合 q だけ崩すと、対称らしさは平均で 1 − q（q = 0.2、0.5、0.8）", and [ abs (meanOf [ scoreOf (breakPat (makePat 0 s) q s) 0 | s <- [1 .. 40] ] - (1 - q)) < 0.04 | q <- [0.2, 0.5, 0.8] ])
  , ("明るさを 2 倍にして 3 を足しても、対称らしさは変わらない", and (zipWith (\u v -> near u v 1e-9) (scores p) (scores (U.map (\t -> 2 * t + 3) p))))
  , ("好みの模型の山は、植えた場所にある", and [ near (i2d (argMax [ like (i2d i / 100) g | i <- [0 .. 100 :: Int] ]) / 100) v 0.011 | (g, v) <- zip [0 ..] peaks ]) ]
  where
    a = scores (makePat 0 1)
    b = scores (makePat 1 1)
    c = scores (makePat 2 1)
    r = [ scoreOf (makePat 3 s) 0 | s <- [1 .. 40] ]
    p = makePat 3 9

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

amberC :: RGB
amberC = (196, 148, 62)                       -- 飴色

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

sum' :: [Double] -> Double                    -- 前から順に足す
sum' = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sum' xs / i2d (length xs)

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

-- ---- 統計の小さな道具
varV :: Vec -> Double                         -- 分散（個数で割る）
varV a = let m = meanV a in if U.null a then 0 else U.foldl' (\s v -> s + (v - m) * (v - m)) 0 a / i2d (U.length a)

varOf :: [Double] -> Double
varOf = varV . U.fromList

corrOf :: Vec -> Vec -> Double                -- 相関係数（−1〜1）
corrOf a b = if saa > 0 && sbb > 0 then dotV x y / sqrt (saa * sbb) else 0
  where
    x = U.map (subtract (meanV a)) a
    y = U.map (subtract (meanV b)) b
    saa = dotV x x
    sbb = dotV y y

dotV :: Vec -> Vec -> Double
dotV a b = U.foldl' (+) 0 (U.zipWith (*) a b)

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

drawCurve :: G -> RGB -> Float -> Int -> (Double -> Double) -> Picture   -- 関数のグラフ（n 個に区切る）
drawCurve g c sw n f = curveXY g c sw [ (q, f q) | i <- [0 .. n], let q = gx0 g + ((gx1 g - gx0 g) * i2d i) / i2d n ]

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

dashLine :: Float -> (Float, Float) -> (Float, Float) -> Picture  -- 点線（線 5、すき間 5）
dashLine wt (x1, y1) (x2, y2) = Pictures [ lineW wt (p s) (p (min l (s + 5))) | l > 0, s <- takeWhile (< l) (iterate (+ 10) 0) ]
  where
    l = dist2 (x1, y1) (x2, y2)
    p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)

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

-- ---- いちばん大きいものの番号（同点なら小さい番号）
argMax :: [Double] -> Int
argMax xs = case zip [0 ..] xs of
  [] -> 0
  (p : ps) -> fst (foldl' (\a b -> if snd b > snd a then b else a) p ps)
