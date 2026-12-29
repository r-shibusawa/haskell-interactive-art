-- ============================================
-- 09 形・色・素材のどれが効くか（数量化 I 類）─ 「丸い」「淡い」「ガラス」のような種類（カテゴリ）を 0/1 の列にして重回帰し、種類ごとの点数を出す。
-- 点数は、項目（形・色・素材）の中で「全体に足す定数」だけ決まらない。そこで、項目ごとに平均 0 にそろえてから読む（個数で重みをつけた平均）。
-- レンジ = 項目の中の最大 − 最小。大きい項目ほど、評価を大きく動かしている。カップの組み合わせがかたよっていると、種類ごとの単純な平均ではまちがえる。
-- 1〜3 評価のことば　B 基準の種類を変える　U かたよった 8 個にする　クリック カップを外す・もどす　A 自動　R 最初から　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl')
import Data.Maybe (fromMaybe, mapMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

items :: [(String, [Int])]                    -- 項目と、その中の種類（カテゴリ）の番号
items = [("form", [0, 1, 2]), ("color", [3, 4]), ("material", [5, 6])]

catName :: Int -> String
catName c = at' ["round", "straight", "angular", "pale", "deep", "clay", "glass"] c "?"

plants :: [(String, Vec)]                     -- ★ 植えた答え：種類ごとの点数（この教材で決めた模型）
plants =
  [ ("atatakai (warm)", U.fromList [0.7, 0.1, -0.8, 0.15, -0.15, 0.55, -0.55])
  , ("hanayaka (showy)", U.fromList [0.3, -0.6, 0.3, -0.75, 0.75, -0.1, 0.1])
  , ("te-ni-toritai (want to hold)", U.fromList [0.35, 0, -0.35, 0.05, -0.05, -0.6, 0.6]) ]

plantOf :: Int -> (String, Vec)
plantOf k = at' plants k ("?", U.replicate 7 0)

catsOf :: Int -> [Int]                        -- カップの種類の番号（形・色・素材）
catsOf o = let Cup f c m = cupOf o in [f, 3 + c, 5 + m]

meanRate :: Vec -> Double -> Int -> Vec       -- 30 人の平均の評価（12 個ぶん）
meanRate p sd seed = U.generate 12 (\o -> let t = sum' [ ix p c | c <- catsOf o ] in sum' [ (t + sd * gaussAt (seedOf seed) (30 * o + r)) / 30 | r <- [0 .. 29] ])

data Quant = Quant
  { qOs :: [Int], qRaw, qCen, qCnt, qPlain, qPred :: !Vec   -- 使ったカップ、生の係数、そろえた点数、個数、単純な平均、予測
  , qRange :: [Double], qMean, qR2 :: !Double }

-- 数量化 I 類。base[項目]：0/1 の列から外す「基準」の種類（項目の中の何番目か）
quant1 :: Vec -> [Bool] -> [Int] -> Maybe Quant
quant1 y use base = fmap make (lsFit (V.fromList [ U.fromList (1 : [ if c `elem` catsOf o then 1 else 0 | c <- cols ]) | o <- os ]) ys)
  where
    os = [ o | (o, True) <- zip [0 ..] use ]
    n = i2d (length os)
    ys = U.fromList [ ix y o | o <- os ]
    cols = [ c | ((_, cs), b) <- zip items base, (k, c) <- zip [0 ..] cs, k /= b `mod` length cs ]
    cnt = U.generate 7 (\c -> i2d (length [ () | o <- os, c `elem` catsOf o ]))
    make f = Quant os raw cen cnt plain (fPred f) [ maxOf (map (ix cen) cs) - minOf (map (ix cen) cs) | (_, cs) <- items ] my (1 - fSse f / max 1e-12 (varV ys * n))
      where
        raw = U.replicate 7 0 U.// [ (c, ix (fB f) (k + 1)) | (k, c) <- zip [0 ..] cols ]
        cen = recentre raw cnt n
        my = meanV ys
        plain = U.generate 7 (\c -> sum' [ ix y o | o <- os, c `elem` catsOf o ] / max 1 (ix cnt c) - my)

recentre :: Vec -> Vec -> Double -> Vec       -- 項目ごとの中心化（個数で重みをつけた平均を 0 に）
recentre p cnt n = U.concat [ U.fromList [ ix p c - m | c <- cs ] | (_, cs) <- items, let m = sum' [ ix p c * ix cnt c | c <- cs ] / n ]

skewSet :: [Bool]                             -- 丸いガラスと、角ばった土ものがない（形と素材がからむ）
skewSet = [ o `notElem` [1, 3, 8, 10 :: Int] | o <- [0 .. 11] ]

full :: [Bool]
full = replicate 12 True

data World = World { wWhat, wBase :: !Int, wUse :: [Bool], wSol :: !Quant, wShown :: !Vec, wClock :: !Double, wAuto, wMsg :: !Bool }

rates :: V.Vector Vec                         -- 3 つのことばの評価
rates = V.fromList [ meanRate (snd p) 0.9 (900 + k) | (k, p) <- zip [0 ..] plants ]

rateOf :: World -> Vec
rateOf w = fromMaybe U.empty (rates V.!? wWhat w)

start09 :: World
start09 = w { wShown = qCen (wSol w) }
  where w = fst (solve (World 0 0 full (Quant [] z z z z U.empty [] 0 0) z 0 True False))
        z = U.replicate 7 0

solve :: World -> (World, Bool)               -- 解けなければ、もとのまま
solve w = case quant1 (rateOf w) (wUse w) (replicate 3 (wBase w)) of
  Just q -> (w { wSol = q }, True)
  Nothing -> (w, False)

main :: IO ()
main = runSketch (sketch "105-09 Quantification I" start09)
  { skBack  = col paperC
  , skStart = \_ -> printSelfTest selfTest >> pure start09
  , skStep  = \_ dt w -> pure (step (secs dt) w)
  , skDraw  = draw
  , skEvent = event }

step :: Double -> World -> World
step dt w0 = w { wShown = U.zipWith (\v c -> v + (c - v) * follow 5 dt) (wShown w) (qCen (wSol w)) }
  where
    w1 = w0 { wClock = wClock w0 + dt }
    w | wAuto w1 && wClock w1 > 5 = fst (solve (next w1 { wClock = 0, wBase = (wBase w1 + 1) `mod` 6 }))
      | otherwise = w1
    next v | odd (wBase v) = v
           | otherwise = let k = (wWhat v + 1) `mod` 3 in v { wWhat = k, wUse = if k == 0 then flipUse (wUse v) else wUse v }

flipUse :: [Bool] -> [Bool]
flipUse u = if and u then skewSet else full

shelf :: Env -> Box
shelf env = (40, 130, 330, envH env - 210)

shelfAt :: Env -> Int -> (Float, Float)       -- 棚の上の、カップ o の場所
shelfAt env o = (x + (i2f (c * 2 + m) + 0.5) * w / 4, y + (i2f f + 0.5) * h / 3)
  where (x, y, w, h) = shelf env
        Cup f c m = cupOf o

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Which matters: form, color or material? (quantification I)"
      ("1-3: word (" ++ fst (plantOf (wWhat w)) ++ ")   B: change the reference   U: unbalanced set of 8 " ++ onOff (not (and (wUse w))) ++ "   click: remove / put back a cup   A: auto " ++ onOff (wAuto w) ++ "   R: restart   S: save")
  , drawShelf env w
  , drawScores w 430 150 (envW env - 830) (envH env - 260)
  , drawRight env w (envW env - 350) 150 310
  , footNote env "Synthetic ratings: mean of 30 people for 12 cups. The category scores are our own model"
  , drawSelfTest env selfTest ]

drawShelf :: Env -> World -> Picture
drawShelf env w = Pictures
  [ txt 14 inkC x (y - 12) "rating (mean of 30 people)"
  , sheetBox x y wd h
  , Color (col ruleC) (Pictures [ lineW 3 (x + 10, y + i * h / 3 - 6) (x + wd - 10, y + i * h / 3 - 6) | i <- [1, 2] ])
  , Pictures [ one o on | (o, on) <- zip [0 ..] (wUse w) ] ]
  where
    (x, y, wd, h) = shelf env
    one o on = Pictures (drawCupA (if on then 1 else 0.16) o (px - 3) (py - 18) 62 : if on
        then [txtC 15 c px (py + 38) (fmtN v 2), Color (col c) (rectTL (min px (px + e)) (py + 45) (abs e) 5)]
        else [txtC 14 dimC px (py + 38) "removed"])
      where
        (px, py) = shelfAt env o
        v = ix (rateOf w) o
        c = if v > 0 then plumC else mossC
        e = d2f (clampv v (-1.6) 1.6) * 20

drawScores :: World -> Float -> Float -> Float -> Float -> Picture
drawScores w x y wd h = Pictures
  [ txt 14 inkC x (y - 20) "category scores (mean 0 in each item)"
  , Pictures (zipWith item tops items)
  , legSq plumC x (yEnd + 14) "score"
  , Pictures [Color (col inkC) (rectTL (x + 110) (yEnd + 1) 3 15), txt 14 inkC (x + 120) (yEnd + 14) "planted"]
  , Pictures [Color (col ochreC) (ringAt (x + 226) (yEnd + 9) 12 2.4), txt 14 ochreC (x + 238) (yEnd + 14) "plain average"]
  , para x (yEnd + 42) wd dimC (if and (wUse w) then "Every combination appears equally often, so the plain average gives the same answer. Try U"
      else "In an unbalanced set the plain average misses the planted answer by up to " ++ fmtN (gap (qPlain q)) 2 ++ ". Scores solved together: " ++ fmtN (gap (qCen q)) 2) ]
  where
    q = wSol w
    p = recentre (snd (plantOf (wWhat w))) (qCnt q) (i2d (length (qOs q)))
    gap v = U.maximum (U.zipWith (\a b -> abs (a - b)) v p)
    half = (wd - 230) / 2
    zx = x + 180 + half
    u = half / 1.15
    st = min 46 ((h - 90) / 7)
    hOf cs = i2f (length cs) * st + 14
    tops = scanl (\a (_, cs) -> a + hOf cs + 12) y items
    yEnd = lastOr y tops
    item yy (n, cs) = Pictures
      [ sheetBox x yy wd (hOf cs)
      , txt 14 inkC (x + 10) (yy + hOf cs / 2 + 6) n
      , Color (col ruleC) (Line [(zx, yy + 4), (zx, yy + hOf cs - 4)])
      , Pictures [ row c (yy + 7 + (i2f k + 0.5) * st) | (k, c) <- zip [0 :: Int ..] cs ] ]
    row c cy = Pictures
      [ txtR 14 inkC (x + 180) (cy + 5) (catName c)
      , Color (col (if v > 0 then plumC else mossC)) (rectTL (min zx (zx + v * u)) (cy - st * 0.3) (abs (v * u)) (st * 0.6))
      , Color (col inkC) (lineW 3 (zx + a, cy - st * 0.4) (zx + a, cy + st * 0.4))
      , Color (col ochreC) (ringAt (zx + d2f (clampv (ix (qPlain q) c) (-1.1) 1.1) * u) cy 13 2.4)
      , txtR 14 dimC (x + wd - 6) (cy + 5) (fmtN (ix (qCen q) c) 2) ]
      where v = d2f (ix (wShown w) c)
            a = d2f (ix p c) * u

drawRight :: Env -> World -> Float -> Float -> Float -> Picture
drawRight env w x y wd = Pictures
  [ txt 14 inkC x (y - 20) "range of each item (max - min)"
  , Pictures [ Pictures [txt 14 inkC x (cy + 5) n, Color (col ochreC) (rectTL (x + 92) (cy - 11) (d2f (r / 1.7) * (wd - 150)) 22), txtR 14 inkC (x + wd) (cy + 5) (fmtN r 2)]
             | (i, (n, _), r) <- zip3 [0 ..] items (qRange q), let cy = y + 12 + i * 32 ]
  , txt 14 inkC x y2 "raw coefficients (reference = 0)"
  , Pictures [ Pictures [txt 14 (if isB then badC else dimC) cx cy (catName c), txt 14 (if isB then badC else inkC) cx (cy + 17) (if isB then "ref" else fmtN (ix (qRaw q) c) 2)]
             | (i, (_, cs)) <- zip [0 ..] items, (k, c) <- zip [0 ..] cs, let cx = x + k * 105, let cy = y2 + 24 + i * 40, let isB = ix (qRaw q) c == 0 ]
  , txt 14 dimC x (y2 + 146) "B changes these, but not the"
  , txt 14 dimC x (y2 + 164) "scores and predictions"
  , plotAxes g ("prediction (up)  R^2 = " ++ fmtN (qR2 q) 2) "rating" [-1, 0, 1] [-1, 0, 1]
  , Color (col ruleC) (lineW 1.5 (gX g (-1.9), gY g (-1.9)) (gX g 1.9, gY g 1.9))
  , Pictures [ drawCup o (gX g (ix (rateOf w) o)) (gY g (ix (qPred q) i)) 28 | (i, o) <- zip [0 ..] (qOs q) ]
  , if wMsg w then txtR 14 badC (x + wd) (envH env - 40) "Remove more, and the scores are undecided" else Blank ]
  where
    q = wSol w
    y2 = y + 126
    g = G (x + 24) (y2 + 200) (wd - 24) (max 110 (envH env - y2 - 200 - 96)) (-1.9) 1.9 (-1.9) 1.9

event :: Env -> Event -> World -> IO World
event env ev w
  | Just m <- clickOf env ev, inBox m (shelf env) = pure (toggle (snd (foldl' (\(bd, b) o -> let d = dist2 m (shelfAt env o) in if d < bd then (d, o) else (bd, b)) (1e9, 0) [0 .. 11])))
  | otherwise = case keyOf ev of
      Just (KC c) | c `elem` "123" -> pure (hand w { wWhat = fromEnum c - fromEnum '1' })
      Just (KC 'b') -> pure (hand w { wBase = (wBase w + 1) `mod` 6 })
      Just (KC 'u') -> pure (hand w { wUse = flipUse (wUse w), wMsg = False })
      Just (KC 'a') -> pure w { wAuto = not (wAuto w), wClock = 0 }
      Just (KC 'r') -> pure start09
      Just (KC 's') -> saveSvg "quantification1" env (draw env w) >> pure w
      _ -> pure w
  where
    hand v = fst (solve v { wAuto = False })
    toggle b = if length (filter id use) >= 6 && ok then w1 else w { wAuto = False, wMsg = True }
      where use = [ if o == b then not u else u | (o, u) <- zip [0 ..] (wUse w) ]
            (w1, ok) = solve w { wUse = use, wAuto = False, wMsg = False }

-- ---------- やってみよう ----------
-- 1. 1・2・3 で評価のことばを変えると、いちばん効く項目はどう変わる？
-- 2. B を何回か押そう。生の係数は変わるのに、点数・レンジ・予測が変わらないのはなぜ？
-- 3. U でかたよらせると、○（単純な平均）はどの項目でずれる？ 色ではずれないのはなぜ？
-- 4. ★ plants の数字を変えて、「色だけが効くことば」を作ろう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("基準の種類を変えても、予測は同じ（1e-9 以内）", length sols == 3 && all (\s -> same (qPred s) (qPred s0)) sols && U.length (qPred s0) == 8)
  , ("……そろえた点数とレンジも同じ。でも生の係数はちがう", all (\s -> same (qCen s) (qCen s0) && and (zipWith (\a b -> near a b 1e-9) (qRange s) (qRange s0))) sols && U.or (U.zipWith (\a b -> abs (a - b) > 0.1) (qRaw s1) (qRaw s0)))
  , ("誤差がなければ、かたよった 8 個からでも植えた点数がそのまま戻る", same (qCen e0) p0 && near (qR2 e0) 1 1e-9)
  , ("30 人の平均からの点数は、植えた値と 0.25 以内（最大のずれ " ++ fmtN er 2 ++ "）", er < 0.25 && er > 0)
  , ("組み合わせがそろっていれば、単純な平均と同じ点数", same (qCen f) (qPlain f))
  , ("かたよっていると、誤差がなくても単純な平均は " ++ fmtN g 2 ++ " ずれる", g > 0.15)
  , ("項目ごとの点数の（個数の重みつき）平均は 0、予測の平均は評価の平均", all (\(_, cs) -> near (sum' [ ix (qCen s0) c * ix (qCnt s0) c | c <- cs ]) 0 1e-9) items && near (meanV (qPred s0)) (qMean s0) 1e-9) ]
  where
    p1 = snd (plantOf 0)
    y = meanRate p1 0.9 900
    sols = mapMaybe (quant1 y skewSet) [[0, 0, 0], [1, 1, 1], [2, 0, 1]]
    none = Quant [] U.empty U.empty U.empty U.empty U.empty [] 0 0
    s0 = at' sols 0 none
    s1 = at' sols 1 none
    same a b = U.length a == U.length b && U.and (U.zipWith (\p q -> near p q 1e-9) a b)
    e0 = fromMaybe none (quant1 (meanRate p1 0 1) skewSet [0, 0, 0])
    p0 = recentre p1 (qCnt e0) 8
    worst a b = maxOf (U.toList (U.zipWith (\p q -> abs (p - q)) a b))
    er = maxOf [ let s = fromMaybe none (quant1 (meanRate p 0.9 (900 + k)) full [0, 0, 0]) in worst (qCen s) (recentre p (qCnt s) 12) | (k, (_, p)) <- zip [0 ..] plants ]
    f = fromMaybe none (quant1 y full [0, 0, 0])
    g = worst (qPlain e0) p0

-- ==================================================
-- ここから下は「感性データの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（植物標本：生成りの台紙、深い苔の緑、黄土、梅紫）
type Vec = U.Vector Double                    -- 数の列

type Mat = V.Vector Vec                       -- 数の表（行のならび）

type RGB = (Float, Float, Float)

paperC :: RGB
paperC = (246, 240, 224)                      -- 台紙

sheetC :: RGB
sheetC = (253, 250, 241)                      -- 標本カード

ruleC :: RGB
ruleC = (208, 198, 172)                       -- けい線

inkC :: RGB
inkC = (40, 48, 38)                           -- 文字

dimC :: RGB
dimC = (104, 106, 88)                         -- うすい文字

mossC :: RGB
mossC = (58, 94, 62)

ochreC :: RGB
ochreC = (190, 128, 34)

plumC :: RGB
plumC = (128, 54, 94)

badC :: RGB
badC = (196, 50, 40)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

mixCol :: RGB -> RGB -> Double -> RGB         -- a から b へ t だけ混ぜる
mixCol (a, b, c) (x, y, z) t = (m a x, m b y, m c z)
  where m p q = p + (q - p) * d2f t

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

sum' :: [Double] -> Double                    -- 前から順に足す
sum' = foldl' (+) 0

meanV :: Vec -> Double
meanV v = if U.null v then 0 else U.sum v / i2d (U.length v)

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

ixM :: Mat -> Int -> Int -> Double            -- 表の i 行 j 列
ixM m i j = maybe 0 (`ix` j) (m V.!? i)

mat :: Int -> Int -> (Int -> Int -> Double) -> Mat   -- nr 行 nc 列の表をつくる
mat nr nc f = V.generate nr (\i -> U.generate nc (f i))

colM :: Mat -> Int -> Vec                     -- 表の j 列目
colM m j = U.convert (V.map (`ix` j) m)

near :: Double -> Double -> Double -> Bool    -- a と b の差が tol 以内
near a b tol = isFin a && abs (a - b) <= tol

lastOr :: a -> [a] -> a
lastOr d xs = if null xs then d else last xs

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

-- 目標へ近づく割合（1 秒あたり k の速さ。フレームの長さによらない）
follow :: Double -> Double -> Double
follow k dt = 1 - exp (negate dt * k)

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

-- 状態 s から k 番目の標準正規乱数（ボックス–ミュラー法。1 つに一様乱数を 2 つ使う）
gaussAt :: Word32 -> Int -> Double
gaussAt s k = sqrt (-2 * log (1 - uniAt s (2 * k))) * cos (2 * pi * uniAt s (2 * k + 1))

-- ---- 統計の小さな道具
varV :: Vec -> Double                         -- 分散（個数で割る）
varV a = let m = meanV a in if U.null a then 0 else U.foldl' (\s v -> s + (v - m) * (v - m)) 0 a / i2d (U.length a)

dotV :: Vec -> Vec -> Double
dotV a b = U.foldl' (+) 0 (U.zipWith (*) a b)

-- ---- 線形代数の小さな道具
-- 連立 1 次方程式 A x = b（ピボットつきのガウスの消去法）。解けないときは Nothing
solveLin :: Mat -> Vec -> Maybe Vec
solveLin a b = fmap back (down 0 (V.zipWith U.snoc a (U.convert b)))
  where
    n = U.length b
    down c m
      | c >= n = Just m
      | abs (ixM m p c) < 1e-10 = Nothing
      | otherwise = down (c + 1) (V.imap (\i r -> if i <= c then r else clear r) m')
      where
        p = foldl' (\k i -> if abs (ixM m i c) > abs (ixM m k c) then i else k) c [c + 1 .. n - 1]
        m' = m V.// [(c, m V.! p), (p, m V.! c)]
        top = m' V.! c
        clear r = let f = ix r c / ix top c in if f == 0 then r else U.imap (\j v -> if j < c then v else v - f * U.unsafeIndex top j) r
    back m = foldl' (\x i -> x U.// [(i, foldl' (\s j -> s - ixM m i j * ix x j) (ixM m i n) [i + 1 .. n - 1] / ixM m i i)]) (U.replicate n 0) [n - 1, n - 2 .. 0]

data Fit = Fit { fB, fPred, fRes :: !Vec, fSse :: !Double }   -- 係数、予測、残差、残差の 2 乗和

-- 最小二乗法：正規方程式 XᵀX b = Xᵀy
lsFit :: Mat -> Vec -> Maybe Fit
lsFit x y = fmap make (solveLin a c)
  where
    p = maybe 0 U.length (x V.!? 0)
    cs = V.generate p (colM x)
    a = mat p p (\i j -> dotV (cs V.! i) (cs V.! j))
    c = U.generate p (\i -> dotV (cs V.! i) y)
    make b = let pr = U.convert (V.map (\r -> dotV r b) x)
                 rs = U.zipWith (-) y pr
             in Fit b pr rs (dotV rs rs)

-- ---- 合成の評価データ：12 個のカップ × 10 組のことば × 30 人（この教材で決めた模型。人についての事実ではない）
data Cup = Cup { cForm, cColr, cMat :: !Int } deriving Eq   -- 形 0 丸い・1 まっすぐ・2 角ばった、色 0 淡い・1 深い、素材 0 土もの・1 ガラス

cupOf :: Int -> Cup                           -- カップの番号 0〜11 → 形・色・素材
cupOf o = Cup (o `div` 4) ((o `div` 2) `mod` 2) (o `mod` 2)

-- ---- カップの絵（gloss にはグラデーションがないので、細いたての帯を並べて丸みを出す）
drawCup :: Int -> Float -> Float -> Float -> Picture   -- カップ o を、中心 (x, y)、高さ s で
drawCup o x y s = Translate x y (Scale s s (fromMaybe Blank (cupPics V.!? (2 * o + (if s < 36 then 0 else 1)))))

drawCupA :: Double -> Int -> Float -> Float -> Float -> Picture   -- すけたカップ（濃さ al）
drawCupA al o x y s = if al >= 1 then drawCup o x y s else Translate x y (Scale s s (cupShape (d2f al) (s >= 36) (cupOf o)))

cupPics :: V.Vector Picture                   -- 12 個 ×（小さい絵・大きい絵）。1 度だけ作って使い回す
cupPics = V.fromList [ cupShape 1 big (cupOf o) | o <- [0 .. 11], big <- [False, True] ]

cupShape :: Float -> Bool -> Cup -> Picture   -- 高さ 1 のカップ
cupShape al big (Cup form colr mt) = Pictures ([ rgba (80, 66, 40) 0.16 (ellP 0.04 (bot + 0.02) (bw + 0.14) 0.05), handle, body ] ++ [ shine | big ] ++ [rim])
  where
    rgba c a p = Color (colA (255 * a * al) c) p
    white = (255, 255, 255)
    b = if colr == 0 then (219, 178, 104) else (122, 52, 90)
    lite = mixCol b (255, 250, 235) 0.42
    dark = mixCol b (30, 22, 26) 0.38
    tw = at' [0.44, 0.33, 0.45] form 0.4
    bw = at' [0.2, 0.31, 0.27] form 0.3
    top = -0.36
    bot = 0.42
    rh = if form == 2 then 0.07 else 0.085
    strokeU w ps = Pictures (zipWith (thickLine w) ps (drop 1 ps))
    -- 取っ手（角ばったカップには、ない）
    handle = case form of
      0 -> hCol (strokeU 0.075 [ (0.42 + 0.15 * cos t * cos 0.2 - 0.17 * sin t * sin 0.2, -0.08 + 0.15 * cos t * sin 0.2 + 0.17 * sin t * cos 0.2) | k <- [0 .. 14 :: Int], let t = -1.9 + 4.1 * i2f k / 14 ])
      1 -> hCol (strokeU 0.045 [(tw - 0.01, -0.22), (tw + 0.17, -0.18), (tw + 0.13, 0.18), (tw - 0.02, 0.2)])
      _ -> Blank
    hCol = if mt == 1 then rgba (mixCol b white 0.35) 0.75 else rgba (mixCol b dark 0.35) 1
    -- 胴の輪郭（どの形も、へこみのない多角形）
    outline = case form of
      0 -> let side = [ (bez3 (-tw) (-tw - 0.02) (-bw - 0.13) (-bw) u, bez3 top 0.12 (bot - 0.02) bot u) | k <- [0 .. 10 :: Int], let u = i2f k / 10 ]
           in side ++ reverse [ (negate u, v) | (u, v) <- side ]
      1 -> [(-tw, top)] ++ [ (bw * (2 * u - 1), bot + 0.1 * u * (1 - u)) | k <- [0 .. 8 :: Int], let u = i2f k / 8 ] ++ [(tw, top)]
      _ -> [(-tw, top), (-bw, bot), (-bw * 0.45, bot + 0.035), (bw * 0.45, bot + 0.035), (bw, bot), (tw, top)]
    bez3 p0 p1 p2 p3 u = let w = 1 - u in w * w * w * p0 + 3 * w * w * u * p1 + 3 * w * u * u * p2 + u * u * u * p3
    clipBand x0 x1 = clipHalf (\(u, _) -> u - x0) . clipHalf (\(u, _) -> x1 - u)
    shades = if big then 14 else 5 :: Int
    body
      | mt == 0 = Pictures ([ rgba (clayAt ((i2d k + 0.5) / i2d shades)) 1 (Polygon (clipBand (xs k) (if al < 1 then xs (k + 1) else tw + 1) outline)) | k <- [0 .. shades - 1] ] ++ facets ++ [ Pictures (speckles ++ [glaze]) | big ])
      | otherwise = Pictures (rgba b 0.38 (Polygon outline) : [ rgba b a (Polygon (clipBand x0 x1 outline)) | (x0, x1, a) <- [(-1, -tw * 0.86, 0.34), (-1, -tw * 0.7, 0.2), (tw * 0.6, 1, 0.16), (tw * 0.78, 1, 0.26), (tw * 0.9, 1, 0.3)] ] ++ facets)
    xs k = -tw + 2 * tw * i2f k / i2f shades
    clayAt u                                  -- 土もの：左のふちから、明るい所、もとの色、暗い右へ
      | u < 0.3 = mixCol (mixCol b dark 0.35) lite (u / 0.3)
      | u < 0.62 = mixCol lite b ((u - 0.3) / 0.32)
      | otherwise = mixCol b dark ((u - 0.62) / 0.38)
    facets
      | form /= 2 = []
      | otherwise = [ rgba c 0.2 (Polygon [(k * tw, top), (k * tw * 0.45, top), (k * bw * 0.45, bot + 0.035), (k * bw, bot)]) | (k, c) <- [(-1, white), (1, (30, 15, 25))] ]
    speckles = [ rgba dark 0.5 (rectTL u v 0.014 0.012) | i <- [0 .. 25 :: Int], let u = -0.44 + 0.88 * fract (i2f i * 0.618034), let v = top + 0.06 + 0.7 * fract (i2f i * 0.754877), abs u < tw - (tw - bw) * ((v - top) / (bot - top)) - 0.02 ]
    glaze = rgba (mixCol lite white 0.3) 0.55 (Polygon (clipHalf (\(_, v) -> top + 0.11 - v) outline))
    shine = if mt == 1 then rgba white 0.7 (Polygon [(-tw * 0.72, top + 0.1), (-tw * 0.55, top + 0.1), (-bw * 0.62, bot - 0.1), (-bw * 0.8, bot - 0.1)]) else Blank
    ring' = if form == 2 then [(-tw, top), (-tw * 0.45, top - rh), (tw * 0.45, top - rh), (tw, top), (tw * 0.45, top + rh), (-tw * 0.45, top + rh)] else ellPts 0 top tw rh
    rim = Pictures [ (if mt == 1 then rgba (mixCol b white 0.6) 0.55 else rgba (mixCol b (20, 14, 16) 0.55) 1) (Polygon ring')
                   , (if mt == 1 then rgba (mixCol b white 0.25) 1 else rgba lite 1) (strokeU 0.022 (ring' ++ take 1 ring')) ]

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
ellPts cx cy rx ry = [ (cx + rx * cos t, cy + ry * sin t) | k <- [0 .. 23 :: Int], let t = 2 * pi * i2f k / 24 ]

ellP :: Float -> Float -> Float -> Float -> Picture     -- 塗ったただ円
ellP cx cy rx ry = Polygon (ellPts cx cy rx ry)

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

-- ---- 名札の置き場所をさがす道具（重なりがいちばん小さい所へ。乱数なし）
type Box = (Float, Float, Float, Float)       -- 左上 (x, y)、幅、高さ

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

footNote :: Env -> String -> Picture
footNote env = txt 14 dimC 32 (envH env - 16)

legSq, legLn, legDot :: RGB -> Float -> Float -> String -> Picture   -- 凡例：四角・線・丸のしるしと名前
legSq c x y s = Pictures [Color (col c) (rectTL x (y - 11) 11 11), txt 14 c (x + 17) y s]
legLn c x y s = Pictures [Color (col c) (rectTL x (y - 7) 16 3), txt 14 c (x + 22) y s]
legDot c x y s = Pictures [Color (col c) (circleAt (x + 5) (y - 5) 11), txt 14 c (x + 17) y s]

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

sheetBox :: Float -> Float -> Float -> Float -> Picture -- 標本カード（うすい影と、紙の色の四角）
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
drawSelfTest env rs = txtR 14 (if all snd rs then mossC else badC) (envW env - 32) (envH env - 16) (selfTestLine rs)
