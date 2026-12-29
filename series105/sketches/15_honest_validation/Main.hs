-- ============================================
-- 15 その予測は本物か ─ 20 人 × 12 個 = 240 件の評価を 6 つに分け、5 つで学び、残り 1 つを予測する（交差検証）。分け方で、答えの意味が変わる。
--   件ごとに分ける：同じカップ・同じ人が、学習とテストの両方に入る → 「そのカップの評判」を覚えているだけでも当たる
--   人ごと → 知らない人に当たるか　カップごと → 知らないカップに当たるか　両方 → 知らない人の、知らないカップに当たるか
-- 予測の方法は k 近傍法（似たカップ・似た人の評価を 7 件集めて平均）。決定係数 R²：1 = 完全、0 = 全体の平均を答えるのと同じ、マイナス = それより悪い。
-- 1〜4 分け方　W 合成の世界（特徴が効く／特徴は無関係／すべてでたらめ）　スペース 別のデータ　A 自動　R 最初から　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', intercalate)
import Data.Maybe (fromMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

nR, nFold :: Int                              -- 人数、分ける数
nR = 20
nFold = 6

knn :: Int                                    -- ★ 平均する近い評価の数
knn = 7

ways :: [(String, String)]
ways = [("by rating", "people and cups on both sides"), ("by person", "works for new people?"), ("by cup", "works for new cups?"), ("both", "new people with new cups")]

worlds :: [(String, [Double])]                -- [形・色・素材の効き目, そのカップだけの評判, その人のくせ, 1 件ごとのゆれ]
worlds = [("features matter", [1, 0.35, 0.7, 0.6]), ("features do not matter", [0, 1, 0.3, 0.6]), ("everything is random", [0, 0, 0, 1])]

worldOf :: Int -> (String, [Double])
worldOf k = at' worlds k ("?", [0, 0, 0, 1])

-- 評価（人 r・カップ o は 12r + o 番目）、人の目印どうしの遠さ（20 × 20）、人・カップ・件の分け方
data Set15 = Set15 { sY, sFar :: !Vec, sR, sO, sC :: !(U.Vector Int) }

makeSet :: [Double] -> Int -> Set15           -- 合成の評価。人の特徴は 2 つの数（年齢などではなく、ただの目印）
makeSet m seed = withSeed seed (
  mapR (\_ -> rnd >>= \a -> rnd >>= \b -> randn >>= \c -> pure (a, b, at' m 2 0 * c)) [1 .. nR] >>= \ps ->
  randnV 12 >>= \own -> randnV (nR * 12) >>= \e ->
  shuffled nR >>= \pr -> shuffled 12 >>= \po -> shuffled (nR * 12) >>= \pc ->
    let v = V.fromList ps
        rate i = let { (r, o) = i `quotRem` 12; Cup f c k = cupOf o; (_, _, bias) = v V.! r }
                 in at' m 0 0 * (0.9 * (1 - i2d f) + 0.5 * (1 - 2 * i2d c) + 0.6 * (1 - 2 * i2d k)) + at' m 1 0 * ix own o + bias + at' m 3 0 * ix e i
        far = U.fromList [ 3 * hypot (a - c) (b - d) | (a, b, _) <- ps, (c, d, _) <- ps ]
        folds = U.fromList . map (`mod` nFold)
    in pure (Set15 (U.generate (nR * 12) rate) far (folds pr) (folds po) (folds pc)))

foldsOf :: Int -> Int
foldsOf way = if way == 3 then nFold * nFold else nFold

-- i 件目がテストになる回
testFold :: Set15 -> Int -> Int -> Int
testFold s way i = case way of
  0 -> sC s U.! i
  1 -> sR s U.! r
  2 -> sO s U.! o
  _ -> sO s U.! o * nFold + sR s U.! r
  where (r, o) = i `quotRem` 12

-- k 回目のとき、i 件目は：2 テスト、1 学習、0 使わない（「両方」では、同じ人も同じカップも学習から外す）
roleOf :: Set15 -> Int -> Int -> Int -> Int
roleOf s way k i
  | way /= 3 = if testFold s way i == k then 2 else 1
  | a && b = 2
  | a || b = 0
  | otherwise = 1
  where (r, o) = i `quotRem` 12
        a = sR s U.! r == k `mod` nFold
        b = sO s U.! o == k `div` nFold

cupGap :: Vec                                 -- カップの特徴（形・色・素材）のちがう数（12 × 12）
cupGap = U.fromList [ i2d (length (filter id [cForm a /= cForm b, cColr a /= cColr b, cMat a /= cMat b])) | p <- [0 .. 11], q <- [0 .. 11], let a = cupOf p, let b = cupOf q ]

data Cv = Cv { cvP :: !Vec, cvR2 :: !Double } -- 予測と、決定係数

crossVal :: Set15 -> Int -> Cv                -- どの件も、その件がテストになる回の学習データだけから予測する
crossVal s way = Cv p (1 - U.foldl' (+) 0 (U.zipWith (\a b -> sq (a - b)) (sY s) p) / (varV (sY s) * i2d n))
  where
    n = U.length (sY s)
    trains = V.generate (foldsOf way) (\k -> U.filter (\i -> roleOf s way k i == 1) (U.enumFromN 0 n))
    p = U.generate n (\i -> nearest i (trains V.! testFold s way i))
    -- 近い順に knn 件までのリスト（同じ遠さなら先に来たほう）。遠さ = カップの特徴のちがう数 + 人の目印の遠さ
    nearest i tr = meanOf (map snd (fst (U.foldl' (add i) ([], 1 / 0) tr)))
    add i (l, worst) j
      | d >= worst = (l, worst)
      | otherwise = let !l' = take knn (insert' d (sY s U.! j) l) in (l', if length l' < knn then 1 / 0 else fst (lastOr (0, 0) l'))
      where { (r, o) = i `quotRem` 12; (q, c) = j `quotRem` 12; !d = (cupGap U.! (o * 12 + c)) + (sFar s U.! (r * nR + q)) }
    insert' d v l = case l of
      (a : rest) | fst a <= d -> a : insert' d v rest
      _ -> (d, v) : l

data World = World { wWay, wWld, wSeed :: !Int, wSet :: !Set15, wRes :: [Cv], wClock :: !Double, wAuto :: !Bool }

start15 :: World
start15 = begin (World 0 0 1 (Set15 U.empty U.empty U.empty U.empty U.empty) [] 0 True)

begin :: World -> World
begin w = w { wSet = s, wRes = forceList (map (crossVal s) [0 .. 3]), wClock = 0 }
  where s = makeSet (snd (worldOf (wWld w))) (15000 + wSeed w)

main :: IO ()
main = runSketch (sketch "105-15 Honest validation" start15)
  { skBack  = col paperC
  , skStart = \_ -> printSelfTest selfTest >> pure start15
  , skStep  = \_ dt w -> pure (step (secs dt) w)
  , skDraw  = draw
  , skEvent = event }

tour15 :: Double                              -- 全部の回を見せる秒数
tour15 = 5

step :: Double -> World -> World
step dt w0
  | wAuto w && wClock w > tour15 + 2 = if wWay w >= 3 then begin w { wWay = 0, wWld = (wWld w + 1) `mod` 3, wSeed = wSeed w + 1 } else w { wClock = 0, wWay = wWay w + 1 }
  | otherwise = w
  where w = w0 { wClock = wClock w0 + dt }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Is the prediction real? The wrong split makes it look good"
      ("1-4: how to split (" ++ fst (at' ways (wWay w) ("", "")) ++ ")   W: " ++ fst (worldOf (wWld w)) ++ "   space: other data   A: auto " ++ onOff (wAuto w) ++ "   R: restart   S: save")
  , drawFold w 100 176 c k seen
  , drawScat w (100 + 12 * c + 130) 156 (max 120 (min 330 (envW env - 620 - 12 * c))) k seen
  , drawBars w (envW env - 330) 156 290 seen
  , footNote env "Synthetic ratings. People's features are just numbers (not age or gender). Worlds = our own model"
  , drawSelfTest env selfTest ]
  where
    nf = foldsOf (wWay w)
    k = max 0 (min (nf - 1) (floorI (wClock w / tour15 * i2d nf)))
    seen = wClock w >= tour15
    c = min 27 ((envH env - 270) / i2f nR)

drawFold :: World -> Float -> Float -> Float -> Int -> Bool -> Picture
drawFold w x y c k seen = Pictures
  [ txt 14 inkC (x - 40) (y - 52) ("ratings (" ++ show nR ++ " people down, 12 cups across)")
  , sheetBox (x - 1) (y - 1) (12 * c + 1) (i2f nR * c + 1)
  , heatGrid x y c c nR 12 (\r o -> let q = signCol (ix (sY (wSet w)) (r * 12 + o) / 2.6) in case if seen then 1 else role r o of
      0 -> paperC
      1 -> q
      _ -> mixCol q sheetC 0.75)
  , Pictures [ drawCup o (x + (i2f o + 0.5) * c) (y - 20) (c * 1.05) | o <- [0 .. 11] ]
  , if seen then Blank else Color (col badC) (Pictures [ frameTL 2 (x + i2f o * c + 1) (y + i2f r * c + 1) (c - 3) (c - 3) | r <- [0 .. nR - 1], o <- [0 .. 11], role r o == 2 ])
  , txt 14 (if seen then inkC else badC) (x - 40) b (if seen then "every rating was predicted once" else "round " ++ show (k + 1) ++ " / " ++ show (foldsOf (wWay w)) ++ ": red frame = test, colored = learn")
  , if wWay w == 3 && not seen then txt 14 dimC (x - 40) (b + 20) "blank = same person or same cup, not used" else Blank ]
  where
    role r o = roleOf (wSet w) (wWay w) k (r * 12 + o)
    b = y + i2f nR * c + 24

drawScat :: World -> Float -> Float -> Float -> Int -> Bool -> Picture
drawScat w x y s k seen = Pictures
  [ plotAxes g "prediction (up), true rating (across)" "true rating ->" [-2, 0, 2] [-2, 0, 2]
  , Color (col ruleC) (lineW 1.5 (gX g (-4), gY g (-4)) (gX g 4, gY g 4))
  , Pictures [ dotAt g (colA 130 plumC) 8 a b | (i, (a, b)) <- zip [0 ..] (U.toList (U.zip (sY (wSet w)) (cvP res))), seen || testFold (wSet w) (wWay w) i <= k ]
  , txt 20 (if not seen then dimC else if cvR2 res > 0.1 then mossC else badC) x (y + s + 66) (if seen then "R^2 = " ++ fmtN (cvR2 res) 2 else "predicting...")
  , para x (y + s + 96) (s + 10) inkC (tell w) ]
  where
    g = G x y s s (-4) 4 (-4) 4
    res = at' (wRes w) (wWay w) (Cv U.empty 0)

tell :: World -> String
tell w = case (wWld w, wWay w) of
  (2, _) -> "When every rating is random, no split can predict. R^2 below 0 means: worse than always answering the overall mean"
  (1, k) | k < 2 -> "How liked a cup is has nothing to do with its features here. It still looks predictable, because other ratings of the same cup were learned"
         | otherwise -> "With unknown cups the prediction fails at once. The power to predict from features was never there"
  (_, 0) -> "The split that looks best. It includes what was learned about each person's habit and each cup's popularity"
  (_, 1) -> "Still high, since the cups were seen in learning. An honest number for predicting new people"
  (_, 2) -> "Lower, but above 0: form, color and material do predict the impression of an unknown cup to some degree"
  _ -> "The hardest split. For a new product shown to new customers, this is the number to think with"

drawBars :: World -> Float -> Float -> Float -> Bool -> Picture
drawBars w x y wd seen = Pictures
  [ txt 15 inkC x (y - 10) "R^2 for each split"
  , Pictures (zipWith3 one [0 ..] ways (wRes w))
  , txt 14 dimC x (y + 330) "vertical line = 0"
  , para x (y + 360) wd dimC "First decide which situation you predict, then split in the same way. Splitting by rating is right only for filling blanks of the same people and cups" ]
  where
    zx = x + 90
    k = (wd - 130) / 0.8
    one i (n, s) r = Pictures
      [ if on then Color (colA 40 ochreC) (rectTL (x - 10) (yy - 6) (wd + 20) 70) else Blank
      , txt 14 (if on then inkC else dimC) x (yy + 14) (show (i + 1) ++ "  " ++ n)
      , txt 14 dimC x (yy + 57) s
      , if hide then Blank else Color (col (if v > 0 then (if i == 0 then ochreC else mossC) else badC)) (rectTL (min zx (zx + e)) (yy + 22) (abs e) 18)
      , Color (col dimC) (lineW 1.4 (zx, yy + 19) (zx, yy + 43))
      , txtR 16 (if on then inkC else dimC) (x + wd) (yy + 16) (if hide then "..." else fmtN v 2) ]
      where
        yy = y + 14 + i2f i * 76
        v = cvR2 r
        on = i == wWay w
        hide = on && not seen
        e = d2f (clampv v (-0.3) 0.8) * k

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just (KC c) | c `elem` "1234" -> pure w { wWay = fromEnum c - fromEnum '1', wAuto = False, wClock = 0 }
  Just (KC 'w') -> pure (begin w { wWld = (wWld w + 1) `mod` 3 })
  Just (KC ' ') -> pure (begin w { wSeed = wSeed w + 1 })
  Just (KC 'a') -> pure w { wAuto = not (wAuto w), wClock = 0 }
  Just (KC 'r') -> pure start15
  Just (KC 's') -> saveSvg "honest_validation" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. W で「特徴は無関係の世界」にして、1 と 3 をくらべよう。1 の数字だけを見せられたら、信じてしまいそう？
-- 2. 「すべてでたらめの世界」で R² がマイナスになるのはなぜ？（全体の平均を答えると 0）
-- 3. 感性の予測の記事や発表を読むとき、「どう分けて確かめたか」をさがしてみよう
-- 4. ★ knn を 1 にすると、4 つの R² はどう変わる？ 30 にすると？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("どの分け方でも、240 件がちょうど 1 回ずつテストになる", and [ [ k | k <- [0 .. foldsOf w - 1], roleOf s w k i == 2 ] == [testFold s w i] | w <- [0 .. 3], i <- cells ] && length cells == 240)
  , ("「両方」では、テストの人もカップも学習に 1 件も入らない", and [ not (null te) && null [ () | i <- cells, roleOf s 3 k i == 1, (i `div` 12) `elem` map (`div` 12) te || (i `mod` 12) `elem` map (`mod` 12) te ] | k <- [0 .. 35], let te = [ i | i <- cells, roleOf s 3 k i == 2 ] ])
  , ("特徴が効く世界：件ごと > 人ごと > カップごと > 両方 > 0（" ++ show2 (av 0) ++ "。6 組の平均）", v 0 0 > v 0 1 && v 0 1 > v 0 2 && v 0 2 > v 0 3 && v 0 3 > 0.05)
  , ("特徴は無関係の世界：件ごとなら当たって見えるのに（" ++ fmtN (v 1 0) 2 ++ "）、カップごとに分けると 0 以下（" ++ fmtN (v 1 2) 2 ++ "）", v 1 0 > 0.3 && v 1 2 < 0.02 && v 1 3 < 0.02)
  , ("すべてでたらめの世界：どの分け方でも 0 以下（" ++ show2 (av 2) ++ "）", length (av 2) == 4 && all (\q -> q < 0.02 && q > -0.6) (av 2))
  , ("全体の平均を答えると R² = 0、正解を答えると 1（ものさしの確認）", near (1 - U.foldl' (\q a -> q + sq (a - meanV y)) 0 y / (varV y * i2d (U.length y))) 0 1e-9 && varV y > 0.5) ]
  where
    cells = [0 .. nR * 12 - 1]
    s = makeSet (snd (worldOf 0)) 1
    avs = [ [ meanOf [ cvR2 (crossVal d j) | d <- ds ] | j <- [0 .. 3] ] | (i, (_, m)) <- zip [0 ..] worlds, let ds = [ makeSet m (400 + t + 50 * i) | t <- [0 .. 5] ] ]
    av i = at' avs i []
    v i j = at' (av i) j 0
    show2 = intercalate "、" . map (`fmtN` 2)
    y = sY (makeSet (snd (worldOf 0)) 9)

-- ==================================================
-- ここから下は「感性データの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（植物標本：生成りの台紙、深い苔の緑、黄土、梅紫）
type Vec = U.Vector Double                    -- 数の列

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

signCol :: Double -> RGB                      -- −1〜+1 → 苔の緑（−）・紙の色（0）・梅紫（+）
signCol v = if t < 0 then mixCol sheetC (44, 92, 66) (negate t) else mixCol sheetC (134, 44, 92) t
  where t = clampv v (-1) 1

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

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

sq :: Double -> Double
sq v = v * v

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

-- 状態 s から k 番目の標準正規乱数（ボックス–ミュラー法。1 つに一様乱数を 2 つ使う）
gaussAt :: Word32 -> Int -> Double
gaussAt s k = sqrt (-2 * log (1 - uniAt s (2 * k))) * cos (2 * pi * uniAt s (2 * k + 1))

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

randn :: R Double                             -- 標準正規乱数
randn = R (\s -> (gaussAt s 0, s + 2 * rngStep))

randnV :: Int -> R Vec                        -- 標準正規乱数を n 個
randnV n = R (\s -> (U.generate n (gaussAt s), s + 2 * fromIntegral n * rngStep))

rndInt :: Int -> R Int                        -- 0〜n−1 の整数
rndInt n = fmap (\u -> min (n - 1) (floorI (u * i2d n))) rnd

mapR :: (a -> R b) -> [a] -> R [b]            -- 前から順に引いて、結果を集める
mapR f = go []
  where go acc xs = case xs of
          [] -> pure (reverse acc)
          (x : rest) -> f x >>= \y -> y `seq` go (y : acc) rest

shuffled :: Int -> R [Int]                    -- 0〜n−1 をでたらめに並べる（後ろから順に入れかえる）
shuffled n = go (n - 1) (U.generate n id)
  where go i a | i <= 0 = pure (U.toList a)
               | otherwise = rndInt (i + 1) >>= \j -> go (i - 1) (a U.// [(i, a U.! j), (j, a U.! i)])

-- ---- 統計の小さな道具
varV :: Vec -> Double                         -- 分散（個数で割る）
varV a = let m = meanV a in if U.null a then 0 else U.foldl' (\s v -> s + (v - m) * (v - m)) 0 a / i2d (U.length a)

-- ---- 合成の評価データ：12 個のカップ × 10 組のことば × 30 人（この教材で決めた模型。人についての事実ではない）
data Cup = Cup { cForm, cColr, cMat :: !Int } deriving Eq   -- 形 0 丸い・1 まっすぐ・2 角ばった、色 0 淡い・1 深い、素材 0 土もの・1 ガラス

cupOf :: Int -> Cup                           -- カップの番号 0〜11 → 形・色・素材
cupOf o = Cup (o `div` 4) ((o `div` 2) `mod` 2) (o `mod` 2)

-- ---- カップの絵（gloss にはグラデーションがないので、細いたての帯を並べて丸みを出す）
drawCup :: Int -> Float -> Float -> Float -> Picture   -- カップ o を、中心 (x, y)、高さ s で
drawCup o x y s = Translate x y (Scale s s (fromMaybe Blank (cupPics V.!? (2 * o + (if s < 36 then 0 else 1)))))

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

circleAt :: Float -> Float -> Float -> Picture -- 中心 (x, y)、直径 d の円
circleAt x y d = Translate x y (disc (max 0 d / 2))

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

sheetBox :: Float -> Float -> Float -> Float -> Picture -- 標本カード（うすい影と、紙の色の四角）
sheetBox x y w h = Pictures [Color (colA 26 (120, 104, 70)) (rectTL (x + 3) (y + 4) w h), Color (col sheetC) (rectTL x y w h), Color (col ruleC) (frameTL 1 x y w h)]

-- 色の表：左上 (x, y)、升目 cw × ch、nr 行 nc 列
heatGrid :: Float -> Float -> Float -> Float -> Int -> Int -> (Int -> Int -> RGB) -> Picture
heatGrid x y cw ch nr nc f = Pictures [ Color (col (f i j)) (rectTL (x + i2f j * cw) (y + i2f i * ch) (cw - 1) (ch - 1)) | i <- [0 .. nr - 1], j <- [0 .. nc - 1] ]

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
