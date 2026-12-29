-- ============================================
-- 13 平均の人はいない ─ 丸いカップが好きなグループ A と、角ばったカップが好きなグループ B。「理想の形」を全員で平均すると、まん中の形になる。
-- でも、そのまん中を理想とする人はほとんどいない。好みの幅がせまいと、まん中はだれにとっても中途半端で、平均の好みの曲線にも谷ができる。
-- 2 つの山になるのは、グループの離れぐあいが、曲線の幅（標準偏差）の 2 倍をこえたとき（人数が半分ずつの場合）。それより近ければ、まん中が本当にいちばんよい。
-- ← → グループの離れぐあい　↑↓ 好みの幅（心の広さ）　G 人数の割合　P 作る数 1 個／2 個　A 自動　R 最初から　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl')
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

nB :: Int                                     -- 人数
nB = 60

within13 :: Double                            -- グループの中での理想の形のばらつき
within13 = 0.35

type People = U.Vector (Double, Int)          -- 1 人ずつの理想の形 x（−3 = まるい 〜 +3 = 角ばった）と、グループ（0 = A、1 = B）

makeIdeals :: Double -> Double -> Int -> People   -- 各グループの平均はちょうど ∓sep/2 にそろえる
makeIdeals sep share seed = withSeed seed (randnV nA >>= \a -> randnV (nB - nA) >>= \b -> pure (group (negate sep / 2) 0 a U.++ group (sep / 2) 1 b))
  where
    nA = jsRound (i2d nB * share)
    group m g z = let { mz = meanV z; s = sqrt (varV z) } in U.map (\v -> (m + within13 * (v - mz) / s, g)) z

like13 :: Double -> Double -> Double -> Double    -- 好み：理想の形で 1、離れると 0 へ
like13 x ideal w = exp (negate (sq (x - ideal)) / (2 * w * w))

groupOf :: Int -> People -> People
groupOf g = U.filter ((== g) . snd)

joy :: People -> [Double] -> Double -> Double     -- xs の中から、いちばん好きなものをえらんだときの満足の平均
joy p xs w = U.foldl' (\s (q, _) -> s + foldl' (\b x -> max b (like13 x q w)) (-1 / 0) xs) 0 p / max 1 (i2d (U.length p))

bestX :: People -> Double -> Double           -- 満足がいちばん高い形（0.01 刻みでさがす）
bestX p w = fst (foldl' (\(b, bv) i -> let { x = i2d i / 100; v = joy p [x] w } in if v > bv + 1e-12 then (x, v) else (b, bv)) (0, -1) [-300 .. 300])

mixPeaks :: Double -> Double -> Int           -- 同じ幅の 2 つの山を足したときの、頂上の数
mixPeaks sep s = length [ () | i <- [-400 .. 400], let x = i2d i / 100, f x > f (x - 0.01), f x > f (x + 0.01) ]
  where f x = like13 x (negate sep / 2) s + like13 x (sep / 2) s

hills13 :: People -> Double -> Int            -- 全員の平均の曲線の、頂上の数
hills13 p w = length [ () | (a, b, c) <- zip3 v (drop 1 v) (drop 2 v), b > a, b >= c, b > 0.02 ]
  where v = [ joy p [i2d i / 10] w | i <- [-40 .. 40] ]

data Res = Res { rM, rA, rB, rJm, rJo, rJ2, rMA, rMB, rAA, rBB, rS :: !Double, rPk :: !Int
               , rCa, rCb, rCo, rRow :: [P2] }    -- 平均の形・A と B の最適・満足の数字・曲線の幅・頂上の数、描く曲線と、上にならべるカップ

data World = World { wSep, wWid, wShare :: !Double, wTwo, wAuto :: !Bool, wPeople :: !People, wClock :: !Double, wRes :: !Res }

start13 :: World
start13 = redo (World 3 0.6 0.5 False True U.empty 0 (Res 0 0 0 0 0 0 0 0 0 0 1 0 [] [] [] []))

redo :: World -> World
redo w = w { wPeople = p, wRes = Res m a b (joy p [m] v) (joy p [bestX p v] v) (joy p [a, b] v) (joy pA [m] v) (joy pB [m] v) (joy pA [a] v) (joy pB [b] v)
                 (sqrt (v * v + within13 * within13)) (hills13 p v) (curve pA) (curve pB) (curve p) [ (x, joy p [x] v) | i <- [0 .. 8 :: Int], let x = -2.7 + 5.4 * i2d i / 8 ] }
  where
    v = wWid w
    p = makeIdeals (wSep w) (wShare w) 1300
    pA = groupOf 0 p
    pB = groupOf 1 p
    m = U.foldl' (\s (x, _) -> s + x) 0 p / i2d (max 1 (U.length p))
    a = bestX pA v
    b = bestX pB v
    curve q = forceList [ seq y (x, y) | i <- [0 .. 90 :: Int], let x = -3 + 6 * i2d i / 90, let y = joy q [x] v ]

main :: IO ()
main = runSketch (sketch "105-13 Nobody is average" start13)
  { skBack  = col paperC
  , skStart = \_ -> printSelfTest selfTest >> pure start13
  , skStep  = \_ dt w -> pure (step (secs dt) w)
  , skDraw  = draw
  , skEvent = event }

step :: Double -> World -> World
step dt w0
  | not (wAuto w0) = w
  | abs (s - wSep w) > 1e-9 = redo v { wSep = s }
  | otherwise = v
  where
    w = w0 { wClock = wClock w0 + dt }
    s = i2d (jsRound ((2 + 1.6 * cos (wClock w * 2 * pi / 20)) * 20)) / 20
    v = w { wTwo = floorI (wClock w / 5) `mod` 2 == 1 }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Nobody is average: the mean of the likings can be a middle that no one likes"
      ("left/right: distance of the groups (" ++ fmtN (wSep w) 1 ++ ")   up/down: width of liking (" ++ fmtN (wWid w) 1 ++ ")   G: people A:B = " ++ show na ++ ":" ++ show (100 - na) ++ "   P: how many to make (" ++ (if wTwo w then "2" else "1") ++ ")   A: auto " ++ onOff (wAuto w) ++ "   R: restart   S: save")
  , txt 16 badC (gx g) 116 (if wTwo w then "make two: a form for each group" else "make one: the mean of everyone's ideal form")
  , Pictures [ morphCup ((x + 2.7) / 5.4) (gX g x) 246 (34 + 36 * d2f y) 0.45 False | (x, y) <- rRow r ]
  , Pictures [ morphCup (clampv ((x + 3) / 6) 0 1) (gX g x) 168 92 1 True | x <- xs ]
  , plotAxes g "mean liking (1 = just the ideal)" "" [] [0, 0.5, 1]
  , txt 14 dimC (gx g) (yb + 92) "<- round"
  , txtR 14 dimC (gx g + gw g) (yb + 92) "angular ->"
  , curveXY g mossC 2.5 (rCa r), curveXY g plumC 2.5 (rCb r), curveXY g ochreC 5 (rCo r)
  , txtC 14 mossC (gX g (rA r)) (gy g + 20) "group A"
  , txtC 14 plumC (gX g (rB r)) (gy g + (if abs (rA r - rB r) < 0.9 then 40 else 20)) "group B"
  , Pictures [ Color (colA 130 (if q == 0 then mossC else plumC)) (circleAt (gX g x) (yb + 18 + (if q == 0 then 0 else 14)) 9) | (x, q) <- U.toList (wPeople w) ]
  , txt 14 dimC (gx g + 4) (yb + 62) "ideal form of each person"
  , Pictures [ Color (col badC) (Pictures [dashLine 2.4 (gX g x, gy g) (gX g x, yb), circleAt (gX g x) (gY g (joy (wPeople w) [x] (wWid w))) 13]) | x <- xs ]
  , if wTwo w then Blank else txt 14 badC (gX g (rM r) + 10) (gy g + 22 + gh g * 0.12) "mean ideal"
  , drawSide w (envW env - 380) 130 340
  , footNote env "Synthetic likings (our own model). The groups are only called A and B, not tied to who people are"
  , drawSelfTest env selfTest ]
  where
    r = wRes w
    g = G 60 300 (envW env - 480) (envH env - 470) (-3) 3 0 1.05
    yb = gy g + gh g
    xs = if wTwo w then [rA r, rB r] else [rM r]
    na = jsRound (wShare w * 100)

-- なめらかに変わるカップ。t：0 = まるい 〜 1 = 角ばった、al：濃さ（台紙の色へうすめる）
morphCup :: Double -> Float -> Float -> Float -> Double -> Bool -> Picture
morphCup t x y s al hot = Translate x y (Scale s s (Pictures
  [ Color (fade (222, 214, 195)) (ellP 0.03 0.44 0.36 0.05)
  , Color (fade (150, 112, 58)) (Pictures [ Polygon [onHandle 0.033 k, onHandle 0.033 (k + 1), onHandle (-0.033) (k + 1), onHandle (-0.033) k] | k <- [0 .. 15] ])
  , if hot then Color (col badC) (Translate 0 0.02 (Scale 1.05 1.05 (Polygon body))) else Blank
  , Pictures [ Color (fade (shade ((i2d k + 0.5) / 10))) (Polygon strip) | k <- [0 .. 9 :: Int], let a = -0.42 + i2f k * 0.084, let strip = clipHalf (\(u, _) -> a + 0.084 - u) (clipHalf (\(u, _) -> u - a) body), length strip > 2 ]
  , Color (fade (240, 218, 176)) (ellP 0 (-0.36) 0.43 0.085)
  , Color (fade (108, 78, 46)) (ellP 0 (-0.36) 0.41 0.065) ]))
  where
    e = 1 - 0.93 * d2f t
    onHandle d k = let a = -1.7 + 3.4 * i2f (k :: Int) / 16 in (0.43 + (0.13 + d) * cos a, -0.05 + (0.16 + d) * sin a)
    fade c = col (mixCol paperC c al)
    shade u = if u < 0.35 then mixCol (172, 132, 70) (236, 206, 150) (u / 0.35) else mixCol (236, 206, 150) (150, 108, 56) ((u - 0.35) / 0.65)
    body = [ (0.42 * signum u * abs u ** e, -0.36 + 0.78 * max 0 v ** e) | k <- [0 .. 30 :: Int], let a = pi - i2f k / 30 * pi, let u = if k == 15 then 0 else cos a, let v = if k == 0 || k == 30 then 0 else sin a ]

drawSide :: World -> Float -> Float -> Float -> Picture
drawSide w x y wd = Pictures
  [ sheetBox x y wd 168
  , txt 14 dimC (x + 14) (y + 24) "mean satisfaction (ideal = 100)"
  , bar "one cup, the mean form" (rJm r) (y + 50) badC
  , bar "one cup, best for the most people" (rJo r) (y + 90) ochreC
  , bar "two cups, one for each group" (rJ2 r) (y + 130) mossC
  , sheetBox x (y + 186) wd 132
  , txt 14 dimC (x + 14) (y + 210) "the mean form, seen by each group"
  , bar ("for A (its own best: " ++ fmtN (100 * rAA r) 0 ++ ")") (rMA r) (y + 236) mossC
  , bar ("for B (its own best: " ++ fmtN (100 * rBB r) 0 ++ ")") (rMB r) (y + 276) plumC
  , txt 16 (if q > 2 then badC else mossC) x (y + 352) ("distance / curve width = " ++ fmtN q 2)
  , para x (y + 378) wd inkC (if wShare w /= 0.5 then "Following the larger group raises the mean, but the smaller group is left behind (tops of the orange curve: " ++ show (rPk r) ++ ")"
      else if rPk r > 1 then "Above 2 the orange curve has a valley in the middle. The mean form misses both of the tops"
      else "Up to about 2 the orange curve has one top. Then, if you make only one, the middle really is the best")
  , para x (y + 466) wd dimC "Look at the shape of the distribution before you decide to take a mean" ]
  where
    r = wRes w
    q = wSep w / rS r
    bar n v yy c = Pictures
      [ txt 14 inkC (x + 14) yy n, Color (colA 110 ruleC) (rectTL (x + 14) (yy + 8) (wd - 90) 16), Color (col c) (rectTL (x + 14) (yy + 8) ((wd - 90) * d2f v) 16)
      , txtR 19 c (x + wd - 14) (yy + 23) (fmtN (100 * v) 0) ]

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just KR -> pure (redo w { wAuto = False, wSep = min 4 (round1 (wSep w + 0.2)) })
  Just KL -> pure (redo w { wAuto = False, wSep = max 0 (round1 (wSep w - 0.2)) })
  Just KU -> pure (redo w { wWid = min 2 (round1 (wWid w + 0.1)) })
  Just KD -> pure (redo w { wWid = max 0.2 (round1 (wWid w - 0.1)) })
  Just (KC 'g') -> pure (redo w { wShare = if wShare w == 0.5 then 0.7 else if wShare w == 0.7 then 0.9 else 0.5 })
  Just (KC 'p') -> pure w { wTwo = not (wTwo w), wAuto = False }
  Just (KC 'a') -> pure w { wAuto = not (wAuto w), wClock = 0 }
  Just (KC 'r') -> pure start13
  Just (KC 's') -> saveSvg "segments_average" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. ← → で離れぐあいを変え、オレンジの山が 2 つに分かれる瞬間をさがそう。「÷ 曲線の幅」は 2 に近い？
-- 2. ↑ で好みの幅を広げると、まん中の形の点数はどうなる？
-- 3. G で人数を 90:10 にすると、「平均の形」と「いちばん多くの人に合う形」はどちらに寄る？ 10 % の人は満足する？
-- 4. ★ like13 を 1 − 0.1 × (差の 2 乗) に変えると、離れぐあいによらず、まん中がいつもいちばんよくなる。なぜだろう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("理想の形の平均はまん中（0）。その近く（±0.5）を理想とする人は " ++ show nB ++ " 人中 " ++ show mid ++ " 人だけ", near m 0 1e-9 && U.length p == nB && mid <= 3)
  , ("まん中の形の満足は、どちらのグループにとっても自分たちの最適よりずっと低い", joy pA [m] w < 0.5 * joy pA [a] w && joy pB [m] w < 0.5 * joy pB [b] w)
  , ("まん中は谷：左右に 0.5 ずらしたほうが、全員の平均の満足も高い", joy p [m - 0.5] w > jm + 0.02 && joy p [m + 0.5] w > jm + 0.02)
  , ("2 個つくれば、1 個をどこに置くよりも満足が高い（" ++ fmtN (100 * j2) 0 ++ " > " ++ fmtN (100 * j1) 0 ++ "）", j2 > j1 + 0.2)
  , ("山が 2 つに分かれるのは、離れぐあいが幅の 2 倍をこえたとき（1.9 倍 → 1 つ、2.1 倍 → 2 つ）", mixPeaks (1.9 * 0.7) 0.7 == 1 && mixPeaks (2.1 * 0.7) 0.7 == 2)
  , ("近いグループどうし（離れぐあい 0.8）なら、まん中が本当にいちばんよい", abs (bestX c w) < 0.15 && joy c [0] w > 0.6)
  , ("好みが「差の 2 乗」で下がる模型なら、離れぐあいによらず、理想の平均がいちばんよい", and [ sqr (i2d i / 100) <= sqr m + 1e-12 | i <- [-300, -295 .. 300] ]) ]
  where
    w = 0.6
    p = makeIdeals 3 0.5 1300
    pA = groupOf 0 p
    pB = groupOf 1 p
    m = meanV (U.map fst p)
    a = bestX pA w
    b = bestX pB w
    jm = joy p [m] w
    mid = U.length (U.filter (\(x, _) -> abs (x - m) < 0.5) p)
    j2 = joy p [a, b] w
    j1 = joy p [bestX p w] w
    c = makeIdeals 0.8 0.5 1300
    sqr x = meanV (U.map (\(q, _) -> 1 - 0.1 * sq (x - q)) p)

-- ==================================================
-- ここから下は「感性データの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（植物標本：生成りの台紙、深い苔の緑、黄土、梅紫）
type Vec = U.Vector Double                    -- 数の列

type P2 = (Double, Double)                    -- 平面の点（負荷量なら、軸 1 と軸 2 の目もり）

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

floorI :: Double -> Int
floorI v = floor (clampv v (-1e15) 1e15)

-- JavaScript の Math.round（.5 は大きいほうへ）
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

round1 :: Double -> Double                    -- 小数 1 桁に丸める
round1 v = i2d (jsRound (v * 10)) / 10

sq :: Double -> Double
sq v = v * v

meanV :: Vec -> Double
meanV v = if U.null v then 0 else U.sum v / i2d (U.length v)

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

randnV :: Int -> R Vec                        -- 標準正規乱数を n 個
randnV n = R (\s -> (U.generate n (gaussAt s), s + 2 * fromIntegral n * rngStep))

-- ---- 統計の小さな道具
varV :: Vec -> Double                         -- 分散（個数で割る）
varV a = let m = meanV a in if U.null a then 0 else U.foldl' (\s v -> s + (v - m) * (v - m)) 0 a / i2d (U.length a)

-- ---- カップの絵（gloss にはグラデーションがないので、細いたての帯を並べて丸みを出す）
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
drawSelfTest env rs = txtR 14 (if all snd rs then mossC else badC) (envW env - 32) (envH env - 16) (selfTestLine rs)
