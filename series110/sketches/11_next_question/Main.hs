-- ============================================
-- 11 次にどれを見せるか（ベイズ最適化）─ 人に聞ける回数は少ない。だから、次の 2 個は考えて選ぶ。
--   左 = いま、いちばん好かれそうなランプ。右 = 「好かれそう + κ × 自信のなさ」がいちばん大きいランプ。
-- κ = 0（よさそうな所だけ）だと、はじめに見つけた低い山にとどまりやすい。でたらめに見せると、広く見るけれど、よい所をくわしく調べられない。その間がよい。
-- 好みの地図のかき方は 10 と同じ。右下では、ちがう好みをもつ合成の評価者でくり返し、3 つの方法の平均をくらべる。
-- スペース 1 回聞く　1〜3 方法（考える・よさそうだけ・でたらめ）　← → κ　N 別の評価者　A 自動　R 最初から　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl')
import Data.Maybe (fromMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word32, Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

grn, nCand, asks :: Int                       -- 候補 15 × 15 = 225 個
grn = 15
nCand = grn * grn
asks = 18                                     -- ★ 聞く回数

ell11, sn11, slip11 :: Double                 -- 似ている距離、模型のふらつき、評価者のふらつき
ell11 = 0.2
sn11 = 0.2
slip11 = 0.06

ways :: [(String, RGB)]                       -- 次の 2 個の選び方
ways = [("think", (255, 200, 116)), ("only the promising", (226, 124, 88)), ("random", (158, 190, 212))]

cand11 :: Int -> Vec
cand11 i = U.fromList [i2d (i `mod` grn) / i2d (grn - 1), i2d (i `div` grn) / i2d (grn - 1)]

cands :: [Vec]
cands = map cand11 [0 .. nCand - 1]

-- 合成の評価者：高い山 1 つと、低い山（0.6 倍）1 つ。場所は人によってちがう（この教材で決めた模型）
taste11 :: Int -> Vec
taste11 seed = U.fromList (map (/ maxOf v) v)
  where
    (c, d) = withSeed (seed * 13 + 7) (spot >>= \p -> fmap ((,) p) (farFrom p))
    spot = rnd >>= \a -> rnd >>= \b -> pure (0.1 + 0.8 * a, 0.1 + 0.8 * b)
    farFrom p = spot >>= \q -> if hypot (fst q - fst p) (snd q - snd p) < 0.45 then farFrom p else pure q
    hill (x, y) q = exp (negate (sq (ix q 0 - x) + sq (ix q 1 - y)) / 0.08)
    v = [ hill c q + 0.6 * hill d q | q <- cands ]

-- 1 人の評価者に聞いているようす（rLine = おすすめの本当の満足の列、rPick = いまのおすすめ）
data Run = Run { rWay :: !Int, rKap :: !Double, rLike :: !Vec, rXs :: [Vec], rDu :: [(Int, Int)], rPr :: [Guess], rLine :: [Double], rAsk, rLast :: !(Int, Int), rRs :: !Word32, rPick :: !Int }

newRun :: Int -> Int -> Double -> Run
newRun seed way kap = Run way kap (taste11 seed) [] [] [] [] ask ask rs (-1)
  where (ask, rs) = runR (rndInt nCand >>= \a -> rndInt nCand >>= \b -> pure (a, if a == b then (b + 1) `mod` nCand else b)) (seedOf (seed * 100 + 9))

-- 2 個を見せる → 勝ち負けを記録 → 地図をかき直す → 次の 2 個を決める
askOnce :: Run -> Run
askOnce q = q { rXs = xs, rDu = du, rPr = pr, rPick = pick, rLine = forceList (rLine q ++ [ix (rLike q) pick]), rAsk = ask, rLast = (a, b), rRs = rs }
  where
    (a, b) = rAsk q
    k = length (rXs q)
    xs = rXs q ++ [cand11 a, cand11 b]
    ((d, ask), rs) = runR (randn >>= \u -> randn >>= \v -> fmap ((,) (if ix (rLike q) a + slip11 * u > ix (rLike q) b + slip11 * v then (k, k + 1) else (k + 1, k))) next) (rRs q)
    du = forceList (rDu q ++ [d])
    gp = gpPair ell11 sn11 (V.fromList xs) du
    pr = forceList (map (pAt gp) cands)
    pick = argMax (map gMu pr)
    next | rWay q == 2 = rndInt nCand >>= \i -> rndInt (nCand - 1) >>= \j -> pure (i, (i + 1 + j) `mod` nCand)
         | otherwise = pure (pick, argMax (hopes (if rWay q == 0 then rKap q else 0) pick pr))

hopes :: Double -> Int -> [Guess] -> [Double] -- 予測 + κ × 自信のなさ（おすすめ自身はのぞく）
hopes kap pick pr = [ if i == pick then -99 else gMu p + kap * gSd p | (i, p) <- zip [0 ..] pr ]

scoreRun :: Int -> Int -> Double -> Int -> [Double]
scoreRun seed way kap n = rLine (iterate askOnce (newRun seed way kap) !! n)

lamp11 :: Vec -> Lamp
lamp11 q = lampOfU (U.fromList [1 - ix q 0, 0.1 + 0.75 * ix q 0, 0.5, ix q 1, 0.9, 0.85])

data World = World { wWay :: !Int, wKap :: !Double, wSeed :: !Int, wRun :: !Run, wBench :: [[[Double]]], wBn :: !Int, wClock :: !Double, wAuto :: !Bool }

start11 :: World
start11 = begin11 (World 0 2 4 (newRun 4 0 2) [[], [], []] 0 0 True)

begin11 :: World -> World
begin11 w = w { wRun = newRun (wSeed w) (wWay w) (wKap w), wClock = 0 }

main :: IO ()
main = runSketch (sketch "110-11 Which to show next" start11)
  { skBack  = col walnutC
  , skStart = \_ -> printSelfTest selfTest >> pure start11
  , skStep  = \_ dt w -> pure (step (secs dt) w)
  , skDraw  = draw
  , skEvent = event }

step :: Double -> World -> World
step dt w0 = bench (if wAuto w && wClock w > 0.8 then turn w { wClock = 0 } else w)
  where
    w = w0 { wClock = wClock w0 + dt }
    turn v | length (rLine (wRun v)) < asks = v { wRun = askOnce (wRun v) }
           | otherwise = let k = (wWay v + 1) `mod` 3 in begin11 v { wWay = k, wSeed = if k == 0 then wSeed v + 1 else wSeed v }
    bench v | wBn v >= 180 = v                -- 1 フレームに 1 回分ずつ、くらべる記録をためる
            | otherwise = let { (s, k) = wBn v `divMod` 3; !r = scoreRun (3000 + s) k (wKap v) asks }
                          in v { wBn = wBn v + 1, wBench = forceList [ if i == k then b ++ [r] else b | (i, b) <- zip [0 ..] (wBench v) ] }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Which to show next: promising, or still unknown"
      ("space: ask once   1-3: way (" ++ fst (wayOf (wWay w)) ++ ")   left/right: adventure kappa (" ++ fmtN (wKap w) 1 ++ ")   N: another judge   A: auto " ++ onOff (wAuto w) ++ "   R: restart   S: save")
  , drawMap (wRun w) 32 128 s
  , drawPair (wRun w) x 128 wd h1
  , drawBench w (x + 30) y2 (wd - 30) (envH env - y2 - 100)
  , footNote env "A synthetic judge answers. The places of its peaks were planted at random"
  , drawSelfTest env selfTest ]
  where s = min (envH env - 186) (envW env * 0.4)
        x = 72 + s
        wd = envW env - x - 32
        h1 = envH env * 0.33
        y2 = 128 + h1 + 82

wayOf :: Int -> (String, RGB)
wayOf k = at' ways k ("", inkC)

drawMap :: Run -> Float -> Float -> Float -> Picture
drawMap q x y s = Pictures
  [ txt 14 inkC x (y - 10) ("map of predicted liking (asked " ++ show (length (rLine q)) ++ " / " ++ show asks ++ ")")
  , imageAt (2 * grn) (2 * grn) x y s s (pixelImage (2 * grn) (2 * grn) 1 (\i j -> px8 (tone (prs V.!? ((grn - 1 - j `div` 2) * grn + i `div` 2)))))   -- 1 升 = 2 × 2 画素
  , Pictures [ lampFade (110, 88, 74) 0.75 (lamp11 (cand11 i)) px (py + s * 0.06) (s * 0.13) | j <- [0 .. 4], k <- [0 .. 4], let { i = (j * 3 + 1) * grn + k * 3 + 1; (px, py) = place (cand11 i) } ]
  , Color (colA 120 inkC) (Pictures [ Line [spot a, spot b] | (a, b) <- rDu q ]), Color (col inkC) (Pictures [ circleAt px py 7 | (a, _) <- rDu q, let (px, py) = spot a ])
  , Color (col okC) (Pictures [lineW 3 (bx - 8, by - 8) (bx + 8, by + 8), lineW 3 (bx - 8, by + 8) (bx + 8, by - 8)])
  , Pictures [ Color (col c) (ringAt px py (s * 0.1) 3.5) | (i, c) <- [(fst (rAsk q), clayC), (snd (rAsk q), mistC)], let (px, py) = place (cand11 i) ]
  , txt 14 dimC x (y + s + 22) "x = the true best (planted).  Greyish = not sure yet" ]
  where
    prs = V.fromList (rPr q)
    mu = map gMu (rPr q)
    (lo, hi) = (minOf mu, maxOf mu)
    tone Nothing = mixCol (heatCol 0.4) (52, 60, 68) 0.75
    tone (Just p) = mixCol (heatCol ((gMu p - lo) / max 1e-9 (hi - lo))) (52, 60, 68) (0.75 * clampv (sq (gSd p)) 0 1)
    place c = (x + d2f ((ix c 0 * i2d (grn - 1) + 0.5) / i2d grn) * s, y + s - d2f ((ix c 1 * i2d (grn - 1) + 0.5) / i2d grn) * s)
    xv = V.fromList (rXs q)
    spot a = place (fromMaybe (U.fromList [0, 0]) (xv V.!? a))
    (bx, by) = place (cand11 (argMax (U.toList (rLike q))))

drawPair :: Run -> Float -> Float -> Float -> Float -> Picture
drawPair q x y wd h = Pictures
  [ box 0 (if new then "random at first" else if rWay q == 2 then "random 1" else "looks best now") clayC (fst (rAsk q)) (guess (fst (rAsk q)))
  , box 1 (if new then "random at first" else at' ["good + kappa x doubt", "looks 2nd best", "random 2"] (rWay q) "") mistC (snd (rAsk q)) (guess (snd (rAsk q)))
  , box 2 "recommended now" glowC (rPick q) (if rPick q >= 0 then Just ("true value " ++ fmtN (ix (rLike q) (rPick q)) 2) else Nothing) ]
  where
    cw = (wd - 24) / 3
    new = null (rLine q)
    guess i = fmap (\p -> "guess " ++ fmtN (gMu p) 1 ++ " +- " ++ fmtN (gSd p) 1) (headOr Nothing (map Just (drop i (rPr q))))
    box k t c i note1 = let px = x + i2f k * (cw + 12) in Pictures
      [ txt 14 c px (y - 10) t, wallBox (px, y, cw, h) (Just (y + h - 48)) [ put (lamp11 (cand11 i)) (px + cw / 2) (y + h - 30) (min (cw * 0.85) (h * 0.78)) | i >= 0 ]
      , if k < (2 :: Int) then frameSel 2.5 c (px, y, cw, h) else Blank, maybe Blank (txt 14 (if k == 2 then glowC else inkC) (px + 10) (y + 24)) note1 ]

drawBench :: World -> Float -> Float -> Float -> Float -> Picture
drawBench w x y wd h = Pictures
  [ plotAxes g ("true value of the pick (mean of " ++ show n ++ " judges, kappa = " ++ fmtN (wKap w) 1 ++ ")") "times asked ->" [1, 6, 12, 18] [0.4, 0.6, 0.8, 1]
  , if n > 0 then Pictures [ curveXY g (snd (wayOf k)) (if k == 0 then 4 else 2.5) (zip (map i2d [1 ..]) (meanLine (take n b))) | (k, b) <- zip [0 ..] (wBench w) ] else Blank
  , Color (colA 110 inkC) (dashPath 1.5 [ (gX g i, gY g v) | (i, v) <- zip (map i2d [1 ..]) (rLine (wRun w)) ])
  , Pictures [ legLn (snd (wayOf k)) (x + dx) (y + h + 58) (fst (wayOf k)) | (k, dx) <- [(0, 0), (1, 90), (2, 280)] ]
  , txt 14 dimC (x + 390) (y + h + 58) "- - this judge" ]
  where g = G x y wd h 1 (i2d asks) 0.3 1
        n = minimum (180 : map length (wBench w))

meanLine :: [[Double]] -> [Double]            -- 記録の、回ごとの平均
meanLine rs = [ v / i2d (max 1 (length rs)) | v <- foldl' (\a r -> forceList (zipWith (+) a r)) (replicate (length (headOr [] rs)) 0) rs ]

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just (KC ' ') -> let v = if length (rLine (wRun w)) >= asks then begin11 w { wSeed = wSeed w + 1 } else w in pure v { wRun = askOnce (wRun v), wAuto = False }
  Just (KC c) | c >= '1' && c <= '3' -> pure (begin11 w { wWay = fromEnum c - 49 })
  Just KR -> pure (dare 0.5)
  Just KL -> pure (dare (-0.5))
  Just (KC 'n') -> pure (begin11 w { wSeed = wSeed w + 1 })
  Just (KC 'a') -> pure w { wAuto = not (wAuto w), wClock = 0 }
  Just (KC 'r') -> pure start11
  Just (KC 's') -> saveSvg "next_question" env (draw env w) >> pure w
  _ -> pure w
  where dare d = begin11 w { wKap = clampv (wKap w + d) 0 6, wBench = [[], [], []], wBn = 0 }

-- ---------- やってみよう ----------
-- 1. 2 の「よさそうな所だけ」は、どこで止まってしまう？　✕ と見くらべよう
-- 2. κ を 0 から 6 まで変えて、平均の線がいちばん高くなるところをさがそう
-- 3. でたらめも、最後には「よさそうな所だけ」に追いつく。なぜ？（候補の地図がせまいことがヒント）
-- 4. ★ asks を 40 にすると、3 つの方法の差はどうなる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ (show nJ ++ " 人の平均（4〜" ++ show tJ ++ " 回目）で、考えて選ぶほうが、でたらめより満足が高い（" ++ fmtN a0 2 ++ " と " ++ fmtN a2 2 ++ "）", a0 > a2 + 0.02)
  , ("「よさそうな所だけ」は、考えて選ぶのに負ける（" ++ fmtN a1 2 ++ "）", a1 < a0 - 0.02)
  , ("低い山などで止まってしまった人数も、よさそうな所だけのほうが多い（" ++ show (stuck 1) ++ " 人と " ++ show (stuck 0) ++ " 人）", stuck 1 > stuck 0)
  , ("次の 2 個は、予測が最大のものと、「予測 + κ × 自信のなさ」が最大のもの", fst (rAsk q) == argMax (map gMu (rPr q)) && snd (rAsk q) == argMax (hopes 2 (rPick q) (rPr q)) && fst (rAsk q) /= snd (rAsk q))
  , ("自信のなさは 0〜1、聞いた場所では平均より小さい", length (rPr q) == nCand && all (\p -> gS2 p > -1e-9 && gSd p <= 1 + 1e-9) (rPr q) && meanOf [ sd (fst (rLast q)), sd (snd (rLast q)) ] < meanOf (map gSd (rPr q)) - 0.1)
  , ("植えた好みの最大は 1、低い山は 0.75 より低い", near (maxOf (U.toList l9)) 1 1e-12 && all (< 0.75) [ v | i <- [0 .. nCand - 1], let v = ix l9 i, v < 0.999, all (<= v) (around (i `mod` grn) (i `div` grn)) ])
  , ("同じ種なら同じ結果", scoreRun 501 0 2 5 == take 5 (at' (at' ms 0 []) 1 [])) ]
  where
    (nJ, tJ) = (24, 12)
    ms = [ [ scoreRun (500 + s) k 2 tJ | s <- [0 .. nJ - 1] ] | k <- [0, 1, 2] ]
    av k = meanOf (map (meanOf . drop 3) (at' ms k []))
    (a0, a1, a2) = (av 0, av 1, av 2)
    stuck k = length (filter ((< 0.75) . lastOr 0) (at' ms k []))
    q = iterate askOnce (newRun 77 0 2) !! 6
    sd i = maybe 9 gSd (headOr Nothing (map Just (drop i (rPr q))))
    l9 = taste11 9
    around x y = [ ix l9 (v * grn + u) | a <- [-1, 0, 1], b <- [-1, 0, 1], (a, b) /= (0, 0), let { u = x + a; v = y + b }, u >= 0, u < grn, v >= 0, v < grn ]

-- ==================================================
-- ここから下は「ランプ工房の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（工房のランプ：くるみの木、電球のあかり、真ちゅう、夕方のしっくいの壁）
type Vec = U.Vector Double                    -- 数の列

type P2 = (Double, Double)                    -- 平面の点（負荷量なら、軸 1 と軸 2 の目もり）

type RGB = (Float, Float, Float)

walnutC :: RGB
walnutC = (35, 26, 21)                        -- 背景（くるみの木）

boardC :: RGB
boardC = (51, 39, 32)                         -- グラフや表の下の板

rimC :: RGB
rimC = (96, 76, 60)                           -- けい線

wallC :: RGB
wallC = (62, 71, 78)                          -- しっくいの壁（まん中あたり）

inkC :: RGB
inkC = (246, 236, 218)                        -- 文字

dimC :: RGB
dimC = (190, 172, 150)                        -- うすい文字

glowC :: RGB
glowC = (255, 200, 116)                       -- 電球のあかり

clayC :: RGB
clayC = (226, 124, 88)                        -- れんが

mistC :: RGB
mistC = (158, 190, 212)                       -- 夕方の空

badC :: RGB
badC = (255, 112, 100)                        -- まちがい・注意

okC :: RGB
okC = (150, 210, 160)                         -- よい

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

f2d :: Float -> Double
f2d = realToFrac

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

rndInt :: Int -> R Int                        -- 0〜n−1 の整数
rndInt n = fmap (\u -> min (n - 1) (floorI (u * i2d n))) rnd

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
  [ boardBox (gx g) (gy g) (gw g) (gh g)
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
view env ps = Translate (negate (envW env) / 2) (envH env / 2) (Scale 1 (-1) (Pictures (Color (col walnutC) (rectTL 0 0 (envW env) (envH env)) : ps)))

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

type Box = (Float, Float, Float, Float)       -- 左上 (x, y)、幅、高さ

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

boardBox :: Float -> Float -> Float -> Float -> Picture -- グラフや表の下にしく板
boardBox x y w h = Pictures [Color (col boardC) (rectTL x y w h), Color (col rimC) (frameTL 1 x y w h)]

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

-- ---- いちばん大きいものの番号（同点なら小さい番号）
argMax :: [Double] -> Int
argMax xs = case zip [0 ..] xs of
  [] -> 0
  (p : ps) -> fst (foldl' (\a b -> if snd b > snd a then b else a) p ps)

-- ---- ガウス過程の道具（なめらかな関数の推定。値と、自信のなさ）
data Guess = Guess { gMu, gSd, gS2 :: !Double }   -- 予測の値、自信のなさ（標準偏差）、分散

normPdf :: Double -> Double
normPdf z = exp (negate (z * z) / 2) / sqrt (2 * pi)

normCdf :: Double -> Double                   -- 標準正規分布の下側の確率（erfc の近似式。相対誤差 1.2e-7 以下）
normCdf z = if z > 0 then 1 - q / 2 else q / 2
  where
    x = abs z / sqrt 2
    t = 1 / (1 + 0.5 * x)
    q = t * exp (negate x * x + foldl' (\s c -> c + t * s) 0.17087277 [-0.82215223, 1.48851587, -1.13520398, 0.27886807, -0.18628806, 0.09678418, 0.37409196, 1.00002368, -1.26551223])

kernSE :: Double -> Vec -> Vec -> Double      -- 近いデザインほど、好みも似ている（ell = 似ている距離）
kernSE ell a b = exp (negate (U.foldl' (+) 0 (U.zipWith (\p q -> (p - q) * (p - q)) a b)) / (2 * ell * ell))

data Sqr = Sqr !Int !Vec                      -- n × n の表（1 列にならべたもの）

sqGen :: Int -> (Int -> Int -> Double) -> Sqr
sqGen n f = Sqr n (U.generate (n * n) (\k -> f (k `quot` n) (k `rem` n)))

sqAt :: Sqr -> Int -> Int -> Double
sqAt (Sqr n v) i j = U.unsafeIndex v (i * n + j)

sqMul :: Sqr -> Vec -> Vec                    -- 表 × 列
sqMul (Sqr n v) x = U.generate n (\i -> go (i * n) 0 0)
  where go !o !j !s | j >= n = s
                    | otherwise = go o (j + 1) (s + U.unsafeIndex v (o + j) * U.unsafeIndex x j)

-- 正定値の対称行列 A = L Lᵀ（コレスキー分解）。だめなら Nothing
cholOf :: Sqr -> Maybe Sqr
cholOf (Sqr n a) = if ok then Just (Sqr n l) else Nothing
  where
    (ok, l) = runST $ do
      m <- M.replicate (n * n) 0
      let row i | i >= n = pure True
                | otherwise = cell i 0 >>= \good -> if good then row (i + 1) else pure False
          cell i j = do
            s <- sumUp i j 0 (U.unsafeIndex a (i * n + j))
            if i == j then if s > 0 then M.unsafeWrite m (i * n + i) (sqrt s) >> pure True else pure False
            else M.unsafeRead m (j * n + j) >>= \d -> M.unsafeWrite m (i * n + j) (s / d) >> cell i (j + 1)
          sumUp !i !j !k !s
            | k >= j = pure s
            | otherwise = do
                p <- M.unsafeRead m (i * n + k)
                q <- M.unsafeRead m (j * n + k)
                sumUp i j (k + 1) (s - p * q)
      good <- row 0
      r <- U.unsafeFreeze m
      pure (good, r)

forwardSub, backSub :: Sqr -> Vec -> Vec      -- L y = b と、Lᵀ x = y を解く
forwardSub (Sqr n l) b = U.constructN n (\y -> let i = U.length y in go y (i * n) i 0 (U.unsafeIndex b i) / U.unsafeIndex l (i * n + i))
  where go y !o !i !k !s | k >= i = s
                         | otherwise = go y o i (k + 1) (s - U.unsafeIndex l (o + k) * U.unsafeIndex y k)
backSub (Sqr n l) y = U.constructrN n (\x -> let i = n - 1 - U.length x in go x i (i + 1) (U.unsafeIndex y i) / U.unsafeIndex l (i * n + i))
  where go x !i !k !s | k >= n = s
                      | otherwise = go x i (k + 1) (s - U.unsafeIndex l (k * n + i) * U.unsafeIndex x (k - i - 1))

guessOf :: Double -> Double -> Vec -> Guess
guessOf mu top v = Guess mu (sqrt (max 0 s2)) s2
  where s2 = U.foldl' (\s q -> s - q * q) top v

-- くらべた結果から作った地図：予測の関数、頂上での傾きの条件のずれ、ニュートン法の歩数、似ている度合いの表
data Pref = Pref { pAt :: Vec -> Guess, pGrad :: !Double, pSteps :: !Int, pKz :: Sqr }

-- duels = [(勝った番号, 負けた番号)] から：P(a が勝つ) = Φ((f(a) − f(b)) / (√2·sn))。ラプラス近似（ニュートン法 + コレスキー分解）
gpPair :: Double -> Double -> V.Vector Vec -> [(Int, Int)] -> Pref
gpPair ell sn xs duels
  | m == 0 = Pref (const (Guess 0 1 1)) 0 0 kz
  | otherwise = Pref at0 (biggest (sqMul kz g) z) steps kz
  where
    c = 1 / (sqrt 2 * sn)
    ds = U.fromList duels
    m = U.length ds
    n = V.length xs
    kx0 = sqGen n (\i j -> kernSE ell (xs V.! i) (xs V.! j))
    kz = sqGen m (\i j -> let { (a, b) = ds U.! i; (p, q) = ds U.! j } in c * c * (sqAt kx0 a p - sqAt kx0 a q - sqAt kx0 b p + sqAt kx0 b q))
    biggest a b = U.foldl' max 0 (U.zipWith (\p q -> abs (p - q)) a b)
    slope v = (gr, sw, fromMaybe (sqGen m (\i j -> if i == j then 1 else 0)) (cholOf (sqGen m (\i j -> U.unsafeIndex sw i * sqAt kz i j * U.unsafeIndex sw j + (if i == j then 1 else 0)))))
      where gr = U.map (\q -> normPdf q / max 1e-300 (normCdf q)) v
            sw = U.zipWith (\q r -> sqrt (max 1e-12 (r * (q + r)))) v gr
    (z, steps) = climb (0 :: Int) 1 (U.replicate m 0)
    climb it dif v
      | it >= 60 || not (dif > 1e-10) = (v, it)
      | otherwise = nz `seq` climb (it + 1) (biggest nz v) nz
      where
        (gr, sw, l) = slope v
        b = U.zipWith3 (\s q r -> s * s * q + r) sw v gr
        q0 = backSub l (forwardSub l (U.zipWith (*) sw (sqMul kz b)))
        nz = sqMul kz (U.zipWith3 (\bi s q -> bi - s * q) b sw q0)
    (g, swz, lz) = slope z                    -- 山の頂上では z = K·（対数尤度の傾き g）
    at0 x = guessOf (U.foldl' (+) 0 (U.zipWith (*) k g)) 1 (forwardSub lz (U.zipWith (*) k swz))
      where kx = U.generate n (\i -> kernSE ell (xs V.! i) x)
            k = U.map (\(a, b) -> c * (U.unsafeIndex kx a - U.unsafeIndex kx b)) ds

-- ---- ランプの絵：1 個のランプは 9 つの数で決まる
--   lWt・lWb かさの上と下の半分の幅、lBu ふくらみ、lHs かさの高さ、lHt 全体の高さ、lCol かさの色
--   lWm 光のあたたかさ（0 白 〜 1 電球色）、lLum 明るさ、lSt 台（0 三脚・1 真ちゅうの棒・2 石の台）
data Lamp = Lamp { lWt, lWb, lBu, lHs, lHt :: !Double, lCol :: !RGB, lWm, lLum :: !Double, lSt :: !Int } deriving (Eq, Ord)

-- 0〜1 の 6 つの数（丸み・すその広がり・高さ・色の深さ・光のあたたかさ・明るさ）→ ランプ
lampOfU :: Vec -> Lamp
lampOfU u = Lamp (0.27 - 0.17 * v 1) (0.24 + 0.17 * v 1) (0.17 * v 0 * (1 - 0.4 * v 1)) 0.34 (0.6 + 0.4 * v 2) (mixCol (at' ramp i walnutC) (at' ramp (i + 1) walnutC) (k - i2d i)) (v 4) (0.3 + 0.7 * v 5) 1
  where
    v j = clampv (ix u j) 0 1
    k = v 3 * 3
    i = min 2 (floorI k)
    ramp = [(242, 230, 204), (222, 178, 112), (184, 88, 58), (84, 44, 48)]

lightCol :: Double -> RGB
lightCol t = mixCol (206, 224, 255) (255, 170, 84) (clampv t 0 1)

-- 色のうつり変わり：[(位置 0〜1, 色)] の間を混ぜる
rampCol :: [(Double, RGB)] -> Double -> RGB
rampCol stops t = case stops of
  ((a, c) : rest@((b, e) : _)) | t <= a -> c
                               | t <= b -> mixCol c e ((t - a) / (b - a))
                               | otherwise -> rampCol rest t
  [(_, c)] -> c
  [] -> walnutC

-- たてに nr 段、横に nc 列の升目で面を塗る（gloss には色のグラデーションがないので、升目ごとに色を変える）
--   hw q：上から q（0〜1）の所の半分の幅、yy u q：横 u（−1〜1）・たて q の高さ、shade x y：その場所の色
meshFill :: Int -> Int -> (Double -> Double) -> (Double -> Double -> Double) -> (Double -> Double -> Color) -> Picture
meshFill nc nr hw yy shade = Pictures
  [ Color (shade ((u0 + u1) / 2 * hw qm) (yy ((u0 + u1) / 2) qm)) (Polygon [p u0 q0, p u2 q0, p u2 q2, p u0 q2])
  | j <- [0 .. nr - 1], i <- [0 .. nc - 1]
  , let { u0 = cut i; u1 = cut (i + 1); u2 = min 1 (u1 + 0.3 * (u1 - u0)); q0 = i2d j / i2d nr; q1 = i2d (j + 1) / i2d nr; q2 = min 1 (q1 + 0.3 * (q1 - q0)); qm = (q0 + q1) / 2 } ]
  where cut i = 2 * i2d i / i2d nc - 1
        p u q = (d2f (100 * u * hw q), d2f (100 * yy u q))

-- 台の下のまん中が (0, 0)、高さ 1 を 100 とした大きさのランプ（あかりの広がりは wallBox が描く）。q：細かさ 0〜3、fade：色のうすめ方
paintLamp :: Int -> (RGB -> RGB) -> Lamp -> Picture
paintLamp q fade p = Pictures [stand, opening, meshFill nc nr hw yy body, edge]
  where
    pick a b c d = case q of { 0 -> a; 1 -> b; 2 -> c; _ -> d }
    (nc, nr) = pick (4, 1) (8, 2) (14, 5) (28, 9) :: (Int, Int)
    f v = d2f (100 * v)
    light = lightCol (lWm p)
    lum = lLum p
    t = negate (lHt p)
    b = t + lHs p
    mid = (t + b) / 2
    (wt, wb, bu) = (lWt p, lWb p, lBu p)
    bez a c d e z = let y = 1 - z in y * y * y * a + 3 * y * y * z * c + 3 * y * z * z * d + z * z * z * e
    hw = bez wt (wt + (wb - wt) / 3 + 1.5 * bu) (wt + (wb - wt) * 2 / 3 + 1.25 * bu) wb
    yy u z = bez t (t + lHs p / 3 - 0.42 * bu) (t + lHs p * 2 / 3 + 0.1 * bu) b z + (1 - u * u) * (0.045 * z - 0.015)
    lit = let { (r, g, e) = lCol p; (x, y, z) = light; h c l = d2f (clampv (f2d c * (0.42 + 0.5 * lum) * (0.55 + 0.45 * (f2d l / 255)) + 26 * lum) 0 255) } in (h r x, h g y, h e z)
    hot = mixCol lit light (0.62 * lum)
    dark = mixCol lit (24, 16, 14) 0.42
    wide = max wt wb + bu
    body x y = col (fade (mixCol (rampCol [(0, dark), (0.28, lit), (0.5, hot), (0.74, lit), (1, dark)] ((x + wide) / (2 * wide))) (mixCol (mixCol light (255, 255, 240) 0.55) light near0) (0.62 * lum * (1 - near0))))
      where near0 = clampv ((hypot x (y - mid - 0.05) - 0.01) / 0.25) 0 1
    opening = if q == 0 then Blank else Color (withA (d2f (0.35 + 0.65 * lum)) (col (fade (mixCol light (255, 255, 255) 0.5)))) (oval 0 (f b) (f (wb * 0.97)) 3.6)
    oval cx cy rx ry = Polygon [ (cx + rx * cos a, cy + ry * sin a) | k <- [0 .. 23 :: Int], let a = 2 * pi * i2f k / 24 ]
    rim = [ (u * hw 0, yy u 0) | u <- steps ] ++ [ (hw z, yy 1 z) | z <- zs ] ++ [ (u * hw 1, yy u 1) | u <- reverse steps ] ++ [ (negate (hw z), yy (-1) z) | z <- reverse zs ]
    steps = [ i2d k / 5 - 1 | k <- [0 .. 10 :: Int] ]
    zs = [ i2d k / i2d nr | k <- [1 .. nr] ]
    edge | q == 0 = Blank
         | q == 3 = Color rimCol (thickPath 0.9 ring0)
         | otherwise = Color rimCol (Line ring0)
      where rimCol = colA 217 (fade (mixCol lit (255, 244, 220) 0.35))
            ring0 = [ (f x, f y) | (x, y) <- rim ++ take 1 rim ]
    metal w x = col (fade (rampCol [(0, (104, 72, 34)), (0.35, (248, 216, 150)), (0.6, (196, 146, 72)), (1, (92, 62, 30))] ((x + w) / (2 * w))))
    rod r w y0 y1 = meshFill (pick 1 2 4 5) 1 (const r) (\_ z -> y0 + (y1 - y0) * z) (\x _ -> metal w x)
    stand = case lSt p of
      0 -> Pictures [ Color (col (fade c)) (thickLine 3.4 (f (x * 0.1), f (b + 0.02)) (f x, if x == 0 then -3 else 0.5)) | (x, c) <- [(0, (84, 54, 34)), (-0.19, (150, 102, 64)), (0.19, (122, 80, 50))] ]
      1 -> Pictures [rod 0.013 0.018 (b - 0.04) (-0.01), Pictures [ slice i | i <- [0 .. ne - 1] ], if q < 2 then Blank else Color (withA 0.35 (col (fade (255, 240, 205)))) (oval (-2) (-0.8) 12 1.6)]
      _ -> Pictures [rod 0.012 0.016 (b - 0.04) (b + 0.06), meshFill (pick 3 5 8 14) (pick 1 3 5 8) (quad 0.045 0.17 0.1) (\u z -> quad th (th * 0.45) 0.012 z + (1 - u * u) * 0.011 * z) (\x _ -> col (fade (rampCol [(0, (98, 104, 108)), (0.35, (206, 208, 204)), (1, (84, 88, 94))] ((x + 0.12) / 0.25))))]
    th = min (-0.03) (b + 0.045)
    quad a c e z = (1 - z) * (1 - z) * a + 2 * z * (1 - z) * c + z * z * e
    ne = pick 2 6 10 18 :: Int
    slice i | q == 0 = if i == 0 then Color (metal 0.16 (-0.04)) (oval 0 0 15.5 3) else Blank
            | otherwise = let { a0 = pi * i2d i / i2d ne; a1 = pi * i2d (i + 1) / i2d ne; x0 = negate 0.155 * cos a0; x1 = negate 0.155 * cos a1 }
                          in Color (metal 0.16 ((x0 + x1) / 2)) (Polygon [(f x0, f (-0.03 * sin a0)), (f x1, f (-0.03 * sin a1)), (f x1, f (0.03 * sin a1)), (f x0, f (0.03 * sin a0))])

fineOf :: Float -> Int                        -- 画面での大きさ → 絵の細かさ
fineOf s | s < 34 = 0
         | s < 80 = 1
         | s < 170 = 2
         | otherwise = 3

lampFade :: RGB -> Double -> Lamp -> Float -> Float -> Float -> Picture   -- 濃さ al だけ、地の色 bg へうすめる
lampFade bg al p x y s = Translate x y (Scale (s / 100) (s / 100) (paintLamp (fineOf s) (\c -> mixCol bg c al) p))

data Put = Put { uLamp :: !Lamp, uX, uY, uS :: !Float, uAl :: !Double }   -- 壁の前に置くランプ 1 個（場所、大きさ、濃さ）

put :: Lamp -> Float -> Float -> Float -> Put
put p x y s = Put p x y s 1

-- しっくいの壁と木の棚（fl = 棚の面の高さ）に、ランプを置く。壁と棚に広がるあかりは、枠の外にはみ出さない
wallBox :: Box -> Maybe Float -> [Put] -> Picture
wallBox bx fl ps = Pictures (wallBack bx fl ps : [ lampFade wallC (uAl u) (uLamp u) (uX u) (uY u) (uS u) | u <- ps ])

wallBack :: Box -> Maybe Float -> [Put] -> Picture     -- 壁とあかりだけ
wallBack (x, y, w, h) fl ps
  | w < 8 || h < 8 = Blank
  | otherwise = case fl of
      Just q | q > y + 8 && q < y + h - 2 -> Pictures [ glowImage (x, y, w, q - y) (52, 60, 67) (mixCol (52, 60, 67) (76, 85, 91) (f2d ((q - y) / h))) ps
                                                      , glowImage (x, q, w, y + h - q) (122, 86, 58) (70, 48, 34) ps, Color (colA 64 (255, 220, 170)) (rectTL x q w 1.5) ]
      _ -> glowImage (x, y, w, h) (52, 60, 67) (76, 85, 91) ps

-- 上の色 top から下の色 end へ変わる面に、ランプのあかりを足した絵
glowImage :: Box -> RGB -> RGB -> [Put] -> Picture
glowImage (x, y, w, h) top end ps = imageAt iw ih x y w h (pixelImage iw ih 1 (\i j -> let k = 3 * (j * iw + i) in (w8 (U.unsafeIndex buf k), w8 (U.unsafeIndex buf (k + 1)), w8 (U.unsafeIndex buf (k + 2)))))
  where
    k0 = if w * h > 260000 then 5 else 4 :: Float      -- 1 画素の大きさ（なめらかな面なので、粗くてよい）。縦横の画素数は偶数にそろえる
    iw = 2 * max 1 (ceiling (w / k0 / 2)) :: Int
    ih = 2 * max 1 (ceiling (h / k0 / 2)) :: Int
    (sx, sy) = (w / i2f iw, h / i2f ih)
    buf = U.create $ do                       -- 赤・緑・青の順。あかりは足し算で明るくする
      m <- M.new (3 * iw * ih)
      forM_ [0 .. ih - 1] $ \j -> do
        let (r, g, b) = mixCol top end ((i2d j + 0.5) / i2d ih)
        forM_ [0 .. iw - 1] $ \i -> let k = 3 * (j * iw + i) in M.unsafeWrite m k r >> M.unsafeWrite m (k + 1) g >> M.unsafeWrite m (k + 2) b
      forM_ ps $ \u -> do
        let { p = uLamp u; s = uS u; lum = d2f (lLum p * uAl u); my = uY u + d2f (lHs p / 2 - lHt p) * s }
        glow m (lightCol (lWm p)) (uX u) my (0.78 * s) (0.78 * s) (\r -> let v = (r * 0.78 - 0.05) / 0.73 in lum * (if v < 0 then 0.5 else if v < 0.35 then 0.5 - 0.3 * v / 0.35 else 0.2 * (1 - v) / 0.65)) (uY u)
        glow m (lightCol (lWm p)) (uX u) (uY u + 0.015 * s) (0.6 * s) (0.078 * s) (\r -> 0.55 * lum * min 1 ((1 - r) * 0.6 / 0.58)) 1e9
      pure m
    glow :: M.MVector s Float -> RGB -> Float -> Float -> Float -> Float -> (Float -> Float) -> Float -> ST s ()
    glow m (r, g, b) cx cy rx ry f yMax = forM_ [max 0 (toI ((cy - ry - y) / sy)) .. min (ih - 1) (toI ((min (cy + ry) yMax - y) / sy))] $ \j -> do
      let !v = (y + (i2f j + 0.5) * sy - cy) / ry
          go !i | i > iHi = pure ()
                | otherwise = do
                    let !q = (x + (i2f i + 0.5) * sx - cx) / rx
                        !d = q * q + v * v
                    when (d < 1) $ do
                      let { !a = f (sqrt d); k = 3 * (j * iw + i) }
                      add k (a * r) >> add (k + 1) (a * g) >> add (k + 2) (a * b)
                    go (i + 1)
          add k e = M.unsafeRead m k >>= \o -> M.unsafeWrite m k (o + e)
          iHi = min (iw - 1) (toI ((cx + rx - x) / sx))
      go (max 0 (toI ((cx - rx - x) / sx)))
    toI v = if isNaN v then 0 else max (-1) (min 100000 (floor v)) :: Int

-- 画像 pic（pixelImage で作った iw × ih 画素）を、左上 (x, y)・大きさ w × h に置く
imageAt :: Int -> Int -> Float -> Float -> Float -> Float -> Picture -> Picture
imageAt iw ih x y w h pic = Translate (x + w / 2) (y + h / 2) (Scale (w / i2f iw) (negate h / i2f ih) pic)

w8 :: Float -> Word8
w8 v = fromIntegral (c8 v)

px8 :: RGB -> (Word8, Word8, Word8)
px8 (r, g, b) = (w8 r, w8 g, w8 b)

heatCol :: Double -> RGB                      -- 低い（夕方の壁の色）→ 高い（あかりの色）
heatCol v = if t < 0.5 then mixCol (44, 52, 62) (150, 92, 62) (t * 2) else mixCol (150, 92, 62) (255, 214, 138) (t * 2 - 1)
  where t = clampv v 0 1

-- ---- 植えた答え：ことばごとの、部品の点数（この教材で決めた模型。人についての事実ではない）。項目ごとの合計は 0
frameSel :: Float -> RGB -> Box -> Picture    -- えらばれた枠
frameSel sw c (x, y, w, h) = Color (col c) (frameTL sw x y w h)

dashPath :: Float -> [(Float, Float)] -> Picture   -- 点線の折れ線
dashPath sw ps = Pictures (zipWith (dashLine sw) ps (drop 1 ps))
