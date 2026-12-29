-- ============================================
-- 15 本当に良くなったか（A/B テスト）─ 直したランプ B は、もとの A より満足されている？　来た人を A と B に分けて、満足の平均をくらべる。
-- z = 平均の差 ÷ その差のふらつき。|z| が 1.96 をこえたら「差がある」と言うことにすれば、本当は差がないのにまちがえる割合は 5 %。ただし、見るのが最後の 1 回だけなら。
-- 途中で何度ものぞいて、こえたところで「差がある！」とやめると、まちがいはどんどんふえる（10 回のぞくと約 19 %）。
-- 直し方の 1 つ：のぞく回数に合わせて線を高くする（10 回なら 2.555）。はじめに「何回見るか」を決めておくのが大事。
-- ← → のぞく回数　C 線を高くする　D 本当の差　スペース やり直す　A 自動　R 最初から　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', intercalate)
import Data.Maybe (fromMaybe, isJust)
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word32, Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

looks :: [Int]                                -- のぞく回数
looks = [1, 2, 5, 10, 20]

line1 :: Double                               -- 1 回だけ見るときの線
line1 = 1.96

lineK :: [Double]                             -- 回数ごとに、まちがい全体を 5 % にする線の高さ（自己テストで計算して確かめる）
lineK = [1.96, 2.178, 2.413, 2.555, 2.672]

nMax, tests :: Int                            -- 1 回のテストの人数（A・B それぞれ）、★ くり返すテストの数
nMax = 400
tests = 400

gap15 :: Double                               -- ★ D で入れる本当の差（満足のふらつきを 1 としたとき）
gap15 = 0.28

-- n 回の A/B テスト。1 回のテストの z の歩み（k 回分）。A の満足 ~ 平均 0、B ~ 平均 d、ふらつき 1（合成の評価）
-- m 人ずつの差の合計は、平均 m·d・分散 2m の正規分布
manyTests :: Int -> Int -> Double -> Int -> [Vec]
manyTests n k d seed = withSeed (seed * 1009 + 5) (mapR (const (fmap walk (randnV k))) [1 .. n])
  where
    m = i2d nMax / i2d k
    walk e = U.imap (\i s -> s / sqrt (2 * m * i2d (i + 1))) (U.postscanl' (\s z -> s + (m * d + sqrt (2 * m) * z)) 0 e)

lookAtK :: Int -> [Int]                       -- 20 等分した時刻のうち、k 回だけ見る
lookAtK k = [ (20 `div` max 1 k) * i - 1 | i <- [1 .. k] ]

stopAt :: Int -> Double -> Vec -> Maybe Int   -- こえたら、そこでやめる
stopAt k line z = headOr Nothing [ Just i | i <- lookAtK k, abs (ix z i) > line ]

rateOf :: [Vec] -> Int -> Double -> Double
rateOf sim k line = i2d (length (filter (isJust . stopAt k line) sim)) / i2d (max 1 (length sim))

-- まちがいの割合の計算：まだこえていない分の確率を、1 回分ずつ先へ送る（数値積分。幅 h）
exactRate :: Int -> Double -> Double -> Double
exactRate k line h = 1 - U.foldl' (+) 0 (go 1 (cut 1 (U.generate n (normPdf . at)))) * h
  where
    m = ceilI ((line * sqrt (i2d k)) / h) + 2
    n = 2 * m + 1
    at i = i2d (i - m) * h
    ker = U.generate (floorI (6 / h) + 1) (\d -> normPdf (i2d d * h) * h)
    nk = U.length ker
    cut :: Int -> Vec -> Vec
    cut j = U.imap (\i v -> v * clampv ((line * sqrt (i2d j) - abs (at i)) / h + 0.5) 0 1)
    go :: Int -> Vec -> Vec
    go j f | j >= k = f
           | otherwise = go (j + 1) (cut (j + 1) (U.generate n (\i -> spread f i (max 0 (i - nk + 1)) (min (n - 1) (i + nk - 1)) 0)))
    spread :: Vec -> Int -> Int -> Int -> Double -> Double
    spread f !i !j !hi !s | j > hi = s
                          | otherwise = spread f i (j + 1) hi (s + U.unsafeIndex f j * U.unsafeIndex ker (abs (i - j)))

rates1, ratesK :: [Double]                    -- のぞく回数ごとの、まちがいの割合（線はいつも 1.96／回数に合わせた線）
rates1 = [ exactRate k line1 0.1 | k <- looks ]
ratesK = [ exactRate k l 0.1 | (k, l) <- zip looks lineK ]

data World = World { wLook :: !Int, wFixed, wReal :: !Bool, wSeed, wStage :: !Int, wSim :: [Vec], wProg, wClock :: !Double, wAuto :: !Bool }

start15 :: World
start15 = run15 (World 3 False False 1 0 [] 0 0 True)

run15 :: World -> World
run15 w = w { wSim = forceList (manyTests tests 20 (if wReal w then gap15 else 0) (wSeed w)), wProg = 0, wClock = 0 }

lookK :: World -> Int
lookK w = at' looks (wLook w) 1

lineOf :: World -> Double
lineOf w = if wFixed w then at' lineK (wLook w) line1 else line1

main :: IO ()
main = runSketch (sketch "110-15 A/B test" start15)
  { skBack  = col walnutC
  , skStart = \_ -> printSelfTest selfTest >> pure start15
  , skStep  = \_ dt w -> pure (step (secs dt) w)
  , skDraw  = draw
  , skEvent = event }

step :: Double -> World -> World
step dt w0
  | not (wAuto w && wClock w > 7) = w
  | otherwise = let { s = (wStage w + 1) `mod` 5; (l, f, r) = at' scenes s (3, False, False) } in run15 w { wStage = s, wLook = l, wFixed = f, wReal = r, wSeed = if s == 0 then wSeed w + 1 else wSeed w }
  where w = w0 { wClock = wClock w0 + dt, wProg = min 20 (wProg w0 + dt * 5) }
        scenes = [(3, False, False), (0, False, False), (4, False, False), (3, True, False), (3, True, True)]

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Did it really get better? Peeking on the way adds false alarms"
      ("left/right: looks (" ++ show (lookK w) ++ ")   C: raise the line (" ++ onOff (wFixed w) ++ ")   D: a real difference (" ++ onOff (wReal w) ++ ")   space: run again   A: auto " ++ onOff (wAuto w) ++ "   R: restart   S: save")
  , drawPaths w 66 128 (w1 - 34) h1
  , drawLamps w 32 (218 + h1) w1 (envH env - 264 - h1)
  , drawBars w x 128 wd (envH env * 0.4)
  , drawCount w (x - 26) (208 + envH env * 0.4) (wd + 26)
  , footNote env ("Synthetic (means and spread only). " ++ (if wReal w then "The real difference is " ++ fmtN gap15 2 else "In this world A and B do not differ"))
  , drawSelfTest env selfTest ]
  where w1 = envW env * 0.56
        h1 = envH env * 0.5
        x = 98 + w1
        wd = envW env - x - 32

drawPaths :: World -> Float -> Float -> Float -> Float -> Picture
drawPaths w x y wd h = Pictures
  [ plotAxes g "z of 60 repeated A/B tests (one line = one test)" "people seen (in each of A, B) ->" [0, 100, 200, 300, 400] [-4, -2, 0, 2, 4]
  , Color (colA 60 glowC) (Pictures [ Line [(px i, y), (px i, y + h)] | i <- lookAtK k ])
  , Pictures [ Color (colA 77 mistC) (Line (path 20 z)) | (z, False, _) <- runs, seen > 1 ]
  , Pictures [ Color (col hitC) (Pictures [polyline 1.8 (path (s + 1) z), circleAt (px s) (gY g (ix z s)) 9]) | (z, True, s) <- runs ]
  , Color (col clayC) (Pictures [ lineW 2.5 (x, gY g v) (x + wd, gY g v) | v <- [c, negate c] ]), txt 14 clayC (x + 8) (gY g c - 8) ("line +-" ++ trim (fmtN c 3))
  , txt 14 glowC x (y + h + 60) "| = a look", legDot hitC (x + 140) (y + h + 60) "crossed: stopped and said \"different!\"" ]
  where
    g = G x y wd h 0 (i2d nMax) (-4.6) (if wReal w then 7 else 4.6)
    (k, c) = (lookK w, lineOf w)
    hitC = if wReal w then okC else badC
    seen = floorI (wProg w)                   -- ここまで進んだ
    px i = gX g (i2d ((i + 1) * nMax) / 20)
    path n z = [ (px i, gY g v) | (i, v) <- zip [0 .. min seen n - 1] (U.toList z) ]
    runs = [ (z, maybe False (< seen) s, fromMaybe 0 s) | z <- take 60 (wSim w), let s = stopAt k c z ]
    trim s = if take 1 (reverse s) == "0" then take (length s - 1) s else s

drawLamps :: World -> Float -> Float -> Float -> Float -> Picture
drawLamps w x y wd h = Pictures
  [ txt 14 mistC x (y - 8) "A: the old lamp", txt 14 glowC x2 (y - 8) "B: the improved lamp", one x [0.7, 0.3, 0.45, 0.35, 0.85, 0.75], one x2 [0.85, 0.45, 0.5, 0.45, 0.95, 0.85]
  , txt 14 dimC (x + hw * 0.5) (y + 26) "test no. 1", txt 14 inkC (x + hw * 0.5) (y + 50) (show n ++ " people")
  , txt 14 dimC (x2 + hw * 0.5) (y + 26) "gap B - A", txt 14 inkC (x2 + hw * 0.5) (y + 50) (plusN (z * sqrt (2 / i2d n)) 2 ++ " (z " ++ fmtN z 1 ++ ")") ]
  where
    hw = wd / 2 - 6
    x2 = x + wd / 2 + 6
    i = max 0 (min 19 (floorI (wProg w) - 1))
    n = ((i + 1) * nMax) `div` 20
    z = ix (headOr (U.replicate 20 0) (wSim w)) i
    one a u = wallBox (a, y, hw, h) (Just (y + h - 32)) [put (lampOfU (U.fromList u)) (a + hw * 0.28) (y + h - 22) (h * 0.86)]

drawBars :: World -> Float -> Float -> Float -> Float -> Picture
drawBars w x y wd h = Pictures
  [ plotAxes g "false alarms when A = B (computed)" "" [] [0, 0.1, 0.2, 0.3]
  , Pictures [ Pictures [ Color (colA (if on then 255 else 120) badC) (rectTL (px + bw * 0.12) (gY g a) (bw * 0.36) (y + h - gY g a)), Color (colA (if on then 255 else 120) okC) (rectTL (px + bw * 0.52) (gY g b) (bw * 0.36) (y + h - gY g b))
                        , txtC 14 inkC (px + bw * 0.3) (gY g a - 6) (fmtN (100 * a) 0 ++ "%"), txtC 14 (if on then glowC else dimC) (px + bw / 2) (y + h + 19) (show k) ]
             | (i, (k, (a, b))) <- zip [0 ..] (zip looks (zip rates1 ratesK)), let { px = x + i2f i * bw; on = i == wLook w } ]
  , Color (col clayC) (dashLine 1.5 (x, gY g 0.05) (x + wd, gY g 0.05)), txt 14 clayC (x + 6) (gY g 0.05 - 34) "5 %"
  , txtR 14 dimC (x + wd) (y + h + 38) "number of looks", legSq badC x (y + h + 60) "line always 1.96", legSq okC (x + 205) (y + h + 60) "line raised" ]
  where g = G x y wd h 0 5 0 0.3
        bw = wd / 5

drawCount :: World -> Float -> Float -> Float -> Picture
drawCount w x y wd = Pictures
  [ boardBox x y wd 128, txt 14 dimC (x + 14) (y + 26) ("run " ++ show tests ++ " tests in this way:")
  , txt 20 (if wReal w || r <= 0.08 then okC else badC) (x + 14) (y + 60) (fmtN (100 * r) 1 ++ " % say \"different\"")
  , txt 14 inkC (x + 14) (y + 88) (if wReal w then "(there is a difference: correct)" else "(there is none: all false alarms)")
  , txt 14 dimC (x + 14) (y + 112) ("people used, mean " ++ fmtN used 0 ++ " / " ++ show nMax)
  , para x (y + 152) wd dimC (if wReal w then "The raised line still finds a real difference. An early answer means an early stop: the good side of looking" else "Wait long enough and \"different\" will appear. Decide first when and how often to look") ]
  where
    (k, c) = (lookK w, lineOf w)
    r = rateOf (wSim w) k c
    used = meanOf [ i2d (maybe 20 (+ 1) (stopAt k c z) * nMax) / 20 | z <- wSim w ]

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just KR -> pure w { wLook = min 4 (wLook w + 1), wAuto = False }
  Just KL -> pure w { wLook = max 0 (wLook w - 1), wAuto = False }
  Just (KC 'c') -> pure w { wFixed = not (wFixed w), wAuto = False }
  Just (KC 'd') -> pure (run15 w { wReal = not (wReal w), wAuto = False })
  Just (KC ' ') -> pure (run15 w { wSeed = wSeed w + 1, wAuto = False })
  Just (KC 'a') -> pure w { wAuto = not (wAuto w), wClock = 0 }
  Just (KC 'r') -> pure start15
  Just (KC 's') -> saveSvg "ab_test" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. ← → でのぞく回数を 1 回から 20 回にすると、赤い線は何本にふえる？
-- 2. C で線を高くすると、まちがいは何 % にもどる？
-- 3. D で本当の差を入れよう。線を高くすると見つけにくくなる？　使う人数は？
-- 4. ★ gap15 を 0.1 にすると、「差がある」と言える割合は？　「差があると言えない」は「差がない」と同じ？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("最後に 1 回だけ見るなら、まちがいは約 5 %（4000 回で " ++ fmtN (100 * r 0) 1 ++ " %）", near (r 0) 0.05 0.012 && near (at' rates1 0 0) 0.05 0.001)
  , ("10 回のぞくと約 19 %、20 回で約 25 %（" ++ fmtN (100 * r 3) 1 ++ " %、" ++ fmtN (100 * r 4) 1 ++ " %）", near (r 3) 0.193 0.025 && near (r 4) 0.248 0.03 && r 3 > 3 * 0.05)
  , ("くり返しの割合と、計算の割合が合う（どの回数でも 3 % 以内）", length rs == 5 && and (zipWith (\v e -> near v e 0.03) rs rates1) && and (zipWith (\a b -> b > a + 0.02) rates1 (drop 1 rates1)))
  , ("回数に合わせて線を高くすると、どの回数でも 5 % にもどる（計算 " ++ intercalate "・" [ fmtN (100 * v) 1 | v <- ratesK ] ++ "）", all (\v -> near v 0.05 0.001) ratesK && and [ near (rateOf sim k l) 0.05 0.015 | (k, l) <- zip looks lineK ])
  , ("本当に差があるとき：線を高くして 10 回のぞくと、見つける割合は少し下がる（" ++ fmtN (100 * p1) 0 ++ " → " ++ fmtN (100 * p2) 0 ++ " %）が、使う人数は平均 " ++ fmtN (100 * n2) 0 ++ " % ですむ", p2 < p1 && p2 > p1 - 0.2 && n2 < 0.8)
  , ("差がないとき、z は平均 0・分散 1", near (meanOf zs) 0 0.06 && near (varOf zs) 1 0.1) ]
  where
    sim = manyTests 4000 20 0 151
    rs = [ rateOf sim k line1 | k <- looks ]
    r i = at' rs i 0
    ds = manyTests 2000 20 gap15 152
    p1 = rateOf ds 1 line1
    p2 = rateOf ds 10 (at' lineK 3 0)
    n2 = meanOf [ i2d (maybe 20 (+ 1) (stopAt 10 (at' lineK 3 0) z)) / 20 | z <- ds ]
    zs = [ ix z 19 | z <- sim ]

-- ==================================================
-- ここから下は「ランプ工房の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（工房のランプ：くるみの木、電球のあかり、真ちゅう、夕方のしっくいの壁）
type Vec = U.Vector Double                    -- 数の列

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

ceilI :: Double -> Int
ceilI v = ceiling (clampv v (-1e15) 1e15)

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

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

plusN :: Double -> Int -> String              -- プラスのときは + を付ける
plusN v d = (if v > 0 then "+" else "") ++ fmtN v d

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

mapR :: (a -> R b) -> [a] -> R [b]            -- 前から順に引いて、結果を集める
mapR f = go []
  where go acc xs = case xs of
          [] -> pure (reverse acc)
          (x : rest) -> f x >>= \y -> y `seq` go (y : acc) rest

-- ---- 統計の小さな道具
varV :: Vec -> Double                         -- 分散（個数で割る）
varV a = let m = meanV a in if U.null a then 0 else U.foldl' (\s v -> s + (v - m) * (v - m)) 0 a / i2d (U.length a)

varOf :: [Double] -> Double
varOf = varV . U.fromList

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

-- ---- ガウス過程の道具（なめらかな関数の推定。値と、自信のなさ）
normPdf :: Double -> Double
normPdf z = exp (negate (z * z) / 2) / sqrt (2 * pi)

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
