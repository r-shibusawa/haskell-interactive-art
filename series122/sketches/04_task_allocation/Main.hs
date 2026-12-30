-- ============================================
-- 04 だれが何をする ─ 小さな腰かけを 1 つ作る、8 つの仕事。人とロボットには得意なものがあり、順番の決まりもある。
-- 2 人の分け方は 2 の 8 乗（ロボットにはできない仕事があるので、もっと少ない）。全部の分け方について、いちばん早い並べ方を総当たりでさがす。
-- 「いちばん早い」だけなら、人の好きな仕事もロボットへ行く。人の「やりたい」を点に入れると、少しおそくても、好きな仕事が人に残る。
-- 仕事の秒と「やりたい」は、この教材で決めた合成の数。工具は 1 人が 1 つずつ使い、途中で止めない。
-- 仕事をクリック 担当を入れかえ　W その仕事をやりたい　← → やりたいの重み　B いちばんよい分け方　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Exception (evaluate)
import Data.Bits (setBit, shiftR, testBit, xor, (.|.))
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (find, findIndex, foldl')
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

data Job = Job { jName :: String, jHuman, jRobot :: !Double, jPre :: [Int], jLiked :: !Bool }

jobs :: [Job]                                 -- ★ 名前、人の秒、ロボットの秒（0 = できない）、先にすませる仕事、やりたい
jobs =
  [ Job "cut seat" 7 4 [] False, Job "cut legs" 8 4 [] False, Job "sand seat" 9 6 [0] True, Job "sand legs" 8 6 [1] False
  , Job "drill holes" 6 3 [2] False, Job "carve it" 10 7 [2] True, Job "assemble" 7 9 [3, 4] True, Job "oil it" 5 0 [5, 6] False ]

nJob :: Int
nJob = length jobs

type Who = [Int]                              -- 仕事ごとの担当（0 人、1 ロボット）
data Plan = Plan { pWho :: Who, pEnd :: !Double, pStart :: [Double] }

durOf :: Int -> Job -> Double
durOf r j = if r == 1 then jRobot j else jHuman j

-- ---- 1 つの分け方について、順番の決まりを守る並べ方を全部ためして、いちばん早いものを返す
planOf :: Who -> Plan
planOf who = let (t, s) = go 0 0 (0, 0) zeros zeros (1e9, zeros) in Plan who t (U.toList s)
  where
    dur = U.fromList (zipWith durOf who jobs)
    pre = V.fromList (map jPre jobs)
    whoV = U.fromList who
    zeros = U.replicate nJob 0 :: U.Vector Double
    tailV = U.fromList (tails' 0) :: U.Vector Double      -- その仕事から終わりまでに、少なくともかかる時間
    tails' i = if i >= nJob then [] else tailOf i : tails' (i + 1)
    tailOf i = dur U.! i + maxOf (0 : [ tailOf k | (k, j) <- ixs jobs, i `elem` jPre j ])
    go :: Int -> Double -> (Double, Double) -> U.Vector Double -> U.Vector Double -> (Double, U.Vector Double) -> (Double, U.Vector Double)
    go mask t free@(f0, f1) st en best
      | t >= fst best = best
      | mask == 2 ^ nJob - 1 = (t, st)
      | otherwise = foldl' try1 best [0 .. nJob - 1]
      where
        try1 b i
          | testBit mask i || not (all (testBit mask) ps) || t0 + tailV U.! i >= fst b = b
          | otherwise = go (setBit mask i) (max t e) (if r == 0 then (e, f1) else (f0, e)) (st U.// [(i, t0)]) (en U.// [(i, e)]) b
          where { ps = pre V.! i; r = whoV U.! i; t0 = foldl' (\m p -> max m (en U.! p)) (if r == 0 then fst free else snd free) ps; e = t0 + dur U.! i }

table :: [Plan]                               -- できる分け方を全部
table = [ planOf who | m <- [0 .. 2 ^ nJob - 1 :: Int], let who = [ if testBit m i then 1 else 0 | i <- [0 .. nJob - 1] ], and (zipWith (\r j -> r == 0 || jRobot j > 0) who jobs) ]

fastest :: Double
fastest = minOf (map pEnd table)

sad :: Who -> [Bool] -> Int                   -- やりたいのに、ロボットへ行った仕事の数
sad who fond = length [ () | (1, True) <- zip who fond ]

chooseP :: [Bool] -> Double -> Plan
chooseP fond wish = case table of { [] -> planOf (map (const 0) jobs); (p0 : ps) -> foldl' better p0 ps }
  where
    cost p = pEnd p + wish * i2d (sad (pWho p) fond)
    better b q | cost q < cost b - 1e-9 || abs (cost q - cost b) < 1e-9 && sad (pWho q) fond < sad (pWho b) fond = q
               | otherwise = b

data World = World { plan :: !Plan, fonds :: ![Bool], wish :: !Double, best :: !Plan, sel :: !Int, clock :: !Double, turn, held :: !Int, auto :: !Bool }

start04 :: World
start04 = World b f 0 b 5 0 0 0 True where { f = map jLiked jobs; b = chooseP f 0 }

solve, useBest :: World -> World
solve w = w { best = chooseP (fonds w) (wish w) }
useBest w = w { plan = best w }

main :: IO ()
main = runSketch (sketch "122-04 Who does what?" start04)
  { skBack = col buna
  , skStart = \_ -> printSelfTest selfTest >> evaluate start04
  , skStep = \_ dt w -> evaluate (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "task-allocation" env (scene env w) >> pure w
      k -> evaluate (onEvent env ev k w) }

step :: Double -> World -> World
step dt w0 = if auto w && k /= turn w then useBest (solve w { turn = k, wish = at' [0, 1.5, 3, 6] k 0 }) else w
  where { w = w0 { clock = clock w0 + dt }; k = floorI (clock w / 5) `mod` 4 }

scene :: Env -> World -> Picture
scene env w = screen env "Who does what?" "click a job: swap who does it   W the human likes it   LEFT RIGHT weight of likes   B best split   A auto   R restart   S save" "The seconds of each job were made up for this lesson" (auto w) b (shop b w) (side env w)
  where (b, _) = stage env 0.62

nowT :: World -> Double                       -- 時間表の中の今（くり返す）
nowT w = fmod (clock w * 4) (pEnd (plan w) + 6)

cardAt :: Box -> [(Float, Float)]             -- 札のまん中
cardAt (x, y, w, h) = [ (x + p * w, y + 34 + q * h * 0.6) | (p, q) <- [(0.12, 0.2), (0.12, 0.6), (0.32, 0.2), (0.32, 0.6), (0.53, 0.42), (0.53, 0.08), (0.72, 0.5), (0.89, 0.26)] ]

cardW, cardH :: Box -> Float
cardW (_, _, w, _) = min 118 (w * 0.155)
cardH _ = 78

cards :: Box -> [Box]
cards b = [ (cx - cardW b / 2, cy - cardH b / 2, cardW b, cardH b) | (cx, cy) <- cardAt b ]

shop :: Box -> World -> [Picture]
shop b@(x, y, w, h) wd =
  wallBg b (y + h * 0.66) : [ link (at' ps p (0, 0)) (at' ps i (0, 0)) | (i, j) <- ixs jobs, p <- jPre j ]
  ++ [ card i j r s c | (i, (j, r, s, c)) <- ixs (zip4' jobs who (pStart (plan wd)) (cards b)) ]
  ++ [ boxA 255 (150, 112, 74) (mx - w * 0.2) ty 14 (fy - ty), boxA 255 (150, 112, 74) (mx + w * 0.2 - 14) ty 14 (fy - ty), personSide (mx - w * 0.27) fy (h * 0.31) (mx - w * 0.13 + mv 0) (ty - 12) 1 0.12
     , robotSide (mx + w * 0.27) fy (h * 0.31) (mx + w * 0.13 + mv 1) (ty - 12) (-1) (not (idle 1)), plank bunal (mx - w * 0.22) ty (w * 0.44) 13, plank (if u > 0.95 then (196, 130, 70) else bunal) (mx - 38) (ty - 46 * max 0.3 u - 8) 76 9 ]
  ++ (if now > at' (pStart (plan wd)) 6 0 then [ capSeg 255 7 bunad (mx - 28) (ty - 40) (mx - 34) (ty - 3), capSeg 255 7 bunad (mx + 28) (ty - 40) (mx + 34) (ty - 3) ] else [])
  ++ [ say "free hands" (mx - w * 0.27) (y + h * 0.65) akad 14 C | idle 0 ] ++ [ say "free hands" (mx + w * 0.27) (y + h * 0.65) tetsud 14 C | idle 1 ]
  where
    ps = cardAt b
    (cw, ch) = (cardW b, cardH b)
    who = pWho (plan wd)
    now = nowT wd
    zip4' as bs cs ds = [ (a, q, c, d) | ((a, q), (c, d)) <- zip (zip as bs) (zip cs ds) ]
    link (ax, ay) (cx, cy)
      | abs (ax - cx) < cw = let sg = signum (cy - ay) in arrowTo ax (ay + (if abs (ay - cy) > ch then ch * 0.5 else 0) * sg) cx (cy - ch * 0.5 * sg - 2) bunad 3 11
      | otherwise = arrowTo (ax + cw / 2) ay (cx - cw / 2 - 2) cy bunad 3 11
    card i j r s (l, t, bw, bh) = Pictures (
      [ roundA 255 oudo 11 (l - 4) (t - 4) (bw + 8) (bh + 8) | i == sel wd ]
      ++ [ roundA 255 (if r == 1 then tetsu else aka) 8 l t bw bh, roundA 255 panelc 5 (l + 5) (t + 5) (bw - 10) (bh - 10) ]
      ++ [ roundA 255 (if r == 1 then tetsul else akal) 5 (l + 5) (t + 5) ((bw - 10) * d2f (clampv ((now - s) / d) 0 1)) (bh - 10) | now > s ]
      ++ [ sayFit (jName j) cx (cy - 12) ink 14 C (bw - 14), say ("H " ++ fmtN (jHuman j) 0) (cx - 8) (cy + 8) (if r == 1 then dimc else akad) 14 R, say (if jRobot j > 0 then "R " ++ fmtN (jRobot j) 0 else "R no") (cx + 8) (cy + 8) (if r == 1 then tetsud else dimc) 14 L ]
      ++ [ say "likes it" cx (cy + 27) akad 14 C | at' (fonds wd) i False ])
      where { d = durOf r j; cx = l + bw / 2; cy = t + bh / 2 }
    (fy, mx, ty) = (y + h * 0.985, x + w * 0.5, y + h * 0.86)
    idle r = null [ () | (j, q, s) <- zip3 jobs who (pStart (plan wd)), q == r, now >= s, now < s + durOf r j ]
    mv r = if idle r then 0 else 9 * d2f (sin (clock wd * 7 + i2d r))
    u = i2f (length [ () | (j, q, s) <- zip3 jobs who (pStart (plan wd)), now >= s + durOf q j ]) / i2f nJob

knobs :: Env -> [Knob]
knobs env = [ Knob (x + 20) (y + 94 + h * 0.47 + 100) (w - 40) 0 10 ] where (_, (x, y, w, h)) = stage env 0.62

side :: Env -> World -> Picture
side env wd = Pictures (
  [ sheet x y w h ("This split takes " ++ fmtN (pEnd p) 0 ++ " s"), say ("fastest " ++ fmtN fastest 0 ++ " s") (x + w - 16) (y + 25) dimc 14 R
  , laneChart (x + 14) (y + 42) (w - 30) (h * 0.2) 50 [ Bar r s (s + durOf r j) (jName j) i | (i, (j, r, s)) <- ixs (zip3 jobs (pWho p) (pStart p)) ] (nowT wd)
  , plotAxes g "liked jobs lost to the robot" "finish time (s)" (map i2d [0 .. min 3 (max 1 (length (filter id (fonds wd)) + 1) - 1)]) [20, 30, 40, 50, 60] ]
  ++ [ dotA 110 bunad (gX g (sadX q + fmod (i2d i * 0.618) 1 * 0.5 - 0.25)) (gY g (pEnd q)) 5 | (i, q) <- ixs table ]
  ++ [ dotA 255 oudo (gX g (sadX (best wd))) (gY g (pEnd (best wd))) 19, dotA 255 ink (gX g (sadX p)) (gY g (pEnd p)) 11, say ("a dot = 1 of " ++ show (length table) ++ " splits, yellow = best") (x + 16) (gy g + gh g + 58) dimc 14 L ]
  ++ [ drawKnob k (held wd == 1) (wish wd) "weight of one like" (fmtN (wish wd) 1 ++ " s") | k <- knobs env ]
  ++ [ sayBox (if gain <= 1e-9 then "With this weight, no split is better than the present one." else "Press B: the score gets better by " ++ fmtN gain 1 ++ " s.") (x + 16) (gy g + gh g + 134) (w - 32) ink ])
  where
    (_, (x, y, w, h)) = stage env 0.62
    p = plan wd
    g = G { gx = x + 44, gy = y + 42 + h * 0.2 + 52, gw = w - 66, gh = h * 0.27, gx0 = -0.5, gx1 = 3.5, gy0 = 20, gy1 = 60 }
    sadX q = min 3.4 (i2d (sad (pWho q) (fonds wd)))
    cost q = pEnd q + wish wd * i2d (sad (pWho q) (fonds wd))
    gain = cost p - cost (best wd)

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start04
  ArrR -> solve m { wish = min 10 (wish w + 0.5) }
  ArrL -> solve m { wish = max 0 (wish w - 0.5) }
  Ch 'w' -> solve m { fonds = modifyAt (sel w) not (fonds w) }
  Ch 'b' -> useBest m
  _ | Just p <- clickOf env ev, Just i <- findIndex (inBox p) (cards (fst (stage env 0.62))) -> flipJob i m { sel = i }
  _ -> case knobEvent (knobs env) env ev (held w) of
    Grab i v -> setWish v m { held = i }
    Slide _ v -> setWish v w
    Drop -> w { held = 0 }
    NoKnob -> w
  where
    m = w { auto = False }
    setWish v q = let u = i2d (jsRound (v * 2)) / 2 in if u == wish q then q else solve q { wish = u }
    flipJob i q = if maybe True ((<= 0) . jRobot) (listToMaybe (drop i jobs)) then q else q { plan = planOf (modifyAt i (1 -) (pWho (plan q))) }

-- ---------- やってみよう ----------
-- 1. 札をクリックして、自分で最短をめざそう。式の答え（B）と何秒ちがう？
-- 2. 重みを上げて B。何秒おそくなると、好きな仕事が全部のこる？ それは高い？ 安い？
-- 3. 得意なほうに全部まかせると、いちばん早くなる？ 手があく人はだれ？
-- 4. jobs を、文化祭の準備に書きかえよう。「やりたい」は、だれがどうやって聞く？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("できる分け方は 2 の 7 乗（ロボットにできない仕事が 1 つ）", length table == 128)
  , ("どの予定も、先の仕事が終わってから始まる", and [ s >= at' (pStart q) p 0 + dur (pWho q) p - 1e-9 | q <- table, (j, s) <- zip jobs (pStart q), p <- jPre j ])
  , ("1 人が同時に 2 つの仕事をしない", and [ r /= r' || s >= s' + dur (pWho q) j - 1e-9 || s' >= s + dur (pWho q) i - 1e-9 | q <- table, let v = zip (pWho q) (pStart q), (i, (r, s)) <- ixs v, (j, (r', s')) <- take i (ixs v) ])
  , ("終わる時刻は、いちばん長い道と、1 人ぶんの合計より短くならない", and [ pEnd q >= low (pWho q) - 1e-9 | q <- table ])
  , ("重み 0 なら、いちばん早い分け方", map pEnd (take 1 picks) == [fastest])
  , ("重みを上げると、のこらない仕事はへり、時間はへらない", and (zipWith (\a b -> lost b <= lost a && pEnd b >= pEnd a - 1e-9) picks (drop 1 picks)) && map lost (take 1 picks) /= [0] && map lost (drop 5 picks) == [0])
  , ("でたらめに 3000 回ためしても、総当たりの答えより早くならない", lucky >= fastest - 1e-9 && lucky < fastest * 1.3) ]
  where
    fond = map jLiked jobs
    lost q = sad (pWho q) fond
    picks = [ chooseP fond w | w <- [0, 1, 2, 4, 8, 50] ]
    dur who i = maybe 0 (uncurry durOf) (listToMaybe (drop i (zip who jobs)))
    low who = let ls = foldl' (\acc (i, j) -> acc ++ [dur who i + maxOf (0 : [ at' acc p 0 | p <- jPre j ])]) [] (ixs jobs) in maxOf (ls ++ [ sumOf [ dur who i | (i, q) <- ixs who, q == r ] | r <- [0, 1] ])
    lucky = minOf (withSeed 4 (replicateR 3000 (do { who <- mapM (\j -> if jRobot j > 0 then rndInt 2 else pure 0) jobs; wander who (0, 0) Map.empty [0 .. nJob - 1] })))      -- でたらめな分け方と並べ方
    wander :: Who -> (Double, Double) -> Map.Map Int Double -> [Int] -> Rand Double
    wander who (f0, f1) en left
      | null left = pure (maxOf (Map.elems en))
      | otherwise = do
          let ok = [ i | i <- left, all (`Map.member` en) (jPre (at' jobs i (Job "" 0 0 [] False))) ]
          n <- rndInt (length ok)
          let { i = at' ok n 0; r = at' who i 0; t = maxOf ((if r == 0 then f0 else f1) : [ Map.findWithDefault 0 p en | j <- take 1 (drop i jobs), p <- jPre j ]); !e = t + dur who i }
          wander who (if r == 0 then (e, f1) else (f0, e)) (Map.insert i e en) (filter (/= i) left)

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（木工室：ブナの板、チョークの白、工房の赤 = 人、鉄の青 = ロボット、黄土 = 注意）
type RGB = (Float, Float, Float)

buna, bunal, bunad, panelc, ink, dimc, linec, aka, akad, akal, tetsu, tetsud, tetsul, oudo, oudod, skinc, hairc, legc, okc, badc, white0 :: RGB
buna = (224, 198, 160)                        -- 木の色（中・明・暗）
bunal = (240, 224, 198)
bunad = (176, 136, 92)
panelc = (252, 250, 243)                      -- チョークの白
ink = (48, 38, 32)                            -- 文字
dimc = (98, 82, 68)                           -- 小さい文字
linec = (221, 208, 187)
aka = (196, 66, 46)                           -- 工房の赤（人）
akad = (156, 40, 26)
akal = (246, 214, 203)
tetsu = (58, 98, 138)                         -- 鉄の青（ロボット）
tetsud = (30, 66, 104)
tetsul = (206, 220, 232)
oudo = (220, 156, 44)                         -- 黄土（注意）
oudod = (136, 86, 8)
skinc = (236, 196, 160)                       -- 人の絵の、はだ・髪・ズボン
hairc = (86, 62, 50)
legc = (92, 78, 72)
okc = (30, 104, 70)                           -- よい、だめ
badc = (150, 20, 90)
white0 = (255, 255, 255)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)
  where c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

mixCol :: RGB -> RGB -> Double -> RGB         -- 2 つの色のあいだ（t は 0〜1）
mixCol (a, b, c) (d, e, f) t = (m a d, m b e, m c f)
  where m p q = p + (q - p) * d2f (clampv t 0 1)

clampv :: Double -> Double -> Double -> Double   -- はさむ（NaN なら a に戻す）
clampv v a b = if isNaN v || v < a then a else if v > b then b else v

clampI :: Int -> Int -> Int -> Int
clampI v a b = max a (min b v)

sumOf :: [Double] -> Double                   -- 左から順に足す
sumOf = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

maxOf :: [Double] -> Double                   -- 最大（空なら 0）
maxOf xs = case xs of { [] -> 0; (y : ys) -> foldl' max y ys }

minOf :: [Double] -> Double                   -- 最小（空なら 0）
minOf = negate . maxOf . map negate

argMax :: [Double] -> Int                     -- 最大の番号（同点なら小さい番号。空なら 0）
argMax xs = case ixs xs of { [] -> 0; (y : ys) -> fst (foldl' (\p q -> if snd q > snd p then q else p) y ys) }

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

d2f :: Double -> Float                        -- 描くときの Float（NaN と ∞ は 0）
d2f v = if isFin v then realToFrac v else 0

f2d :: Float -> Double
f2d = realToFrac

i2f :: Int -> Float
i2f = fromIntegral

i2d :: Int -> Double
i2d = fromIntegral

jsRound :: Double -> Int                      -- 四捨五入（.5 は大きいほうへ。Haskell の round は偶数へ丸めるので使わない）
jsRound v = floorI (v + 0.5)

floorI :: Double -> Int
floorI v = if isFin v then floor v else 0

at' :: [a] -> Int -> a -> a                   -- リストの i 番目（なければ d）
at' xs i d = if i < 0 then d else fromMaybe d (listToMaybe (drop i xs))

ixs :: [a] -> [(Int, a)]                      -- 番号をつける
ixs = zip [0 ..]

modifyAt :: Int -> (a -> a) -> [a] -> [a]     -- i 番目だけ変える
modifyAt i f xs = [ if k == i then f x else x | (k, x) <- ixs xs ]

range' :: Double -> Double -> Double -> [Double]  -- a から b まで h ずつ（端もふくむ）
range' a b h = [ a + h * i2d i | i <- [0 .. floorI ((b - a) / h + 1e-6)] ]

ease :: Double -> Double -> Double            -- 時定数 tc 秒で目標へ近づくときの、dt 秒ぶんの割合
ease dt tc = 1 - exp (-dt / tc)

fmtN :: Double -> Int -> String               -- 小数 d 桁で書く
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "-" else "") ++ digits
  where
    n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer
    s = show n
    padded = replicate (d + 1 - length s) '0' ++ s
    (ip, fp) = splitAt (length padded - d) padded
    digits = if d > 0 then ip ++ "." ++ fp else ip

joinWith :: String -> [String] -> String
joinWith sep xs = case xs of
  [] -> ""
  (x : rest) -> x ++ concatMap (sep ++) rest

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env ps = Translate (negate (envW env) / 2) (envH env / 2) (Scale 1 (-1) (Pictures ps))

nowS :: Env -> Double                         -- 起動してからの時刻 [秒]
nowS = f2d . envTime

-- 押されたキー（文字は小文字にそろえる）
data Btn = Ch Char | ArrL | ArrR | ArrU | ArrD | Spc | NoBtn deriving Eq

keyOf :: Event -> Btn
keyOf ev = case ev of
  EventKey (Char c) Down _ _ -> Ch (if c >= 'A' && c <= 'Z' then toEnum (fromEnum c + 32) else c)
  EventKey (SpecialKey k) Down _ _ -> case k of
    KeyLeft -> ArrL
    KeyRight -> ArrR
    KeyUp -> ArrU
    KeyDown -> ArrD
    KeySpace -> Spc
    _ -> NoBtn
  _ -> NoBtn

digitOf :: Btn -> Int                         -- 数字キー（ちがえば 0）
digitOf b = case b of { Ch c | c >= '1' && c <= '9' -> fromEnum c - 48; _ -> 0 }

clickOf :: Env -> Event -> Maybe (Float, Float)   -- 左ボタンを押した位置（p5.js の mouseX, mouseY）
clickOf env ev = case ev of
  EventKey (MouseButton LeftButton) Down _ p -> Just (mouseXY env p)
  _ -> Nothing

mouseXY :: Env -> (Float, Float) -> (Float, Float)
mouseXY env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

frameDt :: Float -> Double                    -- 1 コマの時間 [秒]（長くても 0.1）
frameDt dt = f2d (min 0.1 dt)

-- 画面の文字は ASCII だけ
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '−' -> "-"
          '∞' -> "inf"
          _ -> if c >= ' ' && c <= '~' then [c] else "?"

-- 文字の幅（gloss の線の文字の、1 文字ごとの幅の表から。空白から ~ まで）
textW :: String -> Float -> Float
textW s size = i2f (sum [ glyphW U.! (fromEnum c - 32) | c <- asciiText s ]) * size / 100

glyphW :: U.Vector Int
glyphW = U.fromList
  [ 104, 26, 51, 79, 76, 96, 101, 13, 47, 47, 59, 97, 26, 100, 26, 82, 77, 66, 77, 77, 80, 77, 73, 77, 77, 74, 26, 26, 81, 97, 81, 73, 74, 80, 83, 84, 85, 78, 78, 89, 89, 21, 59, 79, 71, 97, 88, 88
  , 85, 88, 82, 80, 71, 89, 81, 100, 72, 79, 73, 46, 78, 46, 90, 104, 83, 66, 70, 68, 70, 68, 38, 70, 71, 28, 36, 62, 19, 123, 70, 71, 70, 70, 49, 62, 39, 71, 60, 80, 56, 66, 61, 41, 23, 41, 91 ]

data Align = L | C | R deriving Eq

-- 文字を書く（y は文字の下の線）。大きさは 14 より小さくしない
say :: String -> Float -> Float -> RGB -> Float -> Align -> Picture
say s x y c sz al = sayFit s x y c sz al 1e9

-- 幅が wMax をこえるときは、横に縮めて書く
sayFit :: String -> Float -> Float -> RGB -> Float -> Align -> Float -> Picture
sayFit s x y c sz0 al wMax =
  let sz = max 14 sz0
      w0 = textW s sz
      k = if w0 > wMax then wMax / w0 else 1
      x' = case al of { L -> x; C -> x - w0 * k / 2; R -> x - w0 * k }
  in Translate x' y (Scale k (-1) (A.label 0 0 sz (col c) (asciiText s)))

-- 幅 w で折り返して書く
sayBox :: String -> Float -> Float -> Float -> RGB -> Picture
sayBox s x y w c = Pictures [ say ln x (y + i2f i * 21) c 14 L | (i, ln) <- ixs (concatMap (wrapText w 14) (lines s)) ]

wrapText :: Float -> Float -> String -> [String]   -- 単語の切れ目で折り返す（空白 2 つは大きな切れ目）
wrapText w size s = go "" (words' s)
  where
    words' str = case break (== ' ') str of
      ("", "") -> []
      (wd, rest) -> let (sp, r) = span (== ' ') rest in (wd, sp) : words' r
    go cur [] = [ cur | not (null cur) ]
    go cur ((wd, sp) : ts)
      | null cur || textW (cur ++ wd) size <= w = go (cur ++ wd ++ sp) ts
      | otherwise = cur : go (wd ++ sp) ts

box, panelBox :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の、角のまるいパネル
box x y w h = panelR 6 x y w h
panelBox x y w h = panelR 6 x y w h

panelR :: Float -> Float -> Float -> Float -> Float -> Picture
panelR r x y w h = Pictures [Color (col panelc) (Polygon ps), Color (col linec) (poly ps)]
  where ps = roundPts r x y w h

roundPts :: Float -> Float -> Float -> Float -> Float -> [(Float, Float)]
roundPts r0 x y w h = [ (cx + r * cos a, cy + r * sin a)
    | (cx, cy, q) <- [(x + w - r, y + h - r, 0), (x + r, y + h - r, 1), (x + r, y + r, 2), (x + w - r, y + r, 3)], k <- [0 .. m], let a = (q + i2f k / i2f m) * pi / 2 ]
  where { r = max 0 (min r0 (min w h / 2)); m = if r > 14 then 9 else 5 :: Int }

roundA :: Float -> RGB -> Float -> Float -> Float -> Float -> Float -> Picture   -- 透明度 a、角の半径 r
roundA a c r x y w h = Color (colA a c) (Polygon (roundPts r x y w h))

frameR :: Float -> RGB -> Float -> Float -> Float -> Float -> Float -> Picture   -- 太さ wt の、角のまるい枠
frameR wt c r x y w h = lineP wt c (let ps = roundPts r x y w h in ps ++ take 1 ps)

boxA :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture     -- 透明度 a、左上が (x, y) の長方形
boxA a c x y w h = Color (colA a c) (rect (x + w / 2) (y + h / 2) w h)

dotA :: Float -> RGB -> Float -> Float -> Float -> Picture              -- 直径 d の円
dotA a c x y d = Translate x y (Color (colA a c) (disc (max 0 d / 2)))

ringAt :: Float -> Float -> RGB -> Float -> Float -> Float -> Picture   -- 透明度 a、太さ wt、直径 d の輪
ringAt a wt c x y d = Translate x y (Color (colA a c) (ring (max 0 d / 2) wt))

lineP :: Float -> RGB -> [(Float, Float)] -> Picture                    -- 折れ線（太さ 1.2 以下は細い線）
lineP = linePA 255

linePA :: Float -> Float -> RGB -> [(Float, Float)] -> Picture
linePA a wt c pts = case pts of
  (_ : _ : _) -> Color (colA a c) (if wt <= 1.2 then Line pts else thickPath wt pts)
  _ -> Blank

seg :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture   -- 透明度 a、太さ wt の線分
seg a wt c x1 y1 x2 y2 = linePA a wt c [(x1, y1), (x2, y2)]

dashSeg :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture  -- 点線
dashSeg a wt c x1 y1 x2 y2 =
  let l = sqrt ((x2 - x1) ^ (2 :: Int) + (y2 - y1) ^ (2 :: Int))
      p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)
  in if not (l > 0) then Blank else Pictures [ linePA a wt c [p s, p (min l (s + 5))] | s <- takeWhile (< l) (iterate (+ 10) 0) ]

fanA :: Float -> RGB -> (Float, Float) -> [(Float, Float)] -> Picture   -- 中心 p から見た形を、三角形に分けて塗る（へこんだ形でもよい）
fanA a c p qs = Color (colA a c) (Pictures (zipWith (\u v -> Polygon [p, u, v]) qs (drop 1 qs)))

hbar :: Float -> Float -> Float -> Float -> Double -> RGB -> Picture    -- 横の棒（0〜1）
hbar x y w h frac c = Pictures [roundA 255 linec (h / 2) x y w h, roundA 255 c (h / 2) x y (max h (w * d2f (clampv frac 0 1))) h]

argMin :: [Double] -> Int                     -- 最小の番号（同点なら小さい番号）
argMin = argMax . map negate

fmod :: Double -> Double -> Double            -- 割った余り（正の数どうし）
fmod a b = a - b * i2d (floorI (a / b))

smooth01 :: Double -> Double                  -- なめらかに 0 → 1
smooth01 u0 = let u = clampv u0 0 1 in u * u * (3 - 2 * u)

-- 時間のかかる絵を、名前をつけて取っておく（同じ大きさなら 1 回だけ作る。40 枚まで）
picBox :: IORef [(String, Picture)]
picBox = unsafePerformIO (newIORef [])
{-# NOINLINE picBox #-}

keepPic :: String -> Picture -> Picture
keepPic k p = unsafePerformIO (atomicModifyIORef' picBox (\m -> case lookup k m of { Just q -> (m, q); Nothing -> (take 40 ((k, p) : m), p) }))
{-# NOINLINE keepPic #-}

-- 作業台：ブナの板を横に並べる（1 回だけ作って取っておく）
woodBg :: Env -> Picture
woodBg env = keepPic (show ("wood", w, h)) (Pictures (go 0 (7 :: Int)))
  where
    (w, h) = (envW env, envH env)
    next q = let q' = (q * 16807) `mod` 2147483647 in (i2f q' / 2147483647, q')
    go y q0
      | y >= h = []
      | otherwise =
          let (t, q1) = next q0
              (gs, q2) = grains (9 :: Int) q1
          in boxA 255 (mixCol (238, 222, 196) (230, 210, 180) (f2d t)) 0 y w 92 : [ linePA 33 1.2 bunad [ (x, y + p + a * sin (x / 170 + f)) | i <- [0 .. ceiling (w / 24) :: Int], let x = i2f i * 24 ] | (p, a, f) <- gs ]
             ++ boxA 56 (120, 86, 50) 0 (y + 90.5) w 1.5 : go (y + 92) q2
    grains n q
      | n <= 0 = ([], q)
      | otherwise = let { (a, q1) = next q; (b, q2) = next q1; (c, q3) = next q2; (r, q4) = grains (n - 1) q3 } in ((6 + a * 80, 2 + b * 5, c * 7) : r, q4)

-- 左上の見出し（木のだぼ 2 本 = 人とロボット）と操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ roundA 255 aka 4 28 20 10 25, roundA 255 tetsu 4 40 20 10 25, say t 60 40 ink 22 L, sayFit s 30 65 dimc 14 L (envW env - 60) ]

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 206) (envH env - 14) (if on then akad else dimc) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> Picture     -- 1 枚の白い板（最後は見出し）
sheet x y w h ttl = Pictures [ roundA 50 (90, 60, 30) 7 (x + 3) (y + 4) w h, roundA 255 panelc 7 x y w h, if null ttl then Blank else sayFit ttl (x + 16) (y + 25) ink 15 L (w - 28) ]

-- 画面の割りつけ：左の窓（幅は画面の fr 倍）と、右の板
stage :: Env -> Float -> (Box, Box)
stage env fr = ((30, 82, w, h), (w + 50, 82, envW env - w - 80, h))
  where { w = envW env * fr; h = envH env - 130 }

-- 画面ぜんたい：見出し、操作、下の注、自動かどうか、窓とその中の絵、右の板
screen :: Env -> String -> String -> String -> Bool -> Box -> [Picture] -> Picture -> Picture
screen env ttl help note au (x, y, w, h) pics side = view env [ woodBg env, hudTitle env ttl help, clipBox x y w h 10 pics, side, say note 30 (envH env - 14) dimc 14 L, autoBadge env au, drawSelfTest env ]

type Box = (Float, Float, Float, Float)       -- 左・上・幅・高さ

inBox :: (Float, Float) -> Box -> Bool        -- 点が四角の中か
inBox (mx, my) (x, y, w, h) = mx >= x && my >= y && mx < x + w && my < y + h

mouseP :: Env -> (Float, Float)               -- いまのマウスの位置（p5.js の mouseX, mouseY）
mouseP env = mouseXY env (envMouse env)

motionOf, releaseOf :: Event -> Bool          -- マウスが動いた、左ボタンを離した
motionOf ev = case ev of { EventMotion _ -> True; _ -> False }
releaseOf ev = case ev of { EventKey (MouseButton LeftButton) Up _ _ -> True; _ -> False }

legend :: Float -> Float -> [(RGB, String)] -> Picture     -- 線の色と名前
legend x y its = Pictures [ Pictures [seg 255 3 c x yy (x + 18) yy, say s (x + 26) (yy + 5) ink 14 L] | (i, (c, s)) <- ixs its, let yy = y + 20 * i2f i ]

pc :: Double -> String                        -- 割合をパーセントで（四捨五入）
pc v = show (jsRound (100 * v)) ++ " %"

pct :: Double -> String                       -- パーセントの数だけ
pct v = show (jsRound (100 * v))

rowKV :: Float -> Float -> Float -> String -> String -> RGB -> Picture      -- 左に名前、右に値（左はし、右はし、文字の線）
rowKV x r y nm v c = Pictures [ sayFit nm x y dimc 14 L (r - x - textW v 15 - 10), say v r y c 15 R ]

triA :: Float -> RGB -> Float -> Float -> Float -> Float -> Float -> Float -> Picture   -- 三角
triA a c x1 y1 x2 y2 x3 y3 = Color (colA a c) (Polygon [(x1, y1), (x2, y2), (x3, y3)])

turnOf :: Double -> Double -> Double -> Maybe Int   -- 自動デモの番：per 秒ごとの切りかわりを、いまの dt 秒でまたいだら、次の番号
turnOf per clock dt = let r = floorI ((clock + dt) / per) in if r /= floorI (clock / per) then Just r else Nothing

r1, r2 :: Double -> Double                    -- 小数 1 桁、2 桁に丸める
r1 v = i2d (jsRound (v * 10)) / 10
r2 v = i2d (jsRound (v * 100)) / 100

sgn :: Double -> Int -> String                -- ＋の符号つきの数
sgn v d = (if v >= 0 then "+" else "") ++ fmtN v d

cutBy :: ((Float, Float) -> Float) -> [(Float, Float)] -> [(Float, Float)]    -- へこみのない形のうち、f ≥ 0 の側だけを残す
cutBy f ps
  | all (\(_, v) -> v >= 0) qs = ps
  | otherwise = concat (zipWith edge qs (drop 1 qs ++ take 1 qs))
  where
    qs = [ (p, f p) | p <- ps ]
    edge (p@(x1, y1), a) ((x2, y2), b)
      | a >= 0 = if b >= 0 then [p] else [p, mid]
      | b >= 0 = [mid]
      | otherwise = []
      where t = a / (a - b)
            mid = (x1 + (x2 - x1) * t, y1 + (y2 - y1) * t)
-- ---- 種つきの乱数（mulberry32。同じ種なら毎回同じ列 → 同じ結果をくり返せる）
newtype Rng = Rng Word32

-- 乱数を順に引く計算（p5.js 版で rnd() を呼ぶ順をそのまま書ける）
newtype Rand a = Rand { runRand :: Rng -> (a, Rng) }

instance Functor Rand where
  fmap f (Rand g) = Rand (\s -> case g s of (a, !s') -> (f a, s'))
instance Applicative Rand where
  pure a = Rand (\s -> (a, s))
  Rand f <*> Rand g = Rand (\s -> case f s of (h, !s1) -> case g s1 of (a, !s2) -> (h a, s2))
instance Monad Rand where
  Rand g >>= k = Rand (\s -> case g s of (a, !s1) -> runRand (k a) s1)

rngOf :: Int -> Rng                           -- 種 s の列（0 なら 1）
rngOf s = let w = fromIntegral s :: Word32 in Rng (if w == 0 then 1 else w)

withSeed :: Int -> Rand a -> a                -- 種 s から始めて、結果だけ
withSeed s m = fst (runRand m (rngOf s))

rndOut :: Word32 -> Double                    -- 列の中の位置 a の乱数
rndOut a =
  let t1 = (a `xor` (a `shiftR` 15)) * (a .|. 1)
      t2 = t1 `xor` (t1 + (t1 `xor` (t1 `shiftR` 7)) * (t1 .|. 61))
  in fromIntegral (t2 `xor` (t2 `shiftR` 14)) / 4294967296

rnd :: Rand Double                            -- 0〜1 の一様乱数
rnd = Rand (\(Rng s) -> let { !a = s + 0x6d2b79f5; !v = rndOut a } in (v, Rng a))

rndInt :: Int -> Rand Int                     -- 0〜n−1 の整数
rndInt n = fmap (\u -> min (n - 1) (floorI (u * i2d n))) rnd

randn :: Rand Double                          -- 標準正規分布（ボックス–ミュラー法）
randn = do
  a <- rnd
  b <- rnd
  let !v = sqrt (-2 * log (1 - a)) * cos (2 * pi * b)
  pure v

replicateR :: Int -> Rand a -> Rand [a]       -- n 回くり返して結果を順に集める
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

rndRange :: Double -> Double -> Rand Double   -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd
-- ---- 横のつまみ。(kx, ky) = 線の左はし
data Knob = Knob { kx, ky, kw :: !Float, kLo, kHi :: !Double }

drawKnob :: Knob -> Bool -> Double -> String -> String -> Picture        -- つかんでいるか、値、名前、値の文字
drawKnob k hold v nm shown = Pictures
  [ sayFit nm (kx k) (ky k - 13) dimc 14 L (kw k - textW shown 14 - 8), say shown (kx k + kw k) (ky k - 13) ink 14 R
  , capSeg 255 5 linec (kx k) (ky k) (kx k + kw k) (ky k), capSeg 255 5 tetsu (kx k) (ky k) x (ky k), dotA 255 (if hold then aka else tetsu) x (ky k) 16 ]
  where x = kx k + kw k * d2f (clampv ((v - kLo k) / (kHi k - kLo k)) 0 1)

knobHit :: Knob -> (Float, Float) -> Bool
knobHit k (mx, my) = mx > kx k - 10 && mx < kx k + kw k + 10 && abs (my - ky k) < 12

knobValue :: Knob -> (Float, Float) -> Double
knobValue k (mx, _) = kLo k + (kHi k - kLo k) * clampv (f2d ((mx - kx k) / kw k)) 0 1
-- つまみのできごと：つかんだ、うごかした（つまみの番号 1〜 と値）、はなした
data KnobEv = Grab !Int !Double | Slide !Int !Double | Drop | NoKnob

knobEvent :: [Knob] -> Env -> Event -> Int -> KnobEv     -- 最後の数は、いまつかんでいる番号（なければ 0）
knobEvent ks env ev held
  | Just p <- clickOf env ev = maybe NoKnob (\(i, k) -> Grab i (knobValue k p)) (find (\(_, k) -> knobHit k p) (zip [1 ..] ks))
  | releaseOf ev = Drop
  | motionOf ev, held > 0, Just k <- listToMaybe (drop (held - 1) ks) = Slide held (knobValue k (mouseP env))
  | otherwise = NoKnob
-- ---- 形の道具（だ円・弧・曲線・ぼけた光）
ell :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture      -- 塗っただ円（透明度、色、中心、横と縦の直径）
ell a c x y w h = if w > 0.01 && h > 0.01 then Color (colA a c) (Translate x y (Scale 1 (h / w) (disc (w / 2)))) else Blank

arcPts :: Float -> Float -> Float -> Float -> Double -> Double -> [(Float, Float)]   -- だ円の弧の点（角度 a → b、y は下向き）
arcPts x y w h a b = [ (x + w / 2 * d2f (cos t), y + h / 2 * d2f (sin t)) | k <- [0 .. n], let t = a + (b - a) * i2d k / i2d n ]
  where n = max 6 (min 48 (ceiling (abs (b - a) * (4 + sqrt (max 1 (f2d (max w h) / 2))) / 2.2))) :: Int

ellL :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture         -- だ円の線（透明度、太さ、色）
ellL a wt c x y w h = linePA a wt c (arcPts x y w h 0 (2 * pi))

bez :: Int -> (Float, Float) -> (Float, Float) -> (Float, Float) -> (Float, Float) -> [(Float, Float)]   -- 3 次のベジエ曲線の点（n + 1 個）
bez n (x0, y0) (x1, y1) (x2, y2) (x3, y3) = [ (f x0 x1 x2 x3, f y0 y1 y2 y3) | k <- [0 .. n], let { u = i2f k / i2f n; v = 1 - u; f p q r s = v * v * v * p + 3 * v * v * u * q + 3 * v * u * u * r + u * u * u * s } ]

polyA :: Float -> RGB -> [(Float, Float)] -> Picture                     -- 塗った多角形（へこみのない形）
polyA a c ps = Color (colA a c) (Polygon ps)

capSeg :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture       -- 端のまるい太い線
capSeg a wt c x1 y1 x2 y2 = Pictures [ seg a wt c x1 y1 x2 y2, dotA a c x1 y1 wt, dotA a c x2 y2 wt ]

turnAt :: Float -> Float -> Double -> [Picture] -> Picture               -- (x, y) へ動かして、角度 th だけ回す（p5.js の translate と rotate）
turnAt x y th ps = Translate x y (Rotate (d2f (negate th * 180 / pi)) (Pictures ps))

softDot :: Float -> Float -> Float -> RGB -> Double -> Picture           -- ふちのぼけた光（中心の強さ a 0〜1、半径 r）
softDot x y r c a = if r < 0.5 || not (a > 0.003) then Blank else Translate x y (Pictures [ Color (withA (d2f al) (col c)) (disc (r * i2f (n - k) / i2f n)) | k <- [0 .. n - 1], let { t j = min 0.98 a * (i2d j + 0.5) / i2d n; before = if k == 0 then 0 else t (k - 1); al = (t k - before) / (1 - before) } ])
  where n = max 8 (min 22 (floor (r / 7))) :: Int

gradBox :: Float -> Float -> Float -> Float -> RGB -> RGB -> Picture     -- 上から下へ色の変わる四角
gradBox x y w h a b = Pictures [ Color (col (mixCol a b ((i2d k + 0.5) / i2d n))) (Polygon [(x, t), (x + w, t), (x + w, t + dh + e), (x, t + dh + e)]) | k <- [0 .. n - 1], let { t = y + dh * i2f k; e = if k == n - 1 then 0 else 0.6 } ]
  where n = max 4 (min 28 (floor (h / 9))) :: Int
        dh = h / i2f n

under :: RGB -> Float -> [(Float, Float)] -> Picture                     -- 曲線 ps（左から右）より下、y = yb までを塗る
under c yb ps = Color (col c) (Pictures (zipWith (\(x1, y1) (x2, y2) -> Polygon [(x1, y1), (x2 + 0.5, y2), (x2 + 0.5, yb), (x1, yb)]) ps (drop 1 ps)))
-- ---- 切りぬき：絵を、へこみのない枠の中だけに（gloss には切りぬきがないので、形を 1 つずつ枠で切る）
clipBox :: Float -> Float -> Float -> Float -> Float -> [Picture] -> Picture         -- 角のまるい枠
clipBox x y w h r = clipTo (x + r, y + r, x + w - r, y + h - r) (roundPts r x y w h)

type Aff = (Float, Float, Float, Float, Float, Float)                    -- 点の移し方 (x, y) → (a·x + c·y + e, b·x + d·y + f)

clipTo :: (Float, Float, Float, Float) -> [(Float, Float)] -> [Picture] -> Picture   -- safe：かならず中にある四角、region：枠の点（どちら回りでもよい）
clipTo (sx0, sy0, sx1, sy1) region pics = Pictures (concatMap (go (1, 0, 0, 1, 0, 0) id black) pics)
  where
    (mx, my) = (sum (map fst region) / i2f (max 1 (length region)), sum (map snd region) / i2f (max 1 (length region)))
    sides = [ \(px, py) -> s * (nx * (px - x1) + ny * (py - y1)) + 0.01
            | ((x1, y1), (x2, y2)) <- zip region (drop 1 region ++ take 1 region), let { nx = y1 - y2; ny = x2 - x1 }, nx * nx + ny * ny > 1e-6, let s = if nx * (mx - x1) + ny * (my - y1) >= 0 then 1 else -1 ]
    inner (px, py) = px >= sx0 && px <= sx1 && py >= sy0 && py <= sy1 || all (\f -> f (px, py) >= 0) sides
    cut ps = foldl' (\q f -> if null q then q else cutBy f q) ps sides
    ap (a, b, c, d, e, f) (x, y) = (a * x + c * y + e, b * x + d * y + f)
    fillC c ps = [ Color c (Polygon q) | let q = cut ps, length q > 2 ]
    go :: Aff -> (Picture -> Picture) -> Color -> Picture -> [Picture]
    go m@(a, b, c, d, e, f) wrap co p = case p of
      Pictures ps -> concatMap (go m wrap co) ps
      Color co' q -> go m (wrap . Color co') co' q
      Translate x y q -> go (let (e', f') = ap m (x, y) in (a, b, c, d, e', f')) (wrap . Translate x y) co q
      Scale x y q -> go (a * x, b * x, c * y, d * y, e, f) (wrap . Scale x y) co q
      Rotate t q -> let { th = t * pi / 180; cs = cos th; sn = sin th } in go (a * cs - c * sn, b * cs - d * sn, a * sn + c * cs, b * sn + d * cs, e, f) (wrap . Rotate t) co q
      Polygon ps -> let qs = map (ap m) ps in if all inner qs then [wrap p] else fillC co qs
      Line ps -> let qs = map (ap m) ps in if all inner qs then [wrap p] else [ Color co (Line [u, v]) | (u0, v0) <- zip qs (drop 1 qs), (u, v) <- cutLine u0 v0 ]
      ThickCircle r t ->
        let ro = r + t / 2
            ri = r - t / 2
            ex = ro * sqrt (a * a + c * c)
            ey = ro * sqrt (b * b + d * d)
            n = max 12 (min 56 (round (2.2 * sqrt (max ex ey) + 8))) :: Int
            pt q k = let th = 2 * pi * i2f k / i2f n in ap m (q * cos th, q * sin th)
        in if all inner [(e - ex, f - ey), (e + ex, f - ey), (e + ex, f + ey), (e - ex, f + ey)] then [wrap p]
           else if ri < 0.3 then fillC co [ pt ro k | k <- [0 .. n - 1] ]
           else concat [ fillC co [pt ro k, pt ro (k + 1), pt ri (k + 1), pt ri k] | k <- [0 .. n - 1] ]
      Blank -> []
      _ -> [wrap p]
    cutLine u v = case foldl' part (0, 1) sides of
      (t0, t1) | t0 < t1 -> [(on t0, on t1)]
      _ -> []
      where
        on t = (fst u + (fst v - fst u) * t, snd u + (snd v - snd u) * t)
        part (t0, t1) s = let { p = s u; q = s v; t = p / (p - q) } in if p >= 0 && q >= 0 then (t0, t1) else if p < 0 && q < 0 then (1, 0) else if p < 0 then (max t0 t, t1) else (t0, min t1 t)
-- ---- グラフの道具：左上 (gx, gy)、幅 gw、高さ gh、x の範囲 gx0〜gx1、y の範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX, gY :: G -> Double -> Float
gX g v = gx g + d2f (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g
gY g v = gy g + gh g - d2f (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture   -- 枠、目盛り、横と縦の名前
plotAxes g xl yl xt yt = Pictures (
  [ roundA 255 (247, 242, 230) 6 (gx g) (gy g) (gw g) (gh g), frameR 1 linec 6 (gx g) (gy g) (gw g) (gh g) ]
  ++ [ say (tick v) (gX g v) (gy g + gh g + 18) dimc 14 C | v <- xt ]
  ++ [ say (tick v) (gx g - 5) (gY g v + 5) dimc 14 R | v <- yt ]
  ++ [ say xl (gx g + gw g) (gy g + gh g + 37) ink 14 R, sayFit yl (gx g) (gy g - 9) ink 14 L (gw g + 24) ])
  where tick v = fromMaybe (fmtN v 2) (listToMaybe [ fmtN v d | d <- [0, 1, 2], abs (v * 10 ^ d - i2d (jsRound (v * 10 ^ d))) < 1e-6 ])

drawCurve :: G -> RGB -> Float -> [(Double, Double)] -> Picture
drawCurve = drawCurveA 255

drawCurveA :: Float -> G -> RGB -> Float -> [(Double, Double)] -> Picture
drawCurveA a g c sw ps = linePA a sw c [ (gX g x, gY g y) | (x, y) <- ps, isFin y ]
-- ---- 絵の道具：工房の壁、木の板、点線、札
wallBg :: Box -> Float -> Picture             -- 工房の壁と床。2 つめは床の高さ
wallBg (x, y, w, h) fy = Pictures (boxA 255 (246, 238, 222) x y w h : [ seg 255 1 (228, 214, 190) p y p fy | i <- [1 .. floor (w / 46) :: Int], let p = x + 46 * i2f i, p < x + w ] ++ [ boxA 255 buna x fy w (y + h - fy), boxA 120 bunad x fy w 3 ])

plank :: RGB -> Float -> Float -> Float -> Float -> Picture    -- 1 枚の木の板（木目つき）
plank c x y w h = Pictures (roundA 40 (90, 60, 30) 3 (x + 2) (y + 3) w h : roundA 255 c 3 x y w h : [ linePA 82 1 (140, 98, 56) [ if v then (x + a, y + u) else (x + u, y + a) | k <- [0 .. m], let { u = l * i2f k / i2f m; a = q + 1.6 * sin (u / 28 + i2f i * 1.7) } ] | i <- [0 .. n - 1], let q = (i2f i + 0.5) / i2f n * d ])
  where { v = w < h; (l, d) = if v then (h, w) else (w, h); n = max 1 (round (d / 9)) :: Int; m = max 1 (ceiling (l / 14)) :: Int }

dashP :: Float -> Float -> Float -> Float -> RGB -> [(Float, Float)] -> Picture      -- 点線の折れ線（透明度、線の長さ、間、太さ、色）
dashP a on off wt c ps0 = Pictures (go True on ps0 [])
  where
    out cur = [ linePA a wt c (reverse cur) | length cur > 1 ]
    go pen left ps cur = case ps of
      (p@(x1, y1) : q@(x2, y2) : rest) ->
        let { l = sqrt ((x2 - x1) * (x2 - x1) + (y2 - y1) * (y2 - y1)); cur' = if pen && null cur then [p] else cur }
        in if l <= left then go pen (left - l) (q : rest) (if pen then q : cur' else [])
           else let m = (x1 + (x2 - x1) * left / l, y1 + (y2 - y1) * left / l) in (if pen then out (m : cur') else []) ++ go (not pen) (if pen then off else on) (m : q : rest) []
      _ -> out cur

dashL :: RGB -> Float -> Float -> Float -> Float -> Float -> Picture   -- 点線（色、太さ、両はし）
dashL c wt x1 y1 x2 y2 = dashP 255 6 6 wt c [(x1, y1), (x2, y2)]

sayTag :: Box -> String -> Float -> Float -> RGB -> Picture    -- ふきだしの札。(x, y) = 下のまん中。窓からはみ出さないように寄せる
sayTag (bx, _, bw, _) s x y c = Pictures [ roundA 255 panelc 12 (cx - w / 2) (y - 30) w 24, triA 255 panelc (px - 5) (y - 7) (px + 5) (y - 7) px y, say s cx (y - 13) c 14 C ]
  where { w = textW s 14 + 20; cx = max (bx + w / 2 + 4) (min (bx + bw - w / 2 - 4) x); px = max (cx - w / 2 + 12) (min (cx + w / 2 - 12) x) }
-- ---- 絵の道具：人とロボットを横から
hypF :: Float -> Float -> Float
hypF a b = sqrt (a * a + b * b)

elbowOf :: Float -> Float -> Float -> Float -> Float -> Float -> (Float, Float)      -- 同じ長さ a の 2 本の腕でつなぐときの、ひじの位置（最後は曲がる向き ±1）
elbowOf x0 y0 x1 y1 a bend = ((x0 + x1) / 2 - dy / d * h * bend, (y0 + y1) / 2 + dx / d * h * bend)
  where { dx = x1 - x0; dy = y1 - y0; d = max 1e-6 (hypF dx dy); h = sqrt (max 0 (a * a - d * d / 4)) }

limb :: Float -> Float -> Float -> Float -> Float -> Float -> Float -> RGB -> Picture  -- 2 本の腕（長さ、曲がる向き、太さ、色）
limb x0 y0 x1 y1 a bend wt c = let (ex, ey) = elbowOf x0 y0 x1 y1 a bend in Pictures [ capSeg 255 wt c x0 y0 ex ey, capSeg 255 wt c ex ey x1 y1 ]

personSide :: Float -> Float -> Float -> Float -> Float -> Float -> Float -> Picture   -- (x, y) = 足もと、s = 背の高さ、(hx, hy) = 手、dir = 向き ±1、前かがみ（ラジアン）
personSide x y s hx hy dir lean0 = Pictures
  [ capSeg 255 (s * 0.075) legc x py (x - s * 0.06) (y - 4), capSeg 255 (s * 0.075) legc x py (x + s * 0.06) (y - 4), capSeg 255 (s * 0.15) aka x py sx sy
  , ell 255 skinc qx qy (s * 0.14) (s * 0.15), polyA 255 hairc (arcPts qx (qy - s * 0.015) (s * 0.155) (s * 0.15) pi (2 * pi))
  , limb sx sy hx hy (max (s * 0.2) (hypF (hx - sx) (hy - sy) / 2 + 0.5)) dir (s * 0.055) akad, dotA 255 skinc hx hy (s * 0.065) ]
  where { lean = lean0 * dir; py = y - s * 0.47; up r = (x + sin lean * s * r, py - cos lean * s * r); (sx, sy) = up 0.33; (qx, qy) = up 0.46 }

robotSide :: Float -> Float -> Float -> Float -> Float -> Float -> Bool -> Picture     -- 台・柱・2 本の腕・灯り。(x, y) = 床の上のまん中、dir = 腕の曲がる向き
robotSide x y s hx hy dir lit = Pictures
  [ roundA 255 tetsud (s * 0.03) (x - s * 0.17) (y - s * 0.12) (s * 0.34) (s * 0.12), roundA 255 tetsu (s * 0.03) (x - s * 0.075) (y - s * 0.62) (s * 0.15) (s * 0.52), limb x sy hx hy a dir (s * 0.07) tetsu
  , roundA 255 tetsud (s * 0.04) (x - s * 0.11) (y - s * 0.76) (s * 0.22) (s * 0.17), dotA 255 (if lit then oudo else (150, 160, 168)) (x + (if hx > x then 1 else -1) * s * 0.04) (y - s * 0.675) (s * 0.07)
  , dotA 255 tetsul x sy (s * 0.05), dotA 255 tetsul ex ey (s * 0.05), roundA 255 tetsud 3 (hx - s * 0.045) (hy - s * 0.03) (s * 0.09) (s * 0.06) ]
  where { sy = y - s * 0.6; a = max (s * 0.34) (hypF (hx - x) (hy - sy) / 2 + 0.5); (ex, ey) = elbowOf x sy hx hy a dir }
-- ---- 2 本の帯の時間表
data Bar = Bar { bWho :: !Int, b0, b1 :: !Double, bName :: String, bId :: !Int }      -- だれ（0 人、1 ロボット）、始め、終わり、名前、仕事の番号

laneChart :: Float -> Float -> Float -> Float -> Double -> [Bar] -> Double -> Picture  -- 右はしの時刻（秒）、帯、今の時刻（なければ −1）
laneChart x y w h tEnd bars now = Pictures (
  concat [ [ sayFit s x (y + bh * (i2f i + 0.5) + 5) (if i == 1 then tetsud else akad) 14 L 53, roundA 255 (238, 229, 212) 4 (x + lft) (y + i2f i * bh + 3) wd (bh - 6) ] | (i, s) <- [(0 :: Int, "Human"), (1, "Robot")] ]
  ++ concat [ [ seg 255 1 linec p y p (y + 2 * bh), say (fmtN t 0) p (y + 2 * bh + 16) dimc 14 C ] | t <- range' 0 tEnd gap, let p = xOf t ]
  ++ [ Pictures [ roundA 255 (if bWho b == 1 then tetsu else aka) 3 p (y + i2f (bWho b) * bh + 5) (max 1.5 (q - 1)) (bh - 10), if not (null (bName b)) && textW (bName b) 14 < q - 4 then say (bName b) (p + q / 2) (y + i2f (bWho b) * bh + bh / 2 + 5) white0 14 C else Blank ]
     | b <- bars, b0 b < tEnd, let { p = xOf (b0 b); q = xOf (min tEnd (b1 b)) - p } ]
  ++ [ seg 255 2 oudod p (y - 4) p (y + 2 * bh + 2) | now >= 0, now <= tEnd, let p = xOf now ])
  where { lft = 58; wd = w - lft; bh = (h - 22) / 2; xOf t = x + lft + d2f (t / tEnd) * wd; gap | tEnd <= 14 = 2 | tEnd <= 40 = 5 | tEnd <= 90 = 10 | otherwise = 20 }
arrowTo :: Float -> Float -> Float -> Float -> RGB -> Float -> Float -> Picture     -- 矢印（最後の 2 つは、線の太さと、先の大きさ）
arrowTo x1 y1 x2 y2 c sw s0 = if l < 1 then Blank else Pictures [ seg 255 sw c x1 y1 (x2 - ux * s * 0.8) (y2 - uy * s * 0.8), triA 255 c x2 y2 (x2 - ux * s - uy * s * 0.5) (y2 - uy * s + ux * s * 0.5) (x2 - ux * s + uy * s * 0.5) (y2 - uy * s - ux * s * 0.5) ]
  where { l = sqrt ((x2 - x1) * (x2 - x1) + (y2 - y1) * (y2 - y1)); ux = (x2 - x1) / l; uy = (y2 - y1) / l; s = min s0 l }
-- ---- 自己テストの道具
near :: Double -> Double -> Double -> Bool
near a b tol = isFin a && abs (a - b) <= tol

printSelfTest :: [(String, Bool)] -> IO ()    -- 結果を端末に出す（自動テスト中は、失敗した項目とまとめだけ）
printSelfTest rs = do
  hSetEncoding stdout utf8
  quiet <- lookupEnv "ART_TEST"
  mapM_ (\(nm, ok) -> putStrLn ((if ok then "OK    " else "FAIL  ") ++ nm)) (if quiet == Nothing then rs else filter (not . snd) rs)
  putStrLn (selfTestLine rs)

selfTestLine :: [(String, Bool)] -> String
selfTestLine rs = "Self-test " ++ (if all snd rs then "OK " else "NG ") ++ show (length (filter snd rs)) ++ " / " ++ show (length rs)

drawSelfTest :: Env -> Picture
drawSelfTest env = say (selfTestLine selfTest) (envW env - 22) (envH env - 14) (if all snd selfTest then okc else badc) 14 R
