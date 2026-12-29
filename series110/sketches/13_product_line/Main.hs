-- ============================================
-- 13 何種類つくるか（製品のそろえ方）─ 好みは人によってちがう。1 種類では、満足しない人が必ず残る。では、何種類つくればよい？
-- 60 人が、並んだランプの中から、自分にいちばん合う 1 つを使う。全体の満足 = 1 人ずつの「いちばん合うものの満足」の平均。
-- 種類をふやすと満足はふえるが、ふえ方はだんだん小さくなる（前からある分が、すでに多くの人を満足させているから）。
-- 欲ばり法 = 「いま足すと満足がいちばんふえるもの」を 1 つずつ足す。いつも最適とは限らないが、最適の 63 %（1 − 1/e）より悪くなることはない、と証明されている。
-- ← → 種類の数　O 欲ばり法／最適　↑↓ 1 種類ふやす費用　クリック ランプを足す・外す　スペース 別の 60 人　A 自動　R 最初から　S 画面を保存（SVG）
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

nCol, nRow, nCand, people, kMax :: Int        -- 候補 6 × 5 = 30 個、人数、いちばん多い種類の数
nCol = 6
nRow = 5
nCand = nCol * nRow
people = 60
kMax = 5

fit0 :: Double                                -- ★ 好みのせまさ（小さいほど、こだわりが強い）
fit0 = 0.17

groupCol :: [RGB]
groupCol = [(255, 200, 116), (140, 192, 164), (158, 190, 212)]

candOf :: Int -> P2                           -- 候補 j の、地図の上の場所
candOf j = ((i2d (j `mod` nCol) + 0.5) / i2d nCol, (i2d (j `div` nCol) + 0.5) / i2d nRow)

-- 60 人の理想の形（グループ, 場所）と、候補ごとの 60 人の満足。greedy は足した順、exact は種類の数ごとの最適
data Town = Town { tPeople :: [(Int, P2)], tFit :: !(V.Vector Vec), tGreedy :: [Int], tExact :: [[Int]] }

-- 3 つのかたまり（グループ A・B・C）と、少しのばらばらな人。満足 = e^(−離れぐあい²/2·fit0²)、いつも 0 以上（この教材で決めた模型）
makeTown :: Int -> Town
makeTown seed = Town ps fit (greedySet fit kMax) (map (exactSet fit) [0 .. kMax])
  where
    ps = withSeed (seed * 41) (centres [] >>= \cs -> mapR (person cs) [0 .. people - 1])
    spot = rnd >>= \a -> rnd >>= \b -> pure (a, b)
    centres out | length out >= 3 = pure out
                | otherwise = spot >>= \(a, b) -> let c = (0.12 + 0.76 * a, 0.12 + 0.76 * b) in centres (if all (\q -> hypot (fst q - fst c) (snd q - snd c) > 0.35) out then out ++ [c] else out)
    person cs i = let g = if i < 26 then 0 else if i < 44 then 1 else if i < 54 then 2 else -1 in
      fmap (\(a, b) -> (g, (clampv a 0.02 0.98, clampv b 0.02 0.98)))
           (if g < 0 then spot else let (x, y) = at' cs g (0.5, 0.5) in randn >>= \a -> randn >>= \b -> pure (x + 0.09 * a, y + 0.09 * b))
    fit = V.generate nCand (\j -> let (x, y) = candOf j in U.fromList [ exp (negate (sq (a - x) + sq (b - y)) / (2 * fit0 * fit0)) | (_, (a, b)) <- ps ])

fitOf :: V.Vector Vec -> Int -> Vec
fitOf fit j = fromMaybe (U.replicate people 0) (fit V.!? j)

joyOf :: V.Vector Vec -> [Int] -> Double      -- 並べたランプでの、全体の満足（何もなければ 0）
joyOf fit set = U.foldl' (+) 0 (foldl' (\b j -> U.zipWith (\a f -> if f > a then f else a) b (fitOf fit j)) (U.replicate people 0) set) / i2d people

greedySet :: V.Vector Vec -> Int -> [Int]     -- 欲ばり法：いま足すと満足がいちばんふえるものを、1 つずつ足す
greedySet fit = go []
  where go set k | length set >= k = set
                 | otherwise = go (set ++ [snd (foldl' (\(!bv, b) j -> let v = joyOf fit (set ++ [j]) in if v > bv + 1e-12 then (v, j) else (bv, b)) (-1, 0) (filter (`notElem` set) [0 .. nCand - 1]))]) k

-- 総当たり（30 個から 5 個なら 142506 通り）。lay の d 段目 = はじめの d 個までの、60 人それぞれの最高の満足
-- j 番から先を全部足しても、いままでの最高に届かないときは、その先を調べない（答えは変わらない）
exactSet :: V.Vector Vec -> Int -> [Int]
exactSet _ 0 = []
exactSet fit k = U.toList (runST (do
  lay <- M.replicate ((k + 1) * people) 0
  cur <- M.replicate k (0 :: Int)
  best <- M.replicate k (0 :: Int)
  top <- M.replicate 1 (-1)
  let table = U.concat (V.toList fit)
      rest = U.concat (V.toList (V.init (V.scanr (U.zipWith max) (U.replicate people 0) fit)))     -- j 番から先の、最高の満足
      go !d !from = forM_ [from .. nCand - (k - d)] $ \j -> do
        hope <- total rest (d * people) (j * people) 0 0
        bv0 <- M.unsafeRead top 0
        when (hope > bv0 + 1e-12) (try d j)
      try !d !j = do
        M.unsafeWrite cur d j
        if d == k - 1 then do
          s <- total table (d * people) (j * people) 0 0
          bv <- M.unsafeRead top 0
          when (s > bv + 1e-12) $ M.unsafeWrite top 0 s >> M.copy best cur
        else raise (d * people) (j * people) 0 >> go (d + 1) (j + 1)
      total !t !a !f !i !s
        | i >= people = pure s
        | otherwise = M.unsafeRead lay (a + i) >>= \u -> let v = U.unsafeIndex t (f + i) in total t a f (i + 1) (s + (if v > u then v else u))
      raise !a !f !i
        | i >= people = pure ()
        | otherwise = M.unsafeRead lay (a + i) >>= \u -> let v = U.unsafeIndex table (f + i) in M.unsafeWrite lay (a + people + i) (if v > u then v else u) >> raise a f (i + 1)
  go 0 0
  U.freeze best))

data World = World { wSeed, wK :: !Int, wBest :: !Bool, wCost :: !Double, wTown :: !Town, wPick :: [Int], wClock :: !Double, wAuto, wOwn :: !Bool }

start13 :: World
start13 = settle (World 5 1 False 0.06 (makeTown 5) [] 0 True False)

settle :: World -> World                      -- えらび方と種類の数に合わせて、並べるランプを決める
settle w = w { wOwn = False, wPick = if wBest w then at' (tExact (wTown w)) (wK w) [] else take (wK w) (tGreedy (wTown w)) }

moveOn :: World -> World                      -- 別の 60 人へ
moveOn w = w { wSeed = wSeed w + 1, wTown = makeTown (wSeed w + 1) }

main :: IO ()
main = runSketch (sketch "110-13 Product line" start13)
  { skBack  = col walnutC
  , skStart = \_ -> printSelfTest selfTest >> pure start13
  , skStep  = \_ dt w -> pure (step (secs dt) w)
  , skDraw  = draw
  , skEvent = event }

step :: Double -> World -> World
step dt w0
  | not (wAuto w && wClock w > 1.5) = w
  | wK w < kMax = settle v { wK = wK w + 1 }
  | otherwise = settle (if wBest w then moveOn v { wK = 1, wBest = False } else v { wK = 1, wBest = True })
  where w = w0 { wClock = wClock w0 + dt }
        v = w { wClock = 0 }

lamp13 :: P2 -> Lamp
lamp13 (u, v) = lampOfU (U.fromList [1 - u, 0.1 + 0.75 * u, 0.5, v, 0.9, 0.85])

usedBy :: World -> Int -> (Int, Double)       -- i 番の人が使うランプ（何個め。なければ −1）と、その満足
usedBy w i = foldl' (\(b, bv) (k, j) -> let v = ix (fitOf (tFit (wTown w)) j) i in if v > bv then (k, v) else (b, bv)) (-1, 0) (zip [0 ..] (wPick w))

mapSize :: Env -> Float
mapSize env = min (envH env - 190) (envW env * 0.44)

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "How many kinds to make: with one kind, some people stay unhappy"
      ("left/right: kinds (" ++ show (length (wPick w)) ++ ")   O: choice (" ++ (if wOwn w then "you" else if wBest w then "optimal" else "greedy") ++ ")   up/down: cost of a kind (" ++ fmtN (wCost w) 2 ++ ")   click: add / remove   space: other people   A: auto " ++ onOff (wAuto w) ++ "   R: restart   S: save")
  , drawTown w 32 128 s
  , drawShelf w x 128 wd (envH env * 0.27)
  , drawGain w (x + 30) y2 (wd - 30) (envH env - y2 - 150)
  , drawSay w x (envH env - 104)
  , footNote env "60 synthetic people. The groups are not tied to who people are"
  , drawSelfTest env selfTest ]
  where s = mapSize env
        x = 72 + s
        wd = envW env - x - 32
        y2 = 128 + envH env * 0.27 + 64

drawTown :: World -> Float -> Float -> Float -> Picture
drawTown w x y s = Pictures
  [ txt 14 inkC x (y - 10) "forms and 60 ideals (line = lamp used)"
  , wallBox (x, y, s, s) Nothing []
  , Pictures [ lampFade (64, 72, 79) 0.25 (lamp13 (candOf j)) px (py + s * 0.055) (s * 0.12) | j <- [0 .. nCand - 1], j `notElem` wPick w, let (px, py) = place (candOf j) ]
  , Pictures [ Pictures [ if k >= 0 then Color (colA (40 + 150 * d2f v) c) (Line [p, place (candOf (at' (wPick w) k 0))]) else Blank
                        , Color (col (mixCol c (40, 40, 44) (0.7 * (1 - v)))) (circleAt px py (5 + 8 * d2f v)), if v < 0.4 then Color (col badC) (ringAt px py 14 1.5) else Blank ]
             | (i, (g, q)) <- zip [0 ..] (tPeople (wTown w)), let { (k, v) = usedBy w i; p@(px, py) = place q; c = if g < 0 then dimC else at' groupCol g dimC } ]
  , Pictures [ Pictures [lampAt (lamp13 (candOf j)) px (py + s * 0.075) (s * 0.17), txtC 14 inkC px (py + s * 0.11) (show k)] | (k, j) <- zip [1 :: Int ..] (wPick w), let (px, py) = place (candOf j) ]
  , txt 14 dimC x (y + s + 22) "red ring = value below 0.4.  -> pointed, up: deep" ]
  where place (a, b) = (x + d2f a * s, y + s - d2f b * s)

drawShelf :: World -> Float -> Float -> Float -> Float -> Picture
drawShelf w x y wd h = Pictures
  [ txt 14 inkC x (y - 10) "lamps to make, and how many people use them"
  , wallBox (x, y, wd, h) (Just (y + h - 50)) [ put (lamp13 (candOf j)) (px k) (y + h - 36) (min cw (h * 0.72)) | (k, j) <- zip [0 ..] (wPick w) ]
  , Pictures [ txtC 14 inkC (px k) (y + h - 12) (show (length (filter (== k) used))) | k <- [0 .. length (wPick w) - 1] ] ]
  where cw = wd / i2f (max 3 (length (wPick w)))
        px k = x + (i2f k + 0.5) * cw
        used = map (fst . usedBy w) [0 .. people - 1]

greedyJoys :: World -> [Double]               -- 欲ばり法での、0〜5 種類の満足
greedyJoys w = [ joyOf (tFit (wTown w)) (take k (tGreedy (wTown w))) | k <- [0 .. kMax] ]

netOf :: World -> [Double]                    -- 費用を引いたもの
netOf w = [ v - wCost w * i2d k | (k, v) <- zip [0 :: Int ..] (greedyJoys w) ]

drawGain :: World -> Float -> Float -> Float -> Float -> Picture
drawGain w x y wd h = Pictures
  [ plotAxes g "number of kinds and total value" "kinds ->" [0 .. 5] [0, 0.5, 1]
  , Pictures [ Pictures [Color (colA 60 glowC) (rectTL (gX g k - 9) a 18 (b - a)), (if k > 4 then txtC 14 dimC (gX g k) (b + 18) else txt 14 dimC (gX g k + 13) ((a + b) / 2 + 5)) ("+" ++ fmtN (v - u) 2)] | (k, (u, v)) <- zip (map i2d [1 ..]) (zip gs (drop 1 gs)), let { a = gY g v; b = gY g u } ]
  , curveXY g mistC 5 (zip ks (map (joyOf (tFit (wTown w))) (tExact (wTown w)))), curveXY g glowC 2.5 (zip ks gs)
  , Color (col clayC) (dashPath 2 [ (gX g k, gY g v) | (k, v) <- zip ks net ]), dotAt g (col clayC) 12 (i2d kb) (at' net kb 0)
  , dotAt g (col inkC) 13 (i2d (length (wPick w))) (joyOf (tFit (wTown w)) (wPick w)) ]
  where g = G x y wd h 0 (i2d kMax + 0.3) 0 1
        gs = greedyJoys w
        ks = map i2d [0 ..]
        net = netOf w
        kb = argMax net

drawSay :: World -> Float -> Float -> Picture
drawSay w x y = Pictures
  [ legLn mistC x y "optimal", legLn glowC (x + 105) y "greedy", txt 14 clayC (x + 200) y "- - minus cost", legDot inkC (x + 370) y "now"
  , txt 16 glowC x (y + 28) ("value now " ++ fmtN v 3 ++ (if e > 0 then "  (" ++ fmtN ((100 * v) / e) 1 ++ " % of the optimum)" else ""))
  , txt 14 inkC x (y + 52) ("with the cost, " ++ show (argMax (netOf w)) ++ " kinds are best (each costs " ++ fmtN (wCost w) 2 ++ ")") ]
  where t = wTown w
        k = length (wPick w)
        v = joyOf (tFit t) (wPick w)
        e = if k >= 1 && k <= kMax then joyOf (tFit t) (at' (tExact t) k []) else 0

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just KR -> pure (kinds 1)
  Just KL -> pure (kinds (-1))
  Just (KC 'o') -> pure (settle w { wBest = not (wBest w), wAuto = False })
  Just KU -> pure w { wCost = clampv (wCost w + 0.01) 0 0.3, wAuto = False }
  Just KD -> pure w { wCost = clampv (wCost w - 0.01) 0 0.3, wAuto = False }
  Just (KC ' ') -> pure (settle (moveOn w { wAuto = False }))
  Just (KC 'a') -> pure w { wAuto = not (wAuto w), wClock = 0 }
  Just (KC 'r') -> pure start13
  Just (KC 's') -> saveSvg "product_line" env (draw env w) >> pure w
  _ -> pure (maybe w hit (clickOf env ev))
  where
    kinds d = settle w { wK = max 1 (min kMax (wK w + d)), wAuto = False }
    s = mapSize env
    hit p@(mx, my)
      | not (inBox p (32, 128, s, s)) = w
      | j `elem` wPick w = w { wPick = filter (/= j) (wPick w), wOwn = True, wAuto = False }
      | otherwise = w { wPick = if length (wPick w) < 8 then wPick w ++ [j] else wPick w, wOwn = True, wAuto = False }
      where j = cell nCol ((mx - 32) / s) + nCol * cell nRow (1 - (my - 128) / s)
            cell n v = max 0 (min (n - 1) (floor (v * i2f n)))

-- ---------- やってみよう ----------
-- 1. 1 種類だけのとき、赤い丸はどのグループに多い？　それは「平均の人」のためのランプ？
-- 2. クリックで自分で 3 つえらび、欲ばり法や最適とくらべよう。勝てる？
-- 3. O で欲ばり法と最適を切りかえよう。ちがうランプがえらばれるのは、何種類のとき？（スペースで別の 60 人も）
-- 4. ★ fit0 を大きくする（こだわりを弱くする）と、費用まで考えたちょうどよい数はどう変わる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("欲ばり法は、最適の (1 − 1/e) 倍より必ず上（いちばん悪い例でも " ++ fmtN (100 * worst) 1 ++ " %）", length pairs == 15 && all (\(g, e) -> g <= e + 1e-12) pairs && worst >= 1 - 1 / exp 1)
  , ("でも、いつも最適とは限らない（15 例のうち " ++ show less ++ " 例で負ける）", less > 0)
  , ("種類をふやすと満足はふえ、ふえ方はだんだん小さくなる", all (\t -> let { v = [ joyOf (tFit t) (take k (tGreedy t)) | k <- [0 .. kMax] ]; d = zipWith (-) (drop 1 v) v } in all (> 0) d && and (zipWith (\a b -> b <= a + 1e-12) d (drop 1 d))) towns)
  , ("小さい品ぞろえに足すほうが、大きい品ぞろえに足すより得（でたらめな 300 組。劣モジュラ性）", all (\(da, db) -> da >= db - 1e-12) trials && length (filter (\(da, db) -> da > db + 1e-9) trials) > 50)
  , ("足して満足がへることはない。何もなければ 0", all (\(_, db) -> db >= -1e-12) trials && joyOf f3 [] == 0)
  , ("2 種類の最適は、435 組を全部ためした最大と同じ", near (maxOf [ joyOf f3 [a, b] | a <- [0 .. 29], b <- [a + 1 .. 29] ]) (joyOf f3 (at' (tExact t3) 2 [])) 1e-12)
  , ("満足は 0〜1、人数は 60", V.length f3 == 30 && V.all (\f -> U.length f == 60 && U.all (\v -> v >= 0 && v <= 1) f) f3) ]
  where
    t3 = makeTown 3
    towns = [t3, makeTown 4, makeTown 5]
    f3 = tFit t3
    pairs = [ (joyOf (tFit t) (take k (tGreedy t)), joyOf (tFit t) (at' (tExact t) k [])) | t <- towns, k <- [1 .. kMax] ]
    worst = minOf (1 : [ g / e | (g, e) <- pairs ])
    less = length (filter (\(g, e) -> g < e - 1e-9) pairs)
    trials = withSeed 131 (mapR (const trial) [1 .. 300 :: Int])
    trial = shuffled 30 >>= \o -> rndInt 4 >>= \n -> rndInt 4 >>= \m ->
      let { a = take n o; b = a ++ take (1 + m) (drop 5 o); j = take 1 (drop 29 o); gain set = joyOf f3 (set ++ j) - joyOf f3 set } in pure (gain a, gain b)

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

mapR :: (a -> R b) -> [a] -> R [b]            -- 前から順に引いて、結果を集める
mapR f = go []
  where go acc xs = case xs of
          [] -> pure (reverse acc)
          (x : rest) -> f x >>= \y -> y `seq` go (y : acc) rest

shuffled :: Int -> R [Int]                    -- 0〜n−1 をでたらめに並べる（後ろから順に入れかえる）
shuffled n = go (n - 1) (U.generate n id)
  where go i a | i <= 0 = pure (U.toList a)
               | otherwise = rndInt (i + 1) >>= \j -> go (i - 1) (a U.// [(i, a U.! j), (j, a U.! i)])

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

-- 値 (vx, vy) の位置に直径 d の点
dotAt :: G -> Color -> Float -> Double -> Double -> Picture
dotAt g c d vx vy = Color c (circleAt (gX g vx) (gY g vy) d)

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

-- 左クリックの位置（p5.js の mouseX, mouseY）
clickOf :: Env -> Event -> Maybe (Float, Float)
clickOf env ev = case ev of
  EventKey (MouseButton LeftButton) Down _ (mx, my) -> Just (mx + envW env / 2, envH env / 2 - my)
  _ -> Nothing

type Box = (Float, Float, Float, Float)       -- 左上 (x, y)、幅、高さ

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

lampAt :: Lamp -> Float -> Float -> Float -> Picture   -- あかりの広がりなしで描く（台の下のまん中が (x, y)、大きさ s）
lampAt p x y s = Translate x y (Scale (s / 100) (s / 100) (paintLamp (fineOf s) id p))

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

-- ---- 植えた答え：ことばごとの、部品の点数（この教材で決めた模型。人についての事実ではない）。項目ごとの合計は 0
dashPath :: Float -> [(Float, Float)] -> Picture   -- 点線の折れ線
dashPath sw ps = Pictures (zipWith (dashLine sw) ps (drop 1 ps))
