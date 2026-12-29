-- ============================================
-- 06 印象から形へ（逆向きに解く）─ 印象の点数を予測する式があれば、逆に「こういう印象にしたい」から形をさがせる。
-- つまみは 6 個、目標の印象は 3 個。式より未知数のほうが多いので、答えは 1 つではない：同じ印象の、ちがうランプがいくつもある。
-- 左の大きなランプは、3 つの印象を変えないように気をつけながら、6 個のつまみを動かし続けている（印象が変わらない向きだけへ進み、ずれたら直す）。
-- 1〜4 目標の例　← → ことばをえらぶ　↑↓ 目標を上下　スペース 別の答えへ　クリック 答えの一覧から　A 自動　R 最初から　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortBy)
import Data.Maybe (fromMaybe)
import Data.Ord (comparing)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word32, Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

knobs :: [String]                             -- 6 個のつまみ
knobs = ["roundness", "flare", "height", "depth", "warmth", "brightness"]

word3 :: [String]
word3 = ["ochitsuita (calm)", "koukyuu-na (luxurious)", "atarashii (novel)"]

lin6 :: [Vec]                                 -- ★ つまみが印象にどう効くか（この教材で決めた模型）
lin6 = map U.fromList [[0.6, 0.2, -0.7, 0.3, 0.8, -0.7], [-0.2, 0.1, 0.7, 0.9, 0.2, -0.4], [-0.5, -0.5, 0.3, -0.2, -0.9, 0.4]]

bend6 :: [[(Int, Int, Double)]]               -- 曲がりと相性（ことばごとに 2 つずつ：どのつまみ × どのつまみ、強さ）
bend6 = [[(2, 2, -0.9), (0, 4, 0.6)], [(3, 3, -1.0), (2, 3, 0.7)], [(1, 1, 0.8), (0, 2, -0.6)]]

wishes :: [[Double]]                          -- ★ 目標の例
wishes = [[0.7, 0.2, -0.5], [0, 0.6, 0.1], [-0.4, 0.1, 0.7], [0.4, 0.4, -0.3]]

fixDt, speed6 :: Double                       -- 散歩の刻み [秒]（画面の速さによらない固定の刻み）と速さ
fixDt = 0.02
speed6 = 0.16

-- 長さ（p5.js 版の Math.hypot と同じ計算：最大値で割ってから、桁落ちを直しながら足す）
hypotV :: [Double] -> Double
hypotV vs | m == 0 = 0
          | otherwise = sqrt (go 0 0 vs) * m
  where
    m = maximum (0 : map abs vs)
    go !s !c xs = case xs of
      (v : rest) -> let { n = v / m; a = n * n - c; p = s + a } in go p ((p - s) - a) rest
      [] -> s

imp6 :: Vec -> Vec                            -- 形 → 印象
imp6 u = U.fromList [ foldl' (\s (a, b, m) -> s + m * ix c a * ix c b) (dotV w c) bs | (w, bs) <- zip lin6 bend6 ]
  where c = U.map (subtract 0.5) u

jac6 :: Vec -> [Vec]                          -- 傾き：つまみを少し動かすと、印象がどれだけ動くか
jac6 u = [ foldl' (\g (a, b, m) -> addAt b (m * ix c a) (addAt a (m * ix c b) g)) w bs | (w, bs) <- zip lin6 bend6 ]
  where c = U.map (subtract 0.5) u
        addAt k d = U.imap (\i v -> if i == k then v + d else v)

-- Jᵀ(JJᵀ + mu)⁻¹ r：印象を r だけ動かす、いちばん小さいつまみの動き
pullBack :: [Vec] -> Vec -> Double -> Vec
pullBack j r mu = U.generate 6 (\k -> foldl' (\s (row, i) -> s + ix row k * ix z i) 0 (zip j [0 ..]))
  where z = fromMaybe (U.replicate 3 0) (solveLin (V.fromList [ U.fromList [ dotV a b + (if p == q then mu else 0) | (q, b) <- zip [0 :: Int ..] j ] | (p, a) <- zip [0 ..] j ]) r)

gapTo :: [Double] -> Vec -> Vec               -- 目標 − いまの印象
gapTo t u = U.fromList (zipWith (-) t (U.toList (imp6 u)))

missOf :: Vec -> [Double] -> Double
missOf u t = hypotV (U.toList (gapTo t u))

data Ans = Ans { aU :: !Vec, aMiss :: !Double }

solve6 :: Vec -> [Double] -> Ans              -- つまみは 0〜1 の範囲で、目標に近づける
solve6 u0 t = go (80 :: Int) u0
  where go k v | k == 0 || hypotV (U.toList r) < 1e-12 = Ans v (missOf v t)
               | otherwise = go (k - 1) (U.zipWith (\q d -> clampv (q + d) 0 1) v (pullBack (jac6 v) r 1e-3))
          where r = gapTo t v

randU :: R Vec                                -- でたらめなつまみ 6 個
randU = fmap U.fromList (mapR (const rnd) knobs)

-- でたらめな出発点 60 個から解き、たがいに離れた答えを n 個えらぶ
manyAnswers :: [Double] -> Int -> R [Ans]
manyAnswers t n = fmap choose (mapR (const (fmap (`solve6` t) randU)) [1 .. 60 :: Int])
  where
    choose every = case sortBy (comparing aMiss) every of
      [] -> []
      srt@(b : _) -> let ok = filter (\s -> aMiss s < aMiss b + 1e-6) srt in grow (min n (length ok)) ok [b]
    grow k ok out
      | length out >= k = out
      | otherwise = let ds = [ minOf [ farU (aU o) (aU s) | o <- out ] | s <- ok ]
                        i = argMax ds
                    in if at' ds i 0 < 0.02 then out else grow k ok (out ++ take 1 (drop i ok))

farU :: Vec -> Vec -> Double
farU a b = sqrt (U.foldl' (+) 0 (U.zipWith (\v w -> (v - w) * (v - w)) a b))

randDir :: R Vec                              -- でたらめな向き（長さ 1）
randDir = fmap (\d -> let l = hypotV (U.toList d) in U.map (/ l) d) (randnV 6)

flat6 :: [Vec] -> Vec -> Double -> Vec        -- 向き dir から、印象が動く分をのぞく
flat6 j dir mu = U.zipWith (-) dir (pullBack j (U.fromList (map (`dotV` dir) j)) mu)

-- 印象が変わらない向きへ h だけ進み、残ったずれを 3 回直す。はしに当たったら Nothing
walk6 :: [Double] -> Double -> Vec -> Vec -> Maybe (Vec, Vec)
walk6 t h u dir
  | l < 0.05 = Nothing
  | U.all (\q -> q >= 0.01 && q <= 0.99) v = Just (v, U.map (/ l) d)
  | otherwise = Nothing
  where
    d = flat6 (jac6 u) dir 1e-9
    l = hypotV (U.toList d)
    v = iterate fix (U.zipWith (\q e -> q + (h * e) / l) u d) !! 3
    fix w = U.zipWith (+) w (pullBack (jac6 w) (gapTo t w) 1e-9)

data World = World { wGoal :: [Double], wSel, wWish, wFrame :: !Int, wNow, wDir :: !Vec, wSols :: [Ans], wAcc, wClock :: !Double, wTrail :: [Vec], wAuto :: !Bool, wRs :: !Word32 }

start6 :: World
start6 = aim6 (headOr [] wishes) (World [] 0 0 0 U.empty U.empty [] 0 0 [] True (seedOf 1))

aim6 :: [Double] -> World -> World
aim6 t w = w { wGoal = t, wSols = sols, wNow = maybe (U.replicate 6 0.5) aU (headOr Nothing (map Just sols)), wDir = d, wTrail = [], wAcc = 0 }
  where (sols, d) = withSeed 66 (manyAnswers t 8 >>= \s -> fmap ((,) s) randDir)

reachOf :: World -> Bool
reachOf w = aMiss (headOr (Ans U.empty 9) (wSols w)) < 1e-6

main :: IO ()
main = runSketch (sketch "110-06 From impression to form" start6)
  { skBack  = col walnutC
  , skStart = \_ -> printSelfTest selfTest >> pure start6
  , skStep  = \_ dt w -> pure (step (secs dt) w)
  , skDraw  = draw
  , skEvent = event }

step :: Double -> World -> World
step dt w0 = keep (if reachOf w then stroll w { wAcc = wAcc w + dt } else w)
  where
    w1 = w0 { wClock = wClock w0 + dt, wFrame = wFrame w0 + 1 }
    w | wAuto w1 && wClock w1 > 16 = let k = (wWish w1 + 1) `mod` 4 in aim6 (at' wishes k []) w1 { wClock = 0, wWish = k }
      | otherwise = w1
    stroll v | wAcc v < fixDt = v
             | otherwise = stroll (try6 (6 :: Int) v { wAcc = wAcc v - fixDt })
    try6 k v | k == 0 = v
             | otherwise = case walk6 (wGoal v) (speed6 * fixDt) (wNow v) (wDir v) of
                 Just (u, d) -> v { wNow = u, wDir = d }
                 Nothing -> let (d, rs) = runR randDir (wRs v) in try6 (k - 1) v { wDir = d, wRs = rs }
    keep v = if wFrame v `mod` 5 == 0 then v { wTrail = forceList (take 160 (wNow v : wTrail v)) } else v   -- 新しい順

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "From impression to form: different lamps, the same impression"
      ("1-4: example goals   left/right: word   up/down: move the goal   space: another answer   click: pick an answer   A: auto " ++ onOff (wAuto w) ++ "   R: restart   S: save")
  , txt 14 (if reach then inkC else badC) 32 118 (if reach then "the form keeps changing, not the feel" else "no form fits this goal (the nearest)")
  , wallBox (32, 128, w1, h) (Just (128 + h - 76)) [put (lampOfU (wNow w)) (32 + w1 / 2) (128 + h - 50) (min (w1 * 1.02) (h * 0.74))]
  , drawMeters w x2 128 w2 reach
  , drawKnobs w x2 340 w2 (envH env - 390)
  , drawAnswers env w
  , footNote env "How form maps to impression is our own model. Other people: other formulas, other answers"
  , drawSelfTest env selfTest ]
  where
    reach = reachOf w
    (w1, x2, w2, _) = columns env
    h = envH env - 176

columns :: Env -> (Float, Float, Float, Float)
columns env = let { w1 = min 400 (envW env * 0.31); w2 = envW env * 0.29 } in (w1, 68 + w1, w2, 104 + w1 + w2)

drawMeters :: World -> Float -> Float -> Float -> Bool -> Picture
drawMeters w x y wd reach = Pictures (txt 14 inkC x (y - 10) "3 impressions (triangle = goal)" : zipWith3 one [0 :: Int ..] word3 (zip (wGoal w) (U.toList (imp6 (wNow w)))))
  where
    px q = x + 14 + d2f ((clampv q (-1.2) 1.2 + 1.2) / 2.4) * (wd - 28)
    one k t (goal, v) = let yy = y + 14 + i2f k * 58 in Pictures
      [ boardBox x (yy - 14) wd 52, txt 14 (if k == wSel w then glowC else inkC) (x + 12) (yy + 5) t, txtR 14 inkC (x + wd - 12) (yy + 5) (fmtN v 3)
      , Color (col rimC) (rectTL (px (-1.2)) (yy + 22) (px 1.2 - px (-1.2)) 5), Color (col (if reach then glowC else badC)) (rectTL (min (px 0) (px v)) (yy + 22) (abs (px v - px 0)) 5)
      , Color (col clayC) (Polygon [(px goal - 6, yy + 11), (px goal + 6, yy + 11), (px goal, yy + 20)]) ]

drawKnobs :: World -> Float -> Float -> Float -> Float -> Picture
drawKnobs w x y wd h = Pictures (txt 14 inkC x (y - 12) "6 knobs (thin line = where they were)" : zipWith one [0 ..] knobs)
  where
    st = h / 6
    n = i2f (length (wTrail w))
    one k t = let { yy = y + i2f k * st; px q = x + 124 + d2f q * (wd - 136) } in Pictures
      [ boardBox x yy wd (st - 6), txtR 14 inkC (x + 114) (yy + st / 2 + 2) t
      , Color (colA 128 brassC) (Line [ (px (ix u k), yy + 3 + (st - 12) * (n - i) / max 1 n) | (i, u) <- zip [0 ..] (wTrail w) ])
      , Color (col glowC) (rectTL (px (ix (wNow w) k) - 3) (yy + 3) 6 (st - 12)) ]

ansBox :: Env -> Int -> Box                   -- 右の一覧の i 番目の枠
ansBox env i = (x3 + i2f (i `mod` 2) * cw, 128 + i2f (i `div` 2) * ch, cw - 8, ch - 8)
  where (_, _, _, x3) = columns env
        cw = (envW env - x3 - 32) / 2
        ch = (envH env - 210) / 4

drawAnswers :: Env -> World -> Picture
drawAnswers env w = Pictures
  [ txt 14 inkC x3 118 ("answers to the same goal (" ++ show (length sols) ++ ")")
  , Pictures [ wallBox b (Just (y + h - 26)) [put (lampOfU (aU s)) (x + wd * 0.5) (y + h - 17) (min (wd * 0.9) (h * 0.8))] | (i, s) <- zip [0 ..] sols, let b@(x, y, wd, h) = ansBox env i ]
  , txt 14 (if reach then okC else badC) x3 (envH env - 62) (if reach then "all feel the same, but the knobs" else "distance to the goal: " ++ fmtN (aMiss (headOr (Ans U.empty 0) sols)) 2)
  , txt 14 (if reach then okC else badC) x3 (envH env - 42) (if reach then "are up to " ++ fmtN (maxOf (0 : [ farU (aU a) (aU b) | a <- sols, b <- sols ])) 2 ++ " apart" else "loosen the goal a little") ]
  where (_, _, _, x3) = columns env
        sols = wSols w
        reach = reachOf w

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just (KC c) | c >= '1' && c <= '4' -> let k = fromEnum c - 49 in pure (aim6 (at' wishes k []) w { wWish = k, wAuto = False })
  Just KR -> pure w { wSel = (wSel w + 1) `mod` 3, wAuto = False }
  Just KL -> pure w { wSel = (wSel w + 2) `mod` 3, wAuto = False }
  Just KU -> pure (shift6 0.1)
  Just KD -> pure (shift6 (-0.1))
  Just (KC ' ') -> let i = fromMaybe 0 (headOr Nothing [ Just k | (k, s) <- zip [0 ..] (wSols w), farU (aU s) (wNow w) < 0.02 ])
                   in pure (jump ((i + 1 + floorI (wClock w * 7)) `mod` max 1 (length (wSols w))))
  Just (KC 'a') -> pure w { wAuto = not (wAuto w), wClock = 0 }
  Just (KC 'r') -> pure start6 { wRs = wRs w }
  Just (KC 's') -> saveSvg "inverse_design" env (draw env w) >> pure w
  _ -> pure (maybe w (\p -> headOr w [ jump i | i <- [0 .. length (wSols w) - 1], inBox p (ansBox env i) ]) (clickOf env ev))
  where
    shift6 d = (aim6 [ if k == wSel w then clampv (v + d) (-1.2) 1.2 else v | (k, v) <- zip [0 ..] (wGoal w) ] w) { wAuto = False }
    jump i = w { wNow = maybe (wNow w) (U.map (\v -> clampv v 0.011 0.989) . aU) (headOr Nothing (map Just (drop i (wSols w)))), wTrail = [], wAuto = False }

-- ---------- やってみよう ----------
-- 1. 右の 8 個の答えから、いちばんちがって見える 2 つをえらぼう。印象の点数が同じだと思える？
-- 2. ↑ で「落ちついた」を上げていこう。どこで「ぴったりの形はない」になる？
-- 3. 答えがたくさんあるとき、何を決め手に 1 つをえらぶ？（作りやすさ、値段、好み、……）
-- 4. ★ lin6 の「落ちついた」の行を変えて、「背が高いほど落ちついて見える」世界を作ろう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest = withSeed 606 $
  mapR (const randU) [1 .. 20 :: Int] >>= \us ->
  mapR (`manyAnswers` 8) wishes >>= \ss ->
  let mx = [ maxOf [ farU (aU a) (aU b) | a <- s, b <- s ] | s <- ss ]
      first s = maybe (U.replicate 6 0.5) aU (headOr Nothing (map Just s))
      u0 = U.map (\v -> clampv v 0.05 0.95) (first (headOr [] ss))
      t0 = U.toList (imp6 u0)
      roam k u d far worst moved                        -- 800 歩の散歩：いちばん遠くまで動いた距離、印象のずれの最大、進んだ歩数
        | k == (0 :: Int) = pure (far, worst, moved)
        | otherwise = case walk6 t0 (speed6 * fixDt) u d of
            Nothing -> randDir >>= \e -> roam (k - 1) u e far worst moved
            Just (v, e) -> let { !f = max far (farU v u0); !m = max worst (missOf v t0) } in roam (k - 1) v e f m (moved + 1 :: Int)
      far1 = solve6 (U.replicate 6 0.5) [3, 3, 3]
      j = jac6 (first (at' ss 1 []))
  in randDir >>= \d0 -> roam 800 u0 d0 0 0 0 >>= \(far, worst, moved) -> randDir >>= \dir ->
  let fr = flat6 j dir 0
  in pure
  [ ("傾きの式は、少し動かして測った傾きと合う", and [ near (ix row k) ((ix p i - ix q i) / 2e-5) 1e-6 | u <- us, k <- [0 .. 5], let { nudge h = imp6 (U.imap (\n v -> if n == k then v + h else v) u); p = nudge 1e-5; q = nudge (-1e-5) }, (i, row) <- zip [0 ..] (jac6 u) ])
  , ("4 つの目標の例はどれも、ずれ 1e-6 以内の形が見つかる", length ss == 4 && all (\s -> not (null s) && all (\a -> aMiss a < 1e-6 && U.all (\v -> v >= 0 && v <= 1) (aU a)) s) ss)
  , ("どの目標にも、同じ印象なのに形が大きくちがう 2 つがある（つまみの離れぐあい 0.5 以上。いちばん小さい例で " ++ fmtN (minOf mx) 2 ++ "）", all (> 0.5) mx && all ((>= 4) . length) ss)
  , ("散歩のあいだ、印象のずれは 1e-6 以内のまま、形は " ++ fmtN far 2 ++ " 以上動く", moved > 300 && worst < 1e-6 && far > 0.25)
  , ("届かない目標は「届かない」とわかる（ずれが残り、つまみは範囲の中）", aMiss far1 > 1 && U.all (\v -> v >= 0 && v <= 1) (aU far1))
  , ("進む向きを、印象が動かない分だけにできる（J·d = 0）", all (\r -> near (dotV r fr) 0 1e-9) j && hypotV (U.toList fr) > 0.05) ]

-- ==================================================
-- ここから下は「ランプ工房の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（工房のランプ：くるみの木、電球のあかり、真ちゅう、夕方のしっくいの壁）
type Vec = U.Vector Double                    -- 数の列

type Mat = V.Vector Vec                       -- 数の表（行のならび）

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

brassC :: RGB
brassC = (212, 166, 86)                       -- 真ちゅう

clayC :: RGB
clayC = (226, 124, 88)                        -- れんが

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

randnV :: Int -> R Vec                        -- 標準正規乱数を n 個
randnV n = R (\s -> (U.generate n (gaussAt s), s + 2 * fromIntegral n * rngStep))

mapR :: (a -> R b) -> [a] -> R [b]            -- 前から順に引いて、結果を集める
mapR f = go []
  where go acc xs = case xs of
          [] -> pure (reverse acc)
          (x : rest) -> f x >>= \y -> y `seq` go (y : acc) rest

-- ---- 統計の小さな道具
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

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

boardBox :: Float -> Float -> Float -> Float -> Picture -- グラフや表の下にしく板
boardBox x y w h = Pictures [Color (col boardC) (rectTL x y w h), Color (col rimC) (frameTL 1 x y w h)]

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
