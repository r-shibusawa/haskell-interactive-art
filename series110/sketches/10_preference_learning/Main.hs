-- ============================================
-- 10 比べた結果から、好みの地図を（ガウス過程による好みの学習）─ 「こっちのほうが好き」を集めるだけで、まだ見せていないランプの好みまで予測する。
-- 考え方：形の近いランプは、好みも近い。だから、くらべた 2 点の「差」から、なめらかな地図をかける。くらべた場所の近くは自信があり、遠い所は自信がない。
-- 模型：P(a を選ぶ) = Φ((f(a) − f(b)) / (√2·s))。f はガウス過程。選んだ結果は「勝ち負け」だけなので、ぴったりの式がなく、山の頂上のまわりを正規分布で近似する（ラプラス近似）。
-- スペース 1 回くらべる　← → 似ている距離　V 地図の切りかえ　U あなたが答える（1 = 左、2 = 右）　A 自動　R 最初から　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl')
import Data.Maybe (fromMaybe, isJust)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word32, Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

sn10, slip :: Double                          -- ★ 模型が思うふらつき s、合成の評価者のふらつき（満足 0〜1 に対して）
sn10 = 0.3
slip = 0.1

peak10 :: [(Double, Double, Double, Double)]  -- ★ 植えた好み：（よこ, たて, 高さ, 広がり）の山 2 つ（この教材で決めた模型）
peak10 = [(0.25, 0.72, 1, 0.24), (0.8, 0.25, 0.7, 0.2)]

ells :: [Double]                              -- 似ている距離
ells = [0.12, 0.25, 0.45]

cell, maxQ :: Int                             -- 地図の細かさ、くらべる回数の上限
cell = 24
maxQ = 60

spread10 :: Int -> R [Vec]                    -- かたまらないように散らした n 個のランプ（12 か所から、いちばん離れた所を選ぶ）
spread10 n0 = go n0 []
  where
    go n out | n <= 0 = pure out
             | otherwise = mapR (const (rnd >>= \a -> rnd >>= \b -> pure (U.fromList [0.04 + 0.92 * a, 0.04 + 0.92 * b]))) [1 .. 12 :: Int] >>= \qs ->
                 go (n - 1) (out ++ take 1 (drop (argMax [ minimum (9 : map (away q) out) | q <- qs ]) qs))

away :: Vec -> Vec -> Double
away a b = hypot (ix a 0 - ix b 0) (ix a 1 - ix b 1)

like10 :: Vec -> Double
like10 q = sum' [ h * exp (negate (sq (ix q 0 - x) + sq (ix q 1 - y)) / (2 * w * w)) | (x, y, h, w) <- peak10 ]

pairNext :: R (Int, Int)
pairNext = rndInt 24 >>= \a -> rndInt 23 >>= \d -> pure (a, (a + 1 + d) `mod` 24)

judge :: V.Vector Vec -> (Int, Int) -> R (Int, Int)   -- 合成の評価者の答え（勝ち, 負け）
judge sp (a, b) = randn >>= \u -> randn >>= \v -> pure (if like10 (sp V.! a) + slip * u > like10 (sp V.! b) + slip * v then (a, b) else (b, a))

rankAgree :: [Double] -> [Double] -> Double   -- 順番の合いぐあい（ケンドールの順位相関。1 = 全部同じ順）
rankAgree a b = sum' [ signum (p - q) * signum (r - s) | ((p, r), i) <- zip ps [0 ..], (q, s) <- take i ps ] / i2d (max 1 (n * (n - 1) `div` 2))
  where ps = zip a b
        n = length ps

gridAt :: Int -> Int -> Vec
gridAt i j = U.fromList [(i2d i + 0.5) / i2d cell, (i2d j + 0.5) / i2d cell]

lamp10 :: Vec -> Lamp
lamp10 q = lampOfU (U.fromList [1 - ix q 0, 0.1 + 0.75 * ix q 0, 0.5, ix q 1, 0.9, 0.85])

data World = World { wEll, wView :: !Int, wSpots :: !(V.Vector Vec), wDuels :: [(Int, Int)], wGp :: Pref, wPr :: !(V.Vector Guess), wNext :: !(Int, Int)
                   , wSeed :: !Int, wMine :: !Bool, wClock :: !Double, wAuto :: !Bool, wTr :: [Double], wRs :: !Word32 }

start10 :: World
start10 = begin10 False (World 1 0 V.empty [] (gpPair 1 1 V.empty []) V.empty (0, 1) 1 False 0 True [] 1)

begin10 :: Bool -> World -> World
begin10 me w = refit10 w { wMine = me, wDuels = [], wTr = [], wClock = 0, wSpots = V.fromList sp, wNext = nx, wRs = rs }
  where ((sp, nx), rs) = runR (spread10 24 >>= \s -> fmap ((,) s) pairNext) (seedOf (1000 + wSeed w))

-- 1 回くらべる（ans = あなたの答え。Nothing なら合成の評価者が答える）
answer10 :: Maybe (Int, Int) -> World -> World
answer10 ans w = refit10 w { wDuels = forceList (drop (length ds - maxQ) ds), wNext = nx, wRs = rs }
  where ((d, nx), rs) = runR (maybe (judge (wSpots w) (wNext w)) pure ans >>= \q -> fmap ((,) q) pairNext) (wRs w)
        ds = wDuels w ++ [d]

refit10 :: World -> World                     -- 地図をかき直す
refit10 w = w { wGp = gp, wPr = V.fromList (forceList [ pAt gp (gridAt i j) | j <- [0 .. cell - 1], i <- [0 .. cell - 1] ])
              , wTr = if wMine w then wTr w else forceList (wTr w ++ [rankAgree [ gMu (pAt gp s) | s <- sp ] (map like10 sp)]) }
  where gp = gpPair (at' ells (wEll w) 0.25) sn10 (wSpots w) (wDuels w)
        sp = V.toList (wSpots w)

main :: IO ()
main = runSketch (sketch "110-10 Preference learning" start10)
  { skBack  = col walnutC
  , skStart = \_ -> printSelfTest selfTest >> pure start10
  , skStep  = \_ dt w -> pure (step (secs dt) w)
  , skDraw  = draw
  , skEvent = event }

step :: Double -> World -> World
step dt w0
  | not (wAuto w && not (wMine w) && wClock w > 0.4) = w
  | length (wDuels w) >= maxQ = begin10 False w { wSeed = wSeed w + 1 }
  | otherwise = answer10 Nothing w { wClock = 0 }
  where w = w0 { wClock = wClock w0 + dt }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "From comparisons to a map of preference"
      ((if wMine w then "1: I like the left   2: I like the right   U: back to the synthetic judge" else "space: compare once   U: you answer") ++ "   left/right: similar within (" ++ at' ["near", "normal", "far"] (wEll w) "" ++ ")   V: map (" ++ at' ["prediction", "doubt", "planted"] (wView w) "" ++ ")   A: auto " ++ onOff (wAuto w) ++ "   R: restart   S: save")
  , drawMap w 32 128 s
  , drawAsk w x 128 wd h1
  , smallMap w x yy s2 (if wView w == 1 then 0 else 1)
  , drawTrace w (x + s2 + 66) yy (wd - s2 - 66) h2
  , footNote env (if wMine w then "A map from your answers. They are not saved and nobody is judged" else "A synthetic judge answers. Its two peaks of taste are our own model")
  , drawSelfTest env selfTest ]
  where
    s = min (envH env - 186) (envW env * 0.42)
    x = 72 + s
    wd = envW env - x - 32
    h1 = envH env * 0.32
    yy = 128 + h1 + 62
    h2 = envH env - yy - 82
    s2 = min h2 ((wd - 40) * 0.42)

mapPic :: World -> Int -> Float -> Float -> Float -> Picture   -- 0 = 好みの予測、1 = 自信のなさ、2 = 植えた答え
mapPic w v x y s = imageAt cell cell x y s s (pixelImage cell cell 1 (\i j -> px8 (tone i (cell - 1 - j))))
  where
    mu = map gMu (V.toList (wPr w))
    (lo, hi) = (minOf mu, maxOf mu)
    tone i j = let p = fromMaybe (Guess 0 1 1) (wPr w V.!? (j * cell + i)) in case v of
      0 -> heatCol ((gMu p - lo) / max 1e-9 (hi - lo))
      1 -> mixCol (44, 40, 40) mistC (sq (clampv (gSd p) 0 1))
      _ -> heatCol (like10 (gridAt i j) / 1.05)

spotAt :: World -> Int -> Vec
spotAt w i = fromMaybe (U.fromList [0.5, 0.5]) (wSpots w V.!? i)

drawMap :: World -> Float -> Float -> Float -> Picture
drawMap w x y s = Pictures
  [ txt 14 inkC x (y - 10) (at' ["predicted liking (bright = liked)", "doubt (bright = not known yet)", "planted answer (the true taste)"] (wView w) "")
  , mapPic w (wView w) x y s
  , Color (colA 90 inkC) (Pictures [ Line [place (spotAt w a), place (spotAt w b)] | (a, b) <- wDuels w ])
  , Pictures [ lampAt (lamp10 q) px (py + s * 0.055) (s * 0.12) | q <- V.toList (wSpots w), let (px, py) = place q ]
  , if wMine w && wView w == 2 then Blank else Pictures [ Color (col c) (ringAt px py (s * 0.125) 3) | (i, c) <- [(fst (wNext w), clayC), (snd (wNext w), mistC)], let (px, py) = place (spotAt w i) ]
  , txt 14 dimC x (y + s + 22) ("-> pointed, up: deep.  Lines: compared pairs (" ++ show (length (wDuels w)) ++ ")") ]
  where place q = (x + d2f (ix q 0) * s, y + s - d2f (ix q 1) * s)

smallMap :: World -> Float -> Float -> Float -> Int -> Picture
smallMap w x y s v = Pictures
  [ txt 14 inkC x (y - 10) (if v == 1 then "doubt" else "predicted liking"), mapPic w v x y s
  , Color (col inkC) (Pictures [ circleAt (x + d2f (ix q 0) * s) (y + s - d2f (ix q 1) * s) 4 | q <- V.toList (wSpots w) ])
  , txt 14 dimC x (y + s + 20) (if v == 1 then "bright = not known yet" else "bright = liked") ]

drawAsk :: World -> Float -> Float -> Float -> Float -> Picture
drawAsk w x y wd h = Pictures
  [ txt 14 inkC x (y - 10) "next question: which do you like better?"
  , Pictures [ Pictures [ wallBox (px, y, hw, h) (Just (y + h - 52)) [put (lamp10 (spotAt w i)) (px + hw / 2) (y + h - 34) (min (hw * 0.8) (h * 0.8))], frameSel 2.5 c (px, y, hw, h)
                        , txt 14 c (px + 12) (y + 24) ((if wMine w then "key " ++ show k ++ ": " else "") ++ t) ]
             | (k, px, i, c, t) <- [(1 :: Int, x, a, clayC, "left"), (2, x + wd / 2 + 6, b, mistC, "right")] ]
  , txt 14 dimC x (y + h + 22) ("the model expects: left is chosen with " ++ fmtN (100 * p) 0 ++ " %") ]
  where hw = wd / 2 - 6
        (a, b) = wNext w
        mu i = gMu (pAt (wGp w) (spotAt w i))
        p = normCdf ((mu a - mu b) / (sqrt 2 * sn10))

drawTrace :: World -> Float -> Float -> Float -> Float -> Picture
drawTrace w x y wd h
  | wMine w = let b = argMax (map gMu (V.toList (wPr w))) in Pictures
      [ txt 14 inkC x (y - 10) "the form you may like best"
      , wallBox (x, y, wd, h) (Just (y + h - 44)) [ put (lamp10 (gridAt (b `mod` cell) (b `div` cell))) (x + wd / 2) (y + h - 28) (min (wd * 0.8) (h * 0.8)) | not (null (wDuels w)) ] ]
  | otherwise = Pictures
      [ plotAxes g "agreement with the true order" "comparisons ->" [0, 20, 40, 60] [0, 0.5, 1]
      , curveXY g glowC 3 (zip (map i2d [0 ..]) tr), dotAt g (col glowC) 10 n v, txtC 14 inkC (max (x + 24) (gX g n - 6)) (gY g v - 12) (fmtN v 2) ]
  where g = G x y wd h 0 (i2d maxQ) (-0.2) 1
        tr = wTr w
        n = i2d (length tr - 1)
        v = lastOr 0 tr

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just (KC ' ') | not (wMine w) -> pure (answer10 Nothing (if length (wDuels w) >= maxQ then begin10 False w else w)) { wAuto = False }
  Just (KC '1') | wMine w -> pure (answer10 (Just (a, b)) w)
  Just (KC '2') | wMine w -> pure (answer10 (Just (b, a)) w)
  Just (KC 'u') -> pure (begin10 (not (wMine w)) w)
  Just KR -> pure (far 1)
  Just KL -> pure (far (-1))
  Just (KC 'v') -> pure w { wView = (wView w + 1) `mod` 3 }
  Just (KC 'a') -> pure w { wAuto = not (wAuto w), wClock = 0 }
  Just (KC 'r') -> pure start10
  Just (KC 's') -> saveSvg "preference_learning" env (draw env w) >> pure w
  _ -> pure w
  where (a, b) = wNext w
        far d = refit10 w { wEll = max 0 (min 2 (wEll w + d)), wTr = take (length (wTr w) - 1) (wTr w) }

-- ---------- やってみよう ----------
-- 1. V で「植えた答え」と「好みの予測」を見くらべよう。2 つめの低い山は見つかっている？
-- 2. 「自信のなさ」が大きい所は、どんな所？　そこにあるランプの好みを、どれくらい信じてよい？
-- 3. ← → で「似ている距離」を変えると、地図のなめらかさと合いぐあいはどうなる？
-- 4. U で、あなたが 1・2 で答えよう。20 回くらいで、地図は「そうかも」と思える形になる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest = withSeed 1010 $
  fmap V.fromList (spread10 24) >>= \sp ->
  mapR (const (pairNext >>= judge sp)) [1 .. 45 :: Int] >>= \ds ->
  mapR (const (randnV (length ds))) [1 .. 20 :: Int] >>= \vs ->
  mapR (const (rnd >>= \a -> rnd >>= \b -> pure (U.fromList [2 * a - 0.5, 2 * b - 0.5]))) [1 .. 300 :: Int] >>= \qs ->
  let g = gpPair 0.25 sn10 sp ds
      kz = pKz g
      m = length ds
      ps = [ (pAt g q, minOf [ away s q | s <- V.toList sp ]) | q <- qs ]
      nearS = [ gSd p | (p, d) <- ps, d < 0.06 ]
      farS = [ gSd p | (p, d) <- ps, d > 0.35 ]
      t = rankAgree [ gMu (pAt g s) | s <- V.toList sp ] (map like10 (V.toList sp))
      u = gpPair 0.25 sn10 sp [ (b, a) | (a, b) <- ds ]
      q0 = U.fromList [0.3, 0.6]
      (o1, o2) = (U.fromList [0.3, 0.3], U.fromList [0.7, 0.7])
      one = gpPair 0.25 sn10 (V.fromList [o1, o2]) [(0, 1)]
      mu f q = gMu (pAt f q)
  in pure
  [ ("似ている度合いの表は、どんな向きにも 0 以上（半正定値）", all (\v -> dotV v (sqMul kz v) >= -1e-9) vs && isJust (cholOf (sqGen m (\i j -> sqAt kz i j + (if i == j then 1e-8 else 0)))))
  , ("自信のなさ（分散）は 0〜1 の範囲", all (\(p, _) -> gS2 p >= -1e-9 && gS2 p <= 1 + 1e-9) ps)
  , ("くらべた場所の近くは自信があり、遠い所は自信がない（" ++ fmtN (meanOf nearS) 2 ++ " と " ++ fmtN (meanOf farS) 2 ++ "）", length nearS > 5 && length farS > 5 && meanOf nearS < meanOf farS - 0.2)
  , ("ラプラス近似の頂上で、傾きの条件が合う（1e-8 以内、" ++ show (pSteps g) ++ " 歩）", pGrad g < 1e-8 && pSteps g < 40)
  , ("45 回くらべただけで、24 個の好みの順番がだいたい戻る（合いぐあい " ++ fmtN t 2 ++ "）", t > 0.55 && t <= 1)
  , ("答えを全部ひっくり返すと、地図もちょうどひっくり返る", near (mu u q0) (negate (mu g q0)) 1e-7 && abs (mu g q0) > 0.05)
  , ("1 回だけなら、勝ったほうが高く、負けたほうが同じだけ低い", mu one o1 > 0.1 && near (mu one o1) (negate (mu one o2)) 1e-9)
  , ("正規分布の確率の近似は 1e-6 以内", near (normCdf 0) 0.5 1e-6 && near (normCdf 1.96) 0.9750021 1e-6 && near (normCdf (-1)) 0.1586553 1e-6) ]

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

-- ---- 統計の小さな道具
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

px8 :: RGB -> (Word8, Word8, Word8)
px8 (r, g, b) = (w8 r, w8 g, w8 b)

heatCol :: Double -> RGB                      -- 低い（夕方の壁の色）→ 高い（あかりの色）
heatCol v = if t < 0.5 then mixCol (44, 52, 62) (150, 92, 62) (t * 2) else mixCol (150, 92, 62) (255, 214, 138) (t * 2 - 1)
  where t = clampv v 0 1

-- ---- 植えた答え：ことばごとの、部品の点数（この教材で決めた模型。人についての事実ではない）。項目ごとの合計は 0
frameSel :: Float -> RGB -> Box -> Picture    -- えらばれた枠
frameSel sw c (x, y, w, h) = Color (col c) (frameTL sw x y w h)
