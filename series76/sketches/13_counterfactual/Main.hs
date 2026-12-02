-- ============================================
-- 76-13 もしも ─ 同じ場面から「左に押したら」「押さなかったら」「右に押したら」の 3 つの未来を、世界モデルの中で同時に描く。1 つ選んで本物で確かめる
-- 世界：でこぼこの坂を走る台車（坂の傾きで加速・まさつあり）。モデル：(位置, 速さ, 押す力) → 次の変化 の小さな MLP（隠れ 32）。ずっと学び続ける
-- 3 本の「もしも」は同じ場面から始まり（まったく同じ点）、押し方だけがちがう。旗にいちばん近づく未来を選ぶ
-- 操作：← ↓ → 左に押す / 押さない / 右に押す を選ぶ（4 秒さわらなければ、モデルがいちばん良いと思ったものを自動で）/ スペース 場面を変える / R やり直し
-- ============================================
{-# LANGUAGE BangPatterns, RankNTypes #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Foldable (toList)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortBy)
import Data.Ord (comparing)
import qualified Data.Sequence as Seq
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

dt13, pushK, gravK, fricK :: Double
dt13 = 0.05                                   -- ★ 刻み [秒]
pushK = 1.6                                   -- ★ 押す力
gravK = 3                                     -- ★ 重力
fricK = 0.4                                   -- ★ まさつ

hz13, train13 :: Int
hz13 = 50                                     -- ★ 何歩先まで描くか
train13 = 6000                                -- ★ 学ぶ回数

acts :: [Double]
acts = [-1, 0, 1]

actNames :: [String]
actNames = ["<- push left", "v no push", "-> push right"]

actCol :: Int -> RGB
actCol a = at' [aqua, lilac, coral] a ink

data Phase = Choose | Running | Done deriving Eq

-- 状態 = (位置 x, 速さ v)
type S = (Double, Double)

data World = World
  { wFlag   :: !Double
  , wNet    :: !Net
  , wDX, wDY :: DS
  , wSteps  :: !Int
  , wScene  :: S
  , wPhase  :: !Phase
  , wWait   :: !Int
  , wChosen :: !Int
  , wRunK   :: !Double
  , wBM, wBT :: [[S]]                         -- 3 本のもしも（モデル・本物）
  , wScore  :: (Int, Int)
  , wLoss   :: [Double]
  , wRunNo  :: !Int
  , wRng    :: !Rng
  , wTest   :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "76-13 What if" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \env _ w -> pure (step env w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = restart (World 0.8 (Net [] 0) V.empty V.empty 0 (0, 0) Choose 0 (-1) 0 [] [] (0, 0) [] 0 (rngOf 1) [])

-- ---- 本物の世界：坂の高さ hgt(x)、傾き slope(x) = hgt'(x)
hgt :: Double -> Double
hgt x = 0.5 * x ** 4 + 0.12 * sin (5 * x + 0.5) - 0.06 * x

slope :: Double -> Double
slope x = 2 * x ** 3 + 0.6 * cos (5 * x + 0.5) - 0.06

trueStep :: S -> Double -> S
trueStep (x, v) u =
  let acc = pushK * u - gravK * slope x - fricK * v
      v' = v + dt13 * acc
  in (x + dt13 * v', v')

-- ---- モデル：入力 (x, v / 2, u) → 出力 ((x' − x) / DT / 2, (v' − v) / DT / 5)（だいたい −1〜1 にそろえる）
mIn :: S -> Double -> U.Vector Double
mIn (x, v) u = vec [x, v / 2, u]

modelStep :: Net -> S -> Double -> S
modelStep net s@(x, v) u = let o = mlpOut net (mIn s u) in (x + dt13 * 2 * outAt o 0, v + dt13 * 5 * outAt o 1)

makeData13 :: Int -> R (DS, DS)
makeData13 n = do
  ps <- replicateR n $ do
    x <- rndRange (-1.15) 1.15
    v <- rndRange (-2.4) 2.4
    k <- rndInt 3
    let u = at' acts k 0
        (tx, tv) = trueStep (x, v) u
    pure (mIn (x, v) u, vec [(tx - x) / dt13 / 2, (tv - v) / dt13 / 5])
  pure (V.fromList (map fst ps), V.fromList (map snd ps))

-- ★ 同じ s0 から、押し方 u をずっと続ける
branch :: (S -> Double -> S) -> S -> Double -> Int -> [S]
branch stepFn s0 u n = take (n + 1) (iterate (\s -> let (x, v) = stepFn s u in (clampv x (-1.5) 1.5, clampv v (-6) 6)) s0)

closest :: Double -> [S] -> Double
closest flag tr = minL [ abs (x - flag) | (x, _) <- tr ]

branchesM :: World -> S -> [[S]]
branchesM w s = [ branch (modelStep (wNet w)) s u hz13 | u <- acts ]

newScene :: World -> R World
newScene w = do
  x <- rndRange (-0.5) 0.5
  v <- rndRange (-0.8) 0.8
  u <- rnd
  f <- rndRange 0.3 0.85                      -- 旗は毎回ちがう場所
  let s = (x, v)
      w' = w { wScene = s, wFlag = (if u < 0.5 then -1 else 1) * f, wPhase = Choose, wWait = 0, wChosen = -1, wRunK = 0 }
  pure w' { wBM = branchesM w' s, wBT = [ branch trueStep s a hz13 | a <- acts ] }

restart :: World -> World
restart w =
  let (w', g) = runWith (wRng w) $ do
        seedRng (76 + wRunNo w)
        net <- mlpNew [3, 32, 2]
        (xs, ys) <- makeData13 4000
        newScene w { wNet = net, wDX = xs, wDY = ys, wSteps = 0, wScore = (0, 0), wLoss = [], wRunNo = wRunNo w + 1 }
  in w' { wRng = g }

pick :: Int -> World -> World
pick k w
  | wPhase w /= Choose = w
  | otherwise =
      let bm = branchesM w (wScene w)         -- 選んだ瞬間のモデルで描き直す
          bestM = argMin (map (closest (wFlag w)) bm)
          bestT = argMin (map (closest (wFlag w)) (wBT w))
          (a, b) = wScore w
      in w { wChosen = k, wPhase = Running, wRunK = 0, wBM = bm, wScore = (if bestM == bestT then a + 1 else a, b + 1) }

step :: Env -> World -> World
step env w0 =
  let fc = envFrame env
      (w1, g1) = if wSteps w0 < train13
        then let (net, g) = runWith (wRng w0) (foldlR (\n _ -> do { idx <- randBatch (V.length (wDX w0)) 32; pure (mlpTrain n (wDX w0) (wDY w0) idx 3e-3) }) (wNet w0) [1 .. 8 :: Int])
                 loss = if fc `mod` 15 == 0 then wLoss w0 ++ [mlpLoss net (V.take 300 (wDX w0)) (V.take 300 (wDY w0))] else wLoss w0
             in (w0 { wNet = net, wSteps = wSteps w0 + 8, wLoss = loss }, g)
        else (w0, wRng w0)
  in case wPhase w1 of
       Choose ->
         let w2 = if fc `mod` 10 == 0 then w1 { wBM = branchesM w1 (wScene w1) } else w1
             w3 = w2 { wWait = wWait w2 + 1, wRng = g1 }
         in if wWait w3 > 240 then pick (argMin (map (closest (wFlag w3)) (wBM w3))) w3 else w3
       Running ->
         let k = min (i2d hz13) (wRunK w1 + 0.5)
         in if k >= i2d hz13 then w1 { wRunK = k, wPhase = Done, wWait = 0, wRng = g1 } else w1 { wRunK = k, wRng = g1 }
       Done ->
         let w2 = w1 { wWait = wWait w1 + 1, wRng = g1 }
         in if wWait w2 > 120 then let (w3, g2) = runWith g1 (newScene w2) in w3 { wRng = g2 } else w2

draw :: Env -> World -> Picture
draw env w = view env $
  [ tankBg env
  , hudTitle env "What if: draw 3 futures from the same moment with the world model, pick one, check it for real"
      "Left / Down / Right: push left / no push / push right (automatic after 4 s)   Space new scene   R reset"
  -- ---- 坂と台車
  , panelBox tx ty tw th
  , Color (col dimc) (polyline 3 [ toS x | k <- [0 .. 120 :: Int], let x = -1.2 + 0.02 * i2d k ])
  , let (fx, fy) = toS (wFlag w)
    in Pictures [ Color (col mint) (lineW 2 (fx, fy) (fx, fy - 50)), Color (col mint) (Polygon [(fx, fy - 50), (fx + 22, fy - 43), (fx, fy - 36)]) ] ]
  ++ [ let (qx, qy) = toS (fst (at' tr (floor t) (0, 0)))
           on = wChosen w < 0 || wChosen w == a
       in Pictures ( Color (colA (if on then 170 else 50) (actCol a)) (circleAt qx (qy - 10) 18)
                   : [ let (rx', ry') = toS (fst (at' (at' (wBT w) a []) (floor t) (0, 0))) in Color (col gold) (rectTL (rx' - 14) (ry' - 22) 28 16)
                     | wPhase w /= Choose && a == wChosen w ])
     | (a, tr) <- zip [0 ..] (wBM w) ]
  ++ [ let (sx, sy) = toS (fst (wScene w)) in Color (col ink) (ringAt sx (sy - 10) 26 2)
     , note "White ring = this moment (all 3 start here)   dots = the model's what-ifs   gold cart = real" tx (ty + th + 24) dimc 13
     -- ---- 位置のグラフ：3 本のもしも（実線 = モデル、点線 = 本物。本物は選んだあとに見せる）
     , plotAxes g "time [s]" "cart position (green line = flag)" [0, 1, 2] [-1, 0, 1]
     , Color (colA 140 mint) (Line [(gx g, gY g (wFlag w)), (gx g + gw g, gY g (wFlag w))]) ]
  ++ [ Pictures [ drawCurveXs g (map fst bm) ts (actCol a) (if a == wChosen w then 4 else 2)
                , if wPhase w /= Choose then Color (col (actCol a)) (dashPath 1.5 5 5 [ (gX g t', gY g x) | (t', (x, _)) <- zip ts bt ]) else Blank ]
     | (a, bm, bt) <- zip3 [0 ..] (wBM w) (wBT w) ]
  -- ---- 右のパネル
  ++ [ panelBox rx 160 pw 300
     , note (case wPhase w of
               Choose -> "Which one? (auto in " ++ show (max 0 (ceiling (i2d (240 - wWait w) / 60) :: Int)) ++ " s)"
               Running -> "Checking in the real world..."
               Done -> "Result") (rx + 16) 190 ink 16 ]
  ++ [ let y = 226 + i2f a * 52
           cm = closest (wFlag w) (at' (wBM w) a [])
           ct = closest (wFlag w) (at' (wBT w) a [])
       in Pictures [ Color (col (actCol a)) (circleAt (rx + 24) (y - 5) 14)
                   , note (at' actNames a "" ++ (if a == wChosen w then "   <- chosen" else "")) (rx + 40) y (if a == wChosen w then gold else ink) 14
                   , note ("closest to flag: model " ++ fmtN cm 2 ++ (if wPhase w /= Choose then "   real " ++ fmtN ct 2 else "   real ?")) (rx + 40) (y + 20) dimc 13 ]
     | a <- [0 .. 2] ]
  ++ [ note ("model's best = real best: " ++ show (fst (wScore w)) ++ " / " ++ show (snd (wScore w))) (rx + 16) 400
            (if snd (wScore w) > 0 && fst (wScore w) == snd (wScore w) then mint else ink) 14
     , note ("training " ++ show (min (wSteps w) train13) ++ " / " ++ show train13) (rx + 16) 428 dimc 13
     , plotAxes g2 "time ->" "model loss (log10)" [] [-5, 0]
     , drawCurve g2 (map log10Safe (wLoss w)) gold 2
     , drawSelfTest env (wTest w) ]
  where
    tw = min (envW env - 460) 760
    tx = 40
    ty = 160
    th = 300
    toS x0 = let x = clampv x0 (-1.2) 1.2 in (tx + f2 ((x + 1.2) / 2.4) * tw, ty + th - 20 - f2 ((hgt x + 0.15) / 1.4) * (th - 40))
    t = if wPhase w == Choose then i2d (envFrame env `mod` 100) / 100 * i2d hz13 else wRunK w
    g = G tx (ty + th + 70) tw (max 120 (envH env - ty - th - 140)) 0 (i2d hz13 * dt13) (-1.3) 1.3
    ts = [ i2d k * dt13 | k <- [0 .. hz13] ]
    rx = tx + tw + 30
    pw = envW env - rx - 40
    g2 = G rx 510 pw 110 0 (max 1 (i2d (length (wLoss w) - 1))) (-5) 0

event :: Env -> Event -> World -> IO World
event _ ev w = case ev of
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure (pick 0 w)
  EventKey (SpecialKey KeyDown) Down _ _ -> pure (pick 1 w)
  EventKey (SpecialKey KeyRight) Down _ _ -> pure (pick 2 w)
  EventKey (SpecialKey KeySpace) Down _ _ -> let (w', g) = runWith (wRng w) (newScene w) in pure w' { wRng = g }
  EventKey (Char c) Down _ _
    | c == 'r' || c == 'R' -> pure (restart w)
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 学び始め（モデルがまだ下手）のときに選ぶと、モデルの一番と本物の一番は合う？
-- 2. 「押さない」のに旗に近づくのはどんな場面？（坂の勢い）
-- 3. hz13 を 100 にすると（遠い未来まで描く）、実線と点線のずれはどうなる？（03 を思い出そう）
-- 4. 4 つ目の「もしも」（右に押してから左に押す）を足すには、branch をどう変える？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest = withSeed 1 $ do
  seedRng 131
  (dx, dy) <- makeData13 300
  n1 <- mlpNew [3, 5, 2]
  n2 <- mlpNew [3, 32, 2]
  let l0 = mlpLoss n2 dx dy
  n3 <- foldlR (\n _ -> do { idx <- randBatch (V.length dx) 32; pure (mlpTrain n dx dy idx 3e-3) }) n2 [1 .. 300 :: Int]
  let s0 = (-0.2, 0.3)
      bm = [ branch (modelStep n3) s0 u 20 | u <- acts ]
      bt = [ branch trueStep s0 u 20 | u <- acts ]
      b1 = branch trueStep s0 1 20
      b2 = branch trueStep s0 1 20
      x1 tr k = fst (at' tr k (0 / 0, 0))
  pure
    [ ("坂の傾き slope = 高さ hgt の中心差分（1e-6）", and [ near (slope x) ((hgt (x + 1e-5) - hgt (x - 1e-5)) / 2e-5) 1e-6 | x <- [-1, -0.3, 0.2, 0.9] ])
    , ("モデルの逆伝播の勾配 = 中心差分（相対 1e-4）", mlpGradCheck n1 (V.take 6 dx) (V.take 6 dy) < 1e-4)
    , ("300 回学ぶと、損失が半分より小さくなる", mlpLoss n3 dx dy < 0.5 * l0)
    , ("3 本のもしもは、まったく同じ場面から始まる（モデルも本物も）"
      , all (\tr -> headOr (0 / 0, 0 / 0) tr == s0) (bm ++ bt) && x1 (at' bm 0 []) 1 /= x1 (at' bm 2 []) 1)
    , ("同じ押し方なら、同じ未来（くり返しても同じ）", and (zipWith (==) b1 b2))
    , ("本物：右に押し続けた未来は、左に押し続けた未来より右（20 歩後）", x1 (at' bt 2 []) 20 > x1 (at' bt 0 []) 20 + 0.1) ]

-- ==================================================
-- ここから下は「世界モデルの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（夢の水槽：深い青緑の水、うすい水色の文字、さんご色と金色）
type RGB = (Float, Float, Float)

bgc, ink, gold, coral, aqua, mint, lilac, rose, dimc, panelc, linec, gridc, redc :: RGB
bgc = (8, 44, 54)                             -- 背景（深い青緑）
ink = (226, 246, 244)                         -- 文字（うすい水色がかった白）
gold = (255, 204, 80)
coral = (255, 120, 100)
aqua = (110, 220, 226)
mint = (140, 232, 172)
lilac = (190, 172, 250)
rose = (250, 150, 190)
dimc = (130, 178, 184)
panelc = (12, 62, 74)
linec = (44, 104, 116)
gridc = (20, 70, 82)
redc = (255, 90, 90)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- clampv(v, a, b)：はさむ（NaN なら a に戻す）
clampv :: Double -> Double -> Double -> Double
clampv v a b = if isNaN v then a else if v < a then a else if v > b then b else v

clampF' :: Float -> Float -> Float -> Float
clampF' v a b = if isNaN v then a else if v < a then a else if v > b then b else v

sumOf :: [Double] -> Double                   -- 左から順に足す（JavaScript の for と同じ順番）
sumOf = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

f2 :: Double -> Float                         -- 描くときの Float（NaN は 0）
f2 v = if isFin v then realToFrac v else 0

i2f :: Int -> Float
i2f = fromIntegral

i2d :: Int -> Double
i2d = fromIntegral

-- JavaScript の Math.round（.5 は大きいほうへ）と Math.floor
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

floorI :: Double -> Int
floorI v = if isNaN v || isInfinite v then 0 else floor (clampv v (-1e15) 1e15)

-- Math.max・Math.min と同じく NaN が混じったら NaN
maxN, minN :: Double -> Double -> Double
maxN a b = if isNaN a || isNaN b then 0 / 0 else max a b
minN a b = if isNaN a || isNaN b then 0 / 0 else min a b

-- Math.max(...a)・Math.min(...a)（NaN が混じれば NaN、空なら −∞・+∞）
maxL, minL :: [Double] -> Double
maxL = foldl' maxN (-1 / 0)
minL = foldl' minN (1 / 0)

-- Math.hypot(a, b, …)（JavaScript エンジンと同じ計算：最大で割ってから足す）
hypotJs :: [Double] -> Double
hypotJs xs
  | any isInfinite xs = 1 / 0
  | any isNaN xs = 0 / 0
  | mx == 0 = 0
  | otherwise = sqrt s * mx
  where
    mx = foldl' (\m v -> let a = abs v in if a > m then a else m) 0 xs
    (s, _) = foldl' (\(sm, c) v -> let n = abs v / mx
                                       su = n * n - c
                                       p = sm + su
                                   in (p, (p - sm) - su)) (0, 0) xs

hypot :: Double -> Double -> Double
hypot a b = hypotJs [a, b]

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

lastOr :: a -> [a] -> a
lastOr d xs = if null xs then d else last xs

-- リストの i 番目を f で変える
modifyAt :: Int -> (a -> a) -> [a] -> [a]
modifyAt i f xs = [if k == i then f x else x | (k, x) <- zip [0 ..] xs]

setAt :: Int -> a -> [a] -> [a]
setAt i v = modifyAt i (const v)

-- 長さ n までに（古いものから捨てる。p5.js 版の push → shift）
pushCap :: Int -> a -> [a] -> [a]
pushCap n v xs = let ys = xs ++ [v] in if length ys > n then drop (length ys - n) ys else ys

-- いちばん小さい値の番号（同点なら小さい番号。p5.js 版の argMin）
argMin :: [Double] -> Int
argMin xs = fst (foldl' (\(bi, bv) (i, v) -> if v < bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))

-- 1 次元の配列の i 番目（なければ 0）
outAt :: U.Vector Double -> Int -> Double
outAt v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

vec :: [Double] -> U.Vector Double
vec = U.fromList

-- 数を書く（p5.js 版の fmtN：toFixed(d)、"-0.00" は "0.00" に。∞ は画面では inf）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "-" else "") ++ fixedDigits n d
  where n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer

fixedDigits :: Integer -> Int -> String
fixedDigits n d =
  let ds = show n
      padded = replicate (d + 1 - length ds) '0' ++ ds
      (ip, fp) = splitAt (length padded - d) padded
  in if d > 0 then ip ++ "." ++ fp else ip

-- v.toExponential(d)（例 6.7e-9）
toExpN :: Int -> Double -> String
toExpN d v
  | not (isFin v) = jsNum v
  | v == 0 = "0" ++ (if d > 0 then "." ++ replicate d '0' else "") ++ "e+0"
  | otherwise =
      let a = toRational (abs v)
          top = 10 ^ (d + 1) :: Integer
          e0 = floor (logBase 10 (abs v)) :: Int
          pick e = (floor (a / (10 ^^ (e - d)) + 1 / 2) :: Integer, e)
          (n1, e1) = let (n, e) = pick e0 in if n >= top then pick (e0 + 1) else if n < top `div` 10 then pick (e0 - 1) else (n, e)
          (n2, e2) = if n1 >= top then (n1 `div` 10, e1 + 1) else (n1, e1)
          ds = show n2
      in (if v < 0 then "-" else "") ++ take 1 ds ++ (if d > 0 then "." ++ drop 1 ds else "") ++ "e" ++ (if e2 >= 0 then "+" else "-") ++ show (abs e2)

-- JavaScript の数の書き方（String(v)：いちばん短い 10 進数）
jsNum :: Double -> String
jsNum v
  | isNaN v = "NaN"
  | isInfinite v = if v > 0 then "Infinity" else "-Infinity"
  | v == 0 = "0"
  | v < 0 = '-' : jsNum (negate v)
  | otherwise =
      let (ds0, e) = floatToDigits 10 v
          ds = concatMap show ds0
          k = length ds
      in if e >= k && e <= 21 then ds ++ replicate (e - k) '0'
         else if e > 0 && e <= 21 then take e ds ++ "." ++ drop e ds
         else if e > -6 && e <= 0 then "0." ++ replicate (negate e) '0' ++ ds
         else take 1 ds ++ (if k > 1 then "." ++ drop 1 ds else "") ++ "e" ++ (if e - 1 >= 0 then "+" else "-") ++ show (abs (e - 1))

-- +v.toPrecision(k)（有効数字 k 桁に丸めた数）と、その書き方（目盛りの数）
roundPrec :: Int -> Double -> Double
roundPrec k v
  | not (isFin v) || v == 0 = 0
  | otherwise =
      let a = toRational (abs v)
          e0 = floor (logBase 10 (abs v)) :: Int
          top = 10 ^ k :: Integer
          pick e = (floor (a / (10 ^^ (e - k + 1)) + 1 / 2) :: Integer, e)
          (n1, e1) = let (n, e) = pick e0 in if n >= top then pick (e0 + 1) else if n < top `div` 10 then pick (e0 - 1) else (n, e)
          (n2, e2) = if n1 >= top then (n1 `div` 10, e1 + 1) else (n1, e1)
          r = fromRational (fromIntegral n2 * 10 ^^ (e2 - k + 1)) :: Double
      in if v < 0 then negate r else r

precN :: Int -> Double -> String
precN k = jsNum . roundPrec k

-- ---- 種つきの乱数（同じ種なら毎回同じ列 → 実験をくり返せる。p5.js 版の mulberry32 と同じ）
newtype Rng = Rng Word32

rndOut :: Word32 -> Double
rndOut a =
  let t1 = (a `xor` (a `shiftR` 15)) * (a .|. 1)
      t2 = t1 `xor` (t1 + (t1 `xor` (t1 `shiftR` 7)) * (t1 .|. 61))
  in fromIntegral (t2 `xor` (t2 `shiftR` 14)) / 4294967296

-- 乱数を順に引く計算（p5.js 版で rnd() を呼ぶ順をそのまま書ける）。状態 = いまの乱数の列
newtype R a = R { runR :: Rng -> (a, Rng) }

instance Functor R where
  fmap f (R g) = R (\s -> case g s of (a, !s') -> (f a, s'))
instance Applicative R where
  pure a = R (\s -> (a, s))
  R f <*> R g = R (\s -> case f s of (h, !s1) -> case g s1 of (a, !s2) -> (h a, s2))
instance Monad R where
  R g >>= k = R (\s -> case g s of (a, !s1) -> runR (k a) s1)

-- seedRng(s)：列を種 s から始め直す（0 なら 1）
seedRng :: Int -> R ()
seedRng s = R (\_ -> ((), rngOf s))

rngOf :: Int -> Rng
rngOf s = let w = fromIntegral s :: Word32 in Rng (if w == 0 then 1 else w)

-- 種 s から始めて結果だけ
withSeed :: Int -> R a -> a
withSeed s m = fst (runR m (rngOf s))

-- 乱数の列 g で計算して、(結果, 進んだ列)
runWith :: Rng -> R a -> (a, Rng)
runWith g m = runR m g

-- いまの列を覚えておいて、あとで戻す（p5.js 版の keep = rngState … rngState = keep）
keepRng :: R a -> R a
keepRng m = R (\s -> (fst (runR m s), s))

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\(Rng s) -> let a = s + 0x6d2b79f5 in (rndOut a, Rng a))

rndRange :: Double -> Double -> R Double      -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd

rndInt :: Int -> R Int                        -- 0〜n−1 の整数
rndInt n = fmap (\u -> floorI (u * i2d n)) rnd

-- 標準正規分布（ボックス-ミュラー、u = 1 − rnd() なので log(0) にならない）
randn :: R Double
randn = do
  u0 <- rnd
  v <- rnd
  let u = 1 - u0
  pure (sqrt (-2 * log u) * cos (2 * pi * v))

-- 0〜n−1 から b 個（重なりあり）
randBatch :: Int -> Int -> R [Int]
randBatch n b = replicateR b (rndInt n)

-- n 回くり返して結果を順に集める（1 回ずつ状態を進める）
replicateR :: Int -> R a -> R [a]
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

-- 乱数を使う左たたみ込み（JavaScript の for で状態を書きかえていく計算）
foldlR :: (b -> a -> R b) -> b -> [a] -> R b
foldlR f = go
  where go !acc [] = pure acc
        go !acc (x : xs) = f acc x >>= \a -> go a xs

-- ---- 小さなニューラルネット（tanh の隠れ層、出力は線形）。勾配は手で書いた逆伝播、最適化は Adam
-- 層の重み lW の (o · 入力の数 + i) 番目 = 入力 i → 出力 o。lMW lVW lMB lVB は Adam の平均と 2 乗の平均
data Layer = Layer { lIn, lOut :: !Int, lW, lB, lMW, lVW, lMB, lVB :: !(U.Vector Double) }

data Net = Net { nL :: [Layer], nT :: !Int }

type Grads = [(U.Vector Double, U.Vector Double)]   -- 層ごとの (∂損失/∂W, ∂損失/∂b)

type DS = V.Vector (U.Vector Double)                 -- データ（入力や答えの列）

-- 重みは種つきの乱数で（wscale / √入力の数 倍の正規分布）、バイアスは 0
mlpNew :: [Int] -> R Net
mlpNew = mlpNewS 1

mlpNewS :: Double -> [Int] -> R Net
mlpNewS wscale sizes = do
  ls <- mapM mk (zip sizes (drop 1 sizes))
  pure (forceNet (Net ls 0))
  where
    mk (nin, nout) = do
      let sc = (if wscale == 0 then 1 else wscale) / sqrt (i2d nin)
          z n = U.replicate n 0
      ws <- replicateR (nin * nout) randn
      pure (Layer nin nout (U.fromList (map (* sc) ws)) (z nout) (z (nin * nout)) (z (nin * nout)) (z nout) (z nout))

-- 各層の出力を全部返す（acts !! 0 = 入力、最後 = 答え。逆伝播で使う）
mlpForward :: Net -> U.Vector Double -> [U.Vector Double]
mlpForward net x = x : go x (nL net)
  where
    go _ [] = []
    go h (l : rest) = let o = layerFwd (null rest) l h in o `seq` (o : go o rest)

-- 1 つの層：o_i = Σ_j W(i·入力 + j) h_j + b_i（最後の層以外は tanh）。0 の入力は飛ばす（画像は 0 が多い）
layerFwd :: Bool -> Layer -> U.Vector Double -> U.Vector Double
layerFwd lastL l h = U.create $ do
  let nin = min (lIn l) (U.length h)
      nout = lOut l
      w = lW l
  o <- UM.replicate nout 0
  let goJ !j = when (j < nin) $ do
        let hj = U.unsafeIndex h j
        when (hj /= 0) (goI j hj 0)
        goJ (j + 1)
      goI !j !hj !i = when (i < nout) $ do
        v <- UM.unsafeRead o i
        UM.unsafeWrite o i (v + U.unsafeIndex w (i * lIn l + j) * hj)
        goI j hj (i + 1)
      fin !i = when (i < nout) $ do
        v <- UM.unsafeRead o i
        let s = v + U.unsafeIndex (lB l) i
        UM.unsafeWrite o i (if lastL then s else tanh s)
        fin (i + 1)
  goJ 0
  fin 0
  pure o

mlpOut :: Net -> U.Vector Double -> U.Vector Double
mlpOut net x = lastOr U.empty (mlpForward net x)

-- 勾配をためる箱（p5.js 版の gW, gb）
type MG s = [(UM.MVector s Double, UM.MVector s Double)]

newMG :: Net -> ST s (MG s)
newMG net = mapM (\l -> (,) <$> UM.replicate (lIn l * lOut l) 0 <*> UM.replicate (lOut l) 0) (nL net)

-- ★ 逆伝播：dy = ∂損失/∂答え。勾配を箱 mg に足し込み、∂損失/∂入力 を返す（mg が Nothing なら足し込まない = noParam）
mlpBackward :: Net -> Maybe (MG s) -> [U.Vector Double] -> U.Vector Double -> ST s (U.Vector Double)
mlpBackward net mg acts dy = go (reverse (zip3 [0 :: Int ..] (nL net) boxes)) dy
  where
    boxes = maybe (repeat Nothing) (map Just) mg
    go [] g = pure g
    go ((li, l, box) : rest) g0 = do
      let nin = lIn l
          nout = lOut l
          w = lW l
          inp = U.take nin (at' acts li U.empty U.++ U.replicate nin 0)   -- 長さを nin にそろえる
          g = U.take nout (g0 U.++ U.replicate nout 0)
      gin <- UM.replicate nin 0
      let goI !i = when (i < nout) $ do
            let gi = U.unsafeIndex g i
                r = i * nin
            when (gi /= 0) $ do
              case box of
                Just (gw, gb) -> do
                  v0 <- UM.unsafeRead gb i
                  UM.unsafeWrite gb i (v0 + gi)
                  let goW !j = when (j < nin) $ do
                        let hj = U.unsafeIndex inp j
                        when (hj /= 0) $ do
                          v <- UM.unsafeRead gw (r + j)
                          UM.unsafeWrite gw (r + j) (v + gi * hj)
                        goW (j + 1)
                  goW 0
                Nothing -> pure ()
              let goG !j = when (j < nin) $ do
                    v <- UM.unsafeRead gin j
                    UM.unsafeWrite gin j (v + U.unsafeIndex w (r + j) * gi)
                    goG (j + 1)
              goG 0
            goI (i + 1)
          goT !j = when (j < nin) $ do                   -- tanh の微分 = 1 − tanh²
            let hj = U.unsafeIndex inp j
            v <- UM.unsafeRead gin j
            UM.unsafeWrite gin j (v * (1 - hj * hj))
            goT (j + 1)
      goI 0
      when (li > 0) (goT 0)
      g' <- U.unsafeFreeze gin
      go rest g'

-- 箱をいくつか用意して body を走らせ、(body の結果, ネットごとの勾配) を返す（p5.js 版の mlpZero → mlpBackward … → gW, gb）
withGrads :: [Net] -> (forall s. [MG s] -> ST s a) -> (a, [Grads])
withGrads nets body = runST $ do
  mgs <- mapM newMG nets
  a <- body mgs
  gs <- mapM (mapM (\(a1, b1) -> (,) <$> U.freeze a1 <*> U.freeze b1)) mgs
  pure (a, gs)

-- 1 つのネットで、例ごとに (入力, ∂損失/∂答え を作る関数) を逆伝播して勾配を集める
gradsOf :: Net -> [(U.Vector Double, U.Vector Double -> U.Vector Double)] -> Grads
gradsOf net samples = headOr [] (snd (withGrads [net] (\mgs -> forM_ samples (\(x, dyOf) -> do
  let acts = mlpForward net x
  _ <- mlpBackward net (Just (headOr [] mgs)) acts (dyOf (lastOr U.empty acts))
  pure ()))))

-- Adam（勾配は nb 個の平均にする。±50 で切る）
adamStep :: Net -> Grads -> Double -> Double -> Net
adamStep net gs lr nb = forceNet (Net (zipWith upd (nL net) (gs ++ repeat (U.empty, U.empty))) t)
  where
    t = nT net + 1
    b1 = 0.9
    b2 = 0.999
    c1 = 1 - b1 ** i2d t
    c2 = 1 - b2 ** i2d t
    upd l (gw, gb) =
      let (w', mw', vw') = one (lW l) gw (lMW l) (lVW l)
          (b', mb', vb') = one (lB l) gb (lMB l) (lVB l)
      in l { lW = w', lB = b', lMW = mw', lVW = vw', lMB = mb', lVB = vb' }
    one p g m v =
      let gi k = clampv (outAt g k / nb) (-50) 50
          m' = U.imap (\k mk -> b1 * mk + (1 - b1) * gi k) m
          v' = U.imap (\k vk -> let q = gi k in b2 * vk + (1 - b2) * q * q) v
          p' = U.izipWith (\k pk mk -> pk - (lr * mk / c1) / (sqrt (U.unsafeIndex v' k / c2) + 1e-8)) p m'
      in (p', m', v')

forceNet :: Net -> Net
forceNet n = foldr (\l u -> lW l `seq` lB l `seq` lMW l `seq` lVW l `seq` lMB l `seq` lVB l `seq` u) () (nL n) `seq` n

-- 平均二乗誤差 ½ mean Σ (y − ŷ)²
mlpLoss :: Net -> DS -> DS -> Double
mlpLoss net xs ys =
  let n = V.length xs
      one !s k = let o = mlpOut net (xs V.! k)
                     y = ys V.! k
                 in foldl' (\a i -> let d = U.unsafeIndex o i - outAt y i in a + 0.5 * (d * d)) s [0 .. U.length o - 1]
  in if n == 0 then 0 else foldl' one 0 [0 .. n - 1] / i2d n

-- ミニバッチ idx で 1 回学習
mlpTrain :: Net -> DS -> DS -> [Int] -> Double -> Net
mlpTrain net xs ys idx lr =
  let g = gradsOf net [ (xs V.! k, \o -> U.imap (\i v -> v - outAt (ys V.! k) i) o) | k <- idx ]
  in adamStep net g lr (i2d (max 1 (length idx)))

-- 数 1 つ（ネット n の層 k の W か b の i 番目）を v にしたネットたち
setParam :: [Net] -> Int -> Int -> Bool -> Int -> Double -> [Net]
setParam nets n k isB i v = modifyAt n (\net -> net { nL = modifyAt k (\l -> if isB then l { lB = lB l U.// [(i, v)] } else l { lW = lW l U.// [(i, v)] }) (nL net) }) nets

-- ★ 勾配チェック：手で書いた勾配と、数を ±h ずらした中心差分 (L(θ+h) − L(θ−h)) / 2h の相対誤差の最大
--   W と b のそれぞれから、長さ ÷ every ごとに 1 つずつ（p5.js 版と同じ番号）
gradAgreeN :: Int -> [Net] -> [Grads] -> ([Net] -> Double) -> Double
gradAgreeN every nets gss lossFn = foldl' one 0 cases
  where
    hh = 1e-5
    cases = [ (n, k, isB, i, p, g)
            | (n, net, gs) <- zip3 [0 ..] nets gss
            , (k, l, (gw, gb)) <- zip3 [0 ..] (nL net) gs
            , (isB, p, g) <- [(False, lW l, gw), (True, lB l, gb)]
            , i <- [0, max 1 (U.length p `div` every) .. U.length p - 1] ]
    one worst (n, k, isB, i, p, g) =
      let keep = p U.! i
          lp = lossFn (setParam nets n k isB i (keep + hh))
          lm = lossFn (setParam nets n k isB i (keep - hh))
          fd = (lp - lm) / (2 * hh)
          gi = outAt g i
      in maxN worst (abs (fd - gi) / maxN 1e-6 (abs fd + abs gi))

gradAgree :: [Net] -> [Grads] -> ([Net] -> Double) -> Double
gradAgree = gradAgreeN 5

-- 逆伝播の勾配 = 中心差分（相対誤差の最大）。損失は平均二乗誤差
mlpGradCheck :: Net -> DS -> DS -> Double
mlpGradCheck net xs ys =
  let n = i2d (V.length xs)
      g = gradsOf net [ (xs V.! k, \o -> U.imap (\i v -> (v - outAt (ys V.! k) i) / n) o) | k <- [0 .. V.length xs - 1] ]
  in gradAgreeN 7 [net] [g] (\ns -> mlpLoss (headOr net ns) xs ys)

-- ---- グラフの道具：G { 左上 x y, 幅 w, 高さ h, x の範囲 x0〜x1, y の範囲 y0〜y1 }
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX :: G -> Double -> Float
gX g v = gx g + f2 (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g

gY :: G -> Double -> Float
gY g v = gy g + gh g - f2 (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

-- 枠と目盛り（目盛りの数は有効数字 4 桁）、x 軸と y 軸の名前
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures
  [ Color (col linec) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , Pictures [ sayT (precN 4 v) (gX g v) (gy g + gh g + 4) 14 (col dimc) True | v <- xt ]
  , Pictures [ sayRM (precN 4 v) (gx g - 5) (gY g v) 14 (col dimc) | v <- yt ]
  , sayR xl (gx g + gw g) (gy g + gh g + 34) 14 (col ink)
  , say yl (gx g) (gy g - 8) 14 (col ink) ]

-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w。1 以下は細い線）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> if w <= 1 then Line pts else thickPath w pts
  _ -> Blank

-- arr !! i を x = xOf i に。長いときは間引いて 600 点まで
drawCurveX :: G -> [Double] -> Color -> Float -> (Int -> Double) -> Picture
drawCurveX g arr c sw xOf =
  let n = length arr
      stride = max 1 ((n + 599) `div` 600)
      pts = [ (gX g (xOf i), gY g v) | (i, v) <- zip [0 ..] arr, i `mod` stride == 0, isFin v ]
  in Color c (polyline sw pts)

-- arr !! i を x = i に
drawCurve :: G -> [Double] -> RGB -> Float -> Picture
drawCurve g arr c sw = drawCurveX g arr (col c) sw i2d

-- arr !! i を x = xs !! i に
drawCurveXs :: G -> [Double] -> [Double] -> RGB -> Float -> Picture
drawCurveXs g arr xs c sw = let xv = U.fromList xs in drawCurveX g arr (col c) sw (\i -> outAt xv i)

-- 凡例：items = [(色, 名前)]
legend :: Float -> Float -> [(RGB, String)] -> Picture
legend x y items = Pictures [ Pictures [ Color (col c) (rectTL x (yy - 5) 16 10), sayLM s (x + 22) yy 14 (col ink) ] | (k, (c, s)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]

-- 矢印（太さ wt、先の大きさ hs）
arrowLine :: Float -> Float -> Float -> Float -> Float -> Float -> Picture
arrowLine wt x1 y1 x2 y2 hs =
  let l0 = hyp (x2 - x1) (y2 - y1)
      l = if l0 == 0 || isNaN l0 then 1 else l0
      ux = (x2 - x1) / l
      uy = (y2 - y1) / l
  in Pictures [ lineW wt (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
              , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ]

log10Safe :: Double -> Double
log10Safe v = logBase 10 (maxN 1e-12 v)

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- 水槽の背景（上が少し明るい水と、40 ピクセルの格子）
tankBg :: Env -> Picture
tankBg env =
  let w = envW env
      h = envH env
      (r0, g0, b0) = bgc
      bands = [ Color (col (r0 + 10 * (1 - t), g0 + 22 * (1 - t), b0 + 22 * (1 - t))) (rectTL 0 y w 24)
              | k <- [0 .. ceiling (h / 24) :: Int], let y = i2f k * 24, let t = y / max 1 h ]
      grid = [ Line [(x, 0), (x, h)] | k <- [0 .. floor (w / 40) :: Int], let x = i2f k * 40 ]
          ++ [ Line [(0, y), (w, y)] | k <- [0 .. floor (h / 40) :: Int], let y = i2f k * 40 ]
  in Pictures (bands ++ [Color (col gridc) (Pictures grid)])

-- 画面の文字は ASCII だけ（∞ や − などは近い ASCII に直す）
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '∞' -> "inf"; '−' -> "-"; '×' -> "x"; '≈' -> "~"; '≤' -> "<="; '≥' -> ">="; '→' -> "->"; '←' -> "<-"
          '·' -> "."; '…' -> "..."; '✓' -> "OK"; '✗' -> "x"; 'π' -> "pi"; 'α' -> "alpha"; 'β' -> "b"; 'θ' -> "theta"
          'ω' -> "omega"; 'τ' -> "tau"; 'Δ' -> "d"; '°' -> " deg"; '²' -> "^2"; '³' -> "^3"; 'μ' -> "mu"; '±' -> "+-"
          'σ' -> "s"; 'φ' -> "phi"; 'ψ' -> "psi"; 'ε' -> "eps"; 'γ' -> "gamma"; 'λ' -> "lambda"; 'η' -> "eta"
          'Σ' -> "sum "; '√' -> "sqrt"; '≠' -> "!="; '↑' -> "^"; '↓' -> "v"; '≪' -> "<<"; 'Î' -> "I^"
          _ -> [c]

-- 左下が (x, y) の文字（y は文字の下の線 = BASELINE）
say :: String -> Float -> Float -> Float -> Color -> Picture
say s x y size c = Translate x y (Scale 1 (-1) (label 0 0 size c (asciiText s)))

-- 中央揃え・右揃えの文字（y は文字の下の線）
sayC, sayR :: String -> Float -> Float -> Float -> Color -> Picture
sayC s x y size c = say s (x - textW s size / 2) y size c
sayR s x y size c = say s (x - textW s size) y size c

-- 上下も中央に（textAlign(CENTER, CENTER)）
sayM :: String -> Float -> Float -> Float -> Color -> Picture
sayM s x y size c = sayC s x (y + size * 0.4) size c

-- 左揃え・右揃えで上下は中央（textAlign(LEFT, CENTER)、(RIGHT, CENTER)）
sayLM, sayRM :: String -> Float -> Float -> Float -> Color -> Picture
sayLM s x y size c = say s x (y + size * 0.4) size c
sayRM s x y size c = sayR s x (y + size * 0.4) size c

-- 上が y の文字（textAlign(…, TOP)）。center = True なら中央揃え
sayT :: String -> Float -> Float -> Float -> Color -> Bool -> Picture
sayT s x y size c center = (if center then sayC else say) s x (y + size * 0.85) size c

-- p5.js 版の note(s, x, y, 色, 大きさ)：左揃え・BASELINE（大きさは 14 より小さくしない）
note :: String -> Float -> Float -> RGB -> Float -> Picture
note s x y c sz = say s x y (max 14 sz) (col c)

textW :: String -> Float -> Float             -- 文字の幅（だいたい）
textW s size = fromIntegral (length (asciiText s)) * size * 0.72

-- 幅 w に収まるように単語の切れ目で折り返す
wrapText :: Float -> Float -> String -> [String]
wrapText w size s = concatMap wrapLine (lines s)
  where
    wrapLine ln = go "" (toks (dropWhile (== ' ') ln))
    toks str = case break (== ' ') str of
      ("", _) -> []
      (wd, rest) -> let (sp, rest') = span (== ' ') rest in (wd, sp) : toks rest'
    go cur [] = [cur | not (null cur)]
    go cur ((wd, sp) : ts) =
      let cand = cur ++ wd
      in if null cur || textW cand size <= w then go' cand sp ts else trimR cur : go' wd sp ts
    go' cur sp ts = if null ts then [cur] else go (cur ++ sp) ts
    trimR = reverse . dropWhile (== ' ') . reverse

-- 中心 (x, y)、直径 d の円（p5.js の circle）
circleAt :: Float -> Float -> Float -> Picture
circleAt x y d = Translate x y (disc (max 0 d / 2))

-- 直径 d、太さ wt の輪
ringAt :: Float -> Float -> Float -> Float -> Picture
ringAt x y d wt = Translate x y (ring (max 0 d / 2) wt)

-- 左上が (x, y) の塗りつぶした長方形
rectTL :: Float -> Float -> Float -> Float -> Picture
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

-- 左上が (x, y) の長方形の枠（太さ wt）
frameTL :: Float -> Float -> Float -> Float -> Float -> Picture
frameTL wt x y w h = if wt <= 1 then Line [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]
                     else thickPath wt [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y - wt / 2)]

hyp :: Float -> Float -> Float
hyp a b = sqrt (a * a + b * b)

-- 太さ wt の線分（1 以下は細い線）
lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

-- パネル（p5.js 版の角の丸い長方形）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Color (col panelc) (rectTL x y w h)

-- 左上の見出しと操作の説明（説明は幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (say t 30 38 22 (col ink) : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])

-- 点線の折れ線（太さ wt、線 on、すき間 off ピクセル）
dashPath :: Float -> Float -> Float -> [(Float, Float)] -> Picture
dashPath wt on off pts = Pictures (go 0 (zip pts (drop 1 pts)))
  where
    per = on + off
    go _ [] = []
    go ph (((x1, y1), (x2, y2)) : rest) =
      let l = hyp (x2 - x1) (y2 - y1)
          pieces = [ lineW wt (lerpP a) (lerpP b)
                   | k <- [0 .. ceiling ((l + ph) / per) :: Int]
                   , let s0 = i2f k * per - ph
                   , let a = max 0 s0
                   , let b = min l (s0 + on)
                   , b > a ]
          lerpP s = if l <= 0 then (x1, y1) else (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)
          ph' = let q = ph + l in q - per * i2f (floor (q / per) :: Int)
      in pieces ++ go ph' rest

-- ---- 自己テストの道具
near :: Double -> Double -> Double -> Bool
near a b tol = isFin a && abs (a - b) <= tol

-- 結果を端末に出す（テスト中は失敗した項目とまとめの 1 行だけ）
printSelfTest :: [(String, Bool)] -> IO ()
printSelfTest rs = do
  hSetEncoding stdout utf8
  quiet <- lookupEnv "ART_TEST"
  let shown = if quiet == Nothing then rs else filter (not . snd) rs
  mapM_ (\(nm, ok) -> putStrLn ((if ok then "OK    " else "FAIL  ") ++ nm)) shown
  putStrLn (selfTestLine rs)

selfTestLine :: [(String, Bool)] -> String
selfTestLine rs = "Self-test " ++ (if all snd rs then "OK " else "FAIL ") ++ show (length (filter snd rs)) ++ " / " ++ show (length rs)

-- 右下に小さく（p5.js 版の drawSelfTest）
drawSelfTest :: Env -> [(String, Bool)] -> Picture
drawSelfTest env rs = drawSelfTestAt (envW env - 200) (envH env - 14) rs

drawSelfTestAt :: Float -> Float -> [(String, Bool)] -> Picture
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col mint else col redc)
