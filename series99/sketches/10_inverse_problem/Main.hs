-- ============================================
-- 10 逆問題はむずかしい ─ 源（双極子）から頭皮の電位を計算するのは簡単（順問題、スケッチ 01）。
-- 逆に、頭皮の 16 個の電位から、頭の中の 81 か所 × 2 方向 = 162 個の源の強さをさがす（逆問題）と、答えは 1 つに決まらない：
-- 式は 16 本、わからない数は 162 個。頭皮の電位をまったく変えない源の組み合わせ（ゼロ空間）が 146 次元ぶんもある。
-- 左：本当の源（深い双極子 1 つ）。中：「強さの 2 乗の合計がいちばん小さい」解（最小ノルム解 x = Lᵀ(L·Lᵀ)⁻¹v）。
-- 右：最小ノルム解に、ゼロ空間のベクトルを足した別の解。3 つとも頭皮の電位は同じ。最小ノルム解は 1 つの選び方にすぎない
-- 頭は「均一な導体」とみなした簡単なモデル（01 と同じ）
-- クリック 本当の源を動かす（左の頭）　← → 向きを回す　N 別の解を変える　↑↓ 足すゼロ空間の量　R 最初から　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortBy)
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

nElec :: Int                                  -- ★ 電極の数（頭のまわりに等間隔）
nElec = 16

gridStep, gridRmax, pTrue :: Double
gridStep = 0.015                              -- ★ 源の候補の間隔 [m]（1.5 cm の格子）
gridRmax = 0.075                              -- 源の候補を置く範囲（中心から 7.5 cm まで）
pTrue = 20                                    -- ★ 本当の源の強さ [nA·m]

-- ---- モデル：源の候補（格子）と、リードフィールド行列 L（i 行 j 列 = 源 j が 1 nA·m のとき、電極 i の電位 [µV]）
pts :: [(Double, Double)]
pts = [ (x, y) | iy <- [-6 .. 6 :: Int], ix' <- [-6 .. 6 :: Int], let x = i2d ix' * gridStep, let y = i2d iy * gridStep, hypot x y <= gridRmax + 1e-9 ]

nPts :: Int
nPts = length pts

leadF, leadT, gram :: Mat                     -- L、Lᵀ、L·Lᵀ（16 × 16）
leadF = [ U.fromList (concat [ [dipoleUv (1, 0, 0) (x, y, 0) e, dipoleUv (0, 1, 0) (x, y, 0) e] | (x, y) <- pts ])   -- x 向き、y 向き
        | i <- [0 .. nElec - 1], let a = (2 * pi * i2d i) / i2d nElec, let e = (headR * sin a, headR * cos a, 0) ]
leadT = matT leadF
gram = matMul leadF leadT

nearestPt :: Double -> Double -> Int
nearestPt x y = argMaxV (U.fromList [ negate (hypot (px - x) (py - y)) | (px, py) <- pts ])

trueSource :: Int -> Double -> Double -> Vec  -- k 番目の場所に、向き ang・強さ p の双極子 1 つ
trueSource k ang p = U.generate (2 * nPts) (\i -> if i == 2 * k then p * cos ang else if i == 2 * k + 1 then p * sin ang else 0)

minNorm :: Vec -> Vec                         -- 最小ノルム解 x = Lᵀ·(L·Lᵀ)⁻¹·v（正則化なし）
minNorm v = case solveLin gram v of
  Just y -> matVec leadT y
  Nothing -> U.replicate (2 * nPts) 0

nullPart :: Vec -> Vec                        -- c のうち、頭皮に何も出さない部分：c − L⁺·L·c
nullPart c = U.zipWith (-) c (minNorm (matVec leadF c))

otherConfig :: Int -> Vec                     -- 種から「別の源の組み合わせ」：2 つの双極子
otherConfig seed = withSeed (500 + seed) (fmap (foldl' (U.zipWith (+)) (U.replicate (2 * nPts) 0)) (timesR 2 one))
  where one = do
          k <- rndInt nPts
          a <- rndRange 0 (2 * pi)
          pure (trueSource k a 30)

strengths :: Vec -> [Double]                  -- 場所ごとの矢印の長さ [nA·m]
strengths x = [ hypot (ix x (2 * k)) (ix x (2 * k + 1)) | k <- [0 .. nPts - 1] ]

meanDepth :: Vec -> Double                    -- 強さの 2 乗で重みをつけた、頭皮からの深さの平均 [m]
meanDepth x = if w > 0 then sum' (zipWith (\q (px, py) -> q * (headR - hypot px py)) qs pts) / w else 0
  where qs = map sq (strengths x)
        w = sum' qs

relDiff :: Vec -> Vec -> Double               -- 差の大きさ ÷ a の大きさ
relDiff a b = sqrt (U.sum (U.map sq (U.zipWith (-) a b)) / max 1e-300 (vecDot a a))

-- 本当の源の場所と向き、別の解の種、足すゼロ空間の量、3 つの解（本当・最小ノルム・別の解）と電位
data World = World { wK :: !Int, wAng :: !Double, wOther :: !Int, wNull :: !Double, wSols :: ![(Vec, Vec)] }

solveAll :: World -> World
solveAll w = w { wSols = [ x `seq` v `seq` (x, v) | x <- [xa, xm, xb], let v = matVec leadF x ] }
  where
    xa = trueSource (wK w) (wAng w) pTrue
    xm = minNorm (matVec leadF xa)
    xb = U.zipWith (\v n -> v + wNull w * n) xm (nullPart (otherConfig (wOther w)))

world0 :: World
world0 = solveAll (World (nearestPt 0 0.015) (pi / 2) 1 1 [])

main :: IO ()
main = runSketch (sketch "99-10 Inverse problem" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure world0
  , skDraw  = draw
  , skEvent = event }

headPx, headCy :: Float                       -- 図の頭の半径と、中心の高さ
headPx = 132
headCy = 262

headCx :: Env -> Int -> Float
headCx env c = at' [190, 600, 1010] c 600 * min (envW env) 1280 / 1280

drawHead :: Float -> Vec -> Vec -> RGB -> Double -> Picture
drawHead cx x pot c top = Pictures
  [ Color (col dimC) (ringAt cx headCy (2 * headPx) 2)
  , Pictures (zipWith3 one pts ms [0 ..])
  , Pictures [ dotRing 1 inkC (divColor (ix pot i / top)) (cx + (headPx + 11) * sin a) (headCy - (headPx + 11) * cos a) 14 | i <- [0 .. nElec - 1], let a = 2 * pi * i2f i / i2f nElec ] ]
  where
    ms = strengths x
    mx = maximum (1e-9 : ms)
    sc = headPx / d2f headR
    one (sx, sy) m k
      | m < 0.03 * mx = Color (col lineC) (rectTL (px - 1.5) (py - 1.5) 3 3)
      | otherwise = Color (col c) (arrowLine (1 + 2.5 * d2f (m / mx)) (4 + 6 * r) (px - ux * len / 2, py - uy * len / 2) (px + ux * len / 2, py + uy * len / 2))
      where px = cx + d2f sx * sc
            py = headCy - d2f sy * sc
            r = d2f (sqrt (m / mx))
            len = 9 + 15 * r
            ux = d2f (ix x (2 * k) / m)
            uy = negate (d2f (ix x (2 * k + 1) / m))

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "The inverse problem is hard: different sources, the same scalp potential"
      ("click: move the true source (left head)   left/right: turn it   N: another solution   up/down: null-space part (" ++ fmtN (wNull w) 1 ++ ")   R: restart   S: save")
  , Pictures (zipWith3 column [0 ..] (wSols w) [("true source (one deep dipole)", inkC), ("minimum-norm solution", orangeC), ("minimum norm + null space", tealC)])
  -- 下：3 つの解がつくる頭皮の電位（重なって 1 本に見える）
  , plotAxes g "electrode (0 = top, clockwise)" "scalp potential [uV] (3 solutions overlaid)" [0, 4, 8, 12, 15] (map (roundPrec 2) [-ym, 0, ym])
  , hLine g (col lineC) 1 0
  , Pictures [ Color (col c) (thickPath sw [ (gX g (i2d i), gY g v) | (i, v) <- zip [0 :: Int ..] (U.toList pot) ]) | ((_, pot), c, sw) <- zip3 (wSols w) [inkC, orangeC, tealC] [6, 3.5, 1.4] ]
  , notes tx 512 24 inkC
      [ show nElec ++ " equations, " ++ show (2 * nPts) ++ " unknowns (" ++ show nPts ++ " places x 2 directions)", "null space (no scalp potential at all): " ++ show (2 * nPts - nElec) ++ " dims" ]
  , notes tx 568 20 orangeC ["minimum norm: explains one deep source by a spread", "of weak ones near the scalp"]
  , note "(a deep source needs strength, so it is not chosen)" tx 608 dimC
  , notes tx 638 20 tealC ["other solution: looks quite different, yet gives the", "same potentials (only rounding errors differ)"]
  , notes tx 688 20 inkC ["The scalp alone cannot tell which one is true:", "extra assumptions are needed (few sources, on the cortex)"]
  , note "arrows are scaled to the strongest in each head" tx 734 dimC
  , drawSelfTest env selfTest ]
  where
    potA = headOr U.empty (map snd (wSols w))
    top = max 1e-6 (U.foldl' (\m v -> max m (abs v)) 0 potA)
    ym = max 0.2 (top * 1.2)
    g = graph 80 510 (min 560 (envW env * 0.44)) 200 0 (i2d (nElec - 1)) (-ym) ym
    tx = gx g + gw g + 45
    column c (x, pot) (title, cl) =
      let cx = headCx env c
      in Pictures [ sayC title cx 108 14 (col cl), drawHead cx x pot cl top
                  , sayC ("|x| = " ++ fmtN (vecNorm x) 1 ++ ", strongest " ++ fmtN (maximum (0 : strengths x)) 1 ++ " nA m") cx (headCy + headPx + 44) 14 (col inkC)
                  , sayC ("depth " ++ fmtN (meanDepth x * 100) 1 ++ " cm" ++ (if c == 0 then "" else ", potential diff " ++ toExpN 0 (100 * relDiff potA pot) ++ " %")) cx (headCy + headPx + 64) 14 (col dimC) ]

event :: Env -> Event -> World -> IO World
event env ev w
  | Just (mx, my) <- clickOf env ev, dist2 (mx, my) (headCx env 0, headCy) < headPx =
      let toM v = realToFrac (v / headPx) * headR in pure (solveAll w { wK = nearestPt (toM (mx - headCx env 0)) (toM (headCy - my)) })
  | otherwise = case keyOf ev of
      Just KL -> pure (solveAll w { wAng = wAng w + pi / 12 })
      Just KR -> pure (solveAll w { wAng = wAng w - pi / 12 })
      Just (KC 'n') -> pure (solveAll w { wOther = wOther w + 1 })
      Just KU -> pure (solveAll w { wNull = min 3 (roundTo 1 (wNull w + 0.5)) })
      Just KD -> pure (solveAll w { wNull = max 0 (roundTo 1 (wNull w - 0.5)) })
      Just (KC 'r') -> pure world0
      Just (KC 's') -> saveSvg "inverse_problem" env (draw env w) >> pure w
      _ -> pure w

-- ---------- やってみよう ----------
-- 1. 左の頭で、本当の源を頭皮の近くへ動かそう。最小ノルム解は本当の源に近づく？ 深くすると？
-- 2. ↓ で「足すゼロ空間の量」を 0 にすると、右の解は何と同じになる？ 3 にすると？ 電位の差は変わる？
-- 3. N で別の解をいくつか見よう。「長さ |x|」がいちばん小さいのは、いつもどの解？
-- 4. ★ nElec を 8 や 32 にすると、最小ノルム解のぼやけ方はどう変わる？（32 では計算の誤差も見てみよう）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("最小ノルム解は電極の電位を再現する：|L·x − v| / |v| = " ++ toExpN 1 e1 ++ " < 1e-9（L·Lᵀ の条件数 " ++ fmtN cond 1 ++ "）", e1 < 1e-9 && vecNorm v > 0.1 && cond < 1e4)
  , ("ゼロ空間のベクトル n は 0 でなく（|n| = " ++ fmtN (vecNorm nv) 1 ++ " nA·m）、頭皮には何も出さない（|L·n| / (|L|·|n|) = " ++ toExpN 1 e2 ++ " < 1e-9）", vecNorm nv > 1 && e2 < 1e-9)
  , ("本当の源と別の解は大きくちがう（差 / 大きさ = " ++ fmtN dx 2 ++ " > 0.5）のに、頭皮の電位の差は 1 % 未満（" ++ toExpN 1 dv ++ "）", dx > 0.5 && dv < 0.01)
  , ("3 つの解の中で、最小ノルム解の長さがいちばん小さい（" ++ fmtN (vecNorm xm) 2 ++ " < 本当 " ++ fmtN (vecNorm xa) 1 ++ "、別の解 " ++ fmtN (vecNorm xb) 1 ++ " nA·m）", vecNorm xm < vecNorm xa && vecNorm xm < vecNorm xb)
  , ("最小ノルム解はゼロ空間と直交する（cos = " ++ toExpN 1 cs ++ " < 1e-9）→ 何を足しても長くなるだけ", cs < 1e-9)
  , ("深い源（深さ " ++ fmtN (d0 * 100) 1 ++ " cm）の最小ノルム解は、頭皮に近いほうへ寄る（深さの平均 " ++ fmtN (d1 * 100) 1 ++ " cm）", d1 < 0.7 * d0 && d1 > 0)
  , ("逆問題の解き方は線形：電位を −2 倍にすると解も −2 倍。源の候補は " ++ show nPts ++ " か所で、未知数 " ++ show (2 * nPts) ++ " > 式 " ++ show nElec
    , U.and (U.zipWith (\a b -> near a (-2 * b) (1e-9 * (1 + abs b))) (minNorm (U.map (* (-2)) v)) xm) && 2 * nPts > nElec && length leadF == nElec) ]
  where
    xa = trueSource (nearestPt 0 0.015) (pi / 2) pTrue
    v = matVec leadF xa
    xm = minNorm v
    e1 = relDiff v (matVec leadF xm)
    eg = map fst (symEig gram)
    cond = headOr 1 eg / lastOr 0 eg
    nv = nullPart (otherConfig 1)
    xb = U.zipWith (+) xm nv
    e2 = vecNorm (matVec leadF nv) / (sqrt (sum' [ vecDot r r | r <- leadF ]) * vecNorm nv)
    dx = relDiff xa xb
    dv = relDiff v (matVec leadF xb)
    cs = abs (vecDot xm nv) / (vecNorm xm * vecNorm nv)
    d0 = meanDepth xa
    d1 = meanDepth xm

-- ==================================================
-- ここから下は「脳をはかる道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（夜の記録室：藍色の部屋、ラベンダーの波形、オレンジの合図）
type Vec = U.Vector Double                    -- 信号や数の列

type RGB = (Float, Float, Float)

bgC :: RGB
bgC = (20, 22, 43)                            -- 背景（夜の藍色）

inkC :: RGB
inkC = (236, 232, 224)                        -- 文字（オフホワイト）

orangeC :: RGB
orangeC = (255, 160, 88)

tealC :: RGB
tealC = (104, 204, 222)

okC :: RGB
okC = (112, 214, 152)

badC :: RGB
badC = (255, 112, 112)

dimC :: RGB
dimC = (156, 159, 194)

panelC :: RGB
panelC = (30, 33, 62)

lineC :: RGB
lineC = (70, 74, 116)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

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

-- いちばん大きい値の番号（同点なら小さい番号）
argMaxV :: U.Vector Double -> Int
argMaxV v = if U.null v then 0 else U.maxIndexBy (\a b -> if a < b then LT else GT) v

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

-- 配列の i 番目（なければ 0）
ix :: U.Vector Double -> Int -> Double
ix v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

lastOr :: a -> [a] -> a
lastOr d xs = if null xs then d else last xs

-- 数を書く（小数 d 桁。"-0.00" は "0.00" に）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "-" else "") ++ (if d > 0 then ip ++ "." ++ fp else ip)
  where
    n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer
    ds = show n
    padded = replicate (d + 1 - length ds) '0' ++ ds
    (ip, fp) = splitAt (length padded - d) padded

-- 小数 d 桁に丸めた数（JavaScript の +v.toFixed(d)）
roundTo :: Int -> Double -> Double
roundTo d v = if isFin v then signum v * fromRational (fromIntegral (floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer) / 10 ^ d) else 0

-- 仮数と指数で書く（例 6.7e-9。JavaScript の v.toExponential(d)）
toExpN :: Int -> Double -> String
toExpN d v
  | not (isFin v) || v == 0 = fmtN v d
  | otherwise = (if v < 0 then "-" else "") ++ take 1 ds ++ (if d > 0 then "." ++ drop 1 ds else "") ++ "e" ++ (if e >= 0 then "+" else "-") ++ show (abs e)
  where
    (n, e) = digitsOf (d + 1) v
    ds = show n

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

-- いちばん短い 10 進数で書く（JavaScript の String(v)）
showNum :: Double -> String
showNum v
  | not (isFin v) = fmtN v 0
  | v == 0 = "0"
  | v < 0 = '-' : showNum (negate v)
  | e >= k && e <= 21 = ds ++ replicate (e - k) '0'
  | e > 0 && e <= 21 = take e ds ++ "." ++ drop e ds
  | e > -6 && e <= 0 = "0." ++ replicate (negate e) '0' ++ ds
  | otherwise = take 1 ds ++ (if k > 1 then "." ++ drop 1 ds else "") ++ "e" ++ (if e > 0 then "+" else "-") ++ show (abs (e - 1))
  where
    (ds0, e) = floatToDigits 10 v
    ds = concatMap show ds0
    k = length ds

sq :: Double -> Double
sq v = v * v

sum' :: [Double] -> Double                    -- 前から順に足す
sum' = foldl' (+) 0

-- ---- 種つきの乱数（mulberry32。同じ種なら毎回同じ列 → 同じ信号・同じ雑音をくり返せる。p5.js 版と同じ列）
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

rndRange :: Double -> Double -> R Double      -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd

rndInt :: Int -> R Int                        -- 0〜n−1 の整数
rndInt n = fmap (\u -> min (n - 1) (floorI (u * i2d n))) rnd

timesR :: Int -> R a -> R [a]                 -- n 回くり返して結果を順に集める
timesR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else m >>= \x -> x `seq` go (k - 1) (x : acc)

-- ---- 統計の小さな道具
vecDot :: Vec -> Vec -> Double
vecDot a b = U.foldl' (+) 0 (U.zipWith (*) a b)

vecNorm :: Vec -> Double
vecNorm a = sqrt (vecDot a a)

-- ---- 小さな線形代数（行列は「行の列」のリスト）
type Mat = [Vec]

matT :: Mat -> Mat
matT a = [ U.fromList [ ix r j | r <- a ] | j <- [0 .. maximum (0 : map U.length a) - 1] ]

matMul :: Mat -> Mat -> Mat
matMul a b = [ U.fromList [ vecDot r c | c <- cs ] | r <- a ]
  where cs = matT b

matVec :: Mat -> Vec -> Vec
matVec a x = U.fromList [ vecDot r x | r <- a ]

-- a·x = b を解く（ガウスの消去法、部分ピボット選択）。解けないときは Nothing
solveLin :: Mat -> Vec -> Maybe Vec
solveLin a0 v0 = down 0 (zipWith U.snoc a0 (U.toList v0)) []
  where
    n = length a0
    down c rows done
      | c >= n = Just (up (n - 1) done U.empty)
      | otherwise = case pick c rows of
          Just (p, rest) | abs (ix p c) > 1e-300 -> down (c + 1) [ let f = ix r c / ix p c in if f == 0 then r else U.imap (\k v -> if k >= c then v - f * ix p k else v) r | r <- rest ] (p : done)
          _ -> Nothing
    -- c 列目がいちばん大きい行をえらび、のこりの行と分ける（いちばん上の行と入れかえる）
    pick _ [] = Nothing
    pick c rows@(r0 : rs) =
      let k = argMaxV (U.fromList [ abs (ix r c) | r <- rows ])
          p = at' rows k r0
      in Just (p, if k == 0 then rs else [ if i == k then r0 else r | (i, r) <- zip [1 ..] rs ])
    -- 下の行から順に代入（xs は r+1 番目から後ろの答え）
    up _ [] xs = xs
    up r (p : ps) xs = up (r - 1) ps (U.cons ((ix p n - U.sum (U.imap (\k x -> ix p (r + 1 + k) * x) xs)) / ix p r) xs)

-- 対称行列の固有値と固有ベクトル（ヤコビ法）。固有値は大きい順
symEig :: Mat -> [(Double, Vec)]
symEig a0 = sortBy (\p q -> compare (fst q) (fst p)) [ (af U.! (i * n + i), U.generate n (\r -> vf U.! (r * n + i))) | i <- [0 .. n - 1] ]
  where
    n = length a0
    (af, vf) = runST $ do
      a <- U.thaw (U.concat a0)
      v <- U.thaw (U.generate (n * n) (\k -> if k `div` n == k `mod` n then 1 else 0))
      let sweep k = when (k > 0) $ do
            m <- U.freeze a
            let off = sum' [ sq (m U.! (i * n + j)) | i <- [0 .. n - 1], j <- [i + 1 .. n - 1] ]
            when (off >= 1e-26) $ do
              forM_ [ (p, q) | p <- [0 .. n - 1], q <- [p + 1 .. n - 1] ] (turn a v)
              sweep (k - 1 :: Int)
      sweep 60
      (,) <$> U.freeze a <*> U.freeze v
    -- p 番目と q 番目の軸の面の中で回して、a[p][q] を 0 にする
    turn :: M.STVector s Double -> M.STVector s Double -> (Int, Int) -> ST s ()
    turn a v (p, q) = do
      pq <- M.read a (p * n + q)
      when (abs pq >= 1e-300) $ do
        pp <- M.read a (p * n + p)
        qq <- M.read a (q * n + q)
        let th = (qq - pp) / (2 * pq)
            t = (if th >= 0 then 1 else -1) / (abs th + sqrt (th * th + 1))
            c = 1 / sqrt (t * t + 1)
            s = t * c
            rot m i j = do
              x <- M.read m i
              y <- M.read m j
              M.write m i (c * x - s * y)
              M.write m j (s * x + c * y)
        forM_ [0 .. n - 1] (\k -> rot a (k * n + p) (k * n + q))
        forM_ [0 .. n - 1] (\k -> rot a (p * n + k) (q * n + k))
        forM_ [0 .. n - 1] (\k -> rot v (k * n + p) (k * n + q))

-- ---- 頭のモデル：頭を「均一な導体が無限に広がったもの」とみなした簡単なモデル（頭蓋骨や空気との境目は無視）
sigmaS, headR :: Double
sigmaS = 0.33                                 -- 導電率 σ [S/m]（脳の組織のおおよその値）
headR = 0.09                                  -- 頭の半径 [m]（9 cm の球とみなす）

type P3 = (Double, Double, Double)            -- 位置や向き（x = 右、y = 前、z = 上）

-- 電流双極子 p [nA·m]（位置 s [m]）が点 e につくる電位 [µV]：V = p·(e − s) / (4πσ |e − s|³)
dipoleUv :: P3 -> P3 -> P3 -> Double
dipoleUv (px, py, pz) (sx, sy, sz) (ex, ey, ez) = ((px * dx + py * dy + pz * dz) * 1e-3) / (4 * pi * sigmaS * r * r * r)   -- 1 nA·m = 1e-9 A·m、1 V = 1e6 µV
  where
    dx = ex - sx
    dy = ey - sy
    dz = ez - sz
    r = sqrt (max (dx * dx + dy * dy + dz * dz) 1e-8)

divColor :: Double -> RGB                     -- −1〜+1 → 青（−）・暗い色（0）・オレンジ（+）
divColor t0 = (mix 34 cr, mix 37 cg, mix 68 cb)
  where
    t = clampv t0 (-1) 1
    a = realToFrac (abs t) :: Float
    (cr, cg, cb) = if t >= 0 then (255, 150, 70) else (90, 150, 255)
    mix z c = z + (c - z) * a

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

graph :: Float -> Float -> Float -> Float -> Double -> Double -> Double -> Double -> G
graph = G

unitPos :: Double -> Double -> Double -> Float
unitPos v a b = d2f (clampv ((v - a) / (b - a)) (-0.02) 1.02)

gX, gY :: G -> Double -> Float
gX g v = gx g + unitPos v (gx0 g) (gx1 g) * gw g
gY g v = gy g + gh g - unitPos v (gy0 g) (gy1 g) * gh g

-- 枠・目もりの線・数字・軸の名前（単位つき）
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures [plotPanel g xt yt, plotNames g xl yl xt yt]

plotPanel :: G -> [Double] -> [Double] -> Picture
plotPanel g xt yt = Pictures
  [ Color (col panelC) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Pictures [ vLine g (colA 130 lineC) 1 v | v <- xt ]
  , Pictures [ hLine g (colA 130 lineC) 1 v | v <- yt ]
  , Color (col lineC) (frameTL 1 (gx g) (gy g) (gw g) (gh g)) ]

plotNames :: G -> String -> String -> [Double] -> [Double] -> Picture
plotNames g xl yl xt yt = Pictures
  [ Pictures [ sayC (tick v) (gX g v) (gy g + gh g + 20) 14 (col dimC) | v <- xt ]
  , Pictures [ sayR (tick v) (gx g - 6) (gY g v + 5) 14 (col dimC) | v <- yt ]
  , sayR xl (gx g + gw g) (gy g + gh g + 37) 14 (col inkC)
  , say yl (gx g) (gy g - 8) 14 (col inkC) ]
  where tick = showNum . roundPrec 4

-- 値 v の位置に、枠いっぱいのたて線・横線
vLine, hLine :: G -> Color -> Float -> Double -> Picture
vLine g c sw v = Color c (lineW sw (gX g v, gy g) (gX g v, gy g + gh g))
hLine g c sw v = Color c (lineW sw (gx g, gY g v) (gx g + gw g, gY g v))

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env ps = Translate (negate (envW env) / 2) (envH env / 2) (Scale 1 (-1) (Pictures (Color (col bgC) (rectTL 0 0 (envW env) (envH env)) : ps)))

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

-- 画面の文字は ASCII だけ
asciiText :: String -> String
asciiText = concatMap (\c -> case c of { '∞' -> "inf"; '−' -> "-"; 'µ' -> "u"; '°' -> " deg"; _ -> [c] })

-- 左下が (x, y) の文字（y は文字の下の線）。中央揃えと右揃え
say, sayC, sayR :: String -> Float -> Float -> Float -> Color -> Picture
say s x y size c = Translate x y (Scale 1 (-1) (label 0 0 size c (asciiText s)))
sayC s x y size c = say s (x - textW s size / 2) y size c
sayR s x y size c = say s (x - textW s size) y size c

textW :: String -> Float -> Float             -- 文字の幅（だいたい）
textW s size = i2f (length (asciiText s)) * size * 0.72

note :: String -> Float -> Float -> RGB -> Picture          -- 説明の文字（大きさ 14）
note s x y c = say s x y 14 (col c)

notes :: Float -> Float -> Float -> RGB -> [String] -> Picture -- 何行かの説明（行の間隔 lead）
notes x y lead c ls = Pictures [ note s x (y + lead * i2f i) c | (i, s) <- zip [0 ..] ls ]

-- 左上の見出しと操作の説明（幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [say t 30 36 20 (col inkC), notes 30 60 18 dimC (wrapText (envW env - 60) s)]

-- 3 つの空白で区切った項目ごとに折り返す（項目の途中では切らない）
wrapText :: Float -> String -> [String]
wrapText w = go "" . items
  where
    items s = case s of
      "" -> []
      _ -> let (a, rest) = cut s in a : items rest
    cut s = case s of
      (' ' : ' ' : ' ' : rest) -> ("", dropWhile (== ' ') rest)
      (c : rest) -> let (a, r) = cut rest in (c : a, r)
      [] -> ("", "")
    go cur [] = [cur | not (null cur)]
    go cur (it : its)
      | null cur = go it its
      | textW (cur ++ "    " ++ it) 14 <= w = go (cur ++ "    " ++ it) its
      | otherwise = cur : go it its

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

-- 矢印（太さ sw、先の大きさ hs）
arrowLine :: Float -> Float -> (Float, Float) -> (Float, Float) -> Picture
arrowLine sw hs (x1, y1) (x2, y2)
  | not (l > 0.5) = Blank
  | otherwise = Pictures [ lineW sw (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
                         , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ]
  where
    l = dist2 (x1, y1) (x2, y2)
    ux = (x2 - x1) / l
    uy = (y2 - y1) / l

-- 縁どりのある円（中心 (x, y)、直径 d、縁の太さ wt）
dotRing :: Float -> RGB -> RGB -> Float -> Float -> Float -> Picture
dotRing wt edge inside x y d = Pictures [Color (col inside) (circleAt x y d), Color (col edge) (ringAt x y d wt)]

-- ---- 自己テストの道具
near :: Double -> Double -> Double -> Bool    -- a と b の差が tol 以内
near a b tol = isFin a && abs (a - b) <= tol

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
drawSelfTest env rs = say (selfTestLine rs) (envW env - 210) (envH env - 14) 14 (col (if all snd rs then okC else badC))
