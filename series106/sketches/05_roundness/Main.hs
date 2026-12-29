-- ============================================
-- 05 丸みと角 ─ 角を半径 r の円の弧に置きかえた形で、「曲がりの大きさ」を計算する。
--   曲率 κ = 向きの変わる速さ（弧の上では 1/r、まっすぐな辺では 0）。1 周の向きの変化は、丸さによらず 2π（360°）
--   曲げエネルギー ∫κ² ds：かどのある形ほど大きい。角を丸くすると小さくなる
-- 「丸いほどやわらかい」は、この教材で決めた模型。合成の評価者 30 人の点を重ねる。
-- 1〜4 形　← → 丸さ　K 曲率のとげ　A 自動　R 最初から　S 画面を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl')
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

shapeNames :: [String]
shapeNames = ["triangle", "square", "hexagon", "star"]

softK :: Double                               -- ★ 模型：丸さに対する「やわらかさ」の頭打ちの急さ
softK = 2.2

data World = World { wShape :: !Int, wRho, wClock :: !Double, wComb, wAuto :: !Bool }   -- wRho = 丸さ 0〜1

start05 :: World
start05 = World 1 0.3 0 True True

corners :: Int -> [P2]                        -- もとの多角形の頂点（反時計回り、辺の内側の半径がだいたい 1）
corners k
  | k == 3 = [ (r * cos a, r * sin a) | i <- [0 .. 9 :: Int], let { a = pi / 2 + i2d i * pi / 5; r = if odd i then 0.72 else 1.35 } ]
  | otherwise = [ (big * cos a, big * sin a) | i <- [0 .. n - 1], let a = a0 + 2 * pi * i2d i / i2d n ]
  where
    n = at' [3, 4, 6] k 4 :: Int
    big = 1 / cos (pi / i2d n) * (if n == 3 then 0.8 else 1)
    a0 = if n == 3 then pi / 2 else pi / i2d n

-- 前の点・その点・次の点の 3 つ組（輪になってつながる）
triples :: [a] -> [(a, a, a)]
triples xs = zip3 (drop (length xs - 1) xs ++ xs) xs (drop 1 xs ++ take 1 xs)

turnOf :: P2 -> P2 -> Double                  -- 向き a から向き b へ曲がる角度（左へ曲がると ＋）
turnOf (ax, ay) (bx, by) = atan2 (ax * by - ay * bx) (ax * bx + ay * by)

minusP :: P2 -> P2 -> P2
minusP (a, b) (c, d) = (a - c, b - d)

turns :: [P2] -> [Double]                     -- 頂点ごとに、向きが変わる角度
turns v = [ turnOf (minusP q p) (minusP s q) | (p, q, s) <- triples v ]

rMax :: [P2] -> Double                        -- 弧が辺からはみ出さない、いちばん大きい半径
rMax v = foldl' min 1e9 [ dist p q / (tan (abs a / 2) + tan (abs b / 2)) | ((p, a), (q, b)) <- zip vs (drop 1 vs ++ take 1 vs) ]
  where vs = zip v (turns v)

dist :: P2 -> P2 -> Double
dist (a, b) (c, d) = hypot (a - c) (b - d)

data C = C { cP :: !P2, cK :: !Double }       -- 輪郭の点と、そこでの曲率

rounded :: [P2] -> Double -> Int -> [C]       -- 角を半径 r の弧にした輪郭の点の列（1 つの弧を m 等分）
rounded v r m = concat (zipWith one (triples v) (turns v))
  where
    one (p, q, _) th = [ C (cx + r * cos a, cy + r * sin a) (sg / r) | k <- [0 .. m], let a = a0 + th * i2d k / i2d m ]
      where
        t = r * tan (abs th / 2)
        l = dist p q
        (ux, uy) = let (dx, dy) = minusP q p in (dx / l, dy / l)
        sg = if th >= 0 then 1 else -1
        (sx, sy) = (fst q - ux * t, snd q - uy * t)
        (cx, cy) = (sx - uy * r * sg, sy + ux * r * sg)
        a0 = atan2 (sy - cy) (sx - cx)

data Meas = Meas { mTurn, mEn, mLen :: !Double }

measure :: [P2] -> Meas                       -- 点の列だけから数える：向きの変化の合計、曲げエネルギー、長さ
measure pts = foldl' add (Meas 0 0 0) (triples segs)
  where
    q = [ p | (p, s) <- zip pts (drop 1 pts ++ take 1 pts), dist p s > 1e-9 ]
    segs = [ minusP s p | (p, s) <- zip q (drop 1 q ++ take 1 q) ]
    len (a, b) = hypot a b
    add (Meas t e l) (a, b, _) = let d = turnOf a b in Meas (t + d) (e + d * d / min (len a) (len b)) (l + len b)

exactE :: [P2] -> Double -> Double            -- ∫κ² ds = Σ|曲がる角度| / r
exactE v r = sum' (map abs (turns v)) / r

bendK :: Double -> Double                     -- 丸さ 0〜1 → 0〜1（だんだん頭打ち）
bendK rho = (1 - exp (negate softK * rho)) / (1 - exp (negate softK))

soft :: Double -> Double                      -- 模型：丸さ 0〜1 → やわらかさ 1.5〜6.1
soft rho = 1.5 + 4.6 * bendK rho

panel05 :: [(Double, [Double])]               -- 合成の評価者 30 人 × 丸さ 11 通り
panel05 = withSeed 500 (mapR one [0 .. 10 :: Int])
  where one i = (\e -> (i2d i / 10, [ clampv (soft (i2d i / 10) + 0.9 * z) 1 7 | z <- U.toList e ])) <$> randnV 30

main :: IO ()
main = runSketch (sketch "106-05 Round and angular" start05)
  { skBack  = col paperC
  , skStart = \_ -> printSelfTest selfTest >> pure start05
  , skStep  = \_ dt w -> pure (step dt w)
  , skDraw  = draw
  , skEvent = event }

step :: Float -> World -> World
step dt w
  | not (wAuto w) = w
  | t > 2 * pi / 0.7 = w' { wClock = 0, wShape = (wShape w + 1) `mod` 4 }
  | otherwise = w'
  where t = wClock w + secs dt
        w' = w { wClock = t, wRho = 0.5 - 0.46 * cos (t * 0.7) }

shapePic :: Int -> Float -> Float -> Float -> [C] -> Picture   -- 中心 (cx, cy)、倍率 s。星はへこみがあるので中心からの三角形で塗る
shapePic k cx cy s pts = if k == 3 then fanPoly (cx, cy) ps else Polygon ps
  where ps = map (toScreen cx cy s . cP) pts

toScreen :: Float -> Float -> Float -> P2 -> Point
toScreen cx cy s (x, y) = (cx + d2f x * s, cy - d2f y * s)

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Round and angular: how much does the outline bend?"
      ("1-4: shape (" ++ at' shapeNames k "" ++ ")   LEFT/RIGHT: roundness " ++ fmtN rho 2 ++ "   K: curvature comb   A: auto " ++ onOff (wAuto w) ++ "   R: restart   S: save")
  , Color (col ruleC) (shapePic k (cx + 5) (cy + 9) s pts), Color (col celadonC) (shapePic k cx cy s pts)
  , Color (col (190, 216, 200)) (let ps = map (toScreen cx cy (s * 0.86) . cP) (rounded v r 8) in polyline 2 (ps ++ take 1 ps))
  , if wComb w then comb else Blank
  -- 下：丸さの家族
  , Pictures [ Pictures [ Color (col (if on then ironC else (178, 196, 184))) (shapePic k px fy (fw * 0.31) (rounded v (q * rm) 10)), txtC 14 (if on then inkC else dimC) px (fy + fw * 0.62 + 8) (fmtN (i2d i / 5) 1) ]
             | i <- [0 .. 5 :: Int], let { q = max 0.03 (i2d i / 5); on = abs (q - rho) < 0.1; px = 50 + fw * (i2f i + 0.5) } ]
  , txt 14 dimC 50 (fy + fw * 0.62 + 36) ("roundness 0 (sharp) to 1 (arcs only" ++ (if k == 3 then ")" else " = circle)"))
  -- 右上：数
  , txt 16 inkC x0 118 ("turning in one loop: " ++ fmtN (mTurn m * 180 / pi) 1 ++ " deg (always 360)")
  , txt 16 ironC x0 146 ("bending energy (integral of k^2): " ++ fmtN e 1)
  , txt 14 inkC x0 172 ("energy x length / (4 pi^2) = " ++ fmtN (e * mLen m / (4 * pi * pi)) 2 ++ "  (a circle has 1)")
  -- 右中：輪郭にそった曲率
  , plotAxes g "curvature k (- = inward; cut above 10)" "one loop along the outline" [] [-5, 0, 5, 10]
  , Color (col ironC) (polyline 2 (kCurve 0 (zip [0 ..] (zip pts (drop 1 pts ++ take 1 pts)))))
  -- 右下：エネルギーと評価
  , plotAxes e1 "bending energy (log10)" "roundness" [0, 0.5, 1] [0, 1, 2, 3]
  , curveXY e1 cobaltC 2.5 [ (i2d i / 100, logBase 10 (exactE v (rm * i2d i / 100))) | i <- [2 .. 100 :: Int] ]
  , dotAt e1 (col ironC) 13 rho (logBase 10 e)
  , plotAxes e2 "softness rating (1-7)" "roundness" [0, 0.5, 1] [1, 3, 5, 7]
  , Color (colA 70 celadonC) (Pictures [ circleAt (gX e2 q + (i2f (j `mod` 7) - 3) * 1.6) (gY e2 t) 5 | (q, ts) <- panel05, (j, t) <- zip [0 :: Int ..] ts ])
  , curveXY e2 inkC 2 [ (q, meanOf ts) | (q, ts) <- panel05 ]
  , dotAt e2 (col ironC) 13 rho (soft rho)
  , txt 14 dimC x0 (envH env - 36) "dots: 30 synthetic raters. 'Rounder = softer' is our own model"
  , drawSelfTest env selfTest ]
  where
    k = wShape w
    rho = wRho w
    v = corners k
    rm = rMax v
    r = rho * rm
    pts = rounded v r 24
    m = measure (map cP pts)
    e = exactE v r
    big = min (envH env - 330) (envW env * 0.42)
    (cx, cy, s) = (50 + big / 2, 104 + big / 2, big * 0.31)
    fw = big / 6
    fy = 104 + big + 62
    x0 = 50 + big + 80
    wd = envW env - x0 - 40
    g = G (x0 + 34) 218 (wd - 44) (envH env * 0.2) 0 1 (-5) 10
    y2 = gy g + gh g + 78
    w2 = (wd - 70) / 2
    e1 = G (x0 + 34) y2 (w2 - 20) (envH env - y2 - 98) 0 1 0 3
    e2 = G (x0 + 70 + w2) y2 (w2 - 20) (envH env - y2 - 98) 0 1 1 7
    -- 曲率のとげ：曲がっている所から、曲率に比例した長さ（長すぎるときは切る）
    pv = V.fromList pts
    comb = Pictures
      [ Color (col (if cK a > 0 then ironC else cobaltC)) (polyline 1.4 [toScreen cx cy s (cP a), toScreen cx cy s (ax + dy / l * h, ay - dx / l * h)])
      | i <- [0, 2 .. V.length pv - 1], let c = (i `div` 25) * 25, Just a <- [pv V.!? i], Just q <- [pv V.!? min (c + 24) (i + 1)], Just p <- [pv V.!? max c (i - 1)]
      , let { (ax, ay) = cP a; (dx, dy) = minusP (cP q) (cP p); l = let u = hypot dx dy in if u == 0 then 1 else u; h = signum (cK a) * min 0.62 (abs (cK a) * 0.16) } ]
    kCurve _ [] = []
    kCurve acc ((i, (p, q)) : rest)
      | (i :: Int) `mod` 25 < 24 = here : kCurve next rest
      | otherwise = [here, (gX g (acc / mLen m), gY g 0), (gX g (next / mLen m), gY g 0)] ++ kCurve next rest
      where here = (gX g (acc / mLen m), gY g (cK p))
            next = acc + dist (cP p) (cP q)

event :: Env -> Event -> World -> IO World
event env ev w
  | Just _ <- clickOf env ev = pure man { wShape = (wShape w + 1) `mod` 4 }
  | otherwise = case keyOf ev of
      Just (KC c) | c `elem` "1234" -> pure man { wShape = fromEnum c - fromEnum '1' }
      Just KL -> pure man { wRho = max 0.04 (wRho w - 0.04) }
      Just KR -> pure man { wRho = min 1 (wRho w + 0.04) }
      Just (KC 'k') -> pure w { wComb = not (wComb w) }
      Just (KC 'a') -> pure w { wAuto = not (wAuto w), wClock = 0 }
      Just (KC 'r') -> pure start05
      Just (KC 's') -> saveSvg "roundness" env (draw env w) >> pure w
      _ -> pure w
  where man = w { wAuto = False }

-- ---------- やってみよう ----------
-- 1. 丸さを変えても、1 周の向きの変化が 360° のままなのはなぜ？　星（へこむ角がある）でも？
-- 2. 四角と三角、同じ丸さ 0.3 では、どちらがやわらかく見える？　模型は同じ点をつけている
-- 3. 身のまわりの「角の丸いもの」をさがそう。やわらかく見せたいから？　安全のため？　作りやすいから？
-- 4. ★ softK を −2.2 にすると、評価のグラフはどう曲がる？　合成の評価は、植えた模型のとおりになる

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("4 つの形 × 20 通りの丸さで、1 周の向きの変化は 2π", length cases == 80 && all (\(_, m) -> near (mTurn m) (2 * pi) 1e-6) cases)
  , ("点の列から数えた曲げエネルギーが、式 Σ|角度| / r と 3 % 以内で合う", all (\(e, m) -> abs (mEn m / e - 1) <= 0.03) cases)
  , ("丸さを増やすと、曲げエネルギーは必ず減る", and [ b < a | k <- [0 .. 3], let es = [ exactE (corners k) (r k i) | i <- [1 .. 20] ], (a, b) <- zip es (drop 1 es) ])
  , ("四角の丸さ 1 は半径 1 の円：長さ 2π、エネルギー × 長さ = 4π²", all (\p -> near (dist p (0, 0)) 1 1e-9) c && abs (mLen mc / (2 * pi) - 1) < 1e-3 && abs (norm mc - 1) < 0.02)
  , ("大きさをそろえた値は、どの形でも円より小さくならない", all (\(_, m) -> norm m >= 0.97) cases)
  , ("合成の評価から、植えた係数 4.6 を取りもどす", length ys == 330 && abs (at' (lsq xs ys) 1 0 - 4.6) < 0.5) ]
  where
    r k i = rMax (corners k) * i / 20
    cases = [ (exactE v (r k i), measure (map cP (rounded v (r k i) 80))) | k <- [0 .. 3], let v = corners k, i <- [1 .. 20] ]
    norm m = mEn m * mLen m / (4 * pi * pi)
    c = map cP (rounded (corners 1) (rMax (corners 1)) 80)
    mc = measure c
    (xs, ys) = unzip [ ([1, bendK q], t) | (q, ts) <- panel05, t <- ts ]

-- ==================================================
-- ここから下は「印象の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（釉薬：灰白の地、鉄の茶色の文字、青磁とコバルト）
type Vec = U.Vector Double                    -- 数の列

type Mat = V.Vector Vec                       -- 数の表（行のならび）

type P2 = (Double, Double)                    -- 平面の点（負荷量なら、軸 1 と軸 2 の目もり）

type RGB = (Float, Float, Float)

paperC :: RGB
paperC = (238, 234, 224)                      -- 背景（灰白の釉薬）

sheetC :: RGB
sheetC = (249, 246, 239)                      -- うすい板

ruleC :: RGB
ruleC = (208, 200, 185)                       -- けい線

inkC :: RGB
inkC = (58, 42, 34)                           -- 文字（濃い鉄の茶色）

dimC :: RGB
dimC = (112, 97, 85)                          -- うすい文字

celadonC :: RGB
celadonC = (92, 142, 124)                     -- 青磁

cobaltC :: RGB
cobaltC = (40, 82, 150)                       -- コバルト

ironC :: RGB
ironC = (166, 88, 48)                         -- 鉄の茶色

okC :: RGB
okC = (46, 118, 86)

badC :: RGB
badC = (190, 40, 40)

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

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

sum' :: [Double] -> Double                    -- 前から順に足す
sum' = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sum' xs / i2d (length xs)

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

mat :: Int -> Int -> (Int -> Int -> Double) -> Mat   -- nr 行 nc 列の表をつくる
mat nr nc f = V.generate nr (\i -> U.generate nc (f i))

colM :: Mat -> Int -> Vec                     -- 表の j 列目
colM m j = U.convert (V.map (`ix` j) m)

near :: Double -> Double -> Double -> Bool    -- a と b の差が tol 以内
near a b tol = isFin a && abs (a - b) <= tol

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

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

data Fit = Fit { fB, fPred, fRes :: !Vec, fSse :: !Double }   -- 係数、予測、残差、残差の 2 乗和

-- 最小二乗法：正規方程式 XᵀX b = Xᵀy
lsFit :: Mat -> Vec -> Maybe Fit
lsFit x y = fmap make (solveLin a c)
  where
    p = maybe 0 U.length (x V.!? 0)
    cs = V.generate p (colM x)
    a = mat p p (\i j -> dotV (cs V.! i) (cs V.! j))
    c = U.generate p (\i -> dotV (cs V.! i) y)
    make b = let pr = U.convert (V.map (\r -> dotV r b) x)
                 rs = U.zipWith (-) y pr
             in Fit b pr rs (dotV rs rs)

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

-- 左クリックの位置（p5.js の mouseX, mouseY）
clickOf :: Env -> Event -> Maybe (Float, Float)
clickOf env ev = case ev of
  EventKey (MouseButton LeftButton) Down _ (mx, my) -> Just (mx + envW env / 2, envH env / 2 - my)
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

circleAt :: Float -> Float -> Float -> Picture -- 中心 (x, y)、直径 d の円
circleAt x y d = Translate x y (disc (max 0 d / 2))

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

sheetBox :: Float -> Float -> Float -> Float -> Picture -- うすい板（四角）
sheetBox x y w h = Pictures [Color (colA 26 (120, 104, 70)) (rectTL (x + 3) (y + 4) w h), Color (col sheetC) (rectTL x y w h), Color (col ruleC) (frameTL 1 x y w h)]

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

-- ---- 図形の道具
-- 中心 c から全部の辺が見える形（星・十字など）を、中心からの三角形で塗る
fanPoly :: Point -> [Point] -> Picture
fanPoly c ps = Pictures [ Polygon [c, p, q] | (p, q) <- zip ps (drop 1 ps ++ take 1 ps) ]

-- ---- いちばん大きいものの番号（同点なら小さい番号）
lsq :: [[Double]] -> [Double] -> [Double]     -- 最小二乗法：X·w ≒ y の w（解けなければ全部 0）
lsq x y = maybe (map (const 0) (headOr [] x)) (U.toList . fB) (lsFit (V.fromList (map U.fromList x)) (U.fromList y))
