-- ============================================
-- 11 細い三角形とのぞき窓 ─ 幅の計算は【古典】（コーシーの公式 1841）／構成の中心の計算として【主張】
-- 【主張】OpenAI の原稿の構成では、「余分な桁」を細長い三角形 K（頂点 O、a = L·(2, −1)、b = L·(−3, 1)）で持つ。
--   方向 P = (s, r) への「届く距離」h_K(P) = max(0, a·P, b·P) は、方向の錐 Ω（2 ≤ r/s ≤ 3、s > 0）ではちょうど 0。
--   そこへ点 vD = (v, 0) にコピーを置くと、Ω の全部の方向で v·s(P) > 0 だけはみ出す。
--   → W(K ∪ {vD}) − W(K) ≥ v·Δ、　Δ = (1/2)·∫_{arctan 2}^{arctan 3} cos θ dθ = (1/2)·(3/√10 − 2/√5) ≈ 0.0271
--   1 桁あたりの利得は v·Δ·log q。Ω が「のぞき窓」：K の側からは見えない向きに、コピーだけが顔を出す。
-- このスケッチは、幅の差とその下からの評価を自分で計算する（積分も数値で）。これが全体のテンソルでも生き残る、という部分は原稿の主張
-- 操作：← → L（三角形の長さ）　↑ ↓ v（コピーの位置）　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2, blue, orange)
import Control.Exception (evaluate)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl', sortBy)
import Data.Ord (comparing)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32, Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

llist11, vlist11 :: [Double]
llist11 = [3, 10, 30, 100, 1000]              -- ★ 三角形の長さ L
vlist11 = [0.01, 0.03, 0.1, 0.3, 1]           -- ★ コピーの位置 v

delta11 :: Double
delta11 = 0.5 * (3 / sqrt 10 - 2 / sqrt 5)

data World = World
  { wLIdx :: !Int
  , wVIdx :: !Int
  , wTest :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "92-11 Aperture gain" world0)
  { skBack  = col boardc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World 1 4 []

triK :: Double -> [V2]
triK len = [(0, 0), (2 * len, negate len), (-3 * len, len)]

hK :: Double -> Double -> Double              -- 方向 θ への K の届く距離
hK len th = max 0 (max (len * (2 * cos th - sin th)) (len * (-3 * cos th + sin th)))

gainDensity :: Double -> Double -> Double -> Double   -- コピーがはみ出すぶん (v·s − h_K)₊
gainDensity len v th = max 0 (v * cos th - hK len th)

-- W(K ∪ {vD}) − W(K)。O は新しい凸包の内側に入るので、周の変化は |a − vD| + |b − vD| − |a| − |b|
-- けた落ちしない形：|a − vD| − |a| = (|a − vD|² − |a|²)/(|a − vD| + |a|)
widthGain :: Double -> Double -> Double
widthGain len v =
  let na = len * sqrt 5
      nb = len * sqrt 10
      da = hypot (2 * len - v) len
      db = hypot (3 * len + v) len
  in 0.5 * ((v * v - 4 * len * v) / (da + na) + (v * v + 6 * len * v) / (db + nb))

simpson :: (Double -> Double) -> Double -> Double -> Int -> Double
simpson f lo hi n =
  let h = (hi - lo) / i2d n
      s = foldl' (\acc i -> acc + (if odd i then 4 else 2) * f (lo + i2d i * h)) (f lo + f hi) [1 .. n - 1]
  in (s * h) / 3

deg :: Double -> Double
deg t = (t * 180) / pi

draw :: Env -> World -> Picture
draw env w = view env
  ( [ boardBg env
    , hudTitle env "Thin triangle and aperture: vD sticks out only in the cone Omega" "<- -> L (length of the triangle)   Up/Down v (position of the copy)   S save" "[classical] width / [claimed] construction"
    , panelBox (cx - clipR * sc - 10) (cy - clipR * sc - 10) (2 * clipR * sc + 20) (2 * clipR * sc + 20)
    , Color (colA 36 pink) (Polygon (clipPoly box [(cx, cy), (cx + 4 * sc * cos t2f, cy - 4 * sc * sin t2f), (cx + 4 * sc * cos t3f, cy - 4 * sc * sin t3f)]))
    , Color (colA 70 sky) (Polygon (clipPoly box tri))
    , Color (col sky) (Pictures [ clipLine box 2 a b | (a, b) <- zip tri (drop 1 tri ++ take 1 tri) ])
    , Color (col yel) (Pictures [clipLine box 1.5 (ax, ay) (cx + vf * sc, cy), clipLine box 1.5 (bx, by) (cx + vf * sc, cy)])
    , Color (col linec) (Pictures [Line [(cx - clipR * sc, cy), (cx + clipR * sc, cy)], Line [(cx, cy - clipR * sc), (cx, cy + clipR * sc)]])
    , Color (col chalk) (circleAt cx cy 10), Color (col yel) (circleAt (cx + vf * sc) cy 12), Color (col dimc) (circleAt (cx + sc) cy 7)
    , note "O" (cx - 18) (cy + 20) chalk 14, note "vD" (cx + vf * sc - 6) (cy + 24) yel 14, note "D" (cx + sc + 6) (cy - 8) dimc 14
    , note "K (toward a)" (cx + 1.2 * sc) (cy + 0.9 * sc) sky 14, note "K (toward b)" (cx - 2.2 * sc) (cy - 0.95 * sc) sky 14, note "Omega" (cx + 0.75 * sc) (cy - 1.95 * sc) pink 14
    , note ("Position plane near O. K reaches far off screen: a = (" ++ jsNum (2 * len) ++ ", -" ++ jsNum len ++ "), b = (-" ++ jsNum (3 * len) ++ ", " ++ jsNum len ++ ")") (cx - clipR * sc - 10) (cy + clipR * sc + 30) dimc 14
    , plotAxes g "direction theta (degrees)" "sticking out (v cos theta - h_K(theta))+ / v" [45, 60, 75, 90] [0, 0.25, 0.5]
    , Color (colA 46 pink) (rectTL (gX g (deg t2)) (gy g) (gX g (deg t3) - gX g (deg t2)) (gh g))
    , drawCurve g ds yc dimc 1, drawCurve g ds ys yel 2.5
    , note ("Omega: " ++ fmtN (deg t2) 2 ++ " to " ++ fmtN (deg t3) 2 ++ " deg") (gX g (deg t2) - 10) (gy g + 16) pink 14
    , legend (gx g + 14) (gy g + gh g - 34) [(yel, "sticking out (cos theta inside Omega, 0 just outside)"), (dimc, "cos theta")]
    , panelBox 640 py (envW env - 670) (envH env - py - 40) ]
  ++ [ note s 656 y c sz | (s, c, sz, y) <- placed, not (null s) ]
  ++ [ drawSelfTest env (wTest w) ] )
  where
    len = at' llist11 (wLIdx w) 10
    v = at' vlist11 (wVIdx w) 1
    gain = widthGain len v
    t2 = atan 2
    t3 = atan 3
    t2f = f2 t2
    t3f = f2 t3
    cx = 300
    cy = 356
    sc = 105
    clipR = 2.2
    box = (cx - clipR * sc, cy - clipR * sc, cx + clipR * sc, cy + clipR * sc)
    lf = f2 len
    vf = f2 v
    (ax, ay) = (cx + 2 * lf * sc, cy + lf * sc)   -- 三角形 K の遠い頂点 a, b（画面のずっと外）
    (bx, by) = (cx - 3 * lf * sc, cy - lf * sc)
    tri = [(cx, cy), (ax, ay), (bx, by)]
    g = G 640 144 (envW env - 700) 240 40 95 0 0.5
    ds = takeWhile (<= 95.001) (iterate (+ 0.05) 40)
    ys = [ gainDensity len v th / v | d <- ds, let th = (d * pi) / 180 ]
    yc = [ max 0 (cos th) | d <- ds, let th = (d * pi) / 180 ]
    py = gy g + gh g + 70
    lq = log 7
    rows = [ ("L = " ++ jsNum len ++ "    v = " ++ jsNum v, chalk, 16)
           , ("width increase W(K u {vD}) - W(K) = " ++ toPrecJs 9 gain, yel, 15)
           , ("lower bound v Delta = " ++ toPrecJs 9 (v * delta11) ++ "  (Delta = " ++ fmtN delta11 7 ++ ")", pink, 15)
           , ("difference = " ++ toExpN 3 (gain - v * delta11) ++ " (>= 0 OK; -> 0 as L grows)", okc, 14), ("", dimc, 4)
           , ("gain per digit (q = 7) >= v Delta log q = " ++ fmtN (v * delta11 * lq) 6, chalk, 14)
           , ("[claimed] the paper uses v = 1/100. With A extra digits the main", yel, 14)
           , ("gain term is (Delta log q/100) A. It is claimed to survive in the", yel, 14)
           , ("full tensor with all tags and shares (lower bound, see 15)", yel, 14) ]
    placed = snd (foldl' (\(yy, acc) (s, c, sz) -> (yy + sz + 11, acc ++ [(s, c, sz, yy)])) (py + 30, []) rows)

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (SpecialKey KeyRight) Down _ _ -> pure w { wLIdx = min (length llist11 - 1) (wLIdx w + 1) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure w { wLIdx = max 0 (wLIdx w - 1) }
  EventKey (SpecialKey KeyUp) Down _ _ -> pure w { wVIdx = min (length vlist11 - 1) (wVIdx w + 1) }
  EventKey (SpecialKey KeyDown) Down _ _ -> pure w { wVIdx = max 0 (wVIdx w - 1) }
  EventKey (Char c) Down _ _ | c == 's' || c == 'S' -> saveSvg "aperture_gain" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. L を 3 から 1000 へ上げよう。右のグラフの黄色い山は、Ω の外でどれくらい速く 0 になる？
-- 2. v を変えても「幅の増え方 / v」はほぼ Δ ≈ 0.0271。なぜ v に比例する？
-- 3. Ω の角度の幅は 8 度ほどしかない。それなのに利得が 0 でないのは、なぜ大事？（10 では 0 だった）
-- 4. 三角形の頂点を a = L·(1, −1)、b = L·(−2, 1) に変えると、Ω と Δ はどうなる？（★ hK と widthGain を書きかえて確かめよう）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let t2 = atan 2
      t3 = atan 3
      quad = 0.5 * simpson cos t2 t3 200
      pairs = [ (len, v) | len <- [10, 100, 1000], v <- [0.01, 0.1, 1] ]
      gaps = [ widthGain len v - v * delta11 | (len, v) <- pairs ]
      minGap = foldl' min (1 / 0) gaps
      okG = and [ widthGain len v >= v * delta11 | (len, v) <- pairs ]
      okH = and [ abs (halfPerim (triK len ++ [(v, 0)]) - halfPerim (triK len) - widthGain len v) <= 1e-9 | (len, v) <- pairs ]
      okZ = and [ hK 100 th <= 1e-9 | i <- [0 .. 50 :: Int], let th = t2 + ((t3 - t2) * i2d i) / 50 ]
      okOut = and [ hK 100 th > 0.5 | th <- [t2 - 0.05, t3 + 0.05, 0, pi, -1] ]
      gd = gainDensity 10 1
      cauchy = 0.5 * (simpson gd 0.9 t2 4000 + simpson gd t2 t3 400 + simpson gd t3 1.5 4000)
  in [ ("Δ：数値積分 (1/2)·∫cos θ dθ = " ++ toFixedJs 10 quad ++ " と閉じた式 (1/2)(3/√10 − 2/√5) が一致（1e-9）、≈ 0.0271", near quad delta11 1e-9 && near delta11 0.0271 5e-5)
     , ("W(K ∪ {vD}) − W(K) ≥ v·Δ：L = 10, 100, 1000、v = 0.01, 0.1, 1 の 9 組すべて（いちばん小さい差 " ++ toExpN 2 minGap ++ " > 0）", okG && minGap > 0)
     , ("けた落ちしない式の幅の差 = 凸包の周から計算した差（9 組、誤差 1e-9 未満）", okH)
     , ("h_K は錐 Ω（arctan 2 ≤ θ ≤ arctan 3）の中で 0、外では正（L = 100）", okZ && okOut)
     , ("コーシーの公式：(1/2)·∫(v·cos θ − h_K)₊ dθ = 幅の差（L = 10、v = 1、誤差 1e-6 未満）", near cauchy (widthGain 10 1) 1e-6)
     , ("L → ∞ で 幅の差 / v → Δ：L = 10⁶ で差は 1e-6 未満", abs (widthGain 1e6 1 - delta11) < 1e-6 && widthGain 1e6 1 >= delta11) ]

-- ==================================================
-- ここから下は「証明の骨組みの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、正確な整数は Integer、描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（黒板：深い緑の地、チョークの白・黄・ピンク・水色）
type RGB = (Float, Float, Float)

boardc, chalk, yel, pink, sky, okc, badc, dimc, panelc, linec :: RGB
boardc = (22, 42, 36)                         -- 背景（黒板）
chalk = (238, 238, 228)                       -- 文字（白いチョーク）
yel = (246, 214, 92)
pink = (244, 150, 176)
sky = (136, 204, 232)
okc = (140, 224, 150)
badc = (255, 128, 112)
dimc = (158, 180, 168)
panelc = (30, 56, 48)
linec = (72, 104, 92)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- 黒板と、下に木のふち（p5.js 版の boardBg）
boardBg :: Env -> Picture
boardBg env = Pictures [Color (col boardc) (rectTL 0 0 (envW env) (envH env)), Color (makeColorI 96 74 52 255) (rectTL 0 (envH env - 6) (envW env) 6)]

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

-- いちばん小さい値の番号（同点なら小さい番号）
argMin :: [Double] -> Int
argMin xs = fst (foldl' (\(bi, bv) (i, v) -> if v < bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))

-- 1 次元の配列の i 番目（なければ 0）
outAt :: U.Vector Double -> Int -> Double
outAt v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

vec :: [Double] -> U.Vector Double
vec = U.fromList

-- 数を書く（p5.js 版の fmtN：toFixed(d)、"-0.00" は "0.00" に、マイナスは −。∞ は画面では inf）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "−" else "") ++ fixedDigits n d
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

type V2 = (Double, Double)                    -- 2 次元の点・ベクトル

-- いちばん大きい値の番号（同点なら小さい番号。p5.js 版の argMax）
argMax :: [Double] -> Int
argMax xs = fst (foldl' (\(bi, bv) (i, v) -> if v > bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))

-- JavaScript の a % b（小数でもちょうど。符号は a と同じ）
jsMod :: Double -> Double -> Double
jsMod a b
  | not (isFin a) || isNaN b || b == 0 = 0 / 0
  | isInfinite b = a
  | abs a < abs b = a
  | otherwise = let ra = toRational a
                    rb = toRational b
                    q = truncate (ra / rb) :: Integer
                in fromRational (ra - rb * fromIntegral q)


-- 文字列を sep でつなぐ（JavaScript の join）
joinWith :: String -> [String] -> String
joinWith sep xs = case xs of
  [] -> ""
  (x : rest) -> x ++ concatMap (sep ++) rest

-- 最後の n 個だけ覚える（新しいものが先頭）。平均は meanOf
pushLast :: Int -> a -> [a] -> [a]
pushLast n v xs = take n (v : xs)

-- リストの要素を全部、今すぐ計算する
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs

-- v.toFixed(d)（マイナスはふつうの -）
toFixedJs :: Int -> Double -> String
toFixedJs d v = map (\c -> if c == '−' then '-' else c) (fmtN v d)

-- v.toPrecision(k)（有効数字 k 桁。とても小さい・大きいときは指数の書き方）
toPrecJs :: Int -> Double -> String
toPrecJs k v
  | not (isFin v) = jsNum v
  | v == 0 = toFixedJs (k - 1) 0
  | otherwise =
      let r = roundPrec k v
          e = floor (logBase 10 (abs r) + 1e-12) :: Int
      in if e < -6 || e >= k then toExpN (k - 1) v else toFixedJs (k - 1 - e) v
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

-- 別の用事で乱数を使うときは、今の位置を預けて、あとで戻す（p5.js 版の rngPush(s) … rngPop()）
withRngPush :: Int -> R a -> R a
withRngPush s m = R (\g -> (fst (runR m (rngOf s)), g))

rndRange :: Double -> Double -> R Double      -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd

rndInt :: Int -> R Int                        -- 0〜n−1 の整数
rndInt n = fmap (\u -> min (n - 1) (floorI (u * i2d n))) rnd

-- 標準正規分布（ボックス-ミュラー、u = 1 − rnd() なので log(0) にならない）
randn :: R Double
randn = do
  u0 <- rnd
  v <- rnd
  let u = 1 - u0
  pure (sqrt (-2 * log u) * cos (2 * pi * v))

-- n 回くり返して結果を順に集める（1 回ずつ状態を進める）
replicateR :: Int -> R a -> R [a]
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

-- 乱数を使う左たたみ込み（JavaScript の for で状態を書きかえていく計算）
foldlR :: (b -> a -> R b) -> b -> [a] -> R b
foldlR f = go
  where go !acc [] = pure acc
        go !acc (x : xs) = f acc x >>= \a -> go a xs
-- ---- 平面の点の道具：凸包と W(S) = 凸包の周の長さ / 2（線分ならその長さ、1 点なら 0）
-- 凸包（アンドリューの方法）。同じ直線上の点は端だけ残す
hullOf :: [V2] -> [V2]
hullOf pts =
  let ps0 = sortBy (comparing id) pts
      ps = dedup ps0
      turn (ox, oy) (ax, ay) (bx, by) = (ax - ox) * (by - oy) - (ay - oy) * (bx - ox)
      build = foldl' (\st q -> push st q) []
      push st q = case st of
        (b : a : rest) | turn a b q <= 0 -> push (a : rest) q
        _ -> q : st
      lo = reverse (build ps)
      up = reverse (build (reverse ps))
  in if length ps < 3 then ps else init lo ++ init up
  where dedup (a : b : r) = if a == b then dedup (a : r) else a : dedup (b : r)
        dedup r = r

halfPerim :: [V2] -> Double                   -- W(S)
halfPerim pts =
  let h = hullOf pts
  in case h of
       [] -> 0
       [_] -> 0
       [(ax, ay), (bx, by)] -> hypot (bx - ax) (by - ay)
       _ -> foldl' (\s ((ax, ay), (bx, by)) -> s + hypot (bx - ax) (by - ay)) 0 (zip h (drop 1 h ++ take 1 h)) / 2
-- ---- グラフの道具：G { 左上 x y, 幅 w, 高さ h, x の範囲 x0〜x1, y の範囲 y0〜y1 }
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }
gX :: G -> Double -> Float
gX g v = gx g + f2 (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g
gY :: G -> Double -> Float
gY g v = gy g + gh g - f2 (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g
-- 枠と目盛り（目盛りの数は有効数字 4 桁）、x 軸と y 軸の名前、y の目盛りの横線
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = plotAxesF g xl yl xt yt (precN 4) (precN 4)
-- 目盛りの書き方を変えるとき（例 \v -> "10^" ++ precN 4 v）
plotAxesF :: G -> String -> String -> [Double] -> [Double] -> (Double -> String) -> (Double -> String) -> Picture
plotAxesF g xl yl xt yt xf yf = Pictures
  [ Color (col panelc) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Color (col linec) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , Pictures [ sayT (xf v) (gX g v) (gy g + gh g + 4) 14 (col dimc) True | v <- xt ]
  , Pictures [ sayRM (yf v) (gx g - 5) (gY g v) 14 (col dimc) | v <- yt ]
  , Color (col linec) (Pictures [ Line [(gx g, gY g v), (gx g + gw g, gY g v)] | v <- yt ])
  , sayR xl (gx g + gw g) (gy g + gh g + 34) 14 (col chalk)
  , say yl (gx g) (gy g - 8) 14 (col chalk) ]
-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w。1 以下は細い線）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> if w <= 1 then Line pts else thickPath w pts
  _ -> Blank
-- 横 xs・縦 ys の曲線（有限の値だけ）
drawCurve :: G -> [Double] -> [Double] -> RGB -> Float -> Picture
drawCurve g xs ys c sw = Color (col c) (polyline sw [ (gX g x, gY g y) | (x, y) <- zip xs ys, isFin y ])
-- 凡例：items = [(色, 名前)]
legend :: Float -> Float -> [(RGB, String)] -> Picture
legend x y items = Pictures
  [ Pictures [ Color (col c) (lineW 3 (x, yy) (x + 18, yy)), sayLM s (x + 26) yy 14 (col chalk) ]
  | (k, (c, s)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]
-- ---- 長方形で切り取る道具（p5.js 版の clip のかわり。gloss には切り取りがない）
-- 長方形 (x0, y0)〜(x1, y1) の中だけの多角形（サザーランド–ホジマンの方法）
clipPoly :: (Float, Float, Float, Float) -> [(Float, Float)] -> [(Float, Float)]
clipPoly (x0, y0, x1, y1) pts0 = foldl' clipEdge pts0 [(\(x, _) -> x - x0), (\(x, _) -> x1 - x), (\(_, y) -> y - y0), (\(_, y) -> y1 - y)]
  where
    clipEdge pts f = case pts of
      [] -> []
      _ -> concat [ out a b | (a, b) <- zip (last pts : pts) pts ]
      where
        out a b
          | fa >= 0 && fb >= 0 = [b]
          | fa >= 0 = [cross a b fa fb]
          | fb >= 0 = [cross a b fa fb, b]
          | otherwise = []
          where fa = f a
                fb = f b
        cross (ax, ay) (bx, by) fa fb = let t = fa / (fa - fb) in (ax + (bx - ax) * t, ay + (by - ay) * t)

-- 線分を長方形で切り取る（はみ出しが全部なら Nothing）
clipSeg :: (Float, Float, Float, Float) -> (Float, Float) -> (Float, Float) -> Maybe ((Float, Float), (Float, Float))
clipSeg (x0, y0, x1, y1) (ax, ay) (bx, by) =
  let dx = bx - ax
      dy = by - ay
      step (t0, t1) (p, q)
        | p == 0 = if q < 0 then (1, 0) else (t0, t1)
        | p < 0 = (max t0 (q / p), t1)
        | otherwise = (t0, min t1 (q / p))
      (u0, u1) = foldl' step (0, 1) [(negate dx, ax - x0), (dx, x1 - ax), (negate dy, ay - y0), (dy, y1 - ay)]
  in if u0 > u1 then Nothing else Just ((ax + dx * u0, ay + dy * u0), (ax + dx * u1, ay + dy * u1))

-- 切り取った線分（太さ wt）と、切り取った折れ線
clipLine :: (Float, Float, Float, Float) -> Float -> (Float, Float) -> (Float, Float) -> Picture
clipLine r wt a b = maybe Blank (\(p, q) -> lineW wt p q) (clipSeg r a b)

clipPath :: (Float, Float, Float, Float) -> Float -> [(Float, Float)] -> Picture
clipPath r wt pts = Pictures [ clipLine r wt a b | (a, b) <- zip pts (drop 1 pts) ]
-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- 矢印（太さ wt、先の大きさ hs。長さ 0.5 以下なら描かない）
arrowLine :: Float -> Float -> Float -> Float -> Float -> Float -> Picture
arrowLine wt x1 y1 x2 y2 hs =
  let l = hyp (x2 - x1) (y2 - y1)
      ux = (x2 - x1) / l
      uy = (y2 - y1) / l
  in if not (l > 0.5) then Blank else
       Pictures [ lineW wt (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
                , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ]

-- 点線（太さ wt、線 on、すき間 off ピクセル）
dashLine :: Float -> Float -> Float -> Float -> Float -> Float -> Float -> Picture
dashLine wt x1 y1 x2 y2 on off =
  let l = hyp (x2 - x1) (y2 - y1)
      per = on + off
      p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)
  in if not (l > 0) || not (per > 0) then Blank else
       Pictures [ lineW wt (p s) (p (min l (s + on))) | s <- takeWhile (< l) (iterate (+ per) 0) ]

-- 点線の折れ線
dashPath :: Float -> Float -> Float -> [(Float, Float)] -> Picture
dashPath wt on off pts = Pictures [ dashLine wt x1 y1 x2 y2 on off | ((x1, y1), (x2, y2)) <- zip pts (drop 1 pts) ]

-- 画面の文字は ASCII だけ（∞ や − などは近い ASCII に直す）
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '∞' -> "inf"; '−' -> "-"; '×' -> "x"; '≈' -> "~"; '≤' -> "<="; '≥' -> ">="; '→' -> "->"; '←' -> "<-"
          '·' -> "."; '…' -> "..."; '✓' -> "OK"; '✗' -> "x"; 'π' -> "pi"; 'α' -> "alpha"; 'β' -> "beta"; 'θ' -> "theta"
          'ω' -> "omega"; 'τ' -> "tau"; 'Δ' -> "d"; '°' -> " deg"; '²' -> "^2"; '³' -> "^3"; 'μ' -> "mu"; '±' -> "+-"
          'σ' -> "s"; 'φ' -> "phi"; 'ψ' -> "psi"; 'ε' -> "eps"; 'γ' -> "gamma"; 'λ' -> "lambda"; 'η' -> "eta"
          'Σ' -> "sum "; '√' -> "sqrt"; '≠' -> "!="; '↑' -> "^"; '↓' -> "v"; '≪' -> "<<"; '⇔' -> "<->"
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

-- パネル（p5.js 版の枠つきの長方形）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Pictures [Color (col panelc) (rectTL x y w h), Color (col linec) (frameTL 1 x y w h)]

-- 左上の見出しと操作の説明（説明は幅に合わせて折り返す）
-- 左上の見出し、操作の説明、右上に確かさの段（[classical] [claimed] [reading]）
hudTitle :: Env -> String -> String -> String -> Picture
hudTitle env t s tier = Pictures (say t 30 38 22 (col chalk) : sayR tier (envW env - 30) 38 15 (col yel)
  : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])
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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col okc else col badc)

-- 相対誤差 |a − b| / (|a| + |b|)（差分で勾配を確かめるとき）
relErr :: Double -> Double -> Double
relErr a b = abs (a - b) / max 1e-8 (abs a + abs b)
