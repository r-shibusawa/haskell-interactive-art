-- ============================================
-- 03 有限体上の曲線の点の数 ─ 【古典】ハッセ（1933）、ヴェイユ（1948）
-- p で割ったあまりの世界 F_p で、曲線 y² = x³ + ax + b の点 (x, y) を全部数える（無限遠点を 1 つ加える）。
-- 点の数 N は p + 1 に近く、ずれ p + 1 − N は必ず −2√p 〜 2√p におさまる。左の表は全部の (a, b) のずれ。
-- 「素数の数え方の誤差が √x くらい」（00・01）の、有限体版のお手本。こちらは証明されている。
-- （楕円曲線の暗号での使い方はシリーズ 34）
-- 操作：← → 素数 p　クリック 表の (a, b) を選ぶ　S 画面を保存（SVG）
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
import qualified Data.Map.Strict as M
plist03 :: [Int]
plist03 = [5, 7, 11, 13, 17, 23, 31, 43, 61, 79, 97]   -- ★ 素数 p の候補（奇数の素数）

data World = World
  { wPIdx   :: !Int
  , wSelA   :: !Int
  , wSelB   :: !Int
  , wCounts :: !(U.Vector Int)                -- counts[a·p + b] = 点の数
  , wHist   :: !(M.Map Int Int)               -- ずれ → 曲線の本数（とがっていないものだけ）
  , wGrid   :: Picture                        -- 左の表（画素の画像）
  , wTest   :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "92-03 Points on curves" world0)
  { skBack  = col boardc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure (rebuild world0) { wTest = selfTest }
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World 4 1 3 U.empty M.empty Blank []

-- χ(r) = +1（0 でない平方）、−1（平方でない）、0（r = 0）
legendreTable :: Int -> U.Vector Int
legendreTable p = U.accum (\_ v -> v) (U.replicate p (-1)) ((0, 0) : [ ((y * y) `mod` p, 1) | y <- [1 .. p - 1] ])

-- 点の数 = 1（無限遠点）+ Σ_x (1 + χ(x³ + ax + b))
curveCount :: Int -> Int -> Int -> U.Vector Int -> Int
curveCount a b p chi = foldl' (\n x -> n + 1 + U.unsafeIndex chi ((((x * x) `mod` p) * x + a * x + b) `mod` p)) 1 [0 .. p - 1]

isSingular :: Int -> Int -> Int -> Bool       -- 判別式が 0 → とがった曲線（除く）
isSingular a b p = (4 * a * a * a + 27 * b * b) `mod` p == 0

pOf :: World -> Int
pOf w = at' plist03 (wPIdx w) 17

cellOf :: Int -> Int                          -- 表の 1 マスの大きさ
cellOf p = max 4 (480 `div` p)

rebuild :: World -> World
rebuild w =
  let p = pOf w
      chi = legendreTable p
      counts = U.generate (p * p) (\i -> curveCount (i `div` p) (i `mod` p) p chi)
      hist = M.fromListWith (+) [ (p + 1 - U.unsafeIndex counts (a * p + b), 1) | a <- [0 .. p - 1], b <- [0 .. p - 1], not (isSingular a b p) ]
      lim = 2 * sqrt (i2d p)
      mix c t = let (r, g, bb) = c in (fromIntegral (round (22 + (r - 22) * t) :: Int), fromIntegral (round (42 + (g - 42) * t) :: Int), fromIntegral (round (36 + (bb - 36) * t) :: Int))
      colorOf x y =
        let a = x
            b = p - 1 - y
            d = p + 1 - U.unsafeIndex counts (a * p + b)
            t = realToFrac (clampv (i2d d / lim) (-1) 1) :: Float
        in if isSingular a b p then (60, 70, 66) else if t >= 0 then mix sky t else mix pink (negate t)
      cs = cellOf p
      grid = Translate (i2f (cs * p) / 2) (i2f (cs * p) / 2) (Scale 1 (-1) (pixelImage (2 * p) (2 * p) (i2f cs / 2) (\x y -> colorOf (x `div` 2) (y `div` 2))))   -- 幅を偶数にするため 2 倍の画素で
  in w { wCounts = counts, wHist = hist, wGrid = grid, wSelA = min (wSelA w) (p - 1), wSelB = min (wSelB w) (p - 1) }

draw :: Env -> World -> Picture
draw env w = view env
  ( [ boardBg env
    , hudTitle env ("Points of y^2 = x^3 + ax + b over F_" ++ show p) "<- -> prime p   click pick (a, b) in the table on the left   S save" "[classical] Hasse 1933, Weil 1948"
    , Translate gx0 gy0 (wGrid w)
    , Color (col yel) (frameTL 2 (gx0 + i2f selA * cs) (gy0 + i2f (p - 1 - selB) * cs) cs cs)
    , note "All (a, b): a across, b up. Blue = fewer points (gap +)," gx0 (gy0 + gs + 22) dimc 14
    , note "pink = more points (gap -), grey = singular (not counted)" gx0 (gy0 + gs + 40) dimc 14
    , panelBox (qx - 10) (gy0 - 10) (qs + 20) (qs + 20) ]
  ++ [ Color (col yel) (circleAt (qx + (i2f x + 0.5) * qc) (gy0 + qs - (i2f y + 0.5) * qc) (max 3 (qc * 0.6)))
     | x <- [0 .. p - 1], let r = (((x * x) `mod` p) * x + selA * x + selB) `mod` p, y <- [0 .. p - 1], (y * y) `mod` p == r ]
  ++ [ note ("y^2 = x^3 + " ++ show selA ++ "x + " ++ show selB ++ "  (mod " ++ show p ++ ")") tx (gy0 + 16) chalk 17
     , note ("N = " ++ show n ++ " (" ++ show (n - 1) ++ " dots + 1 at infinity)") tx (gy0 + 46) yel 15
     , note ("p + 1 = " ++ show (p + 1) ++ "   gap p + 1 - N = " ++ (if dev > 0 then "+" else "") ++ fmtN (i2d dev) 0) tx (gy0 + 72) chalk 15
     , note ("2 sqrt p = " ++ fmtN (2 * sqrt (i2d p)) 3 ++ " -> |gap| <= 2 sqrt p " ++ (if sing then "(singular: excluded)" else if abs (i2d dev) <= 2 * sqrt (i2d p) then "OK" else "x")) tx (gy0 + 98) (if sing then dimc else okc) 15
     , note "Counting: for each x, x^3 + ax + b a square" tx (gy0 + 134) dimc 14
     , note "-> 2 points, 0 -> 1 point, non-square -> 0" tx (gy0 + 152) dimc 14
     , panelBox (hx - 10) (hy - 26) (hw + 20) (hh + 70)
     , note "Distribution of the gap p + 1 - N (all non-singular curves)" hx (hy - 6) chalk 14 ]
  ++ [ Color (col (if d == dev && not sing then yel else sky)) (rectTL (hx + i2f (d + m) * bw + 1) (hy + hh - (hh - 16) * (i2f c / i2f mx)) (max 1 (bw - 2)) ((hh - 16) * (i2f c / i2f mx)))
     | d <- [negate m .. m], let c = M.findWithDefault 0 d (wHist w), c > 0 ]
  ++ [ Color (col pink) (lineW 2 (lx, hy + 8) (lx, hy + hh + 4)) | sg <- [-1, 1], let lx = hx + (sg * lim + i2f m + 0.5) * bw ]
  ++ [ note "-2 sqrt p" (hx + (negate lim + i2f m + 0.5) * bw - 30) (hy + hh + 22) pink 14
     , note "+2 sqrt p" (hx + (lim + i2f m + 0.5) * bw - 30) (hy + hh + 22) pink 14
     , note "0" (hx + (i2f m + 0.5) * bw - 3) (hy + hh + 22) dimc 14
     , note "No bar ever stands outside the pink lines (Hasse's theorem)" hx (hy + hh + 40) dimc 14
     , drawSelfTest env (wTest w) ] )
  where
    p = pOf w
    selA = wSelA w
    selB = wSelB w
    gx0 = 50
    gy0 = 120
    cs = i2f (cellOf p)
    gs = cs * i2f p
    n = if U.null (wCounts w) then 0 else outAtI (wCounts w) (selA * p + selB)
    dev = p + 1 - n
    sing = isSingular selA selB p
    qx = gx0 + gs + 50
    qs = min 300 (envH env - 480)
    qc = qs / i2f p
    tx = qx + qs + 40
    lim = 2 * sqrt (i2f p)
    m = ceiling lim + 2 :: Int
    hx = qx
    hy = gy0 + qs + 60
    hw = envW env - qx - 50
    hh = envH env - hy - 90
    mx = maximum (1 : M.elems (wHist w))
    bw = hw / i2f (2 * m + 1)

outAtI :: U.Vector Int -> Int -> Int
outAtI v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (MouseButton LeftButton) Down _ pos ->
    let (mx, my) = toP5 env pos
        p = pOf w
        cs = i2f (cellOf p)
        a = floor ((mx - 50) / cs) :: Int
        b = p - 1 - floor ((my - 120) / cs)
    in pure (if a >= 0 && a < p && b >= 0 && b < p then w { wSelA = a, wSelB = b } else w)
  EventKey (SpecialKey KeyRight) Down _ _ -> pure (rebuild w { wPIdx = min (length plist03 - 1) (wPIdx w + 1) })
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure (rebuild w { wPIdx = max 0 (wPIdx w - 1) })
  EventKey (Char c) Down _ _ | c == 's' || c == 'S' -> saveSvg "points_on_curves" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. p = 17 で、点がいちばん多い曲線といちばん少ない曲線を表から探そう。ずれはいくつ？
-- 2. p を大きくすると、分布の幅は p ではなく √p で広がる。p = 97 で ±2√p はいくつ？
-- 3. 分布の形は平らではなく、まん中がふくらむ。なぜだろう？（ヒント：x ごとに ±1 を足すゲーム）
-- 4. ★ plist03 に 101 や 127 を足してみよう（表のマスが小さくなる）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let pl = filter (> 2) (U.toList (sievePrimes 100))
      perP p =
        let chi = legendreTable p
            okE = and [ let e = modPow (toInteger r) (toInteger ((p - 1) `div` 2)) (toInteger p)
                            v = if e == toInteger (p - 1) then -1 else fromInteger e
                        in v == U.unsafeIndex chi r | r <- [0 .. p - 1] ]
            rowsA = [ [ (b, curveCount a b p chi) | b <- [0 .. p - 1] ] | a <- [0 .. p - 1] ]
            okSum = and [ sum (map snd row) == p * p + p | row <- rowsA ]
            ns = [ (p + 1 - nn) | (a, row) <- zip [0 ..] rowsA, (b, nn) <- row, not (isSingular a b p) ]
            okH = all (\d -> d * d <= 4 * p) ns
            worst = foldl' (\mm d -> max mm (abs (i2d d) / (2 * sqrt (i2d p)))) 0 ns
        in (okE, okSum, okH, length ns, worst)
      res = map perP pl
      okE = and [ e | (e, _, _, _, _) <- res ]
      okS = and [ s | (_, s, _, _, _) <- res ]
      okH = and [ h | (_, _, h, _, _) <- res ]
      nCurves = sum [ c | (_, _, _, c, _) <- res ]
      worst = foldl' max 0 [ v | (_, _, _, _, v) <- res ]
      brute = [ c == curveCount a b p chi
              | p <- [5, 7, 11, 13], let chi = legendreTable p, a <- [0 .. p - 1], b <- [0 .. p - 1]
              , let c = 1 + length [ () | x <- [0 .. p - 1], y <- [0 .. p - 1], (y * y - x * x * x - a * x - b) `mod` p == 0 ] ]
  in [ ("ハッセの限界 (p + 1 − N)² ≤ 4p：3 ≤ p < 100 のとがっていない曲線 " ++ show nCurves ++ " 本すべて（|ずれ|/2√p の最大 " ++ fmtN worst 4 ++ "）", okH && nCurves > 60000 && worst > 0.9)
     , ("平方かどうかの表 = オイラーの規準 r^((p−1)/2) mod p（3 ≤ p < 100 の全部の r）", okE)
     , ("a を止めて b を全部動かすと、点の数の合計は p² + p（各 (x, y) がちょうど 1 つの b に乗る）", okS)
     , ("ルジャンドル記号で数えた N = (x, y) を総当たりで数えた N（p = 5, 7, 11, 13 の " ++ show (length brute) ++ " 本）", and brute && length brute == 364)
     , ("例：y² = x³ + x + 3（mod 17）の点の数は 17（総当たりと一致）", curveCount 1 3 17 (legendreTable 17) == 17) ]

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
-- ---- 素数の表（エラトステネスのふるい）と、チェビシェフの関数 ψ(x) = Σ_{p^k ≤ x} log p
sievePrimes :: Int -> U.Vector Int            -- n 以下の素数を小さい順に
sievePrimes n
  | n < 2 = U.empty
  | otherwise = U.filter (\i -> U.unsafeIndex comp i == 0) (U.enumFromN 2 (n - 1))
  where
    comp = runST $ do
      c <- UM.replicate (n + 1) (0 :: Word8)
      let outer i = when (i * i <= n) $ do
            ci <- UM.unsafeRead c i
            when (ci == 0) (inner (i * i) i)
            outer (i + 1)
          inner j i = when (j <= n) (UM.unsafeWrite c j 1 >> inner (j + i) i)
      outer 2
      U.freeze c

-- psi[k] = ψ(k)（k = 0〜n）。Λ(p^k) = log p を足していく
psiTable :: Int -> U.Vector Int -> U.Vector Double
psiTable n pl =
  let lam = runST $ do
        l <- UM.replicate (n + 1) (0 :: Double)
        U.forM_ (U.takeWhile (<= n) pl) $ \p ->
          let lp = log (i2d p)
              go q = when (q <= n) (UM.unsafeWrite l q lp >> go (q * p))
          in go p
        U.freeze l
  in U.scanl' (+) 0 (U.drop 1 lam)
-- ---- 正確な整数の道具（Integer）。付値 v_p(n) = n が p で割り切れる回数
bigVal :: Integer -> Integer -> Int           -- 0 なら大きな数（p5.js 版では Infinity）
bigVal n0 p = if n == 0 then maxBound `div` 2 else go n 0
  where n = abs n0
        go m v = if m `mod` p == 0 then go (m `div` p) (v + 1) else v

bigFact :: Integer -> Integer
bigFact n = product [2 .. n]

-- 大きな整数の自然対数（上の 15 桁だけを使う。p5.js 版と同じ）
bigLog :: Integer -> Double
bigLog n = let s = show (abs n)
               hd = take 15 s
           in if n == 0 then -1 / 0 else log (read hd :: Double) + i2d (length s - length hd) * log 10

modPow :: Integer -> Integer -> Integer -> Integer   -- b^e mod m
modPow b0 e0 m = go (b0 `mod` m) e0 1
  where go b e r | e <= 0 = r
                 | odd e = go (b * b `mod` m) (e `div` 2) (r * b `mod` m)
                 | otherwise = go (b * b `mod` m) (e `div` 2) r

digitsBase :: Integer -> Integer -> [Int]     -- q 進法の桁（下の桁から）
digitsBase n0 q = go (abs n0)
  where go n = if n > 0 then fromIntegral (n `mod` q) : go (n `div` q) else []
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
