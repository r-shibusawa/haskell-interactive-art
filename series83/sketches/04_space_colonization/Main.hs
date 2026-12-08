-- ============================================
-- 83-04 空間コロニゼーション ─ 先に「葉の位置」（引きつける点）をばらまいておく。どの点も、影響の半径の中でいちばん近い枝の点を引っぱる。
-- 引っぱられた枝の点からは、引っぱる向きの平均へ少しだけ新しい枝が伸びる。枝の先が消える半径まで届いた点は消える。
-- 点がなくなるか、もう伸びなくなったら止まる。点の置き方だけで、樹形が変わる（文字の書きかえで木を描く L システムはシリーズ 2 の 03 へ）
-- 操作：1 丸い樹冠 / 2 三角 / 3 2 つの樹冠 / 4 マウスで描く（ドラッグで点を置く）/ ↑↓ 点の数 / ← → 消える半径 / N 新しい種 / S 保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns, RankNTypes #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (foldM, forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import qualified Data.IntMap.Strict as IM
import Data.List (foldl', sortBy)
import Data.Ord (comparing)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Int (Int32)
import Data.Word (Word32, Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

nums :: [Int]
nums = [300, 800, 1600]                       -- ★ 引きつける点の数の候補

dks :: [Double]
dks = [5, 10, 18]                             -- ★ 消える半径の候補（小さいほど細かい枝）

di4, dstep :: Double
di4 = 120                                     -- ★ 影響の半径
dstep = 5                                     -- ★ 1 回に伸びる長さ

cap4 :: Int
cap4 = 5000                                   -- ★ 枝の点の上限

-- 描く範囲（左上 x y、幅 w、高さ h）
data Area = Area { arX, arY, arW, arH :: !Double }

data World = World
  { wShape, wNum, wDk, wSeed :: !Int
  , wSc    :: !Sc
  , wArea  :: !Area
  , wSpray :: !Rng                 -- 描くモードで点を置くための乱数
  , wTest  :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "83-04 Space colonization" (restart 1280 800 world0))
  { skBack  = col bgc
  , skStart = \env -> do
      let rs = selfTest
      printSelfTest rs
      pure (restart (envW env) (envH env) world0 { wTest = rs })
  , skStep  = \env _ w -> pure (step env w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World 0 1 1 1 (makeSC [] [] [] [] (params4 1)) (Area 0 0 1 1) (rngOf 1) []

-- 点 (x, y) が形 k の中か（A = 描く範囲）
inShape :: Int -> Double -> Double -> Area -> Bool
inShape k x y a =
  let u = (x - arX a) / arW a
      v = (y - arY a) / arH a
  in case k of
       0 -> hypot ((u - 0.5) * 1.4) (v - 0.4) < 0.36
       1 -> v > 0.04 && v < 0.78 && abs (u - 0.5) < 0.34 * (v - 0.04) / 0.74
       2 -> hypot (u - 0.3) (v - 0.42) < 0.2 || hypot (u - 0.72) (v - 0.3) < 0.18
       _ -> False

-- 形 k の中に n 個、種つきでばらまく
scatter :: Int -> Int -> Area -> Int -> ([Double], [Double])
scatter k n a sd = go (rngOf sd) 0 (0 :: Int) [] []
  where
    go g !cnt !tries xs ys
      | cnt >= n || tries >= n * 200 = (reverse xs, reverse ys)
      | otherwise =
          let (u, g1) = rndOf g
              (v, g2) = rndOf g1
              x = arX a + u * arW a
              y = arY a + v * arH a
          in if inShape k x y a then go g2 (cnt + 1) (tries + 1) (x : xs) (y : ys) else go g2 cnt (tries + 1) xs ys

params4 :: Int -> ScP
params4 dkI = ScP { pDi = di4, pDk = at' dks dkI 10, pLen = dstep, pCap = cap4 }

restart :: Float -> Float -> World -> World
restart width height w =
  let a = Area 60 100 (realToFrac width - 470) (realToFrac height - 150)
      (xs, ys) = if wShape w < 3 then scatter (wShape w) (at' nums (wNum w) 800) a (wSeed w) else ([], [])
      sc = makeSC xs ys [arX a + arW a / 2] [arY a + arH a] (params4 (wDk w))
  in w { wSc = sc, wArea = a, wSpray = rngOf (wSeed w + 999) }

-- 描くモード：マウスのまわりに点を置く（あとから足しても、そこへ向かって伸びる）
addPoints :: Double -> Double -> World -> World
addPoints x y w =
  let a = wArea w
      go :: Int -> Rng -> [(Double, Double)] -> (Rng, [(Double, Double)])
      go k g acc
        | k >= 6 = (g, reverse acc)
        | otherwise =
            let (u, g1) = rndOf g
                (v, g2) = rndOf g1
                an = u * 2 * pi
                r = 30 * sqrt v
                px = x + r * cos an
                py = y + r * sin an
            in if px < arX a || px > arX a + arW a || py < arY a || py > arY a + arH a then go (k + 1) g2 acc
               else go (k + 1) g2 ((px, py) : acc)
      (g', new) = go 0 (wSpray w) []
      s = wSc w
      s' = s { scAx = scAx s U.++ U.fromList (map fst new), scAy = scAy s U.++ U.fromList (map snd new)
             , scAlive = scAlive s U.++ U.replicate (length new) True, scNAlive = scNAlive s + length new
             , scDone = False, scIdle = 0 }
  in w { wSc = s', wSpray = g' }

step :: Env -> World -> World
step env w =
  let (mx, my) = mouseP env
      w1 = if wShape w == 3 && envDown env then addPoints (realToFrac mx) (realToFrac my) w else w
      s = fst (scStep (fst (scStep (wSc w1))))
  in w1 { wSc = s }

draw :: Env -> World -> Picture
draw env w =
  let s = wSc w
      th = scThick s
      a = wArea w
      leaves = [ if scAlive s U.! i then Color (colA 170 leaf) (circleAt (f2 (scAx s U.! i)) (f2 (scAy s U.! i)) 4)
                 else Color (colA 35 leaf) (circleAt (f2 (scAx s U.! i)) (f2 (scAy s U.! i)) 3) | i <- [0 .. U.length (scAx s) - 1] ]
      sw i = min 14 (i2f (jsRound (2 * (0.7 + 0.45 * sqrt (th U.! i)))) / 2)
      branches = [ lineW (sw i) (f2 (scNx s U.! q), f2 (scNy s U.! q)) (f2 (scNx s U.! i), f2 (scNy s U.! i)) | i <- [0 .. U.length (scNx s) - 1], let q = scPar s U.! i, q >= 0 ]
              ++ [ circleAt (f2 (scNx s U.! i)) (f2 (scNy s U.! i)) (sw i) | i <- [0 .. U.length (scNx s) - 1], scPar s U.! i >= 0, sw i > 2 ]   -- 太い枝のつなぎ目を丸く
      rx = envW env - 390
      nA = scNAlive s
      nN = U.length (scNx s)
      status | not (scDone s) = "growing..."
             | nA == 0 = "Stopped: every leaf point is gone"
             | nN >= cap4 = "Stopped: branch point cap reached"
             | otherwise = "Stopped: cannot grow (points too far)"
      lines4 =
        [ ("Shape: " ++ at' ["round crown", "triangle", "two crowns", "draw with mouse"] (wShape w) "" ++ "   seed " ++ show (wSeed w), ink, 16)
        , ("Leaf points " ++ show (U.length (scAx s)) ++ "   left " ++ show nA, leaf, 15)
        , ("Branch points " ++ show nN ++ " / " ++ show cap4 ++ "   removed " ++ show (length (scKills s)), ink, 15)
        , ("Influence " ++ jsNum di4 ++ "  kill radius " ++ jsNum (at' dks (wDk w) 10) ++ "  step " ++ jsNum dstep, coral, 14)
        , (status, if scDone s then coral else dimc, 14)
        , ("Branch width = sqrt(points beyond it)", dimc, 14)
        , ("Dark green dots = leaves still pulling", dimc, 14)
        , ("Pale dots = leaves already reached", dimc, 14) ]
  in view env
       [ paperBoard env
       , hudTitle env "Space colonization: branches grow toward leaf points, reached points vanish" "1 round crown   2 triangle   3 two crowns   4 draw with mouse (drag)   Up/Down number of points   Left/Right kill radius   N new seed   S save"
       , Pictures leaves
       , Color (col ink) (Pictures branches)
       , panelBox rx 100 360 330
       , Pictures [ note t (rx + 16) (132 + i2f i * 34) c z | (i, (t, c, z)) <- zip [0 :: Int ..] lines4 ]
       , if wShape w == 3 && U.null (scAx s) then note "Drag to place points where branches should grow" (f2 (arX a) + 20) (f2 (arY a) + 40) coral 18 else Blank
       , drawSelfTest env (wTest w) ]

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (Char ch) Down _ _
    | ch `elem` "1234" -> pure (re w { wShape = fromEnum ch - fromEnum '1' })
    | ch `elem` "nN" -> pure (re w { wSeed = wSeed w + 1 })
    | ch `elem` "sS" -> do { saveSvg "space_colonization" env (draw env w); pure w }
  EventKey (SpecialKey KeyUp) Down _ _ -> pure (re w { wNum = min (length nums - 1) (wNum w + 1) })
  EventKey (SpecialKey KeyDown) Down _ _ -> pure (re w { wNum = max 0 (wNum w - 1) })
  EventKey (SpecialKey KeyRight) Down _ _ -> pure (re w { wDk = min (length dks - 1) (wDk w + 1) })
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure (re w { wDk = max 0 (wDk w - 1) })
  _ -> pure w
  where re = restart (envW env) (envH env)

-- ---------- やってみよう ----------
-- 1. 1 2 3 で点の置き方を変えよう。同じ規則なのに、樹形がこんなに変わる
-- 2. 消える半径を 5 → 18 にすると、枝の細かさはどう変わる？
-- 3. 4 で、空中に島のように点を置くと、枝はそこまで届く？（影響の半径 di4 より遠いと届かない）
-- 4. 根もとを 2 つにすると（makeSC の rx, ry）、2 本の木が場所を取り合う

-- ---- 自己テスト（p5.js 版と同じ項目）
selfTest :: [(String, Bool)]
selfTest =
  let ar = Area 0 0 600 500
      p = ScP { pDi = di4, pDk = 10, pLen = dstep, pCap = cap4 }
      grow sd = let (xs, ys) = scatter 0 500 ar sd
                    go k s = if k >= (2000 :: Int) || scDone s then s else go (k + 1) (fst (scStep s))
                in go 0 (makeSC xs ys [300] [500] p)
      a = grow 3
      b = grow 3
      c = grow 4
      nN = U.length (scNx a)
      nx = scNx a
      ny = scNy a
      okAlive = and [ hypot (nx U.! j - scAx a U.! i) (ny U.! j - scAy a U.! i) > pDk p | i <- [0 .. U.length (scAx a) - 1], scAlive a U.! i, j <- [0 .. nN - 1] ]
      okD = and [ q >= 0 && q < i && near (hypot (nx U.! i - nx U.! q) (ny U.! i - ny U.! q)) dstep 1e-9 | i <- [1 .. nN - 1], let q = scPar a U.! i ]
      probes = take 300 (pairs (rngOf 77))
      pairs g = let (u, g1) = rndOf g; (v, g2) = rndOf g1 in (u * 600, v * 500) : pairs g2
      probe (x, y) =
        let (i, d) = scNearest a x y di4
            (bi, bd) = foldl' (\(bi', bd') j -> let dd = hypot (nx U.! j - x) (ny U.! j - y) in if dd <= di4 && dd < bd' then (j, dd) else (bi', bd')) (-1, 1 / 0) [0 .. nN - 1]
        in (not (bi /= i || (bi >= 0 && not (near d bd 1e-9))), bi >= 0)
      res = map probe probes
      okN = all fst res
      found = length (filter snd res)
  in [ ("同じ種 → 同じ枝（座標を 1e-6 に丸めたハッシュ）、ちがう種 → ちがう枝", scHash a == scHash b && scHash a /= scHash c)
     , ("葉の点が消えたのは、そのときの枝の点が消える半径 dk 以内に来たときだけ（" ++ show (length (scKills a)) ++ " 個を総当たりで確かめる）", scKillsOk a && length (scKills a) > 100)
     , ("残っている葉の点からは、どの枝の点も dk より遠い（総当たり）", okAlive)
     , ("新しい枝の点はどれも、親の点からちょうど " ++ jsNum dstep ++ "（1e-9）、親は自分より先にできた点", okD && nN > 50)
     , ("空間ハッシュで探したいちばん近い枝の点 = 総当たりで探した点（300 か所、" ++ show found ++ " か所で見つかる）", okN && found > 100)
     , ("止まった：点がなくなったか、もう伸びなくなった（無限に続かない）", scDone a && nN <= cap4) ]

-- ==================================================
-- ここから下は「育てる道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32。育てるものごとに自分の乱数の列（Rng）を持つ
-- ==================================================
-- ---- 色と小さな道具（標本箱：あたたかいクリーム色の台紙に、こげ茶の文字。サンゴ色（明るめ）と葉の緑（暗め）で明るさを変える）
type RGB = (Float, Float, Float)

bgc, ink, coral, leaf, ochre, slate, plum, dimc, panelc, linec, gridc :: RGB
bgc = (244, 238, 224)                         -- 台紙（クリーム色）
ink = (62, 44, 32)                            -- 文字（こげ茶）
coral = (222, 104, 80)
leaf = (58, 122, 68)
ochre = (196, 146, 58)
slate = (78, 110, 140)
plum = (140, 84, 120)
dimc = (128, 108, 90)
panelc = (250, 246, 236)
linec = (204, 190, 168)
gridc = (235, 227, 210)

-- 2 つの色のあいだ（t は 0〜1 にはさむ）
mixCol :: RGB -> RGB -> Double -> RGB
mixCol (a0, a1, a2) (b0, b1, b2) t0 = let t = f2 (clampv t0 0 1) in (a0 + (b0 - a0) * t, a1 + (b1 - a1) * t, a2 + (b2 - a2) * t)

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

-- 2 つの数の Math.hypot（hypotJs [a, b] と同じ計算を、リストを作らずに）
hypot :: Double -> Double -> Double
hypot a b
  | isInfinite a || isInfinite b = 1 / 0
  | isNaN a || isNaN b = 0 / 0
  | mx == 0 = 0
  | otherwise = sqrt p2 * mx
  where
    aa = abs a
    ab = abs b
    mx = if ab > aa then ab else aa
    n1 = aa / mx
    su1 = n1 * n1 - 0
    p1 = 0 + su1
    c1 = (p1 - 0) - su1
    n2 = ab / mx
    su2 = n2 * n2 - c1
    p2 = p1 + su2
{-# INLINE hypot #-}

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
-- 1 つの乱数の列から 1 つ引く（p5.js 版の rndOf(r)）→ (0〜1 の値, 進んだ列)
rndOf :: Rng -> (Double, Rng)
rndOf (Rng s) = let a = s + 0x6d2b79f5 in (rndOut a, Rng a)

-- 0〜n−1 の整数（p5.js 版の rndIntOf）
rndIntOf :: Rng -> Int -> (Int, Rng)
rndIntOf g n = let (u, g') = rndOf g in (min (n - 1) (floorI (u * i2d n)), g')

rngW :: Rng -> Word32
rngW (Rng s) = s

-- 整数を 1 つずつ混ぜるハッシュ（FNV 風。p5.js 版の hashInts、hashStart）
hashInts :: Word32 -> Int -> Word32
hashInts h v = (h `xor` fromIntegral v) * 16777619

hashStart :: Word32
hashStart = 2166136261

-- 小数は 1e-6 に丸めてからハッシュに入れる（Math.round(v·1e6)）
q6 :: Double -> Int
q6 v = jsRound (v * 1e6)

-- ---- 空間ハッシュ：平面を一辺 cs のマスに分けて、点の番号をマスごとに覚える。近くの点だけを調べれば済む（全部の組を調べない）
data SHash = SHash { shCs :: !Double, shM :: !(IM.IntMap [Int]) }

makeHash :: Double -> SHash
makeHash cs = SHash cs IM.empty

hashKey :: Int -> Int -> Int
hashKey ix iy = (ix + 32768) * 65536 + (iy + 32768)

-- 番号 i の点 (x, y) を入れる（同じマスの中は入れた順）
hashAdd :: Double -> Double -> Int -> SHash -> SHash
hashAdd x y i (SHash cs m) = SHash cs (IM.insertWith (\new old -> old ++ new) (hashKey (floorI (x / cs)) (floorI (y / cs))) [i] m)

-- 点を 0, 1, 2, … の順に全部入れたハッシュ
hashBuild :: Double -> U.Vector Double -> U.Vector Double -> SHash
hashBuild cs xs ys =
  let n = U.length xs
      ins m i = IM.insertWith (++) (hashKey (floorI (U.unsafeIndex xs i / cs)) (floorI (U.unsafeIndex ys i / cs))) [i] m
  in SHash cs (foldl' ins IM.empty [n - 1, n - 2 .. 0])

-- (x, y) から r 以内かもしれない点の番号を、p5.js 版と同じ順に左たたみ込み（距離は呼ぶ側で確かめる）
hashFold :: SHash -> Double -> Double -> Double -> (b -> Int -> b) -> b -> b
hashFold (SHash cs m) x y r f z0 =
  let x0 = floorI ((x - r) / cs)
      x1 = floorI ((x + r) / cs)
      y0 = floorI ((y - r) / cs)
      y1 = floorI ((y + r) / cs)
      goX !z ix | ix > x1 = z
                | otherwise = goX (goY z ix y0) (ix + 1)
      goY !z ix iy | iy > y1 = z
                   | otherwise = goY (case IM.lookup (hashKey ix iy) m of
                                        Nothing -> z
                                        Just ids -> foldl' f z ids) ix (iy + 1)
  in goX z0 x0

-- r 以内でいちばん近い点 →（番号, 距離）。なければ (−1, ∞)。同じ距離なら小さい番号
nearestIn :: SHash -> (Int -> Double) -> (Int -> Double) -> Double -> Double -> Double -> (Int, Double)
nearestIn h xOf yOf x y r =
  let step (!best, !bd) i = let d = hypot (xOf i - x) (yOf i - y)
                            in if d <= bd && (best < 0 || d < bd || i < best) then (i, d) else (best, bd)
      (b, dd) = hashFold h x y r step (-1, r)
  in if b < 0 then (-1, 1 / 0) else (b, dd)

-- ---- 空間コロニゼーション：引きつける点（葉の位置）に向かって枝が伸び、枝の先が近くまで来た点は消える
-- ScP { 影響の半径 di, 消える半径 dk, 1 回に伸びる長さ len, 枝の点の上限 cap }
data ScP = ScP { pDi, pDk, pLen :: !Double, pCap :: !Int }

data Sc = Sc
  { scAx, scAy     :: !(U.Vector Double)  -- 引きつける点
  , scAlive        :: !(U.Vector Bool)
  , scNAlive       :: !Int
  , scNx, scNy     :: !(U.Vector Double)  -- 枝の点
  , scPar, scDepth :: !(U.Vector Int)     -- 親の番号（根は −1）、根からの段数
  , scP            :: !ScP
  , scH            :: !SHash
  , scDone         :: !Bool
  , scKills        :: [(Int, Double, Int)] -- 消えた点の記録（点の番号, 距離, そのときの枝の点の数）。新しい順
  , scAge, scIdle  :: !Int }

makeSC :: [Double] -> [Double] -> [Double] -> [Double] -> ScP -> Sc
makeSC ax ay rx ry p =
  let s0 = Sc (U.fromList ax) (U.fromList ay) (U.replicate (length ax) True) (length ax) U.empty U.empty U.empty U.empty p
              (makeHash (max 4 (pDi p / 2))) False [] 0 0
  in scAddMany s0 [ (x, y, -1) | (x, y) <- zip rx ry ]

-- 枝の点をまとめて足す（親の番号つき。親はもうある点か −1）
scAddMany :: Sc -> [(Double, Double, Int)] -> Sc
scAddMany st new =
  let n0 = U.length (scNx st)
      h = foldl' (\hh (k, (x, y, _)) -> hashAdd x y (n0 + k) hh) (scH st) (zip [0 ..] new)
  in st { scNx = scNx st U.++ U.fromList [ x | (x, _, _) <- new ], scNy = scNy st U.++ U.fromList [ y | (_, y, _) <- new ]
        , scPar = scPar st U.++ U.fromList [ q | (_, _, q) <- new ]
        , scDepth = scDepth st U.++ U.fromList [ if q < 0 then 0 else scDepth st U.! q + 1 | (_, _, q) <- new ], scH = h }

-- r 以内でいちばん近い枝の点（空間ハッシュで）→ (番号, 距離)。xOf yOf = 番号 → 座標
scNearestBy :: SHash -> (Int -> Double) -> (Int -> Double) -> Double -> Double -> Double -> (Int, Double)
scNearestBy h xOf yOf x y r =
  let rr = r * r
      step (!best, !bd) i = let d2 = sq (xOf i - x) + sq (yOf i - y)
                            in if d2 <= rr && (d2 < bd || (d2 == bd && i < best)) then (i, d2) else (best, bd)
      (b, bd') = hashFold h x y r step (-1, 1 / 0)
  in (b, sqrt bd')

sq :: Double -> Double
sq v = v * v

scNearest :: Sc -> Double -> Double -> Double -> (Int, Double)
scNearest st = scNearestBy (scH st) (U.unsafeIndex (scNx st)) (U.unsafeIndex (scNy st))

-- 1 回ぶん育てる → (状態, 増えた枝の点の数)
scStep :: Sc -> (Sc, Int)
scStep st
  | scDone st = (st, 0)
  | otherwise =
      let p = scP st
          n0 = U.length (scNx st)
          nxv = scNx st
          nyv = scNy st
          na = U.length (scAx st)
          -- 1. 葉の点ごとに、いちばん近い枝の点を探す。枝の先が届いた点は消える（記録も残す）
          visit (dead, kills, pulls) a
            | not (U.unsafeIndex (scAlive st) a) = (dead, kills, pulls)
            | i < 0 = (dead, kills, pulls)
            | d <= pDk p = (a : dead, (a, d, n0) : kills, pulls)
            | otherwise = (dead, kills, (i, (axa - U.unsafeIndex nxv i) / d, (aya - U.unsafeIndex nyv i) / d) : pulls)
            where axa = U.unsafeIndex (scAx st) a
                  aya = U.unsafeIndex (scAy st) a
                  (i, d) = scNearest st axa aya (pDi p)
          (dead, kills', pullsRev) = foldl' visit ([], scKills st, []) [0 .. na - 1]
          nKilled = length dead
          pulls = reverse pullsRev
          alive1 = scAlive st U.// [ (a, False) | a <- dead ]
          nAlive1 = scNAlive st - nKilled
          sx = U.accum (+) (U.replicate n0 0) [ (i, vx) | (i, vx, _) <- pulls ]
          sy = U.accum (+) (U.replicate n0 0) [ (i, vy) | (i, _, vy) <- pulls ]
          cnt = U.accum (+) (U.replicate n0 (0 :: Int)) [ (i, 1) | (i, _, _) <- pulls ]
          -- 2. 引っぱられた枝の点から、その向きに len だけ伸ばす（足した点もすぐ近さの判定に使う）
          grow (h, nm, new, k) i
            | n0 + k >= pCap p || U.unsafeIndex cnt i == 0 = (h, nm, new, k)
            | l < 1e-6 = (h, nm, new, k)                                                     -- 反対向きの点どうしが打ち消したら、伸ばさない
            | fst (scNearestBy h xOf yOf x y (pLen p * 0.3)) >= 0 = (h, nm, new, k)          -- すでに同じ場所に点がある（行ったり来たり）→ 足さない
            | otherwise = (hashAdd x y (n0 + k) h, IM.insert (n0 + k) (x, y) nm, (x, y, i) : new, k + 1)
            where vx = U.unsafeIndex sx i
                  vy = U.unsafeIndex sy i
                  l = hypot vx vy
                  x = U.unsafeIndex nxv i + (pLen p * vx) / l
                  y = U.unsafeIndex nyv i + (pLen p * vy) / l
                  xOf j = if j < n0 then U.unsafeIndex nxv j else fst (IM.findWithDefault (0, 0) j nm)
                  yOf j = if j < n0 then U.unsafeIndex nyv j else snd (IM.findWithDefault (0, 0) j nm)
          (h1, _, newRev, added1) = foldl' grow (scH st, IM.empty, [], 0 :: Int) [0 .. n0 - 1]
          new = reverse newRev
          st2 = st { scNx = nxv U.++ U.fromList [ x | (x, _, _) <- new ], scNy = nyv U.++ U.fromList [ y | (_, y, _) <- new ]
                   , scPar = scPar st U.++ U.fromList [ q | (_, _, q) <- new ]
                   , scDepth = scDepth st U.++ U.fromList [ U.unsafeIndex (scDepth st) q + 1 | (_, _, q) <- new ]
                   , scH = h1, scAlive = alive1, scNAlive = nAlive1, scKills = kills' }
          -- 3. まだどの点にも届かない → いちばん新しい先端を、点のまん中へ伸ばす（幹）
          (st3, added2) =
            if null pulls && nAlive1 > 0 && U.length (scNx st2) < pCap p then
              let (mx, my, c) = foldl' (\(u, v, m) a -> if U.unsafeIndex alive1 a then (u + U.unsafeIndex (scAx st) a, v + U.unsafeIndex (scAy st) a, m + 1) else (u, v, m)) (0, 0, 0 :: Int) [0 .. na - 1]
                  t = U.length (scNx st2) - 1
                  tx = U.unsafeIndex (scNx st2) t
                  ty = U.unsafeIndex (scNy st2) t
                  l = hypot (mx / i2d c - tx) (my / i2d c - ty)
              in if l > 1e-6 then (scAddMany st2 [(tx + (pLen p * (mx / i2d c - tx)) / l, ty + (pLen p * (my / i2d c - ty)) / l, t)], 1) else (st2, 0)
            else (st2, 0)
          added = added1 + added2
          idle = if added > 0 || nKilled > 0 then 0 else scIdle st + 1
          done = nAlive1 == 0 || U.length (scNx st3) >= pCap p || idle > 20          -- ★ 止まる：点がなくなった・上限・もう伸びない
      in (st3 { scAge = scAge st + 1, scIdle = idle, scDone = done }, added)

-- 枝の太さ：その先にある点の数（パイプのように、先の枝を全部まとめた太さ）
scThick :: Sc -> U.Vector Double
scThick st = U.create $ do
  let n = U.length (scNx st)
  w <- UM.replicate n 1
  forM_ [n - 1, n - 2 .. 0] $ \i -> do
    let q = U.unsafeIndex (scPar st) i
    when (q >= 0) $ do { wi <- UM.read w i; UM.modify w (+ wi) q }
  pure w

scHash :: Sc -> Word32
scHash st = foldl' (\h i -> hashInts (hashInts (hashInts h (q6 (scNx st U.! i))) (q6 (scNy st U.! i))) (scPar st U.! i)) hashStart [0 .. U.length (scNx st) - 1]

-- 消えた点はどれも、消えたときにあった枝の点のどれかから dk 以内（総当たりで確かめる）
scKillsOk :: Sc -> Bool
scKillsOk st = not (null (scKills st)) && all ok (scKills st)
  where ok (a, d, n0) = let ax = scAx st U.! a
                            ay = scAy st U.! a
                            m = foldl' min (1 / 0) [ hypot (scNx st U.! i - ax) (scNy st U.! i - ay) | i <- [0 .. n0 - 1] ]
                        in m <= pDk (scP st) + 1e-9 && abs (m - d) <= 1e-9

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- クリーム色の台紙にうすい方眼（32 ピクセルごと）
paperBoard :: Env -> Picture
paperBoard env =
  let w = envW env
      h = envH env
      grid = [ Line [(x, 0), (x, h)] | k <- [0 .. floor (w / 32) :: Int], let x = i2f k * 32 ]
          ++ [ Line [(0, y), (w, y)] | k <- [0 .. floor (h / 32) :: Int], let y = i2f k * 32 ]
  in Pictures [Color (col bgc) (rectTL 0 0 w h), Color (col gridc) (Pictures grid)]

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
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (say t 30 38 22 (col ink) : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])

-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w。1 以下は細い線）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> if w <= 1 then Line pts else thickPath w pts
  _ -> Blank

-- 画素の道具（画面の道具のつづき）：小さな画像を配列で計算して、拡大して描く（たくさんの四角を 1 つずつ描くより速い）
-- pixPic iw ih f：iw × ih の画像（f x y = その画素の色 0〜255）。データが変わったときだけ作り直して World にしまう
pixPic :: Int -> Int -> (Int -> Int -> RGB) -> Picture
pixPic iw ih f = let q v = fromIntegral (c8 v) in pixelImage iw ih 1 (\i j -> let (r, g, b) = f i j in (q r, q g, q b))

-- 作っておいた iw × ih の画像を、左上 (x, y)・大きさ w × h で置く
placePix :: Float -> Float -> Float -> Float -> Int -> Int -> Picture -> Picture
placePix x y w h iw ih img = Translate (x + w / 2) (y + h / 2) (Scale (w / i2f iw) (negate (h / i2f ih)) img)

-- 閉じた多角形の中（偶奇の規則）を iw × ih のマスで塗った印。1 マスは k ピクセル、(ox, oy) が左上
-- （gloss の Polygon はへこんだ形を正しく塗れないので、行ごとに辺との交点を求めて塗る）
polyMask :: Int -> Int -> Double -> Double -> Double -> [(Double, Double)] -> U.Vector Bool
polyMask iw ih k ox oy pts = runST $ do
  m <- UM.replicate (iw * ih) False
  let es = zip pts (drop 1 pts ++ take 1 pts)
  forM_ [0 .. ih - 1] $ \j -> do
    let y = oy + (i2d j + 0.5) * k
        xs = sortBy compare [ x1 + (y - y1) * (x2 - x1) / (y2 - y1) | ((x1, y1), (x2, y2)) <- es, (y1 > y) /= (y2 > y) ]
        spans (a : b : more) = (a, b) : spans more
        spans _ = []
    forM_ (spans xs) $ \(a, b) -> do
      let i0 = max 0 (ceiling ((a - ox) / k - 0.5))
          i1 = min (iw - 1) (floor ((b - ox) / k - 0.5))
      forM_ [i0 .. i1] $ \i -> UM.write m (j * iw + i) True
  U.unsafeFreeze m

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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col leaf else col coral)
