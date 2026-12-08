-- ============================================
-- 81-05 言葉の指示を実行する ─ 作品を「言葉の指示」として書き、それを実行する人（ここではプログラム）が描く。
-- 1960 年代の終わりには、指示に基づく壁画や、指示を作品とする考え方が広がった。ここでは自作の短い指示を 6 つ用意した。
-- プログラムは指示を 1 文ずつ解釈して、決めていないところ（どの点か・どの長さか）を乱数で決める。だから同じ指示でも種ごとに違う絵になる
-- 操作：1〜6 指示をえらぶ / N 新しい種 / S 画像を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortBy)
import Data.Ord (comparing)
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32)
import Numeric (floatToDigits, showHex)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import qualified Data.Set as Set
-- ★ 指示の文（書きかえたら、下の interpret も合わせて）。画面の文字は ASCII だけなので英語で書く
-- 1. 上の辺の点から下の辺の点へ 20 本の線を引く。線は交わってよい。
-- 2. 中心から外へ 24 本の線を引く。長さはばらばらに。ただし枠の外には出ない。
-- 3. 重ならない円を 30 個かく。大きさは自由。
-- 4. 左の辺から右の辺へ 12 本の波線を引く。下の線ほど波を高く。
-- 5. 8 個の点をえらび、すべての 2 点を直線で結ぶ。
-- 6. 正方形を 4 つに分け、それぞれに向きのちがう平行線を 10 本ずつ引く。
texts :: [String]
texts =
  [ "Draw 20 lines from points on the top edge to points on the bottom edge. Lines may cross."
  , "Draw 24 lines outward from the center. Vary their lengths, but never leave the frame."
  , "Draw 30 circles that do not overlap. Any size."
  , "Draw 12 wavy lines from the left edge to the right edge. The lower the line, the higher the wave."
  , "Choose 8 points and join every pair of them with a straight line."
  , "Divide the square into 4 parts and draw 10 parallel lines in each, each part in a different direction." ]

-- 右下の一覧に出す短い題
shortTexts :: [String]
shortTexts = [ "20 lines from top to bottom", "24 rays from the center, inside the frame", "30 circles that do not overlap"
             , "12 waves, higher further down", "8 points, join every pair", "4 parts, 10 parallels each" ]

sz :: Double
sz = 560                                      -- 絵の大きさ

ax, ay :: Float
ax = 50                                       -- 絵の位置
ay = 120

data World = World
  { wSeed  :: !Int
  , wWhich :: !Int
  , wArt   :: [[V2]]
  , wMini  :: [[[V2]]]                        -- 同じ指示・ちがう種の 3 枚
  , wTest  :: [(String, Bool)] }

remake :: World -> World
remake w = w { wArt = interpret (wWhich w) (wSeed w) sz, wMini = [ interpret (wWhich w) (wSeed w + d) 170 | d <- [1, 2, 3] ] }

main :: IO ()
main = runSketch (sketch "81-05 Instruction art" (remake (World 1 0 [] [] [])))
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure (remake (World 1 0 [] [] selfTest))
  , skDraw  = draw
  , skEvent = event }

-- ---- 指示の解釈：指示の番号と種 → 折れ線のリスト（座標は 0〜s の正方形の中）
interpret :: Int -> Int -> Double -> [[V2]]
interpret k sd s = withSeed (sd * 31 + k) body
  where
    body = case k of
      0 -> replicateR 20 (do { a <- rnd; b <- rnd; pure [(a * s, 0), (b * s, s)] })
      1 -> replicateR 24 $ do
        a <- (* (2 * pi)) <$> rnd
        let c = cos a
            d = sin a
            tmax = min (if abs c > 1e-12 then s / 2 / abs c else 1 / 0) (if abs d > 1e-12 then s / 2 / abs d else 1 / 0)   -- 枠に当たるまでの長さ
        l <- (* tmax) <$> rndRange 0.2 1
        pure [(s / 2, s / 2), (s / 2 + l * c, s / 2 + l * d)]
      2 -> do
        let go cs tries
              | length cs >= 30 || tries >= (20000 :: Int) = pure (reverse cs)
              | otherwise = do
                  r <- (* (1 - i2d (length cs) / 45)) <$> rndRange 8 70
                  x <- rndRange r (s - r)
                  y <- rndRange r (s - r)
                  if all (\(qx, qy, qr) -> hypot (qx - x) (qy - y) >= qr + r + 2) cs then go ((x, y, r) : cs) (tries + 1) else go cs (tries + 1)
        cs <- go [] 0
        pure [ [ (qx + qr * cos (i2d j * pi / 32), qy + qr * sin (i2d j * pi / 32)) | j <- [0 .. 64 :: Int] ] | (qx, qy, qr) <- cs ]
      3 -> mapM (\i -> do
        let y0 = ((i2d i + 0.5) / 12) * s
            amp = (s / 26) * i2d (i + 1) / 12
        f <- (1 +) <$> rndInt 4
        ph <- (* (2 * pi)) <$> rnd
        pure [ (x, y0 + amp * sin ((2 * pi * i2d f * x) / s + ph)) | j <- [0 .. 120 :: Int], let x = (i2d j / 120) * s ]) [0 .. 11 :: Int]
      4 -> do
        pts <- replicateR 8 (do { x <- rndRange 0.05 0.95; y <- rndRange 0.05 0.95; pure (x * s, y * s) })
        pure [ [p, q] | (i, p) <- zip [0 :: Int ..] pts, (j, q) <- zip [0 ..] pts, j > i ]
      5 -> do
        -- 4 つの向きを並べかえる（どれも違う向き）
        ang <- foldlR (\as i -> do { j <- rndInt (i + 1); pure (swapL i j as) }) [0, 45, 90, 135] [3, 2, 1]
        concat <$> mapM (\qd -> do
          let x0 = i2d (qd `mod` 2) * (s / 2)
              y0 = i2d (qd `div` 2) * (s / 2)
              h = s / 2
              a = (at' ang qd 0 * pi) / 180
              ux = cos a
              uy = sin a
              span' = h * (abs ux + abs uy)
          off <- rndRange (-0.2) 0.2
          -- 向き a の平行線を、区画の中心から垂直方向にずらして 10 本。区画で切る
          pure [ sg | i <- [0 .. 9 :: Int]
                    , let o = ((i2d i + 0.5 + off) / 10 - 0.5) * span' * 0.9
                    , let cx = x0 + h / 2 - uy * o
                    , let cy = y0 + h / 2 + ux * o
                    , Just sg <- [clipSeg (cx - ux * 2 * h) (cy - uy * 2 * h) (cx + ux * 2 * h) (cy + uy * 2 * h) (x0 + 6) (y0 + 6) (x0 + h - 6) (y0 + h - 6)] ]) [0 .. 3 :: Int]
      _ -> pure []
    swapL i j xs = let vi = at' xs i 0
                       vj = at' xs j 0
                   in [ if n == i then vj else if n == j then vi else v | (n, v) <- zip [0 ..] xs ]

-- 線分を長方形で切る（リャン＝バースキー法）。外なら Nothing
clipSeg :: Double -> Double -> Double -> Double -> Double -> Double -> Double -> Double -> Maybe [V2]
clipSeg x1 y1 x2 y2 l t r b =
  let dx = x2 - x1
      dy = y2 - y1
      go (u0, u1) (p, q)
        | abs p < 1e-12 = if q < 0 then Nothing else Just (u0, u1)
        | p < 0 = Just (max u0 (q / p), u1)
        | otherwise = Just (u0, min u1 (q / p))
      res = foldl' (\acc pq -> acc >>= \uu -> go uu pq) (Just (0, 1)) (zip [-dx, dx, -dy, dy] [x1 - l, r - x1, y1 - t, b - y1])
  in case res of
       Just (u0, u1) | u0 < u1 -> Just [(x1 + u0 * dx, y1 + u0 * dy), (x1 + u1 * dx, y1 + u1 * dy)]
       _ -> Nothing

draw :: Env -> World -> Picture
draw env w = view env
  [ paperBoard env
  , hudTitle env "Instruction art: what the instruction leaves open is decided by chance"
      "1-6 choose an instruction   N new seed   S save image"
  , Color (col panelc) (rectTL ax ay szf szf)
  , Color (col ink) (strokePolys ax ay 1 1.5 (wArt w))
  , Color (col linec) (frameTL 1 ax ay szf szf)
  , memo ("instruction " ++ show (wWhich w + 1) ++ "   seed " ++ show (wSeed w) ++ "   hash " ++ hex8 (hashPolys (wArt w))) ax (ay + szf + 24) ink 14
  , panelBox rx ay (1240 - rx) 210
  , memo ("instruction " ++ show (wWhich w + 1)) (rx + 20) (ay + 34) redc 18
  , Pictures [ memo ln (rx + 20) (ay + 76 + i2f i * 32) ink 22 | (i, ln) <- zip [0 :: Int ..] (take 4 (wrapText ((1240 - rx - 40) / 1.2) 22 (at' texts (wWhich w) ""))) ]
  , memo ("same instruction, other seeds (" ++ show (wSeed w + 1) ++ ", " ++ show (wSeed w + 2) ++ ", " ++ show (wSeed w + 3) ++ ")") rx (ay + 250) ink 15
  , Pictures [ Pictures [ Color (col panelc) (rectTL x (ay + 262) 170 170), Color (col ink) (strokePolys x (ay + 262) 1 1 m), Color (col linec) (frameTL 1 x (ay + 262) 170 170) ]
             | (i, m) <- zip [0 :: Int ..] (wMini w), let x = rx + i2f i * 188 ]
  , memo "the other instructions" rx (ay + 470) ink 15
  , Pictures [ memo (show (i + 1) ++ ". " ++ s) rx (ay + 494 + i2f i * 22) (if i == wWhich w then redc else dimc) 14 | (i, s) <- zip [0 :: Int ..] shortTexts ]
  , drawSelfTest env (wTest w) ]
  where
    szf = f2 sz
    rx = ax + szf + 50

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (Char c) Down _ _
    | c >= '1' && c <= '6' -> pure (remake w { wWhich = fromEnum c - fromEnum '1' })
    | c == 'n' || c == 'N' -> pure (remake w { wSeed = wSeed w + 1 })
    | c == 's' || c == 'S' -> saveSvg ("instruction_" ++ show (wWhich w + 1) ++ "_" ++ show (wSeed w)) env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 1〜6 の指示を声に出して読み、自分なら紙にどう描くか考えてから、プログラムの絵を見よう
-- 2. 指示 1 の「20 本」を「上の辺の左半分から下の辺の右半分へ」に変えてみよう（interpret の 0 -> の行）
-- 3. 自分の指示を 7 番目として texts に足し、interpret に 6 -> の場合を書こう
-- 4. 友だちに指示だけを渡して紙に描いてもらい、プログラムの絵とくらべよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let s = 500
      okHash = and [ hashPolys (interpret k 4 s) == hashPolys (interpret k 4 s) && hashPolys (interpret k 4 s) /= hashPolys (interpret k 5 s) | k <- [0 .. 5] ]
      a = interpret 0 4 s
      okA = length a == 20 && all (\p -> case p of { [(x0, y0), (_, y1)] -> y0 == 0 && y1 == s && x0 >= 0 && x0 <= s; _ -> False }) a
      b = interpret 1 4 s
      okB = length b == 24 && all (\p -> case p of { [(x0, _), (x1, y1)] -> x0 == s / 2 && x1 >= -1e-9 && x1 <= s + 1e-9 && y1 >= -1e-9 && y1 <= s + 1e-9; _ -> False }) b
      circ p = let q = take 64 p
                   cx = sumOf (map fst q) / 64
                   cy = sumOf (map snd q) / 64
                   (x0, y0) = headOr (0, 0) p
               in (cx, cy, hypot (x0 - cx) (y0 - cy))
      css = [ map circ (interpret 2 sd s) | sd <- [1 .. 5 :: Int] ]
      n3 = sum (map length css)
      ok3 = all (\cs -> length cs == 30 && and [ hypot (x1 - x2) (y1 - y2) >= r1 + r2 | (i, (x1, y1, r1)) <- zip [0 :: Int ..] cs, (j, (x2, y2, r2)) <- zip [0 ..] cs, j > i ]) css
      f = interpret 5 4 s
      quad p = case p of
        [(xa, ya), (xb, yb)] -> (if xa + xb < s then 0 else 1, if ya + yb < s then 0 else 1 :: Int)
        _ -> (0, 0)
      okq = length f == 40 && and [ x >= i2d qx * s / 2 - 1e-9 && x <= i2d (qx + 1) * s / 2 + 1e-9 && y >= i2d qy * s / 2 - 1e-9 && y <= i2d (qy + 1) * s / 2 + 1e-9
                                  | p <- f, let (qx, qy) = quad p, (x, y) <- p ]
      angOf p = case p of
        [(xa, ya), (xb, yb)] -> jsRound ((atan2 (yb - ya) (xb - xa) * 180) / pi + 360) `mod` 180
        _ -> 0
      dirs = Set.fromList [ (qx + 2 * qy, angOf p) | p <- f, let (qx, qy) = quad p ]
  in [ ("6 つの指示とも、同じ種なら同じ絵（指紋が同じ）、種を変えると違う絵", okHash)
     , ("指示 1：線は 20 本で、どれも上の辺（y = 0）から下の辺（y = " ++ show (round s :: Int) ++ "）へ", okA)
     , ("指示 2：中心から 24 本、どの線の先も枠の中", okB)
     , ("指示 3：5 つの種で、円はどれもちょうど 30 個、どの 2 つも重ならない（中心の距離 ≥ 半径の和）", ok3 && n3 == 150)
     , ("指示 5：8 点のすべての組 = 8·7/2 = 28 本", length (interpret 4 4 s) == 28)
     , ("指示 6：平行線は 4 区画 × 10 本 = 40 本、どれも自分の区画の中、区画ごとに向きが 1 つで 4 つとも違う"
       , okq && Set.size dirs == 4 && Set.size (Set.map snd dirs) == 4) ]

-- ==================================================
-- ここから下は「ペンと方眼紙の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（方眼紙とペン：うすいクリーム色の紙、紺に近い黒のインク、プロッタの赤と青緑）
type RGB = (Float, Float, Float)

bgc, ink, redc, teal, ochre, plum, skyb, dimc, panelc, linec, gridc :: RGB
bgc = (246, 243, 234)                         -- 紙の色
ink = (30, 36, 58)                            -- インク（紺に近い黒）
redc = (206, 58, 46)                           -- プロッタの赤
teal = (14, 122, 126)                         -- 青緑
ochre = (190, 132, 20)
plum = (118, 70, 140)
skyb = (52, 110, 190)
dimc = (98, 104, 120)
panelc = (252, 250, 244)
linec = (178, 188, 202)
gridc = (218, 228, 238)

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

-- ---- 絵の「指紋」：折れ線の座標を 1e-6 に丸めた整数から作る 32 ビットのハッシュ（同じ種 → 同じ指紋）
hashMix :: Word32 -> Word32 -> Word32
hashMix h v = (h `xor` v) * 16777619

-- 1 つの数を混ぜる：round(x × 1e6) の下の 32 ビットと上の部分
hashNum :: Word32 -> Double -> Word32
hashNum h x =
  let v = if isFin x then floor (x * 1e6 + 0.5) :: Integer else 0
      lo = fromIntegral (v `rem` 4294967296) :: Word32
      hi = fromIntegral (v `div` 4294967296) :: Word32
  in hashMix (hashMix h lo) hi

hashPolys :: [[V2]] -> Word32
hashPolys = foldl' (\h p -> foldl' (\h1 (x, y) -> hashNum (hashNum h1 x) y) (hashMix h (fromIntegral (length p))) p) 2166136261

hashNums :: [Double] -> Word32
hashNums = foldl' hashNum 2166136261

hex8 :: Word32 -> String
hex8 h = let s = showHex h "" in replicate (8 - length s) '0' ++ s

-- ---- 折れ線の道具：折れ線 = 点 (x, y) のリスト。絵 = 折れ線のリスト（ペンを下ろして、動かして、上げる）
polyLen :: [V2] -> Double
polyLen p = sumOf [ hypot (x1 - x0) (y1 - y0) | ((x0, y0), (x1, y1)) <- zip p (drop 1 p) ]

polysLen :: [[V2]] -> Double
polysLen ps = sumOf (map polyLen ps)

-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w。1 以下は細い線）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> if w <= 1 then Line pts else thickPath w pts
  _ -> Blank

-- 折れ線をまとめて描く：位置 (ox, oy)、倍率 sc、太さ w
strokePolys :: Float -> Float -> Float -> Float -> [[V2]] -> Picture
strokePolys ox oy sc w ps = Pictures [ polyline w [ (ox + sc * f2 x, oy + sc * f2 y) | (x, y) <- p ] | p <- ps ]

-- 角を丸める（チャイキン法）：各辺を 1/4 と 3/4 で切る。両端の点はそのまま
chaikin :: [V2] -> Int -> [V2]
chaikin p it
  | it <= 0 || length p < 3 = p
  | otherwise =
      let q = [ c | ((ax, ay), (bx, by)) <- zip p (drop 1 p), c <- [(0.75 * ax + 0.25 * bx, 0.75 * ay + 0.25 * by), (0.25 * ax + 0.75 * bx, 0.25 * ay + 0.75 * by)] ]
      in chaikin (take 1 p ++ q ++ [lastOr (0, 0) p]) (it - 1)

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- 紙にうすい方眼（20 px ごと。100 px ごとの線は濃く）
paperBoard :: Env -> Picture
paperBoard env =
  let w = envW env
      h = envH env
      xs = [ i2f k * 20 | k <- [0 .. floor (w / 20) :: Int] ]
      ys = [ i2f k * 20 | k <- [0 .. floor (h / 20) :: Int] ]
      strong v = (round v :: Int) `mod` 100 == 0
  in Pictures [ Color (col bgc) (rectTL 0 0 w h)
              , Color (colA 120 gridc) (Pictures ([ Line [(x, 0), (x, h)] | x <- xs, not (strong x) ] ++ [ Line [(0, y), (w, y)] | y <- ys, not (strong y) ]))
              , Color (col gridc) (Pictures ([ Line [(x, 0), (x, h)] | x <- xs, strong x ] ++ [ Line [(0, y), (w, y)] | y <- ys, strong y ])) ]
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

-- p5.js 版の memo(s, x, y, 色, 大きさ)：左揃え・BASELINE（大きさは 14 より小さくしない）
memo :: String -> Float -> Float -> RGB -> Float -> Picture
memo s x y c sz = say s x y (max 14 sz) (col c)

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
drawSelfTest env rs = drawSelfTestAt (envW env - 210) (envH env - 14) rs

drawSelfTestAt :: Float -> Float -> [(String, Bool)] -> Picture
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col teal else col redc)
