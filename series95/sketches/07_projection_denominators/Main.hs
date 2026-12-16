-- ============================================
-- 07 射影すると分母が出る ─ 整数のベクトル v を、整数のベクトル b の張る直線に射影すると、(v·b / b·b)·b となり、成分は分数になる。
-- 分母は b·b（部分格子のグラム行列式）を割り切る。b が 2 本以上のときも同じで、分母は「内積の表」の行列式を割り切る。
-- 【古典】射影の公式とクラメルの公式。【読み】Eto の解説では、テータの塔の証明は整数のベクトルを「リフトの空間」に射影するので分母が現れ、
-- それをガロア・コホモロジーで抑える、と説明されている（「費用の管理」）。これは分母が出るしくみだけの模型。
-- 証明の比較は Eto の解説（2026-12-13）による読み方。どちらが優れているかは述べない
-- 画面の文字は英語（gloss の文字は ASCII だけなので）
-- 操作：b と v の先をドラッグ（格子点に吸いつく）　N 3 次元の例を変える　R はじめにもどす　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2, blue, orange)
import Control.Exception (evaluate)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl', sortBy)
import Data.Ord (comparing)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32, Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import Data.Ratio (numerator, denominator, (%))

cell7 :: Float
cell7 = 44                                    -- ★ 格子の 1 目盛り（ピクセル）

b0, v0 :: (Int, Int)
b0 = (3, 1)                                   -- ★ はじめの b
v0 = (1, 3)                                   -- ★ はじめの v

-- 射影の結果：P v の成分（分数）、グラム行列式、係数
data Proj = Proj { prVec :: [Rational], prDetG :: Integer, prCoef :: [Rational] }

-- 3 次元の例：独立な 2 本と v
data Ex = Ex { exRows :: [[Integer]], exV :: [Integer], exPr :: Proj }

data World = World
  { wB, wV   :: !(Int, Int)
  , wDrag    :: !Int                          -- 0 = b、1 = v、−1 = なし
  , wSeed    :: !Int
  , wEx      :: Ex
  , wTest    :: [(String, Bool)] }

world0 :: World
world0 = World b0 v0 (-1) 1 (makeExample7 1) []

main :: IO ()
main = runSketch (sketch "95-07 Projection denominators" world0)
  { skBack  = col paperc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \_ _ w -> pure w
  , skDraw  = draw
  , skEvent = event }

origin7 :: Env -> (Float, Float)
origin7 env = (i2f (jsRound (realToFrac ((envW env - 450) / 2))), i2f (jsRound (realToFrac (envH env / 2 + 40))))

toScreen7 :: Env -> Float -> Float -> (Float, Float)
toScreen7 env x y = let (ox, oy) = origin7 env in (ox + x * cell7, oy - y * cell7)

dotB :: [Integer] -> [Integer] -> Integer
dotB a b = sum (zipWith (*) a b)

-- v を、行ベクトル rows（独立）の張る空間に射影する。G·c = (rows·v) をクラメルの公式で解き、P v = Σ c_i·rows_i（成分は分数）
projectExact :: [[Integer]] -> [Integer] -> Proj
projectExact rows v =
  let g = gramB rows
      dG = detB g
      k = length rows
      rhs = map (`dotB` v) rows
      cs = [ fr (detB [ [ if j == i then at' rhs a 0 else x | (j, x) <- zip [0 ..] r ] | (a, r) <- zip [0 ..] g ]) dG | i <- [0 .. k - 1] ]
      out = [ sum [ c * fromIntegral (at' r j 0) | (c, r) <- zip cs rows ] | j <- [0 .. length v - 1] ]
  in Proj out dG cs

-- 線分を長方形 (x0, y0)〜(x1, y1) の中だけに切る（リャン–バースキー）
clipSeg :: (Float, Float) -> (Float, Float) -> (Float, Float) -> (Float, Float) -> Maybe ((Float, Float), (Float, Float))
clipSeg (xa, ya) (xb, yb) (px, py) (qx, qy) =
  let dx = qx - px
      dy = qy - py
      edges = [(negate dx, px - xa), (dx, xb - px), (negate dy, py - ya), (dy, yb - py)]
      step Nothing _ = Nothing
      step (Just (t0, t1)) (pp, qq)
        | pp == 0 = if qq < 0 then Nothing else Just (t0, t1)
        | pp < 0 = let r = qq / pp in if r > t1 then Nothing else Just (max t0 r, t1)
        | otherwise = let r = qq / pp in if r < t0 then Nothing else Just (t0, min t1 r)
  in case foldl' step (Just (0, 1)) edges of
       Just (t0, t1) | t0 < t1 -> Just ((px + t0 * dx, py + t0 * dy), (px + t1 * dx, py + t1 * dy))
       _ -> Nothing

-- 分母の最小公倍数
lcmDen :: [Rational] -> Integer
lcmDen = foldl' (\l f -> lcm l (denominator f)) 1

-- 3 次元の例：独立な 2 本と v（種つき）
makeExample7 :: Int -> Ex
makeExample7 seed = withSeed (7000 + seed) (go (0 :: Int))
  where
    go t | t >= 100 = let rows = [[1, 0, 1], [0, 1, 1]]; v = [1, 2, 0] in pure (Ex rows v (projectExact rows v))
         | otherwise = do
             rows <- replicateR 2 (replicateR 3 (fmap fromIntegral (rndIntIn (-3) 3)))
             v <- replicateR 3 (fmap fromIntegral (rndIntIn (-4) 4))
             if detB (gramB rows) /= 0 then pure (Ex rows v (projectExact rows v)) else go (t + 1)

showT :: [Integer] -> String
showT xs = joinWith "," (map show xs)

draw :: Env -> World -> Picture
draw env w = view env
  ( [ paperBg env
    , hudTitle env "Projection makes denominators: they divide the Gram determinant" "Drag the tips of b and v (snap to lattice points)    N: change the 3D example    R: reset    S: save (SVG)"
    , tierLine env "[classical] projection formula   [reading] bounding these denominators is the \"cost control\" (Eto: the real proof uses Galois cohomology)" ]
  ++ [ Color (col linec) (circleAt (ox + i2f i * cell7) (oy - i2f j * cell7) 4) | i <- [-nx .. nx], j <- [-ny .. ny] ]
  ++ [ panelBox rx ry 400 (envH env - ry - 50) ]
  ++ planePics
  -- 3 次元の例（数だけ）
  ++ [ Color (col linec) (Line [(rx + 16, y - 20), (rx + 384, y - 20)])
     , note "3D example (N changes it):" (rx + 16) y ink 15
     , note "projection to the plane of b1, b2" (rx + 16) (y + 22) ink 14
     , note ("b1 = (" ++ showT (at' (exRows ex) 0 []) ++ ")   b2 = (" ++ showT (at' (exRows ex) 1 []) ++ ")") (rx + 16) (y + 48) ink 14
     , note ("v = (" ++ showT (exV ex) ++ ")") (rx + 16) (y + 70) cobalt 14
     , note ("P v = (" ++ joinWith ", " (map frStr (prVec (exPr ex))) ++ ")") (rx + 16) (y + 94) madder 15
     , note ("Gram det = " ++ show (prDetG (exPr ex))) (rx + 16) (y + 118) okc 14
     , note ("lcm of denominators = " ++ show l3 ++ " " ++ (if prDetG (exPr ex) `mod` l3 == 0 then "OK" else "x")) (rx + 16) (y + 140) okc 14
     , paraP "Unless we can bound in advance how large the denominators can get, the argument \"an integer, so >= 1\" (06) cannot be used." (rx + 16) (y + 170) 368 dimc 14 19
     , drawSelfTest env (wTest w) ] )
  where
    (ox, oy) = origin7 env
    nx = floor ((envW env - 460) / cell7 / 2) :: Int
    ny = floor ((envH env - 220) / cell7 / 2) :: Int
    (bx, by) = wB w
    (vx, vy) = wV w
    rx = envW env - 430
    ry = 110
    y = ry + 240
    ex = wEx w
    l3 = lcmDen (prVec (exPr ex))
    planePics
      | bx == 0 && by == 0 =
          let (svx, svy) = toScreen7 env (i2f vx) (i2f vy)
          in [ note "b = (0, 0) does not fix a line. Move b" (rx + 16) (ry + 40) badc 15
             , Color (col cobalt) (circleAt svx svy 11), Color (col ink) (circleAt ox oy 11) ]
      | otherwise =
          let pr = projectExact [[fromIntegral bx, fromIntegral by]] [fromIntegral vx, fromIntegral vy]
              px = f2 (frNum (at' (prVec pr) 0 0))
              py = f2 (frNum (at' (prVec pr) 1 0))
              l = lcmDen (prVec pr)
              far = 30
              e1 = toScreen7 env (negate (i2f bx) * far) (negate (i2f by) * far)
              e2 = toScreen7 env (i2f bx * far) (i2f by * far)
              sb@(sbx, sby) = toScreen7 env (i2f bx) (i2f by)
              sv@(svx, svy) = toScreen7 env (i2f vx) (i2f vy)
              sp@(spx, spy) = toScreen7 env px py
              divides = prDetG pr `mod` l == 0
          in [ Color (col linec) (lineW 2 a1 a2) | Just (a1, a2) <- [clipSeg (10, 100) (envW env - 440, envH env - 20) e1 e2] ]
             ++ [ Color (col ink) (circleAt qx qy 8) | t <- [-8 .. 8 :: Int], let (qx, qy) = toScreen7 env (i2f (bx * t)) (i2f (by * t)), qx > 10, qx < envW env - 440, qy > 100, qy < envH env - 20 ]
             ++ [ Color (col dimc) (dashLine 1 (fst sv) (snd sv) (fst sp) (snd sp) 4 4)
                , Color (col ink) (arrowLine 3 ox oy (fst sb) (snd sb) 12), Color (col cobalt) (arrowLine 3 ox oy svx svy 12)
                , Color (col madder) (circleAt spx spy 13), Color (col ink) (circleAt sbx sby 11), Color (col cobalt) (circleAt svx svy 11)
                , note ("b = (" ++ show bx ++ "," ++ show by ++ ")") (sbx + 12) (sby + 18) ink 14
                , note ("v = (" ++ show vx ++ "," ++ show vy ++ ")") (svx + 12) (svy - 10) cobalt 14
                , note "P v" (spx + 10) (spy + 20) madder 14
                -- パネルは点の上に描き直す（p5.js 版と同じ）
                , panelBox rx ry 400 (envH env - ry - 50)
                , note "Plane: projection to a line" (rx + 16) (ry + 28) ink 16
                , note ("b.b = " ++ show (prDetG pr) ++ "    v.b = " ++ show (dotB [fromIntegral bx, fromIntegral by] [fromIntegral vx, fromIntegral vy])) (rx + 16) (ry + 56) ink 15
                , note ("P v = (v.b / b.b) b = (" ++ frStr (at' (prVec pr) 0 0) ++ ", " ++ frStr (at' (prVec pr) 1 0) ++ ")") (rx + 16) (ry + 82) madder 14
                , note ("lcm of denominators = " ++ show l) (rx + 16) (ry + 108) (if divides then okc else badc) 15
                , note ("-> divides b.b = " ++ show (prDetG pr) ++ " " ++ (if divides then "OK" else "x")) (rx + 16) (ry + 130) (if divides then okc else badc) 15
                , paraP ("The red point can fall between the black points (multiples of b). Times " ++ show l ++ " it is a lattice point.") (rx + 16) (ry + 156) 368 dimc 14 18 ]

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (MouseButton LeftButton) Down _ pos ->
    let (mx, my) = toP5 env pos
        (pbx, pby) = toScreen7 env (i2f (fst (wB w))) (i2f (snd (wB w)))
        (pvx, pvy) = toScreen7 env (i2f (fst (wV w))) (i2f (snd (wV w)))
        db = hyp (mx - pbx) (my - pby)
        dv = hyp (mx - pvx) (my - pvy)
    in pure w { wDrag = if min db dv < 22 then (if db <= dv then 0 else 1) else -1 }
  EventMotion pos | wDrag w >= 0 ->
    let (mx, my) = toP5 env pos
        (ox, oy) = origin7 env
        q = ( clampI (jsRound (realToFrac ((mx - ox) / cell7))) (-8) 8, clampI (jsRound (realToFrac ((oy - my) / cell7))) (-6) 6 )
    in pure (if wDrag w == 0 then w { wB = q } else w { wV = q })
  EventKey (MouseButton LeftButton) Up _ _ -> pure w { wDrag = -1 }
  EventKey (Char c) Down _ _
    | c == 'n' || c == 'N' -> pure w { wSeed = wSeed w + 1, wEx = makeExample7 (wSeed w + 1) }
    | c == 'r' || c == 'R' -> pure w { wB = b0, wV = v0, wSeed = 1, wEx = makeExample7 1 }
    | c == 's' || c == 'S' -> saveSvg "projection_denominators" env (draw env w) >> pure w
  _ -> pure w
  where clampI v lo hi = max lo (min hi v)

-- ---------- やってみよう ----------
-- 1. b = (1, 0) にしよう。射影の分母は？ b = (1, 1)、(2, 1)、(3, 1) では？
-- 2. b = (3, 1) のまま v を動かして、分母がちょうど 10 になる v、5 になる v、1 になる v をさがそう
-- 3. b = (2, 2) と b = (1, 1) は同じ直線。分母の上界 b·b はどうちがう？ 実際の分母は？
-- 4. N で 3 次元の例をいくつか見よう。分母の最小公倍数がグラム行列式と等しくなる例、小さくなる例はある？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let (okA, okB, okC, cnt, nFrac) = withSeed 9507 (loop True True True 0 0)
      pr = projectExact [[3, 1]] [1, 3]
      e3a = makeExample7 3
      e3b = makeExample7 3
  in [ ("種つきの 30 例（2〜4 次元、1〜3 本）：射影の分母の最小公倍数はグラム行列式を割り切る（分数で正確に）", okA && cnt == (30 :: Int))
     , ("そのうち " ++ show nFrac ++ " 例で本当に分母が出る（1 より大きい）", nFrac >= (15 :: Int))
     , ("v − P v は部分空間の全部のベクトルと直交（内積がちょうど 0）", okB)
     , ("グラム行列式 × P v は整数のベクトルで、もう一度射影しても動かない", okC)
     , ("手計算の例：b = (3, 1)、v = (1, 3) → P v = (9/5, 3/5)、b·b = 10", prVec pr == [fr 9 5, fr 3 5] && prDetG pr == 10)
     , ("3 次元の例は種で決まる（同じ種なら同じ例）", exRows e3a == exRows e3b && prDetG (exPr (makeExample7 1)) > 0)
     , ("はじめの状態はそのまま", wB world0 == (3, 1) && snd (wV world0) == 3 && wSeed world0 == 1) ]
  where
    loop okA okB okC cnt nFrac
      | cnt >= 30 = pure (okA, okB, okC, cnt, nFrac)
      | otherwise = do
          let n = 2 + cnt `mod` 3
              k1 = 1 + cnt `mod` min 3 n
              k2 = if k1 > n - 1 && n > 2 then n - 1 else k1
              k = if n == 2 then 1 else k2
          rows <- replicateR k (replicateR n (fmap fromIntegral (rndIntIn (-5) 5)))
          if detB (gramB rows) == 0 then loop okA okB okC cnt nFrac else do
            v <- replicateR n (fmap fromIntegral (rndIntIn (-7) 7))
            let pr = projectExact rows v
                l = lcmDen (prVec pr)
                orth = all (\r -> sum [ (fromIntegral vj - pj) * fromIntegral rj | (vj, pj, rj) <- zip3 v (prVec pr) r ] == 0) rows   -- v − Pv は部分空間と直交
                again = [ numerator f * (prDetG pr `div` denominator f) | f <- prVec pr ]                                                 -- (detG·Pv) をもう一度射影しても動かない
                pr2 = projectExact rows again
                stay = and (zipWith (\f a -> denominator f == 1 && numerator f == a) (prVec pr2) again)
            loop (okA && prDetG pr `mod` l == 0) (okB && orth) (okC && stay) (cnt + 1) (if l > 1 then nFrac + 1 else nFrac)

-- ==================================================
-- ここから下は「読みくらべの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）か、正確な Integer・Rational。描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（二色刷り：あたたかい灰色の紙、黒に近い文字、コバルト = テンソルの証明の側、茜色 = テータの塔の証明の側）
type RGB = (Float, Float, Float)

paperc, ink, cobalt, madder, dimc, panelc, linec, okc, badc :: RGB
paperc = (233, 230, 224)                      -- 背景（紙）
ink = (30, 30, 34)                            -- 文字
cobalt = (0, 71, 171)                         -- テンソルの証明（OpenAI、12 月 11–12 日公開）の色
madder = (176, 40, 52)                        -- テータの塔の証明（Alpöge–Claude、11 月 20 日）の色
dimc = (108, 105, 100)
panelc = (246, 244, 239)
linec = (196, 192, 184)
okc = (36, 118, 80)
badc = (190, 96, 0)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- 0〜255 の小数を画素の 1 バイトに（p5.js の pixels と同じく、丸めてはさむ）
w8 :: Double -> Word8
w8 v = if isNaN v then 0 else fromIntegral (max 0 (min 255 (round v :: Int)))

-- 紙の背景（p5.js 版の paperBg）
paperBg :: Env -> Picture
paperBg env = Color (col paperc) (rectTL 0 0 (envW env) (envH env))

-- 枠だけの長方形（p5.js 版の frameBox）
frameBox :: Float -> Float -> Float -> Float -> Picture
frameBox x y w h = Color (col linec) (frameTL 1 x y w h)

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


-- a 以上 b 以下の整数（p5.js 版の rndIntIn）
rndIntIn :: Int -> Int -> R Int
rndIntIn a b = fmap (a +) (rndInt (b - a + 1))

-- ---- 正確な計算の道具（Integer と、Integer の分数 Rational。分母はいつも正で、約分してある）
-- p5.js 版の BigInt と [分子, 分母] のかわりに、Haskell の Integer（大きさに上限のない整数）と Rational を使う
fr :: Integer -> Integer -> Rational
fr n d = n % d

frStr :: Rational -> String                   -- 3/4 や 5 のように書く
frStr a = if denominator a == 1 then show (numerator a) else show (numerator a) ++ "/" ++ show (denominator a)

frNum :: Rational -> Double
frNum = fromRational

-- 付値（Integer）。0 は「いくらでも割れる」ので大きな数
vpBig :: Integer -> Integer -> Int
vpBig n0 p = let n = abs n0 in if n == 0 then maxBound `div` 2 else go n 0
  where go m v = if m `mod` p == 0 then go (m `div` p) (v + 1) else v

-- 分数の付値（分母が p で割れると負）
vpFr :: Rational -> Integer -> Int
vpFr a p = vpBig (numerator a) p - vpBig (denominator a) p

factorialB :: Int -> Integer
factorialB n = product [1 .. fromIntegral n]

-- b^e mod m（くり返し 2 乗）
modPowB :: Integer -> Integer -> Integer -> Integer
modPowB b0 e0 m = go (b0 `mod` m) e0 1
  where go b e r = if e <= 0 then r `mod` m else go (b * b `mod` m) (e `div` 2) (if odd e then r * b `mod` m else r)

-- Integer の行列式（分数を使わないバレイスの消去法）
detB :: [[Integer]] -> Integer
detB m0 = go m0 1 1
  where
    go [] _ sgn = sgn
    go [[x]] _ sgn = sgn * x
    go rows prev sgn =
      case break (\r -> headOr 0 r /= 0) rows of
        (_, []) -> 0
        (before, piv : after) ->
          let sgn' = if even (length before) then sgn else negate sgn
              others = before ++ after
              pk = headOr 0 piv
              red r = let rk = headOr 0 r in zipWith (\a b -> (a * pk - rk * b) `div` prev) (drop 1 r) (drop 1 piv)
          in if null others then sgn' * pk else go (map red others) pk sgn'

-- グラム行列（内積の表）
gramB :: [[Integer]] -> [[Integer]]
gramB rows = [ [ sum (zipWith (*) a b) | b <- rows ] | a <- rows ]

-- ---- グラフの道具：G { 左上 x y, 幅 w, 高さ h, x の範囲 x0〜x1, y の範囲 y0〜y1 }
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }
gX :: G -> Double -> Float
gX g v = gx g + f2 (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g
gY :: G -> Double -> Float
gY g v = gy g + gh g - f2 (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g
-- 枠と目盛り（目盛りの数は有効数字 4 桁）、x 軸と y 軸の名前
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures
  [ Color (col panelc) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Color (col linec) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , Pictures [ sayT (precN 4 v) (gX g v) (gy g + gh g + 4) 14 (col dimc) True | v <- xt ]
  , Pictures [ sayRM (precN 4 v) (gx g - 5) (gY g v) 14 (col dimc) | v <- yt ]
  , sayR xl (gx g + gw g) (gy g + gh g + 34) 14 (col ink)
  , say yl (gx g) (gy g - 8) 14 (col ink) ]
-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w。1 以下は細い線）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> if w <= 1 then Line pts else thickPath w pts
  _ -> Blank
-- arr の i 番目を x = xOf i に。長いときは間引いて 800 点まで
drawCurveX :: G -> [Double] -> Color -> Float -> (Int -> Double) -> Picture
drawCurveX g arr c sw xOf =
  let n = length arr
      stride = max 1 ((n + 799) `div` 800)
      pts = [ (gX g (xOf i), gY g v) | (i, v) <- zip [0 ..] arr, i `mod` stride == 0, isFin v ]
  in Color c (polyline sw pts)
drawCurve :: G -> [Double] -> RGB -> Float -> Picture
drawCurve g arr c sw = drawCurveX g arr (col c) sw i2d
drawCurveXs :: G -> [Double] -> [Double] -> RGB -> Float -> Picture
drawCurveXs g arr xs c sw = let xv = U.fromList xs in drawCurveX g arr (col c) sw (\i -> outAt xv i)
-- 凡例：items = [(色, 名前, 点線か)]
legend :: Float -> Float -> [(RGB, String, Bool)] -> Picture
legend x y items = Pictures
  [ Pictures [ Color (col c) (if dsh then dashLine 3 x yy (x + 18) yy 4 3 else lineW 3 (x, yy) (x + 18, yy)), sayLM s (x + 26) yy 14 (col ink) ]
  | (k, (c, s, dsh)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]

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
          'κ' -> "kappa"; 'ϱ' -> "rho"; 'ρ' -> "rho"; 'ℓ' -> "l"; 'Π' -> "prod "; '∏' -> "prod "; '【' -> "["; '】' -> "]"
          'ö' -> "o"; 'é' -> "e"; '⌊' -> "floor("; '⌋' -> ")"; '⁴' -> "^4"; '₂' -> "2"; '“' -> "\""; '”' -> "\""; '’' -> "'"; '–' -> "-"; '—' -> "-"; '　' -> "  "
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

-- 確かさの段のラベル（[classical] [claimed] [reading]）を 1 行で
tierLine :: Env -> String -> Picture
tierLine env s = tierLineAt env s 30 84

tierLineAt :: Env -> String -> Float -> Float -> Picture
tierLineAt env s x y = Pictures [ say ln x (y + 18 * i2f i) 14 (col ink) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - x - 30) 14 s) ]

-- 枠つきのパネル（色を渡すと太い色の枠）
panelBoxC :: Float -> Float -> Float -> Float -> Maybe RGB -> Picture
panelBoxC x y w h mc = case mc of
  Nothing -> panelBox x y w h
  Just c -> Pictures [Color (col panelc) (rectTL x y w h), Color (col c) (frameTL 2 x y w h)]

-- 折り返した段落を描く（左揃え・BASELINE、行の間隔 lead）。次の行の y も返す
para :: String -> Float -> Float -> Float -> RGB -> Float -> Float -> (Picture, Float)
para s x y w c sz lead =
  let ls = wrapText w (max 14 sz) s
  in (Pictures [ say ln x (y + i2f i * lead) (max 14 sz) (col c) | (i, ln) <- zip [0 :: Int ..] ls ], y + i2f (length ls) * lead)

paraP :: String -> Float -> Float -> Float -> RGB -> Float -> Float -> Picture
paraP s x y w c sz lead = fst (para s x y w c sz lead)

-- 中央揃えの note
noteC :: String -> Float -> Float -> RGB -> Float -> Picture
noteC s x y c sz = sayC s x y (max 14 sz) (col c)

-- 点 (mx, my) が長方形の中か
hitBox :: (Float, Float) -> Float -> Float -> Float -> Float -> Bool
hitBox (mx, my) x y w h = mx >= x && mx <= x + w && my >= y && my <= y + h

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
drawSelfTest env rs = drawSelfTestAt (envW env - 200) (envH env - 14) rs

drawSelfTestAt :: Float -> Float -> [(String, Bool)] -> Picture
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col okc else col badc)

-- 相対誤差 |a − b| / (|a| + |b|)（差分で勾配を確かめるとき）
relErr :: Double -> Double -> Double
relErr a b = abs (a - b) / max 1e-8 (abs a + abs b)
