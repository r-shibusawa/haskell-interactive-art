-- ============================================
-- 75-03 拡散の前半：少しずつノイズを足す ─ データ（2D の点で描いたハートの形）に、1 段ごとに少しだけノイズを足す。
--   1 段：x_t = √(1 − β_t)·x_{t−1} + √β_t·z。50 段で形は消え、ただの正規分布 N(0, I) になる。
--   段をくり返さなくても、閉じた式 x_t = √alpha_bar_t·x_0 + √(1 − alpha_bar_t)·eps で一気に t まで飛べる（alpha_bar_t = Π(1 − β_s)）。
--   拡散モデルはこの逆（ノイズ → 形）を学ぶ（04）。最後の分布と N(0, I) のずれは KL で測る（KL はシリーズ 67 の 01 へ）。
-- 操作：← → 段 t / スペース 1 段ずつ再生 / C スケジュール（直線・コサイン） / R 点を作り直す
-- ============================================
{-# LANGUAGE BangPatterns #-}
{-# OPTIONS_GHC -O2 #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM, forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.|.), (.&.))
import Data.List (foldl', sortBy)
import qualified Data.Map.Strict as M
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)


nStep, nPts :: Int
nStep = 50                                    -- ★ 段の数
nPts = 700                                    -- ★ 点の数

snaps :: [Int]
snaps = [0, 4, 12, 25, 50]                    -- ★ 上に並べる段

data World = World
  { wCosine   :: !Bool
  , wSch      :: !Sched
  , wTNow     :: !Int                         -- 見ている段
  , wPlaying  :: !Bool
  , wX0       :: !Arr                         -- データ x_0
  , wIter     :: !Arr                         -- 1 段ずつ足した点
  , wEps      :: !Arr                         -- 閉じた式で使う決まったノイズ
  , wTIter    :: !Int
  , wSeed     :: !Int
  , wFrame    :: !Int                         -- p5.js 版の frameCount
  , wRng      :: !Rng
  , wTest     :: [(String, Bool)] }

world0 :: World
world0 = rebuild (World False (makeSchedule False) 0 False U.empty U.empty U.empty 0 75 0 (rngOf 1) [])

main :: IO ()
main = runSketch (sketch "75-03 Forward noising" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \_ _ w -> pure (step w)
  , skDraw  = draw
  , skEvent = event }

-- ★ 直線：β を 0.001 → 0.25。コサイン：alpha_bar を cos² の形で決めて β を逆算
makeSchedule :: Bool -> Sched
makeSchedule cosine
  | not cosine = makeSched nStep 1e-3 0.25
  | otherwise =
      let f t = sq (cos ((((i2d t / i2d nStep) + 0.008) / 1.008) * pi * 0.5))
          betas = 0 : [ clampv (1 - f t / f (t - 1)) 1e-4 0.999 | t <- [1 .. nStep] ]
          abars = scanl (\a bt -> a * (1 - bt)) 1 (drop 1 betas)
      in Sched nStep (U.fromList betas) (U.fromList abars)

heart :: Int -> R Arr                         -- ハートの形（曲線の上に点 + 少しのゆらぎ）
heart n = U.fromList . concat <$> replicateR n (do
  u <- (* (2 * pi)) <$> rnd
  let x = 16 * sin u ** 3
      y = 13 * cos u - 5 * cos (2 * u) - 2 * cos (3 * u) - cos (4 * u)
  z1 <- randn
  z2 <- randn
  pure [x / 11 + 0.03 * z1, y / 11 + 0.25 + 0.03 * z2])

rebuild :: World -> World
rebuild w =
  let ((x0, e), g) = runWith (rngOf (wSeed w)) ((,) <$> heart nPts <*> (U.fromList <$> replicateR (2 * nPts) randn))
  in w { wX0 = x0, wEps = e, wIter = x0, wTIter = 0, wTNow = 0, wRng = g }

jumpTo :: World -> Int -> Arr                 -- ★ 閉じた式で一気に
jumpTo w t = let a = sqrt (abar (wSch w) t)
                 s = sqrt (1 - abar (wSch w) t)
             in U.zipWith (\x e -> a * x + s * e) (wX0 w) (wEps w)

stepOnce :: Sched -> Int -> Arr -> R Arr      -- ★ 1 段だけ
stepOnce sch t xs = do
  let a = sqrt (1 - beta sch t)
      s = sqrt (beta sch t)
  zs <- U.fromList <$> replicateR (U.length xs) randn
  pure (U.zipWith (\x z -> a * x + s * z) xs zs)

-- 平均（x, y）と分散（1 次元あたり）
statsOf :: Arr -> ((Double, Double), Double)
statsOf xs =
  let n = U.length xs `div` 2
      nd = i2d n
      (m0, m1) = foldl' (\(a, b) i -> (a + xs U.! (2 * i) / nd, b + xs U.! (2 * i + 1) / nd)) (0, 0) [0 .. n - 1]
      v = foldl' (\s i -> s + (sq (xs U.! (2 * i) - m0) + sq (xs U.! (2 * i + 1) - m1)) / (2 * nd)) 0 [0 .. n - 1]
  in ((m0, m1), v)

klToStd :: Double -> Double -> Double        -- ★ KL( N(μ, v) ‖ N(0, 1) )（1 次元あたり）
klToStd mu v = 0.5 * (v + mu * mu - 1 - log v)

step :: World -> World
step w0 =
  let w = w0 { wFrame = wFrame w0 + 1 }
  in if wPlaying w && wFrame w `mod` 4 == 0
       then if wTIter w < nStep
              then let t = wTIter w + 1
                       (x, g) = runWith (wRng w) (stepOnce (wSch w) t (wIter w))
                   in U.sum x `seq` w { wIter = x, wTIter = t, wTNow = t, wRng = g }
              else w { wPlaying = False }
       else w

draw :: Env -> World -> Picture
draw env w = view env
  [ paper env
  , hudTitle env "Forward diffusion: add a little noise step by step, the shape melts into a normal"
      ("Left/Right step t = " ++ show tNow ++ "   Space play one step at a time" ++ (if wPlaying w then " (playing)" else "") ++ "   C schedule: " ++ (if wCosine w then "cosine" else "linear") ++ "   R new points")
  -- ---- 上：閉じた式で一気に飛んだ 5 枚
  , Pictures [ let vw = VW (40 + pw / 2 + i2f k * (pw + 16)) (110 + pw / 2) (pw / 7)
               in Pictures [ panelBox (vox vw - pw / 2) (voy vw - pw / 2) pw pw
                           , dots (jumpTo w t) (if k == 0 then verm else indigo) 120 2.5 vw 3.45
                           , note ("t = " ++ show t ++ "   abar = " ++ fmtN (abar sch t) 3) (vox vw - pw / 2) (voy vw + pw / 2 + 18) ink 14 ]
             | (k, t) <- zip [0 :: Int ..] snaps ]
  -- ---- 下左：1 段ずつ（くり返し）と、閉じた式（同じ t）を重ねる
  , panelBox 40 top s s
  , frameBox vb 3.5 ""
  , if same then dots (wIter w) indigo 140 3.5 vb 3.45 else Blank
  , dots (jumpTo w tNow) verm 90 3 vb 3.45
  , note (if same then "blue = " ++ show (wTIter w) ++ " single steps, red = one jump with the formula"
          else "red = jump to t = " ++ show tNow ++ " with the formula (Space: step by step)") 40 (top + s + 18) ink 14
  -- ---- 下右：スケジュールと統計
  , plotAxes g "step t" "alpha_bar_t (red, data left) and beta_t (blue, noise per step)" [0, 10, 20, 30, 40, 50] [0, 0.5, 1]
  , drawCurve g (U.toList (schAbar sch)) verm 2.5
  , drawCurve g (U.toList (schBeta sch)) indigo 2
  , Color (col ink) (lineW 1 (gX g (i2d tNow), gy g) (gX g (i2d tNow), gy g + gh g))
  , panelBox gx0 (ty - 22) gw0 156
  , note ("mean of x: measured " ++ fmtN m0 3 ++ "   formula sqrt(abar) * mean(x_0) = " ++ fmtN (sqrt a * s0m0) 3) (gx0 + 14) ty ink 14
  , note ("variance: measured " ++ fmtN v 3 ++ "   formula abar * var(x_0) + (1 - abar) = " ++ fmtN (a * s0v + 1 - a) 3) (gx0 + 14) (ty + 26) ink 14
  , note ("KL to N(0, 1) (normal with this mean and variance, per dim) = " ++ fmtN kl 4) (gx0 + 14) (ty + 52) verm 14
  , note "At t = 50, KL ~ 0: the shape is forgotten -> we can start from noise" (gx0 + 14) (ty + 78) dimc 14
  , note "q(x_t | x_0) = N(sqrt(abar) x_0, 1 - abar): training jumps to any t" (gx0 + 14) (ty + 104) dimc 14
  , drawSelfTest env (wTest w) ]
  where
    sch = wSch w
    tNow = wTNow w
    same = wTIter w == tNow
    pw = min 200 ((envW env - 80) / i2f (length snaps) - 16)
    top = 110 + pw + 50
    s = min (envH env - top - 30) (envW env * 0.36)
    vb = VW (40 + s / 2) (top + s / 2) (s / 7)
    gx0 = 40 + s + 50
    gw0 = envW env - gx0 - 40
    ghh = max 80 (min 150 ((envH env - top - 120) / 2))
    g = G gx0 (top + 10) gw0 ghh 0 (i2d nStep) 0 1
    ((m0, _), v) = statsOf (if same then wIter w else jumpTo w tNow)
    ((s0m0, s0m1), s0v) = statsOf (wX0 w)
    a = abar sch tNow
    kl = 0.5 * (klToStd (sqrt a * s0m0) (a * s0v + 1 - a) + klToStd (sqrt a * s0m1) (a * s0v + 1 - a))
    ty = gy g + gh g + 64

event :: Env -> Event -> World -> IO World
event _ ev w = pure $ case ev of
  EventKey (SpecialKey KeyLeft) Down _ _ -> w { wTNow = max 0 (wTNow w - 1), wPlaying = False }
  EventKey (SpecialKey KeyRight) Down _ _ -> w { wTNow = min nStep (wTNow w + 1), wPlaying = False }
  EventKey (SpecialKey KeySpace) Down _ _ ->
    let w1 = if wTIter w >= nStep || wTIter w /= wTNow w then w { wIter = wX0 w, wTIter = 0, wTNow = 0 } else w
    in w1 { wPlaying = not (wPlaying w1) }
  EventKey (Char c) Down _ _
    | c `elem` "cC" -> let cs' = not (wCosine w) in w { wCosine = cs', wSch = makeSchedule cs', wIter = wX0 w, wTIter = 0, wPlaying = False }
    | c `elem` "rR" -> (rebuild w { wSeed = wSeed w + 1 }) { wPlaying = False }
  _ -> w

-- ---------- やってみよう ----------
-- 1. ← → で t を動かして、形がわからなくなるのは何段目？ 直線とコサイン（C）でくらべよう
-- 2. スペースで 1 段ずつ再生して、藍（くり返し）と朱（閉じた式）が同じ広がりになるか見よう
-- 3. makeSched の 0.25 を 0.05 にすると、t = 50 の alpha_bar と KL はどうなる？ それで困るのはなぜ？
-- 4. heart を別の形（円・文字）にかえても、最後は同じ正規分布になる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest = withSeed 1 $ do
  let ok1 = and [ near (abar s t) p 1e-12 && abar s t < abar s (t - 1) && abar s t > 0 && abar s t <= 1
                | c <- [False, True], let s = makeSchedule c, (t, p) <- zip [1 .. nStep] (drop 1 (scanl (\q t' -> q * (1 - beta s t')) 1 [1 .. nStep])) ]
      s1 = makeSchedule False
      mv = drop 1 (scanl (\(m, v) t -> (m * sqrt (1 - beta s1 t), (1 - beta s1 t) * v + beta s1 t)) (1, 0) [1 .. nStep])
      ok2 = and [ near m (sqrt (abar s1 t)) 1e-9 && near v (1 - abar s1 t) 1e-9 | (t, (m, v)) <- zip [1 ..] mv ]
  seedRng 7513
  let n = 20000
  xs <- foldlR (\x t -> stepOnce s1 t x) (U.fromList (concat (replicate n [1.0, -0.5]))) [1 .. 20]
  let ((m0, m1), v) = statsOf xs
      a = abar s1 20
      kls = [ klToStd (sqrt aa * 1.0) (1 - aa + 1e-12) | t <- [0, 10 .. nStep], let aa = abar s1 t ]
      dec = and (zipWith (<) (drop 1 kls) kls)
  pure
    [ ("alpha_bar_t = Π(1 − β_s)、0 < alpha_bar ≤ 1 で減るだけ（直線・コサイン）", ok1)
    , ("1 段ずつの平均の係数と分散 = 閉じた式 √alpha_bar と 1 − alpha_bar（全部の t、1e-9）", ok2)
    , ("x_0 = (1, −0.5) を 20 段くり返した 20000 点の平均 = √alpha_bar · x_0（誤差 0.02）", near m0 (sqrt a) 0.02 && near m1 (-0.5 * sqrt a) 0.02)
    , ("同じ点の分散 = 1 − alpha_bar（誤差 0.03）", near v (1 - a) 0.03)
    , ("q(x_t | x_0) と N(0, 1) の KL は t とともに減り、t = 50 で 0.01 未満", dec && lastOr 1 kls < 0.01) ]

-- ==================================================
-- ここから下は「生成モデルの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- 数の並び（点の集まり [x0, y0, x1, y1, …] やネットの入力）は Arr = U.Vector Double
-- ==================================================
-- ---- 色と小さな道具（インクのにじみ：生成りの紙、墨の文字、藍 = 生成したもの、朱 = お手本・データ）
type RGB = (Float, Float, Float)

bgc, ink, indigo, verm, moss, ochre, plum, teal, dimc, panelc, linec, okc, badc, obsc :: RGB
bgc = (245, 241, 232)                         -- 背景（生成りの紙）
ink = (30, 32, 44)                            -- 文字（墨）
indigo = (46, 64, 152)                        -- 藍 = 生成したもの
verm = (218, 72, 40)                          -- 朱 = お手本・データ
moss = (60, 126, 84)
ochre = (186, 132, 24)
plum = (126, 66, 140)
teal = (22, 122, 136)
dimc = (114, 108, 100)
panelc = (234, 228, 216)
linec = (192, 184, 170)
okc = (36, 128, 68)
badc = (200, 40, 50)
obsc = (60, 56, 70)                           -- 障害物

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

mixCol :: RGB -> RGB -> Float -> RGB
mixCol (a0, a1, a2) (b0, b1, b2) u = (a0 + (b0 - a0) * u, a1 + (b1 - a1) * u, a2 + (b2 - a2) * u)


-- clampv(v, a, b)：はさむ（NaN なら a に戻す）
clampv :: Double -> Double -> Double -> Double
clampv v a b = if v < a then a else if v > b then b else if isNaN v then a else v

clampF' :: Float -> Float -> Float -> Float
clampF' v a b = if v < a then a else if v > b then b else if isNaN v then a else v

sumOf :: [Double] -> Double                   -- 左から順に足す（JavaScript の for と同じ順番）
sumOf = foldl' (+) 0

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

ceilI :: Double -> Int
ceilI v = negate (floorI (negate v))

-- Math.max・Math.min と同じく NaN が混じったら NaN
maxN, minN :: Double -> Double -> Double
maxN a b = if isNaN a || isNaN b then 0 / 0 else max a b
minN a b = if isNaN a || isNaN b then 0 / 0 else min a b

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

hypot :: Double -> Double -> Double          -- Math.hypot(a, b)：hypotJs [a, b] と同じ計算を速く
hypot a b
  | isInfinite a || isInfinite b = 1 / 0
  | isNaN a || isNaN b = 0 / 0
  | mx == 0 = 0
  | otherwise = let n1 = aa / mx
                    p1 = n1 * n1
                    c1 = p1 - p1
                    n2 = bb / mx
                    s2 = n2 * n2 - c1
                in sqrt (p1 + s2) * mx
  where aa = abs a
        bb = abs b
        mx = if bb > aa then bb else aa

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

maxOr :: Ord a => a -> [a] -> a
maxOr d xs = if null xs then d else maximum xs

minOr :: Ord a => a -> [a] -> a
minOr d xs = if null xs then d else minimum xs

-- リストの i 番目を f で変える
modifyAt :: Int -> (a -> a) -> [a] -> [a]
modifyAt i f xs = [if k == i then f x else x | (k, x) <- zip [0 ..] xs]

setAt :: Int -> a -> [a] -> [a]
setAt i v = modifyAt i (const v)

-- 長さ n までに（古いものから捨てる。p5.js 版の push → shift）
pushCap :: Int -> a -> [a] -> [a]
pushCap n v xs = let ys = xs ++ [v] in if length ys > n then drop (length ys - n) ys else ys

-- 最初にいちばん大きい値の番号（同点なら小さい番号）
argMax :: [Double] -> Int
argMax xs = fst (foldl' (\(bi, bv) (i, v) -> if v > bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))

joinWith :: String -> [String] -> String
joinWith sep xs = case xs of
  [] -> ""
  (a : rest) -> a ++ concatMap (sep ++) rest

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

-- v.toFixed(d) そのまま（−0.0000 も残す）
toFixed :: Double -> Int -> String
toFixed v d
  | not (isFin v) = jsNum v
  | otherwise = (if v < 0 then "-" else "") ++ fixedDigits (floor (toRational (abs v) * 10 ^ d + 1 / 2)) d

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


meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

-- Math.sign（0 は 0、NaN は NaN）
jsSign :: Double -> Double
jsSign v = if v > 0 then 1 else if v < 0 then -1 else v

-- +v.toFixed(d)（小数 d 桁に丸めた数）
fixedNum :: Int -> Double -> Double
fixedNum d v
  | not (isFin v) = v
  | otherwise = let n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer
                    r = fromRational (fromIntegral n / 10 ^ d) :: Double
                in if v < 0 then negate r else r

-- 3 けたごとにコンマ（toLocaleString）
commas :: Int -> String
commas n
  | n < 0 = '-' : commas (negate n)
  | otherwise = let s = show n
                    grp xs = if length xs <= 3 then [xs] else let (a, b) = splitAt (length xs - 3) xs in grp a ++ [b]
                in joinWith "," (grp s)

sq :: Double -> Double                        -- 2 乗（x ** 2）
sq v = v * v

type Arr = U.Vector Double                    -- 数の並び（点の集まり [x0, y0, x1, y1, …] など）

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

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\(Rng s) -> let a = s + 0x6d2b79f5 in (rndOut a, Rng a))

rndInt :: Int -> Int -> R Int                 -- a〜b の整数
rndInt a b = do u <- rnd; pure (a + floor (u * i2d (b - a + 1)))

rndRange :: Double -> Double -> R Double      -- a〜b の小数（p5.js 版の rndRange）
rndRange a b = do u <- rnd; pure (a + (b - a) * u)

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

-- 世界ごとの乱数（p5.js 版の rndIn(st, i)）：状態 s（32 ビット）から (0〜1 の数, 次の状態)
rndIn :: Word32 -> (Double, Word32)
rndIn s = let a = s + 0x6d2b79f5 in (rndOut a, a)

-- [x >>> 0 || 1]：32 ビットに直して、0 なら 1
seedOf :: Int -> Word32
seedOf s = let w = fromIntegral s :: Word32 in if w == 0 then 1 else w

-- いまの列の状態を取り出す・入れる（世界ごとの乱数とまぜて使うとき）
getRng :: R Rng
getRng = R (\s -> (s, s))

putRng :: Rng -> R ()
putRng g = R (\_ -> ((), g))

-- ---- ノイズのスケジュール：x_t = √alpha_bar_t · x_0 + √(1 − alpha_bar_t) · eps
data Sched = Sched { schT :: !Int, schBeta, schAbar :: !Arr }

makeSched :: Int -> Double -> Double -> Sched  -- ★ β を b0 から b1 まで直線で増やす。alpha_bar_t = Π (1 − β_s)
makeSched nT b0 b1 =
  let betas = 0 : [ b0 + ((b1 - b0) * i2d (t - 1)) / i2d (max 1 (nT - 1)) | t <- [1 .. nT] ]
      abars = scanl (\a bt -> a * (1 - bt)) 1 (drop 1 betas)
  in Sched nT (U.fromList betas) (U.fromList abars)

beta, abar :: Sched -> Int -> Double
beta s t = schBeta s U.! t
abar s t = schAbar s U.! t

-- ★ 逆向きの 1 段（確率的）：x_{t−1} = (x_t − β_t/√(1 − alpha_bar_t) · eps_hat)/√(1 − β_t) + σ_t z
ddpmStep :: Sched -> Int -> Arr -> Arr -> R Arr
ddpmStep sch t x eh = do
  let bt = beta sch t
      a = 1 / sqrt (1 - bt)
      c = bt / sqrt (1 - abar sch t)
      sg = if t > 1 then sqrt ((bt * (1 - abar sch (t - 1))) / (1 - abar sch t)) else 0
  zs <- if sg > 0 then replicateR (U.length x) randn else pure []
  let zv = U.fromList zs
  pure (U.imap (\j xj -> clampv (a * (xj - c * (eh U.! j)) + (if sg > 0 then sg * (zv U.! j) else 0)) (-8) 8) x)

-- ★ DDIM の 1 段（決定的）：x_0 を予想 → 前の段 tp の位置へ。tp = 0 なら x_0 そのもの
ddimStep :: Sched -> Int -> Int -> Arr -> Arr -> Arr
ddimStep sch t tp x eh =
  let at = abar sch t
      ap = abar sch tp
  in U.imap (\j xj -> let e = eh U.! j
                          x0 = clampv ((xj - sqrt (1 - at) * e) / sqrt at) (-8) 8
                      in sqrt ap * x0 + sqrt (1 - ap) * e) x

ddimTimes :: Int -> Int -> [Int]              -- k 段の DDIM で通る段（nT → 0）
ddimTimes nT k = [ jsRound (i2d (nT * (k - i)) / i2d k) | i <- [0 .. k] ]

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

-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> thickPath w pts
  _ -> Blank

-- arr !! i を x = i に（drawCurveX は x = xs !! i）。長いときは間引いて 600 点まで
drawCurve :: G -> [Double] -> RGB -> Float -> Picture
drawCurve g arr = drawCurveX g (map i2d [0 :: Int ..]) arr

drawCurveX :: G -> [Double] -> [Double] -> RGB -> Float -> Picture
drawCurveX g xs arr c sw =
  let n = length arr
      stride = max 1 ((n + 599) `div` 600)
      pts = [ (gX g x, gY g v) | (i, x, v) <- zip3 [0 :: Int ..] xs arr, i `mod` stride == 0, isFin v ]
  in Color (col c) (polyline sw pts)

-- 凡例：items = [(色, 名前)]
legend :: Float -> Float -> [(RGB, String)] -> Picture
legend x y items = Pictures [ Pictures [ Color (col c) (rectTL x (yy - 5) 16 10), sayLM s (x + 22) yy 14 (col ink) ] | (k, (c, s)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]

-- 矢印（太さ sw、頭の大きさ hs）
arrowLine :: Float -> Color -> (Float, Float) -> (Float, Float) -> Float -> Picture
arrowLine sw c (x1, y1) (x2, y2) hs =
  let l0 = hyp (x2 - x1) (y2 - y1)
      l = if l0 == 0 then 1 else l0
      ux = (x2 - x1) / l
      uy = (y2 - y1) / l
  in Color c (Pictures [ lineW sw (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
                       , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ])


log10s :: Double -> Double
log10s v = logBase 10 (maxN 1e-9 v)

-- 矢印（線の色で先も塗る。長さ 0 なら描かない）
arrowTo :: Float -> Color -> (Float, Float) -> (Float, Float) -> Float -> Picture
arrowTo sw c (x1, y1) (x2, y2) hs0 =
  let l = hyp (x2 - x1) (y2 - y1)
      ux = (x2 - x1) / l
      uy = (y2 - y1) / l
      hs = min hs0 (l * 0.6)
  in if not (l >= 1e-6) then Blank else
     Color c (Pictures [ lineW sw (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
                       , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ])

-- 点の集まり [x0, y0, …] を画面に（y は上向き。r > 0 なら −r〜r の外は描かない）
dots :: Arr -> RGB -> Float -> Float -> VW -> Double -> Picture
dots pts c a d vw r = Color (colA a c) (Pictures [ circleAt (vX vw x) (vY vw y) d
                                                 | i <- [0 .. U.length pts `div` 2 - 1]
                                                 , let x = pts U.! (2 * i)
                                                       y = pts U.! (2 * i + 1)
                                                 , not (r > 0 && (abs x > r || abs y > r)), isFin x, isFin y ])

-- 正方形の窓（−r〜r）の枠と見出し
frameBox :: VW -> Double -> String -> Picture
frameBox vw r lab = Pictures [ Color (col linec) (frameTL 1 (vX vw (negate r)) (vY vw r) (2 * f2 r * vs vw) (2 * f2 r * vs vw))
                             , if null lab then Blank else note lab (vX vw (negate r)) (vY vw r - 8) ink 14 ]

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- 画面の文字は ASCII だけ（∞ や − などは近い ASCII に直す）
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '∞' -> "inf"; '−' -> "-"; '×' -> "x"; '≈' -> "~"; '≤' -> "<="; '≥' -> ">="; '→' -> "->"; '←' -> "<-"
          '·' -> "."; '…' -> "..."; '✓' -> "OK"; '✗' -> "x"; 'π' -> "pi"; 'α' -> "a"; 'β' -> "b"; 'θ' -> "th"
          'ω' -> "w"; 'τ' -> "tau"; 'Δ' -> "d"; '°' -> " deg"; '²' -> "^2"; '³' -> "^3"; 'μ' -> "mu"; '±' -> "+-"
          'σ' -> "s"; 'λ' -> "lambda"; 'ᵀ' -> "^T"; '√' -> "sqrt"; '≠' -> "!="; '⁴' -> "^4"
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
frameTL wt x y w h = thickPath wt [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y - wt / 2)]

hyp :: Float -> Float -> Float
hyp a b = sqrt (a * a + b * b)

-- 太さ wt の線分
lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture
lineW = thickLine

-- 線分を長方形 (bx, by, bw, bh) の中だけに切る（はみ出す部分を描かない。リャン-バースキー法）
clipSeg :: (Float, Float, Float, Float) -> (Float, Float) -> (Float, Float) -> Maybe ((Float, Float), (Float, Float))
clipSeg (bx, by, bw, bh) (x1, y1) (x2, y2) =
  let dx = x2 - x1
      dy = y2 - y1
      edges = [(-dx, x1 - bx), (dx, bx + bw - x1), (-dy, y1 - by), (dy, by + bh - y1)]
      step Nothing _ = Nothing
      step (Just (t0, t1)) (p, q)
        | p == 0 = if q < 0 then Nothing else Just (t0, t1)
        | p < 0 = let r = q / p in if r > t1 then Nothing else Just (max t0 r, t1)
        | otherwise = let r = q / p in if r < t0 then Nothing else Just (t0, min t1 r)
  in case foldl' step (Just (0, 1)) edges of
       Just (t0, t1) | not (isNaN x1 || isNaN y1 || isNaN x2 || isNaN y2) -> Just ((x1 + t0 * dx, y1 + t0 * dy), (x1 + t1 * dx, y1 + t1 * dy))
       _ -> Nothing

-- 長方形の中だけに描く線分（太さ wt）
lineIn :: (Float, Float, Float, Float) -> Float -> (Float, Float) -> (Float, Float) -> Picture
lineIn box wt a b = maybe Blank (uncurry (lineW wt)) (clipSeg box a b)

-- 点 (x, y) が長方形 (bx, by, bw, bh) の中か（左上を含み、右下を含まない）
inBox :: (Float, Float) -> (Float, Float, Float, Float) -> Bool
inBox (mx, my) (bx, by, bw, bh) = mx >= bx && mx < bx + bw && my >= by && my < by + bh

-- パネル（p5.js 版の角の丸い長方形）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Color (col panelc) (rectTL x y w h)

-- 左上の見出しと操作の説明（説明は幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (say t 30 38 22 (col ink) : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])


-- 点線（太さ wt、線 dash・すき間 gap の長さ）
dashLine :: Float -> Float -> Float -> (Float, Float) -> (Float, Float) -> Picture
dashLine wt dash gap (x1, y1) (x2, y2) =
  let l = hyp (x2 - x1) (y2 - y1)
      ux = (x2 - x1) / max 1e-6 l
      uy = (y2 - y1) / max 1e-6 l
      n = if isNaN l then 0 else min 400 (ceiling (l / (dash + gap)) :: Int)
  in Pictures [ lineW wt (x1 + ux * a, y1 + uy * a) (x1 + ux * b, y1 + uy * b)
              | k <- [0 .. n - 1], let a = i2f k * (dash + gap), let b = min l (a + dash), b > a ]

-- 点線の折れ線
dashPath :: Float -> Float -> Float -> [(Float, Float)] -> Picture
dashPath wt dash gap pts = Pictures (zipWith (dashLine wt dash gap) pts (drop 1 pts))

-- 紙の地（にじみの点 260 個。乱数の列は使わない）
paper :: Env -> Picture
paper env = Pictures [ Color (colA 5 indigo) (circleAt (f2 hx * envW env) (f2 hy * envH env) (20 + 90 * f2 hr)) | k <- [0 .. 259 :: Int]
                     , let kd = i2d k
                           hx = fract1 (abs (sin (kd * 12.9898) * 43758.5453))
                           hy = fract1 (abs (sin (kd * 78.233) * 12345.678))
                           hr = fract1 (abs (sin (kd * 3.7))) ]
  where fract1 v = v - i2d (floorI v)

-- 数の世界 → 画面：VW 原点の画面の位置 (vox, voy) と 1 あたりの画素数 vs。y は上向き
data VW = VW { vox, voy, vs :: !Float }

vX :: VW -> Double -> Float
vX vw x = vox vw + f2 x * vs vw

vY :: VW -> Double -> Float
vY vw y = voy vw - f2 y * vs vw

vP :: VW -> (Double, Double) -> (Float, Float)
vP vw (x, y) = (vX vw x, vY vw y)

-- ---- 自己テストの道具
near :: Double -> Double -> Double -> Bool
near a b tol = isFin a && abs (a - b) <= tol

noNaN :: [Double] -> Bool                     -- NaN がない（∞ はよい）
noNaN = not . any isNaN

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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col okc else col badc)
