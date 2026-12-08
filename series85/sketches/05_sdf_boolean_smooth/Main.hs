-- ============================================
-- 05 形を足す・引く ─ 距離関数 a, b があれば、和（どちらか）= min(a, b)、積（両方）= max(a, b)、差（b から a を引く）= max(−a, b)。
-- min の代わりに「なめらかな min」を使うと、2 つの形がとけ合う。k は「どれくらい近づいたらとけ始めるか」の距離で、
-- いちばんへこませても k/4 だけ下がる。右下のグラフは横 1 本の断面：a・b と、合わせた結果
-- Haskell 版は同じ式を CPU で 5 × 5 画素のマスごとに計算して画面を塗る
-- 操作：1 和 / 2 積 / 3 差 / 4 なめらかな和 ／ ↑↓ とけ具合 k ／ マウス 円を動かす ／ スペース しま あり ⇔ なし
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
import Data.Word (Word8, Word32)
import Numeric (floatToDigits, showHex)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import GHC.Clock (getMonotonicTime)

cellPx :: Int
cellPx = 5                                    -- ★ 画面を何画素ずつのマスで計算するか（小さいほど細かいが重い）

lineK :: Double
lineK = 2.5                                   -- ★ ふちの線の太さの倍率（マスが粗いので、p5.js 版より太くして見えるように）

kChoices :: [Double]
kChoices = [0, 0.05, 0.1, 0.2, 0.3, 0.5, 0.8] -- ★ とけ具合 k の候補

opNames :: [String]
opNames = [ "union (either): min(a, b)", "intersection (both): max(a, b)"
          , "difference (box minus circle): max(-a, b)", "smooth union: softMin(a, b, k)" ]

data World = World
  { wOp      :: !Int                          -- 0 和 / 1 積 / 2 差 / 3 なめらかな和
  , wKIdx    :: !Int                          -- k の番号
  , wStripes :: !Bool
  , wMoved   :: !Bool
  , wTest    :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "85-05 Adding and subtracting shapes" (World 3 3 True False []))
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure (World 3 3 True False selfTest)
  , skDraw  = draw
  , skEvent = event }

-- ---- 形 a（円、中心 c）と 形 b（角の丸い四角）と、その合わせ方
distA :: Double -> Double -> Double -> Double -> Double
distA x y cx cy = sdDisk (x - cx) (y - cy) 0.38

distB :: Double -> Double -> Double
distB x y = sdRect (x + 0.25) (y + 0.05) 0.5 0.28 - 0.04

combine :: Double -> Double -> Int -> Double -> Double
combine a b op k = case op of
  0 -> min a b                                -- 和
  1 -> max a b                                -- 積（重なり）
  2 -> opSub a b                              -- 差：b − a
  _ -> softMin a b k                          -- なめらかな和

-- ---- シェーダーの main と同じ式
pixelColor :: World -> Double -> V2 -> Double -> Double -> Double -> C3
pixelColor w aspect (cx, cy) k u v =
  let px = (u - 0.5) * aspect * 2.4
      py = (v - 0.5) * 2.4
      a = distA px py cx cy
      b = distB px py
      d = combine a b (wOp w) k
      base = if d > 0 then (0.25, 0.78, 0.98) else (1.0, 0.64, 0.22)
      stripes = if wStripes w then 1 else 0
      c1 = sc3 ((1 - exp (-5 * abs d)) * (1 - stripes * (0.25 + 0.25 * cos (90 * d)))) base
      c2 = mix3 c1 (1, 1, 1) (1 - smoothStep 0 (0.012 * lineK) (abs d))
      ghost = min (abs a) (abs b)                                     -- 元の 2 つの形のふち（うすく）
  in mix3 c2 (0.85, 0.8, 1.0) (0.45 * (1 - smoothStep 0 (0.006 * lineK) ghost))

-- 円の中心（画面の単位。まだマウスを動かしていなければ四角の右上）
circCenter :: Env -> World -> V2
circCenter env w =
  if not (wMoved w) then (0.42, 0.2)
  else let (mx, my) = mouseP env
           u = envH env / 2.4
       in (realToFrac ((clampF' mx 0 (envW env) - envW env / 2) / u), realToFrac ((envH env / 2 - clampF' my 0 (envH env)) / u))

draw :: Env -> World -> Picture
draw env w =
  let aspect = realToFrac (envW env / envH env)
      cc@(cx, cy) = circCenter env w
      k = at' kChoices (wKIdx w) 0.2
      wd = envW env
      ht = envH env
      g = G (wd - 470) (ht - 262) 420 150 (-2.2) 2.2 (-0.6) 0.9
  in Pictures
       [ shadeFull env cellPx (pixelColor w aspect cc k)
       , view env
           [ hudTitle env 760 "Adding and subtracting shapes: min, max and smooth min"
               "1 union / 2 intersection / 3 difference / 4 smooth union  |  up/down: blend k  |  mouse: move the circle  |  space: stripes on / off"
           , hudPanel 20 (ht - 150) 560 120 215
           , hudNote (show (wOp w + 1) ++ ". " ++ at' opNames (wOp w) "") 36 (ht - 120) ink 16
           , hudNote ("k = " ++ jsNum k ++ (if wOp w == 3 then "  (lowest at a = b: k/4 = " ++ fmtN (k / 4) 3 ++ ")" else "  (used only in 4)")) 36 (ht - 94) cyn 14
           , hudNote "thin violet lines = edges of the original circle and box" 36 (ht - 70) dimc 14
           , hudNote "smooth min <= min: the blended part bulges a little" 36 (ht - 48) dimc 14
           -- ---- 右下：円の中心を通る横 1 本の断面
           , plotFrame g "position x (cut at the height of the circle centre)" "cyan a (circle), amber b (box), white = result"
           , plotFn g (\x -> distA x cy cx cy) cyn 1.5 240
           , plotFn g (\x -> distB x cy) amb 1.5 240
           , plotFn g (\x -> combine (distA x cy cx cy) (distB x cy) (wOp w) k) ink 3 240
           , drawSelfTest env (wTest w) ] ]

event :: Env -> Event -> World -> IO World
event _ ev w = case ev of
  EventMotion _ -> pure w { wMoved = True }
  EventKey (Char c) Down _ _
    | c >= '1' && c <= '4' -> pure w { wOp = fromEnum c - fromEnum '1' }
  EventKey (SpecialKey KeyUp) Down _ _ -> pure w { wKIdx = min (length kChoices - 1) (wKIdx w + 1) }
  EventKey (SpecialKey KeyDown) Down _ _ -> pure w { wKIdx = max 0 (wKIdx w - 1) }
  EventKey (SpecialKey KeySpace) Down _ _ -> pure w { wStripes = not (wStripes w) }
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 4 で k を 0 → 0.8 にしながら、円を四角に近づけよう。とけ始める距離は k と同じ
-- 2. 3 の差を max (−b) a にすると、何から何を引くことになる？
-- 3. 形を 3 つにしよう：softMin (softMin a b k) c k。c は sdDisk (x − 0.8) (y + 0.5) 0.2 など
-- 4. 断面のグラフで、白い線（結果）がいつも a と b のどちらか以下になっているのを確かめよう（なめらかな和のとき）

-- ---- 自己テスト（同じ式で）
selfTest :: [(String, Bool)]
selfTest =
  let smp = withSeed 505 (replicateR 2000 (do
        x <- rndRange (-2) 2
        y <- rndRange (-1.2) 1.2
        cx <- rndRange (-1) 1
        cy <- rndRange (-0.6) 0.6
        k <- rndRange 0.01 1
        pure (distA x y cx cy, distB x y, k)))
      opsOk = and [ combine a b 0 0 == u && combine a b 1 0 == n && combine a b 2 0 == s
                  | (a, b, _) <- smp, let u = if a < b then a else b, let n = if a > b then a else b, let s = if negate a > b then negate a else b ]
      below = and [ sm <= min a b + 1e-15 && sm >= min a b - k / 4 - 1e-12 | (a, b, k) <- smp, let sm = softMin a b k ]
      eqK = and [ not (abs (a - b) >= k) || softMin a b k == min a b | (a, b, k) <- smp ]
      toMin = and [ abs (softMin a b 1e-4 - min a b) <= 2.5e-5 + 1e-15 | i <- [0 .. 199 :: Int], let a = sin (i2d i), let b = cos (i2d i * 1.3) ]
      lip = and [ lipschitzOk (\x y -> combine (distA x y 0.42 0.2) (distB x y) op 0.3) 2000 1.5 (50 + op) | op <- [0 .. 3] ]
      probe = and [ renderProbe (pixelColor (World op 3 True True []) 1.6 (0.42, 0.2) 0.2) | op <- [0 .. 3] ]
  in [ ("和・積・差 = 小さいほう・大きいほう・(−a と b の大きいほう)（2000 点、ちょうど）", opsOk)
     , ("なめらかな min は min 以下で、下がるのは k/4 まで（2000 点、k = 0.01〜1）", below)
     , ("|a − b| ≥ k なら、なめらかな min = ふつうの min（ちょうど）", eqK)
     , ("a = b のとき、ちょうど k/4 下がる：softMin(0.3, 0.3, 0.2) = 0.3 − 0.05", near (softMin 0.3 0.3 0.2) 0.25 1e-12)
     , ("k → 0（k = 1e-4）で、なめらかな min はふつうの min に近づく（差 ≤ k/4）", toMin)
     , ("和・積・差・なめらかな和の 4 つとも 1-リプシッツ（各 2000 組、円の中心 (0.42, 0.2)）", lip)
     , ("CPU の描画関数（シェーダーの代わり）が、4 つの合わせ方で画用紙 8 × 6 の全部の画素を有限の色で塗った（真っ黒ではない）", probe) ]

-- ==================================================
-- ここから下は「シェーダーの道具」（中身は読まなくても OK。消さないでね）
-- Haskell にはシェーダー（GPU）がないので、p5.js 版の「JS 版の同じ式」を CPU で画素ごとに計算し、
-- 粗い画素の絵（pixelImage）にして拡大する。座標は p5.js 版と同じ（左上が原点、y は下向き）、
-- シェーダーの uv は左下が (0, 0)、右上が (1, 1)。計算は Double（倍精度）、描くときだけ Float
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列
-- ==================================================
-- ---- 色と小さな道具（夜のスクリーン：濃い紺の地に明るい文字、アクセントは電気のシアンと温かいアンバー）
type RGB = (Float, Float, Float)

bgc, ink, cyn, amb, grn, coral, lilac, dimc, panelc, linec :: RGB
bgc = (9, 13, 32)                             -- 背景（濃い紺）
ink = (232, 238, 250)                         -- 文字（白に近い）
cyn = (64, 222, 255)
amb = (255, 178, 64)
grn = (110, 226, 160)
coral = (255, 112, 112)
lilac = (184, 154, 255)
dimc = (150, 162, 196)
panelc = (12, 18, 42)
linec = (60, 76, 124)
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

-- GLSL と同じ名前・同じ定義の関数（p5.js 版の JS 版と同じ式）
type C3 = (Double, Double, Double)            -- 色（0〜1）。GLSL の vec3

fract1 :: Double -> Double                    -- GLSL の fract
fract1 x = x - floorD x

floorD :: Double -> Double                    -- GLSL の floor（小数のまま。NaN なら 0）
floorD x
  | abs x < 1e15 = fromIntegral (floor x :: Int)
  | isNaN x = 0
  | otherwise = x

modGL :: Double -> Double -> Double           -- GLSL の mod（負の数でも 0〜y）
modGL x y = x - y * floorD (x / y)

mixv :: Double -> Double -> Double -> Double  -- GLSL の mix
mixv a b t = a + (b - a) * t

mix3 :: C3 -> C3 -> Double -> C3
mix3 (a1, a2, a3) (b1, b2, b3) t = (mixv a1 b1 t, mixv a2 b2 t, mixv a3 b3 t)

sc3 :: Double -> C3 -> C3
sc3 k (a, b, c) = (k * a, k * b, k * c)

add3c :: C3 -> C3 -> C3
add3c (a1, a2, a3) (b1, b2, b3) = (a1 + b1, a2 + b2, a3 + b3)

stepFn :: Double -> Double -> Double          -- GLSL の step
stepFn e x = if x < e then 0 else 1

smoothStep :: Double -> Double -> Double -> Double   -- GLSL の smoothstep
smoothStep e0 e1 x = let t = clampv ((x - e0) / (e1 - e0)) 0 1 in t * t * (3 - 2 * t)

signD :: Double -> Double                     -- Math.sign
signD v = if v > 0 then 1 else if v < 0 then -1 else v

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

-- ---- 2D の距離関数（符号つき：外 +、中 −、ふち 0）
sdDisk :: Double -> Double -> Double -> Double                    -- 円
sdDisk x y r = sqrt (x * x + y * y) - r

sdRect :: Double -> Double -> Double -> Double -> Double          -- 四角（半分の幅 bx、半分の高さ by）
sdRect x y bx by =
  let qx = abs x - bx
      qy = abs y - by
      ox = max qx 0
      oy = max qy 0
  in sqrt (ox * ox + oy * oy) + min (max qx qy) 0

sdSeg :: Double -> Double -> Double -> Double -> Double -> Double -> Double   -- 線分 a〜b（太さ 0）
sdSeg x y ax ay bx by =
  let pax = x - ax
      pay = y - ay
      bax = bx - ax
      bay = by - ay
      h = clampv ((pax * bax + pay * bay) / (bax * bax + bay * bay + 1e-12)) 0 1
      dx = pax - bax * h
      dy = pay - bay * h
  in sqrt (dx * dx + dy * dy)

sdTriEq :: Double -> Double -> Double -> Double                   -- 正三角形（上向き、半分の辺 r）
sdTriEq x0 y0 r =
  let k = sqrt 3
      x1 = abs x0 - r
      y1 = y0 + r / k
      (x2, y2) = if x1 + k * y1 > 0 then ((x1 - k * y1) / 2, (-k * x1 - y1) / 2) else (x1, y1)
      x3 = x2 - clampv x2 (-2 * r) 0
  in negate (sqrt (x3 * x3 + y2 * y2)) * signD y2

softMin :: Double -> Double -> Double -> Double  -- なめらかな min：差が k より小さいところだけ、角を丸めて少し下げる（いちばん下げても k/4）
softMin a b k
  | k <= 1e-6 = min a b
  | otherwise = let h = max (k - abs (a - b)) 0 / k in min a b - h * h * k * 0.25

opSub :: Double -> Double -> Double           -- b から a を引く
opSub a b = max (negate a) b

repeatCoord :: Double -> Double -> Double     -- 間隔 c でくり返す（−c/2〜c/2 に戻す）
repeatCoord x c = x - c * floorD (x / c + 0.5)

rot2 :: Double -> Double -> Double -> V2
rot2 x y a = let c = cos a
                 s = sin a
             in (c * x - s * y, s * x + c * y)

foldPolar :: Double -> Double -> Double -> V2  -- n 回の回転対称 + 鏡：角度を 0〜π/n にたたむ
foldPolar x y n =
  let sec = 2 * pi / n
      a0 = atan2 y x
      a = abs (modGL (a0 + sec * 0.5) sec - sec * 0.5)
      r = sqrt (x * x + y * y)
  in (r * cos a, r * sin a)

-- ---- 距離関数の性質「1-リプシッツ」：2 点の距離の値の差は、2 点の間の長さを超えない |d(p) − d(q)| ≤ |p − q|
lipschitzOk :: (Double -> Double -> Double) -> Int -> Double -> Int -> Bool   -- 種つきの乱数で nPairs 組（近い組と遠い組をまぜる）
lipschitzOk fn nPairs spread sd = withSeed (if sd == 0 then 12345 else sd) (go 0 True)
  where
    go i ok
      | i >= nPairs = pure ok
      | otherwise = do
          px <- rndRange (-spread) spread
          py <- rndRange (-spread) spread
          r <- if odd i then rndRange 0 0.05 else rndRange 0 spread
          a <- rndRange 0 (2 * pi)
          let qx = px + r * cos a
              qy = py + r * sin a
              lhs = abs (fn px py - fn qx qy)
              rhs = hypot (px - qx) (py - qy)
          go (i + 1) (ok && lhs <= rhs + 1e-9)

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

-- 凡例：items = [(色, 名前, 点線か)]
legend :: Float -> Float -> [(RGB, String, Bool)] -> Picture
legend x y items = Pictures
  [ Pictures [ Color (col c) (if dsh then dashLine 3 x yy (x + 18) yy 4 3 else lineW 3 (x, yy) (x + 18, yy)), sayLM s (x + 26) yy 14 (col ink) ]
  | (k, (c, s, dsh)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]

log10Safe :: Double -> Double
log10Safe v = logBase 10 (maxN 1e-12 v)

-- グラフの枠（p5.js 版の plotFrame）と y = fn x の折れ線（plotFn）
plotFrame :: G -> String -> String -> Picture
plotFrame g xl yl = Pictures
  [ hudPanel (gx g - 46) (gy g - 30) (gw g + 62) (gh g + 62) 225
  , Color (col linec) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , if gy0 g < 0 && gy1 g > 0 then Color (colA 180 linec) (Line [(gx g, gY g 0), (gx g + gw g, gY g 0)]) else Blank
  , sayRM (precN 3 (gy1 g)) (gx g - 4) (gy g) 14 (col dimc)
  , sayRM (precN 3 (gy0 g)) (gx g - 4) (gy g + gh g) 14 (col dimc)
  , sayT (precN 3 (gx0 g)) (gx g) (gy g + gh g + 3) 14 (col dimc) False
  , sayR (precN 3 (gx1 g)) (gx g + gw g) (gy g + gh g + 17) 14 (col dimc)
  , say yl (gx g) (gy g - 10) 14 (col ink)
  , sayC xl (gx g + gw g / 2) (gy g + gh g + 30) 14 (col ink) ]

plotFn :: G -> (Double -> Double) -> RGB -> Float -> Int -> Picture
plotFn g fn c sw n =
  Color (col c) (polyline sw [ (gX g x, gY g y) | i <- [0 .. n], let x = gx0 g + (gx1 g - gx0 g) * i2d i / i2d n, let y = fn x, isFin y ])

-- ---- CPU の「シェーダー」：画面を k × k 画素のマスに分け、マスのまん中の uv で式を計算して塗る
-- fn u v → 色（0〜1）。u は左 0〜右 1、v は下 0〜上 1（GLSL の vUv と同じ向き）
shadeGrid :: Int -> Int -> (Double -> Double -> C3) -> Int -> Int -> (Word8, Word8, Word8)
shadeGrid gw gh fn i j =
  let (r, g, b) = fn ((i2d i + 0.5) / i2d gw) (1 - (i2d j + 0.5) / i2d gh)
  in (q8 r, q8 g, q8 b)

q8 :: Double -> Word8                         -- 0〜1 → 0〜255 に四捨五入（はみ出しと NaN は切りつめ。8 ビットの画面と同じ）
q8 v = if isNaN v then 0 else fromIntegral (floorI (clampv v 0 1 * 255 + 0.5))

-- 画面いっぱい（gloss の座標でまん中に置く）。k = 1 マスの画素数
shadeFull :: Env -> Int -> (Double -> Double -> C3) -> Picture
shadeFull env k fn =
  let (gw, gh) = gridSize env k
  in Scale (envW env / i2f gw) (envH env / i2f gh) (pixelImage gw gh 1 (shadeGrid gw gh fn))

gridSize :: Env -> Int -> (Int, Int)
gridSize env k = (max 8 (ceiling (envW env / i2f k)), max 6 (ceiling (envH env / i2f k)))

-- p5.js 座標の左上 (x, y)、大きさ w × h に、gw × gh 画素の絵を拡大して置く（view の中で使う）
shadeAt :: Float -> Float -> Float -> Float -> Int -> Int -> (Double -> Double -> C3) -> Picture
shadeAt x y w h gw gh fn =
  Translate (x + w / 2) (y + h / 2) (Scale (w / i2f gw) (negate h / i2f gh) (pixelImage gw gh 1 (shadeGrid gw gh fn)))

-- 少しずつ描く絵（レイマーチングは重いので、1 フレームに数行ずつ計算して、ためておく）
data Prog = Prog { pgW :: !Int, pgH :: !Int, pgRow :: !Int, pgDone :: !Bool, pgBuf :: !(U.Vector Word8) }

progNew :: Int -> Int -> Prog
progNew w h = Prog w h 0 False (U.replicate (w * h * 3) 0)

-- 上から 1 行ずつ、ms ミリ秒たつまで計算する（少なくとも 1 行。最後まで行ったら上に戻って描き直す）
-- fn i j は画素 (i, j)（上が j = 0）の色。pgRow pg == 0 のときが新しい 1 枚の始まり
progStep :: Double -> (Int -> Int -> C3) -> Prog -> IO Prog
progStep ms fn pg
  | w <= 0 || h <= 0 = pure pg
  | otherwise = do
      t0 <- getMonotonicTime
      mb <- U.thaw (pgBuf pg)
      let row j = forM_ [0 .. w - 1] (\i -> do
                    let (a, b, c) = fn i j
                        o = 3 * (j * w + i)
                    UM.unsafeWrite mb o (q8 a)
                    UM.unsafeWrite mb (o + 1) (q8 b)
                    UM.unsafeWrite mb (o + 2) (q8 c))
          go j = do
            row j
            t <- getMonotonicTime
            if j + 1 >= h || (t - t0) * 1000 >= ms then pure (j + 1) else go (j + 1)
      r1 <- go (pgRow pg)
      buf <- U.unsafeFreeze mb
      pure pg { pgRow = if r1 >= h then 0 else r1, pgDone = pgDone pg || r1 >= h, pgBuf = buf }
  where
    w = pgW pg
    h = pgH pg

-- 描き直しを上から始める（設定を変えたとき）
progRestart :: Prog -> Prog
progRestart pg = pg { pgRow = 0 }

-- 画面いっぱいに置く（gloss の座標）
progFull :: Env -> Prog -> Picture
progFull env pg = Scale (envW env / i2f (pgW pg)) (envH env / i2f (pgH pg)) (progImage pg)

progImage :: Prog -> Picture
progImage pg =
  let w = pgW pg
      b = pgBuf pg
  in pixelImage w (pgH pg) 1 (\i j -> let o = 3 * (j * w + i) in (U.unsafeIndex b o, U.unsafeIndex b (o + 1), U.unsafeIndex b (o + 2)))

-- 画素 (i, j) の uv（GLSL の vUv）
pixUv :: Int -> Int -> Int -> Int -> V2
pixUv w h i j = ((i2d i + 0.5) / i2d w, 1 - (i2d j + 0.5) / i2d h)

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

-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w。1 以下は細い線）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> if w <= 1 then Line pts else thickPath w pts
  _ -> Blank

-- 半透明の板（p5.js 版の hudPanel：角の丸い枠つきの四角。a = 不透明さ 0〜255）
hudPanel :: Float -> Float -> Float -> Float -> Float -> Picture
hudPanel x y w h a = Pictures [Color (colA a panelc) (rectTL x y w h), Color (col linec) (frameTL 1 x y w h)]

-- 文字（左揃え、y は文字の下の線。大きさは 14 より小さくしない）
hudNote :: String -> Float -> Float -> RGB -> Float -> Picture
hudNote s x y c sz = say s x y (max 14 sz) (col c)

-- 左上の見出しと操作の説明（うす暗い板の上に。説明は幅に合わせて折り返す）
hudTitle :: Env -> Float -> String -> String -> Picture
hudTitle env w0 t s =
  let w = min (envW env - 40) w0
      ls = wrapText (w - 30) 14 s
  in Pictures ( hudPanel 20 14 w (58 + 19 * i2f (length ls)) 200
              : say t 34 42 20 (col ink)
              : [ say ln 34 (66 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] ls ] )

-- 小さな絵を板の上に拡大して貼る（画素がわかるように、ぼかさない）
showInset :: Float -> Float -> Float -> Float -> String -> Picture -> Picture
showInset x y w h title img = Pictures [hudPanel (x - 8) (y - 30) (w + 16) (h + 40) 225, hudNote title x (y - 10) ink 14, img]

-- 背景（濃い紺）
nightBoard :: Env -> Picture
nightBoard env = Color (col bgc) (rectTL 0 0 (envW env) (envH env))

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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col grn else col coral)

-- シェーダーの代わりの確認：CPU の描画関数で 8 × 6 の画用紙を塗る → 48 画素すべてが有限の色で、全部が真っ黒ではない
renderProbe :: (Double -> Double -> C3) -> Bool
renderProbe fn =
  let px = [ fn ((i2d i + 0.5) / 8) (1 - (i2d j + 0.5) / 6) | j <- [0 .. 5 :: Int], i <- [0 .. 7 :: Int] ]
      fin = [ () | (r, g, b) <- px, all isFin [r, g, b] ]
      lit = [ () | (r, g, b) <- px, q8 r > 0 || q8 g > 0 || q8 b > 0 ]
  in length fin == 48 && not (null lit)
