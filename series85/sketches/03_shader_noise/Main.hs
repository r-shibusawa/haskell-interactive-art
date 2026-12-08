-- ============================================
-- 03 GPU でノイズ ─ 格子の点ごとにハッシュで乱数を置き、あいだをなめらかにつなぐと「値ノイズ」。細かさ 2 倍・強さ 1/2 を
-- 重ねると fBm（雲のような模様）。座標をノイズでずらす（ドメインワープ）と、流れるような模様になる。
-- 下のグラフは画面のまん中の横 1 本：線 = 倍精度で計算した値、点 = 描いた画素の 8 ビットの値を読み戻したもの（ノイズの基本はシリーズ 82）
-- Haskell 版は 8 × 8 画素のマスで計算し、重いので 1 フレームに数行ずつ描き進める（上から下へ描き直しが走る）
-- 操作：1 値ノイズ / 2 fBm / 3 ワープ / 4 大理石 ／ ↑↓ 重ねる枚数 ／ ← → 大きさ ／ スペース 流す ⇔ 止める ／ N 種 ／ S 保存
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
cellPx = 8                                    -- ★ 1 マスの画素数

budgetMs :: Double
budgetMs = 5                                  -- ★ 1 フレームで計算に使う時間（ミリ秒）

lineN :: Int
lineN = 256                                   -- ★ くらべる横 1 本の画素の数

modeNames :: [String]
modeNames =
  [ "value noise (smoothly join lattice randoms)"
  , "fBm (layers: 2x finer, 1/2 as strong)"
  , "domain warp (noise at a noise-shifted place)"
  , "marble (sin stripes bent by noise)" ]

-- いま描いている 1 枚の設定（描き始めに固定して、1 枚の中で混ざらないようにする）
data Snap = Snap { snMode, snOct :: !Int, snScale :: !Double, snShift :: !V2 }

data World = World
  { wMode    :: !Int
  , wOct     :: !Int                          -- 重ねる枚数 1〜8
  , wScale   :: !Int                          -- 大きさ 1〜16
  , wSeed    :: !Int
  , wOff     :: !V2                           -- 種から決めたずらし
  , wFlow    :: !Bool
  , wTime    :: !Double
  , wProg    :: !Prog                         -- 描き進めている絵
  , wSnap    :: !Snap
  , wLine    :: !(U.Vector Double)            -- まん中の横 1 本：倍精度の値
  , wLineB   :: !(U.Vector Double)            -- 同じ場所の画素の 8 ビットの値 / 255
  , wLineD   :: !Double                       -- 最大の差（/255）
  , wDirty   :: !Bool                         -- 設定を変えた → 横 1 本をくらべ直す
  , wTest    :: [(String, Bool)] }

initial :: World
initial = newSeed 3 (World 1 5 4 3 (0, 0) True 0 (progNew 160 100) (Snap 1 5 4 (0, 0)) U.empty U.empty 0 True [])

main :: IO ()
main = runSketch (sketch "85-03 Shader noise" initial)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure initial { wTest = selfTest }
  , skStep  = step
  , skDraw  = draw
  , skEvent = event }

newSeed :: Int -> World -> World
newSeed sd w = let (a, b) = withSeed sd ((,) <$> rndInt 200 <*> rndInt 200)
               in w { wSeed = sd, wOff = (i2d a, i2d b), wDirty = True, wProg = progRestart (wProg w) }

-- シェーダーの fieldValue と同じ式
fieldValue :: Int -> Int -> Double -> Double -> Double
fieldValue mode oct x y = case mode of
  0 -> valueNoise x y
  1 -> fbmV x y oct
  2 -> let qx = fbmV x y oct                               -- ドメインワープ：ノイズでずらした場所のノイズ
           qy = fbmV (x + 5) (y + 1) oct
       in fbmV (x + 2 * qx) (y + 2 * qy) oct
  _ -> 0.5 + 0.5 * sin (x * 2 + 6 * fbmV x y oct)          -- 大理石：しまをノイズでゆがめる

-- 画素の色（シェーダーの main と同じ）。aspect = 横 ÷ 縦
fragment :: Double -> Snap -> Double -> Double -> C3
fragment aspect sn u v =
  let (s0, s1) = snShift sn
      val = fieldValue (snMode sn) (snOct sn) ((u - 0.5) * aspect * snScale sn + s0) ((v - 0.5) * snScale sn + s1)
      c1 = mix3 (0.03, 0.05, 0.16) (0.2, 0.78, 1) (smoothStep 0.2 0.65 val)
      c2 = mix3 c1 (1, 0.92, 0.78) (smoothStep 0.6 0.9 val)
  in if snMode sn == 3 then mix3 (0.08, 0.07, 0.12) (1, 0.7, 0.3) val else c2

shiftNow :: World -> V2
shiftNow w = let (a, b) = wOff w in (a + 0.12 * wTime w, b + 0.05 * wTime w)

snapNow :: World -> Snap
snapNow w = Snap (wMode w) (wOct w) (i2d (wScale w)) (shiftNow w)

-- まん中の横 1 本：倍精度の値と、描くときの 8 ビットの値（灰色で描いた画素を読み戻したもの）
compareLine :: Double -> World -> World
compareLine aspect w =
  let (s0, s1) = shiftNow w
      vals = U.generate lineN (\i -> fieldValue (wMode w) (wOct w) (((i2d i + 0.5) / i2d lineN - 0.5) * aspect * i2d (wScale w) + s0) s1)
      bytes = U.map (\v -> fromIntegral (q8 v) / 255) vals
      diff = U.maximum (U.cons 0 (U.zipWith (\a b -> abs (a - b) * 255) vals bytes))
  in w { wLine = vals, wLineB = bytes, wLineD = diff, wDirty = False }

step :: Env -> Float -> World -> IO World
step env dt w0 = do
  let (gw, gh) = gridSize env cellPx
      aspect = realToFrac (envW env / envH env)
      w1 = w0 { wTime = if wFlow w0 then wTime w0 + realToFrac dt else wTime w0
              , wProg = if pgW (wProg w0) /= gw || pgH (wProg w0) /= gh then progNew gw gh else wProg w0 }
      w2 = if pgRow (wProg w1) == 0 then w1 { wSnap = snapNow w1 } else w1      -- 新しい 1 枚の始まり
      sn = wSnap w2
  pg <- progStep budgetMs (\i j -> let (u, v) = pixUv gw gh i j in fragment aspect sn u v) (wProg w2)
  let w3 = w2 { wProg = pg }
  pure (if wDirty w3 || envFrame env `mod` 30 == 0 then compareLine aspect w3 else w3)   -- 0.5 秒ごと（と設定を変えたとき）にくらべ直す

draw :: Env -> World -> Picture
draw env w =
  let wd = envW env
      ht = envH env
      g = G 70 (ht - 190) 560 140 0 1 0 1
      lineAt x = outAt (wLine w) (min (lineN - 1) (floorI (x * i2d lineN)))
  in Pictures
       [ progFull env (wProg w)
       , view env
           [ hudTitle env 760 "Noise on the GPU: hash -> value noise -> fBm -> warp"
               "1 value noise / 2 fBm / 3 warp / 4 marble  |  up / down: layers  |  left / right: scale  |  space: flow / stop  |  N seed  |  S save"
           , Color (colA 120 ink) (Pictures [ Line [(x, ht / 2), (x + 7, ht / 2)] | x <- takeWhile (< wd) (iterate (+ 14) 0) ])
           , plotFrame g "position along the middle row (dashed)" "value (0..1)"
           , if U.null (wLine w) then Blank else plotFn g lineAt cyn 2 (lineN - 1)
           , Color (col amb) (Pictures [ circleAt (gX g ((i2d i + 0.5) / i2d lineN)) (gY g (outAt (wLineB w) i)) 5 | i <- [0, 8 .. lineN - 1], not (U.null (wLineB w)) ])
           , hudPanel 660 (ht - 190) 440 142 215
           , hudNote (at' modeNames (wMode w) "") 676 (ht - 162) ink 14
           , hudNote ("layers " ++ show (wOct w) ++ "   scale " ++ show (wScale w) ++ "   seed " ++ show (wSeed w)) 676 (ht - 136) cyn 14
           , hudNote "line = double value, dots = 8-bit pixel" 676 (ht - 110) dimc 14
           , hudNote ("pixel vs double: max " ++ fmtN (wLineD w) 1 ++ " / 255") 676 (ht - 84) (if wLineD w <= 3 then grn else amb) 15
           , hudNote "(CPU grid, drawn a few rows per frame)" 676 (ht - 60) dimc 14
           , drawSelfTest env (wTest w) ] ]

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (Char c) Down _ _
    | c >= '1' && c <= '4' -> pure (changed w { wMode = fromEnum c - fromEnum '1' })
    | c == 'n' || c == 'N' -> pure (newSeed (wSeed w + 1) w)
    | c == 's' || c == 'S' -> saveSvg ("noise_seed" ++ show (wSeed w)) env (draw env w) >> pure w
  EventKey (SpecialKey KeyUp) Down _ _ -> pure (changed w { wOct = min 8 (wOct w + 1) })
  EventKey (SpecialKey KeyDown) Down _ _ -> pure (changed w { wOct = max 1 (wOct w - 1) })
  EventKey (SpecialKey KeyRight) Down _ _ -> pure (changed w { wScale = min 16 (wScale w + 1) })
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure (changed w { wScale = max 1 (wScale w - 1) })
  EventKey (SpecialKey KeySpace) Down _ _ -> pure w { wFlow = not (wFlow w) }
  _ -> pure w
  where changed x = x { wDirty = True, wProg = progRestart (wProg x) }   -- 設定を変えたら上から描き直す

-- ---------- やってみよう ----------
-- 1. 2 で重ねる枚数を 1 → 8 にしよう。細かい部分が増えるが、大きな形は変わらない
-- 2. fieldValue の 3 番目（ワープ）の 2 * qx を 4 * qx にすると、ゆがみが強くなる
-- 3. 4 の sin (x * 2 + …) を sin (sqrt (x² + y²) * 4 + …) にすると、木の年輪のような模様に
-- 4. 下のグラフで、値ノイズは格子の点（整数の位置）でハッシュの値をちょうど通ることを確かめよう

-- ---- 自己テスト（同じノイズで）
selfTest :: [(String, Bool)]
selfTest =
  let rs = withSeed 303 (mapM (\i -> do
             x <- rndRange (-100) 300
             y <- rndRange (-100) 300
             a <- rndRange 0 (2 * pi)
             r <- rndRange 0 0.3
             let v = valueNoise x y
                 f = fbmV x y (1 + i `mod` 8)
                 ix = floorD x
                 iy = floorD y
                 dv = abs (valueNoise (x + r * cos a) (y + r * sin a) - v)
             pure ( v >= 0 && v < 1 && f >= 0 && f <= 1
                  , valueNoise ix iy == hash2i ix iy
                  , dv <= 1.5 * sqrt 2 * r + 1e-12
                  , fbmV x y 1 == valueNoise x y )) [0 .. 1999 :: Int])
      digest sd = let (o0, o1) = withSeed sd ((,) <$> rndInt 200 <*> rndInt 200)
                  in foldl' (\s (i, j) -> (s * 131 + toInteger (jsRound (fbmV (i2d o0 + i2d i * 0.37) (i2d o1 + i2d j * 0.37) 5 * 1e6))) `mod` 1000000007) (0 :: Integer)
                       [ (i, j) | j <- [0 .. 23 :: Int], i <- [0 .. 23 :: Int] ]
      probe = and [ renderProbe (fragment 1.6 (Snap m 5 4 (3, 7))) | m <- [0 .. 3] ]
  in [ ("値ノイズは 0〜1 未満、fBm（1〜8 枚）は 0〜1 の中（2000 点）", all (\(a, _, _, _) -> a) rs)
     , ("格子の点（整数の位置）では、値ノイズ = その点のハッシュ（ちょうど）", all (\(_, b, _, _) -> b) rs)
     , ("なめらか：近い 2 点の差 ≤ 1.5·√2·（2 点の距離）（2000 組。3t² − 2t³ の傾きは最大 1.5）", all (\(_, _, c, _) -> c) rs)
     , ("fBm を 1 枚だけ重ねると、値ノイズそのもの", all (\(_, _, _, d) -> d) rs)
     , ("同じ種なら同じ模様（24 × 24 点の値を 1e-6 に丸めたハッシュが一致）、ちがう種ならちがう", digest 9 == digest 9 && digest 9 /= digest 10)
     , ("CPU の描画関数（シェーダーの代わり）が、4 つの模様で画用紙 8 × 6 の全部の画素を有限の色で塗った（真っ黒ではない）", probe) ]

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

-- ---- 格子の点ごとの乱数（ハッシュ関数）と値ノイズ。整数の計算だけなので GPU でも JS でも Haskell でも同じ値
-- permute(x) = (34x² + x) を 289 で割った余り。2 回使って (i, j) を 0〜288 の数にし、289 で割る
mod289 :: Double -> Double
mod289 x = x - 289 * floorD (x / 289)

permute289 :: Double -> Double
permute289 x = mod289 ((x * 34 + 1) * x)

hash2i :: Double -> Double -> Double          -- 0〜288/289
hash2i i j = permute289 (mod289 (permute289 (mod289 i) + mod289 j)) / 289

valueNoise :: Double -> Double -> Double      -- 格子の 4 つの角の乱数を、なめらかな重み（3t² − 2t³）で混ぜる → 0〜1
valueNoise x y =
  let ix = floorD x
      iy = floorD y
      fx = x - ix
      fy = y - iy
      ux = fx * fx * (3 - 2 * fx)
      uy = fy * fy * (3 - 2 * fy)
      a = hash2i ix iy
      b = hash2i (ix + 1) iy
      c = hash2i ix (iy + 1)
      d = hash2i (ix + 1) (iy + 1)
  in mixv (mixv a b ux) (mixv c d ux) uy

fbmV :: Double -> Double -> Int -> Double     -- fBm：細かさ 2 倍・強さ 1/2 のノイズを oct 枚重ねて、合計の強さで割る（0〜1）
fbmV x0 y0 oct = go 0 x0 y0 0.5 0 0
  where
    go :: Int -> Double -> Double -> Double -> Double -> Double -> Double
    go !i !x !y !amp !s !tot
      | i >= 8 || i >= oct = if tot > 0 then s / tot else 0
      | otherwise = go (i + 1) (x * 2 + 17) (y * 2 + 31) (amp * 0.5) (s + amp * valueNoise x y) (tot + amp)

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
