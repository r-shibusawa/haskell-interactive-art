-- ============================================
-- 10 空気感と素材 ─ 同じ距離関数から、絵をぐっと本物らしくする 4 つの効果を作る。
-- AO（アンビエント・オクルージョン）：法線の向きに少し進んだ点が物に近ければ、すき間や角なので暗く。
-- やわらかい影：光へ向かう途中で物に「どれだけ近づいたか」で影のふちをぼかす。霧：遠いほど空の色に混ぜる（exp(−密度·t)）。床の市松模様
-- Haskell 版は同じ式を CPU で 8 × 8 画素のマスごとに計算し、1 フレームに数行ずつ描く（カメラは 1 枚の描き始めのもの）
-- 操作：1 AO / 2 やわらかい影（切ると硬い影）/ 3 霧 / 4 床の模様 をそれぞれ オン ⇔ オフ ／ ↑↓ 影のやわらかさ k ／ ドラッグ カメラを回す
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

kChoices :: [Double]
kChoices = [2, 4, 8, 16, 32]                  -- ★ やわらかい影の k（小さいほどぼける）

fogDensity :: Double
fogDensity = 0.06                             -- ★ 霧の濃さ

cellPx :: Int
cellPx = 8                                    -- ★ 1 マスの画素数

budgetMs :: Double
budgetMs = 4.5                                -- ★ 1 フレームで計算に使う時間（ミリ秒）

fxNames :: [String]
fxNames = ["AO", "soft shadow", "fog", "floor pattern"]

-- 1 枚ぶんの設定（描き始めに決める）
data Shot = Shot { shYaw :: !Double, shPitch :: !Double, shOn :: ![Bool], shK :: !Double }

data World = World
  { wOn    :: ![Bool]                         -- (AO, やわらかい影, 霧, 床の模様)
  , wKIdx  :: !Int
  , wYaw   :: !Double
  , wPitch :: !Double
  , wLast  :: !(Float, Float)                 -- 前のマウスの位置（ドラッグの量を出す）
  , wShot  :: !Shot
  , wProg  :: !Prog
  , wTest  :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "85-10 AO, fog and materials" (world0 (progNew 160 100) []))
  { skBack  = col bgc
  , skStart = \env -> do
      printSelfTest selfTest
      let (gw, gh) = gridSize env cellPx
      pure (world0 (progNew gw gh) selfTest)
  , skStep  = step
  , skDraw  = draw
  , skEvent = event }

world0 :: Prog -> [(String, Bool)] -> World
world0 pg ts = World [True, True, True, True] 2 0.55 0.32 (0, 0) (Shot 0.55 0.32 [True, True, True, True] 8) pg ts

kOf :: World -> Double
kOf w = at' kChoices (wKIdx w) 8

-- ---- 場面の距離関数（シェーダーの mapScene と同じ式）
mapScene :: D3 -> Double
mapScene p@(D3 x y z) =
  let d0 = min y (sdBall3 (v3sub p (D3 (-1.6) 0.8 0.2)) 0.8)                       -- 床と、床に乗った球
      d1 = min d0 (opSub (sdBall3 (v3sub p (D3 1.2 1.3 0.5)) 0.75) (sdBlock3 (v3sub p (D3 1.2 0.7 (-0.2))) 1.0 0.7 0.7))   -- 球でえぐった箱
      qx = x - 0.9 * clampv (floorD (x / 0.9 + 0.5)) (-3) 3                         -- 柱を 7 本（くり返しを 7 回で止める）
  in min d1 (sdBlock3 (D3 qx (y - 1.1) (z + 2.6)) 0.18 1.1 0.18)
  -- `min` sdTorus3 (v3sub p (D3 (-0.2) 0.3 1.6)) 0.5 0.2 を足すと輪が増える（自己テストの値は変わらない）

fogFactor :: Double -> Double
fogFactor t = exp (negate fogDensity * t)

checkerJS :: Double -> Double -> Double
checkerJS x z = modGL (floorD x + floorD z) 2

-- ---- 1 つの画素の色（シェーダーの main と同じ式）
shade :: Shot -> Double -> Double -> Double -> C3
shade sh aspect u v =
  let ux = (u - 0.5) * aspect
      uy = v - 0.5
      yaw = shYaw sh
      pit = shPitch sh
      on i = at' (shOn sh) i True
      ro = D3 (8 * sin yaw * cos pit) (0.6 + 8 * sin pit) (8 * cos yaw * cos pit)
      rd = camRayDir ro (D3 0 0.7 (-0.5)) ux uy 1.7
      sky = (0.55 - 0.25 * uy, 0.62 - 0.25 * uy, 0.78 - 0.25 * uy)
      hit = traceRay ro rd mapScene 128 60
      t = hitT hit
      p@(D3 px py pz) = v3add ro (v3mul rd t)
      n = estNormal p mapScene
      lt = v3norm (D3 (-0.5) 0.75 0.45)
      base | py < 0.01 = let b = (0.62, 0.66, 0.78) in if on 3 then sc3 (0.7 + 0.3 * checkerJS px pz) b else b   -- 市松模様
           | pz < -2.2 = (0.3, 0.86, 1.0)
           | otherwise = (1.0, 0.68, 0.3)
      dif = max (v3dot n lt) 0
      p1 = v3add p (v3mul n 0.01)
      sha = if on 1 then softShadowJS p1 lt mapScene (shK sh)
            else if hitOk (traceRay p1 lt mapScene 64 20) then 0 else 1
      occ = if on 0 then calcAOJS p n mapScene else 1
      (b1, b2, b3) = base
      ds = dif * sha
      a = 0.28 * occ
      c0 = (b1 * (ds * 1.0 + a * 0.55), b2 * (ds * 0.95 + a * 0.65), b3 * (ds * 0.85 + a * 0.9))
      c1 = if on 2 then mix3 sky c0 (fogFactor t) else c0                       -- 霧：遠いほど空の色
      (r, g, b) = if hitOk hit then c1 else sky
      gam c = max 0 c ** 0.85
  in (gam r, gam g, gam b)

step :: Env -> Float -> World -> IO World
step env _ w = do
  let pg = wProg w
      sh = if pgRow pg == 0 then Shot (wYaw w) (wPitch w) (wOn w) (kOf w) else wShot w   -- 1 枚の描き始めに設定を決める
      aspect = realToFrac (envW env / envH env)
      fn i j = let (u, v) = pixUv (pgW pg) (pgH pg) i j in shade sh aspect u v
  pg' <- progStep budgetMs fn pg
  pure w { wShot = sh, wProg = pg' }

draw :: Env -> World -> Picture
draw env w =
  let ht = envH env
      pg = wProg w
  in Pictures
       [ progFull env pg
       , view env
           [ hudTitle env 760 "Atmosphere and materials: AO, soft shadow, fog, pattern"
               "1 AO / 2 soft shadow / 3 fog / 4 floor pattern (each on / off)  |  up/down shadow softness k  |  drag: turn the camera"
           , hudPanel 20 (ht - 166) 560 136 215
           , Pictures [ hudNote (show (i + 1) ++ " " ++ nm ++ ": " ++ (if o then "on" else "off")) (36 + i2f (i `mod` 2) * 240) (ht - 136 + i2f (i `div` 2) * 26) (if o then grn else dimc) 15
                      | (i, nm, o) <- zip3 [0 :: Int ..] fxNames (wOn w) ]
           , hudNote ("shadow softness k = " ++ jsNum (kOf w) ++ (if at' (wOn w) 1 True then "" else " (hard shadow: unused)") ++ "   fog = exp(-" ++ jsNum fogDensity ++ " t)") 36 (ht - 78) cyn 14
           , hudNote ("every effect just calls mapScene a few more times. CPU " ++ show (pgW pg) ++ " x " ++ show (pgH pg)) 36 (ht - 52) dimc 14
           , drawSelfTest env (wTest w) ] ]

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventMotion pos ->
    let (nx, ny) = toP5 env pos
        (ox, oy) = wLast w
        dx = realToFrac (nx - ox)
        dy = realToFrac (ny - oy)
        w' = w { wLast = (nx, ny) }
    in pure (if envDown env then w' { wYaw = wYaw w - dx * 0.006, wPitch = clampv (wPitch w + dy * 0.004) 0.05 1.2 } else w')
  EventKey (MouseButton LeftButton) Down _ pos -> pure w { wLast = toP5 env pos }
  EventKey (Char c) Down _ _
    | c >= '1' && c <= '4' -> let i = fromEnum c - fromEnum '1' in pure (restart w { wOn = modifyAt i not (wOn w) })
  EventKey (SpecialKey KeyUp) Down _ _ -> pure (restart w { wKIdx = min (length kChoices - 1) (wKIdx w + 1) })
  EventKey (SpecialKey KeyDown) Down _ _ -> pure (restart w { wKIdx = max 0 (wKIdx w - 1) })
  _ -> pure w
  where restart x = x { wProg = progRestart (wProg x) }

-- ---------- やってみよう ----------
-- 1. 1 で AO を切りかえて、柱の根もとや、えぐった穴の奥の明るさをくらべよう
-- 2. 2 でやわらかい影 ⇔ 硬い影。k を 2 と 32 でくらべると、影のふちはどう変わる？
-- 3. ★ fogDensity の 0.06 を 0.2 にすると、遠くの柱はどう見える？（自己テストの霧の性質はそのまま成り立つ）
-- 4. mapScene の最後のコメントの輪を足してみよう

-- ---- 自己テスト（同じ式で）
selfTest :: [(String, Bool)]
selfTest =
  let open = D3 4.5 0 3.5
      up = D3 0 1 0
      corner = D3 (0.9 * 1 + 0.18 + 0.03) 0 (-2.6)
      aoC = calcAOJS corner up mapScene
      sh = withSeed 1010 (replicateR 200 (do
        x <- rndRange (-4) 4
        z <- rndRange (-4) 4
        lx <- rndRange (-1) 1
        ly <- rndRange 0.2 1
        lz <- rndRange (-1) 1
        pure (softShadowJS (D3 x 0.005 z) (v3norm (D3 lx ly lz)) mapScene 8)))
      inR = all (\s -> s >= 0 && s <= 1) sh
      sOpen = softShadowJS (D3 4.5 0.01 3.5) up mapScene 8
      sUnder = softShadowJS (D3 (-1.1) 0.01 0.2) up mapScene 8
      chs = withSeed 1011 (replicateR 2000 (do { x <- rndRange (-20) 20; z <- rndRange (-20) 20; pure (x, z) }))
      chk = and [ checkerJS (x + 1) z == 1 - checkerJS x z && checkerJS x (z + 1) == 1 - checkerJS x z | (x, z) <- chs ]
      probe = and [ renderProbe (\u v -> shade (Shot 0.55 0.32 o 8) (8 / 6) u v) | o <- [[True, True, True, True], [False, False, False, False]] ]
  in [ ("物から離れた床の AO = 1（法線の向きに h 進んだ点の距離がちょうど h なので、さえぎりなし）", near (calcAOJS open up mapScene) 1 1e-12)
     , ("柱の根もと（柱から 0.03）の床の AO は 0.9 より小さい（すき間は暗い）", aoC < 0.9 && aoC >= 0)
     , ("やわらかい影の値は 200 点・いろいろな光の向きで 0〜1 の中", inR)
     , ("真上に何もなければやわらかい影 = 1（光が全部届く）、球の下（球の外）からなら 0.01 未満", near sOpen 1 1e-12 && sUnder < 0.01)
     , ("霧：t = 0 で 1、遠いほど小さく、exp なので f(a + b) = f(a)·f(b)", near (fogFactor 0) 1 1e-9 && fogFactor 10 < fogFactor 5 && near (fogFactor (3 + 4.5)) (fogFactor 3 * fogFactor 4.5) 1e-12)
     , ("市松模様：となりのマス（x か z を 1 ずらす）は必ず反対の色（2000 点）", chk)
     , ("CPU の描画関数（シェーダーの代わり）が、効果をすべてオン・すべてオフで画用紙 8 × 6 の全部の画素を有限の色で塗った（真っ黒ではない）", probe) ]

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

-- ---- 3D のベクトル（D3 x y z）と 3D の距離関数
data D3 = D3 {-# UNPACK #-} !Double {-# UNPACK #-} !Double {-# UNPACK #-} !Double deriving (Eq, Show)

v3add, v3sub, v3cross :: D3 -> D3 -> D3
v3add (D3 a b c) (D3 d e f) = D3 (a + d) (b + e) (c + f)
v3sub (D3 a b c) (D3 d e f) = D3 (a - d) (b - e) (c - f)
v3cross (D3 a b c) (D3 d e f) = D3 (b * f - c * e) (c * d - a * f) (a * e - b * d)

v3mul :: D3 -> Double -> D3
v3mul (D3 a b c) s = D3 (a * s) (b * s) (c * s)

v3dot :: D3 -> D3 -> Double
v3dot (D3 a b c) (D3 d e f) = a * d + b * e + c * f

v3len :: D3 -> Double
v3len (D3 a b c) = sqrt (a * a + b * b + c * c)

v3norm :: D3 -> D3
v3norm v = let l = v3len v
               l' = if l == 0 || isNaN l then 1 else l
           in v3mul v (1 / l')

sdBall3 :: D3 -> Double -> Double             -- 球
sdBall3 p r = v3len p - r

sdBlock3 :: D3 -> Double -> Double -> Double -> Double   -- 箱（半分の大きさ bx, by, bz）
sdBlock3 (D3 x y z) bx by bz =
  let qx = abs x - bx
      qy = abs y - by
      qz = abs z - bz
      ox = max qx 0
      oy = max qy 0
      oz = max qz 0
  in sqrt (ox * ox + oy * oy + oz * oz) + min (max qx (max qy qz)) 0

sdTorus3 :: D3 -> Double -> Double -> Double  -- 輪（ドーナツ）
sdTorus3 (D3 x y z) rr r = let a = sqrt (x * x + z * z) - rr in sqrt (a * a + y * y) - r

camRayDir :: D3 -> D3 -> Double -> Double -> Double -> D3   -- カメラ ro が ta を見るときの、画面の点 (u, v) を通る光線の向き（fl = 焦点距離）
camRayDir ro ta u v fl =
  let f = v3norm (v3sub ta ro)
      r = v3norm (v3cross f (D3 0 1 0))
      up = v3cross r f
  in v3norm (v3add (v3add (v3mul r u) (v3mul up v)) (v3mul f fl))

-- ---- スフィアトレーシング：今いる点の距離の値 d だけ進めば、どの物体にもぶつからない → くり返して表面に近づく
-- de p は 3D の距離関数。当たりの判定は d < 1e-4 + 5e-4·t（遠いほど少しゆるく）
data Hit = Hit { hitOk :: !Bool, hitT :: !Double, hitSteps :: !Int }

{-# INLINE traceRay #-}
traceRay :: D3 -> D3 -> (D3 -> Double) -> Int -> Double -> Hit
traceRay ro rd de maxSteps tMax = go 0 0
  where
    go !i !t
      | i >= 128 || i >= maxSteps = Hit False t maxSteps
      | otherwise =
          let d = de (v3add ro (v3mul rd t))
          in if d < 1e-4 + 5e-4 * t then Hit True t (i + 1)
             else let t' = t + d in if t' > tMax || isNaN t' then Hit False t' (i + 1) else go (i + 1) t'

{-# INLINE estNormal #-}
estNormal :: D3 -> (D3 -> Double) -> D3       -- 法線 = 距離関数の傾き（勾配）。x・y・z の両側の差で求める
estNormal (D3 x y z) de =
  let e = 1e-3
  in v3norm (D3 (de (D3 (x + e) y z) - de (D3 (x - e) y z)) (de (D3 x (y + e) z) - de (D3 x (y - e) z)) (de (D3 x y (z + e)) - de (D3 x y (z - e))))

{-# INLINE softShadowJS #-}
softShadowJS :: D3 -> D3 -> (D3 -> Double) -> Double -> Double   -- やわらかい影：光へ向かう途中で、物にどれだけ近づいたか（近いほど暗い）
softShadowJS ro rd de k = go (0 :: Int) 1 0.02
  where
    go !i !res !t
      | i >= 48 = clampv res 0 1
      | otherwise =
          let h = de (v3add ro (v3mul rd t))
              res' = min res (k * h / t)
              t' = t + clampv h 0.02 0.4
          in if res' < 0.001 || t' > 12 then clampv res' 0 1 else go (i + 1) res' t'

{-# INLINE calcAOJS #-}
calcAOJS :: D3 -> D3 -> (D3 -> Double) -> Double   -- アンビエント・オクルージョン：法線の向きに少し進んだ点が、物にどれだけ近いか
calcAOJS p n de = go (0 :: Int) 0 1
  where
    go !i !occ !sca
      | i >= 5 = clampv (1 - 3 * occ) 0 1
      | otherwise =
          let h = 0.01 + 0.12 * fromIntegral i / 4
              d = de (v3add p (v3mul n h))
          in go (i + 1) (occ + (h - d) * sca) (sca * 0.95)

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
