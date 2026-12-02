-- ============================================
-- 78-09 どの向きの力にも耐えるか ─ フォースクロージャ。接触ごとに摩擦円錐のふちの 2 本の力 f = n ± μt を作り、
--   力とモーメントの組（レンチ）w = (fx, fy, τ/ρ) にする（ρ = 物の大きさ）。平面のつかみでもレンチは 3 次元
--   レンチの凸包が原点を内側にふくむ ⇔ どんな向きの力・回す力にも、指の力の組み合わせで逆らえる（フォースクロージャ）
--   つかみの質 ε = 原点から凸包のいちばん近い面までの距離（いちばん弱い向きで、指の押す力の合計 1 あたりに耐えられる大きさ）
-- 操作：ドラッグ 接触点を動かす / ↑↓ μ / N 指 3 本 ⇔ 4 本 / 1〜3 物の形 / ← → 右の図を回す / R はじめから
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


fcol :: [RGB]                                 -- 指の色
fcol = [(28, 84, 170), (198, 42, 38), (36, 128, 68), (214, 116, 16)]

data World = World
  { wShape  :: !Int
  , wPoly   :: [P2]
  , wMu     :: !Double                        -- ★ 摩擦係数
  , wUs     :: [Double]                       -- 4 本の指のふちの位置（0〜1）
  , wNF     :: !Int                           -- 指の数（3 か 4）
  , wDrag   :: !Int
  , wYaw    :: !Double                        -- 右の図の向き
  , wRho    :: !Double                        -- 物の大きさ ρ
  , wTest   :: [(String, Bool)] }

makeShape :: Int -> [P2]
makeShape k = case k of
  0 -> regularPoly 6 1 0
  1 -> [(-1.1, -0.6), (1.1, -0.6), (1.1, 0.6), (-1.1, 0.6)]
  _ -> [ (cos a, sin a) | i <- [0 .. 31 :: Int], let a = (2 * pi * i2d i) / 32 ]

setShape :: Int -> World -> World
setShape k w = let p = makeShape k in w { wShape = k, wPoly = p, wRho = foldl' maxN (-1 / 0) [ hypot x y | (x, y) <- p ] }

restart :: World -> World
restart w = setShape 0 w { wMu = 0.3, wUs = [0.05, 0.4, 0.72, 0.9], wNF = 3, wYaw = 0.6 }

world0 :: World
world0 = restart (World 0 [] 0.3 [] 3 (-1) 0.6 1 [])

main :: IO ()
main = runSketch (sketch "78-09 Force closure and grasp quality" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \env _ w -> pure $! step env w
  , skDraw  = draw
  , skEvent = event }

-- 球の上にほぼ等間隔の n 方向（フィボナッチ）
fibDirs :: Int -> [W3]
fibDirs n = [ (r * cos a, r * sin a, z) | i <- [0 .. n - 1], let z = 1 - (2 * (i2d i + 0.5)) / i2d n, let r = sqrt (1 - z * z), let a = i2d i * 2.399963229728653 ]

-- 方向ごとにいちばん遠い点 → その最小（総当たりのたしかめ）
supportMin :: [W3] -> [W3] -> Double
supportMin ws dirs = foldl' (\m (u0, u1, u2) -> minN m (foldl' (\h (a, b, c) -> maxN h (u0 * a + u1 * b + u2 * c)) (-1 / 0) ws)) (1 / 0) dirs

ox, oy, sc :: Float
ox = 300
oy = 400
sc = 170

step :: Env -> World -> World
step env w =
  if wDrag w >= 0 && envDown env
    then let (mx, my) = mouseP env
             u = nearestU (wPoly w) (realToFrac ((mx - ox) / sc), realToFrac ((oy - my) / sc))
         in w { wUs = setAt (wDrag w) u (wUs w) }
    else w

draw :: Env -> World -> Picture
draw env w = view env
  [ gymFloor env
  , hudTitle env "Force closure: does the hull of the wrenches contain the origin? Grasp quality eps"
      "Drag move a contact   Up/Down mu   N 3 <-> 4 fingers   1-3 shape (hexagon, rectangle, circle)   Left/Right turn the right view   R restart"
  -- ---- 物と接触
  , Color (makeColorI 222 196 156 255) (Polygon objPts)
  , Color (col ink) (thickPath 2 (objPts ++ take 1 objPts))
  , Color (col ink) (circleAt (sX 0) (sY 0) 6)
  , Pictures [ Pictures [ drawCone (sX (ctX c)) (sY (ctY c)) c mu 90 fc
                        , Color (col fc) (circleAt (sX (ctX c)) (sY (ctY c)) 18)
                        , note (show (i + 1)) (sX (ctX c - ctNx c * 0.22) - 4) (sY (ctY c - ctNy c * 0.22) + 5) fc 15 ]
             | (i, c) <- zip [0 :: Int ..] cs, let fc = at' fcol i ink ]
  , case clWeak q of                          -- いちばん弱い向き（外向きの法線 n の向きの外からの力に、いちばん弱い）
      Nothing -> Blank
      Just f -> let (n0, n1, n2) = fcN f
                    l = hypot n0 n1
                in Pictures
                     [ if l > 0.05 then arrowLine 4 (col cpurp) (sX 0, sY 0) (sX 0 + f2 (n0 / l) * 110, sY 0 - f2 (n1 / l) * 110) 12 else Blank
                     , if abs n2 > 0.05 then Color (col cpurp) (thickPath 3 [ (sX 0 + 40 * cos a, sY 0 + 40 * sin a) | k <- [0 .. 24 :: Int], let a = -2.6 + 2.1 * i2f k / 24 ]) else Blank
                     , note ("purple = weakest direction (outside push" ++ (if abs n2 > 0.05 then ", " ++ (if n2 > 0 then "counterclockwise" else "clockwise") ++ " twist" else "") ++ ")") 40 690 cpurp 14 ]
  , say (if clFc q then "Force closure: resists any direction" else "Not force closure") 40 150 22 (col (if clFc q then cgreen else lred))
  , note ("eps = " ++ fmtN (clEps q) 4 ++ "  (mu = " ++ fmtN mu 2 ++ ", " ++ show (wNF w) ++ " fingers, " ++ show (length ws) ++ " wrenches, " ++ show (length (clFacets q)) ++ " facets)") 40 178 ink 15
  -- ---- 右：レンチの空間（3 次元を回して描く）
  , panelBox 660 100 590 600
  , Pictures [ let (p0x, p0y) = p3 (0, 0, 0)
                   (p1x, p1y) = p3 a
               in Pictures [Color (col dimc) (lineW 1 (p0x, p0y) (p1x, p1y)), note nm (p1x + 4) (if nm == "tau/rho" then p1y + 20 else p1y) dimc 14]
             | (a, nm) <- [((1.6, 0, 0), "fx"), ((0, 1.6, 0), "fy"), ((0, 0, 1.6), "tau/rho")] ]
  , Pictures [ let (i, j, k) = fcIJK f
                   pa = p3 (at' ws i (0, 0, 0))
                   pb = p3 (at' ws j (0, 0, 0))
                   pc = p3 (at' ws k (0, 0, 0))
                   isWeak = maybe False (sameFacet f) (clWeak q)
               in Pictures [ Color (colA (if isWeak then 90 else 18) hc) (Polygon [pa, pb, pc]), Color (colA 120 hc) (thickPath 1 [pa, pb, pc, pa]) ]
             | f <- clFacets q ]
  , Pictures [ Color (col (at' fcol (i `div` 2) ink)) (let (px, py) = p3 wr in circleAt px py 11) | (i, wr) <- zip [0 :: Int ..] ws ]
  , let (o0, o1) = p3 (0, 0, 0)
    in Pictures [ Color (col ink) (circleAt o0 o1 9)
                , if clFc q then Color (col cpurp) (ringAt o0 o1 (2 * f2 (clEps q) * s3) 2) else Blank ]
  , note "Wrench space (fx, fy, tau/rho): dots = cone-edge wrenches" 676 128 ink 14
  , note "color = finger   faces = hull   black = origin   purple = eps ball" 676 150 dimc 14
  , note "dark face = face nearest to the origin (the weakest direction)" 676 676 dimc 14
  , drawSelfTest env (wTest w) ]
  where
    mu = wMu w
    sX x = ox + f2 x * sc
    sY y = oy - f2 y * sc
    objPts = [ (sX x, sY y) | (x, y) <- wPoly w ]
    cs = [ polyPoint (wPoly w) u | u <- take (wNF w) (wUs w) ]
    ws = wrenchesOf cs mu (wRho w)
    q = closureOf ws
    hc = if clFc q then cgreen else lred
    s3 = 170 :: Float
    cyw = cos (wYaw w)
    syw = sin (wYaw w)
    tilt = 0.45 :: Double
    p3 (a, b, c) = let x = a * cyw - b * syw
                       y = a * syw + b * cyw
                   in (950 + f2 x * s3, 400 - f2 (c * cos tilt - y * sin tilt) * s3)

sameFacet :: Facet -> Facet -> Bool
sameFacet a b = fcIJK a == fcIJK b && fcN a == fcN b && fcD a == fcD b

event :: Env -> Event -> World -> IO World
event env ev w = pure $! case ev of
  EventKey (MouseButton LeftButton) Down _ pos ->
    let (mx, my) = toP5 env pos
        hit i = let c = polyPoint (wPoly w) (at' (wUs w) i 0)
                in hypot (realToFrac (ox + f2 (ctX c) * sc - mx)) (realToFrac (oy - f2 (ctY c) * sc - my)) < 30
    in w { wDrag = foldl' (\d i -> if hit i then i else d) (-1) [0 .. wNF w - 1] }
  EventKey (MouseButton LeftButton) Up _ _ -> w { wDrag = -1 }
  EventKey (SpecialKey KeyUp) Down _ _ -> w { wMu = min 1.2 (i2d (jsRound ((wMu w + 0.05) * 100)) / 100) }
  EventKey (SpecialKey KeyDown) Down _ _ -> w { wMu = max 0 (i2d (jsRound ((wMu w - 0.05) * 100)) / 100) }
  EventKey (SpecialKey KeyRight) Down _ _ -> w { wYaw = wYaw w + 0.2 }
  EventKey (SpecialKey KeyLeft) Down _ _ -> w { wYaw = wYaw w - 0.2 }
  EventKey (Char c) Down _ _
    | c `elem` "nN" -> w { wNF = if wNF w == 3 then 4 else 3, wDrag = -1 }
    | c `elem` "123" -> setShape (fromEnum c - fromEnum '1') w
    | c `elem` "rR" -> restart w
  _ -> w

-- ---------- やってみよう ----------
-- 1. 3（円）で μ = 0 にすると？ 法線がみんな中心を通るので、回す力に耐えられない（τ がいつも 0 → 凸包がぺちゃんこ）
-- 2. 3 本の指を片側に集めると、凸包は原点をふくまなくなる。どこまで離すと「耐える」になる？
-- 3. 4 本にすると ε はどれくらい上がる？ 4 本目はどこに置くのがいちばん効く？
-- 4. ε が大きいつかみと小さいつかみ、ロボットにはどちらがよい？ 物の重さや外からの押しを考えよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let circ a = Contact (cos a) (sin a) (negate (cos a)) (negate (sin a))
      good = map circ [0, (2 * pi) / 3, (4 * pi) / 3]
      qg = closureOf (wrenchesOf good 0.3 1)
      qb = closureOf (wrenchesOf (map circ [0.1, 0.4, 0.7]) 0.3 1)
      q0 = closureOf (wrenchesOf good 0 1)
      ws = wrenchesOf (map circ [0.3, 2.2, 4.0, 5.1]) 0.4 1
      qw = closureOf ws
      sm = supportMin ws (fibDirs 3000)
      qr = closureOf (wrenchesOf [ circ (a + 0.77) | a <- [0.3, 2.2, 4.0, 5.1] ] 0.4 1)
  in [ ("円の 120° ごとの 3 点（μ = 0.3）はフォースクロージャ（ε > 0）", clFc qg && clEps qg > 0.1)
     , ("片側に集めた 3 点はフォースクロージャではなく、ε = 0", not (clFc qb) && clEps qb == 0)
     , ("摩擦なし（μ = 0）の円は、回す力に耐えられない（凸包が平面）→ ε = 0", not (clFc q0) && clEps q0 == 0)
     , ("ε（面を総当たり）= 方向ごとのいちばん遠い点の最小（3000 方向）とほぼ同じ（差 < 0.05）", clFc qw && sm >= clEps qw - 1e-9 && sm - clEps qw < 0.05)
     , ("つかみ全体を回しても ε は同じ（誤差 < 1e-9）", near (clEps qr) (clEps qw) 1e-9) ]

-- ==================================================
-- ここから下は「歩く・つかむの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（体育館：明るい木の床、こげ茶の文字、コートの青い線と赤い線）
type RGB = (Float, Float, Float)

bgc, ink, cblue, lred, cgreen, corng, cpurp, dimc, panelc, linec, plank :: RGB
bgc = (238, 218, 182)                         -- 背景（体育館の床）
ink = (62, 40, 24)                            -- 文字（こげ茶）
cblue = (28, 84, 170)
lred = (198, 42, 38)
cgreen = (36, 128, 68)
corng = (214, 116, 16)
cpurp = (118, 64, 160)
dimc = (118, 92, 66)
panelc = (250, 240, 220)
linec = (196, 166, 124)
plank = (228, 204, 162)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

mixCol :: RGB -> RGB -> Float -> RGB
mixCol (a0, a1, a2) (b0, b1, b2) u = (a0 + (b0 - a0) * u, a1 + (b1 - a1) * u, a2 + (b2 - a2) * u)

-- −π〜π に（JavaScript の % と同じ）
wrapPi :: Double -> Double
wrapPi a0 = let a = jsMod a0 (2 * pi)
                a1 = if a > pi then a - 2 * pi else a
            in if a1 < negate pi then a1 + 2 * pi else a1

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

rndInt :: Int -> R Int                        -- 0〜n−1 の整数（p5.js 版の rndInt）
rndInt n = do u <- rnd; pure (min (n - 1) (floor (u * i2d n)))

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

-- いまの列の状態を取り出す・入れる（世界ごとの乱数とまぜて使うとき）
getRng :: R Rng
getRng = R (\s -> (s, s))

putRng :: Rng -> R ()
putRng g = R (\_ -> ((), g))

-- ---- 2D の幾何：外積・凸包（モノトーンチェーン）・多角形の内外・多角形のふちの点と内向きの法線
type P2 = (Double, Double)

cross2 :: P2 -> P2 -> P2 -> Double
cross2 (ox, oy) (ax, ay) (bx, by) = (ax - ox) * (by - oy) - (ay - oy) * (bx - ox)

-- 反時計回りの凸包（同じ直線上の点は除く）
convexHull :: [P2] -> [P2]
convexHull pts =
  let p = sortBy (\(a0, a1) (b0, b1) -> compare a0 b0 <> compare a1 b1) pts
      push st q = case st of
        (b : a : rest) | cross2 a b q <= 1e-12 -> push (a : rest) q
        _ -> q : st
      lo = foldl' push [] p
      up = foldl' push [] (reverse p)
  in if length p < 3 then p else reverse (drop 1 lo) ++ reverse (drop 1 up)

polyArea :: [P2] -> Double
polyArea ps = sumOf [ a0 * b1 - b0 * a1 | ((a0, a1), (b0, b1)) <- edges ps ] / 2

-- 多角形の辺 (P[i], P[i+1])（最後は最初に戻る）
edges :: [P2] -> [(P2, P2)]
edges ps = zip ps (drop 1 ps ++ take 1 ps)

-- 反時計回りの凸多角形の中か
insideConvex :: [P2] -> P2 -> Bool
insideConvex ps q = length ps >= 3 && all (\(a, b) -> not (cross2 a b q < 0)) (edges ps)

-- 凸多角形のふちまでの符号つき距離（中なら +、外なら −）
edgeDist :: [P2] -> P2 -> Double
edgeDist ps q = foldl' (\best (a, b) -> let l0 = hypot (fst b - fst a) (snd b - snd a)
                                            l = if l0 == 0 || isNaN l0 then 1e-12 else l0
                                        in minN best (cross2 a b q / l)) (1 / 0) (edges ps)

polyPerim :: [P2] -> Double
polyPerim ps = foldl' (\s (a, b) -> s + hypot (fst b - fst a) (snd b - snd a)) 0 (edges ps)

-- 接触：位置 (x, y) と、物の内側へ向く単位法線 (nx, ny)
data Contact = Contact { ctX, ctY, ctNx, ctNy :: !Double } deriving (Show)

-- 反時計回りの多角形のふちを 0〜1 でたどる（n = 内向きの法線）
polyPoint :: [P2] -> Double -> Contact
polyPoint ps u0 =
  let u = jsMod (jsMod u0 1 + 1) 1
      n = length ps
      go _ [] = let (x, y) = headOr (0, 0) ps in Contact x y 0 1
      go s ((i, (a, b)) : rest) =
        let l = hypot (fst b - fst a) (snd b - snd a)
        in if s <= l || i == n - 1
             then let t = if l > 0 then clampv (s / l) 0 1 else 0
                      lz = if l == 0 then 1 else l
                      tx = (fst b - fst a) / lz
                      ty = (snd b - snd a) / lz
                  in Contact (fst a + t * (fst b - fst a)) (snd a + t * (snd b - snd a)) (negate ty) tx
             else go (s - l) rest
  in go (u * polyPerim ps) (zip [0 ..] (edges ps))

-- 点 q にいちばん近いふちの位置（0〜1）
nearestU :: [P2] -> P2 -> Double
nearestU ps (qx, qy) =
  let per = polyPerim ps
      step (acc, best, bd) (a, b) =
        let l0 = hypot (fst b - fst a) (snd b - snd a)
            l = if l0 == 0 || isNaN l0 then 1e-12 else l0
            t = clampv (((qx - fst a) * (fst b - fst a) + (qy - snd a) * (snd b - snd a)) / (l * l)) 0 1
            d = hypot (fst a + t * (fst b - fst a) - qx) (snd a + t * (snd b - snd a) - qy)
        in if d < bd then (acc + l, (acc + t * l) / per, d) else (acc + l, best, bd)
      (_, bst, _) = foldl' step (0, 0, 1 / 0) (edges ps)
  in bst

regularPoly :: Int -> Double -> Double -> [P2]
regularPoly n r rot = [ (r * cos a, r * sin a) | i <- [0 .. n - 1], let a = rot + (2 * pi * i2d i) / i2d n ]

-- ---- つかみの解析（平面）。接触 Contact（n = 物の内側へ向く単位法線）。物の中心は原点
-- 摩擦円錐のふちの 2 本の力 f = n ± μ t（垂直の成分を 1 にそろえる）→ レンチ w = (fx, fy, τ/ρ)（ρ = 物の大きさの目安）
type W3 = (Double, Double, Double)

coneForces :: Contact -> Double -> [P2]
coneForces c mu = let tx = negate (ctNy c)
                      ty = ctNx c
                  in [(ctNx c + mu * tx, ctNy c + mu * ty), (ctNx c - mu * tx, ctNy c - mu * ty)]

wrenchesOf :: [Contact] -> Double -> Double -> [W3]
wrenchesOf cs mu rho = [ (f0, f1, (ctX c * f1 - ctY c * f0) / rho) | c <- cs, (f0, f1) <- coneForces c mu ]

-- 凸包の面：外向きの法線 n、n·w ≤ d、もとの 3 点の番号
data Facet = Facet { fcN :: !W3, fcD :: !Double, fcIJK :: !(Int, Int, Int) }

-- 3 次元の点の凸包の「面」を総当たりで探す：3 点を通る平面で、全部の点が片側にあるもの
hullFacets :: [W3] -> [Facet]
hullFacets ws =
  let wv = V.fromList ws
      n = V.length wv
      sc = 1e-9
      one i j k =
        let (a0, a1, a2) = wv V.! i
            (j0, j1, j2) = wv V.! j
            (k0, k1, k2) = wv V.! k
            (u0, u1, u2) = (j0 - a0, j1 - a1, j2 - a2)
            (v0, v1, v2) = (k0 - a0, k1 - a1, k2 - a2)
            m0 = u1 * v2 - u2 * v1
            m1 = u2 * v0 - u0 * v2
            m2 = u0 * v1 - u1 * v0
            l = hypotJs [m0, m1, m2]
            (n0, n1, n2) = (m0 / l, m1 / l, m2 / l)
            ss = [ n0 * (w0 - a0) + n1 * (w1 - a1) + n2 * (w2 - a2) | (w0, w1, w2) <- ws ]
            pos = any (> sc) ss
            neg = any (< negate sc) ss
            d = n0 * a0 + n1 * a1 + n2 * a2
        in if l < 1e-10 || isNaN l then []
           else [ Facet (n0, n1, n2) d (i, j, k) | not pos ] ++ [ Facet (negate n0, negate n1, negate n2) (negate d) (i, j, k) | not neg ]
  in concat [ one i j k | i <- [0 .. n - 1], j <- [i + 1 .. n - 1], k <- [j + 1 .. n - 1] ]

-- フォースクロージャ：原点が凸包の内側にあるか。ε = 原点から凸包のいちばん近い面までの距離（つかみの質）
data Closure = Closure { clFc :: !Bool, clEps :: !Double, clWeak :: Maybe Facet, clFacets :: [Facet] }

closureOf :: [W3] -> Closure
closureOf ws =
  let fs = hullFacets ws
      (eps, weak) = foldl' (\(e, wk) f -> if fcD f < e then (fcD f, Just f) else (e, wk)) (1 / 0, Nothing) fs
  in if null fs || not (eps > 1e-9) then Closure False 0 weak fs else Closure True eps weak fs

graspQuality :: [Contact] -> Double -> Double -> Closure
graspQuality cs mu rho = closureOf (wrenchesOf cs mu rho)

-- 2 本指の条件：2 点を結ぶ線が、両方の摩擦円錐の中に入っている
pairOK :: Contact -> Contact -> Double -> Bool
pairOK c1 c2 mu =
  let dx = ctX c2 - ctX c1
      dy = ctY c2 - ctY c1
      l = hypot dx dy
      a1 = acos (clampv ((dx * ctNx c1 + dy * ctNy c1) / l) (-1) 1)
      a2 = acos (clampv ((negate dx * ctNx c2 - dy * ctNy c2) / l) (-1) 1)
  in not (l < 1e-9) && maxN a1 a2 < atan mu

-- 結ぶ線と法線の角（2 つのうち大きいほう、ラジアン）
pairAngles :: Contact -> Contact -> Double
pairAngles c1 c2 =
  let dx = ctX c2 - ctX c1
      dy = ctY c2 - ctY c1
      l0 = hypot dx dy
      l = if l0 == 0 || isNaN l0 then 1e-9 else l0
  in maxN (acos (clampv ((dx * ctNx c1 + dy * ctNy c1) / l) (-1) 1)) (acos (clampv ((negate dx * ctNx c2 - dy * ctNy c2) / l) (-1) 1))

-- 多角形 P（物の座標）を角 ang だけ回して (cx, cy) に置いたときの、ふち u の接触（世界の座標）
contactAt :: [P2] -> Double -> Double -> Double -> Double -> Contact
contactAt ps u ang cx cy =
  let q = polyPoint ps u
      c = cos ang
      s = sin ang
  in Contact (cx + c * ctX q - s * ctY q) (cy + s * ctX q + c * ctY q) (c * ctNx q - s * ctNy q) (s * ctNx q + c * ctNy q)

-- 画面の (sx, sy) に摩擦円錐（画面の y は下向きなので法線の y を反転）
drawCone :: Float -> Float -> Contact -> Double -> Float -> RGB -> Picture
drawCone sx sy c mu len cl =
  let a = f2 (atan2 (negate (ctNy c)) (ctNx c))
      h = f2 (atan mu)
      p1 = (sx + len * cos (a - h), sy + len * sin (a - h))
      p2 = (sx + len * cos (a + h), sy + len * sin (a + h))
  in Pictures [ Color (colA 60 cl) (Polygon [(sx, sy), p1, p2]), Color (col cl) (Pictures [lineW 1.5 (sx, sy) p1, lineW 1.5 (sx, sy) p2]) ]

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

-- 体育館の床板（板ごとに少しだけ色をかえる。乱数は使わない）
gymFloor :: Env -> Picture
gymFloor env = Pictures (concat
  [ [ Color (col (r0 - 4 * k, g0 - 4 * k, b0 - 5 * k)) (rectTL x y 420 36) | x <- xs, let k = f2 (sin (i2d r * 12.9 + realToFrac x * 0.037) * 0.5 + 0.5) ]
    ++ [ Color (col plank) (rectTL x y 2 36) | x <- xs ] ++ [Color (col plank) (rectTL 0 y (envW env) 1)]
  | r <- [0 .. ceiling (envH env / 36) - 1 :: Int], let y = 36 * i2f r
  , let off = i2f ((r * 157) `mod` 420), let xs = takeWhile (< envW env) [negate off, 420 - off ..] ])
  where (r0, g0, b0) = bgc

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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col cgreen else col lred)
