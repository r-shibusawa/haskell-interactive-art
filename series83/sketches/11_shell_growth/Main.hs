-- ============================================
-- 83-11 巻き貝の成長（3D）─ 貝は、入り口（殻口）に少しずつ殻を足して育つ。足すたびに、管の断面の円が少し回って、少し大きくなる。
-- 中心からの距離 r = a·e^(bθ)（対数らせん）：1 回りで W = e^(2πb) 倍。管の太さも r に比例するので、どこを切っても同じ形の拡大になる（自己相似）。
-- 下へずらす量 T を足すと、平らな巻き（アンモナイト風）から、とがった巻き貝の形へ（植物の葉の並び＝葉序はシリーズ 33 の 07 へ）
-- 3D は自分で投影する：点を回して、遠近法で画面に写し、奥の面から順に描く（画家のアルゴリズム）。光は面の向きから計算する
-- 操作：ドラッグ 回す / ↑↓ 1 回りで広がる割合 W / ← → 下へずらす量 T / 1 2 3 管の太さ / スペース 最初から育てる / G 全部育てる / A 自動回転 / S 保存（SVG）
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

turns, rpt, seg :: Int
turns = 4                                     -- ★ 何回り育てるか
rpt = 48                                      -- ★ 1 回りの輪の数
seg = 20                                      -- ★ 輪 1 つの点の数

ws, ts, ks :: [Double]
ws = [1.6, 2, 2.8, 4]                         -- ★ 1 回りで大きくなる割合 W の候補
ts = [0, 0.5, 1, 1.8]                         -- ★ 下へずらす量 T（中心からの距離 r に対する割合）の候補
ks = [0.25, 0.38, 0.5]                        -- ★ 管の太さ k（r に対する割合）の候補

growSpeed :: Double
growSpeed = 0.4                               -- ★ 育つ速さ（1 コマに足す輪の数）

-- 形の設定：b（らせんの広がり）、W、T、k
data P11 = P11 { pb, pW, pT, pk :: !Double }

-- 輪：中心、中心からの距離 r、管の太さ rho、断面の点 seg + 1 個（最後は最初と同じ点）
data Ring = Ring { rgC :: !(Double, Double, Double), rgR, rgRho :: !Double, rgPts :: [(Double, Double, Double)] }

data World = World
  { wWI, wTI, wKI :: !Int
  , wAge     :: !Double
  , wSpin    :: !Bool
  , wRotY, wRotX :: !Double
  , wMouse   :: !(Float, Float)
  , wTest    :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "83-11 Shell growth (3D)" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      let rs = selfTest
      printSelfTest rs
      pure world0 { wTest = rs }
  , skStep  = \_ _ w -> pure (step w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World 1 2 1 0 True 0.6 (-0.5) (0, 0) []

params11 :: World -> P11
params11 w = let wv = ws !! wWI w in P11 (log wv / (2 * pi)) wv (ts !! wTI w) (ks !! wKI w)

nRings :: Int
nRings = turns * rpt + 1

-- i 番目の輪
ringOf :: Int -> P11 -> Ring
ringOf i p =
  let th = (2 * pi * i2d i) / i2d rpt
      r = exp (pb p * th)
      rho = pk p * r
      ux = cos th
      uz = sin th
      c@(c0, c1, c2) = (r * ux, pT p * r, r * uz)
      pts = [ (c0 + rho * cos f * ux, c1 - rho * sin f, c2 + rho * cos f * uz) | j <- [0 .. seg], let f = (2 * pi * i2d j) / i2d seg ]
  in Ring c r rho pts

-- 色：成長線（6 輪ごとに濃い）と、らせんのすじ
ringCol :: Int -> Int -> RGB
ringCol i j =
  let band = if i `mod` 6 == 0 then 0.55 else 0
      stripe = 0.5 + 0.5 * cos ((2 * pi * i2d j * 3) / i2d seg + i2d i * 0.05)
  in mixCol (mixCol (246, 232, 210) coral (0.25 + 0.45 * stripe)) ink band

scaleOf :: Env -> P11 -> Double
scaleOf env p = let rEnd = exp (pb p * 2 * pi * i2d turns) in (realToFrac (min (envW env) (envH env)) * 0.42) / (rEnd * (1 + pk p))

step :: World -> World
step w = w { wAge = min (i2d (nRings - 1)) (wAge w + growSpeed), wRotY = if wSpin w then wRotY w + 0.006 else wRotY w }

-- 光（p5.js 版と同じ向きと強さ）：まわりの光 150、上からの白い光、下からの弱い光
lights :: [((Float, Float, Float), V3)]
lights = [ ((255, 250, 240), unit3 (V3 0.4 0.6 (-0.7))), ((90, 80, 70), unit3 (V3 (-0.5) (-0.3) 0.5)) ]

-- カメラの距離（p5.js の WEBGL と同じ：画面の高さの半分 ÷ tan 30°）
eyeZ :: Env -> Float
eyeZ env = envH env / 2 / tan (pi / 6)

draw :: Env -> World -> Picture
draw env w =
  let p = params11 w
      sc = scaleOf env p
      rEnd = exp (pb p * 2 * pi * i2d turns)
      done = floorI (wAge w)
      ty = negate (pT p) * rEnd * sc * 0.45
      d = eyeZ env
      xf (x, y, z) = let V3 a b c = rotX (realToFrac (wRotX w)) (rotY (realToFrac (wRotY w)) (V3 (realToFrac (x * sc)) (realToFrac (y * sc)) (realToFrac (z * sc))))
                     in V3 a (b + realToFrac ty) c
      rings = V.generate (min nRings (done + 1)) (\i -> map xf (rgPts (ringOf i p)))
      scr (V3 x y z) = let (sx, sy) = project d (V3 x y z) in (envW env / 2 + sx, envH env / 2 + sy)
      quads = [ (zm, poly4, colr)
              | i <- [0 .. done - 1], let ra = V.fromList (rings V.! i), let rb = V.fromList (rings V.! (i + 1))
              , j <- [0 .. seg - 1]
              , let a0 = ra V.! j; a1 = ra V.! (j + 1); b0 = rb V.! j; b1 = rb V.! (j + 1)
              , let V3 _ _ z0 = a0; V3 _ _ z1 = a1; V3 _ _ z2 = b1; V3 _ _ z3 = b0
              , let zm = (z0 + z1 + z2 + z3) / 4
              , let poly4 = map scr [a0, a1, b1, b0]
              , let colr = shade (avgCol [ringCol i j, ringCol i (j + 1), ringCol (i + 1) j, ringCol (i + 1) (j + 1)]) a0 a1 b0 b1 ]
      -- 面の向き（法線）からの明るさ。見ている側を向いた法線を使う（裏も表と同じように照らす）
      shade (cr, cg, cb) a0 a1 b0 b1 =
        let n0 = unit3 (cross3 (sub3 a1 a0) (sub3 b0 a0))
            n1 = unit3 (cross3 (sub3 b1 a1) (sub3 a0 a1))
            nn = unit3 (add3 n0 n1)
            V3 cx cy cz = scale3 0.25 (add3 (add3 a0 a1) (add3 b0 b1))
            toEye = V3 (negate cx) (negate cy) (d - cz)
            n = if dot3 nn toEye < 0 then scale3 (-1) nn else nn
            -- p5.js の WEBGL は y が下向き。光の向きも同じ座標で書いてある
            lit k = 150 / 255 + sum [ (lc k / 255) * max 0 (negate (dot3 n ld)) | ((lc0, lc1, lc2), ld) <- lights, let lc kk = [lc0, lc1, lc2] !! kk ]
        in (min 255 (cr * lit 0), min 255 (cg * lit 1), min 255 (cb * lit 2))
      sorted = depthSort (\(z, _, _) -> z) quads
      wv = pW p
      sep = pk p < (wv - 1) / (wv + 1)
      hud = [ ("r = a*e^(b*theta)   one turn: W = e^(2*pi*b) = " ++ jsNum wv ++ " x   (b = " ++ fmtN (pb p) 4 ++ ")", coral, 16)
            , ("shift down T = " ++ jsNum (pT p) ++ " x r      tube radius = " ++ jsNum (pk p) ++ " x r", ink, 15)
            , ("rings grown " ++ show done ++ " / " ++ show (nRings - 1) ++ " (" ++ fmtN (i2d done / i2d rpt) 1 ++ " turns)", dimc, 14)
            , ("turns stay apart (T = 0) if k < (W-1)/(W+1) = " ++ fmtN ((wv - 1) / (wv + 1)) 3 ++ (if sep then "  -> apart" else "  -> overlap (shift down with T)"), dimc, 14) ]
  in view env
       ( [ Pictures [ Color (col c) (Polygon q) | (_, q, c) <- sorted ]
         , hudTitle env "Shell growth: stack cross-section circles, turning and growing (log spiral)" subT
         , Pictures [ note s 30 (y0 + 24 * i2f i) c z | (i, (s, c, z)) <- zip [0 :: Int ..] hud ]
         , drawSelfTest env (wTest w) ] )
  where subT = "Drag rotate   Up/Down widening W   Left/Right shift down T   1 2 3 tube radius   Space regrow   G grow all   A auto-rotate   S save"
        y0 = 100 + 19 * i2f (max 0 (length (wrapText (envW env - 60) 14 subT) - 1))   -- 説明が折り返したら、そのぶん下げる
        avgCol cs = let n = i2f (length cs) in (sum [ a | (a, _, _) <- cs ] / n, sum [ b | (_, b, _) <- cs ] / n, sum [ c | (_, _, c) <- cs ] / n)

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventMotion (mx, my) -> do
    let (px, py) = wMouse w
        w' = w { wMouse = (mx, my) }
    -- ドラッグで回す（p5.js の y は下向きなので、上下は符号を変える）
    pure (if envDown env then w' { wRotY = wRotY w + realToFrac (mx - px) * 0.01, wRotX = clampv (wRotX w + realToFrac (py - my) * 0.01) (-1.4) 1.4 } else w')
  EventKey (MouseButton LeftButton) Down _ pos -> pure w { wMouse = pos }
  EventKey (SpecialKey KeyUp) Down _ _ -> pure w { wWI = min (length ws - 1) (wWI w + 1) }
  EventKey (SpecialKey KeyDown) Down _ _ -> pure w { wWI = max 0 (wWI w - 1) }
  EventKey (SpecialKey KeyRight) Down _ _ -> pure w { wTI = min (length ts - 1) (wTI w + 1) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure w { wTI = max 0 (wTI w - 1) }
  EventKey (SpecialKey KeySpace) Down _ _ -> pure w { wAge = 0 }
  EventKey (Char ch) Down _ _
    | ch `elem` "123" -> pure w { wKI = fromEnum ch - fromEnum '1' }
    | ch `elem` "gG" -> pure w { wAge = i2d (turns * rpt) }
    | ch `elem` "aA" -> pure w { wSpin = not (wSpin w) }
    | ch `elem` "sS" -> do { saveSvg "shell" env (draw env w); pure w }
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. T = 0 で W を変えよう。k < (W−1)/(W+1) が成り立たないと、となりの巻きが重なる
-- 2. T を大きくすると、平らな巻きがとがった塔の形になる。W も小さくすると？
-- 3. ringCol を書きかえて、成長線（6 輪ごと）の間隔や、すじの本数を変えよう
-- 4. 断面を円ではなく、楕円や角のある形にすると（ringOf の cos と sin）？

-- ---- 自己テスト（p5.js 版と同じ項目）
selfTest :: [(String, Bool)]
selfTest =
  let cases = [ (wv, P11 (log wv / (2 * pi)) wv t 0.38) | wv <- ws, t <- ts ]
      okR = and [ near (rgR b / rgR a) wv 1e-9 | (wv, p) <- cases, i <- [0, 17, 60, 100], let a = ringOf i p, let b = ringOf (i + rpt) p ]
      okS = and [ near bv (wv * av) (1e-9 * wv * (1 + abs av))
                | (wv, p) <- cases, i <- [0, 17, 60, 100], let a = ringOf i p, let b = ringOf (i + rpt) p
                , ((a0, a1, a2), (b0, b1, b2)) <- zip (rgPts a) (rgPts b), (av, bv) <- [(a0, b0), (a1, b1), (a2, b2)] ]
      okD = and [ near (hypotJs [x - c0, y - c1, z - c2]) (rgRho a) (1e-9 * (1 + rgRho a))
                | (_, p) <- cases, i <- [0, 17, 60, 100], let a = ringOf i p, let (c0, c1, c2) = rgC a, (x, y, z) <- rgPts a ]
      p0 = P11 (log 2 / (2 * pi)) 2 0 0.3
      a30 = ringOf 30 p0
      a31 = ringOf 31 p0
      a30' = ringOf 30 p0 { pk = 0.3 }
      (ac0, _, ac2) = rgC a30
      (bc0, _, bc2) = rgC a31
      sepCases = [ (formula == numeric, numeric)
                 | wv <- [1.6, 2, 2.8, 4], k <- [0.2, 0.3, 0.45, 0.6]
                 , let p = P11 (log wv / (2 * pi)) wv 0 k, let inn = ringOf (rpt + 5) p, let out = ringOf (2 * rpt + 5) p
                 , let inMax = maxL [ hypot x z | (x, _, z) <- rgPts inn ], let outMin = minL [ hypot x z | (x, _, z) <- rgPts out ]
                 , let formula = k < (wv - 1) / (wv + 1), let numeric = inMax < outMin ]
      nSep = length (filter snd sepCases)
      nOver = length sepCases - nSep
  in [ ("1 回り（輪 " ++ show rpt ++ " 個）後の中心からの距離 = W 倍（閉じた式 e^(2πb) と一致）", okR)
     , ("自己相似：1 回り後の輪のすべての点 = 今の輪の点を W 倍した点", okS)
     , ("断面の点はどれも、輪の中心から管の太さ k·r の距離にある", okD)
     , ("となりの輪とのつながり：輪 i と i+1 の中心の距離 > 0、同じ設定なら同じ点", hypot (ac0 - bc0) (ac2 - bc2) > 0 && rgPts a30 == rgPts a30')
     , ("重ならない条件 k < (W−1)/(W+1) が、内側の巻きの外のふちと外側の巻きの内のふちの位置の比較と一致（16 通り、両方の場合をふくむ）", all fst sepCases && nSep > 0 && nOver > 0) ]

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
