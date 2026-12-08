-- ============================================
-- 81-11 モアレ ─ 間隔が少しだけ違う 2 組の平行線を重ねると、どちらの線よりずっと大きな縞が現れる。
-- 間隔 p₁ と p₂ の線を重ねたときの縞の間隔 = p₁·p₂ / |p₁ − p₂|（1 cm あたりの本数の差 |1/p₁ − 1/p₂| の逆数）。
-- 同じ間隔 p の線を角度 θ だけ回して重ねると、縞の間隔 = p / (2·sin(θ/2))（計算した縞の位置に赤い印）。間隔が違う平行線では、右のグラフで計算した値と「測った値」をくらべる
-- （目の錯覚いろいろはシリーズ 48 へ）
-- 操作：1 間隔が違う平行線 / 2 回した平行線 / 3 同心円（マウスで中心を動かす）/ ↑↓ 線の間隔 / ← → 違いの大きさ / S 画像を保存（SVG）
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

pBase :: [Double]
pBase = [6, 8, 10, 12]                        -- ★ 線の間隔 p₁ の候補（px）

deltas :: [Double]
deltas = [0.25, 0.5, 0.75, 1, 1.5]            -- ★ 間隔の違い p₂ − p₁（px）

angs :: [Double]
angs = [1, 2, 3, 5, 8]                        -- ★ 回す角度 θ（度）

-- 模様を描く四角
mx11, my11, mw11, mh11 :: Float
mx11 = 40
my11 = 115
mw11 = 680
mh11 = 620

-- 測った結果：縞の間隔、横切る点、ならした光、ゆれの幅、平均
data Meas = Meas { mPer :: !Double, mUps :: [Double], mB :: !(U.Vector Double), mDx :: !Double, mAmp :: !Double, mMean :: !Double }

data World = World
  { wMode :: !Int                             -- 0 間隔が違う平行線 / 1 回した平行線 / 2 同心円
  , wPb   :: !Int
  , wD    :: !Int
  , wA    :: !Int
  , wMeas :: !Meas
  , wTest :: [(String, Bool)] }

world0 :: [(String, Bool)] -> World
world0 t = remeasure (World 0 1 1 2 (Meas 0 [] U.empty 0.02 0 0) t)

main :: IO ()
main = runSketch (sketch "81-11 Moire" (world0 []))
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure (world0 selfTest)
  , skDraw  = draw
  , skEvent = event }

beatFormula :: Double -> Double -> Double
beatFormula p1 p2 = (p1 * p2) / abs (p1 - p2)

rotFormula :: Double -> Double -> Double
rotFormula p deg = p / (2 * sin ((deg * pi) / 360))

-- ---- 測る：横に 1 本の線にそって、2 組の線を「通りぬける光」を 0.02 px ごとに計算し、
-- 線 1 本ぶんの幅（p₁ と p₂）で 2 回ならす → 細かい線は消えて、大きな縞だけ残る → 平均を下から上へ横切る間隔の平均
measureBeat :: Double -> Double -> Double -> Meas
measureBeat p1 p2 off =
  let dx = 0.02
      bb = beatFormula p1 p2
      len = (if isFin bb then 12 * bb else 2000) + 4 * (p1 + p2)
      n = jsRound (len / dx)
      sig = U.generate n (\i -> let x = i2d i * dx + off
                                    f1 = x / p1 - i2d (floorI (x / p1))
                                    f2' = x / p2 - i2d (floorI (x / p2))
                                in (if f1 < 0.5 then 0 else 1) * (if f2' < 0.5 then 0 else 1))   -- 黒い線（周期の前半）の上では光が通らない
      a = boxSmooth sig (jsRound (p1 / dx))
      b = boxSmooth a (jsRound (p2 / dx))
      m = U.foldl' (+) 0 b / i2d (U.length b)
      ups = [ i2d i * dx | i <- [1 .. U.length b - 1], U.unsafeIndex b (i - 1) < m, U.unsafeIndex b i >= m ]
      nu = length ups
      per = if nu >= 3 then (lastOr 0 ups - headOr 0 ups) / i2d (nu - 1) else 0 / 0
      lo = U.foldl' min (1 / 0) b
      hi = U.foldl' max (-1 / 0) b
  in Meas per ups b dx (hi - lo) m

-- 幅 w 個の平均（累積和で。長さは w − 1 だけ短くなる）
boxSmooth :: U.Vector Double -> Int -> U.Vector Double
boxSmooth s w = runST $ do
  let n = U.length s
      m = max 0 (n - w + 1)
  out <- UM.new m
  let go !i !acc
        | i >= n = pure ()
        | otherwise = do
            let acc1 = acc + U.unsafeIndex s i
                acc2 = if i >= w then acc1 - U.unsafeIndex s (i - w) else acc1
            when (i >= w - 1 && i - w + 1 < m) (UM.write out (i - w + 1) (acc2 / i2d w))
            go (i + 1) acc2
  go 0 0
  U.freeze out

remeasure :: World -> World
remeasure w = let p1 = at' pBase (wPb w) 8 in w { wMeas = measureBeat p1 (p1 + at' deltas (wD w) 0.5) 0 }

draw :: Env -> World -> Picture
draw env w = view env
  [ paperBoard env
  , Color white (rectTL mx11 my11 mw11 mh11)
  , Color (col ink) pattern
  , paperOutside env mx11 my11 mw11 mh11     -- 四角の外にはみ出た線を紙でかくす
  , hudTitle env "Moire: two slightly different sets of lines make big fringes"
      "1 lines with different spacing   2 turned lines   3 concentric circles (mouse = centre)   Up/Down spacing   Left/Right size of the difference   S save image"
  , if wMode w == 1 then Color (col redc) (Pictures (concat [ [lineW 3 (mx11 - 18, y) (mx11 - 4, y), lineW 3 (mx11 + mw11 + 4, y) (mx11 + mw11 + 18, y)]
                                                         | k <- [-10 .. 10 :: Int], let y = cy + i2f k * f2 (rotFormula p1 ang), y > my11, y < my11 + mh11 ]))
    else Blank
  -- ---- 右：計算と測定
  , panelBox rx my11 480 220
  , Pictures (case wMode w of
      0 -> [ memo ("top p1 = " ++ jsNum p1 ++ " px, bottom p2 = " ++ jsNum p2 ++ " px") (rx + 16) (my11 + 30) ink 14
           , memo "the two sets overlap in the middle" (rx + 16) (my11 + 54) dimc 14
           , memo ("calc: p1p2/|p1-p2| = " ++ fmtN (beatFormula p1 p2) 2 ++ " px") (rx + 16) (my11 + 92) redc 16
           , memo ("measured: " ++ fmtN (mPer m) 2 ++ " px (off " ++ fmtN ((100 * (mPer m - beatFormula p1 p2)) / beatFormula p1 p2) 2 ++ "%)") (rx + 16) (my11 + 124) teal 16
           , memo ("lines differ by " ++ fmtN ((100 * at' deltas (wD w) 0) / p1) 1 ++ "% -> fringes") (rx + 16) (my11 + 160) ink 14
           , memo (fmtN (beatFormula p1 p2 / p1) 0 ++ " times the line spacing") (rx + 16) (my11 + 180) ink 14 ]
      1 -> [ memo ("same p = " ++ jsNum p1 ++ " px, turned +-" ++ jsNum (ang / 2) ++ " deg") (rx + 16) (my11 + 30) ink 14
           , memo ("(theta = " ++ jsNum ang ++ " deg in total)") (rx + 16) (my11 + 50) ink 14
           , memo ("calc: p/(2sin(theta/2)) = " ++ fmtN (rotFormula p1 ang) 1 ++ " px") (rx + 16) (my11 + 82) redc 15
           , memo "red ticks left and right =" (rx + 16) (my11 + 112) dimc 14
           , memo "computed fringe positions" (rx + 16) (my11 + 130) dimc 14
           , memo "fringes run almost across the lines" (rx + 16) (my11 + 156) dimc 14
           , memo "smaller theta -> bigger (~ p/theta)" (rx + 16) (my11 + 182) dimc 14 ]
      _ -> [ memo "two sets of concentric circles" (rx + 16) (my11 + 30) ink 15
           , memo "move the 2nd centre with the mouse" (rx + 16) (my11 + 56) dimc 14
           , memo "a tiny shift moves the big pattern" (rx + 16) (my11 + 92) dimc 14
           , memo "-> it magnifies small offsets" (rx + 16) (my11 + 114) dimc 14
           , memo "(used in rulers and inspection)" (rx + 16) (my11 + 136) dimc 14 ])
  -- 測定のグラフ（間隔が違う平行線）：ならした光の量と、下から上へ横切る点
  , plotAxes g "position (px)" "light smoothed over p1, then p2 (mode 1)" [0, i2d (jsRound (gx1 g / 2)), i2d (jsRound (gx1 g))] []
  , Color (col teal) (polyline 2 [ (gX g (i2d i * mDx m), gY g (U.unsafeIndex (mB m) i)) | i <- takeWhile (\i -> i2d i * mDx m <= gx1 g) [0, st .. nb - 1] ])
  , Color (col dimc) (dashLine 1 (gx g) (gY g (mMean m)) (gx g + gw g) (gY g (mMean m)) 4 4)
  , Color (col redc) (Pictures [ lineW 2 (gX g u, gy g) (gX g u, gy g + gh g) | u <- mUps m, u <= gx1 g ])
  , memo "red = where the light crosses its mean upward;" rx (my11 + 540) dimc 14
  , memo "their average spacing is the 'measured' value" rx (my11 + 558) dimc 14
  , memo "smoothing over one line width removes the fine" rx (my11 + 582) dimc 14
  , memo "lines and leaves only the big fringes" rx (my11 + 600) dimc 14
  , drawSelfTest env (wTest w) ]
  where
    p1 = at' pBase (wPb w) 8
    p2 = p1 + at' deltas (wD w) 0.5
    ang = at' angs (wA w) 3
    m = wMeas w
    rx = 760
    cx = mx11 + mw11 / 2
    cy = my11 + mh11 / 2
    nb = U.length (mB m)
    st = max 1 (nb `div` 2000)
    g = G (rx + 30) (my11 + 280) 440 200 0 (minN (i2d nb * mDx m) (4 * beatFormula p1 p2)) (mMean m - mAmp m * 0.6) (mMean m + mAmp m * 0.6)
    pf1 = f2 p1
    xsFrom p = takeWhile (< realToFrac (mx11 + mw11)) (iterate (+ p) (realToFrac mx11 + p / 4)) :: [Double]
    -- 太さ p/2 の縦線（線の端は四角）
    vbar p y1 y2 x = rectTL (f2 x - f2 p / 4) (y1 - f2 p / 4) (f2 p / 2) (y2 - y1 + f2 p / 2)
    pattern = case wMode w of
      0 -> Pictures ([ vbar p1 my11 (my11 + mh11 / 2 + 40) x | x <- xsFrom p1 ] ++ [ vbar p2 (my11 + mh11 / 2 - 40) (my11 + mh11) x | x <- xsFrom p2 ])
      1 -> Pictures [ thickLine (pf1 / 2) (cx + ux * o - uy * rr, cy + uy * o + ux * rr) (cx + ux * o + uy * rr, cy + uy * o - ux * rr)
                    | sgn <- [-1, 1 :: Double], let a = (sgn * ang * pi) / 360, let ux = f2 (cos a), let uy = f2 (sin a), let rr = 700
                    , let kk = ceiling (700 / p1) :: Int, k <- [negate kk .. kk], let o = f2 (i2d k * p1 + p1 / 4) ]
      _ -> let (mx, my) = mouseP env
               inside = mx > mx11 && mx < mx11 + mw11 && my > my11 && my < my11 + mh11
               fc = i2f (envFrame env)
               (ox, oy) = if inside then (mx, my) else (cx + 40 * cos (fc * 0.01), cy + 30 * sin (fc * 0.013))
           in Pictures [ Translate qx qy (ring r (pf1 / 2)) | (qx, qy) <- [(cx, cy), (ox, oy)], r <- takeWhile (< 900) (iterate (+ pf1) (pf1 / 4)) ]

-- 四角 (x, y, w, h) の外側だけ、紙と方眼を描きなおす
paperOutside :: Env -> Float -> Float -> Float -> Float -> Picture
paperOutside env x y w h =
  let sw = envW env
      sh = envH env
      strips = [(0, 0, sw, y), (0, y + h, sw, sh - y - h), (0, y, x, h), (x + w, y, sw - x - w, h)]
      xs = [ i2f k * 20 | k <- [0 .. floor (sw / 20) :: Int] ]
      ys = [ i2f k * 20 | k <- [0 .. floor (sh / 20) :: Int] ]
      strong v = (round v :: Int) `mod` 100 == 0
      gl (sx, sy, ww, hh) s = [ Line [(gxv, sy), (gxv, sy + hh)] | gxv <- xs, gxv >= sx, gxv <= sx + ww, strong gxv == s ]
                           ++ [ Line [(sx, gyv), (sx + ww, gyv)] | gyv <- ys, gyv >= sy, gyv <= sy + hh, strong gyv == s ]
  in Pictures [ Pictures [ Color (col bgc) (rectTL sx sy ww hh), Color (colA 120 gridc) (Pictures (gl s False)), Color (col gridc) (Pictures (gl s True)) ]
              | s@(sx, sy, ww, hh) <- strips, ww > 0, hh > 0 ]

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (MouseButton _) _ _ _ -> pure w
  EventKey key Down _ _ -> do
    let w1 = case key of
          Char c | c >= '1' && c <= '3' -> w { wMode = fromEnum c - fromEnum '1' }
          SpecialKey KeyUp -> w { wPb = min (length pBase - 1) (wPb w + 1) }
          SpecialKey KeyDown -> w { wPb = max 0 (wPb w - 1) }
          SpecialKey KeyRight -> if wMode w == 1 then w { wA = min (length angs - 1) (wA w + 1) } else w { wD = min (length deltas - 1) (wD w + 1) }
          SpecialKey KeyLeft -> if wMode w == 1 then w { wA = max 0 (wA w - 1) } else w { wD = max 0 (wD w - 1) }
          _ -> w
    case key of
      Char c | c == 's' || c == 'S' -> saveSvg "moire" env (draw env w)
      _ -> pure ()
    pure (remeasure w1)
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 1 で ← → を押して、違いを小さくすると縞はどうなる？ 式 p₁·p₂ / |p₁ − p₂| で確かめよう
-- 2. 2 で角度を 1° にすると、縞の間隔は？ 赤い印と見くらべよう
-- 3. 3 で中心をゆっくり動かそう。何が起きている？
-- 4. 線の太さ（vbar や thickLine の p / 2）を細くすると、縞はくっきりする？ うすくなる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let pairs = [(8, 8.5), (10, 11), (6, 6.5), (12, 12.75)]
      ms = [ (measureBeat a b 0, beatFormula a b) | (a, b) <- pairs ]
      ok = and [ abs (mPer mm - bf) <= 0.01 * bf | (mm, bf) <- ms ]
      nUp = sum [ length (mUps mm) | (mm, _) <- ms ]
      m0 = measureBeat 8 8.5 0
      m1 = measureBeat 8 8.5 3.3
      same = measureBeat 8 8 0
  in [ ("並べた線の光を計算してならし、測った縞の間隔 = p₁·p₂ / |p₁ − p₂|（4 組、1% 以内）", ok && nUp >= 4 * 9)
     , ("測る場所を 3.3 px ずらしても、測った間隔は同じ（1% 以内）", near (mPer m1) (mPer m0) (0.01 * mPer m0))
     , ("同じ間隔 p₁ = p₂ なら、ならした光は一定（縞が出ない：ゆれ < 1e-9）", U.length (mB same) > 1000 && mAmp same < 1e-9 && mAmp m0 > 0.05)
     , ("回した線の式：θ が小さいとき p / (2·sin(θ/2)) ≈ p / θ（θ = 1° で 0.01% 以内）、θ = 60° なら ちょうど p", near (rotFormula 8 1) (8 / (pi / 180)) (0.0001 * rotFormula 8 1) && near (rotFormula 8 60) 8 1e-12) ]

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
