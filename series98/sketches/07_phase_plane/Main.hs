-- ============================================
-- 07 位相平面で見る ─ フィッツヒュー–南雲モデル。ホジキン–ハクスリーの 4 つの式を、2 つの変数にまとめた模型。
--   dv/dt = v − v³/3 − w + I　　（v：膜電位の役。速い）
--   dw/dt = ε·(v + a − b·w)　　（w：回復の役。ゆっくり。K⁺ のゲートや Na⁺ の不活性化をまとめたもの）
-- 2 つしか変数がないので、横 v・縦 w の平面にぜんぶ描ける。dv/dt = 0 の曲線と dw/dt = 0 の直線（ヌルクライン）の交点が
-- つり合いの点。I を上げると交点が動き、約 0.33 で不安定になって、まわりをぐるぐる回り始める（= くり返し発火）。
-- 値は a = 0.7、b = 0.8、ε = 0.08（単位のない模型）。積分は RK4、きざみ 0.05（固定）。
-- ↑↓ 入力 I（0.05 ずつ）　P つつく（v を +0.7）　クリック その点から出発　R つり合いの点にもどす　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import qualified Data.Vector.Unboxed as U
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

a07, b07, eps07, fhnDt, kick07, win07 :: Double
a07 = 0.7                                     -- ★ a、b、ε
b07 = 0.8
eps07 = 0.08
fhnDt = 0.05                                  -- きざみ（固定）
kick07 = 0.7                                  -- ★ P キーでつつく大きさ
win07 = 240                                   -- 右のグラフに出す時間の幅

steps07 :: Int                                -- ★ 1 フレームに進める回数
steps07 = 8

data P2 = P2 !Double !Double                  -- 平面の点 (v, w)

data World = World { wI :: !Double, wS :: !P2, wNow :: !Double, wTrail :: !(U.Vector (Double, Double)), recT, recV, recW :: !(U.Vector Double) }

start07 :: World                              -- I = 0 のつり合いの点から出発（I = 0.5 ではもう安定でないので、回り始める）
start07 = World 0.5 (fhnFixed 0) 0 U.empty U.empty U.empty U.empty

fhnDeriv :: Double -> P2 -> P2
fhnDeriv iIn (P2 v w) = P2 (v - (v * v * v) / 3 - w + iIn) (eps07 * (v + a07 - b07 * w))

fhnStep :: Double -> Double -> P2 -> P2       -- RK4 で h だけ進める
fhnStep iIn h s@(P2 v w) = P2 (clampv (v + (h / 6) * (a1 + 2 * a2 + 2 * a3 + a4)) (-10) 10) (clampv (w + (h / 6) * (b1 + 2 * b2 + 2 * b3 + b4)) (-10) 10)
  where
    P2 a1 b1 = fhnDeriv iIn s
    P2 a2 b2 = fhnDeriv iIn (P2 (v + 0.5 * h * a1) (w + 0.5 * h * b1))
    P2 a3 b3 = fhnDeriv iIn (P2 (v + 0.5 * h * a2) (w + 0.5 * h * b2))
    P2 a4 b4 = fhnDeriv iIn (P2 (v + h * a3) (w + h * b3))

cubicGap :: Double -> Double -> Double        -- 2 本のヌルクラインの差（0 になる v が交点）
cubicGap iIn v = v - (v * v * v) / 3 + iIn - (v + a07) / b07

-- つり合いの点（2 分法。差は v について減るいっぽうなので、交点は 1 つだけ）
fhnFixed :: Double -> P2
fhnFixed iIn = go (70 :: Int) (-4) 4
  where go k lo hi | k == 0 = P2 c ((c + a07) / b07)
                   | cubicGap iIn c > 0 = go (k - 1) c hi
                   | otherwise = go (k - 1) lo c
          where c = (lo + hi) / 2

-- ヤコビ行列 [[1 − v², −1], [ε, −ε·b]] の跡と行列式 → 安定かどうか
stability :: P2 -> (Double, Double, Bool)
stability (P2 v _) = (tr, det, tr < 0 && det > 0)
  where tr = 1 - v * v - eps07 * b07
        det = negate (1 - v * v) * eps07 * b07 + eps07

main :: IO ()
main = runSketch (sketch "98-07 Phase plane (FitzHugh-Nagumo)" start07)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure start07
  , skStep  = \_ _ w -> pure (advance w)
  , skDraw  = draw
  , skEvent = event }

advance :: World -> World                     -- 2 回に 1 回、軌道と波形を記録する
advance w = w { wS = lastOr (wS w) (map snd pts), wNow = t1, wTrail = U.force (U.drop (U.length trail - 700) trail), recT = put recT (map fst kept), recV = put recV [ v | (_, P2 v _) <- kept ], recW = put recW [ q | (_, P2 _ q) <- kept ] }
  where
    pts = take steps07 (drop 1 (iterate (\(t, s) -> let !t' = t + fhnDt; !s' = fhnStep (wI w) fhnDt s in (t', s')) (wNow w, wS w)))
    kept = [ p | (k, p) <- zip [0 :: Int ..] pts, odd k ]
    t1 = lastOr (wNow w) (map fst pts)
    trail = wTrail w U.++ U.fromList [ (v, q) | (_, P2 v q) <- kept ]
    old = U.length (U.takeWhile (< t1 - win07) (recT w))
    put f = slide old (f w)

planeG :: Env -> G
planeG env = G 70 124 (min (envW env * 0.46) (envH env - 170)) (envH env - 190) (-2.6) 2.6 (-1.2) 2.8

inside :: G -> (Double, Double) -> Bool
inside g (x, y) = x > gx0 g && x < gx1 g && y > gy0 g && y < gy1 g

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "The phase plane: the FitzHugh-Nagumo model" ("Up / Down: input I    P: poke (v + " ++ showNum kick07 ++ ")    click: start from that point    R: back to the equilibrium    S: save")
  , plotAxes g "v (plays the membrane potential)" "w (recovery)" [-2 .. 2] [-1 .. 2]
  , Color (col (106, 98, 142)) (Pictures [ flow (gx0 g + (i + 0.5) * (gx1 g - gx0 g) / 15) (gy0 g + (j + 0.5) * (gy1 g - gy0 g) / 12) | i <- [0 .. 14], j <- [0 .. 11] ])
  -- ヌルクライン（枠の中だけ）
  , curveXY g cyaC 2 (filter (inside g) [ (v, v - (v * v * v) / 3 + iIn) | v <- vs ])
  , curveXY g magC 2 (filter (inside g) [ (v, (v + a07) / b07) | v <- vs ])
  -- 軌道と今の点
  , Color (colA 200 yelC) (polyline 2 [ (gX g x, gY g y) | (x, y) <- U.toList (U.filter (inside g) (wTrail w)) ])
  , dotAt g inkC 14 fv fw                     -- つり合いの点：塗りつぶし = 安定、輪 = 不安定
  , if stable then Blank else dotAt g bgC 9 fv fw
  , dotAt g yelC 12 sv sw
  , Color (colA 200 panelC) (rectTL (gx g + 46) (gy g + 6) 300 62)
  , legend (gx g + 52) (gy g + 18) [(cyaC, "dv/dt = 0 (w = v - v^3/3 + I)"), (magC, "dw/dt = 0 (w = (v + a) / b)"), (yelC, "trajectory")]
  -- 右：時間の波形
  , plotAxes g2 ("time (the last " ++ showNum win07 ++ ")") "v (yellow) and w (violet)" [] [-2 .. 2]
  , drawCurve g2 vioC 1.5 (ix (recT w)) (recW w)
  , drawCurve g2 yelC 2 (ix (recT w)) (recV w)
  , noteS 22 ("input I = " ++ fmtN iIn 2) rx ty yelC
  , note ("equilibrium  v = " ++ fmtN fv 3 ++ ", w = " ++ fmtN fw 3) rx (ty + 32) inkC
  , notes rx (ty + 56) 20 (if stable then okC else yelC) (if stable then ["filled dot = stable: it comes back after a poke"] else ["open ring = unstable: it goes round and round", "(repetitive firing)"])
  , notes rx (ty + 100) 20 dimC
      [ "Jacobian trace " ++ fmtN tr 3 ++ ", determinant " ++ fmtN det 3
      , "point now  v = " ++ fmtN sv 2 ++ ", w = " ++ fmtN sw 2 ]
  , notes rx (ty + 148) 20 inkC
      (if not stable then ["fires repeatedly for I from about 0.33 to 1.42"]
       else if iIn < 0.33 then ["at rest. A strong poke (P) makes one big loop", "(one spike), then it returns"]
       else ["I is too large: v stays high, no firing"])
  , note ("a = " ++ showNum a07 ++ ", b = " ++ showNum b07 ++ ", eps = " ++ showNum eps07 ++ "   RK4, step " ++ showNum fhnDt) rx (ty + 194) dimC
  , drawSelfTest env selfTest ]
  where
    iIn = wI w
    g = planeG env
    fp@(P2 fv fw) = fhnFixed iIn
    (tr, det, stable) = stability fp
    P2 sv sw = wS w
    vs = [ gx0 g + i2d k * (gx1 g - gx0 g) / 200 | k <- [0 .. 200 :: Int] ]
    rx = gx g + gw g + 90
    g2 = G rx 124 (envW env - rx - 40) ((envH env - 190) * 0.42) (wNow w - win07) (wNow w) (-2.6) 2.8
    ty = gy g2 + gh g2 + 62
    -- 流れの向き（短い線と、先の点）
    flow v q =
      let P2 dv dw = fhnDeriv iIn (P2 v q)
          px = d2f (dv / (gx1 g - gx0 g)) * gw g
          py = d2f (negate dw / (gy1 g - gy0 g)) * gh g
          l = let r = sqrt (px * px + py * py) in if r > 0 then r else 1
          (cx, cy) = (gX g v, gY g q)
      in Pictures [Line [(cx - 6 * px / l, cy - 6 * py / l), (cx + 6 * px / l, cy + 6 * py / l)], circleAt (cx + 6 * px / l) (cy + 6 * py / l) 3.5]

event :: Env -> Event -> World -> IO World
event env ev w
  | Just (mx, my) <- clickOf env ev =         -- 平面の中をクリック → その点から出発
      let g = planeG env
          v = gx0 g + realToFrac ((mx - gx g) / gw g) * (gx1 g - gx0 g)
          q = gy0 g + realToFrac ((gy g + gh g - my) / gh g) * (gy1 g - gy0 g)
      in pure (if inside g (v, q) then restart (P2 v q) w else w)
  | otherwise = case keyOf ev of
      Just KU -> pure (setI (wI w + 0.05))
      Just KD -> pure (setI (wI w - 0.05))
      Just (KC 'p') -> let P2 v q = wS w in pure w { wS = P2 (clampv (v + kick07) (-10) 10) q }
      Just (KC 'r') -> pure (restart (fhnFixed (wI w)) w)
      Just (KC 's') -> saveSvg "phase_plane" env (draw env w) >> pure w
      _ -> pure w
  where
    setI i = w { wI = clampv (i2d (jsRound (i * 100)) / 100) 0 1.6 }
    restart s q = q { wS = s, wTrail = U.empty }

-- ---------- やってみよう ----------
-- 1. ↓ で I = 0 にして、止まるのを待つ。P を 1 回押すと？ ★ kick07 を 0.4 にすると？（しきい値は「全か無か」）
-- 2. I を 0.05 ずつ上げる。回り始めるのはいくつ？ そのとき ● が ○ に変わるのを確かめよう
-- 3. I を 1.5 まで上げると、また止まる。交点は曲線のどの部分にある？（まん中の「上り坂」にあるときだけ回る）
-- 4. 平面のいろいろな点をクリック。どこから出発しても、同じ輪（リミットサイクル）に巻きつく？
-- 5. ★ eps07 を 0.02 にすると、w がもっとゆっくりになる。波形はどう変わる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("I = 0 のつり合いの点は 1 つだけ：v = −1.199、w = −0.624（± 0.001）で、2 つの式がどちらも 0", signs == 1 && near v0 (-1.1994) 1e-3 && near w0 (-0.6243) 1e-3 && abs d0v < 1e-9 && abs d0w < 1e-9)
  , ("I = 0 では安定（ヤコビ行列の跡 " ++ fmtN tr0 3 ++ " < 0、行列式 " ++ fmtN det0 3 ++ " > 0）", ok0 && tr0 < -0.3)
  , ("I = 0：小さくつつく（+0.3）と、スパイクなしでつり合いの点にもどる", mxS < -0.8 && gap endS fp0 < 1e-4)
  , ("I = 0：強くつつく（+0.7）と、大きく 1 周（v の最大 " ++ fmtN mxL 2 ++ " > 1.5）してからもどる", mxL > 1.5 && gap endL fp0 < 1e-4)
  , ("I = 0.5：つり合いの点は不安定（跡 > 0）で、リミットサイクルになる（v の振れ幅 " ++ fmtN (hi - lo) 2 ++ " > 3、周期 " ++ fmtN period 1 ++ "）", not ok5 && tr5 > 0 && hi - lo > 3 && period > 30 && period < 50)
  , ("切りかわりは I ≈ 0.33 と 1.42：I = 0.30 と 1.45 は安定、I = 0.35 と 1.40 は不安定", all st [0.3, 1.45] && not (any st [0.35, 1.4]))
  , ("きざみを半分にしても、時刻 20 の点は 1e-5 以内で同じ（RK4 は十分に細かい）", gap ha hb < 1e-5 && (let P2 v _ = ha in abs v < 5)) ]
  where
    fp0@(P2 v0 w0) = fhnFixed 0
    P2 d0v d0w = fhnDeriv 0 fp0
    gaps = [ cubicGap 0 (-4 + i2d k * 0.01) > 0 | k <- [0 .. 800 :: Int] ]
    signs = length (filter id (zipWith (/=) gaps (drop 1 gaps)))
    (tr0, det0, ok0) = stability fp0
    gap (P2 a b) (P2 c d) = hypot (a - c) (b - d)
    st i = let (_, _, s) = stability (fhnFixed i) in s
    -- つつく大きさ e から 6000 回進めたときの v の最大と、最後の点
    poke e = go (6000 :: Int) (P2 (v0 + e) w0) (-9)
    go 0 s !m = (m, s)
    go k !s !m = let s1@(P2 v _) = fhnStep 0 fhnDt s in go (k - 1) s1 (max m v)
    (mxS, endS) = poke 0.3
    (mxL, endL) = poke 0.7
    fp5@(P2 v5 w5) = fhnFixed 0.5
    (tr5, _, ok5) = stability fp5
    (lo, hi, ups) = cyc 0 (P2 (v5 + 0.01) w5) 9 (-9) []
    cyc :: Int -> P2 -> Double -> Double -> [Double] -> (Double, Double, [Double])
    cyc k !s@(P2 a _) !l !h us
      | k >= 16000 = (l, h, reverse us)
      | k > 8000 = cyc (k + 1) n (min l b) (max h b) (if a < 0 && b >= 0 then i2d k * fhnDt : us else us)
      | otherwise = cyc (k + 1) n l h us
      where n@(P2 b _) = fhnStep 0.5 fhnDt s
    period = if length ups >= 3 then (lastOr 0 ups - headOr 0 ups) / i2d (length ups - 1) else 0
    ha = iterate (fhnStep 0.5 fhnDt) (P2 0.5 0.2) !! 400
    hb = iterate (fhnStep 0.5 (fhnDt / 2)) (P2 0.5 0.2) !! 800

-- ==================================================
-- ここから下は「神経の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（暗室のオシロスコープ：黄色の波形、水色の補助線、白っぽい文字）
type RGB = (Float, Float, Float)

bgC :: RGB
bgC = (17, 13, 27)                            -- 背景（暗室）

inkC :: RGB
inkC = (238, 234, 224)                        -- 文字

yelC :: RGB
yelC = (255, 214, 64)

cyaC :: RGB
cyaC = (104, 218, 232)

magC :: RGB
magC = (244, 114, 168)

okC :: RGB
okC = (126, 224, 150)

badC :: RGB
badC = (255, 112, 92)

dimC :: RGB
dimC = (158, 152, 182)

panelC :: RGB
panelC = (27, 22, 41)

lineC :: RGB
lineC = (66, 58, 92)

vioC :: RGB
vioC = (168, 140, 255)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- はさむ（NaN なら a に戻す）
clampv :: Double -> Double -> Double -> Double
clampv v a b = if isNaN v then a else if v < a then a else if v > b then b else v

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

d2f :: Double -> Float                        -- 描くときの Float（NaN・∞ は 0）
d2f v = if isFin v then realToFrac v else 0

i2d :: Int -> Double
i2d = fromIntegral

i2f :: Int -> Float
i2f = fromIntegral

floorI :: Double -> Int
floorI v = floor (clampv v (-1e15) 1e15)

-- JavaScript の Math.round（.5 は大きいほうへ）
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

-- 配列の i 番目（なければ 0）
ix :: U.Vector Double -> Int -> Double
ix v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

lastOr :: a -> [a] -> a
lastOr d xs = if null xs then d else last xs

-- 数を書く（小数 d 桁。"-0.00" は "0.00" に。負の符号は −。画面では ASCII の - になる）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "−" else "") ++ (if d > 0 then ip ++ "." ++ fp else ip)
  where
    n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer
    ds = show n
    padded = replicate (d + 1 - length ds) '0' ++ ds
    (ip, fp) = splitAt (length padded - d) padded

-- 有効数字 k 桁の整数 n と 10 の指数 e（|v| ≈ n × 10^(e − k + 1)）
digitsOf :: Int -> Double -> (Integer, Int)
digitsOf k v
  | n1 >= top = (n1 `div` 10, e1 + 1)
  | otherwise = (n1, e1)
  where
    a = toRational (abs v)
    top = 10 ^ k :: Integer
    pick e = (floor (a / (10 ^^ (e - k + 1)) + 1 / 2) :: Integer, e)
    e0 = floor (logBase 10 (abs v)) :: Int
    (n1, e1) = case pick e0 of
      (n, e) | n >= top -> pick (e + 1)
             | n < top `div` 10 -> pick (e - 1)
             | otherwise -> (n, e)

-- 有効数字 k 桁に丸めた数（JavaScript の +v.toPrecision(k)）
roundPrec :: Int -> Double -> Double
roundPrec k v
  | not (isFin v) || v == 0 = 0
  | otherwise = let (n, e) = digitsOf k v in signum v * fromRational (fromIntegral n * 10 ^^ (e - k + 1))

-- いちばん短い 10 進数で書く（JavaScript の String(v)）
showNum :: Double -> String
showNum v
  | not (isFin v) = fmtN v 0
  | v == 0 = "0"
  | v < 0 = '-' : showNum (negate v)
  | e >= k && e <= 21 = ds ++ replicate (e - k) '0'
  | e > 0 && e <= 21 = take e ds ++ "." ++ drop e ds
  | e > -6 && e <= 0 = "0." ++ replicate (negate e) '0' ++ ds
  | otherwise = take 1 ds ++ (if k > 1 then "." ++ drop 1 ds else "") ++ "e" ++ (if e > 0 then "+" else "-") ++ show (abs (e - 1))
  where
    (ds0, e) = floatToDigits 10 v
    ds = concatMap show ds0
    k = length ds

-- 新しい値を後ろに足し、前から k 個すてる（流れるグラフの記録。長さは限りがある）
slide :: Int -> U.Vector Double -> [Double] -> U.Vector Double
slide k old new = U.force (U.drop k (old U.++ U.fromList new))

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

unitPos :: Double -> Double -> Double -> Float
unitPos v a b = d2f (clampv ((v - a) / (b - a)) (-0.01) 1.01)

gX, gY :: G -> Double -> Float
gX g v = gx g + unitPos v (gx0 g) (gx1 g) * gw g
gY g v = gy g + gh g - unitPos v (gy0 g) (gy1 g) * gh g

-- 枠・目もりの線・数字・軸の名前（単位つき）
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures
  [ Color (col panelC) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Pictures [ vLine g (colA 110 lineC) 1 v | v <- xt ]
  , Pictures [ hLine g (colA 110 lineC) 1 v | v <- yt ]
  , Color (col lineC) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , Pictures [ sayC (tick v) (gX g v) (gy g + gh g + 19) 14 (col dimC) | v <- xt ]
  , Pictures [ sayR (tick v) (gx g - 6) (gY g v + 5) 14 (col dimC) | v <- yt ]
  , sayR xl (gx g + gw g) (gy g + gh g + 37) 14 (col inkC)
  , say yl (gx g) (gy g - 8) 14 (col inkC) ]
  where tick = showNum . roundPrec 4

-- 値 v の位置に、枠いっぱいのたて線・横線
vLine, hLine :: G -> Color -> Float -> Double -> Picture
vLine g c sw v = Color c (lineW sw (gX g v, gy g) (gX g v, gy g + gh g))
hLine g c sw v = Color c (lineW sw (gx g, gY g v) (gx g + gw g, gY g v))

-- 値 (vx, vy) の位置に直径 d の点
dotAt :: G -> RGB -> Float -> Double -> Double -> Picture
dotAt g c d vx vy = Color (col c) (circleAt (gX g vx) (gY g vy) d)

-- 折れ線。gloss の Line は細いので、太さ w のかわりに少しずつずらして重ねる（線分ごとに四角を作るより軽い）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> Pictures [ Translate dx dy (Line pts) | (dx, dy) <- shifts ]
  _ -> Blank
  where shifts | w <= 1.2 = [(0, 0)]
               | w <= 1.7 = [(0, 0), (0.4, 0.6)]
               | otherwise = [(-0.5, -0.5), (0.5, -0.5), (0.5, 0.5), (-0.5, 0.5)]

-- (横の値, たての値) の列を折れ線に
curveXY :: G -> RGB -> Float -> [(Double, Double)] -> Picture
curveXY g c sw ps = Color (col c) (polyline sw [ (gX g x, gY g y) | (x, y) <- ps, isFin y ])

-- ys の i 番目を x = xOf i に。長いときは間引いて 700 点まで
drawCurve :: G -> RGB -> Float -> (Int -> Double) -> U.Vector Double -> Picture
drawCurve g c sw xOf ys = curveXY g c sw [ (xOf i, U.unsafeIndex ys i) | i <- [0, stride .. n - 1] ]
  where n = U.length ys
        stride = max 1 ((n + 699) `div` 700)

legend :: Float -> Float -> [(RGB, String)] -> Picture   -- 凡例：[(色, 名前)]
legend x y items = Pictures
  [ Pictures [Color (col c) (lineW 3 (x, yy) (x + 18, yy)), say s (x + 26) (yy + 5) 14 (col inkC)]
  | (k, (c, s)) <- zip [0 ..] items, let yy = y + 20 * i2f k ]

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env ps = Translate (negate (envW env) / 2) (envH env / 2) (Scale 1 (-1) (Pictures (Color (col bgC) (rectTL 0 0 (envW env) (envH env)) : ps)))

-- 押されたキー（文字は小文字にそろえる。スペースは ' '）
data K = KC Char | KU | KD | KL | KR deriving Eq

keyOf :: Event -> Maybe K
keyOf ev = case ev of
  EventKey (Char c) Down _ _ -> Just (KC (if c >= 'A' && c <= 'Z' then toEnum (fromEnum c + 32) else c))
  EventKey (SpecialKey k) Down _ _ -> case k of
    KeySpace -> Just (KC ' ')
    KeyUp -> Just KU
    KeyDown -> Just KD
    KeyLeft -> Just KL
    KeyRight -> Just KR
    _ -> Nothing
  _ -> Nothing

-- 左クリックの位置（p5.js の mouseX, mouseY）
clickOf :: Env -> Event -> Maybe (Float, Float)
clickOf env ev = case ev of
  EventKey (MouseButton LeftButton) Down _ (mx, my) -> Just (mx + envW env / 2, envH env / 2 - my)
  _ -> Nothing

-- 画面の文字は ASCII だけ
asciiText :: String -> String
asciiText = concatMap (\c -> case c of { '∞' -> "inf"; '−' -> "-"; 'µ' -> "u"; _ -> [c] })

-- 左下が (x, y) の文字（y は文字の下の線）。中央揃えと右揃え
say, sayC, sayR :: String -> Float -> Float -> Float -> Color -> Picture
say s x y size c = Translate x y (Scale 1 (-1) (label 0 0 size c (asciiText s)))
sayC s x y size c = say s (x - textW s size / 2) y size c
sayR s x y size c = say s (x - textW s size) y size c

textW :: String -> Float -> Float             -- 文字の幅（だいたい）
textW s size = i2f (length (asciiText s)) * size * 0.72

note :: String -> Float -> Float -> RGB -> Picture          -- 説明の文字（大きさ 14）
note s x y c = say s x y 14 (col c)

noteS :: Float -> String -> Float -> Float -> RGB -> Picture -- 大きさ sz の文字
noteS sz s x y c = say s x y sz (col c)

notes :: Float -> Float -> Float -> RGB -> [String] -> Picture -- 何行かの説明（行の間隔 lead）
notes x y lead c ls = Pictures [ note s x (y + lead * i2f i) c | (i, s) <- zip [0 ..] ls ]

-- 左上の見出しと操作の説明（幅に合わせて単語の切れ目で折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [say t 30 36 20 (col inkC), notes 30 60 18 dimC (wrapText (envW env - 60) s)]

wrapText :: Float -> String -> [String]
wrapText w = go "" . words
  where
    go cur [] = [cur | not (null cur)]
    go cur (wd : ws)
      | null cur = go wd ws
      | textW (cur ++ " " ++ wd) 14 <= w = go (cur ++ " " ++ wd) ws
      | otherwise = cur : go wd ws

circleAt :: Float -> Float -> Float -> Picture -- 中心 (x, y)、直径 d の円
circleAt x y d = Translate x y (disc (max 0 d / 2))

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

-- ---- 自己テストの道具
near :: Double -> Double -> Double -> Bool    -- a と b の差が tol 以内
near a b tol = isFin a && abs (a - b) <= tol

-- 結果を端末に出す（テストモードでは失敗した項目とまとめの 1 行だけ）
printSelfTest :: [(String, Bool)] -> IO ()
printSelfTest rs = do
  hSetEncoding stdout utf8
  quiet <- lookupEnv "ART_TEST"
  forM_ rs $ \(nm, ok) -> when (quiet == Nothing || not ok) (putStrLn ((if ok then "OK    " else "FAIL  ") ++ nm))
  putStrLn (selfTestLine rs)

selfTestLine :: [(String, Bool)] -> String
selfTestLine rs = "Self-test " ++ (if all snd rs then "OK " else "FAIL ") ++ show (length (filter snd rs)) ++ " / " ++ show (length rs)

drawSelfTest :: Env -> [(String, Bool)] -> Picture   -- 右下に小さく
drawSelfTest env rs = say (selfTestLine rs) (envW env - 210) (envH env - 14) 14 (col (if all snd rs then okC else badC))
