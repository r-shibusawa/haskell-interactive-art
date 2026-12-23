-- ============================================
-- 03 ケーブルを伝わると弱まる ─ チャネルが開かない「受け身」の樹状突起は、水もれするホースのようなもの。
-- 左はしに電流を入れつづけると、電位は遠くへ行くほど小さくなり、落ち着いたあとは V(x) = V(0)·exp(−x/λ)。
--   長さ定数 λ = √( (d/4) · Rm / Ri )　　d 太さ、Rm 膜の抵抗 [Ω·cm²]、Ri 中の液の抵抗 [Ω·cm]
-- 太いほど、膜がもれにくいほど、遠くまで届く。モデル：100 µm の区画を 60 個つないだ鎖（6 mm、両はしは閉じている）。
--   各区画：C·dV/dt = −V/R膜 + (となりとの電位の差)/R軸 + I　　積分は RK4、きざみ 0.02 ms（固定）。V は静止からの差 [mV]
-- ← → 太さ d　↑↓ 膜の抵抗 Rm　スペース 電流を入れ直す　R もどす　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import qualified Data.Vector.Unboxed as U
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

nSeg :: Int                                   -- 区画の数
nSeg = 60

dx03, ri03, cm03, iInj03, dt03 :: Double
dx03 = 100                                    -- 区画の長さ [µm]
ri03 = 150                                    -- ★ 中の液の抵抗 [Ω·cm]
cm03 = 1                                      -- ★ 膜の容量 [µF/cm²]
iInj03 = 0.025                                -- ★ 左はしに入れる電流 [nA]
dt03 = 0.02                                   -- RK4 のきざみ [ms]

steps03 :: Int                                -- ★ 1 フレームに進める回数（25 × 0.02 = 0.5 ms）
steps03 = 25

data World = World { wD, wRm :: !Double, wSeg :: !(U.Vector Double), wNow :: !Double }

start03 :: World
start03 = World 2 20000 (U.replicate nSeg 0) 0

lambdaOf :: Double -> Double -> Double -> Double   -- 長さ定数 [µm]
lambdaOf dUm rm ri = 1e4 * sqrt (((dUm * 1e-4) / 4) * rm / ri)

-- 1 区画の式の係数（もれ [1/ms]、となりとの結合 [1/ms]、電流 [mV/ms]）
data Coef = Coef { cLeak, cAx, cInj :: !Double }

cableCoef :: Double -> Double -> Coef
cableCoef dUm rm = Coef ((gLeak / cap) * 1e-3) ((gAx / cap) * 1e-3) ((iInj03 * 1e-9 / cap) * 1e-3 * 1e3)
  where
    d = dUm * 1e-4                            -- [cm]
    dx = dx03 * 1e-4
    area = pi * d * dx                        -- [cm²]
    cap = cm03 * 1e-6 * area                  -- [F]
    gLeak = area / rm                         -- [S]
    gAx = (pi * d * d / 4) / (ri03 * dx)      -- [S]

-- となりとの電位の差で電流が流れる。両はしは閉じている（外へは流れない）
cableDeriv :: Coef -> U.Vector Double -> U.Vector Double
cableDeriv (Coef leak ax inj) v = U.imap f v
  where
    f i u = let lft = if i > 0 then U.unsafeIndex v (i - 1) - u else 0
                rgt = if i < nSeg - 1 then U.unsafeIndex v (i + 1) - u else 0
            in negate leak * u + ax * (lft + rgt) + (if i == 0 then inj else 0)

cableStep :: Coef -> Double -> U.Vector Double -> U.Vector Double   -- RK4 で dt だけ進める
cableStep co dt v = U.izipWith (\i u a -> clampv (u + (dt / 6) * (a + 2 * U.unsafeIndex k2 i + 2 * U.unsafeIndex k3 i + U.unsafeIndex k4 i)) (-1e4) 1e4) v k1
  where
    k1 = cableDeriv co v
    k2 = cableDeriv co (U.zipWith (\u k -> u + 0.5 * dt * k) v k1)
    k3 = cableDeriv co (U.zipWith (\u k -> u + 0.5 * dt * k) v k2)
    k4 = cableDeriv co (U.zipWith (\u k -> u + dt * k) v k3)

cableRun :: Int -> Coef -> U.Vector Double -> U.Vector Double   -- n 回くり返す
cableRun n co !v = if n <= 0 then v else cableRun (n - 1) co (cableStep co dt03 v)

-- 落ち着いたあとの答えを、連立 1 次方程式（3 本の対角線）で直接とく
cableSteady :: Coef -> U.Vector Double
cableSteady (Coef leak ax inj) = U.fromList (back (reverse (forward 0 0 0)))
  where
    -- 上から消していく：各行を b·v[i] + c·v[i+1] = r の形に（前の行の b, r を使う）
    forward :: Int -> Double -> Double -> [(Double, Double, Double)]
    forward i pb pr
      | i >= nSeg = []
      | otherwise =
          let nb = (if i > 0 then 1 else 0) + (if i < nSeg - 1 then 1 else 0)
              m = if i > 0 then negate ax / pb else 0
              b = leak + nb * ax - m * negate ax
              r = (if i == 0 then inj else 0) - m * pr
          in (b, if i < nSeg - 1 then negate ax else 0, r) : forward (i + 1) b r
    -- 下から順にもどす
    back = reverse . go 0
      where go _ [] = []
            go next ((b, c, r) : rest) = let v = (r - c * next) / b in v : go v rest

valueAt :: U.Vector Double -> Double -> Double   -- 区画のあいだは直線でつなぐ
valueAt v xUm = let f = clampv (xUm / dx03) 0 (i2d nSeg - 1.0001)
                    i = floorI f
                in ix v i + (ix v (i + 1) - ix v i) * (f - i2d i)

main :: IO ()
main = runSketch (sketch "98-03 Decay along a cable" start03)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure start03
  , skStep  = \_ _ w -> pure w { wSeg = cableRun steps03 (cableCoef (wD w) (wRm w)) (wSeg w), wNow = wNow w + i2d steps03 * dt03 }
  , skDraw  = draw
  , skEvent = event }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Weaker along the cable: a passive dendrite" "Left / Right: diameter d    Up / Down: membrane resistance Rm    Space: inject again    R: reset    S: save"
  -- 上：樹状突起の絵（明るさ = 電位）
  , Pictures [ Color (col (40 + 215 * u, 34 + 180 * u, 60 + 4 * u)) (rectTL (x + i2f i * segW) (ty + 28 - th / 2) (segW + 0.6) th)
             | i <- [0 .. nSeg - 1], let u = d2f (clampv (ix seg i / vTop) 0 1) ]
  , Color (col cyaC) (Pictures [ lineW 2 (xi, ty - 6) (xi, ty + 28 - th / 2), Polygon [(xi - 6, ty + 20 - th / 2), (xi + 6, ty + 20 - th / 2), (xi, ty + 28 - th / 2)] ])
  , note ("current " ++ showNum (roundPrec 6 (iInj03 * 1000)) ++ " pA") (xi + 12) (ty + 2) cyaC
  -- 下：V(x) のグラフ
  , plotAxes g "distance from the left end x (um)" "potential (difference from rest) V (mV)" [0, 1000 .. 5000] yt
  , Color (col cyaC) (Pictures [ lineW 1.5 (p i) (p (i + 1)) | i <- [0, 2 .. nSeg - 2] ])
  , drawCurve g yelC 3 (\i -> i2d i * dx03) seg
  , if lam < gx1 g then Pictures              -- x = λ の印：ここで 1/e = 36.8%
      [ vDash g vioC lam
      , note ("x = lambda = " ++ fmtN lam 0 ++ " um") (gX g lam + 8) (gy g + 62) vioC
      , note "here 36.8 % (1/e)" (gX g lam + 8) (gy g + 82) vioC
      , dotAt g vioC 9 lam (ix fin 0 / exp 1) ] else Blank
  , legend (gx g + gw g - 380) (gy g + 18) [(yelC, "V(x) now (t = " ++ fmtN (min (wNow w) 9999) 0 ++ " ms)"), (cyaC, "V(0) exp(-x / lambda), when settled")]
  -- 数字
  , noteS 16 ("d = " ++ fmtN (wD w) 1 ++ " um") 30 by inkC
  , noteS 16 ("Rm = " ++ showNum (wRm w) ++ " Ohm cm2") 220 by inkC
  , note ("Ri = " ++ showNum ri03 ++ " Ohm cm (inside)") 540 by dimC
  , noteS 21 ("lambda = " ++ fmtN lam 0 ++ " um") 30 (by + 32) yelC
  , note ("tau = Rm Cm = " ++ fmtN tau 0 ++ " ms") 330 (by + 32) dimC
  , note ("left end " ++ fmtN (ix seg 0) 2 ++ " mV -> 1000 um away " ++ fmtN (valueAt seg 1000) 2 ++ " mV (" ++ fmtN (100 * valueAt seg 1000 / max 1e-9 (ix seg 0)) 0 ++ " %)") 600 (by + 32) inkC
  , notes 30 (by + 62) 21 dimC [ "input from a far synapse is smaller when it reaches the cell body.", "4 times the diameter gives only 2 times lambda (sqrt of d)" ]
  , drawSelfTest env selfTest ]
  where
    seg = wSeg w
    fin = cableSteady (cableCoef (wD w) (wRm w))
    lam = lambdaOf (wD w) (wRm w) ri03
    tau = wRm w * cm03 * 1e-3
    x = 90
    gW = envW env - 180
    ty = 118
    th = d2f (clampv (8 + wD w * 5) 10 48)
    segW = gW / i2f nSeg
    xi = x + segW / 2
    vTop = max 1e-9 (ix fin 0)
    yTop = max 2 (i2d (ceilI (vTop * 1.15 / 2)) * 2)
    yt = takeWhile (<= yTop + 1e-9) (iterate (+ (if yTop > 24 then 8 else if yTop > 12 then 4 else 2)) 0)
    g = G x (ty + 96) gW (envH env - ty - 96 - 160) 0 (i2d (nSeg - 1) * dx03) 0 yTop
    p i = (gX g (i2d i * dx03), gY g (ix fin 0 * exp (negate (i2d i) * dx03 / lam)))
    by = envH env - 104

restart :: World -> World
restart w = w { wSeg = U.replicate nSeg 0, wNow = 0 }

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just KR -> pure w { wD = clampv (wD w * 2) 0.5 8 }
  Just KL -> pure w { wD = clampv (wD w / 2) 0.5 8 }
  Just KU -> pure w { wRm = clampv (wRm w * 2) 5000 40000 }
  Just KD -> pure w { wRm = clampv (wRm w / 2) 5000 40000 }
  Just (KC ' ') -> pure (restart w)
  Just (KC 'r') -> pure start03
  Just (KC 's') -> saveSvg "cable_decay" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. スペースで電流を入れ直す。電位は近くから先に上がり、遠くはおくれて上がる。落ち着くまで何 ms？
-- 2. → で太さを 2 倍、4 倍に。λ は何倍になる？ 左はしの電位はどうなる？（太いと電流が逃げやすい）
-- 3. ↓ で膜の抵抗を小さく（もれやすく）すると、λ と τ はそれぞれどうなる？
-- 4. 1000 µm 先に何 % 届くかを、d = 0.5、2、8 µm でくらべよう
-- 5. 弱まらずに遠くまで運ぶには？ → 活動電位（04）と髄鞘（08）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("d = 2 µm、Rm = 20000 Ω·cm²、Ri = 150 Ω·cm の長さ定数は 816.5 µm（± 0.1）", near lam 816.5 0.1)
  , ("λ は √d と √Rm に比例：太さ 4 倍で 2 倍、Rm 2 倍で √2 倍", near (lambdaOf 8 20000 150 / lam) 2 1e-9 && near (lambdaOf 2 40000 150 / lam) (sqrt 2) 1e-9)
  , ("RK4 で落ち着いたあと、x = λ の電位は左はしの 1/e（± 1%）：" ++ fmtN ratio 4, ix v 0 > 1 && abs (ratio / exp (-1) - 1) < 0.01)
  , ("時間を進めた答え = 連立方程式を直接といた答え（差は左はしの 0.1% 未満）", U.length fin == nSeg && maxV (U.zipWith (\a b -> abs (a - b) / ix fin 0) v fin) < 1e-3)
  , ("閉じたはしのケーブルの式 cosh((L − x)/λ) / cosh(L/λ) と、どの区画でも 1% 以内で合う", maxV (U.imap (\i a -> abs (a / ix fin 0 - cosh ((len - i2d i * dx03) / lam) / cosh (len / lam))) fin) < 0.01)
  , ("電位は遠くへ行くほど小さく、マイナスにはならない", U.all (> 0) fin && U.and (U.zipWith (>) fin (U.drop 1 fin)))
  , ("入力抵抗 V(0)/I は式 Ri·λ/(π(d/2)²) = " ++ fmtN rTheory 0 ++ " MΩ と 10% 以内（区画に分けた分のずれ）", abs (ix fin 0 / iInj03 / rTheory - 1) < 0.1)
  , ("太さ 8 µm では 1000 µm 先に届く割合が 2 µm より大きい", ix wide 10 / ix wide 0 > ix fin 10 / ix fin 0 + 0.1) ]
  where
    lam = lambdaOf 2 20000 150
    co = cableCoef 2 20000
    v = cableRun 12500 co (U.replicate nSeg 0)   -- 250 ms（τ = 20 ms の 12 倍以上）
    ratio = valueAt v lam / ix v 0
    fin = cableSteady co
    len = i2d (nSeg - 1) * dx03
    rTheory = (ri03 * lam * 1e-4) / (pi * 1e-8) * 1e-6   -- [MΩ]：Ri·λ / (π·(d/2)²)
    wide = cableSteady (cableCoef 8 20000)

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

ceilI :: Double -> Int
ceilI v = ceiling (clampv v (-1e15) 1e15)

-- 配列の i 番目（なければ 0）
ix :: U.Vector Double -> Int -> Double
ix v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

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

-- 配列の最大（空なら −1e9）
maxV :: U.Vector Double -> Double
maxV = U.foldl' max (-1e9)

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

-- 点線のたて線・横線（しきい値など）。横線は右はしに名前
vDash :: G -> RGB -> Double -> Picture
vDash g c v = Color (col c) (dashLine 1 (gX g v, gy g) (gX g v, gy g + gh g))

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

dashLine :: Float -> (Float, Float) -> (Float, Float) -> Picture  -- 点線（線 5、すき間 5）
dashLine wt (x1, y1) (x2, y2) = Pictures [ lineW wt (p s) (p (min l (s + 5))) | l > 0, s <- takeWhile (< l) (iterate (+ 10) 0) ]
  where
    l = dist2 (x1, y1) (x2, y2)
    p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)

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
