-- ============================================
-- 02 心臓ベクトルと誘導 ─ 心臓の電気を、正面から見た 1 本の矢印（心臓ベクトル）で表す。
-- 右手 RA・左手 LA・左足 LL を正三角形の頂点に置き（アイントホーフェンの三角形）、矢印を 3 つの辺の向きへ射影したものが
-- I・II・III 誘導の波形になる。誘導は 2 つの電極の電位の差なので、どの瞬間も I + III = II（アイントホーフェンの法則）。
-- 心電図はここで合成した模型（P・Q・R・S・T の山の和）。本物の記録ではない
-- 操作：ドラッグ 矢印の向き（電気軸）　← → 5° ずつ回す　A 手足の誘導 aVR・aVL・aVF に切りかえ　スペース 止める　0 もとに戻す　S 画面を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2, at)
import Data.Bits (shiftR, xor, (.|.))
import Data.Char (toLower)
import Data.List (foldl')
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

slow :: Double
slow = 0.22                                   -- ★ 時間の進む速さ（1 = 本物と同じ速さ）

mvPx :: Double
mvPx = 150                                    -- ★ 矢印の長さ：1 mV を何ピクセルで描くか

tA, tB :: Double                              -- 1 拍のうち、見せる時間の範囲 [s]（R の頂点が 0）
tA = -0.30
tB = 0.50

triX, triY, triR :: Double                    -- 三角形の中心と、中心から頂点までの長さ
triX = 330
triY = 425
triR = 205

data World = World
  { wTurn   :: !Int                           -- 矢印を回した角度 [度]
  , wNow    :: !Double
  , wPaused, wAug, wDrag :: !Bool
  , wTest   :: [(String, Bool)] }

world0 :: World
world0 = World 0 tA False False False selfTest

main :: IO ()
main = runSketch (sketch "97-02 Heart vector and leads" world0)
  { skBack  = col bgc
  , skStart = \_ -> printSelfTest selfTest >> pure world0
  , skStep  = \env dt w -> pure (step env dt w)
  , skDraw  = draw
  , skEvent = event }

step :: Env -> Float -> World -> World
step env dt w = w { wNow = t2, wTurn = wrapDeg (if wDrag w then aim else wTurn w) }
  where
    t1 = wNow w + slow * msOf dt / 1000
    t2 | wPaused w = wNow w
       | t1 > tB = tA
       | otherwise = t1
    (mx, my) = mouseP env
    aim = jsRound (atan2 (realToFrac my - triY) (realToFrac mx - triX) * 180 / pi - 60)   -- 60° = R 波のもとの向き

wrapDeg :: Int -> Int                         -- −180〜179 に折り返す
wrapDeg d = (d + 180) `mod` 360 - 180

draw :: Env -> World -> Picture
draw env w = screen env (wTest w) "Heart vector and leads: one arrow seen from three directions"
  "drag: turn the arrow (electrical axis)   <- -> turn by 5 deg   A limb leads aVR aVL aVF   space pause   0 reset   S save (SVG)"
  [ drawTriangle turn hv ld
  , drawStrips w turn ld
  , note ("now [mV]:  I = " ++ fmtN (l 0) 3 ++ "   III = " ++ fmtN (l 2) 3) 700 716 ink 15
  , note ("I + III = " ++ fmtN (l 0 + l 2) 3 ++ "   II = " ++ fmtN (l 1) 3) 700 738 ink 15
  , note ("aVR + aVL + aVF = " ++ fmtN (l 3 + l 4 + l 5) 3 ++ " mV (always 0)") 700 760 dimc 14
  , note ("electrical axis (mean QRS arrow) = " ++ fmtN (meanQrsAxis turn) 0 ++ " deg") 60 694 ink 15
  , note ("direction found from leads I and aVF = " ++ fmtN (axisFromLeads turn) 0 ++ " deg") 60 716 ink 15
  , note "0 deg = right, +90 = down." 60 740 dimc 14
  , note "Textbook rule of thumb: about -30 to +90 deg" 60 760 dimc 14 ]
  where
    turn = i2d (wTurn w)
    hv = heartVec (wNow w) ecgWaves turn
    ld = leadsOf hv
    l i = at' ld i 0

drawTriangle :: Double -> (Double, Double) -> [Double] -> Picture
drawTriangle turn (hx, hy) ld = Pictures
  [ Color (col linec) (thickPath 2 (map p2 (corners ++ take 1 corners)))
  , noteC "RA (right arm)" (f2 ax) (f2 ay - 12) ink 14
  , noteC "LA (left arm)" (f2 bx) (f2 by - 12) ink 14
  , noteC "LL (left leg)" (f2 cx) (f2 cy + 24) ink 14
  -- 1 拍のあいだに矢印の先がたどる道（うすい線）
  , Color (col linec) (polyline 1.5 [ tipOf (heartVec (tA + 0.002 * i2d i) ecgWaves turn) | i <- [0 .. 400] ])
  , Pictures (zipWith3 side [0 ..] [(0, 1), (0, 2), (1, 2)] [redc, cyanc, ambc])
  , arrowLine ink 4 c0 tip 14
  , discAt ink (f2 triX) (f2 triY) 8
  -- 電気軸の向き（短い印）
  , seg grnc 2 (rim 178) (rim 194)
  , let (x, y) = rim 214 in noteC "axis" x (y + 5) grnc 14
  , notes 60 114 18 dimc ["white arrow = heart vector; its tip draws", "3 loops per beat: P, QRS, T"] ]
  where
    corners = [ (triX + ux * triR, triY + uy * triR) | (ux, uy) <- limbDir ]
    corner i = at' corners i (0, 0)
    (ax, ay) = corner 0
    (bx, by) = corner 1
    (cx, cy) = corner 2
    p2 (x, y) = (f2 x, f2 y)
    tipOf (x, y) = p2 (triX + x * mvPx, triY + y * mvPx)
    tip = tipOf (hx, hy)
    c0 = p2 (triX, triY)
    axisA = meanQrsAxis turn * pi / 180
    rim r = p2 (triX + cos axisA * r, triY + sin axisA * r)
    -- 3 つの辺への射影（辺のまん中から、辺にそって。辺の少し外側に描く）
    side :: Int -> (Int, Int) -> RGB -> Picture
    side k (a, b) c =
      let (xa, ya) = corner a
          (xb, yb) = corner b
          len = triR * sqrt 3
          (ux, uy) = ((xb - xa) / len, (yb - ya) / len)
          (ox, oy) = if k == 0 then (0, -16) else (if k == 1 then -16 else 16, 10)
          mx = (xa + xb) / 2 + ox
          my = (ya + yb) / 2 + oy
          v = at' ld k 0 * mvPx
          end = p2 (mx + ux * v, my + uy * v)
          (tx, ty) = case k of { 0 -> (-28, -30); 1 -> (-110, 28); _ -> (36, 28) }
      in Pictures [ seg c 5 (p2 (mx, my)) end, discAt c (f2 mx) (f2 my) 7
                  , note ("lead " ++ at' leadNames k "") (f2 (mx + tx)) (f2 (my + ty)) c 15
                  , Color (colA 90 c) (Line [tip, end]) ]     -- 矢印の先から辺へおろした線（射影）

drawStrips :: World -> Double -> [Double] -> Picture
drawStrips w turn ld = Pictures (header : zipWith3 strip [0 ..] (if wAug w then [3, 4, 5] else [0, 1, 2]) [redc, cyanc, ambc])
  where
    header = note (if wAug w then "limb leads: one electrode minus the mean of two" else "I = LA - RA    II = LL - RA    III = LL - LA") 700 118 dimc 14
    strip :: Int -> Int -> RGB -> Picture
    strip k li c =
      let g = G 700 (150 + i2f k * 180) 520 135 tA tB (-1.3) 1.3
          xv = gX g (wNow w)
      in Pictures [ plotAxes g (if k == 2 then "time [s] (R peak = 0)" else "") ("lead " ++ at' leadNames li "" ++ " [mV]") [-0.2, 0, 0.2, 0.4] [-1, 0, 1]
                  , drawFn g (ecgLead li ecgWaves turn) c 2 520
                  , seg dimc 1 (xv, gy g) (xv, gy g + gh g)
                  , discAt c xv (gY g (at' ld li 0)) 9 ]

-- QRS の矢印（Q・R・S）を時間で平均した向き [度]。山の面積は a·h なので、a·h の重みでベクトルを足す
meanQrsAxis :: Double -> Double
meanQrsAxis turn = atan2 (total sin) (total cos) * 180 / pi
  where total f = sumOf [ wA v * wH v * f ((wAx v + turn) * pi / 180) | v <- ecgWaves, wName v `elem` "QRS" ]

-- 波形から求める：I 誘導と aVF 誘導の QRS の面積（上を正、下を負）から。aVF の誘導ベクトルは長さが √3/2 なので、2/√3 倍してから使う
axisFromLeads :: Double -> Double
axisFromLeads turn = atan2 (area 5 * 2 / sqrt 3) (area 0) * 180 / pi
  where area li = sumOf [ ecgLead li ecgWaves turn (i2d i / 1000) | i <- [-60 .. 60 :: Int] ]

event :: Env -> Event -> World -> IO World
event env ev w
  | Just (x, y) <- clickAt env ev = pure w { wDrag = sqrt ((x - f2 triX) ^ (2 :: Int) + (y - f2 triY) ^ (2 :: Int)) < f2 (triR * 1.1) }
  | EventKey (MouseButton LeftButton) Up _ _ <- ev = pure w { wDrag = False }
  | otherwise = case keyDown ev of
      Just KL -> pure w { wTurn = wrapDeg (wTurn w - 5) }
      Just KR -> pure w { wTurn = wrapDeg (wTurn w + 5) }
      Just (KC 'a') -> pure w { wAug = not (wAug w) }
      Just (KC ' ') -> pure w { wPaused = not (wPaused w) }
      Just (KC '0') -> pure w { wTurn = 0 }
      Just (KC 's') -> saveSvg "heart_vector_and_leads" env (draw env w) >> pure w
      _ -> pure w

-- ---------- やってみよう ----------
-- 1. 矢印をドラッグして真下（+90°）に向けよう。I 誘導の R 波はどうなる？ なぜ？
-- 2. II 誘導の R 波がいちばん高くなるのは、電気軸が何度のとき？ III 誘導では？
-- 3. A で aVR を見よう。ふつうの電気軸のとき、aVR はなぜ下向きの波になる？
-- 4. ★ ecgWaves（道具の中）の T の向き（最後の数）を 45 から −135 にすると、どの誘導の T 波が逆さになる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("アイントホーフェンの法則 I + III = II（1000 個の時刻と向きで、ずれ < 1e-12 mV）", e1 < 1e-12 && big > 0.3)
  , ("aVR + aVL + aVF = 0（同じ 1000 個で、ずれ < 1e-12 mV）", e2 < 1e-12)
  , ("長さ 1 の矢印：0° のとき I = 1、60° のとき II = 1、90° のとき I = 0", near (at' u0 0 9) 1 1e-12 && near (at' u60 1 9) 1 1e-12 && near (at' u90 0 9) 0 1e-12)
  , ("aVF の誘導ベクトルは下向きで長さ √3/2（下向きの矢印で aVF = 0.866…、右向きで 0）", near (at' u90 5 9) (sqrt 3 / 2) 1e-12 && near (at' u0 5 9) 0 1e-12)
  , ("I と aVF の波形から求めた電気軸 = 矢印を平均した向き（5 通りの向きで、差 < 0.05°）", all axisOk [-90, -20, 0, 45, 100])
  , ("矢印を 180° 回すと、6 つの誘導がすべて逆さになる", length la == 6 && and (zipWith (\a b -> near a (negate b) 1e-12) la lb) && abs (at' la 1 0) > 0.3)
  , ("II 誘導の R 波：頂点は t = 0、高さは 0.9〜1.3 mV（実際の心電図と同じくらいの大きさ）", tp == 0 && pk > 0.9 && pk < 1.3) ]
  where
    (e1, e2, big) = withSeed 2 (foldlR one (0, 0, 0) [1 .. 1000 :: Int])
    one (!a, !b, !c) _ = do
      t <- rnd
      th <- rnd
      let l = at' (leadsOf (heartVec (-0.25 + 0.7 * t) ecgWaves (360 * th - 180)))
          v i = l i 0
      pure (max a (abs (v 0 + v 2 - v 1)), max b (abs (v 3 + v 4 + v 5)), max c (abs (v 1)))
    u0 = leadsOf (1, 0)
    u60 = leadsOf (cos (pi / 3), sin (pi / 3))
    u90 = leadsOf (0, 1)
    axisOk tn = let d0 = axisFromLeads tn - meanQrsAxis tn
                    d = d0 - 360 * i2d (jsRound (d0 / 360))
                in abs d < 0.05
    la = leadsOf (heartVec 0.003 ecgWaves 30)
    lb = leadsOf (heartVec 0.003 ecgWaves 210)
    (pk, tp) = foldl' (\(p, k) i -> let v = ecgBeat ecgWaves (i2d i / 1000) in if v > p then (v, i) else (p, k)) (0, 0 :: Int) [-300 .. 500]

-- ==================================================
-- ここから下は「心臓と循環の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする。乱数は p5.js 版と同じ mulberry32 を同じ順に引く
-- ==================================================
-- ---- 色と小さな道具（心電図モニタの画面：濃い紺の地、赤 = 心臓・拍、水色 = 測った値、緑 = 波形）
type RGB = (Float, Float, Float)

bgc, ink, redc, cyanc, grnc, ambc, vioc, okc, badc, dimc, panelc, linec, faintc :: RGB
bgc = (9, 14, 26)                             -- 背景（濃い紺）
ink = (232, 236, 242)                         -- 文字（オフホワイト）
redc = (255, 98, 98)
cyanc = (120, 220, 240)
grnc = (112, 232, 152)
ambc = (255, 198, 92)
vioc = (186, 160, 255)
okc = grnc
badc = redc
dimc = (132, 148, 170)
panelc = (15, 23, 40)
linec = (44, 60, 88)
faintc = (26, 38, 60)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

clampv :: Double -> Double -> Double -> Double   -- はさむ（NaN なら a に戻す）
clampv v a b = if isNaN v then a else if v < a then a else if v > b then b else v

sumOf :: [Double] -> Double                   -- 左から順に足す
sumOf = foldl' (+) 0

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

f2 :: Double -> Float                         -- 描くときの Float（NaN は 0）
f2 v = if isFin v then realToFrac v else 0

i2f :: Int -> Float
i2f = fromIntegral

i2d :: Int -> Double
i2d = fromIntegral

jsRound :: Double -> Int                      -- 四捨五入（.5 は大きいほうへ。JavaScript の Math.round）
jsRound v = floorI (v + 0.5)

floorI, ceilI :: Double -> Int
floorI v = if isFin v then floor (clampv v (-1e15) 1e15) else 0
ceilI v = negate (floorI (negate v))

headOr, lastOr :: a -> [a] -> a               -- 先頭・最後（空なら d）
headOr d xs = case xs of { (x : _) -> x; [] -> d }
lastOr d xs = if null xs then d else last xs

at' :: [a] -> Int -> a -> a                   -- リストの i 番目（なければ d）
at' xs i d = if i < 0 then d else headOr d (drop i xs)

-- 数を書く（小数点以下 d 桁。"-0.00" は "0.00" に。マイナスは − で書き、画面では ASCII の - になる）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "−" else "") ++ fixedDigits n d
  where n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer

fixedDigits :: Integer -> Int -> String
fixedDigits n d =
  let ds = show n
      padded = replicate (d + 1 - length ds) '0' ++ ds
      (ip, fp) = splitAt (length padded - d) padded
  in if d > 0 then ip ++ "." ++ fp else ip

-- 数をいちばん短い 10 進数で書く（0.8、40 など）
jsNum :: Double -> String
jsNum v
  | not (isFin v) = "?"
  | v == 0 = "0"
  | v < 0 = '-' : jsNum (negate v)
  | otherwise =
      let (ds0, e) = floatToDigits 10 v
          ds = concatMap show ds0
          k = length ds
      in if e >= k then ds ++ replicate (e - k) '0'
         else if e > 0 then take e ds ++ "." ++ drop e ds
         else "0." ++ replicate (negate e) '0' ++ ds

precN :: Int -> Double -> String              -- 有効数字 k 桁に丸めて書く（目盛りの数）
precN k v
  | not (isFin v) || v == 0 = "0"
  | otherwise = let e = floor (logBase 10 (abs v)) + 1 :: Int
                    q = 10 ^^ (k - e) :: Rational
                in jsNum (fromRational (fromIntegral (floor (toRational v * q + 1 / 2) :: Integer) / q))

msOf :: Float -> Double                       -- 1 フレームで進める時間 [ms]（50 ms まで）
msOf dt = min 50 (realToFrac dt * 1000)

-- ---- 種つきの乱数（mulberry32。同じ種なら毎回同じ列 → 同じ信号をくり返せる）
newtype Rng = Rng Word32 deriving (Eq, Show)

rngOf :: Int -> Rng                           -- 種から始める（0 なら 1）
rngOf s = let w = fromIntegral s :: Word32 in Rng (if w == 0 then 1 else w)

-- 乱数を順に引く計算。状態 = いまの乱数の列
newtype R a = R { runR :: Rng -> (a, Rng) }
instance Functor R where
  fmap f (R g) = R (\s -> case g s of (a, !s') -> (f a, s'))
instance Applicative R where
  pure a = R (\s -> (a, s))
  R f <*> R g = R (\s -> case f s of (h, !s1) -> case g s1 of (a, !s2) -> (h a, s2))
instance Monad R where
  R g >>= k = R (\s -> case g s of (a, !s1) -> runR (k a) s1)

withSeed :: Int -> R a -> a                   -- 種 s から始めて、結果だけをとる
withSeed s m = fst (runR m (rngOf s))

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\(Rng s) ->
  let a = s + 0x6d2b79f5
      t1 = (a `xor` (a `shiftR` 15)) * (a .|. 1)
      t2 = t1 `xor` (t1 + (t1 `xor` (t1 `shiftR` 7)) * (t1 .|. 61))
      !r = fromIntegral (t2 `xor` (t2 `shiftR` 14)) / 4294967296
  in (r, Rng a))

-- 乱数を使う左たたみ込み（状態を 1 つずつ進めていく計算）
foldlR :: (b -> a -> R b) -> b -> [a] -> R b
foldlR f = go
  where go !acc [] = pure acc
        go !acc (x : xs) = f acc x >>= \a -> go a xs

-- ---- 心電図を合成する道具（心臓ベクトルの模型）
-- 心臓の電気を、正面から見た平面の 1 本の矢印 H(t) で表す。H は P・Q・R・S・T の「なめらかな山」の和。
-- 山 = 0.5·(1 + cos(π·(t − c)/h))（|t − c| < h のときだけ。c = 山の中心の時刻、h = 半分の幅）
-- 時刻 t は R 波の頂点を 0 とする秒。a = 大きさ [mV]、ax = 向き [度]（右向きが 0°、下向きが +90°）
data Wv = Wv { wName :: !Char, wC, wH, wA, wAx :: !Double } deriving (Eq, Show)

ecgWaves :: [Wv]
ecgWaves =
  [ Wv 'P' (-0.160) 0.045 0.15 50
  , Wv 'Q' (-0.030) 0.014 0.12 (-130)
  , Wv 'R' 0.000 0.022 1.10 60
  , Wv 'S' 0.030 0.016 0.25 (-110)
  , Wv 'T' 0.260 0.090 0.32 45 ]

leadNames :: [String]
leadNames = ["I", "II", "III", "aVR", "aVL", "aVF"]

hannBump :: Double -> Double -> Double -> Double
hannBump t c h = let d = (t - c) / h in if d <= -1 || d >= 1 then 0 else 0.5 * (1 + cos (pi * d))

-- 時刻 t の心臓ベクトル [mV]。turnDeg で全体を回す（電気軸を変える）
heartVec :: Double -> [Wv] -> Double -> (Double, Double)
heartVec t wv turnDeg = go 0 0 wv
  where
    go !hx !hy [] = (hx, hy)
    go !hx !hy (w : ws) =
      let b = hannBump t (wC w) (wH w)
          th = (wAx w + turnDeg) * pi / 180
      in if b == 0 then go hx hy ws else go (hx + wA w * b * cos th) (hy + wA w * b * sin th) ws

-- アイントホーフェンの三角形：右手 RA・左手 LA・左足 LL を正三角形の頂点に置く。
-- 電極の電位は「心臓ベクトル · 電極の方向」に比例。誘導は電位の差なので、I + III = II は作り方から必ず成り立つ
limbDir :: [(Double, Double)]                 -- RA, LA, LL の方向（y は下向きが正）
limbDir = [(-(sqrt 3) / 2, -0.5), (sqrt 3 / 2, -0.5), (0, 1)]

leadsOf :: (Double, Double) -> [Double]       -- → [I, II, III, aVR, aVL, aVF]（mV）
leadsOf (hx, hy) = case [ (1 / sqrt 3) * (hx * ux + hy * uy) | (ux, uy) <- limbDir ] of
  [ra, la, ll] -> [la - ra, ll - ra, ll - la, ra - (la + ll) / 2, la - (ra + ll) / 2, ll - (ra + la) / 2]
  _ -> []

-- 1 拍ぶん（t は R からの秒、li は誘導の番号）
ecgLead :: Int -> [Wv] -> Double -> Double -> Double
ecgLead li wv turnDeg t = case heartVec t wv turnDeg of
  (0, 0) -> 0
  h -> at' (leadsOf h) li 0

ecgBeat :: [Wv] -> Double -> Double           -- II 誘導の 1 拍
ecgBeat wv = ecgLead 1 wv 0

-- ---- グラフの道具：G { 左上 x y, 幅 w, 高さ h, x の範囲 x0〜x1, y の範囲 y0〜y1 }
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX, gY :: G -> Double -> Float                -- 値 → 画面の位置（枠の中にはさむ）
gX g v = gx g + f2 (clampv ((v - gx0 g) / (gx1 g - gx0 g)) 0 1) * gw g
gY g v = gy g + gh g - f2 (clampv ((v - gy0 g) / (gy1 g - gy0 g)) 0 1) * gh g

-- 枠、目盛り（xt, yt の値）、軸の名前（単位つき）
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures
  [ Color (col panelc) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Color (col faintc) (Pictures ([ Line [(gX g v, gy g + 1), (gX g v, gy g + gh g - 1)] | v <- xt ] ++ [ Line [(gx g + 1, gY g v), (gx g + gw g - 1, gY g v)] | v <- yt ]))
  , Color (col linec) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , Pictures [ sayC (precN 4 v) (gX g v) (gy g + gh g + 17) 14 (col dimc) | v <- xt ]
  , Pictures [ sayR (precN 4 v) (gx g - 5) (gY g v + 5) 14 (col dimc) | v <- yt ]
  , sayR xl (gx g + gw g) (gy g + gh g + 34) 14 (col dimc)
  , say yl (gx g) (gy g - 7) 14 (col dimc) ]

-- 折れ線（太さ w）。点が多いときは、細い線を少しずらして重ねて太く見せる（速い）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _)
    | w <= 1 -> Line pts
    | null (drop 60 pts) -> thickPath w pts
    | otherwise -> let d = min 1 (w * 0.32) in Pictures [ Translate dx dy (Line pts) | (dx, dy) <- [(-d, 0), (d, 0), (0, -d), (0, d)] ]
  _ -> Blank

drawFn :: G -> (Double -> Double) -> RGB -> Float -> Int -> Picture   -- 関数 fn(x) を n 点で描く
drawFn g fn c sw n = Color (col c) (polyline sw
  [ (gX g x, gY g y) | i <- [0 .. n], let { x = gx0 g + (gx1 g - gx0 g) * i2d i / i2d n; y = fn x }, isFin y ])

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

toP5 :: Env -> (Float, Float) -> (Float, Float)           -- gloss の座標 → p5.js の mouseX, mouseY
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

data K = KL | KR | KU | KD | KC Char | KOther deriving Eq  -- ← → ↑ ↓、文字（小文字にそろえる。スペースは KC ' '）、その他のキー

keyDown :: Event -> Maybe K                   -- キーが押されたイベントなら、そのキー
keyDown ev = case ev of
  EventKey (Char c) Down _ _ -> Just (KC (toLower c))
  EventKey (SpecialKey k) Down _ _ -> Just (case k of
    KeyLeft -> KL
    KeyRight -> KR
    KeyUp -> KU
    KeyDown -> KD
    KeySpace -> KC ' '
    _ -> KOther)
  _ -> Nothing

clickAt :: Env -> Event -> Maybe (Float, Float)           -- 左クリックされたイベントなら、その場所
clickAt env ev = case ev of
  EventKey (MouseButton LeftButton) Down _ p -> Just (toP5 env p)
  _ -> Nothing

arrowLine :: RGB -> Float -> (Float, Float) -> (Float, Float) -> Float -> Picture   -- 矢印（太さ wt、先の大きさ hs）
arrowLine c wt (x1, y1) (x2, y2) hs =
  let l = sqrt ((x2 - x1) * (x2 - x1) + (y2 - y1) * (y2 - y1))
      ux = (x2 - x1) / l
      uy = (y2 - y1) / l
  in if not (l > 0.5) then Blank else Pictures
       [ seg c wt (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
       , Color (col c) (Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)]) ]

asciiText :: String -> String                 -- 画面の文字は ASCII だけ
asciiText = concatMap f
  where f c = case c of { '−' -> "-"; '∞' -> "inf"; _ -> [c] }

-- 左下が (x, y) の文字（y は文字の下の線 = BASELINE）と、中央揃え・右揃え
say, sayC, sayR :: String -> Float -> Float -> Float -> Color -> Picture
say s x y size c = if null s then Blank else Translate x y (Scale 1 (-1) (label 0 0 size c (asciiText s)))
sayC s x y size c = say s (x - textW s size / 2) y size c
sayR s x y size c = say s (x - textW s size) y size c

textW :: String -> Float -> Float             -- 文字の幅（だいたい）
textW s size = i2f (length (asciiText s)) * size * 0.72

-- 左揃え・中央揃え・右揃えの文字（色、大きさ。14 より小さくしない）
note, noteC, noteR :: String -> Float -> Float -> RGB -> Float -> Picture
note s x y c sz = say s x y (max 14 sz) (col c)
noteC s x y c sz = sayC s x y (max 14 sz) (col c)
noteR s x y c sz = sayR s x y (max 14 sz) (col c)

notes :: Float -> Float -> Float -> RGB -> [String] -> Picture        -- 何行かの文字（行の間隔 lead）
notes x y lead c ls = Pictures [ note s x (y + lead * i2f i) c 14 | (i, s) <- zip [0 ..] ls ]

wrapText :: Float -> Float -> String -> [String]                     -- 幅 w に収まるように単語の切れ目で折り返す
wrapText w size s = go [] (words' s)
  where
    words' str = case break (== ' ') str of
      (a, []) -> [a]
      (a, rest) -> let (sp, r) = span (== ' ') rest in (a ++ sp) : words' r
    go cur [] = [cur | not (null cur)]
    go cur (t : ts) = if null cur || textW (cur ++ t) size <= w then go (cur ++ t) ts else cur : go t ts

discAt :: RGB -> Float -> Float -> Float -> Picture       -- 中心 (x, y)、直径 d の円
discAt c x y d = Color (col c) (Translate x y (disc (max 0 d / 2)))

rectTL :: Float -> Float -> Float -> Float -> Picture     -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture       -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = let p = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)] in if wt <= 1 then Line p else thickPath wt p

seg :: RGB -> Float -> (Float, Float) -> (Float, Float) -> Picture    -- 太さ wt の線分（1 以下は細い線）
seg c wt a b = Color (col c) (if wt <= 1 then Line [a, b] else thickLine wt a b)

-- 画面のまとめ：背景、左上の見出しと操作の説明、中身、左下の 1 行、右下の自己テスト
screen :: Env -> [(String, Bool)] -> String -> String -> [Picture] -> Picture
screen env tests title keys body = view env
  ( [ Color (col bgc) (rectTL 0 0 (envW env) (envH env))
    , say title 30 38 22 (col ink)
    , Pictures [ note ln 30 (62 + 19 * i2f i) dimc 14 | (i, ln) <- zip [0 ..] (wrapText (envW env - 60) 14 keys) ] ]
  ++ body
  ++ [ note "Simplified model for learning, not medical: not for diagnosis or health decisions" 30 (envH env - 14) dimc 14
     , drawSelfTest env tests ] )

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

drawSelfTest :: Env -> [(String, Bool)] -> Picture        -- 右下に小さく
drawSelfTest env rs = sayR (selfTestLine rs) (envW env - 30) (envH env - 14) 14 (col (if all snd rs then okc else badc))
