-- ============================================
-- 12 脈波の伝わる速さ ─ 心臓が血液を送り出すと、血管の壁のふくらみが波（脈波）として伝わる。血液そのものの流れ（毎秒数十 cm）よりずっと速い。
-- モーエンス–コルテベークの式：脈波の速さ c = √(E·h / (ρ·D))。E = 壁のかたさ（ヤング率）、h = 壁の厚さ、D = 管の内径、ρ = 血液の密度。
-- 管がかたいほど速い。心電図の R 波から指先の脈波の立ち上がりまでの時間（脈波到達時間）は、
-- 「心臓が血液を押し出し始めるまでの時間（前駆出期）+ 伝わる時間（脈波伝播時間 = 道のり ÷ c）」。
-- 速さを測るには、2 か所のセンサで立ち上がりの時刻の差をとる：速さ = 距離の差 ÷ 時刻の差。信号はすべてここで合成した模型
-- 操作：← → 壁のかたさ E　↑↓ 壁の厚さ h　スペース 止める　S 画面を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2, at)
import Data.Char (toLower)
import Data.List (foldl')
import qualified Data.Vector.Unboxed as U
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

rho, diam, pep, siteA, siteB, rise, fsS, slow, tMin, tMax :: Double
rho = 1060                                    -- 血液の密度 [kg/m³]
diam = 4.0                                    -- ★ 管の内径 D [mm]（腕の動脈くらい）
pep = 0.080                                   -- ★ 前駆出期 [s]（R 波から、心臓が血液を押し出し始めるまで）
siteA = 0.35                                  -- ★ センサの位置：心臓からの道のり [m]（上腕）
siteB = 0.90                                  -- ★ （指先）
rise = 0.10                                   -- 脈波が立ち上がるのにかかる時間 [s]
fsS = 1000                                    -- センサの標本化周波数 [Hz]
slow = 0.16                                   -- 時間の進む速さ（1 = 本物と同じ）
tMin = -0.10                                  -- 見せる時間の範囲 [s]（R の頂点が 0）
tMax = 0.70

data World = World
  { wE, wH'  :: !Double                       -- ★ かたさ E [MPa]、壁の厚さ h [mm]
  , wNow     :: !Double
  , wPaused  :: !Bool
  , wRecA, wRecB :: !Sig                      -- 2 つのセンサの記録
  , wTest    :: [(String, Bool)] }

world0 :: World
world0 = rebuild (World 0.6 0.4 tMin False U.empty U.empty selfTest)

rebuild :: World -> World
rebuild w = w { wRecA = sensorRecord siteA c, wRecB = sensorRecord siteB c }
  where c = mkSpeed (wE w) (wH' w) diam

main :: IO ()
main = runSketch (sketch "97-12 Pulse wave velocity" world0)
  { skBack  = col bgc
  , skStart = \_ -> printSelfTest selfTest >> (pure $! world0)
  , skStep  = \_ dt w -> pure (if wPaused w then w else let t = wNow w + slow * msOf dt / 1000 in w { wNow = if t > tMax then tMin else t })
  , skDraw  = draw
  , skEvent = event }

-- ---- 模型
mkSpeed :: Double -> Double -> Double -> Double          -- モーエンス–コルテベークの式 [m/s]（E [MPa]、h と D [mm]）
mkSpeed eMPa hmm dmm = sqrt (eMPa * 1e6 * hmm / (rho * dmm))

pulseShape :: Double -> Double                -- 脈波の形（0〜1）。tau' = 立ち上がりからの時間 [s]
pulseShape tau'
  | tau' <= 0 = 0
  | tau' < rise = let s = sin (pi * tau' / (2 * rise)) in s * s
  | otherwise = let { d = tau' - rise; q = (d - 0.16) / 0.035 } in exp (-d / 0.22) * (1 + 0.18 * exp (-(q * q)))

pulseAt :: Double -> Double -> Double -> Double          -- 位置 x [m]、時刻 t [s]（形を変えずに速さ c で進む）
pulseAt x t c = pulseShape (t - pep - x / c)

sensorRecord :: Double -> Double -> Sig       -- 位置 x のセンサの記録（tMin〜tMax、fsS Hz）
sensorRecord x c = U.generate (jsRound ((tMax - tMin) * fsS) + 1) (\i -> pulseAt x (tMin + i2d i / fsS) c)

footTime :: Sig -> Double                     -- 立ち上がりの時刻：いちばん急なところの接線が、もとの高さと交わる時刻（接線法）
footTime rec
  | slope > 0 = tMin + (i2d best - 0.5) / fsS - ((outAt rec best + outAt rec (best - 1)) / 2 - outAt rec 0) / slope
  | otherwise = 0 / 0
  where
    slopeAt i = (outAt rec i - outAt rec (i - 1)) * fsS
    best = argMaxOn slopeAt 1 (U.length rec - 1)
    slope = slopeAt best

measuredSpeed :: Double -> Double
measuredSpeed c = (siteB - siteA) / (footTime (sensorRecord siteB c) - footTime (sensorRecord siteA c))

draw :: Env -> World -> Picture
draw env w = screen env (wTest w) "Pulse wave velocity: the stiffer the tube, the faster the pulse"
  "<- -> wall stiffness E   up/down wall thickness h   space pause/run   S save (SVG)"
  [ -- 上：心電図
    plotAxes ga "" "ECG (lead II, model) [mV]" ticks [0, 1]
  , drawFn ga (ecgBeat ecgWaves) grnc 2 800
  , seg grnc 1 (gX ga 0, gy ga) (gX ga 0, gy ga + gh ga)
  , note "R" (gX ga 0 + 6) (gy ga + 16) grnc 14
  -- 中：管（左 = 心臓、右 = 指先）
  , Color (colA 60 redc) (Pictures [ Polygon [(xa, yc - ra), (xb, yc - rb), (xb, yc + rb), (xa, yc + ra)] | ((xa, ra), (xb, rb)) <- zip tube (drop 1 tube) ])
  , Color (col redc) (Pictures [ polyline 3 [ (x, yc + s * r) | (x, r) <- tube ] | s <- [-1, 1] ])
  , discAt redc (xL - 22) yc 40
  , noteC "heart" (xL - 22) (yc + 44) redc 14
  , sensor siteA ambc "upper arm" 0
  , sensor siteB cyanc "fingertip" 70
  , note ("the bulge of the wall runs right at " ++ fmtN c 1 ++ " m/s (drawn much too large)") xL (yc + 72) dimc 14
  -- 下：2 つのセンサの記録
  , plotAxes gb "time [s] (peak of R = 0)" "sensor records (size of the pulse wave, maximum = 1)" ticks [0, 0.5, 1]
  , drawCurve gb (wRecA w) ambc 2 timeOf
  , drawCurve gb (wRecB w) cyanc 2 timeOf
  , Pictures [ Pictures [seg cl 1 (x, gy gb + 20) (x, gy gb + gh gb), discAt cl x (gY gb 0) 8] | (f, cl) <- [(fA, ambc), (fB, cyanc)], let x = gX gb f ]
  , dimBar vioc (gX gb 0) xp yb
  , dimBar cyanc xp xe yb
  , noteC "PEP" ((gX gb 0 + xp) / 2) (yb - 10) vioc 14
  , noteC ("travel " ++ fmtN (ptt * 1000) 0 ++ " ms") (max ((xp + xe) / 2) (xp + 68)) (yb - 10) cyanc 14
  , Pictures [ seg dimc 1 (gX g (wNow w), gy g) (gX g (wNow w), gy g + gh g) | g <- [ga, gb] ]
  -- 右：数値
  , panelBox px0 (py - 24) 340 330
  , item 0 0 "stiffness E" (fmtN (wE w) 1 ++ " MPa") ink 20
  , item 160 0 "thickness h / D" (fmtN (wH' w) 1 ++ " / " ++ fmtN diam 1 ++ " mm") ink 16
  , item 0 64 "formula c = sqrt(E h / (rho D))" (fmtN c 2 ++ " m/s") redc 24
  , item 0 128 "speed from the two sensors" (fmtN ((siteB - siteA) * 100) 0 ++ " cm / " ++ fmtN ((fB - fA) * 1000) 1 ++ " ms = " ++ fmtN ((siteB - siteA) / (fB - fA)) 2 ++ " m/s") cyanc 15
  , item 0 192 "travel time to the finger" (fmtN (ptt * 1000) 0 ++ " ms  (0.90 m / c)") ink 18
  , item 0 256 "R wave to finger: PEP + travel" (fmtN (pep * 1000) 0 ++ " + " ++ fmtN (ptt * 1000) 0 ++ " = " ++ fmtN ((pep + ptt) * 1000) 0 ++ " ms") ink 18
  -- 速さとかたさのグラフ
  , plotAxes gc "E [MPa]" "speed c [m/s]" [0, 1, 2, 3] [0, 10, 20]
  , drawFn gc (\e -> mkSpeed e (wH' w) diam) redc 2 120
  , discAt ink (gX gc (wE w)) (gY gc c) 10
  , note "E x 4 gives speed x 2 (sqrt)" 950 716 dimc 14
  , note "PEP = pre-ejection period. The formula assumes a thin elastic tube, no viscosity." 70 724 dimc 14
  , note "The tangent foot is late by the same time at both sensors: it cancels." 70 744 dimc 14 ]
  where
    c = mkSpeed (wE w) (wH' w) diam
    ptt = siteB / c
    ticks = [0, 0.1 .. 0.7]
    timeOf i = tMin + i2d i / fsS
    (fA, fB) = (footTime (wRecA w), footTime (wRecB w))
    ga = G 70 140 800 110 tMin tMax (-0.4) 1.3
    gb = G 70 470 800 190 tMin tMax (-0.5) 1.15
    gc = G 950 520 290 140 0 3 0 20
    xL = 110
    yc = 345
    lenX = 720
    tube = [ (xL + 4 * i2f i, 16 + 14 * f2 (pulseAt (i2d i / 180 * siteB) (wNow w) c)) | i <- [0 .. 180 :: Int] ]
    sensor m cl nm back = let x = xL + lenX * f2 (m / siteB) in Pictures [seg cl 2 (x, yc - 44) (x, yc + 44), noteC (nm ++ " (" ++ fmtN m 2 ++ " m)") (x - back) (yc - 52) cl 14]
    yb = gy gb + gh gb - 12
    xp = gX gb pep
    xe = gX gb (pep + ptt)
    px0 = 910
    py = 150
    item dx dy s v cl sz = Pictures [note s (px0 + 14 + dx) (py + 2 + dy) dimc 14, note v (px0 + 14 + dx) (py + 28 + dy) cl sz]

event :: Env -> Event -> World -> IO World
event env ev w = case keyDown ev of
  Just KL -> pure $! rebuild w { wE = clampv (toFixedD (wE w - 0.1) 1) 0.2 3 }
  Just KR -> pure $! rebuild w { wE = clampv (toFixedD (wE w + 0.1) 1) 0.2 3 }
  Just KU -> pure $! rebuild w { wH' = clampv (toFixedD (wH' w + 0.1) 1) 0.2 1 }
  Just KD -> pure $! rebuild w { wH' = clampv (toFixedD (wH' w - 0.1) 1) 0.2 1 }
  Just (KC ' ') -> pure w { wPaused = not (wPaused w) }
  Just (KC 's') -> saveSvg "pulse_wave_velocity" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. → でかたさ E を 0.6 から 2.4 MPa（4 倍）にしよう。速さと伝播時間は、それぞれ何倍になった？
-- 2. E を変えても変わらない時間はどれ？ R 波からの時間だけを見て「管のかたさ」を知ろうとすると、何がじゃまになる？
-- 3. ↑ で壁を厚くすると速さはどうなる？ 式のどの文字が変わった？
-- 4. ★ siteA（上腕のセンサ）を 0.35 から 0.60 m にすると、測った速さは変わる？ 時刻の差は？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("式の値：E = 0.6 MPa、h/D = 0.1 で c = √(60000 / 1060) = 7.52 m/s（手計算）", near c0 (sqrt (60000 / 1060)) 1e-12 && near c0 7.52 0.01)
  , ("E を 4 倍にすると速さはちょうど 2 倍、壁の厚さを 2 倍にすると √2 倍", near (speed 2.4 / c0) 2 1e-12 && near (mkSpeed 0.6 0.8 4 / c0) (sqrt 2) 1e-12)
  , ("2 つのセンサの時刻の差から測った速さ = 式の速さ（4 通りのかたさで、ずれ 1% 以内。最大 " ++ fmtN (maxL errs * 100) 2 ++ "%）", all (< 0.01) errs)
  , ("接線法の立ち上がりの時刻は、本当の始まりよりいつも同じだけ遅い（" ++ fmtN (b0 * 1000) 1 ++ " ms、ばらつき 1 ms 以内、30 ms 未満）", all (\b -> b > 0 && b < 0.03 && abs (b - b0) < 0.001) bias)
  , ("かたいほど脈波到達時間は短いが、前駆出期（80 ms）より短くはならない", and (zipWith (>) pats (drop 1 pats)) && all (> pep) pats)
  , ("脈波は形を変えずに進む：0.9 m 先では、ちょうど 0.9/c 秒おくれた同じ値", near (pulseAt 0.9 0.3 c0) before 1e-12 && before > 0.1)
  , ("R 波より前と、前駆出期のあいだは、心臓の出口でも脈波は 0", pulseAt 0 (-0.05) c0 == 0 && pulseAt 0 (pep - 0.001) c0 == 0 && pulseAt 0 (pep + 0.05) c0 > 0.3) ]
  where
    speed e = mkSpeed e 0.4 4
    c0 = speed 0.6
    errs = [ abs (measuredSpeed (speed e) / speed e - 1) | e <- [0.3, 0.6, 1.2, 2.4] ]
    bias = [ footTime (sensorRecord siteB (speed e)) - (pep + siteB / speed e) | e <- [0.3, 0.6, 2.4] ]
    b0 = headOr 0 bias
    pats = [ pep + siteB / speed e | e <- [0.3, 0.6, 1.2, 2.4] ]
    before = pulseAt 0 (0.3 - 0.9 / c0) c0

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

type Sig = U.Vector Double                    -- 信号（数の列）

clampv :: Double -> Double -> Double -> Double   -- はさむ（NaN なら a に戻す）
clampv v a b = if isNaN v then a else if v < a then a else if v > b then b else v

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

outAt :: Sig -> Int -> Double                 -- 信号の i 番目（なければ 0）
outAt v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

maxL, minL :: [Double] -> Double              -- 最大・最小（空なら −∞・+∞）
maxL = foldl' max (-1 / 0)
minL = foldl' min (1 / 0)

-- 小数点以下 d 桁に丸めた数（JavaScript の +v.toFixed(d)）。キーで足し引きする値がずれていかないように
toFixedD :: Double -> Int -> Double
toFixedD v d = fromRational (fromIntegral n / 10 ^ d) * (if v < 0 then -1 else 1)
  where n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer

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

-- ---- QRS を見つける道具（パン–トンプキンス法の考え方：帯域通過 → 微分 → 2 乗 → 移動積分 → 自動で変わるしきい値）
argMaxOn :: (Int -> Double) -> Int -> Int -> Int      -- a〜b の番号で f がいちばん大きいところ（同点なら小さい番号）
argMaxOn f a b = foldl' (\k i -> if f i > f k then i else k) a [a .. b]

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

-- 信号 arr の i 番目を x = xOf i に描く。枠の外の x は描かない
drawCurve :: G -> Sig -> RGB -> Float -> (Int -> Double) -> Picture
drawCurve g arr c sw xOf = Color (col c) (polyline sw
  [ (gX g x, gY g v) | i <- [0 .. U.length arr - 1], let { v = U.unsafeIndex arr i; x = xOf i }, isFin v, x >= gx0 g, x <= gx1 g ])

drawFn :: G -> (Double -> Double) -> RGB -> Float -> Int -> Picture   -- 関数 fn(x) を n 点で描く
drawFn g fn c sw n = Color (col c) (polyline sw
  [ (gX g x, gY g y) | i <- [0 .. n], let { x = gx0 g + (gx1 g - gx0 g) * i2d i / i2d n; y = fn x }, isFin y ])

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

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

dimBar :: RGB -> Float -> Float -> Float -> Picture       -- 区間の印（xa〜xb、高さ y。両はしに短い縦線）
dimBar c xa xb y = Pictures [ seg c 2 (xa, y) (xb, y), seg c 2 (xa, y - 5) (xa, y + 5), seg c 2 (xb, y - 5) (xb, y + 5) ]

panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Pictures [Color (col panelc) (rectTL x y w h), Color (col linec) (frameTL 1 x y w h)]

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
