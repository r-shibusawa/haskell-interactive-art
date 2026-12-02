-- ============================================
-- 71-06 モータの限界 ─ 直流モータ + ギアで、腕の先のおもりを持ち上げる
-- 電流 i = (V − k_e ω) / R、トルク τ = k_t i → 「トルク–速度の直線」：止まっているとき最大のトルク、トルク 0 のとき最大の速さ
-- 電圧には上限（電池）、電流には上限（ドライバ）がある。命令をいくら大きくしても、出せないトルクは出ない。ギア比 N で速さと力が入れかわる
-- 操作：← → ギア比 / ↑↓ おもりの重さ / A 目標を自動で動かす / マウスの左右 目標の角度 / R やり直し
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortBy)
import qualified Data.Sequence as Seq
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

kT, kE, res :: Double
kT = 0.02                                     -- ★ トルク定数（N·m/A）
kE = 0.02                                     -- ★ 逆起電力定数（V·s/rad）
res = 1.0                                     -- ★ 巻線の抵抗（Ω）

vMax, iMax :: Double
vMax = 12                                     -- ★ 電池の電圧の上限（V）
iMax = 5                                      -- ★ ドライバの電流の上限（A）

jM, armR, armM, grav :: Double
jM = 1e-5                                     -- モータの慣性
armR = 0.2                                    -- 腕の長さ（m）
armM = 0.2                                    -- 腕の質量（kg）
grav = 9.81

gears :: [Double]
gears = [1, 3, 10, 30, 100]

dt :: Double
dt = 0.0005                                   -- 物理の 1 歩（秒）。コイルのインダクタンスは小さいので省いた

data Arm = Arm { aPhi, aW :: !Double }        -- 腕の角度と角速度（出力軸）

-- いまの電圧・電流・トルク
data Applied = Applied { apV, apVCmd, apI, apTau :: !Double }

data World = World
  { wGearIx :: !Int
  , wLoadKg :: !Double
  , wAutoT  :: !Bool
  , wArm    :: !Arm
  , wTarget :: !Double
  , wApp    :: !Applied
  , wHist   :: Seq.Seq (Double, Double)       -- (目標, 実際)
  , wFrame  :: !Int
  , wTest   :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "71-06 Motor limits" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \env _ w -> pure (step env w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = restart (World 3 1.0 True (Arm 0 0) 0 (Applied 0 0 0 0) Seq.empty 0 [])

restart :: World -> World
restart w = w { wArm = Arm (-1.2) 0, wHist = Seq.empty }

-- ★ モータの式：電圧 V と回転の速さ ω（モータの軸）から (電流, トルク)。電流は ±iMax で頭打ち
motorOut :: Double -> Double -> (Double, Double)
motorOut v om = let i = clampv ((v - kE * om) / res) (-iMax) iMax in (i, kT * i)

stallTorque :: Double -> Double               -- 止まっている（ω = 0）ときのトルク
stallTorque v = min ((kT * v) / res) (kT * iMax)

noLoadSpeed :: Double -> Double               -- トルク 0 のときの速さ
noLoadSpeed v = v / kE

loadTorque :: Double -> Double -> Double      -- 腕とおもりの重さによる（出力軸の）トルク
loadTorque phi kg = (kg * armR + armM * armR * 0.5) * grav * cos phi

armInertia :: Double -> Double
armInertia kg = kg * armR * armR + (armM * armR * armR) / 3

-- ★ 1 歩：命令の電圧（PD）→ 電池で頭打ち → モータ → ギア（トルク × N、速さ ÷ N）→ 腕
armStep :: Arm -> Double -> Double -> Double -> (Arm, Applied)
armStep (Arm phi w) tgt n kg =
  let vCmd = 60 * (tgt - phi) - 4 * w * n * 0.05
      v = clampv vCmd (-vMax) vMax
      om = w * n
      (i, tau) = motorOut v om
      j = armInertia kg + jM * n * n
      acc = (n * tau - loadTorque phi kg - 0.002 * w) / j
      w1 = w + acc * dt
      phi1 = phi + w1 * dt
      a' | phi1 < -1.57 = Arm (-1.57) (max 0 w1)   -- 腕のストッパ
         | phi1 > 1.57 = Arm 1.57 (min 0 w1)
         | otherwise = Arm phi1 w1
  in (a', Applied v vCmd i tau)

step :: Env -> World -> World
step env w =
  let fc = wFrame w + 1
      n = at' gears (wGearIx w) 30
      (mx, _) = mouseP env
      tgt = if wAutoT w then 0.9 * sin (i2d fc * 0.012) else clampv (realToFrac (-1.4 + 2.8 * mx / envW env)) (-1.4) 1.4
      (arm, app) = iterate (\(a, _) -> armStep a tgt n (wLoadKg w)) (wArm w, wApp w) !! 33
      h = wHist w Seq.|> (tgt, aPhi arm)
  in arm `seq` app `seq` w { wFrame = fc, wTarget = tgt, wArm = arm, wApp = app, wHist = if Seq.length h > 360 then Seq.drop 1 h else h }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Motor limits: a command cannot produce torque the motor does not have"
      ("Left/Right gear ratio N = " ++ jsNum n ++ "   Up/Down weight " ++ fmtN (wLoadKg w) 1 ++ " kg   A move the target automatically " ++ (if wAutoT w then "ON" else "OFF (mouse x sets the target)") ++ "   R restart")
  -- ---- 腕とおもり
  , Color (col linec) (polyline 2 [ (cx + bl * cos t, cy + bl * sin t) | k <- [0 .. 48 :: Int], let t = -pi / 2 + pi * i2f k / 48 ])
  , Color (colA 150 teal) (dashed 3 (cx, cy) (cx + cos (f2 (wTarget w)) * bl, cy - sin (f2 (wTarget w)) * bl))
  , Color (col ink) (lineW 10 (cx, cy) (tx, ty))
  , Color (col orng) (rectTL (tx - wsz / 2) ty wsz wsz)
  , Color (col steel) (circleAt cx cy 44), sayM ("x" ++ jsNum n) cx cy 14 white
  , Pictures [ Pictures [ note a 40 (ry + i2f i * 24) dimc 14, note b 300 (ry + i2f i * 24) c 14 ] | (i, (a, b, c)) <- zip [0 :: Int ..] rows ]
  , note "dashed = target angle, black = the real arm" 40 (ry + 126) dimc 14
  -- ---- トルク–速度の図（出力軸）
  , plotAxes g "output shaft speed w/N (rad/s)" "output shaft torque N.tau (N.m)" (map r2 [0, sMax / 2, sMax]) (map r2 [0, tMax / 2, tMax])
  , Color (col panelc) (Polygon ((gX g 0, gY g 0) : [ (gX g sp, gY g (min (tMax * (1 - sp / sMax)) (n * kT * iMax))) | k <- [0 .. 40 :: Int], let sp = sMax * i2d k / 40 ]))
  , Color (col steel) (lineW 2 (gX g 0, gY g tMax) (gX g sMax, gY g 0))
  , Color (col crim) (dashed 2 (gX g 0, gY g (n * kT * iMax)) (gX g sMax, gY g (n * kT * iMax)))
  , Color (col orng) (lineW 1.5 (gX g (gx0 g), gY g lt) (gX g (gx1 g), gY g lt))
  , Color (col ink) (circleAt (gX g (aW (wArm w))) (gY g (n * apTau app)) 14)
  , legend (px + pw - 300) (gy g + 16) [(steel, "12 V limit (torque-speed line)"), (crim, "current limit " ++ jsNum iMax ++ " A"), (orng, "torque to hold the weight level"), (ink, "operating point now")]
  , note ("Stall torque " ++ fmtN (n * stallTorque vMax) 2 ++ " N.m (current-limited), no-load speed " ++ fmtN sMax 1 ++ " rad/s") px (gy g + gh g + 52) ink 14
  , note "Gray = what it can do. Power tau*w is largest at half the no-load speed" px (gy g + gh g + 72) dimc 14
  -- ---- 目標と実際
  , plotAxes g2 "time (last 6 s)" "arm angle (rad): thin = target, black = real" [] [-1.5, 0, 1.5]
  , drawCurve g2 (map fst hl) teal 1.5, drawCurve g2 (map snd hl) ink 2.5
  , drawSelfTest env (wTest w) ]
  where
    n = at' gears (wGearIx w) 30
    app = wApp w
    cx = envW env * 0.2
    cy = envH env * 0.45
    bl = min 200 (envH env * 0.28)
    phi = f2 (aPhi (wArm w))
    tx = cx + cos phi * bl
    ty = cy - sin phi * bl
    wsz = 16 + 10 * sqrt (f2 (wLoadKg w))
    sat = abs (apVCmd app) > vMax
    isat = abs (apI app) >= iMax - 1e-9
    ltH = loadTorque 0 (wLoadKg w)
    rows = [ ("commanded voltage", fmtN (apVCmd app) 1 ++ " V", ink)
           , ("real voltage (cap +-" ++ jsNum vMax ++ " V)", fmtN (apV app) 1 ++ " V" ++ (if sat then "  <- voltage limit" else ""), if sat then crim else ink)
           , ("current (cap +-" ++ jsNum iMax ++ " A)", fmtN (apI app) 2 ++ " A" ++ (if isat then "  <- current limit" else ""), if isat then crim else ink)
           , ("output torque N.tau", fmtN (n * apTau app) 2 ++ " N.m", ink)
           , ("torque to hold level", fmtN ltH 2 ++ " N.m", if ltH > n * stallTorque vMax then crim else ink) ]
    ry = cy + bl + 34                         -- 腕の円の下（p5.js 版より少し下げて重ならないように）
    px = envW env * 0.45
    pw = envW env - px - 50
    sMax = noLoadSpeed vMax / n
    tMax = (kT * vMax * n) / res
    r2 v = read (toFixed v 2) :: Double
    g = G px 110 pw (envH env * 0.38) (-sMax * 0.2) (sMax * 1.1) (-tMax * 0.15) (tMax * 1.1)
    lt = loadTorque 0 (wLoadKg w)
    g2 = G px (gy g + gh g + 110) pw (envH env - gy g - gh g - 180) 0 360 (-1.6) 1.6
    hl = foldr (:) [] (wHist w)

-- 点線（6 px 描いて 6 px あける）
dashed :: Float -> (Float, Float) -> (Float, Float) -> Picture
dashed sw (x1, y1) (x2, y2) =
  let l = hyp (x2 - x1) (y2 - y1)
      k = floor (l / 12) :: Int
      pt t = (x1 + (x2 - x1) * t, y1 + (y2 - y1) * t)
  in if l <= 0 then Blank
     else Pictures [ lineW sw (pt (i2f j * 12 / l)) (pt (min 1 ((i2f j * 12 + 6) / l))) | j <- [0 .. k] ]

event :: Env -> Event -> World -> IO World
event _ ev w = pure $ case ev of
  EventKey (SpecialKey KeyRight) Down _ _ -> w { wGearIx = min (length gears - 1) (wGearIx w + 1) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> w { wGearIx = max 0 (wGearIx w - 1) }
  EventKey (SpecialKey KeyUp) Down _ _ -> w { wLoadKg = min 5 (i2d (jsRound ((wLoadKg w + 0.5) * 10)) / 10) }
  EventKey (SpecialKey KeyDown) Down _ _ -> w { wLoadKg = max 0 (i2d (jsRound ((wLoadKg w - 0.5) * 10)) / 10) }
  EventKey (Char c) Down _ _
    | c == 'a' || c == 'A' -> w { wAutoT = not (wAutoT w) }
    | c == 'r' || c == 'R' -> restart w
  _ -> w

-- ---------- やってみよう ----------
-- 1. ギア比 30 でおもりを 2 kg にすると、腕は水平まで上がる？ 必要なトルクと、出せるトルクをくらべよう
-- 2. ギア比を 100 にすると持ち上がる。そのかわり何が遅くなった？ 1 では？
-- 3. iMax を 20 にすると止まっているときのトルクはどう変わる？（モータは熱くなる → 実物では電流を制限する）
-- 4. armStep の命令の電圧の係数（60）を 600 にしても、速さは変わらない。なぜ？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("止まっているときのトルク = k_t V / R（電流の限界にかからない 3 V で " ++ fmtN (kT * 3 / res) 3 ++ " N·m）", near (snd (motorOut 3 0)) ((kT * 3) / res) 1e-15 && near (stallTorque 3) ((kT * 3) / res) 1e-15)
  , ("12 V では電流が " ++ jsNum iMax ++ " A で頭打ち → 止まっているときのトルクは k_t·IMAX = " ++ fmtN (kT * iMax) 2 ++ " N·m", near (snd (motorOut 12 0)) (kT * iMax) 1e-15 && near (stallTorque 12) (kT * iMax) 1e-15)
  , ("負荷なしで 6 V をかけると、速さは V / k_e = " ++ jsNum (noLoadSpeed 6) ++ " rad/s に落ち着く（相対誤差 < 1e-6）", abs (om - noLoadSpeed 6) / noLoadSpeed 6 < 1e-6)
  , ("仕事率 τω がいちばん大きいのは、空回りの速さのちょうど半分", near bestW (noLoadSpeed 3 / 2) 1e-9)
  , ("ギア比 N：出力のトルクは N 倍、速さは 1/N（仕事率は同じ）", near (gn * snd m * (50 / gn)) (snd m * 50) 1e-12)
  , ("命令の電圧をどんなに大きくしても、実際の電圧は " ++ jsNum vMax ++ " V で頭打ち", apV r2 == vMax && apVCmd r2 > vMax && apV r1 <= vMax)
  , ("2.5 kg のおもり：ギア比 30 では水平を保てず下がり、100 なら保てる", 30 * kT * iMax < loadTorque 0 2.5 && aPhi b30 < -0.5 && abs (aPhi b100) < 0.1) ]
  where
    om = foldl' (\o _ -> o + (snd (motorOut 6 o) / jM) * dt) 0 [1 .. 40000 :: Int]
    (_, bestW) = foldl' (\(best, bw) k -> let sp = (noLoadSpeed 3 * i2d k) / 1000
                                              p = snd (motorOut 3 sp) * sp
                                          in if p > best then (p, sp) else (best, bw)) (0, 0) [0 .. 1000]
    m = motorOut 4 50
    gn = 30
    r1 = snd (armStep (Arm 0 0) 0.5 30 1)
    r2 = snd (armStep (Arm 0 0) (0.5 + 100) 30 1)
    run gr = foldl' (\a _ -> fst (armStep a 0 gr 2.5)) (Arm 0 0) [1 .. 12000 :: Int]
    b30 = run 30
    b100 = run 100

-- ==================================================
-- ここから下は「フィジカル AI の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（工房の朝：明るい灰色の作業台、信号のオレンジ = 行動・命令、鋼の青 = 知覚・センサ）
type RGB = (Float, Float, Float)

bgc, ink, orng, steel, teal, plum, gold, crim, dimc, panelc, linec, okc :: RGB
bgc = (236, 233, 227)                         -- 背景（あたたかい明るい灰色）
ink = (34, 36, 42)                            -- 文字（濃い墨色）
orng = (226, 100, 28)                         -- 信号のオレンジ（行動・命令）
steel = (44, 98, 150)                         -- 鋼の青（知覚・センサ）
teal = (20, 130, 112)
plum = (132, 72, 156)
gold = (184, 134, 10)
crim = (200, 50, 60)
dimc = (112, 108, 102)
panelc = (224, 220, 212)
linec = (184, 178, 168)
okc = (34, 136, 70)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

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

-- 角度を −π〜π に（p5.js 版の wrapPi と同じ計算）
wrapPi :: Double -> Double
wrapPi a = let m = jsMod (a + pi) (2 * pi)
               m' = if m < 0 then m + 2 * pi else m
           in m' - pi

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

zip4' :: [a] -> [b] -> [c] -> [d] -> [(a, b, c, d)]
zip4' (a : as) (b : bs) (c : cs) (d : ds) = (a, b, c, d) : zip4' as bs cs ds
zip4' _ _ _ _ = []

zipWith4' :: (a -> b -> c -> d -> e) -> [a] -> [b] -> [c] -> [d] -> [e]
zipWith4' f as bs cs ds = [ f a b c d | (a, b, c, d) <- zip4' as bs cs ds ]

forceL :: [Double] -> [Double]
forceL xs = foldl' (flip seq) () xs `seq` xs

-- 最初にいちばん大きい値の番号（同点なら小さい番号）
argMax :: [Double] -> Int
argMax xs = fst (foldl' (\(bi, bv) (i, v) -> if v > bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))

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

rndInt :: Int -> Int -> R Int                 -- a〜b の整数
rndInt a b = do u <- rnd; pure (a + floor (u * i2d (b - a + 1)))

-- 標準正規分布（ボックス-ミュラー、u = 1 − rnd() なので log(0) にならない）
randn :: R Double
randn = do
  u0 <- rnd
  v <- rnd
  let u = 1 - u0
  pure (sqrt (-2 * log u) * cos (2 * pi * v))

-- 確率 p !! i で i を返す（rnd() を 1 回だけ引く）
sampleFrom :: [Double] -> R Int
sampleFrom p = do
  u0 <- rnd
  let u = u0 * sumOf p
      go _ _ [] = length p - 1
      go i c (v : vs) = let c' = c + v in if u < c' then i else go (i + 1) c' vs
  pure (go 0 0 p)

-- n 回くり返して結果を順に集める（1 回ずつ状態を進める）
replicateR :: Int -> R a -> R [a]
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

-- 乱数を使う左たたみ込み（JavaScript の for で状態を書きかえていく計算）
foldlR :: (b -> a -> R b) -> b -> [a] -> R b
foldlR f = go
  where go !acc [] = pure acc
        go !acc (x : xs) = f acc x >>= \a -> go a xs

-- ---- グラフの道具：G { 左上 x y, 幅 w, 高さ h, x の範囲 x0〜x1, y の範囲 y0〜y1 }
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX :: G -> Double -> Float
gX g v = gx g + f2 (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g

gY :: G -> Double -> Float
gY g v = gy g + gh g - f2 (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

-- 枠と目盛り（目盛りの数は有効数字 4 桁）、x 軸と y 軸の名前
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures
  [ Color (col linec) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , Pictures [ sayT (precN 4 v) (gX g v) (gy g + gh g + 4) 14 (col dimc) True | v <- xt ]
  , Pictures [ sayRM (precN 4 v) (gx g - 5) (gY g v) 14 (col dimc) | v <- yt ]
  , sayR xl (gx g + gw g) (gy g + gh g + 34) 14 (col ink)
  , say yl (gx g) (gy g - 8) 14 (col ink) ]

-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> thickPath w pts
  _ -> Blank

-- arr !! i を x = i に。長いときは間引いて 600 点まで
drawCurve :: G -> [Double] -> RGB -> Float -> Picture
drawCurve g arr c sw = drawCurveX g arr c sw i2d

-- arr !! i を x = xOf i に
drawCurveX :: G -> [Double] -> RGB -> Float -> (Int -> Double) -> Picture
drawCurveX g arr c sw xOf =
  let n = length arr
      stride = max 1 ((n + 599) `div` 600)
      pts = [ (gX g (xOf i), gY g v) | (i, v) <- zip [0 ..] arr, i `mod` stride == 0, isFin v ]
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

hyp :: Float -> Float -> Float
hyp a b = sqrt (a * a + b * b)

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
          'ω' -> "w"; 'τ' -> "tau"; 'Δ' -> "d"; '°' -> " deg"; '²' -> "^2"; 'μ' -> "mu"; '±' -> "+-"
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

-- 幅 w に収まるように単語の切れ目で折り返す（単語の間の空白の数はそのまま）
wrapText :: Float -> Float -> String -> [String]
wrapText w size s = concatMap wrapLine (lines s)
  where
    wrapLine ln = go "" (toks (dropWhile (== ' ') ln))
    -- (単語, うしろの空白)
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

-- 太さ wt の線分
lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture
lineW = thickLine

-- 点 (x, y) が長方形 (bx, by, bw, bh) の中か（左上を含み、右下を含まない）
inBox :: (Float, Float) -> (Float, Float, Float, Float) -> Bool
inBox (mx, my) (bx, by, bw, bh) = mx >= bx && mx < bx + bw && my >= by && my < by + bh

-- パネル（p5.js 版の角の丸い長方形）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Color (col panelc) (rectTL x y w h)

-- 左上の見出しと操作の説明（説明は幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (say t 30 38 22 (col ink) : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])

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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col okc else col crim)
