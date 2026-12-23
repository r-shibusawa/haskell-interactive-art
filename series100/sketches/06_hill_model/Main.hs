-- ============================================
-- 06 ヒルの筋モデル ─ 筋を 3 つの部品で表す。CE（収縮要素：05 の力–長さ・力–速度で力を出す）、SE（直列の弾性：腱）、PE（並列の弾性）。
-- 力のつり合い：腱の力 F_SE = CE の力 + PE の力。CE の力から「縮む速さ」を逆算して、CE の長さを時間で積分する（RK4、dt = 0.2 ms）。
-- ①等尺性：両端を固定。筋全体の長さは変わらないのに、中では CE が縮んで腱が伸びる。
-- ②等張性：力がおもりの重さに届くと持ち上がり始め、あとは力が一定のまま縮む（おもりの慣性は無視できる軽いてこ、とする）
-- 1 等尺性　2 等張性　← → 長さ（1）／おもり（2）　↑ ↓ 活動の強さ　スペース はじめから　P 止める　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import qualified Data.Vector as V
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

fm06, lo06, ls06, vm06, e006, tau06, dt06, tOn06, tOff06, tEnd06 :: Double
fm06 = 1000                                   -- ★ 最大の力 [N]
lo06 = 0.10                                   -- ★ CE の最適長 [m]
ls06 = 0.10                                   -- ★ 腱の自然長 [m]
vm06 = 0.8                                    -- ★ 最大の短縮速度 [m/s]
e006 = 0.04                                   -- ★ 最大の力のときの腱の伸び（4 %）。小さいほど硬い腱
tau06 = 0.040                                 -- 活動の立ち上がりの時定数 [s]
dt06 = 0.0002                                 -- 積分のきざみ [s]
tOn06 = 0.05                                  -- 指令の始まり、終わり、記録の終わり [s]
tOff06 = 0.80
tEnd06 = 1.4

data Mode = Isometric | Isotonic deriving Eq  -- 等尺性、等張性

-- 1 ms ごとの記録：時刻、活動 a、CE の長さ（最適長 = 1）、全体の長さ [m]、腱の力 [N]、おもりが持ち上がっているか
data Snap = Snap { sT, sA, sL, sLen, sF :: !Double, sLift :: !Bool }

data World = World { wMode :: !Mode, wLen, wLoad, wAct :: !Double, wRec :: !(V.Vector Snap), wTop, wUp, wT :: !Double, wPaused :: !Bool }

world0 :: World
world0 = rebuild06 (World Isometric 0.200 400 1 V.empty 0 0 0 False)

main :: IO ()
main = runSketch (sketch "100-06 Hill muscle model" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> (pure $! world0)
  , skStep  = \_ dt w -> let t = wT w + min 0.05 (realToFrac dt) * 0.35 in pure (if wPaused w then w else w { wT = if t > tEnd06 + 0.15 then 0 else t })
  , skDraw  = draw
  , skEvent = event }

fSE, lSE :: Double -> Double
fSE ls = let e = (ls / ls06 - 1) / e006 in if e <= 0 then 0 else fm06 * e * e          -- 腱の力 [N]（伸びの 2 乗。4 % 伸びて fm06）
lSE f = ls06 * (1 + e006 * sqrt (max 0 f / fm06))                                      -- その逆：力 → 腱の長さ [m]

ceRate :: Double -> Double -> Double -> Double   -- CE の長さ（最適長 = 1）の変わる速さ [1/s]
ceRate l a f = negate (fVinv hillK ((f / fm06 - fP l) / ac)) * vm06 / lo06
  where ac = max a 0.02 * fL l

restLen06 :: Double -> Double                 -- 活動 0 のときのつり合い（PE の力 = 腱の力）。二分法
restLen06 len = min b (if max 0.3 slack > 1 then b else slack)
  where
    slack = (len - ls06) / lo06
    b = go (0 :: Int) 0.3 2
    go k lo hi | k >= 60 = hi
               | fP m * fm06 > fSE (len - m * lo06) = go (k + 1) lo m
               | otherwise = go (k + 1) m hi
      where m = (lo + hi) / 2

-- 筋を動かす：全体の長さ len（等張性では台の位置）、おもり wgt、指令 u、時間 tEnd、hold = 指令を切らない
runHill :: Mode -> Double -> Double -> Double -> Double -> Bool -> V.Vector Snap
runHill md len wgt u tEnd hold = V.fromList (go 0 (S2 0 (restLen06 len)) False)
  where
    n = jsRound (tEnd / dt06)
    tFix = lSE wgt                            -- おもりを支えているときの腱の長さ
    go :: Int -> S2 -> Bool -> [Snap]
    go !k y@(S2 a l) !lifting
      | k > n = []
      | k `mod` 5 == 0 = let s = Snap t a l lt f lifting in s `seq` (s : rest)
      | otherwise = rest
      where
        t = i2d k * dt06
        f = if lifting then wgt else fSE (len - l * lo06)
        lt = if lifting then l * lo06 + tFix else len
        lf | md == Isotonic && not lifting && f >= wgt = True                          -- 力がおもりに届いた → 持ち上がる
           | lifting && lt >= len && ceRate l a wgt > 0 = False                        -- 台にもどった
           | otherwise = lifting
        uu = if t >= tOn06 && (hold || t < tOff06) then u else 0
        deriv _ (S2 aa ll) = S2 ((uu - aa) / tau06) (ceRate ll aa (if lf then wgt else fSE (len - ll * lo06)))
        S2 a' l' = rk4Step deriv t y dt06
        rest = go (k + 1) (S2 a' (clampv l' 0.3 1.9)) lf

rebuild06 :: World -> World
rebuild06 w = w { wRec = r, wTop = V.foldl' (\m s -> max m (sF s)) 0 r, wUp = V.foldl' (\m s -> max m (wLen w - sLen s)) 0 r, wT = 0 }
  where r = runHill (wMode w) (wLen w) (wLoad w) (wAct w) tEnd06 False

draw :: Env -> World -> Picture
draw env w = view env
  ([ hudTitle env ("Hill's muscle model: one shortening part and two springs - " ++ (if iso then "isometric (length fixed)" else "isotonic (lifts a load)"))
      ("1: isometric    2: isotonic    <- ->: " ++ (if iso then "whole length " ++ fmtN (wLen w * 100) 1 ++ " cm" else "load " ++ fmtN (wLoad w) 0 ++ " N") ++ "    Up/Down: activation " ++ fmtN (wAct w * 100) 0 ++ " %    Space: from the start    P: stop / go    S: save")
   , drawMuscle06 w r
   -- 力と長さの時間変化
   , plotAxes gA "" "force (N): orange = tendon force, yellow = activation a x 1000" xt [0, 500, 1000]
   , series gA (colA 130 yelC) 1.5 every4 (\q -> sA q * 1000), series gA (colA 80 orgC) 1.5 every4 sF, series gA (col orgC) 3 past sF
   , if iso then Blank else hLine gA (col dimC) 1 (wLoad w)
   , plotAxes gB "time (s), 3 times slower" "shortening (cm): green = CE, blue = whole, violet = tendon stretch" xt (if iso then [0, 0.2, 0.4, 0.6] else [-1 .. 4])
   , Color (col grnC) (thickPath 6 [ (gX gB (sT q), gY gB ((sL s0 - sL q) * lo06 * 100)) | q <- past, sT q <= tEnd06 ])
   , series gB (col skyC) 2.5 past (\q -> (wLen w - sLen q) * 100)
   , series gB (col vioC) 2 past (\q -> (sLen q - sL q * lo06 - rest0) * 100)
   -- 右：力–速度の上に、いまの CE の点
   , plotAxes gV "shortening speed (vmax = 80 cm/s is 1)" "CE force / F0 (Hill's curve x a x length)" [-0.2, 0, 0.2, 0.4, 0.6, 0.8, 1] [0, 0.5, 1, 1.5]
   , fnCurve gV (colA 90 orgC) 1.5 420 (fV hillK), fnCurve gV (col orgC) 2.5 420 (\v -> ac * fV hillK v)
   , dotAt gV yelC 13 vel (max 0 fce)
   , noteS 17 ("now t = " ++ fmtN (sT r) 2 ++ " s") 810 500 yelC
   , noteS 15 ("tendon force " ++ fmtN (sF r) 0 ++ " N    a = " ++ fmtN (sA r) 2) 810 528 orgC
   , noteS 15 ("CE length " ++ fmtN (sL r * 10) 2 ++ " cm, speed " ++ fmtN (vel * vm06 * 100) 1 ++ " cm/s") 810 554 grnC ]
   ++ (if iso
         then [ noteS 15 ("largest force " ++ fmtN (wTop w) 0 ++ " N") 810 590 inkC
              , notes 810 616 19 dimC ["Outside nothing moves, but inside the CE", "shortens and stretches the tendon. So the", "force depends on the CE length after", "shortening, not on the starting length"] ]
         else [ noteS 15 (if wUp w > 0.0005 then "lifted " ++ fmtN (wUp w * 100) 1 ++ " cm    work " ++ fmtN (wUp w * wLoad w) 1 ++ " J" else "too heavy: not lifted (= isometric)") 810 590 inkC
              , notes 810 616 19 dimC ["A heavier load starts later and moves more", "slowly (force-velocity). As it shortens it", "gets weaker (force-length) and stops where", "force = load"] ])
   ++ [toyNote env, drawSelfTest env selfTest])
  where
    iso = wMode w == Isometric
    rec = wRec w
    r = rec V.! max 0 (min (V.length rec - 1) (floorI (wT w * 1000)))
    s0 = rec V.! 0
    rest0 = sLen s0 - sL s0 * lo06
    xt = [0, 0.2, 0.4, 0.6, 0.8, 1, 1.2, 1.4]
    gA = graph 80 370 640 140 0 tEnd06 0 (if wTop w > 1180 then 2000 else 1200)
    gB = graph 80 570 640 130 0 tEnd06 (if iso then -0.2 else -1.5) (if iso then 0.6 else 4)
    gV = graph 810 150 420 280 (-0.2) 1 0 1.5
    every4 = [ rec V.! i | i <- [0, 4 .. V.length rec - 1] ]
    past = takeWhile ((<= wT w) . sT) every4
    series g c sw qs fn = curveXY g c sw [ (sT q, fn q) | q <- qs ]
    ac = max (sA r) 0.02 * fL (sL r)
    fce = sF r / fm06 - fP (sL r)
    vel = fVinv hillK (fce / ac)

-- 模式図：固定端 ─ [CE ∥ PE] ─ SE ─ 固定端／おもり
drawMuscle06 :: World -> Snap -> Picture
drawMuscle06 w r = Pictures
  [ Color (col dimC) (thickLine 6 (x0 - 8, 160) (x0 - 8, 300))
  , boxC (90 + 165 * hot, 60 + 80 * hot, 56 + 20 * hot) orgC x0 (y - 42) w1 44, noteC 16 "CE" (x0 + w1 / 2) (y - 14) inkC
  , zigzag (x0, y + 34) (x1, y + 34) vioC 9, Color (col dimC) (thickLine 2.5 (x1, y - 20) (x1, y + 34)), noteC 14 "PE" (x0 + w1 / 2) (y + 64) vioC
  , zigzag (x1, y + 4) (x2, y + 4) skyC 11, noteC 14 "SE (tendon)" ((x1 + x2) / 2) (y + 40) skyC
  , if wMode w == Isometric then Color (col dimC) (thickLine 6 (x2 + 6, 160) (x2 + 6, 300)) else Pictures
      [ Color (col inkC) (Pictures [thickLine 2 (x2, y + 4) (630, y + 4), ringAt 630 (y + 18) 28 2, thickLine 2 (644, y + 18) (644, 300 - up)])
      , boxC panelC inkC (644 - s / 2) (300 - up) s (s * 0.7), note (fmtN (wLoad w) 0 ++ " N") 676 (316 - up) yelC
      , Color (col dimC) (thickLine 3 (610, 302 + s * 0.7) (680, 302 + s * 0.7)) ] ]
  where
    (x0, y, sc) = (110, 230, 2300)
    w1 = d2f (sL r * lo06) * sc
    x1 = x0 + w1
    x2 = x0 + d2f (sLen r) * sc
    hot = d2f (clampv (sF r / 1000) 0 1)
    up = d2f (wLen w - sLen r) * sc * 0.45
    s = 26 + d2f (wLoad w) / 45

zigzag :: (Float, Float) -> (Float, Float) -> RGB -> Int -> Picture   -- ばね（山 nz 個）
zigzag (xa, ya) (xb, yb) c nz = Color (col c) (polyline 2.5 (((xa, ya) : [ (xa + (xb - xa) * (0.12 + 0.76 * i2f k / i2f (nz * 2)), ya + (if k == 0 || k == nz * 2 then 0 else if odd k then -9 else 9)) | k <- [0 .. nz * 2] ]) ++ [(xb, yb)]))

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just (KC '1') | not iso -> new w { wMode = Isometric }
  Just (KC '2') | iso -> new w { wMode = Isotonic, wLen = 0.2 }
  Just KR -> new (shift 1)
  Just KL -> new (shift (-1))
  Just KU -> new w { wAct = min 1 (roundTo 1 (wAct w + 0.1)) }
  Just KD -> new w { wAct = max 0.1 (roundTo 1 (wAct w - 0.1)) }
  Just (KC ' ') -> pure w { wT = 0 }
  Just (KC 'p') -> pure w { wPaused = not (wPaused w) }
  Just (KC 's') -> saveSvg "hill_model" env (draw env w) >> pure w
  _ -> pure w
  where
    iso = wMode w == Isometric
    shift d = if iso then w { wLen = clampv (roundTo 3 (wLen w + d * 0.005)) 0.165 0.235 } else w { wLoad = clampv (wLoad w + d * 100) 100 1100 }
    new v = if (wLen v, wLoad v, wAct v, wMode v == wMode w) == (wLen w, wLoad w, wAct w, True) then pure w else pure $! rebuild06 v

-- ---------- やってみよう ----------
-- 1. 等尺性（1）で、緑（CE が縮んだ量）と紫（腱が伸びた量）をくらべよう。なぜ同じ形？
-- 2. 等張性（2）で → を押しておもりを重くすると、持ち上がり始める時刻と速さはどう変わる？ 何 N で持ち上がらなくなる？
-- 3. 仕事（力 × 高さ）がいちばん大きいおもりは何 N ？ 重すぎても軽すぎても小さいのはなぜ？
-- 4. ★ e006 を 0.10（やわらかい腱）にすると、力の立ち上がりはどうなる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("等尺性：力は a·fL(縮んだあとの CE の長さ)·Fmax に落ちつく（" ++ joinWith "・" [ fmtN (sF e) 0 | (_, e) <- isos ] ++ " N、1 % 以内）", all (\(u, e) -> abs (sF e / (fm06 * (u * fL (sL e) + fP (sL e))) - 1) < 0.01) isos)
  , ("等尺性：全体の長さは変わらないのに CE は " ++ fmtN ((sL a - sL b) * lo06 * 1000) 1 ++ " mm 縮み、腱が同じだけ伸びる", sLen b == sLen a && sL a - sL b > 0.02 && near (lSE (sF b) - ls06) ((sL a - sL b) * lo06) 1e-6)
  , ("等張性：持ち上がっている間、力はおもり 400 N のまま一定で、筋は短くなる", V.length up > 200 && V.all ((== 400) . sF) up && sLen (V.last up) < 0.2 - 0.005)
  , ("持ち上がって 30 ms 後の速さ = ヒルの式の速さ（200・400・600 N で " ++ joinWith "・" [ fmtN (v * 100) 0 | (_, v, _) <- lifts ] ++ " cm/s、3 % 以内）。重いほど、おそく始まり、ゆっくり"
    , length lifts == 3 && all (\(_, v, p) -> abs (v / p - 1) < 0.03 && p > 0.02) lifts && and (zipWith (\(t0, v0, _) (t1, v1, _) -> t0 < t1 && v0 > v1) lifts (drop 1 lifts)))
  , ("縮むと弱くなり、a·fL(l)·Fmax = おもり のところで止まる（l = " ++ fmtN (sL z) 3 ++ "、1 % 以内）", abs (fm06 * fL (sL z) / 400 - 1) < 0.01 && sL z < 0.8)
  , ("最大の力より重い 1100 N は持ち上がらない", V.all (not . sLift) heavy && sF (V.last heavy) > 900)
  , ("活動 0 のつり合い：引き伸ばした筋では PE の力 = 腱の力（" ++ fmtN (sF q0) 0 ++ " N）", sF q0 > 50 && abs (fP (sL q0) * fm06 - sF q0) < 0.01) ]
  where
    isos = [ (u, V.last (runHill Isometric len 0 u 0.8 True)) | (len, u) <- [(0.2, 1), (0.185, 1), (0.2, 0.4)] ]
    r = runHill Isometric 0.2 0 1 0.8 True
    a = V.head r
    b = V.last r
    up = V.filter sLift (runHill Isotonic 0.2 400 1 0.8 True)
    lifts = [ (sT (q V.! i), negate (sLen (q V.! (i + 31)) - sLen (q V.! (i + 29))) / (sT (q V.! (i + 31)) - sT (q V.! (i + 29))), fVinv hillK (wgt / fm06 / (sA s * fL (sL s))) * vm06)
            | wgt <- [200, 400, 600], let q = runHill Isotonic 0.2 wgt 1 0.3 True, Just i <- [V.findIndex sLift q], i + 31 < V.length q, let s = q V.! (i + 30) ]
    z = V.last (runHill Isotonic 0.2 400 1 1.6 True)
    heavy = runHill Isotonic 0.2 1100 1 0.6 True
    q0 = V.head (runHill Isometric 0.23 0 1 0.01 False)

-- ==================================================
-- ここから下は「筋肉と運動の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（体育館と黒板：深い緑がかった石板の地、チョークの白、あたたかいオレンジ = 筋・力、空色 = 電気・はかった値）
type RGB = (Float, Float, Float)

bgC, inkC, orgC, skyC, grnC, redC, yelC, vioC, dimC, panelC, lineC, faintC :: RGB
bgC = (20, 34, 32)                            -- 背景（黒板）
inkC = (240, 240, 230)                        -- 文字（チョークの白）
orgC = (255, 164, 84)
skyC = (122, 204, 246)
grnC = (150, 226, 150)
redC = (255, 116, 104)
yelC = (250, 222, 120)
vioC = (200, 176, 250)
dimC = (156, 176, 168)
panelC = (27, 45, 42)
lineC = (72, 98, 92)
faintC = (42, 64, 60)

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

-- 数を書く（小数 d 桁。"-0.00" は "0.00" に。負の印 "−" は、画面では "-" になる）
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

-- 小数 d 桁に丸めた数（JavaScript の +v.toFixed(d)）
roundTo :: Int -> Double -> Double
roundTo d v = if isFin v then signum v * fromRational (fromIntegral (floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer) / 10 ^ d) else 0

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

joinWith :: String -> [String] -> String      -- 間に s をはさんでつなぐ
joinWith s xs = drop (length s) (concatMap (s ++) xs)

-- ---- 筋の力学の道具：長さ l は最適な長さを 1、速さ v は最大の短縮速度を 1（縮む向きが正）、力は等尺性の最大を 1 とした割合
hillK, eccMax :: Double
hillK = 0.25                                  -- ★ ヒルの式の a/F0（曲線の曲がり方。小さいほど深く曲がる）
eccMax = 1.4                                  -- ★ 伸ばされながら出せる力の上限（等尺性の何倍か）

fL, fP :: Double -> Double
fL l = let z = (l - 1) / 0.45 in exp (negate z * z)                                    -- 能動の力と長さ（l = 1 で最大）
fP l = if l <= 1 then 0 else (exp (4 * (l - 1) / 0.6) - 1) / (exp 4 - 1)               -- 受動の力（引き伸ばされた並列の弾性。l = 1.6 で 1）

-- 力と速さ。縮むとき：ヒルの双曲線 (F + a)(v + b) = (F0 + a)·b。伸びるとき：なめらかにつながる曲線（模型）
fV :: Double -> Double -> Double
fV k v
  | v >= 1 = 0
  | v >= 0 = (1 - v) / (1 + v / k)
  | otherwise = 1 + (eccMax - 1) * negate v / (negate v + c)
  where c = (eccMax - 1) / (1 + 1 / k)

fVinv :: Double -> Double -> Double           -- 力の割合 → 速さ（fV の逆）
fVinv k f
  | f <= 0 = 1
  | f <= 1 = (1 - f) / (1 + f / k)
  | otherwise = negate c * g / (eccMax - 1 - g)
  where
    c = (eccMax - 1) / (1 + 1 / k)
    g = min f (eccMax - 0.02) - 1

-- ---- 古典的な 4 次のルンゲ–クッタ法（きざみ dt は固定）。状態は 2 つの数（「角度と角速度」か「活動と長さ」）
data S2 = S2 !Double !Double

rk4Step :: (Double -> S2 -> S2) -> Double -> S2 -> Double -> S2
rk4Step f t y@(S2 a b) dt = S2 (a + dt * (p1 + 2 * p2 + 2 * p3 + p4) / 6) (b + dt * (q1 + 2 * q2 + 2 * q3 + q4) / 6)
  where
    S2 p1 q1 = f t y
    S2 p2 q2 = f (t + 0.5 * dt) (S2 (a + 0.5 * dt * p1) (b + 0.5 * dt * q1))
    S2 p3 q3 = f (t + 0.5 * dt) (S2 (a + 0.5 * dt * p2) (b + 0.5 * dt * q2))
    S2 p4 q4 = f (t + dt) (S2 (a + dt * p3) (b + dt * q3))
{-# INLINE rk4Step #-}

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

graph :: Float -> Float -> Float -> Float -> Double -> Double -> Double -> Double -> G
graph x y w h x0 x1 y0 y1 = G x y w h x0 x1 y0 y1

unitPos :: Double -> Double -> Double -> Float
unitPos v a b = d2f (clampv ((v - a) / (b - a)) 0 1)   -- 枠からはみ出さない

gX, gY :: G -> Double -> Float
gX g v = gx g + unitPos v (gx0 g) (gx1 g) * gw g
gY g v = gy g + gh g - unitPos v (gy0 g) (gy1 g) * gh g

-- 枠・目もりの線・数字・軸の名前（単位つき）
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures [plotPanel g xt yt, plotNames g xl yl xt yt]

plotPanel :: G -> [Double] -> [Double] -> Picture
plotPanel g xt yt = Pictures
  [ Color (col panelC) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Pictures [ vLine g (col faintC) 1 v | v <- xt ]
  , Pictures [ hLine g (col faintC) 1 v | v <- yt ]
  , Color (col lineC) (frameTL 1 (gx g) (gy g) (gw g) (gh g)) ]

plotNames :: G -> String -> String -> [Double] -> [Double] -> Picture
plotNames g xl yl xt yt = Pictures
  [ Pictures [ sayC (tick v) (gX g v) (gy g + gh g + 20) 14 (col dimC) | v <- xt ]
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
               | w <= 2.3 = [(-0.5, -0.5), (0.5, -0.5), (0.5, 0.5), (-0.5, 0.5)]
               | otherwise = [(0, 0), (-0.8, -0.8), (0.8, -0.8), (0.8, 0.8), (-0.8, 0.8)]

-- (横の値, たての値) の列を折れ線に。横が枠の外の点は描かない
curveXY :: G -> Color -> Float -> [(Double, Double)] -> Picture
curveXY g c sw ps = Color c (polyline sw [ (gX g x, gY g y) | (x, y) <- ps, isFin y, x >= gx0 g, x <= gx1 g ])

-- 関数 fn(x) を n 点で描く（NaN のところは描かない）
fnCurve :: G -> Color -> Float -> Int -> (Double -> Double) -> Picture
fnCurve g c sw n fn = curveXY g c sw [ (x, fn x) | i <- [0 .. n], let x = gx0 g + (gx1 g - gx0 g) * i2d i / i2d n ]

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

-- 左上の見出しと操作の説明（操作は 4 つの空白で区切って書く。幅に合わせて、その切れ目で折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [say t 30 36 20 (col inkC), notes 30 60 18 dimC (wrapText (envW env - 60) s)]

wrapText :: Float -> String -> [String]
wrapText w = go "" . items
  where
    items s = case breakGap s of
      (a, "") -> [a]
      (a, b) -> a : items (dropWhile (== ' ') b)
    breakGap s = if null s || take 4 s == "    " then ("", s) else let (a, b) = breakGap (drop 1 s) in (take 1 s ++ a, b)
    go cur [] = [cur | not (null cur)]
    go cur (it : its)
      | null cur = go it its
      | textW (cur ++ "    " ++ it) 14 <= w = go (cur ++ "    " ++ it) its
      | otherwise = cur : go it its

circleAt :: Float -> Float -> Float -> Picture -- 中心 (x, y)、直径 d の円
circleAt x y d = Translate x y (disc (max 0 d / 2))

ringAt :: Float -> Float -> Float -> Float -> Picture   -- 直径 d、太さ wt の輪
ringAt x y d wt = Translate x y (ring (max 0 d / 2) wt)

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

boxC :: RGB -> RGB -> Float -> Float -> Float -> Float -> Picture   -- 色 f で塗り、色 s でふちどった長方形
boxC f s x y w h = Pictures [Color (col f) (rectTL x y w h), Color (col s) (frameTL 1.5 x y w h)]

noteC, noteR :: Float -> String -> Float -> Float -> RGB -> Picture   -- 中央揃え・右揃えの文字（大きさ sz）
noteC sz s x y c = sayC s x y sz (col c)
noteR sz s x y c = sayR s x y sz (col c)

toyNote :: Env -> Picture                     -- 左下の 1 行
toyNote env = note "a model for learning - not for diagnosis or health decisions" 30 (envH env - 14) dimC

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
drawSelfTest env rs = say (selfTestLine rs) (envW env - 210) (envH env - 14) 14 (col (if all snd rs then grnC else redC))
