-- ============================================
-- 80-03 人が近づくと遅くなる（速度と間隔の監視）─ 協働ロボットの腕が左右に動く。人（マウス）との距離 d に応じて速さを決める。
-- 守る間隔（考え方を簡単にした式）S = v_h·(tr + ts) + v·tr + v²/(2a) + C
--   v_h·(tr + ts)：ロボットが気づいて止まるまでに人が近づく分、v·tr：反応するまでにロボットが進む分、v²/(2a)：ブレーキの分、C：余り。ts = v/a
-- S ≤ d となるいちばん速い v（2 次方程式の正の解）で動く。距離はセンサで tr 秒おくれて届く
-- もう 1 つの考え方：ぶつかっても痛くない速さに抑える（力の制限）。ばねの接触で、いちばん強い力 = v·√(m·k)。数字はおもちゃの値
-- 操作：↑↓ 反応時間 tr / ← → 人の速さの見積もり v_h / P 力の制限 あり ⇔ なし / A 人を自動で歩かせる ⇔ マウス / R 最初から
-- ============================================
{-# LANGUAGE BangPatterns, RankNTypes #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Foldable (toList)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortBy)
import Data.Ord (comparing)
import qualified Data.Sequence as Seq
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

trs3, vhs :: [Double]
trs3 = [0.1, 0.2, 0.3, 0.5]                   -- ★ 反応時間の候補（秒）
vhs = [0.5, 1.0, 1.6, 2.0]                    -- ★ 人の歩く速さの見積もり（m/s）

vrMax, brk, acc3, csep :: Double
vrMax = 1.5                                   -- ★ 腕の先のいちばん速い速さ（m/s）
brk = 2.0                                     -- ★ ブレーキの減速（m/s²）
acc3 = 1.0                                    -- ★ 加速（m/s²）
csep = 0.1                                    -- ★ 余り C（m）

mEff, kEff, fMax :: Double
mEff = 2                                      -- ★ 接触のおもちゃのモデル：ぶつかる部分の重さ（kg）
kEff = 7500                                   -- ★ ばね（N/m）
fMax = 60                                     -- ★ 許す力（N）

base3 :: V2
base3 = (3.4, 1.8)                            -- 腕の根元

l1, l2, rtip, pr3, w3, h3 :: Double
l1 = 0.7                                      -- 腕の長さ
l2 = 0.6
rtip = 1.1                                    -- 先の円の半径
pr3 = 0.15                                    -- 人の体の半径（m）
w3 = 4.8
h3 = 3.6

px3, ox3, oy3 :: Float
px3 = 150
ox3 = 30
oy3 = 120

data Sim = Sim { sPhi, sDir, sV, sT :: !Double, sPerson, sPv :: !V2, sBuf :: Seq.Seq Double, sContacts :: !Int }

data StepR = StepR { rD, rSeen, rVt :: !Double }

data World = World
  { wTrI, wVhI :: !Int
  , wPfl       :: !Bool
  , wAuto      :: !Bool
  , wSim       :: !Sim
  , wLast      :: !StepR
  , wHist      :: Seq.Seq (Double, Double, Double)   -- (速さ, 許される速さ, d)
  , wTest      :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "80-03 Speed and separation" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \env _ w -> pure (step env w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World 1 1 False True newSim3 (StepR 0 0 0) Seq.empty []

-- 守る間隔 S
sepDist :: Double -> Double -> Double -> Double
sepDist v vh tr = let ts = v / brk in vh * (tr + ts) + v * tr + (v * v) / (2 * brk) + csep

-- S(v) = d の正の解（d が足りなければ 0）
vAllow :: Double -> Double -> Double -> Double
vAllow d vh tr =
  let b = tr + vh / brk
      c0 = vh * tr + csep - d
  in if c0 >= 0 then 0 else brk * (negate b + sqrt (b * b - (2 * c0) / brk))

-- ぶつかってもいちばん強い力が F_MAX 以下の速さ
vPfl :: Double
vPfl = fMax / sqrt (mEff * kEff)

-- ばねの接触（m x'' = −k x）を RK4 で：押しこみが最大になるまで。(時刻ごとの力, 最大の力, 最大の押しこみ)
contactSim :: Double -> Double -> ([Double], Double, Double)
contactSim v dt = go (0 :: Int) 0 v [0] 0 0
  where
    f (s0, s1) = (s1, (negate kEff * s0) / mEff)
    go k x u acc fm xm
      | k >= 20000 || not (u > 0) = (reverse acc, fm, xm)
      | otherwise =
          let k1 = f (x, u)
              k2 = f (x + (dt / 2) * fst k1, u + (dt / 2) * snd k1)
              k3 = f (x + (dt / 2) * fst k2, u + (dt / 2) * snd k2)
              k4 = f (x + dt * fst k3, u + dt * snd k3)
              x' = x + (dt / 6) * (fst k1 + 2 * fst k2 + 2 * fst k3 + fst k4)
              u' = u + (dt / 6) * (snd k1 + 2 * snd k2 + 2 * snd k3 + snd k4)
          in go (k + 1) x' u' (kEff * x' : acc) (maxN fm (kEff * x')) (maxN xm x')

contactCurve :: [Double]
contactCurve = let (c, _, _) = contactSim vrMax 0.0002 in c

newSim3 :: Sim
newSim3 = Sim pi 1 0 0 (0.5, 1.8) (0, 0) Seq.empty 0

-- 腕の 3 つの点（根元、ひじ、先）
armPts :: Double -> (V2, V2, V2)
armPts phi =
  let q = ik2 (rtip * cos phi) (rtip * sin phi) l1 l2 1
      ((j0, j1), (e0, e1)) = fk2 q l1 l2
      (b0, b1) = base3
  in (base3, (b0 + j0, b1 + j1), (b0 + e0, b1 + e1))

segDist :: V2 -> V2 -> V2 -> Double
segDist (p0, p1) (a0, a1) (b0, b1) =
  let dx = b0 - a0
      dy = b1 - a1
      dd = dx * dx + dy * dy
      t = clampv (((p0 - a0) * dx + (p1 - a1) * dy) / (if dd == 0 then 1 else dd)) 0 1
  in hypot (p0 - a0 - t * dx) (p1 - a1 - t * dy)

armDist :: V2 -> Double -> Double
armDist p phi = let (a, b, c) = armPts phi in minN (segDist p a b) (segDist p b c) - pr3

-- 自動の人：近づいて、少し止まって、離れる（速さ 1 m/s 以下）
walker :: Double -> V2
walker t =
  let c = jsMod t 12
      x = if c < 4 then 0.5 + 0.48 * c else if c < 6 then 2.42 else if c < 10 then 2.42 - 0.48 * (c - 6) else 0.5
  in (x, 1.8 + 0.6 * sin (t * 0.4))

-- 1 コマ：人を動かす → 遅れて届く距離から速さを決める → 腕を動かす
sim3Step :: Double -> Double -> Bool -> Double -> V2 -> Sim -> (Sim, StepR)
sim3Step vh tr pfl dt pos s =
  let old = sPerson s
      d = armDist pos (sPhi s)
      buf = sBuf s Seq.|> d
      lag = jsRound (tr / dt)
      n = Seq.length buf
      dSeen = if n > lag then Seq.index buf (n - 1 - lag) else Seq.index buf 0   -- センサの遅れ
      buf' = if n > 120 then Seq.drop 1 buf else buf
      vt0 = min vrMax (vAllow dSeen vh tr)
      vt = if pfl then max vt0 (min vrMax vPfl) else vt0
      v = if vt < sV s then max vt (sV s - brk * dt) else min vt (sV s + acc3 * dt)
      phi0 = sPhi s + (sDir s * v * dt) / rtip
      (phi1, dir1) = if phi0 > 1.45 * pi then (1.45 * pi, -1) else (phi0, sDir s)
      (phi2, dir2) = if phi1 < 0.55 * pi then (0.55 * pi, 1) else (phi1, dir1)
      dn = armDist pos phi2
      s' = s { sPerson = pos, sT = sT s + dt, sPv = ((fst pos - fst old) / dt, (snd pos - snd old) / dt), sBuf = buf'
             , sV = v, sPhi = phi2, sDir = dir2, sContacts = sContacts s + (if dn <= 0 && v > 0.01 then 1 else 0) }
  in (s', StepR dn dSeen vt)

step :: Env -> World -> World
step env w0 =
  let tr = at' trs3 (wTrI w0) 0.2
      vh = at' vhs (wVhI w0) 1
      s = wSim w0
      (mx, my) = mouseP env
      pos0 = if wAuto w0 then walker (sT s + 1 / 60)
             else (clampv (realToFrac ((mx - ox3) / px3)) 0 w3, clampv (h3 - realToFrac ((my - oy3) / px3)) 0 h3)
      (pn0, pn1) = sPerson s
      sp = hypot (fst pos0 - pn0) (snd pos0 - pn1)
      lim = 3 / 60
      pos = if sp > lim then (pn0 + (fst pos0 - pn0) * lim / sp, pn1 + (snd pos0 - pn1) * lim / sp) else pos0   -- マウスでも人は 3 m/s まで
      (s', r) = sim3Step vh tr (wPfl w0) (1 / 60) pos s
      h0 = wHist w0 Seq.|> (sV s', rVt r, rD r)
  in w0 { wSim = s', wLast = r, wHist = if Seq.length h0 > 600 then Seq.drop 1 h0 else h0 }

stopCol, slowCol :: RGB
stopCol = (110, 84, 26)
slowCol = (34, 58, 92)

draw :: Env -> World -> Picture
draw env w = view env
  [ navyBoard env
  , hudTitle env "Slow down when a human comes near: speed and separation monitoring, force limiting"
      "Up/Down reaction time tr   <- -> human speed estimate v_h   P force limiting on / off   A human walks by itself / mouse   R start over   (simplified formula, toy numbers)"
  -- ---- 床と、速さの区域（今の腕の形からの距離で色分け）
  , Translate (ox3 + f2 w3 * px3 / 2) (oy3 + f2 h3 * px3 / 2) (Scale 1 (-1) (pixelImage 48 36 15 zone))
  , Color (col linec) (frameTL 1 ox3 oy3 (f2 w3 * px3) (f2 h3 * px3))
  , Color (colA 120 dimc) (Line [ (sx (fst base3 + rtip * cos a), sy (snd base3 + rtip * sin a)) | k <- [0 .. 60 :: Int], let a = 0.55 * pi + 0.9 * pi * i2d k / 60 ])
  , Color (col ink) (Pictures [lineW 14 (sxy a0) (sxy a1), lineW 10 (sxy a1) (sxy a2), circleAt (fst (sxy a1)) (snd (sxy a1)) 10])
  , Color (col amb) (circleAt (fst (sxy a2)) (snd (sxy a2)) 16)
  , Color (col dimc) (rectTL (fst (sxy base3) - 22) (snd (sxy base3) - 22) 44 44)
  , Color (col lilac) (circleAt (fst (sxy (sPerson s))) (snd (sxy (sPerson s))) (f2 pr3 * 2 * px3))
  , sayM "H" (fst (sxy (sPerson s))) (snd (sxy (sPerson s))) 14 (col bgc)
  , legend (ox3 + 10) (oy3 + f2 h3 * px3 + 22) [(stopCol, "stop zone (d < v_h.tr + C)", False), (slowCol, "slow zone", False), (amb, "arm tip (where speed v is measured)", False)]
  , note ("auto-walking human: " ++ (if wAuto w then "ON (A for mouse)" else "OFF (mouse is the human)")) (ox3 + 380) (oy3 + f2 h3 * px3 + 26) dimc 14
  -- ---- 右：数
  , panelBox rx 120 460 220
  , note ("d = " ++ fmtN (rD r) 2 ++ " m (sensor value " ++ fmtN (rSeen r) 2 ++ " m)") (rx + 16) 148 ink 16
  , note ("allowed speed " ++ fmtN (rVt r) 2 ++ " m/s   speed now " ++ fmtN (sV s) 2 ++ " m/s") (rx + 16) 176 (if sV s < 0.01 then amb else grn) 16
  , note ("S = " ++ fmtN (vh * (tr + ts)) 2 ++ " human + " ++ fmtN (sV s * tr) 2 ++ " react + " ++ fmtN ((sV s * sV s) / (2 * brk)) 2 ++ " brake + " ++ jsNum csep ++ " = " ++ fmtN (sepDist (sV s) vh tr) 2 ++ " m") (rx + 16) 206 ink 14
  , note ("tr " ++ jsNum tr ++ " s  v_h " ++ jsNum vh ++ " m/s  a " ++ jsNum brk ++ " m/s^2  stop zone " ++ fmtN stopD 2 ++ " m") (rx + 16) 234 dimc 14
  , note ("force limit: " ++ (if wPfl w then "ON (moves up to " ++ fmtN vPfl 2 ++ " m/s even when close)" else "OFF (stops when close)")) (rx + 16) 262 (if wPfl w then sky else dimc) 14
  , note ("times the human touched the moving arm: " ++ show (sContacts s)) (rx + 16) 290 (if sContacts s > 0 then coral else grn) 14
  , note ("hit at " ++ jsNum vrMax ++ " m/s: peak force " ++ fmtN (vrMax * sqrt (mEff * kEff)) 0 ++ " N") (rx + 16) 318 dimc 14
  , plotAxes g "last 10 s" "tip speed (solid) and allowed speed (dotted) [m/s]" [] [0, vrMax]
  , Color (col sky) (Pictures [ lineW 1.5 p q | (i, p, q) <- zip3 [0 :: Int ..] pa (drop 1 pa), i `mod` 3 == 0 ])
  , drawCurve g [ a | (a, _, _) <- hist ] grn 2
  , plotAxes g2 ("time (" ++ fmtN (i2d (length contactCurve) * 0.2) 0 ++ " ms)") ("contact force [N] when hitting at " ++ jsNum vrMax ++ " m/s (RK4)") [] [0, fMax, i2d (jsRound fm)]
  , drawCurve g2 contactCurve coral 2
  , Color (col grn) (dashLine 1.5 (gx g2) (gY g2 fMax) (gx g2 + gw g2) (gY g2 fMax) 6 4)
  , note ("allowed " ++ jsNum fMax ++ " N (toy)") (gx g2 + gw g2 - 160) (gY g2 fMax - 6) grn 14
  , drawSelfTest env (wTest w) ]
  where
    tr = at' trs3 (wTrI w) 0.2
    vh = at' vhs (wVhI w) 1
    s = wSim w
    r = wLast w
    sx x = ox3 + f2 x * px3
    sy y = oy3 + f2 (h3 - y) * px3
    sxy (a, b) = (sx a, sy b)
    stopD = vh * tr + csep
    fullD = sepDist vrMax vh tr
    zone i j =
      let p = ((i2d i + 0.5) * w3 / 48, h3 - (i2d j + 0.5) * h3 / 36)
          d = armDist p (sPhi s) + pr3
          (cr, cg, cb) = if d < stopD then stopCol else if d < fullD then slowCol else panelc
      in (fromIntegral (c8 cr), fromIntegral (c8 cg), fromIntegral (c8 cb))
    (a0, a1, a2) = armPts (sPhi s)
    rx = 790
    ts = sV s / brk
    hist = toList (wHist w)
    g = G (rx + 40) 380 420 140 0 600 0 (vrMax * 1.1)
    pa = [ (gX g (i2d i), gY g b) | (i, (_, b, _)) <- zip [0 :: Int ..] hist ]
    fm = vrMax * sqrt (mEff * kEff)
    g2 = G (rx + 40) 580 420 120 0 (i2d (length contactCurve)) 0 (fm * 1.1)

event :: Env -> Event -> World -> IO World
event _ ev w = case ev of
  EventKey (SpecialKey KeyUp) Down _ _ -> pure w { wTrI = min (length trs3 - 1) (wTrI w + 1) }
  EventKey (SpecialKey KeyDown) Down _ _ -> pure w { wTrI = max 0 (wTrI w - 1) }
  EventKey (SpecialKey KeyRight) Down _ _ -> pure w { wVhI = min (length vhs - 1) (wVhI w + 1) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure w { wVhI = max 0 (wVhI w - 1) }
  EventKey (Char ch) Down _ _
    | ch == 'p' || ch == 'P' -> pure w { wPfl = not (wPfl w) }
    | ch == 'a' || ch == 'A' -> pure w { wAuto = not (wAuto w) }
    | ch == 'r' || ch == 'R' -> pure w { wSim = newSim3, wHist = Seq.empty }
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. マウスで人を腕に近づけよう。どのくらいの距離から遅くなり、どこで止まる？
-- 2. 反応時間を 0.1 → 0.5 秒にすると、止まる区域・ゆっくりの区域はどれだけ広がる？
-- 3. v_h を実際より小さく見積もる（0.5 m/s）と、マウスで速く近づいたときに何が起きる？（ふれた回数）
-- 4. P で力の制限を入れると、近くでもゆっくり動き続ける。作業は速くなるが、何をがまんしている？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let vh = 1.0
      tr = 0.2
      v = 0.8
      ts = v / brk
      parts = vh * tr + vh * ts + v * tr + (v * v) / (2 * brk) + csep
      (_, cf, cx) = contactSim 1.2 0.0002
      fc = 1.2 * sqrt (mEff * kEff)
      run = foldl' (\s k -> fst (sim3Step 1.0 0.2 False (1 / 60) (walker (i2d (k + 1) / 60)) s)) newSim3 [0 .. 1499 :: Int]
      s1 = run
      s2 = run
  in [ ("許される速さ v を式に戻すと S(v) = d（d = 0.5, 1, 2 m、1e-9）", and [ near (sepDist (vAllow d vh tr) vh tr) d 1e-9 | d <- [0.5, 1, 2] ])
     , ("d ≤ v_h·tr + C なら許される速さは 0、d が大きいほど速く動ける", vAllow (vh * tr + csep) vh tr == 0 && vAllow 0.6 vh tr < vAllow 0.9 vh tr && vAllow 0.9 vh tr < vAllow 1.5 vh tr)
     , ("S = 人が近づく分 + 反応の分 + ブレーキの分 + 余り（4 つを別々に足した値と一致）", near (sepDist v vh tr) parts 1e-12)
     , ("ばねの接触（RK4）：いちばん強い力 = v·√(m·k)（0.5% 以内）", abs (cf - fc) / fc < 0.005)
     , ("ばねの接触：ばねにたまる力学的エネルギー ½k·x² = ぶつかる前の運動エネルギー ½m·v²（0.5% 以内）", abs (0.5 * kEff * cx * cx - 0.5 * mEff * 1.44) / (0.5 * mEff * 1.44) < 0.005)
     , ("力の制限の速さでぶつかると、いちばん強い力 = 許す力 F_MAX（1e-9）", near (vPfl * sqrt (mEff * kEff)) fMax 1e-9)
     , ("人が 1 m/s 以下で近づく 25 秒の自動の場面：動いている腕に一度もふれない（同じ計算は 2 回とも同じ）", sContacts s1 == 0 && sPhi s1 == sPhi s2) ]

-- ==================================================
-- ここから下は「安全の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（安全標識：濃い紺の地に白い文字、黄色 = 注意、緑 = 安全。色だけでなく形や線でも区別する）
type RGB = (Float, Float, Float)

bgc, ink, amb, grn, sky, coral, lilac, dimc, panelc, linec, gridc :: RGB
bgc = (11, 22, 40)                            -- 背景（濃い紺）
ink = (236, 240, 246)                         -- 文字（白）
amb = (255, 194, 51)                          -- 注意（黄色）
grn = (60, 203, 138)                          -- 安全（緑）
sky = (120, 186, 250)
coral = (255, 120, 100)
lilac = (190, 160, 250)
dimc = (140, 154, 176)
panelc = (20, 35, 60)
linec = (58, 78, 110)
gridc = (17, 31, 53)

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

-- ---- 2 関節の腕（根元が原点）。順運動学と逆運動学（届かない点は届くいちばん近い点にする）
-- fk2 → (ひじ, 手先)
fk2 :: V2 -> Double -> Double -> (V2, V2)
fk2 (q0, q1) l1 l2 =
  let x1 = l1 * cos q0
      y1 = l1 * sin q0
  in ((x1, y1), (x1 + l2 * cos (q0 + q1), y1 + l2 * sin (q0 + q1)))

-- elbow = 1 か −1（ひじの向き）
ik2 :: Double -> Double -> Double -> Double -> Double -> V2
ik2 x0 y0 l1 l2 elbow =
  let r = hypot x0 y0
      lo = abs (l1 - l2) + 1e-6
      hi = l1 + l2 - 1e-6
      rr = clampv r lo hi
      (x, y) = if r < 1e-9 then (rr, 0) else (x0 * (rr / r), y0 * (rr / r))
      c2 = clampv ((rr * rr - l1 * l1 - l2 * l2) / (2 * l1 * l2)) (-1) 1
      q2 = (if elbow == 0 then 1 else elbow) * acos c2
  in (atan2 y x - atan2 (l2 * sin q2) (l1 + l2 * cos q2), q2)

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

-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w。1 以下は細い線）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> if w <= 1 then Line pts else thickPath w pts
  _ -> Blank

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

-- 紺の地にうすい方眼
navyBoard :: Env -> Picture
navyBoard env =
  let w = envW env
      h = envH env
      grid = [ Line [(x, 0), (x, h)] | k <- [0 .. floor (w / 40) :: Int], let x = i2f k * 40 ]
          ++ [ Line [(0, y), (w, y)] | k <- [0 .. floor (h / 40) :: Int], let y = i2f k * 40 ]
  in Pictures [Color (col bgc) (rectTL 0 0 w h), Color (col gridc) (Pictures grid)]

-- 線分 a–b を多角形 poly の中だけに切る（多角形はへこんでいてもよい）
clipSegPoly :: [(Float, Float)] -> (Float, Float) -> (Float, Float) -> [((Float, Float), (Float, Float))]
clipSegPoly poly (ax, ay) (bx, by) =
  let dx = bx - ax
      dy = by - ay
      edges = zip poly (drop 1 poly ++ take 1 poly)
      cut ((px, py), (qx, qy)) =
        let ex = qx - px
            ey = qy - py
            den = dx * ey - dy * ex
        in if abs den < 1e-9 then [] else
             let t = ((px - ax) * ey - (py - ay) * ex) / den
                 s = ((px - ax) * dy - (py - ay) * dx) / den
             in [t | t > 0, t < 1, s >= 0, s <= 1]
      ts = sortBy compare (0 : 1 : concatMap cut edges)
      pt t = (ax + dx * t, ay + dy * t)
  in [ (pt t0, pt t1) | (t0, t1) <- zip ts (drop 1 ts), t1 - t0 > 1e-6, insidePoly poly (pt ((t0 + t1) / 2)) ]

insidePoly :: [(Float, Float)] -> (Float, Float) -> Bool
insidePoly poly (x, y) = odd (length [ () | ((x1, y1), (x2, y2)) <- zip poly (drop 1 poly ++ take 1 poly)
                                          , (y1 > y) /= (y2 > y), x < x1 + (y - y1) * (x2 - x1) / (y2 - y1) ])

-- 黄色と紺のしま模様（立ち入り禁止の印）。しまは多角形 poly の中だけ。bx by bw bh = しまを引く範囲（外わくの長方形）
hazardPoly :: [(Float, Float)] -> Float -> Float -> Float -> Float -> Color -> Float -> Picture
hazardPoly poly x y w h c gap0 =
  let gap = if gap0 <= 0 then 16 else gap0
      ss = takeWhile (< w + h) (iterate (+ gap) (negate h))
  in Color c (Pictures [ lineW (gap * 0.45) p q | s <- ss, (p, q) <- clipSegPoly poly (x + s, y + h) (x + s + h, y) ])

-- 長方形（round なら楕円）の中を紺でぬって、しまを引く（p5.js 版の hazardRect）
hazardRect :: Float -> Float -> Float -> Float -> Color -> Float -> Bool -> Picture
hazardRect x y w h c gap rnd' =
  if not (w > 1 && h > 1) then Blank else
    let poly = if rnd' then [ (x + w / 2 + w / 2 * cos a, y + h / 2 + h / 2 * sin a) | k <- [0 .. 47 :: Int], let a = 2 * pi * i2f k / 48 ]
               else [(x, y), (x + w, y), (x + w, y + h), (x, y + h)]
    in Pictures [Color (col bgc) (Polygon poly), hazardPoly poly x y w h c gap]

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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col grn else col coral)
