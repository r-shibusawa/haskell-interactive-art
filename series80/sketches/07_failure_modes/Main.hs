-- ============================================
-- 80-07 失敗の種類 ─ 廊下で A と B のあいだを、コップをのせて往復するロボット。4 つの故障を 1 つずつ入れて、何が起きるか・どう気づくかを見る。
-- ① センサの故障：位置のセンサが止まる → 命令した速さで進んだはずの距離と、センサの動きのずれ（0.5 秒分）で気づく
-- ② 物のすべり：トレイがぬれて摩擦が小さくなる → コップのずれ（トレイのセンサ）で気づき、加速をやさしくする
-- ③ 人の急な動き：横の人が急に廊下へ → 03 の守る間隔（人の速さ 1.6 m/s と見積もる）で気づいて止まる
-- ④ 通信の遅れ：命令が 1 秒おくれて届く → 命令についた時刻から「古さ」を見て（見張りのタイマー）止まる
-- 気づかないと：①② 壁にぶつかる・コップが落ちる、③ 人にぶつかる、④ ゆれて行きすぎ、壁へ。交差点での判断と急に来る相手はシリーズ 79 の 10 へ
-- 操作：1〜4 故障を入れて最初から / 0 故障なし / D 気づく仕組み あり ⇔ なし / R 最初から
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

xA, xB, vmax7, acc7, brk7, kp7 :: Double
xA = 1.5                                      -- ★ 往復する 2 点（m）
xB = 8.5
vmax7 = 1.2                                   -- ★ 最高速（m/s）
acc7 = 1.5                                    -- ★ ふつうの加速（m/s²）
brk7 = 3.0                                    -- ★ 止まるときの減速（m/s²）
kp7 = 2.5                                     -- ★ 位置の強さ

sig7, delay7, t07 :: Double
sig7 = 0.01                                   -- ★ センサのノイズ（m）
delay7 = 1.0                                  -- ★ 通信の遅れ（秒）
t07 = 2.0                                     -- ★ 故障を入れる時刻（秒）

thr7 :: [Double]
thr7 = [0, 0.15, 0.01, 0, 0.15]               -- ★ 気づくしきい値：① ずれ（m）② コップのずれ（m）③ 間隔の不足（m）④ 命令の古さ（秒）

py7, muOk, muWet, grav, dt7 :: Double
py7 = 2.3                                     -- ★ 人がふだん立っている、廊下のまん中からの距離（m）
muOk = 0.5
muWet = 0.08
grav = 9.8
dt7 = 1 / 60

names7, what7, how7, act7 :: [String]
names7 = ["no fault", "(1) sensor failure", "(2) slippery tray", "(3) sudden person", "(4) comm. delay"]
what7 = ["", "keeps going into the wall", "cup slides and falls", "runs into the person", "overshoots into the wall"]
how7 = ["", "predicted - sensor > 0.15 m", "cup shift on tray > 1 cm", "distance < needed gap (03)", "command age > 0.15 s"]
act7 = ["", "stop where it is (until fixed)", "accel. cut to 1/3 (no slip)", "stop; go when the person leaves", "stop; wait for a new command"]

-- 命令（速さ, 送った時刻, 届く時刻）
data Msg = Msg { qV, qTs, qAt :: !Double }

data Sim = Sim
  { sT, sX, sV, sA :: !Double
  , sZs, sVs :: [Double]                   -- センサの値と、命令から予想した動き（最後の 31 コマ）
  , sTgt, sWait, sCupD, sCupU, sMu :: !Double
  , sPers :: !V2, sPvy, sPersT :: !Double
  , sQ :: [Msg], sLastV, sLastTs :: !Double
  , sFault :: !Int, sDet, sInjected :: !Bool, sT0, sStuckZ, sDetT, sSlipT :: !Double
  , sStop :: !Bool, sAccLim :: !Double, sHarm :: String, sHarmT, sSignal :: !Double, sTrips, sAlarms :: !Int }

-- 表の 1 行：(気づくまで, ありのときの被害, なしのときの被害)
type Row = (Double, String, String)

data World = World
  { wFault :: !Int
  , wDetOn :: !Bool
  , wSim   :: !Sim
  , wSig   :: Seq.Seq Double
  , wTable :: [Row]
  , wTest  :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "80-07 Failure modes" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      let tb = measureAll
      foldr (\(a, b, c) r -> a `seq` length b `seq` length c `seq` r) () tb `seq` pure world0 { wTest = selfTest, wTable = tb }
  , skStep  = \env _ w -> pure (step env w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = restart7 0 (World 0 True (newSim7 0 True) Seq.empty [] [])

newSim7 :: Int -> Bool -> Sim
newSim7 fault det = Sim 0 xA 0 0 [] [] xB 0 0 0 muOk (5, py7) 0 (-1) [] 0 0 fault det False (-1) 0 (-1) (-1) False acc7 "" (-1) 0 0 0

-- 03 と同じ形の式（余りに体の大きさ 0.7 m をふくむ）
sepNeed :: Double -> Double
sepNeed v = let vh = 1.6; tr = 0.1; ts = v / brk7 in vh * (tr + ts) + v * tr + (v * v) / (2 * brk7) + 0.8

jsSign :: Double -> Double
jsSign v = if v > 0 then 1 else if v < 0 then -1 else v

step7 :: Sim -> R Sim
step7 s0 = do
  let s1 = s0 { sT = sT s0 + dt7 }
      -- ---- 故障を入れる
      go = if sFault s1 == 3 then sV s1 > 0.5 && sX s1 > 2.6 && sX s1 < 3.0 else sT s1 >= t07
      s2 = if not (sInjected s1) && sFault s1 > 0 && go
             then let s' = s1 { sInjected = True, sT0 = sT s1 }
                  in case sFault s1 of
                       1 -> s' { sStuckZ = sX s1 }
                       2 -> s' { sMu = muWet }
                       3 -> s' { sPvy = -1.6, sPersT = sT s1 }
                       _ -> s'
             else s1
      -- ---- 人（③）：廊下のまん中まで出て 2.5 秒立ち、もとへ戻る
      s3 = if sPvy s2 /= 0
             then let py = clampv (snd (sPers s2) + sPvy s2 * dt7) 0 py7
                      pvy1 = if py == 0 && sT s2 - sPersT s2 > 3.4 then 1.0 else sPvy s2
                      pvy2 = if py == py7 && pvy1 > 0 then 0 else pvy1
                  in s2 { sPers = (fst (sPers s2), py), sPvy = pvy2 }
             else s2
  -- ---- センサと、制御する側（位置 → 速さの命令。時刻をつけて送る）
  z <- if sFault s3 == 1 && sInjected s3 then pure (sStuckZ s3) else fmap (\r -> sX s3 + sig7 * r) randn
  let s4 | sWait s3 > 0 = s3 { sWait = sWait s3 - dt7 }
         | abs (z - sTgt s3) < 0.03 && abs (sV s3) < 0.05 = s3 { sTgt = if sTgt s3 == xB then xA else xB, sWait = 0.5, sTrips = sTrips s3 + 1 }
         | otherwise = s3
      vc = if sWait s4 > 0 then 0 else clampv (kp7 * (sTgt s4 - z)) (negate vmax7) vmax7
      q0 = sQ s4 ++ [Msg vc (sT s4) (sT s4 + (if sFault s4 == 4 && sInjected s4 then delay7 else 0))]
      (arrived, rest) = span (\m -> qAt m <= sT s4 + 1e-9) q0
      (lv, lts) = foldl' (\(v, ts) m -> if qTs m >= ts then (qV m, qTs m) else (v, ts)) (sLastV s4, sLastTs s4) arrived
      zs0 = sZs s4 ++ [z]
      vs0 = sVs s4 ++ [sV s4 * dt7]
      (zs, vs) = if length zs0 > 31 then (drop 1 zs0, drop 1 vs0) else (zs0, vs0)
      s5 = s4 { sQ = rest, sLastV = lv, sLastTs = lts, sZs = zs, sVs = vs }
      -- ---- 気づく仕組み（4 つの信号を毎コマ計算。どれか 1 つでもしきい値を越えたら対応）
      sigs = [ 0
             , if length zs > 30 then abs (at' zs 30 0 - at' zs 0 0 - sumOf (drop 1 vs)) else 0
             , abs (sCupD s5)
             , sepNeed (abs (sV s5)) - hypot (sX s5 - fst (sPers s5)) (snd (sPers s5))
             , sT s5 - sLastTs s5 ]
      sg k = at' sigs k 0
      th k = at' thr7 k 0
      signal = if sFault s5 > 0 then sg (sFault s5) else maxL [sg 1 / th 1, sg 2 / th 2, sg 4 / th 4]
      fire = sg 1 > th 1 || sg 2 > th 2 || sg 3 > th 3 || sg 4 > th 4
      s6 = s5 { sSignal = signal, sAlarms = if fire then sAlarms s5 + 1 else sAlarms s5 }
      s7 | sDet s6 && fire =
             let dT = if sDetT s6 < 0 && sInjected s6 then sT s6 - (if sFault s6 == 2 then sSlipT s6 else sT0 s6) else sDetT s6   -- ② はすべり始めてから
                 s' = s6 { sDetT = dT }
             in if sg 2 > th 2 then s' { sAccLim = acc7 / 3 } else s' { sStop = True }
         | sDet s6 && sStop s6 && (sFault s6 == 3 || sFault s6 == 4) && sg 3 < -0.3 && sg 4 < 0.05 = s6 { sStop = False }   -- ③④ は原因が消えたら動き出す
         | otherwise = s6
      -- ---- ロボットの動き（命令の速さへ、加速の上限つき）とコップ
      want = if sStop s7 then 0 else sLastV s7
      lim = if sStop s7 then brk7 else sAccLim s7
      a = clampv ((want - sV s7) / dt7) (negate lim) lim
      v1 = sV s7 + a * dt7
      x1 = sX s7 + v1 * dt7
      fr = sMu s7 * grav                   -- コップ：トレイとの摩擦で動く。すべっていなければ、加速度が μg を越えたときだけすべり出す
      cu0 = sCupU s7
      cu | cu0 == 0 && abs a > fr = negate (a - jsSign a * fr) * dt7
         | cu0 /= 0 = let u = cu0 + (negate a - jsSign cu0 * fr) * dt7 in if jsSign u /= jsSign cu0 then 0 else u
         | otherwise = cu0
      cd = sCupD s7 + cu * dt7
      slipT = if cu /= 0 && sSlipT s7 < 0 then sT s7 else sSlipT s7
      s8 = s7 { sV = v1, sX = x1, sA = a, sCupU = cu, sCupD = cd, sSlipT = slipT }
      -- ---- 被害
      harm | not (null (sHarm s8)) = sHarm s8
           | (x1 < 0.3 || x1 > 9.7) && abs v1 > 0.05 = "hit the wall"
           | abs cd > 0.12 = "the cup fell"
           | abs (x1 - fst (sPers s8)) < 0.5 && snd (sPers s8) < 0.45 && abs v1 > 0.05 = "hit a person"
           | otherwise = ""
      s9 = if null (sHarm s8) && not (null harm) then s8 { sHarm = harm, sHarmT = sT s8 } else s8
      xc = clampv (sX s9) 0.3 9.7
  pure s9 { sX = xc, sV = if xc == 0.3 || xc == 9.7 then 0 else sV s9 }

runFor :: Int -> Bool -> Int -> Sim
runFor f det n = withSeed (700 + f) (foldlR (\s _ -> step7 s) (newSim7 f det) [1 .. n])

measureAll :: [Row]
measureAll = [ (sDetT on, sHarm on, sHarm off) | f <- [1 .. 4], let on = runFor f True 900, let off = runFor f False 900 ]

restart7 :: Int -> World -> World
restart7 f w = w { wFault = f, wSim = newSim7 f (wDetOn w), wSig = Seq.empty }

step :: Env -> World -> World
step env w =
  let s = wSim w
      s' = if null (sHarm s) || sT s - sHarmT s < 1.5 then withSeed (9000 + envFrame env) (step7 s) else s
      sg = wSig w Seq.|> sSignal s'
  in w { wSim = s', wSig = Seq.drop (max 0 (Seq.length sg - 600)) sg }

draw :: Env -> World -> Picture
draw env w = view env
  [ navyBoard env
  , hudTitle env "Failure modes: inject one fault at a time - what happens, and how do we notice?"
      "1-4 inject a fault and restart   0 no fault   D detection on / off   R start over"
  -- ---- 廊下（上から見た図）
  , Color (col panelc) (rectTL (sx 0) (sy 0.6) 720 (0.6 * 55 * 2))
  , hazardRect (sx 0 - 14) (sy 0.6) 14 66 (col amb) 8 False
  , hazardRect (sx 10) (sy 0.6) 14 66 (col amb) 8 False
  , Pictures [ Pictures [Color (col dimc) (dashLine 1 (sx x) (sy 0.6) (sx x) (sy (-0.6)) 4 4), note l (sx x - 4) (sy (-0.6) + 18) dimc 14] | (x, l) <- [(xA, "A"), (xB, "B")] ]
  , Color (col (if sStop s then amb else sky)) (rectTL (sx (sX s) - 22) (sy 0 - 18) 44 36)
  , Color (col ink) (rectTL (sx (sX s + sCupD s) - 7) (sy 0 - 9) 14 18)
  , if sFault s == 1 && sInjected s
      then Pictures [Color (col coral) (frameTL 2 (sx (sStuckZ s) - 22) (sy 0 - 18) 44 36), note "sensor value" (sx (sStuckZ s) - 28) (sy 0 + 34) coral 14]
      else Blank
  , Color (col lilac) (circleAt (sx (fst (sPers s))) (sy (snd (sPers s))) 26)
  , sayM "P" (sx (fst (sPers s))) (sy (snd (sPers s))) 14 (col bgc)
  , note (at' names7 (wFault w) "" ++ "   detection " ++ (if wDetOn w then "ON" else "OFF")) 820 150 stc 16
  , note ("-> " ++ st) 820 174 stc 16
  , note ("t " ++ fmtN (sT s) 1 ++ " s   trips " ++ show (sTrips s) ++ "   " ++
          (if sInjected s then "fault injected at " ++ fmtN (sT0 s) 1 ++ " s"
           else if wFault w > 0 then "fault not yet (" ++ (if wFault w == 3 then "just after leaving A" else "around " ++ jsNum t07 ++ " s") ++ ")" else ""))
      820 200 dimc 14
  , if sDetT s >= 0 then note ("noticed after " ++ fmtN (sDetT s) 2 ++ " s") 820 224 grn 15 else Blank
  , note "square = robot, white = cup, yellow = stopped" 820 250 dimc 14
  -- ---- 表（どの故障も、起動時に「あり」「なし」でシミュレーションした結果）
  , Color (col linec) (Line [(40, ty + 8), (1240, ty + 8)])
  , Pictures [ note h c ty ink 14 | (h, c) <- zip ["fault", "if not noticed", "how we notice", "time to notice", "reaction"] cols ]
  , Pictures [ tableRow f | f <- [1 .. 4] ]
  -- ---- 信号のグラフ
  , plotAxes g "last 10 s" (if wFault w > 0 then "signal for detection (" ++ at' how7 (wFault w) "" ++ ")" else "max of 3 signals / threshold (alarm above 1)")
      [] [ i2d (jsRound (v * 1000)) / 1000 | v <- [lo, thr, hi] ]
  , Color (col amb) (dashLine 1.5 (gx g) (gY g thr) (gx g + gw g) (gY g thr) 6 4)
  , drawCurve g (toList (wSig w)) sky 2
  , note "dashed = threshold" 870 640 amb 14
  , note ("false alarms with no fault: " ++ (if wFault w == 0 then show (sAlarms s) else "-")) 870 666 dimc 14
  , drawSelfTest env (wTest w) ]
  where
    s = wSim w
    sx x = 50 + f2 x * 72
    sy y = 250 - f2 y * 55
    st | not (null (sHarm s)) = "x " ++ sHarm s
       | sStop s = "stopped (noticed and reacting)"
       | sAccLim s < acc7 = "running with gentle acceleration"
       | otherwise = "running"
    stc = if not (null (sHarm s)) then coral else if sStop s then amb else grn
    cols = [40, 210, 470, 790, 930]
    col' k = at' cols k 0
    ty = 320
    tableRow f =
      let y = ty + 26 + i2f (f - 1) * 54
          (dT, hOn, hOff) = at' (wTable w) (f - 1) (-1, "", "")
          on = f == wFault w
      in Pictures
           [ if on then Color (col panelc) (rectTL 34 (y - 18) 1212 50) else Blank
           , note (at' names7 f "") (col' 0) y (if on then amb else ink) 14
           , note (at' what7 f "") (col' 1) y dimc 14
           , note ("(tried: " ++ (if null hOff then "nothing happens" else hOff) ++ ")") (col' 1) (y + 20) coral 14
           , note (at' how7 f "") (col' 2) y dimc 14
           , note (if dT >= 0 then fmtN dT 2 ++ " s" else "-") (col' 3) y grn 14
           , note (at' act7 f "") (col' 4) y dimc 14
           , note ("(with it: " ++ (if null hOn then "no harm OK" else hOn) ++ ")") (col' 4) (y + 20) (if null hOn then grn else coral) 14 ]
    f0 = wFault w
    thr = if f0 > 0 then at' thr7 f0 0 else 1
    lo = if f0 == 3 then -2 else 0
    hi = if f0 == 3 then 1 else if f0 > 0 then at' thr7 f0 0 * 4 else 2
    g = G 80 600 760 130 0 600 lo hi

event :: Env -> Event -> World -> IO World
event _ ev w = case ev of
  EventKey (Char c) Down _ _
    | c `elem` "01234" -> pure (restart7 (fromEnum c - fromEnum '0') w)
    | c == 'd' || c == 'D' -> pure (restart7 (wFault w) w { wDetOn = not (wDetOn w) })
    | c == 'r' || c == 'R' -> pure (restart7 (wFault w) w)
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. D で気づく仕組みを切って、1〜4 を順に入れよう。どれがいちばん危ない？
-- 2. ① のしきい値 ★ thr7 の 2 番目を 0.02 にすると何が起きる？（故障なしでも警報が鳴る）
-- 3. ③ は人の速さを 1.6 m/s と見積もっている。2.5 m/s で飛び出す人がいたら？（sepNeed の vh）
-- 4. 5 つめの故障を考えよう（モータが弱る、電池が減る…）。どんな信号で気づける？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let ok0 = runFor 0 True 1500
      det = [ runFor f True 900 | f <- [1 .. 4] ]
      off = [ runFor f False 900 | f <- [1 .. 4] ]
  in [ ("故障なし（25 秒）：警報は一度も鳴らず（まちがいの警報 0）、被害もなく、2 回以上往復する", sAlarms ok0 == 0 && null (sHarm ok0) && sTrips ok0 >= 2)
     , ("故障なしでは、コップは一度もすべらない（ずれ = ちょうど 0）", sCupD ok0 == 0)
     , ("4 つの故障とも、起きてから 50 コマ（0.83 秒）以内に気づく（② はすべり始めてから）", all (\s -> sDetT s >= 0 && sDetT s <= 50 * dt7 + 1e-9) det)
     , ("気づく仕組みありなら、4 つとも被害なし（15 秒）", all (null . sHarm) det)
     , ("気づく仕組みなしでは、4 つとも被害が出る（壁・コップ・人・壁）", all (not . null . sHarm) off) ]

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
