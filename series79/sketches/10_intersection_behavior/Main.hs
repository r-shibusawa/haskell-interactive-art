-- ============================================
-- 79-10 交差点のふるまい ─ 「止まる・ゆずる・進む」の状態機械（ステートマシン）。一時停止の交差点を下から上へわたる
-- 横から来る車を等速で予測し、「重なる場所（交差点の自分の車線）」にいる時間の窓 [入る, 出る] を計算。自分がいま出たときの窓と、
-- 安全の余裕 M 秒以上はなれていれば進む。進み始めてから相手が急に来たら：重なる場所の手前で止まれるなら強いブレーキ、もう入っていたら急いで出る
-- 操作：スペース 急に来る速い車 / ↑↓ 横の車の速さ / M 安全の余裕 / R 最初から
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortBy)
import Data.Ord (comparing)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

stopY, zone0, zone1 :: Double
stopY = -8                                    -- ★ 停止線の位置（m）
zone0 = -3.5                                  -- ★ 重なる場所（自分の車線の y の範囲、m）
zone1 = 3.5

aGo, aComf, aEmg, vCruise :: Double
aGo = 2.5                                     -- ★ 発進（m/s²）
aComf = 2.5                                   -- ★ ふつうのブレーキ
aEmg = 7                                      -- ★ 強いブレーキ
vCruise = 10                                  -- ★ ふだんの速さ（m/s）

mList :: [Double]
mList = [0.5, 1.5, 3]                         -- ★ 安全の余裕（秒）

waitMin, clen :: Double
waitMin = 1.0                                 -- ★ 停止線で止まる最低の時間（s）
clen = 4.5                                    -- 車の長さ

states :: [String]
states = ["Cruise", "Slow to line", "Stopped", "Check (yield)", "Go", "Hard brake", "Through"]

-- 横の車：向き dir（−1 = 右から左へ）、前の端の位置 x、速さ v、急に来た速い車か
data Cross = Cross { kDir, kX, kV :: !Double, kFast :: !Bool }

-- シミュレーションの状態（自分の車は y と v だけ）
data Sim = Sim
  { sY, sV       :: !Double
  , sCross       :: [Cross]
  , sSt          :: !Int
  , sStT, sT, sNext :: !Double
  , sPasses, sConf :: !Int
  , sMinGap      :: !Double
  , sVisited     :: [Int]
  , sRng         :: !Rng }

data World = World { wSim :: !Sim, wM :: !Int, wVc :: !Double, wTest :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "79-10 Intersection behavior" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \_ _ w -> pure w { wSim = step10 (1 / 60) (at' mList (wM w) 1.5) True (wVc w) (wSim w) }
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World (reset10 10) 1 11 []

reset10 :: Int -> Sim
reset10 sd = Sim (-45) vCruise [] 0 0 0 1 0 0 (1 / 0) [0] (rngOf sd)

setState :: Int -> Sim -> Sim
setState s m = if s /= sSt m then m { sSt = s, sStT = 0, sVisited = sVisited m ++ [s] } else m

-- ---- 時間の窓
-- 横の車が重なる場所（x が −3.5〜0）にいる時間 [入る, 出る]（今から何秒後）
crossWindow :: Cross -> (Double, Double)
crossWindow c =
  let v = max 0.1 (kV c)
  in if kDir c < 0 then (max 0 (kX c / v), (kX c + 3.5 + clen) / v)      -- 右から左へ（前の端 x が減る）
     else (max 0 ((-3.5 - kX c) / v), (clen - kX c) / v)                  -- 左から右へ

-- 速さ v0 から加速度 a（上限 vmax）で距離 d を進む時間
timeToGo :: Double -> Double -> Double -> Double -> Double
timeToGo d v0 a vmax
  | d <= 0 = 0
  | d <= dA = (negate v0 + sqrt (v0 * v0 + 2 * a * d)) / a
  | otherwise = tA + (d - dA) / vmax
  where tA = max 0 ((vmax - v0) / a)
        dA = v0 * tA + 0.5 * a * tA * tA

egoWindow :: Double -> Double -> (Double, Double)
egoWindow y v = (timeToGo (zone0 - y) v aGo vCruise, timeToGo (zone1 + clen - y) v aGo vCruise)

windowsClear :: Double -> Double -> [Cross] -> Double -> Bool
windowsClear y v cars m = let (w0, w1) = egoWindow y v
                          in all (\c -> let (q0, q1) = crossWindow c in q1 < 0 || q1 + m < w0 || q0 > w1 + m) cars

inZoneEgo :: Double -> Bool
inZoneEgo y = y > zone0 && y - clen < zone1

inZoneCar :: Cross -> Bool
inZoneCar c = if kDir c < 0 then kX c < 0 && kX c + clen > -3.5 else kX c > -3.5 && kX c - clen < 0

-- ---- 1 歩：横の車 → 状態機械 → 自分の車
step10 :: Double -> Double -> Bool -> Double -> Sim -> Sim
step10 dt m spawn vCross s0 =
  let s1 = s0 { sT = sT s0 + dt, sStT = sStT s0 + dt }
      s2 = if spawn && sT s1 >= sNext s1
             then let ((c, nx), g) = runWith (sRng s1) $ do
                        u <- rnd
                        let dir = if u < 0.5 then -1 else 1
                        k <- rndRange 0.8 1.2
                        n <- rndRange 2.5 7
                        pure (Cross dir (if dir < 0 then 60 else -63.5) (vCross * k) False, sT s1 + n)
                  in s1 { sCross = sCross s1 ++ [c], sNext = nx, sRng = g }
             else s1
      cs = filter (\c -> kX c > -70 && kX c < 70) [ c { kX = kX c + kDir c * kV c * dt } | c <- sCross s2 ]
      s3 = s2 { sCross = cs }
      y = sY s3
      v = sV s3
      dStop = stopY - y
      (a, s4) = case sSt s3 of
        0 -> (0, if dStop < v * v / (2 * aComf) + 1 then setState 1 s3 else s3)
        1 -> ( if dStop > 0.05 then negate (min aEmg (v * v / (2 * max 0.05 dStop))) else negate aEmg
             , if v < 0.05 then setState 2 s3 { sV = 0 } else s3 )
        2 -> (0, let t = s3 { sV = 0 } in if sStT t >= waitMin then setState 3 t else t)
        3 -> (0, let t = s3 { sV = 0 } in if windowsClear y 0 cs m then setState 4 t else t)
        4 -> let t1 = if not (inZoneEgo y) && y < zone0 && not (windowsClear y v cs 0) && v * v / (2 * aEmg) < zone0 - y - 0.3
                        then setState 5 s3 else s3                  -- 相手が急に来た：重なる場所の手前で止まれるか
             in (aGo, if y - clen > zone1 then setState 6 t1 else t1)
        5 -> (negate aEmg, if v < 0.05 then setState 3 s3 { sV = 0 } else s3)
        6 -> (aGo, if y > 40 then setState 0 s3 { sPasses = sPasses s3 + 1, sY = -45, sV = vCruise } else s3)
        _ -> (0, s3)
      v' = clampv (sV s4 + a * dt) 0 vCruise
      y' = sY s4 + v' * dt
      ez = inZoneEgo y'
      conf = sConf s4 + length [ () | c <- cs, ez && inZoneCar c ]
      mg = foldl' (\g c -> let (q0, _) = crossWindow c in if ez && q0 > 0 then min g q0 else g) (sMinGap s4) cs
  in s4 { sV = v', sY = y', sConf = conf, sMinGap = mg }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Intersection: a stop / yield / go state machine with prediction"
      ("Space a sudden fast car   ^v cross-car speed (now " ++ fmtN (wVc w) 0 ++ " m/s)   M safety margin (now " ++ jsNum m ++ " s)   R restart")
  -- ---- 左：交差点
  , Color (col groundc) (rectTL 30 100 sF sF)
  , Color (col roadc) (Pictures [rectTL (wX vw (-3.5)) 100 (7 * sc) sF, rectTL 30 (wY vw 3.5) sF (7 * sc)])
  , Color (colA 60 laney) (rectTL (wX vw (-3.5)) (wY vw zone1) (3.5 * sc) (7 * sc))
  , Color (col laney) (Pictures [ dashPath 2 8 8 [a, b] | (a, b) <- [ ((wX vw 0, 100), (wX vw 0, wY vw 3.5)), ((wX vw 0, wY vw (-3.5)), (wX vw 0, 100 + sF))
                                                                  , ((30, wY vw 0), (wX vw (-3.5), wY vw 0)), ((wX vw 3.5, wY vw 0), (30 + sF, wY vw 0)) ] ])
  , Color (col edgec) (thickLine 4 (wX vw (-3.5), wY vw stopY) (wX vw 0, wY vw stopY))
  , note "STOP" (wX vw (-3.5) - 48) (wY vw stopY + 5) edgec 14
  , insetDraw 30 100 sF sF (Pictures (
      [ drawVeh vw (vehNew (kX c - kDir c * (clen - vehRear)) (if kDir c < 0 then -1.75 else 1.75) (if kDir c < 0 then pi else 0) 0 wbase) (if kFast c then tailr else (150, 156, 170)) False
      | c <- sCross s ]
      ++ [ drawVeh vw (vehNew (-1.75) (sY s - (clen - vehRear)) (pi / 2) 0 wbase) (if sSt s == 5 then (250, 90, 80) else (120, 216, 150)) False ]))
  , note "Yellow box = conflict zone (my lane meets the cross road)" 30 (100 + sF + 20) dimc 14
  -- ---- 右上：状態機械
  , note "State machine (the current state is lit)" x0 118 ink 15
  , Color (col linec) (Pictures [ arrowLine 1.5 (bx a + bw / 2) (by a + bh / 2)
                                    (bx b + bw / 2 + (if bx a == bx b then 0 else if bx b > bx a then negate bw / 2 else bw / 2))
                                    (by b + bh / 2 + (if by a == by b then 0 else if by b > by a then negate bh / 2 else bh / 2)) 7
                                | (a, b) <- [(0, 1), (1, 2), (2, 3), (3, 4), (4, 5), (5, 3), (4, 6), (6, 0)] ])
  , Pictures [ let on = i == sSt s
               in Pictures [ Color (if on then makeColorI 90 76 30 255 else col panelc) (rectTL (bx i) (by i) bw bh)
                           , Color (col (if on then laney else linec)) (frameTL (if on then 3 else 1) (bx i) (by i) bw bh)
                           , note nm (bx i + 10) (by i + 28) (if on then laney else ink) 14 ]
             | (i, nm) <- zip [0 ..] states ]
  -- ---- 右下：時間の窓
  , plotAxes g "seconds from now" "Zone windows: green = me now, gray/red = cross cars" [0, 2, 4, 6, 8, 10] []
  , Color (colA 200 mint) (rectTL (gX g ew0) (gy g + 10) (gX g ew1 - gX g ew0) 18)
  , Color (colA 60 mint) (rectTL (gX g (ew0 - m)) (gy g + 10) (gX g (ew1 + m) - gX g (ew0 - m)) 18)
  , Pictures [ let (q0, q1) = crossWindow c
                   bad = not (q1 + m < ew0 || q0 > ew1 + m)
               in Color (col (if bad then tailr else dimc)) (rectTL (gX g q0) (gy g + 36 + i2f k * 22) (max 2 (gX g q1 - gX g q0)) 16)
             | (k, c) <- zip [0 :: Int ..] (take 5 (filter (\c -> snd (crossWindow c) > 0) (sCross s))) ]
  , note (if sSt s == 3 then (if windowsClear (sY s) (sV s) (sCross s) m then "Windows do not overlap -> go" else "Windows overlap within " ++ jsNum m ++ " s -> yield and wait")
          else "State: " ++ at' states (sSt s) "?") x0 ty (if sSt s == 5 then tailr else laney) 16
  , note ("Crossings " ++ show (sPasses s) ++ "   frames both in the zone " ++ show (sConf s)) x0 (ty + 26) ink 14
  , note ("Closest pass (time) " ++ (if isFin (sMinGap s) then fmtN (sMinGap s) 1 ++ " s" else "-")) x0 (ty + 46) ink 14
  , note "Stopping distance = v^2 / (2 x braking)" x0 (ty + 72) dimc 14
  , note ("now " ++ fmtN (sV s) 1 ++ " m/s -> normal " ++ fmtN (sV s ** 2 / (2 * aComf)) 1 ++ " m, hard " ++ fmtN (sV s ** 2 / (2 * aEmg)) 1 ++ " m") x0 (ty + 92) dimc 14
  , drawSelfTest env (wTest w) ]
  where
    s = wSim w
    m = at' mList (wM w) 1.5
    sD = min (realToFrac (envH env) - 145) (realToFrac (envW env) - 560) :: Double
    sF = f2 sD
    sc = f2 (sD / 70)
    vw = VW (30 + sD / 2) (100 + sD / 2) (sD / 70)
    x0 = 30 + sF + 40
    w0 = envW env - x0 - 30
    pos = [(0, 0), (1, 0), (2, 0), (2, 1), (1, 1), (1, 2), (0, 1)] :: [(Float, Float)]
    bw = (w0 - 40) / 3
    bh = 44
    bx i = x0 + fst (at' pos i (0, 0)) * (bw + 20)
    by i = 132 + snd (at' pos i (0, 0)) * (bh + 26)
    g = G (x0 + 30) 380 (w0 - 40) 150 0 10 0 1
    (ew0, ew1) = if sSt s >= 2 && sSt s <= 3 then egoWindow (sY s) (sV s) else egoWindow stopY 0
    ty = gy g + gh g + 50

event :: Env -> Event -> World -> IO World
event _ ev w = case ev of
  EventKey (SpecialKey KeySpace) Down _ _ -> pure w { wSim = (wSim w) { sCross = sCross (wSim w) ++ [Cross (-1) 45 18 True] } }
  EventKey (SpecialKey KeyUp) Down _ _ -> pure w { wVc = min 18 (wVc w + 1) }
  EventKey (SpecialKey KeyDown) Down _ _ -> pure w { wVc = max 4 (wVc w - 1) }
  EventKey (Char c) Down _ _
    | c == 'm' || c == 'M' -> pure w { wM = (wM w + 1) `mod` length mList }
    | c == 'r' || c == 'R' -> pure w { wSim = reset10 10 }
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 自分の車が「Check (yield)」で待っている間、右下の窓の図はどう動く？ 進むのは窓がどうなったとき？
-- 2. 車が進み始めた直後にスペース（急に来る速い車）。強いブレーキになる？ もう重なる場所に入っていたら？
-- 3. M で余裕を 0.5 秒にすると待つ時間は短くなる。でも、すれ違いの近さはどうなる？
-- 4. 「確認」で相手が止まってゆずってくれる場合を考えて、状態を 1 つ足してみよう（states と step10 の case に足す）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let brakeLoop (v, d) = if v > 0 then let v1 = max 0 (v - 3 / 600) in brakeLoop (v1, d + (v + v1) / 2 / 600) else d
      d = brakeLoop (12, 0)
      (w0, w1) = crossWindow (Cross (-1) 20 10 False)
      run n spawn s = foldl' (\t _ -> step10 (1 / 60) 1.5 spawn 11 t) s [1 .. n :: Int]
      sA = run (15 * 60) False (reset10 1)
      idx st = maybe (-1) id (lookup st (zip (sVisited sA) [0 :: Int ..]))   -- indexOf（最初の位置、なければ −1）
      order = and [ idx b > idx a | (a, b) <- zip [0, 1, 2, 3, 4] [1, 2, 3, 4, 6] ]
      -- 横の車が 1 台来るとき
      loopB (t, egoIn, carOut) _ =
        let t' = step10 (1 / 60) 1.5 False 11 t
            ei = if egoIn < 0 && inZoneEgo (sY t') then sT t' else egoIn
            co = case sCross t' of
                   (c : _) | carOut < 0 && kX c + 3.5 + clen < 0 -> sT t'
                   _ -> carOut
        in (t', ei, co)
      (_, egoInB, carOutB) = foldl' loopB ((reset10 1) { sCross = [Cross (-1) 60 10 False] }, -1, -1) [1 .. 15 * 60 :: Int]
      sC = run (30 * 60) True (reset10 3)
      loopD (t, sy) _ = let t' = step10 (1 / 60) 1.5 False 11 t
                        in (t', if sSt t' == 3 && isNothing' sy then Just (sY t') else sy)
      isNothing' = maybe True (const False)
      (_, stopAt) = foldl' loopD ((reset10 1) { sY = -11, sV = 5, sSt = 4, sCross = [Cross (-1) 14 14 False] }, Nothing) [1 .. 4 * 60 :: Int]
  in [ ("止まれる距離：12 m/s から 3 m/s² のブレーキ → v²/(2a) = 24 m（数値で < 1 cm）", abs (d - 24) < 0.01)
     , ("時間の窓の手計算：右 20 m・10 m/s → [2.0, 2.8] 秒", near w0 2 1e-12 && near w1 2.8 1e-12)
     , ("発進の時間：止まった所から 2.5 m/s² で 4.5 m → √(2 × 4.5 / 2.5) 秒", near (timeToGo 4.5 0 2.5 10) (sqrt (9 / 2.5)) 1e-12)
     , ("横の車がいないとき：走行 → 減速 → 停止 → 確認 → 進む → 通過 の順で、15 秒以内にわたる", order && sPasses sA >= 1)
     , ("横の車が来るとき：その車が重なる場所を出てから入る（ゆずる）", carOutB > 0 && egoInB > carOutB)
     , ("ランダムな横の車で 30 秒：重なる場所に同時にいることがない", sConf sC == 0 && sPasses sC >= 1)
     , ("進み始めてから速い車が急に来た：強いブレーキで重なる場所の手前に止まる", maybe False (< zone0) stopAt) ]

-- ==================================================
-- ここから下は「自動運転の道具」（中身は読まなくても OK。消さないでね）
-- 画面の座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 地面の座標はメートルで y は上が +（wX, wY で画面へ）
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（夜の高速道路：アスファルトの濃い灰色、白い文字、車線の黄色、テールランプの赤）
type RGB = (Float, Float, Float)

bgc, ink, laney, tailr, headc, mint, lilac, orng, dimc, panelc, linec, roadc, edgec, groundc :: RGB
bgc = (34, 36, 40)                            -- 背景（夜のアスファルト）
ink = (236, 236, 230)                         -- 文字（白）
laney = (246, 198, 56)                        -- 車線の黄色
tailr = (238, 70, 64)                         -- テールランプの赤
headc = (120, 196, 246)                       -- ヘッドライトの水色
mint = (120, 216, 150)
lilac = (184, 160, 240)
orng = (246, 146, 60)
dimc = (150, 152, 160)
panelc = (48, 51, 57)
linec = (84, 88, 98)
roadc = (62, 65, 71)
edgec = (214, 214, 206)
groundc = (26, 29, 32)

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

f2 :: Double -> Float                         -- 描くときの Float（NaN は 0、大きすぎる数ははさむ）
f2 v = if isFin v then realToFrac (clampv v (-1e7) 1e7) else 0

i2f :: Int -> Float
i2f = fromIntegral

i2d :: Int -> Double
i2d = fromIntegral

-- JavaScript の Math.round（.5 は大きいほうへ）と Math.floor・Math.ceil
jsRound :: Double -> Int
jsRound v = let r = floorI v in if v - i2d r >= 0.5 then r + 1 else r

floorI :: Double -> Int
floorI v = if isNaN v || isInfinite v then 0 else floor (clampv v (-1e15) 1e15)

ceilI :: Double -> Int
ceilI v = negate (floorI (negate v))

-- Math.max・Math.min と同じく NaN が混じったら NaN
maxN, minN :: Double -> Double -> Double
maxN a b = if isNaN a || isNaN b then 0 / 0 else max a b
minN a b = if isNaN a || isNaN b then 0 / 0 else min a b

-- JavaScript の a % b（割った余り。符号は a と同じ。丸めの誤差なしで計算）
jsMod :: Double -> Double -> Double
jsMod a b
  | not (isFin a) || isNaN b || b == 0 = 0 / 0
  | isInfinite b = a
  | abs a < abs b = a
  | abs a < 2 * abs b = if a > 0 then a - abs b else a + abs b      -- ちょうど引ける（丸めなし）
  | otherwise = let ra = toRational a
                    rb = toRational b
                    q = truncate (ra / rb) :: Integer
                in fromRational (ra - rb * fromIntegral q)

-- 角度を −π〜π に（p5.js 版の wrapAng と同じ計算）
wrapAng :: Double -> Double
wrapAng a0
  | not (isFin a0) = 0
  | otherwise = let a = jsMod (a0 + pi) (2 * pi)
                    a' = if a < 0 then a + 2 * pi else a
                in a' - pi

toDeg :: Double -> Double
toDeg a = a * 180 / pi

-- Math.hypot(a, b)（JavaScript エンジンと同じ計算：大きいほうで割ってから足す）
hypot :: Double -> Double -> Double
hypot a b
  | isInfinite a || isInfinite b = 1 / 0
  | isNaN a || isNaN b = 0 / 0
  | mx == 0 = 0
  | otherwise = let p = a / mx
                    q = b / mx
                in sqrt (p * p + q * q) * mx
  where mx = max (abs a) (abs b)

-- Math.sign
signum' :: Double -> Double
signum' v = if v > 0 then 1 else if v < 0 then -1 else v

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

-- 4 つのリストを並べて f をかける
zipWith4' :: (a -> b -> c -> d -> e) -> [a] -> [b] -> [c] -> [d] -> [e]
zipWith4' f (a : as) (b : bs) (c : cs) (d : ds) = f a b c d : zipWith4' f as bs cs ds
zipWith4' _ _ _ _ _ = []

-- いちばん小さい・大きい値の番号（同点なら小さい番号。p5.js 版の argMin・argMax）
argMin, argMax :: [Double] -> Int
argMin xs = fst (foldl' (\(bi, bv) (i, v) -> if v < bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))
argMax xs = fst (foldl' (\(bi, bv) (i, v) -> if v > bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))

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

-- ---- 地面の座標（メートル、y は上が +）→ 画面。VW { 原点の画面の位置 cx cy, 1 m あたりの画素 sc }
data VW = VW { vcx, vcy, vsc :: !Double }

wX :: VW -> Double -> Float
wX vw x = f2 (vcx vw + x * vsc vw)

wY :: VW -> Double -> Float
wY vw y = f2 (vcy vw - y * vsc vw)

wP :: VW -> (Double, Double) -> (Float, Float)
wP vw (x, y) = (wX vw x, wY vw y)

-- ワールド座標の点列を折れ線で（2 点以上のときだけ。al = 透明度）
wPath :: VW -> [(Double, Double)] -> RGB -> Float -> Float -> Picture
wPath vw pts c sw al = Color (colA al c) (polyline sw (map (wP vw) pts))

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

-- 種 s から始めて結果だけ（p5.js 版の rngPush(s) … rngPop() と同じく、外の列は変わらない）
withSeed :: Int -> R a -> a
withSeed s m = fst (runR m (rngOf s))

-- 乱数の列 g で計算して、(結果, 進んだ列)
runWith :: Rng -> R a -> (a, Rng)
runWith g m = runR m g

-- rngPush(s) … rngPop()：種 s の列で計算して、終わったら元の列に戻す
pushSeed :: Int -> R a -> R a
pushSeed s m = R (\g -> (withSeed s m, g))

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\(Rng s) -> let a = s + 0x6d2b79f5 in (rndOut a, Rng a))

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

-- ---- 運動学の自転車モデル：前の 2 輪を 1 輪、後ろの 2 輪を 1 輪にまとめた車。位置 (x, y) は後ろの車軸のまん中
--   dx/dt = v cos θ、dy/dt = v sin θ、dθ/dt = v tan δ / L（δ = 前輪の角度、L = ホイールベース = 前後の車軸の距離）
wbase, dmax, drate, vehLen, vehWid, vehRear :: Double
wbase = 2.7                                   -- ★ ホイールベース L（m）
dmax = 0.6                                    -- ★ 前輪の最大の角度（rad、約 34°）
drate = 1.2                                   -- ★ ハンドルを切る速さの上限（rad/s）
vehLen = 4.5                                  -- 車体の長さ・幅・後ろの車軸から後ろの端まで（m）
vehWid = 1.8
vehRear = 0.9

-- 車：位置 (x, y)、向き th、速さ v、前輪の角度 dl、ホイールベース l、ハンドルの遅れ tau、コースのどこの近くか（hint, hintF。−1 = 知らない）
data Veh = Veh { cX, cY, cTh, cV, cDl, cL, cTau :: !Double, cHint, cHintF :: !Int }

vehNew :: Double -> Double -> Double -> Double -> Double -> Veh
vehNew x y th v l = Veh x y th v 0 (if l == 0 then wbase else l) 0 (-1) (-1)

bikeDeriv :: Double -> (Double, Double, Double, Double) -> Double -> (Double, Double, Double)
bikeDeriv l (_, _, th, v) dl = (v * cos th, v * sin th, v * tan dl / l)

-- 1 歩：ハンドルの指令 dcmd に、遅れ tau と速さの上限つきで近づけ、RK4 で進める（速さは vmin〜vmax）
vehStepV :: Double -> Double -> Double -> Double -> Double -> Veh -> Veh
vehStepV dcmd acc dt vmin vmax c =
  let tgt = clampv dcmd (negate dmax) dmax
      want = if cTau c > 0 then cDl c + (tgt - cDl c) * min 1 (dt / cTau c) else tgt
      dl = clampv (cDl c + clampv (want - cDl c) (negate drate * dt) (drate * dt)) (negate dmax) dmax
      s = (cX c, cY c, cTh c, cV c)
      add (p0, p1, p2, p3) (k0, k1', k2', _) h = (p0 + k0 * h, p1 + k1' * h, p2 + k2' * h, p3)
      d3 (a, b, e) = (a, b, e, 0 :: Double)
      k1 = bikeDeriv (cL c) s dl
      k2 = bikeDeriv (cL c) (add s (d3 k1) (dt / 2)) dl
      k3 = bikeDeriv (cL c) (add s (d3 k2) (dt / 2)) dl
      k4 = bikeDeriv (cL c) (add s (d3 k3) dt) dl
      comb f = dt / 6 * (f k1 + 2 * f k2 + 2 * f k3 + f k4)
      x = cX c + comb (\(a, _, _) -> a)
      y = cY c + comb (\(_, b, _) -> b)
      th = wrapAng (cTh c + comb (\(_, _, e) -> e))
      v = clampv (cV c + acc * dt) vmin vmax
      c' = c { cDl = dl, cX = x, cY = y, cTh = th, cV = v }
  in if not (isFin x) || not (isFin y) then c' { cX = 0, cY = 0, cV = 0 } else c'

-- 速さの範囲を決めないとき（−5〜40 m/s）
vehStep :: Double -> Double -> Double -> Veh -> Veh
vehStep dcmd acc dt = vehStepV dcmd acc dt (-5) 40

frontOf :: Veh -> (Double, Double)           -- 前の車軸のまん中
frontOf c = (cX c + cL c * cos (cTh c), cY c + cL c * sin (cTh c))

turnRadius :: Double -> Double -> Double     -- 後ろの車軸が描く円の半径
turnRadius l dl = if abs dl < 1e-9 then 1 / 0 else l / tan (abs dl)

-- 上から見た車（ロゴなどは描かない、ただの箱）。ghost なら半透明
drawVeh :: VW -> Veh -> RGB -> Bool -> Picture
drawVeh vw c (cr, cg, cb) ghost =
  Translate (wX vw (cX c)) (wY vw (cY c)) (rotP5 (f2 (negate (cTh c))) (Pictures (tyres ++ body)))
  where
    s = f2 (vsc vw)
    al = if ghost then 110 else 255 :: Float
    l = f2 (cL c)
    len = max (f2 vehLen) (l + 1.6)
    r0 = negate (f2 vehRear)
    w = f2 vehWid
    tyres = [ Color (colA al (16, 16, 18)) (Translate (px * s) (sy * w * 0.42 * s) (rotP5 ang (rectTL (-0.36 * s) (-0.12 * s) (0.72 * s) (0.24 * s))))
            | (px, ang) <- [(0, 0), (l, negate (f2 (cDl c)))], sy <- [-1, 1] ]
    body = [ Color (colA al (cr, cg, cb)) (rectTL (r0 * s) (negate w / 2 * s) (len * s) (w * s))
           , Color (colA (al * 0.6) (0, 0, 0)) (frameTL 1 (r0 * s) (negate w / 2 * s) (len * s) (w * s))
           , Color (colA (al * 0.7) (20, 26, 34)) (rectTL ((l - 0.2) * s) (negate w * 0.4 * s) (0.7 * s) (w * 0.8 * s))   -- 前の窓
           , Color (colA al tailr) (Pictures [rectTL (r0 * s) (negate w * 0.45 * s) (0.18 * s) (0.4 * s), rectTL (r0 * s) (w * 0.05 * s) (0.18 * s) (0.4 * s)])   -- テールランプ
           , Color (colA al (250, 246, 220)) (Pictures [rectTL ((r0 + len - 0.16) * s) (negate w * 0.45 * s) (0.16 * s) (0.36 * s), rectTL ((r0 + len - 0.16) * s) (w * 0.09 * s) (0.16 * s) (0.36 * s)]) ]

-- ---- グラフの道具：G { 左上 x y, 幅 w, 高さ h, x の範囲 x0〜x1, y の範囲 y0〜y1 }
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX :: G -> Double -> Float
gX g v = gx g + f2 (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g

gY :: G -> Double -> Float
gY g v = gy g + gh g - f2 (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

-- 枠と目盛り（目盛りの数は有効数字 4 桁）、0 の線、x 軸と y 軸の名前
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures
  [ Color (col panelc) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Color (col linec) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , Pictures [ sayT (precN 4 v) (gX g v) (gy g + gh g + 4) 14 (col dimc) True | v <- xt ]
  , Pictures [ sayRM (precN 4 v) (gx g - 5) (gY g v) 14 (col dimc) | v <- yt ]
  , if gy0 g < 0 && gy1 g > 0 then Color (col linec) (Line [(gx g, gY g 0), (gx g + gw g, gY g 0)]) else Blank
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

-- 凡例：items = [(色, 名前)]
legend :: Float -> Float -> [(RGB, String)] -> Picture
legend x y items = Pictures [ Pictures [ Color (col c) (rectTL x (yy - 5) 16 10), sayLM s (x + 22) yy 14 (col ink) ] | (k, (c, s)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]

-- 矢印（太さ wt、先の大きさ hs）
arrowLine :: Float -> Float -> Float -> Float -> Float -> Float -> Picture
arrowLine wt x1 y1 x2 y2 hs =
  let l0 = hyp (x2 - x1) (y2 - y1)
      l = if l0 == 0 || isNaN l0 then 1 else l0
      ux = (x2 - x1) / l
      uy = (y2 - y1) / l
  in Pictures [ lineW wt (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
              , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ]

-- 学習曲線（縦は対数）
lossPlot :: G -> [Double] -> RGB -> String -> Picture
lossPlot g hist c lab =
  let good = [ v | v <- hist, v > 0, isFin v ]
      (lo, hi) = if null good then (0.01, 1) else (minimum good, maximum good)
      l0 = floorI (logBase 10 lo)
      l1 = max (l0 + 1) (ceilI (logBase 10 hi))
      gg = g { gx0 = 0, gx1 = max 10 (i2d (length hist)), gy0 = i2d l0, gy1 = i2d l1 }
  in Pictures
       [ plotAxes gg "training steps" (if null lab then "loss (log)" else lab) [0, gx1 gg] []
       , Pictures [ sayRM ("1e" ++ show e) (gx g - 4) (gY gg (i2d e)) 14 (col dimc) | e <- [l0 .. l1] ]
       , drawCurve gg (map (\v -> logBase 10 (maxN v 1e-12)) hist) c 2 ]

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- p5.js の rotate(a)（y が下向きの画面で、時計回りに a ラジアン）
rotP5 :: Float -> Picture -> Picture
rotP5 a = Rotate (negate (a * 180 / pi))

-- 画面の文字は ASCII だけ（∞ や − などは近い ASCII に直す）
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '∞' -> "inf"; '−' -> "-"; '×' -> "x"; '≈' -> "~"; '≤' -> "<="; '≥' -> ">="; '→' -> "->"; '←' -> "<-"
          '·' -> "."; '…' -> "..."; '✓' -> "OK"; '✗' -> "x"; 'π' -> "pi"; 'α' -> "alpha"; 'β' -> "b"; 'θ' -> "theta"
          'ω' -> "omega"; 'τ' -> "tau"; 'Δ' -> "d"; '°' -> " deg"; '²' -> "^2"; '³' -> "^3"; 'μ' -> "mu"; '±' -> "+-"
          'σ' -> "s"; 'φ' -> "phi"; 'ψ' -> "psi"; 'ε' -> "eps"; 'γ' -> "gamma"; 'λ' -> "lambda"; 'η' -> "eta"
          'Σ' -> "sum "; '√' -> "sqrt"; '≠' -> "!="; '↑' -> "^"; '↓' -> "v"; 'δ' -> "delta"; 'Π' -> "prod "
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

-- 中心 (x, y)、直径 d の点線の輪（太さ wt、線 on、すき間 off）
dashCircle :: Float -> Float -> Float -> Float -> Float -> Float -> Picture
dashCircle x y d wt on off =
  let r = max 0 d / 2
      k = max 24 (min 720 (ceiling (r * 2 * pi / 4))) :: Int
  in dashPath wt on off [ (x + r * cos t, y + r * sin t) | i <- [0 .. k], let t = 2 * pi * i2f i / i2f k ]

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

-- パネル（p5.js 版の角の丸い長方形）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Pictures [Color (col panelc) (rectTL x y w h), Color (col linec) (frameTL 1 x y w h)]

-- 左上の見出しと操作の説明（説明は幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (say t 30 38 22 (col ink) : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])

-- 点線の折れ線（太さ wt、線 on、すき間 off ピクセル）
dashPath :: Float -> Float -> Float -> [(Float, Float)] -> Picture
dashPath wt on off pts = Pictures (go 0 (zip pts (drop 1 pts)))
  where
    per = max 1 (on + off)
    go _ [] = []
    go ph (((x1, y1), (x2, y2)) : rest) =
      let l = hyp (x2 - x1) (y2 - y1)
          pieces = [ lineW wt (lerpP a) (lerpP b)
                   | k <- [0 .. ceiling ((l + ph) / per) :: Int]
                   , let s0 = i2f k * per - ph
                   , let a = max 0 s0
                   , let b = min l (s0 + on)
                   , b > a ]
          lerpP s = if l <= 0 then (x1, y1) else (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)
          ph' = let q = ph + l in q - per * i2f (floor (q / per) :: Int)
      in pieces ++ go ph' rest

-- ---- 四角の中だけに描く（p5.js 版の insetDraw。はみ出した部分を切りとる）
-- 絵の中の多角形・線・円を、画面の長方形 (x, y, w, h) で切る。文字は置く点が中にあるときだけ
insetDraw :: Float -> Float -> Float -> Float -> Picture -> Picture
insetDraw x y w h = clipGo (1, 0, 0, 1, 0, 0)
  where
    -- いまの座標 → 画面の座標 の変換 (a, b, c, d, e, f)：X = a u + b v + e、Y = c u + d v + f
    toS (a, b, c, d, e, f) (u, v) = (a * u + b * v + e, c * u + d * v + f)
    inside (px, py) = px >= x && px <= x + w && py >= y && py <= y + h
    clipGo m pic = case pic of
      Blank -> Blank
      Color c p -> Color c (clipGo m p)
      Pictures ps -> Pictures (map (clipGo m) ps)
      Translate tx ty p -> Translate tx ty (clipGo (comp m (1, 0, 0, 1, tx, ty)) p)
      Rotate deg p -> let r = deg * pi / 180 in Rotate deg (clipGo (comp m (cos r, sin r, negate (sin r), cos r, 0, 0)) p)
      Scale sx sy p -> Scale sx sy (clipGo (comp m (sx, 0, 0, sy, 0, 0)) p)
      Polygon ps -> polyIn m ps
      Line ps -> lineIn m ps
      Circle r -> lineIn m (circPts r)
      ThickCircle r wt -> if wt <= 0 then lineIn m (circPts r) else
        let o = circPts (r + wt / 2); i = circPts (max 0 (r - wt / 2))
        in Pictures (zipWith4' (\p1 p2 p3 p4 -> polyIn m [p1, p2, p3, p4]) o (drop 1 o) (drop 1 i) i)
      _ -> if inside (toS m (0, 0)) then pic else Blank
    comp (a, b, c, d, e, f) (a2, b2, c2, d2, e2, f2') = (a * a2 + b * c2, a * b2 + b * d2, c * a2 + d * c2, c * b2 + d * d2, a * e2 + b * f2' + e, c * e2 + d * f2' + f)
    circPts r = [ (r * cos t, r * sin t) | i <- [0 .. 48 :: Int], let t = 2 * pi * i2f i / 48 ]
    -- 多角形：画面の座標で切ってから、いまの座標に戻す
    polyIn m ps =
      let sp = map (toS m) ps
      in if all inside sp then Polygon ps else
           let cl = foldl' clipEdge sp [ (\(px, _) -> px >= x, \p q -> cross p q 0 x), (\(px, _) -> px <= x + w, \p q -> cross p q 0 (x + w))
                                       , (\(_, py) -> py >= y, \p q -> cross p q 1 y), (\(_, py) -> py <= y + h, \p q -> cross p q 1 (y + h)) ]
           in if length cl < 3 then Blank else Polygon (map (fromS m) cl)
    clipEdge pts (inP, isect) = if null pts then [] else
      concat [ if inP q then (if inP p then [q] else [isect p q, q]) else (if inP p then [isect p q] else [])
             | (p, q) <- zip (last pts : pts) pts ]
    cross (x1, y1) (x2, y2) axis v =
      let t = if axis == (0 :: Int) then (v - x1) / (x2 - x1) else (v - y1) / (y2 - y1)
          t' = if isNaN t || isInfinite t then 0 else t
      in (x1 + (x2 - x1) * t', y1 + (y2 - y1) * t')
    -- 線：線分ごとに切る
    lineIn m ps =
      let sp = map (toS m) ps
      in if all inside sp then Line ps else
           Pictures [ Line [fromS m a, fromS m b] | (p, q) <- zip sp (drop 1 sp), Just (a, b) <- [clipSeg p q] ]
    clipSeg (x1, y1) (x2, y2) =
      let dx = x2 - x1
          dy = y2 - y1
          edges = [(negate dx, x1 - x), (dx, x + w - x1), (negate dy, y1 - y), (dy, y + h - y1)]
          st Nothing _ = Nothing
          st (Just (t0, t1)) (p, q)
            | p == 0 = if q < 0 then Nothing else Just (t0, t1)
            | p < 0 = let r = q / p in if r > t1 then Nothing else Just (max t0 r, t1)
            | otherwise = let r = q / p in if r < t0 then Nothing else Just (t0, min t1 r)
      in case foldl' st (Just (0, 1)) edges of
           Just (t0, t1) | t1 > t0 -> Just ((x1 + t0 * dx, y1 + t0 * dy), (x1 + t1 * dx, y1 + t1 * dy))
           _ -> Nothing
    -- 画面の座標 → いまの座標（逆の変換）
    fromS (a, b, c, d, e, f) (px, py) =
      let det = a * d - b * c
          u = px - e
          v = py - f
      in if det == 0 then (0, 0) else ((d * u - b * v) / det, (a * v - c * u) / det)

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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col mint else col tailr)
