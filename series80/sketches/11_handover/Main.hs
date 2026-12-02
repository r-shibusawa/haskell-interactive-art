-- ============================================
-- 80-11 物を手渡す ─ 横から見た図。ロボットの腕（左）が持っている物を、人の手（右から伸びてくる）に渡す。
-- ロボットは手の位置を毎コマ見て、最近 12 コマに直線を当てはめて（最小二乗）速度を求め、少し先の手の位置を予測する。
-- 予測した手の位置に「腕が間に合ういちばん早い時刻」の点を受け渡しの点にして、そこへ向かう
-- はなす決まり：① 早すぎ（自分が点に着いたらはなす）② 遅すぎ（手が 1.5 秒止まってからはなす）③ 合わせる（手が物にふれて 0.2 秒止まったらはなす）
-- 操作：1 2 3 はなす決まり / A 自動の人 ⇔ マウス（マウスを押している間 = にぎる）/ スペース 次の人 / R 記録を消す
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

l1h, l2h, vr11 :: Double
l1h = 0.45                                    -- ★ 腕の長さ（m）
l2h = 0.4
vr11 = 0.45                                   -- ★ 腕の先の速さの上限（m/s）

r0, h0 :: V2
r0 = (0.3, 0.25)                              -- 腕の先の待つ位置（m、根元が原点）
h0 = (1.35, 0.05)                             -- 人の手のふだんの位置

nfit :: Int
nfit = 12                                     -- ★ 速度を求めるコマ数

gripD :: Double
gripD = 0.02                                  -- ★ 「手が物にふれた」とみなす距離（m）

rules :: [String]
rules = ["1 too early: release on arrival", "2 too late: release after 1.5 s still", "3 matched: touched + still 0.2 s"]

ruleShort :: Int -> String
ruleShort r = at' ["1 too early", "2 too late", "3 matched"] r ""

-- 物を持っているのは：ロボット / 人の手 / だれも（落ちる）
data Held = HRobot | HHand | HNone deriving Eq

data Outcome = Success | Dropped | Tug deriving (Eq, Show)

outName :: Outcome -> String
outName o = case o of
  Success -> "success"
  Dropped -> "dropped"
  Tug -> "tug of war"

-- 自動の人の予定：手を伸ばす先、出す時刻、かかる時間、待てる時間
data PPlan = PPlan { ppH1 :: !V2, ppTs, ppDur, ppPat :: !Double }

data Tr = Tr
  { sRule :: !Int, sPlan :: !PPlan, sT :: !Double, sHand :: !V2, sHist :: Seq.Seq (Double, Double, Double)
  , sGrip, sObj :: !V2, sHeld :: !Held, sMeet :: !V2, sStill :: !Double, sOut :: Maybe Outcome
  , sWaitT, sRetract :: !Double, sRetractFrom :: !V2, sObjV :: !Double, sGripping, sLogged :: !Bool }

data World = World
  { wRule  :: !Int
  , wAuto  :: !Bool
  , wTr    :: Tr
  , wNo    :: !Int
  , wLog   :: [(Int, Outcome, Double)]
  , wStats :: [[Int]]                         -- 決まりごとの (成功, 落とした, 引っぱり合い)
  , wTest  :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "80-11 Handover" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \env _ w -> pure (step env w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = newTrial11 (World 2 True (newTrialState11 2 (personPlan 1)) 0 [] zeros [])

zeros :: [[Int]]
zeros = replicate 3 [0, 0, 0]

-- 人の手らしい、なめらかな動き（最小躍度）
minJerk :: V2 -> V2 -> Double -> V2
minJerk (ax, ay) (bx, by) s0 =
  let s = clampv s0 0 1
      k = 10 * s ** 3 - 15 * s ** 4 + 6 * s ** 5
  in (ax + (bx - ax) * k, ay + (by - ay) * k)

personPlan :: Int -> PPlan
personPlan seed = withSeed seed $ do
  hx <- rndRange 0.55 0.75
  hy <- rndRange 0.2 0.42
  ts <- rndRange 0.3 0.8
  dur <- rndRange 0.9 1.4
  pure (PPlan (hx, hy) ts dur 0.8)

newTrialState11 :: Int -> PPlan -> Tr
newTrialState11 rule plan = Tr rule plan 0 h0 Seq.empty r0 r0 HRobot r0 0 Nothing 0 (-1) h0 0 False False

-- 最近のコマの (時刻, 位置) に直線を当てはめる：傾き = 速度（最小二乗）
fitVel :: [(Double, Double, Double)] -> V2
fitVel hist =
  let n = i2d (length hist)
      (mt, mx, my) = foldl' (\(a, b, c) (t, x, y) -> (a + t / n, b + x / n, c + y / n)) (0, 0, 0) hist
      (stt, stx, sty) = foldl' (\(a, b, c) (t, x, y) -> (a + (t - mt) ** 2, b + (t - mt) * (x - mx), c + (t - mt) * (y - my))) (0, 0, 0) hist
  in if length hist < 2 then (0, 0) else if stt > 1e-12 then (stx / stt, sty / stt) else (0, 0)

-- 腕が届く点に直す
reachable :: V2 -> V2
reachable (px, py) =
  let r = hypot px py
      rr = clampv r 0.12 (l1h + l2h - 0.02)
  in if r < 1e-9 then (rr, 0) else ((px * rr) / r, maxN 0.02 ((py * rr) / r))

-- 予測した手の位置 hand + vel·τ に、腕が τ 以内に着ける いちばん小さい τ（1/60 秒きざみ）
meetPoint :: V2 -> V2 -> V2 -> (V2, Double)
meetPoint (hx, hy) (vx, vy) (gx', gy') =
  headOr (reachable (hx, hy), 3)
    [ (q, tau) | k <- [0 .. 180 :: Int], let tau = i2d k / 60, let q@(qx, qy) = reachable (hx + vx * tau, hy + vy * tau), hypot (qx - gx') (qy - gy') / vr11 <= tau ]

-- 自動の人：手を伸ばす → 待つ → 物をもらったら（あきらめたら）引っこめる
handTarget :: Tr -> V2
handTarget s =
  let p = sPlan s
  in if sRetract s >= 0 then minJerk (sRetractFrom s) h0 ((sT s - sRetract s) / 0.8)
     else minJerk h0 (ppH1 p) ((sT s - ppTs p) / ppDur p)

step11 :: Tr -> V2 -> Bool -> Tr
step11 s0 handPos@(hx, hy) gripping =
  let t = sT s0 + 1 / 60
      (ox, oy) = sHand s0
      hist = let h1 = sHist s0 Seq.|> (t, hx, hy) in if Seq.length h1 > nfit then Seq.drop 1 h1 else h1
      vel = fitVel (toList hist)
      sp = hypot (hx - ox) (hy - oy) * 60
      s = s0 { sT = t, sHand = handPos, sGripping = gripping, sHist = hist }
  in case sHeld s of
       HRobot ->
         let (mq, _) = if sp < 0.05 then (reachable handPos, 0) else meetPoint handPos vel (sGrip s)
             (gx', gy') = sGrip s
             dx = fst mq - gx'
             dy = snd mq - gy'
             d = hypot dx dy
             stepL = min d (vr11 / 60)
             grip = if t > ppTs (sPlan s) && d > 1e-9 then (gx' + (dx / d) * stepL, gy' + (dy / d) * stepL) else sGrip s
             obj@(bx, by) = grip
             touch = hypot (hx - bx) (hy - by) < gripD && gripping
             still = if touch && sp < 0.08 then sStill s + 1 / 60 else 0
             waitT = if touch then sWaitT s + 1 / 60 else sWaitT s
             rel0 = case sRule s of
               0 -> t > ppTs (sPlan s) + 0.3 && d < 0.01
               1 -> still >= 1.5
               _ -> still >= 0.2
             tug = sRule s == 1 && touch && sRetract s >= 0 && hypot (hx - fst grip) (hy - snd grip) > 0.01
             out0 = if tug then Just Tug else sOut s
             release = rel0 || tug
             s1 = s { sMeet = mq, sGrip = grip, sObj = obj, sStill = still, sWaitT = waitT, sOut = out0 }
         in if not release then s1
            else if touch || out0 /= Nothing then s1 { sHeld = HHand, sOut = Just (maybe Success id out0) }
            else s1 { sHeld = HNone, sOut = Just Dropped }
       HHand -> s { sObj = handPos }
       HNone ->
         let v = sObjV s - 9.8 / 60
         in s { sObjV = v, sObj = (fst (sObj s), maxN (-0.35) (snd (sObj s) + v / 60)) }

-- 自動の人の 1 コマ（もらったら、または待ちくたびれたら引っこめる）
autoStep :: Tr -> Tr
autoStep s0 =
  let p = sPlan s0
      there = sT s0 > ppTs p + ppDur p
      s = if sRetract s0 < 0 && ((sHeld s0 == HHand && there) || (there && sT s0 > ppTs p + ppDur p + ppPat p) || sHeld s0 == HNone)
            then s0 { sRetract = sT s0, sRetractFrom = sHand s0 } else s0
  in step11 s (handTarget s) (sT s > ppTs p + ppDur p * 0.8)

runAuto :: Int -> Int -> Tr
runAuto rule seed = go (0 :: Int) (newTrialState11 rule (personPlan seed))
  where go k s = if k < 600 && sOut s == Nothing then go (k + 1) (autoStep s) else s

newTrial11 :: World -> World
newTrial11 w = w { wNo = wNo w + 1, wTr = newTrialState11 (wRule w) (personPlan (1100 + wNo w + 1)) }

-- 横から見た図（左下 x, y、1 m = s ピクセル）
ovX, ovY, ovS :: Float
ovX = 90
ovY = 520
ovS = 400

sx, sy :: Double -> Float
sx x = ovX + f2 x * ovS
sy y = ovY - f2 y * ovS

step :: Env -> World -> World
step env w0 =
  let tr0 = wTr w0
      w1 = if sOut tr0 == Nothing || sT tr0 < 30
             then let (mx, my) = mouseP env
                      tr1 = if wAuto w0 then autoStep tr0
                            else step11 tr0 (clampv (realToFrac ((mx - ovX) / ovS)) (-0.2) 1.6, clampv (realToFrac ((ovY - my) / ovS)) (-0.3) 0.9) (envDown env)
                  in case sOut tr1 of
                       Just o | not (sLogged tr1) ->
                         let k = case o of { Success -> 0; Dropped -> 1; Tug -> 2 }
                         in w0 { wTr = tr1 { sLogged = True }
                               , wStats = modifyAt (wRule w0) (modifyAt k (+ 1)) (wStats w0)
                               , wLog = take 6 ((wRule w0, o, sWaitT tr1) : wLog w0) }
                       _ -> w0 { wTr = tr1 }
             else w0
      tr = wTr w1
  in if wAuto w1 && sOut tr /= Nothing && sRetract tr >= 0 && sT tr - sRetract tr > 1.5 then newTrial11 w1 else w1

draw :: Env -> World -> Picture
draw env w = view env
  [ navyBoard env
  , hudTitle env "Handover: predict the hand, then choose where and when to let go"
      "1 2 3 release rule   A auto person / mouse (hold the button = grip)   Space next person   R clear the log"
  -- ---- 机と腕と手
  , Color (col panelc) (rectTL (sx (-0.2)) (sy 0) (1.95 * ovS) 14)
  , Color (colA 90 lilac) (Pictures [rectTL (sx 1.55) (sy 0.55) (0.14 * ovS) (0.55 * ovS), circleAt (sx 1.62) (sy 0.66) (0.16 * ovS)])   -- 人の体（横から）
  , Color (col linec) (Line [ (sx 0 + rr * cos a, sy 0 - rr * sin a) | k <- [0 .. 60 :: Int], let a = pi * i2f k / 60 ])
  , Color (col ink) (Pictures [lineW 14 (sx 0, sy 0) (sx ex, sy ey), lineW 10 (sx ex, sy ey) (sx tx, sy ty)])
  , Color (col dimc) (rectTL (sx 0 - 26) (sy 0 - 18) 52 22)
  , Color (col grn) (Pictures [lineW 2 (mx - 8, my - 8) (mx + 8, my + 8), lineW 2 (mx - 8, my + 8) (mx + 8, my - 8)])
  , Color (col lilac) (lineW 16 (sx 1.55, sy 0.25) (hx, hy))
  , Color (col lilac) (circleAt hx hy (if sGripping tr then 22 else 30))
  , Color (col amb) (rectTL (sx (fst (sObj tr)) - 10) (sy (snd (sObj tr)) - 16) 20 32)
  , Color (col sky) (arrowLine 2 hx hy (sx (fst (sHand tr) + vx * 0.4)) (sy (snd (sHand tr) + vy * 0.4)) 9)
  , legend (ovX - 50) (ovY + 50) [(grn, "x = handover point (earliest reachable predicted hand)", False), (sky, "hand velocity (line fit) x 0.4 s", False), (amb, "the object (yellow)", False), (lilac, "human hand (smaller = gripping)", False)]
  -- ---- 右：決まり、結果
  , panelBox rx 120 450 170
  , note ("rule: " ++ at' rules (wRule w) "") (rx + 16) 150 amb 15
  , note ((if wAuto w then "auto person #" ++ show (wNo w) else "mouse hand (press = grip)") ++ "   time " ++ fmtN (sT tr) 1 ++ " s") (rx + 16) 180 ink 14
  , note ("result: " ++ maybe "handing over..." outName (sOut tr)) (rx + 16) 212 (case sOut tr of { Just Success -> grn; Just _ -> coral; Nothing -> ink }) 17
  , note ("time the hand touched the object: " ++ fmtN (sWaitT tr) 2 ++ " s") (rx + 16) 240 dimc 14
  , note ("hand speed (estimate) " ++ fmtN (hypot vx vy) 2 ++ " m/s") (rx + 16) 266 dimc 14
  , note "Per rule (success / dropped / tug of war)" rx 330 ink 15
  , Pictures [ note (ruleShort r ++ "   " ++ show (at' st 0 0) ++ " / " ++ show (at' st 1 0) ++ " / " ++ show (at' st 2 0)) rx (358 + i2f r * 26) (if r == wRule w then amb else dimc) 14
             | (r, st) <- zip [0 ..] (wStats w) ]
  , note "Recent handovers" rx 460 ink 15
  , Pictures [ note (ruleShort r ++ ": " ++ outName o ++ " (touched " ++ fmtN t 2 ++ " s)") rx (486 + i2f i * 22) (if o == Success then grn else coral) 14
             | (i, (r, o, t)) <- zip [0 :: Int ..] (wLog w) ]
  , note "too early -> lets go before the hand comes: drops" rx 640 dimc 14
  , note "too late -> the person gets tired and pulls" rx 662 dimc 14
  , drawSelfTest env (wTest w) ]
  where
    tr = wTr w
    rr = f2 (l1h + l2h) * ovS
    q = ik2 (fst (sGrip tr)) (snd (sGrip tr)) l1h l2h (-1)
    ((ex, ey), (tx, ty)) = fk2 q l1h l2h
    mx = sx (fst (sMeet tr))
    my = sy (snd (sMeet tr))
    hx = sx (fst (sHand tr))
    hy = sy (snd (sHand tr))
    (vx, vy) = fitVel (toList (sHist tr))
    rx = 800

event :: Env -> Event -> World -> IO World
event _ ev w = case ev of
  EventKey (SpecialKey KeySpace) Down _ _ -> pure (newTrial11 w)
  EventKey (Char c) Down _ _
    | c >= '1' && c <= '3' -> pure (newTrial11 w { wRule = fromEnum c - fromEnum '1' })
    | c == 'a' || c == 'A' -> pure (newTrial11 w { wAuto = not (wAuto w) })
    | c == 'r' || c == 'R' -> pure w { wStats = zeros, wLog = [] }
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 1 2 3 を切りかえて、自動の人に 5 回ずつ渡そう。成功が多いのはどれ？
-- 2. A でマウスの手にして、③ で受け取ろう。押す（にぎる）前にはなされることはある？
-- 3. ★ nfit を 3 にすると、速度の矢印はどう変わる？ 受け渡しの点はどうなる？
-- 4. 人どうしで物を渡すとき、どうやってタイミングを合わせている？ 目・力・声…

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let h = [ (i2d k / 60, 1.2 - 0.5 * i2d k / 60, 0.1 + 0.3 * i2d k / 60) | k <- [0 .. nfit - 1] ]
      (v0, v1) = fitVel h
      ok = withSeed 111 $ foldlR (\acc _ -> do
             r <- rndRange 0.15 0.8
             a <- rndRange 0.1 3.0
             let (px, py) = (r * cos a, r * sin a)
                 qq = ik2 px py l1h l2h 1
                 (_, (e0, e1)) = fk2 qq l1h l2h
             pure (acc && near e0 px 1e-9 && near e1 py 1e-9)) True [1 .. 50 :: Int]
      (mq@(mqx, mqy), tau) = meetPoint (1.2, 0.3) (-0.5, 0) r0
      ok2 = hypot (mqx - fst r0) (mqy - snd r0) / vr11 <= tau + 1e-12
      prev = tau - 1 / 60
      (qx, qy) = reachable (1.2 - 0.5 * prev, 0.3)
      res = [ [ sOut (runAuto r (1100 + k)) | k <- [1 .. 5] ] | r <- [0, 1, 2] ]
  in mq `seq`
     [ ("等速で動く手：最小二乗の速度 = 本当の速度（−0.5, 0.3）m/s（1e-9）", near v0 (-0.5) 1e-9 && near v1 0.3 1e-9)
     , ("腕の逆運動学 → 順運動学で、もとの点に戻る（届く 50 点、1e-9）", ok)
     , ("受け渡しの点：腕はその時刻までに着ける。1 コマ前の時刻では間に合わない（いちばん早い）", ok2 && tau > 0 && hypot (qx - fst r0) (qy - snd r0) / vr11 > prev)
     , ("自動の人 5 人：③ 合わせる は 5 人とも成功", all (== Just Success) (at' res 2 []))
     , ("自動の人 5 人：① 早すぎ は落とすことがあり、② 遅すぎ は引っぱり合いになることがある", any (== Just Dropped) (at' res 0 []) && any (== Just Tug) (at' res 1 [])) ]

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
