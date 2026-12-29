-- ============================================
-- 08 キュッとすべる ─ ばねで引かれる箱。ゆっくり引くと「くっつく → すべる」をくり返し、速く引くとなめらかにすべる。
--   くっつき：ばねの力が、静止摩擦 μs·N をこえるまで動かない
--   すべり　：m·x″ = k·(のび) + c·(V − v) − N·μ(v)、　μ(v) = μk + (μs − μk)·e^(−v/vs)（すべり出すと、摩擦がへる）
-- 指でこすったグラスや、床のくつの「キュッ」も、こうしたくっつきとすべりのくり返しで起きる。
-- 状態を「くっつき／すべり」に分け、すべりの間は RK4（ルンゲ–クッタ法、1/2000 秒ごと）で解く。
-- ← → 引く速さ　↑↓ 摩擦の差（μs）　Z X ばねのかたさ　A 自動　R はじめから　Q 音　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Art.Runtime (isTestMode)
import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (SomeException, try)
import Control.Monad (forM_, unless, when)
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (foldl')
import Data.Maybe (fromMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

mass, grav, muK, vSlow, damp, hStep :: Double
mass = 0.5                                    -- 重さ [kg]
grav = 9.8                                    -- 重力 [m/s²]
muK = 0.35                                    -- 動摩擦
vSlow = 0.05                                  -- ★ 摩擦が下がる速さ [m/s]
damp = 4                                      -- ★ ねばり [N·s/m]
hStep = 1 / 2000                              -- 時間のきざみ [秒]

vMap :: V.Vector Double                       -- 右下のグラフでしらべる、引く速さ
vMap = V.generate 30 (\i -> 0.01 + i2d i * 0.009)

data Par = Par !Double !Double                -- 静止摩擦 μs と、ばね定数 k

data Sim = Sim { sE, sV :: !Double, sSt :: !Bool, sN :: !Int }   -- ばねののび、箱の速さ、くっついているか、すべり出した回数

data World = World
  { wCom :: !Com, wPull, wMus, wK :: !Double, wSim :: !Sim, wTrace :: !(U.Vector P2), wLeft, wClock :: !Double
  , wMap :: !(V.Vector Double), wStripe, wPuff, wSamp :: !Double }   -- wMap は [速さ 0 の「止まった箱から」, 「すべる箱から」, 速さ 1 の …]

start08 :: World
start08 = World com0 0.04 0.6 200 (simOf Nothing) U.empty 0 0 V.empty 0 0 0

parOf :: World -> Par
parOf w = Par (wMus w) (wK w)

fric :: Double -> Par -> Double               -- すべっているときの摩擦力（速いほど小さい）
fric v (Par mu _) = mass * grav * (muK + (mu - muK) * exp (negate v / vSlow))

-- なめらかなすべりが、小さなゆれに負けなくなる速さ：摩擦の下がり方 = ねばり c
vCrit :: Par -> Double
vCrit (Par mu _) = let q = mass * grav * (mu - muK) / (vSlow * damp) in if q > 1 then vSlow * log q else 0

simOf :: Maybe (Double, Par) -> Sim           -- Nothing：止まった箱から。Just：引く速さですべっている箱から
simOf s = case s of
  Nothing -> Sim 0 0 True 0
  Just (v, p@(Par _ k)) -> Sim (fric v p / k) (v * 1.02) False 0

stepSim :: Double -> Par -> Sim -> Sim        -- 1 きざみ
stepSim vp p@(Par mu k) (Sim e v st n)
  | st = let e1 = e + vp * hStep in if k * e1 + damp * vp > mu * mass * grav then Sim e1 0 False (n + 1) else Sim e1 0 True n
  | v1 <= 0 = Sim e1' 0 True n
  | otherwise = Sim e1' v1 False n
  where
    h = hStep
    ac e' v' = (k * e' + damp * (vp - v') - fric (max 0 v') p) / mass
    a1 = vp - v
    b1 = ac e v
    a2 = vp - v - h / 2 * b1
    b2 = ac (e + h / 2 * a1) (v + h / 2 * b1)
    a3 = vp - v - h / 2 * b2
    b3 = ac (e + h / 2 * a2) (v + h / 2 * b2)
    a4 = vp - v - h * b3
    b4 = ac (e + h * a3) (v + h * b3)
    e1' = e + h / 6 * (a1 + 2 * a2 + 2 * a3 + a4)
    v1 = v + h / 6 * (b1 + 2 * b2 + 2 * b3 + b4)

data Swing = Swing { gAmp, gStick, gExt :: !Double, gN :: !Int }

-- t 秒動かし、後半の「速さのゆれ幅」と、くっついていた割合、のびの平均
swing :: Double -> Par -> Bool -> Double -> Swing
swing vp p sliding t = go 0 (simOf (if sliding then Just (vp, p) else Nothing)) 1e9 0 0 0 0
  where
    n = jsRound (t / hStep)
    go :: Int -> Sim -> Double -> Double -> Double -> Double -> Double -> Swing
    go !i !s !lo !hi !st !e !m
      | i >= n = Swing (hi - lo) (st / m) (e / m) (sN s)
      | i2d i > i2d n * 0.6 = go (i + 1) s1 (min lo (sV s1)) (max hi (sV s1)) (st + (if sSt s1 then 1 else 0)) (e + sE s1) (m + 1)
      | otherwise = go (i + 1) s1 lo hi st e m
      where s1 = stepSim vp p s

main :: IO ()
main = runSketch (sketch "108-08 Stick-slip" start08)
  { skBack  = col linenC
  , skStart = \_ -> printSelfTest selfTest >> pure start08
  , skStep  = \_ dt w -> runW wCom w (step (secs dt) w)
  , skDraw  = draw
  , skEvent = event }

step :: Double -> World -> (World, [Snd])
step dt w0 = (w3, [ Tone [(1150, 1), (1730, 0.5), (2480, 0.25)] 0 0.11 0.012 (clampv (0.12 + wMus w0 * 0.3) 0 0.35) | sN (wSim w2) > sN (wSim w0) ])
  where
    p = parOf w0
    c = wClock w0 + dt
    q = c - 18 * i2d (floorI (c / 18))
    w1 | cAuto (wCom w0) = w0 { wClock = c, wPull = if q < 6 then 0.04 else if q < 10 then 0.09 else if q < 14 then 0.2 else mixv 0.2 0.04 ((q - 14) / 4) }
       | otherwise = w0
    w2 = (run w1 { wLeft = wLeft w1 + dt }) { wPuff = 0 }
    w3 = w2 { wPuff = (if sN (wSim w2) > sN (wSim w0) then 1 else wPuff w0) * exp (negate dt * 6), wMap = mp }
    run w | wLeft w < hStep = w
          | otherwise =
              let s = stepSim (wPull w) p (wSim w)
                  t = wSamp w + hStep
                  keep = t >= 0.01            -- 0.01 秒ごとに記録（600 点 = 6 秒ぶん）
                  tr = U.snoc (if U.length (wTrace w) >= 600 then U.drop 1 (wTrace w) else wTrace w) (wK w * sE s, sV s)
              in run w { wSim = s, wLeft = wLeft w - hStep, wStripe = wStripe w + sV s * hStep, wSamp = if keep then t - 0.01 else t, wTrace = if keep then tr else wTrace w }
    -- 右下のグラフ：1 フレームに 1 つずつ、7 秒ぶんの実験をする
    job = V.length (wMap w2)
    !mp = if job < 2 * V.length vMap then let !a = gAmp (swing (fromMaybe 0.01 (vMap V.!? (job `div` 2))) p (odd job) 7) in V.snoc (wMap w2) a else wMap w2

draw :: Env -> World -> Picture
draw env w = view env
  [ -- 上：ばねで引かれる箱（箱といっしょに動く目で見る）
    panelBox x0 y0 wd h
  , Color (col (206, 188, 158)) (rectTL x0 fl wd (y0 + h - fl))
  , Color (col (176, 150, 116)) (Pictures [ rectTL a fl (b - a) (y0 + h - fl) | i <- [0 .. 15 :: Int], let { x = x0 + wrapF 1760 (i2f i * 110 - d2f (wStripe w * 900)) - 110; a = max x0 x; b = min (x0 + wd) (x + 46) }, b > a ])
  , Pictures [ Color (colA (120 * puff) terraC) (circleAt (bx - 14 - i2f k * 22 * (1.2 - puff)) (fl - 8 - i2f k * 5) (16 * puff * (1 - i2f k * 0.12))) | k <- [0 .. 4 :: Int] ]
  , Color (col (if sSt s then slateC else terraC)) (rectTL (bx + sh) (fl - bs) bs bs)
  , Color (colA 40 whiteC) (rectTL (bx + sh + 8) (fl - bs + 8) (bs - 16) 10)
  , txtC 20 whiteC (bx + bs / 2 + sh) (fl - bs / 2 + 7) (if sSt s then "STICK" else "SLIP")
  , Color (col inkC) (polyline 3 [ (sx + len * u, sy + (if q > 0 && q < 1 then 13 * sin (q * 24 * pi) else 0)) | i <- [0 .. 160 :: Int], let { u = i2f i / 160; q = max 0 (min 1 ((u - 0.1) / 0.8)) } ])
  , Color (col deepC) (Pictures [rectTL hook (sy - 26) 22 52, arrowR (hook + 34) sy (40 + d2f (wPull w) * 500) 9])
  , txt 14 deepC (hook + 34) (sy - 22) "pulled at speed V"
  , txt 14 inkC (x0 + 16) (y0 + 28) ("spring force " ++ fmtN (wK w * sE s) 2 ++ " N   box speed " ++ fmtN (100 * sV s) 1 ++ " cm/s")
  , txtR 14 inkC (x0 + wd - 14) (y0 + h - 12) "spring stretch is exaggerated"
  , hudTitle env "Stick and slip"
      ("left/right: pulling speed " ++ fmtN (100 * wPull w) 1 ++ " cm/s   up/down: static friction " ++ fmtN (wMus w) 2 ++ "   Z X: spring " ++ fmtN (wK w) 0 ++ " N/m   A: auto   R: restart   Q: sound   S: save")
    -- 左下：ばねの力と、箱の速さの記録
  , plotAxes g1 "spring force [N], last 6 s   dashed: static limit" "" [] [0, 2, 4]
  , plotAxes g2 "box speed [m/s]   blue: pulling speed V" "time [s]" [0, 2, 4, 6] [0, 0.2, 0.4]
  , Color (col dimC) (dashLine 1.5 (gx g1, gY g1 limit) (gx g1 + gw g1, gY g1 limit))
  , Color (col deepC) (lineW 1.5 (gx g2, gY g2 (wPull w)) (gx g2 + gw g2, gY g2 (wPull w)))
  , drawCurve g1 slateC 2.5 (zip times (map fst tr)), drawCurve g2 terraC 2.5 (zip times (map snd tr))
    -- 右下：引く速さと、速さのゆれ幅（箱を止めてから／すべらせてから）
  , plotAxes g3 "speed swing [m/s]: 0 = smooth sliding" "pulling speed V [cm/s]" [0, 5, 10, 15, 20, 25] [0, 0.2, 0.4]
  , Pictures [ Pictures [drawCurve g3 c (if k == 0 then 4 else 2.5) ps, Pictures [ dotAt g3 (col c) (if k == 0 then 9 else 6) a b | (a, b) <- ps ]] | (k, c) <- [(0, terraC), (1, deepC)], let ps = line k ]
  , Color (col slateC) (dashLine 1.5 (gX g3 vc, gy g3) (gX g3 vc, gy g3 + gh g3))
  , Color (col inkC) (lineW 2 (gX g3 (100 * wPull w), gy g3) (gX g3 (100 * wPull w), gy g3 + gh g3))
  , legend (gx g3 + gw g3 - 240) (gy g3 + 16) [(terraC, "start: box at rest"), (deepC, "start: box sliding"), (inkC, "speed now"), (slateC, "dashed: formula " ++ fmtN vc 1)]
  , txt 14 dimC x0 (envH env - 40) "Where the two lines differ, the start decides: once it squeaks, a bit more speed does not stop it"
  , soundBadge env (wCom w), autoBadge env (wCom w), drawSelfTest env selfTest ]
  where
    s = wSim w
    (x0, y0) = (30, 98)
    wd = envW env - 60
    h = envH env * 0.3
    fl = y0 + h * 0.74
    bx = x0 + wd * 0.3
    bs = h * 0.46
    puff = d2f (wPuff w)
    hook = bx + bs + 210 + d2f (sE s) * 900 * 6
    sh = if sSt s then 0 else 2 * sin (i2f (envFrame env) * 1.9)
    sx = bx + bs + sh
    sy = fl - bs * 0.5
    len = hook - sx
    limit = wMus w * mass * grav
    y1 = y0 + h + 44
    ghh = (envH env - y1 - 186) / 2
    lw = wd * 0.52
    g1 = G (x0 + 34) y1 (lw - 34) ghh 0 6 0 4.8
    g2 = G (x0 + 34) (y1 + ghh + 52) (lw - 34) ghh 0 6 0 0.45
    g3 = G (x0 + lw + 60) y1 (wd - lw - 60) (envH env - y1 - 114 - 70) 0 28 0 0.5
    tr = U.toList (wTrace w)
    times = [ 6 - i2d (length tr - 1 - i) * 0.01 | i <- [0 .. length tr - 1] ]
    vc = 100 * vCrit (parOf w)
    line :: Int -> [P2]
    line k = [ (100 * v, a) | (i, v) <- zip [0 ..] (V.toList vMap), Just a <- [wMap w V.!? (2 * i + k)] ]

event :: Env -> Event -> World -> IO World
event env ev w = case (clickOf env ev, keyOf ev) of
  (Just _, _) -> done (if cUsed (wCom w) then w { wCom = (wCom w) { cAuto = not (cAuto (wCom w)) } } else w { wCom = firstClick (wCom w) })
  (_, Just (KC 'q')) -> done w { wCom = toggleSound (wCom w) }
  (_, Just k) -> fromMaybe (pure (key k)) (commonKey "stick_slip" env k wCom (\c q -> q { wCom = c }) (const start08) draw w)
  _ -> pure w
  where
    done q = runW wCom w (q, [])
    hand q = q { wCom = manual (wCom q) }
    anew q = hand q { wMap = V.empty }        -- 右下のグラフも、はじめから計算し直す
    key k = case k of
      KL -> hand w { wPull = max 0.01 (wPull w - 0.01) }
      KR -> hand w { wPull = min 0.27 (wPull w + 0.01) }
      KU -> anew w { wMus = min 0.9 (wMus w + 0.05) }
      KD -> anew w { wMus = max 0.4 (wMus w - 0.05) }
      KC 'z' -> anew w { wK = max 100 (wK w - 50) }
      KC 'x' -> anew w { wK = min 500 (wK w + 50) }
      _ -> w

-- ---------- やってみよう ----------
-- 1. ゆっくりから → で速くしていこう。ギクシャクが消えるのは何 cm/s？　そこから ← でもどすと、同じ速さでまた始まる？
-- 2. ↓ で静止摩擦を動摩擦（0.35）に近づけよう。油をさすと音が止まるのはなぜ？
-- 3. Z X でばねのかたさを変えると、くり返しの速さはどうなる？　音の高さなら？
-- 4. ★ 弦楽器の弓に松やにをぬるのはなぜ？　damp（ねばり）や vSlow を変えて考えよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("ゆっくり引くと、くっつきとすべりをくり返す", all (\r -> gStick r > 0.2 && gStick r < 1 && gN r >= 4) [ swing v p False 6 | v <- [0.02, 0.05] ])
  , ("速く引くと、1 回すべり出したあとは、なめらかにすべりつづける", all (\r -> gStick r == 0 && gAmp r < 0.002 && gN r == 1) [ swing v p False 6 | v <- [0.18, 0.26] ])
  , ("なめらかなすべりの、ばねののび = 摩擦力 ÷ ばね定数", near (gExt (swing 0.26 p False 6)) (fric 0.26 p / 200) 1e-4)
  , ("すべりが小さなゆれに負けなくなる速さ：実験と式が 15 % 以内で合う", near (bisect (9 :: Int) 0.03 0.2 / vc) 1 0.15)
  , ("境目の少し上では、始め方で結果がちがう（止まった箱からはギクシャク、すべる箱からはなめらか）", gStick (swing (vc * 1.2) p False 8) > 0.02 && gAmp (swing (vc * 1.2) p True 14) < 0.01)
  , ("すべり出すのは、引く力がちょうど静止摩擦の限界に来たとき", top >= 1 && top < 1.01)
  , ("静止摩擦を動摩擦と同じにすると、ゆっくりでもギクシャクしない", gAmp (swing 0.03 (Par 0.35 200) False 10) < 0.003) ]
  where
    p = Par 0.6 200
    vc = vCrit p
    bisect n a b | n <= 0 = (a + b) / 2
                 | gAmp (swing m p True 12) > 0.004 = bisect (n - 1) m b
                 | otherwise = bisect (n - 1) a m
      where m = (a + b) / 2
    top = starts (8000 :: Int) (simOf Nothing) 0
    starts n s !best
      | n <= 0 = best
      | sSt s && not (sSt s1) = starts (n - 1) s1 (max best ((200 * sE s1 + damp * 0.03) / (0.6 * mass * grav)))
      | otherwise = starts (n - 1) s1 best
      where !s1 = stepSim 0.03 p s

-- ==================================================
-- ここから下は「質感の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（布と石：生成りの麻、石板のねずみ色、素焼きの赤茶、うす青の釉薬）
type Vec = U.Vector Double                    -- 数の列

type P2 = (Double, Double)                    -- 平面の点（負荷量なら、軸 1 と軸 2 の目もり）

type RGB = (Float, Float, Float)

linenC, panelC, lineC, inkC, dimC, terraC, glazeC, deepC, slateC, ochreC, okC, badC, skinC, skinLiteC, whiteC :: RGB
linenC = (233, 226, 212)                      -- 背景（生成りの麻）
panelC = (248, 244, 236)
lineC = (208, 198, 181)
inkC = (46, 54, 64)                           -- 文字（石板の濃いねずみ色）
dimC = (104, 99, 92)
terraC = (178, 88, 56)
glazeC = (132, 176, 190)
deepC = (40, 108, 128)
slateC = (98, 112, 126)
ochreC = (192, 144, 70)
okC = (46, 112, 92)
badC = (186, 40, 40)
skinC = (222, 166, 140)
skinLiteC = (240, 206, 188)
whiteC = (255, 255, 255)

mixv :: Double -> Double -> Double -> Double
mixv a b t = a + (b - a) * t

secs :: Float -> Double                       -- 1 フレームの長さ（長すぎるときは 0.05 秒で切る）
secs dt = clampv (realToFrac dt) 0 0.05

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

-- JavaScript の Math.round（.5 は大きいほうへ）
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

sum' :: [Double] -> Double                    -- 前から順に足す
sum' = foldl' (+) 0

near :: Double -> Double -> Double -> Bool    -- a と b の差が tol 以内
near a b tol = isFin a && abs (a - b) <= tol

-- 数を書く（小数 d 桁。"−0.00" は "0.00" に）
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

-- 目もりの数字（有効数字 3 桁、小数 2 桁まで。うしろの 0 は書かない）
tickN :: Double -> String
tickN v = if '.' `elem` s then dropEnd (== '.') (dropEnd (== '0') s) else s
  where s = fmtN (roundPrec 3 v) 2
        dropEnd p = reverse . dropWhile p . reverse

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

unitPos :: Double -> Double -> Double -> Float
unitPos v a b = d2f (clampv ((v - a) / (b - a)) (-0.02) 1.02)

gX, gY :: G -> Double -> Float
gX g v = gx g + unitPos v (gx0 g) (gx1 g) * gw g
gY g v = gy g + gh g - unitPos v (gy0 g) (gy1 g) * gh g

-- カード・題（左上）・横軸の名前（右下）・目もりの数字
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g ttl xl xt yt = Pictures
  [ panelBox (gx g) (gy g) (gw g) (gh g)
  , Pictures [ txtC 14 dimC (gX g v) (gy g + gh g + 19) (tickN v) | v <- xt ]
  , Pictures [ txtR 14 dimC (gx g - 6) (gY g v + 5) (tickN v) | v <- yt ]
  , txt 14 inkC (gx g) (gy g - 10) ttl
  , txtR 14 dimC (gx g + gw g) (gy g + gh g + 38) xl ]

-- 折れ線。gloss の Line は細いので、太さ w のかわりに少しずつずらして重ねる（太い線は、線分ごとの四角）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) | w > 3.2 -> thickPath w pts
              | otherwise -> Pictures [ Translate dx dy (Line pts) | (dx, dy) <- shifts ]
  _ -> Blank
  where shifts | w <= 1.2 = [(0, 0)]
               | w <= 1.7 = [(0, 0), (0.4, 0.6)]
               | w <= 2.2 = [(-0.5, -0.5), (0.5, -0.5), (0.5, 0.5), (-0.5, 0.5)]
               | otherwise = [ (u, v) | u <- [-0.9, 0, 0.9], v <- [-0.9, 0, 0.9] ]

-- 値 (vx, vy) の位置に直径 d の点
dotAt :: G -> Color -> Float -> Double -> Double -> Picture
dotAt g c d vx vy = Color c (circleAt (gX g vx) (gY g vy) d)

-- (横の値, たての値) の列を折れ線に（長いときは間引いて 700 点まで）
drawCurve :: G -> RGB -> Float -> [P2] -> Picture
drawCurve g c sw ps = Color (col c) (polyline sw [ (gX g x, gY g y) | (k, (x, y)) <- zip [0 :: Int ..] ps, k `mod` stride == 0, isFin y ])
  where stride = max 1 (ceilI (i2d (length ps) / 700))

legend :: Float -> Float -> [(RGB, String)] -> Picture
legend x y its = Pictures [ Pictures [Color (col c) (rectTL x (v - 1.5) 18 3), txt 14 inkC (x + 26) (v + 5) s] | (i, (c, s)) <- zip [0 ..] its, let v = y + 20 * i2f i ]

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env ps = Translate (negate (envW env) / 2) (envH env / 2) (Scale 1 (-1) (Pictures (Color (col linenC) (rectTL 0 0 (envW env) (envH env)) : ps)))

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
asciiText = concatMap (\c -> case c of { '∞' -> "inf"; '−' -> "-"; _ -> [c] })

-- 大きさ sz・色 c の文字。(x, y) は文字の下の線の左はし・まん中・右はし
txt, txtC, txtR :: Float -> RGB -> Float -> Float -> String -> Picture
txt sz c x y s = Translate x y (Scale 1 (-1) (label 0 0 sz (col c) (asciiText s)))
txtC sz c x y s = txt sz c (x - textW s sz / 2) y s
txtR sz c x y s = txt sz c (x - textW s sz) y s

textW :: String -> Float -> Float             -- 文字の幅（だいたい）
textW s size = i2f (length (asciiText s)) * size * 0.72

-- 左上の見出しと操作の説明（3 つの空白で区切った項目ごとに折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (Pictures [ txt 20 inkC (32 + d) 40 t | d <- [0, 0.7] ] : [ txt 14 dimC 32 (64 + 20 * i2f i) l | (i, l) <- zip [0 ..] (go "" (items s)) ])
  where
    items q = case q of
      "" -> []
      _ -> let (a, rest) = cut q in a : items rest
    cut q = case q of
      (' ' : ' ' : ' ' : rest) -> ("", dropWhile (== ' ') rest)
      (c : rest) -> let (a, r) = cut rest in (c : a, r)
      [] -> ("", "")
    go cur [] = [ cur | not (null cur) ]
    go cur (it : its)
      | null cur = go it its
      | textW (cur ++ "    " ++ it) 14 <= envW env - 64 = go (cur ++ "    " ++ it) its
      | otherwise = cur : go it its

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

panelBox :: Float -> Float -> Float -> Float -> Picture -- うすい枠のついたカード
panelBox x y w h = Pictures [Color (col panelC) (rectTL x y w h), Color (col lineC) (frameTL 1 x y w h)]

arrowR :: Float -> Float -> Float -> Float -> Picture   -- 右向きの矢印（長さ l、先の大きさ s、太さ 3）
arrowR x y l s = Pictures [lineW 3 (x, y) (x + l, y), lineW 3 (x + l, y) (x + l - s * 1.3, y - s), lineW 3 (x + l, y) (x + l - s * 1.3, y + s)]

-- ---- 音の道具：波を計算して、一時フォルダーの WAV に書いてから鳴らす（Art.Sound の再生コマンドを使う）。全体の音量は小さめ
-- Buf 波・標本化周波数・音量・何秒後か　　Tone 成分・何秒後か・長さ・立ち上がり・音量
-- Bank 成分・いまの時刻・長さ・音量：鳴りつづける音の 1 かけら（かけらを順に鳴らす）
data Snd = Buf Vec Double Double Double | Tone [P2] Double Double Double Double | Bank [P2] Double Double Double

master :: Double                              -- ★ 全体の音量（0.1 以下にしておく）
master = 0.08

fadeC :: Double                               -- 鳴りつづける音のかけらの、はじめと終わりの、なめらかな部分 [秒]
fadeC = 0.06

sndCount :: IORef Int                         -- WAV は 48 個を順番に使いまわす（ファイルがふえつづけないように）
sndCount = unsafePerformIO (newIORef 0)
{-# NOINLINE sndCount #-}

-- 音が入っているときだけ鳴らす（自動テスト中は何もしない）。1 回に渡された音は、時刻のずれもふくめて 1 つの波にまぜてから鳴らす
playAll :: Com -> [Snd] -> IO ()
playAll c ss = unless (isTestMode || not (cOn c) || null ss) (playMix ss)

wakeSound :: Com -> Com -> IO ()              -- 音が入ったとき：無音を 1 つ鳴らして、一時フォルダーを用意する
wakeSound a b = when (cOn b && not (cOn a)) (playTone 22050 0 0.01 Sine)

runW :: (w -> Com) -> w -> (w, [Snd]) -> IO w  -- 新しい世界と、鳴らす音の一覧を受け取って、音を鳴らす
runW com old (w, ss) = w `seq` (wakeSound (com old) (com w) >> playAll (com w) ss >> pure w)

playMix :: [Snd] -> IO ()
playMix ss = do
  k <- atomicModifyIORef' sndCount (\n -> ((n + 1) `mod` 48, n + 1))
  tmp <- fmap (fromMaybe "/tmp") (lookupEnv "TMPDIR")
  -- playTone は「波形_周波数_音量_長さ.wav」があればそれを鳴らすので、同じ名前で自分の波を置く。
  -- 22050 Hz の正弦波は 22050 Hz の標本化では無音なので、置けなかったときも変な音は出ない
  let vk = i2f k / 100
      q v = show (round (v * 100 :: Float) :: Int)
      path = tmp ++ "/haskell-art-sound/Sine_" ++ q 22050 ++ "_" ++ q vk ++ "_" ++ q 0.01 ++ ".wav"
      put n = do                              -- 一時フォルダーがまだないときは、少し待ってやりなおす
        r <- try (BL.writeFile path (BB.toLazyByteString (mixWav ss))) :: IO (Either SomeException ())
        case r of { Left _ | n > (0 :: Int) -> threadDelay 60000 >> put (n - 1); _ -> pure () }
  _ <- forkIO (put 5 >> playTone 22050 vk 0.01 Sine)
  pure ()

mixWav :: [Snd] -> BB.Builder                 -- まぜる（標本化周波数は、はじめの音のものにそろえる。ちがうときは近い点を使う）
mixWav ss = case map render ss of
  [] -> mempty
  rs@((_, fs, _, _) : _) ->
    let ones = [ (U.length x, x, r / fs, vol, floorI (late * fs)) | (x, r, vol, late) <- rs ]
        n = foldl' max 0 [ d + floorI (i2d l / st) | (l, _, st, _, d) <- ones ]
        get l x st i = let j = if st == 1 then i else floorI (i2d i * st) in if j >= 0 && j < l then U.unsafeIndex x j else 0
    in wavOf (U.generate n (\i -> sum' [ vol * get l x st (i - d) | (l, x, st, vol, d) <- ones ])) fs

render :: Snd -> (Vec, Double, Double, Double)   -- (波, 標本化周波数, 音量, 何秒後か)
render s = case s of
  Buf x fs vol late -> (x, fs, min 0.8 vol, late)
  Tone ps late dur atk vol ->                 -- atk 秒で立ち上がり、ゆっくり半分へ、最後は 0 へ
    let n = floorI (22050 * (dur * 1.4 + 0.1))
        tot = sum' (map snd ps)
        t1 = max atk (dur * 0.8)
        body t = if t < atk then t / atk else 0.5 + 0.5 * exp ((atk - t) / (dur * 0.3))
        env t = if t < t1 then body t else body t1 * exp ((t1 - t) / (dur * 0.06 + 0.01))
        qs = U.fromList [ (2 * pi * f / 22050, a / tot) | (f, a) <- ps, f <= 9000 ]
    in (U.generate n (\i -> env (i2d i / 22050) * mixAt qs (i2d i)), 22050, if tot > 0 then min 0.6 vol else 0, late)
  Bank ps now len vol ->
    let n = floorI (22050 * (len + fadeC))
        tot = sum' (map snd ps)
        qs = U.fromList [ (2 * pi * f / 22050, a / tot) | (f, a) <- ps, f <= 9000 ]
        i0 = i2d (floorI (now * 22050))       -- 時刻にそろえた位相なので、うなりの続きが次のかけらにつながる
    in (U.generate n (\i -> seam n 22050 i * mixAt qs (i0 + i2d i)), 22050, if tot > 0 then min 0.6 vol else 0, 0)
  where
    mixAt qs i = U.foldl' (\q (w, a) -> q + a * sin (w * i)) 0 qs
    seam n fs i = clampv (min (i2d i) (i2d (n - 1 - i)) / (fadeC * fs)) 0 1

wavOf :: Vec -> Double -> BB.Builder          -- 16 ビット・モノラルの WAV
wavOf x fs = mconcat
  [ BB.string7 "RIFF", w32 (36 + bytes), BB.string7 "WAVEfmt ", w32 16, BB.word16LE 1, BB.word16LE 1, w32 rate, w32 (rate * 2), BB.word16LE 2, BB.word16LE 16
  , BB.string7 "data", w32 bytes, U.foldr (\v r -> BB.int16LE (fromIntegral (jsRound (32000 * soft (v * master)))) <> r) mempty x ]
  where
    rate = floorI fs
    bytes = 2 * U.length x
    w32 = BB.word32LE . fromIntegral
    soft v = clampv v (-0.1) 0.1

-- ---- 共通のキーと、音の入り切り
data Com = Com { cAuto, cOn, cUsed :: !Bool }   -- 自動デモ中か、音が入っているか、音を 1 度でも入れたか

com0 :: Com
com0 = Com True False False

manual :: Com -> Com                          -- 何かを動かしたら、自動デモを止める
manual c = c { cAuto = False }

-- A 自動　R はじめから　S 画面を保存（どれかなら Just）
commonKey :: String -> Env -> K -> (w -> Com) -> (Com -> w -> w) -> (w -> w) -> (Env -> w -> Picture) -> w -> Maybe (IO w)
commonKey file env k get put restart drawIt w = case k of
  KC 's' -> Just (saveSvg file env (drawIt env w) >> pure w)
  KC 'a' -> Just (pure (put (get w) { cAuto = not (cAuto (get w)) } w))
  KC 'r' -> Just (pure (let q = restart w in put (get w) { cAuto = True } q))
  _ -> Nothing

autoBadge :: Env -> Com -> Picture
autoBadge env c = txtR 14 (if cAuto c then terraC else dimC) (envW env - 230) (envH env - 14) (if cAuto c then "Auto demo (A: stop)" else "Manual (A: auto demo)")

firstClick :: Com -> Com                      -- 最初のクリックで音が入る
firstClick c = if cUsed c then c else c { cOn = True, cUsed = True }

toggleSound :: Com -> Com
toggleSound c = c { cOn = not (cOn c), cUsed = True }

soundBadge :: Env -> Com -> Picture
soundBadge env c = txt 14 (if cOn c then deepC else dimC) 30 (envH env - 14) (if cOn c then "Sound: on (Q: off)" else "Sound: off (click or Q: on; start with a low volume)")

-- ---- 自己テストの道具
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
drawSelfTest env rs = txtR 14 (if all snd rs then okC else badC) (envW env - 30) (envH env - 14) (selfTestLine rs)
