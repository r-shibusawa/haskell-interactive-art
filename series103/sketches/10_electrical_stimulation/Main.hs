-- ============================================
-- 10 電気刺激で筋を動かす ─ 神経の通り道に短い電気のパルスを送ると、筋が縮む（機能的電気刺激の模型）。
-- 刺激が弱いと何も起きず（しきい値）、強くすると参加する筋の線維が増え、やがて頭打ちになる。使いつづけると疲れて力が落ちる。
-- ひざから下を持ち上げて、目標の角度に保つ。決めた強さの刺激（フィードバックなし）と、角度を見て強さを直す刺激（PID）をくらべる
-- 運動：J·θ'' = 筋のトルク − m·g·l·sinθ − b·θ'。筋の活動と疲労は 1 次おくれ。4 次のルンゲ–クッタ法、刻み 5 ms
-- しくみの模型です。本物の刺激は専門家が安全を確かめて行うもので、まねをしてはいけません。PID の話は series20 へ
-- ↑↓ 目標の角度　W おもり（外からの変化）　← → 早送り　スペース 止める　R 最初から　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.List (foldl')
import qualified Data.Vector.Unboxed as U
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

iTh, iS, iMax, jLeg, mgl, visc, tMax, tauA, fMin, tauF, tauR, kP, kI, kD, dtSec, spanSec :: Double
iTh = 20                                      -- ★ しきい値 [mA]（模型の値）
iS = 25                                       -- ★ 効き方の広がり [mA]
iMax = 100                                    -- ★ 上限 [mA]
jLeg = 0.35                                   -- 慣性 [kg·m²]
mgl = 8.6                                     -- 重さのトルク [N·m]
visc = 2                                      -- 粘り [N·m·s]
tMax = 25                                     -- 筋の最大トルク [N·m]
tauA = 0.1                                    -- 筋の活動のおくれ [秒]
fMin = 0.3                                    -- 疲れきったときの力の割合
tauF = 25                                     -- 疲れる時定数 [秒]
tauR = 90                                     -- 回復する時定数 [秒]
kP = 40                                       -- ★ PID のゲイン（角度の差 [rad] → 電流 [mA]）
kI = 40
kD = 8
dtSec = 0.005                                 -- RK4 の刻み [秒]
spanSec = 60                                  -- グラフの長さ [秒]

-- ---- 模型。状態 y = [角度 θ, 角速度 ω, 筋の活動 a（0〜1）, 元気さ f（1 = 元気、疲れると fMin へ）]
recruit :: Double -> Double                   -- 刺激の強さ → 参加する線維の割合
recruit i = if i <= iTh then 0 else 1 - exp (negate (i - iTh) / iS)

invRecruit :: Double -> Double
invRecruit r = if r <= 0 then 0 else iTh - iS * log (1 - min 0.999 r)

deriv :: Double -> Double -> Vec -> Vec
deriv i extra y = U.fromListN 4
  [ om, (tMax * a * f - (mgl + extra) * sin th - visc * om) / jLeg, (recruit i - a) / tauA, negate (f - fMin) * a / tauF + (1 - f) * (1 - a) / tauR ]
  where (th, om, a, f) = (ix y 0, ix y 1, ix y 2, ix y 3)

data Leg = Leg { lFb :: !Bool, lY :: !Vec, lI, lSum :: !Double }   -- PID か、状態、刺激の強さ、積分の値

legNew :: Bool -> Leg
legNew fb = Leg fb (U.fromList [0, 0, 0, 1]) 0 0

toDeg, toRad :: Double -> Double
toDeg v = v * 180 / pi
toRad v = v * pi / 180

fixedI :: Double -> Double                    -- 元気で、おもりがないときに、ちょうど目標でつり合う強さ
fixedI deg = invRecruit (mgl * sin (toRad deg) / tMax)

legStep :: Double -> Double -> Leg -> Leg     -- 1 刻み：強さを決める → RK4 で進める
legStep deg extra l = l { lI = cur, lSum = s, lY = joint (rk4Step (deriv cur extra) dtSec (lY l)) }
  where
    e = toRad deg - ix (lY l) 0
    raw = iTh + kP * e + lSum l - kD * ix (lY l) 1
    !cur = if lFb l then clampv raw 0 iMax else fixedI deg
    !s = if lFb l && (raw == cur || (raw > iMax && e < 0) || (raw < 0 && e > 0)) then lSum l + kI * e * dtSec else lSum l   -- 上限・下限にいるときは積分を止める
    joint y | ix y 0 < -0.1 = y U.// [(0, -0.1), (1, 0)]                  -- 関節の動ける範囲
            | ix y 0 > 2 = y U.// [(0, 2), (1, 0)]
            | otherwise = y

runLeg :: Bool -> Double -> Double -> Double -> (Leg, Double)   -- sec 秒進めたあとの脚と、そのときの角度 [°]
runLeg fb deg extra sec = let l = go (jsRound (sec / dtSec)) (legNew fb) in (l, toDeg (ix (lY l) 0))
  where go k l = if k <= 0 then l else let !l' = legStep deg extra l in go (k - 1 :: Int) l'

data Rec = Rec { rT, rGo :: !Double, rA, rI, rFr :: !(Double, Double) }   -- 時刻、目標、2 本の脚の角度・刺激・元気さ

data World = World { wGoal, wLoad :: !Double, wFast, wTick :: !Int, wRun :: !Bool, wLegA, wLegB :: !Leg, wRec :: ![Rec], wAcc :: !Double }   -- wRec は新しい順（0.1 秒ごと）

world0 :: World
world0 = World 45 0 2 0 True (legNew False) (legNew True) [] 0

main :: IO ()
main = runSketch (sketch "103-10 Electrical stimulation" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure world0
  , skStep  = \_ dt w -> pure (step dt w)
  , skDraw  = draw
  , skEvent = event }

step :: Float -> World -> World
step dt w | not (wRun w) = w
          | otherwise = go n w { wAcc = acc - i2d n * dtSec }
  where
    acc = wAcc w + i2d (wFast w) * min 0.05 (realToFrac dt)
    n = floorI (acc / dtSec)
    go k v = if k <= 0 then v else let !v' = tick v in go (k - 1 :: Int) v'

tick :: World -> World
tick w = w { wLegA = a, wLegB = b, wTick = t, wRec = if t `mod` 20 == 0 then forceList (take 600 (r : wRec w)) else wRec w }
  where
    !a = legStep (wGoal w) (wLoad w) (wLegA w)
    !b = legStep (wGoal w) (wLoad w) (wLegB w)
    t = wTick w + 1
    two f = let !p = f a; !q = f b in (p, q)
    r = Rec (i2d t * dtSec) (wGoal w) (two (\l -> toDeg (ix (lY l) 0))) (two lI) (two (\l -> ix (lY l) 3))

-- いすにすわった脚の絵：もも（水平）と、ひざから下
drawLeg :: World -> Float -> Float -> Leg -> RGB -> String -> Picture
drawLeg w cx cy l c name = Pictures
  [ Color (col lineC) (bone 30 (cx - 120, cy) (cx, cy)), Color (col c) (Pictures [bone 24 (cx, cy) (fx, fy), bone 16 (fx, fy) (fx + 42 * cos a, fy - 42 * sin a)])
  , Color (col mageC) (dashLine 2 (cx, cy) (cx + 210 * sin g, cy + 210 * cos g))
  , Color (colA (60 + 190 * d2f (ix (lY l) 2)) ambrC) (Pictures [rectTL (cx - 100) (cy - 25) 24 10, rectTL (cx - 50) (cy - 25) 24 10])   -- 電極（明るさ = 筋の活動。点滅はさせない）
  , if wLoad w > 0 then Pictures [Color (col dimC) (circleAt fx fy 40), sayC "load" fx (fy + 5) 14 (col bgC)] else Blank
  , noteS 15 name (cx - 120) (cy - 48) c
  , note ("angle " ++ fmtN (toDeg (ix (lY l) 0)) 1 ++ " deg   current " ++ fmtN (lI l) 1 ++ " mA") (cx - 120) (cy + 222) inkC
  , note ("activity " ++ fmtN (100 * ix (lY l) 2) 0 ++ " %   freshness " ++ fmtN (100 * ix (lY l) 3) 0 ++ " %") (cx - 120) (cy + 242) dimC ]
  where
    a = d2f (ix (lY l) 0)
    g = d2f (toRad (wGoal w))
    fx = cx + 170 * sin a
    fy = cy + 170 * cos a
    bone s p q = Pictures [thickLine s p q, uncurry circleAt p s, uncurry circleAt q s]

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Move a muscle by electrical stimulation: correct it by watching the angle (model)"
      ("up/down: goal angle (" ++ showNum (wGoal w) ++ " deg)   W: load (" ++ (if wLoad w > 0 then "on" else "off") ++ ")   left/right: fast forward (x" ++ show (wFast w) ++ ")   space: " ++ (if wRun w then "pause" else "go on") ++ "   R: reset   S: save")
  , drawLeg w 170 172 (wLegA w) ambrC "fixed current (no feedback)", drawLeg w 170 508 (wLegB w) mintC "PID: watches the angle"
  -- 右上：時間変化
  , plotAxes ga "" "angle [deg] (dashed: goal)" [] [0, 45, 90], plotAxes gi "" "current [mA]" [] [0, iTh, 50, 100], plotAxes gf "time [s]" "freshness (fatigue)" [0, 20, 40, 60] [0, 0.5, 1]
  , dashCurve ga mageC 1.5 [ (x, rGo r) | (x, r) <- rec ]
  , Pictures [ Pictures [curveXY ga c 2.5 [ (x, f (rA r)) | (x, r) <- rec ], curveXY gi c 2 [ (x, f (rI r)) | (x, r) <- rec ], curveXY gf c 2 [ (x, f (rFr r)) | (x, r) <- rec ]] | (c, f) <- [(ambrC, fst), (mintC, snd)] ]
  , notes 440 738 19 dimC ["Tired muscle: same current, less force. The PID adds", "current, but there is a limit (" ++ showNum iMax ++ " mA)"]
  -- 右：効き方の曲線
  , plotAxes g "current [mA]" "share of active fibers" [0, iTh, 50, 100] [0, 0.5, 1], curveXY g skyC 2.5 [ (i, recruit i) | i <- [0 .. 100] ]
  , Pictures [ dotAt g c 12 (lI l) (recruit (lI l)) | (c, l) <- [(ambrC, wLegA w), (mintC, wLegB w)] ]
  , note "0 below threshold" (gX g iTh + 6) (gy g + gh g - 12) dimC
  , noteS 15 "distance from the goal" tx 420 inkC
  , Pictures [ noteS 15 (s ++ fmtN (toDeg (ix (lY l) 0) - wGoal w) 1 ++ " deg") tx y c | (s, l, y, c) <- [("fixed: ", wLegA w, 448, ambrC), ("PID: ", wLegB w, 474, mintC)] ]
  , note "torque needed at the goal" tx 520 inkC, note (fmtN ((mgl + wLoad w) * sin (toRad (wGoal w))) 1 ++ " N m (max " ++ showNum tMax ++ " N m)") tx 542 dimC
  , note "Only a model." tx 600 ambrC, notes tx 620 20 dimC ["Real stimulation is done", "by experts who check the", "safety. Do not imitate it."]
  , drawSelfTest env selfTest ]
  where
    t0 = maybe 0 rT (lastMay (wRec w))
    lastMay xs = if null xs then Nothing else Just (last xs)
    rec = [ (rT r - t0, r) | r <- reverse (wRec w) ]
    ga = graph 480 130 440 200 0 spanSec 0 100
    gi = graph 480 385 440 130 0 spanSec 0 iMax
    gf = graph 480 570 440 110 0 spanSec 0 1
    g = graph 990 130 (max 200 (envW env - 1040)) 200 0 iMax 0 1
    tx = 980

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just KU -> pure w { wGoal = min 80 (wGoal w + 5) }
  Just KD -> pure w { wGoal = max 10 (wGoal w - 5) }
  Just KR -> pure w { wFast = min 8 (wFast w * 2) }
  Just KL -> pure w { wFast = max 1 (wFast w `div` 2) }
  Just (KC 'w') -> pure w { wLoad = if wLoad w > 0 then 0 else 5 }
  Just (KC ' ') -> pure w { wRun = not (wRun w) }
  Just (KC 'r') -> pure world0
  Just (KC 's') -> saveSvg "electrical_stimulation" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. → で早送りして、60 秒たったときの 2 本の脚の角度をくらべよう。オレンジの脚が下がるのはなぜ？
-- 2. W でおもりをつけると、2 本の脚はどうなる？ PID の脚の刺激の強さは？
-- 3. 目標を 80° にして長く待つと、PID でも保てなくなることがある。刺激のグラフのどこを見れば分かる？
-- 4. ★ kI（積分のゲイン）を 0 にすると、目標との差は 0 になる？

-- ---- 自己テスト（模型の計算だけを使う）
selfTest :: [(String, Bool)]
selfTest =
  [ ("効き方の曲線：しきい値 " ++ showNum iTh ++ " mA まで 0、その先は増えつづけ、1 をこえずに頭打ち", all (\i -> recruit i == 0) [0 .. iTh] && and [ recruit i > recruit (i - 1) && recruit i < 1 | i <- [iTh + 1 .. 200] ] && recruit 200 > 0.99)
  , ("増え方はだんだん小さくなる（10 mA ごとの増えぶん）", all (\i -> recruit (i + 10) - recruit i < recruit i - recruit (i - 10) + 1e-12) [30, 40, 50, 60, 70] && near (recruit (invRecruit 0.4)) 0.4 1e-12)
  , ("一定の力でのつり合いの角度は、式 sinθ = 力 ÷ (m·g·l) と一致（1e-6 以内）", near (sin (ix rest 0)) (tMax * 0.1 / mgl) 1e-6)
  , ("粘りも筋もなければ、10 秒ゆらしてもエネルギーは保たれる（相対 1e-6 以内）", abs ((energy swung - energy (U.fromList [1, 0])) / energy (U.fromList [1, 0])) < 1e-6 && abs (ix swung 0) + abs (ix swung 1) > 0.01)
  , ("40 秒後：決めた強さだけの脚は疲れて " ++ fmtN ea 0 ++ "° ずれるが、PID の脚は目標の ±2° 以内（" ++ fmtN eb 2 ++ "°）", ea > 8 && eb < 2)
  , ("おもりをつけても、PID なら 30 秒後に ±2° 以内。刺激はいつも 0〜" ++ showNum iMax ++ " mA", abs (dc - 45) < 2 && lI lc >= 0 && lI lc <= iMax && lI lc > lI lb - 5)
  , ("元気さは " ++ showNum fMin ++ "〜1 の間で、使うほど下がる", ix (lY lb) 3 < 0.95 && ix (lY lb) 3 >= fMin && ix (lY la) 3 <= 1) ]
  where
    many k f y0 = foldl' (\y _ -> rk4Step f dtSec y) (U.fromList y0) [1 .. k :: Int]
    rest = many 4000 (\q -> U.fromList [ix q 1, (tMax * 0.1 - mgl * sin (ix q 0) - visc * ix q 1) / jLeg]) [0.3, 0]
    swung = many 2000 (\q -> U.fromList [ix q 1, negate mgl * sin (ix q 0) / jLeg]) [1, 0]
    energy s = 0.5 * jLeg * sq (ix s 1) - mgl * cos (ix s 0)
    (la, da) = runLeg False 45 0 40
    (lb, db) = runLeg True 45 0 40
    (lc, dc) = runLeg True 45 5 30
    ea = abs (da - 45)
    eb = abs (db - 45)

-- ==================================================
-- ここから下は「脳と機械をつなぐ道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（夜明けの実験室：青みがかった黒、ミントとやわらかいマゼンタ、オフホワイトの文字）
type Vec = U.Vector Double                    -- 信号や数の列

type RGB = (Float, Float, Float)

bgC :: RGB
bgC = (11, 17, 28)                            -- 背景（夜明け前の青みがかった黒）

inkC :: RGB
inkC = (240, 236, 226)                        -- 文字（オフホワイト）

mintC :: RGB
mintC = (122, 226, 190)

mageC :: RGB
mageC = (232, 138, 196)

ambrC :: RGB
ambrC = (246, 200, 110)

skyC :: RGB
skyC = (120, 180, 246)

okC :: RGB
okC = (122, 226, 150)

badC :: RGB
badC = (255, 116, 116)

dimC :: RGB
dimC = (150, 168, 186)

panelC :: RGB
panelC = (20, 30, 46)

lineC :: RGB
lineC = (52, 72, 96)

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

-- 配列の i 番目（なければ 0）
ix :: U.Vector Double -> Int -> Double
ix v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

-- リストの要素を全部、今すぐ計算する
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs

-- 数を書く（小数 d 桁。"-0.00" は "0.00" に）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "-" else "") ++ (if d > 0 then ip ++ "." ++ fp else ip)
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

sq :: Double -> Double
sq v = v * v

-- ---- 微分方程式の道具：4 次のルンゲ–クッタ法（RK4、固定刻み dt）。f y は変化の速さの列
rk4Step :: (Vec -> Vec) -> Double -> Vec -> Vec
rk4Step f dt y = U.zipWith5 (\v a b c d -> v + (dt / 6) * (a + 2 * b + 2 * c + d)) y k1 k2 k3 k4
  where
    k1 = f y
    k2 = f (go (dt / 2) k1)
    k3 = f (go (dt / 2) k2)
    k4 = f (go dt k3)
    go h k = U.zipWith (\v d -> v + h * d) y k

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

graph :: Float -> Float -> Float -> Float -> Double -> Double -> Double -> Double -> G
graph = G

unitPos :: Double -> Double -> Double -> Float
unitPos v a b = d2f (clampv ((v - a) / (b - a)) (-0.02) 1.02)

gX, gY :: G -> Double -> Float
gX g v = gx g + unitPos v (gx0 g) (gx1 g) * gw g
gY g v = gy g + gh g - unitPos v (gy0 g) (gy1 g) * gh g

-- 枠・目もりの線・数字・軸の名前（単位つき）
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures [plotPanel g xt yt, plotNames g xl yl xt yt]

plotPanel :: G -> [Double] -> [Double] -> Picture
plotPanel g xt yt = Pictures
  [ Color (col panelC) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Pictures [ vLine g (colA 130 lineC) 1 v | v <- xt ]
  , Pictures [ hLine g (colA 130 lineC) 1 v | v <- yt ]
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
               | otherwise = [(-0.5, -0.5), (0.5, -0.5), (0.5, 0.5), (-0.5, 0.5)]

-- (横の値, たての値) の列を折れ線に
curveXY :: G -> RGB -> Float -> [(Double, Double)] -> Picture
curveXY g c sw ps = Color (col c) (polyline sw [ (gX g x, gY g y) | (x, y) <- ps, isFin y ])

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
asciiText = concatMap (\c -> case c of { '∞' -> "inf"; '−' -> "-"; 'µ' -> "u"; '°' -> " deg"; _ -> [c] })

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

-- 左上の見出しと操作の説明（幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [say t 30 36 20 (col inkC), notes 30 60 18 dimC (wrapText (envW env - 60) s)]

-- 3 つの空白で区切った項目ごとに折り返す（項目の途中では切らない）
wrapText :: Float -> String -> [String]
wrapText w = go "" . items
  where
    items s = case s of
      "" -> []
      _ -> let (a, rest) = cut s in a : items rest
    cut s = case s of
      (' ' : ' ' : ' ' : rest) -> ("", dropWhile (== ' ') rest)
      (c : rest) -> let (a, r) = cut rest in (c : a, r)
      [] -> ("", "")
    go cur [] = [cur | not (null cur)]
    go cur (it : its)
      | null cur = go it its
      | textW (cur ++ "    " ++ it) 14 <= w = go (cur ++ "    " ++ it) its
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

-- 点線の折れ線（点の列を 2 つおきに休む）
dashCurve :: G -> RGB -> Float -> [(Double, Double)] -> Picture
dashCurve g c sw ps = Pictures (go ps)
  where go qs = case qs of
          [] -> []
          _ -> curveXY g c sw (take 7 qs) : go (drop 12 qs)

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
