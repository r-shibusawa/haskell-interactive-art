-- ============================================
-- 78-03 ばねで跳ねる ─ ばね付きの 1 本脚（SLIP：Spring-Loaded Inverted Pendulum）。体 = 質量 m の点、脚 = 質量のないばね
--   空中：放物線（式で解ける）。脚の先が地面に着いたら「立脚」：ばねの力 k(L0 − l) で押し返される（ルンゲ–クッタで解く）。脚が元の長さに戻ったら離れる
--   着地のときの脚の角度だけを決めると、次のてっぺんの高さと速さが決まる。何回も跳ね続けられる角度は、せまい範囲にだけある
-- 操作：↑↓ 着地の脚の角度 / ← → ばねの硬さ / スペース 止める / R はじめから
-- 脚の長さを変えるしくみ（リンク機構）はシリーズ 45 へ
-- ============================================
{-# LANGUAGE BangPatterns #-}
{-# OPTIONS_GHC -O2 #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM, forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.|.), (.&.))
import Data.List (foldl', sortBy)
import qualified Data.Map.Strict as M
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)


slM, slL0, slDt :: Double
slM = 80                                      -- ★ 体の質量（kg）
slL0 = 1.0                                    -- ★ 脚の自然な長さ（m）
slDt = 0.002                                  -- ★ ルンゲ–クッタの刻み（秒）

apex0 :: [Double]
apex0 = [0, 1.0, 5.0, 0]                      -- ★ はじめのてっぺん：x, 高さ y（m）, 前への速さ（m/s）, 上への速さ

-- 跳ねる体：状態 s = [x, y, vx, vy]、立脚か、足の位置 xf、着地の角度 th、ばね k、跳ねた回数、倒れた理由、着地の瞬間の状態
data Hop = Hop { hS :: [Double], hStance :: !Bool, hXf, hTh, hK :: !Double, hN :: !Int, hDead :: String, hTd :: [Double] }

data World = World
  { wDeg     :: !Double                       -- 着地の脚の角度（度）
  , wK       :: !Double                       -- ばねの硬さ
  , wHop     :: !Hop
  , wRunning :: !Bool
  , wTrail   :: [(Double, Double)]
  , wApex    :: [Double]                      -- てっぺんの高さ（最近 40 回）
  , wScan    :: [(Double, Int)]               -- 角度ごとの跳ね続けた回数
  , wScanI   :: !Int
  , wMsg     :: String
  , wTest    :: [(String, Bool)] }

hopNew :: Double -> Double -> Hop
hopNew deg k = Hop apex0 False 0 ((deg * pi) / 180) k 0 "" []

restart :: World -> World
restart w = w { wHop = hopNew (wDeg w) (wK w), wTrail = [], wApex = [at' apex0 1 0], wMsg = "", wScan = [], wScanI = 0 }

world0 :: World
world0 = restart (World 22.5 20000 (hopNew 22.5 20000) True [] [] [] 0 "" [])

main :: IO ()
main = runSketch (sketch "78-03 Spring hopping (SLIP)" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \_ _ w -> pure $! step w
  , skDraw  = draw
  , skEvent = event }

-- 立脚の運動方程式：m a = k (L0 − l) r/l − m g
stanceDeriv :: Double -> Double -> [Double] -> [Double]
stanceDeriv xf k s = case s of
  [x, y, vx, vy] -> let rx = x - xf
                        ry = y
                        l0 = hypot rx ry
                        l = if l0 == 0 || isNaN l0 then 1e-9 else l0
                        f = (k * (slL0 - l)) / (slM * l)
                    in [vx, vy, f * rx, f * ry - grav]
  _ -> [0, 0, 0, 0]

-- 力学的エネルギー（立脚のときはばねのエネルギーも）
energyOf :: Bool -> Double -> Double -> [Double] -> Double
energyOf stance xf k s =
  let x = at' s 0 0
      y = at' s 1 0
      vx = at' s 2 0
      vy = at' s 3 0
      e = 0.5 * slM * (vx * vx + vy * vy) + slM * grav * y
      l = hypot (x - xf) y
  in if stance then e + 0.5 * k * (slL0 - l) * (slL0 - l) else e

hopEnergy :: Hop -> Double
hopEnergy h = energyOf (hStance h) (hXf h) (hK h) (hS h)

flight :: [Double] -> Double -> [Double]
flight s t = let x = at' s 0 0; y = at' s 1 0; vx = at' s 2 0; vy = at' s 3 0
             in [x + vx * t, y + vy * t - (grav * t * t) / 2, vx, vy - grav * t]

-- ★ 時間 dt だけ進める。空中は式で、着地の瞬間も 2 次方程式で求める。立脚はルンゲ–クッタで、離れる瞬間は二分法で
-- 戻り値：(新しい状態, 最後のできごと, 途中のてっぺんの高さ)
hopAdvance :: Double -> Hop -> (Hop, String, [Double])
hopAdvance dt = go dt 0 "" []
  where
    go left guard ev apx h
      | left > 1e-12 && guard < (2000 :: Int) && null (hDead h) =
          let s = hS h
              y = at' s 1 0
              vy = at' s 3 0
          in if not (hStance h)
               then let yT = slL0 * cos (hTh h)
                        d = vy * vy + 2 * grav * (y - yT)
                        tHit = if d >= 0 then (vy + sqrt d) / grav else -1   -- 下りながら y = L0 cos θ になる時刻（2 次方程式）
                        tA = if vy > 0 then vy / grav else -1
                        h2 = min left tHit
                    in if tHit < 0 then (h { hDead = "apex too low to put the leg out" }, ev, apx)
                       else if tA > 0 && tA <= h2
                         then let s' = flight s tA in go (left - tA) (guard + 1) "apex" (apx ++ [at' s' 1 0]) h { hS = s' }
                         else let s' = flight s h2
                                  h' = if h2 == tHit then h { hS = s', hStance = True, hXf = at' s' 0 0 + slL0 * sin (hTh h), hTd = s', hN = hN h + 1 } else h { hS = s' }
                              in check' (left - h2) guard (if h2 == tHit then "touch" else ev) apx h'
               else let f = stanceDeriv (hXf h) (hK h)
                        hh = min slDt left
                        n = rk4 f s hh
                        ln = hypot (at' n 0 0 - hXf h) (at' n 1 0)
                    in if ln >= slL0 && at' n 2 0 * (at' n 0 0 - hXf h) + at' n 3 0 * at' n 1 0 > 0
                         then let bis (lo, hi) _ = let m = (lo + hi) / 2
                                                       q = rk4 f s m
                                                   in if hypot (at' q 0 0 - hXf h) (at' q 1 0) >= slL0 then (lo, m) else (m, hi)
                                  (_, hi) = foldl' bis (0, hh) [1 .. 50 :: Int]   -- 脚が伸びきった → 離れる瞬間を二分法で
                              in check' (left - hi) guard "lift" apx h { hS = rk4 f s hi, hStance = False }
                         else check' (left - hh) guard ev apx h { hS = n }
      | otherwise = (h, ev, apx)
    check' left guard ev apx h =
      let s = hS h
          dead | at' s 1 0 <= 0.05 = "the body hit the ground (fell)"
               | at' s 2 0 < 0 = "bounced backward"
               | at' s 1 0 > 5 = "jumped too high"
               | otherwise = ""
      in go left (guard + 1) ev apx h { hDead = dead }

-- その角度で何回跳ね続けられるか（最大 maxN 回）
hopsUntilFail :: Double -> Double -> Int -> Int
hopsUntilFail deg k maxN = go (0 :: Int) (hopNew deg k)
  where go i h | i < 400000 && hN h < maxN && null (hDead h) = let (h', _, _) = hopAdvance 0.02 h in go (i + 1) h'
               | otherwise = if null (hDead h) then hN h else hN h - 1

step :: World -> World
step w0 =
  let w1 = if wRunning w0 && null (hDead (wHop w0))
             then let (h, _, apx) = hopAdvance (1 / 60) (wHop w0)
                  in w0 { wHop = h, wTrail = pushCap 400 (at' (hS h) 0 0, at' (hS h) 1 0) (wTrail w0), wApex = foldl' (flip (pushCap 40)) (wApex w0) apx }
             else w0
      w2 = if not (null (hDead (wHop w1))) && null (wMsg w1) then w1 { wMsg = hDead (wHop w1) } else w1
      -- 角度ごとの調べ（1 コマに 2 つずつ）
      new = [ (deg, hopsUntilFail deg (wK w2) 20) | i <- take 2 [wScanI w2 .. 40], let deg = 14 + i2d i * 0.5 ]
      sc = wScan w2 ++ new
  in foldl' (\a (_, n) -> n `seq` a) () new `seq` w2 { wScan = sc, wScanI = wScanI w2 + length new }

draw :: Env -> World -> Picture
draw env w = view env
  [ gymFloor env
  , hudTitle env "Spring hopping: SLIP (one spring leg). The touchdown angle sets the next apex"
      "Up/Down touchdown leg angle   Left/Right spring stiffness   Space pause   R restart   (linkages: series 45)"
  -- ---- 横から見た図（1 m = 170 画素、カメラが体を追う）
  , Color (col ink) (lineW 2 (0, gyy) (1280, gyy))
  , Color (col linec) (Pictures [ lineW 1 (sx (i2d m), gyy) (sx (i2d m), gyy + 8) | m <- takeWhile (\m -> i2d m < cx + 6) [floorI (cx - 3) ..] ])
  , Color (colA 120 cblue) (polyline 2 [ (sx x, sy y) | (x, y) <- wTrail w ])
  , Color (col (if hStance h then lred else ink)) (polyline 3 pts)
  , Color (col ink) (circleAt (sx bx) (sy by) 34)
  , if hStance h then Blank else Pictures
      [ Color (col lred) (dashLine 1 4 4 (sx bx, sy by) (sx bx, gyy)), note (jsNum (wDeg w) ++ " deg") (sx bx - 60) (sy by + 60) lred 14 ]
  , if null (wMsg w) then Blank else sayC (wMsg w ++ " (R to try again)") 640 140 20 (col lred)
  -- ---- 数字
  , panelBox 840 100 400 136
  , note ("Touchdown angle th = " ++ jsNum (wDeg w) ++ " deg (from vertical)") 856 128 lred 15
  , note ("Spring k = " ++ jsNum (wK w) ++ " N/m   body " ++ jsNum slM ++ " kg") 856 152 ink 14
  , note ("Hops " ++ show (hN h) ++ "   forward speed " ++ fmtN vx 2 ++ " m/s") 856 176 ink 14
  , note ("Energy " ++ fmtN (hopEnergy h) 1 ++ " J (springs lose nothing)") 856 200 cblue 14
  , note (if hStance h then "stance: the spring compresses and extends" else "flight: a parabola") 856 224 dimc 14
  -- ---- グラフ：てっぺんの高さ、角度ごとの跳ね続けた回数
  , plotAxes g1 "hop (last 40)" "apex height (m)" [] [0, 0.5, 1, 1.5, 2]
  , Color (col cblue) (Pictures [ circleAt (gX g1 (i2d i)) (gY g1 a) 7 | (i, a) <- zip [0 :: Int ..] (wApex w) ])
  , plotAxes g2 "touchdown angle (deg)" "hops survived from the same apex (max 20)" [14, 18, 22, 26, 30, 34] [0, 10, 20]
  , Pictures [ Color (col (if n >= 20 then cgreen else corng)) (rectTL (gX g2 d - 5) (gY g2 (i2d n)) 10 (gY g2 0 - gY g2 (i2d n))) | (d, n) <- wScan w ]
  , Color (col lred) (lineW 2 (gX g2 (wDeg w), gy g2) (gX g2 (wDeg w), gy g2 + gh g2))
  , note "green = angles that kept hopping 20 times (apex height and speed come back)" 650 750 dimc 14
  , drawSelfTest env (wTest w) ]
  where
    h = wHop w
    s = hS h
    bx = at' s 0 0
    by = at' s 1 0
    vx = at' s 2 0
    cx = bx
    gyy = 430
    sx x = 380 + f2 (x - cx) * 170
    sy y = gyy - f2 y * 170
    fx = if hStance h then hXf h else bx + slL0 * sin (hTh h)
    fy = if hStance h then 0 else by - slL0 * cos (hTh h)
    l0 = hypot (fx - bx) (fy - by)
    l = if l0 == 0 || isNaN l0 then 1e-9 else l0
    ux = (fx - bx) / l
    uy = (fy - by) / l
    pts = [ (sx (bx + ux * l * t - uy * wd), sy (by + uy * l * t + ux * wd))
          | i <- [0 .. 16 :: Int], let t = i2d i / 16, let wd = if i == 0 || i == 16 then 0 else if odd i then 0.05 else -0.05 ]
    g1 = G 70 510 480 190 0 40 0 2
    g2 = G 650 510 580 190 13.5 34.5 0 20

event :: Env -> Event -> World -> IO World
event _ ev w = pure $! case ev of
  EventKey (SpecialKey KeyUp) Down _ _ -> restart w { wDeg = min 34 (wDeg w + 0.5) }
  EventKey (SpecialKey KeyDown) Down _ _ -> restart w { wDeg = max 14 (wDeg w - 0.5) }
  EventKey (SpecialKey KeyRight) Down _ _ -> restart w { wK = min 40000 (wK w + 2000) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> restart w { wK = max 10000 (wK w - 2000) }
  EventKey (SpecialKey KeySpace) Down _ _ -> w { wRunning = not (wRunning w) }
  EventKey (Char c) Down _ _ | c `elem` "rR" -> restart w
  _ -> w

-- ---------- やってみよう ----------
-- 1. 角度を大きくする（脚を前に出す）と、速さは減る？ 増える？ 小さくすると？
-- 2. 緑の範囲の中でも、てっぺんの高さは毎回少しずつ変わる。ある高さに落ち着いていく？
-- 3. ← → でばねを硬くすると、緑の範囲はどこへ動く？ 広くなる？
-- 4. 人が走るとき、着地の脚の角度を毎回少しずつ変えている。前の速さで角度を決める決まりを作ってみよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let h0 = hopNew 24 20000
      e0 = hopEnergy h0
      run t h st drift
        | t < 1.2 && null (hDead h) = let (h', _, _) = hopAdvance 0.01 h
                                      in run (t + 0.01) h' (st ++ [hStance h']) (maxN drift (abs (hopEnergy h' - e0)))
        | otherwise = (st, drift)
      (phs, maxDrift) = run 0 h0 [] 0
      f = flight [0, 1, 5, 2] 0.3
      untilStance g = if hStance g then g else let (g', _, _) = hopAdvance 0.01 g in untilStance g'
      g = untilStance (hopNew 24 20000)
      td = hTd g
      ss = [0.1, 0.9, 5, -1]
      num = energyOf True 0.4 20000 (rk4 (stanceDeriv 0.4 20000) ss 1e-4) - energyOf True 0.4 20000 ss
  in [ ("立脚（ばね）と空中の両方を通って、エネルギーが保存される（ずれ < 1e-6 × E）", or phs && not (and phs) && maxDrift < 1e-6 * e0)
     , ("空中は放物線：前への速さは一定、高さは y0 + vy t − g t²/2（ぴったり）", at' f 2 0 == 5 && near (at' f 1 0) (1 + 0.6 - (grav * 0.09) / 2) 1e-12)
     , ("着地の瞬間、脚の長さ = 自然な長さ、角度 = 決めた角度（誤差 < 1e-9）"
       , near (hypot (at' td 0 0 - hXf g) (at' td 1 0)) slL0 1e-9 && near (atan2 (hXf g - at' td 0 0) (at' td 1 0)) ((24 * pi) / 180) 1e-9)
     , ("立脚の 1 刻み（1e-4 秒）でもエネルギーが変わらない（誤差 < 1e-7 J）", abs num < 1e-7) ]

-- ==================================================
-- ここから下は「歩く・つかむの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（体育館：明るい木の床、こげ茶の文字、コートの青い線と赤い線）
type RGB = (Float, Float, Float)

bgc, ink, cblue, lred, cgreen, corng, cpurp, dimc, panelc, linec, plank :: RGB
bgc = (238, 218, 182)                         -- 背景（体育館の床）
ink = (62, 40, 24)                            -- 文字（こげ茶）
cblue = (28, 84, 170)
lred = (198, 42, 38)
cgreen = (36, 128, 68)
corng = (214, 116, 16)
cpurp = (118, 64, 160)
dimc = (118, 92, 66)
panelc = (250, 240, 220)
linec = (196, 166, 124)
plank = (228, 204, 162)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

mixCol :: RGB -> RGB -> Float -> RGB
mixCol (a0, a1, a2) (b0, b1, b2) u = (a0 + (b0 - a0) * u, a1 + (b1 - a1) * u, a2 + (b2 - a2) * u)

-- −π〜π に（JavaScript の % と同じ）
wrapPi :: Double -> Double
wrapPi a0 = let a = jsMod a0 (2 * pi)
                a1 = if a > pi then a - 2 * pi else a
            in if a1 < negate pi then a1 + 2 * pi else a1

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

ceilI :: Double -> Int
ceilI v = negate (floorI (negate v))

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

hypot :: Double -> Double -> Double          -- Math.hypot(a, b)：hypotJs [a, b] と同じ計算を速く
hypot a b
  | isInfinite a || isInfinite b = 1 / 0
  | isNaN a || isNaN b = 0 / 0
  | mx == 0 = 0
  | otherwise = let n1 = aa / mx
                    p1 = n1 * n1
                    c1 = p1 - p1
                    n2 = bb / mx
                    s2 = n2 * n2 - c1
                in sqrt (p1 + s2) * mx
  where aa = abs a
        bb = abs b
        mx = if bb > aa then bb else aa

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

-- 最初にいちばん大きい値の番号（同点なら小さい番号）
argMax :: [Double] -> Int
argMax xs = fst (foldl' (\(bi, bv) (i, v) -> if v > bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))

joinWith :: String -> [String] -> String
joinWith sep xs = case xs of
  [] -> ""
  (a : rest) -> a ++ concatMap (sep ++) rest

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


meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

-- Math.sign（0 は 0、NaN は NaN）
jsSign :: Double -> Double
jsSign v = if v > 0 then 1 else if v < 0 then -1 else v

-- +v.toFixed(d)（小数 d 桁に丸めた数）
fixedNum :: Int -> Double -> Double
fixedNum d v
  | not (isFin v) = v
  | otherwise = let n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer
                    r = fromRational (fromIntegral n / 10 ^ d) :: Double
                in if v < 0 then negate r else r

-- 3 けたごとにコンマ（toLocaleString）
commas :: Int -> String
commas n
  | n < 0 = '-' : commas (negate n)
  | otherwise = let s = show n
                    grp xs = if length xs <= 3 then [xs] else let (a, b) = splitAt (length xs - 3) xs in grp a ++ [b]
                in joinWith "," (grp s)

sq :: Double -> Double                        -- 2 乗（x ** 2）
sq v = v * v

type Arr = U.Vector Double                    -- 数の並び（点の集まり [x0, y0, x1, y1, …] など）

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

rndInt :: Int -> R Int                        -- 0〜n−1 の整数（p5.js 版の rndInt）
rndInt n = do u <- rnd; pure (min (n - 1) (floor (u * i2d n)))

rndRange :: Double -> Double -> R Double      -- a〜b の小数（p5.js 版の rndRange）
rndRange a b = do u <- rnd; pure (a + (b - a) * u)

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

-- いまの列の状態を取り出す・入れる（世界ごとの乱数とまぜて使うとき）
getRng :: R Rng
getRng = R (\s -> (s, s))

putRng :: Rng -> R ()
putRng g = R (\_ -> ((), g))

-- ---- 4 次のルンゲ–クッタ法：s' = f(s) を dt だけ進める（s は数のリスト）
rk4 :: ([Double] -> [Double]) -> [Double] -> Double -> [Double]
rk4 f s dt =
  let add a b h = zipWith (\x y -> x + h * y) a b
      k1 = f s
      k2 = f (add s k1 (dt / 2))
      k3 = f (add s k2 (dt / 2))
      k4 = f (add s k3 dt)
  in zipWith5' (\x a b c d -> x + (dt / 6) * (a + 2 * b + 2 * c + d)) s k1 k2 k3 k4

zipWith5' :: (a -> b -> c -> d -> e -> f) -> [a] -> [b] -> [c] -> [d] -> [e] -> [f]
zipWith5' g (a : as) (b : bs) (c : cs) (d : ds) (e : es) = g a b c d e : zipWith5' g as bs cs ds es
zipWith5' _ _ _ _ _ _ = []

-- ---- 線形倒立振子モデル（LIPM）：重心の高さ z を一定に保つと、足 p のまわりで x'' = (g / z)(x − p)。解は cosh と sinh で書ける
grav :: Double
grav = 9.81                                   -- 重力（m/s²）

comZ :: Double
comZ = 0.8                                    -- ★ 重心の高さ（m）

tcOf :: Double -> Double                      -- 時定数 Tc = √(z/g)（倒れる速さの目安）
tcOf z = sqrt (z / grav)

-- 式の答え：x(t) = p + (x0 − p) cosh(t/Tc) + Tc v0 sinh(t/Tc)。(位置, 速さ)
lipmAt :: Double -> Double -> Double -> Double -> Double -> (Double, Double)
lipmAt x0 v0 p t tc =
  let c = cosh (t / tc)
      s = sinh (t / tc)
  in (p + (x0 - p) * c + tc * v0 * s, ((x0 - p) / tc) * s + v0 * c)

-- 同じものを数値で（ルンゲ–クッタで n 歩）
lipmRK4 :: Double -> Double -> Double -> Double -> Double -> Int -> (Double, Double)
lipmRK4 x0 v0 p t tc n =
  let f q = case q of
        [a, b] -> [b, (a - p) / (tc * tc)]
        _ -> [0, 0]
      s = foldl' (\st _ -> rk4 f st (t / i2d n)) [x0, v0] [1 .. n]
  in (at' s 0 0, at' s 1 0)

captureOf :: Double -> Double -> Double -> Double   -- キャプチャポイント ξ = x + Tc·v（ここに足を置けば止まれる）
captureOf x v tc = x + v * tc

orbitE :: Double -> Double -> Double -> Double -> Double   -- 軌道エネルギー（片足の間は一定）
orbitE x v p tc = 0.5 * v * v - (0.5 * (x - p) * (x - p)) / (tc * tc)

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

-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> thickPath w pts
  _ -> Blank

-- arr !! i を x = i に（drawCurveX は x = xs !! i）。長いときは間引いて 600 点まで
drawCurve :: G -> [Double] -> RGB -> Float -> Picture
drawCurve g arr = drawCurveX g (map i2d [0 :: Int ..]) arr

drawCurveX :: G -> [Double] -> [Double] -> RGB -> Float -> Picture
drawCurveX g xs arr c sw =
  let n = length arr
      stride = max 1 ((n + 599) `div` 600)
      pts = [ (gX g x, gY g v) | (i, x, v) <- zip3 [0 :: Int ..] xs arr, i `mod` stride == 0, isFin v ]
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


log10s :: Double -> Double
log10s v = logBase 10 (maxN 1e-9 v)

-- 矢印（線の色で先も塗る。長さ 0 なら描かない）
arrowTo :: Float -> Color -> (Float, Float) -> (Float, Float) -> Float -> Picture
arrowTo sw c (x1, y1) (x2, y2) hs0 =
  let l = hyp (x2 - x1) (y2 - y1)
      ux = (x2 - x1) / l
      uy = (y2 - y1) / l
      hs = min hs0 (l * 0.6)
  in if not (l >= 1e-6) then Blank else
     Color c (Pictures [ lineW sw (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
                       , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ])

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
          'ω' -> "w"; 'τ' -> "tau"; 'Δ' -> "d"; '°' -> " deg"; '²' -> "^2"; '³' -> "^3"; 'μ' -> "mu"; '±' -> "+-"
          'σ' -> "s"; 'λ' -> "lambda"; 'ᵀ' -> "^T"; '√' -> "sqrt"; '≠' -> "!="; '⁴' -> "^4"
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
frameTL wt x y w h = thickPath wt [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y - wt / 2)]

hyp :: Float -> Float -> Float
hyp a b = sqrt (a * a + b * b)

-- 太さ wt の線分
lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture
lineW = thickLine

-- 線分を長方形 (bx, by, bw, bh) の中だけに切る（はみ出す部分を描かない。リャン-バースキー法）
clipSeg :: (Float, Float, Float, Float) -> (Float, Float) -> (Float, Float) -> Maybe ((Float, Float), (Float, Float))
clipSeg (bx, by, bw, bh) (x1, y1) (x2, y2) =
  let dx = x2 - x1
      dy = y2 - y1
      edges = [(-dx, x1 - bx), (dx, bx + bw - x1), (-dy, y1 - by), (dy, by + bh - y1)]
      step Nothing _ = Nothing
      step (Just (t0, t1)) (p, q)
        | p == 0 = if q < 0 then Nothing else Just (t0, t1)
        | p < 0 = let r = q / p in if r > t1 then Nothing else Just (max t0 r, t1)
        | otherwise = let r = q / p in if r < t0 then Nothing else Just (t0, min t1 r)
  in case foldl' step (Just (0, 1)) edges of
       Just (t0, t1) | not (isNaN x1 || isNaN y1 || isNaN x2 || isNaN y2) -> Just ((x1 + t0 * dx, y1 + t0 * dy), (x1 + t1 * dx, y1 + t1 * dy))
       _ -> Nothing

-- 長方形の中だけに描く線分（太さ wt）
lineIn :: (Float, Float, Float, Float) -> Float -> (Float, Float) -> (Float, Float) -> Picture
lineIn box wt a b = maybe Blank (uncurry (lineW wt)) (clipSeg box a b)

-- 点 (x, y) が長方形 (bx, by, bw, bh) の中か（左上を含み、右下を含まない）
inBox :: (Float, Float) -> (Float, Float, Float, Float) -> Bool
inBox (mx, my) (bx, by, bw, bh) = mx >= bx && mx < bx + bw && my >= by && my < by + bh

-- パネル（p5.js 版の角の丸い長方形）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Color (col panelc) (rectTL x y w h)

-- 左上の見出しと操作の説明（説明は幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (say t 30 38 22 (col ink) : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])


-- 点線（太さ wt、線 dash・すき間 gap の長さ）
dashLine :: Float -> Float -> Float -> (Float, Float) -> (Float, Float) -> Picture
dashLine wt dash gap (x1, y1) (x2, y2) =
  let l = hyp (x2 - x1) (y2 - y1)
      ux = (x2 - x1) / max 1e-6 l
      uy = (y2 - y1) / max 1e-6 l
      n = if isNaN l then 0 else min 400 (ceiling (l / (dash + gap)) :: Int)
  in Pictures [ lineW wt (x1 + ux * a, y1 + uy * a) (x1 + ux * b, y1 + uy * b)
              | k <- [0 .. n - 1], let a = i2f k * (dash + gap), let b = min l (a + dash), b > a ]

-- 点線の折れ線
dashPath :: Float -> Float -> Float -> [(Float, Float)] -> Picture
dashPath wt dash gap pts = Pictures (zipWith (dashLine wt dash gap) pts (drop 1 pts))

-- 体育館の床板（板ごとに少しだけ色をかえる。乱数は使わない）
gymFloor :: Env -> Picture
gymFloor env = Pictures (concat
  [ [ Color (col (r0 - 4 * k, g0 - 4 * k, b0 - 5 * k)) (rectTL x y 420 36) | x <- xs, let k = f2 (sin (i2d r * 12.9 + realToFrac x * 0.037) * 0.5 + 0.5) ]
    ++ [ Color (col plank) (rectTL x y 2 36) | x <- xs ] ++ [Color (col plank) (rectTL 0 y (envW env) 1)]
  | r <- [0 .. ceiling (envH env / 36) - 1 :: Int], let y = 36 * i2f r
  , let off = i2f ((r * 157) `mod` 420), let xs = takeWhile (< envW env) [negate off, 420 - off ..] ])
  where (r0, g0, b0) = bgc

-- 数の世界 → 画面：VW 原点の画面の位置 (vox, voy) と 1 あたりの画素数 vs。y は上向き
data VW = VW { vox, voy, vs :: !Float }

vX :: VW -> Double -> Float
vX vw x = vox vw + f2 x * vs vw

vY :: VW -> Double -> Float
vY vw y = voy vw - f2 y * vs vw

vP :: VW -> (Double, Double) -> (Float, Float)
vP vw (x, y) = (vX vw x, vY vw y)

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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col cgreen else col lred)
