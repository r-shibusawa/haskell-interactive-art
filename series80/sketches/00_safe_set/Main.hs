-- ============================================
-- 80-00 安全な集合 ─ 壁に向かって走る台車。「止まれ」と決めてから反応時間 tr はそのまま進み、そのあと一定の減速 a で止まる。
-- 止まるまでの距離 = v·tr + v²/(2a)。壁までの距離がこれ以上ある「位置と速度の組」が安全な集合（下の図の緑）。
-- 集合の外（黄色のしま）に出たら、そのあと何をしても壁に間に合わない。見張り役は、集合のふちに来たら必ずブレーキを入れる
-- （ブレーキや速さの制御そのもの、状態空間の考え方はシリーズ 20 へ）
-- 操作：位相図をクリック その位置と速度から「止まれ」/ スペース 今すぐ止まれ / M 見張り役 あり ⇔ なし / ↑↓ 反応時間 / ← → ブレーキの強さ / R 最初から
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

wall :: Double
wall = 10                                     -- ★ 壁の位置（m）

trs, decs :: [Double]
trs = [0, 0.25, 0.5, 1, 1.5]                  -- ★ 反応時間の候補（秒）
decs = [2, 4, 6, 8]                           -- ★ ブレーキの減速の候補（m/s²）

acc0, vtop, margin :: Double
acc0 = 1.5                                    -- ★ 走るときの加速（m/s²）
vtop = 8                                      -- ★ いちばん速い速さ（m/s）
margin = 0.2                                  -- ★ 見張り役が残しておく余り（m）

-- 台車の状態：走る → 反応中 → ブレーキ → 止まった / ぶつかった
data Phase = Drive | React | Brake | Stop | Crash deriving (Eq, Show)

data Cart = Cart { cX, cV :: !Double, cPh :: !Phase, cTimer :: !Double, cWait :: !Int, cHitV :: !Double }

-- 結果：(止まったか, 壁までの距離 か ぶつかった速さ, 反応時間, 減速)
type Result = (Bool, Double, Double, Double)

data World = World
  { wTr, wDec :: !Int
  , wWatch    :: !Bool
  , wCart     :: !Cart
  , wTrail    :: Seq.Seq (Double, Double)      -- 位相図の上の足あと（位置, 速さ）
  , wRes      :: [Result]
  , wTest     :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "80-00 Safe set" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \_ _ w -> pure (step w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World 2 1 True (newCart 0.3 0 Drive) Seq.empty [] []

newCart :: Double -> Double -> Phase -> Cart
newCart x v ph = Cart x v ph 0 0 0

resetCart :: World -> World
resetCart w = w { wCart = newCart 0.3 0 Drive, wTrail = Seq.empty }

-- この x より左なら間に合う（安全な集合のふち）
boundaryX :: Double -> Double -> Double -> Double
boundaryX v a tr = wall - brakeDist v a tr

-- 1 コマ（1/60 秒）
cartStep :: Double -> Double -> Bool -> Double -> Cart -> Cart
cartStep a tr watch dt c0 = stopCheck (crashCheck moved)
  where
    moved = case cPh c0 of
      Drive ->
        let v = min vtop (cV c0 + acc0 * dt)
            x = cX c0 + v * dt
            c1 = c0 { cV = v, cX = x }
        in if watch && x + v * dt >= boundaryX v a tr - margin then c1 { cPh = React, cTimer = 0 } else c1   -- 次のコマでふちを越えそうなら「止まれ」
      React ->
        let h = min dt (tr - cTimer c0)
            c1 = c0 { cX = cX c0 + cV c0 * max 0 h, cTimer = cTimer c0 + dt }
            rest = dt - max 0 h
        in if cTimer c1 >= tr - 1e-12 then (let c2 = c1 { cPh = Brake } in if rest > 1e-12 then brakeFor a rest c2 else c2) else c1
      Brake -> brakeFor a dt c0
      _ -> c0
    crashCheck c = if cX c >= wall && cPh c /= Crash && cPh c /= Stop then c { cHitV = cV c, cX = wall, cV = 0, cPh = Crash } else c
    stopCheck c = if cPh c == Brake && cV c <= 0 then c { cV = 0, cPh = Stop } else c

brakeFor :: Double -> Double -> Cart -> Cart
brakeFor a dt c =
  if cV c <= a * dt then c { cX = cX c + (cV c * cV c) / (2 * a), cV = 0 }
  else c { cX = cX c + cV c * dt - 0.5 * a * dt * dt, cV = cV c - a * dt }

orderStop :: Cart -> Cart
orderStop c = if cPh c == Drive then c { cPh = React, cTimer = 0 } else c

step :: World -> World
step w0 =
  let tr = at' trs (wTr w0) 0.5
      a = at' decs (wDec w0) 4
      c1 = cartStep a tr (wWatch w0) (1 / 60) (wCart w0)
      tr1 = Seq.drop (max 0 (Seq.length tr0 - 2000)) tr0 where tr0 = wTrail w0 Seq.|> (cX c1, cV c1)
      done = cPh c1 == Stop || cPh c1 == Crash
      c2 = if done then c1 { cWait = cWait c1 + 1 } else c1
      res = if done && cWait c2 == 1
              then take 5 ((cPh c2 == Stop, if cPh c2 == Stop then wall - cX c2 else cHitV c2, tr, a) : wRes w0)
              else wRes w0
      w1 = w0 { wCart = c2, wTrail = tr1, wRes = res }
  in if done && cWait c2 > 120 then resetCart w1 else w1

-- 位相図の場所
plotG :: G
plotG = G 70 300 700 400 0 wall 0 vtop

draw :: Env -> World -> Picture
draw env w = view env
  [ navyBoard env
  , hudTitle env "Safe set: the (position, speed) pairs that can still stop before the wall"
      "Click the phase plot: order a stop from that state   Space stop now   M monitor on / off   Up/Down reaction time   <- -> brake strength   R start over"
  -- ---- 上：横から見た線路と台車
  , Color (col linec) (lineW 2 (tx 0, ty + 22) (tx wall, ty + 22))
  , Pictures [ sayT (show m ++ " m") (tx (i2d m)) (ty + 28) 14 (col dimc) True | m <- [0 .. 10 :: Int] ]
  , hazardRect (tx wall) (ty - 60) 26 82 (col amb) 10 False
  , if cPh c == Drive
      then Pictures [ Color (col (if cX c + sb <= wall then grn else amb)) (dashLine 3 (tx (cX c)) (ty - 40) (tx (min (wall + 0.8) (cX c + sb))) (ty - 40) 6 4)
                    , say ("stopping distance " ++ fmtN sb 2 ++ " m") (tx (cX c)) (ty - 48) 14 (col dimc) ]
      else Blank
  , Color (col (if cPh c == Crash then coral else ink)) (rectTL (tx (cX c) - 40) (ty - 22) 40 34)
  , Color (col bgc) (Pictures [circleAt (tx (cX c) - 30) (ty + 14) 14, circleAt (tx (cX c) - 10) (ty + 14) 14])
  , note ("v = " ++ fmtN (cV c) 2 ++ " m/s   " ++ lab) 70 128 (if cPh c == Crash then coral else ink) 16
  -- ---- 下左：位相図（横 = 位置、縦 = 速さ）
  , plotAxes g "position x [m] -> wall" "speed v [m/s]" [0, 2, 4, 6, 8, 10] [0, 2, 4, 6, 8]
  , Color (colA 60 grn) (Polygon ((gX g 0, gY g 0) : bpts ++ [(gX g 0, gY g vtop)]))
  , Color (col bgc) (Pictures [ Polygon [p, q, (gX g wall, snd q), (gX g wall, snd p)] | (p, q) <- zip bpts (drop 1 bpts) ])
  , hazardPoly outPoly (gx g) (gy g) (gw g) (gh g) (colA 90 amb) 18
  , Color (col grn) (polyline 3 [ (gX g (boundaryX v a tr), gY g v) | v <- vs, boundaryX v a tr >= 0 ])
  , Color (colA 150 ink) (Pictures [ lineW 1.5 p q | (k, p, q) <- zip3 [0 :: Int ..] pz (drop 1 pz), even k ])
  , Color (col sky) (polyline 2 [ (gX g x, gY g v) | (k, (x, v)) <- zip [0 :: Int ..] (toList (wTrail w)), k `mod` 4 == 0 || k == Seq.length (wTrail w) - 1 ])
  , Color (col sky) (circleAt (gX g (cX c)) (gY g (cV c)) 12)
  , note "Green = safe set (can stop in time)   Stripes = too late whatever you do   White dots = edge for reaction time 0" 70 758 dimc 14
  , note "The set assumes 'stop ordered now': a cart already reacting can still stop inside the stripes." 70 778 dimc 14
  -- ---- 右：式と結果
  , panelBox rx 300 420 230
  , note "stopping distance = v.tr + v^2 / (2a)" (rx + 16) 332 amb 17
  , note ("reaction tr = " ++ jsNum tr ++ " s    brake a = " ++ jsNum a ++ " m/s^2") (rx + 16) 364 ink 15
  , note (if wWatch w then "monitor: ON (always brakes " ++ jsNum margin ++ " m before the edge)" else "monitor: OFF (stop it yourself with Space)") (rx + 16) 392 (if wWatch w then grn else amb) 15
  , note ((if ordered then "stop ordered: distance left to stop = " else "stopping distance at this speed = ") ++ fmtN rem' 2 ++ " m") (rx + 16) 424 ink 15
  , note ("distance to wall = " ++ fmtN (wall - cX c) 2 ++ " m  -> " ++ (if inTime then "still in time" else "too late")) (rx + 16) 450 (if inTime then grn else amb) 15
  , note ("fastest speed that stops within 5 m = " ++ fmtN (maxSafeSpeed 5 a tr) 2 ++ " m/s") (rx + 16) 478 ink 14
  , note "2x the speed -> 4x the braking part" (rx + 16) 506 dimc 14
  , note "Recent results" rx 570 ink 15
  , Pictures [ note ((if ok then "OK stopped: " ++ fmtN d 2 ++ " m to the wall" else "x crashed at " ++ fmtN d 2 ++ " m/s") ++ " (tr " ++ jsNum t ++ " s, a " ++ jsNum b ++ ")")
                    rx (596 + i2f i * 24) (if ok then grn else coral) 14
             | (i, (ok, d, t, b)) <- zip [0 :: Int ..] (wRes w) ]
  , drawSelfTest env (wTest w) ]
  where
    tr = at' trs (wTr w) 0.5
    a = at' decs (wDec w) 4
    c = wCart w
    tx x = 70 + f2 x * 112
    ty = 190
    sb = brakeDist (cV c) a tr
    lab = case cPh c of
      Drive -> "driving"
      React -> "reacting (not slowing down yet)"
      Brake -> "braking"
      Stop -> "stopped: " ++ fmtN (wall - cX c) 2 ++ " m to the wall"
      Crash -> "crashed at " ++ fmtN (cHitV c) 2 ++ " m/s"
    g = plotG
    vs = [ vtop * i2d i / 80 | i <- [0 .. 80 :: Int] ]
    bpts = [ (gX g (maxN 0 (boundaryX v a tr)), gY g v) | v <- vs ]
    outPoly = (gX g wall, gY g 0) : bpts ++ [(gX g wall, gY g vtop)]
    pz = [ (gX g (boundaryX v a 0), gY g v) | v <- vs, boundaryX v a 0 >= 0 ]
    rx = 820
    ordered = cPh c == React || cPh c == Brake
    rem' = case cPh c of     -- 「止まれ」のあとは、残りの距離
      React -> cV c * maxN 0 (tr - cTimer c) + (cV c * cV c) / (2 * a)
      Brake -> (cV c * cV c) / (2 * a)
      Drive -> sb
      _ -> 0
    inTime = cX c + rem' <= wall + 1e-9

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (MouseButton LeftButton) Down _ pos ->
    let (mx, my) = toP5 env pos
        g = plotG
    in if mx > gx g && mx < gx g + gw g && my > gy g && my < gy g + gh g
         then pure w { wCart = orderStop (newCart (clampv (realToFrac ((mx - gx g) / gw g) * wall) 0 (wall - 0.01))
                                                   (clampv (realToFrac ((gy g + gh g - my) / gh g) * vtop) 0 vtop) Drive)
                     , wTrail = Seq.empty }
         else pure w
  EventKey (SpecialKey KeySpace) Down _ _ -> pure w { wCart = orderStop (wCart w) }
  EventKey (SpecialKey KeyUp) Down _ _ -> pure w { wTr = min (length trs - 1) (wTr w + 1) }
  EventKey (SpecialKey KeyDown) Down _ _ -> pure w { wTr = max 0 (wTr w - 1) }
  EventKey (SpecialKey KeyRight) Down _ _ -> pure w { wDec = min (length decs - 1) (wDec w + 1) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure w { wDec = max 0 (wDec w - 1) }
  EventKey (Char ch) Down _ _
    | ch == 'm' || ch == 'M' -> pure w { wWatch = not (wWatch w) }
    | ch == 'r' || ch == 'R' -> pure (resetCart w) { wRes = [] }
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. M で見張り役を切って、スペースで自分で止めよう。緑の中で押せば必ず間に合う。しまの中で押すと？
-- 2. 反応時間を 0 → 1.5 秒にすると、緑の形はどう変わる？（白い点線と比べる）
-- 3. 位相図の、緑のふちのすぐ内側とすぐ外側をクリックしてくらべよう
-- 4. 速さ 6 m/s、反応時間 0.5 秒、a = 4 m/s² のとき、止まるまでの距離を手で計算して、図で確かめよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let a = 4
      tr = 0.5
      dt = 1 / 60
      -- 二分法：シミュレーションで「ちょうど壁で止まる」出発点をさがす
      bisect v = fst (foldl' (\(lo, hi) _ -> let m = (lo + hi) / 2 in if stopSim m v a tr dt <= wall then (m, hi) else (lo, m)) (-50, wall) [1 .. 80 :: Int])
      ok1 = and [ abs (bisect v - boundaryX v a tr) <= 1e-6 | v <- [1, 3, 5, 7] ]
      ok2 = and [ near (stopSim 2 v a tr dt) (2 + brakeDist v a tr) 1e-9 | v <- [1, 3, 5, 7] ]
      run n c = foldl' (\c' _ -> cartStep a tr False dt c') c [1 .. n :: Int]
      ins = and [ let c = run 900 (orderStop (newCart (boundaryX v a tr - 0.05) v Drive)) in cPh c == Stop && cX c <= wall | v <- [2, 4, 6] ]
      outs = and [ cPh (run 900 (orderStop (newCart (boundaryX v a tr + 0.05) v Drive))) == Crash | v <- [2, 4, 6] ]
      runWatch b t = let go k c = if k >= (1800 :: Int) || cPh c == Stop || cPh c == Crash then c else go (k + 1) (cartStep b t True dt c) in go 0 (newCart 0.3 0 Drive)
      allOk = and [ cPh (runWatch b t) == Stop | t <- trs, b <- decs ]
  in [ ("ふち（二分法でシミュレーションから求めた）= 閉じた式 WALL − v·tr − v²/(2a)（1e-6）", ok1)
     , ("コマ送りのシミュレーションで止まった位置 = x + v·tr + v²/(2a)（1e-9）", ok2)
     , ("集合の中（ふちの 5 cm 内側）から止めると壁の手前で止まり、外（5 cm 外側）からだとぶつかる", ins && outs)
     , ("壁まで d で止まれるいちばん速い速さ v を式に入れると、止まるまでの距離 = d", and [ near (brakeDist (maxSafeSpeed d a tr) a tr) d 1e-9 | d <- [1, 5, 9] ])
     , ("反応時間が長いほど、安全な集合はせまい（どの速さでも、ふちが壁から遠い）", and [ boundaryX v a 1 < boundaryX v a 0.5 && boundaryX v a 0.5 < boundaryX v a 0 | v <- [1, 4, 7] ])
     , ("見張り役ありで走らせると、反応時間とブレーキのどの組み合わせでも壁の手前で止まる（5 × 4 通り）", allOk) ]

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

-- ---- 止まるまでの距離：反応時間 tr のあいだは同じ速さで進み、そのあと一定の減速 amax で止まる
brakeDist :: Double -> Double -> Double -> Double
brakeDist v0 amax tr = let v = maxN 0 v0 in v * tr + (v * v) / (2 * maxN 1e-9 amax)

-- 距離 d で止まれるいちばん速い速さ：v²/(2a) + v·tr = d の正の解
maxSafeSpeed :: Double -> Double -> Double -> Double
maxSafeSpeed d0 amax tr = let d = maxN 0 d0 in negate amax * tr + sqrt (amax * amax * tr * tr + 2 * amax * d)

-- コマ送りのシミュレーション（減速の区間は 1 コマの中で止まる瞬間まで正確に）→ 止まった位置
stopSim :: Double -> Double -> Double -> Double -> Double -> Double
stopSim x0 v0 amax tr dt = brk (react x0 0) v0 (0 :: Int)
  where
    react x t = if t < tr - 1e-12 then let h = min dt (tr - t) in react (x + v0 * h) (t + h) else x
    brk x v k
      | k >= 100000 || not (v > 0) = x
      | v <= amax * dt = x + (v * v) / (2 * amax)
      | otherwise = brk (x + v * dt - 0.5 * amax * dt * dt) (v - amax * dt) (k + 1)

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
