-- ============================================
-- 73-05 システム同定 ─ 「現実」の記録から、シミュレータの数値（質量・長さ・摩擦）を推定して合わせる
--   振り子にモータで決まったトルク u(t) を加え、角度 θ を記録する。運動方程式 θ'' = −(g/L) sin θ − b/(mL²) θ' + u/(mL²) は
--   3 つの数 a1 = g/L、a2 = b/(mL²)、a3 = 1/(mL²) について 1 次式 → 最小二乗で一度に解ける。ランダム探索（シミュレーションを合わせる）ともくらべる
--   「現実」= 隠れた本当の値を持つ別のシミュレーション（本物の振り子ではない）
-- 操作：スペース 最小二乗 / G ランダム探索 開始 ⇔ 止める / ↑↓ 測定ノイズ / ← → 使うデータの長さ / H 本当の値を見る / R 別の「現実」
-- ============================================
{-# LANGUAGE BangPatterns #-}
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

sysDt, grav :: Double
sysDt = 0.01                                  -- ★ 記録の刻み [秒]
grav = 9.8

recN :: Int
recN = 1000                                   -- ★ 記録の長さ（1000 個 = 10 秒）

noiseList :: [Double]
noiseList = [0, 0.0002, 0.001, 0.005]         -- ★ 角度の測定ノイズ [rad]

-- 振り子の値：質量 m、長さ L、摩擦 b
data P = P { pM, pL, pB :: !Double }

nominal :: P
nominal = P 1 1 0.1                           -- ★ 同定する前のシミュレータの値

-- ランダム探索の状態：いまの値、歩幅、合わせの誤差、回数、誤差の記録（新しい順）
data RS = RS { rsP :: !P, rsSig, rsErr :: !Double, rsIter :: !Int, rsHist :: [Double] }

data World = World
  { wTruth    :: !P
  , wRec      :: U.Vector Double
  , wNoiseIdx :: !Int
  , wUseSec   :: !Int
  , wLs       :: Maybe P
  , wRs       :: Maybe RS
  , wSearch   :: !Bool
  , wShowT    :: !Bool
  , wCurve    :: [(Double, Double)]
  , wSeed     :: !Int
  , wRng      :: !Rng
  , wTest     :: [(String, Bool)] }

world0 :: World
world0 = newReal 73 (World nominal U.empty 0 5 Nothing Nothing False False [] 73 (rngOf 1) [])

main :: IO ()
main = runSketch (sketch "73-05 System identification" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \_ _ w -> pure (step w)
  , skDraw  = draw
  , skEvent = event }

torque :: Int -> Double                       -- ★ 加えるトルク u(t)（わかっている）
torque n = let t = i2d n * sysDt in 2.2 * sin (1.3 * t) + 1.4 * sin (3.7 * t + 1) + 0.8 * sin (7.9 * t)

-- ★ シミュレータ：半陰的オイラーで n ステップ（時刻 k0 から）。θ の列を返す
simPend :: P -> Int -> Double -> Double -> Int -> U.Vector Double
simPend p n th0 v0 k0 = U.unfoldrExactN n stepF (th0, v0, 0)
  where
    inertia = pM p * pL p * pL p
    stepF (th, v, k) = let v1 = clampv (v + sysDt * (negate (grav / pL p) * sin th - (pB p / inertia) * v + torque (k + k0) / inertia)) (-100) 100
                       in (th, (th + sysDt * v1, v1, k + 1))

-- 記録と同じ入力で、記録の 1 歩目（θ1 と速度 (θ1 − θ0)/dt）から走らせる
replay :: U.Vector Double -> P -> Int -> U.Vector Double
replay rec p n = let r k = if k < U.length rec then rec U.! k else 0
                 in U.cons (r 0) (simPend p (n - 1) (r 1) ((r 1 - r 0) / sysDt) 1)

newReal :: Int -> World -> World
newReal sd w =
  let (t, _) = runWith (rngOf sd) (P <$> rndRange 0.6 1.6 <*> rndRange 0.5 1.2 <*> rndRange 0.05 0.4)
      w1 = makeRecord w { wSeed = sd, wTruth = t, wRs = Nothing, wSearch = False }
  in w1 { wLs = leastSquares (wRec w1) (jsRound (i2d (wUseSec w1) / sysDt)) }   -- 最初に 1 回、最小二乗で合わせておく

-- 「現実」で記録をとる（測定にノイズ）
makeRecord :: World -> World
makeRecord w =
  let clean = simPend (wTruth w) recN 0.3 0 0
      s = at' noiseList (wNoiseIdx w) 0
      (rec, g) = runWith (rngOf (wSeed w * 7 + wNoiseIdx w)) (mapM (\v -> (\r -> v + s * r) <$> randn) (U.toList clean))
      w1 = w { wRec = U.fromList rec, wRng = g }
  in w1 { wCurve = errorCurve w1 }

-- 3 × 3 の連立方程式（ガウスの消去法、ピボット選択つき）。解けなければ Nothing
solve3 :: [[Double]] -> [Double] -> Maybe (Double, Double, Double)
solve3 a y = go 0 (zipWith (\r yi -> take 3 (r ++ repeat 0) ++ [yi]) a y)
  where
    el m r k = at' (at' m r []) k 0
    go c m
      | c >= 3 = Just (el m 0 3 / el m 0 0, el m 1 3 / el m 1 1, el m 2 3 / el m 2 2)
      | otherwise =
          let p = foldl' (\pp r -> if abs (el m r c) > abs (el m pp c) then r else pp) c [c + 1 .. 2]
          in if abs (el m p c) < 1e-14 then Nothing
             else let rc = at' m p []
                      rp = at' m c []
                      m1 = [ if r == c then rc else if r == p then rp else row | (r, row) <- zip [0 ..] m ]
                      m2 = [ if r == c then row else let f = el m1 r c / el m1 c c in [ if k < c then v else v - f * el m1 c k | (k, v) <- zip [0 ..] row ]
                           | (r, row) <- zip [0 :: Int ..] m1 ]
                  in go (c + 1) m2

-- ★ 最小二乗：θ'' ≈ a1·(−sin θ) + a2·(−θ') + a3·u を、正規方程式 (XᵀX) a = Xᵀy で
leastSquares :: U.Vector Double -> Int -> Maybe P
leastSquares th n =
  let t k = if k < U.length th then th U.! k else 0
      one acc k =
        let accel = (t (k + 1) - 2 * t k + t (k - 1)) / (sysDt * sysDt)
            vel = (t k - t (k - 1)) / sysDt
            x = [negate (sin (t k)), negate vel, torque k]
        in U.zipWith (+) acc (U.fromList ([ xi * xj | xi <- x, xj <- x ] ++ [ xi * accel | xi <- x ]))
      sums = U.toList (foldl' one (U.replicate 12 0) [1 .. n - 2])
      aF = take 9 sums
      yF = drop 9 sums
      chunk3 v = [take 3 v, take 3 (drop 3 v), drop 6 v]
  in case solve3 (chunk3 aF) yF of
       Just (a1, a2, a3) | a1 > 1e-6 && a3 > 1e-6 ->
         let l = grav / a1                     -- a1 = g/L、a3 = 1/(mL²)、a2 = b/(mL²)
             m = 1 / (a3 * l * l)
         in Just (P (clampv m 0.01 100) (clampv l 0.01 100) (clampv (a2 / a3) (-10) 10))
       _ -> Nothing

fitError :: U.Vector Double -> P -> Int -> Double
fitError rec p n = let s = replay rec p n in U.foldl' (+) 0 (U.zipWith (\a b -> (a - b) * (a - b)) s (U.take n rec)) / i2d n

-- ★ ランダム探索（(1+1)-ES）：log をずらして、合わせの誤差が減れば採用。成功が多ければ歩幅を広げる
searchStep :: U.Vector Double -> Int -> Int -> RS -> R RS
searchStep rec n tries st0 = foldlR one st0 [1 .. tries]
  where
    one st _ = do
      let p = rsP st
      r1 <- randn
      r2 <- randn
      r3 <- randn
      let c = P (clampv (pM p * exp (rsSig st * r1)) 0.05 20) (clampv (pL p * exp (rsSig st * r2)) 0.05 5) (clampv (abs (pB p * exp (rsSig st * r3))) 1e-4 5)
          e = fitError rec c n
          st' = if e < rsErr st then st { rsP = c, rsErr = e, rsSig = min 0.5 (rsSig st * 1.5) } else st { rsSig = max 0.002 (rsSig st * 0.94) }
      pure st' { rsIter = rsIter st + 1, rsHist = rsErr st' : rsHist st }

relErrOf :: P -> Maybe P -> Double
relErrOf tr mp = case mp of
  Just p -> maxN (maxN (abs (pM p / pM tr - 1)) (abs (pL p / pL tr - 1))) (abs (pB p / pB tr - 1))
  Nothing -> 0 / 0

-- データの長さと、最小二乗の誤差（3 つの値の相対誤差の最大）
errorCurve :: World -> [(Double, Double)]
errorCurve w = [ (sec, if isFin e then min e 2 else 2) | sec <- takeWhile (<= 10.001) (iterate (+ 0.5) 0.5)
               , let e = relErrOf (wTruth w) (leastSquares (wRec w) (jsRound (sec / sysDt))) ]

nUse :: World -> Int
nUse w = jsRound (i2d (wUseSec w) / sysDt)

step :: World -> World
step w = case wRs w of
  Just rs | wSearch w -> let (rs', g) = runWith (wRng w) (searchStep (wRec w) (nUse w) 12 rs)
                         in w { wRs = Just rs' { rsHist = take 1 (rsHist rs') }, wRng = g }
  _ -> w

draw :: Env -> World -> Picture
draw env w = view env
  [ blueprint env
  , hudTitle env "System identification: estimate mass, length and friction from a \"reality\" record"
      "Space least squares   G random search start / stop   Up/Down measurement noise   Left/Right data length   H show true values   R another \"reality\""
  , plotAxes g "time [s]" "angle th [rad]" [0, 2, 4, 6, 8, 10] [-2, -1, 0, 1, 2]
  , Color (colA 18 (255, 255, 255)) (rectTL (gx g) (gy g) (gX g (i2d (wUseSec w)) - gx g) (gh g))
  , drawCurveX g ts (U.toList rec) coral 3
  , drawCurveX g ts (U.toList (replay rec nominal recN)) dimc 1
  , maybe Blank (\p -> drawCurveX g ts (U.toList (replay rec p recN)) yel 1.5) (wLs w)
  , maybe Blank (\rs -> drawCurveX g ts (U.toList (replay rec (rsP rs) recN)) sky 1.5) (wRs w)
  , legend (gx g + 10) (gy g + gh g + 50) [(coral, "\"Reality\" record"), (dimc, "Sim before ID"), (yel, "Fit by least squares"), (sky, "Fit by random search")]
  , note ("Bright = data used (" ++ show (wUseSec w) ++ " s); the rest is a forecast") (gx g + 210) (gy g + gh g + 54) dimc 14
  -- ---- 表
  , panelBox (tx - 14) (ty - 30) 560 170
  , Pictures [ note cell (tx + cx) (ty + i2f r * 26) (if r == 0 then ink else at' cols r dimc) 14
             | (r, row) <- zip [0 :: Int ..] rows, (cx, cell) <- zip [0, 120, 220, 320, 420] row ]
  , case wRs w of
      Just rs -> note ("Random search " ++ show (rsIter rs) ++ " tries   fit error " ++ toExpN 2 (rsErr rs) ++ (if wSearch w then " (searching)" else "")) tx (ty + 136) sky 14
      Nothing -> Blank
  -- ---- 右：データの長さと誤差
  , plotAxes g2 "data length [s]" "LS error (relative, worst)" [0, 5, 10] [0, 0.5, 1]
  , Color (col yel) (polyline 2 [ (gX g2 sec, gY g2 (min 1 e)) | (sec, e) <- wCurve w ])
  , Color (col yel) (Pictures [ circleAt (gX g2 sec) (gY g2 (min 1 e)) 5 | (sec, e) <- wCurve w ])
  , panelBox rx 400 370 200
  , note ("Measurement noise " ++ jsNum (at' noiseList (wNoiseIdx w) 0) ++ " rad (Up/Down)") (rx + 16) 428 ink 15
  , note ("Data used " ++ show (wUseSec w) ++ " s (Left/Right)") (rx + 16) 454 ink 15
  , note "Noise 0: LS exact even from 3 points" (rx + 16) 486 dimc 14
  , note "Noise: th'' by differences x 1/dt^2" (rx + 16) 510 dimc 14
  , note "-> LS drifts, needs longer data" (rx + 16) 530 dimc 14
  , note "Random search compares whole sims:" (rx + 16) 560 dimc 14
  , note "robust to noise, but slow" (rx + 16) 580 dimc 14
  , drawSelfTest env (wTest w) ]
  where
    rec = wRec w
    g = G 70 120 (envW env - 520) 260 0 10 (-2) 2
    ts = [ i2d k * sysDt | k <- [0 .. U.length rec - 1] ]
    tx = 70
    ty = gy g + gh g + 150
    tr = wTruth w
    hidden v = if wShowT w then fmtN v 3 else "?"
    fmtRow nm mp = nm : case mp of
      Just p -> [fmtN (pM p) 3, fmtN (pL p) 3, fmtN (pB p) 3, fmtN (relErrOf tr (Just p) * 100) 1 ++ "%"]
      Nothing -> ["-", "-", "-", "-"]
    rows = [ ["", "mass m", "length L", "friction b", "worst err"], ["true value", hidden (pM tr), hidden (pL tr), hidden (pB tr), ""]
           , fmtRow "before ID" (Just nominal), fmtRow "least sq." (wLs w), fmtRow "random search" (rsP <$> wRs w) ]
    cols = [dimc, coral, dimc, yel, sky]
    rx = envW env - 400
    g2 = G (rx + 20) 140 330 200 0 10 0 1

event :: Env -> Event -> World -> IO World
event _ ev w = pure $ case ev of
  EventKey (SpecialKey KeySpace) Down _ _ -> w { wLs = leastSquares (wRec w) (nUse w) }
  EventKey (SpecialKey KeyUp) Down _ _ -> noise 1
  EventKey (SpecialKey KeyDown) Down _ _ -> noise (-1)
  EventKey (SpecialKey KeyRight) Down _ _ -> w { wUseSec = min 10 (wUseSec w + 1), wLs = Nothing, wRs = Nothing, wSearch = False }
  EventKey (SpecialKey KeyLeft) Down _ _ -> w { wUseSec = max 1 (wUseSec w - 1), wLs = Nothing, wRs = Nothing, wSearch = False }
  EventKey (Char c) Down _ _
    | c `elem` "gG" -> case wRs w of
        Nothing -> w { wRs = Just (RS nominal 0.2 (fitError (wRec w) nominal (nUse w)) 0 []), wRng = rngOf (wSeed w + 99), wSearch = not (wSearch w) }
        Just _ -> w { wSearch = not (wSearch w) }
    | c `elem` "hH" -> w { wShowT = not (wShowT w) }
    | c `elem` "rR" -> newReal (wSeed w + 1) w
  _ -> w
  where noise d = (makeRecord w { wNoiseIdx = max 0 (min (length noiseList - 1) (wNoiseIdx w + d)) }) { wLs = Nothing, wRs = Nothing, wSearch = False }

-- ---------- やってみよう ----------
-- 1. ノイズ 0 で使うデータを 1 秒にしても、最小二乗は本当の値に当たる？
-- 2. ノイズを上げると、右のグラフはどう変わる？ データを長くすると救える？
-- 3. ノイズが大きいとき、ランダム探索（G）と最小二乗、どちらが本当の値に近い？
-- 4. torque を 0 にすると（何も加えない）、m と b は決まらなくなる。なぜ？（ヒント：b/m しか出てこない）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("3 × 3 の連立方程式：解 (1, 1, 1)", case solve3 [[2, 1, 0], [1, 3, 1], [0, 1, 4]] [3, 5, 5] of
        Just (a, b, c) -> near a 1 1e-12 && near b 1 1e-12 && near c 1 1e-12
        Nothing -> False)
  , ("ノイズなし：最小二乗で m・L・b が本当の値に一致（相対 1e-6）", maybe False (\p -> relErrOf tr (Just p) < 1e-6) est)
  , ("ノイズなし：1 秒ぶんのデータでも一致", maybe False (\p -> relErrOf tr (Just p) < 1e-6) est2)
  , ("本当の値でシミュレーションすると、記録とぴったり同じ（合わせの誤差 0）", fitError rec tr 1000 < 1e-24)
  , ("ランダム探索：300 回で合わせの誤差が半分以下に", rsErr st < 0.5 * e0 && and (zipWith (>=) hs (drop 1 hs)))
  , ("ノイズありの最小二乗は、ノイズなしより誤差が大きい", maybe True (\p -> relErrOf tr (Just p) > 1e-3) noisy) ]
  where
    tr = P 1.3 0.8 0.25
    wt = makeRecord (World tr U.empty 0 5 Nothing Nothing False False [] 5 (rngOf 1) [])
    rec = wRec wt
    est = leastSquares rec 1000
    est2 = leastSquares rec 100
    e0 = fitError rec nominal 300
    st = withSeed 11 (searchStep rec 300 300 (RS nominal 0.2 e0 0 []))
    hs = reverse (rsHist st)
    noisy = leastSquares (wRec (makeRecord wt { wNoiseIdx = 3 })) 1000

-- ==================================================
-- ここから下は「シミュレータの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- シミュレーションの世界は m・kg・秒で、y が上（scrX・scrY で画面に直す）
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（設計図：濃い青の紙、白い線、工事の黄色とさんご色）
type RGB = (Float, Float, Float)

bgc, ink, yel, coral, sky, mint, lilac, orng, dimc, panelc, linec, gridc, errc :: RGB
bgc = (14, 38, 72)                            -- 背景（設計図の青）
ink = (226, 240, 250)                         -- 文字（うすい水色がかった白）
yel = (255, 204, 40)
coral = (240, 116, 96)
sky = (120, 196, 236)
mint = (130, 220, 170)
lilac = (184, 164, 240)
orng = (250, 160, 70)
dimc = (140, 168, 200)
panelc = (22, 54, 96)
linec = (56, 92, 140)
gridc = (30, 62, 104)
errc = (255, 90, 90)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

mixCol :: RGB -> RGB -> Float -> RGB
mixCol (a0, a1, a2) (b0, b1, b2) u = (a0 + (b0 - a0) * u, a1 + (b1 - a1) * u, a2 + (b2 - a2) * u)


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

-- 世界ごとの乱数（p5.js 版の rndIn(st, i)）：状態 s（32 ビット）から (0〜1 の数, 次の状態)
rndIn :: Word32 -> (Double, Word32)
rndIn s = let a = s + 0x6d2b79f5 in (rndOut a, a)

-- [x >>> 0 || 1]：32 ビットに直して、0 なら 1
seedOf :: Int -> Word32
seedOf s = let w = fromIntegral s :: Word32 in if w == 0 then 1 else w

-- いまの列の状態を取り出す・入れる（世界ごとの乱数とまぜて使うとき）
getRng :: R Rng
getRng = R (\s -> (s, s))

putRng :: Rng -> R ()
putRng g = R (\_ -> ((), g))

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


-- 設計図の方眼（20 px ごと。100 px ごとに濃い線）
blueprint :: Env -> Picture
blueprint env =
  let w = envW env
      h = envH env
      c k = col (if k `mod` 100 == 0 then linec else gridc)
  in Pictures ([ Color (c x) (Line [(i2f x, 0), (i2f x, h)]) | x <- [0, 20 .. floor w - 1 :: Int] ]
               ++ [ Color (c y) (Line [(0, i2f y), (w, i2f y)]) | y <- [0, 20 .. floor h - 1 :: Int] ])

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

-- シミュレーションの世界 → 画面：vw = (ox, oy, s)（画面の原点と 1 m あたりの画素数）。y は上向き
type VW = (Double, Double, Double)

scrX :: VW -> Double -> Float
scrX (ox, _, s) x = f2 (ox + x * s)

scrY :: VW -> Double -> Float
scrY (_, oy, s) y = f2 (oy - y * s)

scrP :: VW -> (Double, Double) -> (Float, Float)
scrP vw (x, y) = (scrX vw x, scrY vw y)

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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col mint else col errc)
