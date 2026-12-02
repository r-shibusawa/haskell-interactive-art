-- ============================================
-- 79-05 カメラとレーダーを合わせる ─ 前の車がどこにいるか。カメラは「向き」が得意（距離は見かけの大きさからなので苦手）、
-- レーダーは「距離」が得意（向きは苦手）。それぞれの誤差を楕円（共分散）で表し、カルマンフィルタで合わせると、どちらか 1 つより小さくなる
--   合わせた共分散 P = (P_カメラ⁻¹ + P_レーダー⁻¹)⁻¹（情報 = 共分散の逆行列 を足す）。追跡には等速モデルのカルマンフィルタ（シリーズ 21 の 11 は 1 つのセンサ）
-- 操作：1 カメラだけ / 2 レーダーだけ / 3 両方 / ↑↓ 前の車までの距離 / ← → ノイズの大きさ / スペース 一時停止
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

camSB, camSR, radSB, radSR, dt5 :: Double
camSB = 0.5 * pi / 180                        -- ★ カメラ：向きの誤差（0.5°）
camSR = 0.10                                  -- ★ カメラ：距離の誤差（距離の 10%）
radSB = 3 * pi / 180                          -- ★ レーダー：向きの誤差（3°）
radSR = 0.3                                   -- ★ レーダー：距離の誤差（0.3 m）
dt5 = 1 / 20                                  -- 測定は 1 秒に 20 回

noiseList :: [Double]
noiseList = [0.5, 1, 2]                       -- ★ ← → で選ぶノイズの倍率

-- 前の車の本当の位置と速さ。x = 横（右が +）、y = 前
data Tgt = Tgt { tx, ty, tvx, tvy :: !Double }

-- 測定：カメラか、平面の点 (x, y)、誤差の共分散 R
data Meas = Meas { mCam :: !Bool, mx, my :: !Double, mR :: Mat }

data World = World
  { wMode   :: !Int                           -- 1 カメラだけ / 2 レーダーだけ / 3 両方
  , wDist   :: !Double
  , wNz     :: !Int
  , wPaused :: !Bool
  , wTgt    :: !Tgt
  , wKf     :: !KF
  , wT, wAcc :: !Double
  , wMeas   :: [Meas]
  , wEst    :: [(Double, Double)]
  , wErrs   :: [Double]
  , wRng    :: !Rng
  , wTest   :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "79-05 Camera + radar fusion" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \_ dt w -> pure (step (realToFrac dt) w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = reset5 (World 3 30 1 False (Tgt 0 0 0 0) (KF [] []) 0 0 [] [] [] (rngOf 505) [])   -- 種 505 から

reset5 :: World -> World
reset5 w = let tg = tgtMove (wDist w) 0
           in w { wT = 0, wTgt = tg, wKf = KF [tx tg, ty tg, 0, 0] [[25, 0, 0, 0], [0, 25, 0, 0], [0, 0, 25, 0], [0, 0, 0, 25]], wMeas = [], wEst = [], wErrs = [] }

-- 前の車の本当の動き（左右にゆれ、距離もゆっくり変わる）
tgtMove :: Double -> Double -> Tgt
tgtMove d t = Tgt (3.5 * sin (t * 0.5)) (d + 0.25 * d * sin (t * 0.31)) (1.75 * cos (t * 0.5)) (0.0775 * d * cos (t * 0.31))

-- 距離 r・向き b の誤差 → 平面（x = r sin b, y = r cos b）の共分散 J diag(sr², sb²) Jᵀ
polarCov :: Double -> Double -> Double -> Double -> Mat
polarCov r b sr sb =
  let j = [[sin b, r * cos b], [cos b, negate r * sin b]]
  in mMul (mMul j [[sr * sr, 0], [0, sb * sb]]) (mT j)

sensorCov :: Bool -> Double -> Double -> Double -> Mat
sensorCov cam r b k = if cam then polarCov r b (camSR * r * k) (camSB * k) else polarCov r b (radSR * k) (radSB * k)

-- 本当の位置にノイズを足した測定 → 平面の点
measure :: Tgt -> Bool -> Double -> R Meas
measure tg cam k = do
  let r = hypot (tx tg) (ty tg)
      b = atan2 (tx tg) (ty tg)
  z1 <- randn
  let rm0 = r + z1 * (if cam then camSR * r else radSR) * k
  z2 <- randn
  let bm = b + z2 * (if cam then camSB else radSB) * k
      rm = max 0.5 rm0
  pure (Meas cam (rm * sin bm) (rm * cos bm) (sensorCov cam rm bm k))

fuse2 :: Mat -> Mat -> Maybe Mat
fuse2 p1 p2 = do
  a <- mInv p1
  b <- mInv p2
  mInv (mAdd a b 1)

step5 :: World -> World
step5 w0 =
  let t = wT w0 + dt5
      tg = tgtMove (wDist w0) t
      k = at' noiseList (wNz w0) 1
      (f, q) = cvModel dt5 4
      kf0 = kfPredict f q (wKf w0)
      kinds = [ c | c <- [True, False], not (c && wMode w0 == 2), not (not c && wMode w0 == 1) ]
      ((kf1, ms), g) = runWith (wRng w0) (foldlR (\(kf, acc) c -> do
                          z <- measure tg c k
                          pure (fst (kfUpdate [mx z, my z] [[1, 0, 0, 0], [0, 1, 0, 0]] (mR z) kf), acc ++ [z])) (kf0, []) kinds)
      meas = foldl' (\acc z -> pushCap 120 z acc) (wMeas w0) ms
      w1 = w0 { wT = t, wTgt = tg, wKf = kf1, wMeas = meas, wRng = g }
      w2 = if all isFin (kfX kf1) then w1 else reset5 w1
      x = kfX (wKf w2)
  in w2 { wEst = pushCap 100 (at' x 0 0, at' x 1 0) (wEst w2)
        , wErrs = pushCap 100 (hypot (at' x 0 0 - tx (wTgt w2)) (at' x 1 0 - ty (wTgt w2))) (wErrs w2) }

-- 測定は 1 秒に 20 回（1 コマに最大 4 回）
step :: Double -> World -> World
step dt w
  | wPaused w = w
  | otherwise =
      let go ww n = if wAcc ww >= dt5 && n < (4 :: Int) then go ((step5 ww) { wAcc = wAcc ww - dt5 }) (n + 1) else ww
          w1 = go w { wAcc = wAcc w + dt } 0
      in if wAcc w1 > dt5 then w1 { wAcc = 0 } else w1

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Camera + radar: error ellipses and a Kalman filter"
      ("1 camera only   2 radar only   3 both (now " ++ at' ["", "camera only", "radar only", "both"] (wMode w) "" ++ ")   ^v distance (now "
       ++ jsNum (wDist w) ++ " m)   <- -> noise x " ++ jsNum k ++ "   Space pause")
  -- ---- 左：上から見た道（自分の車は下、前の車は上）
  , Color (col roadc) (rectTL (wX vw (-5.25)) 92 (f2 (10.5 * sc)) (envH env - 92))
  , Color (col edgec) (Pictures [ lineW 2 (wX vw x, 92) (wX vw x, envH env) | x <- [-5.25, 5.25] ])
  , Color (col laney) (Pictures [ dashPath 2 12 12 [(wX vw x, 92), (wX vw x, envH env)] | x <- [-1.75, 1.75] ])
  , drawVeh vw (vehNew 0 (negate vehRear - 1) (pi / 2) 0 wbase) (200, 206, 216) False
  , drawVeh vw (vehNew (tx tg) (ty tg - 2) (pi / 2 + atan2 (negate (tvx tg)) (max 1 (tvy tg + 8))) 0 wbase) (130, 136, 150) True
  , Pictures [ Color (colA 150 (if mCam z then laney else tailr)) (circleAt (wX vw (mx z)) (wY vw (my z)) 5) | z <- wMeas w ]
  , if wMode w /= 2 then drawEllipse vw (tx tg) (ty tg) pc 2 laney 2 else Blank
  , if wMode w /= 1 then drawEllipse vw (tx tg) (ty tg) pr 2 tailr 2 else Blank
  , case pf of
      Just p | wMode w == 3 -> drawEllipse vw (tx tg) (ty tg) p 2 mint 3
      _ -> Blank
  , wPath vw (wEst w) headc 2 255
  , drawEllipse vw kx ky (map (take 2) (take 2 (kfP (wKf w)))) 2 headc 1.5
  , Color (col headc) (circleAt (wX vw kx) (wY vw ky) 8)
  , legend 30 112 [(laney, "camera dots + 2-sigma ellipse"), (tailr, "radar dots + 2-sigma ellipse"), (mint, "camera + radar fused"), (headc, "Kalman filter track")]
  -- ---- 右：数で見る
  , panelBox px py 440 330
  , note "Position error of the car ahead (1 sigma, m)" (px + 14) (py + 26) ink 15
  , note "range dir" (px + 190) (py + 56) dimc 14
  , note "sideways" (px + 320) (py + 56) dimc 14
  , Pictures [ Pictures [note nm (px + 14) yy c 15, note (sdS p along) (px + 190) yy c 15, note (sdS p across) (px + 320) yy c 15]
             | (i, (nm, p, c)) <- zip [0 :: Int ..] [("camera", Just pc, laney), ("radar", Just pr, tailr), ("fused", pf, mint)], let yy = py + 86 + i2f i * 30 ]
  , note "Fused is the smallest in both directions" (px + 14) (py + 190) mint 14
  , note "Each sensor is trusted where it is good" (px + 14) (py + 210) dimc 14
  , note "(Kalman gain K = P H^T (H P H^T + R)^-1)" (px + 14) (py + 230) dimc 14
  , note ("Tracked error (RMS, last 5 s): " ++ fmtN (sqrt (meanOf (map (\e -> e * e) (wErrs w)))) 2 ++ " m") (px + 14) (py + 270) headc 15
  , note "Switch with 1 2 3 and compare this number" (px + 14) (py + 294) dimc 14
  , plotAxes g "last 5 s" "tracked position error (m)" [] [0, 2, 4]
  , drawCurve g (wErrs w) headc 2
  , if wPaused w then note "paused" 30 (envH env - 20) orng 16 else Blank
  , drawSelfTest env (wTest w) ]
  where
    tg = wTgt w
    k = at' noiseList (wNz w) 1
    aw = realToFrac (envW env) - 500
    sc = min (aw / 24) ((realToFrac (envH env) - 150) / (wDist w * 1.35 + 6))
    vw = VW (20 + aw / 2) (realToFrac (envH env) - 50) sc
    r = hypot (tx tg) (ty tg)
    b = atan2 (tx tg) (ty tg)
    pc = sensorCov True r b k
    pr = sensorCov False r b k
    pf = fuse2 pc pr
    kx = at' (kfX (wKf w)) 0 0
    ky = at' (kfX (wKf w)) 1 0
    px = envW env - 460
    py = 100
    along = (sin b, cos b)
    across = (cos b, negate (sin b))
    sdS p e = fmtN (maybe (0 / 0) (\m -> sdOf m e) p) 2
    g = G (px + 40) (py + 380) 380 150 0 100 0 4

-- 向き e の標準偏差 √(eᵀ P e)
sdOf :: Mat -> (Double, Double) -> Double
sdOf p (e0, e1) =
  let a i j = at' (at' p i []) j 0
  in sqrt (max 0 (e0 * (a 0 0 * e0 + a 0 1 * e1) + e1 * (a 1 0 * e0 + a 1 1 * e1)))

event :: Env -> Event -> World -> IO World
event _ ev w = case ev of
  EventKey (Char c) Down _ _
    | c `elem` "123" -> pure w { wMode = fromEnum c - fromEnum '0', wErrs = [] }
  EventKey (SpecialKey KeyUp) Down _ _ -> pure (reset5 w { wDist = min 60 (wDist w + 10) })
  EventKey (SpecialKey KeyDown) Down _ _ -> pure (reset5 w { wDist = max 10 (wDist w - 10) })
  EventKey (SpecialKey KeyRight) Down _ _ -> pure w { wNz = min 2 (wNz w + 1), wErrs = [] }
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure w { wNz = max 0 (wNz w - 1), wErrs = [] }
  EventKey (SpecialKey KeySpace) Down _ _ -> pure w { wPaused = not (wPaused w) }
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 1・2・3 で切りかえて、追った位置の誤差（Tracked error）をくらべよう。どれがいちばん小さい？
-- 2. ↑ で 60 m 先にすると、カメラとレーダーの楕円の形はどう変わる？（距離が遠いと、向きの誤差は横の長さに効く）
-- 3. camSR を 0.02 にすると（距離もわかるカメラ）、合わせたときの得は減る？
-- 4. カメラで「向き」、レーダーで「距離」を測るのは、人の目と耳ではどんな組み合わせに似ている？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let r = 30
      b = 0.2
      pc = sensorCov True r b 1
      pr = sensorCov False r b 1
      pf = maybe (mZeros 2 2) id (fuse2 pc pr)
      (kf, _) = kfUpdate [0, 0] (mEye 2) pr (KF [0, 0] pc)
      el m i j = at' (at' m i []) j 0
      diff1 = maxL [ abs (el (kfP kf) i j - el pf i j) | i <- [0, 1], j <- [0, 1] ]
      q p (e0, e1) = e0 * (el p 0 0 * e0 + el p 0 1 * e1) + e1 * (el p 1 0 * e0 + el p 1 1 * e1)
      ok2 = and [ not (q pf e > min (q pc e) (q pr e) + 1e-12) | a <- takeWhile (< pi) (iterate (+ pi / 12) 0), let e = (cos a, sin a) ]
      h = 1e-6
      fx rr bb = (rr * sin bb, rr * cos bb)
      j = [[sin b, r * cos b], [cos b, negate r * sin b]]
      dr = let (a1, a2) = fx (r + h) b; (b1, b2) = fx (r - h) b in ((a1 - b1) / (2 * h), (a2 - b2) / (2 * h))
      db = let (a1, a2) = fx r (b + h); (b1, b2) = fx r (b - h) in ((a1 - b1) / (2 * h), (a2 - b2) / (2 * h))
      jacErr = abs (fst dr - el j 0 0) + abs (snd dr - el j 1 0) + abs (fst db - el j 0 1) + abs (snd db - el j 1 1)
      tg = Tgt (r * sin b) (r * cos b) 0 0
      se = withSeed 77 (foldlR (\(s0, s1, s2) _ -> do
             c <- measure tg True 1
             d <- measure tg False 1
             let f = maybe (mZeros 2 2) id (fuse2 (mR c) (mR d))
                 wc = mMul f (maybe (mZeros 2 2) id (mInv (mR c)))
                 wd = mMul f (maybe (mZeros 2 2) id (mInv (mR d)))
                 fxv = el wc 0 0 * mx c + el wc 0 1 * my c + el wd 0 0 * mx d + el wd 0 1 * my d
                 fyv = el wc 1 0 * mx c + el wc 1 1 * my c + el wd 1 0 * mx d + el wd 1 1 * my d
                 sq v = v * v
             pure ( s0 + (sq (mx c - tx tg) + sq (my c - ty tg)), s1 + (sq (mx d - tx tg) + sq (my d - ty tg))
                  , s2 + (sq (fxv - tx tg) + sq (fyv - ty tg)) )) (0, 0, 0) [1 .. 2000 :: Int])
      (e0, e1, e2) = se
  in [ ("情報の足し算 (P1⁻¹ + P2⁻¹)⁻¹ = カルマンフィルタの更新で求めた共分散", diff1 < 1e-9)
     , ("どの向き（15° おき 12 方向、距離と横の向きをふくむ）でも、合わせた分散 ≤ 2 つのセンサの小さい方", ok2)
     , ("合わせた共分散は対称で正定値", near (el pf 0 1) (el pf 1 0) 1e-12 && el pf 0 0 > 0 && el pf 0 0 * el pf 1 1 - el pf 0 1 * el pf 0 1 > 0)
     , ("極座標 → 平面のヤコビアン = 中心差分", jacErr < 1e-6)
     , ("2000 回の測定で、合わせた位置の平均二乗誤差 < どちらか一方の半分", e2 < 0.5 * min e0 e1) ]

-- Math.max(...a)（NaN が混じれば NaN）
maxL :: [Double] -> Double
maxL = foldl' maxN (-1 / 0)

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

-- ---- 小さな行列の道具（リストのリスト）。カルマンフィルタと最小二乗で使う
type Mat = [[Double]]

mZeros :: Int -> Int -> Mat
mZeros n m = replicate n (replicate m 0)

mEye :: Int -> Mat
mEye n = [ [ if i == j then 1 else 0 | j <- [0 .. n - 1] ] | i <- [0 .. n - 1] ]

-- C = A B（p5.js 版と同じ順に足す。A の 0 は飛ばす）
mMul :: Mat -> Mat -> Mat
mMul a b =
  let m = length (headOr [] b)
      bv = V.fromList (map U.fromList b)
  in [ U.toList (foldl' (\acc (t, at) -> if at == 0 then acc else U.zipWith (\cv bvv -> cv + at * bvv) acc (bv V.! t)) (U.replicate m 0) (zip [0 .. V.length bv - 1] row)) | row <- a ]

mT :: Mat -> Mat
mT a = if null a then [] else [ map (\r -> at' r j 0) a | j <- [0 .. length (headOr [] a) - 1] ]

-- A + s B
mAdd :: Mat -> Mat -> Double -> Mat
mAdd a b s = zipWith (zipWith (\v w -> v + s * w)) a b

mVec :: Mat -> [Double] -> [Double]
mVec a x = [ foldl' (\acc (v, xj) -> acc + v * xj) 0 (zip r x) | r <- a ]

-- A x = b をガウスの消去法（行の入れかえつき）で解く。b は行列（列がいくつも）。解けなければ Nothing
mSolveM :: Mat -> Mat -> Maybe Mat
mSolveM a b = runST $ do
  let n = length a
      rows = zipWith (++) a b
      w = length (headOr [] rows)
  mm <- UM.replicate (n * w) 0
  forM_ (zip [0 ..] rows) $ \(i, r) -> forM_ (zip [0 ..] r) $ \(j, v) -> UM.unsafeWrite mm (i * w + j) v
  let rd i j = UM.unsafeRead mm (i * w + j)
      colLoop c
        | c >= n = pure True
        | otherwise = do
            let pick p r = if r >= n then pure p else do
                  vr <- rd r c
                  vp <- rd p c
                  pick (if abs vr > abs vp then r else p) (r + 1)
            p <- pick c (c + 1)
            vp <- rd p c
            if abs vp < 1e-12 || isNaN vp then pure False else do
              when (p /= c) $ forM_ [0 .. w - 1] $ \j -> do
                x1 <- rd c j
                x2 <- rd p j
                UM.unsafeWrite mm (c * w + j) x2
                UM.unsafeWrite mm (p * w + j) x1
              forM_ [0 .. n - 1] $ \r -> when (r /= c) $ do
                rc <- rd r c
                cc <- rd c c
                let f = rc / cc
                when (f /= 0) $ forM_ [c .. w - 1] $ \j -> do
                  cj <- rd c j
                  rj <- rd r j
                  UM.unsafeWrite mm (r * w + j) (rj - f * cj)
              colLoop (c + 1)
  ok <- colLoop 0
  if not ok then pure Nothing else do
    xs <- mapM (\i -> do
      d <- rd i i
      mapM (\j -> fmap (/ d) (rd i j)) [n .. w - 1]) [0 .. n - 1]
    pure (Just xs)

-- b が数の列のとき
mSolve :: Mat -> [Double] -> Maybe [Double]
mSolve a b = fmap (map (headOr 0)) (mSolveM a (map (: []) b))

mInv :: Mat -> Maybe Mat
mInv a = mSolveM a (mEye (length a))

mSym :: Mat -> Mat                            -- 丸めの誤差で崩れた対称性を戻す
mSym a = let t = mT a in zipWith (zipWith (\v w -> 0.5 * (v + w))) a t

-- ---- カルマンフィルタ：予測 x ← F x、P ← F P Fᵀ + Q ／ 更新 K = P Hᵀ (H P Hᵀ + R)⁻¹、x ← x + K (z − H x)、P ← (I − K H) P
data KF = KF { kfX :: [Double], kfP :: Mat }

kfPredict :: Mat -> Mat -> KF -> KF
kfPredict f q kf = KF (mVec f (kfX kf)) (mSym (mAdd (mMul (mMul f (kfP kf)) (mT f)) q 1))

-- 更新した KF と（イノベーション y, その共分散 S）。S が解けなければ Nothing（KF はそのまま）
kfUpdate :: [Double] -> Mat -> Mat -> KF -> (KF, Maybe ([Double], Mat))
kfUpdate z h r kf =
  let hx = mVec h (kfX kf)
      y = zipWith (-) z hx
      s = mAdd (mMul (mMul h (kfP kf)) (mT h)) r 1
  in case mInv s of
       Nothing -> (kf, Nothing)
       Just si ->
         let k = mMul (mMul (kfP kf) (mT h)) si
             x' = zipWith (\v kr -> v + foldl' (\a (kk, yj) -> a + kk * yj) 0 (zip kr y)) (kfX kf) k
             p' = mSym (mMul (mAdd (mEye (length (kfX kf))) (mMul k h) (-1)) (kfP kf))
         in (KF x' p', Just (y, s))

-- 等速モデル（状態 [x, y, vx, vy]）。qa = 加速度のゆらぎの大きさ → (F, Q)
cvModel :: Double -> Double -> (Mat, Mat)
cvModel dt qa =
  let a = dt ** 4 / 4 * qa
      b = dt ** 3 / 2 * qa
      c = dt * dt * qa
  in ( [[1, 0, dt, 0], [0, 1, 0, dt], [0, 0, 1, 0], [0, 0, 0, 1]]
     , [[a, 0, b, 0], [0, a, 0, b], [b, 0, c, 0], [0, b, 0, c]] )

-- 2 × 2 の共分散 → 楕円の半径 2 つ（1σ）と向き
ellipse2 :: Mat -> (Double, Double, Double)
ellipse2 p =
  let a = at' (at' p 0 []) 0 0
      b = at' (at' p 0 []) 1 0
      d = at' (at' p 1 []) 1 0
      tr2 = (a + d) / 2
      q = sqrt (max 0 (((a - d) / 2) ** 2 + b * b))
  in (sqrt (max 0 (tr2 + q)), sqrt (max 0 (tr2 - q)), 0.5 * atan2 (2 * b) (a - d))

-- k σ の楕円（太さ sw）
drawEllipse :: VW -> Double -> Double -> Mat -> Double -> RGB -> Float -> Picture
drawEllipse vw x y p k c sw =
  let (r1, r2, ang) = ellipse2 p
      pts = [ (wX vw (x + ex * cos ang - ey * sin ang), wY vw (y + ex * sin ang + ey * cos ang))
            | i <- [0 .. 48 :: Int], let t = 2 * pi * i2d i / 48, let ex = k * r1 * cos t, let ey = k * r2 * sin t ]
  in Color (col c) (polyline sw pts)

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
