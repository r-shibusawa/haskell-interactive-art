-- ============================================
-- 80-06 監視して切りかえる（シンプレックス構成）─ 運搬ロボットが周回コースを速く走る。速さを決めるのは「学習した制御器」（お手本をまねたリッジ回帰）。
-- でも学習した制御器は、横切る人のことを知らない。そこで監視役が毎コマ「この命令のあと、急ブレーキ（安全な制御器）で止まれるか」を計算する。
-- 止まる道のりが、人が来るかもしれない横断の区間にかかるなら、安全な制御器に切りかえる。危なくなくなったら学習した制御器に戻す
-- 人の速さの見積もりは 0.8 m/s。本当の人がそれより速いと、保証はくずれる（↑↓ で試せる）
-- 操作：M 監視役 あり ⇔ なし / ← → 進める速さ（1・2・4 倍）/ ↑↓ 本当の人の歩く速さ / R 最初から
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

sl6, rc6, ltot :: Double
sl6 = 6                                       -- ★ コースのまっすぐの長さ（m）
rc6 = 1.6                                     -- ★ カーブの半径（m）
ltot = 2 * sl6 + 2 * pi * rc6

vmax6, alat, aAcc, aDec, aBrk :: Double
vmax6 = 3.0                                   -- ★ 最高速（m/s）
alat = 2.0                                    -- ★ カーブの横の加速度（m/s²）
aAcc = 1.2                                    -- ★ 加速
aDec = 1.5                                    -- ★ ふつうの減速
aBrk = 3.0                                    -- ★ 急ブレーキ

vhEst, zone6, persR :: Double
vhEst = 0.8                                   -- ★ 人の速さの見積もり（m/s）
zone6 = 0.55                                  -- ★ 横断の区間の半分の長さ（m）
persR = 0.45                                  -- ★ 人が「コースの上にいる」幅（m）

cross6 :: [Double]
cross6 = [3, sl6 + pi * rc6 + 3]              -- 横断の位置（コースの道のり s）

pspeeds :: [Double]
pspeeds = [0.5, 0.8, 1.2]                     -- ★ 本当の人の速さの候補

py6, dt6 :: Double
py6 = 1.5                                     -- ★ 人が行ったり来たりする幅（コースから ± m）
dt6 = 1 / 60

-- シミュレーションの状態（ys dirs pause inHit は 2 人ぶん）
data Sim = Sim
  { mS, mV, mT :: !Double
  , mYs, mDirs, mPause :: [Double]
  , mFb :: !Bool, mOkRun, mSwitches :: !Int, mFbTime :: !Double, mHits :: !Int
  , mInHit :: [Bool], mLaps :: [Double], mLapStart, mFirstSwitchT, mFirstHitT :: !Double }

data World = World
  { wTh    :: [Double]                    -- 学習した制御器の係数
  , wSim   :: !Sim
  , wMon   :: !Bool
  , wSpd   :: !Int
  , wPs    :: !Int
  , wFbNow :: !Bool
  , wHist  :: Seq.Seq (Double, Bool)      -- (速さ, 安全な制御器か)
  , wTest  :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "80-06 Runtime monitor" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \_ _ w -> pure (step w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World trainLearned newSim6 True 1 1 False Seq.empty []

wrapS :: Double -> Double
wrapS s = jsMod (jsMod s ltot + ltot) ltot

-- 道のり s → コースの上の点（m）。下のまっすぐ → 右のカーブ → 上 → 左
trackXY :: Double -> V2
trackXY s0
  | s1 < sl6 = (lx + s1, cy - rc6)
  | s2 < pi * rc6 = let a = negate pi / 2 + s2 / rc6 in (rx + rc6 * cos a, cy + rc6 * sin a)
  | s3 < sl6 = (rx - s3, cy + rc6)
  | otherwise = let a = pi / 2 + s4 / rc6 in (lx + rc6 * cos a, cy + rc6 * sin a)
  where
    s1 = wrapS s0
    s2 = s1 - sl6
    s3 = s2 - pi * rc6
    s4 = s3 - sl6
    lx = 2.2
    rx = lx + sl6
    cy = 2.9

isCurve :: Double -> Bool
isCurve s0 = let s = wrapS s0 in (s >= sl6 && s < sl6 + pi * rc6) || s >= 2 * sl6 + pi * rc6

vLim :: Double -> Double
vLim s = if isCurve s then sqrt (alat * rc6) else vmax6

-- お手本：先のカーブに間に合うように減速する、いちばん速い走り方（d は 0.1 ずつ足していく。p5.js 版の for と同じ値）
expertAcc :: Double -> Double -> Double
expertAcc s v =
  let ds = takeWhile (<= 6) (iterate (+ 0.1) 0)
      vt = foldl' (\m d -> min m (sqrt (vLim (s + d) ** 2 + 2 * aDec * d))) vmax6 ds
  in clampv (3 * (vt - v)) (negate aDec) aAcc

feat6 :: Double -> Double -> [Double]
feat6 s v = let c d = if isCurve (s + d) then 1 else 0 in [1, v, v * v, c 0.5, c 1.5, c 2.5, c 3.5, v * c 1.5, v * c 3.5]

learnedAcc :: [Double] -> Double -> Double -> Double
learnedAcc th s v = clampv (dotv th (feat6 s v)) (negate aBrk) aAcc

trainData :: ([[Double]], [Double])
trainData = unzip (withSeed 606 (replicateR 2000 (do { a <- rnd; b <- rnd; let { s = a * ltot; v = b * 3.2 }; pure (feat6 s v, expertAcc s v) })))

trainLearned :: [Double]
trainLearned = let (f, y) = trainData in ridgeFit f y 1e-3

newSim6 :: Sim
newSim6 = Sim 0.5 0 0 [negate py6, 1.0] [1, -1] [0, 0] False 0 0 0 0 [False, False] [] 0 (-1) (-1)

-- [sa, sb] が区間にかかるか
zoneHit :: Double -> Double -> Double -> Bool
zoneHit sa sb c = or [ sb >= cc - zone6 && sa <= cc + zone6 | k <- [-1, 0, 1], let cc = c + k * ltot ]

-- 監視役：今の (s, v) から急ブレーキで止まるまでの道のりが、人が来うる区間にかからないか
fallbackSafe :: Double -> Double -> [Double] -> Bool
fallbackSafe s v ys =
  let tb = v / aBrk + dt6
      sEnd = s + (v * v) / (2 * aBrk) + 0.05
  in not (or [ abs y - persR <= vhEst * tb && zoneHit s sEnd c | (c, y) <- zip cross6 ys ])

-- 人：コースを横切って行ったり来たり（端で 0.8 秒休む）。目の前の区間にロボットがいれば待つ
peopleStep :: Double -> Double -> Sim -> Sim
peopleStep ps dt m = let (ys, ds, pa) = unzip3 (zipWith one cross6 (zip3 (mYs m) (mDirs m) (mPause m))) in m { mYs = ys, mDirs = ds, mPause = pa }
  where
    one c (y, d, p)
      | p > 0 = (y, d, p - dt)
      | toward && abs y < 1.0 && abs y > persR && robotIn = (y, d, p)
      | abs y1 >= py6 = (signum y1 * py6, negate d, 0.8)
      | otherwise = (y1, d, p)
      where
        toward = y * d < 0
        robotIn = zoneHit (mS m) (mS m) c || zoneHit (mS m - 0.6) (mS m + 0.6) c
        y1 = y + d * ps * dt

-- 1 コマ。(次の状態, 安全な制御器を使ったか)
sim6Step :: [Double] -> Bool -> Double -> Sim -> (Sim, Bool)
sim6Step th mon ps m0 =
  let m1 = peopleStep ps dt6 m0
      aL = learnedAcc th (mS m1) (mV m1)
      v1 = clampv (mV m1 + aL * dt6) 0 (vmax6 + 0.5)
      s1 = mS m1 + ((mV m1 + v1) / 2) * dt6
      ok = fallbackSafe s1 v1 (mYs m1)     -- 学習した命令を 1 コマ使ったあとでも、まだ止まれるか
      m2 | not mon = m1
         | not ok = (if mFb m1 then m1 else m1 { mSwitches = mSwitches m1 + 1, mFirstSwitchT = if mFirstSwitchT m1 < 0 then mT m1 else mFirstSwitchT m1 })
                      { mFb = True, mOkRun = 0 }
         | mFb m1 = let r = mOkRun m1 + 1 in m1 { mOkRun = r, mFb = r < 10 }   -- 10 コマ続けて大丈夫なら戻す
         | otherwise = m1
      useFb = mon && mFb m2
      a = if useFb then negate aBrk else aL
      vn = clampv (mV m2 + a * dt6) 0 (vmax6 + 0.5)
      sOld = mS m2
      sN = mS m2 + ((mV m2 + vn) / 2) * dt6
      tN = mT m2 + dt6
      m3 = m2 { mS = sN, mV = vn, mT = tN, mFbTime = if useFb then mFbTime m2 + dt6 else mFbTime m2 }
      m4 = if floorI (sN / ltot) > floorI (sOld / ltot) then m3 { mLaps = mLaps m3 ++ [tN - mLapStart m3], mLapStart = tN } else m3
      hitK k = zoneHit (mS m4) (mS m4) (at' cross6 k 0) && abs (at' (mYs m4) k 0) < persR && mV m4 > 0.05
      m5 = foldl' (\m k -> let hit = hitK k
                               m' = if hit && not (at' (mInHit m) k False) then m { mHits = mHits m + 1, mFirstHitT = if mFirstHitT m < 0 then mT m else mFirstHitT m } else m
                           in m' { mInHit = setAt k hit (mInHit m') }) m4 [0, 1]
  in (m5, useFb)

step :: World -> World
step w0 =
  let ps = at' pspeeds (wPs w0) 0.8
      (sim, fb, hist) = foldl' (\(m, _, h) _ -> let (m', f) = sim6Step (wTh w0) (wMon w0) ps m in (m', f, h Seq.|> (mV m', f))) (wSim w0, False, wHist w0) [1 .. wSpd w0]
  in w0 { wSim = sim, wFbNow = fb, wHist = Seq.drop (max 0 (Seq.length hist - 900)) hist }

draw :: Env -> World -> Picture
draw env w = view env
  [ navyBoard env
  , hudTitle env "Monitor and switch: a learned controller and a safe controller (simplex architecture)"
      ("M monitor on / off   <- -> sim speed (1, 2, 4x)   Up/Down real walking speed of people (estimate " ++ jsNum vhEst ++ " m/s)   R start over")
  , panelBox ox oy (10.4 * pxs) (7 * pxs)
  , Color (col linec) (polyline 26 trackPts)
  , Color (colA 120 dimc) (polyline 1 trackPts)
  , Pictures [ crossing k | k <- [0, 1] ]
  , Color (col (if fbNow then amb else grn)) (polyline 5 bp)
  , Color (col (if fbNow then amb else sky)) (rectTL (sx rpx - 12) (sy rpy - 12) 24 24)
  , sayM (if fbNow then "S" else "L") (sx rpx) (sy rpy) 14 (col bgc)
  , note "Square = robot ('L' = learned controller, 'S' = safe controller)   Thick line = path to stop with hard braking" ox (oy + 7 * pxs + 24) ink 14
  , note "Striped zone = crossing people may enter (the stopping path must not reach it)" ox (oy + 7 * pxs + 44) dimc 14
  -- ---- 下：速さのグラフ（安全な制御器の時間を色で）
  , plotAxes g ("time (frames of the last " ++ show (jsRound (900 / 60)) ++ " s)") "speed [m/s]   yellow band = safe controller was active" [] [0, 1, 2, 3]
  , Color (colA 70 amb) (Pictures [ rectTL (gX g (i2d i)) (gy g) (gw g / 900 + 0.6) (gh g) | (i, (_, f)) <- zip [0 :: Int ..] hl, f ])
  , drawCurve g (map fst hl) sky 2
  -- ---- 右：数
  , panelBox rx 118 540 300
  , note ("monitor: " ++ (if wMon w then "ON" else "OFF (learned controller only)")) (rx + 16) 160 (if wMon w then grn else amb) 17
  , note ("controller now: " ++ (if fbNow then "safe controller (hard braking)" else "learned controller")) (rx + 16) 190 (if fbNow then amb else sky) 15
  , note ("switches: " ++ show (mSwitches m)) (rx + 16) 220 ink 15
  , note ("time on the safe controller: " ++ fmtN ((100 * mFbTime m) / maxN (mT m) 1e-9) 1 ++ "%") (rx + 16) 246 ink 15
  , note ("last lap time: " ++ lastLap ++ "   laps " ++ show (length (mLaps m))) (rx + 16) 272 ink 15
  , note ("collisions with people: " ++ show (mHits m)) (rx + 16) 302 (if mHits m > 0 then coral else grn) 16
  , note ("real walking speed " ++ jsNum ps ++ " m/s (estimate " ++ jsNum vhEst ++ ")" ++ (if ps > vhEst then "  <- faster than the estimate!" else "")) (rx + 16) 334 (if ps > vhEst then amb else dimc) 14
  , note ("sim speed " ++ show (wSpd w) ++ "x   elapsed " ++ fmtN (mT m) 0 ++ " s") (rx + 16) 360 dimc 14
  , note "Monitor rule: during the braking time tb, a person" (rx + 16) 392 dimc 14
  , note "walking at the estimated speed must not reach the crossing" (rx + 16) 412 dimc 14
  , drawSelfTest env (wTest w) ]
  where
    m = wSim w
    fbNow = wFbNow w
    ps = at' pspeeds (wPs w) 0.8
    pxs = 60
    ox = 40
    oy = 118
    sx x = ox + f2 x * pxs
    sy y = oy + (6.4 - f2 y) * pxs
    trackPts = [ let (x, y) = trackXY ((i2d i / 200) * ltot) in (sx x, sy y) | i <- [0 .. 200 :: Int] ]
    crossing k =                            -- 横断の区間と人
      let c = at' cross6 k 0
          (ax, ay) = trackXY (c - zone6)
          (bx, _) = trackXY (c + zone6)
          nrm = if k == 0 then -1 else 1
          yk = at' (mYs m) k 0
          blocked = abs yk - persR <= vhEst * (mV m / aBrk + dt6)
          (px, py) = trackXY c
          (hx, hy) = (px, py + nrm * yk)
          zx = min (sx ax) (sx bx)
          zw = abs (sx bx - sx ax)
      in Pictures
           [ if blocked then hazardRect zx (sy ay - 13) zw 26 (col amb) 10 False else Color (col grn) (frameTL 2 zx (sy ay - 13) zw 26)
           , Color (colA 90 lilac) (dashLine 1 (sx px) (sy (py + py6)) (sx px) (sy (py - py6)) 4 4)
           , Color (col lilac) (circleAt (sx hx) (sy hy) 20)
           , sayM "P" (sx hx) (sy hy) 14 (col bgc) ]
    sEnd = mS m + (mV m * mV m) / (2 * aBrk)
    bp = [ let (x, y) = trackXY (mS m + ((sEnd - mS m) * i2d i) / 20) in (sx x, sy y) | i <- [0 .. 20 :: Int] ]
    (rpx, rpy) = trackXY (mS m)
    g = G (ox + 30) 640 760 100 0 900 0 3.5
    hl = toList (wHist w)
    rx = 700
    lastLap = if null (mLaps m) then "-" else fmtN (lastOr 0 (mLaps m)) 1 ++ " s"

event :: Env -> Event -> World -> IO World
event _ ev w = case ev of
  EventKey (SpecialKey KeyRight) Down _ _ -> pure w { wSpd = min 4 (wSpd w * 2) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure w { wSpd = max 1 (wSpd w `div` 2) }
  EventKey (SpecialKey KeyUp) Down _ _ -> pure w { wPs = min (length pspeeds - 1) (wPs w + 1) }
  EventKey (SpecialKey KeyDown) Down _ _ -> pure w { wPs = max 0 (wPs w - 1) }
  EventKey (Char c) Down _ _
    | c == 'm' || c == 'M' -> pure w { wMon = not (wMon w) }
    | c == 'r' || c == 'R' -> pure w { wSim = newSim6, wHist = Seq.empty }
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. M で監視役を切って、何秒でぶつかるか見よう。監視役ありでは、どこで「S」（安全な制御器）に切りかわる？
-- 2. 安全な制御器の時間の割合と、1 周の時間の関係は？（安全のために何を払っている？）
-- 3. ↑↓ で本当の人を 1.2 m/s にすると、見積もり 0.8 m/s の監視役でもぶつかることがある。なぜ？
-- 4. ★ aBrk（急ブレーキ）を 1.5 にすると、切りかえの回数と 1 周の時間はどう変わる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let (f, y) = trainData
      th = ridgeFit f y 1e-3
      gr = ridgeGrad th f y 1e-3
      run mon = foldl' (\s _ -> fst (sim6Step th mon 0.8 s)) newSim6 [1 .. 3600 :: Int]
      on = run True
      off = run False
      -- 監視役が OK と言った状態から急ブレーキ：人がまっすぐコースへ（見積もりの速さで）来てもぶつからない
      okAll = withSeed 66 $ fmap and $ replicateR 300 $ do
        a <- rnd
        b <- rnd
        y0 <- rndRange (negate py6) py6
        y1 <- rndRange (negate py6) py6
        let s0 = a * ltot
            v0 = b * 3
        pure (not (fallbackSafe s0 v0 [y0, y1]) || brakeOk s0 v0 [y0, y1] 0 True)
      brakeOk s v ys t ok
        | not (t < (120 :: Int) && v > 0) = ok
        | otherwise =
            let ys' = map (\yy -> if abs yy <= vhEst * dt6 then 0 else yy - signum yy * vhEst * dt6) ys
                vn = maxN 0 (v - aBrk * dt6)
                s' = s + ((v + vn) / 2) * dt6
                bad = or [ zoneHit s' s' c && abs yy < persR && vn > 0.05 | (c, yy) <- zip cross6 ys' ]
            in brakeOk s' vn ys' (t + 1) (ok && not bad)
      lapOf accF vcap = go (0 :: Int) 0.5 0 0
        where go k s v t | k >= 2400 = 0
                         | otherwise = let vn = clampv (v + accF s v * dt6) 0 vcap
                                           s' = s + ((v + vn) / 2) * dt6
                                           t' = t + dt6
                                       in if s' >= ltot + 0.5 then t' else go (k + 1) s' vn t'
      lapE = lapOf expertAcc vmax6
      lapL = lapOf (learnedAcc th) (vmax6 + 0.5)
  in [ ("学習した制御器（リッジ回帰）：解での損失の勾配がほぼ 0（1e-8）", maxL (map abs gr) < 1e-8)
     , ("いつもの場面を 60 秒：監視役ありは一度もぶつからず、切りかえが 1 回以上ある", mHits on == 0 && mSwitches on >= 1)
     , ("同じ場面で監視役なしはぶつかる。監視役ありの最初の切りかえは、なしの最初の衝突より前", mHits off >= 1 && mFirstSwitchT on >= 0 && mFirstSwitchT on < mFirstHitT off)
     , ("監視役が「止まれる」と判定した 300 通りの状態：急ブレーキ中に、人が見積もりの速さでまっすぐ来てもぶつからない", okAll)
     , ("人がいなければ、学習した制御器の 1 周の時間はお手本の ±10% 以内（まねができている）", lapE > 0 && lapL > 0 && abs (lapL - lapE) / lapE < 0.1) ]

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

-- ---- 小さな回帰：ガウス型の山（RBF）を並べた特徴 → リッジ回帰（正規方程式をコレスキー分解で解く）
-- x と各中心はどちらも数のリスト（1 次元なら長さ 1）。先頭は 1（切片）
rbfFeat :: [Double] -> [[Double]] -> Double -> [Double]
rbfFeat x centers w = 1 : [ exp (negate (foldl' (\s (xi, ci) -> s + (xi - ci) ** 2) 0 (zip x c)) / (2 * w * w)) | c <- centers ]

-- A（対称・正定値）x = b
cholSolve :: [[Double]] -> [Double] -> [Double]
cholSolve a b = runST $ do
  let n = length b
      av = U.fromList (concat [ take n (r ++ repeat 0) | r <- take n (a ++ repeat []) ])
  l <- UM.replicate (n * n) 0
  forM_ [0 .. n - 1] $ \i -> forM_ [0 .. i] $ \j -> do
    s <- foldlM' (\s k -> do { lik <- UM.unsafeRead l (i * n + k); ljk <- UM.unsafeRead l (j * n + k); pure (s - lik * ljk) }) (U.unsafeIndex av (i * n + j)) [0 .. j - 1]
    if i == j then UM.unsafeWrite l (i * n + j) (sqrt (max s 1e-12))
    else do { ljj <- UM.unsafeRead l (j * n + j); UM.unsafeWrite l (i * n + j) (s / ljj) }
  y <- UM.replicate n 0
  forM_ [0 .. n - 1] $ \i -> do
    s <- foldlM' (\s k -> do { lik <- UM.unsafeRead l (i * n + k); yk <- UM.unsafeRead y k; pure (s - lik * yk) }) (at' b i 0) [0 .. i - 1]
    lii <- UM.unsafeRead l (i * n + i)
    UM.unsafeWrite y i (s / lii)
  x <- UM.replicate n 0
  forM_ [n - 1, n - 2 .. 0] $ \i -> do
    yi <- UM.unsafeRead y i
    s <- foldlM' (\s k -> do { lki <- UM.unsafeRead l (k * n + i); xk <- UM.unsafeRead x k; pure (s - lki * xk) }) yi [i + 1 .. n - 1]
    lii <- UM.unsafeRead l (i * n + i)
    UM.unsafeWrite x i (s / lii)
  U.toList <$> U.freeze x

foldlM' :: Monad m => (b -> a -> m b) -> b -> [a] -> m b
foldlM' f = go
  where go !acc [] = pure acc
        go !acc (x : xs) = f acc x >>= \a -> go a xs

-- 損失 ½Σ(θ·f − y)² + ½λ|θ|² を最小にする θ：(FᵀF + λI) θ = Fᵀy
ridgeFit :: [[Double]] -> [Double] -> Double -> [Double]
ridgeFit f y lam = runST $ do
  let m = length (headOr [] f)
  a <- UM.replicate (m * m) 0
  b <- UM.replicate m 0
  forM_ (zip f y) $ \(row, yr) -> do
    let rv = U.fromList (take m (row ++ repeat 0))
    forM_ [0 .. m - 1] $ \i -> do
      let fi = U.unsafeIndex rv i
      UM.unsafeModify b (+ fi * yr) i
      forM_ [0 .. m - 1] $ \j -> UM.unsafeModify a (+ fi * U.unsafeIndex rv j) (i * m + j)
  forM_ [0 .. m - 1] $ \i -> UM.unsafeModify a (+ lam) (i * m + i)
  av <- U.freeze a
  bv <- U.freeze b
  pure (cholSolve [ [ U.unsafeIndex av (i * m + j) | j <- [0 .. m - 1] ] | i <- [0 .. m - 1] ] (U.toList bv))

-- その損失の勾配（解では 0 になるはず）
ridgeGrad :: [Double] -> [[Double]] -> [Double] -> Double -> [Double]
ridgeGrad th f y lam = foldl' (\g (row, yr) -> let e = dotv th row - yr in zipWith (\gi fi -> gi + e * fi) g (row ++ repeat 0)) (map (lam *) th) (zip f y)

dotv :: [Double] -> [Double] -> Double
dotv a b = foldl' (+) 0 (zipWith (*) a b)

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
