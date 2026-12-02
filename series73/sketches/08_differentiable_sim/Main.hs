-- ============================================
-- 73-08 微分できるシミュレータ ─ シミュレーション全体を「双対数」で計算すると、結果（的とのずれ）の初速についての微分が一緒に出てくる
--   双対数 = 値 v と微分 (a, b) の組。足し算・掛け算・√ のたびに微分の規則（積の微分など）で a, b も計算する（前向きの自動微分）
--   その勾配で初速 (vx, vy) を勾配降下して、1 秒後にボールを的に当てる。床ではね返る（接触）と、勾配がとびとびになる
-- 操作：スペース 勾配降下 止める ⇔ 動かす / B 床ではね返る / ↑↓ 学習率 / クリック 左：的を置く・右の地図：初速をえらぶ / R やり直し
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

dsDt, grav, drag, bounceE :: Double
dsDt = 1 / 60                                 -- ★ 刻み
grav = 9.8                                    -- ★ 重力
drag = 0.08                                   -- ★ 空気抵抗の係数
bounceE = 0.7                                 -- ★ はね返り

dsN, mapN :: Int
dsN = 60                                      -- ★ ステップ数（1 秒）
mapN = 64                                     -- ★ 右の地図の細かさ

vxRange, vyRange :: (Double, Double)
vxRange = (0, 12)                             -- ★ 右の地図の範囲
vyRange = (-4, 12)

-- ---- 双対数（値と 2 つの微分）
data D = D { dv, da, db :: !Double }

dAdd, dSub, dMul :: D -> D -> D
dAdd p q = D (dv p + dv q) (da p + da q) (db p + db q)
dSub p q = D (dv p - dv q) (da p - da q) (db p - db q)
dMul p q = D (dv p * dv q) (da p * dv q + dv p * da q) (db p * dv q + dv p * db q)   -- 積の微分

dScale :: D -> Double -> D
dScale p k = D (dv p * k) (da p * k) (db p * k)

dSqrt :: D -> D
dSqrt p = let s = sqrt (max (dv p) 1e-12) in D s (da p / (2 * s)) (db p / (2 * s))

-- 双対数の結果：ずれ L、勾配、道すじ、はね返りの回数、終わりの位置
data Res = Res { rL :: !Double, rG :: !(Double, Double), rPath :: [(Double, Double)], rHits :: !Int, rEnd :: !(Double, Double) }

data World = World
  { wVel     :: !(Double, Double)
  , wTgt     :: !(Double, Double)
  , wDesc    :: !Bool
  , wLr      :: !Double
  , wBounce  :: !Bool
  , wMapRow  :: !Int
  , wMapVals :: U.Vector Double
  , wMapPic  :: Picture
  , wPathPts :: [(Double, Double)]
  , wFrame   :: !Int
  , wTest    :: [(String, Bool)] }

world0 :: World
world0 = resetMap (World (2, 2) (3, 1.6) True 0.05 False 0 U.empty Blank [] 0 [])

main :: IO ()
main = runSketch (sketch "73-08 Differentiable simulator" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \_ _ w -> pure (step w)
  , skDraw  = draw
  , skEvent = event }

-- ★ 双対数でシミュレーション。戻り値：ずれ L とその勾配 (dL/dvx, dL/dvy)
throwDual :: (Double, Double) -> Double -> Double -> Bool -> Bool -> Res
throwDual (tx, ty) vx0 vy0 bnc keep = go 0 (D 0 0 0) (D 1 0 0) (D vx0 1 0) (D vy0 0 1) 0 [(0, 1) | keep]
  where
    go :: Int -> D -> D -> D -> D -> Int -> [(Double, Double)] -> Res
    go n x y vx vy hits acc
      | n >= dsN = let ex = dSub x (D tx 0 0)
                       ey = dSub y (D ty 0 0)
                       l = dAdd (dMul ex ex) (dMul ey ey)
                   in Res (dv l) (da l, db l) (reverse acc) hits (dv x, dv y)
      | otherwise =
          let sp = dSqrt (dAdd (dMul vx vx) (dMul vy vy))
              vx1 = dSub vx (dScale (dMul sp vx) (dsDt * drag))           -- 空気抵抗 −k|v|v
              vy1 = dSub vy (dAdd (D (grav * dsDt) 0 0) (dScale (dMul sp vy) (dsDt * drag)))
              x1 = dAdd x (dScale vx1 dsDt)
              y1 = dAdd y (dScale vy1 dsDt)
              (y2, vy2, h2) = if bnc && dv y1 < 0 then (dScale y1 (-1), dScale vy1 (negate bounceE), hits + 1) else (y1, vy1, hits)   -- 床ではね返る：場合分け（ここで微分がとぶ）
          in go (n + 1) x1 y2 vx1 vy2 h2 (if keep then (dv x1, dv y2) : acc else acc)

-- 同じ計算をふつうの数で（値だけ。地図と有限差分に使う）
lossOnly :: (Double, Double) -> Double -> Double -> Bool -> Double
lossOnly (tx, ty) vx0 vy0 bnc = go 0 0 1 vx0 vy0
  where
    go :: Int -> Double -> Double -> Double -> Double -> Double
    go !n !x !y !vx !vy
      | n >= dsN = (x - tx) * (x - tx) + (y - ty) * (y - ty)
      | otherwise =
          let sp = sqrt (max (vx * vx + vy * vy) 1e-12)
              vx1 = vx - sp * vx * dsDt * drag
              vy1 = vy - (grav * dsDt + sp * vy * dsDt * drag)
              x1 = x + vx1 * dsDt
              y1 = y + vy1 * dsDt
          in if bnc && y1 < 0 then go (n + 1) x1 (negate y1) vx1 (negate bounceE * vy1) else go (n + 1) x1 y1 vx1 vy1

resetMap :: World -> World
resetMap w = w { wMapRow = 0, wMapVals = U.replicate (mapN * mapN) 0, wMapPic = mapPicture 0 U.empty }

-- 右の地図（初速ごとのずれ）を少しずつ計算
workMap :: Int -> World -> World
workMap rows w
  | wMapRow w >= mapN = w
  | otherwise =
      let r1 = min mapN (wMapRow w + rows)
          (lo, hi) = vxRange
          (vlo, vhi) = vyRange
          new = [ (r * mapN + c, lossOnly (wTgt w) (lo + ((i2d c + 0.5) / i2d mapN) * (hi - lo)) (vhi - ((i2d r + 0.5) / i2d mapN) * (vhi - vlo)) (wBounce w))
                | r <- [wMapRow w .. r1 - 1], c <- [0 .. mapN - 1] ]
          vals = wMapVals w U.// new
      in w { wMapRow = r1, wMapVals = vals, wMapPic = mapPicture r1 vals }

mapPicture :: Int -> U.Vector Double -> Picture
mapPicture rows vals = pixelImage mapN mapN 1 $ \c r ->
  if r >= rows || U.null vals then (14, 38, 72)
  else let l = vals U.! (r * mapN + c)
           v = clampv (1 - logBase 10 (1e-3 + l) / 2) 0 1.5 / 1.5
       in (q (14 + v * 230), q (38 + v * 190), q (72 + v * 20))
  where
    q x = fromIntegral (max 0 (min 255 (jsRound x)))

step :: World -> World
step w0 =
  let w = workMap 6 w0 { wFrame = wFrame w0 + 1 }
      (vx, vy) = wVel w
      r = throwDual (wTgt w) vx vy (wBounce w) False
      (gxv, gyv) = rG r
      gn = hypot gxv gyv
      sc = if gn > 20 then 20 / gn else 1
      vel' = (clampv (vx - wLr w * sc * gxv) (fst vxRange) (snd vxRange), clampv (vy - wLr w * sc * gyv) (fst vyRange) (snd vyRange))
  in if wDesc w && wFrame w `mod` 3 == 0      -- ★ 勾配降下：初速 ← 初速 − 学習率 × 勾配
       then w { wVel = vel', wPathPts = pushCap 300 vel' (wPathPts w) }
       else w

vwOf :: Env -> VW
vwOf env = (70, realToFrac (envH env) - 120, min 110 ((realToFrac (envW env) * 0.5 - 100) / 6))

mapBox :: Env -> (Float, Float, Float)
mapBox env = (envW env - 470, 120, 340)

draw :: Env -> World -> Picture
draw env w = view env
  [ blueprint env
  , hudTitle env "Differentiable simulator: get the gradient with dual numbers and hit the target"
      "Space gradient descent stop / go   B bounce on the floor   Up/Down learning rate   Click left: place target, right map: pick initial velocity   R reset"
  -- ---- 左：ボールの道すじ
  , Color (col dimc) (lineW 2 (f2 ox - 20, oyF) (scrX vw 6.4, oyF))
  , note (if wBounce w then "Floor (bounces)" else "No floor (passes through)") (f2 ox) (oyF + 24) dimc 14
  , Color (col yel) (polyline 2 [ scrP vw p | p <- rPath r, snd p > -1 ])
  , Color (col yel) (Pictures [ uncurry circleAt (scrP vw p) 5 | (k, p) <- zip [0 :: Int ..] (rPath r), k `mod` 6 == 0, snd p > -1 ])
  , Color (col yel) (circleAt (scrX vw (fst (rEnd r))) (scrY vw (maxN (-1) (snd (rEnd r)))) 14)
  , Color (col coral) (Pictures [ ringAt (scrX vw tx) (scrY vw ty) 26 3, lineW 3 (scrX vw tx - 18, scrY vw ty) (scrX vw tx + 18, scrY vw ty) ])
  , arrowLine 2 (col mint) (scrX vw 0, scrY vw 1) (scrX vw 0 + f2 vx * 14, scrY vw 1 - f2 vy * 14) 9
  , note "Match the position after 1 s (big dot) to the target" (f2 ox) 140 ink 14
  , note ("Miss L = " ++ fmtN (rL r) 4 ++ " m^2   bounces " ++ show (rHits r)) (f2 ox) 164 yel 15
  , note ("Gradient (dual) dL/dvx = " ++ fmtN gxv 3 ++ ", dL/dvy = " ++ fmtN gyv 3) (f2 ox) 188 mint 14
  , note ("Finite differences (compare)  " ++ fmtN fdx 3 ++ ", " ++ fmtN fdy 3) (f2 ox) 210 dimc 14
  , note ("Learning rate " ++ jsNum (wLr w) ++ " (Up/Down)   " ++ (if wDesc w then "descending" else "Space: gradient descent")) (f2 ox) 236 (if wDesc w then coral else dimc) 14
  -- ---- 右：初速の地図（明るい = ずれが小さい）
  , Translate (mx + ms / 2) (my + ms / 2) (Scale (ms / i2f mapN) (negate (ms / i2f mapN)) (wMapPic w))
  , Color (col coral) (polyline 2 [ (px a, py b) | (a, b) <- wPathPts w ])
  , Color (col mint) (circleAt (px vx) (py vy) 10)
  , arrowLine 2 (col mint) (px vx, py vy) (px vx - f2 (gxv / gnD) * 30, py vy + f2 (gyv / gnD) * 30) 8
  , note "Initial velocity map (bright = small miss)" mx (my - 12) ink 14
  , note "x: vx 0..12, y: vy -4..12 m/s" mx (my + ms + 20) dimc 14
  , note "Green arrow = -gradient (downhill)" mx (my + ms + 40) mint 14
  -- ---- 右下：vy だけ動かしたときのずれ
  , plotAxes g "vy (vx fixed)" "miss L" [-4, 0, 4, 8, 12] [0, 10, 20]
  , Color (col yel) (polyline 2 [ (gX g v, gY g (lossOnly (wTgt w) vx v (wBounce w))) | k <- [0 .. 200 :: Int], let v = fst vyRange + (i2d k / 200) * (snd vyRange - fst vyRange) ])
  , Color (col mint) (Pictures [ lineW 2 (x0 - dx, y0 - sl * dx) (x0 + dx, y0 + sl * dx), circleAt x0 y0 8 ])   -- 接線（傾き = 双対数の dL/dvy）
  , note "Green line = slope from dual numbers" (gx g) (gy g + gh g + 50) mint 14
  , drawSelfTest env (wTest w) ]
  where
    vw@(ox, oy, _) = vwOf env
    oyF = f2 oy
    (tx, ty) = wTgt w
    (vx, vy) = wVel w
    r = throwDual (wTgt w) vx vy (wBounce w) True
    (gxv, gyv) = rG r
    gnD = let v = hypot gxv gyv in if v == 0 || isNaN v then 1 else v
    h = 1e-6
    lo a b = lossOnly (wTgt w) a b (wBounce w)
    fdx = (lo (vx + h) vy - lo (vx - h) vy) / (2 * h)
    fdy = (lo vx (vy + h) - lo vx (vy - h)) / (2 * h)
    (mx, my, ms) = mapBox env
    px v = mx + f2 ((v - fst vxRange) / (snd vxRange - fst vxRange)) * ms
    py v = my + f2 ((snd vyRange - v) / (snd vyRange - fst vyRange)) * ms
    g = G mx (my + ms + 80) ms 150 (fst vyRange) (snd vyRange) 0 20
    x0 = gX g vy
    y0 = gY g (rL r)
    sl = (negate (f2 gyv) * (gh g / 20)) / (gw g / 16)
    dx = 40 / sqrt (1 + sl * sl)

event :: Env -> Event -> World -> IO World
event env ev w = pure $ case ev of
  EventKey (SpecialKey KeySpace) Down _ _ -> w { wDesc = not (wDesc w) }
  EventKey (SpecialKey KeyUp) Down _ _ -> w { wLr = min 0.4 (fixedNum 4 (wLr w * 2)) }
  EventKey (SpecialKey KeyDown) Down _ _ -> w { wLr = max 0.005 (fixedNum 4 (wLr w / 2)) }
  EventKey (Char c) Down _ _
    | c `elem` "bB" -> (resetMap w { wBounce = not (wBounce w) }) { wPathPts = [] }
    | c `elem` "rR" -> w { wVel = (2, 2), wPathPts = [] }
  EventKey (MouseButton LeftButton) Down _ pos ->
    let (mxp, myp) = toP5 env pos
        (mx, my, ms) = mapBox env
        (ox, oy, s) = vwOf env
    in if mxp >= mx && mxp < mx + ms && myp >= my && myp < my + ms
         then w { wVel = (fst vxRange + f2d ((mxp - mx) / ms) * (snd vxRange - fst vxRange), snd vyRange - f2d ((myp - my) / ms) * (snd vyRange - fst vyRange)), wPathPts = [] }
         else if mxp < mx - 40 && myp > 260
           then (resetMap w { wTgt = (clampv ((f2d mxp - ox) / s) 0.5 6, clampv ((oy - f2d myp) / s) 0.1 4) }) { wPathPts = [] }
           else w
  _ -> w
  where f2d = realToFrac :: Float -> Double

-- ---------- やってみよう ----------
-- 1. スペースで勾配降下。地図の上で赤い道すじはどう下っていく？ 学習率を大きくすると？
-- 2. B で床ではね返るようにすると、地図に「さかい目」ができる。そこをまたぐと勾配はどうなる？
-- 3. 的を床すれすれ（低い所）に置いて、はね返りありで当ててみよう。うまくいく？
-- 4. 有限差分は 1 つの微分に 2 回のシミュレーションが必要。初速が 100 個あったら？（双対数なら一度に出せる）

-- はじめて床に当たるステップ（なければ −1）
firstBounce :: Double -> Double -> Int
firstBounce vx0 vy0 = go 0 1 vx0 vy0
  where
    go :: Int -> Double -> Double -> Double -> Int
    go n y vx vy
      | n >= dsN = -1
      | otherwise =
          let sp = hypot vx vy
              vx1 = vx - dsDt * drag * sp * vx
              vy1 = vy - dsDt * (grav + drag * sp * vy)
              y1 = y + dsDt * vy1
          in if y1 < 0 then n else go (n + 1) y1 vx1 vy1

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("双対数：v³ の微分 = 3v²", near (da c) (3 * 1.7 * 1.7) 1e-12 && near (dv c) (1.7 ** 3) 1e-12)
  , ("接触なし：双対数の勾配 = 有限差分（相対 1e-5）", hypot (fst (rG r) - fst f) (snd (rG r) - snd f) / gn < 1e-5 && gn > 0.1)
  , ("勾配降下 200 回で、ずれが最初の 1% 未満", uncurry (\a b -> lossOnly tg a b False) vEnd < 0.01 * l0)
  , ("はね返りあり（さかい目から遠い所）：双対数 = 有限差分", rHits rb == 1 && hypot (fst (rG rb) - fst fb) (snd (rG rb) - snd fb) / uncurry hypot (rG rb) < 1e-5)
  , ("さかい目をまたぐと、勾配がとぶ（10% 以上）", jump) ]
  where
    c = dMul (dMul (D 1.7 1 0) (D 1.7 1 0)) (D 1.7 1 0)
    tg = (3, 1.6)
    fd vx vy bnc = let h = 1e-5 in ((lossOnly tg (vx + h) vy bnc - lossOnly tg (vx - h) vy bnc) / (2 * h), (lossOnly tg vx (vy + h) bnc - lossOnly tg vx (vy - h) bnc) / (2 * h))
    r = throwDual tg 4 5 False False
    f = fd 4 5 False
    gn = uncurry hypot (rG r)
    l0 = lossOnly tg 2 2 False
    vEnd = foldl' gdStep (2, 2) [1 .. 200 :: Int]
    gdStep (a, b) _ = let (g1, g2) = rG (throwDual tg a b False False)
                          n2 = hypot g1 g2
                          s = if n2 > 20 then 20 / n2 else 1
                      in (a - 0.05 * s * g1, b - 0.05 * s * g2)
    rb = throwDual tg 4 0 True False
    fb = fd 4 0 True
    jump = go 0 Nothing
      where
        go :: Int -> Maybe Int -> Bool
        go k prev
          | k > 300 = False
          | otherwise =
              let vy = -1 + i2d k * 0.01
                  st = firstBounce 4 vy
              in case prev of
                   Just p | st /= p ->
                     let a = snd (rG (throwDual tg 4 (vy - 0.01) True False))
                         b = snd (rG (throwDual tg 4 vy True False))
                     in abs (a - b) > 0.1 * maxN (abs a) (abs b) || go (k + 1) (Just st)
                   _ -> go (k + 1) (Just st)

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
