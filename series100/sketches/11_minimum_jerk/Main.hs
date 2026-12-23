-- ============================================
-- 11 なめらかな手の動き ─ 手を点から点へ動かすとき、道すじはほぼまっすぐで、速さは釣鐘形になる。
-- この形は「躍度（加速度の変わる速さ）の 2 乗の合計を最小にする」と決めるだけで出てくる：x(s) = 10s³ − 15s⁴ + 6s⁵（s = t/T）
-- 両端で速度も加速度も 0。最大の速さは平均の速さのちょうど 1.875 倍（15/8）。かかる時間 T がどう決まるかは別の話（シリーズ 52 のフィッツの法則）
-- マウスを光っている円に入れて、もう一方の円まで一気に動かす → 自分の速さの形と、躍度最小の形を重ねて比べる
-- ↑ ↓ 2 つの円の距離　D 合成した手の動き（自動）　0 記録を消す　S 画面を保存（SVG）　HUD：学習用・医療用ではありません
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl')
import qualified Data.Vector.Unboxed as U
import Data.Int (Int32)
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

yc11, xm11, rc11 :: Double
yc11 = 260                                    -- 円の高さ、まん中、半径 [ピクセル]
xm11 = 640
rc11 = 26

smooth11, edge11, h11 :: Double
smooth11 = 0.030                              -- ★ 記録をならす幅 [s]（ガウス関数の標準偏差）
edge11 = 0.05                                 -- 動きの始まりと終わり = 最大の速さの 5 % を横切る時刻
h11 = 0.01                                    -- 解析のきざみ（100 Hz）[s]

type Track = U.Vector (Double, Double, Double)   -- 記録：(時刻 [s], x, y)

-- 解析の結果：ならした位置、速さ、かかった時間 T、距離、始まりの時刻、最大 ÷ 平均、躍度の合計、山の位置、道のり ÷ 直線
data Move = Move { mX, mY, mSp :: !(U.Vector Double), mT, mD, mT0, mRatio, mCost, mSym, mStraight :: !Double }

data World = World
  { wDist :: !Double, wDemo :: !Bool, wFrom :: !Int, wArmed, wMoving :: !Bool, wRec :: !Track, wCur :: !(Double, Double)   -- 円の距離、合成か、出発する円、用意、記録中、軌跡、手の位置
  , wLast :: !(Maybe Move), wPeaks :: ![Double], wDemoT :: !Double, wDemoN :: !Int, wTrial :: !Track, wNow :: !Double }

world0 :: World
world0 = w { wLast = r, wPeaks = maybe [] ((: []) . mRatio) r }
  where
    w = nextDemo11 (World 640 True 0 False False U.empty (0, 0) Nothing [] 0 0 U.empty 0)
    r = analyse11 (wTrial w)

main :: IO ()
main = runSketch (sketch "100-11 Minimum jerk" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> (pure $! world0)
  , skStep  = step
  , skDraw  = draw
  , skEvent = event }

ends11 :: World -> Int -> (Double, Double)    -- 円 k の中心
ends11 w k = (xm11 + (if k == 0 then -1 else 1) * wDist w / 2, yc11)

edgeFrac :: Double                            -- 躍度最小の動きで、5 % を横切る区間が全体に占める割合
edgeFrac = 1 - 2 * ((1 - sqrt (1 - 4 * sqrt (edge11 * 1.875 / 30))) / 2)

-- 記録 → 100 Hz にならして、速さの形・T・なめらかさを出す
analyse11 :: Track -> Maybe Move
analyse11 raw
  | m < 8 || n < 12 || not (pk > 1) || not (tt > 0.05) || not (dd > 5) = Nothing
  | otherwise = Just (Move xs ys sp tt dd (mid - tt / 2) (pk / (dd / tt)) (cost * tt ** 5 / (dd * dd)) ((i2d ip * h - (mid - tt / 2)) / tt) (len / dd))
  where
    m = U.length raw
    h = h11
    at k = U.unsafeIndex raw k
    time k = let (t, _, _) = at k in t
    n = floorI ((time (m - 1) - time 0) / h)
    raws = U.unfoldrExactN (n + 1) go (0, 0)  -- 直線でつないで等間隔に
      where
        go (!i, !j0) =
          let t = time 0 + i2d i * h
              j = until (\k -> not (k < m - 2 && time (k + 1) < t)) (+ 1) j0
              (ta, xa, ya) = at j
              (tb, xb, yb) = at (j + 1)
              u = clampv ((t - ta) / max 1e-6 (tb - ta)) 0 1
          in ((xa + u * (xb - xa), ya + u * (yb - ya)), (i + 1 :: Int, j :: Int))
    weights = [ (k, exp (-0.5 * (i2d k * h / smooth11) ^ (2 :: Int))) | k <- [-12 .. 12] ]
    wsum = foldl' (+) 0 (map snd weights)
    sm a = U.generate (n + 1) (\i -> foldl' (\s (k, g) -> s + g * U.unsafeIndex a (max 0 (min n (i + k)))) 0 weights / wsum)
    dif a = U.generate (n + 1) (\i -> let p = min n (i + 1); q = max 0 (i - 1) in (U.unsafeIndex a p - U.unsafeIndex a q) / (h * i2d (p - q)))
    xs = sm (U.map fst raws)
    ys = sm (U.map snd raws)
    vx = dif xs
    vy = dif ys
    sp = U.zipWith hypot vx vy
    pk = U.maximum sp
    ip = argMaxV sp
    lim = edge11 * pk
    a0 = until (\i -> not (i > 0 && sp U.! (i - 1) > lim)) (subtract 1) ip
    b0' = until (\i -> not (i < n && sp U.! (i + 1) > lim)) (+ 1) ip
    -- 横切る時刻を直線で細かく
    ca = if a0 > 0 then i2d a0 - 1 + (lim - sp U.! (a0 - 1)) / max 1e-9 (sp U.! a0 - sp U.! (a0 - 1)) else 0
    cb = if b0' < n then i2d b0' + (sp U.! b0' - lim) / max 1e-9 (sp U.! b0' - sp U.! (b0' + 1)) else i2d n
    tt = (cb - ca) * h / edgeFrac
    mid = (ca + cb) / 2 * h
    dd = hypot (U.last xs - U.head xs) (U.last ys - U.head ys)
    jx = dif (dif vx)
    jy = dif (dif vy)
    cost = U.foldl' (+) 0 (U.slice a0 (b0' - a0 + 1) (U.zipWith (\p q -> (p * p + q * q) * h) jx jy))
    len = foldl' (+) 0 [ hypot (xs U.! i - xs U.! (i - 1)) (ys U.! i - ys U.! (i - 1)) | i <- [1 .. n] ]

-- 合成した「手の動き」：躍度最小の動き + 途中の小さな修正 + ゆっくりしたずれ + 小さな雑音（種つき、100 Hz）
demoTrial11 :: Int -> Double -> Double -> Track
demoTrial11 seed dist dir = withSeed seed $ do
  r1 <- rnd
  r2 <- rnd
  z <- randn
  r3 <- rnd
  let tt = 0.62 + 0.25 * r1
      under = 0.05 + 0.06 * r2
      bow = 14 * z
      ph = 6 * r3
      point k =
        let t = i2d k / 100 - 0.1
            m = (1 - under) * mjPos (t / tt) + under * mjPos ((t - 0.72 * tt) / 0.34)
            s = clampv (t / tt) 0 1
        in (i2d k / 100, xm11 - dir * dist / 2 + dir * dist * m + 0.5 * sin (40 * t + ph), yc11 + bow * 16 * s * s * (1 - s) * (1 - s) + 0.5 * cos (37 * t + ph))
  pure (U.generate (jsRound ((tt + 0.45) * 100) + 1) point)

nextDemo11 :: World -> World
nextDemo11 w = w { wDemoN = n, wTrial = demoTrial11 (1000 + n) (wDist w) (if odd n then 1 else -1), wDemoT = -0.6 }
  where n = wDemoN w + 1

finish11 :: Track -> World -> World           -- 1 回の動きを調べて、結果に加える
finish11 pts w = case analyse11 pts of
  Just r | mD r > wDist w * 0.6 -> w { wLast = Just r, wPeaks = let ps = wPeaks w ++ [mRatio r] in drop (length ps - 40) ps }
  _ -> w

step :: Env -> Float -> World -> IO World
step env dt w0
  | wDemo w0 =
      let t = wDemoT w + min 0.05 (realToFrac dt)
          p = wTrial w
          i = max 0 (min (U.length p - 1) (floorI (t * 100)))
          (_, x, y) = p U.! i
          (dur, _, _) = U.last p
          w1 = w { wDemoT = t, wCur = (x, y), wRec = U.take (i + 1) p, wFrom = if odd (wDemoN w) then 0 else 1 }
      in pure $! if t > dur + 0.3 then nextDemo11 (finish11 p w1) else w1
  | otherwise = let (mx, my) = mousePx env in pure $! track11 (realToFrac mx, realToFrac my) w
  where w = w0 { wNow = wNow w0 + realToFrac dt }

-- 自分のマウス：円から出たら記録を始め、もう一方の円の中で止まったら終わり
track11 :: (Double, Double) -> World -> World
track11 cur@(cx, cy) w0
  | not (wMoving w) = if inside (wFrom w) rc11 then w { wArmed = True, wRec = U.drop (min (max 0 (U.length r - 2)) (U.length (U.takeWhile (\(t, _, _) -> t < now - 0.15) r))) r }
                      else if wArmed w then w { wMoving = True } else w { wRec = U.drop (U.length r - 2) r }
  | inside (1 - wFrom w) (rc11 * 1.4) && still = reset (finish11 r w) { wFrom = 1 - wFrom w }
  | now - tFirst > 4 = reset w
  | otherwise = w
  where
    now = wNow w0
    r = U.snoc (wRec w0) (now, cx, cy)
    w = w0 { wCur = cur, wRec = r }
    (tFirst, _, _) = U.head r
    inside k rad = let (ex, ey) = ends11 w0 k in hypot (cx - ex) (cy - ey) < rad
    still = maybe False (\(_, x, y) -> hypot (cx - x) (cy - y) < 3) (U.find (\(t, _, _) -> t > now - 0.12) r)

reset :: World -> World
reset w = w { wMoving = False, wArmed = False, wRec = U.empty }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Smooth hand movements: from point to point, the speed has a bell shape"
      ("Mouse: enter the lit circle, then move to the other circle in one go    Up/Down: distance " ++ showNum (wDist w) ++ "    D: synthetic hand " ++ (if wDemo w then "ON" else "OFF") ++ "    0: clear the record    S: save")
  , panelBox 60 130 1160 250
  , Pictures [ Pictures [ if src && not (wMoving w) then Color (colA 90 yelC) (circleAt x y (2 * d2f rc11)) else Blank, Color (col (if src then yelC else orgC)) (ringAt x y (2 * d2f rc11) 3) ]
             | k <- [0, 1], let src = k == wFrom w, let (x, y) = f2 (ends11 w k) ]
  , Color (col (72, 94, 90)) (Line [(x0 + 26, y0), (x1 - 26, y0)])
  , Color (col skyC) (polyline 2.5 [ (d2f x, d2f y) | (_, x, y) <- U.toList (wRec w) ])
  , if cy > 130 && cy < 380 then Color (col skyC) (circleAt cx cy 15) else Blank
  , note status 76 154 yelC
  , noteR 14 "for learning, not medical" 1210 154 dimC
  , maybe Blank (drawPlots11 (wPeaks w)) (wLast w)
  , toyNote env, drawSelfTest env selfTest ]
  where
    f2 (a, b) = (d2f a, d2f b)
    (x0, y0) = f2 (ends11 w 0)
    (x1, _) = f2 (ends11 w 1)
    (cx, cy) = f2 (wCur w)
    status | wDemo w = "synthetic hand movement (model). Press D and try with your own mouse"
           | wMoving w = "recording..."
           | wArmed w = "ready: go to the other circle!"
           | otherwise = "put the mouse in the lit circle"

drawPlots11 :: [Double] -> Move -> Picture
drawPlots11 peaks r = Pictures
  [ plotAxes g1 "time s = t/T" "progress (blue: record)" tk [0, 0.5, 1]
  , fnCurve g1 (col orgC) 2.5 100 mjPos
  , curveXY g1 (col skyC) 2.5 (zip xs (zipWith (\x y -> ((x - px0) * ax + (y - py0) * ay) / mD r) (U.toList (mX r)) (U.toList (mY r))))
  , plotAxes g2 "time s = t/T" "speed / mean (orange: min jerk)" tk [0, 0.5 .. 2.5]
  , fnCurve g2 (col orgC) 2.5 100 mjVel, curveXY g2 (col skyC) 2.5 (zip xs [ v / (mD r / mT r) | v <- U.toList (mSp r) ])
  , hLine g2 (col dimC) 1 1.875, note "1.875" (gx g2 + 6) (gY g2 1.875 - 5) dimC
  , note ("time T = " ++ fmtN (mT r) 2 ++ " s    distance " ++ fmtN (mD r) 0 ++ " px") 870 450 inkC
  , note ("peak / mean speed = " ++ fmtN (mRatio r) 2 ++ " (ideal 1.875)") 870 476 skyC
  , note ("peak at s = " ++ fmtN (mSym r) 2 ++ " (symmetric: 0.5)") 870 502 inkC
  , note ("path / straight distance = " ++ fmtN (mStraight r) 2) 870 528 inkC
  , note ("total jerk " ++ fmtN (mCost r) 0 ++ " (min 720; shaking adds)") 870 554 inkC
  , plotAxes g3 "" "peak / mean so far" [] [1, 2, 3], hLine g3 (col orgC) 1 1.875
  , Pictures [ dotAt g3 skyC 7 (i + 0.7) v | (i, v) <- zip [0 ..] peaks ] ]
  where
    tk = [0, 0.25, 0.5, 0.75, 1]
    g1 = graph 80 440 330 230 (-0.15) 1.15 0 1.1
    g2 = graph 480 440 330 230 (-0.15) 1.15 0 2.6
    g3 = graph 905 600 325 70 0 40 1 3
    xs = [ (i2d i * h11 - mT0 r) / mT r | i <- [0 .. U.length (mSp r) - 1] ]
    (px0, py0) = (ix (mX r) 0, ix (mY r) 0)
    (ax, ay) = ((U.last (mX r) - px0) / mD r, (U.last (mY r) - py0) / mD r)

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just KU | wDist w < 960 -> pure $! change w { wDist = wDist w + 80 }
  Just KD | wDist w > 160 -> pure $! change w { wDist = wDist w - 80 }
  Just (KC 'd') -> pure $! change w { wDemo = not (wDemo w) }
  Just (KC '0') -> pure w { wPeaks = [] }
  Just (KC 's') -> saveSvg "minimum_jerk" env (draw env w) >> pure w
  _ -> pure w
  where change v = let u = reset v in if wDemo u then nextDemo11 u else u

-- ---------- やってみよう ----------
-- 1. D で自分のマウスに切りかえて 10 回動かそう。「最大 ÷ 平均」は 1.875 の近くに集まる？
-- 2. わざとゆっくり、慎重に動かすと、速さの形はどうなる？（山がいくつにも分かれる → 細かい修正）
-- 3. ↓ で距離を短くしても、時間で割ってそろえた形は同じ？
-- 4. ★ smooth11 を 0.01 にすると、記録の形と「躍度の合計」はどう変わる？ ならすことの良い点と悪い点は？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("始まりと終わりで、速度も加速度も 0。位置は 0 と 1", all (\s -> near (mjVel s) 0 1e-12 && near (mjAcc s) 0 1e-12) [0, 1] && near (mjPos 0) 0 1e-12 && near (mjPos 1) 1 1e-12)
  , ("最大の速さ = 平均の 1.875 倍（" ++ fmtN (pk / av) 6 ++ "、1e-6 以内）", near (pk / av) 1.875 1e-6)
  , ("速さの形は左右対称", foldl' max 0 [ max (abs (mjVel s - mjVel (1 - s))) (abs (mjPos s + mjPos (1 - s) - 1)) | k <- [0 .. 100 :: Int], let s = i2d k / 100 ] < 1e-12)
  , ("躍度の 2 乗の合計は 720 で、両端の条件を守ったまま形を変えると必ず増える", near c0 720 0.01 && cost 0.5 > c0 + 0.1 && cost (-0.5) > c0 + 0.1)
  , ("記録の解析：躍度最小の動きを入れると T = 0.8 秒（ならすので少し長めに出る：" ++ num mT 3 r ++ "）、比 1.875（" ++ num mRatio 3 r ++ "）", ok r (\v -> near (mT v) 0.8 0.035 && near (mRatio v) 1.875 0.05 && near (mSym v) 0.5 0.02))
  , ("合成した手の動き：比は 1.5〜2.4 の中。躍度の合計は最小の動きより大きい", ok d (\v -> mRatio v > 1.5 && mRatio v < 2.4 && ok r (\u -> mCost v > mCost u)))
  , ("同じ種 → 同じ動き", hashOf 5 == valHash (U.map (\(_, x, _) -> x) (demoTrial11 5 640 1)) && hashOf 5 /= hashOf 6) ]
  where
    n = 2000 :: Int
    av = foldl' (+) 0 [ mjVel ((i2d k + 0.5) / i2d n) / i2d n | k <- [0 .. n - 1] ]
    pk = foldl' max 0 [ mjVel (i2d k / i2d n) | k <- [0 .. n] ]
    -- 両端の条件を守る変形 z³(1 − z)³(1 + z) を c 倍足したときの、躍度の 2 乗の合計
    cost c = foldl' (+) 0 [ j * j / i2d n | k <- [0 .. n - 1], let u = (i2d k + 0.5) / i2d n, let j = mjJerk u + c * d3 u ]
    d3 u = let h = 1e-3 in (bump (u + 2 * h) - 2 * bump (u + h) + 2 * bump (u - h) - bump (u - 2 * h)) / (2 * h * h * h)
    bump z = (z * (1 - z)) ^ (3 :: Int) * (1 + z)
    c0 = cost 0
    r = analyse11 (U.generate 111 (\k -> (i2d k / 100, 100 + 500 * mjPos ((i2d k / 100 - 0.15) / 0.8), 300)))
    d = analyse11 (demoTrial11 1001 640 1)
    ok m f = maybe False f m
    num f k = maybe "?" (\v -> fmtN (f v) k)
    hashOf s = valHash (U.map (\(_, x, _) -> x) (demoTrial11 s 640 1))

-- ==================================================
-- ここから下は「筋肉と運動の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（体育館と黒板：深い緑がかった石板の地、チョークの白、あたたかいオレンジ = 筋・力、空色 = 電気・はかった値）
type RGB = (Float, Float, Float)

bgC, inkC, orgC, skyC, grnC, redC, yelC, vioC, dimC, panelC, lineC, faintC :: RGB
bgC = (20, 34, 32)                            -- 背景（黒板）
inkC = (240, 240, 230)                        -- 文字（チョークの白）
orgC = (255, 164, 84)
skyC = (122, 204, 246)
grnC = (150, 226, 150)
redC = (255, 116, 104)
yelC = (250, 222, 120)
vioC = (200, 176, 250)
dimC = (156, 176, 168)
panelC = (27, 45, 42)
lineC = (72, 98, 92)
faintC = (42, 64, 60)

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

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

-- いちばん大きい値の番号（同点なら小さい番号）
argMaxV :: U.Vector Double -> Int
argMaxV v = if U.null v then 0 else U.maxIndexBy (\a b -> if a < b then LT else GT) v

-- 配列の i 番目（なければ 0）
ix :: U.Vector Double -> Int -> Double
ix v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

-- 数を書く（小数 d 桁。"-0.00" は "0.00" に。負の印 "−" は、画面では "-" になる）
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

-- ---- 種つきの乱数（mulberry32。同じ種なら毎回同じ列 → 同じ信号・同じ雑音をくり返せる。p5.js 版と同じ列）
-- 状態は 32 ビットの数で、1 回引くごとに決まった数 rngStep だけ進む。だから k 回先の値へ直接とべる
rngStep :: Word32
rngStep = 0x6d2b79f5

seedOf :: Int -> Word32                       -- 種 s → はじめの状態（0 なら 1）
seedOf s = let w = fromIntegral s in if w == 0 then 1 else w

uniAt :: Word32 -> Int -> Double              -- 状態 s から k 番目（0 から数える）の 0〜1 の一様乱数
uniAt s k =
  let a = s + rngStep * fromIntegral (k + 1)
      t1 = (a `xor` (a `shiftR` 15)) * (a .|. 1)
      t2 = t1 `xor` (t1 + (t1 `xor` (t1 `shiftR` 7)) * (t1 .|. 61))
  in fromIntegral (t2 `xor` (t2 `shiftR` 14)) / 4294967296

-- 状態 s から k 番目の標準正規乱数（ボックス–ミュラー法。1 つに一様乱数を 2 つ使う）
gaussAt :: Word32 -> Int -> Double
gaussAt s k = sqrt (-2 * log (1 - uniAt s (2 * k))) * cos (2 * pi * uniAt s (2 * k + 1))

-- 乱数を順に引く計算（p5.js 版で rnd() を呼ぶ順をそのまま書ける）
newtype R a = R { runR :: Word32 -> (a, Word32) }

instance Functor R where
  fmap f (R g) = R (\s -> case g s of (a, !s') -> (f a, s'))

instance Applicative R where
  pure a = R (\s -> (a, s))
  R f <*> R g = R (\s -> case f s of (h, !s1) -> case g s1 of (a, !s2) -> (h a, s2))

instance Monad R where
  R g >>= k = R (\s -> case g s of (a, !s1) -> runR (k a) s1)

withSeed :: Int -> R a -> a                   -- 種 s から始めて結果だけ
withSeed s m = fst (runR m (seedOf s))

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\s -> (uniAt s 0, s + rngStep))

randn :: R Double                             -- 標準正規乱数
randn = R (\s -> (gaussAt s 0, s + 2 * rngStep))

-- ---- 躍度最小の軌道：0 → 1 へ、時間 s = t/T（0〜1）で。両端で速度も加速度も 0
mjPos, mjVel, mjAcc, mjJerk :: Double -> Double
mjPos s0 = let s = clampv s0 0 1 in s * s * s * (10 - 15 * s + 6 * s * s)
mjVel s0 = let s = clampv s0 0 1 in 30 * s * s * (1 - s) * (1 - s)                     -- s での微分（平均が 1、最大 1.875）
mjAcc s0 = let s = clampv s0 0 1 in 60 * s * (1 - s) * (1 - 2 * s)
mjJerk s0 = let s = clampv s0 0 1 in 60 * (1 - 6 * s + 6 * s * s)

-- ---- 数の列を 1e-6 に丸めて作る整数のハッシュ（FNV-1a 32 ビット。同じ種 → 同じ値、を確かめる）
valHash :: U.Vector Double -> Word32
valHash = U.foldl' byte4 0x811c9dc5
  where byte4 h v = let q = fromIntegral (fromIntegral (jsRound (v * 1e6)) :: Int32) :: Word32
                    in foldl' (\g k -> (g `xor` ((q `shiftR` (8 * k)) .&. 255)) * 16777619) h [0 .. 3]

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

graph :: Float -> Float -> Float -> Float -> Double -> Double -> Double -> Double -> G
graph x y w h x0 x1 y0 y1 = G x y w h x0 x1 y0 y1

unitPos :: Double -> Double -> Double -> Float
unitPos v a b = d2f (clampv ((v - a) / (b - a)) 0 1)   -- 枠からはみ出さない

gX, gY :: G -> Double -> Float
gX g v = gx g + unitPos v (gx0 g) (gx1 g) * gw g
gY g v = gy g + gh g - unitPos v (gy0 g) (gy1 g) * gh g

-- 枠・目もりの線・数字・軸の名前（単位つき）
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures [plotPanel g xt yt, plotNames g xl yl xt yt]

plotPanel :: G -> [Double] -> [Double] -> Picture
plotPanel g xt yt = Pictures
  [ Color (col panelC) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Pictures [ vLine g (col faintC) 1 v | v <- xt ]
  , Pictures [ hLine g (col faintC) 1 v | v <- yt ]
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
               | w <= 2.3 = [(-0.5, -0.5), (0.5, -0.5), (0.5, 0.5), (-0.5, 0.5)]
               | otherwise = [(0, 0), (-0.8, -0.8), (0.8, -0.8), (0.8, 0.8), (-0.8, 0.8)]

-- (横の値, たての値) の列を折れ線に。横が枠の外の点は描かない
curveXY :: G -> Color -> Float -> [(Double, Double)] -> Picture
curveXY g c sw ps = Color c (polyline sw [ (gX g x, gY g y) | (x, y) <- ps, isFin y, x >= gx0 g, x <= gx1 g ])

-- 関数 fn(x) を n 点で描く（NaN のところは描かない）
fnCurve :: G -> Color -> Float -> Int -> (Double -> Double) -> Picture
fnCurve g c sw n fn = curveXY g c sw [ (x, fn x) | i <- [0 .. n], let x = gx0 g + (gx1 g - gx0 g) * i2d i / i2d n ]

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
asciiText = concatMap (\c -> case c of { '∞' -> "inf"; '−' -> "-"; 'µ' -> "u"; _ -> [c] })

-- 左下が (x, y) の文字（y は文字の下の線）。中央揃えと右揃え
say, sayC, sayR :: String -> Float -> Float -> Float -> Color -> Picture
say s x y size c = Translate x y (Scale 1 (-1) (label 0 0 size c (asciiText s)))
sayC s x y size c = say s (x - textW s size / 2) y size c
sayR s x y size c = say s (x - textW s size) y size c

textW :: String -> Float -> Float             -- 文字の幅（だいたい）
textW s size = i2f (length (asciiText s)) * size * 0.72

note :: String -> Float -> Float -> RGB -> Picture          -- 説明の文字（大きさ 14）
note s x y c = say s x y 14 (col c)

notes :: Float -> Float -> Float -> RGB -> [String] -> Picture -- 何行かの説明（行の間隔 lead）
notes x y lead c ls = Pictures [ note s x (y + lead * i2f i) c | (i, s) <- zip [0 ..] ls ]

-- 左上の見出しと操作の説明（操作は 4 つの空白で区切って書く。幅に合わせて、その切れ目で折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [say t 30 36 20 (col inkC), notes 30 60 18 dimC (wrapText (envW env - 60) s)]

wrapText :: Float -> String -> [String]
wrapText w = go "" . items
  where
    items s = case breakGap s of
      (a, "") -> [a]
      (a, b) -> a : items (dropWhile (== ' ') b)
    breakGap s = if null s || take 4 s == "    " then ("", s) else let (a, b) = breakGap (drop 1 s) in (take 1 s ++ a, b)
    go cur [] = [cur | not (null cur)]
    go cur (it : its)
      | null cur = go it its
      | textW (cur ++ "    " ++ it) 14 <= w = go (cur ++ "    " ++ it) its
      | otherwise = cur : go it its

circleAt :: Float -> Float -> Float -> Picture -- 中心 (x, y)、直径 d の円
circleAt x y d = Translate x y (disc (max 0 d / 2))

ringAt :: Float -> Float -> Float -> Float -> Picture   -- 直径 d、太さ wt の輪
ringAt x y d wt = Translate x y (ring (max 0 d / 2) wt)

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Pictures [Color (col panelC) (rectTL x y w h), Color (col lineC) (frameTL 1 x y w h)]

mousePx :: Env -> (Float, Float)              -- マウスの位置（p5.js の mouseX, mouseY）
mousePx env = let (mx, my) = envMouse env in (mx + envW env / 2, envH env / 2 - my)

noteC, noteR :: Float -> String -> Float -> Float -> RGB -> Picture   -- 中央揃え・右揃えの文字（大きさ sz）
noteC sz s x y c = sayC s x y sz (col c)
noteR sz s x y c = sayR s x y sz (col c)

toyNote :: Env -> Picture                     -- 左下の 1 行
toyNote env = note "a model for learning - not for diagnosis or health decisions" 30 (envH env - 14) dimC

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
drawSelfTest env rs = say (selfTestLine rs) (envW env - 210) (envH env - 14) 14 (col (if all snd rs then grnC else redC))
