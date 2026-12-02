-- ============================================
-- 73-12 モータのくせを入れる ─ 命令した速さは、すぐには出ない（遅れ）・上限がある（最大速度）・ギアにすき間がある（バックラッシュ）・センサも遅れる
--   関節の角度を P 制御（モータの速さ = K × (目標 − 角度)）で目標へ。K をシミュレータの中で総当たりして決める
--   くせのない理想のモータで決めると K は最大 → 「現実」ではガタガタふるえる。くせを入れたモデルで決めると、ほどよい K になって落ち着く
--   「現実」= くせの本当の値を持つ別のシミュレーション（本物のモータではない）
-- 操作：B L V D 調整に使うモデルのくせ（バックラッシュ・遅れ・最大速度・センサの遅れ）/ ← → 手で決める K / H 隠れた値 / R 別の「現実」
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

actDt :: Double
actDt = 0.005                                 -- ★ 制御の刻み（200 回/秒）

actN :: Int
actN = 600                                    -- ★ ためす長さ（3 秒）

kList :: [Double]
kList = [1, 2, 4, 8, 15, 30, 60, 120, 190]    -- ★ ためすゲイン K（K·dt < 1 の範囲）

-- モータのくせ：遅れの時定数 [秒]、最大速度 [rad/s]、すき間 [rad]、センサの遅れ [ステップ]
data M = M { mTau, mVmax, mB :: !Double, mD :: !Int }

quirk, ideal :: M
quirk = M 0.03 3 0.04 2                       -- ★ 調整に使うモデルのくせ
ideal = M 0 1e9 0 0

-- モータの状態：x（モータの角度）, y（関節の角度）, vm（モータの速さ）
data S = S { sX, sY, sVm :: !Double }

-- 走らせた結果：誤差の面積、向きが変わった回数、点数 J、関節の角度の列
data Run = Run { rIae :: !Double, rRev :: !Int, rJ :: !Double, rYs :: U.Vector Double }

data Tune = Tune { tK :: !Double, tScores :: [Double] }

data World = World
  { wUse     :: [Bool]
  , wHidden  :: M
  , wShowHid :: !Bool
  , wKHand   :: !Double
  , wBest    :: (Tune, Tune)
  , wRuns    :: [Run]
  , wAnimN   :: !Int
  , wSeed    :: !Int
  , wTest    :: [(String, Bool)] }

world0 :: World
world0 = newReal 73 (World [True, True, True, True] ideal False 30 (Tune 0 [], Tune 0 []) [] 0 73 [])

main :: IO ()
main = runSketch (sketch "73-12 Actuator model" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \_ _ w -> pure w { wAnimN = (wAnimN w + 2) `mod` actN }
  , skDraw  = draw
  , skEvent = event }

newReal :: Int -> World -> World
newReal sd w =
  let h = withSeed sd $ do
        tau <- rndRange 0.03 0.05
        vm <- rndRange 2.4 3.2
        b <- rndRange 0.04 0.07
        d <- rndRange 2 4
        pure (M tau vm b (jsRound d))
  in retune w { wSeed = sd, wHidden = h }

stepTarget :: Int -> Double                   -- ★ 目標の角度 [rad]：0 → 1 → 0.3
stepTarget n = let t = i2d n * actDt in if t < 0.2 then 0 else if t < 1.6 then 1 else 0.3

modelNow :: [Bool] -> M
modelNow u = let on i = at' u i False
             in M (if on 1 then mTau quirk else 0) (if on 2 then mVmax quirk else 1e9) (if on 0 then mB quirk else 0) (if on 3 then mD quirk else 0)

-- ★ モータとギアの 1 ステップ
motorStep :: S -> Double -> M -> S
motorStep s u m =
  let vm0 = if mTau m > 0 then sVm s + (u - sVm s) * min 1 (actDt / mTau m) else u   -- 1 次遅れ
      vm1 = clampv vm0 (negate (mVmax m)) (mVmax m)                                 -- 最大速度
      x1 = sX s + vm1 * actDt
      y1 = clampv (sY s) (x1 - mB m / 2) (x1 + mB m / 2)                            -- バックラッシュ：すき間の中では関節は動かない
  in S x1 y1 vm1

-- P 制御で actN ステップ。点数 J = 誤差の面積 + 0.01 × モータの向きが変わった回数
runMotor :: M -> Double -> (Int -> Double) -> Bool -> Run
runMotor m k tgt keep = go 0 (S 0 0 0) [] 0 0 0 []
  where
    go :: Int -> S -> [Double] -> Double -> Int -> Double -> [Double] -> Run
    go !n !s hist !iae !rev !prev ys
      | n >= actN = Run iae rev (iae + 0.01 * i2d rev) (if keep then U.fromList (reverse ys) else U.empty)
      | otherwise =
          let hist' = take 16 (sY s : hist)
              ym = if n >= mD m then at' hist' (mD m) 0 else 0                       -- センサは d ステップ前の角度
              s' = motorStep s (k * (tgt n - ym)) m
              sg = jsSign (sVm s')
              rev' = if sg /= 0 && prev /= 0 && sg /= prev then rev + 1 else rev
              prev' = if sg /= 0 then sg else prev
          in go (n + 1) s' hist' (iae + abs (tgt n - sY s') * actDt) rev' prev' (if keep then sY s' : ys else ys)

tuneK :: M -> Tune
tuneK m = let sc = [ rJ (runMotor m k stepTarget False) | k <- kList ]
              bi = foldl' (\b i -> if at' sc i 0 < at' sc b 0 then i else b) 0 [1 .. length sc - 1]
          in Tune (at' kList bi 0) sc

retune :: World -> World
retune w = let a = tuneK ideal
               b = tuneK (modelNow (wUse w))
               h = wHidden w
           in w { wBest = (a, b), wRuns = [runMotor h (tK a) stepTarget True, runMotor h (tK b) stepTarget True, runMotor h (wKHand w) stepTarget True], wAnimN = 0 }

draw :: Env -> World -> Picture
draw env w = view env
  ([ blueprint env
   , hudTitle env "Actuator model: know the delay, speed limit and gear backlash before tuning"
       "B L V D quirks in the tuning model   Left/Right hand-picked K   H hidden values   R another \"reality\"" ]
   -- ---- 左上：モータとギア
   ++ [ Pictures [ Color (col linec) (ringAt (cx + ox) cy (2 * rr) 2)
                 , Color (col c) (lineW 5 (cx + ox, cy) (cx + ox + rr * cos (negate (f2 ang)), cy + rr * sin (negate (f2 ang))))
                 , Color (col mint) (lineW 2 (cx + ox, cy) (cx + ox + (rr + 14) * cos (negate ta), cy + (rr + 14) * sin (negate ta)))
                 , note lab (cx + ox - 60) (cy + rr + 30) c 14 ]
      | (ang, c, lab, ox) <- [ (ysAt r an, yel, "Joint (K = " ++ jsNum (tK bm) ++ ")", 0), (ysAt r0 an, coral, "Joint (K = " ++ jsNum (tK bi) ++ ")", 220) ] ]
   ++
   [ note "Green = target angle" (cx - 60) (cy + rr + 52) mint 14
   -- ---- グラフ：「現実」での動き
   , plotAxes g "time [s]" "joint angle in \"reality\" [rad]" [0, 1, 2, 3] [0, 0.5, 1]
   , drawCurveX g ts (map stepTarget [0 .. actN - 1]) mint 1
   , drawCurveX g ts (U.toList (rYs r0)) coral 1.5
   , drawCurveX g ts (U.toList (rYs r2)) sky 1
   , drawCurveX g ts (U.toList (rYs r)) yel 2.5
   , Color (col ink) (Line [(gX g (i2d an * actDt), gy g), (gX g (i2d an * actDt), gy g + gh g)])
   , legend (gx g + 10) (gy g + gh g + 50)
       [ (coral, "K tuned with an ideal motor = " ++ jsNum (tK bi) ++ " (direction changes " ++ show (rRev r0) ++ ")")
       , (yel, "K tuned with quirks = " ++ jsNum (tK bm) ++ " (" ++ show (rRev r) ++ ")")
       , (sky, "Hand-picked K = " ++ jsNum (wKHand w) ++ " (Left/Right, " ++ show (rRev r2) ++ ")") ]
   -- ---- 右：K ごとの点数
   , panelBox rx 100 430 520
   , note "Score J for each K (smaller is better)" (rx + 16) (by - 4) ink 14 ]
   ++ [ let y = by + 14 + i2f i * 34
        in Pictures [ note ("K " ++ jsNum k) (rx + 16) (y + 18) dimc 14
                    , Color (col (if k == tK bi then coral else (120, 70, 64))) (rectTL bx y (f2 (at' (tScores bi) i 0 / mxJ) * bw) 12)
                    , Color (col (if k == tK bm then yel else (130, 110, 50))) (rectTL bx (y + 14) (f2 (at' (tScores bm) i 0 / mxJ) * bw) 12) ]
      | (i, k) <- zip [0 :: Int ..] kList ]
   ++
   [ note "Red = ideal motor, yellow = model with quirks" (rx + 16) (by + 340) dimc 14
   , note "Quirks in the tuning model ([x] = on)" (rx + 16) (by + 372) ink 14 ]
   ++ [ note ((if on then "[x] " else "[ ] ") ++ q) (rx + 16 + i2f (i `mod` 2) * 200) (by + 398 + i2f (i `div` 2) * 22) (if on then yel else dimc) 14
      | (i, q, on) <- zip3 [0 :: Int ..] qn (wUse w) ]
   ++
   [ if wShowHid w
       then note ("\"Reality\": gap " ++ fmtN (mB h) 3 ++ ", delay " ++ fmtN (mTau h * 1000) 0 ++ " ms, max " ++ fmtN (mVmax h) 2 ++ ", sensor " ++ show (mD h * 5) ++ " ms") (rx + 16) (by + 460) orng 14
       else note "H shows the hidden \"reality\" values" (rx + 16) (by + 460) dimc 14
   , drawSelfTest env (wTest w) ])
  where
    (bi, bm) = wBest w
    emptyRun = Run 0 0 0 U.empty
    r0 = at' (wRuns w) 0 emptyRun
    r = at' (wRuns w) 1 emptyRun
    r2 = at' (wRuns w) 2 emptyRun
    an = wAnimN w
    ysAt q i = if i < U.length (rYs q) then rYs q U.! i else 0
    ta = f2 (stepTarget an)
    cx = 150
    cy = 230
    rr = 70
    g = G 70 400 (envW env - 560) 230 0 3 (-0.2) 1.3
    ts = [ i2d i * actDt | i <- [0 .. actN - 1] ]
    rx = envW env - 450
    bx = rx + 90
    by = 130
    bw = 300
    mxJ = maxOr 1 (tScores bi ++ tScores bm)
    h = wHidden w
    qn = [ "B gap " ++ jsNum (mB quirk) ++ " rad", "L delay " ++ jsNum (mTau quirk * 1000) ++ " ms", "V max " ++ jsNum (mVmax quirk) ++ " rad/s", "D sensor delay " ++ show (mD quirk * 5) ++ " ms" ]

event :: Env -> Event -> World -> IO World
event _ ev w = pure $ case ev of
  EventKey (SpecialKey KeyRight) Down _ _ -> hand 1
  EventKey (SpecialKey KeyLeft) Down _ _ -> hand (-1)
  EventKey (Char c) Down _ _
    | Just k <- lookup c (zip "bBlLvVdD" [0, 0, 1, 1, 2, 2, 3, 3]) -> retune w { wUse = modifyAt k not (wUse w) }
    | c `elem` "hH" -> w { wShowHid = not (wShowHid w) }
    | c `elem` "rR" -> newReal (wSeed w + 1) w
  _ -> w
  where
    hand d = let i = length (takeWhile (/= wKHand w) kList)
                 i' = if i >= length kList then -1 else i
             in retune w { wKHand = at' kList (max 0 (min (length kList - 1) (i' + d))) 30 }

-- ---------- やってみよう ----------
-- 1. B L V D を全部オフにすると（理想のモータ）、黄と赤は同じ K になる。「現実」ではどうなる？
-- 2. くせを 1 つだけオンにして、どのくせがいちばん効くか調べよう
-- 3. ← → で K を手で変えて、ふるえ始める K をさがそう
-- 4. 本物のロボットでモータを強くしすぎると、ギアがすり減ったり音が出たりする。点数 J のどこにそれが入っている？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("理想のモータの P 制御 = 式 1 − (1 − K·dt)^n", and [ near (rYs a U.! (n - 1)) (1 - (1 - 40 * actDt) ** i2d n) 1e-12 | n <- [1, 10, 50, 200] ])
  , ("バックラッシュ：すき間（0.05）より小さく戻しても関節は動かない", sY s1 == y0 && near y0 (0.1 - 0.025) 1e-12)
  , ("最大速度をこえない", okV && near (sVm s2) 2 1e-12)
  , ("1 次遅れ：速さ = u (1 − (1 − dt/τ)^n)", near (sVm s3) (2 * (1 - (1 - actDt / 0.05) ** 30)) 1e-12)
  , ("理想のモータで調整すると K は最大、くせを入れると小さい K", tK ti == lastOr 0 kList && tK tm < tK ti)
  , ("「現実」では、理想で決めた K の方がモータの向きが 3 倍以上よく変わる（ふるえる）", rRev (runMotor hid (tK ti) stepTarget False) >= 3 * rRev (runMotor hid (tK tm) stepTarget False)) ]
  where
    a = runMotor ideal 40 (const 1) True
    mB5 = M 0 1e9 0.05 0
    s0 = iterate (\s -> motorStep s 1 mB5) (S 0 0 0) !! 20
    y0 = sY s0
    s1 = iterate (\s -> motorStep s (-1) mB5) s0 !! 6
    (okV, s2) = foldl' (\(ok, s) _ -> let s' = motorStep s 500 (M 0 2 0 0) in (ok && not (sX s' - sX s > 2 * actDt + 1e-12), s')) (True, S 0 0 0) [1 .. 50 :: Int]
    s3 = iterate (\s -> motorStep s 2 (M 0.05 1e9 0 0)) (S 0 0 0) !! 30
    ti = tuneK ideal
    tm = tuneK quirk
    hid = M 0.04 2.6 0.05 3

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
