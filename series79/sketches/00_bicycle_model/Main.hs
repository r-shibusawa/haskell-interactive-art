-- ============================================
-- 79-00 車の動き ─ 自転車モデル：前輪の角度 δ と速さ v から、車の位置と向きがどう変わるかを計算する
-- 左右の 2 輪を 1 輪にまとめると、車は「自転車」と同じ式で動く：dθ/dt = v tan δ / L（L = ホイールベース）
-- ハンドルを切ったまま走ると円を描き、その半径は R = L / tan δ。前輪の角度には限りがあるので、車はその場では回れない
-- （左右の車輪の速さの差で回る差動二輪ロボットはシリーズ 21 の 04。あちらはその場で回れる）
-- 操作：← → ハンドル（押している間）/ ↑ アクセル / ↓ ブレーキ・バック / Z ハンドルをまっすぐ / C ハンドルを固定して円 / 1 2 3 ホイールベース / スペース 止めて真ん中へ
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

steerSpeed, accel, brake, dt0 :: Double
steerSpeed = 0.8                              -- ★ ← → を押したときにハンドルが回る速さ（rad/s）
accel = 3                                     -- ★ アクセルの強さ（m/s²）
brake = 6                                     -- ★ ブレーキの強さ（m/s²）
dt0 = 1 / 60                                  -- 1 コマの時間（s）

wbList :: [Double]
wbList = [1.8, 2.7, 4.0]                      -- ★ 1 2 3 で選ぶホイールベース（小さい車・ふつうの車・長い車、m）

data World = World
  { wEgo            :: !Veh
  , wTrailR, wTrailF :: [(Double, Double)]   -- 後ろの車軸と前の車軸の軌跡
  , wDlCmd          :: !Double               -- ハンドルの指令
  , wWb             :: !Int                  -- ホイールベースの番号
  , wTest           :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "79-00 Bicycle model" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \env _ w -> pure (step env w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = startCircle (World (vehNew 0 0 0 0 wbase) [] [] 0 1 [])

resetCar :: World -> World
resetCar w = w { wEgo = vehNew 0 (-8) (pi / 2) 0 (at' wbList (wWb w) wbase), wTrailR = [], wTrailF = [], wDlCmd = 0 }

startCircle :: World -> World
startCircle w = let w1 = resetCar w in w1 { wEgo = (wEgo w1) { cV = 6 }, wDlCmd = 0.35 }

-- 画面の中の地面の置き場所（1 m = 12 ピクセル）
vw0Of :: Env -> VW
vw0Of env = VW (i2d (jsRound ((realToFrac (envW env) - 470) / 2)) + 20) (i2d (jsRound (realToFrac (envH env) / 2)) + 40) 12

step :: Env -> World -> World
step env w =
  let vw = vw0Of env
      dl1 = wDlCmd w + (if isDown env (SpecialKey KeyLeft) then steerSpeed * dt0 else 0)
      dl2 = clampv (dl1 - (if isDown env (SpecialKey KeyRight) then steerSpeed * dt0 else 0)) (negate dmax) dmax
      e0 = wEgo w
      acc | isDown env (SpecialKey KeyUp) = accel                  -- 何も押さなければ速さはそのまま（クルーズ）
          | isDown env (SpecialKey KeyDown) = if cV e0 > 0.05 then negate brake else negate accel
          | otherwise = 0
      e1 = vehStepV dl2 acc dt0 (-4) 14 e0
      hw = (vcx vw - 30) / vsc vw                                      -- 画面の外に出たら反対側から
      hh = (realToFrac (envH env) / 2 - 52) / vsc vw
      out = abs (cX e1) > hw || abs (cY e1) > hh
      e2 = if out then e1 { cX = if abs (cX e1) > hw then negate (signum' (cX e1)) * (hw - 0.5) else cX e1
                          , cY = if abs (cY e1) > hh then negate (signum' (cY e1)) * (hh - 0.5) else cY e1 } else e1
      (tr0, tf0) = if out then ([], []) else (wTrailR w, wTrailF w)
      (tr1, tf1) = if abs (cV e2) > 0.01 && envFrame env `mod` 2 == 0
                     then (pushCap 900 (cX e2, cY e2) tr0, pushCap 900 (frontOf e2) tf0) else (tr0, tf0)
  in w { wEgo = e2, wDlCmd = dl2, wTrailR = tr1, wTrailF = tf1 }

-- 点の列に円を当てはめる（x² + y² + D x + E y + F = 0 の最小二乗）→ (中心 x, 中心 y, 半径)
circleFit :: [(Double, Double)] -> Maybe (Double, Double, Double)
circleFit pts =
  let rows = [ ([x, y, 1], negate (x * x + y * y)) | (x, y) <- pts ]
      a = [ [ foldl' (\s (r, _) -> s + at' r i 0 * at' r j 0) 0 rows | j <- [0 .. 2] ] | i <- [0 .. 2 :: Int] ]
      b = [ foldl' (\s (r, z) -> s + at' r i 0 * z) 0 rows | i <- [0 .. 2] ]
  in case mSolve a b of
       Nothing -> Nothing
       Just s -> let cx = negate (at' s 0 0) / 2
                     cy = negate (at' s 1 0) / 2
                     r2 = cx * cx + cy * cy - at' s 2 0
                 in if r2 > 0 then Just (cx, cy, sqrt r2) else Nothing

draw :: Env -> World -> Picture
draw env w = view env
  [ drawGround env vw
  , wPath vw (wTrailR w) laney 2 200
  , wPath vw (wTrailF w) headc 1.5 150
  , if abs rs < 200 then
      let ix = cX e - sin (cTh e) * rs
          iy = cY e + cos (cTh e) * rs
      in Pictures
           [ Color (colA 90 laney) (dashCircle (wX vw ix) (wY vw iy) (f2 (2 * abs rs * vsc vw)) 1 6 6)
           , Color (colA 90 headc) (dashCircle (wX vw ix) (wY vw iy) (f2 (2 * hypot (fx - ix) (fy - iy) * vsc vw)) 1 6 6)
           , Color (colA 160 ink) (Pictures [Line [(wX vw (cX e), wY vw (cY e)), (wX vw ix, wY vw iy)], Line [(wX vw fx, wY vw fy), (wX vw ix, wY vw iy)]])
           , Color (col tailr) (circleAt (wX vw ix) (wY vw iy) 9)
           , note "center of turn" (wX vw ix + 8) (wY vw iy - 6) tailr 14 ]
    else Blank
  , drawVeh vw e (200, 206, 216) False
  , Color (col laney) (circleAt (wX vw (cX e)) (wY vw (cY e)) 6)
  , Color (col headc) (circleAt (wX vw fx) (wY vw fy) 6)
  , hudTitle env "Bicycle model: position and heading from wheel angle and speed"
      ("<- -> steer   ^ accelerate   v brake / reverse   Z straight   C hold the wheel and circle   1 2 3 wheelbase ("
       ++ intercalate' " / " (map (\l -> fmtN l 1) wbList) ++ " m)   Space stop and go to the middle")
  , drawPanel0 env w rs
  , drawSelfTest env (wTest w) ]
  where
    vw = vw0Of env
    e = wEgo w
    rs = if abs (cDl e) > 1e-4 then cL e / tan (cDl e) else 1 / 0
    (fx, fy) = frontOf e

intercalate' :: String -> [String] -> String
intercalate' sep xs = foldr1' (\a b -> a ++ sep ++ b) xs
  where foldr1' f ys = if null ys then "" else foldr1 f ys

-- 5 m ごとの薄い方眼
drawGround :: Env -> VW -> Picture
drawGround env vw =
  let wd = envW env
      ht = envH env
  in Pictures
       [ Color (col groundc) (rectTL 0 0 wd ht)
       , Color (makeColorI 44 48 54 255) (Pictures ([ Line [(wX vw x, 90), (wX vw x, ht)] | k <- [-12 .. 12 :: Int], let x = 5 * i2d k ]
                                               ++ [ Line [(0, wY vw y), (wd - 460, wY vw y)] | k <- [-12 .. 12 :: Int], let y = 5 * i2d k ]))
       , Color (col bgc) (Pictures [rectTL (wd - 460) 0 460 ht, rectTL 0 0 wd 88]) ]

drawPanel0 :: Env -> World -> Double -> Picture
drawPanel0 env w rs = Pictures
  [ panelBox x y 420 (envH env - 150)
  , note "Bicycle model (origin: middle of rear axle)" (x + 16) (y + 28) ink 15
  , Pictures [ note s (x + 30) (y + 58 + i2f i * 24) laney 16 | (i, s) <- zip [0 :: Int ..] ["dx/dt = v cos theta", "dy/dt = v sin theta", "dtheta/dt = v tan delta / L"] ]
  , note "Wheel held -> dtheta/dt constant -> circle" (x + 16) (y + 140) dimc 14
  , note "Radius R = L / tan delta (rear-axle circle)" (x + 16) (y + 160) dimc 14
  , Pictures [ Pictures [note a (x + 16) (y + 200 + i2f i * 26) dimc 14, note b (x + 200) (y + 200 + i2f i * 26) (if i >= 5 then laney else ink) 15]
             | (i, (a, b)) <- zip [0 :: Int ..] rows ]
  , note ("Smallest radius (delta = " ++ fmtN (toDeg dmax) 0 ++ " deg): " ++ fmtN rmin 2 ++ " m") (x + 16) (y + 400) orng 15
  , note "Limited wheel angle: no turning on the spot" (x + 16) (y + 424) dimc 14
  , note "So parking needs back-and-forth moves (14)" (x + 16) (y + 444) dimc 14
  , plotAxes g "delta (rad)" "radius R (m) for each wheelbase" [0, 0.3, 0.6] [0, 15, 30]
  , Pictures [ Color (col c) (polyline (if k == wWb w then 3 else 1.5) [ (gX g d, gY g (l / tan d)) | d <- dsteps, l / tan d <= 30 ])
             | (k, l, c) <- zip3 [0 ..] wbList [dimc, laney, headc] ]
  , if abs (cDl e) > 0.05 then Color (col tailr) (circleAt (gX g (abs (cDl e))) (gY g (abs rs)) 8) else Blank
  , legend 40 (envH env - 46) [(laney, "trail of the rear axle (inside)"), (headc, "trail of the front axle (goes outside)")] ]
  where
    e = wEgo w
    x = envW env - 440
    y = 104
    tr = wTrailR w
    fit = if length tr >= 40 && abs (cDl e) > 0.02 then circleFit (drop (length tr - 40) tr) else Nothing
    rows = [ ("wheelbase L", fmtN (cL e) 1 ++ " m"), ("wheel angle", fmtN (toDeg (cDl e)) 1 ++ " deg")
           , ("speed v", fmtN (cV e) 1 ++ " m/s (" ++ fmtN (cV e * 3.6) 0 ++ " km/h)")
           , ("heading", fmtN (toDeg (cTh e)) 0 ++ " deg"), ("turn rate", fmtN (toDeg (cV e * tan (cDl e) / cL e)) 1 ++ " deg/s")
           , ("R (formula)", if isFin rs then fmtN (abs rs) 2 ++ " m" else "inf (straight)")
           , ("R (from trail)", maybe "- (hold the angle)" (\(_, _, r) -> fmtN r 2 ++ " m") fit) ]
    rmin = turnRadius (cL e) dmax
    g = G (x + 40) (y + 486) 340 110 0 dmax 0 30
    dsteps = takeWhile (<= dmax + 1e-9) (iterate (+ 0.01) 0.05)

event :: Env -> Event -> World -> IO World
event _ ev w = case ev of
  EventKey (SpecialKey KeySpace) Down _ _ -> pure (resetCar w)
  EventKey (Char c) Down _ _
    | c == 'z' || c == 'Z' -> pure w { wDlCmd = 0 }
    | c == 'c' || c == 'C' -> pure w { wDlCmd = 0.35, wEgo = (wEgo w) { cV = 6 } }     -- ★ 円の角度と速さ
    | c `elem` "123" -> let v = cV (wEgo w)
                            w1 = resetCar w { wWb = fromEnum c - fromEnum '1' }
                        in pure w1 { wEgo = (wEgo w1) { cV = v } }
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. C で円を描かせて、「R (formula)」と「R (from trail)」をくらべよう。1 2 3 でホイールベースを変えると？
-- 2. ハンドルをいっぱいに切って（← を押し続ける）、いちばん小さい円を描こう。その場で向きを変えられる？
-- 3. ↓ でバックしながらハンドルを切ると、車の向きはどちらに回る？ 式の v がマイナスになると dθ/dt は？
-- 4. 黄（後ろの車軸）と水色（前の車軸）の軌跡、カーブで内側を通るのはどっち？（大きな車が曲がるときの「内輪差」）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let dl = 0.3
      v = 5
      l = wbase
      r = l / tan dl
      c0 = (vehNew 0 0 0 v l) { cDl = dl }
      tt = 2 * pi * r / v
      n = jsRound (tt / 0.01)
      run (c, pts, worst) _ = let c' = vehStep dl 0 (tt / i2d n) c
                              in (c', (cX c', cY c') : pts, maxN worst (abs (hypot (cX c') (cY c' - r) - r)))
      (c1, ptsR, worst1) = foldl' run (c0, [], 0) [1 .. n]
      fit = circleFit (reverse ptsR)
      c2 = foldl' (\c _ -> vehStep dl 0 (1 / 60) c) c0 [1 .. 120 :: Int]
      c3 = foldl' (\c _ -> vehStep 0 0 (1 / 60) c) (vehNew 0 0 0 v l) [1 .. 60 :: Int]
      c4 = vehStep dmax 0 (1 / 60) (vehNew 0 0 0 0 l)
  in [ ("ハンドル一定で一周：どの点も中心 (0, L/tan δ) から半径 R = L / tan δ（誤差 < 1e-6 m）", worst1 < 1e-6)
     , ("一周すると、ほぼ出発点に戻る（< 1 mm）", hypot (cX c1) (cY c1) < 1e-3)
     , ("軌跡に当てはめた円の半径 = L / tan δ（相対誤差 < 1e-6）", maybe False (\(_, _, fr) -> abs (fr - r) / r < 1e-6) fit)
     , ("2 秒後の向き = v t tan δ / L（式どおり）", near (cTh c2) (wrapAng (v * 2 * tan dl / l)) 1e-9)
     , ("δ = 0 ならまっすぐ：1 秒で x = v、y = 0", near (cX c3) v 1e-9 && near (cY c3) 0 1e-12)
     , ("ハンドルを切る速さの上限：1 コマで ≤ DRATE × dt", abs (cDl c4) <= drate / 60 + 1e-12)
     , ("いちばん小さい半径 > 0（その場では回れない）", turnRadius l dmax > l * 0.9) ]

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
