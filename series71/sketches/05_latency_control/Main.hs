-- ============================================
-- 71-05 遅れは制御の敵 ─ 倒立振子（根元にモータのある棒）を PD 制御で立てる。センサから命令までに「遅れ」を入れる
-- 遅れ 0 ならすっと立つ。遅れを増やすと、古い情報で押すことになり、ゆれが大きくなって倒れる
-- 右のグラフ：遅れごとに 3 秒ずつ試して「最後の 1 秒のゆれ ÷ 最初の 1 秒のゆれ」（1 より大きい = 不安定）。PID の基本はシリーズ 20
-- 操作：↑↓ 遅れ（10 ms ずつ）/ ← → 微分ゲイン Kd / 1 2 3 比例ゲイン Kp / スペース・クリック つつく / A 自動でつつく / R 立て直す
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortBy)
import qualified Data.Sequence as Seq
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

gl :: Double
gl = 9.81 / 0.5                               -- ★ g / 棒の長さ（棒 0.5 m）

damp, uMax :: Double
damp = 0.1                                    -- ★ 根元の摩擦
uMax = 200                                    -- ★ モータの限界（角加速度に直した値）

physDt :: Double
physDt = 0.001                                -- 物理の 1 歩 = 1 ms（4 次のルンゲ–クッタ）

kps :: [Double]
kps = [40, 80, 120]

fallFrames :: Int
fallFrames = 120                              -- 倒れてから立て直すまで（2 秒 = 60 fps で 120 フレーム）

data World = World
  { wKp      :: !Double                       -- ★ 比例ゲイン
  , wKd      :: !Double                       -- ★ 微分ゲイン
  , wDelay   :: !Int                          -- ★ 遅れ（ms）
  , wAuto    :: !Bool
  , wPend    :: [Double]                      -- [θ, ω]
  , wLag     :: Lag [Double]                  -- 遅れの箱（1 ms ごとに 1 つ）
  , wThHist  :: Seq.Seq Double
  , wFallen  :: !Int                          -- 倒れてからのフレーム数（−1 = 立っている）
  , wMapRes  :: [Double]                      -- 遅れ 0, 10, … ms のゆれの比
  , wCrit    :: !Int
  , wFrame   :: !Int
  , wTest    :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "71-05 Latency and control" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \_ _ w -> pure (step w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = resetMap (restart (World 80 10 40 True [0.08, 0] (lagNew 0 []) Seq.empty (-1) [] (-1) 0 []))

restart :: World -> World
restart w = let p = [0.08, 0] in w { wPend = p, wLag = lagNew (wDelay w) p, wThHist = Seq.empty, wFallen = -1 }

resetMap :: World -> World
resetMap w = w { wMapRes = [], wCrit = -1 }

-- ★ θ'' = (g/l) sin θ − c θ' + u
pendDeriv :: Double -> [Double] -> [Double]
pendDeriv u s = case s of
  [th, om] -> [om, gl * sin th - damp * om + u]
  _ -> [0, 0]

-- ★ PD：古い θ と ω を見て押す
pdLaw :: [Double] -> Double -> Double -> Double
pdLaw seen p d = clampv (-p * at' seen 0 0 - d * at' seen 1 0) (-uMax) uMax

-- 1 ms 進める：センサの値は遅れの箱を通ってから制御に届く
pendStep :: ([Double], Lag [Double]) -> Double -> Double -> ([Double], Lag [Double])
pendStep (s, box) p d =
  let (seen, box') = lagPush box s
      u = pdLaw seen p d
  in (rk4 (pendDeriv u) s physDt, box')

-- 遅れ dms で 3 秒ためし、ゆれの比（最後の 1 秒 ÷ 最初の 1 秒）を返す。倒れたら ∞
swayRatio :: Int -> Double -> Double -> Double
swayRatio dms p d = go 0 ([0.05, 0], lagNew dms [0.05, 0]) 0 0
  where
    go :: Int -> ([Double], Lag [Double]) -> Double -> Double -> Double
    go k sb !a1 !a2
      | k >= 3000 = a2 / a1
      | otherwise =
          let sb'@(s, _) = pendStep sb p d
              th = abs (at' s 0 0)
          in if th > 1.2 then 1 / 0
             else go (k + 1) sb' (if k < 1000 then max a1 th else a1) (if k >= 2000 then max a2 th else a2)

step :: World -> World
step w0 =
  let fc = wFrame w0 + 1
      -- 遅れとゆれの比を 1 フレームに 1 つずつ
      w1 = let k = length (wMapRes w0)
           in if k <= 15
                then let r = swayRatio (k * 10) (wKp w0) (wKd w0)
                     in w0 { wMapRes = wMapRes w0 ++ [r], wCrit = if wCrit w0 < 0 && r > 1 then k * 10 else wCrit w0 }
                else w0
      w2 = if wAuto w1 && fc `mod` 180 == 90 then poke w1 else w1   -- 3 秒ごとに自動でつつく
      w3 = if wFallen w2 < 0
             then let (s, box) = iterate (\sb -> pendStep sb (wKp w2) (wKd w2)) (wPend w2, wLag w2) !! 16
                  in forceL s `seq` w2 { wPend = s, wLag = box, wFallen = if abs (at' s 0 0) > 1.2 then 0 else -1 }
             else if wFallen w2 + 1 > fallFrames then restart w2 else w2 { wFallen = wFallen w2 + 1 }
      h = wThHist w3 Seq.|> at' (wPend w3) 0 0
  in w3 { wThHist = if Seq.length h > 300 then Seq.drop 1 h else h, wFrame = fc }

poke :: World -> World
poke w = if wFallen w < 0 then w { wPend = modifyAt 1 (+ 1.2) (wPend w) } else w

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Latency and stability: the same PD control falls over when the sensor is late"
      ("Up/Down delay " ++ show (wDelay w) ++ " ms   Left/Right Kd = " ++ jsNum (wKd w) ++ "   1 2 3 Kp = " ++ jsNum (wKp w) ++ "   Space/Click poke   A auto poke " ++ (if wAuto w then "ON" else "OFF") ++ "   R stand it up")
  -- ---- 倒立振子
  , Color (col linec) (lineW 1 (cx, cy) (cx, cy - bl - 20))
  , Color (col (if fallen then crim else ink)) (lineW 10 (cx, cy) tip)
  , Color (col orng) (uncurry circleAt tip 30), Color (col steel) (rectTL (cx - 40) cy 80 30)
  , Color (colA 160 steel) (dashed 3 (cx, cy) (cx + sin seenTh * bl, cy - cos seenTh * bl))
  , note ("solid = the bar now, dashed = the bar") (cx - 150) (cy + 60) dimc 14
  , note ("the controller sees (" ++ show (wDelay w) ++ " ms ago)") (cx - 150) (cy + 80) dimc 14
  , note (if fallen then "Fell! (stands up again in 2 s)" else "theta = " ++ fmtN th 3 ++ " rad") (cx - 150) (cy + 108) (if fallen then crim else ink) 16
  -- ---- θ の時間変化
  , plotAxes g "time (last 5 s)" "bar angle theta (rad)" [] [-0.4, 0, 0.4]
  , Color (col linec) (lineW 1 (gx g, gY g 0) (gx g + gw g, gY g 0))
  , drawCurve g (foldr (:) [] (wThHist w)) orng 2
  -- ---- 遅れとゆれの比
  , plotAxes g2 "delay (ms)" "sway ratio (log, 10^k): above 1 = sway grows = unstable" [0, 30, 60, 90, 120, 150] [-4, -2, 0, 2]
  , Color (colA 120 crim) (lineW 1 (gx g2, gY g2 0) (gx g2 + gw g2, gY g2 0))
  , Pictures [ let fin = isFin v
                   y = if fin then gY g2 (logBase 10 (max v 1e-4)) else gy g2
                   x = gX g2 (i2d (i * 10))
               in Pictures [ Color (col (if fin && v < 1 then teal else crim)) (circleAt x y (if i * 10 == wDelay w then 16 else 9))
                           , if fin || i /= firstFall then Blank else say "falls (top row)" (min (x - 6) (gx g2 + gw g2 - 150)) (gy g2 + 26) 14 (col crim) ]
             | (i, v) <- zip [0 :: Int ..] (wMapRes w) ]   -- 倒れる所はいちばん上に（文字は最初の 1 つだけ）
  , note (if wCrit w > 0 then "Kp = " ++ jsNum (wKp w) ++ ", Kd = " ++ jsNum (wKd w) ++ ": unstable once the delay passes about " ++ show (wCrit w - 10) ++ "-" ++ show (wCrit w) ++ " ms"
          else if length (wMapRes w) > 15 then "With these gains it stays stable up to 150 ms" else "computing...") px (gy g2 + gh g2 + 56) ink 15
  , drawSelfTest env (wTest w) ]
  where
    fallen = wFallen w >= 0
    firstFall = headOr (-1) [ i | (i, v) <- zip [0 :: Int ..] (wMapRes w), not (isFin v) ]
    th = at' (wPend w) 0 0
    cx = envW env * 0.2
    cy = envH env * 0.62
    bl = min 260 (envH env * 0.4)
    tip = (cx + sin (f2 th) * bl, cy - cos (f2 th) * bl)
    seenTh = f2 (at' (Seq.index (lagBuf (wLag w)) (lagK (wLag w) `mod` Seq.length (lagBuf (wLag w)))) 0 0)   -- 次に制御へ届く（古い）値
    px = envW env * 0.42
    pw = envW env - px - 40
    g = G px 110 pw (envH env * 0.28) 0 300 (-0.4) 0.4
    g2 = G px (gy g + gh g + 80) pw (envH env * 0.28) 0 150 (-4) 2

-- 点線（6 px 描いて 6 px あける）
dashed :: Float -> (Float, Float) -> (Float, Float) -> Picture
dashed sw (x1, y1) (x2, y2) =
  let l = hyp (x2 - x1) (y2 - y1)
      n = floor (l / 12) :: Int
      pt t = (x1 + (x2 - x1) * t, y1 + (y2 - y1) * t)
  in if l <= 0 then Blank
     else Pictures [ lineW sw (pt (i2f k * 12 / l)) (pt (min 1 ((i2f k * 12 + 6) / l))) | k <- [0 .. n] ]

event :: Env -> Event -> World -> IO World
event _ ev w = pure $ case ev of
  EventKey (MouseButton LeftButton) Down _ _ -> poke w
  EventKey (SpecialKey KeyUp) Down _ _ -> restart w { wDelay = min 150 (wDelay w + 10) }
  EventKey (SpecialKey KeyDown) Down _ _ -> restart w { wDelay = max 0 (wDelay w - 10) }
  EventKey (SpecialKey KeyRight) Down _ _ -> resetMap (restart w { wKd = min 30 (wKd w + 2) })
  EventKey (SpecialKey KeyLeft) Down _ _ -> resetMap (restart w { wKd = max 0 (wKd w - 2) })
  EventKey (SpecialKey KeySpace) Down _ _ -> poke w
  EventKey (Char c) Down _ _
    | c `elem` "123" -> resetMap (restart w { wKp = at' kps (fromEnum c - fromEnum '1') 80 })
    | c == 'a' || c == 'A' -> w { wAuto = not (wAuto w) }
    | c == 'r' || c == 'R' -> restart w
  _ -> w

-- ---------- やってみよう ----------
-- 1. 遅れを 0 → 40 → 80 → 100 ms と上げて、つついたときのゆれ方を見よう。どこから倒れる？
-- 2. Kd を小さく / 大きくすると、倒れはじめる遅れはどう変わる？ 1〜3 で Kp を変えると？
-- 3. 強いゲイン（Kp = 120）は遅れ 0 では一番しっかり立つ。遅れがあるときは？
-- 4. 人間の反応の遅れは 200 ms くらい。手のひらで長い棒が立てやすく、短い棒が立てにくいのはなぜ？（gl を変えて確かめよう）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("制御も摩擦もない振子：1 秒後もエネルギー ½ω² + (g/l) cos θ は保存（相対誤差 < 1e-6）", abs (energy s1 - e0) / abs e0 < 1e-6)
  , ("遅れ 0・小さな角：0.3 秒後の θ = 線形の式の答え e^(−σt)(A cos ω_d t + B sin ω_d t)（誤差 < 1e-6 × θ0）", abs (at' z 0 0 - exact) < 1e-6 * th0)
  , ("Kp = 80、Kd = 10：遅れ 0 ms ではゆれが小さくなる（比 " ++ toExpN 1 r0 ++ " < 0.3）", r0 < 0.3)
  , ("同じゲインで遅れ 120 ms：ゆれが育つか倒れる（比 > 3）", r120 > 3)
  , ("遅れ 40 ms ならまだ安定（比 < 0.3）", r40 < 0.3)
  , ("モータの限界：どんなに傾いても命令は ±" ++ jsNum uMax ++ " でとまる", pdLaw [5, 50] 120 30 == -uMax && pdLaw [-5, -50] 120 30 == uMax) ]
  where
    s0 = [0.7, 0.3]
    energy s = 0.5 * at' s 1 0 * at' s 1 0 + gl * cos (at' s 0 0)
    e0 = energy s0
    s1 = iterate (\s -> rk4 (\x -> [at' x 1 0, gl * sin (at' x 0 0)]) s physDt) s0 !! 1000
    -- 遅れ 0（制御も連続）・小さな角では、線形の式 θ'' + (Kd + c) θ' + (Kp − g/l) θ = 0 の答えと一致する
    th0 = 0.001
    sg = (10 + damp) / 2
    wd = sqrt (80 - gl - sg * sg)
    z = iterate (\s -> rk4 (\x -> pendDeriv (pdLaw x 80 10) x) s physDt) [th0, 0] !! 300
    exact = exp (-sg * 0.3) * (th0 * cos (wd * 0.3) + ((sg * th0) / wd) * sin (wd * 0.3))
    r0 = swayRatio 0 80 10
    r120 = swayRatio 120 80 10
    r40 = swayRatio 40 80 10

-- ==================================================
-- ここから下は「フィジカル AI の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（工房の朝：明るい灰色の作業台、信号のオレンジ = 行動・命令、鋼の青 = 知覚・センサ）
type RGB = (Float, Float, Float)

bgc, ink, orng, steel, teal, plum, gold, crim, dimc, panelc, linec, okc :: RGB
bgc = (236, 233, 227)                         -- 背景（あたたかい明るい灰色）
ink = (34, 36, 42)                            -- 文字（濃い墨色）
orng = (226, 100, 28)                         -- 信号のオレンジ（行動・命令）
steel = (44, 98, 150)                         -- 鋼の青（知覚・センサ）
teal = (20, 130, 112)
plum = (132, 72, 156)
gold = (184, 134, 10)
crim = (200, 50, 60)
dimc = (112, 108, 102)
panelc = (224, 220, 212)
linec = (184, 178, 168)
okc = (34, 136, 70)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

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

-- 角度を −π〜π に（p5.js 版の wrapPi と同じ計算）
wrapPi :: Double -> Double
wrapPi a = let m = jsMod (a + pi) (2 * pi)
               m' = if m < 0 then m + 2 * pi else m
           in m' - pi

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

zip4' :: [a] -> [b] -> [c] -> [d] -> [(a, b, c, d)]
zip4' (a : as) (b : bs) (c : cs) (d : ds) = (a, b, c, d) : zip4' as bs cs ds
zip4' _ _ _ _ = []

zipWith4' :: (a -> b -> c -> d -> e) -> [a] -> [b] -> [c] -> [d] -> [e]
zipWith4' f as bs cs ds = [ f a b c d | (a, b, c, d) <- zip4' as bs cs ds ]

forceL :: [Double] -> [Double]
forceL xs = foldl' (flip seq) () xs `seq` xs

-- 最初にいちばん大きい値の番号（同点なら小さい番号）
argMax :: [Double] -> Int
argMax xs = fst (foldl' (\(bi, bv) (i, v) -> if v > bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))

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

-- 標準正規分布（ボックス-ミュラー、u = 1 − rnd() なので log(0) にならない）
randn :: R Double
randn = do
  u0 <- rnd
  v <- rnd
  let u = 1 - u0
  pure (sqrt (-2 * log u) * cos (2 * pi * v))

-- 確率 p !! i で i を返す（rnd() を 1 回だけ引く）
sampleFrom :: [Double] -> R Int
sampleFrom p = do
  u0 <- rnd
  let u = u0 * sumOf p
      go _ _ [] = length p - 1
      go i c (v : vs) = let c' = c + v in if u < c' then i else go (i + 1) c' vs
  pure (go 0 0 p)

-- n 回くり返して結果を順に集める（1 回ずつ状態を進める）
replicateR :: Int -> R a -> R [a]
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

-- 乱数を使う左たたみ込み（JavaScript の for で状態を書きかえていく計算）
foldlR :: (b -> a -> R b) -> b -> [a] -> R b
foldlR f = go
  where go !acc [] = pure acc
        go !acc (x : xs) = f acc x >>= \a -> go a xs

-- ---- 物理の道具
-- ★ 4 次のルンゲ–クッタ：x' = f(x) を dt だけ進める
rk4 :: ([Double] -> [Double]) -> [Double] -> Double -> [Double]
rk4 f x dt =
  let k1 = f x
      k2 = f (zipWith (\v k -> v + 0.5 * dt * k) x k1)
      k3 = f (zipWith (\v k -> v + 0.5 * dt * k) x k2)
      k4 = f (zipWith (\v k -> v + dt * k) x k3)
  in forceL (zipWith (\v (a, b, c, d) -> v + (dt / 6) * (a + 2 * b + 2 * c + d)) x (zip4' k1 k2 k3 k4))

-- 遅れの箱：n 回前に入れた値が出てくる
data Lag a = Lag { lagBuf :: Seq.Seq a, lagK :: !Int }

lagNew :: Int -> a -> Lag a
lagNew n v0 = Lag (Seq.replicate (max 1 (n + 1)) v0) 0

-- 値 v を入れて、(出てきた値, 新しい箱)
lagPush :: Lag a -> a -> (a, Lag a)
lagPush (Lag buf k) v =
  let buf' = Seq.update k v buf
      k' = (k + 1) `mod` Seq.length buf'
  in (Seq.index buf' k', Lag buf' k')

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

-- arr !! i を x = i に。長いときは間引いて 600 点まで
drawCurve :: G -> [Double] -> RGB -> Float -> Picture
drawCurve g arr c sw = drawCurveX g arr c sw i2d

-- arr !! i を x = xOf i に
drawCurveX :: G -> [Double] -> RGB -> Float -> (Int -> Double) -> Picture
drawCurveX g arr c sw xOf =
  let n = length arr
      stride = max 1 ((n + 599) `div` 600)
      pts = [ (gX g (xOf i), gY g v) | (i, v) <- zip [0 ..] arr, i `mod` stride == 0, isFin v ]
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

hyp :: Float -> Float -> Float
hyp a b = sqrt (a * a + b * b)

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
          'ω' -> "w"; 'τ' -> "tau"; 'Δ' -> "d"; '°' -> " deg"; '²' -> "^2"; 'μ' -> "mu"; '±' -> "+-"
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

-- 幅 w に収まるように単語の切れ目で折り返す（単語の間の空白の数はそのまま）
wrapText :: Float -> Float -> String -> [String]
wrapText w size s = concatMap wrapLine (lines s)
  where
    wrapLine ln = go "" (toks (dropWhile (== ' ') ln))
    -- (単語, うしろの空白)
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

-- 太さ wt の線分
lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture
lineW = thickLine

-- 点 (x, y) が長方形 (bx, by, bw, bh) の中か（左上を含み、右下を含まない）
inBox :: (Float, Float) -> (Float, Float, Float, Float) -> Bool
inBox (mx, my) (bx, by, bw, bh) = mx >= bx && mx < bx + bw && my >= by && my < by + bh

-- パネル（p5.js 版の角の丸い長方形）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Color (col panelc) (rectTL x y w h)

-- 左上の見出しと操作の説明（説明は幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (say t 30 38 22 (col ink) : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])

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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col okc else col crim)
