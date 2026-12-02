-- ============================================
-- 71-09 1 秒に何回命令するか ─ 同じ 8 の字の軌道を、5 Hz・20 Hz・100 Hz の命令で追いかける
-- 物理は 1 秒に 1000 回。命令は次の命令まで同じ値を保つ（ゼロ次ホールド）。1000 Hz 用に強く合わせたゲインのまま回数を減らすと、
-- 20 Hz ではがたつき、5 Hz では暴れる。I：方策は少ない回数で「目標の位置」を出し、その間を直線で補間して速い下位の制御（1000 Hz）が追う
-- 操作：↑↓ 軌道の速さ / I 補間 ON/OFF / ← → ゲインの倍率 / R やり直し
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

pdt :: Double
pdt = 0.001                                   -- 物理の 1 歩（1 ms）

rates :: [Int]
rates = [5, 20, 100]                          -- ★ 命令の回数（Hz）

kp, kd, fMax :: Double
kp = 400                                      -- ★ 1000 Hz 用に合わせた PD ゲイン
kd = 40
fMax = 3000                                   -- ★ 力の上限

damp :: Double
damp = 0.5                                    -- 空気や床の抵抗

type P = (Double, Double)

data Bot = Bot
  { bF :: !Int, bEvery :: !Int, bK :: !Int
  , bP, bV, bU, bA, bTPrev, bTNext :: !P
  , bLast :: !Int, bTicks :: !Int
  , bErr2 :: Seq.Seq Double                   -- 追いかける誤差の 2 乗（最近 3000 歩）
  , bJerk :: Seq.Seq Double                   -- 加速度の変化（がたつき）
  , bTrail :: Seq.Seq P }

data World = World
  { wSpeed  :: !Double
  , wInterp :: !Bool
  , wGain   :: !Double
  , wBots   :: [Bot]
  , wTest   :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "71-09 Control frequency" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \_ _ w -> pure (step w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = restart (World 1.2 False 1 [] [])

restart :: World -> World
restart w = w { wBots = map (botNew (wSpeed w)) rates }

refAt :: Double -> Double -> P                -- ★ 追いかける 8 の字（px）
refAt t sp = (120 * sin (sp * t), 80 * sin (2 * sp * t))

botNew :: Double -> Int -> Bot
botNew sp f = let p = refAt 0 sp in Bot f (jsRound (1000 / i2d f)) 0 p (0, 0) (0, 0) (0, 0) p p 0 0 Seq.empty Seq.empty Seq.empty

lerpPt :: P -> P -> Double -> P
lerpPt (px, py) (qx, qy) s = (px + s * (qx - px), py + s * (qy - py))

-- ★ 1 ms 進める。命令の時刻（every ms ごと）だけ方策が動く
botStep :: Double -> Bool -> Double -> Bot -> Bot
botStep sp useInterp gm b0 =
  let t = i2d (bK b0) * pdt
      tick = bK b0 `mod` bEvery b0 == 0
      b1 | not tick = b0
         | not useInterp = let (rx, ry) = refAt t sp
                               (px, py) = bP b0
                               (vx, vy) = bV b0
                           in b0 { bTicks = bTicks b0 + 1, bU = (gm * kp * (rx - px) - gm * kd * vx, gm * kp * (ry - py) - gm * kd * vy) }   -- 力を出して保つ
         | otherwise = b0 { bTicks = bTicks b0 + 1, bTPrev = bTNext b0, bTNext = refAt (t + i2d (bEvery b0) * pdt) sp, bLast = bK b0 }   -- 次の目標の位置を出す
      b2 = if useInterp   -- 下位の制御（1000 Hz）：前の目標と次の目標を直線で補間した点を追う
             then let s = i2d (bK b1 - bLast b1) / i2d (bEvery b1)
                      (tx, ty) = lerpPt (bTPrev b1) (bTNext b1) s
                      (px, py) = bP b1
                      (vx, vy) = bV b1
                  in b1 { bU = (kp * (tx - px) - kd * vx, kp * (ty - py) - kd * vy) }
             else b1
      (ux, uy) = bU b2
      (vx, vy) = bV b2
      (px, py) = bP b2
      (ax, ay) = (clampv ux (-fMax) fMax - damp * vx, clampv uy (-fMax) fMax - damp * vy)
      jerk = hypot (ax - fst (bA b2)) (ay - snd (bA b2))
      v' = (vx + ax * pdt, vy + ay * pdt)
      p' = (px + fst v' * pdt, py + snd v' * pdt)
      k' = bK b2 + 1
      r@(rx, ry) = refAt (i2d k' * pdt) sp
      e2 = (fst p' - rx) * (fst p' - rx) + (snd p' - ry) * (snd p' - ry)
      errs = e2 `seq` (bErr2 b2 Seq.|> e2)
      jks = jerk `seq` (bJerk b2 Seq.|> jerk)
      (errs', jks') = if Seq.length errs > 3000 then (Seq.drop 1 errs, Seq.drop 1 jks) else (errs, jks)
      bad v = not (isFin v) || abs v > 1e4
      (p'', v'') = if bad (fst p') || bad (snd p') then (r, (0, 0)) else (p', v')   -- 発散したら戻す
  in b2 { bA = (ax, ay), bV = v'', bP = p'', bK = k', bErr2 = errs', bJerk = jks' }

-- n 回くり返す（1 回ずつ計算を済ませる）
iterN :: Int -> (a -> a) -> a -> a
iterN n f x = if n <= 0 then x else let !y = f x in iterN (n - 1) f y

rmsOf :: Bot -> Double
rmsOf b = if Seq.null (bErr2 b) then 0 else sqrt (foldl' (+) 0 (bErr2 b) / i2d (Seq.length (bErr2 b)))

jerkOf :: Bot -> Double
jerkOf b = if Seq.null (bJerk b) then 0 else foldl' (+) 0 (bJerk b) / i2d (Seq.length (bJerk b))

step :: World -> World
step w =
  let stepAll bs = let bs' = map (botStep (wSpeed w) (wInterp w) (wGain w)) bs in foldr seq () bs' `seq` bs'
      bs16 = iterN 16 stepAll (wBots w)
      addTrail b = let tr = bTrail b Seq.|> bP b in b { bTrail = if Seq.length tr > 240 then Seq.drop 1 tr else tr }
  in w { wBots = map addTrail bs16 }

draw :: Env -> World -> Picture
draw env w = view env
  ( [ hudTitle env "Control frequency: how many commands per second are enough?"
        ("Up/Down path speed " ++ fmtN (wSpeed w) 1 ++ "   I interpolation " ++ (if wInterp w then "ON (send target positions, interpolate linearly)" else "OFF (hold the force)")
         ++ "   Left/Right gain x" ++ fmtN (wGain w) 2 ++ "   R restart") ]
    ++ zipWith3 panel [0 ..] (wBots w) cols
    -- ---- くらべる棒グラフ
    ++ [ Pictures (note title x by ink 14 : concat [ [ panelBox (x + 70) y (bw - 140) 20
                                                       , Color (col c) (rectTL (x + 70) y ((bw - 140) * f2 (clampv (fn b / top) 0 1)) 20)
                                                       , note (show (bF b) ++ " Hz") x (y + 15) ink 14
                                                       , note (fmtN (fn b) 1) (x + bw - 60) (y + 15) ink 14 ]
                                                     | (i, b, c) <- zip3 [0 :: Int ..] (wBots w) cols, let y = by + 16 + i2f i * 30 ])
       | (j, (title, fn, top)) <- zip [0 :: Int ..] [("Tracking error (RMS, px): smaller is better", rmsOf, 60), ("Jitter (mean change of acceleration): smaller is smoother", jerkOf, 40)]
       , let x = 40 + i2f j * (bw + 40) ]
    ++ [ note "Black dot = target, gray = path. Commands per second: 5, 20, 100 (more compute each)." 40 (by + 120) dimc 14
       , note "Press I to interpolate: even a few commands per second give a smooth motion." 40 (by + 140) dimc 14
       , drawSelfTest env (wTest w) ] )
  where
    cols = [crim, gold, teal]
    cw = (envW env - 80) / 3
    sc = minimum [1.3, (cw - 40) / 300, (envH env * 0.5) / 220]
    by = 100 + envH env * 0.5 + 80
    bw = (envW env - 120) / 2
    panel i b c =
      let cx = 40 + i2f i * cw + cw / 2
          cy = 100 + (envH env * 0.5) / 2 + 20
          (l, t, r, bt) = (40 + i2f i * cw + 6, 100, 40 + i2f i * cw + cw - 6, 100 + envH env * 0.5 + 40)
          clip (x, y) = (clampF' x l r, clampF' y t bt)   -- 枠の外は描かない（枠の中に寄せる）
          ptOf (x, y) = clip (cx + f2 (clampv x (-200) 200) * sc, cy + f2 (clampv y (-150) 150) * sc)
          figure = [ let (rx, ry) = refAt ((i2d k / 120) * (2 * pi) / wSpeed w) (wSpeed w) in clip (cx + f2 rx * sc, cy + f2 ry * sc) | k <- [0 .. 120 :: Int] ]
          (gx', gy') = refAt (i2d (bK b) * pdt) (wSpeed w)
          (dx, dy) = clip (cx + f2 gx' * sc, cy + f2 gy' * sc)
          (bx', by') = ptOf (bP b)
      in Pictures
           [ panelBox l t (cw - 12) (envH env * 0.5 + 40)
           , note (show (bF b) ++ " Hz   (a command every " ++ show (bEvery b) ++ " ms)") (40 + i2f i * cw + 20) 126 c 17
           , Color (col linec) (polyline 6 figure)
           , Color (col c) (polyline 2 (map ptOf (foldr (:) [] (bTrail b))))
           , Color (col ink) (circleAt dx dy 8)
           , Color (col c) (circleAt bx' by' 14) ]

event :: Env -> Event -> World -> IO World
event _ ev w = pure $ case ev of
  EventKey (SpecialKey KeyUp) Down _ _ -> restart w { wSpeed = min 3 (wSpeed w + 0.3) }
  EventKey (SpecialKey KeyDown) Down _ _ -> restart w { wSpeed = max 0.3 (wSpeed w - 0.3) }
  EventKey (SpecialKey KeyRight) Down _ _ -> restart w { wGain = min 2 (wGain w * 1.25) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> restart w { wGain = max 0.05 (wGain w / 1.25) }
  EventKey (Char c) Down _ _
    | c == 'i' || c == 'I' -> restart w { wInterp = not (wInterp w) }
    | c == 'r' || c == 'R' -> restart w
  _ -> w

-- ---------- やってみよう ----------
-- 1. 5 Hz と 20 Hz のロボットの動きをよく見よう。20 Hz は誤差は小さいのに、何がちがう？
-- 2. ← でゲインを小さくすると 5 Hz でも暴れなくなる。そのかわり何が悪くなる？
-- 3. I で補間を ON にすると、5 Hz でもなめらかになる。理由を「誰が 1000 Hz で動いているか」で説明しよう
-- 4. rates を [2, 10, 50] にしたり、↑ で軌道を速くしたりすると？（ロボットの方策は 10〜50 Hz くらいのことが多い）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("1 秒（物理 1000 歩）で命令はちょうど 5・20・100 回", okT)
  , ("1000 Hz の命令 = 毎歩の命令（同じ道）", bP a == bP c)
  , ("直線の補間：はじめ = 前の目標、終わり = 次の目標、まん中 = 平均", fst (lerpPt p q 0) == 1 && snd (lerpPt p q 1) == -4 && near (fst (lerpPt p q 0.5)) 3 1e-15 && near (snd (lerpPt p q 0.5)) (-1) 1e-15)
  , ("命令が 0 なら、速さは毎歩 (1 − cΔt) 倍に減る（100 歩で 10 × (1 − 0.0005)^100）", near (fst (bV fr)) (10 * (1 - damp * pdt) ** 100) 1e-12)
  , ("同じゲインで：5 Hz の誤差 " ++ fmtN (fst r0) 1 ++ " は 100 Hz の " ++ fmtN (fst r2) 1 ++ " の 3 倍より大きい", fst r0 > 3 * fst r2)
  , ("20 Hz は 100 Hz よりがたつく（加速度の変化 " ++ fmtN (snd r1) 1 ++ " > 10 × " ++ fmtN (snd r2) 1 ++ "）", snd r1 > 10 * snd r2)
  , ("5 Hz でも補間すると、誤差 " ++ fmtN (rmsOf bi) 1 ++ " とがたつき " ++ fmtN (jerkOf bi) 1 ++ " が補間なしより小さい", rmsOf bi < fst r0 / 3 && jerkOf bi < snd r0 / 3) ]
  where
    run n useI b = iterN n (botStep 1.2 useI 1) b
    okT = all (\f -> bTicks (run 1000 False (botNew 1.2 f)) == f) rates
    a = run 500 False (botNew 1.2 1000)
    c = run 500 False ((botNew 1.2 1000) { bEvery = 1 })
    p = (1, 2)
    q = (5, -4)
    fr = run 100 False ((botNew 1.2 5) { bV = (10, 0), bU = (0, 0), bEvery = 1000000000, bK = 1 })
    rs = [ let b = run 4000 False (botNew 1.2 f) in (rmsOf b, jerkOf b) | f <- rates ]
    r0 = at' rs 0 (0, 0)
    r1 = at' rs 1 (0, 0)
    r2 = at' rs 2 (0, 0)
    bi = run 4000 True (botNew 1.2 5)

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
