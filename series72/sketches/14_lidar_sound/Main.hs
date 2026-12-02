-- ============================================
-- 72-14 LiDAR を音で聞く ─ くるくる回る距離センサ（LiDAR）が測った距離を、音の高さに変えて聞く
--   近い壁 = 高い音、ひらけた方向 = 低い音（p5.js 版は光線の向きで左右のスピーカーに振り分ける。ここでは画面に左右を表示）
--   H で部屋をかくして、音だけで部屋の形を当てよう。耳で聞いた距離を点にすると、右の「聞こえた地図」ができる
--   はじめにクリック（音が出る）。音量はひかえめ（master ≤ 0.2）。続く音は短い音のくり返しで鳴らす
-- 操作：クリック 音 ON / スペース 音 止める・出す / H 部屋をかくす / 1 2 3 部屋 / ↑↓ 回る速さ / ← → ロボットを回す
--       ドラッグ ロボットを動かす
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM_, when)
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
import qualified Data.Sequence as Seq
import Data.Foldable (toList)
fNear, fFar :: Double
fNear = 880                                   -- ★ 近いとき・遠いときの音の高さ（Hz）
fFar = 110

dMin, dMax :: Double
dMin = 0.3                                    -- ★ 距離のはんい（m）
dMax = 6

soundEvery :: Int
soundEvery = 4                                -- ★ 何フレームごとに短い音を鳴らすか

data Bot = Bot { bx, by, bth :: !Double }

data World = World
  { wSpin    :: !Double                       -- ★ 回る速さ（1 フレームの角度）
  , wBeam    :: !Double                       -- 光線の向き（ロボットの前から）
  , wHide    :: !Bool
  , wRoom    :: !Int
  , wSoundOn :: !Bool
  , wBot     :: !Bot
  , wHeard   :: Seq.Seq (Double, Double, Bool)   -- 聞こえた点（x, y, 壁に当たったか）
  , wDrag    :: !Bool
  , wAudio   :: !Bool                         -- クリックかキーで音が始まる
  , wFrame   :: !Int
  , wTest    :: [(String, Bool)] }

world0 :: World
world0 = World 0.035 0 False 1 True (Bot 0 0 0) Seq.empty False False 0 []

main :: IO ()
main = runSketch (sketch "72-14 LiDAR as sound" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = step
  , skDraw  = draw
  , skEvent = event }

type Wall = (Double, Double, Double, Double)

roomWalls :: Int -> [Wall]                    -- 部屋の壁（線分 (x1, y1, x2, y2)、m）
roomWalls k
  | k == 1 = [(-4, -3, 4, -3), (4, -3, 4, 3), (4, 3, -4, 3), (-4, 3, -4, -3)]                                         -- 長方形
  | k == 2 = [(-4, -3, 1, -3), (1, -3, 1, 0), (1, 0, 4, 0), (4, 0, 4, 3), (4, 3, -4, 3), (-4, 3, -4, -3)]             -- L 字
  | otherwise = [ (-4, -3, 4, -3), (4, -3, 4, 3), (4, 3, -4, 3), (-4, 3, -4, -3)                                      -- 柱が 2 本
                , (-1.5, 1, -0.5, 1), (-0.5, 1, -0.5, 2), (-0.5, 2, -1.5, 2), (-1.5, 2, -1.5, 1)
                , (1.5, -1.8, 2.5, -1.8), (2.5, -1.8, 2.5, -0.8), (2.5, -0.8, 1.5, -0.8), (1.5, -0.8, 1.5, -1.8) ]

-- ★ 光線と壁の交点までの距離（いちばん近い壁）
rayDist :: Double -> Double -> Double -> [Wall] -> Double
rayDist ox oy a walls = foldl' one dMax walls
  where
    dx = cos a
    dy = sin a
    one best (x1, y1, x2, y2) =
      let ex = x2 - x1
          ey = y2 - y1
          den = dx * ey - dy * ex
          s = ((x1 - ox) * ey - (y1 - oy) * ex) / den
          u = ((x1 - ox) * dy - (y1 - oy) * dx) / den
      in if abs den < 1e-12 then best else if s > 1e-9 && u >= 0 && u <= 1 && s < best then s else best

-- ★ 距離 → 音の高さ：近いほど高い。音の高さは「比」で感じるので、対数でつなぐ
distToFreq :: Double -> Double
distToFreq d = let u = clampv ((d - dMin) / (dMax - dMin)) 0 1 in fNear * (fFar / fNear) ** u

panOf :: Double -> Double                     -- rel = ロボットの前から左回りの角度。左 = −1、右 = +1
panOf rel = clampv (negate (sin rel)) (-1) 1

-- 1 フレームの計算：光線を回して距離を測り、聞こえた点を足す
sense :: World -> (Double, Double, Double)    -- (光線の向き, 距離, 音の高さ)
sense w = let b = wBot w
              a = bth b + wBeam w
              d = rayDist (bx b) (by b) a (roomWalls (wRoom w))
          in (a, d, distToFreq d)

step :: Env -> Float -> World -> IO World
step _ _ w0 = do
  let w = w0 { wBeam = jsMod (wBeam w0 + wSpin w0) (2 * pi), wFrame = wFrame w0 + 1 }
      (a, d, fq) = sense w
      b = wBot w
      hit = d < dMax - 1e-9
      h = wHeard w Seq.|> (bx b + d * cos a, by b + d * sin a, hit)
      cap = jsRound ((2 * pi) / wSpin w) * 2
      h' = if Seq.length h > cap then Seq.drop 1 h else h
  -- 音：p5.js 版は音を鳴らし続けて高さを変える。ここでは短い音をくり返す（壁に当たらない方向は小さく）
  when (wAudio w && wSoundOn w && wFrame w `mod` soundEvery == 0) $
    playHz (f2 fq) 0.09 Triangle (if hit then 0.25 else 0.25 * 0.35)
  pure w { wHeard = h' }

-- 部屋の図の縮尺と原点
roomScale :: Env -> (Double, Double, Double)
roomScale env = let s = min (realToFrac (envW env) * 0.5 / 9) ((realToFrac (envH env) - 170) / 7)
                in (s, 30 + 4.5 * s, 120 + 3.5 * s)

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "LiDAR as sound: near = high pitch, far = low pitch"
      ((if wAudio w then "" else "Click first (sound ON)   ") ++ "Space sound " ++ onOff (wSoundOn w) ++ "   H hide room " ++ onOff (wHide w)
       ++ "   1 2 3 room   Up/Down spin speed   Left/Right turn robot   drag = move robot")
  , Color (col linec) (frameTL 1 (f2 (ox - 4.5 * s)) (f2 (oy - 3.5 * s)) (f2 (9 * s)) (f2 (7 * s)))
  , if not (wHide w)
      then Color (col ink) (Pictures [ lineW 3 (toS x1 y1) (toS x2 y2) | (x1, y1, x2, y2) <- walls ])
      else sayM "The room is hidden. Guess its shape by sound only" (f2 ox) (f2 (oy - 3.5 * s + 20)) 16 (col dimc)
  , Color (col lid) (Pictures [lineW 2 bp ep, uncurry circleAt ep 9])
  , Color (col amb) (uncurry circleAt bp 18)
  , Color (col bgc) (lineW 2 bp (fst bp + 10 * f2 (cos (bth b)), snd bp - 10 * f2 (sin (bth b))))
  -- ---- 右：聞こえた地図と、音の高さ
  , Color (col linec) (frameTL 1 (f2 mx) (f2 (moy - 3.5 * mS)) (f2 (9 * mS)) (f2 (7 * mS)))
  , note "Heard map (distances as dots, newer = brighter)" (f2 mx) (f2 (moy - 3.5 * mS - 10)) ink 14
  , Pictures [ Color (colA (40 + (215 * i2f i) / i2f nh) lid) (circleAt (f2 (mox + hx * mS)) (f2 (moy - hy * mS)) 4)
             | (i, (hx, hy, ok)) <- zip [0 :: Int ..] (toList (wHeard w)), ok ]
  , note ("Distance " ++ fmtN d 2 ++ " m" ++ (if d >= dMax - 1e-9 then " (no echo)" else "") ++ " -> " ++ show (jsRound fq) ++ " Hz   "
          ++ (if panOf (wBeam w) < -0.3 then "from the left" else if panOf (wBeam w) > 0.3 then "from the right" else "front or back")) (f2 mx) (f2 ty) amb 16
  , plotAxes g "distance (m)" "pitch (Hz)" [0, 2, 4, 6] [110, 440, 880]
  , Color (col mag) (polyline 2 [ (gX g x, gY g (distToFreq x)) | x <- takeWhile (<= dMax) (iterate (+ 0.05) 0) ])
  , Color (col amb) (circleAt (gX g (min d dMax)) (gY g fq) 9)
  , drawSelfTest env (wTest w) ]
  where
    walls = roomWalls (wRoom w)
    (a, d, fq) = sense w
    b = wBot w
    (s, ox, oy) = roomScale env
    toS x y = (f2 (ox + x * s), f2 (oy - y * s))
    bp = toS (bx b) (by b)
    ep = toS (bx b + d * cos a) (by b + d * sin a)
    mx = ox + 4.5 * s + 60
    mS = min ((realToFrac (envW env) - mx - 40) / 9) (s * 0.75)
    mox = mx + 4.5 * mS
    moy = 120 + 3.5 * mS
    nh = max 1 (Seq.length (wHeard w))
    ty = moy + 3.5 * mS + 40
    g = G (f2 (mx + 30)) (f2 (ty + 40)) (f2 (9 * mS - 30)) 130 0 dMax 100 900
    onOff v = if v then "ON" else "OFF"

event :: Env -> Event -> World -> IO World
event env ev w = pure $ case ev of
  EventKey (MouseButton LeftButton) Down _ pos ->
    let (mx, my) = toP5 env pos
        (s, ox, oy) = roomScale env
        b = wBot w
        (px, py) = (ox + bx b * s, oy - by b * s)
    in w { wAudio = True, wDrag = hypot (realToFrac mx - px) (realToFrac my - py) < 30 }
  EventMotion pos | wDrag w ->
    let (mx, my) = toP5 env pos
        (s, ox, oy) = roomScale env
        b = wBot w
    in w { wBot = b { bx = clampv ((realToFrac mx - ox) / s) (-3.8) 3.8, by = clampv ((oy - realToFrac my) / s) (-2.8) 2.8 }, wHeard = Seq.empty }
  EventKey (MouseButton LeftButton) Up _ _ -> w { wDrag = False }
  EventKey k Down _ _ -> key k w { wAudio = True }
  _ -> w
  where
    turn dth v = v { wBot = (wBot v) { bth = bth (wBot v) + dth }, wHeard = Seq.empty }
    key k v = case k of
      SpecialKey KeySpace -> v { wSoundOn = not (wSoundOn v) }
      SpecialKey KeyUp -> v { wSpin = min 0.12 (wSpin v + 0.01) }
      SpecialKey KeyDown -> v { wSpin = max 0.01 (wSpin v - 0.01) }
      SpecialKey KeyLeft -> turn 0.2 v
      SpecialKey KeyRight -> turn (-0.2) v
      Char c | c `elem` "hH" -> v { wHide = not (wHide v) }
             | c `elem` "123" -> v { wRoom = fromEnum c - fromEnum '0', wHeard = Seq.empty }
      _ -> v

-- ---------- やってみよう ----------
-- 1. H でかくして、1 2 3 のどの部屋か音だけで当てよう
-- 2. ロボットを壁のすぐそばへドラッグすると、1 周の音はどう変わる？
-- 3. distToFreq を「近いほど低い」に変えると、聞きやすい？
-- 4. 回る速さを上げると、柱の「ピッ」という高い音は聞き分けられる？（soundEvery を 2 にすると細かく鳴る）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("長方形の部屋のまん中：360 方向の距離 = 式 min(4/|cos|, 3/|sin|)（6 m で打ち切り）", worst < 1e-9)
  , ("光線の距離：(1, 0) から右へ 3 m、上へ 3 m", near (rayDist 1 0 0 sq) 3 1e-12 && near (rayDist 1 0 (pi / 2) sq) 3 1e-12)
  , ("遠いほど音は低くなる（増えない）", mono)
  , ("いちばん近い = " ++ jsNum fNear ++ " Hz、いちばん遠い = " ++ jsNum fFar ++ " Hz、まん中の距離 = 2 つの音の幾何平均"
    , near (distToFreq dMin) fNear 1e-9 && near (distToFreq dMax) fFar 1e-9 && near (distToFreq ((dMin + dMax) / 2)) (sqrt (fNear * fFar)) 1e-9)
  , ("左右の振り分けは −1〜1（左 90° = −1、右 90° = +1）", near (panOf (pi / 2)) (-1) 1e-12 && near (panOf (-pi / 2)) 1 1e-12 && near (panOf 0) 0 1e-12)
  , ("どこから、どの向きでも距離は 0 < d ≤ 6 m（300 回）", okAll) ]
  where
    sq = roomWalls 1
    inf = 1 / 0
    worst = foldl' (\wo k -> let a = (2 * pi * i2d k) / 360 + 0.001
                                 c = abs (cos a)
                                 s = abs (sin a)
                                 ex = min (if c > 1e-12 then 4 / c else inf) (if s > 1e-12 then 3 / s else inf)
                             in maxN wo (abs (rayDist 0 0 a sq - min dMax ex))) 0 [0 .. 359 :: Int]
    mono = and [ distToFreq (d + 0.01) <= distToFreq d + 1e-12 | d <- takeWhile (< 7) (iterate (+ 0.01) 0) ]
    okAll = withSeed 720 $ do
      rs <- replicateR 300 $ do
        r <- rndInt 1 3
        x <- rndIn (-3.8) 3.8
        y <- rndIn (-2.8) 2.8
        a <- rndIn 0 7
        let d = rayDist x y a (roomWalls r)
        pure (d > 0 && d <= dMax)
      pure (and rs)

-- ==================================================
-- ここから下は「空間知覚の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（点群の夜：黒い夜空に、LiDAR の緑と深さのマゼンタ）
type RGB = (Float, Float, Float)

bgc, ink, lid, mag, sky, amb, vio, coral, dimc, panelc, linec, errc :: RGB
bgc = (10, 12, 17)                            -- 背景（ほぼ黒）
ink = (236, 240, 245)                         -- 文字（白）
lid = (70, 236, 140)                          -- LiDAR の緑
mag = (226, 72, 176)                          -- 深さのマゼンタ
sky = (90, 180, 245)
amb = (250, 196, 84)
vio = (160, 132, 245)
coral = (250, 120, 100)
dimc = (140, 148, 162)
panelc = (24, 28, 37)
linec = (58, 66, 82)
errc = (255, 90, 90)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

mixCol :: RGB -> RGB -> Float -> RGB
mixCol (a0, a1, a2) (b0, b1, b2) u = (a0 + (b0 - a0) * u, a1 + (b1 - a1) * u, a2 + (b2 - a2) * u)

-- ★ 深さの色：近い = マゼンタ → 紫 → 青 → 遠い = 緑（u = 0〜1）
depthStops :: [RGB]
depthStops = [(255, 80, 190), (170, 90, 245), (70, 150, 245), (50, 210, 190), (90, 240, 120)]

depthCol :: Double -> RGB
depthCol u0 =
  let n = length depthStops
      u = clampv u0 0 1 * i2d (n - 1)
      i = min (n - 2) (floorI u)
  in mixCol (at' depthStops i bgc) (at' depthStops (i + 1) bgc) (f2 (u - i2d i))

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

rndIn :: Double -> Double -> R Double         -- a〜b の小数
rndIn a b = do u <- rnd; pure (a + (b - a) * u)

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

-- arr !! i を x = i + xOff に。長いときは間引いて 600 点まで
drawCurve :: G -> [Double] -> RGB -> Float -> Double -> Picture
drawCurve g arr c sw xOff =
  let n = length arr
      stride = max 1 ((n + 599) `div` 600)
      pts = [ (gX g (i2d i + xOff), gY g v) | (i, v) <- zip [0 ..] arr, i `mod` stride == 0, isFin v ]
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

-- ---- 音の道具（Art.Sound）。全体の音量 master は 0.2 以下
master :: Float
master = 0.12                                 -- ★ 全体の音量（0.2 以下にしておく）

-- 1 音：周波数、長さ（秒）、波形、音量（0〜1、master を掛ける）
playHz :: Float -> Float -> Wave -> Float -> IO ()
playHz freq dur wave vol = playTone freq (min 0.2 master * clampF' vol 0.001 1) dur wave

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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col lid else col errc)
