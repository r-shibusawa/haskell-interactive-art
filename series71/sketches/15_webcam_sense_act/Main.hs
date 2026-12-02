-- ============================================
-- 71-15 カメラで見て動く 📷 ─ カメラ画像の「いちばん明るい所」（または赤い物）を見つけ、ロボットの首がそれを追う
-- 見る（画素を調べて重心を出す）→ 決める（目標の首の角度）→ 動く（P 制御で首を回す）。遅れとノイズを入れると、ゆれたり行きすぎたりする
-- カメラが使えないときはマウスの位置を見る。アームでの追従はシリーズ 21 の 15
-- 操作：V カメラ ↔ マウス / K 明るい所 ↔ 赤い物 / D 遅れ 0 ↔ 250 ms / N ノイズ / ↑↓ ゲイン / S 画面を保存（SVG）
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
import qualified Data.ByteString as B
import qualified Data.ByteString.Unsafe as BU
cw, ch :: Int
cw = 160                                      -- ★ カメラ画像の大きさ（小さいほど速い）
ch = 120

fovPan, fovTilt :: Double
fovPan = 0.9                                  -- ★ カメラの視野の半分（rad）
fovTilt = 0.7

delayFrames :: Int
delayFrames = 15                              -- ★ 遅れ（15 フレーム = 250 ms）

data Head = Head { hPan, hTilt :: !Double }

data World = World
  { wCam     :: Maybe Camera
  , wUseCam  :: !Bool
  , wLive    :: !Bool
  , wFrameB  :: B.ByteString                  -- いまのカメラ画像（RGB）
  , wRed     :: !Bool                         -- 赤い物を追う
  , wDelay   :: !Bool
  , wNoise   :: !Bool
  , wGain    :: !Double
  , wHead    :: !Head
  , wSeen    :: !(Double, Double)             -- 見つけた点（0〜1）
  , wFound   :: !Bool
  , wLag     :: Lag (Double, Double)          -- 遅れの箱
  , wHist    :: Seq.Seq (Double, Double)      -- (見た目標の左右の角度, 首の左右の角度)
  , wRng     :: !Rng
  , wTest    :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "71-15 Webcam sense and act" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      cam <- startCamera cw ch                -- 左右反転した映像（p5.js の flipped: true）
      pure world0 { wCam = Just cam, wTest = selfTest }
  , skStep  = step
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World Nothing True False B.empty False False False 4 (Head 0 0) (0.5, 0.5) False (lagNew 0 (0, 0)) Seq.empty (rngOf 715) []

-- ★ 見る：明るさ（または赤さ）がいちばん大きい画素を探し、それに近い画素の重心を返す（0〜1 の位置）
--   px i = 画素 i の (r, g, b)。点数は p5.js 版と同じく 32 ビットの小数（Float32Array）にしまう
findTarget :: (Int -> (Double, Double, Double)) -> Int -> Int -> Bool -> Maybe (Double, Double)
findTarget px w h useColor =
  let score = U.generate (w * h) (\i -> let (r, g, b) = px i
                                            s = if useColor then r - (g + b) / 2 else 0.299 * r + 0.587 * g + 0.114 * b
                                        in realToFrac (realToFrac s :: Float) :: Double)
      best = U.foldl' (\m v -> if v > m then v else m) (-1e9) score
      th = best - (if useColor then 25 else 12)
      (sx, sy, n) = U.ifoldl' (\(!ax, !ay, !k) i v -> if v >= th then (ax + i2d (i `mod` w), ay + i2d (i `div` w), k + 1) else (ax, ay, k)) (0, 0, 0 :: Int) score
  in if useColor && best < 40 then Nothing                                     -- 赤い物が見つからない
     else if n > 0 then Just ((sx / i2d n + 0.5) / i2d w, (sy / i2d n + 0.5) / i2d h) else Nothing

-- 画像の位置 → 首を向けたい角度
targetAngles :: (Double, Double) -> (Double, Double)
targetAngles (x, y) = ((x - 0.5) * 2 * fovPan, (y - 0.5) * 2 * fovTilt)

-- ★ 動く：ずれ = 見つけた向き − いまの首の向き。遅れの箱を通った古いずれを見て、P 制御で回す（1/60 秒）
headStep :: Head -> (Double, Double) -> Double -> Double -> Head
headStep hd (e0, e1) k dt = Head (hPan hd + clampv (k * e0) (-4) 4 * dt) (hTilt hd + clampv (k * e1) (-4) 4 * dt)

errOf :: Head -> (Double, Double) -> (Double, Double)
errOf hd (g0, g1) = (g0 - hPan hd, g1 - hTilt hd)

step :: Env -> Float -> World -> IO World
step env _ w = do
  (live, frame) <- case wCam w of
    Just cam | wUseCam w -> do
      ok <- camLive cam
      if ok then do f <- cameraFrame cam; pure (B.length f >= cw * ch * 3, f) else pure (False, B.empty)
    _ -> pure (False, B.empty)
  let (mx, my) = mouseP env
      rgb i = let b k = fromIntegral (BU.unsafeIndex frame (3 * i + k)) :: Double in (b 0, b 1, b 2)
      p = if live then findTarget rgb cw ch (wRed w)
          else Just (realToFrac (clampF' (mx / envW env) 0 1), realToFrac (clampF' (my / envH env) 0 1))
      seen = maybe (wSeen w) id p
      meas0 = errOf (wHead w) (targetAngles seen)
      (meas, g') = if wNoise w
                     then runWith (wRng w) (do a <- randn; b <- randn; pure (fst meas0 + 0.08 * a, snd meas0 + 0.08 * b))
                     else (meas0, wRng w)
      wantN = if wDelay w then delayFrames else 0
      lag0 = if Seq.length (lagBuf (wLag w)) /= wantN + 1 then lagNew wantN (0, 0) else wLag w
      (old, lag1) = lagPush lag0 meas
      hd = headStep (wHead w) old (wGain w) (1 / 60)
      h = wHist w Seq.|> (fst (targetAngles seen), hPan hd)
  pure w { wLive = live, wFrameB = if live then frame else B.empty, wSeen = seen, wFound = maybe False (const True) p
         , wRng = g', wLag = lag1, wHead = hd, wHist = if Seq.length h > 300 then Seq.drop 1 h else h }

-- 左上 (x, y)、幅 w、高さ h の枠に、iw × ih の画像を合わせる
imageBox :: Float -> Float -> Float -> Float -> Int -> Int -> Picture -> Picture
imageBox x y w h iw ih pic = Translate (x + w / 2) (y + h / 2) (Scale (w / fromIntegral iw) (negate h / fromIntegral ih) pic)

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Webcam sense and act: sense -> decide -> act, 60 times a second"
      ("V " ++ (if wLive w then "camera" else "mouse (no camera)") ++ "   K " ++ (if wRed w then "follow a red object" else "follow the brightest spot") ++ "   D delay " ++ (if wDelay w then "250 ms" else "0") ++ "   N noise " ++ (if wNoise w then "ON" else "OFF") ++ "   Up/Down gain " ++ fmtN (wGain w) 1 ++ "   S save")
  -- ---- カメラの画像と、見つけた点
  , panelBox vx vy vw vh
  , case wCam w of
      Just cam | wLive w -> imageBox vx vy vw vh cw ch (camImage cam (wFrameB w) 1)
      _ -> Pictures [ note "No camera: \"looking\" at the mouse position" (vx + 20) (vy + 30) dimc 14
                    , Color (col linec) (Pictures [lineW 1 (vx + vw / 2, vy) (vx + vw / 2, vy + vh), lineW 1 (vx, vy + vh / 2) (vx + vw, vy + vh / 2)]) ]
  , if wFound w
      then let sx = vx + f2 (fst (wSeen w)) * vw
               sy = vy + f2 (snd (wSeen w)) * vh
           in Color (col orng) (Pictures [ringAt sx sy 30 3, lineW 3 (sx - 22, sy) (sx + 22, sy)])
      else note "Not found" (vx + 20) (vy + vh - 20) crim 14
  , note ("Orange = found point (centroid of the " ++ (if wRed w then "reddest, r - (g + b)/2" else "brightest") ++ " spot)") vx (vy + vh + 24) dimc 14
  , note ("Sense: " ++ show cw ++ " x " ++ show ch ++ " = " ++ show (cw * ch) ++ " pixels, all checked each time") vx ly steel 14
  , note "Decide: error = direction of the point - head direction" vx (ly + 24) ink 14
  , note ("Act: turn at error x gain (" ++ (if wDelay w then "uses the error seen 250 ms ago" else "no delay") ++ ")") vx (ly + 48) orng 14
  , note "Turning shrinks the error (the loop is closed). With a" vx (ly + 76) dimc 14
  , note "camera on the head, this error is what the image shows" vx (ly + 94) dimc 14
  -- ---- ロボットの頭
  , Color (col steel) (rectTL (hx - 20) (hy + r0 * 0.8) 40 90)
  , Color (col panelc) (circleAt hx hy (2 * r0)), Color (col ink) (ringAt hx hy (2 * r0) 3)
  , Color (rgba255 255 255 255 255) (circleAt ex ey (r0 * 0.75))
  , Color (col ink) (circleAt ex ey (r0 * 0.35))
  , Color (col orng) (circleAt (ex + r0 * 0.08) (ey - r0 * 0.08) (r0 * 0.1))
  , note ("Head angle: pan " ++ fmtN (hPan hd) 2 ++ ", tilt " ++ fmtN (hTilt hd) 2 ++ " rad") (hx - 120) (hy + r0 + 110) ink 14
  -- ---- 目標と首の角度（左右）の時間変化
  , plotAxes g "time (last 5 s)" "pan angle: thin = target seen, thick = head" [] [-0.8, 0, 0.8]
  , drawCurve g (map fst hist) steel 1.5, drawCurve g (map snd hist) orng 3
  , drawSelfTest env (wTest w) ]
  where
    vx = 40
    vy = 110
    vw = min (envW env * 0.42) ((envH env - 200) * (4 / 3))
    vh = vw * 0.75
    ly = vy + vh + 60
    hx = vx + vw + (envW env - vx - vw) / 2
    hy = vy + 170
    r0 = min 110 ((envW env - vx - vw) * 0.25)
    hd = wHead w
    ex = hx + f2 (sin (hPan hd)) * r0 * 0.6
    ey = hy + f2 (sin (hTilt hd)) * r0 * 0.6
    g = G (vx + vw + 60) (hy + r0 + 150) (envW env - vx - vw - 100) (max 100 (envH env - hy - r0 - 220)) 0 300 (negate fovPan) fovPan
    hist = foldr (:) [] (wHist w)

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (SpecialKey KeyUp) Down _ _ -> pure w { wGain = min 20 (wGain w * 1.5) }
  EventKey (SpecialKey KeyDown) Down _ _ -> pure w { wGain = max 0.5 (wGain w / 1.5) }
  EventKey (Char c) Down _ _
    | c == 'v' || c == 'V' -> pure w { wUseCam = not (wUseCam w) }
    | c == 'k' || c == 'K' -> pure w { wRed = not (wRed w) }
    | c == 'd' || c == 'D' -> pure w { wDelay = not (wDelay w) }
    | c == 'n' || c == 'N' -> pure w { wNoise = not (wNoise w) }
    | c == 's' || c == 'S' -> do saveSvg "webcam_sense_act" env (draw env w); pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 懐中電灯やスマホの画面をカメラに向けて動かそう。首はついてくる？
-- 2. D で 250 ms の遅れを入れ、↑ でゲインを上げると、首が行きすぎてゆれる（05 と同じこと）
-- 3. N でノイズを入れると首がぶるぶるする。ゲインを下げるとどうなる？（反応の速さとのかね合い）
-- 4. K で赤い物を追うモードにして、赤いペンを動かそう。findTarget のしきい値（25）を変えると？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("いちばん明るい所：3×3 の明るい点の重心 (31.5/40, 11.5/30) を見つける", case p of
        Just (x, y) -> near x (31.5 / 40) 1e-12 && near y (11.5 / 30) 1e-12
        Nothing -> False)
  , ("赤い物：白い点ではなく、赤い 2×2 の重心 (6/40, 21/30) を見つける", case pc of
        Just (x, y) -> near x (6 / 40) 1e-12 && near y (21 / 30) 1e-12
        Nothing -> False)
  , ("赤い物がないときは「見つからない」", maybe True (const False) (findTarget (const (90, 90, 90)) w h True))
  , ("画像のまん中 = 首の角度 0、右はし = 視野の半分", near (fst (targetAngles (0.5, 0.5))) 0 1e-15 && near (fst (targetAngles (1, 0.5))) fovPan 1e-15)
  , ("遅れなし：3 秒で首は目標に近づく（誤差 < 0.001 rad）", abs (hPan hd - 0.5) < 1e-3 && abs (hTilt hd + 0.2) < 1e-3)
  , ("遅れ 250 ms・ゲイン 4：首は目標を 20% 以上行きすぎる（最大 " ++ fmtN peak 2 ++ " rad、目標 0.5）", peak > 0.6) ]
  where
    w = 40
    h = 30
    img1 i = let (y, x) = i `divMod` w in if y >= 10 && y <= 12 && x >= 30 && x <= 32 then (250, 250, 250) else (60, 60, 60)
    img2 i = let (y, x) = i `divMod` w in if y >= 20 && y <= 21 && x >= 5 && x <= 6 then (230, 40, 40) else img1 i
    p = findTarget img1 w h False
    pc = findTarget img2 w h True
    hd = foldl' (\d _ -> headStep d (errOf d (0.5, -0.2)) 4 (1 / 60)) (Head 0 0) [1 .. 180 :: Int]
    (_, _, peak) = foldl' (\(d, box, pk) _ -> let (e, box') = lagPush box (errOf d (0.5, 0))
                                                  d' = headStep d e 4 (1 / 60)
                                              in (d', box', max pk (hPan d'))) (Head 0 0, lagNew 15 (0, 0), 0) [1 .. 300 :: Int]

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
