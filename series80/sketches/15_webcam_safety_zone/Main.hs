-- ============================================
-- 80-15 カメラで安全ゾーン 📷 ─ カメラの画像を 64 × 48 の明るさにして、前のコマとの差（フレーム差分）で「動いているところ」を見つける。
-- 画面の右の四角が、ロボット（画面の中の腕）の作業ゾーン。ゾーンの中で動いているマスの割合が増えると減速し、多いと止まる。
-- 動きがなくなっても、1 秒続けて静かになるまでは動き出さない（あわてて再開しない）。カメラが使えないときは、マウスで動かす丸が「人」
-- 操作：C カメラ ⇔ マウス / ↑↓ 差のしきい値 / ← → ゾーンの幅 / S 画面を保存（SVG）/ R 最初から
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
import qualified Data.ByteString as B
import qualified Data.ByteString.Unsafe as BU
gw15, gh15, ng :: Int
gw15 = 64                                     -- ★ 小さくした画像の大きさ
gh15 = 48
ng = gw15 * gh15

camW', camH' :: Int
camW' = 160                                   -- カメラから受け取る大きさ（左右反転ずみ）
camH' = 120

thrs, zws :: [Double]
thrs = [0.04, 0.07, 0.1, 0.15]                -- ★ 「動いた」とみなす明るさの差の候補（0〜1）
zws = [0.25, 0.35, 0.45]                      -- ★ ゾーンの幅の候補（画面の幅に対する割合）

fSlow, fStop :: Double
fSlow = 0.01                                  -- ★ 減速を始める割合
fStop = 0.03                                  -- ★ 止まる割合

quietN :: Int
quietN = 60                                   -- ★ 再開までの静かなコマ数

-- ロボット：速さ（0〜1）、止まっているか、静かなコマ数、腕の角度
data Rob = Rob { rSpeed :: !Double, rStopped :: !Bool, rQuiet :: !Int, rAng :: !Double }

type Img = U.Vector Double                    -- 64 × 48 の明るさ（0〜1）、左上から

data World = World
  { wCam     :: Maybe Camera
  , wUseCam  :: !Bool
  , wCamOk   :: !Bool
  , wPrev    :: Maybe Img
  , wCur     :: !Img
  , wMotion  :: !Img                          -- 動いたところの残り（だんだん消える）
  , wTh, wZw :: !Int
  , wRob     :: !Rob
  , wF       :: !Double
  , wHist    :: Seq.Seq (Double, Double)       -- (割合, 速さ) の記録（600 コマ）
  , wBlob    :: !V2
  , wTest    :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "80-15 Webcam safety zone" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      cam <- startCamera camW' camH'
      pure world0 { wCam = Just cam, wUseCam = True, wTest = selfTest }
  , skStep  = step
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World Nothing False False Nothing (U.replicate ng 0) (U.replicate ng 0) 1 1 newRob 0 Seq.empty (0.3, 0.5) []

newRob :: Rob
newRob = Rob 1 False 0 0

-- [左, 上, 右, 下]（0〜1）
zoneRect :: Int -> (Double, Double, Double, Double)
zoneRect wi = (1 - 0.04 - at' zws wi 0.35, 0.25, 1 - 0.04, 0.95)

-- 合成画像：うすい模様の壁 + 人の丸（明るい）
synthFrame :: Double -> Double -> Img
synthFrame bx by = U.generate ng $ \i ->
  let (y, x) = i `divMod` gw15
      u = (i2d x + 0.5) / i2d gw15
      v = (i2d y + 0.5) / i2d gh15
  in 0.3 + 0.05 * sin (u * 20) * cos (v * 14) + (if hypot ((u - bx) * 1.33) (v - by) < 0.14 then 0.5 else 0)

-- カメラ → 64 × 48 の明るさ（0〜1）。いちばん近い画素を拾う。映像が来ていなければ Nothing
grabGray :: Bool -> B.ByteString -> Maybe Img
grabGray live fr
  | not live || B.length fr < camW' * camH' * 3 = Nothing
  | otherwise = Just $ U.generate ng $ \i ->
      let (y, x) = i `divMod` gw15
          q = (min (camH' - 1) (floorI ((i2d y + 0.5) * i2d camH' / i2d gh15)) * camW' + min (camW' - 1) (floorI ((i2d x + 0.5) * i2d camW' / i2d gw15))) * 3
          b k = fromIntegral (BU.unsafeIndex fr (q + k)) :: Double
      in (b 0 + b 1 + b 2) / 765

-- 前のコマとの差（1 = 動いた）
frameDiff :: Maybe Img -> Maybe Img -> Double -> Img
frameDiff (Just a) (Just b) thr = U.zipWith (\p q -> if abs (p - q) > thr then 1 else 0) a b
frameDiff _ _ _ = U.replicate ng 0

-- ゾーンの中で動いたマスの割合（0〜1）
zoneFrac :: Img -> (Double, Double, Double, Double) -> Double
zoneFrac mask (z0, z1, z2, z3) =
  let (c, n) = U.ifoldl' (\(!c', !n') i m ->
                 let (y, x) = i `divMod` gw15
                     u = (i2d x + 0.5) / i2d gw15
                     v = (i2d y + 0.5) / i2d gh15
                 in if u >= z0 && u <= z2 && v >= z1 && v <= z3 then (c' + m, n' + 1) else (c', n')) (0, 0 :: Int) mask
  in if n > 0 then c / i2d n else 0

-- 割合が増えるほど遅く
speedFor :: Double -> Double
speedFor f = if f >= fStop then 0 else if f <= fSlow then 1 else 1 - (f - fSlow) / (fStop - fSlow)

-- ★ 止まったら、quietN コマ続けて静か（f ≤ fSlow）になるまで止まったまま
robStep :: Double -> Rob -> Rob
robStep f r0 =
  let r1 = if f >= fStop then r0 { rStopped = True, rQuiet = 0 } else r0
      r2 = if rStopped r1
             then let q = if f <= fSlow then rQuiet r1 + 1 else 0 in r1 { rQuiet = q, rStopped = not (q >= quietN) }
             else r1
      want = if rStopped r2 then 0 else speedFor f
      sp = if want < rSpeed r2 then want else min want (rSpeed r2 + 0.02)   -- 止まるのはすぐ、速くなるのはゆっくり
  in r2 { rSpeed = sp, rAng = rAng r2 + 0.03 * sp }

-- 画像を置く場所
vx, vy, vw, vh :: Float
vx = 40
vy = 110
vw = 640
vh = 480

step :: Env -> Float -> World -> IO World
step env _ w0 = do
  (live, fr) <- case wCam w0 of
    Just c | wUseCam w0 -> do { l <- camLive c; f <- if l then cameraFrame c else pure B.empty; pure (l, f) }
    _ -> pure (False, B.empty)
  let grabbed = if wUseCam w0 then grabGray live fr else Nothing
      (mx, my) = mouseP env
      fc = i2d (envFrame env)
      blob = case grabbed of
        Just _ -> wBlob w0
        Nothing -> if mx > vx && mx < vx + vw && my > vy && my < vy + vh
                     then (realToFrac ((mx - vx) / vw), realToFrac ((my - vy) / vh))
                     else (0.5 + 0.42 * sin (fc * 0.03), 0.6 + 0.2 * sin (fc * 0.05))
      cur = maybe (synthFrame (fst blob) (snd blob)) id grabbed
      mask = frameDiff (Just cur) (wPrev w0) (at' thrs (wTh w0) 0.07)
      motion = U.zipWith (\m o -> max m (o * 0.85)) mask (wMotion w0)
      f = zoneFrac mask (zoneRect (wZw w0))
      rob = robStep f (wRob w0)
      h0 = wHist w0 Seq.|> (f, rSpeed rob)
      hist = if Seq.length h0 > 600 then Seq.drop 1 h0 else h0
  pure w0 { wCamOk = maybe False (const True) grabbed, wPrev = Just cur, wCur = cur, wMotion = motion, wF = f, wRob = rob, wHist = hist, wBlob = blob }

draw :: Env -> World -> Picture
draw env w = view env
  [ navyBoard env
  , hudTitle env "Webcam safety zone: frame differencing spots motion; the robot slows or stops"
      "C camera / mouse   Up/Down difference threshold   <- -> zone width   S save (SVG)   R start over   (without a camera, the mouse moves the circle = person)"
  , Translate (vx + vw / 2) (vy + vh / 2) (Scale 1 (-1) (pixelImage gw15 gh15 (vw / i2f gw15) pixel))
  , if rStopped rob then Pictures [hazardRect zx zy zw 10 (col amb) 10 False, hazardRect zx (zy + zh - 10) zw 10 (col amb) 10 False] else Blank
  , Color (col (if rStopped rob then amb else grn))
      (if rStopped rob then frameTL 3 zx zy zw zh
       else Pictures [dashLine 3 zx zy (zx + zw) zy 10 6, dashLine 3 zx (zy + zh) (zx + zw) (zy + zh) 10 6, dashLine 3 zx zy zx (zy + zh) 10 6, dashLine 3 (zx + zw) zy (zx + zw) (zy + zh) 10 6])
  , Color (col ink) (Pictures [lineW 12 (bx, by) j1, lineW 8 j1 (fst j1 + 80 * cos a2, snd j1 + 80 * sin a2)])
  , Color (col dimc) (rectTL (bx - 22) (by - 6) 44 26)
  , if wCamOk w then Blank else Color (col lilac) (ringAt (vx + f2 (fst (wBlob w)) * vw) (vy + f2 (snd (wBlob w)) * vh) (0.28 * vh) 2)
  , note (if wCamOk w then "Camera image (yellow = moved)" else "No camera: synthetic image (purple circle = person, move it with the mouse)") vx (vy + vh + 24) dimc 14
  , note "Box = work zone (green dashes = robot moving, yellow stripes = stopped)" vx (vy + vh + 46) dimc 14
  -- ---- 右：割合と速さ
  , panelBox rx 110 510 170
  , note ("moving cells in the zone = " ++ fmtN (wF w * 100) 1 ++ "%") (rx + 16) 142 ink 16
  , note ("robot speed " ++ show (jsRound (rSpeed rob * 100)) ++ "%   " ++ (if rStopped rob then "stopped (quiet " ++ show (rQuiet rob) ++ " / " ++ show quietN ++ " frames)" else "moving"))
      (rx + 16) 172 (if rStopped rob then amb else grn) 15
  , note ("slows from " ++ jsNum (fSlow * 100) ++ "%, stops at " ++ jsNum (fStop * 100) ++ "%   threshold " ++ jsNum (at' thrs (wTh w) 0)) (rx + 16) 202 dimc 14
  , note ("zone width " ++ show (jsRound (at' zws (wZw w) 0 * 100)) ++ "%   " ++ (if wCamOk w then "camera" else "mouse")) (rx + 16) 226 dimc 14
  , plotAxes g "last 10 s" "moving share (blue), robot speed x 0.2 (green)" [] [fSlow, fStop, 0.2]   -- 0 は 0.01 と重なるので書かない
  , Color (col amb) (dashLine 1 (gx g) (gY g fStop) (gx g + gw g) (gY g fStop) 5 4)
  , drawCurve g (map fst hs) sky 2
  , drawCurve g (map ((* 0.2) . snd) hs) grn 2
  , note "Frame differencing sees only motion:" rx 600 dimc 14
  , note "a person standing still is invisible" rx 624 dimc 14
  , note "-> real robots also use distance sensors" rx 648 dimc 14
  , drawSelfTest env (wTest w) ]
  where
    rob = wRob w
    (z0, z1, z2, z3) = zoneRect (wZw w)
    zx = vx + f2 z0 * vw
    zy = vy + f2 z1 * vh
    zw = f2 (z2 - z0) * vw
    zh = f2 (z3 - z1) * vh
    bx = zx + zw / 2
    by = zy + zh - 20
    ang = f2 (rAng rob)
    a1 = negate pi / 2 + 0.7 * sin ang
    j1 = (bx + 110 * cos a1, by + 110 * sin a1)
    a2 = a1 + 0.9 * sin (ang * 1.7) - 0.6
    rx = 730
    g = G (rx + 40) 330 470 200 0 600 0 0.2
    hs = toList (wHist w)
    (ar, ag, ab) = amb
    pixel i j =
      let k = j * gw15 + i
          gv = f2 (outAt (wCur w) k) * 255
          m = f2 (outAt (wMotion w) k)
      in (fromIntegral (c8 (gv * (1 - m) + ar * m)), fromIntegral (c8 (gv * (1 - m) + ag * m)), fromIntegral (c8 (gv * (1 - m) + ab * m * 0.3)))

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (SpecialKey KeyUp) Down _ _ -> pure w { wTh = min (length thrs - 1) (wTh w + 1) }
  EventKey (SpecialKey KeyDown) Down _ _ -> pure w { wTh = max 0 (wTh w - 1) }
  EventKey (SpecialKey KeyRight) Down _ _ -> pure w { wZw = min (length zws - 1) (wZw w + 1) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure w { wZw = max 0 (wZw w - 1) }
  EventKey (Char c) Down _ _
    | c == 'c' || c == 'C' -> pure w { wUseCam = not (wUseCam w) && maybe False (const True) (wCam w), wPrev = Nothing }
    | c == 's' || c == 'S' -> saveSvg "webcam_safety_zone" env (draw env w) >> pure w
    | c == 'r' || c == 'R' -> pure w { wRob = newRob, wHist = Seq.empty, wPrev = Nothing, wMotion = U.replicate ng 0 }
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. カメラの前でゆっくり手を動かすと？ 速く動かすと？ しきい値（↑↓）で何が変わる？
-- 2. ゾーンの中でじっと止まってみよう。ロボットはどうなる？（フレーム差分の弱点）
-- 3. ★ quietN を 0 にすると、止まる・動くがパタパタ切りかわる。なぜ待つのがよい？
-- 4. 部屋の明かりがちらつくと、何が起きるだろう？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let a = synthFrame 0.3 0.5
      b = synthFrame 0.3 0.5
      zr = zoneRect 1
      dif p q = frameDiff (Just p) (Just q) 0.07
      -- 人（丸）が横から作業ゾーンへ歩いて入る
      (r1, _, stopAt) = foldl' (\(r, prev, sa) k ->
                          let cur = synthFrame (0.2 + i2d k * 0.022) 0.6
                              r' = robStep (zoneFrac (dif cur prev) zr) r
                          in (r', cur, if rStopped r' && sa < 0 then k else sa)) (newRob, synthFrame 0.2 0.6, -1) [1 .. 30 :: Int]
      still = synthFrame (0.2 + 30 * 0.022) 0.6
      (_, back) = foldl' (\(r, bk) k -> let r' = robStep (zoneFrac (dif still still) zr) r in (r', if not (rStopped r') && bk < 0 then k else bk)) (r1, -1) [1 .. 120 :: Int]
      fs = [ i2d i * 0.002 | i <- [0 .. 100 :: Int] ]
      okS = and [ let s = speedFor v in s >= 0 && s <= 1 && (i == 0 || s <= speedFor (at' fs (i - 1) 0)) | (i, v) <- zip [0 ..] fs ] && speedFor fStop == 0
      fr = zoneFrac (dif (synthFrame 0.1 0.1) (synthFrame 0.9 0.9)) (0, 0, 1, 1)
  in [ ("同じ画像どうしの差は 0（動いたマスなし）", zoneFrac (dif a b) (0, 0, 1, 1) == 0)
     , ("人（丸）が横から作業ゾーンへ歩いて入ると、ロボットは止まる（速さ 0）", stopAt > 0 && rSpeed r1 == 0)
     , ("動きがなくなると、ちょうど " ++ show quietN ++ " コマ（1 秒）静かになってから動き出す", back == quietN)
     , ("割合が増えるほど速さは下がる（0〜1、止まる割合で 0）", okS)
     , ("動いたマスの割合は 0〜1、丸が 2 か所で変わった分だけ（全体の 10% 未満）", fr > 0 && fr < 0.1) ]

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
