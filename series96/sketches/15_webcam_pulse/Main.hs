-- ============================================
-- 15 カメラで脈波をさがす ─ 心臓が打つたびに皮膚の血液の量がわずかに変わり、顔の色（とくに緑）がごくわずかに明るくなったり暗くなったりする。
-- 枠の中の緑の明るさの平均を時系列にし、20 Hz にならして 0.7〜3 Hz（42〜180 回/分）だけ通し、スペクトルのいちばん高い山をさがす。
-- カメラが使えないときは、脈のある合成映像（顔の模型。緑が ± 0.4 % ゆれる）で同じ計算をする。C で切りかえ。
-- 学習用・医療用ではありません。出てくる数字は正確ではなく、体調の判断には使えません
-- 📷 カメラを使います（ffmpeg で読む。画像はこのプログラムの中だけで使い、どこにも送らず、保存もしない）
-- C カメラ ／ 合成映像　↑↓ 合成映像の脈の速さ　E 色の変化を 50 倍にして見せる（合成映像）　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Control.Monad.ST (runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl')
import qualified Data.ByteString as B
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Int (Int32)
import Data.Word (Word32, Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

fsU15, pulse15, noise15, bandLo, bandHi :: Double
fsU15 = 20                                    -- ★ ならしたあとのサンプリング周波数（Hz）
pulse15 = 0.004                               -- ★ 合成映像：緑のゆれの大きさ（割合）
noise15 = 2.0                                 -- ★ 合成映像：1 ピクセルあたりの雑音（明るさ 0〜255 の単位）
bandLo = 0.7                                  -- ★ 通す周波数帯（Hz）= 42〜180 回/分
bandHi = 3

nWin15, nFft15, sw15, sh15, cw15, ch15 :: Int
nWin15 = 256                                  -- ★ 解析する点の数（12.8 秒）
nFft15 = 1024                                 -- ★ FFT の長さ（0 を足してのばす）
sw15 = 48                                     -- 合成映像の大きさ（ピクセル）
sh15 = 36
cw15 = 160                                    -- カメラの画像の大きさ（ピクセル）
ch15 = 120

data World = World
  { wCam :: Maybe Camera, wUse :: !Bool, wNo :: !Int, wBytes :: Maybe B.ByteString   -- カメラ、使うか、映像を待っているフレーム数、最新の画像
  , wBpm :: !Double, wBoost :: !Bool, wT :: !Double, wRng, wFrame :: !Word32          -- 合成映像の脈、色を大きく見せるか、時刻、乱数の状態（次の・今の 1 枚の）
  , wTrace :: !(U.Vector (Double, Double)), wG :: Maybe Double, wRes :: Maybe Result }   -- (時刻, 緑の平均) の列、今の値、解析の結果

-- 解析の結果：平均を引いた列、帯を通した列、スペクトル、山の位置（回/分）、山のまわりに集まっているパワーの割合
data Result = Result { rD, rY, rP :: !(U.Vector Double), rBpm, rShare :: !Double }

world0 :: World
world0 = World Nothing True 0 Nothing 72 False 0 (seedOf 1515) (seedOf 1515) U.empty Nothing Nothing

main :: IO ()
main = runSketch (sketch "96-15 Webcam pulse" world0)
  { skBack  = col bgC
  , skStart = \_ -> do
      printSelfTest selfTest
      cam <- startCamera cw15 ch15
      pure world0 { wCam = Just cam }
  , skStep  = step
  , skDraw  = draw
  , skEvent = event }

-- ---------- 合成映像（顔の模型）
pulseShape :: Double -> Double -> Double      -- 脈波の形の模型（基本の波 + 2 倍の波）
pulseShape t bpm = let w = (2 * pi * bpm * t) / 60 in sin w + 0.3 * sin (2 * w + 1.0)

inFace :: Int -> Int -> Bool
inFace x y = ((i2d x - i2d sw15 / 2) / (0.30 * i2d sw15)) ^ (2 :: Int) + ((i2d y - i2d sh15 / 2) / (0.42 * i2d sh15)) ^ (2 :: Int) <= 1

-- 時刻 t の 1 枚の、色 c（0 = 赤、1 = 緑、2 = 青）の (x, y) の明るさ（0〜255）。照明がゆっくりゆれ、顔の緑だけが脈でゆれ、全体に雑音。
-- 乱数は 1 枚に 3 × 画素数 個を「赤・緑・青」の順に使う。状態 s から何番目かがわかるので、必要な画素だけを計算できる
pixel15 :: Word32 -> Double -> Double -> Double -> Int -> Int -> Int -> Double
pixel15 s t bpm amp c x y = base * lum + noise15 * gaussAt s (3 * (y * sw15 + x) + c)
  where
    lum = 1 + 0.02 * sin (2 * pi * 0.1 * t)
    face = inFace x y
    base = case c of
      0 -> if face then 205 else 70
      1 -> if face then 150 * (1 + amp * pulseShape t bpm) else 80
      _ -> if face then 128 else 90

nextFrame :: Word32 -> Word32                 -- 1 枚ぶん（正規乱数 1 つに一様乱数 2 つ）進める
nextFrame s = s + rngStep * fromIntegral (2 * 3 * sw15 * sh15)

roi15 :: Int -> Int -> (Int, Int, Int, Int)   -- はかる枠（まん中）：x0, x1, y0, y1
roi15 w h = (floorI (0.36 * i2d w), ceilI (0.64 * i2d w), floorI (0.30 * i2d h), ceilI (0.62 * i2d h))

roiMean :: Int -> (Int -> Int -> Double) -> Int -> Int -> Double   -- 枠の中の平均（every 画素おき）
roiMean every g w h = meanOf [ g x y | y <- [y0, y0 + every .. y1 - 1], x <- [x0, x0 + every .. x1 - 1] ]
  where (x0, x1, y0, y1) = roi15 w h

synthGreen :: Word32 -> Double -> Double -> Double -> Double       -- 合成映像の 1 枚の、枠の中の緑の平均
synthGreen s t bpm amp = roiMean 1 (pixel15 s t bpm amp 1) sw15 sh15

-- ---------- 解析
-- ばらばらの時刻の値 → 20 Hz の等間隔（直線でつなぐ）。tEnd までの 12.8 秒
resample15 :: U.Vector (Double, Double) -> Double -> U.Vector Double
resample15 tr tEnd = U.unfoldrExactN nWin15 go (0, 0)
  where
    n = U.length tr
    go (!i, !j0) =
      let t = tEnd - i2d (nWin15 - 1 - i) / fsU15
          j = until (\k -> not (k + 1 < n - 1 && fst (U.unsafeIndex tr (k + 1)) < t)) (+ 1) j0
          (t0, g0) = U.unsafeIndex tr j
          (t1, g1) = U.unsafeIndex tr (min (n - 1) (j + 1))
          a = if t1 > t0 then clampv ((t - t0) / (t1 - t0)) 0 1 else 0
      in ((1 - a) * g0 + a * g1, (i + 1, j))

hp15, lp15 :: BQ
hp15 = bqMake HP fsU15 bandLo 0.707
lp15 = bqMake LP fsU15 bandHi 0.707

bandGain :: Double -> Double
bandGain f = bqMag hp15 f fsU15 * bqMag lp15 f fsU15

kLo15, kHi15 :: Int                           -- 0.7〜3 Hz にあたるスペクトルの番号
kLo15 = ceilI (bandLo * i2d nFft15 / fsU15)
kHi15 = floorI (bandHi * i2d nFft15 / fsU15)

-- 平均を引く → 0.7〜3 Hz を通す → ハン窓 → FFT → 帯の中のいちばん高い山（となりの 2 点を使って放物線で細かく）
analyse15 :: U.Vector Double -> Result
analyse15 u = Result d y p (60 * (i2d kb + off) * fsU15 / i2d nFft15) (if tot > 0 then around / tot else 0)
  where
    d = U.map (subtract (meanV u)) u
    y = bqWarm lp15 (bqWarm hp15 d)
    p = periodogram (U.zipWith (*) y (hannWin nWin15)) 0 nFft15 fsU15 U.empty
    part a b = U.slice a (b - a + 1) p
    kb = kLo15 + argMaxV (part kLo15 kHi15)
    tot = U.sum (part kLo15 kHi15)
    (a0, m0, c0) = (ix p (kb - 1), ix p kb, ix p (kb + 1))
    den = a0 - 2 * m0 + c0
    off = if abs den > 1e-30 then clampv (0.5 * (a0 - c0) / den) (-0.5) 0.5 else 0
    around = U.sum (part (max kLo15 (kb - 5)) (min kHi15 (kb + 5)))   -- 山のまわり（± 6 回/分）

-- 13.5 秒ぶんの合成映像（毎秒 30 枚、jitter = 時刻のゆらぎ）を作って解析する
offline15 :: Double -> Double -> Int -> Double -> Result
offline15 bpm amp seed jitter = analyse15 (resample15 (U.fromList (go (0 :: Int) (seedOf seed))) 13.4)
  where go k s | k >= 405 = []
               | otherwise = let t = i2d k / 30 + jitter * (uniAt s 0 - 0.5)
                                 s1 = s + rngStep
                             in (t, synthGreen s1 t bpm amp) : go (k + 1) (nextFrame s1)

prefill15 :: World -> World                   -- 合成映像は、13 秒前からの分を先に作っておく
prefill15 w = w { wTrace = U.fromList (zip ts (zipWith (\s t -> synthGreen s t (wBpm w) pulse15) states ts)), wRng = headOr (wRng w) (drop 400 states), wRes = Nothing }
  where ts = [ wT w - i2d k / 30 | k <- [400, 399 .. 1 :: Int] ]
        states = take 401 (iterate nextFrame (wRng w))

-- ---------- 時間を進める
step :: Env -> Float -> World -> IO World
step env dt w0 = do
  let w = w0 { wT = wT w0 + realToFrac dt }
  live <- case wCam w of
    Just cam | wUse w -> camLive cam >>= \ok -> if ok then Just <$> cameraFrame cam else pure Nothing
    _ -> pure Nothing
  let w1 = case live of
        Just f | wUse w -> w { wNo = 0, wBytes = Just f, wG = Just (roiMean 2 (\x y -> fromIntegral (B.index f (3 * (y * cw15 + x) + 1))) cw15 ch15) }
        _ | wUse w && wNo w < 240 -> w { wNo = wNo w + 1, wBytes = Nothing, wG = Nothing }
          | wUse w -> synthNext (prefill15 w { wUse = False, wBytes = Nothing })   -- 4 秒待っても映像が来なければ、合成映像に切りかえる
          | otherwise -> synthNext w
  pure (measure (envFrame env) w1)
  where
    synthNext w = w { wFrame = wRng w, wRng = nextFrame (wRng w), wG = Just (synthGreen (wRng w) (wT w) (wBpm w) pulse15) }
    measure frame w = case wG w of
      Nothing -> w
      Just g -> let tr = dropOld (wT w - 16) (U.snoc (wTrace w) (wT w, g))
                    w' = w { wTrace = tr }
                in if haveOf w' >= need15 && (frame `mod` 10 == 0 || maybe True (const False) (wRes w)) then w' { wRes = Just $! analyse15 (resample15 tr (wT w)) } else w'
    dropOld t tr = U.drop (min (max 0 (U.length tr - 2)) (U.length (U.takeWhile ((< t) . fst) tr))) tr

need15 :: Double                              -- 解析に必要な長さ（秒）
need15 = i2d nWin15 / fsU15

haveOf :: World -> Double                     -- たまっている長さ（秒）
haveOf w = if U.length (wTrace w) > 2 then wT w - fst (U.head (wTrace w)) else 0

draw :: Env -> World -> Picture
draw env w = view env
  ([ hudTitle env "Pulse wave from a camera: green brightness of the face -> 0.7-3 Hz -> spectral peak"
      ("C: camera / synthetic (now: " ++ (if wUse w then "camera" else "synthetic") ++ ")    Up/Down: synthetic pulse = " ++ showNum (wBpm w) ++ " /min    E: colour change x 50 (" ++ (if wBoost w then "ON" else "OFF")
        ++ ")    S: save    images stay inside this program")
   , panelBox (vx - 1) (vy - 1) (vw + 2) (vh + 2)
   , video
   , Color (col amberC) (frameTL 2 (vx + vw * i2f x0 / 100) (vy + vh * i2f y0 / 100) (vw * i2f (x1 - x0) / 100) (vh * i2f (y1 - y0) / 100))
   , note "measuring frame (put a cheek or forehead here)" vx (vy + vh + 22) amberC
   , note ("mean green = " ++ maybe "-" (`fmtN` 2) (wG w) ++ " (0-255)") vx (vy + vh + 46) dimC
   , note (if wUse w then "camera image" else "synthetic (face model, " ++ show sw15 ++ " x " ++ show sh15 ++ " pixels)") vx (vy + vh + 66) dimC
   , noteS 15 "for learning, not medical" vx (vy + vh + 96) roseC
   , notes vx (vy + vh + 120) 19 dimC
       [ "The number is not accurate. Movement, changing"
       , "light and automatic camera settings easily"
       , "make a wrong peak. Do not use it to judge"
       , "anyone's health." ]
   , drawSelfTest env selfTest ] ++ maybe [noteS 16 ("collecting data... " ++ fmtN (haveOf w) 1 ++ " / " ++ fmtN need15 1 ++ " s") px 200 amberC] charts (wRes w))
  where
    (vx, vy, vw, vh) = (70, 130, 400, 300)
    (x0, x1, y0, y1) = roi15 100 100
    video = case wBytes w of
      Just f | wUse w -> imageTL vx vy vw vh cw15 ch15 (pixelImage cw15 ch15 1 (\x y -> let i = 3 * (y * cw15 + x) in (B.index f i, B.index f (i + 1), B.index f (i + 2))))
      _ | wUse w -> note "waiting for the camera..." (vx + 20) (vy + 40) amberC
        | otherwise -> imageTL vx vy vw vh sw15 sh15 (pixelImage sw15 sh15 1 (\x y -> let c k = pixel15 (wFrame w) (wT w) (wBpm w) pulse15 k x y in (w8 (c 0), w8 (c 1 + (if inFace x y then extra else 0)), w8 (c 2))))
    extra = if wBoost w then 49 * 150 * pulse15 * pulseShape (wT w) (wBpm w) else 0   -- 色の変化を 50 倍に
    px = 560
    pw = 660
    -- 右：時系列とスペクトル
    charts r =
      [ plotAxes gA "time (s, 0 = now)" "mean green in the frame - its mean, evened out to 20 Hz" [-12, -9, -6, -3, 0] [roundPrec 2 (-m1), 0, roundPrec 2 m1]
      , drawTrace gA (rD r) dimC 1.3 0 nWin15 fsU15 (-need15)
      , plotAxes gB "time (s)" "only 0.7-3 Hz (candidate pulse wave)" [-12, -9, -6, -3, 0] [roundPrec 2 (-m2), 0, roundPrec 2 m2]
      , drawTrace gB (rY r) greenC 1.6 0 nWin15 fsU15 (-need15)
      , plotAxes gC "times per minute (= frequency x 60)" "spectrum (highest peak = 1)" [42, 60, 90, 120, 150, 180] [0, 0.5, 1]
      , curveXY gC greenC 2 [ (60 * i2d k * fsU15 / i2d nFft15, min 1.1 (ix (rP r) k / pm)) | k <- [floorI (0.5 * i2d nFft15 / fsU15) .. ceilI (3.34 * i2d nFft15 / fsU15)] ]
      , vLine gC (col amberC) 1.5 (rBpm r)
      , if wUse w then Blank else vLine gC (colA 160 cyanC) 1 (wBpm w)
      , noteS 15 ("spectral peak = " ++ fmtN (rBpm r) 1 ++ " /min" ++ (if wUse w then "" else "   (pulse put into the video = " ++ showNum (wBpm w) ++ " /min)")) px 722 amberC
      , note ("power near the peak (+- 6 /min) = " ++ fmtN (100 * rShare r) 0 ++ " %" ++ (if rShare r < 0.5 then " <- no clear peak: not reliable" else "")) px 746 (if rShare r < 0.5 then roseC else dimC) ]
      where
        biggest = U.foldl' (\m v -> max m (abs v)) 1e-6
        m1 = biggest (rD r)
        m2 = biggest (rY r)
        pm = U.foldl' max 1e-30 (U.slice kLo15 (kHi15 - kLo15 + 1) (rP r))
        gA = graph px 130 pw 110 (-need15) 0 (-1.15 * m1) (1.15 * m1)
        gB = graph px 310 pw 110 (-need15) 0 (-1.15 * m2) (1.15 * m2)
        gC = graph px 490 pw 170 30 200 0 1.1

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just (KC 'c') -> let w' = w { wUse = not (wUse w), wNo = 0, wBytes = Nothing, wTrace = U.empty, wG = Nothing, wRes = Nothing } in pure (if wUse w' then w' else prefill15 w')
  Just KU -> pure (refill w { wBpm = min 150 (wBpm w + 6) })
  Just KD -> pure (refill w { wBpm = max 48 (wBpm w - 6) })
  Just (KC 'e') -> pure w { wBoost = not (wBoost w) }
  Just (KC 's') -> saveSvg "webcam_pulse" env (draw env w) >> pure w
  _ -> pure w
  where refill v = if wUse v then v else prefill15 v

-- ---------- やってみよう ----------
-- 1. 合成映像（C）で ↑↓ を押して脈の速さを変えよう。スペクトルの山は何秒くらいで追いつく？ なぜすぐには変わらない？
-- 2. E を押すと、顔の色のゆれが 50 倍になって見える。ふだんは見えないほど小さい変化だとわかる
-- 3. ★ pulse15 を 0.0005 にすると、山はまだ見つかる？ noise15 を 10 にすると？「集まっているパワー」の数字はどう変わる？
-- 4. カメラで試すときは、顔を動かさず、明るい場所で。手で顔をあおぐと何が起きる？（動きの雑音。03 と同じ）

-- ---- 自己テスト（カメラは使わず、合成映像だけで確かめる）
selfTest :: [(String, Bool)]
selfTest =
  [ ("合成映像から脈の速さを取りもどす：72 → " ++ fmtN (rBpm a) 1 ++ "、96 → " ++ fmtN (rBpm b) 1 ++ " 回/分（どちらも ± 3 以内）", near (rBpm a) 72 3 && near (rBpm b) 96 3)
  , ("映像の時刻が ± 10 ms ばらついても、ならして取りもどせる（84 → " ++ fmtN (rBpm c) 1 ++ " 回/分、± 3 以内）", near (rBpm c) 84 3)
  , ("脈を入れない映像では、山のまわりに集まるパワーが小さい（" ++ fmtN (100 * rShare z) 0 ++ " % < 脈あり " ++ fmtN (100 * rShare a) 0 ++ " % の半分）", rShare a > 0.7 && rShare z < 0.5 * rShare a)
  , ("通す帯：1.2 Hz は 0.8 以上、0.1 Hz（照明のゆれ）は 0.05 以下、8 Hz は 0.2 以下", bandGain 1.2 > 0.8 && bandGain 0.1 < 0.05 && bandGain 8 < 0.2 && bandGain 0 < 1e-9)
  , ("枠の平均：どこも 123 の画像なら 123。枠（" ++ show (length box) ++ " ピクセル）は全部、顔の模型の中", near (roiMean 1 (\_ _ -> 123) sw15 sh15) 123 1e-9 && all (uncurry inFace) box && length box > 100)
  , ("1.23 Hz の正弦波（73.8 回/分）→ " ++ fmtN (rBpm s) 2 ++ " 回/分（± 0.5 以内。山の位置を放物線で細かく読む）", near (rBpm s) 73.8 0.5)
  , ("同じ種なら同じ結果、種を変えると雑音が変わる", rBpm a == rBpm (offline15 72 pulse15 15 0) && intHash [rD a] /= intHash [rD (offline15 72 pulse15 99 0)]) ]
  where
    a = offline15 72 pulse15 15 0
    b = offline15 96 pulse15 16 0
    c = offline15 84 pulse15 17 0.02
    z = offline15 72 0 15 0
    (x0, x1, y0, y1) = roi15 sw15 sh15
    box = [ (x, y) | y <- [y0 .. y1 - 1], x <- [x0 .. x1 - 1] ]
    s = analyse15 (resample15 (U.generate 405 (\k -> (i2d k / 30, 150 + sin ((2 * pi * 1.23 * i2d k) / 30)))) 13.4)

-- ==================================================
-- ここから下は「生体信号の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（計測器の画面：暗い緑の地、蛍光の緑の波形、こはく色の合図）
type RGB = (Float, Float, Float)

bgC :: RGB
bgC = (9, 20, 16)                             -- 背景

inkC :: RGB
inkC = (228, 238, 231)                        -- 文字

greenC :: RGB
greenC = (84, 232, 142)

amberC :: RGB
amberC = (255, 186, 66)

cyanC :: RGB
cyanC = (102, 204, 238)

roseC :: RGB
roseC = (255, 112, 104)

dimC :: RGB
dimC = (146, 168, 156)

panelC :: RGB
panelC = (14, 30, 24)

lineC :: RGB
lineC = (44, 74, 62)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- 0〜255 の小数を画素の 1 バイトに
w8 :: Double -> Word8
w8 v = if isNaN v then 0 else fromIntegral (max 0 (min 255 (round v :: Int)))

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

ceilI :: Double -> Int
ceilI v = ceiling (clampv v (-1e15) 1e15)

-- JavaScript の Math.round（.5 は大きいほうへ）
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else foldl' (+) 0 xs / i2d (length xs)

meanV :: U.Vector Double -> Double
meanV v = if U.null v then 0 else U.sum v / i2d (U.length v)

-- いちばん大きい値の番号（同点なら小さい番号）
argMaxV :: U.Vector Double -> Int
argMaxV v = if U.null v then 0 else U.maxIndexBy (\a b -> if a < b then LT else GT) v

-- 配列の i 番目（なければ 0）
ix :: U.Vector Double -> Int -> Double
ix v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

-- 数を書く（小数 d 桁。"-0.00" は "0.00" に）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "-" else "") ++ (if d > 0 then ip ++ "." ++ fp else ip)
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

-- ---- 2 次の IIR フィルタ（バイカッド）。係数は RBJ の式。y[n] = b0·x[n] + b1·x[n−1] + b2·x[n−2] − a1·y[n−1] − a2·y[n−2]
data BQ = BQ { b0, b1, b2, a1, a2 :: !Double }
data Kind = LP | HP | BP | Notch              -- ローパス、ハイパス、バンドパス（山の高さ 1）、ノッチ

bqMake :: Kind -> Double -> Double -> Double -> BQ
bqMake kind fs f0 q = BQ (n0 / d0) (n1 / d0) (n2 / d0) ((-2 * cw) / d0) ((1 - al) / d0)
  where
    w = (2 * pi * f0) / fs
    cw = cos w
    al = sin w / (2 * q)
    d0 = 1 + al
    (n0, n1, n2) = case kind of
      LP -> ((1 - cw) / 2, 1 - cw, (1 - cw) / 2)
      HP -> ((1 + cw) / 2, negate (1 + cw), (1 + cw) / 2)
      BP -> (al, 0, negate al)
      Notch -> (1, -2 * cw, 1)

data Delay = Delay !Int !Double !Double       -- 次の番号と、2 つの記憶

-- 1 サンプルずつ計算（転置直接形 II）。bqRun は 0 から、bqWarm は x[0] がずっと続いていたものとして始める
bqRun, bqWarm :: BQ -> U.Vector Double -> U.Vector Double
bqRun c = bqFrom c 0 0
bqWarm c x = bqFrom c z1 z2 x
  where
    x0 = ix x 0
    y0 = (b0 c + b1 c + b2 c) / (1 + a1 c + a2 c) * x0
    z1 = y0 - b0 c * x0
    z2 = z1 - b1 c * x0 + a1 c * y0

bqFrom :: BQ -> Double -> Double -> U.Vector Double -> U.Vector Double
bqFrom (BQ c0 c1 c2 d1 d2) s1 s2 x = U.unfoldrExactN (U.length x) step (Delay 0 s1 s2)
  where step (Delay i z1 z2) = let v = U.unsafeIndex x i
                                   o = c0 * v + z1
                               in (o, Delay (i + 1) (c1 * v - d1 * o + z2) (c2 * v - d2 * o))

-- 周波数 f での通しやすさ |H(f)|（上と同じ係数から計算）
bqMag :: BQ -> Double -> Double -> Double
bqMag c f fs = sqrt ((nr * nr + ni * ni) / (dr * dr + di * di))
  where
    w = (2 * pi * f) / fs
    nr = b0 c + b1 c * cos w + b2 c * cos (2 * w)
    ni = negate (b1 c * sin w + b2 c * sin (2 * w))
    dr = 1 + a1 c * cos w + a2 c * cos (2 * w)
    di = negate (a1 c * sin w + a2 c * sin (2 * w))

-- ---- 高速フーリエ変換（基数 2。長さは 2 のべき）。X[k] = Σ x[n]·exp(−2πi·kn/N)
fft :: U.Vector Double -> U.Vector Double -> (U.Vector Double, U.Vector Double)
fft re0 im0 = runST $ do
  re <- U.thaw re0
  im <- U.thaw im0
  let n = U.length re0
      -- ビットを逆順にした番号へ並べかえる
      reorder !i !j = when (i < n) $ do
        let next bit k = if k .&. bit /= 0 then next (bit `shiftR` 1) (k `xor` bit) else k `xor` bit
            j' = next (n `shiftR` 1) j
        when (i < j') (M.unsafeSwap re i j' >> M.unsafeSwap im i j')
        reorder (i + 1) j'
      -- 長さ len の変換を、半分の長さの変換 2 つから作る
      stage len = when (len <= n) $ do
        let ang = (-2 * pi) / i2d len
        blocks len (len `shiftR` 1) (cos ang) (sin ang) 0
        stage (len * 2)
      blocks !len !half !wr !wi !i = when (i < n) $ do
        fly half wr wi i 0 1 0
        blocks len half wr wi (i + len)
      fly !half !wr !wi !i !k !cr !ci = when (k < half) $ do
        ur <- M.unsafeRead re (i + k)
        ui <- M.unsafeRead im (i + k)
        pr <- M.unsafeRead re (i + k + half)
        qi <- M.unsafeRead im (i + k + half)
        let vr = pr * cr - qi * ci
            vi = pr * ci + qi * cr
        M.unsafeWrite re (i + k) (ur + vr)
        M.unsafeWrite im (i + k) (ui + vi)
        M.unsafeWrite re (i + k + half) (ur - vr)
        M.unsafeWrite im (i + k + half) (ui - vi)
        fly half wr wi i (k + 1) (cr * wr - ci * wi) (cr * wi + ci * wr)
  reorder 1 0
  stage 2
  (,) <$> U.unsafeFreeze re <*> U.unsafeFreeze im

hannWin :: Int -> U.Vector Double
hannWin n = U.generate n (\i -> 0.5 - 0.5 * cos ((2 * pi * i2d i) / i2d n))

-- x[i0 .. i0+n) に窓 win（空なら窓なし）を掛けたパワースペクトル密度（片側、単位² / Hz）。長さ n/2 + 1、k 番目の周波数は k·fs/n
periodogram :: U.Vector Double -> Int -> Int -> Double -> U.Vector Double -> U.Vector Double
periodogram x i0 n fs win = U.generate (half + 1) (\k -> let r = U.unsafeIndex re k; m = U.unsafeIndex im k in (if k == 0 || k == half then 1 else 2) * (r * r + m * m) / (fs * ws))
  where
    half = n `div` 2
    seg = U.generate n (\i -> ix x (i0 + i))
    (xw, ws) = if U.null win then (seg, i2d n) else (U.zipWith (*) seg win, U.foldl' (\s w -> s + w * w) 0 win)
    (re, im) = fft xw (U.replicate n 0)

-- ---- 値を 1e-6 に丸めた整数の列のハッシュ（FNV-1a 32 ビット）。同じ中身なら同じ数
intHash :: [U.Vector Double] -> Word32
intHash = foldl' (U.foldl' byte4) 0x811c9dc5
  where byte4 h v = let q = fromIntegral (fromIntegral (jsRound (v * 1e6)) :: Int32) :: Word32
                    in foldl' (\g k -> (g `xor` ((q `shiftR` (8 * k)) .&. 255)) * 16777619) h [0 .. 3]

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1、横・たてを対数にするか
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double, glx, gly :: !Bool }

graph :: Float -> Float -> Float -> Float -> Double -> Double -> Double -> Double -> G
graph x y w h x0 x1 y0 y1 = G x y w h x0 x1 y0 y1 False False

unitPos :: Bool -> Double -> Double -> Double -> Float
unitPos lg v a b = d2f (clampv (if lg then log (max v 1e-300 / a) / log (b / a) else (v - a) / (b - a)) (-0.02) 1.02)

gX, gY :: G -> Double -> Float
gX g v = gx g + unitPos (glx g) v (gx0 g) (gx1 g) * gw g
gY g v = gy g + gh g - unitPos (gly g) v (gy0 g) (gy1 g) * gh g

-- 枠・目もりの線・数字・軸の名前（単位つき）
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures [plotPanel g xt yt, plotNames g xl yl xt yt]

plotPanel :: G -> [Double] -> [Double] -> Picture
plotPanel g xt yt = Pictures
  [ Color (col panelC) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Pictures [ vLine g (colA 130 lineC) 1 v | v <- xt ]
  , Pictures [ hLine g (colA 130 lineC) 1 v | v <- yt ]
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

-- 折れ線。gloss の Line は細いので、太さ w のかわりに少しずつずらして重ねる（線分ごとに四角を作るより軽い）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> Pictures [ Translate dx dy (Line pts) | (dx, dy) <- shifts ]
  _ -> Blank
  where shifts | w <= 1.2 = [(0, 0)]
               | w <= 1.7 = [(0, 0), (0.4, 0.6)]
               | otherwise = [(-0.5, -0.5), (0.5, -0.5), (0.5, 0.5), (-0.5, 0.5)]

-- (横の値, たての値) の列を折れ線に
curveXY :: G -> RGB -> Float -> [(Double, Double)] -> Picture
curveXY g c sw ps = Color (col c) (polyline sw [ (gX g x, gY g y) | (x, y) <- ps, isFin y ])

-- 波形：arr[i0 .. i0+n) を、時刻 t0 + k/fs の位置に。点が多いときは画面の 1 列ごとに最小と最大を描く（とがった山を落とさない）
drawTrace :: G -> U.Vector Double -> RGB -> Float -> Int -> Int -> Double -> Double -> Picture
drawTrace g arr c sw i0 n0 fs t0 = Color (col c) (polyline sw (go 0))
  where
    n = max 0 (min n0 (U.length arr - i0))
    per = max 1 (floor (i2f n / (gw g * 1.5))) :: Int
    go k | k >= n = []
         | per == 1 = (x, gY g (U.unsafeIndex arr (i0 + k))) : go (k + 1)
         | otherwise = (x, gY g lo) : (x, gY g hi) : go (k + per)
      where
        x = gX g (t0 + i2d k / fs)
        part = U.slice (i0 + k) (min per (n - k)) arr
        lo = U.foldl' min (1 / 0) part
        hi = U.foldl' max (-1 / 0) part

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

noteS :: Float -> String -> Float -> Float -> RGB -> Picture -- 大きさ sz の文字
noteS sz s x y c = say s x y sz (col c)

notes :: Float -> Float -> Float -> RGB -> [String] -> Picture -- 何行かの説明（行の間隔 lead）
notes x y lead c ls = Pictures [ note s x (y + lead * i2f i) c | (i, s) <- zip [0 ..] ls ]

-- 左上の見出しと操作の説明（幅に合わせて単語の切れ目で折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [say t 30 36 20 (col inkC), notes 30 60 18 dimC (wrapText (envW env - 60) s)]

wrapText :: Float -> String -> [String]
wrapText w = go "" . words
  where
    go cur [] = [cur | not (null cur)]
    go cur (wd : ws)
      | null cur = go wd ws
      | textW (cur ++ " " ++ wd) 14 <= w = go (cur ++ " " ++ wd) ws
      | otherwise = cur : go wd ws

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Pictures [Color (col panelC) (rectTL x y w h), Color (col lineC) (frameTL 1 x y w h)]

-- w × h の画素の絵（1 行目が上）を、左上 (x, y)・大きさ bw × bh に置く（view の中の上下の反転を元にもどす）
imageTL :: Float -> Float -> Float -> Float -> Int -> Int -> Picture -> Picture
imageTL x y bw bh w h pic = Translate (x + bw / 2) (y + bh / 2) (Scale (bw / i2f w) (negate bh / i2f h) pic)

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
drawSelfTest env rs = say (selfTestLine rs) (envW env - 210) (envH env - 14) 14 (col (if all snd rs then greenC else roseC))
