-- ============================================
-- 15 カメラで動きをはかる ─ 前のコマとの差をとると、動いたところだけが残る。その重心を追えば、体に何も付けずに動きの軌跡がはかれる。
-- 手順：160 × 120 の白黒画像 → |いま − 前| がしきい値を超えた点 → その重心 → 30 Hz にそろえて少しならす → 速さ・躍度
-- なめらかさの目安 = √(躍度の RMS ÷ 速さの RMS) ÷ 2π [Hz]。1 つの正弦波で動くなら、その周波数そのもの。小刻みにゆれるほど大きい
-- カメラが使えないときは、動く合成映像（模型）に自動で切りかわる。学習用・医療用ではありません
-- 📷 カメラを使います（ffmpeg で読む。画像はこのプログラムの中だけで使い、どこにも送らず、保存もしない）
-- C カメラ ／ 合成映像　T 合成映像にふるえ（模型）を足す　↑ ↓ しきい値　0 軌跡を消す　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl')
import qualified Data.ByteString as B
import qualified Data.Vector.Unboxed as U
import Data.Maybe (isNothing)
import Data.Int (Int32)
import Data.Word (Word32, Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

pw15, ph15, minPix15 :: Int
pw15 = 160                                    -- 解析する画像の大きさ [ピクセル]
ph15 = 120
minPix15 = 12                                 -- これより動いた点が少なければ「動きなし」

fps15, tremAmp15, tremHz15 :: Double
fps15 = 30                                    -- 1 秒のコマ数
tremAmp15 = 2.5                               -- ★ 合成映像のふるえの模型：大きさ [ピクセル]
tremHz15 = 6                                  -- ★ ふるえの周波数 [Hz]

type Frame = U.Vector Float                   -- 白黒の画像（明るさ 0〜255）
type Pt = (Double, Double)

data World = World
  { wCam :: !(Maybe Camera), wUse :: !Bool, wNo :: !Int, wThr :: !Double, wShake :: !Bool   -- カメラ、使うか、映像を待っているコマ数、しきい値、ふるえ
  , wCur, wPrev :: !(Maybe Frame), wOld :: !Frame, wTrack :: ![Pt], wCen :: !(Maybe Pt), wCount :: !Int     -- いまのコマ、差をとる相手、絵に使った前のコマ、重心の軌跡（古い順）、いまの重心、動いた点の数
  , wK :: !Int, wAcc :: !Double }                                                           -- 合成映像のコマの番号、余った時間

world0 :: World
world0 = World Nothing True 0 28 False Nothing Nothing U.empty [] Nothing 0 0 0

main :: IO ()
main = runSketch (sketch "100-15 Webcam motion" world0)
  { skBack  = col bgC
  , skStart = \_ -> do
      printSelfTest selfTest
      cam <- startCamera pw15 ph15
      pure world0 { wCam = Just cam }
  , skStep  = step
  , skDraw  = draw
  , skEvent = event }

path15 :: Double -> Bool -> Pt                -- 合成映像の中の「手」の中心（t 秒）
path15 t sh = (80 + 48 * sin (2 * pi * 0.30 * t) + a * sin w, 60 + 30 * sin (2 * pi * 0.45 * t + 0.6) + a * cos w)
  where
    a = if sh then tremAmp15 else 0
    w = 2 * pi * tremHz15 * t

back15 :: U.Vector Double                     -- 動かない背景の模様
back15 = U.generate (pw15 * ph15) (\i -> let (y, x) = i `divMod` pw15 in 62 + 16 * sin (i2d x * 0.21) * cos (i2d y * 0.17) + (if y > 92 then 18 else 0))

synth15 :: Int -> Bool -> Frame               -- k コマめの合成映像：背景 + 明るい円 + 雑音（コマごとの種）
synth15 k sh = U.imap px back15
  where
    (cx, cy) = path15 (i2d k / fps15) sh
    s = seedOf (90000 + k)
    px i b = let (y, x) = i `quotRem` pw15
                 q = clampv (11.5 - hypot (i2d x - cx) (i2d y - cy)) 0 1
             in realToFrac (b * (1 - q) + 205 * q + 8 * (uniAt s i - 0.5))

data Acc = Acc !Double !Double !Double !Int

-- 2 枚の差がしきい値を超えた点の重心（差の大きさで重みをつける）と、点の数
motionCentroid :: Frame -> Frame -> Double -> Maybe (Pt, Int)
motionCentroid a b thr = if n >= minPix15 then Just ((sx / sw, sy / sw), n) else Nothing
  where
    Acc sx sy sw n = U.ifoldl' add (Acc 0 0 0 0) (U.zipWith (\p q -> abs (realToFrac p - realToFrac q)) a b)
    add s@(Acc x0 y0 w0 m) i d
      | d > thr = let (y, x) = i `quotRem` pw15 in Acc (x0 + d * i2d x) (y0 + d * i2d y) (w0 + d) (m + 1)
      | otherwise = s

data Kin = Kin { kSp :: !(U.Vector Double), kRms, kHz :: !Double }   -- 速さの列 [ピクセル/s]、その RMS、なめらかさの目安 [Hz]

kinem15 :: [Pt] -> Maybe Kin                  -- 30 Hz の点の列 → 少しならして、速さとなめらかさ
kinem15 pts
  | n < 12 = Nothing
  | otherwise = Just (Kin sp vr (if vr > 0.5 then sqrt (jr / vr) / (2 * pi) else 0))
  where
    n = length pts
    (px, py) = U.unzip (U.fromList pts)
    sm c = U.generate (n - 4) (\i -> foldl' (+) 0 (zipWith (\w k -> w * c U.! (i + k)) [1, 4, 6, 4, 1] [0 ..]) / 16)   -- 両端の 2 点ずつは使わない
    dif a = U.zipWith (\p q -> (q - p) * fps15) a (U.drop 1 a)
    vx = dif (sm px)
    vy = dif (sm py)
    sp = U.zipWith hypot vx vy
    rmsPair a b = sqrt (meanV (U.zipWith (\p q -> p * p + q * q) a b))
    vr = rmsPair vx vy
    jr = rmsPair (dif (dif vx)) (dif (dif vy))

clear15 :: World -> World
clear15 w = w { wTrack = [], wPrev = Nothing, wCen = Nothing }

step :: Env -> Float -> World -> IO World     -- 30 Hz で 1 コマ進める
step _ dt w0
  | acc < 1 / fps15 = pure w0 { wAcc = acc }
  | wUse w = do
      live <- grabCam15 (wCam w)
      pure $! case live of
        Just f -> newFrame f w { wNo = 0 }
        Nothing | wNo w >= 120 -> synthNext (clear15 w { wUse = False, wNo = 0 })            -- 4 秒待っても来なければ合成映像へ
                | otherwise -> w { wNo = wNo w + 1 }
  | otherwise = pure $! synthNext w
  where
    acc = wAcc w0 + min 0.1 (realToFrac dt)
    w = w0 { wAcc = min (acc - 1 / fps15) (1 / fps15) }
    synthNext v = newFrame (synth15 (wK v) (wShake v)) v { wK = wK v + 1 }

grabCam15 :: Maybe Camera -> IO (Maybe Frame) -- カメラ → 160 × 120 の白黒。まだなら Nothing
grabCam15 Nothing = pure Nothing
grabCam15 (Just cam) = do
  ok <- camLive cam
  if not ok then pure Nothing else do
    b <- cameraFrame cam
    let c i = fromIntegral (B.index b i) :: Float
    pure (if B.length b < 3 * pw15 * ph15 then Nothing else Just (U.generate (pw15 * ph15) (\i -> 0.3 * c (3 * i) + 0.59 * c (3 * i + 1) + 0.11 * c (3 * i + 2))))

newFrame :: Frame -> World -> World           -- 新しい 1 コマ：前のコマとの差の重心を、軌跡に足す
newFrame f w = f `seq` case wPrev w of
  Nothing -> w { wCur = Just f, wPrev = Just f, wOld = f }
  Just p ->
    let m = motionCentroid f p (wThr w)
        cen = case m of { Just ((!x, !y), _) -> Just (x, y); Nothing -> wCen w }
        tr = wTrack w ++ maybe [] (: []) cen
    in w { wCur = Just f, wPrev = Just f, wOld = p, wCen = cen, wCount = maybe 0 snd m, wTrack = forceList (drop (length tr - 150) tr) }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Measuring movement with a camera: difference -> centroid -> speed, smoothness"
      ("C: camera / synthetic (now: " ++ (if wUse w then "camera" else "synthetic") ++ ")    T: tremor in the synthetic video (model) " ++ (if wShake w then "ON" else "OFF") ++ "    Up/Down: threshold " ++ showNum (wThr w) ++ "    0: clear the track    S: save    images stay inside this program")
  , panelBox (vx - 1) (vy - 1) (i2f pw15 * sc + 2) (i2f ph15 * sc + 2)
  , case wCur w of
      Just f -> imageTL vx vy (i2f pw15 * sc) (i2f ph15 * sc) pw15 ph15 (paint15 f (wOld w) (wThr w))
      Nothing -> note "waiting for the camera... (synthetic video after 4 s)" (vx + 20) (vy + 40) yelC
  , Color (col yelC) (polyline 2.5 (map px (drop (length (wTrack w) - 90) (wTrack w))))
  , maybe Blank (\c -> let (x, y) = px c in Color (col skyC) (Pictures [ringAt x y 26 3, thickLine 3 (x - 20, y) (x + 20, y), thickLine 3 (x, y - 20) (x, y + 20)])) (wCen w)
  , notes vx (vy + 432 + 24) 19 dimC ["orange = points that changed more than the threshold", "blue = their centroid    yellow = track of the last 3 s"]
  , noteS 15 "for learning, not medical" vx (vy + 432 + 74) redC
  -- 右：位置、速さ、数値
  , plotAxes g1 "" "centroid (pixels): blue = across, orange = down" tk [0, 80, 160]
  , Pictures [ curveXY g1 (col c) 2 [ (i2d (i - n + 1) / fps15, f p) | (i, p) <- zip [0 ..] (wTrack w) ] | (f, c) <- [(fst, skyC), (snd, orgC)] ]
  , plotAxes g2 "time (s), right = now" "speed (pixels/s)" tk [0, 100, 200]
  , maybe (noteS 15 "waiting for movement..." 710 560 dimC) numbers (kinem15 (wTrack w))
  , note ("points that moved: " ++ show (wCount w)) 710 644 dimC
  , notes 710 664 18 dimC ["The centroid of a difference lies halfway between the", "old and the new place, so it is half a frame late.", "Jerk is a third derivative: it makes noise larger,", "so the track is smoothed a little first."]
  , toyNote env, drawSelfTest env selfTest ]
  where
    (vx, vy, sc) = (60, 140, 3.6)
    px (x, y) = (vx + (d2f x + 0.5) * sc, vy + (d2f y + 0.5) * sc)
    n = length (wTrack w)
    tk = [-5, -4 .. 0]
    g1 = graph 720 150 510 130 (-5) 0 0 160
    g2 = graph 720 340 510 150 (-5) 0 0 250
    numbers k = Pictures
      [ curveXY g2 (col grnC) 2 [ (i2d (i - U.length (kSp k) - 1) / fps15, v) | (i, v) <- zip [0 ..] (U.toList (kSp k)) ]
      , noteS 15 ("speed RMS " ++ fmtN (kRms k) 0 ++ " pixels/s (the image is 160 wide)") 710 560 inkC
      , noteS 17 ("smoothness index " ++ fmtN (kHz k) 2 ++ " Hz (smaller = smoother)") 710 588 yelC
      , if wUse w then Blank else note ("distance from the true place in the video: " ++ maybe "-" (\(x, y) -> fmtN (hypot (qx - x) (qy - y)) 1) (wCen w) ++ " pixels") 710 616 skyC ]
    (qx, qy) = path15 ((i2d (wK w) - 1.5) / fps15) (wShake w)

paint15 :: Frame -> Frame -> Double -> Picture   -- 変わった点をオレンジに塗った画像
paint15 f p thr = pixelImage pw15 ph15 1 $ \x y ->
  let i = y * pw15 + x
      a = realToFrac (U.unsafeIndex f i) :: Double
      v = a * 0.7
  in if abs (a - realToFrac (ixF p i a)) > thr then (255, 150, 60) else (w8 (v * 0.9), w8 v, w8 (v * 0.97))
  where ixF q i a = if i < U.length q then U.unsafeIndex q i else realToFrac a

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just (KC 'c') -> pure (clear15 w { wUse = not (wUse w), wNo = 0 })
  Just (KC 't') -> pure (let v = w { wShake = not (wShake w) } in if wUse w then v else clear15 v)
  Just KU -> pure w { wThr = min 90 (wThr w + 4) }
  Just KD -> pure w { wThr = max 4 (wThr w - 4) }
  Just (KC '0') -> pure w { wTrack = [] }
  Just (KC 's') -> saveSvg "webcam_motion" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. C で合成映像にして、T でふるえ（模型）を足そう。軌跡、速さ、なめらかさの目安はどう変わる？
-- 2. ↓ でしきい値を 4 にすると、画面じゅうが「動いた点」になる。なぜ？ ↑ で 90 にすると？
-- 3. カメラの前で手をゆっくり大きく動かそう。頭もいっしょに動くと、重心はどこへ行く？（この方法の弱点）
-- 4. 11 のように「すっと動かす」のと「少しずつ動かす」のとで、なめらかさの目安をくらべよう

-- ---- 自己テスト（合成映像だけを使う）
selfTest :: [(String, Bool)]
selfTest =
  [ ("合成映像：追った重心は、決めた道すじから 5 ピクセル以内（最大 " ++ fmtN worst 1 ++ "、" ++ show (length errs) ++ " コマ）", length errs >= 70 && worst < 5)
  , ("動いていない 2 枚の差では「動きなし」（雑音はしきい値より小さい）", isNothing (motionCentroid a a 28) && isNothing (motionCentroid (U.imap (\i v -> v + (if odd i then 8 else -8)) a) a 28))
  , ("四角が現れたら、その中心 (109.5, 44.5) が重心で、点の数は 200", maybe False (\((x, y), n) -> near x 109.5 1e-6 && near y 44.5 1e-6 && n == 200) (motionCentroid (U.replicate (pw15 * ph15) 0) box 28))
  , ("なめらかさの目安：0.5 Hz の円運動 → " ++ fmtN (hz k1) 3 ++ "、2 Hz → " ++ fmtN (hz k2) 2 ++ " Hz（3 % 以内）", abs (hz k1 / 0.5 - 1) < 0.03 && abs (hz k2 / 2 - 1) < 0.03)
  , ("速さ：半径 30・0.5 Hz の円運動 → 2π·0.5·30 = 94 ピクセル/s（2 % 以内）", abs (maybe 0 kRms k1 / (pi * 30) - 1) < 0.02)
  , ("ふるえ（模型）を足すと、目安が大きくなる（" ++ fmtN calm 2 ++ " → " ++ fmtN shaky 2 ++ " Hz）", shaky > 1.8 * calm && calm > 0.2)
  , ("同じコマは同じ画像、ちがうコマはちがう画像", hashOf 9 == valHash (top 9) && hashOf 9 /= hashOf 10) ]
  where
    frames = [ synth15 k False | k <- [0 .. 75] ]
    errs = [ hypot (x - qx) (y - qy) | (k, p, f) <- zip3 [1 :: Int ..] frames (drop 1 frames), Just ((x, y), _) <- [motionCentroid f p 28], let (qx, qy) = path15 ((i2d k - 0.5) / fps15) False ]
    worst = foldl' max 0 errs
    a = synth15 5 False
    box = U.generate (pw15 * ph15) (\i -> let (y, x) = i `divMod` pw15 in if y >= 40 && y < 50 && x >= 100 && x < 120 then 200 else 0)
    orbit f r = kinem15 [ (80 + r * sin t, 60 + r * cos t) | i <- [0 .. 299 :: Int], let t = 2 * pi * f * i2d i / fps15 ]
    hz = maybe 0 kHz
    k1 = orbit 0.5 30
    k2 = orbit 2 10
    tr sh = hz (kinem15 [ path15 (i2d i / fps15) sh | i <- [0 .. 149 :: Int] ])
    calm = tr False
    shaky = tr True
    top k = U.map realToFrac (U.take 2000 (synth15 k False)) :: U.Vector Double
    hashOf = valHash . top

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

-- JavaScript の Math.round（.5 は大きいほうへ）
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

meanV :: U.Vector Double -> Double
meanV v = if U.null v then 0 else U.sum v / i2d (U.length v)

-- リストの要素を全部、今すぐ計算する
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs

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

-- w × h の画素の絵（1 行目が上）を、左上 (x, y)・大きさ bw × bh に置く（view の中の上下の反転を元にもどす）
imageTL :: Float -> Float -> Float -> Float -> Int -> Int -> Picture -> Picture
imageTL x y bw bh w h pic = Translate (x + bw / 2) (y + bh / 2) (Scale (bw / i2f w) (negate bh / i2f h) pic)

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
