-- ============================================
-- 76-15 カメラの次の瞬間を予測 📷 ─ 32 × 24 に縮めたカメラ画像の「次のコマ」を、直前の動き（コマの差）から直線で予測し、予測の誤差を画像で見せる
-- 予測：次 = いま + k × (いま − 1 つ前)。k はたった 1 個の数で、最近のコマから最小二乗で決める（k = Σ 差・次の差 ÷ Σ 差²、古いコマほど軽く）
-- k = 0 なら「いまのまま」、k = 1 なら「同じ速さで動き続ける」。予測できない動き（急に止まる・向きを変える・現れる）が誤差の画像で光る
-- 操作：C カメラ ⇔ 合成画像（マウスで丸が動く）/ ↑↓ 予測の方法：学んだ k ⇔ k = 0 ⇔ k = 1 / S 保存（SVG）
-- カメラが使えないときは合成画像で動く
-- ============================================
{-# LANGUAGE BangPatterns #-}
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
gw15, gh15, ng15, every15 :: Int
gw15 = 32                                     -- ★ 画像の大きさ（よこ）
gh15 = 24                                     -- ★ 画像の大きさ（たて）
ng15 = gw15 * gh15
every15 = 3                                   -- ★ 何コマごとに 1 枚とるか

decay :: Double
decay = 0.97                                  -- ★ 古いコマを軽くする割合

camW', camH' :: Int
camW' = 160                                   -- カメラから受け取る大きさ（p5.js 版の cap.size(160, 120)）
camH' = 120

modes :: [String]
modes = ["learned k", "k = 0: stay the same", "k = 1: keep moving"]

-- はねる丸：(x, y, vx, vy)
type Blob = (Double, Double, Double, Double)

data World = World
  { wCam     :: Maybe Camera
  , wUseCam  :: !Bool
  , wLive    :: !Bool                         -- 本物のカメラ映像が来ているか
  , wMode    :: !Int
  , wPrev, wCur :: Maybe (U.Vector Double)
  , wPred, wErr :: !(U.Vector Double)
  , wSxy, wSxx, wK :: !Double
  , wErrH, wBaseH :: [Double]
  , wSynthT  :: !Int
  , wBlobs   :: [Blob]
  , wTest    :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "76-15 Webcam next frame" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      cam <- startCamera camW' camH'
      pure world0 { wCam = Just cam, wTest = selfTest }
  , skStep  = step
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = restart (World Nothing True False 0 Nothing Nothing U.empty U.empty 0 0 0 [] [] 0 [] [])

restart :: World -> World
restart w =
  let blobs = withSeed 76 (replicateR 3 (do { x <- rndRange 4 (i2d gw15 - 4); y <- rndRange 4 (i2d gh15 - 4); vx <- rndRange (-0.8) 0.8; vy <- rndRange (-0.6) 0.6; pure (x, y, vx, vy) }))
  in w { wPrev = Nothing, wCur = Nothing, wPred = U.replicate ng15 0, wErr = U.replicate ng15 0, wSxy = 0, wSxx = 0, wK = 0
       , wErrH = [], wBaseH = [], wSynthT = 0, wBlobs = blobs }

-- ---- 合成画像：はねる丸 3 つ（等速なので予測しやすい）+ マウスで動く丸（予測しにくい）
synthFrame :: [Blob] -> Double -> Double -> ([Blob], U.Vector Double)
synthFrame blobs mx my =
  let mv (x0, y0, vx, vy) = let x = x0 + vx
                                y = y0 + vy
                            in (x, y, if x < 3 || x > i2d gw15 - 3 then negate vx else vx, if y < 3 || y > i2d gh15 - 3 then negate vy else vy)
      bs = map mv blobs
      allB = [ (x, y, 2.2) | (x, y, _, _) <- bs ] ++ [(mx, my, 3)]
      f = U.generate ng15 (\q -> let j = q `div` gw15
                                     i = q `mod` gw15
                                     v0 = 0.1 + 0.05 * sin (i2d i * 0.4 + i2d j * 0.3)
                                     v = foldl' (\v' (x, y, r) -> let dx = i2d i + 0.5 - x
                                                                      dy = i2d j + 0.5 - y
                                                                  in v' + 0.8 * exp (negate (dx * dx + dy * dy) / (2 * r * r))) v0 allB
                                 in clampv v 0 1)
  in (bs, f)

-- カメラ → 32 × 24 の明るさ（0〜1）。まだ使えなければ Nothing
grabGray :: Bool -> B.ByteString -> Maybe (U.Vector Double)
grabGray live fr
  | not live || B.length fr < camW' * camH' * 3 = Nothing
  | otherwise = Just (U.generate ng15 (\q ->
      let j = q `div` gw15
          i = q `mod` gw15
          yy = min (camH' - 1) (floorI ((i2d j + 0.5) * i2d camH' / i2d gh15))
          xx = min (camW' - 1) (floorI ((i2d i + 0.5) * i2d camW' / i2d gw15))
          k = (yy * camW' + xx) * 3
          b n = i2d (fromIntegral (B.index fr (k + n)) :: Int)
      in (0.3 * b 0 + 0.59 * b 1 + 0.11 * b 2) / 255))

-- ★ 次 = いま + k (いま − 前)
predictNext :: U.Vector Double -> U.Vector Double -> Double -> U.Vector Double
predictNext cur prev k = U.zipWith (\c p -> clampv (c + k * (c - p)) 0 1) cur prev

-- Σ 差・次の差、Σ 差²
kStats :: U.Vector Double -> U.Vector Double -> U.Vector Double -> (Double, Double)
kStats prev cur nxt = U.foldl' (\(a, b) (p, c, n) -> let d0 = c - p
                                                         d1 = n - c
                                                     in (a + d0 * d1, b + d0 * d0)) (0, 0) (U.zip3 prev cur nxt)

sqErrF :: U.Vector Double -> U.Vector Double -> Double
sqErrF a b = U.foldl' (\s d -> s + d * d) 0 (U.zipWith (-) a b) / i2d ng15

kUse :: World -> Double
kUse w = case wMode w of
  0 -> wK w
  1 -> 0
  _ -> 1

takeFrame :: Env -> Maybe (U.Vector Double) -> World -> World
takeFrame env cam w0 =
  let (mx, my) = mouseP env
      (w1, f) = case (if wUseCam w0 then cam else Nothing) of
        Just g -> (w0, g)
        Nothing -> let (bs, g) = synthFrame (wBlobs w0) (clampv (f2d mx / max 1 (f2d (envW env)) * i2d gw15) 0 (i2d gw15)) (clampv (f2d my / max 1 (f2d (envH env)) * i2d gh15) 0 (i2d gh15))
                   in (w0 { wBlobs = bs, wSynthT = wSynthT w0 + 1 }, g)
      -- 新しいコマが来た：まず予測の答え合わせ、それから k を学ぶ
      w2 = case (wPrev w1, wCur w1) of
        (Just pv, Just cu) ->
          let eh = wErrH w1 ++ [sqErrF f (wPred w1)]
              bh = wBaseH w1 ++ [sqErrF f cu]
              (a, b) = kStats pv cu f
              sxy = decay * wSxy w1 + a
              sxx = decay * wSxx w1 + b
          in w1 { wErr = U.zipWith (-) f (wPred w1)
                , wErrH = if length eh > 200 then drop 1 eh else eh, wBaseH = if length eh > 200 then drop 1 bh else bh
                , wSxy = sxy, wSxx = sxx, wK = if sxx > 1e-9 then clampv (sxy / sxx) (-1) 2 else 0 }
        _ -> w1
      w3 = w2 { wPrev = wCur w2, wCur = Just f }
  in repredict w3

repredict :: World -> World
repredict w = case (wPrev w, wCur w) of
  (Just pv, Just cu) -> w { wPred = predictNext cu pv (kUse w) }
  _ -> w

f2d :: Float -> Double
f2d = realToFrac

step :: Env -> Float -> World -> IO World
step env _ w0
  | envFrame env `mod` every15 /= 0 = pure w0
  | otherwise = do
      (live, fr) <- case wCam w0 of
        Just c -> do { l <- camLive c; f <- if l && wUseCam w0 then cameraFrame c else pure B.empty; pure (l, f) }
        Nothing -> pure (False, B.empty)
      pure (takeFrame env (grabGray live fr) w0 { wLive = live })

draw :: Env -> World -> Picture
draw env w = view env $
  [ tankBg env
  , hudTitle env "Webcam next frame: predict the next frame from the latest motion, and light up what was unpredictable"
      "C camera / synthetic image (mouse moves a blob)   Up/Down prediction method   S save (SVG)" ]
  ++ (case wCur w of
        Just cu -> [ drawPixels gw15 gh15 cu x0 y0 s ink False
                   , drawPixels gw15 gh15 (wPred w) (x0 + gap) y0 s gold False
                   , drawPixels gw15 gh15 (U.map (\v -> clampv (v * 3) (-1) 1) (wErr w)) (x0 + 2 * gap) y0 s ink True ]
        Nothing -> [])
  ++ [ note (if wUseCam w then (if camOk then "now (camera, C: synthetic)" else "now (no camera: synthetic)") else "now (synthetic, mouse blob)") x0 (y0 - 10) ink 14
     , note ("predicted next (" ++ at' modes (wMode w) "" ++ ")") (x0 + gap) (y0 - 10) gold 14
     , note "error (real - pred, x3) red = brighter" (x0 + 2 * gap) (y0 - 10) coral 14
     , panelBox x0 by (gap - 30) 150
     , note ("learned k = " ++ fmtN (wK w) 3) (x0 + 16) (by + 30) gold 16
     , note ("k in use = " ++ fmtN (kUse w) 3 ++ " (Up/Down)") (x0 + 16) (by + 58) ink 14
     , note "k = sum d*d_next / sum d^2 (least sq.)" (x0 + 16) (by + 88) dimc 13
     , note ("1 shot every " ++ show every15 ++ " frames, older x" ++ jsNum decay) (x0 + 16) (by + 112) dimc 13
     , note ("pixels " ++ show gw15 ++ " x " ++ show gh15 ++ " = " ++ show ng15) (x0 + 16) (by + 134) dimc 13
     , plotAxes g "time ->" "prediction error (mean squared pixel error, log10)" [] [-5, -3, -1]
     , drawCurve g (map log10Safe (wBaseH w)) dimc 1.5
     , drawCurve g (map log10Safe (wErrH w)) gold 2.5
     , legend (gx g) (gy g + gh g + 40) [(gold, "chosen prediction"), (dimc, "stay the same (k = 0, for comparison)")]
     , note "Steady motion pulls k toward 1. Stopping or shaking pulls it toward 0" x0 (by + 250) dimc 13
     , drawSelfTest env (wTest w) ]
  where
    camOk = wUseCam w && wLive w
    s = i2f (max 6 (min 12 (floor ((envW env - 140) / 3 / i2f gw15) :: Int)))
    x0 = 40
    y0 = 130
    gap = i2f gw15 * s + 30
    by = y0 + i2f gh15 * s + 30
    g = G (x0 + gap) (by + 20) (max 260 (envW env - x0 - gap - 50)) 130 0 199 (-5) (-1)

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (Char c) Down _ _
    | c == 'c' || c == 'C' -> pure (restart w { wUseCam = not (wUseCam w) })
    | c == 's' || c == 'S' -> saveSvg "webcam_next_frame" env (draw env w) >> pure w
  EventKey (SpecialKey KeyUp) Down _ _ -> pure (repredict w { wMode = (wMode w + 1) `mod` length modes })
  EventKey (SpecialKey KeyDown) Down _ _ -> pure (repredict w { wMode = (wMode w + length modes - 1) `mod` length modes })
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. カメラの前で手を一定の速さで動かすと k はいくつになる？ 手を止めると？
-- 2. 手を左右にふると、誤差の画像はどこが光る？（向きが変わる所は予測できない）
-- 3. every15 を 1 と 6 にすると、学んだ k と誤差はどう変わる？
-- 4. k を画素ごとにちがう数にすると、もっと良く予測できる？ そのとき気をつけることは？（02 の範囲の外）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let c = U.replicate ng15 0.42
      p = predictNext c c 0.7
      f0 = U.generate ng15 (\q -> 0.2 + 0.1 * sin (i2d q))
      f1 = U.imap (\q v -> v + 0.01 * cos (i2d q)) f0
      f2' = U.imap (\q v -> v + 0.01 * cos (i2d q)) f1
      (a, b) = kStats f0 f1 f2'
      (g0, g1, g2) = withSeed 1 $ do
        seedRng 151
        z0 <- replicateR ng15 randn
        let v0 = U.fromList (map (\z -> 0.5 + 0.1 * z) z0)
        z1 <- replicateR ng15 randn
        let v1 = U.zipWith (\v z -> v + 0.05 * z) v0 (U.fromList z1)
        z2 <- replicateR ng15 randn
        let v2 = U.zipWith3 (\v q z -> v + 0.6 * (v - q) + 0.02 * z) v1 v0 (U.fromList z2)
        pure (v0, v1, v2)
      (sa, sb) = kStats g0 g1 g2
      kk = sa / sb
      e k = U.foldl' (\s0 (x2, x1, x0') -> let d = x2 - x1 - k * (x1 - x0') in s0 + d * d) 0 (U.zip3 g2 g1 g0)
      w = restart world0
      (_, sf) = synthFrame (wBlobs w) 5 5
  in [ ("動かない画像なら、予測 = いまの画像そのまま（どんな k でも）", U.all (== 0.42) p && U.all (== 0.42) (predictNext c c 1))
     , ("同じ速さで明るさが変わる画像なら、最小二乗の k = 1（1e-12）", near (a / b) 1 1e-12)
     , ("最小二乗の k：少しでもずらすと誤差が増える（いちばん小さい）", e kk < e (kk + 1e-3) && e kk < e (kk - 1e-3) && abs (kk - 0.6) < 0.1)
     , ("最小二乗の k の誤差 ≤ k = 0 と k = 1 の誤差", e kk <= e 0 && e kk <= e 1)
     , ("合成画像：32 × 24 画素、明るさは 0〜1", U.length sf == ng15 && U.all (\v -> v >= 0 && v <= 1) sf)
     , ("カメラがなくても、画像をとる関数はエラーにならない（null を返す）", case grabGray False B.empty of { Nothing -> True; Just _ -> False }) ]

-- ==================================================
-- ここから下は「世界モデルの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（夢の水槽：深い青緑の水、うすい水色の文字、さんご色と金色）
type RGB = (Float, Float, Float)

bgc, ink, gold, coral, aqua, mint, lilac, rose, dimc, panelc, linec, gridc, redc :: RGB
bgc = (8, 44, 54)                             -- 背景（深い青緑）
ink = (226, 246, 244)                         -- 文字（うすい水色がかった白）
gold = (255, 204, 80)
coral = (255, 120, 100)
aqua = (110, 220, 226)
mint = (140, 232, 172)
lilac = (190, 172, 250)
rose = (250, 150, 190)
dimc = (130, 178, 184)
panelc = (12, 62, 74)
linec = (44, 104, 116)
gridc = (20, 70, 82)
redc = (255, 90, 90)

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

-- いちばん小さい値の番号（同点なら小さい番号。p5.js 版の argMin）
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

rndRange :: Double -> Double -> R Double      -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd

rndInt :: Int -> R Int                        -- 0〜n−1 の整数
rndInt n = fmap (\u -> floorI (u * i2d n)) rnd

-- 標準正規分布（ボックス-ミュラー、u = 1 − rnd() なので log(0) にならない）
randn :: R Double
randn = do
  u0 <- rnd
  v <- rnd
  let u = 1 - u0
  pure (sqrt (-2 * log u) * cos (2 * pi * v))

-- 0〜n−1 から b 個（重なりあり）
randBatch :: Int -> Int -> R [Int]
randBatch n b = replicateR b (rndInt n)

-- n 回くり返して結果を順に集める（1 回ずつ状態を進める）
replicateR :: Int -> R a -> R [a]
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

-- 乱数を使う左たたみ込み（JavaScript の for で状態を書きかえていく計算）
foldlR :: (b -> a -> R b) -> b -> [a] -> R b
foldlR f = go
  where go !acc [] = pure acc
        go !acc (x : xs) = f acc x >>= \a -> go a xs

-- ---- 画素の配列を拡大して描く（0〜1 → 色）。左上 (x, y)、1 画素 = s ピクセル。signed なら + は赤、− は青
drawPixels :: Int -> Int -> U.Vector Double -> Float -> Float -> Float -> RGB -> Bool -> Picture
drawPixels w h px x y s (tr, tg, tb) signed = Pictures
  [ Translate (x + i2f w * s / 2) (y + i2f h * s / 2) (Scale 1 (-1) (pixelImage w h s pixel))
  , Color (col linec) (frameTL 1 x y (s * i2f w) (s * i2f h)) ]
  where
    q v = fromIntegral (c8 v)
    pixel i j =
      let v = f2 (outAt px (j * w + i))
          a = clampF' (abs v) 0 1
          u = clampF' v 0 1
      in if signed
           then (if v > 0 then (q (40 + a * 215), q (50 + a * 70), q (60 + a * 40)) else (q (20 + a * 60), q (50 + a * 170), q (60 + a * 190)))
           else (q (6 + u * (tr - 6)), q (30 + u * (tg - 30)), q (40 + u * (tb - 40)))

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

-- 水槽の背景（上が少し明るい水と、40 ピクセルの格子）
tankBg :: Env -> Picture
tankBg env =
  let w = envW env
      h = envH env
      (r0, g0, b0) = bgc
      bands = [ Color (col (r0 + 10 * (1 - t), g0 + 22 * (1 - t), b0 + 22 * (1 - t))) (rectTL 0 y w 24)
              | k <- [0 .. ceiling (h / 24) :: Int], let y = i2f k * 24, let t = y / max 1 h ]
      grid = [ Line [(x, 0), (x, h)] | k <- [0 .. floor (w / 40) :: Int], let x = i2f k * 40 ]
          ++ [ Line [(0, y), (w, y)] | k <- [0 .. floor (h / 40) :: Int], let y = i2f k * 40 ]
  in Pictures (bands ++ [Color (col gridc) (Pictures grid)])

-- 画面の文字は ASCII だけ（∞ や − などは近い ASCII に直す）
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '∞' -> "inf"; '−' -> "-"; '×' -> "x"; '≈' -> "~"; '≤' -> "<="; '≥' -> ">="; '→' -> "->"; '←' -> "<-"
          '·' -> "."; '…' -> "..."; '✓' -> "OK"; '✗' -> "x"; 'π' -> "pi"; 'α' -> "alpha"; 'β' -> "b"; 'θ' -> "theta"
          'ω' -> "omega"; 'τ' -> "tau"; 'Δ' -> "d"; '°' -> " deg"; '²' -> "^2"; '³' -> "^3"; 'μ' -> "mu"; '±' -> "+-"
          'σ' -> "s"; 'φ' -> "phi"; 'ψ' -> "psi"; 'ε' -> "eps"; 'γ' -> "gamma"; 'λ' -> "lambda"; 'η' -> "eta"
          'Σ' -> "sum "; '√' -> "sqrt"; '≠' -> "!="; '↑' -> "^"; '↓' -> "v"; '≪' -> "<<"; 'Î' -> "I^"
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

-- パネル（p5.js 版の角の丸い長方形）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Color (col panelc) (rectTL x y w h)

-- 左上の見出しと操作の説明（説明は幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (say t 30 38 22 (col ink) : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])

-- 点線の折れ線（太さ wt、線 on、すき間 off ピクセル）
dashPath :: Float -> Float -> Float -> [(Float, Float)] -> Picture
dashPath wt on off pts = Pictures (go 0 (zip pts (drop 1 pts)))
  where
    per = on + off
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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col mint else col redc)
