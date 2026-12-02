-- ============================================
-- 77-15 カメラで見て、言葉で指す ─ カメラの画像を 32×24 に小さくし、4×4 画素のパッチ（8×6 = 48 個）に分ける。
-- 各パッチの「キー」= [赤っぽさ, 緑っぽさ, 青っぽさ, 明るさ, 横の位置, 縦の位置]。選んだ単語の「クエリ」を足して内積 → ソフトマックス → 注意の熱マップ。
-- いちばん重みの大きいパッチを指す。単語のクエリは手で決めたもの（学習はしない。おもちゃ版）。カメラが使えないときは合成画像
-- 操作：1〜6 単語をつける ⇔ はずす（赤い 緑の 青い 明るい 左 右）/ ↑↓ 温度 / C カメラ ⇔ 合成画像 / S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', isPrefixOf, sortBy)
import qualified Data.Sequence as Seq
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import qualified Data.ByteString as B
import qualified Data.ByteString.Unsafe as BU
cw, ch, ps15, gW, gH :: Int
cw = 32                                       -- ★ 画像の大きさ
ch = 24
ps15 = 4                                      -- ★ パッチの大きさ
gW = cw `div` ps15
gH = ch `div` ps15

camW', camH' :: Int                           -- カメラから受け取る大きさ（p5.js 版の cap.size(160, 120)）
camW' = 160
camH' = 120

-- ★ 単語のクエリ（キーの 6 つの成分への重み）。（日本語の単語, 画面の英語, クエリ）
words15 :: [(String, String, [Double])]
words15 =
  [ ("赤い", "red", [3, -1.5, -1.5, 0, 0, 0])
  , ("緑の", "green", [-1.5, 3, -1.5, 0, 0, 0])
  , ("青い", "blue", [-1.5, -1.5, 3, 0, 0, 0])
  , ("明るい", "bright", [0, 0, 0, 4, 0, 0])
  , ("左", "left", [0, 0, 0, 0, -3, 0])
  , ("右", "right", [0, 0, 0, 0, 3, 0]) ]

temps :: [Double]
temps = [0.05, 0.1, 0.2, 0.4, 0.8]            -- ★ 温度の候補

data World = World
  { wCam    :: Maybe Camera
  , wUseCam :: !Bool
  , wLive   :: !Bool                          -- カメラの画像を使っているか
  , wOn     :: [Bool]                         -- つけた単語
  , wTIdx   :: !Int
  , wPhase  :: !Double
  , wPx     :: !Vec                           -- いまの画像（32 × 24 × 3、0〜1）
  , wTest   :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "77-15 Webcam grounding" world1)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      cam <- startCamera camW' camH'
      pure world1 { wCam = Just cam, wUseCam = True, wTest = selfTest }
  , skStep  = \_ _ w -> step w
  , skDraw  = draw
  , skEvent = event }

world1 :: World
world1 = World Nothing False False [True, False, False, False, True, False] 2 0 (synthImg 0) []

-- 合成画像：赤い丸が左と右に 1 つずつ、緑・青・明るい白の丸（ゆっくり動く）
synthImg :: Double -> Vec
synthImg ph = U.generate (cw * ch * 3) (\i ->
  let (p, k) = i `divMod` 3
      (y, x) = p `divMod` cw
      u = (i2d x + 0.5) / i2d cw
      v = (i2d y + 0.5) / i2d ch
      c = foldl' (\cc (bx, by, colr) -> if hypot ((u - bx) * i2d cw / i2d ch) (v - by) < 0.11 then colr else cc) [0.42, 0.4, 0.37] blobs
  in at' c k 0)
  where blobs = [ (0.2, 0.55, [0.85, 0.15, 0.12]), (0.78, 0.3, [0.8, 0.2, 0.15]), (0.5, 0.75, [0.15, 0.7, 0.25]), (0.88, 0.78, [0.15, 0.3, 0.85])
                , (0.42 + 0.05 * sin ph, 0.2, [0.97, 0.97, 0.95]) ]

-- カメラ → 32×24（0〜1）。いちばん近い画素を拾う
grabCam :: B.ByteString -> Maybe Vec
grabCam f
  | B.length f < camW' * camH' * 3 = Nothing
  | otherwise = Just (U.generate (cw * ch * 3) (\i ->
      let (p, k) = i `divMod` 3
          (y, x) = p `divMod` cw
          sy = min (camH' - 1) (((2 * y + 1) * camH') `div` (2 * ch))
          sx = min (camW' - 1) (((2 * x + 1) * camW') `div` (2 * cw))
      in i2d (fromIntegral (BU.unsafeIndex f ((sy * camW' + sx) * 3 + k))) / 255))

-- 各パッチのキー（6 つ）
patchKeys :: Vec -> [[Double]]
patchKeys px =
  [ let cells = [ ((gy * ps15 + y) * cw + gx * ps15 + x) * 3 | y <- [0 .. ps15 - 1], x <- [0 .. ps15 - 1] ]
        n = i2d (ps15 * ps15)
        r = sumOf [ vecAt px i | i <- cells ] / n
        g = sumOf [ vecAt px (i + 1) | i <- cells ] / n
        b = sumOf [ vecAt px (i + 2) | i <- cells ] / n
        br = (r + g + b) / 3
    in [r - br, g - br, b - br, br - 0.5, (i2d gx + 0.5) / i2d gW - 0.5, (i2d gy + 0.5) / i2d gH - 0.5]
  | gy <- [0 .. gH - 1], gx <- [0 .. gW - 1] ]

queryOf :: [Bool] -> [Double]
queryOf sel = foldl' (\q (s, (_, _, wq)) -> if s then zipWith (+) q wq else q) [0, 0, 0, 0, 0, 0] (zip sel words15)

attnMap :: [[Double]] -> [Double] -> Double -> [Double]
attnMap keysP q temp =
  let z = [ foldl' (+) 0 (zipWith (*) k q) / temp | k <- keysP ]
      m = maxL z
      e = map (\v -> exp (v - m)) z
      s = sumOf e
  in map (/ s) e

step :: World -> IO World
step w = do
  (live, px) <- case wCam w of
    Just cam | wUseCam w -> do
      l <- camLive cam
      if l then do { f <- cameraFrame cam; pure (maybe (False, Nothing) (\v -> (True, Just v)) (grabCam f)) } else pure (False, Nothing)
    _ -> pure (False, Nothing)
  let ph = wPhase w + 0.02
  pure w { wPhase = ph, wLive = live, wPx = maybe (synthImg ph) id px }

draw :: Env -> World -> Picture
draw env w = view env (
  [ whiteboard env
  , hudTitle env "Webcam grounding: word query . patch key -> attention heat map"
      "1-6 toggle a word   Up/Down temperature   C camera <-> synthetic image   S save (SVG)   (the word queries are hand-made: a toy)" ]
  -- ---- 画像と熱マップ
  ++ [ Color (col (c3 p)) (rectTL (ix + i2f x * sc) (iy + i2f y * sc) (sc + 0.5) (sc + 0.5)) | p <- [0 .. cw * ch - 1], let (y, x) = p `divMod` cw ]
  ++ [ Pictures [ Color (colA (200 * f2 (a / amax)) mred) (rectTL x y cell cell), Color (colA 120 whiteC) (frameTL 1 x y cell cell) ]
     | (p, a) <- zip [0 ..] aa, let x = ix + i2f (p `mod` gW) * cell, let y = iy + i2f (p `div` gW) * cell ]
  ++ [ Color (col whiteC) (ringAt bx by (cell * 0.9) 6), Color (col mblue) (ringAt bx by (cell * 0.9) 3)
     , note (if wLive w then "Camera (mirrored)" else if wUseCam w then "Waiting for the camera (synthetic image for now)" else "Synthetic image (C for the camera)") ix (iy + i2f ch * sc + 22) dimc 14
     , note "Red = attention weight (largest patch = 1)   blue circle = the place it points to" ix (iy + i2f ch * sc + 44) dimc 14
  -- ---- 右：単語とクエリ
     , note "Words of the instruction (1-6)" rx ry ink 14 ]
  ++ [ Pictures [ Color (col (if on then (225, 235, 252) else whiteC)) (rectTL x y 80 34), Color (col (if on then mblue else linec)) (frameTL (if on then 2 else 1) x y 80 34)
                , note (show (i + 1) ++ " " ++ en) (x + 10) (y + 23) (if on then mblue else dimc) 14 ]
     | (i, on, (_, en, _)) <- zip3 [0 :: Int ..] (wOn w) words15, let x = rx + i2f i * 90, let y = ry + 14 ]
  ++ [ note ("Instruction: " ++ (if null ws then "(no words -> every patch gets the same weight)" else unwords ws ++ " thing")) rx (ry + 80) ink 15
     , note "Query q, key k at the pointer" rx (ry + 116) ink 14
     , note "q" (rx + 130) (ry + 134) mblue 14, note "k" (rx + 200) (ry + 134) ink 14 ]
  ++ concat [ [ note nm rx (y + 12) dimc 14, note (fmtN qj 1) (rx + 130) (y + 12) (if qj /= 0 then mblue else dimc) 14, note (fmtN kj 2) (rx + 200) (y + 12) ink 14 ]
            | (j, nm, qj, kj) <- zip4' [0 :: Int ..] ["redness", "greenness", "blueness", "brightness", "x (right +)", "y (down +)"] q (at' keysP best []), let y = ry + 140 + i2f j * 24 ]
  ++ [ note ("Largest weights (temp " ++ jsNum (at' temps (wTIdx w) 0) ++ ")") (rx + 290) (ry + 116) ink 14 ]
  ++ concat [ [ note ("(" ++ show (i `mod` gW) ++ ", " ++ show (i `div` gW) ++ ")") (rx + 290) (y + 12) dimc 14
              , Color (colA 180 mred) (rectTL (rx + 370) (y + 2) (160 * f2 a) 14)
              , note (fmtN a 3) (rx + 376 + 160 * f2 a) (y + 12) dimc 14 ]
            | (r, (a, i)) <- zip [0 :: Int ..] top5, let y = ry + 140 + i2f r * 24 ]
  ++ [ note t rx (ry + 320 + 22 * i2f k) dimc 14 | (k, t) <- zip [0 :: Int ..] (concatMap (wrapText (envW env - rx - 30) 14) tips) ]
  ++ [ drawSelfTest env (wTest w) ])
  where
    ix = 30; iy = 110; sc = 18
    cell = i2f ps15 * sc
    rx = 650; ry = 120
    keysP = patchKeys (wPx w)
    q = queryOf (wOn w)
    aa = attnMap keysP q (at' temps (wTIdx w) 0.2)
    best = argMax aa
    amax = maxL aa
    bx = ix + (i2f (best `mod` gW) + 0.5) * cell
    by = iy + (i2f (best `div` gW) + 0.5) * cell
    c3 p = (f2 (vecAt (wPx w) (p * 3)) * 255, f2 (vecAt (wPx w) (p * 3 + 1)) * 255, f2 (vecAt (wPx w) (p * 3 + 2)) * 255)
    ws = [ en | (on, (_, en, _)) <- zip (wOn w) words15, on ]
    top5 = take 5 (sortBy (\(a, _) (b, _) -> compare b a) (zip aa [0 :: Int ..]))
    tips = [ "weight = softmax(q . k / temperature): attention (03) with the query from words, keys from patches"
           , "\"red\" alone: two red blobs, it hesitates. Adding \"left\" settles it."
           , "Higher temperature spreads the weights: where it points gets vague."
           , "In a real VLA keys and queries are learned and are much longer vectors." ]

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (Char c) Down _ _
    | c >= '1' && c <= '6' -> pure w { wOn = modifyAt (fromEnum c - fromEnum '1') not (wOn w) }
    | c == 'c' || c == 'C' -> pure w { wUseCam = not (wUseCam w) && maybe False (const True) (wCam w) }
    | c == 's' || c == 'S' -> do { saveSvg "webcam_grounding" env (draw env w); pure w }
  EventKey (SpecialKey KeyUp) Down _ _ -> pure w { wTIdx = min (length temps - 1) (wTIdx w + 1) }
  EventKey (SpecialKey KeyDown) Down _ _ -> pure w { wTIdx = max 0 (wTIdx w - 1) }
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 赤い物（ペンのキャップなど）をカメラに映して「赤い」を選ぼう。2 つ映すと、「左」「右」で指し分けられる？
-- 2. 「明るい」だけにして、手で照明をかくすとどう変わる？
-- 3. 温度を 0.05 と 0.8 でくらべよう。熱マップの広がり方は？
-- 4. 新しい単語「暗い」を words15 に足してみよう（クエリは？）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let kp = patchKeys (synthImg 0)
      at sel t = attnMap kp (queryOf sel) t
      cx p = (i2d (p `mod` gW) + 0.5) / i2d gW
      cy p = (i2d (p `div` gW) + 0.5) / i2d gH
      a0 = at [True, False, False, False, True, False] 0.2
      pL = argMax a0
      pR = argMax (at [True, False, False, False, False, True] 0.2)
      pG = argMax (at [False, True, False, False, False, False] 0.2)
      pB = argMax (at [False, False, True, False, False, False] 0.2)
      mx = [ maxL (at [True, False, False, False, True, False] t) | t <- temps ]
  in [ ("注意の重みは 0 以上で、合計 1", all (>= 0) a0 && near (sumOf a0) 1 1e-12)
     , ("合成画像で「赤い 左」は左の赤い丸（0.2, 0.55）、「赤い 右」は右の赤い丸（0.78, 0.3）の近くを指す", hypot (cx pL - 0.2) (cy pL - 0.55) < 0.15 && hypot (cx pR - 0.78) (cy pR - 0.3) < 0.15)
     , ("「緑の」は緑の丸、「青い」は青い丸の近くを指す", hypot (cx pG - 0.5) (cy pG - 0.75) < 0.15 && hypot (cx pB - 0.88) (cy pB - 0.78) < 0.15)
     , ("温度を上げるほど、いちばん大きい重みは小さくなる（広がる）", and (zipWith (<) (drop 1 mx) mx))
     , ("単語なしなら、48 個のパッチがどれも同じ重み 1/48", all (\a -> near a (1 / 48) 1e-12) (at [False, False, False, False, False, False] 0.2)) ]

-- ==================================================
-- ここから下は「VLA の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- 日本語の単語は画面では英語（つなぎの語はローマ字）で書く（glossTok）
-- ==================================================
-- ---- 色と小さな道具（研究室のホワイトボード：白い板、黒っぽいマーカー、青・赤・緑のマーカー）
type RGB = (Float, Float, Float)

bgc, ink, mblue, mred, mgreen, morng, mpurp, dimc, panelc, linec, gridc, whiteC :: RGB
bgc = (250, 250, 246)                         -- 背景（ホワイトボード）
ink = (38, 42, 50)                            -- 文字（黒っぽいマーカー）
mblue = (30, 86, 196)
mred = (210, 52, 44)
mgreen = (46, 160, 86)
morng = (226, 128, 24)
mpurp = (126, 70, 176)
dimc = (112, 118, 128)
panelc = (240, 242, 246)
linec = (196, 202, 212)
gridc = (236, 239, 244)
whiteC = (255, 255, 255)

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

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

f2 :: Double -> Float                         -- 描くときの Float（NaN は 0）
f2 v = if isFin v then realToFrac v else 0

i2f :: Int -> Float
i2f = fromIntegral

i2d :: Int -> Double
i2d = fromIntegral

-- ホワイトボードの薄い方眼（40 ピクセルごと）
whiteboard :: Env -> Picture
whiteboard env = Color (col gridc) (Pictures (
  [ Line [(x, 0), (x, envH env)] | k <- [0 .. floor (envW env / 40) :: Int], let x = 40 * i2f k, x < envW env ] ++
  [ Line [(0, y), (envW env, y)] | k <- [0 .. floor (envH env / 40) :: Int], let y = 40 * i2f k, y < envH env ]))

-- 0〜1 → 白 → 青（注意の重みの色）
heatCol :: Double -> RGB
heatCol v0 = let v = f2 (clampv v0 0 1) in (250 - 220 * v, 250 - 164 * v, 246 - 50 * v)

-- −1〜1 → 赤 ・ 白 ・ 青（符号のある数）
divCol :: Double -> RGB
divCol v0 = let v = f2 (clampv v0 (-1) 1) in
  if v >= 0 then (250 - 220 * v, 250 - 164 * v, 246 - 50 * v) else (250 + 40 * v, 250 + 198 * v, 246 + 202 * v)

-- JavaScript の Math.round（.5 は大きいほうへ）と Math.floor
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

floorI :: Double -> Int
floorI v = if isNaN v || isInfinite v then 0 else floor (clampv v (-1e15) 1e15)

-- Math.max・Math.min と同じく NaN が混じったら NaN
maxN, minN :: Double -> Double -> Double
maxN a b = if isNaN a || isNaN b then 0 / 0 else max a b
minN a b = if isNaN a || isNaN b then 0 / 0 else min a b

-- 角度を −π〜π に（p5.js 版の wrapAng と同じく、2π を引く・足すをくり返す）
wrapAng :: Double -> Double
wrapAng a0
  | not (isFin a0) = a0
  | otherwise = up (down a0)
  where
    down a = if a > pi then down (a - 2 * pi) else a
    up a = if a < -pi then up (a + 2 * pi) else a

-- 平均（空なら 0）
meanOf :: [Double] -> Double
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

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


-- 1 つの並びの Adam：(新しい P, M, V)
adamVec :: Double -> Double -> Double -> Double -> Vec -> Vec -> Vec -> Vec -> (Vec, Vec, Vec)
adamVec c1 c2 lr nb p g m v =
  let gi i = clampv (vecAt g i / nb) (-50) 50
      m' = U.imap (\i mi -> 0.9 * mi + (1 - 0.9) * gi i) m
      v' = U.imap (\i vi -> let q = gi i in 0.999 * vi + (1 - 0.999) * q * q) v
      p' = U.imap (\i pi' -> pi' - (lr * U.unsafeIndex m' i / c1) / (sqrt (U.unsafeIndex v' i / c2) + 1e-8)) p
  in (p', m', v')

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


rndRange :: Double -> Double -> R Double       -- a〜b の一様乱数
rndRange a b = do u <- rnd; pure (a + (b - a) * u)

rndInt :: Int -> R Int                       -- 0〜n−1 の整数（p5.js 版の rndInt(n)）
rndInt n = do u <- rnd; pure (min (n - 1) (floor (u * i2d n)))

-- 並びをまぜる（後ろから、0〜i の番号と入れかえる）
shuffleArr :: [a] -> R [a]
shuffleArr xs0 = go (Seq.fromList xs0) (length xs0 - 1)
  where
    go s i | i <= 0 = pure (foldr (:) [] s)
           | otherwise = do
               j <- rndInt (i + 1)
               let a = Seq.index s i
                   b = Seq.index s j
               go (Seq.update j a (Seq.update i b s)) (i - 1)

-- 別の用事で乱数を使う（p5.js 版の rngPush(s) … rngPop()）：種 s の列で計算して、今の列は進めない
rngLocal :: Int -> R a -> R a
rngLocal s m = R (\g -> (fst (runR m (rngOf s)), g))

-- 長さ n、sc 倍の正規分布の乱数の並び
randArr :: Int -> Double -> R Vec
randArr n sc = fmap U.fromList (replicateR n (fmap (* sc) randn))

type Vec = U.Vector Double

vecAt :: Vec -> Int -> Double                 -- i 番目（はみ出したら 0）
vecAt v i = if i >= 0 && i < U.length v then U.unsafeIndex v i else 0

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
          'σ' -> "s"; 'φ' -> "phi"; 'ψ' -> "psi"; 'ε' -> "eps"; 'γ' -> "gamma"; 'λ' -> "lambda"; 'ᵀ' -> "^T"; '√' -> "sqrt"; '≠' -> "!="; '⁴' -> "^4"; '⇔' -> "<->"; '▶' -> ">"; '「' -> "\""; '」' -> "\""; '（' -> "("; '）' -> ")"; '：' -> ":"; '、' -> ","; '。' -> "."; '　' -> "  "; '⊙' -> "*"; '↑' -> "Up"; '↓' -> "Down"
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

-- 幅 w で折り返す note（行の間は大きさ × 1.3）
noteWrap :: String -> Float -> Float -> Float -> RGB -> Float -> Picture
noteWrap s x y w c sz = Pictures [ note ln x (y + i2f i * max 14 sz * 1.3) c sz | (i, ln) <- zip [0 :: Int ..] (wrapText w (max 14 sz) s) ]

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
panelBox x y w h = Pictures [Color (col panelc) (rectTL x y w h), Color (col linec) (frameTL 1 x y w h)]

-- 左上の見出しと操作の説明（説明は幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (say t 30 38 22 (col ink) : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])

-- p5.js の rotate(a)（y が下向きの画面で、時計回りに a ラジアン）
rotP5 :: Float -> Picture -> Picture
rotP5 a = Rotate (negate (a * 180 / pi))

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

-- 中心 (x, y)、幅 w、高さ h のだ円の枠（太さ wt）
ellipseRing :: Float -> Float -> Float -> Float -> Float -> Picture
ellipseRing x y w h wt = thickPath wt [ (x + w / 2 * cos t, y + h / 2 * sin t) | k <- [0 .. 48 :: Int], let t = i2f k / 48 * 2 * pi ]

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
drawSelfTest env rs = drawSelfTestAt (envW env - 200) (envH env - 14) rs

drawSelfTestAt :: Float -> Float -> [(String, Bool)] -> Picture
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col mgreen else col mred)
