-- ============================================
-- 84-04 手で描いたような線 ─ 定規で引いたまっすぐな線を、細かい点に分け、なめらかなノイズで少しだけ横にゆらし、
-- 太さを「入り」と「抜き」で細くする。両端は線の向きに少しはみ出させ、同じ線を何回か重ねて描くと鉛筆のスケッチのようになる。
-- ゆれは両端で 0 になる山（sin）をかけているので、はみ出しの分しか端は動かない
-- 操作：↑↓ ゆらぎ / ← → はみ出し / 1〜4 重ね書きの回数 / H 手描き ⇔ 定規 / ドラッグ 線を足す / C 足した線を消す / N 新しい絵 / S 画面を保存
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl', isPrefixOf, sortBy)
import Data.Ord (comparing)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32, Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import Data.IORef (IORef, newIORef, atomicModifyIORef')
import System.IO.Unsafe (unsafePerformIO)
import qualified Data.ByteString as B
import qualified Data.ByteString.Internal as BI
import Foreign.Storable (pokeByteOff)
import Graphics.Gloss.Data.Bitmap (BitmapData)
import Art.Runtime (rememberBitmap)

wobs, overs :: [Double]
wobs = [0, 1.5, 3, 5, 8]                      -- ★ ゆらぎの大きさの候補（ピクセル）
overs = [0, 6, 12, 20]                        -- ★ はみ出しの最大の候補（ピクセル）

pen4 :: Double
pen4 = 2.4                                    -- ★ 線の太さ（いちばん太いところ）

data World = World
  { wWob, wOver, wReps :: !Int
  , wHand  :: !Bool
  , wSeed  :: !Int
  , wLines :: [Seg]                           -- 種から作った静物の線
  , wUser  :: [Seg]                           -- ドラッグで足した線
  , wDrag  :: Maybe (Float, Float)
  , wPic   :: Picture                         -- 絵（設定が変わったときだけ作り直す）
  , wKey   :: String
  , wTest  :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "84-04 Hand-drawn lines" world0)
  { skBack  = col paperc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure (rebuild world0 { wTest = selfTest })
  , skStep  = \_ _ w -> pure (rebuild w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World 2 2 2 True 7 (makeScene 7) [] Nothing Blank "" []

-- 種から、箱と机と窓の線だけでできた静物（まっすぐな線だけ）
makeScene :: Int -> [Seg]
makeScene sd = withSeed sd $ do
  let x0 = 470
      x1 = 1220
  tyo <- rndRange (-30) 30
  let ty = 560 + tyo
  wx <- rndRange (x0 + 40) (x1 - 300)
  let wy = 140                                -- 奥の窓（格子）
      win = concat [ [(wx, wy + k * 90, wx + 260, wy + k * 90), (wx + k * 130, wy, wx + k * 130, wy + 180)] | k <- [0, 1, 2] ]
      boxes x acc = if not (x < x1 - 80) then pure acc else do   -- 机の上の箱：手前の面と、右上へのびる奥行き
        w <- rndRange 60 150
        h <- rndRange 60 260
        d <- rndRange 12 40
        if x + w + d > x1 then pure acc else do
          let front = [ (x, ty, x, ty - h), (x + w, ty, x + w, ty - h), (x, ty - h, x + w, ty - h)
                      , (x, ty - h, x + d, ty - h - d), (x + w, ty - h, x + w + d, ty - h - d), (x + d, ty - h - d, x + w + d, ty - h - d)
                      , (x + w + d, ty - h - d, x + w + d, ty - d), (x + w, ty, x + w + d, ty - d) ]
          shade <- fmap concat (mapM (\k -> do      -- 影の側の縦線
                      u <- rnd
                      pure [ (x + w + d * k / 5, ty - d * k / 5, x + w + d * k / 5, ty - h - d * k / 5) | u < 0.5 ]) [1, 2, 3, 4])
          gap <- rndRange 10 50
          boxes (x + w + d + gap) (acc ++ front ++ shade)
  bx <- boxes (x0 + 30) []
  pure ([(x0, ty, x1, ty), (x0 + 40, ty + 40, x1 - 30, ty + 40)] ++ win ++ bx)

-- 絵（手描きの線を全部）。設定が変わったときだけ作り直す
rebuild :: World -> World
rebuild w =
  let wob = at' wobs (wWob w) 0
      over = at' overs (wOver w) 0
      allL = wLines w ++ wUser w
      key = show (wWob w, wOver w, wReps w, wHand w, wSeed w, length (wUser w))
      one li (x1, y1, x2, y2)
        | not (wHand w) = Color (col ink) (lineW 1.2 (f2 x1, f2 y1) (f2 x2, f2 y2))
        | otherwise = Pictures [ Color (colA (if r == 0 then 235 else 150) ink)
                                   (drawHand (handLine x1 y1 x2 y2 wob over (wSeed w * 1000 + li * 17 + r * 101)) (pen4 * (if r == 0 then 1 else 0.7)))
                               | r <- [0 .. wReps w - 1] ]
  in if key == wKey w then w else w { wKey = key, wPic = Pictures (zipWith one [0 ..] allL) }

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (MouseButton LeftButton) Down _ pos ->
    let p@(mx, _) = toP5 env pos in pure (if mx > 450 then w { wDrag = Just p } else w)
  EventKey (MouseButton LeftButton) Up _ pos ->
    let (mx, my) = toP5 env pos
    in pure $ case wDrag w of
         Just (dx, dy) | hyp (mx - dx) (my - dy) > 10 -> w { wUser = wUser w ++ [(realToFrac dx, realToFrac dy, realToFrac mx, realToFrac my)], wDrag = Nothing }
         _ -> w { wDrag = Nothing }
  EventKey (SpecialKey KeyUp) Down _ _ -> pure w { wWob = min (length wobs - 1) (wWob w + 1) }
  EventKey (SpecialKey KeyDown) Down _ _ -> pure w { wWob = max 0 (wWob w - 1) }
  EventKey (SpecialKey KeyRight) Down _ _ -> pure w { wOver = min (length overs - 1) (wOver w + 1) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure w { wOver = max 0 (wOver w - 1) }
  EventKey (Char c) Down _ _
    | c >= '1' && c <= '4' -> pure w { wReps = fromEnum c - fromEnum '0' }
    | c `elem` "hH" -> pure w { wHand = not (wHand w) }
    | c `elem` "cC" -> pure w { wUser = [] }
    | c `elem` "nN" -> let sd = (wSeed w * 7 + 13) `mod` 10007 in pure w { wSeed = sd, wLines = makeScene sd }
    | c `elem` "sS" -> do { saveSvg "hand_drawn" env (draw env w); pure w }
  _ -> pure w

draw :: Env -> World -> Picture
draw env w = view env
  [ paperBoard env
  , hudTitle env "Hand-drawn lines: split, wobble, and taper the width in and out"
      "Up/Down: wobble   Left/Right: overshoot   1-4: passes   H: hand <-> ruler   drag: add a line   C: clear added lines   N: new scene   S: save"
  -- 右：絵
  , wPic w
  , case wDrag w of
      Just (dx, dy) -> let (mx, my) = mouseP env in Color (col mag) (Line [(dx, dy), (mx, my)])
      Nothing -> Blank
  -- 左：1 本の線のしくみ（拡大図）
  , panelBox bx by 400 330
  , note "How one line is made (zoomed)" (bx + 14) (by + 24) ink 15
  , Color (col teal) (Pictures [ lineW 1 (x, ay) (x + 5, ay) | k <- [0 .. 31 :: Int], let x = ax + 10 * i2f k, x < bxx ])
  , Color (col teal) (Pictures [circleAt ax ay 7, circleAt bxx ay 7])
  , Color (colA 220 ink) (drawHand ex 7)
  , Color (col mag) (Pictures [ circleAt (f2 x) (f2 y) 3.5 | (i, (x, y, _)) <- zip [0 :: Int ..] ex, i `mod` 3 == 0 ])
  , note "dashed = original straight line, dots = split points" (bx + 14) (by + 205) dimc 14
  , note "width: in 0.25x -> middle 1x -> out 0.25x" (bx + 14) (by + 226) dimc 14
  , Color (col linec) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , drawCurveX g [ sin (pi * t) | i <- [0 .. 60 :: Int], let t = i2d i / 60 ] (col ochre) 2 (\i -> i2d i / 60)
  , drawCurveX g [ sin (pi * t) * (2 * vnoise1 (s / 70) 31 - 1 + 0.35 * (2 * vnoise1 (s / 17) 38 - 1)) | i <- [0 .. 60 :: Int], let t = i2d i / 60, let s = t * 320 ] (col mag) 2 (\i -> i2d i / 60)
  , note "yellow = sin(pi t), magenta = sin(pi t) x noise" (bx + 14) (by + 322) dimc 14
  -- 左下：今の設定
  , panelBox bx sy 400 200
  , note ("wobble " ++ jsNum wob ++ " px") (bx + 16) (sy + 32) ink 16
  , note ("overshoot up to " ++ jsNum over ++ " px") (bx + 16) (sy + 60) ink 16
  , note ("passes " ++ show (wReps w) ++ "   " ++ (if wHand w then "hand-drawn" else "ruler (straight)")) (bx + 16) (sy + 88) ink 16
  , note ("lines " ++ show (length (wLines w) + length (wUser w)) ++ " (added " ++ show (length (wUser w)) ++ ")   seed " ++ show (wSeed w)) (bx + 16) (sy + 116) dimc 14
  , note "Wobble reads as habit, overshoot as speed," (bx + 16) (sy + 150) dimc 14
  , note "repeats as hesitation. Too much looks clumsy." (bx + 16) (sy + 170) dimc 14
  , drawSelfTest env (wTest w) ]
  where
    wob = at' wobs (wWob w) 0
    over = at' overs (wOver w) 0
    bx = 30
    by = 110
    sy = 470
    ax = bx + 40
    ay = by + 150
    bxx = bx + 360
    ex = handLine (realToFrac ax) (realToFrac ay) (realToFrac bxx) (realToFrac ay) (wob * 3) (over * 1.5) 31
    g = G (bx + 40) (by + 250) 320 56 0 1 (-1.4) 1.4

-- ---------- やってみよう ----------
-- 1. ゆらぎ 0・はみ出し 0・重ね 1 回で H を切りかえると、定規の線と手描きのちがいは「太さの変化」だけ。それでも手描きに見える？
-- 2. ゆらぎを最大にすると？ どのくらいが「上手な手描き」に見える？
-- 3. ★ handLine の 70（ノイズの波の長さ）を 20 にすると、線の性格はどう変わる？
-- 4. 自分で箱や家をドラッグで描いて、手描きにしてみよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let segs = withSeed 4401 (replicateR 200 (do { a <- rndRange 0 800; b <- rndRange 0 600; c <- rndRange 0 800; d <- rndRange 0 600; pure (a, b, c, d) }))
      runs = [ ((x1, y1, x2, y2), handLine x1 y1 x2 y2 6 12 k) | (k, (x1, y1, x2, y2)) <- zip [0 ..] segs ]
      ends = [ (hypot (p0x - x1) (p0y - y1), hypot (pnx - x2) (pny - y2))
             | ((x1, y1, x2, y2), p) <- runs, let (p0x, p0y, _) = headOr (0, 0, 0) p, let (pnx, pny, _) = lastOr (0, 0, 0) p ]
      endOk = all (\(e1, e2) -> not (e1 > 12 + 1e-9 || e2 > 12 + 1e-9)) ends
      maxEnd = maxL (0 : concat [ [e1, e2] | (e1, e2) <- ends ])
      perps = [ abs (((qx - x1) * (y2 - y1) - (qy - y1) * (x2 - x1)) / hypot (x2 - x1) (y2 - y1)) | ((x1, y1, x2, y2), p) <- runs, (qx, qy, _) <- p ]
      n = length perps
      perpOk = all (\v -> not (v > 6 * 1.35 + 1e-9)) perps
      p0 = handLine 10 20 410 220 0 0 5
      l0 = hypot 400 200
      hs p = concat [ show (jsRound (x * 1e6)) ++ ":" ++ show (jsRound (y * 1e6)) ++ "," | (x, y, _) <- p ]
      nOk = and [ a >= 0 && a <= 1 && abs (a - b) <= 1e-3 | i <- [0 .. 1999 :: Int], let x = i2d i * 0.137 - 50, let a = vnoise1 x 3, let b = vnoise1 (x + 1e-4) 3 ]
      tp = [ t | (_, _, t) <- handLine 0 0 500 0 3 0 2 ]
  in [ ("手描きの線の両端は、元の端から「はみ出し」の最大（12 px）以内（200 本、いちばん遠い " ++ fmtN maxEnd 1 ++ " px）", endOk && maxEnd > 6)
     , ("線からの横のずれは、ゆらぎ × 1.35 以内（" ++ show n ++ " 点）", perpOk && n > 1000)
     , ("ゆらぎ 0・はみ出し 0 なら、点はすべて元の線分の上（1e-9）", length p0 > 20 && all (\(qx, qy, _) -> abs (((qx - 10) * 200 - (qy - 20) * 400) / l0) < 1e-9 && qx >= 10 - 1e-9 && qx <= 410 + 1e-9) p0)
     , ("同じ種なら同じ線、ちがう種ならちがう線", hs (handLine 0 0 300 50 5 10 9) == hs (handLine 0 0 300 50 5 10 9) && hs (handLine 0 0 300 50 5 10 9) /= hs (handLine 0 0 300 50 5 10 10))
     , ("自作のノイズは 0〜1 の中で、なめらか（1e-4 動かして 1e-3 以下の変化）", nOk)
     , ("太さ：両端は細く（0.25 倍）、まん中は 1 倍", near (headOr 0 tp) 0.25 1e-9 && near (lastOr 0 tp) 0.25 1e-9 && near (at' tp (length tp `div` 2) 0) 1 1e-9) ]

-- ==================================================
-- ここから下は「画材の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（画材店：生成りの紙に墨の文字。差し色は OKLCH で同じ明るさ L = 0.52 にそろえた青緑と赤紫）
type RGB = (Float, Float, Float)              -- 画面の色（0〜255）

paperc, ink, teal, mag, ochre, rust, leaf, dimc, panelc, linec :: RGB
paperc = (249, 245, 236)                      -- 背景（生成りの紙）
ink = (27, 26, 31)                            -- 文字（墨）
teal = (17, 120, 120)                         -- 差し色（どちらも OKLab の L = 0.52）
mag = (171, 50, 118)
ochre = (227, 173, 75)
rust = (185, 72, 52)
leaf = (65, 134, 70)
dimc = (104, 97, 87)
panelc = (255, 252, 246)
linec = (214, 206, 190)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- sRGB（0〜1）の色をそのまま画面の色に
colD :: C3 -> Color
colD c = let (r, g, b) = to255 c in makeColorI r g b 255

-- 0〜255 の小数を画素の 1 バイトに
w8 :: Double -> Word8
w8 v = if isNaN v then 0 else fromIntegral (max 0 (min 255 (round v :: Int)))

type Seg = (Double, Double, Double, Double)   -- 線分 (x0, y0, x1, y1)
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

hypot :: Double -> Double -> Double          -- Math.hypot(a, b) と同じ計算（2 つのとき）
hypot a b
  | isInfinite a || isInfinite b = 1 / 0
  | isNaN a || isNaN b = 0 / 0
  | m == 0 = 0
  | otherwise = let p = x / m
                    q = y / m
                    s1 = p * p
                    c1 = s1 - p * p
                    su = q * q - c1
                    s2 = s1 + su
                in sqrt s2 * m
  where x = abs a
        y = abs b
        m = max x y

foldlM' :: Monad m => (b -> a -> m b) -> b -> [a] -> m b
foldlM' f = go
  where go !acc [] = pure acc
        go !acc (x : xs) = f acc x >>= \a -> go a xs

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

-- ---- 自作のなめらかなノイズ（値ノイズ）。格子点ごとに種つきの値を決め、あいだを 3t² − 2t³ でなめらかにつなぐ。値は 0〜1
-- 整数 i と種 s → 0〜1（同じ入力なら必ず同じ値。32 ビットのかけ算とずらしで混ぜる）
hash01 :: Int -> Int -> Double
hash01 i s = hashW (fromIntegral i) (fromIntegral s)

hashW :: Word32 -> Word32 -> Double
hashW i s =
  let t0 = (i * 0x9e3779b1) `xor` ((s + 0x632be5ab) * 0x85ebca6b)
      t1 = (t0 `xor` (t0 `shiftR` 16)) * 0x7feb352d
      t2 = (t1 `xor` (t1 `shiftR` 15)) * 0x846ca68b
  in fromIntegral (t2 `xor` (t2 `shiftR` 16)) / 4294967296

vnoise1 :: Double -> Int -> Double
vnoise1 x s =
  let i = floorI x
      f = x - i2d i
      u = f * f * (3 - 2 * f)
  in (1 - u) * hash01 i s + u * hash01 (i + 1) s

vnoise2 :: Double -> Double -> Int -> Double
vnoise2 x y s =
  let i = floorI x
      j = floorI y
      fx = x - i2d i
      fy = y - i2d j
      u = fx * fx * (3 - 2 * fx)
      v = fy * fy * (3 - 2 * fy)
      h a b = hashW (fromIntegral a `xor` (fromIntegral b * 0x27d4eb2d)) (fromIntegral s)
  in (1 - v) * ((1 - u) * h i j + u * h (i + 1) j) + v * ((1 - u) * h i (j + 1) + u * h (i + 1) (j + 1))

-- ---- 色の計算。sRGB の値は 0〜1。sRGB の「ガンマ」をはずす → 線形の光の量 → OKLab（人の目の感じ方にそろえた色空間）→ OKLCH（明るさ・鮮やかさ・色相）
type C3 = (Double, Double, Double)            -- 色（sRGB・線形・OKLab・OKLCH のどれか）

srgbToLin :: Double -> Double                 -- sRGB の決まった式
srgbToLin c = if c <= 0.04045 then c / 12.92 else ((c + 0.055) / 1.055) ** 2.4

linToSrgb :: Double -> Double
linToSrgb c = if c <= 0.0031308 then 12.92 * c else 1.055 * c ** (1 / 2.4) - 0.055

-- オットソンの式（OKLab、2020）。上の 2 つは公開された行列そのまま。下の 2 つ（逆向き）は上の行列の逆行列を倍精度で計算した値
data M3 = M3 !Double !Double !Double !Double !Double !Double !Double !Double !Double

okM1, okM2, okM2I, okM1I :: M3
okM1 = M3 0.4122214708 0.5363325363 0.0514459929 0.2119034982 0.6806995451 0.1073969566 0.0883024619 0.2817188376 0.6299787005
okM2 = M3 0.2104542553 0.7936177850 (-0.0040720468) 1.9779984951 (-2.4285922050) 0.4505937099 0.0259040371 0.7827717662 (-0.8086757660)
okM2I = M3 0.9999999984505196 0.39633779217376774 0.2158037580607588 1.0000000088817607 (-0.10556134232365633) (-0.0638541747717059) 1.0000000546724108 (-0.08948418209496574) (-1.2914855378640917)
okM1I = M3 4.076741661347994 (-3.3077115904081933) 0.23096992872942793 (-1.2684380040921763) 2.6097574006633715 (-0.3413193963102196) (-0.004196086541837079) (-0.7034186144594495) 1.7076147009309446

mul3 :: M3 -> C3 -> C3
mul3 (M3 a b c d e f g h i) (x, y, z) = (a * x + b * y + c * z, d * x + e * y + f * z, g * x + h * y + i * z)

-- 3 乗根（マイナスもそのまま。C の数学ライブラリの cbrt）
foreign import ccall unsafe "math.h cbrt" cbrt :: Double -> Double

linToOklab :: C3 -> C3
linToOklab c = let (p, q, r) = mul3 okM1 c in mul3 okM2 (cbrt p, cbrt q, cbrt r)

oklabToLin :: C3 -> C3
oklabToLin c = let (p, q, r) = mul3 okM2I c in mul3 okM1I (p * p * p, q * q * q, r * r * r)

rgbToOklab :: C3 -> C3
rgbToOklab (r, g, b) = linToOklab (srgbToLin r, srgbToLin g, srgbToLin b)

oklabToRgb :: C3 -> C3                        -- はみ出しはそのまま（0 未満・1 超もありうる）
oklabToRgb c = let (r, g, b) = oklabToLin c in (linToSrgb r, linToSrgb g, linToSrgb b)

labToLch :: C3 -> C3
labToLch (l, a, b) = let h = atan2 b a * 180 / pi in (l, hypot a b, if h < 0 then h + 360 else h)

lchToLab :: C3 -> C3
lchToLab (l, c, h) = let r = h * pi / 180 in (l, c * cos r, c * sin r)

inGamutE :: Double -> C3 -> Bool
inGamutE e (r, g, b) = all (\v -> v >= negate e && v <= 1 + e) [r, g, b]

inGamut :: C3 -> Bool
inGamut = inGamutE 1e-9

-- 表示できない色は、明るさ L と色相 h を保ったまま鮮やかさ C だけを減らす（二分法）
clipChroma :: C3 -> C3
clipChroma (l0, c0, h) =
  let l = clampv l0 0 1
      ok m = inGamut (oklabToRgb (lchToLab (l, m, h)))
      bisect :: Int -> Double -> Double -> Double
      bisect k lo hi = if k >= 40 then lo else let m = (lo + hi) / 2 in if ok m then bisect (k + 1) m hi else bisect (k + 1) lo m
  in if ok c0 then (l, c0, h) else (l, bisect 0 0 c0, h)

mapC3 :: (Double -> Double) -> C3 -> C3
mapC3 f (a, b, c) = (f a, f b, f c)

lchToRgb :: C3 -> C3
lchToRgb lch = mapC3 (\v -> clampv v 0 1) (oklabToRgb (lchToLab (clipChroma lch)))

to255 :: C3 -> (Int, Int, Int)
to255 (r, g, b) = let f v = jsRound (clampv v 0 1 * 255) in (f r, f g, f b)

hexOf :: C3 -> String
hexOf c = let (r, g, b) = to255 c in '#' : concatMap hex2 [r, g, b]
  where hex2 v = [hexDig (v `div` 16), hexDig (v `mod` 16)]
        hexDig d = "0123456789abcdef" !! max 0 (min 15 d)

relLum :: C3 -> Double                        -- 相対輝度（線形の光の量の重みつき和）
relLum (r, g, b) = 0.2126 * srgbToLin r + 0.7152 * srgbToLin g + 0.0722 * srgbToLin b

contrastRatio :: C3 -> C3 -> Double           -- 1〜21
contrastRatio c1 c2 = let a = relLum c1
                          b = relLum c2
                      in (max a b + 0.05) / (min a b + 0.05)

-- コサイン・パレット：色 = A + B·cos(2π(C·t + D))（各成分ごと、0〜1 に切る）
cosPal :: Double -> C3 -> C3 -> C3 -> C3 -> C3
cosPal t (a0, a1, a2) (b0, b1, b2) (c0, c1, c2) (d0, d1, d2) =
  let f a b c d = clampv (a + b * cos (2 * pi * (c * t + d))) 0 1
  in (f a0 b0 c0 d0, f a1 b1 c1 d1, f a2 b2 c2 d2)

-- ---- 手で描いたような線：まっすぐな線を細かく分け、なめらかなノイズで横にゆらす。ゆれは両端で 0（sin の山）。
-- 両端は線の向きに 0〜over だけはみ出す。各点に (x, y, 太さの倍率)（入りと抜きで細く）
handLine :: Double -> Double -> Double -> Double -> Double -> Double -> Int -> [C3]
handLine x1 y1 x2 y2 wob over sd =
  let len = hypot (x2 - x1) (y2 - y1)
      ux = (x2 - x1) / len
      uy = (y2 - y1) / len
      o1 = over * hash01 1 sd
      o2 = over * hash01 2 sd
      tot = len + o1 + o2
      n = max 8 (ceiling (tot / 5)) :: Int
      pt i = let t = i2d i / i2d n
                 s = negate o1 + t * tot
                 env = sin (pi * t)
                 off = wob * env * (2 * vnoise1 (s / 70) sd - 1 + 0.35 * (2 * vnoise1 (s / 17) (sd + 7) - 1))
                 taper = 0.25 + 0.75 * minimum [1, t / 0.12, (1 - t) / 0.3] ** 0.7
             in (x1 + ux * s - uy * off, y1 + uy * s + ux * off, taper)
  in if not (len > 1e-9) then [(x1, y1, 1), (x2, y2, 1)] else map pt [0 .. n]

-- 太さの変わる線を、左右のふちを結んだ多角形で塗る（gloss の多角形は凸のときだけ正しいので、4 区間ずつの小さな多角形に分ける）
drawHand :: [C3] -> Double -> Picture
drawHand pts w =
  let v = V.fromList pts
      n = V.length v
      side i = let (ax, ay, _) = v V.! max 0 (i - 1)
                   (bx, by, _) = v V.! min (n - 1) (i + 1)
                   (px, py, tp) = v V.! i
                   dx = bx - ax
                   dy = by - ay
                   d0 = hypot dx dy
                   d = if d0 == 0 then 1 else d0
                   hw = w * tp / 2
               in ((f2 (px - dy / d * hw), f2 (py + dx / d * hw)), (f2 (px + dy / d * hw), f2 (py - dx / d * hw)))
      sides = V.generate n side
      chunk a b = let ks = [a .. b] in Polygon (map (fst . (sides V.!)) ks ++ map (snd . (sides V.!)) (reverse ks))
  in if n < 2 then Blank else Pictures [ chunk a (min (n - 1) (a + 4)) | a <- [0, 4 .. n - 2] ]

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
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures . map keepPic

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- 背景（生成りの紙）
paperBoard :: Env -> Picture
paperBoard env = Color (col paperc) (rectTL 0 0 (envW env) (envH env))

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


-- 画素の画像（幅 w × 高さ h、f x y = (赤, 緑, 青) 0〜255）を、左上 (x, y)・幅 dw・高さ dh に置く（p5.js の image）
imageTL :: Float -> Float -> Float -> Float -> Int -> Int -> (Int -> Int -> (Word8, Word8, Word8)) -> Picture
imageTL x y dw dh w h f = Translate (x + dw / 2) (y + dh / 2) (Scale (dw / i2f w) (negate dh / i2f h) (keptBitmap w h f))

-- 作っておいて何コマも使う画像のために、画素のバイト列を覚えておく表（SVG 保存で中身を取り出せるように）
keepTable :: IORef [(BitmapData, B.ByteString)]
keepTable = unsafePerformIO (newIORef [])
{-# NOINLINE keepTable #-}

keptBitmap :: Int -> Int -> (Int -> Int -> (Word8, Word8, Word8)) -> Picture
keptBitmap w h f =
  let bs = BI.unsafeCreate (w * h * 4) $ \ptr ->
        let goY y = when (y < h) (goX y 0 >> goY (y + 1))
            goX y x = when (x < w) $ do
              let (a, b, c) = f x y
                  o = (y * w + x) * 4
              pokeByteOff ptr o a >> pokeByteOff ptr (o + 1) b >> pokeByteOff ptr (o + 2) c >> pokeByteOff ptr (o + 3) (255 :: Word8)
              goX y (x + 1)
        in goY 0
      bd = bitmapDataOfByteString w h (BitmapFormat TopToBottom PxRGBA) bs False
      k = keepBitmap bd bs
  in bs `seq` k `seq` Bitmap k                -- この絵を使うときには、中身がもう覚えられているように

keepBitmap :: BitmapData -> B.ByteString -> BitmapData
keepBitmap bd bs = unsafePerformIO (atomicModifyIORef' keepTable (\m -> (take 400 ((bd, bs) : m), rememberBitmap bd bs)))
{-# NOINLINE keepBitmap #-}

-- 覚えておいた画像を、このコマでも使うと知らせる（SVG 保存のときに中身が見つかるように）
touchBitmap :: BitmapData -> BitmapData
touchBitmap bd = unsafePerformIO (atomicModifyIORef' keepTable (\m -> case lookup bd m of
  Just bs -> ((bd, bs) : take 399 (filter ((/= bd) . fst) m), rememberBitmap bd bs)
  Nothing -> (m, bd)))
{-# NOINLINE touchBitmap #-}

keepPic :: Picture -> Picture
keepPic p = case p of
  Bitmap bd -> let t = touchBitmap bd in t `seq` Bitmap t
  Translate a b q -> Translate a b (keepPic q)
  Scale a b q -> Scale a b (keepPic q)
  Rotate a q -> Rotate a (keepPic q)
  Color c q -> Color c (keepPic q)
  Pictures qs -> Pictures (map keepPic qs)
  _ -> p

-- 画素の列（1 画素 = 赤緑青の 3 バイト、左上から順）の画像
imageVec :: Float -> Float -> Float -> Float -> Int -> Int -> U.Vector Word8 -> Picture
imageVec x y dw dh w h v = imageTL x y dw dh w h (\i j -> let q = 3 * (j * w + i) in (U.unsafeIndex v q, U.unsafeIndex v (q + 1), U.unsafeIndex v (q + 2)))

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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col teal else col rust)
