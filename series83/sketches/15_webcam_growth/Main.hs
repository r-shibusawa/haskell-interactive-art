-- ============================================
-- 83-15 カメラから育てる 📷 ─ カメラの画像を 80 × 60 の明るさにして、明るい部分（しきい値より明るいマス）に、引きつける点をばらまく。
-- 04 の空間コロニゼーションで、下の根もとから枝が育ち、明るい形に向かって伸びていく。顔や手、明るい物をカメラに向けてから、スペースで写す。
-- カメラが使えないときは、マウスでドラッグして明るい形を描く（はじめは、用意した形が入っている）
-- 操作：スペース 今の画像から育て直す / C カメラ ⇔ マウスで描く / ↑↓ 明るさのしきい値 / ← → 点の数 / X 描いた形を消す / S 画像を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns, RankNTypes #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (foldM, forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import qualified Data.IntMap.Strict as IM
import Data.List (foldl', sortBy)
import Data.Ord (comparing)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Int (Int32)
import Data.Word (Word32, Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import qualified Data.ByteString as B
gw15, gh15 :: Int
gw15 = 80                                     -- ★ 小さくした画像の大きさ（横）
gh15 = 60                                     -- ★ 小さくした画像の大きさ（縦）

ths15 :: [Double]
ths15 = [0.35, 0.5, 0.65, 0.8]                -- ★ 「明るい」とみなすしきい値の候補（0〜1）

npts15 :: [Int]
npts15 = [250, 600, 1200]                     -- ★ 引きつける点の数の候補

p15 :: ScP
p15 = ScP { pDi = 90, pDk = 8, pLen = 5, pCap = 4000 }   -- ★ 影響の半径、消える半径、1 回に伸びる長さ、枝の点の上限

-- 描く範囲（左上 x y、幅 w、高さ h）
data Area = Area { arX, arY, arW, arH :: !Double }

data World = World
  { wCam      :: Maybe Camera
  , wUseCam   :: !Bool
  , wTh, wN   :: !Int
  , wPaint    :: !(U.Vector Double)         -- マウスで描いた明るさ
  , wGray     :: !(U.Vector Double)         -- いま育てている元の明るさ
  , wLive     :: Maybe (U.Vector Double)    -- カメラの最新の明るさ（映像が来ているときだけ）
  , wSc       :: !Sc
  , wNOn      :: !Int                       -- 明るいマスの数
  , wSnap     :: !Int                       -- 写した回数（点を置く乱数の種にも使う）
  , wArea     :: !Area
  , wCamFr    :: !Int
  , wFrame    :: !Int
  , wTest     :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "83-15 Growing from the camera" (setup0 1280 800 Nothing []))
  { skBack  = col bgc
  , skStart = \env -> do
      let rs = selfTest
      printSelfTest rs
      cam <- startCamera 160 120
      pure (setup0 (envW env) (envH env) (Just cam) rs)
  , skStep  = stepIO
  , skDraw  = draw
  , skEvent = event }

setup0 :: Float -> Float -> Maybe Camera -> [(String, Bool)] -> World
setup0 width height cam rs =
  let aw = min (realToFrac width - 470) ((realToFrac height - 140) * 4 / 3)
      a = Area 40 100 aw (aw * 3 / 4)
      g = starterShape gw15 gh15
  in regrow g (World cam True 1 1 g g Nothing (makeSC [] [] [] [] p15) 0 0 a 0 0 rs)

-- 用意した形：明るい輪と、2 つの丸（カメラがなくても育つように）
starterShape :: Int -> Int -> U.Vector Double
starterShape w h = U.generate (w * h) $ \i ->
  let x = i `mod` w
      y = i `div` w
      u = i2d x / i2d w
      v = i2d y / i2d h
      r = hypot ((u - 0.5) * 1.33) (v - 0.38)
  in if abs (r - 0.25) < 0.05 || hypot (u - 0.22) (v - 0.25) < 0.08 || hypot (u - 0.8) (v - 0.55) < 0.07 then 0.95 else 0.15

-- カメラ → 80 × 60 の明るさ（0〜1）。本物の映像が来ているときだけ
grabGray :: Maybe Camera -> IO (Maybe (U.Vector Double))
grabGray Nothing = pure Nothing
grabGray (Just cam) = do
  live <- camLive cam
  if not live then pure Nothing else do
    f <- cameraFrame cam
    let (cw, ch) = cameraSize cam
    if B.length f < cw * ch * 3 then pure Nothing else
      let px i = let x = i `mod` gw15
                     y = i `div` gw15
                     sx = min (cw - 1) (floorI ((i2d x + 0.5) * i2d cw / i2d gw15))
                     sy = min (ch - 1) (floorI ((i2d y + 0.5) * i2d ch / i2d gh15))
                 in realToFrac (camGray cam f sx sy)          -- 明るさ（目の感じ方に合わせた重み）
      in pure (Just (U.generate (gw15 * gh15) px))

-- 明るいマスを選び、その中のランダムな位置に点を置く（種つき）→ (0〜1 の座標 x, y, 明るいマスの数)
samplePoints :: U.Vector Double -> Int -> Int -> Double -> Int -> Int -> ([Double], [Double], Int)
samplePoints g w h th n sd =
  let on = U.fromList [ i | i <- [0 .. w * h - 1], g U.! i > th ]
      m = U.length on
      go k r xs ys
        | k >= n = (reverse xs, reverse ys)
        | otherwise = let (j, r1) = rndIntOf r m
                          i = on U.! j
                          (u, r2) = rndOf r1
                          (v, r3) = rndOf r2
                      in go (k + 1) r3 ((i2d (i `mod` w) + u) / i2d w : xs) ((i2d (i `div` w) + v) / i2d h : ys)
  in if m == 0 then ([], [], 0) else let (xs, ys) = go (0 :: Int) (rngOf sd) [] [] in (xs, ys, m)

-- この明るさの画像から育て直す
regrow :: U.Vector Double -> World -> World
regrow g w =
  let sn = wSnap w + 1
      a = wArea w
      (u, v, nOn) = samplePoints g gw15 gh15 (at' ths15 (wTh w) 0.5) (at' npts15 (wN w) 600) sn
      sc = makeSC (map (\t -> arX a + t * arW a) u) (map (\t -> arY a + t * arH a) v) [arX a + arW a / 2] [arY a + arH a] p15
  in w { wGray = g, wSnap = sn, wSc = sc, wNOn = nOn }

stepIO :: Env -> Float -> World -> IO World
stepIO env _ w0 = do
  live <- if wUseCam w0 then grabGray (wCam w0) else pure Nothing
  let fr = wFrame w0 + 1
      w1 = w0 { wLive = live, wFrame = fr }
      w2 = case live of                                          -- カメラの映像が 0.5 秒続いたら、それを写して育てる
             Just g -> let cf = wCamFr w1 + 1 in if cf == 30 then regrow g w1 { wCamFr = cf } else w1 { wCamFr = cf }
             Nothing -> w1
      (mx, my) = mouseP env
      a = wArea w2
      mxd = realToFrac mx
      myd = realToFrac my
      w3 = if live == Nothing && envDown env && mxd > arX a && mxd < arX a + arW a && myd > arY a && myd < arY a + arH a
             then let cx = (mxd - arX a) / arW a * i2d gw15                -- マウスで明るい形を描く
                      cy = (myd - arY a) / arH a * i2d gh15
                      cells = [ (y * gw15 + x, 0.95) | y <- [floorI (cy - 3) .. floorI (cy + 3)], x <- [floorI (cx - 3) .. floorI (cx + 3)]
                              , x >= 0, y >= 0, x < gw15, y < gh15, hypot (i2d x + 0.5 - cx) (i2d y + 0.5 - cy) < 2.6 ]
                      p = wPaint w2 U.// cells
                      w' = w2 { wPaint = p }
                  in if fr `mod` 10 == 0 then regrow p w' else w'
             else w2
      sc = fst (scStep (fst (scStep (wSc w3))))
  pure w3 { wSc = sc }

draw :: Env -> World -> Picture
draw env w =
  let s = wSc w
      a = wArea w
      th = at' ths15 (wTh w) 0.5
      src = maybe (wGray w) id (wLive w)
      img = pixPic gw15 gh15 (\x y -> let b = src U.! (y * gw15 + x) in if b > th then mixCol panelc coral 0.35 else mixCol panelc ink (0.25 * (1 - b)))
      tk = scThick s
      ax = f2 (arX a)
      ay = f2 (arY a)
      aw = f2 (arW a)
      ah = f2 (arH a)
      rx = ax + aw + 30
      live = wLive w /= Nothing
      rows =
        [ (if live then "Camera: live (Space to capture)" else if wUseCam w then "No camera video: draw with mouse" else "Mouse drawing mode (drag)", if live then leaf else coral, 15)
        , (if wNOn w > 0 then "Threshold " ++ jsNum th ++ "  bright " ++ show (wNOn w) ++ " / " ++ show (gw15 * gh15) else "No bright cells: Down lowers it", if wNOn w > 0 then ink else coral, 15)
        , ("Leaf points " ++ show (U.length (scAx s)) ++ "   left " ++ show (scNAlive s), leaf, 15)
        , ("Branch points " ++ show (U.length (scNx s)) ++ " / " ++ show (pCap p15) ++ (if scDone s then " (stopped)" else ""), ink, 15)
        , ("Captures " ++ show (wSnap w), dimc, 14)
        , ("Coral = brighter than threshold", dimc, 14)
        , ("Green = points pulling branches", dimc, 14)
        , ("Influence " ++ jsNum (pDi p15) ++ "   kill radius " ++ jsNum (pDk p15), dimc, 14) ]
  in view env
       [ paperBoard env
       , hudTitle env "Growing from the camera: points in bright areas, branches grow toward the shape" "Space regrow from the current image   C camera / mouse drawing   Up/Down brightness threshold   Left/Right number of points   X clear drawing   S save image"
       , placePix ax ay aw ah gw15 gh15 img
       , Color (colA 150 leaf) (Pictures [ circleAt (f2 (scAx s U.! i)) (f2 (scAy s U.! i)) 3 | i <- [0 .. U.length (scAx s) - 1], scAlive s U.! i ])
       , Color (col ink) (Pictures $ [ lineW (min 10 (0.7 + 0.4 * sqrt (f2 (tk U.! i)))) (f2 (scNx s U.! q), f2 (scNy s U.! q)) (f2 (scNx s U.! i), f2 (scNy s U.! i))
                                   | i <- [0 .. U.length (scNx s) - 1], let q = scPar s U.! i, q >= 0 ]
                           ++ [ circleAt (f2 (scNx s U.! i)) (f2 (scNy s U.! i)) sw | i <- [0 .. U.length (scNx s) - 1], scPar s U.! i >= 0
                              , let sw = min 10 (0.7 + 0.4 * sqrt (f2 (tk U.! i))), sw > 2 ])     -- 太い枝のつなぎ目を丸く
       , Color (col linec) (frameTL 1 ax ay aw ah)
       , panelBox rx 100 (envW env - rx - 30) 330
       , Pictures [ note t (rx + 16) (132 + i2f i * 36) c z | (i, (t, c, z)) <- zip [0 :: Int ..] rows ]
       , drawSelfTest env (wTest w) ]

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (SpecialKey KeySpace) Down _ _ -> do
    g <- if wUseCam w then grabGray (wCam w) else pure Nothing
    pure (regrow (maybe (wPaint w) id g) w)
  EventKey (Char ch) Down _ _
    | ch `elem` "cC" -> pure (regrow (wPaint w) w { wUseCam = not (wUseCam w) })
    | ch `elem` "xX" -> let p = U.replicate (gw15 * gh15) 0.15 in pure (regrow p w { wPaint = p })
    | ch `elem` "sS" -> do { saveSvg "webcam_growth" env (draw env w); pure w }
  EventKey (SpecialKey KeyUp) Down _ _ -> pure (regrow (wGray w) w { wTh = min (length ths15 - 1) (wTh w + 1) })
  EventKey (SpecialKey KeyDown) Down _ _ -> pure (regrow (wGray w) w { wTh = max 0 (wTh w - 1) })
  EventKey (SpecialKey KeyRight) Down _ _ -> pure (regrow (wGray w) w { wN = min (length npts15 - 1) (wN w + 1) })
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure (regrow (wGray w) w { wN = max 0 (wN w - 1) })
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 手を広げてカメラに向け、スペースで写そう。枝は指の形に向かって育つ？
-- 2. しきい値を上げ下げすると、点の置かれる場所はどう変わる？（暗い部屋では下げる）
-- 3. C でマウスのモードにして、X で消してから文字を描こう。文字の形の木が育つ
-- 4. 引きつける点のかわりに、明るい部分に向かって 02 の DLA の粒を放すと、どんな形になる？

-- ---- 自己テスト（p5.js 版と同じ項目）
selfTest :: [(String, Bool)]
selfTest =
  let g = starterShape gw15 gh15
      th = 0.5
      (xs, ys, nOn) = samplePoints g gw15 gh15 th 600 3
      (xs2, ys2, _) = samplePoints g gw15 gh15 th 600 3
      okIn = length xs == 600 && and [ g U.! (floorI (v * i2d gh15) * gw15 + floorI (u * i2d gw15)) > th | (u, v) <- zip xs ys ]
      counts = [ c | t <- ths15, let (_, _, c) = samplePoints g gw15 gh15 t 1 1 ]
      (dark, _, _) = samplePoints (U.replicate (gw15 * gh15) 0) gw15 gh15 0.5 100 1
      s0 = makeSC (map (* 400) xs) (map (* 300) ys) [200] [300] p15
      s = let go k t = if k >= (3000 :: Int) || scDone t then t else go (k + 1) (fst (scStep t)) in go 0 s0
  in [ ("置いた 600 個の点は、どれもしきい値より明るいマスの中", okIn && nOn > 50)
     , ("同じ画像と同じ種 → 同じ点", xs == xs2 && ys == ys2)
     , ("しきい値を上げると、明るいマスは増えない。真っ暗な画像では点を置かない", and (zipWith (<=) (drop 1 counts) counts) && null dark)
     , ("枝が届いた点だけが消えた（消える半径の中に枝の点、総当たり）", scKillsOk s)
     , ("枝は明るい形まで届いた：点の半分以上が消えた（" ++ show (length (scKills s)) ++ " / 600）", length (scKills s) > 300 && scDone s) ]

-- ==================================================
-- ここから下は「育てる道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32。育てるものごとに自分の乱数の列（Rng）を持つ
-- ==================================================
-- ---- 色と小さな道具（標本箱：あたたかいクリーム色の台紙に、こげ茶の文字。サンゴ色（明るめ）と葉の緑（暗め）で明るさを変える）
type RGB = (Float, Float, Float)

bgc, ink, coral, leaf, ochre, slate, plum, dimc, panelc, linec, gridc :: RGB
bgc = (244, 238, 224)                         -- 台紙（クリーム色）
ink = (62, 44, 32)                            -- 文字（こげ茶）
coral = (222, 104, 80)
leaf = (58, 122, 68)
ochre = (196, 146, 58)
slate = (78, 110, 140)
plum = (140, 84, 120)
dimc = (128, 108, 90)
panelc = (250, 246, 236)
linec = (204, 190, 168)
gridc = (235, 227, 210)

-- 2 つの色のあいだ（t は 0〜1 にはさむ）
mixCol :: RGB -> RGB -> Double -> RGB
mixCol (a0, a1, a2) (b0, b1, b2) t0 = let t = f2 (clampv t0 0 1) in (a0 + (b0 - a0) * t, a1 + (b1 - a1) * t, a2 + (b2 - a2) * t)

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

-- 2 つの数の Math.hypot（hypotJs [a, b] と同じ計算を、リストを作らずに）
hypot :: Double -> Double -> Double
hypot a b
  | isInfinite a || isInfinite b = 1 / 0
  | isNaN a || isNaN b = 0 / 0
  | mx == 0 = 0
  | otherwise = sqrt p2 * mx
  where
    aa = abs a
    ab = abs b
    mx = if ab > aa then ab else aa
    n1 = aa / mx
    su1 = n1 * n1 - 0
    p1 = 0 + su1
    c1 = (p1 - 0) - su1
    n2 = ab / mx
    su2 = n2 * n2 - c1
    p2 = p1 + su2
{-# INLINE hypot #-}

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
-- 1 つの乱数の列から 1 つ引く（p5.js 版の rndOf(r)）→ (0〜1 の値, 進んだ列)
rndOf :: Rng -> (Double, Rng)
rndOf (Rng s) = let a = s + 0x6d2b79f5 in (rndOut a, Rng a)

-- 0〜n−1 の整数（p5.js 版の rndIntOf）
rndIntOf :: Rng -> Int -> (Int, Rng)
rndIntOf g n = let (u, g') = rndOf g in (min (n - 1) (floorI (u * i2d n)), g')

rngW :: Rng -> Word32
rngW (Rng s) = s

-- 整数を 1 つずつ混ぜるハッシュ（FNV 風。p5.js 版の hashInts、hashStart）
hashInts :: Word32 -> Int -> Word32
hashInts h v = (h `xor` fromIntegral v) * 16777619

hashStart :: Word32
hashStart = 2166136261

-- 小数は 1e-6 に丸めてからハッシュに入れる（Math.round(v·1e6)）
q6 :: Double -> Int
q6 v = jsRound (v * 1e6)

-- ---- 空間ハッシュ：平面を一辺 cs のマスに分けて、点の番号をマスごとに覚える。近くの点だけを調べれば済む（全部の組を調べない）
data SHash = SHash { shCs :: !Double, shM :: !(IM.IntMap [Int]) }

makeHash :: Double -> SHash
makeHash cs = SHash cs IM.empty

hashKey :: Int -> Int -> Int
hashKey ix iy = (ix + 32768) * 65536 + (iy + 32768)

-- 番号 i の点 (x, y) を入れる（同じマスの中は入れた順）
hashAdd :: Double -> Double -> Int -> SHash -> SHash
hashAdd x y i (SHash cs m) = SHash cs (IM.insertWith (\new old -> old ++ new) (hashKey (floorI (x / cs)) (floorI (y / cs))) [i] m)

-- 点を 0, 1, 2, … の順に全部入れたハッシュ
hashBuild :: Double -> U.Vector Double -> U.Vector Double -> SHash
hashBuild cs xs ys =
  let n = U.length xs
      ins m i = IM.insertWith (++) (hashKey (floorI (U.unsafeIndex xs i / cs)) (floorI (U.unsafeIndex ys i / cs))) [i] m
  in SHash cs (foldl' ins IM.empty [n - 1, n - 2 .. 0])

-- (x, y) から r 以内かもしれない点の番号を、p5.js 版と同じ順に左たたみ込み（距離は呼ぶ側で確かめる）
hashFold :: SHash -> Double -> Double -> Double -> (b -> Int -> b) -> b -> b
hashFold (SHash cs m) x y r f z0 =
  let x0 = floorI ((x - r) / cs)
      x1 = floorI ((x + r) / cs)
      y0 = floorI ((y - r) / cs)
      y1 = floorI ((y + r) / cs)
      goX !z ix | ix > x1 = z
                | otherwise = goX (goY z ix y0) (ix + 1)
      goY !z ix iy | iy > y1 = z
                   | otherwise = goY (case IM.lookup (hashKey ix iy) m of
                                        Nothing -> z
                                        Just ids -> foldl' f z ids) ix (iy + 1)
  in goX z0 x0

-- r 以内でいちばん近い点 →（番号, 距離）。なければ (−1, ∞)。同じ距離なら小さい番号
nearestIn :: SHash -> (Int -> Double) -> (Int -> Double) -> Double -> Double -> Double -> (Int, Double)
nearestIn h xOf yOf x y r =
  let step (!best, !bd) i = let d = hypot (xOf i - x) (yOf i - y)
                            in if d <= bd && (best < 0 || d < bd || i < best) then (i, d) else (best, bd)
      (b, dd) = hashFold h x y r step (-1, r)
  in if b < 0 then (-1, 1 / 0) else (b, dd)

-- ---- 空間コロニゼーション：引きつける点（葉の位置）に向かって枝が伸び、枝の先が近くまで来た点は消える
-- ScP { 影響の半径 di, 消える半径 dk, 1 回に伸びる長さ len, 枝の点の上限 cap }
data ScP = ScP { pDi, pDk, pLen :: !Double, pCap :: !Int }

data Sc = Sc
  { scAx, scAy     :: !(U.Vector Double)  -- 引きつける点
  , scAlive        :: !(U.Vector Bool)
  , scNAlive       :: !Int
  , scNx, scNy     :: !(U.Vector Double)  -- 枝の点
  , scPar, scDepth :: !(U.Vector Int)     -- 親の番号（根は −1）、根からの段数
  , scP            :: !ScP
  , scH            :: !SHash
  , scDone         :: !Bool
  , scKills        :: [(Int, Double, Int)] -- 消えた点の記録（点の番号, 距離, そのときの枝の点の数）。新しい順
  , scAge, scIdle  :: !Int }

makeSC :: [Double] -> [Double] -> [Double] -> [Double] -> ScP -> Sc
makeSC ax ay rx ry p =
  let s0 = Sc (U.fromList ax) (U.fromList ay) (U.replicate (length ax) True) (length ax) U.empty U.empty U.empty U.empty p
              (makeHash (max 4 (pDi p / 2))) False [] 0 0
  in scAddMany s0 [ (x, y, -1) | (x, y) <- zip rx ry ]

-- 枝の点をまとめて足す（親の番号つき。親はもうある点か −1）
scAddMany :: Sc -> [(Double, Double, Int)] -> Sc
scAddMany st new =
  let n0 = U.length (scNx st)
      h = foldl' (\hh (k, (x, y, _)) -> hashAdd x y (n0 + k) hh) (scH st) (zip [0 ..] new)
  in st { scNx = scNx st U.++ U.fromList [ x | (x, _, _) <- new ], scNy = scNy st U.++ U.fromList [ y | (_, y, _) <- new ]
        , scPar = scPar st U.++ U.fromList [ q | (_, _, q) <- new ]
        , scDepth = scDepth st U.++ U.fromList [ if q < 0 then 0 else scDepth st U.! q + 1 | (_, _, q) <- new ], scH = h }

-- r 以内でいちばん近い枝の点（空間ハッシュで）→ (番号, 距離)。xOf yOf = 番号 → 座標
scNearestBy :: SHash -> (Int -> Double) -> (Int -> Double) -> Double -> Double -> Double -> (Int, Double)
scNearestBy h xOf yOf x y r =
  let rr = r * r
      step (!best, !bd) i = let d2 = sq (xOf i - x) + sq (yOf i - y)
                            in if d2 <= rr && (d2 < bd || (d2 == bd && i < best)) then (i, d2) else (best, bd)
      (b, bd') = hashFold h x y r step (-1, 1 / 0)
  in (b, sqrt bd')

sq :: Double -> Double
sq v = v * v

scNearest :: Sc -> Double -> Double -> Double -> (Int, Double)
scNearest st = scNearestBy (scH st) (U.unsafeIndex (scNx st)) (U.unsafeIndex (scNy st))

-- 1 回ぶん育てる → (状態, 増えた枝の点の数)
scStep :: Sc -> (Sc, Int)
scStep st
  | scDone st = (st, 0)
  | otherwise =
      let p = scP st
          n0 = U.length (scNx st)
          nxv = scNx st
          nyv = scNy st
          na = U.length (scAx st)
          -- 1. 葉の点ごとに、いちばん近い枝の点を探す。枝の先が届いた点は消える（記録も残す）
          visit (dead, kills, pulls) a
            | not (U.unsafeIndex (scAlive st) a) = (dead, kills, pulls)
            | i < 0 = (dead, kills, pulls)
            | d <= pDk p = (a : dead, (a, d, n0) : kills, pulls)
            | otherwise = (dead, kills, (i, (axa - U.unsafeIndex nxv i) / d, (aya - U.unsafeIndex nyv i) / d) : pulls)
            where axa = U.unsafeIndex (scAx st) a
                  aya = U.unsafeIndex (scAy st) a
                  (i, d) = scNearest st axa aya (pDi p)
          (dead, kills', pullsRev) = foldl' visit ([], scKills st, []) [0 .. na - 1]
          nKilled = length dead
          pulls = reverse pullsRev
          alive1 = scAlive st U.// [ (a, False) | a <- dead ]
          nAlive1 = scNAlive st - nKilled
          sx = U.accum (+) (U.replicate n0 0) [ (i, vx) | (i, vx, _) <- pulls ]
          sy = U.accum (+) (U.replicate n0 0) [ (i, vy) | (i, _, vy) <- pulls ]
          cnt = U.accum (+) (U.replicate n0 (0 :: Int)) [ (i, 1) | (i, _, _) <- pulls ]
          -- 2. 引っぱられた枝の点から、その向きに len だけ伸ばす（足した点もすぐ近さの判定に使う）
          grow (h, nm, new, k) i
            | n0 + k >= pCap p || U.unsafeIndex cnt i == 0 = (h, nm, new, k)
            | l < 1e-6 = (h, nm, new, k)                                                     -- 反対向きの点どうしが打ち消したら、伸ばさない
            | fst (scNearestBy h xOf yOf x y (pLen p * 0.3)) >= 0 = (h, nm, new, k)          -- すでに同じ場所に点がある（行ったり来たり）→ 足さない
            | otherwise = (hashAdd x y (n0 + k) h, IM.insert (n0 + k) (x, y) nm, (x, y, i) : new, k + 1)
            where vx = U.unsafeIndex sx i
                  vy = U.unsafeIndex sy i
                  l = hypot vx vy
                  x = U.unsafeIndex nxv i + (pLen p * vx) / l
                  y = U.unsafeIndex nyv i + (pLen p * vy) / l
                  xOf j = if j < n0 then U.unsafeIndex nxv j else fst (IM.findWithDefault (0, 0) j nm)
                  yOf j = if j < n0 then U.unsafeIndex nyv j else snd (IM.findWithDefault (0, 0) j nm)
          (h1, _, newRev, added1) = foldl' grow (scH st, IM.empty, [], 0 :: Int) [0 .. n0 - 1]
          new = reverse newRev
          st2 = st { scNx = nxv U.++ U.fromList [ x | (x, _, _) <- new ], scNy = nyv U.++ U.fromList [ y | (_, y, _) <- new ]
                   , scPar = scPar st U.++ U.fromList [ q | (_, _, q) <- new ]
                   , scDepth = scDepth st U.++ U.fromList [ U.unsafeIndex (scDepth st) q + 1 | (_, _, q) <- new ]
                   , scH = h1, scAlive = alive1, scNAlive = nAlive1, scKills = kills' }
          -- 3. まだどの点にも届かない → いちばん新しい先端を、点のまん中へ伸ばす（幹）
          (st3, added2) =
            if null pulls && nAlive1 > 0 && U.length (scNx st2) < pCap p then
              let (mx, my, c) = foldl' (\(u, v, m) a -> if U.unsafeIndex alive1 a then (u + U.unsafeIndex (scAx st) a, v + U.unsafeIndex (scAy st) a, m + 1) else (u, v, m)) (0, 0, 0 :: Int) [0 .. na - 1]
                  t = U.length (scNx st2) - 1
                  tx = U.unsafeIndex (scNx st2) t
                  ty = U.unsafeIndex (scNy st2) t
                  l = hypot (mx / i2d c - tx) (my / i2d c - ty)
              in if l > 1e-6 then (scAddMany st2 [(tx + (pLen p * (mx / i2d c - tx)) / l, ty + (pLen p * (my / i2d c - ty)) / l, t)], 1) else (st2, 0)
            else (st2, 0)
          added = added1 + added2
          idle = if added > 0 || nKilled > 0 then 0 else scIdle st + 1
          done = nAlive1 == 0 || U.length (scNx st3) >= pCap p || idle > 20          -- ★ 止まる：点がなくなった・上限・もう伸びない
      in (st3 { scAge = scAge st + 1, scIdle = idle, scDone = done }, added)

-- 枝の太さ：その先にある点の数（パイプのように、先の枝を全部まとめた太さ）
scThick :: Sc -> U.Vector Double
scThick st = U.create $ do
  let n = U.length (scNx st)
  w <- UM.replicate n 1
  forM_ [n - 1, n - 2 .. 0] $ \i -> do
    let q = U.unsafeIndex (scPar st) i
    when (q >= 0) $ do { wi <- UM.read w i; UM.modify w (+ wi) q }
  pure w

scHash :: Sc -> Word32
scHash st = foldl' (\h i -> hashInts (hashInts (hashInts h (q6 (scNx st U.! i))) (q6 (scNy st U.! i))) (scPar st U.! i)) hashStart [0 .. U.length (scNx st) - 1]

-- 消えた点はどれも、消えたときにあった枝の点のどれかから dk 以内（総当たりで確かめる）
scKillsOk :: Sc -> Bool
scKillsOk st = not (null (scKills st)) && all ok (scKills st)
  where ok (a, d, n0) = let ax = scAx st U.! a
                            ay = scAy st U.! a
                            m = foldl' min (1 / 0) [ hypot (scNx st U.! i - ax) (scNy st U.! i - ay) | i <- [0 .. n0 - 1] ]
                        in m <= pDk (scP st) + 1e-9 && abs (m - d) <= 1e-9

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- クリーム色の台紙にうすい方眼（32 ピクセルごと）
paperBoard :: Env -> Picture
paperBoard env =
  let w = envW env
      h = envH env
      grid = [ Line [(x, 0), (x, h)] | k <- [0 .. floor (w / 32) :: Int], let x = i2f k * 32 ]
          ++ [ Line [(0, y), (w, y)] | k <- [0 .. floor (h / 32) :: Int], let y = i2f k * 32 ]
  in Pictures [Color (col bgc) (rectTL 0 0 w h), Color (col gridc) (Pictures grid)]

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

-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w。1 以下は細い線）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> if w <= 1 then Line pts else thickPath w pts
  _ -> Blank

-- 画素の道具（画面の道具のつづき）：小さな画像を配列で計算して、拡大して描く（たくさんの四角を 1 つずつ描くより速い）
-- pixPic iw ih f：iw × ih の画像（f x y = その画素の色 0〜255）。データが変わったときだけ作り直して World にしまう
pixPic :: Int -> Int -> (Int -> Int -> RGB) -> Picture
pixPic iw ih f = let q v = fromIntegral (c8 v) in pixelImage iw ih 1 (\i j -> let (r, g, b) = f i j in (q r, q g, q b))

-- 作っておいた iw × ih の画像を、左上 (x, y)・大きさ w × h で置く
placePix :: Float -> Float -> Float -> Float -> Int -> Int -> Picture -> Picture
placePix x y w h iw ih img = Translate (x + w / 2) (y + h / 2) (Scale (w / i2f iw) (negate (h / i2f ih)) img)

-- 閉じた多角形の中（偶奇の規則）を iw × ih のマスで塗った印。1 マスは k ピクセル、(ox, oy) が左上
-- （gloss の Polygon はへこんだ形を正しく塗れないので、行ごとに辺との交点を求めて塗る）
polyMask :: Int -> Int -> Double -> Double -> Double -> [(Double, Double)] -> U.Vector Bool
polyMask iw ih k ox oy pts = runST $ do
  m <- UM.replicate (iw * ih) False
  let es = zip pts (drop 1 pts ++ take 1 pts)
  forM_ [0 .. ih - 1] $ \j -> do
    let y = oy + (i2d j + 0.5) * k
        xs = sortBy compare [ x1 + (y - y1) * (x2 - x1) / (y2 - y1) | ((x1, y1), (x2, y2)) <- es, (y1 > y) /= (y2 > y) ]
        spans (a : b : more) = (a, b) : spans more
        spans _ = []
    forM_ (spans xs) $ \(a, b) -> do
      let i0 = max 0 (ceiling ((a - ox) / k - 0.5))
          i1 = min (iw - 1) (floor ((b - ox) / k - 0.5))
      forM_ [i0 .. i1] $ \i -> UM.write m (j * iw + i) True
  U.unsafeFreeze m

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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col leaf else col coral)
