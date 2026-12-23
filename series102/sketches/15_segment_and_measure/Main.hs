-- ============================================
-- 15 画像から測る ─ 再構成した断面（03 と 06 の方法、雑音つき）から、1 つの部品を取り出して面積を測る。
-- しきい値：T より明るいマスを全部取る → 骨の輪もいっしょに取れてしまう
-- 領域拡張：クリックした点から始めて、T より明るい「となりのマス」へ広げる → つながった部分だけ取れる
-- 正解の形との重なりは Dice 係数 = 2 × 重なり ÷（取った数 + 正解の数）。ぴったりなら 1、重ならなければ 0
-- （広げる・けずるなどのモルフォロジーは series19、画像処理の表現は series86 へ）
-- クリック 始める点　↑↓ しきい値 T　← → X 線の量（雑音）　M 方法　B ならし　G 正解の輪郭　R 最初から　S 保存
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl')
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word32, Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

nG, nA, nS :: Int                             -- 断面 128 × 128、角度 90、検出器 128
nG = 128
nA = 90
nS = 128

iList15 :: [Double]                           -- ★ X 線の量（光子の数）。0 は「雑音なし」
iList15 = [1000, 3000, 10000, 100000, 0]

parts15 :: [Int]                              -- 測る候補（まわりより明るい部品）の番号
parts15 = [2, 5, 6, 7]

cell15 :: Double                              -- 1 マスの大きさ [cm]（全体が 20 cm）
cell15 = 20 / i2d nG

type Mask = U.Vector Bool                     -- 取り出したマス（True）

partOf :: Int -> Ell
partOf k = at' headModel k (roundEll 0 0 0.1 0)

maskOf :: Ell -> Int -> Mask                  -- 正解：マスの中心が中にあれば True
maskOf e n = U.generate (n * n) (\p -> let (j, i) = p `quotRem` n in insideEll e (cellX n i) (cellY n j))

blur3 :: Vec -> Int -> Vec                    -- 3 × 3 の平均でならす
blur3 a n = U.generate (n * n) (\k ->
  let (j, i) = k `quotRem` n
      vs = [ ix a (y * n + x) | y <- [j - 1 .. j + 1], x <- [i - 1 .. i + 1], x >= 0, x < n, y >= 0, y < n ]
  in sum' vs / i2d (length vs))

thrMask :: Vec -> Double -> Mask              -- しきい値：T 以上を全部
thrMask a t = U.map (>= t) a

growMask :: Vec -> Int -> Double -> (Int, Int) -> Mask    -- 領域拡張：始める点から、上下左右のとなりへ
growMask a n t (si, sj) = U.create $ do
  o <- M.replicate (n * n) False
  st <- M.replicate (n * n + 1) (0 :: Int)    -- これから調べるマスの山
  let push !sp !x !y
        | x < 0 || x >= n || y < 0 || y >= n || not (U.unsafeIndex a (y * n + x) >= t) = pure sp
        | otherwise = do
            let q = y * n + x
            seen <- M.unsafeRead o q
            if seen then pure sp else M.unsafeWrite o q True >> M.unsafeWrite st sp q >> pure (sp + 1)
      go !sp = when (sp > 0) $ do
        q <- M.unsafeRead st (sp - 1)
        let (j, i) = q `quotRem` n
        s1 <- push (sp - 1) (i + 1) j
        s2 <- push s1 (i - 1) j
        s3 <- push s2 i (j + 1)
        push s3 i (j - 1) >>= go
  push (0 :: Int) si sj >>= go
  pure o

countM :: Mask -> Int
countM = U.length . U.filter id

dice15 :: Mask -> Mask -> Double              -- 2 × 重なり ÷（取った数 + 正解の数）
dice15 a b = if s > 0 then 2 * i2d (countM (U.zipWith (&&) a b)) / i2d s else 0
  where s = countM a + countM b

data World = World
  { wIi :: !Int, wThr :: !Double, wGrow, wSmooth, wEdge :: !Bool, wSeedAt :: !(Int, Int), wTarget :: !Int
  , wFilt :: !(V.Vector Vec), wDone :: !Int, wRaw, wIm :: !Vec
  , wGot, wAns :: !Mask, wCurve :: [(Double, Double)], wBins :: !Vec
  , wPicI, wPicO :: !Picture }

restart :: World -> World                     -- 測定し直す（種つき乱数の雑音）
restart w = repaint w { wFilt = V.fromList (forceList (map (\r -> filterRow r ker (2 / i2d nS)) rows)), wDone = 0, wRaw = zero, wIm = zero
                      , wGot = U.replicate (nG * nG) False, wAns = maskOf (partOf (wTarget w)) nG, wCurve = [] }
  where
    i0 = dose w
    ker = rampKernel nS (2 / i2d nS)
    exact = sinoAll headModel nA nS
    rows = if i0 > 0 then map (logRow i0) (withSeed 1500 (mapR (photonRow i0) exact)) else exact
    zero = U.replicate (nG * nG) 0

dose :: World -> Double
dose w = at' iList15 (wIi w) 10000

cutAt :: World -> Double -> Mask
cutAt w t = if wGrow w then growMask (wIm w) nG t (wSeedAt w) else thrMask (wIm w) t

measure :: World -> World                     -- 再構成が終わっていれば、取り出して、T を変えたときの Dice も計算する
measure w0
  | wDone w0 < nA = w0
  | otherwise = repaint w { wGot = cutAt w (wThr w), wCurve = forceList [ d `seq` (t, d) | t <- takeWhile (<= 0.4001) (iterate (+ 0.01) 0.12), let d = dice15 (cutAt w t) (wAns w) ] }
  where w = w0 { wIm = if wSmooth w0 then blur3 (wRaw w0) nG else wRaw w0, wAns = maskOf (partOf (wTarget w0)) nG }

repaint :: World -> World
repaint w = w { wBins = U.accum (+) (U.replicate 60 0) [ (k, 1) | v <- U.toList (wIm w), let k = floorI (v * 100), k >= 8, k < 60 ]
              , wPicI = grayPic nG nG 0 0.5 (wIm w)
              , wPicO = pixelImage nG nG 1 (\i j ->
                  let p = j * nG + i
                      v = clampv (ix (wIm w) p / 0.5) 0 1 * 110
                      (r, g, b) = case (wGot w U.!? p == Just True, wAns w U.!? p == Just True) of { (True, True) -> (60, 140, 90); (True, False) -> (145, 40, 40); (False, True) -> (20, 60, 145); _ -> (0, 0, 0) }
                  in (w8 (v + r), w8 (v + g), w8 (v + b))) }

start15 :: World
start15 = restart (World 2 0.25 True False True (78, 47) 2 V.empty 0 U.empty U.empty U.empty U.empty [] U.empty Blank Blank)

main :: IO ()
main = runSketch (sketch "102-15 Measuring from images" start15)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure start15
  , skStep  = \_ _ w -> pure (if wDone w < nA then advance w else w)
  , skDraw  = draw
  , skEvent = event }

advance :: World -> World                     -- 1 コマに 4 つの角度ずつ塗り戻す
advance w = if n >= nA then measure w1 else repaint w1
  where
    n = min nA (wDone w + 4)
    !img = foldl' (\a k -> maybe a (\r -> smearRow nG r (pi * i2d k / i2d nA) (pi / i2d nA) a) (wFilt w V.!? k)) (wRaw w) [wDone w .. n - 1]
    w1 = w { wDone = n, wRaw = img, wIm = img }

geo15 :: Env -> (Float, Float, Float, Float)  -- 絵の大きさ、2 枚の左の x、上の y
geo15 env = let sz = min 430 (min (envW env * 0.34) (envH env - 330)) in (sz, 40, 80 + sz, 130)

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Measuring from images: cut out, get the area, compare with the truth"
      "click: start point   up/down: threshold   left/right: X-ray dose (noise)   M: threshold / region growing   B: smooth   G: true outline   R: restart   S: save"
  , putPic (wPicI w) nG nG x1 y0 sz sz
  , note ("reconstructed slice" ++ (if wSmooth w then " (3 x 3 smoothed)" else "")) x1 (y0 - 12) inkC
  , putPic (wPicO w) nG nG x2 y0 sz sz
  , note "green: right   red: too much   blue: missed" x2 (y0 - 12) inkC
  , if wEdge w then Color (col mintC) (Pictures [ ellipseAt 1.5 (x + d2f ((eX e + 1) / 2) * sz) (y0 + d2f ((1 - eY e) / 2) * sz) (d2f (eA e) * sz / 2) (d2f (eB e) * sz / 2) (d2f (ePhi e)) | x <- [x1, x2] ]) else Blank
  , if wGrow w then Color (col ambC) (Pictures [lineW 2.5 (sx - 8, sy) (sx + 8, sy), lineW 2.5 (sx, sy - 8) (sx, sy + 8)]) else Blank
  , if wDone w < nA then tagNote ("rebuilding " ++ show (wDone w) ++ " / " ++ show nA) (x1 + 14) (y0 + sz - 14) ambC else Blank
  -- 右：数字
  , noteS 15 ("method: " ++ (if wGrow w then "region growing" else "threshold only") ++ " (M)") tx (y0 + 14) ambC
  , noteS 15 ("threshold T = " ++ fmtN (wThr w) 2 ++ " /cm") tx (y0 + 42) ambC
  , note (if dose w > 0 then "dose " ++ showNum (dose w) ++ " photons" else "no noise") tx (y0 + 70) inkC
  , noteS 22 ("area " ++ fmtN (i2d nGot * cell15 * cell15) 2 ++ " cm2") tx (y0 + 118) iceC
  , note ("truth " ++ fmtN (pi * eA e * eB e * cmPer * cmPer) 2 ++ " cm2 (pi a b)") tx (y0 + 144) dimC
  , noteS 22 ("Dice " ++ fmtN d 3) tx (y0 + 186) (if d > 0.9 then okC else if d > 0.7 then ambC else roseC)
  , notes tx (y0 + 210) 22 dimC ["taken " ++ show nGot ++ ", truth " ++ show (countM (wAns w)) ++ " cells", "1 cell = " ++ fmtN (cell15 * 10) 2 ++ " mm wide"]
  , note (if wGrow w then "only what connects to the +" else "all bright parts, bone too") tx (y0 + 268) inkC
  , notes tx (y0 + 294) 20 dimC ["good T: halfway between part", "and surround (0.20 and 0.30)"]
  -- 下左：分布、下右：T と Dice
  , plotAxes g1 "reconstructed value (1/cm)" "how many cells have each value (without the air outside)" [0, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6] []
  , Pictures [ Color (col (if i2d k / 100 >= wThr w - 1e-9 then ambC else lineC)) (rectTL (gX g1 (i2d k / 100)) (gy g1 + gh g1 - hh) (gw g1 / 60 - 1) hh)
             | k <- [8 .. 59], let hh = d2f (ix (wBins w) k / topV 1 (wBins w)) * gh g1 * 0.95 ]
  , vLine g1 (col roseC) 2 (wThr w)
  , plotAxes g2 "threshold T" "Dice when T changes" [0.15, 0.2, 0.25, 0.3, 0.35, 0.4] [0, 0.5, 1]
  , curveXY g2 iceC 2.5 (wCurve w)
  , if wDone w >= nA then dotAt g2 roseC 11 (wThr w) d else Blank
  , drawSelfTest env selfTest ]
  where
    (sz, x1, x2, y0) = geo15 env
    e = partOf (wTarget w)
    nGot = countM (wGot w)
    d = dice15 (wGot w) (wAns w)
    sx = x1 + (i2f (fst (wSeedAt w)) + 0.5) / i2f nG * sz
    sy = y0 + (i2f (snd (wSeedAt w)) + 0.5) / i2f nG * sz
    tx = x2 + sz + 36
    top = y0 + sz + 54
    g1 = G 80 top (envW env * 0.4) (max 90 (envH env - top - 86)) 0 0.6 0 1.05
    g2 = g1 { gx = gx g1 + gw g1 + 80, gw = envW env - gx g1 - gw g1 - 140, gx0 = 0.12, gx1 = 0.4 }

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (MouseButton LeftButton) Down _ _ -> pure (foldl' pick w [x1, x2])
  _ -> case keyOf ev of
    Nothing -> pure w
    Just KU -> pure (measure w { wThr = min 0.4 (cent (wThr w + 0.01)) })
    Just KD -> pure (measure w { wThr = max 0.12 (cent (wThr w - 0.01)) })
    Just KR -> pure (restart w { wIi = min (length iList15 - 1) (wIi w + 1) })
    Just KL -> pure (restart w { wIi = max 0 (wIi w - 1) })
    Just (KC 'm') -> pure (measure w { wGrow = not (wGrow w) })
    Just (KC 'b') -> pure (measure w { wSmooth = not (wSmooth w) })
    Just (KC 'g') -> pure w { wEdge = not (wEdge w) }
    Just (KC 'r') -> pure start15
    Just (KC 's') -> saveSvg "segment" env (draw env w) >> pure w
    _ -> pure w
  where
    (sz, x1, x2, y0) = geo15 env
    (mx, my) = mousePos env
    cent x = i2d (jsRound (x * 100)) / 100
    pick q x
      | i < 0 || i >= nG || j < 0 || j >= nG = q
      | otherwise = measure q { wSeedAt = (i, j), wTarget = lastOr (wTarget q) [ k | k <- parts15, insideEll (partOf k) (cellX nG i) (cellY nG j) ] }
      where i = floor ((mx - x) / sz * i2f nG)
            j = floor ((my - y0) / sz * i2f nG)

-- ---------- やってみよう ----------
-- 1. M で「しきい値だけ」にすると、赤（取りすぎ）はどこに出る？
-- 2. ↓ で T を下げていくと、あるところで急に広がる。Dice のグラフでは？
-- 3. ← で X 線の量を減らすと、取り出しはどうなる？ B でならすと？（ならすと、小さな部品はどうなる？）
-- 4. 小さな丸（下の 3 つ）をクリックして測ろう。大きい部品とくらべて、Dice はなぜ低くなりやすい？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("Dice 係数：同じ形なら 1、重ならない形なら 0", dice15 a a == 1 && dice15 a b == 0 && countM a > 100 && countM b > 10)
  , ("マスを数えた面積は、円の本当の面積の 3 % 以内（3 つの半径、最大 " ++ fmtN (worst * 100) 1 ++ " %）", worst < 0.03)
  , ("領域拡張は、つながった部品だけ（Dice " ++ fmtN (dice15 g a) 3 ++ "）。しきい値だけだと骨も入る（" ++ fmtN (dice15 t a) 3 ++ "）", dice15 g a > 0.95 && dice15 t a < 0.5 && U.and (U.zipWith (<=) g t))
  , ("再構成した断面でも取り出せる（雑音なし Dice " ++ fmtN d0 2 ++ "）。雑音が大きいと下がる（" ++ fmtN d1 2 ++ "）", d0 > 0.88 && d1 < d0 - 0.05)
  , ("始める点が T より暗ければ、何も取らない。全部が明るければ全部取る", countM (growMask flat 16 0.3 (5, 5)) == 0 && countM (growMask flat 16 0.1 (5, 5)) == 256)
  , ("3 × 3 のならし：平らな所の値は変わらない", near (ix (blur3 im nG) here) (ix im here) 1e-9 && ix im here > 0.1) ]
  where
    a = maskOf (partOf 2) nG
    b = maskOf (partOf 5) nG
    worst = foldl' max 0 [ abs (i2d (countM (maskOf (roundEll 0.23 0.26 r 1) nG)) * cell15 * cell15 / (pi * r * r * cmPer * cmPer) - 1) | r <- [0.17, 0.3, 0.5] ]
    im = rasterEll headModel nG 3
    g = growMask im nG 0.25 (78, 47)
    t = thrMask im 0.25
    ans = maskOf (partOf 2) 64
    exact = sinoAll headModel 60 64
    rec' i0 seed = reconAll (if i0 > 0 then map (logRow i0) (withSeed seed (mapR (photonRow i0) exact)) else exact) 64 (Just (rampKernel 64 (2 / 64)))
    cut64 v = dice15 (growMask v 64 0.25 (39, 23)) ans
    d0 = cut64 (rec' 0 1)
    d1 = meanOf [ cut64 (rec' 300 s) | s <- [1 .. 4] ]
    flat = U.replicate 256 0.2
    here = 64 * nG + 100

-- ==================================================
-- ここから下は「画像をつくる道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（読影室：炭色の部屋、青白い画像の光、こはく色の印）
type Vec = U.Vector Double                    -- 信号や数の列

type RGB = (Float, Float, Float)

bgC :: RGB
bgC = (22, 24, 28)                            -- 背景（炭色）

inkC :: RGB
inkC = (238, 236, 228)                        -- 文字（オフホワイト）

iceC :: RGB
iceC = (158, 204, 240)                        -- 青白い

ambC :: RGB
ambC = (255, 186, 92)                         -- こはく色

mintC :: RGB
mintC = (140, 220, 176)

roseC :: RGB
roseC = (255, 134, 134)

okC :: RGB
okC = (112, 214, 152)

badC :: RGB
badC = (255, 112, 112)

dimC :: RGB
dimC = (160, 168, 182)

panelC :: RGB
panelC = (33, 37, 44)

lineC :: RGB
lineC = (78, 86, 100)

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

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else foldl' (+) 0 xs / i2d (length xs)

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

-- 配列の i 番目（なければ 0）
ix :: U.Vector Double -> Int -> Double
ix v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

lastOr :: a -> [a] -> a
lastOr d xs = if null xs then d else last xs

-- リストの要素を全部、今すぐ計算する
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs

-- 数を書く（小数 d 桁。"-0.00" は "0.00" に）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "-∞"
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

sum' :: [Double] -> Double                    -- 前から順に足す
sum' = foldl' (+) 0

topV :: Double -> Vec -> Double               -- 配列の最大（lo より小さければ lo）
topV = U.foldl' max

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

-- 乱数を順に引く計算（p5.js 版で rnd() を呼ぶ順をそのまま書ける）
newtype R a = R { runR :: Word32 -> (a, Word32) }

instance Functor R where
  fmap f (R g) = R (\s -> case g s of (a, !s') -> (f a, s'))

instance Applicative R where
  pure a = R (\s -> (a, s))
  R f <*> R g = R (\s -> case f s of (h, !s1) -> case g s1 of (a, !s2) -> (h a, s2))

instance Monad R where
  R g >>= k = R (\s -> case g s of (a, !s1) -> runR (k a) s1)

withSeed :: Int -> R a -> a                   -- 種 s から始めて結果だけ
withSeed s m = fst (runR m (seedOf s))

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\s -> (uniAt s 0, s + rngStep))

randn :: R Double                             -- 標準正規乱数
randn = R (\s -> (gaussAt s 0, s + 2 * rngStep))

mapR :: (a -> R b) -> [a] -> R [b]            -- 前から順に引いて、結果を集める
mapR f = go []
  where go acc xs = case xs of
          [] -> pure (reverse acc)
          (x : rest) -> f x >>= \y -> y `seq` go (y : acc) rest

-- 平均 lam のポアソン分布の乱数。小さい平均は「かけ算で数える」方法、50 以上は正規分布で近似（四捨五入、0 以上）
poissonOf :: Double -> R Double
poissonOf lam
  | not (lam > 0) = pure 0
  | lam >= 50 = fmap (\z -> i2d (max 0 (jsRound (lam + sqrt lam * z)))) randn
  | otherwise = rnd >>= count 0
  where
    lim = exp (negate lam)
    count !k !p = if p > lim then rnd >>= \u -> count (k + 1) (p * u) else pure k

-- ---- 数の列 → 白黒の絵（w × h のマス、0 行目が上。色は作るときに 1 回だけ計算し、できた絵を使い回す）
-- a の値 lo → 黒、hi → 青白い白
grayPic :: Int -> Int -> Double -> Double -> Vec -> Picture
grayPic w h lo hi a = pixelImage w h 1 (\i j -> let v = clampv ((ix a (j * w + i) - lo) * k) 0 255 in (w8 (v * 0.95), w8 (v * 0.985), w8 v))
  where k = 255 / (if hi == lo then 1 else hi - lo)

-- w × h の絵を、左上 (x, y)、大きさ bw × bh に、枠をつけて置く
putPic :: Picture -> Int -> Int -> Float -> Float -> Float -> Float -> Picture
putPic pic w h x y bw bh = Pictures [imageTL x y bw bh w h pic, Color (col lineC) (frameTL 1 x y bw bh)]

-- ---- 断面の模型：だ円を重ねたもの（自作の形と値。本物の体のデータではない）
-- 座標は −1〜1（1 = 10 cm、たては上がプラス）。中心 (eX, eY)、2 つの半径 eA・eB、傾き ePhi [rad]、足す弱まり方 eMu = μ [1/cm]
data Ell = Ell { eX, eY, eA, eB, ePhi, eMu :: !Double }

cmPer :: Double                               -- 座標の 1 が何 cm か
cmPer = 10

headModel :: [Ell]                            -- 頭のような形：骨の輪の中に、水に近い中身と、いくつかの部品
headModel =
  [ Ell 0 0 0.68 0.86 0 0.5, Ell 0 0 0.6 0.78 0 (-0.3)
  , Ell 0.23 0.26 0.17 0.17 0 0.1, Ell (-0.24) 0.14 0.12 0.3 0.5 (-0.1)
  , Ell 0.08 (-0.2) 0.24 0.08 0.25 (-0.07)
  , Ell (-0.2) (-0.48) 0.06 0.06 0 0.12, Ell 0.01 (-0.52) 0.045 0.045 0 0.12, Ell 0.18 (-0.48) 0.03 0.03 0 0.12 ]

roundEll :: Double -> Double -> Double -> Double -> Ell   -- 円：中心 (x, y)、半径 r、μ
roundEll x y r m = Ell x y r r 0 m

insideEll :: Ell -> Double -> Double -> Bool
insideEll e = insideCS e (cos (ePhi e)) (sin (ePhi e))

insideCS :: Ell -> Double -> Double -> Double -> Double -> Bool   -- cos・sin を先に計算しておく形
insideCS e c s x y =
  let u = ((x - eX e) * c + (y - eY e) * s) / eA e
      v = (negate (x - eX e) * s + (y - eY e) * c) / eB e
  in u * u + v * v <= 1

-- 幅のある検出器のための積分（√ の積分も閉じた式）。binEll は s0〜s1 の平均
binEdge :: Ell -> Double -> Double -> Double
binEdge e th = \s -> let u = clampv ((s - m) / a) (-1) 1 in asin u + u * sqrt (1 - u * u)
  where
    c = cos (th - ePhi e)
    q = sin (th - ePhi e)
    !a = sqrt (eA e * eA e * c * c + eB e * eB e * q * q)
    !m = eX e * cos th + eY e * sin th

sinoRow :: [Ell] -> Double -> Int -> Vec      -- 1 つの角度の投影（検出器 nS 個、−1〜1）
sinoRow es th nS = foldl' (\o e -> U.zipWith (+) o (one e)) (U.replicate nS 0) es
  where
    ds = 2 / i2d nS
    edge j = -1 + i2d j * ds
    one e = let g = U.generate (nS + 1) (binEdge e th . edge)
            in U.generate nS (\j -> (eMu e * eA e * eB e * (U.unsafeIndex g (j + 1) - U.unsafeIndex g j)) / (edge (j + 1) - edge j))

sinoAll :: [Ell] -> Int -> Int -> [Vec]       -- 角度 nA 個（0〜180° を等分）ぶん
sinoAll es nA nS = forceList [ sinoRow es ((pi * i2d k) / i2d nA) nS | k <- [0 .. nA - 1] ]

rasterEll :: [Ell] -> Int -> Int -> Vec       -- 断面を n × n のマスに塗る（1 マスを sub × sub 点の平均で。0 行目が上）
rasterEll es n sub = U.generate (n * n) cell
  where
    parts = forceList [ (e, cos (ePhi e), sin (ePhi e)) | e <- es ]
    mu x y = go 0 parts
      where go !m ps = case ps of
              [] -> m
              ((e, c, s) : rest) -> go (if insideCS e c s x y then m + eMu e else m) rest
    pos i p = (i2d i + (i2d p + 0.5) / i2d sub) / i2d n * 2
    cell k = let (j, i) = k `quotRem` n in loop i j 0 0 0 / i2d (sub * sub)
    loop !i !j !q !p !m
      | q >= sub = m
      | p >= sub = loop i j (q + 1) 0 m
      | otherwise = loop i j q (p + 1) (m + mu (pos i p - 1) (1 - pos j q))

-- ---- 断面を計算する道具（平行な線の CT）。1 つの角度の投影 → ランプフィルタ → 塗り戻し
-- ランプフィルタ（|周波数| に比例）を位置の世界で書いたもの：0 番目 1/(4ds²)、奇数 −1/(π²k²ds²)、偶数 0
rampKernel :: Int -> Double -> Vec
rampKernel n ds = U.generate n (\k -> if k == 0 then 1 / (4 * ds * ds) else if odd k then -1 / (pi * pi * i2d k * i2d k * ds * ds) else 0)

filterRow :: Vec -> Vec -> Double -> Vec      -- たたみこみ
filterRow row h ds = U.generate n (\i -> go i 0 0 * ds)
  where
    n = U.length row
    go !i !j !s | j >= n = s
                | otherwise = go i (j + 1) (s + U.unsafeIndex row j * U.unsafeIndex h (abs (i - j)))

-- 塗り戻し：各マスに、そのマスを通った線の値（となりの検出器と直線で補間）× wt を足す
smearOn :: M.MVector s Double -> Int -> Vec -> Double -> Double -> ST s ()
smearOn img n row th wt = goY 0
  where
    nS = U.length row
    !c = cos th
    !s = sin th
    !k = i2d nS / 2
    !dx = 2 / i2d n
    !du = dx * c * k
    goY !j = when (j < n) $ do
      let y = 1 - (i2d j + 0.5) * dx
      goX (j * n) (j * n + n) (((0.5 * dx - 1) * c + y * s + 1) * k - 0.5)
      goY (j + 1)
    goX !p !end !u = when (p < end) $ do
      let q = if u < 0 then -1 else truncate u :: Int
      when (q >= 0 && q < nS - 1) $ do
        let f = u - i2d q
        v <- M.unsafeRead img p
        M.unsafeWrite img p (v + wt * (U.unsafeIndex row q * (1 - f) + U.unsafeIndex row (q + 1) * f))
      goX (p + 1) end (u + du)

smearRow :: Int -> Vec -> Double -> Double -> Vec -> Vec
smearRow n row th wt = U.modify (\m -> smearOn m n row th wt)

-- 投影の組（角度は 0〜π を等分）→ n × n の断面。フィルタ h がなければ、そのまま塗り戻す
reconAll :: [Vec] -> Int -> Maybe Vec -> Vec
reconAll rows n h = U.create $ do
  img <- M.replicate (n * n) 0
  let nA = length rows
  forM_ (zip [0 :: Int ..] rows) $ \(k, r) ->
    smearOn img n (maybe r (\q -> filterRow r q (2 / i2d (U.length r))) h) ((pi * i2d k) / i2d nA) (pi / i2d nA)
  pure img

-- 光子の数 → 投影の値。0 個のときは 1 個とみなす（log 0 をさける）
logRow :: Double -> Vec -> Vec
logRow i0 = U.map (\c -> negate (log (max 1 c / i0)) / cmPer)

-- 届いた光子の数：平均 I0·exp(−μ·長さ) のポアソン分布
photonRow :: Double -> Vec -> R Vec
photonRow i0 row = fmap U.fromList (mapR (\p -> poissonOf (i0 * exp (negate p * cmPer))) (U.toList row))

cellX, cellY :: Int -> Int -> Double          -- n マスのうち i 番目（右へ）・j 番目（下へ）の中心の座標
cellX n i = ((i2d i + 0.5) / i2d n) * 2 - 1
cellY n j = 1 - ((i2d j + 0.5) / i2d n) * 2

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

unitPos :: Double -> Double -> Double -> Float
unitPos v a b = d2f (clampv ((v - a) / (b - a)) (-0.02) 1.02)

gX, gY :: G -> Double -> Float
gX g v = gx g + unitPos v (gx0 g) (gx1 g) * gw g
gY g v = gy g + gh g - unitPos v (gy0 g) (gy1 g) * gh g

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

-- 値 (vx, vy) の位置に直径 d の点
dotAt :: G -> RGB -> Float -> Double -> Double -> Picture
dotAt g c d vx vy = Color (col c) (circleAt (gX g vx) (gY g vy) d)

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
asciiText = concatMap (\c -> case c of { '∞' -> "inf"; '−' -> "-"; 'µ' -> "u"; '°' -> " deg"; _ -> [c] })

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

-- 左上の見出しと操作の説明（幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [say t 30 36 20 (col inkC), notes 30 60 18 dimC (wrapText (envW env - 60) s)]

-- 3 つの空白で区切った項目ごとに折り返す（項目の途中では切らない）
wrapText :: Float -> String -> [String]
wrapText w = go "" . items
  where
    items s = case s of
      "" -> []
      _ -> let (a, rest) = cut s in a : items rest
    cut s = case s of
      (' ' : ' ' : ' ' : rest) -> ("", dropWhile (== ' ') rest)
      (c : rest) -> let (a, r) = cut rest in (c : a, r)
      [] -> ("", "")
    go cur [] = [cur | not (null cur)]
    go cur (it : its)
      | null cur = go it its
      | textW (cur ++ "    " ++ it) 14 <= w = go (cur ++ "    " ++ it) its
      | otherwise = cur : go it its

circleAt :: Float -> Float -> Float -> Picture -- 中心 (x, y)、直径 d の円
circleAt x y d = Translate x y (disc (max 0 d / 2))

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

-- w × h の画素の絵（1 行目が上）を、左上 (x, y)・大きさ bw × bh に置く（view の中の上下の反転を元にもどす）
imageTL :: Float -> Float -> Float -> Float -> Int -> Int -> Picture -> Picture
imageTL x y bw bh w h pic = Translate (x + bw / 2) (y + bh / 2) (Scale (bw / i2f w) (negate bh / i2f h) pic)

mousePos :: Env -> (Float, Float)             -- p5.js の mouseX, mouseY
mousePos env = let (mx, my) = envMouse env in (mx + envW env / 2, envH env / 2 - my)

-- 絵の上に重ねる文字（うしろに暗い板）
tagNote :: String -> Float -> Float -> RGB -> Picture
tagNote s x y c = Pictures [Color (colA 215 bgC) (rectTL (x - 6) (y - 17) (textW s 14 + 10) 25), note s x y c]

-- 傾いただ円の輪郭：中心 (x, y)、半径 rx・ry、傾き phi（上がプラスの向き）
ellipseAt :: Float -> Float -> Float -> Float -> Float -> Float -> Picture
ellipseAt sw x y rx ry phi = polyline sw
  [ (x + a * cos phi + b * sin phi, y - a * sin phi + b * cos phi) | k <- [0 .. 48 :: Int], let t = 2 * pi * i2f k / 48, let a = rx * cos t, let b = ry * sin t ]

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
drawSelfTest env rs = say (selfTestLine rs) (envW env - 210) (envH env - 14) 14 (col (if all snd rs then okC else badC))
