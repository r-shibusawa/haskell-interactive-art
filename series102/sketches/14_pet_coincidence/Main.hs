-- ============================================
-- 14 PET の同時計数 ─ 目印をつけた薬（模型）から陽電子が 1 つ出ると、すぐ近くの電子と出会って消え、
-- そのとき 2 本のガンマ線（511 keV）が、ほぼ反対向きに飛び出す。まわりを囲む検出器の輪で、2 か所が「同時に」（数ナノ秒以内）
-- 受けたら、薬はその 2 つを結ぶ線の上のどこかにある。1 本では分からないが、線を何千本も重ねると、集まった場所が浮かぶ。
-- 線の束を角度ごとに数えたものは CT のサイノグラムと同じ形 → 03 のランプフィルタで、ぼけを消せる
-- ドラッグ 薬の集まりを動かす　スペース 止める／進める　↑↓ 速さ　C 偶然の同時計数　R 最初から　S 保存
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.Fixed (mod')
import Data.List (foldl')
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Int (Int32)
import Data.Word (Word32, Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

nD :: Int                                     -- ★ 検出器の数
nD = 240

ringR :: Double                               -- 輪の半径（座標 1 = 10 cm）
ringR = 1.15

nG, nA, nS :: Int                             -- 絵は 64 × 64、角度 90 × 位置 64 に数える
nG = 64
nA = 90
nS = 64

rate14 :: [Int]                               -- 1 コマに起こる回数
rate14 = [1, 5, 20, 60, 200]

false14 :: Double                             -- ★ 「偶然の同時計数」をオンにしたときの割合
false14 = 0.3

data Hot = Hot { hX, hY, hS, hW :: !Double }  -- 薬の集まり：中心、広がり、割合

hotList :: [Hot]                              -- 残りは体全体にうすく広がる
hotList = [Hot 0.3 0.3 0.05 0.28, Hot (-0.3) (-0.2) 0.08 0.27]

-- 1 回の同時計数：検出器 2 つと、消えた場所（偶然の組なら Nothing）
data Pair = Pair { pA, pB :: !Int, pAt :: !(Maybe (Double, Double)) }

birth14 :: [Hot] -> R (Double, Double)        -- 陽電子が消える場所を 1 つ選ぶ
birth14 hot = rnd >>= pick hot
  where
    pick hs u = case hs of
      h : rest | u < hW h -> do { a <- randn; b <- randn; pure (hX h + hS h * a, hY h + hS h * b) }
               | otherwise -> pick rest (u - hW h)
      [] -> do
        r <- fmap sqrt rnd
        a <- fmap (2 * pi *) rnd
        pure (0.62 * r * cos a, 0.8 * r * sin a)

hitRing :: (Double, Double) -> Double -> (Int, Int)   -- 点から角度 a と a + 180° に飛んだ 2 本が当たる検出器の番号
hitRing (x, y) a = (det (d - b), det (negate b - d))
  where
    c = cos a
    s = sin a
    b = x * c + y * s
    d = sqrt (max 0 (b * b - (x * x + y * y - ringR * ringR)))
    det t = jsRound (atan2 (y + t * s) (x + t * c) / (2 * pi) * i2d nD) `mod` nD

detPos :: Int -> (Double, Double)
detPos k = let a = 2 * pi * i2d k / i2d nD in (ringR * cos a, ringR * sin a)

event14 :: [Hot] -> Bool -> R Pair            -- 1 回の同時計数
event14 hot stray = do
  chance <- if stray then fmap (< false14) rnd else pure False
  if chance
    then do { a <- rndInt nD; k <- rndInt (nD - 1); pure (Pair a ((a + 1 + k) `mod` nD) Nothing) }   -- 別々の 2 回の片方ずつを、まちがえて組にしたもの
    else do { p <- birth14 hot; u <- rnd; let { (a, b) = hitRing p (pi * u) }; pure (Pair a b (Just p)) }

lineOf :: (Int, Int) -> (Double, Double)      -- 2 つの検出器を結ぶ線 → 角度 th（0〜π）と位置 s（x·cos th + y·sin th = s）
lineOf (a, b) = if m >= pi then (m - pi, negate s) else (m, s)
  where
    m = (pi * i2d (a + b) / i2d nD) `mod'` (2 * pi)
    s = ringR * cos (pi * i2d (a - b) / i2d nD)

lineCells :: Pair -> [Int]                    -- 線の通るマス（同じマスは続けて数えない）
lineCells p = go (-1) [ j * nG + i | k <- [0 .. n], let t = i2d k / i2d n, let x = ax + (bx - ax) * t, let y = ay + (by - ay) * t
                      , let i = floorI ((x + 1) / 2 * i2d nG), let j = floorI ((1 - y) / 2 * i2d nG), i >= 0, i < nG, j >= 0, j < nG ]
  where
    (ax, ay) = detPos (pA p)
    (bx, by) = detPos (pB p)
    n = max 1 (ceilI (hypot (bx - ax) (by - ay) * i2d nG / 2 / 0.7))
    go :: Int -> [Int] -> [Int]
    go _ [] = []
    go l (c : cs) = if c == l then go l cs else c : go c cs

sinoCell :: Pair -> [Int]                     -- サイノグラムのどこに数えるか
sinoCell p = [ ia * nS + is | is >= 0, is < nS, ia < nA ]
  where
    (th, s) = lineOf (pA p, pB p)
    ia = floorI (th / pi * i2d nA)
    is = floorI ((s + 1) / 2 * i2d nS)

addAll :: (Pair -> [Int]) -> [Pair] -> Vec -> Vec     -- マスに 1 ずつ足す
addAll cells ps = U.modify (\m -> forM_ ps (\p -> forM_ (cells p) (M.unsafeModify m (+ 1))))

ker14 :: Vec
ker14 = hannKernel nS (2 / i2d nS)

smear14 :: Vec -> Int -> Vec -> Vec           -- サイノグラムの k 行目に、フィルタをかけて塗り戻す
smear14 sino k = smearRow nG (filterRow (U.slice (k * nS) nS sino) ker14 (2 / i2d nS)) (pi * (i2d k + 0.5) / i2d nA) 1

data World = World
  { wHot :: [Hot], wSp :: !Int, wStray, wRun :: !Bool, wHeld :: !Int
  , wRng :: !Word32, wCount :: !Int, wSum, wSino :: !Vec
  , wRecent :: [Pair]                         -- 最近の 14 回（古い順）
  , wRows, wWork :: !Vec, wAt :: !Int         -- 再構成の途中：写したサイノグラム、絵、角度の番号
  , wFbp :: !Vec                              -- 再構成が終わった絵
  , wPicS, wPicF :: !Picture }

clearCount :: World -> World
clearCount w = w { wRng = 1400, wCount = 0, wSum = zero, wSino = U.replicate (nA * nS) 0, wRecent = [], wAt = nA, wPicS = grayPic nG nG 0 1 zero, wFbp = zero, wPicF = grayPic nG nG 0 1 zero }
  where zero = U.replicate (nG * nG) 0

start14 :: World
start14 = clearCount (World hotList 2 False True (-1) 0 0 U.empty U.empty [] U.empty U.empty nA U.empty Blank Blank)

main :: IO ()
main = runSketch (sketch "102-14 PET coincidences" start14)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure start14
  , skStep  = \_ _ w -> pure (rebuild (if wRun w then count w else w))
  , skDraw  = draw
  , skEvent = event }

count :: World -> World
count w = w { wRng = s, wCount = wCount w + n, wSum = total, wSino = addAll sinoCell ps (wSino w), wPicS = grayPic nG nG 0 (topV 1 total) total
            , wRecent = let q = wRecent w ++ drop (n - 14) ps in forceList (drop (length q - 14) q) }
  where
    n = at' rate14 (wSp w) 20
    (ps, s) = runSeed (wRng w) (timesR n (event14 (wHot w) (wStray w)))
    total = addAll lineCells ps (wSum w)

rebuild :: World -> World                     -- フィルタをかけた再構成。1 コマに 12 の角度ずつ、終わったら絵を入れかえてまた始める
rebuild w0 = if at1 >= nA then w { wAt = nA, wWork = img, wFbp = img, wPicF = grayPic nG nG 0 (topV 1e-9 img) img } else w { wAt = at1, wWork = img }
  where
    w = if wAt w0 >= nA then w0 { wAt = 0, wRows = wSino w0, wWork = U.replicate (nG * nG) 0 } else w0
    at1 = min nA (wAt w + 12)
    !img = foldl' (\a k -> smear14 (wRows w) k a) (wWork w) [wAt w .. at1 - 1]

geo14 :: Env -> (Float, Float, Float)         -- 輪の絵：座標 1 の長さと、中心
geo14 env = let r = min 190 (min (envW env * 0.125) ((envH env - 330) / 2.4)) in (r, 60 + r * 1.2, 150 + r * 1.2)

-- 保存の前に、絵を作り直す（SVG に入れる画素の記録は、古いものから消えるため）
fresh :: World -> World
fresh w = w { wPicS = grayPic nG nG 0 (topV 1 (wSum w)) (wSum w), wPicF = grayPic nG nG 0 (topV 1e-9 (wFbp w)) (wFbp w) }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "PET coincidences: draw the line between two opposite hits, again and again"
      "drag: move the tracer   space: pause   up/down: speed   C: chance coincidences   R: restart   S: save"
  -- 左：検出器の輪
  , Color (col lineC) (ellipseAt 1.5 cx cy (0.62 * r) (0.8 * r) 0)
  , Pictures [ Color (colA 45 ambC) (circleAt x y (k * d2f (hS h) * r * 1.1)) | h <- wHot w, let (x, y) = pos 1 (hX h, hY h), k <- [4, 3, 2, 1] ]
  , Color (col dimC) (Pictures [ lineW 3 (pos 1 p) (pos 1.05 p) | k <- [0, 2 .. nD - 1], let p = detPos k ])
  , Pictures [ Pictures
      [ Color c (lineW 1.3 (pos 1 a) (pos 1 b)), Color c (Pictures [ circleAt x y 7 | (x, y) <- [pos 1.03 a, pos 1.03 b] ])
      , maybe Blank (\q -> let (x, y) = pos 1 q in Color (colA al inkC) (circleAt x y 4)) (pAt p) ]
      | (k, p) <- zip [1 ..] (wRecent w), let a = detPos (pA p), let b = detPos (pB p), let al = 40 + 200 * k / i2f (length (wRecent w)), let c = colA al (maybe roseC (const iceC) (pAt p)) ]
  , note "detector ring, last 14 events" (cx - r * 1.2) 124 inkC
  , note "amber: tracer (drag)   white: true spots" 40 (cy + r * 1.2 + 22) dimC
  , if wStray w then note "red: chance pairs (two events mixed up)" 40 (cy + r * 1.2 + 42) roseC else Blank
  -- 中：線を重ねた絵、右：フィルタをかけて再構成
  , putPic (wPicS w) nG nG x2 y0 sz sz
  , note "lines simply added up" x2 (y0 - 12) inkC
  , putPic (wPicF w) nG nG x3 y0 sz sz
  , note "with the ramp filter (+ Hann)" x3 (y0 - 12) ambC
  , Color (col mintC) (Pictures [ ringAt (q + d2f ((hX h + 1) / 2) * sz) (y0 + d2f ((1 - hY h) / 2) * sz) (d2f (hS h) * sz * 2 + 12) 1.5 | q <- [x2, x3], h <- wHot w ])
  , tagNote "green ring = true place" (x2 + 14) (y0 + sz - 14) mintC
  -- 下
  , noteS 16 ("coincidences " ++ show (wCount w) ++ "   per frame " ++ show (at' rate14 (wSp w) 20) ++ "   chance pairs " ++ (if wStray w then fmtN (false14 * 100) 0 ++ " %" else "none") ++ " (C)") 40 ty ambC
  , notes 40 (ty + 30) 24 inkC ["one line only says: somewhere on this line. The more lines, the clearer the crossing places", "the grain fades like 1/sqrt(N) with the number of counts N (Poisson, as in sketch 06)"]
  , notes 40 (ty + 78) 20 dimC ["PET shows where the tracer gathers (function), not the shape", "model: no loss or scatter in the body, no positron travel"]
  , drawSelfTest env selfTest ]
  where
    (r, cx, cy) = geo14 env
    pos q (x, y) = (cx + d2f x * q * r, cy - d2f y * q * r)
    sz = min 370 ((envW env - cx - r * 1.2 - 150) / 2)
    x2 = cx + r * 1.2 + 60
    x3 = x2 + sz + 40
    y0 = 140
    ty = max (y0 + sz) (cy + r * 1.2 + 40) + 40

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventMotion _ | wHeld w >= 0 -> pure drag
  EventKey (MouseButton LeftButton) Down _ _ -> pure w { wHeld = lastOr (-1) [ k | (k, h) <- zip [0 ..] (wHot w), hypot (realToFrac (mx - cx) - hX h * realToFrac r) (realToFrac (my - cy) + hY h * realToFrac r) < 26 ] }
  EventKey (MouseButton LeftButton) Up _ _ -> pure w { wHeld = -1 }
  _ -> case keyOf ev of
    Just (KC ' ') -> pure w { wRun = not (wRun w) }
    Just KU -> pure w { wSp = min (length rate14 - 1) (wSp w + 1) }
    Just KD -> pure w { wSp = max 0 (wSp w - 1) }
    Just (KC 'c') -> pure (clearCount w { wStray = not (wStray w) })
    Just (KC 'r') -> pure start14 { wHeld = wHeld w }
    Just (KC 's') -> saveSvg "pet" env (draw env (fresh w)) >> pure w
    _ -> pure w
  where
    (mx, my) = mousePos env
    (r, cx, cy) = geo14 env
    -- 薬の集まりは体の中だけで動かす。動いたら数え直し
    drag = let x = realToFrac ((mx - cx) / r)
               y = realToFrac ((cy - my) / r)
               q = max 1 (hypot (x / 0.5) (y / 0.65))
               moved = [ if k == wHeld w && hypot (hX h - x / q) (hY h - y / q) > 0.004 then (True, h { hX = x / q, hY = y / q }) else (False, h) | (k, h) <- zip [0 ..] (wHot w) ]
           in if any fst moved then clearCount w { wHot = map snd moved } else w

-- ---------- やってみよう ----------
-- 1. ↓ で 1 コマ 1 回にして R。何本くらいで、2 つの集まりが見えはじめる？
-- 2. 2 つの集まりをドラッグで近づけよう。どこまで近づけると 1 つに見える？
-- 3. C で偶然の同時計数を入れると、絵のどこが変わる？（集まりの明るさより、背景が増える）
-- 4. ★ nD（検出器の数）を 60 にすると、絵の細かさはどうなる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("2 つの検出器を結ぶ線は、薬の場所のすぐそば（検出器 1 つのはば " ++ fmtN (pit * 100) 1 ++ " mm 以内）を通る（500 回、最大 " ++ fmtN (far * 100) 1 ++ " mm）", far < pit && far > 0)
  , ("1 つの集まり：線を重ねた絵の最大は、本当の場所から 2 マス以内（4000 回）", off k1 <= 2 && ix s1 k1 > 1000)
  , ("フィルタをかけた絵の最大も 2 マス以内。12 マス離れた所のにじみは減る（" ++ fmtN (away s1) 3 ++ " → " ++ fmtN (away fb) 3 ++ "）", off (argMaxV fb) <= 2 && away fb < 0.5 * away s1)
  , ("数えた回数 = サイノグラムの合計（視野の中の線）", U.sum q1 == 4000)
  , ("薬の量が 2 倍の集まりは、およそ 2 倍明るい（比 " ++ fmtN ratio 2 ++ "、1.5〜2.5）", ratio > 1.5 && ratio < 2.5)
  , ("同じ種なら同じ線の列、ちがう種ならちがう", mk 7 == mk 7 && mk 7 /= mk 8) ]
  where
    pit = 2 * pi * ringR / i2d nD
    far = foldl' max 0 (withSeed 14 (timesR 500 (do
      p@(x, y) <- birth14 hotList
      u <- rnd
      let (th, s) = lineOf (hitRing p (pi * u))
      pure (abs (x * cos th + y * sin th - s)))))
    run' hot n seed stray = let ps = withSeed seed (timesR n (event14 hot stray))
                            in (addAll lineCells ps (U.replicate (nG * nG) 0), addAll sinoCell ps (U.replicate (nA * nS) 0))
    cell x y = ((x + 1) / 2 * i2d nG - 0.5, (1 - y) / 2 * i2d nG - 0.5)
    (s1, q1) = run' [Hot 0.3 (-0.4) 0.02 1] 4000 3 False
    k1 = argMaxV s1
    (cx, cy) = cell 0.3 (-0.4)
    off k = hypot (i2d (k `mod` nG) - cx) (i2d (k `div` nG) - cy)
    fb = foldl' (\a k -> smear14 q1 k a) (U.replicate (nG * nG) 0) [0 .. nA - 1]
    away a = abs (ix a (jsRound cy * nG + jsRound cx - 12)) / ix a (argMaxV a)
    two = fst (run' [Hot 0.4 0 0.02 0.67, Hot (-0.4) 0 0.02 0.33] 6000 5 False)
    near9 x = let (a, b) = cell x 0 in foldl' max 0 [ ix two ((jsRound b + j) * nG + jsRound a + i) | j <- [-1, 0, 1], i <- [-1, 0, 1] ]
    ratio = near9 0.4 / near9 (-0.4)
    mk seed = intHash [fst (run' hotList 200 seed True)]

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

ceilI :: Double -> Int
ceilI v = ceiling (clampv v (-1e15) 1e15)

-- JavaScript の Math.round（.5 は大きいほうへ）
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

-- いちばん大きい値の番号（同点なら小さい番号）
argMaxV :: Vec -> Int
argMaxV v = fst (U.ifoldl' (\(b, m) k x -> if x > m then (k, x) else (b, m)) (0, ix v 0) v)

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

rndInt :: Int -> R Int                        -- 0〜n−1 の整数
rndInt n = fmap (\u -> min (n - 1) (floorI (u * i2d n))) rnd

timesR :: Int -> R a -> R [a]                 -- n 回くり返して結果を順に集める
timesR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else m >>= \x -> x `seq` go (k - 1) (x : acc)

runSeed :: Word32 -> R a -> (a, Word32)       -- 状態 s から続けて引き、結果と次の状態
runSeed s m = runR m s

-- ---- 値を 1e-6 に丸めた整数の列のハッシュ（FNV-1a 32 ビット）。同じ中身なら同じ数
intHash :: [U.Vector Double] -> Word32
intHash = foldl' (U.foldl' byte4) 0x811c9dc5
  where byte4 h v = let q = fromIntegral (fromIntegral (jsRound (v * 1e6)) :: Int32) :: Word32
                    in foldl' (\g k -> (g `xor` ((q `shiftR` (8 * k)) .&. 255)) * 16777619) h [0 .. 3]

-- ---- 数の列 → 白黒の絵（w × h のマス、0 行目が上。色は作るときに 1 回だけ計算し、できた絵を使い回す）
-- a の値 lo → 黒、hi → 青白い白
grayPic :: Int -> Int -> Double -> Double -> Vec -> Picture
grayPic w h lo hi a = pixelImage w h 1 (\i j -> let v = clampv ((ix a (j * w + i) - lo) * k) 0 255 in (w8 (v * 0.95), w8 (v * 0.985), w8 v))
  where k = 255 / (if hi == lo then 1 else hi - lo)

-- w × h の絵を、左上 (x, y)、大きさ bw × bh に、枠をつけて置く
putPic :: Picture -> Int -> Int -> Float -> Float -> Float -> Float -> Picture
putPic pic w h x y bw bh = Pictures [imageTL x y bw bh w h pic, Color (col lineC) (frameTL 1 x y bw bh)]

-- ---- 断面を計算する道具（平行な線の CT）。1 つの角度の投影 → ランプフィルタ → 塗り戻し
-- ランプフィルタ（|周波数| に比例）を位置の世界で書いたもの：0 番目 1/(4ds²)、奇数 −1/(π²k²ds²)、偶数 0
rampKernel :: Int -> Double -> Vec
rampKernel n ds = U.generate n (\k -> if k == 0 then 1 / (4 * ds * ds) else if odd k then -1 / (pi * pi * i2d k * i2d k * ds * ds) else 0)

hannKernel :: Int -> Double -> Vec            -- ランプ × ハン窓（高い周波数をおさえる）
hannKernel n ds = U.generate n (\k -> 0.5 * ix h k + 0.25 * (ix h (abs (k - 1)) + ix h (k + 1)))
  where h = rampKernel (n + 1) ds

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

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
-- 折れ線。gloss の Line は細いので、太さ w のかわりに少しずつずらして重ねる（線分ごとに四角を作るより軽い）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> Pictures [ Translate dx dy (Line pts) | (dx, dy) <- shifts ]
  _ -> Blank
  where shifts | w <= 1.2 = [(0, 0)]
               | w <= 1.7 = [(0, 0), (0.4, 0.6)]
               | otherwise = [(-0.5, -0.5), (0.5, -0.5), (0.5, 0.5), (-0.5, 0.5)]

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

ringAt :: Float -> Float -> Float -> Float -> Picture   -- 直径 d、太さ wt の輪
ringAt x y d wt = Translate x y (ring (max 0 d / 2) wt)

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
