-- ============================================
-- 09 人工網膜の見え方の模型 ─ 目の中の小さな電極の 1 本 1 本が、小さな光の点（フォスフェン）を 1 つ見せる、と単純に考える。
-- 画像をマス目に区切り、マスごとの平均の明るさを、点の明るさ（数段階）にする。光らない点（抜け）も混ぜる。
-- 点の数・明るさの段階・抜けの割合を変えて、文字や記号がどこまで読めるかをためす。目を動かす（マウスで見る場所をずらす）と分かりやすくなる？
-- しくみの模型です。本物の見え方は点がきれいに並ぶわけではなく、人によってもちがいます。使う画像は式で描いた図形だけ
-- ↑↓ 点の数　← → 明るさの段階　Z X 抜けた点の割合　スペース 次の図形　H 元の画像をかくす　N 抜け方　R 最初から　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl')
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32, Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

nPx :: Int
nPx = 128                                     -- 元の画像の 1 辺 [画素]

grids, levels :: [Int]
grids = [4, 8, 16, 32, 64]                    -- ★ 1 辺の点の数（4 → 16 個、64 → 4096 個）
levels = [2, 4, 8, 256]                       -- ★ 明るさの段階（256 = 丸めない）

type Seg = (Double, Double, Double, Double)   -- 太い線分 (x1, y1, x2, y2)（0〜1、左上が原点）

shapes :: V.Vector (String, U.Vector Seg)     -- 図形の名前と、線分の集まり（空 = 丸）
shapes = V.fromList [ (nm, U.fromList s) | (nm, s) <-
  [ ("E", [(0.3, 0.2, 0.3, 0.8), (0.3, 0.2, 0.7, 0.2), (0.3, 0.5, 0.65, 0.5), (0.3, 0.8, 0.7, 0.8)]), ("F", [(0.3, 0.2, 0.3, 0.8), (0.3, 0.2, 0.7, 0.2), (0.3, 0.5, 0.65, 0.5)])
  , ("H", [(0.3, 0.2, 0.3, 0.8), (0.7, 0.2, 0.7, 0.8), (0.3, 0.5, 0.7, 0.5)]), ("A", [(0.5, 0.2, 0.28, 0.8), (0.5, 0.2, 0.72, 0.8), (0.37, 0.58, 0.63, 0.58)])
  , ("arrow up", [(0.5, 0.2, 0.5, 0.8), (0.5, 0.2, 0.3, 0.42), (0.5, 0.2, 0.7, 0.42)]), ("arrow right", [(0.2, 0.5, 0.8, 0.5), (0.8, 0.5, 0.58, 0.3), (0.8, 0.5, 0.58, 0.7)]), ("circle", [])
  , ("cup", [(0.3, 0.28, 0.35, 0.78), (0.35, 0.78, 0.58, 0.78), (0.58, 0.78, 0.63, 0.28), (0.3, 0.28, 0.63, 0.28), (0.63, 0.4, 0.78, 0.42), (0.78, 0.42, 0.75, 0.6), (0.75, 0.6, 0.6, 0.62)]) ] ]

nShape :: Int
nShape = V.length shapes

shapeName :: Int -> String
shapeName k = maybe "?" fst (shapes V.!? k)

-- ---- 元の画像：線分までの距離から明るさ 0〜1（線の太さ 0.1、ふちは 1.5 画素でなめらかに）
segDist :: Double -> Double -> Seg -> Double
segDist x y (x1, y1, x2, y2) = hypot (x - x1 - t * dx) (y - y1 - t * dy)
  where dx = x2 - x1
        dy = y2 - y1
        t = clampv (((x - x1) * dx + (y - y1) * dy) / (dx * dx + dy * dy)) 0 1

picture :: Int -> Double -> Double -> Vec     -- 図形 k を (ox, oy) だけずらして描く
picture k ox oy = U.generate (nPx * nPx) (\p ->
  let (j, i) = p `divMod` nPx
      x = (i2d i + 0.5) / i2d nPx - ox
      y = (i2d j + 0.5) / i2d nPx - oy
      d = if U.null segs then abs (hypot (x - 0.5) (y - 0.5) - 0.28) else U.foldl' (\m s -> min m (segDist x y s)) 9 segs
  in clampv ((0.05 - d) * (i2d nPx / 1.5) + 0.5) 0 1)
  where segs = maybe U.empty snd (shapes V.!? k)

plains :: V.Vector Vec                        -- ずらさない図形（1 度だけ計算する）
plains = V.generate nShape (\k -> picture k 0 0)

blockMean :: Vec -> Int -> Vec                -- n × n のマスごとの平均の明るさ
blockMean im n = U.accumulate (+) (U.replicate (n * n) 0) (U.imap (\p v -> let (j, i) = p `divMod` nPx in ((j `div` b) * n + i `div` b, v / i2d (b * b))) im)
  where b = nPx `div` n

quant :: Int -> Double -> Double              -- 明るさを l 段階に丸める
quant l v = if l >= 256 then v else i2d (jsRound (v * i2d (l - 1))) / i2d (l - 1)

-- 点の明るさ。抜けた点は 0（k 番目の乱数が dropP より小さい点が抜ける）
phosphenes :: Vec -> Int -> Int -> Double -> Int -> Vec
phosphenes im n l dropP seed = U.imap (\k v -> if uniAt (seedOf seed) k < dropP then 0 else quant l v) (blockMean im n)

spread :: Vec -> Int -> Vec                   -- 点 → 画像（マスを同じ明るさで塗る）
spread dt n = U.generate (nPx * nPx) (\p -> let (j, i) = p `divMod` nPx in ix dt ((j `div` b) * n + i `div` b))
  where b = nPx `div` n

rmsErr :: Vec -> Vec -> Double
rmsErr a b = sqrt (meanV (U.zipWith (\p q -> sq (p - q)) a b))

templates :: V.Vector [Vec]                   -- 点の数ごとの、8 つの図形の見本
templates = V.fromList [ [ blockMean p n | p <- V.toList plains ] | n <- grids ]

guess :: Int -> Vec -> Int                    -- 見本とのいちばん高い相関で「読む」機械（gi は点の数の番号）
guess gi dt = argMaxV (U.fromList [ corrOf t dt | t <- maybe [] id (templates V.!? gi) ])

-- 少しずらした図形を機械に読ませる、q 回めのためし（乱数を 1 回に 3 つ使う：横のずれ、たてのずれ、抜け方の種）
readsOk :: Int -> Int -> Double -> Int -> Bool
readsOk gi l dropP q = guess gi (phosphenes (picture k ox oy) n l dropP sd) == k
  where
    n = at' grids gi 4
    k = q `mod` 8
    (ox, oy, sd) = fst (runSeed (seedOf (9000 + n) + rngStep * fromIntegral (3 * q)) ((,,) <$> rndRange (-0.06) 0.06 <*> rndRange (-0.06) 0.06 <*> rndInt 1000000000))

readRate :: Int -> Int -> Double -> Int -> Double   -- 種つきの m 回ためして、機械が正しく読めた割合
readRate gi l dropP m = i2d (length (filter (readsOk gi l dropP) [0 .. m - 1])) / i2d m

errCurves :: V.Vector [Double]                -- 図形ごとの、点の数と元の画像との差（丸めも抜けもないとき）
errCurves = V.map (\p -> [ rmsErr (spread (blockMean p n) n) p | n <- grids ]) plains

thumbs :: V.Vector [(Int, Picture)]           -- 図形ごとの、点の数だけを変えた小さな図
thumbs = V.map (\p -> [ (n, let b = blockMean p n in pixelImage n n 1 (\i j -> let v = ix b (j * n + i) in (w8 (16 + 230 * v), w8 (24 + 208 * v), w8 (36 + 144 * v)))) | n <- grids ]) plains

-- ---- 画面の絵
data Shot = Shot { shSrc, shDots :: !Picture, shErr :: !Double, shGuess, shLost :: !Int }

nDot :: Int
nDot = 256                                    -- 光の点の絵の 1 辺 [画素]（p5.js 版は 320。どの点の数でも割り切れる大きさ）

render :: World -> Shot                       -- 元の画像と、光の点の画像を作り直す
render w = Shot (pixelImage nPx nPx 1 (\i j -> let v = U.unsafeIndex src (j * nPx + i) in (w8 (20 + 220 * v), w8 (30 + 206 * v), w8 (46 + 180 * v))))
                (pixelImage nDot nDot 1 glow) (rmsErr (spread dots n) src) (guess (wGi w) dots) (U.length (U.filter id (U.generate (n * n) (\k -> uniAt (seedOf (wSeed w)) k < wDrop w))))
  where
    n = at' grids (wGi w) 16
    src = picture (wSh w) (fst (wOff w)) (snd (wOff w))
    dots = phosphenes src n (at' levels (wLv w) 4) (wDrop w) (wSeed w)
    c = nDot `div` n
    sg = i2d c * 0.19
    prof = U.generate (2 * c * c + 2) (\d -> exp (negate (i2d d) / (2 * sg * sg)))   -- 1 つの点 = ぼんやり丸い光（ガウス形）
    glow i j = let (cx, rx) = i `divMod` c
                   (cy, ry) = j `divMod` c
                   dx = i2d rx + 0.5 - i2d c / 2
                   dy = i2d ry + 0.5 - i2d c / 2
                   v = U.unsafeIndex dots (cy * n + cx)
                   q = if v > 0 then v * ix prof (jsRound (dx * dx + dy * dy)) else 0
               in (w8 (10 + 236 * q), w8 (14 + 218 * q), w8 (22 + 158 * q))

data World = World { wGi, wLv, wSh, wSeed :: !Int, wDrop :: !Double, wHide, wDirty :: !Bool, wOff :: !(Double, Double), wShot :: !Shot, wAcc :: ![Double], wTry, wHit :: !Int }   -- wAcc は計算の済んだ割合、wTry・wHit は計算中の回数

world0 :: World
world0 = w { wShot = render w }
  where w = World 2 1 0 1039 0.1 False False (0, 0) (Shot Blank Blank 0 0 0) [] 0 0

main :: IO ()
main = runSketch (sketch "103-09 Retinal prosthesis" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> ((V.sum (V.map sum' errCurves) + sum' [ U.sum t | ts <- V.toList templates, t <- ts ]) `seq` pure world0)
  , skStep  = \env _ w -> pure (step env w)
  , skDraw  = draw
  , skEvent = event }

step :: Env -> World -> World
step env w0 = rate (if wDirty w1 then w1 { wDirty = False, wShot = render w1 } else w1)
  where
    aim v size = 0.4 * clampv (realToFrac (v / size)) (-0.5) 0.5
    (ox, oy) = wOff w0
    nx = ox + 0.12 * (aim (fst (envMouse env)) (envW env) - ox)
    ny = oy + 0.12 * (aim (negate (snd (envMouse env))) (envH env) - oy)
    w1 = if hypot (nx - ox) (ny - oy) > 2e-4 then w0 { wOff = (nx, ny), wDirty = True } else w0
    -- 機械が読めた割合は、1 フレームに 6 回ずつためす（48 回で 1 点）
    rate w | length (wAcc w) >= length grids = w
           | wTry w >= 48 = w { wAcc = wAcc w ++ [i2d (wHit w) / 48], wTry = 0, wHit = 0 }
           | otherwise = let !h = length (filter (readsOk (length (wAcc w)) (at' levels (wLv w) 4) (wDrop w)) [wTry w .. wTry w + 5]) in w { wTry = wTry w + 6, wHit = wHit w + h }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Artificial retina (model of the view): how much can be read with a few light dots?"
      ("up/down: dots (" ++ show n ++ " x " ++ show n ++ ")   left/right: brightness (" ++ (if l == 256 then "smooth" else show l ++ " steps") ++ ")   Z X: missing dots (" ++ fmtN (100 * wDrop w) 0 ++ " %)   space: next shape   H: " ++ (if wHide w then "show" else "hide") ++ " the original   N: other missing dots   R: reset   S: save   mouse: move the view")
  -- 左：光の点（大きく）。中：元の画像
  , imageTL 50 130 440 440 nDot nDot (shDots sh), Color (col lineC) (frameTL 1 50 130 440 440)
  , note ("the world seen with " ++ show (n * n) ++ " phosphenes (model)") 50 118 inkC
  , note "original (drawn by formula)" sx 118 inkC
  , if wHide w then Pictures [panelBox sx 130 210 210, notes (sx + 16) 226 20 dimC ["hidden: can you", "read the left one?"]] else imageTL sx 130 210 210 nPx nPx (shSrc sh)
  , Color (col lineC) (frameTL 1 sx 130 210 210)
  -- 中下：数字
  , noteS 16 ("shape: " ++ (if wHide w then "?" else shapeName (wSh w))) sx 376 inkC
  , note ("missing dots " ++ show (shLost sh) ++ " / " ++ show (n * n)) sx 402 dimC, note ("difference (RMS) " ++ fmtN (shErr sh) 3) sx 424 dimC
  , note "a machine that compares" sx 454 dimC, note "with templates says:" sx 473 dimC
  , noteS 16 (if wHide w then "(H to see)" else shapeName (shGuess sh)) sx 496 (if wHide w then dimC else if shGuess sh == wSh w then okC else badC)
  , notes sx 524 19 dimC ["Moving the mouse shifts the", "picture on the grid: looking", "again and again helps"]
  -- 右：機械が読めた割合と、画像の差
  , plotAxes g "number of dots" "share read by the machine (48 tries)" [] [0, 0.125, 0.5, 1], ticks g
  , curveXY g mintC 2.5 (zip [0 ..] (wAcc w)), Pictures [ dotAt g mintC 8 i a | (i, a) <- zip [0 ..] (wAcc w) ], vLine g (col inkC) 1 (i2d (wGi w))
  , plotAxes g2 "number of dots" "difference (no steps, none missing)" [] [0, 0.2, 0.4], ticks g2
  , curveXY g2 ambrC 2.5 (zip [0 ..] (maybe [] id (errCurves V.!? wSh w)))
  -- 下：点の数をくらべる小さな図
  , note "the same shape, only the number of dots differs" 50 614 inkC
  , if wHide w then Blank else Pictures [ imageTL (50 + i2f i * 150) 628 110 110 m m p | (i, (m, p)) <- zip [0 :: Int ..] (maybe [] id (thumbs V.!? wSh w)) ]
  , Pictures [ note (show (m * m) ++ " dots") (50 + i2f i * 150) 758 (if i == wGi w then mintC else dimC) | (i, m) <- zip [0 ..] grids ]
  , notes 830 650 20 dimC ["The dots do not flicker here.", "The machine only compares with templates:", "people see differently. A model, not the", "view of a real device"]
  , drawSelfTest env selfTest ]
  where
    n = at' grids (wGi w) 16
    l = at' levels (wLv w) 4
    sh = wShot w
    sx = 530
    g = graph 850 140 (max 240 (envW env - 910)) 200 0 4 0 1
    g2 = graph 850 440 (gw g) 130 0 4 0 0.4
    ticks q = Pictures [ sayC (show (m * m)) (gX q i) (gy q + gh q + 20) 14 (col dimC) | (i, m) <- zip [0 ..] grids ]

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just KU -> pure w { wGi = min (length grids - 1) (wGi w + 1), wDirty = True }
  Just KD -> pure w { wGi = max 0 (wGi w - 1), wDirty = True }
  Just KR -> pure (redo w { wLv = min (length levels - 1) (wLv w + 1) })
  Just KL -> pure (redo w { wLv = max 0 (wLv w - 1) })
  Just (KC 'x') -> pure (redo w { wDrop = min 0.6 (roundTo 1 (wDrop w + 0.1)) })
  Just (KC 'z') -> pure (redo w { wDrop = max 0 (roundTo 1 (wDrop w - 0.1)) })
  Just (KC ' ') -> pure w { wSh = (wSh w + 1) `mod` nShape, wDirty = True }
  Just (KC 'h') -> pure w { wHide = not (wHide w) }
  Just (KC 'n') -> pure w { wSeed = wSeed w + 1, wDirty = True }
  Just (KC 'r') -> pure world0 { wOff = wOff w, wDirty = True }
  Just (KC 's') -> saveSvg "retinal_prosthesis" env (draw env w) >> pure w
  _ -> pure w
  where redo v = v { wDirty = True, wAcc = [], wTry = 0, wHit = 0 }

-- ---------- やってみよう ----------
-- 1. H で元の画像をかくし、スペースで図形を変えて、となりの人に当ててもらおう。何個の点から読める？
-- 2. 64 個（8 × 8）のとき、マウスで見る場所を動かすと、止めているときより読みやすい？
-- 3. 明るさを 2 段階にするのと、抜けを 30 % にするのとでは、どちらが読みにくい？
-- 4. ★ shapes に自分の図形（線分の集まり）を足してみよう

-- ---- 自己テスト（式で描いた図形だけを使う）
selfTest :: [(String, Bool)]
selfTest =
  [ ("点の数 = 画素の数・丸めなし・抜けなしなら、元の画像と同じ（1e-9 以内、8 つの図形）", length ps == 8 && all (\im -> rmsErr (spread (phosphenes im nPx 256 0 1) nPx) im < 1e-9 && U.sum im > 100) ps)
  , ("点を 64² → 32² → 16² → 8² と減らすと、どの図形でも差が大きくなる（入れ子のマス目の平均だから必ずそうなる）", and [ and (zipWith (<) es (drop 1 es)) | im <- ps, let es = [ rmsErr (spread (blockMean im n) n) im | n <- [64, 32, 16, 8] ] ])
  , ("マスの平均をとっても、全体の平均の明るさは変わらない", all (\n -> near (meanV (blockMean (p 3) n)) (meanV (p 3)) 1e-12) [4, 16, 64])
  , ("4 段階に丸めると、明るさは 0・1/3・2/3・1 のどれか", U.all (\v -> near (v * 3) (i2d (jsRound (v * 3))) 1e-9) q && all (\k -> U.any (\v -> jsRound (v * 3) == k) q) [0 .. 3])
  , ("抜けの割合 30 % の設定で、4096 個のうち " ++ fmtN (100 * miss) 0 ++ " % が光らない（±4 % 以内）", near miss 0.3 0.04)
  , ("機械が読めた割合は、16 個の点（" ++ fmtN (100 * a4) 0 ++ " %）より 1024 個の点（" ++ fmtN (100 * a32) 0 ++ " %）のほうが 20 % 以上高い", a32 >= a4 + 0.2) ]
  where
    ps = V.toList plains
    p k = at' ps k U.empty
    q = phosphenes (p 0) 16 4 0 1
    miss = i2d (U.length (U.filter (== 0) (phosphenes (U.replicate (nPx * nPx) 1) 64 256 0.3 2))) / 4096
    a4 = readRate 0 4 0.1 48
    a32 = readRate 3 4 0.1 48

-- ==================================================
-- ここから下は「脳と機械をつなぐ道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（夜明けの実験室：青みがかった黒、ミントとやわらかいマゼンタ、オフホワイトの文字）
type Vec = U.Vector Double                    -- 信号や数の列

type RGB = (Float, Float, Float)

bgC :: RGB
bgC = (11, 17, 28)                            -- 背景（夜明け前の青みがかった黒）

inkC :: RGB
inkC = (240, 236, 226)                        -- 文字（オフホワイト）

mintC :: RGB
mintC = (122, 226, 190)

ambrC :: RGB
ambrC = (246, 200, 110)

okC :: RGB
okC = (122, 226, 150)

badC :: RGB
badC = (255, 116, 116)

dimC :: RGB
dimC = (150, 168, 186)

panelC :: RGB
panelC = (20, 30, 46)

lineC :: RGB
lineC = (52, 72, 96)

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

-- いちばん大きい値の番号（同点なら小さい番号）
argMaxV :: U.Vector Double -> Int
argMaxV v = if U.null v then 0 else U.maxIndexBy (\a b -> if a < b then LT else GT) v

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

-- 配列の i 番目（なければ 0）
ix :: U.Vector Double -> Int -> Double
ix v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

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

-- 小数 d 桁に丸めた数（JavaScript の +v.toFixed(d)）
roundTo :: Int -> Double -> Double
roundTo d v = if isFin v then signum v * fromRational (fromIntegral (floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer) / 10 ^ d) else 0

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

sq :: Double -> Double
sq v = v * v

sum' :: [Double] -> Double                    -- 前から順に足す
sum' = foldl' (+) 0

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

-- 乱数を順に引く計算（p5.js 版で rnd() を呼ぶ順をそのまま書ける）
newtype R a = R { runR :: Word32 -> (a, Word32) }

instance Functor R where
  fmap f (R g) = R (\s -> case g s of (a, !s') -> (f a, s'))

instance Applicative R where
  pure a = R (\s -> (a, s))
  R f <*> R g = R (\s -> case f s of (h, !s1) -> case g s1 of (a, !s2) -> (h a, s2))

instance Monad R where
  R g >>= k = R (\s -> case g s of (a, !s1) -> runR (k a) s1)

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\s -> (uniAt s 0, s + rngStep))

rndRange :: Double -> Double -> R Double      -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd

rndInt :: Int -> R Int                        -- 0〜n−1 の整数
rndInt n = fmap (\u -> min (n - 1) (floorI (u * i2d n))) rnd

runSeed :: Word32 -> R a -> (a, Word32)       -- 状態 s から続けて引き、結果と次の状態
runSeed s m = runR m s

-- ---- 統計の小さな道具
corrOf :: Vec -> Vec -> Double                -- 相関係数（−1〜1）
corrOf a b = if saa > 0 && sbb > 0 then sab / sqrt (saa * sbb) else 0
  where
    x = U.map (subtract (meanV a)) a
    y = U.map (subtract (meanV b)) b
    sab = vecDot x y
    saa = vecDot x x
    sbb = vecDot y y

vecDot :: Vec -> Vec -> Double
vecDot a b = U.foldl' (+) 0 (U.zipWith (*) a b)

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

graph :: Float -> Float -> Float -> Float -> Double -> Double -> Double -> Double -> G
graph = G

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
drawSelfTest env rs = say (selfTestLine rs) (envW env - 210) (envH env - 14) 14 (col (if all snd rs then okC else badC))
