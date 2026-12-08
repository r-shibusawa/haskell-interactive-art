-- ============================================
-- 09 形を 2 つの数に縮める（オートエンコーダ）─ 16 × 16 の自作の図形（円・四角・三角、位置と大きさと向きはいろいろ）360 枚を、
-- 符号化側のネットワーク（256 → 32 → 2）で 2 つの数 z に縮め、復号側（2 → 32 → 256）で元にもどすように学習する（勾配は手で書いた逆伝播、Adam）。
-- 左は z の地図：点 = 各図形の z（色と形で種類）、背景 = 地図の各場所の z から復号した図形。マウスを動かすと右に大きく復号する。
-- 地図の上を動くと、形がなめらかに変わる。確率的なしくみ（VAE）で行動を作る話はシリーズ 75 の 13 へ
-- 操作：マウス 地図の上で z を選ぶ / スペース 学習を止める・動かす / R 最初から / N 種
-- ============================================
{-# LANGUAGE BangPatterns #-}
{-# OPTIONS_GHC -O2 #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.Char (ord)
import Data.List (foldl', sortBy)
import Data.Ord (comparing)
import qualified Data.Set as Set
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32, Word8)
import Numeric (floatToDigits, showHex)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import GHC.Float (double2Float, float2Double)
import Data.IORef (IORef, newIORef, atomicModifyIORef')
import System.IO.Unsafe (unsafePerformIO)
import qualified Data.ByteString as B
import qualified Data.ByteString.Internal as BI
import Foreign.Storable (pokeByteOff)
import Graphics.Gloss.Data.Bitmap (BitmapData)
import Art.Runtime (rememberBitmap)

nper9, hid9, batch9 :: Int
nper9 = 120                                   -- ★ 種類ごとの枚数
hid9 = 32                                     -- ★ 隠れ層
batch9 = 16                                   -- ★ バッチの大きさ

lr9 :: Double
lr9 = 0.003                                   -- ★ 学習率

batchesPerFrame :: Int
batchesPerFrame = 4                           -- ★ 1 コマに学習するバッチの数（p5.js 版は 8）

kind9 :: [String]
kind9 = ["circle", "square", "triangle"]

data Glyph = Glyph { gX' :: !(U.Vector Double), gKind :: !Int }
data Ae = Ae { aeEnc, aeDec :: Mlp }
data Ad = Ad { adE, adD :: Adam }

data World = World
  { wSeed, wStep :: !Int
  , wRun   :: !Bool
  , wData  :: [Glyph]
  , wAe    :: Ae
  , wAd    :: Ad
  , wLoss  :: [Double]
  , wZs    :: [(Double, Double)]
  , wBox   :: !(Double, Double, Double, Double)
  , wMos   :: Picture
  , wHov   :: !(Double, Double)
  , wTest  :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "87-09 Autoencoder latent map" (restart9 world0))
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure (restart9 world0) { wTest = selfTest }
  , skStep  = \env _ w -> pure (step env w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World 1 0 True [] (Ae [] []) (Ad (Adam 0 [] []) (Adam 0 [] [])) [] [] (-1, 1, -1, 1) Blank (0, 0) []

-- 16 × 16 の図形（画素の中を 3 × 3 に分けて、入っている割合 = なめらかなふち）
glyph :: Int -> Double -> Double -> Double -> Double -> U.Vector Double
glyph kind cx cy sz ang = U.generate 256 $ \p ->
  let (j, i) = p `divMod` 16
      ca = cos ang
      sa = sin ang
      inside sx sy =
        let x = i2d i + (i2d sx + 0.5) / 3 - cx
            y = i2d j + (i2d sy + 0.5) / 3 - cy
            u = ca * x + sa * y
            v = negate sa * x + ca * y
        in case kind of
             0 -> x * x + y * y < sz * sz
             1 -> abs u < sz * 0.85 && abs v < sz * 0.85
             _ -> and [ not (cos a * x + sin a * y > sz * 0.55) | k <- [0, 1, 2 :: Int], let a = ang + pi / 2 + (2 * pi * i2d k) / 3 ]
      c = length [ () | sy <- [0 .. 2 :: Int], sx <- [0 .. 2 :: Int], inside sx sy ]
  in i2d c / 9

makeData :: Int -> R [Glyph]
makeData n = fmap concat (mapM (\k -> replicateR n (do
  cx <- rndRange (-2) 2
  cy <- rndRange (-2) 2
  sz <- rndRange 3.5 6
  ang <- rndRange 0 pi
  pure (Glyph (glyph k (7.5 + cx) (7.5 + cy) sz ang) k))) [0, 1, 2])

aeMake :: R Ae
aeMake = Ae <$> mlpMake [256, hid9, 2] [ATanh, ALin] 1 <*> mlpMake [2, hid9, 256] [ATanh, ASig] 1

-- 1 枚の損失 = 画素の 2 乗誤差の平均
aeLoss :: Ae -> U.Vector Double -> Double
aeLoss ae x = let y = mlpOut (aeDec ae) (mlpOut (aeEnc ae) x)
              in U.sum (U.zipWith (\a b -> (a - b) * (a - b)) y x) / 256

-- 勾配を gE, gD に足しこむ。戻り値は損失
aeLossGrad :: Ae -> U.Vector Double -> GradM s -> GradM s -> ST s Double
aeLossGrad ae x gE gD = do
  let fe = mlpFwd (aeEnc ae) x
      z = lastOr x fe
      fd = mlpFwd (aeDec ae) z
      y = lastOr z fd
      (l, g) = (U.sum (U.zipWith (\a b -> (a - b) * (a - b)) y x), U.zipWith (\a b -> 2 * (a - b) / 256) y x)
  gz <- mlpBwd (aeDec ae) fd g (Just gD)
  _ <- mlpBwd (aeEnc ae) fe gz (Just gE)
  pure (l / 256)

-- ミニバッチ 1 回
trainStep :: Ae -> Ad -> [Glyph] -> R (Ae, Ad, Double)
trainStep ae ad dat = do
  idx <- replicateR batch9 (rndInt (length dat))
  let dv = map gX' dat
      (l, ge, gd) = runST $ do
        gE <- mlpZeroM (aeEnc ae)
        gD <- mlpZeroM (aeDec ae)
        ls <- mapM (\k -> aeLossGrad ae (at' dv k U.empty) gE gD) idx
        (,,) (sumOf ls) <$> freezeGrad gE <*> freezeGrad gD
      (enc, aE) = adamStep (aeEnc ae) ge (adE ad) lr9 (1 / i2d batch9)
      (dec, aD) = adamStep (aeDec ae) gd (adD ad) lr9 (1 / i2d batch9)
  pure (Ae enc dec, Ad aE aD, l / i2d batch9)

fullLoss :: Ae -> [Glyph] -> Double
fullLoss ae dat = sumOf [ aeLoss ae (gX' d) | d <- dat ] / i2d (length dat)

restart9 :: World -> World
restart9 w =
  let (dat, ae) = withSeed (wSeed w) ((,) <$> makeData nper9 <*> aeMake)
  in refreshMap w { wData = dat, wAe = ae, wAd = Ad (adamMake (aeEnc ae)) (adamMake (aeDec ae)), wStep = 0, wLoss = [] }

-- 全部の z と、地図の範囲と、背景の復号図（10 × 10）
refreshMap :: World -> World
refreshMap w =
  let zs = [ let o = mlpOut (aeEnc (wAe w)) (gX' d) in (outAt o 0, outAt o 1) | d <- wData w ]
      xs = map fst zs
      ys = map snd zs
      mx = 0.1 * (maxL xs - minL xs) + 1e-3
      my = 0.1 * (maxL ys - minL ys) + 1e-3
      box@(b0, b1, b2, b3) = (minL xs - mx, maxL xs + mx, minL ys - my, maxL ys + my)
      decs = U.concat [ mlpOut (aeDec (wAe w)) (U.fromList [b0 + (b1 - b0) * (i2d a + 0.5) / 10, b3 - (b3 - b2) * (i2d b + 0.5) / 10]) | b <- [0 .. 9 :: Int], a <- [0 .. 9 :: Int] ]
      mos = decs `seq` imgPic 0 0 160 160 160 160 (\i j -> let v = outAt decs (((j `div` 16) * 10 + i `div` 16) * 256 + (j `mod` 16) * 16 + i `mod` 16)
                                                          in (w8 (22 + 60 * v), w8 (40 + 90 * v), w8 (31 + 70 * v)))
  in w { wZs = zs, wBox = box, wMos = mos }

step :: Env -> World -> World
step env w =
  let w1 = if wRun w && wStep w < 12000
             then let ((ae, ad, l), _) = runWith (rngOf (wSeed w * 100003 + wStep w + 1)) $
                        foldlR (\(a, d, s) _ -> do { (a', d', l') <- trainStep a d (wData w); pure (a', d', s + l') }) (wAe w, wAd w, 0) [1 .. batchesPerFrame]
                      w' = w { wAe = ae, wAd = ad, wStep = wStep w + batchesPerFrame, wLoss = wLoss w ++ [l / i2d batchesPerFrame] }
                  in if envFrame env `mod` 20 == 0 then refreshMap w' else w'
             else w
      (mx, my) = mouseP env
      (b0, b1, b2, b3) = wBox w1
  in if mx >= 40 && mx < 600 && my >= 110 && my < 670
       then w1 { wHov = (b0 + realToFrac (mx - 40) / 560 * (b1 - b0), b3 - realToFrac (my - 110) / 560 * (b3 - b2)) }
       else w1

-- 16 × 16 の図形を、左上 (x, y)・1 画素 s で、色 c × 値 で描く
showGlyph :: U.Vector Double -> Float -> Float -> Float -> RGB -> Picture
showGlyph img x y s (r, g, b) = imgPic x y (16 * s) (16 * s) 16 16 (\i j -> let v = outAt img (j * 16 + i) in (w8 (realToFrac r * v), w8 (realToFrac g * v), w8 (realToFrac b * v)))

draw :: Env -> World -> Picture
draw env w = view env
  [ board env
  , hudTitle env "Autoencoder: squeeze a 16 x 16 shape into two numbers z, then rebuild it"
      "Mouse choose z on the map   Space stop / run training   R restart   N seed"
  , placePic mx0 my0 ms ms 160 160 (wMos w)
  , Color (col linec) (frameTL 1 mx0 my0 ms ms)
  , Pictures [ Color (col c) (case kd of
                                0 -> ringAt x y 7 1.5
                                1 -> frameTL 1.5 (x - 3) (y - 3) 6 6
                                _ -> thickPath 1.5 [(x, y - 4), (x - 4, y + 3), (x + 4, y + 3), (x, y - 4)])
             | ((zx, zy), d) <- zip (wZs w) (wData w), let x = xOf zx, let y = yOf zy, let kd = gKind d, let c = at' [sun, orc, mint] kd ink ]
  , let hx = xOf (fst (wHov w)); hy = yOf (snd (wHov w))
    in Color (col ink) (Pictures [lineW 2 (hx - 10, hy) (hx + 10, hy), lineW 2 (hx, hy - 10) (hx, hy + 10)])
  , note "Map of z (across z1, up z2)   dots:" mx0 (my0 + ms + 24) ink 14
  , Pictures [ note s (mx0 + 300 + i2f k * 90) (my0 + ms + 24) c 14 | (k, s, c) <- zip3 [0 :: Int ..] kind9 [sun, orc, mint] ]
  , note "Background = the shape decoded from z at that spot. Similar shapes gather nearby" mx0 (my0 + ms + 46) dimc 14
  -- ---- 右：復号と再構成
  , note ("z = (" ++ fmtN (fst (wHov w)) 2 ++ ", " ++ fmtN (snd (wHov w)) 2 ++ ")") px 124 ink 15
  , showGlyph (mlpOut (aeDec (wAe w)) (U.fromList [fst (wHov w), snd (wHov w)])) px 134 12 (255, 230, 150)
  , note "input -> 2 numbers -> rebuilt (4 training shapes)" (px + 220) 124 ink 14
  , Pictures [ Pictures [ showGlyph (gX' d) (px + 220) yy 3 (230, 246, 236), note "->" (px + 278) (yy + 30) dimc 16
                        , showGlyph (mlpOut (aeDec (wAe w)) (mlpOut (aeEnc (wAe w)) (gX' d))) (px + 300) yy 3 (255, 230, 150) ]
             | (k, ix) <- zip [0 :: Int ..] [5, 130, 250, 300], let yy = 134 + i2f k * 54, let d = at' (wData w) ix (Glyph (U.replicate 256 0) 0) ]
  , plotAxes g ("frame (" ++ show batchesPerFrame ++ " batches each)") "reconstruction error (mean squared pixel error)" [0, gx1 g] [0, fixedN 3 (gy1 g)]
  , drawCurve g (wLoss w) sun 2
  , note ("trained " ++ show (wStep w) ++ " batches" ++ (if wRun w then "" else " (stopped)") ++ "   seed " ++ show (wSeed w) ++ "   256 numbers -> 2 -> 256") px 640 ink 14
  , note "Only two numbers get through, so the network packs the most important" px 664 dimc 14
  , note "differences (kind, size, position) into z. Gaps on the map look like no shape at all" px 686 dimc 14
  , drawSelfTest env (wTest w) ]
  where
    mx0 = 40
    my0 = 110
    ms = 560
    px = 650
    (b0, b1, b2, b3) = wBox w
    xOf v = mx0 + f2 ((v - b0) / (b1 - b0)) * ms
    yOf v = my0 + f2 ((b3 - v) / (b3 - b2)) * ms
    g = G (px + 30) 400 540 170 0 (max 100 (i2d (length (wLoss w)))) 0 (maxL (0.02 : take 3 (wLoss w)))

event :: Env -> Event -> World -> IO World
event _ ev w = case ev of
  EventKey (SpecialKey KeySpace) Down _ _ -> pure w { wRun = not (wRun w) }
  EventKey (Char c) Down _ _
    | c == 'r' || c == 'R' -> pure (restart9 w)
    | c == 'n' || c == 'N' -> pure (restart9 w { wSeed = wSeed w + 1 })
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 円と四角のあいだにマウスを置くと、どんな形が出てくる？
-- 2. 学習の最初と最後で、地図の点の並び方はどう変わる？
-- 3. ★ hid9 を 8 にすると、もどした図形はどうなる？ 128 にすると？
-- 4. z を 3 つの数にすると誤差は下がる？（地図には描けなくなる）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let ((worst, nchk), _) = runWith (rngOf 91) $ do
        ae <- aeMake
        let x = glyph 2 7.3 8.1 5 0.4
            (ge, gd) = runST $ do
              gE <- mlpZeroM (aeEnc ae)
              gD <- mlpZeroM (aeDec ae)
              _ <- aeLossGrad ae x gE gD
              (,) <$> freezeGrad gE <*> freezeGrad gD
            hh = 1e-5
            fdW isEnc l i an =
              let m = if isEnc then aeEnc ae else aeDec ae
                  keep = outAt (lW (at' m l (headOr (Layer U.empty U.empty 0 0 ALin) m))) i
                  set v = if isEnc then ae { aeEnc = mlpSetW m l i v } else ae { aeDec = mlpSetW m l i v }
                  num = (aeLoss (set (keep + hh)) x - aeLoss (set (keep - hh)) x) / (2 * hh)
              in if abs an > 1e-5 then Just (relErr an num) else Nothing
            fdB l i an =
              let m = aeDec ae
                  keep = outAt (lB (at' m l (headOr (Layer U.empty U.empty 0 0 ALin) m))) i
                  set v = ae { aeDec = mlpSetB m l i v }
                  num = (aeLoss (set (keep + hh)) x - aeLoss (set (keep - hh)) x) / (2 * hh)
              in if abs an > 1e-5 then Just (relErr an num) else Nothing
            lyr m l = at' m l (Layer U.empty U.empty 0 0 ALin)
            grW gs l i = outAt (fst (at' gs l (U.empty, U.empty))) i
            grB gs l i = outAt (snd (at' gs l (U.empty, U.empty))) i
        foldlR (\(wst, n) _ -> do
                  l <- rndInt 2
                  i <- rndInt (U.length (lW (lyr (aeEnc ae) l)))
                  let r1 = fdW True l i (grW ge l i)
                  k <- rndInt (U.length (lW (lyr (aeDec ae) l)))
                  let r2 = fdW False l k (grW gd l k)
                  kb <- rndInt (lOut (lyr (aeDec ae) l))
                  let r3 = fdB l kb (grB gd l kb)
                      rs = [ r | Just r <- [r1, r2, r3] ]
                  pure (foldl' max wst rs, n + length rs)) (0, 0 :: Int) [1 .. 40 :: Int]
      (l0, l1) = withSeed 92 $ do
        d <- makeData 20
        a2 <- aeMake
        let ad = Ad (adamMake (aeEnc a2)) (adamMake (aeDec a2))
        (a3, _) <- foldlR (\(a, dd) _ -> do { (a', d', _) <- trainStep a dd d; pure (a', d') }) (a2, ad) [1 .. 80 :: Int]
        pure (fullLoss a2 d, fullLoss a3 d)
      full = glyph 0 7.5 7.5 30 0
      emp = glyph 0 7.4 7.4 0.01 0
      cnt = length [ () | k <- [0 .. 2], U.all (\v -> v >= 0 && v <= 1) (glyph k 7.5 7.5 5 0.3) ]
      hd s = hashQ (HA [ hVec (gX' e) | e <- withSeed s (makeData 3) ])
  in [ ("逆伝播の勾配 = 差分で測った勾配（" ++ show nchk ++ " か所、相対誤差の最大 " ++ toExpN 1 worst ++ " < 1e-4）", nchk >= 30 && worst < 1e-4)
     , ("80 バッチの学習で、再構成の誤差が下がる（" ++ fmtN l0 4 ++ " → " ++ fmtN l1 4 ++ "、半分未満）", l1 < 0.5 * l0)
     , ("図形の画素は 0〜1、画面より大きな円はすべて 1、とても小さな円はすべて 0", cnt == 3 && U.all (== 1) full && U.all (== 0) emp)
     , ("同じ種 → 同じ図形のデータ（指紋が一致）、ちがう種 → ちがう", hd 5 == hd 5 && hd 5 /= hd 6) ]

-- ==================================================
-- ここから下は「進化の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする。p5.js 版で Float32Array に入れる値は f32 で同じように丸める
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（温室：深い緑の地、ミントの白い文字、蘭の紫とひまわりの黄色）
type RGB = (Float, Float, Float)

bgc, ink, orc, sun, mint, coral, sky, dimc, panelc, linec, gridc :: RGB
bgc = (14, 26, 20)                            -- 背景（深い緑）
ink = (232, 246, 236)                         -- 文字（ミントがかった白）
orc = (214, 130, 232)                         -- 蘭の紫
sun = (255, 204, 64)                          -- ひまわりの黄色
mint = (120, 220, 170)
coral = (255, 120, 100)
sky = (120, 186, 250)
dimc = (146, 176, 158)
panelc = (22, 40, 31)
linec = (52, 84, 66)
gridc = (20, 36, 28)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- 0〜255 の小数を画素の 1 バイトに（p5.js の pixels と同じく、丸めてはさむ）
w8 :: Double -> Word8
w8 v = if isNaN v then 0 else fromIntegral (max 0 (min 255 (round v :: Int)))

-- Float32Array に入れたときと同じ丸め（単精度）
f32 :: Double -> Double
f32 v = realToFrac (realToFrac v :: Float)

-- 深い緑の地にうすい点（p5.js 版の greenBoard）
board :: Env -> Picture
board env = Pictures
  [ Color (col bgc) (rectTL 0 0 (envW env) (envH env))
  , Color (col gridc) (Pictures [ circleAt x y 3 | x <- takeWhile (< envW env) [20, 60 ..], y <- takeWhile (< envH env) [20, 60 ..] ]) ]

-- 選んだものの枠（p5.js 版の frameSel：少し外側に、太さ sw）
frameSel :: Float -> Float -> Float -> Float -> RGB -> Float -> Picture
frameSel x y w h c sw = Color (col c) (frameTL sw (x - 2) (y - 2) (w + 4) (h + 4))

-- 枠つきの暗い長方形（中身だけ）
panelFill :: Float -> Float -> Float -> Float -> Picture
panelFill x y w h = Color (col panelc) (rectTL x y w h)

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

-- 0〜n−1 の i について順に（速いループ）
loopN :: Int -> (Int -> ST s ()) -> ST s ()
loopN n f = go 0 where go !i = when (i < n) (f i >> go (i + 1))
{-# INLINE loopN #-}

-- +v.toFixed(d)（小数 d けたに丸めた数）
fixedN :: Int -> Double -> Double
fixedN d v = if not (isFin v) then 0 else let n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer
                                              r = fromRational (fromIntegral n / 10 ^ d) :: Double
                                          in if v < 0 then negate r else r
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
-- ---- 指紋（ハッシュ）：数の列を 1e-6 に丸めた整数にして FNV-1a で混ぜる（同じ遺伝子なら同じ指紋。p5.js 版の hashQ）
data HV = HN !Double | HS String | HA [HV]

hashQ :: HV -> String
hashQ v0 = let h = feed 2166136261 v0
               s = showHex h ""
           in replicate (8 - length s) '0' ++ s
  where
    mix :: Word32 -> Int -> Word32
    mix h b = (h `xor` fromIntegral b) * 16777619
    feed :: Word32 -> HV -> Word32
    feed h v = case v of
      HA xs -> mix (foldl' feed h xs) 59
      HS s -> foldl' (\a c -> mix a (ord c)) h s
      HN x -> let q0 = floorI (x * 1e6 + 0.5)
                  go a q k = if k >= (4 :: Int) then a else go (mix a (q `mod` 256)) (q `div` 256) (k + 1)
              in go h q0 0

-- 数の列の指紋
hNums :: [Double] -> HV
hNums = HA . map HN

hVec :: U.Vector Double -> HV
hVec = hNums . U.toList
-- ---- 色の道具：t（0〜1）→ やわらかい色（コサインの配色）。どれも 0〜1
type C3 = (Double, Double, Double)

cosPal :: Double -> Double -> C3
cosPal t ph = let a = 2 * pi * (0.75 * t + ph)
              in (0.52 + 0.43 * cos a, 0.52 + 0.43 * cos (a - 1.0), 0.52 + 0.43 * cos (a - 2.0))   -- 位相を少しずつずらした 3 本の波

-- 画素の色（0〜255 の 3 バイト）
type Px = (Word8, Word8, Word8)

-- 0〜1 の RGB を画素に（p5.js 版の putRGB と同じ丸め）
pxOf01 :: Double -> Double -> Double -> Px
pxOf01 r g b = (w8 (255 * clampv r 0 1), w8 (255 * clampv g 0 1), w8 (255 * clampv b 0 1))

-- 画素の並び（左上から）を w × h の絵にして、左上 (x, y)・幅 dw・高さ dh に広げて置く（p5.js の image）
imgPic :: Float -> Float -> Float -> Float -> Int -> Int -> (Int -> Int -> Px) -> Picture
imgPic x y dw dh iw ih f =
  if iw <= 0 || ih <= 0 then Blank
  else Translate (x + dw / 2) (y + dh / 2) (Scale (dw / i2f iw) (negate dh / i2f ih) (keptBitmap iw ih f))

-- 作っておいて何コマも使う画像のために、画素のバイト列を覚えておく表（SVG 保存で中身を取り出せるように）
keepTable :: IORef [(BitmapData, B.ByteString)]
keepTable = unsafePerformIO (newIORef [])
{-# NOINLINE keepTable #-}

keptBitmap :: Int -> Int -> (Int -> Int -> Px) -> Picture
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
  in bs `seq` Bitmap (keepBitmap bd bs)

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
  Bitmap bd -> Bitmap (touchBitmap bd)
  Translate a b q -> Translate a b (keepPic q)
  Scale a b q -> Scale a b (keepPic q)
  Rotate a q -> Rotate a (keepPic q)
  Color c q -> Color c (keepPic q)
  Pictures qs -> Pictures (map keepPic qs)
  _ -> p

-- 0〜1 の RGB の配列（w × h × 3）を絵に
rgbPic :: Float -> Float -> Float -> Float -> Int -> Int -> U.Vector Double -> Picture
rgbPic x y dw dh iw ih v =
  if U.length v < iw * ih * 3 then Blank
  else imgPic x y dw dh iw ih (\i j -> let o = 3 * (j * iw + i) in pxOf01 (U.unsafeIndex v o) (U.unsafeIndex v (o + 1)) (U.unsafeIndex v (o + 2)))
-- 0〜1 の RGB の配列を、一度だけ絵にしておく（中心が原点、幅 iw・高さ ih。placePic で置く）
unitPic :: Int -> Int -> U.Vector Double -> Picture
unitPic iw ih v = imgPic 0 0 (i2f iw) (i2f ih) iw ih (\i j -> let o = 3 * (j * iw + i) in if o + 2 < U.length v then pxOf01 (U.unsafeIndex v o) (U.unsafeIndex v (o + 1)) (U.unsafeIndex v (o + 2)) else (0, 0, 0))

-- unitPic の絵を、左上 (x, y)・幅 w・高さ h に置く
placePic :: Float -> Float -> Float -> Float -> Int -> Int -> Picture -> Picture
placePic x y w h iw ih p = Translate x y (Scale (w / i2f iw) (h / i2f ih) (keepPic p))
-- ---- 小さなニューラルネット（全結合）。順伝播・逆伝播（手で書いた勾配）・Adam
data Act = ATanh | ASig | ALin deriving (Eq)
data Layer = Layer { lW, lB :: !(U.Vector Double), lIn, lOut :: !Int, lAct :: !Act }
type Mlp = [Layer]
type Grad = [(U.Vector Double, U.Vector Double)]   -- 層ごとの (重みの勾配, かたよりの勾配)

-- sizes = [入力, 隠れ…, 出力]、acts = 層ごとの活性化
mlpMake :: [Int] -> [Act] -> Double -> R Mlp
mlpMake sizes acts sc = mapM one (zip3 sizes (drop 1 sizes) acts)
  where one (nin, nout, a) = do
          w <- replicateR (nin * nout) (fmap (\r -> r * sc / sqrt (i2d nin)) randn)
          pure (Layer (U.fromList w) (U.replicate nout 0) nin nout a)

actFwd :: Act -> Double -> Double
actFwd k z = case k of
  ATanh -> tanh z
  ASig -> 1 / (1 + exp (negate z))
  ALin -> z

actDer :: Act -> Double -> Double             -- 出力 y で書いた微分
actDer k y = case k of
  ATanh -> 1 - y * y
  ASig -> y * (1 - y)
  ALin -> 1

-- 各層の出力（先頭は入力、最後が出力）
mlpFwd :: Mlp -> U.Vector Double -> [U.Vector Double]
mlpFwd m x = x : go x m
  where
    go _ [] = []
    go v (ly : rest) =
      let nin = lIn ly
          w = lW ly
          o = U.generate (lOut ly) $ \j ->
                let r = j * nin
                    sumK !acc i = if i >= nin then acc else sumK (acc + U.unsafeIndex w (r + i) * U.unsafeIndex v i) (i + 1)
                in actFwd (lAct ly) (sumK (U.unsafeIndex (lB ly) j) 0)
      in o : go o rest

mlpOut :: Mlp -> U.Vector Double -> U.Vector Double
mlpOut m x = lastOr x (mlpFwd m x)

type GradM s = [(UM.MVector s Double, UM.MVector s Double)]

mlpZeroM :: Mlp -> ST s (GradM s)
mlpZeroM m = mapM (\ly -> (,) <$> UM.replicate (U.length (lW ly)) 0 <*> UM.replicate (lOut ly) 0) m

freezeGrad :: GradM s -> ST s Grad
freezeGrad = mapM (\(a, b) -> (,) <$> U.freeze a <*> U.freeze b)

-- gOut = 損失の出力についての微分 → gr に足しこむ（Nothing なら足さない）。戻り値は入力についての微分
mlpBwd :: Mlp -> [U.Vector Double] -> U.Vector Double -> Maybe (GradM s) -> ST s (U.Vector Double)
mlpBwd m hs gOut gr = go (reverse (zip3 [0 :: Int ..] m (zip hs (drop 1 hs)))) gOut
  where
    go [] g = pure g
    go ((l, ly, (hin, hout)) : rest) g = do
      let nin = lIn ly
          w = lW ly
      gi <- UM.replicate nin 0
      let mg = case gr of
            Just grs -> case drop l grs of
              (x : _) -> Just x
              [] -> Nothing
            Nothing -> Nothing
          loopJ j = when (j < lOut ly) $ do
            let dz = U.unsafeIndex g j * actDer (lAct ly) (U.unsafeIndex hout j)
                r = j * nin
            when (dz /= 0) $ do
              case mg of
                Just (gw, gb) -> do
                  UM.unsafeModify gb (+ dz) j
                  loopN nin $ \i -> UM.unsafeModify gw (+ dz * U.unsafeIndex hin i) (r + i)
                Nothing -> pure ()
              loopN nin $ \i -> UM.unsafeModify gi (+ dz * U.unsafeIndex w (r + i)) i
            loopJ (j + 1)
      loopJ 0
      g' <- U.freeze gi
      go rest g'

data Adam = Adam { adT :: !Int, adM, adV :: Grad }

adamMake :: Mlp -> Adam
adamMake m = let z = [ (U.replicate (U.length (lW ly)) 0, U.replicate (lOut ly) 0) | ly <- m ] in Adam 0 z z

-- sc = 勾配にかける数（バッチの平均なら 1/バッチ数）
adamStep :: Mlp -> Grad -> Adam -> Double -> Double -> (Mlp, Adam)
adamStep m gr st lr sc =
  let t = adT st + 1
      b1 = 0.9
      b2 = 0.999
      c1 = 1 - b1 ^ t
      c2 = 1 - b2 ^ t
      upd p gg mm vv =
        let gv = U.map (\x -> clampv (x * sc) (-10) 10) gg
            mm' = U.zipWith (\a x -> b1 * a + (1 - b1) * x) mm gv
            vv' = U.zipWith (\a x -> b2 * a + (1 - b2) * x * x) vv gv
            p' = U.zipWith3 (\q a b -> q - lr * (a / c1) / (sqrt (b / c2) + 1e-8)) p mm' vv'
        in (p', mm', vv')
      res = [ let (w', mw, vw) = upd (lW ly) gw mw0 vw0
                  (b', mb, vb) = upd (lB ly) gb mb0 vb0
              in (ly { lW = w', lB = b' }, (mw, mb), (vw, vb))
            | (ly, (gw, gb), (mw0, mb0), (vw0, vb0)) <- zip4' m gr (adM st) (adV st) ]
  in ([ a | (a, _, _) <- res ], Adam t [ b | (_, b, _) <- res ] [ c | (_, _, c) <- res ])
  where zip4' (a : as) (b : bs) (c : cs) (d : ds) = (a, b, c, d) : zip4' as bs cs ds
        zip4' _ _ _ _ = []

-- 層 l の重み（かたより）の i 番目を v に（差分の勾配を測るとき用）
mlpSetW, mlpSetB :: Mlp -> Int -> Int -> Double -> Mlp
mlpSetW m l i v = modifyAt l (\ly -> ly { lW = lW ly U.// [(i, v)] }) m
mlpSetB m l i v = modifyAt l (\ly -> ly { lB = lB ly U.// [(i, v)] }) m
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
-- arr の i 番目を x = xOf i に。長いときは間引いて 600 点まで
drawCurveX :: G -> [Double] -> Color -> Float -> (Int -> Double) -> Picture
drawCurveX g arr c sw xOf =
  let n = length arr
      stride = max 1 ((n + 599) `div` 600)
      pts = [ (gX g (xOf i), gY g v) | (i, v) <- zip [0 ..] arr, i `mod` stride == 0, isFin v ]
  in Color c (polyline sw pts)
drawCurve :: G -> [Double] -> RGB -> Float -> Picture
drawCurve g arr c sw = drawCurveX g arr (col c) sw i2d
drawCurveXs :: G -> [Double] -> [Double] -> RGB -> Float -> Picture
drawCurveXs g arr xs c sw = let xv = U.fromList xs in drawCurveX g arr (col c) sw (\i -> outAt xv i)
-- 凡例：items = [(色, 名前, 点線か)]
legend :: Float -> Float -> [(RGB, String, Bool)] -> Picture
legend x y items = Pictures
  [ Pictures [ Color (col c) (if dsh then dashLine 3 x yy (x + 18) yy 4 3 else lineW 3 (x, yy) (x + 18, yy)), sayLM s (x + 26) yy 14 (col ink) ]
  | (k, (c, s, dsh)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]
-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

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


-- 多角形を長方形 (x0, y0)〜(x1, y1) の中だけに切る（p5.js 版の clip のかわり。サザーランド–ホッジマン法）
clipPoly :: Float -> Float -> Float -> Float -> [(Float, Float)] -> [(Float, Float)]
clipPoly x0 y0 x1 y1 ps0 = foldl' clipEdge ps0 [(\(x, _) -> x - x0), (\(x, _) -> x1 - x), (\(_, y) -> y - y0), (\(_, y) -> y1 - y)]
  where
    clipEdge ps f = case ps of
      [] -> []
      _ -> concat (zipWith (edge f) ps (drop 1 ps ++ take 1 ps))
    edge f a b =
      let da = f a
          db = f b
          cut = let t = da / (da - db) in (fst a + t * (fst b - fst a), snd a + t * (snd b - snd a))
      in if da >= 0 then (if db >= 0 then [a] else [a, cut]) else (if db >= 0 then [cut] else [])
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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col mint else col coral)

-- 相対誤差 |a − b| / max(1e-6, |a| + |b|)（勾配の照合）
relErr :: Double -> Double -> Double
relErr a b = abs (a - b) / max 1e-6 (abs a + abs b)
