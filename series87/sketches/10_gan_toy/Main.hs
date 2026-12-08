-- ============================================
-- 10 生成器と識別器（GAN のおもちゃ版）─ 生成器 G（2 → 32 → 32 → 2）は乱数 z を平面の点に変え、識別器 D（2 → 32 → 32 → 1）は
-- 点が「本物のデータ」か「G が作った偽物」かを見分ける。D は見分けが上手になるように、G は D をだませるように、交互に学習する
-- （非飽和の損失：G は −log D(G(z)) を小さくする）。背景 = D が「本物」と思う度合い、黄色 = 本物、紫 = G の点。
-- G が一部の山だけを作るようになる「モード崩壊」も起きる。M で G を急がせると起きやすい。ノイズを少しずつ消して作る拡散モデルはシリーズ 88 へ
-- 操作：1 2 データ（8 つの山 / 輪） / M G を急がせる / スペース 止める・動かす / R 最初から / N 種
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
import Numeric (log1p)
batch10, hid10 :: Int
batch10 = 64                                  -- ★ バッチの大きさ
hid10 = 32                                    -- ★ 隠れ層の大きさ

lrD10, lrG10 :: Double
lrD10 = 0.002                                 -- ★ ふつうの学習率（M で G を 5 倍・D を 1/4 に）
lrG10 = 0.001

range10 :: Double
range10 = 1.8                                 -- 表示の範囲（−1.8〜1.8）

stepsPerFrame :: Int
stepsPerFrame = 3                             -- ★ 1 コマに学習する回数

type P2 = U.Vector Double                     -- 平面の点 (x, y)

data World = World
  { wSeed, wData, wStep :: !Int
  , wRun, wFast :: !Bool
  , wG, wD :: Mlp
  , wAG, wAD :: Adam
  , wLD, wLG, wCov :: [Double]
  , wHeat  :: Picture
  , wGpts, wRpts :: [P2]
  , wTest  :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "87-10 Toy GAN" (restart10 world0))
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure (restart10 world0) { wTest = selfTest }
  , skStep  = \env _ w -> pure (step env w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World 1 0 0 True False [] [] (Adam 0 [] []) (Adam 0 [] []) [] [] [] Blank [] [] []

sig :: Double -> Double
sig v = 1 / (1 + exp (negate v))

softplus :: Double -> Double
softplus v = if v > 0 then v + log1p (exp (negate v)) else log1p (exp v)

-- 本物のデータ：8 つの山（輪の上に等間隔）か、輪
realPt :: Int -> R P2
realPt kind = if kind == 0
  then do
    k <- rndInt 8
    let a = (2 * pi * i2d k) / 8
    nx <- randn
    ny <- randn
    pure (U.fromList [cos a + 0.06 * nx, sin a + 0.06 * ny])
  else do
    u <- rnd
    r0 <- randn
    let a = 2 * pi * u
        r = 1 + 0.05 * r0
    pure (U.fromList [r * cos a, r * sin a])

ganMake :: R (Mlp, Mlp)
ganMake = (,) <$> mlpMake [2, hid10, hid10, 2] [ATanh, ATanh, ALin] 1 <*> mlpMake [2, hid10, hid10, 1] [ATanh, ATanh, ALin] 1

randPt :: R P2
randPt = do { a <- randn; b <- randn; pure (U.fromList [a, b]) }

-- D の損失 = Σ softplus(−D(本物)) + Σ softplus(D(偽物))（平均）。gD があれば勾配を足しこむ
dLossM :: Mlp -> [P2] -> [P2] -> Maybe (GradM s) -> ST s Double
dLossM d reals fakes gD = do
  l1 <- foldlR' reals 0 $ \acc x -> do
    let f = mlpFwd d x
        l = outAt (lastOr x f) 0
    forM_ gD $ \g -> mlpBwd d f (U.singleton (sig l - 1)) (Just g)
    pure (acc + softplus (negate l))
  l2 <- foldlR' fakes l1 $ \acc x -> do
    let f = mlpFwd d x
        l = outAt (lastOr x f) 0
    forM_ gD $ \g -> mlpBwd d f (U.singleton (sig l)) (Just g)
    pure (acc + softplus l)
  pure (l2 / i2d (length reals + length fakes))

dLoss :: Mlp -> [P2] -> [P2] -> Double
dLoss d reals fakes = runST (dLossM d reals fakes Nothing)

-- G の損失 = Σ softplus(−D(G(z)))（非飽和）。D を通して G へ逆伝播（D の重みは動かさない）
gLossM :: Mlp -> Mlp -> [P2] -> Maybe (GradM s) -> ST s Double
gLossM g d zs gG = do
  l <- foldlR' zs 0 $ \acc z -> do
    let fg = mlpFwd g z
        x = lastOr z fg
        fd = mlpFwd d x
        lv = outAt (lastOr x fd) 0
    forM_ gG $ \gr -> do
      gx <- mlpBwd d fd (U.singleton (sig lv - 1)) Nothing
      mlpBwd g fg gx (Just gr)
    pure (acc + softplus (negate lv))
  pure (l / i2d (length zs))

gLoss :: Mlp -> Mlp -> [P2] -> Double
gLoss g d zs = runST (gLossM g d zs Nothing)

foldlR' :: Monad m => [a] -> b -> (b -> a -> m b) -> m b
foldlR' xs z f = go z xs where
  go !acc [] = pure acc
  go !acc (y : ys) = f acc y >>= \a -> go a ys

-- D を 1 回、G を 1 回
trainGan :: (Mlp, Mlp) -> (Adam, Adam) -> Int -> Bool -> R ((Mlp, Mlp), (Adam, Adam), (Double, Double))
trainGan (g, d) (ag, ad) kind fast = do
  trip <- replicateR batch10 ((,,) <$> realPt kind <*> fmap (mlpOut g) randPt <*> randPt)
  let reals = [ a | (a, _, _) <- trip ]
      fakes = [ b | (_, b, _) <- trip ]
      zs = [ c | (_, _, c) <- trip ]
      (ld, grD) = runST $ do { gm <- mlpZeroM d; l <- dLossM d reals fakes (Just gm); gr <- freezeGrad gm; pure (l, gr) }
      (d', ad') = adamStep d grD ad (if fast then lrD10 / 4 else lrD10) (1 / i2d (2 * batch10))
      (lg, grG) = runST $ do { gm <- mlpZeroM g; l <- gLossM g d' zs (Just gm); gr <- freezeGrad gm; pure (l, gr) }
      (g', ag') = adamStep g grG ag (if fast then lrG10 * 5 else lrG10) (1 / i2d batch10)
  pure ((g', d'), (ag', ad'), (ld, lg))

-- 8 つの区画（山）のうち、G の点が 2% 以上来ている数
coverage :: [P2] -> Int -> Int
coverage pts kind =
  let cnt = foldl' (\c p -> let x = outAt p 0
                                y = outAt p 1
                            in if kind == 0
                                 then [ if hypot (x - cos a) (y - sin a) < 0.3 then v + 1 else v | (k, v) <- zip [0 :: Int ..] c, let a = (2 * pi * i2d k) / 8 ]
                                 else let r = hypot x y
                                          sec = floorI (jsMod (atan2 y x + 2 * pi) (2 * pi) / (pi / 4)) `mod` 8
                                      in if r > 0.75 && r < 1.25 then modifyAt sec (+ 1) c else c) (replicate 8 (0 :: Int)) pts
  in length (filter (\c -> i2d c >= 0.02 * i2d (length pts)) cnt)

restart10 :: World -> World
restart10 w =
  let ((g, d), rp) = withSeed (wSeed w) ((,) <$> ganMake <*> replicateR 300 (realPt (wData w)))
  in refresh10 w { wG = g, wD = d, wAG = adamMake g, wAD = adamMake d, wRpts = rp, wStep = 0, wLD = [], wLG = [], wCov = [] }

refresh10 :: World -> World
refresh10 w =
  let gp = withSeed 4242 (replicateR 400 (fmap (mlpOut (wG w)) randPt))
      heat = U.generate (48 * 48) (\p -> let (j, i) = p `divMod` 48 in sig (outAt (mlpOut (wD w) (U.fromList [range10 * (i2d (2 * i + 1) / 48 - 1), negate range10 * (i2d (2 * j + 1) / 48 - 1)])) 0))
      pic = heat `seq` imgPic 0 0 48 48 48 48 (\i j -> let v = U.unsafeIndex heat (j * 48 + i) in (w8 (20 + 70 * v), w8 (36 + 80 * v), w8 (28 + 40 * v)))
  in w { wGpts = gp, wHeat = pic }

step :: Env -> World -> World
step env w = if not (wRun w && wStep w < 30000) then w else
  let ((gd, ads, (sd, sg)), _) = runWith (rngOf (wSeed w * 100003 + wStep w + 1)) $
        foldlR (\(m, a, (x, y)) _ -> do { (m', a', (ld, lg)) <- trainGan m a (wData w) (wFast w); pure (m', a', (x + ld, y + lg)) }) ((wG w, wD w), (wAG w, wAD w), (0, 0)) [1 .. stepsPerFrame]
      w1 = w { wG = fst gd, wD = snd gd, wAG = fst ads, wAD = snd ads, wStep = wStep w + stepsPerFrame
             , wLD = wLD w ++ [sd / i2d stepsPerFrame], wLG = wLG w ++ [sg / i2d stepsPerFrame] }
  in if envFrame env `mod` 8 == 0 then let w2 = refresh10 w1 in w2 { wCov = wCov w2 ++ [i2d (coverage (wGpts w2) (wData w2))] } else w1

draw :: Env -> World -> Picture
draw env w = view env
  [ board env
  , hudTitle env "Generator and discriminator (toy GAN): G learns to fool D, D learns to tell them apart"
      "1 2 data (8 peaks / ring)   M rush G   Space stop / run   R restart   N seed"
  , placePic 40 110 600 600 48 48 (wHeat w)
  , Color (col linec) (frameTL 1 40 110 600 600)
  , Color (colA 150 sun) (Pictures [ circleAt (xOf (outAt p 0)) (yOf (outAt p 1)) 5 | p <- wRpts w ])
  , Color (colA 220 orc) (Pictures [ circleAt (xOf (clampv (outAt p 0) (-range10) range10)) (yOf (clampv (outAt p 1) (-range10) range10)) 5 | p <- wGpts w ])
  , note "Background: brighter = D thinks \"real\". Yellow = real data, purple = points made by G" 40 736 dimc 14
  -- ---- 右
  , note ("trained " ++ show (wStep w) ++ " times" ++ (if wRun w then "" else " (stopped)") ++ "   data: " ++ (if wData w == 1 then "ring" else "8 peaks") ++ "   seed " ++ show (wSeed w)) px 126 ink 15
  , if wFast w then note "M: rushing G (G learning rate x5, D x1/4) -> mode collapse is likely" px 150 coral 14
               else note ("normal learning rates (D " ++ jsNum lrD10 ++ ", G " ++ jsNum lrG10 ++ ")") px 150 dimc 14
  , note ("sectors visited by G " ++ show c ++ " / 8" ++ (if collapsed then "   <- only some are made (mode collapse)" else "")) px 176 (if collapsed then coral else mint) 15
  , plotAxes g1 "frame" "loss (D: tell apart, G: fool). log 2 = 0.69 is a tie" [0, gx1 g1] [0, 0.69, 2]
  , Color (col linec) (Line [(gx g1, gY g1 (log 2)), (gx g1 + gw g1, gY g1 (log 2))])
  , drawCurve g1 (wLD w) mint 2
  , drawCurve g1 (wLG w) orc 2
  , note "D" (gx g1 + gw g1 + 8) (gY g1 (lastOr 0 (wLD w)) + 4) mint 14
  , note "G" (gx g1 + gw g1 + 8) (gY g1 (lastOr 0 (wLG w)) + 4) orc 14
  , plotAxes g2 "(every 8 frames)" "sectors visited by G's points (8 = every peak is made)" [0, gx1 g2] [0, 4, 8]
  , drawCurve g2 (wCov w) sun 2
  , note "A GAN is a two-player game, so the losses need not keep falling." px 640 dimc 14
  , note "G's points gather where D is easy to fool, then run when D sees through" px 662 dimc 14
  , note "Tiny networks trained here (a few thousand weights), no pretrained model" px 684 dimc 14
  , drawSelfTest env (wTest w) ]
  where
    xOf v = 40 + (f2 v / f2 range10 + 1) * 300
    yOf v = 110 + (1 - f2 v / f2 range10) * 300
    px = 690
    c = floorI (lastOr 0 (wCov w))
    collapsed = c <= 4 && wStep w > 1500
    g1 = G (px + 30) 220 510 160 0 (max 100 (i2d (length (wLD w)))) 0 2
    g2 = G (px + 30) 440 510 120 0 (max 50 (i2d (length (wCov w)))) 0 8

event :: Env -> Event -> World -> IO World
event _ ev w = case ev of
  EventKey (SpecialKey KeySpace) Down _ _ -> pure w { wRun = not (wRun w) }
  EventKey (Char c) Down _ _
    | c == '1' || c == '2' -> pure (restart10 w { wData = ord c - ord '1' })
    | c == 'm' || c == 'M' -> pure w { wFast = not (wFast w) }
    | c == 'r' || c == 'R' -> pure (restart10 w)
    | c == 'n' || c == 'N' -> pure (restart10 w { wSeed = wSeed w + 1 })
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 8 つの山のデータで、紫の点は全部の山に行く？ 何回かためすと（N）、うまくいく種とそうでない種がある
-- 2. M で G を急がせると、何が起きる？ 区画の数のグラフを見よう
-- 3. ★ hid10 を 8 にすると、輪をなめらかに作れる？
-- 4. D の背景がほぼ一様な灰色になるのはどんなとき？（D が見分けられない = G がうまくいっている、または D が弱すぎる）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let (((wD, nD), (wG, nG)), _) = runWith (rngOf 101) $ do
        (g, d) <- ganMake
        trip <- replicateR 4 ((,,) <$> realPt 0 <*> randPt <*> randPt)
        let reals = [ a | (a, _, _) <- trip ]
            fakes = [ b | (_, b, _) <- trip ]
            zs = [ c | (_, _, c) <- trip ]
            grD = runST $ do { gm <- mlpZeroM d; _ <- dLossM d reals fakes (Just gm); freezeGrad gm }
            grG = runST $ do { gm <- mlpZeroM g; _ <- gLossM g d zs (Just gm); freezeGrad gm }
            hh = 1e-5
            lyr m l = at' m l (Layer U.empty U.empty 0 0 ALin)
            fd m l i an f = let keep = outAt (lW (lyr m l)) i
                                num = (f (mlpSetW m l i (keep + hh)) - f (mlpSetW m l i (keep - hh))) / (2 * hh)
                            in if abs an > 1e-5 then Just (relErr an num) else Nothing
            grW gs l i = outAt (fst (at' gs l (U.empty, U.empty))) i
            check30 m gs dv f = foldlR (\(wst, n) _ -> do
                                          l <- rndInt 3
                                          i <- rndInt (U.length (lW (lyr m l)))
                                          pure (case fd m l i (grW gs l i / dv) f of { Just r -> (max wst r, n + 1); Nothing -> (wst, n) })) (0, 0 :: Int) [1 .. 30 :: Int]
        a <- check30 d grD 8 (\dm -> dLoss dm reals fakes)   -- 損失は 8 点の平均なので、足しこんだ勾配を 8 で割る
        b <- check30 g grG 4 (\gm -> gLoss gm d zs)
        pure (a, b)
      (l0, l1) = withSeed 102 $ do
        (g, d) <- ganMake
        fixed <- replicateR 64 (fmap (mlpOut g) randPt)
        rs <- replicateR 64 (realPt 0)
        let st0 = adamMake d
            (dEnd, _) = foldl' (\(dm, st) _ -> let gr = runST $ do { gm <- mlpZeroM dm; _ <- dLossM dm rs fixed (Just gm); freezeGrad gm }
                                               in adamStep dm gr st (lrD10 * 2) (1 / 128)) (d, st0) [1 .. 150 :: Int]
        pure (dLoss d rs fixed, dLoss dEnd rs fixed)
      run s = withSeed s $ do
        (g, d) <- ganMake
        ((g', _), _) <- foldlR (\(m, a) _ -> do { (m', a', _) <- trainGan m a 0 False; pure (m', a') }) ((g, d), (adamMake g, adamMake d)) [1 .. 10 :: Int]
        pure (hashQ (hVec (lW (at' g' 2 (Layer U.empty U.empty 0 0 ALin)))))
      peaks = [ U.fromList [cos (i2d k * pi / 4), sin (i2d k * pi / 4)] | k <- [0 .. 7 :: Int] ]
  in [ ("D の勾配（逆伝播）= 差分（" ++ show nD ++ " か所、相対誤差 " ++ toExpN 1 wD ++ " < 1e-4）", nD >= 20 && wD < 1e-4)
     , ("G の勾配（D を通した逆伝播）= 差分（" ++ show nG ++ " か所、相対誤差 " ++ toExpN 1 wG ++ " < 1e-4）", nG >= 20 && wG < 1e-4)
     , ("G を止めて D だけ 150 回学習すると、D の損失が下がる（" ++ fmtN l0 3 ++ " → " ++ fmtN l1 3 ++ "、半分未満）", l1 < 0.5 * l0)
     , ("同じ種 → 10 回学習した G の重みの指紋が一致、ちがう種 → ちがう", run 3 == run 3 && run 3 /= run 4)
     , ("区画の数え方：8 つの山の中心に 1 点ずつ → 8、1 つの山だけ → 1", coverage peaks 0 == 8 && coverage [U.fromList [1, 0], U.fromList [1.02, 0.01]] 0 == 1) ]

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
