-- ============================================
-- 08 ニューラル・セル・オートマトン（おもちゃ版）─ 20 × 20 のマスがそれぞれ 8 つの数（チャンネル）をもち、
-- 周りの様子（自分の値・横の変化・縦の変化 = 決まった 3 × 3 のフィルタ）を小さなネットワーク（隠れ 12）に入れて、次の変化を決める。
-- どのマスも同じネットワーク。1 マスの「種」から 24 ステップ育てた形（チャンネル 3 = 生きている度合い）が目標の花の形に近づくように、
-- 重み 396 個を進化戦略（対になる ± のゆらぎで勾配を見積もる）で少しずつ調整する。元の研究（Growing Neural Cellular Automata, 2020）は
-- 誤差逆伝播（勾配）で学習した。ここは進化戦略で調整する、しくみを小さくしたおもちゃ版。ふつうのセル・オートマトンはシリーズ 3 へ
-- 操作：スペース 学習を止める・動かす / クリック 育っている形をこわす / R 重みを最初から / N 種 / S 保存（SVG）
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

n8, ch8, hid8, t8 :: Int
n8 = 20                                       -- ★ マスの数
ch8 = 8                                       -- ★ チャンネル数
hid8 = 12                                     -- ★ 隠れ層の大きさ
t8 = 24                                       -- ★ 育てるステップ数

pairs8 :: Int
pairs8 = 6                                    -- ★ 進化戦略：± の対の数
sig8, lr8 :: Double
sig8 = 0.04                                   -- ★ ゆらぎの大きさ
lr8 = 0.02                                    -- ★ 学習率（Adam）

stepsPerFrame :: Int
stepsPerFrame = 32                            -- ★ 学習で 1 コマに進めるセル・オートマトンのステップ数（p5.js 版は 1 コマ 10 ms まで）

nin8, npar8 :: Int
nin8 = ch8 * 3
npar8 = hid8 * nin8 + hid8 + ch8 * hid8

sobX, sobY :: U.Vector Double
sobX = U.fromList [-1, 0, 1, -2, 0, 2, -1, 0, 1]
sobY = U.fromList [-1, -2, -1, 0, 0, 0, 1, 2, 1]

type State = U.Vector Float                   -- マス × チャンネル（単精度。p5.js 版の Float32Array と同じ）

data Cfg = Cfg { cfN, cfT :: !Int, cfTgt :: !(U.Vector Double) }

-- 進化戦略の状態：重み θ、Adam の m と v、今の回のゆらぎ ε と、測りおえた誤差
data Es = Es { esTh, esM, esV :: !(U.Vector Double), esT :: !Int, esEps :: [U.Vector Double], esLp, esLm :: [Double], esK :: !Int }

-- 育てている途中の 1 回の誤差の計算（何ステップ目か、今の状態、使う重み）
data Job = Job { jT :: !Int, jS :: !State, jTh :: !(U.Vector Double) }

data World = World
  { wSeed, wIt, wShowT, wHold :: !Int
  , wRun   :: !Bool
  , wEs    :: Es
  , wJob   :: Maybe Job
  , wShow  :: !State
  , wLoss  :: [Double]
  , wTest  :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "87-08 Neural cellular automaton" (restart8 world0))
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure (restart8 world0) { wTest = selfTest }
  , skStep  = \env _ w -> pure (step env w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World 1 0 0 0 True (Es U.empty U.empty U.empty 0 [] [] [] 0) Nothing U.empty [] []

cfg8 :: Cfg
cfg8 = Cfg n8 t8 (flowerMask n8)

-- 目標の形：花びら 4 枚の花（1 = 生きている、0 = 空）
flowerMask :: Int -> U.Vector Double
flowerMask n = let c = (i2d n - 1) / 2
                   sc = i2d n / 20
               in U.generate (n * n) (\p -> let (j, i) = p `divMod` n
                                                dx = i2d i - c
                                                dy = i2d j - c
                                                r = hypot dx dy
                                                th = atan2 dy dx
                                            in if r < sc * (3 + 4.5 * cos (2 * th) ** 2) then 1 else 0)

discMask :: Int -> Double -> U.Vector Double
discMask n rad = let c = (i2d n - 1) / 2 in U.generate (n * n) (\p -> let (j, i) = p `divMod` n in if hypot (i2d i - c) (i2d j - c) < rad then 1 else 0)

-- 真ん中の 1 マスだけ
seedState :: Int -> State
seedState n = let c = ((n `div` 2) * n + n `div` 2) * ch8 in U.generate (n * n * ch8) (\q -> if q >= c + 3 && q < c + ch8 then 1 else 0)

-- 周り 3 × 3 のどこかでチャンネル 3 が 0.1 より大きければ「生きている」
aliveOf :: State -> Int -> U.Vector Bool
aliveOf s n = U.generate (n * n) $ \p ->
  let (j, i) = p `divMod` n
      m = foldl' (\a (jj, ii) -> if jj >= 0 && jj < n && ii >= 0 && ii < n then max a (U.unsafeIndex s ((jj * n + ii) * ch8 + 3)) else a) 0
                 [ (j + dy, i + dx) | dy <- [-1, 0, 1], dx <- [-1, 0, 1] ]
  in m > 0.1

-- 1 ステップ：知覚（自分・横・縦の変化）→ 隠れ層（tanh）→ 変化量を足す
ncaStep :: U.Vector Double -> State -> Int -> State
ncaStep th s n = runST $ do
  let pre = aliveOf s n
      o1 = hid8 * nin8
      o2 = o1 + hid8
      sv k = float2Double (U.unsafeIndex s k)
  out <- UM.replicate (n * n * ch8) (0 :: Float)
  p <- UM.replicate nin8 (0 :: Double)
  h <- UM.replicate hid8 (0 :: Double)
  loopN (n * n) $ \idx -> when (U.unsafeIndex pre idx) $ do
    let (j, i) = idx `divMod` n
        base = idx * ch8
    loopN ch8 $ \c -> do
      let go !k !gx !gy
            | k >= 9 = (gx, gy)
            | otherwise =
                let jj = j + k `div` 3 - 1
                    ii = i + k `mod` 3 - 1
                in if jj < 0 || jj >= n || ii < 0 || ii >= n then go (k + 1) gx gy
                   else let v = sv ((jj * n + ii) * ch8 + c) in go (k + 1) (gx + U.unsafeIndex sobX k * v) (gy + U.unsafeIndex sobY k * v)
          (gx, gy) = go 0 0 0
      UM.unsafeWrite p c (sv (base + c))
      UM.unsafeWrite p (ch8 + c) (gx / 8)
      UM.unsafeWrite p (2 * ch8 + c) (gy / 8)
    loopN hid8 $ \u -> do
      let r = u * nin8
          go !q !z = if q >= nin8 then pure z else do { pq <- UM.unsafeRead p q; go (q + 1) (z + U.unsafeIndex th (r + q) * pq) }
      z <- go 0 (U.unsafeIndex th (o1 + u))
      UM.unsafeWrite h u (tanh z)
    loopN ch8 $ \c -> do
      let r = o2 + c * hid8
          go !u !d = if u >= hid8 then pure d else do { hu <- UM.unsafeRead h u; go (u + 1) (d + U.unsafeIndex th (r + u) * hu) }
      d <- go 0 0
      UM.unsafeWrite out (base + c) (double2Float (clampv (sv (base + c) + d) (-3) 3))
  o <- U.unsafeFreeze out
  let post = aliveOf o n
  pure (U.imap (\q v -> if U.unsafeIndex post (q `div` ch8) then v else 0) o)

-- 生きている度合い（0〜1 に切る）と目標の 2 乗誤差の平均
lossOf :: State -> Cfg -> Double
lossOf s cfg = let n = cfN cfg
                   e = foldl' (\a k -> let d = clampv (float2Double (U.unsafeIndex s (k * ch8 + 3))) 0 1 - U.unsafeIndex (cfTgt cfg) k in a + d * d) 0 [0 .. n * n - 1]
               in e / i2d (n * n)

-- 種から T ステップ育てて誤差を測る
ncaLoss :: U.Vector Double -> Cfg -> Double
ncaLoss th cfg = lossOf (foldl' (\s _ -> ncaStep th s (cfN cfg)) (seedState (cfN cfg)) [1 .. cfT cfg]) cfg

-- 重み：最初の層はランダム、最後の層は 0（最初は何も変わらない）
esMake :: R Es
esMake = do
  w1 <- replicateR (hid8 * nin8) (fmap (* 0.3) randn)
  let th = U.fromList (w1 ++ replicate (npar8 - hid8 * nin8) 0)
      z = U.replicate npar8 0
  pure (Es th z z 0 [] [] [] 0)

esBegin :: Es -> R Es
esBegin es = do
  eps <- replicateR pairs8 (fmap U.fromList (replicateR npar8 randn))
  pure es { esEps = eps, esLp = [], esLm = [], esK = 0 }

-- k 回目に使う重み：θ + σε か θ − σε
esTheta :: Es -> U.Vector Double
esTheta es = let p = esK es `div` 2
                 sg = if odd (esK es) then -1 else 1
             in U.zipWith (\t e -> t + sg * sig8 * e) (esTh es) (at' (esEps es) p (U.replicate npar8 0))

esRecord :: Es -> Double -> Es
esRecord es l = if odd (esK es) then es { esLm = esLm es ++ [l], esK = esK es + 1 } else es { esLp = esLp es ++ [l], esK = esK es + 1 }

-- 勾配の見積もり g = Σ (L+ − L−) ε / (2σ·対の数) → Adam で 1 歩。戻り値：(新しい状態, このあたりの誤差の平均)
esFinish :: Es -> (Es, Double)
esFinish es =
  let g = foldl' (\acc (lp, lm, e) -> let d = (lp - lm) / (2 * sig8 * i2d pairs8) in U.zipWith (\a x -> a + d * x) acc e) (U.replicate npar8 0) (zip3 (esLp es) (esLm es) (esEps es))
      t = esT es + 1
      c1 = 1 - 0.9 ^ t
      c2 = 1 - 0.999 ^ t
      m = U.zipWith (\a x -> 0.9 * a + 0.1 * x) (esM es) g
      v = U.zipWith (\a x -> 0.999 * a + 0.001 * x * x) (esV es) g
      th = U.zipWith3 (\p a b -> p - lr8 / (1 + i2d t / 400) * (a / c1) / (sqrt (b / c2) + 1e-8)) (esTh es) m v
  in (es { esTh = th, esM = m, esV = v, esT = t, esEps = [], esK = 0 }, (sumOf (esLp es) + sumOf (esLm es)) / i2d (2 * pairs8))

esIter :: Es -> Cfg -> R (Es, Double)
esIter es0 cfg = do
  es1 <- esBegin es0
  let es2 = foldl' (\e _ -> esRecord e (ncaLoss (esTheta e) cfg)) es1 [1 .. 2 * pairs8]
  pure (esFinish es2)

restart8 :: World -> World
restart8 w = w { wEs = withSeed (wSeed w) esMake, wIt = 0, wLoss = [], wShow = seedState n8, wShowT = 0, wHold = 0, wJob = Nothing }

-- 学習：1 コマに stepsPerFrame ステップぶん、誤差の計算を進める
train :: Int -> World -> World
train budget w
  | budget <= 0 = w
  | otherwise = case wJob w of
      Nothing ->
        let es0 = wEs w
            es1 = if esK es0 == 0 && null (esEps es0) then withSeed (wSeed w * 1000003 + wIt w + 1) (esBegin es0) else es0
        in train budget w { wEs = es1, wJob = Just (Job 0 (seedState n8) (esTheta es1)) }
      Just jb ->
        let k = min budget (t8 - jT jb)
            s' = foldl' (\s _ -> ncaStep (jTh jb) s n8) (jS jb) [1 .. k]
            t' = jT jb + k
        in if t' < t8 then w { wJob = Just jb { jT = t', jS = s' } } else
             let es1 = esRecord (wEs w) (lossOf s' cfg8)
                 w1 = if esK es1 >= 2 * pairs8
                        then let (es2, l) = esFinish es1 in w { wEs = es2, wLoss = wLoss w ++ [l], wIt = wIt w + 1, wJob = Nothing }
                        else w { wEs = es1, wJob = Nothing }
             in train (budget - k) w1

step :: Env -> World -> World
step env w =
  let w1 = if wRun w then train stepsPerFrame w else w
  in if envFrame env `mod` 3 /= 0 then w1        -- 表示：今の重みで、種から少しずつ育てる
     else if wShowT w1 < 2 * t8 then w1 { wShow = ncaStep (esTh (wEs w1)) (wShow w1) n8, wShowT = wShowT w1 + 1 }
     else if wHold w1 + 1 > 30 then w1 { wShow = seedState n8, wShowT = 0, wHold = 0 }
     else w1 { wHold = wHold w1 + 1 }

draw :: Env -> World -> Picture
draw env w = view env
  [ board env
  , hudTitle env "Neural cellular automaton (toy): every cell grows by the same small network"
      "Space stop / run training   Click damage the growing shape   R reset weights   N seed   S save"
  , panelFill gx gy (i2f n8 * cs) (i2f n8 * cs)
  , Pictures [ Color (colA (255 * f2 a) (f2 (r * 255), f2 (g * 255), f2 (b * 255))) (rectTL (gx + i2f i * cs + 1) (gy + i2f j * cs + 1) (cs - 2) (cs - 2))
             | j <- [0 .. n8 - 1], i <- [0 .. n8 - 1], let bb = (j * n8 + i) * ch8, let a = clampv (sv (bb + 3)) 0 1, a > 0.02
             , let (r, g, b) = cosPal (0.55 + 0.25 * tanh (sv bb)) (0.62 + 0.1 * tanh (sv (bb + 1))) ]
  , note ("Grown steps " ++ show (wShowT w) ++ " / " ++ show (2 * t8) ++ (if wShowT w > t8 then " (beyond the trained " ++ show t8 ++ ": no guarantee)" else "")) gx (gy + i2f n8 * cs + 24) (if wShowT w > t8 then coral else ink) 14
  , note "Colour = channels 0 and 1, opacity = channel 3 (how alive)" gx (gy + i2f n8 * cs + 46) dimc 14
  , note "Target shape" tx 122 ink 15
  , Pictures [ Color (col (if outAt (cfTgt cfg8) (j * n8 + i) > 0 then orc else panelc)) (rectTL (tx + i2f i * 10) (132 + i2f j * 10) 9 9) | j <- [0 .. n8 - 1], i <- [0 .. n8 - 1] ]
  , plotAxes g "evolution strategy steps" "squared error to the target (mean over the +- pairs)" [0, gx1 g] [0, fixedN 3 (gy1 g)]
  , drawCurve g (wLoss w) sun 2
  , note ("Steps " ++ show (wIt w) ++ "   current error " ++ (if null (wLoss w) then "..." else fmtN (last (wLoss w)) 4) ++ (if wRun w then "" else " (stopped)")) px 140 sun 15
  , note (show npar8 ++ " weights   seed " ++ show (wSeed w)) px 166 ink 14
  , note ("One step = draw " ++ show pairs8 ++ " noises eps; with theta + s.eps and theta - s.eps") px 200 dimc 14
  , note ("grow 24 steps each and measure the error (" ++ show (2 * pairs8) ++ " runs)") px 220 dimc 14
  , note ("gradient ~ sum (L+ - L-) eps / (2 s " ++ show pairs8 ++ "), Adam moves the weights") px 240 dimc 14
  , note "The last layer starts at 0, so at first only the seed stays" px 270 dimc 14
  , note "Click to damage the shape: does it repair? (training for repair helps)" px 300 dimc 14
  , drawSelfTest env (wTest w) ]
  where
    gx = 40
    gy = 110
    cs = 22
    tx = 530
    px = 760
    sv k = float2Double (U.unsafeIndex (wShow w) k)
    g = G (tx + 20) 380 660 170 0 (max 50 (i2d (length (wLoss w)))) 0 (maxL (0.05 : take 5 (wLoss w) ++ [0.05]))

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (MouseButton LeftButton) Down _ _ ->
    let (mx, my) = mouseP env
        i = floor ((mx - 40) / 22) :: Int
        j = floor ((my - 110) / 22) :: Int
        hit q = let (jj, ii) = (q `div` ch8) `divMod` n8 in abs (jj - j) <= 2 && abs (ii - i) <= 2
    in pure (if i >= 0 && i < n8 && j >= 0 && j < n8 then w { wShow = U.imap (\q v -> if hit q then 0 else v) (wShow w) } else w)
  EventKey (SpecialKey KeySpace) Down _ _ -> pure w { wRun = not (wRun w) }
  EventKey (Char c) Down _ _
    | c == 'r' || c == 'R' -> pure (restart8 w)
    | c == 'n' || c == 'N' -> pure (restart8 w { wSeed = wSeed w + 1 })
    | c == 's' || c == 'S' -> saveSvg "neural_ca" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 学習を数分つづけて、形がどう変わるか見よう。24 ステップを過ぎると形はどうなる？
-- 2. 育っている途中でクリックしてこわすと、直る？ 直らない？
-- 3. ★ hid8 を 6 にすると、学習は速くなる？ 形は目標に近づける？
-- 4. flowerMask を自分の形（例：星、文字）に変えてみよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let zero = U.replicate npar8 0
      s0 = seedState 12
      s1 = ncaStep zero s0 12
      blob = withSeed 81 $ do
        vals <- foldlR (\acc (j, i, c) -> if c == 3 then pure ((((j * 12 + i) * ch8 + c), 1) : acc) else do { v <- rndRange (-1) 1; pure ((((j * 12 + i) * ch8 + c), double2Float v) : acc) })
                       [] [ (j, i, c) | j <- [4 .. 7], i <- [3 .. 8], c <- [0 .. ch8 - 1] ]
        pure (U.replicate (12 * 12 * ch8) 0 U.// vals)
      b1 = ncaStep zero blob 12
      cnt = length [ () | k <- [0 .. 143], U.unsafeIndex (seedState 12) (k * ch8 + 3) == 1 ]
      cfg = Cfg 12 10 (discMask 12 3.2)
      runES = withSeed 82 $ do
        es <- esMake
        let l0 = ncaLoss (esTh es) cfg
        es' <- foldlR (\e _ -> fmap fst (esIter e cfg)) es [1 .. 15 :: Int]
        pure (l0, ncaLoss (esTh es') cfg, hashQ (hVec (esTh es')))
      (l0, l1, h1) = runES
      (_, _, h2) = runES
      fin = withSeed 83 $ do
        th <- fmap U.fromList (replicateR npar8 (fmap (* 3) randn))
        let (_, ok) = foldl' (\(s, o) _ -> let s' = ncaStep th s 12 in (s', o && U.all (\v -> v >= -3 && v <= 3) s')) (seedState 12, True) [1 .. 40 :: Int]
        pure ok
  in [ ("重みがすべて 0 なら、1 ステップ後も状態はまったく同じ（種と、ランダムなかたまり）", s1 == s0 && b1 == blob)
     , ("種は真ん中の 1 マスだけ（生きている度合い 1 のマスが 1 つ）", cnt == 1)
     , ("進化戦略 15 回で、目標との誤差が大きく下がる（" ++ fmtN l0 4 ++ " → " ++ fmtN l1 4 ++ "、半分未満）", l1 < 0.5 * l0)
     , ("同じ種 → 15 回後の重みの指紋が一致", h1 == h2)
     , ("大きな重みで 40 ステップ動かしても、値は −3〜3 に収まる（暴れない）", fin) ]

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
