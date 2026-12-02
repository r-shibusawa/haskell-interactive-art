-- ============================================
-- 71-13 どこまで一般化するか ─ 学習したときの範囲の外（分布の外 = OOD）に出ると、成功が落ちる
-- 1 行 12 画素の小さなカメラ（赤・緑・青）に物が写る。小さな MLP（36 → 32 → 32 → 2）が画像から「つかむ位置」と「手の開き（物の大きさ）」を答える
-- 学習のときは 位置・大きさ・色・照明 がせまい範囲だけ。テストで 1 つの軸だけ範囲の外へずらすと、成功の割合はどう落ちる？（画像は特徴を表すおもちゃ）
-- 操作：D 学習の範囲をせまく ↔ ひろく（ドメインランダム化）/ 1〜4 例を見る軸 / ← → ずらす量 / スペース 学習を止める / R 学びなおし
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortBy)
import qualified Data.Sequence as Seq
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import qualified Data.Vector.Unboxed.Mutable as UM
nPx, batch, maxSteps :: Int
nPx = 12                                      -- ★ 画素の数
batch = 32                                    -- ★ 1 回の学習の数
maxSteps = 3000                               -- ★ 学習の回数

tol :: Double
tol = 0.04                                    -- ★ 成功とみなす誤差

stepsPerFrame :: Int
stepsPerFrame = 6                             -- 1 フレームに進める学習の回数（p5.js 版と同じ）

axisNames :: [String]
axisNames = ["Position", "Size (shape)", "Color", "Lighting"]   -- 位置・大きさ（形）・色・照明

-- 物：位置 px、幅 w、色 c（0〜1 の色相）、照明 L
data S = S { sPx, sW, sC, sL :: !Double }

-- 範囲：軸ごとに (下, 上)。順番は 位置・大きさ・色・照明
type Range = [(Double, Double)]

narrow, wide :: Range
narrow = [(0.3, 0.7), (0.12, 0.2), (0, 0.15), (0.8, 1)]   -- ★ せまい学習の範囲
wide = [(0.1, 0.9), (0.08, 0.32), (0, 1), (0.3, 1)]       -- ★ ひろい学習の範囲

shifts :: [Double]
shifts = [0, 0.25, 0.5, 0.75, 1]

data World = World
  { wWide   :: !Bool
  , wNet    :: Net
  , wOpt    :: Adam
  , wSteps  :: !Int
  , wLosses :: Seq.Seq Double
  , wTable  :: [[Int]]
  , wTrain  :: !Bool
  , wAxis   :: !Int
  , wShift  :: !Int
  , wKeep   :: Maybe [(String, S)]            -- いま見せている 2 つの例
  , wRng    :: !Rng
  , wFrame  :: !Int
  , wTest   :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "71-13 Generalization and OOD" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      let w = world0 { wTest = selfTest }
      sum (map sum (wTable w)) `seq` pure w
  , skStep  = step
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = resetNet (World False (Net [] [] []) (Adam 0 (Grad [] []) (Grad [] [])) 0 Seq.empty [] True 2 2 Nothing (rngOf 713) 0 [])

-- 新しいネット（乱数の列はそのまま続ける）
resetNet :: World -> World
resetNet w =
  let ((net, tbl), g) = runWith (wRng w) (do n <- mlpNew [nPx * 3, 32, 32, 2]; t <- evalTable n; pure (n, t))
  in w { wNet = net, wOpt = adamNew net, wSteps = 0, wLosses = Seq.empty, wTable = tbl, wRng = g }

-- 画素 p を物がおおう割合
coverOf :: Int -> Double -> Double -> Double
coverOf p px w = let a = i2d p / i2d nPx
                     b = i2d (p + 1) / i2d nPx
                 in clampv ((min b (px + w / 2) - max a (px - w / 2)) * i2d nPx) 0 1

-- 色 c（0〜1 の色相）の赤・緑・青の反射
reflOf :: Double -> [Double]
reflOf c = [ 0.5 + 0.5 * cos (2 * pi * (c - i2d ch / 3)) | ch <- [0 .. 2 :: Int] ]

-- ★ カメラ：画素の明るさ = 照明 ×（物の反射 × おおう割合 + 背景 0.25 × 残り）
render :: S -> U.Vector Double
render s = U.generate (nPx * 3) (\k -> let cv = coverOf (k `div` 3) (sPx s) (sW s)
                                        in sL s * (cv * at' rf (k `mod` 3) 0 + (1 - cv) * 0.25))
  where rf = reflOf (sC s)

u01 :: (Double, Double) -> R Double
u01 (a, b) = do u <- rnd; pure (a + u * (b - a))

sampleIn :: Range -> R S
sampleIn rg = do
  px <- u01 (at' rg 0 (0, 1))
  w <- u01 (at' rg 1 (0, 1))
  c <- u01 (at' rg 2 (0, 1))
  l <- u01 (at' rg 3 (0, 1))
  pure (S px w c l)

-- ★ テスト：1 つの軸だけ、せまい範囲の端から外へずらす（ずらす量 0 = 範囲の端）
oodValue :: Int -> Double -> Double
oodValue ax sh = case ax of
  0 -> 0.7 + 0.22 * sh
  1 -> 0.2 + 0.12 * sh
  2 -> 0.15 + 0.5 * sh
  _ -> 0.8 - 0.5 * sh

sampleOOD :: Int -> Double -> R S
sampleOOD ax sh = do
  s <- sampleIn narrow
  let v = oodValue ax sh
  pure $ case ax of
    0 -> s { sPx = min v (0.97 - sW s / 2) }
    1 -> s { sW = v }
    2 -> s { sC = v }
    _ -> s { sL = v }

-- 位置も手の開きも誤差 0.04 以内なら成功
success :: U.Vector Double -> S -> Bool
success o s = abs (o U.! 0 - sPx s) < tol && abs (o U.! 1 - sW s) < tol

target :: S -> U.Vector Double
target s = U.fromList [sPx s, sW s]

-- 1 回の学習（32 個の例で Adam を 1 歩）
trainStep :: World -> R World
trainStep w = do
  ss <- replicateR batch (sampleIn (if wWide w then wide else narrow))
  let (loss, g) = lossGradF (wNet w) (map render ss) (map target ss)
      (net', opt') = adamStep (wNet w) g (wOpt w) 2e-3
      st = wSteps w + 1
  pure w { wNet = net', wOpt = opt', wSteps = st, wLosses = if st `mod` 10 == 0 then wLosses w Seq.|> loss else wLosses w }

-- 成功の割合の表（軸ごと・ずらす量ごとに 100 回）
evalTable :: Net -> R [[Int]]
evalTable net = mapM (\ax -> mapM (\sh -> foldlR (trial ax sh) 0 [1 .. 100 :: Int]) shifts) [0 .. 3]
  where
    trial ax sh ok _ = do
      s <- sampleOOD ax sh
      pure (if success (outF net (render s)) s then ok + 1 else ok)

-- p5.js 版の draw の中の計算の部分（学習 → 表 → 例を引く、の順に乱数を引く）
step :: Env -> Float -> World -> IO World
step _ _ w0 = pure (w2 { wRng = g })
  where
    fr = wFrame w0 + 1
    w1 = w0 { wFrame = fr }
    (w2, g) = runWith (wRng w1) $ do
      wa <- if wTrain w1 && wSteps w1 < maxSteps then foldlR (\ww _ -> trainStep ww) w1 [1 .. stepsPerFrame] else pure w1
      wb <- if fr `mod` 40 == 0 then do t <- evalTable (wNet wa); pure wa { wTable = t } else pure wa
      samples <- examples wb
      pure (case wKeep wb of
              Just _ | fr `mod` 60 /= 1 -> wb
              _ -> wb { wKeep = Just samples })                   -- 1 秒ごとに新しい例

examples :: World -> R [(String, S)]
examples w = do
  a <- sampleIn narrow
  b <- sampleOOD (wAxis w) (at' shifts (wShift w) 0)
  pure [("Example inside the training range", a), ("\"" ++ at' axisNames (wAxis w) "" ++ "\" shifted by " ++ jsNum (at' shifts (wShift w) 0), b)]

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Generalization and out-of-distribution: outside the learned range it suddenly fails"
      ("D training range: " ++ (if wWide w then "wide (domain randomization)" else "narrow") ++ "   1-4 axis for examples: " ++ at' axisNames (wAxis w) "" ++ "   Left/Right shift " ++ jsNum (at' shifts (wShift w) 0) ++ "   Space training " ++ (if wTrain w then "ON" else "OFF") ++ "   R retrain   (" ++ show (wSteps w) ++ " / " ++ show maxSteps ++ " steps)")
  -- ---- カメラの画像の例
  , note "Camera image (12 pixels) and the net's answer" ex ey ink 15
  , Pictures [ exampleRow i nm s | (i, (nm, s)) <- zip [0 :: Int ..] (maybe [] id (wKeep w)) ]
  , note "Black = true position and width of the object;" ex (ey + 246) dimc 14
  , note "colored = net's answer (grip point and hand opening)" ex (ey + 264) dimc 14
  -- ---- 学習曲線
  , plotAxes g "training steps" "loss (log, 10^k)" [] [-4, -2, 0]
  , drawCurve g [ logBase 10 (max v 1e-6) | v <- foldr (:) [] (wLosses w) ] orng 1.5
  -- ---- 成功の割合の表
  , note "Success when only one axis is shifted outside" tx (ty - 30) ink 15
  , note "the training range (100 tries each)" tx (ty - 12) ink 15
  , Pictures [ note (if j == 0 then "0 (edge)" else jsNum sh) (tx + 140 + i2f j * colW + 6) (ty + 18) dimc 14 | (j, sh) <- zip [0 :: Int ..] shifts ]
  , note "shift ->" tx (ty + 18) dimc 14
  , Pictures [ let y = ty + 30 + i2f i * 62
               in Pictures (note nm tx (y + 36) ink 15 :
                    [ let v = at' (at' (wTable w) i []) j 0
                          t = i2f v / 100
                          c = if t >= 0.8 then teal else if t >= 0.4 then gold else crim
                          x = tx + 140 + i2f j * colW
                      in Pictures [ Color (colA (50 + 150 * (if t >= 0.8 then t else 1 - t)) c) (rectTL x (y + 8) (colW - 6) 52)
                                  , sayM (show v ++ "%") (x + colW / 2 - 3) (y + 34) 18 (col ink) ]
                    | j <- [0 .. length shifts - 1] ])
             | (i, nm) <- zip [0 :: Int ..] axisNames ]
  , note ("At shift 1: position " ++ fmtN (oodValue 0 1) 2 ++ " (train 0.3-0.7), size " ++ fmtN (oodValue 1 1) 2 ++ " (0.12-0.2)") tx (ry - 10) dimc 14
  , note ("            color " ++ fmtN (oodValue 2 1) 2 ++ " (0-0.15), lighting " ++ fmtN (oodValue 3 1) 2 ++ " (0.8-1)") tx (ry + 8) dimc 14
  , note "Trained on a narrow range, it fails even when only things" tx (ry + 36) ink 14
  , note "unrelated to the answer (color, lighting) change." tx (ry + 54) ink 14
  , note "Widen the range with D and retrain? (vary the looks in" tx (ry + 80) ink 14
  , note "simulation: domain randomization -> series 73)" tx (ry + 98) ink 14
  , drawSelfTest env (wTest w) ]
  where
    ex = 40
    ey = 110
    cw = min 30 (envW env * 0.42 / i2f nPx)
    xOf v = ex + f2 v * i2f nPx * cw
    exampleRow i nm s =
      let y = ey + 30 + i2f i * 110
          img = render s
          o = outF (wNet w) img
          ok = success o s
          okC = if ok then teal else crim
          px p ch = f2 (clampv ((img U.! (p * 3 + ch)) * 255) 0 255)
      in Pictures
           [ note nm ex y dimc 14
           , Pictures [ Color (col (px p 0, px p 1, px p 2)) (rectTL (ex + i2f p * cw) (y + 10) (cw - 1) 34) | p <- [0 .. nPx - 1] ]
           , Color (col ink) (lineW 2 (xOf (sPx s - sW s / 2), y + 52) (xOf (sPx s + sW s / 2), y + 52))
           , Color (col okC) (lineW 3 (xOf (o U.! 0 - o U.! 1 / 2), y + 60) (xOf (o U.! 0 + o U.! 1 / 2), y + 60))
           , Color (col okC) (circleAt (xOf (o U.! 0)) (y + 60) 8)
           , note (if ok then "OK" else "Fail") (xOf 1 + 10) (y + 64) okC 14 ]
    g = G (ex + 30) (ey + 300) (envW env * 0.4 - 30) (min 220 (envH env - ey - 380)) 0 (i2d maxSteps / 10) (-5) 0
    tx = envW env * 0.5
    tw = envW env - tx - 40
    colW = (tw - 140) / i2f (length shifts)
    ty = 130
    ry = ty + 30 + 4 * 62 + 30

event :: Env -> Event -> World -> IO World
event _ ev w = pure $ case ev of
  EventKey (SpecialKey KeyRight) Down _ _ -> w { wShift = min (length shifts - 1) (wShift w + 1), wKeep = Nothing }
  EventKey (SpecialKey KeyLeft) Down _ _ -> w { wShift = max 0 (wShift w - 1), wKeep = Nothing }
  EventKey (SpecialKey KeySpace) Down _ _ -> w { wTrain = not (wTrain w) }
  EventKey (Char c) Down _ _
    | c == 'd' || c == 'D' -> resetNet w { wWide = not (wWide w) }
    | c == 'r' || c == 'R' -> resetNet w
    | c >= '1' && c <= '4' -> w { wAxis = fromEnum c - fromEnum '1', wKeep = Nothing }
  _ -> w

-- ---- 速い MLP（道具の mlpForward・mlpLossGrad と同じ計算を同じ順番で。1 フレームに 6 回の学習を間に合わせるため）
-- s0 + Σ_i w[r + i] h[i]（i = 0..n−1 の順に足す）
dotFrom :: U.Vector Double -> Int -> U.Vector Double -> Int -> Double -> Double
dotFrom !w !r !h !n s0 = go s0 0
  where go !s !i = if i >= n then s else go (s + U.unsafeIndex w (r + i) * U.unsafeIndex h i) (i + 1)

-- Σ_j d[j] w[j nin + i]（j = 0..nout−1 の順に足す）
colDot :: U.Vector Double -> U.Vector Double -> Int -> Int -> Int -> Double
colDot !d !w !nin !nout !i = go 0 0
  where go !s !j = if j >= nout then s else go (s + U.unsafeIndex d j * U.unsafeIndex w (j * nin + i)) (j + 1)

-- gw[r + i] += dj h[i]
addRow :: UM.MVector s Double -> Int -> Double -> U.Vector Double -> Int -> ST s ()
addRow !gw !r !dj !h !n = go 0
  where go !i = when (i < n) (do UM.unsafeModify gw (+ dj * U.unsafeIndex h i) (r + i); go (i + 1))

-- 各層の出力（hs !! 0 = 入力、最後 = 出力）
fwdF :: Net -> U.Vector Double -> [U.Vector Double]
fwdF net x = go x (zip3 (nW net) (nB net) (zip (nSizes net) (drop 1 (nSizes net)))) 0
  where
    nl = length (nW net)
    go h [] _ = [h]
    go !h ((!w, !b, (!nin, !nout)) : rest) l =
      let lastL = l == nl - 1
          o = U.generate nout (\j -> let s0 = dotFrom w (j * nin) h nin (U.unsafeIndex b j)
                                     in if lastL then s0 else tanh s0)
      in h : go o rest (l + 1 :: Int)

outF :: Net -> U.Vector Double -> U.Vector Double
outF net x = lastOr U.empty (fwdF net x)

-- 損失 (1/N) Σ ½|出力 − 正解|² と勾配（例ごとに順に足しこむ = 道具の mlpLossGrad と同じ値）
lossGradF :: Net -> [U.Vector Double] -> [U.Vector Double] -> (Double, Grad)
lossGradF net xs ys = runST $ do
  gws <- mapM (\w -> UM.replicate (U.length w) 0) (nW net)
  gbs <- mapM (\b -> UM.replicate (U.length b) 0) (nB net)
  let n = i2d (length xs)
      layers = zip4' (nW net) gws gbs (zip (nSizes net) (drop 1 (nSizes net)))
      one !loss (x, y) = do
        let hs = fwdF net x
            o = lastOr U.empty hs
            es = U.zipWith (-) o y
            loss' = U.foldl' (\s e -> s + 0.5 * e * e) loss es
        back (reverse (zip layers hs)) (U.map (/ n) es)
        pure loss'
      back [] _ = pure ()
      back (((w, gw, gb, (nin, nout)), h) : rest) d = do
        forM_ [0 .. nout - 1] $ \j -> do
          let dj = U.unsafeIndex d j
          UM.unsafeModify gb (+ dj) j
          addRow gw (j * nin) dj h nin
        let isFirst = null rest
            dPrev = U.generate nin (\i -> let s0 = colDot d w nin nout i
                                          in if isFirst then s0 else s0 * (1 - U.unsafeIndex h i * U.unsafeIndex h i))
        when (not isFirst) (back rest dPrev)
  loss <- foldlM' one 0 (zip xs ys)
  gw' <- mapM U.freeze gws
  gb' <- mapM U.freeze gbs
  pure (loss / n, Grad gw' gb')
  where
    foldlM' f z0 l = case l of
      [] -> pure z0
      (a : as) -> do { !z <- f z0 a; foldlM' f z as }

-- ---------- やってみよう ----------
-- 1. 学習が終わったら表を見よう。いちばん弱い軸はどれ？ 色は答え（位置と大きさ）に関係ないのに、なぜ失敗する？
-- 2. D で「ひろい」範囲にして学びなおすと、表はどう変わる？ そのかわり、範囲の中での成功は？
-- 3. tol を 0.02 にすると（もっと正確につかむ必要がある仕事）、表はどう変わる？
-- 4. 照明を暗くした例を ← → で見よう。画像のどこが変わった？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest = withSeed 7130 $ do
  okR <- foldlR (\ok _ -> do s <- sampleIn wide
                             let im = render s
                             pure (ok && U.length im == nPx * 3 && not (U.any (\v -> v < -1e-12 || v > sL s + 1e-12) im))) True [1 .. 100 :: Int]
  tn <- mlpNew [nPx * 3, 8, 8, 2]
  ss <- replicateR 24 (sampleIn narrow)
  let dark = U.all (== 0) (render (S 0.5 0.2 0.3 0))
      cv = sumOf [ coverOf p 0.43 0.17 | p <- [0 .. nPx - 1] ]
      okO = and [ (near v0 lo 1e-12 || near v0 hi 1e-12) && (v1 < lo || v1 > hi)
                | (ax, (lo, hi)) <- zip [0 ..] narrow, let v0 = oodValue ax 0, let v1 = oodValue ax 1 ]
      okS = success (U.fromList [0.53, 0.2]) (S 0.5 0.2 0 0) && not (success (U.fromList [0.55, 0.2]) (S 0.5 0.2 0 0))
      xs = map render ss
      ys = map target ss
      gc = gradCheck tn xs ys 24
      l0 = mlpLoss tn xs ys
      (tn', _) = foldl' (\(n, o) _ -> adamStep n (snd (mlpLossGrad n xs ys)) o 3e-3) (tn, adamNew tn) [1 .. 40 :: Int]
      l1 = mlpLoss tn' xs ys
  pure
    [ ("画像は 36 個の数で、どれも 0 以上・照明の明るさ以下", okR)
    , ("照明 0 なら画像は真っ暗（全部 0）", dark)
    , ("物がおおう画素の割合の合計 = 幅 × 画素の数（" ++ fmtN cv 6 ++ " = 0.17 × 12）", near cv (0.17 * i2d nPx) 1e-12)
    , ("ずらす量 0 は学習の範囲の端、ずらす量 1 は範囲の外（4 つの軸とも）", okO)
    , ("成功の判定：誤差 0.03 なら成功、0.05 なら失敗", okS)
    , ("MLP の手書きの逆伝播 = 中心差分（相対誤差 < 1e-4）", gc < 1e-4)
    , ("40 回学ぶと損失が下がる（" ++ fmtN l0 4 ++ " → " ++ fmtN l1 4 ++ "）", l1 < l0) ]

-- ==================================================
-- ここから下は「フィジカル AI の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（工房の朝：明るい灰色の作業台、信号のオレンジ = 行動・命令、鋼の青 = 知覚・センサ）
type RGB = (Float, Float, Float)

bgc, ink, orng, steel, teal, plum, gold, crim, dimc, panelc, linec, okc :: RGB
bgc = (236, 233, 227)                         -- 背景（あたたかい明るい灰色）
ink = (34, 36, 42)                            -- 文字（濃い墨色）
orng = (226, 100, 28)                         -- 信号のオレンジ（行動・命令）
steel = (44, 98, 150)                         -- 鋼の青（知覚・センサ）
teal = (20, 130, 112)
plum = (132, 72, 156)
gold = (184, 134, 10)
crim = (200, 50, 60)
dimc = (112, 108, 102)
panelc = (224, 220, 212)
linec = (184, 178, 168)
okc = (34, 136, 70)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- clampv(v, a, b)：はさむ（NaN なら a に戻す）
clampv :: Double -> Double -> Double -> Double
clampv v a b = if v < a then a else if v > b then b else if isNaN v then a else v

clampF' :: Float -> Float -> Float -> Float
clampF' v a b = if v < a then a else if v > b then b else if isNaN v then a else v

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

-- JavaScript の Math.round（.5 は大きいほうへ）と Math.floor
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

floorI :: Double -> Int
floorI v = if isNaN v || isInfinite v then 0 else floor (clampv v (-1e15) 1e15)

-- Math.max・Math.min と同じく NaN が混じったら NaN
maxN, minN :: Double -> Double -> Double
maxN a b = if isNaN a || isNaN b then 0 / 0 else max a b
minN a b = if isNaN a || isNaN b then 0 / 0 else min a b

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

-- 角度を −π〜π に（p5.js 版の wrapPi と同じ計算）
wrapPi :: Double -> Double
wrapPi a = let m = jsMod (a + pi) (2 * pi)
               m' = if m < 0 then m + 2 * pi else m
           in m' - pi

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

rndInt :: Int -> Int -> R Int                 -- a〜b の整数
rndInt a b = do u <- rnd; pure (a + floor (u * i2d (b - a + 1)))

-- 標準正規分布（ボックス-ミュラー、u = 1 − rnd() なので log(0) にならない）
randn :: R Double
randn = do
  u0 <- rnd
  v <- rnd
  let u = 1 - u0
  pure (sqrt (-2 * log u) * cos (2 * pi * v))

-- 確率 p !! i で i を返す（rnd() を 1 回だけ引く）
sampleFrom :: [Double] -> R Int
sampleFrom p = do
  u0 <- rnd
  let u = u0 * sumOf p
      go _ _ [] = length p - 1
      go i c (v : vs) = let c' = c + v in if u < c' then i else go (i + 1) c' vs
  pure (go 0 0 p)

-- n 回くり返して結果を順に集める（1 回ずつ状態を進める）
replicateR :: Int -> R a -> R [a]
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

-- 乱数を使う左たたみ込み（JavaScript の for で状態を書きかえていく計算）
foldlR :: (b -> a -> R b) -> b -> [a] -> R b
foldlR f = go
  where go !acc [] = pure acc
        go !acc (x : xs) = f acc x >>= \a -> go a xs

-- ---- 小さなニューラルネット（MLP）。隠れ層は tanh、出力はそのまま。逆伝播は手で書いた
-- Net { nSizes = [入力, 隠れ, …, 出力], nW = 層ごとの重み（nW !! l の o * 入力 + i 番目）, nB = 層ごとのバイアス }
data Net = Net { nSizes :: [Int], nW :: [U.Vector Double], nB :: [U.Vector Double] }

-- 勾配（ネットと同じ形）
data Grad = Grad { gW :: [U.Vector Double], gB :: [U.Vector Double] }

mlpNew :: [Int] -> R Net                      -- 重みは種つきの乱数で（√(1/入力の数) 倍の正規分布）
mlpNew sizes = do
  ws <- mapM (\(nin, nout) -> do
                let sc = sqrt (1 / i2d nin)
                vs <- replicateR (nin * nout) randn
                pure (U.fromList (map (* sc) vs))) (zip sizes (drop 1 sizes))
  pure (Net sizes ws [ U.replicate nout 0 | nout <- drop 1 sizes ])

-- 各層の出力を全部返す（hs !! 0 = 入力、最後 = 出力）
mlpForward :: Net -> U.Vector Double -> [U.Vector Double]
mlpForward net x = reverse (foldl' layer [x] (zip4' [0 :: Int ..] (nW net) (nB net) (zip (nSizes net) (drop 1 (nSizes net)))))
  where
    nl = length (nW net)
    layer hs (l, w, b, (nin, nout)) =
      let h = headOr U.empty hs
          lastL = l == nl - 1
          o = U.generate nout (\j -> let r = j * nin
                                         s = go (b U.! j) 0
                                         go !acc i = if i >= nin then acc else go (acc + (w U.! (r + i)) * (h U.! i)) (i + 1)
                                     in if lastL then s else tanh s)
      in o : hs

mlpOut :: Net -> U.Vector Double -> U.Vector Double
mlpOut net x = lastOr U.empty (mlpForward net x)

mlpZeroGrad :: Net -> Grad
mlpZeroGrad net = Grad (map (\w -> U.replicate (U.length w) 0) (nW net)) (map (\b -> U.replicate (U.length b) 0) (nB net))

-- ★ 逆伝播：dOut = ∂損失/∂出力 から、各層の ∂損失/∂W, ∂損失/∂b を g に足しこむ（tanh の微分 = 1 − h²）
mlpBackward :: Net -> [U.Vector Double] -> U.Vector Double -> Grad -> Grad
mlpBackward net hs dOut g = let (gws, gbs, _) = foldr back ([], [], dOut) layers in Grad gws gbs
  where
    layers = zip4' [0 :: Int ..] (nW net) (zip (gW g) (gB g)) (zip hs (zip (nSizes net) (drop 1 (nSizes net))))
    back (l, w, (gw, gb), (h, (nin, nout))) (gws, gbs, d) =
      let gb' = U.zipWith (+) gb d
          gw' = U.imap (\k v -> v + (d U.! (k `div` nin)) * (h U.! (k `mod` nin))) gw
          dPrev = U.generate nin (\i -> let go !acc j = if j >= nout then acc else go (acc + (d U.! j) * (w U.! (j * nin + i))) (j + 1)
                                            s = go 0 0
                                        in if l > 0 then s * (1 - (h U.! i) * (h U.! i)) else s)
      in (gw' : gws, gb' : gbs, dPrev)

-- ★ 二乗誤差の平均：損失 = (1/N) Σ ½|出力 − 正解|²。勾配もいっしょに返す
mlpLossGrad :: Net -> [U.Vector Double] -> [U.Vector Double] -> (Double, Grad)
mlpLossGrad net xs ys = let (loss, g) = foldl' one (0, mlpZeroGrad net) (zip xs ys) in (loss / n, g)
  where
    n = i2d (length xs)
    one (!loss, !g) (x, y) =
      let hs = mlpForward net x
          o = lastOr U.empty hs
          es = U.zipWith (-) o y
          loss' = U.foldl' (\s e -> s + 0.5 * e * e) loss es
          d = U.map (/ n) es
      in (loss', mlpBackward net hs d g)

mlpLoss :: Net -> [U.Vector Double] -> [U.Vector Double] -> Double
mlpLoss net xs ys = foldl' (\s (x, y) -> U.foldl' (\a e -> a + 0.5 * e * e) s (U.zipWith (-) (mlpOut net x) y)) 0 (zip xs ys) / i2d (length xs)

-- Adam：勾配の移動平均と、2 乗の移動平均で歩幅をそろえる
data Adam = Adam { adT :: !Int, adM :: Grad, adV :: Grad }

adamNew :: Net -> Adam
adamNew net = Adam 0 (mlpZeroGrad net) (mlpZeroGrad net)

adamStep :: Net -> Grad -> Adam -> Double -> (Net, Adam)
adamStep net g opt lr =
  let t = adT opt + 1
      b1 = 0.9
      b2 = 0.999
      c1 = 1 - b1 ** i2d t
      c2 = 1 - b2 ** i2d t
      upd p gr m v = let m' = U.zipWith (\mk gk -> b1 * mk + (1 - b1) * gk) m gr
                         v' = U.zipWith (\vk gk -> b2 * vk + (1 - b2) * gk * gk) v gr
                         p' = U.zipWith3 (\pk mk vk -> pk - (lr * mk / c1) / (sqrt (vk / c2) + 1e-8)) p m' v'
                     in (p', m', v')
      ws = zipWith4' upd (nW net) (gW g) (gW (adM opt)) (gW (adV opt))
      bs = zipWith4' upd (nB net) (gB g) (gB (adM opt)) (gB (adV opt))
      fst3 (a, _, _) = a
      snd3 (_, b, _) = b
      thd3 (_, _, c) = c
  in (net { nW = map fst3 ws, nB = map fst3 bs }, Adam t (Grad (map snd3 ws) (map snd3 bs)) (Grad (map thd3 ws) (map thd3 bs)))

-- ★ 勾配の確かめ：手で書いた逆伝播 = 中心差分 (L(θ+h) − L(θ−h)) / 2h。いくつかの重みで最大の相対誤差を返す
gradCheck :: Net -> [U.Vector Double] -> [U.Vector Double] -> Int -> Double
gradCheck net xs ys picks = foldl' one 0 [0 .. picks - 1]
  where
    g = snd (mlpLossGrad net xs ys)
    hh = 1e-5
    nl = length (nW net)
    one worst k =
      let l = k `mod` nl
          useB = k `mod` 3 == 2
          arr = at' (if useB then nB net else nW net) l U.empty
          idx = (k * 7919) `mod` max 1 (U.length arr)
          keep = arr U.! idx
          withV v = let arr' = arr U.// [(idx, v)]
                    in if useB then net { nB = setAt l arr' (nB net) } else net { nW = setAt l arr' (nW net) }
          lp = mlpLoss (withV (keep + hh)) xs ys
          lm = mlpLoss (withV (keep - hh)) xs ys
          num = (lp - lm) / (2 * hh)
          ana = at' (if useB then gB g else gW g) l U.empty U.! idx
      in maxN worst (abs (num - ana) / maxN 1e-6 (abs num + abs ana))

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

-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> thickPath w pts
  _ -> Blank

-- arr !! i を x = i に。長いときは間引いて 600 点まで
drawCurve :: G -> [Double] -> RGB -> Float -> Picture
drawCurve g arr c sw = drawCurveX g arr c sw i2d

-- arr !! i を x = xOf i に
drawCurveX :: G -> [Double] -> RGB -> Float -> (Int -> Double) -> Picture
drawCurveX g arr c sw xOf =
  let n = length arr
      stride = max 1 ((n + 599) `div` 600)
      pts = [ (gX g (xOf i), gY g v) | (i, v) <- zip [0 ..] arr, i `mod` stride == 0, isFin v ]
  in Color (col c) (polyline sw pts)

-- 凡例：items = [(色, 名前)]
legend :: Float -> Float -> [(RGB, String)] -> Picture
legend x y items = Pictures [ Pictures [ Color (col c) (rectTL x (yy - 5) 16 10), sayLM s (x + 22) yy 14 (col ink) ] | (k, (c, s)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]

-- 矢印（太さ sw、頭の大きさ hs）
arrowLine :: Float -> Color -> (Float, Float) -> (Float, Float) -> Float -> Picture
arrowLine sw c (x1, y1) (x2, y2) hs =
  let l0 = hyp (x2 - x1) (y2 - y1)
      l = if l0 == 0 then 1 else l0
      ux = (x2 - x1) / l
      uy = (y2 - y1) / l
  in Color c (Pictures [ lineW sw (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
                       , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ])

hyp :: Float -> Float -> Float
hyp a b = sqrt (a * a + b * b)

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
          'ω' -> "w"; 'τ' -> "tau"; 'Δ' -> "d"; '°' -> " deg"; '²' -> "^2"; 'μ' -> "mu"; '±' -> "+-"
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

-- 幅 w に収まるように単語の切れ目で折り返す（単語の間の空白の数はそのまま）
wrapText :: Float -> Float -> String -> [String]
wrapText w size s = concatMap wrapLine (lines s)
  where
    wrapLine ln = go "" (toks (dropWhile (== ' ') ln))
    -- (単語, うしろの空白)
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

-- 太さ wt の線分
lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture
lineW = thickLine

-- 点 (x, y) が長方形 (bx, by, bw, bh) の中か（左上を含み、右下を含まない）
inBox :: (Float, Float) -> (Float, Float, Float, Float) -> Bool
inBox (mx, my) (bx, by, bw, bh) = mx >= bx && mx < bx + bw && my >= by && my < by + bh

-- パネル（p5.js 版の角の丸い長方形）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Color (col panelc) (rectTL x y w h)

-- 左上の見出しと操作の説明（説明は幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (say t 30 38 22 (col ink) : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])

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
drawSelfTest env rs = drawSelfTestAt (envW env - 210) (envH env - 14) rs

drawSelfTestAt :: Float -> Float -> [(String, Bool)] -> Picture
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col okc else col crim)
