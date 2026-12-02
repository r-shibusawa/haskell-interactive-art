-- ============================================
-- 80-05 見たことのない状況に気づく ─ ロボットが学習で見た状況（2 つの特徴：物の大きさ・すべりやすさ）からはずれた「いつもとちがう」を見つける。
-- 点数 ①：マハラノビス距離 = 学習データの平均からの距離を、ばらつきの形（共分散）で割ったもの
-- 点数 ②：アンサンブルのばらつき = 少しずつちがう 5 つの回帰モデル（ランダムな特徴 + リッジ回帰）の予測の標準偏差
-- しきい値より点数が大きければ「異常」。しきい値を下げると見のがしは減るが、ふつうを異常とまちがえる。全部のしきい値を並べたのが ROC 曲線、その下の面積が AUC
-- （分布の外で失敗すること自体はシリーズ 71 の 13、アンサンブルのばらつきのしくみはシリーズ 64 の 13 へ）
-- 操作：1 2 3 ちがい方（遠い・すき間・すぐ横）/ M 地図の点数 ① ⇔ ② / ← → しきい値 / N データを引き直す
-- ============================================
{-# LANGUAGE BangPatterns, RankNTypes #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Foldable (toList)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortBy)
import Data.Ord (comparing)
import qualified Data.Sequence as Seq
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

ntr5, nte5, nens, nfeat5 :: Int
ntr5 = 300                                    -- ★ 学習データの数
nte5 = 200                                    -- ★ テスト（ふつう・異常それぞれ）の数
nens = 5                                      -- ★ モデルの数
nfeat5 = 30                                   -- ★ 特徴の数

lam5 :: Double
lam5 = 0.1                                    -- ★ リッジの強さ

pcts :: [Double]
pcts = [0.8, 0.85, 0.9, 0.95, 0.99]           -- ★ しきい値の候補（ふつうのテストデータの何 % を「ふつう」と言うか）

kind5 :: [String]
kind5 = ["far (shifted place)", "gap (between the 2 clusters)", "just beside (off the correlation)"]

-- マハラノビス距離のための平均と、共分散の逆行列 [a, b, c]（対称なので 3 つ）
data Mah = Mah { mM :: !V2, mInv :: !(Double, Double, Double) }

-- アンサンブルの 1 つ：ランダムな特徴の数 P（w0 w1 b を 30 組）、係数 th、学習に使った F と y
data Model = Model { mP :: !(U.Vector Double), mTh :: !(U.Vector Double), mF :: [[Double]], mY :: [Double] }

data Data5 = Data5 { dTr :: [V2], dM :: !Mah, dE :: [Model], dTin, dTout :: [V2] }

-- 点数 ①② それぞれの（ふつうの点数, 異常の点数）
data Sc = Sc { sNeg, sPos :: [Double] }

data World = World
  { wKind, wMapSc, wP, wDataNo :: !Int
  , wD      :: Data5
  , wSc     :: [Sc]
  , wRoc    :: [[RocPt]]
  , wAuc    :: [(Double, Double)]          -- (台形の面積, 組で数えた値)
  , wMap    :: Picture                     -- 64 × 48 の地図
  , wTest   :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "80-05 OOD detection" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \_ _ w -> pure w
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = rebuild (World 0 0 2 0 (Data5 [] (Mah (0, 0) (1, 0, 1)) [] [] []) [] [] [] Blank [])

-- ふつうの状況：2 つのかたまり（どちらも右上がりの相関）
sampleIn :: R V2
sampleIn = do
  r <- rnd
  let (c0, c1) = if r < 0.5 then (-1.7, -1.0) else (1.5, 1.0)
  u <- randn
  w <- randn
  pure (c0 + 0.45 * u + 0.1 * w, c1 + 0.25 * u + 0.3 * w)

-- いつもとちがう状況
sampleOut :: Int -> R V2
sampleOut k
  | k == 0 = do { a <- randn; b <- randn; pure (2.6 + 0.35 * a, -1.6 + 0.35 * b) }
  | k == 1 = do { a <- randn; b <- randn; pure (0.35 * a, 0.35 * b) }
  | otherwise = do                            -- かたまりのすぐ横
      r <- rnd
      let s = r >= 0.5
          (c0, c1) = if s then (1.5, 1.0) else (-1.7, -1.0)
          q = (if s then 1 else -1) * 0.6
      a <- randn
      b <- randn
      pure (c0 - 0.49 * q + 0.15 * a, c1 + 0.87 * q + 0.15 * b)

-- モデルが学ぶ値（例：つかむ力の調整）
taskY :: V2 -> Double
taskY (x0, x1) = sin (1.3 * x0) + 0.5 * x1 * x1

-- 平均と共分散（1/n）→ 逆行列
fitMah :: [V2] -> Mah
fitMah xs =
  let n = i2d (length xs)
      (m0, m1) = foldl' (\(a, b) (x0, x1) -> (a + x0 / n, b + x1 / n)) (0, 0) xs
      (a, b, c) = foldl' (\(p, q, r) (x0, x1) -> let u = x0 - m0; v = x1 - m1 in (p + (u * u) / n, q + (u * v) / n, r + (v * v) / n)) (0, 0, 0) xs
      det = a * c - b * b
  in Mah (m0, m1) (c / det, negate b / det, a / det)

mahal :: Mah -> V2 -> Double
mahal (Mah (m0, m1) (i0, i1, i2)) (x0, x1) =
  let u = x0 - m0
      v = x1 - m1
  in sqrt (maxN 0 (i0 * u * u + 2 * i1 * u * v + i2 * v * v))

-- ランダムな特徴：[1, tanh(p0 x0 + p1 x1 + p2), …]
tanhFeat :: V2 -> U.Vector Double -> [Double]
tanhFeat (x0, x1) p = 1 : [ tanh (U.unsafeIndex p (3 * j) * x0 + U.unsafeIndex p (3 * j + 1) * x1 + U.unsafeIndex p (3 * j + 2)) | j <- [0 .. U.length p `div` 3 - 1] ]

-- 1 つのモデルの予測 θ·f（速く計算する版。足す順番は dotv と同じ）
predict :: Model -> V2 -> Double
predict m (x0, x1) =
  let p = mP m
      th = mTh m
      go !j !s = if j >= U.length p `div` 3 then s
                 else go (j + 1) (s + U.unsafeIndex th (j + 1) * tanh (U.unsafeIndex p (3 * j) * x0 + U.unsafeIndex p (3 * j + 1) * x1 + U.unsafeIndex p (3 * j + 2)))
  in go 0 (0 + U.unsafeIndex th 0 * 1)

-- 5 つのモデル：それぞれ、データを引き直し（ブートストラップ）、ランダムな特徴も別々
fitEns :: [V2] -> [Double] -> R [Model]
fitEns xs ys = replicateR nens $ do
  ps <- replicateR nfeat5 (do { a <- randn; b <- randn; c <- randn; pure [a * 1.2, b * 1.2, c * 1.5] })
  let p = U.fromList (concat ps)
      xv = V.fromList xs
      yv = U.fromList ys
  ks <- replicateR (length xs) (rndInt (length xs))
  let f = [ tanhFeat (xv V.! k) p | k <- ks ]
      y = [ yv U.! k | k <- ks ]
  pure (Model p (U.fromList (ridgeFit f y lam5)) f y)

ensStd :: [Model] -> V2 -> Double
ensStd e x =
  let p = map (`predict` x) e
      mu = meanOf p
  in sqrt (meanOf (map (\v -> (v - mu) ** 2) p))

makeData :: Int -> Int -> Data5
makeData seed k = withSeed seed $ do
  tr <- replicateR ntr5 sampleIn
  ty <- mapM (\x -> fmap (\r -> taskY x + 0.1 * r) randn) tr
  let m = fitMah tr
  e <- fitEns tr ty
  tin <- replicateR nte5 sampleIn
  tout <- replicateR nte5 (sampleOut k)
  pure (Data5 tr m e tin tout)

scoresFor :: Data5 -> [Sc]
scoresFor d = [ Sc (map g (dTin d)) (map g (dTout d)) | g <- [mahal (dM d), ensStd (dE d)] ]

rebuild :: World -> World
rebuild w =
  let d = makeData (500 + wDataNo w * 31 + wKind w) (wKind w)
      sc = scoresFor d
      rocs = map (\s -> rocCurve (sNeg s) (sPos s)) sc
  in drawMap w { wD = d, wSc = sc, wRoc = rocs, wAuc = [ (aucTrap r, mannWhitney (sNeg s) (sPos s)) | (s, r) <- zip sc rocs ] }

-- 地図：選んだ点数を色の濃さで（64 × 48 のマス、変わったときだけ計算）
drawMap :: World -> World
drawMap w =
  let d = wD w
      f x = if wMapSc w == 0 then mahal (dM d) x else ensStd (dE d) x
      vals = U.fromList [ f (-4 + (i2d i + 0.5) / 8, 3 - (i2d j + 0.5) / 8) | j <- [0 .. 47 :: Int], i <- [0 .. 63 :: Int] ]
      s = U.fromList (sortBy compare (sNeg (at' (wSc w) (wMapSc w) (Sc [] []))))
      mx = outAt s (floorI (0.9 * i2d (U.length s - 1)))
      (br, bg, bb) = bgc
      (lr, lg, lb) = lilac
      px i j = let v = f2 (outAt vals (j * 64 + i))
                   mf = f2 mx
                   t = (v * v) / (v * v + 4 * mf * mf)
                   q a b = fromIntegral (c8 (a + (b - a) * t * 0.55))
               in (q br lr, q bg lg, q bb lb)
      pic = U.length vals `seq` Translate (30 + 320) (120 + 240) (Scale 1 (-1) (pixelImage 64 48 10 px))
  in w { wMap = pic }

-- しきい値：ふつうの点数を並べて、pcts の割合の場所
thrOf :: Int -> Sc -> Double
thrOf pI s = let a = U.fromList (sortBy compare (sNeg s)) in outAt a (min (U.length a - 1) (floorI (at' pcts pI 0.9 * i2d (U.length a))))

draw :: Env -> World -> Picture
draw env w = view env
  [ navyBoard env
  , hudTitle env "Noticing unseen situations: Mahalanobis distance, ensemble spread, ROC curve and AUC"
      "1 2 3 kind of difference (far / gap / just beside)   M map score (1) <-> (2)   <- -> threshold   N redraw the data"
  , wMap w
  , Color (col linec) (frameTL 1 30 120 640 480)
  , Color (colA 90 ink) (Pictures [ circleAt (sx x0) (sy x1) 3 | (x0, x1) <- dTr d ])
  , Pictures [ Color (col (if v > th then coral else grn)) (ringAt (sx x0) (sy x1) 8 1.5) | ((x0, x1), v) <- zip (dTin d) (sNeg scS), inG x0 x1 ]
  , Pictures [ Color (col (if v > th then amb else coral)) (Pictures [lineW 2 (px - 4, py - 4) (px + 4, py + 4), lineW 2 (px - 4, py + 4) (px + 4, py - 4)])
             | ((x0, x1), v) <- zip (dTout d) (sPos scS), inG x0 x1, let px = sx x0, let py = sy x1 ]
  , note ("Map color = score " ++ (if wMapSc w == 0 then "(1) Mahalanobis distance" else "(2) ensemble spread") ++ " (brighter purple = more unusual)") 30 624 ink 14
  , note "Small white dots = training data   o = normal test (green = correctly called normal)" 30 648 dimc 14
  , note ("x = unusual: " ++ at' kind5 (wKind w) "" ++ " (yellow = found)") 30 670 dimc 14
  , note "Reddish o = normal wrongly called unusual, reddish x = missed" 30 692 dimc 14
  -- ---- 右：ROC 曲線
  , plotAxes r "normal wrongly flagged" "unusual found" [0, 0.5, 1] [0, 0.5, 1]
  , Color (col dimc) (dashLine 1 (gX r 0) (gY r 0) (gX r 1) (gY r 1) 4 4)
  , Pictures [ let pts = [ (gX r (rFpr p), gY r (rTpr p)) | p <- at' (wRoc w) k [] ]
                   sw = if k == wMapSc w then 3 else 2
               in Color (col (if k == 0 then sky else amb))
                    (if k == 0 then polyline sw pts else Pictures [ lineW sw a b | (i, a, b) <- zip3 [0 :: Int ..] pts (drop 1 pts), even i ])
             | k <- [0, 1] ]
  , Color (col ink) (circleAt (gX r fp) (gY r tp) 12)
  , legend (gx r + gw r + 16) (gy r + 20) [(sky, "(1) Mahalanobis", False), (amb, "(2) ensemble", True)]
  , panelBox 760 480 480 230
  , note "AUC (area under the ROC)" 776 508 ink 16
  , note ("(1) Mahalanobis = " ++ fmtN (fst a0) 3 ++ "   (counted by pairs " ++ fmtN (snd a0) 3 ++ ")") 776 536 sky 15
  , note ("(2) ensemble = " ++ fmtN (fst a1) 3 ++ "   (counted by pairs " ++ fmtN (snd a1) 3 ++ ")") 776 562 amb 15
  , note "AUC = chance an unusual case outscores a normal one" 776 590 dimc 14
  , note ("threshold: calls " ++ show (jsRound (at' pcts (wP w) 0.9 * 100)) ++ "% of normal cases normal (white dot)") 776 622 ink 14
  , note ("-> unusual found " ++ fmtN (tp * 100) 0 ++ "%, normal flagged " ++ fmtN (fp * 100) 0 ++ "%") 776 648 ink 15
  , note ("kind: " ++ at' kind5 (wKind w) "" ++ "   data set " ++ show (wDataNo w + 1)) 776 680 dimc 14
  , drawSelfTest env (wTest w) ]
  where
    d = wD w
    sx x = 30 + f2 ((x + 4) / 8) * 640
    sy y = 120 + f2 ((3 - y) / 6) * 480
    inG x0 x1 = x0 > -4.03 && x0 < 4.03 && x1 > -3.03 && x1 < 3.03   -- 地図の外の点は描かない（p5.js 版は枠で切りとる）
    scS = at' (wSc w) (wMapSc w) (Sc [] [])
    th = thrOf (wP w) scS
    r = G 760 130 300 300 0 1 0 1
    fracAbove xs = if null xs then 0 else i2d (length (filter (> th) xs)) / i2d (length xs)
    fp = fracAbove (sNeg scS)
    tp = fracAbove (sPos scS)
    a0 = at' (wAuc w) 0 (0, 0)
    a1 = at' (wAuc w) 1 (0, 0)

event :: Env -> Event -> World -> IO World
event _ ev w = case ev of
  EventKey (SpecialKey KeyRight) Down _ _ -> pure w { wP = min (length pcts - 1) (wP w + 1) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure w { wP = max 0 (wP w - 1) }
  EventKey (Char c) Down _ _
    | c `elem` "123" -> pure (rebuild w { wKind = fromEnum c - fromEnum '1' })
    | c == 'm' || c == 'M' -> pure (drawMap w { wMapSc = 1 - wMapSc w })
    | c == 'n' || c == 'N' -> pure (rebuild w { wDataNo = wDataNo w + 1 })
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 1 2 3 を順に押して、AUC をくらべよう。① が強いちがい方、② が強いちがい方はどれ？
-- 2. 「すき間」では、マハラノビス距離はなぜ見のがす？（平均がどこにあるか考えよう）
-- 3. しきい値を 99% にすると、まちがいは減るが見のがしは？ ロボットの安全ではどちらを優先する？
-- 4. ★ nens を 2 にすると、② の地図はどう変わる？ 10 にすると？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let d = makeData 500 0
      sc = scoresFor d
      s2 = sumOf [ mahal (dM d) x ** 2 | x <- dTr d ]
      m0 = headOr (Model U.empty U.empty [] []) (dE d)
      g = ridgeGrad (U.toList (mTh m0)) (mF m0) (mY m0) lam5
      rc = rocCurve (sNeg (headOr (Sc [] []) sc)) (sPos (headOr (Sc [] []) sc))
      mono = and [ rFpr p >= rFpr q && rTpr p >= rTpr q | (q, p) <- zip rc (drop 1 rc) ]
      r0 = headOr (RocPt 1 1 0) rc
      rl = lastOr (RocPt 0 0 0) rc
  in [ ("AUC：ROC の台形の面積 = 異常とふつうの全部の組で数えた割合（マン・ホイットニー）、① ② とも（1e-12）", and [ near (aucTrap (rocCurve (sNeg s) (sPos s))) (mannWhitney (sNeg s) (sPos s)) 1e-12 | s <- sc ])
     , ("マハラノビス距離の 2 乗を学習データ全部で足すと、ちょうど n × 次元 = " ++ show (ntr5 * 2) ++ "（1e-8）", near s2 (i2d (ntr5 * 2)) 1e-8)
     , ("学習データの平均のマハラノビス距離は 0", near (mahal (dM d) (mM (dM d))) 0 1e-12)
     , ("アンサンブルの 1 つ（リッジ回帰）：解での損失の勾配がほぼ 0（1e-7）", maxL (map abs g) < 1e-7)
     , ("ROC は (0, 0) から (1, 1) まで、右上へ進むだけ", mono && rFpr r0 == 0 && rTpr r0 == 0 && rFpr rl == 1 && rTpr rl == 1)
     , ("完全に分かれていれば AUC = 1、同じ点数なら 0.5", mannWhitney [1, 2, 3] [4, 5] == 1 && aucTrap (rocCurve [1, 2, 3] [4, 5]) == 1 && aucTrap (rocCurve [2, 2] [2, 2]) == 0.5)
     , ("遠いずれは、どちらの点数でもよく見つかる（AUC > 0.9）", and [ mannWhitney (sNeg s) (sPos s) > 0.9 | s <- sc ]) ]

-- ==================================================
-- ここから下は「安全の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（安全標識：濃い紺の地に白い文字、黄色 = 注意、緑 = 安全。色だけでなく形や線でも区別する）
type RGB = (Float, Float, Float)

bgc, ink, amb, grn, sky, coral, lilac, dimc, panelc, linec, gridc :: RGB
bgc = (11, 22, 40)                            -- 背景（濃い紺）
ink = (236, 240, 246)                         -- 文字（白）
amb = (255, 194, 51)                          -- 注意（黄色）
grn = (60, 203, 138)                          -- 安全（緑）
sky = (120, 186, 250)
coral = (255, 120, 100)
lilac = (190, 160, 250)
dimc = (140, 154, 176)
panelc = (20, 35, 60)
linec = (58, 78, 110)
gridc = (17, 31, 53)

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

-- ---- 小さな回帰：ガウス型の山（RBF）を並べた特徴 → リッジ回帰（正規方程式をコレスキー分解で解く）
-- x と各中心はどちらも数のリスト（1 次元なら長さ 1）。先頭は 1（切片）
rbfFeat :: [Double] -> [[Double]] -> Double -> [Double]
rbfFeat x centers w = 1 : [ exp (negate (foldl' (\s (xi, ci) -> s + (xi - ci) ** 2) 0 (zip x c)) / (2 * w * w)) | c <- centers ]

-- A（対称・正定値）x = b
cholSolve :: [[Double]] -> [Double] -> [Double]
cholSolve a b = runST $ do
  let n = length b
      av = U.fromList (concat [ take n (r ++ repeat 0) | r <- take n (a ++ repeat []) ])
  l <- UM.replicate (n * n) 0
  forM_ [0 .. n - 1] $ \i -> forM_ [0 .. i] $ \j -> do
    s <- foldlM' (\s k -> do { lik <- UM.unsafeRead l (i * n + k); ljk <- UM.unsafeRead l (j * n + k); pure (s - lik * ljk) }) (U.unsafeIndex av (i * n + j)) [0 .. j - 1]
    if i == j then UM.unsafeWrite l (i * n + j) (sqrt (max s 1e-12))
    else do { ljj <- UM.unsafeRead l (j * n + j); UM.unsafeWrite l (i * n + j) (s / ljj) }
  y <- UM.replicate n 0
  forM_ [0 .. n - 1] $ \i -> do
    s <- foldlM' (\s k -> do { lik <- UM.unsafeRead l (i * n + k); yk <- UM.unsafeRead y k; pure (s - lik * yk) }) (at' b i 0) [0 .. i - 1]
    lii <- UM.unsafeRead l (i * n + i)
    UM.unsafeWrite y i (s / lii)
  x <- UM.replicate n 0
  forM_ [n - 1, n - 2 .. 0] $ \i -> do
    yi <- UM.unsafeRead y i
    s <- foldlM' (\s k -> do { lki <- UM.unsafeRead l (k * n + i); xk <- UM.unsafeRead x k; pure (s - lki * xk) }) yi [i + 1 .. n - 1]
    lii <- UM.unsafeRead l (i * n + i)
    UM.unsafeWrite x i (s / lii)
  U.toList <$> U.freeze x

foldlM' :: Monad m => (b -> a -> m b) -> b -> [a] -> m b
foldlM' f = go
  where go !acc [] = pure acc
        go !acc (x : xs) = f acc x >>= \a -> go a xs

-- 損失 ½Σ(θ·f − y)² + ½λ|θ|² を最小にする θ：(FᵀF + λI) θ = Fᵀy
ridgeFit :: [[Double]] -> [Double] -> Double -> [Double]
ridgeFit f y lam = runST $ do
  let m = length (headOr [] f)
  a <- UM.replicate (m * m) 0
  b <- UM.replicate m 0
  forM_ (zip f y) $ \(row, yr) -> do
    let rv = U.fromList (take m (row ++ repeat 0))
    forM_ [0 .. m - 1] $ \i -> do
      let fi = U.unsafeIndex rv i
      UM.unsafeModify b (+ fi * yr) i
      forM_ [0 .. m - 1] $ \j -> UM.unsafeModify a (+ fi * U.unsafeIndex rv j) (i * m + j)
  forM_ [0 .. m - 1] $ \i -> UM.unsafeModify a (+ lam) (i * m + i)
  av <- U.freeze a
  bv <- U.freeze b
  pure (cholSolve [ [ U.unsafeIndex av (i * m + j) | j <- [0 .. m - 1] ] | i <- [0 .. m - 1] ] (U.toList bv))

-- その損失の勾配（解では 0 になるはず）
ridgeGrad :: [Double] -> [[Double]] -> [Double] -> Double -> [Double]
ridgeGrad th f y lam = foldl' (\g (row, yr) -> let e = dotv th row - yr in zipWith (\gi fi -> gi + e * fi) g (row ++ repeat 0)) (map (lam *) th) (zip f y)

dotv :: [Double] -> [Double] -> Double
dotv a b = foldl' (+) 0 (zipWith (*) a b)

-- ---- ROC 曲線と AUC：しきい値を下げていき、「異常を異常と言えた割合」と「ふつうを異常とまちがえた割合」を数える
data RocPt = RocPt { rFpr, rTpr, rThr :: !Double }

-- 点数が大きいほど「異常っぽい」。(0,0) から (1,1) まで
rocCurve :: [Double] -> [Double] -> [RocPt]
rocCurve neg pos = RocPt 0 0 (1 / 0) : go 0 0 allS
  where
    nn = i2d (length neg)
    np = i2d (length pos)
    allS = sortBy (\a b -> compare (fst b) (fst a)) ([ (s, False) | s <- neg ] ++ [ (s, True) | s <- pos ])   -- 安定な並べかえ（JavaScript の sort と同じ）
    go _ _ [] = []
    go !fp !tp ((s, isPos) : rest) =
      let tp' = if isPos then tp + 1 else tp
          fp' = if isPos then fp else fp + 1
          brk = case rest of
            [] -> True
            ((s2, _) : _) -> s2 /= s
      in if brk then RocPt (fp' / nn) (tp' / np) s : go fp' tp' rest else go fp' tp' rest

-- 台形の面積の和
aucTrap :: [RocPt] -> Double
aucTrap pts = foldl' (+) 0 [ (rFpr b - rFpr a) * (rTpr b + rTpr a) / 2 | (a, b) <- zip pts (drop 1 pts) ]

-- 異常 1 つ・ふつう 1 つを組にして、異常のほうが点数が高い割合（同点は 1/2）
mannWhitney :: [Double] -> [Double] -> Double
mannWhitney neg pos = foldl' (\c p -> foldl' (\c2 n -> c2 + (if p > n then 1 else if p == n then 0.5 else 0)) c neg) 0 pos / (i2d (length neg) * i2d (length pos))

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
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- 紺の地にうすい方眼
navyBoard :: Env -> Picture
navyBoard env =
  let w = envW env
      h = envH env
      grid = [ Line [(x, 0), (x, h)] | k <- [0 .. floor (w / 40) :: Int], let x = i2f k * 40 ]
          ++ [ Line [(0, y), (w, y)] | k <- [0 .. floor (h / 40) :: Int], let y = i2f k * 40 ]
  in Pictures [Color (col bgc) (rectTL 0 0 w h), Color (col gridc) (Pictures grid)]

-- 線分 a–b を多角形 poly の中だけに切る（多角形はへこんでいてもよい）
clipSegPoly :: [(Float, Float)] -> (Float, Float) -> (Float, Float) -> [((Float, Float), (Float, Float))]
clipSegPoly poly (ax, ay) (bx, by) =
  let dx = bx - ax
      dy = by - ay
      edges = zip poly (drop 1 poly ++ take 1 poly)
      cut ((px, py), (qx, qy)) =
        let ex = qx - px
            ey = qy - py
            den = dx * ey - dy * ex
        in if abs den < 1e-9 then [] else
             let t = ((px - ax) * ey - (py - ay) * ex) / den
                 s = ((px - ax) * dy - (py - ay) * dx) / den
             in [t | t > 0, t < 1, s >= 0, s <= 1]
      ts = sortBy compare (0 : 1 : concatMap cut edges)
      pt t = (ax + dx * t, ay + dy * t)
  in [ (pt t0, pt t1) | (t0, t1) <- zip ts (drop 1 ts), t1 - t0 > 1e-6, insidePoly poly (pt ((t0 + t1) / 2)) ]

insidePoly :: [(Float, Float)] -> (Float, Float) -> Bool
insidePoly poly (x, y) = odd (length [ () | ((x1, y1), (x2, y2)) <- zip poly (drop 1 poly ++ take 1 poly)
                                          , (y1 > y) /= (y2 > y), x < x1 + (y - y1) * (x2 - x1) / (y2 - y1) ])

-- 黄色と紺のしま模様（立ち入り禁止の印）。しまは多角形 poly の中だけ。bx by bw bh = しまを引く範囲（外わくの長方形）
hazardPoly :: [(Float, Float)] -> Float -> Float -> Float -> Float -> Color -> Float -> Picture
hazardPoly poly x y w h c gap0 =
  let gap = if gap0 <= 0 then 16 else gap0
      ss = takeWhile (< w + h) (iterate (+ gap) (negate h))
  in Color c (Pictures [ lineW (gap * 0.45) p q | s <- ss, (p, q) <- clipSegPoly poly (x + s, y + h) (x + s + h, y) ])

-- 長方形（round なら楕円）の中を紺でぬって、しまを引く（p5.js 版の hazardRect）
hazardRect :: Float -> Float -> Float -> Float -> Color -> Float -> Bool -> Picture
hazardRect x y w h c gap rnd' =
  if not (w > 1 && h > 1) then Blank else
    let poly = if rnd' then [ (x + w / 2 + w / 2 * cos a, y + h / 2 + h / 2 * sin a) | k <- [0 .. 47 :: Int], let a = 2 * pi * i2f k / 48 ]
               else [(x, y), (x + w, y), (x + w, y + h), (x, y + h)]
    in Pictures [Color (col bgc) (Polygon poly), hazardPoly poly x y w h c gap]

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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col grn else col coral)
