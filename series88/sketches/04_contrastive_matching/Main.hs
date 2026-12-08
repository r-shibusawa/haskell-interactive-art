-- ============================================
-- 04 画像と言葉を結ぶ（対照学習）─ 画像（10 × 10 の色つき図形）と説明文（「赤い 大きい 円」）を、それぞれ 16 個の数のベクトルにする。
-- 画像の側も言葉の側も、ただの 1 次元の掛け算（線形の変換）+ 長さを 1 にそろえるだけ。
-- 16 組ずつ並べて、正しい組（表の対角線）の類似度が高く、ちがう組が低くなるように学習する（InfoNCE の損失、勾配は手書き）。
-- 本物の CLIP（2021）のしくみをうんと小さくしたおもちゃ版。言葉から画像を探す検索も作れる
-- 言葉と画像と行動を結ぶ大きな話はシリーズ 77。ここでは、いちばん小さな形で手を動かす
-- 操作：クリック 単語を選んで検索　N 表の組を入れかえる　スペース 学習を止める／再開　R 最初から　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
{-# OPTIONS_GHC -O2 #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2, blue, orange)
import Control.Exception (evaluate)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl', sortBy)
import Data.Ord (comparing)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32, Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import qualified Data.Sequence as Seq

res4, dim4, batch4n :: Int
res4 = 10                                     -- ★ 画像の大きさ
dim4 = 16                                     -- ★ ベクトルの長さ
batch4n = 16                                  -- ★ 1 回の組の数

tau4, lr4 :: Double
tau4 = 0.1                                    -- ★ 温度 τ
lr4 = 3e-3                                    -- ★ 学習率

word4 :: [String]
word4 = ["red", "blue", "green", "yellow", "small", "big", "circle", "square", "triangle", "cross"]

-- 線形の変換（16 × 入力の数）と、その Adam の状態
data Enc = Enc { eW, eM, eV :: !Vec, eNIn, eT :: !Int }

-- 1 つ分の答え：a = W x、長さ n、長さ 1 にした u
data Emb = Emb { emA :: !Vec, emN :: !Double, emU :: !Vec }

data World = World
  { wPool  :: !ShapeSet
  , wBows  :: !(V.Vector Vec)
  , wEncI, wEncT :: !Enc
  , wRng   :: !Rng
  , wSteps :: !Int
  , wHist  :: !(Seq.Seq Double)
  , wRun   :: !Bool
  , wShow  :: [Int]
  , wQuery :: [Int]
  , wGal   :: !(V.Vector Vec)                 -- 800 枚の画像のベクトル（ときどき計算し直す）
  , wTest  :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "88-04 Contrastive matching" world0)
  { skBack  = col wall
  , skStart = \_ -> do
      printSelfTest selfTest
      forceSet (wPool world0)
      pure world0 { wTest = selfTest }
  , skStep  = \env _ w -> pure (step env w)
  , skDraw  = draw
  , skEvent = event }

opt4 :: SetOpt
opt4 = (setOpt res4) { soRgb = True, soNShape = 4 }

world0 :: World
world0 =
  let pool = makeShapeSet 800 4 opt4
  in pickShow4 1 (reset4 (World pool (V.map bowOf4 (ssSpecs pool)) (linNew4 1 1) (linNew4 1 1) (rngOf 1) 0 Seq.empty True [] [1, 1, 2] V.empty []))

-- 単語があれば 1（単語の袋）
bowOf4 :: Spec -> Vec
bowOf4 s = U.generate 10 (\i -> if i == spCol s || i == 4 + spSize s || i == 6 + spShape s then 1 else 0)

capOf4 :: Spec -> String
capOf4 s = at' word4 (spCol s) "" ++ " " ++ at' word4 (4 + spSize s) "" ++ " " ++ at' word4 (6 + spShape s) ""

linNew4 :: Int -> Int -> Enc
linNew4 nIn seed =
  let ws = withSeed seed (replicateR (dim4 * nIn) randn)
      z = U.replicate (dim4 * nIn) 0
  in Enc (U.fromListN (dim4 * nIn) (map (* sqrt (1 / i2d nIn)) ws)) z z nIn 0

reset4 :: World -> World
reset4 w = w { wEncI = linNew4 (3 * res4 * res4) 41, wEncT = linNew4 10 42, wSteps = 0, wHist = Seq.empty, wRng = rngOf 404, wGal = V.empty }

-- ベクトル a = W x、長さを 1 にした u = a / |a|
encode4 :: Enc -> Vec -> Emb
encode4 e x =
  let ni = eNIn e
      a = U.generate dim4 (\j -> dotFrom 0 (eW e) (j * ni) x ni)
      n0 = sqrt (U.foldl' (\p q -> p + q * q) 0 a)
      n = if n0 == 0 || isNaN n0 then 1e-12 else n0
  in Emb a n (U.map (/ n) a)

dotU :: Vec -> Vec -> Double
dotU p q = U.foldl' (+) 0 (U.zipWith (*) p q)

simMatrix4 :: [Emb] -> [Emb] -> [[Double]]
simMatrix4 us vs = [ [ dotU (emU u) (emU v) | v <- vs ] | u <- us ]

-- 両方向の InfoNCE → (損失, 類似度の表, 勾配（画像の側, 言葉の側）)
infoNCE4 :: [Vec] -> [Vec] -> Enc -> Enc -> (Double, [[Double]], (Vec, Vec))
infoNCE4 xs bs e1 e2 =
  let b = length xs
      us = map (encode4 e1) xs
      vs = map (encode4 e2) bs
      s = V.fromList (map U.fromList (simMatrix4 us vs))
      sAt i j = (s V.! i) U.! j
      -- dir 0：画像 → 言葉（行）、dir 1：言葉 → 画像（列）
      terms = [ (dir, i, z, m, es, se) | dir <- [0 :: Int, 1], i <- [0 .. b - 1]
              , let z = [ (if dir == 1 then sAt j i else sAt i j) / tau4 | j <- [0 .. b - 1] ]
              , let m = maxL z, let es = map (\v -> exp (v - m)) z, let se = sumOf es ]
      l = foldl' (\acc (_, i, z, m, _, se) -> acc + (negate (at' z i 0 - m) + log se) / (2 * i2d b)) 0 terms
      gm = V.accum (+) (V.replicate (b * b) 0)
             [ (if dir == 1 then j * b + i else i * b + j, (e / se - (if i == j then 1 else 0)) / (2 * i2d b) / tau4)
             | (dir, i, _, _, es, se) <- terms, (j, e) <- zip [0 ..] es ]
      gAt i j = gm V.! (i * b + j)
      gu = [ U.generate dim4 (\k -> sumOf [ gAt i j * (emU v U.! k) | (j, v) <- zip [0 ..] vs ]) | i <- [0 .. b - 1] ]
      gv = [ U.generate dim4 (\k -> sumOf [ gAt i j * (emU u U.! k) | (i, u) <- zip [0 ..] us ]) | j <- [0 .. b - 1] ]
  in (l, [ [ sAt i j | j <- [0 .. b - 1] ] | i <- [0 .. b - 1] ], (backNorm4 e1 us gu xs, backNorm4 e2 vs gv bs))

-- u = a/|a| の逆伝播：da = (gu − u (u·gu)) / |a|、そして dW += da xᵀ
backNorm4 :: Enc -> [Emb] -> [Vec] -> [Vec] -> Vec
backNorm4 e es gs xs =
  let ni = eNIn e
      das = V.fromList [ U.map (/ emN em) (U.zipWith (\gj uj -> gj - uj * dotU (emU em) g) g (emU em)) | (em, g) <- zip es gs ]
      xv = V.fromList xs
      nn = V.length das
  in U.generate (dim4 * ni) $ \q ->
       let (j, i) = q `divMod` ni
           go !k !acc = if k >= nn then acc else go (k + 1) (acc + U.unsafeIndex (das V.! k) j * U.unsafeIndex (xv V.! k) i)
       in go 0 0

-- 説明文が重ならない B 組をランダムに
batch4 :: ShapeSet -> Int -> R [Int]
batch4 pool b = go (0 :: Int) [] []
  where
    go k idx seen
      | length idx >= b || k >= 500 = pure (reverse idx)
      | otherwise = do
          i <- rndInt (V.length (ssXs pool))
          let c = capOf4 (ssSpecs pool V.! i)
          if c `elem` seen then go (k + 1) idx seen else go (k + 1) (i : idx) (c : seen)

adamEnc :: Vec -> Enc -> Enc
adamEnc g e = let t = eT e + 1
                  (w', m', v') = adamVec lr4 t 1 (eW e) g (eM e) (eV e)
              in e { eW = w', eM = m', eV = v', eT = t }

-- 学習 1 回 → (損失, 画像の側, 言葉の側)
trainStep4 :: ShapeSet -> V.Vector Vec -> Enc -> Enc -> R (Double, Enc, Enc)
trainStep4 pool bows e1 e2 = do
  idx <- batch4 pool batch4n
  let (l, _, (g1, g2)) = infoNCE4 [ ssXs pool V.! i | i <- idx ] [ bows V.! i | i <- idx ] e1 e2
  pure (l, adamEnc g1 e1, adamEnc g2 e2)

pickShow4 :: Int -> World -> World
pickShow4 s w = w { wShow = withSeed (4000 + s) (batch4 (wPool w) 8) }

diagGap4 :: [[Double]] -> (Double, Double)
diagGap4 s =
  let n = length s
      cells = [ (i == j, v) | (i, r) <- zip [0 :: Int ..] s, (j, v) <- zip [0 ..] r ]
  in ( foldl' (\a (d, v) -> if d then a + v / i2d n else a) 0 cells
     , foldl' (\a (d, v) -> if d then a else a + v / i2d (n * n - n)) 0 cells )

step :: Env -> World -> World
step env w0 =
  let w1 = if wRun w0 && envFrame env `mod` 2 == 0     -- ★ 2 フレームに 1 回だけ学習（ゆっくり見るため）
             then let ((l, e1, e2), g) = runWith (wRng w0) (trainStep4 (wPool w0) (wBows w0) (wEncI w0) (wEncT w0))
                  in w0 { wEncI = e1, wEncT = e2, wRng = g, wSteps = wSteps w0 + 1
                        , wHist = if Seq.length (wHist w0) < 200000 then wHist w0 Seq.|> l else wHist w0 }
             else w0
  in if envFrame env `mod` 15 == 1 || V.length (wGal w1) /= V.length (ssXs (wPool w1))
       then w1 { wGal = V.map (emU . encode4 (wEncI w1)) (ssXs (wPool w1)) }
       else w1

draw :: Env -> World -> Picture
draw env w = view env
  ( [ board env
    , hudTitle env "Linking images and words: train so only the right pairs come close (a tiny CLIP-like toy)"
        "Click choose words to search   N swap the table pairs   Space pause/resume training   R restart   S save"
    , note "Similarity" 30 (y0 - 100) ink 14, note "rows = images" 30 (y0 - 80) dimc 14, note "cols = captions" 30 (y0 - 60) dimc 14
    , note "diagonal = right" 30 (y0 - 40) dimc 14 ]
  ++ [ Translate (x0 + i2f j * cs + cs / 2 + 4) (y0 - 8) (Rotate 60 (sayLM (capOf4 (ssSpecs pool V.! i)) 0 0 14 (col ink))) | (j, i) <- zip [0 :: Int ..] (wShow w) ]
  ++ concat [ drawPix xi 30 (y0 + 40 + i2f i * cs) (cs - 6) res4 True :
              concat [ [ Color (col (mixC paper blue t)) (rectTL (x0 + i2f j * cs) (y0 + 40 + i2f i * cs) (cs - 3) (cs - 3)) ]
                       ++ [ Color (col orange) (frameTL 2 (x0 + i2f j * cs) (y0 + 40 + i2f i * cs) (cs - 3) (cs - 3)) | i == j ]
                       ++ [ sayM (fmtN v 2) (x0 + i2f j * cs + cs / 2 - 1) (y0 + 40 + i2f i * cs + cs / 2 - 1) 14 (col (if t > 0.6 then panelc else ink)) ]
                     | (j, v) <- zip [0 :: Int ..] row, let t = clampv ((v + 1) / 2) 0 1 ]
            | (i, (xi, row)) <- zip [0 :: Int ..] (zip xs s) ]
  ++ [ note ("diagonal mean " ++ fmtN dg 3 ++ "   others " ++ fmtN od 3) 30 (y0 + 40 + 8 * cs + 22) ink 14
     , note ("trained " ++ show (wSteps w) ++ (if wRun w then "" else " (paused)") ++ "   loss " ++ fmtN (if Seq.null (wHist w) then 0 / 0 else Seq.index (wHist w) (Seq.length (wHist w) - 1)) 3) 30 (y0 + 40 + 8 * cs + 44) dimc 14
     , note "Search images by words (top 6 of 800 by similarity)" rx 116 ink 14 ]
  ++ [ Pictures [ Color (col (if on then blue else panelc)) (rectTL x y 84 30), Color (col (if on then blue else linec)) (frameTL 1 x y 84 30)
                , sayM (at' word4 (at' [0, 4, 6] g 0 + k) "") (x + 42) (y + 15) 14 (col (if on then panelc else ink)) ]
     | g <- [0 .. 2], k <- [0 .. (if g == 1 then 1 else 3)], let x = rx + i2f k * 92, let y = 128 + i2f g * 40, let on = at' q g 0 == k ]
  ++ concat [ [ drawPix (ssXs pool V.! i) (rx + i2f k * 92) 260 80 res4 True
              , note (fmtN v 2 ++ (if ok then "  OK" else "")) (rx + i2f k * 92) 360 (if ok then okc else dimc) 14 ]
            | (k, (v, i, ok)) <- zip [0 :: Int ..] top6 ]
  ++ [ note ("Images with all 3 words right: " ++ show (length (filter (\(_, _, ok) -> ok) top6)) ++ " of the top 6") rx 386 ink 14
     , plotAxes g "training steps" "loss (random guess: log 16 = 2.77)" [0, gx1 g] [0, 1, 2, 2.77]
     , drawCurveSeq4 g (wHist w) (col blue) 2
     , Color (col orange) (Line [(gx g, gY g (log 16)), (gx g + gw g, gY g (log 16))])
     , note "image -> u = Wi x / |Wi x|   words -> v = Wt b / |Wt b|   similarity = u.v (-1 to 1)" rx 690 ink 14
     , note "loss: softmax cross-entropy picking the right pair" rx 712 dimc 14
     , note ("in each row and column (sim / tau, tau = " ++ jsNum tau4 ++ ")") rx 730 dimc 14
     , drawSelfTest env (wTest w) ] )
  where
    pool = wPool w
    q = wQuery w
    xs = [ ssXs pool V.! i | i <- wShow w ]
    bs = [ wBows w V.! i | i <- wShow w ]
    (_, s, _) = infoNCE4 xs bs (wEncI w) (wEncT w)
    (dg, od) = diagGap4 s
    cs = 46
    x0 = 200
    y0 = 270
    rx = 660
    qb = U.generate 10 (\i -> if i == at' q 0 0 || i == 4 + at' q 1 0 || i == 6 + at' q 2 0 then 1 else 0)
    qv = emU (encode4 (wEncT w) qb)
    scored = sortBy (\(a, i, _) (b, j, _) -> compare b a <> compare i j)
               [ (dotU u qv, i, False) | (i, u) <- zip [0 ..] (V.toList (wGal w)) ]
    top6 = [ (v, i, spCol sp == at' q 0 0 && spSize sp == at' q 1 0 && spShape sp == at' q 2 0) | (v, i, _) <- take 6 scored, let sp = ssSpecs pool V.! i ]
    g = G (rx + 40) 440 500 180 0 (i2d (max 100 (Seq.length (wHist w)))) 0 (log (i2d batch4n) + 0.2)

mixC :: RGB -> RGB -> Double -> RGB
mixC (a, b, c) (d, e, f) t = let tt = f2 t in (a + (d - a) * tt, b + (e - b) * tt, c + (f - c) * tt)

drawCurveSeq4 :: G -> Seq.Seq Double -> Color -> Float -> Picture
drawCurveSeq4 g arr c sw =
  let n = Seq.length arr
      stride = max 1 ((n + 799) `div` 800)
      pts = [ (gX g (i2d i), gY g v) | i <- [0, stride .. n - 1], let v = Seq.index arr i, isFin v ]
  in Color c (polyline sw pts)

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (MouseButton LeftButton) Down _ pos ->
    let (mx, my) = toP5 env pos
        hits = [ (g, k) | g <- [0 .. 2], k <- [0 .. (if g == 1 then 1 else 3)]
                        , let x = 660 + i2f k * 92, let y = 128 + i2f g * 40
                        , mx >= x && mx <= x + 84 && my >= y && my <= y + 30 ]
    in pure (foldl' (\ww (g, k) -> ww { wQuery = setAt g k (wQuery ww) }) w hits)
  EventKey (SpecialKey KeySpace) Down _ _ -> pure w { wRun = not (wRun w) }
  EventKey (Char c) Down _ _
    | c == 'n' || c == 'N' -> pure (pickShow4 (envFrame env) w)
    | c == 'r' || c == 'R' -> pure (reset4 w)
    | c == 's' || c == 'S' -> saveSvg "contrastive_matching" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 学習の前と後で、類似度の表の対角線はどう変わる？
-- 2. 「黄色い 小さい 十字」で検索しよう。上位に来る画像で、合っていない単語はどれ？
-- 3. ★ tau4 を 1 にすると？（類似度の差が小さく見積もられ、学習がゆっくりになる）
-- 4. ★ dim4 を 2 にすると、32 通りの説明文を区別できる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let pool = makeShapeSet 300 44 opt4
      e1 = linNew4 (3 * res4 * res4) 1
      e2 = linNew4 10 2
      xs = take 6 (V.toList (ssXs pool))
      bs = map bowOf4 (take 6 (V.toList (ssSpecs pool)))
      (_, _, (g1, g2)) = infoNCE4 xs bs e1 e2
      lossWith a b = let (l, _, _) = infoNCE4 xs bs a b in l
      bumpE e k h = e { eW = eW e U.// [(k, eW e U.! k + h)] }
      fd1 k = (lossWith (bumpE e1 k 1e-6) e2 - lossWith (bumpE e1 k (-1e-6)) e2) / 2e-6
      fd2 k = (lossWith e1 (bumpE e2 k 1e-6) - lossWith e1 (bumpE e2 k (-1e-6))) / 2e-6
      worst = foldl' max 0 ([ relErr (fd1 k) (g1 U.! k) | k <- [5, 777, 2400] ] ++ [ relErr (fd2 k) (g2 U.! k) | k <- [3, 77, 150] ])
      s0 = simMatrix4 (map (encode4 e1) xs) (map (encode4 e2) bs)
      -- 学習すると対角線が上がる（別の重みで 150 回）
      bows = V.map bowOf4 (ssSpecs pool)
      (before, after) = withSeed 45 $ do
        tb <- batch4 pool 8
        let simOf a b = simMatrix4 [ encode4 a (ssXs pool V.! i) | i <- tb ] [ encode4 b (bows V.! i) | i <- tb ]
            ei = linNew4 (3 * res4 * res4) 7
            et = linNew4 10 8
        (ei', et') <- foldlR (\(a, b) _ -> do { (_, a', b') <- trainStep4 pool bows a b; pure (a', b') }) (ei, et) [1 .. 150 :: Int]
        pure (diagGap4 (simOf ei et), diagGap4 (simOf ei' et'))
  in [ ("対照学習の損失の勾配（長さをそろえる部分もふくむ）= 差分（相対誤差 " ++ toExpN 1 worst ++ " < 1e-4）", worst < 1e-4)
     , ("類似度は −1〜1（長さ 1 のベクトルの内積）", all (all (\v -> v >= -1 - 1e-12 && v <= 1 + 1e-12)) s0)
     , ("150 回学習すると、対角線（正しい組）の類似度の平均が上がり、それ以外との差が 0.3 以上ひらく（" ++ fmtN (fst before - snd before) 2 ++ " → " ++ fmtN (fst after - snd after) 2 ++ "）"
       , fst after > fst before && fst after - snd after > 0.3 && fst after - snd after > fst before - snd before) ]

-- ==================================================
-- ここから下は「生成 AI の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（ギャラリーの白い壁：グラファイトの文字、作品ラベルの青、合図のオレンジ）
type RGB = (Float, Float, Float)

type Vec = U.Vector Double                    -- 数の列（画像・ベクトル）

wall, ink, blue, orange, okc, badc, dimc, panelc, linec, paper :: RGB
wall = (245, 243, 239)                        -- 背景（白い壁）
ink = (40, 42, 47)                            -- 文字（グラファイト）
blue = (47, 92, 154)                          -- 作品ラベルの青
orange = (226, 106, 28)                       -- 合図のオレンジ
okc = (38, 128, 84)
badc = (196, 52, 40)
dimc = (118, 121, 128)
panelc = (255, 255, 255)
linec = (214, 209, 200)
paper = (251, 250, 247)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- 0〜255 の小数を画素の 1 バイトに（p5.js の pixels と同じく、丸めてはさむ）
w8 :: Double -> Word8
w8 v = if isNaN v then 0 else fromIntegral (max 0 (min 255 (round v :: Int)))

-- 白い壁と、下に床のふち（p5.js 版の wallBg）
board :: Env -> Picture
board env = Pictures [Color (col wall) (rectTL 0 0 (envW env) (envH env)), Color (makeColorI 232 229 223 255) (rectTL 0 (envH env - 6) (envW env) 6)]

-- 枠だけの長方形（p5.js 版の frameBox）
frameBox :: Float -> Float -> Float -> Float -> Picture
frameBox x y w h = Color (col linec) (frameTL 1 x y w h)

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


-- 文字列を sep でつなぐ（JavaScript の join）
joinWith :: String -> [String] -> String
joinWith sep xs = case xs of
  [] -> ""
  (x : rest) -> x ++ concatMap (sep ++) rest

-- 最後の n 個だけ覚える（新しいものが先頭）。平均は meanOf
pushLast :: Int -> a -> [a] -> [a]
pushLast n v xs = take n (v : xs)

-- リストの要素を全部、今すぐ計算する
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs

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


-- 長さ n の標準正規分布の列（p5.js 版の randnVec）
randnVec :: Int -> R Vec
randnVec n = fmap (U.fromListN n) (replicateR n randn)

-- ---- 小さな図形の画像（学習データ）。本物の画像は使わず、ここで 1 枚ずつ描いて作る
-- 値は −1（紙の白）〜 +1（インク）。色つきは R, G, B の 3 面（白い紙 = +1, +1, +1）
shapeNames, sizeNames, colorNames :: [String]
shapeNames = ["circle", "square", "triangle", "cross", "line"]
sizeNames = ["small", "big"]
colorNames = ["red", "blue", "green", "yellow"]

inkRGB :: [(Double, Double, Double)]          -- 0〜1
inkRGB = [(0.80, 0.16, 0.13), (0.14, 0.32, 0.74), (0.10, 0.56, 0.30), (0.94, 0.72, 0.06)]

inkCh :: Int -> Int -> Double                 -- 色 c の ch 番目の面（0 R、1 G、2 B）
inkCh c ch = let (r, g, b) = at' inkRGB c (0, 0, 0) in if ch == 0 then r else if ch == 1 then g else b

-- 図形の設計図：形、大きさ、色、ずれ x・y、向き
data Spec = Spec { spShape, spSize, spCol :: !Int, spJx, spJy :: !Double, spAng :: !Int }

-- 乱数を引く順番はいつも同じ：形 → 大きさ → 色 → ずれ x → ずれ y → 向き
randomSpec :: Int -> R Spec
randomSpec nShape = do
  sh <- rndInt nShape
  sz <- rndInt 2
  c <- rndInt 4
  jx <- rndRange (-1) 1
  jy <- rndRange (-1) 1
  an <- rndInt 4
  pure (Spec sh sz c jx jy an)

-- 中心からのずれ (dx, dy)（y は下向き）、半分の大きさ s
insideShape :: Spec -> Double -> Double -> Double -> Bool
insideShape sp dx dy s = case spShape sp of
  0 -> dx * dx + dy * dy <= s * s
  1 -> abs dx <= 0.82 * s && abs dy <= 0.82 * s
  2 -> dy >= negate s && dy <= 0.8 * s && abs dx <= (dy + s) / 1.8
  3 -> (abs dx <= 0.32 * s && abs dy <= s) || (abs dy <= 0.32 * s && abs dx <= s)
  5 -> let r2 = dx * dx + dy * dy in r2 <= s * s && r2 >= 0.36 * s * s   -- 輪（08 の「新しい作風」でだけ使う）
  _ -> let a = (i2d (spAng sp) * pi) / 4
           al = dx * cos a + dy * sin a
           pe = negate dx * sin a + dy * cos a
       in abs al <= 1.1 * s && abs pe <= max 0.6 (0.26 * s)

-- 各ピクセルのうち図形がおおう割合（4 × 4 の点で数える）→ 長さ res × res
coverOf :: Spec -> Int -> Vec
coverOf sp res =
  let rd = i2d res
      s = rd * (if spSize sp /= 0 then 0.36 else 0.23)
      cx = rd / 2 + spJx sp
      cy = rd / 2 + spJy sp
  in U.generate (res * res) $ \q ->
       let (y, x) = q `divMod` res
           n = length [ () | sy <- [0 .. 3 :: Int], sx <- [0 .. 3 :: Int]
                           , insideShape sp (i2d x + (i2d sx + 0.5) / 4 - cx) (i2d y + (i2d sy + 0.5) / 4 - cy) s ]
       in i2d n / 16

-- 1 枚の画像（rgb なら長さ 3·res²：R の面、G の面、B の面）
makeSprite :: Spec -> Int -> Bool -> Vec
makeSprite sp res rgb =
  let c = coverOf sp res
      p = res * res
  in if not rgb then U.map (\v -> 2 * v - 1) c
     else U.generate (3 * p) (\q -> let (ch, i) = q `divMod` p
                                        v = c U.! i
                                    in 2 * ((1 - v) + v * inkCh (spCol sp) ch) - 1)

-- 学習データの作り方：画像の大きさ、色つきか、形の種類の数、形ごとの割合、使うかどうかの決まり
data SetOpt = SetOpt { soRes :: !Int, soRgb :: !Bool, soNShape :: !Int, soWeights :: Maybe [Double], soAllow :: Spec -> Bool }

setOpt :: Int -> SetOpt
setOpt res = SetOpt res False 5 Nothing (const True)

data ShapeSet = ShapeSet { ssXs :: !(V.Vector Vec), ssSpecs :: !(V.Vector Spec), ssRes :: !Int }

-- 種 seed から n 枚（ふだんの乱数の列は動かさない）
makeShapeSet :: Int -> Int -> SetOpt -> ShapeSet
makeShapeSet n seed opt =
  let go !tries acc k
        | k >= n || tries >= n * 50 = pure (reverse acc)
        | otherwise = do
            sp0 <- randomSpec (soNShape opt)
            sp <- case soWeights opt of
              Nothing -> pure sp0
              Just ws -> do                   -- 形を割合で選び直す（乱数を 1 つ余分に引く）
                u <- rnd
                let tot = sumOf ws
                    pick kk acc' (w : rest) = let a = acc' + w / tot in if u < a || null rest then kk else pick (kk + 1) a rest
                    pick kk _ [] = kk
                pure sp0 { spShape = pick 0 0 ws }
            if soAllow opt sp then go (tries + 1) (sp : acc) (k + 1) else go (tries + 1) acc k
      specs = withSeed seed (go (0 :: Int) [] 0)
  in ShapeSet (V.fromList [ makeSprite s (soRes opt) (soRgb opt) | s <- specs ]) (V.fromList specs) (soRes opt)

-- 学習データを先に全部作っておく（最初のフレームが止まらないように）
forceSet :: ShapeSet -> IO ()
forceSet s = evaluate (V.foldl' (\a x -> a + U.sum x) 0 (ssXs s)) >> pure ()


-- 値を 1e-6 に丸めた整数の列のハッシュ（FNV-1a 32 ビット）。同じ中身なら同じ数
intHash :: [Vec] -> Word32
intHash = foldl' (\h a -> U.foldl' one h a) 0x811c9dc5
  where
    one h v = let q = fromIntegral (floorI (v * 1e6 + 0.5)) :: Word32
              in foldl' (\hh k -> (hh `xor` ((q `shiftR` (8 * k)) .&. 255)) * 16777619) h [0 .. 3]

-- ---- 小さな画像を大きく描く（1 ピクセル = 1 マス。ぼかさない）
drawPix :: Vec -> Float -> Float -> Float -> Int -> Bool -> Picture
drawPix arr x y sz res rgb =
  let p = res * res
      g i = outAt arr i
      px xx yy =
        let i = yy * res + xx
        in if rgb then (w8 ((g i + 1) * 127.5), w8 ((g (p + i) + 1) * 127.5), w8 ((g (2 * p + i) + 1) * 127.5))
           else let t = clampv ((g i + 1) / 2) 0 1
                    (pr, pg, pb) = paper
                    (ir, ig, ib) = ink
                    mix a b = w8 (realToFrac a + realToFrac (b - a) * t)
                in (mix pr ir, mix pg ig, mix pb ib)
  in Pictures [ imgPic x y sz sz res res px, Color (col linec) (frameTL 1 (x - 0.5) (y - 0.5) (sz + 1) (sz + 1)) ]

-- 画像を (x, y) から幅 dw・高さ dh に広げて描く（f x y = 色）
imgPic :: Float -> Float -> Float -> Float -> Int -> Int -> (Int -> Int -> (Word8, Word8, Word8)) -> Picture
imgPic x y dw dh iw ih f =
  if iw <= 0 || ih <= 0 then Blank
  else Translate (x + dw / 2) (y + dh / 2) (Scale (dw / i2f iw) (negate dh / i2f ih) (pixelImage iw ih 1 f))

-- 進み具合のバー（0〜1）
progressBar :: Float -> Float -> Float -> Double -> String -> Picture
progressBar x y w v lab = Pictures
  [ Color (col linec) (rectTL x y w 8), Color (col blue) (rectTL x y (w * f2 (clampv v 0 1)) 8)
  , if null lab then Blank else note lab x (y - 6) dimc 14 ]

-- ---- 小さなニューラルネット（全結合、かくれ層は ReLU、出力はそのまま）。逆伝播は手書き、学習は Adam
data Layer = Layer { lNi, lNo :: !Int, lW, lB, lMW, lVW, lMB, lVB :: !Vec }
data Mlp = Mlp { mLs :: ![Layer], mT :: !Int }

type Grads = [(Vec, Vec)]                     -- 層ごとの（W の勾配, b の勾配）

-- 大きさ [入力, かくれ…, 出力]、重みは種 seed の正規乱数 × √(2/入力)
mlpNew :: [Int] -> Int -> Mlp
mlpNew sizes seed = withSeed seed $ do
  ls <- mapM (\(ni, no) -> do
                ws <- replicateR (no * ni) randn
                let sc = sqrt (2 / i2d ni)
                    z k = U.replicate k 0
                pure (Layer ni no (U.fromListN (no * ni) (map (* sc) ws)) (z no) (z (no * ni)) (z (no * ni)) (z no) (z no)))
              (zip sizes (drop 1 sizes))
  pure (Mlp ls 0)

-- 戻り値：各層の出力の列（最初が入力、最後が答え）。逆伝播で使う
mlpForward :: Mlp -> Vec -> [Vec]
mlpForward m x0 = go x0 (mLs m)
  where
    go a [] = [a]
    go a (la : rest) =
      let ni = lNi la
          w = lW la
          b = lB la
          lastL = null rest
          o = U.generate (lNo la) $ \j ->
                let s0 = dotFrom (U.unsafeIndex b j) w (j * ni) a ni
                in if lastL || s0 > 0 then s0 else 0
      in a : go o rest

-- s0 + Σ w[r + i]·a[i]（i = 0〜n−1、左から順に足す）
dotFrom :: Double -> Vec -> Int -> Vec -> Int -> Double
dotFrom s0 w r a n = go 0 s0
  where go !i !s = if i >= n then s else go (i + 1) (s + U.unsafeIndex w (r + i) * U.unsafeIndex a i)
{-# INLINE dotFrom #-}

mlpOut :: Mlp -> Vec -> Vec
mlpOut m x = lastOr U.empty (mlpForward m x)

-- 何枚かの入力について、出力の勾配 dOut k 出力 から重みの勾配を足しこむ。戻り値：(勾配, 各入力の出力, 各入力の勾配)
mlpAccum :: Mlp -> [Vec] -> (Int -> Vec -> Vec) -> (Grads, [Vec], [Vec])
mlpAccum m inputs dOutOf = runST $ do
  gs <- mapM (\la -> (,) <$> UM.replicate (lNo la * lNi la) 0 <*> UM.replicate (lNo la) 0) (mLs m)
  res <- mapM (\(k, x) -> do
                 let acts = mlpForward m x
                     out = lastOr U.empty acts
                 dIn <- backInto m acts (dOutOf k out) gs
                 pure (out, dIn)) (zip [0 ..] inputs)
  gf <- mapM (\(a, b) -> (,) <$> U.freeze a <*> U.freeze b) gs
  pure (gf, map fst res, map snd res)

-- 逆伝播（1 枚分）：勾配を gs に足しこみ、入力の勾配を返す
backInto :: Mlp -> [Vec] -> Vec -> [(UM.MVector s Double, UM.MVector s Double)] -> ST s Vec
backInto m acts dOut gs = go (reverse (zip3 [0 :: Int ..] (mLs m) gs)) dOut
  where
    go [] d = pure d
    go ((l, la, (gW, gb)) : rest) d = do
      let ni = lNi la
          w = lW la
          a = at' acts l U.empty
      dIn <- UM.replicate ni 0
      let rows !j = when (j < lNo la) $ do
            let g = U.unsafeIndex d j
                r = j * ni
            when (g /= 0) $ do
              bj <- UM.unsafeRead gb j
              UM.unsafeWrite gb j (bj + g)
              let loop !i = when (i < ni) $ do
                    gw <- UM.unsafeRead gW (r + i)
                    UM.unsafeWrite gW (r + i) (gw + g * U.unsafeIndex a i)
                    di <- UM.unsafeRead dIn i
                    UM.unsafeWrite dIn i (di + g * U.unsafeIndex w (r + i))
                    loop (i + 1)
              loop 0
            rows (j + 1)
          relu !i = when (i < ni) $ do
            when (not (U.unsafeIndex a i > 0)) (UM.unsafeWrite dIn i 0)   -- ReLU
            relu (i + 1)
      rows 0
      when (l > 0) (relu 0)
      d' <- U.freeze dIn
      go rest d'

-- 1 つの配列を Adam で更新（sc = 勾配にかける数）→ (新しい値, m, v)
adamVec :: Double -> Int -> Double -> Vec -> Vec -> Vec -> Vec -> (Vec, Vec, Vec)
adamVec lr t sc p g mm vv =
  let b1 = 0.9
      b2 = 0.999
      c1 = 1 - b1 ** i2d t
      c2 = 1 - b2 ** i2d t
      m' = U.zipWith (\mi gi -> b1 * mi + (1 - b1) * (gi * sc)) mm g
      v' = U.zipWith (\vi gi -> let q = gi * sc in b2 * vi + (1 - b2) * q * q) vv g
      p' = U.zipWith3 (\pi' mi vi -> pi' - (lr * mi / c1) / (sqrt (vi / c2) + 1e-8)) p m' v'
  in (p', m', v')

-- ネット全体を Adam で 1 歩（t を 1 進める）
mlpAdam :: Double -> Double -> Grads -> Mlp -> Mlp
mlpAdam lr sc gs m =
  let t = mT m + 1
      upd la (gW, gb) =
        let (w', mw, vw) = adamVec lr t sc (lW la) gW (lMW la) (lVW la)
            (b', mb, vb) = adamVec lr t sc (lB la) gb (lMB la) (lVB la)
        in la { lW = w', lB = b', lMW = mw, lVW = vw, lMB = mb, lVB = vb }
      ls = zipWith upd (mLs m) gs
  in forceList ls `seq` Mlp ls t             -- 全部を今すぐ計算しておく（計算の予約がたまらないように）

-- l 層目の W の k 番目を v に（差分で勾配を確かめるとき）
setW :: Int -> Int -> Double -> Mlp -> Mlp
setW l k v m = m { mLs = modifyAt l (\la -> la { lW = lW la U.// [(k, v)] }) (mLs m) }

getW :: Int -> Int -> Mlp -> Double
getW l k m = case drop l (mLs m) of
  (la : _) -> outAt (lW la) k
  [] -> 0
-- 逆伝播の勾配 gs と、差分 (L(w + h) − L(w − h)) / 2h をくらべる → いちばん大きい相対誤差（picks = [(層, 番号)]）
gradCheck :: Mlp -> (Mlp -> Double) -> Grads -> [(Int, Int)] -> Double
gradCheck net lossFn gs picks = foldl' max 0
  [ relErr fd g
  | (l, k) <- picks
  , let w0 = getW l k net
        h = 1e-5
        fd = (lossFn (setW l k (w0 + h) net) - lossFn (setW l k (w0 - h) net)) / (2 * h)
        g = outAt (fst (at' gs l (U.empty, U.empty))) k
  , abs fd + abs g > 1e-7 ]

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
-- arr の i 番目を x = xOf i に。長いときは間引いて 800 点まで
drawCurveX :: G -> [Double] -> Color -> Float -> (Int -> Double) -> Picture
drawCurveX g arr c sw xOf =
  let n = length arr
      stride = max 1 ((n + 799) `div` 800)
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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col okc else col badc)

-- 相対誤差 |a − b| / (|a| + |b|)（差分で勾配を確かめるとき）
relErr :: Double -> Double -> Double
relErr a b = abs (a - b) / max 1e-8 (abs a + abs b)
