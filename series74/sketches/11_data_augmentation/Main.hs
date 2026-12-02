-- ============================================
-- 74-11 データを水増しする ─ 方策は上から見たカメラ画像（12 × 12）を見て、手先を物の位置へ動かす（行動 = 目標の位置）。
-- お手本はいつも「机の左上」に物を置いて見せた数回だけ。そのまま学ぶと、ほかの場所に置かれたとき失敗する。
-- 水増し：画像をずらす（正解の位置も同じだけずらす）・90° 回す（正解も回す）・ノイズを加える（正解はそのまま）。
-- 「画像と正解をいっしょに変える」のがこつ。左 = 水増しなし、右 = 水増しあり。色 = その場所に置いたときの誤差。
-- 操作：1 ずらす / 2 回す / 3 ノイズ / ↑↓ お手本の数 / R 種を変える / マウス 画像を見る
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortBy)
import qualified Data.Sequence as Seq
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

img :: Int
img = 12                                      -- ★ 画像の大きさ

blob, cen, scl :: Double
blob = 0.9                                    -- ★ 物のぼけ具合
cen = i2d (img - 1) / 2                       -- 画像の中心
scl = 4.5                                     -- ★ 位置 → 行動の目盛り

trainSteps, stepsPerFrame, maxShift :: Int
trainSteps = 3000                             -- ★ 学習の回数
stepsPerFrame = 10                            -- ★ 1 まとまりの回数（2 フレームに分けて学ぶ）
maxShift = 4                                  -- ★ ずらす最大（画素）

type Img = U.Vector Double
type P = (Double, Double)

-- お手本 1 つ：画像、正解（行動）、置いた位置
data Demo = Demo { dImg :: Img, dLab :: P, dCx, dCy :: !Double }

data Opts = Opts { oShift, oRot, oNoise :: !Bool }

data World = World
  { wNDemo   :: !Int
  , wOpts    :: !Opts
  , wDemos   :: [Demo]
  , wNetN, wNetA :: !Net
  , wOptN, wOptA :: !Adam
  , wSteps   :: !Int
  , wErrN, wErrA :: [Double]
  , wLossN, wLossA :: [Double]
  , wSeedNo  :: !Int
  , wRng     :: !Rng                         -- 学習のまとまりの途中の乱数の列
  , wAccN, wAccA :: !Double                  -- まとまりの途中の損失の合計
  , wNeedEval :: !Bool                       -- 次のフレームで誤差マップを測り直す
  , wTest    :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "74-11 Data augmentation" (rebuild world0))
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure (rebuild world0) { wTest = selfTest }
  , skStep  = \_ _ w -> pure (step w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World 6 (Opts True True True) [] (Net [] []) (Net [] []) (Adam 0 [] []) (Adam 0 [] []) 0 [] [] [] [] 1 (rngOf 1) 0 0 False []

-- ★ カメラ画像を作る：位置 (cx, cy)（画素）にぼけた物。noiseSd = 画素のノイズ
renderImg :: Double -> Double -> Double -> R Img
renderImg cx cy noiseSd = fmap U.fromList $ mapM px [ (x, y) | y <- [0 .. img - 1], x <- [0 .. img - 1] ]
  where
    px (x, y) = do
      let ex = i2d x - cx
          ey = i2d y - cy
          v = exp (negate (ex * ex + ey * ey) / (2 * blob * blob))
      if noiseSd /= 0 then fmap (\z -> v + noiseSd * z) randn else pure (v + 0)

render0 :: Double -> Double -> Img
render0 cx cy = withSeed 1 (renderImg cx cy 0)

labelOf :: Double -> Double -> P                -- 正解の行動 = 物の位置（ロボットの座標）
labelOf cx cy = ((cx - cen) / scl, (cy - cen) / scl)

shiftImg :: Img -> Int -> Int -> Img
shiftImg im dx dy = U.generate (img * img) at
  where
    at k =
      let x = k `mod` img
          y = k `div` img
          sx = x - dx
          sy = y - dy
      in if sx >= 0 && sx < img && sy >= 0 && sy < img then im U.! (sy * img + sx) else 0

-- 90° 回す：(x, y) → (11 − y, x)
rotImg :: Img -> Img
rotImg im = U.replicate (img * img) 0 U.// [ (x * img + (img - 1 - y), im U.! (y * img + x)) | y <- [0 .. img - 1], x <- [0 .. img - 1] ]

-- ★ 水増し 1 回：画像と正解をいっしょに変える
augment :: Demo -> Opts -> R (Img, P)
augment d o = do
  (im1, lab1) <- if oShift o then do
                   let (l0, l1) = dLab d
                       px = l0 * scl + cen
                       py = l1 * scl + cen
                   dx0 <- rndInt (-maxShift) maxShift
                   dy0 <- rndInt (-maxShift) maxShift
                   let dx = floorI (clampv (i2d dx0) (i2d (ceiling (1.5 - px) :: Int)) (i2d (floorI (i2d img - 2.5 - px))))   -- 物が画像の外に出ないように
                       dy = floorI (clampv (i2d dy0) (i2d (ceiling (1.5 - py) :: Int)) (i2d (floorI (i2d img - 2.5 - py))))
                   pure (shiftImg (dImg d) dx dy, (l0 + i2d dx / scl, l1 + i2d dy / scl))
                 else pure (dImg d, dLab d)
  (im2, lab2) <- if oRot o then do
                   k <- rndInt 0 3
                   pure (iterate (\(m, (a, b)) -> (rotImg m, (negate b, a))) (im1, lab1) !! k)
                 else pure (im1, lab1)
  im3 <- if oNoise o then fmap U.fromList (mapM (\v -> fmap (\z -> v + 0.08 * z) randn) (U.toList im2)) else pure im2
  pure (im3, lab2)

rebuild :: World -> World
rebuild w =
  let (demos, na, nb) = withSeed (7411 + wSeedNo w * 3) $ do
        ds <- replicateR (wNDemo w) $ do                       -- お手本は左上だけ
          a <- rnd
          b <- rnd
          let cx = 1.8 + a * 3
              cy = 1.8 + b * 3
          im <- renderImg cx cy 0.05
          pure (Demo im (labelOf cx cy) cx cy)
        n1 <- makeNet [img * img, 32, 2]
        n2 <- makeNet [img * img, 32, 2]
        pure (ds, n1, n2)
  in evalAll w { wDemos = demos, wNetN = na, wOptN = makeAdam na, wNetA = nb, wOptA = makeAdam nb, wSteps = 0, wLossN = [], wLossA = [], wAccN = 0, wAccA = 0, wNeedEval = False }

vP :: P -> U.Vector Double
vP (a, b) = U.fromList [a, b]

-- 16 個のミニバッチ（水増しありなら毎回新しく変える）
trainStep :: [Demo] -> Opts -> Net -> Adam -> Bool -> R (Double, Net, Adam)
trainStep demos o nt op aug = do
  ex <- replicateR 16 $ do
    u <- rnd
    let d = at' demos (floorI (u * i2d (length demos))) (headOr (error "no demo") demos)
    if aug then augment d o else pure (dImg d, dLab d)
  let xs = Seq.fromList (map fst ex)
      ys = Seq.fromList (map (vP . snd) ex)
      (l, g) = mseLossGrad nt xs ys [0 .. 15] Nothing
      (nt', op') = adamStep nt op g 0.003
  pure (l, nt', op')

-- 16 × 16 の置き場所で、手先の目標の誤差
evalAll :: World -> World
evalAll w =
  let res = withSeed 4711 $ mapM (\(i, j) -> do
              let cx = 1.5 + (i2d i / 15) * i2d (img - 4)
                  cy = 1.5 + (i2d j / 15) * i2d (img - 4)
                  (l0, l1) = labelOf cx cy
              im <- renderImg cx cy 0.05
              let e nt = let o = netOut nt im in hypot (outAt o 0 - l0) (outAt o 1 - l1) * scl
              pure (e (wNetN w), e (wNetA w))) [ (i, j) | j <- [0 .. 15 :: Int], i <- [0 .. 15 :: Int] ]
  in w { wErrN = map fst res, wErrA = map snd res }

-- p5.js 版は 1 フレームに 10 回（そのはじめに種を決め直す）。ここでは 10 回を 2 フレームに分け（乱数の列は続きから使うので結果は同じ）、
-- 誤差マップを測り直すのはその次のフレームにする（重いので）
step :: World -> World
step w0
  | wNeedEval w0 = (evalAll w0) { wNeedEval = False }
  | wSteps w0 >= trainSteps = w0
  | otherwise =
      let g0 = if wSteps w0 `mod` stepsPerFrame == 0 then rngOf (7412 + wSteps w0) else wRng w0
          ((w1, a, b), g1) = runWith g0 $
            foldlR (\(w, a0, b0) _ -> do
                      (l1, n1, o1) <- trainStep (wDemos w) (wOpts w) (wNetN w) (wOptN w) False
                      (l2, n2, o2) <- trainStep (wDemos w) (wOpts w) (wNetA w) (wOptA w) True
                      pure (w { wNetN = n1, wOptN = o1, wNetA = n2, wOptA = o2, wSteps = wSteps w + 1 }, a0 + l1, b0 + l2)) (w0, wAccN w0, wAccA w0) [1 .. stepsPerFrame `div` 2]
          w2 = w1 { wRng = g1, wAccN = a, wAccA = b }
      in if wSteps w2 `mod` stepsPerFrame /= 0 then w2 else
           let w3 = w2 { wLossN = wLossN w2 ++ [a / i2d stepsPerFrame], wLossA = wLossA w2 ++ [b / i2d stepsPerFrame], wAccN = 0, wAccA = 0 }
           in w3 { wNeedEval = wSteps w3 `mod` 300 == 0 || wSteps w3 >= trainSteps }

-- 画像を描く（1 画素 = px ピクセル）
drawImg :: Img -> Float -> Float -> Float -> Picture
drawImg im x y px = Pictures [ let v = f2 (clampv (im U.! k) 0 1) in Color (makeColor ((30 + 210 * v) / 255) ((44 + 190 * v) / 255) ((40 + 120 * v) / 255) 1) (rectTL (x + i2f (k `mod` img) * px) (y + i2f (k `div` img) * px) px px) | k <- [0 .. img * img - 1] ]

draw :: Env -> World -> Picture
draw env w = view env
  ( [ hudTitle env "Data augmentation: change the image and the answer together"
        ("1 shift " ++ onOff (oShift o) ++ "   2 rotate " ++ onOff (oRot o) ++ "   3 noise " ++ onOff (oNoise o) ++ "   Up/Down demos " ++ show (wNDemo w)
         ++ "   R new seed   mouse look at an image   (training " ++ show (wSteps w) ++ " / " ++ show trainSteps ++ ")") ]
  -- ---- 2 つの誤差マップ
  ++ [ Pictures
         [ note name (mxk k) (my - 10) (if k == 1 then pink else sky) 15
         , Pictures [ let e = f2 (clampv (at' err n 0 / 3) 0 1) in Color (makeColor ((90 + 160 * e) / 255) ((200 - 140 * e) / 255) ((110 - 50 * e) / 255) 1) (rectTL (mxk k + i2f (n `mod` 16) * c) (my + i2f (n `div` 16) * c) (c - 1) (c - 1)) | n <- [0 .. 255] ]
         , Color (col ink) (Pictures [ ringAt (mxk k + f2 ((dCx d - 1.5) / i2d (img - 4)) * 15 * c + c / 2) (my + f2 ((dCy d - 1.5) / i2d (img - 4)) * 15 * c + c / 2) 12 2 | d <- wDemos w ])
         , note ("mean error " ++ fmtN (meanOf err) 2 ++ " pixels") (mxk k) (my + m + 22) (if k == 1 then pink else sky) 15 ]
     | (k, err, name) <- [(0 :: Int, wErrN w, "no augmentation"), (1, wErrA w, "with augmentation")] ]
  ++ [ note ("Color = hand error for an object placed there (green = small, red = large)   circles = " ++ show (wNDemo w) ++ " demo places") 30 (my + m + 48) ink 14
     -- ---- 右：画像と水増しの例
     , note "Camera image (at the mouse)" rx 110 ink 14
     , drawImg im rx 120 (px * 2)
     , Color (col sky) (ringAt (fst (pp oN)) (snd (pp oN)) 14 2.5), Color (col pink) (ringAt (fst (pp oA)) (snd (pp oA)) 14 2.5)
     , Color (col chalk) (ringAt (fst (pp (labelOf cx cy))) (snd (pp (labelOf cx cy))) 6 2.5)
     , note "yellow = answer   blue = no augmentation   pink = with" rx (120 + i2f img * px * 2 + 20) ink 14
     , note "One demo and 3 augmented copies (dot = answer position)" rx ey ink 14 ]
  ++ [ let x = rx + i2f (i `mod` 2) * (i2f img * px + 16)
           y = ey + 12 + i2f (i `div` 2) * (i2f img * px + 16)
       in Pictures [ drawImg eim x y px, Color (col chalk) (circleAt (x + (f2 (l0 * scl + cen) + 0.5) * px) (y + (f2 (l1 * scl + cen) + 0.5) * px) 5) ]
     | (i, (eim, (l0, l1))) <- zip [0 :: Int ..] examples ]
  -- ---- 学習曲線
  ++ [ plotAxes g "training" "training loss log10 (no augmentation soon goes near 0 = just memorized)" [] [-4, -2, 0]
     , drawCurve g (map log10s (wLossN w)) sky 2 0, drawCurve g (map log10s (wLossA w)) pink 2 0
     , drawSelfTest env (wTest w) ] )
  where
    o = wOpts w
    onOff b = if b then "ON" else "OFF"
    m = min ((envW env * 0.62 - 90) / 2) (envH env - 300)
    mxk k = if k == 0 then 30 else 30 + m + 40
    my = 120
    c = m / 16
    (mpx, mpy) = mouseP env
    hovOf k = if mpx > mxk k && mpx < mxk k + m && mpy > my && mpy < my + m then Just (floor ((mpy - my) / c) * 16 + floor ((mpx - mxk k) / c) :: Int) else Nothing
    hov = case (hovOf 0, hovOf 1) of
            (_, Just h) -> h
            (Just h, _) -> h
            _ -> 15 * 16 + 15
    rx = mxk (1 :: Int) + m + 40
    px = max 5 (min 9 ((envW env - rx - 40) / i2f (img * 2 + 2)))
    hi = hov `mod` 16
    hj = hov `div` 16
    cx = 1.5 + (i2d hi / 15) * i2d (img - 4)
    cy = 1.5 + (i2d hj / 15) * i2d (img - 4)
    im = withSeed 99 (renderImg cx cy 0.05)
    oN = let v = netOut (wNetN w) im in (outAt v 0, outAt v 1)
    oA = let v = netOut (wNetA w) im in (outAt v 0, outAt v 1)
    pp (l0, l1) = (rx + (f2 (l0 * scl + cen) + 0.5) * px * 2, 120 + (f2 (l1 * scl + cen) + 0.5) * px * 2)
    ey = 120 + i2f img * px * 2 + 50
    d0 = headOr (Demo (U.replicate (img * img) 0) (0, 0) 0 0) (wDemos w)
    examples = (dImg d0, dLab d0) : withSeed (7413 + envFrame env `div` 90) (replicateR 3 (augment d0 o))
    g = G 60 (my + m + 90) (mxk (1 :: Int) + m - 60) (max 60 (envH env - (my + m + 90) - 60)) 0 (i2d trainSteps / i2d stepsPerFrame) (-4) 0

event :: Env -> Event -> World -> IO World
event _ ev w = case ev of
  EventKey (SpecialKey KeyUp) Down _ _ | wNDemo w < 20 -> pure (rebuild w { wNDemo = wNDemo w + 1 })
  EventKey (SpecialKey KeyDown) Down _ _ | wNDemo w > 1 -> pure (rebuild w { wNDemo = wNDemo w - 1 })
  EventKey (Char c) Down _ _
    | c == '1' -> pure (rebuild w { wOpts = o { oShift = not (oShift o) } })
    | c == '2' -> pure (rebuild w { wOpts = o { oRot = not (oRot o) } })
    | c == '3' -> pure (rebuild w { wOpts = o { oNoise = not (oNoise o) } })
    | c == 'r' || c == 'R' -> pure (rebuild w { wSeedNo = wSeedNo w + 1 })
  _ -> pure w
  where o = wOpts w

-- ---------- やってみよう ----------
-- 1. 1 2 3 で水増しを 1 つずつ切って、どれがいちばん効くか見よう（右下に置いたときは？）
-- 2. お手本を 20 回にしても、左上だけなら水増しなしは右下を当てられる？
-- 3. augment で画像だけずらして正解をずらさないと（まちがった水増し）、どうなる？
-- 4. 本物のロボットでは、色や明るさを変える水増しもよく使う。どんな変え方なら正解は変わらない？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest = withSeed 7411 $ do
  let a = render0 4.2 5.3
      b = render0 5.2 5.3
      s = shiftImg a 1 0
      worst = foldl' max 0 [ abs (s U.! (y * img + x) - b U.! (y * img + x)) | y <- [0 .. img - 1], x <- [1 .. img - 1] ]
      r = render0 3.4 7.1
      rr = iterate rotImg r !! 4
      r1 = rotImg r
      (la0, la1) = labelOf 3.4 7.1
      (lb0, lb1) = (negate la1, la0)
      ref = render0 (lb0 * scl + cen) (lb1 * scl + cen)
      w2 = foldl' max 0 (zipWith (\p q -> abs (p - q)) (U.toList r1) (U.toList ref))
      d = Demo (render0 3 3.5) (labelOf 3 3.5) 3 3.5
  okAug <- foldlR (\ok _ -> do
                     (eim, (e0, e1)) <- augment d (Opts True True False)
                     let ref2 = render0 (e0 * scl + cen) (e1 * scl + cen)
                     pure (ok && and (zipWith (\p q -> abs (p - q) <= 1e-3) (U.toList eim) (U.toList ref2)))) True [1 .. 60 :: Int]
  (e3im, e3lab) <- augment d (Opts False False True)
  pairs <- replicateR 8 $ do
    u <- rnd
    v <- rnd
    let cx = 2 + u * 7
        cy = 2 + v * 7
    im <- renderImg cx cy 0.05
    pure (im, vP (labelOf cx cy))
  let xs = Seq.fromList (map fst pairs)
      ys = Seq.fromList (map snd pairs)
  nt <- makeNet [img * img, 6, 2]
  let idx = [0, 1, 2, 3]
      (_, gr) = mseLossGrad nt xs ys idx Nothing
  err <- gradCheck nt (\n -> mseLoss n xs ys idx Nothing) gr 6
  let l0 = datasetLoss nt xs ys Nothing
  (nt2, _) <- foldlR (\(p, q) _ -> do { (_, p', q') <- fitStep p q xs ys 8 0.003 Nothing; pure (p', q') }) (nt, makeAdam nt) [1 .. 100 :: Int]
  let l1 = datasetLoss nt2 xs ys Nothing
  pure
    [ ("画像を 1 画素ずらす = 物を 1 画素ずらして撮った画像（差 " ++ toExpN 1 worst ++ "）", worst < 1e-12)
    , ("90° 回すのを 4 回 = もとの画像", rr == r)
    , ("回した画像 = 回した正解の位置に物を置いて撮った画像（差 " ++ toExpN 1 w2 ++ "）", w2 < 1e-12)
    , ("水増し（ずらす + 回す）60 回：変えた画像 = 変えた正解の位置に置いて撮った画像（ラベルがずれない）", okAug)
    , ("ノイズだけの水増しは正解を変えない", e3lab == dLab d && or (zipWith (/=) (U.toList e3im) (U.toList (dImg d))))
    , ("画像 → 行動のネットの勾配 = 差分の勾配（相対誤差 " ++ toExpN 1 err ++ "）", err < 1e-4)
    , ("損失が下がる（" ++ toExpN 1 l0 ++ " → " ++ toExpN 1 l1 ++ "）", l1 < l0) ]

-- ==================================================
-- ここから下は「模倣学習の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（黒板とチョーク：黄 = お手本（専門家）、桃 = まねした方策（学習したロボット））
type RGB = (Float, Float, Float)

bgc, ink, chalk, pink, sky, leaf, orng, lilac, dimc, panelc, linec, redc :: RGB
bgc = (24, 36, 31)                            -- 背景（深い緑の黒板）
ink = (238, 238, 228)                         -- 文字（チョークの白）
chalk = (246, 220, 110)                       -- 黄 = お手本（専門家）
pink = (242, 140, 168)                        -- 桃 = まねした方策
sky = (128, 196, 232)
leaf = (150, 214, 134)
orng = (240, 168, 96)
lilac = (184, 164, 236)
dimc = (150, 166, 158)
panelc = (34, 50, 44)
linec = (72, 94, 84)
redc = (255, 90, 90)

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

-- 角度を −π〜π に（p5.js 版の wrapAng と同じく、2π を引く・足すをくり返す）
wrapAng :: Double -> Double
wrapAng a0
  | not (isFin a0) = a0
  | otherwise = up (down a0)
  where
    down a = if a > pi then down (a - 2 * pi) else a
    up a = if a < -pi then up (a + 2 * pi) else a

-- 平均（空なら 0）
meanOf :: [Double] -> Double
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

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

-- ---- 小さなニューラルネット（全結合、隠れ層は tanh、出力はそのまま）。誤差逆伝播は手書き、最適化は Adam
-- Net { nSizes = [入力, 隠れ, …, 出力], nL = 層のリスト }。層の重み lW の o * 入力 + i 番目 = 入力 i → 出力 o
data Layer = Layer { lW :: !(U.Vector Double), lB :: !(U.Vector Double), lIn :: !Int, lOut :: !Int }

data Net = Net { nSizes :: [Int], nL :: [Layer] }

type Grads = [(U.Vector Double, U.Vector Double)]   -- 層ごとの (∂損失/∂W, ∂損失/∂b)

type DS = Seq.Seq (U.Vector Double)                  -- データ（観測や行動の列）

data Adam = Adam { adT :: !Int, adM :: Grads, adV :: Grads }

-- 重みは種つきの乱数で（√(1/入力の数) 倍の正規分布）、バイアスは 0
makeNet :: [Int] -> R Net
makeNet sizes = do
  ls <- mapM (\(nin, nout) -> do
                let sc = sqrt (1 / i2d nin)
                ws <- replicateR (nin * nout) randn
                pure (Layer (U.fromList (map (* sc) ws)) (U.replicate nout 0) nin nout)) (zip sizes (drop 1 sizes))
  pure (forceNet (Net sizes ls))

-- 各層の出力を全部返す（hs !! 0 = 入力、最後 = 出力。逆伝播で使う）
netForward :: Net -> U.Vector Double -> [U.Vector Double]
netForward net x = go x (nL net)
  where
    go h [] = [h]
    go h (l : rest) = let o = layerOut (null rest) l h in o `seq` (h : go o rest)

-- 1 つの層：out_o = b_o + Σ_i W(o·入力 + i) h_i（最後の層以外は tanh）
layerOut :: Bool -> Layer -> U.Vector Double -> U.Vector Double
layerOut lastL (Layer w b nin nout) h = U.generate nout (\o -> let s = dotRow w h (o * nin) nin (U.unsafeIndex b o) in if lastL then s else tanh s)

-- Σ_i w(r + i) h_i を acc に左から順に足す（4 つずつまとめて回すと速い。足す順番は同じ）
dotRow :: U.Vector Double -> U.Vector Double -> Int -> Int -> Double -> Double
dotRow w h !r !nin0 = go 0
  where
    nin = min nin0 (U.length h)
    ix = U.unsafeIndex
    go !i !acc
      | i + 4 <= nin = go (i + 4) (acc + ix w (r + i) * ix h i + ix w (r + i + 1) * ix h (i + 1) + ix w (r + i + 2) * ix h (i + 2) + ix w (r + i + 3) * ix h (i + 3))
      | i < nin = go (i + 1) (acc + ix w (r + i) * ix h i)
      | otherwise = acc

netOut :: Net -> U.Vector Double -> U.Vector Double
netOut net x = lastOr U.empty (netForward net x)

-- 出力の k 番目（なければ 0）
outAt :: U.Vector Double -> Int -> Double
outAt v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

zeroGrads :: Net -> Grads
zeroGrads net = [ (U.replicate (U.length (lW l)) 0, U.replicate (lOut l) 0) | l <- nL net ]

-- ★ 逆伝播：例ごとの (各層の出力 hs, ∂損失/∂出力) を受け取り、層を逆にたどって ∂損失/∂W, ∂損失/∂b を足していく
--   （JavaScript 版と同じ順番で足す。tanh の微分 = 1 − tanh²）
accumGrads :: Net -> [([U.Vector Double], U.Vector Double)] -> Grads
accumGrads net samples = runST $ do
  gws <- mapM (\l -> UM.replicate (U.length (lW l)) 0) (nL net)
  gbs <- mapM (\l -> UM.replicate (lOut l) 0) (nL net)
  let layers = reverse (zip3 [0 :: Int ..] (nL net) (zip gws gbs))
  forM_ samples $ \(hs, gOut) -> do
    let back g (k, l, (gw, gb)) = do
          let h = at' hs k U.empty
          addOuter gw gb g h (lIn l) (lOut l)
          pure (U.generate (lIn l) (\i -> let s = colDot (lW l) g i (lIn l) (lOut l)
                                              hi = outAt h i
                                          in if k > 0 then s * (1 - hi * hi) else s))
        loop _ [] = pure ()
        loop g (ly : rest) = do { g' <- back g ly; g' `seq` loop g' rest }
    loop gOut layers
  gw' <- mapM U.freeze gws
  gb' <- mapM U.freeze gbs
  pure (zip gw' gb')

-- gb_o += g_o、gW(o·入力 + i) += g_o h_i
addOuter :: UM.MVector s Double -> UM.MVector s Double -> U.Vector Double -> U.Vector Double -> Int -> Int -> ST s ()
addOuter gw gb d h !nin !nout = goO 0
  where
    ix = U.unsafeIndex
    goO !o = if o >= nout then pure () else do
      let go = ix d o
          r = o * nin
          add k = do { v <- UM.unsafeRead gw (r + k); UM.unsafeWrite gw (r + k) (v + go * ix h k) }
          goI !i
            | i + 4 <= nin = do { add i; add (i + 1); add (i + 2); add (i + 3); goI (i + 4) }
            | i < nin = add i >> goI (i + 1)
            | otherwise = pure ()
      UM.unsafeModify gb (+ go) o
      goI 0
      goO (o + 1)

-- Σ_o g_o W(o·入力 + i)（o の順に足す）
colDot :: U.Vector Double -> U.Vector Double -> Int -> Int -> Int -> Double
colDot w d !i !nin !nout = go 0 0
  where
    ix = U.unsafeIndex
    go !o !acc
      | o + 4 <= nout = go (o + 4) (acc + ix d o * ix w (o * nin + i) + ix d (o + 1) * ix w ((o + 1) * nin + i)
                                        + ix d (o + 2) * ix w ((o + 2) * nin + i) + ix d (o + 3) * ix w ((o + 3) * nin + i))
      | o < nout = go (o + 1) (acc + ix d o * ix w (o * nin + i))
      | otherwise = acc

-- ★ 回帰の損失：0.5 × Σ(出力 − 正解)² の重みつき平均と勾配。idx = 使う例の番号、wt = 例ごとの重み（Nothing なら 1）
mseLossGrad :: Net -> DS -> DS -> [Int] -> Maybe (Seq.Seq Double) -> (Double, Grads)
mseLossGrad net xs ys idx wt =
  let wOf n = maybe 1 (`Seq.index` n) wt
      wsum = foldl' (\s n -> s + wOf n) 0 idx
      one (!loss, acc) n =
        let w = wOf n / wsum
            hs = netForward net (Seq.index xs n)
            out = lastOr U.empty hs
            es = U.zipWith (-) out (Seq.index ys n)
            loss' = U.foldl' (\s e -> s + 0.5 * w * e * e) loss es
        in (loss', (hs, U.map (\e -> w * e) es) : acc)
      (lossT, smp) = foldl' one (0, []) idx
  in if not (wsum > 0) then (0, zeroGrads net) else (lossT, accumGrads net (reverse smp))

-- 損失だけ（勾配は作らない。足す順番は mseLossGrad と同じ）
mseLoss :: Net -> DS -> DS -> [Int] -> Maybe (Seq.Seq Double) -> Double
mseLoss net xs ys idx wt =
  let wOf n = maybe 1 (`Seq.index` n) wt
      wsum = foldl' (\s n -> s + wOf n) 0 idx
      one !loss n = let w = wOf n / wsum
                    in U.foldl' (\s e -> s + 0.5 * w * e * e) loss (U.zipWith (-) (netOut net (Seq.index xs n)) (Seq.index ys n))
  in if not (wsum > 0) then 0 else foldl' one 0 idx

makeAdam :: Net -> Adam
makeAdam net = Adam 0 (zeroGrads net) (zeroGrads net)

-- Adam：勾配の平均 m と 2 乗の平均 v で 1 歩ずつ大きさをそろえる（勾配は ±1000 で切る）
adamStep :: Net -> Adam -> Grads -> Double -> (Net, Adam)
adamStep net (Adam t0 ms vs) gs lr =
  let t = t0 + 1
      b1 = 0.9
      b2 = 0.999
      c1 = 1 - b1 ** i2d t
      c2 = 1 - b2 ** i2d t
      upd p g m v =
        let gj = U.map (\x -> clampv x (-1e3) 1e3) g
            m' = U.zipWith (\mk gk -> b1 * mk + (1 - b1) * gk) m gj
            v' = U.zipWith (\vk gk -> b2 * vk + (1 - b2) * gk * gk) v gj
            p' = U.zipWith3 (\pk mk vk -> pk - (lr * (mk / c1)) / (sqrt (vk / c2) + 1e-8)) p m' v'
        in (p', m', v')
      res = [ (upd (lW l) gw mw vw, upd (lB l) gb mb vb) | (l, (gw, gb), (mw, mb), (vw, vb)) <- zip4' (nL net) gs ms vs ]
      ls' = [ l { lW = pw, lB = pb } | (l, ((pw, _, _), (pb, _, _))) <- zip (nL net) res ]
      ms' = [ (a, b) | ((_, a, _), (_, b, _)) <- res ]
      vs' = [ (a, b) | ((_, _, a), (_, _, b)) <- res ]
  in (forceNet net { nL = ls' }, forceAdam (Adam t ms' vs'))

forceNet :: Net -> Net
forceNet n = foldr (\l u -> lW l `seq` lB l `seq` u) () (nL n) `seq` n

forceAdam :: Adam -> Adam
forceAdam o = foldr (\(a, b) u -> a `seq` b `seq` u) () (adM o ++ adV o) `seq` o

-- ミニバッチの番号（0〜n−1 から bs 個、重なってもよい）
pickBatch :: Int -> Int -> R [Int]
pickBatch n bs = replicateR bs (fmap (\u -> floorI (u * i2d n)) rnd)

-- ミニバッチ 1 回ぶん学習して、(そのバッチの損失, 新しいネット, 新しい Adam)。データが空なら何もしない
fitStep :: Net -> Adam -> DS -> DS -> Int -> Double -> Maybe (Seq.Seq Double) -> R (Double, Net, Adam)
fitStep net opt xs ys bs lr wt
  | Seq.null xs = pure (0, net, opt)
  | otherwise = do
      idx <- pickBatch (Seq.length xs) bs
      let (loss, g) = mseLossGrad net xs ys idx wt
          (net', opt') = adamStep net opt g lr
      loss `seq` pure (loss, net', opt')

-- データ全部での損失
datasetLoss :: Net -> DS -> DS -> Maybe (Seq.Seq Double) -> Double
datasetLoss net xs ys wt = mseLoss net xs ys [0 .. Seq.length xs - 1] wt

-- ★ 勾配チェック：手で書いた勾配と、パラメータを ±h だけ動かした差分 (L(θ+h) − L(θ−h)) / 2h をくらべる（相対誤差の最大）
gradCheck :: Net -> (Net -> Double) -> Grads -> Int -> R Double
gradCheck net lossOnly gs count = foldlR one 0 [ (k, isB) | k <- [0 .. length (nL net) - 1], isB <- [False, True] ]
  where
    hh = 1e-5
    one worst (k, isB) = do
      let l = at' (nL net) k (Layer U.empty U.empty 0 0)
          p = if isB then lB l else lW l
          g = (if isB then snd else fst) (at' gs k (U.empty, U.empty))
          len = U.length p
      foldlR (\wst _ -> do
                u <- rnd
                let j = floorI (u * i2d len)
                    old = p U.! j
                    withV v = let p' = p U.// [(j, v)]
                              in net { nL = setAt k (if isB then l { lB = p' } else l { lW = p' }) (nL net) }
                    lp = lossOnly (withV (old + hh))
                    lm = lossOnly (withV (old - hh))
                    num = (lp - lm) / (2 * hh)
                    gj = outAt g j
                    err = abs (num - gj) / maxN 1e-6 (abs num + abs gj)
                pure (maxN wst err)) worst [1 .. min count len]

-- 観測などを 1 つの配列に
vec :: [Double] -> U.Vector Double
vec = U.fromList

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

-- 点を間引く（最後の点は残す）
thin :: Int -> [a] -> [a]
thin mx ps =
  let n = length ps
      st = max 1 ((n + mx - 1) `div` mx)
  in if st == 1 then ps else [ q | (i, q) <- zip [0 :: Int ..] ps, i `mod` st == 0 || i == n - 1 ]

-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> thickPath w pts
  _ -> Blank

-- arr !! i を x = i + xOff に。長いときは間引いて 600 点まで
drawCurve :: G -> [Double] -> RGB -> Float -> Double -> Picture
drawCurve g arr c = drawCurveC g arr (col c)

drawCurveC :: G -> [Double] -> Color -> Float -> Double -> Picture
drawCurveC g arr c sw xOff = drawCurveXs g arr c sw (\i -> i2d i + xOff)

-- arr !! i を x = xOf i に
drawCurveXs :: G -> [Double] -> Color -> Float -> (Int -> Double) -> Picture
drawCurveXs g arr c sw xOf =
  let n = length arr
      stride = max 1 ((n + 599) `div` 600)
      pts = [ (gX g (xOf i), gY g v) | (i, v) <- zip [0 ..] arr, i `mod` stride == 0, isFin v ]
  in Color c (if sw <= 1 then (case pts of { (_ : _ : _) -> Line pts; _ -> Blank }) else polyline sw pts)   -- 太さ 1 以下は細い線 1 本で

-- 凡例：items = [(色, 名前)]
legend :: Float -> Float -> [(RGB, String)] -> Picture
legend x y items = Pictures [ Pictures [ Color (col c) (rectTL x (yy - 5) 16 10), sayLM s (x + 22) yy 14 (col ink) ] | (k, (c, s)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]

log10s :: Double -> Double
log10s v = logBase 10 (max 1e-9 v)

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
          'ω' -> "w"; 'τ' -> "tau"; 'Δ' -> "d"; '°' -> " deg"; '²' -> "^2"; '³' -> "^3"; 'μ' -> "mu"; '±' -> "+-"
          'σ' -> "s"; 'φ' -> "phi"; 'ψ' -> "psi"; 'ε' -> "eps"; 'γ' -> "gamma"; 'λ' -> "lambda"; 'ᵀ' -> "^T"; '√' -> "sqrt"; '≠' -> "!="; '⁴' -> "^4"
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
frameTL wt x y w h = thickPath wt [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y - wt / 2)]

hyp :: Float -> Float -> Float
hyp a b = sqrt (a * a + b * b)

-- 太さ wt の線分
lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture
lineW = thickLine

-- 線分を長方形 (bx, by, bw, bh) の中だけに切る（はみ出す部分を描かない。リャン-バースキー法）
clipSeg :: (Float, Float, Float, Float) -> (Float, Float) -> (Float, Float) -> Maybe ((Float, Float), (Float, Float))
clipSeg (bx, by, bw, bh) (x1, y1) (x2, y2) =
  let dx = x2 - x1
      dy = y2 - y1
      edges = [(-dx, x1 - bx), (dx, bx + bw - x1), (-dy, y1 - by), (dy, by + bh - y1)]
      step Nothing _ = Nothing
      step (Just (t0, t1)) (p, q)
        | p == 0 = if q < 0 then Nothing else Just (t0, t1)
        | p < 0 = let r = q / p in if r > t1 then Nothing else Just (max t0 r, t1)
        | otherwise = let r = q / p in if r < t0 then Nothing else Just (t0, min t1 r)
  in case foldl' step (Just (0, 1)) edges of
       Just (t0, t1) | not (isNaN x1 || isNaN y1 || isNaN x2 || isNaN y2) -> Just ((x1 + t0 * dx, y1 + t0 * dy), (x1 + t1 * dx, y1 + t1 * dy))
       _ -> Nothing

-- 長方形の中だけに描く線分（太さ wt）
lineIn :: (Float, Float, Float, Float) -> Float -> (Float, Float) -> (Float, Float) -> Picture
lineIn box wt a b = maybe Blank (uncurry (lineW wt)) (clipSeg box a b)

-- 点 (x, y) が長方形 (bx, by, bw, bh) の中か（左上を含み、右下を含まない）
inBox :: (Float, Float) -> (Float, Float, Float, Float) -> Bool
inBox (mx, my) (bx, by, bw, bh) = mx >= bx && mx < bx + bw && my >= by && my < by + bh

-- パネル（p5.js 版の角の丸い長方形）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Color (col panelc) (rectTL x y w h)

-- 左上の見出しと操作の説明（説明は幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (say t 30 38 22 (col ink) : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])

-- p5.js の rotate(a)（y が下向きの画面で、時計回りに a ラジアン）
rotP5 :: Float -> Picture -> Picture
rotP5 a = Rotate (negate (a * 180 / pi))

-- 点線の折れ線（太さ wt、線 on、すき間 off ピクセル）
dashPath :: Float -> Float -> Float -> [(Float, Float)] -> Picture
dashPath wt on off pts = Pictures (go 0 (zip pts (drop 1 pts)))
  where
    per = on + off
    go _ [] = []
    go ph (((x1, y1), (x2, y2)) : rest) =
      let l = hyp (x2 - x1) (y2 - y1)
          pieces = [ lineW wt (lerpP a) (lerpP b)
                   | k <- [0 .. ceiling ((l + ph) / per) :: Int]
                   , let s0 = i2f k * per - ph
                   , let a = max 0 s0
                   , let b = min l (s0 + on)
                   , b > a ]
          lerpP s = if l <= 0 then (x1, y1) else (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)
          ph' = let q = ph + l in q - per * i2f (floor (q / per) :: Int)
      in pieces ++ go ph' rest

-- 中心 (x, y)、幅 w、高さ h のだ円の枠（太さ wt）
ellipseRing :: Float -> Float -> Float -> Float -> Float -> Picture
ellipseRing x y w h wt = thickPath wt [ (x + w / 2 * cos t, y + h / 2 * sin t) | k <- [0 .. 48 :: Int], let t = i2f k / 48 * 2 * pi ]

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
drawSelfTest env rs = drawSelfTestAt (envW env - 200) (envH env - 14) rs

drawSelfTestAt :: Float -> Float -> [(String, Bool)] -> Picture
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col leaf else col redc)
