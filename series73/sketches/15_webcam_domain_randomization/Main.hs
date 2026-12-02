-- ============================================
-- 73-15 見た目のランダム化 📷 ─ カメラ画像の明るさ・コントラスト・色かぶり・ノイズ・ぼかしをランダムに変えた画像を並べ、どれでも「赤い物の位置」を見つける
--   検出器はとても単純：「r > Tr かつ r − max(g, b) > Td」の画素の重心。しきい値 (Tr, Td) を、合成画像の訓練セットで総当たりして決める（同点なら厳しい方）
--   きれいな画像だけで決めたしきい値と、ランダム化した画像で決めたしきい値を、ランダム化したテスト画像でくらべる（見た目のドメインランダム化）
--   カメラが使えないときは合成画像で動く
-- 操作：スペース 別のランダム化 / C カメラ ⇔ 合成画像 / ↑↓ ランダム化の強さ / T しきい値を決め直す / S 保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM, forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.|.), (.&.))
import Data.List (foldl', sortBy)
import qualified Data.Map.Strict as M
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import Control.Exception (evaluate)
import GHC.Clock (getMonotonicTime)
import qualified Data.ByteString as B
import Data.Word (Word8)
imgW, imgH, nTrain, nTest :: Int
imgW = 80                                     -- ★ 処理する画像の大きさ
imgH = 60
nTrain = 24                                   -- ★ 訓練の枚数
nTest = 24                                    -- ★ テストの枚数

trList, tdList :: [Int]
trList = [40, 60, 80, 100, 120, 140, 160, 180, 200, 220]   -- ★ しきい値の候補
tdList = [10, 20, 30, 40, 50, 60, 70, 80, 90, 100]

type Img = U.Vector Word8                     -- 80 × 60 × 3（RGB、左上から）

-- 画像と、赤い円の本当の中心
data Scene = Scene { scPx :: Img, scCx, scCy :: !Double }

-- ランダム化の中身：明るさ、コントラスト、色かぶり、ノイズ、ぼかし
data Aug = Aug { aBri, aCon :: !Double, aCast :: [Double], aNoise :: !Double, aBlur :: !Int }

-- しきい値の総当たり：訓練セット 2 つ（きれい・ランダム化）、テスト、作り終えた画像の数、いまの番号、点数、いちばん良い番号、テストでの当たり
data Tune = Tune { tuSets :: [[Scene]], tuTest :: [Scene], tuPrep :: !Int, tuK :: !Int, tuScores :: [U.Vector Double], tuBest :: [Int], tuDone :: !Bool, tuTestAcc :: [Double] }

data World = World
  { wCam      :: Maybe Camera
  , wUseCam   :: !Bool
  , wCamOk    :: !Bool
  , wStrength :: !Double
  , wSrc      :: Scene
  , wAugs     :: [Img]
  , wPics     :: [Picture]                    -- 画面に出す画像（もと + 9 枚）
  , wTune     :: Tune
  , wSynthT   :: !Int
  , wFrame    :: !Int
  , wRng      :: !Rng
  , wTest     :: [(String, Bool)] }

world0 :: World
world0 = let (t, g) = startTuning 1 in World Nothing False False 1 (Scene U.empty 0 0) [] [] t 0 0 g []

main :: IO ()
main = runSketch (sketch "73-15 Webcam domain randomization" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      cam <- startCamera imgW imgH            -- 左右反転した映像（p5.js の flipped: true）
      w <- newAugs world0 { wCam = Just cam, wTest = selfTest }
      t <- evaluate (forceTune (wTune w))
      _ <- evaluate (sum (map U.length (wAugs w)))
      pure w { wTune = t }
  , skStep  = \_ _ w -> step w
  , skDraw  = draw
  , skEvent = event }

-- Uint8ClampedArray に入れるときと同じ丸め（NaN → 0、0〜255 にはさむ、ちょうど半分は偶数へ）
u8c :: Double -> Word8
u8c v
  | isNaN v || v <= 0 = 0
  | v >= 255 = 255
  | otherwise = fromIntegral (round v :: Int)

-- ---- 合成画像：背景のグラデーション + 色の四角（ときどきオレンジ）+ 赤い円（答えの位置がわかる）
genScene :: R Scene
genScene = do
  c1 <- replicateR 3 ((* 200) <$> rnd)
  c2 <- replicateR 3 ((* 200) <$> rnd)
  let fixBg c = case c of                     -- 背景は赤すぎないように
        [r, g, b] -> [min r (max g b + 40), g, b]
        _ -> c
      [r1, g1, b1] = take 3 (fixBg c1 ++ repeat 0)
      [r2, g2, b2] = take 3 (fixBg c2 ++ repeat 0)
  rects <- replicateR 4 $ do
    orange <- (< 0.3) <$> rnd
    cl <- if orange then do { u <- rnd; pure (230, 145 + u * 40, 40) }
          else do { a <- rnd; b <- rnd; c <- rnd; let { g = 60 + b * 160; bl = 60 + c * 160 }; pure (min (60 + a * 140) (max g bl + 20), g, bl) }
    qx <- (* i2d imgW) <$> rnd
    qy <- (* i2d imgH) <$> rnd
    qw <- (\u -> 6 + u * 18) <$> rnd
    qh <- (\u -> 6 + u * 14) <$> rnd
    pure (qx, qy, qw, qh, cl)
  cx <- (\u -> 8 + u * i2d (imgW - 16)) <$> rnd
  cy <- (\u -> 8 + u * i2d (imgH - 16)) <$> rnd
  rr <- (\u -> 4 + u * 4) <$> rnd
  let rectV = V.fromList rects
      colAt p = let (y, x) = p `divMod` imgW
                    xd = i2d x
                    yd = i2d y
                    t = xd / i2d imgW
                    bg = (r1 * (1 - t) + r2 * t, g1 * (1 - t) + g2 * t, b1 * (1 - t) + b2 * t)
                    c0 = V.foldl' (\c (qx, qy, qw, qh, cl) -> if xd >= qx && xd < qx + qw && yd >= qy && yd < qy + qh then cl else c) bg rectV
                in if (xd + 0.5 - cx) ** 2 + (yd + 0.5 - cy) ** 2 < rr * rr then (215, 35, 45) else c0
      cols = U.generate (imgW * imgH) colAt :: U.Vector (Double, Double, Double)
      pix i = let (p, ch) = i `divMod` 3
                  (cr, cg, cb) = U.unsafeIndex cols p
              in u8c (if ch == 0 then cr else if ch == 1 then cg else cb)
  pure (Scene (U.generate (imgW * imgH * 3) pix) cx cy)

-- ★ ランダム化の中身（強さ s）
randomAugParams :: Double -> R Aug
randomAugParams s = do
  bri <- (\u -> 1 + (u * 2 - 1) * 0.5 * s) <$> rnd
  con <- (\u -> 1 + (u * 2 - 1) * 0.4 * s) <$> rnd
  cast <- replicateR 3 ((\u -> (u * 2 - 1) * 35 * s) <$> rnd)
  noise <- (\u -> u * 25 * s) <$> rnd
  blur <- (\u -> floorI (u * 3 * min 1 s)) <$> rnd
  pure (Aug bri con cast noise blur)

-- 明るさ・コントラスト・色かぶり → ノイズ → ぼかし
augment :: Img -> Aug -> R Img
augment px a = do
  let c0 = at' (aCast a) 0 0
      c1 = at' (aCast a) 1 0
      c2 = at' (aCast a) 2 0
      base i = (i2d (fromIntegral (px U.! i)) - 128) * aCon a + 128 * aBri a + (case i `mod` 3 of { 0 -> c0; 1 -> c1; _ -> c2 })
  out <- if aNoise a > 0
           then do Rng g0 <- getRng                         -- ノイズ：画素ごとに randn を 1 つ（randn = rnd 2 回ぶん列が進む）
                   let n = U.length px
                       nz i = fst (runWith (Rng (g0 + fromIntegral (2 * i) * 0x6d2b79f5)) randn)
                   putRng (Rng (g0 + fromIntegral (2 * n) * 0x6d2b79f5))
                   pure (U.generate n (\i -> u8c (base i + aNoise a * nz i)))
           else pure (U.generate (U.length px) (\i -> u8c (base i + 0)))
  pure (if aBlur a > 0 then boxBlur out (aBlur a) else out)

-- 箱ぼかし（はしは端の画素をくり返す）
boxBlur :: Img -> Int -> Img                  -- 横に足してから縦に足す（足すのは整数なので、まとめて足すのと同じ値）
boxBlur px r = runST $ do
  let total = U.length px
      n = i2d ((2 * r + 1) * (2 * r + 1))
      clampX v = max 0 (min (imgW - 1) v)
      clampY v = max 0 (min (imgH - 1) v)
  hs <- UM.replicate total (0 :: Int)
  out <- UM.replicate total (0 :: Word8)
  forLoop 0 imgH $ \y -> forLoop 0 imgW $ \x -> forLoop 0 3 $ \c -> do
    let go !dx !acc | dx > r = acc
                    | otherwise = go (dx + 1) (acc + fromIntegral (U.unsafeIndex px ((y * imgW + clampX (x + dx)) * 3 + c)))
    UM.unsafeWrite hs ((y * imgW + x) * 3 + c) (go (negate r) 0)
  forLoop 0 imgH $ \y -> forLoop 0 imgW $ \x -> forLoop 0 3 $ \c -> do
    let go !dy !acc | dy > r = pure acc
                    | otherwise = do { v <- UM.unsafeRead hs ((clampY (y + dy) * imgW + x) * 3 + c); go (dy + 1) (acc + v) }
    s <- go (negate r) (0 :: Int)
    UM.unsafeWrite out ((y * imgW + x) * 3 + c) (u8c (i2d (jsRound (i2d s / n))))
  U.unsafeFreeze out

forLoop :: Monad m => Int -> Int -> (Int -> m ()) -> m ()
forLoop !a !b f = if a >= b then pure () else f a >> forLoop (a + 1) b f
{-# INLINE forLoop #-}

-- ★ 検出器：赤い画素の重心。3 個未満なら「見つからない」
detect :: Img -> Int -> Int -> Maybe (Double, Double, Int)
detect px tr td = go 0 0 0 0
  where
    np = U.length px `div` 3
    go :: Int -> Int -> Int -> Int -> Maybe (Double, Double, Int)
    go !p !sx !sy !n
      | p >= np = if n >= 3 then Just (i2d sx / i2d n + 0.5, i2d sy / i2d n + 0.5, n) else Nothing
      | otherwise =
          let r = fromIntegral (U.unsafeIndex px (3 * p)) :: Int
              m = max (fromIntegral (U.unsafeIndex px (3 * p + 1))) (fromIntegral (U.unsafeIndex px (3 * p + 2))) :: Int
          in if r > tr && r - m > td then go (p + 1) (sx + p `mod` imgW) (sy + p `div` imgW) (n + 1) else go (p + 1) sx sy n

accuracy :: [Scene] -> Int -> Int -> Double
accuracy set tr td = i2d (length [ () | s <- set, Just (dx, dy, _) <- [detect (scPx s) tr td], hypot (dx - scCx s) (dy - scCy s) < 4 ]) / i2d (max 1 (length set))

makeSet :: Int -> Bool -> Double -> R [Scene]
makeSet n aug s = replicateR n $ do
  sc <- genScene
  if aug then do { a <- randomAugParams s; p <- augment (scPx sc) a; pure sc { scPx = p } } else pure sc

startTuning :: Double -> (Tune, Rng)        -- 列も返す（p5.js 版と同じく、このあとの乱数はこの続きから）
startTuning strength = runWith (rngOf 73) $ do
  base <- replicateR nTrain genScene
  dr <- mapM (\b -> do { a <- randomAugParams strength; p <- augment (scPx b) a; pure b { scPx = p } }) base
  test <- makeSet nTest True strength
  pure (Tune [base, dr] test 0 0 [U.replicate 100 0, U.replicate 100 0] [0, 0] False [])

allImgs :: Tune -> [Img]
allImgs t = map scPx (concat (tuSets t) ++ tuTest t)

forceTune :: Tune -> Tune                     -- 画像を全部作っておく
forceTune t = let n = sum (map U.length (allImgs t)) in n `seq` t { tuPrep = length (allImgs t) }

-- 画像を 1 枚ずつ作る（1 コマに budget ミリ秒まで。p5.js 版は一度に作るが、ここでは画面が止まらないように分ける）
prepWork :: Double -> Tune -> IO Tune
prepWork budget t0 = do
  start <- getMonotonicTime
  let imgs = allImgs t0
      go t = do
        now <- getMonotonicTime
        if tuPrep t >= length imgs || (now - start) * 1000 >= budget then pure t
          else do _ <- evaluate (U.length (at' imgs (tuPrep t) U.empty))
                  go t { tuPrep = tuPrep t + 1 }
  go t0

-- 1 コマに n 組のしきい値をためす
tuneWork :: Int -> Tune -> Tune
tuneWork n t0 = foldl' (\t _ -> if tuDone t || tuPrep t < length (allImgs t) then t else one t) t0 [1 .. n]
  where
    one t =
      let k = tuK t
          tr = at' trList (k `div` 10) 0
          td = at' tdList (k `mod` 10) 0
          upd s (sc, b) = let v = accuracy (at' (tuSets t) s []) tr td
                              sc' = sc U.// [(k, v)]
                          in (sc', if v >= sc' U.! b then k else b)           -- 同点なら厳しい（大きい）しきい値
          res = zipWith upd [0, 1] (zip (tuScores t) (tuBest t))
          t' = t { tuScores = map fst res, tuBest = map snd res }
          fin = if k == 99 then t' { tuDone = True, tuTestAcc = [ accuracy (tuTest t') (at' trList (b `div` 10) 0) (at' tdList (b `mod` 10) 0) | b <- tuBest t' ] } else t'
      in sum (tuBest fin) `seq` sum (tuTestAcc fin) `seq` fin { tuK = k + 1 }   -- 毎コマ計算しきる

thOf :: Tune -> Int -> (Int, Int)
thOf t s = let b = at' (tuBest t) s 0 in (at' trList (b `div` 10) 0, at' tdList (b `mod` 10) 0)

-- カメラ画像（80 × 60 で受け取る）→ 画像
grabCamera :: World -> IO (Maybe Scene)
grabCamera w = case wCam w of
  Just cam -> do
    live <- camLive cam
    if not live then pure Nothing else do
      f <- cameraFrame cam
      pure (if B.length f < imgW * imgH * 3 then Nothing else Just (Scene (U.generate (imgW * imgH * 3) (B.index f)) (0 / 0) (0 / 0)))
  Nothing -> pure Nothing

newAugs :: World -> IO World
newAugs w0 = do
  camSrc <- if wUseCam w0 then grabCamera w0 else pure Nothing
  let (src, w1) = case camSrc of
        Just s | wUseCam w0 -> (s, w0)
        _ -> let (s, g) = runWith (rngOf (1000 + wSynthT w0)) genScene in (s, w0 { wRng = g, wSynthT = wSynthT w0 + 1 })
      (augs, g2) = runWith (wRng w1) (replicateR 9 (randomAugParams (wStrength w1) >>= augment (scPx src)))
  pure w1 { wSrc = src, wAugs = augs, wRng = g2, wCamOk = maybe False (const True) camSrc, wPics = map toPic (scPx src : augs) }

toPic :: Img -> Picture                       -- 左上 (0, 0)、1 画素 = 1 の画像（view の中で使う）
toPic px = Translate (i2f imgW / 2) (i2f imgH / 2) (Scale 1 (-1) (pixelImage imgW imgH 1 (\x y -> let i = (y * imgW + x) * 3 in (px U.! i, px U.! (i + 1), px U.! (i + 2)))))

step :: World -> IO World
step w0 = do
  tp <- prepWork 7 (wTune w0)
  let w = w0 { wTune = tuneWork 4 tp, wFrame = wFrame w0 + 1 }
  if wUseCam w && wFrame w `mod` 20 == 0 then newAugs w else pure w

draw :: Env -> World -> Picture
draw env w = view env
  ([ blueprint env
   , hudTitle env "Visual randomization: find the red object under any color, brightness, noise or blur"
       "Space another randomization   C camera / synthetic image   Up/Down randomization strength   T re-tune thresholds   S save"
   -- ---- 左：もとの画像
   , Translate 30 110 (Scale 4 4 (at' (wPics w) 0 Blank))
   , markDet (scPx (wSrc w)) tg 30 110 4 mint
   , markDet (scPx (wSrc w)) tc 30 110 4 coral
   , note (if wUseCam w then "Camera (C: synthetic image)" else "Synthetic image (C: camera)") 30 372 ink 14
   , if not (wUseCam w) || not (wCamOk w) then note (if wUseCam w then "No camera, so a synthetic image" else "Find the red circle") 30 394 dimc 14 else Blank ]
   -- ---- 中央：ランダム化した 9 枚
   ++ [ let x = gx0 + i2f (k `mod` 3) * (iw + 8)
            y = gy0 + i2f (k `div` 3) * (ih + 8)
            px = at' (wAugs w) k U.empty
        in Pictures [ Translate x y (Scale (iw / i2f imgW) (ih / i2f imgH) (at' (wPics w) (k + 1) Blank))
                    , markDet px tg x y (iw / i2f imgW) mint
                    , markDet px tc x y (iw / i2f imgW) coral ]
      | k <- [0 .. min 9 (length (wAugs w)) - 1] ]
   ++
   [ note "Green = thresholds tuned on randomized images, red = tuned on clean images only" gx0 (gy0 + 3 * (ih + 8) + 16) dimc 14
   -- ---- 右のパネル
   , panelBox rx 100 340 330
   , note ("Randomization strength " ++ fmtN (wStrength w) 1 ++ " (Up/Down)") (rx + 16) 128 ink 15
   , note (if tuDone tu then "Threshold grid of 100 pairs: done" else if tuPrep tu < length (allImgs tu) then "Making images... " ++ show (tuPrep tu) ++ " / " ++ show (length (allImgs tu)) else "Trying thresholds... " ++ show (tuK tu) ++ " / 100") (rx + 16) 154 (if tuDone tu then dimc else yel) 14
   , note "Tuned on clean images only" (rx + 16) 188 coral 14
   , note (resLine 0 tc) (rx + 16) 210 coral 14
   , note "Tuned on randomized images" (rx + 16) 244 mint 14
   , note (resLine 1 tg) (rx + 16) 266 mint 14
   , note ("Test = " ++ show nTest ++ " new randomized images") (rx + 16) 298 dimc 14
   , note "Hit = centroid within 4 px of the true center" (rx + 16) 318 dimc 14
   , note "Robot eyes face changing light and" (rx + 16) 352 dimc 14
   , note "cameras. Randomized sim images make" (rx + 16) 372 dimc 14
   , note "detectors robust to real cameras" (rx + 16) 392 dimc 14
   , drawSelfTest env (wTest w) ])
  where
    tu = wTune w
    tg = thOf tu 1
    tc = thOf tu 0
    gx0 = 380
    gy0 = 110
    iw = min 170 ((envW env - 760) / 3)
    ih = (iw * 3) / 4
    rx = envW env - 360
    resLine s (a, b) = "Tr " ++ show a ++ ", Td " ++ show b ++ "   train " ++ fmtN (at' (tuScores tu) s U.empty `idx` at' (tuBest tu) s 0 * 100) 0 ++ "%"
                       ++ (if tuDone tu then "   test " ++ fmtN (at' (tuTestAcc tu) s 0 * 100) 0 ++ "%" else "")
    idx v i = if i < U.length v then v U.! i else 0

markDet :: Img -> (Int, Int) -> Float -> Float -> Float -> RGB -> Picture
markDet px (tr, td) x y s c = case detect px tr td of
  Just (dx, dy, _) -> let cx = x + f2 dx * s
                          cy = y + f2 dy * s
                      in Color (col c) (Pictures [ringAt cx cy 26 2, lineW 2 (cx - 5, cy) (cx + 5, cy)])
  Nothing -> Blank

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (SpecialKey KeySpace) Down _ _ -> newAugs w
  EventKey (SpecialKey KeyUp) Down _ _ -> newAugs w { wStrength = clampv (fixedNum 2 (wStrength w + 0.25)) 0 2 }
  EventKey (SpecialKey KeyDown) Down _ _ -> newAugs w { wStrength = clampv (fixedNum 2 (wStrength w - 0.25)) 0 2 }
  EventKey (Char c) Down _ _
    | c `elem` "cC" -> newAugs w { wUseCam = not (wUseCam w) }
    | c `elem` "tT" -> let (t, g) = startTuning (wStrength w) in pure w { wTune = t, wRng = g }
    | c `elem` "sS" -> do { saveSvg "domain_randomization" env (draw env w); pure w }
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 強さを 0 にすると、9 枚は全部同じになる。2 にすると、どちらのしきい値が多く当たる？
-- 2. T で決め直すと（強さを変えてから）、えらばれるしきい値はどう変わる？
-- 3. カメラ（C）で赤い物を写してみよう。赤い服やりんごは見つかる？ 肌の色はまちがえる？
-- 4. genScene のオレンジの四角を増やすと、Td はどう変わる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("きれいな合成画像 10 枚：赤い円の中心を 1.5 画素以内で当てる", okD)
  , ("ランダム化した画像：大きさ 80 × 60 × 3、値は 0〜255", U.length a6 == imgW * imgH * 3)   -- Word8 なので 0〜255 は型が保証する
  , ("一様な画像はぼかしても同じ、ランダム化なし（明るさ 1・ノイズ 0）は元と同じ", U.all (== 77) (boxBlur flat 2) && ident == scPx sc6)
  , ("ランダム化した訓練画像では、そこで決めたしきい値の当たり ≥ きれいな画像で決めたしきい値", uncurry (accuracy drs) tDr >= uncurry (accuracy drs) tClean)
  , ("同じ種なら同じ合成画像", scPx (withSeed 9 genScene) == scPx (withSeed 9 genScene)) ]
  where
    okD = and (withSeed 5 (replicateR 10 (do
            sc <- genScene
            pure (case detect (scPx sc) 150 95 of
                    Just (dx, dy, _) -> not (hypot (dx - scCx sc) (dy - scCy sc) > 1.5)
                    Nothing -> False))))
    (sc6, a6) = withSeed 6 $ do
      sc <- genScene
      p <- randomAugParams 2 >>= augment (scPx sc)
      pure (sc, p)
    flat = U.replicate (imgW * imgH * 3) 77
    ident = withSeed 1 (augment (scPx sc6) (Aug 1 1 [0, 0, 0] 0 0))
    (base, drs) = withSeed 7 $ do
      b <- replicateR 8 genScene
      d <- mapM (\s -> do { a <- randomAugParams 1; p <- augment (scPx s) a; pure s { scPx = p } }) b
      pure (b, d)
    bestOf set = fst (foldl' (\(bt, bv) (tr, td) -> let v = accuracy set tr td in if v >= bv then ((tr, td), v) else (bt, bv)) ((0, 0), -1)
                              [ (tr, td) | tr <- [60, 100, 140, 180, 220], td <- [20, 40, 60, 80, 100] ])
    tClean = bestOf base
    tDr = bestOf drs

-- ==================================================
-- ここから下は「シミュレータの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- シミュレーションの世界は m・kg・秒で、y が上（scrX・scrY で画面に直す）
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（設計図：濃い青の紙、白い線、工事の黄色とさんご色）
type RGB = (Float, Float, Float)

bgc, ink, yel, coral, sky, mint, lilac, orng, dimc, panelc, linec, gridc, errc :: RGB
bgc = (14, 38, 72)                            -- 背景（設計図の青）
ink = (226, 240, 250)                         -- 文字（うすい水色がかった白）
yel = (255, 204, 40)
coral = (240, 116, 96)
sky = (120, 196, 236)
mint = (130, 220, 170)
lilac = (184, 164, 240)
orng = (250, 160, 70)
dimc = (140, 168, 200)
panelc = (22, 54, 96)
linec = (56, 92, 140)
gridc = (30, 62, 104)
errc = (255, 90, 90)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

mixCol :: RGB -> RGB -> Float -> RGB
mixCol (a0, a1, a2) (b0, b1, b2) u = (a0 + (b0 - a0) * u, a1 + (b1 - a1) * u, a2 + (b2 - a2) * u)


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

ceilI :: Double -> Int
ceilI v = negate (floorI (negate v))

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

hypot :: Double -> Double -> Double          -- Math.hypot(a, b)：hypotJs [a, b] と同じ計算を速く
hypot a b
  | isInfinite a || isInfinite b = 1 / 0
  | isNaN a || isNaN b = 0 / 0
  | mx == 0 = 0
  | otherwise = let n1 = aa / mx
                    p1 = n1 * n1
                    c1 = p1 - p1
                    n2 = bb / mx
                    s2 = n2 * n2 - c1
                in sqrt (p1 + s2) * mx
  where aa = abs a
        bb = abs b
        mx = if bb > aa then bb else aa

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

-- 最初にいちばん大きい値の番号（同点なら小さい番号）
argMax :: [Double] -> Int
argMax xs = fst (foldl' (\(bi, bv) (i, v) -> if v > bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))

joinWith :: String -> [String] -> String
joinWith sep xs = case xs of
  [] -> ""
  (a : rest) -> a ++ concatMap (sep ++) rest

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


meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

-- Math.sign（0 は 0、NaN は NaN）
jsSign :: Double -> Double
jsSign v = if v > 0 then 1 else if v < 0 then -1 else v

-- +v.toFixed(d)（小数 d 桁に丸めた数）
fixedNum :: Int -> Double -> Double
fixedNum d v
  | not (isFin v) = v
  | otherwise = let n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer
                    r = fromRational (fromIntegral n / 10 ^ d) :: Double
                in if v < 0 then negate r else r

-- 3 けたごとにコンマ（toLocaleString）
commas :: Int -> String
commas n
  | n < 0 = '-' : commas (negate n)
  | otherwise = let s = show n
                    grp xs = if length xs <= 3 then [xs] else let (a, b) = splitAt (length xs - 3) xs in grp a ++ [b]
                in joinWith "," (grp s)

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

rndRange :: Double -> Double -> R Double      -- a〜b の小数（p5.js 版の rndRange）
rndRange a b = do u <- rnd; pure (a + (b - a) * u)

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

-- 世界ごとの乱数（p5.js 版の rndIn(st, i)）：状態 s（32 ビット）から (0〜1 の数, 次の状態)
rndIn :: Word32 -> (Double, Word32)
rndIn s = let a = s + 0x6d2b79f5 in (rndOut a, a)

-- [x >>> 0 || 1]：32 ビットに直して、0 なら 1
seedOf :: Int -> Word32
seedOf s = let w = fromIntegral s :: Word32 in if w == 0 then 1 else w

-- いまの列の状態を取り出す・入れる（世界ごとの乱数とまぜて使うとき）
getRng :: R Rng
getRng = R (\s -> (s, s))

putRng :: Rng -> R ()
putRng g = R (\_ -> ((), g))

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
          'σ' -> "s"; 'λ' -> "lambda"; 'ᵀ' -> "^T"; '√' -> "sqrt"; '≠' -> "!="; '⁴' -> "^4"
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


-- 設計図の方眼（20 px ごと。100 px ごとに濃い線）
blueprint :: Env -> Picture
blueprint env =
  let w = envW env
      h = envH env
      c k = col (if k `mod` 100 == 0 then linec else gridc)
  in Pictures ([ Color (c x) (Line [(i2f x, 0), (i2f x, h)]) | x <- [0, 20 .. floor w - 1 :: Int] ]
               ++ [ Color (c y) (Line [(0, i2f y), (w, i2f y)]) | y <- [0, 20 .. floor h - 1 :: Int] ])

-- 点線（太さ wt、線 dash・すき間 gap の長さ）
dashLine :: Float -> Float -> Float -> (Float, Float) -> (Float, Float) -> Picture
dashLine wt dash gap (x1, y1) (x2, y2) =
  let l = hyp (x2 - x1) (y2 - y1)
      ux = (x2 - x1) / max 1e-6 l
      uy = (y2 - y1) / max 1e-6 l
      n = if isNaN l then 0 else min 400 (ceiling (l / (dash + gap)) :: Int)
  in Pictures [ lineW wt (x1 + ux * a, y1 + uy * a) (x1 + ux * b, y1 + uy * b)
              | k <- [0 .. n - 1], let a = i2f k * (dash + gap), let b = min l (a + dash), b > a ]

-- 点線の折れ線
dashPath :: Float -> Float -> Float -> [(Float, Float)] -> Picture
dashPath wt dash gap pts = Pictures (zipWith (dashLine wt dash gap) pts (drop 1 pts))

-- シミュレーションの世界 → 画面：vw = (ox, oy, s)（画面の原点と 1 m あたりの画素数）。y は上向き
type VW = (Double, Double, Double)

scrX :: VW -> Double -> Float
scrX (ox, _, s) x = f2 (ox + x * s)

scrY :: VW -> Double -> Float
scrY (_, oy, s) y = f2 (oy - y * s)

scrP :: VW -> (Double, Double) -> (Float, Float)
scrP vw (x, y) = (scrX vw x, scrY vw y)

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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col mint else col errc)
