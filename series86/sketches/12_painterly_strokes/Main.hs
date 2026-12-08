{-# OPTIONS_GHC -O2 #-}
-- ============================================
-- 86-12 筆のタッチで描き直す ─ 画像を、短い筆あとを重ねて描き直す。筆の向きは、明るさの勾配（ソーベルで求める、明るさがいちばん変わる向き）に垂直、
-- つまり物のりんかくに沿う向き。まず大きな筆で全体をぬり、次に小さな筆で「1 つ前の大きな筆ではずれている所」だけを描き足す。
-- 筆の色は、その大きさでぼかした画像の色。大きな筆から小さな筆へ重ねると、細かい所にだけ細かいタッチが残る
-- ↑↓ 筆の段の数 / ← → 筆あとの長さ / V 勾配の向きを表示 / スペース 描き直す / N 次の種 / C カメラ（1 枚取りこむ）/ S 保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl', sortBy)
import qualified Data.List
import Data.Ord (comparing)
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word8, Word32)
import Numeric (floatToDigits, showHex)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import qualified Data.ByteString as B
import qualified Data.ByteString.Unsafe as BU
import qualified Data.Vector as V
import qualified Data.Vector.Mutable as VM
import GHC.Clock (getMonotonicTime)
iw, ih :: Int
iw = 320                                      -- ★ 元の画像の大きさ（画面には 2 倍）
ih = 200

radii :: [Int]
radii = [16, 8, 4, 2]                         -- ★ 筆の太さ（画面の画素）。大きい順

lens :: [Double]
lens = [1, 2, 3]                              -- ★ 筆あとの長さ（筆の太さの何倍か）

th :: Double
th = 0.06                                     -- ★ 小さな筆を置く「はずれ」の大きさ（色の差、0〜1）

perFrame :: Int
perFrame = 500                                -- ★ 1 フレームに描く筆あとの数

vw, vh :: Int
vw = iw * 2
vh = ih * 2

-- 筆あと：段、まん中 (x, y)、向き (dx, dy)、長さ、太さ、色 (r, g, b)（0〜1）
data Stroke = Stroke { sL :: !Int, sX, sY, sDx, sDy, sLen, sW, sR, sG, sB :: !Double }

data World = World
  { wLay, wLen, wSeed :: !Int
  , wDir    :: !Bool
  , wOrig   :: !Img
  , wPlan   :: !(V.Vector Stroke)
  , wCounts :: [Int]                          -- 段ごとの筆あとの数
  , wPend   :: !(Maybe (Int, Maybe (U.Vector Float), Word32))   -- まだ計画していない段（段, 前の段のぼかし, 乱数の状態）
  , wIdx    :: !Int
  , wBuf    :: !(U.Vector Word8)              -- 描いている絵（RGB、640 × 400）
  , wGrad   :: !(U.Vector Float, U.Vector Float)
  , wPics   :: [Picture]                      -- 描いている絵と元の画像
  , wGrabAt :: !(Maybe Float)
  , wCam    :: !Cam
  , wTest   :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "86-12 Painterly strokes" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure (restart world0 { wTest = selfTest })
  , skStep  = step
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World 4 1 20 False (makeStill 20 iw ih Nothing) V.empty [] Nothing 0 U.empty (U.empty, U.empty) [] Nothing camNone []

-- 半径 r の箱の平均（RGB を 0〜1 で）。r = 0 ならそのまま。足し算は整数なので、表（累積和）を使っても同じ値になる
boxBlur :: Img -> Int -> Int -> Int -> U.Vector Float
boxBlur px w h r =
  let w1 = w + 1
      sat c = U.create (do
        t <- UM.replicate (w1 * (h + 1)) (0 :: Int)
        forM_ [1 .. h] $ \y -> forM_ [1 .. w] $ \x -> do
          a <- UM.unsafeRead t ((y - 1) * w1 + x)
          b <- UM.unsafeRead t (y * w1 + x - 1)
          d <- UM.unsafeRead t ((y - 1) * w1 + x - 1)
          UM.unsafeWrite t (y * w1 + x) (a + b - d + byteI px (4 * ((y - 1) * w + x - 1) + c))
        pure t)
      ts = map sat [0, 1, 2]
  in U.generate (3 * w * h) (\k ->
       let (i, c) = k `divMod` 3
           (y, x) = i `divMod` w
           y0 = max 0 (y - r)
           y1 = min (h - 1) (y + r) + 1
           x0 = max 0 (x - r)
           x1 = min (w - 1) (x + r) + 1
           t = at' ts c U.empty
           s = U.unsafeIndex t (y1 * w1 + x1) - U.unsafeIndex t (y0 * w1 + x1) - U.unsafeIndex t (y1 * w1 + x0) + U.unsafeIndex t (y0 * w1 + x0)
           n = (y1 - y0) * (x1 - x0)
       in realToFrac (i2d s / i2d n / 255))

-- 筆あとの計画（画面の座標）
-- mulberry32 の状態は 1 回ごとに 0x6d2b79f5 ずつ増えるだけなので、k 番目の乱数は rndAt s k で直接求められる（rnd() を順に呼ぶのと同じ値）
rndAt :: Word32 -> Int -> Double
rndAt s k = rndOut (s + fromIntegral (k + 1) * 0x6d2b79f5)

planStrokes :: Img -> Int -> Int -> Int -> Double -> Int -> V.Vector Stroke
planStrokes px w h nl lenMul sd = go 0 Nothing [] st0
  where
    Rng st0 = rngOf sd
    go l prev acc s
      | l >= nl = V.concat (reverse acc)
      | otherwise = let (layer, bl, s2) = planLayer px w h lenMul l prev s in go (l + 1) (Just bl) (layer : acc) s2

-- 1 段分の計画：(筆あと, この段のぼかした画像, 進んだ乱数の状態)
planLayer :: Img -> Int -> Int -> Double -> Int -> Maybe (U.Vector Float) -> Word32 -> (V.Vector Stroke, U.Vector Float, Word32)
planLayer px w h lenMul l prev s =
          let r = at' radii l 2
              rd = i2d r
              bl = boxBlur px w h (r `div` 4)
              f q = realToFrac (U.unsafeIndex bl q) :: Double
              lum = U.generate (w * h) (\i -> realToFrac (0.2126 * f (3 * i) + 0.7152 * f (3 * i + 1) + 0.0722 * f (3 * i + 2)) :: Float)
              (gx, gy) = sobel lum w h
              nx = (2 * w - r `div` 2 + r - 1) `div` r   -- 格子の点の数（横・縦）
              ny = (2 * h - r `div` 2 + r - 1) `div` r
              one k =
                let x = r `div` 2 + (k `mod` nx) * r
                    y = r `div` 2 + (k `div` nx) * r
                    u1 = rndAt s (4 * k)              -- 1 点につき乱数を 4 つ（描かない点でも 4 つ引く）
                    u2 = rndAt s (4 * k + 1)
                    u3 = rndAt s (4 * k + 2)
                    u4 = rndAt s (4 * k + 3)
                    jx = clampv (i2d x + (u1 - 0.5) * rd * 0.6) 0 (i2d (2 * w - 1))
                    jy = clampv (i2d y + (u2 - 0.5) * rd * 0.6) 0 (i2d (2 * h - 1))
                    i = floorI (jy / 2) * w + floorI (jx / 2)
                    jit = 1 + (u3 - 0.5) * 0.08
                    ang = u4 * pi
                    c0 = f (3 * i)
                    c1 = f (3 * i + 1)
                    c2 = f (3 * i + 2)
                    same = case prev of   -- 1 つ前の大きな筆で足りている所は描かない
                      Just pv -> let p q = realToFrac (U.unsafeIndex pv (3 * i + q)) :: Double
                                 in maxL [abs (c0 - p 0), abs (c1 - p 1), abs (c2 - p 2)] < th
                      Nothing -> False
                    gxi = realToFrac (gx U.! i) :: Double
                    gyi = realToFrac (gy U.! i) :: Double
                    g = hypotJs [gxi, gyi]
                    dx = if g > 1e-4 then negate gyi / g else cos ang   -- 勾配に垂直
                    dy = if g > 1e-4 then gxi / g else sin ang
                in if same then Nothing else Just $! (Stroke l jx jy dx dy (rd * lenMul) (if l == 0 then rd * 1.4 else rd) (clampv (c0 * jit) 0 1) (clampv (c1 * jit) 0 1) (clampv (c2 * jit) 0 1))
              npts = nx * ny
              layer = V.mapMaybe id (V.generate npts one)
              n = V.length layer
              s1 = s + fromIntegral (4 * npts) * 0x6d2b79f5
              swaps = [ (i, min i (floorI (rndAt s1 m * i2d (i + 1)))) | (m, i) <- zip [0 ..] [n - 1, n - 2 .. 1] ]   -- rndInt(i + 1)
              mixed = V.modify (\mv -> forM_ swaps (\(i, j) -> VM.swap mv i j)) layer   -- 段の中では順番をまぜる
              s2 = s1 + fromIntegral (max 0 (n - 1)) * 0x6d2b79f5
          in V.foldl' (\_ st -> st `seq` ()) () mixed `seq` (mixed, bl, s2)

restart :: World -> World
restart w =
  let Rng st0 = rngOf (wSeed w)
      grad = sobel (lumArray (wOrig w) iw ih) iw ih
      buf = U.generate (3 * vw * vh) (\k -> case k `mod` 3 of { 0 -> 244; 1 -> 238; _ -> 226 })
  in planNext w { wPlan = V.empty, wCounts = [], wPend = Just (0, Nothing, st0), wIdx = 0, wBuf = buf, wGrad = grad
                , wPics = [showRGB3 vw vh buf 40 100 (i2f vw) (i2f vh), showRGBA iw ih (wOrig w) 720 100 240 150] }

-- 計画を 1 段だけ進める（1 フレームに 1 段ずつ。大きな筆の段から描きはじめられる）
planNext :: World -> World
planNext w = case wPend w of
  Just (l, prev, s) | l < wLay w ->
    let (layer, bl, s2) = planLayer (wOrig w) iw ih (at' lens (wLen w) 2) l prev s
    in w { wPlan = wPlan w V.++ layer, wCounts = wCounts w ++ [V.length layer], wPend = if l + 1 < wLay w then Just (l + 1, Just bl, s2) else Nothing }
  _ -> w { wPend = Nothing }

-- 筆あと（両はしの丸い太い線）を絵に描く。ふちは 1 画素分なめらかに
paintOne :: UM.IOVector Word8 -> Stroke -> IO ()
paintOne mb s = rows y0
  where
    hl = sLen s / 2
    ax = sX s - sDx s * hl
    ay = sY s - sDy s * hl
    bx = sX s + sDx s * hl
    by = sY s + sDy s * hl
    rr = sW s / 2
    lim = (rr + 0.5) * (rr + 0.5)
    ex = bx - ax
    ey = by - ay
    ll = ex * ex + ey * ey
    x0 = max 0 (floor (min ax bx - rr - 1)) :: Int
    x1 = min (vw - 1) (ceiling (max ax bx + rr + 1)) :: Int
    y0 = max 0 (floor (min ay by - rr - 1)) :: Int
    y1 = min (vh - 1) (ceiling (max ay by + rr + 1)) :: Int
    cr = sR s * 255
    cg = sG s * 255
    cb = sB s * 255
    mix o a c = do
      v <- UM.unsafeRead mb o
      let fv = fromIntegral v :: Double
      UM.unsafeWrite mb o (fromIntegral (round (fv + (c - fv) * a) :: Int))
    px :: Int -> Int -> IO ()
    px !x !y = do
      let qx = i2d x + 0.5 - ax
          qy = i2d y + 0.5 - ay
          t = if ll > 0 then max 0 (min 1 ((qx * ex + qy * ey) / ll)) else 0
          dx = qx - t * ex
          dy = qy - t * ey
          d2 = dx * dx + dy * dy
      when (d2 < lim) (do
        let a = max 0 (min 1 (rr - sqrt d2 + 0.5))
            o = 3 * (y * vw + x)
        mix o a cr >> mix (o + 1) a cg >> mix (o + 2) a cb)
    rows !y = when (y <= y1) (cols x0 y >> rows (y + 1))
    cols !x !y = when (x <= x1) (px x y >> cols (x + 1) y)

step :: Env -> Float -> World -> IO World
step env _ w0 = do
  w1 <- case wGrabAt w0 of
         Just t | envTime env >= t -> do
           live <- camGrab (wCam w0)
           pure (maybe w0 { wGrabAt = Nothing } (\px -> restart w0 { wOrig = px, wGrabAt = Nothing }) live)
         _ -> pure w0
  let w = if wIdx w1 >= V.length (wPlan w1) - perFrame then planNext w1 else w1   -- 描く筆あとが残り少なくなったら、次の段を計画する
      n = V.length (wPlan w)
      e = min n (wIdx w + perFrame)
  if wIdx w >= n then pure w else do
    t0 <- getMonotonicTime
    mb <- U.thaw (wBuf w)
    -- 1 フレームに perFrame 本まで。ただし描くのに budget ミリ秒をこえたら、続きは次のフレームに
    let loop !i = if i >= e then pure i else do
          paintOne mb (wPlan w V.! i)
          if (i + 1) `mod` 20 /= 0 then loop (i + 1) else do
            t <- getMonotonicTime
            if (t - t0) * 1000 > budget then pure (i + 1) else loop (i + 1)
    i1 <- loop (wIdx w)
    buf <- U.unsafeFreeze mb
    pure w { wIdx = i1, wBuf = buf, wPics = showRGB3 vw vh buf 40 100 (i2f vw) (i2f vh) : drop 1 (wPics w) }

budget :: Double
budget = 6                                    -- ★ 1 フレームに筆あとを描いてよい時間（ミリ秒）

draw :: Env -> World -> Picture
draw env w = view env
  ([ hudTitle env "Painterly strokes: perpendicular to the gradient, from big brushes to small"
       "Up/Down number of brush layers   <- -> stroke length   V show directions   Space repaint   N next seed   C camera (grab one)   S save"
   , headOr Blank (wPics w)
   , frameBox vx vy (i2f vw) (i2f vh) linec ]
   ++ (if wDir w then dirs else [])
   ++ [ note ("Strokes " ++ show (wIdx w) ++ " / " ++ show (V.length (wPlan w)) ++ (if cur >= 0 then "   now the size " ++ show (at' radii cur 0) ++ " brush" else "   finished")) vx (vy + i2f vh + 20) dimc 14
      , at' (wPics w) 1 Blank
      , frameBox rx 100 240 150 linec
      , note (if camWant (wCam w) then "Original: camera (the frame grabbed after C)" else "Original: test still life (seed " ++ show (wSeed w) ++ ")") rx 268 dimc 14
      , note "Brush layers (largest first)" rx 306 ink 15 ]
   ++ concat [ let y = 330 + i2f l * 34
                   c = if l == cur then redc else ink
               in [ Color (col c) (circleAt (rx + 20) y (min 28 (i2f (at' radii l 0) * 1.4) / 2))
                  , note ("Size " ++ show (at' radii l 0) ++ ": " ++ show (at' (wCounts w) l 0) ++ " strokes" ++ (if l == 0 then " (everywhere)" else " (only where the last layer is off)")) (rx + 46) (y + 5) (if l == cur then redc else dimc) 14 ]
             | l <- [0 .. wLay w - 1] ]
   ++ [ note "Sobel (weights 1, 2, 1): gx = right - left, gy = below - above" rx y0 dimc 14
      , note "Stroke direction (-gy, gx): perpendicular to the gradient" rx (y0 + 22) cyanc 14
      , note "-> the strokes follow the outlines" rx (y0 + 44) cyanc 14
      , note ("Stroke length = size x " ++ jsNum (at' lens (wLen w) 2) ++ "   V: cyan = gradient, red = stroke") rx (y0 + 66) dimc 14
      , drawSelfTest env (wTest w) ])
  where
    vx = 40
    vy = 100
    rx = 720
    y0 = 330 + i2f (wLay w) * 34 + 20
    cur = if wIdx w < V.length (wPlan w) then sL (wPlan w V.! wIdx w) else -1
    (gxs, gys) = wGrad w
    dirs = concat [ [ pathW 1.5 cyanc [(px, py), (px + d2f (gx / g) * s, py + d2f (gy / g) * s)]
                    , pathW 2 redc [(px - d2f (negate gy / g) * 9, py - d2f (gx / g) * 9), (px + d2f (negate gy / g) * 9, py + d2f (gx / g) * 9)] ]
                  | y <- [8, 24 .. ih - 1], x <- [8, 24 .. iw - 1], let i = y * iw + x
                  , let gx = realToFrac (gxs U.! i) :: Double, let gy = realToFrac (gys U.! i) :: Double, let g = hypotJs [gx, gy], g >= 0.004
                  , let px = vx + 2 * i2f x, let py = vy + 2 * i2f y, let s = d2f (min 14 (400 * g)) ]

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (SpecialKey KeyUp) Down _ _ -> pure (restart w { wLay = min (length radii) (wLay w + 1) })
  EventKey (SpecialKey KeyDown) Down _ _ -> pure (restart w { wLay = max 1 (wLay w - 1) })
  EventKey (SpecialKey KeyRight) Down _ _ -> pure (restart w { wLen = min (length lens - 1) (wLen w + 1) })
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure (restart w { wLen = max 0 (wLen w - 1) })
  EventKey (SpecialKey KeySpace) Down _ _ -> pure (restart w)
  EventKey (Char c) Down _ _
    | c == 'v' || c == 'V' -> pure w { wDir = not (wDir w) }
    | c == 'n' || c == 'N' -> pure (restart w { wSeed = wSeed w + 1, wOrig = makeStill (wSeed w + 1) iw ih Nothing })
    | c == 'c' || c == 'C' -> do
        cam <- camToggle iw ih (wCam w)
        pure (restart w { wCam = cam, wOrig = makeStill (wSeed w) iw ih Nothing, wGrabAt = if camWant cam then Just (envTime env + 1.5) else Nothing })
    | c == 's' || c == 'S' -> saveSvg "painterly_strokes" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 段の数を 1 にすると（大きな筆だけ）、どんな絵？ 1 段ずつ増やしてくらべよう
-- 2. 筆あとの長さを 3 にすると、りんかくに沿った長いタッチになる
-- 3. 筆の向きを勾配と同じ向き（垂直にしない）にすると、どう見える？
-- 4. ★ th を 0 にすると、小さな筆は全体に置かれる。描く時間と見た目をくらべよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let w = 12
      h = 9
      ramp f = U.generate (w * h) (\k -> let (y, x) = k `divMod` w in realToFrac (f x y :: Double)) :: U.Vector Float
      fd v = realToFrac v :: Double
      (hx, hy) = sobel (ramp (\x _ -> 0.05 * i2d x)) w h
      okH = and [ abs (fd (hy U.! i)) <= 1e-7 && abs (fd (hx U.! i) - 0.05) <= 1e-6 | y <- [0 .. h - 1], x <- [1 .. w - 2], let i = y * w + x ]
      (vx', vy') = sobel (ramp (\_ y -> 0.03 * i2d y)) w h
      okV = and [ abs (fd (vx' U.! i)) <= 1e-7 && abs (fd (vy' U.! i) - 0.03) <= 1e-6 | y <- [1 .. h - 2], x <- [0 .. w - 1], let i = y * w + x ]
      (dx', dy') = sobel (ramp (\x y -> 0.02 * (i2d x + i2d y))) w h
      okD = and [ abs (fd (dx' U.! i) - fd (dy' U.! i)) <= 1e-7 && fd (dx' U.! i) > 0 | y <- [1 .. h - 2], x <- [1 .. w - 2], let i = y * w + x ]
      a = makeStill 21 64 40 Nothing
      p = V.toList (planStrokes a 64 40 3 2 5)
      unit = all (\s -> abs (hypotJs [sDx s, sDy s] - 1) <= 1e-6) p
      bl = boxBlur a 64 40 2
      l1 = U.generate (64 * 40) (\i -> realToFrac (0.2126 * fd (bl U.! (3 * i)) + 0.7152 * fd (bl U.! (3 * i + 1)) + 0.0722 * fd (bl U.! (3 * i + 2)))) :: U.Vector Float
      (g1x, g1y) = sobel l1 64 40
      checks = [ abs (sDx s * gxi + sDy s * gyi) <= 1e-6 * gg + 1e-9
               | s <- p, sL s == 1, let i = floorI (sY s / 2) * 64 + floorI (sX s / 2)
               , let gxi = fd (g1x U.! i), let gyi = fd (g1y U.! i), let gg = hypotJs [gxi, gyi], gg > 1e-4 ]
      n0 = length (filter ((== 0) . sL) p)
      n1 = length (filter ((== 1) . sL) p)
      grid1 = ((128 + 7) `div` 8) * ((80 + 7) `div` 8)
      hp q = hashBytes (U.fromList (concat [ map (\v -> fromIntegral (jsRound (v * 1000) .&. 255)) [i2d (sL s), sX s, sY s, sDx s, sDy s, sLen s, sW s, sR s, sG s, sB s] | s <- V.toList q ]))
      ph = hp (V.fromList p)
  in [ ("横のグラデーション（右へ 0.05 ずつ明るい）：gy = 0、gx = 0.05（内側の列、重みの合計 8 で割ると傾きそのもの）", okH)
     , ("縦のグラデーション：gx = 0、gy = 0.03（傾きそのもの）", okV)
     , ("ななめのグラデーション：gx = gy（45° の向き）", okD)
     , ("筆の向きは長さ 1 で、勾配に垂直（内積 0、" ++ show (length checks) ++ " 本で確かめた）", unit && and checks && length checks > 10)
     , ("大きな筆は全体（" ++ show n0 ++ " 本 = 格子の点の数）、次の段ははずれている所だけ（" ++ show n1 ++ " 本 < " ++ show grid1 ++ "）", n0 == ((128 + 15) `div` 16) * ((80 + 15) `div` 16) && n1 > 0 && n1 < grid1)
     , ("同じ種なら同じ筆あとの計画、ちがう種ならちがう計画", ph == hp (planStrokes a 64 40 3 2 5) && ph /= hp (planStrokes a 64 40 3 2 6)) ]

-- ==================================================
-- ここから下は「画像の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする。画像は RGBA の数の並び（U.Vector Word8）
-- 乱数は p5.js 版と同じ mulberry32。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（暗室：暗い茶色がかった灰色の地、明るい文字。セーフライトの赤と、シアン）
type RGB = (Float, Float, Float)

bgc, ink, redc, cyanc, ambr, grn, coral, dimc, panelc, linec :: RGB
bgc = (26, 23, 22)                            -- 背景（暗室）
ink = (240, 234, 226)                         -- 文字
redc = (236, 92, 72)                          -- セーフライトの赤
cyanc = (100, 208, 228)                        -- シアン
ambr = (240, 188, 100)
grn = (130, 212, 150)
coral = (255, 122, 104)
dimc = (160, 150, 140)
panelc = (40, 36, 34)
linec = (78, 70, 66)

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
-- ---- 自作の「静物」テスト画像（種つき）。壁と机、しまの布、玉・花びん・箱、やわらかい影。ファイルは読み込まない
-- 画像 = RGBA の数の並び（U.Vector Word8、長さ 幅 × 高さ × 4）。p5.js 版の Uint8ClampedArray と同じ並び
type Img = U.Vector Word8

-- makeStill 種 幅 高さ (Just t) → t を渡すと、玉が 1 つ左右に動く。同じ種なら p5.js 版と同じ数の並び（指紋も同じ）
hsl2rgb :: Double -> Double -> Double -> (Double, Double, Double)   -- 色相・彩度・明度（0〜1）→ (r, g, b)（0〜1）
hsl2rgb h0 s l =
  let h = jsMod (jsMod h0 1 + 1) 1
      a = s * min l (1 - l)
      k n = jsMod (n + h * 12) 12
      f n = l - a * max (-1) (min (k n - 3) (min (9 - k n) 1))
  in (f 0, f 8, f 4)

data Obj = Obj { oKind :: !Int, oX :: !Double, oY :: !Double, oR :: !Double, oCol :: !(Double, Double, Double) }

data Scene = Scene { scHz, scLx, scFreq :: !Double, scWT, scWB, scTF, scTN, scSC :: !(Double, Double, Double), scObjs :: [Obj] }

stillScene :: Int -> Scene                     -- 種 → 場面の決まり（物の種類・位置・大きさ・色）
stillScene seed = fst (runR go (rngOf32 (fromIntegral seed * 7919 + 17)))
  where
    go = do
      wh <- rnd
      u <- rnd
      let th = jsMod (wh + 0.3 + 0.4 * u) 1
      hz <- fmap (\v -> 0.5 + 0.1 * v) rnd
      lx <- fmap (\v -> 0.15 + 0.35 * v) rnd
      freq <- fmap (\v -> 2.5 + 2 * v) rnd
      n <- fmap (4 +) (rndInt 2)
      objs <- mapM (\i -> do
        fy <- fmap (\v -> hz + 0.07 + (0.86 - hz) * v) rnd
        let nr = (fy - hz) / (1 - hz)
        fx <- fmap (\v -> 0.1 + (0.8 * (i2d i + 0.15 + 0.7 * v)) / i2d n) rnd
        r <- fmap (\v -> (0.08 + 0.06 * v) * (0.75 + 0.6 * nr)) rnd
        hu <- rnd
        sa <- rnd
        li <- rnd
        pure (Obj (at' [0, 1, 2, 0, 1] i 0) fx fy r (hsl2rgb hu (0.5 + 0.35 * sa) (0.42 + 0.18 * li)))) [0 .. n - 1]
      pure (Scene hz lx freq (hsl2rgb wh 0.22 0.22) (hsl2rgb wh 0.25 0.5) (hsl2rgb th 0.35 0.56) (hsl2rgb th 0.4 0.34) (hsl2rgb (th + 0.5) 0.45 0.72)
                  (sortBy (comparing oY) objs))   -- 奥から手前へ描く

rngOf32 :: Word32 -> Rng                      -- Math.imul(seed, 7919) + 17 を 32 ビットで（0 なら 1）
rngOf32 w = Rng (if w == 0 then 1 else w)

makeStill :: Int -> Int -> Int -> Maybe Double -> Img
makeStill seed w h mt = U.create (do
  out <- UM.new (w * h * 4)
  forM_ [0 .. h - 1] $ \y -> forM_ [0 .. w - 1] $ \x -> do
    let (r, g, b) = stillPixel sc obs aa hh x y
        q = 4 * (y * w + x)
    UM.unsafeWrite out q r
    UM.unsafeWrite out (q + 1) g
    UM.unsafeWrite out (q + 2) b
    UM.unsafeWrite out (q + 3) 255
  pure out)
  where
    sc = stillScene seed
    hh = i2d h
    aa = i2d w / hh
    obs0 = [ o { oX = oX o * aa } | o <- scObjs sc ]
    obs = case mt of
      Nothing -> obs0
      Just t -> let (pre, rest) = break (\o -> oKind o == 0) obs0
                in case rest of
                     (b : more) -> pre ++ b { oX = oX b + 0.28 * aa * sin t } : more
                     [] -> obs0

-- 光は左上の手前から（L）と、ハイライトの向き（H）
lightL, lightH :: (Double, Double, Double)
lightL = let n = hypotJs [-0.5, -0.6, 0.62] in (-0.5 / n, -0.6 / n, 0.62 / n)
lightH = let (lx, ly, lz) = lightL
             n = hypotJs [lx, ly, lz + 1]
         in (lx / n, ly / n, (lz + 1) / n)

stillPixel :: Scene -> [Obj] -> Double -> Double -> Int -> Int -> (Word8, Word8, Word8)
stillPixel sc obs aa hh x y =
  let bx = (i2d x + 0.5) / hh
      by = (i2d y + 0.5) / hh
      hz = scHz sc
      cov d = clampv (d * hh + 0.5) 0 1    -- ふちからの距離 → その画素をおおう割合（ふちをなめらかに）
      (lx, ly, lz) = lightL
      (hx, hy, hz') = lightH
      base
        | by < hz =                         -- 壁：上が暗く、光の当たるところが明るい
            let k = by / hz
                ex = bx - scLx sc * aa
                ey = by - 0.15
                glow = 1 + 0.35 * exp (negate (ex * ex + ey * ey) / 0.09)
                (t0, t1, t2) = scWT sc
                (b0, b1, b2) = scWB sc
            in ((t0 + (b0 - t0) * k) * glow, (t1 + (b1 - t1) * k) * glow, (t2 + (b2 - t2) * k) * glow)
        | otherwise =                       -- 机としまの布（遠くほどしまが細い）と、物の影
            let k = (by - hz) / (1 - hz)
                u = (bx - aa / 2) / (0.3 + 0.9 * k)
                st = clampv (0.5 + 2 * sin (u * 2 * pi * scFreq sc)) 0 1 * 0.4
                (f0, f1, f2) = scTF sc
                (n0, n1, n2) = scTN sc
                (s0, s1, s2) = scSC sc
                c0 = f0 + (n0 - f0) * k
                c1 = f1 + (n1 - f1) * k
                c2 = f2 + (n2 - f2) * k
                d0 = c0 + (s0 - c0) * st
                d1 = c1 + (s1 - c1) * st
                d2 = c2 + (s2 - c2) * st
                sh0 = if by - hz < 0.008 then 0.78 else 1
                sh = foldl' (\s o -> let r = oR o
                                         dx = (bx - oX o - 0.6 * r) / (1.8 * r)
                                         dy = (by - oY o) / (0.42 * r)
                                         dd = dx * dx + dy * dy
                                     in if dd < 1 then let q = 1 - sqrt dd in s * (1 - 0.55 * q * q * (3 - 2 * q)) else s) sh0 obs
            in (d0 * sh, d1 * sh, d2 * sh)
      paint c@(cr, cg, cb) o
        | abs (bx - oX o) > 2.2 * oR o || by > oY o + 0.02 || by < oY o - 3 * oR o = c
        | otherwise =
            let r = oR o
                ox = oX o
                oy = oY o
                (a, m, sp) = case oKind o of
                  0 -> let cx = ox                 -- 玉：ランベルトの陰とハイライト
                           cy = oy - r
                           d = hypotJs [bx - cx, by - cy]
                           a0 = cov (r - d)
                       in if a0 > 0 then
                            let nx = (bx - cx) / r
                                ny = (by - cy) / r
                                nz = sqrt (max 0 (1 - nx * nx - ny * ny))
                            in (a0, 0.2 + 0.8 * max 0 (nx * lx + ny * ly + nz * lz), 0.7 * (max 0 (nx * hx + ny * hy + nz * hz') ** 40))
                          else (a0, 0, 0)
                  1 -> let cx = ox                 -- 花びん：だ円の胴と細い首
                           cy = oy - 1.15 * r
                           rx = 0.8 * r
                           ry = 1.15 * r
                           ex = (bx - cx) / rx
                           ey = (by - cy) / ry
                           e = sqrt (ex * ex + ey * ey)
                           aBody = cov ((1 - e) * rx)
                           nw = 0.3 * r
                           top = oy - 2.75 * r
                           aNeck = if by < cy then cov (min (nw - abs (bx - cx)) (by - top)) else 0
                           a0 = max aBody aNeck
                       in if a0 > 0 then
                            let hw = if aNeck > aBody then nw else rx * sqrt (max 1e-4 (1 - ey * ey))
                                nx = clampv ((bx - cx) / hw) (-1) 1
                                nz = sqrt (1 - nx * nx)
                            in (a0, 0.2 + 0.8 * max 0 (nx * lx + nz * lz * 0.9 - 0.1 * ly), 0.5 * (max 0 (nx * hx + nz * hz') ** 30))
                          else (a0, 0, 0)
                  _ -> let w = 1.6 * r             -- 箱：正面・上・右の面で明るさを変える
                           h = 1.2 * r
                           ddx = 0.45 * r
                           ddy = 0.3 * r
                           x0 = ox - w / 2
                           x1 = ox + w / 2
                           y0 = oy - h
                           y1 = oy
                           aF = cov (min (min (bx - x0) (x1 - bx)) (min (by - y0) (y1 - by)))
                           s1 = (y0 - by) / ddy
                           aT = if s1 >= 0 && s1 <= 1 then cov (min (min (bx - (x0 + s1 * ddx)) (x1 + s1 * ddx - bx)) (min (y0 - by) (by - (y0 - ddy)))) else 0
                           s2 = (bx - x1) / ddx
                           aS = if s2 >= 0 && s2 <= 1 then cov (min (min (by - (y0 - s2 * ddy)) (y1 - s2 * ddy - by)) (min (bx - x1) (x1 + ddx - bx))) else 0
                       in if aF > 0 then (aF, 0.78, 0) else if aT > 0 then (aT, 1.12, 0.05) else if aS > 0 then (aS, 0.45, 0) else (0, 0, 0)
                (l0, l1, l2) = oCol o
            in if a > 0 then (cr + (l0 * m + sp - cr) * a, cg + (l1 * m + sp - cg) * a, cb + (l2 * m + sp - cb) * a) else c
      (fr, fg, fb) = foldl' paint base obs
      vx = bx / aa - 0.5
      vy = by - 0.5
      vig = 1 - 0.28 * (vx * vx + vy * vy)
      q v = fromIntegral (jsRound (clampv (v * vig) 0 1 * 255)) :: Word8
  in (q fr, q fg, q fb)

hashBytes :: U.Vector Word8 -> Word32           -- 数の並びの指紋（FNV-1a、32 ビットの整数）。同じ並びなら同じ数
hashBytes = U.foldl' (\h v -> (h `xor` fromIntegral v) * 16777619) 2166136261

lumOf :: Double -> Double -> Double -> Double   -- 明るさ 0〜1
lumOf r g b = (0.2126 * r + 0.7152 * g + 0.0722 * b) / 255

lumAt :: Img -> Int -> Double                   -- 画素 i の明るさ
lumAt px i = lumOf (byteD px (4 * i)) (byteD px (4 * i + 1)) (byteD px (4 * i + 2))

byteD :: U.Vector Word8 -> Int -> Double
byteD v k = fromIntegral (U.unsafeIndex v k)

byteI :: U.Vector Word8 -> Int -> Int
byteI v k = fromIntegral (U.unsafeIndex v k)

lumArray :: Img -> Int -> Int -> U.Vector Float   -- 明るさの並び（p5.js 版の Float32Array）
lumArray px w h = U.generate (w * h) (\i -> realToFrac (lumAt px i))

hueOf :: Double -> Double -> Double -> Double   -- 色相 0〜1（灰色は 0）
hueOf r g b =
  let mx = max r (max g b)
      mn = min r (min g b)
      d = mx - mn
      h | mx == r = fmodD ((g - b) / d) 6
        | mx == g = (b - r) / d + 2
        | otherwise = (r - g) / d + 4
  in if d == 0 then 0 else fmodD (fmodD (h / 6) 1 + 1) 1

fmodD :: Double -> Double -> Double            -- JavaScript の a % b（ここで使う小さな数の範囲ではぴったり）
fmodD a b = if abs a < abs b then a else a - b * fromIntegral (truncate (a / b) :: Int)

-- RGBA の色を 1 つの整数に（色の集まりをくらべる）
rgbKey :: Img -> Int -> Int
rgbKey px i = byteI px (4 * i) * 65536 + byteI px (4 * i + 1) * 256 + byteI px (4 * i + 2)

-- RGBA の並びを (r, g, b) のリストから作る
imgFrom :: Int -> (Int -> (Int, Int, Int)) -> Img
imgFrom n f = U.generate (4 * n) (\k -> let (r, g, b) = f (k `div` 4) in fromIntegral (case k `mod` 4 of { 0 -> r; 1 -> g; 2 -> b; _ -> 255 }))

-- Uint8ClampedArray に小数を入れたとき（0〜255 にはさんで、.5 は偶数へ丸める）
u8c :: Double -> Word8
u8c v = if isNaN v then 0 else fromIntegral (max 0 (min 255 (round v :: Int)))

countDistinct :: [Int] -> Int                  -- ちがう値の数（Set の大きさ）
countDistinct xs = length (Data.List.group (Data.List.sort xs))
-- ---- 画像を画面に置く道具（p5.js 版の showRGBA）。左上 (x, y)、大きさ dw × dh に引きのばす
-- 8 万画素より大きい画像は、横長の帯に分けて置く（1 枚の画像は 8 万画素まで）
picRGB :: Int -> Int -> (Int -> Int -> (Word8, Word8, Word8)) -> Float -> Float -> Float -> Float -> Picture
picRGB w h f x y dw dh
  | w <= 0 || h <= 0 = Blank
  | w * h <= 80000 = Translate (x + dw / 2) (y + dh / 2) (Scale (dw / i2f w) (negate (dh / i2f h)) (pixelImage w h 1 f))
  | otherwise =
      -- となりの帯と 1 行ずつ重ねて置く（帯の境目にすき間の線が出ないように。重なった行は次の帯が上から描く）
      let band = max 1 (80000 `div` w - 1)
          sy = dh / i2f h
      in Pictures [ let bh = min band (h - y0)
                        bh1 = if y0 + bh < h then bh + 1 else bh
                    in picRGB w bh1 (\i j -> f i (j + y0)) x (y + i2f y0 * sy) dw (i2f bh1 * sy)
                  | y0 <- [0, band .. h - 1] ]

showRGBA :: Int -> Int -> Img -> Float -> Float -> Float -> Float -> Picture
showRGBA w h px = picRGB w h (\i j -> let q = 4 * (j * w + i) in (U.unsafeIndex px q, U.unsafeIndex px (q + 1), U.unsafeIndex px (q + 2)))

-- RGB の 3 つずつの並び（U.Vector Word8、長さ w × h × 3）を置く
showRGB3 :: Int -> Int -> U.Vector Word8 -> Float -> Float -> Float -> Float -> Picture
showRGB3 w h px = picRGB w h (\i j -> let q = 3 * (j * w + i) in (U.unsafeIndex px q, U.unsafeIndex px (q + 1), U.unsafeIndex px (q + 2)))

-- 細い枠（p5.js 版の frameBox）
frameBox :: Float -> Float -> Float -> Float -> RGB -> Picture
frameBox x y w h c = Color (col c) (frameTL 1 (x - 0.5) (y - 0.5) (w + 1) (h + 1))

-- p5.js 版の note(s, x, y, 色, 大きさ)：左揃え・BASELINE（大きさは 14 より小さくしない）
note :: String -> Float -> Float -> RGB -> Float -> Picture
note = memo

-- 線の折れ線（太さ wt、色 c）
pathW :: Float -> RGB -> [(Float, Float)] -> Picture
pathW wt c pts = Color (col c) (if wt <= 1 then Line pts else thickPath wt pts)

d2f :: Double -> Float
d2f = f2
-- ---- カメラ（C で 自作の画像 ⇔ カメラ）。許可がない・カメラがないときは、自作の画像のまま
-- Cam = 開いたカメラ（はじめて C を押したときに開く）と、使うかどうか
data Cam = Cam { camDev :: !(Maybe Camera), camWant :: !Bool }

camNone :: Cam
camNone = Cam Nothing False

-- C を押したとき：使う ⇔ 使わない。はじめて使うときに w × h でカメラを開く
camToggle :: Int -> Int -> Cam -> IO Cam
camToggle w h c
  | camWant c = pure c { camWant = False }
  | otherwise = case camDev c of
      Just _ -> pure c { camWant = True }
      Nothing -> do
        d <- startCamera w h
        pure (Cam (Just d) True)

-- 今のカメラの 1 枚（RGBA、鏡のように左右反転ずみ）。使わない・まだ映像が来ていないときは Nothing
camGrab :: Cam -> IO (Maybe Img)
camGrab c = case camDev c of
  Just d | camWant c -> do
    live <- camLive d
    if not live then pure Nothing else do
      f <- cameraFrame d
      let (w, h) = cameraSize d
          n = w * h
      pure (if B.length f < 3 * n then Nothing
            else Just (U.generate (4 * n) (\k -> let (i, ch) = k `divMod` 4 in if ch == 3 then 255 else BU.unsafeIndex f (3 * i + ch))))
  _ -> pure Nothing
-- ---- ソーベルの勾配：明るさの変わり方（gx = 右へ、gy = 下へ）。はしは内側の画素をくり返す
sobel :: U.Vector Float -> Int -> Int -> (U.Vector Float, U.Vector Float)
sobel l w h = (U.generate (w * h) gxAt, U.generate (w * h) gyAt)
  where
    at x y = realToFrac (U.unsafeIndex l (max 0 (min (h - 1) y) * w + max 0 (min (w - 1) x))) :: Double
    gxAt k = let (y, x) = k `divMod` w
             in realToFrac ((at (x + 1) (y - 1) + 2 * at (x + 1) y + at (x + 1) (y + 1) - at (x - 1) (y - 1) - 2 * at (x - 1) y - at (x - 1) (y + 1)) / 8)
    gyAt k = let (y, x) = k `divMod` w
             in realToFrac ((at (x - 1) (y + 1) + 2 * at x (y + 1) + at (x + 1) (y + 1) - at (x - 1) (y - 1) - 2 * at x (y - 1) - at (x + 1) (y - 1)) / 8)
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

-- p5.js 版の memo(s, x, y, 色, 大きさ)：左揃え・BASELINE（大きさは 14 より小さくしない）
memo :: String -> Float -> Float -> RGB -> Float -> Picture
memo s x y c sz = say s x y (max 14 sz) (col c)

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
drawSelfTest env rs = drawSelfTestAt (envW env - 210) (envH env - 14) rs

drawSelfTestAt :: Float -> Float -> [(String, Bool)] -> Picture
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col grn else col coral)
