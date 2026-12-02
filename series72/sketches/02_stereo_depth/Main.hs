-- ============================================
-- 72-02 2 つの目で深さ ─ 横に B だけ離れた 2 台のカメラで同じ世界を撮ると、近い物ほど左右の画像で大きくずれる（視差 d）
--   深さ z = f·B / d。左の画像の小さなブロックを、右の画像の同じ行で左右にずらしながら探し、ちがい（SAD = 差の絶対値の合計）が最小の d を選ぶ
--   遠い物は d が小さいので、d が 1 画素まちがうだけで z が大きくずれる（遠いほど深さの誤差が大きい）
-- 操作：↑↓ ブロックの大きさ / ← → 基線長 B / N 画像のノイズ / スペース 小数の視差（放物線で補間） / 視差マップにマウス = その画素の数字
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM_, when)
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

sw, sh :: Int
sw = 200                                      -- ★ 画像の大きさ（画素）
sh = 130

sf :: Double
sf = 120                                      -- ★ 焦点距離（画素）

dmax :: Int
dmax = 40                                     -- ★ 探す視差の最大

-- ★ 世界：正面を向いた 3 枚の板と、奥の壁、床。板の奥行きは f·B = 24 のとき視差が整数になるように
data Board = Board { bx0, bx1, by0, by1, bz :: !Double, bId :: !Int }

boards :: [Board]
boards = [Board (-1.6) (-0.5) (-1) 0.3 3 1, Board 0.1 0.9 (-1) 0.0 2 2, Board 0.7 2.4 (-1) 0.9 4 3]

wallZ, floorY :: Double
wallZ = 12
floorY = -1

-- 左右の画像、本当の深さ、写った物の番号
data Pair = Pair { prL, prR, prZ :: !(U.Vector Double), prOb :: !(U.Vector Int) }

data World = World
  { wBlockR  :: !Int                          -- ★ ブロックの半径（大きさ 2r+1）
  , wBase    :: !Double                       -- ★ 基線長（m）
  , wNoise   :: !Double                       -- ★ ノイズ
  , wSub     :: !Bool                         -- 小数の視差
  , wPair    :: Pair
  , wDisp    :: U.Vector Double               -- 推定した視差（はしは −1）
  , wPics    :: [Picture]                     -- 左・右・視差・誤差の画像
  , wOkLine  :: String                        -- 板ごとの正しさ
  , wTest    :: [(String, Bool)] }

world0 :: World
world0 = rebuild (World 3 0.2 0 True (Pair U.empty U.empty U.empty U.empty) U.empty [] "" [])

main :: IO ()
main = runSketch (sketch "72-02 Stereo depth" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skDraw  = draw
  , skEvent = event }

-- 決まった値のでこぼこ（Math.imul と同じ 32 ビットのかけ算）
hash2 :: Int -> Int -> Int -> Double
hash2 i j k =
  let w :: Int -> Word32
      w = fromIntegral
      h0 = (w i * 374761393) `xor` (w j * 668265263) `xor` (w k * 2246822519)
      h1 = (h0 `xor` (h0 `shiftR` 13)) * 1274126177
  in fromIntegral (h1 `xor` (h1 `shiftR` 16)) / 4294967296

-- なめらかなでこぼこ模様（世界の座標で決まる → 左右のカメラで同じ点は同じ明るさ）
valueNoise :: Double -> Double -> Int -> Double
valueNoise x y k =
  let s = 12
      fx = x * s
      fy = y * s
      i = floorI fx
      j = floorI fy
      a0 = fx - i2d i
      b0 = fy - i2d j
      a = a0 * a0 * (3 - 2 * a0)
      b = b0 * b0 * (3 - 2 * b0)
  in hash2 i j k * (1 - a) * (1 - b) + hash2 (i + 1) j k * a * (1 - b) + hash2 i (j + 1) k * (1 - a) * b + hash2 (i + 1) (j + 1) k * a * b

-- カメラは高さ 0、+z を向く。左のカメラは x = 0、右は x = B。画素 (u, v) の光線を世界に飛ばす → (z, 明るさ, 物の番号)
castPix :: Double -> Double -> Double -> (Double, Double, Int)
castPix camX u v =
  let dx = (u + 0.5 - i2d sw / 2) / sf
      dy = negate (v + 0.5 - i2d sh / 2) / sf
      fl = if dy < 0 && floorY / dy < wallZ then (floorY / dy, 4) else (wallZ, 0)
      hit (bzv, bi) b = let x = camX + dx * bz b
                            y = dy * bz b
                        in if bz b < bzv && x >= bx0 b && x <= bx1 b && y >= by0 b && y <= by1 b then (bz b, bId b) else (bzv, bi)
      (z, idv) = foldl' hit fl boards
      xw = camX + dx * z
      yw = dy * z
      val = if idv == 4 then valueNoise xw (z * 0.5) 4 else if idv == 0 then valueNoise (xw / 4) (yw / 4) 0 else valueNoise xw yw idv   -- 床は x と z で模様
  in (z, val, idv)

renderPair :: Double -> Double -> Int -> Pair
renderPair b amp sd =
  let n = sw * sh
      noise = U.unfoldrExactN (2 * n) (\g -> runWith g randn) (rngOf sd)   -- 画素ごとに 左 → 右 の順に引く
      cl = V.generate n (\i -> let (v, u) = i `divMod` sw in castPix 0 (i2d u) (i2d v))
      cr = U.generate n (\i -> let (v, u) = i `divMod` sw; (_, val, _) = castPix b (i2d u) (i2d v) in val)
  in Pair (U.generate n (\i -> let (_, val, _) = cl V.! i in val + amp * (noise U.! (2 * i))))
          (U.generate n (\i -> cr U.! i + amp * (noise U.! (2 * i + 1))))
          (U.generate n (\i -> let (z, _, _) = cl V.! i in z))
          (U.generate n (\i -> let (_, _, o) = cl V.! i in o))

-- 積分画像 S（(SW+1) × (SH+1)）。f u v = その画素の値
integral :: (Int -> Int -> Double) -> U.Vector Double
integral f = runST $ do
  s <- UM.replicate ((sw + 1) * (sh + 1)) 0
  forM_ [0 .. sh - 1] $ \v -> do
    let go !row u = when (u < sw) $ do
          let row' = row + f u v
          above <- UM.read s (v * (sw + 1) + u + 1)
          UM.write s ((v + 1) * (sw + 1) + u + 1) (above + row')
          go row' (u + 1)
    go 0 0
  U.freeze s

boxSum :: U.Vector Double -> Int -> Int -> Int -> Int -> Double
boxSum s u0 v0 u1 v1 = s U.! ((v1 + 1) * (sw + 1) + u1 + 1) - s U.! (v0 * (sw + 1) + u1 + 1) - s U.! ((v1 + 1) * (sw + 1) + u0) + s U.! (v0 * (sw + 1) + u0)

-- ★ ブロックマッチング：視差 d ごとに |L(u, v) − R(u − d, v)| の画像を作り、積分画像でブロックの合計（SAD）を一気に求める
blockMatch :: U.Vector Double -> U.Vector Double -> Int -> Bool -> U.Vector Double
blockMatch l r rad sub =
  let n = sw * sh
      inner i = let (v, u) = i `divMod` sw in v >= rad && v < sh - rad && u >= rad && u < sw - rad
      costOf d = let s = integral (\u v -> if u - d >= 0 then abs (l U.! (v * sw + u) - r U.! (v * sw + u - d)) else 1)
                 in U.generate n (\i -> if inner i then let (v, u) = i `divMod` sw in boxSum s (u - rad) (v - rad) (u + rad) (v + rad) else 0)
      costs = V.generate (dmax + 1) costOf
      pickBest i = if not (inner i) then -1
                   else fst (foldl' (\(bd, bc) d -> let c = (costs V.! d) U.! i in if c < bc then (i2d d, c) else (bd, bc)) (-1, 1 / 0) [0 .. dmax])
      best = U.generate n pickBest
      refine i d                                -- 前後の SAD に放物線を当てはめて、小数の視差に
        | d <= 0 || d >= i2d dmax = d
        | otherwise = let di = round d :: Int
                          a = (costs V.! (di - 1)) U.! i
                          b = (costs V.! di) U.! i
                          c = (costs V.! (di + 1)) U.! i
                          den = a - 2 * b + c
                      in if den > 1e-12 then d + clampv ((a - c) / (2 * den)) (-0.5) 0.5 else d
  in if sub then U.imap refine best else best

rebuild :: World -> World
rebuild w =
  let b = wBase w
      pr = renderPair b (wNoise w) 7
      disp = blockMatch (prL pr) (prR pr) (wBlockR w) (wSub w)
      gray v = let g = 255 * f2 (clampv v 0 1) in (g, g, g)
      at2 vec u v = vec U.! (v * sw + u)
      dispCol u v = let d = at2 disp u v in if d < 0 then (0, 0, 0) else depthCol (1 - d / 14)
      errCol u v = let d = at2 disp u v
                       z = if d > 0 then (sf * b) / d else 1 / 0
                       zt = at2 (prZ pr) u v
                       err = if d < 0 then 0 else abs (min z 30 - zt) / zt
                   in if d < 0 then (0, 0, 0) else mixCol panelc coral (f2 (clampv (err * 4) 0 1))
      okOf bd = let idx = [ i | i <- [0 .. sw * sh - 1], prOb pr U.! i == bId bd, disp U.! i >= 0 ]
                    nn = length idx
                    ok = length [ () | i <- idx, abs (disp U.! i - (sf * b) / bz bd) < 0.5 ]
                in "z = " ++ jsNum (bz bd) ++ " m board: " ++ show (if nn > 0 then jsRound ((100 * i2d ok) / i2d nn) else 0) ++ "%"
  in w { wPair = pr, wDisp = disp
       , wPics = [pixPic sw sh (\u v -> gray (at2 (prL pr) u v)), pixPic sw sh (\u v -> gray (at2 (prR pr) u v)), pixPic sw sh dispCol, pixPic sw sh errCol]
       , wOkLine = "Share within +-0.5 px:   " ++ joinWith "   " (map okOf boards) }

-- ---- 描く
draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Two eyes for depth: block matching gives disparity d, depth z = f B / d"
      ("Up/Down block " ++ show bs ++ "x" ++ show bs ++ "   Left/Right baseline B = " ++ fmtN b 2 ++ " m   N image noise " ++ fmtN (wNoise w) 2
       ++ "   Space sub-pixel disparity " ++ (if wSub w then "ON" else "OFF") ++ "   mouse on the disparity map = numbers")
  , Pictures [ placePix x y iwd ihd sw sh p | (p, (x, y)) <- zip (wPics w) [(x1, y1), (x2, y1), (x1, y2), (x2, y2)] ]
  , note "Left camera" x1 (y1 - 8) ink 14
  , note "Right camera (B to the right: near boards shift left)" x2 (y1 - 8) ink 14
  , note "Disparity map (magenta = large = near)" x1 (y2 - 8) mag 14
  , note "Depth error (bright coral = large)" x2 (y2 - 8) coral 14
  , hover
  , note (wOkLine w) x1 (y2 + ihd + 56) dimc 14
  -- ---- 右はし：z = fB/d のグラフ
  , if gxr < envW env - 200 then graphPart else Blank
  , drawSelfTest env (wTest w) ]
  where
    b = wBase w
    rad = wBlockR w
    bs = 2 * rad + 1
    sc = min 2.2 ((envW env - 120) / (2 * i2f sw))
    iwd = i2f sw * sc
    ihd = i2f sh * sc
    x1 = 30
    y1 = 112
    x2 = x1 + iwd + 30
    y2 = y1 + ihd + 40
    (mx, my) = mouseP env
    mu = floor ((mx - x1) / sc) :: Int
    mv = floor ((my - y2) / sc) :: Int
    blockBox x y u = frameTL 1.5 (x + i2f (u - rad) * sc) (y + i2f (mv - rad) * sc) (i2f bs * sc) (i2f bs * sc)
    hover
      | mu >= 0 && mu < sw && mv >= 0 && mv < sh =
          let i = mv * sw + mu
              d = wDisp w U.! i
              zt = prZ (wPair w) U.! i
              info = if d < 0 then "Edge pixels are skipped (the block would stick out)"
                     else "pixel (" ++ show mu ++ ", " ++ show mv ++ ")   disparity d = " ++ fmtN d 2 ++ "   estimated z = " ++ fmtN ((sf * b) / d) 2 ++ " m   true " ++ fmtN zt 2 ++ " m"
          in Pictures [ Color (col ink) (Pictures [blockBox x1 y2 mu, blockBox x1 y1 mu])
                      , if d > 0 then Color (col amb) (frameTL 1.5 (x2 + f2 (i2d mu - d - i2d rad) * sc) (y1 + i2f (mv - rad) * sc) (i2f bs * sc) (i2f bs * sc)) else Blank
                      , note info x1 (y2 + ihd + 26) amb 15 ]
      | otherwise = note "Put the mouse on the disparity map to see the numbers" x1 (y2 + ihd + 26) amb 15
    gxr = x2 + iwd + 70
    g = G gxr 140 (envW env - gxr - 40) 260 0 (i2d dmax) 0 15
    fb = sf * b
    tw = envW env - gxr - 20
    graphPart = Pictures
      [ plotAxes g "disparity d (px)" "depth z = f B / d (m)" [0, 10, 20, 30, 40] [0, 5, 10, 15]
      , Color (col lid) (polyline 2.5 [ (gX g d, gY g (fb / d)) | k <- [0 .. 156 :: Int], let d = 1 + 0.25 * i2d k ])
      , Pictures [ let d = fb / z in Pictures
                     [ Color (colA 160 amb) (lineW 1 (gX g (d - 1), gY g (fb / max 0.3 (d - 1))) (gX g (d + 1), gY g (fb / (d + 1))))
                     , Color (col amb) (circleAt (gX g d) (gY g z) 7) ]
                 | z <- [2, 3, 4, 12] ]
      , Pictures [ note ln gxr (gy g + gh g + 50 + 19 * i2f i) dimc 14 | (i, ln) <- zip [0 :: Int ..] (wrapText tw 14 "Yellow lines = range of z when d is off by 1 px") ]
      , note ("Wall (12 m): " ++ fmtN (fb / (fb / 12 + 1)) 1 ++ " - " ++ fmtN (fb / max 0.01 (fb / 12 - 1)) 1 ++ " m") gxr (gy g + gh g + 96) dimc 14
      , note ("Board (2 m): " ++ fmtN (fb / (fb / 2 + 1)) 2 ++ " - " ++ fmtN (fb / (fb / 2 - 1)) 2 ++ " m") gxr (gy g + gh g + 116) dimc 14
      , Pictures [ note ln gxr (gy g + gh g + 144 + 19 * i2f i) ink 14 | (i, ln) <- zip [0 :: Int ..] (wrapText tw 14 "A larger B measures far things better") ]
      , Pictures [ note ln gxr (gy g + gh g + 184 + 19 * i2f i) dimc 14 | (i, ln) <- zip [0 :: Int ..] (wrapText tw 14 "(but the two views differ more)") ] ]

-- ---- 操作
event :: Env -> Event -> World -> IO World
event _ ev w = pure $ case ev of
  EventKey (SpecialKey KeyUp) Down _ _ -> rebuild w { wBlockR = min 7 (wBlockR w + 1) }
  EventKey (SpecialKey KeyDown) Down _ _ -> rebuild w { wBlockR = max 0 (wBlockR w - 1) }
  EventKey (SpecialKey KeyRight) Down _ _ -> rebuild w { wBase = min 0.3 (r100 (wBase w + 0.05)) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> rebuild w { wBase = max 0.05 (r100 (wBase w - 0.05)) }
  EventKey (SpecialKey KeySpace) Down _ _ -> rebuild w { wSub = not (wSub w) }
  EventKey (Char c) Down _ _
    | c `elem` "nN" -> rebuild w { wNoise = if wNoise w == 0 then 0.03 else if wNoise w == 0.03 then 0.08 else 0 }
  _ -> w
  where r100 v = i2d (jsRound (v * 100)) / 100

-- ---------- やってみよう ----------
-- 1. ブロックを 1×1 にすると視差マップはどうなる？ 15×15 では？（小さいとノイズ、大きいと境目がぼける）
-- 2. N でノイズを入れると、どの板からまちがいが増える？
-- 3. 板の左に黒い帯（視差が出ない所）ができる。右のカメラから見えない「かげ」の部分だから
-- 4. B を 0.05 にすると、壁（12 m）の深さはどれくらい信用できる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("板の上（" ++ show nIn ++ " 画素）：本当の視差でずらすと左右のブロックがぴったり一致（SAD < 1e-9）", nIn > 1000 && worstSad < 1e-9)
  , ("本当の視差から z = f·B / d で計算した深さ = 描いたときの深さ", worstZ < 1e-12)
  , ("ブロックマッチング（ノイズなし）：板の内側の " ++ show (jsRound ((100 * i2d ok) / i2d (max 1 tot))) ++ "% で整数の視差がぴったり（> 95%）", tot > 1000 && i2d ok / i2d tot > 0.95)
  , ("積分画像で求めたブロックの合計 = 1 つずつ足した合計", near (boxSum s 30 10 41 16) bsum 1e-9)
  , ("視差が 1 画素ずれたとき：壁（12 m）の深さのずれ " ++ fmtN errFar 1 ++ " m ＞ 板（2 m）の " ++ fmtN errNear 2 ++ " m の 10 倍", errFar > 10 * errNear) ]
  where
    pr = renderPair 0.2 0 1
    fB = sf * 0.2
    ob i = prOb pr U.! i
    idOf x y = let (_, _, o) = castPix 0.2 x y in o
    -- 板の上で、まわり 5×5 も同じ板の画素
    cands = [ (i, u, v, di)
            | v <- [8 .. sh - 9], u <- [8 .. sw - 9]
            , let i = v * sw + u, let idv = ob i, idv >= 1 && idv <= 3
            , let d = fB / bz (at' boards (idv - 1) (Board 0 0 0 0 1 0)), let di = round d :: Int
            , i2d u - d >= 0
            , and [ ob (i + dv * sw + du) == idv && idOf (i2d (u + du) - d) (i2d (v + dv)) == idv | dv <- [-2 .. 2], du <- [-2 .. 2] ] ]
    nIn = length cands
    worstSad = foldl' maxN 0 [ sumOf [ abs (prL pr U.! (i + dv * sw + du) - prR pr U.! (i + dv * sw + du - di)) | dv <- [-2 .. 2], du <- [-2 .. 2] ] | (i, _, _, di) <- cands ]
    worstZ = foldl' maxN 0 [ abs (fB / i2d di - prZ pr U.! i) | (i, _, _, di) <- cands ]
    est = blockMatch (prL pr) (prR pr) 2 False
    hits = [ est U.! i == d
           | i <- [0 .. sw * sh - 1], let idv = ob i, idv >= 1 && idv <= 3, est U.! i >= 0
           , let (v, u) = i `divMod` sw, let d = fB / bz (at' boards (idv - 1) (Board 0 0 0 0 1 0))
           , and [ ob (v * sw + max 0 (min (sw - 1) (u + du))) == idv | du <- [-3 .. 3] ]
           , i2d u - d - 3 >= 0, idOf (i2d u - d) (i2d v) == idv ]
    tot = length hits
    ok = length (filter id hits)
    img = withSeed 720 (U.fromList <$> replicateR (sw * sh) rnd)
    s = integral (\u v -> img U.! (v * sw + u))
    bsum = sumOf [ img U.! (v * sw + u) | v <- [10 .. 16], u <- [30 .. 41] ]
    errFar = fB / (fB / 12 - 1) - 12
    errNear = fB / (fB / 2 - 1) - 2

-- ==================================================
-- ここから下は「空間知覚の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（点群の夜：黒い夜空に、LiDAR の緑と深さのマゼンタ）
type RGB = (Float, Float, Float)

bgc, ink, lid, mag, sky, amb, vio, coral, dimc, panelc, linec, errc :: RGB
bgc = (10, 12, 17)                            -- 背景（ほぼ黒）
ink = (236, 240, 245)                         -- 文字（白）
lid = (70, 236, 140)                          -- LiDAR の緑
mag = (226, 72, 176)                          -- 深さのマゼンタ
sky = (90, 180, 245)
amb = (250, 196, 84)
vio = (160, 132, 245)
coral = (250, 120, 100)
dimc = (140, 148, 162)
panelc = (24, 28, 37)
linec = (58, 66, 82)
errc = (255, 90, 90)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

mixCol :: RGB -> RGB -> Float -> RGB
mixCol (a0, a1, a2) (b0, b1, b2) u = (a0 + (b0 - a0) * u, a1 + (b1 - a1) * u, a2 + (b2 - a2) * u)

-- ★ 深さの色：近い = マゼンタ → 紫 → 青 → 遠い = 緑（u = 0〜1）
depthStops :: [RGB]
depthStops = [(255, 80, 190), (170, 90, 245), (70, 150, 245), (50, 210, 190), (90, 240, 120)]

depthCol :: Double -> RGB
depthCol u0 =
  let n = length depthStops
      u = clampv u0 0 1 * i2d (n - 1)
      i = min (n - 2) (floorI u)
  in mixCol (at' depthStops i bgc) (at' depthStops (i + 1) bgc) (f2 (u - i2d i))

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

rndIn :: Double -> Double -> R Double         -- a〜b の小数
rndIn a b = do u <- rnd; pure (a + (b - a) * u)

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

-- arr !! i を x = i + xOff に。長いときは間引いて 600 点まで
drawCurve :: G -> [Double] -> RGB -> Float -> Double -> Picture
drawCurve g arr c sw xOff =
  let n = length arr
      stride = max 1 ((n + 599) `div` 600)
      pts = [ (gX g (i2d i + xOff), gY g v) | (i, v) <- zip [0 ..] arr, i `mod` stride == 0, isFin v ]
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

-- ---- 画素の道具：小さな画像を配列で計算して、拡大して描く（たくさんの点を 1 つずつ描くより速い）
-- showPix x y w h iw ih f：iw × ih の画像（f x y = その画素の色 0〜255）を、左上 (x, y)・大きさ w × h で描く
showPix :: Float -> Float -> Float -> Float -> Int -> Int -> (Int -> Int -> RGB) -> Picture
showPix x y w h iw ih f = placePix x y w h iw ih (pixPic iw ih f)

-- 画像だけ先に作っておく（データが変わったときだけ作り直して World にしまう）
pixPic :: Int -> Int -> (Int -> Int -> RGB) -> Picture
pixPic iw ih f = let q v = fromIntegral (c8 v) in pixelImage iw ih 1 (\i j -> let (r, g, b) = f i j in (q r, q g, q b))

-- 作っておいた iw × ih の画像を、左上 (x, y)・大きさ w × h で置く
placePix :: Float -> Float -> Float -> Float -> Int -> Int -> Picture -> Picture
placePix x y w h iw ih img = Translate (x + w / 2) (y + h / 2) (Scale (w / i2f iw) (negate (h / i2f ih)) img)

-- 0〜1 の明るさ（長さ iw × ih の配列）を灰色の画像で
showGray :: Float -> Float -> Float -> Float -> Int -> Int -> U.Vector Double -> Picture
showGray x y w h iw ih v = showPix x y w h iw ih (\i j -> let g = f2 (255 * (v U.! (j * iw + i))) in (g, g, g))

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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col lid else col errc)
