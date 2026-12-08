{-# OPTIONS_GHC -O2 #-}
-- ============================================
-- 86-09 見本から模様を育てる（テクスチャ合成）─ 小さな見本（24 × 24）から、大きな模様（64 × 64）を 1 画素ずつ育てる。
-- まだ色のない画素のまわり（窓）の、もう色のある画素の並びを、見本のあらゆる場所とくらべ、いちばん似ている場所（とほぼ同じくらい似ている場所の中から 1 つ）の
-- まん中の色をコピーする（エフロスとレオンの方法を小さくしたおもちゃ版）。窓が小さいと模様がくずれ、大きいと見本の形が残る。見本をそのまま並べると継ぎ目が目立つ
-- 1 静物の一部 / 2 れんが / 3 点の織物 / ← → 窓の大きさ / 静物をクリック 見本の場所 / スペース 育て直す / N 次の種 / C カメラ（1 枚取りこむ）/ S 保存（SVG）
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
import GHC.Clock (getMonotonicTime)
sw0, ow0 :: Int
sw0 = 24                                      -- ★ 見本の大きさ（画素）
ow0 = 64                                      -- ★ 育てる模様の大きさ（画素）

wins :: [Int]
wins = [3, 5, 7, 9, 11]                       -- ★ 窓の大きさの候補（奇数）

eps :: Double
eps = 0.1                                     -- ★ いちばん似ている場所の (1 + eps) 倍まで似ていれば候補にする

budget :: Double
budget = 6                                    -- ★ 1 フレームに計算してよい時間（ミリ秒）

-- 育てている途中の模様
data Synth = Synth
  { sSmp :: !Img, sSw, sOw, sWin :: !Int
  , sOut :: !Img                              -- 育てた模様（RGBA）
  , sFilled :: !(U.Vector Bool)               -- もう色がある画素
  , sOrder :: !(U.Vector (Int, Int))          -- 育てる順番（内側から外側へ）
  , sK :: !Int                                -- 次に育てる番号
  , sRs :: !Word32                            -- 候補を選ぶ乱数の状態
  , sGw :: !(U.Vector Double)                 -- 窓の中の重み（近い画素ほど重く）
  , sLast :: !(Maybe (Int, Int, Int, Int, Double, Int)) }   -- 最後に育てた画素 (x, y)、見本の場所 (u, v)、ちがいの点数、候補の数

data World = World
  { wKind, wWin, wSeed :: !Int
  , wStill  :: !Img                           -- 静物（160 × 100）
  , wCrop   :: !(Int, Int)                    -- 見本を切り取る場所
  , wSample :: !Img
  , wSyn    :: !Synth
  , wTile   :: !Img
  , wGrabAt :: !(Maybe Float)
  , wCam    :: !Cam
  , wTest   :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "86-09 Texture synthesis" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure (restart world0 { wTest = selfTest })
  , skStep  = step
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = let st = makeStill 14 160 100 Nothing
             smp = U.empty
         in World 2 2 14 st (8, 72) smp (makeSynth (U.replicate (4 * sw0 * sw0) 0) sw0 ow0 7 1) smp Nothing camNone []

-- 見本（sw0 × sw0 の RGBA）
makeSample :: Int -> Int -> Img -> (Int, Int) -> Img
makeSample kind sd still (cx0, cy0) = withSeed (sd * 31 + 7) (do
  hueB <- rnd
  jit <- fmap U.fromList (replicateR 16 rnd)
  let pix x y = case kind of
        1 -> let p = 4 * ((cy0 + y) * 160 + cx0 + x) in (byteD still p / 255, byteD still (p + 1) / 255, byteD still (p + 2) / 255)
        2 -> let row = y `div` 6
                 off = if odd row then 6 else 0
                 bx = (x + off) `div` 12
                 mortar = y `mod` 6 == 5 || (x + off) `mod` 12 == 11
             in if mortar then (0.82, 0.8, 0.76) else hsl2rgb (hueB + 0.04 * jit U.! ((row * 3 + bx) `mod` 16)) 0.45 (0.36 + 0.12 * jit U.! ((row * 5 + bx + 3) `mod` 16))
        _ -> let cx = i2d (x `mod` 8) - 3.5
                 cy = i2d (y `mod` 8) - 3.5
                 rr = hypotJs [cx, cy]
                 wv = odd ((x `div` 8) + (y `div` 8))
             in if rr < 2.2 then hsl2rgb (hueB + 0.5) 0.6 0.6
                else if wv then hsl2rgb hueB 0.3 (0.3 + 0.05 * i2d (y `mod` 2)) else hsl2rgb hueB 0.3 (0.22 + 0.05 * i2d (x `mod` 2))
  pure (imgFrom (sw0 * sw0) (\i -> let (r, g, b) = pix (i `mod` sw0) (i `div` sw0) in (jsRound (r * 255), jsRound (g * 255), jsRound (b * 255)))))

-- 育てる準備：まん中に見本の 3 × 3 を置き、残りの画素を内側から外側への順に並べる
makeSynth :: Img -> Int -> Int -> Int -> Int -> Synth
makeSynth smp sw ow win sd =
  let c = ow `div` 2
      h = win `div` 2
      ((r, r2), Rng st) = runR (do { a <- rnd; b <- rnd; pure (a, b) }) (rngOf sd)
      room = max 1 (sw - 2 * h - 4)
      sx = h + 2 + floorI (r * i2d room)
      sy = h + 2 + floorI (r2 * i2d room)
      seedPx = [ ((c + dy) * ow + c + dx, 4 * ((sy + dy) * sw + sx + dx)) | dy <- [-1 .. 1], dx <- [-1 .. 1] ]
      out = U.replicate (4 * ow * ow) 0 U.// concat [ [ (4 * o + k, smp U.! (q + k)) | k <- [0 .. 3] ] | (o, q) <- seedPx ]
      filled = U.replicate (ow * ow) False U.// [ (o, True) | (o, _) <- seedPx ]
      order = map (\(_, _, x, y) -> (x, y)) (sortBy (\(d1, a1, _, _) (d2, a2, _, _) -> compare d1 d2 <> compare a1 a2)
                [ (max (abs (x - c)) (abs (y - c)), atan2 (i2d (y - c)) (i2d (x - c)) :: Double, x, y) | y <- [0 .. ow - 1], x <- [0 .. ow - 1], not (filled U.! (y * ow + x)) ])
      sig = i2d win / 6.4
      gw = U.fromList [ exp (negate (i2d (dx * dx + dy * dy)) / (2 * sig * sig)) | dy <- [-h .. h], dx <- [-h .. h] ]   -- 近い画素ほど重く
  in Synth smp sw ow win out filled (U.fromList order) 0 st gw Nothing

-- 次の 1 画素を育てる
synthOne :: Synth -> Synth
synthOne s
  | sK s >= U.length (sOrder s) = s
  | otherwise =
      let (x, y) = sOrder s U.! sK s
          h = sWin s `div` 2
          sw = sSw s
          ow = sOw s
          smp = sSmp s
          nb = [ (dx, dy, sGw s U.! ((dy + h) * sWin s + dx + h), byteD (sOut s) q, byteD (sOut s) (q + 1), byteD (sOut s) (q + 2))
               | dy <- [-h .. h], dx <- [-h .. h], let xx = x + dx, let yy = y + dy
               , not (xx < 0 || yy < 0 || xx >= ow || yy >= ow), sFilled s U.! (yy * ow + xx), let q = 4 * (yy * ow + xx) ]
          ws = foldl' (\a (_, _, g, _, _, _) -> a + g) 0 nb
          wsum = if ws == 0 then 1 else ws
          score u v = foldl' (\d (dx, dy, g, r, gg, b) -> let q = 4 * ((v + dy) * sw + u + dx)
                                                              e0 = byteD smp q - r
                                                              e1 = byteD smp (q + 1) - gg
                                                              e2 = byteD smp (q + 2) - b
                                                          in d + g * (e0 * e0 + e1 * e1 + e2 * e2)) 0 nb / wsum
          cand = [ (score u v, u, v) | v <- [h .. sw - h - 1], u <- [h .. sw - h - 1] ]   -- 窓がはみ出さない見本の場所を全部ためす
          best = foldl' (\m (d, _, _) -> min m d) (1 / 0) cand
          ok = [ e | e@(d, _, _) <- cand, d <= best * (1 + eps) + 1e-9 ]
          (pick, Rng rs) = runR (rndInt (length ok)) (Rng (sRs s))
          (_, pu, pv) = at' ok pick (0, h, h)
          q = 4 * (pv * sw + pu)
          o = y * ow + x
      in s { sOut = sOut s U.// [(4 * o, smp U.! q), (4 * o + 1, smp U.! (q + 1)), (4 * o + 2, smp U.! (q + 2)), (4 * o + 3, 255)]
           , sFilled = sFilled s U.// [(o, True)], sK = sK s + 1, sRs = rs
           , sLast = Just (x, y, pu, pv, best, length ok) }

synthAll :: Synth -> Synth
synthAll s = if sK s >= U.length (sOrder s) then s else synthAll (synthOne s)

-- くらべる用：見本の t × t の四角を、でたらめな場所から取ってきて並べるだけ
randomTiles :: Img -> Int -> Int -> Int -> Int -> Img
randomTiles smp sw ow t sd =
  let blocks = withSeed sd (mapM (\(bx, by) -> do { u <- rndInt (sw - t + 1); v <- rndInt (sw - t + 1); pure ((bx, by), (u, v)) })
                                 [ (bx, by) | by <- [0, t .. ow - 1], bx <- [0, t .. ow - 1] ])
      at = U.fromList [ (u, v) | (_, (u, v)) <- blocks ]
      nbx = (ow + t - 1) `div` t
  in U.generate (4 * ow * ow) (\k -> let (i, c) = k `divMod` 4
                                         (y, x) = i `divMod` ow
                                         (u, v) = at U.! ((y `div` t) * nbx + x `div` t)
                                     in smp U.! (4 * ((v + y `mod` t) * sw + u + x `mod` t) + c))

restart :: World -> World
restart w =
  let smp = makeSample (wKind w) (wSeed w) (wStill w) (wCrop w)
  in w { wSample = smp, wSyn = makeSynth smp sw0 ow0 (at' wins (wWin w) 7) (wSeed w * 101 + wWin w), wTile = randomTiles smp sw0 ow0 8 (wSeed w) }

step :: Env -> Float -> World -> IO World
step env _ w0 = do
  w <- case wGrabAt w0 of
         Just t | envTime env >= t -> do
           live <- camGrab (wCam w0)
           pure (maybe w0 { wGrabAt = Nothing } (\px -> restart w0 { wStill = px, wGrabAt = Nothing }) live)
         _ -> pure w0
  t0 <- getMonotonicTime
  let grow s = if sK s >= U.length (sOrder s) then pure s else do
        t <- getMonotonicTime
        if (t - t0) * 1000 >= budget then pure s else let s' = synthOne s in sK s' `seq` grow s'
  syn <- grow (wSyn w)
  pure w { wSyn = syn }

draw :: Env -> World -> Picture
draw env w = view env
  ([ hudTitle env "Texture synthesis: copy, pixel by pixel, the colour whose neighbourhood matches best"
       "1 still-life patch   2 bricks   3 dotted weave   <- -> window size   click the still life: sample place   Space regrow   N next seed   C camera   S save"
   , showRGBA sw0 sw0 (wSample w) sx sy (i2f sw0 * z) (i2f sw0 * z), frameBox sx sy (i2f sw0 * z) (i2f sw0 * z) linec
   , note ("Sample " ++ show sw0 ++ " x " ++ show sw0) sx (sy - 10) ink 14
   , showRGBA ow0 ow0 (sOut syn) ox oy (i2f ow0 * z) (i2f ow0 * z), frameBox ox oy (i2f ow0 * z) (i2f ow0 * z) cyanc
   , note ("Grown texture " ++ show ow0 ++ " x " ++ show ow0 ++ " (" ++ show (jsRound (100 * i2d (sK syn) / i2d (max 1 total))) ++ "%)") ox (oy - 10) cyanc 14 ]
   ++ (case sLast syn of
         Just (lx, ly, lu, lv, _, _) | sK syn < total ->
           [ Color (col redc) (frameTL 2 (ox + i2f (lx - h) * z) (oy + i2f (ly - h) * z) (i2f (sWin syn) * z) (i2f (sWin syn) * z))
           , Color (col ambr) (frameTL 2 (sx + i2f (lu - h) * z) (sy + i2f (lv - h) * z) (i2f (sWin syn) * z) (i2f (sWin syn) * z)) ]
         _ -> [])
   ++ (if wKind w == 1
         then [ showRGBA 160 100 (wStill w) sx 420 160 100, frameBox sx 420 160 100 linec
              , Color (col ambr) (frameTL 1.5 (sx + i2f (fst (wCrop w))) (420 + i2f (snd (wCrop w))) (i2f sw0) (i2f sw0))
              , note "Click here to pick the sample" sx 540 dimc 14 ]
         else [])
   ++ [ showRGBA ow0 ow0 (wTile w) rx oy 256 256, frameBox rx oy 256 256 linec
      , note "Compare: random 8 x 8 blocks" rx (oy - 10) dimc 14
      , note "-> the seams show" rx (oy + 274) dimc 14
      , note ("Window " ++ show (sWin syn) ++ " x " ++ show (sWin syn) ++ "   " ++ show ((sw0 - 2 * h) * (sw0 - 2 * h)) ++ " sample places compared") rx y0 ink 15
      , case sLast syn of
          Just (lx, ly, lu, lv, _, nc) -> note ("Now (" ++ show lx ++ ", " ++ show ly ++ ") <- sample (" ++ show lu ++ ", " ++ show lv ++ ")  " ++ show nc ++ " candidates") rx (y0 + 26) ambr 14
          Nothing -> Blank ]
   ++ [ note s rx (y0 + 60 + i2f i * 22) dimc 14
      | (i, s) <- zip [0 :: Int ..] [ "1. Look at the pixels in the red window that already have colour"
                                    , "2. Slide the same window over every place in the sample and add"
                                    , "   up squared colour differences, nearer pixels weigh more"
                                    , "3. Pick one place within " ++ jsNum (1 + eps) ++ " x the smallest score and"
                                    , "   copy its centre colour (every colour exists in the sample)"
                                    , "4. Repeat for every pixel, from the inside out" ] ]
   ++ [ note "Small window -> the pattern falls apart; large -> sample shapes survive" rx (y0 + 200) cyanc 14
      , drawSelfTest env (wTest w) ])
  where
    syn = wSyn w
    z = 6
    sx = 40
    sy = 120
    ox = 260
    oy = 120
    rx = ox + i2f ow0 * z + 40
    y0 = 440
    h = sWin syn `div` 2
    total = U.length (sOrder syn)

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (MouseButton LeftButton) Down _ pos ->
    let (mx, my) = toP5 env pos
    in pure (if wKind w == 1 && mx > 40 && mx < 200 && my > 420 && my < 520
               then restart w { wCrop = (max 0 (min (160 - sw0) (floor (mx - 40 - i2f sw0 / 2))), max 0 (min (100 - sw0) (floor (my - 420 - i2f sw0 / 2)))) }
               else w)
  EventKey (SpecialKey KeyRight) Down _ _ -> pure (restart w { wWin = min (length wins - 1) (wWin w + 1) })
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure (restart w { wWin = max 0 (wWin w - 1) })
  EventKey (SpecialKey KeySpace) Down _ _ -> pure (restart w)
  EventKey (Char c) Down _ _
    | c >= '1' && c <= '3' -> pure (restart w { wKind = fromEnum c - fromEnum '0' })
    | c == 'n' || c == 'N' -> pure (restart w { wSeed = wSeed w + 1, wStill = makeStill (wSeed w + 1) 160 100 Nothing })
    | c == 'c' || c == 'C' -> do
        cam <- camToggle 160 100 (wCam w)
        pure (restart w { wCam = cam, wKind = 1, wGrabAt = Just (envTime env + 1.5) })
    | c == 's' || c == 'S' -> saveSvg "texture_synthesis" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 2 のれんがで、窓を 3 と 11 でくらべよう。れんがの形が残るのはどっち？
-- 2. 静物のいろいろな場所をクリックして見本にしよう。しまの布の所はうまく育つ？
-- 3. ★ eps を 0 にすると（いつもいちばん似ている所だけ）、模様はどうなる？
-- 4. 右の「でたらめに並べただけ」と、育てた模様の継ぎ目をくらべよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let sw = 12
      smp = imgFrom (sw * sw) (\i -> if odd ((i `mod` sw) `div` 2) then (220, 120, 60) else (30, 40, 60))   -- 2 色のしま（2 画素ずつ）の見本
      a = synthAll (makeSynth smp sw 14 5 3)
      b = synthAll (makeSynth smp sw 14 5 3)
      colorsOf px n = Data.List.nub (Data.List.sort [ rgbKey px i | i <- [0 .. n - 1] ])
      cs = colorsOf smp (sw * sw)
      co = colorsOf (sOut a) 196
      out = sOut a
      okStripe = and [ (same || prev) && not (out U.! (q - 4 * 14) /= r && y > 2)
                     | y <- [2 .. 11], x <- [2 .. 11], let q = 4 * (y * 14 + x), let r = out U.! q
                     , let same = out U.! (q + 4) == r, let prev = out U.! (q - 4) == r ]
      st = makeStill 9 40 30 Nothing
      sm2 = U.concat [ U.slice (4 * ((8 + y) * 40 + 10 + x)) 4 st | y <- [0 .. 15], x <- [0 .. 15] ]
      cS = synthAll (makeSynth sm2 16 10 5 4)
      c2 = colorsOf sm2 256
      o2 = colorsOf (sOut cS) 100
      d = synthOne (makeSynth sm2 16 10 5 4)
  in [ ("全部の画素が育った（14 × 14 = 196 画素）", U.and (sFilled a) && sK a == U.length (sOrder a))
     , ("育てた模様の色はどれも見本にある色（2 色のしま → 出てくる色も 2 色）", all (`elem` cs) co && length co == 2)
     , ("同じ種なら同じ模様が育つ（指紋が一致）", hashBytes (sOut a) == hashBytes (sOut b))
     , ("しまの見本から育てた模様もしま（縦にそろい、横には 1 画素だけの線がない）", okStripe)
     , ("静物から切り取った見本でも、色はどれも見本にある色（" ++ show (length o2) ++ " 色、見本は " ++ show (length c2) ++ " 色）", all (`elem` c2) o2 && length o2 > 3)
     , ("最初の 1 画素：まわりは見本からコピーした並びなので、ちがい 0 の場所が見つかる", maybe False (\(_, _, _, _, best, _) -> best == 0) (sLast d)) ]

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
