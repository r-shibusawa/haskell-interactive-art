-- ============================================
-- 79-15 カメラで線を見つける 📷 ─ カメラ画像の明るい線（白い紙のテープや、紙にかいた太い線など）を、直線として見つける
-- ① 明るさの変わり目（エッジ）をソーベルフィルタで探す → ② ハフ変換：エッジの点ごとに「その点を通る直線 (θ, ρ)」全部に 1 票ずつ入れる
-- ③ 票がいちばん集まった 2 本 = 左右の線。2 本のまん中 = 車線のまん中 → 右下の小さな車が、その線に沿って純追従法（01）で走る
-- カメラが使えないときは、合成した道路の画像で動く。画面の下 6 割だけを見る（上は空や遠く）
-- 操作：C カメラ ⇔ 合成の道路 / ↑↓ エッジのしきい値 / ← → 合成の道路の向き / S 画像を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
{-# OPTIONS_GHC -O2 #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortBy)
import Data.Ord (comparing)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import qualified Data.ByteString as B
import qualified Data.ByteString.Unsafe as BU
iw, ih, nth :: Int
iw = 160                                      -- ★ 調べる画像の大きさ（画素）
ih = 120
nth = 90                                      -- ★ 角度 θ の区切り（2° ごと）

roiTop :: Double
roiTop = 0.4                                  -- ★ 画像の上から 4 割は見ない

thList :: [Double]
thList = [0.15, 0.25, 0.4, 0.6]               -- ★ エッジのしきい値（明るさの変化、0〜1）

rhoMax, nrho :: Int
rhoMax = ceilI (hypot (i2d iw) (i2d ih))      -- ρ の最大（200）
nrho = 2 * rhoMax + 1

type Img = U.Vector Double                    -- 明るさ（0〜1）の配列。(x, y) は y * iw + x 番目

-- 見つけた線：x cos θ + y sin θ = ρ、票の数、θ の番号 k
data Peak = Peak { pkTh, pkRho :: !Double, pkVotes, pkK :: !Int }

-- 車線：下でのまん中のずれ（−1〜1）、向き、まん中の線の下と上の点
data Lane = Lane { lnOff, lnHead, lnXb, lnXt, lnYb, lnYt :: !Double }

data World = World
  { wCam     :: Maybe Camera
  , wUseCam  :: !Bool
  , wLive    :: !Bool                         -- いま本物のカメラ画像を使っているか
  , wThSel   :: !Int
  , wCurve   :: !Double                       -- 合成の道路の向き
  , wGray, wEdge :: !Img
  , wAcc     :: !(U.Vector Int)               -- ハフの票（k · nrho + r 番目）
  , wN       :: !Int                          -- エッジの点の数
  , wLines   :: [Peak]
  , wLane    :: Maybe Lane
  , wMy, wMth, wMdl :: !Double                -- 小さな車：横の位置・向き・前輪の角度
  , wTrail   :: [Double]
  , wTest    :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "79-15 Webcam lane detection" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      cam <- startCamera iw ih
      pure world0 { wCam = Just cam, wTest = selfTest }
  , skStep  = step
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World Nothing True False 1 0 (U.replicate (iw * ih) 0) (U.replicate (iw * ih) 0) (U.replicate (nth * nrho) 0) 0 [] Nothing 0 0 0 [] []

-- ---- 画像の道具（ただの数の配列）
-- 合成の道路：暗い路面に、遠くで近づく 2 本の白い線（少しゆれる）+ ノイズ
synthRoad :: Double -> Double -> Img
synthRoad t curve = U.generate (iw * ih) $ \p ->
  let (y, x) = p `divMod` iw
      xd = i2d x
      yd = i2d y
      hx = i2d iw / 2 + 18 * sin (t * 0.6) + curve * 30
      hy = i2d ih * 0.35
      v0 = if yd < hy then 0.55 + 0.2 * (1 - yd / hy) else 0.22
      u = (yd - hy) / (i2d ih - hy)
      v = if yd >= hy && any (\side -> abs (xd - (hx + side * u * 70)) < 0.6 + 2.4 * u) [-1, 1] then 0.92 else v0
  in clampv (v + 0.04 * sin (xd * 12.9898 + yd * 78.233 + t * 3)) 0 1

-- エッジの強さ（となりの明るさの差。横と縦をまとめた大きさ）
sobel :: Img -> Img
sobel g = U.generate (iw * ih) $ \p ->
  let (y, x) = p `divMod` iw
      q dx dy = U.unsafeIndex g ((y + dy) * iw + x + dx)
      gxv = (q 1 (-1) + 2 * q 1 0 + q 1 1) - (q (-1) (-1) + 2 * q (-1) 0 + q (-1) 1)
      gyv = (q (-1) 1 + 2 * q 0 1 + q 1 1) - (q (-1) (-1) + 2 * q 0 (-1) + q 1 (-1))
  in if y < 1 || y >= ih - 1 || x < 1 || x >= iw - 1 then 0 else hypot gxv gyv / 4

cosT, sinT :: U.Vector Double
cosT = U.generate nth (\k -> cos (pi * i2d k / i2d nth))
sinT = U.generate nth (\k -> sin (pi * i2d k / i2d nth))

-- ハフ変換：x cos θ + y sin θ = ρ。エッジの点ごとに、全部の θ について ρ の箱に 1 票 → (票, エッジの点の数)
hough :: Img -> Double -> (U.Vector Int, Int)
hough e th = runST $ do
  acc <- UM.replicate (nth * nrho) 0
  let y0 = floorI (i2d ih * roiTop)
      go !p !n
        | p >= iw * ih = pure n
        | U.unsafeIndex e p < th = go (p + 1) n
        | otherwise = do
            let (y, x) = p `divMod` iw
                xd = i2d x
                yd = i2d y
            forM_ [0 .. nth - 1] $ \k -> do
              let r = jsRound (xd * U.unsafeIndex cosT k + yd * U.unsafeIndex sinT k) + rhoMax
              UM.unsafeModify acc (+ 1) (k * nrho + r)
            go (p + 1) (n + 1)
  n <- go (y0 * iw) 0
  a <- U.unsafeFreeze acc
  pure (a, n)

-- 票の多い箱を順に取る。取ったまわり（θ ± 8 個、ρ ± 12）は消す。横向きの線（θ ≒ 90°）は使わない
peaks :: U.Vector Int -> Int -> [Peak]
peaks acc0 want = go acc0 want
  where
    go a q
      | q <= 0 = []
      | otherwise =
          let (best, bv) = foldl' (\(bb, bvv) i -> let v = U.unsafeIndex a i in if v > bvv then (i, v) else (bb, bvv)) (-1, 4)
                             [ k * nrho + r | k <- [0 .. nth - 1], abs (i2d k - i2d nth / 2) >= 12, r <- [0 .. nrho - 1] ]
              k0 = best `div` nrho
              r0 = best `mod` nrho
              cleared = a U.// [ (kk * nrho + rr, 0) | k <- [k0 - 8 .. k0 + 8], r <- [r0 - 12 .. r0 + 12]
                                                     , let kk = (k + nth) `mod` nth
                                                     , let rr = if k < 0 || k >= nth then 2 * rhoMax - r else r
                                                     , rr >= 0 && rr < nrho ]
          in if best < 0 then [] else Peak (pi * i2d k0 / i2d nth) (i2d (r0 - rhoMax)) bv k0 : go cleared (q - 1)

xAtY :: Peak -> Double -> Double
xAtY l y = let c = cos (pkTh l); s = sin (pkTh l) in if abs c < 1e-6 then 0 / 0 else (pkRho l - y * s) / c

-- 2 本の線 → まん中のずれ（画像の下での、まん中からの割合）と向き
laneOf :: [Peak] -> Maybe Lane
laneOf ls = case ls of
  (a : b : _) ->
    let yb = i2d ih - 1
        yt = i2d ih * 0.55
        xb = (xAtY a yb + xAtY b yb) / 2
        xt = (xAtY a yt + xAtY b yt) / 2
    in if not (isFin xb) || not (isFin xt) then Nothing
       else Just (Lane ((xb - i2d iw / 2) / (i2d iw / 2)) (atan2 (xt - xb) (yb - yt)) xb xt yb yt)
  _ -> Nothing

-- カメラ（左右反転ずみの iw × ih の RGB）→ 明るさ（0〜1）
camGray15 :: B.ByteString -> Maybe Img
camGray15 f = if B.length f < iw * ih * 3 then Nothing else Just $ U.generate (iw * ih) $ \p ->
  let g k = fromIntegral (BU.unsafeIndex f (3 * p + k)) :: Double
  in (0.3 * g 0 + 0.59 * g 1 + 0.11 * g 2) / 255

step :: Env -> Float -> World -> IO World
step env _ w0 = do
  (live, fr) <- case wCam w0 of
    Just c -> do { l <- camLive c; f <- if l && wUseCam w0 then cameraFrame c else pure B.empty; pure (l, f) }
    Nothing -> pure (False, B.empty)
  let src = if live && wUseCam w0 then camGray15 fr else Nothing
      th = at' thList (wThSel w0) 0.25
      gray = maybe (synthRoad (realToFrac (envTime env)) (wCurve w0)) id src
      edge = sobel gray
      (acc, n) = hough edge th
      ls = peaks acc 2
      lane = laneOf ls
      -- 小さな車：見つけた車線のまん中（ずれと向き）を道として、純追従法で追う
      tx = maybe (wMy w0) (\l -> negate (lnOff l) * 3) lane           -- 画像の右 = 車の右（上から見た図では下）
      th2 = maybe 0 (\l -> negate (clampv (lnHead l) (-0.6) 0.6)) lane
      ldm = 6
      gyy = tx + tan th2 * ldm - wMy w0
      alpha = atan2 gyy ldm - wMth w0                                 -- 車から見て ldm 先の目標
      dl = clampv (ppAngle wbase alpha (hypot ldm gyy)) (negate dmax) dmax
      mth = clampv (wMth w0 + 8 / 60 * tan dl / wbase) (-1) 1
      my = clampv (wMy w0 + 8 / 60 * sin mth) (-4) 4
  pure w0 { wLive = maybe False (const True) src, wGray = gray, wEdge = edge, wAcc = acc, wN = n, wLines = ls, wLane = lane
          , wMdl = dl, wMth = mth, wMy = my, wTrail = pushCap 200 my (wTrail w0) }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Webcam lane lines: edges (Sobel) -> Hough transform -> drive between the 2 lines"
      ("C " ++ (if wLive w then "camera" else if wUseCam w then "camera (waiting... showing the synthetic road)" else "synthetic road")
       ++ "   ^v edge threshold (now " ++ jsNum th ++ ")   <- -> synthetic road direction   S save (SVG)")
  -- ---- 左：画像と見つけた線
  , Translate (ox + i2f iw * s / 2) (oy + i2f ih * s / 2) (Scale 1 (-1) (pixelImage iw ih s (\x y -> let v = q8 (U.unsafeIndex (wGray w) (y * iw + x) * 255) in (v, v, v))))
  , Color (makeColorI 0 0 0 90) (rectTL ox oy (i2f iw * s) (i2f ih * f2 roiTop * s))
  , note "ignored (top 40%)" (ox + 10) (oy + 22) ink 14
  , insetDraw ox oy (i2f iw * s) (i2f ih * s) $ Pictures $
      [ Color (col c) (lineW 4 (ox + f2 (xAtY l y0) * s, oy + f2 y0 * s) (ox + f2 (xAtY l y1) * s, oy + f2 y1 * s))
      | (l, c) <- zip (wLines w) [laney, headc], let y0 = i2d ih * roiTop, let y1 = i2d ih ]
      ++ [ maybe Blank (\ln -> Color (col tailr) (lineW 3 (ox + f2 (lnXb ln) * s, oy + f2 (lnYb ln) * s) (ox + f2 (lnXt ln) * s, oy + f2 (lnYt ln) * s))) (wLane w) ]
  , note (show (length (wLines w)) ++ " lines found   "
          ++ maybe "need 2 lines -> the car goes straight"
                   (\ln -> "red = lane center (offset at bottom " ++ fmtN (lnOff ln * 100) 0 ++ "%, heading " ++ fmtN (toDeg (lnHead ln)) 0 ++ " deg)") (wLane w))
         ox (oy + i2f ih * s + 22) ink 14
  -- ---- 右：エッジ・ハフの票・小さな車
  , note ("1. edges: " ++ show (wN w) ++ " px") rx 112 ink 14
  , Translate (rx + 100) (120 + 75) (Scale 1 (-1) (pixelImage iw ih 1.25 edgePix))
  , note "2. Hough (x theta, y rho)" (rx + 220) 112 ink 14
  , Translate (rx + 220 + 100) (120 + 75) (Scale (200 / i2f nth) (negate (150 / i2f nrho)) (pixelImage nth nrho 1 houghPix))
  , Pictures [ Color (col c) (ringAt (rx + 220 + (i2f (pkK l) + 0.5) / i2f nth * 200) (120 + f2 (pkRho l + i2d rhoMax) / i2f nrho * 150) 14 2)
             | (l, c) <- zip (wLines w) [laney, headc] ]
  , panelBox bx by bw bh
  , note "3. a small car follows the lane center (top view)" (bx + 10) (by + 20) ink 14
  , insetDraw bx (by + 26) bw (bh - 26) $ Pictures
      [ Color (col tailr) (lineW 2 (wX vw (-3), wY vw (tx - tan th2 * 3)) (wX vw 16, wY vw (tx + tan th2 * 16)))
      , wPath vw [ (negate (i2d (nt - 1 - i)) * 8 / 60, yy) | (i, yy) <- zip [0 ..] (wTrail w) ] mint 2 255
      , drawVeh vw ((vehNew (-1.35) (wMy w) (wMth w) 0 wbase) { cDl = wMdl w }) mint False ]
  , note "red = detected lane center, green = the car's trail" bx (by + bh + 20) dimc 14
  , note "Draw 2 thick lines on paper, show them, tilt it" bx (by + bh + 40) dimc 14
  , drawSelfTest env (wTest w) ]
  where
    th = at' thList (wThSel w) 0.25
    s = min ((envW env - 500) / i2f iw) ((envH env - 140) / i2f ih)
    ox = 20
    oy = 96
    rx = envW env - 460
    q8 v = fromIntegral (c8 (f2 v))
    roiStart = floorI (i2d ih * roiTop) * iw
    edgePix x y = let p = y * iw + x
                      e = U.unsafeIndex (wEdge w) p
                      on = e >= th && p >= roiStart
                      v = if on then 255 else e * 200
                  in (q8 v, if on then 210 else q8 v, if on then 60 else q8 v)
    mx = max 1 (U.foldl' max 1 (wAcc w))
    houghPix k r = let v = sqrt (i2d (U.unsafeIndex (wAcc w) (k * nrho + r)) / i2d mx) * 255 in (q8 v, q8 (v * 0.8), q8 (v * 0.3))
    bx = rx
    by = 320
    bw = 420
    bh = 240
    vw = VW (realToFrac bx + 80) (realToFrac by + realToFrac bh / 2) 22
    tx = maybe (wMy w) (\l -> negate (lnOff l) * 3) (wLane w)
    th2 = maybe 0 (\l -> negate (clampv (lnHead l) (-0.6) 0.6)) (wLane w)
    nt = length (wTrail w)

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (SpecialKey KeyUp) Down _ _ -> pure w { wThSel = min (length thList - 1) (wThSel w + 1) }
  EventKey (SpecialKey KeyDown) Down _ _ -> pure w { wThSel = max 0 (wThSel w - 1) }
  EventKey (SpecialKey KeyRight) Down _ _ -> pure w { wCurve = min 0.5 (wCurve w + 0.25) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure w { wCurve = max (-0.5) (wCurve w - 0.25) }
  EventKey (Char c) Down _ _
    | c == 'c' || c == 'C' -> pure w { wUseCam = not (wUseCam w) && maybe False (const True) (wCam w) }
    | c == 's' || c == 'S' -> do { saveSvg "lane_detection" env (draw env w); pure w }
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. ↑↓ でしきい値を変えよう。低すぎると何が起きる？ 高すぎると？
-- 2. ハフの票の図で、明るい点 2 つ（○）は何を表している？ 線を傾けると、点はどちらへ動く？
-- 3. カメラ（C）で、ノートの罫線や机のふちを映すと、どれを「車線」とまちがえる？
-- 4. nth を 30 にすると（6° ごと）、見つける線はどう変わる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let g = U.generate (iw * ih) (\p -> if p `mod` iw >= 70 then 1 else 0)
      e = sobel g
      best = foldl' (\b x -> if e U.! (60 * iw + x) > e U.! (60 * iw + b) then x else b) 0 [1 .. iw - 2]
      l = U.generate (iw * ih) (\p -> let (y, x) = p `divMod` iw in if abs (i2d x - (30 + 0.6 * i2d y)) < 1.5 then 1 else 0)
      (hacc, hn) = hough (sobel l) 0.3
      pk = peaks hacc 1
      thT = atan2 (-0.6) 1 + pi                -- x − 0.6 y = 30 を x cos θ + y sin θ = ρ（0 ≦ θ < π）の形に
      rhoT = -30 / hypot 1 0.6
      tot = U.sum hacc
      sr = synthRoad 0 0
      ln = peaks (fst (hough (sobel sr) (at' thList 1 0))) 2
      lane = laneOf ln
      truth = (i2d iw / 2 - i2d iw / 2) / (i2d iw / 2)
      (zacc, zn) = hough (sobel (U.replicate (iw * ih) 0.5)) 0.2
  in [ ("ソーベル：明るさが変わる所（x = 69〜70）でエッジがいちばん強い", best == 69 || best == 70)
     , ("ハフ：直線 x = 30 + 0.6 y の (θ, ρ) を 1 つの区切り（2°・数画素）の差で見つける", case pk of
          (p : _) -> abs (pkTh p - thT) <= pi / i2d nth * 1.5 && abs (pkRho p - rhoT) <= 4
          [] -> False)
     , ("票の合計 = エッジの点の数 × θ の区切りの数（どの点も θ ごとに 1 票）", tot == hn * nth && hn > 0)
     , ("合成の道路（まん中）で 2 本見つかり、まん中のずれ < 8%", length ln == 2 && maybe False (\la -> abs (lnOff la - truth) < 0.08) lane)
     , ("何も映っていない画像：エッジ 0 個、線 0 本、数がこわれない", zn == 0 && null (peaks zacc 2) && maybe True (const False) (laneOf [])) ]

-- ==================================================
-- ここから下は「自動運転の道具」（中身は読まなくても OK。消さないでね）
-- 画面の座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 地面の座標はメートルで y は上が +（wX, wY で画面へ）
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（夜の高速道路：アスファルトの濃い灰色、白い文字、車線の黄色、テールランプの赤）
type RGB = (Float, Float, Float)

bgc, ink, laney, tailr, headc, mint, lilac, orng, dimc, panelc, linec, roadc, edgec, groundc :: RGB
bgc = (34, 36, 40)                            -- 背景（夜のアスファルト）
ink = (236, 236, 230)                         -- 文字（白）
laney = (246, 198, 56)                        -- 車線の黄色
tailr = (238, 70, 64)                         -- テールランプの赤
headc = (120, 196, 246)                       -- ヘッドライトの水色
mint = (120, 216, 150)
lilac = (184, 160, 240)
orng = (246, 146, 60)
dimc = (150, 152, 160)
panelc = (48, 51, 57)
linec = (84, 88, 98)
roadc = (62, 65, 71)
edgec = (214, 214, 206)
groundc = (26, 29, 32)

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

f2 :: Double -> Float                         -- 描くときの Float（NaN は 0、大きすぎる数ははさむ）
f2 v = if isFin v then realToFrac (clampv v (-1e7) 1e7) else 0

i2f :: Int -> Float
i2f = fromIntegral

i2d :: Int -> Double
i2d = fromIntegral

-- JavaScript の Math.round（.5 は大きいほうへ）と Math.floor・Math.ceil
jsRound :: Double -> Int
jsRound v = let r = floorI v in if v - i2d r >= 0.5 then r + 1 else r

floorI :: Double -> Int
floorI v = if isNaN v || isInfinite v then 0 else floor (clampv v (-1e15) 1e15)

ceilI :: Double -> Int
ceilI v = negate (floorI (negate v))

-- Math.max・Math.min と同じく NaN が混じったら NaN
maxN, minN :: Double -> Double -> Double
maxN a b = if isNaN a || isNaN b then 0 / 0 else max a b
minN a b = if isNaN a || isNaN b then 0 / 0 else min a b

-- JavaScript の a % b（割った余り。符号は a と同じ。丸めの誤差なしで計算）
jsMod :: Double -> Double -> Double
jsMod a b
  | not (isFin a) || isNaN b || b == 0 = 0 / 0
  | isInfinite b = a
  | abs a < abs b = a
  | abs a < 2 * abs b = if a > 0 then a - abs b else a + abs b      -- ちょうど引ける（丸めなし）
  | otherwise = let ra = toRational a
                    rb = toRational b
                    q = truncate (ra / rb) :: Integer
                in fromRational (ra - rb * fromIntegral q)

-- 角度を −π〜π に（p5.js 版の wrapAng と同じ計算）
wrapAng :: Double -> Double
wrapAng a0
  | not (isFin a0) = 0
  | otherwise = let a = jsMod (a0 + pi) (2 * pi)
                    a' = if a < 0 then a + 2 * pi else a
                in a' - pi

toDeg :: Double -> Double
toDeg a = a * 180 / pi

-- Math.hypot(a, b)（JavaScript エンジンと同じ計算：大きいほうで割ってから足す）
hypot :: Double -> Double -> Double
hypot a b
  | isInfinite a || isInfinite b = 1 / 0
  | isNaN a || isNaN b = 0 / 0
  | mx == 0 = 0
  | otherwise = let p = a / mx
                    q = b / mx
                in sqrt (p * p + q * q) * mx
  where mx = max (abs a) (abs b)

-- Math.sign
signum' :: Double -> Double
signum' v = if v > 0 then 1 else if v < 0 then -1 else v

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

-- 4 つのリストを並べて f をかける
zipWith4' :: (a -> b -> c -> d -> e) -> [a] -> [b] -> [c] -> [d] -> [e]
zipWith4' f (a : as) (b : bs) (c : cs) (d : ds) = f a b c d : zipWith4' f as bs cs ds
zipWith4' _ _ _ _ _ = []

-- いちばん小さい・大きい値の番号（同点なら小さい番号。p5.js 版の argMin・argMax）
argMin, argMax :: [Double] -> Int
argMin xs = fst (foldl' (\(bi, bv) (i, v) -> if v < bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))
argMax xs = fst (foldl' (\(bi, bv) (i, v) -> if v > bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))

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

-- ---- 地面の座標（メートル、y は上が +）→ 画面。VW { 原点の画面の位置 cx cy, 1 m あたりの画素 sc }
data VW = VW { vcx, vcy, vsc :: !Double }

wX :: VW -> Double -> Float
wX vw x = f2 (vcx vw + x * vsc vw)

wY :: VW -> Double -> Float
wY vw y = f2 (vcy vw - y * vsc vw)

wP :: VW -> (Double, Double) -> (Float, Float)
wP vw (x, y) = (wX vw x, wY vw y)

-- ワールド座標の点列を折れ線で（2 点以上のときだけ。al = 透明度）
wPath :: VW -> [(Double, Double)] -> RGB -> Float -> Float -> Picture
wPath vw pts c sw al = Color (colA al c) (polyline sw (map (wP vw) pts))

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

-- 種 s から始めて結果だけ（p5.js 版の rngPush(s) … rngPop() と同じく、外の列は変わらない）
withSeed :: Int -> R a -> a
withSeed s m = fst (runR m (rngOf s))

-- 乱数の列 g で計算して、(結果, 進んだ列)
runWith :: Rng -> R a -> (a, Rng)
runWith g m = runR m g

-- rngPush(s) … rngPop()：種 s の列で計算して、終わったら元の列に戻す
pushSeed :: Int -> R a -> R a
pushSeed s m = R (\g -> (withSeed s m, g))

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\(Rng s) -> let a = s + 0x6d2b79f5 in (rndOut a, Rng a))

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

-- ---- 運動学の自転車モデル：前の 2 輪を 1 輪、後ろの 2 輪を 1 輪にまとめた車。位置 (x, y) は後ろの車軸のまん中
--   dx/dt = v cos θ、dy/dt = v sin θ、dθ/dt = v tan δ / L（δ = 前輪の角度、L = ホイールベース = 前後の車軸の距離）
wbase, dmax, drate, vehLen, vehWid, vehRear :: Double
wbase = 2.7                                   -- ★ ホイールベース L（m）
dmax = 0.6                                    -- ★ 前輪の最大の角度（rad、約 34°）
drate = 1.2                                   -- ★ ハンドルを切る速さの上限（rad/s）
vehLen = 4.5                                  -- 車体の長さ・幅・後ろの車軸から後ろの端まで（m）
vehWid = 1.8
vehRear = 0.9

-- 車：位置 (x, y)、向き th、速さ v、前輪の角度 dl、ホイールベース l、ハンドルの遅れ tau、コースのどこの近くか（hint, hintF。−1 = 知らない）
data Veh = Veh { cX, cY, cTh, cV, cDl, cL, cTau :: !Double, cHint, cHintF :: !Int }

vehNew :: Double -> Double -> Double -> Double -> Double -> Veh
vehNew x y th v l = Veh x y th v 0 (if l == 0 then wbase else l) 0 (-1) (-1)

bikeDeriv :: Double -> (Double, Double, Double, Double) -> Double -> (Double, Double, Double)
bikeDeriv l (_, _, th, v) dl = (v * cos th, v * sin th, v * tan dl / l)

-- 1 歩：ハンドルの指令 dcmd に、遅れ tau と速さの上限つきで近づけ、RK4 で進める（速さは vmin〜vmax）
vehStepV :: Double -> Double -> Double -> Double -> Double -> Veh -> Veh
vehStepV dcmd acc dt vmin vmax c =
  let tgt = clampv dcmd (negate dmax) dmax
      want = if cTau c > 0 then cDl c + (tgt - cDl c) * min 1 (dt / cTau c) else tgt
      dl = clampv (cDl c + clampv (want - cDl c) (negate drate * dt) (drate * dt)) (negate dmax) dmax
      s = (cX c, cY c, cTh c, cV c)
      add (p0, p1, p2, p3) (k0, k1', k2', _) h = (p0 + k0 * h, p1 + k1' * h, p2 + k2' * h, p3)
      d3 (a, b, e) = (a, b, e, 0 :: Double)
      k1 = bikeDeriv (cL c) s dl
      k2 = bikeDeriv (cL c) (add s (d3 k1) (dt / 2)) dl
      k3 = bikeDeriv (cL c) (add s (d3 k2) (dt / 2)) dl
      k4 = bikeDeriv (cL c) (add s (d3 k3) dt) dl
      comb f = dt / 6 * (f k1 + 2 * f k2 + 2 * f k3 + f k4)
      x = cX c + comb (\(a, _, _) -> a)
      y = cY c + comb (\(_, b, _) -> b)
      th = wrapAng (cTh c + comb (\(_, _, e) -> e))
      v = clampv (cV c + acc * dt) vmin vmax
      c' = c { cDl = dl, cX = x, cY = y, cTh = th, cV = v }
  in if not (isFin x) || not (isFin y) then c' { cX = 0, cY = 0, cV = 0 } else c'

-- 速さの範囲を決めないとき（−5〜40 m/s）
vehStep :: Double -> Double -> Double -> Veh -> Veh
vehStep dcmd acc dt = vehStepV dcmd acc dt (-5) 40

frontOf :: Veh -> (Double, Double)           -- 前の車軸のまん中
frontOf c = (cX c + cL c * cos (cTh c), cY c + cL c * sin (cTh c))

turnRadius :: Double -> Double -> Double     -- 後ろの車軸が描く円の半径
turnRadius l dl = if abs dl < 1e-9 then 1 / 0 else l / tan (abs dl)

-- 上から見た車（ロゴなどは描かない、ただの箱）。ghost なら半透明
drawVeh :: VW -> Veh -> RGB -> Bool -> Picture
drawVeh vw c (cr, cg, cb) ghost =
  Translate (wX vw (cX c)) (wY vw (cY c)) (rotP5 (f2 (negate (cTh c))) (Pictures (tyres ++ body)))
  where
    s = f2 (vsc vw)
    al = if ghost then 110 else 255 :: Float
    l = f2 (cL c)
    len = max (f2 vehLen) (l + 1.6)
    r0 = negate (f2 vehRear)
    w = f2 vehWid
    tyres = [ Color (colA al (16, 16, 18)) (Translate (px * s) (sy * w * 0.42 * s) (rotP5 ang (rectTL (-0.36 * s) (-0.12 * s) (0.72 * s) (0.24 * s))))
            | (px, ang) <- [(0, 0), (l, negate (f2 (cDl c)))], sy <- [-1, 1] ]
    body = [ Color (colA al (cr, cg, cb)) (rectTL (r0 * s) (negate w / 2 * s) (len * s) (w * s))
           , Color (colA (al * 0.6) (0, 0, 0)) (frameTL 1 (r0 * s) (negate w / 2 * s) (len * s) (w * s))
           , Color (colA (al * 0.7) (20, 26, 34)) (rectTL ((l - 0.2) * s) (negate w * 0.4 * s) (0.7 * s) (w * 0.8 * s))   -- 前の窓
           , Color (colA al tailr) (Pictures [rectTL (r0 * s) (negate w * 0.45 * s) (0.18 * s) (0.4 * s), rectTL (r0 * s) (w * 0.05 * s) (0.18 * s) (0.4 * s)])   -- テールランプ
           , Color (colA al (250, 246, 220)) (Pictures [rectTL ((r0 + len - 0.16) * s) (negate w * 0.45 * s) (0.16 * s) (0.36 * s), rectTL ((r0 + len - 0.16) * s) (w * 0.09 * s) (0.16 * s) (0.36 * s)]) ]

-- ---- 種つきの閉じたコース：まわりに置いた点をカトマル・ロム曲線（3 次の補間）でなめらかにつなぎ、0.5 m ごとの点に並べ直す
-- Trk { 点の数 n, 間隔 ds, 一周の長さ len, 道の半分の幅 hw, 点 px py, 向き ang, 曲率 kap（1/半径、左に曲がると +）, 道の地図 }
data Trk = Trk { tN :: !Int, tDs, tLen, tHw :: !Double, tPx, tPy, tAng, tKap :: !(U.Vector Double), tMask :: !Mask }

-- 道の地図（0.5 m の升目。道の上なら True）
data Mask = Mask { mkM :: !(U.Vector Bool), mkGx, mkGy :: !Int, mkX0, mkY0, mkRes :: !Double }

trkMake :: Int -> Int -> Double -> Double -> Double -> Double -> Trk
trkMake seed nCtrl rx ry amp hw =
  let cp = withSeed seed (mapM (\i -> do
             u <- rnd
             let a = 2 * pi * i2d i / i2d nCtrl
                 r = 1 + amp * (u * 2 - 1)
             pure (rx * r * cos a, ry * r * sin a)) [0 .. nCtrl - 1])
  in trkFromCtrl cp hw

trkFromCtrl :: [(Double, Double)] -> Double -> Trk
trkFromCtrl cpl hw0 =
  let cp = V.fromList cpl
      m = V.length cp
      sub = 40 :: Int
      cpAt i = cp V.! (((i `mod` m) + m) `mod` m)
      dense = U.fromList
        [ (f a0 b0 c0 d0, f a1 b1 c1 d1)
        | i <- [0 .. m - 1], k <- [0 .. sub - 1]
        , let (a0, a1) = cpAt (i - 1); (b0, b1) = cpAt i; (c0, c1) = cpAt (i + 1); (d0, d1) = cpAt (i + 2)
              t = i2d k / i2d sub; t2 = t * t; t3 = t2 * t
              f a b c d = 0.5 * (2 * b + (negate a + c) * t + (2 * a - 5 * b + 4 * c - d) * t2 + (negate a + 3 * b - 3 * c + d) * t3) ]
      nd = U.length dense
      cum = U.scanl' (+) 0 (U.generate nd (\i -> let (ax, ay) = dense U.! i; (bx, by) = dense U.! ((i + 1) `mod` nd) in hypot (bx - ax) (by - ay)))
      total = cum U.! nd
      n = max 8 (jsRound (total / 0.5))
      ds = total / i2d n
      pts = U.fromList (go 0 0)
        where go i j = if i >= n then [] else
                let s = i2d i * ds
                    j' = adv j s
                    (ax, ay) = dense U.! j'
                    (bx, by) = dense U.! ((j' + 1) `mod` nd)
                    u = (s - cum U.! j') / max 1e-9 (cum U.! (j' + 1) - cum U.! j')
                in (ax + (bx - ax) * u, ay + (by - ay) * u) : go (i + 1) j'
              adv j s = if j < nd - 1 && cum U.! (j + 1) < s then adv (j + 1) s else j
      px = U.map fst pts
      py = U.map snd pts
      ang = U.generate n (\i -> let a = (i - 1 + n) `mod` n; b = (i + 1) `mod` n in atan2 (py U.! b - py U.! a) (px U.! b - px U.! a))
      kap = U.generate n (\i -> let a = (i - 1 + n) `mod` n; b = (i + 1) `mod` n in wrapAng (ang U.! b - ang U.! a) / (2 * ds))
      hw = if hw0 == 0 then 4 else hw0
  in Trk n ds total hw px py ang kap (trkBuildMask n px py hw)

trkBuildMask :: Int -> U.Vector Double -> U.Vector Double -> Double -> Mask
trkBuildMask n px py hw =
  let x0 = U.foldl' min (1 / 0) px
      x1 = U.foldl' max (-1 / 0) px
      y0 = U.foldl' min (1 / 0) py
      y1 = U.foldl' max (-1 / 0) py
      res = 0.5
      pad = hw + 30
      gx = ceilI ((x1 - x0 + 2 * pad) / res)
      gy = ceilI ((y1 - y0 + 2 * pad) / res)
      r = ceilI (hw / res)
      m = U.create $ do
        mv <- UM.replicate (gx * gy) False
        forM_ [0 .. n - 1] $ \i -> do
          let cx = jsRound ((px U.! i - x0 + pad) / res)
              cy = jsRound ((py U.! i - y0 + pad) / res)
          forM_ [negate r .. r] $ \dy -> forM_ [negate r .. r] $ \dx ->
            when (i2d (dx * dx + dy * dy) * res * res <= hw * hw) $ do
              let xx = cx + dx
                  yy = cy + dy
              when (xx >= 0 && yy >= 0 && xx < gx && yy < gy) $ UM.unsafeWrite mv (yy * gx + xx) True
        pure mv
  in Mask m gx gy (x0 - pad) (y0 - pad) res

trkIdx :: Trk -> Int -> Int
trkIdx tr i = ((i `rem` tN tr) + tN tr) `rem` tN tr

-- いちばん近い中心線の点 i、左を + とした横ずれ ey、道に沿った距離 s、その点の向きと曲率
data Near = Near { nI :: !Int, nEy, nS, nAng, nKap :: !Double }

-- hint（−1 = 知らない）があればその近くだけさがす
trkNear :: Trk -> Double -> Double -> Int -> Near
trkNear tr x y hint =
  let n = tN tr
      px = tPx tr
      py = tPy tr
      dist i = let dx = U.unsafeIndex px i - x; dy = U.unsafeIndex py i - y in dx * dx + dy * dy
      scan is = foldl' (\(bi, bd) i -> let d = dist i in if d < bd then (i, d) else (bi, bd)) (0, 1 / 0) is
      okHint = hint >= 0 && hint < n
      (b1, d1) = if okHint then scan [ (hint + k + n) `rem` n | k <- [-60 .. 60] ] else (0, 1 / 0)
      (best, _) = if not okHint || not (d1 <= 36) then scan [0 .. n - 1] else (b1, d1)
      a = tAng tr U.! best
      ex = x - px U.! best
      ey' = y - py U.! best
  in Near best (negate ex * sin a + ey' * cos a) (i2d best * tDs tr + (ex * cos a + ey' * sin a)) a (tKap tr U.! best)

-- 道に沿った距離 s の点（間を直線で補う）→ (x, y, 向き, 曲率)
trkAt :: Trk -> Double -> (Double, Double, Double, Double)
trkAt tr s0 =
  let l = tLen tr
      s = jsMod (jsMod s0 l + l) l
      f = s / tDs tr
      i = floorI f `mod` tN tr
      j = (i + 1) `mod` tN tr
      u = f - i2d (floorI f)
      g v = (v U.! i, v U.! j)
      (xi, xj) = g (tPx tr)
      (yi, yj) = g (tPy tr)
      (ai, aj) = g (tAng tr)
      (ki, kj) = g (tKap tr)
  in if not (isFin s) then (xi, yi, ai, ki) else (xi + (xj - xi) * u, yi + (yj - yi) * u, ai + wrapAng (aj - ai) * u, ki + (kj - ki) * u)

-- 道に沿った距離 s0、左へ ey ずらした位置に、道の向きで止まった車
trkStart :: Trk -> Double -> Double -> Veh
trkStart tr s0 ey = let (x, y, a, _) = trkAt tr s0 in vehNew (x - sin a * ey) (y + cos a * ey) a 0 wbase

-- (x, y) は道の上？
trkOnRoad :: Trk -> Double -> Double -> Bool
trkOnRoad tr x y =
  let k = tMask tr
      xx = jsRound ((x - mkX0 k) / mkRes k)
      yy = jsRound ((y - mkY0 k) / mkRes k)
  in xx >= 0 && yy >= 0 && xx < mkGx k && yy < mkGy k && U.unsafeIndex (mkM k) (yy * mkGx k + xx)

-- (x, y) から向き a へ、道の外か障害物（obs = [(x, y, 半径)]）に当たるまでの距離（最大 maxR）
rayDist :: Trk -> Double -> Double -> Double -> Double -> [(Double, Double, Double)] -> Double
rayDist tr x y a maxR obs = go 0.25
  where
    c = cos a
    s = sin a
    go d
      | d > maxR = maxR
      | otherwise =
          let px = x + c * d
              py = y + s * d
          in if not (trkOnRoad tr px py) then d
             else if any (\(ox, oy, orr) -> (px - ox) * (px - ox) + (py - oy) * (py - oy) < orr * orr) obs then d
             else go (d + 0.25)

-- 中心線から左へ off ずらした点の列（i0 から i1 まで）
trkOffset :: Trk -> VW -> Double -> [Int] -> [(Float, Float)]
trkOffset tr vw off is = [ (wX vw (tPx tr U.! k - sin a * off), wY vw (tPy tr U.! k + cos a * off)) | i <- is, let k = trkIdx tr i, let a = tAng tr U.! k ]

-- 道の帯（左の端と右の端の間を四角でうめる）
roadStrip :: Trk -> VW -> Double -> [Int] -> Picture
roadStrip tr vw hw is =
  let l = trkOffset tr vw hw is
      r = trkOffset tr vw (negate hw) is
  in Pictures (zipWith4' (\a b c d -> Polygon [a, b, c, d]) l (drop 1 l) (drop 1 r) r)

-- コースを描く（灰色の道、白い端の線、黄色の点線の中心線）
drawTrk :: Trk -> VW -> Picture
drawTrk tr vw =
  let is = [0 .. tN tr]
      sc = f2 (vsc vw)
      ew = max 1 (0.15 * sc)
  in Pictures
       [ Color (col roadc) (roadStrip tr vw (tHw tr + 1 / vsc vw) is)
       , Color (col edgec) (polyline ew (trkOffset tr vw (tHw tr - 0.15) is))
       , Color (col edgec) (polyline ew (trkOffset tr vw (negate (tHw tr) + 0.15) is))
       , Color (col laney) (dashPath (max 1 (0.12 * sc)) (3 * sc) (3 * sc) (trkOffset tr vw 0 is)) ]

-- コースの一部（点 i0 の前後 span 点）だけを描く（拡大図用）
drawTrkLocal :: Trk -> VW -> Int -> Int -> Picture
drawTrkLocal tr vw i0 sp =
  let is = [i0 - sp .. i0 + sp]
      sc = f2 (vsc vw)
  in Pictures
       [ Color (col roadc) (roadStrip tr vw (tHw tr) is)
       , Color (col edgec) (polyline 2 (trkOffset tr vw (tHw tr - 0.15) is))
       , Color (col edgec) (polyline 2 (trkOffset tr vw (negate (tHw tr) + 0.15) is))
       , Color (col laney) (dashPath 2 (3 * sc) (3 * sc) (trkOffset tr vw 0 is)) ]

-- コース全体が (x, y, w, h) に入る VW
fitView :: Trk -> Double -> Double -> Double -> Double -> VW
fitView tr x y w h =
  let x0 = U.foldl' min (1 / 0) (tPx tr)
      x1 = U.foldl' max (-1 / 0) (tPx tr)
      y0 = U.foldl' min (1 / 0) (tPy tr)
      y1 = U.foldl' max (-1 / 0) (tPy tr)
      m = tHw tr + 2
      sc = min (w / (x1 - x0 + 2 * m)) (h / (y1 - y0 + 2 * m))
  in VW (i2d (jsRound (x + w / 2 - sc * (x0 + x1) / 2))) (i2d (jsRound (y + h / 2 + sc * (y0 + y1) / 2))) sc

-- ---- 道に沿って走る制御：純追従法（先読みの点へ円弧で向かう）とスタンレー法（前輪の横ずれと向きのずれ）
-- 後ろの車軸と目標の点を通る円弧の曲率 2 sin α / ld → δ = atan(L × 曲率)
ppAngle :: Double -> Double -> Double -> Double
ppAngle l alpha ld = atan (2 * l * sin alpha / max 0.1 ld)

-- 純追従法の答え：前輪の角度 dl、目標の点 (tx, ty)、α、横ずれ ey、いちばん近い点
data PP = PP { ppDl, ppTx, ppTy, ppAlpha, ppEy :: !Double, ppNear :: !Near }

-- 純追従法：道の上で、いま近い点から ld 先の点を目標にする（車の hint も新しくして返す）
ppSteer :: Veh -> Trk -> Double -> (PP, Veh)
ppSteer c tr ld =
  let q = trkNear tr (cX c) (cY c) (cHint c)
      (px, py, _, _) = trkAt tr (nS q + ld)
      dx = px - cX c
      dy = py - cY c
      alpha = wrapAng (atan2 dy dx - cTh c)
      d = hypot dx dy
  in (PP (clampv (ppAngle (cL c) alpha d) (negate dmax) dmax) px py alpha (nEy q) q, c { cHint = nI q })

-- ef = 前輪の横ずれ（道の左が +）、epsi = 道の向き − 車の向き
stanleyAngle :: Double -> Double -> Double -> Double -> Double -> Double
stanleyAngle epsi ef v k ks = epsi - atan (k * ef / (ks + abs v))

-- スタンレー法の答え：前輪の角度 dl、前輪の横ずれ ef、向きのずれ epsi、いちばん近い点
data Stan = Stan { stDl, stEf, stEpsi :: !Double, stNear :: !Near }

stanleySteer :: Veh -> Trk -> Double -> Double -> (Stan, Veh)
stanleySteer c tr k ks =
  let (fx, fy) = frontOf c
      q = trkNear tr fx fy (cHintF c)
      epsi = wrapAng (nAng q - cTh c)
  in (Stan (clampv (stanleyAngle epsi (nEy q) (cV c) k ks) (negate dmax) dmax) (nEy q) epsi q, c { cHintF = nI q })

-- ---- グラフの道具：G { 左上 x y, 幅 w, 高さ h, x の範囲 x0〜x1, y の範囲 y0〜y1 }
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX :: G -> Double -> Float
gX g v = gx g + f2 (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g

gY :: G -> Double -> Float
gY g v = gy g + gh g - f2 (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

-- 枠と目盛り（目盛りの数は有効数字 4 桁）、0 の線、x 軸と y 軸の名前
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures
  [ Color (col panelc) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Color (col linec) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , Pictures [ sayT (precN 4 v) (gX g v) (gy g + gh g + 4) 14 (col dimc) True | v <- xt ]
  , Pictures [ sayRM (precN 4 v) (gx g - 5) (gY g v) 14 (col dimc) | v <- yt ]
  , if gy0 g < 0 && gy1 g > 0 then Color (col linec) (Line [(gx g, gY g 0), (gx g + gw g, gY g 0)]) else Blank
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

-- 凡例：items = [(色, 名前)]
legend :: Float -> Float -> [(RGB, String)] -> Picture
legend x y items = Pictures [ Pictures [ Color (col c) (rectTL x (yy - 5) 16 10), sayLM s (x + 22) yy 14 (col ink) ] | (k, (c, s)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]

-- 矢印（太さ wt、先の大きさ hs）
arrowLine :: Float -> Float -> Float -> Float -> Float -> Float -> Picture
arrowLine wt x1 y1 x2 y2 hs =
  let l0 = hyp (x2 - x1) (y2 - y1)
      l = if l0 == 0 || isNaN l0 then 1 else l0
      ux = (x2 - x1) / l
      uy = (y2 - y1) / l
  in Pictures [ lineW wt (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
              , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ]

-- 学習曲線（縦は対数）
lossPlot :: G -> [Double] -> RGB -> String -> Picture
lossPlot g hist c lab =
  let good = [ v | v <- hist, v > 0, isFin v ]
      (lo, hi) = if null good then (0.01, 1) else (minimum good, maximum good)
      l0 = floorI (logBase 10 lo)
      l1 = max (l0 + 1) (ceilI (logBase 10 hi))
      gg = g { gx0 = 0, gx1 = max 10 (i2d (length hist)), gy0 = i2d l0, gy1 = i2d l1 }
  in Pictures
       [ plotAxes gg "training steps" (if null lab then "loss (log)" else lab) [0, gx1 gg] []
       , Pictures [ sayRM ("1e" ++ show e) (gx g - 4) (gY gg (i2d e)) 14 (col dimc) | e <- [l0 .. l1] ]
       , drawCurve gg (map (\v -> logBase 10 (maxN v 1e-12)) hist) c 2 ]

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- p5.js の rotate(a)（y が下向きの画面で、時計回りに a ラジアン）
rotP5 :: Float -> Picture -> Picture
rotP5 a = Rotate (negate (a * 180 / pi))

-- 画面の文字は ASCII だけ（∞ や − などは近い ASCII に直す）
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '∞' -> "inf"; '−' -> "-"; '×' -> "x"; '≈' -> "~"; '≤' -> "<="; '≥' -> ">="; '→' -> "->"; '←' -> "<-"
          '·' -> "."; '…' -> "..."; '✓' -> "OK"; '✗' -> "x"; 'π' -> "pi"; 'α' -> "alpha"; 'β' -> "b"; 'θ' -> "theta"
          'ω' -> "omega"; 'τ' -> "tau"; 'Δ' -> "d"; '°' -> " deg"; '²' -> "^2"; '³' -> "^3"; 'μ' -> "mu"; '±' -> "+-"
          'σ' -> "s"; 'φ' -> "phi"; 'ψ' -> "psi"; 'ε' -> "eps"; 'γ' -> "gamma"; 'λ' -> "lambda"; 'η' -> "eta"
          'Σ' -> "sum "; '√' -> "sqrt"; '≠' -> "!="; '↑' -> "^"; '↓' -> "v"; 'δ' -> "delta"; 'Π' -> "prod "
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

-- 中心 (x, y)、直径 d の点線の輪（太さ wt、線 on、すき間 off）
dashCircle :: Float -> Float -> Float -> Float -> Float -> Float -> Picture
dashCircle x y d wt on off =
  let r = max 0 d / 2
      k = max 24 (min 720 (ceiling (r * 2 * pi / 4))) :: Int
  in dashPath wt on off [ (x + r * cos t, y + r * sin t) | i <- [0 .. k], let t = 2 * pi * i2f i / i2f k ]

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

-- パネル（p5.js 版の角の丸い長方形）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Pictures [Color (col panelc) (rectTL x y w h), Color (col linec) (frameTL 1 x y w h)]

-- 左上の見出しと操作の説明（説明は幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (say t 30 38 22 (col ink) : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])

-- 点線の折れ線（太さ wt、線 on、すき間 off ピクセル）
dashPath :: Float -> Float -> Float -> [(Float, Float)] -> Picture
dashPath wt on off pts = Pictures (go 0 (zip pts (drop 1 pts)))
  where
    per = max 1 (on + off)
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

-- ---- 四角の中だけに描く（p5.js 版の insetDraw。はみ出した部分を切りとる）
-- 絵の中の多角形・線・円を、画面の長方形 (x, y, w, h) で切る。文字は置く点が中にあるときだけ
insetDraw :: Float -> Float -> Float -> Float -> Picture -> Picture
insetDraw x y w h = clipGo (1, 0, 0, 1, 0, 0)
  where
    -- いまの座標 → 画面の座標 の変換 (a, b, c, d, e, f)：X = a u + b v + e、Y = c u + d v + f
    toS (a, b, c, d, e, f) (u, v) = (a * u + b * v + e, c * u + d * v + f)
    inside (px, py) = px >= x && px <= x + w && py >= y && py <= y + h
    clipGo m pic = case pic of
      Blank -> Blank
      Color c p -> Color c (clipGo m p)
      Pictures ps -> Pictures (map (clipGo m) ps)
      Translate tx ty p -> Translate tx ty (clipGo (comp m (1, 0, 0, 1, tx, ty)) p)
      Rotate deg p -> let r = deg * pi / 180 in Rotate deg (clipGo (comp m (cos r, sin r, negate (sin r), cos r, 0, 0)) p)
      Scale sx sy p -> Scale sx sy (clipGo (comp m (sx, 0, 0, sy, 0, 0)) p)
      Polygon ps -> polyIn m ps
      Line ps -> lineIn m ps
      Circle r -> lineIn m (circPts r)
      ThickCircle r wt -> if wt <= 0 then lineIn m (circPts r) else
        let o = circPts (r + wt / 2); i = circPts (max 0 (r - wt / 2))
        in Pictures (zipWith4' (\p1 p2 p3 p4 -> polyIn m [p1, p2, p3, p4]) o (drop 1 o) (drop 1 i) i)
      _ -> if inside (toS m (0, 0)) then pic else Blank
    comp (a, b, c, d, e, f) (a2, b2, c2, d2, e2, f2') = (a * a2 + b * c2, a * b2 + b * d2, c * a2 + d * c2, c * b2 + d * d2, a * e2 + b * f2' + e, c * e2 + d * f2' + f)
    circPts r = [ (r * cos t, r * sin t) | i <- [0 .. 48 :: Int], let t = 2 * pi * i2f i / 48 ]
    -- 多角形：画面の座標で切ってから、いまの座標に戻す
    polyIn m ps =
      let sp = map (toS m) ps
      in if all inside sp then Polygon ps else
           let cl = foldl' clipEdge sp [ (\(px, _) -> px >= x, \p q -> cross p q 0 x), (\(px, _) -> px <= x + w, \p q -> cross p q 0 (x + w))
                                       , (\(_, py) -> py >= y, \p q -> cross p q 1 y), (\(_, py) -> py <= y + h, \p q -> cross p q 1 (y + h)) ]
           in if length cl < 3 then Blank else Polygon (map (fromS m) cl)
    clipEdge pts (inP, isect) = if null pts then [] else
      concat [ if inP q then (if inP p then [q] else [isect p q, q]) else (if inP p then [isect p q] else [])
             | (p, q) <- zip (last pts : pts) pts ]
    cross (x1, y1) (x2, y2) axis v =
      let t = if axis == (0 :: Int) then (v - x1) / (x2 - x1) else (v - y1) / (y2 - y1)
          t' = if isNaN t || isInfinite t then 0 else t
      in (x1 + (x2 - x1) * t', y1 + (y2 - y1) * t')
    -- 線：線分ごとに切る
    lineIn m ps =
      let sp = map (toS m) ps
      in if all inside sp then Line ps else
           Pictures [ Line [fromS m a, fromS m b] | (p, q) <- zip sp (drop 1 sp), Just (a, b) <- [clipSeg p q] ]
    clipSeg (x1, y1) (x2, y2) =
      let dx = x2 - x1
          dy = y2 - y1
          edges = [(negate dx, x1 - x), (dx, x + w - x1), (negate dy, y1 - y), (dy, y + h - y1)]
          st Nothing _ = Nothing
          st (Just (t0, t1)) (p, q)
            | p == 0 = if q < 0 then Nothing else Just (t0, t1)
            | p < 0 = let r = q / p in if r > t1 then Nothing else Just (max t0 r, t1)
            | otherwise = let r = q / p in if r < t0 then Nothing else Just (t0, min t1 r)
      in case foldl' st (Just (0, 1)) edges of
           Just (t0, t1) | t1 > t0 -> Just ((x1 + t0 * dx, y1 + t0 * dy), (x1 + t1 * dx, y1 + t1 * dy))
           _ -> Nothing
    -- 画面の座標 → いまの座標（逆の変換）
    fromS (a, b, c, d, e, f) (px, py) =
      let det = a * d - b * c
          u = px - e
          v = py - f
      in if det == 0 then (0, 0) else ((d * u - b * v) / det, (a * v - c * u) / det)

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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col mint else col tailr)
