-- ============================================
-- 12 テータからゼータへ ─ 【古典】リーマン（1859）の方法。ψ(t) = Σ_{n ≥ 1} e^(−π n² t) = (ϑ(t) − 1)/2 に t^(s/2) を掛けて積分すると、
-- Λ(s) = π^(−s/2)·Γ(s/2)·ζ(s) が出る（n ごとに積分すると 1/n^s が出てくるから）。積分を t = 1 で切り、0〜1 の側に 06 の反転公式を使うと
-- Λ(s) = ∫_1^∞ ψ(t)·(t^(s/2) + t^((1−s)/2)) dt/t − 1/s − 1/(1 − s)。この式は s と 1 − s を入れかえても同じ → ξ(s) = ξ(1 − s)（関数等式）。
-- ここで ξ(s) = (1/2)·s(s − 1)·Λ(s)。左の色分けは ξ(s)（色あい = 偏角、明るさ = 大きさの目安）。まん中のたての線 Re s = 1/2 が対称の軸。
-- 右では、テータの積分で出した値と、テータを使わない別の計算（ガンマ関数 × ゼータ関数の級数）を s と 1 − s の両方でくらべる。ゼロ点はシリーズ 92 の 00
-- 操作：クリック・ドラッグ s を選ぶ　← → 実部　↑ ↓ 虚部　C 線 Re s = 1/2 の上へ　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2, rose)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.|.))
import Data.Complex (Complex (..), magnitude, phase, realPart, imagPart)
import Data.List (foldl', sort, sortBy, nub)
import Data.Ord (comparing)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32, Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import GHC.Clock (getMonotonicTime)

re0, re1, imLo, imHi :: Double
re0 = -2                                      -- ★ 色分けする範囲（実部 −2〜3、虚部 −28〜28）
re1 = 3
imLo = -28
imHi = 28

bufW, bufH :: Int
bufW = 100                                    -- 色分けの図の大きさ（p5.js 版と同じ 100 × 140）
bufH = 140

data World = World
  { wS :: !C                                  -- いまの s
  , wRows :: [U.Vector Word8]                 -- 計算ずみの行（上から。先頭がいちばん下の行）
  , wImg :: Picture
  , wCrit :: ([Double], [Double])             -- Re s = 1/2 の上の ξ（倍率つき）
  , wTest :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "93-12 From theta to zeta" world0)
  { skBack  = col night
  , skStart = \env -> do
      printSelfTest selfTest
      let cc = critCurve 280 28
      -- 色分けのための表は、起動のときに作っておく
      mapM_ (\(ta, tb) -> U.length ta `seq` U.length tb `seq` pure ()) colTabs
      pure (world0 { wTest = selfTest, wCrit = cc, wImg = makeImg env [] })
  , skStep  = stepW
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World (0.3 :+ 6) [] Blank ([], []) []   -- ★ 最初の s

critScale :: Double -> Double                 -- ξ(1/2 + it) は急に小さくなるので、見やすい大きさに直す倍率
critScale t = exp (pi * t / 4) / (1 + t) ** 1.75

critCurve :: Int -> Double -> ([Double], [Double])
critCurve n tmax = unzip [ (t, re' (xiTheta (0.5 :+ t)) * critScale t) | i <- [0 .. n], let t = tmax * i2d i / i2d n ]

signChanges :: [Double] -> Int
signChanges vs = length [ () | (a, b) <- zip vs (drop 1 vs), a * b < 0 ]

findZero :: Double -> Double -> Double        -- 2 分法
findZero a0 b0 = go (0 :: Int) a0 b0 (re' (xiTheta (0.5 :+ a0)))
  where go i a b fa | i >= 40 = (a + b) / 2
                    | otherwise = let m = (a + b) / 2; fm = re' (xiTheta (0.5 :+ m)) in
                        if fa * fm <= 0 then go (i + 1) a m fa else go (i + 1) m b fm

-- 切らずに 0 から ∞ まで積分（実数 s > 1）
mellinDirect :: Double -> Double
mellinDirect sr = let h = 0.05 in foldl' (\s u -> s + psiTh (exp u) * exp (u * sr / 2) * h) 0 (takeWhile (<= 6) (iterate (+ h) (-60)))

data Box = Box { bx, by, bw, bh :: !Float }

planeBox :: Env -> Box
planeBox env = Box 46 150 330 (max 200 (min 560 (envH env - 240)))

toScr :: Env -> C -> (Float, Float)
toScr env (a :+ b) = let p = planeBox env in (bx p + f2 ((a - re0) / (re1 - re0)) * bw p, by p + f2 ((imHi - b) / (imHi - imLo)) * bh p)

-- 色分けを速く計算するための表：列（実部）ごとに、シンプソンの重み × (e^(u a) ± e^(u (1/2 − a)))
-- （thetaIntegral と同じ式。行ごとに変わる cos・sin と、列ごとに変わる exp を別々に用意しておく）
colTabs :: [(U.Vector Double, U.Vector Double)]
colTabs = [ (U.imap (\k wk -> wk * (e1 k + e2 k)) psiW, U.imap (\k wk -> wk * (e1 k - e2 k)) psiW)
          | i <- [0 .. bufW - 1], let re = re0 + (i2d i + 0.5) / i2d bufW * (re1 - re0); a = re / 2
          , let e1 k = exp (i2d k * psiH * a); e2 k = exp (i2d k * psiH * (0.5 - a)) ]

renderRow :: Int -> U.Vector Word8
renderRow row =
  let im = imHi - (i2d row + 0.5) / i2d bufH * (imHi - imLo)
      b = im / 2
      cs = U.generate (psiM + 1) (\k -> cos (i2d k * psiH * b))
      ss = U.generate (psiM + 1) (\k -> sin (i2d k * psiH * b))
      px (i, (ta, tb)) =
        let re = re0 + (i2d i + 0.5) / i2d bufW * (re1 - re0)
            s = re :+ im
            ii = U.sum (U.zipWith (*) ta cs) :+ U.sum (U.zipWith (*) tb ss)
            q = (s * (s - 1)) * ii
            v = (0.5 + re' q / 2) :+ (im' q / 2)
            mg = cAbs v * critScale (abs im)
            (r, g, bb) = phaseRGB (cArg v) (0.2 + 0.8 * (1 - 1 / (1 + 3 * mg)))
        in [w8 r, w8 g, w8 bb]
  in U.fromList (concatMap px (zip [0 :: Int ..] colTabs))

makeImg :: Env -> [U.Vector Word8] -> Picture
makeImg env rows =
  let p = planeBox env
      (pr, pg, pb) = panelc
      blank = U.fromList (concat (replicate bufW [w8 pr, w8 pg, w8 pb]))
      buf = U.concat (reverse rows ++ replicate (bufH - length rows) blank)
  in imgPic (bx p) (by p) (bw p) (bh p) bufW bufH (\x y -> let o = 3 * (y * bufW + x) in (buf U.! o, buf U.! (o + 1), buf U.! (o + 2)))

-- 1 フレームに 6 ミリ秒ぶんずつ、上の行から計算する。マウスを押したまま図の上にあれば s を動かす
stepW :: Env -> Float -> World -> IO World
stepW env _ w0 = do
  let p = planeBox env
      (mx, my) = mouseP env
      w = if envDown env && mx > bx p && mx < bx p + bw p && my > by p && my < by p + bh p
            then w0 { wS = (re0 + realToFrac ((mx - bx p) / bw p) * (re1 - re0)) :+ (imHi - realToFrac ((my - by p) / bh p) * (imHi - imLo)) } else w0
  if length (wRows w) >= bufH then pure w else do
    t0 <- getMonotonicTime
    let loop rows = if length rows >= bufH then pure rows else do
          let !r = renderRow (length rows)
          t1 <- U.length r `seq` getMonotonicTime
          if t1 - t0 < 0.006 then loop (r : rows) else pure (r : rows)
    rows' <- loop (wRows w)
    pure w { wRows = rows', wImg = makeImg env rows' }

draw :: Env -> World -> Picture
draw env w = view env (
  [ hudTitle env "From theta to zeta: inversion becomes xi(s) = xi(1 - s)"
      "Click/drag choose s   Left/Right real part   Up/Down imaginary part   C onto Re s = 1/2   S save (SVG)"
  , wImg w, Color (col linec) (frameTL 1 (bx p) (by p) (bw p) (bh p))
  , Color (col ink) (dashLine 1 cxl (by p) cxl (by p + bh p) 5 5)
  , note "xi(s) coloured (the s plane)" (bx p) (by p - 26) ink 14, note "dashed: Re s = 1/2" (bx p) (by p - 8) dimc 14 ]
  ++ [ noteC (showM r) (fst (toScr env (i2d r :+ 0))) (by p + bh p + 12) dimc 14 | r <- [-2 .. 3 :: Int] ]
  ++ [ noteR (showM im ++ "i") (bx p - 5) (snd (toScr env (0 :+ i2d im)) + 5) dimc 14 | im <- [-20, -10 .. 20 :: Int] ]
  ++ concat [ [ Color (makeColorI 0 0 0 170) (ringAt qx qy 13 4), Color (col c) (ringAt qx qy 13 2)
              , Color (makeColorI 0 0 0 150) (rectTL (qx + 9) (qy - 20) (textW nm 14 + 12) 18), note nm (qx + 14) (qy - 6) c 14 ]
            | (pt, c, nm) <- [(s, gold, "s"), (s1, aqua, "1 - s")], let (qx, qy) = toScr env pt, not (qy < by p || qy > by p + bh p) ]
  ++ [ panelBox px 104 pw 250
     , note ("s = " ++ cStr s 3) (px + 20) 136 gold 19, note ("1 - s = " ++ cStr s1 3) (px + 320) 136 aqua 19
     , note "theta integral" (px + 20) 170 dimc 14, note ("Lambda(s) = " ++ (if nearPole then "(infinite next to s = 0, 1)" else cStr lt 9)) (px + 160) 170 ink 16
     , note "Gamma x zeta" (px + 20) 198 dimc 14, note ("Lambda(s) = " ++ (if nearPole then "-" else cStr lg 9)) (px + 160) 198 gold 16
     , note "at 1 - s" (px + 20) 226 dimc 14, note ("Lambda(1 - s) = " ++ (if nearPole then "-" else cStr lg1 9)) (px + 160) 226 aqua 16 ]
  ++ (if nearPole then [] else [ note "differences" (px + 690) 170 dimc 14, note (fmtE (cDist lt lg) 1) (px + 690) 198 okc 14, note (fmtE (cDist lg lg1) 1) (px + 690) 226 okc 14 ])
  ++ [ Color (col linec) (Line [(px + 20, 244), (px + pw - 20, 244)])
     , note ("xi(s) = " ++ cStr (if nearPole then xt else xs) 9) (px + 20) 276 gold 18
     , note ("xi(1 - s) = " ++ cStr (if nearPole then xiTheta s1 else xs1) 9) (px + 20) 306 aqua 18
     , note "(xi = (1/2) s(s - 1) Lambda)" (px + 580) 276 dimc 14
     , note "[classical] xi(0) = xi(1) = 1/2. On Re s = 1/2, xi is real" (px + 20) 338 dimc 14
     , plotAxes g "t" "integrand (real part): psi(t) t^(s/2)/t gold, psi(t) t^((1-s)/2)/t aqua" [1, 2, 3, 4, 5] [0]
     , Color (col linec) (Line [(gx g, gY g 0), (gx g + gw g, gY g 0)])
     , drawCurve g ts f1 gold 2, drawCurve g ts f2' aqua 2
     , plotAxes g2 "t" "xi(1/2 + it), rescaled: crossings of 0 = zeta zeros (14.13, 21.02, 25.01)" [0, 7, 14, 21, 28] [0]
     , Color (col linec) (Line [(gx g2, gY g2 0), (gx g2 + gw g2, gY g2 0)])
     , drawCurve g2 (fst (wCrit w)) (snd (wCrit w)) rose 2 ]
  ++ [ Color (col gold) (lineW 1.5 (gX g2 (abs (im' s)), gy g2) (gX g2 (abs (im' s)), gy g2 + gh g2)) | abs (re' s - 0.5) < 0.02 && abs (im' s) <= 28 ]
  ++ [ drawSelfTest env (wTest w) ])
  where
    p = planeBox env
    s = wS w
    s1 = (1 - re' s) :+ negate (im' s)
    cxl = fst (toScr env (0.5 :+ 0))
    px = 420
    pw = envW env - px - 30
    nearPole = cAbs s < 0.03 || cAbs s1 < 0.03
    lt = lambdaTheta s
    lg = lambdaGamma s
    lg1 = lambdaGamma s1
    xs = xiFrom lg s
    xs1 = xiFrom lg1 s1
    xt = xiTheta s
    samples = [ (t, pp * a * cos ph, pp * c * cos ph) | i <- [0 .. 200 :: Int], let t = 1 + i2d i / 50; u = log t; pp = psiTh t / t
                                                     , let a = exp (u * re' s / 2); c = exp (u * (1 - re' s) / 2); ph = u * im' s / 2 ]
    ts = [ t | (t, _, _) <- samples ]
    f1 = [ v | (_, v, _) <- samples ]
    f2' = [ v | (_, _, v) <- samples ]
    big = maximum (1e-9 : concat [ [abs a, abs b] | (_, a, b) <- samples ])
    g = G (px + 40) 400 (pw - 60) 130 1 5 (-big * 1.1) (big * 1.1)
    cv = snd (wCrit w)
    lo = minimum (0 : cv)
    hi = maximum (0 : cv)
    g2 = G (px + 40) 596 (pw - 60) 110 0 28 (lo - 0.12 * (hi - lo)) (hi + 0.12 * (hi - lo))

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (SpecialKey KeyRight) Down _ _ -> pure (fixS (re' (wS w) + 0.1) (im' (wS w)))
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure (fixS (re' (wS w) - 0.1) (im' (wS w)))
  EventKey (SpecialKey KeyUp) Down _ _ -> pure (fixS (re' (wS w)) (im' (wS w) + 0.5))
  EventKey (SpecialKey KeyDown) Down _ _ -> pure (fixS (re' (wS w)) (im' (wS w) - 0.5))
  EventKey (Char c) Down _ _
    | c == 'c' || c == 'C' -> pure (fixS 0.5 (im' (wS w)))
    | c == 's' || c == 'S' -> saveSvg "theta_to_zeta" env (draw env w) >> pure w
  _ -> pure w
  where fixS a b = w { wS = clampv (i2d (jsRound (a * 1000)) / 1000) re0 re1 :+ clampv (i2d (jsRound (b * 1000)) / 1000) imLo imHi }

-- ---------- やってみよう ----------
-- 1. s を動かして、金（s での値）と水色（1 − s での値）の Λ がいつも同じになることを確かめよう。2 つは別々に計算している
-- 2. 色分けの図は、点 s = 1/2 のまわりに 180° 回しても同じ模様。点線の上で色が集まっている点（全部の色が出会う点）が、ξ のゼロ点
-- 3. C で点線の上に乗せ、↑ で t = 14 のあたりへ。ξ(s) の符号が変わるところを探そう。下のグラフが 0 を横切る場所と合う？
-- 4. s = 2 では Λ(2) = π^(−1)·Γ(1)·ζ(2) = π/6 = 0.5235987…。1 − s = −1 でも同じ値。ζ(−1) = −1/12 が出てくる

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let pts = [0.3 :+ 0, 2 :+ 0, 0.5 :+ 3]
      one s = (1 - re' s) :+ negate (im' s)
      w1 = maximum (0 : [ cDist (lambdaTheta s) (lambdaGamma s) | s <- pts ])
      w2 = maximum (0 : [ cDist (lambdaTheta (one s)) (lambdaGamma (one s)) | s <- pts ])
      w3 = maximum (0 : [ cDist (xiFrom (lambdaGamma s) s) (xiFrom (lambdaGamma (one s)) (one s)) | s <- pts ])
      l2 = re' (lambdaTheta (2 :+ 0))
      z = findZero 14 14.5
      cv = critCurve 280 28
  in [ ("s = 0.3, 2, 0.5 + 3i：テータの積分の Λ(s) = 別の計算 π^(−s/2)·Γ(s/2)·ζ(s)（差 < 1e-8）", w1 < 1e-8)
     , ("1 − s = 0.7, −1, 0.5 − 3i でも一致（差 < 1e-8）", w2 < 1e-8)
     , ("関数等式 ξ(s) = ξ(1 − s)：両側を「別の計算」でそれぞれ出してくらべる（3 点、差 < 1e-8）", w3 < 1e-8)
     , ("ζ(2) = π²/6、ζ(−1) = −1/12、Γ(1/2) = √π、Γ(5) = 24（級数と近似式の確認、1e-10）"
       , near (re' (cZeta 2)) (pi * pi / 6) 1e-10 && near (re' (cZeta (-1))) (-1 / 12) 1e-10 && near (re' (cGamma 0.5)) (sqrt pi) 1e-10 && near (re' (cGamma 5)) 24 1e-10)
     , ("Λ(2) = π/6（ζ(2) = π²/6 から）：テータの積分の値 " ++ toFixed l2 10, near l2 (pi / 6) 1e-10 && near (re' (xiTheta 2)) (pi / 6) 1e-10)
     , ("切らない積分 ∫_0^∞ ψ(t)·t^(s/2) dt/t = π^(−s/2)·Γ(s/2)·ζ(s)（s = 2, 3、差 < 1e-8）", near (mellinDirect 2) (re' (lambdaGamma 2)) 1e-8 && near (mellinDirect 3) (re' (lambdaGamma 3)) 1e-8)
     , ("ξ(0) = ξ(1) = 1/2、Re s = 1/2 の上では実数（t = 3, 10 で虚部 < 1e-12）"
       , near (re' (xiTheta 0)) 0.5 1e-12 && near (re' (xiTheta 1)) 0.5 1e-12 && abs (im' (xiTheta (0.5 :+ 3))) < 1e-12 && abs (im' (xiFrom (lambdaGamma (0.5 :+ 10)) (0.5 :+ 10))) < 1e-10)
     , ("ξ(1/2 + it) は t = " ++ toFixed z 4 ++ " で 0 を横切る（14.134 と 14.136 のあいだ）。0 ≤ t ≤ 28 で横切るのは 3 回", z > 14.134 && z < 14.136 && signChanges (snd cv) == 3) ]

-- ==================================================
-- ここから下は「テータ関数の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 整数の計算（数え上げ、約数、類数、係数）は正確な整数（Int は 64 ビット、大きくなるところは Integer）。
-- テータ関数の値や積分は Double（倍精度）、描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（夜の格子：深い藍の地、やわらかい白の文字、金と水色のしるし）
type RGB = (Float, Float, Float)

night, ink, gold, aqua, rose, okc, badc, dimc, panelc, linec :: RGB
night = (17, 19, 46)                          -- 背景（夜の藍）
ink = (234, 236, 247)                         -- 文字（やわらかい白）
gold = (244, 200, 92)
aqua = (96, 216, 208)
rose = (246, 138, 156)
okc = (130, 224, 154)
badc = (255, 120, 110)
dimc = (160, 165, 202)
panelc = (27, 30, 66)
linec = (64, 69, 122)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

w8 :: Float -> Word8                          -- 0〜255 の小数を画素の 1 バイトに
w8 v = if isNaN v then 0 else fromIntegral (max 0 (min 255 (round v :: Int)))

-- clampv(v, a, b)：はさむ（NaN なら a に戻す）
clampv :: Double -> Double -> Double -> Double
clampv v a b = if isNaN v then a else if v < a then a else if v > b then b else v

clampI :: Int -> Int -> Int -> Int
clampI v a b = max a (min b v)

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

f2 :: Double -> Float                         -- 描くときの Float（NaN は 0）
f2 v = if isFin v then realToFrac v else 0

i2f :: Int -> Float
i2f = fromIntegral

i2d :: Int -> Double
i2d = fromIntegral

floorI :: Double -> Int
floorI v = if isNaN v || isInfinite v then 0 else floor (clampv v (-1e15) 1e15)

jsRound :: Double -> Int                      -- Math.round（.5 は大きいほうへ）
jsRound v = floorI (v + 0.5)

-- JavaScript の a % b（小数。符号は a と同じ。ちょうどの計算）
fmodD :: Double -> Double -> Double
fmodD a b
  | not (isFin a) || b == 0 = 0
  | abs (a / b) < 1e18 = a - b * fromIntegral (truncate (a / b) :: Int)
  | otherwise = a - b * fromIntegral (truncate (a / b) :: Integer)

at' :: [a] -> Int -> a -> a                   -- リストの i 番目（なければ d）
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

lastOr :: a -> [a] -> a
lastOr d xs = if null xs then d else last xs

joinWith :: String -> [String] -> String      -- JavaScript の join
joinWith sep xs = case xs of
  [] -> ""
  (x : rest) -> x ++ concatMap (sep ++) rest

-- 数を書く。toFixed は JavaScript の v.toFixed(d) と同じ（ちょうどの 10 進で丸める）
toFixed :: Double -> Int -> String
toFixed v d
  | isNaN v = "NaN"
  | isInfinite v = if v > 0 then "Infinity" else "-Infinity"
  | otherwise = (if v < 0 then "-" else "") ++ fixedDigits n d
  where n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer

fixedDigits :: Integer -> Int -> String
fixedDigits n d =
  let ds = show n
      padded = replicate (d + 1 - length ds) '0' ++ ds
      (ip, fp) = splitAt (length padded - d) padded
  in if d > 0 then ip ++ "." ++ fp else ip

-- p5.js 版の fmtN：toFixed(d)、"-0.00" は "0.00" に、マイナスは "−"
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = let s = toFixed v d
                    s' = if take 1 s == "-" && all (`elem` "0.") (drop 1 s) then drop 1 s else s
                in case s' of
                     ('-' : r) -> '−' : r
                     _ -> s'

-- p5.js 版の fmtE：1.2 × 10^−13 の形
fmtE :: Double -> Int -> String
fmtE v d
  | isNaN v = "?"
  | v == 0 = "0"
  | otherwise = repl (toExpN d v)
  where repl s = case s of
          ('e' : '-' : r) -> " × 10^−" ++ r
          ('e' : '+' : r) -> " × 10^" ++ r
          (c : r) -> c : repl r
          [] -> []

-- v.toExponential(d)
toExpN :: Int -> Double -> String
toExpN d v
  | not (isFin v) = jsNum v
  | v == 0 = "0" ++ (if d > 0 then "." ++ replicate d '0' else "") ++ "e+0"
  | otherwise =
      let (n2, e2) = sigDigits (d + 1) v
          ds = show n2
      in (if v < 0 then "-" else "") ++ take 1 ds ++ (if d > 0 then "." ++ drop 1 ds else "") ++ "e" ++ (if e2 >= 0 then "+" else "-") ++ show (abs e2)

-- 有効数字 k 桁：(k 桁の整数, 先頭の桁の指数)
sigDigits :: Int -> Double -> (Integer, Int)
sigDigits k v =
  let a = toRational (abs v)
      top = 10 ^ k :: Integer
      e0 = floor (logBase 10 (abs v)) :: Int
      pick e = (floor (a / (10 ^^ (e - k + 1)) + 1 / 2) :: Integer, e)
      (n1, e1) = let (n, e) = pick e0 in if n >= top then pick (e0 + 1) else if n < top `div` 10 then pick (e0 - 1) else (n, e)
  in if n1 >= top then (n1 `div` 10, e1 + 1) else (n1, e1)

-- v.toPrecision(k)（文字列。0.00400 のように末尾の 0 も残す）
toPrecisionS :: Int -> Double -> String
toPrecisionS k v
  | not (isFin v) = jsNum v
  | v == 0 = if k > 1 then "0." ++ replicate (k - 1) '0' else "0"
  | otherwise =
      let (n2, e2) = sigDigits k v
          ds = show n2
          sg = if v < 0 then "-" else ""
      in sg ++ if e2 < -6 || e2 >= k then take 1 ds ++ (if k > 1 then "." ++ drop 1 ds else "") ++ "e" ++ (if e2 >= 0 then "+" else "-") ++ show (abs e2)
               else if e2 >= 0 then take (e2 + 1) ds ++ (if k > e2 + 1 then "." ++ drop (e2 + 1) ds else "")
               else "0." ++ replicate (negate e2 - 1) '0' ++ ds

-- +v.toPrecision(k) を String にしたもの（目盛りの数）
precN :: Int -> Double -> String
precN k v
  | not (isFin v) || v == 0 = jsNum v
  | otherwise = let (n2, e2) = sigDigits k v
                    r = fromRational (fromIntegral n2 * 10 ^^ (e2 - k + 1)) :: Double
                in jsNum (if v < 0 then negate r else r)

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

-- 整数を書く（マイナスは "−"。p5.js 版の String(v).replace('-', '−')）
showM :: (Show a, Integral a) => a -> String
showM v = if v < 0 then '−' : show (negate v) else show v

-- リストの要素を全部、今すぐ計算する
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs
-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- 画面の文字は ASCII だけ（記号は近い ASCII に直す）
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '∞' -> "inf"; '−' -> "-"; '×' -> "x"; '≈' -> "~"; '≤' -> "<="; '≥' -> ">="; '→' -> "->"; '←' -> "<-"
          '·' -> "."; '…' -> "..."; '✓' -> "OK"; '✗' -> "x"; 'π' -> "pi"; 'θ' -> "theta"; 'ϑ' -> "theta"
          'τ' -> "tau"; '²' -> "^2"; '³' -> "^3"; '⁴' -> "^4"; '±' -> "+-"; 'ξ' -> "xi"; 'ζ' -> "zeta"; 'Λ' -> "Lambda"
          'Γ' -> "Gamma"; 'χ' -> "chi"; 'ψ' -> "psi"; 'Σ' -> "sum "; 'Π' -> "prod "; '√' -> "sqrt"; '≠' -> "!="
          '≡' -> "="; '⇔' -> "<->"; '—' -> "-"; '　' -> "  "
          _ -> if fromEnum c < 128 then [c] else "?"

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

sayRM :: String -> Float -> Float -> Float -> Color -> Picture
sayRM s x y size c = sayR s x (y + size * 0.4) size c

sayLM :: String -> Float -> Float -> Float -> Color -> Picture
sayLM s x y size c = say s x (y + size * 0.4) size c

-- p5.js 版の note・noteC・noteR（大きさは 14 より小さくしない）
note, noteC, noteR :: String -> Float -> Float -> RGB -> Float -> Picture
note s x y c sz = say s x y (max 14 sz) (col c)
noteC s x y c sz = sayM s x y (max 14 sz) (col c)
noteR s x y c sz = sayR s x y (max 14 sz) (col c)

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
ringAt x y d wt = if wt <= 1 then Translate x y (Circle (max 0 d / 2)) else Translate x y (ring (max 0 d / 2) wt)

-- 左上が (x, y) の塗りつぶした長方形
rectTL :: Float -> Float -> Float -> Float -> Picture
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

-- 左上が (x, y) の長方形の枠（太さ wt）
frameTL :: Float -> Float -> Float -> Float -> Float -> Picture
frameTL wt x y w h = if wt <= 1 then Line [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]
                     else thickPath wt [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y - wt / 2)]

-- 枠つきの長方形（塗り f、枠 s、太さ wt）
boxTL :: RGB -> RGB -> Float -> Float -> Float -> Float -> Float -> Picture
boxTL f s wt x y w h = Pictures [Color (col f) (rectTL x y w h), Color (col s) (frameTL wt x y w h)]

-- 太さ wt の線分（1 以下は細い線）
lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

-- 折れ線（点が 2 つ以上あるときだけ）
polyW :: Float -> [(Float, Float)] -> Picture
polyW wt pts = case pts of
  (_ : _ : _) -> if wt <= 1 then Line pts else thickPath wt pts
  _ -> Blank

-- 点線
dashLine :: Float -> Float -> Float -> Float -> Float -> Float -> Float -> Picture
dashLine wt x1 y1 x2 y2 on off =
  let l = sqrt ((x2 - x1) ^ (2 :: Int) + (y2 - y1) ^ (2 :: Int))
      per = on + off
      p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)
  in if not (l > 0) || not (per > 0) then Blank else
       Pictures [ lineW wt (p s) (p (min l (s + on))) | s <- takeWhile (< l) (iterate (+ per) 0) ]

-- 円弧（中心、半径、角度 a0 → a1。p5.js と同じく y は下向き）
arcPts :: Float -> Float -> Float -> Float -> Float -> Int -> [(Float, Float)]
arcPts cx cy r a0 a1 n = [ (cx + r * cos a, cy + r * sin a) | k <- [0 .. n], let a = a0 + (a1 - a0) * i2f k / i2f n ]

-- パネル（p5.js 版の panelBox）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = boxTL panelc linec 1 x y w h

-- 左上の見出し・確かさの段階（[classical]）・操作の説明（幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = hudTitleT env t s "[classical]"

hudTitleT :: Env -> String -> String -> String -> Picture
hudTitleT env t s tier = Pictures (say t 30 38 22 (col ink) : say tier (30 + textW t 22 + 14) 37 15 (col gold)
  : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])

-- 画像を (x, y) から幅 dw・高さ dh に広げて描く（f x y = 色。y は上から）
imgPic :: Float -> Float -> Float -> Float -> Int -> Int -> (Int -> Int -> (Word8, Word8, Word8)) -> Picture
imgPic x y dw dh iw ih f =
  if iw <= 0 || ih <= 0 then Blank
  else Translate (x + dw / 2) (y + dh / 2) (Scale (dw / i2f iw) (negate dh / i2f ih) (pixelImage iw ih 1 f))
-- ---- 複素数の道具（Data.Complex の Double）
type C = Complex Double

re', im' :: C -> Double
re' = realPart
im' = imagPart

cAbs :: C -> Double
cAbs = magnitude

cArg :: C -> Double
cArg (a :+ b) = atan2 b a

cExpP :: C -> C
cExpP (a :+ b) = let e = exp a in (e * cos b) :+ (e * sin b)

cSqrtP :: C -> C                              -- 実部が 0 以上の方の平方根
cSqrtP z = let r = sqrt (cAbs z); t = cArg z / 2 in (r * cos t) :+ (r * sin t)

cPowR :: Double -> C -> C                     -- 正の実数 x の複素数乗 x^s
cPowR x (a :+ b) = let l = log x in cExpP ((a * l) :+ (b * l))

cDist :: C -> C -> Double
cDist a b = cAbs (a - b)

cStr :: C -> Int -> String
cStr (a :+ b) d = fmtN a d ++ (if b < -0.5 * 10 ^^ negate d then " − " else " + ") ++ fmtN (abs b) d ++ " i"
-- ---- テータ関数の値（級数を、項が 1e-17 より小さくなるまで足す）
-- ϑ(t) = Σ e^(−π n² t)（n は全部の整数）。t > 0。(値, 足した n の数)
thetaDirect :: Double -> (Double, Int)
thetaDirect t = go 1 1
  where
    go :: Double -> Int -> (Double, Int)
    go v n
      | n >= 5000 = (v, n)
      | otherwise = let e = exp (negate pi * i2d n * i2d n * t)
                        v' = v + 2 * e
                    in if e < 1e-17 then (v', n) else go v' (n + 1)

thetaFast :: Double -> Double                 -- 反転公式で、いつも速い側を使う
thetaFast t = if t >= 1 then fst (thetaDirect t) else fst (thetaDirect (1 / t)) / sqrt t

-- θ(τ) = Σ e^(πi n² τ)、τ = x + iy（y > 0）
thetaTau :: Double -> Double -> C
thetaTau x y = go 1 0 1
  where
    go :: Double -> Double -> Int -> C
    go re im n
      | n >= 400 = re :+ im
      | otherwise = let e = exp (negate pi * i2d n * i2d n * y) in
          if e < 1e-17 then re :+ im
          else let ph = pi * fmodD (i2d (n * n) * x) 2 in go (re + 2 * e * cos ph) (im + 2 * e * sin ph) (n + 1)

-- 偏角 → 色あい、v（0〜1）→ 明るさ。0〜255 の (r, g, b)
phaseRGB :: Double -> Double -> RGB
phaseRGB ang v =
  let h = fmodD (fmodD (ang / (2 * pi)) 1 + 1) 1 * 6
      k = floorI h
      f = h - i2d k
      s = 0.72
      p = v * (1 - s)
      q = v * (1 - s * f)
      u = v * (1 - s * (1 - f))
      (r, g, b) = case k of
        0 -> (v, u, p)
        1 -> (q, v, p)
        2 -> (p, v, u)
        3 -> (p, q, v)
        4 -> (u, p, v)
        _ -> (v, p, q)
  in (realToFrac (255 * r), realToFrac (255 * g), realToFrac (255 * b))
-- ---- ガンマ関数とゼータ関数（テータを使わない、別の計算。くらべる相手にする）
lancz :: [Double]
lancz = [0.99999999999980993, 676.5203681218851, -1259.1392167224028, 771.32342877765313, -176.61502916214059, 12.507343278686905, -0.13857109526572012, 9.9843695780195716e-6, 1.5056327351493116e-7]

-- 複素数のガンマ関数（よく使われる近似式。実部が小さいときは反転公式 Γ(s)Γ(1 − s) = π / sin(πs)）
cGamma :: C -> C
cGamma s@(s0 :+ s1)
  | s0 < 0.5 = let p0 = pi * s0
                   p1 = pi * s1
                   sn = (sin p0 * cosh p1) :+ (cos p0 * sinh p1)
               in (pi :+ 0) / (sn * cGamma ((1 - s0) :+ negate s1))
  | otherwise =
      let z = (s0 - 1) :+ s1
          x = foldl' (\acc (i, l) -> acc + (l :+ 0) / ((re' z + i2d i) :+ im' z)) (headOr 1 lancz :+ 0) (zip [1 :: Int ..] (drop 1 lancz))
          t = (re' z + 7.5) :+ im' z
          lt = log (cAbs t) :+ cArg t
          pw = cExpP (((re' z + 0.5) :+ im' z) * lt)
      in ((sqrt (2 * pi) :+ 0) * pw) * (cExpP (negate (re' t) :+ negate (im' t)) * x)

etaN :: Int
etaN = 40

etaD :: U.Vector Double                       -- 収束を速める重み（累積和）
etaD = U.fromList (drop 1 (scanl (+) 0 cs))
  where cs = scanl (\c k -> c * (i2d (etaN + k - 1) * 4 * i2d (etaN - k + 1) / (i2d (2 * k - 1) * i2d (2 * k)))) 1 [1 .. etaN]

-- ζ(s)：符号が交互の級数 η(s) = Σ (−1)^(n−1) / n^s を、収束を速める重みをつけて足し、ζ = η / (1 − 2^(1−s))
cZeta :: C -> C
cZeta s@(s0 :+ s1) =
  let dn = etaD U.! etaN
      sm = foldl' (\acc k -> let w = (if even k then 1 else -1) * (etaD U.! k - dn)
                                 p = cPowR (i2d (k + 1)) (negate s0 :+ negate s1)
                             in acc + ((w * re' p) :+ (w * im' p))) 0 [0 .. etaN - 1]
      eta = (negate (re' sm) / dn) :+ (negate (im' sm) / dn)
  in eta / (1 - cPowR 2 ((1 - s0) :+ negate s1))

lambdaGamma :: C -> C                         -- Λ(s) = π^(−s/2)·Γ(s/2)·ζ(s)
lambdaGamma s = let h = s / 2 in (cPowR pi (negate h) * cGamma h) * cZeta s

psiTh :: Double -> Double                     -- ψ(t) = Σ_{n ≥ 1} e^(−π n² t) = (ϑ(t) − 1) / 2
psiTh t = (thetaFast t - 1) / 2

psiH :: Double
psiH = 0.002

psiM :: Int
psiM = 1800

-- u = 0 … 3.6 を 1800 等分（t = e^u は 1 … 36.6。その先の ψ は 1e-49 より小さい）
psiTab :: U.Vector Double
psiTab = U.generate (psiM + 1) (\k -> let t = exp (i2d k * psiH) in go t 0 1)
  where
    go :: Double -> Double -> Int -> Double
    go t v n | n >= 60 = v
             | otherwise = let e = exp (negate pi * i2d n * i2d n * t)
                               v' = v + e
                           in if e < 1e-20 * v' then v' else go t v' (n + 1)

-- シンプソンの重みを掛けた ψ（psiTab × 重み × h / 3）
psiW :: U.Vector Double
psiW = U.imap (\k p -> (if k == 0 || k == psiM then 1 else if odd k then 4 else 2) * p * psiH / 3) psiTab

-- I(s) = ∫_1^∞ ψ(t)·(t^(s/2) + t^((1−s)/2)) dt/t。t = e^u と置いてシンプソンの公式。s と 1 − s を入れかえても同じ式
thetaIntegral :: C -> C
thetaIntegral (s0 :+ s1) =
  let a = s0 / 2
      b = s1 / 2
      step (!r, !i) k = let u = i2d k * psiH
                            w = U.unsafeIndex psiW k
                            e1 = exp (u * a)
                            e2 = exp (u * (0.5 - a))
                        in (r + w * (e1 + e2) * cos (u * b), i + w * (e1 - e2) * sin (u * b))
      (rr, ii) = foldl' step (0, 0) [0 .. psiM]
  in rr :+ ii

lambdaTheta :: C -> C                         -- Λ(s) = I(s) − 1/s − 1/(1 − s)
lambdaTheta s = thetaIntegral s - 1 / s - 1 / (1 - s)

xiTheta :: C -> C                             -- ξ(s) = 1/2 + (1/2)·s(s − 1)·I(s)
xiTheta s = let q = (s * (s - 1)) * thetaIntegral s in (0.5 + re' q / 2) :+ (im' q / 2)

xiFrom :: C -> C -> C                         -- ξ(s) = (1/2)·s(s − 1)·Λ(s)
xiFrom lam s = (0.5 * (s * (s - 1))) * lam
-- ---- グラフの道具：g = { x, y, w, h, x0, x1, y0, y1 }
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX :: G -> Double -> Float
gX g v = gx g + f2 (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g

gY :: G -> Double -> Float
gY g v = gy g + gh g - f2 (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures (
  [ panelBox (gx g) (gy g) (gw g) (gh g) ]
  ++ [ sayC (precN 4 v) (gX g v) (gy g + gh g + 16) 14 (col dimc) | v <- xt ]
  ++ [ sayRM (precN 4 v) (gx g - 5) (gY g v) 14 (col dimc) | v <- yt ]
  ++ [ sayR xl (gx g + gw g) (gy g + gh g + 34) 14 (col ink), say yl (gx g) (gy g - 8) 14 (col ink) ])

drawCurve :: G -> [Double] -> [Double] -> RGB -> Float -> Picture
drawCurve g xs ys c sw = Color (col c) (polyW sw [ (gX g x, gY g y) | (x, y) <- zip xs ys, isFin y ])

legend :: Float -> Float -> [(RGB, String)] -> Picture   -- [(色, 名前)]
legend x y items = Pictures (concat [ [ Color (col c) (lineW 3 (x, yy) (x + 18, yy)), sayLM s (x + 26) yy 14 (col ink) ]
                                    | (k, (c, s)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ])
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
drawSelfTest env rs = say (selfTestLine rs) (envW env - 230) (envH env - 14) 14 (if all snd rs then col okc else col badc)
