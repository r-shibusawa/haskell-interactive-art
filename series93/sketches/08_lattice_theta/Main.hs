-- ============================================
-- 08 格子のテータ級数 ─ 【古典】格子（2 つのベクトル e1, e2 の整数倍の和でできる点の集まり）で、原点から距離 √n の点の数 N(n) を数える。
-- これを係数にした級数 Σ N(n)·q^n が格子のテータ級数。正方格子なら 01 の θ²（係数は r2(n)）、六角格子なら 1, 6, 0, 6, 6, 0, 0, 12, …。
-- 殻（から）ごとの個数の列は、格子の形で決まる「音色」のようなもの。基底の矢印をドラッグすると、列が変わる。
-- 反転公式も格子ごとにある：Θ_L(t) = Θ_L*(1/t) / (面積·t)（L* は双対格子）。平面のタイルと格子はシリーズ 32・33
-- 操作：ドラッグ 矢印の先を動かす　1 正方格子　2 六角格子　3 長方形の格子　S 画面を保存（SVG）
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

rMax :: Double
rMax = 5.2                                    -- ★ 数える半径（原点からの距離）

type V = (Double, Double)

data World = World
  { wE1, wE2 :: !V                            -- 基底
  , wGrab :: !Int                             -- つかんでいる矢印（0 = なし、1 = e1、2 = e2）
  , wPts :: [(Double, Double, Double)]        -- 半径 rMax の中の格子点 (x, y, 距離²)
  , wShells :: [(Double, Int)]                -- 殻：(距離², 個数)
  , wTest :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "93-08 Lattice theta series" world0)
  { skBack  = col night
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \_ _ w -> pure w
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = rebuild (World (1, 0) (0.5, sqrt 3 / 2) 0 [] [] [])   -- ★ 最初の基底（六角格子）

rebuild :: World -> World
rebuild w = let p = latPoints (wE1 w) (wE2 w) rMax in w { wPts = p, wShells = shellList p }

-- 半径 rmax の中の格子点 m·a + n·b を全部（逆行列で m, n の範囲を決める）
latPoints :: V -> V -> Double -> [(Double, Double, Double)]
latPoints a@(a0, a1) b@(b0, b1) rmax =
  let det = a0 * b1 - a1 * b0
      mm = ceiling (rmax * hyp2 b / abs det) :: Int
      nm = ceiling (rmax * hyp2 a / abs det) :: Int
  in if not (abs det > 1e-9) then [] else
       [ (x, y, q) | m <- [negate mm .. mm], n <- [negate nm .. nm], let x = i2d m * a0 + i2d n * b0; y = i2d m * a1 + i2d n * b1; q = x * x + y * y
                   , q <= rmax * rmax + 1e-9 ]

hyp2 :: V -> Double
hyp2 (x, y) = cAbs (x :+ y)

-- 距離の 2 乗が同じ（差 1e-6 以内）点をまとめる → [(距離², 個数)]
shellList :: [(Double, Double, Double)] -> [(Double, Int)]
shellList pts = reverse (foldl' add [] (sort [ q | (_, _, q) <- pts ]))
  where add acc q = case acc of
          ((q0, c) : rest) | abs (q0 - q) < 1e-6 -> (q0, c + 1) : rest
          _ -> (q, 1) : acc

latTheta :: V -> V -> Double -> Double        -- Θ_L(t) = Σ e^(−π t |v|²)
latTheta a b t = foldl' (\s (_, _, q) -> s + exp (negate pi * t * q)) 0 (latPoints a b (sqrt (40 / (pi * t))))

dualBasis :: V -> V -> (V, V)                 -- 双対格子の基底
dualBasis (a0, a1) (b0, b1) = let det = a0 * b1 - a1 * b0 in ((b1 / det, negate b0 / det), (negate a1 / det, a0 / det))

validBasis :: V -> V -> Bool                  -- つぶれた格子（面積が小さすぎる）にはしない
validBasis a@(a0, a1) b@(b0, b1) = let la = hyp2 a; lb = hyp2 b in la >= 0.6 && la <= 2.4 && lb >= 0.6 && lb <= 2.4 && abs (a0 * b1 - a1 * b0) >= 0.35

shellColor :: Int -> RGB
shellColor k = phaseRGB (0.55 + i2d k * 2.4) 1

cnt :: [(Double, Int)] -> Double -> Int
cnt sh n = headOr 0 [ c | (q, c) <- sh, abs (q - n) < 1e-6 ]

draw :: Env -> World -> Picture
draw env w = view env (
  [ hudTitle env "Lattice theta series: count the points shell by shell"
      "Drag move the arrow tips   1 square lattice   2 hexagonal   3 rectangular   S save (SVG)" ]
  ++ [ Color (colA 70 (shellColor k)) (ringAt cx cy (2 * f2 (sqrt q) * u) 1) | (k, (q, _)) <- zip [0 ..] sh, k > 0 && k < 14 ]
  ++ [ Color (col c) (circleAt (cx + f2 x * u) (cy - f2 y * u) (if k < 14 then 8 else 5))
     | (x, y, q) <- wPts w, let k = length (takeWhile (\(s, _) -> abs (s - q) >= 1e-6) sh); c = if k == 0 then ink else if k < 14 then shellColor k else dimc ]
  ++ concat [ [ Color (col c) (lineW 3 (cx, cy) (tx, ty)), Color (col c) (circleAt tx ty 15), note nm (tx + 10) (ty - 10) c 15 ]
            | ((vx', vy'), c, nm) <- [(wE1 w, gold, "e1"), (wE2 w, aqua, "e2")], let tx = cx + f2 vx' * u; ty = cy - f2 vy' * u ]
  ++ [ plotAxes g "squared distance n" "points per shell N(n) (the lattice's \"timbre\")" [0, 5, 10, 15, 20, 25] [0, 6, 12] ]
  ++ [ Color (col (if k == 0 then ink else if k < 14 then shellColor k else dimc)) (lineW 3 (gX g q, gY g 0) (gX g q, gY g (i2d (min c 14)))) | (k, (q, c)) <- zip [0 :: Int ..] sh ]
  ++ [ panelBox px 350 pw 330, note "from the inside: distance^2 -> number of points" (px + 20) 380 ink 15 ]
  ++ concat [ [ note (fmtN q (if abs (q - i2d (jsRound q)) < 1e-6 then 0 else 2)) x y (if k == 0 then ink else shellColor k) 15
              , note (show c ++ " pts") x (y + 22) ink 16 ]
            | (k, (q, c)) <- zip [0 :: Int ..] (take 12 sh), let x = px + 20 + i2f (k `mod` 6) * ((pw - 40) / 6); y = 410 + i2f (k `div` 6) * 52 ]
  ++ [ if isInt then note ("N(0), N(1), N(2), ... = " ++ joinWith ", " [ show (cnt sh (i2d n)) | n <- [0 .. 16 :: Int] ] ++ ", ...") (px + 20) 528 gold 15
       else note "squared distances are not integers (scattered shells)" (px + 20) 528 dimc 14
     , note ("e1 = (" ++ fmtN (fst e1) 2 ++ ", " ++ fmtN (snd e1) 2 ++ ")  e2 = (" ++ fmtN (fst e2) 2 ++ ", " ++ fmtN (snd e2) 2 ++ ")  area " ++ fmtN ar 4) (px + 20) 566 dimc 14
     , note ("Theta_L(1) = sum e^(-pi |v|^2) = " ++ fmtN th 10) (px + 20) 598 aqua 16
     , note ("Theta_L*(1) / area = " ++ fmtN thd 10 ++ "  (dual lattice)") (px + 20) 624 rose 16
     , note ("difference " ++ fmtE (abs (th - thd)) 1 ++ "   [classical] 2-D Poisson summation") (px + 20) 648 okc 14
     , note "The first shell holds at most 6 points (hexagonal lattice)" (px + 20) 670 dimc 14
     , drawSelfTest env (wTest w) ])
  where
    cx = 330
    cy = 420
    u = 50
    sh = wShells w
    e1 = wE1 w
    e2 = wE2 w
    px = 660
    pw = envW env - px - 30
    ar = abs (fst e1 * snd e2 - snd e1 * fst e2)
    g = G px 130 pw 170 0 (rMax * rMax) 0 14
    isInt = all (\(q, _) -> abs (q - i2d (jsRound q)) < 1e-6) (take 12 sh)
    (d1, d2) = dualBasis e1 e2
    th = latTheta e1 e2 1
    thd = latTheta d1 d2 1 / ar

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (MouseButton LeftButton) Down _ pos ->
    let (mx, my) = toP5 env pos
        near' (a, b) = hyp2 (realToFrac mx - 330 - a * 50, realToFrac my - 420 + b * 50) < 18
    in pure w { wGrab = if near' (wE1 w) then 1 else if near' (wE2 w) then 2 else 0 }
  EventMotion pos | wGrab w /= 0 ->
    let (mx, my) = toP5 env pos
        v = (realToFrac (mx - 330) / 50, realToFrac (420 - my) / 50)
        a = if wGrab w == 1 then v else wE1 w
        b = if wGrab w == 2 then v else wE2 w
    in pure (if validBasis a b then rebuild w { wE1 = a, wE2 = b } else w)
  EventKey (MouseButton LeftButton) Up _ _ -> pure w { wGrab = 0 }
  EventKey (Char c) Down _ _
    | c == '1' -> pure (rebuild w { wE1 = (1, 0), wE2 = (0, 1) })
    | c == '2' -> pure (rebuild w { wE1 = (1, 0), wE2 = (0.5, sqrt 3 / 2) })
    | c == '3' -> pure (rebuild w { wE1 = (1, 0), wE2 = (0, 1.5) })
    | c == 's' || c == 'S' -> saveSvg "lattice_theta" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 1 で正方格子にしよう。列 1, 4, 4, 0, 4, 8, 0, 0, 4, … は 00・01 の r2(n) と同じ
-- 2. 2 の六角格子：1, 6, 0, 6, 6, 0, 0, 12, …。n = 2, 5, 6 に点がない。x² + xy + y² と書けない数（03 の形 2）
-- 3. e2 の先を少しだけドラッグしよう。6 個の殻が 2 + 2 + 2 個に分かれる。対称性が高い格子ほど、1 つの殻に点が集まる
-- 4. e2 を e2 + e1 の位置（六角格子なら (1.5, 0.87)）に動かしても、点の集まりは同じ → 列も同じ。基底の選び方によらない量

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let hexa = shellList (latPoints (1, 0) (0.5, sqrt 3 / 2) (sqrt 30.5))
      sq = [ cnt hexa (i2d n) | n <- [0 .. 7 :: Int] ]
      hf = repCounts (1, 1, 1) 30
      okH = and [ cnt hexa (i2d n) == vAt hf n | n <- [0 .. 30] ]
      sqr = shellList (latPoints (1, 0) (0, 1) (sqrt 100.5))
      tab = r2Table 100
      okS = and [ cnt sqr (i2d n) == vAt tab n | n <- [0 .. 100] ]
      a = (1.1, 0.2)
      b = (0.3, 0.9)
      (d0, d1) = dualBasis a b
      ar = abs (fst a * snd b - snd a * fst b)
      wd = maximum (0 : [ abs (latTheta a b t - latTheta d0 d1 (1 / t) / (ar * t)) | t <- [0.5, 1, 2] ])
      s1 = shellList (latPoints a b 4)
      s2 = shellList (latPoints a (fst a + fst b, snd a + snd b) 4)
  in [ ("六角格子：N(0)…N(7) = 1, 6, 0, 6, 6, 0, 0, 12（計算結果 " ++ joinWith ", " (map show sq) ++ "）", sq == [1, 6, 0, 6, 6, 0, 0, 12])
     , ("六角格子の殻の数 = x² + xy + y² = n の整数解の数（n = 0…30）", okH)
     , ("正方格子の殻の数 = r2(n)（n = 0…100）", okS && cnt sqr 25 == 12)
     , ("格子の反転公式 Θ_L(t) = Θ_L*(1/t) / (面積·t)（ななめの格子、t = 0.5, 1, 2、差 < 1e-10）"
       , wd < 1e-10 && near (fst a * fst d0 + snd a * snd d0) 1 1e-12 && near (fst a * fst d1 + snd a * snd d1) 0 1e-12)
     , ("基底を (e1, e2) → (e1, e1 + e2) に取りかえても殻の列は同じ（" ++ show (length s1) ++ " 個の殻）"
       , length s1 == length s2 && length s1 > 10 && and (zipWith (\(q1, c1) (q2, c2) -> abs (q1 - q2) < 1e-9 && c1 == c2) s1 s2))
     , ("つぶれた基底は受けつけない：面積 0.1 や長さ 5 の矢印は validBasis が false", not (validBasis (1, 0) (1, 0.1)) && not (validBasis (5, 0) (0, 1)) && validBasis (1, 0) (0, 1)) ]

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
-- ---- 整数の道具（Int は 64 ビットの正確な整数）
gcdN :: Int -> Int -> Int
gcdN a b = gcd a b

isqrt :: Int -> Int                           -- Math.floor(Math.sqrt(n))
isqrt n = if n <= 0 then 0 else let r = floor (sqrt (fromIntegral n :: Double)) in
  if (r + 1) * (r + 1) <= n then r + 1 else if r * r > n then r - 1 else r

divisorsOf :: Int -> [Int]                    -- 約数を小さい順に
divisorsOf n = let sm = [ k | k <- takeWhile (\k -> k * k <= n) [1 ..], n `mod` k == 0 ]
               in sort (sm ++ [ n `div` k | k <- sm, k * k /= n ])

isPrimeN :: Int -> Bool
isPrimeN n = n >= 2 && all (\k -> n `mod` k /= 0) (takeWhile (\k -> k * k <= n) [2 ..])

primesBelow :: Int -> [Int]
primesBelow n = filter isPrimeN [2 .. n - 1]

-- x² + y² = n となる整数の組 (x, y) を全部数える（符号と順番も区別）
r2Brute :: Int -> Int
r2Brute n = let m = isqrt n + 1 in length [ () | x <- [-m .. m], y <- [-m .. m], x * x + y * y == n ]

-- r2(0)…r2(N) をまとめて数える
r2Table :: Int -> U.Vector Int
r2Table nN = let m = isqrt nN in
  U.accum (+) (U.replicate (nN + 1) 0) [ (s, 1) | x <- [-m .. m], y <- [-m .. m], let s = x * x + y * y, s <= nN ]

-- ヤコビの公式：4 ×（4 で割って 1 余る約数の数 − 3 余る約数の数）
r2Jacobi :: Int -> Int
r2Jacobi n = let ds = divisorsOf n in 4 * (length (filter (\d -> d `mod` 4 == 1) ds) - length (filter (\d -> d `mod` 4 == 3) ds))

r4Jacobi :: Int -> Int                        -- 8 ×（4 で割れない約数の和）
r4Jacobi n = 8 * sum [ d | d <- divisorsOf n, d `mod` 4 /= 0 ]

vAt :: U.Vector Int -> Int -> Int             -- 配列の i 番目（なければ 0）
vAt v i = if i >= 0 && i < U.length v then U.unsafeIndex v i else 0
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
-- ---- 二次形式 ax² + bxy + cy²（判別式 D = b² − 4ac < 0）
type Form = (Int, Int, Int)

-- 簡約された原始的な形式を全部：−a < b ≤ a ≤ c、a = c なら b ≥ 0、gcd(a, b, c) = 1
reducedForms :: Int -> [Form]
reducedForms d
  | d >= 0 || (d `mod` 4 /= 0 && d `mod` 4 /= 1) = []
  | otherwise = [ (a, b, c) | a <- takeWhile (\a -> 3 * a * a <= negate d) [1 ..], b <- [negate a + 1 .. a]
                            , let num = b * b - d, num `mod` (4 * a) == 0
                            , let c = num `div` (4 * a), not (c < a || (a == c && b < 0)), gcd (gcd a b) c == 1 ]

-- r[n] = 形式 f が n を表す (x, y) の組の数（n = 0…N）。4a·Q = (2ax + by)² + |D|y² を使って範囲を決める
repCounts :: Form -> Int -> U.Vector Int
repCounts (a, b, c) nN =
  let dm = 4 * a * c - b * b
      ym = floorI (sqrt (i2d (4 * a * nN) / i2d dm)) + 1
  in U.accum (+) (U.replicate (nN + 1) 0)
       [ (v, 1) | y <- [negate ym .. ym], let xm = floorI ((sqrt (i2d (4 * a * nN)) + i2d (abs (b * y))) / i2d (2 * a)) + 1
                , x <- [negate xm .. xm], let v = a * x * x + b * x * y + c * y * y, v <= nN, v >= 0 ]

formStr :: Form -> String                     -- 画面用（x^2 + xy + 6y^2）
formStr (a, b, c) = (if a == 1 then "" else show a) ++ "x^2"
  ++ (if b /= 0 then (if b < 0 then " - " else " + ") ++ (if abs b == 1 then "" else show (abs b)) ++ "xy" else "")
  ++ " + " ++ (if c == 1 then "" else show c) ++ "y^2"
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
