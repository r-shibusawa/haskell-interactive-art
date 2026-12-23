-- ============================================
-- 00 X 線の弱まり方 ─ X 線は、物の中を進むと少しずつ弱まる：I = I0·exp(−μ·厚さ)（ランベルト–ベールの法則）。
-- μ（ミュー）は「1 cm でどれだけ弱まるか」。骨は大きく、水は中くらい、空気はほとんど 0。
-- いくつかの物を通ると、かけ算で弱まる（μ × 厚さは足し算）。だから、前後に重なった物は 1 枚の影になり、奥行きは分からない
-- ドラッグ 部品を動かす　マウスの高さ 見る線　↑↓ X 線のエネルギー　1 2 3 置き方　R 最初から　S 保存
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.List (foldl', sort)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

-- ★ 学習用のおおよその値：（エネルギー keV, [空気, 水, 骨] の μ [1/cm]）。エネルギーが高いほど、よく通りぬける
mu00 :: [(Double, [Double])]
mu00 = [(40, [0.0003, 0.268, 1.28]), (60, [0.0002, 0.206, 0.60]), (80, [0.0002, 0.184, 0.43]), (100, [0.0002, 0.171, 0.36])]

matName :: Int -> String                      -- 物質の番号：0 空気、1 水、2 骨
matName m = at' ["air", "water", "bone"] m ""

matCol :: Int -> RGB
matCol m = at' [(52, 60, 74), (70, 118, 168), (226, 220, 200)] m inkC

boxW, boxH :: Double                          -- 場面の大きさ [cm]
boxW = 16
boxH = 12

-- 部品 = 円かだ円（中心、2 つの半径、物質）。あとに書いたものが上書きする（水の中の骨は、そこだけ骨になる）
data Part = Part { pX, pY, pA, pB :: !Double, pM :: !Int }

arrange00 :: Int -> [Part]
arrange00 k = body : case k of
  1 -> [Part 6.4 4.4 1 1 2, Part 9.4 7.8 1.2 1.2 0]
  2 -> [Part 6 6 0.9 0.9 2, Part 10 6 0.9 0.9 2]              -- 骨 2 つが前後に重なる
  _ -> [Part 8 6 3.4 3.6 2, Part 8 6 2.9 3.1 1]               -- 骨の輪（中は水）
  where body = Part 8 6 4 4.6 1

inPart :: Double -> Double -> Part -> Bool
inPart x y e = sq ((x - pX e) / pA e) + sq ((y - pY e) / pB e) <= 1

-- 点 (x, y) の物質（いちばんあとに書いた部品）
matHere :: [Part] -> Double -> Double -> Int
matHere ps x y = foldl' (\m e -> if inPart x y e then pM e else m) 0 ps

-- 高さ y の横向きの線が、どの物質を何 cm 通るか：境目を並べて、区間ごとに物質を決める
data Run = Run { rX, rLen :: !Double, rM :: !Int }

crossings :: [Part] -> Double -> [Run]
crossings ps y = [ Run a (b - a) (matHere ps ((a + b) / 2) y) | (a, b) <- zip xs (drop 1 xs), b - a >= 1e-12 ]
  where
    xs = sort (0 : boxW : concat [ [clampv (pX e - h) 0 boxW, clampv (pX e + h) 0 boxW] | e <- ps, let d = 1 - sq ((y - pY e) / pB e), d > 0, let h = pA e * sqrt d ])

muOf :: Int -> Int -> Double                  -- 物質 m、エネルギーの番号 kv
muOf m kv = at' (snd (at' mu00 kv (60, []))) m 0

passed :: Double -> Double -> Double          -- 残る割合 I / I0
passed mu cm = exp (negate mu * cm)

through :: [Part] -> Double -> Int -> Double  -- 線全体を通って残る割合
through ps y kv = exp (negate (sum' [ muOf (rM c) kv * rLen c | c <- crossings ps y ]))

data World = World { wKv :: !Int, wParts :: [Part], wHeld :: !Int, wLook :: !Double }

start00 :: World
start00 = World 1 (arrange00 1) (-1) 5.2

main :: IO ()
main = runSketch (sketch "102-00 X-ray attenuation" start00)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure start00
  , skDraw  = draw
  , skEvent = event }

box00 :: Env -> (Float, Float, Float)         -- 場面の左上と、1 cm の長さ
box00 env = (90, 110, min 34 (min ((envW env - 620) / d2f boxW) ((envH env - 400) / d2f boxH)))

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "How X-rays weaken: I = I0 exp(-mu x thickness)"
      "drag: move a part   mouse height: line to look at   up/down: X-ray energy   1 2 3: layout   R: restart   S: save"
  , Color (col (matCol 0)) (rectTL bx by bw bh)
  , Pictures [ Color (col (matCol (pM e))) (Translate (sx (pX e)) (sy (pY e)) (Scale (d2f (pA e)) (d2f (pB e)) (disc sc))) | e <- ps ]
  -- X 線：通るほど細く・うすく
  , Pictures [ beam ((i2d k + 0.5) / 2) | k <- [0 .. 23 :: Int] ]
  , Color (col ambC) (Pictures [ Polygon [(bx - 16, by + (k + 0.3) * sc), (bx - 16, by + (k + 0.7) * sc), (bx - 5, by + (k + 0.5) * sc)] | k <- map i2f [0 .. floorI boxH - 1] ])
  , note "X-rays" (bx - 82) (by + bh / 2 + 5) ambC
  , Color (col inkC) (lineW 1.5 (bx, sy look) (bx + bw + 60, sy look))
  -- 右：影（検出器の絵）と、その明るさのグラフ
  , putPic (grayPic 2 160 0 4 (U.concatMap (\v -> U.replicate 2 (negate (log v))) arr)) 2 160 (bx + bw + 24) by 60 bh
  , note "shadow" (bx + bw + 24) (by - 10) inkC
  , sayR "bright = weakened a lot (-ln(I / I0) as brightness)" (bx + bw + 84) (by + bh + 20) 14 (col dimC)
  , plotAxes g "fraction that arrives, I / I0" "height (cm), same as the scene" [0, 0.25, 0.5, 0.75, 1] [0, 3, 6, 9, 12]
  , curveXY g iceC 2.5 [ (v, (i2d i + 0.5) / 160 * boxH) | (i, v) <- zip [0 :: Int ..] (U.toList arr) ]
  , Color (col inkC) (lineW 1 (gx g, gY g look) (gX g now, gY g look))
  , dotAt g ambC 11 now look
  -- 下：見ている線に沿った弱まり方
  , plotAxes h "distance travelled (cm)" "X-ray intensity I / I0 along the white line" [0, 4, 8, 12, 16] [0, 0.5, 1]
  , Pictures [ Color (colA 90 (matCol (rM c))) (rectTL (gX h (rX c)) (gy h) (d2f (rLen c / boxW) * gw h) (gh h)) | c <- runs ]
  , curveXY h ambC 2.5 (decay 1 runs)
  -- 数字
  , noteS 15 ("X-ray energy " ++ showNum (fst (at' mu00 kv (60, []))) ++ " keV (up/down)") tx ty ambC
  , Pictures [ Pictures [Color (col (matCol m)) (rectTL tx (y - 11) 14 14), note (row m) (tx + 22) y inkC] | m <- [2, 1, 0], let y = ty + 26 * i2f (3 - m) ]
  , noteS 15 ("exp(-total) = " ++ fmtN now 3 ++ "  (" ++ fmtN (now * 100) 1 ++ " % arrives)") tx (ty + 108) iceC
  , notes tx (ty + 132) 18 dimC ["mu: rough values for learning; no scatter,", "no spread of energies"]
  , drawSelfTest env selfTest ]
  where
    (bx, by, sc) = box00 env
    bw = d2f boxW * sc
    bh = d2f boxH * sc
    sx v = bx + d2f v * sc
    sy v = by + d2f v * sc
    ps = wParts w
    kv = wKv w
    look = wLook w
    arr = U.generate 160 (\i -> through ps ((i2d i + 0.5) / 160 * boxH) kv)
    now = through ps look kv
    runs = crossings ps look
    g = G (bx + bw + 150) by (max 160 (envW env - bx - bw - 200)) bh 0 1 boxH 0
    h = G bx (by + bh + 66) bw (max 90 (envH env - by - bh - 140)) 0 boxW 0 1
    tx = gx g
    ty = gy h + 4
    total m = sum' [ rLen c | c <- runs, rM c == m ]
    row m = matName m ++ ": " ++ showNum (muOf m kv) ++ "/cm x " ++ fmtN (total m) 1 ++ " cm = " ++ fmtN (muOf m kv * total m) 2
            ++ (if m > 0 then " (half: " ++ fmtN (log 2 / muOf m kv) 1 ++ " cm)" else "")
    beam y = Pictures (go 1 (crossings ps y))
      where
        go _ [] = []
        go t (c : cs) =
          let n = max 1 (ceilI (2 * rLen c))
              part = rLen c / i2d n
              ts = take n (iterate (* passed (muOf (rM c) kv) part) t)
          in [ Color (colA (d2f (40 + 190 * tq)) ambC) (thickLine (d2f (0.6 + 2.2 * tq)) (sx u, sy y) (sx (u + part), sy y)) | (q, tq) <- zip [0 :: Int ..] ts, let u = rX c + part * i2d q ]
             ++ go (lastOr t ts * passed (muOf (rM c) kv) part) cs
    decay _ [] = []
    decay t (c : cs) = [ (rX c + rLen c * k / 12, t * passed (muOf (rM c) kv) (rLen c * k / 12)) | k <- map i2d [0 .. 12 :: Int] ] ++ decay (t * passed (muOf (rM c) kv) (rLen c)) cs

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventMotion _ -> pure (moveHeld w { wLook = if mx > bx && mx < bx + d2f boxW * sc && y > 0 && y < boxH then y else wLook w })
  EventKey (MouseButton LeftButton) Down _ _ -> pure w { wHeld = lastOr (-1) [ i | (i, e) <- zip [0 ..] (wParts w), inPart x y e ] }
  EventKey (MouseButton LeftButton) Up _ _ -> pure w { wHeld = -1 }
  _ -> case keyOf ev of
    Just KU -> pure w { wKv = min (length mu00 - 1) (wKv w + 1) }
    Just KD -> pure w { wKv = max 0 (wKv w - 1) }
    Just (KC c) | c >= '1' && c <= '3' -> pure w { wParts = arrange00 (fromEnum c - 48), wHeld = -1 }
    Just (KC 'r') -> pure start00
    Just (KC 's') -> saveSvg "xray_attenuation" env (draw env w) >> pure w
    _ -> pure w
  where
    (mx, my) = mousePos env
    (bx, by, sc) = box00 env
    x = realToFrac ((mx - bx) / sc) :: Double
    y = realToFrac ((my - by) / sc) :: Double
    moveHeld q = q { wParts = [ if i == wHeld q then e { pX = clampv x 1 (boxW - 1), pY = clampv y 1 (boxH - 1) } else e | (i, e) <- zip [0 ..] (wParts q) ] }

-- ---------- やってみよう ----------
-- 1. 2 を押して、骨を左右に動かそう。影の絵は変わる？（前後の順番も、奥行きも、影からは分からない）
-- 2. ↑↓ でエネルギーを変えよう。骨と水の明るさの差（コントラスト）は、高いエネルギーでどうなる？
-- 3. 3 の「骨の輪」では、影のどこがいちばん暗い？ 輪のふちが暗いのはなぜ？
-- 4. ★ mu00 の水の μ を 2 倍にすると、届く割合はどう変わる？（半分ではない。2 乗になる）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("2 つの層を通った割合 = 1 層ずつの割合のかけ算（場面の計算とも一致、誤差 < 1e-12）", near (passed 1 (0.6 * 1.5 + 0.206 * 7)) (passed 0.6 1.5 * passed 0.206 7) 1e-12 && near (through two 6 1) want 1e-12 && want > 0.01 && want < 0.9)
  , ("半分になる厚さ = ln 2 / μ（骨・水、4 つのエネルギー）", and [ near (passed (muOf m k) (log 2 / muOf m k)) 0.5 1e-12 | m <- [1, 2], k <- [0 .. 3] ])
  , ("骨と空気の穴の前後を入れかえても、影は同じ（奥行きは写らない）。部品を取ると変わる", and [ near (through (mk 6 10) y 1) (through (mk 10.5 6.5) y 1) 1e-12 | y <- ys ]
      && or [ abs (through (mk 6 10) y 1 - v) > 0.1 * v | y <- ys, let v = through (take 1 (mk 6 10)) y 1 ])
  , ("境目の計算 = 線を 24000 個に刻んだ数値積分（5 本、差 " ++ toExpN 1 worst ++ " < 1e-3）", worst < 1e-3)
  , ("どのエネルギーでも μ は 骨 > 水 > 空気。エネルギーが高いほど通りぬける", and [ muOf 2 k > muOf 1 k && muOf 1 k > muOf 0 k && (k == 0 || through ps 4.4 k > through ps 4.4 (k - 1)) | k <- [0 .. 3] ])
  , ("線を分けた区間の長さの合計 = 場面のはば " ++ showNum boxW ++ " cm", near (sum' (map rLen (crossings ps 4.4))) boxW 1e-9 && length (crossings ps 4.4) >= 3) ]
  where
    two = [Part 3 6 1 1 2, Part 9 6 3.5 3.5 1]
    want = passed (muOf 2 1) 2 * passed (muOf 1 1) 7 * passed (muOf 0 1) (boxW - 2 - 7)
    mk x1 x2 = [Part 8 6 5 5 1, Part x1 6 1.2 1.2 2, Part x2 6 0.9 0.9 0]
    ys = [ i2d k * 0.5 | k <- [1 .. 23 :: Int] ]
    ps = arrange00 1
    worst = foldl' max 0 [ abs (exp (negate (integral y)) - through ps y 1) | y <- [2, 4.1, 5.5, 7.6, 9.3] ]
    integral y = foldl' (\s k -> s + muOf (matHere ps ((i2d k + 0.5) / 24000 * boxW) y) 1 * boxW / 24000) 0 [0 .. 23999 :: Int]

-- ==================================================
-- ここから下は「画像をつくる道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（読影室：炭色の部屋、青白い画像の光、こはく色の印）
type Vec = U.Vector Double                    -- 信号や数の列

type RGB = (Float, Float, Float)

bgC :: RGB
bgC = (22, 24, 28)                            -- 背景（炭色）

inkC :: RGB
inkC = (238, 236, 228)                        -- 文字（オフホワイト）

iceC :: RGB
iceC = (158, 204, 240)                        -- 青白い

ambC :: RGB
ambC = (255, 186, 92)                         -- こはく色

okC :: RGB
okC = (112, 214, 152)

badC :: RGB
badC = (255, 112, 112)

dimC :: RGB
dimC = (160, 168, 182)

panelC :: RGB
panelC = (33, 37, 44)

lineC :: RGB
lineC = (78, 86, 100)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- 0〜255 の小数を画素の 1 バイトに
w8 :: Double -> Word8
w8 v = if isNaN v then 0 else fromIntegral (max 0 (min 255 (round v :: Int)))

-- はさむ（NaN なら a に戻す）
clampv :: Double -> Double -> Double -> Double
clampv v a b = if isNaN v then a else if v < a then a else if v > b then b else v

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

d2f :: Double -> Float                        -- 描くときの Float（NaN・∞ は 0）
d2f v = if isFin v then realToFrac v else 0

i2d :: Int -> Double
i2d = fromIntegral

i2f :: Int -> Float
i2f = fromIntegral

floorI :: Double -> Int
floorI v = floor (clampv v (-1e15) 1e15)

ceilI :: Double -> Int
ceilI v = ceiling (clampv v (-1e15) 1e15)

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

-- 配列の i 番目（なければ 0）
ix :: U.Vector Double -> Int -> Double
ix v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

lastOr :: a -> [a] -> a
lastOr d xs = if null xs then d else last xs

-- 数を書く（小数 d 桁。"-0.00" は "0.00" に）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "-∞"
  | otherwise = (if v < 0 && n > 0 then "-" else "") ++ (if d > 0 then ip ++ "." ++ fp else ip)
  where
    n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer
    ds = show n
    padded = replicate (d + 1 - length ds) '0' ++ ds
    (ip, fp) = splitAt (length padded - d) padded

-- 仮数と指数で書く（例 6.7e-9。JavaScript の v.toExponential(d)）
toExpN :: Int -> Double -> String
toExpN d v
  | not (isFin v) || v == 0 = fmtN v d
  | otherwise = (if v < 0 then "-" else "") ++ take 1 ds ++ (if d > 0 then "." ++ drop 1 ds else "") ++ "e" ++ (if e >= 0 then "+" else "-") ++ show (abs e)
  where
    (n, e) = digitsOf (d + 1) v
    ds = show n

-- 有効数字 k 桁の整数 n と 10 の指数 e（|v| ≈ n × 10^(e − k + 1)）
digitsOf :: Int -> Double -> (Integer, Int)
digitsOf k v
  | n1 >= top = (n1 `div` 10, e1 + 1)
  | otherwise = (n1, e1)
  where
    a = toRational (abs v)
    top = 10 ^ k :: Integer
    pick e = (floor (a / (10 ^^ (e - k + 1)) + 1 / 2) :: Integer, e)
    e0 = floor (logBase 10 (abs v)) :: Int
    (n1, e1) = case pick e0 of
      (n, e) | n >= top -> pick (e + 1)
             | n < top `div` 10 -> pick (e - 1)
             | otherwise -> (n, e)

-- 有効数字 k 桁に丸めた数（JavaScript の +v.toPrecision(k)）
roundPrec :: Int -> Double -> Double
roundPrec k v
  | not (isFin v) || v == 0 = 0
  | otherwise = let (n, e) = digitsOf k v in signum v * fromRational (fromIntegral n * 10 ^^ (e - k + 1))

-- いちばん短い 10 進数で書く（JavaScript の String(v)）
showNum :: Double -> String
showNum v
  | not (isFin v) = fmtN v 0
  | v == 0 = "0"
  | v < 0 = '-' : showNum (negate v)
  | e >= k && e <= 21 = ds ++ replicate (e - k) '0'
  | e > 0 && e <= 21 = take e ds ++ "." ++ drop e ds
  | e > -6 && e <= 0 = "0." ++ replicate (negate e) '0' ++ ds
  | otherwise = take 1 ds ++ (if k > 1 then "." ++ drop 1 ds else "") ++ "e" ++ (if e > 0 then "+" else "-") ++ show (abs (e - 1))
  where
    (ds0, e) = floatToDigits 10 v
    ds = concatMap show ds0
    k = length ds

sq :: Double -> Double
sq v = v * v

sum' :: [Double] -> Double                    -- 前から順に足す
sum' = foldl' (+) 0

-- ---- 数の列 → 白黒の絵（w × h のマス、0 行目が上。色は作るときに 1 回だけ計算し、できた絵を使い回す）
-- a の値 lo → 黒、hi → 青白い白
grayPic :: Int -> Int -> Double -> Double -> Vec -> Picture
grayPic w h lo hi a = pixelImage w h 1 (\i j -> let v = clampv ((ix a (j * w + i) - lo) * k) 0 255 in (w8 (v * 0.95), w8 (v * 0.985), w8 v))
  where k = 255 / (if hi == lo then 1 else hi - lo)

-- w × h の絵を、左上 (x, y)、大きさ bw × bh に、枠をつけて置く
putPic :: Picture -> Int -> Int -> Float -> Float -> Float -> Float -> Picture
putPic pic w h x y bw bh = Pictures [imageTL x y bw bh w h pic, Color (col lineC) (frameTL 1 x y bw bh)]

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

unitPos :: Double -> Double -> Double -> Float
unitPos v a b = d2f (clampv ((v - a) / (b - a)) (-0.02) 1.02)

gX, gY :: G -> Double -> Float
gX g v = gx g + unitPos v (gx0 g) (gx1 g) * gw g
gY g v = gy g + gh g - unitPos v (gy0 g) (gy1 g) * gh g

-- 枠・目もりの線・数字・軸の名前（単位つき）
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures [plotPanel g xt yt, plotNames g xl yl xt yt]

plotPanel :: G -> [Double] -> [Double] -> Picture
plotPanel g xt yt = Pictures
  [ Color (col panelC) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Pictures [ vLine g (colA 130 lineC) 1 v | v <- xt ]
  , Pictures [ hLine g (colA 130 lineC) 1 v | v <- yt ]
  , Color (col lineC) (frameTL 1 (gx g) (gy g) (gw g) (gh g)) ]

plotNames :: G -> String -> String -> [Double] -> [Double] -> Picture
plotNames g xl yl xt yt = Pictures
  [ Pictures [ sayC (tick v) (gX g v) (gy g + gh g + 20) 14 (col dimC) | v <- xt ]
  , Pictures [ sayR (tick v) (gx g - 6) (gY g v + 5) 14 (col dimC) | v <- yt ]
  , sayR xl (gx g + gw g) (gy g + gh g + 37) 14 (col inkC)
  , say yl (gx g) (gy g - 8) 14 (col inkC) ]
  where tick = showNum . roundPrec 4

-- 値 v の位置に、枠いっぱいのたて線・横線
vLine, hLine :: G -> Color -> Float -> Double -> Picture
vLine g c sw v = Color c (lineW sw (gX g v, gy g) (gX g v, gy g + gh g))
hLine g c sw v = Color c (lineW sw (gx g, gY g v) (gx g + gw g, gY g v))

-- 値 (vx, vy) の位置に直径 d の点
dotAt :: G -> RGB -> Float -> Double -> Double -> Picture
dotAt g c d vx vy = Color (col c) (circleAt (gX g vx) (gY g vy) d)

-- 折れ線。gloss の Line は細いので、太さ w のかわりに少しずつずらして重ねる（線分ごとに四角を作るより軽い）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> Pictures [ Translate dx dy (Line pts) | (dx, dy) <- shifts ]
  _ -> Blank
  where shifts | w <= 1.2 = [(0, 0)]
               | w <= 1.7 = [(0, 0), (0.4, 0.6)]
               | otherwise = [(-0.5, -0.5), (0.5, -0.5), (0.5, 0.5), (-0.5, 0.5)]

-- (横の値, たての値) の列を折れ線に
curveXY :: G -> RGB -> Float -> [(Double, Double)] -> Picture
curveXY g c sw ps = Color (col c) (polyline sw [ (gX g x, gY g y) | (x, y) <- ps, isFin y ])

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env ps = Translate (negate (envW env) / 2) (envH env / 2) (Scale 1 (-1) (Pictures (Color (col bgC) (rectTL 0 0 (envW env) (envH env)) : ps)))

-- 押されたキー（文字は小文字にそろえる。スペースは ' '）
data K = KC Char | KU | KD | KL | KR deriving Eq

keyOf :: Event -> Maybe K
keyOf ev = case ev of
  EventKey (Char c) Down _ _ -> Just (KC (if c >= 'A' && c <= 'Z' then toEnum (fromEnum c + 32) else c))
  EventKey (SpecialKey k) Down _ _ -> case k of
    KeySpace -> Just (KC ' ')
    KeyUp -> Just KU
    KeyDown -> Just KD
    KeyLeft -> Just KL
    KeyRight -> Just KR
    _ -> Nothing
  _ -> Nothing

-- 画面の文字は ASCII だけ
asciiText :: String -> String
asciiText = concatMap (\c -> case c of { '∞' -> "inf"; '−' -> "-"; 'µ' -> "u"; '°' -> " deg"; _ -> [c] })

-- 左下が (x, y) の文字（y は文字の下の線）。中央揃えと右揃え
say, sayC, sayR :: String -> Float -> Float -> Float -> Color -> Picture
say s x y size c = Translate x y (Scale 1 (-1) (label 0 0 size c (asciiText s)))
sayC s x y size c = say s (x - textW s size / 2) y size c
sayR s x y size c = say s (x - textW s size) y size c

textW :: String -> Float -> Float             -- 文字の幅（だいたい）
textW s size = i2f (length (asciiText s)) * size * 0.72

note :: String -> Float -> Float -> RGB -> Picture          -- 説明の文字（大きさ 14）
note s x y c = say s x y 14 (col c)

noteS :: Float -> String -> Float -> Float -> RGB -> Picture -- 大きさ sz の文字
noteS sz s x y c = say s x y sz (col c)

notes :: Float -> Float -> Float -> RGB -> [String] -> Picture -- 何行かの説明（行の間隔 lead）
notes x y lead c ls = Pictures [ note s x (y + lead * i2f i) c | (i, s) <- zip [0 ..] ls ]

-- 左上の見出しと操作の説明（幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [say t 30 36 20 (col inkC), notes 30 60 18 dimC (wrapText (envW env - 60) s)]

-- 3 つの空白で区切った項目ごとに折り返す（項目の途中では切らない）
wrapText :: Float -> String -> [String]
wrapText w = go "" . items
  where
    items s = case s of
      "" -> []
      _ -> let (a, rest) = cut s in a : items rest
    cut s = case s of
      (' ' : ' ' : ' ' : rest) -> ("", dropWhile (== ' ') rest)
      (c : rest) -> let (a, r) = cut rest in (c : a, r)
      [] -> ("", "")
    go cur [] = [cur | not (null cur)]
    go cur (it : its)
      | null cur = go it its
      | textW (cur ++ "    " ++ it) 14 <= w = go (cur ++ "    " ++ it) its
      | otherwise = cur : go it its

circleAt :: Float -> Float -> Float -> Picture -- 中心 (x, y)、直径 d の円
circleAt x y d = Translate x y (disc (max 0 d / 2))

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

-- w × h の画素の絵（1 行目が上）を、左上 (x, y)・大きさ bw × bh に置く（view の中の上下の反転を元にもどす）
imageTL :: Float -> Float -> Float -> Float -> Int -> Int -> Picture -> Picture
imageTL x y bw bh w h pic = Translate (x + bw / 2) (y + bh / 2) (Scale (bw / i2f w) (negate bh / i2f h) pic)

mousePos :: Env -> (Float, Float)             -- p5.js の mouseX, mouseY
mousePos env = let (mx, my) = envMouse env in (mx + envW env / 2, envH env / 2 - my)

-- ---- 自己テストの道具
near :: Double -> Double -> Double -> Bool    -- a と b の差が tol 以内
near a b tol = isFin a && abs (a - b) <= tol

-- 結果を端末に出す（テストモードでは失敗した項目とまとめの 1 行だけ）
printSelfTest :: [(String, Bool)] -> IO ()
printSelfTest rs = do
  hSetEncoding stdout utf8
  quiet <- lookupEnv "ART_TEST"
  forM_ rs $ \(nm, ok) -> when (quiet == Nothing || not ok) (putStrLn ((if ok then "OK    " else "FAIL  ") ++ nm))
  putStrLn (selfTestLine rs)

selfTestLine :: [(String, Bool)] -> String
selfTestLine rs = "Self-test " ++ (if all snd rs then "OK " else "FAIL ") ++ show (length (filter snd rs)) ++ " / " ++ show (length rs)

drawSelfTest :: Env -> [(String, Bool)] -> Picture   -- 右下に小さく
drawSelfTest env rs = say (selfTestLine rs) (envW env - 210) (envH env - 14) 14 (col (if all snd rs then okC else badC))
