-- ============================================
-- 02 受容野と細かさ ─ 皮膚の 1 つのセンサ（感覚の神経）が受けもつ範囲を「受容野」という。
-- 2 本の針で同時にふれたとき、受容野が大きくて間隔も広いと、応答の山が 1 つにつながり、2 点を 1 点と区別できない。
-- 指先は受容野が小さく、びっしり並ぶ。腕は大きく、まばら。同じ 2 点でも、伝わる山の数がちがう。
-- モデル：センサは間隔 d で格子に並び、応答は距離のガウス関数 exp(−距離² / 2σ²)。2 点ぶんは足し算。
-- マウス ふれる場所　← → 2 点の間隔　↑↓ 受容野の大きさ σ/d　1 指先　2 手のひら　3 前腕　S 画面を保存（SVG）
-- （数字は学習用のおおよその値で、人によっても、はかり方によってもちがう）
-- ============================================
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import qualified Data.Vector.Unboxed as U
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

places2 :: [(String, Int)]                    -- ★ [(場所, センサの間隔 d mm)]
places2 = [("fingertip", 1), ("palm", 4), ("forearm", 16)]

halfX, halfY :: Int                           -- 画面に見えるセンサは 横 2·8 + 1 = 17、たて 2·4 + 1 = 9
halfX = 8
halfY = 4

-- 長さはどれも「センサの間隔 d を 1 とした長さ」で計算し、表示のときだけ mm になおす
rfResp :: Double -> Double -> Double -> Double -> Double -> Double   -- (px, py) のセンサが、点 (qx, qy) に応える強さ
rfResp px py qx qy sg = exp (negate ((px - qx) * (px - qx) + (py - qy) * (py - qy)) / (2 * sg * sg))

twoResp :: Double -> Double -> Double -> Double -> Double -> Double -> Double   -- 中心 (c, y)、間隔 sep の 2 点への応答（足し算）
twoResp c y sep sg px py = rfResp px py (c - sep / 2) y sg + rfResp px py (c + sep / 2) y sg

rowActivity :: Double -> Double -> Double -> Double -> Int -> U.Vector Double   -- 1 列のセンサ（−half〜half）の応答
rowActivity c sep sg y half = U.generate (2 * half + 1) (\k -> twoResp c y sep sg (i2d (k - half)) 0)

countPeaks :: U.Vector Double -> Int          -- 山の数（となりより大きい所。同じ値がつづく所は 1 つの山と数える）
countPeaks a = go 0 0
  where
    n = U.length a
    m = maxV a
    go i c | i >= n = c
           | otherwise = go (j + 1) (if v > l && v > r && v > 0.05 * m then c + 1 else c)
      where v = a U.! i
            j = flat i
            flat q = if q + 1 < n && abs (a U.! (q + 1) - v) < 1e-9 * m then flat (q + 1) else q
            l = if i == 0 then -1 else a U.! (i - 1)
            r = if j == n - 1 then -1 else a U.! (j + 1)

twoRate :: Double -> Double -> Double         -- ふれる場所を 1 間隔の中で 20 通りずらしたとき、山が 2 つになる割合
twoRate sep sg = i2d (length [ () | k <- [0 .. 19], countPeaks (rowActivity (i2d k / 20) sep sg 0 14) >= 2 ]) / 20

discrimCurve :: Double -> [(Double, Double)]
discrimCurve sg = [ (s, twoRate s sg) | s <- upTo 0.2 0.1 6.001 ]

data World = World { wPlace :: !Int, wSig, wSep :: !Double, wCurve :: [(Double, Double)], wSeen :: !Bool }

start02 :: World
start02 = World 0 0.8 1.5 (discrimCurve 0.8) False

main :: IO ()
main = runSketch (sketch "101-02 Receptive fields and fineness" start02)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure start02
  , skDraw  = draw
  , skEvent = event }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env ("Receptive fields: two points, or one? (" ++ placeName ++ ")")
      "Mouse: where to touch | Left / Right: distance of the 2 points | Up / Down: field size sigma/d | 1 fingertip, 2 palm, 3 forearm | S: save"
  -- 皮膚：センサの格子（色 = 応答の強さ）
  , Color (col (34, 52, 54)) (rectTL (ox - u * 8.5) (oy - u * 4.5) (u * 17) (u * 9))
  , Pictures [ Color (col (60 + 195 * t, 84 + 43 * t, 88 + 19 * t)) (circleAt (px i) (py j) (9 + 20 * t))
             | j <- [-halfY .. halfY], i <- [-halfX .. halfX], let t = d2f (clampv (twoResp cx cy sep sg (i2d i) (i2d j) / 1.2) 0 1) ]
  , Color (col tealC) (ringAt ox (py row) (4 * d2f sg * u) 1.5)   -- 1 つのセンサの受容野（半径 2σ）
  , Pictures [ Pictures [Color (col bgC) (circleAt x y 15), Color (col goldC) (circleAt x y 11)] | q <- [-0.5, 0.5], let { x = ox + d2f (cx + q * sep) * u; y = oy + d2f cy * u } ]
  -- 応答の山
  , plotAxes g "" "response of the sensors in the touched row (sum)" [] [0, 1]
  , Color (col coralC) (Pictures [ rectTL (gX g (i2d (i - halfX)) - u * 0.32) y (u * 0.64) (gy g + gh g - y) | (i, v) <- zip [0 ..] (U.toList act), let y = gY g v ])
  , Pictures [ Color (col goldC) (lineW 2 (x, gy g) (x, gy g + 16)) | q <- [-0.5, 0.5], let x = gX g (cx + q * sep) ]
  , noteS 18 ("peaks: " ++ show np ++ "  ->  " ++ (if np >= 2 then "felt as two points" else "felt as one point")) (gx g) (gy g + gh g + 32) (if np >= 2 then okC else coralC)
  , note "gold = the 2 points   coral = sensors that answer   teal circle = one field (2 sigma)" (gx g) (gy g + gh g + 58) dimC
  -- 右：区別できる割合の曲線
  , plotAxes gr "distance of the 2 points [mm]" "share of places with 2 peaks" [0, 2 * d, 4 * d, 6 * d] [0, 0.5, 1]
  , curveXY gr tealC 2.5 [ (s * d, r) | (s, r) <- wCurve w ]
  , vLine gr goldC 1.5 (sep * d)
  , note ("distance of the points " ++ fmtN (sep * d) 1 ++ " mm") rx 440 goldC
  , note ("sensor gap d = " ++ showNum d ++ " mm, sigma = " ++ fmtN (sg * d) 1 ++ " mm") rx 466 tealC
  , note ("two points felt at " ++ fmtN (100 * twoRate sep sg) 0 ++ " % of places") rx 492 inkC
  , note "two conditions:" rx 532 inkC
  , notes rx 554 20 dimC ["1. distance > 2 sigma", "   (the hills do not join)", "2. a weak sensor in between", "   (distance > about 2 d)"]
  , notes rx 642 20 dimC ["at the border, the answer depends", "on where you touch", "model; numbers for learning"]
  , drawSelfTest env selfTest ]
  where
    (sg, sep) = (wSig w, wSep w)
    (placeName, dI) = at' places2 (wPlace w) ("", 1)
    d = i2d dI
    u = min 46 (envW env * 0.6 / 17)
    ox = 60 + u * 17 / 2
    oy = 100 + u * 9 / 2
    px i = ox + i2f i * u
    py j = oy + i2f j * u
    (cx, cy) = case pointer env (wSeen w) of
      Just (mx, my) -> (clampv ((mx - realToFrac ox) / realToFrac u) (3 - i2d halfX) (i2d halfX - 3), clampv ((my - realToFrac oy) / realToFrac u) (- i2d halfY) (i2d halfY))
      Nothing -> (0, 0)
    row = jsRound cy                          -- 山を調べる列（ふれた点にいちばん近い列）
    act = U.generate (2 * halfX + 1) (\i -> twoResp cx cy sep sg (i2d (i - halfX)) (i2d row))
    np = countPeaks act
    g = G (ox - u * 8.5) (110 + u * 9 + 36) (u * 17) 130 (-8.5) 8.5 0 1.5
    rx = gx g + gw g + 70
    gr = G rx 150 (max 240 (envW env - rx - 40)) 220 0 (6 * d) 0 1.05

event :: Env -> Event -> World -> IO World
event env ev w0 = case keyOf ev of
  Just KL -> pure w { wSep = max 0.2 (i2d (jsRound (wSep w * 10 - 1)) / 10) }
  Just KR -> pure w { wSep = min 6 (i2d (jsRound (wSep w * 10 + 1)) / 10) }
  Just KU -> pure (resize (min 1.6 (i2d (jsRound (wSig w * 10 + 1)) / 10)))
  Just KD -> pure (resize (max 0.3 (i2d (jsRound (wSig w * 10 - 1)) / 10)))
  Just (KC c) | c >= '1' && c <= '3' ->       -- 場所をかえても、2 点の間隔 [mm] はなるべくそのまま
    let k = fromEnum c - fromEnum '1'
        gap i = i2d (snd (at' places2 i ("", 1)))
    in pure w { wPlace = k, wSep = clampv (i2d (jsRound (wSep w * gap (wPlace w) / gap k * 10)) / 10) 0.2 6 }
  Just (KC 's') -> saveSvg "receptive_field" env (draw env w) >> pure w
  _ -> pure w
  where w = w0 { wSeen = wSeen w0 || isMotion ev }
        resize s = w { wSig = s, wCurve = discrimCurve s }

-- ---------- やってみよう ----------
-- 1. 指先で 3 mm の 2 点をつくってから、2（手のひら）、3（前腕）を押そう。山の数はどうなる？
-- 2. 間隔を 2d くらいにして、マウスをゆっくり左右に動かそう。山が 1 つになったり 2 つになったりするのはなぜ？
-- 3. ↑ で受容野を大きくすると、区別できる間隔は広がる？
-- 4. ★ places2 に「背中」を足してみよう（間隔は前腕と同じくらい）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("2 点の間隔がセンサの間隔 d 以下なら、どこにふれても山は 1 つ（σ = 0.8 d）", all (\s -> twoRate s 0.8 == 0) (upTo 0.1 0.05 1.001))
  , ("間隔が 2.6 d 以上なら、どこにふれても山は 2 つ", all (\s -> twoRate s 0.8 == 1) (upTo 2.6 0.1 6))
  , ("そのあいだでは、ふれる場所によって 1 つにも 2 つにもなる", length [ () | s <- below 1.5 0.1 2.6, let r = twoRate s 0.8, r > 0 && r < 1 ] >= 2)
  , ("同じ大きさの 2 つのガウスの山は、間隔 2σ 以下で 1 つに、2σ をこえると 2 つに見える（1.9σ と 2.2σ で確認）", cont 1.9 == 1 && cont 2.2 == 2)
  , ("受容野が大きいほど、区別できる間隔は広くなる（σ = 0.5 d で " ++ fmtN t1 2 ++ " d、1.4 d で " ++ fmtN t2 2 ++ " d）", t1 > 0 && t2 > t1 + 0.5)
  , ("1 点だけなら、山はいつも 1 つ", all (\c -> countPeaks (rowActivity c 0 0.8 0 14) == 1) [0, 0.25, 0.5, 0.8]) ]
  where
    cont s = countPeaks (U.fromList [ exp (negate ((x - s / 2) * (x - s / 2)) / 2) + exp (negate ((x + s / 2) * (x + s / 2)) / 2) | x <- upTo (-6) 0.01 6.0001 ])
    th sg = headOr (-1) [ s | s <- below 0.2 0.05 8, twoRate s sg >= 0.5 ]
    t1 = th 0.5
    t2 = th 1.4

-- ==================================================
-- ここから下は「感覚の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（標本と光：深い青緑の暗がり、サンゴ色の信号、淡い金色の刺激）
type RGB = (Float, Float, Float)

bgC :: RGB
bgC = (8, 26, 31)                             -- 背景（深い青緑の暗がり）

inkC :: RGB
inkC = (240, 234, 220)                        -- 文字（オフホワイト）

coralC :: RGB
coralC = (255, 127, 107)

goldC :: RGB
goldC = (240, 206, 130)

tealC :: RGB
tealC = (96, 200, 194)

okC :: RGB
okC = (122, 214, 150)

badC :: RGB
badC = (255, 92, 92)

dimC :: RGB
dimC = (146, 174, 176)

panelC :: RGB
panelC = (14, 40, 47)

lineC :: RGB
lineC = (48, 86, 92)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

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

-- JavaScript の Math.round（.5 は大きいほうへ）
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

-- 数を書く（小数 d 桁。"-0.00" は "0.00" に。JavaScript の toFixed と同じ）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "-" else "") ++ (if d > 0 then ip ++ "." ++ fp else ip)
  where
    n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer
    ds = show n
    padded = replicate (d + 1 - length ds) '0' ++ ds
    (ip, fp) = splitAt (length padded - d) padded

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

-- 配列の最大（空なら −1e9）
maxV :: U.Vector Double -> Double
maxV = U.foldl' max (-1e9)

-- ---- 画像の道具：Img = 幅、高さ、明るさの配列。ガウスのぼかしは横 → たての 2 回のたたみこみ
data Img = Img { iw, ih :: !Int, px :: !(U.Vector Double) }

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

unitPos :: Double -> Double -> Double -> Float
unitPos v a b = d2f (clampv ((v - a) / (b - a)) (-0.02) 1.02)

gX, gY :: G -> Double -> Float
gX g v = gx g + unitPos v (gx0 g) (gx1 g) * gw g
gY g v = gy g + gh g - unitPos v (gy0 g) (gy1 g) * gh g

-- 枠・数字・軸の名前（単位つき）
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures
  [ Color (col panelC) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Color (col lineC) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , Pictures [ sayC (tick v) (gX g v) (gy g + gh g + 19) 14 (col dimC) | v <- xt ]
  , Pictures [ sayR (tick v) (gx g - 6) (gY g v + 5) 14 (col dimC) | v <- yt ]
  , sayR xl (gx g + gw g) (gy g + gh g + 37) 14 (col inkC)
  , say yl (gx g) (gy g - 8) 14 (col inkC) ]
  where tick = showNum . roundPrec 4

-- 値 v の位置に、枠いっぱいのたて線・横線
vLine, hLine :: G -> RGB -> Float -> Double -> Picture
vLine g c sw v = Color (col c) (lineW sw (gX g v, gy g) (gX g v, gy g + gh g))
hLine g c sw v = Color (col c) (lineW sw (gx g, gY g v) (gx g + gw g, gY g v))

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

-- a から step ずつ足して、b をこえない所まで（足し算をくり返す。p5.js 版の for と同じ値）
upTo :: Double -> Double -> Double -> [Double]
upTo a step b = takeWhile (<= b) (iterate (+ step) a)

below :: Double -> Double -> Double -> [Double]   -- 同じく、b より小さいあいだ
below a step b = takeWhile (< b) (iterate (+ step) a)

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
asciiText = concatMap (\c -> case c of { '∞' -> "inf"; '−' -> "-"; 'µ' -> "u"; _ -> [c] })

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

-- 左上の見出しと操作の説明（幅に合わせて単語の切れ目で折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [say t 30 36 20 (col inkC), notes 30 60 18 dimC (wrapText (envW env - 60) s)]

wrapText :: Float -> String -> [String]
wrapText w = go "" . words
  where
    go cur [] = [cur | not (null cur)]
    go cur (wd : ws)
      | null cur = go wd ws
      | textW (cur ++ " " ++ wd) 14 <= w = go (cur ++ " " ++ wd) ws
      | otherwise = cur : go wd ws

circleAt :: Float -> Float -> Float -> Picture -- 中心 (x, y)、直径 d の円
circleAt x y d = Translate x y (disc (max 0 d / 2))

ringAt :: Float -> Float -> Float -> Float -> Picture   -- 直径 d、太さ wt の輪
ringAt x y d wt = Translate x y (ring (max 0 d / 2) wt)

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

mouseXY :: Env -> (Float, Float)              -- マウスの位置（p5.js の mouseX, mouseY）
mouseXY env = let (mx, my) = envMouse env in (mx + envW env / 2, envH env / 2 - my)

-- マウスが 1 度でも動いたら、その位置（p5.js の mouseX, mouseY）。まだなら Nothing
pointer :: Env -> Bool -> Maybe (Double, Double)
pointer env seen = if seen then let (mx, my) = mouseXY env in Just (realToFrac mx, realToFrac my) else Nothing

isMotion :: Event -> Bool                     -- マウスが動いた・押された
isMotion ev = case ev of
  EventMotion _ -> True
  EventKey (MouseButton _) _ _ _ -> True
  _ -> False

-- ---- 自己テストの道具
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
