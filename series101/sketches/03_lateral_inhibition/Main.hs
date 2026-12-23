-- ============================================
-- 03 側抑制 ─ となりどうしの細胞が抑え合うと、明るさの「境目」が強調される（マッハの帯）。
-- 出力 = 自分の入力 − K × まわりの細胞の重みつき平均。明るい側は境目のすぐ横でもっと明るく、暗い側はもっと暗く見える。
-- M で「入力を使って抑える」（順方向）と「出力を使って抑え合う」（相互。カブトガニの眼で調べられた形）を切りかえる。
--   一様な所の出力は、順方向なら (1 − K) × 入力、相互なら 入力 / (1 + K)
-- 1〜4 入力の形　↑↓ 抑制の強さ K　← → 抑制の広がり　M 順方向／相互　S 画面を保存（SVG）
-- （この帯が「見える」錯視としての話は series48）
-- ============================================
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.List (foldl')
import qualified Data.Vector.Unboxed as U
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

nc3 :: Int                                    -- 細胞の数（1 列）
nc3 = 160

dark3, bright3 :: Double                      -- ★ 入力の暗い所と明るい所
dark3 = 0.3
bright3 = 0.7

input3 :: Int -> U.Vector Double              -- 入力の明るさ（0〜1）
input3 s = U.generate nc3 f
  where f i = case s of
          0 -> if i < nc3 `div` 2 then dark3 else bright3
          1 -> dark3 + (bright3 - dark3) * clampv (i2d (i - 65) / 30) 0 1
          2 -> 0.2 + 0.15 * i2d (i `div` 32)
          _ -> if (i >= 38 && i < 41) || (i >= 80 && i < 120) then bright3 else dark3

-- まわりの重みつき平均（自分は入れない。重みはガウス、合計 1。はしの外は、はしの値）
surroundMean :: U.Vector Double -> Double -> U.Vector Double
surroundMean a wid = U.generate n (\i -> go i 1 0 / ws)
  where
    n = U.length a
    r = ceilI (3 * wid)
    wt = U.generate r (\k -> let q = i2d (k + 1) in exp ((-q * q) / (2 * wid * wid)))
    ws = U.foldl' (\s v -> s + 2 * v) 0 wt
    go !i !k !s | k > r = s
                | otherwise = go i (k + 1) (s + U.unsafeIndex wt (k - 1) * (U.unsafeIndex a (max 0 (i - k)) + U.unsafeIndex a (min (n - 1) (i + k))))

inhibit, inhibitMutual :: U.Vector Double -> Double -> Double -> U.Vector Double
inhibit a k wid = U.zipWith (\v m -> v - k * m) a (surroundMean a wid)   -- 順方向：入力で抑える
-- 相互：r = 入力 − K·（まわりの r の平均）。つり合うまで 60 回くり返す（K < 1 なので収束する）
inhibitMutual a k wid = foldl' (\r _ -> U.zipWith (\v m -> v - k * m) a (surroundMean r wid)) a [1 .. 60 :: Int]

data World = World { wK, wWid :: !Double, wShape :: !Int, wMutual :: !Bool, wOut :: !(U.Vector Double) }

remake :: World -> World                      -- 設定が変わったら出力を計算し直す
remake w = w { wOut = (if wMutual w then inhibitMutual else inhibit) (input3 (wShape w)) (wK w) (wWid w) }

start03 :: World
start03 = remake (World 0.6 4 1 False U.empty)

main :: IO ()
main = runSketch (sketch "101-03 Lateral inhibition" start03)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure start03
  , skDraw  = draw
  , skEvent = event }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Lateral inhibition: neighbours hold each other down, and edges stand out"
      "1-4: shape of the input | Up / Down: strength K | Left / Right: spread | M: feedforward / mutual | S: save"
  , strip a 118 1.15 ("input (light): " ++ shapeName)
  , strip r 228 (1.15 / flat) "output after lateral inhibition (uniform areas shown equally bright)"
  , plotAxes g "cell number (place)" "strength" [0, 40, 80, 120] [0, 0.5, 1]
  , drawCurve g coralC 3 i2d rn
  , drawCurve g goldC 1.8 i2d a
  -- 右：配線の図と数字
  , legend rx 130 [(goldC, "input"), (coralC, "output (/ " ++ fmtN flat 2 ++ ")")]
  , Pictures [ wiring i | i <- [0 .. 4] ]
  , note "in" (bx + 246) (by + 5) goldC
  , note "out" (bx + 242) (by + 75) inkC
  , note "teal = inhibition (to centre)" rx (by + 110) tealC
  , note (if mutual then "mutual: outputs inhibit" else "feedforward: inputs inhibit") rx ty inkC
  , note ("K = " ++ fmtN k 1 ++ "   spread = " ++ showNum (wWid w) ++ " cells") rx (ty + 26) inkC
  , note ("uniform: x " ++ (if mutual then "1/(1 + K)" else "(1 - K)") ++ " = " ++ fmtN flat 2) rx (ty + 50) tealC
  , case wShape w of
      0 -> Pictures [ notes rx (ty + 82) 22 coralC ["bright side bump +" ++ fmtN (r U.! h - flat * bright3) 3, "dark side dip    -" ++ fmtN (flat * dark3 - r U.! (h - 1)) 3]
                    , if mutual then Blank else note ("(K x step / 2 = " ++ fmtN (k * (bright3 - dark3) / 2) 3 ++ ")") rx (ty + 126) dimC ]
      1 -> notes rx (ty + 82) 20 coralC ["at the corners of the ramp:", "a bright and a dark band", "(Mach bands)"]
      _ -> Blank
  , notes rx (ty + 160) 20 dimC ["the output tells differences", "from the surround, not the", "absolute brightness"]
  , drawSelfTest env selfTest ]
  where
    (k, mutual, r) = (wK w, wMutual w, wOut w)
    a = input3 (wShape w)
    shapeName = at' ["step", "ramp", "stairs", "thin line and thick line"] (wShape w) ""
    flat = if mutual then 1 / (1 + k) else 1 - k
    h = nc3 `div` 2
    x = 80
    wd = min 860 (envW env - 400)
    cw = wd / i2f nc3
    edge i = i2f (round (x + i2f i * cw))
    strip arr y sc nm = Pictures [ Pictures [ Color (col (grayOf (arr U.! i * sc))) (rectTL (edge i) y (edge (i + 1) - edge i) 70) | i <- [0 .. nc3 - 1] ], note nm x (y - 8) inkC ]
    rn = U.map (/ flat) r                     -- 一様な所が入力と同じ高さになるようにそろえる
    g = G x 350 wd (min 300 (envH env - 460)) 0 (i2d (nc3 - 1)) (min 0 (fst (rangeV rn))) (max 1 (snd (rangeV rn)))
    rx = x + wd + 40
    bx = rx + 20
    by = 250
    ty = by + 150
    wiring i = Pictures
      [ Color c (lineW 2 (p, by) (p, by + 60)), Color (col goldC) (circleAt p by 16), Color c (circleAt p (by + 70) 20)
      , if i == 2 then Blank else Color (col tealC) (lineW (d2f (1 + 3 * k * (if abs (i - 2) == 1 then 1 else 0.4))) from to) ]
      where
        c = col (if i == 2 then coralC else dimC)
        p = bx + i2f i * 56
        s = if i < 2 then 1 else -1 :: Float
        (from, to) = if mutual then ((p + 10 * s, by + 70), (bx + 112 - 12 * s, by + 70)) else ((p, by + 10), (bx + 112 - 9 * s, by + 62))

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just (KC c) | c >= '1' && c <= '4' -> pure (remake w { wShape = fromEnum c - fromEnum '1' })
  Just KU -> pure (remake w { wK = min 0.9 (i2d (jsRound (wK w * 10 + 1)) / 10) })
  Just KD -> pure (remake w { wK = max 0 (i2d (jsRound (wK w * 10 - 1)) / 10) })
  Just KR -> pure (remake w { wWid = min 12 (wWid w + 1) })
  Just KL -> pure (remake w { wWid = max 1 (wWid w - 1) })
  Just (KC 'm') -> pure (remake w { wMutual = not (wMutual w) })
  Just (KC 's') -> saveSvg "lateral_inhibition" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 2（坂）を選び、K を 0 から上げていこう。帯はどこに出てくる？
-- 2. ← → で広がりを変えると、帯の太さはどうなる？
-- 3. 4（細い線と太い線）で、太い帯の中央と、はしの明るさをくらべよう
-- 4. M で相互の抑制にすると、帯のとなりにもう 1 本、弱い帯が見える？（1 の段差で見よう）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("一様な入力：順方向の出力はどこでも (1 − K) × 入力", U.all (\v -> near v (0.4 * 0.5) 1e-12) (inhibit u 0.6 4))
  , ("一様な入力：相互の抑制では 入力 / (1 + K)", U.all (\v -> near v (0.5 / 1.6) 1e-9) (inhibitMutual u 0.6 4))
  , ("段差：明るい側に行きすぎ、暗い側にへこみができ、大きさはどちらも K × 段差 / 2", near (r U.! h - hiF) (0.6 * 0.4 / 2) 1e-12 && near (loF - r U.! (h - 1)) (0.6 * 0.4 / 2) 1e-12)
  , ("ふくらみがいちばん大きいのは境目のすぐ横、遠くでは一様な値にもどる", argMaxV r == h && argMaxV (U.map negate r) == h - 1 && near (r U.! (h + 40)) hiF 1e-12 && near (r U.! (h - 40)) loF 1e-12)
  , ("坂：明るい帯は坂の上の角（95 番）、暗い帯は下の角（65 番）のすぐ近く（" ++ show iM ++ " 番と " ++ show im ++ " 番）", abs (iM - 95) <= 4 && abs (im - 65) <= 4 && rp U.! iM > hiF + 0.005 && rp U.! im < loF - 0.005)
  , ("K = 0 なら、出力は入力とまったく同じ", inhibit a 0 4 == a)
  , ("相互の抑制は、つり合いの式 r = 入力 − K·（まわりの r）を満たし、段差に行きすぎができる", res < 1e-9 && q U.! h > bright3 / 1.6 + 0.02) ]
  where
    u = U.replicate nc3 0.5
    a = input3 0
    r = inhibit a 0.6 4
    h = nc3 `div` 2
    hiF = 0.4 * bright3
    loF = 0.4 * dark3
    rp = inhibit (input3 1) 0.6 4
    iM = argMaxV rp
    im = argMaxV (U.map negate rp)
    q = inhibitMutual a 0.6 4
    res = maxV (U.zipWith3 (\v x m -> abs (v - (x - 0.6 * m))) q a (surroundMean q 4))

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

ceilI :: Double -> Int
ceilI v = ceiling (clampv v (-1e15) 1e15)

-- JavaScript の Math.round（.5 は大きいほうへ）
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

-- 配列の最小と最大
rangeV :: U.Vector Double -> (Double, Double)
rangeV v = (U.foldl' min (1 / 0) v, U.foldl' max (-1 / 0) v)

-- いちばん大きい値の番号（同点なら小さい番号）
argMaxV :: U.Vector Double -> Int
argMaxV v = if U.null v then 0 else U.maxIndexBy (\a b -> if a < b then LT else GT) v

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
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
grayOf :: Double -> RGB
grayOf v = let g = d2f (255 * clampv v 0 1) in (g, g, g)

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

-- ys の i 番目を x = xOf i に。長いときは間引いて 700 点まで
drawCurve :: G -> RGB -> Float -> (Int -> Double) -> U.Vector Double -> Picture
drawCurve g c sw xOf ys = curveXY g c sw [ (xOf i, U.unsafeIndex ys i) | i <- [0, stride .. n - 1] ]
  where n = U.length ys
        stride = max 1 ((n + 699) `div` 700)

legend :: Float -> Float -> [(RGB, String)] -> Picture   -- 凡例：[(色, 名前)]
legend x y items = Pictures
  [ Pictures [Color (col c) (lineW 3 (x, yy) (x + 18, yy)), say s (x + 26) (yy + 5) 14 (col inkC)]
  | (k, (c, s)) <- zip [0 ..] items, let yy = y + 20 * i2f k ]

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

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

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
