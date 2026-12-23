-- ============================================
-- 01 静止膜電位 ─ 膜は K⁺ も Na⁺ も Cl⁻ も少しずつ通す。そのとき膜電位は、3 つの平衡電位を
-- 「通りやすさ（透過性 P）」で重みづけした値に落ち着く（ゴールドマン–ホジキン–カッツの式）：
--   V = (RT/F) · ln( (PK·[K]外 + PNa·[Na]外 + PCl·[Cl]内) / (PK·[K]内 + PNa·[Na]内 + PCl·[Cl]外) )
-- 静止のときは K⁺ がいちばん通りやすい（PK : PNa : PCl = 1 : 0.04 : 0.45）ので、V は K⁺ の平衡電位の近く。
-- Na⁺ の通りやすさを上げると V は Na⁺ の平衡電位へ引っぱられる ＝ 活動電位の入り口（04 へ）。
-- ドラッグ（左右）または ← → Na⁺ の通りやすさ　↑↓ K⁺ の通りやすさ　C Cl⁻ を通す／通さない　A 活動電位の山　R 静止にもどす　S 画面を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

gasR, faraday, celsius01 :: Double
gasR = 8.314462618
faraday = 96485.33212
celsius01 = 37                                -- ★ 温度 [°C]

data Conc = Conc { kOut, kIn, naOut, naIn, clOut, clIn :: !Double }

conc01 :: Conc                                -- ★ 濃度 [mM]（00 と同じ教科書的な値）
conc01 = Conc { kOut = 5, kIn = 140, naOut = 145, naIn = 15, clOut = 110, clIn = 10 }

data World = World { pK, pNa, pCl, wShown :: !Double }   -- 通りやすさの比と、画面に出す（なめらかに動く）V

rest01, peak01 :: World
rest01 = World 1 0.04 0.45 (-67)              -- ★ 静止のときの通りやすさの比 PK : PNa : PCl
peak01 = World 1 20 0.45 (-67)                -- ★ 活動電位の山のときの比（Na⁺ のチャネルが開く）

rtOverF :: Double -> Double                   -- [mV]
rtOverF celsius = (1000 * gasR * (celsius + 273.15)) / faraday

nernst :: Double -> Double -> Double -> Double -> Double
nernst z cOut cIn celsius = (rtOverF celsius / z) * log (cOut / cIn)

-- 膜電位 [mV]。Cl⁻ は負のイオンなので、内と外が入れかわる
ghk :: Double -> Double -> Double -> Conc -> Double -> Double
ghk k na cl c celsius = rtOverF celsius * log ((k * kOut c + na * naOut c + cl * clIn c) / (k * kIn c + na * naIn c + cl * clOut c))

vOf :: World -> Double                        -- 今の膜電位
vOf w = ghk (pK w) (pNa w) (pCl w) conc01 celsius01

eqK, eqNa, eqCl :: Double                     -- 3 つの平衡電位 [mV]
eqK = nernst 1 (kOut conc01) (kIn conc01) celsius01
eqNa = nernst 1 (naOut conc01) (naIn conc01) celsius01
eqCl = nernst (-1) (clOut conc01) (clIn conc01) celsius01

main :: IO ()
main = runSketch (sketch "98-01 Resting potential (GHK)" rest01)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure rest01 { wShown = vOf rest01 }
  , skStep  = \_ _ w -> pure w { wShown = wShown w + (vOf w - wShown w) * 0.2 }
  , skDraw  = draw
  , skEvent = event }

plotG :: Env -> G                             -- 右のグラフ（横は PNa / PK の対数）
plotG env = G (envW env * 0.4 + 110) 130 (envW env * 0.6 - 160) (envH env * 0.4) (-3) 2 (-110) 80

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Resting potential: pulled toward the equilibrium potential of the ion that passes best"
      "drag left-right or Left / Right: Na+ permeability    Up / Down: K+ permeability    C: Cl- on / off    A: peak of an action potential    R: rest    S: save"
  -- 左：電位のものさしと、3 本の「ばね」（太さ = 通りやすさ）
  , panelBox px py pw ph
  , Color (col lineC) (lineW 2 (ax, gY sc (-110)) (ax, gY sc 80))
  , Pictures [ Pictures [Color (col lineC) (lineW 2 (ax - 5, gY sc v) (ax, gY sc v)), sayR (fmtN v 0) (ax - 10) (gY sc v + 5) 14 (col dimC)] | v <- [-100, -80 .. 80] ]
  , note "(mV)" (ax + 8) (py + 22) dimC
  , Pictures [ Color (col c) (dashLine 1 (ax, gY sc e) (ex, gY sc e)) | (_, e, _, c, _) <- rows ]   -- 平衡電位の点線
  , Color (col panelC) (rectTL (ax + 6) (vy - 30) 152 22)   -- 文字の下じき（点線と重ならないように）
  , Pictures [ Pictures [ note ("E " ++ nm ++ " " ++ fmtN e 0 ++ " mV") (ex + 8) (gY sc e + 5 + dy) c
                        , if p > 0 then Color (colA 190 c) (lineW (d2f (clampv (2 + 5 * log10 (1 + 30 * p)) 1.5 22)) (bx + 40 * k, vy) (bx + 40 * k, gY sc e)) else Blank ]
             | (k, (nm, e, p, c, dy)) <- zip [0 ..] rows ]
  , Color (col inkC) (rectTL ax (vy - 3) (bx + 100 - ax) 6)
  , noteS 16 ("V = " ++ fmtN vm 1 ++ " mV") (ax + 10) (vy - 12) inkC
  , note "line width = how easily that ion passes" (px + 14) (py + ph - 12) dimC
  -- 右：V と PNa / PK のグラフ
  , plotAxes g "PNa / PK (power of 10)" "membrane potential V (mV)" [-3 .. 2] [-100, -50, 0, 50]
  , hDash g cyaC eqNa "E Na+"
  , hDash g yelC eqK "E K+"
  , curveXY g inkC 2.5 [ (u, ghk (pK w) (pK w * 10 ** u) (pCl w) conc01 celsius01) | i <- [0 .. 100 :: Int], let u = -3 + 0.05 * i2d i ]
  , dotAt g cyaC 14 (log10 r) vm
  -- 数字
  , noteS 17 ("PK : PNa : PCl = " ++ fmtN (pK w) 2 ++ " : " ++ fmtN (pNa w) (if pNa w < 1 then 3 else 1) ++ " : " ++ fmtN (pCl w) 2) tx ty inkC
  , noteS 28 ("V = " ++ fmtN vm 1 ++ " mV") tx (ty + 44) inkC
  , notes tx (ty + 74) 21 okC
      (if r < 0.2 then ["at rest: K+ passes best,", "so V sits near E K+ (a little above it)"]
       else if r > 5 then ["peak of an action potential: Na+ passes best,", "so V comes near E Na+"]
       else ["in between: K+ and Na+ pull against each other"])
  , notes tx (ty + 122) 21 dimC
      [ "mM, out / in:  K+ 5 / 140   Na+ 145 / 15   Cl- 110 / 10   (" ++ showNum celsius01 ++ " degC)"
      , "The concentrations never change here: only which ions pass."
      , "That alone moves V by more than 100 mV" ]
  , drawSelfTest env selfTest ]
  where
    vm = vOf w
    r = pNa w / pK w
    px = 30
    py = 96
    pw = envW env * 0.4
    ph = envH env - 150
    sc = G px (py + 30) pw (ph - 60) 0 1 (-110) 80
    ax = px + 90
    bx = px + pw * 0.51
    ex = bx + 100
    vy = gY sc (wShown w)
    rows = [("K+", eqK, pK w, yelC, 0), ("Na+", eqNa, pNa w, cyaC, 0), ("Cl-", eqCl, pCl w, magC, 0)] :: [(String, Double, Double, RGB, Float)]
    g = plotG env
    tx = gx g
    ty = gy g + gh g + 66

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventMotion _ | envDown env ->
    let g = plotG env
        u = clampv (realToFrac ((fst (mouseXY env) - gx g) / gw g)) 0 1
    in pure w { pNa = pK w * 10 ** (-3 + 5 * u) }
  _ -> case keyOf ev of
    Just KR -> pure w { pNa = clampv (pNa w * 1.25) 0.001 100 }
    Just KL -> pure w { pNa = clampv (pNa w / 1.25) 0.001 100 }
    Just KU -> pure w { pK = clampv (pK w * 1.25) 0.05 20 }
    Just KD -> pure w { pK = clampv (pK w / 1.25) 0.05 20 }
    Just (KC 'c') -> pure w { pCl = if pCl w > 0 then 0 else pCl rest01 }
    Just (KC 'a') -> pure peak01 { wShown = wShown w }
    Just (KC 'r') -> pure rest01 { wShown = wShown w }
    Just (KC 's') -> saveSvg "resting_potential_ghk" env (draw env w) >> pure w
    _ -> pure w

-- ---------- やってみよう ----------
-- 1. 静止の V は E K⁺（−89 mV）より少し高い。なぜ？（Na⁺ も少しだけ通るから）
-- 2. → を押して Na⁺ の通りやすさを上げていく。V が 0 mV をこえるのは PNa / PK がいくつのとき？
-- 3. A（活動電位の山）と R（静止）を交互に押す。V はどこからどこへ動く？ E Na⁺ には届く？
-- 4. C で Cl⁻ を通さなくすると、静止の V はどちらへ動く？ E Cl⁻ と V の上下を見て説明しよう
-- 5. ↑ で K⁺ の通りやすさを上げると、V はどうなる？（K⁺ のチャネルが開く = 活動電位のあとの下がりすぎ）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("K⁺ だけが通るなら、GHK の式 = K⁺ のネルンストの式（" ++ fmtN eK 1 ++ " mV）", near (f 1 0 0) eK 1e-9 && near eK (-89.1) 0.2)
  , ("Na⁺ だけなら Na⁺ の、Cl⁻ だけなら Cl⁻ の平衡電位", near (f 0 1 0) eNa 1e-9 && near (f 0 0 1) eCl 1e-9)
  , ("静止（1 : 0.04 : 0.45）の膜電位は −67.3 mV（± 0.5）で、E K⁺ より高い", near rest (-67.3) 0.5 && rest > eK)
  , ("Na⁺ の通りやすさを上げるほど、V は上がりつづける", and (zipWith (<) sweep (drop 1 sweep)) && lastOr 0 sweep > 40)
  , ("V はいつも、3 つの平衡電位のいちばん低い値といちばん高い値のあいだ", and [ v >= min eK (min eNa eCl) - 1e-9 && v <= max eK (max eNa eCl) + 1e-9 | a <- [0, 0.01, 1, 50], b <- [0, 0.3, 5], let v = f 1 a b ])
  , ("3 つの通りやすさを全部 7 倍にしても V は同じ（比だけで決まる）", near (f 7 0.28 3.15) rest 1e-9)
  , ("活動電位の山（1 : 20 : 0.45）では V > +40 mV で、E Na⁺ はこえない", f 1 20 0.45 > 40 && f 1 20 0.45 < eNa) ]
  where
    f a b c = ghk a b c conc01 37
    eK = nernst 1 5 140 37
    eNa = nernst 1 145 15 37
    eCl = nernst (-1) 110 10 37
    rest = f 1 0.04 0.45
    sweep = [ f 1 (10 ** (-3 + 0.25 * i2d i)) 0.45 | i <- [0 .. 20 :: Int] ]

-- ==================================================
-- ここから下は「神経の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（暗室のオシロスコープ：黄色の波形、水色の補助線、白っぽい文字）
type RGB = (Float, Float, Float)

bgC :: RGB
bgC = (17, 13, 27)                            -- 背景（暗室）

inkC :: RGB
inkC = (238, 234, 224)                        -- 文字

yelC :: RGB
yelC = (255, 214, 64)

cyaC :: RGB
cyaC = (104, 218, 232)

magC :: RGB
magC = (244, 114, 168)

okC :: RGB
okC = (126, 224, 150)

badC :: RGB
badC = (255, 112, 92)

dimC :: RGB
dimC = (158, 152, 182)

panelC :: RGB
panelC = (27, 22, 41)

lineC :: RGB
lineC = (66, 58, 92)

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

log10 :: Double -> Double
log10 v = logBase 10 v

lastOr :: a -> [a] -> a
lastOr d xs = if null xs then d else last xs

-- 数を書く（小数 d 桁。"-0.00" は "0.00" に。負の符号は −。画面では ASCII の - になる）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "−" else "") ++ (if d > 0 then ip ++ "." ++ fp else ip)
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

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

unitPos :: Double -> Double -> Double -> Float
unitPos v a b = d2f (clampv ((v - a) / (b - a)) (-0.01) 1.01)

gX, gY :: G -> Double -> Float
gX g v = gx g + unitPos v (gx0 g) (gx1 g) * gw g
gY g v = gy g + gh g - unitPos v (gy0 g) (gy1 g) * gh g

-- 枠・目もりの線・数字・軸の名前（単位つき）
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures
  [ Color (col panelC) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Pictures [ vLine g (colA 110 lineC) 1 v | v <- xt ]
  , Pictures [ hLine g (colA 110 lineC) 1 v | v <- yt ]
  , Color (col lineC) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , Pictures [ sayC (tick v) (gX g v) (gy g + gh g + 19) 14 (col dimC) | v <- xt ]
  , Pictures [ sayR (tick v) (gx g - 6) (gY g v + 5) 14 (col dimC) | v <- yt ]
  , sayR xl (gx g + gw g) (gy g + gh g + 37) 14 (col inkC)
  , say yl (gx g) (gy g - 8) 14 (col inkC) ]
  where tick = showNum . roundPrec 4

-- 値 v の位置に、枠いっぱいのたて線・横線
vLine, hLine :: G -> Color -> Float -> Double -> Picture
vLine g c sw v = Color c (lineW sw (gX g v, gy g) (gX g v, gy g + gh g))
hLine g c sw v = Color c (lineW sw (gx g, gY g v) (gx g + gw g, gY g v))

hDash :: G -> RGB -> Double -> String -> Picture
hDash g c v s = Pictures [ Color (col c) (dashLine 1 (gx g, gY g v) (gx g + gw g, gY g v)), sayR s (gx g + gw g - 4) (gY g v - 4) 14 (col c) ]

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

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Pictures [Color (col panelC) (rectTL x y w h), Color (col lineC) (frameTL 1 x y w h)]

dashLine :: Float -> (Float, Float) -> (Float, Float) -> Picture  -- 点線（線 5、すき間 5）
dashLine wt (x1, y1) (x2, y2) = Pictures [ lineW wt (p s) (p (min l (s + 5))) | l > 0, s <- takeWhile (< l) (iterate (+ 10) 0) ]
  where
    l = dist2 (x1, y1) (x2, y2)
    p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)

mouseXY :: Env -> (Float, Float)              -- マウスの位置（p5.js の mouseX, mouseY）
mouseXY env = let (mx, my) = envMouse env in (mx + envW env / 2, envH env / 2 - my)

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
