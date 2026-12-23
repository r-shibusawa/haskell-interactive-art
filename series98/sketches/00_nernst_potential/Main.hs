-- ============================================
-- 00 ネルンストの式 ─ 膜の内と外でイオンの濃度がちがうと、膜は小さな「電池」になる。
-- 濃いほうから薄いほうへ広がろうとする力と、電気が引きもどす力がちょうどつり合う電位（平衡電位）は
--   E = (RT / zF) · ln(外の濃度 / 内の濃度)　　R 気体定数、T 絶対温度、z イオンの価数、F ファラデー定数
-- 37 °C では RT/F = 26.73 mV。濃度の比が 10 倍で約 61.5 mV（1 価のとき）。
-- 1 K⁺　2 Na⁺　3 Cl⁻　ドラッグ：左右 = 外の濃度、上下 = 内の濃度　T 温度（37 / 20 / 6.3 °C）　R 教科書の値にもどす　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.|.))
import qualified Data.Vector as V
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

gasR, faraday :: Double
gasR = 8.314462618                            -- J/(mol·K)
faraday = 96485.33212                         -- C/mol

-- 名前、価数 z、外と内の濃度 [mM]、色
data Ion = Ion { iName :: String, iZ, iOut, iIn :: !Double, iCol :: RGB }

ions00 :: [Ion]                               -- ★（ほ乳類の細胞の教科書的な値）
ions00 = [Ion "K+" 1 5 140 yelC, Ion "Na+" 1 145 15 cyaC, Ion "Cl-" (-1) 110 10 magC]

temps00 :: [Double]                           -- ★ 温度 [°C]
temps00 = [37, 20, 6.3]

cMin, cMax :: Double                          -- 濃度の範囲 [mM]（対数の目盛り）
cMin = 1
cMax = 500

rtOverF :: Double -> Double                   -- [mV]
rtOverF celsius = (1000 * gasR * (celsius + 273.15)) / faraday

nernst :: Double -> Double -> Double -> Double -> Double   -- 平衡電位 [mV]
nernst z cOut cIn celsius = (rtOverF celsius / z) * log (cOut / cIn)

data World = World { wIon, wTemp :: !Int, wOut, wIn :: !Double }

start00 :: World
start00 = pickIon 0 (World 0 0 5 140)

pickIon :: Int -> World -> World
pickIon k w = let o = ion00 k in w { wIon = k, wOut = iOut o, wIn = iIn o }

ion00 :: Int -> Ion
ion00 k = at' ions00 k (Ion "K+" 1 5 140 yelC)

-- 点の位置（0〜1）、揺れのはじまり、揺れの速さ
dots00 :: V.Vector (Double, Double, Double, Double)
dots00 = V.fromList (withSeed 98 (timesR 600 ((,,,) <$> rnd <*> rnd <*> fmap (* 6.283) rnd <*> fmap (0.5 +) rnd)))

main :: IO ()
main = runSketch (sketch "98-00 Nernst potential" start00)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure start00
  , skDraw  = draw
  , skEvent = event }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "The Nernst equation: a concentration ratio makes the membrane a battery"
      "1 K+    2 Na+    3 Cl-    drag: left-right = outside, up-down = inside    T: temperature    R: textbook values    S: save"
  -- 左：膜の絵（上 = 細胞の外、下 = 細胞の内）
  , panelBox px py pw ph
  , drawDots env px py pw (ph * 0.5 - 14) cO ic 0
  , drawDots env px (my + 14) pw (ph * 0.5 - 14) cI ic 300
  , Color (col lineC) (rectTL px (my - 12) pw 24)
  , Color (col bgC) (rectTL (px + pw * 0.5 - 9) (my - 12) 18 24)   -- チャネル（このイオンだけが通れる穴）
  , noteS 16 ("outside the cell   " ++ iName o ++ " " ++ conc cO ++ " mM") (px + 14) (py + 24) inkC
  , noteS 16 ("inside the cell   " ++ iName o ++ " " ++ conc cI ++ " mM") (px + 14) (py + ph - 12) inkC
  , note "membrane" (px + 14) (my + 5) dimC
  , note ("only " ++ iName o ++ " passes") (px + pw - 170) (my + 5) dimC
  -- 2 つの力の矢印：広がる力（濃いほう → 薄いほう）と、電位 E のときの電気の力（逆向きで同じ大きさ）
  , if dir == 0 then Blank else Pictures
      [ Color (col ic) (arrow00 (ax - 46) (my - dir * len) (my + dir * len))
      , Color (col vioC) (arrow00 (ax + 46) (my + dir * len) (my - dir * len))
      , noteBg "diffusion" (ax - 140) (my - dir * (len + 12) + 5) ic
      , noteBg "electric force" (ax + 60) (my + dir * (len + 12) + 5) vioC ]
  -- 右：E と濃度の比のグラフ（横は対数）
  , plotAxes g "outside / inside ratio (power of 10)" "equilibrium potential E (mV)" [-2, -1, 0, 1, 2] [-120, -60, 0, 60, 120]
  , Pictures [ Color (colA (if on then 255 else 70) (iCol q)) (lineW (if on then 3 else 1.5) (gX g (-2), gY g (nernst (iZ q) 0.01 1 tc)) (gX g 2, gY g (nernst (iZ q) 100 1 tc)))
             | (k, q) <- zip [0 ..] ions00, let on = k == wIon w ]
  , Color (col inkC) (Pictures [dashLine 1 (gX g lx, gy g + gh g) (gX g lx, gY g eq), dashLine 1 (gx g, gY g eq) (gX g lx, gY g eq)])
  , dotAt g ic 13 lx eq
  , legend (gx g + 14) (gy g + 18) [ (iCol q, iName q ++ " (z = " ++ sgn q ++ ")") | q <- ions00 ]
  -- 数字
  , noteS 20 "E = (RT / zF) ln(out / in)" tx ty inkC
  , noteS 16 ("  = " ++ fmtN (rtOverF tc) 2 ++ " mV / (" ++ sgn o ++ ") x ln(" ++ fmtN cO 1 ++ " / " ++ fmtN cI 1 ++ ")") tx (ty + 30) dimC
  , noteS 28 ("  = " ++ fmtN eq 1 ++ " mV") tx (ty + 68) ic
  , notes tx (ty + 98) 21 dimC
      [ "temperature " ++ showNum tc ++ " degC: RT/F = " ++ fmtN (rtOverF tc) 2 ++ " mV"
      , "a ratio of 10 gives " ++ fmtN (rtOverF tc * log 10) 1 ++ " mV (z = +1)" ]
  , note ("textbook E at " ++ showNum tc ++ " degC:  " ++ concat [ iName q ++ " " ++ fmtN (nernst (iZ q) (iOut q) (iIn q) tc) 0 ++ "   " | q <- ions00 ] ++ "mV") tx (ty + 146) inkC
  , notes tx (ty + 172) 21 dimC
      [ "E: where the membrane settles if only this ion passes"
      , "cells pass K+ best, so rest is near E of K+ (see 01)" ]
  , drawSelfTest env selfTest ]
  where
    o = ion00 (wIon w)
    ic = iCol o
    tc = at' temps00 (wTemp w) 37
    cO = wOut w
    cI = wIn w
    eq = nernst (iZ o) cO cI tc
    conc c = fmtN c (if c < 10 then 1 else 0)
    sgn q = if iZ q > 0 then "+1" else "-1"
    px = 30
    py = 96
    pw = envW env * 0.42
    ph = envH env - 150
    my = py + ph * 0.5
    dir = if cO > cI then 1 else if cO < cI then -1 else 0 :: Float
    len = min (ph * 0.3) (d2f (abs (log (cO / cI)) * 22))
    ax = px + pw * 0.5
    g = G (envW env * 0.42 + 110) 124 (envW env * 0.58 - 160) (envH env * 0.42) (-2) 2 (-130) 130
    lx = log10 (cO / cI)
    tx = gx g
    ty = gy g + gh g + 64
    noteBg s x y c = Pictures [Color (colA 215 panelC) (rectTL (x - 4) (y - 16) (textW s 14 + 6) 21), note s x y c]

-- 濃度に比例した数の点（最大 300 個）がゆらゆら動く
drawDots :: Env -> Float -> Float -> Float -> Float -> Double -> RGB -> Int -> Picture
drawDots env x y w h c rgb off = Color (colA 200 rgb) (Pictures (map one [0 .. min 300 (jsRound (c * 0.6)) - 1]))
  where
    one i = case dots00 V.!? (off + i) of
      Nothing -> Blank
      Just (u, v, p, s) -> let t = i2d (envFrame env) * 0.02 * s + p
                           in circleAt (x + 10 + d2f u * (w - 20) + d2f (5 * cos t)) (y + 34 + d2f v * (h - 62) + d2f (5 * sin (1.3 * t))) 5

arrow00 :: Float -> Float -> Float -> Picture -- たての矢印（y1 → y2）
arrow00 x y1 y2 = Pictures [ thickLine 3 a b | (a, b) <- [((x, y1), (x, y2)), ((x, y2), (x - 6, y2 + 9 * s)), ((x, y2), (x + 6, y2 + 9 * s))] ]
  where s = if y2 > y1 then -1 else 1

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventMotion _ | envDown env -> pure (concFromMouse w)
  _ -> case keyOf ev of
    Just (KC c) | c >= '1' && c <= '3' -> pure (pickIon (fromEnum c - fromEnum '1') w)
    Just (KC 't') -> pure w { wTemp = (wTemp w + 1) `mod` length temps00 }
    Just (KC 'r') -> pure (pickIon (wIon w) w)
    Just (KC 's') -> saveSvg "nernst_potential" env (draw env w) >> pure w
    _ -> pure w
  where
    -- マウスの位置 → 濃度（対数の目盛り）
    concFromMouse q =
      let (mx, my) = mouseXY env
          u = clampv (realToFrac (mx / envW env)) 0 1
          v = clampv (1 - realToFrac ((my - 90) / (envH env - 130))) 0 1
      in q { wOut = cMin * (cMax / cMin) ** u, wIn = cMin * (cMax / cMin) ** v }

-- ---------- やってみよう ----------
-- 1. K⁺ で外の濃度を 5 → 10 mM に（左右にドラッグ）。E は何 mV 上がる？ 20 mM にするとさらに何 mV？
-- 2. 外と内を同じ濃度にすると E は？ 外と内を入れかえると？
-- 3. Cl⁻ は外のほうが濃いのに E がマイナス。なぜ？（z = −1）
-- 4. T で 6.3 °C（ヤリイカの実験の温度）に。E の大きさはどう変わる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("37 °C で RT/F = 26.73 mV（± 0.01）", near (rtOverF 37) 26.73 0.01)
  , ("K⁺ 外 5 mM・内 140 mM、37 °C の平衡電位は −89.1 mV（± 0.2）", near ek (-89.1) 0.2)
  , ("外の K⁺ を 2 倍にすると +18.5 mV（± 0.1）ずれる", near (nernst 1 10 140 37 - ek) 18.5 0.1)
  , ("外と内が同じ濃度なら 0 mV、入れかえると符号が逆", nernst 1 50 50 37 == 0 && near (nernst 1 140 5 37) (negate ek) 1e-9)
  , ("比が 10 倍で 61.5 mV（± 0.1、1 価、37 °C）", near (nernst 1 100 10 37) 61.5 0.1)
  , ("価数 −1（Cl⁻）は、同じ濃度で +1 のちょうど逆の符号", near (nernst (-1) 110 10 37) (negate (nernst 1 110 10 37)) 1e-12 && nernst (-1) 110 10 37 < -60)
  , ("温度が低いほど RT/F は小さい（6.3 °C で 24.08 mV ± 0.01）", near (rtOverF 6.3) 24.08 0.01 && rtOverF 6.3 < rtOverF 20 && rtOverF 20 < rtOverF 37) ]
  where ek = nernst 1 5 140 37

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

vioC :: RGB
vioC = (168, 140, 255)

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

log10 :: Double -> Double
log10 v = logBase 10 v

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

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

-- ---- 種つきの乱数（mulberry32。同じ種なら毎回同じ列 → 同じ信号・同じ雑音をくり返せる。p5.js 版と同じ列）
-- 状態は 32 ビットの数で、1 回引くごとに決まった数 rngStep だけ進む。だから k 回先の値へ直接とべる
rngStep :: Word32
rngStep = 0x6d2b79f5

seedOf :: Int -> Word32                       -- 種 s → はじめの状態（0 なら 1）
seedOf s = let w = fromIntegral s in if w == 0 then 1 else w

uniAt :: Word32 -> Int -> Double              -- 状態 s から k 番目（0 から数える）の 0〜1 の一様乱数
uniAt s k =
  let a = s + rngStep * fromIntegral (k + 1)
      t1 = (a `xor` (a `shiftR` 15)) * (a .|. 1)
      t2 = t1 `xor` (t1 + (t1 `xor` (t1 `shiftR` 7)) * (t1 .|. 61))
  in fromIntegral (t2 `xor` (t2 `shiftR` 14)) / 4294967296

-- 乱数を順に引く計算（p5.js 版で rnd() を呼ぶ順をそのまま書ける）
newtype R a = R { runR :: Word32 -> (a, Word32) }

instance Functor R where
  fmap f (R g) = R (\s -> case g s of (a, !s') -> (f a, s'))

instance Applicative R where
  pure a = R (\s -> (a, s))
  R f <*> R g = R (\s -> case f s of (h, !s1) -> case g s1 of (a, !s2) -> (h a, s2))

instance Monad R where
  R g >>= k = R (\s -> case g s of (a, !s1) -> runR (k a) s1)

withSeed :: Int -> R a -> a                   -- 種 s から始めて結果だけ
withSeed s m = fst (runR m (seedOf s))

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\s -> (uniAt s 0, s + rngStep))

timesR :: Int -> R a -> R [a]                 -- n 回くり返して結果を順に集める
timesR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else m >>= \x -> x `seq` go (k - 1) (x : acc)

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

-- 値 (vx, vy) の位置に直径 d の点
dotAt :: G -> RGB -> Float -> Double -> Double -> Picture
dotAt g c d vx vy = Color (col c) (circleAt (gX g vx) (gY g vy) d)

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
