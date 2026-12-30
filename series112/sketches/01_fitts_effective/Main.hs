-- ============================================
-- 01 ねらいと散らばり ─ 急ぐほど、速く着くが、散らばる。4 人の合成の利用者が、同じねらいを、ちがう急ぎ方で指す。
-- 有効幅 We = 4.133 × SD：「実際に使った幅」。散らばりが We = W のとき、外れは約 4 %（正確には 3.9 %）。
-- 時間 MT = a + b·log₂(D/We + 1)、スループット = log₂(D/We + 1) ÷ MT。a = 0 なら急ぎ方によらず 1/b。a > 0 だと、急ぐほど下がる（これが限界）。
-- 式はフィッツの法則（シャノン形、有効幅つき）。a、b、急ぎ方の 4 段階は、この教材で決めた模型。
-- ← → ねらいまでの距離　↑↓ ねらいの幅　Z a を切りかえ　N 別の試行　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

hurry :: [(String, Double, RGB)]
hurry = [("careful", 0.6, aoi), ("normal", 1.0, okc), ("in a hurry", 1.7, kin), ("in a big hurry", 2.6, shu)]   -- ★ We ÷ W

slope, ke :: Double
slope = 0.18                                  -- ★ b [秒/ビット]
ke = sqrt (2 * pi * exp 1)                    -- 4.1327…

cuts :: [Double]
cuts = [0.04, 0, 0.2]                         -- ★ a [秒]（Z で切りかえ）

shots :: Int
shots = 240                                   -- 1 人の試行の数

idx, missW :: Double -> Double -> Double
idx d w = logBase 2 (d / w + 1)               -- むずかしさ [ビット]
missW s w = 2 * (1 - phiCdf (w / 2 / s))      -- 外れる確率（まん中をねらう正規分布、標準偏差 s）

missP :: Double -> Double
missP h = missW (h / ke) 1                    -- 急ぎ方 h = We ÷ W のときの、外れる確率

timeOf :: Double -> Double -> Double -> Double
timeOf d we a = a + slope * idx d we          -- 平均の時間 [秒]

-- 合成の試行：着いた所のずれ、時間、標準偏差、有効幅、平均の時間、外れの割合、スループット（名目の幅で、有効幅で）
data Trials = Trials { xsT, tsT :: [Double], sdT, weT, mtT, missT, tpN, tpE :: !Double }

trials :: Double -> Double -> Double -> Double -> Int -> Int -> Trials
trials d w h a seed n = Trials xs ts s we mt (i2d (length (filter (\x -> abs x > w / 2) xs)) / i2d n) (idx d w / mt) (idx d we / mt)
  where
    sd = h * w / ke
    m = timeOf d (h * w) a
    (xs, ts) = unzip (withSeed (1100 + seed) (replicateR n one))
    one = do
      !x <- fmap (sd *) randn
      !t <- fmap (\v -> m * clampv (1 + 0.12 * v) 0.6 1.4) randn
      pure (x, t)
    s = sdOf xs
    we = ke * s
    mt = meanOf ts

data World = World { dist, wide, clock :: !Double, cut, seed, demo :: !Int, runs :: [Trials], auto :: !Bool }

start01 :: World
start01 = renew (World 420 60 0 0 1 0 [] True)

renew :: World -> World
renew w = w { clock = 0, runs = [ trials (dist w) (wide w) h (cutOf w) (seed w * 10 + i) shots | (i, (_, h, _)) <- ixs hurry ] }

cutOf :: World -> Double
cutOf w = at' cuts (cut w) 0

main :: IO ()
main = runSketch (sketch "112-01 Aiming and scatter" start01)
  { skBack = col kami
  , skStart = \_ -> printSelfTest selfTest >> pure start01
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "fitts_effective" env (scene env w) >> pure w
      k -> pure (onKey k w) }

step :: Double -> World -> World
step dt w0
  | auto w && clock w > 14 = let q = (demo w + 1) `mod` 4 in renew w { demo = q, wide = at' [60, 60, 30, 90] q 60, cut = at' [0, 1, 2, 0] q 0 }
  | otherwise = w
  where w = w0 { clock = clock w0 + dt }

onKey :: Btn -> World -> World
onKey k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start01
  ArrL -> hand w { dist = max 180 (dist w - 40) }
  ArrR -> hand w { dist = min 500 (dist w + 40) }
  ArrU -> hand w { wide = min 110 (wide w + 10) }
  ArrD -> hand w { wide = max 20 (wide w - 10) }
  Ch 'z' -> hand w { cut = (cut w + 1) `mod` 3 }
  Ch 'n' -> hand w { seed = seed w + 1 }
  _ -> w
  where hand v = renew v { auto = False }

scene :: Env -> World -> Picture
scene env w = view env (
  [ kamiBg env, hudTitle env "Aiming and scatter" "LEFT RIGHT distance   UP DOWN target width   Z change a   N new trials   A auto   R restart   S save" ]
  ++ [ lane w q s 40 (90 + i2f i * lh) wd (lh - 10) | (i, (q, s)) <- ixs (zip hurry (runs w)) ]
  ++ [ side w (40 + wd + 24) 90 (envW env - wd - 104) (h - 10), autoBadge env (auto w), drawSelfTest env ])
  where { wd = envW env * 0.6; h = envH env - 128; lh = h / 4 }

lane :: World -> (String, Double, RGB) -> Trials -> Float -> Float -> Float -> Float -> Picture    -- 1 人ぶんのレーン：左の丸から、右のねらいへ
lane w (nm, _, c) s x y wd h = Pictures (
  [ panelBox x y wd h, rectSF 1.5 aoi mizu 3 (tx - ww / 2) (cy - bh / 2) ww bh, ringAt 255 1.5 aoi x0 cy 26 ]
  ++ [ dotA (if out then 210 else 105) (if out then badc else c) (max x0 (min (x + wd - 8) (tx + d2f v * k))) (cy + (i2f ((j * 37) `mod` 100) / 100 - 0.5) * bh * 0.86) 5
     | (j, v) <- take shown (ixs (xsT s)), let out = abs v > wide w / 2 ]
  ++ [ Pictures [seg 90 2 c x0 cy cx cy, cursorIcon cx cy 20 ink (u >= 1)]
     | (x1, t) : _ <- [rest], let { u = clampv ((clock w - acc) / t) 0 1; cx = x0 + d2f ((dist w + x1) * minJerk u) * k } ]
  ++ [ seg 255 3 c (tx - we / 2) by (tx + we / 2) by, seg 255 3 c (tx - we / 2) (by - 5) (tx - we / 2) (by + 5), seg 255 3 c (tx + we / 2) (by - 5) (tx + we / 2) (by + 5)
     , say nm (x + 14) (y + 22) c 16 L, say ("time " ++ fmtN (mtT s) 2 ++ " s") (x + 14) (y + h - 12) ink 14 L
     , say ("SD " ++ fmtN (sdT s) 1 ++ "   We = 4.133 x SD = " ++ fmtN (weT s) 0 ++ " (W = " ++ fmtN (wide w) 0 ++ ")") (x + 134) (y + h - 12) dimc 14 L
     , say ("missed " ++ fmtN (missT s * 100) 1 ++ " %") (x + wd - 12) (y + h - 12) (if missT s > 0.06 then badc else ink) 14 R ])
  where
    k = (wd - 250) / 560
    x0 = x + 110
    tx = x0 + d2f (dist w) * k
    cy = y + h * 0.46
    bh = h * 0.5
    ww = d2f (wide w) * k
    we = d2f (weT s) * k
    by = cy + bh / 2 + 13
    (n, acc, rest) = go (0 :: Int) 0 (zip (xsT s) (tsT s))
    go !i !a ((_, t) : q) | a + t + 0.12 < clock w = go (i + 1) (a + t + 0.12) q
    go i a q = (i, a, q)
    shown = n + floorI (clock w * clock w * 2)

side :: World -> Float -> Float -> Float -> Float -> Picture
side w x y wd h = Pictures (
  [ panelBox x y wd h, say ("D = " ++ fmtN (dist w) 0 ++ "   W = " ++ fmtN (wide w) 0 ++ "   a = " ++ fmtN a 2 ++ " s") bx (y + 28) ink 16 L
  , sayFit ("nominal difficulty log2(D/W + 1) = " ++ fmtN (idx (dist w) (wide w)) 2 ++ " bits") bx (y + 50) dimc 14 L (wd - 40)
  , plotAxes g "hurry  We / W" "throughput [bits/s]" [0.5, 1, 1.5, 2, 2.5, 3] (filter (<= gy1 g) [0, 2, 4, 6, 8, 10, 12, 16, 20])
  , dashSeg 255 1 namari (gx g) yb (gx g + gw g) yb, say "1/b" (gx g + gw g - 4) (yb - 5) dimc 14 R
  , drawCurve g namari 2.5 nominal, drawCurve g shu 3 [ (q, idx (dist w) (q * wide w) / t) | (q, t) <- qs ] ]
  ++ [ Pictures [boxA 255 namari (p - 5) (gY g (tpN s) - 5) 10 10, dotA 255 shu p (gY g (tpE s)) 12] | ((_, q, _), s) <- zip hurry (runs w), let p = gX g q ]
  ++ [ legend (gx g + 12) (gy g + gh g - 34) [(shu, "with effective width We"), (namari, "with nominal width W")]
     , sayFit ("share of misses (theory -> these " ++ show shots ++ " trials)") bx q0 ink 14 L (wd - 40) ]
  ++ [ Pictures [ say nm bx (yy + 14) dimc 14 L, hbar (bx + 112) (yy + 4) (wd - 322) 12 (missP r / 0.5) c, say (fmtN (missP r * 100) 1 ++ " -> " ++ fmtN (missT s * 100) 1 ++ " %") (x + wd - 16) (yy + 15) ink 14 R ]
     | (i, ((nm, r, c), s)) <- ixs (zip hurry (runs w)), let yy = q0 + 12 + i2f i * 24 ]
  ++ [ sayBox (if a == 0 then "With a = 0 the throughput stays at 1/b, hurry or not. With the nominal width, people in a hurry look better than they are."
               else "a = " ++ fmtN a 2 ++ " s never shrinks, however much you hurry. So the red line falls too. \"Constant\" is only an approximation over a narrow range.") bx (q0 + 134) (wd - 40) dimc ])
  where
    bx = x + 20
    a = cutOf w
    qs = [ (q, timeOf (dist w) (q * wide w) a) | k <- [0 .. 60 :: Int], let q = 0.4 + 2.6 * i2d k / 60 ]
    nominal = [ (q, idx (dist w) (wide w) / t) | (q, t) <- qs ]
    g = G { gx = bx + 24, gy = y + 92, gw = wd - 64, gh = h * 0.4, gx0 = 0.4, gx1 = 3, gy0 = 0, gy1 = i2d (ceiling (max 8 (maxOf (map snd nominal))) :: Int) }
    yb = gY g (1 / slope)
    q0 = gy g + gh g + 62

-- ---------- やってみよう ----------
-- 1. Z で a を 0 にすると、赤い線はどうなる？ 0.2 にすると？
-- 2. 急いだ人の「名目の」スループットが高いのは、本当に上手だから？
-- 3. ねらいの幅を変えないで、外れを 4 % くらいにするには、We をどうすればいい？
-- 4. ★ hurry に、5 人目（We ÷ W = 0.3）を足すと、時間はどれだけのびる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("√(2πe) = 4.133（正規分布の情報の量から来る数）", near ke 4.133 0.001)
  , ("We = W なら、外れは約 4 %。ちょうど 4 % になるのは 4.107 × SD", near (missP 1) 0.04 0.002 && missP 1 < 0.04 && near (missP (ke / 4.1075)) 0.04 2e-5)
  , ("4000 回の SD から、植えつけた有効幅がもどる（5 % 以内）", and [ near (weT s / w / h) 1 0.05 | (h, s) <- zip hs big ])
  , ("4000 回の外れの割合は、正規分布の計算と合う", and [ near (missT s) (missP h) 0.03 | (h, s) <- zip hs big ])
  , ("a = 0 なら、有効幅のスループットは、急ぎ方によらず 1/b（4 % 以内）", all (\s -> near (tpE s * slope) 1 0.04) big)
  , ("名目の幅で計算すると、急ぐほど大きく出てしまう（4 人で 1.5 倍以上の差）", rising tn && maxOf tn > 1.5 * minOf tn)
  , ("a > 0 なら、スループットは急ぐほど下がる（一定なのは a = 0 だけ）", and [ f (h + 0.1) < f h | h <- takeWhile (< 3) (iterate (+ 0.1) 0.4) ] && f 2.6 < 0.88 * f 0.6)
  , ("距離と幅を同じ倍率にしても、時間は同じ", near (timeOf (3 * d) (3 * w) 0.04) (timeOf d w 0.04) 1e-12) ]
  where
    (d, w) = (420, 60)
    hs = [0.6, 1, 1.7, 2.6]
    big = [ trials d w h 0 (500 + i) 4000 | (i, h) <- ixs hs ]
    tn = map tpN big
    rising v = and (zipWith (<) v (drop 1 v))
    f h = idx d (h * w) / timeOf d (h * w) 0.2

-- ==================================================
-- ここから下は「ふるまいの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（製図台：白い紙、黒鉛、朱、うすい水色）
type RGB = (Float, Float, Float)

kami, ink, shu, mizu, aoi, kin, namari, okc, badc, dimc, panelc, linec, shiro :: RGB
kami = (249, 248, 242)                        -- 背景（製図用紙）
ink = (46, 51, 59)                            -- 文字（黒鉛）
shu = (217, 72, 41)
mizu = (160, 212, 225)
aoi = (34, 116, 146)
kin = (198, 150, 58)
namari = (138, 145, 152)
okc = (30, 118, 88)
badc = (182, 28, 46)
dimc = (94, 101, 110)
panelc = (255, 255, 252)
linec = (205, 217, 222)
shiro = (255, 255, 255)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)
  where c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

clampv :: Double -> Double -> Double -> Double   -- はさむ（NaN なら a に戻す）
clampv v a b = if isNaN v || v < a then a else if v > b then b else v

sumOf :: [Double] -> Double                   -- 左から順に足す
sumOf = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

argMax :: [Double] -> Int                     -- 最大の番号（同点なら小さい番号。空なら 0）
argMax xs = case ixs xs of { [] -> 0; (y : ys) -> fst (foldl' (\p q -> if snd q > snd p then q else p) y ys) }

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

d2f :: Double -> Float                        -- 描くときの Float（NaN と ∞ は 0）
d2f v = if isFin v then realToFrac v else 0

f2d :: Float -> Double
f2d = realToFrac

i2f :: Int -> Float
i2f = fromIntegral

i2d :: Int -> Double
i2d = fromIntegral

jsRound :: Double -> Int                      -- 四捨五入（.5 は大きいほうへ。Haskell の round は偶数へ丸めるので使わない）
jsRound v = floorI (v + 0.5)

floorI :: Double -> Int
floorI v = if isFin v then floor v else 0

at' :: [a] -> Int -> a -> a                   -- リストの i 番目（なければ d）
at' xs i d = if i < 0 then d else fromMaybe d (listToMaybe (drop i xs))

ixs :: [a] -> [(Int, a)]                      -- 番号をつける
ixs = zip [0 ..]

fmtN :: Double -> Int -> String               -- 小数 d 桁で書く
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "-" else "") ++ digits
  where
    n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer
    s = show n
    padded = replicate (d + 1 - length s) '0' ++ s
    (ip, fp) = splitAt (length padded - d) padded
    digits = if d > 0 then ip ++ "." ++ fp else ip

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env ps = Translate (negate (envW env) / 2) (envH env / 2) (Scale 1 (-1) (Pictures ps))

nowS :: Env -> Double                         -- 起動してからの時刻 [秒]
nowS = f2d . envTime

-- 押されたキー（文字は小文字にそろえる）
data Btn = Ch Char | ArrL | ArrR | ArrU | ArrD | Spc | NoBtn deriving Eq

keyOf :: Event -> Btn
keyOf ev = case ev of
  EventKey (Char c) Down _ _ -> Ch (if c >= 'A' && c <= 'Z' then toEnum (fromEnum c + 32) else c)
  EventKey (SpecialKey k) Down _ _ -> case k of
    KeyLeft -> ArrL
    KeyRight -> ArrR
    KeyUp -> ArrU
    KeyDown -> ArrD
    KeySpace -> Spc
    _ -> NoBtn
  _ -> NoBtn

digitOf :: Btn -> Int                         -- 数字キー（ちがえば 0）
digitOf b = case b of { Ch c | c >= '1' && c <= '9' -> fromEnum c - 48; _ -> 0 }

clickOf :: Env -> Event -> Maybe (Float, Float)   -- 左ボタンを押した位置（p5.js の mouseX, mouseY）
clickOf env ev = case ev of
  EventKey (MouseButton LeftButton) Down _ p -> Just (mouseXY env p)
  _ -> Nothing

mouseXY :: Env -> (Float, Float) -> (Float, Float)
mouseXY env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

frameDt :: Float -> Double                    -- 1 コマの時間 [秒]（長くても 0.1）
frameDt dt = f2d (min 0.1 dt)

-- 画面の文字は ASCII だけ
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '−' -> "-"
          '∞' -> "inf"
          _ -> if c >= ' ' && c <= '~' then [c] else "?"

-- 文字の幅（gloss の線の文字の、1 文字ごとの幅の表から。空白から ~ まで）
textW :: String -> Float -> Float
textW s size = i2f (sum [ glyphW U.! (fromEnum c - 32) | c <- asciiText s ]) * size / 100

glyphW :: U.Vector Int
glyphW = U.fromList
  [ 104, 26, 51, 79, 76, 96, 101, 13, 47, 47, 59, 97, 26, 100, 26, 82, 77, 66, 77, 77, 80, 77, 73, 77, 77, 74, 26, 26, 81, 97, 81, 73, 74, 80, 83, 84, 85, 78, 78, 89, 89, 21, 59, 79, 71, 97, 88, 88
  , 85, 88, 82, 80, 71, 89, 81, 100, 72, 79, 73, 46, 78, 46, 90, 104, 83, 66, 70, 68, 70, 68, 38, 70, 71, 28, 36, 62, 19, 123, 70, 71, 70, 70, 49, 62, 39, 71, 60, 80, 56, 66, 61, 41, 23, 41, 91 ]

data Align = L | C | R deriving Eq

-- 文字を書く（y は文字の下の線）。大きさは 14 より小さくしない
say :: String -> Float -> Float -> RGB -> Float -> Align -> Picture
say s x y c sz al = sayFit s x y c sz al 1e9

-- 幅が wMax をこえるときは、横に縮めて書く
sayFit :: String -> Float -> Float -> RGB -> Float -> Align -> Float -> Picture
sayFit s x y c sz0 al wMax =
  let sz = max 14 sz0
      w0 = textW s sz
      k = if w0 > wMax then wMax / w0 else 1
      x' = case al of { L -> x; C -> x - w0 * k / 2; R -> x - w0 * k }
  in Translate x' y (Scale k (-1) (A.label 0 0 sz (col c) (asciiText s)))

panelR :: Float -> Float -> Float -> Float -> Float -> Picture
panelR r x y w h = Pictures [Color (col panelc) (Polygon ps), Color (col linec) (poly ps)]
  where ps = roundPts r x y w h

roundPts :: Float -> Float -> Float -> Float -> Float -> [(Float, Float)]
roundPts r0 x y w h = [ (cx + r * cos a, cy + r * sin a)
    | (cx, cy, q) <- [(x + w - r, y + h - r, 0), (x + r, y + h - r, 1), (x + r, y + r, 2), (x + w - r, y + r, 3)], k <- [0 .. 5 :: Int], let a = (q + i2f k / 5) * pi / 2 ]
  where r = max 0 (min r0 (min w h / 2))

dotA :: Float -> RGB -> Float -> Float -> Float -> Picture              -- 直径 d の円
dotA a c x y d = Translate x y (Color (colA a c) (disc (max 0 d / 2)))

lineP :: Float -> RGB -> [(Float, Float)] -> Picture                    -- 折れ線（太さ 1.2 以下は細い線）
lineP = linePA 255

linePA :: Float -> Float -> RGB -> [(Float, Float)] -> Picture
linePA a wt c pts = case pts of
  (_ : _ : _) -> Color (colA a c) (if wt <= 1.2 then Line pts else thickPath wt pts)
  _ -> Blank

seg :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture   -- 透明度 a、太さ wt の線分
seg a wt c x1 y1 x2 y2 = linePA a wt c [(x1, y1), (x2, y2)]

kamiBg :: Env -> Picture                      -- 方眼の入った製図用紙（ふつうの大きさのときは 1 回だけ作って使いまわす）
kamiBg env = if envW env == 1280 && envH env == 800 then bg1280 else paper (envW env) (envH env)

bg1280 :: Picture
bg1280 = paper 1280 800

paper :: Float -> Float -> Picture
paper w h = Pictures [ Color (colA a (120, 190, 208)) (Line ps) | (a, d) <- [(28, 20), (66, 100)], ps <- [ [(x + 0.5, 0), (x + 0.5, h)] | x <- upto d w ] ++ [ [(0, y + 0.5), (w, y + 0.5)] | y <- upto d h ] ]
  where upto d m = takeWhile (<= m) (iterate (+ d) 0)

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ Color (col shu) (Polygon [(0, 20), (12, 20), (12, 46), (0, 46)]), say t 30 41 ink 21 L, sayFit s 30 66 dimc 14 L (envW env - 60) ]

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: back to auto)") (envW env - 234) (envH env - 14) (if on then shu else dimc) 14 R

panelBox :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の、角のまるいパネル
panelBox = panelR 12

rectSF :: Float -> RGB -> RGB -> Float -> Float -> Float -> Float -> Float -> Picture   -- 太さ wt の線 sc で囲み、fc で塗った、角の半径 r の四角
rectSF wt sc fc r x y w h = Pictures [Color (col fc) (Polygon ps), lineP wt sc (ps ++ take 1 ps)]
  where ps = roundPts r x y w h

minOf :: [Double] -> Double                   -- 最小（空なら 0）
minOf = negate . maxOf . map negate

maxOf :: [Double] -> Double                   -- 最大（空なら 0）
maxOf xs = case xs of { [] -> 0; (y : ys) -> foldl' max y ys }

ringAt :: Float -> Float -> RGB -> Float -> Float -> Float -> Picture   -- 透明度 a、太さ wt、直径 d の輪
ringAt a wt c x y d = Translate x y (Color (colA a c) (ring (max 0 d / 2) wt))

boxA :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture     -- 透明度 a、左上が (x, y) の長方形
boxA a c x y w h = Color (colA a c) (rect (x + w / 2) (y + h / 2) w h)

roundA :: Float -> RGB -> Float -> Float -> Float -> Float -> Float -> Picture   -- 透明度 a、角の半径 r
roundA a c r x y w h = Color (colA a c) (Polygon (roundPts r x y w h))

hbar :: Float -> Float -> Float -> Float -> Double -> RGB -> Picture    -- 横の棒（0〜1）
hbar x y w h frac c = Pictures [roundA 255 linec (h / 2) x y w h, roundA 255 c (h / 2) x y (max h (w * d2f (clampv frac 0 1))) h]

dashSeg :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture  -- 点線
dashSeg a wt c x1 y1 x2 y2 =
  let l = sqrt ((x2 - x1) ^ (2 :: Int) + (y2 - y1) ^ (2 :: Int))
      p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)
  in if not (l > 0) then Blank else Pictures [ linePA a wt c [p s, p (min l (s + 5))] | s <- takeWhile (< l) (iterate (+ 10) 0) ]

-- 幅 w で折り返して書く
sayBox :: String -> Float -> Float -> Float -> RGB -> Picture
sayBox s x y w c = Pictures [ say ln x (y + i2f i * 21) c 14 L | (i, ln) <- ixs (concatMap (wrapText w 14) (lines s)) ]

wrapText :: Float -> Float -> String -> [String]   -- 単語の切れ目で折り返す（空白 2 つは大きな切れ目）
wrapText w size s = go "" (words' s)
  where
    words' str = case break (== ' ') str of
      ("", "") -> []
      (wd, rest) -> let (sp, r) = span (== ' ') rest in (wd, sp) : words' r
    go cur [] = [ cur | not (null cur) ]
    go cur ((wd, sp) : ts)
      | null cur || textW (cur ++ wd) size <= w = go (cur ++ wd ++ sp) ts
      | otherwise = cur : go (wd ++ sp) ts

-- ---- 種つきの乱数（mulberry32。同じ種なら毎回同じ列 → 同じ結果をくり返せる）
newtype Rng = Rng Word32

-- 乱数を順に引く計算（p5.js 版で rnd() を呼ぶ順をそのまま書ける）
newtype Rand a = Rand { runRand :: Rng -> (a, Rng) }

instance Functor Rand where
  fmap f (Rand g) = Rand (\s -> case g s of (a, !s') -> (f a, s'))
instance Applicative Rand where
  pure a = Rand (\s -> (a, s))
  Rand f <*> Rand g = Rand (\s -> case f s of (h, !s1) -> case g s1 of (a, !s2) -> (h a, s2))
instance Monad Rand where
  Rand g >>= k = Rand (\s -> case g s of (a, !s1) -> runRand (k a) s1)

rngOf :: Int -> Rng                           -- 種 s の列（0 なら 1）
rngOf s = let w = fromIntegral s :: Word32 in Rng (if w == 0 then 1 else w)

withSeed :: Int -> Rand a -> a                -- 種 s から始めて、結果だけ
withSeed s m = fst (runRand m (rngOf s))

rndOut :: Word32 -> Double                    -- 列の中の位置 a の乱数
rndOut a =
  let t1 = (a `xor` (a `shiftR` 15)) * (a .|. 1)
      t2 = t1 `xor` (t1 + (t1 `xor` (t1 `shiftR` 7)) * (t1 .|. 61))
  in fromIntegral (t2 `xor` (t2 `shiftR` 14)) / 4294967296

rnd :: Rand Double                            -- 0〜1 の一様乱数
rnd = Rand (\(Rng s) -> let { !a = s + 0x6d2b79f5; !v = rndOut a } in (v, Rng a))

randn :: Rand Double                          -- 標準正規分布（ボックス–ミュラー法）
randn = do
  a <- rnd
  b <- rnd
  let !v = sqrt (-2 * log (1 - a)) * cos (2 * pi * b)
  pure v

replicateR :: Int -> Rand a -> Rand [a]       -- n 回くり返して結果を順に集める
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

sdOf :: [Double] -> Double                    -- 標準偏差（n − 1 で割る）
sdOf a = let m = meanOf a in if length a > 1 then sqrt (foldl' (\s v -> s + (v - m) * (v - m)) 0 a / i2d (length a - 1)) else 0

phiCdf :: Double -> Double                    -- 正規分布の下側の確率 Φ(z)（誤差関数の級数と連分数）
phiCdf z = if z < 0 then (1 - e) / 2 else (1 + e) / 2
  where
    x = abs z / sqrt 2
    e | x < 2.5 = 2 / sqrt pi * snd (foldl' (\(!t, !s) n -> let t' = t * (-(x * x)) / n in (t', s + t' / (2 * n + 1))) (x, x) [1 .. 79])
      | otherwise = 1 - exp (-(x * x)) / sqrt pi / (x + foldl' (\f k -> (k / 2) / (x + f)) 0 [60, 59 .. 1])

minJerk :: Double -> Double                   -- なめらかな動き（躍度最小）
minJerk u0 = let u = clampv u0 0 1 in u * u * u * (10 - 15 * u + 6 * u * u)

legend :: Float -> Float -> [(RGB, String)] -> Picture    -- 線の色と名前
legend x y items = Pictures [ Pictures [seg 255 3 c x yy (x + 18) yy, say s (x + 26) (yy + 5) ink 14 L] | (i, (c, s)) <- ixs items, let yy = y + 20 * i2f i ]

cursorIcon :: Float -> Float -> Float -> RGB -> Bool -> Picture    -- 矢印のカーソル。(x, y) = 先。down = 押している
cursorIcon x y s c down = Pictures (
  [ ringAt 255 2.5 shu x y (s * 1.5) | down ]
  ++ [ Color (col c) (Pictures [ Polygon (map pt [i, j, k]) | (i, j, k) <- [((0, 0), (0, 1), n1), ((0, 0), n1, n2), ((0, 0), n2, (0.72, 0.7)), (n1, (0.42, 1.16), (0.58, 1.08)), (n1, (0.58, 1.08), n2)] ])
     , lineP 1.6 shiro (map pt [(0, 0), (0, 1), n1, (0.42, 1.16), (0.58, 1.08), n2, (0.72, 0.7), (0, 0)]) ])
  where { pt (a, b) = (x + a * s, y + b * s); n1 = (0.24, 0.78); n2 = (0.41, 0.71) }

-- ---- グラフの道具：左上 (gx, gy)、幅 gw、高さ gh、x の範囲 gx0〜gx1、y の範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX, gY :: G -> Double -> Float
gX g v = gx g + d2f (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g
gY g v = gy g + gh g - d2f (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture   -- 枠、目盛り、横と縦の名前
plotAxes g xl yl xt yt = Pictures (
  [ panelR 6 (gx g) (gy g) (gw g) (gh g) ]
  ++ [ say (tick v) (gX g v) (gy g + gh g + 18) dimc 14 C | v <- xt ]
  ++ [ say (tick v) (gx g - 5) (gY g v + 5) dimc 14 R | v <- yt ]
  ++ [ say xl (gx g + gw g) (gy g + gh g + 37) ink 14 R, sayFit yl (gx g) (gy g - 9) ink 14 L (gw g + 24) ])
  where tick v = fromMaybe (fmtN v 2) (listToMaybe [ fmtN v d | d <- [0, 1, 2], abs (v * 10 ^ d - i2d (jsRound (v * 10 ^ d))) < 1e-6 ])

drawCurve :: G -> RGB -> Float -> [(Double, Double)] -> Picture
drawCurve = drawCurveA 255

drawCurveA :: Float -> G -> RGB -> Float -> [(Double, Double)] -> Picture
drawCurveA a g c sw ps = linePA a sw c [ (gX g x, gY g y) | (x, y) <- ps, isFin y ]

-- ---- 自己テストの道具
near :: Double -> Double -> Double -> Bool
near a b tol = isFin a && abs (a - b) <= tol

printSelfTest :: [(String, Bool)] -> IO ()    -- 結果を端末に出す（自動テスト中は、失敗した項目とまとめだけ）
printSelfTest rs = do
  hSetEncoding stdout utf8
  quiet <- lookupEnv "ART_TEST"
  mapM_ (\(nm, ok) -> putStrLn ((if ok then "OK    " else "FAIL  ") ++ nm)) (if quiet == Nothing then rs else filter (not . snd) rs)
  putStrLn (selfTestLine rs)

selfTestLine :: [(String, Bool)] -> String
selfTestLine rs = "Self-test " ++ (if all snd rs then "OK " else "NG ") ++ show (length (filter snd rs)) ++ " / " ++ show (length rs)

drawSelfTest :: Env -> Picture
drawSelfTest env = say (selfTestLine selfTest) (envW env - 24) (envH env - 14) (if all snd selfTest then okc else badc) 14 R
