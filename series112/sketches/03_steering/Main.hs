-- ============================================
-- 03 細い道を通る ─ 線からはみ出さずに、細い道を通りぬける。せまい所ほど、ゆっくりになる。
-- ステアリングの法則（アコットとジャイ 1997）：T = a + b·∫ds/W(s)。その場の速さは W(s) ÷ b。
-- まっすぐ A/W、しぼむ A/(W2 − W1)·ln(W2/W1)、円 2πr/W は式で解ける。くねる道は、細かく区切って足す（中点の足し算、2000 区切り）。
-- 4 と 5 は奥へ入るメニュー：4 は横へまっすぐ、5 はななめに近道してよい三角つき。a と b、手のふるえの大きさは、この教材で決めた模型。
-- 1〜6 道を選ぶ（クリックでも）　← → 長さ　↑↓ 幅　Z 向きを逆に　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Data.List (foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

cutA, slopeB :: Double
cutA = 0.1                                    -- ★ a [秒]
slopeB = 0.09                                 -- ★ b [秒/目もり]

names :: [String]
names = ["straight road", "narrowing road", "ring road", "menu: across", "menu: diagonal", "winding road"]

-- 道：長さ、幅 wAt s、中心線 road s = (x, y, 向き)、式の答え（なければ Nothing）、式の名前
data Road = Road { len :: !Double, wAt :: Double -> Double, road :: Double -> (Double, Double, Double), form :: Maybe Double, eq :: String }

mkRoad :: Int -> Double -> Double -> Road
mkRoad k a w = case k of
  0 -> Road a (const w) (\s -> (s - a / 2, 0, 0)) (Just (a / w)) "A / W"
  1 -> let { w2 = w * 0.2; w1 = w * 1.6 } in Road a (\s -> w1 + (w2 - w1) * s / a) (\s -> (s - a / 2, 0, 0)) (Just (a / (w2 - w1) * log (w2 / w1))) "A / (W2 - W1) x ln(W2 / W1)"
  2 -> let r = a / (2 * pi) in Road a (const w) (\s -> let t = s / r - pi / 2 in (r * cos t, r * sin t, t + pi / 2)) (Just (a / w)) "2 pi r / W (same as straight)"
  3 -> Road (mw + 3 * mh) (\s -> if s < mw then mh else mw) (\s -> if s < mw then (s - mw, 0, 0) else (18, s - mw, pi / 2)) (Just (mw / mh + 3 * mh / mw)) "across / height + down / width"
  4 -> Road mw (\s -> mh + (sub - mh) * s / mw) (\s -> (s - mw, s / mw * 2 * mh, atan2 (2 * mh) mw)) (Just (mw / (sub - mh) * log (sub / mh))) "across / (H2 - H1) x ln(H2 / H1)"
  _ -> Road a (\s -> w * (0.65 + 0.4 * cos (6 * pi * s / a))) (wave a) Nothing "added up in small steps"     -- ★ くねる道の幅
  where { mw = a * 0.36; mh = w * 0.6; sub = 5 * mh }

wavePts :: U.Vector (Double, Double)          -- 波の形の中心線の点（401 個）と、そこまでの長さ
wavePts = U.generate 401 (\i -> let u = i2d i / 400 in ((u - 0.5) * 100, 6 * sin (u * 4 * pi)))

waveLen :: U.Vector Double
waveLen = U.scanl' (+) 0 (U.zipWith (\(x1, y1) (x2, y2) -> sqrt ((x2 - x1) * (x2 - x1) + (y2 - y1) * (y2 - y1))) wavePts (U.drop 1 wavePts))

wave :: Double -> Double -> (Double, Double, Double)      -- 長さがちょうど a になるように縮め、s から場所を引く
wave a s = (k * (px + f * (qx - px)), k * (py + f * (qy - py)), atan2 (qy - py) (qx - px))
  where
    k = a / U.last waveLen
    g = clampv (s / k) 0 (U.last waveLen)
    i = findIn waveLen g
    f = (g - waveLen U.! i) / (waveLen U.! (i + 1) - waveLen U.! i)
    ((px, py), (qx, qy)) = (wavePts U.! i, wavePts U.! (i + 1))

findIn :: U.Vector Double -> Double -> Int    -- 小さい順の表 t で、t[i] ≤ g となる最後の i（二分探索。最後の点の 1 つ前まで）
findIn t g = go 0 (U.length t - 1)
  where go a b | b - a > 1 = let m = (a + b) `div` 2 in if t U.! m <= g then go m b else go a m
               | otherwise = a

steer :: (Double -> Double) -> Double -> Double -> Int -> Double   -- ∫ds/W（中点の足し算）
steer w s0 s1 n = foldl' (\a i -> a + h / w (s0 + (i2d i + 0.5) * h)) 0 [0 .. n - 1]
  where h = (s1 - s0) / i2d n

flipRoad :: Road -> Road
flipRoad r = r { wAt = \s -> wAt r (len r - s), road = \s -> let (x, y, a) = road r (len r - s) in (x, y, a + pi) }

data Info = Info { way :: Road, tab :: U.Vector Double, tot, tim :: !Double }     -- 道、積分の表（400 区切り）、∫ds/W、時間

info :: Road -> Info
info r = Info r (U.scanl' (+) 0 (U.generate 400 (\i -> h / wAt r ((i2d i + 0.5) * h)))) v (cutA + slopeB * v)
  where { h = len r / 400; v = steer (wAt r) 0 (len r) 2000 }

whereAt :: Info -> Double -> Double           -- 時刻 t にいる所 s（積分の表を逆に引く）
whereAt q t = len (way q) * (i2d a + clampv ((g - tab q U.! a) / (tab q U.! (a + 1) - tab q U.! a)) 0 1) / i2d (U.length (tab q) - 1)
  where { g = clampv ((t - cutA) / slopeB) 0 (tot q); a = findIn (tab q) g }

shake :: Double -> Double                     -- 手のゆれ（幅に対する割合。±0.4 まで）
shake s = 0.2 * sin (s * 0.093) + 0.13 * sin (s * 0.041 + 2) + 0.07 * sin (s * 0.23 + 1)

data World = World { long, wide, clock :: !Double, back :: !Bool, sel :: !Int, infos :: V.Vector Info, auto :: !Bool }

start03 :: World
start03 = renew (World 600 60 0 False 0 V.empty True)

renew :: World -> World
renew w = w { clock = 0, infos = V.generate 6 (\k -> info ((if back w then flipRoad else id) (mkRoad k (long w) (wide w)))) }

main :: IO ()
main = runSketch (sketch "112-03 Through a narrow road" start03)
  { skBack = col kami
  , skStart = \_ -> printSelfTest selfTest >> pure start03
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "steering" env (scene env w) >> pure w
      k -> pure (onEvent env ev k w) }

step :: Double -> World -> World
step dt w0
  | clock w > tim (infos w V.! sel w) + 1.1 = w { clock = 0, sel = if auto w then (sel w + 1) `mod` 6 else sel w }
  | otherwise = w
  where w = w0 { clock = clock w0 + dt }

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w
  | Just (mx, my) <- clickOf env ev = let i = floorI (f2d ((my - 136) / ((envH env - 134 - 190) / 6))) in if mx > 40 + envW env * 0.62 + 24 && i >= 0 && i < 6 then hand w { sel = i, clock = 0 } else w
  | otherwise = case k of
      Ch 'a' -> w { auto = not (auto w) }
      Ch 'r' -> start03
      Ch 'z' -> hand (renew w { back = not (back w) })
      ArrL -> hand (renew w { long = max 300 (long w - 60) })
      ArrR -> hand (renew w { long = min 720 (long w + 60) })
      ArrU -> hand (renew w { wide = min 84 (wide w + 6) })
      ArrD -> hand (renew w { wide = max 24 (wide w - 6) })
      _ | d >= 1 && d <= 6 -> hand w { sel = d - 1, clock = 0 }
      _ -> w
  where { hand v = v { auto = False }; d = digitOf k }

scene :: Env -> World -> Picture
scene env w = view env
  [ kamiBg env, hudTitle env "Through a narrow road" "1-6 or click choose a road   LEFT RIGHT length   UP DOWN width   Z go backwards   A auto   R restart   S save"
  , panelBox x y wd sh, say (show (sel w + 1) ++ " " ++ at' names (sel w) "" ++ (if back w then " (backwards)" else "")) (x + 18) (y + 30) ink 18 L
  , say ("integral ds/W = " ++ fmtN (tot q) 2 ++ "   time " ++ fmtN (tim q) 2 ++ " s") (x + wd - 18) (y + 30) shu 16 R
  , Translate (x + wd / 2 + (if box then 60 * k else 0)) (y + sh * 0.54 - (if box then 70 * k else 0)) (let z = k * (if box then 1.4 else if sel w == 2 then 1.35 else 1) in Scale z z (roadScene w z q s))
  -- 下：道にそった幅と速さ
  , plotAxes g "length along the road, s" "width W(s)   (speed is W(s) / b, so it has the same shape)" [0, i2d (jsRound (len r / 2)), i2d (jsRound (len r))] [0, i2d (jsRound top)]
  , if s > 0 then under (mixCol panelc mizu 0.47) (gY g 0) [ (gX g u, gY g v) | (u, v) <- takeWhile ((<= s) . fst) ws ++ [(s, wAt r s)] ] else Blank
  , drawCurve g aoi 2.5 ws, seg 255 2 shu (gX g s) (gy g) (gX g s) (gy g + gh g)
  , side w (x + wd + 24) y (envW env - wd - 104) h, autoBadge env (auto w), drawSelfTest env ]
  where
    (x, y, wd, h) = (40, 92, envW env * 0.62, envH env - 134)
    sh = h * 0.64
    q = infos w V.! sel w
    r = way q
    s = whereAt q (clock w)
    box = sel w == 3 || sel w == 4
    k = min 1 (min ((wd - 70) / 740) ((sh - 90) / 330))
    ws = [ (u, wAt r u) | i <- [0 .. 200 :: Int], let u = len r * i2d i / 200 ]
    top = maxOf (map snd ws)
    g = G { gx = x + 50, gy = y + sh + 40, gw = wd - 70, gh = h - sh - 78, gx0 = 0, gx1 = len r, gy0 = 0, gy1 = top * 1.15 }

roadScene :: World -> Float -> Info -> Double -> Picture      -- 道と、通ったあと
roadScene w z q s = Pictures (
  (if box then [menuPic w z] else
     [ Color (col (214, 236, 242)) (Pictures (zipWith3 (\(a, b) (c, d) _ -> Polygon [a, c, d, b]) ends (drop 1 ends) [1 :: Int ..])), lineP 3 aoi (map fst ends), lineP 3 aoi (map snd ends) ])
  ++ [ seg 255 3.5 (mixCol shu kin (clampv (wAt r u / 100) 0 1)) x1 y1 x2 y2 | ((x1, y1), (u, (x2, y2))) <- zip (map snd trail) (drop 1 trail) ]
  ++ [ cursorIcon ex ey 24 ink (s >= len r - 1e-6) | (_, (ex, ey)) : _ <- [drop (length trail - 1) trail] ])
  where
    r = way q
    box = sel w == 3 || sel w == 4
    shift u o = let (px, py, a) = road r u in (d2f (px - o * sin a), d2f (py + o * cos a))
    ends = [ (shift u (wAt r u / 2), shift u (-(wAt r u / 2))) | i <- [0 .. 160 :: Int], let u = len r * i2d i / 160 ]
    trail = [ (u, shift u (shake u * min (wAt r u) (if box then 34 else 200) * (if box then 0.6 else 1))) | u <- takeWhile (< s) (iterate (+ 4) 0) ++ [s] ]

menuPic :: World -> Float -> Picture          -- 奥へ入るメニュー（道の中心が、枠の中を通る）。z = 絵の倍率（文字は、もとの大きさにもどす）
menuPic w z = Pictures (
  [ Pictures [rectSF 1 linec (if i == 2 then (253, 226, 216) else panelc) 0 (-mw - 24) ((i2f i - 2.5) * mh) (mw + 24) mh, name s (-mw - 12) ((i2f i - 2) * mh)] | (i, s) <- ixs ["new", "open", "write out", "print"] ]
  ++ [ Pictures [rectSF 1 linec (if i == (if sel w == 3 then 3 else 2) then (214, 236, 242) else panelc) 0 0 ((i2f i - 0.5) * mh) mw mh, name s (mw * 0.35) (i2f i * mh)] | (i, s) <- ixs ["text only", "picture", "sound", "movie", "all"] ]
  ++ [ Pictures [polyA 110 mizu tri, lineP 1.5 aoi (tri ++ take 1 tri)] | sel w == 4 ])
  where { name s x y = Translate x y (Scale (1 / z) (1 / z) (say s 0 5 ink 14 L)); mw = d2f (long w * 0.36); mh = d2f (wide w * 0.6); tri = [(-mw, -mh / 2), (0, -mh / 2), (0, 4.5 * mh), (-mw, mh / 2)] }

side :: World -> Float -> Float -> Float -> Float -> Picture
side w x y wd h = Pictures (
  [ panelBox x y wd h, say "time of the six roads [s]" bx (y + 28) ink 16 L ]
  ++ [ Pictures [ if on then roundA 255 (253, 236, 228) 8 (bx - 8) (yy - 2) (bw + 16) (lh - 4) else Blank, say (show (i + 1) ++ " " ++ nm) bx (yy + 16) (if on then shu else ink) 15 L, say (fmtN (tim q) 2) (bx + bw) (yy + 16) ink 15 R
                , hbar bx (yy + 24) bw 10 (tim q / top) (if on then shu else aoi), sayFit (eq (way q) ++ " = " ++ fmtN (tot q) 2) bx (yy + 52) dimc 14 L bw ]
     | (i, (nm, q)) <- ixs (zip names qs), let { yy = y + 44 + i2f i * lh; on = i == sel w } ]
  ++ [ sayBox "What counts is not the length but length / width. Going backwards (Z) only changes the order of the sum: same time. A menu that lets you cut the corner spares you the narrow part." bx (y + h - 118) bw dimc ])
  where { bx = x + 18; bw = wd - 36; lh = (h - 190) / 6; qs = V.toList (infos w); top = maxOf (map tim qs) }

-- ---------- やってみよう ----------
-- 1. まっすぐな道と円の道は、長さと幅が同じなら同じ時間。本当の手でも、同じと言えるかな？
-- 2. しぼむ道を Z で逆向きに通ると、時間は変わる？ 速さのグラフは？
-- 3. 4 と 5 のメニューをくらべよう。↑↓ で行を低くすると、差はどうなる？
-- 4. ★ mkRoad のくねる道の幅を、好きな式に書きかえよう（0 にはしないこと）。

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("まっすぐ・しぼむ・円・メニュー 2 つ：式の答えと、細かく足した答えが一致", and [ maybe True (\f -> near (v / f) 1 1e-4) (form r) | (k, a, r) <- rs, let v = if k == 3 then steer (wAt r) 0 (a * 0.36) 1000 + steer (wAt r) (a * 0.36) (len r) 1000 else steer (wAt r) 0 (len r) 4000 ])
  , ("どの道も、逆向きに通っても ∫ds/W は同じ", and [ near (steer (wAt (flipRoad r)) 0 (len r) 4000 / steer (wAt r) 0 (len r) 4000) 1 1e-9 | (_, _, r) <- rs ])
  , ("しぼむ道の式は、2 つの幅が近づくと A/W になる", near (lin 600 60 60.001) 10 1e-3 && near (lin 600 60 60) 10 1e-12)
  , ("しぼむ道は、平均の幅のまっすぐな道より、時間がかかる", steer (wAt narrow) 0 600 4000 > 1.2 * steer (const ((96 + 12) / 2)) 0 600 100)
  , ("道を 2 つに切っても、合計は同じ", near (steer (wAt r5) 0 200 4000 + steer (wAt r5) 200 600 4000) (steer (wAt r5) 0 600 4000) 1e-5)
  , ("長さも幅も 2 倍なら、同じ ∫ds/W", near (steer (wAt (mkRoad 1 1200 120)) 0 1200 2000) (steer (wAt narrow) 0 600 2000) 1e-9)
  , ("メニューは、ななめをゆるすほうが小さい", and [ a < 0.6 * b | w <- [24, 60, 84], (Just a, Just b) <- [(form (mkRoad 4 600 w), form (mkRoad 3 600 w))] ])
  , ("カーソルは T 秒で終わりに着き、その場の速さは W ÷ b", near (whereAt q (tim q)) 600 0.5 && and [ near (speed t / (wAt narrow (whereAt q t) / slopeB)) 1 0.03 | t <- [0.4, 0.7, 1] ]) ]
  where
    rs = [ (k, a, mkRoad k a w) | k <- [0 .. 5], (a, w) <- [(600, 60), (300, 24), (720, 84)] ]
    lin a p q' = if abs (p - q') < 1e-9 then a / p else a / (q' - p) * log (q' / p) :: Double
    narrow = mkRoad 1 600 60
    r5 = mkRoad 5 600 60
    q = info narrow
    speed t = (whereAt q (t + 0.005) - whereAt q (t - 0.005)) / 0.01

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

maxOf :: [Double] -> Double                   -- 最大（空なら 0）
maxOf xs = case xs of { [] -> 0; (y : ys) -> foldl' max y ys }

mixCol :: RGB -> RGB -> Double -> RGB         -- 2 つの色のあいだ（t は 0〜1）
mixCol (a, b, c) (d, e, f) t = (m a d, m b e, m c f)
  where m p q = p + (q - p) * d2f (clampv t 0 1)

ringAt :: Float -> Float -> RGB -> Float -> Float -> Float -> Picture   -- 透明度 a、太さ wt、直径 d の輪
ringAt a wt c x y d = Translate x y (Color (colA a c) (ring (max 0 d / 2) wt))

roundA :: Float -> RGB -> Float -> Float -> Float -> Float -> Float -> Picture   -- 透明度 a、角の半径 r
roundA a c r x y w h = Color (colA a c) (Polygon (roundPts r x y w h))

hbar :: Float -> Float -> Float -> Float -> Double -> RGB -> Picture    -- 横の棒（0〜1）
hbar x y w h frac c = Pictures [roundA 255 linec (h / 2) x y w h, roundA 255 c (h / 2) x y (max h (w * d2f (clampv frac 0 1))) h]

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

polyA :: Float -> RGB -> [(Float, Float)] -> Picture                     -- 塗った多角形（へこみのない形）
polyA a c ps = Color (colA a c) (Polygon ps)

under :: RGB -> Float -> [(Float, Float)] -> Picture                     -- 曲線 ps（左から右）より下、y = yb までを塗る
under c yb ps = Color (col c) (Pictures (zipWith (\(x1, y1) (x2, y2) -> Polygon [(x1, y1), (x2 + 0.5, y2), (x2 + 0.5, yb), (x1, yb)]) ps (drop 1 ps)))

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
