-- ============================================
-- 14 初めだけ良い ─ 新しい画面は、めずらしいので、はじめはよく使われる（目新しさ）。使いにくい所に慣れると、だんだん使われる画面もある（慣れ）。
-- 短い試験だけで決めると、順位を読みちがえることがある。どこからどこまでの日を平均するか（はかる窓）で、答えが逆になる合成データで確かめる。
-- 1 日の使う回数 = 落ち着いた値 + はじめの山（や谷）× exp(−日数 ÷ τ)。山の高さも τ も、この教材で決めた模型。
-- ← → 窓の長さ　↑↓ はじめの何日を捨てるか　Z 目新しさと慣れをなくす　N 別の人たち　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl')
import Data.Maybe (fromMaybe, isNothing, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

days, crew :: Int                             -- 8 週間、画面ごとに 40 人
days = 56
crew = 40

data Model = Model { base, amp, calm :: !Double }   -- 落ち着いた値、はじめの差、おさまる日数

caseA, caseB :: Model                         -- ★ 新しい画面 A と、落ち着いた画面 B
caseA = Model 10 7 8
caseB = Model 12.5 (-4) 11

settled :: Bool -> Model -> Model
settled on q = if on then q else q { amp = 0 }

-- ---- 模型と合成データ
level :: Model -> Double -> Double            -- t 日目の本当の平均
level q t = base q + amp q * exp (-t / calm q)

use :: Model -> Int -> Int -> [Double]        -- n 人の平均の記録（人ごとの差 1.5 回 + 日ごとのゆれ 2.5 回）
use q s n = [ level q (i2d d + 0.5) + U.sum (U.generate n (\i -> 1.5 * z U.! (i * w) + 2.5 * z U.! (i * w + 1 + d))) / i2d n | d <- [0 .. days - 1] ]
  where { w = days + 1; z = withSeed s (randnVec (n * w)) }

windowMean :: Model -> Double -> Double -> Double   -- a 日〜b 日の平均（積分の答え）
windowMean q a b = base q + amp q * calm q * (exp (-a / calm q) - exp (-b / calm q)) / (b - a)

cross :: Model -> Model -> Maybe Double       -- 2 本の線が入れかわる日（2 分法）
cross p q = if f 0 * f 400 >= 0 then Nothing else Just (go (60 :: Int) 0 400)
  where
    f t = level p t - level q t
    go k a b | k == 0 = (a + b) / 2
             | f m * f a > 0 = go (k - 1) m b
             | otherwise = go (k - 1) a m
      where m = (a + b) / 2

flipDay :: Model -> Model -> Int              -- 初日からの平均で、A が上に見える最後の日
flipDay p q = go 1 where go l = if l < 400 && windowMean p 0 (i2d l + 1) > windowMean q 0 (i2d l + 1) then go (l + 1) else l

settle :: [Double] -> Model                   -- 記録 → 落ち着いた値・はじめの山・τ（τ を 2〜40 日で動かし、残りは最小 2 乗）
settle y = snd (foldl' (\b c -> if fst c < fst b then c else b) (1 / 0, Model 0 0 1) (map try' [2, 2.5 .. 40]))
  where
    my = meanOf y
    try' t = let { x = [ exp (-(i2d d + 0.5) / t) | (d, _) <- ixs y ]; mx = meanOf x; a = sumOf (zipWith (\u v -> (u - mx) * (v - my)) x y) / sumOf [ (u - mx) * (u - mx) | u <- x ]; b = my - a * mx }
             in (sumOf (zipWith (\u v -> (v - b - a * u) ^ (2 :: Int)) x y), Model b a t)

data World = World { long, skip', seed :: !Int, novel :: !Bool, clock, slide, day, wind :: !Double, dat :: ![[Double]], fits :: ![Model], auto :: !Bool }

start14 :: World
start14 = again (World 7 0 1 True 0 7 0 0 [] [] True)

again :: World -> World
again w = w { dat = ys, fits = map settle ys, day = 0 }
  where ys = [ use (settled (novel w) q) (1400 + 2 * seed w + k) crew | (k, q) <- [(0, caseA), (1, caseB)] ]

main :: IO ()
main = runSketch (sketch "116-14 Good only at first" start14)
  { skBack = col kami
  , skStart = \_ -> printSelfTest selfTest >> pure start14
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "novelty-effect" env (scene env w) >> pure w
      k -> pure (onEvent k w) }

step :: Double -> World -> World
step dt w0 = w1 { slide = slide w1 + (i2d (long w1) - slide w1) * ease dt 0.2, day = min (i2d days) (day w1 + dt * 26), wind = wind w1 + dt }
  where
    w1 | auto w0 = let { c = clock w0 + dt; (l, s) = at' [(7, 0), (14, 0), (28, 0), (56, 0), (14, 28), (14, 42)] (floorI (c / 3) `mod` 6) (7, 0) } in w0 { clock = c, long = l, skip' = s }
       | otherwise = w0

onEvent :: Btn -> World -> World
onEvent k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start14
  Ch 'z' -> again m { novel = not (novel w) }
  Ch 'n' -> again m { seed = seed w + 1 }
  ArrR -> stretch 1 (long w)
  ArrL -> stretch (-1) (long w - 1)
  ArrU -> drop' 7
  ArrD -> drop' (-7)
  _ -> w
  where
    m = w { auto = False }
    stretch d l = m { long = clampI (long w + d * (if l >= 14 then 7 else 1)) 1 (days - skip' w) }
    drop' d = let s = clampI (skip' w + d) 0 42 in m { skip' = s, long = min (long w) (days - s) }

scene :: Env -> World -> Picture
scene env w = view env (
  [ noteBg env
  , hudTitle env "Good only at first" "LEFT RIGHT length of the window   UP DOWN skip the first days   Z no novelty, no learning   N other people   A auto   R restart   S save"
  , sheet 32 y wd h "Uses per day over 8 weeks (height of one plant = mean of 40 people)"
  , roundA 150 paleb 4 (dx a) (y + 38) (min (d2f (slide w) * cw) (ww - i2f a * cw)) (h - 74), seg 255 2.5 aoi (dx a) (y + 38) (dx a) (y + h - 36), seg 255 2.5 aoi (dx b) (y + 38) (dx b) (y + h - 36)
  , say ("window: day " ++ show (a + 1) ++ " to " ++ show b) (max (x0 + 90) (min (x0 + ww - 90) ((dx a + dx b) / 2))) (y + 56) aoi 14 C ]
  ++ [ say "skipped" ((dx 0 + dx a) / 2) (y + 56) dimc 14 C | a > 0 ]
  ++ concat [ garden k yb c q r nm | (k, (yb, c, q, r, nm)) <- ixs (zip5' [y + h * 0.5, y + h - 48] [kara, yuka] [ta, tb] (dat w) ["A: new screen", "B: familiar screen"]) ]
  ++ [ say (if d > 0 then "week " ++ show (d `div` 7) else "start") (dx d) (y + h - 20) dimc 14 C | d <- [0, 7 .. days] ]
  -- ---- 下左：窓の平均
  ++ [ sheet 32 yy w1 hh "If we look only at this window" ]
  ++ concat [ [say n 50 e c 18 L, hbar 74 (e - 13) (w1 - 156) 15 (v / 16) c, say (fmtN v 1) (32 + w1 - 16) e ink 15 R] | (k, (n, c, v)) <- ixs [("A", kara, ma), ("B", yuka, mb)], let e = yy + 58 + i2f k * 32 ]
  ++ [ say (if abs (ma - mb) < 0.3 then "they look about the same" else "\"" ++ (if ma > mb then "A" else "B") ++ " is used more\"") 50 (yy + 124) (if right then okc else aka) 18 L
  , sayBox (if right then "Same ranking as after settling down." else "The opposite of the ranking after settling down.") 50 (yy + 150) (w1 - 40) dimc
  -- ---- 下中：窓の長さと、差
  , sheet mx yy mw hh ("If the window gets longer (first " ++ show a ++ " days skipped)"), plotAxes g "length of the window (days)" "A - B (uses)" [7, 14, 28, 42, 56] [-4, 0, 4, 8]
  , boxA 40 kara (gx g) (gy g) (gw g) (gY g 0 - gy g), boxA 45 yuka (gx g) (gY g 0) (gw g) (gy g + gh g - gY g 0)
  , drawCurve g ink 2 [ (l, windowMean ta s0 (s0 + l) - windowMean tb s0 (s0 + l)) | l <- map i2d ls ], drawCurve g aka 2.5 (zip (map i2d ls) (zipWith (-) (running da) (running db)))
  , dotA 255 aka (gX g (i2d (b - a))) (gY g (ma - mb)) 13, say "A on top" (gx g + gw g - 8) (gy g + 18) kara 14 R, say "B on top" (gx g + gw g - 8) (gy g + gh g - 8) yuka 14 R
  -- ---- 下右：式を当てはめる
  , sheet sx yy sw hh "Where it settles, by a fitted curve" ]
  ++ [ sayFit (n ++ ": settles at " ++ fmtN (base f) 1 ++ (if abs (amp f) > 1 then "   at first " ++ (if amp f > 0 then "+" else "") ++ fmtN (amp f) 1 else "")) (sx + 16) (yy + 56 + i2f k * 26) c 15 L (sw - 28) | (k, (n, c, f)) <- ixs (zip3 ["A", "B"] [kara, yuka] (fits w)) ]
  ++ [ sayFit ("planted values: A " ++ fmtN (base ta) 1 ++ "   B " ++ fmtN (base tb) 1) (sx + 16) (yy + 110) dimc 14 L (sw - 28)
  , sayBox (maybe "Without the first hill or dip, every window gives the same ranking (apart from noise)." (\c -> "The true lines cross around day " ++ fmtN c 0 ++ ". But averaged from day 1, A looks better until day " ++ show (flipDay ta tb) ++ ".") (cross ta tb)) (sx + 16) (yy + 136) (sw - 30) ink
  , note env "All synthetic. Real trials also mix in start day, weekday and season. Decide the number of days before you begin"
  , autoBadge env (auto w), drawSelfTest env ])
  where
    a = skip' w
    b = min days (a + long w)
    (ta, tb) = (settled (novel w) caseA, settled (novel w) caseB)
    (da, db) = (at' (dat w) 0 [], at' (dat w) 1 [])
    inWin = meanOf . take (b - a) . drop a
    (ma, mb) = (inWin da, inWin db)
    right = (ma > mb) == (base ta > base tb)
    y = 86
    hAll = envH env - y - 34
    h = hAll * 0.62
    wd = envW env - 62
    x0 = 84
    ww = wd - 80
    cw = ww / i2f days
    dx d = x0 + i2f d * cw
    top = h * 0.36
    tall v = top * d2f (clampv v 0 18 / 18)
    zip5' (p : ps) (q : qs) (r : rs) (s : ss) (t : ts) = (p, q, r, s, t) : zip5' ps qs rs ss ts
    zip5' _ _ _ _ _ = []
    garden k yb c q r nm =
      roundA 255 (226, 212, 184) 3 (x0 - 6) yb (ww + 12) 9 : concat [ plant d v | (d, v) <- take (floorI (day w)) (ixs r) ]
      ++ [ linePA 120 1.5 ink [ (dx d + cw / 2, yb - tall (level q (i2d d + 0.5))) | d <- [0 .. days - 1] ], say nm (x0 + ww) (yb - top + 20) c 16 R ]
      where
        plant d v =
          let { inn = d >= a && d < b; x = dx d + cw / 2; z = tall v; cc = if inn then c else mixCol c panelc 0.6; sw' = d2f (sin (wind w * 1.2 + i2d d * 0.5)) * 1.6 }
          in seg 255 2.5 cc x yb (x + sw') (yb - z)
             : [ ell 255 (mixCol cc panelc (0.12 * i2d q')) (x + sw' * i2f q' * 0.3 + (if odd q' then 4 else -4)) (yb - z * i2f q' / 3.6) 8 5 | q' <- [1 .. 3 :: Int] ]
             ++ [ dotA 255 (if k == 1 then mixCol cc (255, 255, 255) 0.25 else mixCol cc aka (if inn then 0.35 else 0.1)) (x + sw') (yb - z) 9 ]
    yy = y + h + 16
    hh = hAll - h - 16
    w1 = wd * 0.3
    mx = 32 + w1 + 16
    mw = wd * 0.37
    g = G (mx + 50) (yy + 58) (mw - 72) (hh - 106) 1 (i2d days) (-5) 11
    ls = [1 .. days - a]
    s0 = i2d a
    running r = zipWith (/) (drop 1 (scanl (+) 0 (drop a r))) (map i2d ls)
    sx = mx + mw + 16
    sw = envW env - sx - 30

-- ---------- やってみよう ----------
-- 1. 窓を 7 日にして、答えを決めてから、だんだん長くしよう。何日で順位が変わる？
-- 2. ↑ で、はじめの 2 週間を捨てると、1 週間の窓でも正しくなる？
-- 3. Z で目新しさをなくすと、赤い線はどうなる？
-- 4. 自分が「はじめだけ使ったもの」と「だんだん好きになったもの」を 1 つずつ話そう。

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("窓の平均の式は、細かく足した答えと同じ", and [ near (windowMean q a b) (num q a b) 1e-4 | (a, b) <- [(0, 7), (0, 56), (14, 28)], q <- [caseA, caseB] ])
  , ("線は 1 度だけ入れかわり、その前は A、あとは B が上", c > 5 && c < 40 && level caseA (c - 1) > level caseB (c - 1) && level caseA (c + 1) < level caseB (c + 1))
  , ("はじめの 1 週間なら A、最後の 2 週間なら B が上（順位が逆）。初日からの平均が逆転するのは、線が入れかわるより後", d 0 7 > 2 && d 42 56 < -1.5 && i2d (flipDay caseA caseB) > c + 5)
  , ("40 人の合成データでも、200 回のほとんどで同じ逆転が起きる", hit 0 7 1 > 190 && hit 42 56 (-1) > 190)
  , ("式を当てはめると、落ち着く値・はじめの山・τ がもどる（30 回の平均）", near (meanOf (map base fs)) 10 0.4 && near (meanOf (map amp fs)) 7 0.6 && near (meanOf (map calm fs)) 8 1.2)
  , ("目新しさと慣れを 0 にすると、どの窓でも差は同じで、入れかわらない", and [ near (windowMean za a b - windowMean zb a b) (-2.5) 1e-9 | (a, b) <- [(0, 1), (0, 7), (20, 50)] ] && isNothing (cross za zb))
  , ("窓を長くすると、A − B はだんだん小さくなる", and [ d 0 (i + 1) < d 0 i | i <- [1 .. 55] ]) ]
  where
    num q a b = meanOf [ level q (a + (b - a) * (i2d i + 0.5) / 4000) | i <- [0 .. 3999 :: Int] ]
    c = fromMaybe 0 (cross caseA caseB)
    d a b = windowMean caseA a b - windowMean caseB a b
    trials = [ (use caseA (5000 + 2 * s) crew, use caseB (5001 + 2 * s) crew) | s <- [0 .. 199] ]
    hit a b sg = length [ () | (u, v) <- trials, let m = meanOf . take (b - a) . drop a, sg * (m u - m v) > 0 ]
    fs = [ settle (use caseA (7000 + s) crew) | s <- [0 .. 29] ]
    (za, zb) = (settled False caseA, settled False caseB)

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（実験ノート：クリーム色の紙、青いインク、赤えんぴつ、ユーカリの葉）
type RGB = (Float, Float, Float)

kami, panelc, ink, dimc, aoi, aka, yuka, kara, sumi, linec, paleb, paleg, paler, okc, badc :: RGB
kami = (247, 240, 221)                        -- ノートの紙
panelc = (255, 253, 246)                      -- はった紙
ink = (30, 44, 92)                            -- 文字（青インク）
dimc = (98, 96, 112)                          -- 小さい文字（えんぴつ）
aoi = (48, 88, 168)
aka = (206, 66, 62)
yuka = (94, 146, 124)                         -- ユーカリの葉
kara = (200, 146, 58)
sumi = (128, 106, 160)
linec = (219, 212, 194)
paleb = (203, 217, 236)
paleg = (207, 224, 212)
paler = (246, 214, 206)
okc = (28, 112, 82)
badc = (186, 30, 40)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)
  where c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

mixCol :: RGB -> RGB -> Double -> RGB         -- 2 つの色のあいだ（t は 0〜1）
mixCol (a, b, c) (d, e, f) t = (m a d, m b e, m c f)
  where m p q = p + (q - p) * d2f (clampv t 0 1)

clampv :: Double -> Double -> Double -> Double   -- はさむ（NaN なら a に戻す）
clampv v a b = if isNaN v || v < a then a else if v > b then b else v

clampI :: Int -> Int -> Int -> Int
clampI v a b = max a (min b v)

sumOf :: [Double] -> Double                   -- 左から順に足す
sumOf = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

maxOf :: [Double] -> Double                   -- 最大（空なら 0）
maxOf xs = case xs of { [] -> 0; (y : ys) -> foldl' max y ys }

minOf :: [Double] -> Double                   -- 最小（空なら 0）
minOf = negate . maxOf . map negate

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

modifyAt :: Int -> (a -> a) -> [a] -> [a]     -- i 番目だけ変える
modifyAt i f xs = [ if k == i then f x else x | (k, x) <- ixs xs ]

range' :: Double -> Double -> Double -> [Double]  -- a から b まで h ずつ（端もふくむ）
range' a b h = [ a + h * i2d i | i <- [0 .. floorI ((b - a) / h + 1e-6)] ]

ease :: Double -> Double -> Double            -- 時定数 tc 秒で目標へ近づくときの、dt 秒ぶんの割合
ease dt tc = 1 - exp (-dt / tc)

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

joinWith :: String -> [String] -> String
joinWith sep xs = case xs of
  [] -> ""
  (x : rest) -> x ++ concatMap (sep ++) rest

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

box, panelBox :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の、角のまるいパネル
box x y w h = panelR 6 x y w h
panelBox x y w h = panelR 14 x y w h

panelR :: Float -> Float -> Float -> Float -> Float -> Picture
panelR r x y w h = Pictures [Color (col panelc) (Polygon ps), Color (col linec) (poly ps)]
  where ps = roundPts r x y w h

roundPts :: Float -> Float -> Float -> Float -> Float -> [(Float, Float)]
roundPts r0 x y w h = [ (cx + r * cos a, cy + r * sin a)
    | (cx, cy, q) <- [(x + w - r, y + h - r, 0), (x + r, y + h - r, 1), (x + r, y + r, 2), (x + w - r, y + r, 3)], k <- [0 .. 5 :: Int], let a = (q + i2f k / 5) * pi / 2 ]
  where r = max 0 (min r0 (min w h / 2))

roundA :: Float -> RGB -> Float -> Float -> Float -> Float -> Float -> Picture   -- 透明度 a、角の半径 r
roundA a c r x y w h = Color (colA a c) (Polygon (roundPts r x y w h))

frameR :: Float -> RGB -> Float -> Float -> Float -> Float -> Float -> Picture   -- 太さ wt の、角のまるい枠
frameR wt c r x y w h = lineP wt c (let ps = roundPts r x y w h in ps ++ take 1 ps)

boxA :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture     -- 透明度 a、左上が (x, y) の長方形
boxA a c x y w h = Color (colA a c) (rect (x + w / 2) (y + h / 2) w h)

dotA :: Float -> RGB -> Float -> Float -> Float -> Picture              -- 直径 d の円
dotA a c x y d = Translate x y (Color (colA a c) (disc (max 0 d / 2)))

ringAt :: Float -> Float -> RGB -> Float -> Float -> Float -> Picture   -- 透明度 a、太さ wt、直径 d の輪
ringAt a wt c x y d = Translate x y (Color (colA a c) (ring (max 0 d / 2) wt))

lineP :: Float -> RGB -> [(Float, Float)] -> Picture                    -- 折れ線（太さ 1.2 以下は細い線）
lineP = linePA 255

linePA :: Float -> Float -> RGB -> [(Float, Float)] -> Picture
linePA a wt c pts = case pts of
  (_ : _ : _) -> Color (colA a c) (if wt <= 1.2 then Line pts else thickPath wt pts)
  _ -> Blank

seg :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture   -- 透明度 a、太さ wt の線分
seg a wt c x1 y1 x2 y2 = linePA a wt c [(x1, y1), (x2, y2)]

dashSeg :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture  -- 点線
dashSeg a wt c x1 y1 x2 y2 =
  let l = sqrt ((x2 - x1) ^ (2 :: Int) + (y2 - y1) ^ (2 :: Int))
      p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)
  in if not (l > 0) then Blank else Pictures [ linePA a wt c [p s, p (min l (s + 5))] | s <- takeWhile (< l) (iterate (+ 10) 0) ]

fanA :: Float -> RGB -> (Float, Float) -> [(Float, Float)] -> Picture   -- 中心 p から見た形を、三角形に分けて塗る（へこんだ形でもよい）
fanA a c p qs = Color (colA a c) (Pictures (zipWith (\u v -> Polygon [p, u, v]) qs (drop 1 qs)))

hbar :: Float -> Float -> Float -> Float -> Double -> RGB -> Picture    -- 横の棒（0〜1）
hbar x y w h frac c = Pictures [roundA 255 linec (h / 2) x y w h, roundA 255 c (h / 2) x y (max h (w * d2f (clampv frac 0 1))) h]

argMin :: [Double] -> Int                     -- 最小の番号（同点なら小さい番号）
argMin = argMax . map negate

fmod :: Double -> Double -> Double            -- 割った余り（正の数どうし）
fmod a b = a - b * i2d (floorI (a / b))

smooth01 :: Double -> Double                  -- なめらかに 0 → 1
smooth01 u0 = let u = clampv u0 0 1 in u * u * (3 - 2 * u)

-- 実験ノートのページ：方眼と、赤い線と、とじ穴（ふつうの大きさのときは 1 回だけ作って使いまわす）
noteBg :: Env -> Picture
noteBg env = if envW env == 1280 && envH env == 800 then note1280 else noteOf (envW env) (envH env)

note1280 :: Picture
note1280 = noteOf 1280 800

noteOf :: Float -> Float -> Picture
noteOf w h = Pictures (
  boxA 255 kami 0 0 w h
  : [ Color (colA 33 (88, 128, 190)) (Line [(x, 0), (x, h)]) | x <- takeWhile (< w) (iterate (+ 24) 32.5) ]
  ++ [ Color (colA 33 (88, 128, 190)) (Line [(0, y), (w, y)]) | y <- takeWhile (< h) (iterate (+ 24) 8.5) ]
  ++ [ Color (colA 90 aka) (Line [(20.5, 0), (20.5, h)]) ]
  ++ [ dotA 56 (70, 60, 50) 10 (h * (i2f k + 0.5) / 6) 10 | k <- [0 .. 5] ])

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ say t 30 36 ink 20 L, seg 255 2.5 aka 30 45 (30 + textW t 20) 44, sayFit s 30 66 dimc 14 L (envW env - 60) ]

note :: Env -> String -> Picture              -- 左下の 1 行
note env s = sayFit s 32 (envH env - 12) dimc 14 L (envW env - 430)

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 206) (envH env - 14) (if on then yuka else dimc) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> Picture     -- ノートにはった 1 枚の紙（最後は見出し）
sheet x y w h ttl = sheetW x y w h ttl (w - 28)

sheetW :: Float -> Float -> Float -> Float -> String -> Float -> Picture     -- 見出しの幅も決める
sheetW x y w h ttl tw = Pictures
  [ roundA 34 (70, 60, 40) 5 (x + 3) (y + 4) w h, panelR 5 x y w h, boxA 90 yuka (x + w - 70) (y - 6) 46 13
  , if null ttl then Blank else sayFit ttl (x + 16) (y + 26) ink 15 L tw ]

type Box = (Float, Float, Float, Float)       -- 左・上・幅・高さ

inBox :: (Float, Float) -> Box -> Bool        -- 点が四角の中か
inBox (mx, my) (x, y, w, h) = mx >= x && my >= y && mx < x + w && my < y + h

mouseP :: Env -> (Float, Float)               -- いまのマウスの位置（p5.js の mouseX, mouseY）
mouseP env = mouseXY env (envMouse env)

motionOf, releaseOf :: Event -> Bool          -- マウスが動いた、左ボタンを離した
motionOf ev = case ev of { EventMotion _ -> True; _ -> False }
releaseOf ev = case ev of { EventKey (MouseButton LeftButton) Up _ _ -> True; _ -> False }

legend :: Float -> Float -> [(RGB, String)] -> Picture     -- 線の色と名前
legend x y its = Pictures [ Pictures [seg 255 3 c x yy (x + 18) yy, say s (x + 26) (yy + 5) ink 14 L] | (i, (c, s)) <- ixs its, let yy = y + 20 * i2f i ]

turnOf :: Double -> Double -> Double -> Maybe Int   -- 自動デモの番：per 秒ごとの切りかわりを、いまの dt 秒でまたいだら、次の番号
turnOf per clock dt = let r = floorI ((clock + dt) / per) in if r /= floorI (clock / per) then Just r else Nothing

r1, r2 :: Double -> Double                    -- 小数 1 桁、2 桁に丸める
r1 v = i2d (jsRound (v * 10)) / 10
r2 v = i2d (jsRound (v * 100)) / 100

pc :: Double -> Int -> String                 -- 割合をパーセントで
pc v d = fmtN (100 * v) d ++ " %"

sgn :: Double -> Int -> String                -- ＋の符号つきの数
sgn v d = (if v >= 0 then "+" else "") ++ fmtN v d

-- 直線にそって色の変わる、へこみのない形：p0 で tone 0、p1 で tone 1（n 本の帯に切って塗る）
gradPoly :: Int -> (Float, Float) -> (Float, Float) -> (Double -> Color) -> [(Float, Float)] -> Picture
gradPoly n (ax, ay) (bx, by) tone ps = Pictures [ Color (tone (clampv (f2d (tMin + (i2f k + 0.5) * dt)) 0 1)) (Polygon q) | k <- [0 .. n - 1], let q = band (tMin + i2f k * dt) (tMin + i2f (k + 1) * dt + over), length q > 2 ]
  where
    (dx, dy) = (bx - ax, by - ay)
    l2 = max 1e-6 (dx * dx + dy * dy)
    tOf (x, y) = ((x - ax) * dx + (y - ay) * dy) / l2
    ts = map tOf ps
    tMin = foldl' min 1e9 ts
    dt = (foldl' max (-1e9) ts - tMin) / i2f n
    over = 0.6 / sqrt l2                      -- つぎ目が見えないように、少し重ねる
    band t0 t1 = cutBy (\p -> t1 - tOf p) (cutBy (\p -> tOf p - t0) ps)

cutBy :: ((Float, Float) -> Float) -> [(Float, Float)] -> [(Float, Float)]    -- へこみのない形のうち、f ≥ 0 の側だけを残す
cutBy f ps
  | all (\(_, v) -> v >= 0) qs = ps
  | otherwise = concat (zipWith edge qs (drop 1 qs ++ take 1 qs))
  where
    qs = [ (p, f p) | p <- ps ]
    edge (p@(x1, y1), a) ((x2, y2), b)
      | a >= 0 = if b >= 0 then [p] else [p, mid]
      | b >= 0 = [mid]
      | otherwise = []
      where t = a / (a - b)
            mid = (x1 + (x2 - x1) * t, y1 + (y2 - y1) * t)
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

rndInt :: Int -> Rand Int                     -- 0〜n−1 の整数
rndInt n = fmap (\u -> min (n - 1) (floorI (u * i2d n))) rnd

randn :: Rand Double                          -- 標準正規分布（ボックス–ミュラー法）
randn = do
  a <- rnd
  b <- rnd
  let !v = sqrt (-2 * log (1 - a)) * cos (2 * pi * b)
  pure v

rndVec, randnVec :: Int -> Rand (U.Vector Double)  -- rnd、randn を n 回くり返したのと同じ（位置が決まった数だけ進むので、まとめて作れる）
rndVec n = Rand (\(Rng s) -> let !v = U.generate n (\i -> rndOut (s + (fromIntegral i + 1) * 0x6d2b79f5)) in (v, Rng (s + fromIntegral n * 0x6d2b79f5)))
randnVec n = Rand (\(Rng s) ->
  let one i = let k = 2 * fromIntegral i
              in sqrt (-2 * log (1 - rndOut (s + (k + 1) * 0x6d2b79f5))) * cos (2 * pi * rndOut (s + (k + 2) * 0x6d2b79f5))
      !v = U.generate n one
  in (v, Rng (s + 2 * fromIntegral n * 0x6d2b79f5)))

replicateR :: Int -> Rand a -> Rand [a]       -- n 回くり返して結果を順に集める
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

rndRange :: Double -> Double -> Rand Double   -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd
-- ---- 形の道具（だ円・弧・曲線・ぼけた光）
ell :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture      -- 塗っただ円（透明度、色、中心、横と縦の直径）
ell a c x y w h = if w > 0.01 && h > 0.01 then Color (colA a c) (Translate x y (Scale 1 (h / w) (disc (w / 2)))) else Blank

arcPts :: Float -> Float -> Float -> Float -> Double -> Double -> [(Float, Float)]   -- だ円の弧の点（角度 a → b、y は下向き）
arcPts x y w h a b = [ (x + w / 2 * d2f (cos t), y + h / 2 * d2f (sin t)) | k <- [0 .. n], let t = a + (b - a) * i2d k / i2d n ]
  where n = max 6 (min 48 (ceiling (abs (b - a) * (4 + sqrt (max 1 (f2d (max w h) / 2))) / 2.2))) :: Int

ellL :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture         -- だ円の線（透明度、太さ、色）
ellL a wt c x y w h = linePA a wt c (arcPts x y w h 0 (2 * pi))

bez :: Int -> (Float, Float) -> (Float, Float) -> (Float, Float) -> (Float, Float) -> [(Float, Float)]   -- 3 次のベジエ曲線の点（n + 1 個）
bez n (x0, y0) (x1, y1) (x2, y2) (x3, y3) = [ (f x0 x1 x2 x3, f y0 y1 y2 y3) | k <- [0 .. n], let { u = i2f k / i2f n; v = 1 - u; f p q r s = v * v * v * p + 3 * v * v * u * q + 3 * v * u * u * r + u * u * u * s } ]

polyA :: Float -> RGB -> [(Float, Float)] -> Picture                     -- 塗った多角形（へこみのない形）
polyA a c ps = Color (colA a c) (Polygon ps)

capSeg :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture       -- 端のまるい太い線
capSeg a wt c x1 y1 x2 y2 = Pictures [ seg a wt c x1 y1 x2 y2, dotA a c x1 y1 wt, dotA a c x2 y2 wt ]

turnAt :: Float -> Float -> Double -> [Picture] -> Picture               -- (x, y) へ動かして、角度 th だけ回す（p5.js の translate と rotate）
turnAt x y th ps = Translate x y (Rotate (d2f (negate th * 180 / pi)) (Pictures ps))

softDot :: Float -> Float -> Float -> RGB -> Double -> Picture           -- ふちのぼけた光（中心の強さ a 0〜1、半径 r）
softDot x y r c a = if r < 0.5 || not (a > 0.003) then Blank else Translate x y (Pictures [ Color (withA (d2f al) (col c)) (disc (r * i2f (n - k) / i2f n)) | k <- [0 .. n - 1], let { t j = min 0.98 a * (i2d j + 0.5) / i2d n; before = if k == 0 then 0 else t (k - 1); al = (t k - before) / (1 - before) } ])
  where n = max 8 (min 22 (floor (r / 7))) :: Int

gradBox :: Float -> Float -> Float -> Float -> RGB -> RGB -> Picture     -- 上から下へ色の変わる四角
gradBox x y w h a b = Pictures [ Color (col (mixCol a b ((i2d k + 0.5) / i2d n))) (Polygon [(x, t), (x + w, t), (x + w, t + dh + e), (x, t + dh + e)]) | k <- [0 .. n - 1], let { t = y + dh * i2f k; e = if k == n - 1 then 0 else 0.6 } ]
  where n = max 4 (min 28 (floor (h / 9))) :: Int
        dh = h / i2f n

under :: RGB -> Float -> [(Float, Float)] -> Picture                     -- 曲線 ps（左から右）より下、y = yb までを塗る
under c yb ps = Color (col c) (Pictures (zipWith (\(x1, y1) (x2, y2) -> Polygon [(x1, y1), (x2 + 0.5, y2), (x2 + 0.5, yb), (x1, yb)]) ps (drop 1 ps)))
-- ---- グラフの道具：左上 (gx, gy)、幅 gw、高さ gh、x の範囲 gx0〜gx1、y の範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX, gY :: G -> Double -> Float
gX g v = gx g + d2f (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g
gY g v = gy g + gh g - d2f (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture   -- 枠、目盛り、横と縦の名前
plotAxes g xl yl xt yt = Pictures (
  [ box (gx g) (gy g) (gw g) (gh g) ]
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
drawSelfTest env = say (selfTestLine selfTest) (envW env - 22) (envH env - 14) (if all snd selfTest then okc else badc) 14 R
