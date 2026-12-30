-- ============================================
-- 00 人と機械の輪 ─ 見る → 決める → 動かす → 機械が返事をする。この輪を何周かして、針をねらいの中に入れる。
-- 1 周の時間 = 4 つの箱の合計。1 周ごとに、ねらいまでの残りが ε 倍になるとすると、周の数は log(2D/W) ÷ log(1/ε) の切り上げ。
-- かかる時間 = 周の数 × 1 周の時間。どの箱を縮めると効くかを、計算してから直す。
-- 箱の秒数も、1 周で近づく割合も、この教材で決めた模型。利用者は合成。
-- 1〜4 箱を選ぶ（クリックでも）　← → 箱の時間　↑↓ ねらいの幅　E 1 周の正確さ　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Data.List (foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

boxes :: [String]
boxes = ["see", "decide", "move", "reply"]

base, epsList :: [Double]
base = [0.12, 0.18, 0.16, 0.08]               -- ★ 4 つの箱の時間 [秒]
epsList = [0.3, 0.15, 0.5]                    -- ★ 1 周のあとに残る割合（E で切りかえ）

dist0, slow :: Double
dist0 = 120                                   -- はじめの針とねらいの差 [度]
slow = 3                                      -- 再生は 3 倍ゆっくり

loops, loopsForm :: Double -> Double -> Double -> Int
loops d w e = length (take 200 (takeWhile (> w / 2 + 1e-12) (iterate (* e) d)))          -- 数えて求める
loopsForm d w e = if d <= w / 2 then 0 else ceiling (log (2 * d / w) / log (1 / e) - 1e-9)   -- 式で求める

total :: [Double] -> Double -> Double -> Double -> Double
total t d w e = i2d (loopsForm d w e) * sumOf t

walk :: Double -> Double -> Double -> [Double]        -- 行きすぎと、もどりすぎをくり返す
walk d w e = take 200 (go d)
  where go a = a : if abs a > w / 2 + 1e-12 then go (-(a * e)) else []

whatIf :: [Double] -> Double -> Double -> Double -> [Double]   -- 1 か所だけ半分にしたら、全体は何秒縮むか（最後は、残る割合 ε を半分に）
whatIf t d w e = [ now - total (modifyAt i (/ 2) t) d w e | i <- [0 .. length t - 1] ] ++ [now - total t d w (e / 2)]
  where now = total t d w e

data World = World { times :: ![Double], wide, clock :: !Double, eps, sel, run :: !Int, auto :: !Bool }

start00 :: World
start00 = World base 10 0 0 0 0 True

epsOf :: World -> Double
epsOf w = at' epsList (eps w) 0.3

-- いま見せている設定：自動デモは、1 か所ずつ半分にして見せる → (4 つの時間, ε, 半分にした箱（なければ −1）)
shown :: World -> ([Double], Double, Int)
shown w
  | not (auto w) = (times w, epsOf w, -1)
  | half >= 0 && half < 4 = (modifyAt half (/ 2) (times w), epsOf w, half)
  | otherwise = (times w, if half == 4 then epsOf w / 2 else epsOf w, half)
  where half = run w `mod` 6 - 1

main :: IO ()
main = runSketch (sketch "112-00 The loop of person and machine" start00)
  { skBack = col kami
  , skStart = \_ -> printSelfTest selfTest >> pure start00
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "interaction_loop" env (scene env w) >> pure w
      k -> pure (onEvent env ev k w) }

step :: Double -> World -> World
step dt w = if c > i2d (length (walk dist0 (wide w) e) - 1) * sumOf t + 0.45 then w { clock = 0, run = run w + 1 } else w { clock = c }
  where { (t, e, _) = shown w; c = clock w + dt / slow }

ringGeo :: Env -> (Float, Float, Float, Float)        -- 左の輪：幅、中心、半径
ringGeo env = (w, 40 + w / 2, 90 + (envH env - 130) / 2, min (w * 0.36) ((envH env - 230) / 2))
  where w = envW env * 0.56

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w
  | Just (mx, my) <- clickOf env ev = if sqrt ((mx - cx) ^ (2 :: Int) + (my - cy) ^ (2 :: Int)) < rr + 80 then hand w { sel = floorI (fmod (f2d (atan2 (my - cy) (mx - cx)) + pi * 2.5) (2 * pi) / (pi / 2)) `mod` 4 } else w
  | otherwise = case k of
      Ch 'a' -> w { auto = not (auto w) }
      Ch 'r' -> start00
      Ch 'e' -> hand w { eps = (eps w + 1) `mod` 3 }
      ArrL -> hand w { times = modifyAt (sel w) (\v -> max 0.02 (toFixed 2 (v - 0.02))) (times w) }
      ArrR -> hand w { times = modifyAt (sel w) (\v -> min 0.3 (toFixed 2 (v + 0.02))) (times w) }
      ArrU -> hand w { wide = min 60 (wide w + 2) }
      ArrD -> hand w { wide = max 2 (wide w - 2) }
      _ | d >= 1 && d <= 4 -> hand w { sel = d - 1 }
      _ -> w
  where
    (_, cx, cy, rr) = ringGeo env
    d = digitOf k
    hand v = v { auto = False, clock = 0 }

fmod :: Double -> Double -> Double
fmod a b = a - b * i2d (floorI (a / b))

colours :: [RGB]
colours = [aoi, kin, shu, namari]

scene :: Env -> World -> Picture
scene env w = view env (
  [ kamiBg env, hudTitle env "The loop of person and machine" "1-4 or click choose a box   LEFT RIGHT its time   UP DOWN target width   E accuracy of a lap   A auto   R restart   S save"
  -- 左：4 つの駅をまわる輪
  , ringAt 255 16 linec cx cy (rr * 2), if not done && ang - a0 > 0.02 then arcL 255 16 mizu cx cy (rr * 2) (rr * 2) a0 ang else Blank ]
  ++ [ station i (cx + rr * d2f (cos a)) (cy + rr * d2f (sin a)) t | (i, t) <- ixs tms, let a = a0 + i2d i * pi / 2 + pi / 4 ]
  ++ [ dotA 255 shu tx ty 20, dotA 255 shiro tx ty 7
  -- まん中：針とねらい
     , dotA 255 panelc cx cy (dr * 2), pieA 255 (if done then (190, 226, 208) else mizu) cx cy (dr * 2) (deg (-(wide w / 2))) (deg (wide w / 2)), ringAt 255 1.6 ink cx cy (dr * 2) ]
  ++ [ hand 0.93 1 (deg q) 255 1.6 ink | q <- [-150, -120 .. 180] ]
  ++ [ hand 0 0.8 (deg p) 110 2 namari | p <- take (k + 1) pts ]
  ++ [ hand 0 0.88 (deg now) 255 5 shu, dotA 255 ink cx cy 16
     , say (if done then "It is in!  " ++ show n ++ " laps" else "lap " ++ show (k + 1) ++ ": " ++ at' boxes st "") cx (cy + dr * 0.55) (if done then okc else ink) 16 C
     , say ("one lap passes 4 boxes (played " ++ fmtN slow 0 ++ " times slower; synthetic user)") cx (envH env - 40) dimc 14 C
     , side w (tms, e0) n (40 + wd + 24) 92 (envW env - wd - 104) (envH env), autoBadge env (auto w), drawSelfTest env ])
  where
    (wd, cx, cy, rr) = ringGeo env
    (tms, e0, half) = shown w
    lap = sumOf tms
    pts = walk dist0 (wide w) e0
    n = length pts - 1
    done = clock w >= i2d n * lap
    k = if done then n else floorI (clock w / lap)
    (st, part) = if done then (0, 0) else inBox 0 (clock w - i2d k * lap) tms
    inBox i u (t : r@(_ : _)) | u >= t = inBox (i + 1) (u - t) r
    inBox i u (t : _) = (i :: Int, clampv (u / t) 0 1)
    inBox i _ [] = (i, 0)
    p0 = at' pts k 0
    p1 = at' pts (k + 1) p0
    now | done || st < 2 = p0
        | st == 2 = p0 + (p1 - p0) * minJerk part
        | otherwise = p1
    a0 = -pi / 2
    ang = a0 + (if done then 0 else i2d st + part) * pi / 2
    (tx, ty) = (cx + rr * d2f (cos ang), cy + rr * d2f (sin ang))
    dr = rr * 0.5
    deg v = (v - 90) * pi / 180
    hand r0 r1 a al wt c = seg al wt c (cx + dr * r0 * d2f (cos a)) (cy + dr * r0 * d2f (sin a)) (cx + dr * r1 * d2f (cos a)) (cy + dr * r1 * d2f (sin a))
    station i x y t = Translate x y (Scale s s (Pictures
      [ rectSF (if mine then 3.5 else if on then 2.6 else 1.4) (if mine then aoi else if i == half then shu else ink) (if on then (253, 226, 216) else panelc) 14 (-70) (-48) 140 96
      , icon i 0 (-14) on, say (show (i + 1) ++ " " ++ at' boxes i "") 0 23 ink 15 C, say (fmtN t 2 ++ " s" ++ (if i == half then " (half)" else "")) 0 41 (if i == half then shu else dimc) 14 C ]))
      where { on = not done && i == st; mine = i == sel w && not (auto w); s = if on then 1.06 else 1 }

icon :: Int -> Float -> Float -> Bool -> Picture      -- 目・頭・手・画面の小さな絵
icon i x y on = Pictures (case i of
  0 -> [ arcL 255 2 c x (y + 7) 42 34 (pi * 1.13) (pi * 1.87), arcL 255 2 c x (y - 7) 42 34 (pi * 0.13) (pi * 0.87), dotA 255 c x y 11 ]
  1 -> [ ringAt 255 2 c x y 28, lineP 2 c [(x - 7, y + 1), (x - 1, y + 7), (x + 8, y - 6)] ]
  2 -> [ cursorIcon (x - 9) (y - 15) 26 c False ]
  _ -> [ frameR 2 c 4 (x - 21) (y - 14) 42 27, seg 255 2 c (x - 8) (y + 17) (x + 8) (y + 17), seg 255 2 c (x - 12) (y - 1) (x - 3) (y - 1), seg 255 2 c (x + 3) (y - 1) (x + 12) (y - 1) ])
  where c = if on then shu else ink

side :: World -> ([Double], Double) -> Int -> Float -> Float -> Float -> Float -> Picture    -- 右：1 周の内訳と、直した時の効き方
side w (tms, _) n x y wd hh = Pictures (
  [ panelBox x y wd h, say (fmtN lap 2 ++ " s a lap x " ++ show n ++ " laps = " ++ fmtN (lap * i2d n) 2 ++ " s") bx q ink 18 L ]
  ++ [ Pictures [boxA 255 c u (q + 16) d 26, if d > 24 then say (show (i + 1)) (u + d / 2) (q + 35) shiro 14 C else Blank]
     | (i, (c, u, d)) <- ixs (zip3 colours (scanl (+) bx ds) ds) ]
  ++ [ say "inside one lap" bx (q + 62) dimc 14 L, sayFit ("Halve just one part: how much time is saved? (now " ++ fmtN allT 2 ++ " s)") bx y2 ink 14 L bw ]
  ++ [ Pictures [ say (if i < 4 then show (i + 1) ++ " " ++ at' boxes i "" else "rest, eps") bx (yy + 16) dimc 14 L, hbar (bx + 100) (yy + 5) (bw - 170) 13 (v / top) (at' colours i ink)
                , say ("-" ++ fmtN v 2) (bx + bw) (yy + 17) (if v == top then shu else ink) 14 R ]
     | (i, v) <- ixs r, let yy = y2 + 12 + i2f i * lh ]
  ++ [ plotAxes g "log2(2D/W): how hard the target is" "time [s]" [1 .. 7] [0, gy1 g / 2, gy1 g], drawCurve g aoi 2.5 stairs
     , dashPath 5 5 1.5 namari [ (gX g v, gY g (v * log 2 * lapT / log (1 / epsOf w))) | v <- [1, 1.25 .. 7] ], dotA 255 shu (gX g (logBase 2 (2 * dist0 / wide w))) (gY g allT) 11 ])
  where
    h = hh - y - 40
    q = y + 30
    bx = x + 20
    bw = wd - 40
    lap = sumOf tms
    lapT = sumOf (times w)
    ds = [ d2f (v / 0.9) * bw | v <- tms ]
    r = whatIf (times w) dist0 (wide w) (epsOf w)
    top = foldl' max 1e-6 r
    allT = total (times w) dist0 (wide w) (epsOf w)
    y2 = q + 92
    lh = min 34 ((h - 330) / 5)
    stairs = [ (v, total (times w) (2 ** v / 2) 1 (epsOf w)) | k <- [0 .. 240 :: Int], let v = 1 + i2d k / 40 ]
    yTop = max 3 (i2d (ceiling (maxOf (map snd stairs)) :: Int))
    gyy = y2 + 5 * lh + 48
    g = G { gx = bx + 30, gy = gyy, gw = bw - 34, gh = y + h - gyy - 44, gx0 = 1, gx1 = 7, gy0 = 0, gy1 = yTop }

-- ---------- やってみよう ----------
-- 1. ねらいの幅 W を半分にすると、時間も 2 倍になる？ 右のグラフの点を見ながら ↑↓ を押そう。
-- 2. 機械の返事を 0.3 秒にすると、全体は何秒のびる？ 1 回の遅れが、周の数だけ効いてくる。
-- 3. E で 1 周の正確さを変えよう。いちばん大きい箱を縮めるのと、どちらが効く？
-- 4. ★ base を、スマートフォンやゲーム機を思いうかべて書きかえよう。

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("周の数：1 周ずつ数えた答えと、対数の式が一致", and [ loops d w e == loopsForm d w e | d <- [3, 10 .. 399], w <- [2, 5, 11, 40], e <- [0.15, 0.3, 0.5] ])
  , ("はじめからねらいの中なら、0 周で終わる", loops 4 10 0.3 == 0 && loopsForm 5 10 0.3 == 0 && length (walk 4 10 0.3) == 1)
  , ("最後の周のあとは中、その前は外", and [ abs (last' p) <= w / 2 + 1e-9 && abs (last' (init' p)) > w / 2 | w <- [2, 10, 24], let p = walk dist0 w 0.3 ])
  , ("箱を半分にした得 = 周の数 × その箱の半分", and (zipWith (\v g -> near g (i2d (loopsForm dist0 10 0.3) * v / 2) 1e-9) base r))
  , ("箱の中では、いちばん長い箱を半分にするのがいちばん得", argMax (take 4 r) == argMax base)
  , ("距離と幅を同じ倍率で変えても、時間は同じ", and [ near (total base (dist0 * k) (10 * k) 0.3) (total base dist0 10 0.3) 1e-9 | k <- [2, 5, 0.5] ])
  , ("ε = 0.5 なら、幅を半分にするごとに、ちょうど 1 周ふえる", and [ loopsForm dist0 (w / 2) 0.5 - loopsForm dist0 w 0.5 == 1 | w <- [3, 7, 20] ])
  , ("ねらいを広くして、時間がのびることはない（広すぎれば 0）", and (zipWith (\a b -> b <= a + 1e-12) ts (drop 1 ts)) && last' ts == 0) ]
  where
    r = whatIf base dist0 10 0.3
    ts = [ total base dist0 (i2d w) 0.3 | w <- [1 .. 240 :: Int] ]
    last' = foldl' (\_ v -> v) 0
    init' p = take (length p - 1) p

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

modifyAt :: Int -> (a -> a) -> [a] -> [a]     -- i 番目だけ変える
modifyAt i f xs = [ if k == i then f x else x | (k, x) <- ixs xs ]

maxOf :: [Double] -> Double                   -- 最大（空なら 0）
maxOf xs = case xs of { [] -> 0; (y : ys) -> foldl' max y ys }

ringAt :: Float -> Float -> RGB -> Float -> Float -> Float -> Picture   -- 透明度 a、太さ wt、直径 d の輪
ringAt a wt c x y d = Translate x y (Color (colA a c) (ring (max 0 d / 2) wt))

boxA :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture     -- 透明度 a、左上が (x, y) の長方形
boxA a c x y w h = Color (colA a c) (rect (x + w / 2) (y + h / 2) w h)

roundA :: Float -> RGB -> Float -> Float -> Float -> Float -> Float -> Picture   -- 透明度 a、角の半径 r
roundA a c r x y w h = Color (colA a c) (Polygon (roundPts r x y w h))

frameR :: Float -> RGB -> Float -> Float -> Float -> Float -> Float -> Picture   -- 太さ wt の、角のまるい枠
frameR wt c r x y w h = lineP wt c (let ps = roundPts r x y w h in ps ++ take 1 ps)

hbar :: Float -> Float -> Float -> Float -> Double -> RGB -> Picture    -- 横の棒（0〜1）
hbar x y w h frac c = Pictures [roundA 255 linec (h / 2) x y w h, roundA 255 c (h / 2) x y (max h (w * d2f (clampv frac 0 1))) h]

arcPts :: Float -> Float -> Float -> Float -> Double -> Double -> [(Float, Float)]   -- だ円の弧の点（角度 a → b、y は下向き）
arcPts x y w h a b = [ (x + w / 2 * d2f (cos t), y + h / 2 * d2f (sin t)) | k <- [0 .. n], let t = a + (b - a) * i2d k / i2d n ]
  where n = max 6 (min 48 (ceiling (abs (b - a) * (4 + sqrt (max 1 (f2d (max w h) / 2))) / 2.2))) :: Int

toFixed :: Int -> Double -> Double            -- 小数 d 桁に丸める
toFixed d v = i2d (jsRound (v * 10 ^ d)) / 10 ^ d

minJerk :: Double -> Double                   -- なめらかな動き（躍度最小）
minJerk u0 = let u = clampv u0 0 1 in u * u * u * (10 - 15 * u + 6 * u * u)

dashPath :: Float -> Float -> Float -> RGB -> [(Float, Float)] -> Picture    -- 点線の折れ線（on だけ描いて off だけあける）
dashPath on off wt c = Pictures . go True on
  where
    go pen left ((x1, y1) : (x2, y2) : r)
      | l <= left = [ s | pen, l > 0, let s = seg 255 wt c x1 y1 x2 y2 ] ++ go pen (left - l) ((x2, y2) : r)
      | otherwise = let { t = left / l; p@(mx, my) = (x1 + (x2 - x1) * t, y1 + (y2 - y1) * t) } in [ seg 255 wt c x1 y1 mx my | pen ] ++ go (not pen) (if pen then off else on) (p : (x2, y2) : r)
      where l = sqrt ((x2 - x1) * (x2 - x1) + (y2 - y1) * (y2 - y1))
    go _ _ _ = []

pieA :: Float -> RGB -> Float -> Float -> Float -> Double -> Double -> Picture      -- おうぎ形（直径 d、角度 a → b、y は下向き）
pieA a c x y d t0 t1 = Color (colA a c) (Pictures (zipWith (\p q -> Polygon [(x, y), p, q]) ps (drop 1 ps)))
  where ps = arcPts x y d d t0 t1

arcL :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Double -> Double -> Picture   -- だ円の弧の線（透明度、太さ、色、中心、横と縦の直径、角度）
arcL a wt c x y w h t0 t1 = linePA a wt c (arcPts x y w h t0 t1)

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
