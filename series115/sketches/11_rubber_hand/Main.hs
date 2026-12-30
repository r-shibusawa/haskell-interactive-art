-- ============================================
-- 11 自分の体と感じる範囲 ─ 自分の手は台の下。見えているのは、となりに置いた作りものの手（ここでは木の手ぶくろ）。
-- 2 つの手を同じときにやさしくなでると、見えている手が「自分の手」のように感じられることがある、という実験をもとにした模型。
-- 脳が「見えた手と感じた手は、同じ 1 つの手（原因が 1 つ）か、別々か」を、位置と時間のずれから見積もる、と考える（ベイズの因果推論）。
-- 1 つの手だと思うほど、自分の手の位置も、見えている手のほうへ引きよせられて感じられる。数字は、この教材で決めた模型。感じ方は人でちがう。
-- ← → 2 つの手のはなれ方　↑↓ なでる時間のずれ　E 位置の感覚のばらつき　クリック 図の点をえらぶ　A 自動　R はじめから　S 画像を保存（SVG）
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

svE, s0H, prior0, stOne, stTwo :: Double
svE = 1                                       -- ★ 目で見た位置のばらつき [cm]
s0H = 14                                      -- ★ 手がありそうな範囲の広さ [cm]
prior0 = 0.5                                  -- ★ はじめに「1 つの手」と思う割合
stOne = 0.12                                  -- ★ 1 つの原因なら時間のずれはこのくらい [秒]
stTwo = 0.7                                   -- ★ 別々ならこのくらい広い

spans :: [Double]
spans = [2, 4, 7]                             -- ★ 体で感じる位置のばらつき [cm]（3 通り）

gauss :: Double -> Double -> Double
gauss x s = exp ((-0.5 * x * x) / (s * s)) / (s * sqrt (2 * pi))

one, apart :: Double -> Double -> Double -> Double -> Double -> Double
one xv xp sv sp s0 = exp ((-0.5 * ((xv - xp) * (xv - xp) * c + xv * xv * b + xp * xp * a)) / d) / (2 * pi * sqrt d)       -- 1 つの手から 2 つの信号が来た、という見込み
  where a = sv * sv
        b = sp * sp
        c = s0 * s0
        d = a * b + a * c + b * c
apart xv xp sv sp s0 = gauss xv (hyp sv s0) * gauss xp (hyp sp s0)                                                        -- 別々の手から来た、という見込み

sameP :: Double -> Double -> Double -> Double -> Double      -- 「1 つの手」だと思う割合（はじめの思いこみ p）。2 つの手は、まん中（0）から左右に同じだけはなれている
sameP p gap lag sp = a / (a + b)
  where xv = gap / 2
        xp = -gap / 2
        a = p * one xv xp svE sp s0H * gauss lag stOne
        b = (1 - p) * apart xv xp svE sp s0H * gauss lag stTwo

same :: Double -> Double -> Double -> Double
same = sameP prior0

feel :: Double -> Double -> Double -> Double  -- 自分の手がどこにあると感じるか（2 つの見方の答えを、割合で混ぜる）
feel gap lag sp = c * fuse + (1 - c) * solo
  where xv = gap / 2
        xp = -gap / 2
        wv = 1 / (svE * svE)
        wp = 1 / (sp * sp)
        w0 = 1 / (s0H * s0H)
        fuse = (xv * wv + xp * wp) / (wv + wp + w0)
        solo = (xp * wp) / (wp + w0)
        c = same gap lag sp

data World = World { gap, lag :: !Double, spI :: !Int, tm, clock :: !Double, auto :: !Bool }

start11 :: World
start11 = World 10 0 1 0 0 True

main :: IO ()
main = runSketch (sketch "115-11 What feels like my own body" start11)
  { skBack = col night
  , skStart = \_ -> printSelfTest selfTest >> pure start11
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = onEvent }

step :: Double -> World -> World
step dt w0
  | not (auto w) = w
  | t < 6 = w { clock = t, gap = 10, lag = 0 }
  | otherwise = w { clock = t, gap = g0 + (g1 - g0) * u, lag = l0 + (l1 - l0) * u }
  where
    w = w0 { tm = tm w0 + dt }
    t = clock w0 + dt
    c = floorI (t / 6) `mod` 4
    u = smooth01 (fmod t 6 / 1.5)
    spot k = at' [(10, 0), (10, 0.5), (24, 0), (5, 0.1)] (k `mod` 4) (10, 0)
    (g0, l0) = spot (c + 3)
    (g1, l1) = spot c

mapBox :: Env -> (Float, Float, Float, Float) -- 地図の場所
mapBox env = let rx = 40 + envW env * 0.56 + 66 in (rx, 122, envW env - rx - 40, envH env * 0.38)

onEvent :: Env -> Event -> World -> IO World
onEvent env ev w = case ev of
  EventMotion p | envDown env -> pure (choose (mouseXY env p))
  _ -> case clickOf env ev of
    Just p -> pure (choose p)
    Nothing -> case keyOf ev of
      Ch 's' -> saveSvg "rubber_hand" env (scene env w) >> pure w
      Ch 'a' -> pure w { auto = not (auto w) }
      Ch 'r' -> pure start11
      ArrL -> pure m { gap = max 0 (i2d (jsRound (gap w)) - 1) }
      ArrR -> pure m { gap = min 30 (i2d (jsRound (gap w)) + 1) }
      ArrU -> pure m { lag = min 0.6 (i2d (jsRound (lag w * 20 + 1)) / 20) }
      ArrD -> pure m { lag = max 0 (i2d (jsRound (lag w * 20 - 1)) / 20) }
      Ch 'e' -> pure m { spI = (spI w + 1) `mod` 3 }
      _ -> pure w
  where
    m = w { auto = False }
    (rx, ry, rw, rh) = mapBox env
    choose (mx, my) = if mx > rx && mx < rx + rw && my > ry && my < ry + rh then m { gap = f2d ((mx - rx) / rw) * 30, lag = (1 - f2d ((my - ry) / rh)) * 0.6 } else w

scene :: Env -> World -> Picture
scene env wd = view env (
  [ houseBg env, hudTitle env "What feels like my own body" "LEFT RIGHT distance of the hands   UP DOWN delay of the strokes   E body sense   click a point of the map   A auto   R restart   S save"
  -- ---- 左：上から見た台
  , clipBox x y w h 16 (
      [ gradBox x y w h (150, 104, 84) (104, 70, 76) ] ++ [ seg 70 1.5 (60, 44, 60) x q (x + w) q | i <- [1 .. 9], let q = y + h * i / 10 ]
      -- ついたての下にかくれた、自分の手
      ++ [ roundA 90 night 14 (xp - w * 0.13) (y + h * 0.13) (w * 0.26) (h * 0.62), handIcon xp hy 112 0 (204, 160, 138) 0.1, roundA 120 dusk 14 (xp - w * 0.13) (y + h * 0.13) (w * 0.26) (h * 0.62)
         , sayFit "under the cover: own hand" xp (y + h * 0.13 + 24) ink 14 C (w * 0.25) ] ++ brush xp 0 terra
      ++ [ handIcon xv hy 112 0 (206, 176, 122) 0.1 ] ++ [ seg 150 1.5 (130, 96, 62) (xv + i * 13) (hy - 14) (xv + i * 13) (hy + 34) | i <- [-2 .. 2] ]
      ++ [ say "the wooden hand you see" xv (hy + 80) ink 14 C ] ++ brush xv (lag wd) glass
      ++ [ seg 255 2 linec (x + 20) py (x + w - 20) py ] ++ bell (-gap wd / 2) sp terra ++ bell (gap wd / 2) svE glass
      ++ [ arrowTo xp (py + 20) (toX at0) (py + 20) okc 3, dotA 255 okc (toX at0) py 15
         , say "position the body feels (width = spread)" (x + 20) (py + 46) terra 14 L, say "position the eyes see" (x + 410) (py + 46) glass 14 L
         , dotA 255 okc (x + 25) (py + 65) 11, sayFit ("where the own hand seems to be: " ++ fmtN (abs (at0 + gap wd / 2)) 1 ++ " cm toward the hand you see") (x + 38) (py + 70) okc 14 L (w - 60)
         , sayFit ("distance " ++ fmtN (gap wd) 0 ++ " cm    delay of the strokes " ++ fmtN (abs (lag wd)) 2 ++ " s") (x + 20) (y + h - 46) ink 15 L (w - 40)
         , say "\"it is one hand\" (model)" (x + 20) (y + h - 20) dimc 14 L, hbar (x + 236) (y + h - 32) (w - 330) 14 c dusk, say (fmtN (c * 100) 0 ++ " %") (x + w - 20) (y + h - 19) ink 17 R ])
  , frameP x y w h
  -- ---- 右：地図
  , plotAxes g "distance of the two hands [cm]" "delay of the strokes [s]   colour = one hand?" [0, 10, 20, 30] [0, 0.2, 0.4, 0.6] ]
  ++ [ boxA 255 (if v > 0.5 then mixCol dusk glass ((v - 0.5) * 2) else mixCol (60, 50, 80) dusk (v * 2)) (rx + i2f i * cw) (ry + rh - i2f (j + 1) * ch) (cw + 0.6) (ch + 0.6)
     | i <- [0 .. 29 :: Int], j <- [0 .. 23 :: Int], let v = same (i2d i + 0.5) ((i2d j + 0.5) / 24 * 0.6) sp ]
  ++ [ marker (gX g (gap wd)) (gY g (abs (lag wd))) 16, plotAxes g2 "distance of the two hands [cm]" "share \"one hand\" (at this delay)" [0, 10, 20, 30] [0, 0.5, 1] ]
  ++ [ drawCurve g2 (cl i) (if i == spI wd then 4 else 1.5) [ (d, same d (lag wd) s) | d <- takeWhile (<= 30) (iterate (+ 0.5) 0) ] | (i, s) <- ixs spans ]
  ++ [ dotA 255 ink (gX g2 (gap wd)) (gY g2 c) 12, say "body spread:" rx (envH env - 66) dimc 14 L ]
  ++ concat [ [seg 255 (if i == spI wd then 4 else 2) (cl i) (rx + 146 + i2f i * 74) (envH env - 71) (rx + 162 + i2f i * 74) (envH env - 71), say (fmtN s 0 ++ " cm") (rx + 168 + i2f i * 74) (envH env - 66) (cl i) 14 L] | (i, s) <- ixs spans ]
  ++ [ sayFit "the wider the spread, the farther a hand can feel like yours" rx (envH env - 42) dimc 14 L rw, autoBadge env (auto wd), drawSelfTest env ])
  where
    sp = at' spans (spI wd) 4
    c = same (gap wd) (lag wd) sp
    at0 = feel (gap wd) (lag wd) sp
    (x, y, w, h) = (40, 88, envW env * 0.56, envH env - 138)
    toX v = x + w * 0.5 + d2f v * w / 52
    hy = y + h * 0.42
    xp = toX (-gap wd / 2)
    xv = toX (gap wd / 2)
    py = y + h * 0.69
    brush bx ph c0 = let by = hy - 6 + 30 * d2f (sin (2 * pi * 0.6 * (tm wd - ph))) in [ capSeg 255 7 c0 (bx + 10) (by - 6) (bx + 52) (by - 74), capSeg 255 11 (255, 244, 220) bx (by + 6) (bx + 9) (by - 6) ]
    bell m s c0 = let ps = [ (max (x + 4) (min (x + w - 4) (toX v)), py - 90 * d2f (exp ((-0.5 * (v - m) * (v - m)) / (s * s)) / s ** 0.45)) | i <- [-40 .. 40 :: Int], let v = m + i2d i / 40 * 4 * s ]
                  in [ polyA 110 c0 [(x1, y1), (x2, y2), (x2, py), (x1, py)] | ((x1, y1), (x2, y2)) <- zip ps (drop 1 ps) ]
    (rx, ry, rw, rh) = mapBox env
    g = G rx ry rw rh 0 30 0 0.6
    (cw, ch) = (rw / 30, rh / 24)
    g2 = G rx (ry + rh + 76) rw (envH env - ry - rh - 76 - 134) 0 30 0 1
    cl i = at' [skyb, dusk, terra] i dusk

-- ---------- やってみよう ----------
-- 1. 時間のずれを 0 のまま、手をはなしていこう。どこで「1 つの手」が半分を切る？
-- 2. はなれ方 10 cm で、↑ でなでる時間をずらそう。2 本の筆の動きを見くらべて
-- 3. E で体の感覚のばらつきを変えよう。暗い所や、長く手を動かしていないときは、どれに近いだろう
-- 4. ★ prior0 を 0.05 にしよう。「まさか自分の手ではない」と強く思っていると、どうなる？
-- 5. 仮想の世界で「自分の体」に感じてもらうには、手の動きの遅れを何秒より短くしたい？（この模型で）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("「1 つの手」の割合は、いつも 0 と 1 のあいだ", all3 (\s -> and [ (v > 0 && v < 1) || (v >= 0 && (d > 30 || l > 0.6)) | d <- ds, l <- ls, let v = same d l s ]) && same 0 0 4 > 0.8)
  , ("位置がはなれるほど、割合は下がる（まん中から左右に同じだけはなすとき）", all3 (\s -> and [ same b 0 s < same a 0 s | (a, b) <- zip ds (drop 1 ds) ]))
  , ("時間がずれるほど下がり、右と左、早いと遅いは同じ", all3 (\s -> and [ same 8 b s < same 8 a s | (a, b) <- zip ls (drop 1 ls) ] && near (same 8 0.2 s) (same 8 (-0.2) s) 1e-12 && near (same 8 0.2 s) (same (-8) 0.2 s) 1e-12))
  , ("見込みの式は、「手のありそうな場所」を細かく足し合わせた数値積分と合う", near (lik / one 3 (-2) svE 4 s0H) 1 1e-6 && near ((la * lb) / apart 3 (-2) svE 4 s0H) 1 1e-6)
  , ("感じる位置は、自分の手と見えている手のあいだ。1 つだと思うほど見えている手に近い", all3 (\s -> and [ v > -d / 2 && v < d / 2 | d <- [4, 10, 20], let v = feel d 0 s ]) && feel 10 0 4 > feel 10 0.5 4 + 1)
  , ("はじめの思いこみが 0 なら割合は 0、1 なら 1", sameP 0 5 0 4 == 0 && sameP 1 5 0 4 == 1)
  , ("体の感覚のばらつきが大きいほど、遠く（15 cm）の手も 1 つと思いやすい", same 15 0 7 > same 15 0 4 && same 15 0 4 > same 15 0 2) ]
  where
    all3 f = all f spans
    ds = [ i2d i | i <- [0 .. 60 :: Int] ]
    ls = takeWhile (<= 1) (iterate (+ 0.05) 0)
    (lik, la, lb) = foldl' (\(!p, !q, !r) s -> let e = gauss s s0H * 0.02 in (p + gauss (3 - s) svE * gauss (-2 - s) 4 * e, q + gauss (3 - s) svE * e, r + gauss (-2 - s) 4 * e)) (0, 0, 0) (whileLt (-120) 120 0.02)

-- ==================================================
-- ここから下は「空間の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（夕方の温室：苔、素焼きの鉢、すみれ色の夕やみ、あたたかいガラスの光）
type RGB = (Float, Float, Float)

night, panelc, linec, ink, dimc, moss, terra, dusk, glass, skyb, okc, badc, skin :: RGB
night = (38, 32, 52)                          -- 背景
panelc = (54, 46, 70)                         -- 板
linec = (92, 80, 110)                         -- 線
ink = (250, 240, 220)                         -- 文字
dimc = (198, 186, 204)                        -- 小さい文字
moss = (150, 180, 96)
terra = (226, 124, 84)
dusk = (164, 142, 214)
glass = (250, 206, 128)
skyb = (126, 178, 200)
okc = (158, 208, 128)
badc = (255, 130, 108)
skin = (232, 186, 156)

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
  in if not (l > 0) then Blank else Pictures [ linePA a wt c [p s, p (min l (s + 6))] | s <- takeWhile (< l) (iterate (+ 12) 0) ]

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

-- すみれ色の夕やみと、温室の骨組み（ふつうの大きさのときは 1 回だけ作って使いまわす）
houseBg :: Env -> Picture
houseBg env = if envW env == 1280 && envH env == 800 then bg1280 else duskBg (envW env) (envH env)

bg1280 :: Picture
bg1280 = duskBg 1280 800

duskBg :: Float -> Float -> Picture
duskBg w h = Pictures (gradPoly 90 (0, 0) (w, h) (col . tone) [(0, 0), (w, 0), (w, h), (0, h)] : [ seg 13 2 glass x h (x + h * 0.6) 0 | x <- takeWhile (< w) (iterate (+ 150) (-h)) ])
  where c0 = mixCol night (84, 66, 104) 0.55
        c1 = mixCol night (46, 38, 62) 0.1
        c2 = mixCol night (120, 74, 70) 0.4
        tone t = if t < 0.5 then mixCol c0 c1 (t / 0.5) else mixCol c1 c2 ((t - 0.5) / 0.5)

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ boxA 255 terra 0 20 12 26, say t 30 41 ink 21 L, sayFit s 30 68 dimc 14 L (envW env - 60) ]

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 222) (envH env - 14) (if on then terra else dimc) 14 R

frameP :: Float -> Float -> Float -> Float -> Picture     -- 絵のまわりの細い枠
frameP = frameR 1.5 linec 16

tag :: Float -> Float -> Float -> RGB -> String -> Picture     -- 絵の上の、1 行の説明の札
tag x y w c s = Pictures [ roundA 215 night 9 x y w 32, sayFit s (x + 12) (y + 21) c 14 L (w - 24) ]

mouseP :: Env -> (Double, Double)             -- いまのマウスの位置（p5.js の mouseX, mouseY）
mouseP env = let (x, y) = mouseXY env (envMouse env) in (f2d x, f2d y)

type P2 = (Double, Double)

hyp :: Double -> Double -> Double
hyp a b = sqrt (a * a + b * b)

wrapPi :: Double -> Double                    -- 角度を −π〜π に
wrapPi a = a - 2 * pi * i2d (jsRound (a / (2 * pi)))

whileLt :: Double -> Double -> Double -> [Double]     -- a から h ずつ足して、b より小さい間（p5.js の for と同じ足し方）
whileLt a b h = takeWhile (< b) (iterate (+ h) a)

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
handIcon :: Float -> Float -> Float -> Double -> RGB -> Float -> Picture -- 手（指は上向き、a だけ回す）。grab = にぎり具合 0〜1
handIcon x y s a c grab = turnAt x y a (map (part (s * 0.19) (mixCol c night 0.35)) lns ++ map (part (s * 0.15) c) lns ++ [ roundA 255 c (s * 0.2) (-s * 0.35) (-s * 0.2) (s * 0.7) (s * 0.56) ])
  where
    len = 1 - 0.6 * grab
    lns = ((-s * 0.26, s * 0.1), (-s * (0.32 + 0.2 * len), -s * 0.12)) : [ ((q * s * 0.17, -s * 0.12), (q * s * (0.17 + 0.05 * len), -s * (0.2 + len * (0.42 - 0.05 * abs (q + 0.2))))) | i <- [0 .. 3], let q = i - 1.5 ]
    part wt k ((x1, y1), (x2, y2)) = capSeg 255 wt k x1 y1 x2 y2
arrowTo :: Float -> Float -> Float -> Float -> RGB -> Float -> Picture
arrowTo x1 y1 x2 y2 c w = Pictures [ seg 255 w c x1 y1 x2 y2, polyA 255 c [ (x2 + k * cos (a + q), y2 + k * sin (a + q)) | q <- [0, 2.3, -2.3] ] ]
  where a = atan2 (y2 - y1) (x2 - x1)
        k = 5 + 2 * w
marker :: Float -> Float -> Float -> Picture                             -- 地図の上の、いまの点（黒いふちの白い輪）
marker x y d = Pictures [ ringAt 255 6 night x y d, ringAt 255 3 (255, 255, 255) x y d ]
-- ---- 切りぬき：絵を、へこみのない枠の中だけに（gloss には切りぬきがないので、形を 1 つずつ枠で切る）
clipBox :: Float -> Float -> Float -> Float -> Float -> [Picture] -> Picture         -- 角のまるい枠
clipBox x y w h r = clipTo (x + r, y + r, x + w - r, y + h - r) (roundPts r x y w h)

type Aff = (Float, Float, Float, Float, Float, Float)                    -- 点の移し方 (x, y) → (a·x + c·y + e, b·x + d·y + f)

clipTo :: (Float, Float, Float, Float) -> [(Float, Float)] -> [Picture] -> Picture   -- safe：かならず中にある四角、region：枠の点（どちら回りでもよい）
clipTo (sx0, sy0, sx1, sy1) region pics = Pictures (concatMap (go (1, 0, 0, 1, 0, 0) id black) pics)
  where
    (mx, my) = (sum (map fst region) / i2f (max 1 (length region)), sum (map snd region) / i2f (max 1 (length region)))
    sides = [ \(px, py) -> s * (nx * (px - x1) + ny * (py - y1)) + 0.01
            | ((x1, y1), (x2, y2)) <- zip region (drop 1 region ++ take 1 region), let { nx = y1 - y2; ny = x2 - x1 }, nx * nx + ny * ny > 1e-6, let s = if nx * (mx - x1) + ny * (my - y1) >= 0 then 1 else -1 ]
    inner (px, py) = px >= sx0 && px <= sx1 && py >= sy0 && py <= sy1 || all (\f -> f (px, py) >= 0) sides
    cut ps = foldl' (\q f -> if null q then q else cutBy f q) ps sides
    ap (a, b, c, d, e, f) (x, y) = (a * x + c * y + e, b * x + d * y + f)
    fillC c ps = [ Color c (Polygon q) | let q = cut ps, length q > 2 ]
    go :: Aff -> (Picture -> Picture) -> Color -> Picture -> [Picture]
    go m@(a, b, c, d, e, f) wrap co p = case p of
      Pictures ps -> concatMap (go m wrap co) ps
      Color co' q -> go m (wrap . Color co') co' q
      Translate x y q -> go (let (e', f') = ap m (x, y) in (a, b, c, d, e', f')) (wrap . Translate x y) co q
      Scale x y q -> go (a * x, b * x, c * y, d * y, e, f) (wrap . Scale x y) co q
      Rotate t q -> let { th = t * pi / 180; cs = cos th; sn = sin th } in go (a * cs - c * sn, b * cs - d * sn, a * sn + c * cs, b * sn + d * cs, e, f) (wrap . Rotate t) co q
      Polygon ps -> let qs = map (ap m) ps in if all inner qs then [wrap p] else fillC co qs
      Line ps -> let qs = map (ap m) ps in if all inner qs then [wrap p] else [ Color co (Line [u, v]) | (u0, v0) <- zip qs (drop 1 qs), (u, v) <- cutLine u0 v0 ]
      ThickCircle r t ->
        let ro = r + t / 2
            ri = r - t / 2
            ex = ro * sqrt (a * a + c * c)
            ey = ro * sqrt (b * b + d * d)
            n = max 12 (min 56 (round (2.2 * sqrt (max ex ey) + 8))) :: Int
            pt q k = let th = 2 * pi * i2f k / i2f n in ap m (q * cos th, q * sin th)
        in if all inner [(e - ex, f - ey), (e + ex, f - ey), (e + ex, f + ey), (e - ex, f + ey)] then [wrap p]
           else if ri < 0.3 then fillC co [ pt ro k | k <- [0 .. n - 1] ]
           else concat [ fillC co [pt ro k, pt ro (k + 1), pt ri (k + 1), pt ri k] | k <- [0 .. n - 1] ]
      Blank -> []
      _ -> [wrap p]
    cutLine u v = case foldl' part (0, 1) sides of
      (t0, t1) | t0 < t1 -> [(on t0, on t1)]
      _ -> []
      where
        on t = (fst u + (fst v - fst u) * t, snd u + (snd v - snd u) * t)
        part (t0, t1) s = let { p = s u; q = s v; t = p / (p - q) } in if p >= 0 && q >= 0 then (t0, t1) else if p < 0 && q < 0 then (1, 0) else if p < 0 then (max t0 t, t1) else (t0, min t1 t)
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
