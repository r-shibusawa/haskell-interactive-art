-- ============================================
-- 00 押すと動く ─ 人が押した力を読んで、ロボットが「どれくらいの速さで動くか」を決める。仮想の重さ m と、ねばり b のしくみ：m v' + b v = F
-- 力を読んでから動きになるまでに 60 ミリ秒の遅れがある。重さを軽くしすぎると、手と遅れが追いかけ合ってふるえる。重くすると、落ちつくかわりに力がいる。
-- 人の手は、行きたい所へ引くばねとダンパ（この教材で決めた模型）。1 ミリ秒きざみで、力を一定とみなして式をそのまま解いている。
-- ← → 重さ　↑↓ ねばり　板をドラッグ　1〜3 見本　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Data.Bits (shiftR, xor, (.|.))
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (find, foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

late, handK, handB :: Double                  -- ★ 遅れ（秒）、手のばね（N/m）、手のダンパ（N·s/m）
late = 0.06
handK = 250
handB = 28

presets :: [(Double, Double)]                 -- ★ 見本：(重さ kg, ねばり N·s/m)。軽すぎ、ちょうど、重い
presets = [(0.6, 12), (4, 14), (18, 40)]

goal, pushMax :: Double                       -- 2 つの印の位置（中央から ± m）、手の力の上限（N）
goal = 0.26
pushMax = 45

data World = World { mass, visc, clock, rest :: !Double, grip :: !Grip, handX, handV :: !Double, dragging :: !Bool, held :: !Int, auto :: !Bool, trail :: ![(Double, Double)], toil :: !Double }   -- trail = (板, 手) の位置。新しい順

start00 :: World
start00 = World 0.6 12 0 0 ((gripNew late) { gPos = -goal }) (-goal) 0 False 0 True [] 0

-- ---- ずっと同じ力 F で押したときの速さ（式の答え）。行きつく速さは F / b、近づく時間の目安は m / b
speedAt :: Double -> Double -> Double -> Double -> Double
speedAt t m b f = f / b * (1 - exp (-b * t / m))

plan :: Double -> Double                      -- 手が行きたい所：2 つの印を行ったり来たり
plan t = goal * (2 * s - 1)
  where { u = fmod t 5 / 5; s = if u < 0.5 then smooth01 (u / 0.24) else 1 - smooth01 ((u - 0.5) / 0.24) }

margin :: World -> Double                     -- いまの組み合わせで、がまんできる遅れ（秒）
margin w = snd (gripMargin (mass w) (visc w) handK handB)

main :: IO ()
main = runSketch (sketch "122-00 Push, and it moves" start00)
  { skBack = col buna
  , skStart = \_ -> printSelfTest selfTest >> pure start00
  , skStep = \env dt w -> pure (step env (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "admittance" env (scene env w) >> pure w
      k -> pure (onEvent env ev k w) }

pick :: Int -> World -> World
pick i w = let (m, b) = at' presets i (0.6, 12) in w { mass = m, visc = b }

step :: Env -> Double -> World -> World
step env dt w0 = w2 { toil = toil w2 + (abs (gForce (grip w2)) - toil w2) * min 1 (dt / 2.5) }
  where
    w1 = (case turnOf 10 (clock w0) dt of { Just k | auto w0 -> pick (k `mod` 3) w0; _ -> w0 }) { clock = clock w0 + dt, rest = rest w0 + dt }
    want = if dragging w1 then clampv (f2d ((fst (mouseP env) - x - bw / 2) / (bw / 1.35))) (-0.42) 0.42 else plan (clock w1)
    ((x, _, bw, _), _) = stage env 0.6
    w2 = go 1 w1
    go n w
      | rest w < gdt || n > (120 :: Int) = w
      | otherwise = go (n + 1) w { rest = rest w - gdt, handV = hv, handX = hx, grip = g, trail = if n `mod` 8 == 0 then take 625 ((gPos g, hx) : trail w) else trail w }
      where { v = clampv ((want - handX w) / 0.05) (-2.5) 2.5; hv = handV w + (v - handV w) * 0.05; hx = handX w + hv * gdt; g = gripStep (mass w) (visc w) handK handB hx hv 0 pushMax (grip w) }

scene :: Env -> World -> Picture
scene env w = screen env "Push, and it moves" "LEFT RIGHT mass   UP DOWN damping   drag the board   1-3 presets   A auto   R restart   S save" "The hand model and the numbers were made up for this lesson" (auto w) b (bench b w) (side env w)
  where (b, _) = stage env 0.6

bench :: Box -> World -> [Picture]
bench b@(x, y, w, h) wd =
  [ wallBg b fy, boxA 255 (150, 112, 74) (x + w * 0.16) (ty + 16) 16 (fy - ty - 16), boxA 255 (150, 112, 74) (x + w * 0.84 - 16) (ty + 16) 16 (fy - ty - 16), plank bunal (x + w * 0.1) ty (w * 0.8) 18 ]
  ++ concat [ [ boxA 90 oudo (xOf g - pw / 2) (ty - 5) pw 5, dashL oudo 2 (xOf g) (ty - 8) (xOf g) (ty - 130), say "mark" (xOf g) (ty - 136) oudod 14 C ] | g <- [-goal, goal] ]
  ++ [ personSide (x + w * 0.09) fy (h * 0.58) (bx - pw / 2 - 2) (ty - 26) 1 (0.1 + 0.005 * abs f), robotSide (x + w * 0.92) fy (h * 0.62) (bx + pw * 0.18) (ty - 44) (-1) True, plank buna (bx - pw / 2) (ty - 42) pw 41 ]
  ++ [ ell 255 (200, 176, 140) (bx - pw / 2 + d2f (fmod (i * 53 + clock wd * 30) (f2d pw))) (ty - 3) 5 3 | i <- [1 .. 4] ]
  ++ [ if abs f > 1 then arrowTo bx (ty - 68) (bx + f * 2.6) (ty - 68) aka 5 14 else Blank, sayTag b ("human force " ++ fmtN (f2d f) 0 ++ " N") bx (ty - 82) akad
     , sayTag b (if ok then "this pair settles" else "this pair shakes") (x + w / 2) (y + 48) (if ok then tetsud else akad)
     , if dragging wd then say "Drag the hand's target. The board follows late." (x + 16) (y + h - 14) ink 14 L else Blank ]
  where
    fy = y + h * 0.86
    ty = y + h * 0.6
    k = w / 1.35
    xOf m = x + w / 2 + d2f m * k
    bx = xOf (gPos (grip wd))
    pw = 0.2 * k
    f = d2f (gForce (grip wd))
    ok = margin wd > late

knobs :: Env -> [Knob]
knobs env = [ Knob (x + 20) yy (w - 40) (log 0.3) (log 25), Knob (x + 20) (yy + 48) (w - 40) 5 60 ]
  where { (_, (x, y, w, h)) = stage env 0.6; yy = y + h * 0.45 + 246 }

side :: Env -> World -> Picture
side env wd = Pictures (
  [ sheet x y w h "Keep pushing with a constant 10 N", plotAxes g "time (s)" "speed (m/s)" [0, 0.5, 1, 1.5, 2] [0, 0.5, 1, 1.5] ]
  ++ [ curve linec 2 m b | (m, b) <- presets ] ++ [ curve tetsu 4 (mass wd) (visc wd), dashL oudo 2 (gx g) top (gx g + gw g) top
  , sayFit ("top speed F/b = " ++ fmtN (10 / visc wd) 2 ++ "   time m/b = " ++ fmtN (mass wd / visc wd) 2 ++ " s") (x + 16) (gy g + gh g + 56) ink 14 L (w - 32)
  , plotAxes p "" "last 5 s (m)" [] [-0.26, 0, 0.26], drawCurve p aka 1.5 (zip ts (map snd (trail wd))), drawCurve p tetsu 3 (zip ts (map fst (trail wd)))
  , say "hand" (x + w - 74) (gy p - 9) akad 14 R, say "board" (x + w - 16) (gy p - 9) tetsud 14 R
  , say "mean human force" (x + 16) yy ink 14 L, hbar (x + 162) (yy - 11) (w - 240) 12 (toil wd / pushMax) aka, say (fmtN (toil wd) 0 ++ " N") (x + w - 16) yy ink 14 R
  , sayFit ("delay " ++ fmtN (late * 1000) 0 ++ " ms " ++ (if ok then "<" else ">") ++ " the longest OK delay, " ++ fmtN (mg * 1000) 0 ++ " ms") (x + 16) (yy + 28) (if ok then tetsud else akad) 14 L (w - 32) ]
  ++ [ drawKnob k (held wd == i) v nm s | (i, k, v, nm, s) <- zip5' [1, 2] (knobs env) [log (mass wd), visc wd] ["virtual mass m", "damping b"] [fmtN (mass wd) 1 ++ " kg", fmtN (visc wd) 0 ++ " N s/m"] ])
  where
    (_, (x, y, w, h)) = stage env 0.6
    g = G { gx = x + 48, gy = y + 54, gw = w - 70, gh = h * 0.24, gx0 = 0, gx1 = 2, gy0 = 0, gy1 = 1.5 }
    p = G { gx = x + 48, gy = gy g + gh g + 90, gw = w - 70, gh = h * 0.21, gx0 = 0, gx1 = 5, gy0 = -0.45, gy1 = 0.45 }
    curve c sw m b = drawCurve g c sw [ (t, speedAt t m b 10) | i <- [0 .. 60 :: Int], let t = i2d i / 30 ]
    top = gY g (10 / visc wd)
    ts = [ 5 - 0.008 * i2d i | i <- [1 .. 625 :: Int] ]
    yy = gy p + gh p + 30
    mg = margin wd
    ok = mg > late
    zip5' (a : as) (b : bs) (c : cs) (d : ds) (e : es) = (a, b, c, d, e) : zip5' as bs cs ds es
    zip5' _ _ _ _ _ = []

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start00
  ArrR -> m { mass = min 25 (mass w * 1.25) }
  ArrL -> m { mass = max 0.3 (mass w / 1.25) }
  ArrU -> m { visc = min 60 (visc w + 3) }
  ArrD -> m { visc = max 5 (visc w - 3) }
  _ | d >= 1 && d <= 3 -> pick (d - 1) m
  _ -> case knobEvent (knobs env) env ev (held w) of
    Grab i v -> turn i v m { held = i }
    Slide i v -> turn i v w
    Drop -> w { held = 0, dragging = False }
    NoKnob | Just p <- clickOf env ev, inBox p (fst (stage env 0.6)) -> m { dragging = True }
    _ -> w
  where
    d = digitOf k
    m = w { auto = False }
    turn i v q = if i == 1 then q { mass = exp v } else q { visc = v }

-- ---------- やってみよう ----------
-- 1. A で止めて ← で軽くしていこう。何 kg でふるえはじめる？「がまんできる遅れ（longest OK delay）」と見くらべよう
-- 2. 軽いまま、↑ でねばりを上げると？ 力の平均はどうなる？
-- 3. late を 0.02 にすると、どこまで軽くできる？
-- 4. ゆっくり正確に置く仕事と、早く運ぶ仕事。重さとねばりは、それぞれどうしたい？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("一定の力なら、速さは式の答え (F/b)(1 − e^(−bt/m)) と同じ", and [ near (gVel (still m b 10 n)) (speedAt (i2d n * gdt) m b 10) 1e-9 | (m, b) <- presets, n <- [100, 400, 1500] ])
  , ("行きつく速さは F / b。力が 2 倍なら 2 倍", near (gVel (still 2 20 10 4000)) 0.5 1e-6 && near (gVel (still 2 20 20 4000)) 1 1e-6)
  , ("遅れが、式の上限の 0.8 倍ならふるえは消える", and [ grow m b (0.8 * lim m b) < 1 | (m, b) <- sets ])
  , ("1.2 倍なら、ふるえが育つ", and [ grow m b (1.2 * lim m b) > 1 | (m, b) <- sets ])
  , ("上限を決める速さ w で、行って返る波の大きさは 1", and [ near (sqrt (handK * handK + w * w * handB * handB) / (w * sqrt (w * w * m * m + b * b))) 1 1e-9 | (m, b) <- sets, let w = fst (gripMargin m b handK handB) ])
  , ("この手では、軽いほど、がまんできる遅れが短い", let v = [ lim m 12 | m <- [0.3, 0.6, 1, 2, 4, 8, 16] ] in and (zipWith (<) v (drop 1 v)))
  , ("見本：軽すぎはふるえ、ほかの 2 つは落ちつく", map (\(m, b) -> lim m b < late) presets == [True, False, False])
  , ("同じ動きでも、重くねばるほど、いる力が大きい", need 18 40 > 1.3 * need 4 14) ]
  where
    sets = [(0.6, 12), (2, 10), (4, 14), (18, 40)]
    lim m b = snd (gripMargin m b handK handB)
    still m b f n = go n ((gripNew gdt) { gBuf = U.singleton f })     -- 力 f を、かけつづける
      where go i s = if i <= (0 :: Int) then s else go (i - 1) (gripStep m b 0 0 0 0 (f - gBuf s U.! gAt s) 0 s)
    grow m b t = go (0 :: Int) 0 0 ((gripNew t) { gPos = 0.1 })       -- あとのゆれ ÷ 前のゆれ
      where go i !a !c s | i >= 9000 = c / a
                         | otherwise = let { s' = gripStep m b handK handB 0 0 0 0 s; q = abs (gPos s') + 0.05 * abs (gVel s') } in go (i + 1) (if i > 2700 && i < 4000 then max a q else a) (if i > 7600 then max c q else c) s'
    need m b = go (0 :: Int) 0 ((gripNew 0.02) { gPos = plan 0 })
      where go i !q s | i >= 5000 = q / 5000
                      | otherwise = let { t = i2d i * gdt; s' = gripStep m b handK handB (plan t) ((plan (t + 1e-4) - plan t) / 1e-4) 0 0 s } in go (i + 1) (q + abs (gForce s')) s'

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（木工室：ブナの板、チョークの白、工房の赤 = 人、鉄の青 = ロボット、黄土 = 注意）
type RGB = (Float, Float, Float)

buna, bunal, bunad, panelc, ink, dimc, linec, aka, akad, akal, tetsu, tetsud, tetsul, oudo, oudod, skinc, hairc, legc, okc, badc, white0 :: RGB
buna = (224, 198, 160)                        -- 木の色（中・明・暗）
bunal = (240, 224, 198)
bunad = (176, 136, 92)
panelc = (252, 250, 243)                      -- チョークの白
ink = (48, 38, 32)                            -- 文字
dimc = (98, 82, 68)                           -- 小さい文字
linec = (221, 208, 187)
aka = (196, 66, 46)                           -- 工房の赤（人）
akad = (156, 40, 26)
akal = (246, 214, 203)
tetsu = (58, 98, 138)                         -- 鉄の青（ロボット）
tetsud = (30, 66, 104)
tetsul = (206, 220, 232)
oudo = (220, 156, 44)                         -- 黄土（注意）
oudod = (136, 86, 8)
skinc = (236, 196, 160)                       -- 人の絵の、はだ・髪・ズボン
hairc = (86, 62, 50)
legc = (92, 78, 72)
okc = (30, 104, 70)                           -- よい、だめ
badc = (150, 20, 90)
white0 = (255, 255, 255)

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
panelBox x y w h = panelR 6 x y w h

panelR :: Float -> Float -> Float -> Float -> Float -> Picture
panelR r x y w h = Pictures [Color (col panelc) (Polygon ps), Color (col linec) (poly ps)]
  where ps = roundPts r x y w h

roundPts :: Float -> Float -> Float -> Float -> Float -> [(Float, Float)]
roundPts r0 x y w h = [ (cx + r * cos a, cy + r * sin a)
    | (cx, cy, q) <- [(x + w - r, y + h - r, 0), (x + r, y + h - r, 1), (x + r, y + r, 2), (x + w - r, y + r, 3)], k <- [0 .. m], let a = (q + i2f k / i2f m) * pi / 2 ]
  where { r = max 0 (min r0 (min w h / 2)); m = if r > 14 then 9 else 5 :: Int }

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

-- 時間のかかる絵を、名前をつけて取っておく（同じ大きさなら 1 回だけ作る。40 枚まで）
picBox :: IORef [(String, Picture)]
picBox = unsafePerformIO (newIORef [])
{-# NOINLINE picBox #-}

keepPic :: String -> Picture -> Picture
keepPic k p = unsafePerformIO (atomicModifyIORef' picBox (\m -> case lookup k m of { Just q -> (m, q); Nothing -> (take 40 ((k, p) : m), p) }))
{-# NOINLINE keepPic #-}

-- 作業台：ブナの板を横に並べる（1 回だけ作って取っておく）
woodBg :: Env -> Picture
woodBg env = keepPic (show ("wood", w, h)) (Pictures (go 0 (7 :: Int)))
  where
    (w, h) = (envW env, envH env)
    next q = let q' = (q * 16807) `mod` 2147483647 in (i2f q' / 2147483647, q')
    go y q0
      | y >= h = []
      | otherwise =
          let (t, q1) = next q0
              (gs, q2) = grains (9 :: Int) q1
          in boxA 255 (mixCol (238, 222, 196) (230, 210, 180) (f2d t)) 0 y w 92 : [ linePA 33 1.2 bunad [ (x, y + p + a * sin (x / 170 + f)) | i <- [0 .. ceiling (w / 24) :: Int], let x = i2f i * 24 ] | (p, a, f) <- gs ]
             ++ boxA 56 (120, 86, 50) 0 (y + 90.5) w 1.5 : go (y + 92) q2
    grains n q
      | n <= 0 = ([], q)
      | otherwise = let { (a, q1) = next q; (b, q2) = next q1; (c, q3) = next q2; (r, q4) = grains (n - 1) q3 } in ((6 + a * 80, 2 + b * 5, c * 7) : r, q4)

-- 左上の見出し（木のだぼ 2 本 = 人とロボット）と操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ roundA 255 aka 4 28 20 10 25, roundA 255 tetsu 4 40 20 10 25, say t 60 40 ink 22 L, sayFit s 30 65 dimc 14 L (envW env - 60) ]

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 206) (envH env - 14) (if on then akad else dimc) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> Picture     -- 1 枚の白い板（最後は見出し）
sheet x y w h ttl = Pictures [ roundA 50 (90, 60, 30) 7 (x + 3) (y + 4) w h, roundA 255 panelc 7 x y w h, if null ttl then Blank else sayFit ttl (x + 16) (y + 25) ink 15 L (w - 28) ]

-- 画面の割りつけ：左の窓（幅は画面の fr 倍）と、右の板
stage :: Env -> Float -> (Box, Box)
stage env fr = ((30, 82, w, h), (w + 50, 82, envW env - w - 80, h))
  where { w = envW env * fr; h = envH env - 130 }

-- 画面ぜんたい：見出し、操作、下の注、自動かどうか、窓とその中の絵、右の板
screen :: Env -> String -> String -> String -> Bool -> Box -> [Picture] -> Picture -> Picture
screen env ttl help note au (x, y, w, h) pics side = view env [ woodBg env, hudTitle env ttl help, clipBox x y w h 10 pics, side, say note 30 (envH env - 14) dimc 14 L, autoBadge env au, drawSelfTest env ]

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

pc :: Double -> String                        -- 割合をパーセントで（四捨五入）
pc v = show (jsRound (100 * v)) ++ " %"

pct :: Double -> String                       -- パーセントの数だけ
pct v = show (jsRound (100 * v))

rowKV :: Float -> Float -> Float -> String -> String -> RGB -> Picture      -- 左に名前、右に値（左はし、右はし、文字の線）
rowKV x r y nm v c = Pictures [ sayFit nm x y dimc 14 L (r - x - textW v 15 - 10), say v r y c 15 R ]

triA :: Float -> RGB -> Float -> Float -> Float -> Float -> Float -> Float -> Picture   -- 三角
triA a c x1 y1 x2 y2 x3 y3 = Color (colA a c) (Polygon [(x1, y1), (x2, y2), (x3, y3)])

turnOf :: Double -> Double -> Double -> Maybe Int   -- 自動デモの番：per 秒ごとの切りかわりを、いまの dt 秒でまたいだら、次の番号
turnOf per clock dt = let r = floorI ((clock + dt) / per) in if r /= floorI (clock / per) then Just r else Nothing

r1, r2 :: Double -> Double                    -- 小数 1 桁、2 桁に丸める
r1 v = i2d (jsRound (v * 10)) / 10
r2 v = i2d (jsRound (v * 100)) / 100

sgn :: Double -> Int -> String                -- ＋の符号つきの数
sgn v d = (if v >= 0 then "+" else "") ++ fmtN v d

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

replicateR :: Int -> Rand a -> Rand [a]       -- n 回くり返して結果を順に集める
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

rndRange :: Double -> Double -> Rand Double   -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd
-- ---- 横のつまみ。(kx, ky) = 線の左はし
data Knob = Knob { kx, ky, kw :: !Float, kLo, kHi :: !Double }

drawKnob :: Knob -> Bool -> Double -> String -> String -> Picture        -- つかんでいるか、値、名前、値の文字
drawKnob k hold v nm shown = Pictures
  [ sayFit nm (kx k) (ky k - 13) dimc 14 L (kw k - textW shown 14 - 8), say shown (kx k + kw k) (ky k - 13) ink 14 R
  , capSeg 255 5 linec (kx k) (ky k) (kx k + kw k) (ky k), capSeg 255 5 tetsu (kx k) (ky k) x (ky k), dotA 255 (if hold then aka else tetsu) x (ky k) 16 ]
  where x = kx k + kw k * d2f (clampv ((v - kLo k) / (kHi k - kLo k)) 0 1)

knobHit :: Knob -> (Float, Float) -> Bool
knobHit k (mx, my) = mx > kx k - 10 && mx < kx k + kw k + 10 && abs (my - ky k) < 12

knobValue :: Knob -> (Float, Float) -> Double
knobValue k (mx, _) = kLo k + (kHi k - kLo k) * clampv (f2d ((mx - kx k) / kw k)) 0 1
-- つまみのできごと：つかんだ、うごかした（つまみの番号 1〜 と値）、はなした
data KnobEv = Grab !Int !Double | Slide !Int !Double | Drop | NoKnob

knobEvent :: [Knob] -> Env -> Event -> Int -> KnobEv     -- 最後の数は、いまつかんでいる番号（なければ 0）
knobEvent ks env ev held
  | Just p <- clickOf env ev = maybe NoKnob (\(i, k) -> Grab i (knobValue k p)) (find (\(_, k) -> knobHit k p) (zip [1 ..] ks))
  | releaseOf ev = Drop
  | motionOf ev, held > 0, Just k <- listToMaybe (drop (held - 1) ks) = Slide held (knobValue k (mouseP env))
  | otherwise = NoKnob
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
  [ roundA 255 (247, 242, 230) 6 (gx g) (gy g) (gw g) (gh g), frameR 1 linec 6 (gx g) (gy g) (gw g) (gh g) ]
  ++ [ say (tick v) (gX g v) (gy g + gh g + 18) dimc 14 C | v <- xt ]
  ++ [ say (tick v) (gx g - 5) (gY g v + 5) dimc 14 R | v <- yt ]
  ++ [ say xl (gx g + gw g) (gy g + gh g + 37) ink 14 R, sayFit yl (gx g) (gy g - 9) ink 14 L (gw g + 24) ])
  where tick v = fromMaybe (fmtN v 2) (listToMaybe [ fmtN v d | d <- [0, 1, 2], abs (v * 10 ^ d - i2d (jsRound (v * 10 ^ d))) < 1e-6 ])

drawCurve :: G -> RGB -> Float -> [(Double, Double)] -> Picture
drawCurve = drawCurveA 255

drawCurveA :: Float -> G -> RGB -> Float -> [(Double, Double)] -> Picture
drawCurveA a g c sw ps = linePA a sw c [ (gX g x, gY g y) | (x, y) <- ps, isFin y ]
-- ---- 絵の道具：工房の壁、木の板、点線、札
wallBg :: Box -> Float -> Picture             -- 工房の壁と床。2 つめは床の高さ
wallBg (x, y, w, h) fy = Pictures (boxA 255 (246, 238, 222) x y w h : [ seg 255 1 (228, 214, 190) p y p fy | i <- [1 .. floor (w / 46) :: Int], let p = x + 46 * i2f i, p < x + w ] ++ [ boxA 255 buna x fy w (y + h - fy), boxA 120 bunad x fy w 3 ])

plank :: RGB -> Float -> Float -> Float -> Float -> Picture    -- 1 枚の木の板（木目つき）
plank c x y w h = Pictures (roundA 40 (90, 60, 30) 3 (x + 2) (y + 3) w h : roundA 255 c 3 x y w h : [ linePA 82 1 (140, 98, 56) [ if v then (x + a, y + u) else (x + u, y + a) | k <- [0 .. m], let { u = l * i2f k / i2f m; a = q + 1.6 * sin (u / 28 + i2f i * 1.7) } ] | i <- [0 .. n - 1], let q = (i2f i + 0.5) / i2f n * d ])
  where { v = w < h; (l, d) = if v then (h, w) else (w, h); n = max 1 (round (d / 9)) :: Int; m = max 1 (ceiling (l / 14)) :: Int }

dashP :: Float -> Float -> Float -> Float -> RGB -> [(Float, Float)] -> Picture      -- 点線の折れ線（透明度、線の長さ、間、太さ、色）
dashP a on off wt c ps0 = Pictures (go True on ps0 [])
  where
    out cur = [ linePA a wt c (reverse cur) | length cur > 1 ]
    go pen left ps cur = case ps of
      (p@(x1, y1) : q@(x2, y2) : rest) ->
        let { l = sqrt ((x2 - x1) * (x2 - x1) + (y2 - y1) * (y2 - y1)); cur' = if pen && null cur then [p] else cur }
        in if l <= left then go pen (left - l) (q : rest) (if pen then q : cur' else [])
           else let m = (x1 + (x2 - x1) * left / l, y1 + (y2 - y1) * left / l) in (if pen then out (m : cur') else []) ++ go (not pen) (if pen then off else on) (m : q : rest) []
      _ -> out cur

dashL :: RGB -> Float -> Float -> Float -> Float -> Float -> Picture   -- 点線（色、太さ、両はし）
dashL c wt x1 y1 x2 y2 = dashP 255 6 6 wt c [(x1, y1), (x2, y2)]

sayTag :: Box -> String -> Float -> Float -> RGB -> Picture    -- ふきだしの札。(x, y) = 下のまん中。窓からはみ出さないように寄せる
sayTag (bx, _, bw, _) s x y c = Pictures [ roundA 255 panelc 12 (cx - w / 2) (y - 30) w 24, triA 255 panelc (px - 5) (y - 7) (px + 5) (y - 7) px y, say s cx (y - 13) c 14 C ]
  where { w = textW s 14 + 20; cx = max (bx + w / 2 + 4) (min (bx + bw - w / 2 - 4) x); px = max (cx - w / 2 + 12) (min (cx + w / 2 - 12) x) }
-- ---- 絵の道具：人とロボットを横から
hypF :: Float -> Float -> Float
hypF a b = sqrt (a * a + b * b)

elbowOf :: Float -> Float -> Float -> Float -> Float -> Float -> (Float, Float)      -- 同じ長さ a の 2 本の腕でつなぐときの、ひじの位置（最後は曲がる向き ±1）
elbowOf x0 y0 x1 y1 a bend = ((x0 + x1) / 2 - dy / d * h * bend, (y0 + y1) / 2 + dx / d * h * bend)
  where { dx = x1 - x0; dy = y1 - y0; d = max 1e-6 (hypF dx dy); h = sqrt (max 0 (a * a - d * d / 4)) }

limb :: Float -> Float -> Float -> Float -> Float -> Float -> Float -> RGB -> Picture  -- 2 本の腕（長さ、曲がる向き、太さ、色）
limb x0 y0 x1 y1 a bend wt c = let (ex, ey) = elbowOf x0 y0 x1 y1 a bend in Pictures [ capSeg 255 wt c x0 y0 ex ey, capSeg 255 wt c ex ey x1 y1 ]

personSide :: Float -> Float -> Float -> Float -> Float -> Float -> Float -> Picture   -- (x, y) = 足もと、s = 背の高さ、(hx, hy) = 手、dir = 向き ±1、前かがみ（ラジアン）
personSide x y s hx hy dir lean0 = Pictures
  [ capSeg 255 (s * 0.075) legc x py (x - s * 0.06) (y - 4), capSeg 255 (s * 0.075) legc x py (x + s * 0.06) (y - 4), capSeg 255 (s * 0.15) aka x py sx sy
  , ell 255 skinc qx qy (s * 0.14) (s * 0.15), polyA 255 hairc (arcPts qx (qy - s * 0.015) (s * 0.155) (s * 0.15) pi (2 * pi))
  , limb sx sy hx hy (max (s * 0.2) (hypF (hx - sx) (hy - sy) / 2 + 0.5)) dir (s * 0.055) akad, dotA 255 skinc hx hy (s * 0.065) ]
  where { lean = lean0 * dir; py = y - s * 0.47; up r = (x + sin lean * s * r, py - cos lean * s * r); (sx, sy) = up 0.33; (qx, qy) = up 0.46 }

robotSide :: Float -> Float -> Float -> Float -> Float -> Float -> Bool -> Picture     -- 台・柱・2 本の腕・灯り。(x, y) = 床の上のまん中、dir = 腕の曲がる向き
robotSide x y s hx hy dir lit = Pictures
  [ roundA 255 tetsud (s * 0.03) (x - s * 0.17) (y - s * 0.12) (s * 0.34) (s * 0.12), roundA 255 tetsu (s * 0.03) (x - s * 0.075) (y - s * 0.62) (s * 0.15) (s * 0.52), limb x sy hx hy a dir (s * 0.07) tetsu
  , roundA 255 tetsud (s * 0.04) (x - s * 0.11) (y - s * 0.76) (s * 0.22) (s * 0.17), dotA 255 (if lit then oudo else (150, 160, 168)) (x + (if hx > x then 1 else -1) * s * 0.04) (y - s * 0.675) (s * 0.07)
  , dotA 255 tetsul x sy (s * 0.05), dotA 255 tetsul ex ey (s * 0.05), roundA 255 tetsud 3 (hx - s * 0.045) (hy - s * 0.03) (s * 0.09) (s * 0.06) ]
  where { sy = y - s * 0.6; a = max (s * 0.34) (hypF (hx - x) (hy - sy) / 2 + 0.5); (ex, ey) = elbowOf x sy hx hy a dir }
-- ---- 人の手とロボットのつなぎ目：m v' + b v = F(t − T)、F = K (xd − x) + B (vd − v)。力がロボットの動きになるまでに、遅れ T がある
gdt :: Double                                 -- 1 きざみ 1 ミリ秒。1 きざみの間は力を一定とみなして、式をそのまま解く。遅れはきざみの整数倍
gdt = 0.001

data Grip = Grip { gPos, gVel, gForce :: !Double, gAt :: !Int, gBuf :: !(U.Vector Double) }

gripNew :: Double -> Grip
gripNew late = Grip 0 0 0 0 (U.replicate (max 1 (jsRound (late / gdt))) 0)

-- 重さ、ねばり、手のばね、手のダンパ、行きたい所と速さ、ロボットが足す小さな力、力の上限（0 なら、なし）
gripStep :: Double -> Double -> Double -> Double -> Double -> Double -> Double -> Double -> Grip -> Grip
gripStep m b k bh xd vd more lim (Grip x v _ i buf) = Grip (x + vs * gdt + d * (1 - e) * m / b) (vs + d * e) f ((i + 1) `mod` U.length buf) (U.modify (\q -> M.unsafeWrite q i f) buf)
  where { old = buf U.! i; f0 = k * (xd - x) + bh * (vd - v); f = if lim > 0 then clampv f0 (-lim) lim else f0; e = exp (-b * gdt / m); vs = (old + more) / b; d = v - vs }

-- ふるえずにがまんできる遅れの上限（秒）。行って返る波の大きさが 1 になる速さ w はただ 1 つ：m² w⁴ + (b² − B²) w² − K² = 0。返すのは (w, 遅れ)
gripMargin :: Double -> Double -> Double -> Double -> (Double, Double)
gripMargin m b k bh = (w, (pi / 2 + atan2 (w * bh) k - atan2 (w * m) b) / w)
  where { p = b * b - bh * bh; w = sqrt ((-p + sqrt (p * p + 4 * m * m * k * k)) / (2 * m * m)) }
arrowTo :: Float -> Float -> Float -> Float -> RGB -> Float -> Float -> Picture     -- 矢印（最後の 2 つは、線の太さと、先の大きさ）
arrowTo x1 y1 x2 y2 c sw s0 = if l < 1 then Blank else Pictures [ seg 255 sw c x1 y1 (x2 - ux * s * 0.8) (y2 - uy * s * 0.8), triA 255 c x2 y2 (x2 - ux * s - uy * s * 0.5) (y2 - uy * s + ux * s * 0.5) (x2 - ux * s + uy * s * 0.5) (y2 - uy * s - ux * s * 0.5) ]
  where { l = sqrt ((x2 - x1) * (x2 - x1) + (y2 - y1) * (y2 - y1)); ux = (x2 - x1) / l; uy = (y2 - y1) / l; s = min s0 l }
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
