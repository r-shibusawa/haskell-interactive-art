-- ============================================
-- 01 のぞき窓 ─ 見る人の目の位置に合わせて絵を描き直すと、平らな画面が「窓」になる。頭を動かすと、奥のものと手前のものがずれて、奥行きが出る。
-- 計算は 1 つだけ：目と物を結ぶ線が、画面の板をよぎる所に描く（軸のずれた透視投影）。画面の板の上にある点は、目が動いても動かない。
-- T で追いかけを切ると、ふつうの絵にもどる。正しく見えるのは追いかけている 1 人だけで、となりの人にはゆがんで見える。
-- 目の位置は自動かマウス。カメラは使わない。
-- マウス 目の位置　↑↓ 目と画面の距離　T 追いかけ　A 自動　R はじめから　S 画像を保存（SVG）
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

scrW, scrH, deep :: Double                    -- 画面の幅と高さ、窓のむこうの部屋の奥行き [m]（画面の板が z = 0、奥が z < 0）
scrW = 0.9
scrH = 0.6
deep = 0.9

type P3 = (Double, Double, Double)

things :: [(P3, Double, Int)]                 -- ★ 鉢植え：(x, 足もとの y, z)、高さ [m]、種類
things = [((-0.3, -0.3, -0.75), 0.42, 0), ((0.32, -0.3, -0.6), 0.4, 2), ((-0.02, -0.3, -0.4), 0.3, 1), ((-0.27, -0.3, -0.14), 0.24, 2), ((0.29, -0.3, -0.08), 0.2, 0)]

onScreen :: P3 -> P3 -> P3                    -- 点 p と目 e を結ぶ線が z = 0 をよぎる所と、縮み具合 t
onScreen (px, py, pz) (ex, ey, ez) = (ex + (px - ex) * t, ey + (py - ey) * t, t)
  where t = ez / (ez - pz)

data Frustum = Frustum { fL, fR, fB, fT, fN :: !Double }

frustum :: P3 -> Double -> Frustum            -- 同じことを、3D の描画で使う「見える四角すい」で書いたもの
frustum (ex, ey, ez) n = Frustum ((-scrW / 2 - ex) * k) ((scrW / 2 - ex) * k) ((-scrH / 2 - ey) * k) ((scrH / 2 - ey) * k) n
  where k = n / ez

viaFrustum :: P3 -> P3 -> P2
viaFrustum (px, py, pz) e@(ex, ey, ez) = (x / (-q2) * scrW / 2, y / (-q2) * scrH / 2)
  where
    f = frustum e 0.1
    (q0, q1, q2) = (px - ex, py - ey, pz - ez)
    x = 2 * fN f * q0 / (fR f - fL f) + (fR f + fL f) / (fR f - fL f) * q2
    y = 2 * fN f * q1 / (fT f - fB f) + (fT f + fB f) / (fT f - fB f) * q2

seenError :: P3 -> P3 -> P3 -> Double         -- drawnFor の目のために描いた絵を、real の目から見たときのずれ [m]
seenError p drawnFor real = let { (a, b, _) = onScreen p drawnFor; (c, d, _) = onScreen p real } in hyp (a - c) (b - d)

data World = World { eye :: !P3, track :: !Bool, dist, tm, clock :: !Double, auto :: !Bool }

start01 :: World
start01 = World (0, 0, 0.8) True 0.8 0 0 True

main :: IO ()
main = runSketch (sketch "115-01 A window to look into" start01)
  { skBack = col night
  , skStart = \_ -> printSelfTest selfTest >> pure start01
  , skStep = \env dt w -> pure (step env (frameDt dt) w)
  , skDraw = scene
  , skEvent = onEvent }

type Lay = (Float, Float, Float, Float, Float)     -- 絵の左・上・幅・高さと、1 m が何ピクセルか

layOf :: Env -> Lay
layOf env = (40, 96, d2f scrW * sc, d2f scrH * sc, sc)
  where sc = min (envW env * 0.6 / d2f scrW) ((envH env - 210) / d2f scrH)

step :: Env -> Double -> World -> World
step env dt w0
  | auto w = w { clock = c, eye = (0.3 * sin (c * 0.7), 0.05 + 0.1 * sin (c * 0.43 + 1), dist w), track = fmod c 26 < 19 }
  | otherwise = w { eye = (clampv ((mx - f2d (x + ww / 2)) / f2d sc) (-0.5) 0.5, clampv (negate (my - f2d (y + hh / 2)) / f2d sc) (-0.32) 0.36, dist w) }
  where w = w0 { tm = tm w0 + dt }
        c = clock w0 + dt
        (mx, my) = mouseP env
        (x, y, ww, hh, sc) = layOf env

onEvent :: Env -> Event -> World -> IO World
onEvent env ev w = case ev of
  EventMotion _ | envFrame env > 5 -> pure m
  EventKey (MouseButton LeftButton) Down _ _ -> pure m
  _ -> case keyOf ev of
    Ch 's' -> saveSvg "head_tracking" env (scene env w) >> pure w
    Ch 'a' -> pure w { auto = not (auto w) }
    Ch 'r' -> pure start01
    ArrU -> pure m { dist = min 1.1 (dist w + 0.05) }
    ArrD -> pure m { dist = max 0.5 (dist w - 0.05) }
    Ch 't' -> pure m { track = not (track w) }
    _ -> pure w
  where m = w { auto = False }

scene :: Env -> World -> Picture
scene env wd = view env (
  [ houseBg env, hudTitle env "A window to look into" "mouse: position of the eye   UP DOWN distance to the screen   T head tracking   A auto   R restart   S save"
  , clipBox x y w h 6 (inWindow wd toP x y w h), frameR 12 (116, 84, 78) 8 (x - 4) (y - 4) (w + 8) (h + 8), Color (colA 120 glass) (Line (let ps = roundPts 4 x y w h in ps ++ take 1 ps))
  , dotA 255 (if track wd then moss else badc) (x + 14) (y + h + 37) 14
  , sayFit (if track wd then "Drawn for the moving eye: the flat screen becomes a window" else "No tracking: the picture stays the same, so it looks flat") (x + 32) (y + h + 42) ink 16 L (w - 32)
  , sayFit "white stars = points on the screen plane: they never move, wherever the eye is" (x + 32) (y + h + 69) dimc 14 L (w - 32)
  -- ---- 右上：上から見た図
  , say "seen from above" rx 108 ink 15 L, panelBox rx gy0 rw ghh
  , clipBox rx gy0 rw ghh 12 ([ polyA 40 moss [q2 (-hw) (-deep), q2 hw (-deep), q2 hw 0, q2 (-hw) 0], polyA 60 glass [pe, far (-1), far 1] ]
      ++ concat [ [seg 170 1.2 terra (fst pe) (snd pe) a b, dotA 255 moss a b 15, dotA 255 ink c d 5] | ((tx, _, tz), _, _) <- things, let { (a, b) = q2 tx tz; (sx, _, _) = onScreen (tx, 0, tz) (eye wd); (c, d) = q2 sx 0 } ]
      ++ [ uncurry (uncurry (seg 255 4 ink) (q2 (-hw) 0)) (q2 hw 0), topWalker (fst pe) (snd pe) (-pi / 2) 30 glass False, topWalker (fst nb) (snd nb) (-pi / 2) 30 dusk False, say "neighbour" (fst nb) (snd nb + 24) dimc 14 C ])
  , say "screen" (fst (q2 (-hw) 0) - 6) (oy + 20) ink 14 L
  -- ---- 右下：ずれの大きさ
  , sayFit "Eye 10 cm to the right: how far does the picture move?" rx yy ink 14 L rw ]
  ++ concat [ [say s rx r dimc 14 L, say (fmtN (a * 100) 1 ++ " cm right") (rx + rw) r ink 14 R, hbar rx (r + 6) rw 6 (a / 0.1) terra]
            | (i, (z, s)) <- ixs [(-0.75, "far pot (-75 cm)"), (-0.14, "near pot (-14 cm)"), (0, "on the screen plane")], let { r = yy + 25 + i2f i * 32; (a, _, _) = onScreen (0, 0, z) (0.1, 0, dist wd) } ]
  ++ [ sayFit "error of the picture (mean of the pots)" rx (yy + 128) ink 15 L rw, say ("tracked eye " ++ fmtN (err (eye wd) * 100) 1 ++ " cm    neighbour " ++ fmtN (err (0.28, 0.05, 0.95) * 100) 1 ++ " cm") rx (yy + 151) dusk 14 L
     , autoBadge env (auto wd), drawSelfTest env ])
  where
    (x, y, w, h, sc) = layOf env
    e = if track wd then eye wd else (0, 0, dist wd)
    toP p = let (a, b, t) = onScreen p e in (x + w / 2 + d2f a * sc, y + h / 2 - d2f b * sc, d2f t)
    rx = x + w + 44
    rw = envW env - rx - 34
    gy0 = 118
    ghh = min (envH env * 0.46) (rw * 1.12)
    k = min (rw / 1.36) (ghh / 2.1)
    oy = gy0 + d2f deep * k + 20
    q2 a z = (rx + rw / 2 + d2f a * k, oy + d2f z * k)
    hw = scrW / 2
    (ex, _, ez) = eye wd
    pe = q2 ex ez
    nb = q2 0.28 0.95
    far s = let u = (ez + deep) / ez in q2 (ex + (s * scrW / 2 - ex) * u) (-deep)
    yy = gy0 + ghh + 32
    err real = meanOf [ seenError (a, 0, c) e real | ((a, _, c), _, _) <- things ]

inWindow :: World -> (P3 -> (Float, Float, Float)) -> Float -> Float -> Float -> Float -> [Picture]     -- 窓のむこうの小さな温室
inWindow wd toP x y w h =
  [ gradBox x y w h (104, 82, 138) (246, 172, 120)
  , clipBox fx fy1 (gx1 - fx) (fy0 - fy1) 0 (softDot sunX sunY (h * 0.42) (255, 224, 160) 0.9
      : [ under c (fy0 + 9) [ (a, b) | i <- [0 .. 24 :: Int], let (a, b, _) = toP ((i2d i / 24 - 0.5) * 5, -0.35 + 0.18 * sin (i2d i * (1.3 + k)) - 0.16 * k + 0.2, -3 + k) ] | (k, c) <- [(0, (134, 104, 130)), (1, (84, 92, 88))] ])
  , quad [(-a, -b, 0), (a, -b, 0), (a, -b, d), (-a, -b, d)] (140, 92, 80), quad [(-a, b, 0), (a, b, 0), (a, b, d), (-a, b, d)] (88, 70, 104)
  , quad [(-a, -b, 0), (-a, b, 0), (-a, b, d), (-a, -b, d)] (104, 82, 112), quad [(a, -b, 0), (a, b, 0), (a, b, d), (a, -b, d)] (122, 88, 104) ]
  ++ concat [ [ln 170 1.5 (58, 42, 62) (-a, -b, z) (a, -b, z), ln 170 1.5 (58, 42, 62) (s, -b, 0) (s, -b, d)] ++ [ ln 110 1.5 (240, 200, 150) p q | (p, q) <- [((-a, -b, z), (-a, b, z)), ((a, -b, z), (a, b, z)), ((-a, b, z), (a, b, z))] ]
            | i <- [0 .. 6 :: Int], let { z = d * i2d i / 6; s = -a + 2 * a * i2d i / 6 } ]
  ++ [ ln 255 4 (66, 54, 74) (s, -b, d) (s, b, d) | i <- [0 .. 4 :: Int], let s = -a + 2 * a * i2d i / 4 ] ++ [ ln 255 4 (66, 54, 74) (-a, 0.06, d) (a, 0.06, d) ]
  ++ [ potPlant px py (d2f tall * h * t / d2f scrH) kind (0.03 * sin (tm wd + tx * 9)) | (p@(tx, _, _), tall, kind) <- things, let (px, py, t) = toP p ]
  ++ [ fanA 255 (255, 255, 255) (px, py) [ (px + r * d2f (cos an), py + r * d2f (sin an)) | i <- [0 .. 10 :: Int], let { r = if odd i then 4 else 10; an = i2d i * pi / 5 - pi / 2 } ] | (sx, sy) <- [(-0.36, 0.22), (0.36, 0.22), (0, 0.25)], let (px, py, _) = toP (sx, sy, 0) ]
  ++ softDot bx by (s * 1.8) glass 0.5 : concat [ [ell 255 glass (bx + q * s * 0.45 * fl) (by - s * 0.2) (s * 0.85 * fl) (s * 0.9), ell 255 glass (bx + q * s * 0.36 * fl) (by + s * 0.4) (s * 0.6 * fl) (s * 0.6)] | q <- [-1, 1] ]
  ++ [ seg 255 3 night bx (by - s * 0.4) bx (by + s * 0.5) ]     -- 画面より手前（z = 0.22）にいる蝶
  where
    (a, b, d) = (scrW / 2, scrH / 2, -deep)
    two p = let (u, v, _) = toP p in (u, v)
    (fx, fy0) = two (-a, -b, d)
    (gx1, fy1) = two (a, b, d)
    (sunX, sunY) = two (0.1, 0.02, -3)
    quad ps c = polyA 255 c (map two ps)
    ln al wt c p q = let { (x1, y1) = two p; (x2, y2) = two q } in seg al wt c x1 y1 x2 y2
    (bx, by, bt) = toP (0.12 * sin (tm wd * 0.5), 0.02 + 0.05 * sin (tm wd * 0.9), 0.22)
    s = h * 0.075 * bt
    fl = 0.4 + 0.6 * d2f (abs (sin (tm wd * 5)))

-- ---------- やってみよう ----------
-- 1. マウスを左右に動かそう。奥の鉢と手前の鉢、大きくずれるのはどちら？ 画面より手前の蝶は、どちらへ動く？
-- 2. T で追いかけを切ろう。同じ絵なのに、奥行きの感じはどう変わる？
-- 3. ↑↓ で画面に近づこう。見える四角すいは広くなる？ せまくなる？
-- 4. ★ things に鉢を足そう。z を正の数（0.2 など）にすると、どう見える？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("画面の板の上の点は、目がどこにあっても動かない", all2 (\e (px, py, _) -> let (a, b, _) = onScreen (px, py, 0) e in near a px 1e-12 && near b py 1e-12))
  , ("描く所は、目と物を結ぶ直線と画面の板の交点（3 点が一直線）", all2 (\e@(ex, ey, ez) p@(px, py, pz) -> let { (a, b, _) = onScreen p e; (u0, u1, u2) = (px - ex, py - ey, pz - ez); (v0, v1, v2) = (a - ex, b - ey, -ez) } in near (u1 * v2 - u2 * v1) 0 1e-9 && near (u2 * v0 - u0 * v2) 0 1e-9))
  , ("見える四角すいで計算しても、同じ所になる", all2 (\e p -> let { (a, b, _) = onScreen p e; (c, d) = viaFrustum p e } in near a c 1e-9 && near b d 1e-9))
  , ("目が正面なら四角すいは左右対称。右へ寄ると、左へ広がる", near (fL f0) (-(fR f0)) 1e-9 && near (fB f0) (-(fT f0)) 1e-9 && abs (fL f1) > abs (fR f1) && near (fR f1 - fL f1) (fR f0 - fL f0) 1e-9)
  , ("目が右へ動くと、奥のものほど大きく右へ、画面より手前のものは左へずれて描かれる", mv (-0.8) > mv (-0.2) && mv (-0.2) > 0 && mv 0 == 0 && mv 0.2 < 0 && near (mv (-0.8)) 0.05 1e-12)
  , ("追いかけている人の絵のずれは 0。となりの人には、画面の外の点だけがずれる", all2 (\e p -> seenError p e e == 0) && seenError (0.1, 0, -0.7) (eyeAt 0) (eyeAt 1) > 1e-3 && near (seenError (0.1, 0, 0) (eyeAt 0) (eyeAt 1)) 0 1e-12) ]
  where
    eps = withSeed 115 (replicateR 40 (do { a <- rndRange (-0.5) 0.5; b <- rndRange (-0.3) 0.3; c <- rndRange 0.5 1.2; d <- rndRange (-0.4) 0.4; e <- rndRange (-0.3) 0.3; f <- rndRange (-0.9) 0.3; pure ((a, b, c), (d, e, f)) }))
    all2 f = and [ f e p | (e, p) <- eps ]
    eyeAt i = maybe (0, 0, 1) fst (listToMaybe (drop i eps))
    f0 = frustum (0, 0, 0.8) 0.1
    f1 = frustum (0.2, 0, 0.8) 0.1
    mv z = let (a, _, _) = onScreen (0, 0, z) (0.1, 0, 0.8) in a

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
-- ---- 絵の道具：温室・鉢植え・人・手
glassHouse :: Float -> Float -> Float -> Float -> Float -> Picture       -- 夕空、遠くの木、温室の骨組み、床（fl = 床の高さ 0〜1）
glassHouse x y w h fl = Pictures (
  [ gradBox x y w (gy - y) (104, 82, 138) (246, 172, 120), softDot (x + w * 0.72) (y + h * fl * 0.72) (h * 0.5) (255, 220, 150) 0.75 ]
  ++ [ under c gy [ (x + w * u, gy - h * d2f (0.2 - 0.055 * q + 0.05 * sin (v * (6 + 5 * q) + q * 2) + 0.02 * sin (v * 41 + q))) | i <- [0 .. 50 :: Int], let { u = i2f i / 50; v = f2d u } ]
     | (q, c) <- [(0, (150, 112, 134)), (1, (104, 92, 104)), (2, (70, 82, 74))] ]
  ++ [ houseBars x y w h fl ]
  ++ [ seg 60 1 (255, 236, 190) (bar i + 3) y (bar i + 3) gy | i <- [0 .. 6] ]
  ++ [ gradBox x gy w (y + h - gy) (142, 92, 78) (82, 58, 72) ]
  ++ [ seg 90 1.5 (60, 44, 60) x yy (x + w) yy | i <- [1 .. 5], let yy = gy + (y + h - gy) * i * i / 36 ]
  ++ [ seg 90 1.5 (60, 44, 60) (x + w / 2 + i * w * 0.07) gy (x + w / 2 + i * w * 0.2) (y + h) | i <- [-8 .. 8] ])
  where gy = y + h * fl
        bar i = x + w * i / 6

houseBars :: Float -> Float -> Float -> Float -> Float -> Picture        -- 温室の骨組みだけ
houseBars x y w h fl = Pictures (seg 255 3 c x (y + h * fl * 0.42) (x + w) (y + h * fl * 0.42) : [ seg 255 4 c (x + w * i / 6) y (x + w * i / 6) (y + h * fl) | i <- [0 .. 6] ])
  where c = (66, 54, 74)

potPlant :: Float -> Float -> Float -> Int -> Double -> Picture          -- 鉢植え。(x, y) = 鉢の底のまん中、s = 高さ。kind 0 = 広い葉、1 = 細い葉、2 = 花
potPlant x y s kind sway = Pictures (ell 70 (20, 14, 30) x y (pw * 1.3) (s * 0.07) : concatMap leaf [0 .. 6]
  ++ [ polyA 255 terra [(x - pw / 2, ty), (x + pw / 2, ty), (x + pw * 0.36, y), (x - pw * 0.36, y)]
     , roundA 255 (mixCol terra (255, 220, 180) 0.25) (s * 0.015) (x - pw * 0.56) (ty - s * 0.03) (pw * 1.12) (s * 0.075)
     , polyA 60 (90, 40, 40) [(x + pw * 0.1, ty + s * 0.045), (x + pw / 2, ty + s * 0.045), (x + pw * 0.36, y), (x + pw * 0.12, y)] ])
  where
    pw = s * 0.36
    ty = y - s * 0.3
    leaf i =
      let u = (i2d i - 3) / 3
          a = u * 0.95 + sway * (1 - 0.4 * abs u)
          len = s * d2f (0.68 - 0.16 * abs u + 0.05 * sin (i2d i * 2.7))
          (tx, tt) = (x + d2f (sin a) * len, ty - d2f (cos a) * len)
          c = mixCol moss (if odd (i :: Int) then (92, 140, 96) else (196, 206, 116)) 0.4
      in [ lineP (max 1.5 (s * 0.014)) (mixCol moss (40, 60, 50) 0.4) (bez (if s < 100 then 5 else 9) (x, ty) (x, ty - len * 0.3) (x + d2f (sin (a * 0.4)) * len * 0.55, ty - len * 0.55) (tx, tt))
         , turnAt tx tt a [ if kind == 1 then ell 255 c 0 (s * 0.1) (s * 0.055) (s * 0.36) else ell 255 c 0 (s * 0.05) (s * 0.15) (s * 0.25) ] ]
         ++ (if kind == 2 then flower tx tt s (if odd i then glass else terra) else [])

flower :: Float -> Float -> Float -> RGB -> [Picture]                    -- 5 枚の花びら
flower x y s c = [ dotA 255 c (x + d2f (cos (k * 1.257)) * s * 0.04) (y + d2f (sin (k * 1.257)) * s * 0.04) (s * 0.055) | k <- [0 .. 4] ] ++ [ dotA 255 (255, 246, 214) x y (s * 0.04) ]
topWalker :: Float -> Float -> Double -> Float -> RGB -> Bool -> Picture -- 上から見た人。a = 向き（右が 0）、gear = 頭にかぶる表示
topWalker x y a s c gear = turnAt x y a (
  [ ell 70 (10, 8, 20) (-s * 0.04) (s * 0.06) (s * 0.62) (s * 1.05), ell 255 (mixCol c night 0.25) 0 0 (s * 0.46) s, dotA 255 (mixCol c (255, 240, 210) 0.35) (s * 0.03) 0 (s * 0.5) ]
  ++ [ if gear then roundA 255 ink (s * 0.06) (s * 0.16) (-s * 0.2) (s * 0.16) (s * 0.4) else fanA 255 (mixCol c night 0.55) (0, 0) (arcPts 0 0 (s * 0.5) (s * 0.5) (pi / 2) (3 * pi / 2)) ])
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
