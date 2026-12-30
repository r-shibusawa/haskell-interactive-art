-- ============================================
-- 00 現実から仮想まで ─ つまみ 1 本で、現実の温室 → 現実に足す → 仮想に現実を残す → ぜんぶ仮想、と行き来する。
-- 何を「重ね」、何を「置きかえる」か。足すだけなら部屋は見えたまま。置きかえるほど、本物の机や段が見えなくなる。
-- 重ね方は 2 つ：映像を置きかえる（黒も出せる）、光を足す（すき通ったガラスに映す。黒や影は出せない）。
-- 部品の順番と面積の割合は、この教材で決めた模型。
-- ← → つまみ　O 重ね方　B 境界の線　クリック つまみを動かす　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Monad (when)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

data Layer = Layer { lName :: String, lPos, lShare :: !Double, lKind :: String }

layers :: [Layer]                             -- ★ 名前、つまみのどこで変わるか、画面に占める割合、足す・置きかえる
layers =
  [ Layer "flower name tags" 0.12 0.04 "add", Layer "glowing butterflies" 0.24 0.04 "add", Layer "plants > crystal trees" 0.42 0.18 "replace", Layer "sky, woods > sea of stars" 0.56 0.38 "replace"
  , Layer "floor, desk > water" 0.7 0.24 "replace", Layer "window frame > nothing" 0.8 0.06 "replace", Layer "own hand > hand of light" 0.9 0.06 "replace" ]

zones :: [(String, Double)]
zones = [("Reality", 0), ("Add to reality", 0.08), ("Virtual, some reality kept", 0.49), ("All virtual", 0.94)]

nearM :: Double
nearM = 1.2                                   -- ★ 本物の机にこの距離 [m] まで近づいたら、境界の線を出す

amount :: Int -> Double -> Double             -- 部品 i が仮想になった割合
amount i u
  | u <= 0 = 0
  | u >= 1 = 1
  | otherwise = smooth01 ((u - maybe 0 lPos (listToMaybe (drop i layers))) / 0.1 + 0.5)

share :: Double -> Double                     -- 画面のうち、仮想の割合
share u = sumOf [ lShare l * amount i u | (i, l) <- ixs layers ]

zoneOf :: Double -> Int
zoneOf u = foldl' (\z (i, (_, q)) -> if u >= q then i else z) 0 (ixs zones)

blend :: [Double] -> [Double] -> Double -> Bool -> [Double]     -- 光を足す（add）／置きかえる
blend real virt a add = zipWith (\r v -> if add then min 255 (r + a * v) else r * (1 - a) + a * v) real virt

warn :: Double -> Double                      -- 境界の線の濃さ。遠ければ 0
warn d = smooth01 ((nearM - d) / 0.6)

deskDist :: Double -> Double                  -- 本物の机までの距離（自動の利用者）
deskDist t = 1.15 - 0.85 * sin (t * 0.7)

data World = World { mixU :: !Double, addLight, border :: !Bool, clock, tm :: !Double, auto :: !Bool }

start00 :: World
start00 = World 0 False True 4 0 True

main :: IO ()
main = runSketch (sketch "115-00 From reality to virtual" start00)
  { skBack = col night
  , skStart = \_ -> printSelfTest selfTest >> pure start00
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = onEvent }

step :: Double -> World -> World
step dt w0
  | auto w = w { clock = c, mixU = 0.5 - 0.5 * cos (2 * pi * c / 30), addLight = odd (floorI (c / 30)) }
  | otherwise = w
  where w = w0 { tm = tm w0 + dt }
        c = clock w0 + dt

onEvent :: Env -> Event -> World -> IO World
onEvent env ev w = case ev of
  EventMotion p | envDown env -> pure (grab (mouseXY env p))
  _ -> case clickOf env ev of
    Just p -> pure (grab p)
    Nothing -> case keyOf ev of
      Ch 's' -> saveSvg "reality_continuum" env (scene env w) >> pure w
      Ch 'a' -> pure w { auto = not (auto w) }
      Ch 'r' -> pure start00
      ArrL -> pure m { mixU = max 0 (mixU w - 0.05) }
      ArrR -> pure m { mixU = min 1 (mixU w + 0.05) }
      Ch 'o' -> pure m { addLight = not (addLight w) }
      Ch 'b' -> pure m { border = not (border w) }
      _ -> pure w
  where
    m = w { auto = False }
    grab (mx, my) = if my > envH env - 124 && mx > 30 && mx < 50 + envW env * 0.6 then m { mixU = clampv (f2d ((mx - 40) / (envW env * 0.6))) 0 1 } else w

scene :: Env -> World -> Picture
scene env wd = view env (
  [ houseBg env, hudTitle env "From reality to virtual" "LEFT RIGHT slider   O way of layering   B boundary lines   click: move the slider   A auto   R restart   S save"
  , clipBox x y w h 16 (room wd x y w h), frameP x y w h
  , tag (x + 14) (y + 14) 420 (if am 4 > 0.5 && not (border wd) && not add then badc else ink)
      (if add then "only light is added: the real desk stays visible" else if am 4 > 0.5 then (if border wd then "real desk hidden: lines appear when near" else "real desk hidden, and no lines!") else "the real desk is visible") ]
  -- ---- つまみ
  ++ [ Pictures (roundA (if i == z then 255 else 90) (mixCol moss dusk (i2d i / 3)) 4 (a + 1) sy (b - a - 2) 14
                 : [ say nm (max (x + half) (min (x + w - half) ((a + b) / 2))) (sy - 10) ink 16 C | i == z, let { nm = if i == 3 && add then "clear glass never becomes all virtual" else s; half = textW nm 16 / 2 } ])
     | (i, ((s, q), e)) <- ixs (zip zones (map snd (drop 1 zones) ++ [1])), let { a = x + w * d2f q; b = x + w * d2f e } ]
  ++ [ dotA 255 glass kx (sy + 7) 26, dotA 255 night kx (sy + 7) 10, say "only real" x (sy + 36) dimc 14 L, say "only virtual" (x + w) (sy + 36) dimc 14 R
  -- ---- 右：部品の表
     , say ((if add then "virtual light laid over: " else "virtual part of the view: ") ++ fmtN (share u * 100) 0 ++ " %") rx 108 ink 17 L, hbar rx 118 rw 10 (share u) dusk ]
  ++ [ Pictures [say (lName l) rx yy (if am i > 0.5 then dusk else ink) 14 L, say (lKind l) (rx + rw) yy c 14 R, hbar rx (yy + 7) rw 6 (am i) c] | (i, l) <- ixs layers, let { yy = 156 + 34 * i2f i; c = if i < 2 then moss else terra } ]
  ++ [ say ("Layering: " ++ (if add then "add light (clear glass)" else "replace the video (camera, screen)")) rx y1 glass 14 L ]
  ++ concat [ [cell 0 yb real, cell 1 yb v, cell 2 yb (blend real v 1 add), say (if add then "+" else "<") (rx + sw * 1.27) (yb + sw * 0.4) ink 16 C, say "=" (rx + sw * 2.82) (yb + sw * 0.4) ink 16 C, say nm (rx + sw * 4.25) (yb + sw * 0.4) dimc 14 L]
            | (k, (nm, v)) <- ixs [("white flower", [235, 235, 235]), ("black stone", [18, 16, 22])], let yb = y1 + 14 + i2f k * (sw * 0.62 + 24) ]
  ++ [ sayBox (if add then "Adding light can never darken. The black stone disappears." else "Replacing can show black, but reality is then seen through a camera.") rx (y1 + 22 + 2 * (sw * 0.62 + 24)) rw dimc
     , autoBadge env (auto wd), drawSelfTest env ])
  where
    (x, y, w, h) = (40, 88, envW env * 0.6, envH env - 214)
    u = mixU wd
    add = addLight wd
    am i = amount i u
    sy = y + h + 42
    z = zoneOf u
    kx = x + w * d2f u
    rx = x + w + 36
    rw = envW env - rx - 36
    y1 = 156 + 34 * 7 + 10
    real = [226, 150, 110]
    sw = min 58 (rw / 7)
    cell n yb c = Pictures [ roundA 255 (rgbOf c) 6 (rx + n * sw * 1.55) yb sw (sw * 0.62), frameR 1 linec 6 (rx + n * sw * 1.55) yb sw (sw * 0.62) ]
    rgbOf c = (d2f (at' c 0 0), d2f (at' c 1 0), d2f (at' c 2 0))

-- 絵の全部の色の透明度に k をかける。add = 光を足す感じ（色を明るさ × あざやかな色に分けて、暗い色ほどすき通らせる。黒は消える）
fade :: Bool -> Float -> [Picture] -> Picture
fade add k = Pictures . map go
  where
    go p = case p of
      Color c q -> Color (dim c) (go q)
      Translate a b q -> Translate a b (go q)
      Rotate a q -> Rotate a (go q)
      Scale a b q -> Scale a b (go q)
      Pictures qs -> Pictures (map go qs)
      q -> q
    dim c = let { (r, g, b, a) = rgbaOfColor c; m = max r (max g b) } in
      if not add then makeColor r g b (a * k) else if m < 0.01 then makeColor 0 0 0 0 else makeColor (r / m) (g / m) (b / m) (a * k * m)

room :: World -> Float -> Float -> Float -> Float -> [Picture]
room wd x y w h =
  [ glassHouse x y w h 0.6, desk 255 (150, 104, 78) (92, 62, 60) ]
  ++ [ fade False (if add then 1 else 1 - d2f (am 2)) [potPlant (x + w * px) (y + h * py) (h * ph) k (0.03 * sin (t + i2d i))] | am 2 < 0.99 || add, (i, (px, py, ph, k)) <- ixs pots ]
  ++ put (am 3) (gradBox x y w (gy - y) (18, 22, 62) (64, 66, 138) : stars ++ [softDot (x + w * 0.3) (y + h * 0.2) (h * 0.2) (190, 180, 255) 0.7, dotA 255 (236, 230, 255) (x + w * 0.3) (y + h * 0.2) (h * 0.1)]
       ++ [ under c gy [ (x + w * i2f i / 30, gy - h * d2f (0.13 - 0.06 * q + 0.05 * abs (sin (i2d i * (0.7 + 0.4 * q) + q)))) | i <- [0 .. 30 :: Int] ] | (q, c) <- [(0, (70, 74, 150)), (1, (48, 54, 118))] ])
  ++ [ fade False (d2f (am 3 * (1 - am 5))) [houseBars x y w h 0.6] | am 5 < 0.99, am 3 > 0.01 ]
  ++ put (am 4) (gradBox x gy w (y + h - gy) (74, 92, 170) (24, 30, 78)
       : [ seg (40 + 70 * v) (1 + 2 * v) (170, 200, 255) (cx - d) yy (cx + d) yy | i <- [0 .. 25 :: Int], let { v = i2f i / 26; yy = gy + (y + h - gy) * v * v; cx = x + w * d2f (0.5 + 0.42 * sin (i2d i * 2.4 + t * 0.15)); d = w * 0.12 * (0.4 + v) } ])
  ++ concat [ put (am 2) (crystal i (x + w * px) (y + h * py) (h * ph)) | am 2 > 0.01, (i, (px, py, ph, _)) <- ixs pots ]
  ++ put (am 1) (concatMap butterfly [0 .. 4])
  ++ put (am 0) (concat [ nameTag s (x + w * px) (y + h * (py - ph) - 26) | (s, (px, py, ph, _)) <- zip ["broadleaf: water in 2 days", "grass: likes shade", "flower: 3 buds"] pots ])
  -- ---- 境界の線：本物の机が見えなくなっているのに近づいたら
  ++ [ fade False (d2f k) (desk 60 badc badc : [ seg 255 1 badc (dx + dw * i / 4) (dy - 38 * ds) (dx + dw * i / 4) (dy + 46 * ds) | i <- [-4 .. 4] ] ++ [say ("real desk: " ++ fmtN dist 1 ++ " m") dx (dy - 72 * ds) ink 15 C]) | k > 0.02 ]
  ++ [ handIcon hx hy (h * 0.19) (-0.25) (mixCol (226, 176, 146) (150, 220, 255) (if add then 0 else am 6)) 0.1 ]
  ++ put (am 6) [softDot hx hy (h * 0.2) (130, 210, 255) 0.7]
  where
    t = tm wd
    add = addLight wd
    am i = amount i (mixU wd)
    put :: Double -> [Picture] -> [Picture]
    put a ps = [ fade add (d2f (if add then a * 0.42 else a)) ps | a >= 0.01 ]
    gy = y + h * 0.6
    pots = [(0.14, 0.8, 0.44, 0), (0.33, 0.73, 0.32, 1), (0.86, 0.8, 0.46, 2)]
    dist = deskDist t
    k = if border wd && not add then am 4 * warn dist else 0
    dx = x + w * 0.6
    ds = 0.75 + 0.45 * d2f (clampv (1.6 - dist) 0 1.4)
    dy = y + h * (0.8 + 0.1 * (ds - 0.75))
    dw = w * 0.17 * ds
    desk a fc lc =
      let ps = [(dx - dw, dy - 60 * ds), (dx + dw, dy - 60 * ds), (dx + dw * 1.12, dy - 38 * ds), (dx - dw * 1.12, dy - 38 * ds)]
      in Pictures (polyA a fc ps : lineP 3 lc (ps ++ take 1 ps) : [ seg 255 3 lc (dx + q * dw * 1.05) (dy - 38 * ds) (dx + q * dw * 1.05) (dy + 46 * ds) | q <- [-1, 1] ])
    hx = x + w * 0.44
    hy = y + h * 0.98 + 6 * d2f (sin t)
    stars = [ dotA (150 + 100 * d2f (sin (t * 0.8 + i2d i))) (230, 236, 255) (x + w * d2f a) (y + (gy - y) * d2f b) (d2f c) | (i, (a, b, c)) <- ixs starList ]
    crystal i px py s = softDot px (py - s * 0.5) (s * 0.7) (150, 180, 255) 0.5 : concat
      [ [Color (colA 190 (mixCol (120, 150, 240) (220, 180, 255) (i2d (q + i) / 9))) (Polygon ps), linePA 200 1 (230, 240, 255) (ps ++ take 1 ps)]
      | q <- [0 .. 6 :: Int], let { an = (i2f q - 3) * 0.3; len = s * (0.95 - 0.12 * abs (i2f q - 3)); (nx, ny) = (cos an * s * 0.05, sin an * s * 0.05); (mx, my) = (px + sin an * len * 0.7, py - cos an * len * 0.7)
                                  ; ps = [(px, py), (mx - nx, my - ny), (px + sin an * len, py - cos an * len), (mx + nx, my + ny)] } ]
    butterfly :: Int -> [Picture]
    butterfly i =
      let q = t * 0.35 + i2d i * 1.7
          bx = x + w * d2f (0.5 + 0.4 * sin (q * 0.8 + i2d i))
          by = y + h * d2f (0.36 + 0.16 * sin (q * 1.3 + 2 * i2d i))
          f = 0.35 + 0.65 * d2f (abs (sin (t * 5 + i2d i)))
          c = if odd i then glass else (170, 220, 255)
      in softDot bx by 34 glass 0.6 : concat [ [ell 255 c (bx + s * 9 * f) (by - 4) (17 * f) 18, ell 255 c (bx + s * 7 * f) (by + 8) (12 * f) 12] | s <- [-1, 1] ]
    nameTag s px0 py = let { tw = textW s 14 + 20; px = max (x + tw / 2 + 8) (min (x + w - tw / 2 - 8) px0) } in
      [ seg 255 1.5 glass px (py + 12) px (py + 32), roundA 220 (if add then (30, 24, 40) else night) 8 (px - tw / 2) (py - 14) tw 27, frameR 1.5 glass 8 (px - tw / 2) (py - 14) tw 27, say s px (py + 5) ink 14 C ]

starList :: [(Double, Double, Double)]        -- 星の位置と大きさ
starList = withSeed 7 (replicateR 90 (do { a <- rnd; b <- rnd; c <- rnd; d <- rnd; pure (a, b, 1 + 2.4 * c * d) }))

-- ---------- やってみよう ----------
-- 1. つまみを右へ動かし、「Add to reality」が「Virtual, some reality kept」に変わる所をさがそう。何が置きかわった？
-- 2. O で重ね方をかえよう。「add light」のとき、水晶の木はなぜうすく見える？ 黒い石はどうなる？
-- 3. B で境界の線を消そう。どんな場所で使うと、あぶない？
-- 4. ★ layers の順番を入れかえて、「手だけ本物、あとは仮想」の部屋を作ろう。どんなときに役立つ？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("部品の面積の割合を足すと 1", near (sumOf (map lShare layers)) 1 1e-9)
  , ("つまみ 0 で仮想 0 %、つまみ 1 で 100 %", share 0 == 0 && near (share 1) 1 1e-9)
  , ("つまみを右へ動かすと、仮想の割合は減らない", and (zipWith (\a b -> share b >= share a - 1e-12) us (drop 1 us)) && share 0.5 > 0.1 && share 0.5 < 0.9)
  , ("置きかえる：濃さ 0 なら現実のまま、1 なら仮想だけ。黒も出せる", same (blend real virt 0 False) real && same (blend real virt 1 False) virt && sumOf (blend real blk 1 False) == 0)
  , ("光を足す：どんな色を足しても暗くならない。黒を足しても変わらない", and [ v >= r && v <= 255 | a <- [0, 0.3, 1], q <- [virt, blk, [255, 0, 9]], (v, r) <- zip (blend real q a True) real ] && same (blend real blk 1 True) real)
  , ("区分は 現実 → 足す → 残す → 仮想 の順に 1 つずつ進む", take 1 zs == [0] && drop 200 zs == [3] && and (zipWith (\a b -> b - a == 0 || b - a == 1) zs (drop 1 zs)))
  , ("境界の線：1.2 m より遠いと 0、近づくほど濃い", warn nearM == 0 && warn 3 == 0 && warn 0.9 > 0 && warn 0.7 > warn 0.9 && warn 0.3 == 1) ]
  where
    us = [ i2d i / 200 | i <- [0 .. 200 :: Int] ]
    zs = map zoneOf us
    (real, virt, blk) = ([226, 150, 110], [40, 90, 200], [0, 0, 0])
    same a b = length a == length b && and (zipWith (\p q -> near p q 1e-9) a b)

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
handIcon :: Float -> Float -> Float -> Double -> RGB -> Float -> Picture -- 手（指は上向き、a だけ回す）。grab = にぎり具合 0〜1
handIcon x y s a c grab = turnAt x y a (map (part (s * 0.19) (mixCol c night 0.35)) lns ++ map (part (s * 0.15) c) lns ++ [ roundA 255 c (s * 0.2) (-s * 0.35) (-s * 0.2) (s * 0.7) (s * 0.56) ])
  where
    len = 1 - 0.6 * grab
    lns = ((-s * 0.26, s * 0.1), (-s * (0.32 + 0.2 * len), -s * 0.12)) : [ ((q * s * 0.17, -s * 0.12), (q * s * (0.17 + 0.05 * len), -s * (0.2 + len * (0.42 - 0.05 * abs (q + 0.2))))) | i <- [0 .. 3], let q = i - 1.5 ]
    part wt k ((x1, y1), (x2, y2)) = capSeg 255 wt k x1 y1 x2 y2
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
