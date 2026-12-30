-- ============================================
-- 02 端と角のボタン ─ カーソルは画面の端で止まる。だから端と角のボタンは、行きすぎても外れない。
-- 散らばりは、進む向きに SD σ、横向きに κσ。ボタンのどの辺からも 2.07 SD 以上はなれるように、できるだけ大きい σ（＝速い動き）を選ぶ。
-- 時間 = a + b·log₂(A/We + 1)、We = 4.133σ、A = めざす距離（端なら、わざと画面の外をめざしてよい）。
-- 宙に浮いた正方形をまっすぐ指すときは、ふつうのフィッツの式と同じ。端の使い方・κ・行きすぎの上限は、この教材で決めた模型。
-- Z 画面 / メニュー　← → ボタンの大きさ　↑↓ 行きすぎてよい長さ　クリック はじめの場所　A 自動　R はじめから　S 画像を保存（SVG）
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

cutA, slopeB, kappa, edgeSd, deskW, deskH :: Double
cutA = 0.05                                   -- ★ フィッツの式の a [秒]
slopeB = 0.16                                 -- ★ フィッツの式の b [秒/ビット]
kappa = 0.4                                   -- ★ κ：横向きの散らばり ÷ 進む向きの散らばり
edgeSd = 4.1327 / 2                           -- 辺から、何 SD はなれるか
deskW = 960                                   -- 画面の大きさ（この中の数で計算する）
deskH = 710

type P2 = (Double, Double)
type Side = (Double, Double, Double)          -- 辺 (nx, ny, c)：nx·x + ny·y ≤ c が内側

boxSides, openSides :: Double -> Double -> Double -> Double -> [Side]
boxSides x y w h = [(1, 0, x + w), (-1, 0, -x), (0, 1, y + h), (0, -1, -y)]             -- 四角を 4 つの辺で表す
openSides x y w h = [ s | (s, gone) <- zip (boxSides x y w h) [x + w >= deskW, x <= 0, y + h >= deskH, y <= 0], not gone ]   -- 画面の端にくっついた辺は、なくなる

-- いちばん速い動き：A/We の最小、めざす距離、標準偏差、向き、時間
data Plan = Plan { ratio, aim, sdP :: !Double, dirP :: !P2, tP :: !Double }

plan :: [Side] -> P2 -> P2 -> Double -> Plan
plan sides (fx, fy) (gx', gy') over = best { tP = cutA + slopeB * logBase 2 (ratio best + 1) }
  where
    (dx, dy) = (gx' - fx, gy' - fy)
    d = max 1e-9 (sqrt (dx * dx + dy * dy))
    (ux, uy) = (dx / d, dy / d)
    best = foldl' try' (Plan 1e9 d 0 (ux, uy) 0) [0 .. 120 :: Int]
    try' b i =
      let a = d + over * i2d i / 120
          (px, py) = (fx + ux * a, fy + uy * a)
          sd = foldl' min 1e9 [ (c - nx * px - ny * py) / (edgeSd * hypot (nx * ux + ny * uy) (kappa * (ny * ux - nx * uy))) | (nx, ny, c) <- sides ]
          r = a / (2 * edgeSd * sd)
      in if sd > 0 && r < ratio b - 1e-9 then Plan r a sd (ux, uy) 0 else b

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

shots :: Plan -> P2 -> Int -> Int -> [P2]     -- 合成の n 回の着いた所（画面の外へは出ない）
shots p (fx, fy) n seed = withSeed (1200 + seed) (replicateR n one)
  where
    (ux, uy) = dirP p
    one = do
      !v <- fmap (\z -> aim p + sdP p * z) randn
      !s <- fmap (\z -> kappa * sdP p * z) randn
      let { !x = clampv (fx + ux * v - uy * s) 0 deskW; !y = clampv (fy + uy * v + ux * s) 0 deskH }
      pure (x, y)

spots :: Double -> [(String, Double, Double, RGB)]    -- 「角の近く」は、端から 8 だけはなれている
spots w = [("in the open", 700, 170, shu), ("top edge", 457 + 23 - w / 2, 0, aoi), ("right edge", deskW - w, 560, aoi), ("corner", 0, deskH - w, okc), ("near a corner", deskW - w - 8, 8, kin)]

outside :: Double -> Double -> Double -> P2 -> Bool
outside w x y (px, py) = px < x - 1e-9 || px > x + w + 1e-9 || py < y - 1e-9 || py > y + w + 1e-9

menus :: Double -> Double -> Double -> ([Plan], [Plan])   -- 8 つの項目：縦のメニュー（1 行の高さ row）と、丸いメニュー（内側の半径 r0）
menus row r0 over = ([ plan (boxSides (-90) (k * row) 180 row) (0, 0) (0, (k + 0.5) * row) 0 | k <- [0 .. 7] ], [ plan (wedge a) (0, 0) (cos a * (r0 + 4), sin a * (r0 + 4)) over | k <- [0 .. 7], let a = k * pi / 4 ])
  where wedge a = (-cos a, -sin a, -r0) : [ (-(q * sin e), q * cos e, 0) | q <- [1, -1], let e = a + q * pi / 8 ]

data Item = Item { nameI :: String, xI, yI :: !Double, colI :: !RGB, real, free :: !Plan, dots :: [P2], miss :: !Double }

data World = World { wide, over :: !Double, menu :: !Bool, from :: !P2, clock :: !Double, demo :: !Int, items :: [Item], pies :: ([Plan], [Plan]), auto :: !Bool }

start02 :: World
start02 = renew (World 46 240 False (480, 430) 0 0 [] ([], []) True)

renew :: World -> World
renew w0 = w0 { clock = 0, pies = menus 30 26 (over w0), items = [ item i s | (i, s) <- ixs (spots w) ] }
  where
    w = wide w0
    item i (nm, x, y, c) = Item nm x y c r (plan (boxSides x y w w) (from w0) mid (over w0)) ds (i2d (length (filter (outside w x y) ds)) / 120)
      where { mid = (x + w / 2, y + w / 2); r = plan (openSides x y w w) (from w0) mid (over w0); ds = shots r (from w0) 120 i }

main :: IO ()
main = runSketch (sketch "112-02 Edges and corners" start02)
  { skBack = col kami
  , skStart = \_ -> printSelfTest selfTest >> pure start02
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "edges_and_corners" env (scene env w) >> pure w
      k -> pure (onEvent env ev k w) }

step :: Double -> World -> World
step dt w0
  | auto w && clock w > 9 = let q = (demo w + 1) `mod` 4 in renew w { demo = q, menu = odd q, from = if q == 2 then (250, 520) else (480, 430), wide = if q == 2 then 30 else 46 }
  | otherwise = w
  where w = w0 { clock = clock w0 + dt }

deskAt :: Env -> (Float, Float, Float)        -- 画面の絵の左上と倍率
deskAt env = (40 + (w - d2f deskW * k) / 2, 96, k)
  where { w = envW env * 0.64; k = min (w / d2f deskW) ((envH env - 134 - 60) / d2f deskH) }

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w
  | Just (mx, my) <- clickOf env ev =
      let { (x, y, s) = deskAt env; px = f2d ((mx - x) / s); py = f2d ((my - y) / s) }
      in if not (menu w) && px > 120 && px < deskW - 120 && py > 120 && py < deskH - 100 then hand w { from = (px, py) } else w
  | otherwise = case k of
      Ch 'a' -> w { auto = not (auto w) }
      Ch 'r' -> start02
      Ch 'z' -> hand w { menu = not (menu w) }
      ArrL -> hand w { wide = max 16 (wide w - 6) }
      ArrR -> hand w { wide = min 76 (wide w + 6) }
      ArrU -> hand w { over = min 480 (over w + 60) }
      ArrD -> hand w { over = max 0 (over w - 60) }
      _ -> w
  where hand v = renew v { auto = False }

scene :: Env -> World -> Picture
scene env w = view env
  [ kamiBg env, hudTitle env "Buttons on edges and in corners" "Z desk / menus   LEFT RIGHT button size   UP DOWN allowed overshoot   click starting point   A auto   R restart   S save"
  , if menu w then menuScene w 40 92 wd (envH env - 134) else deskScene env w
  , side w (40 + wd + 24) 92 (envW env - wd - 104) (envH env - 134), autoBadge env (auto w), drawSelfTest env ]
  where wd = envW env * 0.64

deskScene :: Env -> World -> Picture
deskScene env w = Pictures (
  [ roundA 26 ink 4 (x + 4) (y + 8) (d2f deskW * k) (d2f deskH * k), rectSF 3 ink panelc 3 x y (d2f deskW * k) (d2f deskH * k) ]
  ++ map one (items w)
  ++ [ dotA 255 ink (px (fst (from w))) (py (snd (from w))) 12, say "start" (px (fst (from w)) - 12) (py (snd (from w)) + 5) dimc 14 R ]
  ++ [ cursorIcon (px ex) (py ey) 22 ink (u >= 1)
     | q : _ <- [drop (floorI (clock w / 0.9) `mod` 5) (items w)]
     , let { u = clampv ((clock w - 0.9 * i2d (floorI (clock w / 0.9)) - 0.1) / tP (real q)) 0 1; s = aim (real q) * minJerk u; (ux, uy) = dirP (real q); (fx, fy) = from w; land = at' (dots q) (floorI (clock w / 4.5) `mod` 120) (0, 0)
           ; (ex, ey) = if u >= 1 then land else (clampv (fx + ux * s) 0 deskW, clampv (fy + uy * s) 0 deskH) } ]
  ++ [ sayFit ("dots = 120 synthetic landings; an overshoot stops at the edge of the screen. All buttons have the same size (" ++ fmtN (wide w) 0 ++ ")") x (py deskH + 28) dimc 14 L (d2f deskW * k) ])
  where
    (x, y, k) = deskAt env
    px v = x + d2f v * k
    py v = y + d2f v * k
    ww = d2f (wide w) * k
    one q = Pictures (
      [ btn (px (xI q)) (py (yI q)) ww ww "" (colI q) False 14, roundA 60 (colI q) 4 (px (xI q)) (py (yI q)) ww ww
      , say (nameI q) (max (x + 50) (min (x + d2f deskW * k - 58) (px (xI q + wide w / 2)))) (py (yI q) + (if yI q < 60 then ww + 20 else -10)) ink 14 C
      , seg 70 1.5 (colI q) (px (fst (from w))) (py (snd (from w))) (px (clampv (xI q + wide w / 2) 0 deskW)) (py (yI q + wide w / 2)) ]
      ++ [ dotA 150 (if outside (wide w) (xI q) (yI q) p then badc else colI q) (px (fst p)) (py (snd p)) 5 | p <- take (floorI (clock w * 22)) (dots q) ])

menuNames :: [String]
menuNames = ["copy", "paste", "cut", "undo", "find", "name", "mark", "delete"]

menuScene :: World -> Float -> Float -> Float -> Float -> Picture
menuScene w x y wd h = Pictures (
  [ frameBox x y wd h "two menus with 8 items" ]
  ++ [ Pictures [ rectSF 1 linec (tint i) 2 (cx - 90 * k) (cy + i2f i * row) (180 * k) row, say nm (cx - 74 * k) (cy + (i2f i + 0.65) * row) (tone i) 15 L, say (fmtN (tP p) 2 ++ " s") (cx + 80 * k) (cy + (i2f i + 0.65) * row) dimc 14 R ]
     | (i, (nm, p)) <- ixs (zip menuNames ls) ]
  ++ [ dotA 255 ink cx cy 10, cursorIcon cx (cy + d2f (aimOf ls * minJerk u) * k) 22 ink (u >= 1), say "menu list" cx (cy - 18) ink 16 C ]
  ++ [ Pictures [ pieA 255 (tint i) qx qy (rr * 2) (a - pi / 8) (a + pi / 8), lineP 1.5 linec ((qx, qy) : arcPts qx qy (rr * 2) (rr * 2) (a - pi / 8) (a + pi / 8) ++ [(qx, qy)])
                , say nm tx (ty + 2) (tone i) 15 C, say (fmtN (tP p) 2 ++ " s") tx (ty + 20) dimc 14 C ]
     | (i, (nm, p)) <- ixs (zip menuNames ps), let { a = i2d i * pi / 4 - pi / 2; tx = qx + rr * 0.7 * d2f (cos a); ty = qy + rr * 0.7 * d2f (sin a) } ]
  ++ [ dotA 255 kami qx qy (52 * k), ringAt 255 1.5 linec qx qy (52 * k)
     , let { a = i2d it * pi / 4 - pi / 2; v = min (d2f (aimOf ps) * k) (rr * 0.95) * d2f (minJerk u) } in cursorIcon (qx + v * d2f (cos a)) (qy + v * d2f (sin a)) 22 ink (u >= 1)
     , say "pie menu (only the direction matters)" qx (qy - rr - 14) ink 16 C ])
  where
    (ls, ps) = pies w
    (cx, cy) = (x + wd * 0.25, y + h * 0.16)
    row = 30 * min 1.5 (h / 400)
    k = row / 30
    it = floorI (clock w) `mod` 8
    u = clampv ((clock w - i2d (floorI (clock w))) / 0.6) 0 1
    (qx, qy) = (x + wd * 0.73, y + h * 0.5)
    rr = min (wd * 0.23) (h * 0.38)
    aimOf v = maybe 0 aim (listToMaybe (drop it v))
    tint i = if i == it then (253, 226, 216) else panelc
    tone i = if i == it then shu else ink

side :: World -> Float -> Float -> Float -> Float -> Picture
side w x y wd h = Pictures (panelBox x y wd h : if menu w then menuPart else deskPart)
  where
    (bx, bw, q) = (x + 18, wd - 36, y + 28)
    menuPart = [ say "time for each item [s]" bx q ink 16 L ]
      ++ [ Pictures [ say (show (i + 1)) bx (yy + 20) dimc 14 L, hbar (bx + 22) (yy + 4) (bw - 80) 10 (a / top) aoi, hbar (bx + 22) (yy + 18) (bw - 80) 10 (b / top) shu, say (fmtN a 2) (bx + bw) (yy + 13) aoi 14 R, say (fmtN b 2) (bx + bw) (yy + 29) shu 14 R ]
         | (i, (a, b)) <- ixs (zip as bs), let yy = q + 16 + i2f i * lm ]
      ++ [ sayFit ("mean: list " ++ fmtN (meanOf as) 2 ++ ", pie " ++ fmtN (meanOf bs) 2 ++ " s") bx (q + 42 + 8 * lm) ink 16 L bw
         , sayBox "In the pie every item is equally near, and you may overshoot. But the top of the list is even nearer: for one favourite item, a list is not worse." bx (q + 72 + 8 * lm) bw dimc ]
      where { as = map tP (fst (pies w)); bs = map tP (snd (pies w)); top = maxOf (as ++ bs); lm = min 44 ((h - 210) / 8) }
    deskPart = [ sayFit "time [s]: if in the open -> as it is" bx q ink 15 L bw ]
      ++ [ Pictures [ say (nameI r) bx (yy + 17) (colI r) 15 L, say ("missed " ++ fmtN (miss r * 100) 0 ++ " %") (bx + bw) (yy + 17) dimc 14 R, hbar bx (yy + 25) (bw - 50) 9 (tP (free r) / top) namari, hbar bx (yy + 38) (bw - 50) 11 (tP (real r) / top) (colI r)
                    , say (fmtN (tP (free r)) 2) (bx + bw) (yy + 34) dimc 14 R, say (fmtN (tP (real r)) 2) (bx + bw) (yy + 50) ink 14 R ]
         | (i, r) <- ixs (items w), let yy = q + 16 + i2f i * ld ]
      ++ [ sayBox "The top edge helps when you move straight up. Coming at a slant, you slide along the edge and miss. A corner catches you from any direction. Being only 8 away from the edge (near a corner) gains nothing." bx (q + 38 + 5 * ld) bw dimc ]
      where { top = maxOf (map (tP . free) (items w)); ld = min 74 ((h - 190) / 5) }

-- ---------- やってみよう ----------
-- 1. はじめの場所をクリックで動かそう。「上の端」（top edge）が速くなるのは、どこから来るとき？
-- 2. ↑↓ で行きすぎてよい長さを 0 にすると、端の得はどれだけ残る？
-- 3. Z でメニューを見よう。いつも同じ 1 つを選ぶ人には、どちらがよい？
-- 4. ★ kappa（横向きの散らばり）を 1 にすると、何が変わる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("宙に浮いた正方形をまっすぐ指す時間は、フィッツの式と同じ", and [ near (tP (plan (boxSides (100 + d - w / 2) (300 - w / 2) w w) (100, 300) (100 + d, 300) 300)) (cutA + slopeB * logBase 2 (d / w + 1)) 1e-9 | (d, w) <- [(300, 40), (200, 16), (440, 70)] ])
  , ("端や角にくっつけて、遅くなることはない（どこから来ても）", all (\(_, a, b) -> a <= b + 1e-12) grid)
  , ("角は、試した 40 か所のどこから来ても、宙より速い", and [ a <= b - 0.02 | (True, a, b) <- grid ] && length [ () | (True, _, _) <- grid ] == 120)
  , ("角へ、いくら行きすぎてよくても、時間は 0 や a にはならない（下の限りは a + b·log₂(1.5) 以上）", lim >= 0.5 && near (tP far) (cutA + slopeB * logBase 2 (lim + 1)) 0.002 && tP far > cutA + slopeB * logBase 2 1.5 - 1e-9)
  , ("端の得は、ななめから来ると小さくなる", g0 > 0.1 && gain 700 0 (723, 23) < 0.5 * g0)
  , ("どのボタンも、選んだ速さで外れは 7 % 以下。角がいちばん少ない", all (< 0.07) misses && argMin misses == 3)
  , ("丸いメニューは 8 つとも同じ時間。平均は縦より短いが、いちばん上の項目は縦のほうが速い", all (\v -> near v (at' b 0 0) 1e-6) b && meanOf b < meanOf a - 0.05 && at' a 0 0 < at' b 0 0)
  , ("縦のメニューは、下の項目ほど時間がかかる", and (zipWith (<) a (drop 1 a))) ]
  where
    st = (480, 430)
    mid w x y = (x + w / 2, y + w / 2)
    grid = [ (x == 0 && y == deskH - w, tP (plan (openSides x y w w) f (mid w x y) 240), tP (plan (boxSides x y w w) f (mid w x y) 240))
           | k <- [0 .. 39 :: Int], let f = (150 + i2d (k `mod` 8) * 90, 130 + i2d (k `div` 8) * 70), w <- [20, 46, 70], (_, x, y, _) <- spots w ]
    far = plan (openSides 0 (deskH - 46) 46 46) st (23, deskH - 23) 1e6
    lim = maxOf [ hypot p (kappa * (ny * ux - nx * uy)) / (2 * abs p) | (nx, ny) <- [(1, 0), (0, 1)], let { (ux, uy) = dirP far; p = nx * ux + ny * uy } ]
    gain x y c = tP (plan (boxSides x y 46 46) st c 240) - tP (plan (openSides x y 46 46) st c 240)
    g0 = gain 457 0 (480, 23)
    misses = [ i2d (length (filter (outside 46 x y) (shots (plan (openSides x y 46 46) st (mid 46 x y) 240) st 4000 (50 + i)))) / 4000 | (i, (_, x, y, _)) <- ixs (spots 46) ]
    (a, b) = (map tP (fst m), map tP (snd m)) where m = menus 30 26 240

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

argMin :: [Double] -> Int                     -- 最小の番号（同点なら小さい番号）
argMin = argMax . map negate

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

arcPts :: Float -> Float -> Float -> Float -> Double -> Double -> [(Float, Float)]   -- だ円の弧の点（角度 a → b、y は下向き）
arcPts x y w h a b = [ (x + w / 2 * d2f (cos t), y + h / 2 * d2f (sin t)) | k <- [0 .. n], let t = a + (b - a) * i2d k / i2d n ]
  where n = max 6 (min 48 (ceiling (abs (b - a) * (4 + sqrt (max 1 (f2d (max w h) / 2))) / 2.2))) :: Int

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

minJerk :: Double -> Double                   -- なめらかな動き（躍度最小）
minJerk u0 = let u = clampv u0 0 1 in u * u * u * (10 - 15 * u + 6 * u * u)

pieA :: Float -> RGB -> Float -> Float -> Float -> Double -> Double -> Picture      -- おうぎ形（直径 d、角度 a → b、y は下向き）
pieA a c x y d t0 t1 = Color (colA a c) (Pictures (zipWith (\p q -> Polygon [(x, y), p, q]) ps (drop 1 ps)))
  where ps = arcPts x y d d t0 t1

cursorIcon :: Float -> Float -> Float -> RGB -> Bool -> Picture    -- 矢印のカーソル。(x, y) = 先。down = 押している
cursorIcon x y s c down = Pictures (
  [ ringAt 255 2.5 shu x y (s * 1.5) | down ]
  ++ [ Color (col c) (Pictures [ Polygon (map pt [i, j, k]) | (i, j, k) <- [((0, 0), (0, 1), n1), ((0, 0), n1, n2), ((0, 0), n2, (0.72, 0.7)), (n1, (0.42, 1.16), (0.58, 1.08)), (n1, (0.58, 1.08), n2)] ])
     , lineP 1.6 shiro (map pt [(0, 0), (0, 1), n1, (0.42, 1.16), (0.58, 1.08), n2, (0.72, 0.7), (0, 0)]) ])
  where { pt (a, b) = (x + a * s, y + b * s); n1 = (0.24, 0.78); n2 = (0.41, 0.71) }

frameBox :: Float -> Float -> Float -> Float -> String -> Picture  -- 画面の窓（上に題名の帯）
frameBox x y w h title = Pictures (
  [ roundA 22 ink 10 (x + 3) (y + 5) w h, rectSF 1.6 ink panelc 10 x y w h
  , Color (col mizu) (Polygon ([ p | p@(_, py) <- roundPts 9 (x + 1) (y + 1) (w - 2) 50, py < y + 20 ] ++ [(x + w - 1, y + 26), (x + 1, y + 26)])) ]
  ++ [ dotA 210 shiro (x + 15 + 14 * k) (y + 13.5) 8 | k <- [0 .. 2] ] ++ [ sayFit title (x + 62) (y + 19) ink 14 L (w - 76) ])

btn :: Float -> Float -> Float -> Float -> String -> RGB -> Bool -> Float -> Picture   -- ボタン。on = 朱でぬる
btn x y w h s c on sz = Pictures [ rectSF (if on then 2.4 else 1.6) (if on then shu else c) (if on then (253, 226, 216) else panelc) (min 8 (h / 3)) x y w h
  , sayFit s (x + w / 2) (y + h / 2 + sz * 0.42) (if on then shu else ink) sz C (max 10 (w - 8)) ]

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
