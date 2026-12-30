-- ============================================
-- 02 色で量を見せる ─ なめらかな丘の高さを、5 つの色の並びでぬる。丘に段はないのに、虹色だと、ない所に境目が見える。
-- 色を CIELAB（明るさ L* と、色みの a*・b*）に直し、となりどうしの色の差 ΔE（いちばん簡単な式：3 つの差の 2 乗和の平方根）を調べる。差が急に大きい所が「偽の境目」。
-- 1〜5 色の並び　E 偽の境目の印　G 明るさだけで見る　N 新しい丘　マウス：その場所の値　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Exception (evaluate)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl', sort)
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32, Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

type C3 = (Double, Double, Double)

mapNames :: [String]
mapNames = ["lightness goes one way", "gray", "rainbow", "two ways from the middle", "planted steps"]

stops :: [C3]
stops = [(22, 28, 66), (38, 88, 116), (96, 152, 104), (226, 190, 104), (253, 246, 220)]   -- ★ 1 の並びの、とちゅうの色

planted :: [Double]
planted = [0.3, 0.7]                          -- 5 に植えた、色が急にとぶ所

edgeK :: Double
edgeK = 1.2                                   -- ★ ふだんの差（中央値）の何倍で「偽の境目」と呼ぶか（この教材で決めた数）

nx, ny :: Int
nx = 240
ny = 150

-- ---- 画面の色（sRGB）→ CIELAB（D65 の白）と、その逆
toLab, fromLab :: C3 -> C3
toLab (r0, g0, b0) = (116 * y - 16, 500 * (x - y), 200 * (y - z))
  where
    lin v0 = let v = v0 / 255 in if v <= 0.04045 then v / 12.92 else ((v + 0.055) / 1.055) ** 2.4
    f t = if t > 216 / 24389 then t ** (1 / 3) else (24389 / 27 * t + 16) / 116
    (r, g, b) = (lin r0, lin g0, lin b0)
    x = f ((0.4124564 * r + 0.3575761 * g + 0.1804375 * b) / 0.95047)
    y = f (0.2126729 * r + 0.7151522 * g + 0.072175 * b)
    z = f ((0.0193339 * r + 0.119192 * g + 0.9503041 * b) / 1.08883)
fromLab (l, a, b) = (out (3.2404542 * x - 1.5371385 * y - 0.4985314 * z), out (-0.969266 * x + 1.8760108 * y + 0.041556 * z), out (0.0556434 * x - 0.2040259 * y + 1.0572252 * z))
  where
    fy = (l + 16) / 116
    inv t = if t * t * t > 216 / 24389 then t * t * t else (116 * t - 16) / (24389 / 27)
    (x, y, z) = (0.95047 * inv (fy + a / 500), inv fy, 1.08883 * inv (fy - b / 200))
    out v0 = let v = clampv v0 0 1 in 255 * (if v <= 0.0031308 then 12.92 * v else 1.055 * v ** (1 / 2.4) - 0.055)

dE :: C3 -> C3 -> Double
dE (a, b, c) (p, q, r) = sqrt ((a - p) * (a - p) + (b - q) * (b - q) + (c - r) * (c - r))

lightOf :: C3 -> Double
lightOf (l, _, _) = l

-- ---- 色の並び：256 色の CIELAB の表
evenPath :: [C3] -> Double -> C3              -- とちゅうの色を CIELAB で結び、となりとの差がどこも同じになるように並べ直す
evenPath ss t = go (zip3 ps (drop 1 ps) (zip cum (drop 1 cum)))
  where
    ps = map toLab ss
    cum = scanl (+) 0 (zipWith dE ps (drop 1 ps))
    s = clampv t 0 1 * maxOf cum
    go segs = case segs of
      ((p, q, (c0, c1)) : rest) | null rest || c1 >= s -> blend p q ((s - c0) / (c1 - c0))
                                | otherwise -> go rest
      [] -> (0, 0, 0)
    blend (a, b, c) (p, q, r) u0 = let u = clampv u0 0 1 in (a + (p - a) * u, b + (q - b) * u, c + (r - c) * u)

hueRgb :: Double -> C3                        -- 色相 h 度の、いちばんあざやかな色
hueRgb h = (f 0, f 2, f 4)
  where f k = let q = fmod (h / 60 + 6 - k) 6 in 255 * clampv (2 - min q (6 - q)) 0 1

table :: Int -> V.Vector C3
table k = V.generate 256 (\i -> f (i2d i / 255))
  where
    one = evenPath stops
    f = case k of
      0 -> one
      1 -> \t -> (100 * t, 0, 0)
      2 -> \t -> toLab (hueRgb (240 * (1 - t)))
      3 -> \t -> if t < 0.5 then evenPath [(36, 80, 148), (246, 240, 224)] (2 * t) else evenPath [(246, 240, 224), (168, 52, 44)] (2 * t - 1)
      _ -> \t -> one (0.8 * t + sumOf [ if t > p then 0.1 else 0 | p <- planted ])   -- なめらかな並びに、2 か所だけ段をつける

tabs :: [V.Vector C3]
tabs = map table [0 .. 4]

tabOf :: Int -> V.Vector C3
tabOf k = at' tabs k (table 1)

steps :: V.Vector C3 -> [Double]
steps t = [ dE (t V.! i) (t V.! (i + 1)) | i <- [0 .. 254] ]

median :: [Double] -> Double
median d = at' (sort d) 127 0

edges :: V.Vector C3 -> [Double]              -- 偽の境目：差が中央値の edgeK 倍をこえる山の、位置（0〜1）
edges t = go (ixs d)
  where
    d = steps t
    lim = edgeK * median d
    go xs = case dropWhile ((<= lim) . snd) xs of
      [] -> []
      ys -> let { (hill, rest) = span ((> lim) . snd) ys; b = argMax (map snd hill); i0 = maybe 0 fst (listToMaybe hill) } in (i2d (i0 + b) + 0.5) / 255 : go rest

mono :: V.Vector C3 -> Bool                   -- 明るさが一方向に増える？
mono t = and (V.toList (V.zipWith (\p q -> lightOf q > lightOf p) t (V.drop 1 t)))

makeHill :: Int -> Sig                        -- なめらかな丘：広い山の足し算（段は 1 つもない）
makeHill s = U.map (\v -> (v - lo) / (hi - lo)) h
  where
    b = withSeed (900 + s) (replicateR 12 (do { x <- rnd; y <- rnd; r <- rndRange 0.1 0.24; a <- rndRange 0.4 1; u <- rnd; pure (x, y, r, a * (if u < 0.3 then -0.6 else 1)) }))
    bu = U.fromList b
    h = U.generate (nx * ny) (\o -> let { (j, i) = o `divMod` nx; x = i2d i / i2d nx; y = i2d j / i2d ny } in U.foldl' (\v (bx, by, r, a) -> let { dx = x - bx; dy = (y - by) * 0.7 } in v + a * exp (negate (dx * dx + dy * dy) / (2 * r * r))) 0 bu)
    (lo, hi) = (U.minimum h, U.maximum h)

-- ---- 5 つの並びでぬった丘と、偽の境目の印（値や設定が変わったときだけ作る）
paint :: Sig -> Bool -> [Picture]
paint h bw = [ pixelImage nx ny 1 (\i j -> rgb U.! jsRound (h U.! (j * nx + i) * 255)) | t <- tabs, let rgb = U.generate 256 (\i -> let (r, g, b) = fromLab (grayOf bw (t V.! i)) in (w8 r, w8 g, w8 b)) ]
  where w8 v = fromIntegral (jsRound v) :: Word8

grayOf :: Bool -> C3 -> C3
grayOf bw (l, a, b) = if bw then (l, 0, 0) else (l, a, b)

dotsOf :: Sig -> [Picture]                    -- 丘の高さが境目の値を横切る点（ます目の座標）
dotsOf h = [ Pictures [ Polygon [(x, y), (x + 0.55, y), (x + 0.55, y + 0.55), (x, y + 0.55)] | not (null es), j <- [1 .. ny - 1], i <- [1 .. nx - 1], let { v = h U.! (j * nx + i); a = h U.! (j * nx + i - 1); b = h U.! ((j - 1) * nx + i) }, e <- es, (v - e) * (a - e) < 0 || (v - e) * (b - e) < 0, let { x = i2f i; y = i2f j } ] | t <- tabs, let es = edges t ]

data World = World { auto :: !Bool, sel, seed :: !Int, marks, grayOn :: !Bool, clock :: !Double, hill :: !Sig, imgs, dots :: ![Picture] }

start02 :: World
start02 = reHill World { auto = True, sel = 0, seed = 1, marks = True, grayOn = False, clock = 0, hill = U.empty, imgs = [], dots = [] }

reHill, rePaint :: World -> World
reHill w = let h = makeHill (seed w) in rePaint w { hill = h, dots = dotsOf h }
rePaint w = let ps = paint (hill w) (grayOn w) in foldl' (\u p -> p `seq` u) () ps `seq` w { imgs = ps }

main :: IO ()
main = runSketch (sketch "114-02 Showing amounts with color" start02)
  { skBack = col yoru
  , skStart = \_ -> printSelfTest selfTest >> evaluate start02
  , skStep = \_ dt w -> evaluate (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "color_maps" env (scene env w) >> pure w
      k -> evaluate (onEvent env ev k w) }

step :: Double -> World -> World
step dt w
  | not (auto w) = w
  | g /= grayOn w = rePaint w' { grayOn = g }
  | otherwise = w'
  where
    c = clock w + dt
    g = odd (floorI (c / 16))
    w' = w { clock = c, sel = at' [0, 2, 1, 3, 4] (floorI (c / 3.2) `mod` 5) 0 }

hillBox :: Env -> Box
hillBox env = let w = min (envW env * 0.58) ((envH env - 296) * 1.6) in (30, 120, w, w / 1.6)

scene :: Env -> World -> Picture
scene env w = view env (
  [ yoruBg env, hudTitle env "Showing amounts with color" "1-5 color map   E marks of false edges   G lightness only   N new hills   mouse: value there   A auto   R restart   S save"
  , drawChips mapNames (sel w) 30 84, sheet (x - 6) (y - 6) (bw + 12) (bh + 12) "", imgBox nx ny (pic (sel w)) (x, y, bw, bh) ]
  ++ [ Translate x y (Scale (bw / i2f nx) (bh / i2f ny) (Color (colA 191 (if grayOn w then enji else (20, 20, 20))) (at' (dots w) (sel w) Blank))) | marks w ]
  ++ [ boxA 255 (rgbAt (i * 255 `div` 127)) (x + bw * i2f i / 128) ry (if i == 127 then bw / 128 else bw / 128 + 1) 20 | i <- [0 .. 127] ]
  ++ [ say "low" x (ry + 38) dimy 14 L, say "high" (x + bw) (ry + 38) dimy 14 R ]
  ++ [ polyA 255 gold [(ex - 6, ry + 35), (ex, ry + 24), (ex + 6, ry + 35)] | marks w, e <- found, let ex = x + bw * d2f e ]
  ++ [ Pictures [ seg 255 2 hoshi (x + bw * v) (ry - 5) (x + bw * v) (ry + 25), say ("height " ++ fmtN (f2d v) 2) (x + bw / 2) (ry + 38) hoshi 14 C ]
     | inBox (mx, my) (x, y, bw, bh), let v = d2f (hill w U.! (min (ny - 1) (floor ((my - y) / bh * i2f ny)) * nx + min (nx - 1) (floor ((mx - x) / bw * i2f nx)))) ]
  ++ concat [ [ imgBox nx ny (pic k) (tx, ty, tw, th), frameR (if k == sel w then 4 else 1) (if k == sel w then brass else (70, 84, 116)) 0 tx ty tw th, say (show (k + 1)) (tx + 8) (ty + 19) hoshi 14 L ] | k <- [0 .. 4], let tx = x + i2f k * (tw + 12) ]
  -- ---- 右：明るさと、となりとの差
  ++ [ sheet px (y - 6) pw ph "Lightness, and the step to the next color"
     , plotAxes g "" "lightness L*" [0, 0.5, 1] [0, 50, 100], drawCurve g aizome 3 [ (i2d i / 255, lightOf q) | (i, q) <- ixs (V.toList tab) ]
     , plotAxes g2 "value (low to high)" "step to the next color (dE)" [0, 0.5, 1] (filter (<= top) [0, 1, 2, 3])
     , seg 255 1 dimc (gx g2) lim (gx g2 + gw g2) lim, drawCurve g2 enji 3 [ (i2d i / 255, v) | (i, v) <- ixs d ] ]
  ++ [ dotA 255 brass (gX g2 e) (gY g2 (min top (at' d (jsRound (e * 255 - 0.5)) 0))) 11 | e <- found ]
  ++ [ sayFit ("lightness goes one way?  " ++ (if mono tab then "yes" else "no, up and down")) (px + 16) yy (if mono tab then leafc else enji) 15 L (pw - 32), say ("false edges: " ++ show (length found)) (px + 16) (yy + 25) ink 15 L
     , sayBox (at' [ "Lightness always rises and every step is equal. The order survives in black and white.", "Only lightness changes. The order is clear, but small differences can be hard to see.", "Some steps are big, some small. The hills are smooth, yet bands appear."
                   , "For data whose middle means something (zero, an average). The middle is light.", "Map 1 with a jump planted at two places. The calculation finds them." ] (sel w) "") (px + 16) (yy + 52) (pw - 32) dimc
     , note env (if grayOn w then hoshi else dimy) (if grayOn w then "Showing lightness only (G: back to color)" else "dE here is the simplest formula. It is not all there is to seeing color."), autoBadge env (auto w), drawSelfTest env ])
  where
    (x, y, bw, bh) = hillBox env
    (mx, my) = mouseP env
    pic k = at' (imgs w) k Blank
    tab = tabOf (sel w)
    found = edges tab
    rgbAt i = let (r, g', b) = fromLab (grayOf (grayOn w) (tab V.! i)) in (d2f r, d2f g', d2f b)
    ry = y + bh + 24
    ty = ry + 48
    tw = (bw - 48) / 5
    th = min 92 (envH env - 40 - ty)
    px = x + bw + 30
    pw = envW env - px - 30
    ph = envH env - 166
    ghh = (ph - 300) / 2
    d = steps tab
    top = max 1.4 (min 3 (maxOf d) * 1.15)
    g = G { gx = px + 46, gy = y + 48, gw = pw - 66, gh = ghh, gx0 = 0, gx1 = 1, gy0 = 0, gy1 = 100 }
    g2 = g { gy = gy g + ghh + 58, gy1 = top }
    lim = gY g2 (median d * edgeK)
    yy = gy g2 + ghh + 62

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start02
  Ch 'e' -> w { marks = not (marks w) }
  Ch 'g' -> rePaint w { grayOn = not (grayOn w), auto = False }
  Ch 'n' -> reHill w { seed = seed w + 1 }
  _ | d >= 1 && d <= 5 -> w { sel = d - 1, auto = False }
  _ | Just c <- clickOf env ev >>= chipHit mapNames 30 84 -> w { sel = c, auto = False }
  _ -> w
  where d = digitOf k

-- ---------- やってみよう ----------
-- 1. 3 で G を押そう。いちばん高い所は、白黒でもわかる？
-- 2. E で印を消すと、境目はどこに見える？ 計算の場所と合っている？
-- 3. ★ stops の色を、自分の好きな 5 色に。明るさは一方向のまま？
-- 4. 気温の「0 度より上か下か」を見せたい。1 と 4 の、どちらがよい？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("色 → CIELAB → 色 で、元にもどる", and [ near a p 0.05 && near b q 0.05 && near c r 0.05 | (p, q, r) <- cs, let (a, b, c) = fromLab (toLab (p, q, r)) ])
  , ("白は L* = 100 で色みなし、黒は L* = 0", let (l, a, b) = toLab (255, 255, 255) in near l 100 0.01 && sqrt (a * a + b * b) < 0.05 && near (lightOf (toLab (0, 0, 0))) 0 1e-9)
  , ("1 と 2 の明るさは一方向。虹色はちがう", mono (tabOf 0) && mono (tabOf 1) && not (mono (tabOf 2)))
  , ("4 の明るさは、まん中までのぼり、そのあと下がる", and [ if i <= 127 then q > p else i <= 128 || q < p | (i, (p, q)) <- zip [1 :: Int ..] (let l = map lightOf (V.toList (tabOf 3)) in zip l (drop 1 l)) ])
  , ("1 の差はどこもほぼ同じで、偽の境目はない。虹色はばらばら", cv 0 < 0.05 && null (edges (tabOf 0)) && null (edges (tabOf 1)) && cv 2 > 0.3)
  , ("段を植えた 2 か所が、計算でそのまま見つかる", let f = edges (tabOf 4) in length f == 2 && and (zipWith (\v p -> near v p 0.006) f planted))
  , ("虹色には、偽の境目が 2 つ以上見つかる。4 にはない", length (edges (tabOf 2)) >= 2 && null (edges (tabOf 3)))
  , ("丘そのものには段がない（となりの点との差は、いつも 0.05 より小さい）", let h = makeHill 1 in and [ abs (h U.! (j * nx + i) - h U.! (j * nx + i - 1)) < 0.05 | j <- [0 .. ny - 1], i <- [1 .. nx - 1] ]) ]
  where
    cs = [(0, 0, 0), (255, 255, 255), (190, 138, 48), (18, 26, 46), (10, 200, 90)]
    cv k = let d = steps (tabOf k) in sqrt (varOf d) / meanOf d

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（夜の図書館：紺の夜、羊皮紙、真ちゅう、若葉）
type RGB = (Float, Float, Float)

yoru, kami, ink, hoshi, brass, leafc, enji, aizome, fuji, dimc, dimy, gold, linec, panelc, okc, badc :: RGB
yoru = (18, 26, 46)                           -- 背景の夜
kami = (245, 237, 218)                        -- 紙
ink = (26, 34, 56)                            -- 紙の上の文字
hoshi = (248, 238, 212)                       -- 夜の上の文字
brass = (190, 138, 48)
leafc = (92, 146, 84)
enji = (184, 80, 66)
aizome = (70, 116, 170)
fuji = (138, 102, 152)
dimc = (104, 98, 94)                          -- 紙の上のうすい文字
dimy = (176, 184, 198)                        -- 夜の上のうすい文字
gold = (236, 196, 110)
linec = (214, 202, 174)
panelc = (252, 247, 234)
okc = (146, 208, 134)
badc = (255, 130, 110)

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

-- 夜の図書館：うすい本棚の影と、右上のランプの明かり（1 回だけ作って、画面の大きさにのばす）
yoruBg :: Env -> Picture
yoruBg env = Translate (envW env / 2) (envH env / 2) (Scale (envW env / 320) (negate (envH env) / 200) nightWall)

nightWall :: Picture
nightWall = pixelImage 320 200 1 shade
  where
    books = scanl (\(_, b, _, _) i -> let w = 10 + (i * 37) `mod` 11 in (b, b + w, 46 + (i * 53) `mod` 34, 0.012 + i2d ((i * 29) `mod` 5) * 0.005)) (0, 0, 0, 0) [0 .. 130 :: Int]
    cols = V.generate 320 (\px -> let x = px * 4 + 2 in listToMaybe [ (h, a) | (l, r, h, a) <- books, x >= l, x < r - 2 ])
    shade px py = (q r3, q g3, q b3)
      where
        y = py * 4 + 2
        up = (900 - y) `mod` 100              -- 棚の板からの高さ
        c1 = case cols V.! px of { Just (h, a) | up < h -> mixCol yoru (255, 240, 210) a; _ -> yoru }
        d = sqrt ((i2d px * 4 + 2 - 1100.8) ** 2 + (i2d y + 40) ** 2) / 768
        (r3, g3, b3) = mixCol c1 (250, 206, 120) (0.2 * max 0 (1 - d))
        q v = fromIntegral (jsRound (f2d v)) :: Word8

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ boxA 255 brass 0 18 12 28, say t 30 41 hoshi 21 L, sayFit s 30 70 dimy 14 L (envW env - 60) ]

note :: Env -> RGB -> String -> Picture       -- 左下の 1 行
note env c s = sayFit s 30 (envH env - 14) c 14 L (envW env - 450)

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 222) (envH env - 14) (if on then gold else dimy) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> Picture     -- 1 枚の紙（最後は見出し）
sheet x y w h ttl = Pictures [ roundA 60 (0, 0, 0) 8 (x + 4) (y + 5) w h, roundA 255 kami 8 x y w h, if null ttl then Blank else sayFit ttl (x + 16) (y + 25) ink 14 L (w - 26) ]

type Box = (Float, Float, Float, Float)       -- 左・上・幅・高さ

inBox :: (Float, Float) -> Box -> Bool        -- 点が四角の中か
inBox (mx, my) (x, y, w, h) = mx >= x && my >= y && mx < x + w && my < y + h

mouseP :: Env -> (Float, Float)               -- いまのマウスの位置（p5.js の mouseX, mouseY）
mouseP env = mouseXY env (envMouse env)

flatBox :: Float -> RGB -> Box -> Picture     -- 塗った四角（かどはまるくない）
flatBox a c (x, y, w, h) = Color (colA a c) (Polygon [(x, y), (x + w, y), (x + w, y + h), (x, y + h)])

cutBox :: Box -> Box -> Maybe Box             -- 四角どうしの重なり
cutBox (x, y, w, h) (p, q, r, s) = let { l = max x p; t = max y q; e = min (x + w) (p + r); b = min (y + h) (q + s) } in if e > l && b > t then Just (l, t, e - l, b - t) else Nothing

frameBox :: Float -> Float -> RGB -> Box -> Picture     -- 四角の枠（透明度、太さ）
frameBox a wt c (x, y, w, h) = Color (colA a c) (Pictures [ Polygon [(p, q), (p + r, q), (p + r, q + s), (p, q + s)] | (p, q, r, s) <- [(x - k, y - k, w + wt, wt), (x - k, y + h - k, w + wt, wt), (x - k, y + k, wt, h - wt), (x + w - k, y + k, wt, h - wt)] ])
  where k = wt / 2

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
-- ---- 統計の小さな道具
type Sig = U.Vector Double                    -- 波（数の列）

rmsOf :: Sig -> Double
rmsOf a = if U.null a then 0 else sqrt (U.foldl' (\s v -> s + v * v) 0 a / i2d (U.length a))

varOf :: [Double] -> Double                   -- 分散（n で割る）
varOf a = let m = meanOf a in if null a then 0 else sumOf [ (v - m) * (v - m) | v <- a ] / i2d (length a)

corrOf :: [Double] -> [Double] -> Double      -- 相関係数（−1〜1）
corrOf a b =
  let (ma, mb) = (meanOf a, meanOf b)
      (sab, saa, sbb) = foldl' (\(!p, !q, !r) (u, v) -> let { x = u - ma; y = v - mb } in (p + x * y, q + x * x, r + y * y)) (0, 0, 0) (zip a b)
  in if saa > 0 && sbb > 0 then sab / sqrt (saa * sbb) else 0

intHash :: Sig -> Word32                      -- 値を 1e-6 に丸めた整数の列のハッシュ（FNV-1a 32 ビット）。同じ中身なら同じ数
intHash = U.foldl' one 0x811c9dc5
  where one h v = let q = fromIntegral (jsRound (v * 1e6)) :: Word32
                  in foldl' (\g k -> (g `xor` ((q `shiftR` (8 * k)) .&. 255)) * 16777619) h [0 .. 3]
-- 点の絵（横 nx、縦 ny）を、左上 (x, y)、幅 w、高さ h に
imgBox :: Int -> Int -> Picture -> Box -> Picture
imgBox nx ny pic (x, y, w, h) = Translate (x + w / 2) (y + h / 2) (Scale (w / i2f nx) (negate h / i2f ny) pic)
-- ---- えらぶ札（クリックでも選べる。番号つき）
chipBoxes :: [String] -> Float -> Float -> [Box]
chipBoxes items x y = [ (l, y, w, 28) | (l, w) <- zip (scanl (\a w -> a + w + 8) x ws) ws ]
  where ws = [ textW (show i ++ " " ++ s) 14 + 24 | (i, s) <- zip [1 :: Int ..] items ]

drawChips :: [String] -> Int -> Float -> Float -> Picture     -- sel = 選んでいる番号（0 から）
drawChips items sel x y = Pictures [ Pictures [ roundA 255 (if i == sel then brass else (44, 56, 86)) 14 l t w h, say (show (i + 1) ++ " " ++ s) (l + 12) (t + 19) (if i == sel then ink else hoshi) 14 L ] | (i, (s, (l, t, w, h))) <- ixs (zip items (chipBoxes items x y)) ]

chipHit :: [String] -> Float -> Float -> (Float, Float) -> Maybe Int     -- クリックした札
chipHit items x y p = listToMaybe [ i | (i, b) <- ixs (chipBoxes items x y), inBox p b ]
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
