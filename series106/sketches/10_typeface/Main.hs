-- ============================================
-- 10 文字の表情 ─ 骨組みの線（自作の K・A・N・S・E・I）に、4 つのつまみで肉づけする。
--   太さ　　傾き　　丸み（線の折れ目を丸める）　　強弱（たての線は太く、よこの線は細く）
-- 3 つの印象は、つまみの一次式で決めた模型（この教材で決めた模型）。合成の評価から、係数を回帰で取りもどす。
-- 1〜5 見本　↑↓ 太さ　← → 傾き　O P 丸み　Z X 強弱　A 自動　R 最初から　S 画面を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl')
import Data.Maybe (fromMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

-- ★ 骨組み：文字の幅と、線（点の列。x は 0〜幅、y は 0 が下・1 が上）
glyphs :: [(Char, (Double, [[P2]]))]
glyphs =
  [ ('K', (0.72, [[(0, 0), (0, 1)], [(0.68, 1), (0, 0.42)], [(0.22, 0.6), (0.72, 0)]]))
  , ('A', (0.86, [[(0, 0), (0.43, 1), (0.86, 0)], [(0.16, 0.34), (0.7, 0.34)]]))
  , ('N', (0.76, [[(0, 0), (0, 1), (0.76, 0), (0.76, 1)]]))
  , ('S', (0.68, [[(0.66, 0.84), (0.5, 1), (0.16, 1), (0, 0.86), (0, 0.66), (0.14, 0.54), (0.54, 0.47), (0.68, 0.34), (0.68, 0.15), (0.52, 0), (0.15, 0), (0, 0.16)]]))
  , ('E', (0.62, [[(0.62, 1), (0, 1), (0, 0), (0.62, 0)], [(0, 0.52), (0.5, 0.52)]]))
  , ('I', (0.1, [[(0.05, 0), (0.05, 1)]])) ]

wordS :: String
wordS = "KANSEI"

data Knobs = Knobs { kW, kSl, kRo, kCo :: !Double }   -- つまみ（0〜1）：太さ・傾き・丸み・強弱

knobNames :: [String]
knobNames = ["weight", "slant", "roundness", "contrast"]

toList4 :: Knobs -> [Double]
toList4 (Knobs a b c d) = [a, b, c, d]

axesL :: [(String, RGB)]                      -- 印象：力強さ・やわらかさ・上品さ
axesL = [("power", ironC), ("softness", celadonC), ("elegance", cobaltC)]

coef :: [[Double]]                            -- ★ 模型の係数：行 = 印象、列 = つまみ（0〜1）。まん中（0.5）からの差にかける
coef = [[4.0, 0.6, -1.0, 0.4], [-0.8, 0.4, 4.2, -0.8], [-2.8, 1.2, 0.4, 3.0]]

presets :: [(String, Knobs)]
presets = [("normal", Knobs 0.35 0 0.25 0.1), ("dosshiri (heavy)", Knobs 1 0 0.1 0.1), ("korokoro (round)", Knobs 0.75 0 1 0), ("surari (slim)", Knobs 0.12 0.3 0.2 0.85), ("sarasara (flowing)", Knobs 0.3 0.9 0.9 0.6)]

presetK :: Int -> Knobs
presetK i = snd (at' presets i ("", Knobs 0.35 0 0.25 0.1))

data World = World { wK, wGoal :: !Knobs, wPre :: !Int, wAuto :: !Bool, wClock :: !Double }   -- wPre = −1 は自分の形

start10 :: World
start10 = World (presetK 0) (presetK 0) 0 True 0

-- 折れ目を 2 次のベジエ曲線で丸める（S のように折れ目の多い線は大きく、A や N は控えめに。丸み 0 なら折れたまま）
roundPath :: Double -> [P2] -> [P2]
roundPath r p = take 1 p ++ concat (zipWith3 one p (drop 1 p) (drop 2 p)) ++ drop (max 1 (length p - 1)) p
  where
    one a@(ax, ay) b@(bx, by) c@(cx, cy)
      | t < 1e-6 = [b]
      | otherwise = [ ((1 - u) ^ (2 :: Int) * sx + 2 * u * (1 - u) * bx + u * u * ex, (1 - u) ^ (2 :: Int) * sy + 2 * u * (1 - u) * by + u * u * ey) | k <- [0 .. 8 :: Int], let u = i2d k / 8 ]
      where
        l1 = dist a b
        l2 = dist c b
        t = (if length p > 4 then 0.5 else 0.2) * r * min l1 l2
        (sx, sy) = (bx + (ax - bx) * t / l1, by + (ay - by) * t / l1)
        (ex, ey) = (bx + (cx - bx) * t / l2, by + (cy - by) * t / l2)

dist :: P2 -> P2 -> Double
dist (a, b) (c, d) = hypot (a - c) (b - d)

penW :: Knobs -> Double -> Double -> Double   -- 線の向き → 線の太さ（文字の高さ = 1）。強弱があると、よこ向きほど細い
penW kn dx dy = (0.025 + 0.2 * kW kn) * (1 - 0.82 * kCo kn * c)
  where l = let q = hypot dx dy in if q == 0 then 1 else q
        c = abs dx / l

data Seg = Seg !P2 !P2 !Double                -- 線分と、その太さ

data Glyph = Glyph { gSegs :: [[Seg]], gWide, gBoxW, gBoxH, gInk, gTop :: !Double }   -- 線分の列、文字の幅、外枠のよこ・たて、すみの量、上のはしの右端

glyph :: Knobs -> Char -> Glyph
glyph kn ch = Glyph segs wide (hi xs - lo xs) (hi ys - lo ys) (sum' [ w * dist a b | (st, p) <- zip segs paths, (Seg _ _ w, (a, b)) <- zip st (moves p) ]) (maxOf (0 : [ x | Seg a b _ <- concat segs, (x, y) <- [a, b], y > 1 - 1e-9 ]))
  where
    (wide, strokes) = fromMaybe (0, []) (lookup ch glyphs)
    sl = tan (kSl kn * 24 * pi / 180)
    lean (x, y) = (x + y * sl, y)
    paths = map (roundPath (kRo kn)) strokes
    moves p = [ (a, b) | (a, b) <- zip p (drop 1 p), dist a b >= 1e-9 ]
    segs = [ [ Seg (lean a) (lean b) (penW kn (fst b - fst a) (snd b - snd a)) | (a, b) <- moves p ] | p <- paths ]
    ends f = [ (f q, w / 2) | Seg a b w <- concat segs, q <- [a, b] ]
    (xs, ys) = (ends fst, ends snd)
    lo ps = minOf [ v - h | (v, h) <- ps ]
    hi ps = maxOf [ v + h | (v, h) <- ps ]

impression :: Knobs -> [Double]               -- 印象（1〜7 のまん中が 4）
impression kn = [ 4 + sum' (zipWith (\c v -> c * (v - 0.5) * 0.6) r (toList4 kn)) | r <- coef ]

panel10 :: [([Double], [Double])]             -- 合成の評価：40 書体 × 20 人の平均
panel10 = withSeed 1000 (mapR (const one) [1 .. 40 :: Int])
  where
    one = do
      a <- rnd
      b <- rnd
      c <- rnd
      d <- rnd
      ys <- mapR (\t -> (\es -> meanV (U.map (\e -> t + 0.9 * e) es)) <$> randnV 20) (impression (Knobs a b c d))
      pure ([a, b, c, d], ys)

est10 :: [[Double]]                           -- 印象ごとの回帰（切片 + 4 つの係数）
est10 = [ lsq [ 1 : map (\v -> (v - 0.5) * 0.6) k | (k, _) <- panel10 ] [ at' ys j 0 | (_, ys) <- panel10 ] | j <- [0, 1, 2] ]

gapOf :: Knobs -> Double                      -- 字と字のあいだ
gapOf kn = 0.24 + 0.14 * kW kn

wordW :: Knobs -> Double
wordW kn = sum' [ maybe 0 fst (lookup ch glyphs) + gapOf kn | ch <- wordS ] - gapOf kn

-- x = 左はし、y = 下の線、h = 文字の高さ。丸みがあれば線の両はしも丸く、折れ目はいつも丸で埋める
drawWord :: Knobs -> Float -> Float -> Float -> Picture
drawWord kn x0 y h = Pictures (go x0 wordS)
  where
    go _ [] = []
    go x (ch : rest) = let g = glyph kn ch in Translate x y (Pictures (map stroke (gSegs g))) : go (x + d2f (gWide g + gapOf kn) * h) rest
    p2 (a, b) = (d2f a * h, negate (d2f b) * h)
    wd w = max 0.6 (d2f w * h)
    dot q w = let (a, b) = p2 q in circleAt a b (wd w)
    stroke st = Pictures (zipWith3 (\s@(Seg a b w) k pw -> Pictures ([lineSeg s] ++ (if kRo kn > 0.4 then [dot a w, dot b w] else [ dot a (min w pw) | k > (0 :: Int) ]))) st [0 ..] (0 : [ w | Seg _ _ w <- st ]))
    lineSeg (Seg a b w) = thickLine (wd w) (p2 a) (p2 b)

main :: IO ()
main = runSketch (sketch "106-10 The look of letters" start10)
  { skBack  = col paperC
  , skStart = \_ -> printSelfTest selfTest >> pure start10
  , skStep  = \_ dt w -> pure (step dt w)
  , skDraw  = draw
  , skEvent = event }

step :: Float -> World -> World
step dt w0 = w { wK = mixK (min 1 (secs dt * 3.5)) (wK w) (wGoal w) }
  where
    t = wClock w0 + secs dt
    i = (wPre w0 + 1) `mod` 5
    w | not (wAuto w0) = w0
      | t > 3.4 = w0 { wClock = 0, wPre = i, wGoal = presetK i }
      | otherwise = w0 { wClock = t }
    mixK f (Knobs a b c d) (Knobs p q r s) = Knobs (a + (p - a) * f) (b + (q - b) * f) (c + (r - c) * f) (d + (s - d) * f)

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "The look of letters: one skeleton, different flesh"
      ("1-5: samples   UP/DOWN: weight   LEFT/RIGHT: slant   O P: roundness   Z X: contrast   A: auto " ++ onOff (wAuto w) ++ "   R: restart   S: save")
  , panelBox 40 top (envW env - 80) h0
  , Color (col ruleC) (Pictures [Line [(70, by), (envW env - 70, by)], Line [(70, by - h), (envW env - 70, by - h)]])
  , Color (col inkC) (drawWord kn (envW env / 2 - wide * h / 2) by h)
  -- 左下：つまみ
  , Pictures [ Pictures [txt 14 inkC 50 (yy + 5) nm, Color (col ruleC) (rrect 150 (yy - 3) (w1 - 100) 6 3), Color (col ironC) (circleAt (150 + (w1 - 100) * d2f v) yy 16)] | (i, nm, v) <- zip3 [0 :: Int ..] knobNames (toList4 kn), let yy = y + 40 * i2f i ]
  , txt 14 dimC 50 (y + 168) ("ink (width x length): " ++ fmtN (sum' [ gInk (glyph kn c) | c <- wordS ]) 2)
  -- まん中下：印象
  , Pictures [ Pictures [txt 15 inkC x2 (yy - 12) nm, barAt x2 yy w2 14 c (clampv ((v - 1) / 6) 0.02 1), txtR 16 inkC (x2 + w2) (yy - 12) (fmtN v 1)] | (i, (nm, c), v) <- zip3 [0 :: Int ..] axesL (impression kn), let yy = y + 14 + 58 * i2f i ]
  , txt 14 dimC x2 (y + 176) "impressions 1-7: our own model"
  -- 右下：係数（植えた値と、回帰で取りもどした値）
  , txt 14 inkC x3 (y - 8) "which knob drives which impression?"
  , Pictures [ Pictures
      [ txtC 14 c cx (y + 14) nm
      , Pictures [ Pictures [Color (colA 150 c) (rectTL (min cx (cx + a)) (yy - 8) (abs a) 14), Color (col inkC) (circleAt (cx + d2f e * u) (yy - 1) 7)] | (i, k, e) <- zip3 [0 :: Int ..] ks (drop 1 es), let { yy = y + 36 + 28 * i2f i; a = d2f k * u } ]
      , Color (col dimC) (Line [(cx, y + 24), (cx, y + 130)]) ]
             | (j, (nm, c), ks, es) <- zip4' [0 :: Int ..] axesL coef est10, let cx = x3 + (i2f j + 0.5) * cw ]
  , Pictures [ txtR 14 dimC (x3 - 4) (y + 40 + 28 * i2f i) nm | (i, nm) <- zip [0 :: Int ..] knobNames ]
  , txt 14 dimC x3 (y + 156) "bar: planted   dot: regression"
  , txt 14 dimC x3 (y + 176) "(40 typefaces, 20 synthetic raters)"
  -- いちばん下：見本
  , Pictures [ Pictures [Color (col (if on then ironC else (150, 138, 126))) (drawWord p (cx - d2f (wordW p) * 15) (envH env - 38) 30), txtC 14 (if on then inkC else dimC) cx (envH env - 82) (show (i + 1) ++ " " ++ nm)]
             | (i, (nm, p)) <- zip [0 ..] presets, let { on = i == wPre w; cx = 40 + (envW env - 80) / 5 * (i2f i + 0.5) } ]
  , drawSelfTest env { envH = envH env + 10 } selfTest ]
  where
    kn = wK w
    top = 96
    h0 = envH env * 0.42
    wide = d2f (wordW kn + 0.3 * kSl kn)
    h = min (h0 * 0.6) ((envW env - 180) / wide)
    by = top + h0 / 2 + h / 2
    y = top + h0 + 44
    w1 = envW env * 0.26
    x2 = 50 + w1 + 80
    w2 = envW env * 0.26
    x3 = x2 + w2 + 112
    cw = (envW env - x3 - 44) / 3
    u = cw * 0.4 / 4.6
    zip4' (a : as) (b : bs) (c : cs) (d : ds) = (a, b, c, d) : zip4' as bs cs ds
    zip4' _ _ _ _ = []

event :: Env -> Event -> World -> IO World
event env ev w
  | Just _ <- clickOf env ev = pure (preset ((wPre w + 1) `mod` 5))
  | otherwise = case keyOf ev of
      Just (KC c) | c `elem` "12345" -> pure (preset (fromEnum c - fromEnum '1'))
      Just KU -> nudge (g { kW = up (kW g) 0.06 })
      Just KD -> nudge (g { kW = up (kW g) (-0.06) })
      Just KR -> nudge (g { kSl = up (kSl g) 0.08 })
      Just KL -> nudge (g { kSl = up (kSl g) (-0.08) })
      Just (KC 'p') -> nudge (g { kRo = up (kRo g) 0.1 })
      Just (KC 'o') -> nudge (g { kRo = up (kRo g) (-0.1) })
      Just (KC 'x') -> nudge (g { kCo = up (kCo g) 0.1 })
      Just (KC 'z') -> nudge (g { kCo = up (kCo g) (-0.1) })
      Just (KC 'a') -> pure w { wAuto = not (wAuto w), wClock = 0 }
      Just (KC 'r') -> pure start10
      Just (KC 's') -> saveSvg "typeface" env (draw env w) >> pure w
      _ -> pure w
  where
    g = wGoal w
    up v d = clampv (v + d) 0 1
    nudge k = pure w { wAuto = False, wPre = -1, wGoal = k }
    preset i = w { wAuto = False, wPre = i, wGoal = presetK i }

-- ---------- やってみよう ----------
-- 1. 「力強くて、やわらかい」文字を作ろう。どのつまみを動かす？　模型と、あなたの回答は合う？
-- 2. 強弱を大きくすると、細い線が消えそうになる。小さく見たときに読みにくいのは、どの見本？（読みやすさは series84）
-- 3. 同じことばを、内容に合う形と合わない形で書いてみよう（「しずかに」を太く、など）
-- 4. ★ glyphs に、自分の名前の頭文字を点の列で足し、wordS を変えよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("太さを増やすと、6 文字とも外枠のたて・よこが必ず大きくなる", and [ rising (map gBoxW gs) && rising (map gBoxH gs) | gs <- heavier ])
  , ("太さを増やすと、すみの量も必ず増える", and [ rising (0 : map gInk gs) | gs <- heavier ])
  , ("傾けても文字の高さは変わらず、上のはしは tan 24° だけ右へ動く", and [ near (gBoxH a) (gBoxH b) 1e-9 && near (gTop b - gTop a) (tan (24 * pi / 180)) 1e-9 | ch <- chars, let { a = glyph (Knobs 0.3 0 0 0) ch; b = glyph (Knobs 0.3 1 0 0) ch } ])
  , ("強弱をつけても、すみの量は増えない", and [ gInk (glyph (Knobs 0.5 0 0.5 0.9) ch) <= gInk (glyph (Knobs 0.5 0 0.5 0) ch) + 1e-12 | ch <- chars ])
  , ("丸み 1 にすると、線の折れる角度の最大が半分以下になる", maxTurn (roundPath 1 s) < 0.5 * maxTurn (roundPath 0 s) && length (roundPath 0 s) == length s)
  , ("強弱の決まり：たての線は太さそのまま、よこの線は細い", near (penW (Knobs 1 0 0 1) 0 1) 0.225 1e-12 && penW (Knobs 1 0 0 1) 1 0 < 0.05)
  , ("合成の評価から、植えた 12 個の係数を取りもどす（どれも ±0.8）", let ds = [ abs (e - c) | (es, cs) <- zip est10 coef, (e, c) <- zip (drop 1 es) cs ] in length ds == 12 && maxOf ds < 0.8) ]
  where
    chars = map fst glyphs
    heavier = [ [ glyph (Knobs (i2d k / 10) 0.2 0.5 0.4) ch | k <- [0 .. 10 :: Int] ] | ch <- chars ]
    rising vs = and (zipWith (<) vs (drop 1 vs))
    s = maybe [] (headOr [] . snd) (lookup 'S' glyphs)
    maxTurn p = maxOf (0 : [ abs (atan2 (ax * by - ay * bx) (ax * bx + ay * by)) | ((x0, y0), (x1, y1), (x2, y2)) <- zip3 p (drop 1 p) (drop 2 p), let { ax = x1 - x0; ay = y1 - y0; bx = x2 - x1; by = y2 - y1 }, hypot ax ay > 1e-9, hypot bx by > 1e-9 ])

-- ==================================================
-- ここから下は「印象の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（釉薬：灰白の地、鉄の茶色の文字、青磁とコバルト）
type Vec = U.Vector Double                    -- 数の列

type Mat = V.Vector Vec                       -- 数の表（行のならび）

type P2 = (Double, Double)                    -- 平面の点（負荷量なら、軸 1 と軸 2 の目もり）

type RGB = (Float, Float, Float)

paperC :: RGB
paperC = (238, 234, 224)                      -- 背景（灰白の釉薬）

sheetC :: RGB
sheetC = (249, 246, 239)                      -- うすい板

ruleC :: RGB
ruleC = (208, 200, 185)                       -- けい線

inkC :: RGB
inkC = (58, 42, 34)                           -- 文字（濃い鉄の茶色）

dimC :: RGB
dimC = (112, 97, 85)                          -- うすい文字

celadonC :: RGB
celadonC = (92, 142, 124)                     -- 青磁

cobaltC :: RGB
cobaltC = (40, 82, 150)                       -- コバルト

ironC :: RGB
ironC = (166, 88, 48)                         -- 鉄の茶色

okC :: RGB
okC = (46, 118, 86)

badC :: RGB
badC = (190, 40, 40)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- はさむ（NaN なら a に戻す）
clampv :: Double -> Double -> Double -> Double
clampv v a b = if isNaN v then a else if v < a then a else if v > b then b else v

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

d2f :: Double -> Float                        -- 描くときの Float（NaN・∞ は 0）
d2f v = if isFin v then realToFrac v else 0

i2d :: Int -> Double
i2d = fromIntegral

i2f :: Int -> Float
i2f = fromIntegral

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

sum' :: [Double] -> Double                    -- 前から順に足す
sum' = foldl' (+) 0

meanV :: Vec -> Double
meanV v = if U.null v then 0 else U.sum v / i2d (U.length v)

maxOf, minOf :: [Double] -> Double            -- 最大と最小（空なら ∓∞）
maxOf = foldl' max (-1 / 0)
minOf = foldl' min (1 / 0)

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

-- 配列の i 番目（なければ 0）
ix :: Vec -> Int -> Double
ix v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

ixM :: Mat -> Int -> Int -> Double            -- 表の i 行 j 列
ixM m i j = maybe 0 (`ix` j) (m V.!? i)

mat :: Int -> Int -> (Int -> Int -> Double) -> Mat   -- nr 行 nc 列の表をつくる
mat nr nc f = V.generate nr (\i -> U.generate nc (f i))

colM :: Mat -> Int -> Vec                     -- 表の j 列目
colM m j = U.convert (V.map (`ix` j) m)

near :: Double -> Double -> Double -> Bool    -- a と b の差が tol 以内
near a b tol = isFin a && abs (a - b) <= tol

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

-- 数を書く（小数 d 桁。"−0.00" は "0.00" に）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "−" else "") ++ (if d > 0 then ip ++ "." ++ fp else ip)
  where
    n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer
    ds = show n
    padded = replicate (d + 1 - length ds) '0' ++ ds
    (ip, fp) = splitAt (length padded - d) padded

secs :: Float -> Double                       -- 1 フレームの長さ（長すぎるときは 0.05 秒で切る）
secs dt = clampv (realToFrac dt) 0 0.05

onOff :: Bool -> String
onOff b = if b then "on" else "off"

-- ---- 種つきの乱数（mulberry32。同じ種なら毎回同じ列 → 同じ結果をくり返せる。p5.js 版と同じ列）
-- 状態は 32 ビットの数で、1 回引くごとに決まった数 rngStep だけ進む。だから k 回先の値へ直接とべる
rngStep :: Word32
rngStep = 0x6d2b79f5

seedOf :: Int -> Word32                       -- 種 s → はじめの状態（0 なら 1）
seedOf s = let w = fromIntegral s in if w == 0 then 1 else w

uniAt :: Word32 -> Int -> Double              -- 状態 s から k 番目（0 から数える）の 0〜1 の一様乱数
uniAt s k =
  let a = s + rngStep * fromIntegral (k + 1)
      t1 = (a `xor` (a `shiftR` 15)) * (a .|. 1)
      t2 = t1 `xor` (t1 + (t1 `xor` (t1 `shiftR` 7)) * (t1 .|. 61))
  in fromIntegral (t2 `xor` (t2 `shiftR` 14)) / 4294967296

-- 状態 s から k 番目の標準正規乱数（ボックス–ミュラー法。1 つに一様乱数を 2 つ使う）
gaussAt :: Word32 -> Int -> Double
gaussAt s k = sqrt (-2 * log (1 - uniAt s (2 * k))) * cos (2 * pi * uniAt s (2 * k + 1))

-- 乱数を順に引く計算（p5.js 版で rnd() を呼ぶ順をそのまま書ける）
newtype R a = R { runR :: Word32 -> (a, Word32) }

instance Functor R where
  fmap f (R g) = R (\s -> case g s of (a, !s') -> (f a, s'))

instance Applicative R where
  pure a = R (\s -> (a, s))
  R f <*> R g = R (\s -> case f s of (h, !s1) -> case g s1 of (a, !s2) -> (h a, s2))

instance Monad R where
  R g >>= k = R (\s -> case g s of (a, !s1) -> runR (k a) s1)

withSeed :: Int -> R a -> a                   -- 種 s から始めて結果だけ
withSeed s m = fst (runR m (seedOf s))

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\s -> (uniAt s 0, s + rngStep))

randnV :: Int -> R Vec                        -- 標準正規乱数を n 個
randnV n = R (\s -> (U.generate n (gaussAt s), s + 2 * fromIntegral n * rngStep))

mapR :: (a -> R b) -> [a] -> R [b]            -- 前から順に引いて、結果を集める
mapR f = go []
  where go acc xs = case xs of
          [] -> pure (reverse acc)
          (x : rest) -> f x >>= \y -> y `seq` go (y : acc) rest

-- ---- 統計の小さな道具
dotV :: Vec -> Vec -> Double
dotV a b = U.foldl' (+) 0 (U.zipWith (*) a b)

-- ---- 線形代数の小さな道具
-- 連立 1 次方程式 A x = b（ピボットつきのガウスの消去法）。解けないときは Nothing
solveLin :: Mat -> Vec -> Maybe Vec
solveLin a b = fmap back (down 0 (V.zipWith U.snoc a (U.convert b)))
  where
    n = U.length b
    down c m
      | c >= n = Just m
      | abs (ixM m p c) < 1e-10 = Nothing
      | otherwise = down (c + 1) (V.imap (\i r -> if i <= c then r else clear r) m')
      where
        p = foldl' (\k i -> if abs (ixM m i c) > abs (ixM m k c) then i else k) c [c + 1 .. n - 1]
        m' = m V.// [(c, m V.! p), (p, m V.! c)]
        top = m' V.! c
        clear r = let f = ix r c / ix top c in if f == 0 then r else U.imap (\j v -> if j < c then v else v - f * U.unsafeIndex top j) r
    back m = foldl' (\x i -> x U.// [(i, foldl' (\s j -> s - ixM m i j * ix x j) (ixM m i n) [i + 1 .. n - 1] / ixM m i i)]) (U.replicate n 0) [n - 1, n - 2 .. 0]

data Fit = Fit { fB, fPred, fRes :: !Vec, fSse :: !Double }   -- 係数、予測、残差、残差の 2 乗和

-- 最小二乗法：正規方程式 XᵀX b = Xᵀy
lsFit :: Mat -> Vec -> Maybe Fit
lsFit x y = fmap make (solveLin a c)
  where
    p = maybe 0 U.length (x V.!? 0)
    cs = V.generate p (colM x)
    a = mat p p (\i j -> dotV (cs V.! i) (cs V.! j))
    c = U.generate p (\i -> dotV (cs V.! i) y)
    make b = let pr = U.convert (V.map (\r -> dotV r b) x)
                 rs = U.zipWith (-) y pr
             in Fit b pr rs (dotV rs rs)

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
-- 折れ線。gloss の Line は細いので、太さ w のかわりに少しずつずらして重ねる（太い線は、線分ごとの四角）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) | w > 3.2 -> thickPath w pts
              | otherwise -> Pictures [ Translate dx dy (Line pts) | (dx, dy) <- shifts ]
  _ -> Blank
  where shifts | w <= 1.2 = [(0, 0)]
               | w <= 1.7 = [(0, 0), (0.4, 0.6)]
               | w <= 2.2 = [(-0.5, -0.5), (0.5, -0.5), (0.5, 0.5), (-0.5, 0.5)]
               | otherwise = [ (u, v) | u <- [-0.9, 0, 0.9], v <- [-0.9, 0, 0.9] ]

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env ps = Translate (negate (envW env) / 2) (envH env / 2) (Scale 1 (-1) (Pictures (Color (col paperC) (rectTL 0 0 (envW env) (envH env)) : ps)))

-- 押されたキー（文字は小文字にそろえる。スペースは ' '）
data K = KC Char | KU | KD | KL | KR deriving Eq

keyOf :: Event -> Maybe K
keyOf ev = case ev of
  EventKey (Char c) Down _ _ -> Just (KC (if c >= 'A' && c <= 'Z' then toEnum (fromEnum c + 32) else c))
  EventKey (SpecialKey k) Down _ _ -> case k of
    KeySpace -> Just (KC ' ')
    KeyUp -> Just KU
    KeyDown -> Just KD
    KeyLeft -> Just KL
    KeyRight -> Just KR
    _ -> Nothing
  _ -> Nothing

-- 左クリックの位置（p5.js の mouseX, mouseY）
clickOf :: Env -> Event -> Maybe (Float, Float)
clickOf env ev = case ev of
  EventKey (MouseButton LeftButton) Down _ (mx, my) -> Just (mx + envW env / 2, envH env / 2 - my)
  _ -> Nothing

-- 画面の文字は ASCII だけ
asciiText :: String -> String
asciiText = concatMap (\c -> case c of { '∞' -> "inf"; '−' -> "-"; _ -> [c] })

-- 大きさ sz・色 c の文字。(x, y) は文字の下の線の左はし・まん中・右はし
txt, txtC, txtR :: Float -> RGB -> Float -> Float -> String -> Picture
txt sz c x y s = Translate x y (Scale 1 (-1) (label 0 0 sz (col c) (asciiText s)))
txtC sz c x y s = txt sz c (x - textW s sz / 2) y s
txtR sz c x y s = txt sz c (x - textW s sz) y s

textW :: String -> Float -> Float             -- 文字の幅（だいたい）
textW s size = i2f (length (asciiText s)) * size * 0.72

-- 左上の見出しと操作の説明（3 つの空白で区切った項目ごとに折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (Pictures [ txt 20 inkC (32 + d) 40 t | d <- [0, 0.7] ] : [ txt 14 dimC 32 (64 + 20 * i2f i) l | (i, l) <- zip [0 ..] (go "" (items s)) ])
  where
    items q = case q of
      "" -> []
      _ -> let (a, rest) = cut q in a : items rest
    cut q = case q of
      (' ' : ' ' : ' ' : rest) -> ("", dropWhile (== ' ') rest)
      (c : rest) -> let (a, r) = cut rest in (c : a, r)
      [] -> ("", "")
    go cur [] = [ cur | not (null cur) ]
    go cur (it : its)
      | null cur = go it its
      | textW (cur ++ "    " ++ it) 14 <= envW env - 64 = go (cur ++ "    " ++ it) its
      | otherwise = cur : go it its

circleAt :: Float -> Float -> Float -> Picture -- 中心 (x, y)、直径 d の円
circleAt x y d = Translate x y (disc (max 0 d / 2))

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

-- ---- 自己テストの道具
-- 結果を端末に出す（テストモードでは失敗した項目とまとめの 1 行だけ）
printSelfTest :: [(String, Bool)] -> IO ()
printSelfTest rs = do
  hSetEncoding stdout utf8
  quiet <- lookupEnv "ART_TEST"
  forM_ rs $ \(nm, ok) -> when (quiet == Nothing || not ok) (putStrLn ((if ok then "OK    " else "FAIL  ") ++ nm))
  putStrLn (selfTestLine rs)

selfTestLine :: [(String, Bool)] -> String
selfTestLine rs = "Self-test " ++ (if all snd rs then "OK " else "FAIL ") ++ show (length (filter snd rs)) ++ " / " ++ show (length rs)

drawSelfTest :: Env -> [(String, Bool)] -> Picture   -- 右下に小さく
drawSelfTest env rs = txtR 14 (if all snd rs then okC else badC) (envW env - 32) (envH env - 16) (selfTestLine rs)

-- ---- 図形の道具
-- 角の丸い長方形（左上 (x, y)、角の半径 r）
rrect :: Float -> Float -> Float -> Float -> Float -> Picture
rrect x y w h r = if w <= 0 || h <= 0 then Blank else Polygon (rrPts x y w h r)

rrPts :: Float -> Float -> Float -> Float -> Float -> [Point]
rrPts x y w h r0 = concat [ corner cx cy a | (cx, cy, a) <- [(x + w - r, y + r, -90), (x + w - r, y + h - r, 0), (x + r, y + h - r, 90), (x + r, y + r, 180)] ]
  where
    r = max 0 (min r0 (min w h / 2))
    n = if r > 7 then 5 else 3 :: Int
    corner cx cy a = [ (cx + r * cos t, cy + r * sin t) | k <- [0 .. n], let t = (a + 90 * i2f k / i2f n) * pi / 180 ]

rrLine :: Float -> Float -> Float -> Float -> Float -> Float -> Picture   -- 角の丸い枠（太さ wt）
rrLine wt x y w h r = let ps = rrPts x y w h r in polyline wt (ps ++ take 1 ps)

panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Pictures [Color (col sheetC) (rrect x y w h 8), Color (col ruleC) (rrLine 1 x y w h 8)]

-- 横の帯グラフ：地の色の上に、割合 t（0〜1）だけ色 c
barAt :: Float -> Float -> Float -> Float -> RGB -> Double -> Picture
barAt x y w h c t = Pictures [Color (col ruleC) (rrect x y w h (h / 2)), Color (col c) (rrect x y (max 4 (w * d2f (clampv t 0 1))) h (h / 2))]

-- ---- いちばん大きいものの番号（同点なら小さい番号）
lsq :: [[Double]] -> [Double] -> [Double]     -- 最小二乗法：X·w ≒ y の w（解けなければ全部 0）
lsq x y = maybe (map (const 0) (headOr [] x)) (U.toList . fB) (lsFit (V.fromList (map U.fromList x)) (U.fromList y))
