-- ============================================
-- 07 美を 1 つの式で？ ─ バーコフ『Aesthetic Measure』（1933）は、美の度合い M = 秩序 O ÷ 複雑さ C という式を考えた。
-- 多角形では　O = V + E + R + HV − F　（左右対称・つりあい・回転対称・水平垂直の網・こまった形）、
-- 　　　　　　C = 辺をのせる直線の本数。　正方形なら O = 1 + 1 + 2 + 2 = 6、C = 4、M = 1.5。
-- E・R・HV・F の細かい決まりは簡単にした（README に数え方）。傾けると、とたんに点が下がる。
-- ← → 傾ける　↑↓ 形　0 傾きを戻す　A 自動　R 最初から　S 画面を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.List (foldl', sortBy)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

polys :: [(String, [P2])]                     -- ★ 形を足せる（反時計回り、y は上向き）
polys =
  [ ("square", rotP (regular 4) 45), ("rectangle", [(-1.2, -0.7), (1.2, -0.7), (1.2, 0.7), (-1.2, 0.7)]), ("triangle", regular 3)
  , ("rhombus", [(0, -1.15), (0.72, 0), (0, 1.15), (-0.72, 0)]), ("pentagon", regular 5), ("hexagon", rotP (regular 6) 30), ("octagon", rotP (regular 8) 22.5)
  , ("cross", [(-0.4, -1.2), (0.4, -1.2), (0.4, -0.4), (1.2, -0.4), (1.2, 0.4), (0.4, 0.4), (0.4, 1.2), (-0.4, 1.2), (-0.4, 0.4), (-1.2, 0.4), (-1.2, -0.4), (-0.4, -0.4)])
  , ("5-star", star 5 0.381966 90), ("6-star", star 6 0.57735 0)
  , ("L shape", [(-0.9, -1.1), (0.9, -1.1), (0.9, -0.3), (0, -0.3), (0, 1.1), (-0.9, 1.1)]), ("skew quad", [(-0.95, -0.9), (1.05, -0.9), (0.85, 0.95), (-0.8, 1.1)]) ]

nPoly :: Int
nPoly = length polys

polyAt :: Int -> [P2]
polyAt i = snd (at' polys i ("", []))

regular :: Int -> [P2]                        -- 正 n 角形
regular n = [ (1.2 * cos a, 1.2 * sin a) | i <- [0 .. n - 1], let a = pi / 2 + 2 * pi * i2d i / i2d n ]

star :: Int -> Double -> Double -> [P2]       -- とがりが n 個の星（k = 内側の半径の割合）
star n k deg = [ (r * cos a, r * sin a) | i <- [0 .. 2 * n - 1], let { a = deg * pi / 180 + pi * i2d i / i2d n; r = 1.25 * (if odd i then k else 1) } ]

rotP :: [P2] -> Double -> [P2]
rotP v deg = [ (x * c - y * s, x * s + y * c) | (x, y) <- v ]
  where { c = cos (deg * pi / 180); s = sin (deg * pi / 180) }

data World = World { wPoly :: !Int, wTilt, wClock :: !Double, wAuto :: !Bool, wCurve :: [P2] }

start07 :: World
start07 = sweep (World 0 0 0 True [])

sweep :: World -> World                       -- −45°〜45° に傾けたときの M
sweep w = w { wCurve = forceList [ (d, bM (birk (rotP (polyAt (wPoly w)) d))) | d <- [-45 .. 45] ] }

edges :: [P2] -> [(P2, P2)]
edges v = zip v (drop 1 v ++ take 1 v)

centroid :: [P2] -> P2                        -- 重心
centroid v = (sx / (6 * a), sy / (6 * a))
  where (a, sx, sy) = foldl' (\(!s, !x, !y) ((px, py), (qx, qy)) -> let c = px * qy - qx * py in (s + c / 2, x + (px + qx) * c, y + (py + qy) * c)) (0, 0, 0) (edges v)

dist :: P2 -> P2 -> Double
dist (a, b) (c, d) = hypot (a - c) (b - d)

sameSet :: [P2] -> [P2] -> Bool               -- 頂点がぴったり重なるか
sameSet a b = all (\p -> any (\q -> dist p q < 1e-3) b) a

type Ln = (Double, Double, Double)            -- 直線：法線 (nx, ny) と、原点からの距離 d

linesOf :: [P2] -> [Ln]                       -- 辺をのせる直線（同じ直線にのる辺は 1 本）
linesOf = foldl' add [] . edges
  where
    add o ((px, py), (qx, qy)) = if any same o then o else o ++ [(nx, ny, d)]
      where
        l = hypot (qx - px) (qy - py)
        (mx, my) = ((qy - py) / l, negate (qx - px) / l)
        flipped = mx < -1e-6 || (abs mx <= 1e-6 && my < 0)
        (nx, ny) = if flipped then (negate mx, negate my) else (mx, my)
        d = nx * px + ny * py
        same (a, b, c) = hypot (a - nx) (b - ny) < 1e-3 && abs (c - d) < 1e-3

data Birk = Birk { bV, bE, bR, bHV, bF, bO, bM :: !Double, bC, bQ :: !Int, bLn :: [Ln], bCen :: !P2, bFoot :: !(Double, Double, Double) }

birk :: [P2] -> Birk                          -- M = O / C、O = V + E + R + HV − F
birk v = Birk vv ee rr hh ff o (o / i2d c) c q ln cen (a, b, lo)
  where
    cen@(cx, cy) = centroid v
    w = [ (x - cx, y - cy) | (x, y) <- v ]
    ln = linesOf w
    c = length ln
    o = vv + ee + rr + hh - ff
    vv = if sameSet [ (negate x, y) | (x, y) <- w ] w then 1 else 0
    q = foldl' (\s k -> if sameSet (rotP w (360 / i2d k)) w then k else s) 1 [2 .. 12]
    rr | q > 6 = 3                            -- R：回転対称の位数 q の半分（最大 3）
       | q > 1 = i2d q / 2
       | otherwise = 0
    lo = minOf (map snd w)
    foot = [ x | (x, y) <- w, y < lo + 1e-3 ]
    (a, b) = (minOf foot, maxOf foot)
    wide = maxOf (map fst w) - minOf (map fst w)
    ee | b - a < 1e-3 = if abs a < 1e-3 then 0 else -1   -- E：重心が底の上に、ゆとりをもってのっていれば 1
       | a < negate wide / 6 && b > wide / 6 = 1
       | a <= 1e-3 && b >= -1e-3 = 0
       | otherwise = -1
    dirs = foldl' count [] [ fmod (atan2 y x * 180 / pi + 360) 180 | (x, y, _) <- ln ]
    close s t = abs (fmod (s - t + 270) 180 - 90) < 0.1
    count ds t = case break (\(s, _) -> close s t) ds of
      (xs, (s, n) : ys) -> xs ++ (s, n + 1) : ys
      (xs, []) -> xs ++ [(t, 1 :: Int)]
    hh | all (\(t, _) -> t < 0.1 || t > 179.9 || abs (t - 90) < 0.1) dirs = 2      -- HV：全部が水平・垂直なら 2、左右に同じ傾きの平行線の網なら 1
       | length dirs <= 3 && all (\(t, n) -> n >= 2 && any (\(s, _) -> close s (180 - t)) dirs) dirs = 1
       | otherwise = 0
    ds2 = [ dist p r | (i, p) <- zip [0 :: Int ..] w, (j, r) <- zip [0 ..] w, j < i ]
    ff = (if foldl' min 1e9 ds2 < foldl' max 0 ds2 / 10 then 1 else 0) + (if any (\t -> t < 20 || t > 160) angles then 1 else 0)
    angles = [ abs (atan2 (ux * ty - uy * tx) (ux * tx + uy * ty)) * 180 / pi | ((px, py), (x, y), (sx, sy)) <- zip3 (drop (length w - 1) w ++ w) w (drop 1 w ++ take 1 w), let { (ux, uy) = (px - x, py - y); (tx, ty) = (sx - x, sy - y) } ]

fmod :: Double -> Double -> Double            -- 割った余り（0 以上の数だけに使う）
fmod x m = x - m * i2d (floorI (x / m))

ranking :: [(Int, Double)]                    -- 傾けないときの M の大きい順
ranking = sortBy (\(i, a) (j, b) -> compare b a <> compare i j) [ (i, bM (birk (polyAt i))) | i <- [0 .. nPoly - 1] ]

main :: IO ()
main = runSketch (sketch "106-07 Beauty in one formula" start07)
  { skBack  = col paperC
  , skStart = \_ -> printSelfTest selfTest >> pure start07
  , skStep  = \_ dt w -> pure (step dt w)
  , skDraw  = draw
  , skEvent = event }

step :: Float -> World -> World
step dt w
  | not (wAuto w) = w
  | t > 6 = go 1 w
  | otherwise = w { wClock = t, wTilt = if t < 2.4 then 0 else i2d (jsRound (16 * sin ((t - 2.4) / 3.6 * pi))) }
  where t = wClock w + secs dt

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Beauty in one formula? Birkhoff's M = O / C"
      ("LEFT/RIGHT: tilt (" ++ fmtN (wTilt w) 0 ++ " deg)   UP/DOWN: shape (" ++ fst (at' polys (wPoly w) ("", [])) ++ ")   0: no tilt   A: auto " ++ onOff (wAuto w) ++ "   R: restart   S: save")
  , panelBox 46 104 s s
  , Color (col (mixCol sheetC cobaltC 0.5)) (Pictures [ clipLine (cx + d2f nx * d2f d * k, cy - d2f ny * d2f d * k) (d2f ny, d2f nx) | (nx, ny, d) <- bLn b ])   -- 辺をのせる直線（C を数える）
  , Color (col celadonC) (fillPoly (map pos v))
  , if bV b > 0 then Color white (dashLine 1.5 (cx, 112) (cx, 104 + s - 8)) else Blank
  , Color (col inkC) (circleAt cx cy 8)
  , Color (col ironC) (rectTL (cx + d2f fa * k - 3) (cy - d2f lo * k + 2) (d2f (fb - fa) * k + 6) 6)
  -- 左下：項の表
  , Pictures [ Pictures [txt 14 inkC 50 yy nm, txtR 15 (if v' > 0 then ironC else dimC) (50 + s * 0.56) yy (plusN v' 1)] | (i, (nm, v')) <- zip [0 :: Int ..] rows, let yy = y + 25 * i2f i ]
  , txt 18 ironC (50 + s * 0.64) (y + 8) ("O = " ++ fmtN (bO b) 1), txt 15 cobaltC (50 + s * 0.64) (y + 38) ("C = " ++ show (bC b) ++ " (blue)"), txt 26 inkC (50 + s * 0.64) (y + 84) ("M = " ++ fmtN (bM b) 2)
  , txt 14 dimC 50 (y + 138) "dot: centroid   brown: base   dashes: axis"
  -- 右上：12 の形を M の順に
  , txt 15 inkC gx1 112 "sorted by M (no tilt)"
  , Pictures [ Pictures [ if on then Pictures [Color (col sheetC) (rrect (px - cw * 0.47) (py - ch * 0.38) (cw * 0.94) (ch * 0.96) 8), Color (col ironC) (rrLine 2 (px - cw * 0.47) (py - ch * 0.38) (cw * 0.94) (ch * 0.96) 8)] else Blank
                        , Color (col (if on then ironC else (150, 178, 164))) (Translate px (py - 4) (thumb i (ch * 0.2)))
                        , txtC 14 (if on then inkC else dimC) px (py + ch * 0.39) (fst (at' polys i ("", []))), txtC 14 inkC px (py + ch * 0.53) (fmtN m 2) ]
             | (n, (i, m)) <- zip [0 :: Int ..] ranking, let { px = gx1 + (i2f (n `mod` 6) + 0.5) * cw; py = 128 + i2f (n `div` 6) * ch + ch * 0.4; on = i == wPoly w } ]
  -- 右下：傾けると M がどう変わるか
  , plotAxes g "M of this shape when tilted" "tilt [deg]" [-45, -30, -15, 0, 15, 30, 45] [0, 0.5, 1, 1.5]
  , Color (col dimC) (Line [(gx g, gY g 0), (gx g + gw g, gY g 0)])
  , Pictures [ dotAt g (col cobaltC) 5 d m | (d, m) <- wCurve w ], dotAt g (col ironC) 14 (clampv (wTilt w) (-45) 45) (bM b)
  , txt 15 inkC tx ty "Not seen by the formula"
  , Pictures [ txt 14 dimC tx (ty + 28 + 22 * i2f i) t | (i, t) <- zip [0 :: Int ..] ["- colour, size, material", "- what the shape is for", "- a tiny tilt or skew looks", "  nearly the same, but the", "  score falls a lot"] ]
  , Pictures [ Color (col c) (rectTL (tx + 66 * i2f i + (58 - q) / 2) (ty + 146 + (58 - q) / 2) q q) | (i, (q, c)) <- zip [0 :: Int ..] [(58, cobaltC), (44, amberC), (30, ironC)] ]
  , txt 14 inkC tx (ty + 226) "each has M = 1.50"
  , drawSelfTest env selfTest ]
  where
    v = rotP (polyAt (wPoly w)) (wTilt w)
    b = birk v
    s = min (envH env * 0.5) (envW env * 0.33)
    (cx, cy, k) = (46 + s / 2, 104 + s / 2, s * 0.32)
    pos (x, y') = (cx + d2f (x - fst (bCen b)) * k, cy - d2f (y' - snd (bCen b)) * k)
    (fa, fb, lo) = bFoot b
    y = 104 + s + 32
    rows = [("V mirror", bV b), ("E balance", bE b), (if bQ b > 1 then "R " ++ show (bQ b) ++ "-fold turn" else "R no turn", bR b), ("HV level grid", bHV b), ("F awkward", negate (bF b))]
    gx1 = 46 + s + 60
    wd = envW env - gx1 - 40
    cw = wd / 6
    ch = min 122 (envH env * 0.25)
    g = G (gx1 + 36) (128 + 2 * ch + 46) (wd * 0.52) (envH env - (128 + 2 * ch + 46) - 100) (-45) 45 (-0.5) 1.6
    tx = gx1 + wd * 0.52 + 64
    ty = gy g + 14
    -- 点 p を通り向き d の直線を、窓の中だけ描く
    clipLine (px, py) (dx, dy) = if t1 > t0 then polyline 1.2 [(px + dx * t0, py + dy * t0), (px + dx * t1, py + dy * t1)] else Blank
      where
        (t0, t1) = foldl' cut (-2 * s, 2 * s) [(dx, 46 - px, 46 + s - px), (dy, 104 - py, 104 + s - py)]
        cut (u, u') (d, l, h) | abs d < 1e-6 = if l <= 0 && h >= 0 then (u, u') else (0, 0)
                              | otherwise = (max u (min (l / d) (h / d)), min u' (max (l / d) (h / d)))

thumb :: Int -> Float -> Picture              -- 小さな絵（三角形への分割は 1 度だけ）
thumb i s = Scale s (negate s) (at' thumbs i Blank)

thumbs :: [Picture]
thumbs = [ fillPoly [ (d2f x, d2f y) | (x, y) <- v ] | (_, v) <- polys ]

go :: Int -> World -> World
go d w = sweep w { wPoly = (wPoly w + d + nPoly) `mod` nPoly, wTilt = 0, wClock = 0 }

event :: Env -> Event -> World -> IO World
event env ev w
  | Just _ <- clickOf env ev = pure (go 1 man)
  | otherwise = case keyOf ev of
      Just KL -> pure man { wTilt = min 45 (wTilt w + 1) }
      Just KR -> pure man { wTilt = max (-45) (wTilt w - 1) }
      Just KU -> pure (go (-1) man)
      Just KD -> pure (go 1 man)
      Just (KC '0') -> pure man { wTilt = 0 }
      Just (KC 'a') -> pure w { wAuto = not (wAuto w), wClock = 0 }
      Just (KC 'r') -> pure start07
      Just (KC 's') -> saveSvg "birkhoff" env (draw env w) >> pure w
      _ -> pure w
  where man = w { wAuto = False }

-- ---------- やってみよう ----------
-- 1. 正方形を 1° だけ傾けよう。見た目はほとんど同じなのに、M はどうなる？　45° では？
-- 2. M の順番は、あなたの好きな順番と合う？　合わない形はどれ？　式はそれをなぜ低く（高く）見る？
-- 3. 辺が少ないほど M は大きくなりやすい。「単純なほど美しい」と言ってよいだろうか
-- 4. ★ polys に自分の多角形を足して、M がいちばん大きい形をさがそう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("正方形：O = 6、C = 4、M = 1.5", is 0 6 4 && near (bM (b 0)) 1.5 1e-12 && map ($ b 0) [bV, bE, bR, bHV, bF] == [1, 1, 2, 2, 0])
  , ("この教材の数え方：長方形 5/4、正三角形 3.5/3、正五角形 4.5/5、正六角形 6/6", is 1 5 4 && is 2 3.5 3 && is 4 4.5 5 && is 5 6 6)
  , ("辺が同じ直線にのると C が減る：十字は 12 辺で 8 本、五角の星は 10 辺で 5 本、六角の星は 12 辺で 6 本", map (bC . b) [7, 8, 9] == [8, 5, 6] && length (polyAt 7) == 12)
  , ("正方形は 90° 回しても 1.5、1° だけ傾けると 1 以下に落ちる", near (bM (birk (rotP (polyAt 0) 90))) 1.5 1e-9 && bM r1 < 1 && bR r1 == 2)
  , ("大きさを 3 倍にして動かしても、M は変わらない（式は大きさを見ない）", and [ near (bM (birk [ (x * 3 + 5, y * 3 - 2) | (x, y) <- polyAt i ])) (bM (b i)) 1e-9 | i <- [0 .. nPoly - 1] ])
  , ("いびつな四角は対称の点が 0 で、正方形より M が低い", bV (b 11) == 0 && bR (b 11) == 0 && bM (b 11) < 0.6)
  , ("頂点が近すぎる形には、F（こまった形）の減点がつく", bF (birk [(-1, 0), (1, 0), (0.98, 0.1), (-1, 0.08)]) >= 1) ]
  where
    b = birk . polyAt
    is i o c = near (bO (b i)) o 1e-9 && bC (b i) == c
    r1 = birk (rotP (polyAt 0) 1)

-- ==================================================
-- ここから下は「印象の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（釉薬：灰白の地、鉄の茶色の文字、青磁とコバルト）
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

amberC :: RGB
amberC = (196, 148, 62)                       -- 飴色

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

mixCol :: RGB -> RGB -> Double -> RGB         -- a から b へ t だけ混ぜる
mixCol (a, b, c) (x, y, z) t = (m a x, m b y, m c z)
  where m p q = p + (q - p) * d2f t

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

floorI :: Double -> Int
floorI v = floor (clampv v (-1e15) 1e15)

-- JavaScript の Math.round（.5 は大きいほうへ）
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

maxOf, minOf :: [Double] -> Double            -- 最大と最小（空なら ∓∞）
maxOf = foldl' max (-1 / 0)
minOf = foldl' min (1 / 0)

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

near :: Double -> Double -> Double -> Bool    -- a と b の差が tol 以内
near a b tol = isFin a && abs (a - b) <= tol

-- リストの要素を全部、今すぐ計算する
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs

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

plusN :: Double -> Int -> String              -- プラスのときは + を付ける
plusN v d = (if v > 0 then "+" else "") ++ fmtN v d

-- 有効数字 k 桁の整数 n と 10 の指数 e（|v| ≈ n × 10^(e − k + 1)）
digitsOf :: Int -> Double -> (Integer, Int)
digitsOf k v
  | n1 >= top = (n1 `div` 10, e1 + 1)
  | otherwise = (n1, e1)
  where
    a = toRational (abs v)
    top = 10 ^ k :: Integer
    pick e = (floor (a / (10 ^^ (e - k + 1)) + 1 / 2) :: Integer, e)
    e0 = floor (logBase 10 (abs v)) :: Int
    (n1, e1) = case pick e0 of
      (n, e) | n >= top -> pick (e + 1)
             | n < top `div` 10 -> pick (e - 1)
             | otherwise -> (n, e)

-- 有効数字 k 桁に丸めた数（JavaScript の +v.toPrecision(k)）
roundPrec :: Int -> Double -> Double
roundPrec k v
  | not (isFin v) || v == 0 = 0
  | otherwise = let (n, e) = digitsOf k v in signum v * fromRational (fromIntegral n * 10 ^^ (e - k + 1))

-- 目もりの数字（有効数字 3 桁、小数 2 桁まで。うしろの 0 は書かない）
tickN :: Double -> String
tickN v = if '.' `elem` s then dropEnd (== '.') (dropEnd (== '0') s) else s
  where s = fmtN (roundPrec 3 v) 2
        dropEnd p = reverse . dropWhile p . reverse

secs :: Float -> Double                       -- 1 フレームの長さ（長すぎるときは 0.05 秒で切る）
secs dt = clampv (realToFrac dt) 0 0.05

onOff :: Bool -> String
onOff b = if b then "on" else "off"

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

unitPos :: Double -> Double -> Double -> Float
unitPos v a b = d2f (clampv ((v - a) / (b - a)) (-0.02) 1.02)

gX, gY :: G -> Double -> Float
gX g v = gx g + unitPos v (gx0 g) (gx1 g) * gw g
gY g v = gy g + gh g - unitPos v (gy0 g) (gy1 g) * gh g

-- カード・題（左上）・横軸の名前（右下）・目もりの数字
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g ttl xl xt yt = Pictures
  [ sheetBox (gx g) (gy g) (gw g) (gh g)
  , Pictures [ txtC 14 dimC (gX g v) (gy g + gh g + 19) (tickN v) | v <- xt ]
  , Pictures [ txtR 14 dimC (gx g - 6) (gY g v + 5) (tickN v) | v <- yt ]
  , txt 14 inkC (gx g) (gy g - 10) ttl
  , txtR 14 dimC (gx g + gw g) (gy g + gh g + 38) xl ]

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

-- 値 (vx, vy) の位置に直径 d の点
dotAt :: G -> Color -> Float -> Double -> Double -> Picture
dotAt g c d vx vy = Color c (circleAt (gX g vx) (gY g vy) d)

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

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

sheetBox :: Float -> Float -> Float -> Float -> Picture -- うすい板（四角）
sheetBox x y w h = Pictures [Color (colA 26 (120, 104, 70)) (rectTL (x + 3) (y + 4) w h), Color (col sheetC) (rectTL x y w h), Color (col ruleC) (frameTL 1 x y w h)]

dashLine :: Float -> (Float, Float) -> (Float, Float) -> Picture  -- 点線（線 5、すき間 5）
dashLine wt (x1, y1) (x2, y2) = Pictures [ lineW wt (p s) (p (min l (s + 5))) | l > 0, s <- takeWhile (< l) (iterate (+ 10) 0) ]
  where
    l = dist2 (x1, y1) (x2, y2)
    p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)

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

-- へこみのある多角形を塗る：gloss の Polygon はへこみのない形しか正しく塗れないので、耳（三角形）を 1 つずつ切りとる
fillPoly :: [Point] -> Picture
fillPoly ps0 = Pictures (go (length ps0 * length ps0) (if area ps0 < 0 then reverse ps0 else ps0))
  where
    area ps = sum (zipWith (\(a, b) (c, d) -> a * d - b * c) ps (drop 1 ps ++ take 1 ps))
    crs (ax, ay) (bx, by) (cx, cy) = (bx - ax) * (cy - ay) - (by - ay) * (cx - ax)
    go :: Int -> [Point] -> [Picture]
    go k ps = case ps of
      (a : b : c : rest)
        | null rest || k <= 0 -> [Polygon ps]
        | crs a b c >= 0 && not (any (inside a b c) rest) -> Polygon [a, b, c] : go (k - 1) (a : c : rest)
        | otherwise -> go (k - 1) (b : c : rest ++ [a])
      _ -> []
    inside a b c p = p /= a && p /= b && p /= c && crs a b p >= 0 && crs b c p >= 0 && crs c a p >= 0
