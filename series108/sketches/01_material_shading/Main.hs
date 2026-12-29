-- ============================================
-- 01 金属・ゴム・布・陶器 ─ 形も、あかりも同じ壺。ちがうのは、光の返し方の 4 つの数だけ。
--   明るさ = 拡散 × (面と光の向きの合い方) + 鏡面 × (鏡の向きの合い方)^鋭さ + ふち × (横を向いた度合い)³
-- 4 つの数の組に「金属」「布」と名前をつけたのは、この教材で決めた模型。本物の材料は、もっと複雑に光を返す。
-- 1〜4 材料をえらぶ　↑↓ つまみをえらぶ　← → つまみを動かす　B かたち　マウスを押す：あかりの場所　A 自動　R はじめから　S 画面を保存（SVG）
-- （光の計算のつづきは series85）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.List (foldl')
import Data.Maybe (fromMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

data Refl = Refl { rDiff, rSpec, rSharp, rRim :: !Double }   -- 光の返し方の 4 つの数

names :: [String]
names = ["metal", "rubber", "cloth", "ceramic"]

presets :: [Refl]                             -- ★ 拡散、鏡面、鋭さ（0〜1）、ふち
presets = [Refl 0.16 1.3 0.36 0.5, Refl 0.42 0.22 0.12 0.05, Refl 0.68 0 0.05 0.85, Refl 0.66 0.85 0.86 0.12]

baseCol :: [L3]                               -- 地の色
baseCol = [(0.66, 0.6, 0.5), (0.13, 0.15, 0.18), (0.56, 0.2, 0.13), (0.3, 0.52, 0.6)]

tints :: [Double]                             -- ハイライトに地の色がつくか（金属だけ）
tints = [1, 0, 0, 0]

knobMax :: [Double]
knobMax = [1, 1.5, 1, 1.2]

preOf :: Int -> Refl
preOf i = at' presets i (Refl 0 0 0 0)

colOf :: Int -> L3
colOf i = at' baseCol i (0, 0, 0)

getK :: Int -> Refl -> Double                 -- i 番目のつまみ
getK i (Refl a b c d) = at' [a, b, c, d] i 0

setK :: Int -> Double -> Refl -> Refl
setK i v r = case i of { 0 -> r { rDiff = v }; 1 -> r { rSpec = v }; 2 -> r { rSharp = v }; _ -> r { rRim = v } }

bigW, bigH, smW, smH :: Int
bigW = 240
bigH = 290
smW = 95
smH = 115

data World = World
  { wCom :: !Com, wSel, wKnob, wForm :: !Int, wCur :: !Refl, wCol :: !L3, wTint, wAz, wEl, wClock :: !Double
  , wNb, wNs :: !Norms, wTurn :: !Int, wSmall :: !(V.Vector Picture) }   -- 大小の壺の法線、小さい絵（1 フレームに 1 枚ずつ描き直す）

start01 :: World
start01 = World com0 0 1 0 (preOf 0) (colOf 0) 1 (-2.2) 0.8 0 nb ns 0 (V.generate 4 (\k -> unitSmall ns k (-2.2) 0.8))
  where (nb, ns) = shapes 0

shapes :: Int -> (Norms, Norms)
shapes f = (potNormals bigW bigH f, potNormals smW smH f)

profileOf :: Double -> Int -> Double          -- 壺の半径（u = 0 上 → 1 下）。折れ目を少しなめらかに
profileOf u f = if f == 1 then rawPro u f else sum' [ rawPro (clampv (u + k * 0.012) 0 1) f | k <- [-3 .. 3] ] / 7

rawPro :: Double -> Int -> Double
rawPro u f
  | f == 1 = sqrt (max 0 (1 - sq (2 * u - 1))) * 0.98                                          -- 球
  | f == 2 = 0.44 + 0.3 * sin (3 * pi * u + 0.4) * (0.5 + 0.5 * u) + 0.12 * u                  -- くびれた壺
  | u < 0.17 = 0.36 + 0.9 * (0.17 - u) ** 1.5 * 2.2                                            -- 花びん
  | otherwise = 0.36 + 0.58 * max 0 (sin (pi * clampv ((u - 0.17) / 0.98) 0 1)) ** 1.15 + 0.12 * max 0 (u - 0.8)

-- 横から見た壺：画素ごとの法線（外は z < 0。すぐ外は、色をまぜる割合を −z に入れておく）
potNormals :: Int -> Int -> Int -> Norms
potNormals w h f = U.generate (w * h) one
  where
    half = i2d w / 2
    rr = half * 0.98
    hh = if f == 1 then 2 * rr * 0.98 else i2d h * 0.92
    y0 = (i2d h - hh) / 2
    e = 0.004
    rows = U.generate h (\j -> let { u = (i2d j + 0.5 - y0) / hh; r = if u > 0 && u < 1 then rr * profileOf u f else 0 }
                               in (r, if r > 0 then rr * (profileOf (min 0.999 (u + e)) f - profileOf (max 0.001 (u - e)) f) / (2 * e * hh) else 0))
    one o
      | r <= 1 = (0, 0, -1)
      | abs x >= r + 1 = (0, 0, -1)
      | abs x >= r = (if x > 0 then 1 else -1, 0, negate (max 1e-6 (r + 1 - abs x)))
      | otherwise = let { s = x / r; c = sqrt (1 - s * s); q = 1 / sqrt (1 + dr * dr) } in (s * q, negate dr * q, c * q)
      where { (j, i) = o `quotRem` w; x = i2d i + 0.5 - half; (r, dr) = rows U.! j }

sharpP :: Double -> Double                    -- 鋭さ 0〜1 → べき乗の数 2〜約 300
sharpP k = 2 ** (1 + 7.2 * k)

three :: L3 -> L3 -> Refl -> L3               -- 拡散・鏡面・ふち
three n@(_, _, nz) l m = (0.9 * rDiff m * diffPart n l, rSpec m * specPart n (halfVec l) (sharpP (rSharp m)), 0.7 * rRim m * rimPart nz)

totalL :: L3 -> L3 -> Refl -> Double
totalL n l m = let (a, b, c) = three n l m in a + b + c

halfAngle :: Double -> Double                 -- ハイライトの明るさが半分になる角度
halfAngle k = acos (0.5 ** (1 / sharpP k))

unitPot :: Int -> Int -> Norms -> Refl -> L3 -> Double -> Double -> Double -> Picture
unitPot w h ns m (cr, cg, cb) tint az el = unitImg w h (\i j -> px (U.unsafeIndex ns (j * w + i)))
  where
    l1 = lightAt az el
    l2 = lightAt (az + 2.5) 0.35
    ha = halfVec l1
    hb = halfVec l2
    p = sharpP (rSharp m)
    cut = specCut p
    (br, bg, bb) = (0.81, 0.75, 0.65) :: L3   -- 背景（麻の色）
    tc c = mixv 1 (c * 1.35) tint
    (tr, tg, tb) = (tc cr, tc cg, tc cb)
    px (x, y, z)
      | z < 0 && x == 0 = lightPix br bg bb
      | otherwise = lightPix (one cr tr br) (one cg tg bg) (one cb tb bb)
      where
        cov = if z < 0 then negate z else 1
        z' = if z < 0 then 0 else z
        n = (x, y, z')
        !d = 0.9 * rDiff m * (diffPart n l1 + 0.25 * diffPart n l2) + 0.05
        !s = rSpec m * (specFast cut n ha p + 0.35 * specFast cut n hb p)
        !r = 0.7 * rRim m * rimPart z'
        one c t b = (c * (d + r) * 1.15 + s * t + 0.12 * r) * cov + b * (1 - cov)

unitSmall :: Norms -> Int -> Double -> Double -> Picture
unitSmall ns k = unitPot smW smH ns (preOf k) (colOf k) (at' tints k 0)

main :: IO ()
main = runSketch (sketch "108-01 Material shading" start01)
  { skBack  = col linenC
  , skStart = \_ -> printSelfTest selfTest >> pure start01
  , skStep  = \env dt w -> pure (step env (secs dt) w)
  , skDraw  = draw
  , skEvent = event }

step :: Env -> Double -> World -> World
step env dt w0 = pic `seq` w3 { wTurn = (wTurn w3 + 1) `mod` 4, wSmall = wSmall w3 V.// [(wTurn w3, pic)] }
  where
    auto = cAuto (wCom w0)
    ease = 1 - exp (negate dt * 5)
    c = wClock w0 + dt
    w1 = if auto then w0 { wClock = c, wAz = wAz w0 + dt * 0.5, wEl = 0.8, wSel = floorI (c / 4) `mod` 4 } else w0
    s = wSel w1
    mixK i = mixv (getK i (wCur w1)) (getK i (preOf s)) ease
    w2 = w1 { wCur = if auto then Refl (mixK 0) (mixK 1) (mixK 2) (mixK 3) else wCur w1, wCol = mixL (wCol w1) (colOf s) ease, wTint = mixv (wTint w1) (at' tints s 0) ease }
    w3 | envDown env = let { (mx, my) = mousePos env; dx = mx - f2d (envW env) * 0.24; dy = my - f2d (envH env) * 0.45 }
                       in w2 { wAz = atan2 dy dx, wEl = clampv (1.35 - hypot dx dy / (f2d (envH env) * 0.55)) 0.25 1.35 }
       | otherwise = w2
    !pic = unitSmall (wNs w3) (wTurn w3) (wAz w3) (wEl w3)

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Metal, rubber, cloth, ceramic: only 4 numbers differ" "1-4: material   up/down: knob   left/right: move it   B: shape   press the mouse: light   A: auto   R: restart   S: save"
  , placeImg x0 y0 bw h (unitPot bigW bigH (wNb w) cur (wCol w) (wTint w) (wAz w) (wEl w))
  , Color (col lineC) (frameTL 1 x0 y0 bw h)
  , txt 20 inkC (x0 + 18) (y0 + 32) (at' names (wSel w) "")
  , if cAuto (wCom w) || near4 then Blank else txt 14 dimC (x0 + 18) (y0 + 54) "with changed knobs"
  , Color (colA 160 deepC) (dashLine 1.5 (x0, ly) (x0 + bw, ly))   -- この横線にそって明るさをはかる
  , Pictures (map small [0 .. 3])
  , Pictures [ knobRow rx (y2 + i2f i * 32) rw n (getK i cur / at' knobMax i 1) (fmtN (getK i cur) 2) (i == wKnob w) | (i, n) <- zip [0 ..] ["diffuse", "specular", "sharp", "rim"] ]
  , txt 14 dimC rx (y2 + 132) ("highlight half-width " ++ fmtN (halfAngle (rSharp cur) * 180 / pi) 1 ++ " deg")
  , if gh g > 60 then Pictures [plotAxes g "along the dashed line: sum of 3 parts" "left edge -> right edge" [] [0, 0.5, 1, 1.5], stacked, legend (gx g + 12) (gy g + 14) [(slateC, "diffuse"), (terraC, "specular"), (glazeC, "rim")]] else Blank
  , autoBadge env (wCom w), drawSelfTest env selfTest ]
  where
    cur = wCur w
    near4 = and [ abs (getK i cur - getK i (preOf (wSel w))) < 0.02 | i <- [0 .. 3] ]
    h = min (envH env - 170) (envW env * 0.44 * i2f bigH / i2f bigW)
    bw = h * i2f bigW / i2f bigH
    (x0, y0) = (40, 100)
    ly = y0 + h * 0.52
    rx = x0 + bw + 44
    rw = envW env - rx - 36
    ch = min ((rw - 48) / 4 * i2f smH / i2f smW) (envH env * 0.24)
    cw = ch * i2f smW / i2f smH
    gap = (rw - 4 * cw) / 3
    small k = let { x = rx + i2f k * (cw + gap); on = k == wSel w } in Pictures
      [ placeImg x y0 cw ch (fromMaybe Blank (wSmall w V.!? k)), Color (col (if on then deepC else lineC)) (frameTL (if on then 4 else 1) x y0 cw ch)
      , txtC 14 (if on then inkC else dimC) (x + cw / 2) (y0 + ch + 21) (show (k + 1) ++ " " ++ at' names k "") ]
    y2 = y0 + ch + 58
    gyy = y2 + 4 * 32 + 46
    g = G (rx + 14) gyy (rw - 14) (envH env - gyy - 84) (-1) 1 0 1.6
    -- 点線にそった明るさ：拡散・鏡面・ふちを積み上げる
    row = jsRound (i2d bigH * 0.52)
    ns = [ n | i <- [0, 2 .. bigW - 1], let n@(_, _, z) = wNb w U.! (row * bigW + i), z > 0 ]
    parts = [ three n (lightAt (wAz w) (wEl w)) cur | n <- ns ]
    m = i2d (max 1 (length ns - 1))
    px k = gX g (2 * i2d k / m - 1)
    stacked = Pictures
      [ fillArea (colA 190 c) [ (px k, gY g (hi p), gY g (lo p)) | (k, p) <- zip [0 ..] parts ]
      | (c, lo, hi) <- [(slateC, const 0, \(a, _, _) -> a), (terraC, \(a, _, _) -> a, \(a, b, _) -> a + b), (glazeC, \(a, b, _) -> a + b, \(a, b, q) -> a + b + q)] ]

event :: Env -> Event -> World -> IO World
event env ev w = case (clickOf env ev, keyOf ev) of
  (Just _, _) -> pure (hand w)
  (_, Just k) -> fromMaybe (pure (key k)) (commonKey "material_shading" env k wCom (\c q -> q { wCom = c }) (const start01) draw w)
  _ -> pure w
  where
    hand q = q { wCom = manual (wCom q) }
    i = wKnob w
    top = at' knobMax i 1
    key k = case k of
      KC c | c >= '1' && c <= '4' -> let s = fromEnum c - fromEnum '1' in hand w { wSel = s, wCur = preOf s }
      KU -> hand w { wKnob = (i + 3) `mod` 4 }
      KD -> hand w { wKnob = (i + 1) `mod` 4 }
      KL -> hand w { wCur = setK i (max 0 (getK i (wCur w) - top / 20)) (wCur w) }
      KR -> hand w { wCur = setK i (min top (getK i (wCur w) + top / 20)) (wCur w) }
      KC 'b' -> let { f = (wForm w + 1) `mod` 3; (nb, ns) = shapes f } in hand w { wForm = f, wNb = nb, wNs = ns, wSmall = V.generate 4 (\q -> unitSmall ns q (wAz w) (wEl w)) }
      _ -> w

-- ---------- やってみよう ----------
-- 1. 1 の金属から、つまみを動かして 4 の陶器に見えるようにしてみよう。いちばん効いたつまみは？
-- 2. 3 の布は「ふち」が明るい。ふちを 0 にすると、何に見える？
-- 3. マウスを押して、あかりを動かそう。動かしたほうが、材料がよくわかるのはなぜ？
-- 4. B で球にすると、材料らしさは変わる？　★ presets に 5 つ目の材料（ろう・木・プラスチック）を足してみよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("法線の長さは 1（壺の中の画素が 500 個以上）", length ids > 500 && all (\(a, b, c) -> near (sqrt (a * a + b * b + c * c)) 1 1e-5) ids)
  , ("明るさは、どの材料でも、どの画素でも 0 以上", and [ a >= 0 && b >= 0 && c >= 0 | m <- presets, n <- ids, let (a, b, c) = three n l m ])
  , ("拡散・鏡面・ふちのつまみを上げるほど、全体が明るい", and [ rising [ avg (setK k q (Refl 0.4 0.4 0.5 0.3)) | q <- qs ] | k <- [0, 1, 3] ])
  , ("鋭さを上げるほど、ハイライトは小さくなる（鏡面の平均がへる）", rising (reverse sh) && lastOr 0 sh > 0)
  , ("半分の角度の式どおりに、ハイライトが半分の明るさになる", and [ near (specPart (sin a, 0, cos a) (0, 0, 1) (sharpP k)) 0.5 1e-9 | k <- [0.1, 0.5, 0.9], let a = halfAngle k ])
  , ("3 つの部品を別々に計算して足しても同じ", near (pa + pb + pc) (avg (Refl 0.3 0.6 0.5 0.4)) 1e-9 && pa > 0 && pb > 0 && pc > 0)
  , ("つまみを全部 0 にすると、まっ暗", avg (Refl 0 0 0.5 0) == 0) ]
  where
    ns = potNormals smW smH 0
    l = lightAt (-2.2) 0.8
    ids = [ n | o <- [0, 7 .. smW * smH - 1], let n@(_, _, z) = ns U.! o, z > 0 ]
    avg m = meanOf [ totalL n l m | n <- ids ]
    qs = [0.1, 0.4, 0.7, 1]
    rising v = and (zipWith (<) v (drop 1 v))
    sh = [ avg (Refl 0 1 q 0) | q <- qs ]
    (pa, pb, pc) = (avg (Refl 0.3 0 0.5 0), avg (Refl 0 0.6 0.5 0), avg (Refl 0 0 0.5 0.4))

-- ==================================================
-- ここから下は「質感の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（布と石：生成りの麻、石板のねずみ色、素焼きの赤茶、うす青の釉薬）
type RGB = (Float, Float, Float)

linenC, panelC, lineC, inkC, dimC, terraC, glazeC, deepC, slateC, ochreC, okC, badC, skinC, skinLiteC, whiteC :: RGB
linenC = (233, 226, 212)                      -- 背景（生成りの麻）
panelC = (248, 244, 236)
lineC = (208, 198, 181)
inkC = (46, 54, 64)                           -- 文字（石板の濃いねずみ色）
dimC = (104, 99, 92)
terraC = (178, 88, 56)
glazeC = (132, 176, 190)
deepC = (40, 108, 128)
slateC = (98, 112, 126)
ochreC = (192, 144, 70)
okC = (46, 112, 92)
badC = (186, 40, 40)
skinC = (222, 166, 140)
skinLiteC = (240, 206, 188)
whiteC = (255, 255, 255)

type L3 = (Double, Double, Double)            -- 光の量（赤・緑・青。1 が白）や、向き (x, y, z)

mixL :: L3 -> L3 -> Double -> L3
mixL (a, b, c) (x, y, z) t0 = (mixv a x t, mixv b y t, mixv c z t)
  where t = clampv t0 0 1

mixv :: Double -> Double -> Double -> Double
mixv a b t = a + (b - a) * t

sq :: Double -> Double
sq v = v * v

secs :: Float -> Double                       -- 1 フレームの長さ（長すぎるときは 0.05 秒で切る）
secs dt = clampv (realToFrac dt) 0 0.05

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

f2d :: Float -> Double
f2d = realToFrac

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

sum' :: [Double] -> Double                    -- 前から順に足す
sum' = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sum' xs / i2d (length xs)

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

near :: Double -> Double -> Double -> Bool    -- a と b の差が tol 以内
near a b tol = isFin a && abs (a - b) <= tol

lastOr :: a -> [a] -> a
lastOr d xs = if null xs then d else last xs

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

-- ---- 小さな画素の板。光の量（0〜1）を画面の値に直して、引きのばして描く
type Pix = (Word8, Word8, Word8)

gamTab :: U.Vector Word8                      -- 光の量（0〜1）→ 画面の値の表
gamTab = U.generate 4097 (\i -> fromIntegral (jsRound (255 * (i2d i / 4096) ** (1 / 2.2))))

toByte :: Double -> Word8
toByte v = U.unsafeIndex gamTab (if not (v > 0) then 0 else if v >= 1 then 4096 else truncate (v * 4096))

lightPix :: Double -> Double -> Double -> Pix
lightPix r g b = let { !p = toByte r; !q = toByte g; !s = toByte b } in (p, q, s)

unitImg :: Int -> Int -> (Int -> Int -> Pix) -> Picture   -- 1 × 1 の大きさの絵（中心が原点）。使い回すときは、これを取っておく
unitImg pw ph f = let !p = pixelImage pw ph 1 f in Scale (1 / i2f pw) (-1 / i2f ph) p

placeImg :: Float -> Float -> Float -> Float -> Picture -> Picture
placeImg x y w h = Translate (x + w / 2) (y + h / 2) . Scale w h

-- ---- でこぼこの面と光。面の高さは、向きのちがう波の足し算（はしとはしがつながる）
type Norms = U.Vector L3                      -- 画素ごとの法線（面に垂直な、長さ 1 の向き）

unitV :: L3 -> L3
unitV (a, b, c) = let { r = sqrt (a * a + b * b + c * c); n = if r > 0 then r else 1 } in (a / n, b / n, c / n)

halfVec :: L3 -> L3                           -- 光の向き L と目の向き (0, 0, 1) のまん中
halfVec (a, b, c) = unitV (a, b, c + 1)

lightAt :: Double -> Double -> L3             -- 方位 az、高さ el [ラジアン]
lightAt az el = (cos el * cos az, cos el * sin az, sin el)

diffPart :: L3 -> L3 -> Double                -- 拡散：どこから見ても同じ明るさ（ランバート）
diffPart (a, b, c) (x, y, z) = let v = a * x + b * y + c * z in if v > 0 then v else 0

specPart :: L3 -> L3 -> Double -> Double      -- 鏡面：鏡の向きの近くだけ光る（p が大きいほど鋭い）
specPart (a, b, c) (x, y, z) p = let v = a * x + b * y + c * z in if v > 0 then exp (p * log v) else 0

-- 絵をかくときの鏡面。10^-6 より暗い所は 0 とみなして、計算を飛ばす（cut = specCut p）
specFast :: Double -> L3 -> L3 -> Double -> Double
specFast cut (a, b, c) (x, y, z) p = let v = a * x + b * y + c * z in if v > cut then exp (p * log v) else 0

specCut :: Double -> Double
specCut p = 1e-6 ** (1 / p)

rimPart :: Double -> Double                   -- ふち：横を向いた面ほど明るい
rimPart nz = let v = 1 - clampv nz 0 1 in v * v * v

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
  [ panelBox (gx g) (gy g) (gw g) (gh g)
  , Pictures [ txtC 14 dimC (gX g v) (gy g + gh g + 19) (tickN v) | v <- xt ]
  , Pictures [ txtR 14 dimC (gx g - 6) (gY g v + 5) (tickN v) | v <- yt ]
  , txt 14 inkC (gx g) (gy g - 10) ttl
  , txtR 14 dimC (gx g + gw g) (gy g + gh g + 38) xl ]

legend :: Float -> Float -> [(RGB, String)] -> Picture
legend x y its = Pictures [ Pictures [Color (col c) (rectTL x (v - 1.5) 18 3), txt 14 inkC (x + 26) (v + 5) s] | (i, (c, s)) <- zip [0 ..] its, let v = y + 20 * i2f i ]

-- (x, 上の y, 下の y) の列の間をぬる（へこんだ形でも正しく出るように、たての帯に分ける）
fillArea :: Color -> [(Float, Float, Float)] -> Picture
fillArea c ps = Color c (Pictures [ Polygon [(x0, a0), (x1, a1), (x1, b1), (x0, b0)] | ((x0, a0, b0), (x1, a1, b1)) <- zip ps (drop 1 ps) ])

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env ps = Translate (negate (envW env) / 2) (envH env / 2) (Scale 1 (-1) (Pictures (Color (col linenC) (rectTL 0 0 (envW env) (envH env)) : ps)))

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

dashLine :: Float -> (Float, Float) -> (Float, Float) -> Picture  -- 点線（線 5、すき間 5）
dashLine wt (x1, y1) (x2, y2) = Pictures [ lineW wt (p s) (p (min l (s + 5))) | l > 0, s <- takeWhile (< l) (iterate (+ 10) 0) ]
  where
    l = dist2 (x1, y1) (x2, y2)
    p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)

mousePos :: Env -> (Double, Double)           -- p5.js の mouseX, mouseY
mousePos env = let (mx, my) = envMouse env in (f2d (mx + envW env / 2), f2d (envH env / 2 - my))

panelBox :: Float -> Float -> Float -> Float -> Picture -- うすい枠のついたカード
panelBox x y w h = Pictures [Color (col panelC) (rectTL x y w h), Color (col lineC) (frameTL 1 x y w h)]

pill :: Float -> Float -> Float -> Float -> Picture     -- 両はしの丸い棒（左上 x y、幅 w、高さ h）
pill x y w h = Pictures [rectTL (x + h / 2) y (max 0 (w - h)) h, circleAt (x + h / 2) (y + h / 2) h, circleAt (x + max h w - h / 2) (y + h / 2) h]

-- つまみ 1 本：名前、棒、値（on = えらんでいるつまみ）
knobRow :: Float -> Float -> Float -> String -> Double -> String -> Bool -> Picture
knobRow x y w name f val on = Pictures
  [ if on then Color (col inkC) (Polygon [(x, y - 11), (x, y + 1), (x + 9, y - 5)]) else Blank
  , txt 14 c1 (x + 15) y name, Color (col lineC) (pill bx (y - 8) bw 6), Color (col c) (pill bx (y - 8) (max 6 q) 6), Color (col c) (circleAt (bx + q) (y - 5) (if on then 18 else 12)), txtR 14 c1 (x + w) y val ]
  where
    c1 = if on then inkC else dimC
    c = if on then terraC else slateC
    bx = x + 112
    bw = w - 180
    q = bw * d2f (clampv f 0 1)

-- ---- 共通のキーと、音の入り切り
data Com = Com { cAuto, cOn, cUsed :: !Bool }   -- 自動デモ中か、音が入っているか、音を 1 度でも入れたか

com0 :: Com
com0 = Com True False False

manual :: Com -> Com                          -- 何かを動かしたら、自動デモを止める
manual c = c { cAuto = False }

-- A 自動　R はじめから　S 画面を保存（どれかなら Just）
commonKey :: String -> Env -> K -> (w -> Com) -> (Com -> w -> w) -> (w -> w) -> (Env -> w -> Picture) -> w -> Maybe (IO w)
commonKey file env k get put restart drawIt w = case k of
  KC 's' -> Just (saveSvg file env (drawIt env w) >> pure w)
  KC 'a' -> Just (pure (put (get w) { cAuto = not (cAuto (get w)) } w))
  KC 'r' -> Just (pure (let q = restart w in put (get w) { cAuto = True } q))
  _ -> Nothing

autoBadge :: Env -> Com -> Picture
autoBadge env c = txtR 14 (if cAuto c then terraC else dimC) (envW env - 230) (envH env - 14) (if cAuto c then "Auto demo (A: stop)" else "Manual (A: auto demo)")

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
drawSelfTest env rs = txtR 14 (if all snd rs then okC else badC) (envW env - 30) (envH env - 14) (selfTestLine rs)
