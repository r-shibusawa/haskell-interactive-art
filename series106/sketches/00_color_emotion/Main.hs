-- ============================================
-- 00 1 つの色の印象 ─ 色を 3 つの数（明るさ L*・赤み a*・黄み b*）で表すと、印象も式で見積もれる。
-- 活動・重さ・あたたかさの 3 つの式は、オウ、ルオら（2004）が発表したもの。色の平面の上に、印象の等高線を重ねる。
-- 斜線の所は、その明るさでは画面で出せない色（切りつめずに、そのまま示す）。
-- マウス 色をえらぶ　↑↓ 明るさ L*　1〜3 重ねる印象　A 自動　R 最初から　S 画面を保存（SVG）
-- （実験室で色の紙を見た、英国と中国の参加者の評価から作られた式。いつでも・だれにでも当てはまるわけではない。色空間は series84）
-- ============================================
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl')
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32, Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

lim :: Double                                 -- a*, b* の範囲（±100）
lim = 100

nGrid, nPix :: Int                            -- 等高線の目の細かさと、色の平面の画素
nGrid = 48
nPix = 160

names :: [String]
names = ["activity", "weight", "warmth"]

data World = World { wL, wA, wB, wClock :: !Double, wShow :: !Int, wAuto :: !Bool, wPlane, wIso :: Picture }

start00 :: World
start00 = remake World { wL = 62, wA = 30, wB = 40, wClock = 0, wShow = 2, wAuto = True, wPlane = Blank, wIso = Blank }

-- 明るさ L* か、重ねる印象が変わったときだけ、色の平面と等高線を作り直す
remake :: World -> World
remake w = w { wPlane = planePic (wL w), wIso = isoPic (wL w) (wShow w) }

ouOne :: Int -> Lab -> Double
ouOne k = case k of { 0 -> ouActivity; 1 -> ouWeight; _ -> ouHeat }

planePic :: Double -> Picture
planePic l = pixelImage nPix nPix 1 one
  where
    unit v = (i2d v + 0.5) / i2d nPix * 2 - 1
    one x y
      | inGamut q = px8 (labCol q)
      | (x + y) `mod` 8 < 2 = (214, 207, 193)   -- 出せない色は斜線
      | otherwise = (230, 225, 213)
      where q = Lab l (unit x * lim) (negate (unit y) * lim)

isoPic :: Double -> Int -> Picture             -- 0.5 ごとの等高線（1000 × 1000 の大きさで作り、描くときに縮める）
isoPic l k = Pictures [ if lev == 0 then Color (col inkC) (Pictures [ thickLine 5 a b | (a, b) <- seg lev ]) else Color (colA 120 inkC) (Pictures [ Line [a, b] | (a, b) <- seg lev ])
                      | i <- [-8 .. 12 :: Int], let lev = i2d i * 0.5 ]
  where
    seg = isoLines grid nGrid 0 0 1000 1000
    unit v = i2d v / i2d nGrid * 2 - 1
    grid = U.fromList [ ouOne k (Lab l (unit i * lim) (negate (unit j) * lim)) | j <- [0 .. nGrid], i <- [0 .. nGrid] ]

box :: Env -> (Float, Float, Float)            -- 色の平面の左上と大きさ
box env = (56, 112, min (envH env - 216) (envW env * 0.45))

main :: IO ()
main = runSketch (sketch "106-00 Impression of one colour" start00)
  { skBack  = col paperC
  , skStart = \_ -> printSelfTest selfTest >> pure start00
  , skStep  = \_ dt w -> pure (step dt w)
  , skDraw  = draw
  , skEvent = event }

step :: Float -> World -> World               -- 自動：色あいを 1 周 24 秒でめぐる。あざやかさもゆっくり変わる
step dt w
  | not (wAuto w) = w
  | otherwise = w { wClock = t, wA = lA q, wB = lB q }
  where
    t = wClock w + secs dt
    q = safeLch (wL w) (42 + 26 * sin (t * 0.37)) (t * 15 + 40)

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Impression of one colour: contour lines on the colour plane"
      ("mouse: pick a colour   UP/DOWN: lightness L* = " ++ fmtN (wL w) 0 ++ "   1-3: impression (" ++ at' names (wShow w) "" ++ ")   A: auto " ++ onOff (wAuto w) ++ "   R: restart   S: save")
  , imageAt nPix nPix bx by s s (wPlane w)
  , Translate bx by (Scale (s / 1000) (s / 1000) (wIso w))
  , Color (col ruleC) (frameTL 1 bx by s s)
  , txt 14 dimC bx (by - 8) "yellowness b* (up)"
  , txtR 14 dimC (bx + s) (by + s + 20) "redness a* (right)"
  , txt 14 dimC bx (by + s + 44) ("thick line: " ++ at' names (wShow w) "" ++ " = 0, thin lines: every 0.5")
  , txt 14 dimC bx (by + s + 64) "hatched: the screen cannot show it at this L*"
  , Color (col (255, 255, 255)) (ringAt px py 20 4), Color (col inkC) (ringAt px py 24 2)
  , Color (col ruleC) (circleAt cx (cy + 8) (r + 14)), Color (col (250, 248, 242)) (circleAt cx cy (r + 14))
  , if inGamut q then Color (col (labCol q)) (circleAt cx cy r) else Pictures [Color (col dimC) (ringAt cx cy r 1), txtC 14 dimC cx cy "not on this screen"]
  , txtC 14 inkC cx y ("L* " ++ fmtN (wL w) 0 ++ "  a* " ++ fmtN (wA w) 0 ++ "  b* " ++ fmtN (wB w) 0 ++ "  C* " ++ fmtN (chromaOf q) 0 ++ "  hue " ++ fmtN (hueDeg q) 0 ++ " deg")
  , Pictures [ Pictures [ meterBar (x0 + 10) yy (wd - 90) ws v 3 (if k == wShow w then ironC else celadonC), txtR 17 inkC (x0 + wd) (yy + 6) (plusN v 2) ]
             | (k, ws, v) <- zip3 [0 ..] ouWords (ouAll q), let yy = y + 58 + i2f k * 62 ]
  , txt 14 dimC x0 (y + 232) "Formulas (Ou, Luo et al. 2004) from one lab study."
  , txt 14 dimC x0 (y + 252) "Impressions vary with person, culture, context."
  , drawSelfTest env selfTest ]
  where
    (bx, by, s) = box env
    q = Lab (wL w) (wA w) (wB w)
    px = bx + d2f ((wA w / lim + 1) / 2) * s
    py = by + d2f ((1 - wB w / lim) / 2) * s
    x0 = bx + s + 70
    wd = envW env - x0 - 50
    r = min (wd * 0.62) (envH env * 0.36)
    cx = x0 + wd * 0.5
    cy = by + r / 2 + 6
    y = cy + r / 2 + 40

pick :: Env -> (Float, Float) -> World -> World   -- 平面の中を押したら、その色に
pick env (mx, my) w
  | mx < bx || mx > bx + s || my < by || my > by + s = w
  | otherwise = w { wAuto = False, wA = (f2d ((mx - bx) / s) * 2 - 1) * lim, wB = (1 - f2d ((my - by) / s) * 2) * lim }
  where (bx, by, s) = box env

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventMotion _ | envDown env -> pure (pick env (mousePos env) w)
  _ | Just p <- clickOf env ev -> pure (pick env p w)
  _ -> case keyOf ev of
    Just (KC c) | c `elem` "123" -> pure (remake w { wShow = fromEnum c - fromEnum '1' })
    Just KU -> pure (remake w { wL = min 95 (wL w + 3) })
    Just KD -> pure (remake w { wL = max 8 (wL w - 3) })
    Just (KC 'a') -> pure w { wAuto = not (wAuto w) }
    Just (KC 'r') -> pure start00
    Just (KC 's') -> saveSvg "color_emotion" env (draw env w) >> pure w
    _ -> pure w

-- ---------- やってみよう ----------
-- 1. 「あたたかさ」の線がいちばん高いのは、どの色あい？　赤ではなく、少し黄みによるのを確かめよう
-- 2. 2（重さ）にして ↑↓ を押そう。重さをいちばん変えるのは、明るさ・色あい・あざやかさのどれ？
-- 3. 1（活動）の値がいちばん小さくなるのは、どんな色？　なぜ「まん中の灰色」に近いのだろう
-- 4. 自分の感じ方と式の答えがちがう色をさがそう。ちがってよい。式は、ある実験の平均にすぎない

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("sRGB → Lab → sRGB で元にもどる（500 色、1e-6 以内）", length cs == 500 && maxOf [ max (abs (a - x)) (max (abs (b - y)) (abs (c - z))) | rgb@(a, b, c) <- cs, let (x, y, z) = labToRgb (rgbToLab rgb) ] < 1e-6)
  , ("白は (100, 0, 0)、黒は (0, 0, 0)", same (rgbToLab (1, 1, 1)) (Lab 100 0 0) && same (rgbToLab (0, 0, 0)) (Lab 0 0 0))
  -- 手で計算した 3 色：(50, 0, 40)、(50, 3, 17)、(20, 0, −50)
  , ("手計算 1：L* 50、a* 0、b* 40 → 活動 −1.098、重さ 0.643、あたたかさ 0.293", hand (Lab 50 0 40) [-1.098, 0.643, 0.293])
  , ("手計算 2：活動の式は (50, 3, 17) でちょうど −2.1（いちばん小さい値）", near (ouActivity (Lab 50 3 17)) (-2.1) 1e-12 && all (\q -> ouActivity q > -2.1) [Lab 60 3 17, Lab 50 9 17, Lab 50 3 30, Lab 40 0 0])
  , ("手計算 3：L* 20、a* 0、b* −50 → 活動 1.294、重さ 0.957、あたたかさ −1.507", hand (Lab 20 0 (-50)) [1.294, 0.957, -1.507])
  , ("同じあざやかさなら、いちばんあたたかいのは h = 50°、いちばんつめたいのは 230°", argMax heats == 50 && argMax (map negate heats) == 230)
  , ("明るさ L* が 5 上がるごとに、重さは 0.2 ずつ減る", and [ near (ouWeight (Lab l 20 (-10)) - ouWeight (Lab (l + 5) 20 (-10))) 0.2 1e-9 | l <- [10, 15 .. 90] ])
  , ("出せない色を見分け、safeLch は明るさと色あいを変えずに出せる色にする", not (inGamut (Lab 60 (-90) 0)) && inGamut v2 && lL v2 == 60 && near (hueDeg v2) 180 1e-6 && chromaOf v2 > 20 && chromaOf v2 < 90) ]
  where
    cs = withSeed 100 (mapR (const ((,,) <$> rnd <*> rnd <*> rnd)) [1 .. 500 :: Int])
    same (Lab a b c) (Lab x y z) = near a x 1e-9 && near b y 1e-9 && near c z 1e-9
    hand q vs = and (zipWith (\a b -> near a b 0.001) (ouAll q) vs)
    heats = [ ouHeat (lchLab 60 40 h) | h <- [0 .. 359] ]
    v2 = safeLch 60 90 180

-- ==================================================
-- ここから下は「印象の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（釉薬：灰白の地、鉄の茶色の文字、青磁とコバルト）
type Vec = U.Vector Double                    -- 数の列

type RGB = (Float, Float, Float)

paperC :: RGB
paperC = (238, 234, 224)                      -- 背景（灰白の釉薬）

ruleC :: RGB
ruleC = (208, 200, 185)                       -- けい線

inkC :: RGB
inkC = (58, 42, 34)                           -- 文字（濃い鉄の茶色）

dimC :: RGB
dimC = (112, 97, 85)                          -- うすい文字

celadonC :: RGB
celadonC = (92, 142, 124)                     -- 青磁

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

f2d :: Float -> Double
f2d = realToFrac

i2d :: Int -> Double
i2d = fromIntegral

i2f :: Int -> Float
i2f = fromIntegral

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

sq :: Double -> Double
sq v = v * v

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

near :: Double -> Double -> Double -> Bool    -- a と b の差が tol 以内
near a b tol = isFin a && abs (a - b) <= tol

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

mapR :: (a -> R b) -> [a] -> R [b]            -- 前から順に引いて、結果を集める
mapR f = go []
  where go acc xs = case xs of
          [] -> pure (reverse acc)
          (x : rest) -> f x >>= \y -> y `seq` go (y : acc) rest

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

mousePos :: Env -> (Float, Float)             -- p5.js の mouseX, mouseY
mousePos env = let (mx, my) = envMouse env in (mx + envW env / 2, envH env / 2 - my)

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

ringAt :: Float -> Float -> Float -> Float -> Picture   -- 直径 d、太さ wt の輪
ringAt x y d wt = Translate x y (ring (max 0 d / 2) wt)

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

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

-- ---- 色の計算：sRGB（0〜1）↔ XYZ（D65）↔ CIELAB。画面で出せない色は切りつめず、そのまま返す（inGamut で調べる）
data Lab = Lab { lL, lA, lB :: !Double } deriving Eq   -- 明るさ L*、赤み a*、黄み b*

type D3 = (Double, Double, Double)

data M3 = M3 !D3 !D3 !D3                      -- 3 × 3 の行列（行が 3 つ）

mul3 :: M3 -> D3 -> D3
mul3 (M3 r s t) v = (d3 r v, d3 s v, d3 t v)
  where d3 (a, b, c) (x, y, z) = a * x + b * y + c * z

rgb2xyz, xyz2rgb :: M3
rgb2xyz = M3 (0.4124564, 0.3575761, 0.1804375) (0.2126729, 0.7151522, 0.072175) (0.0193339, 0.119192, 0.9503041)
xyz2rgb = M3 (q (e * i - f * h), q (c * h - b * i), q (b * f - c * e)) (q (f * g - d * i), q (a * i - c * g), q (c * d - a * f)) (q (d * h - e * g), q (b * g - a * h), q (a * e - b * d))
  where                                       -- 逆行列（余因子 ÷ 行列式）
    M3 (a, b, c) (d, e, f) (g, h, i) = rgb2xyz
    q v = v / (a * (e * i - f * h) - b * (d * i - f * g) + c * (d * h - e * g))

xyzW :: D3                                    -- 白 (1, 1, 1) の XYZ
xyzW = mul3 rgb2xyz (1, 1, 1)

toLin, fromLin :: Double -> Double
toLin v = if v <= 0.04045 then v / 12.92 else ((v + 0.055) / 1.055) ** 2.4
fromLin v = if v <= 0.0031308 then 12.92 * v else 1.055 * v ** (1 / 2.4) - 0.055

rgbToLab :: D3 -> Lab                         -- (r, g, b)（0〜1）→ Lab
rgbToLab (r, g, b) = Lab (116 * fy - 16) (500 * (fx - fy)) (200 * (fy - fz))
  where
    (x, y, z) = mul3 rgb2xyz (toLin r, toLin g, toLin b)
    (xw, yw, zw) = xyzW
    f t = if t > 216 / 24389 then t ** (1 / 3) else ((24389 / 27) * t + 16) / 116
    (fx, fy, fz) = (f (x / xw), f (y / yw), f (z / zw))

labToRgb :: Lab -> D3                         -- Lab → (r, g, b)。0〜1 の外なら、画面で出せない色
labToRgb (Lab l a b) = (fromLin r, fromLin g, fromLin e)
  where
    fy = (l + 16) / 116
    (xw, yw, zw) = xyzW
    k f = if f > 6 / 29 then f * f * f else (116 * f - 16) / (24389 / 27)
    (r, g, e) = mul3 xyz2rgb (k (fy + a / 500) * xw, k fy * yw, k (fy - b / 200) * zw)

inGamut :: Lab -> Bool                        -- 画面で出せる色か
inGamut q = ok r && ok g && ok b
  where { (r, g, b) = labToRgb q; ok v = v >= -1e-6 && v <= 1 + 1e-6 }

chromaOf, hueDeg :: Lab -> Double             -- あざやかさ C* と、色あい h [度]
chromaOf q = hypot (lA q) (lB q)
hueDeg q = let h = atan2 (lB q) (lA q) * 180 / pi in if h < 0 then h + 360 else h

lchLab :: Double -> Double -> Double -> Lab   -- 明るさ・あざやかさ・色あい → Lab
lchLab l c h = Lab l (c * cos (h * pi / 180)) (c * sin (h * pi / 180))

-- 出せない色なら、明るさと色あいはそのままで、あざやかさだけを下げる（二分法）
safeLch :: Double -> Double -> Double -> Lab
safeLch l c h
  | inGamut (lchLab l c h) = lchLab l c h
  | otherwise = go (24 :: Int) 0 c
  where go k lo hi | k == 0 = lchLab l lo h
                   | inGamut (lchLab l m h) = go (k - 1) m hi
                   | otherwise = go (k - 1) lo m
          where m = (lo + hi) / 2

labCol :: Lab -> RGB                          -- 塗る色（0〜255）
labCol q = let (r, g, b) = labToRgb q in (f r, f g, f b)
  where f v = d2f (255 * clampv v 0 1)

-- ---- 1 色の印象の 3 つの式（オウ、ルオら 2004。実験室で色の紙を見た英国と中国の参加者の評価から作られた式）
ouActivity :: Lab -> Double                   -- ＋ 活動的　− おとなしい
ouActivity (Lab l a b) = -2.1 + 0.06 * sqrt (sq (l - 50) + sq (a - 3) + sq ((b - 17) / 1.4))

-- ＋ 重い　− 軽い。無彩色（C* ≒ 0）は色あい h が決まらないので、cos の項を 0 とした（この教材の決めごと）
ouWeight :: Lab -> Double
ouWeight q = -1.8 + 0.04 * (100 - lL q) + (if chromaOf q < 1e-3 then 0 else 0.45 * cos ((hueDeg q - 100) * pi / 180))

ouHeat :: Lab -> Double                       -- ＋ あたたかい　− つめたい
ouHeat q = -0.5 + 0.02 * chromaOf q ** 1.07 * cos ((hueDeg q - 50) * pi / 180)

ouAll :: Lab -> [Double]
ouAll q = [ouActivity q, ouWeight q, ouHeat q]

ouWords :: [(String, String)]                 -- − 側と ＋ 側のことば
ouWords = [("calm", "active"), ("light", "heavy"), ("cool", "warm")]

-- ---- 印象のものさし（左のことば ─ 右のことば）
meterBar :: Float -> Float -> Float -> (String, String) -> Double -> Double -> RGB -> Picture   -- v は −lim〜lim
meterBar x y w (lw, rw) v lim c = Pictures
  [ Color (col ruleC) (rrect x (y - 3) w 6 3), Color (col dimC) (rectTL (x + w / 2 - 1) (y - 9) 2 18)
  , Color (col c) (Pictures [rectTL (min px (x + w / 2)) (y - 3) (abs (px - x - w / 2)) 6, circleAt px y 16])
  , txt 14 dimC x (y - 14) lw, txtR 14 dimC (x + w) (y - 14) rw ]
  where px = x + w * d2f (clampv (0.5 + v / (2 * lim)) 0 1)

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

-- 画像 pic（pixelImage で作った gw × gh 画素）を、左上 (x, y)・大きさ w × h に置く
imageAt :: Int -> Int -> Float -> Float -> Float -> Float -> Picture -> Picture
imageAt iw ih x y w h pic = Translate (x + w / 2) (y + h / 2) (Scale (w / i2f iw) (negate h / i2f ih) pic)

w8 :: Float -> Word8
w8 v = fromIntegral (c8 v)

px8 :: RGB -> (Word8, Word8, Word8)
px8 (r, g, b) = (w8 r, w8 g, w8 b)

-- ---- 等高線（マーチングスクエア）：g は (n+1) × (n+1) の値、x, y, w, h に描く線分の列
isoLines :: Vec -> Int -> Float -> Float -> Float -> Float -> Double -> [(Point, Point)]
isoLines g n x y w h lev = concat [ pairs (cut i j) | j <- [0 .. n - 1], i <- [0 .. n - 1] ]
  where
    corner = [(0, 0), (1, 0), (1, 1), (0, 1)] :: [(Int, Int)]
    cut i j = [ (x + (i2f i + p a c t) / i2f n * w, y + (i2f j + p b d t) / i2f n * h)
              | ((a, b), (c, d)) <- zip corner (drop 1 corner ++ take 1 corner)
              , let { u = val (i + a) (j + b) - lev; v = val (i + c) (j + d) - lev }, (u >= 0) /= (v >= 0), let t = d2f (u / (u - v)) ]
    val i j = ix g (j * (n + 1) + i)
    p a c t = i2f a + (i2f c - i2f a) * t
    pairs ps = case ps of
      (a : b : rest) -> (a, b) : pairs rest
      _ -> []

-- ---- いちばん大きいものの番号（同点なら小さい番号）
argMax :: [Double] -> Int
argMax xs = case zip [0 ..] xs of
  [] -> 0
  (p : ps) -> fst (foldl' (\a b -> if snd b > snd a then b else a) p ps)
