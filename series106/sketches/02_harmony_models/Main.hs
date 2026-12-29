-- ============================================
-- 02 調和の「理論」はいくつもある ─ 同じ配色に、3 つの模型がちがう点をつける（どれも、この教材で決めた模型）。
--   型 = 色相の輪の上で、決まった型（となり・向かい・三つ）にはまるほどよい
--   近さ = 色の差（ΔE）が小さいほどよい　　はっきり = となりどうしの明るさの差が大きいほどよい
-- ムーンとスペンサー（1944）は「あいまいな差」をさけると調和すると考えた。のちに、その区分には異論も出た。
-- スペース 次の配色　← → 色あいを回す　1〜3 ならべかえに使う模型　A 自動　R 最初から　S 画面を保存（SVG）
-- （調和の感じ方は、人・時代・使う場所で変わる。正解の点数ではない。配色の作り方は series84）
-- ============================================
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.List (foldl', sort, sortBy)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

type Lch = (Double, Double, Double)           -- 明るさ L*、あざやかさ C*、色あい h

palettes :: [(String, [Lch])]                 -- ★ 配色：(名前, (L*, C*, h) × 4)
palettes =
  [ ("inside celadon", [(82, 14, 165), (70, 20, 168), (57, 22, 172), (44, 20, 176)])
  , ("sunset", [(80, 38, 80), (66, 50, 58), (50, 48, 36), (34, 34, 15)])
  , ("cobalt and ash white", [(92, 5, 90), (28, 44, 285), (86, 12, 265), (40, 46, 283)])
  , ("iron and celadon", [(72, 24, 170), (42, 38, 50), (80, 16, 168), (32, 26, 48)])
  , ("three glazes", [(62, 42, 30), (62, 42, 150), (62, 42, 270), (74, 30, 30)])
  , ("sand", [(74, 14, 78), (71, 17, 72), (77, 12, 84), (73, 16, 66)])
  , ("mixed", [(70, 48, 100), (55, 44, 325), (62, 34, 205), (48, 46, 20)])
  , ("clear steps", [(95, 6, 85), (68, 30, 75), (42, 32, 255), (14, 14, 280)]) ]

hueTypes :: [(String, [P2])]                  -- 色相の型：(中心, 半分の幅)
hueTypes = [("neighbours", [(0, 18)]), ("opposites", [(0, 8), (180, 8)]), ("triad", [(0, 6), (120, 6), (240, 6)])]

models :: [(String, RGB)]                     -- 3 つの模型：型にはまる・差が近い・はっきり
models = [("template", cobaltC), ("close", celadonC), ("contrast", ironC)]

nPal :: Int
nPal = length palettes

data World = World { wCur, wRot, wBy :: !Int, wAuto :: !Bool, wClock :: !Double, wView :: Seen }

data Seen = Seen { sCols :: [Lab], sScore :: [Double], sFit :: Fit2, sZone :: [Int] }   -- いま見ている配色の色・点・合う型・色あいの差の区分

start02 :: World
start02 = look (World 0 0 0 True 0 (Seen [] [] (Fit2 0 0 0) []))

look :: World -> World                        -- 配色か回転が変わったときだけ計算し直す
look w = w { wView = Seen cs (score cs) (fitHue cs) [ length (filter (== k) zs) | k <- [1, 2, 3 :: Int] ] }
  where cs = colsOf (wCur w) (i2d (wRot w))
        zs = [ zoneOf (angGap (hueDeg p) (hueDeg q)) | (p, q) <- pairsOf cs ]

colsOf :: Int -> Double -> [Lab]
colsOf i rot = [ safeLch l c (h + rot) | (l, c, h) <- snd (at' palettes i ("", [])) ]

angGap :: Double -> Double -> Double          -- 角度の差（0〜180）
angGap a b = if d > 180 then 360 - d else d
  where e = abs (a - b)
        d = e - 360 * i2d (floorI (e / 360))

data Fit2 = Fit2 { fOut :: !Double, fType, fTurn :: !Int }

-- 型を 1° ずつ回して、いちばんよくはまる向きをさがす。はみ出しは、あざやかさで重みづけた平均の角度
fitHue :: [Lab] -> Fit2
fitHue cs = foldl' better (Fit2 1e9 0 0) [ (k, t, r) | (k, (_, t)) <- zip [0 ..] hueTypes, r <- [0 .. 359] ]
  where
    hs = [ (hueDeg c, chromaOf c) | c <- cs ]
    total = let s = sum' (map snd hs) in if s == 0 then 1 else s
    better b (k, t, r) = if s < fOut b - 1e-9 then Fit2 s k r else b
      where s = sum' [ w * foldl' (\m (c, half) -> min m (max 0 (angGap h (c + i2d r) - half))) 1e9 t | (h, w) <- hs ] / total

pairsOf :: [a] -> [(a, a)]
pairsOf xs = case xs of
  [] -> []
  (x : rest) -> [ (x, y) | y <- rest ] ++ pairsOf rest

score :: [Lab] -> [Double]                    -- 3 つの点（0〜100）
score cs = [100 * exp (negate (fOut (fitHue cs)) / 12), 100 * exp (negate (meanOf [ deltaE p q | (p, q) <- pairsOf cs ]) / 40), 100 * (1 - exp (negate gap / 10))]
  where ls = sort (map lL cs)
        gap = foldl' min 1e9 (zipWith (-) (drop 1 ls) ls)

table :: [[Double]]                           -- 8 つの配色の点
table = [ score (colsOf i 0) | i <- [0 .. nPal - 1] ]

cellOf :: Int -> Int -> Double                -- 配色 p の、模型 k の点
cellOf p k = at' (at' table p []) k 0

orders :: [[Int]]                             -- 模型ごとの順位（点の高い順、同点なら番号順）
orders = [ sortBy (\a b -> compare (cellOf b k) (cellOf a k) <> compare a b) [0 .. nPal - 1] | k <- [0, 1, 2] ]

rankOf :: Int -> Int -> Int                   -- 模型 k での、配色 p の順位（0 から）
rankOf k p = length (takeWhile (/= p) (at' orders k []))

-- 色あいの差：1 あいまい、2 似ている、3 はっきりちがう（ムーン–スペンサーの考え方をまねた、この教材の区切り）
zoneOf :: Double -> Int
zoneOf d | d < 25 = 1
         | d < 43 = 2
         | d < 100 = 1
         | otherwise = 3

main :: IO ()
main = runSketch (sketch "106-02 Many theories of harmony" start02)
  { skBack  = col paperC
  , skStart = \_ -> printSelfTest selfTest >> pure start02
  , skStep  = \_ dt w -> pure (step dt w)
  , skDraw  = draw
  , skEvent = event }

step :: Float -> World -> World
step dt w
  | not (wAuto w) = w
  | t > 4 = look w { wClock = 0, wCur = cur, wBy = if cur == 0 then (wBy w + 1) `mod` 3 else wBy w }
  | otherwise = w { wClock = t }
  where t = wClock w + secs dt
        cur = (wCur w + 1) `mod` nPal

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Many theories of harmony: same palette, different scores"
      ("SPACE: next   LEFT/RIGHT: turn hues (" ++ show (wRot w) ++ " deg)   1-3: model (" ++ fst (model (wBy w)) ++ ")   A: auto " ++ onOff (wAuto w) ++ "   R: restart   S: save")
  -- 左上：配色を焼きもののしま模様に
  , Pictures [ fillL c (rectTL (x + i2f i * wd / 4) y (wd / 4 + 1) h) | (i, c) <- zip [0 :: Int ..] cs ]
  , Pictures [ Pictures [fillL (pickC (i + 2)) (circleAt cx (y + h / 2) (wd / 6)), fillL (pickC (i + 1)) (circleAt cx (y + h / 2) (wd / 13))] | i <- [0 .. 3], let cx = x + (i2f i + 0.5) * wd / 4 ]
  , txt 19 inkC x (y + h + 28) (fst (at' palettes (wCur w) ("", [])))
  , Pictures [ Pictures [txt 14 inkC x yy nm, barAt (x + 92) (yy - 12) (wd - 140) 14 c (v / 100), txtR 16 inkC (x + wd) yy (fmtN v 0)]
             | (k, (nm, c), v) <- zip3 [0 :: Int ..] models (sScore sn), let yy = y + h + 60 + 30 * i2f k ]
  -- 左下：色相の輪と型
  , Translate rx ry hueRing
  , Pictures [ Color (colA 50 cobaltC) (wedge rx ry 72 (rad (a + half)) (rad (a - half))) | (c, half) <- snd ty, let a = c + i2d (fTurn fh) ]
  , Pictures [ Pictures [fillL c (circleAt px py 17), Color (col inkC) (ringAt px py 17 1.5)] | c <- cs, let { r = 78 * d2f (clampv (chromaOf c / 55) 0.2 0.92); a = rad (hueDeg c); px = rx + r * cos a; py = ry + r * sin a } ]
  , txt 15 cobaltC (x + 200) (ry - 60) ("best template: " ++ fst ty), txt 14 dimC (x + 200) (ry - 38) ("outside by " ++ fmtN (fOut fh) 1 ++ " deg")
  , txt 14 inkC (x + 200) (ry - 6) "hue gaps of the 6 pairs:"
  , txt 14 inkC (x + 200) (ry + 16) ("similar " ++ zn 1 ++ "  contrast " ++ zn 2 ++ "  ambiguous " ++ zn 0)
  , txt 14 dimC (x + 200) (ry + 38) "(after Moon-Spencer, simplified)"
  -- 右：8 つの配色の順位が、模型ごとに入れかわる
  , Pictures [ txtC (if k == wBy w then 18 else 15) (if k == wBy w then c else dimC) (colX k + tw / 2) (top - 14) nm | (k, (nm, c)) <- zip [0 ..] models ]
  , Pictures [ Color (col (if i == wCur w then inkC else ruleC)) (polyline (if i == wCur w then 3 else 1.5) (bend (colX k + tw, rowY (rankOf k i)) (colX (k + 1), rowY (rankOf (k + 1) i)))) | i <- [ j | j <- [0 .. nPal - 1], j /= wCur w ] ++ [wCur w], k <- [0, 1] ]
  , Pictures [ strip k r p | (k, ps) <- zip [0 ..] orders, (r, p) <- zip [0 ..] ps ]
  , Pictures [ txtR 14 dimC (gx0' + 20) (rowY r + 4) (show (r + 1)) | r <- [0 .. nPal - 1] ]
  , txt 14 inkC gx0' (envH env - 58) "Top = highest score. Another model, another winner:"
  , txt 14 inkC gx0' (envH env - 38) "no score is 'the right answer' for harmony."
  , drawSelfTest env selfTest ]
  where
    sn = wView w
    cs = sCols sn
    fh = sFit sn
    ty = at' hueTypes (fType fh) ("", [])
    model k = at' models k ("", inkC)
    pickC i = at' cs (i `mod` 4) (Lab 50 0 0)
    zn k = show (at' (sZone sn) k 0)
    fillL c p = Color (col (labCol c)) p
    (x, y) = (40, 100)
    wd = envW env * 0.4
    h = envH env * 0.36
    (rx, ry) = (x + 100, envH env - 118)
    gx0' = envW env * 0.4 + 100
    top = 142
    rh = (envH env - top - 96) / i2f nPal
    cw = (envW env - gx0' - 90) / 3
    tw = cw * 0.66
    colX k = gx0' + 30 + i2f k * cw + cw * 0.16
    rowY r = top + (i2f r + 0.5) * rh
    bend (xa, ya) (xb, yb) = [ (xa + (xb - xa) * (1.5 * u * v * v + 1.5 * u * u * v + u * u * u), ya + (yb - ya) * (3 * u * u * v + u * u * u)) | i <- [0 .. 16 :: Int], let { u = i2f i / 16; v = 1 - u } ]
    strip k r p = Pictures
      [ Pictures [ fillL c (rectTL (sx + i2f i * tw / 4) sy (tw / 4 + 0.6) sh) | (i, c) <- zip [0 :: Int ..] (at' baseCols p []) ]
      , if p == wCur w then Color (col inkC) (rrLine 3 (sx - 2) (sy - 2) (tw + 4) (sh + 4) 3) else Blank
      , txt 14 dimC (sx + 2) (sy + sh + 19) (fmtN (cellOf p k) 0) ]
      where { sx = colX k; sy = rowY r - rh * 0.34; sh = rh * 0.56 }

baseCols :: [[Lab]]
baseCols = [ colsOf i 0 | i <- [0 .. nPal - 1] ]

rad :: Double -> Float                        -- 色あいの角度 → 画面の角度（y が下向きなので符号が逆）
rad a = d2f (negate a * pi / 180)

hueRing :: Picture
hueRing = Pictures [ Color (col (labCol (safeLch 70 40 (i2d a)))) (thickLine 7 (p (i2d a)) (p (i2d a + 6.6))) | a <- [0, 6 .. 354 :: Int] ]
  where p a = (78 * cos (rad a), 78 * sin (rad a))

nextPal :: World -> World
nextPal w = look w { wCur = (wCur w + 1) `mod` nPal, wRot = 0, wAuto = False }

event :: Env -> Event -> World -> IO World
event env ev w
  | Just _ <- clickOf env ev = pure (nextPal w)
  | otherwise = case keyOf ev of
      Just (KC ' ') -> pure (nextPal w)
      Just (KC c) | c `elem` "123" -> pure w { wBy = fromEnum c - fromEnum '1' }
      Just KL -> pure (look w { wRot = (wRot w + 350) `mod` 360, wAuto = False })
      Just KR -> pure (look w { wRot = (wRot w + 10) `mod` 360, wAuto = False })
      Just (KC 'a') -> pure w { wAuto = not (wAuto w) }
      Just (KC 'r') -> pure start02
      Just (KC 's') -> saveSvg "harmony_models" env (draw env w) >> pure w
      _ -> pure w

-- ---------- やってみよう ----------
-- 1. 3 つの模型の点が、いちばんばらばらになる配色はどれ？　3 つとも高い配色はある？
-- 2. ← → で全体の色あいを回そう。「型」の点がほとんど変わらないのはなぜ？
--    （少し変わるのは、画面で出せない色のあざやかさを下げるから）
-- 3. 自分が好きな配色を palettes に足そう。どの模型があなたの回答に近い？　それは「正しい」という意味だろうか
-- 4. ★ hueTypes に自分の型（たとえば 4 方向）を足してみよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("用意した 8 つの配色は、すべてそのまま画面で出せる色", all (all (\(l, c, h) -> inGamut (lchLab l c h)) . snd) palettes)
  , ("どの点も 0〜100", length table == 8 && all (all (\v -> v >= 0 && v <= 100 + 1e-9)) table)
  , ("それぞれの模型は、自分の理想の配色にいちばん高い点をつける", and [ all (\p -> cellOf p k <= own k + 1e-9) [0 .. nPal - 1] | k <- [0, 1, 2] ] && near (own 0) 100 1e-6 && near (own 1) 100 1e-6)
  , ("模型を変えると、4 位以上も順位が動く配色がある", move 1 2 >= 4 && move 0 2 >= 4)
  , ("全部の色あいを同じだけ回しても、3 つの点は変わらない", length a == 3 && and (zipWith (\u v -> near u v 1e-6) a (score (glaze 37))))
  , ("色の順番を入れかえても、点は変わらない", and (zipWith (\u v -> near u v 1e-9) a (score [ at' q i (Lab 0 0 0) | i <- [2, 0, 3, 1] ])))
  , ("色あいの差の区分：10° と 70° はあいまい、35° は似ている、150° ははっきり", map zoneOf [10, 70, 35, 150] == [1, 1, 2, 3]) ]
  where
    -- それぞれの模型の理想：型 = ぴったりの三角（はみ出し 0）、近さ = 4 色とも同じ、はっきり = 明るさを等間隔に大きく離す
    ideal = [[ lchLab (60 + 4 * i) 25 (h + 10) | (i, h) <- zip [0 ..] [0, 120, 240, 0] ], replicate 4 (Lab 60 10 10), [ Lab l 0 0 | l <- [5, 35, 65, 95] ]]
    own k = at' (score (at' ideal k [])) k 0
    move i j = maximum (0 : [ abs (rankOf i p - rankOf j p) | p <- [0 .. nPal - 1] ])
    glaze t = [ lchLab l 20 (h + t) | (l, _, h) <- snd (at' palettes 4 ("", [])) ]
    q = glaze 0
    a = score q

-- ==================================================
-- ここから下は「印象の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（釉薬：灰白の地、鉄の茶色の文字、青磁とコバルト）
type P2 = (Double, Double)                    -- 平面の点（負荷量なら、軸 1 と軸 2 の目もり）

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

floorI :: Double -> Int
floorI v = floor (clampv v (-1e15) 1e15)

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

sq :: Double -> Double
sq v = v * v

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

ringAt :: Float -> Float -> Float -> Float -> Picture   -- 直径 d、太さ wt の輪
ringAt x y d wt = Translate x y (ring (max 0 d / 2) wt)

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

deltaE :: Lab -> Lab -> Double                -- 色の差（CIE 1976）
deltaE (Lab a b c) (Lab x y z) = sqrt (sq (a - x) + sq (b - y) + sq (c - z))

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

-- 横の帯グラフ：地の色の上に、割合 t（0〜1）だけ色 c
barAt :: Float -> Float -> Float -> Float -> RGB -> Double -> Picture
barAt x y w h c t = Pictures [Color (col ruleC) (rrect x y w h (h / 2)), Color (col c) (rrect x y (max 4 (w * d2f (clampv t 0 1))) h (h / 2))]

-- 扇形（中心 (cx, cy)、半径 r、角度 a〜b [ラジアン、画面で時計回り]）
wedge :: Float -> Float -> Float -> Float -> Float -> Picture
wedge cx cy r a b = Polygon ((cx, cy) : [ (cx + r * cos t, cy + r * sin t) | k <- [0 .. 12 :: Int], let t = a + (b - a) * i2f k / 12 ])
