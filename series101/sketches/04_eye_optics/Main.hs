-- ============================================
-- 04 眼の光学 ─ 角膜と水晶体を「1 枚のうすいレンズ」とみなし、網膜に像を結ぶようすを光線で見る。
-- レンズの式：1/f = 1/do + 1/di（do 物までの距離、di 像までの距離。逆数の単位はジオプトリー D = 1/m）
-- 近くを見るときは水晶体を厚くして、レンズを強くする（調節）。眼の奥行きが長いと、遠くの像が網膜の手前にできる（近視の模型）。
-- ふつう教科書では、角膜から網膜まで約 24 mm の眼を「空気中で約 17 mm のレンズと網膜」に置きかえて計算する（約 59 D）。ここもその形。
-- ← → 物までの距離　↑↓ レンズの強さ　A 自動でピント　1 ふつう　2 長い眼（近視の模型）　3 短い眼（遠視の模型）
-- C 補正レンズ　P 瞳の大きさ　S 画面を保存（SVG）　（光の屈折そのものは series36）
-- ============================================
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

di0, pRest, accMax :: Double
di0 = 0.017                                   -- レンズ → 網膜の長さ [m]（空気におきかえた眼の模型）
pRest = 1 / di0                               -- 遠くにピントが合う強さ [D]（約 59 D。調節していないとき）
accMax = 10                                   -- ★ 調節できる最大の量 [D]（若い人の目安。年齢とともに小さくなる）

eyes4 :: [(String, Double)]                   -- ★ [(名前, 長さの差 m)]
eyes4 = [("normal eye", 0), ("long eye: model of near-sight", 0.001), ("short eye: model of far-sight", -0.0008)]

imageDist, needPower :: Double -> Double -> Double
imageDist power dob = 1 / (power - 1 / dob)   -- 1/di = P − 1/do（P > 1/do のとき実像）
needPower dob len = 1 / dob + 1 / len         -- 網膜（距離 len）に像を結ぶレンズの強さ

farVergence, corrPower :: Double -> Double
farVergence len = pRest - 1 / len             -- 調節なしでピントが合う物の 1/距離（0 = 無限遠、+ = 近視）
corrPower len = negate (farVergence len)      -- 眼にくっつけた補正レンズの強さ：−1 / 遠点距離 [D]

blurDiam :: Double -> Double -> Double -> Double -> Double   -- 網膜の上のぼけの直径（瞳と同じ単位）
blurDiam power dob len pup = pup * abs (1 - len * (power - 1 / dob))

autoAcc :: Double -> Double -> Double -> Double
autoAcc dob len cor = clampv (needPower dob len - cor - pRest) 0 accMax

data World = World { wDist, wAcc :: !Double, wAuto :: !Bool, wEye :: !Int, wCorr :: !Bool, wPupil :: !Double }

eyeLen, corOf, wantAcc :: World -> Double     -- 眼の長さ [m]、補正レンズ [D]、ピントを合わせるのにいる調節 [D]
eyeLen w = di0 + snd (at' eyes4 (wEye w) ("", 0))
corOf w = if wCorr w then corrPower (eyeLen w) else 0
wantAcc w = autoAcc (wDist w) (eyeLen w) (corOf w)

main :: IO ()
main = runSketch (sketch "101-04 Optics of the eye" (World 6 0 True 0 False 4))
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure (World 6 0 True 0 False 4)
  , skStep  = \_ _ w -> pure (if wAuto w then w { wAcc = wAcc w + (wantAcc w - wAcc w) * 0.15 } else w)
  , skDraw  = draw
  , skEvent = event }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env ("Optics of the eye: the lens changes its power (" ++ eyeName ++ ")")
      ("Left / Right: distance | Up / Down: lens power | A: auto focus (" ++ onOff (wAuto w) ++ ") | 1 normal, 2 long, 3 short eye | C: glasses (" ++ onOff (wCorr w) ++ ") | P: pupil | S: save")
  -- 眼と光線（たては誇張、横は 1 mm = sc ピクセル。物は遠いので距離は対数で表示）
  , Color (col dimC) (ellipseRing 3 ex cy (2 * er) 290)
  , Color (col coralC) (Translate ex cy (arcLine 6 (2 * er) 290 (-0.95) 0.95))
  , Color (col lineC) (dashLine 1 (40, cy) (rx + 60, cy))
  , Color (colA 90 (150, 214, 222)) (ellipseAt lx cy (24 + 3.4 * d2f acc) 150)   -- 水晶体（調節で厚くなる）
  , Color (col dimC) (Pictures [rectTL (lx - 5) (cy - 104) 10 (104 - ap), rectTL (lx - 5) (cy + ap) 10 (104 - ap)])   -- 虹彩（瞳の穴）
  , if wCorr w && abs cor > 0.01 then glasses else Blank
  , Color (col goldC) (arrowLine 4 (ox, cy) (ox, cy - hObj) 14)
  , Pictures [ ray (cy + k / 2 * ap * 0.96) | k <- [-2 .. 2] ]
  , if di > 0 && dix < rx + 50 then Color (col (if inF then okC else coralC)) (circleAt dix hy 10) else Blank
  , note ("object (" ++ (if dob >= 6 then "6 m or more: almost infinity" else if dob >= 1 then fmtN dob 1 ++ " m" else fmtN (dob * 100) 0 ++ " cm") ++ ")") (ox - 30) (cy + 30) goldC
  , note "lens" (lx - 20) (cy + 172) tealC
  , note "retina" (rx - 42) (cy + 152) coralC
  , note "(distance on a log scale; pupil and eye shape exaggerated)" 60 (cy + 194) dimC
  -- 網膜の像（上下さかさま、ぼけつき）
  , panelBox ix' iy iz iz
  , drawE (ix' + iz / 2) (iy + iz / 2) 130 (min 70 (d2f (b * 1000 * 0.055)))   -- ぼけ 0.018 mm = 1 ピクセルくらい
  , note "retinal image (upside down)" ix' (iy - 8) inkC
  , note (if inF then "in focus" else "blur diameter: " ++ fmtN (b * 1000) 0 ++ " um") ix' (iy + iz + 24) (if inF then okC else coralC)
  -- 数字
  , note "1/f = 1/do + 1/di   (unit of the inverses: dioptre D = 1/m)" tx ty inkC
  , note ("lens power 1/f = " ++ fmtN p 1 ++ " D = at rest " ++ fmtN pRest 1 ++ " + accommodation " ++ fmtN acc 1 ++ (if wCorr w then " + glasses " ++ fmtN cor 1 else "")) tx (ty + 30) tealC
  , note ("object side 1/do = " ++ fmtN (1 / dob) 2 ++ " D, image side 1/di = " ++ fmtN (1 / di) 1 ++ " D  ->  image at " ++ fmtN (di * 1000) 2 ++ " mm, retina at " ++ fmtN (len * 1000) 1 ++ " mm") tx (ty + 56) inkC
  , note farText tx (ty + 86) goldC
  , note ("nearest point in focus: about " ++ fmtN (100 / (pRest + accMax + cor - 1 / len)) 0 ++ " cm (model: accommodation up to " ++ showNum accMax ++ " D)") tx (ty + 112) inkC
  , if wantAcc w >= accMax - 1e-9 && not inF then note "limit of accommodation: too near to focus" tx (ty + 142) coralC else Blank
  , notes tx (ty + 172) 20 dimC ["pupil diameter " ++ showNum (wPupil w) ++ " mm (smaller pupil, smaller blur)", "a model for learning; it says nothing about your eyesight or the state of your eyes"]
  , drawSelfTest env selfTest ]
  where
    onOff c = if c then "on" else "off"
    eyeName = fst (at' eyes4 (wEye w) ("", 0))
    (dob, acc) = (wDist w, wAcc w)
    len = eyeLen w
    cor = corOf w
    p = pRest + acc + cor
    di = imageDist p dob
    b = blurDiam p dob len (wPupil w)
    inF = b < 0.02
    lx = min 560 (envW env * 0.44)
    cy = 270
    sc = 21
    rx = lx + d2f (len * 1000) * sc
    ox = lx - d2f (clampv (log (dob / 0.05) / log (6 / 0.05)) 0.12 1) * (lx - 110)   -- 距離 → 画面の位置（対数）
    hObj = 62
    ap = 14 * d2f (wPupil w)
    er = (rx - lx + 60) / 2
    ex = lx - 60 + er
    -- 物の先から出た光 → レンズ → 像の点へまっすぐ（像の高さは中心を通る光で決まる）
    dix = lx + d2f (clampv (di * 1000) (-60) 60) * sc
    hy = cy + 34 * d2f (di / len)
    ray ly = Pictures [ Color (colA 170 goldC) (Pictures [lineW 1.3 (ox, cy - hObj) (lx, ly), lineW 1.3 (lx, ly) (rx, ry)])
                      , if dix > rx then Color (colA 60 goldC) (lineW 1.3 (rx, ry) (lx + (dix - lx) * far, ly + (hy - ly) * far)) else Blank ]
      where ry = ly + (hy - ly) * (rx - lx) / (dix - lx)
            far = min 1 ((rx + 46 - lx) / max 1 (dix - lx))
    -- 補正レンズ（近視は凹、遠視は凸）。たてに 20 枚の台形に分けて塗る
    glasses = Pictures
      [ Color (colA 60 goldC) (Pictures [ Polygon [side (-1) k, side 1 k, side 1 (k + 1), side (-1) (k + 1)] | k <- [-10 .. 9] ])
      , Color (col goldC) (polyline 2 (map (side (-1)) [-10 .. 10] ++ map (side 1) [10, 9 .. -10] ++ [side (-1) (-10)]))
      , note "(as if on the eye)" (lx - 220) (cy + 104) dimC
      , note (fmtN cor 1 ++ " D") (lx - 112) (cy - 88) goldC ]
    side s k = (lx - 92 + s * (4 + (if cor < 0 then 1 else -1) * 7 * (k * k / 100 - 0.5)), cy + k * 7.5)
    ix' = min (envW env - 330) (rx + 150)
    iy = 120
    iz = 230
    (tx, ty) = (60, 520)
    fv = farVergence len
    farText | abs fv < 1e-9 = "farthest point in focus without accommodation (far point): infinity"
            | fv > 0 = "far point: " ++ fmtN (100 / fv) 0 ++ " cm (blurred beyond it)  ->  glasses -1/(far point) = " ++ fmtN cp 1 ++ " D (concave lens)"
            | otherwise = "even far objects need accommodation  ->  glasses +" ++ fmtN cp 1 ++ " D (convex lens)"
    cp = corrPower len

-- さかさまの「E」を、ぼけの円の中でずらして重ねる
drawE :: Float -> Float -> Float -> Float -> Picture
drawE cx cy sz blur = Color (colA (if n == 1 then 255 else 14) goldC) (Pictures [ Translate (r * cos q) (r * sin q) shape
  | k <- [0 .. n - 1], let { r = if n == 1 then 0 else blur / 2 * sqrt ((i2f k + 0.5) / i2f n); q = i2f k * 2.39996 } ])   -- 円の中にむらなく並べる（黄金角のらせん）
  where
    n = if blur < 0.7 then 1 else 48 :: Int
    u = sz / 5
    (x, y) = (cx - sz / 2, cy - sz / 2)
    shape = Pictures [rectTL (x + 4 * u) y u sz, rectTL x y (4 * u) u, rectTL (x + u) (y + 2 * u) (3 * u) u, rectTL x (y + 4 * u) (4 * u) u]

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just KL -> let d = max 0.06 (wDist w / 1.15) in pure w { wDist = if d < 1000 && d > 6 then 6 else d }
  Just KR -> pure w { wDist = min 1000 (if wDist w >= 6 then 1000 else wDist w * 1.15) }
  Just KU -> pure w { wAuto = False, wAcc = min accMax (wAcc w + 0.5) }
  Just KD -> pure w { wAuto = False, wAcc = max 0 (wAcc w - 0.5) }
  Just (KC 'a') -> pure w { wAuto = not (wAuto w) }
  Just (KC c) | c >= '1' && c <= '3' -> pure w { wEye = fromEnum c - fromEnum '1' }
  Just (KC 'c') -> pure w { wCorr = not (wCorr w) }
  Just (KC 'p') -> pure w { wPupil = if wPupil w >= 8 then 2 else wPupil w + 2 }
  Just (KC 's') -> saveSvg "eye_optics" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 1（ふつうの眼）で物を近づけていこう。何 cm でピントが合わなくなる？
-- 2. 2（長い眼）で物を遠くにすると、像はどこにできる？ C で補正レンズをかけると？
-- 3. 3（短い眼）は、調節すれば遠くも見える。そのとき、近くを見るのに残っている調節は？
-- 4. ★ accMax を 1 にすると（年をとって調節が小さくなった模型）、近点は何 m になる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("1/f = 1/do + 1/di のとき、像はちょうど網膜にできて、ぼけは 0", and [ near di di0 1e-12 && near9 p (1 / d + 1 / di) && blurDiam p d di0 4 < 1e-9 | d <- [0.1, 0.25, 1, 6, 1000], let { p = needPower d di0; di = imageDist p d } ])
  , ("遠くを見るときの強さは 1/0.017 = 58.8 D、25 cm を見るには 4 D の調節がいる", near pRest 58.8235 1e-3 && near9 (needPower 0.25 di0 - pRest) 4)
  , ("近視の模型：遠点 " ++ fmtN (far * 100) 1 ++ " cm では、調節なしでピントが合う", far > 0.1 && far < 1 && near (imageDist pRest far) len 1e-12)
  , ("補正レンズ = −1/遠点 = " ++ fmtN pc 2 ++ " D をくっつけると、遠く（1000 km）の像が網膜にのる", near9 pc (-1 / far) && near9 (imageDist (pRest + pc) 1e6) len && pc < 0)
  , ("遠視の模型：補正レンズはプラス。調節しないと遠くの像は網膜のうしろ", corrPower ls > 0 && imageDist pRest 1e6 > ls)
  , ("ぼけの直径は瞳の直径に比例し、瞳 × 網膜までの長さ × 度のずれ に等しい", near bl4 (2 * bl2) 1e-12 && near bl4 (4 * di0 * 2) 1e-12)
  , ("自動の調節は 0〜" ++ showNum accMax ++ " D の中：近点（10 cm）では最大、遠くでは 0", near9 (autoAcc 0.1 di0 0) 10 && autoAcc 0.05 di0 0 == accMax && near (autoAcc 1e9 di0 0) 0 1e-6) ]
  where
    len = di0 + 0.001
    far = 1 / farVergence len
    pc = corrPower len
    ls = di0 - 0.0008
    bl2 = blurDiam pRest 0.5 di0 2
    bl4 = blurDiam pRest 0.5 di0 4

-- ==================================================
-- ここから下は「感覚の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（標本と光：深い青緑の暗がり、サンゴ色の信号、淡い金色の刺激）
type RGB = (Float, Float, Float)

bgC :: RGB
bgC = (8, 26, 31)                             -- 背景（深い青緑の暗がり）

inkC :: RGB
inkC = (240, 234, 220)                        -- 文字（オフホワイト）

coralC :: RGB
coralC = (255, 127, 107)

goldC :: RGB
goldC = (240, 206, 130)

tealC :: RGB
tealC = (96, 200, 194)

okC :: RGB
okC = (122, 214, 150)

badC :: RGB
badC = (255, 92, 92)

dimC :: RGB
dimC = (146, 174, 176)

panelC :: RGB
panelC = (14, 40, 47)

lineC :: RGB
lineC = (48, 86, 92)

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

i2f :: Int -> Float
i2f = fromIntegral

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

-- 数を書く（小数 d 桁。"-0.00" は "0.00" に。JavaScript の toFixed と同じ）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "-" else "") ++ (if d > 0 then ip ++ "." ++ fp else ip)
  where
    n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer
    ds = show n
    padded = replicate (d + 1 - length ds) '0' ++ ds
    (ip, fp) = splitAt (length padded - d) padded

-- いちばん短い 10 進数で書く（JavaScript の String(v)）
showNum :: Double -> String
showNum v
  | not (isFin v) = fmtN v 0
  | v == 0 = "0"
  | v < 0 = '-' : showNum (negate v)
  | e >= k && e <= 21 = ds ++ replicate (e - k) '0'
  | e > 0 && e <= 21 = take e ds ++ "." ++ drop e ds
  | e > -6 && e <= 0 = "0." ++ replicate (negate e) '0' ++ ds
  | otherwise = take 1 ds ++ (if k > 1 then "." ++ drop 1 ds else "") ++ "e" ++ (if e > 0 then "+" else "-") ++ show (abs (e - 1))
  where
    (ds0, e) = floatToDigits 10 v
    ds = concatMap show ds0
    k = length ds

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
-- 折れ線。gloss の Line は細いので、太さ w のかわりに少しずつずらして重ねる（線分ごとに四角を作るより軽い）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> Pictures [ Translate dx dy (Line pts) | (dx, dy) <- shifts ]
  _ -> Blank
  where shifts | w <= 1.2 = [(0, 0)]
               | w <= 1.7 = [(0, 0), (0.4, 0.6)]
               | otherwise = [(-0.5, -0.5), (0.5, -0.5), (0.5, 0.5), (-0.5, 0.5)]

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env ps = Translate (negate (envW env) / 2) (envH env / 2) (Scale 1 (-1) (Pictures (Color (col bgC) (rectTL 0 0 (envW env) (envH env)) : ps)))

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

-- 画面の文字は ASCII だけ
asciiText :: String -> String
asciiText = concatMap (\c -> case c of { '∞' -> "inf"; '−' -> "-"; 'µ' -> "u"; _ -> [c] })

-- 左下が (x, y) の文字（y は文字の下の線）。中央揃えと右揃え
say, sayC, sayR :: String -> Float -> Float -> Float -> Color -> Picture
say s x y size c = Translate x y (Scale 1 (-1) (label 0 0 size c (asciiText s)))
sayC s x y size c = say s (x - textW s size / 2) y size c
sayR s x y size c = say s (x - textW s size) y size c

textW :: String -> Float -> Float             -- 文字の幅（だいたい）
textW s size = i2f (length (asciiText s)) * size * 0.72

note :: String -> Float -> Float -> RGB -> Picture          -- 説明の文字（大きさ 14）
note s x y c = say s x y 14 (col c)

notes :: Float -> Float -> Float -> RGB -> [String] -> Picture -- 何行かの説明（行の間隔 lead）
notes x y lead c ls = Pictures [ note s x (y + lead * i2f i) c | (i, s) <- zip [0 ..] ls ]

-- 左上の見出しと操作の説明（幅に合わせて単語の切れ目で折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [say t 30 36 20 (col inkC), notes 30 60 18 dimC (wrapText (envW env - 60) s)]

wrapText :: Float -> String -> [String]
wrapText w = go "" . words
  where
    go cur [] = [cur | not (null cur)]
    go cur (wd : ws)
      | null cur = go wd ws
      | textW (cur ++ " " ++ wd) 14 <= w = go (cur ++ " " ++ wd) ws
      | otherwise = cur : go wd ws

circleAt :: Float -> Float -> Float -> Picture -- 中心 (x, y)、直径 d の円
circleAt x y d = Translate x y (disc (max 0 d / 2))

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Pictures [Color (col panelC) (rectTL x y w h), Color (col lineC) (frameTL 1 x y w h)]

dashLine :: Float -> (Float, Float) -> (Float, Float) -> Picture  -- 点線（線 5、すき間 5）
dashLine wt (x1, y1) (x2, y2) = Pictures [ lineW wt (p s) (p (min l (s + 5))) | l > 0, s <- takeWhile (< l) (iterate (+ 10) 0) ]
  where
    l = dist2 (x1, y1) (x2, y2)
    p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)

ellipseAt :: Float -> Float -> Float -> Float -> Picture            -- 中心 (x, y)、幅 w、高さ h の塗りつぶした楕円
ellipseAt x y w h = Translate x y (Polygon [ (w / 2 * cos a, h / 2 * sin a) | k <- [0 .. 39 :: Int], let a = 2 * pi * i2f k / 40 ])

ellipseRing :: Float -> Float -> Float -> Float -> Float -> Picture -- 太さ wt の楕円の線
ellipseRing wt x y w h = Translate x y (arcLine wt w h 0 (2 * pi))

arcLine :: Float -> Float -> Float -> Float -> Float -> Picture     -- 原点中心の楕円の弧（角度 q0〜q1。p5.js と同じく時計回り）
arcLine wt w h q0 q1 = thickPath wt [ (w / 2 * cos a, h / 2 * sin a) | k <- [0 .. n], let a = q0 + (q1 - q0) * i2f k / i2f n ]
  where n = max 8 (round (abs (q1 - q0) * 10)) :: Int

arrowLine :: Float -> (Float, Float) -> (Float, Float) -> Float -> Picture   -- 矢印（線の太さ wt、先の大きさ hs）
arrowLine wt (x1, y1) (x2, y2) hs
  | l > 0.5 = Pictures [ lineW wt (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
                       , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ]
  | otherwise = Blank
  where
    l = dist2 (x1, y1) (x2, y2)
    ux = (x2 - x1) / l
    uy = (y2 - y1) / l

-- ---- 自己テストの道具
near :: Double -> Double -> Double -> Bool    -- a と b の差が tol 以内
near a b tol = isFin a && abs (a - b) <= tol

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
drawSelfTest env rs = say (selfTestLine rs) (envW env - 210) (envH env - 14) 14 (col (if all snd rs then okC else badC))

near9 :: Double -> Double -> Bool             -- a と b の差が 1e-9 以内
near9 a b = near a b 1e-9
