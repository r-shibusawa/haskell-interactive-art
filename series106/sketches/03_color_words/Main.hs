-- ============================================
-- 03 ことばに合う配色 ─ 「かたい ↔ やわらかい」「つめたい ↔ あたたかい」の 2 本の軸の地図に、ことばを置く。
-- 地図の場所を決めると、その場所の印象になる 5 色の配色を、色を少しずつ動かして作る。
--   やわらかさ = (平均の明るさ − 60) / 25 − (平均のあざやかさ − 25) / 60　　あたたかさ = 平均 { C*·cos(h − 50°) } / 30
-- この 2 つの式も、ことばの場所も、この教材で決めた模型。
-- マウス 地図の場所　← → ことば　N 同じ場所で別の配色　A 自動　R 最初から　S 画面を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortBy)
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

data Word3 = Word3 { wName, wGloss :: String, wSoft, wWarm :: !Double }

wordMap :: [Word3]                            -- ★ ことばの場所：ローマ字、英語の意味、やわらかさ、あたたかさ（どちらも −1〜1）
wordMap =
  [ Word3 "funwari" "fluffy" 0.85 0.3, Word3 "yasashii" "gentle" 0.62 0.52, Word3 "youki" "cheerful" 0.2 0.86, Word3 "soboku" "rustic" 0.02 0.45
  , Word3 "koubashii" "toasty" (-0.4) 0.66, Word3 "juukou" "stately" (-0.86) 0.3, Word3 "kiritto" "crisp" (-0.72) (-0.35), Word3 "reisei" "composed" (-0.3) (-0.62)
  , Word3 "shizuka" "quiet" 0.12 (-0.22), Word3 "sukkiri" "clean" 0.42 (-0.62), Word3 "suzushige" "cool-looking" 0.72 (-0.42), Word3 "odayaka" "mild" 0.45 0.08 ]

nWord :: Int
nWord = length wordMap

data World = World { wTx, wTy, wClock :: !Double, wWord, wVar :: !Int, wAuto :: !Bool, wPal, wShow :: ![Lab] }   -- wWord = −1 は、ことば以外の場所

start03 :: World
start03 = w { wShow = wPal w }
  where w = toWord 0 (World 0 0 0 0 0 True [] [])

wordAt :: Int -> Word3
wordAt i = at' wordMap i (Word3 "" "" 0 0)

toWord :: Int -> World -> World
toWord i w = let q = wordAt i in w { wWord = i, wTx = wSoft q, wTy = wWarm q, wPal = pCols (makePal (wSoft q) (wWarm q) (40 + i + 100 * wVar w)) }

minis :: [[Lab]]                              -- 地図に置く小さな配色
minis = [ pCols (makePal (wSoft q) (wWarm q) (40 + i)) | (i, q) <- zip [0 ..] wordMap ]

axesOf :: [Lab] -> P2                         -- 配色 → 地図の場所（やわらかさ, あたたかさ）
axesOf cs = ((l - 60) / 25 - (c - 25) / 60, h / 30)
  where
    n = i2d (length cs)
    l = sum' [ lL q / n | q <- cs ]
    c = sum' [ chromaOf q / n | q <- cs ]
    h = sum' [ (lA q * cos (50 * pi / 180) + lB q * sin (50 * pi / 180)) / n | q <- cs ]

data Pal = Pal { pCols :: ![Lab], pErr :: !Double }

-- 地図の場所 → 配色：種つきの乱数で少しずつ動かし、近づいたときだけ採用する（山登り法）
makePal :: Double -> Double -> Int -> Pal
makePal tx ty seed = withSeed (300 + seed) (mapR first [0 .. 4] >>= \cs -> climb (0 :: Int) cs (err cs))
  where
    err c = let (a, b) = axesOf c in hypot (a - tx) (b - ty)
    base = if ty >= 0 then 50 else 230
    first i = do
      a <- randn
      b <- rnd
      c <- randn
      pure (safeLch (clampv (60 + 25 * tx + (i - 2) * 9 + 3 * a) 12 96) (10 + 34 * abs ty + 10 * b) (base + 55 * c * (1.15 - abs ty)))
    climb it cs e
      | it >= 3000 || e <= 0.004 = pure (Pal (sortBy (\a b -> compare (lL b) (lL a)) cs) e)
      | otherwise = do
          i <- rndInt 5
          a <- randn
          b <- randn
          d <- randn
          let q = at' cs i (Lab 50 0 0)
              s = min 1 (e * 3 + 0.05)
              c = Lab (clampv (lL q + 9 * s * a) 10 97) (lA q + 11 * s * b) (lB q + 11 * s * d)
              far = and [ j == i || deltaE p c > 7 | (j, p) <- zip [0 ..] cs ]     -- 5 色がくっつきすぎないように
              new = forceList [ if j == i then c else p | (j, p) <- zip [0 ..] cs ]
              e2 = err new
          if inGamut c && far && e2 < e then climb (it + 1) new e2 else climb (it + 1) cs e

mapBox :: Env -> (Float, Float, Float)        -- 地図の左上と大きさ
mapBox env = (50, 110, min (envH env - 190) (envW env * 0.46))

main :: IO ()
main = runSketch (sketch "106-03 Palettes for words" start03)
  { skBack  = col paperC
  , skStart = \_ -> printSelfTest selfTest >> pure start03
  , skStep  = \_ dt w -> pure (step dt w)
  , skDraw  = draw
  , skEvent = event }

step :: Float -> World -> World
step dt w0 = w { wShow = zipWith (lerpLab (min 1 (secs dt * 5))) (wShow w) (wPal w) }
  where
    t = wClock w0 + secs dt
    w | not (wAuto w0) = w0
      | t > 3.6 = toWord ((wWord w0 + 1) `mod` nWord) w0 { wClock = 0 }
      | otherwise = w0 { wClock = t }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Palettes for words: from a place on the word map to 5 colours"
      ("mouse: place on the map   LEFT/RIGHT: word   N: another palette, same place   A: auto " ++ onOff (wAuto w) ++ "   R: restart   S: save")
  , panelBox mx my ms ms
  , Color (col ruleC) (Pictures [polyline 1.5 [(px 0, my + 26), (px 0, my + ms - 28)], polyline 1.5 [(mx + 8, py 0), (mx + ms - 8, py 0)]])
  , txt 14 dimC (mx + 10) (py 0 - 8) "hard", txtR 14 dimC (mx + ms - 10) (py 0 - 8) "soft", txtC 14 dimC (px 0) (my + 20) "warm", txtC 14 dimC (px 0) (my + ms - 10) "cool"
  , Pictures [ Pictures
      [ Pictures [ fillL c (rectTL (x - 35 + 14 * i2f k) (y - 9) 14 18) | (k, c) <- zip [0 :: Int ..] cs ]
      , if on then Color (col inkC) (rrLine 2.5 (x - 38) (y - 12) 76 24 4) else Blank
      , txtC (if on then 16 else 14) (if on then inkC else dimC) x (y + (if on then 30 else 27)) (wName q) ]
             | (i, q, cs) <- zip3 [0 ..] wordMap minis, let { x = px (wSoft q); y = py (wWarm q); on = wWord w == i } ]
  , Color (col ironC) (Pictures [ringAt (px (wTx w)) (py (wTy w)) 92 2.5, circleAt (px sx) (py sy) 9])
  -- 右：配色を、うつわの棚に
  , fillC 0 (rectTL x0 my wd h), fillC 1 (rectTL x0 (my + h * 0.74) wd (h * 0.26))
  , cup (x0 + wd * 0.2) by (wd * 0.12) (h * 0.34) 2 4, cup (x0 + wd * 0.5) (by + 8) (wd * 0.17) (h * 0.24) 3 0, cup (x0 + wd * 0.8) by (wd * 0.09) (h * 0.52) 4 2
  , fillC 3 (circleAt (x0 + wd * 0.42) (my + h * 0.26) (h * 0.2))
  , Pictures [ Pictures [fillL q (rrect (x0 + i2f i * cw) y2 (cw - 8) 54 6), txtC 14 dimC (x0 + i2f i * cw + cw / 2 - 4) (y2 + 73) ("L" ++ fmtN (lL q) 0 ++ " C" ++ fmtN (chromaOf q) 0)] | (i, q) <- zip [0 :: Int ..] (wShow w) ]
  , txt 22 inkC x0 (y2 + 112) ((if wWord w >= 0 then "" else "near ") ++ wName nw ++ " (" ++ wGloss nw ++ ")")
  , txt 14 ironC x0 (y2 + 140) ("ring  = goal:    soft " ++ fmtN (wTx w) 2 ++ "  warm " ++ fmtN (wTy w) 2)
  , txt 14 inkC x0 (y2 + 160) ("dot   = palette: soft " ++ fmtN sx 2 ++ "  warm " ++ fmtN sy 2)
  , txt 14 dimC x0 (y2 + 190) "Word places and both formulas are our own model."
  , txt 14 dimC x0 (y2 + 210) "The same word brings other colours to other people."
  , drawSelfTest env selfTest ]
  where
    (mx, my, ms) = mapBox env
    px v = mx + d2f ((v + 1.05) / 2.1) * ms
    py v = my + d2f ((1.05 - v) / 2.1) * ms
    fillL q p = Color (col (labCol q)) p
    fillC i p = fillL (at' (wShow w) i (Lab 80 0 0)) p
    (sx, sy) = axesOf (wShow w)
    x0 = mx + ms + 50
    wd = envW env - x0 - 40
    h = envH env * 0.5
    by = my + h * 0.84
    y2 = my + h + 18
    cw = wd / 5
    nw = wordAt (nearWord (wTx w) (wTy w))
    cup cx b r hh c1 c2 = Pictures [fillC c1 (Polygon (side (-1) ++ reverse (side 1))), fillC c2 (ellP cx (b - hh) (2 * r) (r * 0.42))]
      where side s = [ (cx + s * r * (0.55 + 0.45 * sin (t * pi / 2)), b - t * hh) | k <- [0 .. 20 :: Int], let t = i2f k / 20 ]

nearWord :: Double -> Double -> Int
nearWord x y = argMax [ negate (hypot (wSoft q - x) (wWarm q - y)) | q <- wordMap ]

event :: Env -> Event -> World -> IO World
event env ev w
  | Just p <- clickOf env ev = pure (pick p)
  | otherwise = case keyOf ev of
      Just KL -> pure (toWord ((i + nWord - 1) `mod` nWord) man)
      Just KR -> pure (toWord ((i + 1) `mod` nWord) man)
      Just (KC 'n') -> let v = wVar w + 1 in pure man { wVar = v, wPal = pCols (makePal (wTx w) (wTy w) (40 + 100 * v + max 0 (wWord w))) }
      Just (KC 'a') -> let w' = w { wAuto = not (wAuto w) } in pure (if wWord w < 0 then toWord i w' else w')
      Just (KC 'r') -> pure start03
      Just (KC 's') -> saveSvg "color_words" env (draw env w) >> pure w
      _ -> pure w
  where
    man = w { wAuto = False }
    i = if wWord w < 0 then nearWord (wTx w) (wTy w) else wWord w
    (mx, my, ms) = mapBox env
    pick (x, y)
      | x < mx || x > mx + ms || y < my || y > my + ms = w
      | otherwise = man { wWord = -1, wTx = tx, wTy = ty, wPal = pCols (makePal tx ty (40 + 100 * wVar w)) }
      where tx = clampv (f2d ((x - mx) / ms) * 2.1 - 1.05) (-0.9) 0.9
            ty = clampv (1.05 - f2d ((y - my) / ms) * 2.1) (-0.75) 0.9

-- ---------- やってみよう ----------
-- 1. N を何度も押そう。地図の場所は同じなのに、配色はちがう。2 つの数だけでは決まらないものは何？
-- 2. 地図の左下（かたい・つめたい）をクリックしよう。どんな色になる？　そこに合うことばは？
-- 3. あなたなら「しずか」をどこに置く？　★ wordMap の数字を書きかえて、となりの人の地図とくらべよう
-- 4. あたたかさの式を、あざやかさを使わない形に変えるとどうなる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ (show nWord ++ " のことばすべてで、配色の値がねらいから 0.03 以内", nWord >= 10 && and [ let (a, b) = axesOf p in hypot (a - wSoft q) (b - wWarm q) <= 0.03 | (q, p) <- zip wordMap minis ])
  , ("できた色は、すべて画面で出せる色", all (all inGamut) minis)
  , ("5 色は、どれもちがう色", and [ length p == 5 && and [ deltaE a b >= 1 | (j, a) <- zip [0 :: Int ..] p, (k, b) <- zip [0 ..] p, k < j ] | p <- minis ])
  , ("クリックできる範囲のすみずみでも、ねらいに届く", and [ pErr p <= 0.03 && all inGamut (pCols p) | x <- [-0.9, -0.45, 0, 0.45, 0.9], y <- [-0.75, -0.2, 0.35, 0.9], let p = makePal x y 7 ])
  , ("同じ種なら同じ配色、ちがう種なら同じ場所でもちがう配色", a == pCols (makePal 0.4 0.4 1) && maxOf (zipWith deltaE a (pCols (makePal 0.4 0.4 2))) > 5)
  , ("全部の色を 2.5 明るくすると、やわらかさは 0.1 上がり、あたたかさは変わらない", near (fst up - fst a0) 0.1 1e-9 && near (snd up) (snd a0) 1e-12) ]
  where
    a = pCols (makePal 0.4 0.4 1)
    a0 = axesOf a
    up = axesOf [ q { lL = lL q + 2.5 } | q <- a ]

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

floorI :: Double -> Int
floorI v = floor (clampv v (-1e15) 1e15)

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

sq :: Double -> Double
sq v = v * v

sum' :: [Double] -> Double                    -- 前から順に足す
sum' = foldl' (+) 0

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

randn :: R Double                             -- 標準正規乱数
randn = R (\s -> (gaussAt s 0, s + 2 * rngStep))

rndInt :: Int -> R Int                        -- 0〜n−1 の整数
rndInt n = fmap (\u -> min (n - 1) (floorI (u * i2d n))) rnd

mapR :: (a -> R b) -> [a] -> R [b]            -- 前から順に引いて、結果を集める
mapR f = go []
  where go acc xs = case xs of
          [] -> pure (reverse acc)
          (x : rest) -> f x >>= \y -> y `seq` go (y : acc) rest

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

lerpLab :: Double -> Lab -> Lab -> Lab        -- a から b へ t だけ
lerpLab t (Lab a b c) (Lab x y z) = Lab (a + (x - a) * t) (b + (y - b) * t) (c + (z - c) * t)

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

ellP :: Float -> Float -> Float -> Float -> Picture     -- 塗っただ円（中心と、横・たての直径）
ellP cx cy dx dy = Polygon [ (cx + dx / 2 * cos t, cy + dy / 2 * sin t) | k <- [0 .. 31 :: Int], let t = 2 * pi * i2f k / 32 ]

-- ---- いちばん大きいものの番号（同点なら小さい番号）
argMax :: [Double] -> Int
argMax xs = case zip [0 ..] xs of
  [] -> 0
  (p : ps) -> fst (foldl' (\a b -> if snd b > snd a then b else a) p ps)
