-- ============================================
-- 00 年表で見る AI とアート ─ 規則で描く最初期のコンピュータアートから、進化、GAN、拡散モデル、言葉から画像まで。
-- 点をクリックすると、その出来事の説明と、このブロック（シリーズ 81〜88）のどこで、どのしくみを手で動かせるかを表示する。
-- 年はたしかめられた事実だけ。作品そのものは載せない（しくみと出来事だけ）。2010 年より後は出来事が多いので、横を広げて描く
-- 操作：クリック 出来事を選ぶ　← → 前後の出来事　1〜6 流れで色分け（1 規則 … 6 来歴と権利。0 で全部）　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2, blue, orange)
import Control.Exception (evaluate)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl', sortBy)
import Data.Ord (comparing)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32, Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

-- 流れ（名前、色）
flows0 :: [(String, RGB)]
flows0 =
  [ ("Rules and chance", (47, 92, 154)), ("Nature and images", (38, 128, 84)), ("Evolution", (150, 104, 30))
  , ("GAN and deep learning", (140, 70, 150)), ("Diffusion and words", (226, 106, 28)), ("Provenance and rights", (196, 52, 40)) ]

series0 :: [(Int, String)]
series0 = [ (81, "Roots of generative art"), (82, "Drawing with noise"), (83, "Growing forms"), (84, "Colour, line, composition")
          , (85, "Shaders and distance functions"), (86, "Images as material"), (87, "Making with evolution and learning"), (88, "Art in the age of generative AI") ]

-- 出来事：年, 表示する年, 見出し, 流れ, シリーズ, 説明
data Ev = Ev { evY :: !Double, evYs, evHead :: String, evFlow, evSer :: !Int, evText :: String }

events0 :: [Ev]
events0 =                                     -- ★ 出来事（年は、たしかめてから足す）
  [ Ev 1965 "1965" "First computer art shows" 0 81 "In Stuttgart (February, November) and New York (April), drawings made by programs were exhibited"
  , Ev 1968 "1968" "Cybernetic Serendipity" 0 81 "An exhibition at the ICA, London, on machines, chance and art. The same year, instruction-based wall drawings and artists drawing with computers began"
  , Ev 1972 "1970s-" "AARON (Harold Cohen)" 0 81 "An artist grew a drawing program over decades. The relation between the one who writes rules and the machine that draws"
  , Ev 1976 "1976" "Floyd-Steinberg dither" 1 86 "Show brightness with few colours by passing the error on to the neighbours"
  , Ev 1981 "1981" "DLA (aggregation)" 1 83 "Particles just wander around and stick, and branching shapes grow (diffusion-limited aggregation)"
  , Ev 1985 "1985" "Perlin noise" 1 82 "A noise that makes smooth disorder. Widely used for CG textures (Academy Award for Technical Achievement in 1997)"
  , Ev 1986 "1986" "Biomorphs (Dawkins)" 2 87 "A person picks the shape they like and slightly changed children are born: evolution by choosing"
  , Ev 1991 "1991" "Evolved CG (Karl Sims)" 2 87 "Evolve the formulas themselves to make pictures and motion"
  , Ev 1996 "1996" "Sphere tracing, Worley" 1 85 "A way to draw 3D with distance functions, and a noise with cell-like patterns"
  , Ev 2001 "2001" "Processing, simplex" 1 82 "A programming environment for art (p5.js followed in 2013) and a faster noise"
  , Ev 2007 "2007" "CPPN, growth, Poisson" 2 87 "A network that turns coordinates into colours, space-colonization branch growth, and evenly spaced Poisson-disk points"
  , Ev 2013 "2013" "p5.js, Shadertoy" 1 85 "An art tool you can write in the browser, and a place to show each other shaders"
  , Ev 2014 "2014" "GAN" 3 87 "Generative adversarial networks: a maker and a judge compete, producing realistic images"
  , Ev 2015 "2015" "DeepDream, style" 3 86 "Attempts to turn the inside of a network into pictures, and style transfer, which repaints a photo in another style"
  , Ev 2016 "2016" "Wave Function Collapse" 1 83 "Fill in a pattern while keeping the rules between neighbours (rooted in model synthesis, 2007)"
  , Ev 2017 "2017" "Transformer" 4 88 "Attention learns the relations between words in a sentence. Later also used for the text part of image generators (06)"
  , Ev 2018 "2018" "GAN portrait sold" 3 87 "At a Christie's auction, a portrait made with a GAN was sold (October)"
  , Ev 2020 "2020" "Diffusion (DDPM)" 4 88 "Make images by removing noise little by little (01, 02). The same year, a system for issuing works from code (Art Blocks) started (13)"
  , Ev 2021 "2021" "DALL-E, CLIP, LDM" 4 88 "Text to image (January), linking images and text (04), diffusion in a small latent space (05, December paper)"
  , Ev 2021.3 "2021" "C2PA (provenance)" 5 88 "An organisation to make a standard for recording content provenance was formed (February). The real version of the provenance chain in 12"
  , Ev 2022 "2022" "Text-to-image spreads" 4 88 "DALL-E 2 (April), Midjourney open beta (July), Stable Diffusion released (August). The flow matching paper too"
  , Ev 2023 "2023" "Glaze" 5 88 "A tool that makes an artist's style harder to imitate even if their pictures are used for training (University of Chicago, March)"
  , Ev 2024 "2024" "Nightshade, ACA" 5 88 "Nightshade (January). Japan's Agency for Cultural Affairs, \"General Understanding on AI and Copyright\" (March; an organised view, not legally binding)" ]

-- ラベルの箱：出来事の番号、点の x、箱の左、上、幅、高さ
data Box = Box { bxI :: !Int, bxX, bxL, bxT, bxW, bxH :: !Float }

data World = World { wSel, wFlow :: !Int, wTest :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "88-00 AI and art timeline" world0)
  { skBack  = col wall
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \_ _ w -> pure w
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World 18 (-1) []

axisY0 :: Float
axisY0 = 330

-- 年 → 横の位置。1960〜2010 年は 40%、2010〜2025 年は 60% の幅
yearX :: Double -> Float -> Float -> Float
yearX y x0 x1 = let mid = x0 + 0.4 * (x1 - x0) in
  if y <= 2010 then x0 + f2 ((y - 1960) / 50) * (mid - x0) else mid + f2 ((min y 2025 - 2010) / 15) * (x1 - mid)

-- ラベルの置き場所：左から順に、重ならない段を上下交互に探す
layout0 :: Float -> Float -> Float -> Float -> [Box]
layout0 x0 x1 axisY sz = go [] (zip [0 ..] events0)
  where
    go _ [] = []
    go lanes ((i, e) : rest) =
      let x = yearX (evY e) x0 x1
          w = max (textW (evHead e) sz) (textW (evYs e) sz) + 16
          lx = min (x1 - w) (max x0 (x - 10))
          place l | l > 20 = (lanes, Box i x lx (axisY + 400) w 40)
                  | otherwise =
                      let up = even l
                          k = i2f (l `div` 2)
                          y = if up then axisY - 60 - k * 50 else axisY + 26 + k * 50
                      in case lookup l lanes of
                           Just r | not (r < lx - 6) -> place (l + 1)
                           _ -> ((l, lx + w) : filter ((/= l) . fst) lanes, Box i x lx y w 40)
          (lanes', b) = place (0 :: Int)
      in b : go lanes' rest

-- クリックした出来事の番号（なければ −1）：ラベルの箱か、軸の上の点
hitEvent :: Float -> Float -> [Box] -> Float -> Int
hitEvent mx my lay axisY =
  case [ bxI b | b <- lay, mx >= bxL b && mx <= bxL b + bxW b && my >= bxT b && my <= bxT b + bxH b ] ++ [ bxI b | b <- lay, hyp (mx - bxX b) (my - axisY) <= 7 ] of
    (k : _) -> k
    [] -> -1

layOf :: Env -> [Box]
layOf env = layout0 50 (envW env - 50) axisY0 14

draw :: Env -> World -> Picture
draw env w = view env
  ( [ board env
    , hudTitle env "AI and art on a timeline: rules -> evolution -> GAN -> diffusion -> text to image"
        "Click choose an event   Left/Right previous/next event   1-6 highlight a flow (0 all)   S save"
    , Color (col linec) (lineW 4 (x0, axisY0) (x1, axisY0)) ]
  ++ concat [ [ Color (col dimc) (Line [(x, axisY0 - 6), (x, axisY0 + 6)]), sayC (show y) x (axisY0 + 22) 14 (col dimc) ]
            | y <- takeWhile (<= 2025) (iterate (\v -> if v < 2010 then v + 10 else v + 5) (1960 :: Int)), let x = yearX (i2d y) x0 x1 ]
  ++ [ sayC "wider from 2010 ->" (yearX 2010 x0 x1 + 90) (axisY0 - 10) 14 (col dimc) ]
  ++ concat [ let e = at' events0 (bxI b) (headOr undefined events0)
                  c = snd (at' flows0 (evFlow e) ("", ink))
                  dim = wFlow w >= 0 && evFlow e /= wFlow w
                  on = bxI b == wSel w
                  a = if dim then 60 else 255
              in [ Color (colA (if dim then 40 else 140) c) (Line [(bxX b, axisY0), (bxX b, if bxT b < axisY0 then bxT b + bxH b else bxT b)])
                 , Color (if on then colA 40 c else makeColorI 255 255 255 (if dim then 120 else 255)) (rectTL (bxL b) (bxT b) (bxW b) (bxH b))
                 , Color (colA a c) (frameTL (if on then 3 else 1) (bxL b) (bxT b) (bxW b) (bxH b))
                 , say (evYs e) (bxL b + 8) (bxT b + 16) 14 (colA a c)
                 , say (evHead e) (bxL b + 8) (bxT b + 34) 14 (colA a ink)
                 , Color (colA a c) (circleAt (bxX b) axisY0 (if on then 7 else 4.5)) ]
            | b <- layOf env ]
  ++ concat [ [ Color (colA (if on then 255 else 70) c) (rectTL x 96 14 14), note (show (k + 1) ++ " " ++ nm) (x + 20) 108 (if on then ink else dimc) 14 ]
            | (k, (nm, c)) <- zip [0 :: Int ..] flows0, let x = 50 + sum [ 8.3 * i2f (length n' + 2) + 40 | (j, (n', _)) <- take k (zip [0 :: Int ..] flows0) ], let on = wFlow w == k || wFlow w < 0 ]
  ++ [ Color (col panelc) (rectTL 40 py (envW env - 80) 150), Color (col fc) (frameTL 2 40 py (envW env - 80) 150)
     , say (evYs se ++ "   " ++ fst (at' flows0 (evFlow se) ("", ink))) 60 (py + 30) 15 (col fc)
     , say (evHead se) 60 (py + 58) 20 (col ink) ]
  ++ [ say ln 60 (py + 84 + 18 * i2f i) 14 (col ink) | (i, ln) <- zip [0 :: Int ..] (take 2 (wrapText (envW env - 140) 14 (evText se))) ]
  ++ [ note ("In this block -> series " ++ show (evSer se) ++ " \"" ++ maybe "" id (lookup (evSer se) series0) ++ "\"" ++ (if evSer se == 88 then " (this series)" else "")) 60 (py + 136) fc 14
     , drawSelfTest env (wTest w) ] )
  where
    x0 = 50
    x1 = envW env - 50
    py = 620
    se = at' events0 (wSel w) (headOr undefined events0)
    fc = snd (at' flows0 (evFlow se) ("", ink))

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (MouseButton LeftButton) Down _ pos ->
    let (mx, my) = toP5 env pos
        k = hitEvent mx my (layOf env) axisY0
    in pure (if k >= 0 then w { wSel = k } else w)
  EventKey (SpecialKey KeyRight) Down _ _ -> pure w { wSel = min (length events0 - 1) (wSel w + 1) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure w { wSel = max 0 (wSel w - 1) }
  EventKey (Char c) Down _ _
    | c >= '1' && c <= '6' -> pure w { wFlow = fromEnum c - fromEnum '1' }
    | c == '0' -> pure w { wFlow = -1 }
    | c == 's' || c == 'S' -> saveSvg "ai_art_timeline" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 5（拡散モデルと言葉）だけを色分けしよう。どの年に集まっている？
-- 2. 1965 年と 2022 年の出来事で、「規則を書く人」と「絵を作る機械」の関係はどう変わった？
-- 3. 6（来歴と権利）の出来事は、なぜ 2021 年より後に集まっているのだろう？
-- 4. ★ events0 に、自分が知っている出来事を足してみよう（年は、たしかめてから）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let es = events0
      sorted = and (zipWith (\a b -> evY b >= evY a) es (drop 1 es))
      mono = and [ yearX (i2d y + 1) 0 1000 > yearX (i2d y) 0 1000 | y <- [1960 .. 2024 :: Int] ]
      lay = layout0 50 1230 330 14
      over = length [ () | (a, p) <- zip [0 :: Int ..] lay, (b, q) <- zip [0 ..] lay, a < b
                         , bxL p < bxL q + bxW q && bxL q < bxL p + bxW p && bxT p < bxT q + bxH q && bxT q < bxT p + bxH p ]
      hit = and [ hitEvent (bxL b + bxW b / 2) (bxT b + bxH b / 2) lay 330 == bxI b | b <- lay ]
      firstOf f = length (takeWhile ((/= f) . evFlow) es)
  in [ ("出来事は年の順に並んでいる（" ++ show (length es) ++ " 個）", sorted && length es >= 20)
     , ("どの出来事も、流れ（6 つ）とシリーズ（81〜88）が決まっている", all (\e -> evFlow e >= 0 && evFlow e < length flows0 && lookup (evSer e) series0 /= Nothing && length (evText e) > 10) es)
     , ("年 → 横の位置は、年が進むほど右（1960 → 左はし、2025 → 右はし）", mono && yearX 1960 0 1000 == 0 && yearX 2025 0 1000 == 1000)
     , ("ラベルの箱は 1 つも重ならない（" ++ show (length lay) ++ " 個の箱を総当たり）", length lay == length es && over == 0)
     , ("どのラベルの真ん中をクリックしても、その出来事が選ばれる", hit && hitEvent (-100) (-100) lay 330 == -1)
     , ("流れの最初の出来事は、規則 → 進化 → GAN → 拡散の順", firstOf 0 < firstOf 2 && firstOf 2 < firstOf 3 && firstOf 3 < firstOf 4 && firstOf 4 <= firstOf 5) ]

-- ==================================================
-- ここから下は「生成 AI の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（ギャラリーの白い壁：グラファイトの文字、作品ラベルの青、合図のオレンジ）
type RGB = (Float, Float, Float)

type Vec = U.Vector Double                    -- 数の列（画像・ベクトル）

wall, ink, blue, orange, okc, badc, dimc, panelc, linec, paper :: RGB
wall = (245, 243, 239)                        -- 背景（白い壁）
ink = (40, 42, 47)                            -- 文字（グラファイト）
blue = (47, 92, 154)                          -- 作品ラベルの青
orange = (226, 106, 28)                       -- 合図のオレンジ
okc = (38, 128, 84)
badc = (196, 52, 40)
dimc = (118, 121, 128)
panelc = (255, 255, 255)
linec = (214, 209, 200)
paper = (251, 250, 247)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- 0〜255 の小数を画素の 1 バイトに（p5.js の pixels と同じく、丸めてはさむ）
w8 :: Double -> Word8
w8 v = if isNaN v then 0 else fromIntegral (max 0 (min 255 (round v :: Int)))

-- 白い壁と、下に床のふち（p5.js 版の wallBg）
board :: Env -> Picture
board env = Pictures [Color (col wall) (rectTL 0 0 (envW env) (envH env)), Color (makeColorI 232 229 223 255) (rectTL 0 (envH env - 6) (envW env) 6)]

-- 枠だけの長方形（p5.js 版の frameBox）
frameBox :: Float -> Float -> Float -> Float -> Picture
frameBox x y w h = Color (col linec) (frameTL 1 x y w h)

-- clampv(v, a, b)：はさむ（NaN なら a に戻す）
clampv :: Double -> Double -> Double -> Double
clampv v a b = if isNaN v then a else if v < a then a else if v > b then b else v

clampF' :: Float -> Float -> Float -> Float
clampF' v a b = if isNaN v then a else if v < a then a else if v > b then b else v

sumOf :: [Double] -> Double                   -- 左から順に足す（JavaScript の for と同じ順番）
sumOf = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

f2 :: Double -> Float                         -- 描くときの Float（NaN は 0）
f2 v = if isFin v then realToFrac v else 0

i2f :: Int -> Float
i2f = fromIntegral

i2d :: Int -> Double
i2d = fromIntegral

-- JavaScript の Math.round（.5 は大きいほうへ）と Math.floor
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

floorI :: Double -> Int
floorI v = if isNaN v || isInfinite v then 0 else floor (clampv v (-1e15) 1e15)

-- Math.max・Math.min と同じく NaN が混じったら NaN
maxN, minN :: Double -> Double -> Double
maxN a b = if isNaN a || isNaN b then 0 / 0 else max a b
minN a b = if isNaN a || isNaN b then 0 / 0 else min a b

-- Math.max(...a)・Math.min(...a)（NaN が混じれば NaN、空なら −∞・+∞）
maxL, minL :: [Double] -> Double
maxL = foldl' maxN (-1 / 0)
minL = foldl' minN (1 / 0)

-- Math.hypot(a, b, …)（JavaScript エンジンと同じ計算：最大で割ってから足す）
hypotJs :: [Double] -> Double
hypotJs xs
  | any isInfinite xs = 1 / 0
  | any isNaN xs = 0 / 0
  | mx == 0 = 0
  | otherwise = sqrt s * mx
  where
    mx = foldl' (\m v -> let a = abs v in if a > m then a else m) 0 xs
    (s, _) = foldl' (\(sm, c) v -> let n = abs v / mx
                                       su = n * n - c
                                       p = sm + su
                                   in (p, (p - sm) - su)) (0, 0) xs

hypot :: Double -> Double -> Double
hypot a b = hypotJs [a, b]

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

lastOr :: a -> [a] -> a
lastOr d xs = if null xs then d else last xs

-- リストの i 番目を f で変える
modifyAt :: Int -> (a -> a) -> [a] -> [a]
modifyAt i f xs = [if k == i then f x else x | (k, x) <- zip [0 ..] xs]

setAt :: Int -> a -> [a] -> [a]
setAt i v = modifyAt i (const v)

-- 長さ n までに（古いものから捨てる。p5.js 版の push → shift）
pushCap :: Int -> a -> [a] -> [a]
pushCap n v xs = let ys = xs ++ [v] in if length ys > n then drop (length ys - n) ys else ys

-- いちばん小さい値の番号（同点なら小さい番号）
argMin :: [Double] -> Int
argMin xs = fst (foldl' (\(bi, bv) (i, v) -> if v < bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))

-- 1 次元の配列の i 番目（なければ 0）
outAt :: U.Vector Double -> Int -> Double
outAt v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

vec :: [Double] -> U.Vector Double
vec = U.fromList

-- 数を書く（p5.js 版の fmtN：toFixed(d)、"-0.00" は "0.00" に。∞ は画面では inf）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "-" else "") ++ fixedDigits n d
  where n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer

fixedDigits :: Integer -> Int -> String
fixedDigits n d =
  let ds = show n
      padded = replicate (d + 1 - length ds) '0' ++ ds
      (ip, fp) = splitAt (length padded - d) padded
  in if d > 0 then ip ++ "." ++ fp else ip

-- v.toExponential(d)（例 6.7e-9）
toExpN :: Int -> Double -> String
toExpN d v
  | not (isFin v) = jsNum v
  | v == 0 = "0" ++ (if d > 0 then "." ++ replicate d '0' else "") ++ "e+0"
  | otherwise =
      let a = toRational (abs v)
          top = 10 ^ (d + 1) :: Integer
          e0 = floor (logBase 10 (abs v)) :: Int
          pick e = (floor (a / (10 ^^ (e - d)) + 1 / 2) :: Integer, e)
          (n1, e1) = let (n, e) = pick e0 in if n >= top then pick (e0 + 1) else if n < top `div` 10 then pick (e0 - 1) else (n, e)
          (n2, e2) = if n1 >= top then (n1 `div` 10, e1 + 1) else (n1, e1)
          ds = show n2
      in (if v < 0 then "-" else "") ++ take 1 ds ++ (if d > 0 then "." ++ drop 1 ds else "") ++ "e" ++ (if e2 >= 0 then "+" else "-") ++ show (abs e2)

-- JavaScript の数の書き方（String(v)：いちばん短い 10 進数）
jsNum :: Double -> String
jsNum v
  | isNaN v = "NaN"
  | isInfinite v = if v > 0 then "Infinity" else "-Infinity"
  | v == 0 = "0"
  | v < 0 = '-' : jsNum (negate v)
  | otherwise =
      let (ds0, e) = floatToDigits 10 v
          ds = concatMap show ds0
          k = length ds
      in if e >= k && e <= 21 then ds ++ replicate (e - k) '0'
         else if e > 0 && e <= 21 then take e ds ++ "." ++ drop e ds
         else if e > -6 && e <= 0 then "0." ++ replicate (negate e) '0' ++ ds
         else take 1 ds ++ (if k > 1 then "." ++ drop 1 ds else "") ++ "e" ++ (if e - 1 >= 0 then "+" else "-") ++ show (abs (e - 1))

-- +v.toPrecision(k)（有効数字 k 桁に丸めた数）と、その書き方（目盛りの数）
roundPrec :: Int -> Double -> Double
roundPrec k v
  | not (isFin v) || v == 0 = 0
  | otherwise =
      let a = toRational (abs v)
          e0 = floor (logBase 10 (abs v)) :: Int
          top = 10 ^ k :: Integer
          pick e = (floor (a / (10 ^^ (e - k + 1)) + 1 / 2) :: Integer, e)
          (n1, e1) = let (n, e) = pick e0 in if n >= top then pick (e0 + 1) else if n < top `div` 10 then pick (e0 - 1) else (n, e)
          (n2, e2) = if n1 >= top then (n1 `div` 10, e1 + 1) else (n1, e1)
          r = fromRational (fromIntegral n2 * 10 ^^ (e2 - k + 1)) :: Double
      in if v < 0 then negate r else r

precN :: Int -> Double -> String
precN k = jsNum . roundPrec k

type V2 = (Double, Double)                    -- 2 次元の点・ベクトル

-- いちばん大きい値の番号（同点なら小さい番号。p5.js 版の argMax）
argMax :: [Double] -> Int
argMax xs = fst (foldl' (\(bi, bv) (i, v) -> if v > bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))

-- JavaScript の a % b（小数でもちょうど。符号は a と同じ）
jsMod :: Double -> Double -> Double
jsMod a b
  | not (isFin a) || isNaN b || b == 0 = 0 / 0
  | isInfinite b = a
  | abs a < abs b = a
  | otherwise = let ra = toRational a
                    rb = toRational b
                    q = truncate (ra / rb) :: Integer
                in fromRational (ra - rb * fromIntegral q)


-- 文字列を sep でつなぐ（JavaScript の join）
joinWith :: String -> [String] -> String
joinWith sep xs = case xs of
  [] -> ""
  (x : rest) -> x ++ concatMap (sep ++) rest

-- 最後の n 個だけ覚える（新しいものが先頭）。平均は meanOf
pushLast :: Int -> a -> [a] -> [a]
pushLast n v xs = take n (v : xs)

-- リストの要素を全部、今すぐ計算する
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs

-- ---- 種つきの乱数（同じ種なら毎回同じ列 → 実験をくり返せる。p5.js 版の mulberry32 と同じ）
newtype Rng = Rng Word32

rndOut :: Word32 -> Double
rndOut a =
  let t1 = (a `xor` (a `shiftR` 15)) * (a .|. 1)
      t2 = t1 `xor` (t1 + (t1 `xor` (t1 `shiftR` 7)) * (t1 .|. 61))
  in fromIntegral (t2 `xor` (t2 `shiftR` 14)) / 4294967296

-- 乱数を順に引く計算（p5.js 版で rnd() を呼ぶ順をそのまま書ける）。状態 = いまの乱数の列
newtype R a = R { runR :: Rng -> (a, Rng) }

instance Functor R where
  fmap f (R g) = R (\s -> case g s of (a, !s') -> (f a, s'))
instance Applicative R where

  pure a = R (\s -> (a, s))
  R f <*> R g = R (\s -> case f s of (h, !s1) -> case g s1 of (a, !s2) -> (h a, s2))
instance Monad R where
  R g >>= k = R (\s -> case g s of (a, !s1) -> runR (k a) s1)

-- seedRng(s)：列を種 s から始め直す（0 なら 1）
seedRng :: Int -> R ()
seedRng s = R (\_ -> ((), rngOf s))

rngOf :: Int -> Rng
rngOf s = let w = fromIntegral s :: Word32 in Rng (if w == 0 then 1 else w)

-- 種 s から始めて結果だけ
withSeed :: Int -> R a -> a
withSeed s m = fst (runR m (rngOf s))

-- 乱数の列 g で計算して、(結果, 進んだ列)
runWith :: Rng -> R a -> (a, Rng)
runWith g m = runR m g

-- いまの列を覚えておいて、あとで戻す（p5.js 版の keep = rngState … rngState = keep）
keepRng :: R a -> R a
keepRng m = R (\s -> (fst (runR m s), s))

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\(Rng s) -> let a = s + 0x6d2b79f5 in (rndOut a, Rng a))

-- 別の用事で乱数を使うときは、今の位置を預けて、あとで戻す（p5.js 版の rngPush(s) … rngPop()）
withRngPush :: Int -> R a -> R a
withRngPush s m = R (\g -> (fst (runR m (rngOf s)), g))

rndRange :: Double -> Double -> R Double      -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd

rndInt :: Int -> R Int                        -- 0〜n−1 の整数
rndInt n = fmap (\u -> min (n - 1) (floorI (u * i2d n))) rnd

-- 標準正規分布（ボックス-ミュラー、u = 1 − rnd() なので log(0) にならない）
randn :: R Double
randn = do
  u0 <- rnd
  v <- rnd
  let u = 1 - u0
  pure (sqrt (-2 * log u) * cos (2 * pi * v))

-- n 回くり返して結果を順に集める（1 回ずつ状態を進める）
replicateR :: Int -> R a -> R [a]
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

-- 乱数を使う左たたみ込み（JavaScript の for で状態を書きかえていく計算）
foldlR :: (b -> a -> R b) -> b -> [a] -> R b
foldlR f = go
  where go !acc [] = pure acc
        go !acc (x : xs) = f acc x >>= \a -> go a xs


-- 長さ n の標準正規分布の列（p5.js 版の randnVec）
randnVec :: Int -> R Vec
randnVec n = fmap (U.fromListN n) (replicateR n randn)

-- ---- 小さな画像を大きく描く（1 ピクセル = 1 マス。ぼかさない）
drawPix :: Vec -> Float -> Float -> Float -> Int -> Bool -> Picture
drawPix arr x y sz res rgb =
  let p = res * res
      g i = outAt arr i
      px xx yy =
        let i = yy * res + xx
        in if rgb then (w8 ((g i + 1) * 127.5), w8 ((g (p + i) + 1) * 127.5), w8 ((g (2 * p + i) + 1) * 127.5))
           else let t = clampv ((g i + 1) / 2) 0 1
                    (pr, pg, pb) = paper
                    (ir, ig, ib) = ink
                    mix a b = w8 (realToFrac a + realToFrac (b - a) * t)
                in (mix pr ir, mix pg ig, mix pb ib)
  in Pictures [ imgPic x y sz sz res res px, Color (col linec) (frameTL 1 (x - 0.5) (y - 0.5) (sz + 1) (sz + 1)) ]

-- 画像を (x, y) から幅 dw・高さ dh に広げて描く（f x y = 色）
imgPic :: Float -> Float -> Float -> Float -> Int -> Int -> (Int -> Int -> (Word8, Word8, Word8)) -> Picture
imgPic x y dw dh iw ih f =
  if iw <= 0 || ih <= 0 then Blank
  else Translate (x + dw / 2) (y + dh / 2) (Scale (dw / i2f iw) (negate dh / i2f ih) (pixelImage iw ih 1 f))

-- 進み具合のバー（0〜1）
progressBar :: Float -> Float -> Float -> Double -> String -> Picture
progressBar x y w v lab = Pictures
  [ Color (col linec) (rectTL x y w 8), Color (col blue) (rectTL x y (w * f2 (clampv v 0 1)) 8)
  , if null lab then Blank else note lab x (y - 6) dimc 14 ]

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- 矢印（太さ wt、先の大きさ hs。長さ 0.5 以下なら描かない）
arrowLine :: Float -> Float -> Float -> Float -> Float -> Float -> Picture
arrowLine wt x1 y1 x2 y2 hs =
  let l = hyp (x2 - x1) (y2 - y1)
      ux = (x2 - x1) / l
      uy = (y2 - y1) / l
  in if not (l > 0.5) then Blank else
       Pictures [ lineW wt (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
                , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ]

-- 点線（太さ wt、線 on、すき間 off ピクセル）
dashLine :: Float -> Float -> Float -> Float -> Float -> Float -> Float -> Picture
dashLine wt x1 y1 x2 y2 on off =
  let l = hyp (x2 - x1) (y2 - y1)
      per = on + off
      p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)
  in if not (l > 0) || not (per > 0) then Blank else
       Pictures [ lineW wt (p s) (p (min l (s + on))) | s <- takeWhile (< l) (iterate (+ per) 0) ]

-- 点線の折れ線
dashPath :: Float -> Float -> Float -> [(Float, Float)] -> Picture
dashPath wt on off pts = Pictures [ dashLine wt x1 y1 x2 y2 on off | ((x1, y1), (x2, y2)) <- zip pts (drop 1 pts) ]

-- 画面の文字は ASCII だけ（∞ や − などは近い ASCII に直す）
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '∞' -> "inf"; '−' -> "-"; '×' -> "x"; '≈' -> "~"; '≤' -> "<="; '≥' -> ">="; '→' -> "->"; '←' -> "<-"
          '·' -> "."; '…' -> "..."; '✓' -> "OK"; '✗' -> "x"; 'π' -> "pi"; 'α' -> "alpha"; 'β' -> "beta"; 'θ' -> "theta"
          'ω' -> "omega"; 'τ' -> "tau"; 'Δ' -> "d"; '°' -> " deg"; '²' -> "^2"; '³' -> "^3"; 'μ' -> "mu"; '±' -> "+-"
          'σ' -> "s"; 'φ' -> "phi"; 'ψ' -> "psi"; 'ε' -> "eps"; 'γ' -> "gamma"; 'λ' -> "lambda"; 'η' -> "eta"
          'Σ' -> "sum "; '√' -> "sqrt"; '≠' -> "!="; '↑' -> "^"; '↓' -> "v"; '≪' -> "<<"; '⇔' -> "<->"
          _ -> [c]

-- 左下が (x, y) の文字（y は文字の下の線 = BASELINE）
say :: String -> Float -> Float -> Float -> Color -> Picture
say s x y size c = Translate x y (Scale 1 (-1) (label 0 0 size c (asciiText s)))

-- 中央揃え・右揃えの文字（y は文字の下の線）
sayC, sayR :: String -> Float -> Float -> Float -> Color -> Picture
sayC s x y size c = say s (x - textW s size / 2) y size c
sayR s x y size c = say s (x - textW s size) y size c

-- 上下も中央に（textAlign(CENTER, CENTER)）
sayM :: String -> Float -> Float -> Float -> Color -> Picture
sayM s x y size c = sayC s x (y + size * 0.4) size c

-- 左揃え・右揃えで上下は中央（textAlign(LEFT, CENTER)、(RIGHT, CENTER)）
sayLM, sayRM :: String -> Float -> Float -> Float -> Color -> Picture
sayLM s x y size c = say s x (y + size * 0.4) size c
sayRM s x y size c = sayR s x (y + size * 0.4) size c

-- 上が y の文字（textAlign(…, TOP)）。center = True なら中央揃え
sayT :: String -> Float -> Float -> Float -> Color -> Bool -> Picture
sayT s x y size c center = (if center then sayC else say) s x (y + size * 0.85) size c

-- p5.js 版の note(s, x, y, 色, 大きさ)：左揃え・BASELINE（大きさは 14 より小さくしない）
note :: String -> Float -> Float -> RGB -> Float -> Picture
note s x y c sz = say s x y (max 14 sz) (col c)

textW :: String -> Float -> Float             -- 文字の幅（だいたい）
textW s size = fromIntegral (length (asciiText s)) * size * 0.72

-- 幅 w に収まるように単語の切れ目で折り返す
wrapText :: Float -> Float -> String -> [String]
wrapText w size s = concatMap wrapLine (lines s)
  where
    wrapLine ln = go "" (toks (dropWhile (== ' ') ln))
    toks str = case break (== ' ') str of
      ("", _) -> []
      (wd, rest) -> let (sp, rest') = span (== ' ') rest in (wd, sp) : toks rest'
    go cur [] = [cur | not (null cur)]
    go cur ((wd, sp) : ts) =
      let cand = cur ++ wd
      in if null cur || textW cand size <= w then go' cand sp ts else trimR cur : go' wd sp ts
    go' cur sp ts = if null ts then [cur] else go (cur ++ sp) ts
    trimR = reverse . dropWhile (== ' ') . reverse

-- 中心 (x, y)、直径 d の円（p5.js の circle）
circleAt :: Float -> Float -> Float -> Picture
circleAt x y d = Translate x y (disc (max 0 d / 2))

-- 直径 d、太さ wt の輪
ringAt :: Float -> Float -> Float -> Float -> Picture
ringAt x y d wt = Translate x y (ring (max 0 d / 2) wt)

-- 左上が (x, y) の塗りつぶした長方形
rectTL :: Float -> Float -> Float -> Float -> Picture
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

-- 左上が (x, y) の長方形の枠（太さ wt）
frameTL :: Float -> Float -> Float -> Float -> Float -> Picture
frameTL wt x y w h = if wt <= 1 then Line [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]
                     else thickPath wt [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y - wt / 2)]

hyp :: Float -> Float -> Float
hyp a b = sqrt (a * a + b * b)

-- 太さ wt の線分（1 以下は細い線）
lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

-- パネル（p5.js 版の枠つきの長方形）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Pictures [Color (col panelc) (rectTL x y w h), Color (col linec) (frameTL 1 x y w h)]

-- 左上の見出しと操作の説明（説明は幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (say t 30 38 22 (col ink) : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])

-- ---- 自己テストの道具
near :: Double -> Double -> Double -> Bool
near a b tol = isFin a && abs (a - b) <= tol

-- 結果を端末に出す（テスト中は失敗した項目とまとめの 1 行だけ）
printSelfTest :: [(String, Bool)] -> IO ()
printSelfTest rs = do
  hSetEncoding stdout utf8
  quiet <- lookupEnv "ART_TEST"
  let shown = if quiet == Nothing then rs else filter (not . snd) rs
  mapM_ (\(nm, ok) -> putStrLn ((if ok then "OK    " else "FAIL  ") ++ nm)) shown
  putStrLn (selfTestLine rs)

selfTestLine :: [(String, Bool)] -> String
selfTestLine rs = "Self-test " ++ (if all snd rs then "OK " else "FAIL ") ++ show (length (filter snd rs)) ++ " / " ++ show (length rs)

-- 右下に小さく（p5.js 版の drawSelfTest）
drawSelfTest :: Env -> [(String, Bool)] -> Picture
drawSelfTest env rs = drawSelfTestAt (envW env - 200) (envH env - 14) rs

drawSelfTestAt :: Float -> Float -> [(String, Bool)] -> Picture
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col okc else col badc)

-- 相対誤差 |a − b| / (|a| + |b|)（差分で勾配を確かめるとき）
relErr :: Double -> Double -> Double
relErr a b = abs (a - b) / max 1e-8 (abs a + abs b)
