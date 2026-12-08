-- ============================================
-- 13 種から作品の版を作る ─ 文字列（作品名など）と版の番号をつないだ文字列のハッシュ（FNV-1a）を、乱数の種にする。
-- 種が同じなら、同じ規則で、必ず同じ絵になる → 「文字列 + 番号」だけで、作品の版（エディション）を何度でも作り直せる。
-- 絵の特徴（色の組・形・密度）は、決めた割合で選ばれる。下のグラフは 1000 版で数えた出現の割合と、決めた割合のくらべ
-- コードで作品を生成して発行するしくみ（2020 年代のプラットフォームなど）も、考え方はこれと同じ。種と規則の基本はシリーズ 81 の 00
-- （版の絵は、正方形の外にはみ出さないように、画素ごとに計算した小さな画像にして表示する）
-- 操作：文字を打つ 文字列を変える　Backspace 1 文字消す　← → 版のページ　Enter 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
{-# OPTIONS_GHC -O2 #-}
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

ned13, ncount13, tile13 :: Int
ned13 = 12                                    -- ★ 並べる版の数
ncount13 = 1000                               -- ★ 数える版の数
tile13 = 128                                  -- 版の絵の大きさ

type RGBd = (Double, Double, Double)

pals13 :: [(String, Double, [RGBd])]
pals13 =                                      -- ★ 色の組（名前、割合、色）
  [ ("dawn",   40, [(244, 241, 232), (47, 92, 154), (226, 106, 28), (40, 42, 47)])
  , ("sea",    30, [(226, 236, 240), (24, 72, 110), (66, 150, 170), (240, 200, 90)])
  , ("forest", 20, [(236, 238, 226), (40, 90, 60), (150, 170, 80), (120, 70, 40)])
  , ("night",  10, [(28, 30, 44), (230, 220, 190), (210, 90, 80), (90, 120, 200)]) ]

forms13 :: [(String, Double)]
forms13 = [("circle", 40), ("square", 30), ("line", 20), ("mixed", 10)]

dens13 :: [(String, Double, Int)]
dens13 = [("sparse", 50, 12), ("normal", 35, 28), ("dense", 15, 60)]

-- 図形 1 つ：形、x、y、半径、色の番号、不透明さ
data Item = Item { itF :: !Int, itX, itY, itR :: !Double, itC :: !Int, itA :: !Double }

-- 版の設計図
data Edition = Edition { edN :: !Int, edSeed :: !Word32, edPal, edForm, edDen :: !Int, edTilt :: !Double, edItems :: [Item] }

data World = World
  { wTitle :: !String
  , wPage  :: !Int
  , wTally :: [[Int]]
  , wCountN :: !Int                           -- 数え終わった版の数（1 フレームに 250 版ずつ数える）
  , wTiles :: [Maybe Picture]                 -- いまのページの版の絵（文字列かページが変わったら、1 フレームに 2 枚ずつ作り直す）
  , wTest  :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "88-13 Hash editions" world0)
  { skBack  = col wall
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \_ _ w -> pure (step w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = refresh (World "gallery-88" 0 [] 0 [] [])

refresh :: World -> World
refresh w = (retile w) { wTally = [[0, 0, 0, 0], [0, 0, 0, 0], [0, 0, 0]], wCountN = 0 }

retile :: World -> World
retile w = w { wTiles = replicate ned13 Nothing }

-- 数えるのと版の絵を、少しずつ進める（打つたびに全部を計算すると、画面が止まるので）
step :: World -> World
step w =
  let n0 = wCountN w
      n1 = min ncount13 (n0 + 250)
      tally = addTraits (wTitle w) (wTally w) [n0 + 1 .. n1]
      fill _ [] = []
      fill k (t : ts) = case t of
        Nothing | k < 2 -> let p = editionPic (makeEdition (wTitle w) (wPage w * ned13 + (ned13 - length ts - 1) + 1)) in p `seq` Just p : fill (k + 1) ts
        _ -> t : fill k ts
      tiles = forceList (fill (0 :: Int) (wTiles w))
  in sum (concat tally) `seq` w { wTally = tally, wCountN = n1, wTiles = tiles }

-- 文字列と版の番号 → 32 ビットの種
seedOf :: String -> Int -> Word32
seedOf s n = strHash (s ++ "#" ++ show n)

-- u（0〜1）で、割合つきの表から 1 つ選ぶ
pickW13 :: [Double] -> Double -> Int
pickW13 ws u = let tot = sum ws
                   go _ [] = length ws - 1
                   go acc ((k, e) : rest) = let acc' = acc + e / tot in if u < acc' then k else go acc' rest
               in go 0 (zip [0 ..] ws)

-- 版の設計図：乱数を引く順番はいつも同じ（色の組 → 形 → 密度 → 角度 → 図形ひとつずつ）
makeEdition :: String -> Int -> Edition
makeEdition s n = withSeed (fromIntegral (seedOf s n)) $ do
  pal <- fmap (pickW13 [ p | (_, p, _) <- pals13 ]) rnd
  form <- fmap (pickW13 (map snd forms13)) rnd
  den <- fmap (pickW13 [ p | (_, p, _) <- dens13 ]) rnd
  tilt <- rndRange (-0.4) 0.4
  items <- replicateR (at' [ c | (_, _, c) <- dens13 ] den 0) $ do
    f <- if form == 3 then rndInt 3 else pure form
    x <- rnd
    y <- rnd
    r <- rndRange 0.03 0.16
    c <- fmap (1 +) (rndInt 3)
    a <- rndRange 0.5 1
    pure (Item f x y r c a)
  pure (Edition n (seedOf s n) pal form den tilt items)

editionKey :: Edition -> String
editionKey e = joinWith "," (map show ([edPal e, edForm e, edDen e, jsRound (edTilt e * 1e6)]
                 ++ concat [ [itF it, itC it, jsRound (itX it * 1e6), jsRound (itY it * 1e6), jsRound (itR it * 1e6)] | it <- edItems e ]))

countTraits :: String -> Int -> [[Int]]
countTraits s nn = addTraits s [[0, 0, 0, 0], [0, 0, 0, 0], [0, 0, 0]] [1 .. nn]

addTraits :: String -> [[Int]] -> [Int] -> [[Int]]
addTraits s t0 ns = foldl' (\t n -> let e = makeEdition s n in case t of
                                       [a, b, c] -> [modifyAt (edPal e) (+ 1) a, modifyAt (edForm e) (+ 1) b, modifyAt (edDen e) (+ 1) c]
                                       _ -> t) t0 ns

-- 版の絵を画素ごとに計算する（正方形の中心のまわりに tilt だけ回し、図形を順に重ねる）
editionPic :: Edition -> Picture
editionPic e =
  let pal = (\(_, _, c) -> c) (at' pals13 (edPal e) ("", 0, []))
      sz = i2d tile13
      ca = cos (edTilt e)
      sa = sin (edTilt e)
      its = [ (itF it, itX it * sz, itY it * sz, itR it * sz, at' pal (itC it) (0, 0, 0), itA it, max 1.5 (itR it * sz * 0.25) / 2) | it <- edItems e ]
      px = U.generate (tile13 * tile13) (\i -> let (r, g, b) = pix i in (w8 r, w8 g, w8 b))
      pix i =
        let (yy, xx) = i `divMod` tile13
            dx = i2d xx + 0.5 - sz / 2
            dy = i2d yy + 0.5 - sz / 2
            lx = ca * dx + sa * dy + sz / 2   -- 画面の点を、回す前の版の座標へもどす
            ly = negate sa * dx + ca * dy + sz / 2
            hit (f, x, y, r, _, _, hw)
              | f == 0 = (lx - x) * (lx - x) + (ly - y) * (ly - y) <= r * r
              | f == 1 = abs (lx - x) <= r && abs (ly - y) <= r
              | otherwise = let qx = clampv lx (x - 2 * r) (x + 2 * r) in (lx - qx) * (lx - qx) + (ly - y) * (ly - y) <= hw * hw
            blend (r0, g0, b0) it@(_, _, _, _, (r1, g1, b1), a, _) = if hit it then (r0 + (r1 - r0) * a, g0 + (g1 - g0) * a, b0 + (b1 - b0) * a) else (r0, g0, b0)
        in foldl' blend (at' pal 0 (0, 0, 0)) its
  in px `seq` imgPic 0 0 (i2f tile13) (i2f tile13) tile13 tile13 (\x y -> px U.! (y * tile13 + x))

draw :: Env -> World -> Picture
draw env w = view env
  ( [ board env
    , hudTitle env "Editions from a seed: the same text always gives the same work"
        "Type to change the text   Backspace delete a char   Left/Right page   Enter save"
    , Color (col panelc) (rectTL 30 100 420 40), Color (col blue) (frameTL 2 30 100 420 40)
    , sayLM (wTitle w ++ (if envFrame env `mod` 60 < 30 then "|" else "")) 42 120 20 (col ink)
    , note ("seed of edition n = hash(\"" ++ wTitle w ++ "#n\")") 470 116 dimc 14
    , note ("e.g. \"" ++ wTitle w ++ "#1\" -> " ++ hex8 (seedOf (wTitle w) 1)) 470 136 dimc 14 ]
  ++ concat [ [ maybe (Color (col panelc) (rectTL x y sz sz)) (Translate x y) p, Color (col linec) (frameTL 1 x y sz sz)
              , note ("#" ++ show n ++ "  seed " ++ hex8 (edSeed e)) x (y + sz + 16) ink 14
              , note ((\(nm, _, _) -> nm) (at' pals13 (edPal e) ("", 0, [])) ++ "/" ++ fst (at' forms13 (edForm e) ("", 0)) ++ "/" ++ (\(nm, _, _) -> nm) (at' dens13 (edDen e) ("", 0, 0))) x (y + sz + 34) dimc 14 ]
            | (k, p) <- zip [0 :: Int ..] (wTiles w)
            , let n = wPage w * ned13 + k + 1, let e = makeEdition (wTitle w) n
            , let x = 30 + i2f (k `mod` 6) * (sz + 42), let y = 166 + i2f (k `div` 6) * (sz + 58) ]
  ++ [ note ("Trait shares counted over editions 1-" ++ show ncount13 ++ (if wCountN w < ncount13 then " (counting " ++ show (wCountN w) ++ ")" else "") ++ " of \"" ++ wTitle w ++ "\" (colour = counted, black line = intended)") gx (gy - 12) ink 14 ]
  ++ concat (snd (foldl' group (gx, []) (zip [0 :: Int ..] groups)))
  ++ [ note "Counted shares wobble" bxEnd (gy + 40) dimc 14
     , note "around the intended ones" bxEnd (gy + 60) dimc 14
     , note "(a different text wobbles" bxEnd (gy + 80) dimc 14
     , note "differently)" bxEnd (gy + 100) dimc 14
     , note "Rare traits (night, mixed," bxEnd (gy + 130) dimc 14
     , note "dense) appear in only" bxEnd (gy + 150) dimc 14
     , note "a few editions" bxEnd (gy + 170) dimc 14
     , drawSelfTest env (wTest w) ] )
  where
    sz = i2f tile13
    gx = 30
    gy = 560
    groups = [ ("palette", [ (nm, p) | (nm, p, _) <- pals13 ]), ("form", forms13), ("density", [ (nm, p) | (nm, p, _) <- dens13 ]) ]
    bxEnd = gx + sum [ i2f (length l) * 70 + 40 | (_, l) <- groups ]
    group (bx, acc) (gi, (nm, list)) =
      let tot = sum (map snd list)
          c = if gi == 0 then blue else if gi == 1 then orange else okc
          bars = concat [ [ Color (colA 200 c) (rectTL x (gy + 140 - hh) 44 hh)
                          , Color (col ink) (thickLine 2 (x - 4, gy + 140 - 110 * f2 want / 0.6) (x + 48, gy + 140 - 110 * f2 want / 0.6))
                          , note (jsNum (i2d (jsRound (frac * 1000)) / 10) ++ "%") x (gy + 156) ink 14
                          , note lab x (gy + 174) dimc 14 ]
                        | (k, (lab, p)) <- zip [0 :: Int ..] list
                        , let x = bx + i2f k * 70, let frac = i2d (at' (at' (wTally w) gi []) k 0) / i2d (max 1 (wCountN w))
                        , let want = p / tot, let hh = 110 * f2 frac / 0.6 ]
      in (bx + i2f (length list) * 70 + 40, acc ++ [note nm bx (gy + 12) ink 14 : bars])

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (SpecialKey KeyRight) Down _ _ -> pure (retile w { wPage = wPage w + 1 })
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure (retile w { wPage = max 0 (wPage w - 1) })
  EventKey (SpecialKey k) Down _ _ | k == KeyBackspace || k == KeyDelete -> pure (refresh w { wTitle = take (length (wTitle w) - 1) (wTitle w) })
  EventKey (Char c) Down _ _ | c == '\b' || c == '\DEL' -> pure (refresh w { wTitle = take (length (wTitle w) - 1) (wTitle w) })
  EventKey (SpecialKey k) Down _ _ | k == KeyEnter || k == KeyPadEnter -> saveSvg ("edition_" ++ wTitle w) env (draw env w) >> pure w
  EventKey (Char c) Down _ _ | c == '\r' || c == '\n' -> saveSvg ("edition_" ++ wTitle w) env (draw env w) >> pure w
  EventKey (SpecialKey KeySpace) Down _ _ -> pure (typeChar ' ')
  EventKey (Char c) Down _ _ | c >= ' ' && c /= '\DEL' -> pure (typeChar c)
  _ -> pure w
  where typeChar c = if length (wTitle w) < 24 then refresh w { wTitle = wTitle w ++ [c] } else w

-- ---------- やってみよう ----------
-- 1. 自分の名前を打とう。#1 の絵を覚えておき、文字列を消して打ち直すと、同じ絵に戻る？
-- 2. 1 文字だけ変えると、絵はどれくらい変わる？（ハッシュは少しの変化で全部変わる）
-- 3. ★ pals13 の割合を変えて、「めずらしい色」を作ろう。1000 版の中に何回出る？
-- 4. 同じ規則から何千もの版を出すとき、作者が決めているのは何で、偶然にまかせているのは何？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let a = makeEdition "gallery-88" 5
      b = makeEdition "gallery-88" 5
      c = makeEdition "gallery-89" 5
      d = makeEdition "gallery-88" 6
      t = countTraits "selftest" 2000
      wss = [ [ p | (_, p, _) <- pals13 ], map snd forms13, [ p | (_, p, _) <- dens13 ] ]
      devs = [ abs (i2d (at' (at' t gi []) k 0) / 2000 - p / sum ws) | (gi, ws) <- zip [0 ..] wss, (k, p) <- zip [0 ..] ws ]
      worst = maxL (0 : devs)
      pw = [ p | (_, p, _) <- pals13 ]
      seeds = [ seedOf "gallery-88" n | n <- [1 .. 500] ]
      dup = length seeds - U.length (U.uniq (U.fromList (sortBy compare seeds)))
  in [ ("同じ文字列と番号 → まったく同じ版（設計図が一致）", editionKey a == editionKey b && not (null (edItems a)))
     , ("文字列か番号が 1 つでもちがえば、ちがう版", editionKey a /= editionKey c && editionKey a /= editionKey d)
     , ("ハッシュ：同じ文字列なら同じ数、1 文字ちがえばちがう数（" ++ hex8 (strHash "abc") ++ " / " ++ hex8 (strHash "abd") ++ "）"
       , strHash "abc" == strHash "abc" && strHash "abc" /= strHash "abd" && strHash "" == 0x811c9dc5)
     , ("2000 版で数えた特徴の割合が、決めた割合の ±4% 以内（いちばん大きいずれ " ++ fmtN (worst * 100) 1 ++ "%）", all (<= 0.04) devs && sum (at' t 0 []) == 2000)
     , ("割合つきの選び方：u = 0 → 最初、u = 0.39 → 朝の白、u = 0.41 → 海、u = 0.999 → 夜"
       , pickW13 pw 0 == 0 && pickW13 pw 0.39 == 0 && pickW13 pw 0.41 == 1 && pickW13 pw 0.999 == 3)
     , ("版 1〜500 の種は全部ちがう（重なり " ++ show dup ++ "）", dup == 0) ]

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

-- ---- 文字列のハッシュ（FNV-1a 32 ビット。暗号には使えない、おもちゃのハッシュ）
strHash :: String -> Word32
strHash = foldl' one 0x811c9dc5 . concatMap utf16
  where
    one h c = let h1 = (h `xor` (c .&. 255)) * 16777619 in (h1 `xor` (c `shiftR` 8)) * 16777619
    utf16 ch = let o = fromEnum ch in
      if o < 0x10000 then [fromIntegral o]
      else let o' = o - 0x10000 in [fromIntegral (0xD800 + (o' `shiftR` 10)), fromIntegral (0xDC00 + (o' .&. 0x3FF))]

hex8 :: Word32 -> String
hex8 h = let s = showHex' h in replicate (8 - length s) '0' ++ s
  where showHex' v = if v < 16 then [hexD v] else showHex' (v `div` 16) ++ [hexD (v `mod` 16)]
        hexD v = "0123456789abcdef" !! fromIntegral v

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
