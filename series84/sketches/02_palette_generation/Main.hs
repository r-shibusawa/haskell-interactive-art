-- ============================================
-- 84-02 配色を生成する ─ OKLCH（明るさ L・鮮やかさ C・色相 h）の色相環の上で、補色（反対側 +180°）・三色（120° ずつ）・類似色（となり ±30°）の
-- 配色を作る。もう 1 つは「コサイン・パレット」：色 = A + B·cos(2π(C·t + D)) の 4 つのベクトルで、t を動かすと色の列ができる。
-- 画面に出せない色は、明るさと色相を保ったまま鮮やかさだけを減らす。作った配色で右の簡単な絵を塗る
-- 操作：1 補色 / 2 三色 / 3 類似色 / 4 コサイン / 色相環をクリック・← → 基準の色相 / N 新しい配色 / S 画面を保存
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl', isPrefixOf, sortBy)
import Data.Ord (comparing)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32, Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import Data.IORef (IORef, newIORef, atomicModifyIORef')
import System.IO.Unsafe (unsafePerformIO)
import qualified Data.ByteString as B
import qualified Data.ByteString.Internal as BI
import Foreign.Storable (pokeByteOff)
import Graphics.Gloss.Data.Bitmap (BitmapData)
import Art.Runtime (rememberBitmap)

ls2, cs2 :: [Double]
ls2 = [0.32, 0.5, 0.66, 0.8, 0.94]            -- ★ 5 色の明るさ（暗い → 明るい）
cs2 = [0.09, 0.15, 0.14, 0.09, 0.025]         -- ★ 5 色の鮮やかさ（明るい色は控えめに）

offs2 :: Int -> [Double]                      -- ★ 色相のずらし方（度）
offs2 m = case m of
  1 -> [0, 180]
  2 -> [0, 120, 240]
  _ -> [-30, 0, 30]

-- 配色の 1 色（OKLCH と sRGB）
data PalC = PalC { pLch :: !C3, pRgb :: !C3 }

-- コサイン・パレットの 4 つのベクトル
data CosV = CosV { cvA, cvB, cvC, cvD :: !C3 }

-- 絵の 1 つの形
data Kind = Band | Disc | Block | Bar deriving Eq
data Item = Item { iKind :: !Kind, iX, iY, iS :: !Double, iC, iA :: !Int }

data World = World
  { wMode  :: !Int
  , wBaseH :: !Double
  , wSeed  :: !Int
  , wCols  :: [PalC]
  , wCos   :: !CosV
  , wArt   :: [Item]
  , wWheel :: Picture
  , wBand  :: Picture                         -- コサイン・パレットの帯（作り直したときだけ）
  , wTest  :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "84-02 Palette generation" world0)
  { skBack  = col paperc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure (remake world0 { wTest = selfTest, wWheel = wheelImg })
  , skStep  = \_ _ w -> pure w
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World 1 200 5 [] (randomCos 1) [] Blank Blank []

cx2, cy2 :: Float
cx2 = 190
cy2 = 290

-- 色相環（L = 0.72 の輪）。300 × 300 の絵を 150 × 150 の画素で
wheelImg :: Picture
wheelImg =
  let px = U.fromList (concat [ if r < 98 || r > 146 then map (w8 . realToFrac) [pr, pg, pb]
                                else let (a, b, c) = to255 (lchToRgb (0.72, 0.13, jsMod (atan2 dy dx * 180 / pi + 360) 360)) in map (w8 . i2d) [a, b, c]
                              | j <- [0 .. 149 :: Int], i <- [0 .. 149 :: Int]
                              , let dx = (i2d i + 0.5) * 2 - 150, let dy = (i2d j + 0.5) * 2 - 150, let r = hypot dx dy ])
      (pr, pg, pb) = paperc
  in imageVec (cx2 - 150) (cy2 - 150) 300 300 150 150 px

schemeHues :: Int -> Double -> [Double]       -- 色相を 0〜360 に
schemeHues m h = map (\o -> jsMod (jsMod (h + o) 360 + 360) 360) (offs2 m)

-- 色相のどれかと明るさ・鮮やかさを組み合わせて 5 色（種で少し変える）
harmonyColors :: Int -> Double -> Int -> [(C3, Double)]
harmonyColors m h sd =
  let hs = schemeHues m h
      n = length hs
  in withSeed sd $ mapM (\k -> do
       ri <- rndInt n
       let hh = at' hs ((k + ri) `mod` n) 0
       f <- rndRange 0.8 1.2
       pure (clipChroma (at' ls2 k 0.5, at' cs2 k 0.1 * f, hh), hh)) [0 .. 4]

-- コサイン・パレットの 4 つのベクトル。C は整数（1 か 2）にして、t が 1 進むと元の色に戻るようにする
randomCos :: Int -> CosV
randomCos sd = withSeed sd $ do
  vs <- mapM (\_ -> do
    a <- rndRange 0.4 0.6
    b <- rndRange 0.3 0.5
    u <- rnd
    d <- rnd
    pure (a, b, if u < 0.75 then 1 else 2, d)) [0 .. 2 :: Int]
  let pick f = case map f vs of
        [p, q, r] -> (p, q, r)
        _ -> (0, 0, 0)
  pure (CosV (pick (\(a, _, _, _) -> a)) (pick (\(_, b, _, _) -> b)) (pick (\(_, _, c, _) -> c)) (pick (\(_, _, _, d) -> d)))

cosAt :: CosV -> Double -> C3
cosAt v t = cosPal t (cvA v) (cvB v) (cvC v) (cvD v)

remake :: World -> World
remake w =
  let sd = wSeed w
      cv = randomCos (sd * 31 + 1)
      cols0 = if wMode w == 4
                then [ PalC (labToLch (rgbToOklab rgb)) rgb | t <- [0.1, 0.3, 0.5, 0.7, 0.9], let rgb = cosAt cv t ]
                else [ PalC lch (lchToRgb lch) | (lch, _) <- harmonyColors (wMode w) (wBaseH w) (sd * 131 + wMode w) ]
      cols = sortBy (comparing (\c -> let (l, _, _) = pLch c in l)) cols0
      art = withSeed (sd * 7 + 3) $ mapM (\k -> do   -- 絵：大きな面 → 中くらいの形 → 細い線（いちばん明るい色が地）
        kind <- if k < 4 then pure Band else if k < 14 then (\u -> if u < 0.5 then Disc else Block) <$> rnd else pure Bar
        x <- rnd
        y <- rnd
        s <- if k < 4 then rndRange 0.25 0.5 else if k < 14 then rndRange 0.06 0.2 else rndRange 0.2 0.6
        c <- rndInt 4
        a <- rndInt 4
        pure (Item kind x y s c a)) [0 .. 21 :: Int]
      row = concat [ let (r, g, b) = to255 (cosAt cv (i2d i / 360)) in map (w8 . i2d) [r, g, b] | i <- [0 .. 359 :: Int] ]
  in w { wCos = cv, wCols = cols, wArt = art, wBand = imageVec 40 650 360 34 360 2 (U.fromList (row ++ row)) }

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (MouseButton LeftButton) Down _ pos ->
    let (mx, my) = toP5 env pos
        d = hyp (mx - cx2) (my - cy2)
    in if d > 90 && d < 160
         then pure (remake w { wBaseH = jsMod (realToFrac (atan2 (my - cy2) (mx - cx2)) * 180 / pi + 360) 360, wMode = if wMode w == 4 then 1 else wMode w })
         else pure w
  EventKey (Char c) Down _ _
    | c >= '1' && c <= '4' -> pure (remake w { wMode = fromEnum c - fromEnum '0' })
    | c `elem` "nN" -> pure (remake w { wSeed = wSeed w + 1 })
    | c `elem` "sS" -> do { saveSvg "palette" env (draw env w); pure w }
  EventKey (SpecialKey KeyRight) Down _ _ -> pure (remake w { wBaseH = jsMod (wBaseH w + 10) 360 })
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure (remake w { wBaseH = jsMod (wBaseH w + 350) 360 })
  _ -> pure w

draw :: Env -> World -> Picture
draw env w = view env
  [ paperBoard env
  , hudTitle env "Palettes: harmonies on the OKLCH hue wheel, and cosine palettes"
      "1: complementary   2: triad   3: analogous   4: cosine   click the wheel / Left Right: base hue   N: new palette   S: save"
  , wWheel w
  , if wMode w /= 4
      then Pictures [ Color (col ink) (Pictures [ lineW (if h == wBaseH w then 3 else 1.5) (cx2, cy2) (cx2 + 160 * cos r, cy2 + 160 * sin r)
                                                , circleAt (cx2 + 122 * cos r) (cy2 + 122 * sin r) (if h == wBaseH w then 16 else 11) ])
                    | h <- schemeHues (wMode w) (wBaseH w), let r = f2 (h * pi / 180) ]
      else Blank
  , sayM (at' ["", "Complementary", "Triad", "Analogous", "Cosine"] (wMode w) "") cx2 (cy2 - 10) 15 (col ink)
  , sayM (if wMode w == 4 then "(wheel not used)" else "base h = " ++ show (jsRound (wBaseH w)) ++ " deg") cx2 (cy2 + 12) 14 (col dimc)
  -- 5 色
  , Pictures [ Pictures [ Color (colD (pRgb c)) (rectTL x y 66 66)
                        , sayT (hexOf (pRgb c)) x (y + 72) 14 (col ink) False
                        , sayT ("L " ++ fmtN l 2) x (y + 90) 14 (col dimc) False
                        , sayT ("C " ++ fmtN cc 3) x (y + 107) 14 (col dimc) False
                        , sayT ("h " ++ show (jsRound hh)) x (y + 124) 14 (col dimc) False ]
             | (k, c) <- zip [0 :: Int ..] (wCols w), let x = 40 + i2f k * 74, let y = 470, let (l, cc, hh) = pLch c ]
  -- コサイン・パレットの帯（4 のとき）
  , if wMode w == 4
      then let cv = wCos w
               (a0, a1, a2) = cvA cv
               (b0, b1, b2) = cvB cv
               (c0, c1, c2) = cvC cv
               (d0, d1, d2) = cvD cv
               f3 p q r = fmtN p 2 ++ "," ++ fmtN q 2 ++ "," ++ fmtN r 2
           in Pictures [ wBand w
                       , note "t = 0 -> 1 (the right end returns to the left color)" 40 (650 + 54) dimc 14
                       , note ("A " ++ f3 a0 a1 a2 ++ "   B " ++ f3 b0 b1 b2) 40 (650 + 74) dimc 14
                       , note ("C " ++ jsNum c0 ++ "," ++ jsNum c1 ++ "," ++ jsNum c2 ++ "   D " ++ f3 d0 d1 d2) 40 (650 + 92) dimc 14 ]
      else Pictures [ note "dark -> light. Lighter colors with less chroma" 40 668 dimc 14, note "look calmer." 40 686 dimc 14 ]
  -- 右：その配色で塗った絵
  , Color (colD (pRgb (palC 4))) (rectTL ax ay aw ah)
  , Pictures (map artItem (wArt w))
  , note ("palette seed " ++ show (wSeed w) ++ ": lightest = ground, darkest = lines") ax 776 dimc 14
  , drawSelfTest env (wTest w) ]
  where
    ax = 460
    ay = 110
    aw = 780
    ah = 640
    box = (ax, ay, ax + aw, ay + ah)
    palC k = at' (wCols w) k (PalC (0.5, 0, 0) (0.5, 0.5, 0.5))
    artItem s =
      let c = colD (pRgb (palC (iC s)))
          x = ax + f2 (iX s) * aw
          y = ay + f2 (iY s) * ah
          d = f2 (iS s) * aw
          odd' = odd (iA s)
      in Color c $ case iKind s of
           Band -> clipRect box (if odd' then ax else x - d / 2) (if odd' then y - d * 0.15 else ay) (if odd' then aw else d * 0.3) (if odd' then d * 0.3 else ah)
           Disc -> clipCircle box x y d
           Block -> clipRect box (x - d / 2) (y - d / 2) d (d * 0.7)
           Bar -> clipLineW box 5 (x, y) (x + d * cos (i2f (iA s)), y + d * sin (i2f (iA s)))

-- ---------- やってみよう ----------
-- 1. 1〜3 を切りかえて、同じ基準の色相で絵の印象がどう変わるかくらべよう。落ち着くのは？ にぎやかなのは？
-- 2. ★ cs2 をぜんぶ 0.2 にすると？（画面に出せない色は自動で鮮やかさが減る）
-- 3. 4 のコサイン・パレットで N を何回か押し、気に入った A B C D をメモしよう
-- 4. ★ ls2 の明るさの差を小さくすると、絵はどう見える？（明るさの差がないと形が見分けにくい）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let compOk = all (\h -> case schemeHues 1 h of
                             [h0, h1] -> near h1 (jsMod (h + 180) 360) 1e-9 && near (abs (h1 - h0)) 180 1e-9
                             _ -> False) [0, 45, 90, 179.5, 180, 270, 359]
      triOk = all (\h -> case (schemeHues 2 h, schemeHues 3 h) of
                            ([t0, t1, t2], a@[_, a1, a2]) -> near (jsMod (t1 - t0 + 360) 360) 120 1e-9 && near (jsMod (t2 - t1 + 360) 360) 120 1e-9
                                                            && all (\v -> v >= 0 && v < 360) a && near (jsMod (a2 - a1 + 360) 360) 30 1e-9
                            _ -> False) [10, 200, 350]
      wants = withSeed 902 (replicateR 300 (do { l <- rndRange 0.2 0.95; c <- rndRange 0.05 0.35; h <- rndRange 0 360; pure (l, c, h) }))
      res = [ (want, got) | want <- wants, let got = clipChroma want ]
      clipOk = and [ inGamutE 1e-9 (oklabToRgb (lchToLab got)) && near gl wl 1e-12 && near gh wh 1e-12 && not (gc > wc + 1e-12)
                   | ((wl, wc, wh), got@(gl, gc, gh)) <- res ]
      outs = [ got | ((_, wc, _), got@(_, gc, _)) <- res, gc < wc - 1e-9 ]
      nOut = length outs
      maxOk = and [ not (inGamutE 1e-9 (oklabToRgb (lchToLab (gl, gc + 1e-4, gh)))) | (gl, gc, gh) <- outs ]
      cv = randomCos 77
      c3l (p, q, r) = [p, q, r]
      ts = [ i2d i / 37 - 2 | i <- [0 .. 200 :: Int] ]
      perOk = and [ all (\(a, b) -> abs (a - b) <= 1e-9) (zip (c3l (cosAt cv t)) (c3l (cosAt cv (t + 1)))) | t <- ts ]
      rngOk = and [ all (\v -> v >= 0 && v <= 1) (c3l (cosAt cv t)) | t <- ts ]
      hsh cs = concat [ let (a, b, c) = to255 (lchToRgb lch) in show a ++ "," ++ show b ++ "," ++ show c ++ "|" | (lch, _) <- cs ]
  in [ ("補色の色相 = 基準 + 180°（360 で一周、7 通り）", compOk)
     , ("三色は 120° ずつ、類似色は ±30°（0〜360 の中）", triOk)
     , ("画面に出せない色を直すと：L と h はそのまま、C は減るだけ、結果は 0〜1 の中（300 色）", clipOk)
     , ("減らした C は「ぎりぎり」：あと 1e-4 増やすと出せなくなる（直した色 " ++ show nOut ++ " 個）", maxOk && nOut > 50)
     , ("コサイン・パレットの値は 0〜1 の中（切ったあと）、t を 1 進めると同じ色（C が整数）", perOk && rngOk)
     , ("同じ種なら同じ配色、ちがう種ならちがう配色", hsh (harmonyColors 2 40 9) == hsh (harmonyColors 2 40 9) && hsh (harmonyColors 2 40 9) /= hsh (harmonyColors 2 40 10)) ]

-- ==================================================
-- ここから下は「画材の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（画材店：生成りの紙に墨の文字。差し色は OKLCH で同じ明るさ L = 0.52 にそろえた青緑と赤紫）
type RGB = (Float, Float, Float)              -- 画面の色（0〜255）

paperc, ink, teal, mag, ochre, rust, leaf, dimc, panelc, linec :: RGB
paperc = (249, 245, 236)                      -- 背景（生成りの紙）
ink = (27, 26, 31)                            -- 文字（墨）
teal = (17, 120, 120)                         -- 差し色（どちらも OKLab の L = 0.52）
mag = (171, 50, 118)
ochre = (227, 173, 75)
rust = (185, 72, 52)
leaf = (65, 134, 70)
dimc = (104, 97, 87)
panelc = (255, 252, 246)
linec = (214, 206, 190)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- sRGB（0〜1）の色をそのまま画面の色に
colD :: C3 -> Color
colD c = let (r, g, b) = to255 c in makeColorI r g b 255

-- 0〜255 の小数を画素の 1 バイトに
w8 :: Double -> Word8
w8 v = if isNaN v then 0 else fromIntegral (max 0 (min 255 (round v :: Int)))

type Seg = (Double, Double, Double, Double)   -- 線分 (x0, y0, x1, y1)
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

hypot :: Double -> Double -> Double          -- Math.hypot(a, b) と同じ計算（2 つのとき）
hypot a b
  | isInfinite a || isInfinite b = 1 / 0
  | isNaN a || isNaN b = 0 / 0
  | m == 0 = 0
  | otherwise = let p = x / m
                    q = y / m
                    s1 = p * p
                    c1 = s1 - p * p
                    su = q * q - c1
                    s2 = s1 + su
                in sqrt s2 * m
  where x = abs a
        y = abs b
        m = max x y

foldlM' :: Monad m => (b -> a -> m b) -> b -> [a] -> m b
foldlM' f = go
  where go !acc [] = pure acc
        go !acc (x : xs) = f acc x >>= \a -> go a xs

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

-- ---- 色の計算。sRGB の値は 0〜1。sRGB の「ガンマ」をはずす → 線形の光の量 → OKLab（人の目の感じ方にそろえた色空間）→ OKLCH（明るさ・鮮やかさ・色相）
type C3 = (Double, Double, Double)            -- 色（sRGB・線形・OKLab・OKLCH のどれか）

srgbToLin :: Double -> Double                 -- sRGB の決まった式
srgbToLin c = if c <= 0.04045 then c / 12.92 else ((c + 0.055) / 1.055) ** 2.4

linToSrgb :: Double -> Double
linToSrgb c = if c <= 0.0031308 then 12.92 * c else 1.055 * c ** (1 / 2.4) - 0.055

-- オットソンの式（OKLab、2020）。上の 2 つは公開された行列そのまま。下の 2 つ（逆向き）は上の行列の逆行列を倍精度で計算した値
data M3 = M3 !Double !Double !Double !Double !Double !Double !Double !Double !Double

okM1, okM2, okM2I, okM1I :: M3
okM1 = M3 0.4122214708 0.5363325363 0.0514459929 0.2119034982 0.6806995451 0.1073969566 0.0883024619 0.2817188376 0.6299787005
okM2 = M3 0.2104542553 0.7936177850 (-0.0040720468) 1.9779984951 (-2.4285922050) 0.4505937099 0.0259040371 0.7827717662 (-0.8086757660)
okM2I = M3 0.9999999984505196 0.39633779217376774 0.2158037580607588 1.0000000088817607 (-0.10556134232365633) (-0.0638541747717059) 1.0000000546724108 (-0.08948418209496574) (-1.2914855378640917)
okM1I = M3 4.076741661347994 (-3.3077115904081933) 0.23096992872942793 (-1.2684380040921763) 2.6097574006633715 (-0.3413193963102196) (-0.004196086541837079) (-0.7034186144594495) 1.7076147009309446

mul3 :: M3 -> C3 -> C3
mul3 (M3 a b c d e f g h i) (x, y, z) = (a * x + b * y + c * z, d * x + e * y + f * z, g * x + h * y + i * z)

-- 3 乗根（マイナスもそのまま。C の数学ライブラリの cbrt）
foreign import ccall unsafe "math.h cbrt" cbrt :: Double -> Double

linToOklab :: C3 -> C3
linToOklab c = let (p, q, r) = mul3 okM1 c in mul3 okM2 (cbrt p, cbrt q, cbrt r)

oklabToLin :: C3 -> C3
oklabToLin c = let (p, q, r) = mul3 okM2I c in mul3 okM1I (p * p * p, q * q * q, r * r * r)

rgbToOklab :: C3 -> C3
rgbToOklab (r, g, b) = linToOklab (srgbToLin r, srgbToLin g, srgbToLin b)

oklabToRgb :: C3 -> C3                        -- はみ出しはそのまま（0 未満・1 超もありうる）
oklabToRgb c = let (r, g, b) = oklabToLin c in (linToSrgb r, linToSrgb g, linToSrgb b)

labToLch :: C3 -> C3
labToLch (l, a, b) = let h = atan2 b a * 180 / pi in (l, hypot a b, if h < 0 then h + 360 else h)

lchToLab :: C3 -> C3
lchToLab (l, c, h) = let r = h * pi / 180 in (l, c * cos r, c * sin r)

inGamutE :: Double -> C3 -> Bool
inGamutE e (r, g, b) = all (\v -> v >= negate e && v <= 1 + e) [r, g, b]

inGamut :: C3 -> Bool
inGamut = inGamutE 1e-9

-- 表示できない色は、明るさ L と色相 h を保ったまま鮮やかさ C だけを減らす（二分法）
clipChroma :: C3 -> C3
clipChroma (l0, c0, h) =
  let l = clampv l0 0 1
      ok m = inGamut (oklabToRgb (lchToLab (l, m, h)))
      bisect :: Int -> Double -> Double -> Double
      bisect k lo hi = if k >= 40 then lo else let m = (lo + hi) / 2 in if ok m then bisect (k + 1) m hi else bisect (k + 1) lo m
  in if ok c0 then (l, c0, h) else (l, bisect 0 0 c0, h)

mapC3 :: (Double -> Double) -> C3 -> C3
mapC3 f (a, b, c) = (f a, f b, f c)

lchToRgb :: C3 -> C3
lchToRgb lch = mapC3 (\v -> clampv v 0 1) (oklabToRgb (lchToLab (clipChroma lch)))

to255 :: C3 -> (Int, Int, Int)
to255 (r, g, b) = let f v = jsRound (clampv v 0 1 * 255) in (f r, f g, f b)

hexOf :: C3 -> String
hexOf c = let (r, g, b) = to255 c in '#' : concatMap hex2 [r, g, b]
  where hex2 v = [hexDig (v `div` 16), hexDig (v `mod` 16)]
        hexDig d = "0123456789abcdef" !! max 0 (min 15 d)

relLum :: C3 -> Double                        -- 相対輝度（線形の光の量の重みつき和）
relLum (r, g, b) = 0.2126 * srgbToLin r + 0.7152 * srgbToLin g + 0.0722 * srgbToLin b

contrastRatio :: C3 -> C3 -> Double           -- 1〜21
contrastRatio c1 c2 = let a = relLum c1
                          b = relLum c2
                      in (max a b + 0.05) / (min a b + 0.05)

-- コサイン・パレット：色 = A + B·cos(2π(C·t + D))（各成分ごと、0〜1 に切る）
cosPal :: Double -> C3 -> C3 -> C3 -> C3 -> C3
cosPal t (a0, a1, a2) (b0, b1, b2) (c0, c1, c2) (d0, d1, d2) =
  let f a b c d = clampv (a + b * cos (2 * pi * (c * t + d))) 0 1
  in (f a0 b0 c0 d0, f a1 b1 c1 d1, f a2 b2 c2 d2)

-- ---- 切り取りの道具（p5.js の clip の代わり：線や多角形を長方形の中だけに切る）
-- 線分を長方形 [x0, x1] × [y0, y1] の中だけに（リャン–バースキー）
clipSegRect :: Float -> Float -> Float -> Float -> (Float, Float) -> (Float, Float) -> Maybe ((Float, Float), (Float, Float))
clipSegRect x0 y0 x1 y1 (ax, ay) (bx, by) =
  let dx = bx - ax
      dy = by - ay
      edges = [(negate dx, ax - x0), (dx, x1 - ax), (negate dy, ay - y0), (dy, y1 - ay)]
      step Nothing _ = Nothing
      step (Just (t0, t1)) (p, q)
        | p == 0 = if q < 0 then Nothing else Just (t0, t1)
        | otherwise = let r = q / p in if p < 0 then (if r > t1 then Nothing else Just (max t0 r, t1)) else (if r < t0 then Nothing else Just (t0, min t1 r))
  in case foldl' step (Just (0, 1)) edges of
       Just (t0, t1) | t1 > t0 -> Just ((ax + t0 * dx, ay + t0 * dy), (ax + t1 * dx, ay + t1 * dy))
       _ -> Nothing

-- 太さ wt の線分を長方形の中だけに
clipLineW :: (Float, Float, Float, Float) -> Float -> (Float, Float) -> (Float, Float) -> Picture
clipLineW (x0, y0, x1, y1) wt a b = maybe Blank (\(p, q) -> lineW wt p q) (clipSegRect x0 y0 x1 y1 a b)

-- 折れ線を長方形の中だけに
clipPathW :: (Float, Float, Float, Float) -> Float -> [(Float, Float)] -> Picture
clipPathW r wt pts = Pictures (zipWith (clipLineW r wt) pts (drop 1 pts))

-- 凸多角形を長方形の中だけに（サザーランド–ホジマン）
clipPolyRect :: (Float, Float, Float, Float) -> [(Float, Float)] -> [(Float, Float)]
clipPolyRect (x0, y0, x1, y1) poly0 = foldl' cut poly0 [(\(x, _) -> x - x0), (\(x, _) -> x1 - x), (\(_, y) -> y - y0), (\(_, y) -> y1 - y)]
  where
    cut ps f = case ps of
      [] -> []
      _ -> concat [ edge p q | (p, q) <- zip ps (drop 1 ps ++ take 1 ps) ]
      where edge p q = let fp = f p
                           fq = f q
                           cross = let t = fp / (fp - fq) in [(fst p + t * (fst q - fst p), snd p + t * (snd q - snd p))]
                       in if fp >= 0 then (if fq >= 0 then [q] else cross) else (if fq >= 0 then cross ++ [q] else [])

clipPoly :: (Float, Float, Float, Float) -> [(Float, Float)] -> Picture
clipPoly r ps = case clipPolyRect r ps of
  qs@(_ : _ : _ : _) -> Polygon qs
  _ -> Blank

-- 円（中心 x y、直径 d）を長方形の中だけに
clipCircle :: (Float, Float, Float, Float) -> Float -> Float -> Float -> Picture
clipCircle r x y d = clipPoly r (circlePts x y (d / 2) 40)

-- 長方形（左上 x y、幅 w、高さ h）を長方形の中だけに
clipRect :: (Float, Float, Float, Float) -> Float -> Float -> Float -> Float -> Picture
clipRect r x y w h = clipPoly r [(x, y), (x + w, y), (x + w, y + h), (x, y + h)]

circlePts :: Float -> Float -> Float -> Int -> [(Float, Float)]
circlePts x y rad n = [ (x + rad * cos a, y + rad * sin a) | k <- [0 .. n - 1], let a = 2 * pi * i2f k / i2f n ]

-- ---- グラフの道具：G { 左上 x y, 幅 w, 高さ h, x の範囲 x0〜x1, y の範囲 y0〜y1 }
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX :: G -> Double -> Float
gX g v = gx g + f2 (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g

gY :: G -> Double -> Float
gY g v = gy g + gh g - f2 (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

-- 枠と目盛り（目盛りの数は有効数字 4 桁）、x 軸と y 軸の名前
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures
  [ Color (col panelc) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Color (col linec) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , Pictures [ sayT (precN 4 v) (gX g v) (gy g + gh g + 4) 14 (col dimc) True | v <- xt ]
  , Pictures [ sayRM (precN 4 v) (gx g - 5) (gY g v) 14 (col dimc) | v <- yt ]
  , sayR xl (gx g + gw g) (gy g + gh g + 34) 14 (col ink)
  , say yl (gx g) (gy g - 8) 14 (col ink) ]

-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w。1 以下は細い線）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> if w <= 1 then Line pts else thickPath w pts
  _ -> Blank

-- arr !! i を x = xOf i に。長いときは間引いて 600 点まで
drawCurveX :: G -> [Double] -> Color -> Float -> (Int -> Double) -> Picture
drawCurveX g arr c sw xOf =
  let n = length arr
      stride = max 1 ((n + 599) `div` 600)
      pts = [ (gX g (xOf i), gY g v) | (i, v) <- zip [0 ..] arr, i `mod` stride == 0, isFin v ]
  in Color c (polyline sw pts)

-- arr !! i を x = i に
drawCurve :: G -> [Double] -> RGB -> Float -> Picture
drawCurve g arr c sw = drawCurveX g arr (col c) sw i2d

-- arr !! i を x = xs !! i に
drawCurveXs :: G -> [Double] -> [Double] -> RGB -> Float -> Picture
drawCurveXs g arr xs c sw = let xv = U.fromList xs in drawCurveX g arr (col c) sw (\i -> outAt xv i)

-- 凡例：items = [(色, 名前, 点線か)]
legend :: Float -> Float -> [(RGB, String, Bool)] -> Picture
legend x y items = Pictures
  [ Pictures [ Color (col c) (if dsh then dashLine 3 x yy (x + 18) yy 4 3 else lineW 3 (x, yy) (x + 18, yy)), sayLM s (x + 26) yy 14 (col ink) ]
  | (k, (c, s, dsh)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]

log10Safe :: Double -> Double
log10Safe v = logBase 10 (maxN 1e-12 v)

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures . map keepPic

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- 背景（生成りの紙）
paperBoard :: Env -> Picture
paperBoard env = Color (col paperc) (rectTL 0 0 (envW env) (envH env))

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


-- 画素の画像（幅 w × 高さ h、f x y = (赤, 緑, 青) 0〜255）を、左上 (x, y)・幅 dw・高さ dh に置く（p5.js の image）
imageTL :: Float -> Float -> Float -> Float -> Int -> Int -> (Int -> Int -> (Word8, Word8, Word8)) -> Picture
imageTL x y dw dh w h f = Translate (x + dw / 2) (y + dh / 2) (Scale (dw / i2f w) (negate dh / i2f h) (keptBitmap w h f))

-- 作っておいて何コマも使う画像のために、画素のバイト列を覚えておく表（SVG 保存で中身を取り出せるように）
keepTable :: IORef [(BitmapData, B.ByteString)]
keepTable = unsafePerformIO (newIORef [])
{-# NOINLINE keepTable #-}

keptBitmap :: Int -> Int -> (Int -> Int -> (Word8, Word8, Word8)) -> Picture
keptBitmap w h f =
  let bs = BI.unsafeCreate (w * h * 4) $ \ptr ->
        let goY y = when (y < h) (goX y 0 >> goY (y + 1))
            goX y x = when (x < w) $ do
              let (a, b, c) = f x y
                  o = (y * w + x) * 4
              pokeByteOff ptr o a >> pokeByteOff ptr (o + 1) b >> pokeByteOff ptr (o + 2) c >> pokeByteOff ptr (o + 3) (255 :: Word8)
              goX y (x + 1)
        in goY 0
      bd = bitmapDataOfByteString w h (BitmapFormat TopToBottom PxRGBA) bs False
      k = keepBitmap bd bs
  in bs `seq` k `seq` Bitmap k                -- この絵を使うときには、中身がもう覚えられているように

keepBitmap :: BitmapData -> B.ByteString -> BitmapData
keepBitmap bd bs = unsafePerformIO (atomicModifyIORef' keepTable (\m -> (take 400 ((bd, bs) : m), rememberBitmap bd bs)))
{-# NOINLINE keepBitmap #-}

-- 覚えておいた画像を、このコマでも使うと知らせる（SVG 保存のときに中身が見つかるように）
touchBitmap :: BitmapData -> BitmapData
touchBitmap bd = unsafePerformIO (atomicModifyIORef' keepTable (\m -> case lookup bd m of
  Just bs -> ((bd, bs) : take 399 (filter ((/= bd) . fst) m), rememberBitmap bd bs)
  Nothing -> (m, bd)))
{-# NOINLINE touchBitmap #-}

keepPic :: Picture -> Picture
keepPic p = case p of
  Bitmap bd -> let t = touchBitmap bd in t `seq` Bitmap t
  Translate a b q -> Translate a b (keepPic q)
  Scale a b q -> Scale a b (keepPic q)
  Rotate a q -> Rotate a (keepPic q)
  Color c q -> Color c (keepPic q)
  Pictures qs -> Pictures (map keepPic qs)
  _ -> p

-- 画素の列（1 画素 = 赤緑青の 3 バイト、左上から順）の画像
imageVec :: Float -> Float -> Float -> Float -> Int -> Int -> U.Vector Word8 -> Picture
imageVec x y dw dh w h v = imageTL x y dw dh w h (\i j -> let q = 3 * (j * w + i) in (U.unsafeIndex v q, U.unsafeIndex v (q + 1), U.unsafeIndex v (q + 2)))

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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col teal else col rust)
