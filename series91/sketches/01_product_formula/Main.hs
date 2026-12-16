-- ============================================
-- 01 積公式 ─ 【古典】
-- 0 でない整数 n について、ふつうの大きさ |n| と、全部の素数での p 進の大きさをかけると、ちょうど 1 になる：
--   |n| × Π_p |n|_p = 1　　例：72 × (1/8) × (1/9) = 1
-- log を取ると Σ_p v_p(n)·log p = log |n|（log は自然対数）。素数ごとの「割れ方」の合計が、ふつうの大きさとつり合う。
-- 分数 a / b でも成り立つ（分母の素数は付値が負になる）。この「台帳」が、このシリーズ全体の型になる
-- 操作：数字 数を打つ　/ 分数にする　Backspace 1 文字消す　− 符号　↑ ↓ 1 ずつ変える　N 種つきの乱数で新しい数　S 画面を保存（SVG）
-- ============================================
{-# OPTIONS_GHC -O2 #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Exception (evaluate)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.|.))
import Data.Char (isDigit)
import Data.List (foldl', sort, sortBy, nub, elemIndex)
import Data.Ord (comparing)
import qualified Data.Set as Set
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

maxLen1 :: Int
maxLen1 = 9                                   -- ★ 打てる桁数（分子・分母それぞれ）

-- 台帳の 1 行：素数 p、付値 v、付値 × log p
data Row = Row { rP :: !Integer, rV :: !Int, rW :: !Double }
-- 台帳：素数ごとの行、その合計、ふつうの大きさの log
data Ledger = Ledger { lRows :: [Row], lSum :: !Double, lSize :: !Double }

data World = World
  { wNum, wDen :: String                      -- 打った分子・分母（数字の文字列）
  , wInDen  :: !Bool                          -- 分母を打っているか
  , wNeg    :: !Bool                          -- 負の数か
  , wSeed   :: !Int
  , wCur    :: Maybe (Fr, Ledger)             -- 今の数とその台帳（打つたびに計算し直す）
  , wTest   :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "91-01 Product formula" world0)
  { skBack  = col paper
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = refresh (World "72" "" False False 1 Nothing [])

-- 今の数（分数）。0 や分母 0 なら Nothing
current1 :: World -> Maybe Fr
current1 w =
  let n = readI (wNum w) 0
      d = readI (wDen w) 1
  in if n == 0 || d == 0 then Nothing else frMake (if wNeg w then negate n else n) d

readI :: String -> Integer -> Integer
readI s d = if null s then d else read s

refresh :: World -> World
refresh w = w { wCur = fmap (\f -> (f, ledgerOf f)) (current1 w) }

-- 台帳：素数ごとの [p, 付値, 付値 × log p] と、ふつうの大きさの log
ledgerOf :: Fr -> Ledger
ledgerOf f =
  let rows = [ Row p v (i2d v * log (fromInteger p)) | p <- frPrimes f, let v = frVp f p ]
  in Ledger rows (sumOf (map rW rows)) (bigLn (abs (frN f)) - bigLn (frD f))

draw :: Env -> World -> Picture
draw env w = view env
  ( [ paperBg env
    , hudTitle env "Product formula: the sum of how primes divide = the ordinary size" "digits: type a number    /: make a fraction    Backspace: delete    -: sign    Up/Down: +1/-1    N: new number    S: save" ["[classical]"]
    , Color (col panelc) (rectTL 30 100 520 46), Color (col greenc) (frameTL 2 30 100 520 46)
    , sayLM ("x = " ++ shown ++ (if envFrame env `mod` 60 < 30 then "|" else "")) 44 123 24 (col ink) ]
  ++ body
  ++ [ drawSelfTest env (wTest w) ] )
  where
    shown = (if wNeg w then "-" else "") ++ wNum w ++ (if wInDen w then " / " ++ wDen w else "")
    body = case wCur w of
      Nothing -> [ note "Type a nonzero number (0 is divisible by every prime any number of times, so it has no ledger)" 30 190 redc 16 ]
      Just (f, lg) -> ledgerPic f lg

ledgerPic :: Fr -> Ledger -> [Picture]
ledgerPic f lg =
  [ note ("reduced: x = " ++ frStr f) 570 128 dimc 15
  , note ("|x| = " ++ frStr (frMk (abs (frN f)) (frD f)) ++ (if null parts then "" else "     " ++ joinWith "   " parts)) 30 182 ink 16
  , note "Multiply them all: 1 (product formula). Taking logs, the two bars below have the same length" 30 208 greenc 15
  , Color (col ink) (lineW 1.5 (x0, 244) (x0, 262 + i2f (max 1 nr + 2) * rh))
  , note "<- in the denominator (v < 0)" (x0 - 270) 240 dimc 14, note "in the numerator (v > 0) ->" (x0 + 16) 240 dimc 14 ]
  ++ concat [ [ Color (col c) (rectTL x0 y (f2 (rW r) * sc) (rh * 0.56))
              , note ("p = " ++ show (rP r)) 40 (ty y) c 16, note ("v_p(x) = " ++ showI (rV r)) 130 (ty y) ink 15
              , note ("v_p . log p = " ++ fmtN (rW r) 4) 320 (ty y) ink 15 ]
            | (k, r) <- zip [0 ..] rows, let c = pcol k, let y = 270 + i2f k * rh ]
  ++ [ note "no primes at all (x = +-1): every size is 1" 40 (ty yAfterRows) dimc 15 | null rows ]
  ++ [ note "sum over primes" 40 (ty ySum) ink 16, note ("sum v_p . log p = " ++ fmtN (lSum lg) 6) 320 (ty ySum) ink 15 ]
  ++ posBars ++ negBars
  ++ [ Color (col ink) (lineW 2 (xEnd, ySum - 4) (xEnd, ySum + rh * 0.65))
     , note "ordinary size" 40 (ty ySize) ink 16, note ("log |x| = " ++ fmtN (lSize lg) 6) 320 (ty ySize) ink 15
     , Color (col ink) (rectTL x0 ySize (f2 (lSize lg) * sc) (rh * 0.56))
     , Color (col ink) (lineW 2 (x0 + f2 (lSize lg) * sc, ySize - rh - 4) (x0 + f2 (lSize lg) * sc, ySize + rh * 0.65))
     , note (if okEq then "OK: the right ends of the two bars coincide exactly (difference " ++ toExpN 1 (abs (lSum lg - lSize lg)) ++ ")" else "x: they do not match") 660 (ySize + rh + 14) (if okEq then greenc else redc) 16
     , panelBox 30 690 1220 74
     , note "Reading the ledger: add the 'saving' v_p(x) . log p over all primes and it is paid exactly by the ordinary size log |x|." 46 718 ink 15
     , note "Integers (tensors with no legs): equality. Matrices/tensors: an inequality (08). Dark bar = positive v, light bar = negative v (going back)." 46 744 dimc 14 ]
  where
    rows = lRows lg
    nr = length rows
    parts = [ "|x|_" ++ show (rP r) ++ " = " ++ (if rV r == 0 then "1" else if rV r > 0 then "1/" ++ bStr (bPow (rP r) (rV r)) else bStr (bPow (rP r) (negate (rV r)))) | r <- rows ]
    rh = min 46 (360 / i2f (nr + 3)) :: Float
    x0 = 640
    sc = f2 (min 60 (520 / max 1e-9 (maxL (abs (lSize lg) : 1 : map (abs . rW) rows))))
    ty y = y + 19 - (46 - rh) * 0.2
    yAfterRows = 270 + i2f nr * rh
    ySum = yAfterRows + (if null rows then rh else 0) + 10
    ySize = ySum + rh
    idxOf r = maybe 0 id (elemIndex (rP r) (map rP rows))
    pos = filter (\r -> rW r > 0) rows
    ngs = filter (\r -> rW r < 0) rows
    posEnd = x0 + sum [ f2 (rW r) * sc | r <- pos ]
    posBars = [ Color (col (pcol (idxOf r))) (rectTL xs ySum (f2 (rW r) * sc) (rh * 0.56)) | (r, xs) <- zip pos (scanl (\x r -> x + f2 (rW r) * sc) x0 pos) ]
    negBars = [ Color (colA 120 (pcol (idxOf r))) (rectTL (xs + f2 (rW r) * sc) (ySum + rh * 0.13) (negate (f2 (rW r)) * sc) (rh * 0.3)) | (r, xs) <- zip ngs (scanl (\x r -> x + f2 (rW r) * sc) posEnd ngs) ]
    xEnd = posEnd + sum [ f2 (rW r) * sc | r <- ngs ]
    okEq = abs (lSum lg - lSize lg) < 1e-9

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  KChar c | isDigit c -> setCur (if length cur < maxLen1 then (if cur == "0" then [c] else cur ++ [c]) else cur)
  KBack -> if wInDen w && null cur then pure (refresh w { wInDen = False }) else setCur (take (length cur - 1) cur)
  KChar '/' -> pure (refresh w { wInDen = True })
  KChar '-' -> pure (refresh w { wNeg = not (wNeg w) })
  KUp -> stepBy 1
  KDown -> stepBy (-1)
  KChar c | c == 'n' || c == 'N' ->
    let (a, b) = withSeed (1000 + wSeed w) ((,) <$> randomSmooth1 <*> randomSmooth1)
    in pure (refresh w { wNum = show a, wDen = show b, wInDen = True, wSeed = wSeed w + 1 })
  k | isSaveKey k -> saveSvg "product_formula" env (draw env w) >> pure w
  _ -> pure w
  where
    cur = if wInDen w then wDen w else wNum w
    setCur s = pure (refresh (if wInDen w then w { wDen = s } else w { wNum = s }))
    stepBy d = let v = max 0 (readI cur 0 + d) in if length (show v) <= maxLen1 then setCur (show v) else pure w

-- 小さい素数 4 個の積
randomSmooth1 :: R Int
randomSmooth1 = fmap product (replicateR 4 (fmap (\k -> at' [2, 2, 3, 3, 5, 7, 11, 13] k 1) (rndInt 8)))

-- ---------- やってみよう ----------
-- 1. 72 の台帳を読もう。2 の棒と 3 の棒をつなぐと、log 72 の棒と同じ長さになる
-- 2. 「/」を押して分母に 10 を打つと、棒はどう変わる？（分母の素数は左向き）
-- 3. 素数（たとえば 97）を打つと、棒は 1 本だけ。2 のべき（1024）では？
-- 4. N で新しい分数を出し、約分で消える素数がどれかを予想してから台帳を見よう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let one n = let lg = ledgerOf (frMk n 1)
                  back = product [ bPow (rP r) (rV r) | r <- lRows lg ]
              in (back == n, abs (lSum lg - log (fromInteger n)))
      res1 = map one [1 .. 2000]
      ok1 = all fst res1
      worst1 = maxL (0 : map snd res1)
      l72 = lRows (ledgerOf (frMk 72 1))
      fracs = withSeed 91 $ replicateR 50 $ do
        a <- rndBetween 1 5000
        b <- rndBetween 1 5000
        s <- rndInt 2
        pure (frMk (fromIntegral (if s /= 0 then a else negate a)) (fromIntegral b))
      chk f = let lg = ledgerOf f
                  nn = product [ bPow (rP r) (rV r) | r <- lRows lg, rV r > 0 ]
                  dd = product [ bPow (rP r) (negate (rV r)) | r <- lRows lg, rV r <= 0 ]
              in (nn == abs (frN f) && dd == frD f && abs (lSum lg - lSize lg) <= 1e-9, length (filter (\r -> rV r < 0) (lRows lg)))
      rf = map chk fracs
      mixed = sum (map snd rf)
      f2' = frMk (-360) 84
  in [ ("n = 1〜2000：素因数をかけ戻すと n（ぴったり）、Σ v_p·log p = log n（誤差 " ++ toExpN 1 worst1 ++ "）", ok1 && worst1 < 1e-9)
     , ("72 = 2³ × 3²：72 × (1/8) × (1/9) = 1", length l72 == 2 && rV (at' l72 0 (Row 0 0 0)) == 3 && rV (at' l72 1 (Row 0 0 0)) == 2 && (72 :: Integer) == 8 * 9)
     , ("種つきの分数 50 個：正の付値の積 = 分子、負の付値の積 = 分母、合計 = log |x|（負の付値 " ++ show mixed ++ " 個）", all fst rf && mixed > 20)
     , ("−360 / 84 = −30 / 7：v_2 = 1、v_3 = 1、v_5 = 1、v_7 = −1", frN f2' == -30 && frD f2' == 7 && frVp f2' 2 == 1 && frVp f2' 7 == -1)
     , ("とても大きな数の log：log(10^40) = 40·log 10", near (bigLn (10 ^ (40 :: Int))) (40 * log 10) 1e-9) ]

-- ==================================================
-- ここから下は「台帳の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 整数の計算（付値・素因数分解・二項係数・スミス標準形・行列式）は Integer（いくらでも大きい整数）でぴったり。
-- 小数（Double）にするのは log を取るときだけ。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（帳簿：クリーム色の罫紙、こげ茶の文字、帳簿の緑と赤茶）
type RGB = (Float, Float, Float)

paper, ink, greenc, redc, goldc, bluec, dimc, panelc, linec, rulec, whitec :: RGB
paper = (246, 240, 224)                       -- 背景（帳簿の紙）
ink = (48, 36, 28)                            -- 文字（こげ茶）
greenc = (34, 112, 78)
redc = (164, 62, 38)
goldc = (176, 124, 22)
bluec = (52, 96, 140)
dimc = (128, 112, 94)
panelc = (253, 250, 240)
linec = (212, 200, 174)
rulec = (226, 216, 192)
whitec = (255, 255, 255)

-- 素数ごとの色（pcol k）
pcols :: [RGB]
pcols = [(34, 112, 78), (164, 62, 38), (52, 96, 140), (176, 124, 22), (120, 72, 140), (30, 130, 140), (150, 90, 60), (90, 110, 50)]

pcol :: Int -> RGB
pcol k = at' pcols (k `mod` length pcols) ink

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- clampv(v, a, b)：はさむ（NaN なら a に戻す）
clampv :: Double -> Double -> Double -> Double
clampv v a b = if isNaN v then a else if v < a then a else if v > b then b else v

clampI :: Int -> Int -> Int -> Int
clampI v a b = max a (min b v)

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

f2 :: Double -> Float                         -- 描くときの Float（NaN・∞ は 0）
f2 v = if isFin v then realToFrac v else 0

i2f :: Int -> Float
i2f = fromIntegral

i2d :: Int -> Double
i2d = fromIntegral

sumOf :: [Double] -> Double                   -- 左から順に足す（JavaScript の for と同じ順番）
sumOf = foldl' (+) 0

-- Math.max(...a)・Math.min(...a)（空なら −∞・+∞）
maxL, minL :: [Double] -> Double
maxL = foldl' max (-1 / 0)
minL = foldl' min (1 / 0)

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

setAt :: Int -> a -> [a] -> [a]
setAt i v xs = [if k == i then v else x | (k, x) <- zip [0 ..] xs]

-- 文字列を sep でつなぐ（JavaScript の join）
joinWith :: String -> [String] -> String
joinWith sep xs = case xs of
  [] -> ""
  (x : rest) -> x ++ concatMap (sep ++) rest

-- 負の数の「-」を「−」に（p5.js 版の String(v).replace('-', '−')）
showI :: Int -> String
showI v = if v < 0 then '−' : show (negate v) else show v

-- 数を書く（p5.js 版の fmtN：toFixed(d)。"-0.00" は "0.00"、負は "−"。∞ は画面では inf）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "−" else "") ++ fixedDigits n d
  where n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer

fixedDigits :: Integer -> Int -> String
fixedDigits n d =
  let ds = show n
      padded = replicate (d + 1 - length ds) '0' ++ ds
      (ip, fp) = splitAt (length padded - d) padded
  in if d > 0 then ip ++ "." ++ fp else ip

-- v.toExponential(d)（例 8.9e-16）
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

-- +v.toFixed(d)（小数 d 桁に丸めた数。目盛りに使う）
roundFix :: Int -> Double -> Double
roundFix d v = if isFin v then read (map (\c -> if c == '−' then '-' else c) (fmtN v d)) else 0

inBox :: Float -> Float -> Float -> Float -> Float -> Float -> Bool
inBox mx my x y w h = mx >= x && mx <= x + w && my >= y && my <= y + h

-- ---- 種つきの乱数（mulberry32。同じ種なら毎回同じ列 → 同じ例をくり返せる。p5.js 版と同じ列）
newtype Rng = Rng Word32

rndOut :: Word32 -> Double
rndOut a =
  let t1 = (a `xor` (a `shiftR` 15)) * (a .|. 1)
      t2 = t1 `xor` (t1 + (t1 `xor` (t1 `shiftR` 7)) * (t1 .|. 61))
  in fromIntegral (t2 `xor` (t2 `shiftR` 14)) / 4294967296

-- 乱数を順に引く計算（p5.js 版で rnd() を呼ぶ順をそのまま書ける）。状態 = いまの乱数の列
newtype R a = R { runR :: Rng -> (a, Rng) }

instance Functor R where
  fmap f (R g) = R (\s -> case g s of (a, s') -> (f a, s'))
instance Applicative R where
  pure a = R (\s -> (a, s))
  R f <*> R g = R (\s -> case f s of (h, s1) -> case g s1 of (a, s2) -> (h a, s2))
instance Monad R where
  R g >>= k = R (\s -> case g s of (a, s1) -> runR (k a) s1)

rngOf :: Int -> Rng
rngOf s = let w = fromIntegral s :: Word32 in Rng (if w == 0 then 1 else w)

-- seedRng(s) してから計算した結果だけ
withSeed :: Int -> R a -> a
withSeed s m = fst (runR m (rngOf s))

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\(Rng s) -> let a = s + 0x6d2b79f5 in (rndOut a, Rng a))

floorI :: Double -> Int
floorI v = if isNaN v || isInfinite v then 0 else floor (clampv v (-1e15) 1e15)

rndInt :: Int -> R Int                        -- 0〜n−1 の整数
rndInt n = fmap (\u -> min (n - 1) (floorI (u * i2d n))) rnd

rndBetween :: Int -> Int -> R Int             -- a〜b の整数
rndBetween a b = fmap (a +) (rndInt (b - a + 1))

-- n 回くり返して結果を順に集める
replicateR :: Int -> R a -> R [a]
replicateR n m = if n <= 0 then pure [] else do { x <- m; xs <- replicateR (n - 1) m; pure (x : xs) }

-- 乱数を使う左たたみ込み（JavaScript の for で状態を書きかえていく計算）
foldlR :: (b -> a -> R b) -> b -> [a] -> R b
foldlR f = go
  where go acc [] = pure acc
        go acc (x : xs) = f acc x >>= \a -> acc `seq` go a xs

-- ---- 大きな整数（Integer）の道具：整数の計算は全部ぴったり。小数にするのは log を取るときだけ
-- 付値 v_p(n)：n が p で何回割れるか。0 は何回でも割れるので「∞」のかわりに大きな数 infV
infV :: Int
infV = 1000000

vpOf :: Integer -> Integer -> Int
vpOf n0 p = if n0 == 0 then infV else go (abs n0) 0
  where go n k = if n `rem` p == 0 then go (n `quot` p) (k + 1) else k

primesUpTo :: Int -> [Int]                    -- n 以下の素数（ふるい）
primesUpTo n = sieve [2 .. n]
  where sieve (p : xs) = if p * p > n then p : xs else p : sieve [x | x <- xs, x `mod` p /= 0]
        sieve [] = []

isPrimeNum :: Int -> Bool
isPrimeNum n = n >= 2 && all (\d -> n `mod` d /= 0) (takeWhile (\d -> d * d <= n) [2 ..])

-- 素因数分解（試し割り）→ [(p, 指数)]
factorBig :: Integer -> [(Integer, Int)]
factorBig n0 = if abs n0 < 2 then [] else go (abs n0) 2 (0 :: Int)
  where
    go n d cnt
      | d * d > n || cnt >= 3000000 = [(n, 1) | n > 1]
      | n `rem` d == 0 = let (e, m) = strip n d 0 in (d, e) : go m (next d) (cnt + 1)
      | otherwise = go n (next d) (cnt + 1)
    next d = if d == 2 then 3 else d + 2
    strip n d e = if n `rem` d == 0 then strip (n `quot` d) d (e + 1) else (e, n)

-- 自然対数 log n（n > 0。とても大きくても OK：上の 16 桁と桁数から）
bigLn :: Integer -> Double
bigLn n =
  let s = show n
      len = length s
  in if len <= 15 then log (fromInteger n) else log (read (take 16 s) :: Double) + i2d (len - 16) * log 10

bBinom :: Int -> Int -> Integer                -- 二項係数 C(n, k)（ぴったり）
bBinom n k0
  | k0 < 0 || k0 > n = 0
  | otherwise = let k = min k0 (n - k0) in foldl' (\r i -> (r * fromIntegral (n - k + i)) `quot` fromIntegral i) 1 [1 .. k]

bPow :: Integer -> Int -> Integer
bPow b e = if e <= 0 then 1 else b ^ e

-- 大きな数の書き方（22 桁をこえたら、上の 8 桁と桁数）
bStr :: Integer -> String
bStr n = let s = show n in if length s > 22 then take 8 s ++ "...(" ++ show (length s) ++ " digits)" else (if n < 0 then '−' : drop 1 s else s)

-- ---- 分数（分子・分母とも Integer、いつも約分して分母は正）
data Fr = Fr { frN :: !Integer, frD :: !Integer } deriving (Eq, Show)

frMake :: Integer -> Integer -> Maybe Fr
frMake n0 d0
  | d0 == 0 = Nothing
  | otherwise = let (n, d) = if d0 < 0 then (negate n0, negate d0) else (n0, d0)
                    g0 = gcd n d
                    g = if g0 == 0 then 1 else g0
                in Just (Fr (n `quot` g) (d `quot` g))

-- 分母が 0 でないと分かっているとき
frMk :: Integer -> Integer -> Fr
frMk n d = maybe (Fr 0 1) id (frMake n d)

frMul :: Fr -> Fr -> Fr
frMul a b = frMk (frN a * frN b) (frD a * frD b)

frVp :: Fr -> Integer -> Int                  -- 分数の付値：分子の付値 − 分母の付値（負にもなる）
frVp f p = vpOf (frN f) p - vpOf (frD f) p

frStr :: Fr -> String
frStr f = if frD f == 1 then bStr (frN f) else bStr (frN f) ++ " / " ++ bStr (frD f)

frPrimes :: Fr -> [Integer]                   -- 分子か分母を割る素数（小さい順）
frPrimes f = map head' (groupSorted (sort (map fst (factorBig (frN f) ++ factorBig (frD f)))))
  where head' = headOr 0
        groupSorted xs = case xs of
          [] -> []
          (x : rest) -> let (same, other) = span (== x) rest in (x : same) : groupSorted other

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- 罫線の入った帳簿の紙（p5.js 版の paperBg）
paperBg :: Env -> Picture
paperBg env = Pictures
  ( Color (col paper) (rectTL 0 0 (envW env) (envH env))
  : Color (col (214, 170, 150)) (Line [(18.5, 0), (18.5, envH env)])
  : [ Color (col rulec) (Line [(0, y + 0.5), (envW env, y + 0.5)]) | y <- takeWhile (< envH env) [92, 120 ..] ] )

-- 矢印（太さ wt、先の大きさ hs）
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

-- 画面の文字は ASCII だけ（∞ や − などは近い ASCII に直す）
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '∞' -> "inf"; '−' -> "-"; '–' -> "-"; '×' -> "x"; '≈' -> "~"; '≤' -> "<="; '≥' -> ">="; '→' -> "->"; '←' -> "<-"
          '·' -> "."; '…' -> "..."; '✓' -> "OK"; '✗' -> "x"; 'π' -> "pi"; 'δ' -> "delta"; 'ℓ' -> "l"; '′' -> "'"
          '²' -> "^2"; '³' -> "^3"; '±' -> "+-"; 'Σ' -> "sum "; 'Π' -> "prod "; '√' -> "sqrt"; '≠' -> "!="; '⇔' -> "<=>"
          '‖' -> "||"; '₂' -> "2"; '⋯' -> "..."; '≡' -> "=="; '|' -> "|"; '（' -> " ("; '）' -> ")"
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

-- 左揃え・右揃えで上下は中央
sayLM, sayRM :: String -> Float -> Float -> Float -> Color -> Picture
sayLM s x y size c = say s x (y + size * 0.4) size c
sayRM s x y size c = sayR s x (y + size * 0.4) size c

-- 上が y の文字（textAlign(…, TOP)）。center = True なら中央揃え
sayT :: String -> Float -> Float -> Float -> Color -> Bool -> Picture
sayT s x y size c center = (if center then sayC else say) s x (y + size * 0.85) size c

-- p5.js 版の note(s, x, y, 色, 大きさ)：左揃え・BASELINE（大きさは 14 より小さくしない）
note :: String -> Float -> Float -> RGB -> Float -> Picture
note s x y c sz = say s x y (max 14 sz) (col c)

-- p5.js 版の noteC：中央揃え・上下も中央
noteC :: String -> Float -> Float -> RGB -> Float -> Picture
noteC s x y c sz = sayM s x y (max 14 sz) (col c)

-- 幅 w に折り返して、行の間 lh で書く
noteWrap :: String -> Float -> Float -> Float -> RGB -> Float -> Float -> Picture
noteWrap s x y w c sz lh = Pictures [ note ln x (y + lh * i2f i) c sz | (i, ln) <- zip [0 :: Int ..] (wrapText w (max 14 sz) s) ]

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

-- 左上が (x, y) の塗りつぶした長方形（幅・高さが負でもよい）
rectTL :: Float -> Float -> Float -> Float -> Picture
rectTL x y w h = rect (x + w / 2) (y + h / 2) (abs w) (abs h)

-- 左上が (x, y) の長方形の枠（太さ wt）
frameTL :: Float -> Float -> Float -> Float -> Float -> Picture
frameTL wt x y w h = if wt <= 1 then Line [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]
                     else thickPath wt [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y - wt / 2)]

hyp :: Float -> Float -> Float
hyp a b = sqrt (a * a + b * b)

-- 太さ wt の線分（1 以下は細い線）
lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

-- パネル（p5.js 版の panelBox）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Pictures [Color (col panelc) (rectTL x y w h), Color (col linec) (frameTL 1 x y w h)]

-- 確かさの段の色：[classical] 緑、[claimed] 赤茶、[reading] 金
tierCol :: String -> RGB
tierCol k = if k == "[classical]" then greenc else if k == "[claimed]" then redc else goldc

-- 左上の見出し、確かさの段（[classical] [claimed] [reading]）、操作の説明（幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> [String] -> Picture
hudTitle env t s tiers = Pictures
  ( say t 30 38 22 (col ink)
  : [ say k x 37 15 (col (tierCol k)) | (k, x) <- zip tiers (scanl (\x k -> x + textW k 15 + 8) (30 + textW t 22 + 16) tiers) ]
  ++ [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ] )

-- 押されたキー（矢印・数字・文字）を小さな名前にまとめる
data KeyP = KRight | KLeft | KUp | KDown | KSpace | KBack | KChar Char | KOther deriving Eq

keyOf :: Event -> KeyP
keyOf ev = case ev of
  EventKey (SpecialKey KeyRight) Down _ _ -> KRight
  EventKey (SpecialKey KeyLeft) Down _ _ -> KLeft
  EventKey (SpecialKey KeyUp) Down _ _ -> KUp
  EventKey (SpecialKey KeyDown) Down _ _ -> KDown
  EventKey (SpecialKey KeySpace) Down _ _ -> KSpace
  EventKey (SpecialKey KeyBackspace) Down _ _ -> KBack
  EventKey (SpecialKey KeyDelete) Down _ _ -> KBack
  EventKey (Char '\b') Down _ _ -> KBack
  EventKey (Char c) Down _ _ -> KChar c
  _ -> KOther

-- 左クリックの位置（p5.js の座標）
clickAt :: Env -> Event -> Maybe (Float, Float)
clickAt env ev = case ev of
  EventKey (MouseButton LeftButton) Down _ pos -> Just (toP5 env pos)
  _ -> Nothing

isSaveKey :: KeyP -> Bool
isSaveKey k = k == KChar 's' || k == KChar 'S'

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
drawSelfTest env rs = say (selfTestLine rs) (envW env - 200) (envH env - 14) 14 (if all snd rs then col greenc else col redc)
