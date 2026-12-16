-- ============================================
-- 00 p 進の大きさ ─ 【古典】（ヘンゼル、1897）
-- 素数 p を 1 つ決める。整数 n が p で割れる回数を付値 v_p(n) といい、p 進の大きさを |n|_p = p^(−v_p(n)) と決める。
-- p でたくさん割れる数ほど「小さい」。2 つの数の p 進の距離は |m − n|_p。上の木では「同じ枝に長くいる数どうし」が近い。
-- 下はふつうの数直線。同じ色 = 選んだ数からの p 進の距離が同じ。素数や割り算の基本はシリーズ 16（暗号への応用はシリーズ 34）
-- 操作：1・2・3 素数 p = 2・3・5　クリック / ← → 数を選ぶ　マウスを乗せる 2 つの距離をくらべる　S 画面を保存（SVG）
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

plist0, levels0 :: [Int]
plist0 = [2, 3, 5]                            -- ★ 使う素数
levels0 = [5, 3, 2]                           -- ★ 木の深さ（葉の数は p の 深さ 乗：32・27・25）

data World = World
  { wPIdx :: !Int                             -- 素数の番号
  , wSel  :: !Int                             -- 選んだ数
  , wTest :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "91-00 p-adic size" (World 0 12 []))
  { skBack  = col paper
  , skStart = \_ -> do
      printSelfTest selfTest
      pure (World 0 12 selfTest)
  , skDraw  = draw
  , skEvent = event }

-- 付値（0 は何回でも割れるので「∞」= infV）
vpNum :: Int -> Int -> Int
vpNum n p = if n == 0 then infV else vpOf (fromIntegral n) (fromIntegral p)

-- p 進の大きさ
padicAbs :: Int -> Int -> Double
padicAbs n p = if n == 0 then 0 else i2d p ** negate (i2d (vpNum n p))

-- 葉を左から並べる順番：下の位（p 進の 1 の位）から順に見る
leafRank :: Int -> Int -> Int -> Int
leafRank n0 p lv = go n0 0 lv
  where go n r k = if k <= 0 then r else go (n `div` p) (r * p + n `mod` p) (k - 1)

-- 木の根から、m と n が同じ枝にいる段数（= 下の位が何桁そろうか）
sharedDepth :: Int -> Int -> Int -> Int -> Int
sharedDepth m0 n0 p lv = go m0 n0 0
  where go m n d = if d < lv && m `mod` p == n `mod` p then go (m `div` p) (n `div` p) (d + 1) else d

pOf, lvOf :: Int -> Int
pOf k = at' plist0 k 2
lvOf k = at' levels0 k 5

leafX0 :: Int -> Int -> Int -> Float          -- 葉 n の x
leafX0 p lv n = 60 + ((i2f (leafRank n p lv) + 0.5) / i2f (p ^ lv)) * 1160

lineX0 :: Int -> Int -> Float                 -- 数直線の n の x
lineX0 cnt n = 60 + ((i2f n + 0.5) / i2f cnt) * 1160

-- 段 k の節（p^k で割った余りが res の数の集まり）の x = 下にある葉の平均
nodeX0 :: Int -> Int -> Int -> Int -> Float
nodeX0 p lv res k = let xs = [ leafX0 p lv n | n <- [res, res + p ^ k .. p ^ lv - 1] ] in sum xs / max 1 (i2f (length xs))

nearCol0 :: Int -> Int -> RGB                 -- 近いほど濃い緑
nearCol0 v lv = let t = f2 (clampv (i2d v / i2d lv) 0 1) in (226 - 192 * t, 222 - 110 * t, 200 - 122 * t)

-- マウスが乗っている数（なければ −1）
hoverOf :: Env -> Int -> Int -> Int
hoverOf env p lv =
  let (mx, my) = mouseP env
      cnt = p ^ lv
      h1 = [ n | n <- [0 .. cnt - 1], abs (mx - leafX0 p lv n) < 580 / i2f cnt, my > 400, my < 480 ]
      h2 = [ n | n <- [0 .. cnt - 1], abs (mx - lineX0 cnt n) < 580 / i2f cnt, my > 570, my < 640 ]
  in lastOr (-1) (h1 ++ h2)

draw :: Env -> World -> Picture
draw env w = view env
  ( [ paperBg env
    , hudTitle env "p-adic size: the more often p divides a number, the smaller it is" "1/2/3: prime p = 2/3/5    click or Left/Right: pick a number    hover: compare two distances    S: save" ["[classical]"] ]
  -- 木
  ++ [ Color (col (if onPath then redc else dimc)) (lineW (if onPath then 3 else 1.2) (nodeX0 p lv res k, ty + i2f k * lh) (nodeX0 p lv child (k + 1), ty + i2f (k + 1) * lh))
     | k <- [0 .. lv - 1], let stepN = p ^ k, res <- [0 .. stepN - 1], d <- [0 .. p - 1]
     , let child = res + d * stepN, let onPath = sel `mod` stepN == res && sel `mod` (stepN * p) == child ]
  ++ concat [ [ Color (colA 235 paper) (rectTL 18 (ty + (i2f k + 0.5) * lh - 18) (textW s 14 + 10) 22)
              , note s 22 (ty + (i2f k + 0.5) * lh - 2) dimc 14 ]
            | k <- [0 .. lv - 1], let s = "mod " ++ show (p ^ (k + 1)) ]
  ++ [ Color (col ink) (circleAt (nodeX0 p lv 0 0) ty 9) ]
  ++ concat [ [ Color (col c) (circleAt x 446 dd), Color (col (if n == hov then ink else linec)) (ringAt x 446 dd (if n == hov then 2 else 1))
              , noteC (show n) x 446 (if n == sel || v * 2 >= lv then whitec else ink) 14 ]
            | n <- [0 .. cnt - 1], let x = leafX0 p lv n, let (v, c) = vc n ]
  ++ [ note ("Tree: 0.." ++ show (cnt - 1) ++ " ordered so that low digits agree. Red = chosen " ++ show sel ++ ". Darker green = p-adically closer (same branch longer).") 60 492 ink 14
     , note "Left labels: the remainder used to split at that level." 60 512 dimc 14
     -- 数直線
     , Color (col ink) (lineW 1.5 (50, ly) (1230, ly)) ]
  ++ concat [ [ Color (col c) (rectTL (x - 13) (ly - 13) 26 26), Color (col (if n == hov then ink else linec)) (frameTL (if n == hov then 2 else 1) (x - 13) (ly - 13) 26 26)
              , noteC (show n) x ly (if n == sel || v * 2 >= lv then whitec else ink) 14 ]
            | n <- [0 .. cnt - 1], let x = lineX0 cnt n, let (v, c) = vc n ]
  ++ [ note "Ordinary number line: neighbours are usually far apart p-adically; numbers p^k apart are p-adically close" 60 (ly + 44) ink 14
     -- 数字
     , panelBox 30 668 1220 96
     , note ("p = " ++ show p ++ "    chosen n = " ++ show sel ++ "    valuation v_p(n) = " ++ (if sel == 0 then "inf (0 is divisible any number of times)" else show v0)
             ++ "    p-adic size |n|_p = " ++ (if sel == 0 then "0" else if v0 == 0 then "1" else "1 / " ++ show (p ^ v0))) 46 696 ink 16
     , if hov >= 0 && hov /= sel
         then let dv = vpNum (hov - sel) p
              in note ("m = " ++ show hov ++ ": ordinary distance |m - n| = " ++ show (abs (hov - sel)) ++ "    p-adic distance |m - n|_p = " ++ (if dv == 0 then "1" else "1 / " ++ show (p ^ dv)) ++ " (p divides m - n " ++ show dv ++ " times)") 46 724 greenc 16
         else note "Hover over a leaf or a number to see its ordinary distance and its p-adic distance from the chosen number" 46 724 dimc 15
     , note "Example: |72|_2 = 1/8 (72 = 2^3 x 9), |72|_3 = 1/9. The p-adic triangle inequality is strong: |x + y|_p <= max(|x|_p, |y|_p)" 46 750 dimc 14
     , drawSelfTest env (wTest w) ] )
  where
    p = pOf (wPIdx w)
    lv = lvOf (wPIdx w)
    cnt = p ^ lv
    sel = wSel w
    ty = 130
    lh = (430 - ty) / i2f lv
    ly = 600
    dd = if cnt > 30 then 26 else 30
    hov = hoverOf env p lv
    v0 = vpNum sel p
    vc n = let v = if n == sel then lv else sharedDepth n sel p lv in (v, if n == sel then redc else nearCol0 v lv)

event :: Env -> Event -> World -> IO World
event env ev w = case clickAt env ev of
  Just (mx, my) ->
    let hits = [ n | n <- [0 .. cnt - 1], abs (mx - leafX0 p lv n) < 580 / i2f cnt && my > 400 && my < 480 ]
               ++ [ n | n <- [0 .. cnt - 1], abs (mx - lineX0 cnt n) < 580 / i2f cnt && my > 570 && my < 640 ]
    in pure w { wSel = lastOr (wSel w) hits }
  Nothing -> case keyOf ev of
    KChar c | c `elem` "123" -> let k = fromEnum c - fromEnum '1' in pure w { wPIdx = k, wSel = min (wSel w) (pOf k ^ lvOf k - 1) }
    KRight -> pure w { wSel = (wSel w + 1) `mod` cnt }
    KLeft -> pure w { wSel = (wSel w + cnt - 1) `mod` cnt }
    k | isSaveKey k -> saveSvg "p_adic_size" env (draw env w) >> pure w
    _ -> pure w
  where
    p = pOf (wPIdx w)
    lv = lvOf (wPIdx w)
    cnt = p ^ lv

-- ---------- やってみよう ----------
-- 1. p = 2 で 0 を選ぼう。濃い緑の数（0 に 2 進で近い数）はどれ？ 16 と 1 では、どちらが 0 に近い？
-- 2. p = 3 に変えて 12 を選ぶと、近い数はどう変わる？（12 − m が 3 で何回割れるかを数えよう）
-- 3. 数直線でとなりどうしの数（n と n + 1）の p 進の距離は、いつも 1。なぜ？
-- 4. ★ levels0 の 2 進の深さを 6 にすると、葉は 64 個。木はどう見える？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let xys = [ (p, x, y) | p <- plist0, x <- [-40 .. 40], y <- [-40 .. 40], x /= 0, y /= 0 ]
      cnt = length xys
      okMul = all (\(p, x, y) -> vpNum (x * y) p == vpNum x p + vpNum y p) xys
      okUlt = all (\(p, x, y) -> x + y == 0 || vpNum (x + y) p >= min (vpNum x p) (vpNum y p)) xys
      trees = [ (p, lv, p ^ lv) | (p, lv) <- zip plist0 levels0 ]
      pairList = [ sharedDepth a b p lv == min lv (vpNum (a - b) p) | (p, lv, n) <- trees, a <- [0 .. n - 1], b <- [0 .. n - 1], a /= b ]
      okPerm = and [ Set.size (Set.fromList [ leafRank a p lv | a <- [0 .. n - 1] ]) == n | (p, lv, n) <- trees ]
  in [ ("|72|_2 = 1/8、|72|_3 = 1/9、|72|_5 = 1", padicAbs 72 2 == 1 / 8 && near (padicAbs 72 3) (1 / 9) 1e-15 && padicAbs 72 5 == 1)
     , ("v_p(x·y) = v_p(x) + v_p(y)（" ++ show cnt ++ " 組、p = 2, 3, 5）", okMul && cnt > 19000)
     , ("強い三角不等式 v_p(x + y) ≥ min(v_p(x), v_p(y))（同じ " ++ show cnt ++ " 組）", okUlt)
     , ("木で同じ枝にいる段数 = v_p(m − n)（全部の組 " ++ show (length pairList) ++ "）", and pairList && length pairList > 2000)
     , ("葉の並べ方は 0〜p^L − 1 の並べかえ（重なりなし）", okPerm) ]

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
