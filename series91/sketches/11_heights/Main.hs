-- ============================================
-- 11 高さ ─ 【古典】（ディオファントス幾何の基本の道具）／テンソルとのつながりは【読み】
-- 有理数の点 x = (x_0 : x_1 : x_2)（全体を同じ数でかけても同じ点とみなす）の「複雑さ」を、全部の場所で測って足したものが高さ：
--   h(x) = Σ_v log max_i |x_i|_v　（v は ∞ と全部の素数）
-- 積公式のおかげで、全体を c 倍しても h は変わらない。分母をはらって共通の約数で割った整数の組にすると、h = log(いちばん大きい成分)。
-- Eto の解説による読み方では、足が全部 1 点にあるテンソルでは 08 の台帳が「（成分の組の）高さ ≥ 0」になる
-- 操作：クリック 成分を選ぶ　↑ ↓ 成分を 1 ずつ変える　← → かける数 c を変える　N 種つきの乱数で新しい点　S 画面を保存（SVG）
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

scalars11 :: [(Int, Int)]
scalars11 = [(1, 1), (2, 1), (6, 1), (1, 2), (1, 6), (10, 3), (3, 10), (-7, 4)]   -- ★ かける数 c（分子, 分母）

emax11 :: Int
emax11 = 60                                   -- ★ 成分の上限

data World = World
  { wVec  :: [Int]                            -- 整数の組 x（3 つ）
  , wSelI :: !Int                             -- 選んでいる成分
  , wCIdx :: !Int                             -- かける数の番号
  , wSeed :: !Int
  , wTest :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "91-11 Heights" world0)
  { skBack  = col paper
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World [6, 10, 15] 0 5 1 []

scaled11 :: [Int] -> (Int, Int) -> [Fr]       -- c·x（分数の組）
scaled11 v (c0, c1) = [ frMk (fromIntegral x * fromIntegral c0) (fromIntegral c1) | x <- v ]

-- 場所ごとの log max_i |y_i|_v → (∞ での値, [(p, いちばん小さい付値, 柱の値)])（0 の成分は飛ばす）。全部 0 なら Nothing
localLogs11 :: [Fr] -> Maybe (Double, [(Integer, Int, Double)])
localLogs11 ys =
  let nz = filter (\y -> frN y /= 0) ys
      inf = maxL [ bigLn (abs (frN y)) - bigLn (frD y) | y <- nz ]
      ps = sort (nub (concatMap frPrimes nz))
      rows = [ (p, mn, negate (i2d mn) * log (fromIntegral p)) | p <- ps, let mn = minimum [ frVp y p | y <- nz ] ]
  in if null nz then Nothing else Just (inf, rows)

height11 :: [Fr] -> Maybe Double
height11 ys = fmap (\(inf, rows) -> foldl' (\h (_, _, v) -> h + v) inf rows) (localLogs11 ys)

-- 共通の約数で割った整数の組（全部 0 なら Nothing）
primitive11 :: [Int] -> Maybe [Integer]
primitive11 v = let g = foldl' gcd 0 (map fromIntegral v) :: Integer in if g == 0 then Nothing else Just [ fromIntegral x `quot` g | x <- v ]

-- ∞ での測り方を「2 乗の和の平方根」にした高さ
height2of11 :: [Int] -> Maybe Double
height2of11 v = fmap (\pr -> 0.5 * bigLn (sum [ x * x | x <- pr ])) (primitive11 v)

maxAbsLn :: [Integer] -> Double                -- log(いちばん大きい成分の絶対値)
maxAbsLn pr = bigLn (foldl' (\m x -> if abs x > m then abs x else m) 0 pr)

draw :: Env -> World -> Picture
draw env w = view env
  ( [ paperBg env
    , hudTitle env "Heights: measure a point's complexity at every place and add"
        "Click: pick an entry    Up/Down: change it    Left/Right: change the factor c    N: new point    S: save" ["[classical]", "[reading]"]
    , note "integer triple x =" 40 142 ink 16
    , note "(numbers above = log max of each place)" 50 620 dimc 14 ]
  ++ concat [ [ Color (col panelc) (rectTL (180 + i2f i * 90) 114 76 44)
              , Color (col (if i == wSelI w then goldc else linec)) (frameTL (if i == wSelI w then 3 else 1) (180 + i2f i * 90) 114 76 44)
              , noteC (showI (at' (wVec w) i 0)) (218 + i2f i * 90) 136 ink 20 ] | i <- [0 .. 2] ]
  ++ [ note ("factor c = " ++ frStr (frMk (fromIntegral c0) (fromIntegral c1))) 480 142 greenc 18
     , note ("c.x = ( " ++ joinWith " ,  " (map frStr ys) ++ " )") 56 192 ink 18 ]
  ++ body
  ++ [ drawSelfTest env (wTest w) ] )
  where
    c@(c0, c1) = at' scalars11 (wCIdx w) (1, 1)
    ys = scaled11 (wVec w) c
    body = case (localLogs11 ys, primitive11 (wVec w), height11 ys, height2of11 (wVec w)) of
      (Just (inf, rows), Just pr, Just h, Just h2) ->
        let cols = ("place inf", inf, ink, "max |y_i|") : [ ("place " ++ show p, v, pcol k, "min v_p = " ++ showI mn) | (k, (p, mn, v)) <- zip [0 ..] (take 8 rows) ]
            ncol = length cols
            zy = 400
            cw = min 120 (820 / i2f ncol)
            sc = min 40 (150 / f2 (maxL (1 : [ abs v | (_, v, _, _) <- cols ])))
            x0 = 70
            hp = maxAbsLn pr
            okH = abs (hp - h) < 1e-9
        in [ Color (col ink) (lineW 1.5 (x0 - 20, zy) (x0 + i2f ncol * cw + 10, zy)) ]
           ++ concat [ [ Color (col cl) (rectTL (x + cw * 0.2) zy (cw * 0.5) (negate (f2 v) * sc))
                       , noteC lab (x + cw * 0.45) 236 cl 15
                       , noteC sub (x + cw * 0.45) 572 dimc 14
                       , noteC (fmtN v 3) (x + cw * 0.45) 594 cl 14 ]
                     | (k, (lab, v, cl, sub)) <- zip [0 :: Int ..] cols, let x = x0 + i2f k * cw ]
           ++ [ panelBox 920 220 330 390
              , note "height h = sum of all bars" 936 250 ink 15
              , note ("h(c.x) = " ++ fmtN h 6) 936 286 greenc 22
              , note "changing c (Left/Right) moves" 936 322 dimc 14, note "the bars, but not the sum" 936 344 dimc 14
              , note "(product formula)" 936 366 dimc 14
              , note "primitive integer triple:" 936 396 ink 14
              , note ("( " ++ joinWith " , " (map bStr pr) ++ " )") 936 420 ink 17
              , note ("log(largest entry) = " ++ fmtN hp 6) 936 448 (if okH then greenc else redc) 14
              , note (if okH then "OK same as the height" else "x") 936 470 greenc 14
              , note "measuring inf by the root" 936 500 ink 14, note "of the sum of squares:" 936 520 ink 14
              , note ("h2 = " ++ fmtN h2 6 ++ " (>= h >= 0)") 936 546 goldc 16
              , note "both are >= 0" 936 570 dimc 14
              , panelBox 30 640 1220 124
              , note "A reduced fraction a / b, seen as the point (a : b), has height log max(|a|, |b|): the larger of numerator and denominator." 46 664 ink 14
              , note "Bar at place p = -(smallest p-adic valuation of the entries) . log p. Down if all entries divide by p, up if p is in a denominator." 46 688 ink 14
              , note "The height does not depend on the choice of c and is >= 0. The same formula works in larger number systems (14)." 46 712 greenc 14
              , note "Reading (Eto's exposition): for a tensor with all legs at one point H = 0, and the ledger inequality of 08 takes the form" 46 736 goldc 14
              , note "\"height h2 of the entries >= 0\"." 46 756 goldc 14 ]
      _ -> [ note "The all-zero triple is not a point. Change an entry." 56 240 redc 16 ]

event :: Env -> Event -> World -> IO World
event env ev w = case clickAt env ev of
  Just (mx, my) -> pure (foldl' (\ww i -> if inBox mx my (180 + i2f i * 90) 114 76 44 then ww { wSelI = i } else ww) w [0 .. 2])
  Nothing -> case keyOf ev of
    KUp -> pure w { wVec = modV 1 }
    KDown -> pure w { wVec = modV (-1) }
    KRight -> pure w { wCIdx = (wCIdx w + 1) `mod` length scalars11 }
    KLeft -> pure w { wCIdx = (wCIdx w + length scalars11 - 1) `mod` length scalars11 }
    KChar ch | ch == 'n' || ch == 'N' ->
      let v = withSeed (1100 + wSeed w) (do { g <- rndBetween 1 6; xs <- replicateR 3 (rndBetween (-9) 9); pure (map (g *) xs) })
      in pure w { wVec = v, wSeed = wSeed w + 1 }
    k | isSaveKey k -> saveSvg "heights" env (draw env w) >> pure w
    _ -> pure w
  where modV d = [ if i == wSelI w then clampI (x + d) (negate emax11) emax11 else x | (i, x) <- zip [0 ..] (wVec w) ]

-- ---------- やってみよう ----------
-- 1. (6, 10, 15) は共通の約数がない。c = 1 のとき、素数の柱が全部 0 なのを確かめよう
-- 2. ← → で c を変えると、どの柱が動く？ 合計が変わらないことを数字で追おう
-- 3. 成分を (12, 18, 30) にすると、高さは (2, 3, 5) と同じ。なぜ？
-- 4. 高さが log 3 以下の点（成分が −3〜3 の約分した組）は何個くらいある？（有限個しかないのが大事な性質）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let pts = withSeed 91 $ replicateR 100 $ do
        g <- rndBetween 1 6
        xs <- replicateR 3 (rndBetween (-20) 20)
        let v = map (g *) xs
        pure (if all (== 0) v then setAt 0 1 v else v)
      per v =
        let pr = maybe [] id (primitive11 v)
            hp = maxAbsLn pr
            h1 = maybe (0 / 0) id (height11 (scaled11 v (1, 1)))
            hcs = [ maybe (0 / 0) id (height11 (scaled11 v c)) | c <- scalars11 ]
            inf1 = maybe 0 fst (localLogs11 (scaled11 v (1, 1)))
            inf2 = maybe 0 fst (localLogs11 (scaled11 v (10, 3)))
        in ( all (\hc -> near hc hp 1e-9) hcs, maxL [ abs (hc - hp) | hc <- hcs ], all (\hc -> not (hc < -1e-9)) hcs
           , near h1 hp 1e-9, not (near inf1 inf2 1e-9), not (maybe 0 id (height2of11 v) < hp - 1e-12), length hcs )
      rs = map per pts
      cnt = sum [ n | (_, _, _, _, _, _, n) <- rs ]
      worst = maxL (0 : [ e | (_, e, _, _, _, _, _) <- rs ])
      moved = length [ () | (_, _, _, _, m, _, _) <- rs, m ]
      hOf v c = maybe (0 / 0) id (height11 (scaled11 v c))
  in [ ("種つきの点 100 個 × かける数 " ++ show (length scalars11) ++ " 個：h(c·x) = h(x)（いちばん大きいずれ " ++ toExpN 1 worst ++ "）", and [ a | (a, _, _, _, _, _, _) <- rs ] && cnt == 800)
     , ("場所 ∞ の柱は c で動く（動いた点 " ++ show moved ++ " 個）のに、合計は同じ", moved == 100)
     , ("高さ = log(約分した整数の組のいちばん大きい成分)", and [ a | (_, _, _, a, _, _, _) <- rs ])
     , ("高さは 0 以上。2 乗の和の平方根で測った h₂ は h 以上", and [ a && b | (_, _, a, _, _, b, _) <- rs ])
     , ("(6, 10, 15)：高さ log 15。(12, 18, 30) と (2, 3, 5)：どちらも log 5", near (hOf [6, 10, 15] (1, 1)) (log 15) 1e-12 && near (hOf [12, 18, 30] (1, 1)) (log 5) 1e-12 && near (hOf [2, 3, 5] (-7, 4)) (log 5) 1e-12)
     , ("全部 0 の組は null", height11 (scaled11 [0, 0, 0] (1, 1)) == Nothing && primitive11 [0, 0, 0] == Nothing) ]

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
