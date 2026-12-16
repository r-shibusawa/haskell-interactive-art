-- ============================================
-- 03 どの素数が 2 つの平方の和か ─ 【古典】素数 p が x² + y² と書けるのは、p = 2 か、p を 4 で割って 1 余るときだけ。
-- 「書けるかどうか」が「ある数 m で割った余り」だけで決まる。形を x² + xy + y² や x² + 2y² に変えると、m は 3 や 8 に変わる。
-- 素数を「m で割った余り」の列に並べ、書ける素数を金色にする。どの列も一色になる m を探そう
-- 操作：1〜6 形を選ぶ　← → 割る数 m　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2, rose)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.|.))
import Data.Complex (Complex (..), magnitude, phase, realPart, imagPart)
import Data.List (foldl', sort, sortBy, nub)
import Data.Ord (comparing)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32, Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

pMax :: Int
pMax = 500                                    -- ★ 調べる素数の上限

forms :: [Form]
forms = [(1, 0, 1), (1, 1, 1), (1, 0, 2), (1, 0, 3), (1, 1, 2), (1, 0, 5)]   -- ★ 形 ax² + bxy + cy² の (a, b, c)

data World = World { wWhich, wM :: !Int, wTest :: [(String, Bool)] }

plist :: [Int]
plist = primesBelow pMax

-- rep !! i = 形 i で書ける素数か（plist の順）
rep :: [[Bool]]
rep = [ let r = repCounts f pMax in [ vAt r p > 0 | p <- plist ] | f <- forms ]

main :: IO ()
main = runSketch (sketch "93-03 Which primes" world0)
  { skBack  = col night
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \_ _ w -> pure w
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World 0 3 []                         -- ★ 最初の形と、割る数 m

-- 余りごとに：その列の素数が「全部書ける」1、「全部書けない」−1、「まざる」0、「素数なし」2
columnKinds :: Form -> Int -> Int -> [Int]
columnKinds f m pmax =
  let r = repCounts f pmax
      ps = primesBelow pmax
  in [ case [ if vAt r p > 0 then 1 else -1 | p <- ps, p `mod` m == k ] of
         [] -> 2
         vs -> if all (== 1) vs then 1 else if all (== -1) vs then -1 else 0
     | k <- [0 .. m - 1] ]

isPure :: Form -> Int -> Int -> Bool
isPure f m pmax = all (/= 0) (columnKinds f m pmax)

smallestPure :: Form -> Int -> Int
smallestPure f pmax = headOr (-1) [ m | m <- [2 .. 60], isPure f m pmax ]

draw :: Env -> World -> Picture
draw env w = view env (
  [ hudTitle env "Which primes can be written? Find the rule by residues" "1-6 choose the form   Left/Right divide by m   S save (SVG)" ]
  ++ concat [ [ boxTL panelc (if i == which then gold else linec) (if i == which then 2 else 1) x 92 188 34
              , noteC (show (i + 1) ++ ": " ++ formStr g) (x + 94) 109 (if i == which then gold else dimc) 14 ]
            | (i, g) <- zip [0 ..] forms, let x = 30 + i2f i * 200 ]
  ++ [ note ("primes p < " ++ show pMax ++ " in columns by p mod " ++ show m ++ ".  gold: p = " ++ formStr f ++ " is possible,  gray: not") 30 156 ink 15 ]
  ++ concat [ [ Color (col (if k == 0 then (70, 36, 52) else panelc)) (rectTL (x + 2) (y0 - 26) (cw - 4) (envH env - y0 - 66))
              , noteC ((if cw < 60 then "" else "r = ") ++ show r) (x + cw / 2) (y0 - 12) ink 14
              , noteC (case k of { 1 -> "all o"; -1 -> "all x"; 0 -> "mixed"; _ -> "-" }) (x + cw / 2) (envH env - 108) (case k of { 1 -> gold; 0 -> rose; _ -> dimc }) 14 ]
            | (r, k) <- zip [0 :: Int ..] kinds, let x = x0 + i2f r * cw ]
  ++ concat (placed (zip plist (at' rep which [])))
  ++ [ noteC (if pure' then "OK m = " ++ show m ++ ": every column has one colour, so it is decided by p mod " ++ show m
              else "m = " ++ show m ++ ": the red columns mix both. Change m with Left/Right until no column is red") (envW env / 2) (envH env - 72) (if pure' then okc else rose) 16
     , note "[classical] Form 6 (x^2 + 5y^2) needs m = 20: another form also has discriminant -20 (09, 10)" 30 (envH env - 40) dimc 14
     , drawSelfTest env (wTest w) ])
  where
    which = wWhich w
    m = wM w
    f = at' forms which (1, 0, 1)
    kinds = columnKinds f m pMax
    pure' = all (/= 0) kinds
    x0 = 30
    cw = (envW env - 60) / i2f m
    per = max 1 (floor ((cw - 6) / 38)) :: Int
    y0 = 200
    -- 素数を、その列の中に順に置く
    placed = go (replicate m 0)
      where
        go _ [] = []
        go cnt ((p, on) : rest) =
          let r = p `mod` m
              c = at' cnt r 0
              x = x0 + i2f r * cw + (cw - i2f per * 38) / 2 + i2f (c `mod` per) * 38
              y = y0 + 8 + i2f (c `div` per) * 20
              pic = if y > envH env - 130 then [] else
                      [ Color (col (if on then gold else (52, 56, 100))) (rectTL (x + 1) y 36 17)
                      , noteC (show p) (x + 19) (y + 9) (if on then night else dimc) 14 ]
          in pic : go [ if j == r then v + 1 else v | (j, v) <- zip [0 ..] cnt ] rest

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (Char c) Down _ _
    | c >= '1' && c <= '6' -> pure w { wWhich = fromEnum c - fromEnum '1' }
    | c == 's' || c == 'S' -> saveSvg "which_primes" env (draw env w) >> pure w
  EventKey (SpecialKey KeyRight) Down _ _ -> pure w { wM = min 24 (wM w + 1) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure w { wM = max 2 (wM w - 1) }
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 形 1（x² + y²）で m = 3 から始めて、m = 4 にしよう。余り 1 の列は全部金色、余り 3 の列は全部灰色。余り 2 の列には 2 だけ
-- 2. 形 2（x² + xy + y²）は m = 3、形 3（x² + 2y²）は m = 8 で決まる。m = 12 や 16 でも一色になるのはなぜ？
-- 3. 形 5（x² + xy + 2y²）の m を探そう（ヒント：b² − 4ac = −7）
-- 4. 形 6（x² + 5y²）は m = 4, 5, 10 ではだめで、m = 20 で初めて一色になる。余り 3 と 7 の素数はどこへ行った？（09 で 2x² + 2xy + 3y² を見る）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let ps = primesBelow 500
      rr = [ repCounts f 500 | f <- forms ]
      ok i cond = and [ (vAt (at' rr i U.empty) p > 0) == cond p | p <- ps ]
      ok0 = ok 0 (\p -> p == 2 || p `mod` 4 == 1)
      ok1 = ok 1 (\p -> p == 3 || p `mod` 3 == 1)
      ok2 = ok 2 (\p -> p == 2 || p `mod` 8 == 1 || p `mod` 8 == 3)
      ok3 = ok 3 (\p -> p == 3 || p `mod` 3 == 1)
      ok4 = ok 4 (\p -> p == 7 || p `mod` 7 == 1 || p `mod` 7 == 2 || p `mod` 7 == 4)
      ok5 = ok 5 (\p -> p == 5 || p `mod` 20 == 1 || p `mod` 20 == 9)
      sm = [ smallestPure f 500 | f <- forms ]
      r0 = at' rr 0 U.empty
  in [ ("素数 p < 500（" ++ show (length ps) ++ " 個）：p = x² + y² ⇔ p = 2 か p ≡ 1 (mod 4)", ok0 && length ps == 95)
     , ("p = x² + xy + y² ⇔ p = 3 か p ≡ 1 (mod 3)", ok1)
     , ("p = x² + 2y² ⇔ p = 2 か p ≡ 1, 3 (mod 8)", ok2)
     , ("p = x² + 3y² ⇔ p = 3 か p ≡ 1 (mod 3)、p = x² + xy + 2y² ⇔ p = 7 か p ≡ 1, 2, 4 (mod 7)", ok3 && ok4)
     , ("p = x² + 5y² ⇔ p = 5 か p ≡ 1, 9 (mod 20)", ok5)
     , ("どの列も一色になるいちばん小さい m は、形の順に 4, 3, 8, 3, 7, 20（計算結果 " ++ joinWith ", " (map show sm) ++ "）", sm == [4, 3, 8, 3, 7, 20])
     , ("x² + y² は m = 3 では決まらない（余り 1 の列に 7 と 13 がまざる）", not (isPure (1, 0, 1) 3 500) && vAt r0 7 == 0 && vAt r0 13 > 0) ]

-- ==================================================
-- ここから下は「テータ関数の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 整数の計算（数え上げ、約数、類数、係数）は正確な整数（Int は 64 ビット、大きくなるところは Integer）。
-- テータ関数の値や積分は Double（倍精度）、描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（夜の格子：深い藍の地、やわらかい白の文字、金と水色のしるし）
type RGB = (Float, Float, Float)

night, ink, gold, aqua, rose, okc, badc, dimc, panelc, linec :: RGB
night = (17, 19, 46)                          -- 背景（夜の藍）
ink = (234, 236, 247)                         -- 文字（やわらかい白）
gold = (244, 200, 92)
aqua = (96, 216, 208)
rose = (246, 138, 156)
okc = (130, 224, 154)
badc = (255, 120, 110)
dimc = (160, 165, 202)
panelc = (27, 30, 66)
linec = (64, 69, 122)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

w8 :: Float -> Word8                          -- 0〜255 の小数を画素の 1 バイトに
w8 v = if isNaN v then 0 else fromIntegral (max 0 (min 255 (round v :: Int)))

-- clampv(v, a, b)：はさむ（NaN なら a に戻す）
clampv :: Double -> Double -> Double -> Double
clampv v a b = if isNaN v then a else if v < a then a else if v > b then b else v

clampI :: Int -> Int -> Int -> Int
clampI v a b = max a (min b v)

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

f2 :: Double -> Float                         -- 描くときの Float（NaN は 0）
f2 v = if isFin v then realToFrac v else 0

i2f :: Int -> Float
i2f = fromIntegral

i2d :: Int -> Double
i2d = fromIntegral

floorI :: Double -> Int
floorI v = if isNaN v || isInfinite v then 0 else floor (clampv v (-1e15) 1e15)

jsRound :: Double -> Int                      -- Math.round（.5 は大きいほうへ）
jsRound v = floorI (v + 0.5)

-- JavaScript の a % b（小数。符号は a と同じ。ちょうどの計算）
fmodD :: Double -> Double -> Double
fmodD a b
  | not (isFin a) || b == 0 = 0
  | abs (a / b) < 1e18 = a - b * fromIntegral (truncate (a / b) :: Int)
  | otherwise = a - b * fromIntegral (truncate (a / b) :: Integer)

at' :: [a] -> Int -> a -> a                   -- リストの i 番目（なければ d）
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

lastOr :: a -> [a] -> a
lastOr d xs = if null xs then d else last xs

joinWith :: String -> [String] -> String      -- JavaScript の join
joinWith sep xs = case xs of
  [] -> ""
  (x : rest) -> x ++ concatMap (sep ++) rest

-- 数を書く。toFixed は JavaScript の v.toFixed(d) と同じ（ちょうどの 10 進で丸める）
toFixed :: Double -> Int -> String
toFixed v d
  | isNaN v = "NaN"
  | isInfinite v = if v > 0 then "Infinity" else "-Infinity"
  | otherwise = (if v < 0 then "-" else "") ++ fixedDigits n d
  where n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer

fixedDigits :: Integer -> Int -> String
fixedDigits n d =
  let ds = show n
      padded = replicate (d + 1 - length ds) '0' ++ ds
      (ip, fp) = splitAt (length padded - d) padded
  in if d > 0 then ip ++ "." ++ fp else ip

-- p5.js 版の fmtN：toFixed(d)、"-0.00" は "0.00" に、マイナスは "−"
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = let s = toFixed v d
                    s' = if take 1 s == "-" && all (`elem` "0.") (drop 1 s) then drop 1 s else s
                in case s' of
                     ('-' : r) -> '−' : r
                     _ -> s'

-- p5.js 版の fmtE：1.2 × 10^−13 の形
fmtE :: Double -> Int -> String
fmtE v d
  | isNaN v = "?"
  | v == 0 = "0"
  | otherwise = repl (toExpN d v)
  where repl s = case s of
          ('e' : '-' : r) -> " × 10^−" ++ r
          ('e' : '+' : r) -> " × 10^" ++ r
          (c : r) -> c : repl r
          [] -> []

-- v.toExponential(d)
toExpN :: Int -> Double -> String
toExpN d v
  | not (isFin v) = jsNum v
  | v == 0 = "0" ++ (if d > 0 then "." ++ replicate d '0' else "") ++ "e+0"
  | otherwise =
      let (n2, e2) = sigDigits (d + 1) v
          ds = show n2
      in (if v < 0 then "-" else "") ++ take 1 ds ++ (if d > 0 then "." ++ drop 1 ds else "") ++ "e" ++ (if e2 >= 0 then "+" else "-") ++ show (abs e2)

-- 有効数字 k 桁：(k 桁の整数, 先頭の桁の指数)
sigDigits :: Int -> Double -> (Integer, Int)
sigDigits k v =
  let a = toRational (abs v)
      top = 10 ^ k :: Integer
      e0 = floor (logBase 10 (abs v)) :: Int
      pick e = (floor (a / (10 ^^ (e - k + 1)) + 1 / 2) :: Integer, e)
      (n1, e1) = let (n, e) = pick e0 in if n >= top then pick (e0 + 1) else if n < top `div` 10 then pick (e0 - 1) else (n, e)
  in if n1 >= top then (n1 `div` 10, e1 + 1) else (n1, e1)

-- v.toPrecision(k)（文字列。0.00400 のように末尾の 0 も残す）
toPrecisionS :: Int -> Double -> String
toPrecisionS k v
  | not (isFin v) = jsNum v
  | v == 0 = if k > 1 then "0." ++ replicate (k - 1) '0' else "0"
  | otherwise =
      let (n2, e2) = sigDigits k v
          ds = show n2
          sg = if v < 0 then "-" else ""
      in sg ++ if e2 < -6 || e2 >= k then take 1 ds ++ (if k > 1 then "." ++ drop 1 ds else "") ++ "e" ++ (if e2 >= 0 then "+" else "-") ++ show (abs e2)
               else if e2 >= 0 then take (e2 + 1) ds ++ (if k > e2 + 1 then "." ++ drop (e2 + 1) ds else "")
               else "0." ++ replicate (negate e2 - 1) '0' ++ ds

-- +v.toPrecision(k) を String にしたもの（目盛りの数）
precN :: Int -> Double -> String
precN k v
  | not (isFin v) || v == 0 = jsNum v
  | otherwise = let (n2, e2) = sigDigits k v
                    r = fromRational (fromIntegral n2 * 10 ^^ (e2 - k + 1)) :: Double
                in jsNum (if v < 0 then negate r else r)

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

-- 整数を書く（マイナスは "−"。p5.js 版の String(v).replace('-', '−')）
showM :: (Show a, Integral a) => a -> String
showM v = if v < 0 then '−' : show (negate v) else show v

-- リストの要素を全部、今すぐ計算する
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs
-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- 画面の文字は ASCII だけ（記号は近い ASCII に直す）
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '∞' -> "inf"; '−' -> "-"; '×' -> "x"; '≈' -> "~"; '≤' -> "<="; '≥' -> ">="; '→' -> "->"; '←' -> "<-"
          '·' -> "."; '…' -> "..."; '✓' -> "OK"; '✗' -> "x"; 'π' -> "pi"; 'θ' -> "theta"; 'ϑ' -> "theta"
          'τ' -> "tau"; '²' -> "^2"; '³' -> "^3"; '⁴' -> "^4"; '±' -> "+-"; 'ξ' -> "xi"; 'ζ' -> "zeta"; 'Λ' -> "Lambda"
          'Γ' -> "Gamma"; 'χ' -> "chi"; 'ψ' -> "psi"; 'Σ' -> "sum "; 'Π' -> "prod "; '√' -> "sqrt"; '≠' -> "!="
          '≡' -> "="; '⇔' -> "<->"; '—' -> "-"; '　' -> "  "
          _ -> if fromEnum c < 128 then [c] else "?"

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

sayRM :: String -> Float -> Float -> Float -> Color -> Picture
sayRM s x y size c = sayR s x (y + size * 0.4) size c

sayLM :: String -> Float -> Float -> Float -> Color -> Picture
sayLM s x y size c = say s x (y + size * 0.4) size c

-- p5.js 版の note・noteC・noteR（大きさは 14 より小さくしない）
note, noteC, noteR :: String -> Float -> Float -> RGB -> Float -> Picture
note s x y c sz = say s x y (max 14 sz) (col c)
noteC s x y c sz = sayM s x y (max 14 sz) (col c)
noteR s x y c sz = sayR s x y (max 14 sz) (col c)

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
ringAt x y d wt = if wt <= 1 then Translate x y (Circle (max 0 d / 2)) else Translate x y (ring (max 0 d / 2) wt)

-- 左上が (x, y) の塗りつぶした長方形
rectTL :: Float -> Float -> Float -> Float -> Picture
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

-- 左上が (x, y) の長方形の枠（太さ wt）
frameTL :: Float -> Float -> Float -> Float -> Float -> Picture
frameTL wt x y w h = if wt <= 1 then Line [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]
                     else thickPath wt [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y - wt / 2)]

-- 枠つきの長方形（塗り f、枠 s、太さ wt）
boxTL :: RGB -> RGB -> Float -> Float -> Float -> Float -> Float -> Picture
boxTL f s wt x y w h = Pictures [Color (col f) (rectTL x y w h), Color (col s) (frameTL wt x y w h)]

-- 太さ wt の線分（1 以下は細い線）
lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

-- 折れ線（点が 2 つ以上あるときだけ）
polyW :: Float -> [(Float, Float)] -> Picture
polyW wt pts = case pts of
  (_ : _ : _) -> if wt <= 1 then Line pts else thickPath wt pts
  _ -> Blank

-- 点線
dashLine :: Float -> Float -> Float -> Float -> Float -> Float -> Float -> Picture
dashLine wt x1 y1 x2 y2 on off =
  let l = sqrt ((x2 - x1) ^ (2 :: Int) + (y2 - y1) ^ (2 :: Int))
      per = on + off
      p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)
  in if not (l > 0) || not (per > 0) then Blank else
       Pictures [ lineW wt (p s) (p (min l (s + on))) | s <- takeWhile (< l) (iterate (+ per) 0) ]

-- 円弧（中心、半径、角度 a0 → a1。p5.js と同じく y は下向き）
arcPts :: Float -> Float -> Float -> Float -> Float -> Int -> [(Float, Float)]
arcPts cx cy r a0 a1 n = [ (cx + r * cos a, cy + r * sin a) | k <- [0 .. n], let a = a0 + (a1 - a0) * i2f k / i2f n ]

-- パネル（p5.js 版の panelBox）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = boxTL panelc linec 1 x y w h

-- 左上の見出し・確かさの段階（[classical]）・操作の説明（幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = hudTitleT env t s "[classical]"

hudTitleT :: Env -> String -> String -> String -> Picture
hudTitleT env t s tier = Pictures (say t 30 38 22 (col ink) : say tier (30 + textW t 22 + 14) 37 15 (col gold)
  : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])

-- 画像を (x, y) から幅 dw・高さ dh に広げて描く（f x y = 色。y は上から）
imgPic :: Float -> Float -> Float -> Float -> Int -> Int -> (Int -> Int -> (Word8, Word8, Word8)) -> Picture
imgPic x y dw dh iw ih f =
  if iw <= 0 || ih <= 0 then Blank
  else Translate (x + dw / 2) (y + dh / 2) (Scale (dw / i2f iw) (negate dh / i2f ih) (pixelImage iw ih 1 f))
-- ---- 整数の道具（Int は 64 ビットの正確な整数）
gcdN :: Int -> Int -> Int
gcdN a b = gcd a b

isqrt :: Int -> Int                           -- Math.floor(Math.sqrt(n))
isqrt n = if n <= 0 then 0 else let r = floor (sqrt (fromIntegral n :: Double)) in
  if (r + 1) * (r + 1) <= n then r + 1 else if r * r > n then r - 1 else r

divisorsOf :: Int -> [Int]                    -- 約数を小さい順に
divisorsOf n = let sm = [ k | k <- takeWhile (\k -> k * k <= n) [1 ..], n `mod` k == 0 ]
               in sort (sm ++ [ n `div` k | k <- sm, k * k /= n ])

isPrimeN :: Int -> Bool
isPrimeN n = n >= 2 && all (\k -> n `mod` k /= 0) (takeWhile (\k -> k * k <= n) [2 ..])

primesBelow :: Int -> [Int]
primesBelow n = filter isPrimeN [2 .. n - 1]

-- x² + y² = n となる整数の組 (x, y) を全部数える（符号と順番も区別）
r2Brute :: Int -> Int
r2Brute n = let m = isqrt n + 1 in length [ () | x <- [-m .. m], y <- [-m .. m], x * x + y * y == n ]

-- r2(0)…r2(N) をまとめて数える
r2Table :: Int -> U.Vector Int
r2Table nN = let m = isqrt nN in
  U.accum (+) (U.replicate (nN + 1) 0) [ (s, 1) | x <- [-m .. m], y <- [-m .. m], let s = x * x + y * y, s <= nN ]

-- ヤコビの公式：4 ×（4 で割って 1 余る約数の数 − 3 余る約数の数）
r2Jacobi :: Int -> Int
r2Jacobi n = let ds = divisorsOf n in 4 * (length (filter (\d -> d `mod` 4 == 1) ds) - length (filter (\d -> d `mod` 4 == 3) ds))

r4Jacobi :: Int -> Int                        -- 8 ×（4 で割れない約数の和）
r4Jacobi n = 8 * sum [ d | d <- divisorsOf n, d `mod` 4 /= 0 ]

vAt :: U.Vector Int -> Int -> Int             -- 配列の i 番目（なければ 0）
vAt v i = if i >= 0 && i < U.length v then U.unsafeIndex v i else 0
-- ---- 二次形式 ax² + bxy + cy²（判別式 D = b² − 4ac < 0）
type Form = (Int, Int, Int)

-- 簡約された原始的な形式を全部：−a < b ≤ a ≤ c、a = c なら b ≥ 0、gcd(a, b, c) = 1
reducedForms :: Int -> [Form]
reducedForms d
  | d >= 0 || (d `mod` 4 /= 0 && d `mod` 4 /= 1) = []
  | otherwise = [ (a, b, c) | a <- takeWhile (\a -> 3 * a * a <= negate d) [1 ..], b <- [negate a + 1 .. a]
                            , let num = b * b - d, num `mod` (4 * a) == 0
                            , let c = num `div` (4 * a), not (c < a || (a == c && b < 0)), gcd (gcd a b) c == 1 ]

-- r[n] = 形式 f が n を表す (x, y) の組の数（n = 0…N）。4a·Q = (2ax + by)² + |D|y² を使って範囲を決める
repCounts :: Form -> Int -> U.Vector Int
repCounts (a, b, c) nN =
  let dm = 4 * a * c - b * b
      ym = floorI (sqrt (i2d (4 * a * nN) / i2d dm)) + 1
  in U.accum (+) (U.replicate (nN + 1) 0)
       [ (v, 1) | y <- [negate ym .. ym], let xm = floorI ((sqrt (i2d (4 * a * nN)) + i2d (abs (b * y))) / i2d (2 * a)) + 1
                , x <- [negate xm .. xm], let v = a * x * x + b * x * y + c * y * y, v <= nN, v >= 0 ]

formStr :: Form -> String                     -- 画面用（x^2 + xy + 6y^2）
formStr (a, b, c) = (if a == 1 then "" else show a) ++ "x^2"
  ++ (if b /= 0 then (if b < 0 then " - " else " + ") ++ (if abs b == 1 then "" else show (abs b)) ++ "xy" else "")
  ++ " + " ++ (if c == 1 then "" else show c) ++ "y^2"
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
drawSelfTest env rs = say (selfTestLine rs) (envW env - 230) (envH env - 14) 14 (if all snd rs then col okc else col badc)
