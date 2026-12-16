-- ============================================
-- 13 形式的証明の 3 つの問い ─ 「機械が検証した」と聞いたとき、分けて考える 3 つの問い：
--   (1) 検査プログラム（カーネル）は証明を受理するか。どの公理からか　(2) 証明された定理の型は、問題文と同じか　(3) 問題文は、数学者が意味する命題か
-- (3) の例：「条件をみたす f すべてについて P(f)」という形の文は、条件をみたす f が 1 つもないと、P が何であっても真になる（空虚な真）。
-- 右の実験室では、f : {0, 1, 2} → {0, 1, 2}（全部で 27 個）について、条件と P を切りかえて確かめる。
-- 【古典】論理（シリーズ 69「数理論理」）。【読み】3 つの問いに分けるのは Eto の解説による。【主張】確認の報告は 2026-12-16 時点（00 を見よ）。
-- 証明の比較は Eto の解説（2026-12-13）による読み方。どちらが優れているかは述べない
-- 画面の文字は英語（gloss の文字は ASCII だけなので）
-- 操作：1〜5 条件を選ぶ　Q W E 結論 P を選ぶ　クリックでも選べる　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2, blue, orange)
import Control.Exception (evaluate)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl', sortBy)
import Data.Ord (comparing)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32, Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import Data.Ratio (numerator, denominator, (%))

type Fn = (Int, Int, Int)                     -- 関数 f = (f(0), f(1), f(2))

funcs13 :: [Fn]
funcs13 = [ (a, b, c) | a <- [0 .. 2], b <- [0 .. 2], c <- [0 .. 2] ]   -- 27 個

injective :: Fn -> Bool
injective (a, b, c) = a /= b && b /= c && a /= c

-- ★ 条件 C(f)
conds13 :: [(String, Fn -> Bool)]
conds13 =
  [ ("f one-to-one (values differ)", injective)
  , ("f constant (values equal)", \(a, b, c) -> a == b && b == c)
  , ("f(0) < f(1) < f(2)", \(a, b, c) -> a < b && b < c)
  , ("f one-to-one and f(0) = f(1)", \f@(a, b, _) -> injective f && a == b)
  , ("f(x) > x for every x", \(a, b, c) -> a > 0 && b > 1 && c > 2) ]

-- ★ 結論 P(f)
concs13 :: [(String, Fn -> Bool)]
concs13 =
  [ ("f takes all of 0, 1, 2", \(a, b, c) -> all (`elem` [a, b, c]) [0, 1, 2])
  , ("f(0) = 0", \(a, _, _) -> a == 0)
  , ("f(0) != f(0) (never true)", \(a, _, _) -> a /= a) ]

-- 3 つの問い：名前, 説明, 報告
questions13 :: [(String, String, String)]
questions13 =
  [ ("(1) Accepted? From which axioms?", "A checking program (the kernel) checks the proof line by line against the rules. A machine answers this."
    , "For the Lean proof of ERH: according to Eto himself and two other public reports, it compiles, is accepted by independent checkers (leanchecker, lean4lean, Comparator) and uses only the three standard axioms.")
  , ("(2) Is the theorem's type the stated problem?", "Is the proved theorem exactly the same form (type) as the statement written beforehand? A machine answers this too."
    , "See the report under (1). This material has not collected a report on this question alone.")
  , ("(3) Is the statement what mathematicians mean?", "Does the formal statement say the same as the textbook statement? People decide this by reading the definitions."
    , "Eto says he also checked that the formal statement matches the textbook meaning of the statement.") ]

data World = World { wCi, wPi :: !Int, wTest :: [(String, Bool)] }

world0 :: World
world0 = World 0 0 []

main :: IO ()
main = runSketch (sketch "95-13 Three questions" world0)
  { skBack  = col paperc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \_ _ w -> pure w
  , skDraw  = draw
  , skEvent = event }

-- 「C(f) をみたす f すべてについて P(f)」を総当たりで判定：(真か, 条件をみたす数, 反例の数, 空虚か)
forAllHolds :: (Fn -> Bool) -> (Fn -> Bool) -> (Bool, Int, Int, Bool)
forAllHolds cond conc =
  let inC = filter cond funcs13
      nBad = length (filter (not . conc) inC)
  in (nBad == 0, length inC, nBad, null inC)

-- 右の実験室の位置
labRect :: Env -> (Float, Float, Float)
labRect env = let rx = 30 + 560 + 20 in (rx, envW env - rx - 30, 104)

-- ボタン：(x, y, w, h, 'c' か 'p', 番号)
buttons13 :: Env -> [(Float, Float, Float, Float, Char, Int)]
buttons13 env =
  let (rx, rw, ry) = labRect env
      by = ry + 48
  in [ (rx + 16, by + 26 + i2f k * 30, rw / 2 - 28, 25, 'c', k) | k <- [0 .. length conds13 - 1] ]
     ++ [ (rx + rw / 2 + 8, by + 26 + i2f k * 30, rw / 2 - 24, 25, 'p', k) | k <- [0 .. length concs13 - 1] ]

draw :: Env -> World -> Picture
draw env w = view env
  ( [ paperBg env
    , hudTitle env "Three questions about a formal proof: what does \"machine-checked\" mean?" "1-5: choose condition C    Q W E: choose conclusion P    (or click)    S: save (SVG)"
    , tierLine env "[classical] logic   [reading] splitting into three questions follows Eto   [claimed] check reports as of 2026-12-16" ]
  ++ leftPics
  -- 右：空虚な真の実験室
  ++ [ panelBox rx ry rw (envH env - ry - 44)
     , note "Lab: is \"for every f satisfying C, P(f)\" true?" (rx + 16) (ry + 28) ink 16
     , note "condition C" (rx + 16) (by + 16) dimc 14
     , note "conclusion P" (rx + rw / 2 + 8) (by + 16) dimc 14 ]
  ++ [ btn bx bty bw bh (if kind == 'c' then show (k + 1) ++ "  " ++ fst (at' conds13 k ("", const False)) else [at' "QWE" k ' '] ++ "  " ++ fst (at' concs13 k ("", const False)))
           (if kind == 'c' then k == wCi w else k == wPi w)
     | (bx, bty, bw, bh, kind, k) <- buttons13 env ]
  ++ [ note "27 functions f (bars = f(0), f(1), f(2)). Framed = in C. OK / x = P holds / fails" (rx + 16) gy dimc 14 ]
  ++ concat [ fnPic i f | (i, f) <- zip [0 :: Int ..] funcs13 ]
  ++ [ note ("f satisfying C: " ++ show nC ++ "    of these, P fails for: " ++ show nBad) (rx + 16) vy ink 15
     , note ("The statement is " ++ (if truth then "TRUE" else "FALSE") ++ (if vac then " (vacuously true)" else "")) (rx + 16) (vy + 32) (if vac then badc else if truth then okc else madder) 22
     , paraP (if vac then "No f satisfies the condition, so there is nothing to check. Whatever P is (even a P that never holds), the statement is true. When reading a theorem of the form \"for all ...\", check separately that something really satisfies the condition."
              else if truth then show nC ++ " functions satisfy the condition, and P holds for all of them. A true statement with content."
              else "Among the f satisfying the condition, " ++ show nBad ++ " do not satisfy P (counterexamples).") (rx + 16) (vy + 58) (rw - 32) ink 14 18
     , drawSelfTest env (wTest w) ] )
  where
    (rx, rw, ry) = labRect env
    by = ry + 48
    cond = snd (at' conds13 (wCi w) ("", const False))
    conc = snd (at' concs13 (wPi w) ("", const False))
    (truth, nC, nBad, vac) = forAllHolds cond conc
    gy = by + 26 + 5 * 30 + 26
    cw = (rw - 32) / 9
    chh = 56
    vy = gy + 12 + 3 * (chh + 6) + 26
    lx = 30
    lw = 560
    leftPics =
      let go y [] = ([], y)
          go y ((k, (q, d, r)) : rest) =
            let (p1, yy) = para d (lx + 14) (y + 48) (lw - 28) ink 14 17
                (p2, y2) = para ("Report: " ++ r) (lx + 14) (yy + 4) (lw - 28) dimc 14 17
                h0 = y2 - y
            in ([panelBoxC lx y lw h0 (if k == 2 then Just ink else Nothing), note q (lx + 14) (y + 26) ink 16, p1, p2] ++ fst (go (y + h0 + 8) rest), snd (go (y + h0 + 8) rest))
          (qPics, yEnd) = go 104 (zip [0 :: Int ..] questions13)
      in qPics
         ++ [ panelBox lx yEnd lw (envH env - yEnd - 44)
            , note "Still open" (lx + 14) (yEnd + 26) ink 16
            , paraP "Eto says he has not checked \"that the Lean proof follows the argument of the paper step by step\". The general framework of arithmetic tensor geometry is outside the Lean check (the repository's own description). No manuscript has been peer reviewed." (lx + 14) (yEnd + 50) (lw - 28) dimc 14 17 ]
    btn x y bw bh s on = Pictures
      [ Color (if on then makeColorI 255 255 255 255 else col panelc) (rectTL x y bw bh)
      , Color (col (if on then ink else linec)) (frameTL (if on then 2 else 1) x y bw bh)
      , sayLM s (x + 10) (y + 12.5) 14 (col (if on then ink else dimc)) ]
    fnPic i f@(a, b, c) =
      let x = rx + 16 + i2f (i `mod` 9) * cw
          yy = gy + 12 + i2f (i `div` 9) * (chh + 6)
          inC = cond f
          okP = conc f
          barC = if inC then (if okP then cobalt else madder) else linec
      in [ Color (if inC then makeColorI 255 255 255 255 else col panelc) (rectTL (x + 2) yy (cw - 6) chh)
         , Color (col (if inC then ink else linec)) (frameTL (if inC then 2 else 1) (x + 2) yy (cw - 6) chh) ]
         ++ [ Color (col barC) (rectTL (x + 10 + i2f j * 13) (yy + chh - 8 - bh) 10 bh) | (j, v) <- zip [0 :: Int ..] [a, b, c], let bh = 8 + i2f v * 14 ]
         ++ [ note (if okP then "OK" else "x") (x + cw - 32) (yy + 18) (if okP then cobalt else madder) 15 | inC ]

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (MouseButton LeftButton) Down _ pos ->
    let m = toP5 env pos
        pick w0 (bx, by, bw, bh, kind, k) = if hitBox m bx by bw bh then (if kind == 'c' then w0 { wCi = k } else w0 { wPi = k }) else w0
    in pure (foldl' pick w (buttons13 env))
  EventKey (Char c) Down _ _
    | c >= '1' && c <= '5' -> pure w { wCi = fromEnum c - fromEnum '1' }
    | c == 'q' || c == 'Q' -> pure w { wPi = 0 }
    | c == 'w' || c == 'W' -> pure w { wPi = 1 }
    | c == 'e' || c == 'E' -> pure w { wPi = 2 }
    | c == 's' || c == 'S' -> saveSvg "three_questions" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 条件 1（1 対 1）で、結論を Q、W、E と切りかえよう。真になるのはどれ？ 反例は何個？
-- 2. 条件 4 か 5 を選ぼう。結論 E（決して成り立たない）でも「真」になるのはなぜ？
-- 3. 「条件をみたす関数すべてについて、ゼロ点は線の上にある」という形の定理があったら、まず何を確かめたい？
-- 4. 3 つの問いのうち、機械だけでは答えられないのはどれ？ それはなぜ？（証明と型の関係はシリーズ 69 の 09）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let counts = [ length (filter c funcs13) | (_, c) <- conds13 ]
      okV = and [ t && v | ci <- [3, 4], (_, p) <- concs13, let (t, _, _, v) = forAllHolds (snd (at' conds13 ci ("", const False))) p ]
      rs = [ (t == direct && not v, t) | ci <- [0, 1, 2], (_, p) <- concs13
           , let c = snd (at' conds13 ci ("", const False)), let (t, _, _, v) = forAllHolds c p, let direct = all p (filter c funcs13) ]
      okN = all fst rs
      nTrue = length (filter snd rs)
      nFalse = length rs - nTrue
      never = snd (at' concs13 2 ("", const True))
      c0 = snd (at' conds13 0 ("", const False))
      p0 = snd (at' concs13 0 ("", const False))
      rep = map (\ch -> if ch >= 'A' && ch <= 'Z' then toEnum (fromEnum ch + 32) else ch) (concatMap (\(_, _, r) -> r) questions13)
      has sub str = any (\t -> take (length sub) t == sub) (tailsS str)
  in [ ("関数は 27 個。条件をみたす個数は 6, 3, 1, 0, 0", length funcs13 == 27 && counts == [6, 3, 1, 0, 0])
     , ("条件をみたす f がないとき、どの結論でも（決して成り立たない P でも）文は真（空虚な真、6 通り）", okV)
     , ("条件をみたす f があるとき、文の真偽は 1 つずつ確かめた結果と一致（真 " ++ show nTrue ++ "、偽 " ++ show nFalse ++ "）", okN && nTrue == 3 && nFalse == 6)
     , ("決して成り立たない P は、27 個のどの f でも成り立たない", all (not . never) funcs13)
     , ("1 対 1 の 6 個は、値に 0, 1, 2 が全部出る（{0, 1, 2} では 1 対 1 ⇔ 全部出る）", all (\f -> c0 f == p0 f) funcs13)
     , ("3 つの問いがあり、報告の文に「証明された」と言い切る文がない", length questions13 == 3 && not (any (`has` rep) ["was proved", "were proved", "has been proved", "is proved", "shown to be correct"]))
     , ("はじめの状態はそのまま", wCi world0 == 0 && wPi world0 == 0) ]
  where
    tailsS s = case s of
      [] -> [[]]
      (_ : t) -> s : tailsS t

-- ==================================================
-- ここから下は「読みくらべの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）か、正確な Integer・Rational。描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（二色刷り：あたたかい灰色の紙、黒に近い文字、コバルト = テンソルの証明の側、茜色 = テータの塔の証明の側）
type RGB = (Float, Float, Float)

paperc, ink, cobalt, madder, dimc, panelc, linec, okc, badc :: RGB
paperc = (233, 230, 224)                      -- 背景（紙）
ink = (30, 30, 34)                            -- 文字
cobalt = (0, 71, 171)                         -- テンソルの証明（OpenAI、12 月 11–12 日公開）の色
madder = (176, 40, 52)                        -- テータの塔の証明（Alpöge–Claude、11 月 20 日）の色
dimc = (108, 105, 100)
panelc = (246, 244, 239)
linec = (196, 192, 184)
okc = (36, 118, 80)
badc = (190, 96, 0)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- 0〜255 の小数を画素の 1 バイトに（p5.js の pixels と同じく、丸めてはさむ）
w8 :: Double -> Word8
w8 v = if isNaN v then 0 else fromIntegral (max 0 (min 255 (round v :: Int)))

-- 紙の背景（p5.js 版の paperBg）
paperBg :: Env -> Picture
paperBg env = Color (col paperc) (rectTL 0 0 (envW env) (envH env))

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


-- a 以上 b 以下の整数（p5.js 版の rndIntIn）
rndIntIn :: Int -> Int -> R Int
rndIntIn a b = fmap (a +) (rndInt (b - a + 1))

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
-- arr の i 番目を x = xOf i に。長いときは間引いて 800 点まで
drawCurveX :: G -> [Double] -> Color -> Float -> (Int -> Double) -> Picture
drawCurveX g arr c sw xOf =
  let n = length arr
      stride = max 1 ((n + 799) `div` 800)
      pts = [ (gX g (xOf i), gY g v) | (i, v) <- zip [0 ..] arr, i `mod` stride == 0, isFin v ]
  in Color c (polyline sw pts)
drawCurve :: G -> [Double] -> RGB -> Float -> Picture
drawCurve g arr c sw = drawCurveX g arr (col c) sw i2d
drawCurveXs :: G -> [Double] -> [Double] -> RGB -> Float -> Picture
drawCurveXs g arr xs c sw = let xv = U.fromList xs in drawCurveX g arr (col c) sw (\i -> outAt xv i)
-- 凡例：items = [(色, 名前, 点線か)]
legend :: Float -> Float -> [(RGB, String, Bool)] -> Picture
legend x y items = Pictures
  [ Pictures [ Color (col c) (if dsh then dashLine 3 x yy (x + 18) yy 4 3 else lineW 3 (x, yy) (x + 18, yy)), sayLM s (x + 26) yy 14 (col ink) ]
  | (k, (c, s, dsh)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]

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
          'κ' -> "kappa"; 'ϱ' -> "rho"; 'ρ' -> "rho"; 'ℓ' -> "l"; 'Π' -> "prod "; '∏' -> "prod "; '【' -> "["; '】' -> "]"
          'ö' -> "o"; 'é' -> "e"; '⌊' -> "floor("; '⌋' -> ")"; '⁴' -> "^4"; '₂' -> "2"; '“' -> "\""; '”' -> "\""; '’' -> "'"; '–' -> "-"; '—' -> "-"; '　' -> "  "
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

-- 確かさの段のラベル（[classical] [claimed] [reading]）を 1 行で
tierLine :: Env -> String -> Picture
tierLine env s = tierLineAt env s 30 84

tierLineAt :: Env -> String -> Float -> Float -> Picture
tierLineAt env s x y = Pictures [ say ln x (y + 18 * i2f i) 14 (col ink) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - x - 30) 14 s) ]

-- 枠つきのパネル（色を渡すと太い色の枠）
panelBoxC :: Float -> Float -> Float -> Float -> Maybe RGB -> Picture
panelBoxC x y w h mc = case mc of
  Nothing -> panelBox x y w h
  Just c -> Pictures [Color (col panelc) (rectTL x y w h), Color (col c) (frameTL 2 x y w h)]

-- 折り返した段落を描く（左揃え・BASELINE、行の間隔 lead）。次の行の y も返す
para :: String -> Float -> Float -> Float -> RGB -> Float -> Float -> (Picture, Float)
para s x y w c sz lead =
  let ls = wrapText w (max 14 sz) s
  in (Pictures [ say ln x (y + i2f i * lead) (max 14 sz) (col c) | (i, ln) <- zip [0 :: Int ..] ls ], y + i2f (length ls) * lead)

paraP :: String -> Float -> Float -> Float -> RGB -> Float -> Float -> Picture
paraP s x y w c sz lead = fst (para s x y w c sz lead)

-- 中央揃えの note
noteC :: String -> Float -> Float -> RGB -> Float -> Picture
noteC s x y c sz = sayC s x y (max 14 sz) (col c)

-- 点 (mx, my) が長方形の中か
hitBox :: (Float, Float) -> Float -> Float -> Float -> Float -> Bool
hitBox (mx, my) x y w h = mx >= x && mx <= x + w && my >= y && my <= y + h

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
