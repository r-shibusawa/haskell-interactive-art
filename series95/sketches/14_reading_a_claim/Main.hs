-- ============================================
-- 14 主張を読む練習 ─ 短い文を 1 つずつ読み、【古典】（教科書にある確かな数学）、【主張】（2026 年のプレプリントや告知の主張）、
-- 【読み】（一人の読み手による解釈）のどれにあたるかを自分で選んでから、答えと「何が確認済みで、何がまだか」を見る。全部で 10 問。
-- 文は、この教材の「確かめた事実の一覧」（2026-12-16 時点）から作った。状況はその後変わっているかもしれない。
-- 証明の比較は Eto の解説（2026-12-13）による読み方。どちらが優れているかは述べない
-- 画面の文字は英語（gloss の文字は ASCII だけなので）。段の札は [classical] [claimed] [reading]
-- 操作：1 古典　2 主張　3 読み（クリックでも選べる）　→ またはスペース 次の問題　N 順番を変えてはじめから　S 画面を保存（SVG）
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

tiers14 :: [String]
tiers14 = ["[classical]", "[claimed]", "[reading]"]

-- 問題：id、出どころ（事実の一覧のどの部分か）、正解の段、文、理由、確認済みのこと、まだのこと
data Item = Item { iId, iSrc :: String, iTier :: Int, iText, iWhy, iDone, iOpen :: String }

-- ★ 問題（p5.js 版の日本語を英語にしたもの）
items14 :: [Item]
items14 =
  [ Item "cauchy" "classical" 0 "The perimeter of a convex figure equals pi times its mean width."
      "Cauchy's formula (1841). Classical, in textbooks."
      "The proof is in textbooks. Series 90 / 03 also checks it numerically." "Nothing in particular."
  , Item "omega" "status" 1 "The exponent omega of matrix multiplication is 9/4."
      "The title of one manuscript released on 24 Nov 2026. A claim of a preprint."
      "This material has not collected reports of checks. The upper bound widely accepted before was omega < 2.3714 (2024)." "Not peer reviewed."
  , Item "chebyshev" "eto" 2 "The two proofs realise the same old principle (bound a sum over primes by the size of an integer known to be divisible) with different tools."
      "The principle itself (Chebyshev, 1852) is classical. But \"the two proofs work this way\" is a reading from Eto's exposition."
      "A small example of the principle can be checked in series 91 / 02." "One reader's reading. Other readings are possible."
  , Item "erh" "status" 1 "For the Dedekind zeta function of every number field, the zeros in the strip 0 < Re s < 1 lie on the line Re s = 1/2."
      "The extended Riemann hypothesis. A claim of the OpenAI manuscripts released on 11-12 Dec 2026."
      "According to Eto himself and two other public reports, the Lean proof compiles, is accepted by independent checkers and uses only the three standard axioms. Eto says he also checked that the formal statement matches the textbook meaning."
      "Not peer reviewed. Eto says he has not checked that the Lean proof follows the paper's argument step by step. Expert assessment is not settled."
  , Item "legendre" "classical" 0 "The number of times a prime p divides a! is floor(a/p) + floor(a/p^2) + floor(a/p^3) + ..."
      "Legendre's formula. Classical, in textbooks."
      "The self-test of 02 agrees with direct counting for a <= 500, p <= 13." "Nothing in particular."
  , Item "nov20" "timeline" 1 "The Riemann hypothesis and GRH for Dirichlet L-functions have a formal proof in Lean."
      "Released on 20 Nov 2026 by Levent Alpöge as a proof found using Claude (according to Eto's exposition). A claim of a released proof."
      "This material has not collected reports of who checked what." "Not peer reviewed. Expert assessment is not settled."
  , Item "inversion" "eto" 2 "Both proofs squeeze one quantity from above and below, but the deep number theory sits on opposite sides."
      "A reading from Eto's exposition (the figure in 12)."
      "Small examples of each part can be run in the sketches of this block." "One reader's reading. The sketches cannot check whether the parts really work this way inside the proofs."
  , Item "strassen" "classical" 0 "A product of two 2 x 2 matrices can be computed with 7 multiplications."
      "Strassen (1969). Classical, in textbooks."
      "Series 89 / 07 checks it with seeded integer matrices." "Nothing in particular."
  , Item "howe" "classical" 0 "The Howe duality conjecture is proved in full generality."
      "Waldspurger (1990, p != 2), Gan and Takeda (2016, general). This material counts it as classical."
      "The smallest example can be checked in series 94 / 09." "Nothing in particular."
  , Item "quadratic" "eto" 2 "The cost of the theta tower and the cost of the tensor signals both have the form \"m squared\"."
      "A reading from Eto's exposition (the figure in 11)."
      "The numbers for the curve case (Bombieri) can be checked in 09 and 11." "Eto's exposition says it is not known whether the two are one and the same constraint." ]

data World = World
  { wSeed :: !Int, wOrder :: [Int], wPos :: !Int, wPicked :: !Int, wScore :: !Int, wAnswered :: !Int
  , wTest :: [(String, Bool)] }

-- はじめの状態（自己テストのあとで startQuiz14 する。p5.js 版と同じ順）
world0 :: World
world0 = World 1 [] 0 (-1) 0 0 []

main :: IO ()
main = runSketch (sketch "95-14 Reading a claim" (startQuiz14 1 world0))
  { skBack  = col paperc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure (startQuiz14 1 world0) { wTest = selfTest }
  , skStep  = \_ _ w -> pure w
  , skDraw  = draw
  , skEvent = event }

-- 種で決まる順番（フィッシャー–イェーツ。p5.js 版と同じ乱数を同じ順に引く）
shuffled14 :: Int -> [Int]
shuffled14 seed = withSeed (1400 + seed) (foldlR step [0 .. length items14 - 1] [length items14 - 1, length items14 - 2 .. 1])
  where
    step a i = do
      j <- rndInt (i + 1)
      let ai = at' a i 0
          aj = at' a j 0
      pure (setAt j ai (setAt i aj a))

-- 順番の指紋（FNV-1a、32 ビット）
orderHash14 :: [Int] -> Word32
orderHash14 ord = foldl' (\h ch -> (h `xor` fromIntegral (fromEnum ch)) * 16777619) 0x811c9dc5
                    (concat [ iId (at' items14 i (headOr undefinedItem items14)) ++ "|" | i <- ord ])

undefinedItem :: Item
undefinedItem = Item "" "" 0 "" "" "" ""

hexS :: Word32 -> String
hexS v = if v < 16 then [dig v] else hexS (v `div` 16) ++ [dig (v `mod` 16)]
  where dig d = "0123456789abcdef" !! fromIntegral d

startQuiz14 :: Int -> World -> World
startQuiz14 seed w = w { wSeed = seed, wOrder = shuffled14 seed, wPos = 0, wPicked = -1, wScore = 0, wAnswered = 0 }

curItem :: World -> Maybe Item
curItem w = if wPos w < length (wOrder w) then Just (at' items14 (at' (wOrder w) (wPos w) 0) undefinedItem) else Nothing

pick14 :: Int -> World -> World
pick14 t w = case curItem w of
  Just it | wPicked w < 0 -> w { wPicked = t, wAnswered = wAnswered w + 1, wScore = wScore w + (if t == iTier it then 1 else 0) }
  _ -> w

next14 :: World -> World
next14 w = if wPos w >= length (wOrder w) || wPicked w < 0 then w else w { wPos = wPos w + 1, wPicked = -1 }

btnRects :: Env -> [(Float, Float, Float, Float, Int)]
btnRects env = let bx = 60
                   bw = envW env - 120
                   w3 = (bw - 40) / 3
               in [ (bx + i2f t * (w3 + 20), 290, w3, 64, t) | t <- [0 .. 2] ]

draw :: Env -> World -> Picture
draw env w = view env
  ( [ paperBg env
    , hudTitle env "Reading a claim: [classical], [claimed] or [reading]?" "1 classical  2 claimed  3 reading (or click)    -> or Space: next    N: new order, restart    S: save (SVG)"
    , tierLine env "Statements made from the list of verified facts as of 2026-12-16. The situation may have changed."
    , note ("correct " ++ show (wScore w) ++ " / " ++ show (wAnswered w) ++ "    order seed " ++ show (wSeed w)) (envW env - 330) 108 dimc 14 ]
  ++ body
  ++ [ drawSelfTest env (wTest w) ] )
  where
    bx = 60
    bw = envW env - 120
    body = case curItem w of
      Nothing ->
        [ panelBox bx 130 bw 300
        , note ("All 10 done: correct " ++ show (wScore w) ++ " / 10") (bx + 30) 190 ink 28
        , paraP "The three tiers sort statements by where their certainty comes from, not by whether they are true. [claimed] or [reading] does not mean wrong, and even [classical] is worth checking yourself. Press N for a new order." (bx + 30) 240 (bw - 60) ink 16 26 ]
      Just it ->
        [ note ("Question " ++ show (wPos w + 1) ++ " / 10") bx 124 dimc 15
        , panelBoxC bx 136 bw 130 (Just ink)
        , paraP (iText it) (bx + 26) 182 (bw - 52) ink 21 32 ]
        ++ concat [ let isAns = wPicked w >= 0 && t == iTier it
                        isPick = wPicked w == t
                        fillC = if isAns then makeColorI 226 240 232 255 else col panelc
                    in [ Color fillC (rectTL x y w3 h3)
                       , Color (col (if isAns then okc else if isPick then badc else ink)) (frameTL (if isAns || isPick then 3 else 1.5) x y w3 h3)
                       , sayM (show (t + 1) ++ "  " ++ at' tiers14 t "") (x + w3 / 2) (y + 24) 22 (col ink)
                       , sayM (at' ["Established textbook math", "Claimed in a 2026 preprint or notice", "One reader's interpretation"] t "") (x + w3 / 2) (y + 48) 14 (col dimc) ]
                  | (x, y, w3, h3, t) <- btnRects env ]
        ++ (if wPicked w < 0 then [ note "Which one do you think? Choose to see the answer and the explanation" bx 396 dimc 15 ]
            else
              let right = wPicked w == iTier it
                  (whyPic, y) = para (iWhy it) bx (396 + 34) bw ink 15 22
                  hw = (bw - 20) / 2
                  hh = envH env - y - 70
              in [ note ((if right then "Correct.  " else "Not quite.  ") ++ "The answer is " ++ at' tiers14 (iTier it) "") bx 396 (if right then okc else badc) 20
                 , whyPic
                 , panelBox bx (y + 6) hw hh, note "Checked (as reported)" (bx + 16) (y + 32) ink 15, paraP (iDone it) (bx + 16) (y + 58) (hw - 32) ink 14 20
                 , panelBox (bx + hw + 20) (y + 6) hw hh, note "Still open" (bx + hw + 36) (y + 32) ink 15, paraP (iOpen it) (bx + hw + 36) (y + 58) (hw - 32) ink 14 20
                 , note "-> or Space: next" bx (envH env - 14) dimc 14 ])

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (MouseButton LeftButton) Down _ pos ->
    let m = toP5 env pos
    in pure (foldl' (\w0 (x, y, bw, bh, t) -> if hitBox m x y bw bh then pick14 t w0 else w0) w (btnRects env))
  EventKey (Char c) Down _ _
    | c >= '1' && c <= '3' -> pure (pick14 (fromEnum c - fromEnum '1') w)
    | c == 'n' || c == 'N' -> pure (startQuiz14 (wSeed w + 1) w)
    | c == 's' || c == 'S' -> saveSvg "reading_a_claim" env (draw env w) >> pure w
  EventKey (SpecialKey KeyRight) Down _ _ -> pure (next14 w)
  EventKey (SpecialKey KeySpace) Down _ _ -> pure (next14 w)
  EventKey (SpecialKey KeyEnter) Down _ _ -> pure (next14 w)
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 10 問を解こう。まちがえた問題は、「理由」と「まだのこと」を声に出して読もう
-- 2. 【主張】の 3 問をくらべよう。「確認済みのこと」の量はどうちがう？ それは主張の正しさを決める？
-- 3. 【読み】の文は、どこまでが古典で、どこからが読み手の解釈？ 1 問えらんで線を引いてみよう
-- 4. 最近ニュースで見た「〜が証明された」「〜を AI が解いた」という文を 1 つ思い出し、この 3 つの段で分けてみよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let ids = map iId items14
      cnt = [ length (filter ((== t) . iTier) items14) | t <- [0, 1, 2] ]
      o1 = shuffled14 1
      o1b = shuffled14 1
      diff = length [ () | s <- [2 .. 6], orderHash14 (shuffled14 s) /= orderHash14 o1 ]
      sortI = foldr ins []
      ins x [] = [x]
      ins x (y : ys) = if x <= y then x : y : ys else y : ins x ys
      claims = filter ((== 1) . iTier) items14
      lower = map (\ch -> if ch >= 'A' && ch <= 'Z' then toEnum (fromEnum ch + 32) else ch)
      has sub str = any (\t -> take (length sub) t == sub) (tailsS str)
      w0 = startQuiz14 1 world0
  in [ ("問題は 10 問で、名前は重ならない", length items14 == 10 && length (foldr (\x acc -> if x `elem` acc then acc else x : acc) [] ids) == 10)
     , ("どの問題も正解の段はちょうど 1 つ（古典 " ++ show (at' cnt 0 0) ++ "、主張 " ++ show (at' cnt 1 0) ++ "、読み " ++ show (at' cnt 2 0) ++ "）", all (\it -> length (filter (== iTier it) [0, 1, 2]) == 1) items14 && cnt == [4, 3, 3])
     , ("どの問題にも出どころ（事実の一覧のどの部分か）がある：古典 → classical、読み → eto、主張 → timeline か status", all (\it -> (iTier it == 0 && iSrc it == "classical") || (iTier it == 2 && iSrc it == "eto") || (iTier it == 1 && iSrc it `elem` ["timeline", "status"])) items14)
     , ("どの問題にも、理由・確認済みのこと・まだのことが書いてある", all (\it -> length (iWhy it) > 5 && length (iDone it) > 3 && length (iOpen it) > 3) items14)
     , ("順番は種で決まる：同じ種なら同じ指紋（" ++ hexS (orderHash14 o1) ++ "）、ちがう種 5 つのうち " ++ show diff ++ " つでちがう順番", orderHash14 o1 == orderHash14 o1b && diff >= 4)
     , ("どの種でも、10 問が 1 回ずつ出る（種 1〜20）", all (\s -> sortI (shuffled14 s) == [0 .. 9]) [1 .. 20])
     , ("【主張】の 3 問は「査読を経ていない」と書いてあり、言い切りの言葉を使っていない", length claims == 3 && all (\it -> has "not peer reviewed" (lower (iOpen it)) && not (any (`has` lower (iWhy it ++ iDone it)) ["was proved", "were proved", "has been proved", "is proved"])) claims)
     , ("自己テストのあと、乱数の順番は使っていない（はじめの状態）", wPos w0 == 0 && wPicked w0 == -1 && wScore w0 == 0) ]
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
