-- ============================================
-- 12 どこが難しいか ─ 2 つの証明は、どちらも 1 つの量を「上から」と「下から」ではさむ。ただし、深い数論がある側が逆になっている、という読み方。
--   テータの塔の証明：下から（消えない側）に、厳密な周期の公式とコホモロジーによる分母の管理がある
--   テンソルの証明：上からの側に、明示公式・ドゥワークの級数・積公式がある。下からの側は幾何（数える素数を使わない）
-- 部品をクリックすると、このブロック（シリーズ 89〜95）のどのスケッチでその部品の小さな例を動かせるかが出る。
-- 【読み】この図は Eto の解説（2026-12-13）の読み方を、この教材の図にしたもの。【主張】部品が証明の中で実際に働くかどうかは、スケッチでは確かめられない。
-- 証明の比較は Eto の解説（2026-12-13）による読み方。どちらが優れているかは述べない
-- 画面の文字は英語（gloss の文字は ASCII だけなので）
-- 操作：クリック 部品を選ぶ　← → 前後の部品　S 画面を保存（SVG）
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

-- 部品：列（0 = テータの塔、1 = テンソル）, 側（0 = 上から、1 = はさまれる量、2 = 下から）, 名前, 説明, 対応するスケッチ（シリーズ, 番号, 題）
data Part = Part { pCol :: Int, pSide :: Int, pName :: String, pText :: String, pRefs :: [(Int, Int, String)] }

-- ★ 部品（p5.js 版の日本語を英語にしたもの）
parts12 :: [Part]
parts12 =
  [ Part 0 0 "Divisibility: derivatives divisible by p" "The a-th derivative of a theta function is divisible by p to the power gamma_p a (up to a remainder). gamma_p = p/(p^2-1) is the slope of the odd terms of Legendre's formula."
      [(95, 2, "How often does p divide a factorial"), (95, 3, "Denominators of logarithms"), (95, 5, "Three rates of divisibility")]
  , Part 0 0 "CM curve and inert primes" "An elliptic curve with complex multiplication is used. At primes that stay prime in the imaginary quadratic field, the formal group has height 2."
      [(95, 4, "Complex multiplication and inert primes"), (94, 12, "Point counts of elliptic curves and theta"), (91, 14, "Widening numbers: Gaussian integers")]
  , Part 0 0 "Repeat m times with a theta-lift tower" "A tower of m theta lifts on unitary groups repeats the same divisibility m times (amplification)."
      [(94, 14, "The tower of lifts"), (94, 15, "The smallest unitary pair"), (95, 1, "Three needs")]
  , Part 0 1 "Gram determinant of lifted forms" "A quantity bounded from above by divisibility and amplification, and from below by not vanishing."
      [(95, 6, "Gram determinant")]
  , Part 0 2 "A formula that matches the size exactly" "Kronecker's limit formula matches the size of the object down to the last constant (an exact period formula)."
      [(95, 8, "Kronecker's limit formula")]
  , Part 0 2 "Projection denominators via cohomology" "Projecting integer vectors to the space of lifts creates denominators. They are controlled by Galois cohomology (managing the cost)."
      [(95, 7, "Projection creates denominators")]
  , Part 1 0 "Zeros off the line: primes in excess" "Riemann's explicit formula: if a zero had real part larger than 1/2, a weighted sum of primes in some window would be in excess."
      [(92, 0, "The prime staircase and the waves of zeros"), (92, 1, "If a zero left the line"), (92, 2, "Weighted sum of primes in a window")]
  , Part 1 0 "Divisibility from Dwork's series" "Divisibility of the coefficients of Dwork's series gives the rate d_p = (p-1)/p^2. Complex multiplication is not used."
      [(92, 7, "Dwork's series"), (95, 5, "Three rates of divisibility")]
  , Part 1 0 "The product formula for tensors" "The total saving over all primes is compared with one size. It extends the product formula for numbers to tensors."
      [(91, 1, "The product formula"), (91, 8, "The tensor ledger")]
  , Part 1 1 "Excess per output" "A quantity bounded from above by number theory (small if a zero is off the line) and from below by geometry (large)."
      [(92, 15, "Squeezing from both sides")]
  , Part 1 2 "Placed tensors and mean width" "The price of a tensor whose legs are placed in the plane is given by the mean width of the convex hull. The lower bound is built from this geometry."
      [(90, 2, "The price of a shared label"), (90, 3, "Mean width as a viewpoint"), (90, 6, "The price of a copy")]
  , Part 1 2 "Mirrors and a clock cut by directions" "A copy behind a mirror and a clock that ticks by the direction of momentum assemble the information without losing any."
      [(92, 12, "The copy behind the mirror"), (92, 13, "A clock cut by directions")]
  , Part 1 2 "Digits for an auxiliary prime q" "A prime q, different from the counted prime p, is fixed and things are assembled in base-q digits. Neither the counted primes nor residues mod primes are used."
      [(92, 9, "Digits and two primes"), (89, 13, "Does adding a label raise the rank")] ]

deep12 :: [Int]
deep12 = [2, 0]                               -- 深い数論がある側：テータの塔 = 下から（2）、テンソル = 上から（0）

colName12 :: [String]
colName12 = ["Theta-tower proof (Alpöge–Claude, Nov 20)", "Tensor proof (OpenAI, released Dec 11–12)"]

data World = World { wSel :: !Int, wTest :: [(String, Bool)] }

world0 :: World
world0 = World 0 []

main :: IO ()
main = runSketch (sketch "95-12 Where the depth sits" world0)
  { skBack  = col paperc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \_ _ w -> pure w
  , skDraw  = draw
  , skEvent = event }

-- 部品の箱の位置を決める
data Lay = Lay { lColW, lYUp, lYMid, lYLow, lRowH, lGap :: Float, lOut :: [(Float, Float, Float, Float)] }

layout12 :: Float -> Lay
layout12 wd =
  let colW = (wd - 60 - 340 - 40) / 2
      top = 150
      rowH = 46
      gap = 8
      yUp = top + 30
      yMid = yUp + 3 * (rowH + gap) + 34
      yLow = yMid + rowH + 64
      boxOf k p =
        let c = pCol p
            j = pSide p
            x = 30 + i2f c * (colW + 20)
            cnt = length [ () | q <- take k parts12, pCol q == c, pSide q == j ]
            y = (if j == 0 then yUp else if j == 1 then yMid else yLow) + i2f cnt * (rowH + gap)
        in (x + 14, y, colW - 28, rowH)
  in Lay colW yUp yMid yLow rowH gap (zipWith boxOf [0 ..] parts12)

partCol :: Part -> RGB
partCol p = if pCol p == 0 then madder else cobalt

refStr :: (Int, Int, String) -> String
refStr (s, n, t) = "Series " ++ show s ++ " / " ++ (if n < 10 then "0" else "") ++ show n ++ " \"" ++ t ++ "\""

draw :: Env -> World -> Picture
draw env w = view env
  ( [ paperBg env
    , hudTitle env "Where the depth sits: one quantity squeezed from above and below" "Click: select a part    <- ->: previous / next part    S: save (SVG)"
    , tierLine env "[reading] Our drawing of Eto's reading. * = side with the deep number theory. No ranking of the proofs." ]
  ++ concatMap column [0, 1]
  ++ concat [ let (bx, by, bw, bh) = at' (lOut lay) k (0, 0, 0, 0)
                  c = partCol p
                  on = k == wSel w
                  mid = pSide p == 1
              in [ Color (if on then makeColorI 255 255 255 255 else if mid then makeColorI 238 235 228 255 else col panelc) (rectTL bx by bw bh)
                 , Color (col c) (frameTL (if on then 3 else 1) bx by bw bh)
                 , sayLM (pName p) (bx + 12) (by + bh / 2) (if mid then 15 else 14) (col (if on then c else ink)) ]
            | (k, p) <- zip [0 ..] parts12 ]
  -- 右：選んだ部品
  ++ [ panelBoxC rx ry 340 (envH env - ry - 44) (Just pc)
     , note (if pCol p0 == 0 then "Theta-tower proof" else "Tensor proof") (rx + 16) (ry + 28) pc 14
     , note (at' ["Bounded from above", "The squeezed quantity", "Bounded from below"] (pSide p0) "") (rx + 16) (ry + 50) dimc 14
     , namePic, textPic
     , note "Sketches with small examples" (rx + 16) (y1 + 24) dimc 14 ]
  ++ refPics
  ++ [ paraP "[reading] Which part sits on which side follows Eto's exposition. The sketch examples are classical computations, not the proofs themselves." (rx + 16) (max (yR + 16) (envH env - 150)) 308 dimc 14 18
     , drawSelfTest env (wTest w) ] )
  where
    wd = envW env
    lay = layout12 wd
    p0 = at' parts12 (wSel w) (headOr (Part 0 0 "" "" []) parts12)
    pc = partCol p0
    rx = wd - 370
    ry = 110
    (namePic, y0) = para (pName p0) (rx + 16) (ry + 84) 308 ink 17 24
    (textPic, y1) = para (pText p0) (rx + 16) (y0 + 10) 308 ink 14 20
    goRefs _ [] = ([], y1 + 50)
    goRefs yy (r : rs) = let (pic, y2) = para (refStr r) (rx + 16) yy 308 pc 14 19
                             (pics, yEnd) = goRefs (y2 + 4) rs
                         in (pic : pics, yEnd)
    (refPics, yR) = let (ps, ye) = goRefs (y1 + 50) (pRefs p0) in (ps, ye)
    column c =
      let x = 30 + i2f c * (lColW lay + 20)
          cc = if c == 0 then madder else cobalt
          mx = x + lColW lay / 2
          frameFor j =
            let y0' = (if j == 0 then lYUp lay else lYLow lay) - 26
                hh = 3 * (lRowH lay + lGap lay) + 30
                deep = at' deep12 c (-1) == j
                s = "* deep side"
            in [ Color (col panelc) (rectTL x y0' (lColW lay) hh)
               , Color (col (if deep then cc else linec)) (frameTL (if deep then 2.5 else 1) x y0' (lColW lay) hh)
               , note (if j == 0 then "From above" else "From below (non-vanishing)") (x + 14) (y0' + 18) dimc 14 ]
               ++ [ note s (x + lColW lay - textW s 14 - 14) (y0' + 18) cc 14 | deep ]
      in [ note (at' colName12 c "") x 126 cc 15 ]
         ++ concatMap frameFor [0, 2]
         ++ [ Color (col ink) (Pictures
                [ arrowLine 2 (mx - 110) (lYMid lay - 30) (mx - 110) (lYMid lay - 4) 9, arrowLine 2 (mx + 110) (lYMid lay - 30) (mx + 110) (lYMid lay - 4) 9
                , arrowLine 2 (mx - 110) (lYLow lay - 30) (mx - 110) (lYMid lay + lRowH lay + 4) 9, arrowLine 2 (mx + 110) (lYLow lay - 30) (mx + 110) (lYMid lay + lRowH lay + 4) 9 ])
            , noteC "quantity <= upper" mx (lYMid lay - 12) dimc 14
            , noteC "lower <= quantity" mx (lYMid lay + lRowH lay + 22) dimc 14 ]

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (MouseButton LeftButton) Down _ pos ->
    let m = toP5 env pos
        hits = [ k | (k, (bx, by, bw, bh)) <- zip [0 ..] (lOut (layout12 (envW env))), hitBox m bx by bw bh ]
    in pure (if null hits then w else w { wSel = last hits })
  EventKey (SpecialKey KeyRight) Down _ _ -> pure w { wSel = (wSel w + 1) `mod` n }
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure w { wSel = (wSel w + n - 1) `mod` n }
  EventKey (Char c) Down _ _
    | c == 's' || c == 'S' -> saveSvg "where_the_depth_sits" env (draw env w) >> pure w
  _ -> pure w
  where n = length parts12

-- ---------- やってみよう ----------
-- 1. 左の列（テータの塔）の 6 つの部品を順に開き、対応するスケッチを 1 つ動かしてみよう
-- 2. * のついた枠は、左と右で上下が逆になっている。それぞれの枠の中の部品の名前を読み上げてみよう
-- 3. 右の列の「下から評価する側」には、数える素数 p が出てこない。それはどの部品の説明から分かる？
-- 4. この図は一人の読み手の読み方。原稿や解説を自分で読んで、部品を 1 つ足すなら何を足す？（★ parts12 に 1 つ）

-- ---- 自己テスト
-- 画面の大きさは 1280 × 800 として確かめる（p5.js 版と同じ）
selfTest :: [(String, Bool)]
selfTest =
  let cnt c = [ length [ () | p <- parts12, pCol p == c, pSide p == j ] | j <- [0, 1, 2] ]
      cntOk cs = case cs of
        [a, b, d] -> a == 3 && b == 1 && d >= 2 && d <= 3
        _ -> False
      refs = concatMap pRefs parts12
      titleConflict = or [ (s1, n1) == (s2, n2) && t1 /= t2 | (s1, n1, t1) <- refs, (s2, n2, t2) <- refs ]
      lowerAll = map (\ch -> if ch >= 'A' && ch <= 'Z' then toEnum (fromEnum ch + 32) else ch) (concatMap (\p -> pName p ++ " " ++ pText p) parts12)
      has sub str = any (\t -> take (length sub) t == sub) (tailsS str)
      lay = layout12 1280
      bs = lOut lay
      sep (ax, ay, aw, ah) (cx, cy, cw, ch) = ax + aw <= cx || cx + cw <= ax || ay + ah <= cy || cy + ch <= ay
      boxOk = length bs == length parts12
        && and [ bx >= 0 && bx + bw <= 1280 - 360 && by > 120 && by + bh < 800 && and [ sep b c | (j, c) <- zip [0 :: Int ..] bs, j > i ]
               | (i, b@(bx, by, bw, bh)) <- zip [0 ..] bs ]
  in [ ("どちらの列にも、上から 3 つ・はさまれる量 1 つ・下から 2 つ以上の部品がある（" ++ joinWith ", " (map show (cnt 0)) ++ " ／ " ++ joinWith ", " (map show (cnt 1)) ++ "）", cntOk (cnt 0) && cntOk (cnt 1))
     , ("深い数論がある側は、2 つの列で逆（テータの塔 = 下から、テンソル = 上から）", deep12 == [2, 0])
     , ("対応するスケッチは全部シリーズ 89〜95、番号 00〜15 の中（" ++ show (length refs) ++ " 個）", length refs >= 20 && all (\(s, n, t) -> s >= 89 && s <= 95 && n >= 0 && n <= 15 && not (null t)) refs)
     , ("どの部品にも説明と、対応するスケッチが 1 つ以上ある", all (\p -> length (pText p) > 10 && not (null (pRefs p))) parts12)
     , ("同じスケッチは、どこでも同じ題で呼ばれている", not titleConflict)
     , ("評価の言葉（優れ・劣・美し・簡単・すぐれ）を使っていない", not (any (\x -> has x lowerAll) ["better", "worse", "superior", "inferior", "beautiful", "simple", "easy", "wonderful", "elegant"]))
     , ("部品の箱は全部画面の中にあり、重ならない", boxOk)
     , ("はじめの状態はそのまま", wSel world0 == 0) ]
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
