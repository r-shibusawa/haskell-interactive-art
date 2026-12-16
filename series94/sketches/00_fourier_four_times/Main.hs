-- ============================================
-- 00 フーリエ変換は 4 回で元に戻る 【古典】
-- 関数 f にフーリエ変換 F を 1 回、2 回、3 回、4 回とかけていく。2 回で左右が反転し（F²f(x) = f(−x)）、4 回で元に戻る（F⁴ = 1）。
-- だから F の固有値は 1, −i, −1, i の 4 つしかない。エルミート関数 h_n は固有関数で、F h_n = (−i)^n·h_n。
-- ここでは 128 点に区切った離散フーリエ変換（DFT）で計算する（DFT そのものはシリーズ 5）。
-- 操作：上の枠をドラッグ 関数を描く　0〜3 エルミート関数 h_0〜h_3　G ずらしたガウス関数　B 箱　S 画面を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2, white)
import Control.Exception (evaluate)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import qualified Data.IntMap.Strict as IM
import Data.List (foldl')
import qualified Data.Sequence as Seq
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

npt00 :: Int
npt00 = 128                                   -- ★ 区切る点の数（偶数。x は −√N/2 から √N/2 まで、幅 1/√N きざみ）

shift00 :: Double
shift00 = 1.2                                 -- ★ G キーのガウス関数をずらす量

data World = World
  { wFn     :: !CV                            -- 今の関数 f
  , wName   :: !String                        -- その名前
  , wHerm   :: !Int                           -- エルミート関数なら n、ちがえば −1
  , wStages :: [CV]                           -- f, F f, F² f, F³ f, F⁴ f
  , wD2, wD4, wEig :: !Double                 -- F² f と f(−x) の差、F⁴ f と f の差、固有関数のずれ
  , wTest   :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "94-00 Fourier four times" (setHermite00 0 world0))
  { skBack  = col paperc
  , skStart = \_ -> do
      printSelfTest selfTest
      w <- evaluate (setHermite00 0 world0)
      _ <- evaluate (wD2 w + wD4 w + wEig w)
      pure w { wTest = selfTest }
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World (U.replicate npt00 0, U.replicate npt00 0) "" 0 [] 0 0 0 []

-- j 番目の点の x 座標
gridX00 :: Int -> Double
gridX00 j = i2d (j - npt00 `div` 2) / sqrt (i2d npt00)

-- まん中を原点にした DFT：F[j][k] = e^(−2πi·x_j·x_k) / √n（x_j·x_k = (j − n/2)(k − n/2)/n）
dftCentered :: Int -> CM
dftCentered n =
  let s = 1 / sqrt (i2d n)
  in cxmGen n (\j k -> let a = (-2 * pi * i2d (((j - n `div` 2) * (k - n `div` 2)) `rem` n)) / i2d n in (s * cos a, s * sin a))

four00 :: CM
four00 = dftCentered npt00

sampleHermite00 :: Int -> CV
sampleHermite00 n = (U.generate npt00 (\j -> at' (hermiteFns (gridX00 j) n) n 0), U.replicate npt00 0)

setFn00 :: CV -> String -> Int -> World -> World
setFn00 f nm h w =
  let st = take 5 (iterate (cxmApply four00) f)
  in w { wFn = f, wName = nm, wHerm = h, wStages = st
       , wD2 = maxDiff00 (at' st 2 f) f True, wD4 = maxDiff00 (at' st 4 f) f False
       , wEig = if h >= 0 then eigDiff00 h else 0 }

setHermite00 :: Int -> World -> World
setHermite00 n = setFn00 (sampleHermite00 n) ("h_" ++ show n) n

-- いちばん大きい差（flip なら b を左右反転してくらべる）
maxDiff00 :: CV -> CV -> Bool -> Double
maxDiff00 (ar, ai) (br, bi) flp =
  foldl' (\d j -> let k = if flp then (npt00 - j) `mod` npt00 else j
                  in maxN d (maxN (abs (uAt ar j - uAt br k)) (abs (uAt ai j - uAt bi k)))) 0 [0 .. npt00 - 1]

-- |F h_n − (−i)^n·h_n| のいちばん大きい値
eigDiff00 :: Int -> Double
eigDiff00 n =
  let h@(hr, _) = sampleHermite00 n
      (gr, gi) = cxmApply four00 h
      er = at' [1, 0, -1, 0] (n `mod` 4) 0
      ei = at' [0, -1, 0, 1] (n `mod` 4) 0
  in foldl' (\d j -> maxN d (maxN (abs (uAt gr j - er * uAt hr j)) (abs (uAt gi j - ei * uAt hr j)))) 0 [0 .. npt00 - 1]

-- 関数のグラフ（マゼンタ = 実部、緑 = 虚部）
plot00 :: CV -> Float -> Float -> Float -> Float -> String -> String -> Picture
plot00 f x y w h ttl sub =
  let sc = realToFrac ((h / 2 - 12) / 1.5) :: Double
      lim = realToFrac (h / 2 - 3) :: Double
      curve part c wt = Color (col c) (pathW wt
        [ (x + w * (i2f j + 0.5) / i2f npt00, y + h / 2 - f2 (clampv (uAt (if part == 1 then snd f else fst f) j * sc) (negate lim) lim)) | j <- [0 .. npt00 - 1] ])
  in Pictures
       [ panelBox x y w h
       , Color (col linec) (Pictures [Line [(x, y + h / 2), (x + w, y + h / 2)], Line [(x + w / 2, y), (x + w / 2, y + h)]])
       , curve (1 :: Int) seac 1.5, curve 0 magc 2.2
       , note ttl (x + 10) (y + 22) ink 15
       , if null sub then Blank else note sub (x + 10) (y + h - 10) dimc 14 ]

-- 枠の位置：(x0, w, top, hTop)
geom00 :: Env -> (Float, Float, Float, Float)
geom00 env = (30, envW env - 60, 100, min 250 (envH env * 0.3))

draw :: Env -> World -> Picture
draw env w = view env
  [ paperBg env
  , hudTitle env "The Fourier transform returns after 4 steps" "Drag in the top panel: draw f   0-3 Hermite h_0..h_3   G shifted Gaussian   B box   S save" "[classical] F^2 is the reflection x -> -x and F^4 = 1, so the only eigenvalues are 1, -i, -1, i"
  , plot00 (at' st 0 (wFn w)) x0 top wd hTop ("f (now: " ++ wName w ++ ")") ("magenta = real part   green = imaginary part   x from -" ++ fmtN (sqrt (i2d npt00) / 2) 2 ++ " to " ++ fmtN (sqrt (i2d npt00) / 2) 2)
  , Pictures [ Pictures [ plot00 (at' st k (wFn w)) xk y2 gw h2 (at' ["F f", "F^2 f", "F^3 f", "F^4 f"] (k - 1) "")
                            (if k == 2 then "vs f(-x): " ++ toExpN 1 (wD2 w) else if k == 4 then "vs f: " ++ toExpN 1 (wD4 w) else "")
                        , if k < 4 then Color (col ink) (arrowLine 1.5 (xk + gw - 2) (y2 - 14) (xk + gw + 12) (y2 - 14) 7) else Blank ]
             | k <- [1 .. 4], let xk = x0 + i2f (k - 1) * (gw + 10) ]
  , note "Each F turns the picture a quarter turn, like a clock hand (position x -> frequency xi -> -x -> -xi -> x)" x0 ty ink 14
  , if wHerm w >= 0
      then let ev = at' ["1", "-i", "-1", "i"] (wHerm w `mod` 4) "" in
           note ("The Hermite function " ++ wName w ++ " keeps its shape and is only multiplied by " ++ ev ++ " (eigenfunction): max |F h - (" ++ ev ++ ") h| = " ++ toExpN 1 (wEig w)) x0 (ty + 24) magc 14
      else note "This f is not an eigenfunction, so F f has another shape. But after 4 steps it always comes back" x0 (ty + 24) magc 14
  , note "An eigenvalue lambda has lambda^4 = 1 -> 1, -i, -1, i. h_0, h_1, h_2, h_3 are eigenfunctions for each (h_4 has 1 again)" x0 (ty + 48) dimc 14
  , drawSelfTest env (wTest w) ]
  where
    st = wStages w
    (x0, wd, top, hTop) = geom00 env
    gw = (wd - 30) / 4
    y2 = top + hTop + 36
    h2 = min 210 (envH env - y2 - 150)
    ty = y2 + h2 + 30

-- 上の枠の中でドラッグ：その点の高さを書きかえる（実数の関数）
drag00 :: Env -> World -> World
drag00 env w =
  let (x0, wd, top, hTop) = geom00 env
      (mx, my) = mouseP env
  in if my < top || my > top + hTop || mx < x0 || mx > x0 + wd then w else
       let j = clampI (floor ((mx - x0) / wd * i2f npt00)) 0 (npt00 - 1)
           v = clampv (realToFrac ((top + hTop / 2 - my) / ((hTop / 2 - 12) / 1.5))) (-1.5) 1.5
           re0 = fst (wFn w)
           re = U.imap (\k r -> let d = k - j in if abs d <= 2 then r + (v - r) * (if d == 0 then 1 else 0.5) else r) re0
       in setFn00 (re, U.replicate npt00 0) "drawn" (-1) w

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventMotion _ | envDown env -> pure (drag00 env w)
  EventKey (Char c) Down _ _
    | c >= '0' && c <= '3' -> pure (setHermite00 (fromEnum c - fromEnum '0') w)
    | c == 'g' || c == 'G' -> pure (setFn00 (U.generate npt00 (\j -> 1.2 * exp (negate pi * (gridX00 j - shift00) ** 2)), U.replicate npt00 0) "shifted Gaussian" (-1) w)
    | c == 'b' || c == 'B' -> pure (setFn00 (U.generate npt00 (\j -> if abs (gridX00 j) < 0.8 then 1 else 0), U.replicate npt00 0) "box" (-1) w)
    | c == 's' || c == 'S' -> saveSvg "fourier_four_times" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 0, 1, 2, 3 を押して、F f の実部と虚部がどう入れかわるかを見よう。h_1 では F f が −i 倍（実部が虚部に移る）。
-- 2. G（ずらしたガウス関数）：F f は「波がかかったガウス関数」になる。ずらすことと波をかけることが入れかわっている（次の 01）。
-- 3. 上の枠に好きな形を描こう。左右対称でない形でも、F² f は必ず左右反転、F⁴ f は元どおり。
-- 4. ★ shift00 を大きくすると、F f の波は細かくなる？ 粗くなる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let n = npt00
      f2m = cxmMul four00 four00
      f4m = cxmMul f2m f2m
      refl = cxmGen n (\j k -> (if k == (n - j) `mod` n then 1 else 0, 0))
      d4 = cxmDiff f4m (cxmId n)
      worst = foldl' maxN 0 (map eigDiff00 [0 .. 3])
      hs = V.generate n (\j -> hermiteFns (gridX00 j) 3)
      orth = foldl' maxN 0 [ abs (s / sqrt (i2d n) - (if a == b then 1 else 0))
                          | a <- [0 .. 3], b <- [0 .. 3]
                          , let s = foldl' (\acc j -> let h = hs V.! j in acc + at' h a 0 * at' h b 0) 0 [0 .. n - 1] ]
      box = U.generate n (\j -> if abs (gridX00 j) < 0.8 then 1 else 0)
      zero = U.replicate n 0
      g@(gr, gi) = cxmApply four00 (box, zero)
      e0 = U.foldl' (\a v -> a + v * v) 0 box
      e1 = foldl' (\a j -> a + (uAt gr j * uAt gr j + uAt gi j * uAt gi j)) 0 [0 .. n - 1]
  in [ ("F⁴ = 1（128 × 128 の行列で、ずれ " ++ toExpN 1 d4 ++ " < 1e-9）", d4 < 1e-9)
     , ("F² = 左右の反転 x → −x（ずれ < 1e-9）", cxmDiff f2m refl < 1e-9)
     , ("F はユニタリ：F·F† = 1（ずれ < 1e-9）", cxmDiff (cxmMul four00 (cxmAdj four00)) (cxmId n) < 1e-9)
     , ("エルミート関数 h_0〜h_3 は固有関数：F h_n = (−i)^n·h_n（ずれ " ++ toExpN 1 worst ++ " < 1e-6）", worst < 1e-6)
     , ("h_0〜h_3 は互いに直交して長さ 1（区分求積で、ずれ " ++ toExpN 1 orth ++ " < 1e-9）", orth < 1e-9)
     , ("箱の関数：F をかけても 2 乗の和は同じ（" ++ fmtN e0 6 ++ " = " ++ fmtN e1 6 ++ "）で、形は変わる", near e0 e1 1e-9 && maxDiff00 g (box, zero) False > 0.1) ]

-- ==================================================
-- ここから下は「ヴェイユ表現の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、整数の計算は Int と Integer（BigInt の代わり）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（干渉縞の色：あたたかい白の紙、深いプラム色の文字、マゼンタと海の緑）
type RGB = (Float, Float, Float)

paperc, ink, magc, seac, okc, badc, dimc, panelc, linec, goldc, white :: RGB
paperc = (250, 246, 239)                      -- 背景
ink = (62, 30, 66)                            -- 文字（プラム）
magc = (196, 38, 120)
seac = (22, 132, 116)
okc = (22, 132, 116)
badc = (200, 48, 48)
dimc = (128, 108, 128)
panelc = (255, 253, 249)
linec = (222, 210, 214)
goldc = (190, 130, 20)
white = (255, 255, 255)

primeList :: [Int]                            -- このシリーズで使う奇素数
primeList = [3, 5, 7, 11, 13, 17, 19, 23]

primeAt :: Int -> Int                         -- PRIME_LIST[i]
primeAt i = at' primeList i 3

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

f2 :: Double -> Float                         -- 描くときの Float（NaN は 0）
f2 v = if isFin v then realToFrac v else 0

i2f :: Int -> Float
i2f = fromIntegral

i2d :: Int -> Double
i2d = fromIntegral

floorI :: Double -> Int
floorI v = if isNaN v || isInfinite v then 0 else floor (clampv v (-1e15) 1e15)

-- JavaScript の Math.round（.5 は大きいほうへ）
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

-- Math.max と同じく NaN が混じったら NaN
maxN :: Double -> Double -> Double
maxN a b = if isNaN a || isNaN b then 0 / 0 else max a b

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

-- 1 次元の配列の i 番目（なければ 0）
uAt :: U.Vector Double -> Int -> Double
uAt v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

-- 文字列を sep でつなぐ（JavaScript の join）
joinWith :: String -> [String] -> String
joinWith sep xs = case xs of
  [] -> ""
  (x : rest) -> x ++ concatMap (sep ++) rest

-- 数を書く（p5.js 版の fmtN：toFixed(d)、"-0.00" は "0.00" に、マイナスは −）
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

-- 複素数を「0.5 − 0.87i」の形に（p5.js 版の fmtCx）
fmtCx :: Double -> Double -> Int -> String
fmtCx re im d =
  let e = 0.5 * 10 ** negate (i2d d)
  in if abs im < e then fmtN re d
     else if abs re < e then fmtN im d ++ "i"
     else fmtN re d ++ (if im < 0 then " − " else " + ") ++ fmtN (abs im) d ++ "i"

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

-- 整数の上付きの指数を ASCII で（画面用）
showI :: Int -> String
showI = show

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

-- 背景（p5.js 版の paperBg）
paperBg :: Env -> Picture
paperBg env = Color (col paperc) (rectTL 0 0 (envW env) (envH env))

-- 矢印（太さ wt、先の大きさ hs。長さ 0.5 以下なら描かない）
arrowLine :: Float -> Float -> Float -> Float -> Float -> Float -> Picture
arrowLine wt x1 y1 x2 y2 hs =
  let l = hyp (x2 - x1) (y2 - y1)
      ux = (x2 - x1) / l
      uy = (y2 - y1) / l
  in if not (l > 0.5) then Blank else
       Pictures [ lineW wt (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
                , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ]

-- 画面の文字は ASCII だけ（記号は近い ASCII に直す）
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '∞' -> "inf"; '−' -> "-"; '×' -> "x"; '≈' -> "~"; '≤' -> "<="; '≥' -> ">="; '→' -> "->"; '←' -> "<-"
          '·' -> "."; '…' -> "..."; '✓' -> "OK"; '✗' -> "x"; 'π' -> "pi"; 'α' -> "a"; 'θ' -> "theta"; 'ϑ' -> "theta"
          'ω' -> "w"; '°' -> " deg"; '²' -> "^2"; '³' -> "^3"; '⁴' -> "^4"; '±' -> "+-"; '′' -> "'"; '⁻' -> "^-"; '¹' -> "1"
          'σ' -> "s"; 'ρ' -> "rho"; 'χ' -> "chi"; 'ψ' -> "psi"; 'γ' -> "g"; 'ε' -> "eps"; 'Θ' -> "Th"; 'ξ' -> "xi"
          'Σ' -> "sum "; 'Π' -> "prod "; '√' -> "sqrt"; '≠' -> "!="; '≡' -> "="; '⊗' -> "(x)"; '⊕' -> "(+)"; '₂' -> "2"; '₃' -> "3"
          '　' -> "  "; '⟨' -> "<"; '⟩' -> ">"; '∤' -> " !| "; '∣' -> "|"
          _ -> [c]

-- 左下が (x, y) の文字（y は文字の下の線 = BASELINE）
say :: String -> Float -> Float -> Float -> Color -> Picture
say s x y size c = Translate x y (Scale 1 (-1) (label 0 0 size c (asciiText s)))

-- 中央揃え・右揃えの文字（y は文字の下の線）
sayC, sayR :: String -> Float -> Float -> Float -> Color -> Picture
sayC s x y size c = say s (x - textW s size / 2) y size c
sayR s x y size c = say s (x - textW s size) y size c

-- p5.js 版の note(s, x, y, 色, 大きさ)：左揃え・BASELINE（大きさは 14 より小さくしない）
note :: String -> Float -> Float -> RGB -> Float -> Picture
note s x y c sz = say s x y (max 14 sz) (col c)

-- p5.js 版の noteC：中央揃え、上下もまん中
noteC :: String -> Float -> Float -> RGB -> Float -> Picture
noteC s x y c sz = let z = max 14 sz in sayC s x (y + z * 0.4) z (col c)

-- 右揃え、上下はまん中
noteR :: String -> Float -> Float -> RGB -> Float -> Picture
noteR s x y c sz = let z = max 14 sz in sayR s x (y + z * 0.4) z (col c)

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

-- 太さ wt の折れ線
pathW :: Float -> [(Float, Float)] -> Picture
pathW wt ps = if wt <= 1 then Line ps else thickPath wt ps

-- パネル（p5.js 版の panelBox）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Pictures [Color (col panelc) (rectTL x y w h), Color (col linec) (frameTL 1 x y w h)]

-- 左上の見出し、操作の説明、確かさの段（[classical] など）
hudTitle :: Env -> String -> String -> String -> Picture
hudTitle env t s tier = Pictures
  [ say t 30 38 22 (col ink)
  , say s 30 62 14 (col dimc)
  , if null tier then Blank else say tier 30 84 14 (col seac) ]

-- 偏角（ラジアン）→ 色。0 = マゼンタ、1/4 回転 = 金、半回転 = 緑、3/4 回転 = 青（p5.js 版の phaseRGB）
phaseRGB :: Double -> RGB
phaseRGB ang =
  let t0 = ang / (2 * pi)
      t = (t0 - fromIntegral (floorI t0)) * 4
      k = max 0 (min 3 (floorI t))
      u = realToFrac (t - i2d k) :: Float
      stops = [(196, 38, 120), (214, 150, 20), (22, 132, 116), (60, 80, 190), (196, 38, 120)]
      (a0, a1, a2) = at' stops k (196, 38, 120)
      (b0, b1, b2) = at' stops (k + 1) (196, 38, 120)
  in (a0 + (b0 - a0) * u, a1 + (b1 - a1) * u, a2 + (b2 - a2) * u)

-- F_p 上の関数：点ごとに円（半径 = 絶対値、色と針 = 偏角）（p5.js 版の drawFnDiscs）
drawFnDiscs :: CV -> Float -> Float -> Float -> Float -> Float -> Bool -> Picture
drawFnDiscs (vr, vi) x0 y0 w rmax scl labels =
  let n = U.length vr
      dx = w / i2f (max 1 n)
  in Pictures
       [ Pictures
           [ Color (col linec) (ringAt cx y0 (2 * rmax) 1)
           , if m > 1e-9
               then Pictures [ Color (colA 220 (phaseRGB a)) (circleAt cx y0 (2 * r))
                             , Color (col ink) (lineW 1.5 (cx, y0) (cx + r * cos af, y0 - r * sin af)) ]
               else Blank
           , if labels && (n <= 13 || even k) then noteC (show k) cx (y0 + rmax + 13) dimc 14 else Blank ]
       | k <- [0 .. n - 1]
       , let cx = x0 + dx * (i2f k + 0.5)
             re = uAt vr k
             im = uAt vi k
             m = hypot re im
             r = min rmax (rmax * f2 m * scl)
             a = atan2 im re
             af = f2 a ]

-- 複素行列：ます目の色 = 偏角、濃さ = 絶対値（p5.js 版の drawCxMat）
drawCxMat :: CM -> Float -> Float -> Float -> Double -> Picture
drawCxMat m x0 y0 cell scl =
  let n = cmN m
  in Pictures
       ( [ Pictures [ Color (col panelc) (rectTL (x0 + i2f j * cell) (y0 + i2f i * cell) cell cell)
                    , if a > 1e-6 then Color (colA (255 * f2 a) (phaseRGB (atan2 im re))) (rectTL (x0 + i2f j * cell) (y0 + i2f i * cell) cell cell) else Blank ]
         | i <- [0 .. n - 1], j <- [0 .. n - 1]
         , let re = uAt (cmRe m) (i * n + j)
               im = uAt (cmIm m) (i * n + j)
               a = min 1 (hypot re im * scl) ]
         ++ [Color (col linec) (frameTL 1 x0 y0 (i2f n * cell) (i2f n * cell))] )

-- 色の見方：偏角の色の輪（p5.js 版の phaseWheel）
phaseWheel :: Float -> Float -> Float -> Picture
phaseWheel cx cy r = Pictures
  ( [ Color (col (phaseRGB (realToFrac a))) (Polygon ((cx, cy) : [ (cx + r * cos t, cy - r * sin t) | s <- [0 .. 4 :: Int], let t = a - pi / 48 - 0.02 + (2 * pi / 48 + 0.04) * i2f s / 4 ]))
    | k <- [0 .. 47 :: Int], let a = i2f k / 48 * 2 * pi ]
    ++ [ Color (col paperc) (circleAt cx cy r)
       , noteC "1" (cx + r + 10) cy dimc 14, noteC "i" cx (cy - r - 11) dimc 14
       , noteC "-1" (cx - r - 14) cy dimc 14, noteC "-i" cx (cy + r + 11) dimc 14 ] )

-- ---- 複素数の行列（n × n。実部と虚部を別々の配列に、行ごとに並べる）
type CV = (U.Vector Double, U.Vector Double)  -- 複素ベクトル（実部, 虚部）

data CM = CM { cmN :: !Int, cmRe :: !(U.Vector Double), cmIm :: !(U.Vector Double) }

cxmNew :: Int -> CM
cxmNew n = let z = U.replicate (n * n) 0 in CM n z z

cxmId :: Int -> CM
cxmId n = CM n (U.generate (n * n) (\k -> if k `div` n == k `mod` n then 1 else 0)) (U.replicate (n * n) 0)

-- 成分 (i, j) を関数で決めて作る
cxmGen :: Int -> (Int -> Int -> (Double, Double)) -> CM
cxmGen n f = let (re, im) = U.unzip (U.generate (n * n) (\k -> f (k `div` n) (k `mod` n))) in CM n re im

cxmMul :: CM -> CM -> CM
cxmMul a b =
  let n = cmN a
      ar = cmRe a
      ai = cmIm a
      br = cmRe b
      bi = cmIm b
      cell q =
        let i = q `div` n
            j = q `mod` n
            go k sr si
              | k >= n = (sr, si)
              | otherwise =
                  let x = U.unsafeIndex ar (i * n + k)
                      y = U.unsafeIndex ai (i * n + k)
                  in if x == 0 && y == 0 then go (k + 1) sr si
                     else let r = U.unsafeIndex br (k * n + j)
                              s = U.unsafeIndex bi (k * n + j)
                          in go (k + 1) (sr + (x * r - y * s)) (si + (x * s + y * r))
        in go 0 0 0
      (re, im) = U.unzip (U.generate (n * n) cell)
  in CM n re im

-- 転置して共役（ユニタリ行列ならこれが逆行列）
cxmAdj :: CM -> CM
cxmAdj a = let n = cmN a in cxmGen n (\i j -> (cmRe a U.! (j * n + i), negate (cmIm a U.! (j * n + i))))

cxmScale :: CM -> Double -> Double -> CM
cxmScale a sr si = let (re, im) = U.unzip (U.zipWith (\x y -> (x * sr - y * si, x * si + y * sr)) (cmRe a) (cmIm a)) in CM (cmN a) re im

cxmAdd :: CM -> CM -> CM
cxmAdd a b = CM (cmN a) (U.zipWith (+) (cmRe a) (cmRe b)) (U.zipWith (+) (cmIm a) (cmIm b))

-- いちばん大きい成分の差
cxmDiff :: CM -> CM -> Double
cxmDiff a b = U.foldl' maxN 0 (U.zipWith4 (\x y u v -> maxN (abs (x - u)) (abs (y - v))) (cmRe a) (cmIm a) (cmRe b) (cmIm b))

cxmTrace :: CM -> (Double, Double)
cxmTrace a = let n = cmN a in foldl' (\(r, i) k -> (r + cmRe a U.! (k * n + k), i + cmIm a U.! (k * n + k))) (0, 0) [0 .. n - 1]

cxmPow :: CM -> Int -> CM
cxmPow a e = foldl' (\r _ -> cxmMul r a) (cxmId (cmN a)) [1 .. e]

-- 行列 × ベクトル
cxmApply :: CM -> CV -> CV
cxmApply a (vr, vi) =
  let n = cmN a
      row i = go 0 0 0
        where go j sr si
                | j >= n = (sr, si)
                | otherwise =
                    let x = U.unsafeIndex (cmRe a) (i * n + j)
                        y = U.unsafeIndex (cmIm a) (i * n + j)
                        r = uAt vr j
                        s = uAt vi j
                    in go (j + 1) (sr + (x * r - y * s)) (si + (x * s + y * r))
  in U.unzip (U.generate n row)

-- a = c·b となる複素数 c を探す（なければ Nothing）→ (実部, 虚部, ずれ)
cxmScalarRatio :: CM -> CM -> Maybe (Double, Double, Double)
cxmScalarRatio a b =
  let pick (bi, bv) k x = let y = cmIm b U.! k
                              m = x * x + y * y
                          in if m > bv then (k, m) else (bi, bv)
      (best, bm) = U.ifoldl' pick (-1, 0) (cmRe b)
  in if best < 0 || bm < 1e-18 then Nothing else
       let ar = cmRe a U.! best
           ai = cmIm a U.! best
           br = cmRe b U.! best
           bi = cmIm b U.! best
           cr = (ar * br + ai * bi) / bm
           ci = (ai * br - ar * bi) / bm
       in Just (cr, ci, cxmDiff a (cxmScale b cr ci))

-- 複素数の行列（行 = (実部, 虚部)）の階数：ピボットつきの掃き出し
cxRankOf :: [CV] -> Int -> Double -> Int
cxRankOf rows ncol tol = runST $ do
  let nr = length rows
  mr <- UM.replicate (max 1 (nr * ncol)) 0
  mi <- UM.replicate (max 1 (nr * ncol)) 0
  forM_ (zip [0 ..] rows) $ \(i, (re, im)) -> forM_ [0 .. ncol - 1] $ \j -> do
    UM.write mr (i * ncol + j) (uAt re j)
    UM.write mi (i * ncol + j) (uAt im j)
  let swapRow a b = when (a /= b) $ forM_ [0 .. ncol - 1] $ \j -> do
        UM.swap mr (a * ncol + j) (b * ncol + j)
        UM.swap mi (a * ncol + j) (b * ncol + j)
      loop c rk
        | c >= ncol || rk >= nr = pure rk
        | otherwise = do
            let findP i bi bv
                  | i >= nr = pure bi
                  | otherwise = do
                      x <- UM.read mr (i * ncol + c)
                      y <- UM.read mi (i * ncol + c)
                      let v = hypot x y
                      if v > bv then findP (i + 1) i v else findP (i + 1) bi bv
            bi <- findP rk (-1) tol
            if bi < 0 then loop (c + 1) rk else do
              swapRow rk bi
              pr <- UM.read mr (rk * ncol + c)
              pim <- UM.read mi (rk * ncol + c)
              let pm = pr * pr + pim * pim
              forM_ [rk + 1 .. nr - 1] $ \i -> do
                xr <- UM.read mr (i * ncol + c)
                xi <- UM.read mi (i * ncol + c)
                when (xr /= 0 || xi /= 0) $ do
                  let fr = (xr * pr + xi * pim) / pm
                      fi = (xi * pr - xr * pim) / pm
                  forM_ [c .. ncol - 1] $ \j -> do
                    ur <- UM.read mr (rk * ncol + j)
                    ui <- UM.read mi (rk * ncol + j)
                    UM.modify mr (\v -> v - (fr * ur - fi * ui)) (i * ncol + j)
                    UM.modify mi (\v -> v - (fr * ui + fi * ur)) (i * ncol + j)
              loop (c + 1) (rk + 1)
  loop 0 0

-- 逆行列（ピボットつきの掃き出し。なければ Nothing）
cxmInv :: CM -> Maybe CM
cxmInv a = runST $ do
  let n = cmN a
  mr <- U.thaw (cmRe a)
  mi <- U.thaw (cmIm a)
  vr <- U.thaw (cmRe (cxmId n))
  vi <- U.thaw (cmIm (cxmId n))
  let qs = [(mr, mi), (vr, vi)]
      col' c = do
        let findP i bi bv
              | i >= n = pure (bi, bv)
              | otherwise = do
                  x <- UM.read mr (i * n + c)
                  y <- UM.read mi (i * n + c)
                  let v = hypot x y
                  if v > bv then findP (i + 1) i v else findP (i + 1) bi bv
        (bi, bv) <- findP c c 0
        if bv < 1e-12 then pure False else do
          when (bi /= c) $ forM_ [0 .. n - 1] $ \j -> forM_ qs $ \(qr, qi) -> do
            UM.swap qr (c * n + j) (bi * n + j)
            UM.swap qi (c * n + j) (bi * n + j)
          pr <- UM.read mr (c * n + c)
          pim <- UM.read mi (c * n + c)
          let pm = pr * pr + pim * pim
          forM_ [0 .. n - 1] $ \j -> forM_ qs $ \(qr, qi) -> do
            xr <- UM.read qr (c * n + j)
            xi <- UM.read qi (c * n + j)
            UM.write qr (c * n + j) ((xr * pr + xi * pim) / pm)
            UM.write qi (c * n + j) ((xi * pr - xr * pim) / pm)
          forM_ [0 .. n - 1] $ \i -> when (i /= c) $ do
            fr <- UM.read mr (i * n + c)
            fi <- UM.read mi (i * n + c)
            when (fr /= 0 || fi /= 0) $ forM_ [0 .. n - 1] $ \j -> forM_ qs $ \(qr, qi) -> do
              ur <- UM.read qr (c * n + j)
              ui <- UM.read qi (c * n + j)
              UM.modify qr (\v -> v - (fr * ur - fi * ui)) (i * n + j)
              UM.modify qi (\v -> v - (fr * ui + fi * ur)) (i * n + j)
          pure True
      go c = if c >= n then pure True else do { ok <- col' c; if ok then go (c + 1) else pure False }
  ok <- go 0
  if not ok then pure Nothing else do
    re <- U.freeze vr
    im <- U.freeze vi
    pure (Just (CM n re im))

-- ---- エルミート関数 h_n(x) = c_n·H_n(√(2π)·x)·e^(−πx²)（∫ h_n² dx = 1）。フーリエ変換の固有関数
hermiteFns :: Double -> Int -> [Double]       -- h_0(x)…h_nmax(x) を漸化式で（数値的に安定）
hermiteFns x nmax =
  let s = sqrt (2 * pi) * x
      h0 = 2 ** 0.25 * exp (negate pi * x * x)
      h1 = sqrt 2 * s * h0
      go n a b acc = if n > nmax then reverse acc else let c = sqrt (2 / i2d n) * s * b - sqrt (i2d (n - 1) / i2d n) * a in go (n + 1) b c (c : acc)
  in if nmax <= 0 then [h0] else go 2 h0 h1 [h1, h0]

-- ---- 自己テストの道具
near :: Double -> Double -> Double -> Bool
near a b tol = isFin a && abs (a - b) <= tol

-- 結果を端末に出す（起動時に 1 回。テスト中は失敗した項目とまとめの 1 行だけ）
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
drawSelfTest env rs = say (selfTestLine rs) (envW env - 200) (envH env - 14) 14 (if all snd rs then col okc else col badc)
