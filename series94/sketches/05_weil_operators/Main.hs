-- ============================================
-- 05 ヴェイユ表現の作用素 【古典】
-- 04 の「つなぐ作用素」ω(g) を、生成元 T と S について式で書く（ヴェイユ、1964。ここは有限体 F_p の版）。
-- 　ω(T)：二次の位相をかける　(ω(T)f)(x) = ω^(x²/2)·f(x)　（1/2 は F_p の中の 2 の逆数）
-- 　ω(S)：定数 × フーリエ変換　(ω(S)f)(x) = (γ の共役 / √p)·Σ_y ω^(−x·y)·f(y)、γ = (1/√p)·Σ_y ω^(y²/2)（ガウス和の向き）
-- この定数の選び方（正規化）で、行列と同じ関係 S⁴ = 1、(S T)³ = S² がそのままなりたつ。S² は「(−1/p) × 左右の反転」。
-- 操作：T / S 作用素をかける　← → 素数 p　N 別の関数　R 元に戻す　V 画面を保存（SVG）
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

pIdx05Start, seed05Start :: Int
pIdx05Start = 2                               -- ★ 最初の素数（2 → p = 7）
seed05Start = 2                               -- ★ 関数を作る乱数の種

anim05N :: Float
anim05N = 24                                  -- ★ 変化にかけるフレーム数

data World = World
  { wPIdx :: !Int
  , wSeed :: !Int
  , wFn, wOld :: !CV                          -- 今の関数と、1 手前の関数
  , wAnim :: !Float                           -- 変化の進み具合 0〜1
  , wG    :: !G4                              -- 今までにかけた g
  , wWord :: !String                          -- かけた順（新しいものが左）
  , wRel  :: !(Double, Double, Double)        -- 関係式のずれ（p を変えたときに計算）
  , wTest :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "94-05 Weil operators" world0)
  { skBack  = col paperc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \_ _ w -> pure (if wAnim w < 1 then w { wAnim = min 1 (wAnim w + 1 / anim05N) } else w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = reset05 (World pIdx05Start seed05Start (U.empty, U.empty) (U.empty, U.empty) 1 (G4 1 0 0 1) "" (0, 0, 0) [])

makeFn05 :: Int -> Int -> CV
makeFn05 p seed =
  let vals = withSeed (seed * 613 + p) (mapM one [0 .. p - 1])
      one x = do
        let d = min (abs (x - 1)) (p - abs (x - 1))
        a <- rnd
        pure (exp (negate (i2d (d * d)) / (i2d p * 0.25)) * (0.8 + 0.2 * a))
  in (U.fromList vals, U.replicate p 0)

reset05 :: World -> World
reset05 w =
  let p = primeAt (wPIdx w)
      f = makeFn05 p (wSeed w)
  in w { wFn = f, wOld = f, wAnim = 1, wG = G4 1 0 0 1, wWord = "", wRel = relations05 p }

-- 関係式のずれ：(S⁴ − 1, (ST)³ − S², S² − (−1/p)·反転)
relations05 :: Int -> (Double, Double, Double)
relations05 p =
  let s = wrepS p 1
      t = wrepT p 1
      s2 = cxmMul s s
      st = cxmMul s t
      refl = cxmGen p (\x y -> (if y == fpMod (negate x) p then i2d (legendreSym (-1) p) else 0, 0))
  in (cxmDiff (cxmMul s2 s2) (cxmId p), cxmDiff (cxmPow st 3) s2, cxmDiff s2 refl)

draw :: Env -> World -> Picture
draw env w = view env
  [ paperBg env
  , hudTitle env "Operators of the Weil representation: T is a quadratic phase, S is the Fourier transform" "T / S apply the operator   <- -> prime p   N new function   R reset   V save" "[classical] Weil (1964). Over the finite field F_p, a good choice of constants gives a true representation"
  , note ("Now w(g) f    g = [[" ++ show g0 ++ ", " ++ show g1 ++ "], [" ++ show g2 ++ ", " ++ show g3 ++ "]]    moves (newest left): " ++ (if null (wWord w) then "(none yet)" else wWord w)) 50 126 ink 15
  , drawFnDiscs (re, im) 50 (126 + rmax + 26) fw rmax 1 True
  , note "w(T): on the diagonal" 50 (y0 - 30) ink 14, note "the quadratic phase w^(x^2/2)" 50 (y0 - 10) ink 14
  , drawCxMat mt 50 y0 cell 1
  , note "w(S): Fourier transform x const." x2 (y0 - 30) ink 14, note "every entry has size 1/sqrt p" x2 (y0 - 10) ink 14
  , drawCxMat ms x2 y0 cell (sqrt (i2d p) * 0.85)
  , note ("Constant: g = (1/sqrt p) sum w^(y^2/2)") x3 yy magc 14
  , note ("  = " ++ fmtCx gr gi 3 ++ ";  w(S) uses its conjugate " ++ fmtCx gr (negate gi) 3) x3 (yy + 22) magc 14
  , note "Relations (diff computed with matrices)" x3 (yy + 58) ink 14
  , note ("  S^4 = 1               diff " ++ toExpN 1 r0) x3 (yy + 82) seac 14
  , note ("  (S T)^3 = S^2         diff " ++ toExpN 1 r1) x3 (yy + 104) seac 14
  , note ("  S^2 = (" ++ (if legendreSym (-1) p > 0 then "+1" else "-1") ++ ") reflection   diff " ++ toExpN 1 r2) x3 (yy + 126) seac 14
  , note "  (-1/p) is +1 if p = 1 (mod 4), -1 if p = 3" x3 (yy + 148) dimc 14
  , note "T keeps the circle sizes and turns the needles in proportion to x^2. S swaps the \"position\" and the \"wave number\"." 50 ty ink 14
  , note "Write a 2 x 2 matrix g as a product of T and S, apply the operators in the same order, and you get w(g)." 50 (ty + 24) dimc 14
  , note "That this does not depend on how g is written (a true representation) is checked in 07." 50 (ty + 46) dimc 14
  , phaseWheel (envW env - 70) 150 24
  , drawSelfTest env (wTest w) ]
  where
    p = primeAt (wPIdx w)
    ms = wrepS p 1
    mt = wrepT p 1
    (gr, gi) = gaussPhase 1 p
    a0 = wAnim w
    t = realToFrac (a0 * a0 * (3 - 2 * a0)) :: Double
    (fr, fi) = wFn w
    (orr, oi) = wOld w
    re = U.generate p (\x -> uAt orr x + (uAt fr x - uAt orr x) * t)
    im = U.generate p (\x -> uAt oi x + (uAt fi x - uAt oi x) * t)
    fw = min (envW env - 120) (i2f p * 78)
    rmax = min 30 (fw / i2f p / 2.3)
    G4 g0 g1 g2 g3 = wG w
    y0 = 126 + 2 * rmax + 104
    cell = minimum [36, 250 / i2f p, (envH env - y0 - 170) / i2f p]
    mw = i2f p * cell
    x2 = 50 + max (mw + 50) 300
    x3 = x2 + max (mw + 50) 410
    (r0, r1, r2) = wRel w
    yy = y0 + 6
    ty = y0 + mw + 34

apply05 :: String -> World -> World
apply05 nm w =
  let p = primeAt (wPIdx w)
  in w { wOld = wFn w, wFn = cxmApply (if nm == "T" then wrepT p 1 else wrepS p 1) (wFn w)
       , wG = slMul (if nm == "T" then G4 1 0 1 1 else G4 0 1 (p - 1) 0) (wG w) p
       , wWord = take 36 (nm ++ " " ++ wWord w), wAnim = 0 }

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (SpecialKey KeyRight) Down _ _ -> pure (reset05 w { wPIdx = min 5 (wPIdx w + 1) })
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure (reset05 w { wPIdx = max 0 (wPIdx w - 1) })
  EventKey (Char c) Down _ _
    | c == 't' || c == 'T' -> pure (apply05 "T" w)
    | c == 's' || c == 'S' -> pure (apply05 "S" w)
    | c == 'n' || c == 'N' -> pure (reset05 w { wSeed = wSeed w + 1 })
    | c == 'r' || c == 'R' -> pure (reset05 w)
    | c == 'v' || c == 'V' -> saveSvg "weil_operators" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. S を 4 回押すと元の関数に戻る。2 回では左右が反転する（p = 7 では符号も変わる：針が逆向き）。
-- 2. S T S T S T と押したあとの関数と、S S と押したあとの関数をくらべよう（R で戻してから）。
-- 3. T を p 回押すと戻る。途中で針がどう回るかを見よう。x = 0 の円だけは動かない。
-- 4. ω(S) の行列の色は、どんな模様？ 行 x・列 y の色は −x·y で決まる（掛け算の表）。

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  concat [ let (r0, r1, r2) = relations05 p
               s = wrepS p 1
               t = wrepT p 1
           in [ ("p = " ++ show p ++ "：S⁴ = 1、(S T)³ = S²、S² = (−1/p)·反転（γ の共役をかけた正規化で、ずれ < 1e-9）", r0 < 1e-9 && r1 < 1e-9 && r2 < 1e-9)
              , ("p = " ++ show p ++ "：ω(S)、ω(T) はユニタリ、T^p = 1"
                , cxmDiff (cxmMul s (cxmAdj s)) (cxmId p) < 1e-9 && cxmDiff (cxmMul t (cxmAdj t)) (cxmId p) < 1e-9 && cxmDiff (cxmPow t p) (cxmId p) < 1e-9) ]
         | p <- [3, 5, 7] ]
  ++ let bad = length [ () | p <- primeList, let (g0, g1) = gaussPhase 1 p
                                                 want = if p `mod` 4 == 1 then abs g1 < 1e-9 else abs g0 < 1e-9
                           , not want || not (near (hypot g0 g1) 1 1e-9) ]
         p = 7
         plain = fourierMat p 1
         st = cxmMul plain (wrepT p 1)
         dd = cxmDiff (cxmPow st 3) (cxmMul plain plain)
         f@(fr, _) = makeFn05 7 2
         (gr, gi) = cxmApply (wrepS 7 1) f
         e0 = foldl' (\a x -> a + uAt fr x * uAt fr x) 0 [0 .. 6]
         e1 = foldl' (\a x -> a + (uAt gr x * uAt gr x + uAt gi x * uAt gi x)) 0 [0 .. 6]
     in [ ("γ は長さ 1：p ≡ 1 (mod 4) なら ±1、p ≡ 3 なら ±i（p = 3〜23 の 8 個）", bad == 0)
        , ("定数をかけない素のフーリエ変換 F では (F T)³ ≠ F²（p = 7：ずれ " ++ fmtN dd 2 ++ "）→ 定数が必要", dd > 0.1)
        , ("関数に S をかけても 2 乗の和は変わらない（" ++ fmtN e0 6 ++ "）", near e0 e1 1e-9) ]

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

-- ---- 種つきの乱数（mulberry32。同じ種なら毎回同じ列。p5.js 版と同じ）
newtype Rng = Rng Word32

rndOut :: Word32 -> Double
rndOut a =
  let t1 = (a `xor` (a `shiftR` 15)) * (a .|. 1)
      t2 = t1 `xor` (t1 + (t1 `xor` (t1 `shiftR` 7)) * (t1 .|. 61))
  in fromIntegral (t2 `xor` (t2 `shiftR` 14)) / 4294967296

-- 乱数を順に引く計算（p5.js 版で rnd() を呼ぶ順をそのまま書ける）
newtype R a = R { runR :: Rng -> (a, Rng) }

instance Functor R where
  fmap f (R g) = R (\s -> case g s of (a, s') -> (f a, s'))
instance Applicative R where
  pure a = R (\s -> (a, s))
  R f <*> R g = R (\s -> case f s of (h, s1) -> case g s1 of (a, s2) -> (h a, s2))
instance Monad R where
  R g >>= k = R (\s -> case g s of (a, s1) -> runR (k a) s1)

-- seedRng(s)：種 s から始めて結果だけ（0 なら 1）
withSeed :: Int -> R a -> a
withSeed s m = let w = fromIntegral s :: Word32 in fst (runR m (Rng (if w == 0 then 1 else w)))

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\(Rng s) -> let a = s + 0x6d2b79f5 in a `seq` (rndOut a, Rng a))

rndInt :: Int -> R Int                        -- 0〜n−1 の整数
rndInt n = fmap (\u -> min (n - 1) (floorI (u * i2d n))) rnd

-- 標準正規分布（ボックス–ミュラー）
randn :: R Double
randn = do
  u0 <- rnd
  v <- rnd
  let u = 1 - u0
  pure (sqrt (-2 * log u) * cos (2 * pi * v))

-- n 回くり返して結果を順に集める
replicateR :: Int -> R a -> R [a]
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { x <- m; x `seq` go (k - 1) (x : acc) }

-- ---- 有限体 F_p の計算（p は奇素数。数は 0〜p−1 の整数で表す）
fpMod :: Int -> Int -> Int
fpMod a p = a `mod` p

fpPow :: Int -> Int -> Int -> Int
fpPow a0 e0 p = go 1 (fpMod a0 p) e0
  where go r a e = if e <= 0 then r else go (if odd e then (r * a) `mod` p else r) ((a * a) `mod` p) (e `div` 2)

fpInv :: Int -> Int -> Int                    -- 逆数（フェルマーの小定理：a^(p−2)）
fpInv a p = fpPow a (p - 2) p

legendreSym :: Int -> Int -> Int              -- ルジャンドル記号：a が平方なら 1、ちがえば −1、0 なら 0
legendreSym a0 p = let a = fpMod a0 p in if a == 0 then 0 else if fpPow a ((p - 1) `div` 2) p == 1 then 1 else -1

nonSquareOf :: Int -> Int                     -- いちばん小さい「平方でない数」
nonSquareOf p = headOr (-1) [e | e <- [2 .. p - 1], legendreSym e p == -1]

isPrimeNum :: Int -> Bool
isPrimeNum n = n >= 2 && all (\d -> n `mod` d /= 0) (takeWhile (\d -> d * d <= n) [2 ..])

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

-- ---- ずらす X と波をかける Z（F_p 上の関数 = 長さ p の複素ベクトル）
psiRe, psiIm :: Int -> Int -> Double          -- ψ(k) = e^(2πi k/p)
psiRe k p = cos ((2 * pi * i2d (fpMod k p)) / i2d p)
psiIm k p = sin ((2 * pi * i2d (fpMod k p)) / i2d p)

opShift :: Int -> CM                          -- (Xf)(x) = f(x − 1)
opShift p = cxmGen p (\x y -> (if y == fpMod (x - 1) p then 1 else 0, 0))

opWave :: Int -> CM                           -- (Zf)(x) = ψ(x)·f(x)
opWave p = cxmGen p (\x y -> if x == y then (psiRe x p, psiIm x p) else (0, 0))

opHeis :: Int -> Int -> Int -> CM             -- X^a Z^b：f(x) → ψ(b(x − a))·f(x − a)
opHeis a b p = cxmGen p (\x y -> if y == fpMod (x - a) p then (psiRe (b * y) p, psiIm (b * y) p) else (0, 0))

-- ---- ヴェイユ表現（F_p 上の関数の空間に SL₂(F_p) を作用させる。二次形式 c·x² に対するもの）
-- T = [[1,0],[1,1]] は二次の位相 ψ(c·x²/2) をかける。S = [[0,1],[−1,0]] は「定数 × フーリエ変換」。
-- 定数は γ = (ガウス和 Σ ψ(c·x²/2)) / √p の共役。こう選ぶと S⁴ = 1、(ST)³ = S² がなりたち、本当の表現になる
gaussPhase :: Int -> Int -> (Double, Double)
gaussPhase c p =
  let h = fpInv 2 p
      (sr, si) = foldl' (\(a, b) x -> (a + psiRe (c * h * x * x) p, b + psiIm (c * h * x * x) p)) (0, 0) [0 .. p - 1]
  in (sr / sqrt (i2d p), si / sqrt (i2d p))

wrepT :: Int -> Int -> CM
wrepT p c = let h = fpInv 2 p in cxmGen p (\x y -> if x == y then (psiRe (c * h * x * x) p, psiIm (c * h * x * x) p) else (0, 0))

-- 正規化したフーリエ変換：(Ff)(x) = (1/√p)·Σ_y ψ(−c·x·y)·f(y)
fourierMat :: Int -> Int -> CM
fourierMat p c = let s = 1 / sqrt (i2d p) in cxmGen p (\x y -> (s * psiRe (negate c * x * y) p, s * psiIm (negate c * x * y) p))

wrepS :: Int -> Int -> CM
wrepS p c = let (gr, gi) = gaussPhase c p in cxmScale (fourierMat p c) gr (negate gi)

-- 群 SL₂(F_p)：行列 [[a,b],[c,d]]（ad − bc = 1）
data G4 = G4 !Int !Int !Int !Int deriving (Eq, Show)

g4List :: G4 -> [Int]
g4List (G4 a b c d) = [a, b, c, d]

slKey :: G4 -> Int -> Int
slKey (G4 a b c d) p = ((a * p + b) * p + c) * p + d

slMul :: G4 -> G4 -> Int -> G4
slMul (G4 a b c d) (G4 e f g h) p = G4 (fpMod (a * e + b * g) p) (fpMod (a * f + b * h) p) (fpMod (c * e + d * g) p) (fpMod (c * f + d * h) p)

slInv :: G4 -> Int -> G4
slInv (G4 a b c d) p = G4 d (fpMod (negate b) p) (fpMod (negate c) p) a

data SLG = SLG
  { sgP, sgC  :: !Int
  , sgEls     :: !(V.Vector G4)
  , sgOps     :: V.Vector CM                  -- ω(g)（使うときに計算する）
  , sgIdx     :: !(U.Vector Int)              -- 番号 slKey → 元の番号（ないなら −1）
  , sgWords   :: V.Vector String
  , sgMS, sgMT :: CM }

gS4, gT4 :: Int -> G4
gS4 p = G4 0 1 (p - 1) 0
gT4 _ = G4 1 0 1 1

-- S と T の積で全部の元を作り（幅優先）、同じ積で作用素 ω(g) も作る
slBuild :: Int -> Int -> SLG
slBuild p c =
  let mS = wrepS p c
      mT = wrepT p c
      go q els ops wds idx
        | q >= Seq.length els = (els, ops, wds, idx)
        | otherwise =
            let step (es, os, ws, ix) k =
                  let g = slMul (if k == 1 then gT4 p else gS4 p) (Seq.index es q) p
                      key = slKey g p
                  in if IM.member key ix then (es, os, ws, ix)
                     else (es Seq.|> g, os Seq.|> cxmMul (if k == 1 then mT else mS) (Seq.index os q), ws Seq.|> ((if k == 1 then 'T' else 'S') : Seq.index ws q), IM.insert key (Seq.length es) ix)
                (es', os', ws', ix') = foldl' step (els, ops, wds, idx) [0 :: Int, 1]
            in go (q + 1) es' os' ws' ix'
      (els, ops, wds, idx) = go 0 (Seq.singleton (G4 1 0 0 1)) (Seq.singleton (cxmId p)) (Seq.singleton "") (IM.singleton (slKey (G4 1 0 0 1) p) 0)
      idxV = U.accum (\_ v -> v) (U.replicate (p * p * p * p) (-1)) (IM.toList idx)
  in SLG p c (V.fromList (foldr (:) [] els)) (V.fromList (foldr (:) [] ops)) idxV (V.fromList (foldr (:) [] wds)) mS mT

slIndex :: SLG -> G4 -> Int
slIndex gr g = let k = slKey g (sgP gr) in if k >= 0 && k < U.length (sgIdx gr) then sgIdx gr U.! k else -1

slOp :: SLG -> Int -> CM
slOp gr i = if i >= 0 && i < V.length (sgOps gr) then sgOps gr V.! i else cxmId (sgP gr)

-- 共役類に分ける → clsOf[i] = 元 i の類の番号、reps = 類の代表、sizes = 類の大きさ
data Classes = Classes { clsOf :: !(U.Vector Int), clReps :: [Int], clSizes :: [Int] }

slClasses :: SLG -> Classes
slClasses gr = runST $ do
  let n = V.length (sgEls gr)
      p = sgP gr
      els = sgEls gr
  cls <- UM.replicate n (-1)
  let go i reps sizes
        | i >= n = pure (reverse reps, reverse sizes)
        | otherwise = do
            ci <- UM.read cls i
            if ci >= 0 then go (i + 1) reps sizes else do
              let c = length reps
              cnt <- foldlM' (\acc j -> do
                        let gj = els V.! j
                            k = slIndex gr (slMul (slMul gj (els V.! i) p) (slInv gj p) p)
                        ck <- UM.read cls k
                        if ck < 0 then UM.write cls k c >> pure (acc + 1) else pure acc) 0 [0 .. n - 1]
              go (i + 1) (i : reps) (cnt : sizes)
  (reps, sizes) <- go 0 [] []
  v <- U.freeze cls
  pure (Classes v reps sizes)

foldlM' :: Monad m => (b -> a -> m b) -> b -> [a] -> m b
foldlM' f = go
  where go acc [] = pure acc
        go acc (x : xs) = do { a <- f acc x; a `seq` go a xs }

-- 類関数（共役類ごとの複素数の値）と内積 ⟨f, g⟩ = (1/|G|)·Σ f(x)·conj(g(x))
clsInner :: CV -> CV -> [Int] -> (Double, Double)
clsInner (f0, f1) (g0, g1) sizes =
  let (sr, si, tot) = foldl' (\(a, b, t) (k, s) -> let sd = i2d s in
                          (a + sd * (uAt f0 k * uAt g0 k + uAt f1 k * uAt g1 k), b + sd * (uAt f1 k * uAt g0 k - uAt f0 k * uAt g1 k), t + sd)) (0, 0, 0) (zip [0 ..] sizes)
  in (sr / tot, si / tot)

-- 各類の代表での跡（トレース）＝ 指標
clsOfOps :: Classes -> (Int -> (Double, Double)) -> CV
clsOfOps k opOf = U.unzip (U.fromList (map opOf (clReps k)))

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
