-- ============================================
-- 14 リフトの塔 【古典】＋【読み】1 行
-- SL₂ の既約表現 π を 1 つ決め、相手の直交群を大きくしていく：二次形式の空間 V に「双曲平面」H（形式 x·y）を 1 枚ずつ足す。
-- 　V₀ → V₀ ⊕ H → V₀ ⊕ H ⊕ H → …　これが「塔」。出発点 V₀ は 4 種類（0 次元、分裂しない 2 次元、1 次元が 2 種類）。
-- 各段で、V 上の関数の空間（p^(dim V) 次元、SL₂ がヴェイユ表現で作用）の中に π が何回入っているか（= リフト Θ(π) の大きさ）を数える。
-- リフトは、どこかの段で初めて 0 でなくなり（最初に現れる段）、その先はずっと 0 でない（ラリスの塔、1980 年代）。
-- 理由：H 上の関数の空間は自明表現を含むので、前の段の空間がそのまま次の段の中に入る。表はその計算結果。
-- 【読み】Eto の解説による読み方では、2026 年 11 月の Alpöge–Claude の証明は「ユニタリ群の上の m 段のテータリフトの塔」を、同じ割り切れを m 回くり返す仕組みとして使う。
-- 操作：← → 素数 p（3, 5, 7）　S 画面を保存（SVG）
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

pIdx0 :: Int
pIdx0 = 1                                     -- ★ 最初の素数（1 → p = 5）

steps14 :: Int
steps14 = 4                                   -- ★ 各塔で計算する段の数（H を 0〜3 枚）

-- 塔の 1 段：V の次元、既約表現ごとの回数（整数でなければ Nothing）、空間の次元
data Col = Col { cDim :: !Int, cMult :: Maybe [Int], cSize :: !Int }
data Tower = Tower { twName, twBase :: String, twCols :: [Col], twFirst :: [Int] }
data St = St { sP :: !Int, sIr :: Irreps, sTowers :: [Tower], sHyp :: CV }

data World = World { wPIdx :: !Int, wTest :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "94-14 Towers" (World pIdx0 []))
  { skBack  = col paperc
  , skStart = \_ -> do
      printSelfTest selfTest
      forM_ builds14 $ \s -> evaluate (sum [ sum (maybe [0] id (cMult c)) | t <- sTowers s, c <- twCols t ])
      pure (World pIdx0 selfTest)
  , skDraw  = draw
  , skEvent = event }

-- p = 3, 5, 7 の表（起動時に全部作っておく）
builds14 :: [St]
builds14 = map build14 [3, 5, 7]

-- 形式 c·x² のヴェイユ表現の指標
weilChr14 :: Int -> Int -> Classes -> CV
weilChr14 p c cl = let g = slBuild p c in clsOfOps cl (\i -> cxmTrace (slOp g i))

build14 :: Int -> St
build14 p =
  let ir = slIrreps p
      cl = irCl ir
      eps = nonSquareOf p
      nk = length (clReps cl)
      w1 = weilChr14 p 1 cl
      we = weilChr14 p eps cl
      wm = weilChr14 p (p - 1) cl
      wme = weilChr14 p (fpMod (negate eps) p) cl
      hy = clsMul w1 wm
      ani = clsMul w1 wme
      one = (U.replicate nk 1, U.replicate nk 0)
      starts = [ ("split tower", "0", 0, one), ("non-split tower", "x^2 - " ++ show eps ++ "y^2", 2, ani)
               , ("odd tower (1)", "x^2", 1, w1), ("odd tower (2)", show eps ++ "x^2", 1, we) ]
      mkTower (nm, base, d0, ch0) =
        let chs = take steps14 (iterate (`clsMul` hy) ch0)
            cols = [ Col (d0 + 2 * r) (clsMults cur ir) (jsRound (uAt (fst cur) 0)) | (r, cur) <- zip [0 ..] chs ]
            firstOf k = headOr (-1) [ r | (r, c) <- zip [0 ..] cols, maybe False (\ms -> at' ms k 0 > 0) (cMult c) ]
        in Tower nm base cols (map firstOf [0 .. length (irList ir) - 1])
  in St p ir (map mkTower starts) hy

-- 表の行の名前（自明 → trivial、St、半± → half±、主系列 → PSj、小± → half'±、尖点 → cuspj）
rowName14 :: Irr -> String
rowName14 r = case irKind r of
  ITriv -> "trivial"
  ISt -> "St"
  IHalf b -> if b then "half+" else "half-"
  IPrin j -> "PS" ++ show j
  ISmall b -> if b then "half'+" else "half'-"
  ICusp j -> "cusp" ++ show j

draw :: Env -> World -> Picture
draw env w = view env
  ( [ paperBg env
    , hudTitle env "Towers of lifts: the first step where a lift appears, and after" "Left/Right prime p (3, 5, 7)   S save" "[classical] Finite model of Rallis towers (1980s). Once a lift becomes non-zero, it stays non-zero further up"
    , note ("number = how many times the irreducible pi of SL2(F_" ++ show p ++ ") occurs in functions on V. magenta = first step. '.' = still 0") 30 112 ink 14 ]
    ++ [ noteR (rowName14 x ++ " (" ++ show (irDim x) ++ ")") (x0 - 12) (top + (i2f k + 0.5) * rh) ink 14 | (k, x) <- zip [0 :: Int ..] irs ]
    ++ concat [ [ note (twName tw) tx (top - 52) seac 14, note ("V0 = " ++ twBase tw) tx (top - 32) dimc 14 ]
                ++ concat [ noteC ("dim " ++ show (cDim c)) (x + cw / 2) (top - 12) dimc 14
                            : [ Pictures [ Color (col (if first then magc else if m > 0 then (226, 240, 236) else panelc)) (rectTL x y cw rh)
                                         , Color (col linec) (frameTL 1 x y cw rh)
                                         , noteC (if m > 0 then show m else ".") (x + cw / 2) (y + rh / 2) (if first then (255, 255, 255) else if m > 0 then ink else dimc) 14 ]
                              | k <- [0 .. nR - 1]
                              , let m = maybe (-1) (\ms -> at' ms k (-1)) (cMult c)
                                    first = at' (twFirst tw) k (-2) == r
                                    y = top + i2f k * rh ]
                          | (r, c) <- zip [0 ..] (twCols tw), let x = tx + i2f r * cw ]
              | (t, tw) <- zip [0 :: Int ..] (sTowers s), let tx = x0 + i2f t * (i2f steps14 * cw + gap) ]
    ++ [ note "In every row the numbers grow to the right and never vanish once they appear. The first step differs by representation and tower." 30 ty ink 14
       , note "Check: in each column sum (count x dim pi) = p^(dim V). The character on functions on H (p^2-dim) is 'number of points fixed by g' (04)." 30 (ty + 22) dimc 14
       , note "[reading] In Eto's exposition, the Alpoge-Claude proof uses 'a tower of theta lifts of m steps over unitary groups'" 30 (ty + 48) magc 14
       , note "as a mechanism that repeats the same divisibility m times (treated in 95)." 30 (ty + 66) magc 14
       , note "This table is a small model with SL2 and orthogonal groups, not the proof itself." 30 (ty + 90) dimc 14
       , drawSelfTest env (wTest w) ] )
  where
    s = at' builds14 (wPIdx w) (headOr (build14 3) builds14)
    p = sP s
    irs = irList (sIr s)
    nR = length irs
    x0 = 170
    top = 190
    cw = min 64 ((envW env - x0 - 60) / i2f (4 * steps14 + 2))
    rh = min 34 ((envH env - top - 150) / i2f (max 1 nR))
    gap = cw * 0.5
    ty = top + i2f nR * rh + 30

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (SpecialKey KeyRight) Down _ _ -> pure w { wPIdx = min 2 (wPIdx w + 1) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure w { wPIdx = max 0 (wPIdx w - 1) }
  EventKey (Char c) Down _ _ | c == 's' || c == 'S' -> saveSvg "towers" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 自明表現の行：分裂する塔では dim 0 から現れる。分裂しない塔では dim 2 に現れず、dim 4 で初めて現れる。
-- 2. 「分裂する塔」の dim 2 の列は 09（F で x² − y² にしたとき）の表と同じ情報。自明が 2 回なのは、自明と det の両方の相手だから。
-- 3. 奇数次元の塔 ① と ② で、最初の段が入れかわっている表現の組を探そう。
-- 4. p を変えても「一度出たら消えない」は変わらない。なぜそうなるかを、ヘッダーの説明（H は自明表現を含む）で説明してみよう。

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest = concat [ testP p s | (p, s) <- zip [3, 5, 7] builds14 ] ++ [("表は決定的：2 回作って同じ（p = 5）", same)]
  where
    a5 = build14 5
    b5 = build14 5
    same = and [ cMult c1 == cMult c2 | (t1, t2) <- zip (sTowers a5) (sTowers b5), (c1, c2) <- zip (twCols t1) (twCols t2) ]
    testP p s =
      let ir = sIr s
          irs = irList ir
          cl = irCl ir
          cols = [ (tw, r, c) | tw <- sTowers s, (r, c) <- zip [0 :: Int ..] (twCols tw) ]
          integral = and [ case cMult c of { Nothing -> False; Just ms -> all (>= 0) ms } | (_, _, c) <- cols ]
          sizeOk = and [ case cMult c of
                           Nothing -> True
                           Just ms -> let tot = sum (zipWith (\m x -> m * irDim x) ms irs) in tot == p ^ cDim c && cSize c == tot
                       | (_, _, c) <- cols ]
          mono = and [ case (cMult c, cMult prev) of
                         (Just ms, Just ps) -> and (zipWith (>=) ms ps)
                         _ -> True
                     | (tw, r, c) <- cols, r > 0, let prev = at' (twCols tw) (r - 1) c ]
          firsts = length [ () | tw <- sTowers s, f <- twFirst tw, f >= 0 ]
          g1 = hwG1 (irHs ir)
          fixOk = and [ abs (uAt (fst (sHyp s)) k - i2d cnt) <= 1e-9 && abs (uAt (snd (sHyp s)) k) <= 1e-9
                      | (k, ri) <- zip [0 ..] (clReps cl)
                      , let G4 g0 g1' g2 g3 = sgEls g1 V.! ri
                            cnt = length [ () | a <- [0 .. p - 1], b <- [0 .. p - 1], fpMod (g0 * a + g1' * b) p == a, fpMod (g2 * a + g3 * b) p == b ] ]
          hm = maybe (-1) (headOr (-1)) (clsMults (sHyp s) ir)
          t0 = at' (sTowers s) 0 (Tower "" "" [] [])
          t1 = at' (sTowers s) 1 (Tower "" "" [] [])
          t1c0 = maybe (-1) (headOr (-1)) (cMult (headOr (Col 0 Nothing 0) (twCols t1)))
      in [ ("p = " ++ show p ++ "：4 つの塔 × " ++ show steps14 ++ " 段のすべてで、回数は 0 以上の整数で、Σ 回数 × 次元 = p^(dim V)", integral && sizeOk && slIrrCheck ir)
         , ("p = " ++ show p ++ "：どの表現も、一度現れたら次の段でも現れる（回数は減らない）。計算した範囲で最初の段が見つかったのは " ++ show firsts ++ " / " ++ show (4 * length irs), mono && firsts > 2 * length irs)
         , ("p = " ++ show p ++ "：H 上の関数の空間の指標 = g で動かない点の数（全部の共役類）。自明表現を " ++ show hm ++ " 回含む", fixOk && hm == 2)
         , ("p = " ++ show p ++ "：自明表現は、分裂する塔では dim 0、分裂しない塔では dim 4 で初めて現れる", headOr (-1) (twFirst t0) == 0 && headOr (-1) (twFirst t1) == 1 && t1c0 == 0) ]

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

-- ---- 直交群 O(2)：二次形式 Q(x, y) = x² + e·y² を保つ 2 × 2 行列の全部
-- 回転 [[a, −e·c],[c, a]]（a² + e·c² = 1）と、鏡映 [[a, e·c],[c, −a]] の 2 種類
data OG = OG { ogP, ogE, ogN :: !Int, ogEls :: !(V.Vector G4), ogInfo :: !(V.Vector (Bool, Int)), ogGen, ogRef0 :: !G4 }

ogBuild :: Int -> Int -> OG
ogBuild p e =
  let pairs = [ (a, c) | a <- [0 .. p - 1], c <- [0 .. p - 1], fpMod (a * a + e * c * c) p == 1 ]
      rot = [ G4 a (fpMod (negate e * c) p) c a | (a, c) <- pairs ]
      ref = [ G4 a (fpMod (e * c) p) c (fpMod (negate a) p) | (a, c) <- pairs ]
      n = length rot
      ident (G4 a _ c _) = a == 1 && c == 0
      order g = let go o x = if ident x || o > 4 * p * p then o else go (o + 1) (slMul x g p) in go 1 g
      gen = headOr (headOr (G4 1 0 0 1) rot) [g | g <- rot, order g == n]
      pows = take n (iterate (\x -> slMul x gen p) (G4 1 0 0 1))
      r0 = headOr (G4 1 0 0 1) ref
      els = pows ++ [slMul x r0 p | x <- pows]
      info = [(True, k) | k <- [0 .. n - 1]] ++ [(False, k) | k <- [0 .. n - 1]]
  in OG p e n (V.fromList els) (V.fromList info) gen r0

ogInv :: G4 -> Int -> G4
ogInv (G4 a b c d) p = let dd = fpInv (fpMod (a * d - b * c) p) p in G4 (fpMod (d * dd) p) (fpMod (negate b * dd) p) (fpMod (negate c * dd) p) (fpMod (a * dd) p)

-- O(2)（二面体群）の既約指標：1 次元が 4 つ（n が偶数のとき）、あとは 2 次元
data OKind = OTriv | ODet | OSig Bool | ORho Int deriving (Eq, Show)
data OChar = OChar { ocKind :: !OKind, ocDim :: !Int, ocV :: !(U.Vector Double) }

ocName :: OChar -> String                     -- 画面の名前（自明 → triv、σ± → sig±、ρj → rhoj）
ocName c = case ocKind c of
  OTriv -> "triv"
  ODet -> "det"
  OSig b -> if b then "sig+" else "sig-"
  ORho j -> "rho" ++ show j

ogChars :: OG -> [OChar]
ogChars og =
  let n = ogN og
      f = V.toList (ogInfo og)
      mk k d g = OChar k d (U.fromList (map g f))
      sg (_, k) = if odd k then -1 else 1
      dt (r, _) = if r then 1 else -1
  in [mk OTriv 1 (const 1), mk ODet 1 dt]
     ++ (if even n then [mk (OSig True) 1 sg, mk (OSig False) 1 (\i -> sg i * dt i)] else [])
     ++ [ mk (ORho j) 2 (\(r, k) -> if r then 2 * cos ((2 * pi * i2d j * i2d k) / i2d n) else 0) | j <- [1 .. (n - 1) `div` 2], 2 * j < n ]

-- F_p² 上の関数の空間で、(ma ⊗ mb)·(h で点を動かす) の跡（トレース）
jointTrace :: CM -> CM -> G4 -> Int -> (Double, Double)
jointTrace ma mb (G4 h0 h1 h2 h3) p =
  foldl' (\(sr, si) (w1, w2) ->
            let v1 = fpMod (h0 * w1 + h1 * w2) p
                v2 = fpMod (h2 * w1 + h3 * w2) p
                ar = cmRe ma U.! (v1 * p + w1)
                ai = cmIm ma U.! (v1 * p + w1)
                br = cmRe mb U.! (v2 * p + w2)
                bi = cmIm mb U.! (v2 * p + w2)
            in (sr + (ar * br - ai * bi), si + (ar * bi + ai * br))) (0, 0) [ (w1, w2) | w1 <- [0 .. p - 1], w2 <- [0 .. p - 1] ]

-- 核 Θ（SL₂ の類 k、O(2) の元 h）= 両方を同時に作用させたときの跡
type Kernel = V.Vector (V.Vector (Double, Double))

thetaKernel :: SLG -> SLG -> Classes -> OG -> Kernel
thetaKernel g1 g2 cl og =
  let p = ogP og
      hinv = V.map (\h -> ogInv h p) (ogEls og)
  in V.fromList [ V.map (\hi -> jointTrace (slOp g1 gi) (slOp g2 gi) hi p) hinv | gi <- clReps cl ]

-- O(2) の指標 χ ごとに、SL₂ 側に出てくる指標：(1/|O|)·Σ_h χ(h)·Θ(g, h)
thetaPieces :: Kernel -> [OChar] -> [CV]
thetaPieces ker chars =
  [ U.unzip (U.fromList [ let (sr, si) = V.ifoldl' (\(a, b) h (kr, ki) -> (a + uAt (ocV c) h * kr, b + uAt (ocV c) h * ki)) (0, 0) row
                              no = i2d (U.length (ocV c))
                          in (sr / no, si / no) | row <- V.toList ker ])
  | c <- chars ]

-- Q = x² + e·y² について、O(2) × SL₂ の分解に必要なものを全部作る
data Howe = Howe { hwP, hwE :: !Int, hwG1, hwG2 :: SLG, hwCl :: Classes, hwOg :: OG, hwChars :: [OChar], hwKer :: Kernel, hwPieces :: [CV] }

howeSetup :: Int -> Int -> Howe
howeSetup p e =
  let g1 = slBuild p 1
      g2 = slBuild p (fpMod e p)
      cl = slClasses g1
      og = ogBuild p (fpMod e p)
      chars = ogChars og
      ker = thetaKernel g1 g2 cl og
  in Howe p e g1 g2 cl og chars ker (thetaPieces ker chars)

-- ---- SL₂(F_p) の既約指標を全部作る（表を写すのではなく、F_p² 上の関数の空間の分解から計算で取り出す）
-- 分裂する形式 x² − y² からは 自明・St・主系列・(p+1)/2 次元の 2 つ、分裂しない形式 x² − ε·y² からは 尖点・(p−1)/2 次元の 2 つ
data IrrKind = ITriv | ISt | IHalf Bool | IPrin Int | ISmall Bool | ICusp Int deriving (Eq, Show)
data Irr = Irr { irKind :: !IrrKind, irDim :: !Int, irChr :: CV }
data Irreps = Irreps { irP :: !Int, irCl :: Classes, irList :: [Irr], irHs, irHa :: Howe }

irName :: Irr -> String                       -- 画面の名前（自明 → 1、St、半± → W±、主j → Pj、小± → V±、尖j → Cj）
irName r = case irKind r of
  ITriv -> "1"
  ISt -> "St"
  IHalf b -> if b then "W+" else "W-"
  IPrin j -> "P" ++ show j
  ISmall b -> if b then "V+" else "V-"
  ICusp j -> "C" ++ show j

slIrreps :: Int -> Irreps
slIrreps p =
  let eps = nonSquareOf p
      hs = howeSetup p (p - 1)
      ha = howeSetup p (fpMod (negate eps) p)
      cl = hwCl hs
      nk = length (clReps cl)
      one = (U.replicate nk 1, U.replicate nk 0)
      pc0 = headOr one (hwPieces hs)
      st = (U.map (subtract 1) (fst pc0), snd pc0)
      fromS = concat [ case ocKind c of
                         OSig b -> [Irr (IHalf b) ((p + 1) `div` 2) pc]
                         ORho j -> [Irr (IPrin j) (p + 1) pc]
                         _ -> []
                     | (c, pc) <- zip (hwChars hs) (hwPieces hs) ]
      fromA = concat [ case ocKind c of
                         OSig b -> [Irr (ISmall b) ((p - 1) `div` 2) pc]
                         ORho j -> [Irr (ICusp j) (p - 1) pc]
                         _ -> []
                     | (c, pc) <- zip (hwChars ha) (hwPieces ha) ]
  in Irreps p cl ([Irr ITriv 1 one, Irr ISt p st] ++ fromS ++ fromA) hs ha

-- 正しい既約指標の表か：互いに直交して長さ 1、個数 = 類の数、Σ 次元² = 群の大きさ
slIrrCheck :: Irreps -> Bool
slIrrCheck ir =
  let ls = irList ir
      sz = sum (clSizes (irCl ir))
      tot = sum [irDim x * irDim x | x <- ls]
      dimOk = and [ abs (uAt (fst (irChr x)) 0 - i2d (irDim x)) <= 1e-9 | x <- ls ]
      orth = and [ abs (r - (if a == b then 1 else 0)) <= 1e-9 && abs i <= 1e-9
                 | (a, x) <- zip [0 :: Int ..] ls, (b, y) <- zip [0 ..] ls, let (r, i) = clsInner (irChr x) (irChr y) (clSizes (irCl ir)) ]
  in dimOk && orth && length ls == length (clReps (irCl ir)) && tot == sz

-- 指標 chr の中に、既約指標がそれぞれ何回入っているか（整数でなければ Nothing）
clsMults :: CV -> Irreps -> Maybe [Int]
clsMults chr ir = mapM one (irList ir)
  where one x = let (r, i) = clsInner chr (irChr x) (clSizes (irCl ir))
                    m = jsRound r
                in if abs (r - i2d m) > 1e-7 || abs i > 1e-7 then Nothing else Just m

clsMul :: CV -> CV -> CV
clsMul (a0, a1) (b0, b1) = (U.zipWith4 (\x y u v -> x * u - y * v) a0 a1 b0 b1, U.zipWith4 (\x y u v -> x * v + y * u) a0 a1 b0 b1)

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
