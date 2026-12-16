-- ============================================
-- 08 もう 1 つの群 【古典】
-- 2 変数の関数 φ(x, y)（F_p² の上）を考える。ここには 2 つの群が作用する。
-- 　直交群 O(2)：Q(x, y) = x² + y² を保つ 2 × 2 行列 h（回転と鏡映）。点を動かす：(hφ)(v) = φ(h⁻¹v)。
-- 　SL₂：x と y のそれぞれにヴェイユ表現（05）をかけたもの ω(g) ⊗ ω(g)。T は ω^(Q(x,y)/2) をかけ、S は 2 変数のフーリエ変換。
-- T がかける位相は Q だけで決まり、フーリエ変換は回転と交換する → 2 つの作用は交換する。下の 3 つの絵でそれを確かめる。
-- 「円」x² + y² = c は F_p の中では p − 1 個か p + 1 個の点（p ≡ 1, 3 (mod 4)）。O(2) の大きさはその 2 倍。
-- 操作：← → O(2) の元 h　↑ ↓ 円の c　P 素数 p　N 別の関数　S 画面を保存（SVG）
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

data Demo = Demo { dPhi, dA, dB :: !CV, dS, dT :: !Double }

data World = World
  { wPIdx :: !Int                             -- ★ 素数の番号（2 → p = 7）
  , wSeed :: !Int                             -- ★ 関数 φ を作る乱数の種
  , wH    :: !Int                             -- O(2) の元の番号
  , wC    :: !Int                             -- 円の c
  , wOg   :: OG
  , wDemo :: Demo
  , wTest :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "94-08 The orthogonal group acts" world0)
  { skBack  = col paperc
  , skStart = \_ -> do
      printSelfTest selfTest
      w <- evaluate world0
      _ <- evaluate (dS (wDemo w) + dT (wDemo w))
      pure w { wTest = selfTest }
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = rebuild08 (World 2 1 1 1 (ogBuild 7 1) (Demo e e e 0 0) [])
  where e = (U.empty, U.empty)

qval08 :: Int -> Int -> Int -> Int
qval08 x y p = fpMod (x * x + y * y) p

-- (hφ)(v) = φ(h⁻¹v)
rho08 :: G4 -> CV -> Int -> CV
rho08 h (fr, fi) p =
  let G4 a b c d = ogInv h p
      src k = let x = k `div` p
                  y = k `mod` p
                  u = fpMod (a * x + b * y) p
                  v = fpMod (c * x + d * y) p
              in u * p + v
  in (U.generate (p * p) (\k -> uAt fr (src k)), U.generate (p * p) (\k -> uAt fi (src k)))

-- (m ⊗ m)φ：φ を p × p の表 Φ と見て、m·Φ·(m の転置)
tensor08 :: CM -> CV -> Int -> CV
tensor08 m (fr, fi) p =
  let a = CM p fr fi
      mt = cxmGen p (\i j -> (cmRe m U.! (j * p + i), cmIm m U.! (j * p + i)))
      r = cxmMul (cxmMul m a) mt
  in (cmRe r, cmIm r)

vecDiff08 :: CV -> CV -> Double
vecDiff08 (a0, a1) (b0, b1) = foldl' (\d k -> maxN d (maxN (abs (uAt a0 k - uAt b0 k)) (abs (uAt a1 k - uAt b1 k)))) 0 [0 .. U.length a0 - 1]

makePhi08 :: Int -> Int -> CV
makePhi08 p seed =
  let rs = withSeed (seed * 271 + p) (replicateR (p * p) rnd)
      re = U.fromList [ exp (negate (i2d (dx * dx + dy * dy)) / (i2d p * 0.3)) + 0.1 * r
                      | (k, r) <- zip [0 ..] rs, let x = k `div` p, let y = k `mod` p
                      , let dx = min (fpMod (x - 1) p) (fpMod (1 - x) p), let dy = min (fpMod (y - 2) p) (fpMod (2 - y) p) ]
  in (re, U.replicate (p * p) 0)

rebuild08 :: World -> World
rebuild08 w =
  let p = primeAt (wPIdx w)
      og = ogBuild p 1
      n = V.length (ogEls og)
      hi = wH w `mod` n
      phi = makePhi08 p (wSeed w)
      h = ogEls og V.! hi
      ms = wrepS p 1
      mt = wrepT p 1
      a = rho08 h (tensor08 ms phi p) p
      b = tensor08 ms (rho08 h phi p) p
      c = rho08 h (tensor08 mt phi p) p
      d = tensor08 mt (rho08 h phi p) p
  in w { wOg = og, wH = hi, wC = fpMod (wC w) p, wDemo = Demo phi a b (vecDiff08 a b) (vecDiff08 c d) }

-- 2 変数の関数：ますの色 = 偏角、濃さ = 絶対値
drawPhi08 :: CV -> Float -> Float -> Float -> Int -> String -> Picture
drawPhi08 (fr, fi) x0 y0 sz p ttl =
  let cell = sz / i2f p
      mx = foldl' (\m k -> max m (hypot (uAt fr k) (uAt fi k))) 1e-9 [0 .. p * p - 1]
  in Pictures
       ( [Color (col panelc) (rectTL x0 y0 sz sz)]
         ++ [ Color (colA (255 * f2 m) (phaseRGB (atan2 (uAt fi k) (uAt fr k)))) (rectTL (x0 + i2f x * cell) (y0 + i2f (p - 1 - y) * cell) (cell + 0.5) (cell + 0.5))
            | x <- [0 .. p - 1], y <- [0 .. p - 1], let k = x * p + y, let m = hypot (uAt fr k) (uAt fi k) / mx, m >= 0.02 ]
         ++ [Color (col linec) (frameTL 1 x0 y0 sz sz), note ttl x0 (y0 - 8) ink 14] )

draw :: Env -> World -> Picture
draw env w = view env
  [ paperBg env
  , hudTitle env "Another group: O(2) keeps the circle x^2 + y^2 = c" "Left/Right element h of O(2)   Up/Down c of the circle   P prime p   N new function   S save" "[classical] On functions on F_p^2 both O(2) and SL2 act, and the two actions commute"
  , Pictures [ Pictures [ Color (col (if on then magc else panelc)) (rectTL (x0 + i2f x * cell) (y0 + i2f (p - 1 - y) * cell) cell cell)
                        , Color (col linec) (frameTL 1 (x0 + i2f x * cell) (y0 + i2f (p - 1 - y) * cell) cell cell)
                        , if p <= 11 then noteC (show q) (x0 + (i2f x + 0.5) * cell) (y0 + (i2f (p - 1 - y) + 0.5) * cell) (if on then (255, 255, 255) else dimc) 14 else Blank ]
             | x <- [0 .. p - 1], y <- [0 .. p - 1], let q = qval08 x y p, let on = q == wC w ]
  , Color (col seac) (Pictures [ arrowLine 1.6 (x0 + (i2f x + 0.5) * cell) (y0 + (i2f (p - 1 - y) + 0.5) * cell) (x0 + (i2f u + 0.5) * cell) (y0 + (i2f (p - 1 - v) + 0.5) * cell) 7
                               | x <- [0 .. p - 1], y <- [0 .. p - 1], qval08 x y p == wC w
                               , let u = fpMod (h0 * x + h1 * y) p, let v = fpMod (h2 * x + h3 * y) p, not (u == x && v == y) ])
  , note ("Numbers in the cells = x^2 + y^2 (mod " ++ show p ++ "). Magenta = the 'circle' x^2 + y^2 = " ++ show (wC w) ++ " (" ++ show cnt ++ " points). Green arrows = where h sends them") x0 (y0 + sz + 24) dimc 14
  , note ("p = " ++ show p ++ " (p = " ++ show (p `mod` 4) ++ " mod 4)   |O(2)| = 2(p " ++ pm ++ ") = " ++ show nO ++ "   a circle with c != 0 has p " ++ pm ++ " = " ++ show (p - lg) ++ " points") rx 136 ink 15
  , note ("h = [[" ++ show h0 ++ ", " ++ show h1 ++ "], [" ++ show h2 ++ ", " ++ show h3 ++ "]]  " ++ (if fst inf then "rotation (basic rotation ^ " ++ show (snd inf) ++ ")" else "reflection") ++ "   " ++ show (wH w + 1) ++ " / " ++ show nO) rx 162 magc 15
  , note (if lg > 0 then "p = 1 (mod 4): -1 is a square -> x^2 + y^2 = (x + iy)(x - iy) factors;" else "p = 3 (mod 4): -1 is not a square -> x^2 + y^2 = 0 only at the origin;") rx 186 dimc 14
  , note (if lg > 0 then "the 'circle' has the shape of a hyperbola" else "the 'circle' really behaves like a circle") rx 204 dimc 14
  , drawPhi08 (dPhi dm) rx py ps p "phi"
  , drawPhi08 (dA dm) (rx + ps + 22) py ps p "h.(w(S) phi)"
  , drawPhi08 (dB dm) (rx + 2 * (ps + 22)) py ps p "w(S).(h phi)"
  , note ("First S (2-variable Fourier), then h  =  first h, then S:  diff " ++ toExpN 1 (dS dm)) rx ty seac 14
  , note ("The same for T (multiply by the phase w^((x^2+y^2)/2)):  diff " ++ toExpN 1 (dT dm)) rx (ty + 24) seac 14
  , note "The phase of T depends only on x^2 + y^2, so of course it commutes" rx (ty + 54) dimc 14
  , note "with h, which keeps the circle. For S: rotate then Fourier" rx (ty + 74) dimc 14
  , note "= Fourier then rotate." rx (ty + 94) dimc 14
  , note "Two groups that are exactly each other's commutant: a dual pair (next, 09)." rx (ty + 118) ink 14
  , drawSelfTest env (wTest w) ]
  where
    og = wOg w
    p = ogP og
    nO = V.length (ogEls og)
    G4 h0 h1 h2 h3 = ogEls og V.! (wH w `mod` max 1 nO)
    inf = ogInfo og V.! (wH w `mod` max 1 nO)
    sz = minimum [430, envH env - 290, envW env * 0.36]
    cell = sz / i2f p
    x0 = 60
    y0 = 130
    cnt = length [ () | x <- [0 .. p - 1], y <- [0 .. p - 1], qval08 x y p == wC w ]
    rx = x0 + sz + 50
    lg = legendreSym (-1) p
    pm = if lg > 0 then "- 1" else "+ 1"
    ps = minimum [150, (envW env - rx - 60) / 3 - 14, envH env - 420]
    py = 240
    ty = py + ps + 30
    dm = wDemo w

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (SpecialKey KeyRight) Down _ _ -> pure (rebuild08 w { wH = wH w + 1 })
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure (rebuild08 w { wH = wH w - 1 })
  EventKey (SpecialKey KeyUp) Down _ _ -> pure (rebuild08 w { wC = fpMod (wC w + 1) p })
  EventKey (SpecialKey KeyDown) Down _ _ -> pure (rebuild08 w { wC = fpMod (wC w - 1) p })
  EventKey (Char c) Down _ _
    | c == 'p' || c == 'P' -> pure (rebuild08 w { wPIdx = (wPIdx w + 1) `mod` 6, wH = 1, wC = 1 })
    | c == 'n' || c == 'N' -> pure (rebuild08 w { wSeed = wSeed w + 1 })
    | c == 's' || c == 'S' -> saveSvg "orthogonal_group_acts" env (draw env w) >> pure w
  _ -> pure w
  where p = primeAt (wPIdx w)

-- ---------- やってみよう ----------
-- 1. ← → で h を変えて、円の上の点がぐるっと回る（回転）か、折り返す（鏡映）かを見よう。回転を何回くり返すと元に戻る？
-- 2. ↑ ↓ で c を変える。c = 0 の「円」は、p = 5 と p = 7 でどうちがう？
-- 3. P で素数を変えて、|O(2)| が 2(p − 1) になる p と 2(p + 1) になる p を分けよう。
-- 4. 右の 3 つの絵：まん中と右はいつも同じ。h を変えても、N で φ を変えても同じになることを確かめよう。

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let actQ (G4 a b c d) (x, y) p = qval08 (fpMod (a * x + b * y) p) (fpMod (c * x + d * y) p) p
      bad = sum [ (if V.length (ogEls og) /= 2 * (p - legendreSym (-1) p) then 1 else 0)
                  + length [ () | h <- V.toList (ogEls og), v@(x, y) <- [(1, 0), (1, 2), (0, 1)], actQ h v p /= qval08 x y p ]
                | p <- primeList, let og = ogBuild p 1 ] :: Int
      perP p =
        let og = ogBuild p 1
            keys = IM.fromList [ (slKey h p, ()) | h <- V.toList (ogEls og) ]
            brute = [ G4 a b c d | a <- [0 .. p - 1], b <- [0 .. p - 1], c <- [0 .. p - 1], d <- [0 .. p - 1]
                    , fpMod (a * a + c * c) p == 1, fpMod (b * b + d * d) p == 1, fpMod (a * b + c * d) p == 0 ]
            miss = length [ () | g <- brute, not (IM.member (slKey g p) keys) ]
            nb = length brute
            ms = wrepS p 1
            mt = wrepT p 1
            diffs = [ vecDiff08 (rho08 h (tensor08 m d p) p) (tensor08 m (rho08 h d p) p)
                    | k <- [0 .. p * p - 1], let d = (U.generate (p * p) (\q -> if q == k then 1 else 0), U.replicate (p * p) 0)
                    , h <- V.toList (ogEls og), m <- [ms, mt] ]
            worst = foldl' maxN 0 diffs
            cnt = length diffs
        in [ ("p = " ++ show p ++ "：p⁴ 個の行列を総当たりして数えた O(2) は " ++ show nb ++ " 個で、回転と鏡映の式で作ったものと一致", nb == V.length (ogEls og) && miss == 0 && IM.size keys == nb)
           , ("p = " ++ show p ++ "：O(2) の全部の元 × SL₂ の生成元 S, T が交換する（基底の関数 " ++ show (p * p) ++ " 個すべてで、" ++ show cnt ++ " 通り、ずれ < 1e-9）", worst < 1e-9 && cnt == p * p * V.length (ogEls og) * 2) ]
      okc = and [ and [ cnt c == p - lg | c <- [1 .. p - 1] ] && cnt 0 == (if lg > 0 then 2 * p - 1 else 1)
                | p <- primeList, let lg = legendreSym (-1) p
                , let tab = U.accum (+) (U.replicate p 0) [ (qval08 x y p, 1 :: Int) | x <- [0 .. p - 1], y <- [0 .. p - 1] ]
                , let cnt c = tab U.! c ]
  in [ ("|O(2)(F_p)| = 2(p − 1)（p ≡ 1 mod 4）、2(p + 1)（p ≡ 3 mod 4）で、どの元も x² + y² を保つ（p = 3〜23）", bad == 0) ]
     ++ concatMap perP [3, 5, 7]
     ++ [ ("円 x² + y² = c（c ≠ 0）の点の数は p − (−1/p)、c = 0 は 1 点か 2p − 1 点（p = 3〜23、数え上げ）", okc) ]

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
