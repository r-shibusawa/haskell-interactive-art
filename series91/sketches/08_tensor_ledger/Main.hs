-- ============================================
-- 08 テンソルの台帳 ─ 一般のテンソルについては【主張】。ここで確かめるのは整数行列の場合（【古典】の不等式で証明できる）
-- 整数行列 T（足は距離 1）について：全部の素数での節約の合計 Σ_p (H(T) − P_p(T)) ≤ log ‖T‖₂（成分の 2 乗の和の平方根の log）。
-- 数（1 × 1 の行列、足なし）なら等号で、ふつうの積公式（01）。例：12 → 2·log 2 + log 3 = log 12。
-- U = [[1,1],[1,4]]（p = 3）では log(3/2) < (1/2)·log 19。（この 2 つの例は Eto の解説にある数値を再計算したもの）
-- 行列の場合の理由：Σ 節約 ≤ (1/r)·log(d_1 ⋯ d_r) ≤ log ‖T‖₂（相加相乗平均と、アダマールの不等式）
-- 操作：クリック / ← → マスを選ぶ　↑ ↓ 成分を 1 ずつ変える　1〜4 例を選ぶ　N 種つきの乱数で新しい行列　S 画面を保存（SVG）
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

presets8 :: [[[Int]]]                         -- ★ 例
presets8 = [[[12]], [[1, 1], [1, 4]], [[2, 4, 4], [-6, 6, 12], [10, -4, -16]], [[6, 0], [0, 6]]]

emax8 :: Int
emax8 = 99                                    -- ★ 成分の上限

-- 台帳：単因子、ランク、素数ごとの節約 (p, 節約)、その合計、まん中の量、大きさ
data Ledger = Ledger { lDivs :: [Integer], lR :: !Int, lRows :: [(Int, Double)], lTot, lMid, lSize :: !Double }

data World = World
  { wMat  :: [[Int]]                          -- 整数行列 T
  , wSel  :: !Int                             -- 選んでいるマス（i·n + j）
  , wInfo :: Maybe Ledger                     -- ゼロ行列なら Nothing
  , wSeed :: !Int
  , wTest :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "91-08 Tensor ledger" world0)
  { skBack  = col paper
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = setMat8 [[12]] (World [] 0 Nothing 1 [])

-- 台帳を作る。ゼロ行列（ランク 0）なら Nothing
ledgerInfo :: Mat -> Maybe Ledger
ledgerInfo m =
  let dv = snfDivs (snfRun m)
      r = length dv
      rows = [ (p, savingAt dv p) | p <- savingPrimes dv ]
  in if r == 0 then Nothing
     else Just (Ledger dv r rows (sumOf (map snd rows)) (bigLn (product dv) / i2d r) (frobLog m))

setMat8 :: [[Int]] -> World -> World
setMat8 m w = w { wMat = m, wSel = 0, wInfo = ledgerInfo (matBig m) }

draw :: Env -> World -> Picture
draw env w = view env
  ( [ paperBg env
    , hudTitle env "Tensor ledger: savings at all primes <= ordinary size" "Click or Left/Right: choose a cell    Up/Down: change it    1-4: examples    N: new matrix    S: save" ["[claimed]", "[classical]", "[reading]"]
    , note "integer matrix T (legs at distance 1)" 56 128 ink 15
    , drawMatrix (map (map showI) (wMat w)) mx my cw ch 24 (\i j -> if i * n + j == wSel w then Just goldc else Nothing) inkAll ]
  ++ (case wInfo w of
        Nothing -> [ note "The zero matrix cannot go in the ledger (rank 0). Change an entry." 420 200 redc 16 ]
        Just lg -> body lg)
  ++ [ drawSelfTest env (wTest w) ] )
  where
    n = length (wMat w)
    cw = 78
    ch = 58
    mx = 80
    my = 150
    body lg =
      let y = my + i2f n * ch + 36
          bx = 470
          by = 150
          sc = min 160 (720 / f2 (maxL [lSize lg, lMid lg, lTot lg, 0.5]))
          ws = [ f2 s * sc | (_, s) <- lRows lg ]
          xs = scanl (+) bx ws
          xx = lastOr bx xs
          okLed = lTot lg <= lMid lg + 1e-12 && lMid lg <= lSize lg + 1e-12
          eq = abs (lTot lg - lSize lg) < 1e-9
          ty = 420
      in [ note ("divisors: " ++ joinWith " | " (map bStr (lDivs lg)) ++ "    rank r = " ++ show (lR lg) ++ "    H(T) = log r = " ++ fmtN (log (i2d (lR lg))) 4) 56 y ink 15
         , note ("||T||2 = sqrt " ++ bStr (sum [ toInteger v * toInteger v | r <- wMat w, v <- r ])) 56 (y + 26) ink 15
         , note "saving (per prime)" bx (by - 8) ink 14 ]
         ++ concat [ Color (col (pcol k)) (rectTL x0 by wd 34) : [ noteC ("p = " ++ show p) (x0 + wd / 2) (by + 17) whitec 14 | wd > 62 ]
                   | (k, (p, _), x0, wd) <- zip4' [0 ..] (lRows lg) xs ws ]
         ++ [ note "(no saving at any prime: all divisors are 1)" (bx + 6) (by + 22) dimc 14 | null (lRows lg) ]
         ++ [ Color (col ink) (lineW 1.5 (bx, by - 4) (bx, by + 190))
            , note ("sum_p (H - P_p) = " ++ fmtN (lTot lg) 4) (xx + 10) (by + 22) ink 15
            , note "middle quantity" bx (by + 64) ink 14
            , Color (col dimc) (rectTL bx (by + 72) (f2 (lMid lg) * sc) 34)
            , note ("(1/r) log(d_1...d_r) = " ++ fmtN (lMid lg) 4) (bx + f2 (lMid lg) * sc + 10) (by + 94) ink 15
            , note "size" bx (by + 136) ink 14
            , Color (col ink) (rectTL bx (by + 144) (f2 (lSize lg) * sc) 34)
            , note ("log ||T||2 = " ++ fmtN (lSize lg) 4) (bx + f2 (lSize lg) * sc + 10) (by + 166) ink 15
            , note (if okLed then (if eq then "OK equality: total saving = size (the ordinary product formula)" else "OK total saving <= middle <= size (gap " ++ fmtN (lSize lg - lTot lg) 4 ++ ")") else "x")
                   bx (by + 214) (if okLed then greenc else redc) 17
            , panelBox 40 ty 1210 190
            , note "Details (primes with nonzero saving = primes dividing the largest divisor)" 56 (ty + 26) ink 15 ]
         ++ concat [ [ note ("p = " ++ show p ++ ": a_i = (" ++ joinWith ", " (map show (spExps sp)) ++ ")") x yy (pcol k) 15
                     , note ("saving " ++ fmtN s 4 ++ " = " ++ fmtN (spCommon sp) 3 ++ " + hidden " ++ fmtN (spHidden sp) 3) x (yy + 22) dimc 14 ]
                   | (k, (p, s)) <- zip [0 :: Int ..] (take 8 (lRows lg)), let sp = savingSplit (lDivs lg) p
                   , let x = 56 + i2f (k `mod` 4) * 300, let yy = ty + 56 + i2f (k `div` 4) * 66 ]
         ++ [ note ("... and " ++ show (length (lRows lg) - 8) ++ " more primes") 56 (ty + 180) dimc 14 | length (lRows lg) > 8 ]
         ++ [ panelBox 30 640 1220 124
            , note "1 x 1 (just an integer n): the saving is v_p(n) log p and the total is log |n|. Equality: the product formula of 01." 46 666 ink 14
            , note "A matrix with 2 legs apart: usually strict. Per prime the saving is at most (mean of a) log p, and minors are bounded by size." 46 690 ink 14
            , note "The Dec 2026 preprint claims the same kind of inequality for general tensors with legs anywhere; there P is not computable," 46 714 redc 14
            , note "its existence is said to be shown (unrefereed; the general framework is not in the Lean-checked scope). Checked here: matrices only." 46 738 redc 14 ]

zip4' :: [a] -> [b] -> [c] -> [d] -> [(a, b, c, d)]
zip4' (a : as) (b : bs) (c : cs) (d : ds) = (a, b, c, d) : zip4' as bs cs ds
zip4' _ _ _ _ = []

-- 大きさ 2〜(k+1) の、成分 −9〜9 の行列（N では k = 2、自己テストでは k = 3）
randomMatK :: Int -> R [[Int]]
randomMatK k = do
  n <- fmap (2 +) (rndInt k)
  replicateR n (replicateR n (rndBetween (-9) 9))

event :: Env -> Event -> World -> IO World
event env ev w = case clickAt env ev of
  Just (mx, my) -> pure (foldl' (\ww (i, j) -> if inBox mx my (80 + i2f j * 78) (150 + i2f i * 58) 78 58 then ww { wSel = i * n + j } else ww) w [ (i, j) | i <- [0 .. n - 1], j <- [0 .. n - 1] ])
  Nothing -> case keyOf ev of
    KRight -> pure w { wSel = (wSel w + 1) `mod` (n * n) }
    KLeft -> pure w { wSel = (wSel w + n * n - 1) `mod` (n * n) }
    KUp -> pure (bump 1)
    KDown -> pure (bump (-1))
    KChar c | c >= '1' && c <= '4' -> pure (setMat8 (at' presets8 (fromEnum c - fromEnum '1') [[1]]) w)
            | c == 'n' || c == 'N' -> pure (setMat8 (withSeed (880 + wSeed w) (randomMatK 2)) w { wSeed = wSeed w + 1 })
    k | isSaveKey k -> saveSvg "tensor_ledger" env (draw env w) >> pure w
    _ -> pure w
  where
    n = length (wMat w)
    i0 = wSel w `div` n
    j0 = wSel w `mod` n
    bump d = let m = [ [ if i == i0 && j == j0 then clampI (v + d) (negate emax8) emax8 else v | (j, v) <- zip [0 ..] r ] | (i, r) <- zip [0 ..] (wMat w) ]
             in w { wMat = m, wInfo = ledgerInfo (matBig m) }

-- ---------- やってみよう ----------
-- 1. 例 1（12）で ↑ ↓ を押し、等号がいつも成り立つことを見よう。素数（13 など）のときの棒は？
-- 2. 例 2（U）の右下の 4 を 5, 6, 7 と変えると、節約が出る素数はどう変わる？（行列式 = 右下 − 1）
-- 3. 例 4（6 × 単位行列）は、節約の合計 = まん中の量になる。大きさとの差はどこから来る？
-- 4. 節約の合計が大きさに近い 2 × 2 の行列を探そう。等号になるのはどんなとき？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let ints = [ (n, ledgerInfo (matBig [[n]])) | n <- [1 .. 300] ]
      worst = maxL (0 : [ abs (lTot l - log (i2d n)) | (n, Just l) <- ints ])
      okInt = and [ maybe False (\l -> near (lTot l) (lSize l) 1e-9 && near (lSize l) (log (i2d n)) 1e-9) ml | (n, ml) <- ints ]
      l12 = ledgerInfo (matBig [[12]])
      ok12 = case l12 of
        Just l -> case lRows l of
          [(_, s2), (_, s3)] -> near s2 (2 * log 2) 1e-12 && near s3 (log 3) 1e-12
          _ -> False
        Nothing -> False
      okU = case ledgerInfo (matBig [[1, 1], [1, 4]]) of
        Just l -> case lRows l of
          [(3, _)] -> near (lTot l) (log 1.5) 1e-12 && near (lSize l) (0.5 * log 19) 1e-12
          _ -> False
        Nothing -> False
      -- 種つきの行列：t < 230 かつ 使った数 < 200 のあいだ（ゼロ行列は飛ばす）
      gen t used acc
        | t >= (230 :: Int) || used >= (200 :: Int) = pure (reverse acc)
        | otherwise = do
            m0 <- randomMatK 3
            let m = if t `mod` 5 == 0 then take (length m0 - 1) m0 ++ [map (3 *) (headOr [] m0)] else m0
            case ledgerInfo (matBig m) of
              Nothing -> gen (t + 1) used acc
              Just l -> gen (t + 1) (used + 1) (l : acc)
      ls = withSeed 91 (gen 0 0 [])
      used = length ls
      okLed = all (\l -> lTot l <= lSize l + 1e-12) ls
      okMid = all (\l -> lTot l <= lMid l + 1e-12 && lMid l <= lSize l + 1e-12) ls
      withSaving = length (filter (\l -> lTot l > 1e-9) ls)
      minGap = minL [ lSize l - lTot l | l <- ls ]
      isNull = case ledgerInfo (matBig [[0, 0], [0, 0]]) of { Nothing -> True; Just _ -> False }
  in [ ("整数 n = 1〜300（1 × 1 の行列）：節約の合計 = log n = 大きさ（等号。誤差 " ++ toExpN 1 worst ++ "）", okInt)
     , ("12：p = 2 の節約 2·log 2、p = 3 の節約 log 3", ok12)
     , ("U（p = 3）：節約の合計 = log(3/2)、大きさ = (1/2)·log 19（誤差 1e-12 以内）", okU)
     , ("種つきの整数行列 200 個（2×2〜4×4、ランク落ちもふくむ）：Σ_p 節約 ≤ log ‖T‖₂（節約が正のもの " ++ show withSaving ++ " 個）", okLed && used == 200 && withSaving > 120)
     , ("その理由の 2 段：Σ 節約 ≤ (1/r)·log(d_1 ⋯ d_r) ≤ log ‖T‖₂（いちばん小さい差 " ++ fmtN minGap 3 ++ "）", okMid)
     , ("ゼロ行列は対象外として null を返す", isNull) ]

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

-- ---- 整数行列（Integer の 2 次元リスト）とスミス標準形
type Mat = [[Integer]]

matBig :: [[Int]] -> Mat
matBig = map (map fromIntegral)

matEye :: Int -> Mat
matEye n = [[if i == j then 1 else 0 | j <- [0 .. n - 1]] | i <- [0 .. n - 1]]

matMul :: Mat -> Mat -> Mat
matMul a b = let bt = transposeM b in [[sum (zipWith (*) r c) | c <- bt] | r <- a]

transposeM :: [[a]] -> [[a]]
transposeM m = case m of
  [] -> []
  ([] : _) -> []
  _ -> map (headOr (error "transposeM")) m : transposeM (map (drop 1) m)

matAt :: Mat -> Int -> Int -> Integer
matAt m i j = at' (at' m i []) j 0

-- 行列式（割り算が必ず割り切れる消去法：バレイスの方法）
matDet :: Mat -> Integer
matDet m0 = go m0 1 1
  where
    go m sign prev = case m of
      [] -> 1
      [[v]] -> sign * v
      (r0 : rest) ->
        let piv = headOr 0 r0
        in if piv == 0
             then case break (\r -> headOr 0 r /= 0) rest of
                    (_, []) -> 0
                    (before, r1 : after) -> go (r1 : before ++ r0 : after) (negate sign) prev
             else let rest' = [ [ (x * piv - headOr 0 r * y) `quot` prev | (x, y) <- zip (drop 1 r) (drop 1 r0) ] | r <- rest ]
                  in go rest' sign piv

-- スミス標準形の 1 手：説明、そのときの行列、種類（0 なし・1 行・2 列）、変わった番号 i、使った番号 j
data Step = Step { stDesc :: String, stA :: Mat, stKind :: !Int, stI, stJ :: !Int }

-- 結果：U·M·V = D、divs = 0 でない単因子、steps = 途中の手
data Snf = Snf { snfD, snfU, snfV :: Mat, snfDivs :: [Integer], snfSteps :: [Step] }

data SS = SS { sA, sU, sV :: Mat, sSteps :: [Step] }   -- 計算の途中（steps は新しい順）

snfRun :: Mat -> Snf
snfRun m0 =
  let nr = length m0
      nc = length (headOr [] m0)
      rec desc kind i j s = s { sSteps = Step desc (sA s) kind i j : sSteps s }
      swapL i j xs = [ if k == i then at' xs j [] else if k == j then at' xs i [] else x | (k, x) <- zip [0 ..] xs ]
      swapC i j = map (\r -> [ if k == i then at' r j 0 else if k == j then at' r i 0 else x | (k, x) <- zip [0 ..] r ])
      addRow i j q xs = let rj = at' xs j [] in [ if k == i then zipWith (\a b -> a + q * b) x rj else x | (k, x) <- zip [0 ..] xs ]
      addCol i j q = map (\r -> let vj = at' r j 0 in [ if k == i then x + q * vj else x | (k, x) <- zip [0 ..] r ])
      rowSwap i j s = rec ("swap rows " ++ show (i + 1) ++ " and " ++ show (j + 1)) 1 i j s { sA = swapL i j (sA s), sU = swapL i j (sU s) }
      colSwap i j s = rec ("swap columns " ++ show (i + 1) ++ " and " ++ show (j + 1)) 2 i j s { sA = swapC i j (sA s), sV = swapC i j (sV s) }
      rowAdd i j q s = rec ("row " ++ show (i + 1) ++ " += " ++ bStr q ++ " x row " ++ show (j + 1)) 1 i j s { sA = addRow i j q (sA s), sU = addRow i j q (sU s) }
      colAdd i j q s = rec ("column " ++ show (i + 1) ++ " += " ++ bStr q ++ " x column " ++ show (j + 1)) 2 i j s { sA = addCol i j q (sA s), sV = addCol i j q (sV s) }
      a s i j = matAt (sA s) i j
      -- 1 回の「左上に運んで消す」。Left = 残りが全部 0、Right (続けるか, 状態)
      sweep t s0 =
        let cands = [ (i, j) | i <- [t .. nr - 1], j <- [t .. nc - 1], a s0 i j /= 0 ]
            best = foldl' (\b (i, j) -> case b of
                                          Nothing -> Just (i, j)
                                          Just (bi, bj) -> if abs (a s0 i j) < abs (a s0 bi bj) then Just (i, j) else b) Nothing cands
        in case best of
             Nothing -> Left s0
             Just (bi, bj) ->
               let s1 = if bi /= t then rowSwap t bi s0 else s0
                   s2 = if bj /= t then colSwap t bj s1 else s1
                   s3 = foldl' (\s i -> if a s i t /= 0 then rowAdd i t (negate (a s i t `quot` a s t t)) s else s) s2 [t + 1 .. nr - 1]
                   s4 = foldl' (\s j -> if a s t j /= 0 then colAdd j t (negate (a s t j `quot` a s t t)) s else s) s3 [t + 1 .. nc - 1]
                   clean = all (\i -> a s4 i t == 0) [t + 1 .. nr - 1] && all (\j -> a s4 t j == 0) [t + 1 .. nc - 1]
                   bads = [ i | i <- [t + 1 .. nr - 1], any (\j -> a s4 i j `rem` a s4 t t /= 0) [t + 1 .. nc - 1] ]
               in if not clean then Right (True, s4)
                  else case bads of
                         [] -> Right (False, s4)
                         (bad : _) -> Right (True, rowAdd t bad 1 s4)
      loopT t s
        | t >= min nr nc = s
        | otherwise =
            let go g st = if g >= 500 then Right st else case sweep t st of
                            Left st' -> Left st'
                            Right (True, st') -> go (g + 1) st'
                            Right (False, st') -> Right st'
            in case go (0 :: Int) s of
                 Left st -> st
                 Right st ->
                   let st' = if a st t t < 0
                               then rec ("change the sign of row " ++ show (t + 1)) 1 t t st { sA = negRow t (sA st), sU = negRow t (sU st) }
                               else st
                   in loopT (t + 1) st'
      negRow t xs = [ if k == t then map negate x else x | (k, x) <- zip [0 ..] xs ]
      s0 = rec "the starting matrix" 0 (-1) (-1) (SS m0 (matEye nr) (matEye nc) [])
      sf = loopT 0 s0
      divs = [ v | i <- [0 .. min nr nc - 1], let v = matAt (sA sf) i i, v /= 0 ]
  in Snf (sA sf) (sU sf) (sV sf) divs (reverse (sSteps sf))

modInv :: Integer -> Integer -> Integer       -- p は素数
modInv a p = powMod (a `mod` p) (p - 2)
  where powMod b e = if e == 0 then 1 else let h = powMod (b * b `mod` p) (e `div` 2) in if odd e then h * b `mod` p else h

-- p を法としたランク（F_p での消去法）
rankModP :: Mat -> Integer -> Int
rankModP m0 p = go (map (map (`mod` p)) m0) (length (headOr [] m0)) 0
  where
    go rows nc c = case rows of
      [] -> 0
      _ | c >= nc -> 0
      _ -> case break (\r -> at' r c 0 /= 0) rows of
             (_, []) -> go rows nc (c + 1)
             (before, pr : after) ->
               let inv = modInv (at' pr c 0) p
                   elim r = let f = at' r c 0 in if f == 0 then r else let ff = (f * inv) `mod` p in zipWith (\x y -> (x - ff * y) `mod` p) r pr
               in 1 + go (map elim (before ++ after)) nc (c + 1)

-- ふつうの（有理数での）ランク：分数を使わない消去法
rankQ :: Mat -> Int
rankQ m0 = go m0 (length (headOr [] m0)) 0
  where
    go rows nc c = case rows of
      [] -> 0
      _ | c >= nc -> 0
      _ -> case break (\r -> at' r c 0 /= 0) rows of
             (_, []) -> go rows nc (c + 1)
             (before, pr : after) ->
               let g = at' pr c 0
                   elim r = let f = at' r c 0 in if f == 0 then r else
                              let r1 = zipWith (\x y -> x * g - f * y) r pr
                                  gg = foldl' gcd 0 r1
                              in if gg > 1 then map (`quot` gg) r1 else r1
               in 1 + go (map elim (before ++ after)) nc (c + 1)

-- 単因子が dlist になる n × n の整数行列：対角行列に、整数の逆をもつ操作を mixes 回（乱数を使う）
plantedMatrix :: Int -> [Int] -> Int -> R Mat
plantedMatrix n dlist mixes = foldlR step [[if i == j then fromIntegral (at' dlist i 1) else 0 | j <- [0 .. n - 1]] | i <- [0 .. n - 1]] [1 .. mixes]
  where
    step m _ = do
      i <- rndInt n
      j0 <- rndInt (n - 1)
      q <- rndBetween (-2) 2
      u <- rnd
      let j = if j0 >= i then j0 + 1 else j0
          qq = fromIntegral q
          byRow = u < 0.5
          rj = at' m j []
      pure (if byRow then [ if k == i then zipWith (\a b -> a + qq * b) r rj else r | (k, r) <- zip [0 ..] m ]
            else map (\r -> let vj = at' r j 0 in [ if k == i then x + qq * vj else x | (k, x) <- zip [0 ..] r ]) m)

-- 行列を描く（成分は文字列）。hi i j = うすく塗る色、inkOf i j = 文字の色、sz = 文字の大きさ
drawMatrix :: [[String]] -> Float -> Float -> Float -> Float -> Float -> (Int -> Int -> Maybe RGB) -> (Int -> Int -> RGB) -> Picture
drawMatrix m x y cw ch sz hi inkOf =
  let nr = i2f (length m)
      nc = i2f (length (headOr [] m))
      xr = x + nc * cw
      br = Color (col ink) (Pictures
             [ thickPath 2 [(x - 6, y - 4), (x - 12, y - 4), (x - 12, y + nr * ch + 4), (x - 6, y + nr * ch + 4)]
             , thickPath 2 [(xr + 6, y - 4), (xr + 12, y - 4), (xr + 12, y + nr * ch + 4), (xr + 6, y + nr * ch + 4)] ])
      cells = [ Pictures [ maybe Blank (\c -> Color (colA 60 c) (rectTL (x + i2f j * cw + 2) (y + i2f i * ch + 2) (cw - 4) (ch - 4))) (hi i j)
                         , sayM s (x + i2f j * cw + cw / 2) (y + i2f i * ch + ch / 2) (max 14 (min sz ((cw * 1.4) / max 1 (i2f (length s))))) (col (inkOf i j)) ]
              | (i, row) <- zip [0 ..] m, (j, s) <- zip [0 ..] row ]
  in Pictures (br : cells)

matStr :: Mat -> [[String]]
matStr = map (map bStr)

noHi :: Int -> Int -> Maybe RGB
noHi _ _ = Nothing

inkAll :: Int -> Int -> RGB
inkAll _ _ = ink

-- ---- 測り方の道具（値が決まる場合だけ：足が 2 本の整数行列）
-- H = 足の距離 × log(ランク)。p での測り方 P = 距離 a × log Σ p^(−a_i / a)（a_i = 単因子の p 進付値）。J = log(p を法としたランク)
pAdicExps :: [Integer] -> Int -> [Int]
pAdicExps divs p = map (\d -> vpOf d (fromIntegral p)) divs

measH :: Int -> Double -> Double
measH r a = a * log (i2d r)

measP :: [Int] -> Int -> Double -> Double
measP exps p a = a * log (sumOf [ i2d p ** (negate (i2d e) / a) | e <- exps ])

savingAt :: [Integer] -> Int -> Double         -- 節約 H − P（距離 1）
savingAt divs p = let ex = pAdicExps divs p in measH (length ex) 1 - measP ex p 1

-- 節約 = 全成分が p^amin で割れる分 common + 隠れた分 hidden（0 以上 log r 以下）
data Split = Split { spCommon, spHidden :: !Double, spExps :: [Int] }

savingSplit :: [Integer] -> Int -> Split
savingSplit divs p =
  let ex = pAdicExps divs p
      amin = if null ex then 0 else minimum ex
      s = sumOf [ i2d p ** negate (i2d (e - amin)) | e <- ex ]
  in Split (i2d amin * log (i2d p)) (log (i2d (length ex) / s)) ex

-- 節約が 0 でない素数 = いちばん大きい単因子を割る素数
savingPrimes :: [Integer] -> [Int]
savingPrimes divs = if null divs then [] else map (fromIntegral . fst) (factorBig (last divs))

frobLog :: Mat -> Double                      -- log ‖T‖₂（成分の 2 乗の和の平方根の log）
frobLog m = 0.5 * bigLn (sum [ v * v | r <- m, v <- r ])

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
