-- ============================================
-- 11 テンソルを測るものさし 【古典】
-- テンソルに数を対応させる関数 f のうち、(1) 制限で増えない、(2) テンソル積で掛け算、(3) 直和で足し算、(4) D(N) で N、
-- の 4 つをみたすものを「スペクトル点」と呼ぶ（シュトラッセンの漸近スペクトル、1988）。テンソルを測る「ものさし」にあたる。
-- 3 つの切り口のランクは、その例になっている（この 3 本は計算できる）。
-- S から T を制限で作れるなら、どのものさしでも f(S) ≥ f(T)。だから 1 本でも f(S) < f(T) なら「作れない」と分かる。
-- ものさしは他にもある。この 3 本だけでは足りず、3 本とも S ≥ T でも、作れるとはかぎらない。
-- 操作：← → S を選ぶ　↑ ↓ T を選ぶ　N 乱数のテンソルを作り直す
-- ============================================
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Exception (evaluate)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl', sortBy, transpose)
import Data.Ord (comparing)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32, Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import Data.Ratio (numerator, denominator)

maxBar :: Int
maxBar = 9                                    -- ★ 棒グラフの上限

data World = World
  { wS, wT  :: !Int                           -- 選んだ S と T の番号
  , wSeed   :: !Int
  , wZoo    :: [(String, Ten Integer)]        -- くらべるテンソルの一覧
  , wAll    :: [[Int]]                        -- 一覧の全部の切り口のランク
  , wFk     :: Maybe [Int]                    -- S ⊗ T の切り口のランク（大きすぎるときは Nothing）
  , wFp     :: [Int] }                        -- S ⊕ T の切り口のランク

main :: IO ()
main = runSketch (sketch "89-11 Spectral points" world0)
  { skBack  = col paperC
  , skStart = \_ -> do
      printSelfTest selfTest
      _ <- evaluate (length (concat (wAll world0)) + length (wFp world0))
      pure world0
  , skStep  = \_ _ w -> pure w
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = newZoo (World 0 2 4 [] [] Nothing [])

-- くらべるテンソルの一覧
makeZoo :: Int -> [(String, Ten Integer)]
makeZoo seed =
  let (r2, r3) = withSeed seed $ do
        a <- tNewR [2, 2, 2] (\_ -> toInteger <$> rndInt 2)
        b <- tNewR [3, 3, 3] (\_ -> rndSmall 1)
        pure (a, b)
  in [("D(2)", tShared 2), ("D(3)", tShared 3), ("W", tWTensor), ("<2,2,2>", tMatMul 2), ("wire a-b (N = 3)", tWire 3), ("random 2 x 2 x 2", r2), ("random 3 x 3 x 3", r3)]

newZoo :: World -> World
newZoo w = let z = makeZoo (wSeed w) in remember w { wZoo = z, wAll = map (flatRanks . snd) z }

-- 重い計算は、選び直したときだけ
remember :: World -> World
remember w =
  let s = zooT w (wS w)
      t = zooT w (wT w)
      big = headOr 0 (tSh s) * headOr 0 (tSh t) <= 16
  in w { wFk = if big then Just (flatRanks (tKron s t)) else Nothing, wFp = flatRanks (tSum s t) }

zooT :: World -> Int -> Ten Integer
zooT w i = snd (at' (wZoo w) i ("", tShared 1))

zooN :: World -> Int -> String
zooN w i = fst (at' (wZoo w) i ("", tShared 1))

-- 3 本のものさしで分かること：S のほうが小さい足の番号
verdict11 :: [Int] -> [Int] -> [Int]
verdict11 fs ft = [ a | (a, x, y) <- zip3 [0 ..] fs ft, x < y ]

draw :: Env -> World -> Picture
draw env w = view env
  ( [ paperBg env
    , hudTitle env "Rulers for tensors: monotone, multiplicative, additive" "Left/Right choose S   Up/Down choose T   N new random tensors" "[classical]"
    -- 左：一覧
    , panelBox 30 100 330 640
    , note "Tensor" 50 130 ink 14, note "f_a f_b f_c" 240 130 dimc 14 ]
  ++ concat [ [ if q == wS w then Color (colA 40 verm) (rectTL 40 (y - 20) 310 28) else Blank
              , if q == wT w then Color (col teal) (frameTL 2 40 (y - 20) 310 28) else Blank
              , note ((if q == wS w then "S " else if q == wT w then "T " else "   ") ++ nmq) 50 y ink 14
              , note (joinWith "   " (map show f)) 246 y ink 15 ]
            | (q, (nmq, _), f) <- zip3 [0 ..] (wZoo w) (wAll w), let y = 164 + i2f q * 34 ]
  ++ [ note "f_a = rank of the cut at leg a" 50 430 dimc 14, note "(same for f_b, f_c)" 50 450 dimc 14
     , note "The 4 rules of a ruler" 50 500 ink 14
     , note "1. never grows by restriction (03)" 50 526 dimc 14, note "2. multiplies for S (x) T (04)" 50 548 dimc 14
     , note "3. adds for S (+) T (04)" 50 570 dimc 14, note "4. gives N for D(N) (05)" 50 592 dimc 14
     , note "Tensor rank itself fails rule 2" 50 640 dimc 14, note "(products: 'at most' x -> 10)." 50 660 dimc 14, note "So rank is not a ruler." 50 680 dimc 14
    -- 中央：棒グラフ
     , panelBox 390 100 420 390
     , note ("S = " ++ zooN w (wS w) ++ " (red), T = " ++ zooN w (wT w) ++ " (teal)") 410 130 ink 14 ]
  ++ concat [ [ Color (colA 170 verm) (rectTL x (by - hs) bw hs)
              , Color (col teal) (frameTL 3 (x + bw + 6) (by - ht) bw ht)
              , noteC (show a1) (x + bw / 2) (by - hs - 12) verm 15
              , noteC (show b1) (x + bw * 1.5 + 6) (by - ht - 12) teal 15
              , noteC (nm !! a) (x + bw + 3) (by + 18) ink 14
              , noteC (if a1 >= b1 then "S >= T" else "S < T") (x + bw + 3) (by + 42) (if a1 >= b1 then dimc else badc) 14 ]
            | (a, a1, b1) <- zip3 [0 .. 2] fs ft
            , let x = bx + i2f a * 130; hs = i2f (min a1 maxBar) * unit; ht = i2f (min b1 maxBar) * unit ]
  -- 判定
  ++ [ panelBox 390 510 420 230, note "Can T be made from S by restriction?" 410 540 ink 15 ]
  ++ (if not (null bad) then
        [ note "Impossible" 410 580 badc 24
        , note ("Reason: S is smaller on " ++ joinWith ", " (map (nm !!) bad) ++ ".") 410 612 ink 14
        , note "Rulers never increase under restriction," 410 634 dimc 14
        , note "so the smaller cannot make the bigger." 410 654 dimc 14 ]
      else if wS w == wT w then [ note "Possible (the same tensor)" 410 580 okc 24 ]
      else [ note "These 3 rulers cannot decide" 410 580 gold 22
           , note "All 3 say S >= T. But there are more rulers," 410 612 dimc 14
           , note "so these 3 alone cannot say 'possible'." 410 634 dimc 14 ]
           ++ (if wS w == 0 && wT w == 2 then [ note "[classical] W cannot be made from D(2) (D(2) only" 410 668 verm 14, note "gives rank <= 2 tensors; W has rank 3)" 410 688 verm 14 ] else []))
  -- 右：積と直和
  ++ [ panelBox (px - 20) 100 420 640
     , note "Build S (x) T and S (+) T and measure" px 130 ink 15
     , note ("tensor product S (x) T (" ++ joinWith " x " (map show (zipWith (*) (tSh s) (tSh t))) ++ ")") px 172 plum 14 ]
  ++ [ note (nm !! a ++ ": " ++ show a1 ++ " x " ++ show b1 ++ " = " ++ show (a1 * b1) ++ "   measured " ++ maybe "-" (\fk -> show (at' fk a 0) ++ (if at' fk a 0 == a1 * b1 then "  OK" else "  x")) (wFk w)) px (202 + i2f a * 28) ink 14
     | (a, a1, b1) <- zip3 [0 .. 2] fs ft ]
  ++ [ note ("direct sum S (+) T (" ++ joinWith " x " (map show (zipWith (+) (tSh s) (tSh t))) ++ ")") px 316 plum 14 ]
  ++ [ note (nm !! a ++ ": " ++ show a1 ++ " + " ++ show b1 ++ " = " ++ show (a1 + b1) ++ "   measured " ++ show (at' (wFp w) a 0) ++ (if at' (wFp w) a 0 == a1 + b1 then "  OK" else "  x")) px (346 + i2f a * 28) ink 14
     | (a, a1, b1) <- zip3 [0 .. 2] fs ft ]
  ++ [ note "Why rulers matter" px 470 ink 15
     , note "Big questions like 'can n copies of T" px 498 dimc 14
     , note "be made from D(N)?' (omega in 10)" px 520 dimc 14
     , note "become 'compare with all rulers'." px 542 dimc 14
     , note "[classical] But 3 cut ranks are not enough." px 574 dimc 14
     , note "Next series: give the legs positions" px 606 dimc 14
     , note "and read how new rulers are built." px 628 dimc 14
     , note ("seed " ++ show (wSeed w)) px 722 dimc 14
     , drawSelfTest env selfTest ] )
  where
    s = zooT w (wS w)
    t = zooT w (wT w)
    fs = at' (wAll w) (wS w) []
    ft = at' (wAll w) (wT w) []
    nm = ["f_a", "f_b", "f_c"]
    bx = 420
    by = 420
    bw = 46
    unit = 30
    bad = verdict11 fs ft
    px = 860

event :: Env -> Event -> World -> IO World
event _ ev w = case ev of
  EventKey (SpecialKey KeyRight) Down _ _ -> pure (remember w { wS = (wS w + 1) `mod` n })
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure (remember w { wS = (wS w + n - 1) `mod` n })
  EventKey (SpecialKey KeyDown) Down _ _ -> pure (remember w { wT = (wT w + 1) `mod` n })
  EventKey (SpecialKey KeyUp) Down _ _ -> pure (remember w { wT = (wT w + n - 1) `mod` n })
  EventKey (Char c) Down _ _
    | c == 'n' || c == 'N' -> pure (newZoo w { wSeed = wSeed w + 1 })
  _ -> pure w
  where n = max 1 (length (wZoo w))

-- ---------- やってみよう ----------
-- 1. S = D(2)、T = D(3) にしよう。「作れない」と出る。逆（S = D(3)、T = D(2)）はどう？ 実際に作る写像を考えよう
-- 2. S = ⟨2,2,2⟩、T = D(3)：3 本とも 4 ≥ 3 なので、この 3 本では決められない
-- 3. S = D(2)、T = W：3 本とも 2 = 2 なのに作れない。切り口のランクでは見えないちがいがある
-- 4. 右の「測った値」は、本当にテンソル積・直和を作って数えている。全部 OK になることを確かめよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let z = map snd (makeZoo 4)
      prs = [ (a, b) | a <- z, b <- z ]
      okS = and [ flatRanks (tSum a b) == zipWith (+) (flatRanks a) (flatRanks b) | (a, b) <- prs ]
      kprs = [ (a, b) | (a, b) <- prs, headOr 0 (tSh a) * headOr 0 (tSh b) <= 9 ]
      okK = and [ flatRanks (tKron a b) == zipWith (*) (flatRanks a) (flatRanks b) | (a, b) <- kprs ]
      nS = length prs
      nK = length kprs
      okR = withSeed 1111 (foldlR (\ok tt -> do
              let t = at' z (tt `mod` length z) (tShared 1)
              a <- rndInt 3
              r <- rndInt 3
              m <- rndMat (1 + r) (tSh t !! a) 2
              let f0 = flatRanks t
                  f1 = flatRanks (tApplyLeg t a m)
              pure (ok && and (zipWith (<=) f1 f0))) True [0 .. 19 :: Int])
      proj = [[1, 0, 0], [0, 1, 0]]
      d2 = tApplyLeg (tApplyLeg (tApplyLeg (tShared 3) 0 proj) 1 proj) 2 proj
  in [ ("直和で足し算：一覧の全部の組 " ++ show nS ++ " 通りで、3 本とも f(S ⊕ T) = f(S) + f(T)", okS && nS == 49)
     , ("テンソル積で掛け算：" ++ show nK ++ " 通りの組で、3 本とも f(S ⊗ T) = f(S) × f(T)", okK && nK >= 20)
     , ("制限で増えない：一覧のテンソルの 1 本の足に乱数の行列をかけても、3 本とも増えない（20 回）", okR)
     , ("D(N) では 3 本とも N（N = 2, 3, 4, 5）", and [ flatRanks (tShared nn) == [nn, nn, nn] | nn <- [2 .. 5] ])
     , ("D(3) の 3 本の足に「最初の 2 つだけ残す」写像をかけると D(2) になる（制限の実例）", tEq d2 (tShared 2))
     , ("D(2) と W は 3 本のものさしが同じ (2, 2, 2) → 判定は「決められない」。(2,2,2) と (3,3,3) なら 3 本とも「作れない」", flatRanks (tShared 2) == flatRanks tWTensor && null (verdict11 [2, 2, 2] [2, 2, 2]) && length (verdict11 [2, 2, 2] [3, 3, 3]) == 3) ]

-- ==================================================
-- ここから下は「テンソルの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 行列とテンソルの成分は Integer（いくらでも大きな整数。p5.js 版の BigInt）で、ランクと行列式は誤差なしで計算する
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（方眼紙：紺のインク、朱色と青緑のしるし）
type RGB = (Float, Float, Float)

type Vec = U.Vector Double                    -- 数の列（画像・ベクトル）

paperC, ink, verm, teal, okc, badc, dimc, panelc, linec, gold, plum, hiC :: RGB
paperC = (246, 244, 236)                      -- 背景（方眼紙）
ink = (24, 40, 72)                            -- 文字（紺）
verm = (214, 69, 40)                          -- 朱色
teal = (22, 130, 132)                         -- 青緑
okc = (30, 126, 88)
badc = (196, 52, 40)
dimc = (104, 114, 132)
panelc = (255, 254, 250)
linec = (203, 212, 222)
gold = (198, 148, 30)
plum = (126, 74, 150)
hiC = (255, 226, 150)                         -- 光らせるマスの色

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- 0〜255 の小数を画素の 1 バイトに（p5.js の pixels と同じく、丸めてはさむ）
w8 :: Double -> Word8
w8 v = if isNaN v then 0 else fromIntegral (max 0 (min 255 (round v :: Int)))

-- 方眼紙の背景（20 px ごとの細い線、100 px ごとに少し濃く。p5.js 版の paperBg）
paperBg :: Env -> Picture
paperBg env = Pictures
  ( Color (col paperC) (rectTL 0 0 (envW env) (envH env))
  : [ Color (colA (if x `mod` 100 == 0 then 150 else 70) linec) (Line [(i2f x, 0), (i2f x, envH env)]) | x <- [0, 20 .. floor (envW env) - 1 :: Int] ]
  ++ [ Color (colA (if y `mod` 100 == 0 then 150 else 70) linec) (Line [(0, i2f y), (envW env, i2f y)]) | y <- [0, 20 .. floor (envH env) - 1 :: Int] ] )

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


-- 長さ n の標準正規分布の列（p5.js 版の randnVec）
randnVec :: Int -> R Vec
randnVec n = fmap (U.fromListN n) (replicateR n randn)

-- ---- 整数の行列の正確な計算（Integer。分数を出さない消去法）
type Mat = [[Integer]]                        -- 整数の行列（行のリスト）

-- 行列の i 行 j 列（なければ 0）
mAt :: Num a => [[a]] -> Int -> Int -> a
mAt m i j = at' (at' m i []) j 0

-- ランク = 消去法で残る段の数。割り算は必ず割り切れるので、誤差はゼロ（p5.js 版の rankExact）
rankExact :: Mat -> Int
rankExact m0 = go m0 0 1 0
  where
    ncol = case m0 of { (r : _) -> length r; [] -> 0 }
    go rows c prev rk
      | c >= ncol || null rows = rk
      | otherwise = case break (\r -> at' r c 0 /= 0) rows of
          (_, []) -> go rows (c + 1) prev rk
          (pre, p : post) ->
            let piv = at' p c 0
                rest = drop 1 pre ++ take 1 pre ++ post      -- JavaScript と同じ行の入れかえ
                upd r = let f = at' r c 0
                        in [ if j <= c then 0 else (v * piv - f * pv) `quot` prev | (j, v, pv) <- zip3 [0 :: Int ..] r p ]
            in go (map upd rest) (c + 1) piv (rk + 1)

-- 正方行列の行列式（p5.js 版の detBig）
detBig :: Mat -> Integer
detBig m0 = if null m0 then 1 else go m0 0 1 1
  where
    go rows c prev sgn = case rows of
      [] -> sgn * prev
      _ -> case break (\r -> at' r c 0 /= 0) rows of
        (_, []) -> 0
        (pre, p : post) ->
          let piv = at' p c 0
              rest = drop 1 pre ++ take 1 pre ++ post
              sgn' = if null pre then sgn else negate sgn
              upd r = let f = at' r c 0
                      in [ if j <= c then 0 else (v * piv - f * pv) `quot` prev | (j, v, pv) <- zip3 [0 :: Int ..] r p ]
          in go (map upd rest) (c + 1) piv sgn'

-- p で割った余りの世界（有限体 F_p）でのランク。p は小さい素数
rankModP :: Mat -> Integer -> Int
rankModP m0 p = go (map (map (`mod` p)) m0) 0 0
  where
    ncol = case m0 of { (r : _) -> length r; [] -> 0 }
    go rows c rk
      | c >= ncol || null rows = rk
      | otherwise = case break (\r -> at' r c 0 /= 0) rows of
          (_, []) -> go rows (c + 1) rk
          (pre, q : post) ->
            let inv = powMod (at' q c 0) (p - 2) p           -- フェルマーの小定理で逆数
                rest = drop 1 pre ++ take 1 pre ++ post
                upd r = let f = (at' r c 0 * inv) `mod` p
                        in if f == 0 then r else zipWith (\v qv -> (v - f * qv) `mod` p) r q
            in go (map upd rest) (c + 1) (rk + 1)

powMod :: Integer -> Integer -> Integer -> Integer
powMod b0 e0 p = go (b0 `mod` p) e0 1
  where go b e acc = if e <= 0 then acc else go (b * b `mod` p) (e `div` 2) (if odd e then acc * b `mod` p else acc)

matMul :: Num a => [[a]] -> [[a]] -> [[a]]
matMul a b = let bt = transposeL b in [ [ foldl' (+) 0 (zipWith (*) r c) | c <- bt ] | r <- a ]

transposeL :: [[a]] -> [[a]]
transposeL = transpose

matEq :: Eq a => [[a]] -> [[a]] -> Bool
matEq = (==)

identMat :: Num a => Int -> [[a]]
identMat n = [ [ if i == j then 1 else 0 | j <- [0 .. n - 1] ] | i <- [0 .. n - 1] ]

-- 直和 A ⊕ B：ななめに並べる
dirSumMat :: Num a => [[a]] -> [[a]] -> [[a]]
dirSumMat a b =
  let ca = length (headOr [] a)
      cb = length (headOr [] b)
  in [ r ++ replicate cb 0 | r <- a ] ++ [ replicate ca 0 ++ r | r <- b ]

-- クロネッカー積 A ⊗ B：A の各成分を「その数 × B」のブロックに置きかえる
kronMat :: Num a => [[a]] -> [[a]] -> [[a]]
kronMat a b = [ [ x * y | x <- ra, y <- rb ] | ra <- a, rb <- b ]

rndSmall :: Int -> R Integer                  -- −a 〜 a の整数
rndSmall a = fmap (\k -> toInteger (k - a)) (rndInt (2 * a + 1))

rndMat :: Int -> Int -> Int -> R Mat          -- 成分が −a 〜 a の R × C 行列（行の順に引く）
rndMat r c a = replicateR r (replicateR c (rndSmall a))

-- ランクがちょうど r の R × C 整数行列（乱数で作り、ランクを確かめて、ちがえば作り直す）
matOfRank :: Int -> Int -> Int -> Int -> R Mat
matOfRank rr cc r a = go (0 :: Int)
  where
    go tries
      | tries >= 200 = do
          m <- rndMat rr cc 0
          pure [ [ if i == j && i < r then 1 else v | (j, v) <- zip [0 ..] row ] | (i, row) <- zip [0 ..] m ]
      | otherwise = do
          m <- if r == 0 then rndMat rr cc 0 else matMul <$> rndMat rr r a <*> rndMat r cc a
          if rankExact m == r then pure m else go (tries + 1)

-- 行列式が 0 でない n × n 整数行列
invertibleMat :: Int -> Int -> R Mat
invertibleMat n a = go (0 :: Int)
  where go tries = if tries >= 200 then pure (identMat n) else do
          m <- rndMat n n a
          if detBig m /= 0 then pure m else go (tries + 1)

-- ---- テンソル = 形（各足の大きさ）と、数を 1 列に並べたもの。Ten { tSh = [d0, d1, …], tD = [...] }
data Ten a = Ten { tSh :: [Int], tD :: !(V.Vector a) } deriving (Eq)

-- tNew sh f：f(添字のリスト) → 成分
tNew :: [Int] -> ([Int] -> a) -> Ten a
tNew sh f = Ten sh (V.generate (product sh) (f . tIdx sh))

-- 乱数を使って成分を順に作る（通し番号 0, 1, 2, … の順に引く）
tNewR :: [Int] -> ([Int] -> R a) -> R (Ten a)
tNewR sh f = Ten sh <$> V.generateM (product sh) (f . tIdx sh)

tZero :: Num a => [Int] -> Ten a
tZero sh = tNew sh (const 0)

-- 通し番号 → 添字
tIdx :: [Int] -> Int -> [Int]
tIdx sh k0 = snd (foldr (\s (k, acc) -> (k `div` s, k `mod` s : acc)) (k0, []) sh)

-- 添字 → 通し番号
tPos :: [Int] -> [Int] -> Int
tPos sh ix = foldl' (\k (s, i) -> k * s + i) 0 (zip sh ix)

-- 成分（添字で）
tGet :: Ten a -> [Int] -> a
tGet t ix = tD t V.! tPos (tSh t) ix

tEq :: Eq a => Ten a -> Ten a -> Bool
tEq = (==)

-- 平坦化：rowLegs の足を行の番号に、残りの足を列の番号にまとめて、行列とみなす
tFlatten :: Num a => Ten a -> [Int] -> [[a]]
tFlatten t rowLegs =
  let sh = tSh t
      n = length sh
      colLegs = [ a | a <- [0 .. n - 1], a `notElem` rowLegs ]
      rr = product [ sh !! a | a <- rowLegs ]
      cc = product [ sh !! a | a <- colLegs ]
      pos ix = let r = foldl' (\acc a -> acc * (sh !! a) + ix !! a) 0 rowLegs
                   c = foldl' (\acc a -> acc * (sh !! a) + ix !! a) 0 colLegs
               in r * cc + c
      flat = V.replicate (rr * cc) 0 V.// [ (pos (tIdx sh k), v) | (k, v) <- zip [0 ..] (V.toList (tD t)) ]
  in [ V.toList (V.slice (r * cc) cc flat) | r <- [0 .. rr - 1] ]

-- 足を 1 本だけ切りはなす切り口のランク
flatRanks :: Ten Integer -> [Int]
flatRanks t = [ rankExact (tFlatten t [a]) | a <- [0 .. length (tSh t) - 1] ]

-- 足 a に行列 M（新しい大きさ × 古い大きさ）をかける
tApplyLeg :: Num a => Ten a -> Int -> [[a]] -> Ten a
tApplyLeg t a m =
  let sh = setAt a (length m) (tSh t)
      old = tSh t !! a
  in tNew sh (\ix -> foldl' (+) 0 [ mAt m (ix !! a) j * tGet t (setAt a j ix) | j <- [0 .. old - 1] ])

-- テンソル積：足ごとに添字を組にする（足 a の大きさは掛け算）
tKron :: Num a => Ten a -> Ten a -> Ten a
tKron ta tb =
  let sh = zipWith (*) (tSh ta) (tSh tb)
  in tNew sh (\ix -> tGet ta (zipWith div ix (tSh tb)) * tGet tb (zipWith mod ix (tSh tb)))

-- 直和：足ごとに添字の範囲を並べる（足 a の大きさは足し算）
tSum :: Num a => Ten a -> Ten a -> Ten a
tSum ta tb =
  let sh = zipWith (+) (tSh ta) (tSh tb)
  in tNew sh (\ix -> if and (zipWith (<) ix (tSh ta)) then tGet ta ix
                     else if and (zipWith (>=) ix (tSh ta)) then tGet tb (zipWith (-) ix (tSh ta)) else 0)

-- ランク 1 の部品 a ⊗ b ⊗ c の和。terms = [[a, b, c], …]
tFromTerms :: Num a => [Int] -> [[[a]]] -> Ten a
tFromTerms sh terms = tNew sh (\ix -> foldl' (+) 0 [ foldl' (*) 1 [ at' v i 0 | (v, i) <- zip t ix ] | t <- terms ])

-- D(N)：3 本の足が同じ添字を共有
tShared :: Int -> Ten Integer
tShared n = tNew [n, n, n] (\ix -> case ix of { [i, j, k] | i == j && j == k -> 1; _ -> 0 })

-- ワイヤー：足 0 と足 1 が添字を共有（足 2 は何も持たない）
tWire :: Int -> Ten Integer
tWire n = tNew [n, n, 1] (\ix -> case ix of { (i : j : _) | i == j -> 1; _ -> 0 })

-- 足 a と足 b をつなぐワイヤー（残りの足は大きさ 1）
tWireOn :: Int -> Int -> Int -> Ten Integer
tWireOn n a b = tNew [ if l == a || l == b then n else 1 | l <- [0, 1, 2] ] (\ix -> if ix !! a == ix !! b then 1 else 0)

-- W テンソル
tWTensor :: Ten Integer
tWTensor = tNew [2, 2, 2] (\ix -> if sum ix == 1 then 1 else 0)

-- 行列の掛け算のテンソル ⟨n,n,n⟩：成分 (a_ij, b_jk, c_ki) だけが 1
tMatMul :: Int -> Ten Integer
tMatMul n = tNew [n * n, n * n, n * n] f
  where f ix = case ix of
          [x, y, z] -> let (i, j) = x `divMod` n
                           (j2, k) = y `divMod` n
                           (k2, i2) = z `divMod` n
                       in if i == i2 && j == j2 && k == k2 then 1 else 0
          _ -> 0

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
          '⊗' -> "(x)"; '⊕' -> "(+)"; '⟨' -> "<"; '⟩' -> ">"; 'ᵀ' -> "^T"; '⁴' -> "^4"; '‖' -> "||"; '₂' -> "_2"; '⁻' -> "^-"; '¹' -> "1"
          '≅' -> "~="; '∈' -> " in "; '∑' -> "sum "; '∏' -> "prod "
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

-- 左上の見出し・確かさの札（[classical] など）・操作の説明（説明は幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> String -> Picture
hudTitle env t s tier = Pictures
  ( say t 30 38 22 (col ink) : say tier (30 + textW t 22 + 14) 37 15 (col teal)
  : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ] )

-- p5.js 版の noteC：中央揃え・上下も中央
noteC :: String -> Float -> Float -> RGB -> Float -> Picture
noteC s x y c sz = sayM s x y (max 14 sz) (col c)

-- 行列を方眼に描く（p5.js 版の drawMat）。マスの中身は (大きさ, 書く文字)。
-- mcol = 色、hi i j = 光らせる色（Nothing なら光らせない）、nums = 数字を書くか
drawMatS :: [[(Double, String)]] -> Float -> Float -> Float -> RGB -> (Int -> Int -> Maybe RGB) -> Bool -> Picture
drawMatS m x y cell (cr, cg, cb) hi nums = Pictures (cells ++ txt)
  where
    big = foldl' max 1 [ abs v | r <- m, (v, _) <- r ]
    cells = [ Pictures [ Color (fillOf i j v) (rectTL (x + i2f j * cell) (y + i2f i * cell) cell cell)
                       , Color (col linec) (frameTL 1 (x + i2f j * cell) (y + i2f i * cell) cell cell) ]
            | (i, r) <- zip [0 ..] m, (j, (v, _)) <- zip [0 ..] r ]
    fillOf i j v = case hi i j of
      Just h -> col h
      Nothing -> if v /= 0 then colA (40 + 150 * realToFrac (min 1 (abs v / big))) (cr, cg, cb) else col panelc
    txt = if nums && cell >= 18
            then [ sayM s (x + i2f j * cell + cell / 2) (y + i2f i * cell + cell / 2 + 1) (max 14 (min 15 (cell * 0.5))) (col ink)
                 | (i, r) <- zip [0 ..] m, (j, (_, s)) <- zip [0 ..] r ]
            else []

-- 整数の行列を描く（光らせるマスなし）
drawMat :: [[Integer]] -> Float -> Float -> Float -> RGB -> Picture
drawMat m x y cell c = drawMatS (intCells m) x y cell c (\_ _ -> Nothing) True

-- 整数の行列を描く（光らせるマスあり）
drawMatH :: [[Integer]] -> Float -> Float -> Float -> RGB -> (Int -> Int -> Maybe RGB) -> Picture
drawMatH m x y cell c hi = drawMatS (intCells m) x y cell c hi True

intCells :: [[Integer]] -> [[(Double, String)]]
intCells = map (map (\v -> (fromInteger v, show v)))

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
