-- ============================================
-- 07 ドゥワークの級数 ─ 計算は【古典】（ドゥワーク 1962）／証明での使い方（タグ）は【主張】
-- π^(p−1) = −p をみたす数 π をとる（π の付値は 1/(p − 1)）。級数 exp(π·(Z − Z^p)) の Z^k の係数は
--   π^k · Σ_j p^(−j) / ((k − p·j)!·j!)　→　付値 = k/(p − 1) + v_p(かっこの中の有理数の和)
-- ・ただの exp(π·Z) の係数 π^k/k! の付値は k/(p − 1) − v_p(k!) = (k の p 進法の桁の和)/(p − 1)。のびない（傾き 0）
-- ・補正 Z^p を入れると、付値は k·d_p 以上（d_p = (p − 1)/p²）。正の傾きでのびつづける
-- 【主張】OpenAI の原稿の筋書きでは、この「k 次の係数が p で k·d_p 回ぶん割れる」ことを、素数 p での「タグ」1 個ぶんの
--   割り切れとして使う。付値は Integer の分数で正確に計算している
-- 操作：1〜4 素数 p = 2, 3, 5, 7　← → 見る次数 k　↑ ↓ 範囲　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2, blue, orange)
import Control.Exception (evaluate)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl', sortBy)
import Data.Ord (comparing)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32, Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import qualified Data.Map.Strict as M
plist07 :: [Int]
plist07 = [2, 3, 5, 7]

kmax07 :: Int
kmax07 = 200                                  -- ★ 計算する次数の上限

data World = World
  { wPIdx :: !Int
  , wKSel :: !Int                             -- 見る次数 k
  , wKShow :: !Int                            -- グラフの範囲
  , wTest :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "92-07 Dwork series" world0)
  { skBack  = col boardc
  , skStart = \_ -> do
      _ <- evaluate (sum [ eNumer e | t <- M.elems tab07, e <- t ])
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World 1 9 60 []

-- 1 つの次数 k の内わけ：付値 = numer/(p − 1)、ただの exp は plainNumer/(p − 1)
data Entry = Entry { eK, eW, eNumer, ePlain, eDigits :: !Int }

facts07 :: V.Vector Integer                   -- 0!, 1!, …, 200!
facts07 = V.fromList (scanl (*) 1 [1 .. toInteger kmax07])

-- 各 k について、和 Σ_j p^(−j)/((k − pj)!·j!) の付値 w を正確に求める
-- 和 = num / (p^top · k!)、num = Σ_j p^(top − j)·k!/((k − pj)!·j!)（整数）
dworkTable :: Int -> Int -> [Entry]
dworkTable p kMax =
  [ Entry k w (k + w * (p - 1)) (k - vk * (p - 1)) (sum (digitsBase (toInteger k) bp))
  | k <- [0 .. kMax]
  , let top = k `div` p
  , let fk = facts07 V.! k
  , let num = sum [ (bp ^ (top - j) * fk) `div` ((facts07 V.! (k - p * j)) * (facts07 V.! j)) | j <- [0 .. top] ]
  , let vk = bigVal fk bp
  , let w = bigVal num bp - top - vk ]
  where bp = toInteger p

tab07 :: M.Map Int [Entry]
tab07 = M.fromList [ (p, dworkTable p kmax07) | p <- plist07 ]

draw :: Env -> World -> Picture
draw env w = view env
  ( [ boardBg env
    , hudTitle env "Dwork series: the k-th coefficient is divisible k d_p times" "1-4 prime p = 2, 3, 5, 7   <- -> degree k   Up/Down graph range   S save" "[classical] Dwork 1962 / [claimed] use"
    , plotAxes g "degree k" ("p-adic valuation of the coefficient (p = " ++ show p ++ ")") xt yt
    , drawCurve g [0, ks] [0, ks / i2d (p - 1)] dimc 1.2
    , drawCurve g [0, ks] [0, ks * dp] pink 2 ]
  ++ concat [ [ Color (col sky) (circleAt (gX g (i2d (eK e))) (gY g (i2d (ePlain e) / i2d (p - 1))) 4.5)
              , Color (col yel) (circleAt (gX g (i2d (eK e))) (gY g (i2d (eNumer e) / i2d (p - 1))) 5.5) ]
            | e <- takeWhile (\e -> eK e <= kShow) t ]
  ++ [ Color (col chalk) (ringAt (gX g (i2d (eK e))) (gY g (i2d (eNumer e) / i2d (p - 1))) 13 1)
     , legend (gx g + 16) (gy g + 18) [(yel, "valuation of the coefficients of exp(pi(Z - Z^p))"), (pink, "lower line k d_p (d_p = (p - 1)/p^2 = " ++ fmtN dp 4 ++ ")"), (sky, "plain exp(pi Z): digit sum/(p - 1)"), (dimc, "valuation of pi^k alone: k/(p - 1)")]
     , panelBox px py 330 (envH env - py - 50) ]
  ++ [ note s (px + 16) y c sz | (s, c, sz, y) <- placed, not (null s) ]
  ++ [ drawSelfTest env (wTest w) ] )
  where
    p = at' plist07 (wPIdx w) 3
    t = M.findWithDefault [] p tab07
    dp = i2d (p - 1) / i2d (p * p)
    kShow = wKShow w
    ks = i2d kShow
    yTop = max 4 (ceiling ((ks / i2d (p - 1)) * 0.75)) :: Int
    g = G 80 120 (envW env - 470) (envH env - 230) 0 ks 0 (i2d yTop)
    xt = map (i2d . jsRound) (takeWhile (<= ks) (iterate (+ ks / 6) 0))
    yt = map i2d (takeWhile (<= yTop) (iterate (+ max 1 (jsRound (i2d yTop / 6))) 0))
    e = at' t (min (wKSel w) kShow) (Entry 0 0 0 0 0)
    px = envW env - 360
    py = 120
    pm1 = show (p - 1)
    rows = [ ("prime p = " ++ show p ++ "    degree k = " ++ show (eK e), chalk, 16), ("", dimc, 8)
           , ("valuation of pi^k: k/(p - 1) = " ++ show (eK e) ++ "/" ++ pm1, dimc, 14)
           , ("of the sum sum_j p^-j/((k-pj)! j!): " ++ fmtN (i2d (eW e)) 0, dimc, 14)
           , ("coefficient: " ++ show (eNumer e) ++ "/" ++ pm1 ++ " = " ++ fmtN (i2d (eNumer e) / i2d (p - 1)) 4, yel, 15)
           , ("lower line k d_p = " ++ fmtN (i2d (eK e) * dp) 4, pink, 15)
           , ("margin = " ++ fmtN (i2d (eNumer e) / i2d (p - 1) - i2d (eK e) * dp) 4 ++ (if eNumer e * p * p >= eK e * (p - 1) * (p - 1) then "  OK" else "  x"), okc, 15), ("", dimc, 8)
           , ("plain exp(pi Z) coefficient pi^k/k!:", sky, 14), ("k/(p - 1) - v_p(k!) = " ++ show (ePlain e) ++ "/" ++ pm1, sky, 14)
           , ("digit sum of k in base " ++ show p ++ " = " ++ show (eDigits e) ++ " (same)", sky, 14), ("", dimc, 8)
           , ("k! is divisible by p many times, so", dimc, 14), ("plain exp does not grow. The -pi Z^p", dimc, 14)
           , ("correction cancels the 1/k! denominators", dimc, 14), ("and the valuation grows like k", dimc, 14), ("", dimc, 8)
           , ("[claimed] in the manuscript this slope", yel, 14), ("d_p becomes the weight d_p log p (02)", yel, 14) ]
    placed = snd (foldl' (\(yy, acc) (s, c, sz) -> (yy + sz + 9, acc ++ [(s, c, sz, yy)])) (py + 30, []) rows)

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (Char c) Down _ _
    | c >= '1' && c <= '4' -> pure w { wPIdx = fromEnum c - fromEnum '1' }
    | c == 's' || c == 'S' -> saveSvg "dwork_series" env (draw env w) >> pure w
  EventKey (SpecialKey KeyRight) Down _ _ -> pure w { wKSel = min (wKShow w) (wKSel w + 1) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure w { wKSel = max 0 (wKSel w - 1) }
  EventKey (SpecialKey KeyUp) Down _ _ -> pure w { wKShow = min kmax07 (if wKShow w == 60 then 120 else 200) }
  EventKey (SpecialKey KeyDown) Down _ _ -> let ks = if wKShow w == 200 then 120 else 60 in pure w { wKShow = ks, wKSel = min (wKSel w) ks }
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. p = 3 で k = 3, 9, 27 を見よう。ただの exp（水色）は k が p のべきのとき、どこまで下がる？
-- 2. 黄色の点はピンクの線の上にいる。いちばん線に近づくのは、どんな k のとき？（↑ で範囲を広げて探そう）
-- 3. p を大きくすると d_p = (p − 1)/p² は小さくなる。p = 2, 3, 5, 7 の d_p をくらべよう。1/p とのちがいは 1/p²
-- 4. k = p のとき、和は 1/p! + 1/p。これが p で割れすぎないのは「(p − 1)! ≡ −1（mod p）」（ウィルソンの定理）のおかげ。確かめよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let perP p =
        let t = M.findWithDefault [] p tab07
            lr e = (eNumer e * p * p, eK e * (p - 1) * (p - 1))   -- numer/(p − 1) ≥ k·(p − 1)/p² を整数でくらべる
            okGe = all (\e -> let (l, r) = lr e in l >= r) t
            eqs = [ eK e | e <- t, let (l, r) = lr e, l == r ]
            (minM, at0) = foldl' (\(mm, a) e -> let (l, r) = lr e
                                                    v = i2d (l - r) / i2d (p * p * (p - 1) * eK e)
                                                in if eK e > 0 && v < mm then (v, eK e) else (mm, a)) (1 / 0, 0) t
            okD = all (\e -> ePlain e == eDigits e) t
            okW = not (eW (at' t p (Entry 0 (-1) 0 0 0)) < 0 || eW (at' t 1 (Entry 0 1 0 0 0)) /= 0)
        in (okGe && eqs == [0], minM > 0, okD, okW, "p = " ++ show p ++ "：k = " ++ show (at0 :: Int) ++ " で " ++ fmtN minM 4, length t)
      res = map perP plist07
      n = sum [ c | (_, _, _, _, _, c) <- res ]
      info = [ s | (_, _, _, _, s, _) <- res ]
  in [ ("付値 ≥ k·(p − 1)/p²：p = 2, 3, 5, 7、k = 0〜" ++ show kmax07 ++ " の " ++ show n ++ " 個すべて（等号は k = 0 だけ。正確な分数で）", and [ a | (a, _, _, _, _, _) <- res ] && n == 4 * (kmax07 + 1))
     , ("1 次数あたりの余裕（付値/k − d_p）の最小：" ++ joinWith "、" info ++ "（どれも正）", and [ b | (_, b, _, _, _, _) <- res ] && length info == 4)
     , ("ただの exp：k/(p − 1) − v_p(k!) = (k の p 進法の桁の和)/(p − 1)（ルジャンドルの公式）", and [ c | (_, _, c, _, _, _) <- res ])
     , ("k = 1 の係数は π（和の付値 0）、k = p では 1/p! + 1/p の分母の p が消える（ウィルソンの定理）", and [ d | (_, _, _, d, _, _) <- res ])
     , ("(p − 1)! + 1 は p の倍数（p = 2, 3, 5, 7）", all (\p -> (bigFact (toInteger p - 1) + 1) `mod` toInteger p == 0) plist07)
     , ("d_p = 1/p − 1/p²：p = 2 → 1/4、p = 3 → 2/9、p = 5 → 4/25、p = 7 → 6/49", near ((2 - 1) / 4) 0.25 1e-15 && near (2 / 9) (1 / 3 - 1 / 9) 1e-15 && near (4 / 25) (1 / 5 - 1 / 25) 1e-15 && near (6 / 49) (1 / 7 - 1 / 49) 1e-15) ]

-- ==================================================
-- ここから下は「証明の骨組みの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、正確な整数は Integer、描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（黒板：深い緑の地、チョークの白・黄・ピンク・水色）
type RGB = (Float, Float, Float)

boardc, chalk, yel, pink, sky, okc, badc, dimc, panelc, linec :: RGB
boardc = (22, 42, 36)                         -- 背景（黒板）
chalk = (238, 238, 228)                       -- 文字（白いチョーク）
yel = (246, 214, 92)
pink = (244, 150, 176)
sky = (136, 204, 232)
okc = (140, 224, 150)
badc = (255, 128, 112)
dimc = (158, 180, 168)
panelc = (30, 56, 48)
linec = (72, 104, 92)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- 黒板と、下に木のふち（p5.js 版の boardBg）
boardBg :: Env -> Picture
boardBg env = Pictures [Color (col boardc) (rectTL 0 0 (envW env) (envH env)), Color (makeColorI 96 74 52 255) (rectTL 0 (envH env - 6) (envW env) 6)]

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

-- 数を書く（p5.js 版の fmtN：toFixed(d)、"-0.00" は "0.00" に、マイナスは −。∞ は画面では inf）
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

-- v.toFixed(d)（マイナスはふつうの -）
toFixedJs :: Int -> Double -> String
toFixedJs d v = map (\c -> if c == '−' then '-' else c) (fmtN v d)

-- v.toPrecision(k)（有効数字 k 桁。とても小さい・大きいときは指数の書き方）
toPrecJs :: Int -> Double -> String
toPrecJs k v
  | not (isFin v) = jsNum v
  | v == 0 = toFixedJs (k - 1) 0
  | otherwise =
      let r = roundPrec k v
          e = floor (logBase 10 (abs r) + 1e-12) :: Int
      in if e < -6 || e >= k then toExpN (k - 1) v else toFixedJs (k - 1 - e) v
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
-- ---- 正確な整数の道具（Integer）。付値 v_p(n) = n が p で割り切れる回数
bigVal :: Integer -> Integer -> Int           -- 0 なら大きな数（p5.js 版では Infinity）
bigVal n0 p = if n == 0 then maxBound `div` 2 else go n 0
  where n = abs n0
        go m v = if m `mod` p == 0 then go (m `div` p) (v + 1) else v

bigFact :: Integer -> Integer
bigFact n = product [2 .. n]

-- 大きな整数の自然対数（上の 15 桁だけを使う。p5.js 版と同じ）
bigLog :: Integer -> Double
bigLog n = let s = show (abs n)
               hd = take 15 s
           in if n == 0 then -1 / 0 else log (read hd :: Double) + i2d (length s - length hd) * log 10

modPow :: Integer -> Integer -> Integer -> Integer   -- b^e mod m
modPow b0 e0 m = go (b0 `mod` m) e0 1
  where go b e r | e <= 0 = r
                 | odd e = go (b * b `mod` m) (e `div` 2) (r * b `mod` m)
                 | otherwise = go (b * b `mod` m) (e `div` 2) r

digitsBase :: Integer -> Integer -> [Int]     -- q 進法の桁（下の桁から）
digitsBase n0 q = go (abs n0)
  where go n = if n > 0 then fromIntegral (n `mod` q) : go (n `div` q) else []
-- ---- グラフの道具：G { 左上 x y, 幅 w, 高さ h, x の範囲 x0〜x1, y の範囲 y0〜y1 }
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }
gX :: G -> Double -> Float
gX g v = gx g + f2 (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g
gY :: G -> Double -> Float
gY g v = gy g + gh g - f2 (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g
-- 枠と目盛り（目盛りの数は有効数字 4 桁）、x 軸と y 軸の名前、y の目盛りの横線
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = plotAxesF g xl yl xt yt (precN 4) (precN 4)
-- 目盛りの書き方を変えるとき（例 \v -> "10^" ++ precN 4 v）
plotAxesF :: G -> String -> String -> [Double] -> [Double] -> (Double -> String) -> (Double -> String) -> Picture
plotAxesF g xl yl xt yt xf yf = Pictures
  [ Color (col panelc) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Color (col linec) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , Pictures [ sayT (xf v) (gX g v) (gy g + gh g + 4) 14 (col dimc) True | v <- xt ]
  , Pictures [ sayRM (yf v) (gx g - 5) (gY g v) 14 (col dimc) | v <- yt ]
  , Color (col linec) (Pictures [ Line [(gx g, gY g v), (gx g + gw g, gY g v)] | v <- yt ])
  , sayR xl (gx g + gw g) (gy g + gh g + 34) 14 (col chalk)
  , say yl (gx g) (gy g - 8) 14 (col chalk) ]
-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w。1 以下は細い線）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> if w <= 1 then Line pts else thickPath w pts
  _ -> Blank
-- 横 xs・縦 ys の曲線（有限の値だけ）
drawCurve :: G -> [Double] -> [Double] -> RGB -> Float -> Picture
drawCurve g xs ys c sw = Color (col c) (polyline sw [ (gX g x, gY g y) | (x, y) <- zip xs ys, isFin y ])
-- 凡例：items = [(色, 名前)]
legend :: Float -> Float -> [(RGB, String)] -> Picture
legend x y items = Pictures
  [ Pictures [ Color (col c) (lineW 3 (x, yy) (x + 18, yy)), sayLM s (x + 26) yy 14 (col chalk) ]
  | (k, (c, s)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]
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

-- 左上の見出しと操作の説明（説明は幅に合わせて折り返す）
-- 左上の見出し、操作の説明、右上に確かさの段（[classical] [claimed] [reading]）
hudTitle :: Env -> String -> String -> String -> Picture
hudTitle env t s tier = Pictures (say t 30 38 22 (col chalk) : sayR tier (envW env - 30) 38 15 (col yel)
  : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])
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
