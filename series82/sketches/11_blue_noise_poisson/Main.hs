-- ============================================
-- 11 青いノイズ（ポアソンディスク・サンプリング）─ 一様な乱数で点を置くと、ところどころ固まり、ところどころ空く。
-- ブリッドソンの方法：すでにある点のまわり r〜2r の輪の中に候補を k 回ためし、どの点からも r 以上離れていれば置く。
-- 背景の格子（1 マス r/√2、1 マスに点は 1 つまで）があるので、近くの 5 × 5 マスだけ調べればよい。「近すぎない・すき間もない」点の散らばりを青いノイズという
-- （点の濃さで絵を描く点描はシリーズ 22 の 07 へ）
-- 操作：↑↓ 最短距離 r / K ためす回数 k / V 近い点ごとに色分け / スペース 置きなおす / N 新しい種 / S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Exception (evaluate)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.Foldable (toList)
import qualified Data.IntMap.Strict as IM
import Data.List (foldl', sortBy)
import Data.Ord (comparing)
import qualified Data.Sequence as Seq
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32, Word8)
import GHC.Clock (getMonotonicTime)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

rs11 :: [Double]
rs11 = [10, 14, 20, 28]                       -- ★ 最短距離 r の候補（画素）

ks11 :: [Int]
ks11 = [3, 10, 30]                            -- ★ 1 つの点のまわりでためす回数 k

speed11 :: Int
speed11 = 25                                  -- ★ 1 フレームにためす点の数（成長の速さ）

data World = World
  { wSeed, wRI, wKI :: !Int
  , wVor  :: !Bool
  , wAW, wAH :: !Double                       -- 1 枚の絵の幅と高さ
  , wPds  :: !Pds
  , wRng  :: !Rng                             -- ポアソンディスクが使う乱数の列
  , wUni  :: [V2]                             -- 一様な乱数の点（右が終わってから）
  , wDone :: !Bool
  , wNn   :: Maybe ([Double], [Double])       -- いちばん近い点までの距離（左, 右）
  , wJobs :: Maybe (Job, Job)                 -- 近い点ごとの色分け（左, 右）
  , wTest :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "82-11 Blue noise (Poisson disk)" world0)
  { skBack  = col bgc
  , skStart = \env -> do
      printSelfTest selfTest
      pure (restart11 env world0) { wTest = selfTest }
  , skStep  = \_ _ w -> step w
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World 1 1 2 False 100 100 (withSeed 1 (pdsNew 100 100 14 30)) (rngOf 1) [] False Nothing Nothing []

restart11 :: Env -> World -> World
restart11 env w =
  let aw = i2d (floorI ((realToFrac (envW env) - 110) / 2))
      ah = maxN 160 (minN (i2d (jsRound (aw * 0.62))) (realToFrac (envH env) - 360))
      (st, g) = runWith (rngOf (wSeed w)) (pdsNew aw ah (at' rs11 (wRI w) 14) (at' ks11 (wKI w) 30))
  in w { wAW = aw, wAH = ah, wPds = st, wRng = g, wUni = [], wDone = False, wNn = Nothing, wJobs = Nothing }

-- 点ごとの、いちばん近いほかの点までの距離（総当たり）
nearestDists :: [V2] -> [Double]
nearestDists pts =
  let v = U.fromList pts
      n = U.length v
  in [ sqrt (foldl' (\m j -> if j == i then m else let (qx, qy) = U.unsafeIndex v j in minN m ((px - qx) ** 2 + (py - qy) ** 2)) (1 / 0) [0 .. n - 1])
     | i <- [0 .. n - 1], let (px, py) = U.unsafeIndex v i ]

-- 「いちばん近い点」ごとに色をぬる（ボロノイ風）。小さい画像に少しずつ
cellJob :: [V2] -> Double -> Double -> Job
cellJob pts w h =
  let s = 4
      v = U.fromList pts
      cols = [(214, 222, 204), (196, 210, 200), (226, 214, 196), (206, 200, 214), (220, 226, 214)]
      fn x y =
        let px = (i2d x + 0.5) * s
            py = (i2d y + 0.5) * s
            (b, _) = U.ifoldl' (\(bi, bd) j (qx, qy) -> let d = (qx - px) ** 2 + (qy - py) ** 2 in if d < bd then (j, d) else (bi, bd)) (0, 1 / 0) v
        in pxOf (at' cols ((b * 7) `mod` 5) (0, 0, 0))
  in jobNew (ceiling (w / s)) (ceiling (h / s)) fn Nothing

step :: World -> IO World
step w = do
  let w1 = if wDone w then w else
             let ((st, more), g) = runWith (wRng w) (pdsStep speed11 (wPds w))
                 w' = w { wPds = st, wRng = g }
             in if more then w' else
                  -- 終わったら、同じ数の一様な点を作って、近さを数える（別の列で）
                  let uni = withSeed (wSeed w * 7 + 1) (replicateR (Seq.length (pdPts st)) ((\a b -> (a * wAW w, b * wAH w)) <$> rnd <*> rnd))
                  in w' { wDone = True, wUni = uni, wNn = Just (nearestDists uni, nearestDists (toList (pdPts st))) }
  if wDone w1 && wVor w1
    then do
      let (ja, jb) = case wJobs w1 of
            Just js -> js
            Nothing -> (cellJob (wUni w1) (wAW w1) (wAH w1), cellJob (toList (pdPts (wPds w1))) (wAW w1) (wAH w1))
      ja' <- jobRun jobMs ja
      jb' <- jobRun jobMs jb
      pure w1 { wJobs = Just (ja', jb') }
    else pure w1

draw :: Env -> World -> Picture
draw env w = view env
  ( [ board env
    , hudTitle env "Blue noise: uniform random points vs Poisson disk sampling"
        "Up/Down minimum distance r   K tries k   V colour by nearest point   Space place again   N new seed   S save" ]
  ++ [ panel k px pts ttl c | (k, px, pts, ttl, c) <- [ (0 :: Int, 40, wUni w, "Uniform random: x and y each from rnd()", rust)
                                                      , (1, 70 + aw, toList (pdPts st), "Poisson disk: every two points >= r = " ++ jsNum r ++ " apart", moss) ] ]
  ++ [ if wDone w then Blank else note "Uniform points come after the right side ends" (40 + 10) (ay + 26) dimc 14 ]
  ++ (case wNn w of
        Nothing -> []
        Just (da, db) -> [ hist k d | (k, d) <- [(0, da), (1, db)] ])
  ++ [ note ("seed " ++ show (wSeed w) ++ "   r = " ++ jsNum r ++ "   k = " ++ show (at' ks11 (wKI w) 30) ++ "   dashed = r") 40 (envH env - 16) dimc 14
     , drawSelfTest env (wTest w) ] )
  where
    st = wPds w
    r = at' rs11 (wRI w) 14
    aw = f2 (wAW w)
    ah = f2 (wAH w)
    ay = 124
    panel k px pts ttl c = Pictures
      [ Color (col panelc) (rectTL px ay aw ah)
      , case (wVor w, wJobs w) of
          (True, Just (ja, jb)) -> jobShow (if k == 0 then ja else jb) px ay aw ah
          _ -> Blank
      , Color (col ink) (Pictures [ circleAt (px + f2 x) (ay + f2 y) 5.2 | (x, y) <- pts ])
      , if k == 1 && not (wDone w)
          then Color (col rust) (Pictures [ ringAt (px + f2 x) (ay + f2 y) (2 * f2 r) 1 | a <- toList (pdActive st), let (x, y) = Seq.index (pdPts st) a ])
          else Blank
      , frameBox px ay aw ah
      , note ttl px (ay - 12) ink 15
      , note ("points " ++ show (length pts) ++ (if k == 1 && not (wDone w) then " (growing... " ++ show (Seq.length (pdActive st)) ++ " can still spread)" else "")) px (ay + ah + 22) c 14 ]
    -- 下：いちばん近い点までの距離のヒストグラム
    gy' = ay + ah + 70
    gh' = max 80 (envH env - gy' - 70)
    hist k d =
      let px = if k == 0 then 40 else 70 + aw
          bins = U.accum (+) (U.replicate 25 (0 :: Int)) [ (max 0 (min 24 (floorI (v / (2.5 * r) * 25))), 1) | v <- d ]
          mx = max 1 (U.maximum bins)
          g = G (px + 30) gy' (aw - 40) gh' 0 (2.5 * r) 0 (i2d mx)
          c = if k == 0 then rust else moss
          mn = minL d
      in Pictures
           [ plotAxes g "distance to the nearest point" "points" [0, r, 2 * r] [0, i2d mx]
           , Color (colA 200 c) (Pictures [ rectTL (gX g (i2d b * 2.5 * r / 25) + 1) (gY g (i2d n)) (gw g / 25 - 2) (gY g 0 - gY g (i2d n))
                                         | (b, n) <- zip [0 :: Int ..] (U.toList bins), n > 0 ])
           , Color (col ink) (dashLine 1.5 (gX g r) (gy g) (gX g r) (gy g + gh g) 5 4)
           , note ("closest pair " ++ fmtN mn 1 ++ " px" ++ (if mn < r then " (< r)" else " (>= r)")) (gx g + gw g * 0.42) (gy g + 22) c 14 ]

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (SpecialKey KeyUp) Down _ _ -> pure (restart11 env w { wRI = min (length rs11 - 1) (wRI w + 1) })
  EventKey (SpecialKey KeyDown) Down _ _ -> pure (restart11 env w { wRI = max 0 (wRI w - 1) })
  EventKey (SpecialKey KeySpace) Down _ _ -> pure (restart11 env w)
  EventKey (Char c) Down _ _
    | c == 'k' || c == 'K' -> pure (restart11 env w { wKI = (wKI w + 1) `mod` length ks11 })
    | c == 'v' || c == 'V' -> pure w { wVor = not (wVor w) }
    | c == 'n' || c == 'N' -> pure (restart11 env w { wSeed = wSeed w + 1 })
    | c == 's' || c == 'S' -> saveSvg "blue_noise_poisson" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 左と右で、点が固まっている所・大きく空いている所を探そう。どちらが「自然な」散らばり？
-- 2. 下のグラフ：右の距離はみんな r と 2r の間。左は？
-- 3. K で k = 3 にすると、点の数とすき間はどう変わる？（あきらめるのが早い）
-- 4. V で色分けすると、右のマスは大きさがそろっている。点をタイルや石だたみの中心にしてみよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let -- 終わるまで（または 10000 回まで）広げる
      grow st guard = do
        (st', more) <- pdsStep 100 st
        if more && guard < 10000 then grow st' (guard + 1 :: Int) else pure st'
      ((st, uni), _) = runWith (rngOf 121) $ do
        s <- pdsNew 400 260 15 30
        s' <- grow s 0
        u <- replicateR (Seq.length (pdPts s')) ((\a b -> (a * 400, b * 260)) <$> rnd <*> rnd)
        pure (s', u)
      pts = toList (pdPts st)
      n = length pts
      md = minPairDist pts
      keys = [ floorI (y / pdCs st) * pdGw st + floorI (x / pdCs st) | (x, y) <- pts ]
      seen = IM.fromList [ (k, ()) | k <- keys ]
      mu = minPairDist uni
      nd = nearestDists pts
      run sd = let s = withSeed sd (pdsNew 200 150 12 30 >>= \s0 -> growAll s0)
               in hashNums (concat [ [x, y] | (x, y) <- toList (pdPts s) ])
      growAll s = do
        (s', more) <- pdsStep 100 s
        if more then growAll s' else pure s'
      h1 = run 5
      h2 = run 5
      h3 = run 6
  in [ ("ポアソンディスク：総当たりでいちばん近い 2 点 = " ++ fmtN md 2 ++ " ≥ r = 15（点 " ++ show n ++ " 個）", n > 100 && md >= 15)
     , ("点は全部 枠（400 × 260）の中、広げられる点は 0 個で終わる", all (\(x, y) -> x >= 0 && y >= 0 && x < 400 && y < 260) pts && Seq.null (pdActive st))
     , ("背景の格子（1 マス r/√2）の 1 マスに、点は 1 つまで", IM.size seen == n)
     , ("同じ数の一様な乱数の点は、r より近い 2 点がある（いちばん近い " ++ fmtN mu 2 ++ "）", mu < 15)
     , ("ポアソンディスクの「いちばん近い点までの距離」はみんな r 以上 2r 未満に集まる（95% 以上）", i2d (length (filter (\d -> d >= 15 && d < 30) nd)) >= 0.95 * i2d n)
     , ("同じ種 → 同じ点（指紋が同じ）、ちがう種 → ちがう", h1 == h2 && h1 /= h3) ]

-- ==================================================
-- ここから下は「ノイズの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（「霧と苔」：うすい灰緑の地、濃い炭色の文字、苔の緑とさびの橙。明るさもはっきり変える）
type RGB = (Float, Float, Float)

bgc, ink, moss, rust, slate, sand, plum, dimc, panelc, linec, gridc :: RGB
bgc = (232, 236, 228)                         -- 背景（霧のような灰緑）
ink = (36, 40, 42)                            -- 文字（炭色）
moss = (78, 116, 52)
rust = (184, 86, 43)
slate = (58, 98, 128)
sand = (196, 160, 88)
plum = (126, 84, 118)
dimc = (104, 112, 106)
panelc = (246, 248, 243)
linec = (192, 200, 188)
gridc = (220, 226, 216)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- 0〜255 の小数を画素の 1 バイトに（p5.js の pixels と同じく、丸めてはさむ）
w8 :: Double -> Word8
w8 v = if isNaN v then 0 else fromIntegral (max 0 (min 255 (round v :: Int)))

-- 背景を BG でぬる
board :: Env -> Picture
board env = Color (col bgc) (rectTL 0 0 (envW env) (envH env))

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

-- ---- 自作のノイズ（p5.js 版と同じ表・同じ式）。格子点ごとの乱数の表を、種から作る
-- nzP：0〜255 を混ぜた並び（2 回くり返して 512 個）、nzV：格子点の値（−1〜1）、nzGx・nzGy：格子点の傾き（8 方向の長さ 1 の矢印）
data Nz = Nz { nzP :: !(U.Vector Int), nzV, nzGx, nzGy :: !(U.Vector Double) }

-- 種 s から表を作る（ふだんの乱数の列はずらさない = 別の列で）
nzSeed :: Int -> Nz
nzSeed s = withSeed s $ do
  p <- foldlR (\v i -> do
                 j <- rndInt (i + 1)
                 pure (v U.// [(i, v U.! j), (j, v U.! i)])) (U.enumFromN 0 256) [255, 254 .. 1]   -- フィッシャー–イェーツで混ぜる
  vs <- replicateR 256 (fmap (\u -> u * 2 - 1) rnd)
  ks <- replicateR 256 (rndInt 8)
  pure (Nz (p U.++ p) (U.fromList vs) (U.fromList [ cos (i2d k * pi / 4) | k <- ks ]) (U.fromList [ sin (i2d k * pi / 4) | k <- ks ]))

type Fade = Double -> Double
fadeLin, fade3, fade5 :: Fade
fadeLin t = t                                 -- つなぎ方：直線（かどができる）
fade3 t = t * t * (3 - 2 * t)                 -- 3 次：3t² − 2t³（傾きが 0 でつながる）
fade5 t = t * t * t * (t * (t * 6 - 15) + 10) -- 5 次：6t⁵ − 15t⁴ + 10t³（曲がり方も 0 でつながる）

pAt :: Nz -> Int -> Int
pAt nz i = U.unsafeIndex (nzP nz) i
vAt, gxAt, gyAt :: Nz -> Int -> Double
vAt nz i = U.unsafeIndex (nzV nz) i
gxAt nz i = U.unsafeIndex (nzGx nz) i
gyAt nz i = U.unsafeIndex (nzGy nz) i

hash1 :: Nz -> Int -> Int
hash1 nz i = pAt nz (i .&. 255)
hash2 :: Nz -> Int -> Int -> Int
hash2 nz i j = pAt nz (pAt nz (i .&. 255) + (j .&. 255))
hash3 :: Nz -> Int -> Int -> Int -> Int
hash3 nz i j k = pAt nz (pAt nz (pAt nz (i .&. 255) + (j .&. 255)) + (k .&. 255))

-- 1 次元の値ノイズ（−1〜1）。整数の点ではその格子点の値そのもの
vnoise1 :: Nz -> Fade -> Double -> Double
vnoise1 nz fd x =
  let i = floorI x
      a = vAt nz (hash1 nz i)
      b = vAt nz (hash1 nz (i + 1))
  in a + (b - a) * fd (x - i2d i)

-- 2 次元の値ノイズ（−1〜1）：4 すみの値を、なめらかな重みでまぜる
vnoise2 :: Nz -> Fade -> Double -> Double -> Double
vnoise2 nz fd x y =
  let i = floorI x
      j = floorI y
      u = fd (x - i2d i)
      v = fd (y - i2d j)
      a = vAt nz (hash2 nz i j)
      b = vAt nz (hash2 nz (i + 1) j)
      c = vAt nz (hash2 nz i (j + 1))
      d = vAt nz (hash2 nz (i + 1) (j + 1))
      top = a + (b - a) * u
      bot = c + (d - c) * u
  in top + (bot - top) * v

-- 3 次元の値ノイズ（−1〜1）。8 すみ
vnoise3 :: Nz -> Double -> Double -> Double -> Double
vnoise3 nz x y z =
  let i = floorI x
      j = floorI y
      k = floorI z
      u = fade5 (x - i2d i)
      v = fade5 (y - i2d j)
      w = fade5 (z - i2d k)
      c di dj dk = vAt nz (hash3 nz (i + di) (j + dj) (k + dk))
      x00 = c 0 0 0 + (c 1 0 0 - c 0 0 0) * u
      x10 = c 0 1 0 + (c 1 1 0 - c 0 1 0) * u
      x01 = c 0 0 1 + (c 1 0 1 - c 0 0 1) * u
      x11 = c 0 1 1 + (c 1 1 1 - c 0 1 1) * u
      y0 = x00 + (x10 - x00) * v
      y1 = x01 + (x11 - x01) * v
  in y0 + (y1 - y0) * w

-- 2 次元の勾配ノイズ（パーリンノイズのしくみ、−1〜1）：すみの傾きと、すみからの向きの内積をまぜる
gnoise2 :: Nz -> Double -> Double -> Double
gnoise2 nz x y =
  let i = floorI x
      j = floorI y
      fx = x - i2d i
      fy = y - i2d j
      u = fade5 fx
      v = fade5 fy
      h00 = hash2 nz i j
      h10 = hash2 nz (i + 1) j
      h01 = hash2 nz i (j + 1)
      h11 = hash2 nz (i + 1) (j + 1)
      n00 = gxAt nz h00 * fx + gyAt nz h00 * fy
      n10 = gxAt nz h10 * (fx - 1) + gyAt nz h10 * fy
      n01 = gxAt nz h01 * fx + gyAt nz h01 * (fy - 1)
      n11 = gxAt nz h11 * (fx - 1) + gyAt nz h11 * (fy - 1)
      top = n00 + (n10 - n00) * u
      bot = n01 + (n11 - n01) * u
  in sqrt2 * (top + (bot - top) * v)          -- 2 次元では最大 √½ なので √2 倍して −1〜1 に

sqrt2 :: Double
sqrt2 = sqrt 2

-- fBm：周波数を lac 倍・振幅を gain 倍にして oct 枚重ねる。振幅の合計で割るので −1〜1。nf はもとのノイズ（ふつうは gnoise2 nz）
fbm2 :: (Double -> Double -> Double) -> Double -> Double -> Int -> Double -> Double -> Double
fbm2 nf x y oct lac gain = go 0 0 1 1 0
  where
    go !o !s !a !f !tot
      | o >= oct = s / tot
      | otherwise = go (o + 1) (s + a * nf (x * f + i2d o * 31.7) (y * f - i2d o * 17.3)) (a * gain) (f * lac) (tot + a)

-- 3 次元の値ノイズを重ねた fBm（−1〜1）
fbm3 :: Nz -> Double -> Double -> Double -> Int -> Double -> Double -> Double
fbm3 nz x y z oct lac gain = go 0 0 1 1 0
  where
    go !o !s !a !f !tot
      | o >= oct = s / tot
      | otherwise = go (o + 1) (s + a * vnoise3 nz (x * f + i2d o * 31.7) (y * f - i2d o * 17.3) (z * f + i2d o * 11.1)) (a * gain) (f * lac) (tot + a)

-- ---- 色の道（0〜1 の数を色に）。止まり木の色を直線でつなぐ
type C3 = (Double, Double, Double)
type Ramp = [(Double, C3)]

rampMoss, rampRust, rampFog :: Ramp
rampMoss = [(0, (30, 36, 34)), (0.35, (58, 92, 50)), (0.6, (128, 150, 84)), (0.82, (206, 200, 150)), (1, (246, 244, 230))]
rampRust = [(0, (40, 30, 34)), (0.4, (126, 58, 40)), (0.7, (204, 122, 64)), (1, (250, 226, 180))]
rampFog = [(0, (44, 64, 78)), (0.45, (104, 140, 150)), (0.75, (188, 206, 200)), (1, (246, 248, 242))]

rampCol :: Ramp -> Double -> C3
rampCol st t0 =
  let t = clampv t0 0 1
      n = length st
      pick k = if k < n - 1 && fst (at' st k (0, (0, 0, 0))) < t then pick (k + 1) else k
      k1 = pick 1
      (ta, (ar, ag, ab)) = at' st (k1 - 1) (0, (0, 0, 0))
      (tb, (br, bg, bb)) = at' st k1 (1, (0, 0, 0))
      s = (t - ta) / maxN 1e-9 (tb - ta)
  in (ar + (br - ar) * s, ag + (bg - ag) * s, ab + (bb - ab) * s)

-- 画素の色（0〜255 の 3 バイト）
type Px = (Word8, Word8, Word8)
pxOf :: C3 -> Px
pxOf (r, g, b) = (w8 r, w8 g, w8 b)

rampPx :: Ramp -> Double -> Px
rampPx st t = pxOf (rampCol st t)

-- C3 を描く色に
colC :: C3 -> Color
colC (r, g, b) = col (f2 r, f2 g, f2 b)

-- 画素の並び（左上から、1 画素 3 バイト）を w × h の絵にして、左上 (x, y)・幅 dw・高さ dh に広げて置く（p5.js の image）
imgPic :: Float -> Float -> Float -> Float -> Int -> Int -> (Int -> Int -> Px) -> Picture
imgPic x y dw dh iw ih f =
  if iw <= 0 || ih <= 0 then Blank
  else Translate (x + dw / 2) (y + dh / 2) (Scale (dw / i2f iw) (negate dh / i2f ih) (pixelImage iw ih 1 f))

-- w × h の画像を、関数から一度に作る（1 画素 = (赤, 緑, 青)）
data Img = Img { imW, imH :: !Int, imPx :: !(U.Vector Px) }

mkImg :: Int -> Int -> (Int -> Int -> Px) -> Img
mkImg w h f = Img w h (U.generate (w * h) (\i -> let (y, x) = i `divMod` w in f x y))

imgAt :: Img -> Int -> Int -> Px
imgAt im x y =
  let q = y * imW im + x
      v = imPx im
  in if q < 0 || q >= U.length v then (0, 0, 0) else U.unsafeIndex v q

showImg :: Img -> Float -> Float -> Float -> Float -> Picture
showImg im x y w h = imgPic x y w h (imW im) (imH im) (imgAt im)

-- ---- 少しずつ描く：1 フレームに ms ミリ秒まで（p5.js 版は 10 ms。こちらは jobMs）、上の行から順に画素を計算する（画面が止まらない）
-- fn x y が画素の色を返す。描きかけの間は、前の絵を下に見せる
data Job = Job { jW, jH, jY :: !Int, jRows :: [U.Vector Px], jPix :: !(U.Vector Px), jPrev :: Maybe Img, jFn :: Int -> Int -> Px }

jobNew :: Int -> Int -> (Int -> Int -> Px) -> Maybe Job -> Job
jobNew w h fn prev = Job w h 0 [] U.empty pv fn
  where pv = case prev of
          Nothing -> Nothing
          Just p -> if jobDone p then Just (jobImg p) else jPrev p

jobDone :: Job -> Bool
jobDone j = jY j >= jH j

-- できあがった（または描きかけの）画像
jobImg :: Job -> Img
jobImg j = Img (jW j) (jY j) (jPix j)

jobMs :: Double
jobMs = 4                                     -- ★ 1 フレームに計算する時間（ミリ秒）

jobRun :: Double -> Job -> IO Job
jobRun ms job0 = if jobDone job0 then pure job0 else do
  t0 <- getMonotonicTime
  let go j = if jobDone j then pure j else do
        let y = jY j
            row = U.generate (jW j) (\x -> jFn j x y)
        _ <- evaluate row
        let j' = j { jY = y + 1, jRows = row : jRows j }
        t <- getMonotonicTime
        if (t - t0) * 1000 < ms then go j' else pure j'
  j1 <- go job0
  pure j1 { jPix = jPix job0 U.++ U.concat (reverse (jRows j1)), jRows = [] }

-- 前の絵の上に、描けたところまで重ねる。下に進み具合
jobShow :: Job -> Float -> Float -> Float -> Float -> Picture
jobShow j x y w h =
  let done = jobDone j
      cur = jobImg j
      f px py
        | py < jY j = imgAt cur px py
        | otherwise = case jPrev j of
            Just p -> imgAt p ((px * imW p) `div` max 1 (jW j)) ((py * imH p) `div` max 1 (jH j))
            Nothing -> pxOf (246, 248, 243)
  in Pictures [ imgPic x y w h (jW j) (jH j) f
              , if done then Blank else Color (col rust) (rectTL x (y + h + 3) (w * i2f (jY j) / i2f (max 1 (jH j))) 4) ]

-- ---- ブリッドソンのポアソンディスク・サンプリング：どの 2 点も r 以上離れた点を、背景の格子（1 マス r/√2 に点は 1 つまで）で速く
data Pds = Pds { pdW, pdH, pdR :: !Double, pdK :: !Int, pdCs :: !Double, pdGw, pdGh :: !Int
               , pdGrid :: !(IM.IntMap Int), pdPts :: !(Seq.Seq V2), pdActive :: !(Seq.Seq Int) }

pdsNew :: Double -> Double -> Double -> Int -> R Pds
pdsNew w h r k = do
  let cs = r / sqrt2
      st = Pds w h r (if k <= 0 then 30 else k) cs (ceiling (w / cs)) (ceiling (h / cs)) IM.empty Seq.empty Seq.empty
  x <- rnd
  y <- rnd
  pure (pdsAdd st (x * w) (y * h))

pdsAdd :: Pds -> Double -> Double -> Pds
pdsAdd st x y =
  let n = Seq.length (pdPts st)
      key = floorI (y / pdCs st) * pdGw st + floorI (x / pdCs st)
  in st { pdGrid = IM.insert key n (pdGrid st), pdActive = pdActive st Seq.|> n, pdPts = pdPts st Seq.|> (x, y) }

-- まわりの 5 × 5 マスだけ調べれば十分
pdsFar :: Pds -> Double -> Double -> Bool
pdsFar st x y =
  let gx' = floorI (x / pdCs st)
      gy' = floorI (y / pdCs st)
  in and [ case IM.lookup (yy * pdGw st + xx) (pdGrid st) of
             Just q -> let (px, py) = Seq.index (pdPts st) q in not ((px - x) ** 2 + (py - y) ** 2 < pdR st * pdR st)
             Nothing -> True
         | dy <- [-2 .. 2], dx <- [-2 .. 2], let xx = gx' + dx, let yy = gy' + dy
         , not (xx < 0 || yy < 0 || xx >= pdGw st || yy >= pdGh st) ]

-- 「まだ広げられる点」を 1 つ選び、r〜2r の輪の中に k 回ためす。だめならその点は引退。まだ広げられる点が残っているか
pdsStep :: Int -> Pds -> R (Pds, Bool)
pdsStep iters st0 = do
  st <- go 0 st0
  pure (st, not (Seq.null (pdActive st)))
  where
    go it st
      | it >= iters || Seq.null (pdActive st) = pure st
      | otherwise = do
          ai <- rndInt (Seq.length (pdActive st))
          let p = Seq.index (pdPts st) (Seq.index (pdActive st) ai)
              try' t
                | t >= pdK st = pure Nothing
                | otherwise = do
                    a0 <- rnd
                    r0 <- rnd
                    let a = a0 * 2 * pi
                        rr = pdR st * (1 + r0)
                        x = fst p + rr * cos a
                        y = snd p + rr * sin a
                    if x >= 0 && y >= 0 && x < pdW st && y < pdH st && pdsFar st x y then pure (Just (x, y)) else try' (t + 1)
          found <- try' 0
          case found of
            Just (x, y) -> go (it + 1) (pdsAdd st x y)
            Nothing ->
              let act = pdActive st
                  lastI = Seq.length act - 1
                  act' = Seq.deleteAt lastI (Seq.update ai (Seq.index act lastI) act)
              in go (it + 1) st { pdActive = act' }

-- 総当たりで、いちばん近い 2 点の距離
minPairDist :: [V2] -> Double
minPairDist pts = go pts (1 / 0)
  where
    go [] m = m
    go ((x1, y1) : rest) m = go rest (foldl' (\mm (x2, y2) -> minN mm (hypot (x1 - x2) (y1 - y2))) m rest)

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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col moss else col rust)
-- 数の列を 1e-6 に丸めた整数にして混ぜた「指紋」（同じ列なら同じ数。p5.js 版の hashNums）
hashNums :: [Double] -> Word32
hashNums = foldl' mix 2166136261
  where
    mix h v =
      let q = jsRound (v * 1e6)
          h1 = (h `xor` fromIntegral q) * 16777619
          hi = floor (i2d q / 4294967296) :: Int
      in (h1 `xor` fromIntegral hi) * 16777619
