-- ============================================
-- 83-00 育ち方の 3 つの型 ─ 完成した形を描くのではなく、小さな規則をくり返して形を「育てる」。
-- 左：まわりにくっつく（付着）。中：先が伸びて分かれる（枝分かれ）。右：押し合って広がる（膨張）。
-- 3 つとも、規則は数行だけ。どれも同じ種なら同じ形に育つ（2 つの化学物質で模様が育つ反応拡散はシリーズ 3 の 04 へ）
-- 操作：スペース 一時停止 / N 新しい種 / R 最初から / S 画像を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns, RankNTypes #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (foldM, forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import qualified Data.IntMap.Strict as IM
import Data.List (foldl', sortBy)
import Data.Ord (comparing)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Int (Int32)
import Data.Word (Word32, Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

na0, capA, capC :: Int
na0 = 161                                     -- ★ 左のマス目の大きさ
capA = 2600                                   -- ★ 左の粒の上限
capC = 420                                    -- ★ 右の点の上限

pB :: ScP
pB = ScP { pDi = 90, pDk = 9, pLen = 6, pCap = 2500 }     -- ★ 中：影響の半径、消える半径、1 回に伸びる長さ、点の上限

pC :: DgP
pC = DgP { pR = 12, pMaxE = 7, pKA = 0.25, pKR = 0.5, pKL = 0.12, pDgCap = capC, pIns = 0 }   -- ★ 右：押し合う半径、辺の最大の長さ、強さ、点の上限

data World = World
  { wSeed   :: !Int
  , wA      :: !Dla                -- 左：付着（DLA）
  , wB      :: !Sc                 -- 中：枝分かれ（空間コロニゼーション）
  , wC      :: !Dg                 -- 右：膨張（差分成長）
  , wPaused :: !Bool
  , wPw     :: !Int                -- 1 つの画面の幅
  , wFrame  :: !Int
  , wTest   :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "83-00 Three ways to grow" (restart 1280 1 (World 1 dla0 sc0 dg0 False 0 0 [])))
  { skBack  = col bgc
  , skStart = \env -> do
      let rs = selfTest
      printSelfTest rs
      pure (restart (envW env) 1 (World 1 dla0 sc0 dg0 False 0 0 rs))
  , skStep  = \_ _ w -> pure (step w)
  , skDraw  = draw
  , skEvent = event }
  where dla0 = makeDla 5 1 1 1
        sc0 = makeSC [] [] [] [] pB
        dg0 = makeDG 0 0 1 3 1 pC

-- 中の引きつける点：上のほうの丸い範囲に n 個
attractorsIn :: Double -> Double -> Int -> Int -> ([Double], [Double])
attractorsIn w h n sd = go (rngOf sd) n [] []
  where
    go g k xs ys
      | k <= 0 = (reverse xs, reverse ys)
      | otherwise =
          let (u, g1) = rndOf g
              (v, g2) = rndOf g1
              x = u * w
              y = v * h
          in if hypot (x - w / 2) ((y - h * 0.38) * 1.15) < w * 0.42 then go g2 (k - 1) (x : xs) (y : ys) else go g2 k xs ys

restart :: Float -> Int -> World -> World
restart width sd w =
  let pw = floor ((width - 100) / 3) :: Int
      a = makeDla na0 sd 1 capA
      (ax, ay) = attractorsIn (i2d pw) 460 420 (sd + 100)
      b = makeSC ax ay [i2d pw / 2] [455] pB
      c = makeDG (i2d pw / 2) 230 26 30 (sd + 200) pC
  in w { wSeed = sd, wA = a, wB = b, wC = c, wPw = pw }

-- 粒の色：早くくっついた粒ほどこげ茶、新しいほどサンゴ色
imgOf :: Dla -> Picture
imgOf a = pixPic na0 na0 (\x y -> let k = U.unsafeIndex (dOcc a) (y * na0 + x)
                                  in if k < 0 then panelc else mixCol ink coral (i2d k / i2d capA))

step :: World -> World
step w
  | wPaused w = w
  | otherwise =
      let fr = wFrame w + 1
          (a, _) = dlaRun (wA w) 9000
          b = if fr `mod` 2 == 0 then fst (scStep (wB w)) else wB w
          c0 = wC w
          c1 = dgStep (not (dgDone c0)) c0
          c = dgStep (not (dgDone c1)) c1
      in w { wA = a, wB = b, wC = c, wFrame = fr }

draw :: Env -> World -> Picture
draw env w =
  let pw = i2f (wPw w)
      top = 96
      hh = 460
      xs = [40, 50 + pw, 60 + 2 * pw]
      x0 = xs !! 0
      x1 = xs !! 1
      x2 = xs !! 2
      s = min pw hh - 20
      a = wA w
      b = wB w
      c = wC w
      th = scThick b
      -- 中：枝分かれ
      mid = Translate x1 top (Pictures
        [ Color (colA 70 leaf) (Pictures [ circleAt (f2 (scAx b U.! i)) (f2 (scAy b U.! i)) 3 | i <- [0 .. U.length (scAx b) - 1], scAlive b U.! i ])
        , Color (col ink) (Pictures [ lineW (min 9 (0.8 + 0.35 * sqrt (f2 (th U.! i)))) (f2 (scNx b U.! q), f2 (scNy b U.! q)) (f2 (scNx b U.! i), f2 (scNy b U.! i))
                                    | i <- [0 .. U.length (scNx b) - 1], let q = scPar b U.! i, q >= 0 ]) ])
      -- 右：膨張（へこんだ形なので、中は画素で塗る）
      ring' = [ (clampv x 2 (i2d (wPw w) - 2), clampv y 2 (hh' - 2)) | (x, y) <- zip (U.toList (dgXs c)) (U.toList (dgYs c)) ]
      hh' = 460 :: Double
      k = 3
      iw = wPw w `div` 3
      ih = 460 `div` 3
      mask = polyMask iw ih k 0 0 ring'
      fillC = mixCol panelc leaf (40 / 255)
      right = Translate x2 top (Pictures
        [ placePix 0 0 (i2f iw * 3) (i2f ih * 3) iw ih (pixPic iw ih (\i j -> if mask U.! (j * iw + i) then fillC else panelc))
        , Color (col leaf) (polyline 2 [ (f2 x, f2 y) | (x, y) <- ring' ++ take 1 ring' ]) ])
      rules =
        [ ("Stick: attach to the cluster", coral, ["1. Release a walker outside", "2. It wanders at random", "3. Touching the cluster, it sticks"], "particles " ++ show (dCount a) ++ " / " ++ show capA)
        , ("Branch: tips grow and split", ink, ["1. Leaves pull the nearest branch", "2. It grows a step toward them", "3. Reached leaves disappear"], "branch points " ++ show (U.length (scNx b)) ++ "   leaves left " ++ show (scNAlive b))
        , ("Push: press and spread out", leaf, ["1. Too-close points push apart", "2. Neighbours pull and line up", "3. Long edges get a new point"], "points " ++ show (U.length (dgXs c)) ++ " / " ++ show capC ++ (if dgDone c then " (cap)" else "")) ]
  in view env
       [ paperBoard env
       , hudTitle env "Three ways to grow: stick, branch, push and spread" "Space pause   N new seed   R restart   S save image   (all three just repeat the few rules written below)"
       , Pictures [ panelBox x top pw hh | x <- xs ]
       , placePix (x0 + (pw - s) / 2) (top + (hh - s) / 2) s s na0 na0 (imgOf a)
       , mid
       , right
       , Pictures [ Pictures ([ note t x y cc 18 ] ++ [ note l x (y + 28 + i2f i * 22) ink 14 | (i, l) <- zip [0 :: Int ..] ls ] ++ [ note st x (y + 28 + 3 * 22 + 6) dimc 14 ])
                  | ((t, cc, ls, st), x) <- zip rules xs, let y = top + hh + 34 ]
       , note ("Same seed -> same shape every time (seed " ++ show (wSeed w) ++ "). N changes the seed: same rules, a different shape") 40 (envH env - 40) dimc 14
       , drawSelfTest env (wTest w) ]

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (SpecialKey KeySpace) Down _ _ -> pure w { wPaused = not (wPaused w) }
  EventKey (Char ch) Down _ _
    | ch `elem` "nN" -> pure (restart (envW env) (wSeed w + 1) w)
    | ch `elem` "rR" -> pure (restart (envW env) (wSeed w) w)
    | ch `elem` "sS" -> do { saveSvg "growth_rules" env (draw env w); pure w }
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. N で何度か種を変えよう。3 つの型それぞれ、何が毎回同じで、何が毎回ちがう？
-- 2. pB の pDk（消える半径）を 4 や 20 にすると、枝の細かさはどう変わる？
-- 3. pC の pR（押し合う半径）を 20 にすると、ひだは大きくなる？小さくなる？
-- 4. 3 つの規則を言葉だけで友だちに説明して、紙の上で 5 手ずつ育ててみよう

-- ---- 自己テスト（p5.js 版と同じ項目）
selfTest :: [(String, Bool)]
selfTest =
  let a = dlaGrowAll 100000 (makeDla 101 5 1 400)
      b = dlaGrowAll 100000 (makeDla 101 5 1 400)
      c = dlaGrowAll 100000 (makeDla 101 6 1 400)
      (ax, ay) = attractorsIn 360 460 300 9
      grow t = go (0 :: Int) t where go k s = if k >= 400 || scDone s then s else go (k + 1) (fst (scStep s))
      t1 = grow (makeSC ax ay [180] [455] pB)
      t2 = grow (makeSC ax ay [180] [455] pB)
      g = iterate (dgStep True) (makeDG 180 230 22 24 3 pC) !! 220
      xs = dgXs g
      ys = dgYs g
      n = U.length xs
      pt i = (xs U.! (i `mod` n), ys U.! (i `mod` n))
      crossed = or [ segCross x1 y1 x2 y2 x3 y3 x4 y4 0 | i <- [0 .. n - 1], j <- [i + 2 .. n - 1], not (i == 0 && j == n - 1)
                   , let (x1, y1) = pt i, let (x2, y2) = pt (i + 1), let (x3, y3) = pt j, let (x4, y4) = pt (j + 1) ]
      area = foldl' (\s i -> let (xi, yi) = pt i; (xj, yj) = pt (i + 1) in s + (xi * yj - xj * yi)) 0 [0 .. n - 1]
  in [ ("付着：同じ種 → 同じ形（埋まったマスのハッシュが同じ）、ちがう種 → ちがう形", occHash (dOcc a) == occHash (dOcc b) && occHash (dOcc a) /= occHash (dOcc c))
     , ("付着：400 粒すべてが、まん中からつながっている", dCount a >= 400 && floodCount (dOcc a) (dN a) (dC a * dN a + dC a) == dCount a)
     , ("枝分かれ：同じ点の並び → 同じ枝（座標を 1e-6 に丸めたハッシュ）", scHash t1 == scHash t2 && U.length (scNx t1) > 20)
     , ("枝分かれ：葉の点が消えたのは、枝の点が消える半径 dk 以内に来たときだけ（総当たりで確かめる）", scKillsOk t1)
     , ("膨張：220 回育てても、閉じた線は自分と交差しない（辺の組を総当たり）", n > 60 && not crossed)
     , ("膨張：囲む面積は、はじめの円より大きくなった", abs (area / 2) > pi * 22 * 22 * 1.5) ]

-- ==================================================
-- ここから下は「育てる道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32。育てるものごとに自分の乱数の列（Rng）を持つ
-- ==================================================
-- ---- 色と小さな道具（標本箱：あたたかいクリーム色の台紙に、こげ茶の文字。サンゴ色（明るめ）と葉の緑（暗め）で明るさを変える）
type RGB = (Float, Float, Float)

bgc, ink, coral, leaf, ochre, slate, plum, dimc, panelc, linec, gridc :: RGB
bgc = (244, 238, 224)                         -- 台紙（クリーム色）
ink = (62, 44, 32)                            -- 文字（こげ茶）
coral = (222, 104, 80)
leaf = (58, 122, 68)
ochre = (196, 146, 58)
slate = (78, 110, 140)
plum = (140, 84, 120)
dimc = (128, 108, 90)
panelc = (250, 246, 236)
linec = (204, 190, 168)
gridc = (235, 227, 210)

-- 2 つの色のあいだ（t は 0〜1 にはさむ）
mixCol :: RGB -> RGB -> Double -> RGB
mixCol (a0, a1, a2) (b0, b1, b2) t0 = let t = f2 (clampv t0 0 1) in (a0 + (b0 - a0) * t, a1 + (b1 - a1) * t, a2 + (b2 - a2) * t)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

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

-- 2 つの数の Math.hypot（hypotJs [a, b] と同じ計算を、リストを作らずに）
hypot :: Double -> Double -> Double
hypot a b
  | isInfinite a || isInfinite b = 1 / 0
  | isNaN a || isNaN b = 0 / 0
  | mx == 0 = 0
  | otherwise = sqrt p2 * mx
  where
    aa = abs a
    ab = abs b
    mx = if ab > aa then ab else aa
    n1 = aa / mx
    su1 = n1 * n1 - 0
    p1 = 0 + su1
    c1 = (p1 - 0) - su1
    n2 = ab / mx
    su2 = n2 * n2 - c1
    p2 = p1 + su2
{-# INLINE hypot #-}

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
-- 1 つの乱数の列から 1 つ引く（p5.js 版の rndOf(r)）→ (0〜1 の値, 進んだ列)
rndOf :: Rng -> (Double, Rng)
rndOf (Rng s) = let a = s + 0x6d2b79f5 in (rndOut a, Rng a)

-- 0〜n−1 の整数（p5.js 版の rndIntOf）
rndIntOf :: Rng -> Int -> (Int, Rng)
rndIntOf g n = let (u, g') = rndOf g in (min (n - 1) (floorI (u * i2d n)), g')

rngW :: Rng -> Word32
rngW (Rng s) = s

-- 整数を 1 つずつ混ぜるハッシュ（FNV 風。p5.js 版の hashInts、hashStart）
hashInts :: Word32 -> Int -> Word32
hashInts h v = (h `xor` fromIntegral v) * 16777619

hashStart :: Word32
hashStart = 2166136261

-- 小数は 1e-6 に丸めてからハッシュに入れる（Math.round(v·1e6)）
q6 :: Double -> Int
q6 v = jsRound (v * 1e6)

-- ---- 空間ハッシュ：平面を一辺 cs のマスに分けて、点の番号をマスごとに覚える。近くの点だけを調べれば済む（全部の組を調べない）
data SHash = SHash { shCs :: !Double, shM :: !(IM.IntMap [Int]) }

makeHash :: Double -> SHash
makeHash cs = SHash cs IM.empty

hashKey :: Int -> Int -> Int
hashKey ix iy = (ix + 32768) * 65536 + (iy + 32768)

-- 番号 i の点 (x, y) を入れる（同じマスの中は入れた順）
hashAdd :: Double -> Double -> Int -> SHash -> SHash
hashAdd x y i (SHash cs m) = SHash cs (IM.insertWith (\new old -> old ++ new) (hashKey (floorI (x / cs)) (floorI (y / cs))) [i] m)

-- 点を 0, 1, 2, … の順に全部入れたハッシュ
hashBuild :: Double -> U.Vector Double -> U.Vector Double -> SHash
hashBuild cs xs ys =
  let n = U.length xs
      ins m i = IM.insertWith (++) (hashKey (floorI (U.unsafeIndex xs i / cs)) (floorI (U.unsafeIndex ys i / cs))) [i] m
  in SHash cs (foldl' ins IM.empty [n - 1, n - 2 .. 0])

-- (x, y) から r 以内かもしれない点の番号を、p5.js 版と同じ順に左たたみ込み（距離は呼ぶ側で確かめる）
hashFold :: SHash -> Double -> Double -> Double -> (b -> Int -> b) -> b -> b
hashFold (SHash cs m) x y r f z0 =
  let x0 = floorI ((x - r) / cs)
      x1 = floorI ((x + r) / cs)
      y0 = floorI ((y - r) / cs)
      y1 = floorI ((y + r) / cs)
      goX !z ix | ix > x1 = z
                | otherwise = goX (goY z ix y0) (ix + 1)
      goY !z ix iy | iy > y1 = z
                   | otherwise = goY (case IM.lookup (hashKey ix iy) m of
                                        Nothing -> z
                                        Just ids -> foldl' f z ids) ix (iy + 1)
  in goX z0 x0

-- r 以内でいちばん近い点 →（番号, 距離）。なければ (−1, ∞)。同じ距離なら小さい番号
nearestIn :: SHash -> (Int -> Double) -> (Int -> Double) -> Double -> Double -> Double -> (Int, Double)
nearestIn h xOf yOf x y r =
  let step (!best, !bd) i = let d = hypot (xOf i - x) (yOf i - y)
                            in if d <= bd && (best < 0 || d < bd || i < best) then (i, d) else (best, bd)
      (b, dd) = hashFold h x y r step (-1, r)
  in if b < 0 then (-1, 1 / 0) else (b, dd)

-- ---- マス目の上で育てる道具（N × N のマス。番号 i = y·N + x。occ はくっついた順番、空きは −1）
-- 拡散律速凝集（DLA）：まん中に 1 粒。歩く粒子を円から放し、かたまりのとなりに来たらくっつく
data Dla = Dla
  { dN, dC, dCap      :: !Int
  , dStick            :: !Double
  , dRng              :: !Rng
  , dOcc              :: !(U.Vector Int)
  , dCount            :: !Int
  , dRmax, dSr2       :: !Double       -- いちばん遠い粒の距離、中心からの距離の 2 乗の合計（回転半径に使う）
  , dWx, dWy          :: !Int          -- 歩いている粒子
  , dWalking, dDone   :: !Bool
  , dSteps            :: !Int }

makeDla :: Int -> Int -> Double -> Int -> Dla
makeDla n sd stick cap =
  let c = n `div` 2
      d0 = Dla n c cap stick (rngOf sd) (U.replicate (n * n) (-1)) 0 0 0 0 0 False False 0
  in fst (dlaWith d0 (\o -> do { d <- dlaStickAt o d0 c c; pure (d, ()) }))

-- くっつける（数・半径・止まる判定も）
dlaStickAt :: UM.MVector s Int -> Dla -> Int -> Int -> ST s Dla
dlaStickAt o st x y = do
  UM.write o (y * dN st + x) (dCount st)
  let cnt = dCount st + 1
      fx = i2d (x - dC st)
      fy = i2d (y - dC st)
      rm = max (dRmax st) (hypot fx fy)
      done = cnt >= dCap st || rm >= i2d (dN st) / 2 - 12              -- ★ 上限：粒の数か、かたまりの大きさ
  pure st { dCount = cnt, dRmax = rm, dSr2 = dSr2 st + (fx * fx + fy * fy), dDone = done || dDone st }

-- occ を書きかえられる形にして f を実行し、元の形に戻す
dlaWith :: Dla -> (forall s. UM.MVector s Int -> ST s (Dla, a)) -> (Dla, a)
dlaWith st f = runST $ do
  o <- U.thaw (dOcc st)
  (st', r) <- f o
  occ <- U.unsafeFreeze o
  pure (st' { dOcc = occ }, r)

-- 歩数 budget だけ進める → (進んだ状態, このあいだにくっついた粒 [(x, y, 番号)])
-- （速さのために、歩いている粒子の位置と乱数はループの引数で持ち、くっついたときだけ状態をまとめ直す）
dlaRun :: Dla -> Int -> (Dla, [(Int, Int, Int)])
dlaRun st0 budget0 = dlaWith st0 (\o -> outer o st0 budget0 [])
  where
    n = dN st0
    c = dC st0
    nd = i2d n
    outer o !st !budget acc
      | budget <= 0 || dDone st = pure (st, reverse acc)
      | otherwise = walk o st (dRng st) (dWx st) (dWy st) (dWalking st) (dSteps st) budget acc
    -- 1 歩ずつ。g = 乱数、(wx, wy) = 粒子、wk = 歩いているか、sp = 歩いた歩数の合計
    walk o !st !g !wx !wy !wk !sp !budget acc
      | budget <= 0 = pure (st { dRng = g, dWx = wx, dWy = wy, dWalking = wk, dSteps = sp }, reverse acc)
      | not wk = let (u, g1) = rndOf g                                               -- かたまりのすぐ外の円の上から放す
                     a = u * 2 * pi
                     r0 = dRmax st + 5
                 in walk' o st g1 (c + jsRound (r0 * cos a)) (c + jsRound (r0 * sin a)) sp budget acc
      | otherwise = walk' o st g wx wy sp budget acc
    walk' o !st !g !wx !wy !sp0 !budget acc = do
      let dx = i2d (wx - c)
          dy = i2d (wy - c)
          r = hypot dx dy
          rmax = dRmax st
          kill = min (nd / 2 - 3) (rmax * 2 + 30)
          sp = sp0 + 1
          b1 = budget - 1
      if r > kill then walk o st g wx wy False sp b1 acc                              -- 遠くへ行きすぎた粒は消して、放し直す
      else if r > rmax + 8 then do                                                     -- かたまりから遠いときは大またで（まだ当たらない距離だけ）
        let j = i2d (floorI (r - rmax - 6))
            (u, g1) = rndOf g
            a = u * 2 * pi
        walk o st g1 (clampI (jsRound (i2d wx + j * cos a)) 2 (n - 3)) (clampI (jsRound (i2d wy + j * sin a)) 2 (n - 3)) True sp b1 acc
      else do
        let (k, g1) = rndIntOf g 4
            nx = wx + (case k of { 0 -> 1; 1 -> -1; _ -> 0 })
            ny = wy + (case k of { 2 -> 1; 3 -> -1; _ -> 0 })
        if nx < 1 || ny < 1 || nx > n - 2 || ny > n - 2 then walk o st g1 wx wy False sp b1 acc
        else do
          here <- UM.unsafeRead o (ny * n + nx)
          if here >= 0 then walk o st g1 wx wy True sp b1 acc                         -- かたまりの上には乗らない
          else do
            t <- touchM o n nx ny
            if not t then walk o st g1 nx ny True sp b1 acc
            else do
              let (ok, g2) = if dStick st >= 1 then (True, g1) else let (v, g') = rndOf g1 in (v < dStick st, g')
              if ok then do                                                            -- となりに来た → 粘り stick の確率でくっつく
                st5 <- dlaStickAt o st { dRng = g2, dWx = nx, dWy = ny, dWalking = False, dSteps = sp } nx ny
                outer o st5 b1 ((nx, ny, dCount st5 - 1) : acc)
              else walk o st g2 nx ny True sp b1 acc

-- 上下左右のどれかがかたまりか
touchM :: UM.MVector s Int -> Int -> Int -> Int -> ST s Bool
touchM o n x y = do
  let i = y * n + x
  a <- UM.unsafeRead o (i - 1)
  b <- UM.unsafeRead o (i + 1)
  c <- UM.unsafeRead o (i - n)
  d <- UM.unsafeRead o (i + n)
  pure (a >= 0 || b >= 0 || c >= 0 || d >= 0)

-- 止まるまで（または budget を step 回）育てる
dlaGrowAll :: Int -> Dla -> Dla
dlaGrowAll budget st = if dDone st then st else dlaGrowAll budget (fst (dlaRun st budget))

-- くっついた順の粒の位置 [(x, y)]（p5.js 版の st.xs, st.ys）
dlaPts :: Dla -> [(Int, Int)]
dlaPts st =
  let n = dN st
      order = U.create (do v <- UM.replicate (dCount st) 0
                           U.imapM_ (\i k -> when (k >= 0 && k < dCount st) (UM.write v k i)) (dOcc st)
                           pure v)
  in [ (i `mod` n, i `div` n) | i <- U.toList order ]

clampI :: Int -> Int -> Int -> Int
clampI v a b = if v < a then a else if v > b then b else v

-- 埋まったマス（−1 でない）だけのハッシュ
occHash :: U.Vector Int -> Word32
occHash occ = U.ifoldl' (\h i k -> if k >= 0 then hashInts (hashInts h i) k else h) hashStart occ

-- エデン成長：かたまりの縁（となりの空きマス）から 1 つ選んで埋める
data Eden = Eden
  { eN, eCap, eCount, eFlen :: !Int
  , eRng          :: !Rng
  , eDone         :: !Bool
  , eOcc, eFront  :: !(U.Vector Int)   -- 埋まった順番（空きは −1）、縁のマスのリスト（はじめの eFlen 個）
  , eInF          :: !(U.Vector Bool) }

-- 書きかえられる形のエデン（ST の中で使う）
data MEden s = MEden { meOcc, meFront :: UM.MVector s Int, meInF :: UM.MVector s Bool }

makeEden :: Int -> Int -> Int -> Eden
makeEden n sd cap =
  let e0 = Eden n cap 0 0 (rngOf sd) False (U.replicate (n * n) (-1)) (U.replicate (n * n) 0) (U.replicate (n * n) False)
  in fst (edenWith e0 (\m -> do { e <- edenFill m e0 ((n `div` 2) * n + n `div` 2); pure (e, ()) }))

edenWith :: Eden -> (forall s. MEden s -> ST s (Eden, a)) -> (Eden, a)
edenWith e f = runST $ do
  o <- U.thaw (eOcc e)
  fr <- U.thaw (eFront e)
  inf <- U.thaw (eInF e)
  (e', r) <- f (MEden o fr inf)
  o' <- U.unsafeFreeze o
  fr' <- U.unsafeFreeze fr
  inf' <- U.unsafeFreeze inf
  pure (e' { eOcc = o', eFront = fr', eInF = inf' }, r)

-- マス i を埋めて、となりの空きマスを縁のリストに足す
edenFill :: MEden s -> Eden -> Int -> ST s Eden
edenFill m e i = do
  let n = eN e
  UM.write (meOcc m) i (eCount e)
  let add !fl j = do
        let x = j `mod` n
            y = j `div` n
        if x < 1 || y < 1 || x > n - 2 || y > n - 2 then pure fl else do
          o <- UM.read (meOcc m) j
          f <- UM.read (meInF m) j
          if o >= 0 || f then pure fl else do
            UM.write (meInF m) j True
            UM.write (meFront m) fl j
            pure (fl + 1)
  fl <- foldM add (eFlen e) [i - 1, i + 1, i - n, i + n]
  let cnt = eCount e + 1
  pure e { eCount = cnt, eFlen = fl, eDone = eDone e || cnt >= eCap e || fl == 0 }

-- 縁のマスを 1 つ（どれも同じ確率で）選んで埋める → (状態, 埋めたマス。止まっていれば −1)
edenStepM :: MEden s -> Eden -> ST s (Eden, Int)
edenStepM m e
  | eDone e = pure (e, -1)
  | otherwise = do
      let (k, g) = rndIntOf (eRng e) (eFlen e)
      i <- UM.read (meFront m) k
      lastI <- UM.read (meFront m) (eFlen e - 1)
      UM.write (meFront m) k lastI
      UM.write (meInF m) i False
      e' <- edenFill m e { eRng = g, eFlen = eFlen e - 1 } i
      pure (e', i)

-- k 回（止まるまで）くり返す → (状態, 埋めたマスのリスト)
edenRun :: Int -> Eden -> (Eden, [Int])
edenRun k e0 = edenWith e0 (\m -> go m e0 k [])
  where go m !e j acc = if j <= 0 || eDone e then pure (e, reverse acc)
                        else do { (e', i) <- edenStepM m e; go m e' (j - 1) (i : acc) }

edenGrowAll :: Eden -> Eden
edenGrowAll e = fst (edenRun maxBound e)

edenFrontList :: Eden -> [Int]
edenFrontList e = U.toList (U.take (eFlen e) (eFront e))

-- start から上下左右に、埋まったマスだけをたどって届く数
floodCount :: U.Vector Int -> Int -> Int -> Int
floodCount occ n start
  | start < 0 || start >= U.length occ || occ U.! start < 0 = 0
  | otherwise = runST $ do
      seen <- UM.replicate (n * n) False
      UM.write seen start True
      let go [] !c = pure c
          go (i : stk) !c = do
            let cand = [ j | j <- [i - 1, i + 1, i - n, i + n], j >= 0, j < n * n, U.unsafeIndex occ j >= 0, abs (j `mod` n - i `mod` n) <= 1 ]
            new <- foldM (\acc j -> do { s <- UM.read seen j; if s then pure acc else UM.write seen j True >> pure (j : acc) }) [] cand
            go (reverse new ++ stk) (c + 1)
      go [start] 0

-- 一辺 L の正方形を一辺 s の箱に分け、1 マスでも入っている箱の数
boxCount :: (Int -> Int -> Bool) -> Int -> Int -> Int -> Int -> Int
boxCount isOn x0 y0 l s =
  length [ () | by <- [0, s .. l - 1], bx <- [0, s .. l - 1]
              , or [ isOn (x0 + x) (y0 + y) | y <- [by .. by + s - 1], x <- [bx .. bx + s - 1] ] ]

-- 最小二乗の直線 y = a + b·x → (a, b)
lineFit :: [Double] -> [Double] -> (Double, Double)
lineFit xs ys =
  let n = i2d (length xs)
      mx = foldl' (\s x -> s + x / n) 0 xs
      my = foldl' (\s y -> s + y / n) 0 ys
      sxy = foldl' (\s (x, y) -> s + (x - mx) * (y - my)) 0 (zip xs ys)
      sxx = foldl' (\s x -> s + (x - mx) * (x - mx)) 0 xs
      b = if sxx > 0 then sxy / sxx else 0
  in (my - b * mx, b)

-- ボックスカウント次元：log(箱の数) と log(1/s) の直線の傾き → (次元, lx, ly, 箱の数)
data BoxDim = BoxDim { bdDim :: !Double, bdLx, bdLy :: [Double], bdCnt :: [Int] }

boxDim :: (Int -> Int -> Bool) -> Int -> Int -> Int -> [Int] -> BoxDim
boxDim isOn x0 y0 l sizes =
  let cnt = [ boxCount isOn x0 y0 l s | s <- sizes ]
      lx = [ log (1 / i2d s) | s <- sizes ]
      ly = [ log (i2d (max 1 c)) | c <- cnt ]
  in BoxDim (snd (lineFit lx ly)) lx ly cnt

-- 質量–半径の次元：中心から半径 r の円に入る粒の数 ∝ r^D。r = 4 から rmax/2 まで 1.25 倍ずつ
massDim :: Dla -> Double
massDim st =
  let c = dC st
      d2 = U.fromList (sortBy compare [ i2d ((x - c) * (x - c) + (y - c) * (y - c)) | (x, y) <- dlaPts st ])
      rs = takeWhile (<= dRmax st * 0.5) (iterate (* 1.25) 4)
      go _ [] = []
      go j (r : more) = let j' = adv j r in (log r, log (i2d j')) : go j' more
      adv j r = if j < U.length d2 && U.unsafeIndex d2 j <= r * r then adv (j + 1) r else j
      pts = go 0 rs
  in if length pts >= 3 then snd (lineFit (map fst pts) (map snd pts)) else 0 / 0

-- ---- 空間コロニゼーション：引きつける点（葉の位置）に向かって枝が伸び、枝の先が近くまで来た点は消える
-- ScP { 影響の半径 di, 消える半径 dk, 1 回に伸びる長さ len, 枝の点の上限 cap }
data ScP = ScP { pDi, pDk, pLen :: !Double, pCap :: !Int }

data Sc = Sc
  { scAx, scAy     :: !(U.Vector Double)  -- 引きつける点
  , scAlive        :: !(U.Vector Bool)
  , scNAlive       :: !Int
  , scNx, scNy     :: !(U.Vector Double)  -- 枝の点
  , scPar, scDepth :: !(U.Vector Int)     -- 親の番号（根は −1）、根からの段数
  , scP            :: !ScP
  , scH            :: !SHash
  , scDone         :: !Bool
  , scKills        :: [(Int, Double, Int)] -- 消えた点の記録（点の番号, 距離, そのときの枝の点の数）。新しい順
  , scAge, scIdle  :: !Int }

makeSC :: [Double] -> [Double] -> [Double] -> [Double] -> ScP -> Sc
makeSC ax ay rx ry p =
  let s0 = Sc (U.fromList ax) (U.fromList ay) (U.replicate (length ax) True) (length ax) U.empty U.empty U.empty U.empty p
              (makeHash (max 4 (pDi p / 2))) False [] 0 0
  in scAddMany s0 [ (x, y, -1) | (x, y) <- zip rx ry ]

-- 枝の点をまとめて足す（親の番号つき。親はもうある点か −1）
scAddMany :: Sc -> [(Double, Double, Int)] -> Sc
scAddMany st new =
  let n0 = U.length (scNx st)
      h = foldl' (\hh (k, (x, y, _)) -> hashAdd x y (n0 + k) hh) (scH st) (zip [0 ..] new)
  in st { scNx = scNx st U.++ U.fromList [ x | (x, _, _) <- new ], scNy = scNy st U.++ U.fromList [ y | (_, y, _) <- new ]
        , scPar = scPar st U.++ U.fromList [ q | (_, _, q) <- new ]
        , scDepth = scDepth st U.++ U.fromList [ if q < 0 then 0 else scDepth st U.! q + 1 | (_, _, q) <- new ], scH = h }

-- r 以内でいちばん近い枝の点（空間ハッシュで）→ (番号, 距離)。xOf yOf = 番号 → 座標
scNearestBy :: SHash -> (Int -> Double) -> (Int -> Double) -> Double -> Double -> Double -> (Int, Double)
scNearestBy h xOf yOf x y r =
  let rr = r * r
      step (!best, !bd) i = let d2 = sq (xOf i - x) + sq (yOf i - y)
                            in if d2 <= rr && (d2 < bd || (d2 == bd && i < best)) then (i, d2) else (best, bd)
      (b, bd') = hashFold h x y r step (-1, 1 / 0)
  in (b, sqrt bd')

sq :: Double -> Double
sq v = v * v

scNearest :: Sc -> Double -> Double -> Double -> (Int, Double)
scNearest st = scNearestBy (scH st) (U.unsafeIndex (scNx st)) (U.unsafeIndex (scNy st))

-- 1 回ぶん育てる → (状態, 増えた枝の点の数)
scStep :: Sc -> (Sc, Int)
scStep st
  | scDone st = (st, 0)
  | otherwise =
      let p = scP st
          n0 = U.length (scNx st)
          nxv = scNx st
          nyv = scNy st
          na = U.length (scAx st)
          -- 1. 葉の点ごとに、いちばん近い枝の点を探す。枝の先が届いた点は消える（記録も残す）
          visit (dead, kills, pulls) a
            | not (U.unsafeIndex (scAlive st) a) = (dead, kills, pulls)
            | i < 0 = (dead, kills, pulls)
            | d <= pDk p = (a : dead, (a, d, n0) : kills, pulls)
            | otherwise = (dead, kills, (i, (axa - U.unsafeIndex nxv i) / d, (aya - U.unsafeIndex nyv i) / d) : pulls)
            where axa = U.unsafeIndex (scAx st) a
                  aya = U.unsafeIndex (scAy st) a
                  (i, d) = scNearest st axa aya (pDi p)
          (dead, kills', pullsRev) = foldl' visit ([], scKills st, []) [0 .. na - 1]
          nKilled = length dead
          pulls = reverse pullsRev
          alive1 = scAlive st U.// [ (a, False) | a <- dead ]
          nAlive1 = scNAlive st - nKilled
          sx = U.accum (+) (U.replicate n0 0) [ (i, vx) | (i, vx, _) <- pulls ]
          sy = U.accum (+) (U.replicate n0 0) [ (i, vy) | (i, _, vy) <- pulls ]
          cnt = U.accum (+) (U.replicate n0 (0 :: Int)) [ (i, 1) | (i, _, _) <- pulls ]
          -- 2. 引っぱられた枝の点から、その向きに len だけ伸ばす（足した点もすぐ近さの判定に使う）
          grow (h, nm, new, k) i
            | n0 + k >= pCap p || U.unsafeIndex cnt i == 0 = (h, nm, new, k)
            | l < 1e-6 = (h, nm, new, k)                                                     -- 反対向きの点どうしが打ち消したら、伸ばさない
            | fst (scNearestBy h xOf yOf x y (pLen p * 0.3)) >= 0 = (h, nm, new, k)          -- すでに同じ場所に点がある（行ったり来たり）→ 足さない
            | otherwise = (hashAdd x y (n0 + k) h, IM.insert (n0 + k) (x, y) nm, (x, y, i) : new, k + 1)
            where vx = U.unsafeIndex sx i
                  vy = U.unsafeIndex sy i
                  l = hypot vx vy
                  x = U.unsafeIndex nxv i + (pLen p * vx) / l
                  y = U.unsafeIndex nyv i + (pLen p * vy) / l
                  xOf j = if j < n0 then U.unsafeIndex nxv j else fst (IM.findWithDefault (0, 0) j nm)
                  yOf j = if j < n0 then U.unsafeIndex nyv j else snd (IM.findWithDefault (0, 0) j nm)
          (h1, _, newRev, added1) = foldl' grow (scH st, IM.empty, [], 0 :: Int) [0 .. n0 - 1]
          new = reverse newRev
          st2 = st { scNx = nxv U.++ U.fromList [ x | (x, _, _) <- new ], scNy = nyv U.++ U.fromList [ y | (_, y, _) <- new ]
                   , scPar = scPar st U.++ U.fromList [ q | (_, _, q) <- new ]
                   , scDepth = scDepth st U.++ U.fromList [ U.unsafeIndex (scDepth st) q + 1 | (_, _, q) <- new ]
                   , scH = h1, scAlive = alive1, scNAlive = nAlive1, scKills = kills' }
          -- 3. まだどの点にも届かない → いちばん新しい先端を、点のまん中へ伸ばす（幹）
          (st3, added2) =
            if null pulls && nAlive1 > 0 && U.length (scNx st2) < pCap p then
              let (mx, my, c) = foldl' (\(u, v, m) a -> if U.unsafeIndex alive1 a then (u + U.unsafeIndex (scAx st) a, v + U.unsafeIndex (scAy st) a, m + 1) else (u, v, m)) (0, 0, 0 :: Int) [0 .. na - 1]
                  t = U.length (scNx st2) - 1
                  tx = U.unsafeIndex (scNx st2) t
                  ty = U.unsafeIndex (scNy st2) t
                  l = hypot (mx / i2d c - tx) (my / i2d c - ty)
              in if l > 1e-6 then (scAddMany st2 [(tx + (pLen p * (mx / i2d c - tx)) / l, ty + (pLen p * (my / i2d c - ty)) / l, t)], 1) else (st2, 0)
            else (st2, 0)
          added = added1 + added2
          idle = if added > 0 || nKilled > 0 then 0 else scIdle st + 1
          done = nAlive1 == 0 || U.length (scNx st3) >= pCap p || idle > 20          -- ★ 止まる：点がなくなった・上限・もう伸びない
      in (st3 { scAge = scAge st + 1, scIdle = idle, scDone = done }, added)

-- 枝の太さ：その先にある点の数（パイプのように、先の枝を全部まとめた太さ）
scThick :: Sc -> U.Vector Double
scThick st = U.create $ do
  let n = U.length (scNx st)
  w <- UM.replicate n 1
  forM_ [n - 1, n - 2 .. 0] $ \i -> do
    let q = U.unsafeIndex (scPar st) i
    when (q >= 0) $ do { wi <- UM.read w i; UM.modify w (+ wi) q }
  pure w

scHash :: Sc -> Word32
scHash st = foldl' (\h i -> hashInts (hashInts (hashInts h (q6 (scNx st U.! i))) (q6 (scNy st U.! i))) (scPar st U.! i)) hashStart [0 .. U.length (scNx st) - 1]

-- 消えた点はどれも、消えたときにあった枝の点のどれかから dk 以内（総当たりで確かめる）
scKillsOk :: Sc -> Bool
scKillsOk st = not (null (scKills st)) && all ok (scKills st)
  where ok (a, d, n0) = let ax = scAx st U.! a
                            ay = scAy st U.! a
                            m = foldl' min (1 / 0) [ hypot (scNx st U.! i - ax) (scNy st U.! i - ay) | i <- [0 .. n0 - 1] ]
                        in m <= pDk (scP st) + 1e-9 && abs (m - d) <= 1e-9

-- ---- 差分成長：閉じた折れ線（点の輪）。となりとは引き合い、近すぎる点どうしは押し合い、長くなった辺には点を足す
-- DgP { 押し合う半径 R, この長さを越えた辺は 2 つに分ける maxE, となりへ引く強さ kA, 押す強さ kR, まっすぐにそろえる強さ kL, 点の上限 cap, 何回に 1 回ランダムな辺に点を足すか ins }
data DgP = DgP { pR, pMaxE, pKA, pKR, pKL :: !Double, pDgCap, pIns :: !Int }

data Dg = Dg { dgXs, dgYs :: !(U.Vector Double), dgP :: !DgP, dgRng :: !Rng, dgDone :: !Bool, dgSteps :: !Int }

makeDG :: Double -> Double -> Double -> Int -> Int -> DgP -> Dg
makeDG cx cy r0 n sd p =
  let go g i acc | i >= n = (reverse acc, g)
                 | otherwise = let (u, g') = rndOf g
                                   a = (2 * pi * i2d i) / i2d n
                                   rr = r0 * (1 + 0.08 * (u - 0.5))
                               in go g' (i + 1) ((cx + rr * cos a, cy + rr * sin a) : acc)
      (pts, g1) = go (rngOf sd) 0 []
  in Dg (U.fromList (map fst pts)) (U.fromList (map snd pts)) p g1 False 0

-- 1 回ぶん動かす。grow のときだけ点を足す
dgStep :: Bool -> Dg -> Dg
dgStep grow st =
  let p = dgP st
      xs = dgXs st
      ys = dgYs st
      n = U.length xs
      h = hashBuild (pR p) xs ys
      half = pMaxE p * 0.5
      force i =
        let a = (i + n - 1) `mod` n
            b = (i + 1) `mod` n
            x = U.unsafeIndex xs i
            y = U.unsafeIndex ys i
            xa = U.unsafeIndex xs a
            ya = U.unsafeIndex ys a
            xb = U.unsafeIndex xs b
            yb = U.unsafeIndex ys b
            f0x = 0 + pKL p * ((xa + xb) / 2 - x)                                 -- そろえる：となり 2 つのまん中へ
            f0y = 0 + pKL p * ((ya + yb) / 2 - y)
            pull (fx, fy) j = let xj = U.unsafeIndex xs j
                                  yj = U.unsafeIndex ys j
                                  d = hypot (xj - x) (yj - y)
                              in if d > half then (fx + (pKA p * (xj - x) * (d - half)) / d, fy + (pKA p * (yj - y) * (d - half)) / d) else (fx, fy)
            (f1x, f1y) = pull (pull (f0x, f0y) a) b
            push (!fx, !fy) j =                                                   -- 押し合う：R 以内の点（空間ハッシュで近くだけ）
              if j == i then (fx, fy) else
                let dx = x - U.unsafeIndex xs j
                    dy = y - U.unsafeIndex ys j
                    d = hypot dx dy
                in if d < pR p && d > 1e-9 then let f = (pKR p * (pR p - d)) / pR p / d in (fx + dx * f, fy + dy * f) else (fx, fy)
        in hashFold h x y (pR p) push (f1x, f1y)
      fs = V.generate n force
      lim = pR p * 0.25
      xs1 = U.imap (\i v -> let (fx, fy) = fs V.! i; l = hypot fx fy; m = if l > lim then lim / l else 1 in v + fx * m) xs
      ys1 = U.imap (\i v -> let (fx, fy) = fs V.! i; l = hypot fx fy; m = if l > lim then lim / l else 1 in v + fy * m) ys
      steps = dgSteps st + 1
      cap = pDgCap p
  in if not grow || n >= cap then st { dgXs = xs1, dgYs = ys1, dgSteps = steps, dgDone = dgDone st || n >= cap }
     else
       let split i = let b = (i + 1) `mod` n
                         x = U.unsafeIndex xs1 i
                         y = U.unsafeIndex ys1 i
                         xb = U.unsafeIndex xs1 b
                         yb = U.unsafeIndex ys1 b
                     in (x, y, xb, yb)
           go !i !len acc
             | i >= n = reverse acc
             | otherwise = let (x, y, xb, yb) = split i
                               len1 = len + 1
                           in if len1 + (n - i) <= cap && hypot (xb - x) (yb - y) > pMaxE p                  -- 長い辺のまん中に点を足す
                                then go (i + 1) (len1 + 1) (((x + xb) / 2, (y + yb) / 2) : (x, y) : acc)
                                else go (i + 1) len1 ((x, y) : acc)
           pts = go 0 0 []
           m = length pts
           ins = if pIns p == 0 then 2 else pIns p
           (pts2, g2) = if m < cap && steps `mod` ins == 0                                                     -- ときどき、ランダムな辺にも点を足す（育ち続けるため）
                          then let (k, g) = rndIntOf (dgRng st) m
                                   pv = V.fromList pts
                                   (xk, yk) = pv V.! k
                                   (xb, yb) = pv V.! ((k + 1) `mod` m)
                                   (before, after) = splitAt (k + 1) pts
                               in (before ++ [((xk + xb) / 2, (yk + yb) / 2)] ++ after, g)
                          else (pts, dgRng st)
       in st { dgXs = U.fromList (map fst pts2), dgYs = U.fromList (map snd pts2), dgSteps = steps, dgRng = g2 }

-- 輪の上で skip 個以上はなれた点どうしの、いちばん近い距離（総当たり）
dgMinGap :: Dg -> Int -> Double
dgMinGap st skip =
  let xs = dgXs st
      ys = dgYs st
      n = U.length xs
  in foldl' min (1 / 0) [ hypot (xs U.! i - xs U.! j) (ys U.! i - ys U.! j) | i <- [0 .. n - 1], j <- [i + 1 .. n - 1], min (j - i) (n - (j - i)) >= skip ]

-- ---- 線分の道具
-- 2 本の線分が「本当に交差」しているか（端で触れるだけ・T 字はふくめない）
segCross :: Double -> Double -> Double -> Double -> Double -> Double -> Double -> Double -> Double -> Bool
segCross ax ay bx by cx cy dx dy e =
  let rx = bx - ax
      ry = by - ay
      sx = dx - cx
      sy = dy - cy
      den = rx * sy - ry * sx
      t = ((cx - ax) * sy - (cy - ay) * sx) / den
      u = ((cx - ax) * ry - (cy - ay) * rx) / den
  in abs den >= 1e-12 && t > e && t < 1 - e && u > e && u < 1 - e

-- 線分 a→b が線分 c–d に当たる位置 t（0〜1）。当たらなければ −1
segHitT :: Double -> Double -> Double -> Double -> Double -> Double -> Double -> Double -> Double
segHitT ax ay bx by cx cy dx dy =
  let rx = bx - ax
      ry = by - ay
      sx = dx - cx
      sy = dy - cy
      den = rx * sy - ry * sx
      t = ((cx - ax) * sy - (cy - ay) * sx) / den
      u = ((cx - ax) * ry - (cy - ay) * rx) / den
  in if abs den < 1e-12 then -1 else if t >= 0 && t <= 1 && u >= 0 && u <= 1 then t else -1

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- クリーム色の台紙にうすい方眼（32 ピクセルごと）
paperBoard :: Env -> Picture
paperBoard env =
  let w = envW env
      h = envH env
      grid = [ Line [(x, 0), (x, h)] | k <- [0 .. floor (w / 32) :: Int], let x = i2f k * 32 ]
          ++ [ Line [(0, y), (w, y)] | k <- [0 .. floor (h / 32) :: Int], let y = i2f k * 32 ]
  in Pictures [Color (col bgc) (rectTL 0 0 w h), Color (col gridc) (Pictures grid)]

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

-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w。1 以下は細い線）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> if w <= 1 then Line pts else thickPath w pts
  _ -> Blank

-- 画素の道具（画面の道具のつづき）：小さな画像を配列で計算して、拡大して描く（たくさんの四角を 1 つずつ描くより速い）
-- pixPic iw ih f：iw × ih の画像（f x y = その画素の色 0〜255）。データが変わったときだけ作り直して World にしまう
pixPic :: Int -> Int -> (Int -> Int -> RGB) -> Picture
pixPic iw ih f = let q v = fromIntegral (c8 v) in pixelImage iw ih 1 (\i j -> let (r, g, b) = f i j in (q r, q g, q b))

-- 作っておいた iw × ih の画像を、左上 (x, y)・大きさ w × h で置く
placePix :: Float -> Float -> Float -> Float -> Int -> Int -> Picture -> Picture
placePix x y w h iw ih img = Translate (x + w / 2) (y + h / 2) (Scale (w / i2f iw) (negate (h / i2f ih)) img)

-- 閉じた多角形の中（偶奇の規則）を iw × ih のマスで塗った印。1 マスは k ピクセル、(ox, oy) が左上
-- （gloss の Polygon はへこんだ形を正しく塗れないので、行ごとに辺との交点を求めて塗る）
polyMask :: Int -> Int -> Double -> Double -> Double -> [(Double, Double)] -> U.Vector Bool
polyMask iw ih k ox oy pts = runST $ do
  m <- UM.replicate (iw * ih) False
  let es = zip pts (drop 1 pts ++ take 1 pts)
  forM_ [0 .. ih - 1] $ \j -> do
    let y = oy + (i2d j + 0.5) * k
        xs = sortBy compare [ x1 + (y - y1) * (x2 - x1) / (y2 - y1) | ((x1, y1), (x2, y2)) <- es, (y1 > y) /= (y2 > y) ]
        spans (a : b : more) = (a, b) : spans more
        spans _ = []
    forM_ (spans xs) $ \(a, b) -> do
      let i0 = max 0 (ceiling ((a - ox) / k - 0.5))
          i1 = min (iw - 1) (floor ((b - ox) / k - 0.5))
      forM_ [i0 .. i1] $ \i -> UM.write m (j * iw + i) True
  U.unsafeFreeze m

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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col leaf else col coral)
