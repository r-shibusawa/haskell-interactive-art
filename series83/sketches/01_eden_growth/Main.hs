-- ============================================
-- 83-01 エデン成長 ─ いちばん簡単な「くっついて育つ」規則：かたまりの縁（となりの空きマス）から 1 つを同じ確率で選んで埋める。
-- これをくり返すだけで、かたまりはまるく育つ。縁はでこぼこだが、穴はできない。
-- 縁のマスの数（周の長さ）は面積の平方根にほぼ比例する（まるい形なら 周 ∝ √面積）
-- 操作：↑↓ 選ばれる回数 m（ノイズ減らし）/ ← → 速さ / N 新しい種 / R 最初から / S 画像を保存（SVG）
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

ne :: Int
ne = 200                                      -- ★ マス目の大きさ（NE × NE）

ms :: [Int]
ms = [1, 2, 4, 8]                             -- ★ 縁のマスが「m 回選ばれたら」埋まる（1 = ふつうのエデン成長）

speeds :: [Int]
speeds = [10, 60, 250, 1000]                  -- ★ 1 コマに選ぶ回数の候補

data World = World
  { wM, wSp, wSeed :: !Int
  , wEd     :: !Eden
  , wHits   :: !(U.Vector Int)       -- 縁のマスが選ばれた回数
  , wHist   :: [(Int, Int)]          -- (面積 A, 縁のマス P) の記録
  , wTest   :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "83-01 Eden growth" (restart (World 0 1 1 (makeEden 5 1 1) U.empty [] [])))
  { skBack  = col bgc
  , skStart = \_ -> do
      let rs = selfTest
      printSelfTest rs
      pure (restart (World 0 1 1 (makeEden 5 1 1) U.empty [] rs))
  , skStep  = \_ _ w -> pure (step w)
  , skDraw  = draw
  , skEvent = event }

restart :: World -> World
restart w = w { wEd = makeEden ne (wSeed w) maxBound, wHits = U.replicate (ne * ne) 0, wHist = [] }

-- m 回選ばれた縁のマスだけを埋める（m = 1 ならふつうのエデン成長と同じ）→ (状態, 埋めたマス。−2 = まだ、−1 = 止まっている)
edenStepHits :: MEden s -> UM.MVector s Int -> Int -> Eden -> ST s (Eden, Int)
edenStepHits m hits mm e
  | eDone e = pure (e, -1)
  | otherwise = do
      let (k, g) = rndIntOf (eRng e) (eFlen e)
      i <- UM.read (meFront m) k
      h <- UM.read hits i
      UM.write hits i (h + 1)
      if h + 1 < mm then pure (e { eRng = g }, -2) else do
        lastI <- UM.read (meFront m) (eFlen e - 1)
        UM.write (meFront m) k lastI
        UM.write (meInF m) i False
        e' <- edenFill m e { eRng = g, eFlen = eFlen e - 1 } i
        pure (e', i)

-- k 回選ぶ（止まるまで）。onFill i e = 埋めたあとに止める条件 → (状態, 選ばれた回数, 埋めたマス)
edenRunHits :: Int -> Int -> (Int -> Bool) -> Eden -> U.Vector Int -> (Eden, U.Vector Int, [Int])
edenRunHits k mm stopAt e0 hv0 =
  let (e1, (hv, got)) = edenWith e0 (\m -> do
          hits <- U.thaw hv0
          let go !e j acc = if j <= 0 || eDone e then pure (e, reverse acc) else do
                (e', i) <- edenStepHits m hits mm e
                let e'' = if i >= 0 && stopAt i then e' { eDone = True } else e'
                go e'' (j - 1) (if i >= 0 then i : acc else acc)
          (e', acc) <- go e0 k []
          hv' <- U.unsafeFreeze hits
          pure (e', (hv', acc)))
  in (e1, hv, got)

-- 端に近いマス（ここまで育ったら止める）
nearEdge :: Int -> Bool
nearEdge i = let x = i `mod` ne; y = i `div` ne in x < 4 || y < 4 || x > ne - 5 || y > ne - 5

step :: World -> World
step w =
  let (e, hv, got) = edenRunHits (speeds !! wSp w) (ms !! wM w) nearEdge (wEd w) (wHits w)
      h0 = if null got then wHist w else wHist w ++ [(eCount e, eFlen e)]
      h1 = if length h0 > 1200 then [ q | (i, q) <- zip [0 :: Int ..] h0, even i ] else h0
  in w { wEd = e, wHits = hv, wHist = h1 }

-- 育った時期で色を変える（早い = こげ茶 → サンゴ → 黄土 = 最近）
ageCol :: Int -> RGB
ageCol k = let t = sqrt (i2d k / (i2d (ne * ne) * 0.7)) in if t < 0.5 then mixCol ink coral (t * 2) else mixCol coral ochre (t * 2 - 1)

draw :: Env -> World -> Picture
draw env w =
  let e = wEd w
      s = min (envH env - 130) 660
      ox = 40
      oy = 100
      front = U.accum (\_ b -> b) (U.replicate (ne * ne) False) [ (i, True) | i <- edenFrontList e ]   -- 今の縁のマス（灰青）
      img = pixPic ne ne (\x y -> let i = y * ne + x
                                      k = U.unsafeIndex (eOcc e) i
                                  in if U.unsafeIndex front i then slate else if k < 0 then panelc else ageCol k)
      rx = ox + s + 40
      rw = envW env - rx - 30
      a = eCount e
      p = eFlen e
      m = ms !! wM w
      g = G (rx + 50) (oy + 230) (rw - 70) (s - 300) 0 (sqrt (i2d (ne * ne) * 0.72)) 0 1500
      graph = if gh g <= 120 then Blank else Pictures
        [ plotAxes g "sqrt(area) sqrt(A)" "edge cells P" [0, 50, 100, 150] [0, 500, 1000, 1500]
        , Color (col slate) (polyline 2.5 [ (gX g (sqrt (i2d qa)), gY g (i2d qp)) | (qa, qp) <- wHist w ])
        , Color (col dimc) (Line [(gX g 0, gY g 0), (gX g 150, gY g (150 * 2 * sqrt pi))])
        , note "thin line: smooth circle, P = 2 sqrt(pi A)" rx (gy g + gh g + 56) dimc 14 ]
  in view env
       [ paperBoard env
       , hudTitle env "Eden growth: add one cell at a time somewhere on the edge" "Up/Down picks needed m (less noise)   Left/Right speed   N new seed   R restart   S save image"
       , Color (col panelc) (rectTL ox oy s s)
       , placePix ox oy s s ne ne img
       , panelBox rx oy rw 170
       , note ("Area (filled cells) A = " ++ show a ++ (if eDone e then "  (stopped near the edge)" else "")) (rx + 16) (oy + 30) ink 16
       , note ("Edge cells (blue-grey) P = " ++ show p) (rx + 16) (oy + 56) slate 16
       , note ("P / sqrt(A) = " ++ fmtN (i2d p / sqrt (i2d a)) 2 ++ "  (nearly constant if round)") (rx + 16) (oy + 84) ink 15
       , note ("m = " ++ show m ++ ": filled after " ++ show m ++ (if m > 1 then " picks (grid directions show)" else " pick")) (rx + 16) (oy + 112) coral 14
       , note ("seed " ++ show (wSeed w) ++ "   colour: old brown -> coral -> ochre new") (rx + 16) (oy + 140) dimc 14
       , graph
       , drawSelfTest env (wTest w) ]

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (SpecialKey KeyUp) Down _ _ -> pure (restart w { wM = min (length ms - 1) (wM w + 1) })
  EventKey (SpecialKey KeyDown) Down _ _ -> pure (restart w { wM = max 0 (wM w - 1) })
  EventKey (SpecialKey KeyRight) Down _ _ -> pure w { wSp = min (length speeds - 1) (wSp w + 1) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure w { wSp = max 0 (wSp w - 1) }
  EventKey (Char ch) Down _ _
    | ch `elem` "nN" -> pure (restart w { wSeed = wSeed w + 1 })
    | ch `elem` "rR" -> pure (restart w)
    | ch `elem` "sS" -> do { saveSvg "eden" env (draw env w); pure w }
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. m を 1 → 8 にしてくらべよう。形がひし形っぽくなるのはなぜ？（マス目の上下左右だけで育つから）
-- 2. P ÷ √A は育つにつれてどうなる？ 02 の DLA だと同じ量はどうなりそう？
-- 3. edenFill（道具の中）で、上下左右に加えて斜めのマスも縁にすると、形はどう変わる？
-- 4. まん中の 1 マスのかわりに、2 か所から育てると、ぶつかったところはどうなる？

-- ---- 自己テスト（p5.js 版と同じ項目）
selfTest :: [(String, Bool)]
selfTest =
  let grow sd n = edenGrowAll (makeEden 121 sd n)
      a = grow 4 3000
      b = grow 4 3000
      c = grow 5 3000
      n = eN a
      fr = edenFrontList a
      inList = U.accum (+) (U.replicate (n * n) (0 :: Int)) [ (i, 1) | i <- fr ]
      noDup = U.all (<= 1) inList
      occ = eOcc a
      isF i = let x = i `mod` n; y = i `div` n
              in x >= 1 && y >= 1 && x <= n - 2 && y <= n - 2 && occ U.! i < 0
                 && (occ U.! (i - 1) >= 0 || occ U.! (i + 1) >= 0 || occ U.! (i - n) >= 0 || occ U.! (i + n) >= 0)
      interior i = let x = i `mod` n; y = i `div` n in x >= 1 && y >= 1 && x <= n - 2 && y <= n - 2
      nb = length [ () | i <- [0 .. n * n - 1], interior i, isF i ]
      sameF = and [ isF i == (inList U.! i > 0) | i <- [0 .. n * n - 1], interior i ]
      (d, _, _) = edenRunHits maxBound 1 (const False) (makeEden 121 4 3000) (U.replicate (121 * 121) 0)
      -- m = 4：選んだ回数を数える（1e6 回まで）
      (e4, tries) = let (ee, t) = edenWith (makeEden 121 4 1500) (\m -> do
                          hits <- UM.replicate (121 * 121) 0
                          let go !e !tr = if eDone e || tr >= 1000000 then pure (e, tr) else do
                                (e', _) <- edenStepHits m hits 4 e
                                go e' (tr + 1)
                          go e0' (0 :: Int))
                        e0' = makeEden 121 4 1500
                    in (ee, t)
  in [ ("同じ種 → 同じ形（埋まったマスのハッシュ）、ちがう種 → ちがう形", occHash (eOcc a) == occHash (eOcc b) && occHash (eOcc a) /= occHash (eOcc c))
     , ("3000 回埋めると、面積はちょうど 3000（1 回に 1 マスずつ）", eCount a == 3000)
     , ("かたまりは上下左右でつながっている（塗りつぶすと 3000 マスすべてに届く）", floodCount (eOcc a) n (60 * 121 + 60) == 3000)
     , ("縁のリストは、総当たりで探した縁のマスとぴったり同じ（重複なし、" ++ show nb ++ " マス）", noDup && sameF && nb == length fr && nb > 50)
     , ("m = 1 の「選ばれたら埋める」版は、ふつうのエデン成長と同じ形になる（同じ種）", occHash (eOcc d) == occHash (eOcc a))
     , ("m = 4 でも、1500 マスがつながって育ち、選んだ回数は埋めたマスの 4 倍以上", eCount e4 == 1500 && floodCount (eOcc e4) 121 (60 * 121 + 60) == 1500 && tries >= 4 * 1499) ]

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

-- arr !! i を x = xOf i に。長いときは間引いて 600 点まで
drawCurveX :: G -> [Double] -> Color -> Float -> (Int -> Double) -> Picture
drawCurveX g arr c sw xOf =
  let n = length arr
      stride = max 1 ((n + 599) `div` 600)
      pts = [ (gX g (xOf i), gY g v) | (i, v) <- zip [0 ..] arr, i `mod` stride == 0, isFin v ]
  in Color c (polyline sw pts)

-- arr !! i を x = i に
drawCurve :: G -> [Double] -> RGB -> Float -> Picture
drawCurve g arr c sw = drawCurveX g arr (col c) sw i2d

-- arr !! i を x = xs !! i に
drawCurveXs :: G -> [Double] -> [Double] -> RGB -> Float -> Picture
drawCurveXs g arr xs c sw = let xv = U.fromList xs in drawCurveX g arr (col c) sw (\i -> outAt xv i)

-- 凡例：items = [(色, 名前, 点線か)]
legend :: Float -> Float -> [(RGB, String, Bool)] -> Picture
legend x y items = Pictures
  [ Pictures [ Color (col c) (if dsh then dashLine 3 x yy (x + 18) yy 4 3 else lineW 3 (x, yy) (x + 18, yy)), sayLM s (x + 26) yy 14 (col ink) ]
  | (k, (c, s, dsh)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]

log10Safe :: Double -> Double
log10Safe v = logBase 10 (maxN 1e-12 v)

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
