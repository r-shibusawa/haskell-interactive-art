-- ============================================
-- 80-08 どこへ行くつもり？ ─ 机の上に 4 つの物。人の手の動きの「途中」から、どれを取ろうとしているかを確率で当てる（ベイズ推定）。
-- 仮定：人は「だいたい合理的」＝ 短い道を選びやすい（ボルツマン合理性）。目標 g の尤度 ∝ exp(−β·(進んだ長さ + 今から g まで − 出発点から g まで))
-- まっすぐ g へ向かえば、かっこの中は 0（むだがない）。ほかの目標から見ると「遠回り」に見えるので確率が下がる。β が大きいほど、人をきっちり合理的とみなす
-- 毎コマ「前の確率 × そのコマの尤度」で更新しても同じ答え（HMM のフィルタの考え方。シリーズ 70 の 02 へ）
-- 操作：マウスを机の上で動かす 手の動き（手前の丸から始まる）/ スペース 自動の手（次の目標へ）/ ↑↓ β / R 手を出発点へ
-- ============================================
{-# LANGUAGE BangPatterns, RankNTypes #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Foldable (toList)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortBy)
import Data.Ord (comparing)
import qualified Data.Sequence as Seq
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

goals8 :: [V2]
goals8 = [(0.12, 0.55), (0.35, 0.88), (0.88, 0.42), (0.72, 0.9)]   -- ★ 4 つの物の位置（机は横 1 m × 縦 1 m）

gname :: [String]
gname = ["cup", "bottle", "phone", "book"]

gcol :: Int -> RGB                            -- 目標ごとの色
gcol g = at' [sky, amb, grn, lilac] g ink

betas :: [Double]
betas = [2, 5, 10, 20, 40]                    -- ★ β の候補（1/m）

start8 :: V2
start8 = (0.5, 0.1)                           -- 手の出発点

hspd8 :: Double
hspd8 = 0.35                                  -- ★ 自動の手の速さ（m/s）

data World = World
  { wB       :: !Int
  , wHand    :: !V2
  , wWalked  :: !Double
  , wPath    :: Seq.Seq V2
  , wPost    :: [Double]
  , wHist    :: Seq.Seq [Double]
  , wAutoG   :: !Int
  , wAuto    :: !Bool
  , wLast    :: !(Float, Float)            -- 前のコマのマウスの位置
  , wWait    :: !Int
  , wTest    :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "80-08 Goal inference" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \env _ w -> pure (step env w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = resetHand (World 2 start8 0 Seq.empty [] Seq.empty 0 True (-1, -1) 0 [])

postNow :: World -> [Double]
postNow w = goalPosterior start8 (wHand w) (wWalked w) goals8 (at' betas (wB w) 10) []

resetHand :: World -> World
resetHand w = let w1 = w { wWait = 0, wHand = start8, wWalked = 0, wPath = Seq.singleton start8, wHist = Seq.empty } in w1 { wPost = postNow w1 }

-- 自動の手：少しふくらむ道（まっすぐではない人らしい動き）。s = 0〜1
autoPath :: Int -> Double -> V2
autoPath g s =
  let (gx', gy') = at' goals8 g (0, 0)
      (sx0, sy0) = start8
      (mx, my) = ((sx0 + gx') / 2 + 0.06 * (gy' - sy0), (sy0 + gy') / 2 - 0.06 * (gx' - sx0))
  in ((1 - s) * (1 - s) * sx0 + 2 * s * (1 - s) * mx + s * s * gx', (1 - s) * (1 - s) * sy0 + 2 * s * (1 - s) * my + s * s * gy')

moveHand :: V2 -> World -> World
moveHand p@(px, py) w =
  let (hx, hy) = wHand w
      d = hypot (px - hx) (py - hy)
      pth = wPath w Seq.|> p
      w1 = w { wWalked = wWalked w + d, wHand = p, wPath = Seq.drop (max 0 (Seq.length pth - 2000)) pth }
      post = postNow w1
      hs = wHist w Seq.|> post
  in if d < 1e-6 then w else w1 { wPost = post, wHist = Seq.drop (max 0 (Seq.length hs - 600)) hs }

-- 机の場所（左上 x y、大きさ s）
tbX, tbY, tbS :: Float
tbX = 40
tbY = 110
tbS = 560

step :: Env -> World -> World
step env w0 =
  let (mx, my) = mouseP env
      inside = mx > tbX && mx < tbX + tbS && my > tbY && my < tbY + tbS
      mv = (mx, my) /= wLast w0
      w1 = if inside && mv && envFrame env > 30
             then let wa = if wAuto w0 then resetHand w0 { wAuto = False } else w0
                  in moveHand (clampv (realToFrac ((mx - tbX) / tbS)) 0 1, clampv (1 - realToFrac ((my - tbY) / tbS)) 0 1) wa
             else w0
      w2 = w1 { wLast = (mx, my) }
  in if wAuto w2 then autoStep w2 else w2

-- 自動の手：目標まで行ったら 1 秒止まって、次の目標へ
autoStep :: World -> World
autoStep w =
  let g = wAutoG w
      l = foldl' (\s i -> let (x1, y1) = autoPath g (i2d i / 40); (x0, y0) = autoPath g (i2d (i - 1) / 40) in s + hypot (x1 - x0) (y1 - y0)) 0 [1 .. 40 :: Int]
      s = clampv ((wWalked w + hspd8 / 60) / l) 0 1
  in if wWalked w < l - 1e-9 then moveHand (autoPath g s) w
     else let wt = wWait w + 1 in if wt > 60 then resetHand w { wAutoG = (g + 1) `mod` 4 } else w { wWait = wt }

draw :: Env -> World -> Picture
draw env w = view env
  [ navyBoard env
  , hudTitle env "Where are you going? Guess the goal from the middle of a hand motion (Bayesian inference)"
      "Move the mouse over the table: hand motion   Space automatic hand (next goal)   Up/Down beta (how rational the person is assumed)   R hand back to start"
  -- ---- 机
  , Color (col panelc) (rectTL tbX tbY tbS tbS), Color (col linec) (frameTL 1 tbX tbY tbS tbS)
  , Pictures [ let (x, y) = at' goals8 g (0, 0)
                   r = 18 + 40 * f2 (at' post g 0)
               in Pictures [ Color (colA 60 (gcol g)) (circleAt (sx x) (sy y) (r * 2))
                           , Color (col (gcol g)) (rectTL (sx x - 14) (sy y - 14) 28 28)
                           , note (show (g + 1) ++ " " ++ at' gname g "") (sx x - 22) (sy y - 22) (gcol g) 14 ]
             | g <- [0 .. 3] ]
  , Color (col dimc) (ringAt (sx (fst start8)) (sy (snd start8)) 22 1)
  , Color (col ink) (polyline 2 [ (sx x, sy y) | (x, y) <- toList (wPath w) ])
  , Color (col ink) (circleAt (sx hx) (sy hy) 16)
  , Color (colA 160 (gcol best)) (dashLine 2 (sx hx) (sy hy) (sx bx) (sy by) 6 6)
  , note (if wAuto w then "automatic hand -> going for " ++ show (wAutoG w + 1) ++ " " ++ at' gname (wAutoG w) "" ++ " (move the mouse for manual)" else "manual: move the hand with the mouse (R back to start)")
      tbX (tbY + tbS + 24) dimc 14
  , note "Circle size = probability. Dashed line = most likely goal now" tbX (tbY + tbS + 46) dimc 14
  -- ---- 右：確率の棒と、時間の変化
  , note ("probability now (beta = " ++ jsNum beta ++ ")") rx 130 ink 16
  , Pictures [ let y = 150 + i2f g * 44
               in Pictures [ Color (col panelc) (rectTL (rx + 90) y 420 30)
                           , Color (col (gcol g)) (rectTL (rx + 90) y (420 * f2 (at' post g 0)) 30)
                           , note (show (g + 1) ++ " " ++ at' gname g "") rx (y + 21) (gcol g) 15
                           , note (fmtN (at' post g 0 * 100) 1 ++ "%") (rx + 520) (y + 21) ink 15 ]
             | g <- [0 .. 3] ]
  , note ("sum = " ++ fmtN (sumOf post * 100) 6 ++ "%") (rx + 90) 346 dimc 14
  , plotAxes gr "time (frames)" "change of probability (also told apart by line pattern)" [] [0, 0.5, 1]
  , Pictures [ let pts = [ (gX gr (i2d i), gY gr (at' p k 0)) | (i, p) <- zip [0 :: Int ..] hl ]
               in Color (col (gcol k)) (if k == 0 then polyline 2 pts else Pictures [ lineW 2 a b | (i, a, b) <- zip3 [0 :: Int ..] pts (drop 1 pts), i `mod` (k + 1) == 0 ])
             | k <- [0 .. 3] ]
  , note ("walked " ++ fmtN (wWalked w) 3 ++ " m. Heading straight for g keeps g's 'waste' at 0") rx 684 ink 14
  , note "Small beta -> motion is assumed sloppy, so probabilities move slowly" rx 708 dimc 14
  , drawSelfTest env (wTest w) ]
  where
    post = wPost w
    beta = at' betas (wB w) 10
    sx x = tbX + f2 x * tbS
    sy y = tbY + (1 - f2 y) * tbS
    (hx, hy) = wHand w
    best = argMax post
    (bx, by) = at' goals8 best (0, 0)
    rx = 660
    hl = toList (wHist w)
    gr = G (rx + 40) 400 520 220 0 (maxN 60 (i2d (length hl))) 0 1

event :: Env -> Event -> World -> IO World
event _ ev w = case ev of
  EventKey (SpecialKey KeySpace) Down _ _ -> pure (resetHand w { wAuto = True, wAutoG = (wAutoG w + 1) `mod` 4 })
  EventKey (SpecialKey KeyUp) Down _ _ -> pure (let w1 = w { wB = min (length betas - 1) (wB w + 1) } in w1 { wPost = postNow w1 })
  EventKey (SpecialKey KeyDown) Down _ _ -> pure (let w1 = w { wB = max 0 (wB w - 1) } in w1 { wPost = postNow w1 })
  EventKey (Char c) Down _ _
    | c == 'r' || c == 'R' -> pure (resetHand w)
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 手をまっすぐ「本」へ動かそう。確率が 90% を越えるのは、道のりのどのあたり？
-- 2. わざと遠回りして、途中で目標を変えよう。確率はどれくらい速く入れかわる？
-- 3. β を 2 と 40 でくらべよう。人の動きにノイズが多いときはどちらがよい？
-- 4. コップとボトルのように、出発点から見て同じ方向にある物は、なぜ見分けにくい？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let b = 10
      p0 = goalPosterior start8 start8 0 goals8 b []
      (sx0, sy0) = start8
      -- 出発点から目標 g へまっすぐ 50 歩。(合計 1 か, 下がらないか, 1 歩ずつ = まとめて か, 最後の確率)
      walk g =
        let (gx', gy') = at' goals8 g (0, 0)
            one (cur@(cx, cy), walked, inc, prev, sOk, mOk, iOk, _) k =
              let nx@(nx0, ny0) = (sx0 + (gx' - sx0) * i2d k / 50, sy0 + (gy' - sy0) * i2d k / 50)
                  st = hypot (nx0 - cx) (ny0 - cy)
                  inc1 = [ q * exp (negate b * (st + hypot (nx0 - jx) (ny0 - jy) - hypot (cx - jx) (cy - jy))) | (q, (jx, jy)) <- zip inc goals8 ]   -- 1 歩ずつの更新
                  si = sumOf inc1
                  inc2 = map (/ si) inc1
                  walked' = walked + st
                  post = goalPosterior start8 nx walked' goals8 b []
                  pg = at' post g 0
              in (nx, walked', inc2, pg, sOk && near (sumOf post) 1 1e-12, mOk && not (pg < prev - 1e-12), iOk && and (zipWith (\q i -> near q i 1e-9) post inc2), post)
            (_, _, _, _, sOk, mOk, iOk, postE) = foldl' one (start8, 0, [0.25, 0.25, 0.25, 0.25], 0, True, True, True, []) [1 .. 50 :: Int]
        in (sOk, mOk, iOk, argMax postE == g && at' postE g 0 >= 0.5)
      rs = map walk [0 .. 3]
      mid bb = let (gx', gy') = at' goals8 3 (0, 0)
                   c@(cx, cy) = ((sx0 + gx') / 2, (sy0 + gy') / 2)
               in at' (goalPosterior start8 c (hypot (cx - sx0) (cy - sy0)) goals8 bb []) 3 0
  in [ ("出発点では、どの目標も同じ確率（1/4）", all (\v -> near v 0.25 1e-12) p0)
     , ("確率の合計はいつも 1（1e-12）", and [ a | (a, _, _, _) <- rs ])
     , ("まっすぐ目標へ向かうと、その目標の確率は下がらない（4 つの目標とも、50 歩）", and [ a | (_, a, _, _) <- rs ])
     , ("着いたときには、本当の目標がいちばん確からしく、50% を越える", and [ a | (_, _, _, a) <- rs ])
     , ("「1 歩ずつ前の確率 × 尤度」で更新した答え = まとめて計算した答え（1e-9）", and [ a | (_, _, a, _) <- rs ])
     , ("β が大きいほど、途中での確率がはっきりする（本へ向かう道のまん中で β = 2 < 10 < 40）", mid 2 < mid 10 && mid 10 < mid 40) ]

-- ==================================================
-- ここから下は「安全の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（安全標識：濃い紺の地に白い文字、黄色 = 注意、緑 = 安全。色だけでなく形や線でも区別する）
type RGB = (Float, Float, Float)

bgc, ink, amb, grn, sky, coral, lilac, dimc, panelc, linec, gridc :: RGB
bgc = (11, 22, 40)                            -- 背景（濃い紺）
ink = (236, 240, 246)                         -- 文字（白）
amb = (255, 194, 51)                          -- 注意（黄色）
grn = (60, 203, 138)                          -- 安全（緑）
sky = (120, 186, 250)
coral = (255, 120, 100)
lilac = (190, 160, 250)
dimc = (140, 154, 176)
panelc = (20, 35, 60)
linec = (58, 78, 110)
gridc = (17, 31, 53)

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

-- ---- 人の目標の推定：人は「だいたい合理的」（短い道を選びやすい）と仮定する（ボルツマン合理性）
-- P(ここまでの動き | 目標 g) ∝ exp(−β·(ここまで進んだ長さ + 今の場所から g まで)) / exp(−β·(出発点から g まで))
-- → ベイズの定理で、目標ごとの確率（事前確率 × 上の尤度、合計 1）。prior が [] なら一様
goalPosterior :: V2 -> V2 -> Double -> [V2] -> Double -> [Double] -> [Double]
goalPosterior (sx, sy) (cx, cy) walked gl betaR prior =
  let z = [ negate betaR * (walked + hypot (cx - gx') (cy - gy') - hypot (sx - gx') (sy - gy')) + log (if null prior then 1 else maxN (at' prior i 0) 1e-300)
          | (i, (gx', gy')) <- zip [0 ..] gl ]
      m = maxL z
      e = map (\v -> exp (v - m)) z
      s = sumOf e
  in map (/ s) e

pathLen :: [V2] -> Double
pathLen pts = foldl' (+) 0 [ hypot (x2 - x1) (y2 - y1) | ((x1, y1), (x2, y2)) <- zip pts (drop 1 pts) ]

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

-- 紺の地にうすい方眼
navyBoard :: Env -> Picture
navyBoard env =
  let w = envW env
      h = envH env
      grid = [ Line [(x, 0), (x, h)] | k <- [0 .. floor (w / 40) :: Int], let x = i2f k * 40 ]
          ++ [ Line [(0, y), (w, y)] | k <- [0 .. floor (h / 40) :: Int], let y = i2f k * 40 ]
  in Pictures [Color (col bgc) (rectTL 0 0 w h), Color (col gridc) (Pictures grid)]

-- 線分 a–b を多角形 poly の中だけに切る（多角形はへこんでいてもよい）
clipSegPoly :: [(Float, Float)] -> (Float, Float) -> (Float, Float) -> [((Float, Float), (Float, Float))]
clipSegPoly poly (ax, ay) (bx, by) =
  let dx = bx - ax
      dy = by - ay
      edges = zip poly (drop 1 poly ++ take 1 poly)
      cut ((px, py), (qx, qy)) =
        let ex = qx - px
            ey = qy - py
            den = dx * ey - dy * ex
        in if abs den < 1e-9 then [] else
             let t = ((px - ax) * ey - (py - ay) * ex) / den
                 s = ((px - ax) * dy - (py - ay) * dx) / den
             in [t | t > 0, t < 1, s >= 0, s <= 1]
      ts = sortBy compare (0 : 1 : concatMap cut edges)
      pt t = (ax + dx * t, ay + dy * t)
  in [ (pt t0, pt t1) | (t0, t1) <- zip ts (drop 1 ts), t1 - t0 > 1e-6, insidePoly poly (pt ((t0 + t1) / 2)) ]

insidePoly :: [(Float, Float)] -> (Float, Float) -> Bool
insidePoly poly (x, y) = odd (length [ () | ((x1, y1), (x2, y2)) <- zip poly (drop 1 poly ++ take 1 poly)
                                          , (y1 > y) /= (y2 > y), x < x1 + (y - y1) * (x2 - x1) / (y2 - y1) ])

-- 黄色と紺のしま模様（立ち入り禁止の印）。しまは多角形 poly の中だけ。bx by bw bh = しまを引く範囲（外わくの長方形）
hazardPoly :: [(Float, Float)] -> Float -> Float -> Float -> Float -> Color -> Float -> Picture
hazardPoly poly x y w h c gap0 =
  let gap = if gap0 <= 0 then 16 else gap0
      ss = takeWhile (< w + h) (iterate (+ gap) (negate h))
  in Color c (Pictures [ lineW (gap * 0.45) p q | s <- ss, (p, q) <- clipSegPoly poly (x + s, y + h) (x + s + h, y) ])

-- 長方形（round なら楕円）の中を紺でぬって、しまを引く（p5.js 版の hazardRect）
hazardRect :: Float -> Float -> Float -> Float -> Color -> Float -> Bool -> Picture
hazardRect x y w h c gap rnd' =
  if not (w > 1 && h > 1) then Blank else
    let poly = if rnd' then [ (x + w / 2 + w / 2 * cos a, y + h / 2 + h / 2 * sin a) | k <- [0 .. 47 :: Int], let a = 2 * pi * i2f k / 48 ]
               else [(x, y), (x + w, y), (x + w, y + h), (x, y + h)]
    in Pictures [Color (col bgc) (Polygon poly), hazardPoly poly x y w h c gap]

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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col grn else col coral)
