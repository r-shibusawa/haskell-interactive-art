-- ============================================
-- 10 重複度だけでは利得ゼロ ─ W（凸包の周の半分）は【古典】／超過 e(T) の定義とこの例は【主張】
-- 【主張】OpenAI の原稿の枠組みでは、ラベル（0〜q − 1 の値）を平面の点の集まり S に置くと、その「情報の値段」は W(S)·log q。
--   W(S) = S の凸包の周の長さ / 2（線分ならその長さ、1 点なら 0）。新しい点 x にコピーを置く値段の上界は (W(S ∪ {x}) − W(S))·log q。
-- 例：原点 O と D = (1, 0) に同じラベルを置く（W = 1）。D/100 へのコピーは線分 OD の内側なので W は変わらない → 無料。
--   原稿の「超過」e(T) = (J(T⁺) − H(T) − B_low)/n は、この例では H(T) = J(T⁺) = log q、B_low = 0、n = 1 なので e(T) = 0。
--   つまり「全部のタグを通る（重複度は十分）」のに利得はゼロ。05 の「何重にでも消えるゼロ関数」のテンソル版（【読み】Eto の解説による）。
-- H や J の値は、このように公理から値が決まる例でだけ表示する（一般のテンソルでは値は計算できない。存在だけが示されている）
-- 操作：ドラッグ コピー先 x を動かす　1 D/100 に置く　2 線分の外に置く　← → q　S 画面を保存（SVG）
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

qlist10 :: [Int]
qlist10 = [2, 3, 5, 7, 11]                    -- ★ ラベルの値の数 q

data World = World
  { wQIdx :: !Int
  , wCopy :: !V2                              -- コピー先 x
  , wDrag :: !Bool
  , wTest :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "92-10 Free copy, no gain" world0)
  { skBack  = col boardc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World 2 (0.01, 0) False []

-- 平面の位置 → 画面（1 の長さ = sc ピクセル）
viewOf :: Env -> (Float, Float, Float)
viewOf env = let sc = min 330 (envW env * 0.26) in (60 + sc * 0.62, 115 + (envH env - 300) / 2, sc)

toScreen :: Env -> V2 -> (Float, Float)
toScreen env (x, y) = let (ox, oy, sc) = viewOf env in (ox + f2 x * sc, oy - f2 y * sc)

fromScreen :: Env -> (Float, Float) -> V2
fromScreen env (x, y) = let (ox, oy, sc) = viewOf env in (realToFrac ((x - ox) / sc), realToFrac ((oy - y) / sc))

copyIncrement :: V2 -> Double                 -- W(S ∪ {x}) − W(S)、S = {O, D}
copyIncrement x = halfPerim [(0, 0), (1, 0), x] - 1

onSegment :: V2 -> Bool
onSegment (x, y) = abs y < 1e-12 && x >= 0 && x <= 1

draw :: Env -> World -> Picture
draw env w = view env
  ( [ boardBg env
    , hudTitle env "Multiplicity alone gains nothing: a copy inside the segment is free" "drag move the copy x   1 put it at D/100   2 put it off the segment   <- -> q   S save" "[classical] W / [claimed] e(T), example" ]
  ++ concat [ [ Color (colA 200 linec) (clipPath clipR 1 [ (ox + 0.5 * sc + f2 a * sc * cos th, oy + f2 b * sc * sin th) | i <- [0 .. 120 :: Int], let th = 2 * pi * i2f i / 120 ]) ]
              ++ [ note ("+" ++ fmtN c 1) (ox + (0.5 + f2 a) * sc + 3) (oy - 4) dimc 14 | k <= 5, ox + (0.5 + f2 a) * sc + 3 < px - 60 ]
            | k <- [1 .. 6 :: Int], let c = 0.1 * i2d k, let a = (1 + 2 * c) / 2, let b = sqrt (a * a - 0.25) ]
  ++ [ if length hp >= 3 then Pictures [Color (colA 40 yel) (Polygon hp), Color (col yel) (thickPath 1.5 (hp ++ take 1 hp))] else Blank
     , Color (col sky) (lineW 4 pO pD)
     , Color (col sky) (circleAt (fst pO) (snd pO) 14), Color (col sky) (circleAt (fst pD) (snd pD) 14)
     , Color (col (if free then okc else pink)) (circleAt (fst pC) (snd pC) 16)
     , note "O" (fst pO - 8) (snd pO + 30) sky 15
     , note "D = (1, 0)" (fst pD - 20) (snd pD + 30) sky 15
     , note ("copy x = (" ++ fmtN (fst cp) 3 ++ ", " ++ fmtN (snd cp) 3 ++ ")") (fst pC + 14) (snd pC - 14) (if free then okc else pink) 14
     , note "thin curves = same copy price (increase of W): ellipses with foci O and D" 60 (envH env - 162) dimc 14
     , panelBox px py (envW env - px - 30) (envH env - py - 170) ]
  ++ [ note s (px + 16) y c sz | (s, c, sz, y) <- placed, not (null s) ]
  ++ [ note "Along the x-axis (y = 0): the increase of W is 0 for 0 <= x <= 1" (gx g) (gy g - 8) chalk 14
     , Color (col linec) (Line [(gx g, gy g + gh g), (gx g + gw g, gy g + gh g)])
     , drawCurve g ts (map (\t -> copyIncrement (t, 0)) ts) yel 2 ]
  ++ [ Color (col dimc) (Line [(gX g t, gy g + gh g - 4), (gX g t, gy g + gh g + 4)]) | t <- [0, 0.01, 1] ]
  ++ [ note "O" (gX g 0 - 12) (gy g + gh g + 20) dimc 14, note "D/100" (gX g 0.01 + 4) (gy g + gh g + 20) okc 14, note "D" (gX g 1 - 4) (gy g + gh g + 20) dimc 14
     , drawSelfTest env (wTest w) ] )
  where
    qi = at' qlist10 (wQIdx w) 5
    lq = log (i2d qi)
    cp = wCopy w
    inc = max 0 (copyIncrement cp)
    free = inc < 1e-12
    (ox, oy, sc) = viewOf env
    px = max (ox + sc * 1.68) (envW env - 470)
    clipR = (40, 105, px - 20, envH env - 185)
    pO = toScreen env (0, 0)
    pD = toScreen env (1, 0)
    pC = toScreen env cp
    hp = map (toScreen env) (hullOf [(0, 0), (1, 0), cp])
    py = 120
    rows0 = [ ("label values q = " ++ show qi ++ "   log q = " ++ fmtN lq 4, chalk, 15), ("", dimc, 6)
            , ("W({O, D}) = 1  ->  H = 1 log q = " ++ fmtN lq 4, sky, 14), ("W({O, D, x}) = " ++ fmtN (1 + inc) 6, yel, 14)
            , ("increase of W = " ++ fmtN inc 6, if free then okc else pink, 16)
            , ("copy price bound = increase x log q = " ++ fmtN (inc * lq) 6, if free then okc else pink, 14), ("", dimc, 6) ]
    rows1 = if free
      then [ ("x is on the segment OD -> the copy is free", okc, 15), ("[claimed] excess in this example:", yel, 14), ("e(T) = (J(T+) - H(T) - B_low) / n", yel, 14), ("     = (log q - log q - 0) / 1 = 0", yel, 14), ("", dimc, 6)
           , ("Passing every tag (enough multiplicity)", dimc, 14), ("gains nothing: the multiplicity is paid", dimc, 14), ("with the very quantity it should earn", dimc, 14), ("(like the zero function of 05, n^m of 06)", dimc, 14) ]
      else [ ("x is off the segment -> the hull grows, a price", pink, 15), ("This layout is not the T+ of the paper,", dimc, 14), ("so e(T) is not shown (the axioms do not", dimc, 14), ("fix its value). Only the copy price bound", dimc, 14), ("is shown.", dimc, 14), ("", dimc, 6)
           , ("To gain, the copy must stick out of the", yel, 14), ("places holding the label (11)", yel, 14) ]
    placed = snd (foldl' (\(yy, acc) (s, c, sz) -> (yy + sz + 10, acc ++ [(s, c, sz, yy)])) (py + 30, []) (rows0 ++ rows1))
    g = G 90 (envH env - 120) (envW env - 180) 60 (-0.5) 1.5 0 0.5
    ts = takeWhile (<= 1.5001) (iterate (+ 0.01) (-0.5))

-- ドラッグ：点の近く、または左の平面の中で押したとき
dragTo :: Env -> (Float, Float) -> World -> World
dragTo env m w =
  let (x, y) = fromScreen env m
      x' = clampv x (-0.6) 1.6
      y0 = clampv y (-0.8) 0.8
      y' = if abs y0 < 0.02 then 0 else y0      -- 横軸の近くでは、ぴったり軸の上に吸いつく
  in w { wCopy = (x', y') }

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (MouseButton LeftButton) Down _ pos ->
    let (mx, my) = toP5 env pos
        (cx, cy) = toScreen env (wCopy w)
        d = hyp (mx - cx) (my - cy) < 30 || (my > 110 && my < envH env - 190 && mx < envW env - 500)
    in pure (if d then dragTo env (mx, my) w { wDrag = True } else w { wDrag = False })
  EventMotion pos | wDrag w -> pure (dragTo env (toP5 env pos) w)
  EventKey (MouseButton LeftButton) Up _ _ -> pure w { wDrag = False }
  EventKey (Char c) Down _ _
    | c == '1' -> pure w { wCopy = (0.01, 0) }
    | c == '2' -> pure w { wCopy = (0.5, 0.4) }
    | c == 's' || c == 'S' -> saveSvg "free_copy_no_gain" env (draw env w) >> pure w
  EventKey (SpecialKey KeyRight) Down _ _ -> pure w { wQIdx = min (length qlist10 - 1) (wQIdx w + 1) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure w { wQIdx = max 0 (wQIdx w - 1) }
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. コピー先を線分 OD の上で動かそう。値段はずっと 0。線分の外（左や右、上や下）に出すと？
-- 2. 値段が +0.1 になる場所をなぞると、だ円になる。なぜ「O と D を焦点とするだ円」になるのだろう？
-- 3. D/100 は O のすぐ近く。O の反対側 (−0.01, 0) に置くと値段はいくら？ ほんの少しでも「外」なら値段がつく
-- 4. 「無料でコピーできる」ことは、情報の言葉では何を意味する？（すでに知っていることしか書いていない）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let okSeg = all (\i -> abs (copyIncrement (i2d i / 100, 0)) <= 1e-12) [0 .. 100 :: Int]
      pts = withSeed 1092 (replicateR 200 (do { a <- rnd; b <- rnd; pure (-0.6 + 2.2 * a, -0.8 + 1.6 * b) }))
      used = [ x | x <- pts, abs (snd x) >= 1e-3 ]
      ellipse (x, y) = (hypot x y + hypot (x - 1) y - 1) / 2
      okF = all (\x -> abs (copyIncrement x - ellipse x) <= 1e-12) used
      okPos = all (\x -> copyIncrement x > 0) used
      lq = log 5
      eT = (lq - 1 * lq - 0) / 1 :: Double
  in [ ("D/100 へのコピーで W は変わらない：W({O, D, D/100}) − W({O, D}) = 0（誤差 1e-12 未満）", near (halfPerim [(0, 0), (1, 0), (0.01, 0)] - halfPerim [(0, 0), (1, 0)]) 0 1e-12 && halfPerim [(0, 0), (1, 0)] == 1)
     , ("線分 OD の上の 101 点すべてで、W の増え方は 0", okSeg)
     , ("線分の外の " ++ show (length used) ++ " 点：W の増え方 = (|x| + |x − D| − 1)/2 > 0（だ円の式。凸包の計算と一致）", okF && okPos && length used > 150)
     , ("横軸の上で線分の外：x = (−0.01, 0) の値段は 0.01、x = (1.5, 0) は 0.5", near (copyIncrement (-0.01, 0)) 0.01 1e-12 && near (copyIncrement (1.5, 0)) 0.5 1e-12)
     , ("W の基本：1 点は 0、線分は長さ、正方形（1 辺 1）は 2、内側の点を足しても変わらない", halfPerim [(3, 4)] == 0 && near (halfPerim [(0, 0), (3, 4)]) 5 1e-12 && near (halfPerim [(0, 0), (1, 0), (1, 1), (0, 1)]) 2 1e-12 && near (halfPerim [(0, 0), (1, 0), (1, 1), (0, 1), (0.3, 0.6)]) 2 1e-12)
     , ("この例の超過：H = W·log q = log q、J = log q、B_low = 0、n = 1 → e(T) = 0", eT == 0 && onSegment (0.01, 0) && not (onSegment (0.5, 0.4))) ]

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
-- ---- 平面の点の道具：凸包と W(S) = 凸包の周の長さ / 2（線分ならその長さ、1 点なら 0）
-- 凸包（アンドリューの方法）。同じ直線上の点は端だけ残す
hullOf :: [V2] -> [V2]
hullOf pts =
  let ps0 = sortBy (comparing id) pts
      ps = dedup ps0
      turn (ox, oy) (ax, ay) (bx, by) = (ax - ox) * (by - oy) - (ay - oy) * (bx - ox)
      build = foldl' (\st q -> push st q) []
      push st q = case st of
        (b : a : rest) | turn a b q <= 0 -> push (a : rest) q
        _ -> q : st
      lo = reverse (build ps)
      up = reverse (build (reverse ps))
  in if length ps < 3 then ps else init lo ++ init up
  where dedup (a : b : r) = if a == b then dedup (a : r) else a : dedup (b : r)
        dedup r = r

halfPerim :: [V2] -> Double                   -- W(S)
halfPerim pts =
  let h = hullOf pts
  in case h of
       [] -> 0
       [_] -> 0
       [(ax, ay), (bx, by)] -> hypot (bx - ax) (by - ay)
       _ -> foldl' (\s ((ax, ay), (bx, by)) -> s + hypot (bx - ax) (by - ay)) 0 (zip h (drop 1 h ++ take 1 h)) / 2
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
-- ---- 長方形で切り取る道具（p5.js 版の clip のかわり。gloss には切り取りがない）
-- 長方形 (x0, y0)〜(x1, y1) の中だけの多角形（サザーランド–ホジマンの方法）
clipPoly :: (Float, Float, Float, Float) -> [(Float, Float)] -> [(Float, Float)]
clipPoly (x0, y0, x1, y1) pts0 = foldl' clipEdge pts0 [(\(x, _) -> x - x0), (\(x, _) -> x1 - x), (\(_, y) -> y - y0), (\(_, y) -> y1 - y)]
  where
    clipEdge pts f = case pts of
      [] -> []
      _ -> concat [ out a b | (a, b) <- zip (last pts : pts) pts ]
      where
        out a b
          | fa >= 0 && fb >= 0 = [b]
          | fa >= 0 = [cross a b fa fb]
          | fb >= 0 = [cross a b fa fb, b]
          | otherwise = []
          where fa = f a
                fb = f b
        cross (ax, ay) (bx, by) fa fb = let t = fa / (fa - fb) in (ax + (bx - ax) * t, ay + (by - ay) * t)

-- 線分を長方形で切り取る（はみ出しが全部なら Nothing）
clipSeg :: (Float, Float, Float, Float) -> (Float, Float) -> (Float, Float) -> Maybe ((Float, Float), (Float, Float))
clipSeg (x0, y0, x1, y1) (ax, ay) (bx, by) =
  let dx = bx - ax
      dy = by - ay
      step (t0, t1) (p, q)
        | p == 0 = if q < 0 then (1, 0) else (t0, t1)
        | p < 0 = (max t0 (q / p), t1)
        | otherwise = (t0, min t1 (q / p))
      (u0, u1) = foldl' step (0, 1) [(negate dx, ax - x0), (dx, x1 - ax), (negate dy, ay - y0), (dy, y1 - ay)]
  in if u0 > u1 then Nothing else Just ((ax + dx * u0, ay + dy * u0), (ax + dx * u1, ay + dy * u1))

-- 切り取った線分（太さ wt）と、切り取った折れ線
clipLine :: (Float, Float, Float, Float) -> Float -> (Float, Float) -> (Float, Float) -> Picture
clipLine r wt a b = maybe Blank (\(p, q) -> lineW wt p q) (clipSeg r a b)

clipPath :: (Float, Float, Float, Float) -> Float -> [(Float, Float)] -> Picture
clipPath r wt pts = Pictures [ clipLine r wt a b | (a, b) <- zip pts (drop 1 pts) ]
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
