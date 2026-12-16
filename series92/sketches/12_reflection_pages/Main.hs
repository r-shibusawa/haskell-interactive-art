-- ============================================
-- 12 鏡の向こうのコピー ─ 幅の計算は【古典】／「鏡の位置のラベルのようにふるまう」は【主張】
-- 点 V = (−1, 1) と、横軸についての鏡像 V′ = (−1, −1)。W({O, V, V′}) − W({O, V}) = (1 + √2) − √2 = 1。
-- 【主張】OpenAI の原稿の議論では、ラベル Y に「でたらめな置換 π」をかけた πY を点 V で見ると、
--   鏡の位置 V′ にある別のラベルのようにふるまう、とする。置換は横軸より下でだけ知られていて、
--   平面を 2 枚のページに分けて軸で貼り合わせ、2 枚目を軸で折り返して 1 枚に開く、という図で説明される。
--   すると、Y がもう V にあっても、πY を V で見せると新しい情報が得られる（ここでの例では 1·log q）。
-- 注記：この値 1 は図解のための例。原稿で証明されると主張されている定数はもっと小さく、(√2 − 1)/2 ≈ 0.207（Eto の解説による）
-- このスケッチが計算するのは、3 点の幅の差だけ：W({O, V, V′}) − W({O, V}) = |V の縦の座標|
-- 操作：ドラッグ V を動かす　スペース ページを開く / 閉じる　R 最初の位置　S 画面を保存（SVG）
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

scale12 :: Float
scale12 = 150                                 -- ★ 1 の長さ（ピクセル）

data World = World
  { wV      :: !V2                            -- 点 V
  , wFold   :: !Double                        -- ページの開き方（0 = 閉じている、1 = 開いている）
  , wTarget :: !Double
  , wDrag   :: !Bool
  , wTest   :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "92-12 Reflection pages" world0)
  { skBack  = col boardc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \_ _ w -> pure w { wFold = wFold w + (wTarget w - wFold w) * 0.08 }
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World (-1, 1) 0 1 False []

mirrorPt :: V2 -> V2
mirrorPt (x, y) = (x, negate y)

mirrorGain :: V2 -> Double                    -- W({O, V, V′}) − W({O, V})
mirrorGain p = halfPerim [(0, 0), p, mirrorPt p] - halfPerim [(0, 0), p]

scr12 :: Env -> V2 -> (Float, Float)
scr12 env (x, y) = (340 + f2 x * scale12, 120 + (envH env - 200) / 2 - f2 y * scale12)

draw :: Env -> World -> Picture
draw env w = view env
  ( [ boardBg env
    , hudTitle env "A copy behind the mirror: W({O, V, V'}) - W({O, V}) = |height of V|" "drag move V   Space open / close the pages   R start position   S save" "[classical] width / [claimed] mirror"
    , Color (colA 26 sky) (rectTL left top (right - left) (axisY - top))
    , Color (colA 30 pink) (rectTL left (min axisY p2top) (right - left) (abs (p2top - axisY)))
    , Color (makeColorI 110 130 120 40) (rectTL left axisY (right - left) (min (bot - axisY) 46))
    , Color (col chalk) (lineW 2 (left, axisY) (right, axisY))
    , note "page 1: Y sits at O and V" (left + 10) (top + 20) sky 14
    , note (if fold > 0.6 then "page 2 (folded open along the axis): piY shows up here" else "page 2 (lying on top of page 1)") (left + 10) (if fold > 0.6 then bot - 12 else top + 40) pink 14
    , note "x-axis (the permutation pi is known only below it)" (left + 10) (axisY + 18) dimc 14
    , if length hp >= 3 then Pictures [Color (colA 36 yel) (Polygon hp), Color (col yel) (thickPath 1.5 (hp ++ take 1 hp))] else Blank
    , Color (col sky) (lineW 3 pO pV)
    , Color (col pink) (dashLine 1 (fst pV) (snd pV) (fst pMfull) (snd pMfull) 4 5)
    , Color (col chalk) (circleAt (fst pO) (snd pO) 12), Color (col sky) (circleAt (fst pV) (snd pV) 16), Color (col pink) (circleAt (fst pM) (snd pM) 14)
    , Color (col pink) (ringAt (fst pMfull) (snd pMfull) 16 1)
    , note "O" (fst pO + 10) (snd pO - 8) chalk 14
    , note ("V = (" ++ fmtN vx 2 ++ ", " ++ fmtN vy 2 ++ ")") (fst pV - 40) (snd pV - 16) sky 14
    , note "V' (mirror image)" (fst pMfull - 30) (snd pMfull + 28) pink 14
    , panelBox px py (envW env - px - 30) (envH env - py - 50) ]
  ++ [ note s (px + 16) y c sz | (s, c, sz, y) <- placed, not (null s) ]
  ++ [ drawSelfTest env (wTest w) ] )
  where
    v@(vx, vy) = wV w
    fold = wFold w
    pO = scr12 env (0, 0)
    pV = scr12 env v
    vm = mirrorPt v
    yFold = vy * cos (pi * fold)
    pM = scr12 env (vx, yFold)
    pMfull = scr12 env vm
    left = 50
    right = 630
    top = 115
    bot = envH env - 85
    axisY = snd pO
    p2top = axisY - (axisY - top) * f2 (cos (pi * fold))
    hp = map (scr12 env) (hullOf [(0, 0), v, (vx, yFold)])
    px = 670
    py = 120
    w2 = halfPerim [(0, 0), v]
    w3 = halfPerim [(0, 0), v, vm]
    gain = w3 - w2
    rows = [ ("W({O, V}) = |V| = " ++ fmtN w2 6, sky, 15), ("W({O, V, V'}) = |V| + |height of V| = " ++ fmtN w3 6, yel, 15)
           , ("difference = " ++ fmtN gain 6 ++ "  (= |height of V| = " ++ fmtN (abs vy) 6 ++ ")", pink, 17), ("", dimc, 6)
           , ("V = (-1, 1): (1 + sqrt 2) - sqrt 2 = 1", chalk, 14), ("V on the x-axis: the mirror image is V itself -> 0", dimc, 14), ("", dimc, 6)
           , ("[claimed] outline of the argument in the paper", yel, 14), ("- each lane (output) has an independent label Y", dimc, 14)
           , ("- a random permutation pi of the lanes is known", dimc, 14), ("  only below the axis; points above cannot see pi", dimc, 14)
           , ("- so piY seen at V behaves like a different", dimc, 14), ("  label sitting at the mirror point V' (claimed)", dimc, 14)
           , ("- a fixed (non-random) permutation adds nothing", dimc, 14), ("", dimc, 6)
           , ("Note: the difference 1 is an illustration. The", pink, 14), ("constant the paper claims is (sqrt 2 - 1)/2 ~ " ++ fmtN ((sqrt 2 - 1) / 2) 3, pink, 14)
           , ("(per lane, per log q), smaller (as read by Eto)", pink, 14), ("", dimc, 6)
           , ("This sketch computes only the width difference.", dimc, 14), ("No permutation or tensor is built", dimc, 14) ]
    placed = snd (foldl' (\(yy, acc) (s, c, sz) -> (yy + sz + 9, acc ++ [(s, c, sz, yy)])) (py + 30, []) rows)

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (MouseButton LeftButton) Down _ pos ->
    let (mx, my) = toP5 env pos
        (vx, vy) = scr12 env (wV w)
    in pure w { wDrag = hyp (mx - vx) (my - vy) < 30 }
  EventMotion pos | wDrag w ->
    let (mx, my) = toP5 env pos
        (ox, oy) = scr12 env (0, 0)
        x = clampv (realToFrac ((mx - ox) / scale12)) (-1.8) 1.8
        y0 = clampv (realToFrac ((oy - my) / scale12)) 0 1.6
    in pure w { wV = (x, if y0 < 0.03 then 0 else y0) }
  EventKey (MouseButton LeftButton) Up _ _ -> pure w { wDrag = False }
  EventKey (SpecialKey KeySpace) Down _ _ -> pure w { wTarget = if wTarget w > 0.5 then 0 else 1 }
  EventKey (Char c) Down _ _
    | c == 'r' || c == 'R' -> pure w { wV = (-1, 1), wTarget = 1 }
    | c == 's' || c == 'S' -> saveSvg "reflection_pages" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. スペースでページを閉じたり開いたりしよう。閉じているとき、ピンクの点は V に重なる（同じ場所の別のページ）
-- 2. V を動かして、差がいつも「V の高さ」になるのを確かめよう。なぜ横の位置によらない？（三角形 O, V, V′ の周を計算しよう）
-- 3. V を横軸まで下ろすと差は 0。「鏡に近いほど、鏡像は新しい情報を運ばない」と読める
-- 4. 10 では線分の内側へのコピーは無料だった。ここでは V にもう Y があるのに、πY を V で見せると値段がつく。何がちがう？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let pts = withSeed 1292 (replicateR 200 (do { a <- rnd; b <- rnd; pure (-1.8 + 3.6 * a, 0.01 + 1.6 * b) }))
      used = [ p | p <- pts, abs (fst p) >= 1e-6 ]
      ok = all (\p -> abs (mirrorGain p - abs (snd p)) <= 1e-12) used
  in [ ("W({O, V, V′}) − W({O, V}) = 1（V = (−1, 1)、誤差 1e-12 未満）", near (mirrorGain (-1, 1)) 1 1e-12)
     , ("W({O, V}) = √2、W({O, V, V′}) = 1 + √2", near (halfPerim [(0, 0), (-1, 1)]) (sqrt 2) 1e-12 && near (halfPerim [(0, 0), (-1, 1), (-1, -1)]) (1 + sqrt 2) 1e-12)
     , ("どの V でも 差 = |V の高さ|（種つきの乱数で " ++ show (length used) ++ " 点、凸包から計算）", ok && length used >= 190)
     , ("V が横軸の上なら鏡像は自分自身で、差は 0", near (mirrorGain (-1.3, 0)) 0 1e-12 && snd (mirrorPt (2, 0)) == 0)
     , ("鏡像を 2 回とると元に戻る。鏡像は O からの距離を変えない", snd (mirrorPt (mirrorPt (0.3, 0.7))) == 0.7 && near (uncurry hypot (mirrorPt (0.3, 0.7))) (hypot 0.3 0.7) 1e-15)
     , ("注記の定数 (√2 − 1)/2 = 0.2071…は、例の値 1 より小さい", near ((sqrt 2 - 1) / 2) 0.20710678 1e-8 && (sqrt 2 - 1) / 2 < mirrorGain (-1, 1)) ]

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
