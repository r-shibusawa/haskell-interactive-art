-- ============================================
-- 13 方向で刻む時計 ─ ベクトルの計算は【古典】／重複度に変える使い方は【主張】
-- 運動量 P = (s, r)（s = 横、r = 縦）の「時刻」を t(P) = s/r と決める。t は P の向きだけで決まる（長さを変えても同じ）。
-- r(Q) = 0 の歩み Q（まっすぐ横向き）を足すと、r は変わらず、時刻は s(Q)/r(P) だけ進む。r(P) = 1 なら、ちょうど s(Q)。
-- 【主張】OpenAI の原稿の構成では、この「向きの変化 = 横の運動量」という関係を使って、かけ算の前後の向きを見るだけで
--   かけた因子の横の運動量を測り、向きの変化を重複度（タグの数）に変える、とされる。ここはその理想形を、ベクトルの足し算で確かめるだけ
-- 操作：クリック 歩み Q を足す（横向きだけ）　F 自由な向きの歩みに切りかえ　Z 1 歩もどす　R 最初から　S 画面を保存（SVG）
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

start13 :: V2
start13 = (1, 1)                              -- ★ 出発の運動量 P0 = (s, r)

demo13 :: [V2]
demo13 = [(0.5, 0), (0.75, 0)]                -- ★ 最初に入っている歩み（時刻 1 → 1.5 → 2.25）

data World = World
  { wSteps :: [V2]
  , wFree  :: !Bool                           -- 自由な向きの歩みを許すか
  , wTest  :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "92-13 Angular clock" world0)
  { skBack  = col boardc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World demo13 False []

clockTime :: V2 -> Double                     -- t(P) = s/r
clockTime (s, r) = s / r

pathOf :: V2 -> [V2] -> [V2]
pathOf = scanl (\(a, b) (c, d) -> (a + c, b + d))

view13 :: Env -> (Float, Float, Float)
view13 env = (90, envH env - 150, min 150 ((envW env - 560) / 4.6))

scr13 :: Env -> V2 -> (Float, Float)
scr13 env (x, y) = let (ox, oy, sc) = view13 env in (ox + f2 x * sc, oy - f2 y * sc)

inRegion :: Env -> (Float, Float) -> Bool
inRegion env (mx, my) = let (ox, _, sc) = view13 env in mx > ox && mx < ox + 4.7 * sc && my > 110 && my < envH env - 60

-- マウスの位置へ向かう次の歩み（自由でなければ横向きだけ）
nextStep :: Env -> World -> (Float, Float) -> V2
nextStep env w (mx, my) =
  let (ox, oy, sc) = view13 env
      (lx, ly) = lastOr start13 (pathOf start13 (wSteps w))
  in (realToFrac ((mx - ox) / sc) - lx, if wFree w then realToFrac ((oy - my) / sc) - ly else 0)

draw :: Env -> World -> Picture
draw env w = view env
  ( [ boardBg env
    , hudTitle env "A clock read off directions: t = s/r advances by s(Q)/r" "click add a step Q   F sideways only / any direction   Z undo a step   R restart   S save" "[classical] vectors / [claimed] use"
    , Color (col linec) (Pictures [Line [o, (fst o + 4.7 * sc, snd o)], Line [o, (fst o, snd o - 2.3 * sc)]])
    , note "s (sideways momentum)" (fst o + 4.7 * sc - 180) (snd o + 22) dimc 14
    , note "r" (fst o - 16) (snd o - 2.3 * sc + 10) dimc 14
    , Color (col linec) (dashLine 1 (fst r1) (snd r1) (fst r1 + 4.7 * sc) (snd r1) 4 6)
    , note "r = 1" (fst r1 + 4.7 * sc - 40) (snd r1 - 6) dimc 14 ]
  ++ concat [ [ Color (col dimc) (Line [(fst m, snd m - 4), (fst m, snd m + 4)]) ] ++ [ note ("t=" ++ jsNum t) (fst m - 10) (snd m + 20) dimc 14 | fract' t == 0 ]
            | t <- takeWhile (<= 4.5) (iterate (+ 0.5) 0), let m = scr13 env (t, 1) ]
  ++ concat [ [ if py > 0.02 then Color (colA 120 c) (Line [o, scr13 env (px * (2.3 / py), 2.3)]) else Blank
              , Color (col c) (circleAt (fst s) (snd s) 12) ]
              ++ [ Color (col c) (ringAt (fst hit) (snd hit) 9 1) | py > 0.02 && tt >= 0 && tt < 4.7 ]
              ++ [ note ("P" ++ show i) (fst s + 8) (snd s - 10) c 14 ]
            | (i, p@(px, py)) <- zip [0 :: Int ..] path, let s = scr13 env p, let c = if i == length path - 1 then yel else sky
            , let tt = clockTime p, let hit = scr13 env (tt, 1) ]
  ++ concat [ [ Color (col pink) (arrowLine 2.5 (fst a) (snd a) (fst b) (snd b) 10), note ("Q" ++ show (i + 1)) ((fst a + fst b) / 2 - 8) ((snd a + snd b) / 2 - 12) pink 14 ]
            | (i, (pa, pb)) <- zip [0 :: Int ..] (zip path (drop 1 path)), let a = scr13 env pa, let b = scr13 env pb ]
  ++ [ Color (colA 120 pink) (lineW 1.5 (scr13 env lastP) (scr13 env (fst lastP + fst mq, snd lastP + snd mq))) | inRegion env mouse && length (wSteps w) < 8 ]
  ++ [ panelBox tx ty 420 (envH env - ty - 50)
     , note "step" (tx + 16) (ty + 28) chalk 14, note "s(Q)" (tx + 86) (ty + 28) chalk 14, note "r(Q)" (tx + 160) (ty + 28) chalk 14
     , note "time t" (tx + 232) (ty + 28) chalk 14, note "adv." (tx + 310) (ty + 28) chalk 14, note "=s/r?" (tx + 366) (ty + 28) chalk 14
     , note "P0" (tx + 16) (ty + 54) sky 14, note (fmtN (clockTime (headOr start13 path)) 4) (tx + 232) (ty + 54) sky 14 ]
  ++ concat [ [ note ("Q" ++ show (i + 1)) (tx + 16) y pink 14, note (fmtN qs 3) (tx + 86) y chalk 14, note (fmtN qr 3) (tx + 160) y (if flat then dimc else badc) 14
              , note (fmtN t1 4) (tx + 232) y yel 14, note (fmtN adv 4) (tx + 310) y chalk 14, note (if okk then "OK" else "x") (tx + 384) y (if okk then okc else badc) 14 ]
            | (i, ((qs, qr), (p0, p1))) <- zip [0 :: Int ..] (zip (wSteps w) (zip path (drop 1 path)))
            , let y = ty + 78 + i2f i * 24, let t0 = clockTime p0, let t1 = clockTime p1, let adv = t1 - t0
            , let expect = qs / snd p0, let flat = qr == 0, let okk = flat && abs (adv - expect) < 1e-9 ]
  ++ [ note ("total sideways momentum sum s(Q) = " ++ fmtN tot 4) (tx + 16) yb pink 14
     , note ("clock advance t(end) - t(P0) = " ++ fmtN (clockTime lastP - clockTime (headOr start13 path)) 4) (tx + 16) (yb + 24) yel 14
     , note (if allFlat then "only sideways steps (r stays " ++ fmtN (snd start13) 0 ++ "): the two agree OK" else "with a step r(Q) != 0 the clock does not follow s(Q)") (tx + 16) (yb + 48) (if allFlat then okc else badc) 14 ]
  ++ [ note s (tx + 16) (yb + 84 + i2f i * 20) (if i == 0 then chalk else if i >= 5 then yel else dimc) 14
     | (i, s) <- zip [0 :: Int ..] [ "now: " ++ (if wFree w then "steps in any direction (F: sideways only)" else "sideways steps only (F: any direction)"), ""
                                   , "Time depends only on the direction, so the", "directions before and after a product tell the", "sideways momentum added in between."
                                   , "[claimed] the paper turns the change of direction", "into multiplicity: how many \"fast factors\" the", "clock needs to advance this far" ], not (null s) ]
  ++ [ drawSelfTest env (wTest w) ] )
  where
    (_, _, sc) = view13 env
    path = pathOf start13 (wSteps w)
    lastP = lastOr start13 path
    o = scr13 env (0, 0)
    r1 = scr13 env (0, 1)
    mouse = mouseP env
    mq = nextStep env w mouse
    tx = envW env - 450
    ty = 120
    allFlat = all ((== 0) . snd) (wSteps w)
    tot = foldl' (\a q -> a + fst q) 0 (wSteps w)
    yb = ty + 100 + i2f (max 3 (length (wSteps w))) * 24
    fract' t = t - i2d (floorI t)

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (MouseButton LeftButton) Down _ pos ->
    let m = toP5 env pos
        (lx, ly) = lastOr start13 (pathOf start13 (wSteps w))
        (q0, q1) = nextStep env w m
        q = (i2d (jsRound (q0 * 20)) / 20, i2d (jsRound (q1 * 20)) / 20)   -- 0.05 きざみにそろえる
        bad = ly + snd q < 0.2 || (fst q == 0 && snd q == 0)                -- r が 0 に近づく歩みは受けつけない（時刻が無限大になる）
    in pure (if not (inRegion env m) || length (wSteps w) >= 8 || bad then w else w { wSteps = wSteps w ++ [q] })
  EventKey (Char c) Down _ _
    | c == 'f' || c == 'F' -> pure w { wFree = not (wFree w) }
    | c == 'z' || c == 'Z' -> pure w { wSteps = take (length (wSteps w) - 1) (wSteps w) }
    | c == 'r' || c == 'R' -> pure w { wSteps = demo13, wFree = False }
    | c == 's' || c == 'S' -> saveSvg "angular_clock" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 最初の例（Q1 = 0.5、Q2 = 0.75）で、時刻が 1 → 1.5 → 2.25 と進むのを表で確かめよう
-- 2. R で戻してから、自分で横向きの歩みを足そう。「時計の進み」と「Σ s(Q)」はいつも同じ？
-- 3. F で自由な向きにして、ななめの歩みを足そう。✗ がつくのはなぜ？ r が変わると 1 目もりの大きさが変わる
-- 4. ★ start13 を (1, 2) にすると、横向きの歩みでも進みは s(Q) の半分になる。式 s(Q)/r(P) を確かめよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let path = pathOf (1, 1) demo13
      samples = withSeed 1392 (replicateR 100 (do { a <- rnd; b <- rnd; c <- rnd; d <- rnd; e <- rnd
                                                  ; pure (4 * a - 2, 2 * b - 1, 0.3 + 2 * c, 0.2 + 3 * d, 0.2 + e) }))
      ok1 = and [ abs (clockTime (s0 + sq, 1) - clockTime (s0, 1) - sq) <= 1e-12 | (s0, sq, _, _, _) <- samples ]       -- r(P) = 1、r(Q) = 0
      okR = and [ abs (clockTime (s0 + sq, r) - clockTime (s0, r) - sq / r) <= 1e-12 | (s0, sq, r, _, _) <- samples ]    -- 一般の r(P)、r(Q) = 0
      okDir = and [ abs (clockTime (lam * s0, lam * r) - clockTime (s0, r)) <= 1e-12 | (s0, _, r, lam, _) <- samples ]   -- 長さを変えても同じ
      nBad = length [ () | (s0, sq, _, _, rq) <- samples, abs (clockTime (s0 + sq, 1 + rq) - clockTime (s0, 1) - sq) > 1e-6 ]   -- r(Q) ≠ 0 なら一般にはずれる
      many = pathOf (1, 1) [(0.25, 0), (0.5, 0), (-0.3, 0), (1.2, 0)]
  in [ ("例：P0 = (1, 1) に Q1 = (0.5, 0)、Q2 = (0.75, 0) を足すと、時刻は 1 → 1.5 → 2.25", map clockTime path == [1, 1.5, 2.25])
     , ("r(P) = 1、r(Q) = 0 なら t(P + Q) − t(P) = s(Q)（種つきの乱数で 100 組、誤差 1e-12 未満）", ok1)
     , ("一般の r(P) では、進みは s(Q)/r(P)（100 組）", okR)
     , ("時刻は向きだけで決まる：t(λP) = t(P)（λ > 0、100 組）", okDir)
     , ("r(Q) ≠ 0 の歩みでは、進みは s(Q) からずれる（100 組のうち " ++ show nBad ++ " 組でずれた）", nBad >= 95)
     , ("横向きの歩みを 4 つ足すと、時計の進み = Σ s(Q) = 1.65", near (clockTime (lastOr (0, 1) many) - 1) 1.65 1e-12) ]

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
