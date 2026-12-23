-- ============================================
-- 06 3 種類の錐体と色 ─ 光のスペクトル（波長ごとの強さ）は、眼の中で L・M・S の 3 つの数に縮められる。
-- 数 = Σ 光の強さ(λ) × 錐体の感度(λ)。だから、スペクトルがちがっても 3 つの数が同じなら、同じ色に見える（条件等色）。
-- 光 A に「3 つの数を変えない模様」を足したのが光 B。光 C は、1 種類の錐体だけに差が出るように作った光。
-- 1 種類の錐体が欠けた見え方の模型では、A と C の区別もなくなる。
-- 1〜4 光 A の形　← → 光 A の波長　N 足す模様を変える　D 欠ける錐体　S 画面を保存（SVG）
-- （感度の曲線は学習用の近似：440・535・565 nm に山のあるガウス。色空間は series84）
-- ============================================
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl')
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

nLam :: Int                                   -- 波長 400〜700 nm を 5 nm ごとに
nLam = 61

lamOf :: Int -> Double
lamOf i = 400 + 5 * i2d i

sens6 :: [(String, Double, Double, RGB)]      -- ★ [(名前, 山の波長, 幅, 表示の色)]
sens6 = [("L", 565, 42, (255, 127, 107)), ("M", 535, 38, (122, 214, 150)), ("S", 440, 24, (120, 160, 255))]

type Spec = U.Vector Double                   -- スペクトル（61 個の数）

spec :: (Double -> Double) -> Spec
spec f = U.generate nLam (f . lamOf)

bump6 :: Double -> Double -> Double -> Double
bump6 l m s = exp (negate ((l - m) * (l - m)) / (2 * s * s))

cones6 :: [Spec]                              -- L・M・S の感度
cones6 = [ spec (\l -> bump6 l m s) | (_, m, s, _) <- sens6 ]

vdot :: Spec -> Spec -> Double
vdot p q = U.foldl' (+) 0 (U.zipWith (*) p q)

lmsOf :: Spec -> [Double]                     -- スペクトル → 3 つの数
lmsOf sp = [ vdot c sp * 5 | c <- cones6 ]

lightA :: Int -> Double -> Spec               -- 光 A（どの波長でも 0 より少し大きくしておく）
lightA kind m = spec (\l -> 0.12 + 0.6 * f l)
  where f l = case kind of
          0 -> 0.8 + 0.1 * cos ((l - m) / 60)
          1 -> bump6 l m 40
          2 -> 0.8 * bump6 l m 25 + 0.8 * bump6 l (m - 120) 25
          _ -> clampv ((l - 400 + (m - 580)) / 300) 0 1

wavyNoise :: Int -> Spec                      -- 種つきの、なめらかな模様
wavyNoise seed = spec (\l -> foldl' (\s (a, k, p) -> s + a * sin (k * l + p)) 0 cs)
  where cs = withSeed (600 + seed) (timesR 6 ((,,) <$> randn <*> rndRange 0.04 0.11 <*> fmap (* 6.283) rnd))

hideFrom :: Spec -> [Int] -> Spec             -- 模様 v から、idx の錐体に見える成分を取りのぞく（グラム–シュミットの直交化）
hideFrom v idx = foldl' remove v (basis ++ basis)
  where
    remove r q = let t = vdot r q in U.zipWith (\x y -> x - t * y) r q
    basis = foldl' (\qs c -> let b = foldl' remove (at' cones6 c U.empty) qs in qs ++ [U.map (/ sqrt (vdot b b)) b]) [] idx

addPattern :: Spec -> Spec -> Spec            -- a + t·v が負にならない（1.3 もこえない）、いちばん大きい t の 95 % で足す
addPattern a v = U.zipWith (\x y -> x + t * y) a v
  where t = 0.95 * U.foldl' min 1e300 (U.zipWith (\x y -> if y < 0 then x / negate y else if y > 0 then (1.3 - x) / y else 1e300) a v)

partnerB, partnerC :: Spec -> Int -> Spec
partnerB a seed = addPattern a (hideFrom (wavyNoise seed) [0, 1, 2])   -- 3 種類とも同じ数になる相手
-- m 番の錐体にだけ差が出る相手：m の感度から、ほかの 2 種類に見える成分をのぞいた模様を足す
partnerC a m = addPattern a (hideFrom (at' cones6 m U.empty) (filter (/= m) [0, 1, 2]))

-- ---- 画面の色：同じ 3 つの数を、画面の赤・緑・青の光（模型：山が 610・545・455 nm）の強さで作る
solve3 :: [[Double]] -> [Double] -> [Double]  -- 3 × 3 の連立方程式（クラメルの公式）
solve3 m b = [ det [ [ if j == c then bi else v | (j, v) <- zip [0 ..] row ] | (row, bi) <- zip m b ] / det m | c <- [0 .. 2 :: Int] ]
  where det q = case q of
          [[a, d, g], [e, f, h], [p, r, s]] -> a * (f * s - h * r) - d * (e * s - h * p) + g * (e * r - f * p)
          _ -> 1

pmat6 :: [[Double]]                           -- pmat6[錐体][画面の色]
pmat6 = foldr (zipWith (:)) [[], [], []] [ lmsOf (spec (\l -> bump6 l m s)) | (m, s) <- [(610, 14), (545, 16), (455, 12)] ]

white6, wrgb6 :: [Double]                     -- 一様な光の 3 つの数と、それを作る画面の光の強さ
white6 = lmsOf (U.replicate nLam 1)
wrgb6 = solve3 pmat6 white6

screenParts :: [Double] -> [Double]           -- 3 つの数 → 画面の赤・緑・青（白を 1 とする）
screenParts q = zipWith (/) (solve3 pmat6 q) wrgb6

lmsToRgb :: Double -> [Double] -> [Double]    -- 画面で出せない分は切りつめる
lmsToRgb gain q = [ 255 * clampv (v * gain) 0 1 ** (1 / 2.2) | v <- screenParts q ]

rgbC :: [Double] -> RGB
rgbC q = case map d2f q of { [r, g, b] -> (r, g, b); _ -> inkC }

-- 錐体 m が欠けた模型：その数を、残りの錐体から決めた値（白がそのままになる比）で置きかえる
missingView :: Int -> [Double] -> [Double]
missingView m q = case (q, white6) of
  ([l, md, s], [wl, wm, ws]) -> case m of
    0 -> [md / wm * wl, md, s]
    1 -> [l, l / wl * wm, s]
    _ -> [l, md, 0.5 * (l / wl + md / wm) * ws]
  _ -> q

data World = World { wKind :: !Int, wPeak :: !Double, wMiss, wSeed :: !Int, wA, wB, wC :: !Spec }

rebuild :: Int -> Double -> Int -> Int -> World
rebuild kind m miss seed = let a = lightA kind m in World kind m miss seed a (partnerB a seed) (partnerC a miss)

main :: IO ()
main = runSketch (sketch "101-06 Three kinds of cones" (rebuild 1 580 0 1))
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure (rebuild 1 580 0 1)
  , skDraw  = draw
  , skEvent = event }

rainbow :: Maybe Int -> [RGB]                 -- 虹の帯の色（Just m なら、錐体 m が欠けた見え方）
rainbow miss = [ rgbC (lmsToRgb 5 (maybe id missingView miss (lmsOf (spec (\l -> 0.004 + bump6 l (lamOf i) 6 * 0.9))))) | i <- [0 .. nLam - 1] ]

rainbows :: [[RGB]]                           -- 欠けていない帯と、L・M・S が欠けた帯（先に計算しておく）
rainbows = map rainbow (Nothing : map Just [0, 1, 2])

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Three kinds of cones: a whole spectrum becomes just three numbers"
      ("1-4: light A (" ++ at' ["almost flat", "one hill", "two hills", "rising"] (wKind w) "" ++ ") | Left / Right: wavelength of A | N: other pattern | D: missing cone (" ++ nm ++ ") | S: save")
  , plotAxes gc "" "sensitivity of the cones (rough, for learning)" [] [0, 1]
  , Pictures [ Pictures [drawCurve gc c 2.5 lamOf v, noteS 15 s (gX gc m + dx) (gy gc + 20) c] | ((s, m, _, c), v, dx) <- zip3 sens6 cones6 [16, -18, -18] ]
  -- 虹の帯：欠けていない見え方と、欠けた見え方
  , Pictures [ band (gy gc + 128) (at' rainbows 0 []), band (gy gc + 154) (at' rainbows (wMiss w + 1) []) ]
  , note "all 3" 12 (gy gc + 145) inkC
  , note ("no " ++ nm) 12 (gy gc + 171) inkC
  , plotAxes g "wavelength [nm]" "spectra (A gold, B teal, C violet)" [400, 500, 600, 700] [0, 0.5, 1]
  , Pictures [ drawCurve g c 2.5 lamOf v | (v, _, c) <- trio ]
  , note "A = the original light" 70 (yb + 66) goldC
  , note "B = A + a pattern no cone can see (metamer: same colour)" 70 (yb + 90) tealC
  , note ("C = A + a pattern only the " ++ nm ++ " cone can see") 70 (yb + 114) violC
  , notes 70 (yb + 146) 20 dimC ["colours: rough, from a model of the screen's lights.", "one model only; people vary. Not a colour vision test"]
  -- 右：3 つの数と見え方
  , Pictures [ column (x0 + i2f k * cw) t | (k, t) <- zip [0 :: Int ..] trio ]
  , note "seen with all three cones" (x0 + 8) 332 inkC
  , note ("seen without the " ++ nm ++ " cone (model)") (x0 + 8) 518 inkC
  , compare2 466 id
  , compare2 654 seenAs
  , note (show nLam ++ " numbers -> 3 numbers (L, M, S): differences get lost") (x0 + 8) 704 dimC
  , drawSelfTest env selfTest ]
  where
    nm = at' [ s | (s, _, _, _) <- sens6 ] (wMiss w) ""
    seenAs = missingView (wMiss w)
    wd = min 520 (envW env * 0.42)
    gc = G 70 112 wd 120 400 700 0 1.05
    band y cs = Pictures [ Color (col c) (rectTL (70 + i2f i / i2f nLam * wd) y (wd / i2f nLam + 1) 22) | (i, c) <- zip [0 ..] cs ]
    g = G 70 332 wd (max 140 (envH env - 332 - 250)) 400 700 0 1.35
    yb = gy g + gh g
    trio = [(wA w, "A", goldC), (wB w, "B", tealC), (wC w, "C", violC)]
    x0 = 70 + wd + 70
    cw = max 130 (min 190 ((envW env - x0 - 40) / 3))
    top = maximum (1e-9 : lmsOf (wA w) ++ lmsOf (wC w))
    gain = 1 / maximum (1e-9 : concat [ screenParts q ++ screenParts (seenAs q) | (v, _, _) <- trio, let q = lmsOf v ])   -- いちばん明るい成分が、ちょうど画面の最大になるように
    column x (v, s, c) = Pictures
      [ noteS 17 ("light " ++ s) (x + 8) 126 c
      , Pictures [ Pictures [Color (col cc) (rectTL xx (270 - h) 28 h), note cn (xx + 9) 288 cc, note (fmtN q 1) (xx - 4) (264 - h) inkC]
                 | (i, q, (cn, _, _, cc)) <- zip3 [0 :: Int ..] (lmsOf v) sens6, let { xx = x + 12 + i2f i * 56; h = d2f (q / top) * 110 } ]
      , Color (col (rgbC (lmsToRgb gain (lmsOf v)))) (rectTL (x + 8) 344 (cw - 22) 100)
      , Color (col (rgbC (lmsToRgb gain (seenAs (lmsOf v))))) (rectTL (x + 8) 530 (cw - 22) 100) ]
    compare2 y f = Pictures [note ("A and B: " ++ verdict (wB w)) (x0 + 8) y tealC, note ("A and C: " ++ verdict (wC w)) (x0 + 8 + 1.5 * cw) y violC]
      where verdict v = let d = maximum (zipWith (\p q -> abs (p - q)) (f (lmsOf (wA w))) (f (lmsOf v)))
                        in if d < 1e-6 then "same colour" else "differ by " ++ fmtN d 1

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just (KC c) | c >= '1' && c <= '4' -> pure (rebuild (fromEnum c - fromEnum '1') (wPeak w) (wMiss w) (wSeed w))
  Just KL -> pure (rebuild (wKind w) (max 450 (wPeak w - 10)) (wMiss w) (wSeed w))
  Just KR -> pure (rebuild (wKind w) (min 660 (wPeak w + 10)) (wMiss w) (wSeed w))
  Just (KC 'n') -> pure (rebuild (wKind w) (wPeak w) (wMiss w) (wSeed w + 1))
  Just (KC 'd') -> pure (rebuild (wKind w) (wPeak w) ((wMiss w + 1) `mod` 3) (wSeed w))
  Just (KC 's') -> saveSvg "three_cones" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. N をくり返し押そう。光 B のスペクトルはどんどん変わるのに、色が変わらないのはなぜ？
-- 2. D で欠ける錐体を変えて、虹の帯の 2 段目を見よう。どこの色の差が小さくなる？
-- 3. テレビやスマートフォンは、赤・緑・青の 3 つの光だけでたくさんの色を見せる。それができる理由は？
-- 4. ★ sens6 の L の山を 540 にして M に近づけると、虹の帯や A と C の差はどうなる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("感度の山は L 565、M 535、S 440 nm", map (lamOf . argMaxV) cones6 == [565, 535, 440])
  , ("条件等色：5 つの光 B はスペクトルがちがうのに、L・M・S は光 A と 1e-9 以内で同じ", and [ equal (lmsOf a) (lmsOf b) && maxV (U.map abs (U.zipWith (-) a b)) >= 0.05 | b <- bs ])
  , ("光 B はどの波長でも 0 以上（本当に作れる光）", all (U.all (>= 0)) bs)
  , ("光 C は、えらんだ 1 種類の錐体の数だけがちがう", and [ if k == m then abs (p - q) > 0.5 else near9 p q | m <- [0, 1, 2], (k, p, q) <- zip3 [0 ..] (lmsOf a) (lmsOf (partnerC a m)) ])
  , ("その錐体が欠けた模型では、A と C は区別できない", and [ equal (missingView m (lmsOf a)) (missingView m (lmsOf (partnerC a m))) | m <- [0, 1, 2] ])
  , ("一様な光は白に見え、1 種類欠けた模型でも白のまま", all (\v -> near v 255 1e-6) (lmsToRgb 1 white6) && and [ equal (missingView m white6) white6 | m <- [0, 1, 2] ])
  , ("光を 2 倍にすると、3 つの数も 2 倍（足し算とかけ算だけの変換）", equal (lmsOf (U.map (2 *) a)) (map (2 *) (lmsOf a))) ]
  where
    a = lightA 1 580
    bs = [ partnerB a s | s <- [1 .. 5] ]
    equal p q = length p == 3 && and (zipWith near9 p q)

-- ==================================================
-- ここから下は「感覚の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（標本と光：深い青緑の暗がり、サンゴ色の信号、淡い金色の刺激）
type RGB = (Float, Float, Float)

bgC :: RGB
bgC = (8, 26, 31)                             -- 背景（深い青緑の暗がり）

inkC :: RGB
inkC = (240, 234, 220)                        -- 文字（オフホワイト）

goldC :: RGB
goldC = (240, 206, 130)

tealC :: RGB
tealC = (96, 200, 194)

violC :: RGB
violC = (178, 158, 240)

okC :: RGB
okC = (122, 214, 150)

badC :: RGB
badC = (255, 92, 92)

dimC :: RGB
dimC = (146, 174, 176)

panelC :: RGB
panelC = (14, 40, 47)

lineC :: RGB
lineC = (48, 86, 92)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- はさむ（NaN なら a に戻す）
clampv :: Double -> Double -> Double -> Double
clampv v a b = if isNaN v then a else if v < a then a else if v > b then b else v

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

d2f :: Double -> Float                        -- 描くときの Float（NaN・∞ は 0）
d2f v = if isFin v then realToFrac v else 0

i2d :: Int -> Double
i2d = fromIntegral

i2f :: Int -> Float
i2f = fromIntegral

-- いちばん大きい値の番号（同点なら小さい番号）
argMaxV :: U.Vector Double -> Int
argMaxV v = if U.null v then 0 else U.maxIndexBy (\a b -> if a < b then LT else GT) v

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

-- 数を書く（小数 d 桁。"-0.00" は "0.00" に。JavaScript の toFixed と同じ）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "-" else "") ++ (if d > 0 then ip ++ "." ++ fp else ip)
  where
    n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer
    ds = show n
    padded = replicate (d + 1 - length ds) '0' ++ ds
    (ip, fp) = splitAt (length padded - d) padded

-- 有効数字 k 桁の整数 n と 10 の指数 e（|v| ≈ n × 10^(e − k + 1)）
digitsOf :: Int -> Double -> (Integer, Int)
digitsOf k v
  | n1 >= top = (n1 `div` 10, e1 + 1)
  | otherwise = (n1, e1)
  where
    a = toRational (abs v)
    top = 10 ^ k :: Integer
    pick e = (floor (a / (10 ^^ (e - k + 1)) + 1 / 2) :: Integer, e)
    e0 = floor (logBase 10 (abs v)) :: Int
    (n1, e1) = case pick e0 of
      (n, e) | n >= top -> pick (e + 1)
             | n < top `div` 10 -> pick (e - 1)
             | otherwise -> (n, e)

-- 有効数字 k 桁に丸めた数（JavaScript の +v.toPrecision(k)）
roundPrec :: Int -> Double -> Double
roundPrec k v
  | not (isFin v) || v == 0 = 0
  | otherwise = let (n, e) = digitsOf k v in signum v * fromRational (fromIntegral n * 10 ^^ (e - k + 1))

-- いちばん短い 10 進数で書く（JavaScript の String(v)）
showNum :: Double -> String
showNum v
  | not (isFin v) = fmtN v 0
  | v == 0 = "0"
  | v < 0 = '-' : showNum (negate v)
  | e >= k && e <= 21 = ds ++ replicate (e - k) '0'
  | e > 0 && e <= 21 = take e ds ++ "." ++ drop e ds
  | e > -6 && e <= 0 = "0." ++ replicate (negate e) '0' ++ ds
  | otherwise = take 1 ds ++ (if k > 1 then "." ++ drop 1 ds else "") ++ "e" ++ (if e > 0 then "+" else "-") ++ show (abs (e - 1))
  where
    (ds0, e) = floatToDigits 10 v
    ds = concatMap show ds0
    k = length ds

-- 配列の最大（空なら −1e9）
maxV :: U.Vector Double -> Double
maxV = U.foldl' max (-1e9)

-- ---- 種つきの乱数（mulberry32。同じ種なら毎回同じ列 → 同じ信号・同じ雑音をくり返せる。p5.js 版と同じ列）
-- 状態は 32 ビットの数で、1 回引くごとに決まった数 rngStep だけ進む。だから k 回先の値へ直接とべる
rngStep :: Word32
rngStep = 0x6d2b79f5

seedOf :: Int -> Word32                       -- 種 s → はじめの状態（0 なら 1）
seedOf s = let w = fromIntegral s in if w == 0 then 1 else w

uniAt :: Word32 -> Int -> Double              -- 状態 s から k 番目（0 から数える）の 0〜1 の一様乱数
uniAt s k =
  let a = s + rngStep * fromIntegral (k + 1)
      t1 = (a `xor` (a `shiftR` 15)) * (a .|. 1)
      t2 = t1 `xor` (t1 + (t1 `xor` (t1 `shiftR` 7)) * (t1 .|. 61))
  in fromIntegral (t2 `xor` (t2 `shiftR` 14)) / 4294967296

-- 状態 s から k 番目の標準正規乱数（ボックス–ミュラー法。1 つに一様乱数を 2 つ使う）
gaussAt :: Word32 -> Int -> Double
gaussAt s k = sqrt (-2 * log (1 - uniAt s (2 * k))) * cos (2 * pi * uniAt s (2 * k + 1))

-- 乱数を順に引く計算（p5.js 版で rnd() を呼ぶ順をそのまま書ける）
newtype R a = R { runR :: Word32 -> (a, Word32) }

instance Functor R where
  fmap f (R g) = R (\s -> case g s of (a, !s') -> (f a, s'))

instance Applicative R where
  pure a = R (\s -> (a, s))
  R f <*> R g = R (\s -> case f s of (h, !s1) -> case g s1 of (a, !s2) -> (h a, s2))

instance Monad R where
  R g >>= k = R (\s -> case g s of (a, !s1) -> runR (k a) s1)

withSeed :: Int -> R a -> a                   -- 種 s から始めて結果だけ
withSeed s m = fst (runR m (seedOf s))

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\s -> (uniAt s 0, s + rngStep))

randn :: R Double                             -- 標準正規乱数
randn = R (\s -> (gaussAt s 0, s + 2 * rngStep))

rndRange :: Double -> Double -> R Double      -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd

timesR :: Int -> R a -> R [a]                 -- n 回くり返して結果を順に集める
timesR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else m >>= \x -> x `seq` go (k - 1) (x : acc)

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

unitPos :: Double -> Double -> Double -> Float
unitPos v a b = d2f (clampv ((v - a) / (b - a)) (-0.02) 1.02)

gX, gY :: G -> Double -> Float
gX g v = gx g + unitPos v (gx0 g) (gx1 g) * gw g
gY g v = gy g + gh g - unitPos v (gy0 g) (gy1 g) * gh g

-- 枠・数字・軸の名前（単位つき）
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures
  [ Color (col panelC) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Color (col lineC) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , Pictures [ sayC (tick v) (gX g v) (gy g + gh g + 19) 14 (col dimC) | v <- xt ]
  , Pictures [ sayR (tick v) (gx g - 6) (gY g v + 5) 14 (col dimC) | v <- yt ]
  , sayR xl (gx g + gw g) (gy g + gh g + 37) 14 (col inkC)
  , say yl (gx g) (gy g - 8) 14 (col inkC) ]
  where tick = showNum . roundPrec 4

-- 折れ線。gloss の Line は細いので、太さ w のかわりに少しずつずらして重ねる（線分ごとに四角を作るより軽い）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> Pictures [ Translate dx dy (Line pts) | (dx, dy) <- shifts ]
  _ -> Blank
  where shifts | w <= 1.2 = [(0, 0)]
               | w <= 1.7 = [(0, 0), (0.4, 0.6)]
               | otherwise = [(-0.5, -0.5), (0.5, -0.5), (0.5, 0.5), (-0.5, 0.5)]

-- (横の値, たての値) の列を折れ線に
curveXY :: G -> RGB -> Float -> [(Double, Double)] -> Picture
curveXY g c sw ps = Color (col c) (polyline sw [ (gX g x, gY g y) | (x, y) <- ps, isFin y ])

-- ys の i 番目を x = xOf i に。長いときは間引いて 700 点まで
drawCurve :: G -> RGB -> Float -> (Int -> Double) -> U.Vector Double -> Picture
drawCurve g c sw xOf ys = curveXY g c sw [ (xOf i, U.unsafeIndex ys i) | i <- [0, stride .. n - 1] ]
  where n = U.length ys
        stride = max 1 ((n + 699) `div` 700)

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env ps = Translate (negate (envW env) / 2) (envH env / 2) (Scale 1 (-1) (Pictures (Color (col bgC) (rectTL 0 0 (envW env) (envH env)) : ps)))

-- 押されたキー（文字は小文字にそろえる。スペースは ' '）
data K = KC Char | KU | KD | KL | KR deriving Eq

keyOf :: Event -> Maybe K
keyOf ev = case ev of
  EventKey (Char c) Down _ _ -> Just (KC (if c >= 'A' && c <= 'Z' then toEnum (fromEnum c + 32) else c))
  EventKey (SpecialKey k) Down _ _ -> case k of
    KeySpace -> Just (KC ' ')
    KeyUp -> Just KU
    KeyDown -> Just KD
    KeyLeft -> Just KL
    KeyRight -> Just KR
    _ -> Nothing
  _ -> Nothing

-- 画面の文字は ASCII だけ
asciiText :: String -> String
asciiText = concatMap (\c -> case c of { '∞' -> "inf"; '−' -> "-"; 'µ' -> "u"; _ -> [c] })

-- 左下が (x, y) の文字（y は文字の下の線）。中央揃えと右揃え
say, sayC, sayR :: String -> Float -> Float -> Float -> Color -> Picture
say s x y size c = Translate x y (Scale 1 (-1) (label 0 0 size c (asciiText s)))
sayC s x y size c = say s (x - textW s size / 2) y size c
sayR s x y size c = say s (x - textW s size) y size c

textW :: String -> Float -> Float             -- 文字の幅（だいたい）
textW s size = i2f (length (asciiText s)) * size * 0.72

note :: String -> Float -> Float -> RGB -> Picture          -- 説明の文字（大きさ 14）
note s x y c = say s x y 14 (col c)

noteS :: Float -> String -> Float -> Float -> RGB -> Picture -- 大きさ sz の文字
noteS sz s x y c = say s x y sz (col c)

notes :: Float -> Float -> Float -> RGB -> [String] -> Picture -- 何行かの説明（行の間隔 lead）
notes x y lead c ls = Pictures [ note s x (y + lead * i2f i) c | (i, s) <- zip [0 ..] ls ]

-- 左上の見出しと操作の説明（幅に合わせて単語の切れ目で折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [say t 30 36 20 (col inkC), notes 30 60 18 dimC (wrapText (envW env - 60) s)]

wrapText :: Float -> String -> [String]
wrapText w = go "" . words
  where
    go cur [] = [cur | not (null cur)]
    go cur (wd : ws)
      | null cur = go wd ws
      | textW (cur ++ " " ++ wd) 14 <= w = go (cur ++ " " ++ wd) ws
      | otherwise = cur : go wd ws

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

-- ---- 自己テストの道具
near :: Double -> Double -> Double -> Bool    -- a と b の差が tol 以内
near a b tol = isFin a && abs (a - b) <= tol

-- 結果を端末に出す（テストモードでは失敗した項目とまとめの 1 行だけ）
printSelfTest :: [(String, Bool)] -> IO ()
printSelfTest rs = do
  hSetEncoding stdout utf8
  quiet <- lookupEnv "ART_TEST"
  forM_ rs $ \(nm, ok) -> when (quiet == Nothing || not ok) (putStrLn ((if ok then "OK    " else "FAIL  ") ++ nm))
  putStrLn (selfTestLine rs)

selfTestLine :: [(String, Bool)] -> String
selfTestLine rs = "Self-test " ++ (if all snd rs then "OK " else "FAIL ") ++ show (length (filter snd rs)) ++ " / " ++ show (length rs)

drawSelfTest :: Env -> [(String, Bool)] -> Picture   -- 右下に小さく
drawSelfTest env rs = say (selfTestLine rs) (envW env - 210) (envH env - 14) 14 (col (if all snd rs then okC else badC))

near9 :: Double -> Double -> Bool             -- a と b の差が 1e-9 以内
near9 a b = near a b 1e-9
