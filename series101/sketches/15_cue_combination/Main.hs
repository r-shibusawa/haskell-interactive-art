-- ============================================
-- 15 2 つの感覚を合わせる ─ 同じ物の場所を「目」と「耳」で知るとき、どちらの答えにも雑音（ばらつき）がある。
-- いちばん正確な合わせ方は、信頼度 = 1/分散 で重みをつけた平均：
--   w目 = (1/σ目²) / (1/σ目² + 1/σ耳²)、合わせた答えの分散 = σ目²·σ耳² / (σ目² + σ耳²)（どちらの分散よりも小さい）
-- 片方の雑音を増やすと、重みはもう片方へ移る。目と耳の場所がずれていると、信頼できるほうへ引っぱられる（腹話術の効果の説明）。
-- マウスの左右 本当の場所　↑↓ 目の雑音　← → 耳の雑音　C 目と耳のずれ　スペース 記録を消す　S 画面を保存（SVG）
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

span15 :: Double                              -- 場所の範囲 −30°〜+30°
span15 = 30

nBin15, maxN15 :: Int
nBin15 = 120                                  -- ヒストグラムの区間の数
maxN15 = 20000                                -- 1 つの条件でくり返す回数

weightEye, combinedSd :: Double -> Double -> Double
weightEye s1 s2 = let { a = 1 / (s1 * s1); b = 1 / (s2 * s2) } in a / (a + b)            -- 目の重み（耳の重みは 1 − これ）
combinedSd s1 s2 = sqrt ((s1 * s1 * s2 * s2) / (s1 * s1 + s2 * s2))                      -- 合わせた答えのばらつき

data Trial = Trial { tEye, tEar, tBoth :: !Double }   -- 1 回の実験：目の答え、耳の答え、合わせた答え

trial15 :: Double -> Double -> Double -> R Trial      -- 本当の場所は 0。耳は gap だけずれた場所から
trial15 gap s1 s2 = do
  z1 <- randn
  z2 <- randn
  let a = s1 * z1
      b = gap + s2 * z2
      w = weightEye s1 s2
  pure (Trial a b (w * a + (1 - w) * b))

answers :: Trial -> [Double]
answers (Trial a b c) = [a, b, c]

gaussPdf :: Double -> Double -> Double -> Double
gaussPdf x m s = exp ((negate (x - m) * (x - m)) / (2 * s * s)) / (s * sqrt (2 * pi))

data Tally = Tally { tHist :: !(U.Vector Int), tSum, tSq :: !Double }   -- 答えの記録：ヒストグラム、合計、2 乗の合計

addTally :: [Double] -> Tally -> Tally
addTally xs (Tally h s q) = Tally (U.accum (+) h [ (b, 1) | x <- xs, let b = floorI ((x + span15) / (2 * span15) * i2d nBin15), b >= 0 && b < nBin15 ]) (foldl' (+) s xs) (foldl' (\v x -> v + x * x) q xs)

-- wN = 回数、wTally = 目・耳・合わせた答え の記録、wOne = 上のグラフに見せる 1 回、wRng = 乱数の状態
data World = World { wSigEye, wSigEar, wGap :: !Double, wN :: !Int, wTally :: [Tally], wOne :: !Trial, wRng :: !Word32, wFrame :: !Int, wSeen :: !Bool }

addTrials :: [Trial] -> World -> World
addTrials ts w = w { wN = wN w + length ts, wTally = forceList [ addTally (map f ts) t | (f, t) <- zip [tEye, tEar, tBoth] (wTally w) ] }

clear :: World -> World                       -- 記録を消して、乱数を最初からにする
clear w = addTrials [one] w { wN = 0, wTally = replicate 3 (Tally (U.replicate nBin15 0) 0 0), wOne = one, wRng = s }
  where (one, s) = runR (trial15 (wGap w) (wSigEye w) (wSigEar w)) (seedOf 1500)

start15 :: World
start15 = clear (World 2 5 0 0 [] (Trial 0 0 0) 1 0 False)

main :: IO ()
main = runSketch (sketch "101-15 Cue combination" start15)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure start15
  , skStep  = \_ _ w -> pure (step w)
  , skDraw  = draw
  , skEvent = event }

step :: World -> World
step w0 = w1 { wFrame = fr, wOne = if fr `mod` 45 == 0 then withSeed fr m else wOne w1 }
  where
    m = trial15 (wGap w0) (wSigEye w0) (wSigEar w0)
    fr = wFrame w0 + 1
    (ts, s) = runR (timesR 40 m) (wRng w0)
    w1 = if wN w0 < maxN15 then addTrials ts w0 { wRng = s } else w0   -- 記録は「本当の場所からのずれ」でためる

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Combining two senses: weighted by reliability, better than either one"
      ("Mouse left / right: true place | Up / Down: noise of the eye | Left / Right: noise of the ear | C: gap eye - ear (" ++ showNum gap ++ " deg) | Space: clear | S: save")
  -- 上：今の 1 回（目の答え・耳の答え・合わせた答え）
  , plotAxes g "place [deg]" "one trial: each answer and how sure it is" [-30, -15 .. 30] []
  , Pictures [ Pictures [plotFn g c (if k == 2 then 3 else 2) xs (\x -> gaussPdf x (true + a) sd), Color (col c) (circleAt (gX g (true + a)) (gy g + gh g) 12)]
             | (k, c, sd, a) <- zip4' [0 :: Int ..] cols sds (answers (wOne w)) ]
  , vLine g goldC 2 true
  , note "true place" (gX g true + 6) (gy g + 16) goldC
  , if gap > 0 then Pictures [vDash g goldC (true + gap), if true + gap > 18 then sayR "place of the sound" (gX g (true + gap) - 6) (gy g + 36) 14 (col goldC) else note "place of the sound" (gX g (true + gap) + 6) (gy g + 36) goldC] else Blank
  -- 下：何回もくり返したときの答えの分布
  , plotAxes h "error of the answer [deg] (true place = 0)" ("answers of " ++ show (wN w) ++ " trials (bars = counted, lines = formula)") [-30, -15 .. 30] []
  , Pictures [ Pictures [ Color (colA 90 c) (Pictures [ rectTL (gx h + i2f b / i2f nBin15 * gw h) y (gw h / i2f nBin15) (gy h + gh h - y) | (b, n) <- zip [0 :: Int ..] (U.toList (tHist t)), n > 0, let y = gY h (i2d n / i2d (wN w) / (2 * span15 / i2d nBin15)) ])
                        , plotFn h c 2 xs (\x -> gaussPdf x m sd) ]
             | (c, sd, t, m) <- reorder (zip4' cols sds (wTally w) [0, gap, (1 - we) * gap]) ]
  -- 右：重みと数字
  , note "weights" rx 136 inkC
  , Color (col tealC) (rectTL rx 148 (280 * d2f we) 34)
  , Color (col violC) (rectTL (rx + 280 * d2f we) 148 (280 * d2f (1 - we)) 34)
  , note ("eye " ++ fmtN (100 * we) 0 ++ " %") rx 202 tealC
  , sayR ("ear " ++ fmtN (100 * (1 - we)) 0 ++ " %") (rx + 280) 202 14 (col violC)
  , note "spread (standard deviation) [deg]" rx 246 inkC
  , note "formula" (rx + 110) 272 dimC
  , note "counted" (rx + 210) 272 dimC
  , Pictures [ Pictures [note nm rx y c, note (fmtN sd 2) (rx + 110) y inkC, note (fmtN (tallySd t) 2) (rx + 210) y inkC] | (k, nm, c, (sd, t)) <- zip4' [0 :: Int ..] ["eye", "ear", "combined"] cols (zip sds (wTally w)), let y = 300 + 28 * i2f k ]
  , note ("smaller by " ++ fmtN (100 * (1 - sc / s1)) 0 ++ " % (eye), " ++ fmtN (100 * (1 - sc / s2)) 0 ++ " % (ear)") rx 396 coralC
  , note ("plain average (half and half): " ++ fmtN avg 2) rx 440 inkC
  , note (if avg > min s1 s2 then "-> worse than the better one alone" else "-> still better than either alone") rx 461 dimC
  , if gap > 0
      then Pictures [ notes rx 505 20 goldC ["eye and ear are " ++ showNum gap ++ " deg apart: the", "answer moves " ++ fmtN ((1 - we) * gap) 1 ++ " deg from the eye", "towards the ear"], notes rx 565 19 dimC ["(with a reliable eye, a voice comes", "from the mouth you see)"] ]
      else note "press C to shift the ear" rx 505 goldC
  , notes rx 620 19 dimC ["same idea as the Kalman filter and", "sensor fusion (series on control", "and robots)"]
  , drawSelfTest env selfTest ]
  where
    (s1, s2, gap) = (wSigEye w, wSigEar w, wGap w)
    sc = combinedSd s1 s2
    sds = [s1, s2, sc]
    cols = [tealC, violC, coralC]
    we = weightEye s1 s2
    avg = sqrt (s1 * s1 + s2 * s2) / 2
    x0 = 80
    wd = min 780 (envW env - 460)
    true = case pointer env (wSeen w) of
      Just (mx, _) -> clampv ((mx - realToFrac x0) / realToFrac wd * 2 * span15 - span15) (-15) 15
      Nothing -> 0
    xs = upTo (negate span15) 0.2 span15
    top = max 0.12 (gaussPdf 0 0 sc * 1.12)
    g = G x0 130 wd 210 (negate span15) span15 0 top
    h = G x0 430 wd (max 120 (envH env - 540)) (negate span15) span15 0 top
    rx = x0 + wd + 60
    tallySd t = let m = tSum t / i2d (wN w) in sqrt (max 0 (tSq t / i2d (wN w) - m * m))
    reorder v = case v of { [a, b, c] -> [b, a, c]; _ -> v }   -- 広い山（耳）を先に描く
    zip4' as bs cs ds = [ (a, b, c, d) | ((a, b), (c, d)) <- zip (zip as bs) (zip cs ds) ]

event :: Env -> Event -> World -> IO World
event env ev w0 = case keyOf ev of
  Just KU -> pure (clear w { wSigEye = min 10 (wSigEye w + 0.5) })
  Just KD -> pure (clear w { wSigEye = max 1 (wSigEye w - 0.5) })
  Just KR -> pure (clear w { wSigEar = min 10 (wSigEar w + 0.5) })
  Just KL -> pure (clear w { wSigEar = max 1 (wSigEar w - 0.5) })
  Just (KC 'c') -> pure (clear w { wGap = if wGap w == 0 then 8 else if wGap w == 8 then 14 else 0 })
  Just (KC 's') -> saveSvg "cue_combination" env (draw env w) >> pure w
  Just _ -> pure (clear w)
  Nothing -> pure w
  where w = w0 { wSeen = wSeen w0 || isMotion ev }

-- ---------- やってみよう ----------
-- 1. ↑ で目の雑音を増やそう（暗い所や霧の中のように）。重みはどちらへ移る？
-- 2. 目と耳の雑音を同じにすると、合わせた答えのばらつきは何倍になる？（1/√2 = 0.71 倍）
-- 3. C でずれを作り、目の雑音を 1 → 10 に変えよう。合わせた答えの山はどう動く？
-- 4. ★ trial15 の重み w をいつも 0.5 にすると、数えた値は式とどうずれる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("分散の式：σ目 = 2、σ耳 = 5 なら 4 × 25 / 29 = " ++ fmtN th 3, near (combinedSd 2 5 * combinedSd 2 5) th 1e-12)
  , ("20000 回の実験の分散 " ++ fmtN vC 2 ++ " が式と 10 % 以内で一致", abs (vC / th - 1) < 0.1)
  , ("合わせた答えは、どちらか片方よりばらつきが小さい（" ++ fmtN vA 1 ++ "、" ++ fmtN vB 1 ++ "、" ++ fmtN vC 1 ++ "）", vC < vA && vC < vB && and [ combinedSd a b < min a b | (a, b) <- [(1, 9), (3, 3), (8, 2)] ])
  , ("この重み（目 " ++ fmtN w0 3 ++ "）より分散が小さくなる重みはない", all (\w -> vw w >= vw w0 - 1e-12) (upTo 0 0.01 1) && near (vw w0) th 1e-12 && near w0 (25 / 29) 1e-12)
  , ("目の雑音を増やすと目の重みはへり、雑音が同じなら半分ずつ", and [ weightEye (s + 0.5) 5 < weightEye s 5 | s <- below 1 0.5 10 ] && near9 (weightEye 4 4) 0.5 && near (combinedSd 4 4) (4 / sqrt 2) 1e-12)
  , ("10° のずれがあるとき、答えの平均は耳のほうへ " ++ fmtN shift 2 ++ "° 寄る（実験 " ++ fmtN found 2 ++ "°）", near found shift 0.08) ]
  where
    th = (4 * 25) / 29
    (ts, us) = withSeed 15 ((,) <$> timesR 20000 (trial15 0 2 5) <*> timesR 20000 (trial15 10 2 5))
    vA = varOf (map tEye ts)
    vB = varOf (map tEar ts)
    vC = varOf (map tBoth ts)
    vw w = w * w * 4 + (1 - w) * (1 - w) * 25
    w0 = weightEye 2 5
    shift = (1 - w0) * 10
    found = meanOf (map tBoth us)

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

coralC :: RGB
coralC = (255, 127, 107)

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

floorI :: Double -> Int
floorI v = floor (clampv v (-1e15) 1e15)

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else foldl' (+) 0 xs / i2d (length xs)

-- リストの要素を全部、今すぐ計算する
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs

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

varOf :: [Double] -> Double                   -- 分散（空なら 0）
varOf xs = meanOf [ (x - m) * (x - m) | x <- xs ]
  where m = meanOf xs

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

randn :: R Double                             -- 標準正規乱数
randn = R (\s -> (gaussAt s 0, s + 2 * rngStep))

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

-- 値 v の位置に、枠いっぱいのたて線・横線
vLine, hLine :: G -> RGB -> Float -> Double -> Picture
vLine g c sw v = Color (col c) (lineW sw (gX g v, gy g) (gX g v, gy g + gh g))
hLine g c sw v = Color (col c) (lineW sw (gx g, gY g v) (gx g + gw g, gY g v))

-- 点線のたて線
vDash :: G -> RGB -> Double -> Picture
vDash g c v = Color (col c) (dashLine 1 (gX g v, gy g) (gX g v, gy g + gh g))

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

-- 横の値のリスト xs と、f で計算したたての値を折れ線に
plotFn :: G -> RGB -> Float -> [Double] -> (Double -> Double) -> Picture
plotFn g c sw xs f = curveXY g c sw [ (x, f x) | x <- xs ]

-- a から step ずつ足して、b をこえない所まで（足し算をくり返す。p5.js 版の for と同じ値）
upTo :: Double -> Double -> Double -> [Double]
upTo a step b = takeWhile (<= b) (iterate (+ step) a)

below :: Double -> Double -> Double -> [Double]   -- 同じく、b より小さいあいだ
below a step b = takeWhile (< b) (iterate (+ step) a)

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

circleAt :: Float -> Float -> Float -> Picture -- 中心 (x, y)、直径 d の円
circleAt x y d = Translate x y (disc (max 0 d / 2))

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

dashLine :: Float -> (Float, Float) -> (Float, Float) -> Picture  -- 点線（線 5、すき間 5）
dashLine wt (x1, y1) (x2, y2) = Pictures [ lineW wt (p s) (p (min l (s + 5))) | l > 0, s <- takeWhile (< l) (iterate (+ 10) 0) ]
  where
    l = dist2 (x1, y1) (x2, y2)
    p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)

mouseXY :: Env -> (Float, Float)              -- マウスの位置（p5.js の mouseX, mouseY）
mouseXY env = let (mx, my) = envMouse env in (mx + envW env / 2, envH env / 2 - my)

-- マウスが 1 度でも動いたら、その位置（p5.js の mouseX, mouseY）。まだなら Nothing
pointer :: Env -> Bool -> Maybe (Double, Double)
pointer env seen = if seen then let (mx, my) = mouseXY env in Just (realToFrac mx, realToFrac my) else Nothing

isMotion :: Event -> Bool                     -- マウスが動いた・押された
isMotion ev = case ev of
  EventMotion _ -> True
  EventKey (MouseButton _) _ _ _ -> True
  _ -> False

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
