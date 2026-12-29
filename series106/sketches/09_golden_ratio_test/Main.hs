-- ============================================
-- 09 黄金比はいちばん美しい？ ─ 9 つの長方形（面積は同じ）から「いちばん好きな 1 つ」をえらぶ実験を、合成の評価者で行う。
-- 「黄金比がえらばれた人数は、9 分の 1 より多い」と言えるかを、二項検定（片側、有意水準 5 %）で調べる。
-- 好みを平らに植えても、結果を見てから検定する長方形をえらぶと、「差がある」と言ってしまう割合がはね上がる。
-- 1 平ら　2 1.618 に山　3 1.4 あたりに山　4 1 と 2 の 2 つの山　M 検定のしかた　↑↓ 人数　N 1 回だけ実験　A 自動　R 最初から　S 保存
-- （黄金比が好まれるという報告には賛否がある。ここで決まるのは「植えた好み」と「検定のしかた」の関係だけ。黄金比の数学は series33）
-- ============================================
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl')
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

ratios :: [Double]                            -- ★ 縦横の比
ratios = [1, 1.2, 1.3, 1.414, 1.5, 1.618, 1.75, 2, 2.4]

ratioS :: Int -> String
ratioS k = "1 : " ++ at' ["1", "1.2", "1.3", "1.414", "1.5", "1.618", "1.75", "2", "2.4"] k ""

golden :: Int                                 -- 黄金比の番号
golden = 5

plantNames, modeNames :: [String]
plantNames = ["flat: all the same", "peak at 1.618", "peak near 1.4", "two peaks, 1 and 2"]
modeNames = ["test 1.618 only, decided in advance", "look first, then test the most chosen one", "look first, with the stricter level 5 %/9"]

type Count = U.Vector Int                     -- 9 つの長方形が、えらばれた人数

data Crit = Crit { crX :: !Int, crA :: !Double }     -- 有意になる最小の人数と、そのときの本当の割合

data World = World { wPlant, wMode, wNp, wRuns, wHits :: !Int, wOne :: !Count, wTrace :: ![P2], wCrit :: ![Crit], wRng :: !Word32, wAuto :: !Bool, wClock :: !Double }

start09 :: World
start09 = restart (World 0 1 90 0 0 U.empty [] [] 1 True 0)

restart :: World -> World                     -- 乱数の種 909 からやり直す
restart w = once w { wCrit = critsOf (wNp w), wRuns = 0, wHits = 0, wTrace = [], wRng = seedOf 909 }

once :: World -> World                        -- 1 回だけ実験
once w = let (c, s) = runR (runExp (prob (wPlant w)) (wNp w)) (wRng w) in w { wOne = c, wRng = s }

critsOf :: Int -> [Crit]
critsOf n = forceList [critical n 0.05, critical n (0.05 / 9)]

prob :: Int -> Vec                            -- 植えた好み → それぞれがえらばれる確率（合計 1）
prob k = U.map (/ U.foldl' (+) 0 a) a
  where
    b r c w = exp (negate ((r - c) * (r - c)) / (2 * w * w))
    a = U.fromList [ case k of { 0 -> 1; 1 -> 0.35 + b r 1.618 0.08; 2 -> 0.3 + b r 1.4 0.13; _ -> 0.3 + b r 1 0.1 + b r 2 0.13 } | r <- ratios ]

runExp :: Vec -> Int -> R Count               -- n 人が 1 つずつえらぶ（1 人に一様乱数を 1 つ）
runExp p n = R (\s -> (U.accumulate (+) (U.replicate 9 0) (U.generate n (\i -> (choose 0 (uniAt s i), 1))), s + fromIntegral n * rngStep))
  where choose !k !u = if k < 8 && u >= U.unsafeIndex p k then choose (k + 1) (u - U.unsafeIndex p k) else k :: Int

tailP :: Int -> Double -> Int -> Double       -- 二項分布の P(X ≧ x)。小さいほうから順に確率を作って足す
tailP n p x = clampv (1 - go 0 ((1 - p) ^ n) 0) 0 1
  where go !k !q !s | k >= x = s
                    | otherwise = go (k + 1) (q * (i2d (n - k) / i2d (k + 1)) * (p / (1 - p))) (s + q)

critical :: Int -> Double -> Crit             -- 人数はとびとびなので、本当の割合は a より少し小さい
critical n a = go 0
  where go x = let t = tailP n (1 / 9) x in if t > a && x <= n then go (x + 1) else Crit x t

critAt :: [Crit] -> Int -> Crit
critAt cr m = at' cr (if m == 2 then 1 else 0) (Crit 0 0)

claim :: [Crit] -> Count -> Int -> Bool       -- 「差がある」と言うか
claim cr c m = (if m == 0 then c U.! golden else U.maximum c) >= crX (critAt cr m)

expected :: [Crit] -> Int -> Double           -- 平らなときの、まちがう割合（m = 1, 2 は 9 つを独立とみなした近似）
expected cr m = if m == 0 then a else 1 - (1 - a) ^ (9 :: Int)
  where a = crA (critAt cr m)

maxRuns :: Int
maxRuns = 6000

main :: IO ()
main = runSketch (sketch "106-09 Is the golden ratio the best?" start09)
  { skBack  = col paperC
  , skStart = \_ -> printSelfTest selfTest >> pure start09
  , skStep  = \_ dt w -> pure (step dt w)
  , skDraw  = draw
  , skEvent = event }

step :: Float -> World -> World               -- 1 フレームに 10 回ずつ、同じ実験をくり返す
step dt w0 = if wRuns w < maxRuns then foldl' (\u _ -> repeat1 u) w [1 .. 10 :: Int] else w
  where
    t = wClock w0 + secs dt
    m = (wMode w0 + 1) `mod` 3
    w | not (wAuto w0) = w0
      | t > 11 = restart w0 { wClock = 0, wMode = m, wPlant = if m == 0 then (wPlant w0 + 1) `mod` 4 else wPlant w0 }
      | otherwise = w0 { wClock = t }
    p = prob (wPlant w)
    repeat1 u = u { wRng = s, wRuns = n, wHits = h, wTrace = if n `mod` 20 == 0 then (i2d n, i2d h / i2d n) : wTrace u else wTrace u, wOne = if n `mod` 200 == 0 then c else wOne u }
      where (c, s) = runR (runExp p (wNp u)) (wRng u)
            n = wRuns u + 1
            h = if claim (wCrit u) c (wMode u) then wHits u + 1 else wHits u

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Is the golden ratio the best? Planted taste and a trap in testing"
      ("1-4: planted taste (" ++ at' plantNames (wPlant w) "" ++ ")   M: way of testing   UP/DOWN: " ++ show (wNp w) ++ " raters   N: one new run   A: auto " ++ onOff (wAuto w) ++ "   R: restart   S: save")
  -- 上：9 つの長方形と、1 回の実験の人数
  , Pictures (map column [0 .. 8])
  , Color (col badC) (dashLine 1.5 (x0, cy) (x0 + wd, cy))
  , txtR 14 badC (x0 + wd) (cy - 8) (show (crX cr) ++ " or more: say 'above 1/9' (one-sided " ++ (if mode == 2 then "5/9" else "5") ++ " %)")
  , txt 14 cobaltC x0 112 "blue: expected from the planted taste"
  , txt 16 ironC x0 y1 ("This run: " ++ (if claim (wCrit w) one mode then "'" ++ ratioS tgt ++ " is special'" else "'nothing special'"))
  -- 左下：検定のしかた
  , Pictures [ Pictures [if on then Color (col sheetC) (rrect (x0 - 8) (y - 19) (envW env * 0.36) 27 6) else Blank, Color (col (if on then ironC else ruleC)) (circleAt (x0 + 6) (y - 5) 10), txt 14 (if on then inkC else dimC) (x0 + 20) y s]
             | (k, s) <- zip [0 ..] modeNames, let { y = y1 + 40 + 28 * i2f k; on = k == mode } ]
  , txt 14 inkC x0 (y1 + 138) ("After " ++ show (wRuns w) ++ " runs of the same experiment,")
  , txt 18 ironC x0 (y1 + 164) ("a difference is reported in " ++ fmtN (100 * i2d (wHits w) / i2d (max 1 (wRuns w))) 1 ++ " %")
  , txt 14 dimC x0 (y1 + 190) (if wPlant w == 0 then "Planted taste is flat: every report is wrong" else "The planted taste is not flat")
  -- 右下：割合の推移
  , plotAxes g "share of runs that report a difference" "runs" [0, 2000, 4000, 6000] (if flat then [0, 0.2, 0.4, 0.6] else [0, 0.5, 1])
  , Color (col dimC) (Line [(gx g, gY g 0.05), (gx g + gw g, gY g 0.05)]), txtR 14 dimC (gx g + gw g - 6) (gY g 0.05 - 5) "5 %"
  , if flat then Pictures [Color (col cobaltC) (dashLine 1.5 (gx g, gY g ex) (gx g + gw g, gY g ex)), txtR 14 cobaltC (gx g + gw g - 50) (gY g ex + (if ex < 0.1 then -20 else 18)) ("computed " ++ fmtN (ex * 100) 1 ++ " %")] else Blank
  , curveXY g ironC 2.5 (wTrace w)
  , drawSelfTest env selfTest ]
  where
    p = prob (wPlant w)
    one = wOne w
    mode = wMode w
    flat = wPlant w == 0
    cr = critAt (wCrit w) mode
    ex = expected (wCrit w) mode
    x0 = 56
    wd = envW env - 112
    cw = wd / 9
    base = envH env * 0.48
    ar = min (cw * 0.52) (envH env * 0.1)
    top9 = max 20 (d2f (U.maximum p) * 90 * 1.5)
    sc = (base - 134) / top9
    per90 = 90 / i2f (wNp w)                  -- 人数がちがっても、90 人あたりの高さで描く
    tgt = if mode == 0 then golden else U.maxIndex one
    cy = base - i2f (crX cr) * per90 * sc
    y1 = base + ar + 72
    g = G (envW env * 0.47) (y1 + 26) (envW env * 0.53 - 60) (envH env - y1 - 104) 0 6000 0 (if flat then 0.6 else 1)
    column k = Pictures
      [ Color (col (if k == golden then amberC else celadonC)) (rrect (cx - rw / 2) (base + 14 + (ar - rh) / 2) rw rh 2)
      , Color (col (if on then ironC else (190, 205, 196))) (rectTL (cx - cw * 0.3) (base - h) (cw * 0.6) h)
      , txtC (if on then 18 else 14) (if on then (255, 255, 255) else inkC) cx (base - 10) (show c)
      , txtC 14 (if k == golden then inkC else dimC) cx (base + ar + 38) (ratioS k)
      , if k == golden then txtC 14 inkC cx (base + ar + 57) "(golden)" else Blank
      , Color (col cobaltC) (thickLine 2.5 (cx - cw * 0.36, base - e) (cx + cw * 0.36, base - e)) ]
      where
        c = one U.! k
        cx = x0 + (i2f k + 0.5) * cw
        h = min top9 (i2f c * per90) * sc
        q = sqrt (d2f (at' ratios k 1))
        (rw, rh) = (ar * q * 1.05, ar * 1.05 / q)
        on = k == tgt
        e = min top9 (d2f (ix p k) * 90) * sc

event :: Env -> Event -> World -> IO World
event env ev w
  | Just _ <- clickOf env ev = pure (once man)
  | otherwise = case keyOf ev of
      Just (KC c) | c `elem` "1234" -> pure (restart man { wPlant = fromEnum c - fromEnum '1' })
      Just (KC 'm') -> pure (restart man { wMode = (wMode w + 1) `mod` 3 })
      Just KU -> pure (restart man { wNp = min 270 (wNp w + 30) })
      Just KD -> pure (restart man { wNp = max 30 (wNp w - 30) })
      Just (KC 'n') -> pure (once man)
      Just (KC 'a') -> pure w { wAuto = not (wAuto w), wClock = 0 }
      Just (KC 'r') -> pure start09
      Just (KC 's') -> saveSvg "golden_ratio_test" env (draw env w) >> pure w
      _ -> pure w
  where man = w { wAuto = False }

-- ---------- やってみよう ----------
-- 1. 1（平ら）のまま M で検定のしかたを変えよう。「差がある」と報告する割合は、何 % から何 % になる？
-- 2. 3（1.4 あたりに山）で「いちばん多い長方形」を調べると、黄金比が 1 位になることはある？
-- 3. ↑ で人数を増やすと、好みに山があるときの割合はどう変わる？　平らなときは？
-- 4. 新聞やウェブで見た「〇〇がいちばん好まれる」は、いくつの候補から、いつえらばれたもの？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("植えた好みは確率（どれも正で合計 1）", and [ near (U.foldl' (+) 0 (prob k)) 1 1e-12 && U.minimum (prob k) > 0 | k <- [0 .. 3] ] && U.maxIndex (prob 1) == golden && U.maxIndex (prob 2) == 3)
  , ("二項分布の手計算：10 回のうち 8 回以上 = 56/1024", near (tailP 10 0.5 8) (56 / 1024) 1e-12 && near (tailP 90 (1 / 9) 0) 1 1e-12)
  , ("有意になる人数：ちょうどその人数で 5 % 以下、1 人少ないと 5 % をこえる", crA c0 <= 0.05 && tailP 90 (1 / 9) (crX c0 - 1) > 0.05 && crA c0 > 0.02)
  , ("平らな好みで 1.618 だけを調べる → まちがう割合は計算どおり（±1.2 %）で 5 % くらい", abs (r0 - crA c0) < 0.012)
  , ("いちばん多いものをえらぶと、まちがう割合は 1 − (1 − a)⁹ くらい（±4 %）で 5 倍以上", abs (r1 - expected cr 1) < 0.04 && r1 > 5 * r0)
  , ("基準を 1/9 に厳しくすると、まちがう割合は 5 % 以下にもどる", r2 <= 0.055 && r2 > 0.002)
  , ("1.618 に山を植えれば、90 人でも半分以上の実験で見つかる", rate 1 0 1000 > 0.5) ]
  where
    cr = critsOf 90
    c0 = critAt cr 0
    rate k m n = i2d (go (0 :: Int) (seedOf (990 + k)) (0 :: Int)) / i2d n
      where p = prob k
            go i s !h | i >= n = h
                      | otherwise = let (c, s') = runR (runExp p 90) s in go (i + 1) s' (if claim cr c m then h + 1 else h)
    (r0, r1, r2) = (rate 0 0 4000, rate 0 1 4000, rate 0 2 4000)

-- ==================================================
-- ここから下は「印象の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（釉薬：灰白の地、鉄の茶色の文字、青磁とコバルト）
type Vec = U.Vector Double                    -- 数の列

type P2 = (Double, Double)                    -- 平面の点（負荷量なら、軸 1 と軸 2 の目もり）

type RGB = (Float, Float, Float)

paperC :: RGB
paperC = (238, 234, 224)                      -- 背景（灰白の釉薬）

sheetC :: RGB
sheetC = (249, 246, 239)                      -- うすい板

ruleC :: RGB
ruleC = (208, 200, 185)                       -- けい線

inkC :: RGB
inkC = (58, 42, 34)                           -- 文字（濃い鉄の茶色）

dimC :: RGB
dimC = (112, 97, 85)                          -- うすい文字

celadonC :: RGB
celadonC = (92, 142, 124)                     -- 青磁

cobaltC :: RGB
cobaltC = (40, 82, 150)                       -- コバルト

ironC :: RGB
ironC = (166, 88, 48)                         -- 鉄の茶色

amberC :: RGB
amberC = (196, 148, 62)                       -- 飴色

okC :: RGB
okC = (46, 118, 86)

badC :: RGB
badC = (190, 40, 40)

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

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

-- 配列の i 番目（なければ 0）
ix :: Vec -> Int -> Double
ix v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

near :: Double -> Double -> Double -> Bool    -- a と b の差が tol 以内
near a b tol = isFin a && abs (a - b) <= tol

-- リストの要素を全部、今すぐ計算する
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs

-- 数を書く（小数 d 桁。"−0.00" は "0.00" に）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "−" else "") ++ (if d > 0 then ip ++ "." ++ fp else ip)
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

-- 目もりの数字（有効数字 3 桁、小数 2 桁まで。うしろの 0 は書かない）
tickN :: Double -> String
tickN v = if '.' `elem` s then dropEnd (== '.') (dropEnd (== '0') s) else s
  where s = fmtN (roundPrec 3 v) 2
        dropEnd p = reverse . dropWhile p . reverse

secs :: Float -> Double                       -- 1 フレームの長さ（長すぎるときは 0.05 秒で切る）
secs dt = clampv (realToFrac dt) 0 0.05

onOff :: Bool -> String
onOff b = if b then "on" else "off"

-- ---- 種つきの乱数（mulberry32。同じ種なら毎回同じ列 → 同じ結果をくり返せる。p5.js 版と同じ列）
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

-- 乱数を順に引く計算（p5.js 版で rnd() を呼ぶ順をそのまま書ける）
newtype R a = R { runR :: Word32 -> (a, Word32) }

instance Functor R where
  fmap f (R g) = R (\s -> case g s of (a, !s') -> (f a, s'))

instance Applicative R where
  pure a = R (\s -> (a, s))
  R f <*> R g = R (\s -> case f s of (h, !s1) -> case g s1 of (a, !s2) -> (h a, s2))

instance Monad R where
  R g >>= k = R (\s -> case g s of (a, !s1) -> runR (k a) s1)

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

unitPos :: Double -> Double -> Double -> Float
unitPos v a b = d2f (clampv ((v - a) / (b - a)) (-0.02) 1.02)

gX, gY :: G -> Double -> Float
gX g v = gx g + unitPos v (gx0 g) (gx1 g) * gw g
gY g v = gy g + gh g - unitPos v (gy0 g) (gy1 g) * gh g

-- カード・題（左上）・横軸の名前（右下）・目もりの数字
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g ttl xl xt yt = Pictures
  [ sheetBox (gx g) (gy g) (gw g) (gh g)
  , Pictures [ txtC 14 dimC (gX g v) (gy g + gh g + 19) (tickN v) | v <- xt ]
  , Pictures [ txtR 14 dimC (gx g - 6) (gY g v + 5) (tickN v) | v <- yt ]
  , txt 14 inkC (gx g) (gy g - 10) ttl
  , txtR 14 dimC (gx g + gw g) (gy g + gh g + 38) xl ]

-- 折れ線。gloss の Line は細いので、太さ w のかわりに少しずつずらして重ねる（太い線は、線分ごとの四角）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) | w > 3.2 -> thickPath w pts
              | otherwise -> Pictures [ Translate dx dy (Line pts) | (dx, dy) <- shifts ]
  _ -> Blank
  where shifts | w <= 1.2 = [(0, 0)]
               | w <= 1.7 = [(0, 0), (0.4, 0.6)]
               | w <= 2.2 = [(-0.5, -0.5), (0.5, -0.5), (0.5, 0.5), (-0.5, 0.5)]
               | otherwise = [ (u, v) | u <- [-0.9, 0, 0.9], v <- [-0.9, 0, 0.9] ]

curveXY :: G -> RGB -> Float -> [P2] -> Picture         -- (横の値, たての値) の列を折れ線に
curveXY g c sw ps = Color (col c) (polyline sw [ (gX g x, gY g y) | (x, y) <- ps, isFin y ])

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env ps = Translate (negate (envW env) / 2) (envH env / 2) (Scale 1 (-1) (Pictures (Color (col paperC) (rectTL 0 0 (envW env) (envH env)) : ps)))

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

-- 左クリックの位置（p5.js の mouseX, mouseY）
clickOf :: Env -> Event -> Maybe (Float, Float)
clickOf env ev = case ev of
  EventKey (MouseButton LeftButton) Down _ (mx, my) -> Just (mx + envW env / 2, envH env / 2 - my)
  _ -> Nothing

-- 画面の文字は ASCII だけ
asciiText :: String -> String
asciiText = concatMap (\c -> case c of { '∞' -> "inf"; '−' -> "-"; _ -> [c] })

-- 大きさ sz・色 c の文字。(x, y) は文字の下の線の左はし・まん中・右はし
txt, txtC, txtR :: Float -> RGB -> Float -> Float -> String -> Picture
txt sz c x y s = Translate x y (Scale 1 (-1) (label 0 0 sz (col c) (asciiText s)))
txtC sz c x y s = txt sz c (x - textW s sz / 2) y s
txtR sz c x y s = txt sz c (x - textW s sz) y s

textW :: String -> Float -> Float             -- 文字の幅（だいたい）
textW s size = i2f (length (asciiText s)) * size * 0.72

-- 左上の見出しと操作の説明（3 つの空白で区切った項目ごとに折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (Pictures [ txt 20 inkC (32 + d) 40 t | d <- [0, 0.7] ] : [ txt 14 dimC 32 (64 + 20 * i2f i) l | (i, l) <- zip [0 ..] (go "" (items s)) ])
  where
    items q = case q of
      "" -> []
      _ -> let (a, rest) = cut q in a : items rest
    cut q = case q of
      (' ' : ' ' : ' ' : rest) -> ("", dropWhile (== ' ') rest)
      (c : rest) -> let (a, r) = cut rest in (c : a, r)
      [] -> ("", "")
    go cur [] = [ cur | not (null cur) ]
    go cur (it : its)
      | null cur = go it its
      | textW (cur ++ "    " ++ it) 14 <= envW env - 64 = go (cur ++ "    " ++ it) its
      | otherwise = cur : go it its

circleAt :: Float -> Float -> Float -> Picture -- 中心 (x, y)、直径 d の円
circleAt x y d = Translate x y (disc (max 0 d / 2))

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

sheetBox :: Float -> Float -> Float -> Float -> Picture -- うすい板（四角）
sheetBox x y w h = Pictures [Color (colA 26 (120, 104, 70)) (rectTL (x + 3) (y + 4) w h), Color (col sheetC) (rectTL x y w h), Color (col ruleC) (frameTL 1 x y w h)]

dashLine :: Float -> (Float, Float) -> (Float, Float) -> Picture  -- 点線（線 5、すき間 5）
dashLine wt (x1, y1) (x2, y2) = Pictures [ lineW wt (p s) (p (min l (s + 5))) | l > 0, s <- takeWhile (< l) (iterate (+ 10) 0) ]
  where
    l = dist2 (x1, y1) (x2, y2)
    p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)

-- ---- 自己テストの道具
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
drawSelfTest env rs = txtR 14 (if all snd rs then okC else badC) (envW env - 32) (envH env - 16) (selfTestLine rs)

-- ---- 図形の道具
-- 角の丸い長方形（左上 (x, y)、角の半径 r）
rrect :: Float -> Float -> Float -> Float -> Float -> Picture
rrect x y w h r = if w <= 0 || h <= 0 then Blank else Polygon (rrPts x y w h r)

rrPts :: Float -> Float -> Float -> Float -> Float -> [Point]
rrPts x y w h r0 = concat [ corner cx cy a | (cx, cy, a) <- [(x + w - r, y + r, -90), (x + w - r, y + h - r, 0), (x + r, y + h - r, 90), (x + r, y + r, 180)] ]
  where
    r = max 0 (min r0 (min w h / 2))
    n = if r > 7 then 5 else 3 :: Int
    corner cx cy a = [ (cx + r * cos t, cy + r * sin t) | k <- [0 .. n], let t = (a + 90 * i2f k / i2f n) * pi / 180 ]
