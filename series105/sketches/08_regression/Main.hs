-- ============================================
-- 08 特徴から印象を予測する（重回帰）─ ランプの「丸み・明るさ・つや」から、「心ひかれる」の評価を予測する式を作る：
--   予測 = b0 + b1·丸み + b2·明るさ + b3·つや（最小二乗法。どの特徴も標準化してあるので、係数の大きさをそのままくらべられる）
-- 明るいランプほどつやもある、というように特徴どうしが似ていると、どちらが効いたのか区別がつかず、係数がふらつく（多重共線性）。予測のほうは、ほとんどふらつかない。
-- ← → 明るさとつやの相関　↑↓ 評価の誤差　D つやを式から外す　スペース 別の人たちの評価　A 自動　R 最初から　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', intercalate)
import Data.Maybe (fromMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

nLamp, reps :: Int                            -- ランプの数、評価をやり直す回数（点の数）
nLamp = 24
reps = 160

coefT :: Vec                                  -- ★ 植えた答え：丸み・明るさ・つやの係数（この教材で決めた模型）
coefT = U.fromList [0.6, 0.5, 0.3]

base08 :: [Vec]                               -- 平均 0・分散 1 で、たがいに無相関な 3 列（グラム–シュミット）
base08 = withSeed 808 (go [] 3)
  where
    n = i2d nLamp
    go qs k
      | k <= (0 :: Int) = pure qs
      | otherwise = randnV nLamp >>= \v0 ->
          let v1 = U.map (subtract (meanV v0)) v0
              v = foldl' (\u q -> let d = U.foldl' (+) 0 (U.zipWith (\a b -> a * b / n) u q) in U.zipWith (\a b -> a - d * b) u q) v1 qs
          in go (qs ++ [U.map (/ sqrt (varV v)) v]) (k - 1)

drawErrs :: Int -> Int -> [Vec]               -- 評価の誤差（標準正規）を n 回ぶん
drawErrs seed n = withSeed (8000 + seed) (mapR (\_ -> randnV nLamp) [1 .. n])

designX :: Double -> Mat                      -- つや = r × 明るさ + 残り（標本の相関がちょうど r）
designX r = V.generate nLamp (\i -> let q k = ix (at' base08 k U.empty) i in U.fromList [1, q 0, q 1, r * q 1 + sqrt (1 - r * r) * q 2])

truthY :: Mat -> Vec
truthY x = U.convert (V.map (\r -> dotV coefT (U.drop 1 r)) x)

vifOf :: Mat -> Int -> Double                 -- 1/(1 − R²)：その特徴を、ほかの特徴で予測したときの R² から
vifOf x k = varV y * i2d nLamp / max 1e-12 (maybe 0 fSse (lsFit (V.map (U.ifilter (\j _ -> j /= k)) x) y))
  where y = colM x k

data World = World
  { wRho, wSig :: !Double, wSeed :: !Int, wDrop, wAuto :: !Bool, wClock :: !Double
  , wErrs :: [Vec], wX :: !Mat, wFits :: !(V.Vector Fit)
  , wVif, wPv :: !Double, wSd :: !Vec }       -- VIF、予測の分散、係数ごとのふらつき（標準偏差）

start08 :: World
start08 = fitAll (World 0 0.8 1 False True 0 (drawErrs 1 reps) V.empty V.empty 0 0 U.empty)

fitAll :: World -> World
fitAll w = w { wX = x, wFits = fits, wVif = vifOf z 2, wPv = meanOf [ varOf [ ix (fPred f) i | f <- fs ] | i <- [0 .. nLamp - 1] ], wSd = U.generate 4 (\k -> sqrt (varOf [ ix (fB f) k | f <- fs ])) }
  where
    x = designX (wRho w)
    z = if wDrop w then V.map (U.take 3) x else x
    y0 = truthY x
    fs = forceList [ fromMaybe (noFit nLamp) (lsFit z (U.zipWith (\v e -> v + wSig w * e) y0 er)) | er <- wErrs w ]
    fits = V.fromList fs

main :: IO ()
main = runSketch (sketch "105-08 Regression" start08)
  { skBack  = col paperC
  , skStart = \_ -> printSelfTest selfTest >> pure start08
  , skStep  = \_ dt w -> pure (step (secs dt) w)
  , skDraw  = draw
  , skEvent = event }

step :: Double -> World -> World
step dt w0 = if wAuto w && abs (r - wRho w) > 0.002 then fitAll w { wRho = r } else w
  where w = w0 { wClock = wClock w0 + dt }
        r = 0.97 * (0.5 - 0.5 * cos (wClock w * 2 * pi / 16))

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Predicting an impression from features: similar features make the coefficients wobble"
      ("left/right: correlation of brightness and gloss (" ++ fmtN (wRho w) 2 ++ ")   up/down: rating error (" ++ fmtN (wSig w) 1 ++ ")   D: drop gloss " ++ onOff (wDrop w) ++ "   space: other people   A: auto " ++ onOff (wAuto w) ++ "   R: restart   S: save")
  , drawLamps w 76 140 wd h
  , drawCloud w which cx 140 cw ch
  , drawCoef w which (envW env - 330) 140 290 h
  , para cx (140 + ch + 70) cw inkC talk
  , footNote env ("Synthetic ratings: the same " ++ show nLamp ++ " lamps, rated " ++ show reps ++ " times by other people. The coefficients are our model")
  , drawSelfTest env selfTest ]
  where
    wd = min 480 ((envW env - 160) / 2.5)
    h = envH env - 250
    cx = wd + 150
    cw = min 360 (envW env - wd - 520)
    ch = min 330 h
    which = floorI (wClock w * 1.5) `mod` reps
    (b1, b2) = (ix coefT 1, ix coefT 2)
    talk | wDrop w = "Without gloss the coefficient calms down. But brightness now carries the gloss effect too: it goes to " ++ fmtN b1 1 ++ " + " ++ fmtN b2 1 ++ " x " ++ fmtN (wRho w) 2 ++ " = " ++ fmtN (b1 + b2 * wRho w) 2
         | wRho w > 0.8 = "The dots form a thin line: when brightness gets more, gloss gets less. The sum is nearly fixed, but not how it is shared"
         | wRho w > 0.45 = "The cloud is getting long and tilted: the two effects are harder and harder to tell apart"
         | otherwise = "The dots lie in a round cloud about the planted answer: both effects can be told apart"

-- ランプ：丸み・明るさ・つやは、標準化した値（およそ −2〜+2）
drawLamp :: Float -> Float -> Float -> Double -> Double -> Double -> Picture
drawLamp x y s ro br gl = Translate x y (Pictures
  [ Pictures [ Color (colA (255 * 0.13 * b) (236, 176, 60)) (circleAt 0 (-s * 0.1) (2 * s * (0.45 + 0.5 * b) * k)) | k <- [0.95, 0.8, 0.65, 0.5, 0.35] ]
  , Color (col (84, 70, 58)) (Pictures [rectTL (-s * 0.025) (s * 0.15) (s * 0.05) (s * 0.26), ellP 0 (s * 0.42) (s * 0.16) (s * 0.04)])
  , Pictures [ Color (col (shade ((i2d k + 0.5) / 8))) (Polygon (clipHalf (\(u, _) -> u + w - i2f k * w / 4) body)) | k <- [0 .. 7 :: Int] ]
  , Color (colA (255 * 0.95 * g * g) (255, 255, 255)) (Polygon [ (-w * 0.42 + u * cos 0.5 - v * sin 0.5, -s * 0.2 + u * sin 0.5 + v * cos 0.5) | (u, v) <- ellPts 0 0 (w * 0.2) (h * 0.34) ]) ])
  where
    unit v lo = d2f (clampv (0.5 + v / 4.4) lo 1)
    b = unit br 0.05
    g = unit gl 0
    q = 0.05 + 0.95 * unit ro 0.04
    w = s * 0.34
    h = s * 0.3
    power v = signum v * abs v ** q
    body = [ (w * power (cos t), -s * 0.1 + h * power (sin t)) | k <- [0 .. 31 :: Int], let t = i2f k / 32 * 2 * pi ]
    p = mixCol (150, 104, 92) (255, 226, 150) (f2d b)
    shade u = if u < 0.4 then mixCol p (90, 50, 60) (0.25 * (1 - u / 0.4)) else mixCol p (90, 50, 60) (0.4 * (u - 0.4) / 0.6)

drawLamps :: World -> Float -> Float -> Float -> Float -> Picture
drawLamps w x y wd h = Pictures
  [ plotAxes g (show nLamp ++ " lamps: gloss (up), brightness (across)") "bright ->" [-2, 0, 2] [-2, 0, 2]
  , Pictures [ drawLamp (gX g (ix r 2)) (gY g (ix r 3)) 46 (ix r 1) (ix r 2) (ix r 3) | r <- V.toList (wX w) ]
  , txt 14 dimC (x + 12) (y + h - 12) "outline = roundness" ]
  where g = G x y wd h (-2.9) 2.9 (-2.9) 2.9

drawCloud :: World -> Int -> Float -> Float -> Float -> Float -> Picture
drawCloud w which x y wd h = Pictures
  [ plotAxes g "gloss coefficient (up)" "brightness coefficient" [-1, 0, 1, 2] [-1, 0, 1]
  , Color (col ruleC) (Pictures [Line [(gX g 0, y), (gX g 0, y + h)], Line [(x, gY g 0), (x + wd, gY g 0)]])
  , Pictures [ dot (k == which) f | (k, f) <- zip [0 ..] (V.toList (wFits w)) ]
  , Color (col mossC) (Pictures [lineW 3 (tx - 10, ty) (tx + 10, ty), lineW 3 (tx, ty - 10) (tx, ty + 10)])
  , txt 14 mossC (tx + 12) (ty - 10) "planted" ]
  where
    g = G x y wd h (-1.1) 2.1 (-1.3) 1.9
    dot on f = dotAt g (colA (if on then 255 else 80) plumC) (if on then 13 else 7) (ix (fB f) 2) (if wDrop w then 0 else ix (fB f) 3)
    tx = gX g (ix coefT 1)
    ty = gY g (ix coefT 2)

drawCoef :: World -> Int -> Float -> Float -> Float -> Float -> Picture
drawCoef w which x y wd h = Pictures
  [ txt 14 inkC (x - 20) (y - 10) ("coefficients, group " ++ show (which + 1))
  , Color (col ruleC) (Line [(zx, y), (zx, y + 156)])
  , Pictures (zipWith row [0 ..] ["round", "bright", "gloss"])
  , txt 14 dimC (x - 20) (y + 176) "green = planted, thin = wobble"
  , Pictures [ Pictures [sheetBox x yy wd 62, txt 14 inkC (x + 14) (yy + 25) a, txt 14 dimC (x + 14) (yy + 47) s, txtR 22 c (x + wd - 12) (yy + 41) (fmtN v (if v > 10 then 1 else 2))]
             | (i, (a, v, s, c)) <- zip [0 ..] boxes, let yy = y + 204 + i * 72, yy + 62 <= y + h + 40 ] ]
  where
    zx = x + 100
    k = 95
    f = fromMaybe (noFit nLamp) (wFits w V.!? which)
    boxes = [ ("VIF (brightness)", wVif w, "variance multiplier", if wVif w > 5 then badC else plumC)
            , ("brightness wobble", ix (wSd w) 2, "standard deviation", if ix (wSd w) 2 > 0.4 then badC else plumC)
            , ("prediction wobble", sqrt (wPv w), "sd, stays the same", mossC) ]
    row :: Int -> String -> Picture
    row j nm
      | wDrop w && j == 2 = Pictures [name, txt 14 dimC (zx + 10) (cy + 5) "(dropped)"]
      | otherwise = Pictures
          [ name
          , Color (col (if b < 0 then mossC else plumC)) (rectTL (min zx (zx + e)) (cy - 12) (abs e) 24)
          , Color (col inkC) (lineW 1.6 (m - s, cy + 17) (m + s, cy + 17))
          , Color (col mossC) (lineW 3 (m, cy - 15) (m, cy + 15))
          , txtR 14 inkC (x + wd) (cy + 5) (fmtN b 2) ]
      where
        cy = y + 28 + i2f j * 50
        name = txtR 14 inkC (x + 60) (cy + 5) nm
        b = ix (fB f) (j + 1)
        e = d2f (clampv b (-0.4) 1.6) * k
        s = d2f (min 1.2 (ix (wSd w) (j + 1))) * k
        m = zx + d2f (ix coefT j) * k

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just KR -> pure (fitAll w { wAuto = False, wRho = min 0.98 (round2 (wRho w + 0.05)) })
  Just KL -> pure (fitAll w { wAuto = False, wRho = max (-0.95) (round2 (wRho w - 0.05)) })
  Just KU -> pure (fitAll w { wSig = min 2 (round1 (wSig w + 0.2)) })
  Just KD -> pure (fitAll w { wSig = max 0 (round1 (wSig w - 0.2)) })
  Just (KC 'd') -> pure (fitAll w { wDrop = not (wDrop w) })
  Just (KC ' ') -> pure (fitAll w { wSeed = wSeed w + 1, wErrs = drawErrs (wSeed w + 1) reps })
  Just (KC 'a') -> pure w { wAuto = not (wAuto w), wClock = 0 }
  Just (KC 'r') -> pure start08
  Just (KC 's') -> saveSvg "regression" env (draw env w) >> pure w
  _ -> pure w
  where round2 v = i2d (jsRound (v * 100)) / 100

-- ---------- やってみよう ----------
-- 1. → で相関を 0.95 にしよう。1 回ごとの係数を見て、「つやはマイナスに効く」と言ってしまいそうな回はある？
-- 2. そのとき「予測のふらつき」は大きくなっている？ 予測に使うだけなら、こまらないこともある
-- 3. D でつやを外すと、明るさの係数はどこへ動く？ それは「明るさの本当の効き目」？
-- 4. ★ coefT の「つや」を −0.3 にして相関を高くすると、どんな見まちがいが起きそう？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("誤差のない評価からは、植えた係数 0.6・0.5・0.3 がそのまま戻る（1e-9 以内）", and [ near (ix (fB f) (k + 1)) (ix coefT k) 1e-9 | k <- [0, 1, 2] ] && near (ix (fB f) 0) 0 1e-9)
  , ("残差は、どの特徴とも直交する（かけて足すと 0）", fSse g > 1 && and [ near (dotV (fRes g) (colM x k)) 0 1e-9 | k <- [0 .. 3] ])
  , ("VIF = 1/(1 − ρ²)：相関 0・0.5・0.8・0.95 で " ++ intercalate "・" (map (`fmtN` 2) vf), and [ near v (1 / (1 - r * r)) 1e-6 | (r, v) <- zip rs vf ])
  , ("係数のふらつきは √VIF に比例する（式 σ√(VIF/n) と 15 % 以内）", and [ abs (sd / (0.8 * sqrt (v / i2d nLamp)) - 1) < 0.15 | (sd, v) <- [(sdA, headOr 1 vf), (sdC, lastOr 1 vf)] ] && sdC > 2.5 * sdA)
  , ("予測のふらつきは、相関を変えても同じ（分散 σ²·4/n と 15 % 以内）", all (\q -> abs (q / (0.64 * 4 / i2d nLamp) - 1) < 0.15) [pvA, pvC])
  , ("相関が高いとき、2 つの係数の和は、それぞれの係数よりずっと落ち着いている", sumC < 0.4 * sdC)
  , ("つやを外すと、明るさの係数は 0.5 + 0.3 × 0.6 = 0.68 になる", near (ix (fB (fitOr (V.map (U.take 3) x) y)) 2) (ix coefT 1 + ix coefT 2 * 0.6) 1e-9) ]
  where
    fitOr a b = fromMaybe (noFit nLamp) (lsFit a b)
    x = designX 0.6
    y = truthY x
    f = fitOr x y
    errs = drawErrs 77 400
    g = fitOr x (U.zipWith (\v e -> v + 0.8 * e) y (headOr U.empty errs))
    rs = [0, 0.5, 0.8, 0.95]
    vf = [ vifOf (designX r) 2 | r <- rs ]
    run r = ( sqrt (varOf [ ix (fB q) 2 | q <- fs ]), meanOf [ varOf [ ix (fPred q) i | q <- fs ] | i <- [0 .. nLamp - 1] ], sqrt (varOf [ ix (fB q) 2 + ix (fB q) 3 | q <- fs ]) )
      where { q0 = designX r; t = truthY q0; fs = [ fitOr q0 (U.zipWith (\v e -> v + 0.8 * e) t er) | er <- errs ] }
    (sdA, pvA, _) = run 0
    (sdC, pvC, sumC) = run 0.95

-- ==================================================
-- ここから下は「感性データの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（植物標本：生成りの台紙、深い苔の緑、黄土、梅紫）
type Vec = U.Vector Double                    -- 数の列

type Mat = V.Vector Vec                       -- 数の表（行のならび）

type RGB = (Float, Float, Float)

paperC :: RGB
paperC = (246, 240, 224)                      -- 台紙

sheetC :: RGB
sheetC = (253, 250, 241)                      -- 標本カード

ruleC :: RGB
ruleC = (208, 198, 172)                       -- けい線

inkC :: RGB
inkC = (40, 48, 38)                           -- 文字

dimC :: RGB
dimC = (104, 106, 88)                         -- うすい文字

mossC :: RGB
mossC = (58, 94, 62)

plumC :: RGB
plumC = (128, 54, 94)

badC :: RGB
badC = (196, 50, 40)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

mixCol :: RGB -> RGB -> Double -> RGB         -- a から b へ t だけ混ぜる
mixCol (a, b, c) (x, y, z) t = (m a x, m b y, m c z)
  where m p q = p + (q - p) * d2f t

-- はさむ（NaN なら a に戻す）
clampv :: Double -> Double -> Double -> Double
clampv v a b = if isNaN v then a else if v < a then a else if v > b then b else v

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

d2f :: Double -> Float                        -- 描くときの Float（NaN・∞ は 0）
d2f v = if isFin v then realToFrac v else 0

f2d :: Float -> Double
f2d = realToFrac

i2d :: Int -> Double
i2d = fromIntegral

i2f :: Int -> Float
i2f = fromIntegral

floorI :: Double -> Int
floorI v = floor (clampv v (-1e15) 1e15)

-- JavaScript の Math.round（.5 は大きいほうへ）
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

round1 :: Double -> Double                    -- 小数 1 桁に丸める
round1 v = i2d (jsRound (v * 10)) / 10

sum' :: [Double] -> Double                    -- 前から順に足す
sum' = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sum' xs / i2d (length xs)

meanV :: Vec -> Double
meanV v = if U.null v then 0 else U.sum v / i2d (U.length v)

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

-- 配列の i 番目（なければ 0）
ix :: Vec -> Int -> Double
ix v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

ixM :: Mat -> Int -> Int -> Double            -- 表の i 行 j 列
ixM m i j = maybe 0 (`ix` j) (m V.!? i)

mat :: Int -> Int -> (Int -> Int -> Double) -> Mat   -- nr 行 nc 列の表をつくる
mat nr nc f = V.generate nr (\i -> U.generate nc (f i))

colM :: Mat -> Int -> Vec                     -- 表の j 列目
colM m j = U.convert (V.map (`ix` j) m)

near :: Double -> Double -> Double -> Bool    -- a と b の差が tol 以内
near a b tol = isFin a && abs (a - b) <= tol

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

lastOr :: a -> [a] -> a
lastOr d xs = if null xs then d else last xs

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

randnV :: Int -> R Vec                        -- 標準正規乱数を n 個
randnV n = R (\s -> (U.generate n (gaussAt s), s + 2 * fromIntegral n * rngStep))

mapR :: (a -> R b) -> [a] -> R [b]            -- 前から順に引いて、結果を集める
mapR f = go []
  where go acc xs = case xs of
          [] -> pure (reverse acc)
          (x : rest) -> f x >>= \y -> y `seq` go (y : acc) rest

-- ---- 統計の小さな道具
varV :: Vec -> Double                         -- 分散（個数で割る）
varV a = let m = meanV a in if U.null a then 0 else U.foldl' (\s v -> s + (v - m) * (v - m)) 0 a / i2d (U.length a)

varOf :: [Double] -> Double
varOf = varV . U.fromList

dotV :: Vec -> Vec -> Double
dotV a b = U.foldl' (+) 0 (U.zipWith (*) a b)

-- ---- 線形代数の小さな道具
-- 連立 1 次方程式 A x = b（ピボットつきのガウスの消去法）。解けないときは Nothing
solveLin :: Mat -> Vec -> Maybe Vec
solveLin a b = fmap back (down 0 (V.zipWith U.snoc a (U.convert b)))
  where
    n = U.length b
    down c m
      | c >= n = Just m
      | abs (ixM m p c) < 1e-10 = Nothing
      | otherwise = down (c + 1) (V.imap (\i r -> if i <= c then r else clear r) m')
      where
        p = foldl' (\k i -> if abs (ixM m i c) > abs (ixM m k c) then i else k) c [c + 1 .. n - 1]
        m' = m V.// [(c, m V.! p), (p, m V.! c)]
        top = m' V.! c
        clear r = let f = ix r c / ix top c in if f == 0 then r else U.imap (\j v -> if j < c then v else v - f * U.unsafeIndex top j) r
    back m = foldl' (\x i -> x U.// [(i, foldl' (\s j -> s - ixM m i j * ix x j) (ixM m i n) [i + 1 .. n - 1] / ixM m i i)]) (U.replicate n 0) [n - 1, n - 2 .. 0]

data Fit = Fit { fB, fPred, fRes :: !Vec, fSse :: !Double }   -- 係数、予測、残差、残差の 2 乗和

-- 最小二乗法：正規方程式 XᵀX b = Xᵀy
lsFit :: Mat -> Vec -> Maybe Fit
lsFit x y = fmap make (solveLin a c)
  where
    p = maybe 0 U.length (x V.!? 0)
    cs = V.generate p (colM x)
    a = mat p p (\i j -> dotV (cs V.! i) (cs V.! j))
    c = U.generate p (\i -> dotV (cs V.! i) y)
    make b = let pr = U.convert (V.map (\r -> dotV r b) x)
                 rs = U.zipWith (-) y pr
             in Fit b pr rs (dotV rs rs)

noFit :: Int -> Fit                           -- 解けなかったときの代わり（係数はすべて 0）
noFit n = Fit (U.replicate 8 0) (U.replicate n 0) (U.replicate n 0) 0

-- ---- カップの絵（gloss にはグラデーションがないので、細いたての帯を並べて丸みを出す）
-- へこみのない多角形を、f >= 0 の側だけに切る
clipHalf :: (Point -> Float) -> [Point] -> [Point]
clipHalf f ps = concat (zipWith edge ps (drop 1 ps ++ take 1 ps))
  where
    edge p@(x0, y0) q@(x1, y1)
      | a >= 0 && b >= 0 = [p]
      | a >= 0 = [p, cut]
      | b >= 0 = [cut]
      | otherwise = []
      where { a = f p; b = f q; t = a / (a - b); cut = (x0 + (x1 - x0) * t, y0 + (y1 - y0) * t) }

ellPts :: Float -> Float -> Float -> Float -> [Point]   -- だ円の輪郭
ellPts cx cy rx ry = [ (cx + rx * cos t, cy + ry * sin t) | k <- [0 .. 23 :: Int], let t = 2 * pi * i2f k / 24 ]

ellP :: Float -> Float -> Float -> Float -> Picture     -- 塗ったただ円
ellP cx cy rx ry = Polygon (ellPts cx cy rx ry)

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

-- 値 (vx, vy) の位置に直径 d の点
dotAt :: G -> Color -> Float -> Double -> Double -> Picture
dotAt g c d vx vy = Color c (circleAt (gX g vx) (gY g vy) d)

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

para :: Float -> Float -> Float -> RGB -> String -> Picture    -- 幅 w で折り返す文（大きさ 14）
para x y w c s = Pictures [ txt 14 c x (y + 20 * i2f i) l | (i, l) <- zip [0 ..] (wrapWords w (words s)) ]

wrapWords :: Float -> [String] -> [String]
wrapWords w = go ""
  where
    go cur [] = [ cur | not (null cur) ]
    go cur (t : ts)
      | null cur = go t ts
      | textW (cur ++ " " ++ t) 14 <= w = go (cur ++ " " ++ t) ts
      | otherwise = cur : go t ts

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

footNote :: Env -> String -> Picture
footNote env = txt 14 dimC 32 (envH env - 16)

circleAt :: Float -> Float -> Float -> Picture -- 中心 (x, y)、直径 d の円
circleAt x y d = Translate x y (disc (max 0 d / 2))

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

sheetBox :: Float -> Float -> Float -> Float -> Picture -- 標本カード（うすい影と、紙の色の四角）
sheetBox x y w h = Pictures [Color (colA 26 (120, 104, 70)) (rectTL (x + 3) (y + 4) w h), Color (col sheetC) (rectTL x y w h), Color (col ruleC) (frameTL 1 x y w h)]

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
drawSelfTest env rs = txtR 14 (if all snd rs then mossC else badC) (envW env - 32) (envH env - 16) (selfTestLine rs)
