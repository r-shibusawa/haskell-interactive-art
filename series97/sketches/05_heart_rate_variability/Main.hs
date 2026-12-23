-- ============================================
-- 05 心拍のゆらぎ ─ 心臓は時計のように正確には打たない。R 波から次の R 波までの時間（RR 間隔）は、呼吸などで 1 拍ごとに少し変わる。
-- RR 間隔の列から、ゆらぎの大きさを数にする：SDNN = 標準偏差（全体のゆらぎ）、RMSSD = となり合う差の 2 乗平均の平方根（速いゆらぎ）。
-- ポアンカレ・プロット = 横に RR[n]、縦に RR[n+1] を打った図。斜めの線に直角な向きの広がりが SD1、線にそった広がりが SD2。
-- RR 間隔は模型で作る：平均 + 呼吸のゆらぎ（0.25 Hz）+ 遅いゆらぎ（0.1 Hz）+ ゆっくりした変化 + 種つきの雑音。本物の記録ではない
-- 操作：← → 呼吸によるゆらぎの大きさ　N 種を変える　スペース 止める／動かす　0 もとに戻す　S 画面を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2, at)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.Char (toLower)
import Data.List (foldl')
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

nBeat :: Int
nBeat = 300                                   -- ★ 拍の数

meanRr, fResp, fsE :: Double
meanRr = 0.85                                 -- ★ 平均の RR 間隔 [s]（0.85 s ≒ 71 拍/分）
fResp = 0.25                                  -- ★ 呼吸の速さ [Hz]（0.25 Hz = 1 分に 15 回）
fsE = 250                                     -- 心電図の標本化周波数 [Hz]

data World = World
  { wResp   :: !Double                        -- 呼吸によるゆらぎの大きさ [s]
  , wSeed   :: !Int
  , wPaused :: !Bool
  , wCur    :: !Double                        -- 今見ている拍
  , wRr     :: !Sig                           -- RR 間隔 [ms]
  , wStat   :: !Hrv
  , wEcg    :: !Sig
  , wTest   :: [(String, Bool)] }

world0 :: World
world0 = rebuild (World 0.04 5 False 0 U.empty (Hrv 0 0 0 0 0) U.empty selfTest)

main :: IO ()
main = runSketch (sketch "97-05 Heart rate variability" world0)
  { skBack  = col bgc
  , skStart = \_ -> printSelfTest selfTest >> (pure $! world0)
  , skStep  = \_ dt w -> pure (if wPaused w then w else let c = wCur w + msOf dt / 1000 * 5 in w { wCur = if c >= i2d (nBeat - 1) then 0 else c })
  , skDraw  = draw
  , skEvent = event }

makeRrMs :: Double -> Int -> [Double]         -- RR 間隔の列 [ms]
makeRrMs resp seed = map (* 1000) (makeRR nBeat (RRp { rrMean = meanRr, rrResp = resp, rrFResp = fResp, rrLf = 0.025, rrDrift = 0.02, rrSd = 0.008 }) seed)

data Hrv = Hrv { hMean, hSdnn, hRmssd, hSd1, hSd2 :: !Double }

hrvStats :: [Double] -> Hrv                   -- RR 間隔の列 [ms] → ゆらぎの指標 [ms]
hrvStats rr = Hrv (meanOf rr) (sdOf rr) (rmssdOf rr) (sdOf [ (y - x) / sqrt 2 | (x, y) <- ps ]) (sdOf [ (y + x) / sqrt 2 | (x, y) <- ps ])
  where ps = zip rr (drop 1 rr)               -- 点の集まりを 45° 回して、2 つの向きの広がりを測る

rebuild :: World -> World
rebuild w = let rr = makeRrMs (wResp w) (wSeed w)
            in w { wRr = U.fromList rr, wStat = hrvStats rr, wEcg = ecgRecord [ (t, ecgWaves) | t <- beatTimes (map (/ 1000) (take 10 rr)) 0.5 ] fsE 7 }

draw :: Env -> World -> Picture
draw env w = screen env (wTest w) "Heart rate variability: turning RR intervals into numbers and pictures"
  ("<- -> breathing part (now +-" ++ fmtN (wResp w * 1000) 0 ++ " ms)   N new seed   space pause/run   0 reset   S save (SVG)")
  [ -- 左上：RR 間隔の列
    plotAxes g1 "beat number n" "RR interval [ms]" [0, 50 .. 300] [600, 700 .. 1100]
  , seg dimc 1 (gx g1, gY g1 (hMean s)) (gx g1 + gw g1, gY g1 (hMean s))
  , band g1 redc (hMean s - hSdnn s) (hMean s + hSdnn s)
  , drawCurve g1 rr cyanc 1.5 i2d
  , discAt ambc (gX g1 (i2d k)) (gY g1 (r k)) 8
  , noteR "red band = mean +- SDNN" (gx g1 + gw g1 - 8) (gy g1 + 18) redc 14
  -- 左中：となり合う差
  , plotAxes g2 "beat number n" "change RR[n+1] - RR[n] [ms]" [0, 50 .. 300] [-100, 0, 100]
  , band g2 grnc (negate (hRmssd s)) (hRmssd s)
  , drawCurve g2 (U.zipWith (-) (U.drop 1 rr) rr) grnc 1.2 i2d
  , noteR "green band = +- RMSSD" (gx g2 + gw g2 - 8) (gy g2 + 18) grnc 14
  -- 左下：最初の 7 秒の心電図（合成）と RR 間隔
  , plotAxes g3 "time [s]" "first 7 s: synthetic ECG (lead II) [mV] and RR intervals [ms]" [0 .. 7] [0, 1]
  , drawFn g3 (\t -> outAt (wEcg w) (min (U.length (wEcg w) - 1) (jsRound (t * fsE)))) grnc 1.5 640
  , Pictures [ rrMark a b v | (a, b, v) <- zip3 bt (drop 1 bt) (U.toList rr), b < 7 ]
  -- 右：ポアンカレ・プロット
  , plotAxes g4 "RR[n] [ms]" "Poincare plot: vertical = RR[n+1] [ms]" [600, 700 .. 1100] [600, 700 .. 1100]
  , seg linec 1 (gx g4, gy g4 + gh g4) (gx g4 + gw g4, gy g4)
  , Color (colA 150 cyanc) (Pictures [ Translate (gX g4 (r i)) (gY g4 (r (i + 1))) (disc 2.5) | i <- [0 .. U.length rr - 2] ])
  -- 広がりを表すだ円（半径 SD1 と SD2）。画面では 45° かたむく
  , Color (col ambc) (thickPath 2 [ tilt (f2 (hSd2 s) * cos a) (f2 (hSd1 s) * sin a) | i <- [0 .. 48 :: Int], let a = tau * i2f i / 48 ])
  , seg redc 2 (tilt 0 0) (tilt (f2 (hSd2 s)) 0)
  , seg grnc 2 (tilt 0 0) (tilt 0 (negate (f2 (hSd1 s))))
  , discAt ambc (gX g4 (r k)) (gY g4 (r (k + 1))) 9
  , note "green = SD1 (fast changes)" (gx g4 + 12) (gy g4 + 22) grnc 14
  , note "red = SD2 (slow too)" (gx g4 + 12) (gy g4 + 40) redc 14
  -- 右下：数値
  , note ("mean RR = " ++ fmtN (hMean s) 0 ++ " ms (" ++ fmtN (60000 / hMean s) 1 ++ " beats/min)") x0 606 ink 15
  , note ("SDNN = " ++ fmtN (hSdnn s) 1 ++ " ms") x0 636 redc 17
  , note ("RMSSD = " ++ fmtN (hRmssd s) 1 ++ " ms") (x0 + 220) 636 grnc 17
  , note ("SD1 = " ++ fmtN (hSd1 s) 1 ++ " ms") x0 664 grnc 15
  , note ("SD2 = " ++ fmtN (hSd2 s) 1 ++ " ms") (x0 + 220) 664 redc 15
  , note ("RMSSD / sqrt 2 = " ++ fmtN (hRmssd s / sqrt 2) 1 ++ " ms (almost SD1)") x0 690 dimc 14
  , note "Breathing changes RR from beat to beat, so it" x0 712 dimc 14
  , note "shows up strongly in RMSSD and SD1" x0 730 dimc 14
  , note ("yellow dot = current beat n = " ++ show k) x0 754 ambc 14 ]
  where
    s = wStat w
    rr = wRr w
    r = outAt rr
    k = max 0 (min (U.length rr - 2) (floorI (wCur w)))
    g1 = G 70 130 640 170 0 (i2d nBeat) 600 1100
    g2 = G 70 372 640 130 0 (i2d nBeat) (-150) 150
    g3 = G 70 580 640 110 0 7 (-0.5) 1.4
    g4 = G 800 130 400 400 600 1100 600 1100
    x0 = 800
    band g c a b = Color (colA 40 c) (rectTL (gx g) (gY g b) (gw g) (gY g a - gY g b))
    bt = beatTimes (map (/ 1000) (take 9 (U.toList rr))) 0.5
    rrMark a b v =
      let (xa, xb, y) = (gX g3 a + 3, gX g3 b - 3, gy g3 + 16)
      in Pictures [Color (col ambc) (Pictures [Line [(xa, y), (xb, y)], Line [(xa, y - 4), (xa, y + 4)], Line [(xb, y - 4), (xb, y + 4)]]), noteC (fmtN v 0) ((xa + xb) / 2) (y + 17) ambc 14]
    tilt a b = let { sc = gw g4 / 500; q = sqrt 0.5 } in (gX g4 (hMean s) + sc * q * (a + b), gY g4 (hMean s) + sc * q * (b - a))

event :: Env -> Event -> World -> IO World
event env ev w = case keyDown ev of
  Just KL -> pure $! rebuild w { wResp = max 0 (toFixedD (wResp w - 0.01) 2) }
  Just KR -> pure $! rebuild w { wResp = min 0.1 (toFixedD (wResp w + 0.01) 2) }
  Just (KC 'n') -> pure $! rebuild w { wSeed = wSeed w + 1 }
  Just (KC '0') -> pure $! rebuild w { wResp = 0.04, wSeed = 5 }
  Just (KC ' ') -> pure w { wPaused = not (wPaused w) }
  Just (KC 's') -> saveSvg "heart_rate_variability" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. ← で呼吸のゆらぎを 0 にしよう。SDNN と RMSSD のどちらが大きく減る？ ポアンカレ・プロットの形は？
-- 2. → でゆらぎを ±100 ms にしよう。点の集まりは、斜めの線に対してどちら向きに広がる？
-- 3. 紙で計算：RR = 800, 900, 800, 900 ms のとき、RMSSD と SDNN はいくつ？（自己テストに答えがある）
-- 4. ★ fResp を 0.25 から 0.1（ゆっくりした呼吸）にすると、RMSSD はどうなる？ 同じ大きさのゆらぎでも、なぜ変わる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("RR 間隔が全部同じ（850 ms）なら SDNN = RMSSD = SD1 = SD2 = 0", hSdnn c == 0 && hRmssd c == 0 && hSd1 c == 0 && hSd2 c == 0 && hMean c == 850)
  , ("800, 900, 800, 900 ms：RMSSD = 100 ms、SDNN = √(10000/3) = 57.735 ms（手計算）", near (hRmssd a) 100 1e-9 && near (hSdnn a) (sqrt (10000 / 3)) 1e-9)
  , ("SD1 = （となり合う差の標準偏差）/ √2 は正確に成り立つ（差 < 1e-9 ms）", near (hSd1 s) (sdOf (zipWith (-) (drop 1 rr) rr) / sqrt 2) 1e-9 && hSd1 s > 5)
  , ("SD1 ≈ RMSSD / √2（差の平均がほぼ 0 なので、2% 以内で一致）", abs (hSd1 s - hRmssd s / sqrt 2) < 0.02 * hSd1 s)
  , ("回しても広がりの合計は同じ：SD1² + SD2² = RR[n] の分散 + RR[n+1] の分散（相対誤差 < 1e-9）、ほぼ 2·SDNN²（3% 以内）", abs (sq (hSd1 s) + sq (hSd2 s) - va) < 1e-9 * va && abs (va - 2 * sq (hSdnn s)) < 0.03 * va)
  , ("呼吸のゆらぎを 0 → 40 → 80 ms と大きくすると、RMSSD も SDNN も大きくなる（RMSSD " ++ fmtN (hRmssd r0) 0 ++ " → " ++ fmtN (hRmssd s) 0 ++ " → " ++ fmtN (hRmssd r8) 0 ++ " ms）"
    , hRmssd r0 < hRmssd s && hRmssd s < hRmssd r8 && hSdnn r0 < hSdnn s && hSdnn s < hSdnn r8 && hRmssd r8 > 2 * hRmssd r0)
  , ("RR 間隔の模型は種つき：同じ種なら同じ列（ハッシュが一致）、ちがう種ならちがう。平均は 850 ms の 2% 以内", valHash rr == valHash (makeRrMs 0.04 5) && valHash rr /= valHash (makeRrMs 0.04 6) && length rr == nBeat && abs (hMean s - 850) < 17) ]
  where
    c = hrvStats (replicate 6 850)
    a = hrvStats [800, 900, 800, 900]
    rr = makeRrMs 0.04 5
    s = hrvStats rr
    sq v = v * v
    va = sq (sdOf (take (nBeat - 1) rr)) + sq (sdOf (drop 1 rr))
    r0 = hrvStats (makeRrMs 0 5)
    r8 = hrvStats (makeRrMs 0.08 5)

-- ==================================================
-- ここから下は「心臓と循環の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする。乱数は p5.js 版と同じ mulberry32 を同じ順に引く
-- ==================================================
-- ---- 色と小さな道具（心電図モニタの画面：濃い紺の地、赤 = 心臓・拍、水色 = 測った値、緑 = 波形）
type RGB = (Float, Float, Float)

bgc, ink, redc, cyanc, grnc, ambc, vioc, okc, badc, dimc, panelc, linec, faintc :: RGB
bgc = (9, 14, 26)                             -- 背景（濃い紺）
ink = (232, 236, 242)                         -- 文字（オフホワイト）
redc = (255, 98, 98)
cyanc = (120, 220, 240)
grnc = (112, 232, 152)
ambc = (255, 198, 92)
vioc = (186, 160, 255)
okc = grnc
badc = redc
dimc = (132, 148, 170)
panelc = (15, 23, 40)
linec = (44, 60, 88)
faintc = (26, 38, 60)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

type Sig = U.Vector Double                    -- 信号（数の列）

clampv :: Double -> Double -> Double -> Double   -- はさむ（NaN なら a に戻す）
clampv v a b = if isNaN v then a else if v < a then a else if v > b then b else v

sumOf :: [Double] -> Double                   -- 左から順に足す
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

jsRound :: Double -> Int                      -- 四捨五入（.5 は大きいほうへ。JavaScript の Math.round）
jsRound v = floorI (v + 0.5)

floorI, ceilI :: Double -> Int
floorI v = if isFin v then floor (clampv v (-1e15) 1e15) else 0
ceilI v = negate (floorI (negate v))

headOr, lastOr :: a -> [a] -> a               -- 先頭・最後（空なら d）
headOr d xs = case xs of { (x : _) -> x; [] -> d }
lastOr d xs = if null xs then d else last xs

at' :: [a] -> Int -> a -> a                   -- リストの i 番目（なければ d）
at' xs i d = if i < 0 then d else headOr d (drop i xs)

outAt :: Sig -> Int -> Double                 -- 信号の i 番目（なければ 0）
outAt v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

-- 小数点以下 d 桁に丸めた数（JavaScript の +v.toFixed(d)）。キーで足し引きする値がずれていかないように
toFixedD :: Double -> Int -> Double
toFixedD v d = fromRational (fromIntegral n / 10 ^ d) * (if v < 0 then -1 else 1)
  where n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer

-- 数を書く（小数点以下 d 桁。"-0.00" は "0.00" に。マイナスは − で書き、画面では ASCII の - になる）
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

-- 数をいちばん短い 10 進数で書く（0.8、40 など）
jsNum :: Double -> String
jsNum v
  | not (isFin v) = "?"
  | v == 0 = "0"
  | v < 0 = '-' : jsNum (negate v)
  | otherwise =
      let (ds0, e) = floatToDigits 10 v
          ds = concatMap show ds0
          k = length ds
      in if e >= k then ds ++ replicate (e - k) '0'
         else if e > 0 then take e ds ++ "." ++ drop e ds
         else "0." ++ replicate (negate e) '0' ++ ds

precN :: Int -> Double -> String              -- 有効数字 k 桁に丸めて書く（目盛りの数）
precN k v
  | not (isFin v) || v == 0 = "0"
  | otherwise = let e = floor (logBase 10 (abs v)) + 1 :: Int
                    q = 10 ^^ (k - e) :: Rational
                in jsNum (fromRational (fromIntegral (floor (toRational v * q + 1 / 2) :: Integer) / q))

msOf :: Float -> Double                       -- 1 フレームで進める時間 [ms]（50 ms まで）
msOf dt = min 50 (realToFrac dt * 1000)

-- ---- 種つきの乱数（mulberry32。同じ種なら毎回同じ列 → 同じ信号をくり返せる）
newtype Rng = Rng Word32 deriving (Eq, Show)

rngOf :: Int -> Rng                           -- 種から始める（0 なら 1）
rngOf s = let w = fromIntegral s :: Word32 in Rng (if w == 0 then 1 else w)

-- 乱数を順に引く計算。状態 = いまの乱数の列
newtype R a = R { runR :: Rng -> (a, Rng) }
instance Functor R where
  fmap f (R g) = R (\s -> case g s of (a, !s') -> (f a, s'))
instance Applicative R where
  pure a = R (\s -> (a, s))
  R f <*> R g = R (\s -> case f s of (h, !s1) -> case g s1 of (a, !s2) -> (h a, s2))
instance Monad R where
  R g >>= k = R (\s -> case g s of (a, !s1) -> runR (k a) s1)

withSeed :: Int -> R a -> a                   -- 種 s から始めて、結果だけをとる
withSeed s m = fst (runR m (rngOf s))

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\(Rng s) ->
  let a = s + 0x6d2b79f5
      t1 = (a `xor` (a `shiftR` 15)) * (a .|. 1)
      t2 = t1 `xor` (t1 + (t1 `xor` (t1 `shiftR` 7)) * (t1 .|. 61))
      !r = fromIntegral (t2 `xor` (t2 `shiftR` 14)) / 4294967296
  in (r, Rng a))

randn :: R Double                             -- 標準正規分布（ボックス–ミュラー法）
randn = do
  u0 <- rnd
  v <- rnd
  pure $! sqrt (-2 * log (1 - u0)) * cos (2 * pi * v)

-- 乱数を使う左たたみ込み（状態を 1 つずつ進めていく計算）
foldlR :: (b -> a -> R b) -> b -> [a] -> R b
foldlR f = go
  where go !acc [] = pure acc
        go !acc (x : xs) = f acc x >>= \a -> go a xs

-- ---- 心電図を合成する道具（心臓ベクトルの模型）
-- 心臓の電気を、正面から見た平面の 1 本の矢印 H(t) で表す。H は P・Q・R・S・T の「なめらかな山」の和。
-- 山 = 0.5·(1 + cos(π·(t − c)/h))（|t − c| < h のときだけ。c = 山の中心の時刻、h = 半分の幅）
-- 時刻 t は R 波の頂点を 0 とする秒。a = 大きさ [mV]、ax = 向き [度]（右向きが 0°、下向きが +90°）
data Wv = Wv { wName :: !Char, wC, wH, wA, wAx :: !Double } deriving (Eq, Show)

ecgWaves :: [Wv]
ecgWaves =
  [ Wv 'P' (-0.160) 0.045 0.15 50
  , Wv 'Q' (-0.030) 0.014 0.12 (-130)
  , Wv 'R' 0.000 0.022 1.10 60
  , Wv 'S' 0.030 0.016 0.25 (-110)
  , Wv 'T' 0.260 0.090 0.32 45 ]

hannBump :: Double -> Double -> Double -> Double
hannBump t c h = let d = (t - c) / h in if d <= -1 || d >= 1 then 0 else 0.5 * (1 + cos (pi * d))

-- 時刻 t の心臓ベクトル [mV]。turnDeg で全体を回す（電気軸を変える）
heartVec :: Double -> [Wv] -> Double -> (Double, Double)
heartVec t wv turnDeg = go 0 0 wv
  where
    go !hx !hy [] = (hx, hy)
    go !hx !hy (w : ws) =
      let b = hannBump t (wC w) (wH w)
          th = (wAx w + turnDeg) * pi / 180
      in if b == 0 then go hx hy ws else go (hx + wA w * b * cos th) (hy + wA w * b * sin th) ws

-- アイントホーフェンの三角形：右手 RA・左手 LA・左足 LL を正三角形の頂点に置く。
-- 電極の電位は「心臓ベクトル · 電極の方向」に比例。誘導は電位の差なので、I + III = II は作り方から必ず成り立つ
limbDir :: [(Double, Double)]                 -- RA, LA, LL の方向（y は下向きが正）
limbDir = [(-(sqrt 3) / 2, -0.5), (sqrt 3 / 2, -0.5), (0, 1)]

leadsOf :: (Double, Double) -> [Double]       -- → [I, II, III, aVR, aVL, aVF]（mV）
leadsOf (hx, hy) = case [ (1 / sqrt 3) * (hx * ux + hy * uy) | (ux, uy) <- limbDir ] of
  [ra, la, ll] -> [la - ra, ll - ra, ll - la, ra - (la + ll) / 2, la - (ra + ll) / 2, ll - (ra + la) / 2]
  _ -> []

-- 1 拍ぶん（t は R からの秒、li は誘導の番号）
ecgLead :: Int -> [Wv] -> Double -> Double -> Double
ecgLead li wv turnDeg t = case heartVec t wv turnDeg of
  (0, 0) -> 0
  h -> at' (leadsOf h) li 0

ecgBeat :: [Wv] -> Double -> Double           -- II 誘導の 1 拍
ecgBeat wv = ecgLead 1 wv 0

-- 拍のリスト [(R の時刻, 波の組)] → 長さ dur 秒の記録（II 誘導、mV、fs Hz）
ecgRecord :: [(Double, [Wv])] -> Double -> Double -> Sig
ecgRecord beatList fs dur = U.accum (+) (U.replicate n 0) (concatMap one beatList)
  where
    n = jsRound (dur * fs)
    one (t, wv) = [ (i, ecgBeat wv (i2d i / fs - t)) | i <- [max 0 (ceilI ((t - 0.45) * fs)) .. min (n - 1) (floorI ((t + 0.75) * fs))] ]

beatTimes :: [Double] -> Double -> [Double]   -- RR 間隔の列 → R の時刻の列
beatTimes rr t0 = take (length rr) (scanl (+) t0 rr)

-- ---- RR 間隔（拍と拍の間の時間）を作る模型：平均 + 呼吸のゆらぎ + 遅いゆらぎ + ゆっくりした変化 + 種つきの雑音
data RRp = RRp { rrMean, rrResp, rrFResp, rrLf, rrDrift, rrSd :: !Double }   -- 平均 [s]、呼吸のゆらぎ [s]、呼吸 [Hz]、約 0.1 Hz のゆらぎ [s]、ゆっくりした変化 [s]、雑音 [s]

makeRR :: Int -> RRp -> Int -> [Double]
makeRR n p seed = withSeed seed $ do
  u <- rnd
  let ph = 2 * pi * u
      step (acc, t) _ = do
        z <- randn
        let v0 = rrMean p + rrResp p * sin (2 * pi * rrFResp p * t) + rrLf p * sin (2 * pi * 0.1 * t + ph)
                 + rrDrift p * sin (2 * pi * t / 300) + rrSd p * z
            !v = clampv v0 0.3 2.5
            !t' = t + v
        pure (v : acc, t')
  (out, _) <- foldlR step ([], 0) [1 .. n]
  pure (reverse out)

sdOf :: [Double] -> Double                    -- 標準偏差（n − 1 で割る）
sdOf a = if length a < 2 then 0 else let m = meanOf a in sqrt (sumOf [ (v - m) * (v - m) | v <- a ] / i2d (length a - 1))

rmssdOf :: [Double] -> Double                 -- となり合う差の 2 乗平均の平方根
rmssdOf a = if length a < 2 then 0 else sqrt (sumOf [ (y - x) * (y - x) | (x, y) <- zip a (drop 1 a) ] / i2d (length a - 1))

-- ---- グラフの道具：G { 左上 x y, 幅 w, 高さ h, x の範囲 x0〜x1, y の範囲 y0〜y1 }
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX, gY :: G -> Double -> Float                -- 値 → 画面の位置（枠の中にはさむ）
gX g v = gx g + f2 (clampv ((v - gx0 g) / (gx1 g - gx0 g)) 0 1) * gw g
gY g v = gy g + gh g - f2 (clampv ((v - gy0 g) / (gy1 g - gy0 g)) 0 1) * gh g

-- 枠、目盛り（xt, yt の値）、軸の名前（単位つき）
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures
  [ Color (col panelc) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Color (col faintc) (Pictures ([ Line [(gX g v, gy g + 1), (gX g v, gy g + gh g - 1)] | v <- xt ] ++ [ Line [(gx g + 1, gY g v), (gx g + gw g - 1, gY g v)] | v <- yt ]))
  , Color (col linec) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , Pictures [ sayC (precN 4 v) (gX g v) (gy g + gh g + 17) 14 (col dimc) | v <- xt ]
  , Pictures [ sayR (precN 4 v) (gx g - 5) (gY g v + 5) 14 (col dimc) | v <- yt ]
  , sayR xl (gx g + gw g) (gy g + gh g + 34) 14 (col dimc)
  , say yl (gx g) (gy g - 7) 14 (col dimc) ]

-- 折れ線（太さ w）。点が多いときは、細い線を少しずらして重ねて太く見せる（速い）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _)
    | w <= 1 -> Line pts
    | null (drop 60 pts) -> thickPath w pts
    | otherwise -> let d = min 1 (w * 0.32) in Pictures [ Translate dx dy (Line pts) | (dx, dy) <- [(-d, 0), (d, 0), (0, -d), (0, d)] ]
  _ -> Blank

-- 信号 arr の i 番目を x = xOf i に描く。枠の外の x は描かない
drawCurve :: G -> Sig -> RGB -> Float -> (Int -> Double) -> Picture
drawCurve g arr c sw xOf = Color (col c) (polyline sw
  [ (gX g x, gY g v) | i <- [0 .. U.length arr - 1], let { v = U.unsafeIndex arr i; x = xOf i }, isFin v, x >= gx0 g, x <= gx1 g ])

drawFn :: G -> (Double -> Double) -> RGB -> Float -> Int -> Picture   -- 関数 fn(x) を n 点で描く
drawFn g fn c sw n = Color (col c) (polyline sw
  [ (gX g x, gY g y) | i <- [0 .. n], let { x = gx0 g + (gx1 g - gx0 g) * i2d i / i2d n; y = fn x }, isFin y ])

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

data K = KL | KR | KU | KD | KC Char | KOther deriving Eq  -- ← → ↑ ↓、文字（小文字にそろえる。スペースは KC ' '）、その他のキー

keyDown :: Event -> Maybe K                   -- キーが押されたイベントなら、そのキー
keyDown ev = case ev of
  EventKey (Char c) Down _ _ -> Just (KC (toLower c))
  EventKey (SpecialKey k) Down _ _ -> Just (case k of
    KeyLeft -> KL
    KeyRight -> KR
    KeyUp -> KU
    KeyDown -> KD
    KeySpace -> KC ' '
    _ -> KOther)
  _ -> Nothing

asciiText :: String -> String                 -- 画面の文字は ASCII だけ
asciiText = concatMap f
  where f c = case c of { '−' -> "-"; '∞' -> "inf"; _ -> [c] }

-- 左下が (x, y) の文字（y は文字の下の線 = BASELINE）と、中央揃え・右揃え
say, sayC, sayR :: String -> Float -> Float -> Float -> Color -> Picture
say s x y size c = if null s then Blank else Translate x y (Scale 1 (-1) (label 0 0 size c (asciiText s)))
sayC s x y size c = say s (x - textW s size / 2) y size c
sayR s x y size c = say s (x - textW s size) y size c

textW :: String -> Float -> Float             -- 文字の幅（だいたい）
textW s size = i2f (length (asciiText s)) * size * 0.72

-- 左揃え・中央揃え・右揃えの文字（色、大きさ。14 より小さくしない）
note, noteC, noteR :: String -> Float -> Float -> RGB -> Float -> Picture
note s x y c sz = say s x y (max 14 sz) (col c)
noteC s x y c sz = sayC s x y (max 14 sz) (col c)
noteR s x y c sz = sayR s x y (max 14 sz) (col c)

wrapText :: Float -> Float -> String -> [String]                     -- 幅 w に収まるように単語の切れ目で折り返す
wrapText w size s = go [] (words' s)
  where
    words' str = case break (== ' ') str of
      (a, []) -> [a]
      (a, rest) -> let (sp, r) = span (== ' ') rest in (a ++ sp) : words' r
    go cur [] = [cur | not (null cur)]
    go cur (t : ts) = if null cur || textW (cur ++ t) size <= w then go (cur ++ t) ts else cur : go t ts

discAt :: RGB -> Float -> Float -> Float -> Picture       -- 中心 (x, y)、直径 d の円
discAt c x y d = Color (col c) (Translate x y (disc (max 0 d / 2)))

rectTL :: Float -> Float -> Float -> Float -> Picture     -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture       -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = let p = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)] in if wt <= 1 then Line p else thickPath wt p

seg :: RGB -> Float -> (Float, Float) -> (Float, Float) -> Picture    -- 太さ wt の線分（1 以下は細い線）
seg c wt a b = Color (col c) (if wt <= 1 then Line [a, b] else thickLine wt a b)

-- 画面のまとめ：背景、左上の見出しと操作の説明、中身、左下の 1 行、右下の自己テスト
screen :: Env -> [(String, Bool)] -> String -> String -> [Picture] -> Picture
screen env tests title keys body = view env
  ( [ Color (col bgc) (rectTL 0 0 (envW env) (envH env))
    , say title 30 38 22 (col ink)
    , Pictures [ note ln 30 (62 + 19 * i2f i) dimc 14 | (i, ln) <- zip [0 ..] (wrapText (envW env - 60) 14 keys) ] ]
  ++ body
  ++ [ note "Simplified model for learning, not medical: not for diagnosis or health decisions" 30 (envH env - 14) dimc 14
     , drawSelfTest env tests ] )

-- ---- 自己テストの道具
near :: Double -> Double -> Double -> Bool
near a b tol = isFin a && abs (a - b) <= tol

-- 数の列を 1e-6 に丸めて作る整数のハッシュ（同じ種 → 同じ値、を確かめる）
valHash :: [Double] -> Word32
valHash = foldl' one 0x811c9dc5
  where one h v = let q = fromIntegral (jsRound (v * 1e6)) :: Word32
                  in foldl' (\a k -> (a `xor` ((q `shiftR` (8 * k)) .&. 255)) * 16777619) h [0 .. 3]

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

drawSelfTest :: Env -> [(String, Bool)] -> Picture        -- 右下に小さく
drawSelfTest env rs = sayR (selfTestLine rs) (envW env - 30) (envH env - 14) 14 (col (if all snd rs then okc else badc))
