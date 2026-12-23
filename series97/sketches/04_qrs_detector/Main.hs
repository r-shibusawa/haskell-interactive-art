-- ============================================
-- 04 QRS を見つける ─ 心電図から R 波（拍）を自動で見つける。パン–トンプキンス法の考え方を、5 つの段に分けて上から順に見せる。
-- ① 帯域通過（5〜15 Hz：QRS の力が多い帯だけ残す）→ ② 微分（急な変化を強める）→ ③ 2 乗（全部を正に）
-- → ④ 移動積分（150 ms の平均で 1 拍を 1 つの山に）→ ⑤ 自動で変わるしきい値（信号の山と雑音の山の見積もりから決める）。
-- 心電図は合成した模型（60 拍、標本化 200 Hz）。雑音 = 白色雑音 + 基線のゆれ 0.3 Hz + 電源 50 Hz + 筋電のようなかたまり（種つき）
-- フィルタとピーク検出の基本はシリーズ 96、フィルタのしくみはシリーズ 5。ここでは 5 段をつないだ全体を見る
-- 操作：↑ ↓ 雑音の大きさ　N 雑音の種を変える　スペース 止める／動かす　S 画面を保存（SVG）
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

fs4 :: Double
fs4 = 200                                     -- ★ 標本化周波数 [Hz]

nBeat :: Int
nBeat = 60                                    -- ★ 記録の拍の数

rrModel :: RRp
rrModel = RRp { rrMean = 0.85, rrResp = 0.04, rrFResp = 0.25, rrLf = 0.02, rrDrift = 0, rrSd = 0.012 }   -- ★ RR 間隔の模型（平均 0.85 s ≒ 71 拍/分）

spanS, tol :: Double
spanS = 6                                     -- 画面に出す時間の長さ [s]
tol = 0.030                                   -- 正解の R から 30 ms 以内なら「当たり」

data World = World
  { wNoise  :: !Double
  , wSeed   :: !Int
  , wPaused :: !Bool
  , wNow    :: !Double
  , wRec    :: !Sig                           -- 記録（心電図 + 雑音）
  , wTrue   :: ![Double]                      -- 正解の R の時刻
  , wDet    :: !Detect
  , wScore  :: !Score
  , wTest   :: [(String, Bool)] }

world0 :: World
world0 = rebuild (World 1 104 False spanS U.empty [] (qrsDetect U.empty fs4) (Score 0 0 0 0 0 0) selfTest)

main :: IO ()
main = runSketch (sketch "97-04 QRS detector" world0)
  { skBack  = col bgc
  , skStart = \_ -> printSelfTest selfTest >> (pure $! world0)
  , skStep  = \_ dt w -> pure (if wPaused w then w else w { wNow = wNow w + msOf dt / 1000 })
  , skDraw  = draw
  , skEvent = event }

makeRecord :: Double -> Int -> (Sig, [Double])     -- 合成した心電図（II 誘導）+ 雑音、正解の R の時刻
makeRecord level seed = (U.zipWith (+) x (ecgNoise (U.length x) fs4 level seed), bt)
  where bt = beatTimes (makeRR nBeat rrModel 4) 0.8
        x = ecgRecord [ (t, ecgWaves) | t <- bt ] fs4 (lastOr 0 bt + 1.2)

rebuild :: World -> World
rebuild w = let (x, bt) = makeRecord (wNoise w) (wSeed w)
                d = qrsDetect x fs4
            in w { wRec = x, wTrue = bt, wDet = d, wScore = qrsScore (dIdx d) bt fs4 tol }

draw :: Env -> World -> Picture
draw env w = screen env (wTest w) "QRS detector: five stages that pick the beats out of an ECG"
  ("up/down noise level (now " ++ fmtN (wNoise w) 1 ++ ")   N new noise seed   space pause/run   S save (SVG)")
  ( zipWith row [0 ..]
      [ ("input: synthetic ECG + noise [mV]   (red = detected R, white ticks = true beats)", wRec w, grnc)
      , ("1 band-pass " ++ fmtN qrsLo 0 ++ "-" ++ fmtN qrsHi 0 ++ " Hz [mV]", sBp st, cyanc)
      , ("2 derivative [mV/s]", sDer st, cyanc)
      , ("3 squared [(mV/s)^2]", sSq st, vioc)
      , ("4 moving average 150 ms (green), 5 threshold (yellow)   (red = peak above threshold)", sMwi st, grnc) ]
  ++ [ panelBox x0 124 280 380
     , note ("result (" ++ fmtN dur 0 ++ " s record)") (x0 + 16) 152 ink 15
     , Pictures (zipWith result [0 ..] rows)
     , notes x0 534 20 dimc ["sensitivity =", " hits / true beats", "pos. predictive value =", " hits / found"]
     , notes x0 624 20 ambc ["threshold = noise peak", " + 0.25 (signal - noise peak)"]
     , notes x0 670 20 dimc ["each peak moves one estimate", "by 1/8. No search for 200 ms", "after a hit (shorter than the", "heart's refractory period)"] ] )
  where
    d = wDet w
    st = dSt d
    sc = wScore w
    dur = i2d (U.length (wRec w)) / fs4
    x0 = 985
    rrs = [ i2d (b - a) / fs4 | (a, b) <- zip (dIdx d) (drop 1 (dIdx d)) ]
    rows = [ ("sampling", fmtN fs4 0 ++ " Hz"), ("true beats", show (length (wTrue w))), ("found", show (length (dIdx d)))
           , ("hits (30 ms)", show (scTp sc)), ("missed", show (scFn sc)), ("false", show (scFp sc))
           , ("sensitivity", fmtN (100 * scSe sc) 1 ++ " %"), ("pos. pred.", fmtN (100 * scPp sc) 1 ++ " %"), ("max error", fmtN (1000 * scMaxErr sc) 1 ++ " ms")
           , ("mean RR", fmtN (1000 * meanOf rrs) 0 ++ " ms"), ("heart rate", (if null rrs then "-" else fmtN (60 / meanOf rrs) 1) ++ " /min") ]
    result :: Int -> (String, String) -> Picture
    result i (a, b) = let y = 184 + 28 * i2f i in Pictures [note a (x0 + 16) y dimc 14, noteR b (x0 + 266) y (if i == 6 || i == 7 then cyanc else ink) 14]
    row :: Int -> (String, Sig, RGB) -> Picture
    row k (name, arr, c) =
      let sym = k < 3
          top = 1.1 * U.foldl' (\m v -> max m (abs v)) 1e-9 arr
          g = G 70 (124 + i2f k * 126) 900 84 0 spanS (if sym then negate top else 0) top
      in Pictures
           [ plotAxes g (if k == 4 then "time [s] (right end = now)" else "") name [0 .. 6] [ 0 | sym ]
           , noteR (fmtN top (if top < 10 then 2 else 0)) (gx g - 5) (gy g + 11) dimc 14
           , drawStrip g arr fs4 (wNow w) c 1.6
           , if k == 4 then drawStrip g (dThr d) fs4 (wNow w) ambc 1.4 else Blank
           , if k == 0 then Pictures [marks g (map secs (dIdx d)) redc 0 (gh g), marks g (wTrue w) ink (gh g - 9) (gh g)] else Blank
           , if k == 4 then marks g (map secs (dMarks d)) redc 0 (gh g) else Blank ]
    secs i = i2d i / fs4
    -- 時刻の列を、流れる波形の上に縦の線で（記録はくり返す）
    marks g times c ya yb = Pictures
      [ seg c 1.5 (x, gy g + ya) (x, gy g + yb) | t <- times, let rel = wrapD dur (t - (wNow w - spanS)), rel <= spanS, let x = gx g + f2 (rel / spanS) * gw g ]

wrapD :: Double -> Double -> Double           -- 0 以上 m 未満に折り返す
wrapD m x = x - m * i2d (floorI (x / m))

event :: Env -> Event -> World -> IO World
event env ev w = case keyDown ev of
  Just KU -> pure $! rebuild w { wNoise = min 5 (wNoise w + 0.5) }
  Just KD -> pure $! rebuild w { wNoise = max 0 (wNoise w - 0.5) }
  Just (KC 'n') -> pure $! rebuild w { wSeed = wSeed w + 1 }
  Just (KC ' ') -> pure w { wPaused = not (wPaused w) }
  Just (KC 's') -> saveSvg "qrs_detector" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. ↑ で雑音を大きくしていこう。先に増えるのは missed（見のがし）と false（まちがい）のどちら？ それは 5 段のどこで起きている？
-- 2. 入力では基線が大きくゆれているのに、① のあとでは消えている。なぜ？（0.3 Hz と 5 Hz の関係）
-- 3. ★ qrsWin（道具の中）を 0.150 から 0.050 にすると、④ の山はどうなる？ 1 拍で山が 2 つになることはある？
-- 4. ★ qrsLo と qrsHi を 0.5 と 40 にすると、雑音に強くなる？ 弱くなる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("雑音なしの 60 拍：見つけた数 = 60、全部が正解から 30 ms 以内（最大 " ++ fmtN (1000 * scMaxErr s) 1 ++ " ms）", length bt == 60 && length idx == 60 && scTp s == 60 && scMaxErr s <= tol)
  , ("見つけた R から求めた平均の RR 間隔 = 作った RR 間隔の平均（差 < 2 ms）", near rrD rrT 0.002 && rrT > 0.6)
  , ("ふつうの雑音（大きさ 1、種 3 つ）でも、感度と陽性的中率が 95% 以上（いちばん悪い値 " ++ fmtN (100 * worst) 1 ++ "%）", worst >= 0.95)
  , ("帯域通過：10 Hz は 0.8 倍以上で通し、基線のゆれ 0.3 Hz は 0.02 倍未満、電源 50 Hz は 0.1 倍未満", gain 10 > 0.8 && gain 10 < 1.01 && gain 0.3 < 0.02 && gain 50 < 0.1)
  , ("5 点の微分：傾き 3 mV/s の直線で 3 を返し、一定の値では 0", near (der [ 0.5 + 3 * k / fs4 | k <- [0 .. 4] ]) 3 1e-9 && near (der [2, 2, 2, 2, 2]) 0 1e-12)
  , ("2 乗と移動積分のあとは負にならない。平らな入力（全部 0）では 1 つも見つけない", U.minimum mwi >= 0 && U.maximum mwi > 0 && null (dIdx (qrsDetect (U.replicate 2000 0) fs4)))
  , ("雑音は種つき：同じ種なら同じ列（丸めた値のハッシュが一致）、ちがう種ならちがう", hashOf 7 == hashOf 7 && hashOf 7 /= hashOf 8) ]
  where
    (x, bt) = makeRecord 0 1
    d = qrsDetect x fs4
    idx = dIdx d
    s = qrsScore idx bt fs4 tol
    mwi = sMwi (dSt d)
    rrT = (lastOr 0 bt - headOr 0 bt) / 59
    rrD = i2d (lastOr 0 idx - headOr 0 idx) / fs4 / i2d (max 1 (length idx - 1))
    worst = minL [ f q | sd <- [104, 105, 106], let { (y, b) = makeRecord 1 sd; q = qrsScore (dIdx (qrsDetect y fs4)) b fs4 tol }, f <- [scSe, scPp] ]
    gain f = biquadGain (biquadCoef HighPass qrsLo fs4) f fs4 * biquadGain (biquadCoef LowPass qrsHi fs4) f fs4
    der a = let v = at' a in (2 * v 4 0 + v 3 0 - v 1 0 - 2 * v 0 0) * fs4 / 10
    hashOf sd = valHash (U.toList (ecgNoise 2000 fs4 1 sd))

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

maxL, minL :: [Double] -> Double              -- 最大・最小（空なら −∞・+∞）
maxL = foldl' max (-1 / 0)
minL = foldl' min (1 / 0)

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

-- ---- 信号処理の道具：2 次の IIR フィルタ（RBJ の式）、移動平均、FFT（基数 2）
data Biquad = Biquad { bq0, bq1, bq2, aq1, aq2 :: !Double }

data FKind = LowPass | HighPass deriving Eq

biquadCoef :: FKind -> Double -> Double -> Biquad     -- 遮断周波数 f0、標本化周波数 fs、Q = 1/√2
biquadCoef kind f0 fs =
  let w0 = 2 * pi * f0 / fs
      cs = cos w0
      al = sin w0 / (2 * sqrt 0.5)
      (b0, b1, b2) = case kind of
        LowPass -> ((1 - cs) / 2, 1 - cs, (1 - cs) / 2)
        HighPass -> ((1 + cs) / 2, negate (1 + cs), (1 + cs) / 2)
      a0 = 1 + al
  in Biquad (b0 / a0) (b1 / a0) (b2 / a0) (-2 * cs / a0) ((1 - al) / a0)

-- y[n] = b0·x[n] + b1·x[n−1] + b2·x[n−2] − a1·y[n−1] − a2·y[n−2]
biquadRun :: Biquad -> Sig -> Sig
biquadRun (Biquad b0 b1 b2 a1 a2) xs = U.map (\(_, _, y, _) -> y) (U.postscanl' step (0, 0, 0, 0) xs)
  where step (x1, x2, y1, y2) x = let !v = b0 * x + b1 * x1 + b2 * x2 - a1 * y1 - a2 * y2 in (x, x1, v, y1)

biquadGain :: Biquad -> Double -> Double -> Double    -- 周波数 f での |H|
biquadGain c f fs =
  let w = 2 * pi * f / fs
      nr = bq0 c + bq1 c * cos w + bq2 c * cos (2 * w)
      ni = negate (bq1 c * sin w + bq2 c * sin (2 * w))
      dr = 1 + aq1 c * cos w + aq2 c * cos (2 * w)
      di = negate (aq1 c * sin w + aq2 c * sin (2 * w))
  in sqrt ((nr * nr + ni * ni) / (dr * dr + di * di))

movAvg :: Sig -> Int -> Sig                   -- 後ろ m 点の平均（最初は 0 が入っているとして）
movAvg x m = U.map (/ i2d m) (U.postscanl' step 0 (U.indexed x))
  where step s (i, v) = let !s1 = s + v in if i >= m then s1 - outAt x (i - m) else s1

-- ---- QRS を見つける道具（パン–トンプキンス法の考え方：帯域通過 → 微分 → 2 乗 → 移動積分 → 自動で変わるしきい値）
qrsLo, qrsHi, qrsWin, qrsRefr :: Double
qrsLo = 5                                     -- ★ 帯域通過の下の遮断周波数 [Hz]（QRS の力が多い帯）
qrsHi = 15                                    -- ★ 上の遮断周波数 [Hz]
qrsWin = 0.150                                -- ★ 移動積分の窓 [s]
qrsRefr = 0.200                               -- ★ 1 回見つけたあと次を探さない時間 [s]

data Stages = Stages { sBp, sDer, sSq, sMwi :: !Sig }

qrsStages :: Sig -> Double -> Stages          -- 記録 x（mV）→ 4 つの段の波形
qrsStages x fs = Stages bp der sq mwi
  where
    bp = biquadRun (biquadCoef LowPass qrsHi fs) (biquadRun (biquadCoef HighPass qrsLo fs) x)   -- ① 帯域通過（高域通過 5 Hz のあと低域通過 15 Hz）
    b = U.unsafeIndex bp
    der = U.generate (U.length x) (\i -> if i < 4 then 0 else (2 * b i + b (i - 1) - b (i - 3) - 2 * b (i - 4)) * fs / 10)   -- ② 5 点の微分 [mV/s]（直線の傾きを正しく返す。2 サンプル遅れる）
    sq = U.map (\v -> v * v) der              -- ③ 2 乗（全部が正になり、急な変化が目立つ）
    mwi = movAvg sq (jsRound (qrsWin * fs))   -- ④ 移動積分（150 ms の平均）

data Detect = Detect { dSt :: !Stages, dThr :: !Sig, dMarks, dIdx :: ![Int] }   -- 段の波形、しきい値の列、見つけた山の位置、R 波の位置（サンプル番号）

qrsDetect :: Sig -> Double -> Detect
qrsDetect x fs = Detect st thr (map fst found) (map snd found)
  where
    st = qrsStages x fs
    m = outAt (sMwi st)
    n = U.length x
    n2 = min n (jsRound (2 * fs))
    mx = foldl' max 0 (map m [0 .. n2 - 1])
    mn = sumOf [ m i / i2d n2 | i <- [0 .. n2 - 1] ]
    refr = jsRound (qrsRefr * fs)
    back = jsRound (0.24 * fs)
    half = jsRound (0.05 * fs)
    (ths, found) = go 1 (0.5 * mx) (0.5 * mn) (negate refr) [] []
    thr = let t = U.fromList (reverse ths) in if U.null t then U.replicate n 0 else U.concat [U.singleton (U.head t), t, U.singleton (U.last t)]
    -- spk・npk = 信号の山と雑音の山の見積もり、lst = 前に見つけた位置
    go :: Int -> Double -> Double -> Int -> [Double] -> [(Int, Int)] -> ([Double], [(Int, Int)])
    go i !spk !npk !lst ts fs'
      | i >= n - 1 = (ts, reverse fs')
      | not (m i > m (i - 1) && m i >= m (i + 1)) = go (i + 1) spk npk lst (th : ts) fs'      -- 移動積分の山（前より大きく、次より小さくない）だけを調べる
      | m i > th && i - lst >= refr = go (i + 1) (0.125 * m i + 0.875 * spk) npk i (th : ts) ((i, rPeak i) : fs')   -- しきい値より高い → QRS
      | m i <= th = go (i + 1) spk (0.125 * m i + 0.875 * npk) lst (th : ts) fs'              -- 低い → 雑音
      | otherwise = go (i + 1) spk npk lst (th : ts) fs'
      where !th = npk + 0.25 * (spk - npk)
    -- 帯域通過の波形で、手前 240 ms のいちばん大きいところ → もとの波形で、その少し手前（フィルタの遅れのぶん）の頂点
    rPeak i = let b = argMaxOn (abs . outAt (sBp st)) (max 0 (i - back)) i
              in argMaxOn (outAt x) (max 0 (b - half)) (min (n - 1) (b + 1))

argMaxOn :: (Int -> Double) -> Int -> Int -> Int      -- a〜b の番号で f がいちばん大きいところ（同点なら小さい番号）
argMaxOn f a b = foldl' (\k i -> if f i > f k then i else k) a [a .. b]

data Score = Score { scTp, scFn, scFp :: !Int, scMaxErr, scSe, scPp :: !Double }   -- 当たり、見のがし、まちがい、ずれの最大 [s]、感度、陽性的中率

qrsScore :: [Int] -> [Double] -> Double -> Double -> Score
qrsScore rIdx trueT fs tolS =
  let one (free, tp, me) t =
        let (bi, bd) = foldl' (\(b, d0) k -> let d = abs (i2d k / fs - t) in if d <= d0 then (k, d) else (b, d0)) (-1, tolS) free
        in if bi >= 0 then (filter (/= bi) free, tp + 1, max me bd) else (free, tp, me)
      (_, hits, maxErr) = foldl' one (rIdx, 0 :: Int, 0) trueT
      nT = length trueT
      nR = length rIdx
  in Score hits (nT - hits) (nR - hits) maxErr (i2d hits / i2d (max 1 nT)) (i2d hits / i2d (max 1 nR))

-- 雑音 [mV]：白色雑音 + 基線のゆれ 0.3 Hz + 電源の 50 Hz + 筋電のようなかたまり。level = 1 がふつう
ecgNoise :: Int -> Double -> Double -> Int -> Sig
ecgNoise n fs level seed = withSeed seed $ do
  p1 <- fmap (2 * pi *) rnd
  p2 <- fmap (2 * pi *) rnd
  let every = jsRound (0.5 * fs)
      step (acc, burst0) i = do
        let t = i2d i / fs
        burst <- if i `mod` every == 0 then fmap (\u -> if u < 0.25 then 1 else 0) rnd else pure burst0   -- 0.5 秒ごとに、4 回に 1 回くらい筋電のかたまり
        z1 <- randn
        z2 <- randn
        let !v = level * (0.03 * z1 + 0.25 * sin (2 * pi * 0.3 * t + p1) + 0.05 * sin (2 * pi * 50 * t + p2) + burst * 0.08 * z2)
        pure (v : acc, burst)
  (out, _) <- foldlR step ([], 0 :: Double) [0 .. n - 1]
  pure (U.fromList (reverse out))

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

-- 流れる波形：記録 arr（fs Hz、くり返し）の、時刻 tNow までの (gx1 − gx0) 秒を描く
drawStrip :: G -> Sig -> Double -> Double -> RGB -> Float -> Picture
drawStrip g arr fs tNow c sw
  | n == 0 = Blank
  | otherwise = Color (col c) (polyline sw [ (gx g + f2 (i2d (i - i0) / (spanS * fs)) * gw g, gY g (U.unsafeIndex arr (i `mod` n))) | i <- [i0, i0 + stepN .. i1] ])
  where
    n = U.length arr
    spanS = gx1 g - gx0 g
    stepN = max 1 (floorI (spanS * fs / realToFrac (gw g * 1.5)))
    i1 = floorI (tNow * fs)
    i0 = i1 - floorI (spanS * fs)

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

notes :: Float -> Float -> Float -> RGB -> [String] -> Picture        -- 何行かの文字（行の間隔 lead）
notes x y lead c ls = Pictures [ note s x (y + lead * i2f i) c 14 | (i, s) <- zip [0 ..] ls ]

wrapText :: Float -> Float -> String -> [String]                     -- 幅 w に収まるように単語の切れ目で折り返す
wrapText w size s = go [] (words' s)
  where
    words' str = case break (== ' ') str of
      (a, []) -> [a]
      (a, rest) -> let (sp, r) = span (== ' ') rest in (a ++ sp) : words' r
    go cur [] = [cur | not (null cur)]
    go cur (t : ts) = if null cur || textW (cur ++ t) size <= w then go (cur ++ t) ts else cur : go t ts

rectTL :: Float -> Float -> Float -> Float -> Picture     -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture       -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = let p = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)] in if wt <= 1 then Line p else thickPath wt p

seg :: RGB -> Float -> (Float, Float) -> (Float, Float) -> Picture    -- 太さ wt の線分（1 以下は細い線）
seg c wt a b = Color (col c) (if wt <= 1 then Line [a, b] else thickLine wt a b)

panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Pictures [Color (col panelc) (rectTL x y w h), Color (col linec) (frameTL 1 x y w h)]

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
