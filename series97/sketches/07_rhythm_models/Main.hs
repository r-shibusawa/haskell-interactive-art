-- ============================================
-- 07 リズムの模型 ─ 拍の間隔の「くずれ方」を 4 つの模型で作り、心電図・RR 間隔の列・RR 間隔のヒストグラムで見くらべる。
-- 1 規則正しい拍　2 早く出る拍（期外収縮の模型：短い間隔のあとに長い間隔。2 つを足すと、ふつうの 2 拍ぶん）
-- 3 ばらばらの間隔（心房細動の模型：前の間隔と関係なく決まり、P 波がなく、基線が細かくゆれる）
-- 4 ときどき抜ける拍（P 波は出るのに QRS が出ない。間隔がちょうど 2 倍になる）
-- どれも規則を単純にした模型で、ここで合成した波形。本物の記録ではなく、診断には使えない
-- 操作：1〜4 模型をえらぶ　N 種を変える　スペース 止める／動かす　S 画面を保存（SVG）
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

baseRr, early, probEv, fsE, spanS :: Double
baseRr = 0.85                                 -- ★ もとの RR 間隔 [s]
early = 0.6                                   -- ★ 早く出る拍：もとの何倍の間隔で出るか（次の間隔は 2 − early 倍）
probEv = 0.15                                 -- ★ 早く出る拍・抜ける拍が起きる確率（1 拍ごと）
fsE = 250                                     -- 心電図の標本化周波数 [Hz]
spanS = 8                                     -- 画面に出す時間 [s]

irrMed, irrSpread, irrLo, irrHi :: Double     -- ★ ばらばらの間隔：中央の値 [s]、広がり、下と上の限界 [s]
irrMed = 0.72
irrSpread = 0.26
irrLo = 0.35
irrHi = 1.6

nShow :: Int
nShow = 200

names :: [String]
names = ["regular beats", "early beats (model of extrasystoles)", "irregular intervals (model of atrial fibrillation)", "dropped beats (model)"]

wvEarly, wvNoP, wvPOnly :: [Wv]               -- 拍の形（道具の ecgWaves を写して一部を変える）
wvEarly = wavesWith [('P', off), ('Q', off), ('R', \v -> v { wH = 0.05, wA = 1.3, wAx = 75 }), ('S', \v -> v { wC = 0.07, wH = 0.05, wA = 0.6 }), ('T', \v -> v { wC = 0.30, wA = 0.4, wAx = -120 })]   -- ★ 早く出る拍：P がなく、幅の広い QRS、逆向きの T
wvNoP = wavesWith [('P', off)]                -- P 波なし
wvPOnly = wavesWith [ (c, off) | c <- "QRST" ]    -- P 波だけ（QRS が抜けた拍）

off :: Wv -> Wv
off v = v { wA = 0 }

data World = World
  { wKind   :: !Int
  , wSeed   :: !Int
  , wPaused :: !Bool
  , wNow    :: !Double
  , wRh     :: !Rhythm
  , wEcg    :: !Sig
  , wTest   :: [(String, Bool)] }

world0 :: World
world0 = rebuild (World 1 7 False spanS (Rhythm [] []) U.empty selfTest)

main :: IO ()
main = runSketch (sketch "97-07 Rhythm models" world0)
  { skBack  = col bgc
  , skStart = \_ -> printSelfTest selfTest >> (pure $! world0)
  , skStep  = \_ dt w -> pure (if wPaused w then w else w { wNow = wNow w + msOf dt / 1000 })
  , skDraw  = draw
  , skEvent = event }

-- (RR 間隔 [s], 間隔の種類：0 ふつう、1 短い、2 長い・抜けた) の列と、心電図に描く拍 (時刻, 波の組)
data Rhythm = Rhythm { rhRr :: ![(Double, Int)], rhEv :: ![(Double, [Wv])] }

makeRhythm :: Int -> Int -> Int -> Rhythm     -- 模型 kind（1〜4）で n 個の RR 間隔を作る
makeRhythm kind n seed = withSeed seed (go 0 1.0 [] [(1.0, normal)])
  where
    normal = if kind == 3 then wvNoP else ecgWaves
    go :: Int -> Double -> [(Double, Int)] -> [(Double, [Wv])] -> R Rhythm
    go !k !t rr ev
      | k >= n = pure (Rhythm (reverse rr) (reverse ev))
      | kind == 1 = do { z <- randn; one (baseRr + 0.012 * z) }
      | kind == 2 = do
          u <- rnd
          if u < probEv && k + 2 <= n
            then let { a = early * baseRr; b = (2 - early) * baseRr }      -- 早く出て、そのあと長く休む
                 in go (k + 2) (t + a + b) ((b, 2) : (a, 1) : rr) ((t + a + b, normal) : (t + a, wvEarly) : ev)
            else one baseRr
      | kind == 3 = do { z <- randn; one (clampv (irrMed * exp (irrSpread * z)) irrLo irrHi) }
      | otherwise = do
          u <- rnd
          if u < probEv then let b = 2 * baseRr in go (k + 1) (t + b) ((b, 2) : rr) ((t + b, normal) : (t + baseRr, wvPOnly) : ev)   -- P だけ出て QRS が抜ける
            else one baseRr
      where one v = go (k + 1) (t + v) ((v, 0) : rr) ((t + v, normal) : ev)

ripple :: Int -> Double -> Int -> Sig         -- 心房細動の模型の、基線の細かいゆれ [mV]（4〜8 Hz の波 3 つ、種つき）
ripple n fs seed = U.generate n (\i -> sumOf [ 0.02 * sin (2 * pi * f * i2d i / fs + p) | (f, p) <- fp ])
  where fp = withSeed seed (mapM (const (do { f <- rnd; p <- rnd; pure (4 + 4 * f, 2 * pi * p) })) [1 .. 3 :: Int])

data Stat = Stat { stMean, stSd, stCv, stR1, stLo, stHi :: !Double }

rrStats :: [Double] -> Stat                   -- 平均・標準偏差 [s]、変動係数 CV = 標準偏差 ÷ 平均、となりとの相関、最小、最大
rrStats rr = Stat m sd (sd / m) (if b > 0 then a / b else 0) (minL rr) (maxL rr)
  where m = meanOf rr
        sd = sdOf rr
        a = sumOf (zipWith (\x y -> (x - m) * (y - m)) rr (drop 1 rr))
        b = sumOf [ (v - m) * (v - m) | v <- rr ]

histogram :: [Double] -> Double -> Double -> Int -> U.Vector Int
histogram rr lo hi nb = U.accum (+) (U.replicate nb 0) [ (min (nb - 1) (max 0 (floorI ((v - lo) / (hi - lo) * i2d nb))), 1) | v <- rr ]

rebuild :: World -> World
rebuild w = w { wRh = m, wEcg = if wKind w == 3 then U.zipWith (+) x (ripple (U.length x) fsE (wSeed w + 50)) else x, wNow = start }
  where
    m = makeRhythm (wKind w) nShow (wSeed w)
    x = ecgRecord (rhEv m) fsE (maybe 0 fst (headOr Nothing (map Just (reverse (rhEv m)))) + 1.5)
    -- 最初の「ふつうでない間隔」が画面のまん中あたりに来るところから始める
    start = headOr spanS [ t + 5 | (t, (_, tag)) <- zip (scanl (+) 1.0 (map fst (rhRr m))) (rhRr m), tag /= 0, t > 5 ]

draw :: Env -> World -> Picture
draw env w = screen env (wTest w) "Rhythm models: four ways the spacing of beats can change"
  ("1-4 choose model (now " ++ show (wKind w) ++ ": " ++ at' names (wKind w - 1) "" ++ ")   N new seed   space pause/run   S save (SVG)")
  [ plotAxes g1 "time [s] (right end = now)" "synthetic ECG (lead II) [mV]" [0 .. 8] [0, 1]
  , drawStrip g1 (wEcg w) fsE (wNow w) grnc 1.6
  , noteR "This is a model, not a diagnosis" (gx g1 + gw g1) (gy g1 - 9) ambc 16
  -- 左下：RR 間隔の列
  , plotAxes g2 "beat number n" ("RR interval [ms] (" ++ show nShow ++ " beats)") [0, 50 .. 200] [500, 1000, 1500]
  , Color (col linec) (Line [ (x, y) | (x, y, _) <- pts ])
  , Pictures [ discAt (at' [cyanc, ambc, redc] tag cyanc) x y 5 | (x, y, tag) <- pts ]
  -- 右下：ヒストグラム
  , plotAxes g3 "RR interval [ms]" "histogram of RR intervals (40 ms bins)" [500, 1000, 1500] [0, i2d top]
  , Color (col cyanc) (Pictures [ rectTL (xa + 1) y (xb - xa - 1) (gy g3 + gh g3 - y) | (k, c) <- zip [0 ..] (U.toList hist), c > 0
                                , let { xa = gX g3 (300 + 40 * i2d k); xb = gX g3 (340 + 40 * i2d k); y = gY g3 (i2d c) } ])
  -- 下：数値と説明
  , note ("mean " ++ ms (stMean s) ++ "   SD " ++ ms (stSd s) ++ "   CV = SD/mean = " ++ fmtN (stCv s) 3 ++ "   min " ++ ms (stLo s) ++ "   max " ++ ms (stHi s)) 70 652 ink 15
  , note ("correlation with the next interval " ++ fmtN (stR1 s) 2) 70 674 ink 15
  , notes 70 698 19 dimc (at' descs (wKind w - 1) [])
  , note "colours: cyan = usual, yellow = short, red = long interval. Every model is synthetic, with simplified rules" 70 742 dimc 14 ]
  where
    g1 = G 70 150 1150 150 0 spanS (-0.8) 1.5
    g2 = G 70 392 640 200 0 (i2d nShow) 300 1900
    g3 = G 800 392 420 200 300 1900 0 (i2d top * 1.1)
    rr = map fst (rhRr (wRh w))
    pts = [ (gX g2 (i2d i), gY g2 (v * 1000), tag) | (i, (v, tag)) <- zip [0 ..] (rhRr (wRh w)) ]
    hist = histogram (map (* 1000) rr) 300 1900 40
    top = max 1 (U.foldl' max 0 hist)
    s = rrStats rr
    ms v = fmtN (v * 1000) 0 ++ " ms"
    descs =
      [ ["All intervals are nearly equal: one narrow peak. P wave, QRS, T wave repeat in the same order."]
      , ["A short interval (yellow) is followed by a long one (red); together exactly two normal beats (" ++ fmtN (2000 * baseRr) 0 ++ " ms).", "The early beat is drawn wide and without a P wave."]
      , ["Each interval is drawn without looking at the one before (correlation about 0): a broad peak.", "There is no P wave, and the baseline ripples."]
      , ["P waves come on time, but sometimes the QRS is missing. The interval is the usual one or exactly", "twice as long (red): two separate peaks."] ]

event :: Env -> Event -> World -> IO World
event env ev w = case keyDown ev of
  Just (KC c) | c >= '1' && c <= '4' -> pure $! rebuild w { wKind = fromEnum c - fromEnum '0' }
  Just (KC 'n') -> pure $! rebuild w { wSeed = wSeed w + 1 }
  Just (KC ' ') -> pure w { wPaused = not (wPaused w) }
  Just (KC 's') -> saveSvg "rhythm_models" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 1〜4 を順に押して、ヒストグラムの形をくらべよう。山が 1 本・2 本・3 本・広い山になるのはどれ？
-- 2. 模型 2 で、黄色の点と、その次の赤い点の値を足してみよう。いつも同じになる？
-- 3. 模型 3 と模型 1 を、心電図だけで見分けるには、どこを見ればよい？（間隔のほかに 2 つ）
-- 4. ★ probEv を 0.15 から 0.5 にすると、模型 2 と 4 の RR 間隔の列はどうなる？ 平均の間隔は変わる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("模型 1（規則正しい）：変動係数 CV < 0.03（" ++ fmtN (stCv s1) 3 ++ "）、平均はもとの間隔の 1% 以内", length (rrs m1) == n && stCv s1 < 0.03 && stCv s1 > 0 && abs (stMean s1 - baseRr) < 0.01 * baseRr)
  , ("模型 2（早く出る拍）：短い間隔 + 次の長い間隔 = ふつうの 2 拍ぶん（" ++ show nPair ++ " 組すべて、差 < 1e-9 s）。平均の間隔は変わらない"
    , nPair > 100 && all (\((a, _), (b, t)) -> t == 2 && near (a + b) (2 * baseRr) 1e-9 && a < baseRr) pairs && near (stMean s2) baseRr 1e-9)
  , ("模型 3（ばらばら）：CV > 0.18（" ++ fmtN (stCv s3) 2 ++ "）、となりの間隔との相関はほぼ 0（|r| < 0.08：" ++ fmtN (stR1 s3) 3 ++ "）、間隔は 0.35〜1.6 s の中", stCv s3 > 0.18 && abs (stR1 s3) < 0.08 && stLo s3 >= irrLo && stHi s3 <= irrHi)
  , ("模型 4（抜ける拍）：間隔はもとの値か、ちょうど 2 倍だけ（2 倍が " ++ show nDrop ++ " 個、割合は設定 " ++ jsNum probEv ++ " の ± 0.04）"
    , all (\(v, t) -> near v (if t == 2 then 2 * baseRr else baseRr) 1e-9) (rhRr m4) && nDrop > 100 && abs (i2d nDrop / i2d n - probEv) < 0.04)
  , ("模型 2 で早く出る組の割合も設定どおり（1 回の判定ごとに " ++ jsNum probEv ++ "、± 0.04）", abs (i2d nPair / i2d (n - nPair) - probEv) < 0.04)
  , ("4 つの模型とも種つき：同じ種なら同じ列（ハッシュが一致）、ちがう種ならちがう", and [ valHash (rrs m) == h k 7 && h k 7 /= h k 8 | (k, m) <- zip [1 ..] [m1, m2, m3, m4] ])
  , ("波形：ふつうの拍には P 波がある（> 0.1 mV）。模型 3 の拍は P 波が 0 で R 波は同じ。抜けた拍は P 波だけで R 波が 0"
    , pN > 0.1 && ecgBeat wvNoP (-0.16) == 0 && near (ecgBeat wvNoP 0) (ecgBeat ecgWaves 0) 1e-12 && ecgBeat wvPOnly 0 == 0 && near (ecgBeat wvPOnly (-0.16)) pN 1e-12)
  , ("ヒストグラムの個数を全部足すと、間隔の数（" ++ show n ++ "）になる", U.sum (histogram (map (* 1000) (rrs m3)) 300 1900 40) == n) ]
  where
    n = 2400
    rrs = map fst . rhRr
    m1 = makeRhythm 1 n 7
    m2 = makeRhythm 2 n 7
    m3 = makeRhythm 3 n 7
    m4 = makeRhythm 4 n 7
    s1 = rrStats (rrs m1)
    s2 = rrStats (rrs m2)
    s3 = rrStats (rrs m3)
    pairs = [ (a, b) | (a, b) <- zip (rhRr m2) (drop 1 (rhRr m2)), snd a == 1 ]
    nPair = length pairs
    nDrop = length (filter ((== 2) . snd) (rhRr m4))
    h k sd = valHash (rrs (makeRhythm k n sd))
    pN = ecgBeat ecgWaves (-0.16)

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

-- もとの波の組を写して、一部だけ変える：wavesWith [('P', \w -> w { wA = 0 })]
wavesWith :: [(Char, Wv -> Wv)] -> [Wv]
wavesWith changes = [ maybe w ($ w) (lookup (wName w) changes) | w <- ecgWaves ]

-- ---- RR 間隔（拍と拍の間の時間）を作る模型：平均 + 呼吸のゆらぎ + 遅いゆらぎ + ゆっくりした変化 + 種つきの雑音
sdOf :: [Double] -> Double                    -- 標準偏差（n − 1 で割る）
sdOf a = if length a < 2 then 0 else let m = meanOf a in sqrt (sumOf [ (v - m) * (v - m) | v <- a ] / i2d (length a - 1))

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

discAt :: RGB -> Float -> Float -> Float -> Picture       -- 中心 (x, y)、直径 d の円
discAt c x y d = Color (col c) (Translate x y (disc (max 0 d / 2)))

rectTL :: Float -> Float -> Float -> Float -> Picture     -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture       -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = let p = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)] in if wt <= 1 then Line p else thickPath wt p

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
