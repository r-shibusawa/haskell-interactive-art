-- ============================================
-- 03 筋電図から力の目安へ ─ 筋電図は 0 をはさんで正負にゆれるので、そのまま平均すると 0。まず絶対値をとり（全波整流）、それをならす。
-- ならし方：①1 次のローパス（時定数 τ）y ← y + (1 − e^(−1/(fs·τ)))·(|x| − y)、②RMS（後ろ τ 秒の 2 乗平均の平方根）。
-- τ が長い → なめらか、でも遅れる。τ が短い → 速い、でもざわつく。どちらもよくすることはできない（入れ替わりの関係）
-- フィルタと特徴量の基本はシリーズ 96。合成信号：運動単位 60 個、1000 Hz、mV。力 = 単収縮の和
-- ← → 時定数 τ　M ローパス ⇔ RMS　N 種を変える　スペース 止める／動かす　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.|.))
import Data.Fixed (mod')
import Data.List (foldl')
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

dur03 :: Double
dur03 = 8                                     -- ★ 記録の長さ [s]

pool03 :: Int
pool03 = 60                                   -- ★ 運動単位の数

taus03 :: [Double]
taus03 = [0.01, 0.02, 0.04, 0.08, 0.15, 0.3, 0.6]   -- 時定数 τ [s]

bursts03 :: [(Double, Double, Double)]
bursts03 = [(1.0, 2.2, 0.35), (3.0, 4.0, 0.8), (4.9, 5.2, 0.6), (5.9, 7.2, 0.55)]   -- ★ 力を入れる区間（始まり、終わり、強さ）

data Mode = LowPass | Rms deriving Eq

-- 記録：筋電図 [mV]、力 [N]、一定の強さ（60 %）で収縮しつづけた筋電図（ざわつきを調べる用）
data Rec = Rec { rX, rF, rFlat :: !(U.Vector Double) }

data World = World
  { wTi :: !Int, wMode :: !Mode, wSeed :: !Int, wT :: !Double, wPaused :: !Bool
  , wRec :: !Rec, wEnv :: !(U.Vector Double), wTrade :: ![(Double, Double)] }   -- 記録、包絡線、τ ごとの（遅れ、ざわつき）

world0 :: World
world0 = reEnv03 (World 3 LowPass 4 0 False (rebuild03 4) U.empty [])

main :: IO ()
main = runSketch (sketch "100-03 EMG envelope" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> (pure $! world0)
  , skStep  = \_ dt w -> pure (if wPaused w then w else w { wT = (wT w + min 0.05 (realToFrac dt)) `mod'` dur03 })
  , skDraw  = draw
  , skEvent = event }

cmd03 :: Double -> Double                     -- 時刻 t の指令
cmd03 t = headOr 0 [ e | (a, b, e) <- bursts03, t >= a, t < b ]

rectify :: U.Vector Double -> U.Vector Double -- 全波整流
rectify = U.map abs

lowpass1 :: Double -> U.Vector Double -> U.Vector Double   -- 1 次のローパス
lowpass1 tau0 = U.postscanl' (\s v -> s + a * (v - s)) 0
  where a = 1 - exp (-1 / (fsMu * tau0))

movRms :: Double -> U.Vector Double -> U.Vector Double     -- 後ろ τ 秒の RMS
movRms tau0 x = U.map (\s -> sqrt (max 0 s / i2d m)) (U.postscanl' (+) 0 (U.imap (\i v -> v * v - (if i >= m then sq (x U.! (i - m)) else 0)) x))
  where
    m = max 1 (jsRound (tau0 * fsMu))
    sq v = v * v

envelopeOf :: Mode -> Double -> U.Vector Double -> U.Vector Double
envelopeOf LowPass tau0 = lowpass1 tau0 . rectify
envelopeOf Rms tau0 = movRms tau0

-- 一定の強さの収縮で、（遅れ = 段の入力が 63 % に届くまで [s]、ざわつき = 標準偏差 ÷ 平均）
qualityOf :: Rec -> Mode -> Double -> (Double, Double)
qualityOf r md tau0 = (riseTime03 md tau0, if m > 0 then sqrt (meanV (U.map (\v -> (v - m) * (v - m)) a)) / m else 0)
  where
    a = U.drop 3000 (envelopeOf md tau0 (rFlat r))
    m = meanV a

riseTime03 :: Mode -> Double -> Double        -- 大きさ 1 の信号が急に始まったとき
riseTime03 md tau0 = i2d (min 3999 (U.length (U.takeWhile (< 1 - exp (-1)) (envelopeOf md tau0 (U.replicate 4000 1)))) + 1) / fsMu

rebuild03 :: Int -> Rec
rebuild03 seed = withSeed seed $ do
  parts <- mapM one (makePool pool03 31)
  noise <- randnV n                           -- 計測の雑音 0.01 mV
  let total f = foldl' addV (U.replicate n 0) (map f parts)
  pure $! Rec (U.zipWith (\v z -> v + 0.01 * z) (total (\(a, _, _) -> a)) noise) (total (\(_, b, _) -> b)) (total (\(_, _, c) -> c))
  where
    n = floorI (dur03 * fsMu)                 -- 8000 点。一定の収縮も同じ長さ
    cmds = U.generate n (\i -> cmd03 (i2d i / fsMu))
    one u = do
      sp <- spikeTrain (\i -> rateOf u (U.unsafeIndex cmds i)) n
      let r6 = rateOf u 0.6
      sp2 <- spikeTrain (const r6) n
      pure (trainWave u sp n, twitches u sp n, trainWave u sp2 n)

twitches :: Unit -> U.Vector Int -> Int -> U.Vector Double   -- 発火の列 → 単収縮の和 [N]
twitches u sp n = U.unfoldrExactN n go (0, 0, 0, 0)
  where
    next = twStep (uTc u) (1 / fsMu)
    go (!i, !k, !x, !v) =
      let hit = k < U.length sp && U.unsafeIndex sp k == i
          Tw x' v' = next (if hit then twKick (uTw u) (uTc u) (Tw x v) else Tw x v)
      in (x' / 1000, (i + 1 :: Int, if hit then k + 1 else k :: Int, x', v'))

tauOf :: World -> Double
tauOf w = at' taus03 (wTi w) 0.08

reEnv03 :: World -> World
reEnv03 w = w { wEnv = envelopeOf (wMode w) (tauOf w) (rX (wRec w)), wTrade = map (qualityOf (wRec w) (wMode w)) taus03 }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "From EMG to a guide for force: take the absolute value, then smooth it"
      ("<- ->: time constant tau = " ++ fmtN (tau0 * 1000) 0 ++ " ms    M: smoothing = " ++ (if wMode w == LowPass then "rectify -> 1st-order low-pass" else "RMS (last tau seconds)") ++ "    N: seed " ++ show (wSeed w) ++ "    Space: stop / go    S: save")
  , plotAxes gA "" "1) EMG x (mV)" xt [-2, 0, 2]
  , minmaxStrip gA skyC x
  , plotAxes gB "" "2) |x|, full-wave rectified (mV), and its smoothed envelope" xt [0, 1, 2]
  , minmaxStrip gB (90, 130, 150) (rectify x)
  , series gB 1 orgC 2.5 (wEnv w)
  , plotAxes gC "time (s)" "3) envelope (orange), command (yellow), force (green), each scaled to max 1" xt [0, 0.5, 1]
  , fnCurve gC (colA 170 yelC) 1.5 800 (\t -> cmd03 t / 0.8)
  , series gC (1 / peakOf (rF r)) grnC 2 (rF r)
  , series gC (1 / peakOf (wEnv w)) orgC 2.5 (wEnv w)
  , Pictures [ vLine g (col inkC) 1 (wT w) | g <- [gA, gB, gC] ]
  -- 右：入れ替わりの図
  , plotAxes gT "lag (s), time to reach 63 %" "ripple = SD / mean" [0, 0.2, 0.4, 0.6] [0, 0.2, 0.4, 0.6, 0.8]
  , curveXY gT (col dimC) 1.5 (wTrade w)
  , Pictures [ dotAt gT (if i == wTi w then orgC else dimC) (if i == wTi w then 13 else 7) a b | (i, (a, b)) <- zip [0 ..] (wTrade w) ]
  , noteS 18 ("tau = " ++ fmtN (tau0 * 1000) 0 ++ " ms") 960 476 orgC
  , noteS 15 ("lag " ++ fmtN (lag * 1000) 0 ++ " ms") 960 506 inkC, noteS 15 ("ripple " ++ fmtN (rip * 100) 0 ++ " %") 960 530 inkC
  , note ("now: envelope " ++ fmtN (ix (wEnv w) cut) 2 ++ " mV") 960 570 orgC, note ("     force " ++ fmtN (ix (rF r) cut) 1 ++ " N") 960 592 grnC
  , notes 960 630 18 dimC ["Lower left is better, but a", "point can move only along", "one curve"]
  , note "The force also comes later than the EMG (a twitch takes time)" 80 740 dimC
  , toyNote env, drawSelfTest env selfTest ]
  where
    r = wRec w
    x = rX r
    tau0 = tauOf w
    (lag, rip) = at' (wTrade w) (wTi w) (0, 0)
    cut = floorI (wT w * fsMu)
    xt = [0 .. 8]
    gA = graph 80 150 800 140 0 dur03 (-2) 2
    gB = graph 80 345 800 140 0 dur03 0 2
    gC = graph 80 540 800 140 0 dur03 0 1.1
    gT = graph 960 150 270 250 0 0.62 0 0.8
    series g sc c sw arr = curveXY g (col c) sw [ (i2d i / fsMu, U.unsafeIndex arr i * sc) | i <- [0, 10 .. U.length arr - 1] ]
    peakOf arr = foldl' max 1e-9 [ U.unsafeIndex arr i | i <- [0, 8 .. U.length arr - 1] ]

minmaxStrip :: G -> RGB -> U.Vector Double -> Picture   -- 1 ピクセルごとに、最小〜最大をつないで描く
minmaxStrip g c x = Color (col c) (Line (concat [ [(px, gY g (U.minimum part)), (px, gY g (U.maximum part))] | p <- [0 .. cols - 1], let part = U.slice (p * m) m x, let px = gx g + i2f p ]))
  where
    cols = floor (gw g) :: Int
    m = U.length x `div` cols

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just KR -> pure $! reEnv03 w { wTi = min (length taus03 - 1) (wTi w + 1) }
  Just KL -> pure $! reEnv03 w { wTi = max 0 (wTi w - 1) }
  Just (KC 'm') -> pure $! reEnv03 w { wMode = if wMode w == LowPass then Rms else LowPass }
  Just (KC 'n') -> let s = wSeed w `mod` 9 + 1 in pure $! reEnv03 w { wSeed = s, wRec = rebuild03 s }
  Just (KC ' ') -> pure w { wPaused = not (wPaused w) }
  Just (KC 's') -> saveSvg "emg_envelope" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. τ を 10 ms と 600 ms にしてくらべよう。短い力（5 秒のところ）は、600 ms でも見える？
-- 2. M で RMS に変えると、同じ τ での「遅れ」と「ざわつき」はどう変わる？
-- 3. 筋電で動く手（14）には、どの τ がいい？ 筋の使いすぎを 1 日はかるなら？
-- 4. 絶対値をとらずにならすとどうなる？ envelopeOf の rectify を消して試そう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("大きさ一定の正弦波（1.5 mV）：包絡線は 2A/π = " ++ fmtN (3 / pi) 3 ++ " に落ちつく（" ++ fmtN lastE 3 ++ "、5 % 以内）", abs (lastE / (3 / pi) - 1) < 0.05 && abs (e U.! 5999 / (3 / pi) - 1) < 0.05)
  , ("正規分布の雑音（σ = 0.4）：平均は σ·√(2/π) = " ++ fmtN gm 3 ++ "（" ++ fmtN g2 3 ++ "、5 % 以内）", abs (g2 / gm - 1) < 0.05)
  , ("RMS なら A/√2（正弦波。1 % 以内）", abs (movRms 0.3 sine U.! 5000 / (1.5 / sqrt 2) - 1) < 0.01)
  , ("ローパスの遅れ（63 % に届くまで）= τ（± 1.5 ms、全部の τ で）", all (\t -> near (riseTime03 LowPass t) t 0.0015) taus03)
  , ("τ を長くすると、ざわつきは減り（" ++ fmtN (ripAt 0 * 100) 0 ++ " → " ++ fmtN (ripAt 6 * 100) 0 ++ " %）、遅れは増える（入れ替わり）", and (zipWith (\(l0, r0) (l1, r1) -> r1 < r0 && l1 > l0) q (drop 1 q)) && ripAt 6 < 0.15)
  , ("整流しないで平均すると、ほぼ 0（|x| の平均の 1 % 未満）", abs (meanV (rFlat rec)) < 0.01 * full && full > 0.05)
  , ("力を入れている間（3.9 秒）の包絡線は、休み（2.9 秒）の 5 倍以上", y U.! 3900 > 5 * y U.! 2900 && y U.! 2900 > 0) ]
  where
    n = 6000
    sine = U.generate n (\i -> 1.5 * sin (2 * pi * 83 * i2d i / fsMu))
    gs = U.map (0.4 *) (withSeed 9 (randnV n))
    e = lowpass1 0.08 (rectify sine)
    lastE = meanV (U.drop 2000 e)
    gm = 0.4 * sqrt (2 / pi)
    g2 = meanV (U.drop 1500 (lowpass1 0.15 (rectify gs)))
    rec = wRec world0
    q = map (qualityOf rec LowPass) taus03
    ripAt i = snd (at' q i (0, 9))
    full = meanV (rectify (rFlat rec))
    y = envelopeOf LowPass 0.08 (rX rec)

-- ==================================================
-- ここから下は「筋肉と運動の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（体育館と黒板：深い緑がかった石板の地、チョークの白、あたたかいオレンジ = 筋・力、空色 = 電気・はかった値）
type RGB = (Float, Float, Float)

bgC, inkC, orgC, skyC, grnC, redC, yelC, vioC, dimC, panelC, lineC, faintC :: RGB
bgC = (20, 34, 32)                            -- 背景（黒板）
inkC = (240, 240, 230)                        -- 文字（チョークの白）
orgC = (255, 164, 84)
skyC = (122, 204, 246)
grnC = (150, 226, 150)
redC = (255, 116, 104)
yelC = (250, 222, 120)
vioC = (200, 176, 250)
dimC = (156, 176, 168)
panelC = (27, 45, 42)
lineC = (72, 98, 92)
faintC = (42, 64, 60)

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

ceilI :: Double -> Int
ceilI v = ceiling (clampv v (-1e15) 1e15)

-- JavaScript の Math.round（.5 は大きいほうへ）
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

meanV :: U.Vector Double -> Double
meanV v = if U.null v then 0 else U.sum v / i2d (U.length v)

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

-- 配列の i 番目（なければ 0）
ix :: U.Vector Double -> Int -> Double
ix v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

-- リストの要素を全部、今すぐ計算する
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs

-- 数を書く（小数 d 桁。"-0.00" は "0.00" に。負の印 "−" は、画面では "-" になる）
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

randnV :: Int -> R (U.Vector Double)          -- 標準正規乱数を n 個
randnV n = R (\s -> (U.generate n (gaussAt s), s + 2 * fromIntegral n * rngStep))

-- ---- 単収縮（1 回の発火で生まれる小さな力）：f(t) = P·(t/T)·e^(1 − t/T)。t = T で山 P になる（2 次の臨界減衰の応答）
data Tw = Tw !Double !Double                  -- 力と、力の変わる速さ

twStep :: Double -> Double -> Tw -> Tw        -- 発火がない h 秒ぶん進める（厳密な式。きざみによる誤差なし）
twStep tc h = \(Tw x v) -> let c = v + x / tc in Tw ((x + c * h) * e) ((v - c * h / tc) * e)
  where !e = exp (-h / tc)

twKick :: Double -> Double -> Tw -> Tw        -- 発火 1 回：単収縮を 1 つ足す（力の速さがとぶ）
twKick pk tc (Tw x v) = Tw x (v + pk * exp 1 / tc)

-- ---- 運動単位の道具（模型）：番号 i = 0（小さい）〜 n − 1（大きい）。指令の強さ e は 0〜1
-- 参加するしきい値、単収縮の大きさ、MUAP の大きさは、番号とともに指数関数で大きくなる。大きい単位ほど数が少ない、を表す決まった形
fsMu, thrLo, thrHi, rateMin, rateMax, rateGain, isiCv :: Double
fsMu = 1000                                   -- 標本化周波数 [Hz]
thrLo = 0.02                                  -- ★ いちばん小さい単位が参加する指令の強さ
thrHi = 0.60                                  -- ★ いちばん大きい単位が参加する指令の強さ
rateMin = 8                                   -- ★ 参加した直後の発火 [回/s]
rateMax = 35                                  -- ★ 発火の上限 [回/s]
rateGain = 45                                 -- ★ 指令 1 あたりの発火の増え方
isiCv = 0.15                                  -- ★ 発火の間隔のばらつき（標準偏差 ÷ 平均）

-- 運動単位：参加する指令、単収縮の山の力 [mN]、山までの時間 [s]、MUAP の高さ [mV]、幅 [s]、山が先（1）か谷が先（−1）か
data Unit = Unit { uThr, uTw, uTc, uAmp, uWid, uSgn :: !Double }

makePool :: Int -> Int -> [Unit]              -- n 個の運動単位の表（種 seed）
makePool n seed = forceList (withSeed seed (mapM one [0 .. n - 1]))
  where
    one i = do
      let q = if n > 1 then i2d i / i2d (n - 1) else 0
      a <- rnd                                -- 電極までの距離のちがいで ± 20 %
      w <- rnd
      s <- rnd
      pure $! Unit { uThr = thrLo * (thrHi / thrLo) ** q, uTw = 5 * 40 ** q, uTc = 0.090 * (1 / 3) ** q
                   , uAmp = 0.03 * 12 ** q * (0.8 + 0.4 * a), uWid = 0.0016 + 0.0010 * w, uSgn = if s < 0.5 then 1 else -1 }

rateOf :: Unit -> Double -> Double            -- 指令 e での発火 [回/s]
rateOf u e = if e < uThr u then 0 else min rateMax (rateMin + rateGain * (e - uThr u))

muap :: Unit -> Double -> Double              -- MUAP の形 [mV]：山と谷が 1 つずつの二相性の波（ガウス関数の微分）。面積は 0
muap u t = let z = t / uWid u in negate (uSgn u) * uAmp u * z * exp (0.5 - 0.5 * z * z)

muapTable :: Unit -> U.Vector Double          -- 1 ms ごとの表。まん中が t = 0
muapTable u = U.generate (2 * m + 1) (\k -> muap u (i2d (k - m) / fsMu))
  where m = ceilI (5 * uWid u * fsMu)

-- 発火した標本の番号の列。「発火の速さ」を足していき、1（± ばらつき）に届いたら発火。rate i = i 番目の標本での発火の速さ [回/s]
spikeTrain :: (Int -> Double) -> Int -> R (U.Vector Int)
spikeTrain rate nSamp = R (\s0 -> go 0 (uniAt s0 0) 1 (s0 + rngStep) [])
  where
    go :: Int -> Double -> Double -> Word32 -> [Int] -> (U.Vector Int, Word32)
    go !i !ph !nxt !s out
      | i >= nSamp = (U.fromList (reverse out), s)
      | ph' >= nxt = go (i + 1) (ph' - nxt) (nextIsi s) (s + 2 * rngStep) (i : out)
      | otherwise = go (i + 1) ph' nxt s out
      where ph' = ph + rate i / fsMu
{-# INLINE spikeTrain #-}

nextIsi :: Word32 -> Double                   -- 次の発火までにためる量（1 ± ばらつき。± 3σ まで。正規乱数を 1 つ使う）
nextIsi s = 1 + isiCv * clampv (gaussAt s 0) (-3) 3

trainWave :: Unit -> U.Vector Int -> Int -> U.Vector Double   -- 1 つの単位の MUAP の列 [mV]
trainWave u spikes nSamp = U.create $ do
  y <- M.replicate nSamp 0
  let tb = muapTable u
      m = (U.length tb - 1) `div` 2
  U.forM_ spikes $ \s -> U.iforM_ tb $ \k v -> let i = s + k - m in when (i >= 0 && i < nSamp) (M.unsafeModify y (+ v) i)
  pure y

addV :: U.Vector Double -> U.Vector Double -> U.Vector Double
addV = U.zipWith (+)

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

graph :: Float -> Float -> Float -> Float -> Double -> Double -> Double -> Double -> G
graph x y w h x0 x1 y0 y1 = G x y w h x0 x1 y0 y1

unitPos :: Double -> Double -> Double -> Float
unitPos v a b = d2f (clampv ((v - a) / (b - a)) 0 1)   -- 枠からはみ出さない

gX, gY :: G -> Double -> Float
gX g v = gx g + unitPos v (gx0 g) (gx1 g) * gw g
gY g v = gy g + gh g - unitPos v (gy0 g) (gy1 g) * gh g

-- 枠・目もりの線・数字・軸の名前（単位つき）
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures [plotPanel g xt yt, plotNames g xl yl xt yt]

plotPanel :: G -> [Double] -> [Double] -> Picture
plotPanel g xt yt = Pictures
  [ Color (col panelC) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Pictures [ vLine g (col faintC) 1 v | v <- xt ]
  , Pictures [ hLine g (col faintC) 1 v | v <- yt ]
  , Color (col lineC) (frameTL 1 (gx g) (gy g) (gw g) (gh g)) ]

plotNames :: G -> String -> String -> [Double] -> [Double] -> Picture
plotNames g xl yl xt yt = Pictures
  [ Pictures [ sayC (tick v) (gX g v) (gy g + gh g + 20) 14 (col dimC) | v <- xt ]
  , Pictures [ sayR (tick v) (gx g - 6) (gY g v + 5) 14 (col dimC) | v <- yt ]
  , sayR xl (gx g + gw g) (gy g + gh g + 37) 14 (col inkC)
  , say yl (gx g) (gy g - 8) 14 (col inkC) ]
  where tick = showNum . roundPrec 4

-- 値 v の位置に、枠いっぱいのたて線・横線
vLine, hLine :: G -> Color -> Float -> Double -> Picture
vLine g c sw v = Color c (lineW sw (gX g v, gy g) (gX g v, gy g + gh g))
hLine g c sw v = Color c (lineW sw (gx g, gY g v) (gx g + gw g, gY g v))

-- 値 (vx, vy) の位置に直径 d の点
dotAt :: G -> RGB -> Float -> Double -> Double -> Picture
dotAt g c d vx vy = Color (col c) (circleAt (gX g vx) (gY g vy) d)

-- 折れ線。gloss の Line は細いので、太さ w のかわりに少しずつずらして重ねる（線分ごとに四角を作るより軽い）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> Pictures [ Translate dx dy (Line pts) | (dx, dy) <- shifts ]
  _ -> Blank
  where shifts | w <= 1.2 = [(0, 0)]
               | w <= 1.7 = [(0, 0), (0.4, 0.6)]
               | w <= 2.3 = [(-0.5, -0.5), (0.5, -0.5), (0.5, 0.5), (-0.5, 0.5)]
               | otherwise = [(0, 0), (-0.8, -0.8), (0.8, -0.8), (0.8, 0.8), (-0.8, 0.8)]

-- (横の値, たての値) の列を折れ線に。横が枠の外の点は描かない
curveXY :: G -> Color -> Float -> [(Double, Double)] -> Picture
curveXY g c sw ps = Color c (polyline sw [ (gX g x, gY g y) | (x, y) <- ps, isFin y, x >= gx0 g, x <= gx1 g ])

-- 関数 fn(x) を n 点で描く（NaN のところは描かない）
fnCurve :: G -> Color -> Float -> Int -> (Double -> Double) -> Picture
fnCurve g c sw n fn = curveXY g c sw [ (x, fn x) | i <- [0 .. n], let x = gx0 g + (gx1 g - gx0 g) * i2d i / i2d n ]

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

-- 左上の見出しと操作の説明（操作は 4 つの空白で区切って書く。幅に合わせて、その切れ目で折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [say t 30 36 20 (col inkC), notes 30 60 18 dimC (wrapText (envW env - 60) s)]

wrapText :: Float -> String -> [String]
wrapText w = go "" . items
  where
    items s = case breakGap s of
      (a, "") -> [a]
      (a, b) -> a : items (dropWhile (== ' ') b)
    breakGap s = if null s || take 4 s == "    " then ("", s) else let (a, b) = breakGap (drop 1 s) in (take 1 s ++ a, b)
    go cur [] = [cur | not (null cur)]
    go cur (it : its)
      | null cur = go it its
      | textW (cur ++ "    " ++ it) 14 <= w = go (cur ++ "    " ++ it) its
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

toyNote :: Env -> Picture                     -- 左下の 1 行
toyNote env = note "a model for learning - not for diagnosis or health decisions" 30 (envH env - 14) dimC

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
drawSelfTest env rs = say (selfTestLine rs) (envW env - 210) (envH env - 14) 14 (col (if all snd rs then grnC else redC))
