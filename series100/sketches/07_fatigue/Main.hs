-- ============================================
-- 07 筋疲労と筋電図 ─ 同じ力を出しつづけると、筋電図は 2 つの向きに変わる。
-- ①筋線維を波が伝わる速さが落ちる → MUAP の幅が広がる → スペクトルが低い方へ寄る（中央周波数が下がる）。
-- ②1 回の単収縮が弱くなる → 同じ力を保つために、もっと多くの単位を、もっと速く働かせる → 振幅（RMS）が増える。
-- 120 秒の保持の模型。伝わる速さ 4.5 → 3.0 m/s、単収縮の力 100 → 65 %（どちらも直線で変わるとした）。力が同じになる指令は二分法で求める
-- ← → 保つ力　1 伝わる速さの低下 ON/OFF　2 力の低下 ON/OFF　スペース 止める／動かす　R はじめから　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Control.Monad.ST (runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl')
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

hold07, cvStart07, cvEnd07, pwEnd07 :: Double
hold07 = 120                                  -- ★ 保つ時間 [s]
cvStart07 = 4.5                               -- ★ 波の伝わる速さ [m/s]：はじめ
cvEnd07 = 3.0                                 -- ★ 終わり
pwEnd07 = 0.65                                -- ★ 終わりの単収縮の力（はじめを 1）

nSeg07, len07 :: Int
nSeg07 = 25                                   -- ★ 筋電図を調べる回数（5 秒ごと）
len07 = 3000                                  -- 1 回に調べる長さ（標本、3 秒ぶん）

-- 時刻 t の筋電図と、そこから計算した数：指令、伝わる速さ、単収縮の力、中央周波数、RMS、力 [mN]、働く単位の数
data Seg = Seg { sgT :: !Double, sgY :: !(U.Vector Double), sgSp :: !Spec, sgE, sgCv, sgPw, sgMdf, sgRms, sgF :: !Double, sgOn :: !Int }

data World = World { wGoal :: !Double, wSlow, wWeak, wPaused :: !Bool, wSegs :: ![Seg], wT :: !Double }   -- 保つ力、2 つの原因の ON/OFF、調べた結果（古い順）

world0 :: World
world0 = restart07 (World 0.4 True True False [] 0)

main :: IO ()
main = runSketch (sketch "100-07 Fatigue" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> (pure $! world0)
  , skStep  = \_ dt w -> let t = wT w + min 0.05 (realToFrac dt) * 10 in pure $! moreSeg w { wT = if wPaused w then wT w else if t > hold07 + 15 then 0 else t }
  , skDraw  = draw
  , skEvent = event }

moreSeg :: World -> World                     -- 1 フレームに 1 回ぶんだけ計算
moreSeg w | n < nSeg07 = s `seq` w { wSegs = wSegs w ++ [s] }
          | otherwise = w
  where
    n = length (wSegs w)
    s = segment07 pool07 (i2d n * hold07 / i2d (nSeg07 - 1)) (wGoal w) (wSlow w) (wWeak w) len07

restart07 :: World -> World
restart07 w = moreSeg w { wSegs = [], wT = 0 }

pool07 :: [Unit]
pool07 = makePool 60 41

tired07 :: Double -> Bool -> Bool -> (Double, Double)   -- 時刻 t の（伝わる速さ、単収縮の力）
tired07 t slowOn weakOn = (if slowOn then cvStart07 + (cvEnd07 - cvStart07) * q else cvStart07, if weakOn then 1 - (1 - pwEnd07) * q else 1)
  where q = clampv (t / hold07) 0 1

meanForce07 :: [Unit] -> Double -> Double -> Double     -- 平均の力 [mN]
meanForce07 pool e pw = foldl' (\s u -> s + rateOf u e * uTw u * pw * exp 1 * uTc u) 0 pool

driveFor :: [Unit] -> Double -> Double -> Double        -- 力 f になる指令（二分法）
driveFor pool f pw = go (0 :: Int) 0 1
  where go k a b | k >= 50 = b
                 | meanForce07 pool m pw < f = go (k + 1) m b
                 | otherwise = go (k + 1) a m
          where m = (a + b) / 2

segment07 :: [Unit] -> Double -> Double -> Bool -> Bool -> Int -> Seg
segment07 pool t part slowOn weakOn nSamp = Seg t y sp e cv pw (medianFreq sp) (rmsOf y) (meanForce07 pool e pw) (length (filter (\u -> rateOf u e > 0) pool))
  where
    (cv, pw) = tired07 t slowOn weakOn
    e = driveFor pool (part * meanForce07 pool 1 1) pw
    ws = cvStart07 / cv                       -- 伝わるのがおそいほど、波の幅が広がる
    trains = withSeed 77 (mapM (\u -> let r = rateOf u e in spikeTrain (const r) nSamp) pool)   -- いつも同じ種（変わるのは疲れだけ）
    y = foldl' addV (U.replicate nSamp 0) (zipWith (\u s -> trainWave u { uWid = uWid u * ws } s nSamp) pool trains)
    sp = powerSpec y fsMu

draw :: Env -> World -> Picture
draw env w = case wSegs w of
  [] -> view env []
  segs@(a : _) -> view env (picture env w segs a (at' segs (jsRound (min hold07 (wT w) / hold07 * i2d (nSeg07 - 1))) (last segs)))

picture :: Env -> World -> [Seg] -> Seg -> Seg -> [Picture]   -- a = はじめ、s = いま
picture env w segs a s =
  [ hudTitle env "Muscle fatigue and EMG: holding a force, slow waves increase and the amplitude grows"
      ("<- ->: force to hold " ++ fmtN (wGoal w * 100) 0 ++ " %    1: slower conduction " ++ onOff (wSlow w) ++ "    2: weaker twitch " ++ onOff (wWeak w) ++ "    Space: stop / go    R: restart    S: save    (10 times faster)")
  -- 左上：波形
  , plotAxes g0 "" "EMG at the start, 0 s (mV)" tk [-top, 0, top], wave g0 a dimC
  , plotAxes g1 "time (s)" ("EMG now, " ++ fmtN (sgT s) 0 ++ " s (mV)") tk [-top, 0, top], wave g1 s orgC
  -- 左下：スペクトル
  , plotAxes g2 "frequency (Hz)" "power spectrum (grey = start, orange = now)" [0, 50 .. 300] []
  , Pictures [ Pictures [specCurve g2 (col c) (sgSp q) pm, vLine g2 (col c) 2 (sgMdf q)] | (q, c) <- [(a, dimC), (s, orgC)] ]
  , note "vertical line = median frequency (halves the power)" 80 726 dimC
  -- 右：3 つの時間変化
  , chart 150 40 110 "median frequency (Hz)" "" [40, 60, 80, 100] skyC sgMdf
  , chart 310 0 rTop "amplitude RMS (mV)" "" (takeWhile (<= rTop) [0, 0.2 ..]) orgC sgRms
  , chart 470 0 100 "command (yellow), force (green) (%)" "holding time (s)" [0, 50, 100] yelC ((* 100) . sgE)
  , curveXY (graph 700 470 330 105 0 hold07 0 100) (col grnC) 2.5 [ (sgT q, sgF q / fMax * 100) | q <- segs ]
  , noteS 18 ("now " ++ fmtN (sgT s) 0 ++ " s") tx 170 yelC
  , item 200 "median frequency" (fmtN (sgMdf a) 0 ++ " -> " ++ fmtN (sgMdf s) 0 ++ " Hz") skyC
  , item 250 "conduction" (fmtN (sgCv a) 1 ++ " -> " ++ fmtN (sgCv s) 1 ++ " m/s") inkC
  , item 330 "RMS" (fmtN (sgRms a) 2 ++ " -> " ++ fmtN (sgRms s) 2 ++ " mV") orgC
  , item 490 "twitch force" ("100 -> " ++ fmtN (sgPw s * 100) 0 ++ " %") inkC
  , item 540 "active units" (show (sgOn a) ++ " -> " ++ show (sgOn s) ++ " / 60") inkC
  , notes 700 646 18 dimC ["1 OFF: the frequency hardly moves. 2 OFF: no extra command.", "So the two changes have different causes", "(a real muscle has more)"]
  , if sgE s > 0.999 then note "At the limit: even 100 % command cannot hold this force" 700 712 redC else Blank
  , toyNote env, drawSelfTest env selfTest ]
  where
    tk = [0, 0.1, 0.2, 0.3, 0.4, 0.5]
    rm = foldl' max 0 (map sgRms segs)
    top = max 1 (i2d (ceilI (3.6 * rm)))
    rTop = max 0.6 (i2d (ceilI (5 * rm)) / 5)
    g0 = graph 80 150 520 110 0 0.5 (-top) top
    g1 = g0 { gy = 310 }
    g2 = graph 80 500 520 170 0 300 0 1.05
    pm = foldl' (\m q -> U.foldl' max m (spP (sgSp q))) 1e-30 segs
    fMax = meanForce07 pool07 1 1
    tx = 1060
    wave g q c = curveXY g (col c) 1.5 [ (i2d k / fsMu, ix (sgY q) (1000 + k)) | k <- [0 .. 499] ]
    item y nm v c = Pictures [note nm tx y dimC, noteS 16 v tx (y + 22) c]
    chart y lo hi nm xl yt c f =
      let g = graph 700 y 330 105 0 hold07 lo hi
      in Pictures [plotAxes g xl nm [0, 30, 60, 90, 120] yt, curveXY g (col c) 2.5 [ (sgT q, f q) | q <- segs ], dotAt g inkC 10 (sgT s) (f s)]

onOff :: Bool -> String
onOff b = if b then "ON" else "OFF"

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just KR -> new w { wGoal = min 0.8 (roundTo 1 (wGoal w + 0.1)) }
  Just KL -> new w { wGoal = max 0.1 (roundTo 1 (wGoal w - 0.1)) }
  Just (KC '1') -> new w { wSlow = not (wSlow w) }
  Just (KC '2') -> new w { wWeak = not (wWeak w) }
  Just (KC 'r') -> new w
  Just (KC ' ') -> pure w { wPaused = not (wPaused w) }
  Just (KC 's') -> saveSvg "fatigue" env (draw env w) >> pure w
  _ -> pure w
  where new v = pure $! restart07 v

-- ---------- やってみよう ----------
-- 1. 1 と 2 を片方ずつ OFF にして、どちらが「周波数」を、どちらが「振幅」をおもに変えているか確かめよう
-- 2. → で保つ力を 80 % にすると、何秒で限界がくる？（指令が 100 % に張りつくところ）
-- 3. 振幅が増えたのを見て「力が増えた」と読むとまちがい。何をいっしょに見ればいい？
-- 4. ★ cvEnd07 を 2.25（はじめの半分）にすると、中央周波数はどうなる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("中央周波数は下がりつづける（" ++ joinWith " > " [ fmtN (sgMdf s) 0 | s <- ss ] ++ " Hz）", and (zipWith (\a b -> sgMdf b < sgMdf a) ss (drop 1 ss)))
  , ("振幅 RMS は増えつづける（" ++ joinWith " < " [ fmtN (sgRms s) 2 | s <- ss ] ++ " mV）", and (zipWith (\a b -> sgRms b > sgRms a) ss (drop 1 ss)))
  , ("中央周波数の比 " ++ fmtN (sgMdf s3 / sgMdf s0) 2 ++ " ≒ 伝わる速さの比 " ++ fmtN (cvEnd07 / cvStart07) 2 ++ "（10 % 以内）", abs (sgMdf s3 / sgMdf s0 / (cvEnd07 / cvStart07) - 1) < 0.1)
  , ("出している力は変わらない（1e-6 以内）。指令は増え、働く単位も増える", all (\s -> abs (sgF s / sgF s0 - 1) < 1e-6) ss && sgE s3 > sgE s0 + 0.03 && sgOn s3 > sgOn s0)
  , ("伝わる速さが落ちなければ、中央周波数の変化は 8 % 以内", abs (sgMdf f1 / sgMdf f0 - 1) < 0.08 && sgRms f1 > sgRms f0)
  , ("力が落ちなければ、指令は変わらない", near (sgE g1) (sgE s0) 1e-9 && sgMdf g1 < 0.8 * sgMdf s0)
  , ("中央周波数の計算：90 Hz の正弦波 → " ++ fmtN sine 1 ++ " Hz（± 2）", near sine 90 2) ]
  where
    seg t slowOn weakOn = segment07 pool07 t 0.4 slowOn weakOn
    ss = [ seg t True True 6000 | t <- [0, 40, 80, 120] ]
    s0 = at' ss 0 f0
    s3 = at' ss 3 f0
    f0 = seg 0 False True len07
    f1 = seg 120 False True len07
    g1 = seg 120 True False len07
    sine = medianFreq (powerSpec (U.generate 2048 (\i -> sin (2 * pi * 90 * i2d i / fsMu))) fsMu)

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

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

-- 配列の i 番目（なければ 0）
ix :: U.Vector Double -> Int -> Double
ix v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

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

-- 小数 d 桁に丸めた数（JavaScript の +v.toFixed(d)）
roundTo :: Int -> Double -> Double
roundTo d v = if isFin v then signum v * fromRational (fromIntegral (floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer) / 10 ^ d) else 0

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

joinWith :: String -> [String] -> String      -- 間に s をはさんでつなぐ
joinWith s xs = drop (length s) (concatMap (s ++) xs)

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

rmsOf :: U.Vector Double -> Double
rmsOf a = if U.null a then 0 else sqrt (U.foldl' (\s v -> s + v * v) 0 a / i2d (U.length a))

-- ---- 高速フーリエ変換（基数 2。長さは 2 のべき）。X[k] = Σ x[n]·exp(−2πi·kn/N)
fft :: U.Vector Double -> U.Vector Double -> (U.Vector Double, U.Vector Double)
fft re0 im0 = runST $ do
  re <- U.thaw re0
  im <- U.thaw im0
  let n = U.length re0
      -- ビットを逆順にした番号へ並べかえる
      reorder !i !j = when (i < n) $ do
        let next bit k = if k .&. bit /= 0 then next (bit `shiftR` 1) (k `xor` bit) else k `xor` bit
            j' = next (n `shiftR` 1) j
        when (i < j') (M.unsafeSwap re i j' >> M.unsafeSwap im i j')
        reorder (i + 1) j'
      -- 長さ len の変換を、半分の長さの変換 2 つから作る
      stage len = when (len <= n) $ do
        let half = len `shiftR` 1
            ang = (-2 * pi) / i2d len
            wr = U.generate half (\k -> cos (ang * i2d k))
            wi = U.generate half (\k -> sin (ang * i2d k))
        forM_ [0, len .. n - 1] $ \i -> fly half wr wi i 0
        stage (len * 2)
      fly !half !wr !wi !i !k = when (k < half) $ do
        let a = i + k
            b = a + half
            cr = U.unsafeIndex wr k
            ci = U.unsafeIndex wi k
        ar <- M.unsafeRead re a
        ai <- M.unsafeRead im a
        br <- M.unsafeRead re b
        bi <- M.unsafeRead im b
        let xr = br * cr - bi * ci
            xi = br * ci + bi * cr
        M.unsafeWrite re b (ar - xr)
        M.unsafeWrite im b (ai - xi)
        M.unsafeWrite re a (ar + xr)
        M.unsafeWrite im a (ai + xi)
        fly half wr wi i (k + 1)
  reorder 1 0
  stage 2
  (,) <$> U.unsafeFreeze re <*> U.unsafeFreeze im

-- ---- パワースペクトル（ハン窓、256 点、半分ずつ重ねて平均）と、中央周波数（パワーを左右半分ずつに分ける周波数）
data Spec = Spec { spP :: !(U.Vector Double), spDf :: !Double }   -- パワーと、周波数のきざみ [Hz]

powerSpec :: U.Vector Double -> Double -> Spec
powerSpec x fs = Spec (U.map (/ i2d (max 1 (length starts))) (foldl' addV (U.replicate (nw `div` 2 + 1) 0) (map one starts))) (fs / i2d nw)
  where
    nw = 256
    starts = [0, nw `div` 2 .. U.length x - nw]
    win = U.generate nw (\i -> 0.5 - 0.5 * cos (2 * pi * i2d i / i2d nw))
    one i0 = let (re, im) = fft (U.zipWith (*) win (U.slice i0 nw x)) (U.replicate nw 0)
             in U.generate (nw `div` 2 + 1) (\k -> re U.! k * re U.! k + im U.! k * im U.! k)

medianFreq :: Spec -> Double
medianFreq (Spec p df) = go 0 0
  where
    tot = U.sum p
    go k c | not (tot > 0) || k >= U.length p = 0
           | c + p U.! k >= tot / 2 = (i2d k - 0.5 + (tot / 2 - c) / p U.! k) * df
           | otherwise = go (k + 1) (c + p U.! k)

specCurve :: G -> Color -> Spec -> Double -> Picture   -- スペクトルの折れ線（pm = 1 にする大きさ）
specCurve g c (Spec p df) pm = curveXY g c 2 [ (i2d k * df, v / pm) | (k, v) <- zip [0 ..] (U.toList p) ]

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
