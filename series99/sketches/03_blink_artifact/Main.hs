-- ============================================
-- 03 まばたきの混入 ─ 眼球は小さな電池（角膜がプラス）。まばたきでまぶたが動くと、眼の近くの電極に 100 µV をこえる
-- 大きな山が出る（眼電図 EOG）。脳波（数十 µV）より 1 桁大きく、額の電極 Fp1 に強く、後ろへ行くほど弱く混ざる。
-- 眼のすぐ上に EOG 用の電極を 1 つ置いておけば、「脳波の電極 = 脳波 + b × EOG」の b を回帰（最小二乗法）で求めて引き算できる。
-- 左：引く前（うすい線）と引いたあと（こい線）。右：EOG と Fp1 の散布図と、回帰の直線（傾き b）
-- スペース 引き算の入／切　↑↓ まばたきの大きさ　N 新しい種　P 止める　R 最初から
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl')
import qualified Data.Vector.Unboxed as U
import Data.Int (Int32)
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

chNames :: [String]                           -- 脳波の電極（前 → 後ろ）
chNames = ["Fp1", "Cz", "O1"]

mixB, eegUv :: [Double]
mixB = [0.4, 0.1, 0.02]                       -- ★ まばたきが混ざる割合 b（EOG の電極を 1 として）
eegUv = [14, 16, 22]                          -- ★ 脳波そのものの大きさ [µV]（RMS）

eogNoise :: Double                            -- ★ EOG の電極のノイズ [µV]
eogNoise = 1

nBuf :: Int                                   -- 画面と回帰に使う長さ（3000 点 = 12 秒）
nBuf = 3000

-- 合成の記録のつづき：時刻、次のまばたきの時刻、その大きさ、電極ごとの α・β・背景
data Rec = Rec { rT, rNext, rAmp :: !Double, rGens :: ![Gen] }
data Gen = Gen !Rhythm !Rhythm !Pink

-- できた記録：EOG、3 つの電極（まばたき入り）、本当の脳波、まばたきだけ
data Out = Out { oEog :: !Vec, oRaw, oBrain :: ![Vec], oBlink :: !Vec }

data World = World { wUv :: !Double, wFix, wRun :: !Bool, wSeed :: !Int, wAcc :: !Double, wRng :: !Word32, wRec :: !Rec, wEog :: !Vec, wRaw :: ![Vec] }

reset :: Double -> Bool -> Bool -> Int -> World
reset uv fixOn run seed = advance nBuf (World uv fixOn run seed 0 rng r zeros [zeros, zeros, zeros])
  where (r, rng) = runSeed (seedOf (300 + seed)) recNew
        zeros = U.replicate nBuf 0

world0 :: World
world0 = reset 300 True True 1

main :: IO ()
main = runSketch (sketch "99-03 Blink artifact" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure world0
  , skStep  = \_ dt w -> let (n, acc) = ticksOf fsHz (wAcc w) dt in pure (if wRun w then advance n w { wAcc = acc } else w)
  , skDraw  = draw
  , skEvent = event }

-- ---- 合成の記録：まばたき（すばやく閉じて、ゆっくり開く山）と、3 つの電極の脳波
recNew :: R Rec
recNew = fmap (\u -> Rec 0 (0.8 + 1.5 * u) 1 (replicate 3 (Gen (bandRhythm 2) (bandRhythm 3) pinkNew))) rnd

blinkShape :: Double -> Double                -- 山の形（中心からの時間 dt [秒]）
blinkShape dt = let tc = if dt < 0 then 0.05 else 0.11 in exp (negate (dt / tc) * (dt / tc))

-- n 点進める。前のまばたきが終わったら（0.6 秒後）、次の時刻（1.4〜4.4 秒後）と大きさ（0.8〜1.2 倍）を乱数で決める。
-- 乱数は 1 点ごとに 電極 3 つ ×（α・β・背景）→ EOG のノイズ の 10 個
recRun :: Double -> Int -> Rec -> R (Out, Rec)
recRun uv n r0 = do
  (parts, t1, next1, amp1) <- go n (rT r0) (rNext r0) (rAmp r0)
  let blink = U.concat (map fst parts)
      white j = U.concat [ w j | (_, w) <- parts ]
      (brain, gens') = unzip [ eeg c g (white (3 * c)) (white (3 * c + 1)) (white (3 * c + 2)) | (c, g) <- zip [0 ..] (rGens r0) ]
      raw = [ U.zipWith (\v b -> v + k * b) x blink | (k, x) <- zip mixB brain ]
  pure (Out (U.zipWith (\b z -> b + eogNoise * z) blink (white 9)) raw brain blink, Rec t1 next1 amp1 (forceList gens'))
  where
    go left t next amp
      | left <= 0 = pure ([], t, next, amp)
      | k == 0 = do
          u1 <- rnd
          u2 <- rnd
          go left t (t + 1.4 + 3 * u1) (0.8 + 0.4 * u2)
      | otherwise = do
          w <- noises 10 k
          (rest, t', next', amp') <- go (left - k) (ix ts k) next amp
          pure ((U.map (\s -> let dt = s - next in if abs dt < 0.6 then uv * amp * blinkShape dt else 0) (U.take k ts), w) : rest, t', next', amp')
      where ts = U.iterateN (left + 1) (+ 1 / fsHz) t
            k = U.length (U.takeWhile (\s -> s - next <= 0.6) (U.take left ts))
    eeg c (Gen ga gb gp) z1 z2 z3 =
      let (a, !ga') = rhythmRun ga z1
          (b, !gb') = rhythmRun gb z2
          (p, !gp') = pinkRun gp z3
          size = at' eegUv c 0 / sqrt (0.5 * 0.5 + 0.25 * 0.25 + 0.83 * 0.83)
          (ka, kp) = if c == 2 then (0.83, 0.5) else (0.5, 0.83)
      in (U.zipWith3 (\x y q -> size * (ka * x + 0.25 * y + kp * q)) a b p, Gen ga' gb' gp')

advance :: Int -> World -> World
advance n w = w { wRng = rng', wRec = rec', wEog = slide (wEog w) (oEog o), wRaw = forceList (zipWith slide (wRaw w) (oRaw o)) }
  where ((o, !rec'), rng') = runSeed (wRng w) (recRun (wUv w) n (wRec w))

-- x ≈ a + b·eog の b を最小二乗法で：b = Σ(eog − 平均)(x − 平均) / Σ(eog − 平均)²。b と、b·eog を引いた波形
regressOut :: Vec -> Vec -> (Double, Vec)
regressOut eog x = (b, U.zipWith (\v e -> v - b * e) x eog)   -- まばたきのないとき EOG は 0 のまわり → そこはほとんど変えない
  where
    me = meanV eog
    mx = meanV x
    sxy = U.sum (U.zipWith (\e v -> (e - me) * (v - mx)) eog x)
    sxx = U.sum (U.map (\e -> (e - me) * (e - me)) eog)
    b = if sxx > 0 then sxy / sxx else 0

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Blink artifact: subtract it by regression on the eye electrode"
      ("Space: subtraction (now " ++ (if wFix w then "on" else "off") ++ ")   up/down: blink size (" ++ showNum (wUv w) ++ " uV)   N: new seed   P: stop   R: restart")
  -- 左：波形（12 秒）
  , sayR "EOG" (x0 - 14) 162 15 (col orangeC), sayR "above eye" (x0 - 10) 184 14 (col dimC)
  , baseLine x0 170 tw, traceRow (wEog w) x0 170 tw (uvpp * 1.6) orangeC 1.5 0 nBuf
  , Pictures [ row nm y x fit | (nm, y, x, fit) <- zip4' chNames [330, 460, 590] (wRaw w) fits ]
  , scaleBar (x0 + 10) 700 100 uvpp 1 (tw / 12)
  , note "12 s shown. The EOG row is shrunk 1.6 times vertically" (x0 + 130) 700 dimC
  , note (if wFix w then "thin = before, bright = after subtracting b x EOG" else "subtraction is off (Space: on)") (x0 + 130) 722 (if wFix w then inkC else orangeC)
  -- 右：散布図（EOG と Fp1）と回帰の直線
  , plotAxes g "EOG [uV]" "Fp1 [uV] (before)" [0, 200, 400] [0, 100, 200]
  , Color (colA 120 lavC) (Pictures [ rectTL (gX g (ix (wEog w) i) - 1.5) (gY g (ix fp1 i) - 1.5) 3 3 | i <- [0, 3 .. nBuf - 1] ])
  , Color (col orangeC) (lineW 2 (gX g (-60), gY g (onLine (-60))) (gX g 420, gY g (onLine 420)))
  , note "slope of the line = b" gxx ty orangeC
  , note "    b found   (true b)" gxx (ty + 28) inkC
  , notes gxx (ty + 52) 22 inkC [ take 5 (nm ++ "    ") ++ fmtN b 3 ++ "     (" ++ showNum k ++ ")" | (nm, (b, _), k) <- zip3 chNames fits mixB ]
  , notes gxx (ty + 132) 20 dimC
      [ "blink peak: EOG " ++ showNum (wUv w) ++ " uV,", "Fp1 " ++ fmtN (wUv w * at' mixB 0 0) 0 ++ " uV", "EEG at Fp1: RMS " ++ showNum (at' eegUv 0 0) ++ " uV" ]
  , notes gxx (ty + 206) 20 dimC [ "synthetic. In reality some EEG", "also enters the EOG electrode:", "beware of subtracting too much" ]
  , if wRun w then Blank else note "stopped" x0 118 dimC
  , drawSelfTest env selfTest ]
  where
    fits = map (regressOut (wEog w)) (wRaw w)
    x0 = 110
    tw = min 720 (envW env - 520)
    uvpp = 3.2
    zip4' (a : as) (b : bs) (c : cs) (d : ds) = (a, b, c, d) : zip4' as bs cs ds
    zip4' _ _ _ _ = []
    row nm y x (b, clean) = Pictures
      [ sayR nm (x0 - 14) (y - 8) 15 (col inkC), sayR ("b=" ++ fmtN b 3) (x0 - 10) (y + 14) 14 (col dimC)
      , baseLine x0 y tw, traceRow x x0 y tw uvpp (if wFix w then (96, 92, 140) else lavC) 1.3 0 nBuf
      , if wFix w then traceRow clean x0 y tw uvpp lavC 1.4 0 nBuf else Blank ]
    gxx = x0 + tw + 90
    g = graph gxx 140 (max 200 (envW env - gxx - 40)) 250 (-60) 420 (-80) 200
    ty = 454
    fp1 = headOr U.empty (wRaw w)
    b0 = headOr 0 (map fst fits)
    onLine e = meanV fp1 + b0 * (e - meanV (wEog w))

event :: Env -> Event -> World -> IO World
event _ ev w = pure $ case keyOf ev of
  Just (KC ' ') -> w { wFix = not (wFix w) }
  Just KU -> w { wUv = min 400 (wUv w + 50) }
  Just KD -> w { wUv = max 0 (wUv w - 50) }
  Just (KC 'n') -> reset (wUv w) (wFix w) (wRun w) (wSeed w + 1)
  Just (KC 'p') -> w { wRun = not (wRun w) }
  Just (KC 'r') -> world0
  _ -> w

-- ---------- やってみよう ----------
-- 1. スペースで引き算を切ったり入れたりしよう。Fp1・Cz・O1 のどれがいちばん変わる？
-- 2. ↓ でまばたきを 0 µV にすると、求めた b はどうなる？（手がかりがないと、b は決まらない）
-- 3. ★ eogNoise を 20 にすると、引いたあとの波形（まばたきのないところ）はどうなる？
-- 4. ★ mixB の Cz を 0.3 にしてみよう。回帰はそれでも b を当てられる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("まばたきの山は脳波より 1 桁近く大きい（Fp1 で山 " ++ fmtN peak 0 ++ " µV、脳波の RMS " ++ fmtN eegRms 1 ++ " µV、5 倍以上）", peak > 5 * eegRms && U.length inB > 300)
  , ("回帰の引き算で、まばたきのパワーの 90 % 以上が消える（Fp1 " ++ fmtN (100 * rem' 0) 1 ++ " %、Cz " ++ fmtN (100 * rem' 1) 1 ++ " %）", rem' 0 > 0.9 && rem' 1 > 0.9)
  , ("まばたきのない区間は、ほとんど変えない（変化の RMS は脳波の " ++ drop 1 (concatMap (\v -> '・' : fmtN (100 * v) 1) chg) ++ " %、5 % 未満）", length chg == 3 && all (< 0.05) chg && U.length outB > 2000)
  , ("求めた b が答えの ±5 % 以内（Fp1 " ++ fmtN (bOf 0) 3 ++ "、Cz " ++ fmtN (bOf 1) 3 ++ "）", and [ abs (bOf c - at' mixB c 0) < 0.05 * at' mixB c 0 | c <- [0, 1] ])
  , ("最小二乗法の条件：引いたあとの波形は EOG と相関がない（Σ(EOG − 平均)·残り = 0、相対 1e-9 以内）", abs (vecDot dev (clean 0)) < 1e-9 * U.sum (U.map abs (U.zipWith (*) dev (raw 0))))
  , ("Fp1 と「本当の脳波」の相関：引く前 " ++ fmtN c0 2 ++ " → 引いたあと " ++ fmtN c1 3 ++ "（0.99 以上）", c1 > 0.99 && c0 < 0.8)
  , ("同じ種なら同じ記録（1e-6 に丸めたハッシュが一致）、ちがう種ならちがう", mk 5 == mk 5 && mk 5 /= mk 6) ]
  where
    make s n = withSeed s (recNew >>= fmap fst . recRun 300 n)
    d = make 41 7500
    fits = map (regressOut (oEog d)) (oRaw d)
    bOf c = fst (at' fits c (0, U.empty))
    clean c = snd (at' fits c (0, U.empty))
    raw c = at' (oRaw d) c U.empty
    brain c = at' (oBrain d) c U.empty
    inB = U.findIndices (> 5) (oBlink d)
    outB = U.findIndices (< 0.5) (oBlink d)
    pw a r idx = U.sum (U.map (\i -> sq (ix a i - ix r i)) idx) / i2d (max 1 (U.length idx))
    peak = maxV (oBlink d) * at' mixB 0 0
    eegRms = rmsOf (brain 0)
    rem' c = 1 - pw (clean c) (brain c) inB / pw (raw c) (brain c) inB
    chg = [ sqrt (pw (clean c) (raw c) outB) / rmsOf (brain c) | c <- [0 .. 2] ]
    dev = U.map (subtract (meanV (oEog d))) (oEog d)
    c0 = corrOf (raw 0) (brain 0)
    c1 = corrOf (clean 0) (brain 0)
    mk s = intHash [oEog (make s 600)]

-- ==================================================
-- ここから下は「脳をはかる道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（夜の記録室：藍色の部屋、ラベンダーの波形、オレンジの合図）
type Vec = U.Vector Double                    -- 信号や数の列

type RGB = (Float, Float, Float)

bgC :: RGB
bgC = (20, 22, 43)                            -- 背景（夜の藍色）

inkC :: RGB
inkC = (236, 232, 224)                        -- 文字（オフホワイト）

lavC :: RGB
lavC = (178, 160, 255)

orangeC :: RGB
orangeC = (255, 160, 88)

okC :: RGB
okC = (112, 214, 152)

badC :: RGB
badC = (255, 112, 112)

dimC :: RGB
dimC = (156, 159, 194)

panelC :: RGB
panelC = (30, 33, 62)

lineC :: RGB
lineC = (70, 74, 116)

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

-- 数を書く（小数 d 桁。"-0.00" は "0.00" に）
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

sq :: Double -> Double
sq v = v * v

maxV, minV :: Vec -> Double                   -- 最大と最小（空なら ∓∞）
maxV = U.foldl' max (-1 / 0)
minV = U.foldl' min (1 / 0)

-- 古い点を捨てて、新しい点を右につなぐ（長さはそのまま）
slide :: Vec -> Vec -> Vec
slide buf new = U.drop (U.length new) buf U.++ new

-- 時間 dt [秒] ぶんで進める点の数と、余り（1 秒に rate 点）
ticksOf :: Double -> Double -> Float -> (Int, Double)
ticksOf rate acc dt = let a = acc + rate * min 0.1 (realToFrac dt); n = max 0 (floorI a) in (n, a - i2d n)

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

runSeed :: Word32 -> R a -> (a, Word32)       -- 状態 s から続けて引き、結果と次の状態
runSeed s m = runR m s

-- 1 点ごとに正規乱数を m 個ずつ引く、を n 点ぶん。結果は「j 番目（0〜m−1）の乱数だけを集めた列」を返す関数
-- （p5.js 版の「1 点ごとに決まった順番で引く」と同じ列になる）
noises :: Int -> Int -> R (Int -> Vec)
noises m n = R (\s -> (\j -> U.generate n (\i -> gaussAt s (m * i + j)), s + 2 * fromIntegral (m * n) * rngStep))

-- ---- 統計の小さな道具
rmsOf :: Vec -> Double
rmsOf a = if U.null a then 0 else sqrt (U.foldl' (\s v -> s + v * v) 0 a / i2d (U.length a))

corrOf :: Vec -> Vec -> Double                -- 相関係数（−1〜1）
corrOf a b = if saa > 0 && sbb > 0 then sab / sqrt (saa * sbb) else 0
  where
    x = U.map (subtract (meanV a)) a
    y = U.map (subtract (meanV b)) b
    sab = vecDot x y
    saa = vecDot x x
    sbb = vecDot y y

vecDot :: Vec -> Vec -> Double
vecDot a b = U.foldl' (+) 0 (U.zipWith (*) a b)

vecNorm :: Vec -> Double
vecNorm a = sqrt (vecDot a a)

-- ---- ディジタルフィルタ（2 次の IIR = バイカッド。係数は RBJ の「クックブック」の形）。標本化周波数 fsHz = 250 Hz
fsHz :: Double                                -- 脳波計の標本化周波数 [Hz]（1 秒に 250 点）
fsHz = 250

-- 係数 5 つと、1 つ前・2 つ前の入力と出力
data Bq = Bq { cb0, cb1, cb2, ca1, ca2, hx1, hx2, hy1, hy2 :: !Double }

data Kind = BP | HP                           -- 帯域通過（f0 で利得 1）、高域通過

bqMake :: Kind -> Double -> Double -> Bq
bqMake kind f0 q = Bq (n0 / d0) (n1 / d0) (n2 / d0) ((-2 * c) / d0) ((1 - al) / d0) 0 0 0 0
  where
    w0 = (2 * pi * f0) / fsHz
    c = cos w0
    al = sin w0 / (2 * q)
    d0 = 1 + al
    (n0, n1, n2) = case kind of
      BP -> (al, 0, negate al)
      HP -> ((1 + c) / 2, negate (1 + c), (1 + c) / 2)

data Mem = Mem !Int !Double !Double !Double !Double

-- 列を通す：y[n] = b0·x[n] + b1·x[n−1] + b2·x[n−2] − a1·y[n−1] − a2·y[n−2]。出力と、続きから始められる新しい状態を返す
bqRun :: Bq -> Vec -> (Vec, Bq)
bqRun f x = (y, f { hx1 = back x 0 (hx1 f) (hx2 f), hx2 = back x 1 (hx1 f) (hx2 f), hy1 = back y 0 (hy1 f) (hy2 f), hy2 = back y 1 (hy1 f) (hy2 f) })
  where
    n = U.length x
    y = U.unfoldrExactN n step (Mem 0 (hx1 f) (hx2 f) (hy1 f) (hy2 f))
    step (Mem i p1 p2 q1 q2) =
      let v = U.unsafeIndex x i
          o = cb0 f * v + cb1 f * p1 + cb2 f * p2 - ca1 f * q1 - ca2 f * q2
      in (o, Mem (i + 1) v p1 o q1)
    -- 新しい列の、うしろから k 番目（足りなければ前の記憶）
    back v k o1 o2 | n - 1 - k >= 0 = U.unsafeIndex v (n - 1 - k)
                   | k - n == 0 = o1
                   | otherwise = o2

impulse :: Int -> Vec                         -- 最初だけ 1、あとは 0
impulse n = U.generate n (\i -> if i == 0 then 1 else 0)

-- 白色ノイズ（RMS 1）を通したときの出力の RMS = √(Σ h[n]²)（h はインパルス応答）
bqNoiseGain :: Bq -> Double
bqNoiseGain f = vecNorm (fst (bqRun f (impulse 6000)))

-- ---- 合成の脳波：リズム = 白色ノイズを共振するバイカッド（帯域通過）に通したもの。背景 = 1/f に近いノイズ（本物の記録は使わない。単位は µV）
bandLo, bandHi, bandF0, bandQ :: [Double]
bandLo = [0.5, 4, 8, 13, 30]                  -- 帯域の境目 [Hz]（教科書によって少しちがう）
bandHi = [4, 8, 13, 30, 45]
bandF0 = [2, 6, 10, 20, 38]                   -- 各リズムの中心の周波数
bandQ = [1.5, 4, 6, 4, 6]                     -- ★ 各リズムの鋭さ Q

data Rhythm = Rhythm { rF :: !Bq, rG :: !Double }

rhythmNew :: Double -> Double -> Rhythm
rhythmNew f0 q = let f = bqMake BP f0 q in Rhythm f (1 / bqNoiseGain f)

-- 白色ノイズの列 → RMS がほぼ 1 のリズム（と、続きの状態）
rhythmRun :: Rhythm -> Vec -> (Vec, Rhythm)
rhythmRun (Rhythm f g) w = let (y, !f') = bqRun f w in (U.map (* g) y, Rhythm f' g)

bandRhythm :: Int -> Rhythm                   -- b 番目の帯域のリズム（0〜4 = δ〜γ）
bandRhythm b = at' bandRhythms b (rhythmNew 10 6)

bandRhythms :: [Rhythm]
bandRhythms = zipWith rhythmNew bandF0 bandQ

-- 1/f に近いノイズ（1 次の低域通過 3 つの和）+ 0.5 Hz の高域通過（アンプの時定数のかわり）
data Pink = Pink { ps0, ps1, ps2 :: !Double, pHp :: !Bq }

pinkNew :: Pink
pinkNew = Pink 0 0 0 (bqMake HP 0.5 0.707)

pinkRaw :: Pink -> Vec -> (Vec, Pink)
pinkRaw (Pink s0 s1 s2 hp) w = (y, Pink (lastV s0 a) (lastV s1 b) (lastV s2 c) hp')
  where
    pole k m = U.postscanl' (\s v -> k * s + v * m)
    a = pole 0.99765 0.099046 s0 w
    b = pole 0.963 0.2965164 s1 w
    c = pole 0.57 1.0526913 s2 w
    (y, !hp') = bqRun hp (U.zipWith4 (\p q r v -> p + q + r + v * 0.1848) a b c w)
    lastV d v = if U.null v then d else U.last v

pinkGain :: Double                            -- 出力の RMS がほぼ 1 になる倍率
pinkGain = 1 / vecNorm (fst (pinkRaw pinkNew (impulse 20000)))

pinkRun :: Pink -> Vec -> (Vec, Pink)
pinkRun p w = let (y, !p') = pinkRaw p w in (U.map (* pinkGain) y, p')

-- ---- 値を 1e-6 に丸めた整数の列のハッシュ（FNV-1a 32 ビット）。同じ中身なら同じ数
intHash :: [U.Vector Double] -> Word32
intHash = foldl' (U.foldl' byte4) 0x811c9dc5
  where byte4 h v = let q = fromIntegral (fromIntegral (jsRound (v * 1e6)) :: Int32) :: Word32
                    in foldl' (\g k -> (g `xor` ((q `shiftR` (8 * k)) .&. 255)) * 16777619) h [0 .. 3]

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

graph :: Float -> Float -> Float -> Float -> Double -> Double -> Double -> Double -> G
graph = G

unitPos :: Double -> Double -> Double -> Float
unitPos v a b = d2f (clampv ((v - a) / (b - a)) (-0.02) 1.02)

gX, gY :: G -> Double -> Float
gX g v = gx g + unitPos v (gx0 g) (gx1 g) * gw g
gY g v = gy g + gh g - unitPos v (gy0 g) (gy1 g) * gh g

-- 枠・目もりの線・数字・軸の名前（単位つき）
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures [plotPanel g xt yt, plotNames g xl yl xt yt]

plotPanel :: G -> [Double] -> [Double] -> Picture
plotPanel g xt yt = Pictures
  [ Color (col panelC) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Pictures [ vLine g (colA 130 lineC) 1 v | v <- xt ]
  , Pictures [ hLine g (colA 130 lineC) 1 v | v <- yt ]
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

-- 折れ線。gloss の Line は細いので、太さ w のかわりに少しずつずらして重ねる（線分ごとに四角を作るより軽い）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> Pictures [ Translate dx dy (Line pts) | (dx, dy) <- shifts ]
  _ -> Blank
  where shifts | w <= 1.2 = [(0, 0)]
               | w <= 1.7 = [(0, 0), (0.4, 0.6)]
               | otherwise = [(-0.5, -0.5), (0.5, -0.5), (0.5, 0.5), (-0.5, 0.5)]

-- 脳波計の 1 行：arr[i0 .. i0+n) を、横幅 w に。たては uvPerPx [µV/ピクセル]、上がプラス
traceRow :: Vec -> Float -> Float -> Float -> Double -> RGB -> Float -> Int -> Int -> Picture
traceRow arr x y w uvPerPx c sw i0 n = Color (col c) (polyline sw
  [ (x + i2f i / i2f n * w, y - d2f (clampv (v / uvPerPx) (-400) 400)) | i <- [0, stride .. min n (U.length arr - i0) - 1], let v = ix arr (i0 + i), isFin v ])
  where stride = max 1 (floor (i2f n / w)) :: Int

baseLine :: Float -> Float -> Float -> Picture    -- 波形の 0 の線
baseLine x y w = Color (col lineC) (lineW 1 (x, y) (x + w, y))

-- めもり：たて uv [µV]、横 sec [秒]
scaleBar :: Float -> Float -> Double -> Double -> Double -> Float -> Picture
scaleBar x y uv uvPerPx sec pxPerSec = Pictures
  [ Color (col inkC) (Pictures [lineW 2 (x, y) (x, y - h), lineW 2 (x, y) (x + d2f sec * pxPerSec, y)])
  , note (showNum uv ++ " uV") (x + 6) (y - h / 2 + 5) inkC, note (showNum sec ++ " s") (x + 4) (y + 17) inkC ]
  where h = d2f (uv / uvPerPx)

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
asciiText = concatMap (\c -> case c of { '∞' -> "inf"; '−' -> "-"; 'µ' -> "u"; '°' -> " deg"; _ -> [c] })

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

-- 左上の見出しと操作の説明（幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [say t 30 36 20 (col inkC), notes 30 60 18 dimC (wrapText (envW env - 60) s)]

-- 3 つの空白で区切った項目ごとに折り返す（項目の途中では切らない）
wrapText :: Float -> String -> [String]
wrapText w = go "" . items
  where
    items s = case s of
      "" -> []
      _ -> let (a, rest) = cut s in a : items rest
    cut s = case s of
      (' ' : ' ' : ' ' : rest) -> ("", dropWhile (== ' ') rest)
      (c : rest) -> let (a, r) = cut rest in (c : a, r)
      [] -> ("", "")
    go cur [] = [cur | not (null cur)]
    go cur (it : its)
      | null cur = go it its
      | textW (cur ++ "    " ++ it) 14 <= w = go (cur ++ "    " ++ it) its
      | otherwise = cur : go it its

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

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
drawSelfTest env rs = say (selfTestLine rs) (envW env - 210) (envH env - 14) 14 (col (if all snd rs then okC else badC))
