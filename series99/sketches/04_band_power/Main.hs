-- ============================================
-- 04 帯域パワー ─ 脳波を短い区間（ここでは 512 点 = 約 2 秒）に切り、区間ごとに「どの速さのゆれがどれだけ強いか」を数字にする。
-- 区間にハン窓をかけて FFT → パワースペクトル → δ・θ・α・β・γ の帯域の中を足す。これが帯域パワー [µV²]。
-- 0〜125 Hz のすべての周波数の点を、5 つの帯域と「その他」（0.5 Hz 未満と 45 Hz 以上）のどれか 1 つに入れるので、合計 = 全体のパワー。
-- 合成の脳波は、リズムの量がゆっくり変わるようにしてある。フィルタやスペクトルそのものの話はシリーズ 96（生体信号をはかる）へ
-- 1〜5 リズムを選ぶ　↑↓ 選んだリズムの量　P 棒グラフを「パワー／割合」に切りかえ　スペース 止める　R 最初から　S 画面を保存（SVG）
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
import Data.Int (Int32)
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

nWin :: Int                                   -- ★ 1 区間の長さ（2 のべき。512 点 = 2.048 秒 → 周波数の刻み 約 0.49 Hz）
nWin = 512

baseUv, slowSec :: [Double]
baseUv = [14, 9, 22, 8, 3]                    -- ★ リズムの量のまん中の値 [µV]：δ θ α β γ
slowSec = [47, 31, 23, 37, 29]                -- ★ 量がゆっくり変わる周期 [秒]

bgUv :: Double                                -- 背景ノイズ [µV]
bgUv = 6

nHist, nLong :: Int
nHist = 30                                    -- 棒グラフに並べる区間の数
nLong = 2048                                  -- 上に出す波形の長さ（約 8 秒）

bandName :: Int -> String
bandName b = at' bandNames b "other"          -- 5 番は「その他」（色は灰色）

data World = World
  { wSel :: !Int, wRel, wRun :: !Bool, wAcc :: !Double, wGain, wPhase :: ![Double]
  , wRng :: !Word32, wGens :: ![Rhythm], wPink :: !Pink
  , wT :: !Int, wWin, wLong :: !Vec, wHist :: ![Vec] }   -- これまでの点の数、集めている区間、波形、区間ごとの帯域パワー（古い順）

world0 :: World
world0 = reset (World 2 False True 0 [] [] 1 [] pinkNew 0 U.empty U.empty [])

reset :: World -> World
reset w = advance (nWin * 12) w               -- はじめから棒が 12 本
  { wGain = replicate 5 1, wPhase = forceList ph, wRng = rng, wGens = map bandRhythm [0 .. 4], wPink = pinkNew
  , wT = 0, wWin = U.empty, wLong = U.replicate nLong 0, wHist = [] }
  where (ph, rng) = runSeed (seedOf 404) (timesR 5 (rndRange 0 (2 * pi)))

main :: IO ()
main = runSketch (sketch "99-04 Band power" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure world0
  , skStep  = \_ dt w -> let (n, acc) = ticksOf fsHz (wAcc w) dt in pure (if wRun w then advance n w { wAcc = acc } else w)
  , skDraw  = draw
  , skEvent = event }

-- n 点進める。区間がいっぱいになったら帯域パワーを計算（乱数は 1 点ごとに 背景 → δ → … → γ）
advance :: Int -> World -> World
advance n w = w { wRng = rng', wGens = forceList gens', wPink = pink', wT = wT w + n, wWin = rest, wLong = slide (wLong w) (U.drop (n - nLong) x)
                , wHist = forceList (lastN nHist (wHist w ++ map bandPowers full)) }
  where
    (white, rng') = runSeed (wRng w) (noises 6 n)
    (bg, pink') = pinkRun (wPink w) (white 0)
    (units, gens') = unzip (zipWith rhythmRun (wGens w) (map white [1 .. 5]))
    amps b = U.generate n (\i -> ampNow w b (i2d (wT w + i) / fsHz))
    x = foldl' (U.zipWith (+)) (U.map (bgUv *) bg) (zipWith (\b u -> U.zipWith (*) (amps b) u) [0 ..] units)
    (full, rest) = cut (wWin w U.++ x)
    cut v = if U.length v >= nWin then let (a, b) = cut (U.drop nWin v) in (U.take nWin v : a, b) else ([], U.force v)
    lastN k xs = drop (length xs - k) xs

ampNow :: World -> Int -> Double -> Double    -- 時刻 t [秒] のリズム b の量
ampNow w b t = at' baseUv b 0 * at' (wGain w) b 1 * (1 + 0.7 * sin ((2 * pi * t) / at' slowSec b 1 + at' (wPhase w) b 0))

bandOfFreq :: Double -> Int                   -- 周波数 f [Hz] がどの帯域か：0〜4 = δ〜γ、5 = その他。どの周波数もちょうど 1 つに入る
bandOfFreq f
  | f < headOr 0 bandLo || f >= lastOr 0 bandHi = 5
  | otherwise = headOr 5 [ b | (b, hi) <- zip [0 ..] bandHi, f < hi ]

-- 1 区間（nWin 点）→ [δ, θ, α, β, γ, その他] のパワー [µV²]
bandPowers :: Vec -> Vec
bandPowers x = U.accum (+) (U.replicate 6 0) [ (bandOfFreq (i2d k * df), v * df) | (k, v) <- zip [0 :: Int ..] (U.toList (segPsd x 0 nWin True)) ]
  where df = fsHz / i2d nWin

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Band power: turn the strength of each rhythm into numbers, every 2 seconds"
      "1-5: choose a rhythm   up/down: its amount   P: bars show power / share   Space: stop   R: restart   S: save"
  -- 上：いまの脳波（約 8 秒）。右はしの明るい部分が、いま集めている区間
  , Color (col pickC) (rectTL (tx + tw - wpx) (ty - 62) wpx 124)
  , baseLine tx ty tw
  , Color (col lineC) (Pictures [ Line [(x, ty - 62), (x, ty + 62)] | k <- [0 .. 2 :: Int], let x = tx + tw - wpx - i2f (k * nWin) * pxs, x > tx ])
  , traceRow (wLong w) tx ty tw 2.2 inkC 1.5 0 nLong
  , scaleBar (tx + 6) (ty + 84) 50 2.2 1 (pxs * d2f fsHz)
  , note ("synthetic EEG, 250 Hz. Vertical lines: windows. Collecting now: " ++ show fill ++ " / " ++ show nWin ++ (if wRun w then "" else "  - stopped")) (tx + 190) (ty + 84) dimC
  -- 左下：区間ごとの帯域パワー（積み上げ棒。左が古い、右が新しい）
  , plotAxes g ("window (1 bar = " ++ fmtN (i2d nWin / fsHz) 2 ++ " s)") (if wRel w then "share of the band power [%]" else "band power [uV^2] (from the bottom: delta ... gamma, other)") [] [0, gy1 g / 2, gy1 g]
  , Pictures [ stack (gx g + i2f (nHist - length (wHist w) + i) * bw) h | (i, h) <- zip [0 ..] (wHist w) ]
  -- 右下：いちばん新しい区間
  , note "band power in the newest window" rx ry inkC
  , Pictures (map row [0 .. 5])
  , note ("total " ++ fmtN tot 0 ++ " uV^2 = mean square (Parseval)") rx by inkC
  , notes rx (by + 22) 20 dimC
      [ bandName (wSel w) ++ " amount: " ++ fmtN (at' (wGain w) (wSel w) 1) 1 ++ " x the middle value", "amounts drift with periods of 23-47 s", "synthetic signals, not a real recording" ]
  , drawSelfTest env selfTest ]
  where
    tx = 70
    tw = envW env - tx - 50
    ty = 172
    fill = U.length (wWin w)
    pxs = tw / i2f nLong
    wpx = i2f fill * pxs
    top = if wRel w then 100 else i2d (ceilI (maximum (1 : map U.sum (wHist w)) / 200)) * 200
    g = graph 70 320 720 350 0 (i2d nHist) 0 top
    bw = gw g / i2f nHist
    stack x h =
      let k = if wRel w then 100 / max 1e-9 (U.sum h) else 1
          tops = scanl (+) 0 (U.toList h)
          yOf v = gy g + gh g * (1 - d2f (v * k / top))
      in Pictures [ Color (colA (if b == wSel w then 255 else 150) (bandCol b)) (rectTL (x + 1) (yOf hi) (bw - 2) (yOf lo - yOf hi)) | (b, lo, hi) <- zip3 [0 ..] tops (drop 1 tops) ]
    rx = 850
    ry = 326
    newest = lastOr (U.replicate 6 0) (wHist w)
    tot = max 1e-9 (U.sum newest)
    row b =
      let yy = ry + 22 + i2f b * 40
          v = ix newest b
      in Pictures [ if b == wSel w then Color (col pickC) (rectTL (rx - 8) (yy - 6) (envW env - rx - 30) 37) else Blank
                  , noteS 15 (bandName b) rx (yy + 9) (bandCol b)
                  , note (if b < 5 then showNum (at' bandLo b 0) ++ "-" ++ showNum (at' bandHi b 0) ++ " Hz" else "the rest") rx (yy + 27) dimC
                  , barH (bandCol b) (rx + 100) (yy + 5) 130 11 (v / tot)
                  , note (fmtN v 0 ++ " uV^2 " ++ fmtN (100 * v / tot) 0 ++ " %") (rx + 240) (yy + 17) inkC ]
    by = ry + 284

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just (KC c) | c >= '1' && c <= '5' -> pure w { wSel = fromEnum c - fromEnum '1' }
  Just KU -> pure (change 0.2)
  Just KD -> pure (change (-0.2))
  Just (KC 'p') -> pure w { wRel = not (wRel w) }
  Just (KC ' ') -> pure w { wRun = not (wRun w) }
  Just (KC 'r') -> pure (reset w)
  Just (KC 's') -> saveSvg "band_power" env (draw env w) >> pure w
  _ -> pure w
  where change d = w { wGain = forceList [ if b == wSel w then clampv (roundTo 1 (k + d)) 0 3 else k | (b, k) <- zip [0 ..] (wGain w) ] }

-- ---------- やってみよう ----------
-- 1. 3（α）を選んで ↑ を何回か押そう。棒グラフのどの色が、何区間あとから増える？
-- 2. P で「割合」に切りかえよう。α の量だけを増やしたのに、ほかの帯域の割合が減るのはなぜ？
-- 3. 波形を見ただけで「いま α が強い」と当てられる？ 棒グラフと見くらべよう
-- 4. ★ nWin を 128 にすると（約 0.5 秒）、棒の動きと δ の棒はどう変わる？（短い区間では、おそい波をはかれない）

-- ---- 自己テスト（合成した信号だけを使う）
selfTest :: [(String, Bool)]
selfTest =
  [ ("パーセバルの等式：スペクトルの面積 = 波形の 2 乗平均（" ++ fmtN ms 1 ++ " µV²、相対誤差 1e-9 以内、窓なし）", ms > 1 && abs (area False - ms) < 1e-9 * ms)
  , ("5 つの帯域 +「その他」のパワーの合計 = 全体のパワー（" ++ fmtN toth 1 ++ " µV²、相対誤差 1e-6 以内）", toth > 1 && abs (U.sum bp - toth) < 1e-6 * toth && U.all (>= 0) bp)
  , ("0〜125 Hz の " ++ show (half + 1) ++ " 個の周波数の点は、どれもちょうど 1 つの帯域に入る（" ++ drop 1 (concatMap (\c -> '・' : show c) cnt) ++ " 個）", all (\b -> b >= 0 && b <= 5) bs && sum cnt == half + 1 && all (> 0) cnt)
  , ("振幅 20 µV・10 Hz の正弦波の α パワー = 振幅² / 2 = 200 µV²（" ++ fmtN (ix bsn 2) 1 ++ "、±2 %）で、ほかの帯域はほぼ 0", abs (ix bsn 2 - 200) < 4 && U.sum bsn - ix bsn 2 < 2)
  , ("割合の合計は 1（誤差 1e-12 以内）で、量のいちばん多い α の割合がいちばん大きい（" ++ fmtN (100 * ix rel 2) 0 ++ " %）", near (U.sum rel) 1 1e-12 && argMaxV rel == 2)
  , ("振幅を 2 倍にすると、パワーは 4 倍", near (ix (bandPowers (U.map (2 *) sn)) 2) (4 * ix bsn 2) (1e-9 * ix bsn 2))
  , ("同じ種なら同じ帯域パワー（1e-6 に丸めたハッシュが一致）、ちがう種ならちがう", mk 3 == mk 3 && mk 3 /= mk 4) ]
  where
    half = nWin `div` 2
    df = fsHz / i2d nWin
    x = withSeed 41 $ do                      -- はじめの 2000 点はフィルタが落ち着くまで捨てる
      let n = 2000 + nWin
      white <- noises 6 n
      let bg = fst (pinkRun pinkNew (white 0))
      pure (U.drop 2000 (mixV n ((bgUv, bg) : [ (a, fst (rhythmRun (bandRhythm b) (white (1 + b)))) | (b, a) <- zip [0 ..] baseUv ])))
    area useHann = U.sum (U.map (* df) (segPsd x 0 nWin useHann))
    ms = U.sum (U.map (\v -> v * v / i2d nWin) x)
    toth = area True
    bp = bandPowers x
    bs = [ bandOfFreq (i2d k * df) | k <- [0 .. half] ]
    cnt = [ length (filter (== b) bs) | b <- [0 .. 5] ]
    sn = U.generate nWin (\i -> 20 * sin ((2 * pi * 10 * i2d i) / fsHz + 0.4))
    bsn = bandPowers sn
    rel = U.map (/ U.sum bp) bp
    mk s = intHash [bandPowers (withSeed s (fmap (\z -> U.map (20 *) (fst (rhythmRun (bandRhythm 2) (z 0)))) (noises 1 nWin)))]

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

pickC :: RGB
pickC = (40, 44, 82)                          -- 選んだ行の明るい帯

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

-- いちばん大きい値の番号（同点なら小さい番号）
argMaxV :: U.Vector Double -> Int
argMaxV v = if U.null v then 0 else U.maxIndexBy (\a b -> if a < b then LT else GT) v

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

lastOr :: a -> [a] -> a
lastOr d xs = if null xs then d else last xs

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

sq :: Double -> Double
sq v = v * v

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

rndRange :: Double -> Double -> R Double      -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd

timesR :: Int -> R a -> R [a]                 -- n 回くり返して結果を順に集める
timesR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else m >>= \x -> x `seq` go (k - 1) (x : acc)

runSeed :: Word32 -> R a -> (a, Word32)       -- 状態 s から続けて引き、結果と次の状態
runSeed s m = runR m s

-- 1 点ごとに正規乱数を m 個ずつ引く、を n 点ぶん。結果は「j 番目（0〜m−1）の乱数だけを集めた列」を返す関数
-- （p5.js 版の「1 点ごとに決まった順番で引く」と同じ列になる）
noises :: Int -> Int -> R (Int -> Vec)
noises m n = R (\s -> (\j -> U.generate n (\i -> gaussAt s (m * i + j)), s + 2 * fromIntegral (m * n) * rngStep))

-- ---- 統計の小さな道具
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
        let ang = (-2 * pi) / i2d len
        blocks len (len `shiftR` 1) (cos ang) (sin ang) 0
        stage (len * 2)
      blocks !len !half !wr !wi !i = when (i < n) $ do
        fly half wr wi i 0 1 0
        blocks len half wr wi (i + len)
      fly !half !wr !wi !i !k !cr !ci = when (k < half) $ do
        ur <- M.unsafeRead re (i + k)
        ui <- M.unsafeRead im (i + k)
        pr <- M.unsafeRead re (i + k + half)
        qi <- M.unsafeRead im (i + k + half)
        let vr = pr * cr - qi * ci
            vi = pr * ci + qi * cr
        M.unsafeWrite re (i + k) (ur + vr)
        M.unsafeWrite im (i + k) (ui + vi)
        M.unsafeWrite re (i + k + half) (ur - vr)
        M.unsafeWrite im (i + k + half) (ui - vi)
        fly half wr wi i (k + 1) (cr * wr - ci * wi) (cr * wi + ci * wr)
  reorder 1 0
  stage 2
  (,) <$> U.unsafeFreeze re <*> U.unsafeFreeze im

hannWin :: Int -> U.Vector Double
hannWin n = U.generate n (\i -> 0.5 - 0.5 * cos ((2 * pi * i2d i) / i2d n))

-- 1 区間（x の start から nseg 点）の片側パワースペクトル密度 [単位²/Hz]。全部の周波数で足して df をかけると、区間の 2 乗平均（窓の重みつき）
segPsd :: Vec -> Int -> Int -> Bool -> Vec
segPsd x start nseg useHann = U.generate (h + 1) (\k -> (if k == 0 || k == h then 1 else 2) * (sq (U.unsafeIndex re k) + sq (U.unsafeIndex im k)) / (ws * fsHz))
  where
    h = nseg `div` 2
    seg = U.generate nseg (\i -> ix x (start + i))
    win = hannWin nseg
    ws = if useHann then vecDot win win else i2d nseg
    (re, im) = fft (if useHann then U.zipWith (*) seg win else seg) (U.replicate nseg 0)

-- ---- 合成の脳波：リズム = 白色ノイズを共振するバイカッド（帯域通過）に通したもの。背景 = 1/f に近いノイズ（本物の記録は使わない。単位は µV）
bandNames :: [String]                         -- δ θ α β γ（画面は ASCII だけなので英語で書く）
bandNames = ["delta", "theta", "alpha", "beta", "gamma"]

bandLo, bandHi, bandF0, bandQ :: [Double]
bandLo = [0.5, 4, 8, 13, 30]                  -- 帯域の境目 [Hz]（教科書によって少しちがう）
bandHi = [4, 8, 13, 30, 45]
bandF0 = [2, 6, 10, 20, 38]                   -- 各リズムの中心の周波数
bandQ = [1.5, 4, 6, 4, 6]                     -- ★ 各リズムの鋭さ Q

bandCol :: Int -> RGB
bandCol b = at' [(122, 150, 255), (104, 204, 222), (178, 160, 255), (255, 160, 88), (255, 118, 160)] b (110, 114, 150)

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

-- 何倍かして足し合わせる（列の長さは同じ）
mixV :: Int -> [(Double, Vec)] -> Vec
mixV n = foldl' (\s (k, v) -> U.zipWith (\a b -> a + k * b) s v) (U.replicate n 0)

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

noteS :: Float -> String -> Float -> Float -> RGB -> Picture -- 大きさ sz の文字
noteS sz s x y c = say s x y sz (col c)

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

-- 横棒：左上 (x, y)、長さ w、高さ h のうち、割合 frac だけ塗る
barH :: RGB -> Float -> Float -> Float -> Float -> Double -> Picture
barH c x y w h frac = Pictures [Color (col lineC) (rectTL x y w h), Color (col c) (rectTL x y (w * d2f (clampv frac 0 1)) h)]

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
