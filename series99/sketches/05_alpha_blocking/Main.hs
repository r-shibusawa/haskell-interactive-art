-- ============================================
-- 05 目を開けると α が弱まる ─ 目を閉じて安静にしていると、頭のうしろ（後頭部の電極 O1・O2）に α 波（約 10 Hz）が強く出る。
-- 目を開けると α は弱まる（α ブロッキング。消えてしまうわけではない）。ベルガーが脳波を見つけたときに気づいた現象。
-- ここでは「目の状態で後頭部の α の量が約 40 µV ↔ 約 10 µV に、時定数 0.5 秒でなめらかに変わる」という模型を動かす。
-- 前頭部（Fz）の α はもともと小さく、変わり方も小さい。下のグラフは、約 1 秒ごとの α パワーの時間変化。
-- スペース 目を開ける／閉じる　A 自動で 6 秒ごとに切りかえ　↑↓ 表示の感度　R 最初から　S 画面を保存（SVG）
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

aClosed, aOpen, fClosed, fOpen, tauSec, betaUv, bgUv :: Double
aClosed = 40                                  -- ★ 後頭部の α の量 [µV]（目を閉じたとき）
aOpen = 10                                    -- ★ 後頭部の α の量 [µV]（目を開けたとき）
fClosed = 9                                   -- ★ 前頭部の α の量 [µV]（閉じたとき）
fOpen = 6                                     -- ★ 前頭部の α の量 [µV]（開けたとき）
tauSec = 0.5                                  -- ★ 切りかわりの時定数 [秒]
betaUv = 10                                   -- β の量 [µV]（目の状態で変えない）
bgUv = 6                                      -- 背景ノイズ [µV]

nWin, nBuf :: Int
nWin = 256                                    -- α パワーをはかる区間（256 点 = 約 1 秒）
nBuf = 2048

-- ---- 模型：3 つの電極（O1・O2・Fz）。α は「2 回つづけて帯域通過」した鋭いリズム（β の帯域へのもれを小さくするため）
data Model = Model { mCom :: !Sharp, mOwn :: ![Sharp], mBet :: ![Rhythm], mBg :: ![Pink], mLev :: !Double }

modelNew :: Model
modelNew = Model s [s, s, s] (replicate 3 (bandRhythm 3)) (replicate 3 pinkNew) 1
  where s = alphaGen

alphaGen :: Sharp
alphaGen = sharpNew 6

-- 目の状態 0〜1 を、時定数 tauSec の 1 次おくれでなめらかに（1 点ごとの値）
levels :: Bool -> Int -> Double -> Vec
levels closed n lev = U.postscanl' (\l _ -> l + ((if closed then 1 else 0) - l) * (1 - exp (-1 / (fsHz * tauSec)))) lev (U.replicate n ())

-- n 点進める → O1, O2, Fz の電位 [µV]。乱数は 1 点ごとに 共通の α → 電極ごとの α・β・背景 の 10 個
modelRun :: Bool -> Int -> Model -> R ([Vec], Model)
modelRun closed n m = do
  white <- noises 10 n
  let lev = levels closed n (mLev m)
      (com, !com') = sharpRun (mCom m) (white 0)
      (own, own') = unzip [ sharpRun g (white (1 + 3 * c)) | (c, g) <- zip [0 ..] (mOwn m) ]
      (bet, bet') = unzip [ rhythmRun g (white (2 + 3 * c)) | (c, g) <- zip [0 ..] (mBet m) ]
      (bg, bg') = unzip [ pinkRun g (white (3 + 3 * c)) | (c, g) <- zip [0 ..] (mBg m) ]
      -- 後頭部の 2 つは、共通の α を多くふくむ（左右でよく似た波になる）
      alphaOf c o | c < (2 :: Int) = U.zipWith3 (\l a b -> (aOpen + (aClosed - aOpen) * l) * (0.8 * a + 0.6 * b)) lev com o
                  | otherwise = U.zipWith (\l b -> (fOpen + (fClosed - fOpen) * l) * b) lev o
      out = [ U.zipWith3 (\a b p -> a + betaUv * b + bgUv * p) (alphaOf c o) b1 p1 | (c, (o, b1, p1)) <- zip [0 ..] (zip3 own bet bg) ]
  pure (out, Model com' (forceList own') (forceList bet') (forceList bg') (if n > 0 then U.last lev else mLev m))

alphaPower :: Vec -> Double                   -- 1 区間の α パワー [µV²]
alphaPower x = psdBand (segPsd x 0 nWin True) nWin 8 13

-- 区間ごとの記録：3 つの電極の α パワーと、目を閉じていたか
data Bin = Bin { bPow :: !Vec, bClosed :: !Bool }

data World = World { wClosed, wAuto :: !Bool, wPp, wAcc :: !Double, wT :: !Int, wRng :: !Word32, wModel :: !Model, wBufs :: ![Vec], wHist :: ![Bin] }

reset :: Double -> World
reset pp = advance nBuf (World True False pp 0 0 (seedOf 505) modelNew (replicate 3 (U.replicate nBuf 0)) [])

world0 :: World
world0 = reset 2.2

main :: IO ()
main = runSketch (sketch "99-05 Alpha blocking" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure world0
  , skStep  = \_ dt w -> let (n, acc) = ticksOf fsHz (wAcc w) dt in pure (advance n w { wAcc = acc })
  , skDraw  = draw
  , skEvent = event }

-- n 点進める。区間の切れ目（256 点）と、自動の切りかえ（6 秒）のところで分けて計算する
advance :: Int -> World -> World
advance n w0
  | n <= 0 = w0
  | otherwise = advance (n - m) w { wRng = rng', wModel = model', wT = t', wBufs = bufs', wHist = if t' `mod` nWin == 0 then forceList (drop (length hist - 40) hist) else wHist w }
  where
    t = wT w0
    flipEvery = 6 * 250
    w = if wAuto w0 && t > 0 && t `mod` flipEvery == 0 then w0 { wClosed = not (wClosed w0) } else w0
    m = minimum [n, nWin - t `mod` nWin, flipEvery - t `mod` flipEvery]
    t' = t + m
    ((vs, !model'), rng') = runSeed (wRng w) (modelRun (wClosed w) m (wModel w))
    bufs' = forceList (zipWith slide (wBufs w) vs)
    hist = wHist w ++ [Bin (U.fromList [ alphaPower (U.drop (nBuf - nWin) b) | b <- bufs' ]) (wClosed w)]

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Alpha weakens when the eyes open (a model of alpha blocking)"
      ("Space: open / close the eyes   A: switch every 6 s (" ++ (if wAuto w then "on" else "off") ++ ")   up/down: sensitivity   R: restart   S: save")
  -- 左上：顔（目の状態）
  , Color (col dimC) (Pictures [arcAt 2 fx fy 130 150 0 (2 * pi), arcAt 2 fx (fy + 30) 36 14 (0.15 * pi) (0.85 * pi)])
  , Pictures (map eye [-28, 28])
  , sayC (if closed then "eyes closed" else "eyes open") fx (fy + 108) 17 (col (if closed then lavC else orangeC))
  , sayC "(model)" fx (fy + 130) 14 (col dimC)
  -- 右上：3 つの電極の波形（いちばん新しい 6 秒）
  , Pictures [ row nm place c y b | (nm, place, c, y, b) <- [ (nm, pl, c, 150 + 78 * i2f k, b) | (k, (nm, pl, c), b) <- zip3 [0 :: Int ..] chans (wBufs w) ] ]
  , scaleBar (tx + 6) 384 50 (wPp w) 1 (tw / 6)
  , note ("6 s shown. Alpha at the back now: " ++ fmtN (aOpen + (aClosed - aOpen) * lev) 0 ++ " uV (follows the eyes, time constant " ++ showNum tauSec ++ " s)") (tx + 180) 384 dimC
  -- 下：α パワーの時間変化（約 1 秒ごと）
  , plotAxes g "time (1 step = about 1 s, newest at the right)" "alpha power [uV^2] (8-13 Hz, every 256 points)" [] [0, gy1 g / 2, gy1 g]
  , Pictures [ Color (if bClosed h then colA 28 lavC else colA 34 orangeC) (rectTL (gx g + (off + i) * bw) (gy g + 1) bw (gh g - 2)) | (i, h) <- zip [0 ..] (wHist w) ]
  , Pictures [ Color (col c) (polyline (if k < 2 then 2.5 else 1.6) [ (gx g + (off + i + 0.5) * bw, gY g (ix (bPow h) k)) | (i, h) <- zip [0 ..] (wHist w) ]) | (k, c) <- [(2, tealC), (1, paleC), (0, lavC)] ]
  , legend lx (gy g + 14) [(lavC, "O1 (back, left)"), (paleC, "O2 (back, right)"), (tealC, "Fz (front)")]
  , Color (colA 70 lavC) (rectTL lx (gy g + 76) 18 12), Color (colA 80 orangeC) (rectTL lx (gy g + 96) 18 12)
  , note "eyes closed" (lx + 26) (gy g + 87) inkC, note "eyes open" (lx + 26) (gy g + 107) inkC
  , note "mean alpha power at O1" lx (gy g + 146) inkC
  , note ("closed: " ++ avgText mc) lx (gy g + 168) lavC
  , note ("open:   " ++ avgText mo) lx (gy g + 190) orangeC
  , note (if null mc || null mo then "(Space: switch to see the ratio)" else "ratio: about " ++ fmtN (meanOf mc / max 1e-9 (meanOf mo)) 1) lx (gy g + 212) inkC
  , note "a synthetic model" lx (gy g + 244) dimC
  , drawSelfTest env selfTest ]
  where
    closed = wClosed w
    fx = 120
    fy = 215
    lev = mLev (wModel w)
    op = d2f (1 - lev)
    eye sx = Pictures [ Color (col inkC) (arcAt 2 (fx + sx) (fy - 12) 30 (3 + 15 * op) 0 (2 * pi)), if op > 0.4 then Color (col tealC) (circleAt (fx + sx) (fy - 12) 9) else Blank ]
    chans = [("O1", "back", lavC), ("O2", "back", lavC), ("Fz", "front", tealC)]
    tx = 300
    tw = envW env - tx - 60
    row nm place c y b = Pictures [ noteS 17 nm (tx - 70) (y - 2) c, note place (tx - 70) (y + 18) dimC, baseLine tx y tw, traceRow b tx y tw (wPp w) c 1.4 (nBuf - 1500) 1500 ]
    paleC = (226, 214, 255)
    top = maximum (200 : [ max (ix (bPow h) 0) (ix (bPow h) 1) | h <- wHist w ])
    g = graph 80 450 (min 820 (envW env - 460)) 250 0 40 0 (i2d (ceilI (top / 500)) * 500)
    bw = gw g / 40
    off = 40 - i2f (length (wHist w))
    lx = gx g + gw g + 40
    mc = [ ix (bPow h) 0 | h <- wHist w, bClosed h ]
    mo = [ ix (bPow h) 0 | h <- wHist w, not (bClosed h) ]
    avgText vs = if null vs then "-" else fmtN (meanOf vs) 0 ++ " uV^2"

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just (KC ' ') -> pure w { wClosed = not (wClosed w) }
  Just (KC 'a') -> pure w { wAuto = not (wAuto w) }
  Just KU -> pure w { wPp = max 1 (wPp w - 0.3) }
  Just KD -> pure w { wPp = min 4 (wPp w + 0.3) }
  Just (KC 'r') -> pure (reset (wPp w))
  Just (KC 's') -> saveSvg "alpha_blocking" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. スペースで目を開けよう。O1・O2 の波形は何秒くらいで変わる？ α パワーのグラフでは何目もりおくれて見える？
-- 2. 後頭部（O1・O2）と前頭部（Fz）で、変わり方はどうちがう？
-- 3. O1 と O2 の波形はよく似ている。なぜ？（下の modelRun の「共通の α」を見よう）
-- 4. ★ tauSec を 3 にすると？ ★ aOpen を 30 にすると、切りかえをグラフから読み取れる？

-- ---- 自己テスト（合成した信号だけを使う）
selfTest :: [(String, Bool)]
selfTest =
  [ ("模型の後頭部の α パワー：目を閉じたとき（" ++ fmtN ac 0 ++ " µV²）は、開けたとき（" ++ fmtN ao 0 ++ " µV²）の 2 倍より大きい", ac > 2 * ao && ao > 10)
  , ("開けても α は 0 にはならない（開けたときの α の山は " ++ fmtN pk 1 ++ " Hz で、8〜13 Hz の中）", pk > 8 && pk < 13)
  , ("β のパワー（α のすそを避けて 15〜30 Hz）は目の状態でほとんど変わらない（" ++ fmtN bc 0 ++ " と " ++ fmtN bo 0 ++ " µV²、±25 % 以内）", bo > 10 && abs (bc / bo - 1) < 0.25)
  , ("前頭部の α の変わり方（" ++ fmtN (fc / fo) 1 ++ " 倍）は、後頭部（" ++ fmtN (ac / ao) 1 ++ " 倍）より小さい", fc / fo < 0.5 * (ac / ao) && fc / fo > 1)
  , ("後頭部の左右（O1 と O2）は共通の α をふくむので似ている（相関 " ++ fmtN r01 2 ++ " > 0.4）、前頭部とは似ていない（" ++ fmtN r02 2 ++ "）", r01 > 0.4 && abs r02 < 0.15)
  , ("切りかえはなめらか：目の状態の量は毎回へり、時定数 " ++ showNum tauSec ++ " 秒後に 1/e = 0.368（" ++ fmtN atTau 3 ++ "、±0.005）", U.and (U.zipWith (<) (U.drop 1 levs) levs) && near atTau (exp (-1)) 0.005)
  , ("同じ種なら同じ波形（1e-6 に丸めたハッシュが一致）、ちがう種ならちがう", mk 5 == mk 5 && mk 5 /= mk 6) ]
  where
    n = 60 * 250
    record closed m = do                      -- 3 秒捨ててから 60 秒
      (vs, m') <- modelRun closed (n + 750) m
      pure (map (U.drop 750) vs, m')
    (rc, ro) = withSeed 55 $ do
      (a, m1) <- record True modelNew
      (b, _) <- record False m1
      pure (a, b)
    spec rs c = welchPsd (at' rs c U.empty) 512
    band p = psdBand p 512
    (ac, ao) = (band (spec rc 0) 8 13, band (spec ro 0) 8 13)
    pk = psdPeak (spec ro 0) 512 4 30
    (bc, bo) = (band (spec rc 0) 15 30, band (spec ro 0) 15 30)
    (fc, fo) = (band (spec rc 2) 8 13, band (spec ro 2) 8 13)
    corr c = corrOf (at' rc 0 U.empty) (at' rc c U.empty)
    (r01, r02) = (corr 1, corr 2)
    levs = levels False 750 1
    atTau = ix levs (round (tauSec * fsHz) - 1)
    mk s = intHash [withSeed s (do { (a, m) <- modelRun True 150 modelNew; (b, _) <- modelRun False 150 m; pure (headOr U.empty a U.++ headOr U.empty b) })]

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

tealC :: RGB
tealC = (104, 204, 222)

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

ceilI :: Double -> Int
ceilI v = ceiling (clampv v (-1e15) 1e15)

-- JavaScript の Math.round（.5 は大きいほうへ）
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else foldl' (+) 0 xs / i2d (length xs)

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

runSeed :: Word32 -> R a -> (a, Word32)       -- 状態 s から続けて引き、結果と次の状態
runSeed s m = runR m s

-- 1 点ごとに正規乱数を m 個ずつ引く、を n 点ぶん。結果は「j 番目（0〜m−1）の乱数だけを集めた列」を返す関数
-- （p5.js 版の「1 点ごとに決まった順番で引く」と同じ列になる）
noises :: Int -> Int -> R (Int -> Vec)
noises m n = R (\s -> (\j -> U.generate n (\i -> gaussAt s (m * i + j)), s + 2 * fromIntegral (m * n) * rngStep))

-- ---- 統計の小さな道具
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

-- 長い記録を nseg 点の区間（半分ずつ重ねる）に分け、スペクトルを平均する（ウェルチ法）。k 番目は周波数 k·fs/nseg
welchPsd :: Vec -> Int -> Vec
welchPsd x nseg = if null segs then U.replicate (h + 1) 0 else U.map (/ i2d (length segs)) (foldl' (U.zipWith (+)) (U.replicate (h + 1) 0) segs)
  where
    h = nseg `div` 2
    segs = [ segPsd x s nseg True | s <- takeWhile (\s -> s + nseg <= U.length x) [0, h ..] ]

-- f1 ≤ f < f2 の帯域のパワー [単位²]（密度 × 周波数の刻み df の和）
psdBand :: Vec -> Int -> Double -> Double -> Double
psdBand p nseg f1 f2 = U.ifoldl' (\s k v -> let f = i2d k * df in if f >= f1 && f < f2 then s + v * df else s) 0 p
  where df = fsHz / i2d nseg

-- f1〜f2 でいちばん強い周波数 [Hz]
psdPeak :: Vec -> Int -> Double -> Double -> Double
psdPeak p nseg f1 f2 = i2d (fst (U.ifoldl' pick (-1, 0) p)) * df
  where
    df = fsHz / i2d nseg
    pick (b, best) k v = let f = i2d k * df in if f >= f1 && f <= f2 && (b < 0 || v > best) then (k, v) else (b, best)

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

data Sharp = Sharp !Bq !Bq !Double            -- 鋭い α：帯域通過（10 Hz）を 2 回。帯域の外へのもれが小さい

sharpNew :: Double -> Sharp                   -- 出力の RMS が 1 になるように大きさを決める
sharpNew q = Sharp f f (1 / vecNorm (fst (bqRun f (fst (bqRun f (impulse 8000))))))
  where f = bqMake BP 10 q

sharpRun :: Sharp -> Vec -> (Vec, Sharp)
sharpRun (Sharp f1 f2 g) w =
  let (y1, !f1') = bqRun f1 w
      (y2, !f2') = bqRun f2 y1
  in (U.map (* g) y2, Sharp f1' f2' g)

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

legend :: Float -> Float -> [(RGB, String)] -> Picture   -- 凡例：[(色, 名前)]
legend x y items = Pictures
  [ Pictures [Color (col c) (lineW 3 (x, yy) (x + 18, yy)), say s (x + 26) (yy + 5) 14 (col inkC)]
  | (k, (c, s)) <- zip [0 ..] items, let yy = y + 20 * i2f k ]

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

circleAt :: Float -> Float -> Float -> Picture -- 中心 (x, y)、直径 d の円
circleAt x y d = Translate x y (disc (max 0 d / 2))

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

-- 円弧（中心 (x, y)、幅 w、高さ h のだ円の、角 a0〜a1。p5.js の arc と同じ向き）
arcAt :: Float -> Float -> Float -> Float -> Float -> Float -> Float -> Picture
arcAt sw x y w h a0 a1 = polyline sw [ (x + w / 2 * cos t, y + h / 2 * sin t) | k <- [0 .. 40 :: Int], let t = a0 + (a1 - a0) * i2f k / 40 ]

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
