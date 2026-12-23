-- ============================================
-- 02 基準電極の選び方 ─ 電位は「どこか 1 点との差」としてしか測れない。脳波計の 1 本の波形は、いつも「2 つの場所の差」。
-- 同じ脳波でも、(1) 左の耳たぶ A1 を基準にする　(2) となりの電極との差をとる（双極導出）　(3) 全部の電極の平均を基準にする
-- で、波形の見え方が大きく変わる。電極の名前は国際 10–20 法（F 前頭・C 中心・P 頭頂・O 後頭・T 側頭、奇数 = 左、偶数 = 右、z = まん中）。
-- 模型：後頭の α、前頭の β、左の側頭（A1 のすぐ近く）の θ の 3 つの源。A1 基準では、耳の近くの θ が全部の波形に入りこむ
-- 1 耳（A1）基準　2 双極（たての列）　3 平均基準　スペース 止める　N 新しい種　R 最初から
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl')
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Int (Int32)
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

-- 源：位置 [m]、向き、リズムの帯域の番号、いちばん強い電極での大きさ [µV]
data Src = Src { sPos, sDir :: !P3, sBand :: !Int, sUv :: !Double }

sources :: [Src]                              -- ★ 3 つの源：後頭の α、前頭の β、左側頭の θ
sources = [ Src (0, -0.055, 0.012) (0, -1, 0.1) 2 30, Src (0, 0.055, 0.015) (0, 1, 0.15) 3 10, Src (-0.06, 0, -0.01) (-1, 0, 0) 1 25 ]

noiseUv :: Double                             -- ★ 電極ごとのノイズ [µV]
noiseUv = 1.5

ears :: [P3]                                  -- ★ 耳たぶ A1（左）・A2（右）の位置 [m]
ears = [(-0.085, 0, -0.03), (0.085, 0, -0.03)]

chains :: [[String]]                          -- たての列（左・右）
chains = [["Fp1", "F3", "C3", "P3", "O1"], ["Fp2", "F4", "C4", "P4", "O2"]]

nCh, nBuf :: Int
nCh = 21                                      -- 19 個 + 耳 2 個
nBuf = 1000                                   -- 画面に出す長さ（4 秒）

data Montage = Ear | Bipolar | Average deriving Eq

data World = World { wMon :: !Montage, wRun :: !Bool, wSeed :: !Int, wAcc :: !Double, wRng :: !Word32, wGens :: ![Rhythm], wBufs :: ![Vec] }

reset :: Montage -> Bool -> Int -> World
reset mon run seed = advance nBuf (World mon run seed 0 (seedOf (990 + seed)) (map (bandRhythm . sBand) sources) (replicate nCh (U.replicate nBuf 0)))

world0 :: World
world0 = reset Ear True 1

main :: IO ()
main = runSketch (sketch "99-02 Reference and montage" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure world0
  , skStep  = \_ dt w -> let (n, acc) = ticksOf fsHz (wAcc w) dt in pure (if wRun w then advance n w { wAcc = acc } else w)
  , skDraw  = draw
  , skEvent = event }

-- lead の i 行 k 列 = 源 k が大きさ 1 のときの電極 i の電位（いちばん強い電極で sUv になるようにそろえる）
lead :: [[Double]]
lead = [ [ at' c i 0 | c <- cols ] | i <- [0 .. nCh - 1] ]
  where
    cols = map column sources
    column s = let vs = [ dipoleUv (sDir s) (sPos s) e | e <- map ePos e1020 ++ ears ]
                   mx = foldl' max 0 (map abs (take 19 vs))
               in [ (v / mx) * sUv s | v <- vs ]

leadOf :: Int -> Int -> Double
leadOf i k = at' (at' lead i []) k 0

-- n 点ぶん：21 個の電極の「本当の電位」（無限に遠い点との差。直接は測れない）。乱数は 1 点ごとに 源 3 つ → 電極 21 個 の順
sampleAll :: [Rhythm] -> Int -> R ([Vec], [Rhythm])
sampleAll gens n = do
  white <- noises (3 + nCh) n
  let (s, gens') = unzip (zipWith rhythmRun gens (map white [0 .. 2]))
  pure ([ mixV n (zip row s ++ [(noiseUv, white (3 + i))]) | (i, row) <- zip [0 ..] lead ], gens')

advance :: Int -> World -> World
advance n w = w { wRng = rng', wGens = forceList gens', wBufs = forceList (zipWith slide (wBufs w) vs) }
  where ((vs, gens'), rng') = runSeed (wRng w) (sampleAll (wGens w) n)

-- ---- 導出（どれも足し算と引き算だけ = 線形の計算）。v は 1 時刻の電位の列
refToA1, refToAvg :: Vec -> Vec
refToA1 v = U.map (subtract (ix v 19)) (U.take 19 v)                                                  -- 耳基準：電極 − A1
refToAvg v = let m = U.foldl' (\s x -> s + x / 19) 0 (U.take 19 v) in U.map (subtract m) (U.take 19 v)   -- 平均基準

bipolarOf :: Vec -> [String] -> Vec           -- となりとの差
bipolarOf v names = U.fromList (zipWith (\a b -> ix v (eIndex a) - ix v (eIndex b)) names (drop 1 names))

-- 今の導出での行：(名前, プラス側の電極, マイナス側の電極（−1 = 耳、−2 = 平均）)
rowsNow :: Montage -> [(String, Int, Int)]
rowsNow mon = concatMap one chains
  where one c = case mon of
          Bipolar -> [ (a ++ " - " ++ b, eIndex a, eIndex b) | (a, b) <- zip c (drop 1 c) ]
          Ear -> [ (nm ++ " - A1", eIndex nm, -1) | nm <- c ]
          Average -> [ (nm ++ " - mean", eIndex nm, -2) | nm <- c ]

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Choosing the reference: the same EEG looks different"
      "1: ear (A1) reference   2: bipolar (front-back chains)   3: average reference   Space: stop   N: new seed   R: restart"
  -- 左：頭の図（上が鼻）と 10–20 法の電極
  , headOutline cx cy rr
  , if mon == Bipolar then Color (col orangeC) (Pictures [ lineW 3 (posOf a) (posOf b) | (_, a, b) <- rows ]) else Blank
  , Pictures (zipWith srcMark [0 ..] sources)
  , Pictures (map elec [0 .. nCh - 1])
  , noteS 15 title 30 ty orangeC
  , notes 30 (ty + 24) 20 inkC why
  , notes 30 (ty + 72) 20 dimC
      [ "F frontal, C central, P parietal, O occipital,", "T temporal, Fp frontal pole, A earlobe", "odd = left, even = right, z = midline"
      , "(T3 T4 T5 T6 are also called T7 T8 P7 P8)", "coloured discs = the 3 sources (model)" ]
  -- 右：波形（4 秒）
  , Pictures (zipWith trace [0 ..] rows)
  , note "upper half = left chain, lower half = right" x0 118 dimC
  , scaleBar (x0 + tw - 170) 120 50 uvpp 1 (tw / 4)
  , if wRun w then Blank else note "stopped" x0 (envH env - 20) dimC
  , drawSelfTest env selfTest ]
  where
    mon = wMon w
    rows = rowsNow mon
    buf i = at' (wBufs w) i U.empty
    avg = U.map (/ 19) (foldl' (U.zipWith (+)) (U.replicate nBuf 0) (take 19 (wBufs w)))
    cur i = ix (buf i) (nBuf - 1) - (case mon of { Ear -> ix (buf 19) (nBuf - 1); Average -> ix avg (nBuf - 1); Bipolar -> 0 })
    cx = 235
    cy = 350
    rr = 170
    flat = map eFlat e1020 ++ [(-1.13, 0), (1.13, 0)]
    posOf i = let (a, b) = at' flat i (0, 0) in (cx + d2f a * rr, cy - d2f b * rr)
    srcMark k s =
      let (sx, sy, _) = sPos s
          x = cx + d2f (sx / headR) * rr * 0.9
          y = cy - d2f (sy / headR) * rr * 0.9
          c = bandCol (sBand s)
      in Pictures [ Color (colA 70 c) (circleAt x y 46), sayC (at' bandNames (sBand s) "") x (y + (if k == (1 :: Int) then -27 else 36)) 14 (col c) ]
    elec i =
      let (x, y) = posOf i
          isRef = mon == Ear && i == 19
          used = or [ a == i || b == i | (_, a, b) <- rows ]
          inside = if i < 19 && mon /= Bipolar then divColor (cur i / 40) else panelC
      in Pictures [ dotRing (if isRef then 3 else 1.5) (if isRef then orangeC else if used then inkC else lineC) inside x y 32
                  , sayC (at' ([ nm | (nm, _, _) <- e1020 ] ++ ["A1", "A2"]) i "") x (y + 5) 14 (col (if isRef then orangeC else inkC)) ]
    ty = cy + rr + 42
    (title, why) = case mon of
      Ear -> ("ear reference: difference from A1", ["A theta source sits right next to A1 ->", "upside-down theta leaks into every trace"])
      Bipolar -> ("bipolar: neighbours (orange lines)", ["Only local differences: widespread parts", "vanish, changes in place stand out"])
      Average -> ("average reference: minus the mean of 19", ["No special place is the reference.", "The 19 traces add up to exactly 0"])
    x0 = 610
    tw = max 300 (envW env - x0 - 40)
    uvpp = 2.4
    half = length rows `div` 2
    dy = min 60 ((envH env - 210) / i2f (max 1 (length rows)))
    trace j (nm, a, b) =
      let y = 165 + i2f j * dy + (if j >= half then 14 else 0)
          other | b >= 0 = buf b
                | b == -1 = buf 19
                | otherwise = avg
      in Pictures [ sayR nm (x0 - 12) (y + 5) 14 (col inkC), baseLine x0 y tw
                  , traceRow (U.zipWith (-) (buf a) other) x0 y tw uvpp (if j < half then lavC else tealC) 1.3 0 nBuf ]

event :: Env -> Event -> World -> IO World
event _ ev w = pure $ case keyOf ev of
  Just (KC '1') -> w { wMon = Ear }
  Just (KC '2') -> w { wMon = Bipolar }
  Just (KC '3') -> w { wMon = Average }
  Just (KC ' ') -> w { wRun = not (wRun w) }
  Just (KC 'n') -> reset (wMon w) (wRun w) (wSeed w + 1)
  Just (KC 'r') -> world0
  _ -> w

-- ---------- やってみよう ----------
-- 1. 1（耳基準）と 3（平均基準）をくらべよう。後頭（O1・O2）の α は、どちらが見やすい？ θ はどこに見える？
-- 2. 2（双極）で、α がいちばん大きく出るのはどの組？ となり合う 2 つの行で、波が逆さまになるところはある？
-- 3. ★ sources の θ の位置を右（x を +0.06）にすると、A1 基準の波形はどう変わる？
-- 4. ★ ears を使って「両耳の平均」を基準にするには、refToA1 をどう書きかえる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("平均基準：19 本を足すと、どの時刻でも 0（いちばん大きいずれ " ++ toExpN 1 worst ++ " µV < 1e-9）", worst < 1e-9 && length recs == 2000)
  , ("双極導出：たての列の 4 本を足すと、両はしの差 Fp1 − O1 になる（ずれ < 1e-9 µV）", tele < 1e-9 && U.length (bipolarOf rec0 leftC) == 4)
  , ("平均基準と双極導出の波形は、もとの記録の基準（A1 でも Cz でも）によらない（ずれ < 1e-9 µV）", indep < 1e-9)
  , ("10–20 法の 19 個：名前が重ならず、奇数は左・偶数は右・z はまん中、左右は鏡の位置", uniq && all rule e1020 && all mirror [("Fp1", "Fp2"), ("F3", "F4"), ("C3", "C4"), ("T5", "T6"), ("O1", "O2")])
  , ("耳の近くの θ は、A1 基準だと遠い O2 にも入りこむ（θ の混ざり方：A1 基準 " ++ fmtN viaEar 1 ++ " µV、平均基準 " ++ fmtN viaAvg 1 ++ " µV、3 倍以上）", viaEar > 3 * viaAvg && viaEar > 5)
  , ("後頭の α は O1 で大きく、Fp1 で小さい（" ++ fmtN aO1 1 ++ " と " ++ fmtN aFp1 1 ++ " µV）", aO1 > 4 * aFp1)
  , ("同じ種なら同じ記録（1e-6 に丸めたハッシュが一致）、ちがう種ならちがう", mk 3 == mk 3 && mk 3 /= mk 4) ]
  where
    gens0 = map (bandRhythm . sBand) sources
    byTime n s = let chs = V.fromList (withSeed s (fmap fst (sampleAll gens0 n))) in [ U.generate nCh (\i -> ix (chs V.! i) t) | t <- [0 .. n - 1] ]
    recs = byTime 2000 31
    rec0 = headOr U.empty recs
    leftC = headOr [] chains
    rightC = lastOr [] chains
    worst = maximum (0 : [ abs (U.foldl' (+) 0 (refToAvg v)) | v <- recs ])
    tele = maximum (0 : [ abs (U.foldl' (+) 0 (bipolarOf v c) - (ix v (eIndex (headOr "" c)) - ix v (eIndex (lastOr "" c)))) | v <- recs, c <- chains ])
    gap p q = U.foldl' max 0 (U.map abs (U.zipWith (-) p q))
    indep = maximum (0 : concat [ [gap p q, gap p r, gap (bipolarOf a1 rightC) (bipolarOf v rightC)] | v <- take 200 recs
                                , let { a1 = refToA1 v; cz = U.map (subtract (ix v (eIndex "Cz"))) (U.take 19 v); p = refToAvg a1; q = refToAvg cz; r = refToAvg v } ])
    names = [ nm | (nm, _, _) <- e1020 ]
    uniq = length e1020 == 19 && and [ eIndex nm == i | (i, nm) <- zip [0 ..] names ]
    rule (nm, _, az) = case lastOr ' ' nm of
      'z' -> az == 0 || az == 180
      c -> odd (fromEnum c - fromEnum '0') == (az < 0)
    mirror (p, q) = let { pos nm = ePos (at' e1020 (eIndex nm) ("", 0, 0)); (ax, ay, az) = pos p; (bx, by, bz) = pos q } in near ax (negate bx) 1e-12 && near ay by 1e-12 && near az bz 1e-12
    o2 = eIndex "O2"
    m = sum' [ leadOf i 2 / 19 | i <- [0 .. 18] ]
    viaEar = abs (leadOf o2 2 - leadOf 19 2)
    viaAvg = abs (leadOf o2 2 - m)
    aO1 = abs (leadOf (eIndex "O1") 0)
    aFp1 = abs (leadOf (eIndex "Fp1") 0)
    mk s = intHash (byTime 50 s)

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

-- 仮数と指数で書く（例 6.7e-9。JavaScript の v.toExponential(d)）
toExpN :: Int -> Double -> String
toExpN d v
  | not (isFin v) || v == 0 = fmtN v d
  | otherwise = (if v < 0 then "-" else "") ++ take 1 ds ++ (if d > 0 then "." ++ drop 1 ds else "") ++ "e" ++ (if e >= 0 then "+" else "-") ++ show (abs e)
  where
    (n, e) = digitsOf (d + 1) v
    ds = show n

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

sum' :: [Double] -> Double                    -- 前から順に足す
sum' = foldl' (+) 0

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

-- 何倍かして足し合わせる（列の長さは同じ）
mixV :: Int -> [(Double, Vec)] -> Vec
mixV n = foldl' (\s (k, v) -> U.zipWith (\a b -> a + k * b) s v) (U.replicate n 0)

-- ---- 頭のモデル：頭を「均一な導体が無限に広がったもの」とみなした簡単なモデル（頭蓋骨や空気との境目は無視）
sigmaS, headR :: Double
sigmaS = 0.33                                 -- 導電率 σ [S/m]（脳の組織のおおよその値）
headR = 0.09                                  -- 頭の半径 [m]（9 cm の球とみなす）

type P3 = (Double, Double, Double)            -- 位置や向き（x = 右、y = 前、z = 上）

-- 電流双極子 p [nA·m]（位置 s [m]）が点 e につくる電位 [µV]：V = p·(e − s) / (4πσ |e − s|³)
dipoleUv :: P3 -> P3 -> P3 -> Double
dipoleUv (px, py, pz) (sx, sy, sz) (ex, ey, ez) = ((px * dx + py * dy + pz * dz) * 1e-3) / (4 * pi * sigmaS * r * r * r)   -- 1 nA·m = 1e-9 A·m、1 V = 1e6 µV
  where
    dx = ex - sx
    dy = ey - sy
    dz = ez - sz
    r = sqrt (max (dx * dx + dy * dy + dz * dz) 1e-8)

-- 国際 10–20 法の 19 個の電極（おおよその位置）：(名前, 頭のてっぺん Cz からの角度°, 向き°（0 = 前、+ = 右）)
e1020 :: [(String, Double, Double)]
e1020 = [ ("Fp1", 90, -18), ("Fp2", 90, 18), ("F7", 90, -54), ("F3", 62, -40), ("Fz", 45, 0), ("F4", 62, 40), ("F8", 90, 54)
        , ("T3", 90, -90), ("C3", 45, -90), ("Cz", 0, 0), ("C4", 45, 90), ("T4", 90, 90)
        , ("T5", 90, -126), ("P3", 62, -140), ("Pz", 45, 180), ("P4", 62, 140), ("T6", 90, 126), ("O1", 90, -162), ("O2", 90, 162) ]

ePos :: (String, Double, Double) -> P3        -- 電極の 3 次元の位置 [m]
ePos (_, th0, az0) = (headR * sin th * sin az, headR * sin th * cos az, headR * cos th)
  where th = (th0 * pi) / 180
        az = (az0 * pi) / 180

eFlat :: (String, Double, Double) -> (Double, Double)   -- 上から見た図での位置（−1〜1。Cz からの角度に比例して外へ）
eFlat (_, th0, az0) = (rr * sin az, rr * cos az)
  where rr = th0 / 100
        az = (az0 * pi) / 180

eIndex :: String -> Int                       -- 名前 → 番号（なければ −1）
eIndex name = headOr (-1) [ i | (i, (nm, _, _)) <- zip [0 ..] e1020, nm == name ]

headOutline :: Float -> Float -> Float -> Picture   -- 上から見た頭（上が鼻）
headOutline cx cy r = Color (col dimC) (Pictures
  [ ringAt cx cy (2 * r) 2
  , lineW 2 (cx - r * 0.1, cy - r * 0.995) (cx, cy - r * 1.1), lineW 2 (cx + r * 0.1, cy - r * 0.995) (cx, cy - r * 1.1)
  , arcAt 2 (cx - r) cy (r * 0.14) (r * 0.34) (pi / 2) (3 * pi / 2), arcAt 2 (cx + r) cy (r * 0.14) (r * 0.34) (-pi / 2) (pi / 2) ])

divColor :: Double -> RGB                     -- −1〜+1 → 青（−）・暗い色（0）・オレンジ（+）
divColor t0 = (mix 34 cr, mix 37 cg, mix 68 cb)
  where
    t = clampv t0 (-1) 1
    a = realToFrac (abs t) :: Float
    (cr, cg, cb) = if t >= 0 then (255, 150, 70) else (90, 150, 255)
    mix z c = z + (c - z) * a

-- ---- 値を 1e-6 に丸めた整数の列のハッシュ（FNV-1a 32 ビット）。同じ中身なら同じ数
intHash :: [U.Vector Double] -> Word32
intHash = foldl' (U.foldl' byte4) 0x811c9dc5
  where byte4 h v = let q = fromIntegral (fromIntegral (jsRound (v * 1e6)) :: Int32) :: Word32
                    in foldl' (\g k -> (g `xor` ((q `shiftR` (8 * k)) .&. 255)) * 16777619) h [0 .. 3]

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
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

circleAt :: Float -> Float -> Float -> Picture -- 中心 (x, y)、直径 d の円
circleAt x y d = Translate x y (disc (max 0 d / 2))

ringAt :: Float -> Float -> Float -> Float -> Picture   -- 直径 d、太さ wt の輪
ringAt x y d wt = Translate x y (ring (max 0 d / 2) wt)

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

-- 円弧（中心 (x, y)、幅 w、高さ h のだ円の、角 a0〜a1。p5.js の arc と同じ向き）
arcAt :: Float -> Float -> Float -> Float -> Float -> Float -> Float -> Picture
arcAt sw x y w h a0 a1 = polyline sw [ (x + w / 2 * cos t, y + h / 2 * sin t) | k <- [0 .. 40 :: Int], let t = a0 + (a1 - a0) * i2f k / 40 ]

-- 縁どりのある円（中心 (x, y)、直径 d、縁の太さ wt）
dotRing :: Float -> RGB -> RGB -> Float -> Float -> Float -> Picture
dotRing wt edge inside x y d = Pictures [Color (col inside) (circleAt x y d), Color (col edge) (ringAt x y d wt)]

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
