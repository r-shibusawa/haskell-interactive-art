-- ============================================
-- 06 足りない・多すぎる ─ 03 のフィルタ補正逆投影を、わざと悪い条件で使う。
-- ① 角度が少ない → 放射状の筋　② X 線の量が少ない → 光子の数がばらつき（ポアソン雑音）、ざらざらになる
-- ③ とても濃い物（金属の模型）→ 光子がほとんど届かず、その線の値が決まらない → 金属から筋がのびる
-- 測る光子の数は、平均 I0·exp(−μ·長さ) のポアソン分布。平均 N 個なら、ばらつき（標準偏差）は √N
-- ↑↓ 角度の数　← → X 線の量　M 金属の模型　H ハン窓　N 雑音の引き直し　R 最初から　S 保存
-- （本物の金属の筋には、X 線のエネルギーの広がりや散乱も効く。ここでは「光子が足りない」ことだけの模型）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl')
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Int (Int32)
import Data.Word (Word32, Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

nG, nS :: Int
nG = 128
nS = 128

ds06 :: Double
ds06 = 2 / i2d nS

aList06 :: [Int]                              -- ★ 角度の数の選びかた
aList06 = [12, 24, 45, 90, 180]

iList06 :: [Double]                           -- ★ 検出器 1 つ・角度 1 つに入る光子の数 I0
iList06 = [300, 1000, 3000, 10000, 100000, 1000000]

metal06 :: Ell                                -- ★ 金属の模型（半径 0.5 cm、μ = 9 /cm）
metal06 = roundEll 0.27 (-0.32) 0.05 9

listOf :: Bool -> [Ell]
listOf metal = if metal then headModel ++ [metal06] else headModel

-- 角度ごとの、届いた光子の数（種つき乱数）
noisyCounts :: [Ell] -> Int -> Int -> Double -> R [Vec]
noisyCounts es nA n i0 = mapR (photonRow i0) (sinoAll es nA n)

-- 頭の中（骨の内がわ）で、金属の近くをのぞいた誤差（RMS）
errIn :: Vec -> Vec -> Int -> Double
errIn a t n = errWhere (\x y -> sq (x / 0.55) + sq (y / 0.72) < 1 && hypot (x - eX metal06) (y - eY metal06) > 0.12) n a t

truth06 :: Bool -> Vec                        -- 本当の断面（金属なし・あり）
truth06 metal = if metal then withMetal else plain

plain, withMetal :: Vec
plain = rasterEll (listOf False) nG 3
withMetal = rasterEll (listOf True) nG 3

data World = World
  { wIa, wIi :: !Int, wMetal, wHann :: !Bool, wSeed :: !Int
  , wCnt, wRows :: !(V.Vector Vec), wDone :: !Int, wImg :: !Vec
  , wHist :: [(String, Double)]               -- 設定と誤差の記録（最近の 6 回、古い順）
  , wPicS, wPicR, wPicD :: !Picture }

restart :: World -> World
restart w = repaint w { wCnt = V.fromList cnt, wRows = V.fromList (forceList (map (\r -> filterRow r ker ds06) rows)), wDone = 0, wImg = U.replicate (nG * nG) 0
                      , wPicS = grayPic nS nA 0 (if wMetal w then 1.2 else 0.45) (U.concat rows) }
  where
    nA = angles w
    i0 = photons w
    cnt = withSeed (600 + wSeed w) (noisyCounts (listOf (wMetal w)) nA nS i0)
    rows = map (logRow i0) cnt
    ker = (if wHann w then hannKernel else rampKernel) nS ds06

repaint :: World -> World
repaint w = w { wPicR = grayPic nG nG 0 0.5 (wImg w), wPicD = diffPic nG nG 0.15 (U.zipWith (-) (wImg w) (truth06 (wMetal w))) }

angles :: World -> Int
angles w = at' aList06 (wIa w) 90

photons :: World -> Double
photons w = at' iList06 (wIi w) 3000

start06 :: World
start06 = restart (World 3 2 False False 1 V.empty V.empty 0 U.empty [] Blank Blank Blank)

main :: IO ()
main = runSketch (sketch "102-06 Artifacts and noise" start06)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure start06
  , skStep  = \_ _ w -> pure (if wDone w < angles w then repaint (advance w) else w)
  , skDraw  = draw
  , skEvent = event }

advance :: World -> World                     -- 1 コマに、角度の数の 1/60 くらいずつ塗り戻す
advance w0 = go (min 4 ((nA + 59) `div` 60)) w0
  where
    nA = angles w0
    go :: Int -> World -> World
    go k w = case wRows w V.!? wDone w of
      Just r | k > 0 ->
        let img = smearRow nG r (pi * i2d (wDone w) / i2d nA) (pi / i2d nA) (wImg w)
            d = wDone w + 1
            name = show nA ++ " ang, " ++ showNum (photons w) ++ (if wMetal w then ", metal" else "") ++ (if wHann w then ", Hann" else "")
            err = errIn img (truth06 (wMetal w)) nG
            hist = wHist w ++ [(name, err)]
        in go (k - 1) w { wImg = img, wDone = d, wHist = if d == nA then err `seq` drop (length hist - 6) hist else wHist w }
      _ -> w

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Too few, too much: angles, X-ray dose, very dense things"
      "up/down: number of angles   left/right: X-ray dose   M: metal (model)   H: Hann window   N: new noise   R: restart   S: save"
  , putPic (wPicS w) nS nA (px 0) y0 sz sz
  , putPic (wPicR w) nG nG (px 1) y0 sz sz
  , putPic (wPicD w) nG nG (px 2) y0 sz sz
  , note "sinogram (from photon counts)" (px 0) (y0 - 10) inkC
  , note "reconstructed slice" (px 1) (y0 - 10) inkC
  , note "difference from the truth (+-0.15/cm)" (px 2) (y0 - 10) inkC
  , tagNote ("angle " ++ show (wDone w) ++ " / " ++ show nA) (px 1 + 14) (y0 + sz - 14) ambC
  , Color (col ambC) (lineW 1.5 (px 0, ky) (px 0 + sz, ky))
  -- 下左：今の角度で届いた光子の数（対数）
  , plotAxes g "detector position (cm)" "photons that arrive (ticks: power of 10)" [-10, -5, 0, 5, 10] (map i2d [0 .. top])
  , drawCurve g ambC 1.8 [ cellX nS j * cmPer | j <- [0 .. nS - 1] ] (U.map (\v -> if v > 0 then log10 v else -0.3) c)
  , note ("fewest: " ++ showNum mn ++ " photons (spread 1/sqrt(N) = " ++ (if mn > 0 then fmtN (100 / sqrt mn) 0 ++ " %" else "undefined") ++ ")") (gx g + 12) (gy g + gh g - 12) (if mn < 10 then roseC else iceC)
  -- 下右：設定と誤差の記録
  , note ("dose I0 = " ++ showNum (photons w) ++ " photons   angles " ++ show nA ++ (if wMetal w then "   metal (model)" else "") ++ (if wHann w then "   Hann" else "")) tx (gt + 4) ambC
  , note "RMS error inside the head (last 6, not near the metal)" tx (gt + 28) inkC
  , Pictures [ Pictures [ Color (col (if k == length (wHist w) - 1 then iceC else lineC)) (rectTL (tx + 290) y len 14), note s tx (y + 12) dimC, note (fmtN e 3) (tx + 298 + len) (y + 12) inkC ]
             | (k, (s, e)) <- zip [0 ..] (wHist w), let y = gt + 40 + i2f k * 21, let len = d2f (e / em) * (tw - 360) ]
  , drawSelfTest env selfTest ]
  where
    nA = angles w
    sz = min 370 (min ((envW env - 160) / 3) (envH env - 400))
    y0 = 128
    px k = 40 + k * (sz + 40)
    ky = y0 + (i2f (max 1 (wDone w)) - 0.5) / i2f nA * sz
    gt = y0 + sz + 56
    top = ceilI (log10 (photons w) - 1e-9)
    g = G 80 gt (envW env * 0.4) (max 100 (envH env - gt - 90)) (-cmPer) cmPer (-0.3) (i2d top + 0.2)
    c = maybe (U.replicate nS 0) id (wCnt w V.!? max 0 (wDone w - 1))
    mn = U.foldl' min 1e9 c
    tx = gx g + gw g + 50
    tw = envW env - tx - 60
    em = foldl' max 0.05 (map snd (wHist w))

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just KU -> set w { wIa = min (length aList06 - 1) (wIa w + 1) }
  Just KD -> set w { wIa = max 0 (wIa w - 1) }
  Just KR -> set w { wIi = min (length iList06 - 1) (wIi w + 1) }
  Just KL -> set w { wIi = max 0 (wIi w - 1) }
  Just (KC 'm') -> set w { wMetal = not (wMetal w) }
  Just (KC 'h') -> set w { wHann = not (wHann w) }
  Just (KC 'n') -> set w { wSeed = wSeed w + 1 }
  Just (KC 'r') -> pure start06
  Just (KC 's') -> saveSvg "artifacts" env (draw env w) >> pure w
  _ -> pure w
  where
    settings q = (wIa q, wIi q, wMetal q, wHann q, wSeed q)
    set q = pure (if settings q == settings w then w else restart q)

-- ---------- やってみよう ----------
-- 1. X 線の量を 10 倍にすると、ざらつき（誤差）は何分の 1 になる？（めやすは 1/√10 ≒ 1/3）
-- 2. 角度を 12 にして X 線の量をいちばん多くしよう。残る誤差は「雑音」？ それとも「筋」？
-- 3. M で金属の模型を入れよう。X 線の量を増やすと、筋は消える？
-- 4. ★ metal06 の最後の数（μ）を 2 にすると（うすい金属）、筋はどうなる？ H のハン窓は、何と引きかえにざらつきを減らす？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("光子の数：分散 ≒ 平均（平均 4・30・200、各 20000 回、分散 / 平均 = " ++ joinJ [ fmtN (v / m) 2 | (_, m, v) <- pois ] ++ "）", and [ abs (m - lam) <= 0.03 * lam && abs (v / m - 1) <= 0.1 | (lam, m, v) <- pois ])
  , ("X 線の量を 100 倍にすると、雑音は約 1/10（比 " ++ fmtN (e1 / e2) 1 ++ "、7〜14 の範囲）", e1 / e2 > 7 && e1 / e2 < 14)
  , ("雑音がなくても、角度が少ないと誤差が大きい（12 で " ++ fmtN a1 3 ++ "、90 で " ++ fmtN a2 3 ++ "、2 倍以上）", a1 > 2 * a2 && a2 > 0)
  , ("光子が足りないとき、金属の模型は離れた場所の誤差も増やす（" ++ fmtN m0 3 ++ " → " ++ fmtN m1 3 ++ "、1.5 倍以上）", m1 > 1.5 * m0)
  , ("0 個しか届かなくても、値は有限のまま（いちばん少ない所 " ++ showNum mn ++ " 個）", mn == 0 && all (U.all isFin . logRow 300) low)
  , ("同じ種なら同じ雑音、ちがう種ならちがう雑音", mk 3 == mk 3 && mk 3 /= mk 4) ]
  where
    joinJ xs = concat (take 1 xs ++ map ("、" ++) (drop 1 xs))
    pois = withSeed 61 (mapR (\lam -> fmap (\a -> let v = U.fromList a in (lam, meanV v, varOf v)) (timesR 20000 (poissonOf lam))) [4, 30, 200])
    n = 64
    ker = Just (rampKernel 64 (2 / 64))
    rec' metal nA i0 seed = reconAll (map (logRow i0) (withSeed seed (noisyCounts (listOf metal) nA 64 i0))) n ker
    ref metal nA = reconAll (sinoAll (listOf metal) nA 64) n ker
    base = ref False 45
    e1 = errIn (rec' False 45 1e4 5) base n
    e2 = errIn (rec' False 45 1e6 5) base n
    t = rasterEll headModel n 3
    a1 = errIn (ref False 12) t n
    a2 = errIn (ref False 90) t n
    m1 = errIn (rec' True 45 1e4 7) (ref True 45) n
    m0 = errIn (rec' False 45 1e4 7) base n
    low = withSeed 8 (noisyCounts (listOf True) 12 64 300)
    mn = foldl' min 1e9 (map (U.foldl' min 1e9) low)
    mk s = intHash (withSeed s (noisyCounts headModel 3 64 1000))

-- ==================================================
-- ここから下は「画像をつくる道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（読影室：炭色の部屋、青白い画像の光、こはく色の印）
type Vec = U.Vector Double                    -- 信号や数の列

type RGB = (Float, Float, Float)

bgC :: RGB
bgC = (22, 24, 28)                            -- 背景（炭色）

inkC :: RGB
inkC = (238, 236, 228)                        -- 文字（オフホワイト）

iceC :: RGB
iceC = (158, 204, 240)                        -- 青白い

ambC :: RGB
ambC = (255, 186, 92)                         -- こはく色

roseC :: RGB
roseC = (255, 134, 134)

okC :: RGB
okC = (112, 214, 152)

badC :: RGB
badC = (255, 112, 112)

dimC :: RGB
dimC = (160, 168, 182)

panelC :: RGB
panelC = (33, 37, 44)

lineC :: RGB
lineC = (78, 86, 100)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- 0〜255 の小数を画素の 1 バイトに
w8 :: Double -> Word8
w8 v = if isNaN v then 0 else fromIntegral (max 0 (min 255 (round v :: Int)))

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

log10 :: Double -> Double
log10 v = logBase 10 v

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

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

-- リストの要素を全部、今すぐ計算する
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs

-- 数を書く（小数 d 桁。"-0.00" は "0.00" に）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "-∞"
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

randn :: R Double                             -- 標準正規乱数
randn = R (\s -> (gaussAt s 0, s + 2 * rngStep))

timesR :: Int -> R a -> R [a]                 -- n 回くり返して結果を順に集める
timesR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else m >>= \x -> x `seq` go (k - 1) (x : acc)

mapR :: (a -> R b) -> [a] -> R [b]            -- 前から順に引いて、結果を集める
mapR f = go []
  where go acc xs = case xs of
          [] -> pure (reverse acc)
          (x : rest) -> f x >>= \y -> y `seq` go (y : acc) rest

-- 平均 lam のポアソン分布の乱数。小さい平均は「かけ算で数える」方法、50 以上は正規分布で近似（四捨五入、0 以上）
poissonOf :: Double -> R Double
poissonOf lam
  | not (lam > 0) = pure 0
  | lam >= 50 = fmap (\z -> i2d (max 0 (jsRound (lam + sqrt lam * z)))) randn
  | otherwise = rnd >>= count 0
  where
    lim = exp (negate lam)
    count !k !p = if p > lim then rnd >>= \u -> count (k + 1) (p * u) else pure k

-- ---- 統計の小さな道具
varOf :: Vec -> Double
varOf a = let m = meanV a in if U.null a then 0 else U.foldl' (\s v -> s + (v - m) * (v - m)) 0 a / i2d (U.length a)

-- ---- 値を 1e-6 に丸めた整数の列のハッシュ（FNV-1a 32 ビット）。同じ中身なら同じ数
intHash :: [U.Vector Double] -> Word32
intHash = foldl' (U.foldl' byte4) 0x811c9dc5
  where byte4 h v = let q = fromIntegral (fromIntegral (jsRound (v * 1e6)) :: Int32) :: Word32
                    in foldl' (\g k -> (g `xor` ((q `shiftR` (8 * k)) .&. 255)) * 16777619) h [0 .. 3]

-- ---- 数の列 → 白黒の絵（w × h のマス、0 行目が上。色は作るときに 1 回だけ計算し、できた絵を使い回す）
-- a の値 lo → 黒、hi → 青白い白
grayPic :: Int -> Int -> Double -> Double -> Vec -> Picture
grayPic w h lo hi a = pixelImage w h 1 (\i j -> let v = clampv ((ix a (j * w + i) - lo) * k) 0 255 in (w8 (v * 0.95), w8 (v * 0.985), w8 v))
  where k = 255 / (if hi == lo then 1 else hi - lo)

-- 差の絵：プラスは こはく色、マイナスは 青、0 は黒（±m で一杯）
diffPic :: Int -> Int -> Double -> Vec -> Picture
diffPic w h m a = pixelImage w h 1 pixel
  where
    pixel i j = let t = clampv (ix a (j * w + i) / m) (-1) 1
                    q = abs t
                in if t > 0 then (w8 (q * 255), w8 (q * 180), w8 (q * 80)) else (w8 (q * 80), w8 (q * 150), w8 (q * 255))

-- w × h の絵を、左上 (x, y)、大きさ bw × bh に、枠をつけて置く
putPic :: Picture -> Int -> Int -> Float -> Float -> Float -> Float -> Picture
putPic pic w h x y bw bh = Pictures [imageTL x y bw bh w h pic, Color (col lineC) (frameTL 1 x y bw bh)]

-- ---- 断面の模型：だ円を重ねたもの（自作の形と値。本物の体のデータではない）
-- 座標は −1〜1（1 = 10 cm、たては上がプラス）。中心 (eX, eY)、2 つの半径 eA・eB、傾き ePhi [rad]、足す弱まり方 eMu = μ [1/cm]
data Ell = Ell { eX, eY, eA, eB, ePhi, eMu :: !Double }

cmPer :: Double                               -- 座標の 1 が何 cm か
cmPer = 10

headModel :: [Ell]                            -- 頭のような形：骨の輪の中に、水に近い中身と、いくつかの部品
headModel =
  [ Ell 0 0 0.68 0.86 0 0.5, Ell 0 0 0.6 0.78 0 (-0.3)
  , Ell 0.23 0.26 0.17 0.17 0 0.1, Ell (-0.24) 0.14 0.12 0.3 0.5 (-0.1)
  , Ell 0.08 (-0.2) 0.24 0.08 0.25 (-0.07)
  , Ell (-0.2) (-0.48) 0.06 0.06 0 0.12, Ell 0.01 (-0.52) 0.045 0.045 0 0.12, Ell 0.18 (-0.48) 0.03 0.03 0 0.12 ]

roundEll :: Double -> Double -> Double -> Double -> Ell   -- 円：中心 (x, y)、半径 r、μ
roundEll x y r m = Ell x y r r 0 m

insideCS :: Ell -> Double -> Double -> Double -> Double -> Bool   -- cos・sin を先に計算しておく形
insideCS e c s x y =
  let u = ((x - eX e) * c + (y - eY e) * s) / eA e
      v = (negate (x - eX e) * s + (y - eY e) * c) / eB e
  in u * u + v * v <= 1

-- 幅のある検出器のための積分（√ の積分も閉じた式）。binEll は s0〜s1 の平均
binEdge :: Ell -> Double -> Double -> Double
binEdge e th = \s -> let u = clampv ((s - m) / a) (-1) 1 in asin u + u * sqrt (1 - u * u)
  where
    c = cos (th - ePhi e)
    q = sin (th - ePhi e)
    !a = sqrt (eA e * eA e * c * c + eB e * eB e * q * q)
    !m = eX e * cos th + eY e * sin th

sinoRow :: [Ell] -> Double -> Int -> Vec      -- 1 つの角度の投影（検出器 nS 個、−1〜1）
sinoRow es th nS = foldl' (\o e -> U.zipWith (+) o (one e)) (U.replicate nS 0) es
  where
    ds = 2 / i2d nS
    edge j = -1 + i2d j * ds
    one e = let g = U.generate (nS + 1) (binEdge e th . edge)
            in U.generate nS (\j -> (eMu e * eA e * eB e * (U.unsafeIndex g (j + 1) - U.unsafeIndex g j)) / (edge (j + 1) - edge j))

sinoAll :: [Ell] -> Int -> Int -> [Vec]       -- 角度 nA 個（0〜180° を等分）ぶん
sinoAll es nA nS = forceList [ sinoRow es ((pi * i2d k) / i2d nA) nS | k <- [0 .. nA - 1] ]

rasterEll :: [Ell] -> Int -> Int -> Vec       -- 断面を n × n のマスに塗る（1 マスを sub × sub 点の平均で。0 行目が上）
rasterEll es n sub = U.generate (n * n) cell
  where
    parts = forceList [ (e, cos (ePhi e), sin (ePhi e)) | e <- es ]
    mu x y = go 0 parts
      where go !m ps = case ps of
              [] -> m
              ((e, c, s) : rest) -> go (if insideCS e c s x y then m + eMu e else m) rest
    pos i p = (i2d i + (i2d p + 0.5) / i2d sub) / i2d n * 2
    cell k = let (j, i) = k `quotRem` n in loop i j 0 0 0 / i2d (sub * sub)
    loop !i !j !q !p !m
      | q >= sub = m
      | p >= sub = loop i j (q + 1) 0 m
      | otherwise = loop i j q (p + 1) (m + mu (pos i p - 1) (1 - pos j q))

-- ---- 断面を計算する道具（平行な線の CT）。1 つの角度の投影 → ランプフィルタ → 塗り戻し
-- ランプフィルタ（|周波数| に比例）を位置の世界で書いたもの：0 番目 1/(4ds²)、奇数 −1/(π²k²ds²)、偶数 0
rampKernel :: Int -> Double -> Vec
rampKernel n ds = U.generate n (\k -> if k == 0 then 1 / (4 * ds * ds) else if odd k then -1 / (pi * pi * i2d k * i2d k * ds * ds) else 0)

hannKernel :: Int -> Double -> Vec            -- ランプ × ハン窓（高い周波数をおさえる）
hannKernel n ds = U.generate n (\k -> 0.5 * ix h k + 0.25 * (ix h (abs (k - 1)) + ix h (k + 1)))
  where h = rampKernel (n + 1) ds

filterRow :: Vec -> Vec -> Double -> Vec      -- たたみこみ
filterRow row h ds = U.generate n (\i -> go i 0 0 * ds)
  where
    n = U.length row
    go !i !j !s | j >= n = s
                | otherwise = go i (j + 1) (s + U.unsafeIndex row j * U.unsafeIndex h (abs (i - j)))

-- 塗り戻し：各マスに、そのマスを通った線の値（となりの検出器と直線で補間）× wt を足す
smearOn :: M.MVector s Double -> Int -> Vec -> Double -> Double -> ST s ()
smearOn img n row th wt = goY 0
  where
    nS = U.length row
    !c = cos th
    !s = sin th
    !k = i2d nS / 2
    !dx = 2 / i2d n
    !du = dx * c * k
    goY !j = when (j < n) $ do
      let y = 1 - (i2d j + 0.5) * dx
      goX (j * n) (j * n + n) (((0.5 * dx - 1) * c + y * s + 1) * k - 0.5)
      goY (j + 1)
    goX !p !end !u = when (p < end) $ do
      let q = if u < 0 then -1 else truncate u :: Int
      when (q >= 0 && q < nS - 1) $ do
        let f = u - i2d q
        v <- M.unsafeRead img p
        M.unsafeWrite img p (v + wt * (U.unsafeIndex row q * (1 - f) + U.unsafeIndex row (q + 1) * f))
      goX (p + 1) end (u + du)

smearRow :: Int -> Vec -> Double -> Double -> Vec -> Vec
smearRow n row th wt = U.modify (\m -> smearOn m n row th wt)

-- 投影の組（角度は 0〜π を等分）→ n × n の断面。フィルタ h がなければ、そのまま塗り戻す
reconAll :: [Vec] -> Int -> Maybe Vec -> Vec
reconAll rows n h = U.create $ do
  img <- M.replicate (n * n) 0
  let nA = length rows
  forM_ (zip [0 :: Int ..] rows) $ \(k, r) ->
    smearOn img n (maybe r (\q -> filterRow r q (2 / i2d (U.length r))) h) ((pi * i2d k) / i2d nA) (pi / i2d nA)
  pure img

-- 光子の数 → 投影の値。0 個のときは 1 個とみなす（log 0 をさける）
logRow :: Double -> Vec -> Vec
logRow i0 = U.map (\c -> negate (log (max 1 c / i0)) / cmPer)

-- 届いた光子の数：平均 I0·exp(−μ·長さ) のポアソン分布
photonRow :: Double -> Vec -> R Vec
photonRow i0 row = fmap U.fromList (mapR (\p -> poissonOf (i0 * exp (negate p * cmPer))) (U.toList row))

cellX, cellY :: Int -> Int -> Double          -- n マスのうち i 番目（右へ）・j 番目（下へ）の中心の座標
cellX n i = ((i2d i + 0.5) / i2d n) * 2 - 1
cellY n j = 1 - ((i2d j + 0.5) / i2d n) * 2

-- keep x y が真のマスだけでの、2 乗平均の誤差（RMS）
errWhere :: (Double -> Double -> Bool) -> Int -> Vec -> Vec -> Double
errWhere keep n a b = go 0 0 (0 :: Int)
  where
    go !k !s !c
      | k >= n * n = if c > 0 then sqrt (s / i2d c) else 0
      | keep (cellX n (k `rem` n)) (cellY n (k `quot` n)) = let d = ix a k - ix b k in go (k + 1) (s + d * d) (c + 1)
      | otherwise = go (k + 1) s c

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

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

-- (横の値, たての値) の列を折れ線に
curveXY :: G -> RGB -> Float -> [(Double, Double)] -> Picture
curveXY g c sw ps = Color (col c) (polyline sw [ (gX g x, gY g y) | (x, y) <- ps, isFin y ])

-- 折れ線：xs の位置に ys。長いときは間引いて 700 点まで
drawCurve :: G -> RGB -> Float -> [Double] -> Vec -> Picture
drawCurve g c sw xs ys = curveXY g c sw [ p | (i, p) <- zip [0 :: Int ..] (zip xs (U.toList ys)), i `mod` stride == 0 ]
  where stride = max 1 (ceilI (i2d (U.length ys) / 700))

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

-- w × h の画素の絵（1 行目が上）を、左上 (x, y)・大きさ bw × bh に置く（view の中の上下の反転を元にもどす）
imageTL :: Float -> Float -> Float -> Float -> Int -> Int -> Picture -> Picture
imageTL x y bw bh w h pic = Translate (x + bw / 2) (y + bh / 2) (Scale (bw / i2f w) (negate bh / i2f h) pic)

-- 絵の上に重ねる文字（うしろに暗い板）
tagNote :: String -> Float -> Float -> RGB -> Picture
tagNote s x y c = Pictures [Color (colA 215 bgC) (rectTL (x - 6) (y - 17) (textW s 14 + 10) 25), note s x y c]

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
