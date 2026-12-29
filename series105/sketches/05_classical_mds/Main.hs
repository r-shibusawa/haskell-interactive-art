-- ============================================
-- 05 似ている度合いから地図を ─ 「どれくらいちがう？」の表だけから、12 個のカップの配置を復元する（古典的多次元尺度構成法）。
--   距離を 2 乗して −1/2 倍 → 行の平均と列の平均を引き、全体の平均を足す（二重中心化）→ 固有ベクトル × √固有値 が座標になる
-- 距離だけからは、地図の回転・裏返し・平行移動は決まらない。本当の配置とくらべるときは、重なるように回してからくらべる（プロクラステス）。
-- ↑↓ 距離の表にまぜる誤差　スペース 誤差を引き直す　T 回す・裏返す　P 本当の配置に重ねる　A 自動　R 最初から　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', intercalate, sortBy)
import Data.Maybe (fromMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

waits :: [Double]                             -- 自動のとき、それぞれの場面を見せる秒数
waits = [2.5, 2.5, 3.5, 5]

noisyTable :: Mat -> Double -> R Mat          -- 対称のまま誤差をまぜる
noisyTable d sd = fmap build (randnV (n * (n - 1) `div` 2))
  where
    n = V.length d
    build z = mat n n (\i j -> if i == j then ixM d i j else let { p = max i j; q = min i j } in max 0.05 (ixM d p q + sd * ix z (p * (p - 1) `div` 2 + q)))

spinP :: Pts -> Double -> Double -> Pts       -- 角度 a だけ回し、f = −1 なら裏返す
spinP p a f = U.map (\(x, y) -> (cos a * x - sin a * f * y, sin a * x + cos a * f * y)) p

data World = World
  { wNoise :: !Double, wSeed :: !Int
  , wD :: !Mat, wMds :: !Mds, wFit :: !Lap    -- ちがいの表、復元した地図、本当の配置に重ねたもの
  , wStage :: !Int, wClock, wTurn, wMir :: !Double, wLap, wAuto :: !Bool
  , wShown :: !Pts, wShowB :: !Double }       -- いま見えている点と、表の切りかわり（0 = 距離、1 = 二重中心化）

start05 :: World
start05 = solve (World 0.3 1 V.empty (Mds V.empty U.empty U.empty) (Lap U.empty 0) 0 0 0.7 (-1) False True (U.replicate 12 (0, 0)) 0)

solve :: World -> World
solve w = w { wD = d, wMds = m, wFit = procrustes False (mdP m) cupPlaces }
  where d = withSeed (500 + wSeed w) (noisyTable (distTable cupPlaces) (wNoise w))
        m = classicalMds d

twist :: World -> World                       -- でたらめに回して、裏返す
twist w = w { wTurn = 2 * pi * withSeed (900 + wSeed w * 7 + floorI (wTurn w * 100)) rnd - pi, wMir = negate (wMir w), wLap = False }

main :: IO ()
main = runSketch (sketch "105-05 Classical MDS" start05)
  { skBack  = col paperC
  , skStart = \_ -> printSelfTest selfTest >> pure start05
  , skStep  = \_ dt w -> pure (step (secs dt) w)
  , skDraw  = draw
  , skEvent = event }

circling :: World -> Bool                     -- まだ配置がわからない場面（円に並べておく）
circling w = wAuto w && wStage w < 2

step :: Double -> World -> World
step dt w0 = w
  { wShowB = wShowB w + ((if wAuto w && wStage w < 1 then 0 else 1) - wShowB w) * k
  , wShown = U.imap (\i (a, b) -> let (u, v) = goal i in (a + (u - a) * k, b + (v - b) * k)) (wShown w) }
  where
    k = follow 4 dt
    w1 = w0 { wClock = wClock w0 + dt }
    w | wAuto w1 && wClock w1 > at' waits (wStage w1) 3 = enter w1 { wClock = 0, wStage = (wStage w1 + 1) `mod` 4 }
      | otherwise = w1
    enter v = case wStage v of
      0 -> solve v { wSeed = wSeed v + 1, wLap = False }
      2 -> twist v
      s -> v { wLap = s == 3 }
    turned = spinP (mdP (wMds w)) (wTurn w) (wMir w)
    goal i | circling w = (1.9 * cos (i2d i * pi / 6), 1.9 * sin (i2d i * pi / 6))
           | otherwise = pt (if wLap w then lapP (wFit w) else turned) i

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "From a table of differences to a map"
      ("up/down: error (" ++ fmtN (wNoise w) 1 ++ ")   space: new errors   T: turn and flip   P: lay on the true layout " ++ onOff (wLap w) ++ "   mouse: choose a cup   A: auto " ++ onOff (wAuto w) ++ "   R: restart   S: save")
  , drawTable w 110 182 s h
  , drawEig w 110 (s + 232) s (envH env - s - 290)
  , txt 15 inkC x0 (y0 - 12) (if wLap w then "laid on the true layout (pale cups)" else if circling w then "layout not known yet (kept on a circle)" else "recovered map (its direction is not fixed)")
  , sheetBox x0 y0 wd ht
  , if wLap w then Pictures [ Pictures [Color (colA (200 * d2f u) badC) (lineW 2 p (spot i)), drawCupA (0.3 * u) i (fst p) (snd p) 52] | i <- [0 .. 11], let p = place (pt cupPlaces i) ] else Blank
  , if h >= 0 then Pictures [ Color (colA 150 ochreC) (lineW (1 + 5 * d2f (exp (negate (ixM (wD w) h i)))) (spot h) (spot i)) | i <- [0 .. 11], i /= h ] else Blank
  , Pictures [ drawCup i x y (if i == h then 66 else 54) | i <- [0 .. 11], let (x, y) = spot i ]
  , if h >= 0 then let (x, y) = spot h in txtC 14 inkC (max (x0 + 100) (min (x0 + wd - 100) x)) (y + 50) (cupName h) else Blank
  , txt 14 (if wNoise w > 0 then ochreC else mossC) (x0 + 14) (y0 + ht - 14) ("gap to the true layout (when laid on it): " ++ fmtN (100 * lapRms (wFit w)) 1 ++ " %")
  , footNote env "Synthetic differences = planted distances + error. What an axis means is not in the map"
  , drawSelfTest env selfTest ]
  where
    s = min 430 (envH env - 390)
    wd = min 570 (envW env - 660)
    x0 = envW env - wd - 40
    y0 = 130
    ht = envH env - 200
    k = min wd ht / 5.6
    place (a, b) = (x0 + wd / 2 + d2f a * k, y0 + ht / 2 - d2f b * k)
    spot i = place (pt (wShown w) i)
    u = clampv (wClock w * 1.2) 0 1
    h = snd (foldl' (\(bd, b) i -> let d = dist2 (mousePos env) (spot i) in if d < bd then (d, i) else (bd, b)) (30, -1) [0 .. 11])

drawTable :: World -> Float -> Float -> Float -> Int -> Picture
drawTable w x y s h = Pictures
  [ txt 14 inkC x (y - 44) (if t < 0.5 then "1. table of differences (dark = far)" else "2. double-centred (plum = same side)")
  , sheetBox (x - 1) (y - 1) (s + 2) (s + 2)
  , heatGrid x y c c 12 12 (\i j -> mixCol (mixCol sheetC slateC (clampv (ixM (wD w) i j / 4) 0 1)) (signCol (ixM b i j / mb)) t)
  , Pictures [ Pictures [drawCup i (x - 22) (y + (i2f i + 0.5) * c) 27, drawCup i (x + (i2f i + 0.5) * c) (y - 20) 27] | i <- [0 .. 11] ]
  , if h >= 0 then Color (col ochreC) (Pictures [frameTL 3 x (y + i2f h * c) s c, frameTL 3 (x + i2f h * c) y c s]) else Blank ]
  where
    t = wShowB w
    c = s / 12
    b = mdB (wMds w)
    mb = max 1e-9 (U.maximum (U.map abs (flatM b)))

drawEig :: World -> Float -> Float -> Float -> Float -> Picture
drawEig w x y wd h = Pictures
  [ txt 14 inkC x (y - 10) "3. eigenvalues: the largest 2 make the map"
  , Color (col ruleC) (Line [(x, zy), (x + wd, zy)])
  , Pictures [ Color (col (if i < 2 then plumC else if q < 0 then mossC else ruleC)) (rectTL (x + i2f i * bw + 3) (min zy (zy - hh)) (bw - 6) (max 1 (abs hh)))
             | (i, q) <- zip [0 :: Int ..] (U.toList v), let hh = d2f (q / max 1e-9 (ix v 0)) * h * 0.72 ] ]
  where
    v = mdVals (wMds w)
    bw = wd / 12
    zy = y + h * 0.78

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just KU -> pure (solve hand { wNoise = min 1.5 (round1 (wNoise w + 0.1)) })
  Just KD -> pure (solve hand { wNoise = max 0 (round1 (wNoise w - 0.1)) })
  Just (KC ' ') -> pure (solve hand { wSeed = wSeed w + 1 })
  Just (KC 't') -> pure (twist hand)
  Just (KC 'p') -> pure hand { wLap = not (wLap w), wClock = 0 }
  Just (KC 'a') -> pure w { wAuto = not (wAuto w), wClock = 0, wStage = if wAuto w then 3 else wStage w }
  Just (KC 'r') -> pure start05
  Just (KC 's') -> saveSvg "classical_mds" env (draw env w) >> pure w
  _ -> pure w
  where hand = w { wAuto = False, wStage = 3 }

-- ---------- やってみよう ----------
-- 1. T を何回か押そう。どの地図も、カップどうしの距離は同じ。「どれが正しい向き」と言える？
-- 2. ↓ で誤差を 0 にして P を押すと、ずれは何 % になる？
-- 3. 誤差をふやすと、3 番目からあとの固有値はどう変わる？ マイナスになるものもある（どんな地図でも表せない分）
-- 4. ★ cupPlaces のかわりに、自分で決めた 12 個の場所を入れて、復元できるか試そう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("誤差のない表からは、どの 2 つの距離も復元できる（1e-8 以内）", maxDiff d (distTable (mdP m)) < 1e-8 && maxOf [ ixM d 0 j | j <- ws ] > 1)
  , ("二重中心化した表は、行の和も列の和も 0", and [ near (sum' [ ixM (mdB m) i j | j <- ws ]) 0 1e-10 && near (sum' [ ixM (mdB m) j i | j <- ws ]) 0 1e-10 | i <- ws ])
  , ("0 でない固有値は 2 つだけ（本当の配置が平面だから）", ix (mdVals m) 1 > 1 && U.all (\v -> abs v < 1e-9) (U.drop 2 (mdVals m)) && near (U.sum (mdVals m)) (sum' [ ixM (mdB m) i i | i <- ws ]) 1e-9)
  , ("回転と裏返しで重ねると、本当の配置とのずれは 0（1e-7 以内）", lapRms (procrustes False (mdP m) t) < 1e-7)
  , ("回して裏返して動かした配置も、距離の表は同じ。だから復元した地図は区別できない", maxDiff (distTable w) d < 1e-12 && hypot (fst (pt w 0) - fst (pt t 0)) (snd (pt w 0) - snd (pt t 0)) > 1 && lapRms (procrustes False (mdP (classicalMds (distTable w))) t) < 1e-7)
  , ("誤差を 0.1 → 0.4 → 1.0 とふやすと、ずれも " ++ intercalate " → " [ fmtN (100 * v) 0 ++ " %" | v <- e ] ++ " とふえる", case e of
      [a, b, c] -> a > 0.005 && b > 1.5 * a && c > 1.5 * b
      _ -> False) ]
  where
    ws = [0 .. 11]
    t = cupPlaces
    d = distTable t
    m = classicalMds d
    maxDiff a b = U.maximum (U.zipWith (\p q -> abs (p - q)) (flatM a) (flatM b))
    w = U.map (\(a, b) -> (a + 3, b - 2)) (spinP t 1.1 (-1))
    e = [ meanOf [ lapRms (procrustes False (mdP (classicalMds (withSeed (60 + k) (noisyTable d sd)))) t) | k <- ws ] | sd <- [0.1, 0.4, 1] ]

-- ==================================================
-- ここから下は「感性データの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（植物標本：生成りの台紙、深い苔の緑、黄土、梅紫）
type Vec = U.Vector Double                    -- 数の列

type Mat = V.Vector Vec                       -- 数の表（行のならび）

type P2 = (Double, Double)                    -- 平面の点（負荷量なら、軸 1 と軸 2 の目もり）

type Pts = U.Vector P2                        -- 点の列

type RGB = (Float, Float, Float)

paperC :: RGB
paperC = (246, 240, 224)                      -- 台紙

sheetC :: RGB
sheetC = (253, 250, 241)                      -- 標本カード

ruleC :: RGB
ruleC = (208, 198, 172)                       -- けい線

inkC :: RGB
inkC = (40, 48, 38)                           -- 文字

dimC :: RGB
dimC = (104, 106, 88)                         -- うすい文字

mossC :: RGB
mossC = (58, 94, 62)

ochreC :: RGB
ochreC = (190, 128, 34)

plumC :: RGB
plumC = (128, 54, 94)

slateC :: RGB
slateC = (70, 108, 128)

badC :: RGB
badC = (196, 50, 40)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

mixCol :: RGB -> RGB -> Double -> RGB         -- a から b へ t だけ混ぜる
mixCol (a, b, c) (x, y, z) t = (m a x, m b y, m c z)
  where m p q = p + (q - p) * d2f t

signCol :: Double -> RGB                      -- −1〜+1 → 苔の緑（−）・紙の色（0）・梅紫（+）
signCol v = if t < 0 then mixCol sheetC (44, 92, 66) (negate t) else mixCol sheetC (134, 44, 92) t
  where t = clampv v (-1) 1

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

round1 :: Double -> Double                    -- 小数 1 桁に丸める
round1 v = i2d (jsRound (v * 10)) / 10

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

sq :: Double -> Double
sq v = v * v

sum' :: [Double] -> Double                    -- 前から順に足す
sum' = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sum' xs / i2d (length xs)

meanV :: Vec -> Double
meanV v = if U.null v then 0 else U.sum v / i2d (U.length v)

maxOf, minOf :: [Double] -> Double            -- 最大と最小（空なら ∓∞）
maxOf = foldl' max (-1 / 0)
minOf = foldl' min (1 / 0)

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

-- 配列の i 番目（なければ 0）
ix :: Vec -> Int -> Double
ix v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

ixM :: Mat -> Int -> Int -> Double            -- 表の i 行 j 列
ixM m i j = maybe 0 (`ix` j) (m V.!? i)

pt :: Pts -> Int -> P2                        -- 点の列の i 番目
pt p i = fromMaybe (0, 0) (p U.!? i)

mat :: Int -> Int -> (Int -> Int -> Double) -> Mat   -- nr 行 nc 列の表をつくる
mat nr nc f = V.generate nr (\i -> U.generate nc (f i))

flatM :: Mat -> Vec                           -- 表の中身を 1 列に
flatM = U.concat . V.toList

near :: Double -> Double -> Double -> Bool    -- a と b の差が tol 以内
near a b tol = isFin a && abs (a - b) <= tol

-- リストの要素を全部、今すぐ計算する
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs

-- 数を書く（小数 d 桁。"−0.00" は "0.00" に）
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

secs :: Float -> Double                       -- 1 フレームの長さ（長すぎるときは 0.05 秒で切る）
secs dt = clampv (realToFrac dt) 0 0.05

-- 目標へ近づく割合（1 秒あたり k の速さ。フレームの長さによらない）
follow :: Double -> Double -> Double
follow k dt = 1 - exp (negate dt * k)

onOff :: Bool -> String
onOff b = if b then "on" else "off"

-- ---- 種つきの乱数（mulberry32。同じ種なら毎回同じ列 → 同じ結果をくり返せる。p5.js 版と同じ列）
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

randnV :: Int -> R Vec                        -- 標準正規乱数を n 個
randnV n = R (\s -> (U.generate n (gaussAt s), s + 2 * fromIntegral n * rngStep))

-- ---- 線形代数の小さな道具
data Eig = Eig { eVals :: !Vec, eVecs :: !Mat }   -- 固有値（大きい順）と固有ベクトル（k 行目が k 番目）

-- 対称行列の固有値と固有ベクトル（ヤコビ法：対角の外を 1 つずつ 0 にする回転をくり返す）
eigSym :: Mat -> Eig
eigSym m0 = Eig (U.fromList [ ix fa (j * n + j) | j <- ord ]) (V.fromList (forceList [ signed (U.generate n (\i -> ix fv (i * n + j))) | j <- ord ]))
  where
    n = V.length m0
    ord = sortBy (\i j -> compare (ix fa (j * n + j)) (ix fa (i * n + i)) <> compare i j) [0 .. n - 1]
    -- 向きの約束：絶対値が最大の成分を + に
    signed u = let b = foldl' (\k i -> if abs (ix u i) > abs (ix u k) + 1e-9 then i else k) 0 [1 .. n - 1]
               in if ix u b < 0 then U.map negate u else u
    (fa, fv) = runST $ do
      a <- U.thaw (flatM m0)
      v <- U.thaw (U.generate (n * n) (\k -> if k `quot` n == k `rem` n then 1 else 0))
      sweep a v (0 :: Int)
      (,) <$> U.unsafeFreeze a <*> U.unsafeFreeze v
    sweep a v s = when (s < 60) $ do
      now <- U.freeze a
      let dia = sum' [ sq (ix now (i * n + i)) | i <- [0 .. n - 1] ]
          off = sum' [ sq (ix now (i * n + j)) | i <- [1 .. n - 1], j <- [0 .. i - 1] ]
      when (off > 1e-26 * (dia + 1e-300)) $ do
        forM_ [0 .. n - 2] $ \p -> forM_ [p + 1 .. n - 1] $ \q -> turn a v p q
        sweep a v (s + 1)
    turn a v p q = do
      apq <- M.unsafeRead a (p * n + q)
      when (apq /= 0) $ do
        app <- M.unsafeRead a (p * n + p)
        aqq <- M.unsafeRead a (q * n + q)
        let th = (aqq - app) / (2 * apq)
            t = (if th >= 0 then 1 else -1) / (abs th + sqrt (th * th + 1))
            c = 1 / sqrt (t * t + 1)
            s = t * c
        spin a c s p q n                      -- 列 p と列 q
        spin a c s (p * n) (q * n) 1          -- 行 p と行 q
        spin v c s p q n
    -- i から step おきの n 個と、j から step おきの n 個を、角度 (c, s) で混ぜる
    spin :: M.MVector s Double -> Double -> Double -> Int -> Int -> Int -> ST s ()
    spin m !c !s i j step = go 0
      where go !k = when (k < n) $ do
              x <- M.unsafeRead m (i + k * step)
              y <- M.unsafeRead m (j + k * step)
              M.unsafeWrite m (i + k * step) (c * x - s * y)
              M.unsafeWrite m (j + k * step) (s * x + c * y)
              go (k + 1)

-- ---- 合成の評価データ：12 個のカップ × 10 組のことば × 30 人（この教材で決めた模型。人についての事実ではない）
data Cup = Cup { cForm, cColr, cMat :: !Int } deriving Eq   -- 形 0 丸い・1 まっすぐ・2 角ばった、色 0 淡い・1 深い、素材 0 土もの・1 ガラス

cupOf :: Int -> Cup                           -- カップの番号 0〜11 → 形・色・素材
cupOf o = Cup (o `div` 4) ((o `div` 2) `mod` 2) (o `mod` 2)

cupName :: Int -> String
cupName o = at' ["round", "straight", "angular"] f "" ++ "/" ++ at' ["pale", "deep"] c "" ++ "/" ++ at' ["clay", "glass"] m ""
  where Cup f c m = cupOf o

-- 植えた答え：12 個のカップの (温かみ, はなやかさ)。それぞれ平均 0・分散 1、たがいに無相関
cupTruth :: Pts
cupTruth = U.generate 12 one
  where
    one o = let Cup f c m = cupOf o
            in ((at' [1, 0, -1] f 0 + 0.8 * at' [1, -1] m 0) / sqrt (2 / 3 + 0.64), (at' [0.5, -1, 0.5] f 0 + at' [-1, 1] c 0) / sqrt (0.5 + 1))

-- ---- 因子分析：主因子法（共通性の推定 → 固有ベクトル → 共通性…をくり返す）と、バリマックス回転。軸は 2 本
top2 :: Eig -> Pts                            -- 固有ベクトル × √固有値（大きいほうから 2 つ）
top2 e = U.generate (U.length (eVals e)) (\i -> (one 0 i, one 1 i))
  where one c i = ixM (eVecs e) c i * sqrt (max 0 (ix (eVals e) c))

-- ---- 地図づくり（多次元尺度構成法）の道具
distTable :: Pts -> Mat
distTable p = mat n n (\i j -> let { (a, b) = pt p i; (c, d) = pt p j } in hypot (a - c) (b - d))
  where n = U.length p

doubleCentre :: Mat -> Mat                    -- −1/2 × 2 乗した距離から、行の平均・列の平均を引き、全体の平均を足す
doubleCentre d = mat n n (\i j -> ixM s i j - ix m i - ix m j + g)
  where
    n = V.length d
    s = V.map (U.map (\v -> negate v * v / 2)) d
    m = U.convert (V.map meanV s)
    g = meanV m

data Mds = Mds { mdB :: !Mat, mdVals :: !Vec, mdP :: !Pts }

classicalMds :: Mat -> Mds                    -- 古典的 MDS：二重中心化 → 固有ベクトル × √固有値
classicalMds d = Mds b (eVals e) (top2 e)
  where b = doubleCentre d
        e = eigSym b

meanP :: Pts -> P2
meanP p = (meanV (U.map fst p), meanV (U.map snd p))

centred :: Pts -> Pts
centred p = let (mx, my) = meanP p in U.map (\(a, b) -> (a - mx, b - my)) p

data Lap = Lap { lapP :: !Pts, lapRms :: !Double }   -- 重ねた点と、ずれの大きさ ÷ お手本の広がり

procrustes :: Bool -> Pts -> Pts -> Lap       -- p を回転・裏返し（useScale なら拡大も）で t0 に重ねる
procrustes useScale p t0 = snd (if fst b < fst a then b else a)
  where
    a = try' 1
    b = try' (-1)
    c0 = centred p
    t = centred t0
    (mx, my) = meanP t0
    size = U.foldl' (\s (u, v) -> s + (u * u + v * v)) 0
    ssa = size c0
    try' f = (e, Lap (U.map (\(u, v) -> (u + mx, v + my)) q) (sqrt (e / size t)))
      where
        fp = U.map (\(u, v) -> (u, f * v)) c0
        c = U.foldl' (+) 0 (U.zipWith (\(u, v) (x, y) -> u * x + v * y) fp t)
        s = U.foldl' (+) 0 (U.zipWith (\(u, v) (x, y) -> u * y - v * x) fp t)
        r = let h = hypot c s in if h == 0 then 1 else h
        k = if useScale && ssa > 0 then r / ssa else 1
        q = U.map (\(u, v) -> ((k * (c * u - s * v)) / r, (k * (s * u + c * v)) / r)) fp
        e = U.foldl' (+) 0 (U.zipWith (\(u, v) (x, y) -> sq (u - x) + sq (v - y)) q t)

-- 植えた地図：12 個のカップの本当の場所 (温かみ, はなやかさ)（少しだけ不規則にずらす）
cupPlaces :: Pts
cupPlaces = centred (U.imap (\i (a, b) -> (a + 0.6 * (uniAt s (2 * i) - 0.5), b + 0.9 * (uniAt s (2 * i + 1) - 0.5))) cupTruth)
  where s = seedOf 77

-- ---- カップの絵（gloss にはグラデーションがないので、細いたての帯を並べて丸みを出す）
drawCup :: Int -> Float -> Float -> Float -> Picture   -- カップ o を、中心 (x, y)、高さ s で
drawCup o x y s = Translate x y (Scale s s (fromMaybe Blank (cupPics V.!? (2 * o + (if s < 36 then 0 else 1)))))

drawCupA :: Double -> Int -> Float -> Float -> Float -> Picture   -- すけたカップ（濃さ al）
drawCupA al o x y s = if al >= 1 then drawCup o x y s else Translate x y (Scale s s (cupShape (d2f al) (s >= 36) (cupOf o)))

cupPics :: V.Vector Picture                   -- 12 個 ×（小さい絵・大きい絵）。1 度だけ作って使い回す
cupPics = V.fromList [ cupShape 1 big (cupOf o) | o <- [0 .. 11], big <- [False, True] ]

cupShape :: Float -> Bool -> Cup -> Picture   -- 高さ 1 のカップ
cupShape al big (Cup form colr mt) = Pictures ([ rgba (80, 66, 40) 0.16 (ellP 0.04 (bot + 0.02) (bw + 0.14) 0.05), handle, body ] ++ [ shine | big ] ++ [rim])
  where
    rgba c a p = Color (colA (255 * a * al) c) p
    white = (255, 255, 255)
    b = if colr == 0 then (219, 178, 104) else (122, 52, 90)
    lite = mixCol b (255, 250, 235) 0.42
    dark = mixCol b (30, 22, 26) 0.38
    tw = at' [0.44, 0.33, 0.45] form 0.4
    bw = at' [0.2, 0.31, 0.27] form 0.3
    top = -0.36
    bot = 0.42
    rh = if form == 2 then 0.07 else 0.085
    strokeU w ps = Pictures (zipWith (thickLine w) ps (drop 1 ps))
    -- 取っ手（角ばったカップには、ない）
    handle = case form of
      0 -> hCol (strokeU 0.075 [ (0.42 + 0.15 * cos t * cos 0.2 - 0.17 * sin t * sin 0.2, -0.08 + 0.15 * cos t * sin 0.2 + 0.17 * sin t * cos 0.2) | k <- [0 .. 14 :: Int], let t = -1.9 + 4.1 * i2f k / 14 ])
      1 -> hCol (strokeU 0.045 [(tw - 0.01, -0.22), (tw + 0.17, -0.18), (tw + 0.13, 0.18), (tw - 0.02, 0.2)])
      _ -> Blank
    hCol = if mt == 1 then rgba (mixCol b white 0.35) 0.75 else rgba (mixCol b dark 0.35) 1
    -- 胴の輪郭（どの形も、へこみのない多角形）
    outline = case form of
      0 -> let side = [ (bez3 (-tw) (-tw - 0.02) (-bw - 0.13) (-bw) u, bez3 top 0.12 (bot - 0.02) bot u) | k <- [0 .. 10 :: Int], let u = i2f k / 10 ]
           in side ++ reverse [ (negate u, v) | (u, v) <- side ]
      1 -> [(-tw, top)] ++ [ (bw * (2 * u - 1), bot + 0.1 * u * (1 - u)) | k <- [0 .. 8 :: Int], let u = i2f k / 8 ] ++ [(tw, top)]
      _ -> [(-tw, top), (-bw, bot), (-bw * 0.45, bot + 0.035), (bw * 0.45, bot + 0.035), (bw, bot), (tw, top)]
    bez3 p0 p1 p2 p3 u = let w = 1 - u in w * w * w * p0 + 3 * w * w * u * p1 + 3 * w * u * u * p2 + u * u * u * p3
    clipBand x0 x1 = clipHalf (\(u, _) -> u - x0) . clipHalf (\(u, _) -> x1 - u)
    shades = if big then 14 else 5 :: Int
    body
      | mt == 0 = Pictures ([ rgba (clayAt ((i2d k + 0.5) / i2d shades)) 1 (Polygon (clipBand (xs k) (if al < 1 then xs (k + 1) else tw + 1) outline)) | k <- [0 .. shades - 1] ] ++ facets ++ [ Pictures (speckles ++ [glaze]) | big ])
      | otherwise = Pictures (rgba b 0.38 (Polygon outline) : [ rgba b a (Polygon (clipBand x0 x1 outline)) | (x0, x1, a) <- [(-1, -tw * 0.86, 0.34), (-1, -tw * 0.7, 0.2), (tw * 0.6, 1, 0.16), (tw * 0.78, 1, 0.26), (tw * 0.9, 1, 0.3)] ] ++ facets)
    xs k = -tw + 2 * tw * i2f k / i2f shades
    clayAt u                                  -- 土もの：左のふちから、明るい所、もとの色、暗い右へ
      | u < 0.3 = mixCol (mixCol b dark 0.35) lite (u / 0.3)
      | u < 0.62 = mixCol lite b ((u - 0.3) / 0.32)
      | otherwise = mixCol b dark ((u - 0.62) / 0.38)
    facets
      | form /= 2 = []
      | otherwise = [ rgba c 0.2 (Polygon [(k * tw, top), (k * tw * 0.45, top), (k * bw * 0.45, bot + 0.035), (k * bw, bot)]) | (k, c) <- [(-1, white), (1, (30, 15, 25))] ]
    speckles = [ rgba dark 0.5 (rectTL u v 0.014 0.012) | i <- [0 .. 25 :: Int], let u = -0.44 + 0.88 * fract (i2f i * 0.618034), let v = top + 0.06 + 0.7 * fract (i2f i * 0.754877), abs u < tw - (tw - bw) * ((v - top) / (bot - top)) - 0.02 ]
    glaze = rgba (mixCol lite white 0.3) 0.55 (Polygon (clipHalf (\(_, v) -> top + 0.11 - v) outline))
    shine = if mt == 1 then rgba white 0.7 (Polygon [(-tw * 0.72, top + 0.1), (-tw * 0.55, top + 0.1), (-bw * 0.62, bot - 0.1), (-bw * 0.8, bot - 0.1)]) else Blank
    ring' = if form == 2 then [(-tw, top), (-tw * 0.45, top - rh), (tw * 0.45, top - rh), (tw, top), (tw * 0.45, top + rh), (-tw * 0.45, top + rh)] else ellPts 0 top tw rh
    rim = Pictures [ (if mt == 1 then rgba (mixCol b white 0.6) 0.55 else rgba (mixCol b (20, 14, 16) 0.55) 1) (Polygon ring')
                   , (if mt == 1 then rgba (mixCol b white 0.25) 1 else rgba lite 1) (strokeU 0.022 (ring' ++ take 1 ring')) ]

-- へこみのない多角形を、f >= 0 の側だけに切る
clipHalf :: (Point -> Float) -> [Point] -> [Point]
clipHalf f ps = concat (zipWith edge ps (drop 1 ps ++ take 1 ps))
  where
    edge p@(x0, y0) q@(x1, y1)
      | a >= 0 && b >= 0 = [p]
      | a >= 0 = [p, cut]
      | b >= 0 = [cut]
      | otherwise = []
      where { a = f p; b = f q; t = a / (a - b); cut = (x0 + (x1 - x0) * t, y0 + (y1 - y0) * t) }

ellPts :: Float -> Float -> Float -> Float -> [Point]   -- だ円の輪郭
ellPts cx cy rx ry = [ (cx + rx * cos t, cy + ry * sin t) | k <- [0 .. 23 :: Int], let t = 2 * pi * i2f k / 24 ]

ellP :: Float -> Float -> Float -> Float -> Picture     -- 塗ったただ円
ellP cx cy rx ry = Polygon (ellPts cx cy rx ry)

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env ps = Translate (negate (envW env) / 2) (envH env / 2) (Scale 1 (-1) (Pictures (Color (col paperC) (rectTL 0 0 (envW env) (envH env)) : ps)))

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

mousePos :: Env -> (Float, Float)             -- p5.js の mouseX, mouseY
mousePos env = let (mx, my) = envMouse env in (mx + envW env / 2, envH env / 2 - my)

-- 画面の文字は ASCII だけ
asciiText :: String -> String
asciiText = concatMap (\c -> case c of { '∞' -> "inf"; '−' -> "-"; _ -> [c] })

-- 大きさ sz・色 c の文字。(x, y) は文字の下の線の左はし・まん中・右はし
txt, txtC, txtR :: Float -> RGB -> Float -> Float -> String -> Picture
txt sz c x y s = Translate x y (Scale 1 (-1) (label 0 0 sz (col c) (asciiText s)))
txtC sz c x y s = txt sz c (x - textW s sz / 2) y s
txtR sz c x y s = txt sz c (x - textW s sz) y s

textW :: String -> Float -> Float             -- 文字の幅（だいたい）
textW s size = i2f (length (asciiText s)) * size * 0.72

-- 左上の見出しと操作の説明（3 つの空白で区切った項目ごとに折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (Pictures [ txt 20 inkC (32 + d) 40 t | d <- [0, 0.7] ] : [ txt 14 dimC 32 (64 + 20 * i2f i) l | (i, l) <- zip [0 ..] (go "" (items s)) ])
  where
    items q = case q of
      "" -> []
      _ -> let (a, rest) = cut q in a : items rest
    cut q = case q of
      (' ' : ' ' : ' ' : rest) -> ("", dropWhile (== ' ') rest)
      (c : rest) -> let (a, r) = cut rest in (c : a, r)
      [] -> ("", "")
    go cur [] = [ cur | not (null cur) ]
    go cur (it : its)
      | null cur = go it its
      | textW (cur ++ "    " ++ it) 14 <= envW env - 64 = go (cur ++ "    " ++ it) its
      | otherwise = cur : go it its

footNote :: Env -> String -> Picture
footNote env = txt 14 dimC 32 (envH env - 16)

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

sheetBox :: Float -> Float -> Float -> Float -> Picture -- 標本カード（うすい影と、紙の色の四角）
sheetBox x y w h = Pictures [Color (colA 26 (120, 104, 70)) (rectTL (x + 3) (y + 4) w h), Color (col sheetC) (rectTL x y w h), Color (col ruleC) (frameTL 1 x y w h)]

-- 色の表：左上 (x, y)、升目 cw × ch、nr 行 nc 列
heatGrid :: Float -> Float -> Float -> Float -> Int -> Int -> (Int -> Int -> RGB) -> Picture
heatGrid x y cw ch nr nc f = Pictures [ Color (col (f i j)) (rectTL (x + i2f j * cw) (y + i2f i * ch) (cw - 1) (ch - 1)) | i <- [0 .. nr - 1], j <- [0 .. nc - 1] ]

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
drawSelfTest env rs = txtR 14 (if all snd rs then mossC else badC) (envW env - 32) (envH env - 16) (selfTestLine rs)
