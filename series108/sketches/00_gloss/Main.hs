-- ============================================
-- 00 つやはどこに見える ─ でこぼこの面に光をあて、画素の明るさの分布（ヒストグラム）を調べる。
--   明るさ = 地の明るさ（拡散）+ つやの強さ × ハイライト（鏡面）
-- つやを強くすると、ごく明るい画素が少しだけふえて、分布が右へすそを引く（ゆがみ = 歪度がふえる）。
-- でも「ゆがみ = つや」ではない。画素の場所をばらばらに並べ替えても、ゆがみは同じなのに、つやは消える。
-- ← → つやの強さ　↑↓ ハイライトの鋭さ　1〜4 大きく見る絵　N 別の面　A 自動　R はじめから　S 画面を保存（SVG）
-- （光のあたり方の計算のつづきは series85、画像の特徴は series86）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl')
import Data.Maybe (fromMaybe)
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Int (Int32)
import Data.Word (Word32, Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

wP, hP, nP :: Int                             -- 画素の数
wP = 240
hP = 150
nP = wP * hP

aspP, ampB :: Double
aspP = 1.6
ampB = 0.45                                   -- ★ でこぼこの傾き（大きいほど、ごつごつ）

views :: [String]
views = ["no gloss", "this surface", "shuffled", "moved"]

data World = World
  { wCom :: !Com, wKs, wPw :: !Double, wSeed, wView :: !Int, wAz, wClock :: !Double
  , wNrm :: !Norms, wPerm :: !(U.Vector Int), wDif, wSpe :: !Vec }   -- 法線、並べ替えの順、拡散と鏡面の板

start00 :: World
start00 = relight (remake (World com0 0.5 50 7 1 (-2.2) 0 U.empty U.empty U.empty U.empty))

remake, relight :: World -> World
remake w = w { wNrm = surface (wSeed w), wPerm = shuffledV (wSeed w + 100) nP }
relight w = let (d, s) = lightUp (wNrm w) (lightAt (wAz w) 0.72) (wPw w) in w { wDif = d, wSpe = s }

surface :: Int -> Norms
surface seed = bumpNormals (bumpWaves seed 16 2.2 6.5 aspP) wP hP ampB aspP

lightUp :: Norms -> L3 -> Double -> (Vec, Vec)   -- 拡散 D と鏡面 S を、別々に計算しておく
lightUp ns l p = U.unzip (U.map (\n -> (0.05 + 0.6 * diffPart n l, specFast cut n hv p)) ns)
  where { hv = halfVec l; cut = specCut p }

shiftIdx :: Int -> Int                        -- 右下へずらした場所
shiftIdx o = let (y, x) = o `quotRem` wP in ((y + 50) `rem` hP) * wP + ((x + 80) `rem` wP)

-- 絵 v の画素 o：(拡散, 鏡面 × 強さ)
pixelOf :: World -> Int -> Int -> (Double, Double)
pixelOf w v o = case v of
  0 -> (U.unsafeIndex d o, 0)
  1 -> (U.unsafeIndex d o, k * U.unsafeIndex s o)
  2 -> let q = U.unsafeIndex (wPerm w) o in (U.unsafeIndex d q, k * U.unsafeIndex s q)
  _ -> (U.unsafeIndex d o, k * U.unsafeIndex s (shiftIdx o))
  where { d = wDif w; s = wSpe w; k = wKs w }

-- D と S の「平均からのずれ」の 2 乗と 3 乗の平均。これだけで、どの強さ k のゆがみもすぐ出せる
data Moms = Moms !Double !Double !Double !Double !Double !Double !Double

momsOf :: Vec -> Vec -> Moms
momsOf ds ss = let Moms a b c d e f g = go 0 (Moms 0 0 0 0 0 0 0) in Moms (a / n) (b / n) (c / n) (d / n) (e / n) (f / n) (g / n)
  where
    len = U.length ds
    n = i2d len
    md = meanV ds
    ms = meanV ss
    go !i m@(Moms a b c d e f g)
      | i >= len = m
      | otherwise = let { x = U.unsafeIndex ds i - md; y = U.unsafeIndex ss i - ms; xx = x * x; yy = y * y } in go (i + 1) (Moms (a + xx) (b + x * y) (c + yy) (d + xx * x) (e + xx * y) (f + x * yy) (g + yy * y))

skewAt :: Moms -> Double -> Double
skewAt (Moms a b c d e f g) k = if v > 1e-15 then (d + 3 * k * e + 3 * k * k * f + k * k * k * g) / v ** 1.5 else 0
  where v = a + 2 * k * b + k * k * c

lumOf :: Vec -> Vec -> Double -> Vec
lumOf d s k = U.zipWith (\p q -> p + k * q) d s

nextCorr :: Vec -> Double                     -- となりの画素との相関
nextCorr a = corrOf (U.map (ix a) os) (U.map (\o -> ix a (o + 1)) os)
  where os = U.fromList [ j * wP + i | j <- [0, 3 .. hP - 1], i <- [0, 2 .. wP - 2] ]

hist80 :: Vec -> Vec                          -- 明るさ 0〜1.6 を 80 に分けた数（いちばん多い所を 1 に）
hist80 a = U.map (/ max 1 (U.maximum h)) h
  where h = U.accumulate (+) (U.replicate 80 0) (U.map (\v -> (max 0 (min 79 (floor (v * 50))), 1)) a)

main :: IO ()
main = runSketch (sketch "108-00 Gloss" start00)
  { skBack  = col linenC
  , skStart = \_ -> printSelfTest selfTest >> pure start00
  , skStep  = \_ dt w -> pure (step (secs dt) w)
  , skDraw  = draw
  , skEvent = event }

step :: Double -> World -> World
step dt w0 = relight (if cAuto (wCom w0) then demo else w1)
  where
    w1 = w0 { wAz = wAz w0 + dt * 0.35 }
    c = let q = wClock w0 + dt in if q >= 20 then q - 20 else q
    demo | c < 10 = w1 { wClock = c, wView = 1, wKs = 0.6 - 0.6 * cos (2 * pi * c / 10) }
         | otherwise = w1 { wClock = c, wKs = 0.9, wView = if c < 14 then 2 else if c < 17 then 1 else 3 }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Where do we see gloss?"
      ("left/right: gloss strength " ++ fmtN ks 2 ++ "   up/down: sharpness " ++ fmtN (wPw w) 0 ++ "   1-4: large picture   N: new surface   A: auto   R: restart   S: save")
  , paint (wView w) 1 x0 y0 bw bh
  , txt 14 inkC x0 (y0 + bh + 25) ("Large: " ++ at' views (wView w) "")
  , txtR 14 dimC (x0 + bw) (y0 + bh + 25) note
  , Pictures (map thumb [0 .. 3])
  , plotAxes g "number of pixels (the peak = 1)" "pixel brightness" [0, 0.5, 1, 1.5] []
  , Color (colA 170 terraC) (Pictures [ rectTL (gx g + i2f i / 80 * gw g) (gY g v) (gw g / 80 + 0.3) (gy g + gh g - gY g v) | (i, v) <- zip [0 :: Int ..] (U.toList hb) ])
  , drawCurve g slateC 2 [ ((i2d i + 0.5) / 50, v) | (i, v) <- zip [0 :: Int ..] (U.toList ha) ]
  , legend (gx g + gw g - 160) (gy g + 16) [(slateC, "no gloss"), (terraC, "this surface")]
  , if ks > 0.55 then txt 14 terraC (gx g + gw g * 0.5) (gy g + gh g * 0.62) "<- a long tail" else Blank
  , plotAxes g2 "skewness" "gloss strength" [0, 0.5, 1, 1.5] [-1, 0, 1, 2, 3]
  , Color (col lineC) (Line [(gx g2, gY g2 0), (gx g2 + gw g2, gY g2 0)])
  , drawCurve g2 terraC 3 [ (k, skewAt m k) | i <- [0 .. 50 :: Int], let k = 0.03 * i2d i ]
  , dotAt g2 (col deepC) 14 ks now
  , txt 16 deepC (gX g2 ks + (if ks > 1.2 then -56 else 12)) (gY g2 now + 24) (fmtN now 2)
  , txt 14 inkC gx0' y3 "neighbour correlation"
  , txt 14 terraC gx0' (y3 + 21) ("this " ++ fmtN (nextCorr l1) 2)
  , txt 14 slateC (gx0' + 130) (y3 + 21) ("shuffled " ++ fmtN (nextCorr (U.backpermute l1 (wPerm w))) 2)
  , para gx0' (y3 + 46) gwd dimC "Skewness only counts pixels. Gloss also needs highlights in the right places."
  , autoBadge env (wCom w), drawSelfTest env selfTest ]
  where
    ks = wKs w
    bw = min (envW env * 0.55) ((envH env - 330) * 1.6)
    bh = bw / 1.6
    (x0, y0) = (30, 98)
    m = momsOf (wDif w) (wSpe w)
    now = skewAt m ks
    l1 = lumOf (wDif w) (wSpe w) ks
    ha = hist80 (wDif w)
    hb = hist80 l1
    gx0' = x0 + bw + 74
    gwd = envW env - gx0' - 36
    g = G gx0' 122 gwd ((envH env - 420) * 0.6) 0 1.6 0 1
    g2 = G gx0' (gy g + gh g + 70) gwd ((envH env - 420) * 0.47) 0 1.5 (-1) 3
    y3 = gy g2 + gh g2 + 50
    note = at' ["gloss set to 0", "highlights follow the slopes", "same pixels, only the places changed", "same highlights, in the wrong places"] (wView w) ""
    -- 絵 v を、画素を k つおきに拾って描く
    paint v k x y pw ph = imgAt x y pw ph (wP `quot` k) (hP `quot` k) (\i j -> let (d, s) = pixelOf w v (j * k * wP + i * k) in lightPix (0.74 * d * 1.05 + s) (0.34 * d * 1.05 + s) (0.2 * d * 1.05 + s))
    tw = (bw - 48) / 4
    th = tw / 1.6
    y1 = y0 + bh + 40
    thumb v = Pictures
      [ paint v 2 x y1 tw th
      , if on then Color (col deepC) (frameTL 4 (x - 3) (y1 - 3) (tw + 6) (th + 6)) else Blank
      , txt 14 (if on then inkC else dimC) x (y1 + th + 22) (show (v + 1) ++ " " ++ at' views v "")
      , txt 14 (if on then terraC else dimC) x (y1 + th + 43) ("skew " ++ fmtN sk 2) ]
      where
        x = x0 + i2f v * (tw + 16)
        on = v == wView w
        sk | v == 0 = skewAt m 0
           | v < 3 = now
           | otherwise = skewOf (lumOf (wDif w) (U.generate nP (\o -> U.unsafeIndex (wSpe w) (shiftIdx o))) ks)

event :: Env -> Event -> World -> IO World
event env ev w = case (clickOf env ev, keyOf ev) of
  (Just _, _) -> pure (hand w { wView = (wView w + 1) `mod` 4 })
  (_, Just k) -> fromMaybe (pure (key k)) (commonKey "gloss" env k wCom (\c q -> q { wCom = c }) (const start00) draw w)
  _ -> pure w
  where
    hand q = q { wCom = manual (wCom q) }
    key k = case k of
      KL -> hand w { wKs = max 0 (wKs w - 0.1) }
      KR -> hand w { wKs = min 1.5 (wKs w + 0.1) }
      KU -> hand w { wPw = min 120 (wPw w + 10) }
      KD -> hand w { wPw = max 10 (wPw w - 10) }
      KC c | c >= '1' && c <= '4' -> hand w { wView = fromEnum c - fromEnum '1' }
      KC 'n' -> hand (relight (remake w { wSeed = wSeed w `mod` 99 + 1 }))
      _ -> w

-- ---------- やってみよう ----------
-- 1. ← → でつやを 0 から上げていこう。「つやがある」と感じるのは、ゆがみがいくつくらいのとき？
-- 2. 3（並べ替え）と 2 を行き来しよう。ヒストグラムは変わらない。なくなったのは何？
-- 3. ↑↓ で鋭さを変えよう。にじんだハイライトと鋭いハイライトでは、どんな材料に見える？
-- 4. ★ ampB を 0.15 や 0.9 にすると、同じつやの強さでも見え方は変わる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("同じ面で、つやの強さを上げるほど、ゆがみがふえる（3 つの面 × 2 つの鋭さ）", length runs == 6 && and [ and (zipWith (<) v (drop 1 v)) | (v, _) <- runs ])
  , ("つや 0 → 1 で、ゆがみは 1 より大きくふえる", and [ at' v 4 0 - at' v 0 0 > 1 | (v, _) <- runs ])
  , ("まとめて計算したゆがみ = 画素から直接計算したゆがみ", maxOf (map snd runs) < 1e-4)
  , ("並べ替え：どの画素も 1 回ずつ使い、ゆがみは同じ", U.accumulate (+) (U.replicate nP 0) (U.map (\i -> (i, 1)) p) == U.replicate nP (1 :: Int) && near (skewOf a) (skewOf b) 1e-7)
  , ("並べ替えると、となりの画素との相関は、ほぼ 1 からほぼ 0 へ", nextCorr a > 0.8 && abs (nextCorr b) < 0.05)
  , ("ゆがみの計算：左右対称なら 0、指数分布なら約 2", near (skewOf (U.generate 200 (\i -> if odd i then 1 else 3))) 0 1e-9 && near (skewOf (U.generate 4000 (\i -> negate (log (1 - (i2d i + 0.5) / 4000))))) 2 0.05)
  , ("同じ種なら、同じ面", hashOf 7 == hashOf 7 && hashOf 7 /= hashOf 8) ]
  where
    runs = [ ([ skewAt m k | k <- [0, 0.1, 0.25, 0.5, 1, 1.5] ], abs (skewAt m 0.5 - skewOf (lumOf d s 0.5)))
           | sd <- [7, 1, 23], q <- [20, 60], let { (d, s) = lightUp (surface sd) (lightAt (-2.2) 0.72) q; m = momsOf d s } ]
    a = let (d, s) = lightUp (surface 23) (lightAt (-2.2) 0.72) 60 in lumOf d s 0.8
    p = shuffledV 5 nP
    b = U.backpermute a p
    hashOf s = intHash [waveFlat (bumpWaves s 16 2.2 6.5 1.6)]

-- ==================================================
-- ここから下は「質感の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（布と石：生成りの麻、石板のねずみ色、素焼きの赤茶、うす青の釉薬）
type Vec = U.Vector Double                    -- 数の列

type P2 = (Double, Double)                    -- 平面の点（負荷量なら、軸 1 と軸 2 の目もり）

type RGB = (Float, Float, Float)

linenC, panelC, lineC, inkC, dimC, terraC, glazeC, deepC, slateC, ochreC, okC, badC, skinC, skinLiteC, whiteC :: RGB
linenC = (233, 226, 212)                      -- 背景（生成りの麻）
panelC = (248, 244, 236)
lineC = (208, 198, 181)
inkC = (46, 54, 64)                           -- 文字（石板の濃いねずみ色）
dimC = (104, 99, 92)
terraC = (178, 88, 56)
glazeC = (132, 176, 190)
deepC = (40, 108, 128)
slateC = (98, 112, 126)
ochreC = (192, 144, 70)
okC = (46, 112, 92)
badC = (186, 40, 40)
skinC = (222, 166, 140)
skinLiteC = (240, 206, 188)
whiteC = (255, 255, 255)

type L3 = (Double, Double, Double)            -- 光の量（赤・緑・青。1 が白）や、向き (x, y, z)

sq :: Double -> Double
sq v = v * v

secs :: Float -> Double                       -- 1 フレームの長さ（長すぎるときは 0.05 秒で切る）
secs dt = clampv (realToFrac dt) 0 0.05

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

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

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

near :: Double -> Double -> Double -> Bool    -- a と b の差が tol 以内
near a b tol = isFin a && abs (a - b) <= tol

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

-- 目もりの数字（有効数字 3 桁、小数 2 桁まで。うしろの 0 は書かない）
tickN :: Double -> String
tickN v = if '.' `elem` s then dropEnd (== '.') (dropEnd (== '0') s) else s
  where s = fmtN (roundPrec 3 v) 2
        dropEnd p = reverse . dropWhile p . reverse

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

rndRange :: Double -> Double -> R Double
rndRange a b = fmap (\u -> a + (b - a) * u) rnd

-- 0〜n−1 をでたらめに並べる（後ろから順に入れかえる。長い列でも速い）
shuffledV :: Int -> Int -> U.Vector Int
shuffledV seed n = U.modify (\p -> forM_ [n - 1, n - 2 .. 1] (\i -> M.unsafeSwap p i (min i (floorI (uniAt s (n - 1 - i) * i2d (i + 1)))))) (U.enumFromN 0 n)
  where s = seedOf seed

-- ---- 統計の小さな道具
corrOf :: Vec -> Vec -> Double                -- 相関係数（−1〜1）
corrOf a b = if saa > 0 && sbb > 0 then sab / sqrt (saa * sbb) else 0
  where
    ma = meanV a
    mb = meanV b
    sab = U.sum (U.zipWith (\u v -> (u - ma) * (v - mb)) a b)
    saa = U.sum (U.map (\u -> sq (u - ma)) a)
    sbb = U.sum (U.map (\v -> sq (v - mb)) b)

skewOf :: Vec -> Double                       -- ゆがみ（歪度）：右に長いすそなら ＋
skewOf a = if v > 1e-18 then t / v ** 1.5 else 0
  where
    m = meanV a
    n = i2d (max 1 (U.length a))
    v = U.foldl' (\s q -> s + sq (q - m)) 0 a / n
    t = U.foldl' (\s q -> let d = q - m in s + d * d * d) 0 a / n

-- ---- 値を 1e-6 に丸めた整数の列のハッシュ（FNV-1a 32 ビット）。同じ中身なら同じ数
intHash :: [Vec] -> Word32
intHash = foldl' (U.foldl' byte4) 0x811c9dc5
  where byte4 h v = let q = fromIntegral (fromIntegral (jsRound (v * 1e6)) :: Int32) :: Word32
                    in foldl' (\g k -> (g `xor` ((q `shiftR` (8 * k)) .&. 255)) * 16777619) h [0 .. 3]

-- ---- 小さな画素の板。光の量（0〜1）を画面の値に直して、引きのばして描く
type Pix = (Word8, Word8, Word8)

gamTab :: U.Vector Word8                      -- 光の量（0〜1）→ 画面の値の表
gamTab = U.generate 4097 (\i -> fromIntegral (jsRound (255 * (i2d i / 4096) ** (1 / 2.2))))

toByte :: Double -> Word8
toByte v = U.unsafeIndex gamTab (if not (v > 0) then 0 else if v >= 1 then 4096 else truncate (v * 4096))

lightPix :: Double -> Double -> Double -> Pix
lightPix r g b = let { !p = toByte r; !q = toByte g; !s = toByte b } in (p, q, s)

-- 画素の板（pw × ph）を、左上 (x, y)、幅 w、高さ h に引きのばす
imgAt :: Float -> Float -> Float -> Float -> Int -> Int -> (Int -> Int -> Pix) -> Picture
imgAt x y w h pw ph f = placeImg x y w h (unitImg pw ph f)

unitImg :: Int -> Int -> (Int -> Int -> Pix) -> Picture   -- 1 × 1 の大きさの絵（中心が原点）。使い回すときは、これを取っておく
unitImg pw ph f = let !p = pixelImage pw ph 1 f in Scale (1 / i2f pw) (-1 / i2f ph) p

placeImg :: Float -> Float -> Float -> Float -> Picture -> Picture
placeImg x y w h = Translate (x + w / 2) (y + h / 2) . Scale w h

-- ---- でこぼこの面と光。面の高さは、向きのちがう波の足し算（はしとはしがつながる）
data Wave4 = Wave4 { wvX, wvY :: !Int, wvPh, wvH :: !Double }   -- 横の回数、たての回数、ずれ、高さ

bumpWaves :: Int -> Int -> Double -> Double -> Double -> [Wave4]
bumpWaves seed n kLo kHi asp = withSeed seed (go n [])
  where
    go k acc
      | k <= (0 :: Int) = pure (reverse acc)
      | otherwise = do
          a <- fmap (2 * pi *) rnd
          q <- rndRange kLo kHi
          ph <- fmap (2 * pi *) rnd
          let kx = jsRound (q * cos a * asp)
              ky = jsRound (q * sin a)
          if kx /= 0 || ky /= 0 then go (k - 1) (Wave4 kx ky ph (1 / hypot (i2d kx / asp) (i2d ky)) : acc) else go k acc

waveFlat :: [Wave4] -> Vec                    -- 波の数を 1 列に（同じ面かどうかをくらべるため）
waveFlat ws = U.fromList (concat [ [i2d (wvX w), i2d (wvY w), wvPh w, wvH w] | w <- ws ])

type Norms = U.Vector L3                      -- 画素ごとの法線（面に垂直な、長さ 1 の向き）

-- 面の傾き → 上向きの法線。amp = 傾きの大きさ
bumpNormals :: [Wave4] -> Int -> Int -> Double -> Double -> Norms
bumpNormals ws w h amp asp = U.generate (w * h) one
  where
    n = length ws
    sc = amp * sqrt 2 / sqrt (i2d n)
    xs = U.concat [ U.generate w (\i -> cos (2 * pi * i2d (wvX q) * i2d i / i2d w)) | q <- ws ]
    ys = U.concat [ U.generate w (\i -> sin (2 * pi * i2d (wvX q) * i2d i / i2d w)) | q <- ws ]
    ph q j = 2 * pi * i2d (wvY q) * i2d j / i2d h + wvPh q
    cs = U.concat [ U.generate h (cos . ph q) | q <- ws ]
    ss = U.concat [ U.generate h (sin . ph q) | q <- ws ]
    ax = U.fromList [ wvH q * i2d (wvX q) / asp | q <- ws ]
    ay = U.fromList [ wvH q * i2d (wvY q) | q <- ws ]
    one o = go 0 0 0
      where
        (j, i) = o `quotRem` w
        go !k !gx' !gy'
          | k >= n = let { a = negate gx' * sc; b = negate gy' * sc; q = 1 / sqrt (a * a + b * b + 1) } in (a * q, b * q, q)
          | otherwise =
              let v = U.unsafeIndex xs (k * w + i) * U.unsafeIndex cs (k * h + j) - U.unsafeIndex ys (k * w + i) * U.unsafeIndex ss (k * h + j)
              in go (k + 1) (gx' + U.unsafeIndex ax k * v) (gy' + U.unsafeIndex ay k * v)

unitV :: L3 -> L3
unitV (a, b, c) = let { r = sqrt (a * a + b * b + c * c); n = if r > 0 then r else 1 } in (a / n, b / n, c / n)

halfVec :: L3 -> L3                           -- 光の向き L と目の向き (0, 0, 1) のまん中
halfVec (a, b, c) = unitV (a, b, c + 1)

lightAt :: Double -> Double -> L3             -- 方位 az、高さ el [ラジアン]
lightAt az el = (cos el * cos az, cos el * sin az, sin el)

diffPart :: L3 -> L3 -> Double                -- 拡散：どこから見ても同じ明るさ（ランバート）
diffPart (a, b, c) (x, y, z) = let v = a * x + b * y + c * z in if v > 0 then v else 0

-- 絵をかくときの鏡面。10^-6 より暗い所は 0 とみなして、計算を飛ばす（cut = specCut p）
specFast :: Double -> L3 -> L3 -> Double -> Double
specFast cut (a, b, c) (x, y, z) p = let v = a * x + b * y + c * z in if v > cut then exp (p * log v) else 0

specCut :: Double -> Double
specCut p = 1e-6 ** (1 / p)

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

unitPos :: Double -> Double -> Double -> Float
unitPos v a b = d2f (clampv ((v - a) / (b - a)) (-0.02) 1.02)

gX, gY :: G -> Double -> Float
gX g v = gx g + unitPos v (gx0 g) (gx1 g) * gw g
gY g v = gy g + gh g - unitPos v (gy0 g) (gy1 g) * gh g

-- カード・題（左上）・横軸の名前（右下）・目もりの数字
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g ttl xl xt yt = Pictures
  [ panelBox (gx g) (gy g) (gw g) (gh g)
  , Pictures [ txtC 14 dimC (gX g v) (gy g + gh g + 19) (tickN v) | v <- xt ]
  , Pictures [ txtR 14 dimC (gx g - 6) (gY g v + 5) (tickN v) | v <- yt ]
  , txt 14 inkC (gx g) (gy g - 10) ttl
  , txtR 14 dimC (gx g + gw g) (gy g + gh g + 38) xl ]

-- 折れ線。gloss の Line は細いので、太さ w のかわりに少しずつずらして重ねる（太い線は、線分ごとの四角）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) | w > 3.2 -> thickPath w pts
              | otherwise -> Pictures [ Translate dx dy (Line pts) | (dx, dy) <- shifts ]
  _ -> Blank
  where shifts | w <= 1.2 = [(0, 0)]
               | w <= 1.7 = [(0, 0), (0.4, 0.6)]
               | w <= 2.2 = [(-0.5, -0.5), (0.5, -0.5), (0.5, 0.5), (-0.5, 0.5)]
               | otherwise = [ (u, v) | u <- [-0.9, 0, 0.9], v <- [-0.9, 0, 0.9] ]

-- 値 (vx, vy) の位置に直径 d の点
dotAt :: G -> Color -> Float -> Double -> Double -> Picture
dotAt g c d vx vy = Color c (circleAt (gX g vx) (gY g vy) d)

-- (横の値, たての値) の列を折れ線に（長いときは間引いて 700 点まで）
drawCurve :: G -> RGB -> Float -> [P2] -> Picture
drawCurve g c sw ps = Color (col c) (polyline sw [ (gX g x, gY g y) | (k, (x, y)) <- zip [0 :: Int ..] ps, k `mod` stride == 0, isFin y ])
  where stride = max 1 (ceilI (i2d (length ps) / 700))

legend :: Float -> Float -> [(RGB, String)] -> Picture
legend x y its = Pictures [ Pictures [Color (col c) (rectTL x (v - 1.5) 18 3), txt 14 inkC (x + 26) (v + 5) s] | (i, (c, s)) <- zip [0 ..] its, let v = y + 20 * i2f i ]

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env ps = Translate (negate (envW env) / 2) (envH env / 2) (Scale 1 (-1) (Pictures (Color (col linenC) (rectTL 0 0 (envW env) (envH env)) : ps)))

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

-- 左クリックの位置（p5.js の mouseX, mouseY）
clickOf :: Env -> Event -> Maybe (Float, Float)
clickOf env ev = case ev of
  EventKey (MouseButton LeftButton) Down _ (mx, my) -> Just (mx + envW env / 2, envH env / 2 - my)
  _ -> Nothing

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

para :: Float -> Float -> Float -> RGB -> String -> Picture    -- 幅 w で折り返す文（大きさ 14）
para x y w c s = Pictures [ txt 14 c x (y + 20 * i2f i) l | (i, l) <- zip [0 ..] (wrapWords w (words s)) ]

wrapWords :: Float -> [String] -> [String]
wrapWords w = go ""
  where
    go cur [] = [ cur | not (null cur) ]
    go cur (t : ts)
      | null cur = go t ts
      | textW (cur ++ " " ++ t) 14 <= w = go (cur ++ " " ++ t) ts
      | otherwise = cur : go t ts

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

circleAt :: Float -> Float -> Float -> Picture -- 中心 (x, y)、直径 d の円
circleAt x y d = Translate x y (disc (max 0 d / 2))

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

panelBox :: Float -> Float -> Float -> Float -> Picture -- うすい枠のついたカード
panelBox x y w h = Pictures [Color (col panelC) (rectTL x y w h), Color (col lineC) (frameTL 1 x y w h)]

-- ---- 共通のキーと、音の入り切り
data Com = Com { cAuto, cOn, cUsed :: !Bool }   -- 自動デモ中か、音が入っているか、音を 1 度でも入れたか

com0 :: Com
com0 = Com True False False

manual :: Com -> Com                          -- 何かを動かしたら、自動デモを止める
manual c = c { cAuto = False }

-- A 自動　R はじめから　S 画面を保存（どれかなら Just）
commonKey :: String -> Env -> K -> (w -> Com) -> (Com -> w -> w) -> (w -> w) -> (Env -> w -> Picture) -> w -> Maybe (IO w)
commonKey file env k get put restart drawIt w = case k of
  KC 's' -> Just (saveSvg file env (drawIt env w) >> pure w)
  KC 'a' -> Just (pure (put (get w) { cAuto = not (cAuto (get w)) } w))
  KC 'r' -> Just (pure (let q = restart w in put (get w) { cAuto = True } q))
  _ -> Nothing

autoBadge :: Env -> Com -> Picture
autoBadge env c = txtR 14 (if cAuto c then terraC else dimC) (envW env - 230) (envH env - 14) (if cAuto c then "Auto demo (A: stop)" else "Manual (A: auto demo)")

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
drawSelfTest env rs = txtR 14 (if all snd rs then okC else badC) (envW env - 30) (envH env - 14) (selfTestLine rs)
