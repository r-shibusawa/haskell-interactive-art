-- ============================================
-- 15 頭皮マップを描く ─ 電極は 19 個しかない。電極と電極のあいだの値は、まわりの電極の値から「補間」して色で描く。
-- 補間の方法：距離の逆数の重みづけ（IDW）。点 x の値 = Σ w_i·v_i / Σ w_i、w_i = 1 / (電極 i までの距離)^p。
-- 左：モデルの「本当の電位」（頭を均一な導体とみなした双極子の電位を、頭の表面のすべての点で計算）
-- 右：19 個の電極の値だけから補間した地図。p を変えると、なめらかさが変わる。地図は時間とともに動く
-- 1 後頭の α（スローモーション）　2 前頭の大きな山（まばたきの模型）　3 動く源　↑↓ 重みの指数 p　E 電極の名前　スペース 止める　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.|.))
import Data.Fixed (mod')
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32, Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

nGrid :: Int                                  -- ★ 地図の細かさ（72 × 72 マス）
nGrid = 72

type Source = (P3, P3)                        -- 源の位置 [m] と、双極子の向きと強さ [nA·m]

-- ---- 模型の源（時刻 t [秒]）
sourceAt :: Int -> Double -> Source
sourceAt pat t = case pat of
  1 -> let a = 220 * sin (2 * pi * 0.8 * t) in ((0, -0.055, 0.012), (0, negate a, 0.1 * a))   -- 後頭の α（本当は 1 秒に 10 回。ここではゆっくり）
  2 -> let ph = (t `mod'` 2.5) - 0.8                                                       -- 前頭：2.5 秒ごとの山
           a = 900 * exp (negate (sq (ph / 0.25)))
       in ((0, 0.075, -0.02), (0, 0.3 * a, a))
  _ -> let w = 2 * pi * 0.15 * t in ((0.045 * sin w, 0.045 * cos w, 0.035), (150 * sin w, 150 * cos w, 120))   -- 頭の中をまわる源（外向き）

flatTo3d :: Double -> Double -> P3            -- 上から見た図の点（−1〜1）→ 頭の表面の点 [m]
flatTo3d u v = (headR * sin th * sin az, headR * sin th * cos az, headR * cos th)
  where th = (hypot u v * 100 * pi) / 180
        az = atan2 u v

potOn :: Source -> P3 -> Double
potOn (s, p) e = dipoleUv p s e

nElec :: Int
nElec = length e1020

elecVals :: Source -> Vec                     -- 19 個の電極の電位 [µV]
elecVals s = U.fromList [ potOn s (ePos e) | e <- e1020 ]

elecU, elecV :: Vec                           -- 電極の、上から見た図での位置（右が u、上が v）
elecU = U.fromList (map (fst . eFlat) e1020)
elecV = U.fromList (map (snd . eFlat) e1020)

-- ---- 補間：距離の逆数の重みづけ（IDW）。電極の真上では、その電極の値そのもの
idwAt :: Double -> Double -> Vec -> Int -> Double
idwAt u v vals p = go 0 0 0
  where
    pw = negate (i2d p) / 2
    go !i !sw !sv
      | i >= U.length vals = sv / sw
      | d2 < 1e-18 = ix vals i
      | otherwise = let w = d2 ** pw in go (i + 1) (sw + w) (sv + w * ix vals i)
      where d2 = sq (u - ix elecU i) + sq (v - ix elecV i)

data Maps = Maps { mVals, mTrue, mIdw :: !Vec }   -- 電極の値、本当の電位の地図、補間した地図

mapsFor :: Source -> Int -> Int -> Maps       -- n × n マスの 2 枚の地図。頭の外は NaN
mapsFor s p n = Maps vals (grid (\u v -> potOn s (flatTo3d u v))) (grid (\u v -> idwAt u v vals p))
  where
    vals = elecVals s
    grid f = U.generate (n * n) (\k -> let (j, i) = k `divMod` n
                                           u = ((i2d i + 0.5) / i2d n) * 2 - 1
                                           v = 1 - ((i2d j + 0.5) / i2d n) * 2
                                       in if u * u + v * v > 1 then 0 / 0 else f u v)

mapError :: Maps -> Double                    -- 補間の誤差（RMS）÷ 本当の電位の RMS
mapError m = if st > 0 then sqrt (se / st) else 0
  where
    inside = U.filter (\(a, _) -> not (isNaN a)) (U.zip (mTrue m) (mIdw m))
    se = U.sum (U.map (\(a, b) -> sq (b - a)) inside)
    st = U.sum (U.map (sq . fst) inside)

-- 模様、指数 p、時刻、動いているか、名前を出すか、色のめもりの上限、今の地図
data World = World { wPat, wPw :: !Int, wT :: !Double, wRun, wNames :: !Bool, wTop :: !Double, wMaps :: !Maps }

world0 :: World
world0 = drawMaps (World 1 2 0 True True 1 (Maps U.empty U.empty U.empty))

drawMaps :: World -> World
drawMaps w = w { wMaps = m, wTop = maximum [wTop w * 0.99, U.foldl' (\a v -> max a (abs v)) 1 (mVals m)] }
  where m = mapsFor (sourceAt (wPat w) (wT w)) (wPw w) nGrid

main :: IO ()
main = runSketch (sketch "99-15 Scalp map" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure world0
  , skStep  = \_ dt w -> pure (drawMaps w { wT = if wRun w then wT w + min 0.1 (realToFrac dt) else wT w })
  , skDraw  = draw
  , skEvent = event }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Drawing a scalp map: interpolation between 19 electrodes"
      ("1: alpha at the back (slow motion)   2: big frontal wave (blink model)   3: moving source   up/down: exponent p (" ++ show (wPw w) ++ ")   E: names   Space: stop   S: save")
  , headMap (60 + rr * 1.1) (mTrue m) 7 False "true potential (the model at every point)"
  , headMap (60 + rr * 3.45) (mIdw m) 13 (wNames w) ("interpolated from 19 electrodes (IDW, p = " ++ show (wPw w) ++ ")")
  -- 右：色のめもりと数字
  , imageTL bx by 18 bh 1 220 (pixelImage 1 220 1 (\_ k -> rgb8 (divColor (1 - 2 * i2d k / 219))))
  , note ("+" ++ fmtN top 0 ++ " uV") (bx + 26) (by + 10) inkC, note "0" (bx + 26) (by + bh / 2 + 5) inkC, note ("-" ++ fmtN top 0 ++ " uV") (bx + 26) (by + bh) inkC
  , note ("source: " ++ at' ["", "alpha, back", "frontal", "moving"] (wPat w) "") bx ty inkC
  , note ("map error: " ++ fmtN (100 * mapError m) 0 ++ " %") bx (ty + 26) orangeC
  , notes bx (ty + 46) 18 dimC ["(RMS of the map,", "against the truth)"]
  , notes bx (ty + 98) 18 dimC ["small p: far ones", "count too, blurred"]
  , notes bx (ty + 144) 18 dimC ["large p: only the", "nearest one, tiles"]
  , notes 40 (min (envH env - 58) (cy + rr + 76)) 20 dimC
      [ "Between the electrodes the colour is a guess made by the method.", "Exactly on an electrode it is the measured value for any p. Synthetic model" ++ (if wRun w then "" else "  - stopped") ]
  , drawSelfTest env selfTest ]
  where
    m = wMaps w
    top = wTop w
    rr = minimum [215, (envW env - 330) / 4.4, (envH env - 250) / 2.3]
    cy = 150 + rr * 1.12
    headMap cx arr d names title = Pictures
      [ imageTL (cx - rr) (cy - rr) (2 * rr) (2 * rr) nGrid nGrid (pixelImage nGrid nGrid 1 (\i j -> let v = ix arr (j * nGrid + i) in rgb8 (if isNaN v then bgC else divColor (v / top))))
      , headOutline cx cy rr
      , Pictures [ Pictures [dotRing 1 inkC (divColor (ix (mVals m) i / top)) ex ey d, if names then sayC nm (ex + 4) (ey - 9) 14 (col inkC) else Blank]
                 | (i, (nm, _, _)) <- zip [0 ..] e1020, let ex = cx + d2f (ix elecU i) * rr, let ey = cy - d2f (ix elecV i) * rr ]
      , sayC title (cx + 40) (cy + rr + 34) 15 (col inkC) ]
    bx = 60 + rr * 4.45 + 60
    by = 150
    bh = 220
    ty = by + bh + 44

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just (KC c) | c >= '1' && c <= '3' -> pure w { wPat = fromEnum c - fromEnum '0', wTop = 1 }
  Just KU -> pure w { wPw = min 8 (wPw w + 1) }
  Just KD -> pure w { wPw = max 1 (wPw w - 1) }
  Just (KC 'e') -> pure w { wNames = not (wNames w) }
  Just (KC ' ') -> pure w { wRun = not (wRun w) }
  Just (KC 's') -> saveSvg "scalp_map" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. ↑↓ で p を 1 から 8 まで変えよう。補間の誤差がいちばん小さいのは、いくつのとき？ 模様（1〜3）によってちがう？
-- 2. 3（動く源）で、源が電極の真下を通るときと、電極と電極のあいだを通るときで、右の地図はどうちがう？
-- 3. 2（前頭の山）では、山の中心は電極の外側（額の下）にある。補間した地図は、そこをどう描く？
-- 4. ★ idwAt の距離を、平面の距離ではなく頭の表面にそった距離にするには、どう書きかえる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("電極の真上では、補間の値 = その電極の値そのもの（19 個 × p = 1, 2, 5）。すぐとなり（1e-5）でもほぼ同じ"
    , and [ idwAt (pu i) (pv i) vals p == ix vals i && near (idwAt (pu i + 1e-5) (pv i - 1e-5) vals p) (ix vals i) (1e-3 * width) | i <- [0 .. nElec - 1], p <- [1, 2, 5] ] && width > 1 && nElec == 19)
  , ("重みの合計は 1：全部の電極が同じ値なら、どこでもその値（1e-12 以内、" ++ show (length spots) ++ " 点）", and [ near (idwAt u v (U.replicate nElec 7.5) p) 7.5 1e-12 | (u, v, p) <- spots ] && length spots > 150)
  , ("補間の値は、電極の値の最小と最大のあいだ（補間は、測った値より大きい山を作れない）", and [ x >= lo - 1e-9 && x <= hi + 1e-9 | (u, v, p) <- spots, let x = idwAt u v vals p ])
  , ("左右対称な電位（後頭の α）なら、補間した地図も左右対称（ずれ 1e-9 µV 以内）"
    , and [ near (idwAt u v sv 2) (idwAt (negate u) v sv 2) 1e-9 | k <- [0 .. 19], let u = 0.04 * i2d (k + 1), let v = -0.5 + 0.05 * i2d k ] && near o1 (ix sv (eIndex "O2")) 1e-9 && abs o1 > 1)
  , ("p を大きくすると、いちばん近い電極（" ++ nbName ++ "）の値に近づく（差：p = 1 で " ++ fmtN d1 2 ++ "、p = 8 で " ++ fmtN d8 2 ++ " µV）", d8 < 0.5 * d1 && d1 > 0.01)
  , ("浅い源が電極（Cz）の真下にあるときより、電極のあいだにあるときのほうが、補間の誤差が大きい（" ++ fmtN (100 * e3) 0 ++ " % と " ++ fmtN (100 * e4) 0 ++ " %）", e4 > 1.2 * e3 && e2 > 0 && e2 < 1.5)
  , ("地図の点 → 頭の表面の点：電極 Fz の図の位置は、Fz の 3 次元の位置にもどる", near fx ax 1e-12 && near fy ay 1e-12 && near fz az 1e-12) ]
  where
    pu = ix elecU
    pv = ix elecV
    vals = elecVals (sourceAt 3 1.3)
    (lo, hi) = (minV vals, maxV vals)
    width = hi - lo
    spots = [ s | s@(u, v, _) <- withSeed 15 (timesR 300 ((,,) <$> rndRange (-1) 1 <*> rndRange (-1) 1 <*> fmap (1 +) (rndInt 6))), u * u + v * v <= 1 ]
    sv = elecVals (sourceAt 1 0.3)
    o1 = ix sv (eIndex "O1")
    nb = argMaxV (U.generate nElec (\i -> negate (hypot (0.3 - pu i) (0.52 - pv i))))
    nbName = headOr "" [ nm | (nm, _, _) <- drop nb e1020 ]
    d1 = abs (idwAt 0.3 0.52 vals 1 - ix vals nb)
    d8 = abs (idwAt 0.3 0.52 vals 8 - ix vals nb)
    e2 = mapError (mapsFor (sourceAt 1 0.3) 2 36)
    e3 = mapError (mapsFor ((0, 0, 0.07), (0, 0, 30)) 2 36)
    e4 = mapError (mapsFor ((0.02, 0.025, 0.07), (0, 0, 30)) 2 36)
    (fx, fy, fz) = flatTo3d 0 0.45
    (ax, ay, az) = maybe (0, 0, 0) ePos (headOr Nothing [ Just e | e@(nm, _, _) <- e1020, nm == "Fz" ])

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

orangeC :: RGB
orangeC = (255, 160, 88)

okC :: RGB
okC = (112, 214, 152)

badC :: RGB
badC = (255, 112, 112)

dimC :: RGB
dimC = (156, 159, 194)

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

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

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

sq :: Double -> Double
sq v = v * v

maxV, minV :: Vec -> Double                   -- 最大と最小（空なら ∓∞）
maxV = U.foldl' max (-1 / 0)
minV = U.foldl' min (1 / 0)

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

rndInt :: Int -> R Int                        -- 0〜n−1 の整数
rndInt n = fmap (\u -> min (n - 1) (floorI (u * i2d n))) rnd

timesR :: Int -> R a -> R [a]                 -- n 回くり返して結果を順に集める
timesR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else m >>= \x -> x `seq` go (k - 1) (x : acc)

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

rgb8 :: RGB -> (Word8, Word8, Word8)          -- 画素の 3 バイトに（小数は切り捨て）
rgb8 (r, g, b) = (f r, f g, f b)
  where f v = fromIntegral (max 0 (min 255 (floor v :: Int)))

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
-- 折れ線。gloss の Line は細いので、太さ w のかわりに少しずつずらして重ねる（線分ごとに四角を作るより軽い）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> Pictures [ Translate dx dy (Line pts) | (dx, dy) <- shifts ]
  _ -> Blank
  where shifts | w <= 1.2 = [(0, 0)]
               | w <= 1.7 = [(0, 0), (0.4, 0.6)]
               | otherwise = [(-0.5, -0.5), (0.5, -0.5), (0.5, 0.5), (-0.5, 0.5)]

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

circleAt :: Float -> Float -> Float -> Picture -- 中心 (x, y)、直径 d の円
circleAt x y d = Translate x y (disc (max 0 d / 2))

ringAt :: Float -> Float -> Float -> Float -> Picture   -- 直径 d、太さ wt の輪
ringAt x y d wt = Translate x y (ring (max 0 d / 2) wt)

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

-- w × h の画素の絵（1 行目が上）を、左上 (x, y)・大きさ bw × bh に置く（view の中の上下の反転を元にもどす）
imageTL :: Float -> Float -> Float -> Float -> Int -> Int -> Picture -> Picture
imageTL x y bw bh w h pic = Translate (x + bw / 2) (y + bh / 2) (Scale (bw / i2f w) (negate bh / i2f h) pic)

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
