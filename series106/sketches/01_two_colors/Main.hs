-- ============================================
-- 01 2 つの色を並べると ─ 組の印象を「2 色それぞれの印象の平均」で見積もる模型と、2 色の差（明るさ・あざやかさ・色あい）。
-- 平均で足りるのか？　合成の評価者に、2 通りの「本当の答え」を植えて確かめる。
--   評価者 1 = 平均だけで決まる　　評価者 2 = 平均に加えて、明るさの差が大きいほど活動的に感じる（この教材で決めた模型）
-- スペース 次の組　← → 色あいをずらす　↑↓ 右の色の明るさ　P 評価者　A 自動　R 最初から　S 画面を保存（SVG）
-- （平均でだいたい合うという報告は、あたたかさや重さなどの印象についてのもの。「好き・きらい」は平均では決まらないと報告されている）
-- ============================================
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl')
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

extra1 :: Double                              -- ★ 評価者 2 に植えた「明るさの差 1 あたりの、活動の増え方」
extra1 = 0.035

type Lch = (Double, Double, Double)           -- 明るさ L*、あざやかさ C*、色あい h

pairs0 :: [(Lch, Lch)]                        -- ★ (L*, C*, h) の組
pairs0 =
  [ ((78, 18, 150), (42, 38, 265)), ((88, 10, 85), (38, 45, 45)), ((70, 48, 65), (70, 40, 245))
  , ((30, 30, 275), (86, 14, 95)), ((62, 30, 160), (66, 34, 120)), ((52, 55, 32), (82, 20, 20)) ]

data World = World { wPair, wPanel :: !Int, wDh, wDl, wClock :: !Double, wAuto :: !Bool, wP, wQ, wGoP, wGoQ :: !Lab }

start01 :: World
start01 = w { wP = wGoP w, wQ = wGoQ w }
  where w = aim (World 0 1 0 0 0 True z z z z)
        z = Lab 70 0 0

safe3 :: Lch -> Lab
safe3 (l, c, h) = safeLch l c h

aim :: World -> World                         -- いまの組の 2 色を、目標の色にする
aim w = w { wGoP = safe3 p, wGoQ = safeLch (clampv (l + wDl w) 12 94) c (h + wDh w) }
  where (p, (l, c, h)) = at' pairs0 (wPair w) ((70, 0, 0), (70, 0, 0))

pairMean :: Lab -> Lab -> [Double]            -- 組の印象 = 2 色の平均
pairMean p q = zipWith (\a b -> (a + b) / 2) (ouAll p) (ouAll q)

data Diff = Diff { dfL, dfC, dfH, dfE :: !Double }

diffOf :: Lab -> Lab -> Diff                  -- 色の差を 3 つに分ける：ΔE² = ΔL² + ΔC² + ΔH²
diffOf p q = Diff (lL q - lL p) dC (sqrt (max 0 (sq (lA q - lA p) + sq (lB q - lB p) - dC * dC))) (deltaE p q)
  where dC = chromaOf q - chromaOf p

data Obs = Obs { oP, oQ :: !Lab, oOff, oDl :: !Double }   -- 2 色、評価 − 平均の見積もり、|ΔL|

-- 合成の評価者 20 人の平均（80 組）：活動 = 平均の見積もり + extra × |ΔL| + ばらつき
makePanel :: Double -> [Obs]
makePanel extra = withSeed 101 (mapR (const one) [1 .. 80 :: Int])
  where
    colour = (\l c h -> safeLch (20 + 70 * l) (5 + 55 * c) (h * 360)) <$> rnd <*> rnd <*> rnd
    one = do
      p <- colour
      q <- colour
      let m = headOr 0 (pairMean p q)
          dl = abs (lL q - lL p)
      es <- randnV 20
      pure (Obs p q (U.foldl' (\s e -> s + (m + extra * dl + 0.8 * e)) 0 es / 20 - m) dl)

panels :: [[Obs]]
panels = [makePanel 0, makePanel extra1]

residFit :: [Obs] -> (Double, Double)         -- ずれ = 切片 + かたむき × |ΔL|
residFit d = case lsq [ [1, oDl e] | e <- d ] (map oOff d) of
  [a, b] -> (a, b)
  _ -> (0, 0)

main :: IO ()
main = runSketch (sketch "106-01 Two colours side by side" start01)
  { skBack  = col paperC
  , skStart = \_ -> printSelfTest selfTest >> pure start01
  , skStep  = \_ dt w -> pure (step dt w)
  , skDraw  = draw
  , skEvent = event }

step :: Float -> World -> World
step dt w0 = w { wP = lerpLab f (wP w) (wGoP w), wQ = lerpLab f (wQ w) (wGoQ w) }
  where
    t = wClock w0 + secs dt
    f = min 1 (secs dt * 4)
    w | not (wAuto w0) = w0
      | t > 5 = nextPair w0
      | otherwise = w0 { wClock = t }

nextPair :: World -> World
nextPair w = aim w { wPair = (wPair w + 1) `mod` length pairs0, wDh = 0, wDl = 0, wClock = 0 }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Two colours side by side: is the average enough?"
      ("SPACE: next pair   LEFT/RIGHT: hue of the right colour   UP/DOWN: its lightness   P: panel " ++ show (wPanel w + 1) ++ " (" ++ at' ["average only", "average + lightness gap"] (wPanel w) "" ++ ")   A: auto " ++ onOff (wAuto w) ++ "   R: restart   S: save")
  , fillL (rectTL x y (wd / 2) h) cp, fillL (rectTL (x + wd / 2) y (wd / 2) h) cq
  , fillL (circleAt (x + wd / 4) (y + h / 2) (h * 0.3)) cq, fillL (circleAt (x + 3 * wd / 4) (y + h / 2) (h * 0.3)) cp   -- たがいの色を入れ子に
  , Pictures (zipWith3 scaleRow [0 ..] ouWords (zip3 (ouAll cp) (ouAll cq) (pairMean cp cq)))
  , txt 14 inkC (x + 10) (y2 + 166) "circle: left   square: right   diamond: average"
  , Pictures [ Pictures [txt 14 inkC x0 yy s, barAt (x0 + 170) (yy - 12) (w0 - 230) 14 c (v / 130), txtR 14 inkC (x0 + w0) yy (fmtN v 0)]
             | (k, (s, v, c)) <- zip [0 ..] [("lightness |dL|", abs (dfL d), inkC), ("chroma |dC|", abs (dfC d), ironC), ("hue dH", dfH d, cobaltC), ("total dE", dfE d, celadonC)], let yy = 116 + 36 * i2f k ]
  , txt 14 dimC x0 260 "dE^2 = dL^2 + dC^2 + dH^2  (dH: a length, not an angle)"
  , plotAxes g "rating (activity) - average of the two" "lightness gap |dL|" [0, 20, 40, 60] [-1, 0, 1, 2, 3]
  , Color (col dimC) (Line [(gx g, gY g 0), (gx g + gw g, gY g 0)])
  , Pictures (map obs (at' panels (wPanel w) []))
  , Color (col ironC) (thickLine 3 (gX g 0, gY g a) (gX g 75, gY g (a + 75 * b)))
  , txt 14 inkC x0 (envH env - 88) "synthetic ratings: mean of 20 raters, 80 pairs"
  , txt 14 ironC x0 (envH env - 64) ("slope " ++ fmtN b 3 ++ " (planted " ++ fmtN (if wPanel w == 1 then extra1 else 0) 3 ++ "): " ++ (if wPanel w == 1 then "average not enough" else "average is enough"))
  , drawSelfTest env selfTest ]
  where
    fillL p q = Color (col (labCol q)) p
    (cp, cq) = (wP w, wQ w)
    (x, y) = (40, 96)
    wd = envW env * 0.44
    h = envH env - 380
    y2 = y + h + 50
    x0 = x + wd + 60
    w0 = envW env - x0 - 50
    d = diffOf cp cq
    (a, b) = residFit (at' panels (wPanel w) [])
    g = G (x0 + 40) 320 (w0 - 50) (envH env - 480) 0 75 (-1.2) 3
    scaleRow k (lw, rw) (va, vb, vm) = Pictures
      [ Color (col ruleC) (rectTL (x + 10) (yy - 2) (wd - 20) 4), Color (col dimC) (rectTL (x + wd / 2 - 1) (yy - 8) 2 16)
      , txt 14 dimC (x + 10) (yy - 14) lw, txtR 14 dimC (x + wd - 10) (yy - 14) rw
      , fillL (circleAt (p va) yy 18) cp, Color (col inkC) (ringAt (p va) yy 18 1.5)
      , fillL (rectTL (p vb - 8) (yy - 8) 16 16) cq, Color (col inkC) (frameTL 1.5 (p vb - 8) (yy - 8) 16 16)
      , Color (col ironC) (Polygon [(p vm, yy - 13), (p vm + 9, yy), (p vm, yy + 13), (p vm - 9, yy)]) ]
      where yy = y2 + 62 * i2f (k :: Int)
            p v = x + 10 + (wd - 20) * d2f (clampv (0.5 + v / 6) 0 1)
    obs e = let { cx = gX g (oDl e); cy = gY g (oOff e) } in Pictures
      [fillL (wedge cx cy 6.5 (pi / 2) (3 * pi / 2)) (oP e), fillL (wedge cx cy 6.5 (-pi / 2) (pi / 2)) (oQ e), Color (col dimC) (ringAt cx cy 13 0.7)]

event :: Env -> Event -> World -> IO World
event env ev w
  | Just _ <- clickOf env ev = pure (nextPair w) { wAuto = False }
  | otherwise = case keyOf ev of
      Just (KC ' ') -> pure (nextPair w) { wAuto = False }
      Just KL -> pure (aim man { wDh = wDh w - 15 })
      Just KR -> pure (aim man { wDh = wDh w + 15 })
      Just KU -> pure (aim man { wDl = min 60 (wDl w + 5) })
      Just KD -> pure (aim man { wDl = max (-60) (wDl w - 5) })
      Just (KC 'p') -> pure w { wPanel = 1 - wPanel w }
      Just (KC 'a') -> pure w { wAuto = not (wAuto w) }
      Just (KC 'r') -> pure start01
      Just (KC 's') -> saveSvg "two_colors" env (draw env w) >> pure w
      _ -> pure w
  where man = w { wAuto = False }

-- ---------- やってみよう ----------
-- 1. ← → で色あいだけを変えよう。ΔL と ΔC は変わらないのに、印象のどれが動く？
-- 2. P で評価者を切りかえよう。点のならびの、どこがちがう？　「平均で足りる」とはどういうこと？
-- 3. 平均の見積もりは、左右を入れかえても同じ。本物の組でも、いつも同じだろうか
-- 4. ★ pairs0 に自分の組を足そう（[明るさ, あざやかさ, 色あいの角度]）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("組の見積もりは、左右を入れかえても同じ", and [ near a b 1e-12 | (p, q) <- ps, (a, b) <- zip (pairMean p q) (pairMean q p) ])
  , ("ΔE² = ΔL² + ΔC² + ΔH² が 200 組で成り立つ", all (\d -> near (sq (dfL d) + sq (dfC d) + sq (dfH d)) (sq (dfE d)) 1e-8) ds && length (filter ((> 10) . dfH) ds) > 100)
  , ("同じ色どうしの組は、1 色のときと同じ印象", and (zipWith (\a b -> near a b 1e-12) (pairMean p0 p0) (ouAll p0)) && dfE (diffOf p0 p0) == 0)
  , ("同じあざやかさで色あいが 60° ちがう → ΔH = 2·40·sin 30° = 40", near (dfH r1) 40 1e-6 && near (dfC r1) 0 1e-9)
  , ("評価者 1：ずれのかたむきはほぼ 0（平均で足りる）", abs (slope 0) < 0.006)
  , ("評価者 2：植えたかたむき 0.035 を回帰で取りもどす", abs (slope 1 - extra1) < 0.006 && extra1 > 0.02)
  , ("用意した組はすべて画面で出せる色になる", all (\(p, q) -> inGamut (safe3 p) && inGamut (safe3 q)) pairs0) ]
  where
    colour = (\l c h -> safeLch (15 + 77 * l) (c * 60) (h * 360)) <$> rnd <*> rnd <*> rnd
    ps = withSeed 111 (mapR (const ((,) <$> colour <*> colour)) [1 .. 200 :: Int])
    ds = map (uncurry diffOf) ps
    p0 = Lab 60 20 30
    r1 = diffOf (lchLab 60 40 10) (lchLab 60 40 70)
    slope k = snd (residFit (at' panels k []))

-- ==================================================
-- ここから下は「印象の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（釉薬：灰白の地、鉄の茶色の文字、青磁とコバルト）
type Vec = U.Vector Double                    -- 数の列

type Mat = V.Vector Vec                       -- 数の表（行のならび）

type RGB = (Float, Float, Float)

paperC :: RGB
paperC = (238, 234, 224)                      -- 背景（灰白の釉薬）

sheetC :: RGB
sheetC = (249, 246, 239)                      -- うすい板

ruleC :: RGB
ruleC = (208, 200, 185)                       -- けい線

inkC :: RGB
inkC = (58, 42, 34)                           -- 文字（濃い鉄の茶色）

dimC :: RGB
dimC = (112, 97, 85)                          -- うすい文字

celadonC :: RGB
celadonC = (92, 142, 124)                     -- 青磁

cobaltC :: RGB
cobaltC = (40, 82, 150)                       -- コバルト

ironC :: RGB
ironC = (166, 88, 48)                         -- 鉄の茶色

okC :: RGB
okC = (46, 118, 86)

badC :: RGB
badC = (190, 40, 40)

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

i2f :: Int -> Float
i2f = fromIntegral

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

sq :: Double -> Double
sq v = v * v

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

mat :: Int -> Int -> (Int -> Int -> Double) -> Mat   -- nr 行 nc 列の表をつくる
mat nr nc f = V.generate nr (\i -> U.generate nc (f i))

colM :: Mat -> Int -> Vec                     -- 表の j 列目
colM m j = U.convert (V.map (`ix` j) m)

near :: Double -> Double -> Double -> Bool    -- a と b の差が tol 以内
near a b tol = isFin a && abs (a - b) <= tol

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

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

secs :: Float -> Double                       -- 1 フレームの長さ（長すぎるときは 0.05 秒で切る）
secs dt = clampv (realToFrac dt) 0 0.05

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

mapR :: (a -> R b) -> [a] -> R [b]            -- 前から順に引いて、結果を集める
mapR f = go []
  where go acc xs = case xs of
          [] -> pure (reverse acc)
          (x : rest) -> f x >>= \y -> y `seq` go (y : acc) rest

-- ---- 統計の小さな道具
dotV :: Vec -> Vec -> Double
dotV a b = U.foldl' (+) 0 (U.zipWith (*) a b)

-- ---- 線形代数の小さな道具
-- 連立 1 次方程式 A x = b（ピボットつきのガウスの消去法）。解けないときは Nothing
solveLin :: Mat -> Vec -> Maybe Vec
solveLin a b = fmap back (down 0 (V.zipWith U.snoc a (U.convert b)))
  where
    n = U.length b
    down c m
      | c >= n = Just m
      | abs (ixM m p c) < 1e-10 = Nothing
      | otherwise = down (c + 1) (V.imap (\i r -> if i <= c then r else clear r) m')
      where
        p = foldl' (\k i -> if abs (ixM m i c) > abs (ixM m k c) then i else k) c [c + 1 .. n - 1]
        m' = m V.// [(c, m V.! p), (p, m V.! c)]
        top = m' V.! c
        clear r = let f = ix r c / ix top c in if f == 0 then r else U.imap (\j v -> if j < c then v else v - f * U.unsafeIndex top j) r
    back m = foldl' (\x i -> x U.// [(i, foldl' (\s j -> s - ixM m i j * ix x j) (ixM m i n) [i + 1 .. n - 1] / ixM m i i)]) (U.replicate n 0) [n - 1, n - 2 .. 0]

data Fit = Fit { fB, fPred, fRes :: !Vec, fSse :: !Double }   -- 係数、予測、残差、残差の 2 乗和

-- 最小二乗法：正規方程式 XᵀX b = Xᵀy
lsFit :: Mat -> Vec -> Maybe Fit
lsFit x y = fmap make (solveLin a c)
  where
    p = maybe 0 U.length (x V.!? 0)
    cs = V.generate p (colM x)
    a = mat p p (\i j -> dotV (cs V.! i) (cs V.! j))
    c = U.generate p (\i -> dotV (cs V.! i) y)
    make b = let pr = U.convert (V.map (\r -> dotV r b) x)
                 rs = U.zipWith (-) y pr
             in Fit b pr rs (dotV rs rs)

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
  [ sheetBox (gx g) (gy g) (gw g) (gh g)
  , Pictures [ txtC 14 dimC (gX g v) (gy g + gh g + 19) (tickN v) | v <- xt ]
  , Pictures [ txtR 14 dimC (gx g - 6) (gY g v + 5) (tickN v) | v <- yt ]
  , txt 14 inkC (gx g) (gy g - 10) ttl
  , txtR 14 dimC (gx g + gw g) (gy g + gh g + 38) xl ]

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

ringAt :: Float -> Float -> Float -> Float -> Picture   -- 直径 d、太さ wt の輪
ringAt x y d wt = Translate x y (ring (max 0 d / 2) wt)

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

sheetBox :: Float -> Float -> Float -> Float -> Picture -- うすい板（四角）
sheetBox x y w h = Pictures [Color (colA 26 (120, 104, 70)) (rectTL (x + 3) (y + 4) w h), Color (col sheetC) (rectTL x y w h), Color (col ruleC) (frameTL 1 x y w h)]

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
drawSelfTest env rs = txtR 14 (if all snd rs then okC else badC) (envW env - 32) (envH env - 16) (selfTestLine rs)

-- ---- 色の計算：sRGB（0〜1）↔ XYZ（D65）↔ CIELAB。画面で出せない色は切りつめず、そのまま返す（inGamut で調べる）
data Lab = Lab { lL, lA, lB :: !Double } deriving Eq   -- 明るさ L*、赤み a*、黄み b*

type D3 = (Double, Double, Double)

data M3 = M3 !D3 !D3 !D3                      -- 3 × 3 の行列（行が 3 つ）

mul3 :: M3 -> D3 -> D3
mul3 (M3 r s t) v = (d3 r v, d3 s v, d3 t v)
  where d3 (a, b, c) (x, y, z) = a * x + b * y + c * z

rgb2xyz, xyz2rgb :: M3
rgb2xyz = M3 (0.4124564, 0.3575761, 0.1804375) (0.2126729, 0.7151522, 0.072175) (0.0193339, 0.119192, 0.9503041)
xyz2rgb = M3 (q (e * i - f * h), q (c * h - b * i), q (b * f - c * e)) (q (f * g - d * i), q (a * i - c * g), q (c * d - a * f)) (q (d * h - e * g), q (b * g - a * h), q (a * e - b * d))
  where                                       -- 逆行列（余因子 ÷ 行列式）
    M3 (a, b, c) (d, e, f) (g, h, i) = rgb2xyz
    q v = v / (a * (e * i - f * h) - b * (d * i - f * g) + c * (d * h - e * g))

xyzW :: D3                                    -- 白 (1, 1, 1) の XYZ
xyzW = mul3 rgb2xyz (1, 1, 1)

toLin, fromLin :: Double -> Double
toLin v = if v <= 0.04045 then v / 12.92 else ((v + 0.055) / 1.055) ** 2.4
fromLin v = if v <= 0.0031308 then 12.92 * v else 1.055 * v ** (1 / 2.4) - 0.055

labToRgb :: Lab -> D3                         -- Lab → (r, g, b)。0〜1 の外なら、画面で出せない色
labToRgb (Lab l a b) = (fromLin r, fromLin g, fromLin e)
  where
    fy = (l + 16) / 116
    (xw, yw, zw) = xyzW
    k f = if f > 6 / 29 then f * f * f else (116 * f - 16) / (24389 / 27)
    (r, g, e) = mul3 xyz2rgb (k (fy + a / 500) * xw, k fy * yw, k (fy - b / 200) * zw)

inGamut :: Lab -> Bool                        -- 画面で出せる色か
inGamut q = ok r && ok g && ok b
  where { (r, g, b) = labToRgb q; ok v = v >= -1e-6 && v <= 1 + 1e-6 }

chromaOf, hueDeg :: Lab -> Double             -- あざやかさ C* と、色あい h [度]
chromaOf q = hypot (lA q) (lB q)
hueDeg q = let h = atan2 (lB q) (lA q) * 180 / pi in if h < 0 then h + 360 else h

lchLab :: Double -> Double -> Double -> Lab   -- 明るさ・あざやかさ・色あい → Lab
lchLab l c h = Lab l (c * cos (h * pi / 180)) (c * sin (h * pi / 180))

-- 出せない色なら、明るさと色あいはそのままで、あざやかさだけを下げる（二分法）
safeLch :: Double -> Double -> Double -> Lab
safeLch l c h
  | inGamut (lchLab l c h) = lchLab l c h
  | otherwise = go (24 :: Int) 0 c
  where go k lo hi | k == 0 = lchLab l lo h
                   | inGamut (lchLab l m h) = go (k - 1) m hi
                   | otherwise = go (k - 1) lo m
          where m = (lo + hi) / 2

labCol :: Lab -> RGB                          -- 塗る色（0〜255）
labCol q = let (r, g, b) = labToRgb q in (f r, f g, f b)
  where f v = d2f (255 * clampv v 0 1)

deltaE :: Lab -> Lab -> Double                -- 色の差（CIE 1976）
deltaE (Lab a b c) (Lab x y z) = sqrt (sq (a - x) + sq (b - y) + sq (c - z))

lerpLab :: Double -> Lab -> Lab -> Lab        -- a から b へ t だけ
lerpLab t (Lab a b c) (Lab x y z) = Lab (a + (x - a) * t) (b + (y - b) * t) (c + (z - c) * t)

-- ---- 1 色の印象の 3 つの式（オウ、ルオら 2004。実験室で色の紙を見た英国と中国の参加者の評価から作られた式）
ouActivity :: Lab -> Double                   -- ＋ 活動的　− おとなしい
ouActivity (Lab l a b) = -2.1 + 0.06 * sqrt (sq (l - 50) + sq (a - 3) + sq ((b - 17) / 1.4))

-- ＋ 重い　− 軽い。無彩色（C* ≒ 0）は色あい h が決まらないので、cos の項を 0 とした（この教材の決めごと）
ouWeight :: Lab -> Double
ouWeight q = -1.8 + 0.04 * (100 - lL q) + (if chromaOf q < 1e-3 then 0 else 0.45 * cos ((hueDeg q - 100) * pi / 180))

ouHeat :: Lab -> Double                       -- ＋ あたたかい　− つめたい
ouHeat q = -0.5 + 0.02 * chromaOf q ** 1.07 * cos ((hueDeg q - 50) * pi / 180)

ouAll :: Lab -> [Double]
ouAll q = [ouActivity q, ouWeight q, ouHeat q]

ouWords :: [(String, String)]                 -- − 側と ＋ 側のことば
ouWords = [("calm", "active"), ("light", "heavy"), ("cool", "warm")]

-- ---- 図形の道具
-- 角の丸い長方形（左上 (x, y)、角の半径 r）
rrect :: Float -> Float -> Float -> Float -> Float -> Picture
rrect x y w h r = if w <= 0 || h <= 0 then Blank else Polygon (rrPts x y w h r)

rrPts :: Float -> Float -> Float -> Float -> Float -> [Point]
rrPts x y w h r0 = concat [ corner cx cy a | (cx, cy, a) <- [(x + w - r, y + r, -90), (x + w - r, y + h - r, 0), (x + r, y + h - r, 90), (x + r, y + r, 180)] ]
  where
    r = max 0 (min r0 (min w h / 2))
    n = if r > 7 then 5 else 3 :: Int
    corner cx cy a = [ (cx + r * cos t, cy + r * sin t) | k <- [0 .. n], let t = (a + 90 * i2f k / i2f n) * pi / 180 ]

-- 横の帯グラフ：地の色の上に、割合 t（0〜1）だけ色 c
barAt :: Float -> Float -> Float -> Float -> RGB -> Double -> Picture
barAt x y w h c t = Pictures [Color (col ruleC) (rrect x y w h (h / 2)), Color (col c) (rrect x y (max 4 (w * d2f (clampv t 0 1))) h (h / 2))]

-- 扇形（中心 (cx, cy)、半径 r、角度 a〜b [ラジアン、画面で時計回り]）
wedge :: Float -> Float -> Float -> Float -> Float -> Picture
wedge cx cy r a b = Polygon ((cx, cy) : [ (cx + r * cos t, cy + r * sin t) | k <- [0 .. 12 :: Int], let t = a + (b - a) * i2f k / 12 ])

-- ---- いちばん大きいものの番号（同点なら小さい番号）
lsq :: [[Double]] -> [Double] -> [Double]     -- 最小二乗法：X·w ≒ y の w（解けなければ全部 0）
lsq x y = maybe (map (const 0) (headOr [] x)) (U.toList . fB) (lsFit (V.fromList (map U.fromList x)) (U.fromList y))
