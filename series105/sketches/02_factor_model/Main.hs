-- ============================================
-- 02 因子分析 ─ 「あたたかい」と「やわらかい」が似るのは、後ろに共通の軸があるから、と考える。
--   観測した評価 = 負荷量 × 共通の軸 + そのことばだけの分　→　共通性 h²（軸で説明できる割合）+ 独自性（残り）= 1
-- 主成分分析（シリーズ60）は、そのことばだけの分まで軸に混ぜてしまうので、負荷量が大きめに出る。因子分析は対角の外（ことばどうしの相関）だけを軸で説明しようとする。
-- P 因子分析／主成分分析　↑↓ 人数　→ 新しいデータ　← 1 つ前のデータ　A 自動　R 最初から　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortBy)
import Data.Maybe (fromMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

commTrue :: Vec                               -- 植えた共通性
commTrue = U.map (\(a, b) -> a * a + b * b) loadT

-- 軸の回し方は決まらないので、植えた負荷量にいちばん重なる向きへ回してから見せる（03 で回し方を考える）
toPlanted :: Pts -> Pts
toPlanted l = if r2 > r1 then p2 else p1
  where
    (r1, p1) = turn 1
    (r2, p2) = turn (-1)
    turn f = (r, U.map (\(a, b) -> ((c * a - s * b) / r, (s * a + c * b) / r)) fl)
      where
        fl = U.map (\(a, b) -> (a, f * b)) l
        c = U.foldl' (+) 0 (U.zipWith (\(a, y) (u, v) -> a * u + y * v) fl loadT)
        s = U.foldl' (+) 0 (U.zipWith (\(a, y) (u, v) -> a * v - y * u) fl loadT)
        r = hypot c s

data World = World
  { wSeed, wN :: !Int, wPca, wAuto :: !Bool
  , wClock, wMix :: !Double                   -- 時計と、因子分析 0 → 主成分分析 1 の切りかわり
  , wFa, wPc :: !Factor, wEf, wEp :: !Double  -- 2 つの方法の答えと、相関の作り直しのずれ
  , wCup :: !Int, wAxis :: !P2, wOwn :: !Vec }   -- 評価 1 件の例：カップ、軸の値、ことばだけの分

start02 :: World
start02 = analyse (World 105 30 False True 0 0 none none 0 0 0 (0, 0) U.empty)
  where none = Factor U.empty U.empty

analyse :: World -> World
analyse w = nextOne w { wFa = f { faL = toPlanted (faL f) }, wPc = p { faL = toPlanted (faL p) }, wEf = offRms r (reproCorr (faL f)), wEp = offRms r (reproCorr (faL p)) }
  where
    r = corrMatrix (panelRows (makePanel (wSeed w) (wN w)))
    f = pafFit r 150
    p = pcaLoad r

turnOf :: World -> Int                        -- 3 秒ごとの番号
turnOf w = floorI (wClock w / 3)

nextOne :: World -> World
nextOne w = withSeed (wSeed w * 31 + turnOf w) $ do
  o <- rndInt 12
  a <- randn
  b <- randn
  e <- randnV 10
  let (u, v) = pt cupTruth o
  pure w { wCup = o, wAxis = (sqrt 0.5 * (u + a), sqrt 0.5 * (v + b)), wOwn = e }

main :: IO ()
main = runSketch (sketch "105-02 Factor model" start02)
  { skBack  = col paperC
  , skStart = \_ -> printSelfTest selfTest >> pure start02
  , skStep  = \_ dt w -> pure (step (secs dt) w)
  , skDraw  = draw
  , skEvent = event }

step :: Double -> World -> World
step dt w0 = w2 { wMix = wMix w2 + ((if wPca w2 then 1 else 0) - wMix w2) * min 1 (dt * 6) }
  where
    w1 = w0 { wClock = wClock w0 + dt }
    w2 | turnOf w1 == turnOf w0 = w1
       | otherwise = nextOne w1 { wPca = if wAuto w1 && turnOf w1 `mod` 3 == 0 then not (wPca w1) else wPca w1 }

nowLoad :: World -> Int -> P2                 -- 切りかわりの途中の負荷量
nowLoad w i = (a * (1 - m) + c * m, b * (1 - m) + d * m)
  where { m = wMix w; (a, b) = pt (faL (wFa w)) i; (c, d) = pt (faL (wPc w)) i }

nowH2 :: World -> Int -> Double
nowH2 w i = ix (faH2 (wFa w)) i * (1 - wMix w) + ix (faH2 (wPc w)) i * wMix w

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Factor analysis: rating = shared axes + a part of its own"
      ("P: factor analysis / PCA (now " ++ (if wPca w then "PCA" else "factor analysis") ++ ")   up/down: people (" ++ show (wN w) ++ ")   left/right: other data (seed " ++ show (wSeed w) ++ ")   A: auto " ++ onOff (wAuto w) ++ "   R: restart   S: save")
  , drawPath w 40 110 610 (envH env - 340)
  , drawMake w 40 (envH env - 192) 610
  , drawBars w 700 150 (envW env - 740) (envH env - 360)
  , drawCompare w 700 (envH env - 160) (envW env - 740)
  , footNote env "Synthetic ratings. The axes can be called warmth and showiness only because we planted them"
  , drawSelfTest env selfTest ]

-- 軸（左の丸）→ ことば（右の札）。線の太さ = 負荷量の大きさ、梅紫 = +、緑 = −
drawPath :: World -> Float -> Float -> Float -> Float -> Picture
drawPath w x y wd h = Pictures
  [ sheetBox x y wd h
  , Pictures [ Color (colA (50 + 190 * abs lf) (if l > 0 then plumC else mossC)) (curve (1 + 9 * lf * lf) (ax + 52, fy k) (ax + 150, fy k) (tx - 90, wy i) (tx, wy i))
             | k <- [0, 1], i <- [0 .. 9], let l = (if k == 0 then fst else snd) (nowLoad w i), abs l >= 0.12, let lf = d2f l ]
  , Pictures [ Pictures [Color (col c) (circleAt ax (fy k) 112), txtC 15 sheetC ax (fy k + 1) s, txtC 14 sheetC ax (fy k + 21) ("axis " ++ show (k + 1))] | (k, c, s) <- [(0, mossC, "warmth"), (1, ochreC, "showiness")] ]
  , Pictures [ Pictures
      [ Color (col paperC) (rectTL tx (wy i - 13) 272 26), Color (col ruleC) (frameTL 1 tx (wy i - 13) 272 26)
      , txtC 14 inkC (tx + 136) (wy i + 5) (bothOf (wordOf i))
      , Color (col slateC) (lineW 1.4 (tx + 274, wy i) (tx + 290, wy i))
      , Color (colA 170 slateC) (circleAt (tx + 306) (wy i) (30 * d2f (sqrt (max 0 (1 - nowH2 w i))))) ] | i <- [0 .. 9] ]
  , txtR 14 slateC (x + wd) (y + h + 20) "circle = the word's own part" ]
  where
    ax = x + 76
    tx = x + wd - 330
    wy i = y + 34 + ((h - 60) * i2f i) / 9
    fy :: Int -> Float
    fy k = y + h * (if k == 0 then 0.28 else 0.72)
    curve sw (x0, y0) (x1, y1) (x2, y2) (x3, y3) = polyline sw [ (bez x0 x1 x2 x3 t, bez y0 y1 y2 y3 t) | n <- [0 .. 24 :: Int], let t = i2f n / 24 ]
    bez a b c d t = let u = 1 - t in u * u * u * a + 3 * u * u * t * b + 3 * u * t * t * c + t * t * t * d

-- 評価 1 件が作られるようす：共通の分 + 独自の分
drawMake :: World -> Float -> Float -> Float -> Picture
drawMake w x y wd = Pictures
  [ drawCup (wCup w) (x + 50) (y + 62) 80
  , txt 14 inkC x (y - 2) "how one rating is made"
  , txt 14 dimC x (y + 130) (cupName (wCup w))
  , Color (col ruleC) (lineW 1 (bx, by) (bx + st * 10, by))
  , Pictures (map bar [0 .. 9])
  , legSq plumC (bx + 70) (y + 130) "shared part"
  , legSq slateC (bx + 220) (y + 130) "own part"
  , legLn inkC (bx + 340) (y + 130) "sum = rating" ]
  where
    bx = x + 118
    st = (wd - 118) / 10
    by = y + 62
    t = wClock w - 3 * i2d (turnOf w)
    u = easeIO (t / 1.1)
    u2 = easeIO ((t - 1) / 1.1)
    bar i = Pictures [Color (col plumC) (up px (c * u)), Color (col slateC) (up (px + 15) (e * u2)), Color (col inkC) (lineW 2.4 (px - 2, v) (px + 31, v))]
      where
        (a, b) = pt loadT i
        c = a * fst (wAxis w) + b * snd (wAxis w)
        e = ix (wOwn w) i * sqrt (1 - ix commTrue i)
        px = bx + i2f i * st + 8
        v = by - d2f (clampv (c * u + e * u2) (-2.6) 2.6) * 20
        up p q = let h = d2f (clampv q (-2.4) 2.4) * 20 in rectTL p (min by (by - h)) 14 (abs h)

drawBars :: World -> Float -> Float -> Float -> Float -> Picture
drawBars w x y wd h = Pictures
  [ txt 14 inkC x (y - 32) "shared (communality) + own part = 1"
  , txt 14 dimC x (y - 12) "black mark = planted communality"
  , Pictures (map row [0 .. 9])
  , Pictures [ legSq c (x + dx) (y + h + 16) s | (dx, c, s) <- [(90, mossC, "warmth"), (190, ochreC, "showiness"), (320, slateC, "own part")] ] ]
  where
    bw = wd - 90 - 56
    st = h / 10
    row i = Pictures
      [ txtR 14 inkC (px - 10) (py + st * 0.6) (wGloss (wordOf i))
      , Color (col mossC) (rectTL px (py + 4) (bw * a) (st - 10))
      , Color (col ochreC) (rectTL (px + bw * a) (py + 4) (bw * b) (st - 10))
      , Color (colA 70 slateC) (rectTL (px + bw * h2) (py + 4) (bw * (1 - h2)) (st - 10))
      , Color (col inkC) (lineW 3 (px + bw * tr, py + 1) (px + bw * tr, py + st - 3))
      , txt 14 inkC (px + bw + 10) (py + st * 0.6) (fmtN (nowH2 w i) 2) ]
      where
        px = x + 90
        py = y + i2f i * st
        (l1, l2) = nowLoad w i
        a = d2f (l1 * l1)
        b = d2f (l2 * l2)
        h2 = d2f (nowH2 w i)
        tr = d2f (ix commTrue i)

drawCompare :: World -> Float -> Float -> Float -> Picture
drawCompare w x y wd = Pictures (zipWith one [0 :: Int ..] [("factor analysis", wEf w, meanV (faH2 (wFa w)), mossC), ("PCA", wEp w, meanV (faH2 (wPc w)), plumC)])
  where
    cw = (wd - 20) / 2
    one k (n, e, m, c) = Pictures
      [ sheetBox px y cw 104
      , if (k == 1) == wPca w then Color (col c) (rectTL px y 7 104) else Blank
      , txt 16 c (px + 20) (y + 26) n
      , txt 14 inkC (px + 20) (y + 50) ("correlation gap " ++ fmtN e 3)
      , txt 14 inkC (px + 20) (y + 71) ("mean shared " ++ fmtN m 2)
      , txt 14 dimC (px + 20) (y + 92) ("(planted " ++ fmtN (meanV commTrue) 2 ++ ")") ]
      where px = x + i2f k * (cw + 20)

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just (KC 'p') -> pure w { wPca = not (wPca w), wAuto = False }
  Just KU -> pure (analyse w { wN = min 120 (wN w * 2) })
  Just KD -> pure (analyse w { wN = max 15 (wN w `div` 2) })
  Just KR -> pure (analyse w { wSeed = wSeed w + 1 })
  Just KL -> pure (analyse w { wSeed = max 1 (wSeed w - 1) })
  Just (KC 'a') -> pure w { wAuto = not (wAuto w) }
  Just (KC 'r') -> pure start02
  Just (KC 's') -> saveSvg "factor_model" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. P で切りかえて、棒の長さと黒い印（植えた共通性）のずれをくらべよう。主成分分析はどちらへずれる？
-- 2. ↓ で人数を 15 人にすると、推定はどれくらいふらつく？ ← → でデータを変えて見よう
-- 3. 独自性がいちばん大きいことばはどれ？ そのことばは、軸だけでは説明しにくい
-- 4. ★ 道具の loadT（植えた負荷量）を 1 つ変えて、因子分析が見つけられるか試そう（2 乗の和は 1 より小さく）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("相関の表は対称で、対角は 1", and [ ixM r i i == 1 && ixM r i j == ixM r j i && abs (ixM r i j) <= 1 | i <- ws, j <- ws ])
  , ("見つけた軸の平面は、植えた平面に近い（ちがい " ++ fmtN pd 3 ++ " < 0.15。0 = 同じ、1 = 直交）", pd < 0.15)
  , ("……ことばの順をまぜた、まちがった平面とは遠い（" ++ fmtN pw 2 ++ "）", pw > 0.4)
  , ("共通性（負荷量の 2 乗の和）+ 独自性 = 1 で、どちらも 0〜1", and [ let { (a, b) = pt (faL f) i; u = 1 - ix (faH2 f) i } in near (a * a + b * b + u) 1 1e-6 && u > 0 && u < 1 | i <- ws ])
  , ("共通性は、植えた値と 0.15 以内で一致（最大のずれ " ++ fmtN er 2 ++ "）", er < 0.15)
  , ("ことばどうしの相関の作り直しは、因子分析のほうが 2 倍以上正確（" ++ fmtN ef 3 ++ " と " ++ fmtN ep 3 ++ "）", ef < 0.5 * ep && ef < 0.04)
  , ("主成分分析は共通性を大きめに見積もる（平均 " ++ fmtN mp 2 ++ " > " ++ fmtN mf 2 ++ "）", mp > mf + 0.04 && abs (mf - meanV commTrue) < 0.05)
  , ("軸の向きをそろえても、作り直した相関は同じ（1e-9 以内）", let { q = reproCorr (toPlanted (faL f)); q0 = reproCorr (faL f) } in and [ near (ixM q i j) (ixM q0 i j) 1e-9 | i <- ws, j <- ws ]) ]
  where
    ws = [0 .. 9]
    r = corrMatrix (panelRows (makePanel 105 30))
    f = pafFit r 150
    p = pcaLoad r
    pd = projDiff (faL f) loadT
    pw = projDiff (faL f) (U.imap (\i (_, b) -> (fst (pt loadT ((i * 3 + 1) `mod` 10)), b)) loadT)
    er = maxOf [ abs (ix (faH2 f) i - ix commTrue i) | i <- ws ]
    ef = offRms r (reproCorr (faL f))
    ep = offRms r (reproCorr (faL p))
    mp = meanV (faH2 p)
    mf = meanV (faH2 f)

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

colM :: Mat -> Int -> Vec                     -- 表の j 列目
colM m j = U.convert (V.map (`ix` j) m)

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

easeIO :: Double -> Double                    -- なめらかな 0 → 1
easeIO v = t * t * (3 - 2 * t)
  where t = clampv v 0 1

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

randn :: R Double                             -- 標準正規乱数
randn = R (\s -> (gaussAt s 0, s + 2 * rngStep))

randnV :: Int -> R Vec                        -- 標準正規乱数を n 個
randnV n = R (\s -> (U.generate n (gaussAt s), s + 2 * fromIntegral n * rngStep))

rndInt :: Int -> R Int                        -- 0〜n−1 の整数
rndInt n = fmap (\u -> min (n - 1) (floorI (u * i2d n))) rnd

-- ---- 統計の小さな道具
dotV :: Vec -> Vec -> Double
dotV a b = U.foldl' (+) 0 (U.zipWith (*) a b)

corrMatrix :: Mat -> Mat                      -- 行 = 評価 1 件、列 = ことば → ことばどうしの相関の表
corrMatrix rows = mat p p (\a b -> if a == b then 1 else let (i, j) = (max a b, min a b) in dotV (cs V.! i) (cs V.! j) / sqrt (ix s i * ix s j))
  where
    n = i2d (V.length rows)
    p = maybe 0 U.length (rows V.!? 0)
    cs = V.generate p (\j -> let { c = colM rows j; m = U.foldl' (\t v -> t + v / n) 0 c } in U.map (subtract m) c)   -- 平均を引いた列
    s = U.generate p (\j -> dotV (cs V.! j) (cs V.! j))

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
data Adj = Adj { wRomaji, wGloss :: String }     -- 評価のことば：ローマ字と、短い英語の意味

wordsL, antisL :: [Adj]                     -- 左の語と、右の（反対の）語
wordsL =
  [ Adj "atatakai" "warm", Adj "yawarakai" "soft", Adj "shitashimiyasui" "friendly", Adj "soboku" "rustic", Adj "ochitsuita" "calm"
  , Adj "hanayaka" "showy", Adj "koseiteki" "unique", Adj "ugoki-no-aru" "lively", Adj "karoyaka" "airy", Adj "atarashii" "new" ]
antisL =
  [ Adj "tsumetai" "cold", Adj "katai" "hard", Adj "yosoyososhii" "distant", Adj "te-no-konda" "elaborate", Adj "ochitsukanai" "restless"
  , Adj "jimi" "plain", Adj "futsuu" "ordinary", Adj "shizuka" "quiet", Adj "omoomoshii" "heavy", Adj "kofuu" "old" ]

wordOf :: Int -> Adj                        -- i 番目の左の語
wordOf i = at' wordsL i (Adj "?" "?")

bothOf :: Adj -> String                     -- "atatakai (warm)"
bothOf w = wRomaji w ++ " (" ++ wGloss w ++ ")"

loadT :: Pts                                  -- ★ 植えた答え：軸 1「温かみ」と軸 2「はなやかさ」への負荷量
loadT = U.fromList [(0.85, 0.05), (0.78, -0.05), (0.72, 0.15), (0.66, -0.2), (0.58, -0.45), (0.1, 0.84), (-0.1, 0.74), (0.05, 0.78), (0.35, 0.55), (-0.3, 0.62)]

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

type Panel = V.Vector Mat                     -- 評価の箱：[人][カップ][ことば]

-- 平均 0・分散 1 の連続の目もり。1 件ごとに正規乱数を 12 個使う（軸のずれ 2 個 + ことばだけの分 10 個）
makePanel :: Int -> Int -> Panel
makePanel seed nR = V.generate nR (\r -> V.generate 12 (one r))
  where
    s = seedOf seed
    h = sqrt 0.5
    one r o = U.generate 10 rate
      where
        z k = gaussAt s (12 * (12 * r + o) + k)
        (t0, t1) = pt cupTruth o
        !f0 = h * t0 + h * z 0                -- 共通の軸 = カップの印象（半分）+ その人がそのカップに感じたずれ（半分）
        !f1 = h * t1 + h * z 1
        rate w = let (a, b) = pt loadT w in a * f0 + b * f1 + sqrt (1 - a * a - b * b) * z (2 + w)

panelRows :: Panel -> Mat                     -- 人 × カップの 1 件ずつを縦に積む
panelRows = V.concat . V.toList

-- ---- 因子分析：主因子法（共通性の推定 → 固有ベクトル → 共通性…をくり返す）と、バリマックス回転。軸は 2 本
data Factor = Factor { faL :: !Pts, faH2 :: !Vec }   -- 負荷量（ことばごとに軸 1・軸 2）と、共通性

top2 :: Eig -> Pts                            -- 固有ベクトル × √固有値（大きいほうから 2 つ）
top2 e = U.generate (U.length (eVals e)) (\i -> (one 0 i, one 1 i))
  where one c i = ixM (eVecs e) c i * sqrt (max 0 (ix (eVals e) c))

pafFit :: Mat -> Int -> Factor                -- 主因子法。iters = くり返しの上限
pafFit r iters = go 0 (U.generate p (\i -> maxOf [ abs (ixM r i j) | j <- [0 .. p - 1], j /= i ]))
  where
    p = V.length r
    go :: Int -> Vec -> Factor
    go it h2
      | dif < 1e-7 || it + 1 >= iters = Factor l nx
      | otherwise = go (it + 1) nx
      where
        l = top2 (eigSym (mat p p (\i j -> if i == j then ix h2 i else ixM r i j)))
        nx = U.map (\(a, b) -> clampv (a * a + b * b) 0 0.995) l
        dif = maxOf (U.toList (U.zipWith (\a b -> abs (a - b)) nx h2))

pcaLoad :: Mat -> Factor                      -- 主成分分析の負荷量
pcaLoad r = let l = top2 (eigSym r) in Factor l (U.map (\(a, b) -> a * a + b * b) l)

reproCorr :: Pts -> Mat                       -- ΛΛᵀ：軸だけで作り直した相関
reproCorr l = mat n n (\i j -> let { (a, b) = pt l i; (c, d) = pt l j } in a * c + b * d)
  where n = U.length l

offRms :: Mat -> Mat -> Double                -- 対角の外だけの食い違い
offRms r q = sqrt (meanOf [ sq (ixM r i j - ixM q i j) | i <- [0 .. V.length r - 1], j <- [0 .. i - 1] ])

-- 2 つの負荷量の表が張る平面のちがい（射影行列の差の大きさ ÷ √(2k)。0 = 同じ、1 = 直交）
projDiff :: Pts -> Pts -> Double
projDiff a b = sqrt (sum' [ sq (x - y) | (x, y) <- zip (U.toList (flatM (prj a))) (U.toList (flatM (prj b))) ] / 4)
  where
    prj l = let { v = eVecs (eigSym (reproCorr l)); n = U.length l } in mat n n (\i j -> ixM v 0 i * ixM v 0 j + ixM v 1 i * ixM v 1 j)

-- ---- カップの絵（gloss にはグラデーションがないので、細いたての帯を並べて丸みを出す）
drawCup :: Int -> Float -> Float -> Float -> Picture   -- カップ o を、中心 (x, y)、高さ s で
drawCup o x y s = Translate x y (Scale s s (fromMaybe Blank (cupPics V.!? (2 * o + (if s < 36 then 0 else 1)))))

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

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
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

legSq, legLn, legDot :: RGB -> Float -> Float -> String -> Picture   -- 凡例：四角・線・丸のしるしと名前
legSq c x y s = Pictures [Color (col c) (rectTL x (y - 11) 11 11), txt 14 c (x + 17) y s]
legLn c x y s = Pictures [Color (col c) (rectTL x (y - 7) 16 3), txt 14 c (x + 22) y s]
legDot c x y s = Pictures [Color (col c) (circleAt (x + 5) (y - 5) 11), txt 14 c (x + 17) y s]

circleAt :: Float -> Float -> Float -> Picture -- 中心 (x, y)、直径 d の円
circleAt x y d = Translate x y (disc (max 0 d / 2))

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

sheetBox :: Float -> Float -> Float -> Float -> Picture -- 標本カード（うすい影と、紙の色の四角）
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
drawSelfTest env rs = txtR 14 (if all snd rs then mossC else badC) (envW env - 32) (envH env - 16) (selfTestLine rs)
