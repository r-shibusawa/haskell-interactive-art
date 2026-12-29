-- ============================================
-- 03 全体の点数から、部品の価値を（コンジョイント分析）─ 人に聞くのは「このランプ、どれくらいほしい？」だけ。部品ごとには聞かない。
-- 部品の組み合わせをうまく選んだ 18 個（直交計画。02 の考え方）への点数から、部品ごとの価値（部分効用）を最小二乗法で取り出す。
-- 部分効用は、項目ごとに「足す定数」が決まらないので、項目の中の平均を 0 にそろえる。大事さの割合 = その項目の最大 − 最小 ÷ 全項目の合計。
-- 注意：大事さは「人の心の中の重み」だけでは決まらない。高さを 45〜75 cm で聞くか、55〜65 cm で聞くかで、大事さの割合は変わる。
-- 1〜3 グループ A・B・C　↑↓ 人数　← → 高さの幅　スペース 別の人たち　A 自動　R 最初から　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', nub)
import Data.Maybe (fromMaybe)
import qualified Data.Map.Strict as Map
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word32, Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

cj :: [(String, [String])]                    -- 調べる項目と種類
cj = [("shade", ["round", "flared", "drum"]), ("height", ["low", "middle", "tall"]), ("colour", ["cream", "brick", "ink"]), ("light", ["warm", "between", "white"]), ("level", ["dim", "bright"])]

cjN :: [Int]
cjN = map (length . snd) cj

plantC :: [[[Double]]]                        -- ★ 植えた答え：グループごとの部分効用（この教材で決めた模型）。高さは「幅」をかける前の値
plantC =
  [ [[0.9, 0, -0.9], [0.5, 0, -0.5], [0.3, 0.3, -0.6], [0.8, 0, -0.8], [0.2, -0.2]]
  , [[-0.4, -0.2, 0.6], [-0.9, 0, 0.9], [-0.3, -0.5, 0.8], [-0.2, 0, 0.2], [-0.5, 0.5]]
  , [[0, 0.3, -0.3], [0, 0, 0], [0.2, 1.0, -1.2], [0.5, 0.1, -0.6], [-0.3, 0.3]] ]

noiseC :: Double                              -- ★ 1 回の答えの誤差
noiseC = 1.2

crowds :: [Int]                               -- ★ 人数
crowds = [1, 5, 20, 100]

spans :: [Double]                             -- ★ 高さの幅の倍率
spans = [0.33, 1, 1.6]

-- L9 の 4 列 × 明るさ 2 種類 = 18 個。どの 2 項目も、全部の組が同じ回数
plan18 :: [[Int]]
plan18 = [ [i, j, (i + j) `mod` 3, (i + 2 * j) `mod` 3, e] | e <- [0, 1], i <- [0 .. 2], j <- [0 .. 2] ]

truthOf :: Int -> Double -> [[Double]]
truthOf g span0 = [ if k == 1 then map (* span0) r else r | (k, r) <- zip [0 :: Int ..] (at' plantC g []) ]

askPeople :: [[Double]] -> Int -> Double -> Int -> [Double]   -- n 人の点数の平均（まん中が 5 点）
askPeople pw n sd seed = withSeed seed (mapR one plan18)
  where one d = fmap (\z -> 5 + U.foldl' (\s e -> s + sumParts pw d + sd * e) 0 z / i2d n) (randnV n)

data Conj = Conj { cPw :: [[Double]], cImp, cY :: [Double], cR2 :: !Double }   -- 部分効用、大事さの割合、点数、決定係数

conjoint :: [Double] -> Conj
conjoint y = Conj pw (map (/ tot) sp) y (1 - fSse f / max 1e-12 (sum' [ sq (v - meanOf y) | v <- y ]))
  where
    f = fromMaybe (Fit (U.replicate 12 0) U.empty 0) (lsFit 0 (V.fromList (map (dummyRow cjN) plan18)) (U.fromList y))
    pw = partsOf cjN (fB f)
    sp = [ maxOf r - minOf r | r <- pw ]
    tot = max 1e-12 (sum' sp)

data World = World { wGrp, wNp, wSpan, wSeed, wTick :: !Int, wClock :: !Double, wAuto :: !Bool, wFit :: !Conj, wShow :: [[Double]] }

start3 :: World
start3 = let w = refit (World 0 2 1 1 0 0 True (Conj [] [] [] 0) []) in w { wShow = cPw (wFit w) }

refit :: World -> World
refit w = w { wFit = conjoint (askPeople (truthOf (wGrp w) (at' spans (wSpan w) 1)) (at' crowds (wNp w) 1) noiseC (300 + 17 * wSeed w + wGrp w)) }

lamp3 :: Int -> [Int] -> Lamp                 -- 高さの幅 sp に合わせて、背の高さを変えて描く
lamp3 sp d = (lampOfD [g 0, 1, at' [0, 2, 3] (g 2) 0, g 3, g 4, 1]) { lHt = 0.8 + i2d (g 1 - 1) * at' [0.06, 0.18, 0.24] sp 0 }
  where g k = at' d k 0

main :: IO ()
main = runSketch (sketch "110-03 Conjoint analysis" start3)
  { skBack  = col walnutC
  , skStart = \_ -> printSelfTest selfTest >> pure start3
  , skStep  = \_ dt w -> pure (step (secs dt) w)
  , skDraw  = draw
  , skEvent = event }

step :: Double -> World -> World
step dt w0 = w2 { wShow = forceList [ forceList (zipWith (\v t -> v + (t - v) * follow 6 dt) r t0) | (r, t0) <- zip (wShow w2) (cPw (wFit w2)) ] }
  where
    w1 = w0 { wClock = wClock w0 + dt }
    n = wTick w1 + 1
    w2 | not (wAuto w1 && wClock w1 > 4) = w1
       | otherwise = refit (scene w1 { wClock = 0, wTick = n })
    scene w = case n `mod` 4 of
      1 -> w { wSpan = 0 }
      2 -> w { wSpan = 2 }
      0 -> w { wSpan = 1, wGrp = (wGrp w + 1) `mod` 3 }
      _ -> w { wSpan = 1, wSeed = wSeed w + 1 }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "From whole scores to the worth of parts (conjoint analysis)"
      ("1-3: group (" ++ take 1 (drop (wGrp w) "ABC") ++ ")   up/down: people (" ++ show (at' crowds (wNp w) 1) ++ ")   left/right: range of heights (" ++ at' ["narrow", "normal", "wide"] (wSpan w) "" ++ ")   space: other people   A: auto " ++ onOff (wAuto w) ++ "   R: restart   S: save")
  , drawShelf w 32 128 w1 (envH env - 180)
  , txt 14 inkC x 118 "worth of parts (mean 0 in each)", bars
  , legSq glowC x (yy + 12) "computed", Color (col clayC) (rectTL (x + 120) (yy + 1) 3 12), txt 14 clayC (x + 130) (yy + 12) "planted"
  , txtR 14 dimC (envW env - 300) (yy + 12) ("R2 = " ++ fmtN (cR2 (wFit w)) 2)
  , drawImp env w (envW env - 270) 128 238
  , footNote env "Synthetic ratings. The tastes of the groups are our own model, not tied to who people are"
  , drawSelfTest env selfTest ]
  where
    w1 = min 470 (envW env * 0.36)
    x = 68 + w1
    (bars, yy) = partBars x 128 (envW env - x - 300) (min 34 ((envH env - 260) / 14)) 10 8 88 1.75 cj (Just (wShow w)) (truthOf (wGrp w) (at' spans (wSpan w) 1))

drawShelf :: World -> Float -> Float -> Float -> Float -> Picture
drawShelf w x y wd h = Pictures
  [ txt 14 inkC x (y - 10) "the 18 shown, and the mean score"
  , Pictures [ wallBox (x, y + i2f r * ch, wd, ch - 8) (Just (y + i2f (r + 1) * ch - 48))
                 [ put (lamp3 (wSpan w) d) (x + (i2f i + 0.5) * cw) (y + i2f (r + 1) * ch - 40) (min (cw * 1.25) (ch * 0.62)) | (i, d) <- zip [0 :: Int ..] (take 6 (drop (6 * r) plan18)) ] | r <- [0 .. 2 :: Int] ]
  , Pictures [ txtC 14 (if v > 5 then glowC else inkC) (x + (i2f (i `mod` 6) + 0.5) * cw) (y + i2f (i `div` 6 + 1) * ch - 15) (fmtN v 1) | (i, v) <- zip [0 :: Int ..] (cY (wFit w)) ] ]
  where cw = wd / 6
        ch = h / 3

drawImp :: Env -> World -> Float -> Float -> Float -> Picture
drawImp env w x y wd = Pictures
  [ txt 14 inkC x (y - 10) "share of importance"
  , Pictures [ Pictures [Color (col c) (rectTL x yy 54 (hh - 2)), if v > 0.05 then txt 14 (if i == 1 then clayC else inkC) (x + 66) (yy + hh / 2 + 5) (nm ++ "  " ++ fmtN (100 * v) 0 ++ " %") else Blank]
             | (i, (v, (nm, (c, yy)))) <- zip [0 :: Int ..] (zip (cImp (wFit w)) (zip (map fst cj) (zip [glowC, clayC, sageC, mistC, brassC] tops))), let hh = tall v ]
  , para x (y + 246) wd dimC "Change the range of heights: the same people, but \"importance of height\" changes. Read it with what was compared"
  , wallBox (x, y2, wd, hb) (Just (y2 + hb - 44)) [put (lamp3 (wSpan w) best) (x + wd / 2) (y2 + hb - 28) (min (wd * 0.8) (hb * 0.72))]
  , txt 14 inkC (x + 10) (y2 + 20) "best total worth" ]
  where
    tall v = max 2 (d2f v * 230)
    tops = scanl (+) y (map tall (cImp (wFit w)))
    y2 = y + 358
    hb = envH env - 52 - y2
    best = map argMax (cPw (wFit w))

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just (KC c) | c >= '1' && c <= '3' -> go w { wGrp = fromEnum c - 49 }
  Just KU -> go w { wNp = min 3 (wNp w + 1) }
  Just KD -> go w { wNp = max 0 (wNp w - 1) }
  Just KR -> go w { wSpan = min 2 (wSpan w + 1) }
  Just KL -> go w { wSpan = max 0 (wSpan w - 1) }
  Just (KC ' ') -> go w { wSeed = wSeed w + 1 }
  Just (KC 'a') -> pure w { wAuto = not (wAuto w), wClock = 0 }
  Just (KC 'r') -> pure start3
  Just (KC 's') -> saveSvg "conjoint" env (draw env w) >> pure w
  _ -> pure w
  where go q = pure (refit q { wAuto = False })

-- ---------- やってみよう ----------
-- 1. 1・2・3 でグループを変えると、いちばん大事な項目と、右下の「いちばんの組」はどう変わる？
-- 2. ↓ で 1 人だけにすると、棒は植えた答え（┃）からどれくらいずれる？　スペースで何人か見てみよう
-- 3. ← → で高さの幅を変えよう。ほかの項目の「価値」は変わらないのに、「大事さの割合」が変わるのはなぜ？
-- 4. ★ plantC の数字を変えて、「光の色だけを気にするグループ」を作ろう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("18 個の中で、どの 2 項目（" ++ show (length prs) ++ " 組）も、全部の組み合わせが同じ回数", length prs == 10 && all fair prs)
  , ("誤差がなければ、植えた価値がそのまま戻る（1e-9 以内）", far z t0 < 1e-9 && near (cR2 z) 1 1e-9)
  , ("100 人の平均なら、どのグループも 0.2 以内で戻る（最大のずれ " ++ fmtN (maxOf (map fst every)) 2 ++ "）", all (\(e, _) -> e < 0.2 && e > 0) every)
  , ("大事さの割合は 0 以上で、合計は 1", all (\(_, f) -> near (sum' (cImp f)) 1 1e-9 && all (>= 0) (cImp f)) every && maxOf (concatMap (cImp . snd) (take 1 every)) > 0.2)
  , ("項目ごとの価値の平均は 0", all (\(_, f) -> length (cPw f) == 5 && all (\r -> near (meanOf r) 0 1e-9) (cPw f)) every)
  , ("100 人の平均のずれは、1 人のずれの 1/10 くらい（比 " ++ fmtN (e2 / e1) 2 ++ "）", e2 / e1 > 0.05 && e2 / e1 < 0.2)
  , ("高さの幅を変えると、高さの大事さだけでなく、割合が全部変わる。形の価値は同じ", imp wide 1 > imp narrow 1 + 0.1 && imp wide 0 < imp narrow 0 - 0.02 && and (zipWith (\a b -> near a b 1e-9) (headOr [] (cPw wide)) (headOr [9] (cPw narrow)))) ]
  where
    prs = [ (a, b) | a <- [0 .. 4], b <- [0 .. a - 1] ]
    fair (a, b) = let m = Map.fromListWith (+) [ ((at' d a 0, at' d b 0), 1 :: Int) | d <- plan18 ]
                  in Map.size m == at' cjN a 0 * at' cjN b 0 && length (nub (Map.elems m)) == 1
    far f t = maxOf (concat (zipWith (zipWith (\v u -> abs (v - u))) (cPw f) t))
    t0 = truthOf 0 1
    z = conjoint (askPeople t0 1 0 1)
    every = [ (far f t, f) | g <- [0 .. 2], let { t = truthOf g 1; f = conjoint (askPeople t 100 noiseC (40 + g)) } ]
    e1 = sum' [ far (conjoint (askPeople t0 1 noiseC (70 + s))) t0 / 12 | s <- [0 .. 11] ]
    e2 = sum' [ far (conjoint (askPeople t0 100 noiseC (90 + s))) t0 / 12 | s <- [0 .. 11] ]
    imp f k = at' (cImp f) k 0
    narrow = conjoint (askPeople (truthOf 0 (at' spans 0 1)) 1 0 1)
    wide = conjoint (askPeople (truthOf 0 (at' spans 2 1)) 1 0 1)

-- ==================================================
-- ここから下は「ランプ工房の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（工房のランプ：くるみの木、電球のあかり、真ちゅう、夕方のしっくいの壁）
type Vec = U.Vector Double                    -- 数の列

type Mat = V.Vector Vec                       -- 数の表（行のならび）

type RGB = (Float, Float, Float)

walnutC :: RGB
walnutC = (35, 26, 21)                        -- 背景（くるみの木）

boardC :: RGB
boardC = (51, 39, 32)                         -- グラフや表の下の板

rimC :: RGB
rimC = (96, 76, 60)                           -- けい線

wallC :: RGB
wallC = (62, 71, 78)                          -- しっくいの壁（まん中あたり）

inkC :: RGB
inkC = (246, 236, 218)                        -- 文字

dimC :: RGB
dimC = (190, 172, 150)                        -- うすい文字

glowC :: RGB
glowC = (255, 200, 116)                       -- 電球のあかり

brassC :: RGB
brassC = (212, 166, 86)                       -- 真ちゅう

clayC :: RGB
clayC = (226, 124, 88)                        -- れんが

sageC :: RGB
sageC = (140, 192, 164)                       -- 青磁

mistC :: RGB
mistC = (158, 190, 212)                       -- 夕方の空

badC :: RGB
badC = (255, 112, 100)                        -- まちがい・注意

okC :: RGB
okC = (150, 210, 160)                         -- よい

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

f2d :: Float -> Double
f2d = realToFrac

i2d :: Int -> Double
i2d = fromIntegral

i2f :: Int -> Float
i2f = fromIntegral

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

sq :: Double -> Double
sq v = v * v

sum' :: [Double] -> Double                    -- 前から順に足す
sum' = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sum' xs / i2d (length xs)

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

data Fit = Fit { fB, fPred :: !Vec, fSse :: !Double }   -- 係数、予測、残差の 2 乗和

-- 最小二乗法：(XᵀX + ridge·I) b = Xᵀy
lsFit :: Double -> Mat -> Vec -> Maybe Fit
lsFit ridge x y = fmap make (solveLin a c)
  where
    p = maybe 0 U.length (x V.!? 0)
    cs = V.generate p (colM x)
    a = mat p p (\i j -> U.foldl' (+) (if i == j then ridge else 0) (U.zipWith (*) (cs V.! i) (cs V.! j)))
    c = U.generate p (\i -> dotV (cs V.! i) y)
    make b = let pr = U.convert (V.map (\r -> dotV r b) x)
             in Fit b pr (U.sum (U.map (\v -> v * v) (U.zipWith (-) y pr)))

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env ps = Translate (negate (envW env) / 2) (envH env / 2) (Scale 1 (-1) (Pictures (Color (col walnutC) (rectTL 0 0 (envW env) (envH env)) : ps)))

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

type Box = (Float, Float, Float, Float)       -- 左上 (x, y)、幅、高さ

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

boardBox :: Float -> Float -> Float -> Float -> Picture -- グラフや表の下にしく板
boardBox x y w h = Pictures [Color (col boardC) (rectTL x y w h), Color (col rimC) (frameTL 1 x y w h)]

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

-- ---- いちばん大きいものの番号（同点なら小さい番号）
argMax :: [Double] -> Int
argMax xs = case zip [0 ..] xs of
  [] -> 0
  (p : ps) -> fst (foldl' (\a b -> if snd b > snd a then b else a) p ps)

-- ---- ランプの絵：1 個のランプは 9 つの数で決まる
--   lWt・lWb かさの上と下の半分の幅、lBu ふくらみ、lHs かさの高さ、lHt 全体の高さ、lCol かさの色
--   lWm 光のあたたかさ（0 白 〜 1 電球色）、lLum 明るさ、lSt 台（0 三脚・1 真ちゅうの棒・2 石の台）
data Lamp = Lamp { lWt, lWb, lBu, lHs, lHt :: !Double, lCol :: !RGB, lWm, lLum :: !Double, lSt :: !Int } deriving (Eq, Ord)

shadeCols :: [RGB]                            -- かさの色：生成り・青磁・れんが・墨
shadeCols = [(240, 226, 196), (146, 180, 168), (196, 92, 58), (78, 70, 82)]

lightCol :: Double -> RGB
lightCol t = mixCol (206, 224, 255) (255, 170, 84) (clampv t 0 1)

-- 色のうつり変わり：[(位置 0〜1, 色)] の間を混ぜる
rampCol :: [(Double, RGB)] -> Double -> RGB
rampCol stops t = case stops of
  ((a, c) : rest@((b, e) : _)) | t <= a -> c
                               | t <= b -> mixCol c e ((t - a) / (b - a))
                               | otherwise -> rampCol rest t
  [(_, c)] -> c
  [] -> walnutC

-- たてに nr 段、横に nc 列の升目で面を塗る（gloss には色のグラデーションがないので、升目ごとに色を変える）
--   hw q：上から q（0〜1）の所の半分の幅、yy u q：横 u（−1〜1）・たて q の高さ、shade x y：その場所の色
meshFill :: Int -> Int -> (Double -> Double) -> (Double -> Double -> Double) -> (Double -> Double -> Color) -> Picture
meshFill nc nr hw yy shade = Pictures
  [ Color (shade ((u0 + u1) / 2 * hw qm) (yy ((u0 + u1) / 2) qm)) (Polygon [p u0 q0, p u2 q0, p u2 q2, p u0 q2])
  | j <- [0 .. nr - 1], i <- [0 .. nc - 1]
  , let { u0 = cut i; u1 = cut (i + 1); u2 = min 1 (u1 + 0.3 * (u1 - u0)); q0 = i2d j / i2d nr; q1 = i2d (j + 1) / i2d nr; q2 = min 1 (q1 + 0.3 * (q1 - q0)); qm = (q0 + q1) / 2 } ]
  where cut i = 2 * i2d i / i2d nc - 1
        p u q = (d2f (100 * u * hw q), d2f (100 * yy u q))

-- 台の下のまん中が (0, 0)、高さ 1 を 100 とした大きさのランプ（あかりの広がりは wallBox が描く）。q：細かさ 0〜3、fade：色のうすめ方
paintLamp :: Int -> (RGB -> RGB) -> Lamp -> Picture
paintLamp q fade p = Pictures [stand, opening, meshFill nc nr hw yy body, edge]
  where
    pick a b c d = case q of { 0 -> a; 1 -> b; 2 -> c; _ -> d }
    (nc, nr) = pick (4, 1) (8, 2) (14, 5) (28, 9) :: (Int, Int)
    f v = d2f (100 * v)
    light = lightCol (lWm p)
    lum = lLum p
    t = negate (lHt p)
    b = t + lHs p
    mid = (t + b) / 2
    (wt, wb, bu) = (lWt p, lWb p, lBu p)
    bez a c d e z = let y = 1 - z in y * y * y * a + 3 * y * y * z * c + 3 * y * z * z * d + z * z * z * e
    hw = bez wt (wt + (wb - wt) / 3 + 1.5 * bu) (wt + (wb - wt) * 2 / 3 + 1.25 * bu) wb
    yy u z = bez t (t + lHs p / 3 - 0.42 * bu) (t + lHs p * 2 / 3 + 0.1 * bu) b z + (1 - u * u) * (0.045 * z - 0.015)
    lit = let { (r, g, e) = lCol p; (x, y, z) = light; h c l = d2f (clampv (f2d c * (0.42 + 0.5 * lum) * (0.55 + 0.45 * (f2d l / 255)) + 26 * lum) 0 255) } in (h r x, h g y, h e z)
    hot = mixCol lit light (0.62 * lum)
    dark = mixCol lit (24, 16, 14) 0.42
    wide = max wt wb + bu
    body x y = col (fade (mixCol (rampCol [(0, dark), (0.28, lit), (0.5, hot), (0.74, lit), (1, dark)] ((x + wide) / (2 * wide))) (mixCol (mixCol light (255, 255, 240) 0.55) light near0) (0.62 * lum * (1 - near0))))
      where near0 = clampv ((hypot x (y - mid - 0.05) - 0.01) / 0.25) 0 1
    opening = if q == 0 then Blank else Color (withA (d2f (0.35 + 0.65 * lum)) (col (fade (mixCol light (255, 255, 255) 0.5)))) (oval 0 (f b) (f (wb * 0.97)) 3.6)
    oval cx cy rx ry = Polygon [ (cx + rx * cos a, cy + ry * sin a) | k <- [0 .. 23 :: Int], let a = 2 * pi * i2f k / 24 ]
    rim = [ (u * hw 0, yy u 0) | u <- steps ] ++ [ (hw z, yy 1 z) | z <- zs ] ++ [ (u * hw 1, yy u 1) | u <- reverse steps ] ++ [ (negate (hw z), yy (-1) z) | z <- reverse zs ]
    steps = [ i2d k / 5 - 1 | k <- [0 .. 10 :: Int] ]
    zs = [ i2d k / i2d nr | k <- [1 .. nr] ]
    edge | q == 0 = Blank
         | q == 3 = Color rimCol (thickPath 0.9 ring0)
         | otherwise = Color rimCol (Line ring0)
      where rimCol = colA 217 (fade (mixCol lit (255, 244, 220) 0.35))
            ring0 = [ (f x, f y) | (x, y) <- rim ++ take 1 rim ]
    metal w x = col (fade (rampCol [(0, (104, 72, 34)), (0.35, (248, 216, 150)), (0.6, (196, 146, 72)), (1, (92, 62, 30))] ((x + w) / (2 * w))))
    rod r w y0 y1 = meshFill (pick 1 2 4 5) 1 (const r) (\_ z -> y0 + (y1 - y0) * z) (\x _ -> metal w x)
    stand = case lSt p of
      0 -> Pictures [ Color (col (fade c)) (thickLine 3.4 (f (x * 0.1), f (b + 0.02)) (f x, if x == 0 then -3 else 0.5)) | (x, c) <- [(0, (84, 54, 34)), (-0.19, (150, 102, 64)), (0.19, (122, 80, 50))] ]
      1 -> Pictures [rod 0.013 0.018 (b - 0.04) (-0.01), Pictures [ slice i | i <- [0 .. ne - 1] ], if q < 2 then Blank else Color (withA 0.35 (col (fade (255, 240, 205)))) (oval (-2) (-0.8) 12 1.6)]
      _ -> Pictures [rod 0.012 0.016 (b - 0.04) (b + 0.06), meshFill (pick 3 5 8 14) (pick 1 3 5 8) (quad 0.045 0.17 0.1) (\u z -> quad th (th * 0.45) 0.012 z + (1 - u * u) * 0.011 * z) (\x _ -> col (fade (rampCol [(0, (98, 104, 108)), (0.35, (206, 208, 204)), (1, (84, 88, 94))] ((x + 0.12) / 0.25))))]
    th = min (-0.03) (b + 0.045)
    quad a c e z = (1 - z) * (1 - z) * a + 2 * z * (1 - z) * c + z * z * e
    ne = pick 2 6 10 18 :: Int
    slice i | q == 0 = if i == 0 then Color (metal 0.16 (-0.04)) (oval 0 0 15.5 3) else Blank
            | otherwise = let { a0 = pi * i2d i / i2d ne; a1 = pi * i2d (i + 1) / i2d ne; x0 = negate 0.155 * cos a0; x1 = negate 0.155 * cos a1 }
                          in Color (metal 0.16 ((x0 + x1) / 2)) (Polygon [(f x0, f (-0.03 * sin a0)), (f x1, f (-0.03 * sin a1)), (f x1, f (0.03 * sin a1)), (f x0, f (0.03 * sin a0))])

fineOf :: Float -> Int                        -- 画面での大きさ → 絵の細かさ
fineOf s | s < 34 = 0
         | s < 80 = 1
         | s < 170 = 2
         | otherwise = 3

lampFade :: RGB -> Double -> Lamp -> Float -> Float -> Float -> Picture   -- 濃さ al だけ、地の色 bg へうすめる
lampFade bg al p x y s = Translate x y (Scale (s / 100) (s / 100) (paintLamp (fineOf s) (\c -> mixCol bg c al) p))

data Put = Put { uLamp :: !Lamp, uX, uY, uS :: !Float, uAl :: !Double }   -- 壁の前に置くランプ 1 個（場所、大きさ、濃さ）

put :: Lamp -> Float -> Float -> Float -> Put
put p x y s = Put p x y s 1

-- しっくいの壁と木の棚（fl = 棚の面の高さ）に、ランプを置く。壁と棚に広がるあかりは、枠の外にはみ出さない
wallBox :: Box -> Maybe Float -> [Put] -> Picture
wallBox bx fl ps = Pictures (wallBack bx fl ps : [ lampFade wallC (uAl u) (uLamp u) (uX u) (uY u) (uS u) | u <- ps ])

wallBack :: Box -> Maybe Float -> [Put] -> Picture     -- 壁とあかりだけ
wallBack (x, y, w, h) fl ps
  | w < 8 || h < 8 = Blank
  | otherwise = case fl of
      Just q | q > y + 8 && q < y + h - 2 -> Pictures [ glowImage (x, y, w, q - y) (52, 60, 67) (mixCol (52, 60, 67) (76, 85, 91) (f2d ((q - y) / h))) ps
                                                      , glowImage (x, q, w, y + h - q) (122, 86, 58) (70, 48, 34) ps, Color (colA 64 (255, 220, 170)) (rectTL x q w 1.5) ]
      _ -> glowImage (x, y, w, h) (52, 60, 67) (76, 85, 91) ps

-- 上の色 top から下の色 end へ変わる面に、ランプのあかりを足した絵
glowImage :: Box -> RGB -> RGB -> [Put] -> Picture
glowImage (x, y, w, h) top end ps = imageAt iw ih x y w h (pixelImage iw ih 1 (\i j -> let k = 3 * (j * iw + i) in (w8 (U.unsafeIndex buf k), w8 (U.unsafeIndex buf (k + 1)), w8 (U.unsafeIndex buf (k + 2)))))
  where
    k0 = if w * h > 260000 then 5 else 4 :: Float      -- 1 画素の大きさ（なめらかな面なので、粗くてよい）。縦横の画素数は偶数にそろえる
    iw = 2 * max 1 (ceiling (w / k0 / 2)) :: Int
    ih = 2 * max 1 (ceiling (h / k0 / 2)) :: Int
    (sx, sy) = (w / i2f iw, h / i2f ih)
    buf = U.create $ do                       -- 赤・緑・青の順。あかりは足し算で明るくする
      m <- M.new (3 * iw * ih)
      forM_ [0 .. ih - 1] $ \j -> do
        let (r, g, b) = mixCol top end ((i2d j + 0.5) / i2d ih)
        forM_ [0 .. iw - 1] $ \i -> let k = 3 * (j * iw + i) in M.unsafeWrite m k r >> M.unsafeWrite m (k + 1) g >> M.unsafeWrite m (k + 2) b
      forM_ ps $ \u -> do
        let { p = uLamp u; s = uS u; lum = d2f (lLum p * uAl u); my = uY u + d2f (lHs p / 2 - lHt p) * s }
        glow m (lightCol (lWm p)) (uX u) my (0.78 * s) (0.78 * s) (\r -> let v = (r * 0.78 - 0.05) / 0.73 in lum * (if v < 0 then 0.5 else if v < 0.35 then 0.5 - 0.3 * v / 0.35 else 0.2 * (1 - v) / 0.65)) (uY u)
        glow m (lightCol (lWm p)) (uX u) (uY u + 0.015 * s) (0.6 * s) (0.078 * s) (\r -> 0.55 * lum * min 1 ((1 - r) * 0.6 / 0.58)) 1e9
      pure m
    glow :: M.MVector s Float -> RGB -> Float -> Float -> Float -> Float -> (Float -> Float) -> Float -> ST s ()
    glow m (r, g, b) cx cy rx ry f yMax = forM_ [max 0 (toI ((cy - ry - y) / sy)) .. min (ih - 1) (toI ((min (cy + ry) yMax - y) / sy))] $ \j -> do
      let !v = (y + (i2f j + 0.5) * sy - cy) / ry
          go !i | i > iHi = pure ()
                | otherwise = do
                    let !q = (x + (i2f i + 0.5) * sx - cx) / rx
                        !d = q * q + v * v
                    when (d < 1) $ do
                      let { !a = f (sqrt d); k = 3 * (j * iw + i) }
                      add k (a * r) >> add (k + 1) (a * g) >> add (k + 2) (a * b)
                    go (i + 1)
          add k e = M.unsafeRead m k >>= \o -> M.unsafeWrite m k (o + e)
          iHi = min (iw - 1) (toI ((cx + rx - x) / sx))
      go (max 0 (toI ((cx - rx - x) / sx)))
    toI v = if isNaN v then 0 else max (-1) (min 100000 (floor v)) :: Int

-- 画像 pic（pixelImage で作った iw × ih 画素）を、左上 (x, y)・大きさ w × h に置く
imageAt :: Int -> Int -> Float -> Float -> Float -> Float -> Picture -> Picture
imageAt iw ih x y w h pic = Translate (x + w / 2) (y + h / 2) (Scale (w / i2f iw) (negate h / i2f ih) pic)

w8 :: Float -> Word8
w8 v = fromIntegral (c8 v)

-- ---- デザインの部品表：6 つの項目 × 2〜4 種類 = 648 通り。デザイン d = [形, 高さ, 色, 光, 明るさ, 台] の番号の列
lampOfD :: [Int] -> Lamp
lampOfD d = Lamp wt wb bu 0.35 (pick 1 [0.62, 0.8, 1]) (at' shadeCols (at' d 2 0) walnutC) (pick 3 [1, 0.5, 0]) (pick 4 [0.42, 0.95]) (at' d 5 0)
  where
    (wt, wb, bu) = at' [(0.15, 0.31, 0.12), (0.11, 0.4, 0), (0.26, 0.26, 0)] (at' d 0 0) (0.2, 0.2, 0)
    pick k xs = at' xs (at' d k 0) 0.5

-- ---- 植えた答え：ことばごとの、部品の点数（この教材で決めた模型。人についての事実ではない）。項目ごとの合計は 0
sumParts :: [[Double]] -> [Int] -> Double     -- 部品の点数の合計
sumParts pw d = foldl' (+) 0 (zipWith (\r v -> at' r v 0) pw d)

dummyRow :: [Int] -> [Int] -> Vec             -- 種類 → 0/1 の列（先頭は定数の 1、0 番の種類が基準）
dummyRow ns d = U.fromList (1 : concat [ [ if v == j then 1 else 0 | j <- [1 .. n - 1] ] | (n, v) <- zip ns d ])

partsOf :: [Int] -> Vec -> [[Double]]         -- 最小二乗法の係数 → 項目ごとの点数（項目の中の平均を 0 にそろえる）
partsOf ns b = go 1 ns
  where go p ms = case ms of
          (n : rest) -> centre0 (0 : [ ix b (p + j) | j <- [0 .. n - 2] ]) : go (p + n - 1) rest
          [] -> []

centre0 :: [Double] -> [Double]               -- 平均を 0 にそろえる
centre0 r = map (subtract (meanOf r)) r

-- 部品ごとの横の棒グラフ（項目ごとに 1 枚の板）。show1 = 計算した点数、true1 = 植えた点数の印。下の端も返す
partBars :: Float -> Float -> Float -> Float -> Float -> Float -> Float -> Double -> [(String, [String])] -> Maybe [[Double]] -> [[Double]] -> (Picture, Float)
partBars x y w st gap pad lead lim tab vals truth = (Pictures (concat pics), yEnd)
  where
    zx = x + lead + (w - lead) / 2
    unitW = (w - lead - 12) / 2 / d2f lim
    (yEnd, pics) = foldl' one (y, []) (zip3 [0 :: Int ..] tab truth)
    one (yy, acc) (k, (n, lv), tr) = (yy + hh + gap, acc ++ [[boardBox x yy w hh, Color (col rimC) (Line [(zx, yy + 2), (zx, yy + hh - 2)]), txtR 14 dimC (x + w - 6) (yy + hh - 7) n] ++ concat (zipWith3 (row yy) [0 :: Int ..] lv tr)])
      where
        hh = i2f (length lv) * st + pad
        row y0 j t q = [ txtR 14 inkC (x + lead - 6) (cy + 5) t, maybe Blank bar vals, Color (col clayC) (rectTL (px q - 1.5) (cy - st * 0.4) 3 (st * 0.8)) ]
          where cy = y0 + pad / 2 + (i2f j + 0.5) * st
                bar vs = let v = at' (at' vs k []) j 0 in barH zx (cy - st * 0.28) (px v - zx) (st * 0.56) (if v > 0 then glowC else mistC)
        px v = zx + d2f (clampv v (negate lim) lim) * unitW

barH :: Float -> Float -> Float -> Float -> RGB -> Picture   -- 横の棒（マイナスなら左へのびる）
barH x y w h c = Color (col c) (rectTL (if w < 0 then x + w else x) y (abs w) h)
