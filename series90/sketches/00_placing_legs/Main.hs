-- ============================================
-- 00 足を平面に置く ─ テンソル T = Σ e_i ⊗ e_f(i) ⊗ e_g(i) には足（添字）が 3 本ある：i（全部のラベル）、f(i)、g(i)。
-- この 3 本を平面の点に置く。同じ点に置いた足は 1 つの空間にまとめられ（組になる）、線形写像は「点ごとに 1 つ」しか使えない。
-- 【古典】足を 2 組に分けると行列になり、そのランク（独立な行の数）は「ちがう値の組の数」に等しい。
-- 【主張】2026 年 11 月の OpenAI のプレプリントによれば、置かれたテンソルに値段 H をつけられる（存在が主張されている）。
--          ここで数を出すのは、公理から値が決まってしまう場合だけ。それ以外は「計算できない」と表示する。
-- 操作：ドラッグ 足を動かす（近づけて放すと同じ点に重なる）　1〜4 テンソルを選ぶ　R 置き直す　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2, cyan, violet)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortBy)
import qualified Data.Map.Strict as Map
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

-- テンソルの例：名前、i は 0 … n − 1、f と g は i の関数
data Preset = Preset { psName :: String, psN :: Int, psF :: Int -> Int, psG :: Int -> Int }

presets0 :: [Preset]                          -- ★ テンソルの例
presets0 =
  [ Preset "two independent bits" 4 (`mod` 2) (`div` 2)
  , Preset "the same label at 3 places" 3 id id
  , Preset "2 values and 3 values" 6 (`mod` 2) (`mod` 3)
  , Preset "staircase (a general shape)" 3 (\i -> if i >= 1 then 1 else 0) (\i -> if i >= 2 then 1 else 0) ]

snap0 :: Double
snap0 = 0.22                                  -- ★ これより近くで放すと同じ点に重なる

legNames0 :: [String]
legNames0 = ["i", "f(i)", "g(i)"]

start0 :: [V2]
start0 = [(-1.3, -0.7), (1.2, -0.8), (-0.2, 1.1)]

data World = World
  { wLegs  :: ![V2]                           -- 3 本の足の位置
  , wWhich :: !Int                            -- どの例か
  , wGrab  :: !Int                            -- つかんでいる足（−1 = なし）
  , wTest  :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "90-00 Placing legs" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World start0 0 (-1) []

presetAt :: Int -> Preset
presetAt k = at' presets0 k (headOr (Preset "" 1 id id) presets0)

-- テンソルを「項の列」にする：項 i は足の番号 (i, f(i), g(i))。dims は各足の値の数
termsOf0 :: Preset -> ([([Int], Integer)], [Int])
termsOf0 ps =
  let ix = [ [i, psF ps i, psG ps i] | i <- [0 .. psN ps - 1] ]
  in ([ (t, 1) | t <- ix ], [psN ps, 1 + maximum (0 : map (!! 1) ix), 1 + maximum (0 : map (!! 2) ix)])

-- 足の組 legIdx が見る「ちがう値の組」の数
countDistinct0 :: Preset -> [Int] -> Int
countDistinct0 ps legIdx = Map.size (Map.fromList [ ([ at' t k 0 | k <- legIdx ], ()) | (t, _) <- fst (termsOf0 ps) ])

-- 同じ点にある足をまとめる → [[足の番号, …], …]
groupsOf0 :: [V2] -> [[Int]]
groupsOf0 pts = foldl' add [] (zip [0 ..] pts)
  where add gs (k, p) = case break (\g -> at' pts (headOr 0 g) (0, 0) == p) gs of
          (a, g : b) -> a ++ [g ++ [k]] ++ b
          (a, []) -> a ++ [[k]]

-- 値段 H：公理から決まる場合だけ数を返す（分かるか、H、ランク、理由）
data Price = Price { prKnown :: Bool, prH :: Double, prR :: Int, prWhy :: String }

price0 :: Preset -> [V2] -> Price
price0 ps pts
  | length gs == 1 = Price True 0 0 "all legs at one point -> spread W = 0 -> H = 0"
  | length gs == 2 =
      let r = flatRank terms dims (headOr [] gs)
          d = ptDist (leg (headOr 0 (headOr [] gs))) (leg (headOr 0 (at' gs 1 [])))
      in Price True (d * log (i2d r)) r ("matrix on 2 points (rank " ++ show r ++ ") -> distance x log " ++ show r)
  | nf == psN ps && ng == psN ps =
      Price True (halfPerim pts * log (i2d (psN ps))) 0 ("the same label (" ++ show (psN ps) ++ " values) at 3 points -> W(S) x log " ++ show (psN ps))
  | nf * ng == psN ps && countDistinct0 ps [1, 2] == psN ps =
      Price True (ptDist (leg 0) (leg 1) * log (i2d nf) + ptDist (leg 0) (leg 2) * log (i2d ng)) 0
            ("i is exactly the pair (f, g) -> wire i-f (" ++ show nf ++ " values) times wire i-g (" ++ show ng ++ " values) -> sum of length x log")
  | otherwise = Price False (0 / 0) 0 "the value cannot be computed in general (only its existence is claimed)"
  where
    gs = groupsOf0 pts
    (terms, dims) = termsOf0 ps
    leg k = at' pts k (0, 0)
    nf = countDistinct0 ps [1]
    ng = countDistinct0 ps [2]

stage0 :: Env -> Stage
stage0 env = let w = d2 (envW env) * 0.6
                 h = d2 (envH env) - 140
             in stageSet 30 96 w h (min w h / 4.2)

draw :: Env -> World -> Picture
draw env w = view env
  ( [ draftBg env
    , hudTitle env ("Placing legs on the plane: " ++ psName ps) "Drag move a leg (release close to another to put them on one point)   1-4 choose the tensor   R reset   S save"
    , stageFrame st "" ]
  ++ [ drawWire st (leg (headOr 0 a)) (leg (headOr 0 b)) linec 2 | (i, a) <- zip [0 :: Int ..] gs, b <- drop (i + 1) gs ]
  ++ concatMap groupBox gs
  ++ [ Color (col amber) (ringAt (w2sx st x) (w2sy st y) (2 * f2 snap0 * f2 (stSc st)) 2)
     | wGrab w >= 0, k <- [0 .. 2], k /= wGrab w, let p@(x, y) = leg k, ptDist p (leg (wGrab w)) < snap0 ]
  ++ [ penAt px 100 (envW env - px - 30)
         [ pc ("T = sum e_i (x) e_f(i) (x) e_g(i)   (i = 0 ... " ++ show (psN ps - 1) ++ ")") ink 16
         , pc (joinWith "\n" [ "i = " ++ show i ++ " -> f = " ++ show (psF ps i) ++ ", g = " ++ show (psG ps i) | i <- [0 .. psN ps - 1] ]) dimc 14
         , gap
         , pc ("points: " ++ show (length gs) ++ "   (legs at one point merge into one space)") ink 15
         , pn "[classical] rank of the matrix with one leg cut off (= number of values of that leg)"
         , pc ("  i: " ++ show (flatRank terms dims [0]) ++ "    f(i): " ++ show (flatRank terms dims [1]) ++ "    g(i): " ++ show (flatRank terms dims [2])) ink 15
         , gap
         , pn "[claimed] price H in the framework (natural log)"
         , pc (if prKnown pr then "H = " ++ fmtN (prH pr) 4 else "H = ?") (if prKnown pr then ink else badc) 24
         , pc (prWhy pr) (if prKnown pr then dimc else badc) 14
         , gap
         , pc "One linear map per point. Legs at the same point can be mixed freely, legs at different points cannot. So where you place them changes what you can do." dimc 14 ]
     , drawSelfTest env (wTest w) ] )
  where
    st = stage0 env
    ps = presetAt (wWhich w)
    (terms, dims) = termsOf0 ps
    gs = groupsOf0 (wLegs w)
    leg k = at' (wLegs w) k (0, 0)
    pr = price0 ps (wLegs w)
    px = f2 (stX st + stW st) + 24
    groupBox g =                              -- 点ごとに「写像 1 つ」の箱
      let p = leg (headOr 0 g)
          dim = product [ at' dims k 1 | k <- g ]
          (sx, sy) = w2s st p
          c = if length g > 1 then amber else cyan
      in [ Color (colA 30 c) (rectTL (sx - 34) (sy - 34) 68 68), Color (col c) (frameTL 2 (sx - 34) (sy - 34) 68 68)
         , drawSite st p c "" 18
         , sayC (joinWith " & " [ at' legNames0 k "" | k <- g ]) sx (sy - 42) 16 (col ink)
         , sayC ("one map (" ++ joinWith " x " [ show (at' dims k 1) | k <- g ] ++ (if length g > 1 then " = " ++ show dim else "") ++ " dim)") sx (sy + 56) 14 (col dimc) ]

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (MouseButton LeftButton) Down _ pos -> pure w { wGrab = grabPoint st (wLegs w) (toP5 env pos) 30 }
  EventMotion pos | wGrab w >= 0 -> pure w { wLegs = setAt (wGrab w) (movePoint st (toP5 env pos)) (wLegs w) }
  EventKey (MouseButton LeftButton) Up _ _ -> pure (release w)
  EventKey (Char c) Down _ _
    | c >= '1' && c <= '4' -> pure w { wWhich = fromEnum c - fromEnum '1' }
    | c == 'r' || c == 'R' -> pure w { wLegs = start0 }
    | c == 's' || c == 'S' -> saveSvg "placing_legs" env (draw env w) >> pure w
  _ -> pure w
  where st = stage0 env

-- 放したとき、近くの足があればそこへ重ねる
release :: World -> World
release w
  | g < 0 = w
  | otherwise = case [ p | k <- [0 .. 2], k /= g, let p = at' (wLegs w) k (0, 0), ptDist p (at' (wLegs w) g (0, 0)) < snap0 ] of
      (p : _) -> w { wLegs = setAt g p (wLegs w), wGrab = -1 }
      [] -> w { wGrab = -1 }
  where g = wGrab w

-- ---------- やってみよう ----------
-- 1. 「独立な 2 ビット」で f(i) を i に重ねると、H はどう変わる？ g(i) も重ねると？
-- 2. 「同じラベルを 3 か所に」で 3 点を一直線に並べ、まん中の点を動かす。H が変わらないのはどんなとき？
-- 3. 「階段」は 3 点に分けると H = ? になる。2 点にまとめると計算できるのはなぜ？（行列になるから）
-- 4. ★ presets0 に自分の f と g を足してみよう（例：Preset "mine" 4 (`mod` 2) (`mod` 2)）。キー 1〜4 の範囲も広げよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let sides = [[0], [1], [2], [0, 1], [0, 2], [1, 2]]
      ok = and [ flatRank terms dims side == min (countDistinct0 ps side) (countDistinct0 ps [ k | k <- [0, 1, 2], k `notElem` side ])
               | ps <- presets0, let (terms, dims) = termsOf0 ps, side <- sides ]
      okAll = and [ flatRank terms dims [0] == psN ps | ps <- presets0, let (terms, dims) = termsOf0 ps ]
      one = replicate 3 (0.3, 0.2)
      two = [(0, 0), (0, 0), (3, 4)]
      p0 = price0 (presetAt 0) two
      tri = [(0, 0), (1, 0), (0, 1)]
      big = [ (2.5 * x, 2.5 * y) | (x, y) <- tri ]
  in [ ("足を 2 組に分けた行列のランク = ちがう値の組の数（4 つの例 × 6 通りの分け方、Integer の消去法）", ok)
     , ("全部のラベル i を切り離した行列のランクは n", okAll)
     , ("3 本とも同じ点なら点は 1 つで H = 0", length (groupsOf0 one) == 1 && all (\ps -> prH (price0 ps one) == 0) presets0)
     , ("i と f(i) を重ねて g(i) を距離 5 に置くと H = 5·log 2", length (groupsOf0 two) == 2 && prR p0 == 2 && near (prH p0) (5 * ln2) 1e-12)
     , ("独立な 2 ビットを (0,0), (1,0), (0,1) に置くと H = 2·log 2（ワイヤー 2 本）", near (prH (price0 (presetAt 0) tri)) (2 * ln2) 1e-12)
     , ("同じラベル（3 値）を同じ 3 点に置くと H = (1 + 1/√2)·log 3", near (prH (price0 (presetAt 1) tri)) ((1 + sqrt 0.5) * log 3) 1e-12)
     , ("2 値と 3 値：H = log 2 + log 3 = log 6、階段は 3 点では「計算できない」", near (prH (price0 (presetAt 2) tri)) (log 6) 1e-12 && not (prKnown (price0 (presetAt 3) tri)) && prKnown (price0 (presetAt 3) two))
     , ("全体を 2.5 倍に広げると H も 2.5 倍（3 つの例）", and [ near (prH (price0 (presetAt k) big)) (2.5 * prH (price0 (presetAt k) tri)) 1e-12 | k <- [0, 1, 2] ]) ]

-- ==================================================
-- ここから下は「置かれたテンソルの道具」（中身は読まなくても OK。消さないでね）
-- 世界の座標（y は上向き）は Double、画面の座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 乱数は p5.js 版と同じ mulberry32。種から始める計算は withSeed / randomPts
-- ==================================================
-- ---- 色と小さな道具（製図の紙：うすい青灰の地、木炭色の文字、琥珀色と深い青緑）
type RGB = (Float, Float, Float)

type V2 = (Double, Double)                    -- 平面の点（世界の座標）

bgc, ink, amber, cyan, violet, okc, badc, dimc, panelc, linec, gridc :: RGB
bgc = (231, 237, 242)                         -- 背景（製図の紙）
ink = (40, 46, 54)                            -- 文字（木炭色）
amber = (204, 126, 8)
cyan = (10, 108, 138)
violet = (112, 84, 150)
okc = (30, 130, 90)
badc = (196, 52, 40)
dimc = (100, 110, 122)
panelc = (247, 250, 252)
linec = (190, 202, 213)
gridc = (217, 226, 233)

ln2 :: Double
ln2 = log 2

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- clampv(v, a, b)：はさむ（NaN なら a に戻す）
clampv :: Double -> Double -> Double -> Double
clampv v a b = if isNaN v then a else if v < a then a else if v > b then b else v

clampF' :: Float -> Float -> Float -> Float
clampF' v a b = if isNaN v then a else if v < a then a else if v > b then b else v

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

f2 :: Double -> Float                         -- 描くときの Float（NaN は 0）
f2 v = if isFin v then realToFrac v else 0

d2 :: Float -> Double
d2 = realToFrac

i2f :: Int -> Float
i2f = fromIntegral

i2d :: Int -> Double
i2d = fromIntegral

floorI :: Double -> Int
floorI v = if isNaN v || isInfinite v then 0 else floor (clampv v (-1e15) 1e15)

-- JavaScript の Math.round（.5 は大きいほうへ）
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

sumOf :: [Double] -> Double                   -- 左から順に足す（JavaScript の for と同じ順番）
sumOf = foldl' (+) 0

-- Math.max(...a)（空なら −∞）
maxL, minL :: [Double] -> Double
maxL = foldl' max (-1 / 0)
minL = foldl' min (1 / 0)

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

lastOr :: a -> [a] -> a
lastOr d xs = if null xs then d else last xs

-- リストの i 番目を f で変える
modifyAt :: Int -> (a -> a) -> [a] -> [a]
modifyAt i f xs = [if k == i then f x else x | (k, x) <- zip [0 ..] xs]

setAt :: Int -> a -> [a] -> [a]
setAt i v = modifyAt i (const v)

-- 最後の要素を消す（JavaScript の pop）
dropLast :: [a] -> [a]
dropLast xs = take (length xs - 1) xs

-- 数を書く（p5.js 版の fmtN：toFixed(d)、"-0.00" は "0.00"、負の数は −）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "−" else "") ++ fixedDigits n d
  where n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer

fixedDigits :: Integer -> Int -> String
fixedDigits n d =
  let ds = show n
      padded = replicate (d + 1 - length ds) '0' ++ ds
      (ip, fp) = splitAt (length padded - d) padded
  in if d > 0 then ip ++ "." ++ fp else ip

-- +v.toPrecision(k) の書き方（目盛りの数）
precN :: Int -> Double -> String
precN k v
  | not (isFin v) || v == 0 = "0"
  | otherwise =
      let a = toRational (abs v)
          e0 = floor (logBase 10 (abs v)) :: Int
          top = 10 ^ k :: Integer
          pick e = (floor (a / (10 ^^ (e - k + 1)) + 1 / 2) :: Integer, e)
          (n1, e1) = let (n, e) = pick e0 in if n >= top then pick (e0 + 1) else if n < top `div` 10 then pick (e0 - 1) else (n, e)
          (n2, e2) = if n1 >= top then (n1 `div` 10, e1 + 1) else (n1, e1)
          r = fromRational (fromIntegral n2 * 10 ^^ (e2 - k + 1)) :: Double
          s = show (if v < 0 then negate r else r)
      in if r == fromIntegral (round r :: Integer) && abs r < 1e15 then show ((if v < 0 then negate else id) (round r :: Integer)) else s

-- 文字列を sep でつなぐ（JavaScript の join）
joinWith :: String -> [String] -> String
joinWith sep xs = case xs of
  [] -> ""
  (x : rest) -> x ++ concatMap (sep ++) rest

-- リストの要素を全部、今すぐ計算する
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs

-- ---- 種つきの乱数（mulberry32。同じ種なら毎回同じ列 → 同じ図をくり返せる）
newtype Rng = Rng Word32

rndOut :: Word32 -> Double
rndOut a =
  let t1 = (a `xor` (a `shiftR` 15)) * (a .|. 1)
      t2 = t1 `xor` (t1 + (t1 `xor` (t1 `shiftR` 7)) * (t1 .|. 61))
  in fromIntegral (t2 `xor` (t2 `shiftR` 14)) / 4294967296

-- 乱数を順に引く計算（p5.js 版で rnd() を呼ぶ順をそのまま書ける）。状態 = いまの乱数の列
newtype R a = R { runR :: Rng -> (a, Rng) }

instance Functor R where
  fmap f (R g) = R (\s -> case g s of (a, !s') -> (f a, s'))
instance Applicative R where
  pure a = R (\s -> (a, s))
  R f <*> R g = R (\s -> case f s of (h, !s1) -> case g s1 of (a, !s2) -> (h a, s2))
instance Monad R where
  R g >>= k = R (\s -> case g s of (a, !s1) -> runR (k a) s1)

rngOf :: Int -> Rng
rngOf s = let w = fromIntegral s :: Word32 in Rng (if w == 0 then 1 else w)

-- 種 s から始めて結果だけ（p5.js 版の rngPush(s) … rngPop()）
withSeed :: Int -> R a -> a
withSeed s m = fst (runR m (rngOf s))

-- 乱数の列 g で計算して、(結果, 進んだ列)
runWith :: Rng -> R a -> (a, Rng)
runWith g m = runR m g

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\(Rng s) -> let a = s + 0x6d2b79f5 in (rndOut a, Rng a))

rndRange :: Double -> Double -> R Double      -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd

rndInt :: Int -> R Int                        -- 0〜n−1 の整数
rndInt n = fmap (\u -> min (n - 1) (floorI (u * i2d n))) rnd

-- 標準正規分布（ボックス–ミュラー法、u = 1 − rnd() なので log(0) にならない）
randn :: R Double
randn = do
  u0 <- rnd
  v <- rnd
  let u = 1 - u0
  pure (sqrt (-2 * log u) * cos (2 * pi * v))

-- n 回くり返して結果を順に集める
replicateR :: Int -> R a -> R [a]
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

-- 乱数を使う左たたみ込み（JavaScript の for で状態を書きかえていく計算）
foldlR :: (b -> a -> R b) -> b -> [a] -> R b
foldlR f = go
  where go !acc [] = pure acc
        go !acc (x : xs) = f acc x >>= \a -> go a xs

-- 種から n 個の点（半径 r の正方形の中）
randomPts :: Int -> Int -> Double -> [V2]
randomPts n seed r = withSeed seed (replicateR n (do { x <- rndRange (-r) r; y <- rndRange (-r) r; pure (x, y) }))

-- ---- 平面の幾何の道具：凸包、周の半分 W(S)、支持関数、コピーの値段
crossZ :: V2 -> V2 -> V2 -> Double             -- 正なら o→a→b は左回り
crossZ (ox, oy) (ax, ay) (bx, by) = (ax - ox) * (by - oy) - (ay - oy) * (bx - ox)

ptDist :: V2 -> V2 -> Double
ptDist (ax, ay) (bx, by) = hypot2 (ax - bx) (ay - by)

-- Math.hypot(a, b) と同じ計算（大きいほうで割ってから足す。JavaScript と同じ答えになる）
hypot2 :: Double -> Double -> Double
hypot2 a b
  | isInfinite a || isInfinite b = 1 / 0
  | isNaN a || isNaN b = 0 / 0
  | m == 0 = 0
  | otherwise = sqrt s * m
  where
    x = abs a
    y = abs b
    m = max x y
    n1 = x / m
    n2 = y / m
    s1 = n1 * n1
    su = n2 * n2 - ((s1 - 0) - n1 * n1)
    s = s1 + su

-- 凸包（単調連鎖法）。左回りの頂点の列。1 点なら 1 個、一直線なら両端の 2 個
hullOf :: [V2] -> [V2]
hullOf pts =
  let p = dedup (sortBy compare pts)
      dedup (a : b : r) = if a == b then dedup (a : r) else a : dedup (b : r)
      dedup r = r
      chain = foldl' (\st q -> push st q) []
      push st q = case st of
        (b : a : r) | crossZ a b q <= 0 -> push (a : r) q
        _ -> q : st
      lo = reverse (chain p)
      up = reverse (chain (reverse p))
  in if length p < 3 then p else dropLast lo ++ dropLast up

-- W(S) = 凸包の周の半分。線分ならその長さ（周 = 往復）、1 点なら 0
halfPerim :: [V2] -> Double
halfPerim pts = case hullOf pts of
  [] -> 0
  [_] -> 0
  [a, b] -> ptDist a b
  h@(h0 : _) -> sumOf (zipWith ptDist h (drop 1 h ++ [h0])) / 2

-- 支持関数 h_S(θ) = 方向 θ にいちばん進んだ点の「進み具合」（内積の最大）
supportFn :: [V2] -> Double -> Double
supportFn pts th = let c = cos th
                       s = sin th
                   in foldl' (\m (x, y) -> let v = x * c + y * s in if v > m then v else m) (-1 / 0) pts

-- W(S) = (1/2)·∫ h_S(θ) dθ（0〜2π）を n 個の方向の和で
widthByIntegral :: [V2] -> Int -> Double
widthByIntegral pts n = sumOf [ supportFn pts (2 * pi * (i2d k + 0.5) / i2d n) | k <- [0 .. n - 1] ] * pi / i2d n

copyCostW :: [V2] -> V2 -> Double             -- W(S ∪ {x}) − W(S)
copyCostW pts q = halfPerim (pts ++ [q]) - halfPerim pts

-- 同じものを (1/2)·∫ (x·P − h_S(P))₊ dθ で（はみ出した分だけを足す）
copyByIntegral :: [V2] -> V2 -> Int -> Double
copyByIntegral pts (qx, qy) n =
  sumOf [ e | k <- [0 .. n - 1], let th = 2 * pi * (i2d k + 0.5) / i2d n
                                     e = qx * cos th + qy * sin th - supportFn pts th, e > 0 ] * pi / i2d n

-- やわらかい最大：w·log Σ exp(h_j / w)。w = 0 ならふつうの最大
softMaxW :: [Double] -> Double -> Double
softMaxW hs w =
  let m = maxL hs
  in if not (w > 0) then m else m + w * log (sumOf [ exp ((h - m) / w) | h <- hs ])

-- W(S) = √(2π)·E[max ⟨g, x⟩] を乱数 n 個で。戻り値：(平均, 標準誤差)
gaussWidthMC :: [V2] -> Int -> Int -> (Double, Double)
gaussWidthMC pts n seed =
  let k = sqrt (2 * pi)
      (s, s2) = withSeed seed (foldlR (\(!a, !b) _ -> do
                  gx <- randn
                  gy <- randn
                  let m = k * foldl' (\mm (x, y) -> let v = gx * x + gy * y in if v > mm then v else mm) (-1 / 0) pts
                  pure (a + m, b + m * m)) (0, 0) [1 .. n])
      mean = s / i2d n
  in (mean, sqrt (max 0 (s2 / i2d n - mean * mean) / i2d n))

-- ---- 舞台：世界の座標（y は上向き）と画面の座標の変換、点をつかむ道具
data Stage = Stage { stX, stY, stW, stH, stSc, stCx, stCy :: !Double }

stageSet :: Double -> Double -> Double -> Double -> Double -> Stage
stageSet x y w h sc = Stage x y w h sc 0 0

w2sx, w2sy :: Stage -> Double -> Float
w2sx st x = f2 (stX st + stW st / 2 + (x - stCx st) * stSc st)
w2sy st y = f2 (stY st + stH st / 2 - (y - stCy st) * stSc st)

w2s :: Stage -> V2 -> (Float, Float)
w2s st (x, y) = (w2sx st x, w2sy st y)

s2wx, s2wy :: Stage -> Double -> Double
s2wx st px = (px - stX st - stW st / 2) / stSc st + stCx st
s2wy st py = negate (py - stY st - stH st / 2) / stSc st + stCy st

inStage :: Stage -> (Float, Float) -> Bool
inStage st (mx, my) = let px = d2 mx
                          py = d2 my
                      in px >= stX st && px <= stX st + stW st && py >= stY st && py <= stY st + stH st

-- 枠と、長さ 1 のものさし
stageFrame :: Stage -> String -> Picture
stageFrame st unitNote =
  let x0 = f2 (stX st) + 16
      y0 = f2 (stY st + stH st) - 16
      sc = f2 (stSc st)
  in Pictures [ panelBox (f2 (stX st)) (f2 (stY st)) (f2 (stW st)) (f2 (stH st))
              , Color (col dimc) (Pictures [lineW 2 (x0, y0) (x0 + sc, y0), lineW 2 (x0, y0 - 5) (x0, y0 + 5), lineW 2 (x0 + sc, y0 - 5) (x0 + sc, y0 + 5)])
              , note (if null unitNote then "length 1" else unitNote) (x0 + sc + 8) (y0 + 4) dimc 14 ]

-- マウスにいちばん近い点の番号（r ピクセル以内。なければ −1）
grabPoint :: Stage -> [V2] -> (Float, Float) -> Float -> Int
grabPoint st pts (mx, my) r =
  fst (foldl' (\(bi, bd) (i, p) -> let (sx, sy) = w2s st p
                                       d = (sx - mx) * (sx - mx) + (sy - my) * (sy - my)
                                   in if d < bd then (i, d) else (bi, bd)) (-1, r * r) (zip [0 ..] pts))

-- マウスの位置の世界の座標（舞台の外には出さない）
movePoint :: Stage -> (Float, Float) -> V2
movePoint st (mx, my) = (s2wx st (clampv (d2 mx) (stX st + 12) (stX st + stW st - 12)), s2wy st (clampv (d2 my) (stY st + 12) (stY st + stH st - 12)))

-- 点（足を置く場所）
drawSite :: Stage -> V2 -> RGB -> String -> Float -> Picture
drawSite st p c lbl r =
  let (x, y) = w2s st p
  in Pictures [ Color (col c) (circleAt x y r), Color (col ink) (ringAt x y r 1.5)
              , if null lbl then Blank else say lbl (x + 11) (y - 9) 14 (col ink) ]

-- 凸包をうすく塗り、ふちを破線で
drawHullShape :: Stage -> [V2] -> RGB -> Float -> Picture
drawHullShape st pts c a =
  let h = hullOf pts
      sp = map (w2s st) h
      edges = if length h == 2 then take 1 (zip sp (drop 1 sp)) else zip sp (drop 1 sp ++ take 1 sp)
  in if length h < 2 then Blank else
       Pictures [ if length h >= 3 then Color (colA a c) (Polygon sp) else Blank
                , Color (col c) (Pictures [ dashLine 2 x1 y1 x2 y2 7 5 | ((x1, y1), (x2, y2)) <- edges ]) ]

drawWire :: Stage -> V2 -> V2 -> RGB -> Float -> Picture
drawWire st a b c wt = Color (col c) (lineW wt (w2s st a) (w2s st b))

-- 舞台の外に出る線分を切る（舞台の中の部分だけ。なければ Nothing）
clipSeg :: Stage -> (Float, Float) -> (Float, Float) -> Maybe ((Float, Float), (Float, Float))
clipSeg st (x1, y1) (x2, y2) =
  let xa = f2 (stX st); xb = f2 (stX st + stW st); ya = f2 (stY st); yb = f2 (stY st + stH st)
      dx = x2 - x1; dy = y2 - y1
      edges = [(negate dx, x1 - xa), (dx, xb - x1), (negate dy, y1 - ya), (dy, yb - y1)]
      go (t0, t1) (p, q)
        | p == 0 = if q < 0 then (1, 0) else (t0, t1)
        | p < 0 = (max t0 (q / p), t1)
        | otherwise = (t0, min t1 (q / p))
      (u0, u1) = foldl' go (0, 1) edges
  in if u0 > u1 then Nothing else Just ((x1 + u0 * dx, y1 + u0 * dy), (x1 + u1 * dx, y1 + u1 * dy))

-- 舞台の中だけに描く線分
lineIn :: Stage -> Float -> (Float, Float) -> (Float, Float) -> Picture
lineIn st wt a b = maybe Blank (\(p, q) -> lineW wt p q) (clipSeg st a b)

dashIn :: Stage -> Float -> (Float, Float) -> (Float, Float) -> Float -> Float -> Picture
dashIn st wt a b on off = maybe Blank (\((x1, y1), (x2, y2)) -> dashLine wt x1 y1 x2 y2 on off) (clipSeg st a b)

-- 多角形を舞台の長方形で切る（サザーランド–ホジマン法）
clipPoly :: Stage -> [(Float, Float)] -> [(Float, Float)]
clipPoly st pts0 =
  let xa = f2 (stX st); xb = f2 (stX st + stW st); ya = f2 (stY st); yb = f2 (stY st + stH st)
      side inside cut ps = case ps of
        [] -> []
        _ -> concat [ let ai = inside a; bi = inside b in
                      if bi then (if ai then [b] else [cut a b, b]) else (if ai then [cut a b] else [])
                    | (a, b) <- zip (lastOr (0, 0) ps : ps) ps ]
      cutX x (ax, ay) (bx, by) = (x, ay + (by - ay) * (x - ax) / (bx - ax))
      cutY y (ax, ay) (bx, by) = (ax + (bx - ax) * (y - ay) / (by - ay), y)
  in side (\(_, y) -> y <= yb) (cutY yb) (side (\(_, y) -> y >= ya) (cutY ya) (side (\(x, _) -> x <= xb) (cutX xb) (side (\(x, _) -> x >= xa) (cutX xa) pts0)))

-- ---- 整数の行列のランク（Integer で分数を使わない消去法。誤差なし）
-- ランク = 「独立な行の数」。0 でない行を 1 つ選び、ほかの行からその何倍かを引いて 0 を作る、をくり返して数える
rankBig :: [[Integer]] -> Int
rankBig rows0 = go 0 rows0 0
  where
    nc = length (headOr [] rows0)
    go c rows rk
      | c >= nc || null rows = rk
      | otherwise = case break (\r -> at' r c 0 /= 0) rows of
          (_, []) -> go (c + 1) rows rk
          (before, piv : after) ->
            let b = at' piv c 0
                elim r = let a = at' r c 0 in if a /= 0 then zipWith (\x y -> x * b - y * a) r piv else r
            in go (c + 1) (map elim (before ++ after)) (rk + 1)

-- テンソル（項の列 [(各足の番号, 係数)]）を、足の組 side とそれ以外に分けて行列にしたランク
flatRank :: [([Int], Integer)] -> [Int] -> [Int] -> Int
flatRank terms dims side =
  let rest = [ i | i <- [0 .. length dims - 1], i `notElem` side ]
      nr = product [ at' dims i 1 | i <- side ]
      ncol = product [ at' dims i 1 | i <- rest ]
      idx ix ks = foldl' (\r i -> r * at' dims i 1 + at' ix i 0) 0 ks
      m = Map.fromListWith (+) [ ((idx ix side, idx ix rest), c) | (ix, c) <- terms ]
  in rankBig [ [ Map.findWithDefault 0 (r, c) m | c <- [0 .. ncol - 1] ] | r <- [0 .. nr - 1] ]

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- 製図の紙：40 ピクセルごとのうすい方眼
draftBg :: Env -> Picture
draftBg env = Pictures
  [ Color (col bgc) (rectTL 0 0 (envW env) (envH env))
  , Color (col gridc) (Pictures ([ Line [(x, 0), (x, envH env)] | x <- [0, 40 .. envW env] ] ++ [ Line [(0, y), (envW env, y)] | y <- [0, 40 .. envH env] ])) ]

-- 左上の見出しと操作の説明（説明は幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (say t 30 38 22 (col ink) : [ say ln 30 (64 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])

-- 札の色：[claimed] 琥珀、[reading] 紫、[classical] 青緑
tierCol :: String -> RGB
tierCol s
  | has "[claimed]" = amber
  | has "[reading]" = violet
  | has "[classical]" = cyan
  | otherwise = ink
  where has t = any (\k -> take (length t) (drop k s) == t) [0 .. length s - 1]

-- 右の欄に上から順に書くペン：Pen 文 色（Nothing なら札の色）大きさ、または Gap すき間
data PenItem = Pen String (Maybe RGB) Float | Gap Float

pn :: String -> PenItem                       -- 札の色、大きさ 14
pn s = Pen s Nothing 14

pc :: String -> RGB -> Float -> PenItem
pc s c sz = Pen s (Just c) sz

gap :: PenItem
gap = Gap 8

-- items を (x, y) から幅 w で並べる。戻り値は (絵, 書き終わった y)
penBlock :: Float -> Float -> Float -> [PenItem] -> (Picture, Float)
penBlock x y0 w items = go y0 items []
  where
    go y [] acc = (Pictures (reverse acc), y)
    go y (Gap h : rest) acc = go (y + h) rest acc
    go y (Pen s mc sz0 : rest) acc =
      let sz = max 14 sz0
          c = maybe (tierCol s) id mc
          ls = wrapText w sz s
          lh = sz * 1.45
          pic = Pictures [ say ln x (y + lh * i2f i + sz * 0.95) sz (col c) | (i, ln) <- zip [0 :: Int ..] ls ]
      in go (y + i2f (max 1 (length ls)) * lh + 7) rest (pic : acc)

penAt :: Float -> Float -> Float -> [PenItem] -> Picture
penAt x y w items = fst (penBlock x y w items)

-- 矢印（太さ wt、先の大きさ hs。長さ 0.5 以下なら描かない）
arrowLine :: Float -> Float -> Float -> Float -> Float -> Float -> Picture
arrowLine wt x1 y1 x2 y2 hs =
  let l = hyp (x2 - x1) (y2 - y1)
      ux = (x2 - x1) / l
      uy = (y2 - y1) / l
  in if not (l > 0.5) then Blank else
       Pictures [ lineW wt (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
                , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ]

-- 点線（太さ wt、線 on、すき間 off ピクセル）
dashLine :: Float -> Float -> Float -> Float -> Float -> Float -> Float -> Picture
dashLine wt x1 y1 x2 y2 on off =
  let l = hyp (x2 - x1) (y2 - y1)
      per = on + off
      p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)
  in if not (l > 0) || not (per > 0) || l > 1e5 then Blank else
       Pictures [ lineW wt (p s) (p (min l (s + on))) | s <- takeWhile (< l) (iterate (+ per) 0) ]

-- 点線の折れ線
dashPath :: Float -> Float -> Float -> [(Float, Float)] -> Picture
dashPath wt on off pts = Pictures [ dashLine wt x1 y1 x2 y2 on off | ((x1, y1), (x2, y2)) <- zip pts (drop 1 pts) ]

-- 画面の文字は ASCII だけ（∞ や − などは近い ASCII に直す）
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '∞' -> "inf"; '−' -> "-"; '×' -> "x"; '≈' -> "~"; '≤' -> "<="; '≥' -> ">="; '→' -> "->"; '←' -> "<-"
          '·' -> "*"; '…' -> "..."; '✓' -> "OK"; '✗' -> "x"; 'π' -> "pi"; 'θ' -> "theta"; '⊗' -> "(x)"; '⊕' -> "(+)"
          'ω' -> "omega"; 'τ' -> "tau"; 'Δ' -> "d"; '°' -> " deg"; '²' -> "^2"; '³' -> "^3"; 'μ' -> "mu"; '±' -> "+-"
          'σ' -> "s"; 'ε' -> "eps"; 'λ' -> "lambda"; 'ℓ' -> "l"; '∪' -> " u "; '⟨' -> "<"; '⟩' -> ">"
          'Σ' -> "sum "; '√' -> "sqrt"; '≠' -> "!="; '↑' -> "^"; '↓' -> "v"; '∫' -> "int "; '₊' -> "+"
          _ -> [c]

-- 左下が (x, y) の文字（y は文字の下の線 = BASELINE）
say :: String -> Float -> Float -> Float -> Color -> Picture
say s x y size c = Translate x y (Scale 1 (-1) (label 0 0 size c (asciiText s)))

-- 中央揃え・右揃えの文字（y は文字の下の線）
sayC, sayR :: String -> Float -> Float -> Float -> Color -> Picture
sayC s x y size c = say s (x - textW s size / 2) y size c
sayR s x y size c = say s (x - textW s size) y size c

-- 上下も中央に（textAlign(CENTER, CENTER)）
sayM :: String -> Float -> Float -> Float -> Color -> Picture
sayM s x y size c = sayC s x (y + size * 0.4) size c

-- 左揃え・右揃えで上下は中央
sayLM, sayRM :: String -> Float -> Float -> Float -> Color -> Picture
sayLM s x y size c = say s x (y + size * 0.4) size c
sayRM s x y size c = sayR s x (y + size * 0.4) size c

-- 上が y の文字（textAlign(…, TOP)）。center = True なら中央揃え
sayT :: String -> Float -> Float -> Float -> Color -> Bool -> Picture
sayT s x y size c center = (if center then sayC else say) s x (y + size * 0.85) size c

-- p5.js 版の note(s, x, y, 色, 大きさ)：左揃え・BASELINE（大きさは 14 より小さくしない）
note :: String -> Float -> Float -> RGB -> Float -> Picture
note s x y c sz = say s x y (max 14 sz) (col c)

textW :: String -> Float -> Float             -- 文字の幅（だいたい）
textW s size = fromIntegral (length (asciiText s)) * size * 0.72

-- 幅 w に収まるように単語の切れ目で折り返す
wrapText :: Float -> Float -> String -> [String]
wrapText w size s = concatMap wrapLine (lines s)
  where
    wrapLine ln = go "" (toks (dropWhile (== ' ') ln))
    toks str = case break (== ' ') str of
      ("", _) -> []
      (wd, rest) -> let (sp, rest') = span (== ' ') rest in (wd, sp) : toks rest'
    go cur [] = [cur | not (null cur)]
    go cur ((wd, sp) : ts) =
      let cand = cur ++ wd
      in if null cur || textW cand size <= w then go' cand sp ts else trimR cur : go' wd sp ts
    go' cur sp ts = if null ts then [cur] else go (cur ++ sp) ts
    trimR = reverse . dropWhile (== ' ') . reverse

-- 中心 (x, y)、直径 d の円（p5.js の circle）
circleAt :: Float -> Float -> Float -> Picture
circleAt x y d = Translate x y (disc (max 0 d / 2))

-- 直径 d、太さ wt の輪
ringAt :: Float -> Float -> Float -> Float -> Picture
ringAt x y d wt = Translate x y (ring (max 0 d / 2) wt)

-- 左上が (x, y) の塗りつぶした長方形
rectTL :: Float -> Float -> Float -> Float -> Picture
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

-- 左上が (x, y) の長方形の枠（太さ wt）
frameTL :: Float -> Float -> Float -> Float -> Float -> Picture
frameTL wt x y w h = if wt <= 1 then Line [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]
                     else thickPath wt [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y - wt / 2)]

hyp :: Float -> Float -> Float
hyp a b = sqrt (a * a + b * b)

-- 太さ wt の線分（1 以下は細い線）
lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

-- パネル（枠つきの長方形）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Pictures [Color (col panelc) (rectTL x y w h), Color (col linec) (frameTL 1 x y w h)]

-- ---- 自己テストの道具
near :: Double -> Double -> Double -> Bool
near a b tol = isFin a && abs (a - b) <= tol

-- 結果を端末に出す（起動したときに 1 回）
printSelfTest :: [(String, Bool)] -> IO ()
printSelfTest rs = do
  hSetEncoding stdout utf8
  quiet <- lookupEnv "ART_TEST"
  let shown = if quiet == Nothing then rs else filter (not . snd) rs
  mapM_ (\(nm, ok) -> putStrLn ((if ok then "OK    " else "FAIL  ") ++ nm)) shown
  putStrLn (selfTestLine rs)

selfTestLine :: [(String, Bool)] -> String
selfTestLine rs = "Self-test " ++ (if all snd rs then "OK " else "FAIL ") ++ show (length (filter snd rs)) ++ " / " ++ show (length rs)

-- 右下に小さく（p5.js 版の drawSelfTest）
drawSelfTest :: Env -> [(String, Bool)] -> Picture
drawSelfTest env rs = say (selfTestLine rs) (envW env - 200) (envH env - 14) 14 (if all snd rs then col okc else col badc)
