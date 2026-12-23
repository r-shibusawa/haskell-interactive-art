-- ============================================
-- 15 神経データと守るべきこと ─ 名前を消した表でも、いくつかの特徴の組み合わせで「1 人」に決まってしまうことがある。
-- 合成した人々の特徴表（年代・地域・起きる時刻・歩く速さ・脳波の山の周波数など）で、特徴を 1 つずつ足していくと、
-- 「同じ組み合わせの人がほかにいない人」の割合がどう増えるかを数える。目もりを粗くすると減るが、データの細かさも失われる。
-- 右下は、同意・安全・公平さについての短い問い。正解を決めない問いは「考えてみよう」と表示する。安全と人の話は series80 へ
-- ↑↓ 使う特徴の数　← → 人数　G 目もりを粗く　クリック 表の人を選ぶ　1 2 3 問いに答える　Q 次の問い　N 別の人々　R 最初から　S 画面を保存（SVG）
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
import qualified Data.Map.Strict as Map

data Column = Column { cName :: !String, cSize :: !Int, cBias :: !Double, cShow :: Int -> String }

columns :: [Column]                           -- ★ 特徴：名前、目もりの数、かたより（大きいほど偏る）、目もりの名前の付け方
columns =
  [ Column "age" 8 0.15 (\v -> show (10 + 10 * v) ++ "s"), Column "hand" 2 2.2 (\v -> if v == 1 then "left" else "right"), Column "region" 12 0.2 (\v -> "region " ++ take 1 (drop v "ABCDEFGHIJKL"))
  , Column "wake-up" 8 0.1 (\v -> show (5 + v `div` 2) ++ (if odd v then ":30" else ":00")), Column "walking" 6 0.1 (\v -> "speed " ++ show (v + 1)), Column "alpha" 8 0.1 (\v -> fmtN (8.5 + 0.5 * i2d v) 1 ++ " Hz")
  , Column "reaction" 8 0.15 (\v -> show (200 + 30 * v) ++ " ms"), Column "sleep" 6 0.1 (\v -> showNum (5 + i2d v * 0.5) ++ " h") ]

nCol :: Int
nCol = length columns

pops :: [Int]
pops = [100, 300, 1000, 3000, 10000]          -- ★ 人数

data Question = Question { qText :: !String, qChoice :: ![String], qRight :: !(Maybe Int), qNote :: ![String] }   -- 正解の番号（Nothing = 考えてみよう）と、ひとこと

questions :: [Question]
questions =
  [ Question "One more column (feature): the share of unique people ..." ["can go down", "cannot go down", "always becomes 100 %"] (Just 1)
      ["Who is unique stays unique with one more column,", "so the share never goes down (it grows or stays)"]
  , Question "Without names and addresses, nobody can be identified?" ["always true", "not always true", "true if there are 100 people"] (Just 1)
      ["As the graph shows, a combination can point to one person.", "The fewer people, the easier"]
  , Question "Brain waves were given for research. Use them later for ads?" ["ask again for consent", "use them without names", "the first consent is enough"] Nothing
      ["What was the consent for? Can the person say no,", "without any disadvantage?"]
  , Question "A BCI is wrong 5 % of the time. Where may it be used?" ["typing letters", "driving a wheelchair", "both, if it can be stopped"] Nothing
      ["The weight of an error depends on the scene.", "Can it be undone? Who can stop it?"]
  , Question "Poor accuracy for bodies and ages missing in the training data?" ["collect their data too", "do not let them use it", "a high average is enough"] Nothing
      ["An average hides differences.", "Who takes part, and who decides?"]
  , Question "If devices that read \"thoughts\" spread, what to protect most?" ["the freedom not to show", "deleting my own data", "knowing who used it"] Nothing
      ["No need to choose only one. Compare your answer", "and your reasons with a neighbor"] ]

-- ---- 合成した人々：特徴ごとに、目もりの番号を独立に引く（番号が大きいほど少し出にくい）
type Table = V.Vector (U.Vector Int)

weightsOf :: Column -> [Double]
weightsOf c = [ exp (negate (cBias c) * i2d v) | v <- [0 .. cSize c - 1] ]

table :: Int -> Int -> Table
table seed n = V.fromList (withSeed seed (timesR n (fmap U.fromList (mapM pick cums))))
  where
    cums = [ U.postscanl' (\a q -> a + q / sum' ws) 0 (U.fromList ws) | c <- columns, let ws = weightsOf c ]
    pick c = fmap (\u -> let !v = U.length (U.takeWhile (u >) (U.take (U.length c - 1) c)) in v) rnd

cell :: Bool -> Int -> Int                    -- 粗い目もり：2 つずつまとめる（利き手は区別しなくなる）
cell coarse v = if coarse then v `div` 2 else v

keyOfRow :: Int -> Bool -> U.Vector Int -> Int    -- はじめの k 列の組み合わせを 1 つの数に（目もりは 16 種類より少ない）
keyOfRow k coarse = U.foldl' (\h v -> h * 16 + cell coarse v) 1 . U.take k

groups :: Table -> Int -> Bool -> Map.Map Int Int   -- 組み合わせ → 人数
groups t k coarse = V.foldl' (\m r -> Map.insertWith (+) (keyOfRow k coarse r) 1 m) Map.empty t

uniqueIn :: Map.Map Int Int -> Int -> Double  -- 同じ組み合わせがほかにいない人の割合
uniqueIn gr n = i2d (Map.foldl' (\c v -> if v == 1 then c + 1 else c) 0 gr) / i2d (max 1 n)

uniqueFrac :: Table -> Int -> Bool -> Double
uniqueFrac t k coarse = uniqueIn (groups t k coarse) (V.length t)

expected :: Int -> Int -> Double              -- 期待値：Σ p·(1 − p)^(n−1)
expected n k = sum' [ p * (1 - p) ** i2d (n - 1) | p <- foldl' (\ps c -> let ws = weightsOf c; s = sum' ws in [ p * q / s | p <- ps, q <- ws ]) [1] (take k columns) ]

data World = World { wK, wPi, wSeed, wSel, wQi, wShown :: !Int, wCoarse :: !Bool, wAns :: !(Maybe Int), wTab :: !Table, wFrac :: ![(Double, Double)], wGr :: !(Map.Map Int Int), wUniq :: ![Bool] }   -- wFrac は特徴の数ごとの割合（細かい, 粗い）、wShown はその計算の済んだ数

popOf :: World -> Int
popOf w = at' pops (wPi w) 1000

rebuild, regroup :: World -> World
rebuild w = regroup w { wTab = t, wShown = 1, wFrac = (0, 0) : [ (uniqueFrac t k False, uniqueFrac t k True) | k <- [1 .. nCol] ] }
  where t = table (wSeed w) (popOf w)
regroup w = w { wGr = gr, wUniq = forceList [ Map.lookup (keyOfRow (wK w) (wCoarse w) r) gr == Just 1 | r <- V.toList (V.take 1000 (wTab w)) ] }
  where gr = groups (wTab w) (wK w) (wCoarse w)

world0 :: World
world0 = rebuild World { wK = 4, wPi = 2, wSeed = 1045, wSel = 0, wQi = 0, wShown = 1, wCoarse = False, wAns = Nothing, wTab = V.empty, wFrac = [], wGr = Map.empty, wUniq = [] }

main :: IO ()
main = runSketch (sketch "103-15 Privacy and ethics" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure world0
  , skStep  = \_ _ w -> pure (case drop (wShown w) (wFrac w) of                 -- グラフの点は 1 フレームに 1 つずつ計算する
      ((a, b) : _) -> a `seq` b `seq` w { wShown = wShown w + 1 }
      [] -> w)
  , skDraw  = draw
  , skEvent = event }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Neural data and what to protect: without names, a combination can still be one person"
      ("up/down: features used (" ++ show k ++ ")   left/right: people (" ++ show n ++ ")   G: scale (" ++ (if wCoarse w then "coarse" else "fine") ++ ")   click: a person   1 2 3: answer   Q: next question   N: other people   R: reset   S: save")
  -- 左上：表
  , note ("table without names (the first 11 of " ++ show n ++ " synthetic people)") x0 114 inkC
  , Pictures [ note (cName c) (x0 + 40 + i2f j * cw) 142 (if j < k then mintC else lineC) | (j, c) <- zip [0 ..] columns ]
  , Pictures [ Pictures [ Color (col (if i == wSel w then (46, 62, 88) else panelC)) (rectTL (x0 - 6) y (102 + i2f nCol * cw) 22), note ("#" ++ show (i + 1)) x0 (y + 16) dimC
                        , Pictures [ note (if wCoarse w then "group " ++ show (cell True v + 1) else cShow c v) (x0 + 40 + i2f j * cw) (y + 16) (if j < k then inkC else (70, 84, 104)) | (j, c, v) <- zip3 [0 ..] columns (U.toList r) ]
                        , note (if m == 1 then "only 1" else show m) (x0 + 44 + i2f nCol * cw) (y + 16) (if m == 1 then badC else okC) ]
             | (i, r) <- zip [0 ..] (V.toList (V.take 11 (wTab w))), let y = 152 + i2f i * 24, let m = same r ]
  , notes x0 440 19 (if sm == 1 then badC else okC) (("#" ++ show (wSel w + 1) ++ ": people with the same " ++ show k ++ " green columns: " ++ show sm ++ " of " ++ show n) : [ "Whoever knows this combination knows who it is" | sm == 1 ])
  -- 右上：群れの絵（人の点。1 人に決まる人は赤）
  , note ("people (1 dot = 1 person" ++ (if n > shown then ", first 1000)" else ")")) px 114 inkC
  , Pictures [ Color (col (if u then badC else (70, 120, 120))) (circleAt (px + (i2f (i `mod` nc) + 0.5) * sz) (128 + (i2f (i `div` nc) + 0.5) * sz) (sz * 0.72)) | (i, u) <- zip [0 ..] (wUniq w) ]
  , noteS 15 ("red: unique people   " ++ fmtN (100 * uniqueIn (wGr w) n) 1 ++ " %") px 442 badC
  -- 左下：グラフ
  , plotAxes g "number of features used" "share of unique people" [0, 2, 4, 6, 8] [0, 0.5, 1]
  , Pictures [ Pictures [curveXY g c 2.5 ps, Pictures [ dotAt g c 7 x y | (x, y) <- ps ]] | (c, f) <- [(badC, fst), (skyC, snd)], let ps = zip [0 ..] (map f (take (wShown w) (wFrac w))) ]
  , vLine g (col inkC) 1 (i2d k), legend 90 726 [(badC, "fine scale"), (skyC, "coarse scale (2 steps joined)")]
  -- 右下：問い
  , panelBox qx 470 (envW env - qx - 50) 272
  , note ("question " ++ show (wQi w + 1) ++ " / " ++ show (length questions) ++ (if open then "   think about it (no fixed answer)" else "   this calculation gives the answer")) (qx + 18) 496 (if open then ambrC else mintC)
  , noteS 16 (qText q) (qx + 18) 526 inkC
  , Pictures [ button3 (qx + 18) (544 + i2f i * 40) 420 32 (show (i + 1) ++ "   " ++ s) (wAns w == Just i) | (i, s) <- zip [0 ..] (qChoice q) ]
  , case wAns w of
      Just a -> let ok = Just a == qRight q in Pictures [noteS 15 (if open then "your answer: " ++ show (a + 1) ++ ". Say your reason in words, too" else if ok then "right" else "think once more") (qx + 18) 686 (if open then ambrC else if ok then okC else badC), notes (qx + 18) 710 19 dimC (qNote q)]
      Nothing -> note "answer with the keys 1, 2, 3   Q: next question" (qx + 18) 686 dimC
  , note "All people are synthetic. Your answers are not sent anywhere" qx 762 dimC
  , drawSelfTest env selfTest ]
  where
    k = wK w
    n = popOf w
    x0 = 50
    cw = 84
    same r = Map.findWithDefault 0 (keyOfRow k (wCoarse w) r) (wGr w)
    sm = maybe 0 same (wTab w V.!? wSel w)
    px = 850
    pw = max 100 (envW env - px - 50)
    shown = min n 1000
    nc = max 1 (ceilI (sqrt (i2d shown * realToFrac pw / 270)))
    sz = pw / i2f nc
    g = graph 90 490 400 190 0 (i2d nCol) 0 1
    q = at' questions (wQi w) (Question "" [] Nothing [])
    open = qRight q == Nothing
    qx = 550

event :: Env -> Event -> World -> IO World
event env ev w
  | Just (mx, my) <- clickOf env ev = let i = floorI (realToFrac ((my - 152) / 24)) in pure (if mx > 44 && mx < 824 && i >= 0 && i < 11 then w { wSel = i } else w)
  | otherwise = case keyOf ev of
      Just KU -> pure (regroup w { wK = min nCol (wK w + 1) })
      Just KD -> pure (regroup w { wK = max 1 (wK w - 1) })
      Just KR -> pure (rebuild w { wPi = min (length pops - 1) (wPi w + 1) })
      Just KL -> pure (rebuild w { wPi = max 0 (wPi w - 1) })
      Just (KC 'g') -> pure (regroup w { wCoarse = not (wCoarse w) })
      Just (KC '1') -> pure w { wAns = Just 0 }
      Just (KC '2') -> pure w { wAns = Just 1 }
      Just (KC '3') -> pure w { wAns = Just 2 }
      Just (KC 'q') -> pure w { wQi = (wQi w + 1) `mod` length questions, wAns = Nothing }
      Just (KC 'n') -> pure (rebuild w { wSeed = wSeed w + 1 })
      Just (KC 'r') -> pure world0
      Just (KC 's') -> saveSvg "privacy_and_ethics" env (draw env w) >> pure w
      _ -> pure w

-- ---------- やってみよう ----------
-- 1. ↑ で特徴を足していくと、半分の人が 1 人に決まるのは何個から？ 人数を 10000 人にすると？
-- 2. G で目もりを粗くすると、赤い人はどれだけ減る？ かわりに、何が調べられなくなる？
-- 3. 自分がこの表の 1 人だったら、どの列なら見せてもよい？ だれになら？
-- 4. ★ columns の順番を入れかえて、少ない列で多くの人が決まってしまう組み合わせをさがそう

-- ---- 自己テスト（合成した表だけを使う）
selfTest :: [(String, Bool)]
selfTest =
  [ ("グループに分けて数えた割合は、300 人の総当たりの比較と同じ（特徴 0〜" ++ show nCol ++ " 個）", fr == brute)
  , ("特徴を足すと、1 人に決まる人の割合は減らない（" ++ drop 3 (concat [ " → " ++ fmtN (100 * v) 0 | v <- fr ]) ++ " %）", and (zipWith (<=) fr (drop 1 fr)) && headOr 1 fr == 0 && lastOr 0 fr > 0.9)
  , ("目もりを粗くすると、割合は増えない（どの特徴の数でも）", and [ uniqueFrac t k True <= uniqueFrac t k False | k <- [1 .. nCol] ] && uniqueFrac t 5 True < uniqueFrac t 5 False)
  , ("3000 人・特徴 4 個：数えた割合（" ++ fmtN (100 * m) 1 ++ " %）は、確率の式 Σp(1 − p)^(n−1)（" ++ fmtN (100 * e) 1 ++ " %）と 4 % 以内", near m e 0.04 && m > 0)
  , ("人数が多いほど、同じ特徴の数では 1 人に決まりにくい（100 人 > 3000 人）", uniqueFrac (table 73 100) 4 False > m + 0.1)
  , ("問い：どれも選択肢は 3 つ。正解つきは 2 問、「考えてみよう」は 4 問", all ((== 3) . length . qChoice) questions && length (filter ((/= Nothing) . qRight) questions) == 2 && length (filter ((== Nothing) . qRight) questions) == 4)
  , ("同じ種なら同じ人々、ちがう種なら別の人々", hash 5 == hash 5 && hash 5 /= hash 6) ]
  where
    t = table 71 300
    fr = [ uniqueFrac t k False | k <- [0 .. nCol] ]
    rows = V.toList t
    brute = [ i2d (length [ () | r <- rows, length (filter (== U.take k r) (map (U.take k) rows)) == 1 ]) / 300 | k <- [0 .. nCol] ]
    m = uniqueFrac (table 72 3000) 4 False
    e = expected 3000 4
    hash s = intHash (map (U.map i2d) (V.toList (table s 50)))

-- ==================================================
-- ここから下は「脳と機械をつなぐ道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（夜明けの実験室：青みがかった黒、ミントとやわらかいマゼンタ、オフホワイトの文字）
type RGB = (Float, Float, Float)

bgC :: RGB
bgC = (11, 17, 28)                            -- 背景（夜明け前の青みがかった黒）

inkC :: RGB
inkC = (240, 236, 226)                        -- 文字（オフホワイト）

mintC :: RGB
mintC = (122, 226, 190)

ambrC :: RGB
ambrC = (246, 200, 110)

skyC :: RGB
skyC = (120, 180, 246)

okC :: RGB
okC = (122, 226, 150)

badC :: RGB
badC = (255, 116, 116)

dimC :: RGB
dimC = (150, 168, 186)

panelC :: RGB
panelC = (20, 30, 46)

lineC :: RGB
lineC = (52, 72, 96)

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

sum' :: [Double] -> Double                    -- 前から順に足す
sum' = foldl' (+) 0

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

timesR :: Int -> R a -> R [a]                 -- n 回くり返して結果を順に集める
timesR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else m >>= \x -> x `seq` go (k - 1) (x : acc)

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

-- 値 (vx, vy) の位置に直径 d の点
dotAt :: G -> RGB -> Float -> Double -> Double -> Picture
dotAt g c d vx vy = Color (col c) (circleAt (gX g vx) (gY g vy) d)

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

-- 左クリックの位置（p5.js の mouseX, mouseY）
clickOf :: Env -> Event -> Maybe (Float, Float)
clickOf env ev = case ev of
  EventKey (MouseButton LeftButton) Down _ (mx, my) -> Just (mx + envW env / 2, envH env / 2 - my)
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

panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Pictures [Color (col panelC) (rectTL x y w h), Color (col lineC) (frameTL 1 x y w h)]

mousePos :: Env -> (Float, Float)             -- p5.js の mouseX, mouseY
mousePos env = let (mx, my) = envMouse env in (mx + envW env / 2, envH env / 2 - my)
-- 押せる場所・えらばれているものの箱（文字は中央）
button3 :: Float -> Float -> Float -> Float -> String -> Bool -> Picture
button3 x y w h s on = Pictures
  [ Color (col panelC) (rectTL x y w h), Color (col (if on then mintC else lineC)) (frameTL (if on then 2.5 else 1) x y w h)
  , sayC s (x + w / 2) (y + h / 2 + 5) 14 (col (if on then inkC else dimC)) ]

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
