-- ============================================
-- 07 ことばの復号の模型 ─ 話そうとしている音の単位（かな）ごとに、神経の特徴からあいまいな確率が出てくる。
-- 1 つずついちばん確からしいかなを選ぶと、まちがいが多い。そこに「このかなの次は、このかなが来やすい」という言葉のつながりやすさ
-- （言語モデル、2 つ組の確率 = バイグラム）を合わせ、全体でいちばん確からしい並びをビタビ法でさがすと、誤りが減る。
-- でも、例文に出てこない並びを話そうとすると、言語モデルが「ありそうな文」へ引っぱってしまう。隠れマルコフモデルとビタビ法の話は series70 へ
-- ↑↓ 特徴のノイズ　← → 言語モデルの重み　O ふつうの文／例文にない並び　スペース 次の文　A 自動　R 最初から　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sort, sortBy)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

nouns :: [(String, [String])]                 -- ★ 小さな語彙：もの + 動作
nouns = [ ("みず", ["ください", "のむ"]), ("ごはん", ["ください", "たべる"]), ("まど", ["あけて", "しめて"]), ("でんき", ["つけて", "けして"]), ("ほん", ["ください", "よんで"]), ("くるま", ["よんで", "のる"]) ]

heads :: [String]                             -- 文のはじめにつくことがある言葉（・は区切り）
heads = ["", "いま・", "もう・"]

-- 画面の文字は ASCII だけなので、かなは訓令式のローマ字で書く（・は /）。計算はかなのまま
romaji :: Char -> String
romaji c = maybe "?" id (lookup c table)
  where
    table = ('・', "/") : ('ん', "n") : zip "あいうえお" (map pure "aiueo") ++ concat
      [ [ (k, con : [v]) | (k, v) <- zip ks "aiueo" ] | (con, ks) <- [ ('k', "かきくけこ"), ('g', "がぎぐげご"), ('s', "さしすせそ"), ('z', "ざじずぜぞ"), ('t', "たちつてと"), ('d', "だぢづでど"), ('n', "なにぬねの"), ('h', "はひふへほ"), ('b', "ばびぶべぼ"), ('p', "ぱぴぷぺぽ"), ('m', "まみむめも"), ('r', "らりるれろ") ] ]
      ++ zip "やゆよわ" ["ya", "yu", "yo", "wa"]

nDim :: Int
nDim = 6                                      -- 1 つのかなの神経の特徴の数（模型）

-- ---- 言語モデルを作る：例文を全部書き出して、かなの 2 つ組を数える（どの組にも 0.02 回ぶんを足しておく）
sentences :: [String]
sentences = [ h ++ n ++ "・" ++ v | h <- heads, (n, vs) <- nouns, v <- vs ]

vocab :: String                               -- 出てくるかな（文字コードの順）
vocab = go (sort (concat sentences))
  where go (a : b : r) = if a == b then go (b : r) else a : go (b : r)
        go r = r

nKana :: Int
nKana = length vocab

toIdx :: String -> [Int]
toIdx = map (\c -> headOr 0 [ i | (i, v) <- zip [0 ..] vocab, v == c ])

kanaOf :: Int -> String
kanaOf i = romaji (at' vocab i '?')

normalize :: Vec -> Vec
normalize v = U.map (/ U.sum v) v

lmStart :: Vec                                -- 文のはじめの確率
lmStart = normalize (U.accum (+) (U.replicate nKana 0.02) [ (i, 1) | s <- sentences, i <- take 1 (toIdx s) ])

lmNext :: [Vec]                               -- lmNext[i][j] = かな i の次に j が来る確率
lmNext = [ normalize (U.accum (+) (U.replicate nKana 0.02) [ (b, 1) | (a, b) <- pairs, a == i ]) | i <- [0 .. nKana - 1] ]
  where pairs = concat [ zip q (drop 1 q) | s <- sentences, let q = toIdx s ]

lgStart, lgInto :: Vec                        -- 対数の確率。lgInto は「j へ入る」順に並べる：[j·n + i] = log P(j | i)
lgStart = U.map log lmStart
lgInto = U.concat (map (U.map log) (matT lmNext))

protos :: [Vec]                               -- かなごとの「本当の」特徴の中心
protos = withSeed 700 (timesR nKana (randnV nDim))

sampleText :: Bool -> R [Int]                 -- 例文を 1 つ。odd：かなをでたらめに並べる
sampleText odd' = do
  k <- rndInt (length sentences)
  let q = toIdx (at' sentences k "")
  if odd' then mapM (const (rndInt nKana)) q else pure q

-- 特徴 = 中心 + ノイズ → かなごとの対数の確率（ガウス分布。足して 1 にそろえる）
neural :: Double -> [Int] -> R [Vec]
neural sig = mapM $ \u -> do
  noise <- randnV nDim
  let x = U.zipWith (\v e -> v + sig * e) (at' protos u (U.replicate nDim 0)) noise
      l = U.fromList [ negate (U.sum (U.map sq (U.zipWith (-) x p))) / (2 * sig * sig) | p <- protos ]
      m = maxV l
      z = log (U.sum (U.map (\v -> exp (v - m)) l))
      !o = U.map (\v -> v - m - z) l
  pure o

pathScore :: [Vec] -> [Int] -> Double -> Double    -- 並び全体の点数
pathScore em q wt = sum' (zipWith ix em q) + wt * sum' (zipWith ix (lgStart : [ U.slice (j * nKana) nKana lgInto | j <- drop 1 q ]) (take 1 q ++ q))

-- ビタビ法（動的計画法）：時刻 t にかな j で終わる並びの、最高の点数だけを覚えて進む
viterbi :: Double -> [Vec] -> [Int]
viterbi wt em = case em of
  [] -> []
  (e0 : rest) -> go (U.zipWith (\v l -> v + wt * l) e0 lgStart) rest []
  where
    go sc es back = case es of
      [] -> foldl' (\q b -> (b U.! headOr 0 q) : q) [argMaxV sc] back
      (e : more) -> let bs = U.generate nKana (bestInto sc) in go (U.zipWith (\(_, v) x -> v + x) bs e) more (U.map fst bs : back)
    bestInto :: Vec -> Int -> (Int, Double)
    bestInto sc j = pick 0 0 (-1 / 0)
      where pick !i !b !v | i >= nKana = (b, v)
                          | otherwise = let s = U.unsafeIndex sc i + wt * U.unsafeIndex lgInto (j * nKana + i) in if s > v then pick (i + 1) i s else pick (i + 1) b v

errs :: [Int] -> [Int] -> Int
errs a b = length (filter id (zipWith (/=) a b))

data Rates = Rates { rRaw, rLm, rS0, rS1 :: !Double, rN :: !Int }   -- かなの誤り率（推定だけ, 言語モデルあり）、文が全部合った割合、かなの数

errorRates :: Int -> Double -> Double -> Int -> Bool -> Rates    -- 種つきの m 文
errorRates seed sig wt m odd' = Rates (r sum0 n) (r sum1 n) (r (cnt fst') m) (r (cnt snd') m) n
  where
    rs = withSeed seed (timesR m (do { q <- sampleText odd'; em <- neural sig q; let { !a = errs (map argMaxV em) q; !b = errs (viterbi wt em) q }; pure (length q, a, b) }))
    n = sum [ k | (k, _, _) <- rs ]
    sum0 = sum (map fst' rs)
    sum1 = sum (map snd' rs)
    fst' (_, a, _) = a
    snd' (_, _, b) = b
    cnt f = length (filter ((== 0) . f) rs)
    r a b = i2d a / i2d (max 1 b)

sigs :: [Double]
sigs = [0.6, 0.9, 1.2, 1.5, 1.8, 2.1]

data Now = Now { nQ :: ![Int], nEm :: ![Vec], nRaw, nLm :: ![Int] }   -- 話そうとした文、確率、推定だけの答え、言語モデルありの答え

data World = World { wSig, wWt, wAge :: !Double, wOdd, wAuto :: !Bool, wRng :: !Word32, wNow :: !Now, wRates :: !Rates, wSweep :: ![Rates] }

nextText :: World -> World
nextText w = w { wNow = now, wRng = rng, wAge = 0 }
  where (now, rng) = runSeed (wRng w) (do { q <- sampleText (wOdd w); em <- neural (wSig w) q; pure (Now q (forceList em) (map argMaxV em) (viterbi (wWt w) em)) })

refresh :: World -> World
refresh w = nextText w { wSweep = [], wRates = errorRates 81 (wSig w) (wWt w) 120 (wOdd w) }

world0 :: World
world0 = refresh World { wSig = 1, wWt = 1, wAge = 0, wOdd = False, wAuto = True, wRng = seedOf 1037, wNow = Now [] [] [] [], wRates = Rates 0 0 0 0 0, wSweep = [] }

main :: IO ()
main = runSketch (sketch "103-07 Speech decoding toy" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> (wRates world0 `seq` pure world0)
  , skStep  = \env dt w -> pure (step (envFrame env) dt w)
  , skDraw  = draw
  , skEvent = event }

step :: Int -> Float -> World -> World
step frame dt w0 = if wAuto w1 && wAge w1 > 4.5 then nextText w1 else w1
  where
    w = w0 { wAge = wAge w0 + realToFrac dt }
    k = length (wSweep w)
    w1 | k < length sigs && frame `mod` 3 == 0 = let !r = errorRates 82 (at' sigs k 1) (wWt w) 80 (wOdd w) in w { wSweep = wSweep w ++ [r] }
       | otherwise = w

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Toy model of speech decoding: unclear sounds + how sounds follow each other in a language"
      ("up/down: noise (" ++ fmtN (wSig w) 1 ++ ")   left/right: weight of the language model (" ++ fmtN (wWt w) 1 ++ ")   O: " ++ (if wOdd w then "random sequence" else "ordinary sentence") ++ "   space: next   A: automatic (" ++ (if wAuto w then "on" else "off") ++ ")   R: reset   S: save")
  -- 左：確率の表（横 = 順番、たて = かな）
  , note "probability of each kana (bright = likely); magenta frame: true kana" 40 112 inkC
  , Pictures [ sayC (kanaOf j) 62 (y0 + (i2f j + 0.5) * ch + 5) 14 (col dimC) | j <- [0 .. nKana - 1] ]
  , Pictures [ Color (col (20 + 102 * c, 30 + 196 * c, 46 + 144 * c)) (rectTL (x0 + i2f t * cw) (y0 + i2f j * ch) (cw - 2) (ch - 1))
             | (t, em) <- zip [0 ..] (nEm now), (j, l) <- zip [0 :: Int ..] (U.toList em), let c = if t < shown then d2f (sqrt (exp l)) else 0 ]
  , Color (col mageC) (Pictures [ frameTL 2 (x0 + i2f t * cw) (y0 + i2f j * ch) (cw - 2) (ch - 1) | (t, j) <- zip [0 .. shown - 1] q ])
  , Color (col ambrC) (polyline 1.5 [ (x0 + (i2f t + 0.5) * cw - 1, y0 + (i2f j + 0.5) * ch) | (t, j) <- zip [0 .. shown - 1] (nLm now) ])
  , note "yellow line: sequence chosen with the language model (Viterbi)" 40 598 dimC
  -- 左下：3 つの文
  , Pictures [ Pictures [ note s 40 y dimC, Pictures [ noteS 16 (kanaOf j) (170 + i2f t * 28) (y + 1) (if j == v then c else badC) | (t, j, v) <- zip3 [0 .. shown - 1] r q ]
                        , if k > 0 && shown == len then note ("errors " ++ show (errs r q) ++ " / " ++ show len) (180 + i2f len * 28) y dimC else Blank ]
             | (k, s, r, c) <- [(0 :: Int, "wanted text", q, inkC), (1, "sounds only", nRaw now, skyC), (2, "+ language", nLm now, mintC)], let y = 634 + i2f k * 34 ]
  -- 右上：誤り率
  , noteS 15 ("kana error rate (120 seeded texts, " ++ show (rN res) ++ " kana)") tx 116 inkC
  , Pictures [ Pictures [ note s tx y c, barH c (tx + 120) (y - 13) 280 16 v, noteS 15 (fmtN (100 * v) 1 ++ " %") (tx + 415) y inkC ] | (s, v, y, c) <- [("sounds only", rRaw res, 146, skyC), ("+ language", rLm res, 176, mintC)] ]
  , note ("texts completely right: " ++ fmtN (100 * rS0 res) 0 ++ " % -> " ++ fmtN (100 * rS1 res) 0 ++ " %") tx 208 dimC
  , note ("bits per kana (" ++ show nKana ++ " choices): " ++ fmtN (itrBits nKana (1 - rRaw res)) 2 ++ " -> " ++ fmtN (itrBits nKana (1 - rLm res)) 2) tx 232 dimC
  , if wOdd w then note "not in the examples: the model pulls to likely texts" tx 258 ambrC else note "texts like the examples: the model helps (compare: O)" tx 258 dimC
  -- 右中：ノイズと誤り率
  , plotAxes g "noise of the features" "kana error rate" sigs [0, 0.5, 1]
  , curveXY g skyC 2.5 (zip sigs (map rRaw (wSweep w))), curveXY g mintC 2.5 (zip sigs (map rLm (wSweep w)))
  , vLine g (col inkC) 1 (wSig w)
  -- 右下：言語モデルの中身
  , note ("language model: what follows \"" ++ kanaOf li ++ "\" (from " ++ show (length sentences) ++ " texts)") tx 556 inkC
  , Pictures [ Pictures [noteS 15 (kanaOf j) (tx + 4) (y + 14) inkC, barH ambrC (tx + 40) (y + 3) 260 13 p, note (fmtN (100 * p) 0 ++ " %") (tx + 312) (y + 14) dimC] | (k, (j, p)) <- zip [0 ..] tops, let y = 570 + i2f k * 26 ]
  , notes tx 722 19 dimC ["Synthetic features. Real speech decoding uses many", "more electrodes, words and training"]
  , drawSelfTest env selfTest ]
  where
    now = wNow w
    q = nQ now
    len = length q
    res = wRates w
    shown = min len (floorI (wAge w / 0.18) + 1)
    x0 = 80
    y0 = 122
    cw = min 46 (560 / i2f (max 1 len))
    ch = 452 / i2f nKana
    tx = 720
    g = graph (tx + 40) 310 (max 260 (envW env - tx - 100)) 170 0.6 2.1 0 1
    li = at' (nLm now) (max 0 (min (len - 1) (shown - 1))) 0
    tops = take 5 (sortBy (\a b -> compare (snd b) (snd a)) (zip [0 ..] (U.toList (at' lmNext li U.empty))))

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just KU -> pure (refresh w { wSig = min 2.1 (roundTo 1 (wSig w + 0.1)) })
  Just KD -> pure (refresh w { wSig = max 0.6 (roundTo 1 (wSig w - 0.1)) })
  Just KR -> pure (refresh w { wWt = min 2 (roundTo 1 (wWt w + 0.2)) })
  Just KL -> pure (refresh w { wWt = max 0 (roundTo 1 (wWt w - 0.2)) })
  Just (KC 'o') -> pure (refresh w { wOdd = not (wOdd w) })
  Just (KC ' ') -> pure (nextText w)
  Just (KC 'a') -> pure w { wAuto = not (wAuto w) }
  Just (KC 'r') -> pure world0
  Just (KC 's') -> saveSvg "speech_decoding_toy" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. ← で言語モデルの重みを 0 にすると、2 つの答えはどうなる？
-- 2. ↑ でノイズを増やすと、言語モデルのありがたみは大きくなる？ 小さくなる？
-- 3. O で例文にない並びにしよう。言語モデルを合わせると、誤りは減る？ 増える？ 話した人にとって、どんな困りごとになる？
-- 4. ★ nouns に自分の言葉を足そう（ひらがなで）。似た言葉が増えると、誤りはどう変わる？

-- ---- 自己テスト（合成した信号だけを使う）
selfTest :: [(String, Bool)]
selfTest =
  [ ("例文の型の 200 文で、言語モデルありの誤り率（" ++ fmtN (100 * rLm r) 1 ++ " %）は、なし（" ++ fmtN (100 * rRaw r) 1 ++ " %）の半分より小さい", rLm r < 0.5 * rRaw r && rRaw r > 0.1)
  , ("ビタビ法の点数は、長さ 3 の並び " ++ show nKana ++ "³ = " ++ show (nKana ^ (3 :: Int)) ++ " 通りの総当たりの最高点と同じ（5 回）", length brute == 5 && and brute)
  , ("言語モデルの確率は、どの行も足して 1、すべて正", all (\v -> near (U.sum v) 1 1e-9 && U.all (> 0) v) (lmStart : lmNext) && length lmNext == nKana)
  , ("推定の確率は、どのかなの位置でも足して 1", length em == 7 && all (\l -> near (U.sum (U.map exp l)) 1 1e-9) em)
  , ("重み 0 のビタビ法は、1 つずつ選ぶのと同じ", viterbi 0 em == map argMaxV em)
  , ("ノイズがほとんどなければ、どちらも誤り 0", rRaw c == 0 && rLm c == 0 && rN c > 200)
  , ("例文にない並びでは、言語モデルを合わせるとかえって誤りが増える（" ++ fmtN (100 * rRaw o) 0 ++ " % → " ++ fmtN (100 * rLm o) 0 ++ " %）", rLm o > rRaw o) ]
  where
    r = errorRates 83 1.3 1 200 False
    c = errorRates 86 0.05 1 40 False
    o = errorRates 87 0.9 1 120 True
    em = withSeed 85 (neural 1.3 (toIdx "みず・ください"))
    brute = withSeed 84 (timesR 5 (do
      q <- timesR 3 (rndInt nKana)
      e <- neural 1.5 q
      pure (near (pathScore e (viterbi 1 e) 1) (maximum3 e) 1e-9)))
    maximum3 e = foldl' max (-1 / 0) [ pathScore e [a, b, d] 1 | a <- ks, b <- ks, d <- ks ]
    ks = [0 .. nKana - 1]

-- ==================================================
-- ここから下は「脳と機械をつなぐ道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（夜明けの実験室：青みがかった黒、ミントとやわらかいマゼンタ、オフホワイトの文字）
type Vec = U.Vector Double                    -- 信号や数の列

type RGB = (Float, Float, Float)

bgC :: RGB
bgC = (11, 17, 28)                            -- 背景（夜明け前の青みがかった黒）

inkC :: RGB
inkC = (240, 236, 226)                        -- 文字（オフホワイト）

mintC :: RGB
mintC = (122, 226, 190)

mageC :: RGB
mageC = (232, 138, 196)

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

-- 小数 d 桁に丸めた数（JavaScript の +v.toFixed(d)）
roundTo :: Int -> Double -> Double
roundTo d v = if isFin v then signum v * fromRational (fromIntegral (floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer) / 10 ^ d) else 0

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

sum' :: [Double] -> Double                    -- 前から順に足す
sum' = foldl' (+) 0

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

randnV :: Int -> R (U.Vector Double)          -- 標準正規乱数を n 個
randnV n = R (\s -> (U.generate n (gaussAt s), s + 2 * fromIntegral n * rngStep))

rndInt :: Int -> R Int                        -- 0〜n−1 の整数
rndInt n = fmap (\u -> min (n - 1) (floorI (u * i2d n))) rnd

timesR :: Int -> R a -> R [a]                 -- n 回くり返して結果を順に集める
timesR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else m >>= \x -> x `seq` go (k - 1) (x : acc)

runSeed :: Word32 -> R a -> (a, Word32)       -- 状態 s から続けて引き、結果と次の状態
runSeed s m = runR m s

-- ---- 小さな線形代数（行列は「行の列」のリスト）
type Mat = [Vec]

matT :: Mat -> Mat
matT a = [ U.fromList [ ix r j | r <- a ] | j <- [0 .. maximum (0 : map U.length a) - 1] ]

-- ---- 情報転送率（ウォルポーの式）：N 個から 1 つを選ぶとき、正答率 P の 1 回の選択が運ぶ情報 [ビット]
-- B = log2 N + P·log2 P + (1 − P)·log2((1 − P)/(N − 1))　（どの選択肢も同じ確率で選ばれ、まちがいも残りに均等、という仮定）
itrBits :: Int -> Double -> Double
itrBits n p
  | n < 2 || not (p > 1 / i2d n) = 0          -- でたらめ（P = 1/N）以下は 0 とみなす（式そのものは、P が 1/N より下がるとまた増える）
  | p >= 1 = log2 (i2d n)                     -- 0·log 0 = 0 とみなす
  | otherwise = log2 (i2d n) + p * log2 p + (1 - p) * log2 ((1 - p) / (i2d n - 1))

log2 :: Double -> Double
log2 v = log v / log 2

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

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

-- 横棒：左上 (x, y)、長さ w、高さ h のうち、割合 frac だけ塗る
barH :: RGB -> Float -> Float -> Float -> Float -> Double -> Picture
barH c x y w h frac = Pictures [Color (col lineC) (rectTL x y w h), Color (col c) (rectTL x y (w * d2f (clampv frac 0 1)) h)]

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
