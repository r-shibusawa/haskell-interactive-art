-- ============================================
-- 00 BCI の全体像 ─ 意図 → 脳の信号 → 計測 → 特徴 → 復号 → 機器 → 見て直す。この輪がブレイン・コンピュータ・インタフェース（BCI）
-- N 個の選択肢から 1 つを選ぶ模型：ねらった選択肢の「特徴」だけが少し大きくなり、ノイズの中からいちばん大きいものを選ぶ。
-- 長くはかるほど当たるが、1 回に時間がかかる。N・正答率 P・時間から、情報転送率（ビット/分、ウォルポーの式）を計算する
-- ↑↓ 選択肢の数 N　← → 1 回にはかる時間 T　Z X 信号のはっきりさ　スペース 止める　R 最初から　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl')
import qualified Data.Vector.Unboxed as U
import Data.Int (Int32)
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

nList :: [Int]                                -- ★ 選択肢の数の候補
nList = [2, 4, 8, 16, 36]

gapSec, dStart :: Double
gapSec = 1                                    -- ★ 1 回ごとの切りかえの時間 [秒]（結果を見て、次のねらいを決める）
dStart = 1.2                                  -- ★ 信号のはっきりさ d1：1 秒はかったときの、特徴の差 ÷ ノイズの標準偏差

nodeNames :: [String]                         -- 意図 → 脳の信号 → 計測 → 特徴 → 復号 → 機器 → 見て直す
nodeNames = ["intention", "brain signal", "measure", "features", "decode", "device", "see and fix"]

-- ---- 模型：T 秒はかると、ノイズは平均で 1/√T に減る → 差 ÷ ノイズ d は √T に比例する
sepAt :: Double -> Double -> Double
sepAt d1 sec = d1 * sqrt sec

data Trial = Trial { tWant :: !Int, tFeat :: !Vec, tGot :: !Int }   -- ねらい、n 個の特徴、選んだもの

-- 1 回の選択：n 個の特徴（標準正規のノイズ）+ ねらった 1 つに d を足す → いちばん大きいものを選ぶ
makeTrial :: Int -> Double -> R Trial
makeTrial n d = do
  want <- rndInt n
  noise <- randnV n
  let feat = U.imap (\i v -> if i == want then v + d else v) noise
  pure (Trial want feat (argMaxV feat))

-- 当たる確率 P = ∫ φ(x − d)·Φ(x)^(n−1) dx（ねらいの特徴が、ほかの n − 1 個ぜんぶより大きい確率）を台形則で
probCorrect :: Int -> Double -> Double
probCorrect n d = go (-8) 0 0 0
  where
    h = 0.02
    c = 1 / sqrt (2 * pi)
    go :: Double -> Double -> Double -> Double -> Double
    go !x !cdf !p !prev
      | x > 8 + d = clampv p 0 1
      | otherwise =
          let hf = (h / 2) * c * exp (-0.5 * x * x)
              mid = cdf + hf
              v = c * exp (-0.5 * (x - d) * (x - d)) * min 1 mid ^ (n - 1)
          in go (x + h) (mid + hf) (p + (h * (v + prev)) / 2) v

data Pt = Pt { pSec, pP, pRpm :: !Double }    -- 時間 T、正答率、ビット/分

speedCurve :: Int -> Double -> [Pt]           -- 時間 T を変えたときの、正答率とビット/分
speedCurve n d1 = forceList [ Pt sec p (itrPerMin n p (sec + gapSec)) | k <- [1 .. 60 :: Int], let sec = i2d k * 0.2, let p = probCorrect n (sepAt d1 sec) ]

bestOf :: [Pt] -> Pt                          -- ビット/分がいちばん大きいところ
bestOf cv = foldl' (\b p -> if pRpm p > pRpm b then p else b) (headOr (Pt 0 0 0) cv) cv

data World = World
  { wN :: !Int, wSec, wD1, wClock :: !Double, wRun :: !Bool, wRng :: !Word32
  , wTrial :: !Trial, wLast :: !(Maybe Trial), wOk, wAll :: !Int, wCurve :: ![Pt], wP :: !Double }   -- 今の試行、前の試行、成績、曲線、正答率の計算

restart :: World -> World
restart w = w { wOk = 0, wAll = 0, wLast = Nothing, wClock = 0, wTrial = tr, wRng = rng, wCurve = speedCurve n (wD1 w), wP = probCorrect n d }
  where n = wN w
        d = sepAt (wD1 w) (wSec w)
        (tr, rng) = runSeed (seedOf 1030) (makeTrial n d)

world0 :: World
world0 = restart World { wN = 4, wSec = 2, wD1 = dStart, wClock = 0, wRun = True, wRng = 1, wTrial = Trial 0 U.empty 0, wLast = Nothing, wOk = 0, wAll = 0, wCurve = [], wP = 0 }

main :: IO ()
main = runSketch (sketch "103-00 BCI loop" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure world0
  , skStep  = \_ dt w -> pure (step dt w)
  , skDraw  = draw
  , skEvent = event }

step :: Float -> World -> World
step dt w
  | not (wRun w) = w
  | t < wSec w + gapSec = w { wClock = t }
  | otherwise = w { wClock = 0, wAll = wAll w + 1, wOk = wOk w + fromEnum (tGot tr == tWant tr), wLast = Just tr, wTrial = tr', wRng = rng }
  where
    t = wClock w + min 0.1 (realToFrac dt)
    tr = wTrial w
    (tr', rng) = runSeed (wRng w) (makeTrial (wN w) (sepAt (wD1 w) (wSec w)))

nodePos :: Int -> (Float, Float)              -- 上の段 4 つ → 下の段を右から左へ 3 つ
nodePos i = if i < 4 then (50 + i2f i * 300, 110) else (50 + i2f (6 - i) * 300 + 300, 260)

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "The whole BCI loop: read an intention, move a device, see and correct (model)"
      ("up/down: number of choices N (" ++ show n ++ ")   left/right: measuring time T (" ++ fmtN secT 1 ++ " s)   Z X: clearness of the signal (" ++ fmtN (wD1 w) 1 ++ ")   space: pause   R: reset   S: save")
  -- 輪の図。計測の箱で T 秒待ち、残りの 1 秒でほかの箱を回る
  , Pictures (map node [0 .. 6])
  -- 左下：いまの特徴の棒
  , note "features now (magenta = wanted;" 50 384 inkC, note "pale bars = previous trial)" 50 402 inkC
  , Color (col lineC) (lineW 1 (50, base) (400, base))
  , Pictures (zipWith bar [0 ..] (U.toList (tFeat shown)))
  , if now >= 4 then note "^ chosen" (54 + i2f (tGot tr) * bw - 4) 634 (if ok then okC else badC) else Blank
  , pair 672 15 inkC "accuracy P" (fmtN (100 * p) 1 ++ " %  (chance " ++ fmtN (100 / i2d n) 1 ++ " %)")
  , pair 696 14 dimC "score so far" (show (wOk w) ++ " / " ++ show (wAll w) ++ (if wAll w > 0 then " (" ++ fmtN (100 * i2d (wOk w) / i2d (wAll w)) 0 ++ " %)" else ""))
  , pair 720 15 inkC "bits per choice" (fmtN (itrBits n p) 2 ++ "  (max " ++ fmtN (log2 (i2d n)) 2 ++ ")")
  , pair 746 16 mintC "transfer rate" (fmtN (itrPerMin n p per) 1 ++ " bit/min")
  -- 中：正答率 → 1 回の情報
  , plotAxes g "accuracy P" "bits in one choice" [0, 0.25, 0.5, 0.75, 1] [0, 1, 2, 3, 4, 5]
  , Pictures [ Pictures [ curveXY g (if on then mintC else lineC) (if on then 3 else 1.5) [ (q, itrBits m q) | k <- [0 .. 100 :: Int], let q = i2d k / 100 ]
                        , note ("N=" ++ show m) (gx g + gw g + 5) (gY g (log2 (i2d m)) + 4) (if on then mintC else dimC) ] | m <- nList, let on = m == n ]
  , dotAt g mageC 11 p (itrBits n p)
  -- 右：時間 → ビット/分
  , plotAxes g2 "measuring time T [s]" "transfer rate [bit/min]" [0, 3, 6, 9, 12] [0, roundPrec 2 (top / 2)]
  , curveXY g2 mintC 2.5 [ (pSec q, pRpm q) | q <- wCurve w ]
  , curveXY g2 skyC 1.5 [ (pSec q, pP q * top) | q <- wCurve w ]
  , vLine g2 (col ambrC) 1 (pSec best)
  , dotAt g2 mageC 11 secT (itrPerMin n p per)
  , note ("fastest T = " ++ fmtN (pSec best) 1 ++ " s") (min (gX g2 (pSec best) + 6) (envW env - 210)) (gy g2 + gh g2 - 12) ambrC
  , notes 520 706 19 dimC [ "blue: accuracy (top = 100 %). Longer measuring raises accuracy,", "but the bit rate has a peak"
                          , "model, synthetic signals; errors assumed even over the other choices" ]
  , drawSelfTest env selfTest ]
  where
    n = wN w
    secT = wSec w
    per = secT + gapSec
    p = wP w
    tr = wTrial w
    ok = tGot tr == tWant tr
    clk = wClock w
    u | clk < 0.2 = clk / 0.1
      | clk < 0.2 + secT = 2
      | otherwise = 3 + ((clk - 0.2 - secT) / 0.8) * 4
    now = max 0 (min 6 (floorI u))
    info = [ "aim at choice " ++ show (tWant tr + 1), "a small change", fmtN (clampv (clk - 0.2) 0 secT) 1 ++ " / " ++ fmtN secT 1 ++ " s", from 3 (show n ++ " scores")
           , from 4 ("largest -> " ++ show (tGot tr + 1)), from 5 ("do choice " ++ show (tGot tr + 1)), from 6 (if ok then "as wanted" else "wrong: try again") ]
    from k s = if now >= k then s else "..."
    node i =
      let (x, y) = nodePos i
          (x2, y2) = nodePos ((i + 1) `mod` 7)
          on = i == now
          c = col (if on then mageC else dimC)
          arr | i < 3 = arrowLine 2 11 (x + 232, y + 45) (x2 - 4, y2 + 45)
              | i == 3 = arrowLine 2 11 (x + 115, y + 92) (x2 + 115, y2 - 4)
              | i < 6 = arrowLine 2 11 (x - 4, y + 45) (x2 + 232, y2 + 45)
              | otherwise = Pictures [lineW 2 (x - 4, y + 45) (165, y + 45), arrowLine 2 11 (165, y + 45) (165, 204)]
      in Pictures [ Color c arr, Color (col panelC) (rectTL x y 228 90), Color (col (if on then mageC else lineC)) (frameTL (if on then 3 else 1) x y 228 90)
                  , sayC (at' nodeNames i "") (x + 114) (y + 36) 19 (col (if on then mageC else inkC)), sayC (at' info i "") (x + 114) (y + 68) 14 (col dimC) ]
    base = 560
    bw = min 40 (340 / i2f n)
    shown = if now >= 3 then tr else maybe tr id (wLast w)
    visible = now >= 3 || maybe False (const True) (wLast w)
    bar i v = let hh = if visible then d2f (clampv (v * 20) (-60) 130) else 0
              in Color (colA (if now >= 3 then 255 else 90) (if i == tWant shown then mageC else dimC)) (rectTL (54 + i2f i * bw) (if hh > 0 then base - hh else base) (bw * 0.75) (abs hh))
    pair y sz c a b = Pictures [noteS sz a 50 y c, noteS sz b 205 y c]
    g = graph 520 420 270 230 0 1 0 5.5
    best = bestOf (wCurve w)
    top = max 1 (pRpm best * 1.2)
    g2 = graph 920 420 (max 200 (envW env - 970)) 230 0 12 0 top

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just KU -> pure (restart w { wN = headOr 36 [ m | m <- nList, m > wN w ] })
  Just KD -> pure (restart w { wN = lastOr 2 [ m | m <- nList, m < wN w ] })
  Just KR -> pure (restart w { wSec = min 12 (roundTo 1 (wSec w + 0.5)) })
  Just KL -> pure (restart w { wSec = max 0.5 (roundTo 1 (wSec w - 0.5)) })
  Just (KC 'x') -> pure (restart w { wD1 = min 3 (roundTo 1 (wD1 w + 0.2)) })
  Just (KC 'z') -> pure (restart w { wD1 = max 0 (roundTo 1 (wD1 w - 0.2)) })
  Just (KC ' ') -> pure w { wRun = not (wRun w) }
  Just (KC 'r') -> pure world0
  Just (KC 's') -> saveSvg "bci_loop" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. ← → で時間 T を変えよう。正答率がいちばん高い T と、情報転送率がいちばん高い T は同じ？
-- 2. ↑ で選択肢を 36 に増やすと、正答率と情報転送率はどう動く？
-- 3. Z で信号を弱くしていくと、いちばん速い T は長くなる？ 短くなる？
-- 4. ★ gapSec（切りかえの時間）を 0 にすると、右のグラフの山はどこへ動く？ 3 にすると？

-- ---- 自己テスト（合成した信号だけを使う）
selfTest :: [(String, Bool)]
selfTest =
  [ ("情報転送率の式：P = 1 なら log2 N、P = 1/N なら 0（N = 2, 4, 8, 16, 36）"
    , all (\n -> near (itrBits n 1) (log2 (i2d n)) 1e-12 && near (itrBits n (1 / i2d n + 1e-9)) 0 1e-6 && itrBits n (1 / i2d n) == 0) nList)
  , ("でたらめより上（P > 1/N）では、P が上がるほど情報は増える"
    , and [ itrBits n (q k) > itrBits n (q (k - 1)) | n <- nList, let a = 1 / i2d n, let q j = a + ((1 - a) * i2d j) / 200, k <- [1 .. 200 :: Int] ])
  , ("手計算と一致：N = 2・P = 0.9 で 0.531 ビット、N = 36・P = 0.9 で 4.188 ビット", near (itrBits 2 0.9) 0.531 0.001 && near (itrBits 36 0.9) 4.188 0.001)
  , ("信号がないとき（d = 0）の正答率の計算は 1/N（誤差 0.001 以内）", all (\n -> near (probCorrect n 0) (1 / i2d n) 1e-3) nList)
  , ("正答率の計算（" ++ fmtN (100 * pp) 1 ++ " %）と 6000 回の試行（" ++ fmtN (100 * hit) 1 ++ " %）が 3 % 以内で一致", near hit pp 0.03)
  , ("長くはかるほど正答率は上がるが、ビット/分は途中（" ++ fmtN (pSec b) 1 ++ " 秒）に山がある"
    , and (zipWith (\p q -> pP q >= pP p - 1e-9) cv (drop 1 cv)) && pSec b > pSec (headOr b cv) && pSec b < pSec end && pRpm b > 1.2 * pRpm end)
  , ("同じ種なら同じ試行（1e-6 に丸めたハッシュが一致）、ちがう種ならちがう", mk 1 == mk 1 && mk 1 /= mk 2) ]
  where
    pp = probCorrect 8 1.5
    hit = i2d (length (filter (\t -> tGot t == tWant t) (withSeed 5 (timesR 6000 (makeTrial 8 1.5))))) / 6000
    cv = speedCurve 4 dStart
    b = bestOf cv
    end = lastOr b cv
    mk s = intHash (map tFeat (withSeed s (timesR 20 (makeTrial 4 1))))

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

-- JavaScript の Math.round（.5 は大きいほうへ）
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

-- いちばん大きい値の番号（同点なら小さい番号）
argMaxV :: U.Vector Double -> Int
argMaxV v = if U.null v then 0 else U.maxIndexBy (\a b -> if a < b then LT else GT) v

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

-- ---- 情報転送率（ウォルポーの式）：N 個から 1 つを選ぶとき、正答率 P の 1 回の選択が運ぶ情報 [ビット]
-- B = log2 N + P·log2 P + (1 − P)·log2((1 − P)/(N − 1))　（どの選択肢も同じ確率で選ばれ、まちがいも残りに均等、という仮定）
itrBits :: Int -> Double -> Double
itrBits n p
  | n < 2 || not (p > 1 / i2d n) = 0          -- でたらめ（P = 1/N）以下は 0 とみなす（式そのものは、P が 1/N より下がるとまた増える）
  | p >= 1 = log2 (i2d n)                     -- 0·log 0 = 0 とみなす
  | otherwise = log2 (i2d n) + p * log2 p + (1 - p) * log2 ((1 - p) / (i2d n - 1))

log2 :: Double -> Double
log2 v = log v / log 2

itrPerMin :: Int -> Double -> Double -> Double   -- 1 回に sec 秒かかるときの [ビット/分]
itrPerMin n p sec = if sec > 0 then itrBits n p * 60 / sec else 0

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

circleAt :: Float -> Float -> Float -> Picture -- 中心 (x, y)、直径 d の円
circleAt x y d = Translate x y (disc (max 0 d / 2))

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

-- 矢印（太さ sw、先の大きさ hs）
arrowLine :: Float -> Float -> (Float, Float) -> (Float, Float) -> Picture
arrowLine sw hs (x1, y1) (x2, y2)
  | not (l > 0.5) = Blank
  | otherwise = Pictures [ lineW sw (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
                         , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ]
  where
    l = dist2 (x1, y1) (x2, y2)
    ux = (x2 - x1) / l
    uy = (y2 - y1) / l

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
