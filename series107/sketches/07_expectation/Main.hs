-- ============================================
-- 07 次の音の予想 ─ 小さな曲集で「この音の次に来た音」を数えて、次の音の確率を作る。意外さ = −log₂ p [ビット]。
-- 確率 = 0.85·（前の音を見た割合）+ 0.15·（音そのものの割合、1 ずつ足す）。1 つの曲の意外さの合計は、−log₂（曲全体の確率）と同じ。
-- 「予想どおりすぎず、でたらめでもない、ほどよさ」の山（逆 U 字）は、この教材で決めた模型。実際の研究の結果は一致していない。
-- 1〜4 曲をえらぶ　N 新しい曲を作る　↑↓ 作るときの冒険度　A 自動　R はじめから　Q 音　S 画像を保存
-- ============================================
module Main (main) where

import Art hiding (Path, label, rose)
import qualified Art as A
import Art.Runtime (isTestMode)
import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (SomeException, evaluate, try)
import Control.Monad (unless, when)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

book :: [[Int]]                               -- ★ 曲集（短い旋律 8 つ。昔からある子どもの歌の出だしや音階に似た形と、この教材で作った形。ドレミファソラシド = 1〜8）
book =
  [ [1, 2, 3, 1, 1, 2, 3, 1, 3, 4, 5, 5, 3, 4, 5, 5], [5, 3, 3, 4, 2, 2, 1, 2, 3, 4, 5, 5, 5, 3, 1, 1], [1, 1, 5, 5, 6, 6, 5, 5, 4, 4, 3, 3, 2, 2, 1, 1], [3, 2, 1, 2, 3, 3, 3, 3, 2, 2, 2, 2, 3, 5, 5, 5]
  , [1, 3, 5, 3, 4, 2, 4, 2, 1, 3, 5, 3, 2, 2, 1, 1], [5, 6, 5, 4, 3, 1, 1, 1, 5, 6, 5, 4, 3, 1, 1, 1], [1, 2, 3, 4, 5, 6, 7, 8, 8, 7, 6, 5, 4, 3, 2, 1], [3, 4, 5, 5, 6, 5, 4, 3, 2, 3, 4, 3, 2, 2, 1, 1] ]

noteN :: [String]
noteN = ["do", "re", "mi", "fa", "so", "la", "ti", "do"]

semi :: [Double]
semi = [0, 2, 4, 5, 7, 9, 11, 12]

mixB, best :: Double
mixB = 0.85                                   -- ★ 前の音を見る割合
best = 2.4                                    -- ★ 植えつけた「ほどよい」意外さ

-- 数える → 確率の表 p[前の音 0〜8（0 = はじまり）][次の音 0〜7]
prob :: [[Double]]
prob = [ let { r = [ count (\(a, b) -> a == i && b == j) | j <- [1 .. 8] ]; s = sumOf r } in [ if s > 0 then mixB * (v / s) + (1 - mixB) * u else u | (v, u) <- zip r uni ] | i <- [0 .. 8] ]
  where
    prs = concat [ zip (0 : t) t | t <- book ]
    count f = i2d (length (filter f prs))
    raw = [ 1 + count (\(_, b) -> b == j) | j <- [1 .. 8 :: Int] ]
    uni = map (/ sumOf raw) raw

pOf :: Int -> Int -> Double                   -- 前の音 a のあとに b が来る確率
pOf a b = at' (at' prob a []) (b - 1) 1

surprise :: [Int] -> [Double]
surprise t = [ negate (logBase 2 (pOf a b)) | (a, b) <- zip (0 : t) t ]

makeT :: Double -> Int -> [Int]               -- 冒険度 temp で曲を作る：大きいほど、めずらしい続き方もえらぶ
makeT temp sd = withSeed (7000 + sd) (go (16 :: Int) 0)
  where
    go n a = if n <= 0 then pure [] else do
      let ws = map (** (1 / temp)) (at' prob a [])
      u <- fmap (* sumOf ws) rnd
      let k = choose 1 u ws
      fmap (k :) (go (n - 1) k)
    choose k u ws = case ws of { (v : r) | k < 8 && u >= v -> choose (k + 1) (u - v) r; _ -> k }

like :: Double -> Double -> Double            -- 模型：意外さの平均が b のとき最大の逆 U 字
like x b = exp (negate (((x - b) / 1.1) ^ (2 :: Int)))

people :: [(Double, Double)]                  -- 40 人：ほどよい所が 1 人ずつちがう
people = withSeed 703 (replicateR 40 (do { a <- randn; b <- randn; pure (best + 0.45 * a, 0.08 * b) }))

rates :: Double -> [Double]
rates x = [ clampv (like x b + e) 0 1 | (b, e) <- people ]

hill :: [(Double, Double)]                    -- 評価の平均の山
hill = [ (q, meanOf (rates q)) | q <- range' 0.8 5 0.05 ]

data World = World { com :: !Com, tunes :: [(String, [Int])], cur :: !Int, pos :: !Double, lastI :: !Int, temp :: !Double, seed :: !Int, flash :: !Double }

main :: IO ()
main = runSketch (sketch "107-07 Expectation" (startW com0))
  { skBack = col hall
  , skStart = \_ -> printSelfTest selfTest >> evaluate (sumOf (map snd hill)) >> pure (startW com0)
  , skStep = \env dt w -> runW com w (step env (f2d dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "expectation" env (scene env w) >> pure w
      k -> runW com w (onEvent env ev k w, []) }

startW :: Com -> World
startW c = World c { cAuto = True }
  [ ("A tune of the book", at' book 2 []), ("Slightly changed", [1, 1, 5, 5, 6, 8, 5, 5, 4, 4, 3, 1, 2, 2, 5, 1]), ("From the table", makeT 1.5 1), ("Random notes", withSeed 71 (replicateR 16 (fmap (+ 1) (rndInt 8)))) ]
  0 0 (-1) 1.5 1 0

tuneOf :: World -> [Int]
tuneOf w = snd (at' (tunes w) (cur w) ("", []))

step :: Env -> Double -> World -> (World, [Snd])
step _ dt w0 = (w1 { lastI = if new then ni else lastI w1, flash = (if new then 1 else flash w1) * exp (-dt / 0.26) }, [ Tone [(f, 1), (2 * f, 0.35), (3 * f, 0.15)] 0 0.5 0.01 0.55 | new ])
  where
    p = pos w0 + min 0.1 dt * 2.4
    w1 = if p >= 18 then w0 { pos = 0, lastI = -1, cur = if cAuto (com w0) then (cur w0 + 1) `mod` 4 else cur w0 } else w0 { pos = p }
    ni = floorI (pos w1)
    new = ni /= lastI w1 && ni < 16
    f = 261.6 * 2 ** (at' semi (at' (tuneOf w1) ni 1 - 1) 0 / 12)

scene :: Env -> World -> Picture
scene env w = view env (
  [ hallBg env
  , hudTitle env "Expectation: which note comes next?" "1-4 choose a tune   N make a new tune   UP DOWN adventure of the new tune   A auto   R restart   Q sound   S save"
  , panelBox (x0 - 26) (y0 - 12) (ww + 40) (h + 24) ]
  ++ [ Pictures [seg 130 1 linec x0 (yAt v) (x0 + ww) (yAt v), say s (x0 - 21) (yAt v + 5) dimc 14 L] | (v, s) <- zip [1 .. 8] noteN ]
  -- ---- いまの音から、次の音への予想を扇に（太い = 起こりやすい）
  ++ [ linePA (60 + 195 * d2f (min 1 (p * 2))) (1 + 26 * d2f p) (if v == at' t (k + 1) 0 then rose else brass) (bez (xAt k) (yAt (at' t k 1)) (xAt (k + 1)) (yAt v)) | k < 15 && ni < 16, (v, p) <- zip [1 .. 8] (at' prob (at' t k 1) []) ]
  ++ [ linePA 130 2 mist [ (xAt i, yAt v) | (i, v) <- take (k + 1) (ixs t) ] ]
  ++ [ if i <= k then glowDot (xAt i) (yAt v) (7 + 7 * d2f s + (if i == k then 4 * d2f (flash w) else 0)) (mixCol mist rose s) (if i == k then 90 else 25) else ringAt 110 1.2 dimc (xAt i) (yAt v) 13 | (i, (v, u)) <- ixs (zip t su), let s = clampv (u / 6) 0 1 ]
  -- ---- 意外さの波
  ++ [ panelBox (gx g - 26) (gy g - 6) (gw g + 40) (gh g + 12)
     , gradFill 10 (\q -> colA (217 - 186 * d2f q) (mixCol rose mist q)) (gy g) (gy g + gh g) [ (gX g q, gY g (waveAt q)) | q <- range' 0 16.6 0.05 ] ]
  ++ [ say (fmtN u 1) (xAt i) (gY g u - 6) ink 14 C | (i, u) <- take (k + 1) (ixs su) ]
  ++ [ seg 255 1.5 brass (gx g) (gY g hv) (gx g + gw g) (gY g hv), say ("surprise -log2 p [bits]   (brass line = mean " ++ fmtN hv 2 ++ ")") (gx g - 8) (gy g - 16) ink 14 L ]
  -- ---- 右：4 つの曲と、ほどよさの山
  ++ [ Pictures [ panelR 10 rx y rw 38, if on then frameR 2 brass 10 rx y rw 38 else Blank, say (show (i + 1) ++ "  " ++ nm) (rx + 14) (y + 25) (if on then ink else dimc) 15 L, say (fmtN (meanOf (surprise q)) 2 ++ " bits") (rx + rw - 14) (y + 25) (if on then rose else dimc) 14 R ]
     | (i, (nm, q)) <- ixs (tunes w), let { y = 104 + i2f i * 46; on = i == cur w } ]
  ++ [ say ("adventure of the made tune " ++ fmtN (temp w) 1) rx 310 dimc 14 L, plotAxes f "mean surprise [bits]" "Liking (synthetic ratings, 40 raters)" [1, 2, 3, 4, 5] [0, 0.5, 1], drawCurve f plum 3 hill ]
  ++ concat [ [ dotA 90 dimc (gX f m + d2f (v * 97 - i2d (floorI (v * 97)) - 0.5) * 12) (gY f v) 4 | i == cur w, v <- rates m ]
              ++ [ glowDot (gX f m) (gY f r) (if i == cur w then 8 else 5) (if i == cur w then rose else brass) 40, say (show (i + 1)) (gX f m) (gY f r - 14) ink 14 C ] | (i, (_, q)) <- ixs (tunes w), let { m = meanOf (surprise q); r = meanOf (rates m) } ]
  ++ [ sayBox "The shape of this hill is the model of this sketch. The best point differs from rater to rater, so the mean hill is low and flat. Whether real listeners show the same shape: studies do not agree." rx (gy f + gh f + 64) rw dimc
     , say "wide band = likely next note;  rose = the note that really came" (x0 - 8) (y0 - 19) dimc 14 L, soundBadge env (com w), autoBadge env (com w), drawSelfTest env ])
  where
    t = tuneOf w
    su = surprise t
    hv = meanOf su
    ni = floorI (pos w)
    k = min ni 15
    (x0, ww, y0, h) = (60, envW env * 0.62, 118, envH env * 0.38)
    xAt i = x0 + ww / 16.6 * (i2f i + 0.6)
    yAt v = y0 + h - 24 - i2f (v - 1) / 7 * (h - 48)
    bez xa ya xb yb = [ (xa * a + (xa + dx) * b + (xb - dx) * c + xb * d, ya * (a + b) + yb * (c + d)) | i <- [0 .. 14 :: Int], let { s = i2f i / 14; q = 1 - s; a = q * q * q; b = 3 * q * q * s; c = 3 * q * s * s; d = s * s * s; dx = ww / 16.6 / 2 } ]
    g = G { gx = x0, gy = y0 + h + 48, gw = ww, gh = envH env * 0.25, gx0 = 0, gx1 = 16.6, gy0 = 0, gy1 = 7 }
    waveAt q = sumOf [ u * exp (negate (((q - (i2d i + 0.6)) / 0.36) ^ (2 :: Int))) | (i, u) <- take (k + 1) (ixs su), abs (q - i2d i - 0.6) < 2.2 ]
    rx = x0 + ww + 50
    rw = envW env - rx - 34
    f = G { gx = rx + 6, gy = 350, gw = rw - 12, gh = envH env * 0.24, gx0 = 0.8, gx1 = 5, gy0 = 0, gy1 = 1.08 }

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w = case k of
  Ch 'q' -> w { com = toggleSound c }
  Ch 'a' -> w { com = c { cAuto = not (cAuto c) } }
  Ch 'r' -> startW c
  Ch 'n' -> remake (seed w + 1) (temp w)
  ArrU -> remake (seed w) (clampv (temp w + 0.5) 0.5 8)
  ArrD -> remake (seed w) (clampv (temp w - 0.5) 0.5 8)
  _ | d >= 1 && d <= 4 -> play (d - 1) manual
  _ -> case clickOf env ev of { Just _ -> w { com = firstClick c }; Nothing -> w }
  where
    c = com w
    d = digitOf k
    manual = w { com = c { cAuto = False } }
    play i q = q { cur = i, pos = 0, lastI = -1 }
    remake sd tp = play 2 manual { seed = sd, temp = tp, tunes = modifyAt 2 (\(nm, _) -> (nm, makeT tp sd)) (tunes w) }

-- ---------- やってみよう ----------
-- 1. 1 と 4 をくらべよう。波が高くなるのは、どんな続き方のとき？
-- 2. ↑ で冒険度を上げて N を押すと、意外さの平均はどう変わる？ あなたが「ほどよい」と感じる冒険度は？
-- 3. ★ book に自分の好きな続き方の曲を足すと、意外さが下がる音がある。なじみは「覚えた曲集」で決まる
-- 4. ほどよさの山は模型。友だちと好きな曲をくらべて、本当に山になるか話し合おう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("前の音がどれでも（はじまりも）、次の音の確率の合計は 1 で、0 の確率はない", length prob == 9 && all (\r -> near (sumOf r) 1 1e-12 && all (> 0) r) prob)
  , ("意外さの合計 = −log₂（確率を全部かけたもの）（" ++ fmtN total 1 ++ " ビット）", near (2 ** (-total) / prod) 1 1e-9 && prod < 1e-6)
  , ("「ド → ド」の確率は、手で数えた割合の 0.85 倍 + 0.15 ×（ドの割合）", near (pOf 1 1) (0.85 * (c / n) + 0.15 * u / (128 + 8)) 1e-12 && c > 3)
  , ("同じ音を並べかえると、曲集の曲より意外になる（" ++ fmtN inB 2 ++ " → " ++ fmtN (meanOf sh) 2 ++ " ビット）", meanOf sh > inB + 0.3)
  , ("冒険度を上げて作った曲ほど、平均の意外さが大きい（" ++ joinWith " < " (map (`fmtN` 1) avs) ++ "）", and (zipWith (\a b -> a + 0.2 < b) avs (drop 1 avs)))
  , ("同じ種なら同じ曲、ちがう種ならちがう曲", makeT 1.5 5 == makeT 1.5 5 && makeT 1.5 5 /= makeT 1.5 6)
  , ("植えつけた「ほどよさ」：評価の平均は 2.4 ビットのあたりで高く、0.8 と 5 では低い", r 2.4 > r 0.8 + 0.2 && r 2.4 > r 5 + 0.2) ]
  where
    t1 = at' book 1 []
    total = sumOf (surprise t1)
    prod = foldl' (*) 1 (zipWith pOf (0 : t1) t1)
    after1 = [ b | t <- book, (a, b) <- zip t (drop 1 t), a == 1 ]
    n = i2d (length after1)
    c = i2d (length (filter (== 1) after1))
    u = 1 + i2d (length (filter (== 1) (concat book)))
    inB = meanOf (map (meanOf . surprise) book)
    sh = withSeed 9 (fmap concat (mapM (\b -> replicateR 20 (fmap (meanOf . surprise . V.toList) (shuffle 15 (V.fromList b)))) book))
    shuffle i v = if i <= 0 then pure v else do { j <- rndInt (i + 1); shuffle (i - 1) (v V.// [(i, v V.! j), (j, v V.! i)]) }
    avs = [ sumOf [ meanOf (surprise (makeT tp (100 + k))) | k <- [0 .. 59] ] / 60 | tp <- [0.5, 1.5, 6] ]
    r x = meanOf (rates x)

-- ==================================================
-- ここから下は「音の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（夜のホール：なすび色の暗がり、真ちゅう、ばら色、うすい霧の色）
type RGB = (Float, Float, Float)

hall, ink, brass, rose, mist, plum, okc, badc, dimc, panelc, linec :: RGB
hall = (22, 13, 27)                           -- 背景（なすび色の暗がり）
ink = (246, 237, 226)                         -- 文字（オフホワイト）
brass = (224, 180, 100)
rose = (236, 126, 152)
mist = (160, 194, 214)
plum = (150, 104, 172)
okc = (150, 212, 172)
badc = (255, 96, 96)
dimc = (180, 164, 184)
panelc = (36, 23, 43)
linec = (84, 62, 92)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)
  where c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

mixCol :: RGB -> RGB -> Double -> RGB         -- 2 つの色のあいだ（t は 0〜1）
mixCol (a, b, c) (d, e, f) t = (m a d, m b e, m c f)
  where m p q = p + (q - p) * d2f (clampv t 0 1)

clampv :: Double -> Double -> Double -> Double   -- はさむ（NaN なら a に戻す）
clampv v a b = if isNaN v || v < a then a else if v > b then b else v

clampI :: Int -> Int -> Int -> Int
clampI v a b = max a (min b v)

sumOf :: [Double] -> Double                   -- 左から順に足す
sumOf = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

maxOf :: [Double] -> Double                   -- 最大（空なら 0）
maxOf xs = case xs of { [] -> 0; (y : ys) -> foldl' max y ys }

minOf :: [Double] -> Double                   -- 最小（空なら 0）
minOf = negate . maxOf . map negate

argMax :: [Double] -> Int                     -- 最大の番号（同点なら小さい番号。空なら 0）
argMax xs = case ixs xs of { [] -> 0; (y : ys) -> fst (foldl' (\p q -> if snd q > snd p then q else p) y ys) }

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

d2f :: Double -> Float                        -- 描くときの Float（NaN と ∞ は 0）
d2f v = if isFin v then realToFrac v else 0

f2d :: Float -> Double
f2d = realToFrac

i2f :: Int -> Float
i2f = fromIntegral

i2d :: Int -> Double
i2d = fromIntegral

jsRound :: Double -> Int                      -- 四捨五入（.5 は大きいほうへ。Haskell の round は偶数へ丸めるので使わない）
jsRound v = floorI (v + 0.5)

floorI :: Double -> Int
floorI v = if isFin v then floor v else 0

at' :: [a] -> Int -> a -> a                   -- リストの i 番目（なければ d）
at' xs i d = if i < 0 then d else fromMaybe d (listToMaybe (drop i xs))

ixs :: [a] -> [(Int, a)]                      -- 番号をつける
ixs = zip [0 ..]

modifyAt :: Int -> (a -> a) -> [a] -> [a]     -- i 番目だけ変える
modifyAt i f xs = [ if k == i then f x else x | (k, x) <- ixs xs ]

lastN :: Int -> [a] -> [a]                    -- うしろの n 個
lastN n xs = drop (length xs - n) xs

range' :: Double -> Double -> Double -> [Double]  -- a から b まで h ずつ（端もふくむ）
range' a b h = [ a + h * i2d i | i <- [0 .. floorI ((b - a) / h + 1e-6)] ]

ease :: Double -> Double -> Double            -- 時定数 tc 秒で目標へ近づくときの、dt 秒ぶんの割合
ease dt tc = 1 - exp (-dt / tc)

fmtN :: Double -> Int -> String               -- 小数 d 桁で書く
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "-" else "") ++ digits
  where
    n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer
    s = show n
    padded = replicate (d + 1 - length s) '0' ++ s
    (ip, fp) = splitAt (length padded - d) padded
    digits = if d > 0 then ip ++ "." ++ fp else ip

joinWith :: String -> [String] -> String
joinWith sep xs = case xs of
  [] -> ""
  (x : rest) -> x ++ concatMap (sep ++) rest

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env ps = Translate (negate (envW env) / 2) (envH env / 2) (Scale 1 (-1) (Pictures ps))

nowS :: Env -> Double                         -- 起動してからの時刻 [秒]
nowS = f2d . envTime

-- 押されたキー（文字は小文字にそろえる）
data Btn = Ch Char | ArrL | ArrR | ArrU | ArrD | Spc | NoBtn deriving Eq

keyOf :: Event -> Btn
keyOf ev = case ev of
  EventKey (Char c) Down _ _ -> Ch (if c >= 'A' && c <= 'Z' then toEnum (fromEnum c + 32) else c)
  EventKey (SpecialKey k) Down _ _ -> case k of
    KeyLeft -> ArrL
    KeyRight -> ArrR
    KeyUp -> ArrU
    KeyDown -> ArrD
    KeySpace -> Spc
    _ -> NoBtn
  _ -> NoBtn

digitOf :: Btn -> Int                         -- 数字キー（ちがえば 0）
digitOf b = case b of { Ch c | c >= '1' && c <= '9' -> fromEnum c - 48; _ -> 0 }

clickOf :: Env -> Event -> Maybe (Float, Float)   -- 左ボタンを押した位置（p5.js の mouseX, mouseY）
clickOf env ev = case ev of
  EventKey (MouseButton LeftButton) Down _ p -> Just (mouseXY env p)
  _ -> Nothing

mouseXY :: Env -> (Float, Float) -> (Float, Float)
mouseXY env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

frameDt :: Float -> Double                    -- 1 コマの時間 [秒]（長くても 0.1）
frameDt dt = f2d (min 0.1 dt)

-- 舞台のあかりのような、まるくやわらかい背景
hallBg :: Env -> Picture
hallBg env = if envW env == 1280 && envH env == 800 then bg1280 else glowBg (envW env) (envH env)

bg1280 :: Picture                             -- ふつうの大きさのときは 1 回だけ作って使いまわす
bg1280 = glowBg 1280 800

glowBg :: Float -> Float -> Picture
glowBg w h = Translate (w / 2) (h * 1.05) (Pictures [ Color (col (tone ((i2d k + 0.5) / 48))) (disc (r1 * i2f (k + 1) / 48)) | k <- [47, 46 .. 0 :: Int] ])
  where r1 = max w h * 0.85
        tone t = if t < 0.5 then mixCol hall (at2 (t * 2)) (0.42 - 0.17 * t * 2) else mixCol hall (62, 32, 66) (0.25 * (2 - 2 * t))
        at2 = mixCol (112, 52, 86) (62, 32, 66)

-- 画面の文字は ASCII だけ
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '−' -> "-"
          '∞' -> "inf"
          _ -> if c >= ' ' && c <= '~' then [c] else "?"

-- 文字の幅（gloss の線の文字の、1 文字ごとの幅の表から。空白から ~ まで）
textW :: String -> Float -> Float
textW s size = i2f (sum [ glyphW U.! (fromEnum c - 32) | c <- asciiText s ]) * size / 100

glyphW :: U.Vector Int
glyphW = U.fromList
  [ 104, 26, 51, 79, 76, 96, 101, 13, 47, 47, 59, 97, 26, 100, 26, 82, 77, 66, 77, 77, 80, 77, 73, 77, 77, 74, 26, 26, 81, 97, 81, 73, 74, 80, 83, 84, 85, 78, 78, 89, 89, 21, 59, 79, 71, 97, 88, 88
  , 85, 88, 82, 80, 71, 89, 81, 100, 72, 79, 73, 46, 78, 46, 90, 104, 83, 66, 70, 68, 70, 68, 38, 70, 71, 28, 36, 62, 19, 123, 70, 71, 70, 70, 49, 62, 39, 71, 60, 80, 56, 66, 61, 41, 23, 41, 91 ]

data Align = L | C | R deriving Eq

-- 文字を書く（y は文字の下の線）。大きさは 14 より小さくしない
say :: String -> Float -> Float -> RGB -> Float -> Align -> Picture
say s x y c sz al = sayFit s x y c sz al 1e9

-- 幅が wMax をこえるときは、横に縮めて書く
sayFit :: String -> Float -> Float -> RGB -> Float -> Align -> Float -> Picture
sayFit s x y c sz0 al wMax =
  let sz = max 14 sz0
      w0 = textW s sz
      k = if w0 > wMax then wMax / w0 else 1
      x' = case al of { L -> x; C -> x - w0 * k / 2; R -> x - w0 * k }
  in Translate x' y (Scale k (-1) (A.label 0 0 sz (col c) (asciiText s)))

-- 幅 w で折り返して書く
sayBox :: String -> Float -> Float -> Float -> RGB -> Picture
sayBox s x y w c = Pictures [ say ln x (y + i2f i * 21) c 14 L | (i, ln) <- ixs (concatMap (wrapText w 14) (lines s)) ]

wrapText :: Float -> Float -> String -> [String]   -- 単語の切れ目で折り返す（空白 2 つは大きな切れ目）
wrapText w size s = go "" (words' s)
  where
    words' str = case break (== ' ') str of
      ("", "") -> []
      (wd, rest) -> let (sp, r) = span (== ' ') rest in (wd, sp) : words' r
    go cur [] = [ cur | not (null cur) ]
    go cur ((wd, sp) : ts)
      | null cur || textW (cur ++ wd) size <= w = go (cur ++ wd ++ sp) ts
      | otherwise = cur : go (wd ++ sp) ts

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ sayFit t 30 38 ink 21 L (envW env - 60), sayFit s 30 64 dimc 14 L (envW env - 60) ]

box, panelBox :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の、角のまるいパネル
box x y w h = panelR 6 x y w h
panelBox x y w h = panelR 14 x y w h

panelR :: Float -> Float -> Float -> Float -> Float -> Picture
panelR r x y w h = Pictures [Color (colA 215 panelc) (Polygon ps), Color (col linec) (poly ps)]
  where ps = roundPts r x y w h

roundPts :: Float -> Float -> Float -> Float -> Float -> [(Float, Float)]
roundPts r0 x y w h = [ (cx + r * cos a, cy + r * sin a)
    | (cx, cy, q) <- [(x + w - r, y + h - r, 0), (x + r, y + h - r, 1), (x + r, y + r, 2), (x + w - r, y + r, 3)], k <- [0 .. 5 :: Int], let a = (q + i2f k / 5) * pi / 2 ]
  where r = max 0 (min r0 (min w h / 2))

roundA :: Float -> RGB -> Float -> Float -> Float -> Float -> Float -> Picture   -- 透明度 a、角の半径 r
roundA a c r x y w h = Color (colA a c) (Polygon (roundPts r x y w h))

frameR :: Float -> RGB -> Float -> Float -> Float -> Float -> Float -> Picture   -- 太さ wt の、角のまるい枠
frameR wt c r x y w h = lineP wt c (let ps = roundPts r x y w h in ps ++ take 1 ps)

boxA :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture     -- 透明度 a、左上が (x, y) の長方形
boxA a c x y w h = Color (colA a c) (rect (x + w / 2) (y + h / 2) w h)

dotA :: Float -> RGB -> Float -> Float -> Float -> Picture              -- 直径 d の円
dotA a c x y d = Translate x y (Color (colA a c) (disc (max 0 d / 2)))

ringAt :: Float -> Float -> RGB -> Float -> Float -> Float -> Picture   -- 透明度 a、太さ wt、直径 d の輪
ringAt a wt c x y d = Translate x y (Color (colA a c) (ring (max 0 d / 2) wt))

glowDot :: Float -> Float -> Float -> RGB -> Float -> Picture           -- ぼんやり光る点（半径 r、光の強さ a）
glowDot x y r c a = Pictures ([ dotA (a / k) c x y (r * (2 + k * 1.1)) | k <- [3, 2, 1] ] ++ [dotA 255 c x y (2 * r)])

lineP :: Float -> RGB -> [(Float, Float)] -> Picture                    -- 折れ線（太さ 1.2 以下は細い線）
lineP = linePA 255

linePA :: Float -> Float -> RGB -> [(Float, Float)] -> Picture
linePA a wt c pts = case pts of
  (_ : _ : _) -> Color (colA a c) (if wt <= 1.2 then Line pts else thickPath wt pts)
  _ -> Blank

seg :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture   -- 透明度 a、太さ wt の線分
seg a wt c x1 y1 x2 y2 = linePA a wt c [(x1, y1), (x2, y2)]

dashSeg :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture  -- 点線
dashSeg a wt c x1 y1 x2 y2 =
  let l = sqrt ((x2 - x1) ^ (2 :: Int) + (y2 - y1) ^ (2 :: Int))
      p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)
  in if not (l > 0) then Blank else Pictures [ linePA a wt c [p s, p (min l (s + 5))] | s <- takeWhile (< l) (iterate (+ 10) 0) ]

fanA :: Float -> RGB -> (Float, Float) -> [(Float, Float)] -> Picture   -- 中心 p から見た形を、三角形に分けて塗る（へこんだ形でもよい）
fanA a c p qs = Color (colA a c) (Pictures (zipWith (\u v -> Polygon [p, u, v]) qs (drop 1 qs)))

hbar :: Float -> Float -> Float -> Float -> Double -> RGB -> Picture    -- 横の棒（0〜1）
hbar x y w h frac c = Pictures [roundA 255 linec (h / 2) x y w h, roundA 255 c (h / 2) x y (max h (w * d2f (clampv frac 0 1))) h]

-- 上の線 ps（左から右）と、下の線 y = yb のあいだを、上 ya から下 yb への色の変化で塗る（n 段の横じま）
gradFill :: Int -> (Double -> Color) -> Float -> Float -> [(Float, Float)] -> Picture
gradFill n tone ya yb ps = Pictures [ Color (tone ((i2d k + 0.5) / i2d n)) (Pictures (band (ya + dh * i2f k) (ya + dh * i2f (k + 1)))) | k <- [0 .. n - 1] ]
  where
    dh = (yb - ya) / i2f n
    band t b = go Nothing (zip ps (drop 1 ps))
      where
        up v = if v < t then t else if v > b then b else v
        flush run = case run of { Just (x0, x1) -> [Polygon [(x0, t), (x1, t), (x1, b), (x0, b)]]; Nothing -> [] }
        go run [] = flush run
        go run (((x1, y1), (x2, y2)) : r)
          | u1 <= t && u2 <= t = go (case run of { Just (x0, _) -> Just (x0, x2); Nothing -> Just (x1, x2) }) r
          | u1 >= b && u2 >= b = flush run ++ go Nothing r
          | otherwise = flush run ++ Polygon [(x1, u1), (x2, u2), (x2, b), (x1, b)] : go Nothing r
          where { u1 = up y1; u2 = up y2 }

-- 円 (cx, cy, r) の中の、中心から外への色の変化（n 枚の輪）
radial :: Int -> (Double -> Color) -> Float -> Float -> Float -> Picture
radial n tone cx cy r = Translate cx cy (Pictures [ Color (tone ((i2d k + 0.5) / i2d n)) (let w = r / i2f n in ThickCircle (w * (i2f k + 0.5)) w) | k <- [0 .. n - 1] ])

-- ---- 共通のキーと、音の入り切り
data Com = Com { cAuto, cOn, cUsed, cQuit :: !Bool }     -- 自動デモ中か、音が入っているか、音を 1 度でも入れたか

com0 :: Com
com0 = Com True False False False

firstClick :: Com -> Com                      -- 最初のクリックで音が入る
firstClick c = if cUsed c then c else c { cOn = True, cUsed = True }

toggleSound :: Com -> Com
toggleSound c = c { cOn = not (cOn c), cUsed = True }

soundBadge :: Env -> Com -> Picture
soundBadge env c = say (if cOn c then "Sound: on (Q: off)" else if cUsed c then "Sound: off (Q: on)" else "Sound: off (click or Q: on; start with a low volume)") 30 (envH env - 14) (if cOn c then brass else dimc) 14 L

autoBadge :: Env -> Com -> Picture
autoBadge env c = say (if cAuto c then "Auto demo (A: stop)" else "Manual (A: back to auto)") (envW env - 234) (envH env - 14) (if cAuto c then rose else dimc) 14 R
-- ---- 種つきの乱数（mulberry32。同じ種なら毎回同じ列 → 同じ結果をくり返せる）
newtype Rng = Rng Word32

-- 乱数を順に引く計算（p5.js 版で rnd() を呼ぶ順をそのまま書ける）
newtype Rand a = Rand { runRand :: Rng -> (a, Rng) }

instance Functor Rand where
  fmap f (Rand g) = Rand (\s -> case g s of (a, !s') -> (f a, s'))
instance Applicative Rand where
  pure a = Rand (\s -> (a, s))
  Rand f <*> Rand g = Rand (\s -> case f s of (h, !s1) -> case g s1 of (a, !s2) -> (h a, s2))
instance Monad Rand where
  Rand g >>= k = Rand (\s -> case g s of (a, !s1) -> runRand (k a) s1)

rngOf :: Int -> Rng                           -- 種 s の列（0 なら 1）
rngOf s = let w = fromIntegral s :: Word32 in Rng (if w == 0 then 1 else w)

withSeed :: Int -> Rand a -> a                -- 種 s から始めて、結果だけ
withSeed s m = fst (runRand m (rngOf s))

rndOut :: Word32 -> Double                    -- 列の中の位置 a の乱数
rndOut a =
  let t1 = (a `xor` (a `shiftR` 15)) * (a .|. 1)
      t2 = t1 `xor` (t1 + (t1 `xor` (t1 `shiftR` 7)) * (t1 .|. 61))
  in fromIntegral (t2 `xor` (t2 `shiftR` 14)) / 4294967296

rnd :: Rand Double                            -- 0〜1 の一様乱数
rnd = Rand (\(Rng s) -> let { !a = s + 0x6d2b79f5; !v = rndOut a } in (v, Rng a))

rndInt :: Int -> Rand Int                     -- 0〜n−1 の整数
rndInt n = fmap (\u -> min (n - 1) (floorI (u * i2d n))) rnd

randn :: Rand Double                          -- 標準正規分布（ボックス–ミュラー法）
randn = do
  a <- rnd
  b <- rnd
  let !v = sqrt (-2 * log (1 - a)) * cos (2 * pi * b)
  pure v

rndVec, randnVec :: Int -> Rand (U.Vector Double)  -- rnd、randn を n 回くり返したのと同じ（位置が決まった数だけ進むので、まとめて作れる）
rndVec n = Rand (\(Rng s) -> let !v = U.generate n (\i -> rndOut (s + (fromIntegral i + 1) * 0x6d2b79f5)) in (v, Rng (s + fromIntegral n * 0x6d2b79f5)))
randnVec n = Rand (\(Rng s) ->
  let one i = let k = 2 * fromIntegral i
              in sqrt (-2 * log (1 - rndOut (s + (k + 1) * 0x6d2b79f5))) * cos (2 * pi * rndOut (s + (k + 2) * 0x6d2b79f5))
      !v = U.generate n one
  in (v, Rng (s + 2 * fromIntegral n * 0x6d2b79f5)))

replicateR :: Int -> Rand a -> Rand [a]       -- n 回くり返して結果を順に集める
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }
-- ---- 統計の小さな道具
type Sig = U.Vector Double                    -- 波（数の列）

rmsOf :: Sig -> Double
rmsOf a = if U.null a then 0 else sqrt (U.foldl' (\s v -> s + v * v) 0 a / i2d (U.length a))

varOf :: [Double] -> Double                   -- 分散（n で割る）
varOf a = let m = meanOf a in if null a then 0 else sumOf [ (v - m) * (v - m) | v <- a ] / i2d (length a)

corrOf :: [Double] -> [Double] -> Double      -- 相関係数（−1〜1）
corrOf a b =
  let (ma, mb) = (meanOf a, meanOf b)
      (sab, saa, sbb) = foldl' (\(!p, !q, !r) (u, v) -> let { x = u - ma; y = v - mb } in (p + x * y, q + x * x, r + y * y)) (0, 0, 0) (zip a b)
  in if saa > 0 && sbb > 0 then sab / sqrt (saa * sbb) else 0

intHash :: Sig -> Word32                      -- 値を 1e-6 に丸めた整数の列のハッシュ（FNV-1a 32 ビット）。同じ中身なら同じ数
intHash = U.foldl' one 0x811c9dc5
  where one h v = let q = fromIntegral (jsRound (v * 1e6)) :: Word32
                  in foldl' (\g k -> (g `xor` ((q `shiftR` (8 * k)) .&. 255)) * 16777619) h [0 .. 3]
-- ---- グラフの道具：左上 (gx, gy)、幅 gw、高さ gh、x の範囲 gx0〜gx1、y の範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX, gY :: G -> Double -> Float
gX g v = gx g + d2f (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g
gY g v = gy g + gh g - d2f (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture   -- 枠、目盛り、横と縦の名前
plotAxes g xl yl xt yt = Pictures (
  [ box (gx g) (gy g) (gw g) (gh g) ]
  ++ [ say (tick v) (gX g v) (gy g + gh g + 18) dimc 14 C | v <- xt ]
  ++ [ say (tick v) (gx g - 5) (gY g v + 5) dimc 14 R | v <- yt ]
  ++ [ say xl (gx g + gw g) (gy g + gh g + 37) ink 14 R, sayFit yl (gx g) (gy g - 9) ink 14 L (gw g + 24) ])
  where tick v = fromMaybe (fmtN v 2) (listToMaybe [ fmtN v d | d <- [0, 1, 2], abs (v * 10 ^ d - i2d (jsRound (v * 10 ^ d))) < 1e-6 ])

drawCurve :: G -> RGB -> Float -> [(Double, Double)] -> Picture
drawCurve = drawCurveA 255

drawCurveA :: Float -> G -> RGB -> Float -> [(Double, Double)] -> Picture
drawCurveA a g c sw ps = linePA a sw c [ (gX g x, gY g y) | (x, y) <- ps, isFin y ]
-- ---- 音の道具：波を計算して、一時フォルダーの WAV に書いてから鳴らす（Art.Sound の再生コマンドを使う）。全体の音量は小さめ
-- Buf 波・標本化周波数・音量・何秒後か　　Tone 成分・何秒後か・長さ・立ち上がり・音量
-- Bank 成分・いまの時刻・長さ・音量：鳴りつづける音の 1 かけら（かけらを順に鳴らす）　　Loop 波・標本化周波数・いまの時刻・長さ・音量：くり返す波の 1 かけら
data Snd = Buf Sig Double Double Double
         | Tone [(Double, Double)] Double Double Double Double
         | Bank [(Double, Double)] Double Double Double
         | Loop Sig Double Double Double Double

master :: Double                              -- ★ 全体の音量（0.1 以下にしておく）
master = 0.08

fadeC :: Double                               -- 鳴りつづける音のかけらの、はじめと終わりの、なめらかな部分 [秒]
fadeC = 0.06

sndCount :: IORef Int                         -- WAV は 48 個を順番に使いまわす（ファイルがふえつづけないように）
sndCount = unsafePerformIO (newIORef 0)
{-# NOINLINE sndCount #-}

-- 音が入っているときだけ鳴らす（自動テスト中は何もしない）。1 回に渡された音は、時刻のずれもふくめて 1 つの波にまぜてから鳴らす
playAll :: Com -> [Snd] -> IO ()
playAll c ss = unless (isTestMode || not (cOn c) || null ss) (playMix ss)

wakeSound :: Com -> Com -> IO ()              -- 音が入ったとき：無音を 1 つ鳴らして、一時フォルダーを用意する
wakeSound a b = when (cOn b && not (cOn a)) (playTone 22050 0 0.01 Sine)

runW :: (w -> Com) -> w -> (w, [Snd]) -> IO w  -- 新しい世界と、鳴らす音の一覧を受け取って、音を鳴らす
runW com old (w, ss) = w `seq` (wakeSound (com old) (com w) >> playAll (com w) ss >> pure w)

playMix :: [Snd] -> IO ()
playMix ss = do
  k <- atomicModifyIORef' sndCount (\n -> ((n + 1) `mod` 48, n + 1))
  tmp <- fmap (fromMaybe "/tmp") (lookupEnv "TMPDIR")
  -- playTone は「波形_周波数_音量_長さ.wav」があればそれを鳴らすので、同じ名前で自分の波を置く。
  -- 22050 Hz の正弦波は 22050 Hz の標本化では無音なので、置けなかったときも変な音は出ない
  let vk = i2f k / 100
      q v = show (round (v * 100 :: Float) :: Int)
      path = tmp ++ "/haskell-art-sound/Sine_" ++ q 22050 ++ "_" ++ q vk ++ "_" ++ q 0.01 ++ ".wav"
      put n = do                              -- 一時フォルダーがまだないときは、少し待ってやりなおす
        r <- try (BL.writeFile path (BB.toLazyByteString (mixWav ss))) :: IO (Either SomeException ())
        case r of { Left _ | n > (0 :: Int) -> threadDelay 60000 >> put (n - 1); _ -> pure () }
  _ <- forkIO (put 5 >> playTone 22050 vk 0.01 Sine)
  pure ()

mixWav :: [Snd] -> BB.Builder                 -- まぜる（標本化周波数は、はじめの音のものにそろえる。ちがうときは近い点を使う）
mixWav ss = case map render ss of
  [] -> mempty
  rs@((_, fs, _, _) : _) ->
    let ones = [ (U.length x, x, r / fs, vol, floorI (late * fs)) | (x, r, vol, late) <- rs ]
        n = foldl' max 0 [ d + floorI (i2d l / st) | (l, _, st, _, d) <- ones ]
        get l x st i = let j = if st == 1 then i else floorI (i2d i * st) in if j >= 0 && j < l then U.unsafeIndex x j else 0
        y = U.generate n (\i -> sumOf [ vol * get l x st (i - d) | (l, x, st, vol, d) <- ones ])
        top = U.foldl' (\a v -> max a (abs v)) 1.2 y     -- 大きくなりすぎるときは、割れないように全体を小さくする
    in wavOf (U.map (* (1.2 / top)) y) fs

render :: Snd -> (Sig, Double, Double, Double)   -- (波, 標本化周波数, 音量, 何秒後か)
render s = case s of
  Buf x fs vol late -> (x, fs, min 0.8 vol, late)
  Tone ps late dur atk vol ->                 -- atk 秒で立ち上がり、ゆっくり半分へ、最後は 0 へ
    let n = floorI (22050 * (dur * 1.4 + 0.1))
        tot = sumOf (map snd ps)
        t1 = max atk (dur * 0.8)
        body t = if t < atk then t / atk else 0.5 + 0.5 * exp ((atk - t) / (dur * 0.3))
        env t = if t < t1 then body t else body t1 * exp ((t1 - t) / (dur * 0.06 + 0.01))
        qs = U.fromList [ (2 * pi * f / 22050, a / tot) | (f, a) <- ps, f <= 9000 ]
    in (U.generate n (\i -> env (i2d i / 22050) * mixAt qs (i2d i)), 22050, if tot > 0 then min 0.6 vol else 0, late)
  Bank ps now len vol ->
    let n = floorI (22050 * (len + fadeC))
        tot = sumOf (map snd ps)
        qs = U.fromList [ (2 * pi * f / 22050, a / tot) | (f, a) <- ps, f <= 9000 ]
        i0 = i2d (floorI (now * 22050))       -- 時刻にそろえた位相なので、うなりの続きが次のかけらにつながる
    in (U.generate n (\i -> seam n 22050 i * mixAt qs (i0 + i2d i)), 22050, if tot > 0 then min 0.6 vol else 0, 0)
  Loop x fs now len vol ->
    let { n = floorI (fs * (len + fadeC)); m = max 1 (U.length x); i0 = floorI (now * fs) } in (U.generate n (\i -> if U.null x then 0 else seam n fs i * x U.! ((i0 + i) `mod` m)), fs, min 0.8 vol, 0)
  where
    mixAt qs i = U.foldl' (\q (w, a) -> q + a * sin (w * i)) 0 qs
    seam n fs i = clampv (min (i2d i) (i2d (n - 1 - i)) / (fadeC * fs)) 0 1

wavOf :: Sig -> Double -> BB.Builder          -- 16 ビット・モノラルの WAV
wavOf x fs = mconcat
  [ BB.string7 "RIFF", w32 (36 + bytes), BB.string7 "WAVEfmt ", w32 16, BB.word16LE 1, BB.word16LE 1, w32 rate, w32 (rate * 2), BB.word16LE 2, BB.word16LE 16
  , BB.string7 "data", w32 bytes, U.foldr (\v r -> BB.int16LE (fromIntegral (jsRound (32000 * soft (v * master)))) <> r) mempty x ]
  where
    rate = floorI fs
    bytes = 2 * U.length x
    w32 = BB.word32LE . fromIntegral
    soft v = clampv v (-0.1) 0.1
-- ---- 自己テストの道具
near :: Double -> Double -> Double -> Bool
near a b tol = isFin a && abs (a - b) <= tol

printSelfTest :: [(String, Bool)] -> IO ()    -- 結果を端末に出す（自動テスト中は、失敗した項目とまとめだけ）
printSelfTest rs = do
  hSetEncoding stdout utf8
  quiet <- lookupEnv "ART_TEST"
  mapM_ (\(nm, ok) -> putStrLn ((if ok then "OK    " else "FAIL  ") ++ nm)) (if quiet == Nothing then rs else filter (not . snd) rs)
  putStrLn (selfTestLine rs)

selfTestLine :: [(String, Bool)] -> String
selfTestLine rs = "Self-test " ++ (if all snd rs then "OK " else "NG ") ++ show (length (filter snd rs)) ++ " / " ++ show (length rs)

drawSelfTest :: Env -> Picture
drawSelfTest env = say (selfTestLine selfTest) (envW env - 24) (envH env - 14) (if all snd selfTest then okc else badc) 14 R
