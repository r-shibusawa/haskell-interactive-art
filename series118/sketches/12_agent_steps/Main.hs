-- ============================================
-- 12 何手まで任せる？ ─ 1 手ずつは 95 % うまくいくしくみでも、24 手つづけて全部うまくいくのは 3 割もない。どこで人が確かめるとよい？
-- この教材で決めた模型：1 手は時間 1、成功は確率 p（1 手ずつ独立）。まちがいは、その場ではわからず、確かめたときに見つかる。確かめる手間は c で、かならず見つかる。まちがいがあれば、前の確かめの場所までもどってやり直す。
-- k 手ごとに確かめると、1 区間の時間の期待値は (k + c) ÷ p^k。短すぎると確かめてばかり、長すぎるとやり直しばかり。まん中に、ちょうどよい間隔がある。
-- ← → 確かめる間隔 k　↑↓ 1 手の成功率 p　Z X 確かめる手間 c　B いちばんよい k に　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Exception (evaluate)
import Control.Monad (foldM)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32, Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

steps :: Int
steps = 24                                    -- ★ 仕事の長さ（手の数）

ps :: [Double]
ps = [0.8, 0.85, 0.9, 0.93, 0.95, 0.97, 0.98, 0.99]     -- ★ 選べる成功率

data Mode = Go | Check | Back | Fin deriving Eq
data Walk = Walk { base, at, time, back :: !Int, bad :: ![Int], mode :: !Mode, wait :: !Double }     -- 前の旗、いまの場所、時間、もどった回数、まちがえた手

data World = World { auto :: !Bool, k :: !Int, ip :: !Int, c :: !Int, clock :: !Double, walk :: !Walk, done :: ![Int], rng :: !Rng }     -- done：終わった仕事の時間（新しい順）

start12 :: World
start12 = fresh (World True 24 4 2 0 startWalk [] (rngOf 1))

startWalk :: Walk
startWalk = Walk 0 0 0 0 [] Go 0

pOf :: World -> Double
pOf w = at' ps (ip w) 0.95

fresh :: World -> World
fresh w = foldl' (\u t -> t `seq` u) () ts `seq` w { done = reverse ts, walk = startWalk, rng = g }
  where (ts, g) = runRand (replicateR 40 (fmap fst (run (pOf w) (c w) (blocks steps (k w))))) (rngOf (1200 + k w * 7 + ip w * 101 + c w))

-- ---- 式の答え
costOf :: Int -> Double -> Double -> Double   -- n 手の区間を終えるまでの時間の期待値
costOf n p e = (i2d n + e) / p ** i2d n

bestK :: Double -> Double -> Double           -- (k + c) / (k·p^k) を最小にする k（小数のまま）
bestK p e = if q > 0 then (sqrt (e * e + 4 * e / q) - e) / 2 else 1 / 0
  where q = negate (log p)

blocks :: Int -> Int -> [Int]                 -- n 手を m 手ずつに切る（最後ははんぱ）
blocks n m = [ min m (n - i) | i <- [0, max 1 m .. n - 1] ]

total :: [Int] -> Double -> Double -> Double
total b p e = sumOf [ costOf n p e | n <- b ]

plan :: Int -> Double -> Double -> (Double, [Int])        -- どこで切るかを、短い仕事から順に全部調べる（動的計画法）
plan n p e = (d V.! n, go n)
  where
    d = V.generate (n + 1) (\m -> if m == 0 then 0 else fst (pickCut m))
    pickCut m = foldl' (\(v, q) i -> let u = d V.! (m - i) + costOf i p e in if u < v - 1e-12 then (u, i) else (v, q)) (1 / 0, 1) [1 .. m]
    go m = if m <= 0 then [] else let i = snd (pickCut m) in i : go (m - i)

-- ---- 1 回ぶんの仕事を、くじで進める（時間と、もどった回数）
run :: Double -> Int -> [Int] -> Rand (Int, Int)
run p e = foldM (\(t, b) n -> tries n t b (0 :: Int)) (0, 0)
  where
    tries n !t !b g
      | g >= 5000 = pure (t, b)
      | otherwise = do { ok <- allGood p n; if ok then pure (t + n + e, b) else tries n (t + n + e) (b + 1) (g + 1) }

allGood :: Double -> Int -> Rand Bool         -- n 手つづけて全部うまくいくか（とちゅうでまちがえても、n 手とも進む）
allGood p n = go n True
  where go i !ok = if i <= 0 then pure ok else do { u <- rnd; go (i - 1) (ok && u < p) }

tick :: Double -> World -> World              -- 画面の中の 1 回。0.16 秒で 1 手
tick dt w0
  | wait s > 0 = w
  | otherwise = case mode s of
      Go -> let { (u, g) = runRand rnd (rng w); s' = s { time = time s + 1, bad = [ at s | u >= pOf w ] ++ bad s, at = at s + 1, wait = 0.16 } }
            in w { rng = g, walk = if at s' >= end then s' { mode = Check, wait = 0.16 * i2d (c w) + 0.3, time = time s' + c w } else s' }
      Check | not (null (bad s)) -> w { walk = s { mode = Back, wait = 0.6, back = back s + 1 } }
            | end >= steps -> w { walk = s { base = end, mode = Fin, wait = 1.6 }, done = take 200 (time s : done w) }
            | otherwise -> w { walk = s { base = end, mode = Go, wait = 0.16 } }
      Back -> w { walk = s { bad = [], at = base s, mode = Go, wait = 0.3 } }
      Fin -> w { walk = startWalk }
  where { s = (walk w0) { wait = wait (walk w0) - dt }; w = w0 { walk = s }; end = min steps (base s + k w0) }

main :: IO ()
main = runSketch (sketch "118-12 How many steps to hand over" start12)
  { skBack = col paper
  , skStart = \_ -> printSelfTest selfTest >> evaluate start12
  , skStep = \_ dt w -> evaluate (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "agent-steps" env (scene env w) >> pure w
      q -> evaluate (onEvent q w) }

step :: Double -> World -> World
step dt w0 = tick dt w
  where
    t = clock w0 + dt
    (a, b) = at' [(24, 4), (1, 4), (5, 4), (5, 7), (13, 7), (2, 1)] (floorI (t / 9) `mod` 6) (24, 4)
    w | not (auto w0) = w0
      | a /= k w0 || b /= ip w0 = fresh w0 { clock = t, k = a, ip = b }
      | otherwise = w0 { clock = t }

scene :: Env -> World -> Picture
scene env w = view env
  [ printBg env, hudTitle env "How many steps to hand over?" "LEFT RIGHT steps between checks k   UP DOWN success p of a step   Z X effort of a check c   B best k   A auto   R restart   S save"
  , river env (30, 84, lw, h) w, side (48 + lw, 84, bw - lw - 18, h) w, autoBadge env (auto w), drawSelfTest env ]
  where { bw = envW env - 60; lw = bw * 0.6; h = envH env - 124 }

spot :: Box -> Int -> (Float, Float)          -- i 手目の飛び石の場所（3 段の、折り返す道）
spot (x, y, w, h) i = (x + 60 + (if odd r then 1 - q else q) * (w - 120), y + h * (0.27 + i2f r * 0.24) + 12 * sin (i2f i * 1.7))
  where { r = i `div` 9; q = i2f (i `mod` 9) / 8 }

waterDots :: Picture                          -- 水の網点
waterDots = halftone 240 192 1.6 15 palb (150, 178, 222)

river :: Env -> Box -> World -> Picture
river env b@(x, y, w, h) wd = Pictures (
  sheet x y w h "" : [ imgBox 240 192 waterDots (x + i * w / 3, y + 44 + j * wh / 3, w / 3, wh / 3) | i <- [0, 1, 2], j <- [0, 1, 2] ]
  ++ [clipBox x (y + 44) w wh 1 [ linePA 150 2 (255, 255, 255) (arcPts wx wy 26 8 pi (2 * pi)) | j <- [0 .. 25 :: Int], let { wx = x + d2f (fmod (i2d (j * 173) + nowS env * 18) (f2d w + 60)) - 30; wy = y + 60 + d2f (fmod (i2d (j * 97)) (max 1 (f2d h - 160))) } ]]
  ++ [ say (show steps ++ " stepping stones to carry the parcel across") (x + 16) (y + 28) ink 15 L ]
  ++ [ dashSeg 210 3 (255, 255, 255) px py qx qy | i <- rangeN steps, let { (px, py) = spot b i; (qx, qy) = spot b (i + 1) } ]
  ++ map stone [0 .. steps]
  ++ [ machineMark ax (ay + 3 - hop) 60 inkb, roundA 255 inkm 2 (ax - 14) (ay - 76 - hop) 28 17, if mode s == Fin then Blank else personMark (ex - 28) (ey - 4) 46 inko ]
  ++ (if mode s == Check then [bubble (min (x + w - 150) (max (x + 10) (ex - 70))) (ey - 96) 140 30 palo 0, say "checking..." (min (x + w - 80) (max (x + 80) ex)) (ey - 76) ink 14 C] else [])
  ++ [ say msg (x + 16) (y + h - 48) (if mode s == Back then badc else ink) 15 L, say ("time now " ++ show (time s) ++ "   went back " ++ show (back s) ++ "   flag = a check (every " ++ show (k wd) ++ " steps)") (x + 16) (y + h - 22) dimc 14 L ])
  where
    s = walk wd
    wh = h - 118
    end = min steps (base s + k wd)
    (ax, ay) = spot b (at s)
    (ex, ey) = spot b end
    hop = if mode s == Go then d2f (sin (pi * clampv (wait s / 0.16) 0 1)) * 8 else 0
    msg = case mode s of
      Back -> "a mistake was found. Back to the last flag"
      Fin -> "delivered! time " ++ show (time s)
      Check -> "the person checks (effort " ++ show (c wd) ++ ")"
      Go -> "the machine goes on. A mistake is not noticed until the flag"
    stone i = Pictures (
      [ ell 60 (60, 80, 120) (px + 2) (py + 6) 58 25, ell 255 (if told then (240, 160, 150) else if i <= base s then palo else if i <= at s then (226, 220, 204) else kami) px py 58 25, ellL 255 1.5 (if told then badc else if i <= base s then inko else (170, 160, 150)) px py 58 25 ]
      ++ (if told then [seg 255 3 badc (px - 7) (py - 5) (px + 7) (py + 5), seg 255 3 badc (px + 7) (py - 5) (px - 7) (py + 5)] else [])
      ++ (if i > 0 && (i `mod` k wd == 0 || i == steps) then [seg 255 2.5 inkm (px + 17) py (px + 17) (py - 34), polyA 255 (if i <= base s then inko else palo) [(px + 17, py - 34), (px + 17, py - 18), (px + 38, py - 26)]] else [])
      ++ [ say (if i == 0 then "start" else show i) px (py + 30) dimc 14 C | i `mod` 6 == 0 ])
      where { (px, py) = spot b i; told = i > 0 && (i - 1) `elem` bad s && (mode s == Back || mode s == Check && wait s < 0.3) }

side :: Box -> World -> Picture
side (x, y, w, h) wd = Pictures (
  [ sheet x y w h "steps between checks k, and expected time to finish", plotAxes g "steps between checks k" "" [1, 6, 12, 18, 24] [0, i2d (jsRound (top / 3)), i2d (jsRound (2 * top / 3))]
  , clipBox (gx g) (gy g) (gw g) (gh g) 6 [drawCurve g inkb 3 (zip [1 ..] e), drawCurve g (160, 178, 212) 1.5 [ (i, (i + i2d (c wd)) * i2d steps / i) | i <- map i2d [1 .. steps] ]]
  , seg 255 1.5 inko px (gy g) px (gy g + gh g), dotA 255 inko px (gY g now) 12, dotA 255 ink (gX g (i2d b + 1)) (gY g (at' e b 0)) 8, say "thin line: no mistakes" (gx g + gw g - 10) (gy g + 18) dimc 14 R ]
  ++ [ Pictures [say nm (x + 18) q (if i == 6 then ink else dimc) 14 L, say v (x + w - 18) q (if i == 3 || i == 4 then txo else ink) 15 R] | (i, (nm, v)) <- ixs rows, let q = yy + i2f i * 26 ]
  ++ [ sayBox ("The formula says k* = " ++ fmtN (bestK p (i2d (c wd))) 1 ++ ". The better the machine, the longer it can go. Steps that cannot be undone, such as send or delete, always need a check first, whatever this sum says.") (x + 18) (yy + 194) (w - 36) dimc ])
  where
    p = pOf wd
    e = [ total (blocks steps i) p (i2d (c wd)) | i <- [1 .. steps] ]
    b = argMin e
    top = max (at' e 0 0) (at' e b 0 * 3) * 1.05
    now = at' e (k wd - 1) 0
    g = G { gx = x + 48, gy = y + 56, gw = w - 68, gh = h * 0.36, gx0 = 0, gx1 = i2d steps, gy0 = 0, gy1 = top }
    px = gX g (i2d (k wd))
    yy = gy g + gh g + 62
    rows =
      [ ("success p of one step", fmtN p 2), ("all " ++ show steps ++ " steps succeed", fmtN (100 * p ** i2d steps) 0 ++ " %"), ("effort of a check c", show (c wd) ++ " steps"), ("k now", show (k wd) ++ " steps")
      , ("expected time (formula)", fmtN now 1), ("mean of " ++ show (length (done wd)) ++ " tries", fmtN (meanOf (map i2d (done wd))) 1), ("best k", show (b + 1) ++ " steps (time " ++ fmtN (at' e b 0) 1 ++ ")") ]

onEvent :: Btn -> World -> World
onEvent q w = case q of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start12
  Ch 'x' -> fresh m { c = min 8 (c w + 1) }
  Ch 'z' -> fresh m { c = max 0 (c w - 1) }
  Ch 'b' -> fresh m { k = 1 + argMin [ total (blocks steps i) (pOf w) (i2d (c w)) | i <- [1 .. steps] ] }
  ArrR -> fresh m { k = min steps (k w + 1) }
  ArrL -> fresh m { k = max 1 (k w - 1) }
  ArrU -> fresh m { ip = min (length ps - 1) (ip w + 1) }
  ArrD -> fresh m { ip = max 0 (ip w - 1) }
  _ -> w
  where m = w { auto = False }

-- ---------- やってみよう ----------
-- 1. k = 24（最後だけ確かめる）と k = 1（毎回確かめる）を、よく見くらべよう。時間はどこへ消えている？
-- 2. ↑ で成功率を 0.95 → 0.99 に。いちばんよい k は何倍になる？
-- 3. Z で確かめる手間を 0 にすると、いちばんよい k は？ 確かめやすい見せ方を作る意味を考えよう
-- 4. この模型では、確かめればかならず見つかる。見のがすことがあると、何が変わる？（13 へ）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("式 (k + c) ÷ p^k が、くじで 1.2 万回ためした平均と合う", and [ abs (m - costOf n p (i2d e)) <= 4.5 * se | ((p, n, e), (m, se)) <- zip cases tried ])
  , ("式の k* は、1 つずつ調べたいちばんよい k と、差が 1 より小さい", and [ abs (bestK p e - i2d (1 + argMin [ costOf n p e / i2d n | n <- [1 .. 199] ])) < 1 | p <- ps, e <- [0.5, 2, 6] ])
  , ("切り方を 1024 通り全部調べた答えと、順に調べた答えが同じ（11 手）", and [ near (fst (plan 11 p e)) (minimum [ total b p e | b <- cuts 11 ]) 1e-9 | (p, e) <- [(0.8, 1), (0.9, 2), (0.95, 0.5), (0.7, 4)] ])
  , ("いちばんよい切り方は、どの区間もほぼ同じ長さ（差は 1 まで）", and [ maximum b - minimum b <= 1 | p <- ps, e <- [1, 2, 5], let b = snd (plan steps p e) ])
  , ("p = 1 なら、とちゅうで確かめないのがいちばん速い", length (snd (plan steps 1 2)) == 1 && near (total [steps] 1 2) (i2d steps + 2) 1e-9)
  , ("確かめる手間が 0 なら、毎回確かめるのがいちばん速い", all (== 1) (snd (plan steps 0.95 0)))
  , ("成功率が高いほど、手間が大きいほど、間隔は長くてよい", and (zipWith (<) ks (drop 1 ks)) && bestK 0.95 4 > bestK 0.95 2)
  , ("24 手つづけて成功する割合は p の 24 乗（p = 0.95 で約 29 %）", near (i2d lucky / 20000) (0.95 ** 24) 0.015 && near (0.95 ** 24) 0.292 0.001) ]
  where
    cases = [(0.95, 5, 2), (0.9, 3, 2), (0.8, 4, 1), (0.99, 12, 3)]
    (tried, lucky) = withSeed 12 (do
      a <- mapM (\(p, n, e) -> sample p n e) cases
      l <- countR 20000 (allGood 0.95 24)
      pure (a, l))
    sample p n e = go (12000 :: Int) 0 0
      where
        go i !s !q
          | i <= 0 = let m = s / 12000 in pure (m, sqrt ((q / 12000 - m * m) / 12000))
          | otherwise = do { (t, _) <- run p e [n]; let { v = i2d t }; go (i - 1) (s + v) (q + v * v) }
    countR n act = let go i !a = if i <= 0 then pure (a :: Int) else do { ok <- act; go (i - 1) (if ok then a + 1 else a) } in go (n :: Int) 0
    cuts n = if n <= 0 then [[]] else [ i : r | i <- [1 .. n], r <- cuts (n - i) ]
    ks = [ bestK p 2 | p <- ps ]

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（二色刷り：だいだい = 人、青 = しくみ（機械）、重なり = 茶）
type RGB = (Float, Float, Float)

paper, kami, panelc, ink, inkb, inko, inkm, txo, palb, palo, palm, dimc, linec, okc, badc :: RGB
paper = (243, 237, 223)                       -- 背景の紙
kami = (254, 251, 243)                        -- 上に置く白い紙
panelc = kami
ink = (26, 34, 62)                            -- 文字
inkb = (44, 86, 164)                          -- 青のインク
inko = (238, 128, 46)                         -- だいだいのインク
inkm = (124, 74, 50)                          -- 重なりの茶
txo = (178, 80, 14)                           -- 小さな文字のだいだい
palb = (208, 220, 240)                        -- うすい青
palo = (252, 222, 190)                        -- うすいだいだい
palm = (224, 206, 190)                        -- うすい茶
dimc = (96, 92, 96)                           -- 小さい文字
linec = (218, 208, 188)
okc = (30, 110, 84)
badc = (196, 44, 40)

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

box, panelBox :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の、角のまるいパネル
box x y w h = panelR 6 x y w h
panelBox x y w h = panelR 14 x y w h

panelR :: Float -> Float -> Float -> Float -> Float -> Picture
panelR r x y w h = Pictures [Color (col panelc) (Polygon ps), Color (col linec) (poly ps)]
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

argMin :: [Double] -> Int                     -- 最小の番号（同点なら小さい番号）
argMin = argMax . map negate

fmod :: Double -> Double -> Double            -- 割った余り（正の数どうし）
fmod a b = a - b * i2d (floorI (a / b))

smooth01 :: Double -> Double                  -- なめらかに 0 → 1
smooth01 u0 = let u = clampv u0 0 1 in u * u * (3 - 2 * u)

-- 刷りものの紙：左下に青、右上にだいだいの網点（ふつうの大きさのときは 1 回だけ作って使いまわす）
printBg :: Env -> Picture
printBg env = if envW env == 1280 && envH env == 800 then print1280 else printOf (envW env) (envH env)

print1280 :: Picture
print1280 = printOf 1280 800

printOf :: Float -> Float -> Picture
printOf w h = Pictures (boxA 255 paper 0 0 w h : concat [ dots c ox oy a | (c, ox, oy, a) <- [(inkb, 0, h, 0.26), (inko, w, 0, 1.31)] ])
  where
    d = sqrt (w * w + h * h)
    n = ceiling (d * 0.34 / 14) :: Int
    dots c ox oy a = [ Color (colA 51 c) (Polygon [ (x + r * cos t, y + r * sin t) | q <- [0 .. 7 :: Int], let t = i2f q * pi / 4 ])
      | i <- [-n .. n], j <- [-n .. n], let { u = i2f i * 14; v = i2f j * 14; x = ox + u * cos a - v * sin a; y = oy + u * sin a + v * cos a; r = 5.6 * (1 - sqrt (u * u + v * v) / (d * 0.34)) }, r > 0.6, x > -6, y > -6, x < w + 6, y < h + 6 ]

-- 左上の見出しと操作の説明（2 色の版が少しずれて重なる）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ boxA 255 (130, 160, 216) 0 15 14 30, boxA 255 (247, 172, 104) 5 20 14 30, boxA 255 (126, 108, 88) 5 20 9 25, say t 30 41 ink 22 L, sayFit s 30 67 dimc 14 L (envW env - 60) ]

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 226) (envH env - 14) (if on then txo else dimc) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> Picture     -- 1 枚の紙（最後は見出し）
sheet x y w h ttl = Pictures [ roundA 46 (80, 60, 40) 8 (x + 3) (y + 4) w h, roundA 255 kami 8 x y w h, if null ttl then Blank else sayFit ttl (x + 16) (y + 25) ink 15 L (w - 30) ]

type Box = (Float, Float, Float, Float)       -- 左・上・幅・高さ

inBox :: (Float, Float) -> Box -> Bool        -- 点が四角の中か
inBox (mx, my) (x, y, w, h) = mx >= x && my >= y && mx < x + w && my < y + h

mouseP :: Env -> (Float, Float)               -- いまのマウスの位置（p5.js の mouseX, mouseY）
mouseP env = mouseXY env (envMouse env)

motionOf, releaseOf :: Event -> Bool          -- マウスが動いた、左ボタンを離した
motionOf ev = case ev of { EventMotion _ -> True; _ -> False }
releaseOf ev = case ev of { EventKey (MouseButton LeftButton) Up _ _ -> True; _ -> False }

rangeN :: Int -> [Int]                        -- 0, 1, …, n − 1
rangeN n = [0 .. n - 1]

sayN :: Float -> [String] -> Float -> Float -> RGB -> Picture     -- 折り返さない何行か（行の高さ lh）
sayN lh ls x y c = Pictures [ say s x (y + lh * i2f i) c 14 L | (i, s) <- ixs ls ]

rowsLR :: Float -> Float -> Float -> Float -> [(String, String, RGB)] -> Picture     -- 左に名前、右に値（x = 左はし、r = 右はし、行の高さ lh）
rowsLR x r y lh qs = Pictures [ Pictures [ sayFit a x (y + lh * i2f i) dimc 14 L (r - x - textW b 14 - 8), say b r (y + lh * i2f i) c 14 R ] | (i, (a, b, c)) <- ixs qs ]

overA :: Float -> RGB -> (Float, RGB)         -- かけ算の刷り方のかわり：白い紙の上では色 c、こい色の上ではもっとこくなる、透明度と色
overA k (r, g, b) = (255 * a * k, (f r, f g, f b))
  where { a = 1 - minimum [r, g, b, 254] / 255; f v = max 0 (255 - (255 - v) / a) }

-- 直線にそって色の変わる、へこみのない形：p0 で tone 0、p1 で tone 1（n 本の帯に切って塗る）
gradPoly :: Int -> (Float, Float) -> (Float, Float) -> (Double -> Color) -> [(Float, Float)] -> Picture
gradPoly n (ax, ay) (bx, by) tone ps = Pictures [ Color (tone (clampv (f2d (tMin + (i2f k + 0.5) * dt)) 0 1)) (Polygon q) | k <- [0 .. n - 1], let q = band (tMin + i2f k * dt) (tMin + i2f (k + 1) * dt + over), length q > 2 ]
  where
    (dx, dy) = (bx - ax, by - ay)
    l2 = max 1e-6 (dx * dx + dy * dy)
    tOf (x, y) = ((x - ax) * dx + (y - ay) * dy) / l2
    ts = map tOf ps
    tMin = foldl' min 1e9 ts
    dt = (foldl' max (-1e9) ts - tMin) / i2f n
    over = 0.6 / sqrt l2                      -- つぎ目が見えないように、少し重ねる
    band t0 t1 = cutBy (\p -> t1 - tOf p) (cutBy (\p -> tOf p - t0) ps)

cutBy :: ((Float, Float) -> Float) -> [(Float, Float)] -> [(Float, Float)]    -- へこみのない形のうち、f ≥ 0 の側だけを残す
cutBy f ps
  | all (\(_, v) -> v >= 0) qs = ps
  | otherwise = concat (zipWith edge qs (drop 1 qs ++ take 1 qs))
  where
    qs = [ (p, f p) | p <- ps ]
    edge (p@(x1, y1), a) ((x2, y2), b)
      | a >= 0 = if b >= 0 then [p] else [p, mid]
      | b >= 0 = [mid]
      | otherwise = []
      where t = a / (a - b)
            mid = (x1 + (x2 - x1) * t, y1 + (y2 - y1) * t)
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

rndRange :: Double -> Double -> Rand Double   -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd
-- ---- 網点（1 回だけ絵にして、使いまわす）。横 w・縦 h ピクセル、点の半径 r、間 gap、地の色と点の色
halftone :: Int -> Int -> Double -> Double -> RGB -> RGB -> Picture
halftone w h r gap bg c = pixelImage w h 1 (\px py ->
  let { x = i2d px + 0.5; y = i2d py + 0.5; j0 = floorI (y / (gap * 0.8) + 0.5)
      ; near1 j = let { dy = y - i2d j * gap * 0.8; u = x / gap - (if odd j then 0.5 else 0); dx = (u - i2d (floorI (u + 0.5))) * gap } in sqrt (dx * dx + dy * dy)
      ; d = min (near1 j0) (min (near1 (j0 - 1)) (near1 (j0 + 1))); (a, b, e) = mixCol bg c (r - d + 0.5); q v = fromIntegral (jsRound (f2d v)) :: Word8 }
  in (q a, q b, q e))

imgBox :: Int -> Int -> Picture -> Box -> Picture     -- 点の絵（横 nx、縦 ny）を、左上 (x, y)、幅 w、高さ h に
imgBox nx ny pic (x, y, w, h) = Translate (x + w / 2) (y + h / 2) (Scale (w / i2f nx) (negate h / i2f ny) pic)
-- ---- 形の道具（だ円・弧・曲線・ぼけた光）
ell :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture      -- 塗っただ円（透明度、色、中心、横と縦の直径）
ell a c x y w h = if w > 0.01 && h > 0.01 then Color (colA a c) (Translate x y (Scale 1 (h / w) (disc (w / 2)))) else Blank

arcPts :: Float -> Float -> Float -> Float -> Double -> Double -> [(Float, Float)]   -- だ円の弧の点（角度 a → b、y は下向き）
arcPts x y w h a b = [ (x + w / 2 * d2f (cos t), y + h / 2 * d2f (sin t)) | k <- [0 .. n], let t = a + (b - a) * i2d k / i2d n ]
  where n = max 6 (min 48 (ceiling (abs (b - a) * (4 + sqrt (max 1 (f2d (max w h) / 2))) / 2.2))) :: Int

ellL :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture         -- だ円の線（透明度、太さ、色）
ellL a wt c x y w h = linePA a wt c (arcPts x y w h 0 (2 * pi))

bez :: Int -> (Float, Float) -> (Float, Float) -> (Float, Float) -> (Float, Float) -> [(Float, Float)]   -- 3 次のベジエ曲線の点（n + 1 個）
bez n (x0, y0) (x1, y1) (x2, y2) (x3, y3) = [ (f x0 x1 x2 x3, f y0 y1 y2 y3) | k <- [0 .. n], let { u = i2f k / i2f n; v = 1 - u; f p q r s = v * v * v * p + 3 * v * v * u * q + 3 * v * u * u * r + u * u * u * s } ]

polyA :: Float -> RGB -> [(Float, Float)] -> Picture                     -- 塗った多角形（へこみのない形）
polyA a c ps = Color (colA a c) (Polygon ps)

capSeg :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture       -- 端のまるい太い線
capSeg a wt c x1 y1 x2 y2 = Pictures [ seg a wt c x1 y1 x2 y2, dotA a c x1 y1 wt, dotA a c x2 y2 wt ]

turnAt :: Float -> Float -> Double -> [Picture] -> Picture               -- (x, y) へ動かして、角度 th だけ回す（p5.js の translate と rotate）
turnAt x y th ps = Translate x y (Rotate (d2f (negate th * 180 / pi)) (Pictures ps))

softDot :: Float -> Float -> Float -> RGB -> Double -> Picture           -- ふちのぼけた光（中心の強さ a 0〜1、半径 r）
softDot x y r c a = if r < 0.5 || not (a > 0.003) then Blank else Translate x y (Pictures [ Color (withA (d2f al) (col c)) (disc (r * i2f (n - k) / i2f n)) | k <- [0 .. n - 1], let { t j = min 0.98 a * (i2d j + 0.5) / i2d n; before = if k == 0 then 0 else t (k - 1); al = (t k - before) / (1 - before) } ])
  where n = max 8 (min 22 (floor (r / 7))) :: Int

gradBox :: Float -> Float -> Float -> Float -> RGB -> RGB -> Picture     -- 上から下へ色の変わる四角
gradBox x y w h a b = Pictures [ Color (col (mixCol a b ((i2d k + 0.5) / i2d n))) (Polygon [(x, t), (x + w, t), (x + w, t + dh + e), (x, t + dh + e)]) | k <- [0 .. n - 1], let { t = y + dh * i2f k; e = if k == n - 1 then 0 else 0.6 } ]
  where n = max 4 (min 28 (floor (h / 9))) :: Int
        dh = h / i2f n

under :: RGB -> Float -> [(Float, Float)] -> Picture                     -- 曲線 ps（左から右）より下、y = yb までを塗る
under c yb ps = Color (col c) (Pictures (zipWith (\(x1, y1) (x2, y2) -> Polygon [(x1, y1), (x2 + 0.5, y2), (x2 + 0.5, yb), (x1, yb)]) ps (drop 1 ps)))
-- ---- 切りぬき：絵を、へこみのない枠の中だけに（gloss には切りぬきがないので、形を 1 つずつ枠で切る）
clipBox :: Float -> Float -> Float -> Float -> Float -> [Picture] -> Picture         -- 角のまるい枠
clipBox x y w h r = clipTo (x + r, y + r, x + w - r, y + h - r) (roundPts r x y w h)

type Aff = (Float, Float, Float, Float, Float, Float)                    -- 点の移し方 (x, y) → (a·x + c·y + e, b·x + d·y + f)

clipTo :: (Float, Float, Float, Float) -> [(Float, Float)] -> [Picture] -> Picture   -- safe：かならず中にある四角、region：枠の点（どちら回りでもよい）
clipTo (sx0, sy0, sx1, sy1) region pics = Pictures (concatMap (go (1, 0, 0, 1, 0, 0) id black) pics)
  where
    (mx, my) = (sum (map fst region) / i2f (max 1 (length region)), sum (map snd region) / i2f (max 1 (length region)))
    sides = [ \(px, py) -> s * (nx * (px - x1) + ny * (py - y1)) + 0.01
            | ((x1, y1), (x2, y2)) <- zip region (drop 1 region ++ take 1 region), let { nx = y1 - y2; ny = x2 - x1 }, nx * nx + ny * ny > 1e-6, let s = if nx * (mx - x1) + ny * (my - y1) >= 0 then 1 else -1 ]
    inner (px, py) = px >= sx0 && px <= sx1 && py >= sy0 && py <= sy1 || all (\f -> f (px, py) >= 0) sides
    cut ps = foldl' (\q f -> if null q then q else cutBy f q) ps sides
    ap (a, b, c, d, e, f) (x, y) = (a * x + c * y + e, b * x + d * y + f)
    fillC c ps = [ Color c (Polygon q) | let q = cut ps, length q > 2 ]
    go :: Aff -> (Picture -> Picture) -> Color -> Picture -> [Picture]
    go m@(a, b, c, d, e, f) wrap co p = case p of
      Pictures ps -> concatMap (go m wrap co) ps
      Color co' q -> go m (wrap . Color co') co' q
      Translate x y q -> go (let (e', f') = ap m (x, y) in (a, b, c, d, e', f')) (wrap . Translate x y) co q
      Scale x y q -> go (a * x, b * x, c * y, d * y, e, f) (wrap . Scale x y) co q
      Rotate t q -> let { th = t * pi / 180; cs = cos th; sn = sin th } in go (a * cs - c * sn, b * cs - d * sn, a * sn + c * cs, b * sn + d * cs, e, f) (wrap . Rotate t) co q
      Polygon ps -> let qs = map (ap m) ps in if all inner qs then [wrap p] else fillC co qs
      Line ps -> let qs = map (ap m) ps in if all inner qs then [wrap p] else [ Color co (Line [u, v]) | (u0, v0) <- zip qs (drop 1 qs), (u, v) <- cutLine u0 v0 ]
      ThickCircle r t ->
        let ro = r + t / 2
            ri = r - t / 2
            ex = ro * sqrt (a * a + c * c)
            ey = ro * sqrt (b * b + d * d)
            n = max 12 (min 56 (round (2.2 * sqrt (max ex ey) + 8))) :: Int
            pt q k = let th = 2 * pi * i2f k / i2f n in ap m (q * cos th, q * sin th)
        in if all inner [(e - ex, f - ey), (e + ex, f - ey), (e + ex, f + ey), (e - ex, f + ey)] then [wrap p]
           else if ri < 0.3 then fillC co [ pt ro k | k <- [0 .. n - 1] ]
           else concat [ fillC co [pt ro k, pt ro (k + 1), pt ri (k + 1), pt ri k] | k <- [0 .. n - 1] ]
      Blank -> []
      _ -> [wrap p]
    cutLine u v = case foldl' part (0, 1) sides of
      (t0, t1) | t0 < t1 -> [(on t0, on t1)]
      _ -> []
      where
        on t = (fst u + (fst v - fst u) * t, snd u + (snd v - snd u) * t)
        part (t0, t1) s = let { p = s u; q = s v; t = p / (p - q) } in if p >= 0 && q >= 0 then (t0, t1) else if p < 0 && q < 0 then (1, 0) else if p < 0 then (max t0 t, t1) else (t0, min t1 t)
-- ---- 絵の道具：人・しくみ・ふきだし・矢印
personMark :: Float -> Float -> Float -> RGB -> Picture                  -- 人（合成の利用者）。(x, y) = 足もと、s = 高さ
personMark x y s c = personA 255 x y s c

personA :: Float -> Float -> Float -> Float -> RGB -> Picture
personA al x y s c = Pictures [ dotA al c x (y - s * 0.79) (s * 0.36), polyA al c ((x + s * 0.31, y) : (x - s * 0.31, y) : [ (x + s * 0.31 * cos a, y - s * 0.22 + s * 0.34 * sin a) | i <- [0 .. 12 :: Int], let a = pi + pi * i2f i / 12 ]) ]

machineMark :: Float -> Float -> Float -> RGB -> Picture                 -- しくみ（機械）。(x, y) = 下のまん中、s = 高さ
machineMark x y s c = Pictures
  [ seg 255 (max 1.5 (s * 0.05)) c x (y - s * 0.7) x (y - s * 0.9), dotA 255 inko x (y - s * 0.93) (s * 0.13), roundA 255 c (s * 0.14) (x - s * 0.38) (y - s * 0.72) (s * 0.76) (s * 0.72)
  , roundA 255 kami (s * 0.06) (x - s * 0.26) (y - s * 0.58) (s * 0.52) (s * 0.28), boxA 255 c (x - s * 0.16) (y - s * 0.5) (s * 0.08) (s * 0.12), boxA 255 c (x + s * 0.08) (y - s * 0.5) (s * 0.08) (s * 0.12) ]

bubble :: Float -> Float -> Float -> Float -> RGB -> Int -> Picture      -- ふきだし（最後 = しっぽの向き −1 左、1 右）
bubble x y w h c side = Pictures (roundA 255 c 12 x y w h : [ polyA 255 c [(q + e * 2, y + h * 0.4), (q + e * 2, y + h * 0.75), (q - e * 11, y + h * 0.62)] | side /= 0, let { e = if side < 0 then 1 else -1; q = if side < 0 then x else x + w } ])
-- ---- グラフの道具：左上 (gx, gy)、幅 gw、高さ gh、x の範囲 gx0〜gx1、y の範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX, gY :: G -> Double -> Float
gX g v = gx g + d2f (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g
gY g v = gy g + gh g - d2f (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture   -- 枠、目盛り、横と縦の名前
plotAxes g xl yl xt yt = Pictures (
  [ roundA 255 (249, 245, 234) 6 (gx g) (gy g) (gw g) (gh g), frameR 1 linec 6 (gx g) (gy g) (gw g) (gh g) ]
  ++ [ say (tick v) (gX g v) (gy g + gh g + 18) dimc 14 C | v <- xt ]
  ++ [ say (tick v) (gx g - 5) (gY g v + 5) dimc 14 R | v <- yt ]
  ++ [ say xl (gx g + gw g) (gy g + gh g + 37) ink 14 R, sayFit yl (gx g) (gy g - 9) ink 14 L (gw g + 24) ])
  where tick v = fromMaybe (fmtN v 2) (listToMaybe [ fmtN v d | d <- [0, 1, 2], abs (v * 10 ^ d - i2d (jsRound (v * 10 ^ d))) < 1e-6 ])

drawCurve :: G -> RGB -> Float -> [(Double, Double)] -> Picture
drawCurve = drawCurveA 255

drawCurveA :: Float -> G -> RGB -> Float -> [(Double, Double)] -> Picture
drawCurveA a g c sw ps = linePA a sw c [ (gX g x, gY g y) | (x, y) <- ps, isFin y ]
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
drawSelfTest env = say (selfTestLine selfTest) (envW env - 22) (envH env - 14) (if all snd selfTest then okc else badc) 14 R
