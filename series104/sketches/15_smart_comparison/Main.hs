-- ============================================
-- 15 少ない質問で順序を決める ─ 10 個の総当たりは 45 組。でも、勝負の見えている組を聞いても、分かることは少ない。
-- かしこく選ぶ：いまの推定で「勝率が 0.5 に近く」しかも「差がまだ不確か」な組を次に聞く → p(1 − p) × （差の分散）がいちばん大きい組
-- 推定はブラッドリー–テリーのモデル（08）に、「強さは 0 のまわりに散らばる（標準偏差 3）」という弱い前提を足したもの（1 問ごとにニュートン法で計算し直す）
-- M かしこく選ぶ／総当たり（でたらめな順）　↑↓ 答えのはっきりさ　スペース 止める　A 自分の好みの順（← → で選ぶ）　N 別の評価者　R 最初から　S 画像を保存
-- ============================================
module Main (main) where

import Art hiding (Path, label)
import qualified Art as A
import Art.Runtime (rememberBitmap)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import qualified Data.ByteString.Internal as BI
import Data.List (foldl', sort, sortBy)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Ord (comparing)
import qualified Data.Set as Set
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word32, Word8)
import Foreign.Storable (pokeByteOff)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

nM, asks, surveys :: Int                      -- 模様の数、1 回の調査の問いの数、くらべるときの調査の回数
nM = 10
asks = 90
surveys = 60

prior :: Double                               -- 前提の標準偏差
prior = 3

ranks15 :: [Double]                           -- にぎやかさの順位（0 = いちばん静か）
ranks15 = [3, 7, 0, 9, 5, 1, 8, 4, 2, 6]

signs :: [Double]                             -- ★ 答えのはっきりさ：となりの順位の模様との差（log の強さ）
signs = [0.5, 1, 2]

-- 10 個の模様：まるみとあたたかさを決めてから、にぎやかさが順位どおりになる「こまかさ」を選ぶ
famFeats :: [[Double]]
famFeats = zipWith3 (\k turn warm -> [turn, clampv (((-1.9 + 0.42 * k - 0.8 * (2 * warm - 1)) / 1.7 + 1) / 2) 0 1, warm]) ranks15
  [0.3, 0.9, 0.6, 0.0, 0.7, 0.2, 1.0, 0.45, 0.8, 0.1] [0.1, 0.7, 0.3, 0.9, 0.5, 0.15, 0.8, 0.35, 0.75, 0.6]

fam :: V.Vector Mon
fam = V.fromList (map monNew famFeats)

famAt :: Int -> Float -> Float -> Float -> Picture
famAt k = monPut (fam V.! (k `mod` nM))

truth15 :: Int -> [Double]
truth15 sp = centred (map (* at' signs sp 1) ranks15)

data World = World
  { sp :: !Int, smart, running, mine :: !Bool, seed :: !Int, clk :: !Double, rng :: Rng
  , est :: !Est, cur :: !(Int, Int), logs :: [(Double, Double)], bench :: !Bench }

main :: IO ()
main = runSketch (sketch "104-15 Smart comparison" startW)
  { skBack = col washi
  , skStart = \_ -> warmMons (V.toList fam) >> printSelfTest selfTest >> pure startW
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = \env w -> view env (paperBg env : draw env w)
  , skEvent = event }

startW :: World
startW = rebuild (World 1 True True False 15 0 (rngOf 1) (newEst nM) (0, 1) [] (benchNew 1))

rebuild :: World -> World
rebuild w = ask (smart w) w { rng = rngOf (seed w * 151), est = newEst nM, logs = [], clk = 0, mine = False, bench = if bSp (bench w) == sp w then bench w else benchNew (sp w) }

startMine :: World -> World
startMine w = ask True w { mine = True, rng = rngOf (777 + seed w), est = newEst nM, logs = [], clk = 0 }

ask :: Bool -> World -> World        -- 次に聞く組を決める
ask sm w = let ((e, p), g) = runRand (nextPair sm (est w)) (rng w) in w { est = e, cur = p, rng = g }

-- ---- 推定：th 強さの対数、cv その不確かさ（共分散、n × n を 1 列に並べたもの）、wn 勝ち数、deck 総当たりの残り
data Est = Est { eN :: !Int, wn, th, cv :: !(U.Vector Double), deck :: [(Int, Int)], told :: !Int }

newEst :: Int -> Est
newEst n = Est n (U.replicate (n * n) 0) (U.replicate n 0) (U.generate (n * n) (\k -> if k `mod` (n + 1) == 0 then prior * prior else 0)) [] 0

cvAt, wnAt :: Est -> Int -> Int -> Double
cvAt e i j = cv e U.! (i * eN e + j)
wnAt e i j = wn e U.! (i * eN e + j)

invSym :: Int -> U.Vector Double -> U.Vector Double      -- 正定値の対称行列の逆（掃き出し法）
invSym n a = U.create (do
  let w = 2 * n
  m <- M.new (n * w)
  forM_ [0 .. n - 1] (\i -> forM_ [0 .. n - 1] (\j -> M.write m (i * w + j) (a U.! (i * n + j)) >> M.write m (i * w + n + j) (if i == j then 1 else 0)))
  forM_ [0 .. n - 1] (\c -> do
    p <- M.read m (c * w + c)
    forM_ [c .. w - 1] (\k -> M.modify m (/ p) (c * w + k))
    forM_ [0 .. n - 1] (\r -> when (r /= c) (do
      f <- M.read m (r * w + c)
      when (f /= 0) (forM_ [c .. w - 1] (\k -> do { v <- M.read m (c * w + k); M.modify m (subtract (f * v)) (r * w + k) })))))
  o <- M.new (n * n)
  forM_ [0 .. n - 1] (\i -> forM_ [0 .. n - 1] (\j -> M.read m (i * w + n + j) >>= M.write o (i * n + j)))
  pure o)

refit :: Int -> Est -> Est                    -- 事後確率が最大になる th をニュートン法で。1 回の動きは 1 まで
refit iters e
  | iters <= 0 = e
  | U.maximum (U.map abs ds) < 1e-6 = e'
  | otherwise = refit (iters - 1) e'
  where
    n = eN e
    q0 = 1 / (prior * prior)
    ij = [ (i, j, m, logistic (th e U.! i - th e U.! j)) | (i, j) <- pairsOf n, let m = wnAt e i j + wnAt e j i, m /= 0 ]
    g = U.accum (+) (U.map (\v -> negate v / (prior * prior)) (th e)) (concat [ [(i, r), (j, -r)] | (i, j, m, p) <- ij, let r = wnAt e i j - m * p ])
    h = U.accum (+) (U.generate (n * n) (\k -> if k `mod` (n + 1) == 0 then q0 else 0)) (concat [ [(i * n + i, q), (j * n + j, q), (i * n + j, -q), (j * n + i, -q)] | (i, j, m, p) <- ij, let q = m * p * (1 - p) ])
    c = invSym n h
    ds = U.generate n (\i -> clampv (U.sum (U.zipWith (*) (U.slice (i * n) n c) g)) (-1) 1)
    e' = e { cv = c, th = U.zipWith (+) (th e) ds }

worth :: Est -> Int -> Int -> Double          -- この組を聞く値打ち
worth e i j = let p = logistic (th e U.! i - th e U.! j) in p * (1 - p) * diffVar e i j

diffVar :: Est -> Int -> Int -> Double        -- 差の分散
diffVar e i j = cvAt e i i + cvAt e j j - 2 * cvAt e i j

nextPair :: Bool -> Est -> Rand (Est, (Int, Int))
nextPair False e = do                         -- 総当たり：45 組を切りまぜて順に
  d <- if null (deck e) then fmap reverse (shuffled (pairsOf (eN e))) else pure (deck e)
  pure (case d of { (p : rest) -> (e { deck = rest }, p); [] -> (e, (0, 1)) })
nextPair True e = do
  us <- replicateR (length ps) rnd
  side <- rnd
  let (_, (i, j)) = foldl' (\(!b, o) (q, (x, y)) -> let v = worth e x y * (1 + 1e-6 * q) in if v > b then (v, (x, y)) else (b, o)) (-1, (0, 1)) (zip us ps)
  pure (e, if side < 0.5 then (i, j) else (j, i))
  where ps = pairsOf (eN e)

tell :: Int -> Int -> Est -> Est              -- i が j に勝った
tell i j e = refit 6 e { wn = wn e U.// [(k, wn e U.! k + 1)], told = told e + 1 }
  where k = i * eN e + j

answer :: [Double] -> (Int, Int) -> Est -> Rand Est      -- 合成の評価者が答える
answer tr (i, j) e = fmap (\u -> if u < logistic (at' tr i 0 - at' tr j 0) then tell i j e else tell j i e) rnd

survey :: [Double] -> Bool -> Int -> Rand [Double]       -- 1 回の調査：問いごとの、本当の順との順位相関
survey tr sm times = go times (newEst (length tr)) []
  where go k e acc | k <= 0 = pure (reverse acc)
                   | otherwise = do { (e1, p) <- nextPair sm e; e2 <- answer tr p e1; let { !r = spearman (U.toList (th e2)) tr }; go (k - 1) e2 (r : acc) }

-- ---- 2 つの聞き方をくらべる：調査を何回もくり返して平均する
data Bench = Bench { bSp, cntR, cntS :: !Int, sumR, sumS :: !(U.Vector Double) }    -- R 総当たり、S かしこく

benchNew :: Int -> Bench
benchNew s = Bench s 0 0 (U.replicate asks 0) (U.replicate asks 0)

benchAdd :: Bench -> Bench                    -- 1 回に片方ずつ（1 コマの計算を軽くする）
benchAdd b
  | cntR b > cntS b = b { cntS = cntS b + 1, sumS = U.zipWith (+) (sumS b) (run (cntS b) True) }
  | otherwise = b { cntR = cntR b + 1, sumR = U.zipWith (+) (sumR b) (run (cntR b) False) }
  where run c sm = U.fromList (withSeed (5000 + c * 7 + (if sm then 1 else 0)) (survey (truth15 (bSp b)) sm asks))

benchMean :: Bench -> Bool -> [Double]
benchMean b sm = map (/ i2d (max 1 (if sm then cntS b else cntR b))) (U.toList (if sm then sumS b else sumR b))

reach :: Bench -> Bool -> Double -> Maybe Int            -- 平均が z に届くまでの問いの数
reach b sm z = listToMaybe [ t + 1 | (t, v) <- ixs (benchMean b sm), v >= z ]

step :: Double -> World -> World
step dt w0
  | mine w || not (running w) || told (est w) >= asks = w
  | clk w + dt > (if told (est w) < 6 then 1.0 else 0.28) =
      let { (e, g) = runRand (answer tr (cur w) (est w)) (rng w); !r = spearman (U.toList (th e)) tr } in ask (smart w) w { clk = 0, est = e, rng = g, logs = logs w ++ [(i2d (told e), r)] }
  | otherwise = w { clk = clk w + dt }
  where w = if cntS (bench w0) < surveys then w0 { bench = benchAdd (bench w0) } else w0
        tr = truth15 (sp w0)

draw :: Env -> World -> [Picture]
draw env w =
  [ hudTitle env "Finding the order with few questions: choose the next pair wisely"
      ("M " ++ (if smart w then "smart choice -> round robin" else "round robin -> smart choice") ++ "  UP DOWN clearness of answers (" ++ at' ["vague", "normal", "clear"] (sp w) "" ++ ")  SPACE " ++ (if running w then "pause" else "run") ++ "  A " ++ (if me then "stop my answers" else "my own favourites (LEFT RIGHT)") ++ "  N other raters  R restart  S save")
  -- ---- 左上：いまの問い
  , famAt i xl y s, famAt j xr y s, note "?" (40 + s + 30) (y + 10) shu 30 C
  , note (if me then (if told e >= 25 then "25 questions done (you may go on)" else "Question " ++ show (told e + 1) ++ " / 25: which do you like? LEFT / RIGHT or click") else "Question " ++ show (told e + 1) ++ ": which is more lively? (synthetic rater)") 40 (y + s / 2 + 30) (if me then kin else ink) 16 L
  , noteFit ("Expected: left is chosen with probability " ++ fmtN (logistic (th e U.! i - th e U.! j)) 2 ++ "   sd of the difference " ++ fmtN (sqrt (max 0 (diffVar e i j))) 2) 40 (y + s / 2 + 54) dimc 14 L (tx - 80)
  -- ---- 右上：どの組を何回聞いたか
  , note (if me then "Times asked (in the estimated order)" else "Times asked (in the true order)") (tx - 26) 116 ink 14 L
  , Pictures [ Pictures [famAt a (tx + (i2f r + 0.5) * cw) (ty - 13) 22, famAt a (tx - 14) (ty + (i2f r + 0.5) * cw) 22] | (r, a) <- ixs ord ]
  , Pictures [ Pictures [box (if on then kin else linec) (x - gap) (yy - gap) (cw - 2 + 2 * gap) (cw - 2 + 2 * gap), box (if a == b then linec else mixCol panelc shu (c / mxc)) (x + 1) (yy + 1) (cw - 4) (cw - 4), if c > 0 && a /= b then noteFit (fmtN c 0) (x + cw / 2 - 1) (yy + cw / 2 + 4) (if c / mxc > 0.5 then panelc else ink) 14 C (cw - 5) else Blank]
             | (r, a) <- ixs ord, (q, b) <- ixs ord, let { c = times a b; on = (a, b) == (i, j) || (a, b) == (j, i); x = tx + i2f q * cw + 1; yy = ty + i2f r * cw + 1; gap = if on then 1 else 0 } ]
  , para (if me || smart w then ["The smart choice asks about near neighbours that are still hard to tell apart: the counts gather along the diagonal."] else ["Round robin asks every pair equally often, even when the winner is already clear."]) (tx + 10 * cw + 24) (ty + 20) (envW env - tx - 10 * cw - 60) ink 14 22
  -- ---- 左下：いまの順位と不確かさ
  , noteFit (if me then "Order from your answers (bar: +-1 sd)" else "Estimated order (bar: +-1 sd, black triangle: planted value)") 40 (ly - 10) ink 14 L (envW env * 0.47)
  , Pictures [ Pictures [note (show (r + 1)) 58 (yy + 5) dimc 14 R, famAt k 100 yy (min 34 (rh * 0.96)), linePA 120 7 aic [(xOf (v - q), yy), (xOf (v + q), yy)], dot shu (xOf v) yy 10, if me then Blank else triDown ink (xOf (at' tr k 0)) (yy - 5) 5 8]
             | (r, k) <- ixs (orderBy (\a -> negate (th e U.! a)) [0 .. nM - 1]), let { yy = ly + (i2f r + 0.5) * rh; v = th e U.! k; q = sqrt (cvAt e k k) } ]
  -- ---- 右下：何問で正しい順になるか
  , plotAxes g "number of questions" ("Rank correlation with the true order (mean of " ++ show (cntS bn) ++ " surveys)") [0, 15 .. 90] [0, 0.5, 0.95]
  , seg 1.5 linec (gx g) (gY g 0.95) (gx g + gw g) (gY g 0.95), seg 1.5 linec (gX g 45) (gy g) (gX g 45) (gy g + gh g), note "one round robin" (gX g 45 + 5) (gy g + gh g - 8) dimc 14 L
  , Pictures [ drawCurve g (zip [1 ..] (benchMean bn m)) c 3 | (m, c) <- [(False, aic), (True, shu)] ]
  , if me then Blank else drawCurve g (logs w) (150, 140, 128) 1.5
  , legendRow x1 (gy g + gh g + 58) [(shu, "smart choice"), (aic, "round robin"), ((150, 140, 128), "this rater")]
  , noteFit ("Mean reaches 0.95: smart " ++ need r1 ++ ", round robin " ++ need r0 ++ (case (r0, r1) of { (Just a, Just b) -> " (" ++ fmtN (i2d a / i2d b) 1 ++ " times)"; _ -> "" })) x1 (gy g + gh g + 83) shu 15 L (gw g)
  , noteFit "The vaguer the answers, the smaller the gain of choosing" x1 (gy g + gh g + 105) dimc 14 L (gw g)
  , drawSelfTest env ]
  where
    (e, me, bn, (i, j)) = (est w, mine w, bench w, cur w)
    tr = truth15 (sp w)
    (s, y, xl, xr) = geo env
    tx = 40 + 2 * s + 170
    ty = 146
    cw = min 27 ((s + 6) / 10)
    ord = orderBy (\k -> negate (if me then th e U.! k else at' tr k 0)) [0 .. nM - 1]
    times a b = wnAt e a b + wnAt e b a
    mxc = maximum (1 : [ times a b | (a, b) <- pairsOf nM ])
    ly = y + s / 2 + 96
    lw = envW env * 0.47 - 60
    rh = (envH env - ly - 60) / 10
    mx = max 3 (U.maximum (U.map abs (th e))) + 1.6
    xOf v = 130 + d2f ((clampv v (-mx) mx + mx) / (2 * mx)) * (lw - 100)
    x1 = envW env * 0.5 + 40
    g = G x1 442 (envW env - x1 - 40) (envH env - 442 - 148) 0 (i2d asks) 0 1
    (r0, r1) = (reach bn False 0.95, reach bn True 0.95)
    need = maybe ("not within " ++ show asks) (\v -> show v ++ " questions")

geo :: Env -> (Float, Float, Float, Float)    -- 図の直径、中心の y、左右の中心の x
geo env = (s, 118 + s / 2, 40 + s / 2, 40 + s * 1.5 + 60)
  where s = min 230 (envW env * 0.19)

choose :: Bool -> World -> World              -- 自分の答え
choose left w | not (mine w) = w
              | otherwise = let (i, j) = cur w in ask True w { est = if left then tell i j (est w) else tell j i (est w) }

event :: Env -> Event -> World -> IO World
event env ev w = case (clickOf env ev, keyOf ev) of
  (Just p, _) | dist2 p (xl, y) < s / 2 -> pure (choose True w)
              | dist2 p (xr, y) < s / 2 -> pure (choose False w)
  (_, Ch 'm') -> pure (rebuild w { smart = not (smart w) })
  (_, ArrU) -> pure (rebuild w { sp = min 2 (sp w + 1) })
  (_, ArrD) -> pure (rebuild w { sp = max 0 (sp w - 1) })
  (_, Spc) -> pure w { running = not (running w) }
  (_, ArrL) -> pure (choose True w)
  (_, ArrR) -> pure (choose False w)
  (_, Ch 'a') -> pure (if mine w then rebuild w else startMine w)
  (_, Ch 'n') -> pure (rebuild w { seed = seed w + 1 })
  (_, Ch 'r') -> pure startW
  (_, Ch 's') -> saveSvg "smart_comparison" env (view env (paperBg env : draw env w)) >> pure w
  _ -> pure w
  where (s, y, xl, xr) = geo env

-- ---------- やってみよう ----------
-- 1. M で切りかえて、「聞いた回数」の表をくらべよう。かしこく選ぶと、どこに集まる？
-- 2. ↑↓ で答えのはっきりさを変えると、0.95 に届くまでの問いの数はどう変わる？
-- 3. A で自分の好みの順を作ろう。25 問の答えで、上位と下位は決まる？ まん中は？
-- 4. 「好き」に順番があるとはかぎらない（10 の堂々めぐり）。このモデルが当てはまらないのは、どんなとき？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest = withSeed 1515 $ do
  (_, (qi, qj)) <- nextPair True e
  let deal k r acc | k <= 0 = pure acc
                   | otherwise = do { (r', p) <- nextPair False r; deal (k - 1 :: Int) r' (p : acc) }
  seen <- deal 45 (newEst 10) []
  pure
    [ ("10 個の模様の「にぎやかさ」は、仕込んだ順位どおりで、となりとの差は 0.42 ずつ", near (spearman lv (truth15 1)) 1 1e-9 && and (zipWith (\a b -> near (b - a) 0.42 1e-9) (sort lv) (drop 1 (sort lv))) && length lv == nM)
    , ("推定した強さでは、事後確率の傾きが 0（いちばん高い所）。強さの合計も 0", all (\i -> near (slope i) 0 1e-6) [0 .. 3] && near (U.sum (th e)) 0 1e-6)
    , ("不確かさの表（共分散）は対称で、聞くほど小さくなる", and [ near (cvAt e i j - cvAt e j i) 0 1e-9 | (i, j) <- pairsOf 4 ] && and [ cvAt e i i > 0 && cvAt e i i < prior * prior | i <- [0 .. 3] ])
    , ("かしこく選んだ組は、値打ち p(1 − p) × 差の分散 が 6 組の中で最大", near (worth e qi qj) best (1e-5 * best))
    , ("総当たりの 1 回りは、45 組を 1 回ずつ", Set.size (Set.fromList seen) == 45)
    , ("40 回の調査の平均：順位相関 0.95 まで、かしこく選ぶと " ++ maybe "∞" show r1 ++ " 問、総当たりでは " ++ maybe "∞" show r0 ++ " 問", case (r0, r1) of { (Just a, Just b) -> i2d b <= 0.8 * i2d a && b < 45; _ -> False }) ]
  where
    lv = map livelyOf famFeats
    e = refit 20 (foldl' (\q (i, j) -> tell i j q) (newEst 4) [(0, 1), (0, 2), (1, 2), (3, 0), (0, 3), (0, 3)])
    slope i = foldl' (\g j -> let m = wnAt e i j + wnAt e j i in g + wnAt e i j - m * logistic (th e U.! i - th e U.! j)) (negate (th e U.! i) / (prior * prior)) [ j | j <- [0 .. 3], j /= i ]
    best = maximum [ worth e i j | (i, j) <- pairsOf 4 ]
    b80 = iterate benchAdd (benchNew 1) !! 80
    (r0, r1) = (reach b80 False 0.95, reach b80 True 0.95)

-- ==================================================
-- ここから下は「感性をはかる道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（和紙と墨と朱：あたたかい紙の色の地に、墨の文字、朱と藍のしるし）
type RGB = (Float, Float, Float)

washi, ink, shu, aic, kin, matsu, fuji, okc, badc, dimc, panelc, linec :: RGB
washi = (244, 237, 222)                       -- 背景（和紙）
ink = (44, 39, 41)                            -- 文字（墨）
shu = (200, 62, 38)                           -- 朱
aic = (38, 74, 122)                           -- 藍
kin = (176, 124, 32)                          -- 金
matsu = (62, 108, 80)                         -- 松
fuji = (116, 88, 146)                         -- 藤
okc = (42, 104, 66)
badc = (190, 30, 50)
dimc = (112, 101, 92)
panelc = (252, 248, 239)
linec = (208, 195, 172)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)
  where c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

mixCol :: RGB -> RGB -> Double -> RGB         -- 2 つの色のあいだ
mixCol (a, b, c) (d, e, f) t = (m a d, m b e, m c f)
  where m p q = p + (q - p) * d2f t

clampv :: Double -> Double -> Double -> Double   -- はさむ（NaN なら a に戻す）
clampv v a b = if isNaN v || v < a then a else if v > b then b else v

sumOf :: [Double] -> Double                   -- 左から順に足す
sumOf = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

d2f :: Double -> Float                        -- 描くときの Float（NaN と ∞ は 0）
d2f v = if isFin v then realToFrac v else 0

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

maxOf :: [Double] -> Double                   -- 最大（空なら 0）
maxOf xs = case xs of { [] -> 0; (y : ys) -> foldl' max y ys }

orderBy :: Ord b => (a -> b) -> [a] -> [a]    -- 小さい順（同じ値なら、もとの順）
orderBy f = sortBy (comparing f)

fmtN :: Double -> Int -> String               -- 小数 d 桁で書く（負の数の記号は −）
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "−" else "") ++ digits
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

clickOf :: Env -> Event -> Maybe (Float, Float)   -- 左ボタンを押した位置（p5.js の mouseX, mouseY）
clickOf env ev = case ev of
  EventKey (MouseButton LeftButton) Down _ (mx, my) -> Just (mx + envW env / 2, envH env / 2 - my)
  _ -> Nothing

frameDt :: Float -> Double                    -- 1 コマの時間 [秒]（長くても 0.1）
frameDt dt = realToFrac (min 0.1 dt)

-- 和紙の地：うすい繊維を並べる（紙の色は skBack）
paperBg :: Env -> Picture
paperBg env = if envW env == 1280 && envH env == 800 then paper1280 else fibres (envW env) (envH env)

paper1280 :: Picture                          -- ふつうの大きさのときは 1 回だけ作って使いまわす
paper1280 = fibres 1280 800

fibres :: Float -> Float -> Picture
fibres w h = Pictures (withSeed 104 (replicateR 380 one))
  where
    one = do
      x <- fmap ((* w) . d2f) rnd
      y <- fmap ((* h) . d2f) rnd
      a <- fmap ((* 6.283) . d2f) rnd
      l <- fmap ((\u -> 10 + 26 * u) . d2f) rnd
      b <- fmap ((\u -> a + (u - 0.5) * 1.6) . d2f) rnd
      light <- fmap (< 0.5) rnd
      _ <- rnd
      let (x1, y1) = (x + l * cos a, y + l * sin a)
          (x2, y2) = (x + l * (cos a + cos b), y + l * (sin a + sin b))
          q t = let s = 1 - t in (s * s * x + 2 * s * t * x1 + t * t * x2, s * s * y + 2 * s * t * y1 + t * t * y2)
      pure (Color (if light then colA 191 (255, 253, 246) else colA 41 (176, 156, 122)) (Line (map (q . (/ 8)) [0 .. 8])))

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
note :: String -> Float -> Float -> RGB -> Float -> Align -> Picture
note s x y c sz al = noteFit s x y c sz al 1e9

-- 幅が wMax をこえるときは、横に縮めて書く
noteFit :: String -> Float -> Float -> RGB -> Float -> Align -> Float -> Picture
noteFit s x y c sz0 al wMax =
  let sz = max 14 sz0
      w0 = textW s sz
      k = if w0 > wMax then wMax / w0 else 1
      x' = case al of { L -> x; C -> x - w0 * k / 2; R -> x - w0 * k }
  in Translate x' y (Scale k (-1) (A.label 0 0 sz (col c) (asciiText s)))

-- 幅 w で折り返して書く（行の間隔 lead）
para :: [String] -> Float -> Float -> Float -> RGB -> Float -> Float -> Picture
para ss x y w c sz lead = Pictures [ note ln x (y + i2f i * lead) c sz L | (i, ln) <- ixs (concatMap (wrapText w (max 14 sz)) ss) ]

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
hudTitle env t s = Pictures
  [ box shu 0 18 14 26
  , noteFit t 30 38 ink 22 L (envW env - 60)
  , para [s] 30 62 (envW env - 60) dimc 14 20 ]

boxA :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture     -- 透明度 a、左上が (x, y) の長方形
boxA a c x y w h = Color (colA a c) (rect (x + w / 2) (y + h / 2) w h)

box :: RGB -> Float -> Float -> Float -> Float -> Picture
box = boxA 255

frameBox :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture -- 太さ wt の枠
frameBox wt c x y w h = lineP wt c [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y - (if wt > 1 then wt / 2 else 0))]

cell :: RGB -> RGB -> Float -> Float -> Float -> Float -> Picture       -- 細い枠つきのます
cell edge c x y w h = Pictures [box c x y w h, frameBox 1 edge x y w h]

dot :: RGB -> Float -> Float -> Float -> Picture                        -- 直径 d の円
dot = dotA 255

dotA :: Float -> RGB -> Float -> Float -> Float -> Picture
dotA a c x y d = Translate x y (Color (colA a c) (disc (max 0 d / 2)))

ringAt :: Float -> RGB -> Float -> Float -> Float -> Picture            -- 直径 d、太さ wt の輪
ringAt wt c x y d = Translate x y (Color (col c) (ring (max 0 d / 2) wt))

lineP :: Float -> RGB -> [(Float, Float)] -> Picture                    -- 折れ線（太さ 1 以下は細い線）
lineP = linePA 255

linePA :: Float -> Float -> RGB -> [(Float, Float)] -> Picture
linePA a wt c pts = case pts of
  (_ : _ : _) -> Color (colA a c) (if wt <= 1.2 then Line pts else thickPath wt pts)
  _ -> Blank

seg :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture      -- 線分
seg wt c x1 y1 x2 y2 = lineP wt c [(x1, y1), (x2, y2)]

dashSeg :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture  -- 点線
dashSeg wt c x1 y1 x2 y2 =
  let l = sqrt ((x2 - x1) ^ (2 :: Int) + (y2 - y1) ^ (2 :: Int))
      p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)
  in if not (l > 0) then Blank else Pictures [ lineP wt c [p s, p (min l (s + 7))] | s <- takeWhile (< l) (iterate (+ 12) 0) ]

arrowSeg :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Float -> Picture   -- 矢印（透明度 a、太さ wt、先の大きさ hs）
arrowSeg a wt c x1 y1 x2 y2 hs =
  let l = sqrt ((x2 - x1) ^ (2 :: Int) + (y2 - y1) ^ (2 :: Int))
      (ux, uy) = ((x2 - x1) / l, (y2 - y1) / l)
  in if not (l > 0.5) then Blank else Pictures
       [ linePA a wt c [(x1, y1), (x2 - ux * hs * 0.8, y2 - uy * hs * 0.8)]
       , Color (colA a c) (Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)]) ]

triDown :: RGB -> Float -> Float -> Float -> Float -> Picture           -- 先が (x, y) の、下向きの三角（半分の幅 r、高さ h）
triDown c x y r h = Color (col c) (Polygon [(x, y), (x - r, y - h), (x + r, y - h)])

hbar :: Float -> Float -> Float -> Float -> Double -> RGB -> Picture    -- 横の棒（0〜1）
hbar x y w h frac c = Pictures [box linec x y w h, box c x y (w * d2f (clampv frac 0 1)) h]
-- ---- 種つきの乱数（mulberry32。同じ種なら毎回同じ列 → 同じ「合成の評価者」をくり返せる）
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

randnVec :: Int -> Rand (U.Vector Double)      -- randn を n 回くり返したのと同じ（位置が 1 回ごとに決まった数だけ進むので、まとめて作れる）
randnVec n = Rand (\(Rng s) ->
  let one i = let k = 2 * fromIntegral i
              in sqrt (-2 * log (1 - rndOut (s + (k + 1) * 0x6d2b79f5))) * cos (2 * pi * rndOut (s + (k + 2) * 0x6d2b79f5))
      !v = U.generate n one
  in (v, Rng (s + 2 * fromIntegral n * 0x6d2b79f5)))

rndVec :: Int -> Rand (U.Vector Double)        -- rnd を n 回くり返したのと同じ
rndVec n = Rand (\(Rng s) -> let !v = U.generate n (\i -> rndOut (s + (fromIntegral i + 1) * 0x6d2b79f5)) in (v, Rng (s + fromIntegral n * 0x6d2b79f5)))

replicateR :: Int -> Rand a -> Rand [a]       -- n 回くり返して結果を順に集める
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

shuffled :: [a] -> Rand [a]                   -- でたらめに並べかえる（フィッシャー–イェーツ）
shuffled xs = fmap V.toList (go (length xs - 1) (V.fromList xs))
  where go k v | k <= 0 = pure v
               | otherwise = do { r <- rndInt (k + 1); go (k - 1) (v V.// [(k, v V.! r), (r, v V.! k)]) }
-- ---- 統計の小さな道具
varOf :: [Double] -> Double                   -- 分散（n で割る）
varOf a = let m = meanOf a in if null a then 0 else sumOf [ (v - m) * (v - m) | v <- a ] / i2d (length a)

corrOf :: [Double] -> [Double] -> Double      -- 相関係数（−1〜1）
corrOf a b =
  let (ma, mb) = (meanOf a, meanOf b)
      (sab, saa, sbb) = foldl' (\(!p, !q, !r) (u, v) -> let { x = u - ma; y = v - mb } in (p + x * y, q + x * x, r + y * y)) (0, 0, 0) (zip a b)
  in if saa > 0 && sbb > 0 then sab / sqrt (saa * sbb) else 0

rankAvg :: [Double] -> [Double]               -- 小さい順の順位 1〜n（同じ値は、順位の平均）
rankAvg a = [ i2d (count (< v)) + (i2d (count (== v)) + 1) / 2 | v <- a ]
  where count p = length (filter p a)

spearman :: [Double] -> [Double] -> Double    -- 順位の相関
spearman a b = corrOf (rankAvg a) (rankAvg b)

centred :: [Double] -> [Double]               -- 平均を 0 にそろえる
centred a = let m = meanOf a in map (subtract m) a

intHash :: [[Double]] -> Word32               -- 値を 1e-6 に丸めた整数の列のハッシュ（FNV-1a 32 ビット）。同じ中身なら同じ数
intHash = foldl' (foldl' one) 0x811c9dc5
  where one h v = let q = fromIntegral (jsRound (v * 1e6)) :: Word32
                  in foldl' (\g k -> (g `xor` ((q `shiftR` (8 * k)) .&. 255)) * 16777619) h [0 .. 3]
-- ---- 8 つの模様：1 つの家族。特徴は「まるみ」「こまかさ」「あたたかさ」の 3 つだけ（どれも 0〜1）
monFeats :: [[Double]]                        -- ★ A〜H の [まるみ, こまかさ, あたたかさ]
monFeats = [[0.90, 0.05, 0.65], [0.10, 0.85, 0.25], [0.70, 0.40, 0.20], [0.20, 0.25, 0.85], [1.00, 0.90, 0.55], [0.35, 0.10, 0.10], [0.55, 0.95, 0.90], [0.00, 0.58, 0.45]]

monN :: Int -> String                         -- 模様の名前 A〜L
monN k = take 1 (drop k "ABCDEFGHIJKL")

-- 模様 1 つ：特徴、多角形で描いた絵（直径 1）、大きさごとの画素の絵（はじめて使うときに 1 回だけ作る）
data Mon = Mon { mFeat :: [Double], mVec :: Picture, mPix :: V.Vector Picture }

mons :: V.Vector Mon
mons = V.fromList (map monNew monFeats)

monNew :: [Double] -> Mon
monNew f = Mon f (monVector f) (let m = monMaster f in V.generate 161 (monSprite m))

monAt :: Int -> Float -> Float -> Float -> Picture    -- k 番目の模様を中心 (x, y)、直径 s で
monAt k = monPut (mons V.! (k `mod` 8))

monPut :: Mon -> Float -> Float -> Float -> Picture
monPut m x y s
  | s > 160 = Translate x y (Scale s s (mVec m))
  | otherwise = let { d = max 8 (round s); h = if even d then 0 else 0.5; sn v = i2f (floor v) + h } in Translate (sn x) (sn y) (Scale 1 (-1) (mPix m V.! d))

warmMons :: [Mon] -> IO ()                    -- 起動のときに、もとの絵を作っておく
warmMons = mapM_ (\m -> case mPix m V.! 32 of { Bitmap b -> b `seq` pure (); _ -> pure () })

-- 模様の形：輪の数、花びらの数のもと、角ばり p（|x|^p + |y|^p = 1）、輪の間隔 un、5 つの色（地・色 0〜2）。半径は 1
data MonShape = MonShape { msRings, msBase :: !Int, msP, msUn :: !Double, msGround :: RGB, msCols :: [RGB] }

monShape :: [Double] -> MonShape
monShape f = MonShape nr (6 + jsRound (6 * de)) (0.72 + 1.4 * ro) (0.93 / (i2d nr + 0.45))
    (mixCol (221, 232, 231) (250, 227, 202) wa)
    [mixCol (38, 74, 122) (200, 62, 38) wa, mixCol (112, 166, 178) (230, 166, 62) wa, mixCol (54, 104, 96) (140, 44, 66) wa]
  where (ro, de, wa) = (at' f 0 0.5, at' f 1 0.5, at' f 2 0.5)
        nr = 2 + jsRound (3 * de)

-- r 番目の輪：(中心の半径, 花びらの数, 花びらの長さの半分, 太さの半分)
monRing :: MonShape -> Int -> (Double, Int, Double, Double)
monRing ms r =
  let un = msUn ms
      rc = un * (i2d r + 0.95)
      n = msBase ms + r * max 2 (jsRound (i2d (msBase ms) / 2))
  in (rc, n, un * 0.56, min (pi * rc / i2d n * 0.96) (un * 0.62))

monVector :: [Double] -> Picture              -- 多角形で描く（へこんだ花びらは、へこみのない細い 4 角形に分ける）
monVector f = Scale 0.5 0.5 (Pictures (
    Color (col (msGround ms)) (disc 1) : Color (col (c 0)) (ring 0.965 0.024)
    : [ Color (col (c r)) (Pictures (petals r)) | r <- [msRings ms - 1, msRings ms - 2 .. 0] ] ++ [Color (col (c 1)) (disc (d2f (msUn ms * 0.3)))]))
  where
    ms = monShape f
    p = msP ms
    c r = at' (msCols ms) (r `mod` 3) ink
    half = [ (spow (cos t), spow (sin t)) | k <- [0 .. 14 :: Int], let t = 2 * pi * i2d k / 28 ]
    spow u = signum u * abs u ** (2 / p)
    petals r =
      let (rc, n, a, b) = monRing ms r
          place an (u, v) = let { x = rc + a * u; y = b * v } in (d2f (x * cos an - y * sin an), d2f (x * sin an + y * cos an))
          neg (u, v) = (u, negate v)
          one an | p >= 1 = [Polygon (map (place an) (half ++ map neg (reverse (take 13 (drop 1 half)))))]
                 | otherwise = [ Polygon (map (place an) [q0, q1, neg q1, neg q0]) | (q0, q1) <- zip half (drop 1 half) ]
      in concat [ one (2 * pi * (i2d i + i2d (r `mod` 2) / 2) / i2d n) | i <- [0 .. n - 1] ]

-- 点 (x, y) の色の番号：−1 外、0 地、1〜3 色 0〜2（いちばん上に描かれるものから調べる）
monPick :: MonShape -> U.Vector (Double, Int, Double, Double) -> Double -> Double -> Int
monPick ms rs x y
  | q > 1 = -1
  | q < msUn ms * 0.3 = 2
  | abs (q - 0.965) <= 0.012 = 1
  | otherwise = go 0
  where
    !q = sqrt (x * x + y * y)
    !an = atan2 y x
    p = msP ms
    go r | r >= U.length rs = 0
         | q >= rc - a && q <= rc + a * 1.2 && any (inPetal r) [k0 - 1, k0, k0 + 1] = 1 + r `mod` 3
         | otherwise = go (r + 1)
      where (rc, n, a, b) = U.unsafeIndex rs r
            st = 2 * pi / i2d n
            off = i2d (r `mod` 2) / 2
            k0 = jsRound (an / st - off)
            inPetal _ k = let { d = an - (i2d k + off) * st; u = abs ((q * cos d - rc) / a); v = abs (q * sin d / b) } in cos d > 0 && u < 1 && v < 1 && u ** p + v ** p <= 1

-- もとの絵（256 × 256、1 画素を 2 × 2 点で調べる）：（透明度をかけた赤・緑・青, 透明度）
monMaster :: [Double] -> U.Vector (Float, Float, Float, Float)
monMaster f = U.generate (256 * 256) px
  where
    ms = monShape f
    rs = U.fromList [ monRing ms r | r <- [0 .. msRings ms - 1] ]
    tone = V.fromList (msGround ms : msCols ms)
    px i = let (yy, xx) = i `divMod` 256
           in foldl' (\(!r, !g, !b, !a) (dx, dy) ->
                case monPick ms rs ((i2d xx + dx) / 128 - 1) ((i2d yy + dy) / 128 - 1) of
                  -1 -> (r, g, b, a)
                  k -> let (cr, cg, cb) = tone V.! k in (r + cr / 4, g + cg / 4, b + cb / 4, a + 0.25)) (0, 0, 0, 0)
                [(0.25, 0.25), (0.75, 0.25), (0.25, 0.75), (0.75, 0.75)]

-- もとの絵を d × d 画素に縮める（ますの中の平均）
monSprite :: U.Vector (Float, Float, Float, Float) -> Int -> Picture
monSprite m d0 = bs `seq` Bitmap (rememberBitmap (bitmapDataOfByteString d d (BitmapFormat TopToBottom PxRGBA) bs False) bs)
  where
    d = max 8 d0
    k = 256 / i2f d :: Float
    wt v j = min (v + k) (i2f j + 1) - max v (i2f j)          -- ます [v, v + k) と、もとの画素 j の重なり
    bs = BI.unsafeCreate (d * d * 4) (\ptr -> forM_ [0 .. d - 1] (\y -> forM_ [0 .. d - 1] (\x -> do
      let !x0 = i2f x * k
          !y0 = i2f y * k
          !i1 = min 255 (ceiling (x0 + k) - 1) :: Int
          !j1 = min 255 (ceiling (y0 + k) - 1) :: Int
          go !j !i !r !g !b !a
            | j > j1 = (r, g, b, a)
            | i > i1 = go (j + 1) (floor x0) r g b a
            | otherwise = let { (cr, cg, cb, ca) = U.unsafeIndex m (j * 256 + i); !w = wt x0 i * wt y0 j }
                          in go j (i + 1) (r + cr * w) (g + cg * w) (b + cb * w) (a + ca * w)
          (r1, g1, b1, a1) = go (floor y0) (floor x0) 0 0 0 (0 :: Float)
          o = (y * d + x) * 4
          q v = fromIntegral (max 0 (min 255 (round v :: Int))) :: Word8
          un v = if a1 > 0 then q (v / a1) else 0
      pokeByteOff ptr o (un r1) >> pokeByteOff ptr (o + 1) (un g1) >> pokeByteOff ptr (o + 2) (un b1) >> pokeByteOff ptr (o + 3) (q (255 * a1 / (k * k))))))
-- ---- 特徴 → 印象の対応（この教材で決めた模型。人についての事実ではない）。x = 2·特徴 − 1 を −1〜1 として、印象 = 重みつきの和（0 がまん中）
-- ことばは、ローマ字（英語の意味）で画面に出す
impr :: [(String, String, [Double])]          -- (左のことば, 右のことば, まるみ・こまかさ・あたたかさの重み) ★
impr =
  [ ("katai (hard)", "yawarakai (soft)", [1.9, -0.2, 0.5]), ("tsumetai (cold)", "atatakai (warm)", [0.3, 0, 1.9])
  , ("shizuka (quiet)", "nigiyaka (lively)", [0, 1.7, 0.8]), ("tanjun (simple)", "fukuzatsu (complex)", [-0.3, 2.0, 0])
  , ("jimi (plain)", "hade (showy)", [-0.3, 0.8, 1.5]), ("ochitsukanai (restless)", "ochitsuku (calm)", [1.0, -1.1, -0.6])
  , ("konomashikunai (bad)", "konomashii (good)", [0.8, 0.5, 0.2]) ]

imprOf :: Int -> [Double] -> Double
imprOf q f = case (drop q impr, f) of
  ((_, _, [a, b, c]) : _, [x, y, z]) -> a * (2 * x - 1) + b * (2 * y - 1) + c * (2 * z - 1)
  _ -> 0

livelyOf :: [Double] -> Double                -- 「にぎやかさ」の本当の値（仕込んだ値）
livelyOf = imprOf 2
-- ---- 一対比較の道具：wn の i 行 j 列 = i が j に勝った回数
type Wins = V.Vector (U.Vector Double)

winZero :: Int -> Wins
winZero n = V.replicate n (U.replicate n 0)

(!.) :: Wins -> (Int, Int) -> Double
w !. (i, j) = (w V.! i) U.! j

winAdd :: Int -> Int -> Double -> Wins -> Wins    -- i 行 j 列に v を足す
winAdd i j v w = w V.// [(i, (w V.! i) U.// [(j, w !. (i, j) + v)])]

winSum :: Wins -> [Double]                    -- 行ごとの合計
winSum = map U.sum . V.toList

cells :: Int -> [(Int, Int)]                  -- 対角線をのぞいた全部のます
cells n = [ (i, j) | i <- [0 .. n - 1], j <- [0 .. n - 1], i /= j ]

pairsOf :: Int -> [(Int, Int)]                -- i < j の全部の組
pairsOf n = [ (i, j) | i <- [0 .. n - 1], j <- [i + 1 .. n - 1] ]

winSim :: [Double] -> Int -> (Double -> Double) -> Rand Wins    -- どの組も m 回ずつ
winSim v m pf = fmap fill' (mapM one (pairsOf n))
  where
    n = length v
    one (i, j) = do { let { p = pf (at' v i 0 - at' v j 0) }; c <- count p m 0; pure ((i, j), c) }
    count p k !c = if k <= 0 then pure c else do { u <- rnd; count p (k - 1) (if u < p then c + 1 else c :: Int) }
    fill' cs = V.generate n (\i -> U.generate n (\j -> i2d (sum [ if (a, b) == (i, j) then c else m - c | ((a, b), c) <- cs, (a, b) == (i, j) || (a, b) == (j, i) ])))

logistic :: Double -> Double
logistic x = 1 / (1 + exp (-x))
-- ---- グラフの道具：左上 (gx, gy)、幅 gw、高さ gh、x の範囲 gx0〜gx1、y の範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX, gY :: G -> Double -> Float
gX g v = gx g + d2f (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g
gY g v = gy g + gh g - d2f (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture   -- 枠、目盛り、横と縦の名前
plotAxes g xl yl xt yt = Pictures (
  [ cell linec panelc (gx g) (gy g) (gw g) (gh g) ]
  ++ [ note (tick v) (gX g v) (gy g + gh g + 18) dimc 14 C | v <- xt ]
  ++ [ note (tick v) (gx g - 5) (gY g v + 5) dimc 14 R | v <- yt ]
  ++ [ note xl (gx g + gw g) (gy g + gh g + 38) ink 14 R, noteFit yl (gx g) (gy g - 9) ink 14 L (gw g + 30) ])
  where tick v = headOr' [ s | d <- [0, 1, 2], let s = fmtN v d, abs (v * 10 ^ d - i2d (jsRound (v * 10 ^ d))) < 1e-6 ] (fmtN v 2)
        headOr' xs d = fromMaybe d (listToMaybe xs)

drawCurve :: G -> [(Double, Double)] -> RGB -> Float -> Picture
drawCurve g ps c sw = lineP sw c [ (gX g x, gY g y) | (x, y) <- ps, isFin y ]

legendRow :: Float -> Float -> [(RGB, String)] -> Picture              -- 色と名前を横に並べる
legendRow x0 y its = Pictures [ Pictures [seg 4 c x (y - 5) (x + 18) (y - 5), note s (x + 24) y ink 14 L] | ((c, s), x) <- zip its (scanl (\x (_, s) -> x + 44 + textW s 14) x0 its) ]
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
selfTestLine rs = "Self-test " ++ (if all snd rs then "OK " else "FAIL ") ++ show (length (filter snd rs)) ++ " / " ++ show (length rs)

drawSelfTest :: Env -> Picture                -- 右下に小さく
drawSelfTest env = note (selfTestLine selfTest ++ "   synthetic ratings") (envW env - 24) (envH env - 12) (if all snd selfTest then okc else badc) 14 R
