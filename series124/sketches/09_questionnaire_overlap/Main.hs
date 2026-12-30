-- ============================================
-- 09 似た質問 ─ ロボットの印象を、5 つの尺度 × 3 問で聞いた。答えの相関を、15 × 15 のキルトにならべると、色のそろった大きな布が見えてくる。
-- 尺度は 5 つでも、答えを動かしているもの（因子）は 2 つかもしれない。似た尺度を足すと、同じものを 2 度数えてしまう。
-- 因子の数は、固有値を「でたらめな答えの固有値」とくらべて数える（平行分析）。植えた答えは 2・3・5 のどれか。ことばも重なりの強さも、この教材で決めた模型。
-- 1〜3 植えた因子の数　← → 似た尺度どうしの重なり　↑↓ 答えた人の数　N 別の人たち　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at, arc)
import qualified Art as A
import Control.Monad (foldM, forM_, unless, when)
import Control.Monad.ST (runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (foldl', sortBy, transpose)
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

scales :: [String]                            -- 人らしさ、生き物らしさ、好ましさ、かしこさ、安心感
scales = ["Humanlike", "Lifelike", "Likeable", "Smart", "Safe"]

plans :: [(String, [Int])]                    -- ★ 尺度ごとの、かくれた因子の番号
plans = [("2 factors planted", [0, 0, 1, 1, 1]), ("3 factors planted", [0, 0, 1, 2, 1]), ("5 factors planted", [0, 1, 2, 3, 4])]

planOf :: Int -> [Int]
planOf p = snd (at' plans p ("", [0, 1, 2, 3, 4]))

factorsOf :: Int -> Int                       -- 植えた因子の数
factorsOf p = maximum (planOf p) + 1

loadW :: Double                               -- ★ 1 問が尺度の中身を写す強さ
loadW = 0.8

qn :: Int                                     -- 質問の数
qn = 15

-- ---- 合成の答え：因子 → 尺度 → 質問
answers :: Int -> Double -> Int -> Int -> [[Double]]
answers p over n seed = withSeed (9900 + seed * 13 + p) (replicateR n person)
  where
    person = do
      f <- randnVec 5
      ss <- fmap U.fromList (mapM (\k -> fmap (\z -> sqrt over * (f U.! k) + sqrt (1 - over) * z) randn) (planOf p))
      mapM (\q -> fmap (\z -> loadW * (ss U.! (q `div` 3)) + sqrt (1 - loadW * loadW) * z) randn) [0 .. qn - 1]

columns :: [[Double]] -> [U.Vector Double]    -- 質問ごとの答え
columns ds = [ U.fromList c | c <- transpose ds ]

type Mat = [[Double]]

corrMat :: [U.Vector Double] -> Mat           -- 列どうしの相関
corrMat cs = [ [ U.sum (U.zipWith (*) a b) / i2d (U.length a) | b <- zs ] | a <- zs ]
  where
    zs = map std cs
    std c = let { n = i2d (U.length c); m = U.sum c / n; v = U.sum (U.map (\q -> (q - m) * (q - m)) c) / n; s = if v > 0 then sqrt v else 1 } in U.map (\q -> (q - m) / s) c

eig :: Mat -> [Double]                        -- 対称行列の固有値（ヤコビ法：回転で、対角の外を消していく）。大きい順
eig m0 = sortBy (flip compare) [ done U.! (i * n + i) | i <- [0 .. n - 1] ]
  where
    n = length m0
    done = runST (do
      m <- U.thaw (U.fromList (concat m0))
      let g i j = M.read m (i * n + j)
          put i j = M.write m (i * n + j)
          sweep k = when (k < (30 :: Int)) (do { off <- foldM turn 0 [ (p, q) | p <- [0 .. n - 1], q <- [p + 1 .. n - 1] ]; unless (off < 1e-20) (sweep (k + 1)) })
          turn off (p, q) = do
            x <- g p q
            when (abs x >= 1e-14) (do
              a <- g p p
              b <- g q q
              let { th = (b - a) / (2 * x); t = (if th >= 0 then 1 else -1) / (abs th + sqrt (th * th + 1)); c = 1 / sqrt (t * t + 1); s = t * c }
              forM_ [0 .. n - 1] (\k -> do { u <- g k p; v <- g k q; put k p (c * u - s * v); put k q (s * u + c * v) })
              forM_ [0 .. n - 1] (\k -> do { u <- g p k; v <- g q k; put p k (c * u - s * v); put q k (s * u + c * v) }))
            pure $! off + x * x
      sweep 0
      U.freeze m)

chance :: Int -> [Double]                     -- でたらめな答え 20 組の、いちばん大きい固有値
chance n = foldl' (zipWith max) (replicate qn 0) (withSeed (31 + n) (replicateR 20 (fmap (\v -> eig (corrMat [ U.generate n (\i -> v U.! (i * qn + j)) | j <- [0 .. qn - 1] ])) (randnVec (n * qn)))))

alphaOf :: [U.Vector Double] -> Double        -- クロンバックの α = k/(k−1) × (1 − 問ごとの分散の和 ÷ 合計の分散)
alphaOf cs = 1.5 * (1 - sumOf (map var cs) / var (total cs))
  where var = varOf . U.toList

total :: [U.Vector Double] -> U.Vector Double
total cs = foldl' (U.zipWith (+)) (U.replicate (maybe 0 U.length (listToMaybe cs)) 0) cs

data Stat = Stat { rmat, smat :: !Mat, eigs, chances :: ![Double], found :: !Int, alphas :: ![Double] }

readStat :: [Double] -> [[Double]] -> Stat    -- でたらめな答えの線と、答えから
readStat c ds = Stat r (corrMat (map total groups)) e c (length (takeWhile id (zipWith (>) e c))) (map alphaOf groups)
  where
    cs = columns ds
    r = corrMat cs
    e = eig r
    groups = [ take 3 (drop (j * 3) cs) | j <- [0 .. 4] ]

data World = World { plan0 :: !Int, over0 :: !Double, n0, seed0 :: !Int, sheets :: ![[Double]], stat :: !Stat, shown, clock :: !Double, auto :: !Bool, memo :: ![(Int, [Double])] }

start09 :: World
start09 = ask (World 0 0.9 200 1 [] (Stat [] [] [] [] 0 []) 0 0 True [])

ask :: World -> World                         -- 答えてもらう（でたらめな答えの線は、人数ごとに 1 度だけ計算）
ask w = w { sheets = ds, stat = readStat c ds, shown = 0, memo = if isJust old then memo w else (n0 w, c) : memo w }
  where { ds = answers (plan0 w) (over0 w) (n0 w) (seed0 w); old = lookup (n0 w) (memo w); c = fromMaybe (chance (n0 w)) old }

main :: IO ()
main = runSketch (sketch "124-09 Questions that overlap" start09)
  { skBack = col sky
  , skStart = \_ -> printSelfTest selfTest >> pure start09
  , skStep = \_ dt w -> pure (demo w { clock = clock w + frameDt dt, shown = shown w + frameDt dt * 0.7 })
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "questionnaire-overlap" env (scene env w) >> pure w
      k -> pure (maybe (onKey k w) (\p -> maybe w (\i -> ask w { auto = False, plan0 = i }) (chipHit (map fst plans) 44 97 p)) (clickOf env ev)) }

demo :: World -> World                        -- 自動デモ
demo w = if not (auto w) || (p == plan0 w && o == over0 w) then w else ask w { plan0 = p, over0 = o }
  where (p, o) = at' [(0, 0.9), (1, 0.9), (2, 0.9), (0, 0.2)] (floorI (clock w / 9) `mod` 4) (0, 0.9)

onKey :: Btn -> World -> World
onKey k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start09
  ArrR -> ask m { over0 = min 1 (i2d (jsRound (over0 w * 10 + 1)) / 10) }
  ArrL -> ask m { over0 = max 0 (i2d (jsRound (over0 w * 10 - 1)) / 10) }
  ArrU -> ask m { n0 = min 400 (n0 w + 20) }
  ArrD -> ask m { n0 = max 20 (n0 w - 20) }
  Ch 'n' -> ask m { seed0 = seed0 w + 1 }
  _ | digitOf k >= 1 && digitOf k <= 3 -> ask m { plan0 = digitOf k - 1 }
    | otherwise -> w
  where m = w { auto = False }

-- ---- 画面
scene :: Env -> World -> Picture
scene env w = view env
  [ townBg env, hudTitle env "Questions that overlap" "1-3 planted factors   LEFT RIGHT overlap of similar scales   UP DOWN number of people   N other people   A auto   R restart   S save"
  , quilt env (30, 84, lw, h) w, side (48 + lw, 84, wd - lw - 18, h) w, autoBadge env (auto w), drawSelfTest env ]
  where { wd = envW env - 60; lw = wd * 0.62; h = envH env - 124 }

tint :: Double -> RGB
tint r = if r >= 0 then mixCol (250, 240, 218) ren r else mixCol (250, 240, 218) sora (-r)

quilt :: Env -> Box -> World -> Picture
quilt env (x, y, w, h) st = Pictures (
  [ sheet x y w h "", drawChips (map fst plans) (plan0 st) (x + 14) (y + 13), keepPic (show ("quilt", qx, qy, sz, plan0 st, over0 st, n0 st, seed0 st)) (Pictures cloth) ]
  ++ [ say s (qx + (i2f j * 3 + 1.5) * cs) (qy - 9) ink 14 C | (j, s) <- ixs scales ]
  ++ [ robotSide (lx + lw * 0.3) (y + 210) 126 1 0.8, personSide (lx + lw * 0.76) (y + 214) 118 (five (i0 `mod` 5)) (-1) Nothing, say ("Answers of person " ++ show (i0 + 1)) lx y1 ink 14 L ]
  ++ concat [ say s lx yy dimc 14 L : concat [ [ dotA 255 linec cx cy 7, if k == v && i2d (j * 3 + q) / i2d qn < u * 1.6 then dotA 255 ren cx cy 10 else Blank ]
                | q <- [0 .. 2], let v = max 1 (min 5 (jsRound (3 + at' row (j * 3 + q) 0 * 1.1))), k <- [1 .. 5], let { cx = lx + 10 + i2f (k - 1) * (lw / 5); cy = yy + 10 + i2f q * 11 } ]
            | (j, s) <- ixs scales, let yy = y1 + 28 + i2f j * 56 ]
  ++ [ sayFit "deep colour = answers move together.   A big square = one factor" qx (qy + sz + 26) dimc 14 L sz ])
  where
    sz = min (h - 120) (w * 0.62)
    cs = sz / i2f qn
    qx = x + w - sz - 22
    qy = y + 78
    i0 = floorI (shown st) `mod` n0 st
    row = at' (sheets st) i0 []
    u = shown st - i2d (floorI (shown st))
    lx = x + 20
    lw = qx - lx - 22
    y1 = y + 246
    cloth = roundA 255 (mixCol kara ink 0.1) 8 (qx - 5) (qy - 5) (sz + 10) (sz + 10)
      : concat [ [ boxA 255 c cx cy cs cs, if odd (i `div` 3 + j `div` 3) then polyA 255 l [(cx + cs / 2, cy + 3), (cx + cs - 3, cy + cs / 2), (cx + cs / 2, cy + cs - 3), (cx + 3, cy + cs / 2)] else dotA 255 l (cx + cs / 2) (cy + cs / 2) (cs * 0.6) ]
               | (i, r) <- ixs (rmat (stat st)), (j, v) <- ixs r, let { c = tint v; l = mixCol c (255, 255, 255) 0.22; cx = qx + i2f j * cs; cy = qy + i2f i * cs } ]
      ++ concat [ [ dashSeg 255 3 panelc (qx + q) qy (qx + q) (qy + sz), dashSeg 255 3 panelc qx (qy + q) (qx + sz) (qy + q) ] | i <- [1 .. 4], let q = i * 3 * cs ]

side :: Box -> World -> Picture
side (x, y, w, h) st = Pictures (
  [ sheet x y w h "Eigenvalues, and the line of random answers", plotAxes g "eigenvalue number" "" [1 .. 8] (filter (< gy1 g) [0, 2, 4, 6]) ]
  ++ [ roundA 255 (if i < found s then ren else (206, 190, 164)) 4 (gX g (i2d i + 1) - bw / 2) yy bw (gy g + gh g - yy) | (i, e) <- ixs (take 8 (eigs s)), let yy = gY g e ]
  ++ [ drawCurve g ink 2.5 (zip [1 ..] (take 8 (chances s))), say "line = random answers (max of 20)" (gx g + gw g - 4) (gy g + 18) ink 14 R
     , say ("counted " ++ show (found s) ++ "   planted " ++ show wantN) (x + 18) y1 (if found s == wantN then okc else rend) 17 L, say "What is inside the total of all 5" (x + 18) (y1 + 32) ink 14 L ]
  ++ concat [ [ roundA 255 (five i) 5 xx (y1 + 42) (ww - 3) 26, sayFit ("factor " ++ show (i + 1) ++ " x " ++ show c) (xx + ww / 2 - 1) (y1 + 60) (if i == 4 then ink else panelc) 14 C (ww - 6) ]
            | i <- [0 .. wantN - 1], let { c = length (filter (== i) fs); ww = (w - 36) * i2f c / 5; xx = x + 18 + (w - 36) * i2f (length (filter (< i) fs)) / 5 } ]
  ++ [ say (if wantN < 5 then "The same thing is counted many times" else "All 5 are different things") (x + 18) (y1 + 88) (if wantN < 5 then rend else okc) 14 L, say "Cronbach alpha: agreement inside a scale" (x + 18) y2 ink 14 L ]
  ++ concat [ [ say n (x + 18) yy ink 14 L, hbar (x + 116) (yy - 10) (w - 176) 10 a (five (at' fs j 0)), say (fmtN a 2) (x + w - 18) yy ink 14 R ] | (j, (n, a)) <- ixs (zip scales (alphas s)), let yy = y2 + 24 + i2f j * 22 ]
  ++ [ sayFit "A high alpha does not mean it differs from the next scale" (x + 18) (y2 + 142) dimc 14 L (w - 36), sayFit ("overlap " ++ fmtN (over0 st) 2 ++ "   " ++ show (n0 st) ++ " synthetic people") (x + 18) (y + h - 16) ink 14 L (w - 36) ])
  where
    s = stat st
    fs = planOf (plan0 st)
    wantN = factorsOf (plan0 st)
    g = G (x + 42) (y + 58) (w - 60) (h * 0.27) 0.4 8.6 0 (max 4 (at' (eigs s) 0 0 * 1.1))
    bw = gw g / 11
    y1 = gy g + gh g + 62
    y2 = y1 + 120

-- ---------- やってみよう ----------
-- 1. 1 のとき、キルトに大きな四角はいくつ見える？
-- 2. ← で重なりをへらすと、数えた因子は、いつ 5 になる？
-- 3. ↓ で 20 人にすると、数え方はどれくらいあてになる？　N で何度もためそう
-- 4. ★ loadW を 0.5 にすると、キルトと α はどう変わる？
-- 5. 「人らしさ」と「生き物らしさ」を別々に知りたいとき、質問の文をどう変える？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("相関のキルトは対称で、対角は 1、どれも −1〜1", and [ near (at' (at' m i []) i 0) 1 1e-9 && near v (at' (at' m j []) i 0) 1e-12 && abs v <= 1 + 1e-9 | (_, r) <- rs, let m = rmat r, (i, a) <- ixs m, (j, v) <- ixs a ])
  , ("固有値は 0 以上（半正定値）", and [ minOf (eigs r) >= -1e-9 | (_, r) <- rs ])
  , ("固有値の合計は、質問の数 15", and [ near (sumOf (eigs r)) (i2d qn) 1e-8 | (_, r) <- rs ])
  , ("植えた因子の数 2・3・5 が、どれもほとんど当たる", and [ length (filter (\(q, r) -> q == p && found r == factorsOf p) rs) >= 5 | p <- [0 .. 2] ])
  , ("α が、式 3r ÷ (1 + 2r) に近い", and [ abs (v - want) <= 0.09 | (_, r) <- rs, v <- alphas r ])
  , ("固有値の計算が、知られた答え（2、2 ± √2）に合う", and (zipWith (\a b -> near a b 1e-10) (eig [[2, 1, 0], [1, 2, 1], [0, 1, 2]]) [2 + sqrt 2, 2, 2 - sqrt 2]))
  , ("重なりを 0 にすると、5 つに分かれる", found (readStat c200 (answers 0 0 200 3)) == 5)
  , ("似た尺度どうしは相関が高く、ちがう因子とは低い", let { s = smat (readStat [] (answers 0 0.9 400 5)); c i j = at' (at' s i []) j 0 } in c 0 1 > 0.6 && abs (c 0 2) < 0.25) ]
  where
    c200 = chance 200
    rs = [ (p, readStat c200 (answers p 0.9 200 (40 + s))) | p <- [0 .. 2], s <- [1 .. 6] ]
    want = let r = loadW * loadW in 3 * r / (1 + 2 * r)

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（絵本の町：クリーム色の空、れんが、びんの緑、からし色 = ロボット）
type RGB = (Float, Float, Float)

sky, panelc, ink, dimc, linec, ren, rend, palr, bin, bind, palg, kara, karad, palk, sora, pals, sumi, okc, badc :: RGB
sky = (250, 241, 220)                         -- 空
panelc = (255, 251, 241)                      -- 紙
ink = (60, 46, 42)                            -- 文字
dimc = (108, 92, 82)                          -- 小さい文字
linec = (228, 214, 188)
ren = (192, 88, 60)                           -- れんが
rend = (152, 56, 34)
palr = (246, 216, 200)
bin = (40, 96, 78)                            -- びんの緑
bind = (22, 72, 56)
palg = (208, 224, 208)
kara = (224, 168, 54)                         -- からし（ロボット）
karad = (138, 90, 8)
palk = (251, 232, 184)
sora = (104, 150, 176)                        -- 空の青
pals = (212, 228, 234)
sumi = (146, 98, 130)                         -- すみれ
okc = (30, 100, 70)
badc = (176, 44, 36)

five :: Int -> RGB                            -- 見分ける 5 色
five i = at' [ren, bin, sora, sumi, kara] (i `mod` 5) kara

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
box x y w h = Pictures [roundA 255 (250, 243, 228) 4 x y w h, Color (col linec) (poly (roundPts 4 x y w h))]
panelBox x y w h = panelR 6 x y w h

panelR :: Float -> Float -> Float -> Float -> Float -> Picture
panelR r x y w h = Pictures [Color (col panelc) (Polygon ps), Color (col linec) (poly ps)]
  where ps = roundPts r x y w h

roundPts :: Float -> Float -> Float -> Float -> Float -> [(Float, Float)]
roundPts r0 x y w h = [ (cx + r * cos a, cy + r * sin a)
    | (cx, cy, q) <- [(x + w - r, y + h - r, 0), (x + r, y + h - r, 1), (x + r, y + r, 2), (x + w - r, y + r, 3)], k <- [0 .. m], let a = (q + i2f k / i2f m) * pi / 2 ]
  where { r = max 0 (min r0 (min w h / 2)); m = if r > 14 then 9 else 5 :: Int }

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

-- 時間のかかる絵を、名前をつけて取っておく（同じ大きさなら 1 回だけ作る。40 枚まで）
picBox :: IORef [(String, Picture)]
picBox = unsafePerformIO (newIORef [])
{-# NOINLINE picBox #-}

keepPic :: String -> Picture -> Picture
keepPic k p = unsafePerformIO (atomicModifyIORef' picBox (\m -> case lookup k m of { Just q -> (m, q); Nothing -> (take 40 ((k, p) : m), p) }))
{-# NOINLINE keepPic #-}

-- 絵本の町のうしろ絵：空、屋根の列、丘
townBg :: Env -> Picture
townBg env = keepPic (show ("town", w, h)) (Pictures (
  [ boxA 255 (mixCol (252, 246, 230) (244, 226, 190) ((i2d k + 0.5) / 60)) 0 (i2f k * h / 60) w (h / 60 + 0.6) | k <- [0 .. 59 :: Int] ]
  ++ [ dotA 60 kara (w - 70) 34 60 ]
  ++ concat [ [ boxA 24 c x (60 - q) d q, polyA 24 c [(x - 3, 60 - q), (x + d + 3, 60 - q), (x + d / 2, 48 - q)] ]
            | i <- [0 .. 25 :: Int], let { x = w * 0.42 + i2f i * w * 0.026; q = 14 + i2f ((i * 7) `mod` 5) * 5; d = w * 0.024; c = at' [ren, bin, kara, sora] ((i * 3) `mod` 4) ren } ]
  ++ [ under' 30 bin h [ (x, h - 34 - 16 * sin (x / 170) - 8 * sin (x / 61)) | i <- [0 .. ceiling (w / 20) :: Int], let x = 20 * i2f i ] ]))
  where { w = envW env; h = envH env }

-- 左上の見出し（小さな家の印）と、操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ boxA 255 kara 31 31 20 15, polyA 255 ren [(27, 32), (55, 32), (41, 18)], boxA 255 bin 37 37 8 9, say t 64 41 ink 21 L, sayFit s 30 68 dimc 14 L (envW env - 60) ]

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 206) (envH env - 14) (if on then rend else dimc) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> Picture     -- 切り紙のような 1 枚の紙（最後は見出し）
sheet x y w h ttl = Pictures [ roundA 30 ink 12 (x + 4) (y + 5) w h, roundA 255 panelc 12 x y w h, if null ttl then Blank else sayFit ttl (x + 16) (y + 25) ink 15 L (w - 28) ]

under' :: Float -> RGB -> Float -> [(Float, Float)] -> Picture     -- 折れ線（左から右）より下、y = yb までを塗る
under' a c yb ps = Color (colA a c) (Pictures (zipWith (\(x1, y1) (x2, y2) -> Polygon [(x1, y1), (x2 + e, y2), (x2 + e, yb), (x1, yb)]) ps (drop 1 ps)))
  where e = if a >= 255 then 0.6 else 0                              -- 不透明な色なら、少し重ねて、つぎ目を見えなくする

type Box = (Float, Float, Float, Float)       -- 左・上・幅・高さ

inBox :: (Float, Float) -> Box -> Bool        -- 点が四角の中か
inBox (mx, my) (x, y, w, h) = mx >= x && my >= y && mx < x + w && my < y + h

mouseP :: Env -> (Float, Float)               -- いまのマウスの位置（p5.js の mouseX, mouseY）
mouseP env = mouseXY env (envMouse env)

motionOf, releaseOf :: Event -> Bool          -- マウスが動いた、左ボタンを離した
motionOf ev = case ev of { EventMotion _ -> True; _ -> False }
releaseOf ev = case ev of { EventKey (MouseButton LeftButton) Up _ _ -> True; _ -> False }

legend :: Float -> Float -> [(RGB, String)] -> Picture     -- 線の色と名前
legend x y its = Pictures [ Pictures [seg 255 3 c x yy (x + 18) yy, say s (x + 26) (yy + 5) ink 14 L] | (i, (c, s)) <- ixs its, let yy = y + 20 * i2f i ]

pc :: Double -> String                        -- 割合をパーセントで（四捨五入）
pc v = show (jsRound (100 * v)) ++ " %"

pct :: Double -> String                       -- パーセントの数だけ
pct v = show (jsRound (100 * v))

rowKV :: Float -> Float -> Float -> String -> String -> RGB -> Picture      -- 左に名前、右に値（左はし、右はし、文字の線）
rowKV x r y nm v c = Pictures [ sayFit nm x y dimc 14 L (r - x - textW v 15 - 10), say v r y c 15 R ]

triA :: Float -> RGB -> Float -> Float -> Float -> Float -> Float -> Float -> Picture   -- 三角
triA a c x1 y1 x2 y2 x3 y3 = Color (colA a c) (Polygon [(x1, y1), (x2, y2), (x3, y3)])

turnOf :: Double -> Double -> Double -> Maybe Int   -- 自動デモの番：per 秒ごとの切りかわりを、いまの dt 秒でまたいだら、次の番号
turnOf per clock dt = let r = floorI ((clock + dt) / per) in if r /= floorI (clock / per) then Just r else Nothing

r1, r2 :: Double -> Double                    -- 小数 1 桁、2 桁に丸める
r1 v = i2d (jsRound (v * 10)) / 10
r2 v = i2d (jsRound (v * 100)) / 100

sgn :: Double -> Int -> String                -- ＋の符号つきの数
sgn v d = (if v >= 0 then "+" else "") ++ fmtN v d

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

count :: Int -> Rand Bool -> Rand Int         -- n 回ためして、True になった回数
count n m = go n 0
  where go k !c = if k <= 0 then pure c else do { b <- m; go (k - 1) (if b then c + 1 else c) }

rndRange :: Double -> Double -> Rand Double   -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd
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
-- ---- えらぶ札（クリックでも選べる。番号つき）
chipBoxes :: [String] -> Float -> Float -> [Box]
chipBoxes items x y = [ (l, y, w, 28) | (l, w) <- zip (scanl (\a w -> a + w + 8) x ws) ws ]
  where ws = [ textW (show i ++ " " ++ s) 14 + 24 | (i, s) <- zip [1 :: Int ..] items ]

drawChips :: [String] -> Int -> Float -> Float -> Picture     -- sel = 選んでいる番号（0 から）
drawChips items sel x y = Pictures [ Pictures [ roundA 255 linec 14 (l - 0.5) (t - 0.5) (w + 1) (h + 1), roundA 255 (if i == sel then ink else panelc) 14 l t w h, say (show (i + 1) ++ " " ++ s) (l + 12) (t + 19) (if i == sel then panelc else ink) 14 L ] | (i, (s, (l, t, w, h))) <- ixs (zip items (chipBoxes items x y)) ]

chipHit :: [String] -> Float -> Float -> (Float, Float) -> Maybe Int     -- クリックした札
chipHit items x y p = listToMaybe [ i | (i, b) <- ixs (chipBoxes items x y), inBox p b ]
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
-- ---- 絵の道具：町の人とロボット。Side = 横から（(x, y) = 足もと、s = 高さ）、Top = 上から（k = 1 m のピクセル数、th = 向き）
hair, skin :: RGB
hair = (84, 60, 50)
skin = (240, 210, 180)

personSide :: Float -> Float -> Float -> RGB -> Int -> Maybe Double -> Picture   -- 横から見た人。dir = −1 左向き、1 右向き、0 正面、最後は足の動き
personSide x y s c dir gait = Pictures
  [ ell 28 ink x y (s * 0.5) (s * 0.08)
  , capSeg 255 (s * 0.07) ink (x - s * 0.045) (y - s * 0.3) (x - s * 0.055 - q) (y - s * 0.03), capSeg 255 (s * 0.07) ink (x + s * 0.045) (y - s * 0.3) (x + s * 0.055 + q) (y - s * 0.03)
  , polyA 255 c [(x - s * 0.085, y - s * 0.7), (x + s * 0.085, y - s * 0.7), (x + s * 0.19, y - s * 0.24), (x - s * 0.19, y - s * 0.24)]
  , roundA 255 dk (s * 0.02) (x - s * 0.1) (y - s * 0.715) (s * 0.2) (s * 0.05), capSeg 255 (s * 0.05) dk (x + d * s * 0.03) (y - s * 0.62) (x + d * s * 0.1 + q * 0.5) (y - s * 0.4)
  , ell 255 skin x (y - s * 0.84) (s * 0.25) (s * 0.26), polyA 255 hair (arcPts (x - d * s * 0.015) (y - s * 0.86) (s * 0.28) (s * 0.27) pi (2 * pi))
  , ell 255 ink (x + d * s * 0.05 - s * 0.035) (y - s * 0.83) (s * 0.022) (s * 0.03), ell 255 ink (x + d * s * 0.05 + s * 0.035) (y - s * 0.83) (s * 0.022) (s * 0.03) ]
  where { q = maybe 0 (d2f . sin) gait * s * 0.1; d = i2f dir; dk = mixCol c ink 0.3 }

robotSide :: Float -> Float -> Float -> Int -> Double -> Picture     -- 横から見たロボット：からし色のポストのような形に、葉っぱのアンテナ。lit = むねの明かり 0〜1
robotSide x y s dir lit = Pictures
  [ ell 28 ink x y (s * 0.62) (s * 0.08), dotA 255 ink (x - w * 0.28) (y - s * 0.06) (s * 0.13), dotA 255 ink (x + w * 0.28) (y - s * 0.06) (s * 0.13)
  , seg 255 (max 1.3 (s * 0.022)) ink x (y - s * 0.86) x (y - s * 0.96), turnAt x (y - s * 0.96) (-0.5) [ell 255 bin (s * 0.05) 0 (s * 0.12) (s * 0.06)]
  , roundA 255 kara (w * 0.42) (x - w / 2) (y - s * 0.86) w (s * 0.7), roundA 255 kara (s * 0.05) (x - w / 2) (y - s * 0.4) w (s * 0.3)
  , boxA 255 (mixCol kara ink 0.18) (x - w / 2) (y - s * 0.4) w (s * 0.035), roundA 255 panelc (s * 0.09) (x - w * 0.36 + d * w * 0.06) (y - s * 0.74) (w * 0.72) (s * 0.27)
  , ell 255 ink (x + d * w * 0.14 - w * 0.15) (y - s * 0.61) (s * 0.045) (s * 0.075), ell 255 ink (x + d * w * 0.14 + w * 0.15) (y - s * 0.61) (s * 0.045) (s * 0.075)
  , dotA 255 (mixCol (mixCol kara ink 0.45) (255, 246, 190) lit) x (y - s * 0.27) (s * 0.1)
  , capSeg 255 (s * 0.05) arm (x - w * 0.5) (y - s * 0.36) (x - w * 0.62) (y - s * 0.22), capSeg 255 (s * 0.05) arm (x + w * 0.5) (y - s * 0.36) (x + w * 0.62) (y - s * 0.22) ]
  where { d = i2f dir; w = s * 0.5; arm = mixCol kara ink 0.25 }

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
