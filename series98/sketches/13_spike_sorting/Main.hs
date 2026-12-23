-- ============================================
-- 13 スパイクを仕分ける ─ 1 本の細い電極には、近くの 2〜3 個の細胞のスパイクがまざって入る（細胞の外で測るので、大きさは数十〜百数十 µV）。
-- ① 検出：ノイズの大きさ σ を「絶対値の中央値 / 0.6745」で見積もり、−4.5σ より下がった所をスパイクとする
-- ② 切り出し：谷の位置をそろえて、前 0.5 ms・後 1 ms（30 点）を切り出す
-- ③ 特徴：30 点の波形を、ばらつきがいちばん大きい 2 つの向き（主成分 PC1・PC2）の 2 つの数にまとめる
-- ④ まとまりに分ける：2 つの数の平面で、k 平均法で k 個のまとまりに分ける → 「どの細胞のスパイクか」
-- 信号は全部ここで合成したもの（サンプリング 20 kHz、種つき）なので、正解とくらべて正答率が出せる。
-- 主成分分析はシリーズ 60、k 平均法はシリーズ 61 でくわしく。ここでは最小限の実装。
-- 2・3 細胞の数　↑↓ ノイズの大きさ　O スパイクの重なりを 許す／作らない　N 新しい種　スペース 流れを止める　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.Fixed (mod')
import Data.List (foldl', sort, sortBy)
import Data.Ord (comparing)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Int (Int32)
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

fs13, dur13, thresh13, gap13 :: Double
fs13 = 20000                                  -- サンプリング周波数 [Hz]（1 点 = 0.05 ms）
dur13 = 6                                     -- ★ 記録の長さ [s]
thresh13 = 4.5                                -- ★ しきい値は σ の何倍か
gap13 = 2.5                                   -- 重なりを作らないとき、スパイクどうしを最低これだけ離す [ms]

pre13, snip13, winN13 :: Int
pre13 = 10                                    -- 切り出し：谷の前 10 点（0.5 ms）、全部で 30 点（1.5 ms）
snip13 = 30
winN13 = 3000                                 -- 画面に出すのは 150 ms（3000 点）

-- 細胞ごとの波形：谷の深さ [µV]・谷の幅 [ms]、あとの山の高さ [µV]・おくれ [ms]・幅 [ms]、発火の速さ [Hz]
data Unit = Unit { uAmp, uWid, uPos, uLag, uWid2, uHz :: !Double }

units13 :: [Unit]                             -- ★
units13 =
  [ Unit { uAmp = -160, uWid = 0.12, uPos = 50, uLag = 0.35, uWid2 = 0.20, uHz = 7 }
  , Unit { uAmp = -95, uWid = 0.25, uPos = 30, uLag = 0.60, uWid2 = 0.30, uHz = 5 }
  , Unit { uAmp = -60, uWid = 0.15, uPos = 55, uLag = 0.30, uWid2 = 0.15, uHz = 8 } ]

unitShape :: Unit -> Double -> Double         -- 1 個のスパイクの波形 [µV]
unitShape u t = uAmp u * bump (t / uWid u) + uPos u * bump ((t - uLag u) / uWid2 u)
  where bump z = exp (-0.5 * z * z)

-- 合成した記録と、正解（谷の番号, 細胞の番号）
data Rec = Rec { rX :: !(U.Vector Double), rTruth :: [(Int, Int)] }

-- 乱数の順番：細胞ごとの発火の時刻 → 全サンプルのノイズ
makeRecording :: Int -> Double -> Int -> Double -> Bool -> Rec
makeRecording nU noiseSd seed durS allowOverlap = withSeed seed $ do
  evs <- mapM (\(u, un) -> fmap (\ts -> [ (jsRound (t * fs13), u) | t <- ts, t > 0.01 ]) (rndExp (uHz un) >>= fires (uHz un))) (zip [0 ..] (take nU units13))
  noise <- randnV n
  let truth = thin (sort (concat evs))
      shapes = [ (i + k, unitShape un (i2d k * 1000 / fs13)) | (i, u) <- truth, un <- take 1 (drop u units13), k <- [-12 .. 32] ]
      clean = U.accum (\a b -> f32 (a + b)) (U.replicate n 0) shapes
  pure (Rec (U.zipWith (\a z -> f32 (a + noiseSd * z)) clean noise) truth)
  where
    n = jsRound (durS * fs13)
    fires hz t | t < durS - 0.01 = do
                   d <- rndExp hz
                   fmap (t :) (fires hz (t + (0.003 + d)))   -- 不応期 3 ms
               | otherwise = pure []
    thin evs | allowOverlap = evs
             | otherwise = go (-1000000) evs
    go _ [] = []
    go lst (e@(i, _) : es) | i2d (i - lst) >= (gap13 / 1000) * fs13 = e : go i es
                           | otherwise = go lst es

f32 :: Double -> Double                       -- p5.js 版の Float32Array と同じ丸め
f32 v = realToFrac (realToFrac v :: Float)

-- 中央値からノイズの標準偏差を見積もる（スパイクにひっぱられにくい）。10 点に 1 点だけ使う
noiseSigma :: U.Vector Double -> Double
noiseSigma x = at' (sort a) (length a `div` 2) 0 / 0.6745
  where a = [ abs (ix x i) | i <- [0, 10 .. U.length x - 1] ]

-- しきい値より下がったら、そこから 1 ms の中のいちばん深い点を谷とする。谷から 1.5 ms は次を探さない
detectSpikes :: U.Vector Double -> Double -> [Int]
detectSpikes x thr = go pre13
  where
    n = U.length x
    go !i | i >= n - snip13 = []
          | ix x i < thr = let m = foldl' (\b k -> if ix x k < ix x b then k else b) i [i + 1 .. i + 20]
                           in [ m | m + snip13 - pre13 < n ] ++ go (m + snip13)
          | otherwise = go (i + 1)

data Pca = Pca { pMu :: !(U.Vector Double), pVecs :: [U.Vector Double], pVars :: [Double] }

dotV :: U.Vector Double -> U.Vector Double -> Double
dotV a b = U.sum (U.zipWith (*) a b)

-- 共分散行列を作り、べき乗法で大きい順に 2 つの固有ベクトルを求める
topTwoPCs :: [U.Vector Double] -> Pca
topTwoPCs snips = Pca mu [v1, v2] [l1, l2]
  where
    d = snip13
    m = i2d (length snips)
    mu = foldl' (U.zipWith (\a s -> a + s / m)) (U.replicate d 0) snips
    cov = foldl' (\c s -> let a = U.zipWith (-) s mu in U.imap (\q v -> let (i, j) = q `divMod` d in v + (U.unsafeIndex a i * U.unsafeIndex a j) / m) c) (U.replicate (d * d) 0) snips
    (v1, l1) = power 1 []
    (v2, l2) = power 2 [v1]
    power :: Double -> [U.Vector Double] -> (U.Vector Double, Double)
    power c done = let (v, lam) = loop (300 :: Int) (U.generate d (\i -> (1 + (0.37 * i2d i * c) `mod'` 1.3))) 0 in (signed v, lam)   -- 決まった出発点
      where
        loop 0 !v !lam = (v, lam)
        loop k v _ =
          let u = foldl' (\q p -> let dp = dotV q p in U.zipWith (\a b -> a - dp * b) q p) v done   -- 前の向きの成分を引く
              w = U.generate d (\i -> dotV (U.slice (i * d) d cov) u)
              lam = sqrt (dotV w w)
          in if lam > 1e-12 then loop (k - 1) (U.map (/ lam) w) lam else (u, lam)
    signed v = if ix v (argMaxV (U.map abs v)) < 0 then U.map negate v else v   -- 符号をそろえる（いちばん大きい成分を正に）

type Pt = (Double, Double)

sq :: Pt -> Pt -> Double                      -- 距離の 2 乗
sq (a, b) (c, d) = (a - c) * (a - c) + (b - d) * (b - d)

-- 2 次元の k 平均法。出発点は乱数を使わず 3 通り（いちばん遠い点をつぎつぎ選ぶ／PC1 の順に等分／PC2 の順に等分）ためして、
-- まとまりの中のばらつきの合計がいちばん小さい結果を使う
kMeans2d :: U.Vector Pt -> Int -> [Int]
kMeans2d pts k = snd (foldl' (\b r -> if fst r < fst b * (1 - 1e-9) then r else b) (try (far [first])) [try (quant fst), try (quant snd)])
  where
    n = U.length pts
    first = U.minimumBy (comparing fst) pts
    far cs | length cs >= k = cs
           | otherwise = far (cs ++ [pts U.! U.maxIndexBy (\a b -> if a < b then LT else GT) (U.map (\p -> minimum (map (sq p) cs)) pts)])
    quant f = let ord = V.fromList (sortBy (comparing (\i -> (f (pts U.! i), i))) [0 .. n - 1])
              in [ pts U.! (ord V.! floorI ((i2d c + 0.5) * i2d n / i2d k)) | c <- [0 .. k - 1] ]
    try cents = go (60 :: Int) cents (U.replicate n (-1)) 0
    go 0 _ ls cost = (cost, U.toList ls)
    go it cs ls _
      | ls' == ls = (cost', U.toList ls')
      | otherwise = go (it - 1) (zipWith (centre ls') [0 ..] cs) ls' cost'
      where near1 = U.map (\p -> minimum (zip (map (sq p) cs) [0 :: Int ..])) pts
            ls' = U.map snd near1
            cost' = U.sum (U.map fst near1)
    centre ls c old = let ps = U.map fst (U.filter ((== c) . snd) (U.zip pts ls))
                          m = i2d (U.length ps)
                      in if U.null ps then old else (U.sum (U.map fst ps) / m, U.sum (U.map snd ps) / m)

data Sorted = Sorted { sSigma, sThr :: !Double, sDet :: [Int], sSnips :: [U.Vector Double], sFeats :: [Pt], sLabels :: [Int], sPca :: Maybe Pca }

sortSpikes :: U.Vector Double -> Int -> Sorted   -- ① 検出 → ② 切り出し → ③ 主成分 → ④ k 平均法
sortSpikes x k
  | length snips < k + 2 = Sorted sigma thr det snips [] [] Nothing
  | otherwise = Sorted sigma thr det snips feats (kMeans2d (U.fromList feats) k) (Just pca)
  where
    sigma = noiseSigma x
    thr = negate thresh13 * sigma
    det = detectSpikes x thr
    snips = [ U.slice (m - pre13) snip13 x | m <- det ]
    pca = topTwoPCs snips
    feats = [ case [ dotV (U.zipWith (-) s (pMu pca)) v | v <- pVecs pca ] of { (a : b : _) -> (a, b); _ -> (0, 0) } | s <- snips ]

-- まとまりの番号と細胞の番号の対応を全部ためして、いちばん合う対応での正答率
bestPerm :: [Int] -> [Int] -> Int -> (Double, [Int])
bestPerm labels units k = foldl' (\b r -> if fst r > fst b then r else b) (-1, [0 .. k - 1]) [ (if m > 0 then i2d (hits p) / i2d m else 0, p) | p <- perms ]
  where
    perms = if k == 2 then [[0, 1], [1, 0]] else [[0, 1, 2], [0, 2, 1], [1, 0, 2], [1, 2, 0], [2, 0, 1], [2, 1, 0]]
    pairs = [ (l, u) | (l, u) <- zip labels units, u >= 0 ]
    m = length pairs
    hits p = length [ () | (l, u) <- pairs, at' p l (-1) == u ]

data Score = Score { cUnits :: [Int], cFound, cFalse :: !Int, cAcc :: !Double, cPerm :: [Int] }

-- 検出した谷を、正解のスパイク（± 0.5 ms 以内）と対応させる（なければ −1）
scoreSorting :: Rec -> Sorted -> Int -> Score
scoreSorting rec so k = Score us found (length us - found) acc perm
  where
    us = match (sDet so) (rTruth rec)
    match [] _ = []
    match (m : ms) ts = case dropWhile (\(i, _) -> i < m - 10) ts of
      ((i, u) : rest) | abs (i - m) <= 10 -> u : match ms rest
      ts' -> -1 : match ms ts'
    found = length (filter (>= 0) us)
    (acc, perm) = bestPerm (sLabels so) us k

data World = World { wK :: !Int, wNoise :: !Double, wOverlap :: !Bool, wSeed :: !Int, wRun :: !Bool, wView :: !Int, wRec :: Rec, wSort :: Sorted, wScore :: Score }

rebuild :: World -> World
rebuild w = cAcc sc `seq` w { wRec = rec, wSort = so, wScore = sc }
  where rec = makeRecording (wK w) (wNoise w) (1300 + wSeed w) dur13 (wOverlap w)
        so = sortSpikes (rX rec) (wK w)
        sc = scoreSorting rec so (wK w)

start13 :: World
start13 = rebuild (World 3 8 False 1 True 0 (Rec U.empty []) (Sorted 0 0 [] [] [] [] Nothing) (Score [] 0 0 0 []))

main :: IO ()
main = runSketch (sketch "98-13 Spike sorting" start13)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure start13
  , skStep  = \_ _ w -> pure (if wRun w then w { wView = (wView w + 40) `mod` (U.length (rX (wRec w)) - winN13) } else w)
  , skDraw  = draw
  , skEvent = event }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Spike sorting: detect, cut out, principal components, clusters" "2 / 3: number of cells    Up / Down: noise    O: overlaps on / off    N: new seed    Space: stop / go    S: save"
  -- 上：電極の信号
  , plotAxes g "" ("(1) electrode potential (uV)   " ++ fmtN (i2d v0 / fs13) 2 ++ "-" ++ fmtN (i2d (v0 + winN13) / fs13) 2 ++ " s (sampling " ++ showNum (fs13 / 1000) ++ " kHz)") [] [-200, -100, 0, 100]
  , Color (col inkC) (Line [ (gx g + i2f i / i2f winN13 * gw g, gY g (ix x (v0 + i))) | i <- [0, 2 .. winN13 - 1] ])
  , hDash g badC (sThr so) ""
  , sayR ("threshold -" ++ showNum thresh13 ++ " sigma = " ++ fmtN (sThr so) 0 ++ " uV") (gx g + gw g) (gy g - 8) 14 (col badC)
  , Pictures [ Pictures [ Color (col (colOf l)) (Polygon [(px - 6, gy g + 4), (px + 6, gy g + 4), (px, gy g + 15)])
                        , sayC (if u >= 0 then cellName u else "?") px (gy g + gh g - 6) 14 (col (if good l u then dimC else badC)) ]
             | (m, l, u) <- zip3 (sDet so) (sLabels so ++ repeat (-1)) (cUnits sc), m >= v0, m < v0 + winN13, let px = gx g + i2f (m - v0) / i2f winN13 * gw g ]
  -- 下：切り出した波形、主成分の平面、結果
  , plotAxes gs "time (ms), 0 = trough" "(2) cut-out waveforms (uV)" [-0.5, 0, 0.5, 1] [-200, -100, 0, 100]
  , Pictures [ Color (colA 120 (colOf l)) (Line [ (gX gs (i2d (i - pre13) * 1000 / fs13), gY gs (ix s i)) | i <- [0 .. snip13 - 1] ]) | (j, s, l) <- zip3 [0 :: Int ..] (sSnips so) (sLabels so), j `mod` stride == 0 ]
  , plotAxes gp "PC1" "(3)(4) PC1-PC2 plane (dot = spike)" [0] [0]
  , Pictures [ Pictures [Color (colA 200 (colOf l)) (circleAt cx cy 6), if good l u then Blank else Color (col badC) (ringAt cx cy 12 1.5)]
             | ((a, b), l, u) <- zip3 (sFeats so) (sLabels so) (cUnits sc), let cx = gX gp a, let cy = gY gp b ]
  , note "PC2" (gx gp + 4) (gy gp + 18) inkC
  , noteS 16 "result (compared with the truth)" tx ty inkC
  , note ("made " ++ show nT ++ " spikes, detected " ++ show (length (sDet so))) tx (ty + 28) inkC
  , note ("found " ++ show (cFound sc) ++ ", missed " ++ show (nT - cFound sc) ++ ", false " ++ show (cFalse sc)) tx (ty + 50) dimC
  , note "sorted correctly" tx (ty + 82) dimC
  , noteS 28 (if null (sLabels so) then "--" else fmtN (cAcc sc * 100) 1 ++ " %") tx (ty + 118) (if cAcc sc > 0.95 then okC else yelC)
  , Pictures [ Pictures [Color (col (colOf c)) (circleAt (tx + 6) (y - 5) 9), note ("cluster " ++ show (c + 1) ++ ": " ++ show (length (filter (== c) (sLabels so))) ++ " -> cell " ++ cellName (at' (cPerm sc) c c)) (tx + 20) y inkC]
             | c <- [0 .. wK w - 1], let y = ty + 146 + 22 * i2f c ]
  , note "red ring / red letter = wrong" tx (ty + 220) badC
  , note ("sigma: true " ++ showNum (wNoise w) ++ ", estimated " ++ fmtN (sSigma so) 1 ++ " uV") tx (ty + 246) dimC
  , note ("overlaps: " ++ (if wOverlap w then "allowed" else "none (> " ++ showNum gap13 ++ " ms)") ++ "   seed " ++ show (wSeed w)) tx (ty + 268) dimC
  , note "measured outside the cells, so spikes point down. Each cell has its own shape (distance, form)" 30 (envH env - 14) dimC
  , drawSelfTest env selfTest ]
  where
    x = rX (wRec w)
    so = wSort w
    sc = wScore w
    nT = length (rTruth (wRec w))
    v0 = wView w
    colOf l = at' [yelC, cyaC, magC] l yelC
    cellName u = take 1 (drop u "ABC")
    good l u = u >= 0 && at' (cPerm sc) l (-1) == u
    g = G 70 112 (envW env - 110) (envH env * 0.24) 0 1 (-200) 100
    by = gy g + gh g + 56
    bh = envH env - by - 78
    bw = (envW env - 160) / 3
    gs = G 70 by (bw - 50) bh (-0.5) 1 (-220) 110
    stride = max 1 ((length (sSnips so) + 89) `div` 90)
    fx = foldl' max 1 [ abs a | (a, _) <- sFeats so ]
    fy = foldl' max 1 [ abs b | (_, b) <- sFeats so ]
    gp = G (70 + bw + 20) by (bw - 40) bh (-fx * 1.1) (fx * 1.1) (-fy * 1.1) (fy * 1.1)
    tx = 70 + 2 * bw + 20
    ty = by + 6

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just (KC '2') -> pure (rebuild w { wK = 2 })
  Just (KC '3') -> pure (rebuild w { wK = 3 })
  Just KU -> pure (rebuild w { wNoise = clampv (wNoise w + 4) 4 48 })
  Just KD -> pure (rebuild w { wNoise = clampv (wNoise w - 4) 4 48 })
  Just (KC 'o') -> pure (rebuild w { wOverlap = not (wOverlap w) })
  Just (KC 'n') -> pure (rebuild w { wSeed = wSeed w + 1 })
  Just (KC ' ') -> pure w { wRun = not (wRun w) }
  Just (KC 's') -> saveSvg "spike_sorting" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 主成分の平面に、点のまとまりはいくつ見える？ 切り出した波形の色分けと見くらべよう
-- 2. ↑ でノイズを大きくしていく。まとまりがくっつき始めるのは何 µV くらい？ 最初にまざるのはどの 2 つ？
-- 3. O で重なりを許すと、赤い輪（まちがい）はどこに出る？ 電極の信号で、重なった所をさがそう
-- 4. 2 を押して細胞を 2 個に。正答率は？
-- 5. ★ thresh13 を 3 にすると「まちがい検出」が、6 にすると「見のがし」が増える。なぜ？
-- 6. ★ units13 の 3 つ目の uAmp を −95 に近づけると（似た波形）、仕分けはどうなる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("ノイズ σ の見積もり（絶対値の中央値 / 0.6745）は、入れた 8 µV と ± 10% で合う（" ++ fmtN (sSigma so) 2 ++ "）", abs (sSigma so / 8 - 1) < 0.1)
  , ("重なりのない記録で、検出の数 = 作った数（" ++ show nDet ++ " と " ++ show nTrue ++ "、ずれ 5% 以内）で、99% 以上を見つける", nTrue > 40 && i2d (abs (nDet - nTrue)) <= 0.05 * i2d nTrue && i2d (cFound sc) >= 0.99 * i2d nTrue)
  , ("2 つの主成分は長さ 1 でたがいに直交し、PC1 のばらつき ≥ PC2 のばらつき > 0", near (dotV p1 p1) 1 1e-9 && near (dotV p2 p2) 1 1e-9 && abs (dotV p1 p2) < 1e-6 && v1 >= v2 && v2 > 0)
  , ("べき乗法の固有値 = その向きの点のばらつき（分散）と 0.1% で合う", abs (l1 / v1 - 1) < 1e-3 && abs (l2 / v2 - 1) < 1e-3)
  , ("よく離れた 3 個の細胞の正答率は 95% より高い（" ++ fmtN (cAcc sc * 100) 1 ++ "%）", cAcc sc > 0.95 && length (sLabels so) > 40)
  , ("2 個の細胞でも 95% より高い（" ++ fmtN (cAcc c2 * 100) 1 ++ "%、" ++ show (length (sDet s2)) ++ " 個）", cAcc c2 > 0.95 && length (sLabels s2) > 25)
  , ("番号の対応を入れかえても正答率は同じ（まとまりの番号に意味はない）", fst (bestPerm [0, 0, 1, 1, 2] [2, 2, 0, 0, 1] 3) == 1 && near (fst (bestPerm [0, 0, 1, 1, 2] [2, 2, 0, 1, 1] 3)) 0.8 1e-12)
  , ("同じ種なら同じ記録・同じ仕分け、ちがう種ならちがう記録", hashX 77 == hashX 77 && hashX 77 /= hashX 78 && labels 77 == labels 77 && not (null (labels 77))) ]
  where
    rc = makeRecording 3 8 501 4 False
    so = sortSpikes (rX rc) 3
    sc = scoreSorting rc so 3
    nDet = length (sDet so)
    nTrue = length (rTruth rc)
    (p1, p2, l1, l2) = case sPca so of
      Just (Pca _ [a, b] [c, d]) -> (a, b, c, d)
      _ -> (U.empty, U.empty, 0, 0)
    v1 = varOf (map fst (sFeats so))
    v2 = varOf (map snd (sFeats so))
    r2 = makeRecording 2 8 502 4 False
    s2 = sortSpikes (rX r2) 2
    c2 = scoreSorting r2 s2 2
    short s = makeRecording 3 8 s 1 False
    hashX s = intHash [rX (short s)]
    labels s = sLabels (sortSpikes (rX (short s)) 3)

-- ==================================================
-- ここから下は「神経の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（暗室のオシロスコープ：黄色の波形、水色の補助線、白っぽい文字）
type RGB = (Float, Float, Float)

bgC :: RGB
bgC = (17, 13, 27)                            -- 背景（暗室）

inkC :: RGB
inkC = (238, 234, 224)                        -- 文字

yelC :: RGB
yelC = (255, 214, 64)

cyaC :: RGB
cyaC = (104, 218, 232)

magC :: RGB
magC = (244, 114, 168)

okC :: RGB
okC = (126, 224, 150)

badC :: RGB
badC = (255, 112, 92)

dimC :: RGB
dimC = (158, 152, 182)

panelC :: RGB
panelC = (27, 22, 41)

lineC :: RGB
lineC = (66, 58, 92)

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

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else foldl' (+) 0 xs / i2d (length xs)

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

-- 数を書く（小数 d 桁。"-0.00" は "0.00" に。負の符号は −。画面では ASCII の - になる）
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

varOf :: [Double] -> Double                   -- 分散（空なら 0）
varOf xs = meanOf [ (x - m) * (x - m) | x <- xs ]
  where m = meanOf xs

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

rndExp :: Double -> R Double                  -- 指数分布（平均 1/lam）
rndExp lam = fmap (\u -> negate (log (1 - u)) / lam) rnd

-- ---- 値を 1e-6 に丸めた整数の列のハッシュ（FNV-1a 32 ビット）。同じ中身なら同じ数
intHash :: [U.Vector Double] -> Word32
intHash = foldl' (U.foldl' byte4) 0x811c9dc5
  where byte4 h v = let q = fromIntegral (fromIntegral (jsRound (v * 1e6)) :: Int32) :: Word32
                    in foldl' (\g k -> (g `xor` ((q `shiftR` (8 * k)) .&. 255)) * 16777619) h [0 .. 3]

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

unitPos :: Double -> Double -> Double -> Float
unitPos v a b = d2f (clampv ((v - a) / (b - a)) (-0.01) 1.01)

gX, gY :: G -> Double -> Float
gX g v = gx g + unitPos v (gx0 g) (gx1 g) * gw g
gY g v = gy g + gh g - unitPos v (gy0 g) (gy1 g) * gh g

-- 枠・目もりの線・数字・軸の名前（単位つき）
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures
  [ Color (col panelC) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Pictures [ vLine g (colA 110 lineC) 1 v | v <- xt ]
  , Pictures [ hLine g (colA 110 lineC) 1 v | v <- yt ]
  , Color (col lineC) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , Pictures [ sayC (tick v) (gX g v) (gy g + gh g + 19) 14 (col dimC) | v <- xt ]
  , Pictures [ sayR (tick v) (gx g - 6) (gY g v + 5) 14 (col dimC) | v <- yt ]
  , sayR xl (gx g + gw g) (gy g + gh g + 37) 14 (col inkC)
  , say yl (gx g) (gy g - 8) 14 (col inkC) ]
  where tick = showNum . roundPrec 4

-- 値 v の位置に、枠いっぱいのたて線・横線
vLine, hLine :: G -> Color -> Float -> Double -> Picture
vLine g c sw v = Color c (lineW sw (gX g v, gy g) (gX g v, gy g + gh g))
hLine g c sw v = Color c (lineW sw (gx g, gY g v) (gx g + gw g, gY g v))

hDash :: G -> RGB -> Double -> String -> Picture
hDash g c v s = Pictures [ Color (col c) (dashLine 1 (gx g, gY g v) (gx g + gw g, gY g v)), sayR s (gx g + gw g - 4) (gY g v - 4) 14 (col c) ]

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
asciiText = concatMap (\c -> case c of { '∞' -> "inf"; '−' -> "-"; 'µ' -> "u"; _ -> [c] })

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

-- 左上の見出しと操作の説明（幅に合わせて単語の切れ目で折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [say t 30 36 20 (col inkC), notes 30 60 18 dimC (wrapText (envW env - 60) s)]

wrapText :: Float -> String -> [String]
wrapText w = go "" . words
  where
    go cur [] = [cur | not (null cur)]
    go cur (wd : ws)
      | null cur = go wd ws
      | textW (cur ++ " " ++ wd) 14 <= w = go (cur ++ " " ++ wd) ws
      | otherwise = cur : go wd ws

circleAt :: Float -> Float -> Float -> Picture -- 中心 (x, y)、直径 d の円
circleAt x y d = Translate x y (disc (max 0 d / 2))

ringAt :: Float -> Float -> Float -> Float -> Picture   -- 直径 d、太さ wt の輪
ringAt x y d wt = Translate x y (ring (max 0 d / 2) wt)

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

dashLine :: Float -> (Float, Float) -> (Float, Float) -> Picture  -- 点線（線 5、すき間 5）
dashLine wt (x1, y1) (x2, y2) = Pictures [ lineW wt (p s) (p (min l (s + 5))) | l > 0, s <- takeWhile (< l) (iterate (+ 10) 0) ]
  where
    l = dist2 (x1, y1) (x2, y2)
    p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)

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
