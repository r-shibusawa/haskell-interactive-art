-- ============================================
-- 07 ことばとものを同じ地図に ─ 「このカップに、このことばは当てはまる？」の 0/1 の表から、カップとことばの両方に点数を付ける（数量化 III 類 = 0/1 の表の対応分析）。
-- くり返しで求める：カップの点数 = 当てはまったことばの点数の平均 → ことばの点数 = 当てはまったカップの点数の平均 → 重みつきの平均を引いて大きさをそろえる → …
-- 点数の順に表を並べ替えると、1 が対角線の近くに集まる。全員が同じ点数になる「自明な軸」（固有値 1）は、何も区別しないので除く。
-- スペース くり返しを最初から　1 / 2 軸 1・軸 2 で並べる　クリック 升目の 0/1 を変える　Z 消した表をもとに戻す　T 自明な軸を除かない　A 自動　R 最初から　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', intercalate, sortBy)
import Data.Maybe (fromMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

-- 使うことば [番号, +1 左の語・−1 反対の語]。両側の語を入れると、軸の両はしが表に出る
useW :: [(Int, Double)]
useW = [(0, 1), (1, 1), (3, 1), (0, -1), (2, -1), (5, 1), (6, 1), (7, 1), (5, -1), (7, -1)]

perSec :: Double                              -- ★ 1 秒に進めるくり返しの回数
perSec = 2.2

wordAt :: Int -> Adj
wordAt j = let (k, s) = at' useW j (0, 1) in if s > 0 then wordOf k else antiOf k

groupCol :: Int -> RGB                        -- 植えた 4 つのなかまの色
groupCol j = if j < 3 then plumC else if j < 5 then slateC else if j < 8 then ochreC else mossC

plantTable :: Mat                             -- 合成の 0/1：30 人のうち、過半数の人が「当てはまる」と答えたら 1
plantTable = mat 12 10 (\o j -> let (k, s) = at' useW j (0, 1) in if length [ () | p <- V.toList x, ixM p o k * s > 0.05 ] > 15 then 1 else 0)
  where x = makePanel 107 30

data Marg = Marg { mR, mC :: !Vec, mN :: !Double }   -- 行の合計、列の合計、全体の合計

marg :: Mat -> Marg
marg n = Marg r (U.generate 10 (\j -> U.sum (colM n j))) (U.sum r)
  where r = U.convert (V.map U.sum n)

data Ca = Ca { caVals :: !Vec, caF, caG :: !Pts, caM :: !Marg, caInertia :: !Double }

-- 対応分析：標準化した残差の表の特異値分解。固有値（自明な 1 は除いてある）、カップの点数 F・ことばの点数 G（どちらも主座標）
corrAnalysis :: Mat -> Ca
corrAnalysis n = Ca (eVals e) (U.generate 12 (\i -> (f i 0, f i 1))) (U.generate 10 (\j -> (g j 0, g j 1))) m (U.foldl' (\t v -> t + v * v) 0 (flatM s))
  where
    m = marg n
    e0 i j = ix (mR m) i * ix (mC m) j / mN m / mN m
    s = mat 12 10 (\i j -> (ixM n i j / mN m - e0 i j) / sqrt (e0 i j))
    cs = V.generate 10 (colM s)
    e = eigSym (mat 10 10 (\a b -> dotV (cs V.! a) (cs V.! b)))
    g j k = ixM (eVecs e) k j * sqrt (max 1e-12 (ix (eVals e) k)) / sqrt (ix (mC m) j / mN m)
    f i k = dotV (s V.! i) (eVecs e V.! k) / sqrt (ix (mR m) i / mN m)

data Sco = Sco { sF, sG :: !Vec, sLam :: !Double }   -- カップの点数、ことばの点数、縮み方（固有値に近づく）

-- 相互平均法の 1 回。keep = True なら自明な軸を除かない。g0 があれば、その軸の成分も除く（2 本目の軸を求めるとき）
averaging :: Mat -> Marg -> Bool -> Maybe Vec -> Vec -> Sco
averaging n m keep g0 g = Sco f (U.map (/ s) h3) s
  where
    f = U.generate 12 (\i -> dotV (n V.! i) g / ix (mR m) i)
    h1 = U.generate 10 (\j -> dotV (colM n j) f / ix (mC m) j)
    wm a b = U.foldl' (+) 0 (U.zipWith3 (\p q c -> p * q * c / mN m) a b (mC m))
    h2 = if keep then h1 else let a = wm h1 (U.replicate 10 1) in U.map (subtract a) h1
    h3 = case g0 of
      Nothing -> h2
      Just q -> let a = wm h2 q / wm q q in U.zipWith (\v u -> v - a * u) h2 q
    s = let v = sqrt (wm h3 h3) in if v > 0 then v else 1

data World = World
  { wTab :: !Mat, wCa :: !Ca, wSco :: !Sco
  , wAxis :: !Int, wKeep, wAuto :: !Bool, wIt :: !Int, wAcc, wClock :: !Double
  , wPosR, wPosC :: !Vec, wMsg :: !Bool }     -- 行と列の、いまの位置。wMsg：空の行や列は作れない、と知らせる

start07 :: World
start07 = fresh (World plantTable (corrAnalysis plantTable) (Sco U.empty U.empty 0) 0 False True 0 0 0 (shuffleOf 12 71) (shuffleOf 10 72) False)

shuffleOf :: Int -> Int -> Vec                -- でたらめな並び（番号 → 位置）
shuffleOf n s = U.replicate n 0 U.// [ (v, i2d i) | (i, v) <- zip [0 :: Int ..] (withSeed s (shuffled n)) ]

fresh :: World -> World                       -- くり返しを最初から
fresh w = w { wCa = corrAnalysis (wTab w), wSco = Sco (U.replicate 12 0) (U.map (+ (if wKeep w then 1.5 else 0)) (withSeed (740 + wAxis w) (randnV 10))) 0, wIt = 0, wAcc = 0, wClock = 0 }

rankPos :: Vec -> Vec                         -- 小さい順の順位
rankPos a = U.replicate (U.length a) 0 U.// [ (v, i2d k) | (k, v) <- zip [0 :: Int ..] (sortBy (\p q -> compare (ix a p) (ix a q) <> compare p q) [0 .. U.length a - 1]) ]

main :: IO ()
main = runSketch (sketch "105-07 Words and objects on one map" start07)
  { skBack  = col paperC
  , skStart = \_ -> printSelfTest selfTest >> pure start07
  , skStep  = \env dt w -> pure (step env (secs dt) w)
  , skDraw  = draw
  , skEvent = event }

step :: Env -> Double -> World -> World
step env dt w0 = if wIt w > 0 then w { wPosR = to (wPosR w) (rankPos (sF (wSco w))), wPosC = to (wPosC w) (rankPos (sG (wSco w))) } else w
  where
    to = U.zipWith (\p v -> p + (v - p) * follow 4 dt)
    a0 = wAcc w0 + dt * perSec
    n = floorI a0
    w1 = foldl' (\v _ -> once v) w0 { wAcc = a0 - i2d n, wClock = wClock w0 + dt } [1 .. n]
    w | wAuto w1 && wClock w1 > 13 = scatter (71 + envFrame env) (fresh w1 { wAxis = 1 - wAxis w1 })
      | otherwise = w1
    once v | wIt v >= 40 = v
           | otherwise = v { wIt = wIt v + 1, wSco = averaging (wTab v) (caM (wCa v)) (wKeep v) (if wAxis v == 1 && not (wKeep v) then Just (U.map fst (caG (wCa v))) else Nothing) (sG (wSco v)) }

scatter :: Int -> World -> World
scatter s w = w { wPosR = shuffleOf 12 s, wPosC = shuffleOf 10 (s + 1) }

tableAt :: Env -> Box                         -- 表の場所（左上と、升目の大きさ）
tableAt env = let c = min 36 ((envH env - 330) / 12) in (130, 200, c, c)

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Words and things on one map (quantification III / correspondence analysis)"
      ("space: repeat from the start   1 / 2: axis to sort by (" ++ show (wAxis w + 1) ++ ")   click: change a 0/1   Z: original table   T: keep the trivial axis " ++ onOff (wKeep w) ++ "   A: auto " ++ onOff (wAuto w) ++ "   R: restart   S: save")
  , drawTab env w
  , drawMap env w (130 + 10 * c + 150) 130 (envW env - 130 - 10 * c - 190) (envH env - 264)
  , footNote env "Synthetic 0/1 data. Axis order and direction are conventions: a mirrored map is the same map"
  , drawSelfTest env selfTest ]
  where (_, _, c, _) = tableAt env

drawTab :: Env -> World -> Picture
drawTab env w = Pictures
  [ sheetBox (x - 1) (y - 1) (10 * c + 2) (12 * c + 2)
  , Pictures [ Pictures [ drawCup i (x - 26) (cy i) (c * 0.86), txt 14 dimC (x + 10 * c + 10) (cy i + 5) (fmtN (ix (sF (wSco w)) i) 2) ] | i <- [0 .. 11] ]
  , Pictures [ if ixM (wTab w) i j > 0 then Color (col (groupCol j)) (circleAt (cx j) (cy i) (c * 0.62)) else Color (colA 130 ruleC) (circleAt (cx j) (cy i) 5) | i <- [0 .. 11], j <- [0 .. 9] ]
  , Pictures [ txtUp 52 (groupCol j) (cx j + 3) (y - 8) (wGloss (wordAt j)) | j <- [0 .. 9] ]
  , txt 14 dimC (x + 10 * c + 10) (y - 8) "score"
  , txt 14 inkC 60 (b + 28) ("round " ++ show (wIt w) ++ "   shrink " ++ fmtN (sLam (wSco w)) 3 ++ " (eigenvalue " ++ (if wKeep w then "1 = trivial)" else fmtN (ix (caVals (wCa w)) (wAxis w)) 3 ++ ")"))
  , para 60 (b + 54) (10 * c + 140) dimC msg ]
  where
    (x, y, c, _) = tableAt env
    b = y + 12 * c
    cx j = x + (d2f (ix (wPosC w) j) + 0.5) * c
    cy i = y + (d2f (ix (wPosR w) i) + 0.5) * c
    sp = let g = U.toList (sG (wSco w)) in maxOf g - minOf g
    msg | wMsg w = "No empty row or column: its average could not be taken"
        | wKeep w && sp < 0.05 && wIt w > 5 = "Every word has the same score: averaging alone wipes out all differences"
        | wKeep w = "Without removing the mean, the scores slowly become equal..."
        | otherwise = "Words used alike become neighbours. Colours = the 4 planted families (same on the map)"

drawMap :: Env -> World -> Float -> Float -> Float -> Float -> Picture
drawMap env w x y wd h = Pictures
  [ txt 15 inkC x (y - 12) "map of cups and words"
  , sheetBox x y wd h
  , Color (col ruleC) (Pictures [lineW (if wAxis w == 0 then 3 else 1) (x + 8, y + h / 2) (x + wd - 8, y + h / 2), lineW (if wAxis w == 1 then 3 else 1) (x + wd / 2, y + 8) (x + wd / 2, y + h - 8)])
  , Color (colA 120 plumC) (Pictures [ lineW 1.6 (place (pt (caF ca) hv)) (place g) | (j, g) <- zip [0 ..] gs, ixM (wTab w) hv j > 0 ])
  , Pictures [ drawCup i u v (if i == hv then 58 else 44) | (i, p) <- zip [0 ..] fs, let (u, v) = place p ]
  , Pictures [ Pictures [Color (col sheetC) (rectTL (tX t - 7.5) (tY t - 7.5) 15 15), Color (col (tCol t)) (rectTL (tX t - 6) (tY t - 6) 12 12)] | t <- tags ]
  , drawLabels tags (placeLabels tags (cups ++ dots ++ [r1, r2]) fits)
  , nameAt r1 n1
  , nameAt r2 n2
  , para x (y + h + 24) wd plumC (cupName hv ++ ": " ++ intercalate ", " [ bothOf (wordAt j) | j <- [0 .. 9], ixM (wTab w) hv j > 0 ]) ]
  where
    ca = wCa w
    fs = U.toList (caF ca)
    gs = U.toList (caG ca)
    mx = max 1e-6 (maxOf (map (abs . fst) (fs ++ gs))) * 1.2
    my = max 1e-6 (maxOf (map (abs . snd) (fs ++ gs))) * 1.2
    k = min (wd / 2 / d2f mx) (h / 2 / d2f my)
    place (a, b) = (x + wd / 2 + d2f a * k, y + h / 2 - d2f b * k)
    near' = foldl' (\(bd, b) (i, p) -> let d = dist2 (mousePos env) (place p) in if d < bd then (d, i) else (bd, b)) (28, -1) (zip [0 ..] fs)
    hv = if snd near' >= 0 then snd near' else floorI (wClock w / 2) `mod` 12
    tags = [ Tag (wGloss (wordAt j)) u v (groupCol j) | (j, g) <- zip [0 ..] gs, let (u, v) = place g ]
    cups = [ (u - 27, v - 23, 56, 48) | p <- fs, let (u, v) = place p ]
    dots = [ (tX t - 7, tY t - 7, 14, 14) | t <- tags ]
    pct q = fmtN (100 * ix (caVals ca) q / U.sum (caVals ca)) 0 ++ " %"
    n1 = "axis 1: " ++ pct 0
    n2 = "axis 2: " ++ pct 1
    (w1, w2) = (textW n1 14, textW n2 14)
    r1 = fst (bestRect [ ((x + q, y + h / 2 + d, w1, 15), 0) | q <- [wd - 12 - w1, 12, wd / 2 + 10, wd / 2 - 10 - w1], d <- [6, -21] ] (cups ++ dots))
    r2 = fst (bestRect [ ((x + wd / 2 + d, y + q, w2, 15), 0) | q <- [10, h - 25], d <- [10, -10 - w2] ] (cups ++ dots))
    nameAt (u, v, _, _) = txt 14 dimC u (v + 13)
    fits (u, v, p, q) = max 0 (maximum [x + 5 - u, u + p - x - wd + 5, y + 5 - v, v + q - y - h + 5])

event :: Env -> Event -> World -> IO World
event env ev w
  | Just m <- clickOf env ev, inBox m (x, y, 10 * c, 12 * c) = pure (toggle m)
  | otherwise = case keyOf ev of
      Just (KC ' ') -> pure (scatter (90 + envFrame env) (fresh w))
      Just (KC k) | k `elem` "12" -> pure (fresh w { wAxis = fromEnum k - fromEnum '1', wAuto = False })
      Just (KC 'z') -> pure (fresh w { wTab = plantTable, wMsg = False })
      Just (KC 't') -> pure (fresh w { wKeep = not (wKeep w), wAuto = False })
      Just (KC 'a') -> pure w { wAuto = not (wAuto w), wClock = 0 }
      Just (KC 'r') -> pure start07
      Just (KC 's') -> saveSvg "word_object_map" env (draw env w) >> pure w
      _ -> pure w
  where
    (x, y, c, _) = tableAt env
    toggle (mx, my) = case (at0 (wPosR w) ((my - y) / c - 0.5), at0 (wPosC w) ((mx - x) / c - 0.5)) of
      (Just i, Just j) ->
        let t = V.imap (\r row -> if r == i then U.imap (\q v -> if q == j then 1 - v else v) row else row) (wTab w)
            m = marg t
        in if U.any (== 0) (mR m) || U.any (== 0) (mC m) then w { wMsg = True } else w { wTab = t, wMsg = False, wAuto = False, wCa = corrAnalysis t, wIt = 0 }
      _ -> w
    at0 pos a = U.findIndex (\p -> abs (d2f p - a) <= 0.5) pos

-- ---------- やってみよう ----------
-- 1. スペースを押して、ばらばらの表が対角線のもようになるまでを見よう。何回くらいで落ち着く？
-- 2. T で自明な軸を残すと、点数はどうなる？ どうして役に立たない？
-- 3. 表の丸をクリックして、1 つのカップにすべてのことばを当てはめよう。地図のどこへ動く？（何にでも当てはまるものは、まん中へ）
-- 4. ★ plantTable の 15（過半数）を 10 にすると、1 がふえる。地図の広がりはどうなる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("全体のちらばり（固有値の合計）= χ² ÷ n（" ++ fmtN (caInertia c) 3 ++ "）", near (caInertia c) (chi / mN m) 1e-10 && near (U.sum (caVals c)) (caInertia c) 1e-9 && caInertia c > 0.1)
  , ("たがいに平均の関係：カップの点数 × √固有値 = 当てはまることばの点数の平均（逆も）", and
      ([ near (dotV (n V.! i) (gK k) / ix (mR m) i) (s k * ix (fK k) i) 1e-9 | k <- [0, 1], i <- [0 .. 11] ] ++ [ near (dotV (colM n j) (fK k) / ix (mC m) j) (s k * ix (gK k) j) 1e-9 | k <- [0, 1], j <- [0 .. 9] ]))
  , ("点数の重みつき平均は 0（自明な軸は入っていない）、固有値はどれも 0〜1", all (\k -> near (dotV (fK k) (mR m)) 0 1e-9 && near (dotV (gK k) (mC m)) 0 1e-9) [0, 1] && U.all (\v -> v > -1e-9 && v < 1) (caVals c))
  , ("相互平均法のくり返しは、軸 1 と同じ点数に着く（相関 ±1、縮み方 = 固有値 " ++ fmtN (ix (caVals c) 0) 3 ++ "）", near (abs (corrOf (sG a) (gK 0))) 1 1e-6 && near (sLam a) (ix (caVals c) 0) 1e-6)
  , ("平均を引かないと、全部同じ点数（自明な軸、固有値 1）に着く", U.maximum (sG b) - U.minimum (sG b) < 1e-4 && near (sLam b) 1 1e-4)
  , ("0/1 だけからでも、植えた 2 つの印象が読める（決定係数 " ++ intercalate "、" (map (`fmtN` 2) r) ++ "）", all (> 0.6) r) ]
  where
    n = plantTable
    c = corrAnalysis n
    m = caM c
    chi = sum' [ let e = ix (mR m) i * ix (mC m) j / mN m in sq (ixM n i j - e) / e | i <- [0 .. 11], j <- [0 .. 9] ]
    pick k = if k == (0 :: Int) then fst else snd
    fK k = U.map (pick k) (caF c)
    gK k = U.map (pick k) (caG c)
    s k = sqrt (ix (caVals c) k)
    g0 = withSeed 9 (randnV 10)
    run keep g = foldl' (\q _ -> averaging n m keep Nothing (sG q)) (Sco U.empty g 0) [1 .. 200 :: Int]
    a = run False g0
    b = run True (U.map (+ 1) g0)
    r = [ let { y = U.map (pick q) cupTruth; f = fromMaybe (noFit 12) (lsFit (V.generate 12 (\i -> let (u, v) = pt (caF c) i in U.fromList [1, u, v])) y) } in 1 - fSse f / (varV y * 12) | q <- [0, 1] ]

-- ==================================================
-- ここから下は「感性データの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（植物標本：生成りの台紙、深い苔の緑、黄土、梅紫）
type Vec = U.Vector Double                    -- 数の列

type Mat = V.Vector Vec                       -- 数の表（行のならび）

type P2 = (Double, Double)                    -- 平面の点（負荷量なら、軸 1 と軸 2 の目もり）

type Pts = U.Vector P2                        -- 点の列

type RGB = (Float, Float, Float)

paperC :: RGB
paperC = (246, 240, 224)                      -- 台紙

sheetC :: RGB
sheetC = (253, 250, 241)                      -- 標本カード

ruleC :: RGB
ruleC = (208, 198, 172)                       -- けい線

inkC :: RGB
inkC = (40, 48, 38)                           -- 文字

dimC :: RGB
dimC = (104, 106, 88)                         -- うすい文字

mossC :: RGB
mossC = (58, 94, 62)

ochreC :: RGB
ochreC = (190, 128, 34)

plumC :: RGB
plumC = (128, 54, 94)

slateC :: RGB
slateC = (70, 108, 128)

badC :: RGB
badC = (196, 50, 40)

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

i2d :: Int -> Double
i2d = fromIntegral

i2f :: Int -> Float
i2f = fromIntegral

floorI :: Double -> Int
floorI v = floor (clampv v (-1e15) 1e15)

sq :: Double -> Double
sq v = v * v

sum' :: [Double] -> Double                    -- 前から順に足す
sum' = foldl' (+) 0

meanV :: Vec -> Double
meanV v = if U.null v then 0 else U.sum v / i2d (U.length v)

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

pt :: Pts -> Int -> P2                        -- 点の列の i 番目
pt p i = fromMaybe (0, 0) (p U.!? i)

mat :: Int -> Int -> (Int -> Int -> Double) -> Mat   -- nr 行 nc 列の表をつくる
mat nr nc f = V.generate nr (\i -> U.generate nc (f i))

flatM :: Mat -> Vec                           -- 表の中身を 1 列に
flatM = U.concat . V.toList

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

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\s -> (uniAt s 0, s + rngStep))

randnV :: Int -> R Vec                        -- 標準正規乱数を n 個
randnV n = R (\s -> (U.generate n (gaussAt s), s + 2 * fromIntegral n * rngStep))

rndInt :: Int -> R Int                        -- 0〜n−1 の整数
rndInt n = fmap (\u -> min (n - 1) (floorI (u * i2d n))) rnd

shuffled :: Int -> R [Int]                    -- 0〜n−1 をでたらめに並べる（後ろから順に入れかえる）
shuffled n = go (n - 1) (U.generate n id)
  where go i a | i <= 0 = pure (U.toList a)
               | otherwise = rndInt (i + 1) >>= \j -> go (i - 1) (a U.// [(i, a U.! j), (j, a U.! i)])

-- ---- 統計の小さな道具
varV :: Vec -> Double                         -- 分散（個数で割る）
varV a = let m = meanV a in if U.null a then 0 else U.foldl' (\s v -> s + (v - m) * (v - m)) 0 a / i2d (U.length a)

corrOf :: Vec -> Vec -> Double                -- 相関係数（−1〜1）
corrOf a b = if saa > 0 && sbb > 0 then dotV x y / sqrt (saa * sbb) else 0
  where
    x = U.map (subtract (meanV a)) a
    y = U.map (subtract (meanV b)) b
    saa = dotV x x
    sbb = dotV y y

dotV :: Vec -> Vec -> Double
dotV a b = U.foldl' (+) 0 (U.zipWith (*) a b)

-- ---- 線形代数の小さな道具
data Eig = Eig { eVals :: !Vec, eVecs :: !Mat }   -- 固有値（大きい順）と固有ベクトル（k 行目が k 番目）

-- 対称行列の固有値と固有ベクトル（ヤコビ法：対角の外を 1 つずつ 0 にする回転をくり返す）
eigSym :: Mat -> Eig
eigSym m0 = Eig (U.fromList [ ix fa (j * n + j) | j <- ord ]) (V.fromList (forceList [ signed (U.generate n (\i -> ix fv (i * n + j))) | j <- ord ]))
  where
    n = V.length m0
    ord = sortBy (\i j -> compare (ix fa (j * n + j)) (ix fa (i * n + i)) <> compare i j) [0 .. n - 1]
    -- 向きの約束：絶対値が最大の成分を + に
    signed u = let b = foldl' (\k i -> if abs (ix u i) > abs (ix u k) + 1e-9 then i else k) 0 [1 .. n - 1]
               in if ix u b < 0 then U.map negate u else u
    (fa, fv) = runST $ do
      a <- U.thaw (flatM m0)
      v <- U.thaw (U.generate (n * n) (\k -> if k `quot` n == k `rem` n then 1 else 0))
      sweep a v (0 :: Int)
      (,) <$> U.unsafeFreeze a <*> U.unsafeFreeze v
    sweep a v s = when (s < 60) $ do
      now <- U.freeze a
      let dia = sum' [ sq (ix now (i * n + i)) | i <- [0 .. n - 1] ]
          off = sum' [ sq (ix now (i * n + j)) | i <- [1 .. n - 1], j <- [0 .. i - 1] ]
      when (off > 1e-26 * (dia + 1e-300)) $ do
        forM_ [0 .. n - 2] $ \p -> forM_ [p + 1 .. n - 1] $ \q -> turn a v p q
        sweep a v (s + 1)
    turn a v p q = do
      apq <- M.unsafeRead a (p * n + q)
      when (apq /= 0) $ do
        app <- M.unsafeRead a (p * n + p)
        aqq <- M.unsafeRead a (q * n + q)
        let th = (aqq - app) / (2 * apq)
            t = (if th >= 0 then 1 else -1) / (abs th + sqrt (th * th + 1))
            c = 1 / sqrt (t * t + 1)
            s = t * c
        spin a c s p q n                      -- 列 p と列 q
        spin a c s (p * n) (q * n) 1          -- 行 p と行 q
        spin v c s p q n
    -- i から step おきの n 個と、j から step おきの n 個を、角度 (c, s) で混ぜる
    spin :: M.MVector s Double -> Double -> Double -> Int -> Int -> Int -> ST s ()
    spin m !c !s i j step = go 0
      where go !k = when (k < n) $ do
              x <- M.unsafeRead m (i + k * step)
              y <- M.unsafeRead m (j + k * step)
              M.unsafeWrite m (i + k * step) (c * x - s * y)
              M.unsafeWrite m (j + k * step) (s * x + c * y)
              go (k + 1)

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

data Fit = Fit { fB, fPred, fRes :: !Vec, fSse :: !Double }   -- 係数、予測、残差、残差の 2 乗和

-- 最小二乗法：正規方程式 XᵀX b = Xᵀy
lsFit :: Mat -> Vec -> Maybe Fit
lsFit x y = fmap make (solveLin a c)
  where
    p = maybe 0 U.length (x V.!? 0)
    cs = V.generate p (colM x)
    a = mat p p (\i j -> dotV (cs V.! i) (cs V.! j))
    c = U.generate p (\i -> dotV (cs V.! i) y)
    make b = let pr = U.convert (V.map (\r -> dotV r b) x)
                 rs = U.zipWith (-) y pr
             in Fit b pr rs (dotV rs rs)

noFit :: Int -> Fit                           -- 解けなかったときの代わり（係数はすべて 0）
noFit n = Fit (U.replicate 8 0) (U.replicate n 0) (U.replicate n 0) 0

-- ---- 合成の評価データ：12 個のカップ × 10 組のことば × 30 人（この教材で決めた模型。人についての事実ではない）
data Adj = Adj { wRomaji, wGloss :: String }     -- 評価のことば：ローマ字と、短い英語の意味

wordsL, antisL :: [Adj]                     -- 左の語と、右の（反対の）語
wordsL =
  [ Adj "atatakai" "warm", Adj "yawarakai" "soft", Adj "shitashimiyasui" "friendly", Adj "soboku" "rustic", Adj "ochitsuita" "calm"
  , Adj "hanayaka" "showy", Adj "koseiteki" "unique", Adj "ugoki-no-aru" "lively", Adj "karoyaka" "airy", Adj "atarashii" "new" ]
antisL =
  [ Adj "tsumetai" "cold", Adj "katai" "hard", Adj "yosoyososhii" "distant", Adj "te-no-konda" "elaborate", Adj "ochitsukanai" "restless"
  , Adj "jimi" "plain", Adj "futsuu" "ordinary", Adj "shizuka" "quiet", Adj "omoomoshii" "heavy", Adj "kofuu" "old" ]

wordOf :: Int -> Adj                        -- i 番目の左の語
wordOf i = at' wordsL i (Adj "?" "?")

antiOf :: Int -> Adj
antiOf i = at' antisL i (Adj "?" "?")

bothOf :: Adj -> String                     -- "atatakai (warm)"
bothOf w = wRomaji w ++ " (" ++ wGloss w ++ ")"

loadT :: Pts                                  -- ★ 植えた答え：軸 1「温かみ」と軸 2「はなやかさ」への負荷量
loadT = U.fromList [(0.85, 0.05), (0.78, -0.05), (0.72, 0.15), (0.66, -0.2), (0.58, -0.45), (0.1, 0.84), (-0.1, 0.74), (0.05, 0.78), (0.35, 0.55), (-0.3, 0.62)]

data Cup = Cup { cForm, cColr, cMat :: !Int } deriving Eq   -- 形 0 丸い・1 まっすぐ・2 角ばった、色 0 淡い・1 深い、素材 0 土もの・1 ガラス

cupOf :: Int -> Cup                           -- カップの番号 0〜11 → 形・色・素材
cupOf o = Cup (o `div` 4) ((o `div` 2) `mod` 2) (o `mod` 2)

cupName :: Int -> String
cupName o = at' ["round", "straight", "angular"] f "" ++ "/" ++ at' ["pale", "deep"] c "" ++ "/" ++ at' ["clay", "glass"] m ""
  where Cup f c m = cupOf o

-- 植えた答え：12 個のカップの (温かみ, はなやかさ)。それぞれ平均 0・分散 1、たがいに無相関
cupTruth :: Pts
cupTruth = U.generate 12 one
  where
    one o = let Cup f c m = cupOf o
            in ((at' [1, 0, -1] f 0 + 0.8 * at' [1, -1] m 0) / sqrt (2 / 3 + 0.64), (at' [0.5, -1, 0.5] f 0 + at' [-1, 1] c 0) / sqrt (0.5 + 1))

type Panel = V.Vector Mat                     -- 評価の箱：[人][カップ][ことば]

-- 平均 0・分散 1 の連続の目もり。1 件ごとに正規乱数を 12 個使う（軸のずれ 2 個 + ことばだけの分 10 個）
makePanel :: Int -> Int -> Panel
makePanel seed nR = V.generate nR (\r -> V.generate 12 (one r))
  where
    s = seedOf seed
    h = sqrt 0.5
    one r o = U.generate 10 rate
      where
        z k = gaussAt s (12 * (12 * r + o) + k)
        (t0, t1) = pt cupTruth o
        !f0 = h * t0 + h * z 0                -- 共通の軸 = カップの印象（半分）+ その人がそのカップに感じたずれ（半分）
        !f1 = h * t1 + h * z 1
        rate w = let (a, b) = pt loadT w in a * f0 + b * f1 + sqrt (1 - a * a - b * b) * z (2 + w)

-- ---- カップの絵（gloss にはグラデーションがないので、細いたての帯を並べて丸みを出す）
drawCup :: Int -> Float -> Float -> Float -> Picture   -- カップ o を、中心 (x, y)、高さ s で
drawCup o x y s = Translate x y (Scale s s (fromMaybe Blank (cupPics V.!? (2 * o + (if s < 36 then 0 else 1)))))

cupPics :: V.Vector Picture                   -- 12 個 ×（小さい絵・大きい絵）。1 度だけ作って使い回す
cupPics = V.fromList [ cupShape 1 big (cupOf o) | o <- [0 .. 11], big <- [False, True] ]

cupShape :: Float -> Bool -> Cup -> Picture   -- 高さ 1 のカップ
cupShape al big (Cup form colr mt) = Pictures ([ rgba (80, 66, 40) 0.16 (ellP 0.04 (bot + 0.02) (bw + 0.14) 0.05), handle, body ] ++ [ shine | big ] ++ [rim])
  where
    rgba c a p = Color (colA (255 * a * al) c) p
    white = (255, 255, 255)
    b = if colr == 0 then (219, 178, 104) else (122, 52, 90)
    lite = mixCol b (255, 250, 235) 0.42
    dark = mixCol b (30, 22, 26) 0.38
    tw = at' [0.44, 0.33, 0.45] form 0.4
    bw = at' [0.2, 0.31, 0.27] form 0.3
    top = -0.36
    bot = 0.42
    rh = if form == 2 then 0.07 else 0.085
    strokeU w ps = Pictures (zipWith (thickLine w) ps (drop 1 ps))
    -- 取っ手（角ばったカップには、ない）
    handle = case form of
      0 -> hCol (strokeU 0.075 [ (0.42 + 0.15 * cos t * cos 0.2 - 0.17 * sin t * sin 0.2, -0.08 + 0.15 * cos t * sin 0.2 + 0.17 * sin t * cos 0.2) | k <- [0 .. 14 :: Int], let t = -1.9 + 4.1 * i2f k / 14 ])
      1 -> hCol (strokeU 0.045 [(tw - 0.01, -0.22), (tw + 0.17, -0.18), (tw + 0.13, 0.18), (tw - 0.02, 0.2)])
      _ -> Blank
    hCol = if mt == 1 then rgba (mixCol b white 0.35) 0.75 else rgba (mixCol b dark 0.35) 1
    -- 胴の輪郭（どの形も、へこみのない多角形）
    outline = case form of
      0 -> let side = [ (bez3 (-tw) (-tw - 0.02) (-bw - 0.13) (-bw) u, bez3 top 0.12 (bot - 0.02) bot u) | k <- [0 .. 10 :: Int], let u = i2f k / 10 ]
           in side ++ reverse [ (negate u, v) | (u, v) <- side ]
      1 -> [(-tw, top)] ++ [ (bw * (2 * u - 1), bot + 0.1 * u * (1 - u)) | k <- [0 .. 8 :: Int], let u = i2f k / 8 ] ++ [(tw, top)]
      _ -> [(-tw, top), (-bw, bot), (-bw * 0.45, bot + 0.035), (bw * 0.45, bot + 0.035), (bw, bot), (tw, top)]
    bez3 p0 p1 p2 p3 u = let w = 1 - u in w * w * w * p0 + 3 * w * w * u * p1 + 3 * w * u * u * p2 + u * u * u * p3
    clipBand x0 x1 = clipHalf (\(u, _) -> u - x0) . clipHalf (\(u, _) -> x1 - u)
    shades = if big then 14 else 5 :: Int
    body
      | mt == 0 = Pictures ([ rgba (clayAt ((i2d k + 0.5) / i2d shades)) 1 (Polygon (clipBand (xs k) (if al < 1 then xs (k + 1) else tw + 1) outline)) | k <- [0 .. shades - 1] ] ++ facets ++ [ Pictures (speckles ++ [glaze]) | big ])
      | otherwise = Pictures (rgba b 0.38 (Polygon outline) : [ rgba b a (Polygon (clipBand x0 x1 outline)) | (x0, x1, a) <- [(-1, -tw * 0.86, 0.34), (-1, -tw * 0.7, 0.2), (tw * 0.6, 1, 0.16), (tw * 0.78, 1, 0.26), (tw * 0.9, 1, 0.3)] ] ++ facets)
    xs k = -tw + 2 * tw * i2f k / i2f shades
    clayAt u                                  -- 土もの：左のふちから、明るい所、もとの色、暗い右へ
      | u < 0.3 = mixCol (mixCol b dark 0.35) lite (u / 0.3)
      | u < 0.62 = mixCol lite b ((u - 0.3) / 0.32)
      | otherwise = mixCol b dark ((u - 0.62) / 0.38)
    facets
      | form /= 2 = []
      | otherwise = [ rgba c 0.2 (Polygon [(k * tw, top), (k * tw * 0.45, top), (k * bw * 0.45, bot + 0.035), (k * bw, bot)]) | (k, c) <- [(-1, white), (1, (30, 15, 25))] ]
    speckles = [ rgba dark 0.5 (rectTL u v 0.014 0.012) | i <- [0 .. 25 :: Int], let u = -0.44 + 0.88 * fract (i2f i * 0.618034), let v = top + 0.06 + 0.7 * fract (i2f i * 0.754877), abs u < tw - (tw - bw) * ((v - top) / (bot - top)) - 0.02 ]
    glaze = rgba (mixCol lite white 0.3) 0.55 (Polygon (clipHalf (\(_, v) -> top + 0.11 - v) outline))
    shine = if mt == 1 then rgba white 0.7 (Polygon [(-tw * 0.72, top + 0.1), (-tw * 0.55, top + 0.1), (-bw * 0.62, bot - 0.1), (-bw * 0.8, bot - 0.1)]) else Blank
    ring' = if form == 2 then [(-tw, top), (-tw * 0.45, top - rh), (tw * 0.45, top - rh), (tw, top), (tw * 0.45, top + rh), (-tw * 0.45, top + rh)] else ellPts 0 top tw rh
    rim = Pictures [ (if mt == 1 then rgba (mixCol b white 0.6) 0.55 else rgba (mixCol b (20, 14, 16) 0.55) 1) (Polygon ring')
                   , (if mt == 1 then rgba (mixCol b white 0.25) 1 else rgba lite 1) (strokeU 0.022 (ring' ++ take 1 ring')) ]

-- へこみのない多角形を、f >= 0 の側だけに切る
clipHalf :: (Point -> Float) -> [Point] -> [Point]
clipHalf f ps = concat (zipWith edge ps (drop 1 ps ++ take 1 ps))
  where
    edge p@(x0, y0) q@(x1, y1)
      | a >= 0 && b >= 0 = [p]
      | a >= 0 = [p, cut]
      | b >= 0 = [cut]
      | otherwise = []
      where { a = f p; b = f q; t = a / (a - b); cut = (x0 + (x1 - x0) * t, y0 + (y1 - y0) * t) }

ellPts :: Float -> Float -> Float -> Float -> [Point]   -- だ円の輪郭
ellPts cx cy rx ry = [ (cx + rx * cos t, cy + ry * sin t) | k <- [0 .. 23 :: Int], let t = 2 * pi * i2f k / 24 ]

ellP :: Float -> Float -> Float -> Float -> Picture     -- 塗ったただ円
ellP cx cy rx ry = Polygon (ellPts cx cy rx ry)

-- ---- 名札の置き場所をさがす道具（重なりがいちばん小さい所へ。乱数なし）
type Box = (Float, Float, Float, Float)       -- 左上 (x, y)、幅、高さ

data Tag = Tag { tS :: String, tX, tY :: !Float, tCol :: !RGB }   -- 点 (tX, tY) に付ける名札（大きさ 14）

overlapArea :: Box -> Box -> Float -> Float   -- 四角の重なり（すき間 m もほしい）
overlapArea (ax, ay, aw, ah) (bx, by, bw, bh) m = max 0 (min (ax + aw) (bx + bw) - max ax bx + m) * max 0 (min (ay + ah) (by + bh) - max ay by + m)

bestRect :: [(Box, Float)] -> [Box] -> (Box, Float)     -- 候補 (四角, もとの悪さ) から、いちばんよいもの
bestRect cands blocks = case [ (extra + 10 * foldl' (\s q -> s + overlapArea r q 3) 0 blocks, c) | c@(r, extra) <- cands ] of
  [] -> ((0, 0, 0, 0), 0)
  (x : xs) -> snd (foldl' (\b c -> if fst c < fst b - 1e-4 then c else b) x xs)

-- 点のまわりの候補から選ぶ。fits = 枠からのはみ出し。返すのは四角と、点からの距離
placeLabels :: [Tag] -> [Box] -> (Box -> Float) -> [(Box, Float)]
placeLabels items blocks fits = map snd (iterate pass (zip cands (repeat ((-9999, -9999, 0, 0), 0))) !! 4)
  where
    cands = map cand items
    cand t = [ ((b, d * 2 + 50 * fits b), d) | d <- [10, 18, 28, 40, 54, 70, 90], a <- [0 .. 15 :: Int]
             , let { w = textW (tS t) 14; h = 16; u = cos (i2f a * pi / 8); v = sin (i2f a * pi / 8); b = (tX t + u * (d + w / 2) - w / 2, tY t + v * (d + h / 2) - h / 2, w, h) } ]
    pass now = go [] now
      where
        go _ [] = []
        go done ((cs, _) : rest) =
          let r = fst (bestRect (map fst cs) (blocks ++ done ++ map (fst . snd) rest))
              d = headOr 0 [ e | ((b, _), e) <- cs, b == r ]
          in (cs, (r, d)) : go (r : done) rest

drawLabels :: [Tag] -> [(Box, Float)] -> Picture        -- 遠くへ動かした名札には、細い引き出し線を付ける
drawLabels items put = Pictures (zipWith lead items put ++ zipWith name items put)
  where
    lead t ((x, y, w, h), d) = if d > 18 then Color (colA 150 (tCol t)) (Line [(tX t, tY t), (max x (min (x + w) (tX t)), max y (min (y + h) (tY t)))]) else Blank
    name t ((x, y, w, h), _) = Pictures [Color (colA 190 sheetC) (rectTL (x - 2) y (w + 4) h), txt 14 (tCol t) x (y + h * 0.86) (tS t)]

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env ps = Translate (negate (envW env) / 2) (envH env / 2) (Scale 1 (-1) (Pictures (Color (col paperC) (rectTL 0 0 (envW env) (envH env)) : ps)))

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

mousePos :: Env -> (Float, Float)             -- p5.js の mouseX, mouseY
mousePos env = let (mx, my) = envMouse env in (mx + envW env / 2, envH env / 2 - my)

inBox :: (Float, Float) -> Box -> Bool
inBox (px, py) (x, y, w, h) = px >= x && px < x + w && py >= y && py < y + h

-- 画面の文字は ASCII だけ
asciiText :: String -> String
asciiText = concatMap (\c -> case c of { '∞' -> "inf"; '−' -> "-"; _ -> [c] })

-- 大きさ sz・色 c の文字。(x, y) は文字の下の線の左はし・まん中・右はし
txt, txtC, txtR :: Float -> RGB -> Float -> Float -> String -> Picture
txt sz c x y s = Translate x y (Scale 1 (-1) (label 0 0 sz (col c) (asciiText s)))
txtC sz c x y s = txt sz c (x - textW s sz / 2) y s
txtR sz c x y s = txt sz c (x - textW s sz) y s

txtUp :: Float -> RGB -> Float -> Float -> String -> Picture   -- 右上がりにかたむけた文字（deg 度）
txtUp deg c x y s = Translate x y (Rotate deg (txt 14 c 0 0 s))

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

circleAt :: Float -> Float -> Float -> Picture -- 中心 (x, y)、直径 d の円
circleAt x y d = Translate x y (disc (max 0 d / 2))

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

sheetBox :: Float -> Float -> Float -> Float -> Picture -- 標本カード（うすい影と、紙の色の四角）
sheetBox x y w h = Pictures [Color (colA 26 (120, 104, 70)) (rectTL (x + 3) (y + 4) w h), Color (col sheetC) (rectTL x y w h), Color (col ruleC) (frameTL 1 x y w h)]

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
drawSelfTest env rs = txtR 14 (if all snd rs then mossC else badC) (envW env - 32) (envH env - 16) (selfTestLine rs)
