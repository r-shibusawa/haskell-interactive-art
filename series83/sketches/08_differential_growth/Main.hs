-- ============================================
-- 83-08 差分成長 ─ 閉じた線（点の輪）を育てる。近すぎる点どうしは押し合い、となりの点とは引き合い、並びはなめらかにそろう。
-- 辺が長くなったら、まん中に点を足す。点が増えても、外の円の中に収まるように押し返されるので、線はひだのように折りたたまれて広がる。
-- 押し合う相手は空間ハッシュで近くだけを調べる。点の数が上限に届いたら、増えるのをやめて、形を整えるだけになる
-- 操作：↑↓ 押し合う半径 / ← → そろえる強さ / スペース 一時停止 / N 新しい種 / R 最初から / P 点を表示 / S 画像を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns, RankNTypes #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (foldM, forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import qualified Data.IntMap.Strict as IM
import Data.List (foldl', sortBy)
import Data.Ord (comparing)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Int (Int32)
import Data.Word (Word32, Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

rs8, kls :: [Double]
rs8 = [7, 10, 14]                             -- ★ 押し合う半径の候補
kls = [0.04, 0.12, 0.3]                       -- ★ そろえる強さの候補（大きいほど、なめらかで大きなひだ）

cap8 :: Int
cap8 = 2400                                   -- ★ 点の上限

-- 外の円（中心 x, y と半径 r）
data Wall = Wall { wlX, wlY, wlR :: !Double }

data World = World
  { wRI, wKI, wSeed :: !Int
  , wDg      :: !Dg
  , wWall    :: !Wall
  , wPaused  :: !Bool
  , wShowPts :: !Bool
  , wTest    :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "83-08 Differential growth" (restart 800 world0))
  { skBack  = col bgc
  , skStart = \env -> do
      let rs = selfTest
      printSelfTest rs
      pure (restart (envH env) world0 { wTest = rs })
  , skStep  = \_ _ w -> pure (if wPaused w then w else w { wDg = iterate (step8 (Just (wWall w))) (wDg w) !! 3 })
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World 1 1 1 (makeDG 0 0 1 3 1 (params8 10 0.12)) (Wall 0 0 1) False False []

params8 :: Double -> Double -> DgP
params8 r kL = DgP { pR = r, pMaxE = r * 0.6, pKA = 0.2, pKR = 0.6, pKL = kL, pDgCap = cap8, pIns = 0 }

restart :: Float -> World -> World
restart height w =
  let r = (realToFrac height - 140) / 2
      wl = Wall (40 + r) (100 + r) r
  in w { wWall = wl, wDg = makeDG (wlX wl) (wlY wl) 30 30 (wSeed w) (params8 (rs8 !! wRI w) (kls !! wKI w)) { pIns = 1 } }

-- 外の円からはみ出した点は、円の上へ戻す
wallPush :: Wall -> Dg -> Dg
wallPush (Wall cx cy r) st =
  let f x y = let dx = x - cx
                  dy = y - cy
                  d = hypot dx dy
              in if d > r then (cx + (dx * r) / d, cy + (dy * r) / d) else (x, y)
      ps = U.zipWith f (dgXs st) (dgYs st)
  in st { dgXs = U.map fst ps, dgYs = U.map snd ps }

step8 :: Maybe Wall -> Dg -> Dg
step8 mw st = let s1 = dgStepFast (not (dgDone st)) st in maybe s1 (`wallPush` s1) mw

draw :: Env -> World -> Picture
draw env w =
  let g = wDg w
      Wall cx cy r = wWall w
      xs = U.toList (dgXs g)
      ys = U.toList (dgYs g)
      pts = zip xs ys
      n = length pts
      nxt = drop 1 pts ++ take 1 pts
      area = foldl' (\s ((x1, y1), (x2, y2)) -> s + (x1 * y2 - x2 * y1)) 0 (zip pts nxt)
      len = foldl' (\s ((x1, y1), (x2, y2)) -> s + hypot (x2 - x1) (y2 - y1)) 0 (zip pts nxt)
      p = dgP g
      -- 中を塗る（へこんだ形なので画素で。1 マス 3 ピクセル。外は台紙の色とうすい方眼）
      k = 3
      ox = fromIntegral (floor (cx - r) :: Int) :: Double
      oy = fromIntegral (floor (cy - r) :: Int) :: Double
      iw = ceiling (2 * r / k) + 1 :: Int
      mask = polyMask iw iw k ox oy pts
      fillC = mixCol leaf panelc 0.75
      onGrid v = let a = fromIntegral (ceiling (v / 32) :: Int) * 32 in a < v + k
      bgAt i j = if onGrid (ox + i2d i * k) || onGrid (oy + i2d j * k) then mixCol bgc gridc (1 / 3) else bgc
      img = pixPic iw iw (\i j -> if mask U.! (j * iw + i) then fillC else bgAt i j)
      rx = f2 (cx + r + 50)
      info = [ ("points " ++ show n ++ " / " ++ show cap8 ++ (if dgDone g then " (cap reached)" else ""), ink, 16)
             , ("line length L = " ++ fmtN len 0 ++ "   area A = " ++ fmtN (abs area / 2) 0, ink, 15)
             , ("L / sqrt(A) = " ++ fmtN (len / sqrt (abs area / 2 + 1e-9)) 1 ++ " (circle 3.5; folds raise it)", leaf, 14)
             , ("push radius R = " ++ jsNum (pR p) ++ "   split edge > " ++ fmtN (pMaxE p) 1, coral, 14)
             , ("smoothing kL = " ++ jsNum (pKL p) ++ "   seed " ++ show (wSeed w) ++ (if wPaused w then "   (paused)" else ""), coral, 14)
             , ("1. Points within R push apart", dimc, 14)
             , ("2. Neighbours attract, smooth to the middle", dimc, 14)
             , ("3. Split long edges, plus a random one", dimc, 14) ]
  in view env
       [ paperBoard env
       , hudTitle env "Differential growth: push, pull, add points -> the line folds up" "Up/Down push radius   Left/Right smoothing   Space pause   N new seed   R restart   P show points   S save image"
       , placePix (f2 ox) (f2 oy) (i2f iw * 3) (i2f iw * 3) iw iw img
       , Color (col linec) (ringAt (f2 cx) (f2 cy) (f2 (2 * r)) 1.5)
       , Color (col leaf) (polyline 2.2 [ (f2 x, f2 y) | (x, y) <- pts ++ take 1 pts ])
       , if wShowPts w then Color (col coral) (Pictures [ circleAt (f2 x) (f2 y) 3.5 | (x, y) <- pts ]) else Blank
       , panelBox rx 100 (envW env - rx - 30) 330
       , Pictures [ note s (rx + 16) (134 + i2f i * 36) c z | (i, (s, c, z)) <- zip [0 :: Int ..] info ]
       , drawSelfTest env (wTest w) ]

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (SpecialKey KeyUp) Down _ _ -> re w { wRI = min (length rs8 - 1) (wRI w + 1) }
  EventKey (SpecialKey KeyDown) Down _ _ -> re w { wRI = max 0 (wRI w - 1) }
  EventKey (SpecialKey KeyRight) Down _ _ -> re w { wKI = min (length kls - 1) (wKI w + 1) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> re w { wKI = max 0 (wKI w - 1) }
  EventKey (SpecialKey KeySpace) Down _ _ -> pure w { wPaused = not (wPaused w) }
  EventKey (Char ch) Down _ _
    | ch `elem` "pP" -> pure w { wShowPts = not (wShowPts w) }
    | ch `elem` "nN" -> re w { wSeed = wSeed w + 1 }
    | ch `elem` "rR" -> re w
    | ch `elem` "sS" -> do { saveSvg "differential_growth" env (draw env w); pure w }
  _ -> pure w
  where re w' = pure (restart (envH env) w')

-- ---------- やってみよう ----------
-- 1. そろえる強さを 0.04 と 0.3 でくらべよう。ひだの大きさが変わる
-- 2. P で点を表示して、どこで点が増えているかを見よう（ひだの先？内側？）
-- 3. 外の円（wallPush）をなくすと？ 長方形にすると？
-- 4. 点を足す場所を「左半分だけ」にすると、片側だけ育つ（dgStep のランダムな辺の選び方）

-- ---- 自己テスト（p5.js 版と同じ項目）
selfTest :: [(String, Bool)]
selfTest =
  let pp = params8 10 0.12
      wl = Wall 200 200 190
      settle g = iterate (wallPush wl . dgStepFast False) g !! 150
      runs = [ settle (iterate (step8 (Just wl)) (makeDG 200 200 30 30 sd pp { pDgCap = 300 }) !! 600) | sd <- [1, 2, 3] ]
      ptsOf g = let xs = dgXs g; ys = dgYs g; n = U.length xs in (n, \i -> (xs U.! (i `mod` n), ys U.! (i `mod` n)))
      closedOk g = let (n, pt) = ptsOf g in and [ hypot (x2 - x1) (y2 - y1) <= 2 * pMaxE pp | i <- [0 .. n - 1], let (x1, y1) = pt i, let (x2, y2) = pt (i + 1) ]
      crossOk g = let (n, pt) = ptsOf g
                  in not (or [ segCross x1 y1 x2 y2 x3 y3 x4 y4 0 | i <- [0 .. n - 1], j <- [i + 2 .. n - 1], not (i == 0 && j == n - 1)
                             , let (x1, y1) = pt i, let (x2, y2) = pt (i + 1), let (x3, y3) = pt j, let (x4, y4) = pt (j + 1) ])
      gaps = map (`dgMinGap` 4) runs
      minG = foldl' min (1 / 0) gaps
      hh g = foldl' (\h i -> hashInts (hashInts h (q6 (dgXs g U.! i))) (q6 (dgYs g U.! i))) hashStart [0 .. U.length (dgXs g) - 1]
      a = iterate (step8 (Just wl)) (makeDG 200 200 30 30 5 pp) !! 200
      b = iterate (step8 (Just wl)) (makeDG 200 200 30 30 5 pp) !! 200
      ax = dgXs a
      ay = dgYs a
      na = U.length ax
      hs = hashBuild (pR pp) ax ay
      dd i j = hypot (ax U.! j - ax U.! i) (ay U.! j - ay U.! i)
      okH = and [ sortBy compare (hashFold hs (ax U.! i) (ay U.! i) (pR pp) (\acc j -> if dd i j < pR pp then j : acc else acc) [])
                  == [ j | j <- [0 .. na - 1], dd i j < pR pp ] | i <- [0, 7 .. na - 1] ]
  in [ ("点の上限で増えるのが止まる（3 つの種で、どれも ちょうど 300 点）", all (\g -> U.length (dgXs g) == 300) runs)
     , ("線は閉じたまま：最後の点 → 最初の点の辺もふくめ、どの辺も 2·maxE 以下（3 つの種）", all closedOk runs)
     , ("落ちついたあと、輪の上で 4 つ以上はなれた点どうしは R/2 以上はなれている（いちばん近くて " ++ fmtN minG 2 ++ "）", all (>= pR pp / 2) gaps)
     , ("閉じた線は自分と交差しない（辺の組を総当たり、3 つの種）", all crossOk runs)
     , ("同じ種 → 同じ形（座標を 1e-6 に丸めたハッシュ）", hh a == hh b && na > 100)
     , ("空間ハッシュで見つけた R 以内の点 = 総当たりで見つけた点", okH) ]

-- ---- このスケッチの道具：差分成長の 1 回（道具の dgStep と同じ計算・同じ足す順番。2400 点でも速いように、
-- 空間ハッシュを「マスごとに並べかえた配列」にして、力を書きかえられる配列にためる）
dgStepFast :: Bool -> Dg -> Dg
dgStepFast grow st =
  let p = dgP st
      xs = dgXs st
      ys = dgYs st
      n = U.length xs
      cs = pR p
      cxI = U.map (\x -> floorI (x / cs)) xs
      cyI = U.map (\y -> floorI (y / cs)) ys
      gx0 = U.minimum cxI
      gy0 = U.minimum cyI
      gw = U.maximum cxI - gx0 + 1
      gh = U.maximum cyI - gy0 + 1
      half = pMaxE p * 0.5
      lim = pR p * 0.25
      (xs1, ys1) = runST $ do
        -- マスごとの点の番号（マスの中は番号の小さい順 = 入れた順）
        let cellOf i = (U.unsafeIndex cxI i - gx0) * gh + (U.unsafeIndex cyI i - gy0)
            nc = gw * gh
        cnt <- UM.replicate (nc + 1) (0 :: Int)
        forM_ [0 .. n - 1] $ \i -> UM.modify cnt (+ 1) (cellOf i + 1)
        forM_ [1 .. nc] $ \c -> do { a <- UM.read cnt (c - 1); UM.modify cnt (+ a) c }
        start <- U.freeze cnt
        fillp <- U.thaw start
        ids <- UM.new (max 1 n)
        forM_ [0 .. n - 1] $ \i -> do { q <- UM.read fillp (cellOf i); UM.write ids q i; UM.write fillp (cellOf i) (q + 1) }
        idv <- U.unsafeFreeze ids
        ox <- UM.new n
        oy <- UM.new n
        forM_ [0 .. n - 1] $ \i -> do
          let a = (i + n - 1) `mod` n
              b = (i + 1) `mod` n
              x = U.unsafeIndex xs i
              y = U.unsafeIndex ys i
              xa = U.unsafeIndex xs a
              ya = U.unsafeIndex ys a
              xb = U.unsafeIndex xs b
              yb = U.unsafeIndex ys b
              f0x = 0 + pKL p * ((xa + xb) / 2 - x)
              f0y = 0 + pKL p * ((ya + yb) / 2 - y)
              pull (fx, fy) j = let xj = U.unsafeIndex xs j
                                    yj = U.unsafeIndex ys j
                                    d = hypotF (xj - x) (yj - y)
                                in if d > half then (fx + (pKA p * (xj - x) * (d - half)) / d, fy + (pKA p * (yj - y) * (d - half)) / d) else (fx, fy)
              (f1x, f1y) = pull (pull (f0x, f0y) a) b
              qx0 = floorI ((x - cs) / cs)
              qx1 = floorI ((x + cs) / cs)
              qy0 = floorI ((y - cs) / cs)
              qy1 = floorI ((y + cs) / cs)
              goCell !fx !fy q e
                | q >= e = (fx, fy)
                | otherwise =
                    let j = U.unsafeIndex idv q
                    in if j == i then goCell fx fy (q + 1) e else
                         let dx = x - U.unsafeIndex xs j
                             dy = y - U.unsafeIndex ys j
                             d = hypotF dx dy
                         in if d < pR p && d > 1e-9 then let f = (pKR p * (pR p - d)) / pR p / d in goCell (fx + dx * f) (fy + dy * f) (q + 1) e
                            else goCell fx fy (q + 1) e
              goY !fx !fy ix iy
                | iy > qy1 = (fx, fy)
                | ix - gx0 < 0 || ix - gx0 >= gw || iy - gy0 < 0 || iy - gy0 >= gh = goY fx fy ix (iy + 1)
                | otherwise = let c = (ix - gx0) * gh + (iy - gy0)
                                  (u, v) = goCell fx fy (U.unsafeIndex start c) (U.unsafeIndex start (c + 1))
                              in goY u v ix (iy + 1)
              goX !fx !fy ix
                | ix > qx1 = (fx, fy)
                | otherwise = let (u, v) = goY fx fy ix qy0 in goX u v (ix + 1)
              (fx2, fy2) = goX f1x f1y qx0
              l = hypotF fx2 fy2
              m = if l > lim then lim / l else 1
          UM.write ox i (x + fx2 * m)
          UM.write oy i (y + fy2 * m)
        a1 <- U.unsafeFreeze ox
        b1 <- U.unsafeFreeze oy
        pure (a1, b1)
      steps = dgSteps st + 1
      cap = pDgCap p
  in if n == 0 then st else
     if not grow || n >= cap then st { dgXs = xs1, dgYs = ys1, dgSteps = steps, dgDone = dgDone st || n >= cap }
     else
       let go !i !len acc
             | i >= n = reverse acc
             | otherwise = let b = (i + 1) `mod` n
                               x = U.unsafeIndex xs1 i
                               y = U.unsafeIndex ys1 i
                               xb = U.unsafeIndex xs1 b
                               yb = U.unsafeIndex ys1 b
                               len1 = len + 1
                           in if len1 + (n - i) <= cap && hypotF (xb - x) (yb - y) > pMaxE p
                                then go (i + 1) (len1 + 1) (((x + xb) / 2, (y + yb) / 2) : (x, y) : acc)
                                else go (i + 1) len1 ((x, y) : acc)
           pts = go 0 0 []
           m = length pts
           ins = if pIns p == 0 then 2 else pIns p
           (pts2, g2) = if m < cap && steps `mod` ins == 0
                          then let (k, g) = rndIntOf (dgRng st) m
                                   pv = V.fromList pts
                                   (xk, yk) = pv V.! k
                                   (xb, yb) = pv V.! ((k + 1) `mod` m)
                                   (before, after) = splitAt (k + 1) pts
                               in (before ++ [((xk + xb) / 2, (yk + yb) / 2)] ++ after, g)
                          else (pts, dgRng st)
       in st { dgXs = U.fromList (map fst pts2), dgYs = U.fromList (map snd pts2), dgSteps = steps, dgRng = g2 }

-- Math.hypot と同じ計算（NaN・無限大の判定を比較で行う速い版）
hypotF :: Double -> Double -> Double
hypotF a b
  | aa == 1 / 0 || ab == 1 / 0 = 1 / 0
  | a /= a || b /= b = 0 / 0
  | mx == 0 = 0
  | otherwise = sqrt p2 * mx
  where
    aa = abs a
    ab = abs b
    mx = if ab > aa then ab else aa
    n1 = aa / mx
    su1 = n1 * n1 - 0
    p1 = 0 + su1
    c1 = (p1 - 0) - su1
    n2 = ab / mx
    su2 = n2 * n2 - c1
    p2 = p1 + su2
{-# INLINE hypotF #-}

-- ==================================================
-- ここから下は「育てる道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32。育てるものごとに自分の乱数の列（Rng）を持つ
-- ==================================================
-- ---- 色と小さな道具（標本箱：あたたかいクリーム色の台紙に、こげ茶の文字。サンゴ色（明るめ）と葉の緑（暗め）で明るさを変える）
type RGB = (Float, Float, Float)

bgc, ink, coral, leaf, ochre, slate, plum, dimc, panelc, linec, gridc :: RGB
bgc = (244, 238, 224)                         -- 台紙（クリーム色）
ink = (62, 44, 32)                            -- 文字（こげ茶）
coral = (222, 104, 80)
leaf = (58, 122, 68)
ochre = (196, 146, 58)
slate = (78, 110, 140)
plum = (140, 84, 120)
dimc = (128, 108, 90)
panelc = (250, 246, 236)
linec = (204, 190, 168)
gridc = (235, 227, 210)

-- 2 つの色のあいだ（t は 0〜1 にはさむ）
mixCol :: RGB -> RGB -> Double -> RGB
mixCol (a0, a1, a2) (b0, b1, b2) t0 = let t = f2 (clampv t0 0 1) in (a0 + (b0 - a0) * t, a1 + (b1 - a1) * t, a2 + (b2 - a2) * t)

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

sumOf :: [Double] -> Double                   -- 左から順に足す（JavaScript の for と同じ順番）
sumOf = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

f2 :: Double -> Float                         -- 描くときの Float（NaN は 0）
f2 v = if isFin v then realToFrac v else 0

i2f :: Int -> Float
i2f = fromIntegral

i2d :: Int -> Double
i2d = fromIntegral

-- JavaScript の Math.round（.5 は大きいほうへ）と Math.floor
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

floorI :: Double -> Int
floorI v = if isNaN v || isInfinite v then 0 else floor (clampv v (-1e15) 1e15)

-- Math.max・Math.min と同じく NaN が混じったら NaN
maxN, minN :: Double -> Double -> Double
maxN a b = if isNaN a || isNaN b then 0 / 0 else max a b
minN a b = if isNaN a || isNaN b then 0 / 0 else min a b

-- Math.max(...a)・Math.min(...a)（NaN が混じれば NaN、空なら −∞・+∞）
maxL, minL :: [Double] -> Double
maxL = foldl' maxN (-1 / 0)
minL = foldl' minN (1 / 0)

-- Math.hypot(a, b, …)（JavaScript エンジンと同じ計算：最大で割ってから足す）
hypotJs :: [Double] -> Double
hypotJs xs
  | any isInfinite xs = 1 / 0
  | any isNaN xs = 0 / 0
  | mx == 0 = 0
  | otherwise = sqrt s * mx
  where
    mx = foldl' (\m v -> let a = abs v in if a > m then a else m) 0 xs
    (s, _) = foldl' (\(sm, c) v -> let n = abs v / mx
                                       su = n * n - c
                                       p = sm + su
                                   in (p, (p - sm) - su)) (0, 0) xs

-- 2 つの数の Math.hypot（hypotJs [a, b] と同じ計算を、リストを作らずに）
hypot :: Double -> Double -> Double
hypot a b
  | isInfinite a || isInfinite b = 1 / 0
  | isNaN a || isNaN b = 0 / 0
  | mx == 0 = 0
  | otherwise = sqrt p2 * mx
  where
    aa = abs a
    ab = abs b
    mx = if ab > aa then ab else aa
    n1 = aa / mx
    su1 = n1 * n1 - 0
    p1 = 0 + su1
    c1 = (p1 - 0) - su1
    n2 = ab / mx
    su2 = n2 * n2 - c1
    p2 = p1 + su2
{-# INLINE hypot #-}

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

-- 長さ n までに（古いものから捨てる。p5.js 版の push → shift）
pushCap :: Int -> a -> [a] -> [a]
pushCap n v xs = let ys = xs ++ [v] in if length ys > n then drop (length ys - n) ys else ys

-- いちばん小さい値の番号（同点なら小さい番号）
argMin :: [Double] -> Int
argMin xs = fst (foldl' (\(bi, bv) (i, v) -> if v < bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))

-- 1 次元の配列の i 番目（なければ 0）
outAt :: U.Vector Double -> Int -> Double
outAt v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

vec :: [Double] -> U.Vector Double
vec = U.fromList

-- 数を書く（p5.js 版の fmtN：toFixed(d)、"-0.00" は "0.00" に。∞ は画面では inf）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "-" else "") ++ fixedDigits n d
  where n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer

fixedDigits :: Integer -> Int -> String
fixedDigits n d =
  let ds = show n
      padded = replicate (d + 1 - length ds) '0' ++ ds
      (ip, fp) = splitAt (length padded - d) padded
  in if d > 0 then ip ++ "." ++ fp else ip

-- v.toExponential(d)（例 6.7e-9）
toExpN :: Int -> Double -> String
toExpN d v
  | not (isFin v) = jsNum v
  | v == 0 = "0" ++ (if d > 0 then "." ++ replicate d '0' else "") ++ "e+0"
  | otherwise =
      let a = toRational (abs v)
          top = 10 ^ (d + 1) :: Integer
          e0 = floor (logBase 10 (abs v)) :: Int
          pick e = (floor (a / (10 ^^ (e - d)) + 1 / 2) :: Integer, e)
          (n1, e1) = let (n, e) = pick e0 in if n >= top then pick (e0 + 1) else if n < top `div` 10 then pick (e0 - 1) else (n, e)
          (n2, e2) = if n1 >= top then (n1 `div` 10, e1 + 1) else (n1, e1)
          ds = show n2
      in (if v < 0 then "-" else "") ++ take 1 ds ++ (if d > 0 then "." ++ drop 1 ds else "") ++ "e" ++ (if e2 >= 0 then "+" else "-") ++ show (abs e2)

-- JavaScript の数の書き方（String(v)：いちばん短い 10 進数）
jsNum :: Double -> String
jsNum v
  | isNaN v = "NaN"
  | isInfinite v = if v > 0 then "Infinity" else "-Infinity"
  | v == 0 = "0"
  | v < 0 = '-' : jsNum (negate v)
  | otherwise =
      let (ds0, e) = floatToDigits 10 v
          ds = concatMap show ds0
          k = length ds
      in if e >= k && e <= 21 then ds ++ replicate (e - k) '0'
         else if e > 0 && e <= 21 then take e ds ++ "." ++ drop e ds
         else if e > -6 && e <= 0 then "0." ++ replicate (negate e) '0' ++ ds
         else take 1 ds ++ (if k > 1 then "." ++ drop 1 ds else "") ++ "e" ++ (if e - 1 >= 0 then "+" else "-") ++ show (abs (e - 1))

-- +v.toPrecision(k)（有効数字 k 桁に丸めた数）と、その書き方（目盛りの数）
roundPrec :: Int -> Double -> Double
roundPrec k v
  | not (isFin v) || v == 0 = 0
  | otherwise =
      let a = toRational (abs v)
          e0 = floor (logBase 10 (abs v)) :: Int
          top = 10 ^ k :: Integer
          pick e = (floor (a / (10 ^^ (e - k + 1)) + 1 / 2) :: Integer, e)
          (n1, e1) = let (n, e) = pick e0 in if n >= top then pick (e0 + 1) else if n < top `div` 10 then pick (e0 - 1) else (n, e)
          (n2, e2) = if n1 >= top then (n1 `div` 10, e1 + 1) else (n1, e1)
          r = fromRational (fromIntegral n2 * 10 ^^ (e2 - k + 1)) :: Double
      in if v < 0 then negate r else r

precN :: Int -> Double -> String
precN k = jsNum . roundPrec k

type V2 = (Double, Double)                    -- 2 次元の点・ベクトル

-- いちばん大きい値の番号（同点なら小さい番号。p5.js 版の argMax）
argMax :: [Double] -> Int
argMax xs = fst (foldl' (\(bi, bv) (i, v) -> if v > bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))

-- JavaScript の a % b（小数でもちょうど。符号は a と同じ）
jsMod :: Double -> Double -> Double
jsMod a b
  | not (isFin a) || isNaN b || b == 0 = 0 / 0
  | isInfinite b = a
  | abs a < abs b = a
  | otherwise = let ra = toRational a
                    rb = toRational b
                    q = truncate (ra / rb) :: Integer
                in fromRational (ra - rb * fromIntegral q)

-- ---- 種つきの乱数（同じ種なら毎回同じ列 → 実験をくり返せる。p5.js 版の mulberry32 と同じ）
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

-- seedRng(s)：列を種 s から始め直す（0 なら 1）
seedRng :: Int -> R ()
seedRng s = R (\_ -> ((), rngOf s))

rngOf :: Int -> Rng
rngOf s = let w = fromIntegral s :: Word32 in Rng (if w == 0 then 1 else w)

-- 種 s から始めて結果だけ
withSeed :: Int -> R a -> a
withSeed s m = fst (runR m (rngOf s))

-- 乱数の列 g で計算して、(結果, 進んだ列)
runWith :: Rng -> R a -> (a, Rng)
runWith g m = runR m g

-- いまの列を覚えておいて、あとで戻す（p5.js 版の keep = rngState … rngState = keep）
keepRng :: R a -> R a
keepRng m = R (\s -> (fst (runR m s), s))

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\(Rng s) -> let a = s + 0x6d2b79f5 in (rndOut a, Rng a))

-- 別の用事で乱数を使うときは、今の位置を預けて、あとで戻す（p5.js 版の rngPush(s) … rngPop()）
withRngPush :: Int -> R a -> R a
withRngPush s m = R (\g -> (fst (runR m (rngOf s)), g))

rndRange :: Double -> Double -> R Double      -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd

rndInt :: Int -> R Int                        -- 0〜n−1 の整数
rndInt n = fmap (\u -> min (n - 1) (floorI (u * i2d n))) rnd

-- 標準正規分布（ボックス-ミュラー、u = 1 − rnd() なので log(0) にならない）
randn :: R Double
randn = do
  u0 <- rnd
  v <- rnd
  let u = 1 - u0
  pure (sqrt (-2 * log u) * cos (2 * pi * v))

-- n 回くり返して結果を順に集める（1 回ずつ状態を進める）
replicateR :: Int -> R a -> R [a]
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

-- 乱数を使う左たたみ込み（JavaScript の for で状態を書きかえていく計算）
foldlR :: (b -> a -> R b) -> b -> [a] -> R b
foldlR f = go
  where go !acc [] = pure acc
        go !acc (x : xs) = f acc x >>= \a -> go a xs
-- 1 つの乱数の列から 1 つ引く（p5.js 版の rndOf(r)）→ (0〜1 の値, 進んだ列)
rndOf :: Rng -> (Double, Rng)
rndOf (Rng s) = let a = s + 0x6d2b79f5 in (rndOut a, Rng a)

-- 0〜n−1 の整数（p5.js 版の rndIntOf）
rndIntOf :: Rng -> Int -> (Int, Rng)
rndIntOf g n = let (u, g') = rndOf g in (min (n - 1) (floorI (u * i2d n)), g')

rngW :: Rng -> Word32
rngW (Rng s) = s

-- 整数を 1 つずつ混ぜるハッシュ（FNV 風。p5.js 版の hashInts、hashStart）
hashInts :: Word32 -> Int -> Word32
hashInts h v = (h `xor` fromIntegral v) * 16777619

hashStart :: Word32
hashStart = 2166136261

-- 小数は 1e-6 に丸めてからハッシュに入れる（Math.round(v·1e6)）
q6 :: Double -> Int
q6 v = jsRound (v * 1e6)

-- ---- 空間ハッシュ：平面を一辺 cs のマスに分けて、点の番号をマスごとに覚える。近くの点だけを調べれば済む（全部の組を調べない）
data SHash = SHash { shCs :: !Double, shM :: !(IM.IntMap [Int]) }

makeHash :: Double -> SHash
makeHash cs = SHash cs IM.empty

hashKey :: Int -> Int -> Int
hashKey ix iy = (ix + 32768) * 65536 + (iy + 32768)

-- 番号 i の点 (x, y) を入れる（同じマスの中は入れた順）
hashAdd :: Double -> Double -> Int -> SHash -> SHash
hashAdd x y i (SHash cs m) = SHash cs (IM.insertWith (\new old -> old ++ new) (hashKey (floorI (x / cs)) (floorI (y / cs))) [i] m)

-- 点を 0, 1, 2, … の順に全部入れたハッシュ
hashBuild :: Double -> U.Vector Double -> U.Vector Double -> SHash
hashBuild cs xs ys =
  let n = U.length xs
      ins m i = IM.insertWith (++) (hashKey (floorI (U.unsafeIndex xs i / cs)) (floorI (U.unsafeIndex ys i / cs))) [i] m
  in SHash cs (foldl' ins IM.empty [n - 1, n - 2 .. 0])

-- (x, y) から r 以内かもしれない点の番号を、p5.js 版と同じ順に左たたみ込み（距離は呼ぶ側で確かめる）
hashFold :: SHash -> Double -> Double -> Double -> (b -> Int -> b) -> b -> b
hashFold (SHash cs m) x y r f z0 =
  let x0 = floorI ((x - r) / cs)
      x1 = floorI ((x + r) / cs)
      y0 = floorI ((y - r) / cs)
      y1 = floorI ((y + r) / cs)
      goX !z ix | ix > x1 = z
                | otherwise = goX (goY z ix y0) (ix + 1)
      goY !z ix iy | iy > y1 = z
                   | otherwise = goY (case IM.lookup (hashKey ix iy) m of
                                        Nothing -> z
                                        Just ids -> foldl' f z ids) ix (iy + 1)
  in goX z0 x0

-- r 以内でいちばん近い点 →（番号, 距離）。なければ (−1, ∞)。同じ距離なら小さい番号
nearestIn :: SHash -> (Int -> Double) -> (Int -> Double) -> Double -> Double -> Double -> (Int, Double)
nearestIn h xOf yOf x y r =
  let step (!best, !bd) i = let d = hypot (xOf i - x) (yOf i - y)
                            in if d <= bd && (best < 0 || d < bd || i < best) then (i, d) else (best, bd)
      (b, dd) = hashFold h x y r step (-1, r)
  in if b < 0 then (-1, 1 / 0) else (b, dd)

-- ---- 差分成長：閉じた折れ線（点の輪）。となりとは引き合い、近すぎる点どうしは押し合い、長くなった辺には点を足す
-- DgP { 押し合う半径 R, この長さを越えた辺は 2 つに分ける maxE, となりへ引く強さ kA, 押す強さ kR, まっすぐにそろえる強さ kL, 点の上限 cap, 何回に 1 回ランダムな辺に点を足すか ins }
data DgP = DgP { pR, pMaxE, pKA, pKR, pKL :: !Double, pDgCap, pIns :: !Int }

data Dg = Dg { dgXs, dgYs :: !(U.Vector Double), dgP :: !DgP, dgRng :: !Rng, dgDone :: !Bool, dgSteps :: !Int }

makeDG :: Double -> Double -> Double -> Int -> Int -> DgP -> Dg
makeDG cx cy r0 n sd p =
  let go g i acc | i >= n = (reverse acc, g)
                 | otherwise = let (u, g') = rndOf g
                                   a = (2 * pi * i2d i) / i2d n
                                   rr = r0 * (1 + 0.08 * (u - 0.5))
                               in go g' (i + 1) ((cx + rr * cos a, cy + rr * sin a) : acc)
      (pts, g1) = go (rngOf sd) 0 []
  in Dg (U.fromList (map fst pts)) (U.fromList (map snd pts)) p g1 False 0

-- 1 回ぶん動かす。grow のときだけ点を足す
dgStep :: Bool -> Dg -> Dg
dgStep grow st =
  let p = dgP st
      xs = dgXs st
      ys = dgYs st
      n = U.length xs
      h = hashBuild (pR p) xs ys
      half = pMaxE p * 0.5
      force i =
        let a = (i + n - 1) `mod` n
            b = (i + 1) `mod` n
            x = U.unsafeIndex xs i
            y = U.unsafeIndex ys i
            xa = U.unsafeIndex xs a
            ya = U.unsafeIndex ys a
            xb = U.unsafeIndex xs b
            yb = U.unsafeIndex ys b
            f0x = 0 + pKL p * ((xa + xb) / 2 - x)                                 -- そろえる：となり 2 つのまん中へ
            f0y = 0 + pKL p * ((ya + yb) / 2 - y)
            pull (fx, fy) j = let xj = U.unsafeIndex xs j
                                  yj = U.unsafeIndex ys j
                                  d = hypot (xj - x) (yj - y)
                              in if d > half then (fx + (pKA p * (xj - x) * (d - half)) / d, fy + (pKA p * (yj - y) * (d - half)) / d) else (fx, fy)
            (f1x, f1y) = pull (pull (f0x, f0y) a) b
            push (!fx, !fy) j =                                                   -- 押し合う：R 以内の点（空間ハッシュで近くだけ）
              if j == i then (fx, fy) else
                let dx = x - U.unsafeIndex xs j
                    dy = y - U.unsafeIndex ys j
                    d = hypot dx dy
                in if d < pR p && d > 1e-9 then let f = (pKR p * (pR p - d)) / pR p / d in (fx + dx * f, fy + dy * f) else (fx, fy)
        in hashFold h x y (pR p) push (f1x, f1y)
      fs = V.generate n force
      lim = pR p * 0.25
      xs1 = U.imap (\i v -> let (fx, fy) = fs V.! i; l = hypot fx fy; m = if l > lim then lim / l else 1 in v + fx * m) xs
      ys1 = U.imap (\i v -> let (fx, fy) = fs V.! i; l = hypot fx fy; m = if l > lim then lim / l else 1 in v + fy * m) ys
      steps = dgSteps st + 1
      cap = pDgCap p
  in if not grow || n >= cap then st { dgXs = xs1, dgYs = ys1, dgSteps = steps, dgDone = dgDone st || n >= cap }
     else
       let split i = let b = (i + 1) `mod` n
                         x = U.unsafeIndex xs1 i
                         y = U.unsafeIndex ys1 i
                         xb = U.unsafeIndex xs1 b
                         yb = U.unsafeIndex ys1 b
                     in (x, y, xb, yb)
           go !i !len acc
             | i >= n = reverse acc
             | otherwise = let (x, y, xb, yb) = split i
                               len1 = len + 1
                           in if len1 + (n - i) <= cap && hypot (xb - x) (yb - y) > pMaxE p                  -- 長い辺のまん中に点を足す
                                then go (i + 1) (len1 + 1) (((x + xb) / 2, (y + yb) / 2) : (x, y) : acc)
                                else go (i + 1) len1 ((x, y) : acc)
           pts = go 0 0 []
           m = length pts
           ins = if pIns p == 0 then 2 else pIns p
           (pts2, g2) = if m < cap && steps `mod` ins == 0                                                     -- ときどき、ランダムな辺にも点を足す（育ち続けるため）
                          then let (k, g) = rndIntOf (dgRng st) m
                                   pv = V.fromList pts
                                   (xk, yk) = pv V.! k
                                   (xb, yb) = pv V.! ((k + 1) `mod` m)
                                   (before, after) = splitAt (k + 1) pts
                               in (before ++ [((xk + xb) / 2, (yk + yb) / 2)] ++ after, g)
                          else (pts, dgRng st)
       in st { dgXs = U.fromList (map fst pts2), dgYs = U.fromList (map snd pts2), dgSteps = steps, dgRng = g2 }

-- 輪の上で skip 個以上はなれた点どうしの、いちばん近い距離（総当たり）
dgMinGap :: Dg -> Int -> Double
dgMinGap st skip =
  let xs = dgXs st
      ys = dgYs st
      n = U.length xs
  in foldl' min (1 / 0) [ hypot (xs U.! i - xs U.! j) (ys U.! i - ys U.! j) | i <- [0 .. n - 1], j <- [i + 1 .. n - 1], min (j - i) (n - (j - i)) >= skip ]

-- ---- 線分の道具
-- 2 本の線分が「本当に交差」しているか（端で触れるだけ・T 字はふくめない）
segCross :: Double -> Double -> Double -> Double -> Double -> Double -> Double -> Double -> Double -> Bool
segCross ax ay bx by cx cy dx dy e =
  let rx = bx - ax
      ry = by - ay
      sx = dx - cx
      sy = dy - cy
      den = rx * sy - ry * sx
      t = ((cx - ax) * sy - (cy - ay) * sx) / den
      u = ((cx - ax) * ry - (cy - ay) * rx) / den
  in abs den >= 1e-12 && t > e && t < 1 - e && u > e && u < 1 - e

-- 線分 a→b が線分 c–d に当たる位置 t（0〜1）。当たらなければ −1
segHitT :: Double -> Double -> Double -> Double -> Double -> Double -> Double -> Double -> Double
segHitT ax ay bx by cx cy dx dy =
  let rx = bx - ax
      ry = by - ay
      sx = dx - cx
      sy = dy - cy
      den = rx * sy - ry * sx
      t = ((cx - ax) * sy - (cy - ay) * sx) / den
      u = ((cx - ax) * ry - (cy - ay) * rx) / den
  in if abs den < 1e-12 then -1 else if t >= 0 && t <= 1 && u >= 0 && u <= 1 then t else -1

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- クリーム色の台紙にうすい方眼（32 ピクセルごと）
paperBoard :: Env -> Picture
paperBoard env =
  let w = envW env
      h = envH env
      grid = [ Line [(x, 0), (x, h)] | k <- [0 .. floor (w / 32) :: Int], let x = i2f k * 32 ]
          ++ [ Line [(0, y), (w, y)] | k <- [0 .. floor (h / 32) :: Int], let y = i2f k * 32 ]
  in Pictures [Color (col bgc) (rectTL 0 0 w h), Color (col gridc) (Pictures grid)]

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
  in if not (l > 0) || not (per > 0) then Blank else
       Pictures [ lineW wt (p s) (p (min l (s + on))) | s <- takeWhile (< l) (iterate (+ per) 0) ]

-- 点線の折れ線
dashPath :: Float -> Float -> Float -> [(Float, Float)] -> Picture
dashPath wt on off pts = Pictures [ dashLine wt x1 y1 x2 y2 on off | ((x1, y1), (x2, y2)) <- zip pts (drop 1 pts) ]

-- 画面の文字は ASCII だけ（∞ や − などは近い ASCII に直す）
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '∞' -> "inf"; '−' -> "-"; '×' -> "x"; '≈' -> "~"; '≤' -> "<="; '≥' -> ">="; '→' -> "->"; '←' -> "<-"
          '·' -> "."; '…' -> "..."; '✓' -> "OK"; '✗' -> "x"; 'π' -> "pi"; 'α' -> "alpha"; 'β' -> "beta"; 'θ' -> "theta"
          'ω' -> "omega"; 'τ' -> "tau"; 'Δ' -> "d"; '°' -> " deg"; '²' -> "^2"; '³' -> "^3"; 'μ' -> "mu"; '±' -> "+-"
          'σ' -> "s"; 'φ' -> "phi"; 'ψ' -> "psi"; 'ε' -> "eps"; 'γ' -> "gamma"; 'λ' -> "lambda"; 'η' -> "eta"
          'Σ' -> "sum "; '√' -> "sqrt"; '≠' -> "!="; '↑' -> "^"; '↓' -> "v"; '≪' -> "<<"; '⇔' -> "<->"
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

-- 左揃え・右揃えで上下は中央（textAlign(LEFT, CENTER)、(RIGHT, CENTER)）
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

-- パネル（p5.js 版の枠つきの長方形）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Pictures [Color (col panelc) (rectTL x y w h), Color (col linec) (frameTL 1 x y w h)]

-- 左上の見出しと操作の説明（説明は幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (say t 30 38 22 (col ink) : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])

-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w。1 以下は細い線）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> if w <= 1 then Line pts else thickPath w pts
  _ -> Blank

-- 画素の道具（画面の道具のつづき）：小さな画像を配列で計算して、拡大して描く（たくさんの四角を 1 つずつ描くより速い）
-- pixPic iw ih f：iw × ih の画像（f x y = その画素の色 0〜255）。データが変わったときだけ作り直して World にしまう
pixPic :: Int -> Int -> (Int -> Int -> RGB) -> Picture
pixPic iw ih f = let q v = fromIntegral (c8 v) in pixelImage iw ih 1 (\i j -> let (r, g, b) = f i j in (q r, q g, q b))

-- 作っておいた iw × ih の画像を、左上 (x, y)・大きさ w × h で置く
placePix :: Float -> Float -> Float -> Float -> Int -> Int -> Picture -> Picture
placePix x y w h iw ih img = Translate (x + w / 2) (y + h / 2) (Scale (w / i2f iw) (negate (h / i2f ih)) img)

-- 閉じた多角形の中（偶奇の規則）を iw × ih のマスで塗った印。1 マスは k ピクセル、(ox, oy) が左上
-- （gloss の Polygon はへこんだ形を正しく塗れないので、行ごとに辺との交点を求めて塗る）
polyMask :: Int -> Int -> Double -> Double -> Double -> [(Double, Double)] -> U.Vector Bool
polyMask iw ih k ox oy pts = runST $ do
  m <- UM.replicate (iw * ih) False
  let es = zip pts (drop 1 pts ++ take 1 pts)
  forM_ [0 .. ih - 1] $ \j -> do
    let y = oy + (i2d j + 0.5) * k
        xs = sortBy compare [ x1 + (y - y1) * (x2 - x1) / (y2 - y1) | ((x1, y1), (x2, y2)) <- es, (y1 > y) /= (y2 > y) ]
        spans (a : b : more) = (a, b) : spans more
        spans _ = []
    forM_ (spans xs) $ \(a, b) -> do
      let i0 = max 0 (ceiling ((a - ox) / k - 0.5))
          i1 = min (iw - 1) (floor ((b - ox) / k - 0.5))
      forM_ [i0 .. i1] $ \i -> UM.write m (j * iw + i) True
  U.unsafeFreeze m

-- ---- 自己テストの道具
near :: Double -> Double -> Double -> Bool
near a b tol = isFin a && abs (a - b) <= tol

-- 結果を端末に出す（テスト中は失敗した項目とまとめの 1 行だけ）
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
drawSelfTest env rs = drawSelfTestAt (envW env - 200) (envH env - 14) rs

drawSelfTestAt :: Float -> Float -> [(String, Bool)] -> Picture
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col leaf else col coral)
