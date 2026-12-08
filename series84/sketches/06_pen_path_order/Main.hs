-- ============================================
-- 84-06 ペンの移動を短く ─ ペンで紙に描く機械（プロッタ）は、線と線のあいだをペンを上げて空中で移動する。この移動は絵に残らないのに時間がかかる。
-- たくさんの短い線を描く順番を、① 作った順のまま ② 近いもの順（今の位置からいちばん近い線の端へ。線は逆向きに描いてもよい）
-- ③ 2-opt（順番の一部を逆にして短くなるなら入れかえる、をくり返す）で並べかえ、空中の移動の合計をくらべる（巡回セールスマン問題はシリーズ 8 の 15 へ）
-- 操作：1 そのまま / 2 近いもの順 / 3 2-opt で改善 / スペース 2-opt を最後まで一気に / P ペンの動きを再生 / ↑↓ 線の数 / N 新しい絵 / S 画面を保存
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl', isPrefixOf, sortBy)
import Data.Ord (comparing)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32, Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import Data.IORef (IORef, newIORef, atomicModifyIORef')
import System.IO.Unsafe (unsafePerformIO)
import qualified Data.ByteString as B
import qualified Data.ByteString.Internal as BI
import Foreign.Storable (pokeByteOff)
import Graphics.Gloss.Data.Bitmap (BitmapData)
import Art.Runtime (rememberBitmap)
import Data.List (permutations, sort)

counts6 :: [Int]
counts6 = [120, 240, 400]                     -- ★ 線の数の候補

rows6 :: Int
rows6 = 4                                     -- ★ 1 コマで調べる 2-opt の行の数（大きいほど速く終わる）

ax6, ay6, aw6, ah6 :: Float
ax6 = 30
ay6 = 110
aw6 = 740
ah6 = 640

home6 :: V2
home6 = (0, 0)

-- 2-opt の進みぐあい
data Opt = Opt { oOrd :: [(Int, Bool)], oRow :: !Int, oImproved, oDone :: !Bool, oHist :: [Double] }

data World = World
  { wCnt   :: !Int
  , wSeed  :: !Int
  , wSts   :: V.Vector Seg
  , wRaw   :: [(Int, Bool)]
  , wNN    :: [(Int, Bool)]
  , wOpt   :: Opt
  , wShow  :: !Int
  , wPlay  :: !Double                         -- 再生の位置（−1 = 再生していない）
  , wTest  :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "84-06 Pen path order" world0)
  { skBack  = col paperc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \_ _ w -> pure (step w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = remake6 (World 1 21 V.empty [] [] (Opt [] 0 False True []) 3 (-1) [])

-- 絵：いくつかの輪にそった放射状の短い線と、波にそった短い線。置く順番はばらばら
makeStrokes :: Int -> Int -> V.Vector Seg
makeStrokes sd n = V.fromList (map clampS (withSeed sd (do
  rings <- replicateR 4 (do { x <- rndRange 140 (realToFrac aw6 - 140); y <- rndRange 140 (realToFrac ah6 - 140); r <- rndRange 50 120; pure (x, y, r) })
  mapM (\k -> if k `mod` 3 == 2
    then do
      x <- rndRange 30 (realToFrac aw6 - 30)
      yo <- rndRange (-20) 20
      a <- rndRange (-0.4) 0.4
      let y = realToFrac ah6 * 0.5 + 180 * sin (x / 90 + i2d sd) + yo
      pure (x, y, x + 18 * cos a, y + 18 * sin a)
    else do
      ri <- rndInt 4
      u <- rnd
      f <- rndRange 0.9 1.1
      l <- rndRange 10 26
      let (cx, cy, r) = at' rings ri (0, 0, 0)
          t = u * 2 * pi
          rr = r * f
      pure (cx + rr * cos t, cy + rr * sin t, cx + (rr + l) * cos t, cy + (rr + l) * sin t)) [0 .. n - 1])))
  where
    cw = realToFrac aw6 - 4
    ch = realToFrac ah6 - 4
    clampS (a, b, c, d) = (clampv a 4 cw, clampv b 4 ch, clampv c 4 cw, clampv d 4 ch)

remake6 :: World -> World
remake6 w =
  let sts = makeStrokes (wSeed w) (at' counts6 (wCnt w) 120)
      nn = nnOrder sts home6
  in w { wSts = sts, wRaw = [ (i, False) | i <- [0 .. V.length sts - 1] ], wNN = nn
       , wOpt = Opt nn 0 False False [penUpLen sts nn home6], wPlay = -1 }

-- 2-opt を少しだけ進める（rows 行）。1 周で 1 回も短くならなければ終わり
stepOpt :: V.Vector Seg -> Int -> Opt -> Opt
stepOpt sts rows o0 = runST $ do
  let n = length (oOrd o0)
  oi <- U.thaw (U.fromList (map fst (oOrd o0)))
  orv <- U.thaw (U.fromList (map snd (oOrd o0)))
  let current = do { a <- U.freeze oi; b <- U.freeze orv; pure (zip (U.toList a) (U.toList b)) }
      loop k row imp done hist
        | k >= rows || done = pure (row, imp, done, hist)
        | otherwise = do
            r <- twoOptRow sts oi orv home6 row
            let imp' = imp || r
                row' = row + 1
            if row' >= n - 1
              then do
                ord <- current
                let hist' = hist ++ [penUpLen sts ord home6]
                loop (k + 1) 0 False (not imp') hist'
              else loop (k + 1) row' imp' done hist
  (row, imp, done, hist) <- loop 0 (oRow o0) (oImproved o0) (oDone o0) (oHist o0)
  ord <- current
  pure (Opt ord row imp done hist)

curOrd :: World -> [(Int, Bool)]
curOrd w = case wShow w of
  1 -> wRaw w
  2 -> wNN w
  _ -> oOrd (wOpt w)

step :: World -> World
step w =
  let w1 = w { wOpt = stepOpt (wSts w) rows6 (wOpt w) }
      n = i2d (length (curOrd w1))
      p = wPlay w1
  in if p >= 0 then w1 { wPlay = let p' = p + n / 240 in if p' > n + 30 then -1 else p' } else w1

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (Char c) Down _ _
    | c >= '1' && c <= '3' -> pure w { wShow = fromEnum c - fromEnum '0' }
    | c `elem` "pP" -> pure w { wPlay = 0 }
    | c `elem` "nN" -> pure (remake6 w { wSeed = (wSeed w * 13 + 7) `mod` 9001 })
    | c `elem` "sS" -> do { saveSvg "pen_path" env (draw env w); pure w }
  EventKey (SpecialKey KeySpace) Down _ _ ->
    let go o = if oDone o then o else go (stepOpt (wSts w) 200 o) in pure w { wOpt = go (wOpt w) }
  EventKey (SpecialKey KeyUp) Down _ _ -> pure (remake6 w { wCnt = min (length counts6 - 1) (wCnt w + 1) })
  EventKey (SpecialKey KeyDown) Down _ _ -> pure (remake6 w { wCnt = max 0 (wCnt w - 1) })
  _ -> pure w

draw :: Env -> World -> Picture
draw env w = view env
  [ paperBoard env
  , hudTitle env "Pen path order: reorder the strokes to cut the pen-up travel"
      "1: as made   2: nearest first   3: improve with 2-opt   Space: finish 2-opt now   P: replay the pen   Up/Down: number of strokes   N: new drawing   S: save"
  , Color (col linec) (frameTL 1 ax6 ay6 aw6 ah6)
  , Translate ax6 ay6 (Pictures
      [ Pictures (snd (foldl' (\((x, y), acc) (i, rev) ->
            let (a, b, c, d) = endsOf (sts V.! i) rev
                p = (f2 a, f2 b)
                q = (f2 c, f2 d)
            in ((c, d), Color (col ink) (lineW 2.2 p q) : Color (colA 150 mag) (Line [(f2 x, f2 y), p]) : acc)) (home6, []) (take upto ord)))
      , if wPlay w >= 0
          then Pictures (Color (col teal) (circleAt (f2 px) (f2 py) 12)
                          : [ Color (col linec) (lineW 1.5 (f2 a, f2 b) (f2 c, f2 d)) | (i, _) <- drop upto ord, let (a, b, c, d) = sts V.! i ])
          else Blank
      , Color (col teal) (rectTL (-6) (-6) 12 12) ])
  , note "thin magenta lines = pen lifted, moving in the air   square = start" ax6 (ay6 + ah6 + 26) dimc 14
  -- 右：3 つの方法の空中の移動
  , panelBox rx ay6 430 260
  , note ("Total pen-up travel (" ++ show (V.length sts) ++ " strokes)") (rx + 16) (ay6 + 30) ink 16
  , Pictures [ Pictures [ note nm (rx + 16) y (if wShow w == k + 1 then ink else dimc) 14
                        , Color (col c) (rectTL (rx + 16) (y + 8) bw 18)
                        , if bw > 250 then sayR lab (rx + 10 + bw) (y + 22) 14 (col paperc) else say lab (rx + 22 + bw) (y + 22) 14 (col ink) ]
             | (k, (nm, v, c)) <- zip [0 :: Int ..] [("1  as made", l1, rust), ("2  nearest first", l2, ochre), ("3  2-opt" ++ (if oDone opt then " (done)" else " (improving...)"), l3, teal)]
             , let y = ay6 + 62 + i2f k * 62, let bw = f2 (380 * v / mx)
             , let lab = show (jsRound v) ++ " px (" ++ show (jsRound (100 * v / mx)) ++ "%)" ]
  , note ("Length of the drawn strokes " ++ show (jsRound inkL) ++ " px (same in any order)") (rx + 16) (ay6 + 248) dimc 14
  , plotAxes g "2-opt passes" "pen-up travel (3)" [0, gx1 g] [0, i2d (jsRound h0)]
  , drawCurveX g (oHist opt) (col teal) 2.5 i2d
  , Color (col teal) (Pictures [ circleAt (gX g (i2d i)) (gY g v) 6 | (i, v) <- zip [0 :: Int ..] (oHist opt) ])
  , note "2-opt swaps only when shorter: the curve only goes down" rx (ay6 + 560) dimc 14
  , note ("After nearest-first, 2-opt saves another " ++ show (jsRound (100 - 100 * l3 / max l2 1)) ++ "%") rx (ay6 + 584) ink 14
  , note ("showing: " ++ at' ["", "1 as made", "2 nearest first", "3 2-opt"] (wShow w) "" ++ "   seed " ++ show (wSeed w)) rx (ay6 + 612) dimc 14
  , drawSelfTest env (wTest w) ]
  where
    sts = wSts w
    opt = wOpt w
    ord = curOrd w
    upto = if wPlay w >= 0 then min (length ord) (floor (wPlay w)) else length ord
    (px, py) = foldl' (\_ (i, rev) -> let (_, _, c, d) = endsOf (sts V.! i) rev in (c, d)) home6 (take upto ord)
    rx = 810
    l1 = penUpLen sts (wRaw w) home6
    l2 = penUpLen sts (wNN w) home6
    l3 = penUpLen sts (oOrd opt) home6
    mx = max l1 1
    inkL = sumOf [ hypot (c - a) (d - b) | (a, b, c, d) <- V.toList sts ]
    h0 = headOr 1 (oHist opt)
    g = G (rx + 50) (ay6 + 320) 360 190 0 (max 4 (i2d (length (oHist opt) - 1))) 0 (h0 * 1.05)

-- ---------- やってみよう ----------
-- 1. 1 → 2 → 3 で、赤紫の線（空中の移動）がどれくらい減るか見よう
-- 2. P で再生して、① と ③ のペンの動きをくらべよう。① はあちこち飛びまわる
-- 3. 線の数を増やすと、② に対する ③ の改善は大きくなる？
-- 4. プロッタで 1 秒に 100 px 動くとしたら、① と ③ で何秒ちがう？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let st = makeStrokes 99 200
      n = V.length st
      raw = [ (i, False) | i <- [0 .. n - 1] ]
      nn = nnOrder st home6
      perm o = length o == n && sort (map fst o) == [0 .. n - 1]
      lr = penUpLen st raw home6
      ln = penUpLen st nn home6
      -- 2-opt を最後まで（入れかえのたびに最初から数え直す）
      (o, prev, mono) = runST $ do
        oi <- U.thaw (U.fromList (map fst nn))
        orv <- U.thaw (U.fromList (map snd nn))
        let cur = do { a <- U.freeze oi; b <- U.freeze orv; pure (zip (U.toList a) (U.toList b)) }
            pass i (again, pv, mn, rows)
              | i >= n - 1 = pure (again, pv, mn, rows)
              | otherwise = do
                  r <- twoOptRow st oi orv home6 i
                  if r then do { c <- cur; let l = penUpLen st c home6 in pass (i + 1) (True, l, mn && not (l > pv + 1e-9), rows + 1) }
                  else pass (i + 1) (again, pv, mn, rows + 1)
            outer pv mn rows = do
              (ag, pv', mn', rows') <- pass 0 (False, pv, mn, rows)
              if ag && rows' < 20000 then outer pv' mn' rows' else pure (pv', mn')
        (pv, mn) <- outer ln True (0 :: Int)
        c <- cur
        pure (c, pv, mn)
      key6 (a, b, c, d) = let [p, q, r, s] = map (\v -> jsRound (v * 1e6)) [a, b, c, d]
                          in if p < r || (p == r && q <= s) then [p, q, r, s] else [r, s, p, q]
      sameSet = sort [ key6 (endsOf (st V.! i) rev) | (i, rev) <- o ] == sort (map key6 (V.toList st))
      tiny = makeStrokes 7 6
      best = minimum [ penUpLen tiny (zip pm [ odd (m `div` (2 ^ j)) | j <- [0 .. 5 :: Int] ]) home6 | pm <- permutations [0 .. 5], m <- [0 .. 63 :: Int] ]
      t2 = fst (twoOptRows tiny (nnOrder tiny home6) home6 (concat (replicate 10 [0 .. 4])))
      row = V.fromList [ (i2d i * 10, 0, i2d i * 10 + 5, 0) | i <- [0 .. 9 :: Int] ]
  in [ ("近いもの順は、どの線もちょうど 1 回ずつ描く（200 本）", perm nn)
     , ("近いもの順の空中の移動 ≤ 作った順（テストの絵では半分以下：" ++ show (jsRound ln) ++ " / " ++ show (jsRound lr) ++ "）", ln <= lr && ln < 0.5 * lr)
     , ("2-opt は空中の移動を増やさない（入れかえのたびに最初から数え直して確かめる）、そして近いもの順より短くなる", mono && prev < ln - 1)
     , ("2-opt のあとも、どの線もちょうど 1 回ずつ", perm o)
     , ("逆向きに描いても、描く線の集まりは同じ", sameSet)
     , ("6 本なら総当たり（6! × 2⁶ 通り）でいちばん短い順がわかる：近いもの順も 2-opt もそれ以上"
       , penUpLen tiny (nnOrder tiny home6) home6 >= best - 1e-9 && penUpLen tiny t2 home6 >= best - 1e-9 && best > 0)
     , ("一直線に並んだ 10 本（長さ 5、間 5）を順に描くと、空中の移動 = 9 × 5 = 45"
       , near (penUpLen row [ (i, False) | i <- [0 .. 9] ] (0, 0)) 45 1e-12 && near (penUpLen row (nnOrder row (0, 0)) (0, 0)) 45 1e-12) ]

-- ==================================================
-- ここから下は「画材の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（画材店：生成りの紙に墨の文字。差し色は OKLCH で同じ明るさ L = 0.52 にそろえた青緑と赤紫）
type RGB = (Float, Float, Float)              -- 画面の色（0〜255）

paperc, ink, teal, mag, ochre, rust, leaf, dimc, panelc, linec :: RGB
paperc = (249, 245, 236)                      -- 背景（生成りの紙）
ink = (27, 26, 31)                            -- 文字（墨）
teal = (17, 120, 120)                         -- 差し色（どちらも OKLab の L = 0.52）
mag = (171, 50, 118)
ochre = (227, 173, 75)
rust = (185, 72, 52)
leaf = (65, 134, 70)
dimc = (104, 97, 87)
panelc = (255, 252, 246)
linec = (214, 206, 190)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- sRGB（0〜1）の色をそのまま画面の色に
colD :: C3 -> Color
colD c = let (r, g, b) = to255 c in makeColorI r g b 255

-- 0〜255 の小数を画素の 1 バイトに
w8 :: Double -> Word8
w8 v = if isNaN v then 0 else fromIntegral (max 0 (min 255 (round v :: Int)))

type Seg = (Double, Double, Double, Double)   -- 線分 (x0, y0, x1, y1)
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

hypot :: Double -> Double -> Double          -- Math.hypot(a, b) と同じ計算（2 つのとき）
hypot a b
  | isInfinite a || isInfinite b = 1 / 0
  | isNaN a || isNaN b = 0 / 0
  | m == 0 = 0
  | otherwise = let p = x / m
                    q = y / m
                    s1 = p * p
                    c1 = s1 - p * p
                    su = q * q - c1
                    s2 = s1 + su
                in sqrt s2 * m
  where x = abs a
        y = abs b
        m = max x y

foldlM' :: Monad m => (b -> a -> m b) -> b -> [a] -> m b
foldlM' f = go
  where go !acc [] = pure acc
        go !acc (x : xs) = f acc x >>= \a -> go a xs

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

-- ---- 色の計算。sRGB の値は 0〜1。sRGB の「ガンマ」をはずす → 線形の光の量 → OKLab（人の目の感じ方にそろえた色空間）→ OKLCH（明るさ・鮮やかさ・色相）
type C3 = (Double, Double, Double)            -- 色（sRGB・線形・OKLab・OKLCH のどれか）

srgbToLin :: Double -> Double                 -- sRGB の決まった式
srgbToLin c = if c <= 0.04045 then c / 12.92 else ((c + 0.055) / 1.055) ** 2.4

linToSrgb :: Double -> Double
linToSrgb c = if c <= 0.0031308 then 12.92 * c else 1.055 * c ** (1 / 2.4) - 0.055

-- オットソンの式（OKLab、2020）。上の 2 つは公開された行列そのまま。下の 2 つ（逆向き）は上の行列の逆行列を倍精度で計算した値
data M3 = M3 !Double !Double !Double !Double !Double !Double !Double !Double !Double

okM1, okM2, okM2I, okM1I :: M3
okM1 = M3 0.4122214708 0.5363325363 0.0514459929 0.2119034982 0.6806995451 0.1073969566 0.0883024619 0.2817188376 0.6299787005
okM2 = M3 0.2104542553 0.7936177850 (-0.0040720468) 1.9779984951 (-2.4285922050) 0.4505937099 0.0259040371 0.7827717662 (-0.8086757660)
okM2I = M3 0.9999999984505196 0.39633779217376774 0.2158037580607588 1.0000000088817607 (-0.10556134232365633) (-0.0638541747717059) 1.0000000546724108 (-0.08948418209496574) (-1.2914855378640917)
okM1I = M3 4.076741661347994 (-3.3077115904081933) 0.23096992872942793 (-1.2684380040921763) 2.6097574006633715 (-0.3413193963102196) (-0.004196086541837079) (-0.7034186144594495) 1.7076147009309446

mul3 :: M3 -> C3 -> C3
mul3 (M3 a b c d e f g h i) (x, y, z) = (a * x + b * y + c * z, d * x + e * y + f * z, g * x + h * y + i * z)

-- 3 乗根（マイナスもそのまま。C の数学ライブラリの cbrt）
foreign import ccall unsafe "math.h cbrt" cbrt :: Double -> Double

linToOklab :: C3 -> C3
linToOklab c = let (p, q, r) = mul3 okM1 c in mul3 okM2 (cbrt p, cbrt q, cbrt r)

oklabToLin :: C3 -> C3
oklabToLin c = let (p, q, r) = mul3 okM2I c in mul3 okM1I (p * p * p, q * q * q, r * r * r)

rgbToOklab :: C3 -> C3
rgbToOklab (r, g, b) = linToOklab (srgbToLin r, srgbToLin g, srgbToLin b)

oklabToRgb :: C3 -> C3                        -- はみ出しはそのまま（0 未満・1 超もありうる）
oklabToRgb c = let (r, g, b) = oklabToLin c in (linToSrgb r, linToSrgb g, linToSrgb b)

labToLch :: C3 -> C3
labToLch (l, a, b) = let h = atan2 b a * 180 / pi in (l, hypot a b, if h < 0 then h + 360 else h)

lchToLab :: C3 -> C3
lchToLab (l, c, h) = let r = h * pi / 180 in (l, c * cos r, c * sin r)

inGamutE :: Double -> C3 -> Bool
inGamutE e (r, g, b) = all (\v -> v >= negate e && v <= 1 + e) [r, g, b]

inGamut :: C3 -> Bool
inGamut = inGamutE 1e-9

-- 表示できない色は、明るさ L と色相 h を保ったまま鮮やかさ C だけを減らす（二分法）
clipChroma :: C3 -> C3
clipChroma (l0, c0, h) =
  let l = clampv l0 0 1
      ok m = inGamut (oklabToRgb (lchToLab (l, m, h)))
      bisect :: Int -> Double -> Double -> Double
      bisect k lo hi = if k >= 40 then lo else let m = (lo + hi) / 2 in if ok m then bisect (k + 1) m hi else bisect (k + 1) lo m
  in if ok c0 then (l, c0, h) else (l, bisect 0 0 c0, h)

mapC3 :: (Double -> Double) -> C3 -> C3
mapC3 f (a, b, c) = (f a, f b, f c)

lchToRgb :: C3 -> C3
lchToRgb lch = mapC3 (\v -> clampv v 0 1) (oklabToRgb (lchToLab (clipChroma lch)))

to255 :: C3 -> (Int, Int, Int)
to255 (r, g, b) = let f v = jsRound (clampv v 0 1 * 255) in (f r, f g, f b)

hexOf :: C3 -> String
hexOf c = let (r, g, b) = to255 c in '#' : concatMap hex2 [r, g, b]
  where hex2 v = [hexDig (v `div` 16), hexDig (v `mod` 16)]
        hexDig d = "0123456789abcdef" !! max 0 (min 15 d)

relLum :: C3 -> Double                        -- 相対輝度（線形の光の量の重みつき和）
relLum (r, g, b) = 0.2126 * srgbToLin r + 0.7152 * srgbToLin g + 0.0722 * srgbToLin b

contrastRatio :: C3 -> C3 -> Double           -- 1〜21
contrastRatio c1 c2 = let a = relLum c1
                          b = relLum c2
                      in (max a b + 0.05) / (min a b + 0.05)

-- コサイン・パレット：色 = A + B·cos(2π(C·t + D))（各成分ごと、0〜1 に切る）
cosPal :: Double -> C3 -> C3 -> C3 -> C3 -> C3
cosPal t (a0, a1, a2) (b0, b1, b2) (c0, c1, c2) (d0, d1, d2) =
  let f a b c d = clampv (a + b * cos (2 * pi * (c * t + d))) 0 1
  in (f a0 b0 c0 d0, f a1 b1 c1 d1, f a2 b2 c2 d2)

-- ---- ペンの順番：短い線 (x0, y0, x1, y1) を描く順番 [(番号, 逆向きか)]。ペンを上げて空中を動く距離を短くしたい
endsOf :: Seg -> Bool -> Seg
endsOf s@(a, b, c, d) rev = if rev then (c, d, a, b) else s

-- 最初は home から。線と線のあいだの空中の移動の合計（いつも最初から数え直す）
penUpLen :: V.Vector Seg -> [(Int, Bool)] -> V2 -> Double
penUpLen sts ord (hx, hy) = fst (foldl' go (0, (hx, hy)) ord)
  where go (!d, (x, y)) (i, rev) = let (a, b, c, e) = endsOf (sts V.! i) rev in (d + hypot (a - x) (b - y), (c, e))

-- 近いもの順：今のペンの位置から、まだ描いていない線のいちばん近い端へ（その端から描く）
nnOrder :: V.Vector Seg -> V2 -> [(Int, Bool)]
nnOrder sts (hx, hy) = runST $ do
  let n = V.length sts
  used <- UM.replicate n False
  let loop k x y acc
        | k >= n = pure (reverse acc)
        | otherwise = do
            (best, br, _) <- foldlM' (\(bi, brv, bd) i -> do
                u <- UM.read used i
                if u then pure (bi, brv, bd) else do
                  let (s0, s1, s2, s3) = sts V.! i
                      d0 = (s0 - x) ^ (2 :: Int) + (s1 - y) ^ (2 :: Int)
                      d1 = (s2 - x) ^ (2 :: Int) + (s3 - y) ^ (2 :: Int)
                      (bi1, br1, bd1) = if d0 < bd then (i, False, d0) else (bi, brv, bd)
                  pure (if d1 < bd1 then (i, True, d1) else (bi1, br1, bd1))) (-1, False, 1 / 0) [0 .. n - 1]
            if best < 0 then pure (reverse acc) else do
              UM.write used best True
              let (_, _, ex, ey) = endsOf (sts V.! best) br
              loop (k + 1) ex ey ((best, br) : acc)
  loop 0 hx hy []

-- 2-opt の 1 行：区間 [i..j] を逆順にする（中の線も向きが逆になる）と短くなるなら、そうする。
-- 順番は書きかえられる配列（p5.js 版と同じく、j を進めながらその場で入れかえる）。短くなったら True
twoOptRow :: V.Vector Seg -> UM.MVector s Int -> UM.MVector s Bool -> V2 -> Int -> ST s Bool
twoOptRow sts oi orv (hx, hy) i = do
  let n = UM.length oi
      endAt k = if k < 0 then pure (0, 0, hx, hy) else do
        a <- UM.read oi k
        r <- UM.read orv k
        pure (endsOf (sts V.! a) r)
      go j improved
        | j >= n = pure improved
        | otherwise = do
            (_, _, p2, p3) <- endAt (i - 1)
            (a0, a1, _, _) <- endAt i
            (_, _, b2, b3) <- endAt j
            mc <- if j + 1 < n then Just <$> endAt (j + 1) else pure Nothing
            let old = hypot (a0 - p2) (a1 - p3) + maybe 0 (\(c0, c1, _, _) -> hypot (c0 - b2) (c1 - b3)) mc
                nw = hypot (b2 - p2) (b3 - p3) + maybe 0 (\(c0, c1, _, _) -> hypot (c0 - a0) (c1 - a1)) mc
            if nw < old - 1e-9 then do
              revRange i j
              go (j + 1) True
            else go (j + 1) improved
      revRange a b = do                      -- [a..b] を逆順に、向きも逆に
        forM_ [0 .. (b - a) `div` 2] $ \k -> do
          let p = a + k
              q = b - k
          when (p < q) $ do { UM.swap oi p q; UM.swap orv p q }
        forM_ [a .. b] $ \k -> UM.modify orv not k
  go (i + 1) False

-- 順番のリストに、2-opt の行を rows 回（i0, i0 + 1, …）あてる。(新しい順番, 短くなったか)
twoOptRows :: V.Vector Seg -> [(Int, Bool)] -> V2 -> [Int] -> ([(Int, Bool)], Bool)
twoOptRows sts ord home is = runST $ do
  oi <- U.thaw (U.fromList (map fst ord))
  orv <- U.thaw (U.fromList (map snd ord))
  imp <- foldlM' (\acc i -> do { r <- twoOptRow sts oi orv home i; pure (acc || r) }) False is
  a <- U.freeze oi
  b <- U.freeze orv
  pure (zip (U.toList a) (U.toList b), imp)

-- ---- グラフの道具：G { 左上 x y, 幅 w, 高さ h, x の範囲 x0〜x1, y の範囲 y0〜y1 }
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX :: G -> Double -> Float
gX g v = gx g + f2 (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g

gY :: G -> Double -> Float
gY g v = gy g + gh g - f2 (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

-- 枠と目盛り（目盛りの数は有効数字 4 桁）、x 軸と y 軸の名前
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures
  [ Color (col panelc) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Color (col linec) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , Pictures [ sayT (precN 4 v) (gX g v) (gy g + gh g + 4) 14 (col dimc) True | v <- xt ]
  , Pictures [ sayRM (precN 4 v) (gx g - 5) (gY g v) 14 (col dimc) | v <- yt ]
  , sayR xl (gx g + gw g) (gy g + gh g + 34) 14 (col ink)
  , say yl (gx g) (gy g - 8) 14 (col ink) ]

-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w。1 以下は細い線）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> if w <= 1 then Line pts else thickPath w pts
  _ -> Blank

-- arr !! i を x = xOf i に。長いときは間引いて 600 点まで
drawCurveX :: G -> [Double] -> Color -> Float -> (Int -> Double) -> Picture
drawCurveX g arr c sw xOf =
  let n = length arr
      stride = max 1 ((n + 599) `div` 600)
      pts = [ (gX g (xOf i), gY g v) | (i, v) <- zip [0 ..] arr, i `mod` stride == 0, isFin v ]
  in Color c (polyline sw pts)

-- arr !! i を x = i に
drawCurve :: G -> [Double] -> RGB -> Float -> Picture
drawCurve g arr c sw = drawCurveX g arr (col c) sw i2d

-- arr !! i を x = xs !! i に
drawCurveXs :: G -> [Double] -> [Double] -> RGB -> Float -> Picture
drawCurveXs g arr xs c sw = let xv = U.fromList xs in drawCurveX g arr (col c) sw (\i -> outAt xv i)

-- 凡例：items = [(色, 名前, 点線か)]
legend :: Float -> Float -> [(RGB, String, Bool)] -> Picture
legend x y items = Pictures
  [ Pictures [ Color (col c) (if dsh then dashLine 3 x yy (x + 18) yy 4 3 else lineW 3 (x, yy) (x + 18, yy)), sayLM s (x + 26) yy 14 (col ink) ]
  | (k, (c, s, dsh)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]

log10Safe :: Double -> Double
log10Safe v = logBase 10 (maxN 1e-12 v)

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures . map keepPic

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- 背景（生成りの紙）
paperBoard :: Env -> Picture
paperBoard env = Color (col paperc) (rectTL 0 0 (envW env) (envH env))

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


-- 画素の画像（幅 w × 高さ h、f x y = (赤, 緑, 青) 0〜255）を、左上 (x, y)・幅 dw・高さ dh に置く（p5.js の image）
imageTL :: Float -> Float -> Float -> Float -> Int -> Int -> (Int -> Int -> (Word8, Word8, Word8)) -> Picture
imageTL x y dw dh w h f = Translate (x + dw / 2) (y + dh / 2) (Scale (dw / i2f w) (negate dh / i2f h) (keptBitmap w h f))

-- 作っておいて何コマも使う画像のために、画素のバイト列を覚えておく表（SVG 保存で中身を取り出せるように）
keepTable :: IORef [(BitmapData, B.ByteString)]
keepTable = unsafePerformIO (newIORef [])
{-# NOINLINE keepTable #-}

keptBitmap :: Int -> Int -> (Int -> Int -> (Word8, Word8, Word8)) -> Picture
keptBitmap w h f =
  let bs = BI.unsafeCreate (w * h * 4) $ \ptr ->
        let goY y = when (y < h) (goX y 0 >> goY (y + 1))
            goX y x = when (x < w) $ do
              let (a, b, c) = f x y
                  o = (y * w + x) * 4
              pokeByteOff ptr o a >> pokeByteOff ptr (o + 1) b >> pokeByteOff ptr (o + 2) c >> pokeByteOff ptr (o + 3) (255 :: Word8)
              goX y (x + 1)
        in goY 0
      bd = bitmapDataOfByteString w h (BitmapFormat TopToBottom PxRGBA) bs False
      k = keepBitmap bd bs
  in bs `seq` k `seq` Bitmap k                -- この絵を使うときには、中身がもう覚えられているように

keepBitmap :: BitmapData -> B.ByteString -> BitmapData
keepBitmap bd bs = unsafePerformIO (atomicModifyIORef' keepTable (\m -> (take 400 ((bd, bs) : m), rememberBitmap bd bs)))
{-# NOINLINE keepBitmap #-}

-- 覚えておいた画像を、このコマでも使うと知らせる（SVG 保存のときに中身が見つかるように）
touchBitmap :: BitmapData -> BitmapData
touchBitmap bd = unsafePerformIO (atomicModifyIORef' keepTable (\m -> case lookup bd m of
  Just bs -> ((bd, bs) : take 399 (filter ((/= bd) . fst) m), rememberBitmap bd bs)
  Nothing -> (m, bd)))
{-# NOINLINE touchBitmap #-}

keepPic :: Picture -> Picture
keepPic p = case p of
  Bitmap bd -> let t = touchBitmap bd in t `seq` Bitmap t
  Translate a b q -> Translate a b (keepPic q)
  Scale a b q -> Scale a b (keepPic q)
  Rotate a q -> Rotate a (keepPic q)
  Color c q -> Color c (keepPic q)
  Pictures qs -> Pictures (map keepPic qs)
  _ -> p

-- 画素の列（1 画素 = 赤緑青の 3 バイト、左上から順）の画像
imageVec :: Float -> Float -> Float -> Float -> Int -> Int -> U.Vector Word8 -> Picture
imageVec x y dw dh w h v = imageTL x y dw dh w h (\i j -> let q = 3 * (j * w + i) in (U.unsafeIndex v q, U.unsafeIndex v (q + 1), U.unsafeIndex v (q + 2)))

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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col teal else col rust)
