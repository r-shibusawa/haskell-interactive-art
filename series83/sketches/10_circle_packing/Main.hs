-- ============================================
-- 83-10 円を詰める ─ 場所をランダムに選び、ほかの円の外なら、半径 0.5 の円を置く。円は少しずつ大きくなり、
-- ほかの円かふちに触れたところで止まる（触れる半径を計算して、ぴったりで止める）。くり返すと、大きな円のすき間を小さな円が埋めていく。
-- 近くの円は空間ハッシュで探す。置けない回数が続くか、円の数が上限に届いたら終わり
-- 操作：↑↓ いちばん大きな半径 / ← → 1 コマに置く数 / N 新しい種 / R 最初から / S 画像を保存（SVG）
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
import Data.STRef (newSTRef, readSTRef, writeSTRef, modifySTRef')
rmaxs :: [Double]
rmaxs = [16, 45, 120]                         -- ★ 円のいちばん大きな半径の候補

adds :: [Int]
adds = [1, 4, 12]                             -- ★ 1 コマに置こうとする数の候補

dr10 :: Double
dr10 = 0.6                                    -- ★ 1 コマに大きくなる量

cap10, giveUp :: Int
cap10 = 3000                                  -- ★ 円の上限
giveUp = 600                                  -- ★ 続けて置けなかったら終わる回数

-- ふち（長方形 x0〜x1, y0〜y1）
data Box = Box { bX0, bY0, bX1, bY1 :: !Double }

-- 詰めている途中の状態。円 i の中心 (cx, cy)・半径 rr・大きくなっているか grow・もう描いたか drawn（配列は上限の長さ、使うのは はじめの pkN 個）
data Pack = Pack
  { pkB      :: !Box
  , pkRng    :: !Rng
  , pkRmax   :: !Double
  , pkN      :: !Int
  , pkCx, pkCy, pkRr :: !(U.Vector Double)
  , pkGrow, pkDrawn  :: !(U.Vector Bool)
  , pkH      :: !SHash
  , pkFails  :: !Int
  , pkDone   :: !Bool }

data World = World
  { wRmI, wAddI, wSeed :: !Int
  , wPk   :: !Pack
  , wBox  :: !Box
  , wTest :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "83-10 Circle packing" (restart 1280 800 world0))
  { skBack  = col bgc
  , skStart = \env -> do
      let rs = selfTest
      printSelfTest rs
      pure (restart (envW env) (envH env) world0 { wTest = rs })
  , skStep  = \_ _ w -> pure w { wPk = packStep (adds !! wAddI w) (packStep (adds !! wAddI w) (wPk w)) }
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World 1 1 1 (makePack (Box 0 0 1 1) 1 1) (Box 0 0 1 1) []

makePack :: Box -> Int -> Double -> Pack
makePack b sd rmax = Pack b (rngOf sd) rmax 0 z z z zb zb (makeHash 32) 0 False
  where z = U.replicate cap10 0
        zb = U.replicate cap10 False

-- 置いて、大きくして、触れたら止める（1 回ぶん）
packStep :: Int -> Pack -> Pack
packStep nAdd st0
  | pkDone st0 = st0
  | otherwise = runST $ do
      cx <- U.thaw (pkCx st0)
      cy <- U.thaw (pkCy st0)
      rr <- U.thaw (pkRr st0)
      gr <- U.thaw (pkGrow st0)
      dr <- U.thaw (pkDrawn st0)
      ref <- newSTRef st0
      let b = pkB st0
          rmax = pkRmax st0
          -- 円 i がほかの円とふちに触れずにいられる、いちばん大きな半径
          limitOf i = do
            st <- readSTRef ref
            x <- UM.read cx i
            y <- UM.read cy i
            ri <- UM.read rr i
            let lim0 = minimum [x - bX0 b, bX1 b - x, y - bY0 b, bY1 b - y, rmax]
                ids = hashFold (pkH st) x y (ri + dr10 + rmax + 1) (flip (:)) []
            foldM (\lim j -> if j == i then pure lim else do
                      xj <- UM.read cx j
                      yj <- UM.read cy j
                      rj <- UM.read rr j
                      pure (min lim (hypot (xj - x) (yj - y) - rj))) lim0 (reverse ids)
          -- ランダムな場所が、どの円の外でもあれば、半径 0.5 で置く
          tryPlace = do
            st <- readSTRef ref
            let (u, g1) = rndOf (pkRng st)
                (v, g2) = rndOf g1
                x = (bX0 b + 1) + ((bX1 b - 1) - (bX0 b + 1)) * u
                y = (bY0 b + 1) + ((bY1 b - 1) - (bY0 b + 1)) * v
                ids = reverse (hashFold (pkH st) x y (rmax + 2) (flip (:)) [])
            ok <- foldM (\o j -> if not o then pure o else do
                           xj <- UM.read cx j
                           yj <- UM.read cy j
                           rj <- UM.read rr j
                           pure (not (hypot (xj - x) (yj - y) < rj + 1))) True ids
            if not ok then writeSTRef ref st { pkRng = g2, pkFails = pkFails st + 1 } else do
              let i = pkN st
              UM.write cx i x
              UM.write cy i y
              UM.write rr i 0.5
              UM.write gr i True
              writeSTRef ref st { pkRng = g2, pkN = i + 1, pkH = hashAdd x y i (pkH st), pkFails = 0 }
              l1 <- limitOf i
              when (l1 < 0.5) $ do
                l2 <- limitOf i
                UM.write rr i (max 0 l2)
                UM.write gr i False
      forM_ [1 .. nAdd] $ \_ -> do { st <- readSTRef ref; when (pkN st < cap10) tryPlace }
      n <- pkN <$> readSTRef ref
      forM_ [0 .. n - 1] $ \i -> do
        g <- UM.read gr i
        when g $ do
          lim <- limitOf i
          r <- UM.read rr i
          if r + dr10 >= lim then do { UM.write rr i (max r lim); UM.write gr i False; UM.write dr i True }   -- 触れた → ちょうど触れる半径で止まる
          else UM.write rr i (r + dr10)
      st <- readSTRef ref
      anyG <- foldM (\a i -> if a then pure a else UM.read gr i) False [0 .. n - 1]
      cx' <- U.unsafeFreeze cx
      cy' <- U.unsafeFreeze cy
      rr' <- U.unsafeFreeze rr
      gr' <- U.unsafeFreeze gr
      dr' <- U.unsafeFreeze dr
      pure st { pkCx = cx', pkCy = cy', pkRr = rr', pkGrow = gr', pkDrawn = dr'
              , pkDone = (pkFails st > giveUp || n >= cap10) && not anyG }            -- ★ 終わり

restart :: Float -> Float -> World -> World
restart width height w =
  let b = Box 40 100 (realToFrac width - 420) (realToFrac height - 40)
  in w { wBox = b, wPk = makePack b (wSeed w) (rmaxs !! wRmI w) }

circCol :: Double -> Double -> RGB
circCol rmax r = let t = sqrt (r / rmax) in if t < 0.5 then mixCol ochre coral (t * 2) else mixCol coral leaf (t * 2 - 1)

draw :: Env -> World -> Picture
draw env w =
  let pk = wPk w
      b = wBox w
      rmax = rmaxs !! wRmI w
      n = pkN pk
      idx = [0 .. n - 1]
      rr i = pkRr pk U.! i
      grow i = pkGrow pk U.! i
      area = (bX1 b - bX0 b) * (bY1 b - bY0 b)
      cov = foldl' (\s i -> s + pi * rr i * rr i) 0 idx
      nGrow = length (filter grow idx)
      rx = envW env - 390
      info = [ ("circles " ++ show n ++ " / " ++ show cap10 ++ "   growing " ++ show nGrow, ink, 15)
             , ("gaps " ++ fmtN (100 * (1 - cov / area)) 1 ++ " %  (circles cover " ++ fmtN (100 * cov / area) 1 ++ " %)", leaf, 15)
             , ("max radius " ++ jsNum rmax ++ "   per frame " ++ show (adds !! wAddI w) ++ "   seed " ++ show (wSeed w), coral, 14)
             , (if pkDone pk then "Done: hardly any room left" else "failed tries in a row " ++ show (pkFails pk) ++ " / " ++ show giveUp, if pkDone pk then coral else dimc, 14)
             , ("dark rings = circles still growing", dimc, 14) ]
      -- 半径の分布（ヒストグラム）
      gx' = rx + 40
      gy' = 340
      gw' = 300
      gh' = envH env - 460
      nb = 15 :: Int
      bw = rmax / i2d nb
      hist = U.accum (+) (U.replicate nb (0 :: Int)) [ (min (nb - 1) (floorI (rr i / bw)), 1) | i <- idx, not (grow i) ]
      mx = max 1 (U.maximum hist)
  in view env
       [ paperBoard env
       , hudTitle env "Circle packing: grow each randomly placed circle until it touches another" "Up/Down max radius   Left/Right circles placed per frame   N new seed   R restart   S save image"
       , Color (col panelc) (rectTL (f2 (bX0 b)) (f2 (bY0 b)) (f2 (bX1 b - bX0 b)) (f2 (bY1 b - bY0 b)))
       , Pictures [ Color (col (circCol rmax (rr i))) (circleAt (f2 (pkCx pk U.! i)) (f2 (pkCy pk U.! i)) (f2 (2 * rr i))) | i <- idx, pkDrawn pk U.! i ]
       , Color (col ink) (Pictures [ ringAt (f2 (pkCx pk U.! i)) (f2 (pkCy pk U.! i)) (f2 (2 * rr i)) 1.5 | i <- idx, grow i ])
       , panelBox rx 100 360 190
       , Pictures [ note s (rx + 16) (132 + i2f i * 32) c z | (i, (s, c, z)) <- zip [0 :: Int ..] info ]
       , if gh' > 20 then Pictures
           [ Color (col panelc) (rectTL gx' gy' gw' gh'), Color (col linec) (frameTL 1 gx' gy' gw' gh')
           , Pictures [ Color (col (circCol rmax ((i2d k + 0.5) * bw))) (rectTL (gx' + i2f k * gw' / i2f nb + 1) (gy' + gh' - hh) (gw' / i2f nb - 2) hh)
                      | k <- [0 .. nb - 1], let hh = gh' * i2f (hist U.! k) / i2f mx, hh > 0 ]
           , note "radius histogram: small ones win" (rx + 16) (gy' - 10) ink 14
           , note "0" gx' (gy' + gh' + 18) dimc 14
           , note ("radius " ++ jsNum rmax) (gx' + gw' - 90) (gy' + gh' + 18) dimc 14
           , note ("tallest bar " ++ show mx) gx' (gy' + gh' + 38) dimc 14 ] else Blank
       , drawSelfTest env (wTest w) ]

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (SpecialKey KeyUp) Down _ _ -> re w { wRmI = min (length rmaxs - 1) (wRmI w + 1) }
  EventKey (SpecialKey KeyDown) Down _ _ -> re w { wRmI = max 0 (wRmI w - 1) }
  EventKey (SpecialKey KeyRight) Down _ _ -> pure w { wAddI = min (length adds - 1) (wAddI w + 1) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure w { wAddI = max 0 (wAddI w - 1) }
  EventKey (Char ch) Down _ _
    | ch `elem` "nN" -> re w { wSeed = wSeed w + 1 }
    | ch `elem` "rR" -> re w
    | ch `elem` "sS" -> do { saveSvg "circle_packing" env (draw env w); pure w }
  _ -> pure w
  where re w' = pure (restart (envW env) (envH env) w')

-- ---------- やってみよう ----------
-- 1. いちばん大きな半径を 16 と 120 でくらべよう。すき間の割合はどちらが小さい？
-- 2. 1 コマに置く数を増やすと、大きな円が育つ前にすき間が埋まり、小さな円ばかりになる
-- 3. 円の色を「置いた順番」で決めると、どこから埋まっていったかが見える（circCol）
-- 4. ふちを円や文字の形にするには？（limitOf のふちの距離を書きかえる）

-- ---- 自己テスト（p5.js 版と同じ項目）
selfTest :: [(String, Bool)]
selfTest =
  let bx = Box 0 0 400 300
      run sd = go (0 :: Int) (makePack bx sd 40) where go k s = if k >= 3000 || pkDone s then s else go (k + 1) (packStep 4 s)
      a = run 2
      b = run 2
      c = run 3
      n = pkN a
      cx = pkCx a
      cy = pkCy a
      rr = pkRr a
      gaps = [ hypot (cx U.! i - cx U.! j) (cy U.! i - cy U.! j) - rr U.! i - rr U.! j | i <- [0 .. n - 1], j <- [i + 1 .. n - 1] ]
      minGap = foldl' min (1 / 0) gaps
      over = length (filter (< -1e-9) gaps)
      inside = and [ x - r >= -1e-9 && x + r <= 400 + 1e-9 && y - r >= -1e-9 && y + r <= 300 + 1e-9 | i <- [0 .. n - 1], let x = cx U.! i, let y = cy U.! i, let r = rr U.! i ]
      cov = foldl' (\s i -> s + pi * (rr U.! i) * (rr U.! i)) 0 [0 .. n - 1]
      m = 20000 :: Int
      mc g k !hit | k >= m = hit
                  | otherwise = let (u, g1) = rndOf g
                                    (v, g2) = rndOf g1
                                    x = u * 400
                                    y = v * 300
                                    inC = any (\i -> sq (cx U.! i - x) + sq (cy U.! i - y) < sq (rr U.! i)) [0 .. n - 1]
                                in mc g2 (k + 1) (if inC then hit + 1 else hit)
      hit = mc (rngOf 9) 0 (0 :: Int)
      hh s = foldl' (\h i -> foldl' (\h' v -> hashInts h' (q6 v)) h [pkCx s U.! i, pkCy s U.! i, pkRr s U.! i]) hashStart [0 .. pkN s - 1]
      sq v = v * v
  in [ ("円は 50 個以上（" ++ show n ++ " 個）", n >= 50)
     , ("どの 2 つの円も重ならない（すべての組を総当たり、許す誤差 1e-9）", n >= 50 && over == 0)
     , ("どの円も、ふちからはみ出さない", inside)
     , ("触れたところで止まる：いちばん近い 2 つの円のすき間は 0（" ++ fmtN minGap 6 ++ "）", abs minGap < 1e-6)
     , ("ランダムな点 2 万個で数えた「円の中」の割合 ≈ 円の面積の和 ÷ 全体（±0.02）", near (i2d hit / i2d m) (cov / 120000) 0.02)
     , ("同じ種 → 同じ詰め方（1e-6 に丸めたハッシュ）、ちがう種 → ちがう詰め方", hh a == hh b && hh a /= hh c) ]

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
