-- ============================================
-- 12 感性のことばの地図 ─ いっしょに出てくることばは、近くに置く。文の集まりだけから、ことばの地図を作る。
--   1. 合成の文（いっしょに使うことばの組）を集めて、2 つのことばが同じ文に出た回数を数える
--   2. PPMI = max(0, log₂( P(両方) ÷ (P(片方) × P(もう片方)) ))：たまたまより、どれだけよくいっしょに出るか
--   3. PPMI の列が似ていることばほど近い（距離 = 1 − コサイン類似度）→ 多次元尺度構成法で 2 次元へ
-- 文の集まりは、この教材で作った合成のもの。集めかたを変えると、同じことばの置き場所が変わる。
-- 1 2 文の集まり　← → 文の数　N 別の文　H 仲間の色　A 自動　R はじめから　S 画面を保存（SVG）
-- （ことばの並びの確率は series65、地図の作り方は series105）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Control.Monad.ST (runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl', sortBy, sortOn)
import Data.Maybe (fromMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Int (Int32)
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

wordsT :: V.Vector (String, String)           -- ことば（物の名前は英語、手ざわりのことばはローマ字）と、英語の意味
wordsT = V.fromList
  [ ("stone", ""), ("metal", ""), ("omoi", "heavy"), ("katai", "hard"), ("tsumetai", "cold"), ("tsuyatsuya", "glossy"), ("blanket", ""), ("wool", ""), ("karui", "light"), ("fuwafuwa", "fluffy"), ("yawarakai", "soft"), ("atatakai", "warm")
  , ("water", ""), ("rain", ""), ("nagareru", "flow"), ("shittori", "moist"), ("subesube", "smooth"), ("torotoro", "melty"), ("sand", ""), ("bark", ""), ("arai", "coarse"), ("zarazara", "rough"), ("kawaita", "dry"), ("gotsugotsu", "rugged") ]

nW :: Int
nW = 24

shortOf, longOf :: Int -> String
shortOf i = maybe "" fst (wordsT V.!? i)
longOf i = case wordsT V.!? i of
  Just (a, "") -> a
  Just (a, b) -> a ++ " (" ++ b ++ ")"
  Nothing -> ""

corpora :: [(String, U.Vector Int)]           -- ★ 文の集まり：どのことばが同じ場面に出やすいか（仲間の番号 0〜3 を、ことばの順に）
corpora =
  [ ("about materials", U.fromList [0, 0, 0, 0, 0, 0, 1, 1, 1, 1, 1, 1, 2, 2, 2, 2, 2, 2, 3, 3, 3, 3, 3, 3])
  , ("about seasons", U.fromList [3, 0, 2, 0, 0, 0, 1, 1, 3, 1, 2, 1, 2, 2, 2, 2, 1, 1, 3, 3, 0, 0, 3, 3]) ]

groupOf :: Int -> U.Vector Int
groupOf c = maybe (U.replicate nW 0) snd (V.fromList corpora V.!? c)

scenes :: Int -> [String]
scenes c = if c == 0 then ["stone", "cloth", "water", "sand"] else ["winter", "kotatsu", "rainy", "autumn"]

groupCol :: Int -> RGB
groupCol k = at' [slateC, terraC, deepC, ochreC] k slateC

data An = An { aT :: !(V.Vector [Int]), aP :: !Vec, aX :: !(U.Vector P2), aGap :: !(Double, Double) }   -- 文、PPMI、地図、距離の平均

data World = World { wCom :: !Com, wCi, wNs, wSeed :: !Int, wHue :: !Bool, wClock, wSay :: !Double, wAn :: !An, wPos :: !(U.Vector P2) }

start12 :: World
start12 = World com0 0 200 8 True 0 0 a (aX a)
  where a = analyse Nothing 0 200 8

-- 合成の文：場面を 1 つえらび、その仲間から 3〜4 語。半分の文は、となりの場面（0→1→2→3→0）にもまたがり、1 割の語は何でもよい
texts :: Int -> Int -> Int -> [[Int]]
texts c n seed = withSeed seed (mapR (const one) [1 .. n])
  where
    g = groupOf c
    members = V.generate 4 (\k -> U.filter (\i -> g U.! i == k) (U.enumFromN 0 nW))
    pick k = do
      j <- rndInt 6
      pure (fromMaybe 0 (maybe Nothing (U.!? j) (members V.!? k)))
    one = do
      k <- rndInt 4
      two <- fmap (< 0.5) rnd
      m <- fmap (3 +) (rndInt 2)
      go k two m [] (0 :: Int)
    go k two m s tries
      | length s >= m || tries >= 60 = pure (reverse s)
      | otherwise = do
          free <- fmap (< 0.1) rnd
          i <- if free then rndInt nW else do
            over <- if two then fmap (< 0.5) rnd else pure False
            pick (if over then (k + 1) `mod` 4 else k)
          go k two m (if i `elem` s then s else i : s) (tries + 1)

counts :: [[Int]] -> Vec                      -- 同じ文に出た回数
counts ts = U.accum (+) (U.replicate (nW * nW) 0) [ (a * nW + b, 1) | s <- ts, a <- s, b <- s, a /= b ]

ppmi :: Vec -> Vec                            -- 1 回もいっしょに出ない組は 0 とする
ppmi c = U.imap (\o v -> let (i, j) = o `quotRem` nW in if v > 0 then max 0 (logBase 2 (v * tot / (ix r i * ix r j))) else 0) c
  where
    tot = let s = U.sum c in if s == 0 then 1 else s
    r = U.generate nW (\i -> U.sum (U.slice (i * nW) nW c))

farOf :: Vec -> Vec                           -- 距離 = 1 − コサイン類似度
farOf p = U.generate (nW * nW) one
  where
    row i = U.slice (i * nW) nW p
    len = U.generate nW (\i -> sqrt (dotV (row i) (row i)))
    one o | i == j = 0
          | ix len i > 0 && ix len j > 0 = max 0 (1 - dotV (row i) (row j) / (ix len i * ix len j))
          | otherwise = 1
      where (i, j) = o `quotRem` nW

-- 対称な行列の固有値と固有ベクトル（ヤコビ法）。大きい順
jacobi :: Vec -> Int -> [(Double, Vec)]
jacobi a0 n = [ (ix ev (i * n + i), U.generate n (\k -> ix vv (k * n + i))) | i <- ord ]
  where
    ord = sortBy (\p q -> compare (ix ev (q * n + q)) (ix ev (p * n + p))) [0 .. n - 1]
    pairs = [ (p, q) | p <- [0 .. n - 1], q <- [p + 1 .. n - 1] ]
    (ev, vv) = runST $ do
      a <- U.thaw a0
      v <- U.thaw (U.generate (n * n) (\o -> if o `quot` n == o `rem` n then 1 else 0))
      let sweep k = when (k < (60 :: Int)) $ do
            off <- foldl' (\m (p, q) -> m >>= \s -> M.unsafeRead a (p * n + q) >>= \x -> let !t = s + x * x in pure t) (pure 0) pairs
            when (off >= 1e-20) (forM_ pairs turn >> sweep (k + 1))
          turn (p, q) = do
            x <- M.unsafeRead a (p * n + q)
            when (abs x >= 1e-15) $ do
              app <- M.unsafeRead a (p * n + p)
              aqq <- M.unsafeRead a (q * n + q)
              let th = (aqq - app) / (2 * x)
                  t = (if th >= 0 then 1 else -1) / (abs th + sqrt (th * th + 1))
                  c = 1 / sqrt (t * t + 1)
                  s = t * c
                  mix m o1 o2 = do
                    u <- M.unsafeRead m o1
                    w <- M.unsafeRead m o2
                    M.unsafeWrite m o1 (c * u - s * w)
                    M.unsafeWrite m o2 (s * u + c * w)
              forM_ [0 .. n - 1] (\k -> mix a (k * n + p) (k * n + q))
              forM_ [0 .. n - 1] (\k -> mix a (p * n + k) (q * n + k))
              forM_ [0 .. n - 1] (\k -> mix v (k * n + p) (k * n + q))
      sweep 0
      (,) <$> U.unsafeFreeze a <*> U.unsafeFreeze v

-- 古典的な多次元尺度構成法。負の固有値は使わない。符号は、いちばん大きい成分を ＋ にそろえる
mds :: Vec -> U.Vector P2
mds d = case take 2 (jacobi b nW) of
  [e1, e2] -> U.zip (axis e1) (axis e2)
  _ -> U.replicate nW (0, 0)
  where
    s = U.map sq d
    m = meanV s
    r = U.generate nW (\i -> meanV (U.slice (i * nW) nW s))
    b = U.imap (\o v -> let (i, j) = o `quotRem` nW in -0.5 * (v - ix r i - ix r j + m)) s
    axis (val, v) = U.map (* (sg * sqrt (max 0 val))) v
      where
        top = U.ifoldl' (\k i q -> if abs q > abs (ix v k) + 1e-9 then i else k) 0 v
        sg = if ix v top < 0 then -1 else 1

-- x を回転・裏返しして y に重ねる（2 次元のプロクラステス法）。地図が急に回って見えないように
fitTo :: U.Vector P2 -> U.Vector P2 -> U.Vector P2
fitTo x y = U.map (\(p, q) -> (c * p - s * f * q, s * p + c * f * q)) x
  where
    try' g = (hypot a b, atan2 b a, g)
      where
        a = U.sum (U.zipWith (\(p, q) (u, v) -> p * u + g * q * v) x y)
        b = U.sum (U.zipWith (\(p, q) (u, v) -> p * v - g * q * u) x y)
    (r1, t1, _) = try' 1
    (r2, t2, _) = try' (-1)
    (t, f) = if r2 > r1 then (t2, -1) else (t1, 1)
    c = cos t
    s = sin t

gaps :: Vec -> U.Vector Int -> (Double, Double)   -- 仲間どうしの距離と、仲間でない組の距離
gaps d g = (mean' True, mean' False)
  where mean' k = meanOf [ ix d (i * nW + j) | i <- [0 .. nW - 1], j <- [0 .. i - 1], (g U.! i == g U.! j) == k ]

analyse :: Maybe (U.Vector P2) -> Int -> Int -> Int -> An
analyse old c n seed = An (V.fromList ts) p (maybe x (fitTo x) old) (gaps d (groupOf c))
  where
    ts = texts c n seed
    p = ppmi (counts ts)
    d = farOf p
    x = mds d

renew :: World -> World
renew w = w { wAn = analyse (Just (aX (wAn w))) (wCi w) (wNs w) (wSeed w) }

main :: IO ()
main = runSketch (sketch "108-12 Word space" start12)
  { skBack  = col linenC
  , skStart = \_ -> printSelfTest selfTest >> pure start12
  , skStep  = \_ dt w -> pure (step (secs dt) w)
  , skDraw  = draw
  , skEvent = event }

step :: Double -> World -> World
step dt w0 = w1 { wSay = wSay w1 + dt * 1.4, wPos = U.zipWith (\(a, b) (p, q) -> (mixv a p k, mixv b q k)) (wPos w1) (aX (wAn w1)) }
  where
    k = follow 3 dt
    c = wClock w0 + dt
    (ci, ns) = at' [(0, 200), (0, 400), (1, 400), (1, 200), (0, 30), (0, 100)] (floorI (c / 4) `mod` 6) (0, 200)
    w1 | not (cAuto (wCom w0)) = w0
       | ci /= wCi w0 || ns /= wNs w0 = renew w0 { wClock = c, wCi = ci, wNs = ns }
       | otherwise = w0 { wClock = c }

-- 重なる字は、少しずつ押しのける（四角 (x0, y0, w, h) の中で 60 回）
pushApart :: Float -> Float -> Float -> Float -> [(Float, Float, Float)] -> [(Float, Float)]
pushApart x0 y0 w h ps = U.toList (U.zip fx fy)
  where
    n = length ps
    tw = U.fromList [ t | (_, _, t) <- ps ]
    (fx, fy) = runST $ do
      xs <- U.thaw (U.fromList [ x | (x, _, _) <- ps ])
      ys <- U.thaw (U.fromList [ y | (_, y, _) <- ps ])
      forM_ [1 .. 60 :: Int] $ \_ -> forM_ [0 .. n - 1] $ \a -> do
        let ta = U.unsafeIndex tw a
        forM_ [a + 1 .. n - 1] $ \b -> do
          ax <- M.unsafeRead xs a
          ay <- M.unsafeRead ys a
          bx <- M.unsafeRead xs b
          by <- M.unsafeRead ys b
          let dx = bx - ax
              dy = by - ay
              ox = (ta + U.unsafeIndex tw b) / 2 + 8 - abs dx
              oy = 25 - abs dy
          when (ox > 0 && oy > 0) $ if ox < oy * 1.6
            then let q = (if dx < 0 then -1 else 1) * ox * 0.26 in M.unsafeWrite xs a (ax - q) >> M.unsafeWrite xs b (bx + q)
            else let q = (if dy < 0 then -1 else 1) * oy * 0.26 in M.unsafeWrite ys a (ay - q) >> M.unsafeWrite ys b (by + q)
        ax <- M.unsafeRead xs a
        ay <- M.unsafeRead ys a
        M.unsafeWrite xs a (max (x0 + ta / 2 + 8) (min (x0 + w - ta / 2 - 8) ax))
        M.unsafeWrite ys a (max (y0 + 18) (min (y0 + h - 22) ay))
      (,) <$> U.unsafeFreeze xs <*> U.unsafeFreeze ys

draw :: Env -> World -> Picture
draw env w = view env
  [ -- 左：ことばの地図
    panelBox x0 y0 wd h
  , if wHue w then Pictures [ Color (colA 13 (groupCol (grp i))) (circleAt (sx p) (sy p) (46 * r)) | (i, p) <- zip [0 ..] pos, r <- [3, 2, 1] ] else Blank
  , Pictures [ Color (colA (d2f (130 * (v - 0.35))) dimC) (lineW (d2f (3 * v)) (sx p, sy p) (sx q, sy q)) | (i, p) <- zip [0 ..] pos, (j, q) <- zip [0 .. i - 1] pos, let v = ix (aP an) (i * nW + j) / top, v > 0.45 ]
  , Pictures [ txtC 14 (if wHue w then mixCol (groupCol (grp i)) inkC 0.25 else inkC) (px + sx p - sx q) (py + sy p - sy q + 6) (longOf i) | (i, (px, py), p, q) <- zip4' [0 ..] put pos goal ]
  , hideAround 90 x0 y0 wd h
  , hudTitle env "A map of words for feel"
      ("1 2: collection (" ++ maybe "" fst (V.fromList corpora V.!? wCi w) ++ ")   left/right: sentences " ++ show (wNs w) ++ "   N: other sentences   H: colours " ++ onOff (wHue w) ++ "   A: auto   R: restart   S: save")
  , txt 14 dimC x0 (y0 + h + 24) "Line = often together (large PPMI). Axes mean nothing, read only nearness"
    -- 右上：合成の文
  , txt 14 inkC rx (y0 + 8) "synthetic sentences (words together)"
  , Pictures [ chips rx (y0 + 22 + i2f k * 28) (fromMaybe [] (aT an V.!? ((st + k) `mod` max 1 (V.length (aT an))))) | k <- [0 .. nl - 1] ]
    -- 右下：PPMI の表
  , txt 14 inkC rx (y2 - 8) "PPMI table (sorted by group)"
  , Pictures [ Color (col (mixCol panelC (if wHue w && grp i == grp j then groupCol (grp i) else inkC) (ix (aP an) (i * nW + j) / top))) (rectTL (rx + i2f q * u) (y2 + i2f r * u) (u - 0.7) (u - 0.7)) | (r, i) <- zip [0 :: Int ..] ord, (q, j) <- zip [0 :: Int ..] ord ]
  , if rw - ms > 90 then Pictures [ Pictures [Color (col (groupCol k)) (circleAt (rx + ms + 18) (y2 + 14 + i2f k * 24) 10), txt 14 dimC (rx + ms + 28) (y2 + 19 + i2f k * 24) s] | (k, s) <- zip [0 ..] (scenes (wCi w)) ] else Blank
  , txt 14 inkC rx y3 ("distance: same group " ++ fmtN (fst (aGap an)) 2 ++ ", other " ++ fmtN (snd (aGap an)) 2)
  , para rx (y3 + 26) rw dimC "With about 30 sentences the map is not settled. Another collection moves yawarakai (soft) or omoi (heavy)."
  , autoBadge env (wCom w), drawSelfTest env selfTest ]
  where
    an = wAn w
    g = groupOf (wCi w)
    grp i = fromMaybe 0 (g U.!? i)
    pos = U.toList (wPos w)
    goal = U.toList (aX an)
    (x0, y0) = (30, 98)
    wd = envW env * 0.6
    h = envH env - y0 - 88
    big = foldl' (\m (a, b) -> max m (max (abs a / f2d (wd / h)) (abs b))) 0.2 goal
    sc = f2d h * 0.4 / big
    sx (a, _) = x0 + wd / 2 + d2f (a * sc)
    sy (_, b) = y0 + h / 2 + d2f (b * sc)
    top = max 1e-9 (U.maximum (aP an))
    put = pushApart x0 y0 wd h [ (sx p, sy p, textW (longOf i) 14) | (i, p) <- zip [0 ..] goal ]
    zip4' (a : as) (b : bs) (c : cs) (d : ds) = (a, b, c, d) : zip4' as bs cs ds
    zip4' _ _ _ _ = []
    rx = x0 + wd + 36
    rw = envW env - rx - 36
    nl = 6
    st = floorI (wSay w)
    chips _ _ [] = Blank
    chips x y (i : is)
      | x + tw > rx + rw = Blank
      | otherwise = Pictures [Color (col (mixCol (groupCol (grp i)) panelC (if wHue w then 0.7 else 1))) (rectTL x y tw 22), txt 14 inkC (x + 7) (y + 16) (shortOf i), chips (x + tw + 6) y is]
      where tw = textW (shortOf i) 14 + 14
    y2 = y0 + 22 + i2f nl * 28 + 32
    ms = min rw (envH env - y2 - 170)
    u = ms / i2f nW
    ord = sortOn grp [0 .. nW - 1]
    y3 = y2 + ms + 28

event :: Env -> Event -> World -> IO World
event env ev w = case (clickOf env ev, keyOf ev) of
  (Just _, _) -> pure (hand w { wCi = 1 - wCi w })
  (_, Just k) -> fromMaybe (pure (key k)) (commonKey "word_space" env k wCom (\c q -> q { wCom = c }) (\q -> start12 { wSay = wSay q }) draw w)
  _ -> pure w
  where
    hand q = renew q { wCom = manual (wCom q) }
    n = wNs w
    key k = case k of
      KC '1' -> hand w { wCi = 0 }
      KC '2' -> hand w { wCi = 1 }
      KL -> hand w { wNs = max 20 (n - (if n > 100 then 50 else 10)) }
      KR -> hand w { wNs = min 500 (n + (if n >= 100 then 50 else 10)) }
      KC 'n' -> hand w { wSeed = wSeed w `mod` 99 + 1 }
      KC 'h' -> hand w { wHue = not (wHue w) }
      _ -> w

-- ---------- やってみよう ----------
-- 1. H で色を消して、地図だけから仲間を見つけよう。色をつけて答え合わせ
-- 2. 1 と 2 で「やわらかい」「重い」「つめたい」の引っこしを追いかけよう。ことばの意味が変わったの？
-- 3. ← で文を 20 まで減らし、N を何度か押そう。地図はどれくらい変わる？
-- 4. ★ corpora に「料理の文」を足してみよう。「かたい」と「とろとろ」は、どの仲間に入る？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("PPMI は 0 以上で、たてと横を入れかえても同じ", and [ U.all (>= 0) p && sym p && sym d | (_, p, d) <- runs ])
  , ("植えた仲間どうしは、仲間でない組より近い（2 つの集まり × 3 つの種）", length runs == 6 && and [ a < 0.7 * b | (c, _, d) <- runs, let (a, b) = gaps d (groupOf c) ])
  , ("手で計算した PPMI と合う：log₂(4·18 / (5·5))、めずらしい組は 0", near (ix hp nW) (logBase 2 (4 * 18 / (4 * 5))) 1e-9 && ix hp 2 == 0 && ix hp 5 == 0)
  , ("地図の作り方：平面の点の距離だけから、もとの距離を全部もどせる", U.length x == nW && U.maximum (U.zipWith (\a b -> abs (a - b)) (dists x) (dists pt)) < 1e-6)
  , ("回して裏返した地図も、重ね合わせられる", let y = U.map (\(a, b) -> (cos 0.9 * a + sin 0.9 * b, sin 0.9 * a - cos 0.9 * b)) x in U.and (U.zipWith (\(a, b) (c, d) -> near a c 1e-6 && near b d 1e-6) (fitTo x y) y))
  , ("集まりを変えると「やわらかい」は、毛布の近くから、雨の近くへ動く", soft 0 6 < soft 0 13 - 0.2 && soft 1 13 < soft 1 6 - 0.2)
  , ("同じ種なら、同じ文の集まり", hashOf 5 == hashOf 5 && hashOf 5 /= hashOf 6 && all ((>= 3) . length) (texts 0 50 5)) ]
  where
    runs = [ (c, p, farOf p) | c <- [0, 1], s <- [1, 2, 3], let p = ppmi (counts (texts c 200 s)) ]
    sym m = and [ near (ix m (i * nW + j)) (ix m (j * nW + i)) 1e-9 | i <- [0 .. nW - 1], j <- [0 .. nW - 1] ]
    hp = ppmi (U.replicate (nW * nW) 0 U.// concat [ [(i * nW + j, v), (j * nW + i, v)] | (i, j, v) <- [(0, 1, 4), (2, 3, 4), (0, 2, 1)] ])
    pt = U.generate nW (\i -> (cos (i2d i * 1.7) * (1 + i2d (i `mod` 5)), 0.7 * sin (i2d i * 2.3) * (1 + i2d (i `mod` 4))))
    dists q = U.generate (nW * nW) (\o -> let { (i, j) = o `quotRem` nW; (a, b) = q U.! i; (c, d) = q U.! j } in hypot (a - c) (b - d))
    x = mds (dists pt)
    fars = V.fromList [ farOf (ppmi (counts (texts c 400 4))) | c <- [0, 1] ]
    soft c j = maybe 0 (`ix` (10 * nW + j)) (fars V.!? c)   -- 10 = やわらかい、6 = 毛布、13 = 雨
    hashOf s = intHash [ U.fromList (map i2d t) | t <- texts 0 50 s ]

-- ==================================================
-- ここから下は「質感の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（布と石：生成りの麻、石板のねずみ色、素焼きの赤茶、うす青の釉薬）
type Vec = U.Vector Double                    -- 数の列

type P2 = (Double, Double)                    -- 平面の点（負荷量なら、軸 1 と軸 2 の目もり）

type RGB = (Float, Float, Float)

linenC, panelC, lineC, inkC, dimC, terraC, glazeC, deepC, slateC, ochreC, okC, badC, skinC, skinLiteC, whiteC :: RGB
linenC = (233, 226, 212)                      -- 背景（生成りの麻）
panelC = (248, 244, 236)
lineC = (208, 198, 181)
inkC = (46, 54, 64)                           -- 文字（石板の濃いねずみ色）
dimC = (104, 99, 92)
terraC = (178, 88, 56)
glazeC = (132, 176, 190)
deepC = (40, 108, 128)
slateC = (98, 112, 126)
ochreC = (192, 144, 70)
okC = (46, 112, 92)
badC = (186, 40, 40)
skinC = (222, 166, 140)
skinLiteC = (240, 206, 188)
whiteC = (255, 255, 255)

mixCol :: RGB -> RGB -> Double -> RGB         -- a から b へ t だけ混ぜる（t は 0〜1 にはさむ）
mixCol (a, b, c) (x, y, z) t0 = (m a x, m b y, m c z)
  where { t = d2f (clampv t0 0 1); m p q = p + (q - p) * t }

mixv :: Double -> Double -> Double -> Double
mixv a b t = a + (b - a) * t

sq :: Double -> Double
sq v = v * v

secs :: Float -> Double                       -- 1 フレームの長さ（長すぎるときは 0.05 秒で切る）
secs dt = clampv (realToFrac dt) 0 0.05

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

f2d :: Float -> Double
f2d = realToFrac

i2d :: Int -> Double
i2d = fromIntegral

i2f :: Int -> Float
i2f = fromIntegral

floorI :: Double -> Int
floorI v = floor (clampv v (-1e15) 1e15)

-- JavaScript の Math.round（.5 は大きいほうへ）
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

sum' :: [Double] -> Double                    -- 前から順に足す
sum' = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sum' xs / i2d (length xs)

meanV :: Vec -> Double
meanV v = if U.null v then 0 else U.sum v / i2d (U.length v)

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

-- 配列の i 番目（なければ 0）
ix :: Vec -> Int -> Double
ix v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

near :: Double -> Double -> Double -> Bool    -- a と b の差が tol 以内
near a b tol = isFin a && abs (a - b) <= tol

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

rndInt :: Int -> R Int                        -- 0〜n−1 の整数
rndInt n = fmap (\u -> min (n - 1) (floorI (u * i2d n))) rnd

mapR :: (a -> R b) -> [a] -> R [b]            -- 前から順に引いて、結果を集める
mapR f = go []
  where go acc xs = case xs of
          [] -> pure (reverse acc)
          (x : rest) -> f x >>= \y -> y `seq` go (y : acc) rest

-- ---- 統計の小さな道具
dotV :: Vec -> Vec -> Double
dotV a b = U.sum (U.zipWith (*) a b)

-- ---- 値を 1e-6 に丸めた整数の列のハッシュ（FNV-1a 32 ビット）。同じ中身なら同じ数
intHash :: [Vec] -> Word32
intHash = foldl' (U.foldl' byte4) 0x811c9dc5
  where byte4 h v = let q = fromIntegral (fromIntegral (jsRound (v * 1e6)) :: Int32) :: Word32
                    in foldl' (\g k -> (g `xor` ((q `shiftR` (8 * k)) .&. 255)) * 16777619) h [0 .. 3]

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env ps = Translate (negate (envW env) / 2) (envH env / 2) (Scale 1 (-1) (Pictures (Color (col linenC) (rectTL 0 0 (envW env) (envH env)) : ps)))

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

-- 画面の文字は ASCII だけ
asciiText :: String -> String
asciiText = concatMap (\c -> case c of { '∞' -> "inf"; '−' -> "-"; _ -> [c] })

-- 大きさ sz・色 c の文字。(x, y) は文字の下の線の左はし・まん中・右はし
txt, txtC, txtR :: Float -> RGB -> Float -> Float -> String -> Picture
txt sz c x y s = Translate x y (Scale 1 (-1) (label 0 0 sz (col c) (asciiText s)))
txtC sz c x y s = txt sz c (x - textW s sz / 2) y s
txtR sz c x y s = txt sz c (x - textW s sz) y s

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

circleAt :: Float -> Float -> Float -> Picture -- 中心 (x, y)、直径 d の円
circleAt x y d = Translate x y (disc (max 0 d / 2))

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

panelBox :: Float -> Float -> Float -> Float -> Picture -- うすい枠のついたカード
panelBox x y w h = Pictures [Color (col panelC) (rectTL x y w h), Color (col lineC) (frameTL 1 x y w h)]

-- 四角 (x, y, w, h) の外へはみ出した絵を、まわり m の幅だけ背景の色でかくす（gloss には切り抜きがない）
hideAround :: Float -> Float -> Float -> Float -> Float -> Picture
hideAround m x y w h = Color (col linenC) (Pictures [rectTL (x - m) (y - m) (w + 2 * m) m, rectTL (x - m) (y + h) (w + 2 * m) m, rectTL (x - m) y m h, rectTL (x + w) y m h])

-- ---- 共通のキーと、音の入り切り
data Com = Com { cAuto, cOn, cUsed :: !Bool }   -- 自動デモ中か、音が入っているか、音を 1 度でも入れたか

com0 :: Com
com0 = Com True False False

manual :: Com -> Com                          -- 何かを動かしたら、自動デモを止める
manual c = c { cAuto = False }

-- A 自動　R はじめから　S 画面を保存（どれかなら Just）
commonKey :: String -> Env -> K -> (w -> Com) -> (Com -> w -> w) -> (w -> w) -> (Env -> w -> Picture) -> w -> Maybe (IO w)
commonKey file env k get put restart drawIt w = case k of
  KC 's' -> Just (saveSvg file env (drawIt env w) >> pure w)
  KC 'a' -> Just (pure (put (get w) { cAuto = not (cAuto (get w)) } w))
  KC 'r' -> Just (pure (let q = restart w in put (get w) { cAuto = True } q))
  _ -> Nothing

autoBadge :: Env -> Com -> Picture
autoBadge env c = txtR 14 (if cAuto c then terraC else dimC) (envW env - 230) (envH env - 14) (if cAuto c then "Auto demo (A: stop)" else "Manual (A: auto demo)")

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
drawSelfTest env rs = txtR 14 (if all snd rs then okC else badC) (envW env - 30) (envH env - 14) (selfTestLine rs)
