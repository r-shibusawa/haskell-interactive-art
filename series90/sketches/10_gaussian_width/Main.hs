-- ============================================
-- 10 乱数で幅を測る ─ 平面の標準正規分布のベクトル g（各成分が平均 0・分散 1 の乱数）をたくさん引いて、
-- 「S の点のうち、g の方向にいちばん進んだ点の内積」の平均をとる。
-- 【古典】W(S) = √(2π) × E[ max_x ⟨g, x⟩ ]（ガウス幅）。サンプルを増やすと、凸包の周の半分に近づく。
--          g の向きは一様なので、頂点 v が「いちばん進んだ点」に選ばれる確率は、その頂点の外角 ÷ 360°。
-- 【主張】この式で定義した W(S) が共有ラベルの値段を決める、というのが OpenAI のプレプリント（2026 年 11 月）の主張。
--          この式は平面でなくても（何次元でも）そのまま使える。
-- 乱数は種つき（mulberry32 + ボックス–ミュラー法）なので、同じ種なら同じ結果。
-- 操作：ドラッグ 点を動かす（数え直し）　クリック 点を足す　Z 点を消す　スペース 止める／再開　N 新しい種　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2, cyan, violet)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortBy)
import qualified Data.Map.Strict as Map
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

perFrame10, maxSamples10 :: Int
perFrame10 = 60                               -- ★ 1 フレームに引く乱数の数
maxSamples10 = 400000                         -- ここまで引いたら止める

-- g を 1 つ引いた結果：g の成分、いちばん進んだ点の番号、√(2π)·内積
data Sample = Sample { smGx, smGy :: !Double, smI :: !Int, smV :: !Double }

data World = World
  { wPts    :: ![V2]
  , wSeed   :: !Int
  , wRng    :: !Rng                           -- いまの乱数の列
  , wCnt    :: !Int
  , wSum, wSumSq :: !Double
  , wHits   :: ![Int]                         -- 点ごとに選ばれた回数
  , wRecent :: ![Sample]                      -- 最近の g（古い順、40 個まで）
  , wTrace  :: ![(Int, Double)]               -- 推定値の動き（新しいものが先頭）
  , wRun    :: !Bool
  , wGrab   :: !Int
  , wTest   :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "90-10 Gaussian width" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \_ _ w -> pure (stepW w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = restart10 (World [(-1.0, -0.6), (0.9, -0.7), (1.1, 0.5), (-0.3, 0.9), (0.1, 0.1)] 1 (rngOf 1) 0 0 0 [] [] [] True (-1) [])

restart10 :: World -> World
restart10 w = w { wRng = rngOf (1000 + wSeed w), wCnt = 0, wSum = 0, wSumSq = 0, wHits = map (const 0) (wPts w), wRecent = [], wTrace = [] }

-- g を 1 つ引いて、いちばん進んだ点の番号と √(2π)·内積 を返す
sampleMax10 :: [V2] -> R Sample
sampleMax10 pts = do
  gx <- randn
  gy <- randn
  let (bi, bv) = foldl' (\(i0, v0) (i, (x, y)) -> let v = gx * x + gy * y in if v > v0 then (i, v) else (i0, v0)) (0, -1 / 0) (zip [0 ..] pts)
  pure (Sample gx gy bi (sqrt (2 * pi) * bv))

-- JavaScript の a % b（符号は a と同じ）
jsMod :: Double -> Double -> Double
jsMod a b
  | not (isFin a) || isNaN b || b == 0 = 0 / 0
  | abs a < abs b = a
  | otherwise = let ra = toRational a
                    rb = toRational b
                    q = truncate (ra / rb) :: Integer
                in fromRational (ra - rb * fromIntegral q)

-- 凸包の各頂点の外角（合計 2π）。凸包にない点は 0
extAngles10 :: [V2] -> [Double]
extAngles10 pts =
  let hp = hullOf pts
      m = length hp
      idxOf q = headOr (-1) [ i | (i, p) <- zip [0 ..] pts, p == q ]
      v k = at' hp (k `mod` m) (0, 0)
      angAt k = let (ax, ay) = v (k + m - 1)
                    (bx, by) = v k
                    (cx, cy) = v (k + 1)
                    t1 = atan2 (by - ay) (bx - ax)
                    t2 = atan2 (cy - by) (cx - bx)
                in if m == 2 then pi else jsMod (jsMod (t2 - t1) (2 * pi) + 2 * pi) (2 * pi)
      assign = if m == 1 then [(idxOf (v 0), 2 * pi)] else [ (idxOf (v k), angAt k) | k <- [0 .. m - 1] ]
      table = Map.fromList assign
  in [ Map.findWithDefault 0 i table | i <- [0 .. length pts - 1] ]

stepW :: World -> World
stepW w
  | not (wRun w) || wCnt w >= maxSamples10 || null (wPts w) = w
  | otherwise = go (0 :: Int) w
  where
    go k w'
      | k >= perFrame10 = w'
      | otherwise =
          let (sm, g') = runWith (wRng w') (sampleMax10 (wPts w'))
              cnt = wCnt w' + 1
              s1 = wSum w' + smV sm
              rec' = if k < 2 then let r = wRecent w' ++ [sm] in if length r > 40 then drop 1 r else r else wRecent w'
              tr = if cnt == ceiling (1.12 ** i2d (length (wTrace w') + 20) :: Double) then (cnt, s1 / i2d cnt) : wTrace w' else wTrace w'
          in go (k + 1) w' { wRng = g', wCnt = cnt, wSum = s1, wSumSq = wSumSq w' + smV sm * smV sm
                           , wHits = modifyAt (smI sm) (+ 1) (wHits w'), wRecent = rec', wTrace = tr }

stage10 :: Env -> Stage
stage10 env = let w = d2 (envW env) * 0.56
                  h = d2 (envH env) - 140
              in stageSet 30 96 w h (min w h / 5)

draw :: Env -> World -> Picture
draw env w = view env
  ( [ draftBg env
    , hudTitle env "Measuring width with random numbers: W(S) = sqrt(2 pi) x E[max <g, x>]" "Drag move a point (counting restarts)   Click add a point   Z remove a point   Space stop/start   N new seed   S save"
    , stageFrame st ""
    , drawHullShape st pts cyan 36 ]
  ++ concat [ [ Color (colA al amber) (arrowIn 1.2 (sx, sy) 6) ]
              ++ (if j == nRec - 1 then [ Color (col amber) (arrowIn 2.5 (sx, sy) 9), Color (col amber) (ringAt qx qy 30 2.5) ] else [])
            | (j, sm) <- zip [0 :: Int ..] (wRecent w)   -- 最近の g：原点からの矢印と、選ばれた点の輪
            , let al = 40 + 150 * i2f j / i2f nRec
                  (sx, sy) = w2s st (smGx sm * 0.8, smGy sm * 0.8)
                  (qx, qy) = w2s st (at' pts (min (smI sm) (length pts - 1)) (0, 0)) ]
  ++ concat [ [ drawSite st p (if e > 0 then amber else panelc) "" (if e > 0 then 15 else 11) ]
              ++ [ say (fmtN (100 * i2d h / i2d (wCnt w)) 1 ++ "% (ext " ++ fmtN (100 * e / (2 * pi)) 1 ++ "%)") (w2sx st (fst p) + 12) (w2sy st (snd p) + 16) 14 (col ink) | wCnt w > 0 ]
            | (p, e, h) <- zip3 pts ext (wHits w ++ repeat 0) ]
  ++ [ Color (col ink) (circleAt ox oy 6)
     -- ---- 右：推定値の動き
     , plotAxes g "number of samples (power of 10)" "estimate" [1, 2, 3, 4, 5] [wv * 0.8, wv, wv * 1.2]
     , Color (col cyan) (lineW 2 (gx g, gY g wv) (gx g + gw g, gY g wv))
     , Color (col amber) (polyline 2 [ (gX g (logBase 10 (i2d c)), gY g m) | (c, m) <- reverse (wTrace w), c >= 10 ])
     , if wCnt w >= 10 then Color (col amber) (circleAt (gX g (logBase 10 (i2d (wCnt w)))) (gY g mean) 9) else Blank
     , penAt px (gy g + gh g + 50) pw
         [ pc (show (wCnt w) ++ " samples (seed " ++ show (wSeed w) ++ ")" ++ (if wRun w then "" else "   paused")) ink 15
         , pc ("sqrt(2 pi) x mean = " ++ fmtN mean 4 ++ " +- " ++ fmtN se 4) amber 21
         , pc ("half perimeter of the hull W(S) = " ++ fmtN wv 4) cyan 21
         , pc ("difference / standard error = " ++ (if se > 0 then fmtN ((mean - wv) / se) 2 else "-") ++ "   (it rarely leaves +-3)") dimc 14
         , gap
         , pn "[classical] The % next to a point is how often it was the farthest point. In brackets: exterior angle / 360 deg. Points inside the hull are never chosen."
         , pc "The error shrinks only like 1/sqrt(number of samples). 100 times more samples buy one more digit." dimc 14 ]
     , drawSelfTest env (wTest w) ] )
  where
    st = stage10 env
    pts = wPts w
    nRec = length (wRecent w)
    (ox, oy) = w2s st (0, 0)
    arrowIn wt (sx, sy) hs = if inStage st (sx, sy) then arrowLine wt ox oy sx sy hs else lineIn st wt (ox, oy) (sx, sy)
    ext = extAngles10 pts
    px = f2 (stX st + stW st) + 24
    pw = envW env - px - 30
    wv = halfPerim pts
    mean = if wCnt w > 0 then wSum w / i2d (wCnt w) else 0
    se = if wCnt w > 1 then sqrt (max 0 (wSumSq w / i2d (wCnt w) - mean * mean) / i2d (wCnt w)) else 0
    g = G (px + 44) 140 (pw - 54) 200 (logBase 10 10) (logBase 10 (i2d maxSamples10)) (wv * 0.8) (wv * 1.2 + 1e-9)

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (MouseButton LeftButton) Down _ pos ->
    let m = toP5 env pos
        gb = grabPoint st (wPts w) m 16
    in pure (if gb < 0 && inStage st m && length (wPts w) < 10
               then restart10 w { wPts = wPts w ++ [movePoint st m], wGrab = length (wPts w) }
               else w { wGrab = gb })
  EventMotion pos | wGrab w >= 0 -> pure (restart10 w { wPts = setAt (wGrab w) (movePoint st (toP5 env pos)) (wPts w) })
  EventKey (MouseButton LeftButton) Up _ _ -> pure w { wGrab = -1 }
  EventKey (SpecialKey KeySpace) Down _ _ -> pure w { wRun = not (wRun w) }
  EventKey (Char c) Down _ _
    | c == 'n' || c == 'N' -> pure (restart10 w { wSeed = wSeed w + 1 })
    | c == 'z' || c == 'Z' -> pure (if length (wPts w) > 1 then restart10 w { wPts = dropLast (wPts w), wGrab = -1 } else w)
    | c == 's' || c == 'S' -> saveSvg "gaussian_width" env (draw env w) >> pure w
  _ -> pure w
  where st = stage10 env

-- ---------- やってみよう ----------
-- 1. しばらく待って、オレンジの数が青緑の数に近づくのを見る。N で種を変えると、近づき方はどう変わる？
-- 2. Z で 2 点にする。線分の W は長さ。√(2π) × E|g の 1 成分| × 長さ/2 … を手で計算してみよう（E|g_1| = √(2/π)）
-- 3. とがった頂点と、なだらかな頂点。選ばれやすいのはどちら？ 外角とくらべよう
-- 4. ★ perFrame10 を 1 にして、1 個ずつ引くようすを見よう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let runs = [ (z, se > 0) | s <- [1 .. 6], let { pts = randomPts (2 + s) (20 + s) 1.5; (mean, se) = gaussWidthMC pts 20000 (77 + s); z = abs (mean - halfPerim pts) / se } ]
      zmax = maxL (0 : map fst runs)
      ok = and [ z < 5 && pos | (z, pos) <- runs ]
      sg = [(-1.5, 0), (1.5, 0)]
      (esM, esS) = gaussWidthMC sg 20000 5
      (e1M, e1S) = gaussWidthMC [(0.7, -0.4)] 20000 6
      e1 = gaussWidthMC sg 5000 9
      e2 = gaussWidthMC sg 5000 9
      n = 40000 :: Int
      (m1, m2) = withSeed 123 (foldlR (\(!a, !b) _ -> do { v <- randn; pure (a + v, b + v * v) }) (0, 0) [1 .. n])
      pts = randomPts 6 31 1.5
      ext = extAngles10 pts
      tot = sumOf ext
      nn = 30000 :: Int
      hit = withSeed 321 (foldlR (\h _ -> do { sm <- sampleMax10 pts; pure (modifyAt (smI sm) (+ 1) h) }) (map (const (0 :: Int)) pts) [1 .. nn])
      fr = and [ not (abs (i2d h / i2d nn - p) > 5 * sqrt (max (p * (1 - p)) 1e-9 / i2d nn)) && not (p == 0 && h /= 0)
               | (e, h) <- zip ext hit, let p = e / (2 * pi) ]
      extS = extAngles10 sg
  in [ ("√(2π)·E[max ⟨g, x⟩] の推定（種を決めた 20000 個）が周の半分から標準誤差の 5 倍以内（6 個の点の集まり。最大 " ++ fixed2 zmax ++ " 倍）", ok)
     , ("線分（長さ 3）：推定が 3 から標準誤差の 5 倍以内。1 点なら推定の平均は 0 から 5 倍以内", abs (esM - 3) < 5 * esS && abs e1M < 5 * e1S)
     , ("同じ種なら同じ推定値（ビットまで同じ）。測っても、もとの乱数の位置は変わらない", fst e1 == fst e2 && snd e1 == snd e2)
     , ("ボックス–ミュラー法の乱数 40000 個：平均は 0 ± 5/√n、2 乗の平均は 1 ± 5·√(2/n)", abs (m1 / i2d n) < 5 / sqrt (i2d n) && abs (m2 / i2d n - 1) < 5 * sqrt (2 / i2d n))
     , ("外角の合計は 360°。頂点が選ばれる割合 = 外角 ÷ 360°（30000 個、5σ 以内）、凸包の中の点は 0 回", near tot (2 * pi) 1e-9 && fr)
     , ("線分の両端の外角はどちらも 180°、1 点なら 360°", near (at' extS 0 0) pi 1e-12 && near (at' extS 1 0) pi 1e-12 && near (at' (extAngles10 [(1, 1)]) 0 0) (2 * pi) 1e-12) ]

-- v.toFixed(2)（"-" はそのまま）
fixed2 :: Double -> String
fixed2 v = let s = fmtN v 2 in map (\c -> if c == '−' then '-' else c) s

-- ==================================================
-- ここから下は「置かれたテンソルの道具」（中身は読まなくても OK。消さないでね）
-- 世界の座標（y は上向き）は Double、画面の座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 乱数は p5.js 版と同じ mulberry32。種から始める計算は withSeed / randomPts
-- ==================================================
-- ---- 色と小さな道具（製図の紙：うすい青灰の地、木炭色の文字、琥珀色と深い青緑）
type RGB = (Float, Float, Float)

type V2 = (Double, Double)                    -- 平面の点（世界の座標）

bgc, ink, amber, cyan, violet, okc, badc, dimc, panelc, linec, gridc :: RGB
bgc = (231, 237, 242)                         -- 背景（製図の紙）
ink = (40, 46, 54)                            -- 文字（木炭色）
amber = (204, 126, 8)
cyan = (10, 108, 138)
violet = (112, 84, 150)
okc = (30, 130, 90)
badc = (196, 52, 40)
dimc = (100, 110, 122)
panelc = (247, 250, 252)
linec = (190, 202, 213)
gridc = (217, 226, 233)

ln2 :: Double
ln2 = log 2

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

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

f2 :: Double -> Float                         -- 描くときの Float（NaN は 0）
f2 v = if isFin v then realToFrac v else 0

d2 :: Float -> Double
d2 = realToFrac

i2f :: Int -> Float
i2f = fromIntegral

i2d :: Int -> Double
i2d = fromIntegral

floorI :: Double -> Int
floorI v = if isNaN v || isInfinite v then 0 else floor (clampv v (-1e15) 1e15)

-- JavaScript の Math.round（.5 は大きいほうへ）
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

sumOf :: [Double] -> Double                   -- 左から順に足す（JavaScript の for と同じ順番）
sumOf = foldl' (+) 0

-- Math.max(...a)（空なら −∞）
maxL, minL :: [Double] -> Double
maxL = foldl' max (-1 / 0)
minL = foldl' min (1 / 0)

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

-- 最後の要素を消す（JavaScript の pop）
dropLast :: [a] -> [a]
dropLast xs = take (length xs - 1) xs

-- 数を書く（p5.js 版の fmtN：toFixed(d)、"-0.00" は "0.00"、負の数は −）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "−" else "") ++ fixedDigits n d
  where n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer

fixedDigits :: Integer -> Int -> String
fixedDigits n d =
  let ds = show n
      padded = replicate (d + 1 - length ds) '0' ++ ds
      (ip, fp) = splitAt (length padded - d) padded
  in if d > 0 then ip ++ "." ++ fp else ip

-- +v.toPrecision(k) の書き方（目盛りの数）
precN :: Int -> Double -> String
precN k v
  | not (isFin v) || v == 0 = "0"
  | otherwise =
      let a = toRational (abs v)
          e0 = floor (logBase 10 (abs v)) :: Int
          top = 10 ^ k :: Integer
          pick e = (floor (a / (10 ^^ (e - k + 1)) + 1 / 2) :: Integer, e)
          (n1, e1) = let (n, e) = pick e0 in if n >= top then pick (e0 + 1) else if n < top `div` 10 then pick (e0 - 1) else (n, e)
          (n2, e2) = if n1 >= top then (n1 `div` 10, e1 + 1) else (n1, e1)
          r = fromRational (fromIntegral n2 * 10 ^^ (e2 - k + 1)) :: Double
          s = show (if v < 0 then negate r else r)
      in if r == fromIntegral (round r :: Integer) && abs r < 1e15 then show ((if v < 0 then negate else id) (round r :: Integer)) else s

-- 文字列を sep でつなぐ（JavaScript の join）
joinWith :: String -> [String] -> String
joinWith sep xs = case xs of
  [] -> ""
  (x : rest) -> x ++ concatMap (sep ++) rest

-- リストの要素を全部、今すぐ計算する
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs

-- ---- 種つきの乱数（mulberry32。同じ種なら毎回同じ列 → 同じ図をくり返せる）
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

rngOf :: Int -> Rng
rngOf s = let w = fromIntegral s :: Word32 in Rng (if w == 0 then 1 else w)

-- 種 s から始めて結果だけ（p5.js 版の rngPush(s) … rngPop()）
withSeed :: Int -> R a -> a
withSeed s m = fst (runR m (rngOf s))

-- 乱数の列 g で計算して、(結果, 進んだ列)
runWith :: Rng -> R a -> (a, Rng)
runWith g m = runR m g

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\(Rng s) -> let a = s + 0x6d2b79f5 in (rndOut a, Rng a))

rndRange :: Double -> Double -> R Double      -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd

rndInt :: Int -> R Int                        -- 0〜n−1 の整数
rndInt n = fmap (\u -> min (n - 1) (floorI (u * i2d n))) rnd

-- 標準正規分布（ボックス–ミュラー法、u = 1 − rnd() なので log(0) にならない）
randn :: R Double
randn = do
  u0 <- rnd
  v <- rnd
  let u = 1 - u0
  pure (sqrt (-2 * log u) * cos (2 * pi * v))

-- n 回くり返して結果を順に集める
replicateR :: Int -> R a -> R [a]
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

-- 乱数を使う左たたみ込み（JavaScript の for で状態を書きかえていく計算）
foldlR :: (b -> a -> R b) -> b -> [a] -> R b
foldlR f = go
  where go !acc [] = pure acc
        go !acc (x : xs) = f acc x >>= \a -> go a xs

-- 種から n 個の点（半径 r の正方形の中）
randomPts :: Int -> Int -> Double -> [V2]
randomPts n seed r = withSeed seed (replicateR n (do { x <- rndRange (-r) r; y <- rndRange (-r) r; pure (x, y) }))

-- ---- 平面の幾何の道具：凸包、周の半分 W(S)、支持関数、コピーの値段
crossZ :: V2 -> V2 -> V2 -> Double             -- 正なら o→a→b は左回り
crossZ (ox, oy) (ax, ay) (bx, by) = (ax - ox) * (by - oy) - (ay - oy) * (bx - ox)

ptDist :: V2 -> V2 -> Double
ptDist (ax, ay) (bx, by) = hypot2 (ax - bx) (ay - by)

-- Math.hypot(a, b) と同じ計算（大きいほうで割ってから足す。JavaScript と同じ答えになる）
hypot2 :: Double -> Double -> Double
hypot2 a b
  | isInfinite a || isInfinite b = 1 / 0
  | isNaN a || isNaN b = 0 / 0
  | m == 0 = 0
  | otherwise = sqrt s * m
  where
    x = abs a
    y = abs b
    m = max x y
    n1 = x / m
    n2 = y / m
    s1 = n1 * n1
    su = n2 * n2 - ((s1 - 0) - n1 * n1)
    s = s1 + su

-- 凸包（単調連鎖法）。左回りの頂点の列。1 点なら 1 個、一直線なら両端の 2 個
hullOf :: [V2] -> [V2]
hullOf pts =
  let p = dedup (sortBy compare pts)
      dedup (a : b : r) = if a == b then dedup (a : r) else a : dedup (b : r)
      dedup r = r
      chain = foldl' (\st q -> push st q) []
      push st q = case st of
        (b : a : r) | crossZ a b q <= 0 -> push (a : r) q
        _ -> q : st
      lo = reverse (chain p)
      up = reverse (chain (reverse p))
  in if length p < 3 then p else dropLast lo ++ dropLast up

-- W(S) = 凸包の周の半分。線分ならその長さ（周 = 往復）、1 点なら 0
halfPerim :: [V2] -> Double
halfPerim pts = case hullOf pts of
  [] -> 0
  [_] -> 0
  [a, b] -> ptDist a b
  h@(h0 : _) -> sumOf (zipWith ptDist h (drop 1 h ++ [h0])) / 2

-- 支持関数 h_S(θ) = 方向 θ にいちばん進んだ点の「進み具合」（内積の最大）
supportFn :: [V2] -> Double -> Double
supportFn pts th = let c = cos th
                       s = sin th
                   in foldl' (\m (x, y) -> let v = x * c + y * s in if v > m then v else m) (-1 / 0) pts

-- W(S) = (1/2)·∫ h_S(θ) dθ（0〜2π）を n 個の方向の和で
widthByIntegral :: [V2] -> Int -> Double
widthByIntegral pts n = sumOf [ supportFn pts (2 * pi * (i2d k + 0.5) / i2d n) | k <- [0 .. n - 1] ] * pi / i2d n

copyCostW :: [V2] -> V2 -> Double             -- W(S ∪ {x}) − W(S)
copyCostW pts q = halfPerim (pts ++ [q]) - halfPerim pts

-- 同じものを (1/2)·∫ (x·P − h_S(P))₊ dθ で（はみ出した分だけを足す）
copyByIntegral :: [V2] -> V2 -> Int -> Double
copyByIntegral pts (qx, qy) n =
  sumOf [ e | k <- [0 .. n - 1], let th = 2 * pi * (i2d k + 0.5) / i2d n
                                     e = qx * cos th + qy * sin th - supportFn pts th, e > 0 ] * pi / i2d n

-- やわらかい最大：w·log Σ exp(h_j / w)。w = 0 ならふつうの最大
softMaxW :: [Double] -> Double -> Double
softMaxW hs w =
  let m = maxL hs
  in if not (w > 0) then m else m + w * log (sumOf [ exp ((h - m) / w) | h <- hs ])

-- W(S) = √(2π)·E[max ⟨g, x⟩] を乱数 n 個で。戻り値：(平均, 標準誤差)
gaussWidthMC :: [V2] -> Int -> Int -> (Double, Double)
gaussWidthMC pts n seed =
  let k = sqrt (2 * pi)
      (s, s2) = withSeed seed (foldlR (\(!a, !b) _ -> do
                  gx <- randn
                  gy <- randn
                  let m = k * foldl' (\mm (x, y) -> let v = gx * x + gy * y in if v > mm then v else mm) (-1 / 0) pts
                  pure (a + m, b + m * m)) (0, 0) [1 .. n])
      mean = s / i2d n
  in (mean, sqrt (max 0 (s2 / i2d n - mean * mean) / i2d n))

-- ---- 舞台：世界の座標（y は上向き）と画面の座標の変換、点をつかむ道具
data Stage = Stage { stX, stY, stW, stH, stSc, stCx, stCy :: !Double }

stageSet :: Double -> Double -> Double -> Double -> Double -> Stage
stageSet x y w h sc = Stage x y w h sc 0 0

w2sx, w2sy :: Stage -> Double -> Float
w2sx st x = f2 (stX st + stW st / 2 + (x - stCx st) * stSc st)
w2sy st y = f2 (stY st + stH st / 2 - (y - stCy st) * stSc st)

w2s :: Stage -> V2 -> (Float, Float)
w2s st (x, y) = (w2sx st x, w2sy st y)

s2wx, s2wy :: Stage -> Double -> Double
s2wx st px = (px - stX st - stW st / 2) / stSc st + stCx st
s2wy st py = negate (py - stY st - stH st / 2) / stSc st + stCy st

inStage :: Stage -> (Float, Float) -> Bool
inStage st (mx, my) = let px = d2 mx
                          py = d2 my
                      in px >= stX st && px <= stX st + stW st && py >= stY st && py <= stY st + stH st

-- 枠と、長さ 1 のものさし
stageFrame :: Stage -> String -> Picture
stageFrame st unitNote =
  let x0 = f2 (stX st) + 16
      y0 = f2 (stY st + stH st) - 16
      sc = f2 (stSc st)
  in Pictures [ panelBox (f2 (stX st)) (f2 (stY st)) (f2 (stW st)) (f2 (stH st))
              , Color (col dimc) (Pictures [lineW 2 (x0, y0) (x0 + sc, y0), lineW 2 (x0, y0 - 5) (x0, y0 + 5), lineW 2 (x0 + sc, y0 - 5) (x0 + sc, y0 + 5)])
              , note (if null unitNote then "length 1" else unitNote) (x0 + sc + 8) (y0 + 4) dimc 14 ]

-- マウスにいちばん近い点の番号（r ピクセル以内。なければ −1）
grabPoint :: Stage -> [V2] -> (Float, Float) -> Float -> Int
grabPoint st pts (mx, my) r =
  fst (foldl' (\(bi, bd) (i, p) -> let (sx, sy) = w2s st p
                                       d = (sx - mx) * (sx - mx) + (sy - my) * (sy - my)
                                   in if d < bd then (i, d) else (bi, bd)) (-1, r * r) (zip [0 ..] pts))

-- マウスの位置の世界の座標（舞台の外には出さない）
movePoint :: Stage -> (Float, Float) -> V2
movePoint st (mx, my) = (s2wx st (clampv (d2 mx) (stX st + 12) (stX st + stW st - 12)), s2wy st (clampv (d2 my) (stY st + 12) (stY st + stH st - 12)))

-- 点（足を置く場所）
drawSite :: Stage -> V2 -> RGB -> String -> Float -> Picture
drawSite st p c lbl r =
  let (x, y) = w2s st p
  in Pictures [ Color (col c) (circleAt x y r), Color (col ink) (ringAt x y r 1.5)
              , if null lbl then Blank else say lbl (x + 11) (y - 9) 14 (col ink) ]

-- 凸包をうすく塗り、ふちを破線で
drawHullShape :: Stage -> [V2] -> RGB -> Float -> Picture
drawHullShape st pts c a =
  let h = hullOf pts
      sp = map (w2s st) h
      edges = if length h == 2 then take 1 (zip sp (drop 1 sp)) else zip sp (drop 1 sp ++ take 1 sp)
  in if length h < 2 then Blank else
       Pictures [ if length h >= 3 then Color (colA a c) (Polygon sp) else Blank
                , Color (col c) (Pictures [ dashLine 2 x1 y1 x2 y2 7 5 | ((x1, y1), (x2, y2)) <- edges ]) ]

drawWire :: Stage -> V2 -> V2 -> RGB -> Float -> Picture
drawWire st a b c wt = Color (col c) (lineW wt (w2s st a) (w2s st b))

-- 舞台の外に出る線分を切る（舞台の中の部分だけ。なければ Nothing）
clipSeg :: Stage -> (Float, Float) -> (Float, Float) -> Maybe ((Float, Float), (Float, Float))
clipSeg st (x1, y1) (x2, y2) =
  let xa = f2 (stX st); xb = f2 (stX st + stW st); ya = f2 (stY st); yb = f2 (stY st + stH st)
      dx = x2 - x1; dy = y2 - y1
      edges = [(negate dx, x1 - xa), (dx, xb - x1), (negate dy, y1 - ya), (dy, yb - y1)]
      go (t0, t1) (p, q)
        | p == 0 = if q < 0 then (1, 0) else (t0, t1)
        | p < 0 = (max t0 (q / p), t1)
        | otherwise = (t0, min t1 (q / p))
      (u0, u1) = foldl' go (0, 1) edges
  in if u0 > u1 then Nothing else Just ((x1 + u0 * dx, y1 + u0 * dy), (x1 + u1 * dx, y1 + u1 * dy))

-- 舞台の中だけに描く線分
lineIn :: Stage -> Float -> (Float, Float) -> (Float, Float) -> Picture
lineIn st wt a b = maybe Blank (\(p, q) -> lineW wt p q) (clipSeg st a b)

dashIn :: Stage -> Float -> (Float, Float) -> (Float, Float) -> Float -> Float -> Picture
dashIn st wt a b on off = maybe Blank (\((x1, y1), (x2, y2)) -> dashLine wt x1 y1 x2 y2 on off) (clipSeg st a b)

-- 多角形を舞台の長方形で切る（サザーランド–ホジマン法）
clipPoly :: Stage -> [(Float, Float)] -> [(Float, Float)]
clipPoly st pts0 =
  let xa = f2 (stX st); xb = f2 (stX st + stW st); ya = f2 (stY st); yb = f2 (stY st + stH st)
      side inside cut ps = case ps of
        [] -> []
        _ -> concat [ let ai = inside a; bi = inside b in
                      if bi then (if ai then [b] else [cut a b, b]) else (if ai then [cut a b] else [])
                    | (a, b) <- zip (lastOr (0, 0) ps : ps) ps ]
      cutX x (ax, ay) (bx, by) = (x, ay + (by - ay) * (x - ax) / (bx - ax))
      cutY y (ax, ay) (bx, by) = (ax + (bx - ax) * (y - ay) / (by - ay), y)
  in side (\(_, y) -> y <= yb) (cutY yb) (side (\(_, y) -> y >= ya) (cutY ya) (side (\(x, _) -> x <= xb) (cutX xb) (side (\(x, _) -> x >= xa) (cutX xa) pts0)))

-- ---- グラフの道具：G { 左上 x y, 幅 w, 高さ h, x の範囲 x0〜x1, y の範囲 y0〜y1 }
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX :: G -> Double -> Float
gX g v = gx g + f2 (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g

gY :: G -> Double -> Float
gY g v = gy g + gh g - f2 (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

-- 枠と目盛り（有効数字 4 桁）、x 軸と y 軸の名前
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures
  [ Color (col panelc) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Color (col linec) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , Pictures [ sayT (precN 4 v) (gX g v) (gy g + gh g + 4) 14 (col dimc) True | v <- xt ]
  , Pictures [ sayRM (precN 4 v) (gx g - 5) (gY g v) 14 (col dimc) | v <- yt ]
  , sayR xl (gx g + gw g) (gy g + gh g + 34) 14 (col ink)
  , say yl (gx g) (gy g - 8) 14 (col ink) ]

-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> if w <= 1 then Line pts else thickPath w pts
  _ -> Blank

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- 製図の紙：40 ピクセルごとのうすい方眼
draftBg :: Env -> Picture
draftBg env = Pictures
  [ Color (col bgc) (rectTL 0 0 (envW env) (envH env))
  , Color (col gridc) (Pictures ([ Line [(x, 0), (x, envH env)] | x <- [0, 40 .. envW env] ] ++ [ Line [(0, y), (envW env, y)] | y <- [0, 40 .. envH env] ])) ]

-- 左上の見出しと操作の説明（説明は幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (say t 30 38 22 (col ink) : [ say ln 30 (64 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])

-- 札の色：[claimed] 琥珀、[reading] 紫、[classical] 青緑
tierCol :: String -> RGB
tierCol s
  | has "[claimed]" = amber
  | has "[reading]" = violet
  | has "[classical]" = cyan
  | otherwise = ink
  where has t = any (\k -> take (length t) (drop k s) == t) [0 .. length s - 1]

-- 右の欄に上から順に書くペン：Pen 文 色（Nothing なら札の色）大きさ、または Gap すき間
data PenItem = Pen String (Maybe RGB) Float | Gap Float

pn :: String -> PenItem                       -- 札の色、大きさ 14
pn s = Pen s Nothing 14

pc :: String -> RGB -> Float -> PenItem
pc s c sz = Pen s (Just c) sz

gap :: PenItem
gap = Gap 8

-- items を (x, y) から幅 w で並べる。戻り値は (絵, 書き終わった y)
penBlock :: Float -> Float -> Float -> [PenItem] -> (Picture, Float)
penBlock x y0 w items = go y0 items []
  where
    go y [] acc = (Pictures (reverse acc), y)
    go y (Gap h : rest) acc = go (y + h) rest acc
    go y (Pen s mc sz0 : rest) acc =
      let sz = max 14 sz0
          c = maybe (tierCol s) id mc
          ls = wrapText w sz s
          lh = sz * 1.45
          pic = Pictures [ say ln x (y + lh * i2f i + sz * 0.95) sz (col c) | (i, ln) <- zip [0 :: Int ..] ls ]
      in go (y + i2f (max 1 (length ls)) * lh + 7) rest (pic : acc)

penAt :: Float -> Float -> Float -> [PenItem] -> Picture
penAt x y w items = fst (penBlock x y w items)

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
  in if not (l > 0) || not (per > 0) || l > 1e5 then Blank else
       Pictures [ lineW wt (p s) (p (min l (s + on))) | s <- takeWhile (< l) (iterate (+ per) 0) ]

-- 点線の折れ線
dashPath :: Float -> Float -> Float -> [(Float, Float)] -> Picture
dashPath wt on off pts = Pictures [ dashLine wt x1 y1 x2 y2 on off | ((x1, y1), (x2, y2)) <- zip pts (drop 1 pts) ]

-- 画面の文字は ASCII だけ（∞ や − などは近い ASCII に直す）
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '∞' -> "inf"; '−' -> "-"; '×' -> "x"; '≈' -> "~"; '≤' -> "<="; '≥' -> ">="; '→' -> "->"; '←' -> "<-"
          '·' -> "*"; '…' -> "..."; '✓' -> "OK"; '✗' -> "x"; 'π' -> "pi"; 'θ' -> "theta"; '⊗' -> "(x)"; '⊕' -> "(+)"
          'ω' -> "omega"; 'τ' -> "tau"; 'Δ' -> "d"; '°' -> " deg"; '²' -> "^2"; '³' -> "^3"; 'μ' -> "mu"; '±' -> "+-"
          'σ' -> "s"; 'ε' -> "eps"; 'λ' -> "lambda"; 'ℓ' -> "l"; '∪' -> " u "; '⟨' -> "<"; '⟩' -> ">"
          'Σ' -> "sum "; '√' -> "sqrt"; '≠' -> "!="; '↑' -> "^"; '↓' -> "v"; '∫' -> "int "; '₊' -> "+"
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

-- 左揃え・右揃えで上下は中央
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

-- パネル（枠つきの長方形）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Pictures [Color (col panelc) (rectTL x y w h), Color (col linec) (frameTL 1 x y w h)]

-- ---- 自己テストの道具
near :: Double -> Double -> Double -> Bool
near a b tol = isFin a && abs (a - b) <= tol

-- 結果を端末に出す（起動したときに 1 回）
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
drawSelfTest env rs = say (selfTestLine rs) (envW env - 200) (envH env - 14) 14 (if all snd rs then col okc else col badc)
