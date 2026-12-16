-- ============================================
-- 12 正三角形の温度 ─ 1 辺 1 の正三角形の 3 頂点で N 値のラベルを共有する値段を τ × log N と書き、τ を「温度」と呼ぶ。
-- 約束：3 辺のワイヤーはどれも値段 log N（長さ 1）。値段は写像で上がらず、テンソル積で足し算になるとする。すると…
-- 【古典】下から：n × n の行列の積 ⟨n,n,n⟩ は 3 辺のワイヤー（n 値）の積で、値段 3·log n。これが R 回の掛け算でできるなら
--          共有ラベル D(R) から写像で作れるので 3·log n ≤ τ·log R。シュトラッセンの 7 回（1969）から τ ≥ 3·log 2 / log 7 ≈ 1.0686。
-- 【古典】上から：シュトラッセンの退化の定理により ⟨h,h,h⟩ から大きさ ⌈3h²/4⌉ の共有ラベルが（極限で）作れるので
--          τ·log⌈3h²/4⌉ ≤ 3·log h。h → ∞ で τ ≤ 3/2。
--          だから τ は直径 1 ではありえず、区間 [1.0686, 1.5] の中。
-- 【主張】OpenAI のプレプリント（2026 年 11 月）によれば、τ はちょうど 3/2 = 周の半分に決まる（許される範囲のいちばん上）。
-- 操作：↑↓ 上界に使う h　← → 下界に使うアルゴリズム　クリック 候補をえらぶ　S 画面を保存（SVG）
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

-- 下界に使う「n × n の行列の積を R 回の掛け算で」（Left ω なら指数 ω の極限）
data Algo = Algo { alName :: String, alRule :: Either Double (Int, Int) }

algos12 :: [Algo]                             -- ★ 下界に使うアルゴリズム
algos12 =
  [ Algo "by the definition (2 x 2 with 8 products)" (Right (2, 8))
  , Algo "Strassen (1969, 2 x 2 with 7 products)" (Right (2, 7))
  , Algo "the limit of exponent omega < 2.3714 (2024)" (Left 2.3714) ]

cands12 :: [(String, Double)]                 -- 温度の「候補」
cands12 = [("diameter", 1), ("half perimeter", 1.5), ("Steiner tree length", sqrt 3), ("sum of 2 sides", 2)]

data World = World
  { wH    :: !Int                             -- 上界に使う h
  , wAlgo :: !Int
  , wPick :: !Int
  , wTest :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "90-12 Temperature bounds" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World 4 1 1 []

algoAt :: Int -> Algo
algoAt k = at' algos12 k (Algo "" (Right (2, 8)))

lowerFrom12 :: Algo -> Double                 -- τ ≥ 3·log n / log R（極限では 3/ω）
lowerFrom12 a = case alRule a of
  Left om -> 3 / om
  Right (n, r) -> 3 * log (i2d n) / log (i2d r)

ceil34 :: Double -> Double                    -- ⌈3h²/4⌉
ceil34 h = fromIntegral (ceiling (3 * h * h / 4) :: Integer)

upperFrom12 :: Double -> Double               -- τ ≤ 3·log h / log⌈3h²/4⌉
upperFrom12 h = 3 * log h / log (ceil34 h)

axLo, axHi :: Double
axLo = 0.85
axHi = 2.15

axisX12 :: Env -> Double -> Float
axisX12 env v = 70 + f2 ((clampv v axLo axHi - axLo) / (axHi - axLo)) * (envW env - 140)

draw :: Env -> World -> Picture
draw env w = view env
  ( [ draftBg env
    , hudTitle env "Temperature tau of the equilateral triangle: classical facts give 1.0686 <= tau <= 3/2" "Up/Down matrix size h for the upper bound   Left/Right algorithm for the lower bound   Click choose a candidate   S save"
    -- ---- 数直線
    , panelBox 30 110 (envW env - 60) 290
    , Color (colA 40 badc) (Pictures [ rectTL (ax axLo) (ay - 46) (ax lo - ax axLo) 92, rectTL (ax up) (ay - 46) (ax axHi - ax up) 92 ])
    , Color (colA 50 okc) (rectTL (ax lo) (ay - 46) (ax up - ax lo) 92)
    , Color (col ink) (lineW 2 (ax axLo, ay) (ax axHi, ay)) ]
  ++ concat [ [ Color (col ink) (Line [(ax v, ay - 5), (ax v, ay + 5)]) ]
              ++ [ note (fmtN v 1) (ax v - 10) (ay + 24) dimc 14 | abs (v * 2 - i2d (jsRound (v * 2))) < 1e-6 ]
            | v <- takeWhile (< 2.11) (iterate (+ 0.1) 0.9) ]
  ++ [ Color (col badc) (Pictures [ lineW 3 (ax lo, ay - 46) (ax lo, ay + 46), lineW 3 (ax up, ay - 46) (ax up, ay + 46) ])
     , note ("lower " ++ fmtN lo 4) (ax lo - 40) (ay + 66) badc 14
     , note ("upper " ++ fmtN up 4 ++ " (h = " ++ show (wH w) ++ ")") (ax up - 30) (ay + 66) badc 14
     , Color (col cyan) (dashLine 1.5 (ax 1.5) (ay + 30) (ax 1.5) (ay + 76) 6 5)
     , note "upper bound as h -> inf: 3/2" (ax 1.5 - 56) (ay + 92) cyan 14 ]
  ++ concat [ [ Color (col (if okLim then okc else if okNow then amber else badc)) (circleAt x ay dd)
              , Color (col ink) (ringAt x ay dd (if i == wPick w then 3 else 1.5))
              , sayC nm x (ay - 100 + i2f (i `mod` 2) * 22) (if i == wPick w then 15 else 14) (col ink)
              , sayC (fmtN v 4) x (ay - 20) (if i == wPick w then 15 else 14) (col ink)
              , Color (col linec) (Line [(x, ay - 96 + i2f (i `mod` 2) * 22), (x, ay - 36)]) ]
            | (i, (nm, v)) <- zip [0 :: Int ..] cands12
            , let x = ax v
                  okNow = v >= lo - 1e-12 && v <= up + 1e-12
                  okLim = v >= best - 1e-12 && v <= 1.5 + 1e-12
                  dd = if i == wPick w then 22 else 16 ]
  ++ [ penAt 44 118 (envW env - 100) [ pc "red band = impossible   green band = what the two facts in use leave   circles: green = survives in the limit, orange = survives for this h but not for larger h, red = ruled out" dimc 14 ]
     -- ---- 下：説明（左）と h ごとの上界（右）
     , penAt 40 420 (colW - 20)
         [ pc ("[classical] lower bound: " ++ alName al) cyan 15
         , pc (case alRule al of
                 Left _ -> "With any exponent above omega it takes about n^omega products -> tau >= 3/omega = " ++ fmtN lo 4
                 Right (n, r) -> "price of <" ++ show n ++ "," ++ show n ++ "," ++ show n ++ "> = 3*log " ++ show n ++ " <= tau*log " ++ show r ++ "   ->   tau >= " ++ fmtN lo 4) ink 14
         , pc ("[classical] upper bound: <h,h,h> gives a shared label of size ceil(3h^2/4) = " ++ show cz ++ " (Strassen's degeneration theorem)") cyan 15
         , pc ("tau*log " ++ show cz ++ " <= 3*log " ++ show (wH w) ++ "   ->   tau <= " ++ fmtN up 4) ink 14
         , gap
         , pc ("candidate \"" ++ cn ++ "\" = " ++ fmtN cv 4 ++ ": " ++ (if cv < best - 1e-12 then "smaller than the lower bound " ++ fmtN best 4 ++ " from 7 products -> impossible"
                                                                  else if cv > 1.5 + 1e-12 then "larger than the upper bound for large h (-> 3/2) -> impossible"
                                                                  else "consistent with both classical facts")) (if cv >= best - 1e-12 && cv <= 1.5 + 1e-12 then okc else badc) 16
         , pn "[claimed] According to the preprint, pricing in which wires cost their length forces tau = 3/2 (the half perimeter): the top of the allowed range." ]
     , plotAxes g "h (power of 2)" "upper bound 3*log h / log ceil(3h^2/4)" [1, 2, 3, 4, 5, 6, 7] [1.5, 1.7, 1.9]
     , Color (col cyan) (dashLine 1.5 (gx g) (gY g 1.5) (gx g + gw g) (gY g 1.5) 6 5)
     , Color (col badc) (polyline 2 [ (gX g (logBase 2 (i2d h)), gY g (upperFrom12 (i2d h))) | h <- [2 .. 128 :: Int] ])
     , Color (col badc) (circleAt (gX g (logBase 2 (i2d (wH w)))) (gY g up) 10)
     , drawSelfTest env (wTest w) ] )
  where
    al = algoAt (wAlgo w)
    lo = lowerFrom12 al
    up = upperFrom12 (i2d (wH w))
    best = lowerFrom12 (algoAt 1)
    ay = 300
    ax = axisX12 env
    (cn, cv) = at' cands12 (wPick w) ("", 1)
    cz = ceiling (3 * i2d (wH w) * i2d (wH w) / 4 :: Double) :: Integer
    colW = (envW env - 90) / 2
    g = G (40 + colW + 50) 440 (colW - 90) (envH env - 440 - 110) 1 7 1.4 1.95   -- 横軸は log₂ h

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (MouseButton LeftButton) Down _ pos ->
    let (mx, my) = toP5 env pos
        hits = [ i | (i, (_, v)) <- zip [0 ..] cands12, abs (mx - axisX12 env v) < 22 && my > 170 && my < 330 ]
    in pure (case reverse hits of
               (i : _) -> w { wPick = i }
               [] -> w)
  EventKey (SpecialKey KeyUp) Down _ _ -> pure w { wH = min 128 (wH w * 2) }
  EventKey (SpecialKey KeyDown) Down _ _ -> pure w { wH = max 2 (wH w `div` 2) }
  EventKey (SpecialKey KeyRight) Down _ _ -> pure w { wAlgo = (wAlgo w + 1) `mod` length algos12 }
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure w { wAlgo = (wAlgo w + length algos12 - 1) `mod` length algos12 }
  EventKey (Char c) Down _ _
    | c == 's' || c == 'S' -> saveSvg "temperature_bounds" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. ← → で「定義どおり（8 回）」にする。下界はちょうど 1 = 直径。7 回のアルゴリズムがあるから、直径はありえなくなる
-- 2. ↑ で h を大きくすると上界は 3/2 に近づく。「シュタイナー木の長さ √3」が消えるのは h がいくつのとき？
-- 3. もし 2 × 2 の行列の積が 6 回でできたら、下界はいくつ？（3·log 2 / log 6。実際には 7 回が最小と知られている）
-- 4. ★ algos12 に Algo "3 x 3 with 23 products" (Right (3, 23)) を足してみよう（知られているアルゴリズム）。7 回の下界とどちらが強い？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let st = lowerFrom12 (algoAt 1)
      us = [ upperFrom12 (i2d h) | h <- [2 .. 4096 :: Int] ]
      above = all (> 1.5) us
      dec = and (zipWith (\p u -> not (u > p + 1e-12)) (1 / 0 : us) us)
      cv k = snd (at' cands12 k ("", 0))
  in [ ("7 回の掛け算からの下界 3·log 2 / log 7 は 1.0686…（誤差 1e-4）で、1 より大きく 3/2 より小さい", abs (st - 1.0686) < 1e-4 && st > 1 && st < 1.5)
     , ("定義どおりの 8 回からの下界は 3·log 2 / log 8 = 1（直径と同じ）", near (lowerFrom12 (algoAt 0)) 1 1e-12)
     , ("上界 3·log h / log⌈3h²/4⌉ は h = 2〜4096 でいつも 3/2 より大きく、h とともに下がる", above && dec)
     , ("上界は 3/2 に近づく：h = 10⁶ で 1.52 未満、h = 2 では 3·log 2 / log 3 ≈ 1.893", upperFrom12 1e6 < 1.52 && near (upperFrom12 2) (3 * ln2 / log 3) 1e-12)
     , ("下界はどれも上界の極限 3/2 以下（3 つのアルゴリズム）。ω < 2.3714 からは 3/ω ≈ 1.265", all (\a -> lowerFrom12 a <= 1.5) algos12 && abs (lowerFrom12 (algoAt 2) - 1.2651) < 1e-4)
     , ("候補：直径 1 は下界より小さく、√3 と 2 は 3/2 より大きく、周の半分 3/2 だけが区間 [下界, 3/2] に入る", length [ () | (_, v) <- cands12, v >= st && v <= 1.5 ] == 1 && cv 0 < st && cv 2 > 1.5 && near (cv 1) (halfPerim [(0, 0), (1, 0), (0.5, sqrt 3 / 2)]) 1e-12) ]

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
