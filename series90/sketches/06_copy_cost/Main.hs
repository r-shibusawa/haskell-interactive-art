-- ============================================
-- 06 コピーの値段 ─ 点の集合 S がすでに持っている N 値のラベルを、新しい点 x にもコピーしたい。いくらかかるか。
-- 【主張】OpenAI のプレプリント（2026 年 11 月）によれば、値段の増え方は高々 (W(S ∪ {x}) − W(S)) × log N。
--          （「高々」なので上からの評価。ぴったりとは限らない）
-- 【古典】W(S ∪ {x}) − W(S) は凸幾何の量：x が凸包の中なら 0、外なら「x から凸包への 2 本の接線の長さ
--          − そのあいだの凸包の辺の長さ」の半分。だから色の等高線は、2 つの接点を焦点とする楕円の一部になる。
-- 操作：ドラッグ オレンジの点 x、白い点（S）　クリック S に点を足す　Z S の点を消す　↑↓ N　S 画面を保存（SVG）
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
import Data.Word (Word8)
cell6 :: Int
cell6 = 4                                     -- ★ 色分けの細かさ（ピクセル）

band6 :: Double
band6 = 0.25                                  -- ★ 等高線の間隔（W の増え方）

data World = World
  { wPts    :: ![V2]                          -- S
  , wNew    :: !V2                            -- 新しい点 x
  , wLabN   :: !Int
  , wGrab   :: !Int                           -- −2 = なし、−1 = x、0 以上 = S の点
  , wMap    :: Picture                        -- 色分けの画像（S が変わったときだけ作り直す）
  , wMapKey :: !([V2], Float, Float)
  , wTest   :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "90-06 Copy cost" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \env _ w -> pure (refreshMap env w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World [(-0.8, -0.5), (0.7, -0.7), (0.9, 0.4), (-0.2, 0.8), (0.1, 0.0)] (1.9, 1.2) 2 (-2) Blank ([], 0, 0) []

-- 凸包 hp（左回り）がわかっているとき、W(S ∪ {q}) − W(S) を凸包を作り直さずに求める
copyFast6 :: [V2] -> V2 -> Double
copyFast6 hp q = case hp of
  [] -> 0
  [a] -> ptDist a q
  [a, b] -> max 0 ((ptDist a q + ptDist b q - ptDist a b) / 2)
  _ ->
    let m = length hp
        v i = at' hp (i `mod` m) (0, 0)
        vis = [ crossZ (v i) (v (i + 1)) q < 0 | i <- [0 .. m - 1] ]   -- q から見える辺
        visAt i = at' vis (i `mod` m) False
    in if not (or vis) || and vis then 0 else
         let st = headOr 0 [ i | i <- [0 .. m - 1], visAt i && not (visAt (i + m - 1)) ]   -- 見える辺の列の始まり
             run = takeWhile visAt [st .. st + m - 1]
             chain = sumOf [ ptDist (v k) (v (k + 1)) | k <- run ]
             kEnd = (st + length run) `mod` m
         in max 0 ((ptDist q (v st) + ptDist q (v kEnd) - chain) / 2)   -- (接線 2 本 − かくれる辺) / 2

-- 値 → 色（0 は白、増えるほど青緑から琥珀へ。等高線で段をつける）
heatCol6 :: Double -> (Double, Double, Double)
heatCol6 v
  | v <= 1e-9 = (247, 250, 252)
  | otherwise =
      let q = fromIntegral (floorI (v / band6)) :: Double
          t = clampv (q / 8) 0 1
          fr = v / band6 - q
          edge = if q > 0 && fr < 0.12 then 0.84 + 0.16 * fr / 0.12 else 1   -- 段のさかいめを少し暗く
      in ((205 + (232 - 205) * t) * edge, (232 + (170 - 232) * t) * edge, (238 + (90 - 238) * t) * edge)

stage6 :: Env -> Stage
stage6 env = let w = fromIntegral (floor (envW env * 0.6) :: Int)
                 h = d2 (envH env) - 140
             in stageSet 30 96 w h (min (d2 (envW env) * 0.6) h / 4.6)

-- 平面全体の色分けを、小さな画像に計算する（S が変わったときだけ）
refreshMap :: Env -> World -> World
refreshMap env w =
  let key = (wPts w, envW env, envH env)
  in if key == wMapKey w then w else w { wMap = buildMap6 (stage6 env) (wPts w), wMapKey = key }

buildMap6 :: Stage -> [V2] -> Picture
buildMap6 st pts =
  let gw = ceiling (stW st / i2d cell6)
      gh = ceiling (stH st / i2d cell6)
      hp = hullOf pts
      b8 x = fromIntegral (max 0 (min 255 (round x :: Int))) :: Word8
      f i j = let (r, g, b) = heatCol6 (copyFast6 hp (s2wx st (stX st + (i2d i + 0.5) * i2d cell6), s2wy st (stY st + (i2d j + 0.5) * i2d cell6)))
              in (b8 r, b8 g, b8 b)
      dw = i2f (gw * cell6)
      dh = i2f (gh * cell6)
  in Translate (f2 (stX st) + dw / 2) (f2 (stY st) + dh / 2) (Scale (i2f cell6) (negate (i2f cell6)) (pixelImage gw gh 1 f))

draw :: Env -> World -> Picture
draw env w = view env
  ( [ draftBg env
    , hudTitle env "Copy cost: at most (W(S u {x}) - W(S)) x log N" "Drag the orange point x or a white point (S)   Click add a point to S   Z remove a point of S   Up/Down number of values N   S save"
    , panelBox (f2 (stX st)) (f2 (stY st)) (f2 (stW st)) (f2 (stH st))
    , wMap w ]
  ++ tangents
  ++ [ drawHullShape st pts cyan 0 ]
  ++ [ drawSite st p panelc "" 13 | p <- pts ]
  ++ [ drawSite st (wNew w) amber "x" 18
     , Color (col linec) (frameTL 1 (f2 (stX st)) (f2 (stY st)) (f2 (stW st)) (f2 (stH st)))
     -- ---- 右の欄
     , pic1 ]
  ++ [ Color (rgbOf (heatCol6 (if q == 0 then 0 else (i2d q + 0.5) * band6))) (rectTL (px + i2f q * 30) y1 30 14) | q <- [0 .. 8 :: Int] ]
  ++ [ note "0" px (y1 + 30) dimc 14, note (fmtN (8 * band6) 0 ++ " or more") (px + 8 * 30 - 6) (y1 + 30) dimc 14
     , penAt px (y1 + 44) pw [ pn "[classical] Anywhere on the segment between 2 points the copy is free (the segment lies in the hull)." ]
     , drawSelfTest env (wTest w) ] )
  where
    st = stage6 env
    pts = wPts w
    hp = hullOf pts
    d = copyCostW pts (wNew w)
    w0 = halfPerim pts
    px = f2 (stX st + stW st) + 24
    pw = envW env - px - 30
    rgbOf (r, g, b) = makeColorI (c8 (f2 r)) (c8 (f2 g)) (c8 (f2 b)) 255
    tangents =                                -- x から凸包への 2 本の接線
      if d > 1e-12
        then let h2 = hullOf (pts ++ [wNew w])
                 m = length h2
             in case [ k | (k, q) <- zip [0 ..] h2, q == wNew w ] of
                  (k : _) -> [ Color (col amber) (lineIn st 3 (w2s st (wNew w)) (w2s st t)) | t <- [at' h2 ((k + 1) `mod` m) (0, 0), at' h2 ((k + m - 1) `mod` m) (0, 0)] ]
                  [] -> []
        else []
    (pic1, y1) = penBlock px 100 pw
      [ pc ("S: " ++ show (length pts) ++ " points (" ++ show (length hp) ++ " hull vertices)") ink 15
      , pc ("W(S) = " ++ fmtN w0 4 ++ "   W(S u {x}) = " ++ fmtN (w0 + d) 4) ink 15
      , pc ("increase = " ++ fmtN d 4) ink 22
      , pc (if d <= 1e-12 then "x is inside the hull -> copying is free" else "x is outside the hull -> (2 orange tangents - hidden edges) / 2") (if d <= 1e-12 then okc else dimc) 14
      , gap
      , pn ("[claimed] price of copying a label with N = " ++ show (wLabN w) ++ " values to x (natural log)")
      , pc ("at most " ++ fmtN (d * log (i2d (wLabN w))) 4) ink 24
      , pc "(an upper bound; sometimes it can be done cheaper)" dimc 14
      , gap
      , pn ("Colour: the increase if you copy to that place. White = 0 (inside the hull). Each line adds " ++ jsNum6 band6 ++ ".") ]

jsNum6 :: Double -> String
jsNum6 v = let s = show v in if take 2 (reverse s) == "0." then reverse (drop 2 (reverse s)) else s

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (MouseButton LeftButton) Down _ pos ->
    let m = toP5 env pos
        k = grabPoint st (wPts w) m 16
    in pure (if grabPoint st [wNew w] m 20 == 0 then w { wGrab = -1 }
             else if k >= 0 then w { wGrab = k }
             else if inStage st m && length (wPts w) < 10 then w { wPts = wPts w ++ [movePoint st m], wGrab = length (wPts w) }
             else w { wGrab = -2 })
  EventMotion pos
    | wGrab w == -1 -> pure w { wNew = movePoint st (toP5 env pos) }
    | wGrab w >= 0 -> pure w { wPts = setAt (wGrab w) (movePoint st (toP5 env pos)) (wPts w) }
  EventKey (MouseButton LeftButton) Up _ _ -> pure w { wGrab = -2 }
  EventKey (SpecialKey KeyUp) Down _ _ -> pure w { wLabN = min 64 (wLabN w + 1) }
  EventKey (SpecialKey KeyDown) Down _ _ -> pure w { wLabN = max 2 (wLabN w - 1) }
  EventKey (Char c) Down _ _
    | c == 'z' || c == 'Z' -> pure (if length (wPts w) > 1 then w { wPts = dropLast (wPts w), wGrab = -2 } else w)
    | c == 's' || c == 'S' -> saveSvg "copy_cost" env (draw env w) >> pure w
  _ -> pure w
  where st = stage6 env

-- ---------- やってみよう ----------
-- 1. x を凸包の中へ動かす。値段は 0 になる。辺の上ではどう？
-- 2. Z で S を 1 点にする。色の等高線は同心円になる（値段 = 距離 × log N、ワイヤーと同じ）
-- 3. S を 2 点にすると等高線は楕円になる。2 点が焦点になっていることをたしかめよう
-- 4. x をずっと遠くへ動かすと、増えた分は「凸包までの距離」とどうちがう？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let sets = [ (pts, hullOf pts, randomPts 6 (500 + s) 2.5) | s <- [1 .. 20], let pts = randomPts (1 + s `mod` 7) (100 + s) 1.5 ]
      ds = [ (pts, hp, q, copyCostW pts q) | (pts, hp, qs) <- sets, q <- qs ]
      worst = maxL (0 : [ abs (copyByIntegral pts q 4096 - d) | (pts, _, q, d) <- ds ])
      worstF = maxL (0 : [ abs (copyFast6 hp q - d) | (_, hp, q, d) <- ds ])
      nonneg = and [ not (d < -1e-12) | (_, _, _, d) <- ds ]
      inside = and [ not (abs (copyCostW pts mid) > 1e-12 || copyFast6 hp mid /= 0)
                   | (pts, hp, _) <- sets, length pts >= 3
                   , let mid = (sumOf (map fst (take 3 pts)) / 3, sumOf (map snd (take 3 pts)) / 3) ]
      sg = [(-1, 0), (1, 0)]
      (c0r, c0g, _) = heatCol6 0
      (c2r, c2g, _) = heatCol6 1.1
  in [ ("増えた分 W(S ∪ {x}) − W(S) = はみ出した分の積分 (1/2)·∫(x·P − h_S(P))₊ dθ（20 個の S × 6 点、4096 方向、誤差 1e-6 未満）", worst < 1e-6)
     , ("接線で求める速い計算 = 凸包を作り直す計算（120 通り、誤差 1e-12 未満）", worstF < 1e-12)
     , ("凸包の中の点（3 点の重心）へのコピーは 0、増えた分はいつも 0 以上", inside && nonneg)
     , ("S が 1 点なら増えた分 = 距離（(0,0) から (3,4) で 5）", copyCostW [(0, 0)] (3, 4) == 5 && copyFast6 [(0, 0)] (3, 4) == 5)
     , ("S が線分 (−1,0)–(1,0)：線分の上は 0、(0,1) では √2 − 1、延長上の (2,0) では 1", copyCostW sg (0.3, 0) == 0 && near (copyCostW sg (0, 1)) (sqrt 2 - 1) 1e-12 && near (copyCostW sg (2, 0)) 1 1e-12)
     , ("色：増えた分 0 は白、正なら白でない", c0r == 247 && c0g == 250 && (c2r /= 247 || c2g /= 250)) ]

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
