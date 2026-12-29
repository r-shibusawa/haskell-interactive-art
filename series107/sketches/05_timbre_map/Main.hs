-- ============================================
-- 05 音色の地図 ─ 「どれくらい似ていないか」だけを聞いて、10 個の合成楽器の地図を作る（多次元尺度構成法 MDS）。
-- 合成の評価者は、立ち上がり（対数）と明るさ（重心、バーク）の 2 つで音を聞きわける、と決めてある（植えつけた答え）。
-- 評価者には方向や軸を聞いていないのに、似ていない度合いの表だけから、2 本の軸の地図がもどってくるかを見る。
-- ← → 評価者の人数　↑↓ 答えのばらつき　N 評価者を入れかえる　P 向きをそろえる／MDS そのまま　クリック 鳴らす　A 自動　R はじめから　Q 音　S 画像を保存
-- ============================================
module Main (main) where

import Art hiding (Path, label, rose)
import qualified Art as A
import Art.Runtime (isTestMode)
import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (SomeException, evaluate, try)
import Control.Monad (forM, forM_, unless, when)
import Control.Monad.ST (runST)
import Data.Bits (setBit, shiftR, testBit, xor, (.&.), (.|.))
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (elemIndex, foldl', sortBy)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Ord (comparing)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

rate, nSmp :: Int
rate = 11025
nSmp = 8192

ins :: [(String, Double, Double, Double)]     -- ★ 合成楽器の設計図：(名前, 立ち上がり 秒, 倍音の弱まり方, 消える速さ 秒（0 = のびる音）)
ins =
  [ ("flute", 0.22, 0.2, 0), ("organ", 0.03, 0.55, 0), ("bowed string", 0.2, 0.68, 0), ("trumpet", 0.07, 0.84, 0), ("plucked string", 0.005, 0.66, 0.3)
  , ("wood block", 0.005, 0.15, 0.15), ("harp", 0.016, 0.5, 0.45), ("steel string", 0.006, 0.9, 0.4), ("voice 'oo'", 0.08, 0.32, 0), ("coarse bow", 0.16, 0.92, 0) ]

insN :: Int -> String
insN i = let (s, _, _, _) = at' ins i ("", 0, 0, 0) in s

raters :: [Int]
raters = [1, 2, 4, 8, 16, 32, 60]

waveOf :: (String, Double, Double, Double) -> Sig
waveOf (_, atk, roll', dec) = U.generate nSmp (\i ->
  let { t = i2d i / i2d rate; e = if t < atk then t / atk else if dec > 0 then exp (negate (t - atk) / dec) else 1 }
  in 0.6 * e * U.foldl' (\q (w, a) -> q + a * sin (w * t)) 0 am / tot)
  where
    am = U.fromList [ (2 * pi * 330 * i2d (k + 1), roll' ^ k) | k <- [0 .. 11 :: Int] ]
    tot = U.sum (U.map snd am)

snds :: V.Vector Sig                          -- 10 個の波
snds = V.fromList (map waveOf ins)

attacks :: [Double]                           -- 波からはかった立ち上がり
attacks = [ attackOf (envRms x (i2d rate) 0.002 0.006) 0.002 | x <- V.toList snds ]

desc :: [Pt]                                  -- 波そのものからはかった 2 つの数（速さ, 明るさ）を、平均 0・標準偏差 1 にそろえたもの
desc = zip (z [ negate (logBase 10 (max 0.002 a)) | a <- attacks ]) (z [ barkOf (centroidOf (powerSpec x (i2d rate))) | x <- V.toList snds ])
  where z c = let { m = meanOf c; s = sqrt (varOf c) } in [ (v - m) / s | v <- c ]

-- nr 人の評価者の、似ていない度合いの表の平均。人によって 2 つの軸の重みが少しちがう
panel :: Int -> Double -> Int -> [[Double]]
panel nr noi seed = [ [ if i == j then 0 else tot U.! ix (min i j) (max i j) | j <- [0 .. n - 1] ] | i <- [0 .. n - 1] ]
  where
    n = length desc
    d = V.fromList desc
    prs = [ (i, j) | i <- [0 .. n - 1], j <- [i + 1 .. n - 1] ]
    ix i j = i * n - i * (i + 1) `div` 2 + j - i - 1
    tot = foldl' (U.zipWith (+)) (U.replicate (length prs) 0) (withSeed (5000 + seed) (replicateR nr one))
    one = do
      w1 <- fmap (\e -> 1 + 0.2 * e) randn
      w2 <- fmap (\e -> 1 + 0.2 * e) randn
      fmap U.fromList (mapM (\(i, j) -> do
        e <- randn
        let ((a, b), (p, q)) = (d V.! i, d V.! j)
        pure (max 0 (sqrt ((w1 * (a - p)) ^ (2 :: Int) + (w2 * (b - q)) ^ (2 :: Int)) + noi * e) / i2d nr)) prs)

data Fit = Fit { dm :: [[Double]], raw :: [Pt], vals :: [Double], al :: [Pt], gap :: !Double }

data World = World
  { com :: !Com, nr :: !Int, noi :: !Double, seed :: !Int, fit :: !Fit, pos :: ![Pt], align :: !Bool, pick :: !Int, tNext :: !Double }

main :: IO ()
main = runSketch (sketch "107-05 Timbre map" (startW com0 0))
  { skBack = col hall
  , skStart = \_ -> printSelfTest selfTest >> evaluate (startW com0 0)
  , skStep = \env dt w -> runW com w (step env (f2d dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "timbre_map" env (scene env w) >> pure w
      k -> runW com w (onEvent env ev k w) }

startW :: Com -> Double -> World
startW c now = let w = renew (World c { cAuto = True } 1 0.6 1 (Fit [] [] [] [] 0) [] True 0 (now + 2.5)) in w { pos = al (fit w) }

renew :: World -> World
renew w = w { fit = Fit t p v a g }
  where { t = panel (nr w) (noi w) (seed w); (p, v) = mdsMap t; (a, g) = procrustes p desc }

mate :: World -> Int                          -- いちばん似ている相手
mate w = argMax [ if i == pick w then -1 / 0 else -v | (i, v) <- ixs (at' (dm (fit w)) (pick w) []) ]

duo :: World -> [Snd]
duo w = [Buf (snds V.! pick w) (i2d rate) 0.6 0, Buf (snds V.! mate w) (i2d rate) 0.6 0.95]

step :: Env -> Double -> World -> (World, [Snd])
step env dt w0 = (w1 { pos = ps }, if go then duo w1 else [])
  where
    now = nowS env
    go = cAuto (com w0) && now > tNext w0
    k = fromMaybe 0 (elemIndex (nr w0) raters)
    w1 | not go = w0
       | k < length raters - 1 = nextP (renew w0 { nr = at' raters (k + 1) 1 })
       | (pick w0 + 1) `mod` 10 == 0 = nextP (renew w0 { nr = 1, seed = seed w0 + 1 })
       | otherwise = nextP w0
    nextP w = w { pick = (pick w + 1) `mod` 10, tNext = now + 2 }
    q = ease dt 0.26
    ps = let r = zipWith (\(x, y) (u, v) -> (x + (u - x) * q, y + (v - y) * q)) (pos w1) (if align w1 then al (fit w1) else raw (fit w1)) in sumOf (map (uncurry (+)) r) `seq` r

area :: Env -> G
area env = G { gx = 60, gy = 104, gw = envW env * 0.58, gh = envH env - 190, gx0 = -2.6, gx1 = 2.6, gy0 = -2.4, gy1 = 2.4 }

spot :: G -> Pt -> (Float, Float)
spot g (a, b) = (gX g a, gY g b)

-- 音色の形：明るい音ほどとがり、立ち上がりがゆっくりなほど、ふちがぼける
shapeAt :: Int -> Float -> Float -> Float -> Bool -> Picture
shapeAt i x y r on = Pictures (
  [ dotA (34 + 10 * k) c x y (2 * r + (6 + 34 * d2f soft) * (1.9 - 0.45 * k)) | k <- [0 .. 3] ]
  ++ [ fanA (if on then 255 else 215) c (x, y) ps, if on then ringAt 255 1.5 ink x y (3 * r) else Blank ])
  where
    (sh, br) = at' desc i (0, 0)
    c = mixCol mist rose (0.5 + br * 0.33)
    soft = clampv (0.5 - sh * 0.5) 0 1
    k' = i2d (7 + i `mod` 4)
    ps = [ (x + q * d2f (cos a), y + q * d2f (sin a)) | j <- [0 .. 120 :: Int], let { a = 2 * pi * i2d j / 120; q = r * d2f (1 + (0.06 + 0.2 * clampv (0.5 + br * 0.4) 0 1) * (abs (cos (k' * a / 2)) ** 3 * 2 - 0.8)) } ]

scene :: Env -> World -> Picture
scene env w = view env (
  [ hallBg env
  , hudTitle env "Timbre map: a map from \"how different?\" alone (MDS)" "LEFT RIGHT raters   UP DOWN spread of the answers   N other raters   P align / raw MDS   click play   A auto   R restart   Q sound   S save"
  , panelBox (gx g) (gy g) (gw g) (gh g), seg 255 1 linec (gX g 0) (gy g) (gX g 0) (gy g + gh g), seg 255 1 linec (gx g) (gY g 0) (gx g + gw g) (gY g 0) ]
  ++ (if align w
        then [ say "faster attack ->" (gx g + gw g - 14) (gY g 0 - 8) dimc 14 R, say "brighter (up)" (gX g 0 + 8) (gy g + 22) dimc 14 L ]
             ++ [ Pictures [linePA 150 1 brass [a, b], ringAt 150 1 brass (fst a) (snd a) 11] | (d, p) <- zip desc (pos w), let { a = spot g d; b = spot g p } ]
        else [ say "An MDS answer has no fixed direction: turn it or flip it, the distances stay" (gx g + 16) (gy g + 24) dimc 14 L ])
  ++ [ dashSeg 170 2 ink ax ay bx by ]
  ++ [ Pictures [shapeAt i x y 15 (i == pick w), say (insN i) x (y + 39) (if i == pick w || i == mt then ink else dimc) 14 C] | (i, p) <- ixs (pos w), let (x, y) = spot g p ]
  -- ---- 右：似ていない度合いの表（明るいほど似ている）
  ++ [ sayFit ("Dissimilarity (synthetic ratings, " ++ show (nr w) ++ (if nr w == 1 then " rater)" else " raters)")) rx (ry - 14) ink 14 L (envW env - rx - 20) ]
  ++ [ roundA 255 (if i == j then hall else mixCol brass (58, 32, 74) (min 1 (v / 4 * 1.1))) 4 (rx + i2f j * cs + 1) (ry + i2f i * cs + 1) (cs - 2) (cs - 2) | (i, row) <- ixs (dm f), (j, v) <- ixs row ]
  ++ [ frameR 2 ink 5 (rx + i2f a * cs) (ry + i2f b * cs) cs cs | (a, b) <- [(mt, pick w), (pick w, mt)] ]
  ++ [ sayFit (insN (pick w) ++ " and " ++ insN mt ++ ": " ++ fmtN (at' (at' (dm f) (pick w) []) mt 0) 2 ++ " (closest pair)") rx y0 ink 14 L (envW env - rx - 20)
     , say ("spread of the answers " ++ fmtN (noi w) 1) rx (y0 + 28) dimc 14 L, say ("misfit to the design " ++ fmtN (gap f) 3) rx (y0 + 57) brass 18 L
     , say "0 = same shape (up to turn, flip, size)" rx (y0 + 79) dimc 14 L, say "Eigenvalues: 2 large ones = a 2-D map" rx (y0 + 108) dimc 14 L ]
  ++ [ roundA 255 (if i < 2 then rose else plum) 3 (rx + i2f i * 40) (y0 + 176 - h) 28 (h + 1) | (i, v) <- ixs (take 6 (vals f)), let h = 54 * d2f (clampv (v / max 1e-9 (at' (vals f) 0 1)) 0 1) ]
  ++ [ sayFit "Brass rings = the design.  Shape: pointed = bright, blurred = slow attack.  All synthetic." (gx g + 16) (gy g + gh g - 14) dimc 14 L (gw g - 32)
     , soundBadge env (com w), autoBadge env (com w), drawSelfTest env ])
  where
    f = fit w
    g = area env
    mt = mate w
    (ax, ay) = spot g (at' (pos w) (pick w) (0, 0))
    (bx, by) = spot g (at' (pos w) mt (0, 0))
    rx = gx g + gw g + 40
    rw = min (envW env - rx - 34) (envH env * 0.42)
    cs = rw / 10
    ry = 128
    y0 = ry + rw + 30

onEvent :: Env -> Event -> Btn -> World -> (World, [Snd])
onEvent env ev k w = case k of
  Ch 'q' -> (w { com = toggleSound c }, [])
  Ch 'a' -> (w { com = c { cAuto = not (cAuto c) } }, [])
  Ch 'r' -> (startW c (nowS env), [])
  ArrL -> (renew manual { nr = at' raters (max 0 (i - 1)) 1 }, [])
  ArrR -> (renew manual { nr = at' raters (min (length raters - 1) (i + 1)) 1 }, [])
  ArrU -> (renew manual { noi = min 2 (noi w + 0.2) }, [])
  ArrD -> (renew manual { noi = max 0 (noi w - 0.2) }, [])
  Ch 'n' -> (renew manual { seed = seed w + 1 }, [])
  Ch 'p' -> (manual { align = not (align w) }, [])
  _ -> case clickOf env ev of
    Just m ->
      let w1 = w { com = firstClick c }
          near' = sortBy (comparing fst) [ (d, j) | (j, p) <- ixs (pos w), let d = dist2 m (spot (area env) p), d < 45 ]
          w2 = case near' of { ((_, j) : _) -> w1 { com = (com w1) { cAuto = False }, pick = j }; _ -> w1 }
      in (w2, duo w2)
    Nothing -> (w, [])
  where
    c = com w
    i = fromMaybe 0 (elemIndex (nr w) raters)
    manual = w { com = c { cAuto = False } }

-- ---------- やってみよう ----------
-- 1. 評価者を 1 人から 60 人まで増やそう。地図と金色の輪は、どこから重なりはじめる？
-- 2. P で「そのまま」にして N を何度か押そう。向きが変わっても、変わらないものは何？
-- 3. ★ ins の「flute（ふえ風）」の立ち上がりを 0.004 にすると、地図のどこへ引っこす？
-- 4. 立ち上がりと明るさのほかに、音色のちがいを決めているものは？（楽器の音色の地図は、グレイが 1977 年に報告している）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("波からはかった立ち上がりは、設計図と 6 ms 以内で一致（10 個）", length attacks == 10 && and [ abs (v - a) < 0.006 | (v, (_, a, _, _)) <- zip attacks ins ])
  , ("ばらつきのない表なら、地図は距離をぴったり再現する", maxOf [ abs (v - distP p q) | (row, p) <- zip d0 pts, (v, q) <- zip row pts ] < 1e-6 && maxOf (concat d0) > 1)
  , ("そのとき、0 でない固有値は 2 つだけ", at' ev 1 0 > 0.5 && abs (at' ev 2 1) < 1e-6 && abs (at' ev 9 1) < 1e-6)
  , ("60 人の地図は設計図とほぼ同じ形（ずれ " ++ fmtN res 3 ++ " < 0.05）で、1 人の地図の平均（" ++ fmtN one 2 ++ "）よりよい", res < 0.05 && one > 2 * res)
  , ("そろえた地図の 2 本の軸は、立ち上がり・明るさと相関 0.95 以上", corrOf (map fst many) (map fst desc) > 0.95 && corrOf (map snd many) (map snd desc) > 0.95)
  , ("10 個のうち 9 個以上で、地図のいちばん近い音は、設計図でも近い 3 つに入る（" ++ show okN ++ " 個）", okN >= 9)
  , ("回転・裏返し・拡大・ずらしだけなら、ずれは 0", snd (procrustes [ (-(0.6 * x - 0.8 * y) * 2 + 3, (0.8 * x + 0.6 * y) * 2 - 1) | (x, y) <- desc ] desc) < 1e-9 && snd (procrustes (drop 3 desc ++ take 3 desc) desc) > 0.1) ]
  where
    d0 = [ [ distP a b | b <- desc ] | a <- desc ]
    (pts, ev) = mdsMap d0
    f n s = procrustes (fst (mdsMap (panel n 0.8 s))) desc
    (many, res) = f 60 3
    one = meanOf [ snd (f 1 s) | s <- [1 .. 6] ]
    order ps i = map snd (sortBy (comparing fst) [ (if i == j then 1e9 else distP p (at' ps i (0, 0)), j) | (j, p) <- ixs ps ])
    okN = length [ () | i <- [0 .. 9], take 1 (order many i) `subset` take 3 (order desc i) ]
    subset a b = all (`elem` b) a

-- ==================================================
-- ここから下は「音の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（夜のホール：なすび色の暗がり、真ちゅう、ばら色、うすい霧の色）
type RGB = (Float, Float, Float)

hall, ink, brass, rose, mist, plum, okc, badc, dimc, panelc, linec :: RGB
hall = (22, 13, 27)                           -- 背景（なすび色の暗がり）
ink = (246, 237, 226)                         -- 文字（オフホワイト）
brass = (224, 180, 100)
rose = (236, 126, 152)
mist = (160, 194, 214)
plum = (150, 104, 172)
okc = (150, 212, 172)
badc = (255, 96, 96)
dimc = (180, 164, 184)
panelc = (36, 23, 43)
linec = (84, 62, 92)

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

lastN :: Int -> [a] -> [a]                    -- うしろの n 個
lastN n xs = drop (length xs - n) xs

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

-- 舞台のあかりのような、まるくやわらかい背景
hallBg :: Env -> Picture
hallBg env = if envW env == 1280 && envH env == 800 then bg1280 else glowBg (envW env) (envH env)

bg1280 :: Picture                             -- ふつうの大きさのときは 1 回だけ作って使いまわす
bg1280 = glowBg 1280 800

glowBg :: Float -> Float -> Picture
glowBg w h = Translate (w / 2) (h * 1.05) (Pictures [ Color (col (tone ((i2d k + 0.5) / 48))) (disc (r1 * i2f (k + 1) / 48)) | k <- [47, 46 .. 0 :: Int] ])
  where r1 = max w h * 0.85
        tone t = if t < 0.5 then mixCol hall (at2 (t * 2)) (0.42 - 0.17 * t * 2) else mixCol hall (62, 32, 66) (0.25 * (2 - 2 * t))
        at2 = mixCol (112, 52, 86) (62, 32, 66)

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

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ sayFit t 30 38 ink 21 L (envW env - 60), sayFit s 30 64 dimc 14 L (envW env - 60) ]

box, panelBox :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の、角のまるいパネル
box x y w h = panelR 6 x y w h
panelBox x y w h = panelR 14 x y w h

panelR :: Float -> Float -> Float -> Float -> Float -> Picture
panelR r x y w h = Pictures [Color (colA 215 panelc) (Polygon ps), Color (col linec) (poly ps)]
  where ps = roundPts r x y w h

roundPts :: Float -> Float -> Float -> Float -> Float -> [(Float, Float)]
roundPts r0 x y w h = [ (cx + r * cos a, cy + r * sin a)
    | (cx, cy, q) <- [(x + w - r, y + h - r, 0), (x + r, y + h - r, 1), (x + r, y + r, 2), (x + w - r, y + r, 3)], k <- [0 .. 5 :: Int], let a = (q + i2f k / 5) * pi / 2 ]
  where r = max 0 (min r0 (min w h / 2))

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

glowDot :: Float -> Float -> Float -> RGB -> Float -> Picture           -- ぼんやり光る点（半径 r、光の強さ a）
glowDot x y r c a = Pictures ([ dotA (a / k) c x y (r * (2 + k * 1.1)) | k <- [3, 2, 1] ] ++ [dotA 255 c x y (2 * r)])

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

-- 上の線 ps（左から右）と、下の線 y = yb のあいだを、上 ya から下 yb への色の変化で塗る（n 段の横じま）
gradFill :: Int -> (Double -> Color) -> Float -> Float -> [(Float, Float)] -> Picture
gradFill n tone ya yb ps = Pictures [ Color (tone ((i2d k + 0.5) / i2d n)) (Pictures (band (ya + dh * i2f k) (ya + dh * i2f (k + 1)))) | k <- [0 .. n - 1] ]
  where
    dh = (yb - ya) / i2f n
    band t b = go Nothing (zip ps (drop 1 ps))
      where
        up v = if v < t then t else if v > b then b else v
        flush run = case run of { Just (x0, x1) -> [Polygon [(x0, t), (x1, t), (x1, b), (x0, b)]]; Nothing -> [] }
        go run [] = flush run
        go run (((x1, y1), (x2, y2)) : r)
          | u1 <= t && u2 <= t = go (case run of { Just (x0, _) -> Just (x0, x2); Nothing -> Just (x1, x2) }) r
          | u1 >= b && u2 >= b = flush run ++ go Nothing r
          | otherwise = flush run ++ Polygon [(x1, u1), (x2, u2), (x2, b), (x1, b)] : go Nothing r
          where { u1 = up y1; u2 = up y2 }

-- 円 (cx, cy, r) の中の、中心から外への色の変化（n 枚の輪）
radial :: Int -> (Double -> Color) -> Float -> Float -> Float -> Picture
radial n tone cx cy r = Translate cx cy (Pictures [ Color (tone ((i2d k + 0.5) / i2d n)) (let w = r / i2f n in ThickCircle (w * (i2f k + 0.5)) w) | k <- [0 .. n - 1] ])

-- ---- 共通のキーと、音の入り切り
data Com = Com { cAuto, cOn, cUsed, cQuit :: !Bool }     -- 自動デモ中か、音が入っているか、音を 1 度でも入れたか

com0 :: Com
com0 = Com True False False False

firstClick :: Com -> Com                      -- 最初のクリックで音が入る
firstClick c = if cUsed c then c else c { cOn = True, cUsed = True }

toggleSound :: Com -> Com
toggleSound c = c { cOn = not (cOn c), cUsed = True }

soundBadge :: Env -> Com -> Picture
soundBadge env c = say (if cOn c then "Sound: on (Q: off)" else if cUsed c then "Sound: off (Q: on)" else "Sound: off (click or Q: on; start with a low volume)") 30 (envH env - 14) (if cOn c then brass else dimc) 14 L

autoBadge :: Env -> Com -> Picture
autoBadge env c = say (if cAuto c then "Auto demo (A: stop)" else "Manual (A: back to auto)") (envW env - 234) (envH env - 14) (if cAuto c then rose else dimc) 14 R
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
-- ---- 信号の道具：高速フーリエ変換（長さは 2 のべき乗）、スペクトル、包絡（音の大きさの輪かく）
type Spec = (Sig, Sig)                        -- (周波数, パワー)、または (ゆれの速さ, 深さ)

fftTab :: V.Vector (Sig, Sig)                 -- 回転の表：k 番目は長さ 2^k 用（使うときに 1 回だけ作られる）
fftTab = V.generate 20 (\k -> let { n = 2 ^ k :: Int; a j = 2 * pi * i2d j / i2d n } in (U.generate (n `div` 2) (cos . a), U.generate (n `div` 2) (negate . sin . a)))

fftRun :: Sig -> Sig -> (Sig, Sig)            -- 実部と虚部 → フーリエ変換の実部と虚部
fftRun re0 im0 = runST (do
  let n = U.length re0
      lg = length (takeWhile (< n) (iterate (* 2) 1))
      (wr, wi) = fftTab V.! lg
      rev i = foldl' (\r b -> if testBit i b then setBit r (lg - 1 - b) else r) 0 [0 .. lg - 1] :: Int
      perm = U.generate n rev
  re <- U.unsafeThaw (U.unsafeBackpermute re0 perm)
  im <- U.unsafeThaw (U.unsafeBackpermute im0 perm)
  let stage !h | h >= n = pure ()
               | otherwise = blocks h (n `div` (2 * h)) 0 >> stage (2 * h)
      blocks !h !sk !i | i >= n = pure ()
                       | otherwise = fly h sk i 0 >> blocks h sk (i + 2 * h)
      fly !h !sk !i !k
        | k >= h = pure ()
        | otherwise = do
            let { !a = i + k; !b = a + h; !q = k * sk; !c = U.unsafeIndex wr q; !s = U.unsafeIndex wi q }
            rb <- M.unsafeRead re b
            ib <- M.unsafeRead im b
            ra <- M.unsafeRead re a
            ia <- M.unsafeRead im a
            let { !xr = rb * c - ib * s; !xi = rb * s + ib * c }
            M.unsafeWrite re b (ra - xr)
            M.unsafeWrite im b (ia - xi)
            M.unsafeWrite re a (ra + xr)
            M.unsafeWrite im a (ia + xi)
            fly h sk i (k + 1)
  stage 1
  (,) <$> U.unsafeFreeze re <*> U.unsafeFreeze im)

powerSpec :: Sig -> Double -> Spec            -- ハン窓をかけたパワースペクトル
powerSpec x fs = (U.generate h (\i -> i2d i * fs / i2d n), U.generate h (\i -> if i == 0 then 0 else (re U.! i) ^ (2 :: Int) + (im U.! i) ^ (2 :: Int)))
  where
    l = U.length x
    n = until (>= l) (* 2) 1
    h = n `div` 2
    (re, im) = fftRun (U.generate n (\i -> if i < l then U.unsafeIndex x i * (0.5 - 0.5 * cos (2 * pi * i2d i / i2d l)) else 0)) (U.replicate n 0)

centroidOf :: Spec -> Double                  -- 重心 [Hz]（パワーで重みづけた平均の周波数）
centroidOf (f, p) = let b = U.sum p in if b > 0 then U.sum (U.zipWith (*) f p) / b else 0

envRms :: Sig -> Double -> Double -> Double -> Sig    -- hop 秒ごとの、長さ win 秒の窓の実効値
envRms x fs hop win = U.fromList (map one [0, h .. n - 1])
  where
    n = U.length x
    h = max 1 (jsRound (hop * fs))
    w = jsRound (win * fs)
    one c = let { e = min n (c + w `div` 2); i0 = max 0 (e - w); s = U.slice i0 (e - i0) x } in sqrt (U.foldl' (\q v -> q + v * v) 0 s / i2d (max 1 (e - i0)))

attackOf :: Sig -> Double -> Double           -- 立ち上がり [秒]：最大の 10 % → 90 % の時間 ÷ 0.8（まっすぐな立ち上がりなら全体の時間）
attackOf env hop = if mx > 0 then (tAt 0.9 - tAt 0.1) / 0.8 else 0
  where
    mx = if U.null env then 0 else U.maximum env
    tAt q = case U.findIndex (>= q * mx) env of
      Just i | i > 0 -> let { a = env U.! (i - 1); b = env U.! i } in (i2d (i - 1) + (q * mx - a) / (b - a)) * hop
      _ -> 0

envHilbert :: Sig -> Sig                      -- 包絡：負の周波数を消した信号の大きさ（長さは 2 のべき乗）
envHilbert x = U.zipWith (\a b -> sqrt (a * a + b * b) / i2d n) re2 im2
  where
    n = U.length x
    (re, im) = fftRun x (U.replicate n 0)
    g i = if i == 0 || i == n `div` 2 then 1 else if i < n `div` 2 then 2 else 0 :: Double
    (re2, im2) = fftRun (U.imap (\i v -> g i * v) re) (U.imap (\i v -> negate (g i * v)) im)

modSpec :: Sig -> Double -> Spec              -- 包絡のゆれ：ゆれの速さ f [回/秒] ごとの深さ m（1 = 完全に消えるまでゆれる）
modSpec env fs
  | not (a > 0) = (U.singleton 0, U.singleton 0)
  | otherwise = (U.generate k (\i -> i2d i * fs / i2d n), U.generate k (\i -> if i < 2 then 0 else 2 * sqrt ((re U.! i) ^ (2 :: Int) + (im U.! i) ^ (2 :: Int)) / i2d n))
  where
    n = U.length env
    a = U.sum env / i2d (max 1 n)
    k = min (n `div` 2) (ceiling (300 * i2d n / fs))
    (re, im) = fftRun (U.imap (\i v -> (v / a - 1) * (1 - cos (2 * pi * i2d i / i2d n))) env) (U.replicate n 0)

hillAt :: Double -> Double -> Double          -- f = f0 で 1 になる山（この教材で決めた形）
hillAt f f0 = if f > 0 then 2 / (f / f0 + f0 / f) else 0

modFeel :: Spec -> Double -> Double -> Double -- f0 = 4 → ゆらぎ、70 → ざらつき（1.5 はハン窓のぶん）。fMax より速いゆれは数えない
modFeel (f, m) f0 fMax = sqrt (U.sum (U.zipWith (\fi mi -> if fi <= fMax then (mi * hillAt fi f0) ^ (2 :: Int) / 1.5 else 0) f m))
-- ---- 耳の物差し（バーク）と、とても簡略化した大きさの模型（規格の測定器ではない）
barkOf :: Double -> Double                    -- 周波数 [Hz] → バーク（よく使われる近似式）
barkOf f = 13 * atan (0.00076 * f) + 3.5 * atan ((f / 7500) ^ (2 :: Int))

sharpG :: Double -> Double                    -- 高い所にかける重み g(z) ★
sharpG z = if z <= 15.8 then 1 else 0.15 * exp (0.42 * (z - 15.8)) + 0.85

barkBands :: Sig -> Sig -> Sig                -- 成分（周波数、パワー）→ 1 バークごと 24 本の「感じる大きさ」N' = パワー^0.23
barkBands fr pw = U.map (\v -> if v > mx * 1e-6 then v ** 0.23 else 0) e      -- いちばん強い帯より 60 dB 以上弱い帯は 0 とみなす
  where
    e = U.accum (+) (U.replicate 24 0) [ (z, p) | (f, p) <- zip (U.toList fr) (U.toList pw), let z = floorI (barkOf f), z >= 0 && z < 24 ]
    mx = U.maximum e

sharpRaw :: Sig -> Double                     -- 重みつきの重心 [バーク]
sharpRaw nb = if b > 0 then U.sum (U.imap (\i v -> let z = i2d i + 0.5 in v * sharpG z * z) nb) / b else 0
  where b = U.sum nb

sharpnessOf :: Sig -> Double                  -- 1/8.5：1 kHz の帯（920〜1080 Hz ≒ 8〜9 バーク）の雑音がちょうど 1 になる係数
sharpnessOf nb = sharpRaw nb / 8.5
-- ---- 行列の道具：ヤコビ法（対称行列の固有値・固有ベクトル）と、古典的な多次元尺度構成法
type Pt = (Double, Double)

distP :: Pt -> Pt -> Double
distP (a, b) (c, d) = sqrt ((a - c) * (a - c) + (b - d) * (b - d))

jacobiEig :: [[Double]] -> [(Double, [Double])]     -- 固有値と固有ベクトル（大きい順。向きは |成分| 最大のものが正）
jacobiEig m0 = sortBy (\x y -> compare (fst y) (fst x)) [ (val, fixSign vec) | (val, vec) <- eig ]
  where
    n = length m0
    fixSign v = if at' v (argMax (map abs v)) 0 < 0 then map negate v else v
    eig = runST (do
      a <- U.thaw (U.fromList (concat m0))
      v <- U.thaw (U.generate (n * n) (\k -> if k `div` n == k `mod` n then 1 else 0))
      let rot m i j c s = do { x <- M.read m i; y <- M.read m j; M.write m i (c * x - s * y); M.write m j (s * x + c * y) }
          sweep k = do
            off <- fmap sumOf (sequence [ fmap (\x -> x * x) (M.read a (i * n + j)) | i <- [0 .. n - 1], j <- [i + 1 .. n - 1] ])
            unless (k >= (60 :: Int) || off < 1e-22) (do
              forM_ [ (p, q) | p <- [0 .. n - 1], q <- [p + 1 .. n - 1] ] (\(p, q) -> do
                apq <- M.read a (p * n + q)
                unless (abs apq < 1e-300) (do
                  aqq <- M.read a (q * n + q)
                  app <- M.read a (p * n + p)
                  let th = (aqq - app) / (2 * apq)
                      t = (if th >= 0 then 1 else -1) / (abs th + sqrt (th * th + 1))
                      c = 1 / sqrt (t * t + 1)
                      s = t * c
                  forM_ [0 .. n - 1] (\i -> rot a (i * n + p) (i * n + q) c s)
                  forM_ [0 .. n - 1] (\i -> rot a (p * n + i) (q * n + i) c s)
                  forM_ [0 .. n - 1] (\i -> rot v (i * n + p) (i * n + q) c s)))
              sweep (k + 1))
      sweep 0
      forM [0 .. n - 1] (\i -> (,) <$> M.read a (i * n + i) <*> mapM (\r -> M.read v (r * n + i)) [0 .. n - 1]))

mdsMap :: [[Double]] -> ([Pt], [Double])      -- 距離の表 → 2 次元の地図と固有値（二重中心化して固有ベクトルを取り出す）
mdsMap dm = (zip (axis 0) (axis 1), map fst e)
  where
    d2 = map (map (\v -> v * v)) dm
    rm = map meanOf d2
    gm = meanOf rm
    e = jacobiEig [ [ -0.5 * (v - ri - rj + gm) | (v, rj) <- zip r rm ] | (r, ri) <- zip d2 rm ]
    axis k = case drop k e of { ((val, vec) : _) -> map (* sqrt (max 0 val)) vec; _ -> map (const 0) dm }

procrustes :: [Pt] -> [Pt] -> ([Pt], Double)  -- src を回転・裏返し・ずらし・拡大して dst に重ねる →（重ねた点, ずれ：0 = ぴったり）
procrustes src dst = ([ (cxd + k * (co * (fl * x) - si * y), cyd + k * (si * (fl * x) + co * y)) | (x, y) <- sa ], if dd > 0 then 1 - (r * r) / (ss * dd) else 1)
  where
    cen p = (meanOf (map fst p), meanOf (map snd p))
    (cxs, cys) = cen src
    (cxd, cyd) = cen dst
    sa = [ (x - cxs, y - cys) | (x, y) <- src ]
    da = [ (x - cxd, y - cyd) | (x, y) <- dst ]
    ss = sumOf [ x * x + y * y | (x, y) <- sa ]
    dd = sumOf [ x * x + y * y | (x, y) <- da ]
    try' f = let { a = sumOf [ f * x * u + y * v | ((x, y), (u, v)) <- zip sa da ]; b = sumOf [ f * x * v - y * u | ((x, y), (u, v)) <- zip sa da ] } in (sqrt (a * a + b * b), f, atan2 b a)
    (r1, f1, t1) = try' 1
    (r2, f2, t2) = try' (-1)
    (r, fl, th) = if r2 > r1 then (r2, f2, t2) else (r1, f1, t1)
    k = if ss > 0 then r / ss else 0
    (co, si) = (cos th, sin th)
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
-- ---- 音の道具：波を計算して、一時フォルダーの WAV に書いてから鳴らす（Art.Sound の再生コマンドを使う）。全体の音量は小さめ
-- Buf 波・標本化周波数・音量・何秒後か　　Tone 成分・何秒後か・長さ・立ち上がり・音量
-- Bank 成分・いまの時刻・長さ・音量：鳴りつづける音の 1 かけら（かけらを順に鳴らす）　　Loop 波・標本化周波数・いまの時刻・長さ・音量：くり返す波の 1 かけら
data Snd = Buf Sig Double Double Double
         | Tone [(Double, Double)] Double Double Double Double
         | Bank [(Double, Double)] Double Double Double
         | Loop Sig Double Double Double Double

master :: Double                              -- ★ 全体の音量（0.1 以下にしておく）
master = 0.08

fadeC :: Double                               -- 鳴りつづける音のかけらの、はじめと終わりの、なめらかな部分 [秒]
fadeC = 0.06

sndCount :: IORef Int                         -- WAV は 48 個を順番に使いまわす（ファイルがふえつづけないように）
sndCount = unsafePerformIO (newIORef 0)
{-# NOINLINE sndCount #-}

-- 音が入っているときだけ鳴らす（自動テスト中は何もしない）。1 回に渡された音は、時刻のずれもふくめて 1 つの波にまぜてから鳴らす
playAll :: Com -> [Snd] -> IO ()
playAll c ss = unless (isTestMode || not (cOn c) || null ss) (playMix ss)

wakeSound :: Com -> Com -> IO ()              -- 音が入ったとき：無音を 1 つ鳴らして、一時フォルダーを用意する
wakeSound a b = when (cOn b && not (cOn a)) (playTone 22050 0 0.01 Sine)

runW :: (w -> Com) -> w -> (w, [Snd]) -> IO w  -- 新しい世界と、鳴らす音の一覧を受け取って、音を鳴らす
runW com old (w, ss) = w `seq` (wakeSound (com old) (com w) >> playAll (com w) ss >> pure w)

playMix :: [Snd] -> IO ()
playMix ss = do
  k <- atomicModifyIORef' sndCount (\n -> ((n + 1) `mod` 48, n + 1))
  tmp <- fmap (fromMaybe "/tmp") (lookupEnv "TMPDIR")
  -- playTone は「波形_周波数_音量_長さ.wav」があればそれを鳴らすので、同じ名前で自分の波を置く。
  -- 22050 Hz の正弦波は 22050 Hz の標本化では無音なので、置けなかったときも変な音は出ない
  let vk = i2f k / 100
      q v = show (round (v * 100 :: Float) :: Int)
      path = tmp ++ "/haskell-art-sound/Sine_" ++ q 22050 ++ "_" ++ q vk ++ "_" ++ q 0.01 ++ ".wav"
      put n = do                              -- 一時フォルダーがまだないときは、少し待ってやりなおす
        r <- try (BL.writeFile path (BB.toLazyByteString (mixWav ss))) :: IO (Either SomeException ())
        case r of { Left _ | n > (0 :: Int) -> threadDelay 60000 >> put (n - 1); _ -> pure () }
  _ <- forkIO (put 5 >> playTone 22050 vk 0.01 Sine)
  pure ()

mixWav :: [Snd] -> BB.Builder                 -- まぜる（標本化周波数は、はじめの音のものにそろえる。ちがうときは近い点を使う）
mixWav ss = case map render ss of
  [] -> mempty
  rs@((_, fs, _, _) : _) ->
    let ones = [ (U.length x, x, r / fs, vol, floorI (late * fs)) | (x, r, vol, late) <- rs ]
        n = foldl' max 0 [ d + floorI (i2d l / st) | (l, _, st, _, d) <- ones ]
        get l x st i = let j = if st == 1 then i else floorI (i2d i * st) in if j >= 0 && j < l then U.unsafeIndex x j else 0
        y = U.generate n (\i -> sumOf [ vol * get l x st (i - d) | (l, x, st, vol, d) <- ones ])
        top = U.foldl' (\a v -> max a (abs v)) 1.2 y     -- 大きくなりすぎるときは、割れないように全体を小さくする
    in wavOf (U.map (* (1.2 / top)) y) fs

render :: Snd -> (Sig, Double, Double, Double)   -- (波, 標本化周波数, 音量, 何秒後か)
render s = case s of
  Buf x fs vol late -> (x, fs, min 0.8 vol, late)
  Tone ps late dur atk vol ->                 -- atk 秒で立ち上がり、ゆっくり半分へ、最後は 0 へ
    let n = floorI (22050 * (dur * 1.4 + 0.1))
        tot = sumOf (map snd ps)
        t1 = max atk (dur * 0.8)
        body t = if t < atk then t / atk else 0.5 + 0.5 * exp ((atk - t) / (dur * 0.3))
        env t = if t < t1 then body t else body t1 * exp ((t1 - t) / (dur * 0.06 + 0.01))
        qs = U.fromList [ (2 * pi * f / 22050, a / tot) | (f, a) <- ps, f <= 9000 ]
    in (U.generate n (\i -> env (i2d i / 22050) * mixAt qs (i2d i)), 22050, if tot > 0 then min 0.6 vol else 0, late)
  Bank ps now len vol ->
    let n = floorI (22050 * (len + fadeC))
        tot = sumOf (map snd ps)
        qs = U.fromList [ (2 * pi * f / 22050, a / tot) | (f, a) <- ps, f <= 9000 ]
        i0 = i2d (floorI (now * 22050))       -- 時刻にそろえた位相なので、うなりの続きが次のかけらにつながる
    in (U.generate n (\i -> seam n 22050 i * mixAt qs (i0 + i2d i)), 22050, if tot > 0 then min 0.6 vol else 0, 0)
  Loop x fs now len vol ->
    let { n = floorI (fs * (len + fadeC)); m = max 1 (U.length x); i0 = floorI (now * fs) } in (U.generate n (\i -> if U.null x then 0 else seam n fs i * x U.! ((i0 + i) `mod` m)), fs, min 0.8 vol, 0)
  where
    mixAt qs i = U.foldl' (\q (w, a) -> q + a * sin (w * i)) 0 qs
    seam n fs i = clampv (min (i2d i) (i2d (n - 1 - i)) / (fadeC * fs)) 0 1

wavOf :: Sig -> Double -> BB.Builder          -- 16 ビット・モノラルの WAV
wavOf x fs = mconcat
  [ BB.string7 "RIFF", w32 (36 + bytes), BB.string7 "WAVEfmt ", w32 16, BB.word16LE 1, BB.word16LE 1, w32 rate, w32 (rate * 2), BB.word16LE 2, BB.word16LE 16
  , BB.string7 "data", w32 bytes, U.foldr (\v r -> BB.int16LE (fromIntegral (jsRound (32000 * soft (v * master)))) <> r) mempty x ]
  where
    rate = floorI fs
    bytes = 2 * U.length x
    w32 = BB.word32LE . fromIntegral
    soft v = clampv v (-0.1) 0.1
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
drawSelfTest env = say (selfTestLine selfTest) (envW env - 24) (envH env - 14) (if all snd selfTest then okc else badc) 14 R
