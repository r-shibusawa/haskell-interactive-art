-- ============================================
-- 05 気分はうつる ─ 町の灯りが、つながった近所の灯りの気分に、少しずつ引かれていく。みんなは最後にどんな気分になる？
--   規則 1「差の合計」 dx_i/dt = (c/4) Σ (x_j − x_i)　　規則 2「近所の平均」 dx_i/dt = c (近所の平均 − x_i)　　規則 3 = 規則 1 + 1 つだけ、ゆずらない灯り
-- 1〜3 規則　マウスを押す 灯りの気分をかえる　← → うつりやすさ　N 別の町　スペース 気分をまき直す　A 自動　R 最初から　S 保存
-- （ルンゲ–クッタ法 RK4、1 歩 0.025。自己テストは 0.05。この教材で決めた模型。本物のつながりでは、うつったのか、もともと似ていたのかを見分けにくい）
-- ============================================
module Main (main) where

import Art hiding (Path, label)
import qualified Art as A
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl', sortBy)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Ord (comparing)
import qualified Data.Set as Set
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

lampsN :: Int                                 -- ★ 灯りの数
lampsN = 26

dtTest :: Double                              -- 計算の 1 歩（自己テスト用。画面ではその半分の 0.025）
dtTest = 0.05

type Vec = U.Vector Double

data Town = Town { tPos :: V.Vector (Double, Double), tAdj :: V.Vector (U.Vector Bool), tNb :: V.Vector (U.Vector Int) }    -- 場所、つながり、つながっている相手

data World = World
  { autoOn :: !Bool, town :: Town, xs :: !Vec, rule, seed :: !Int, rate, clock, acc, goal :: !Double, ticks :: !Int
  , logs :: [(Double, Vec)] }                 -- 記録（新しい順。時間 0.1 ごと）

main :: IO ()
main = runSketch (sketch "109-05 Moods spread" startW)
  { skBack = col night
  , skStart = \_ -> printSelfTest selfTest >> pure startW
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = \env w -> view env (duskBg env : draw env w)
  , skEvent = event }

startW :: World
startW = scatter (World True (makeTown 1) U.empty 0 1 1 0 0 0 0 [])

-- 近い灯りどうしをつなぐ。はじめに全部がつながるように木を作り、近い組を足す
makeTown :: Int -> Town
makeTown s = Town (V.fromList p) adj (V.map (U.findIndices id) adj)
  where
    n = lampsN
    (p, hubs) = withSeed (s * 131 + 7) (do { q <- place (5000 :: Int) []; h <- replicateR (n - 1) (fmap (< 0.3) rnd); pure (q, h) })
    place k o
      | length o >= n = pure (reverse o)
      | otherwise = do
          q <- (,) <$> rnd <*> rnd
          place (k - 1) (if k <= 0 || all (\r -> dist r q > 0.155) o then q : o else o)
    dist (a, b) (c, d) = sqrt (((a - c) * 1.3) ^ (2 :: Int) + (b - d) ^ (2 :: Int))
    d i j = dist (at' p i (0, 0)) (at' p j (0, 0))
    tree = [ (i, foldl' (\b j -> if d i j < d i b then j else b) 0 [1 .. i - 1]) | i <- [1 .. n - 1] ]
    links = Set.fromList (concat [ [(i, j), (j, i)] | (i, j) <- tree ++ [ (i, j) | i <- [0 .. n - 1], j <- [i + 1 .. n - 1], d i j < 0.28 ] ++ [ (0, j) | (j, True) <- zip [1 ..] hubs ] ])    -- 灯り 0 は知り合いが多い
    adj = V.generate n (\i -> U.generate n (\j -> Set.member (i, j) links))

degs :: Town -> Vec                           -- つながりの数
degs = U.fromList . map (i2d . U.length) . V.toList . tNb

rhs :: Town -> Int -> Double -> Vec -> Vec    -- 規則 0〜2 の、気分の変わる速さ
rhs t r c x = U.imap one x
  where one i v | r == 2 && i == 0 = 0
                | r == 1 = c * s / i2d (U.length nb)
                | otherwise = 0.25 * c * s
          where nb = tNb t V.! i
                s = U.foldl' (\q j -> q + (x U.! j - v)) 0 nb

rk4 :: Town -> Int -> Double -> Double -> Vec -> Vec    -- ルンゲ–クッタ法の 1 歩 h
rk4 t r c h x = U.zipWith (\v s -> v + h / 6 * s) x (U.zipWith4 (\p q u v -> p + 2 * q + 2 * u + v) a b d e)
  where a = rhs t r c x
        b = rhs t r c (go (h / 2) a)
        d = rhs t r c (go (h / 2) b)
        e = rhs t r c (go h d)
        go k = U.zipWith (\v s -> v + k * s) x

meanV, varV :: Vec -> Double
meanV = meanOf . U.toList
varV = varOf . U.toList

wmean :: Vec -> Vec -> Double                 -- 重みつきの平均
wmean x w = U.sum (U.zipWith (*) x w) / U.sum w

goalOf :: Town -> Vec -> Int -> Double        -- 行き先の予言
goalOf t x r = case r of { 0 -> meanV x; 1 -> wmean x (degs t); _ -> U.head x }

firstMood :: Town -> Int -> Vec               -- 左の町は沈みがち、右の町は明るめ。知り合いの多い灯り 0 は明るい
firstMood t s = U.fromList (0.95 : drop 1 (withSeed (s * 17 + 3) (mapM (\(a, _) -> fmap (\z -> clampv ((a - 0.55) * 1.6 + 0.45 * z) (-1) 1) randn) (V.toList (tPos t)))))

scatter :: World -> World                     -- 気分をまき直す
scatter w = w { xs = x, clock = 0, ticks = 0, logs = [], goal = goalOf (town w) x (rule w) }
  where x = firstMood (town w) (seed w)

step :: Double -> World -> World
step dt w0 = if autoOn w1 && clock w1 > 22 then next w1 else w1
  where
    w1 = go w0 { acc = acc w0 + dt }
    next w = scatter w { rule = (rule w + 1) `mod` 3 }
    go w | acc w < 1 / 60 = w
         | clock w < 40 = let { x = rk4 (town w) (rule w) (rate w) (dtTest / 2) (xs w); k = ticks w + 1; c = clock w + dtTest / 2 }
                          in go w { acc = acc w - 1 / 60, xs = x, ticks = k, clock = c, logs = if k `mod` 4 == 0 then (c, x) : logs w else logs w }
         | autoOn w = go (next w { acc = acc w - 1 / 60 })
         | otherwise = go w { acc = acc w - 1 / 60 }

posOf :: Env -> (Double, Double) -> (Float, Float)
posOf env (a, b) = (60 + d2f a * (envW env * 0.6 - 80), 134 + d2f b * (envH env - 278))

draw :: Env -> World -> [Picture]
draw env w =
  [ hudTitle env "Moods spread: where does everybody end up?"
      ("1-3 rule (" ++ at' ["pulled by the sum of differences", "pulled by the mean of the neighbours", "one lamp never gives in"] r "" ++ ")   press the mouse: change a lamp   LEFT RIGHT ease of spreading " ++ fmtN (rate w) 1 ++ "   N other town   SPACE new moods   A auto   R restart   S save")
  , Pictures [ linePA (110 + 120 * d2f pull) 1.5 (mixCol linec cream pull) [pos i, pos j] | i <- [0 .. lampsN - 1], j <- U.toList (tNb (town w) V.! i), j > i, let pull = min 1 (abs (x U.! i - x U.! j)) ]
  , Pictures [ Pictures [lampCritter px py s v (v * 0.5) (secs env * 0.6 + i2d i), if r == 2 && i == 0 then Pictures [ringAt 3 coral px py (s * 1.7), note "never gives in" px (py - s - 4) coral 14 C] else Blank]
             | i <- [0 .. lampsN - 1], let { (px, py) = pos i; s = 24 + 6.4 * sqrt (d2f (d U.! i)); v = x U.! i } ]
  -- ---- 右：時間の記録
  , plotAxes g "time" "mood of every lamp" tk [-1, 0, 1]
  , Pictures [ linePA 120 1.2 (moodCol (firstOf i)) [ (gX g t, gY g (v U.! i)) | (t, v) <- old ] | i <- [0 .. lampsN - 1] ]
  , drawCurve g [ (t, meanV v) | (t, v) <- old ] cream 3.5, if r == 1 then drawCurve g [ (t, wmean v d) | (t, v) <- old ] coral 3 else Blank
  , dashSeg 1.5 amberc (gx g) (gY g (goal w)) (gx g + gw g) (gY g (goal w))
  , legend (x0 + 20) (y - 4) ([(cream, "plain mean  " ++ fmtN (meanV x) 2), (amberc, "predicted goal (dashed)  " ++ fmtN (goal w) 2)] ++ [ (coral, "mean weighted by links  " ++ fmtN (wmean x d) 2) | r == 1 ])
  , noteFit (at' ["The plain mean never changes (equal pulls)", "Lamps with many links weigh more in the goal", "All come close to the lamp that never gives in"] r "") (x0 + 20) yy amberc 14 L (envW env - x0 - 34)
  , plotAxes h "time" "spread of moods (variance, start = 1, log)" tk [], note "1" (gx h - 5) (gy h + 5) dimc 14 R, note "0.01" (gx h - 5) (gY h (-2) + 5) dimc 14 R
  , drawCurve h [ (t, logBase 10 (max 1e-6 (varV v / max 1e-9 v0))) | (t, v) <- old ] lilac 3
  , note ("large lamp = many links. Amber pleasant, sky unpleasant.  variance now " ++ fmtN (varV x) 3) 44 (envH env - 58) dimc 14 L
  , note "Is the mean kept? It depends on who pulls whom, and with what weight" 44 (envH env - 36) dimc 14 L
  , autoBadge env (autoOn w), drawSelfTest env ]
  where
    (x, r, d) = (xs w, rule w, degs (town w))
    pos i = posOf env (tPos (town w) V.! i)
    x0 = envW env * 0.6 + 60
    g = G (x0 + 20) 130 (envW env - x0 - 60) (envH env * 0.36) 0 (max 12 (clock w)) (-1) 1
    tk = filter (<= gx1 g) [0, 5, 10, 15, 20, 30, 40]
    old = thin (reverse (logs w))
    firstOf i = case old of { ((_, v) : _) -> v U.! i; _ -> 0 }
    thin ps = [ p | (k, p) <- ixs ps, k < 20 || k `mod` 3 == 0 || k == length ps - 1 ]      -- 折れ線の点を、見た目が変わらない程度に間引く
    y = gy g + gh g + 62
    yy = y + 74
    h = G (x0 + 50) (yy + 38) (envW env - x0 - 90) (max 60 (envH env - yy - 38 - 90)) 0 (gx1 g) (-4) 0
    v0 = case old of { ((_, v) : _) -> varV v; _ -> 1 }

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Ch 's' -> saveSvg "contagion" env (view env (duskBg env : draw env w)) >> pure w
  Ch 'a' -> pure w { autoOn = not (autoOn w) }
  Ch 'r' -> pure startW
  Ch c | c >= '1' && c <= '3' -> pure (scatter w { rule = fromEnum c - 49, autoOn = False })
  ArrL -> pure w { rate = max 0.2 (rate w - 0.2) }
  ArrR -> pure w { rate = min 4 (rate w + 0.2) }
  Ch 'n' -> pure (scatter w { seed = seed w + 1, town = makeTown (seed w + 1) })
  Spc -> pure (scatter w)
  _ | Just p <- clickOf env ev
    , (i : _) <- [ i | (i, q) <- ixs (V.toList (tPos (town w))), dist2 (posOf env q) p < 26 ]
    , let x = xs w U.// [(i, if xs w U.! i > 0 then -1 else 1)] -> pure w { xs = x, logs = [], clock = 0, ticks = 0, goal = goalOf (town w) x (rule w), autoOn = False }
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 規則 1 と 2 で、行き先（点線）はどうちがう？　知り合いの多い、いちばん大きな灯りの気分を押してかえてみよう
-- 2. 規則 3 で、うつりやすさを変えると、行き先は変わる？　着くまでの時間は？
-- 3. ★ makeTown の 0.28 を小さくして、つながりをへらそう。ばらつきの消え方は？
-- 4. 「気分がうつった」のか「もともと似た人がつながっていた」のか、記録だけから見分けられる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("つながりは左右対称で、つながりの数はばらばら", and [ (tAdj t V.! i) U.! j == (tAdj t V.! j) U.! i | i <- [0 .. n - 1], j <- [0 .. n - 1] ] && U.maximum d > U.minimum d + 2)
  , ("差の合計の規則では、ふつうの平均が保たれる", near (meanV (last' a)) (meanV x) 1e-10 && abs (meanV x) > 0.005)
  , ("ばらつき（分散）は、へりつづける", and (zipWith (\p q -> q <= p + 1e-15) va (drop 1 va)) && varV (last' a) < 0.2 * varV x)
  , ("近所の平均の規則では、保たれるのは「つながりの数で重みをつけた平均」。ふつうの平均はずれる", near (wmean b d) (wmean x d) 1e-10 && abs (meanV b - meanV x) > 0.03)
  , ("ゆずらない灯りが 1 つあると、みんなの平均はその気分に行きつく", abs (meanV c - U.head x) < 0.01 && U.head c == U.head x && abs (meanV x - U.head x) > 0.5)
  , ("ばらつきが消える速さは、つながりの行列の 2 番目に小さい固有値で決まる（e^(−2λt)）", near (at' es (n - 1) 9) 0 1e-9 && l2 > 0.01 && abs (varV y2 / varV y1 / exp (-2 * l2 * 5) - 1) < 0.03)
  , ("全員の気分を同じだけずらすと、結果も同じだけずれる", U.and (U.zipWith (\p q -> near p (q + 0.3) 1e-12) (rk4 t 0 1 dtTest (U.map (+ 0.3) x)) (rk4 t 0 1 dtTest x))) ]
  where
    n = lampsN
    t = makeTown 1
    x = firstMood t 1
    d = degs t
    run r k = foldl' (\y _ -> rk4 t r 1 dtTest y) x [1 .. k :: Int]
    a = take 401 (iterate (rk4 t 0 1 dtTest) x)
    last' = foldl' (\_ v -> v) x
    va = map varV a
    b = run 1 400
    c = run 2 4000
    es = map fst (eigSym [ [ 0.25 * (if i == j then d U.! i else if (tAdj t V.! i) U.! j then -1 else 0) | j <- [0 .. n - 1] ] | i <- [0 .. n - 1] ])
    l2 = at' es (n - 2) 0
    y1 = run 0 1500
    y2 = run 0 1600

-- ==================================================
-- ここから下は「感情の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（夕暮れと灯り：すみれ色の空、こはく・さんご・うすい空色）
type RGB = (Float, Float, Float)

night, dusk, cream, amberc, coral, skyc, lilac, okc, badc, dimc, panelc, linec, paperc, plumc :: RGB
night = (30, 24, 54)                          -- 背景の上
dusk = (74, 48, 92)                           -- 背景の下
cream = (250, 241, 228)                       -- 文字
amberc = (255, 192, 96)
coral = (255, 134, 116)
skyc = (150, 204, 242)
lilac = (190, 160, 232)
okc = (150, 224, 180)
badc = (255, 110, 110)
dimc = (196, 184, 210)
panelc = (44, 35, 72)
linec = (100, 86, 130)
paperc = (250, 244, 232)                      -- 紙の札と、その上の文字
plumc = (60, 40, 80)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColor (c1 r) (c1 g) (c1 b) (c1 a)
  where c1 v = if isNaN v then 0 else max 0 (min 1 (v / 255))

mixCol :: RGB -> RGB -> Double -> RGB         -- 2 つの色のあいだ
mixCol (a, b, c) (d, e, f) t = (m a d, m b e, m c f)
  where m p q = p + (q - p) * d2f (clampv t 0 1)

clampv :: Double -> Double -> Double -> Double   -- はさむ（NaN なら a に戻す）
clampv v a b = if isNaN v || v < a then a else if v > b then b else v

sumOf :: [Double] -> Double                   -- 左から順に足す
sumOf = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

d2f :: Double -> Float                        -- 描くときの Float（NaN と ∞ は 0）
d2f v = if isFin v then realToFrac v else 0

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

maxOf :: [Double] -> Double                   -- 最大（空なら 0）
maxOf xs = case xs of { [] -> 0; (y : ys) -> foldl' max y ys }

orderBy :: Ord b => (a -> b) -> [a] -> [a]    -- 小さい順（同じ値なら、もとの順）
orderBy f = sortBy (comparing f)

fmtN :: Double -> Int -> String               -- 小数 d 桁で書く（負の数の記号は −）
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "−" else "") ++ digits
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

clickOf :: Env -> Event -> Maybe (Float, Float)   -- 左ボタンを押した位置（p5.js の mouseX, mouseY）
clickOf env ev = case ev of
  EventKey (MouseButton LeftButton) Down _ (mx, my) -> Just (mx + envW env / 2, envH env / 2 - my)
  _ -> Nothing

dragOf :: Env -> Event -> Maybe (Float, Float)    -- 左ボタンを押した、または押したまま動かした位置
dragOf env ev = case ev of
  EventMotion (mx, my) | envDown env -> Just (mx + envW env / 2, envH env / 2 - my)
  _ -> clickOf env ev

frameDt :: Float -> Double                    -- 1 コマの時間 [秒]（長くても 0.05）
frameDt dt = realToFrac (max 0 (min 0.05 dt))

secs :: Env -> Double                         -- 起動してからの秒数
secs env = realToFrac (envTime env)

-- 夕暮れの空（たてのグラデーション）
duskBg :: Env -> Picture
duskBg env = if envW env == 1280 && envH env == 800 then dusk1280 else sky (envW env) (envH env)

dusk1280 :: Picture                           -- ふつうの大きさのときは 1 回だけ作って使いまわす
dusk1280 = sky 1280 800

sky :: Float -> Float -> Picture
sky w h = Pictures [ box (mixCol night dusk ((i2d i + 0.5) / 64)) 0 (i2f i * h / 64) w (h / 64 + 0.5) | i <- [0 .. 63 :: Int] ]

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
note :: String -> Float -> Float -> RGB -> Float -> Align -> Picture
note s x y c sz al = noteFit s x y c sz al 1e9

-- 幅が wMax をこえるときは、横に縮めて書く
noteFit :: String -> Float -> Float -> RGB -> Float -> Align -> Float -> Picture
noteFit s x y c sz0 al wMax =
  let sz = max 14 sz0
      w0 = textW s sz
      k = if w0 > wMax then wMax / w0 else 1
      x' = case al of { L -> x; C -> x - w0 * k / 2; R -> x - w0 * k }
  in Translate x' y (Scale k (-1) (A.label 0 0 sz (col c) (asciiText s)))

-- 幅 w で折り返して書く（行の間隔 lead）
para :: [String] -> Float -> Float -> Float -> RGB -> Float -> Float -> Picture
para ss x y w c sz lead = Pictures [ note ln x (y + i2f i * lead) c sz L | (i, ln) <- ixs (concatMap (wrapText w (max 14 sz)) ss) ]

wrapText :: Float -> Float -> String -> [String]   -- 単語の切れ目で折り返す（空白 2 つは大きな切れ目）
wrapText w size s = go "" (words' s)
  where
    words' str = case break (== ' ') str of
      ("", "") -> []
      (wd, rest) -> let (sp, r) = span (== ' ') rest in (wd, sp) : words' r
    go cur [] = [ cur | not (null cur) ]
    go cur ((wd, sp) : ts)
      | null cur || textW (cur ++ wd) size <= w = go (cur ++ wd ++ sp) ts
      | otherwise = reverse (dropWhile (== ' ') (reverse cur)) : go (wd ++ sp) ts

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures
  [ box amberc 0 18 14 26
  , noteFit t 30 38 cream 22 L (envW env - 60)
  , para [s] 30 62 (envW env - 60) dimc 14 20 ]

boxA :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture     -- 透明度 a、左上が (x, y) の長方形
boxA a c x y w h = Color (colA a c) (rect (x + w / 2) (y + h / 2) w h)

box :: RGB -> Float -> Float -> Float -> Float -> Picture
box = boxA 255

frameBox :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture -- 太さ wt の枠
frameBox wt c x y w h = lineP wt c [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y - (if wt > 1 then wt / 2 else 0))]

cell :: RGB -> RGB -> Float -> Float -> Float -> Float -> Picture       -- 細い枠つきのます
cell edge c x y w h = Pictures [box c x y w h, frameBox 1 edge x y w h]

dot :: RGB -> Float -> Float -> Float -> Picture                        -- 直径 d の円
dot = dotA 255

dotA :: Float -> RGB -> Float -> Float -> Float -> Picture
dotA a c x y d = Translate x y (Color (colA a c) (disc (max 0 d / 2)))

ringAt :: Float -> RGB -> Float -> Float -> Float -> Picture            -- 直径 d、太さ wt の輪
ringAt wt c x y d = Translate x y (Color (col c) (ring (max 0 d / 2) wt))

lineP :: Float -> RGB -> [(Float, Float)] -> Picture                    -- 折れ線（太さ 1 以下は細い線）
lineP = linePA 255

linePA :: Float -> Float -> RGB -> [(Float, Float)] -> Picture
linePA a wt c pts = case pts of
  (_ : _ : _) -> Color (colA a c) (if wt <= 1.2 then Line pts else thickPath wt pts)
  _ -> Blank

seg :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture      -- 線分
seg wt c x1 y1 x2 y2 = lineP wt c [(x1, y1), (x2, y2)]

dashSeg :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture  -- 点線
dashSeg wt c x1 y1 x2 y2 =
  let l = sqrt ((x2 - x1) ^ (2 :: Int) + (y2 - y1) ^ (2 :: Int))
      p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)
  in if not (l > 0) then Blank else Pictures [ lineP wt c [p s, p (min l (s + 7))] | s <- takeWhile (< l) (iterate (+ 12) 0) ]

arrowSeg :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Float -> Picture   -- 矢印（透明度 a、太さ wt、先の大きさ hs）
arrowSeg a wt c x1 y1 x2 y2 hs =
  let l = sqrt ((x2 - x1) ^ (2 :: Int) + (y2 - y1) ^ (2 :: Int))
      (ux, uy) = ((x2 - x1) / l, (y2 - y1) / l)
  in if not (l > 0.5) then Blank else Pictures
       [ linePA a wt c [(x1, y1), (x2 - ux * hs * 0.8, y2 - uy * hs * 0.8)]
       , Color (colA a c) (Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)]) ]

hbar :: Float -> Float -> Float -> Float -> Double -> RGB -> Picture    -- 横の棒（0〜1）
hbar x y w h frac c = Pictures [boxR 255 (h / 2) linec x y w h, boxR 255 (h / 2) c x y (max 2 (w * d2f (clampv frac 0 1))) h]

mixv :: Double -> Double -> Double -> Double
mixv a b t = a + (b - a) * t

easeT :: Double -> Double                     -- なめらかに 0 → 1
easeT u = let t = clampv u 0 1 in t * t * (3 - 2 * t)

fmod1 :: Double -> Double                     -- 小数部分
fmod1 v = v - i2d (floorI v)

argMax :: [Double] -> Int                     -- いちばん大きいものの番号（同点なら小さい番号）
argMax xs = case ixs xs of { [] -> 0; (p : ps) -> fst (foldl' (\(i, a) (j, b) -> if b > a then (j, b) else (i, a)) p ps) }

minOf :: [Double] -> Double                   -- 最小（空なら 0）
minOf xs = case xs of { [] -> 0; (y : ys) -> foldl' min y ys }

polyA :: Float -> RGB -> [(Float, Float)] -> Picture                    -- へこみのない多角形
polyA a c pts = if length pts < 3 then Blank else Color (colA a c) (Polygon pts)

boxR :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture    -- 角の丸い長方形（透明度 a、丸みの半径 r0）
boxR a r0 c x y w h = if w <= 0 || h <= 0 then Blank else polyA a c (roundPts r0 x y w h)

roundPts :: Float -> Float -> Float -> Float -> Float -> [(Float, Float)]
roundPts r0 x y w h = [ (cx + r * cos t, cy + r * sin t) | (cx, cy, q) <- [(x + w - r, y + h - r, 0), (x + r, y + h - r, 1), (x + r, y + r, 2), (x + w - r, y + r, 3)], k <- [0 .. 4 :: Int], let t = (q + i2f k / 4) * pi / 2 ]
  where r = max 0 (minimum [r0, w / 2, h / 2])

panelBox :: Float -> Float -> Float -> Float -> Picture                 -- 枠つきの板
panelBox x y w h = Pictures [polyA 225 panelc ps, Color (col linec) (poly ps)]
  where ps = roundPts 10 x y w h

ellPts :: Float -> Float -> Float -> Float -> [(Float, Float)]          -- だ円（中心、幅、高さ）
ellPts x y w h = [ (x + w / 2 * cos t, y + h / 2 * sin t) | k <- [0 .. n - 1], let t = 2 * pi * i2f k / i2f n ]
  where n = max 10 (min 48 (round (sqrt (max w h) * 3.2))) :: Int

ell :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture
ell a c x y w h = polyA a c (ellPts x y w h)

-- ぼんやり光る円（中心の濃さ a は 0〜1、ふちで 0）。円を重ねて、中心からの距離に比例してうすくする
glowAt :: Float -> Float -> Float -> RGB -> Double -> Picture
glowAt x y r c a0
  | not (r > 0.5) || not (a0 > 0) = Blank
  | otherwise = Translate x y (Pictures [ Color (colA (255 * b) c) (disc q) | (q, b) <- glowRings r a0 ])

glowRings :: Float -> Double -> [(Float, Float)]    -- （半径, 1 枚の濃さ）を外から順に
glowRings r a0 = [ (r * (1 - i2f k / i2f n), 1 - (1 - al (k + 1)) / (1 - al k)) | k <- [0 .. n - 1] ]
  where
    a = min 0.96 (d2f a0)
    n = max 5 (min 22 (ceiling (6 + a * r / 4))) :: Int
    al k = a * i2f k / i2f n * (1 - 0.5 / i2f n)

moodCol :: Double -> RGB                      -- −1（空色）〜 +1（こはく色）。色の意味は、この教材の決めごと
moodCol v = if v >= 0 then mixCol (222, 210, 226) amberc v else mixCol (222, 210, 226) skyc (negate v)

autoBadge :: Env -> Bool -> Picture           -- 左下：自動デモ中かどうか
autoBadge env on = note (if on then "auto demo (A: stop)" else "manual (A: back to auto)") 30 (envH env - 12) (if on then amberc else dimc) 14 L
-- ---- 灯りの生きもの（ちょうちんのような体。顔の表情ではなく、灯りの色・明るさ・体ののびで気分を表す：この教材の決めごと）
lampCritter :: Float -> Float -> Float -> Double -> Double -> Double -> Picture    -- s 大きさ、v 快・不快、a 覚醒（−1〜1）、t 時刻
lampCritter x y s v a t = lampCol x y s a t (moodCol (clampv v (-1) 1))

lampCol :: Float -> Float -> Float -> Double -> Double -> RGB -> Picture           -- 色を決めて描く
lampCol x y s a t c = Pictures
  [ glowAt x yy (s * d2f (1.1 + 0.7 * k)) c (0.25 + 0.35 * k)
  , ell 90 (16, 12, 34) x (y + s * 0.56) (s * (0.8 - 0.2 * hop / s)) (s * 0.12)
  , ell 255 (mixCol c (255, 255, 255) 0.15) x yy w (s * st)
  , lineP lw edge (closed (ellPts x yy (w * 0.5) (s * st * 0.98))), lineP lw edge [(x, yy - s * st * 0.49), (x, yy + s * st * 0.49)]
  , boxR 255 3 (mixCol c night 0.6) (x - s * 0.17) (yy - s * st * 0.55) (s * 0.34) (s * 0.09)
  , boxR 255 3 (mixCol c night 0.6) (x - s * 0.15) (yy + s * st * 0.46) (s * 0.3) (s * 0.08)
  , dot (40, 28, 56) (x - s * 0.14) (yy - s * 0.02) (s * 0.075), dot (40, 28, 56) (x + s * 0.14) (yy - s * 0.02) (s * 0.075) ]
  where
    k = 0.5 + 0.5 * clampv a (-1) 1
    hop = d2f (abs (sin (t * (1.5 + 2 * k))) * 0.16 * k) * s
    st = d2f (1 + 0.12 * (k - 0.5) + 0.03 * sin (t * (1.5 + 3 * k)))
    yy = y - hop
    w = s * 0.86 / st
    lw = max 1 (s * 0.012)
    edge = mixCol c night 0.35
    closed ps = ps ++ take 1 ps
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

rndRange :: Double -> Double -> Rand Double
rndRange a b = fmap (\u -> a + (b - a) * u) rnd

replicateR :: Int -> Rand a -> Rand [a]       -- n 回くり返して結果を順に集める
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

-- ---- 統計の小さな道具
varOf :: [Double] -> Double                   -- 分散（n で割る）
varOf a = let m = meanOf a in if null a then 0 else sumOf [ (v - m) * (v - m) | v <- a ] / i2d (length a)

corrOf :: [Double] -> [Double] -> Double      -- 相関係数（−1〜1）
corrOf a b =
  let (ma, mb) = (meanOf a, meanOf b)
      (sab, saa, sbb) = foldl' (\(!p, !q, !r) (u, v) -> let { x = u - ma; y = v - mb } in (p + x * y, q + x * x, r + y * y)) (0, 0, 0) (zip a b)
  in if saa > 0 && sbb > 0 then sab / sqrt (saa * sbb) else 0

intHash :: [[Double]] -> Word32               -- 値を 1e-6 に丸めた整数の列のハッシュ（FNV-1a 32 ビット）。同じ中身なら同じ数
intHash = foldl' (foldl' one) 0x811c9dc5
  where one h v = let q = fromIntegral (jsRound (v * 1e6)) :: Word32
                  in foldl' (\g k -> (g `xor` ((q `shiftR` (8 * k)) .&. 255)) * 16777619) h [0 .. 3]

rmsOf :: [Double] -> Double                   -- 2 乗の平均の平方根
rmsOf a = if null a then 0 else sqrt (sumOf (map (^ (2 :: Int)) a) / i2d (length a))
-- ---- 対称行列の固有値と固有ベクトル（ヤコビ法）→ 大きい順の（値, ベクトル）
eigSym :: [[Double]] -> [(Double, [Double])]
eigSym m0 = orderBy (negate . fst) [ (a U.! (i * n + i), [ v U.! (k * n + i) | k <- [0 .. n - 1] ]) | i <- [0 .. n - 1] ]
  where
    n = length m0
    (a, v) = sweep (60 :: Int) (U.fromList (concat m0)) (U.generate (n * n) (\q -> if q `div` n == q `mod` n then 1 else 0))
    sweep k x y
      | k <= 0 || sumOf [ (x U.! (i * n + j)) ^ (2 :: Int) | i <- [0 .. n - 1], j <- [i + 1 .. n - 1] ] < 1e-20 = (x, y)
      | otherwise = let (x', y') = foldl' turn (x, y) [ (p, q) | p <- [0 .. n - 1], q <- [p + 1 .. n - 1] ] in sweep (k - 1) x' y'
    turn (x, y) (p, q)
      | abs apq < 1e-15 = (x, y)
      | otherwise = (rows (cols x), cols y)
      where
        apq = x U.! (p * n + q)
        th = (x U.! (q * n + q) - x U.! (p * n + p)) / (2 * apq)
        t = (if th >= 0 then 1 else -1) / (abs th + sqrt (th * th + 1))
        c = 1 / sqrt (t * t + 1)
        s = t * c
        mixAt f g w = w U.// concat [ [(i, c * w U.! i - s * w U.! j), (j, s * w U.! i + c * w U.! j)] | k <- [0 .. n - 1], let { i = f k; j = g k } ]
        cols = mixAt (\k -> k * n + p) (\k -> k * n + q)
        rows = mixAt (\k -> p * n + k) (\k -> q * n + k)
-- ---- グラフの道具：左上 (gx, gy)、幅 gw、高さ gh、x の範囲 gx0〜gx1、y の範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX, gY :: G -> Double -> Float
gX g v = gx g + d2f (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g
gY g v = gy g + gh g - d2f (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture   -- 枠、目盛り、横と縦の名前
plotAxes g xl yl xt yt = Pictures (
  [ boxA 225 panelc (gx g) (gy g) (gw g) (gh g), frameBox 1 linec (gx g) (gy g) (gw g) (gh g) ]
  ++ [ note (tick v) (gX g v) (gy g + gh g + 18) dimc 14 C | v <- xt ]
  ++ [ note (tick v) (gx g - 5) (gY g v + 5) dimc 14 R | v <- yt ]
  ++ [ note xl (gx g + gw g) (gy g + gh g + 38) cream 14 R, noteFit yl (gx g) (gy g - 9) cream 14 L (gw g + 30) ])
  where tick v = headOr' [ s | d <- [0, 1, 2], let s = fmtN v d, abs (v * 10 ^ d - i2d (jsRound (v * 10 ^ d))) < 1e-6 ] (fmtN v 2)
        headOr' xs d = fromMaybe d (listToMaybe xs)

drawCurve :: G -> [(Double, Double)] -> RGB -> Float -> Picture
drawCurve g ps c sw = lineP sw c [ (gX g x, gY g y) | (x, y) <- ps, isFin y ]

legend :: Float -> Float -> [(RGB, String)] -> Picture                 -- 色と名前をたてに並べる
legend x y its = Pictures [ Pictures [seg 3 c x (yy - 5) (x + 18) (yy - 5), note s (x + 26) yy cream 14 L] | (i, (c, s)) <- ixs its, let yy = y + i2f i * 20 ]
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
selfTestLine rs = "Self-test " ++ (if all snd rs then "OK " else "FAIL ") ++ show (length (filter snd rs)) ++ " / " ++ show (length rs)

drawSelfTest :: Env -> Picture                -- 右下に小さく
drawSelfTest env = note (selfTestLine selfTest) (envW env - 24) (envH env - 12) (if all snd selfTest then okc else badc) 14 R
