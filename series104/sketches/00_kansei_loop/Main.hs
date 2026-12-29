-- ============================================
-- 00 感性情報工学の輪 ─ もの → 特徴 → 感じ方 → 点数 → 分析 → 設計 → …　と 1 周するたびに、模様が「ねらいの印象」に近づく。
-- 感じ方（特徴 → 印象の重み）は、設計する側には見えない。見えるのは点数だけ。点数を集めて重みを推定し（重回帰）、次の模様を決める。
-- 感じ方の重みは「この教材で決めた模型」、点数は合成の評価者がつけたもの
-- ← → ねらいの印象　↑↓ 評価者の人数　スペース 止める　R 最初から　S 画像を保存
-- ============================================
module Main (main) where

import Art hiding (Path, label)
import qualified Art as A
import Art.Runtime (rememberBitmap)
import Control.Monad (forM_)
import Data.Bits (shiftR, xor, (.|.))
import qualified Data.ByteString.Internal as BI
import Data.List (foldl', sortBy)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Ord (comparing)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32, Word8)
import Foreign.Storable (pokeByteOff)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

aims :: [([Double], String)]                  -- ★ ねらい [やわらかさ, にぎやかさ]
aims = [([1.6, 1.4], "soft and lively"), ([1.8, -1.6], "soft and quiet"), ([-1.6, 1.8], "hard and lively"), ([-1.6, -1.4], "hard and quiet")]

probes :: [[Double]]                          -- はじめに見せる 4 つの模様（特徴をばらばらに変えておく）
probes = [[0.15, 0.2, 0.2], [0.85, 0.3, 0.75], [0.25, 0.85, 0.7], [0.75, 0.8, 0.15]]

stages :: [(String, String)]
stages = [("thing", "show the pattern"), ("features", "as 3 numbers"), ("feeling", "hidden (model)"), ("scores", "synthetic raters"), ("analysis", "estimate weights"), ("design", "choose the next one")]

spanT, quickT, spread :: Double               -- 1 つの段階の長さ [秒]、はじめの 4 周の段階の長さ、評価者のばらつき
spanT = 1.1
quickT = 0.35
spread = 0.8

-- 輪の中身：乱数の列、いまの特徴、これまでの特徴と平均点（やわらかさ・にぎやかさ）、今回の点数、推定した重み、道すじ、何周したか
data Loop = Loop
  { rng :: Rng, feat :: [Double], rows :: [[Double]], ys :: [[Double]], answers :: Maybe [[Double]]
  , est :: Maybe [[Double]], trail :: [(Double, Double, Double)], lap :: !Int }

data World = World { aim, crowd :: !Int, running :: !Bool, clk :: !Double, stage :: !Int, loop :: Loop, shown :: [Double] }

main :: IO ()
main = runSketch (sketch "104-00 Kansei loop" startW)
  { skBack = col washi
  , skStart = \_ -> printSelfTest selfTest >> pure startW
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = \env w -> view env (paperBg env : draw env w)
  , skEvent = event }

startW :: World
startW = World 0 12 True 0 0 l0 (feat l0)
  where l0 = loopNew 104

aimOf :: World -> ([Double], String)
aimOf w = at' aims (aim w) ([0, 0], "")

-- ---- 輪の中身（描画とは別の、計算だけの部分）
loopNew :: Int -> Loop
loopNew s = Loop (rngOf s) (at' probes 0 [0.5, 0.5, 0.5]) [] [[], []] Nothing Nothing [] 0

trueImpr :: [Double] -> [Double]              -- 仕込んだ感じ方（設計する側には見えない）
trueImpr f = [imprOf 0 f, livelyOf f]

askPanel :: [Double] -> Int -> Rand [[Double]]    -- m 人が 2 つの印象に点数（1〜7）をつける
askPanel f m = mapM (\t -> replicateR m (rate7 t 1 0 spread)) (trueImpr f)

-- 重回帰：y ≈ b0 + b1·x1 + b2·x2 + b3·x3（正規方程式を消去法で解く。ごく弱いリッジつき）
fitLin :: [[Double]] -> [Double] -> [Double]
fitLin rs y = [ (at' r 4 0) / (at' r i 1) | (i, r) <- ixs (foldl' elim start [0 .. 3]) ]
  where
    xs = [ 1 : map (\v -> 2 * v - 1) r | r <- rs ]
    start = [ [ foldl' (+) (if i == j then 1e-6 else 0) [ at' x i 0 * v | (x, v) <- zip xs (if j == 4 then y else map (\q -> at' q j 0) xs) ] | j <- [0 .. 4] ] | i <- [0 .. 3 :: Int] ]
    elim m c =
      let p = foldl' (\b r -> if abs (at' (at' m r []) c 0) > abs (at' (at' m b []) c 0) then r else b) c [c + 1 .. 3]
          sw = [ if i == c then at' m p [] else if i == p then at' m c [] else r | (i, r) <- ixs m ]
          pv = at' sw c []
      in [ if r == c then row else let q = at' row c 0 / at' pv c 1 in zipWith (\u v -> u - q * v) row pv | (r, row) <- ixs sw ]

guess0 :: [Double] -> [Double] -> Double      -- 推定した重み b での予測
guess0 b f = case (b, f) of
  ([b0, b1, b2, b3], [x, y, z]) -> b0 + b1 * (2 * x - 1) + b2 * (2 * y - 1) + b3 * (2 * z - 1)
  _ -> 0

-- 推定した重みで、予測がねらいに近づくように特徴を少しずつ動かす（0〜1 の範囲で、勾配の逆へ）
design0 :: [[Double]] -> [Double] -> [Double] -> [Double]
design0 bs f0 goal = go (400 :: Int) f0
  where go k !f | k <= 0 = f
                | otherwise = let es = [ guess0 b f - g | (b, g) <- zip bs goal ]
                                  f' = [ clampv (v - 0.02 * sumOf [ e * at' b (i + 1) 0 | (e, b) <- zip es bs ]) 0 1 | (i, v) <- ixs f ]
                              in sumOf f' `seq` go (k - 1) f'

loopRate :: Int -> Loop -> Loop
loopRate m s = s { rng = g, answers = Just a, rows = rows s ++ [feat s], ys = zipWith (\o v -> o ++ [meanOf v - 4]) (ys s) a }
  where (a, g) = runRand (askPanel (feat s) m) (rng s)

loopFit :: Loop -> Loop
loopFit s = s { est = if length (rows s) >= 4 then Just (map (fitLin (rows s)) (ys s)) else Nothing }

loopNext :: [Double] -> Loop -> Loop
loopNext goal s = s { trail = trail s ++ [(a, b, sqrt ((a - at' goal 0 0) ^ (2 :: Int) + (b - at' goal 1 0) ^ (2 :: Int)))], lap = lap s + 1, answers = Nothing
                    , feat = if lap s + 1 < 4 then at' probes (lap s + 1) (feat s) else maybe (feat s) (\e -> design0 e (feat s) goal) (est s) }
  where v = trueImpr (feat s)
        (a, b) = (at' v 0 0, at' v 1 0)

step :: Double -> World -> World
step dt w0 = w { shown = [ v + (t - v) * (1 - exp (-dt / 0.26)) | (v, t) <- zip (shown w) (feat (loop w)) ] }
  where
    t1 = clk w0 + dt
    w | not (running w0) = w0
      | t1 <= stageLen w0 = w0 { clk = t1 }
      | otherwise = let st = (stage w0 + 1) `mod` 6
                        act = case st of { 3 -> loopRate (crowd w0); 4 -> loopFit; 5 -> loopNext (fst (aimOf w0)); _ -> id }
                    in w0 { clk = 0, stage = st, loop = act (loop w0) }

stageLen :: World -> Double
stageLen w = if lap (loop w) < 4 then quickT else spanT

draw :: Env -> World -> [Picture]
draw env w =
  [ hudTitle env "The kansei loop: read feelings from scores, and move toward the aim"
      ("LEFT RIGHT aim (" ++ aimName ++ ")  UP DOWN raters (" ++ show (crowd w) ++ ")  SPACE " ++ (if running w then "pause" else "run") ++ "  R restart  S save")
  -- ---- 左：輪と、まん中の大きな模様
  , ringAt 14 linec cx cy (2 * r0)
  , lineP 5 shu [ (cx + r0 * cos a, cy + r0 * sin a) | i <- [0 .. 12 :: Int], let a = -pi / 2 + (i2f (stage w) + i2f i / 12 * d2f (clampv (clk w / stageLen w) 0 1)) * pi / 3 ]
  , monPut (Mon (shown w) (monVector (shown w)) V.empty) cx cy (max 170 (r0 * 1.32))
  , Pictures [ Pictures
      [ dot (if on then shu else panelc) x y 84, if k == 2 then Pictures [ lineP 1.6 (if on then shu else ink) (arcPts x y 42 (i2f q * 30) (i2f q * 30 + 16)) | q <- [0 .. 11 :: Int] ] else ringAt (if on then 3 else 1.4) (if on then shu else ink) x y 84
      , noteFit s x (y + 6) (if on then panelc else ink) 16 C 74
      , note sub (x + (if k == 2 then 26 else if k == 4 then -26 else 0)) (if k `elem` [2, 3, 4] then y + 62 else y - 50) (if on then shu else dimc) 14 C ]
      | (k, (s, sub)) <- ixs stages, let { a = -pi / 2 + i2f k * pi / 3; x = cx + r0 * cos a; y = cy + r0 * sin a; on = k == stage w } ]
  -- ---- 右上：いまの模様の特徴と、点数
  , note ("Round " ++ show (lap l + 1) ++ "   aim: " ++ aimName) x0 122 shu 17 L
  , Pictures [ Pictures [note s x0 (y + 12) ink 14 L, hbar (x0 + 84) y bw 13 v aic, note (fmtN v 2) (x0 + 94 + bw) (y + 12) ink 14 L] | (i, (s, v)) <- ixs (zip ["round", "fine", "warm"] (shown w)), let y = 150 + i2f i * 24 ]
  , Pictures [ scoreLine q s | (q, s) <- ixs ["soft", "lively"] ]
  , note "Blue dot: score of one rater (1-7)   red line: aim" x0 350 dimc 14 L
  -- ---- 右中：推定した重みと、仕込んだ重み
  , note "Analysis: estimated weights (bars), planted (black)" x0 382 ink 14 L
  , Pictures [ weightBar q k | q <- [0, 1], k <- [0 .. 2] ]
  , if est l == Nothing then note "(needs the scores of 4 patterns first)" x0 402 dimc 14 L else Blank
  -- ---- 右下：印象の地図の上の道すじ
  , plotAxes g "hard <-> soft" "Map of impressions (true values)" [-3, 0, 3] [-3, 0, 3]
  , note "lively" (gx g + 6) (gy g + 18) dimc 14 L, note "quiet" (gx g + 6) (gy g + gh g - 8) dimc 14 L
  , lineP 1.6 aic pts, Pictures [ dotA (if lst then 255 else 110) aic x y (if lst then 11 else 7) | (i, (x, y)) <- ixs pts, let lst = i == length pts - 1 ]
  , ringAt 3 shu (gX g (at' goal 0 0)) (gY g (at' goal 1 0)) 20
  , note "Distance to aim" tx (gy g + 20) ink 14 L
  , note (case reverse (trail l) of { ((_, _, d) : _) -> fmtN d 2; _ -> "-" }) tx (gy g + 56) shu 28 L
  , para ["Rounds 1-4 try", "different features.", "Design starts at", "round 5."] tx (gy g + 88) 190 dimc 14 19
  , drawSelfTest env ]
  where
    (goal, aimName) = aimOf w
    l = loop w
    cx = min 390 (envW env * 0.31)
    cy = max 360 (envH env / 2 + 20)
    r0 = min 248 (envH env / 2 - 110)
    x0 = cx + r0 + 96
    wR = envW env - x0 - 40
    bw = min 200 (wR - 140)
    arcPts x y r a b = [ (x + r * cos (t * pi / 180), y + r * sin (t * pi / 180)) | t <- [a, a + (b - a) / 2, b] ]
    scoreLine q s =
      let y = 254 + i2f q * 48
          xOf v = x0 + 96 + (d2f v - 1) / 6 * (wR - 130)
          vs = maybe [] (\a -> at' a q []) (answers l)
          goalX = xOf (4 + at' goal q 0)
      in Pictures [ note s x0 (y + 5) ink 14 L, seg 2 linec (xOf 1) y (xOf 7) y, Pictures [ note (show k) (xOf (i2d k)) (y + 21) dimc 14 C | k <- [1 .. 7 :: Int] ]
                  , Pictures [ dotA 150 aic (xOf v) (y - 4 - min 19 (i2f n * min 5 (50 / i2f (crowd w)))) 6 | (i, v) <- ixs vs, let n = length (filter (== v) (take (i + 1) vs)) ]
                  , seg 3 shu goalX (y - 9) goalX (y + 9) ]
    weightBar q k =
      let stepX = min 58 (wR / 8)
          x = x0 + i2f q * wR / 2 + 44 + i2f k * stepX
          y = 446
          tw = d2f (case drop (if q == 1 then 2 else 0) impr of { ((_, _, ws) : _) -> at' ws k 0; _ -> 0 })
          ew = d2f (maybe 0 (\e -> at' (at' e q []) (k + 1) 0) (est l))
      in Pictures [ box (at' [matsu, kin, fuji] k ink) x (min y (y - ew * 18)) 24 (abs (ew * 18)), seg 2.5 ink (x - 5) (y - tw * 18) (x + 29) (y - tw * 18)
                  , if k == 0 then Pictures [seg 1 linec (x - 10) y (x + stepX * 2 + 34) y, note (if q == 1 then "lively" else "soft") (x - 14) (y + 40) ink 14 L] else Blank
                  , noteFit (at' ["round", "fine", "warm"] k "") (x + 12) (y + 21) dimc 14 C (stepX - 6) ]
    g = G (x0 + 30) 520 (min 300 (wR * 0.52)) (min 200 (envH env - 580)) (-3) 3 (-3) 3
    now = trueImpr (feat l)
    way = [ (a, b) | (a, b, _) <- trail l ] ++ [(at' now 0 0, at' now 1 0)]
    pts = [ (gX g a, gY g b) | (a, b) <- drop (length way - 12) way ]
    tx = gx g + gw g + 24

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  ArrR -> pure w { aim = (aim w + 1) `mod` length aims }
  ArrL -> pure w { aim = (aim w + length aims - 1) `mod` length aims }
  ArrU -> pure w { crowd = min 48 (crowd w * 2) }
  ArrD -> pure w { crowd = max 3 (crowd w `div` 2) }
  Spc -> pure w { running = not (running w) }
  Ch 'r' -> pure startW { aim = aim w, crowd = crowd w }
  Ch 's' -> saveSvg "kansei_loop" env (view env (paperBg env : draw env w)) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 5 周めで、模様は急に変わる？ その前の 4 周で、何がわかった？
-- 2. → でねらいを変えると、次の設計で模様はどう変わる？
-- 3. ↓ で評価者を 3 人にして R。推定した重み（棒）は、仕込んだ重み（黒い線）からどのくらいずれる？
-- 4. ★ probes の 4 つを、にた模様ばかりにすると、重みの推定はどうなる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("ばらつきも丸めもない点数なら、重回帰は仕込んだ重みをそのまま返す", near (at' b 0 9) 0 1e-4 && closeTo b 1e-4)
  , ("40 個の模様 × 40 人の点数から推定した重みは、仕込んだ重みと 0.25 以内", closeTo c 0.25)
  , ("残り（点数 − 予測）は、どの特徴とも無関係（内積 0）", and [ near (sumOf [ (y - guess0 c f) * v | (f, y) <- obs, v <- take 1 (drop k (1 : f)) ]) 0 1e-3 | k <- [0 .. 3] ])
  , ("4 つのねらいのどれでも、9 周めの距離は 0.6 未満で、はじめの模様より近い", length runs == 4 && and [ d8 < 0.6 && d8 < d0 | s <- runs, let { ds = [ d | (_, _, d) <- trail s ]; d8 = at' ds 8 9; d0 = at' ds 0 0 } ])
  , ("設計した特徴は、いつも 0〜1 の中", all (all (all (\v -> v >= 0 && v <= 1)) . (\s -> feat s : rows s)) runs)
  , ("ちがうねらいからは、ちがう模様ができる", sqrt (sumOf (zipWith (\p q -> (p - q) ^ (2 :: Int)) (fOf 0) (fOf 3))) > 0.3 && livelyOf (at' (maybe [] rows (listToMaybe (drop 1 runs))) 8 []) < 0) ]
  where
    planted = case drop 2 impr of { ((_, _, ws) : _) -> ws; _ -> [] }
    closeTo q tol = length planted == 3 && and [ near (at' q (k + 1) 9) v tol | (k, v) <- ixs planted ]
    rs = probes ++ [[0.5, 0.1, 0.9]]
    b = fitLin rs (map livelyOf rs)
    obs = withSeed 1 (replicateR 40 (do { f <- replicateR 3 rnd; a <- askPanel f 40; pure (f, meanOf (at' a 1 []) - 4) }))
    c = fitLin (map fst obs) (map snd obs)
    runs = [ foldl' (\s _ -> loopNext a (loopFit (loopRate 24 s))) (loopNew 7) [1 .. 9 :: Int] | (a, _) <- aims ]
    fOf k = maybe [] feat (listToMaybe (drop k runs))

-- ==================================================
-- ここから下は「感性をはかる道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（和紙と墨と朱：あたたかい紙の色の地に、墨の文字、朱と藍のしるし）
type RGB = (Float, Float, Float)

washi, ink, shu, aic, kin, matsu, fuji, okc, badc, dimc, panelc, linec :: RGB
washi = (244, 237, 222)                       -- 背景（和紙）
ink = (44, 39, 41)                            -- 文字（墨）
shu = (200, 62, 38)                           -- 朱
aic = (38, 74, 122)                           -- 藍
kin = (176, 124, 32)                          -- 金
matsu = (62, 108, 80)                         -- 松
fuji = (116, 88, 146)                         -- 藤
okc = (42, 104, 66)
badc = (190, 30, 50)
dimc = (112, 101, 92)
panelc = (252, 248, 239)
linec = (208, 195, 172)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)
  where c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

mixCol :: RGB -> RGB -> Double -> RGB         -- 2 つの色のあいだ
mixCol (a, b, c) (d, e, f) t = (m a d, m b e, m c f)
  where m p q = p + (q - p) * d2f t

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

frameDt :: Float -> Double                    -- 1 コマの時間 [秒]（長くても 0.1）
frameDt dt = realToFrac (min 0.1 dt)

-- 和紙の地：うすい繊維を並べる（紙の色は skBack）
paperBg :: Env -> Picture
paperBg env = if envW env == 1280 && envH env == 800 then paper1280 else fibres (envW env) (envH env)

paper1280 :: Picture                          -- ふつうの大きさのときは 1 回だけ作って使いまわす
paper1280 = fibres 1280 800

fibres :: Float -> Float -> Picture
fibres w h = Pictures (withSeed 104 (replicateR 380 one))
  where
    one = do
      x <- fmap ((* w) . d2f) rnd
      y <- fmap ((* h) . d2f) rnd
      a <- fmap ((* 6.283) . d2f) rnd
      l <- fmap ((\u -> 10 + 26 * u) . d2f) rnd
      b <- fmap ((\u -> a + (u - 0.5) * 1.6) . d2f) rnd
      light <- fmap (< 0.5) rnd
      _ <- rnd
      let (x1, y1) = (x + l * cos a, y + l * sin a)
          (x2, y2) = (x + l * (cos a + cos b), y + l * (sin a + sin b))
          q t = let s = 1 - t in (s * s * x + 2 * s * t * x1 + t * t * x2, s * s * y + 2 * s * t * y1 + t * t * y2)
      pure (Color (if light then colA 191 (255, 253, 246) else colA 41 (176, 156, 122)) (Line (map (q . (/ 8)) [0 .. 8])))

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
      | otherwise = cur : go (wd ++ sp) ts

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures
  [ box shu 0 18 14 26
  , noteFit t 30 38 ink 22 L (envW env - 60)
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

triDown :: RGB -> Float -> Float -> Float -> Float -> Picture           -- 先が (x, y) の、下向きの三角（半分の幅 r、高さ h）
triDown c x y r h = Color (col c) (Polygon [(x, y), (x - r, y - h), (x + r, y - h)])

hbar :: Float -> Float -> Float -> Float -> Double -> RGB -> Picture    -- 横の棒（0〜1）
hbar x y w h frac c = Pictures [box linec x y w h, box c x y (w * d2f (clampv frac 0 1)) h]
-- ---- 種つきの乱数（mulberry32。同じ種なら毎回同じ列 → 同じ「合成の評価者」をくり返せる）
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

randnVec :: Int -> Rand (U.Vector Double)      -- randn を n 回くり返したのと同じ（位置が 1 回ごとに決まった数だけ進むので、まとめて作れる）
randnVec n = Rand (\(Rng s) ->
  let one i = let k = 2 * fromIntegral i
              in sqrt (-2 * log (1 - rndOut (s + (k + 1) * 0x6d2b79f5))) * cos (2 * pi * rndOut (s + (k + 2) * 0x6d2b79f5))
      !v = U.generate n one
  in (v, Rng (s + 2 * fromIntegral n * 0x6d2b79f5)))

rndVec :: Int -> Rand (U.Vector Double)        -- rnd を n 回くり返したのと同じ
rndVec n = Rand (\(Rng s) -> let !v = U.generate n (\i -> rndOut (s + (fromIntegral i + 1) * 0x6d2b79f5)) in (v, Rng (s + fromIntegral n * 0x6d2b79f5)))

replicateR :: Int -> Rand a -> Rand [a]       -- n 回くり返して結果を順に集める
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

shuffled :: [a] -> Rand [a]                   -- でたらめに並べかえる（フィッシャー–イェーツ）
shuffled xs = fmap V.toList (go (length xs - 1) (V.fromList xs))
  where go k v | k <= 0 = pure v
               | otherwise = do { r <- rndInt (k + 1); go (k - 1) (v V.// [(k, v V.! r), (r, v V.! k)]) }
-- ---- 8 つの模様：1 つの家族。特徴は「まるみ」「こまかさ」「あたたかさ」の 3 つだけ（どれも 0〜1）
monFeats :: [[Double]]                        -- ★ A〜H の [まるみ, こまかさ, あたたかさ]
monFeats = [[0.90, 0.05, 0.65], [0.10, 0.85, 0.25], [0.70, 0.40, 0.20], [0.20, 0.25, 0.85], [1.00, 0.90, 0.55], [0.35, 0.10, 0.10], [0.55, 0.95, 0.90], [0.00, 0.58, 0.45]]

monN :: Int -> String                         -- 模様の名前 A〜L
monN k = take 1 (drop k "ABCDEFGHIJKL")

-- 模様 1 つ：特徴、多角形で描いた絵（直径 1）、大きさごとの画素の絵（はじめて使うときに 1 回だけ作る）
data Mon = Mon { mFeat :: [Double], mVec :: Picture, mPix :: V.Vector Picture }

mons :: V.Vector Mon
mons = V.fromList (map monNew monFeats)

monNew :: [Double] -> Mon
monNew f = Mon f (monVector f) (let m = monMaster f in V.generate 161 (monSprite m))

monAt :: Int -> Float -> Float -> Float -> Picture    -- k 番目の模様を中心 (x, y)、直径 s で
monAt k = monPut (mons V.! (k `mod` 8))

monPut :: Mon -> Float -> Float -> Float -> Picture
monPut m x y s
  | s > 160 = Translate x y (Scale s s (mVec m))
  | otherwise = let { d = max 8 (round s); h = if even d then 0 else 0.5; sn v = i2f (floor v) + h } in Translate (sn x) (sn y) (Scale 1 (-1) (mPix m V.! d))

warmMons :: [Mon] -> IO ()                    -- 起動のときに、もとの絵を作っておく
warmMons = mapM_ (\m -> case mPix m V.! 32 of { Bitmap b -> b `seq` pure (); _ -> pure () })

-- 模様の形：輪の数、花びらの数のもと、角ばり p（|x|^p + |y|^p = 1）、輪の間隔 un、5 つの色（地・色 0〜2）。半径は 1
data MonShape = MonShape { msRings, msBase :: !Int, msP, msUn :: !Double, msGround :: RGB, msCols :: [RGB] }

monShape :: [Double] -> MonShape
monShape f = MonShape nr (6 + jsRound (6 * de)) (0.72 + 1.4 * ro) (0.93 / (i2d nr + 0.45))
    (mixCol (221, 232, 231) (250, 227, 202) wa)
    [mixCol (38, 74, 122) (200, 62, 38) wa, mixCol (112, 166, 178) (230, 166, 62) wa, mixCol (54, 104, 96) (140, 44, 66) wa]
  where (ro, de, wa) = (at' f 0 0.5, at' f 1 0.5, at' f 2 0.5)
        nr = 2 + jsRound (3 * de)

-- r 番目の輪：(中心の半径, 花びらの数, 花びらの長さの半分, 太さの半分)
monRing :: MonShape -> Int -> (Double, Int, Double, Double)
monRing ms r =
  let un = msUn ms
      rc = un * (i2d r + 0.95)
      n = msBase ms + r * max 2 (jsRound (i2d (msBase ms) / 2))
  in (rc, n, un * 0.56, min (pi * rc / i2d n * 0.96) (un * 0.62))

monVector :: [Double] -> Picture              -- 多角形で描く（へこんだ花びらは、へこみのない細い 4 角形に分ける）
monVector f = Scale 0.5 0.5 (Pictures (
    Color (col (msGround ms)) (disc 1) : Color (col (c 0)) (ring 0.965 0.024)
    : [ Color (col (c r)) (Pictures (petals r)) | r <- [msRings ms - 1, msRings ms - 2 .. 0] ] ++ [Color (col (c 1)) (disc (d2f (msUn ms * 0.3)))]))
  where
    ms = monShape f
    p = msP ms
    c r = at' (msCols ms) (r `mod` 3) ink
    half = [ (spow (cos t), spow (sin t)) | k <- [0 .. 14 :: Int], let t = 2 * pi * i2d k / 28 ]
    spow u = signum u * abs u ** (2 / p)
    petals r =
      let (rc, n, a, b) = monRing ms r
          place an (u, v) = let { x = rc + a * u; y = b * v } in (d2f (x * cos an - y * sin an), d2f (x * sin an + y * cos an))
          neg (u, v) = (u, negate v)
          one an | p >= 1 = [Polygon (map (place an) (half ++ map neg (reverse (take 13 (drop 1 half)))))]
                 | otherwise = [ Polygon (map (place an) [q0, q1, neg q1, neg q0]) | (q0, q1) <- zip half (drop 1 half) ]
      in concat [ one (2 * pi * (i2d i + i2d (r `mod` 2) / 2) / i2d n) | i <- [0 .. n - 1] ]

-- 点 (x, y) の色の番号：−1 外、0 地、1〜3 色 0〜2（いちばん上に描かれるものから調べる）
monPick :: MonShape -> U.Vector (Double, Int, Double, Double) -> Double -> Double -> Int
monPick ms rs x y
  | q > 1 = -1
  | q < msUn ms * 0.3 = 2
  | abs (q - 0.965) <= 0.012 = 1
  | otherwise = go 0
  where
    !q = sqrt (x * x + y * y)
    !an = atan2 y x
    p = msP ms
    go r | r >= U.length rs = 0
         | q >= rc - a && q <= rc + a * 1.2 && any (inPetal r) [k0 - 1, k0, k0 + 1] = 1 + r `mod` 3
         | otherwise = go (r + 1)
      where (rc, n, a, b) = U.unsafeIndex rs r
            st = 2 * pi / i2d n
            off = i2d (r `mod` 2) / 2
            k0 = jsRound (an / st - off)
            inPetal _ k = let { d = an - (i2d k + off) * st; u = abs ((q * cos d - rc) / a); v = abs (q * sin d / b) } in cos d > 0 && u < 1 && v < 1 && u ** p + v ** p <= 1

-- もとの絵（256 × 256、1 画素を 2 × 2 点で調べる）：（透明度をかけた赤・緑・青, 透明度）
monMaster :: [Double] -> U.Vector (Float, Float, Float, Float)
monMaster f = U.generate (256 * 256) px
  where
    ms = monShape f
    rs = U.fromList [ monRing ms r | r <- [0 .. msRings ms - 1] ]
    tone = V.fromList (msGround ms : msCols ms)
    px i = let (yy, xx) = i `divMod` 256
           in foldl' (\(!r, !g, !b, !a) (dx, dy) ->
                case monPick ms rs ((i2d xx + dx) / 128 - 1) ((i2d yy + dy) / 128 - 1) of
                  -1 -> (r, g, b, a)
                  k -> let (cr, cg, cb) = tone V.! k in (r + cr / 4, g + cg / 4, b + cb / 4, a + 0.25)) (0, 0, 0, 0)
                [(0.25, 0.25), (0.75, 0.25), (0.25, 0.75), (0.75, 0.75)]

-- もとの絵を d × d 画素に縮める（ますの中の平均）
monSprite :: U.Vector (Float, Float, Float, Float) -> Int -> Picture
monSprite m d0 = bs `seq` Bitmap (rememberBitmap (bitmapDataOfByteString d d (BitmapFormat TopToBottom PxRGBA) bs False) bs)
  where
    d = max 8 d0
    k = 256 / i2f d :: Float
    wt v j = min (v + k) (i2f j + 1) - max v (i2f j)          -- ます [v, v + k) と、もとの画素 j の重なり
    bs = BI.unsafeCreate (d * d * 4) (\ptr -> forM_ [0 .. d - 1] (\y -> forM_ [0 .. d - 1] (\x -> do
      let !x0 = i2f x * k
          !y0 = i2f y * k
          !i1 = min 255 (ceiling (x0 + k) - 1) :: Int
          !j1 = min 255 (ceiling (y0 + k) - 1) :: Int
          go !j !i !r !g !b !a
            | j > j1 = (r, g, b, a)
            | i > i1 = go (j + 1) (floor x0) r g b a
            | otherwise = let { (cr, cg, cb, ca) = U.unsafeIndex m (j * 256 + i); !w = wt x0 i * wt y0 j }
                          in go j (i + 1) (r + cr * w) (g + cg * w) (b + cb * w) (a + ca * w)
          (r1, g1, b1, a1) = go (floor y0) (floor x0) 0 0 0 (0 :: Float)
          o = (y * d + x) * 4
          q v = fromIntegral (max 0 (min 255 (round v :: Int))) :: Word8
          un v = if a1 > 0 then q (v / a1) else 0
      pokeByteOff ptr o (un r1) >> pokeByteOff ptr (o + 1) (un g1) >> pokeByteOff ptr (o + 2) (un b1) >> pokeByteOff ptr (o + 3) (q (255 * a1 / (k * k))))))
-- ---- 特徴 → 印象の対応（この教材で決めた模型。人についての事実ではない）。x = 2·特徴 − 1 を −1〜1 として、印象 = 重みつきの和（0 がまん中）
-- ことばは、ローマ字（英語の意味）で画面に出す
impr :: [(String, String, [Double])]          -- (左のことば, 右のことば, まるみ・こまかさ・あたたかさの重み) ★
impr =
  [ ("katai (hard)", "yawarakai (soft)", [1.9, -0.2, 0.5]), ("tsumetai (cold)", "atatakai (warm)", [0.3, 0, 1.9])
  , ("shizuka (quiet)", "nigiyaka (lively)", [0, 1.7, 0.8]), ("tanjun (simple)", "fukuzatsu (complex)", [-0.3, 2.0, 0])
  , ("jimi (plain)", "hade (showy)", [-0.3, 0.8, 1.5]), ("ochitsukanai (restless)", "ochitsuku (calm)", [1.0, -1.1, -0.6])
  , ("konomashikunai (bad)", "konomashii (good)", [0.8, 0.5, 0.2]) ]

imprOf :: Int -> [Double] -> Double
imprOf q f = case (drop q impr, f) of
  ((_, _, [a, b, c]) : _, [x, y, z]) -> a * (2 * x - 1) + b * (2 * y - 1) + c * (2 * z - 1)
  _ -> 0

livelyOf :: [Double] -> Double                -- 「にぎやかさ」の本当の値（仕込んだ値）
livelyOf = imprOf 2
-- ---- 合成の評価者：点数 = 丸めて範囲に収める（まん中 + くせの幅 × (本当の値 + ばらつき) + くせのずれ）
rate7 :: Double -> Double -> Double -> Double -> Rand Double    -- 7 段階（1〜7）
rate7 v gn bs sd = fmap (\e -> clampv (i2d (jsRound (4 + gn * (v + sd * e) + bs))) 1 7) randn

panelNew :: Int -> Double -> Double -> Rand [(Double, Double)]  -- 人ごとの（くせの幅, くせのずれ）
panelNew m gsd bsd = replicateR m (do { a <- randn; b <- randn; pure (exp (gsd * a), bsd * b) })
-- ---- グラフの道具：左上 (gx, gy)、幅 gw、高さ gh、x の範囲 gx0〜gx1、y の範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX, gY :: G -> Double -> Float
gX g v = gx g + d2f (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g
gY g v = gy g + gh g - d2f (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture   -- 枠、目盛り、横と縦の名前
plotAxes g xl yl xt yt = Pictures (
  [ cell linec panelc (gx g) (gy g) (gw g) (gh g) ]
  ++ [ note (tick v) (gX g v) (gy g + gh g + 18) dimc 14 C | v <- xt ]
  ++ [ note (tick v) (gx g - 5) (gY g v + 5) dimc 14 R | v <- yt ]
  ++ [ note xl (gx g + gw g) (gy g + gh g + 38) ink 14 R, noteFit yl (gx g) (gy g - 9) ink 14 L (gw g + 30) ])
  where tick v = headOr' [ s | d <- [0, 1, 2], let s = fmtN v d, abs (v * 10 ^ d - i2d (jsRound (v * 10 ^ d))) < 1e-6 ] (fmtN v 2)
        headOr' xs d = fromMaybe d (listToMaybe xs)

drawCurve :: G -> [(Double, Double)] -> RGB -> Float -> Picture
drawCurve g ps c sw = lineP sw c [ (gX g x, gY g y) | (x, y) <- ps, isFin y ]

legendRow :: Float -> Float -> [(RGB, String)] -> Picture              -- 色と名前を横に並べる
legendRow x0 y its = Pictures [ Pictures [seg 4 c x (y - 5) (x + 18) (y - 5), note s (x + 24) y ink 14 L] | ((c, s), x) <- zip its (scanl (\x (_, s) -> x + 44 + textW s 14) x0 its) ]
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
drawSelfTest env = note (selfTestLine selfTest ++ "   synthetic ratings") (envW env - 24) (envH env - 12) (if all snd selfTest then okc else badc) 14 R
