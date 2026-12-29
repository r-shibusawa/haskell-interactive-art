-- ============================================
-- 11 汗のでる反応 ─ 何かが起きると、皮ふの電気の通りやすさが、少しおくれて上がり、ゆっくりもどる。その波形を重ね、逆にほどく
--   1 つの反応 h(t) = e^(−t/τ1) − e^(−t/τ2)　　頂点の時刻 = ln(τ1/τ2) · τ1τ2/(τ1 − τ2)
-- ← → 時刻を動かす　V（クリック） できごとの快・不快を全部ひっくり返す　↑↓ 雑音　N 別のできごと　D ほどいた結果を出す・かくす　A 自動　R 最初から　S 保存
-- （合成の信号。分かるのは「起きぐあい」で、うれしいのか、こわいのかは分からない。暑さや体の動きでも変わる）
-- ============================================
module Main (main) where

import Art hiding (Path, label)
import qualified Art as A
import Control.Monad (forM_, when, foldM)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl', sortBy)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Ord (comparing)
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

tauA, tauB, lag :: Double
tauA = 2                                      -- ★ もどる速さ τ1 [秒]
tauB = 0.75                                   -- ★ 上がる速さ τ2 [秒]
lag = 1.5                                     -- できごとから反応がはじまるまでのおくれ [秒]

fs, len :: Int                                -- 1 秒の点の数、記録の長さ [秒]
fs = 8
len = 60

happyOnes, scaryOnes :: [String]              -- 花火・友だちの声・プレゼント・当たりくじ／大きな音・くもの巣・落ちそうなコップ・暗い廊下
happyOnes = ["fireworks", "a friend's voice", "a present", "a winning ticket"]
scaryOnes = ["a loud noise", "a cobweb", "a falling cup", "a dark corridor"]

data Ev = Ev { eT, eAr :: !Double, eVal, eKind :: !Int }    -- できごと：時刻、起きぐあい（0〜1）、快・不快（+1 か −1）、名前の番号

data World = World { autoOn :: !Bool, evs :: [Ev], sig :: U.Vector Double, dec :: Decoded, flipped :: !Bool, noise :: !Double, seed :: !Int, now :: !Double, showDec :: !Bool }

data Decoded = Decoded { dHit :: [(Double, Double)], dBase, dFit :: U.Vector Double }    -- 見つけた (時刻, 大きさ)、土台、作り直した波

main :: IO ()
main = runSketch (sketch "109-11 Skin response" startW)
  { skBack = col night
  , skStart = \_ -> printSelfTest selfTest >> pure startW
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = \env w -> view env (duskBg env : draw env w)
  , skEvent = event }

startW :: World
startW = build (World True [] U.empty (Decoded [] U.empty U.empty) False 0.02 1 0 True)

build :: World -> World
build w = w { evs = e, sig = s, dec = decode s }
  where e = eventsOf (seed w)
        s = trace (if flipped w then map flipE e else e) (noise w) (seed w)

flipE :: Ev -> Ev
flipE e = e { eVal = negate (eVal e) }

peakT :: Double -> Double -> Double
peakT a b = log (a / b) * a * b / (a - b)

resp :: Double -> Double                      -- 1 つの反応。頂点を 1 にそろえる
resp t = if t <= 0 then 0 else raw t / raw (peakT tauA tauB)
  where raw u = exp (-u / tauA) - exp (-u / tauB)

eventsOf :: Int -> [Ev]
eventsOf s = withSeed (s * 53 + 11) (rnd >>= \u -> go 0 (3 + 2 * u))
  where go k t | t >= i2d len - 9 = pure []
               | otherwise = do { a <- rnd; v <- rnd; g <- rnd; rest <- go (k + 1) (t + 4 + 6 * g); pure (Ev t (0.35 + 0.65 * a) (if v < 0.5 then 1 else -1) (k `mod` 4) : rest) }

skinOf :: Ev -> Double                        -- 反応の大きさは起きぐあいだけで決まる。快・不快 eVal は使われない（この模型の中心）
skinOf = eAr

trace :: [Ev] -> Double -> Int -> U.Vector Double     -- ゆっくり変わる土台 + 反応の足し算 + 雑音
trace es sd s = U.fromList (zipWith (\i z -> let t = i2d i / i2d fs in foldl' (\q e -> q + skinOf e * resp (t - eT e - lag)) (2 + 0.004 * t) es + sd * z) [0 ..] (withSeed (s * 71 + 2) (replicateR (fs * len) randn)))

-- ほどく：0 以上の「きっかけ」x で、土台 + x * h が y に合うように 1 つずつ直す（座標降下法、少なめにする罰つき）
decode :: U.Vector Double -> Decoded
decode y = Decoded hits (U.generate n (\k -> c0 + c1 * i2d k)) (U.zipWith (-) y r1)
  where
    n = U.length y
    m = 12 * fs
    h = U.generate m (\i -> resp (i2d (i + 1) / i2d fs))
    hh = U.sum (U.map (^ (2 :: Int)) h)
    lam = 0.12
    mid = i2d (n - 1) / 2
    sxx = i2d n * (i2d n * i2d n - 1) / 12
    (x1, r1, c0, c1) = runST (do
      x <- M.replicate n 0
      r <- U.thaw y
      (p, q) <- foldM (sweep x r) (0, 0) [1 .. 160 :: Int]
      (,,,) <$> U.freeze x <*> U.freeze r <*> pure p <*> pure q)
    sweep :: M.MVector s Double -> M.MVector s Double -> (Double, Double) -> Int -> ST s (Double, Double)
    sweep x r (!p, !q) _ = do
      rs <- U.freeze r
      let mr = U.sum rs / i2d n
          b = U.sum (U.imap (\i v -> (i2d i - mid) * v) rs) / sxx
      forM_ [0 .. n - 1] (\i -> M.unsafeModify r (\v -> v - (mr + b * (i2d i - mid))) i)
      forM_ [0 .. n - 9] (\j -> do
        let k1 = min m (n - j)
            dotTo !k !s | k >= k1 = pure s
                        | otherwise = do { v <- M.unsafeRead r (j + k); dotTo (k + 1) (s + U.unsafeIndex h k * v) }
        g <- dotTo 0 0
        xj <- M.unsafeRead x j
        let nx = max 0 (xj + (g - lam) / hh)
            d = nx - xj
            sub !k | k >= k1 = pure ()
                   | otherwise = M.unsafeModify r (subtract (d * U.unsafeIndex h k)) (j + k) >> sub (k + 1)
        when (d /= 0) (M.unsafeWrite x j nx >> sub 0))
      pure (p + mr - b * mid, q + b)
    big i = i < n && x1 U.! i >= 0.02
    hits = group' 0
    group' i | i >= n = []
             | not (big i) = group' (i + 1)
             | otherwise = let { z = until (\k -> k >= n || not (big k || big (k + 1) || big (k + 2))) (+ 1) i; s = sumOf [ x1 U.! k | k <- [i .. z - 1] ]; st = sumOf [ x1 U.! k * i2d k | k <- [i .. z - 1] ] }
                           in [ ((st / s - 1) / i2d fs - lag + 1 / i2d fs, s) | s > 0.18 ] ++ group' z

match :: [Double] -> [Double] -> [Double]     -- 植えた時刻ごとの、いちばん近い発見までの差
match es hs = [ foldl' (\b q -> min b (abs (q - e))) 99 hs | e <- es ]

step :: Double -> World -> World
step dt w | not (autoOn w) = w
          | now w + dt * 4 > i2d len + 4 = build w { now = 0, flipped = not (flipped w) }
          | otherwise = w { now = now w + dt * 4 }

draw :: Env -> World -> [Picture]
draw env w =
  [ hudTitle env "Skin response to sweat: it only tells how awake"
      ("LEFT RIGHT time   V swap happy and scary" ++ (if flipped w then " (swapped now)" else "") ++ "   UP DOWN noise " ++ fmtN (noise w) 2 ++ "   N other events   D unmixed result   A auto   R restart   S save")
  -- ---- できごと（道の上の灯り）
  , seg 3 linec x0 (y0 + 34) (x0 + wd) (y0 + 34), note "events (planted times)   amber = happy, sky blue = scary, size = arousal" x0 112 dimc 14 L
  , Pictures [ Pictures [glowAt (xx (eT e)) y0 (s * (if on then 1.9 else 1)) c (if on then 0.7 else 0.2), ell (if on then 255 else 90) c (xx (eT e)) y0 (s * 0.8) s, note (at' (if sg > 0 then happyOnes else scaryOnes) (eKind e) "") (xx (eT e)) (y0 + (if odd i then 54 else 74)) (if on then c else dimc) 14 C]
             | (i, e) <- ixs (evs w), let { on = t >= eT e; sg = if flipped w then negate (eVal e) else eVal e; c = if sg > 0 then amberc else skyc; s = 16 + 26 * d2f (eAr e) } ]
  -- ---- 波形
  , plotAxes g "time [s]" "skin conductance (synthetic, uS)" [0, 10 .. 60] [2, 3]
  , drawCurve g [ (tOf i, b) | (i, b) <- ixs (U.toList (dBase (dec w))) ] dimc 1.5
  , Pictures [ boxA 60 coral (gX g (tOf i)) (min a b) (wd / i2f n * 2 + 0.2) (abs (b - a)) | i <- [0, 2 .. k1 - 1], let { a = gY g (at i'); b = gY g (dBase (dec w) U.! i); i' = i } ]
  , drawCurve g [ (tOf i, at i) | i <- [0 .. k1 - 1] ] coral 2.5
  , glowAt (gX g t) (gY g (at (k1 - 1))) 30 cream 0.8, linePA 120 1 cream [(xx t, y0 + 34), (xx t, gy g + gh g)]
  -- ---- ほどいた結果
  , if not (showDec w) then Blank else Pictures (
      [ note "found by unmixing (height = size)     circles: planted times" x0 (y2 + 2) cream 14 L, seg 1 linec x0 (y2 + 78) (x0 + wd) (y2 + 78) ]
      ++ [ ringAt 1.5 dimc (xx (eT e)) (y2 + 78) 13 | e <- evs w ]
      ++ [ Pictures [seg 4 lilac (xx q) (y2 + 78) (xx q) (y2 + 78 - hh), dot lilac (xx q) (y2 + 78 - hh) 9] | (q, a) <- dHit (dec w), q + lag + 3 < t || t >= i2d len, let hh = 56 * d2f (clampv a 0 1.2) ])
  -- ---- 下：1 つの反応の形と、まとめ
  , plotAxes g2 "" "one response h(t)" [0, 5, 10] [], drawCurve g2 [ (u, resp u) | i <- [0 .. 100 :: Int], let u = i2d i / 10 ] coral 2.5
  , seg 1 cream (gX g2 pt) (gy g2) (gX g2 pt) (gy g2 + gh g2), note ("peak " ++ fmtN pt 2 ++ " s") (gX g2 pt + 8) (gy g2 + gh g2 - 8) cream 14 L
  , note ("planted events " ++ show (length (evs w)) ++ ", found responses " ++ show (length (dHit (dec w))) ++ ", matched within 0.6 s: " ++ show (length (filter (< 0.6) (match (map eT (evs w)) (map fst (dHit (dec w))))))) tx ty lilac 15 L
  , note "V swaps every happy and scary event: the curve does not change at all" tx (ty + 28) amberc 15 L
  , note "-> this signal alone cannot say 'enjoying' or 'afraid'" tx (ty + 52) cream 14 L
  , autoBadge env (autoOn w), drawSelfTest env ]
  where
    (x0, wd, y0) = (60, envW env - 100, 170)
    t = min (now w) (i2d len)
    xx u = x0 + d2f (u / i2d len) * wd
    n = U.length (sig w)
    at i = sig w U.! max 0 (min (n - 1) i)
    tOf i = i2d i / i2d fs
    g = G x0 288 wd (envH env * 0.27) 0 (i2d len) 1.7 3.8
    k1 = max 2 (jsRound (t / i2d len * i2d n))
    y2 = gy g + gh g + 56
    g2 = G (x0 + 20) (y2 + 116) 220 (max 40 (envH env - y2 - 116 - 60)) 0 10 0 1.1
    pt = peakT tauA tauB
    (tx, ty) = (x0 + 280, y2 + 124)

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Ch 's' -> saveSvg "skin_conductance" env (view env (duskBg env : draw env w)) >> pure w
  Ch 'a' -> pure w { autoOn = not (autoOn w) }
  Ch 'r' -> pure startW
  ArrL -> pure w { now = max 0 (min (now w) (i2d len) - 1), autoOn = False }
  ArrR -> pure w { now = min (i2d len) (now w + 1), autoOn = False }
  ArrU -> pure (build w { noise = min 0.3 (noise w + 0.02) })
  ArrD -> pure (build w { noise = max 0 (noise w - 0.02) })
  Ch 'v' -> pure (build w { flipped = not (flipped w) })
  Ch 'n' -> pure (build w { seed = seed w + 1 })
  Ch 'd' -> pure w { showDec = not (showDec w) }
  _ | Just _ <- clickOf env ev -> pure (build w { flipped = not (flipped w), autoOn = False, now = if now w < 5 then i2d len else now w })
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. V を何度か押そう。できごとの色は変わるのに、波形はどう？　この信号から「うれしさ」を計算できる？
-- 2. ↑ で雑音をふやすと、見つからないできごとや、ありもしないできごとが出てくる。どちらが困る？
-- 3. 2 つのできごとが近いと、波形の山は 1 つに見えることがある。ほどくと分けられる？
-- 4. ★ もどる速さ tauA を 4 にすると？　人によって、この速さがちがったら、何が起きる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("頂点の時刻は ln(τ1/τ2)·τ1τ2/(τ1 − τ2) = 1.18 秒", near b (peakT tauA tauB) 0.002 && near (peakT 2 0.75) 1.177 0.001 && near (resp b) 1 1e-6)
  , ("波形は、1 つずつの反応の足し算", length e >= 6 && and [ near (y U.! i - flat U.! i) (sumOf [ o U.! i - flat U.! i | o <- ones ]) 1e-9 | i <- [0 .. U.length y - 1] ])
  , ("快・不快を全部ひっくり返しても、波形はぴったり同じ", and (zipWith (\p q -> eVal p == negate (eVal q)) e fl) && hash y1 == hash (trace fl 0.02 1))
  , ("起きぐあいを変えると、波形は変わる（上のテストは空ぶりではない）", hash (trace [ q { eAr = eAr q * 0.7 } | q <- e ] 0.02 1) /= hash y1)
  , ("ほどくと、植えたできごとの 9 割以上が 0.6 秒以内で見つかる（3 回分）", tot >= 18 && i2d ok >= 0.9 * i2d tot)
  , ("ありもしないできごとは、ほとんど出ない", extra <= 2)
  , ("ほどいた答えから波を作り直すと、もとの記録とのずれは小さい", rmsOf (U.toList (U.zipWith (-) (dFit (decode y1)) y1)) < 0.05 && sqrt (varOf (U.toList y1)) > 0.15) ]
  where
    b = foldl' (\q i -> let t = i2d i / 1000 in if resp t > resp q then t else q) 0 [0 .. 11999 :: Int]
    e = eventsOf 1
    fl = map flipE e
    y = trace e 0 1
    ones = [ trace [q] 0 1 | q <- e ]
    flat = trace [] 0 1
    y1 = trace e 0.02 1
    hash v = intHash [U.toList v]
    runs = [ (map eT es, map fst (dHit (decode (trace es 0.02 s)))) | s <- [1 .. 3], let es = eventsOf s ]
    tot = sum [ length p | (p, _) <- runs ]
    ok = sum [ length (filter (< 0.6) (match p q)) | (p, q) <- runs ]
    extra = sum [ length (filter (> 1) (match q p)) | (p, q) <- runs ]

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
