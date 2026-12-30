-- ============================================
-- 01 ふるえと遅れ ─ 手の信号には、細かいふるえが混ざる。強くならすとふるえは消えるが、速く動いたときに遅れる。
-- 1€ フィルタ：遅いときは強くならし、速いときは弱くならす。境目の周波数 fc = はじめの fc + β × 速さ。β = 0 なら、ただの一定のフィルタ。
-- 平均や一定のフィルタでは、「ふるえ」か「遅れ」のどちらかをがまんする。右の図の、左下に近いほど両方よい。
-- 手の動きもふるえも合成（1 秒に 120 回）。係数は、この教材で決めた。
-- 1〜4 ならし方　← → はじめの fc　↑ ↓ β　Z ふるえの大きさ　パッドの上でマウス 自分で動かす　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl')
import Data.Maybe (fromMaybe, isNothing, listToMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

rate :: Double                                -- 1 秒に測る回数
rate = 120

fcStart, betaStart :: Double
fcStart = 1.0                                 -- ★ はじめの fc [ヘルツ]
betaStart = 0.012                             -- ★ 速さをどれだけ見るか（β）

winN :: Int
winN = 16                                     -- ★ 移動平均の点数

ways :: [(String, RGB)]
ways = [("raw", dimc), ("moving average", plum), ("fixed low-pass", skyb), ("1 euro filter", copper)]

-- ---- 合成の手：止まる → なめらかに速く動く、をくり返す（本当の位置 と、ふるえを足した位置）
stops :: [Pt]
stops = [(0.18, 0.3), (0.8, 0.68), (0.55, 0.2), (0.15, 0.75), (0.84, 0.25), (0.42, 0.55), (0.18, 0.3)]

truth :: Double -> Pt
truth t0 = let (a, b) = mixPt (at' stops k (0, 0)) (at' stops (k + 1) (0, 0)) (minJerk ((fmod t 2 - 1) / 0.9)) in (700 * a, 700 * b)
  where { t = fmod t0 12; k = floorI (t / 2) }

tapeOf :: Double -> Int -> (Stroke, Stroke)   -- 12 秒ぶんの（本当の位置, 測った位置）
tapeOf sd s = (p, U.fromList (withSeed (400 + s) (mapM (\(a, b) -> do { u <- randn; v <- randn; pure (a + sd * u, b + sd * v) }) (U.toList p))))
  where p = U.generate (12 * floorI rate) (\i -> truth (i2d i / rate))

-- ---- 1 つの軸のならし方：状態と、次の値を受けとる計算
data Smo = Raw | Avg !Int ![Double] | Low !Double !(Maybe Double) | One !Double !Double !Euro

smoother :: Int -> Double -> Double -> Int -> Smo
smoother way fc beta win = case way of { 0 -> Raw; 1 -> Avg win []; 2 -> Low (alphaFc fc (1 / rate)) Nothing; _ -> One fc beta euroNew }

next1 :: Smo -> Double -> (Smo, Double)
next1 s v = case s of
  Raw -> (Raw, v)
  Avg n b -> let b' = forceD (take n (v : b)) in (Avg n b', meanOf b')
  Low a y0 -> let y = maybe v (\q -> q + a * (v - q)) y0 in (Low a (Just y), y)
  One fc beta f -> let f' = euroNext (1 / rate) fc beta f v in (One fc beta f', euX f')

forceD :: [Double] -> [Double]                -- リストの中身まで計算しておく
forceD xs = foldl' (\u v -> v `seq` u) () xs `seq` xs

next2 :: (Smo, Smo) -> Pt -> ((Smo, Smo), Pt)
next2 (a, b) (x, y) = let { (!a', !u) = next1 a x; (!b', !v) = next1 b y } in ((a', b'), (u, v))

runWay :: Int -> Double -> Double -> Int -> Stroke -> Stroke
runWay way fc beta win q = U.fromList (go (s, s) (U.toList q))
  where
    s = smoother way fc beta win
    go z ps = case ps of { [] -> []; (p : r) -> let (z', y) = next2 z p in y : go z' r }

data Met = Met { jitter, lagMs :: !Double }

measure :: Stroke -> Stroke -> Met            -- ふるえ = 止まっているあいだ（後半の 0.3 秒ずつ）のばらつき。遅れ = 速く動く間の、道にそったずれ ÷ 速さ
measure p y = Met (sqrt (meanOf (concat [ [varOf (map (fst . (y U.!)) c), varOf (map (snd . (y U.!)) c)] | k <- [0 .. 5], let c = [ i | i <- ids, let t = i2d i / rate, let u = fmod t 2, floorI (t / 2) == k, u > 0.66, u < 0.97 ] ]))) (num / den * 1000)
  where
    ids = [1 .. U.length p - 2]
    (num, den) = foldl' add (0, 0) ids
    add (!a, !b) i =
      let { (x0, y0) = p U.! (i - 1); (x1, y1) = p U.! (i + 1); (px, py) = p U.! i; (qx, qy) = y U.! i; vx = (x1 - x0) * rate / 2; vy = (y1 - y0) * rate / 2; v2 = vx * vx + vy * vy }
      in if sqrt v2 > 400 then (a + (px - qx) * vx + (py - qy) * vy, b + v2) else (a, b)

type Now = (Pt, Pt, [Pt])                     -- 本当の位置、測った位置、4 つのならし方の位置

data World = World
  { way :: !Int, fc0, beta0 :: !Double, shake :: !Int, tape :: !(V.Vector Now), mets :: ![Met], pos :: !Int, acc, clock :: !Double
  , own :: !(Maybe ([(Smo, Smo)], Now)), trail :: ![Now], rng :: !Rng, auto :: !Bool }   -- trail は新しい順

start01 :: World
start01 = remake (World 3 fcStart betaStart 3 V.empty [] 0 0 0 Nothing [] (rngOf 1) True)

remake :: World -> World
remake w = w { tape = V.generate (U.length p) (\i -> (p U.! i, q U.! i, map (U.! i) ys)), mets = map (measure p) ys }
  where { (p, q) = tapeOf (i2d (shake w)) 1; ys = [ runWay k (fc0 w) (beta0 w) winN q | k <- [0 .. 3] ] }

main :: IO ()
main = runSketch (sketch "113-01 Tremor and lag" start01)
  { skBack = col milk
  , skStart = \_ -> printSelfTest selfTest >> pure start01
  , skStep = \env dt w -> pure (step env (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "one-euro" env (scene env w) >> pure w
      k -> pure (onEvent env ev k w) }

padOf :: Env -> (Float, Float, Float, Float)
padOf env = let (x, y, w, h) = plateOf env in (x, y, w, h * 0.62)

toPad :: Env -> Pt -> (Float, Float)          -- 700 × 700 の中の点 → 画面
toPad env (a, b) = let (x, y, w, h) = padOf env in (x + w / 2 + d2f (a - 350) * (w / 760), y + h / 2 + d2f (b - 350) * (h / 620))

nowOf :: World -> Now
nowOf w = case own w of { Just (_, n) | not (auto w) -> n; _ -> fromMaybe ((350, 350), (350, 350), replicate 4 (350, 350)) (tape w V.!? pos w) }

step :: Env -> Double -> World -> World
step env dt w0 = ticks w0 { clock = c, acc = acc w0 + dt, way = if auto w0 then 3 - floorI (c / 6) `mod` 4 else way w0 }
  where
    c = clock w0 + dt
    ticks w | acc w < 1 / rate = w
            | otherwise = ticks (tick w { acc = acc w - 1 / rate, pos = (pos w + 1) `mod` max 1 (V.length (tape w)) })
    (x, y, wd, h) = padOf env
    (mx, my) = mouseP env
    tick w | auto w || not (inBox (mx, my) (padOf env)) = push w
           | otherwise =
               let { m = (350 + f2d ((mx - x - wd / 2) / (wd / 760)), 350 + f2d ((my - y - h / 2) / (h / 620)))
                   ; ((u, v), r) = runRand ((,) <$> randn <*> randn) (rng w); s = i2d (shake w); q = (fst m + s * u, snd m + s * v)
                   ; fs0 = maybe [ (a, a) | k <- [0 .. 3], let a = smoother k (fc0 w) (beta0 w) winN ] fst (own w); out = map (`next2` q) fs0 }
               in forceOut out `seq` push w { rng = r, own = Just (map fst out, (m, q, map snd out)) }
    forceOut = foldl' (\_ ((a, b), (p, q)) -> a `seq` b `seq` p `seq` q `seq` ()) ()
    push w = let t = take 150 (nowOf w : trail w) in length t `seq` w { trail = t }

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w
  | motionOf ev = if envFrame env > 5 && inBox (mouseP env) (padOf env) then w { auto = False } else w
  | otherwise = case k of
      Ch 'a' -> if auto w then w { auto = False } else w { auto = True, own = Nothing, trail = [] }
      Ch 'r' -> start01
      Ch 'z' -> remake m { shake = if shake w >= 6 then 1 else shake w + 1 }
      ArrL -> remake m { fc0 = max 0.2 (fc0 w / 1.25) }
      ArrR -> remake m { fc0 = min 10 (fc0 w * 1.25) }
      ArrU -> remake m { beta0 = min 0.1 (beta0 w + 0.003) }
      ArrD -> remake m { beta0 = max 0 (beta0 w - 0.003) }
      _ | digitOf k >= 1 && digitOf k <= 4 -> m { way = digitOf k - 1 }
      _ -> w
  where m = w { auto = False, own = Nothing }

scene :: Env -> World -> Picture
scene env w = view env (
  [ milkBg env
  , hudTitle env "Tremor and lag" "1-4 filter   LEFT RIGHT starting fc   UP DOWN beta   Z size of tremor   MOUSE ON THE PAD move it yourself   A auto   R restart   S save"
  , boardBox x y wd h (
      [ ringAt 170 3 (206, 132, 82) a b 42 | auto w || isNothing (own w), s <- stops, let (a, b) = px (700 * fst s, 700 * snd s) ]
      ++ [ linePA 90 2 pale (map (\(_, q, _) -> px q) tr) ]
      ++ [ seg (230 * i2f i / i2f (max 1 (length tl))) 4 lemon a b c d | (i, ((a, b), (c, d))) <- zip [1 :: Int ..] (zip tl (drop 1 tl)) ]
      ++ [ seg 255 3 copper ax ay bx by, softDot bx by 40 lemon 0.8, fingerAt ax ay False 0.9, arrowCur bx by 1.7 lemon
         , say ("fingertip = true position     lemon = cursor on the screen (" ++ name ++ ")") (x + 20) (y + 28) pale 14 L, say ("gap now " ++ fmtN (hyp pT pF) 0 ++ " px") (x + 20) (y + h - 18) lemon 17 L
      -- 止まっている所の拡大鏡
         , dotA 235 pale lx ly 148, lineP 1.5 teal [ q | (a, b) <- map pick (take 60 (trail w)), let q = (lx + d2f (a - fst o) * 6, ly + d2f (b - snd o) * 6), dist2 q (lx, ly) < 70 ], dotA 255 copper lx ly 8, say "6 x zoom" lx (ly + 62) ink 14 C ])
  , plotAxes g "time (the last 1.25 s)" ("horizontal: grey = shaky signal, teal = truth, copper = " ++ name) [] [0, 350, 700]
  , drawCurve g (150, 170, 172) 1.5 (curve (\(_, q, _) -> fst q)), drawCurve g teal 2.5 (curve (\(p, _, _) -> fst p)), drawCurve g copper 3 (curve (fst . pick)) ]
  -- ---- 右：えらぶ・数・図
  ++ [ Pictures ([ roundA 170 lemon 7 (rx - 8) (yk - 18) (rw + 8) 27 | k == way w ] ++ [dotA 255 c (rx + 6) (yk - 5) 11, sayFit (show (k + 1) ++ "  " ++ s) (rx + 20) yk ink 15 L 180, say (fmtN (jitter m) 1 ++ " px / " ++ fmtN (lagMs m) 0 ++ " ms") (rx + rw - 6) yk ink 14 R])
     | (k, ((s, c), m)) <- ixs (zip ways (mets w)), let yk = 116 + i2f k * 30 ]
  ++ [ say "(tremor / lag, 12 s of a synthetic hand)" rx 232 dimc 14 L, say ("starting fc " ++ fmtN (fc0 w) 2 ++ " Hz    beta " ++ fmtN (beta0 w) 3) rx 262 ink 15 L, sayFit ("tremor (SD) " ++ show (shake w) ++ " px   average of " ++ show winN ++ " points") rx 285 dimc 14 L rw
     , plotAxes q "tremor while still [px]" "lag while fast [ms]" (filter (<= gx1 q) [0, 2, 4, 6]) [0, 60, 120, 180], roundA 70 lemon 6 (gx q) (gy q + gh q * 0.72) (gw q * 0.28) (gh q * 0.28), say "both good" (gx q + 6) (gy q + gh q - 10) okc 14 L ]
  ++ [ Pictures [dotA 255 (255, 255, 255) a b (r + 3), dotA 255 c a b r, say (show (k + 1)) (a + 13) (b - 8) ink 14 L] | (k, ((_, c), m)) <- ixs (zip ways (mets w)), let { a = gX q (jitter m); b = gY q (lagMs m); r = if k == way w then 20 else 13 } ]
  ++ [ sayBox "Changing the strength of 2 and 3 only moves them between the lower right and the upper left. 4 looks at the speed, so it gets closer to the lower left." rx ny rw dimc | ny + 90 < envH env - 24 ]
  ++ [ autoBadge env (auto w), drawSelfTest env ])
  where
    (x, y, wd, h) = padOf env
    (rx, rw) = sideOf env
    px = toPad env
    name = fst (at' ways (way w) ("", ink))
    pick (_, _, fs) = at' fs (way w) (350, 350)
    n0@(pT, _, _) = nowOf w
    pF = pick n0
    ((ax, ay), (bx, by)) = (px pT, px pF)
    tr = reverse (trail w)
    tl = map (px . pick) tr
    (lx, ly) = (x + wd - 92, y + h - 92)
    o = maybe pF pick (listToMaybe (trail w))
    curve f = [ (i2d i, f t) | (i, t) <- ixs tr ]
    gy0' = y + h + 38
    g = G (x + 34) gy0' (wd - 34) (envH env - gy0' - 82) 0 150 0 700
    q = G (rx + 34) 326 (rw - 40) (max 110 (envH env * 0.3)) 0 (max 4 (i2d (shake w) * 1.15)) 0 (max 180 (1.1 * lagMs (at' (mets w) 2 (Met 0 0))))
    ny = gy q + gh q + 66

-- ---------- やってみよう ----------
-- 1. 3 と 4 をくらべよう。拡大鏡のふるえは似ているのに、速い動きの遅れはどれだけちがう？
-- 2. ↓ で β を 0 にすると、4 は 3 と同じになる。なぜ？
-- 3. 自分のねらいで調整しよう：まず β = 0 で、止まったときのふるえが気にならない fc をさがし、次に β を上げて遅れをへらす
-- 4. ★ winN（移動平均の点数）を 40 にすると、図の点はどちらへ動く？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("β = 0 の 1€ フィルタは、一定のフィルタと同じ", same (runWay 2 1.3 0 1 q9) (runWay 3 1.3 0 1 q9))
  , ("α = 1 ÷ (1 + τ/Te)：τ = Te なら 1/2、fc が高いほど 1 に近い", near (alphaFc (1 / (2 * pi * te)) te) 0.5 1e-12 && and [ alphaFc f te > 0 && alphaFc f te < 1 && alphaFc (f * 2) te > alphaFc f te | f <- [0.1, 1, 5, 30] ])
  , ("一定の速さで動くと、一定のフィルタの遅れは、ちょうど τ = 1/(2π·fc) 秒。移動平均は (点数 − 1)/2 回ぶん", and [ near (lagOf (runWay 2 f 0 1 ramp)) (1 / (2 * pi * f)) 1e-6 | f <- [0.8, 2, 5] ] && near (lagOf (runWay 1 1 0 16 ramp)) (7.5 * te) 1e-9)
  , ("止まっているときのふるえは、どの方法でも、そのままの半分より小さい", and [ jitter m < 0.5 * jitter m0 | m <- [m1, m2, m3] ] && near (jitter m0) 3 0.4)
  , ("1€ の速いときの遅れは、同じ fc の一定のフィルタの 4 割より小さい", lagMs m3 < 0.4 * lagMs m2 && lagMs m2 > 60 && lagMs m3 > 0)
  , ("動かない信号は、そのまま通る", U.all (\(a, b) -> near a 123 1e-9 && near b 45 1e-9) (runWay 3 1 0.01 4 (U.replicate 50 (123, 45))))
  , ("β を上げるほど、速いときの遅れは短くなる", let ls = [ lagMs (measure p9 (runWay 3 1 bt 1 q9)) | bt <- [0, 0.004, 0.012, 0.03] ] in and (zipWith (>) ls (drop 1 ls))) ]
  where
    te = 1 / rate
    (p9, q9) = tapeOf 3 9
    met k = measure p9 (runWay k fcStart betaStart winN q9)
    (m0, m1, m2, m3) = (met 0, met 1, met 2, met 3)
    same a b = U.and (U.zipWith (\(u, v) (s, t) -> near u s 1e-9 && near v t 1e-9) a b)
    ramp = U.generate 3000 (\i -> (300 * i2d i * te, 0))
    lagOf y = (fst (U.last ramp) - fst (U.last y)) / 300

-- ==================================================
-- ここから下は「入力の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（電子部品とガラス：深い青緑の基板、銅の線、乳白のガラス、レモン色の信号）
type RGB = (Float, Float, Float)

milk, pale, ink, teal, copper, orange', lemon, plum, skyb, okc, badc, dimc, panelc, linec :: RGB
milk = (226, 237, 234)                        -- 背景（乳白のガラス）
pale = (222, 240, 236)                        -- 暗い所の文字
ink = (14, 50, 58)                            -- 文字
teal = (16, 108, 114)
copper = (184, 92, 44)
orange' = (244, 160, 108)                     -- 暗い所の銅色
lemon = (240, 214, 66)
plum = (126, 82, 140)
skyb = (56, 122, 178)
okc = (16, 116, 78)
badc = (192, 40, 46)
dimc = (76, 100, 104)
panelc = (247, 252, 250)
linec = (184, 207, 203)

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

box, panelBox :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の、角のまるいパネル
box x y w h = panelR 6 x y w h
panelBox x y w h = panelR 14 x y w h

panelR :: Float -> Float -> Float -> Float -> Float -> Picture
panelR r x y w h = Pictures [Color (col panelc) (Polygon ps), Color (col linec) (poly ps)]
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

argMin :: [Double] -> Int                     -- 最小の番号（同点なら小さい番号）
argMin = argMax . map negate

fmod :: Double -> Double -> Double            -- 割った余り（正の数どうし）
fmod a b = a - b * i2d (floorI (a / b))

smooth01 :: Double -> Double                  -- なめらかに 0 → 1
smooth01 u0 = let u = clampv u0 0 1 in u * u * (3 - 2 * u)

-- 乳白のガラスの机（ふつうの大きさのときは 1 回だけ作って使いまわす）
milkBg :: Env -> Picture
milkBg env = if envW env == 1280 && envH env == 800 then milk1280 else milkOf (envW env) (envH env)

milk1280 :: Picture
milk1280 = milkOf 1280 800

milkOf :: Float -> Float -> Picture
milkOf w h = gradPoly 60 (0, 0) (w, h) (col . tone) [(0, 0), (w, 0), (w, h), (0, h)]
  where c0 = mixCol milk (255, 255, 255) 0.85
        c1 = mixCol milk (232, 242, 239) 0.2
        c2 = mixCol milk (176, 204, 200) 0.55
        tone t = if t < 0.5 then mixCol c0 c1 (t * 2) else mixCol c1 c2 (t * 2 - 1)

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ boxA 255 copper 0 20 12 26, say t 30 41 ink 21 L, sayFit s 30 66 dimc 14 L (envW env - 60) ]

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: back to auto)") (envW env - 40) (envH env - 14) (if on then copper else dimc) 14 R

-- 直線にそって色の変わる、へこみのない形：p0 で tone 0、p1 で tone 1（n 本の帯に切って塗る）
gradPoly :: Int -> (Float, Float) -> (Float, Float) -> (Double -> Color) -> [(Float, Float)] -> Picture
gradPoly n (ax, ay) (bx, by) tone ps = Pictures [ Color (tone (clampv (f2d (tMin + (i2f k + 0.5) * dt)) 0 1)) (Polygon q) | k <- [0 .. n - 1], let q = band (tMin + i2f k * dt) (tMin + i2f (k + 1) * dt + over), length q > 2 ]
  where
    (dx, dy) = (bx - ax, by - ay)
    l2 = max 1e-6 (dx * dx + dy * dy)
    tOf (x, y) = ((x - ax) * dx + (y - ay) * dy) / l2
    ts = map tOf ps
    tMin = foldl' min 1e9 ts
    dt = (foldl' max (-1e9) ts - tMin) / i2f n
    over = 0.6 / sqrt l2                      -- つぎ目が見えないように、少し重ねる
    band t0 t1 = cutBy (\p -> t1 - tOf p) (cutBy (\p -> tOf p - t0) ps)

cutBy :: ((Float, Float) -> Float) -> [(Float, Float)] -> [(Float, Float)]    -- へこみのない形のうち、f ≥ 0 の側だけを残す
cutBy f ps
  | all (\(_, v) -> v >= 0) qs = ps
  | otherwise = concat (zipWith edge qs (drop 1 qs ++ take 1 qs))
  where
    qs = [ (p, f p) | p <- ps ]
    edge (p@(x1, y1), a) ((x2, y2), b)
      | a >= 0 = if b >= 0 then [p] else [p, mid]
      | b >= 0 = [mid]
      | otherwise = []
      where t = a / (a - b)
            mid = (x1 + (x2 - x1) * t, y1 + (y2 - y1) * t)

motionOf, releaseOf :: Event -> Bool          -- マウスが動いた、左ボタンを離した
motionOf ev = case ev of { EventMotion _ -> True; _ -> False }
releaseOf ev = case ev of { EventKey (MouseButton LeftButton) Up _ _ -> True; _ -> False }

mouseP :: Env -> (Float, Float)               -- いまのマウスの位置（p5.js の mouseX, mouseY）
mouseP env = mouseXY env (envMouse env)

plateOf :: Env -> (Float, Float, Float, Float)   -- 左の基板の、左・上・幅・高さ
plateOf env = (40, 90, envW env * 0.6, envH env - 138)

sideOf :: Env -> (Float, Float)               -- 右の列の、左の端と幅
sideOf env = let x = 40 + envW env * 0.6 + 46 in (x, envW env - x - 40)

putSide :: Float -> Float -> Float -> RGB -> Float -> String -> RGB -> Float -> String -> Picture   -- 左に名前、右に値
putSide rx rw y c1 s1 a c2 s2 b = Pictures [sayFit a rx y c1 s1 L (rw - textW b (max 14 s2) - 8), say b (rx + rw) y c2 s2 R]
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

rndRange :: Double -> Double -> Rand Double   -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd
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
-- ---- 形の道具（だ円・弧・曲線・ぼけた光）
ell :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture      -- 塗っただ円（透明度、色、中心、横と縦の直径）
ell a c x y w h = if w > 0.01 && h > 0.01 then Color (colA a c) (Translate x y (Scale 1 (h / w) (disc (w / 2)))) else Blank

arcPts :: Float -> Float -> Float -> Float -> Double -> Double -> [(Float, Float)]   -- だ円の弧の点（角度 a → b、y は下向き）
arcPts x y w h a b = [ (x + w / 2 * d2f (cos t), y + h / 2 * d2f (sin t)) | k <- [0 .. n], let t = a + (b - a) * i2d k / i2d n ]
  where n = max 6 (min 48 (ceiling (abs (b - a) * (4 + sqrt (max 1 (f2d (max w h) / 2))) / 2.2))) :: Int

ellL :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture         -- だ円の線（透明度、太さ、色）
ellL a wt c x y w h = linePA a wt c (arcPts x y w h 0 (2 * pi))

bez :: Int -> (Float, Float) -> (Float, Float) -> (Float, Float) -> (Float, Float) -> [(Float, Float)]   -- 3 次のベジエ曲線の点（n + 1 個）
bez n (x0, y0) (x1, y1) (x2, y2) (x3, y3) = [ (f x0 x1 x2 x3, f y0 y1 y2 y3) | k <- [0 .. n], let { u = i2f k / i2f n; v = 1 - u; f p q r s = v * v * v * p + 3 * v * v * u * q + 3 * v * u * u * r + u * u * u * s } ]

polyA :: Float -> RGB -> [(Float, Float)] -> Picture                     -- 塗った多角形（へこみのない形）
polyA a c ps = Color (colA a c) (Polygon ps)

capSeg :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture       -- 端のまるい太い線
capSeg a wt c x1 y1 x2 y2 = Pictures [ seg a wt c x1 y1 x2 y2, dotA a c x1 y1 wt, dotA a c x2 y2 wt ]

turnAt :: Float -> Float -> Double -> [Picture] -> Picture               -- (x, y) へ動かして、角度 th だけ回す（p5.js の translate と rotate）
turnAt x y th ps = Translate x y (Rotate (d2f (negate th * 180 / pi)) (Pictures ps))

softDot :: Float -> Float -> Float -> RGB -> Double -> Picture           -- ふちのぼけた光（中心の強さ a 0〜1、半径 r）
softDot x y r c a = if r < 0.5 || not (a > 0.003) then Blank else Translate x y (Pictures [ Color (withA (d2f al) (col c)) (disc (r * i2f (n - k) / i2f n)) | k <- [0 .. n - 1], let { t j = min 0.98 a * (i2d j + 0.5) / i2d n; before = if k == 0 then 0 else t (k - 1); al = (t k - before) / (1 - before) } ])
  where n = max 8 (min 22 (floor (r / 7))) :: Int

gradBox :: Float -> Float -> Float -> Float -> RGB -> RGB -> Picture     -- 上から下へ色の変わる四角
gradBox x y w h a b = Pictures [ Color (col (mixCol a b ((i2d k + 0.5) / i2d n))) (Polygon [(x, t), (x + w, t), (x + w, t + dh + e), (x, t + dh + e)]) | k <- [0 .. n - 1], let { t = y + dh * i2f k; e = if k == n - 1 then 0 else 0.6 } ]
  where n = max 4 (min 28 (floor (h / 9))) :: Int
        dh = h / i2f n

under :: RGB -> Float -> [(Float, Float)] -> Picture                     -- 曲線 ps（左から右）より下、y = yb までを塗る
under c yb ps = Color (col c) (Pictures (zipWith (\(x1, y1) (x2, y2) -> Polygon [(x1, y1), (x2 + 0.5, y2), (x2 + 0.5, yb), (x1, yb)]) ps (drop 1 ps)))
-- ---- 切りぬき：絵を、へこみのない枠の中だけに（gloss には切りぬきがないので、形を 1 つずつ枠で切る）
clipBox :: Float -> Float -> Float -> Float -> Float -> [Picture] -> Picture         -- 角のまるい枠
clipBox x y w h r = clipTo (x + r, y + r, x + w - r, y + h - r) (roundPts r x y w h)

type Aff = (Float, Float, Float, Float, Float, Float)                    -- 点の移し方 (x, y) → (a·x + c·y + e, b·x + d·y + f)

clipTo :: (Float, Float, Float, Float) -> [(Float, Float)] -> [Picture] -> Picture   -- safe：かならず中にある四角、region：枠の点（どちら回りでもよい）
clipTo (sx0, sy0, sx1, sy1) region pics = Pictures (concatMap (go (1, 0, 0, 1, 0, 0) id black) pics)
  where
    (mx, my) = (sum (map fst region) / i2f (max 1 (length region)), sum (map snd region) / i2f (max 1 (length region)))
    sides = [ \(px, py) -> s * (nx * (px - x1) + ny * (py - y1)) + 0.01
            | ((x1, y1), (x2, y2)) <- zip region (drop 1 region ++ take 1 region), let { nx = y1 - y2; ny = x2 - x1 }, nx * nx + ny * ny > 1e-6, let s = if nx * (mx - x1) + ny * (my - y1) >= 0 then 1 else -1 ]
    inner (px, py) = px >= sx0 && px <= sx1 && py >= sy0 && py <= sy1 || all (\f -> f (px, py) >= 0) sides
    cut ps = foldl' (\q f -> if null q then q else cutBy f q) ps sides
    ap (a, b, c, d, e, f) (x, y) = (a * x + c * y + e, b * x + d * y + f)
    fillC c ps = [ Color c (Polygon q) | let q = cut ps, length q > 2 ]
    go :: Aff -> (Picture -> Picture) -> Color -> Picture -> [Picture]
    go m@(a, b, c, d, e, f) wrap co p = case p of
      Pictures ps -> concatMap (go m wrap co) ps
      Color co' q -> go m (wrap . Color co') co' q
      Translate x y q -> go (let (e', f') = ap m (x, y) in (a, b, c, d, e', f')) (wrap . Translate x y) co q
      Scale x y q -> go (a * x, b * x, c * y, d * y, e, f) (wrap . Scale x y) co q
      Rotate t q -> let { th = t * pi / 180; cs = cos th; sn = sin th } in go (a * cs - c * sn, b * cs - d * sn, a * sn + c * cs, b * sn + d * cs, e, f) (wrap . Rotate t) co q
      Polygon ps -> let qs = map (ap m) ps in if all inner qs then [wrap p] else fillC co qs
      Line ps -> let qs = map (ap m) ps in if all inner qs then [wrap p] else [ Color co (Line [u, v]) | (u0, v0) <- zip qs (drop 1 qs), (u, v) <- cutLine u0 v0 ]
      ThickCircle r t ->
        let ro = r + t / 2
            ri = r - t / 2
            ex = ro * sqrt (a * a + c * c)
            ey = ro * sqrt (b * b + d * d)
            n = max 12 (min 56 (round (2.2 * sqrt (max ex ey) + 8))) :: Int
            pt q k = let th = 2 * pi * i2f k / i2f n in ap m (q * cos th, q * sin th)
        in if all inner [(e - ex, f - ey), (e + ex, f - ey), (e + ex, f + ey), (e - ex, f + ey)] then [wrap p]
           else if ri < 0.3 then fillC co [ pt ro k | k <- [0 .. n - 1] ]
           else concat [ fillC co [pt ro k, pt ro (k + 1), pt ri (k + 1), pt ri k] | k <- [0 .. n - 1] ]
      Blank -> []
      _ -> [wrap p]
    cutLine u v = case foldl' part (0, 1) sides of
      (t0, t1) | t0 < t1 -> [(on t0, on t1)]
      _ -> []
      where
        on t = (fst u + (fst v - fst u) * t, snd u + (snd v - snd u) * t)
        part (t0, t1) s = let { p = s u; q = s v; t = p / (p - q) } in if p >= 0 && q >= 0 then (t0, t1) else if p < 0 && q < 0 then (1, 0) else if p < 0 then (max t0 t, t1) else (t0, min t1 t)
-- ---- 絵の道具：基板・ガラスのボタン・指・矢印
boardBox :: Float -> Float -> Float -> Float -> [Picture] -> Picture      -- 基板の上に絵 ps を描く
boardBox x y w h ps = Pictures (bg : ps ++ [frameR 1.5 linec 16 x y w h])
  where bg = if abs (x - 40) + abs (y - 90) + abs (w - 768) + abs (h - 662) < 0.1 then boardBig else boardBg x y w h

boardBig :: Picture                           -- ふつうの大きさのときは、1 回だけ作って使いまわす
boardBig = boardBg 40 90 768 662

boardBg :: Float -> Float -> Float -> Float -> Picture   -- 深い青緑の板と、銅の配線、はんだの点
boardBg x y w h = Pictures [ gradPoly 40 (x, y) (x + w, y + h) (col . mixCol (16, 76, 82) (6, 40, 48)) (roundPts 16 x y w h), clipBox x y w h 16 (concatMap wire [0 .. 8]) ]
  where
    wire :: Int -> [Picture]
    wire i = [ linePA 43 3 cu [(x - 5, b), (a, b), (a + 39, b + d * 39), (a + 39, if d > 0 then y + h + 5 else y - 5)], dotA 61 cu a b 12 ]
      where { a = x + w * d2f (fmod (i2d i * 0.618 + 0.05) 1); b = y + h * d2f (fmod (i2d i * 0.382 + 0.12) 1); d = if odd i then 1 else -1 }
    cu = (206, 132, 82)

glassKey :: Float -> Float -> Float -> Float -> Double -> Float -> Picture   -- ガラスのボタン（on = 光り方 0〜1、r = 角のまるみ）
glassKey x y w h on r = Pictures (
  [ roundA (d2f (34 * on)) lemon (r + g) (x - g) (y - g) (w + 2 * g) (h + 2 * g) | on > 0.02, g <- [12, 9, 6, 3] ]
  ++ [ roundA 236 (mixCol (206, 228, 224) lemon on) r x y w h, roundA 110 (255, 255, 255) (r - 2) (x + 3) (y + 3) (w - 6) (max 2 (h * 0.3)) ])

fingerAt :: Float -> Float -> Bool -> Float -> Picture   -- ガラスごしに見る指先（down = 押している、s = 大きさ）
fingerAt x y down s = Pictures (
  (if down then [ softDot x y (46 * s) lemon 0.75, ringAt 255 2.5 lemon x y (42 * s) ] else [])
  ++ [ ell 60 (0, 20, 24) (x + 3) (y + (if down then 2 else 8)) (28 * s) (30 * s), ell (if down then 245 else 190) (238, 196, 160) x y (27 * s) (30 * s), ell 170 (255, 236, 220) x (y - 5 * s) (15 * s) (13 * s) ])

arrowCur :: Float -> Float -> Float -> RGB -> Picture    -- 矢印のカーソル（先が (x, y)）。へこんだ形なので、3 角と 4 角に分けて塗る
arrowCur x y s c = Pictures [ Color (col c) (Pictures (map (Polygon . map p) [[o, b, e], [o, e, k], [o, k, m], [e, f, g, k]])), lineP 1.6 ink (map p [o, b, e, f, g, k, m, o]) ]
  where { p (a, q) = (x + a * s, y + q * s); o = (0, 0); b = (0, 17); e = (4, 13.4); f = (7, 19.6); g = (9.8, 18.3); k = (6.9, 12.3); m = (12.3, 12) }

inBox :: (Float, Float) -> (Float, Float, Float, Float) -> Bool
inBox (px, py) (x, y, w, h) = px >= x && px <= x + w && py >= y && py <= y + h

dashA :: Float -> Float -> RGB -> Float -> Float -> [(Float, Float)] -> Picture   -- 点線の折れ線（線 on、すき間 off）
dashA a wt c on off = Pictures . go 0
  where
    go ph (p@(x1, y1) : q@(x2, y2) : rest)
      | l < 1e-4 = go ph (p : rest)
      | otherwise = [ seg a wt c (x1 + (x2 - x1) * u / l) (y1 + (y2 - y1) * u / l) (x1 + (x2 - x1) * v / l) (y1 + (y2 - y1) * v / l) | k <- [0 .. floor ((ph + l) / per) :: Int], let { u = max 0 (i2f k * per - ph); v = min l (i2f k * per + on - ph) }, v > u ] ++ go (wrapF per (ph + l)) (q : rest)
      where l = dist2 p q
    go _ _ = []
    per = on + off

roundLine :: Float -> RGB -> [(Float, Float)] -> Picture  -- 角のまるい太い折れ線
roundLine wt c ps = Pictures (lineP wt c ps : [ dotA 255 c x y wt | (x, y) <- ps ])

pieRing :: Float -> RGB -> Float -> Float -> Float -> Double -> Picture   -- 上から右まわりに、frac（0〜1）だけうまる輪（直径 d）
pieRing wt c x y d frac = if frac > 0.01 then linePA 255 wt c (arcPts x y d d (-pi / 2) (-pi / 2 + 2 * pi * min 1 frac)) else Blank

legend :: Float -> Float -> [(RGB, String)] -> Picture
legend x y its = Pictures [ Pictures [seg 255 3 c x yy (x + 18) yy, sayFit s (x + 26) (yy + 5) ink 14 L 360] | (i, (c, s)) <- ixs its, let yy = y + 20 * i2f i ]

minJerk :: Double -> Double                   -- なめらかな動き 0 → 1（10u³ − 15u⁴ + 6u⁵）
minJerk u0 = let u = clampv u0 0 1 in u * u * u * (10 - 15 * u + 6 * u * u)
-- ---- 点と線（計算は Double。線は Stroke = 点の並び）
type Pt = (Double, Double)
type Stroke = U.Vector Pt

hyp :: Pt -> Pt -> Double                     -- 2 点のへだたり
hyp (a, b) (c, d) = sqrt ((a - c) * (a - c) + (b - d) * (b - d))

mixPt :: Pt -> Pt -> Double -> Pt             -- 2 点のあいだ
mixPt (a, b) (c, d) u = (a + (c - a) * u, b + (d - b) * u)
-- ---- 1€ フィルタ（β = 0 なら、ただの一定の低域フィルタ）
alphaFc :: Double -> Double -> Double         -- 境目の周波数 fc と、測る間隔 te [秒] → 新しい値をまぜる割合
alphaFc fc te = let tau' = 1 / (2 * pi * fc) in 1 / (1 + tau' / te)

data Euro = Euro { euOn :: !Bool, euX, euRaw, euDx :: !Double }

euroNew :: Euro
euroNew = Euro False 0 0 0

euroNext :: Double -> Double -> Double -> Euro -> Double -> Euro   -- 間隔、はじめの fc、β、いまの状態、測った値 → 次の状態（euX がならした値）
euroNext te mincut beta f x
  | not (euOn f) = Euro True x x 0
  | otherwise = Euro True (euX f + alphaFc fc te * (x - euX f)) x dx
  where
    dx = euDx f + alphaFc 1 te * ((x - euRaw f) / te - euDx f)
    fc = mincut + beta * abs dx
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
drawSelfTest env = say (selfTestLine selfTest) 30 (envH env - 14) (if all snd selfTest then okc else badc) 14 L
