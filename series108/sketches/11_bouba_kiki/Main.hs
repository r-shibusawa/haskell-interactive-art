-- ============================================
-- 11 ブーバとキキ ─ 丸い形ととがった形。「ブーバ」と「キキ」という名前をつけるなら、どちらがどちら？
-- 形と音の「とがり」を、同じ考え方の数ではかる：変化が一か所に集まっているほど 1 に近い。
--   とがり = 1 − (∫|変化| )² ÷ (長さ × ∫変化²)　　形なら、変化 = 輪かくの曲がり。音なら、変化 = 音の大きさの動き
-- 音のほうは、高い成分の多さ（スペクトルの重心）と半分ずつ平均する（この教材で決めた模型）。
-- 多くの言語の話者で、とがった形と「キキ」が結びつくと報告されている。ただし、起こりにくい例の報告もある。
-- ← → 形のとがり　↑↓ 音のとがり　M 音を形に合わせる　1 2 両はし　A 自動　R はじめから　Q 音　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Art.Runtime (isTestMode)
import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (SomeException, try)
import Control.Monad (forM_, unless, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (foldl')
import Data.Maybe (fromMaybe)
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

fsA :: Double                                 -- 音の細かさ [点/秒]
fsA = 16384

nSnd, nOut :: Int
nSnd = 8192                                   -- 音の長さ（0.5 秒）
nOut = 720                                    -- 輪かくの点の数

groups :: [(String, Double)]                  -- ★ 「合う組」をえらぶ割合（合成の評価者に植えた値）
groups = [("Group A (clear link)", 0.88), ("Group B (weak link)", 0.56)]

data Heard = Heard { hC, hHi, hSud, hAll :: !Double, hEnv :: !Vec }   -- 重心、高い成分、急な変化、音のとがり、音の大きさの動き

data World = World { wCom :: !Com, wSp, wSq, wVis, wClock :: !Double, wLast :: !Int, wX :: !Vec, wHeard :: !Heard }

start11 :: World
start11 = hear (World com0 0.1 (matchSound (shapeIdx (outline 0.1))) 0.1 0 (-1) U.empty (Heard 0 0 0 0 U.empty))

panels :: [[Int]]
panels = [ people p 120 (40 + i) | (i, (_, p)) <- zip [0 ..] groups ]

outline :: Double -> U.Vector P2              -- 輪かく：丸いこぶの形と、とがった星の形をまぜる（s = 0〜1）
outline s = U.generate nOut one
  where
    one i = (r * cos t, r * sin t)
      where
        t = 2 * pi * i2d i / i2d nOut
        blob = 0.8 + 0.13 * cos (5 * t + 0.4) + 0.05 * cos (3 * t)
        q = let v = 9 * t / (2 * pi) in v - i2d (floorI v)
        tip = 1 - 2 * min q (1 - q)
        star = 0.42 + (0.5 + 0.1 * cos (2 * t + 1)) * tip ** 1.25
        r = mixv blob star s

crowd :: U.Vector P2 -> Double -> Double      -- (変化の量, 区間の長さ) の列から「集まりぐあい」
crowd c len = if b > 0 then 1 - a * a / (len * b) else 0
  where
    a = U.sum (U.map (abs . fst) c)
    b = U.sum (U.map (\(v, l) -> if l > 0 then v * v / l else 0) c)

shapeIdx :: U.Vector P2 -> Double             -- 輪かくの曲がりの集まりぐあい（円なら 0）
shapeIdx p = crowd (U.map (\(t, l, _) -> (t, l)) c) (U.sum (U.map (\(_, _, l) -> l) c))
  where
    n = U.length p
    c = U.generate n (\i -> let
      { (ax, ay) = U.unsafeIndex p ((i + n - 1) `rem` n); (bx, by) = U.unsafeIndex p i; (dx, dy) = U.unsafeIndex p ((i + 1) `rem` n)
      ; ux = bx - ax; uy = by - ay; vx = dx - bx; vy = dy - by; l1 = hypot ux uy; l2 = hypot vx vy } in (atan2 (ux * vy - uy * vx) (ux * vx + uy * vy), (l1 + l2) / 2, l2))

voice :: Double -> Vec                        -- 2 つの音節の声のような音（q = 0 ブーバ風、1 キキ風）
voice q = U.generate nSnd one
  where
    f0 = mixv 150 260 q
    form = 420 * 2 ** (2.7 * q)
    at = 0.11 * 0.04 ** q
    dk = mixv 0.12 0.045 q
    am = U.fromList [ (2 * pi * k * f0, exp (-0.5 * sq (logBase 2 (k * f0 / form) / 0.55)) + 0.25 / (k * k) * (1 - q)) | k <- takeWhile (\v -> v * f0 < 6500) [1 ..] ]
    tot = U.sum (U.map snd am)
    sd = seedOf 9
    one i = e * (0.9 * s / tot * 2.2 + 0.35 * q * nz * exp (negate u / 0.012))
      where
        t = i2d i / fsA
        u = if t >= 0.25 then t - 0.25 else t
        e = if u < at then sq (sin (pi / 2 * (u / at))) else exp (negate (sq ((u - at) / dk)))
        nz = 2 * uniAt sd i - 1
        s = if e > 1e-4 then U.foldl' (\z (w, a) -> z + a * sin (w * t)) 0 am else 0

soundIdx :: Vec -> Heard
soundIdx x = Heard c hi sud (0.5 * hi + 0.5 * sud) env
  where
    c = centroidOf (powerSpec x fsA)
    hi = clampv (logBase 2 (c / 250) / logBase 2 (4000 / 250)) 0 1
    env = U.generate ((U.length x - 144) `div` 48 + 1) (\i -> sqrt (U.sum (U.map sq (U.slice (i * 48) 144 x)) / 144))
    d = U.zipWith (\a b -> (b - a, 1)) env (U.drop 1 env)
    sud = crowd d (i2d (U.length d))

tabS :: Vec                                   -- 0〜1 の 21 の音の、とがり（はじめに 1 回だけ作る）
tabS = U.generate 21 (\i -> hAll (soundIdx (voice (i2d i / 20))))

matchSound :: Double -> Double                -- 表から、とがりが v の音をさがす
matchSound v
  | v <= ix tabS 0 = 0
  | v >= ix tabS 20 = 1
  | otherwise = let i = headOr 19 [ k | k <- [0 .. 19], not (ix tabS (k + 1) < v) ] in (i2d i + (v - ix tabS i) / (ix tabS (i + 1) - ix tabS i)) / 20

people :: Double -> Int -> Int -> [Int]
people p n seed = [ if uniAt (seedOf seed) i < p then 1 else 0 | i <- [0 .. n - 1] ]

hear :: World -> World
hear w = let x = voice (wSq w) in w { wX = x, wHeard = soundIdx x }

sound :: World -> [Snd]
sound w = [Buf (wX w) fsA 0.6 0]

main :: IO ()
main = runSketch (sketch "108-11 Bouba and kiki" start11)
  { skBack  = col linenC
  , skStart = \_ -> printSelfTest selfTest >> pure start11
  , skStep  = \_ dt w -> runW wCom w (step (secs dt) w)
  , skDraw  = draw
  , skEvent = event }

step :: Double -> World -> (World, [Snd])
step dt w0 = (w2 { wVis = mixv (wVis w2) (wSp w2) (follow 5 dt) }, [ s | new, s <- sound w2 ])
  where
    w1 = w0 { wClock = wClock w0 + dt }
    k = floorI (wClock w1 / 3.5)
    new = cAuto (wCom w1) && k /= wLast w1
    w2 | not new = w1
       | k `mod` 7 == 6 = hear w1 { wLast = k, wSp = 0.95, wSq = 0.02 }
       | otherwise = let s = at' [0.02, 0.95, 0.3, 0.7, 0, 1] (k `mod` 7) 0 in hear w1 { wLast = k, wSp = s, wSq = matchSound (shapeIdx (outline s)) }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Bouba and kiki: spiky shapes, spiky sounds"
      "left/right: spiky shape   up/down: spiky sound   M: match the sound   1 2: extremes   A: auto   R: restart   Q: sound   S: save"
    -- 左：形（中心からの三角に分けてぬる）
  , Pictures [ Color (col (mixCol cS linenC (i2d k * 0.2))) (Pictures [ Polygon [(cx, cy), at2 k p, at2 k q] | (p, q) <- zip o (drop 1 o ++ take 1 o) ]) | k <- [4, 3 .. 0 :: Int] ]
  , txtC 20 cS cx (cy + r + 44) ("shape: " ++ fmtN si 2)
    -- 中：音（1 音節目と 2 音節目の波を、輪かくのように上下に描く）
  , panelBox mx 104 mw (2 * r + 16)
  , fillArea (col aC) [ (mx + 16 + (mw - 32) * i2f i / i2f (max 1 (U.length e - 1)), cy - v, cy + v) | (i, q) <- zip [0 ..] (U.toList e), let v = d2f (q / top) * r * 0.72 ]
  , txt 14 dimC (mx + 16) 128 "loudness (0.5 s, 2 syllables)"
  , txt 14 dimC (mx + 16) (104 + 2 * r - 16) ("centroid " ++ fmtN (hC ai) 0 ++ " Hz (high part " ++ fmtN (hHi ai) 2 ++ ")")
  , txt 14 dimC (mx + 16) (104 + 2 * r + 4) ("sudden change " ++ fmtN (hSud ai) 2)
  , txtC 20 aC (mx + mw / 2) (cy + r + 44) ("sound: " ++ fmtN (hAll ai) 2)
    -- 右：形と音の地図
  , plotAxes g "spiky sound (on the band = match)" "spiky shape" [0, 0.5, 1] [0, 0.5, 1]
  , Pictures [ Color (col (mixCol panelC ochreC (exp (negate (sq ((i2d i - i2d j) / 20)) / 0.02) * 0.5))) (rectTL (gX g (i2d i / 20)) (gY g (i2d (j + 1) / 20)) (gw g / 20 + 0.5) (gh g / 20 + 0.5)) | i <- [0 .. 19 :: Int], j <- [0 .. 19 :: Int] ]
  , dotAt g (col fC) 20 si (hAll ai)
  , (if si > 0.45 then txtR else txt) 14 fC (gX g si + (if si > 0.45 then -16 else 16)) (gY g (hAll ai) + 5) (if far < 0.12 then "match" else "gap " ++ fmtN far 2)
    -- 下：合成の評価者の答え
  , txt 14 inkC 30 y1 "120 synthetic raters each. Dark = put the bouba sound with the round shape, kiki with the spiky one"
  , Pictures (zipWith3 crowdPic [0 ..] groups panels)
  , txt 14 dimC 30 y2 "Near 60 of 120 = no link. The shares are planted. Real results also differ by language, script and sounds"
  , soundBadge env (wCom w), autoBadge env (wCom w), drawSelfTest env selfTest ]
  where
    out = outline (wVis w)
    si = shapeIdx out
    ai = wHeard w
    cS = mixCol deepC terraC (wVis w)
    aC = mixCol deepC terraC (wSq w)
    r = min (envW env * 0.17) (envH env * 0.225)
    cx = 40 + r * 1.1
    cy = 116 + r
    o = [ (d2f a, d2f b) | i <- [0, 4 .. nOut - 1], Just (a, b) <- [out U.!? i] ]
    at2 k (a, b) = let s = r * (0.62 + 0.11 * i2f k) in (cx + a * s, cy + b * s)
    mx = cx + r + 60
    mw = envW env * 0.3
    e = hEnv ai
    top = max 1e-9 (U.foldl' max 0 e)
    gxx = mx + mw + 70
    g = G gxx 122 (envW env - gxx - 36) (2 * r - 30) 0 1 0 1
    far = abs (si - hAll ai)
    fC = if far < 0.12 then okC else badC
    y1 = cy + r + 84
    wd = envW env / 2 - 50
    u = min (wd / 30) ((envH env - y1 - 150) / 4)
    y2 = y1 + 50 + 4 * u + 24
    crowdPic :: Int -> (String, Double) -> [Int] -> Picture
    crowdPic k (nm, _) ps = Pictures
      [ txt 14 inkC x0 (y1 + 32) (nm ++ ": " ++ show yes ++ " / 120 (" ++ fmtN (100 * i2d yes / 120) 0 ++ " %)")
      , Pictures [ Color (col (if v == 1 then (if k == 0 then terraC else deepC) else lineC)) (circleAt (x0 + (i2f (i `mod` 30) + 0.5) * (wd / 30)) (y1 + 50 + (i2f (i `div` 30) + 0.5) * u) (u * 0.72)) | (i, v) <- zip [0 :: Int ..] ps ] ]
      where { x0 = 30 + i2f k * (envW env / 2 - 10); yes = sum ps }

event :: Env -> Event -> World -> IO World
event env ev w = case (clickOf env ev, keyOf ev) of
  (Just _, _) -> let c = firstClick (wCom w) in again w { wCom = if cOn (wCom w) then manual c else c }
  (_, Just (KC 'q')) -> let q = w { wCom = toggleSound (wCom w) } in if cOn (wCom q) then again q else done (q, [])
  (_, Just k) -> fromMaybe (key k) (commonKey "bouba_kiki" env k wCom (\c q -> q { wCom = c }) (const start11) draw w)
  _ -> pure w
  where
    done = runW wCom w
    again q = done (q, sound q)
    hand q = q { wCom = manual (wCom q) }
    new q = again (hear (hand q))
    key k = case k of
      KL -> pure (hand w { wSp = max 0 (wSp w - 0.05) })
      KR -> pure (hand w { wSp = min 1 (wSp w + 0.05) })
      KU -> new w { wSq = min 1 (wSq w + 0.05) }
      KD -> new w { wSq = max 0 (wSq w - 0.05) }
      KC 'm' -> new w { wSq = matchSound (shapeIdx (outline (wSp w))) }
      KC '1' -> new w { wSp = 0, wSq = 0 }
      KC '2' -> new w { wSp = 1, wSq = 1 }
      _ -> pure w

-- ---------- やってみよう ----------
-- 1. 1 と 2 を見て（聞いて）、名前をつけよう。となりの人と同じになった？
-- 2. とがった形に、わざと丸い音を合わせよう。変な感じがする？　しない人もいる？
-- 3. ロゴやキャラクターの名前で、形と音が合っている例・合っていない例をさがそう
-- 4. ★ 星の角の数 9 を 5 や 20 に変えると、とがりの数はどう変わる？　見た目の感じと合う？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("円のとがりは 0", near (shapeIdx (U.generate nOut (\i -> let t = 2 * pi * i2d i / i2d nOut in (cos t, sin t)))) 0 1e-6)
  , ("形のとがりは、星に近づくほど大きい（0〜1 の中）", all (\q -> q >= 0 && q <= 1) v && rising v && lastOr 0 v - headOr 0 v > 0.35)
  , ("大きさ・向き・場所を変えても、形のとがりは同じ", near (shapeIdx (U.map (\(a, b) -> (3 * a * 0.6 - 3 * b * 0.8 + 5, 3 * a * 0.8 + 3 * b * 0.6 - 2)) (outline 0.5))) (at' v 2 0) 1e-6)
  , ("音のとがりも、キキ風に近づくほど大きい", rising (map hAll a) && hAll a4 - hAll a0 > 0.35)
  , ("重心も急な変化も、キキ風のほうが大きい", hC a4 > 3 * hC a0 && hSud a4 > hSud a0 + 0.15)
  , ("音を小さくしても、音のとがりは同じ", let q = voice 0.6 in near (hAll (soundIdx q)) (hAll (soundIdx (U.map (* 0.2) q))) 1e-6)
  , ("まん中のとがりに合わせた音は、とがりの差が 0.03 以内", rising (U.toList tabS) && near (hAll (soundIdx (voice (matchSound t)))) t 0.03)
  , ("合成の評価者の割合は、植えた値に近い（4000 人、±0.03）", near (share 0.88) 0.88 0.03 && near (share 0.56) 0.56 0.03) ]
  where
    v = [ shapeIdx (outline s) | s <- [0, 0.25, 0.5, 0.75, 1] ]
    a = [ soundIdx (voice q) | q <- [0, 0.25, 0.5, 0.75, 1] ]
    none = Heard 0 0 0 0 U.empty
    (a0, a4) = (headOr none a, lastOr none a)
    rising q = and (zipWith (<) q (drop 1 q))
    t = 0.5 * (ix tabS 0 + ix tabS 20)
    share p = i2d (sum (people p 4000 3)) / 4000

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

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

lastOr :: a -> [a] -> a
lastOr d xs = if null xs then d else last xs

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

-- 有効数字 k 桁の整数 n と 10 の指数 e（|v| ≈ n × 10^(e − k + 1)）
digitsOf :: Int -> Double -> (Integer, Int)
digitsOf k v
  | n1 >= top = (n1 `div` 10, e1 + 1)
  | otherwise = (n1, e1)
  where
    a = toRational (abs v)
    top = 10 ^ k :: Integer
    pick e = (floor (a / (10 ^^ (e - k + 1)) + 1 / 2) :: Integer, e)
    e0 = floor (logBase 10 (abs v)) :: Int
    (n1, e1) = case pick e0 of
      (n, e) | n >= top -> pick (e + 1)
             | n < top `div` 10 -> pick (e - 1)
             | otherwise -> (n, e)

-- 有効数字 k 桁に丸めた数（JavaScript の +v.toPrecision(k)）
roundPrec :: Int -> Double -> Double
roundPrec k v
  | not (isFin v) || v == 0 = 0
  | otherwise = let (n, e) = digitsOf k v in signum v * fromRational (fromIntegral n * 10 ^^ (e - k + 1))

-- 目もりの数字（有効数字 3 桁、小数 2 桁まで。うしろの 0 は書かない）
tickN :: Double -> String
tickN v = if '.' `elem` s then dropEnd (== '.') (dropEnd (== '0') s) else s
  where s = fmtN (roundPrec 3 v) 2
        dropEnd p = reverse . dropWhile p . reverse

-- 目標へ近づく割合（1 秒あたり k の速さ。フレームの長さによらない）
follow :: Double -> Double -> Double
follow k dt = 1 - exp (negate dt * k)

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

-- ---- 統計の小さな道具
dotV :: Vec -> Vec -> Double
dotV a b = U.sum (U.zipWith (*) a b)

-- ---- 信号の道具：高速フーリエ変換（長さは 2 のべき乗）、スペクトル
-- 回転の表：長さ n（2 のべき乗）の cos と −sin
twiddle :: Int -> (Vec, Vec)
twiddle n = (U.generate h (\k -> cos (2 * pi * i2d k / i2d n)), U.generate h (\k -> negate (sin (2 * pi * i2d k / i2d n))))
  where h = n `div` 2

-- 高速フーリエ変換（re と im を、その場で書きかえる）
fftM :: (Vec, Vec) -> M.MVector s Double -> M.MVector s Double -> ST s ()
fftM (wr, wi) re im = rev 1 0 >> stage 2
  where
    n = M.length re
    rev !i !j = when (i < n) $ do
      let j' = flipBit (n `shiftR` 1) j
      when (i < j') (M.unsafeSwap re i j' >> M.unsafeSwap im i j')
      rev (i + 1) j'
    flipBit b j = if j .&. b /= 0 then flipBit (b `shiftR` 1) (j `xor` b) else j `xor` b
    stage !len = when (len <= n) $ do
      let h = len `shiftR` 1
          sk = n `quot` len
          block !i = when (i < n) (fly i 0 >> block (i + len))
          fly !i !k = when (k < h) $ do
            let a = i + k
                b = a + h
                c = U.unsafeIndex wr (k * sk)
                s = U.unsafeIndex wi (k * sk)
            rb <- M.unsafeRead re b
            ib <- M.unsafeRead im b
            ra <- M.unsafeRead re a
            ia <- M.unsafeRead im a
            let xr = rb * c - ib * s
                xi = rb * s + ib * c
            M.unsafeWrite re b (ra - xr)
            M.unsafeWrite im b (ia - xi)
            M.unsafeWrite re a (ra + xr)
            M.unsafeWrite im a (ia + xi)
            fly i (k + 1)
      block 0
      stage (len * 2)

data Spec = Spec { spHz, spP :: !Vec }        -- 周波数とパワー

powerSpec :: Vec -> Double -> Spec            -- ハン窓をかけたパワースペクトル（fs = 1 秒あたりの点の数）
powerSpec x fs = Spec (U.generate h (\i -> i2d i * fs / i2d n)) (U.generate h (\i -> if i == 0 then 0 else sq (ix re i) + sq (ix im i)))
  where
    len = U.length x
    n = headOr 1 (dropWhile (< len) (iterate (* 2) 1))
    h = n `div` 2
    (re, im) = runST $ do
      r <- U.thaw (U.generate n (\i -> if i < len then ix x i * (0.5 - 0.5 * cos (2 * pi * i2d i / i2d len)) else 0))
      m <- M.replicate n 0
      fftM (twiddle n) r m
      (,) <$> U.unsafeFreeze r <*> U.unsafeFreeze m

centroidOf :: Spec -> Double                  -- 重心 [Hz]（パワーで重みづけた平均の周波数）
centroidOf (Spec f p) = let b = U.sum p in if b > 0 then dotV f p / b else 0

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

unitPos :: Double -> Double -> Double -> Float
unitPos v a b = d2f (clampv ((v - a) / (b - a)) (-0.02) 1.02)

gX, gY :: G -> Double -> Float
gX g v = gx g + unitPos v (gx0 g) (gx1 g) * gw g
gY g v = gy g + gh g - unitPos v (gy0 g) (gy1 g) * gh g

-- カード・題（左上）・横軸の名前（右下）・目もりの数字
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g ttl xl xt yt = Pictures
  [ panelBox (gx g) (gy g) (gw g) (gh g)
  , Pictures [ txtC 14 dimC (gX g v) (gy g + gh g + 19) (tickN v) | v <- xt ]
  , Pictures [ txtR 14 dimC (gx g - 6) (gY g v + 5) (tickN v) | v <- yt ]
  , txt 14 inkC (gx g) (gy g - 10) ttl
  , txtR 14 dimC (gx g + gw g) (gy g + gh g + 38) xl ]

-- 値 (vx, vy) の位置に直径 d の点
dotAt :: G -> Color -> Float -> Double -> Double -> Picture
dotAt g c d vx vy = Color c (circleAt (gX g vx) (gY g vy) d)

-- (x, 上の y, 下の y) の列の間をぬる（へこんだ形でも正しく出るように、たての帯に分ける）
fillArea :: Color -> [(Float, Float, Float)] -> Picture
fillArea c ps = Color c (Pictures [ Polygon [(x0, a0), (x1, a1), (x1, b1), (x0, b0)] | ((x0, a0, b0), (x1, a1, b1)) <- zip ps (drop 1 ps) ])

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

-- ---- 音の道具：波を計算して、一時フォルダーの WAV に書いてから鳴らす（Art.Sound の再生コマンドを使う）。全体の音量は小さめ
-- Buf 波・標本化周波数・音量・何秒後か　　Tone 成分・何秒後か・長さ・立ち上がり・音量
-- Bank 成分・いまの時刻・長さ・音量：鳴りつづける音の 1 かけら（かけらを順に鳴らす）
data Snd = Buf Vec Double Double Double | Tone [P2] Double Double Double Double | Bank [P2] Double Double Double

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
    in wavOf (U.generate n (\i -> sum' [ vol * get l x st (i - d) | (l, x, st, vol, d) <- ones ])) fs

render :: Snd -> (Vec, Double, Double, Double)   -- (波, 標本化周波数, 音量, 何秒後か)
render s = case s of
  Buf x fs vol late -> (x, fs, min 0.8 vol, late)
  Tone ps late dur atk vol ->                 -- atk 秒で立ち上がり、ゆっくり半分へ、最後は 0 へ
    let n = floorI (22050 * (dur * 1.4 + 0.1))
        tot = sum' (map snd ps)
        t1 = max atk (dur * 0.8)
        body t = if t < atk then t / atk else 0.5 + 0.5 * exp ((atk - t) / (dur * 0.3))
        env t = if t < t1 then body t else body t1 * exp ((t1 - t) / (dur * 0.06 + 0.01))
        qs = U.fromList [ (2 * pi * f / 22050, a / tot) | (f, a) <- ps, f <= 9000 ]
    in (U.generate n (\i -> env (i2d i / 22050) * mixAt qs (i2d i)), 22050, if tot > 0 then min 0.6 vol else 0, late)
  Bank ps now len vol ->
    let n = floorI (22050 * (len + fadeC))
        tot = sum' (map snd ps)
        qs = U.fromList [ (2 * pi * f / 22050, a / tot) | (f, a) <- ps, f <= 9000 ]
        i0 = i2d (floorI (now * 22050))       -- 時刻にそろえた位相なので、うなりの続きが次のかけらにつながる
    in (U.generate n (\i -> seam n 22050 i * mixAt qs (i0 + i2d i)), 22050, if tot > 0 then min 0.6 vol else 0, 0)
  where
    mixAt qs i = U.foldl' (\q (w, a) -> q + a * sin (w * i)) 0 qs
    seam n fs i = clampv (min (i2d i) (i2d (n - 1 - i)) / (fadeC * fs)) 0 1

wavOf :: Vec -> Double -> BB.Builder          -- 16 ビット・モノラルの WAV
wavOf x fs = mconcat
  [ BB.string7 "RIFF", w32 (36 + bytes), BB.string7 "WAVEfmt ", w32 16, BB.word16LE 1, BB.word16LE 1, w32 rate, w32 (rate * 2), BB.word16LE 2, BB.word16LE 16
  , BB.string7 "data", w32 bytes, U.foldr (\v r -> BB.int16LE (fromIntegral (jsRound (32000 * soft (v * master)))) <> r) mempty x ]
  where
    rate = floorI fs
    bytes = 2 * U.length x
    w32 = BB.word32LE . fromIntegral
    soft v = clampv v (-0.1) 0.1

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

firstClick :: Com -> Com                      -- 最初のクリックで音が入る
firstClick c = if cUsed c then c else c { cOn = True, cUsed = True }

toggleSound :: Com -> Com
toggleSound c = c { cOn = not (cOn c), cUsed = True }

soundBadge :: Env -> Com -> Picture
soundBadge env c = txt 14 (if cOn c then deepC else dimC) 30 (envH env - 14) (if cOn c then "Sound: on (Q: off)" else "Sound: off (click or Q: on; start with a low volume)")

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
