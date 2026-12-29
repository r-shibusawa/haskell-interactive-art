-- ============================================
-- 01 キンキンする ─ 高い成分に重みをつけた「重心」を、シャープネスという。音の高い側がふくらむほど、するどく感じる。
-- S = k·Σ N'(z)·g(z)·z ÷ Σ N'(z)。z は耳の物差し（バーク）、g(z) は 15.8 バークより上で大きくなる重み。
-- N'（帯ごとの「感じる大きさ」）はパワー^0.23 だけの、とても簡略化した模型。となりの帯をかくす効果も聞こえる限界も入れない。規格の測定器ではない。
-- ← → 高い音をしぼるつまみ　↑↓ 音の大きさ　1 雑音 2 楽器風の倍音 3 シンバル風　A 自動　R はじめから　Q 音　S 画像を保存
-- ============================================
module Main (main) where

import Art hiding (Path, label, rose)
import qualified Art as A
import Art.Runtime (isTestMode)
import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (SomeException, try)
import Control.Monad (unless, when)
import Control.Monad.ST (runST)
import Data.Bits (setBit, shiftR, testBit, xor, (.&.), (.|.))
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

rate :: Int                                   -- 1 秒ちょうどの波（2^15 点。くり返して鳴らしても、つぎ目が出ない）
rate = 32768

srcN :: [String]
srcN = ["Hissing noise", "Instrument-like harmonics", "Cymbal-like sound"]

type Comp = (Double, Double, Double)          -- 音のもとの成分：(周波数 整数 [Hz], 振幅, 位相)

comps :: Int -> [Comp]
comps s = withSeed (400 + s) (case s of
  0 -> mapM (\k -> do { u <- rnd; a <- rnd; p <- rnd; pure (rI (60 * (15000 / 60) ** ((i2d k + u) / 260)), 0.35 + a, 2 * pi * p) }) [0 .. 259 :: Int]      -- 対数めもりで一様にまいた成分
  1 -> mapM (\k -> do { p <- rnd; pure (220 * i2d k, 1 / i2d k ** 0.7, 2 * pi * p) }) [1 .. 60 :: Int]
  _ -> mapM (\k -> do { u <- rnd; a <- rnd; p <- rnd; pure (min 15800 (rI (300 * 50 ** sqrt ((i2d k + u) / 220))), 0.3 + a, 2 * pi * p) }) [0 .. 219 :: Int])
  where rI = i2d . jsRound

lowPass :: Double -> Double -> Double         -- パワーにかかる倍率（つまみ fc より上は、1 オクターブで約 12 dB ずつ弱くなる）
lowPass f fc = 1 / (1 + (f / fc) ^ (4 :: Int))

bands :: [Comp] -> Double -> Double -> Sig    -- 成分 → 24 本の帯の「感じる大きさ」
bands cs fc lv = barkBands (U.fromList [ f | (f, _, _) <- cs ]) (U.fromList [ (lv * a) ^ (2 :: Int) * lowPass f fc | (f, a, _) <- cs ])

waveOf :: World -> Sig                        -- 成分 → 1 秒の波（周波数が整数なので、フーリエ変換 1 回で足し合わせられる）
waveOf w = U.map (* g) (fst (fftRun (acc cos) (acc sin)))
  where
    cs = base w
    acc fn = U.accum (+) (U.replicate rate 0) [ (floorI f, a * sqrt (lowPass f (cut w)) * fn p) | (f, a, p) <- cs ]
    g = 0.35 * lev w / sqrt (sumOf [ a * a | (_, a, _) <- cs ] / 2)

data World = World
  { com :: !Com, cut, lev :: !Double, src :: !Int, base :: [Comp]
  , nb, shown :: !Sig                         -- 24 本の帯：いまの値と、見せている値
  , hist :: ![Double]                         -- これまでのシャープネス（新しい順）
  , tAuto, tMove, tPlay :: !Double }          -- 自動の進み、次につまみを動かす時刻、次に鳴らす時刻

main :: IO ()
main = runSketch (sketch "107-01 Sharpness" (startW com0))
  { skBack = col hall
  , skStart = \_ -> printSelfTest selfTest >> pure (startW com0)
  , skStep = \env dt w -> runW com w (step env (f2d dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "sharpness" env (scene env w) >> pure w
      k -> runW com w (onEvent env ev k w, []) }

startW :: Com -> World
startW c = renew (World c { cAuto = True } 12000 0.5 0 (comps 0) U.empty (U.replicate 24 0) [] 0 0 0)

renew :: World -> World
renew w = w { nb = bands (base w) (cut w) (lev w) }

step :: Env -> Double -> World -> (World, [Snd])
step env dt w0 = (w2 { shown = U.zipWith (\s n -> s + (n - s) * ease dt 0.09) (shown w2) (nb w2), hist = take 260 (sharpnessOf (nb w2) `seq` sharpnessOf (nb w2) : hist w2) }, ss)
  where
    now = nowS env
    c = com w0
    knob t = 1200 * 10 ** (0.5 + 0.5 * cos t)
    w1 | cAuto c && not (cOn c) = renew w0 { tAuto = tAuto w0 + dt, cut = knob ((tAuto w0 + dt) * 0.45) }        -- 音がないときは、なめらかに動かす
       | cAuto c && now > tMove w0 = renew w0 { tAuto = tAuto w0 + 1.4, cut = knob (tAuto w0 + 1.4), tMove = now + 2.45 }   -- 音があるときは、段をつけて動かす
       | otherwise = w0
    (w2, ss) = if cOn c && now >= tPlay w1 then (w1 { tPlay = now + 1.5 }, [Loop (waveOf w1) (i2d rate) now 1.4 0.8]) else (w1, [])

scene :: Env -> World -> Picture
scene env w = view env (
  [ hallBg env
  , hudTitle env "Sharpness: the weight of the high side of a sound" "LEFT RIGHT cut the high frequencies   UP DOWN level   1 noise  2 harmonics  3 cymbal   A auto   R restart   Q sound   S save" ]
  -- ---- 重み g(z)·z の帯（背景にうすく）
  ++ [ boxA (14 + 150 * d2f (clampv (sharpG z * z / 110) 0 1)) rose (xAt (i2d i)) (y0 - hMax) bw hMax | i <- [0 .. 23 :: Int], let z = i2d i + 0.5 ]
  ++ [ lineP 2 rose [ (xAt z, y0 - d2f (sharpG z / 5.5) * hMax) | z <- range' 0 24 0.25 ]
     , say "weight g(z): 1 up to 15.8 Bark, growing above" (xAt 24 - 4) (y0 - hMax - 10) rose 14 R
     , seg 110 1 rose (xAt 15.8) (y0 - hMax) (xAt 15.8) y0 ]
  -- ---- 24 本の帯：光る管（パイプオルガンのように）
  ++ [ Pictures [ gradFill 10 (\t -> colA (255 - 191 * d2f t) c) (y0 - h) y0 [(xAt (i2d i) + 3, y0 - h), (xAt (i2d i) + bw - 3, y0 - h)]
                , boxA 210 (255, 246, 230) (xAt (i2d i) + 3) (y0 - h) (bw - 6) 3 ]
     | (i, v) <- ixs (U.toList (shown w)), let { h = d2f (clampv (v / 3.2) 0 1) * hMax * 0.96; c = mixCol mist (if i > 15 then rose else brass) (i2d i / 23) }, h > 3 ]
  -- ---- 天びん：重みつきの重心の所に支点
  ++ [ seg 255 5 linec x0 (y0 + 5) (x0 + ww) (y0 + 5), Color (col brass) (Polygon [(px, y0 + 8), (px - 17, y0 + 40), (px + 17, y0 + 40)])
     , say ("weighted centre " ++ fmtN cz 1 ++ " Bark") (max (x0 + 90) (min (x0 + ww - 90) px)) (y0 + 62) brass 15 C ]
  ++ [ Pictures [seg 255 1 dimc q (y0 + 8) q (y0 + 14), if abs (q - px) > 34 then say s q (y0 + 31) dimc 14 C else Blank]
     | (f, s) <- [(100, "100"), (200, "200"), (500, "500"), (1000, "1k"), (2000, "2k"), (5000, "5k"), (10000, "10k")], let q = xAt (barkOf f) ]
  ++ [ say "low  <-  scale of the ear (24 Bark)  ->  high    [Hz]" x0 (y0 + 92) dimc 14 L ]
  -- ---- 右：大きな目もりの針
  ++ [ linePA 170 12 (mixCol mist rose (i2d k / 39)) [polar 108 (i2d k / 40), polar 108 ((i2d k + 0.5) / 40), polar 108 ((i2d k + 1) / 40)] | k <- [0 .. 39 :: Int] ]
  ++ [ lineP 4 ink [(gx', gy'), polar 88.6 (clampv (sh / 4) 0 1)], dotA 255 ink gx' gy' 14
     , say (fmtN sh 2) gx' (gy' + 74) ink 36 C, say "sharpness (simplified model)" gx' (gy' + 102) dimc 14 C
     , say (if sh < 1.15 then "dull, soft side" else if sh < 2 then "in between" else "sharp, kin-kin (shrill) side") gx' (gy' + 130) rose 15 C ]
  -- ---- 下：これまでの動き
  ++ [ panelR 8 (gx g) (gy g) (gw g) (gh g), drawCurve g brass 2.5 (zip [i2d (length (hist w) - 1), i2d (length (hist w) - 2) ..] (hist w)), say "history of the sharpness" (gx g + 12) (gy g + 20) dimc 14 L
     , sayBox (at' srcN (src w) "" ++ "\ncut above " ++ fmtN (cut w) 0 ++ " Hz\nlevel x " ++ fmtN (lev w) 2 ++ "\n \nChanging the level does not change the sharpness of this model. With real ears and the standard formula it changes a little.") (envW env - 290) 440 262 ink
     , soundBadge env (com w), autoBadge env (com w), drawSelfTest env ])
  where
    sh = sharpnessOf (nb w)
    cz = sharpRaw (nb w)
    x0 = 60
    ww = envW env - 380
    y0 = envH env * 0.62
    hMax = envH env * 0.38
    bw = ww / 24
    xAt z = x0 + d2f z * bw
    px = xAt (clampv cz 0 24)
    (gx', gy') = (envW env - 160, 250)
    polar r u = let a = pi * 0.8 + pi * 1.4 * d2f u in (gx' + r * cos a, gy' + r * sin a)
    g = G { gx = 60, gy = envH env - 150, gw = ww, gh = 80, gx0 = 0, gx1 = 260, gy0 = 0, gy1 = 4 }

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w = case k of
  Ch 'q' -> w { com = toggleSound c }
  Ch 'a' -> w { com = c { cAuto = not (cAuto c) } }
  Ch 'r' -> startW c
  ArrR -> knob 1.15
  ArrL -> knob (1 / 1.15)
  ArrU -> loud 1.2
  ArrD -> loud (1 / 1.2)
  _ | d >= 1 && d <= 3 -> renew w { src = d - 1, base = comps (d - 1) }
  _ -> case clickOf env ev of { Just _ -> w { com = firstClick c }; Nothing -> w }
  where
    c = com w
    d = digitOf k
    manual = w { com = c { cAuto = False } }
    knob q = renew manual { cut = clampv (cut w * q) 400 16000 }
    loud q = renew manual { lev = clampv (lev w * q) 0.1 1 }

-- ---------- やってみよう ----------
-- 1. ← でつまみをしぼっていこう。天びんの支点はどちらへ動く？ 3 つの音で動き方はちがう？
-- 2. ↑↓ で大きさを変えても、支点が動かないのはなぜ？（どの帯も同じ倍率で変わるとき、重心は…）
-- 3. ★ sharpG の 0.85 と 0.15 を変えて、重みをいつも 1 にすると、ふつうの重心になる。3 のシンバルでくらべよう
-- 4. 「大きすぎないのに耳ざわり」な音を、身のまわりから 3 つ挙げてみよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("重み g(z) は 15.8 バークでつながっていて（0.15 + 0.85 = 1）、その上で増えつづける", near (sharpG 15.8) 1 1e-12 && near (sharpG (15.8 + 1e-7)) 1 1e-6 && sharpG 20 > sharpG 17 && sharpG 17 > 1 && sharpG 3 == 1)
  , ("基準：1 kHz の帯の雑音のシャープネスは 1", near (sharpnessOf (tones [925, 930 .. 1075])) 1 1e-9)
  , ("同じ強さの成分を高い側へ動かすと、シャープネスは上がりつづける（6 か所）", rising (map (\f -> sharpnessOf (tones [f])) [150, 400, 1000, 2500, 5000, 9000]))
  , ("高い音をしぼると下がる（つまみ 16 kHz → 500 Hz で 3 つの音とも 1.3 倍以上の差）", and [ and (zipWith (\a b -> b >= a - 0.12) vs (drop 1 vs)) && at' vs (length vs - 1) 0 > at' vs 0 0 * 1.3 | (_, vs) <- sweeps ])
  , ("この模型では、音を 20 dB 小さくしてもシャープネスは同じ", and [ near v (sharpnessOf (bands cs fc 0.05)) 1e-9 | (cs, vs) <- sweeps, (fc, v) <- zip knobs vs ])
  , ("帯の強さは足してから 0.23 乗する（同じ帯の 2 つの成分 = パワー 2）", near (bb U.! floorI (barkOf 510)) (2 ** 0.23) 1e-9 && near (bb U.! floorI (barkOf 3000)) (4 ** 0.23) 1e-9 && U.length (U.filter (> 0) bb) == 2)
  , ("バークの物差しは単調で、1 kHz は約 8.5", near (barkOf 1000) 8.5 0.05 && rising (map barkOf [100, 500, 2000, 8000, 15000])) ]
  where
    tones fs = barkBands (U.fromList fs) (U.replicate (length fs) 1)
    rising vs = and (zipWith (<) (0 : vs) vs)
    knobs = takeWhile (<= 16000) (iterate (* 1.3) 500)
    sweeps = [ (cs, [ sharpnessOf (bands cs fc 0.5) | fc <- knobs ]) | s <- [0, 1, 2], let cs = comps s ]
    bb = barkBands (U.fromList [500, 520, 3000]) (U.fromList [1, 1, 4])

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
