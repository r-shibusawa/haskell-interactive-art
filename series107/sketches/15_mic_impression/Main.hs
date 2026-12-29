-- ============================================
-- 15 まわりの音の印象 ─ マイクの音の「大きさ・重心・ゆらぎ」だけをはかり、快さ × 出来事の多さ の平面の点にする。
-- 録音はしない。ことばの内容も、だれの声かも扱わない。数に直したあとの波は、すぐに捨てる。マイクがないときは、計算で作った音の風景で動く。
-- 出来事 = 0.95·大きさ + 0.7·ゆらぎ − 0.6、快さ = 1.1 − 1.6·大きさ − 0.6·|明るさ − 0.55|（この教材で決めた模型。−1〜1 に収める）
-- M マイクを使う／使わない（はじめて M を押すまで、マイクは開かない）　← → 合成の風景　A 自動　スペース 絵を止める　R はじめから（マイクも使わない）　S 画像を保存
-- ============================================
module Main (main) where

import Art hiding (Path, label, rose)
import qualified Art as A
import Art.Runtime (isTestMode)
import Control.Exception (evaluate)
import Control.Monad.ST (runST)
import Data.Bits (setBit, shiftR, testBit, xor, (.&.), (.|.))
import Data.List (foldl', nub)
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

nW, fsS, keepN :: Int
nW = 1024                                     -- ★ 1 回にはかる点の数
fsS = 16000                                   -- 合成の音の標本化周波数
keepN = 150                                   -- 輪をおぼえておく数

views :: [(String, [Double])]                 -- 合成の風景：水、風、鳥、車、人の声 の量
views = [("river bank", [0.8, 0.3, 0.2, 0, 0]), ("park", [0.3, 0.3, 0.9, 0.05, 0.2]), ("square", [0.1, 0.1, 0.2, 0.2, 1]), ("roadside", [0, 0.1, 0, 1, 0.3])]

viewMix :: Int -> [Double]
viewMix i = snd (at' views i ("", replicate 5 0))

parts :: [Sig]                                -- 5 つの音のもと（種つきなので、いつも同じ）
parts = [ ambWave k fsS (fsS * 3) 5 | k <- [0 .. 4] ]

fake :: [Double] -> Double -> Sig             -- 合成の風景：時刻 t の 1024 点
fake mix t = U.generate nW (\i -> sumOf [ 0.16 * m * p U.! ((i0 + i) `mod` U.length p) | (m, p) <- zip mix parts, m > 0.001 ])
  where i0 = floorI (t * i2d fsS)

data Feat = Feat { loud, brt, cen, db :: !Double, nb :: !Sig }

feat :: Sig -> Double -> Feat                 -- 波 → 大きさ 0〜1、明るさ 0〜1、輪に使う 24 本の帯。波そのものは残さない
feat x fs = Feat (clampv ((d + 60) / 50) 0 1) (clampv ((barkOf c - 2) / 16) 0 1) c d (uncurry barkBands sp)
  where
    d = 10 * logBase 10 (U.sum (U.map (\v -> v * v) x) / i2d (max 1 (U.length x)) + 1e-9)
    sp = powerSpec x fs
    c = centroidOf sp

swayOf :: [Double] -> Double                  -- ゆらぎ：この 3 秒ほどの、大きさのばらつき
swayOf l = if length l < 4 then 0 else clampv (sqrt (varOf l) / 0.16) 0 1

place :: Double -> Double -> Double -> (Double, Double)   -- ★ 模型：大きさ・明るさ・ゆらぎ → (快さ, 出来事の多さ)
place l b s = (clampv (1.1 - 1.6 * l - 0.6 * abs (b - 0.55)) (-1) 1, clampv (0.95 * l + 0.7 * s - 0.6) (-1) 1)

data Now = Now { nf :: !Feat, sway :: !Double, pt :: !(Double, Double) }

data World = World
  { mic :: Maybe Mic, useMic, live :: !Bool   -- 開いたマイク、使っているか、本物の音が来ているか
  , vw :: !Int, mix :: ![Double], clock, acc :: !Double, lv :: ![Double], hist :: ![(Double, Double)]
  , rings :: ![(Sig, Double, RGB)], cur :: !(Maybe Now), frz, autoV :: !Bool, tNext :: !Double }

main :: IO ()
main = runSketch (sketch "107-15 Impression of the sounds around you" (startW Nothing 0))
  { skBack = col hall
  , skStart = \_ -> printSelfTest selfTest >> evaluate (sumOf (map U.sum parts)) >> pure (startW Nothing 0)
  , skStep = \env dt w -> do
      got <- case mic w of                    -- 使うときだけ、マイクの 512 点を受け取る（数に直したら捨てる）
        Just m | useMic w -> do { ok <- micLive m; if ok then fmap Just (micSamples m) else pure Nothing }
        _ -> pure Nothing
      let w' = step env (min 0.1 (f2d dt)) got w
      w' `seq` pure w'
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "mic_impression" env (scene env w) >> pure w
      Ch 'm' | useMic w -> pure w { useMic = False, live = False }
             | isTestMode -> pure w           -- 自動テスト中は、マイクを開かない
             | otherwise -> do { m <- maybe startMic pure (mic w); pure w { mic = Just m, useMic = True, lv = [], hist = [] } }
      k -> pure (onKey env k w) }

startW :: Maybe Mic -> Double -> World
startW m now = World m False False 0 (viewMix 0) 0 0 [] [] [] Nothing False True (now + 7)

colOf :: Now -> RGB
colOf n = mixCol (mixCol plum mist (clampv (brt (nf n) * 2) 0 1)) (mixCol brass rose (sway n)) (clampv (loud (nf n) * 1.1) 0 1)

step :: Env -> Double -> Maybe [Float] -> World -> World
step env dt got w0
  | frz w1 || acc w1 < 0.05 = w1
  | otherwise =                               -- 1 秒に 20 回はかる
      let f = case got of { Just s | not (null s) -> feat (U.fromList (map f2d s)) 22050; _ -> feat (fake (mix w1) (clock w1)) (i2d fsS) }
          ls = take 60 (loud f : lv w1)
          n0 = fromMaybe (Now f 0 (0, 0)) (cur w1)
          a0 = nf n0
          to g = g a0 + (g f - g a0) * 0.25
          top = max 1e-9 (U.maximum (nb f))
          a1 = Feat (to loud) (to brt) (to cen) (to db) (U.zipWith (\v q -> v + (q / top - v) * 0.3) (nb a0) (nb f))
          sw = sway n0 + (swayOf ls - sway n0) * 0.2
          n1 = Now a1 sw (place (loud a1) (brt a1) sw)
      in w1 { acc = 0, lv = ls, cur = Just n1, hist = take 200 (pt n1 : hist w1), rings = take keepN ((nb a1, loud a1, colOf n1) : rings w1) }
  where
    now = nowS env
    w1 = let { q = if autoV w0 && not (live' w0) && now > tNext w0 then w0 { vw = (vw w0 + 1) `mod` 4, tNext = now + 7 } else w0; ms = zipWith (\v g -> v + (g - v) * ease dt 0.8) (mix q) (viewMix (vw q)) }
         in sumOf ms `seq` q { mix = ms, clock = clock q + dt, acc = acc q + dt, live = maybe False (const True) got }
    live' _ = maybe False (const True) got

scene :: Env -> World -> Picture
scene env w = view env (
  [ hallBg env
  , hudTitle env "Impression of the sounds around you" "M microphone on / off   LEFT RIGHT computed scene   A auto   SPACE freeze   R restart   S save    (nothing is recorded; words are not handled)" ]
  ++ maybe [] body (cur w) ++ [ drawSelfTest env ])
  where
    (cx, cy, r) = (envW env * 0.31, envH env * 0.5, min (envW env * 0.26) (envH env * 0.35))
    x0 = envW env * 0.62
    ww = envW env - x0 - 40
    s = min ww (envH env * 0.42)
    (px, py) = (x0 + (ww - s) / 2, 104)
    toP (a, b) = (px + d2f ((a + 1) / 2) * s, py + d2f ((1 - b) / 2) * s)
    y0 = py + s + 40
    n = length (rings w)
    body q =
      -- ---- 左：音の年輪。まん中がいま、外がわが過去。形 = 24 本の帯、色 = 明るさ、広がり = 大きさ
      [ linePA (255 * (0.75 * (1 - age) + 0.06)) (1 + 2.6 * d2f l * (1 - age * 0.5)) c [ (cx + t * sin a, cy + t * cos a) | (a, v) <- spokes b, let t = r * (0.12 + 0.88 * age ** 0.85) * d2f (1 + 0.42 * (v - 0.4) * (0.35 + l)) ]
      | (i, (b, l, c)) <- reverse (ixs (rings w)), (n - 1 - i) `mod` 3 == 0, let age = i2f i / i2f keepN ]
      ++ [ glowDot cx cy (7 + 16 * d2f (loud f)) (colOf q) 70, say "up = low, down = high sounds;  centre = now, outside = 7 s ago" cx (envH env - 44) dimc 14 C
      -- ---- 右：平面と、3 つの数
         , panelBox px py s s, seg 255 1 linec px (py + s / 2) (px + s) (py + s / 2), seg 255 1 linec (px + s / 2) py (px + s / 2) (py + s)
         , say "pleasant ->" (px + s - 10) (py + s / 2 - 8) dimc 14 R, say "<- annoying" (px + 10) (py + s / 2 - 8) dimc 14 L, say "eventful (up)" (px + s / 2 + 8) (py + 22) dimc 14 L, say "uneventful" (px + s / 2 + 8) (py + s - 12) dimc 14 L ]
      ++ [ dotA (120 * (1 - i2f i / i2f (max 1 (length (hist w))))) rose a b 7 | (i, h) <- ixs (hist w), let (a, b) = toP h ]
      ++ [ let (a, b) = toP (pt q) in glowDot a b 10 ink 90 ]
      ++ [ Pictures [say nm x0 yy ink 14 L, say t (x0 + ww) yy dimc 14 R, hbar x0 (yy + 8) ww 11 v c]
         | (i, (nm, v, t, c)) <- ixs [("loudness", loud f, fmtN (db f) 0 ++ " dB (0 = largest possible wave)", rose), ("brightness", brt f, "centroid " ++ fmtN (cen f) 0 ++ " Hz", brass), ("sway", sway q, fmtN (sway q) 2, mist)], let yy = y0 + i2f i * 42 ]
      ++ [ say ("Now: " ++ (if live w then "microphone (not recorded)" else (if useMic w then "no microphone sound yet, " else "") ++ "computed sounds, " ++ fst (at' views (vw w) ("", [])))) x0 (y0 + 142) (if live w then okc else brass) 15 L
         , say ("pleasant " ++ fmtN (fst (pt q)) 2 ++ "   eventful " ++ fmtN (snd (pt q)) 2 ++ (if frz w then "   (frozen)" else "")) x0 (y0 + 168) ink 14 L
         , sayBox "The point comes from a model of the sound, not from anybody's feelings. Festival voices and road works can be equally loud and still feel different: that is not in these three numbers." x0 (y0 + 196) ww dimc ]
      where f = nf q
    spokes b = [ (2 * pi * i2f i / 64, v) | i <- [0 .. 64 :: Int], let { z = abs (wrap2 (i2d i / 32 + 1) - 1) * 23; j = clampI (floorI z) 0 23; g k = fromMaybe 0 (b U.!? k); v = g j + (g (min 23 (j + 1)) - g j) * (z - i2d j) } ]
    wrap2 u = u - 2 * i2d (floorI (u / 2))

onKey :: Env -> Btn -> World -> World
onKey env k w = case k of
  Ch 'r' -> startW (mic w) (nowS env)
  Ch 'a' -> w { autoV = not (autoV w), tNext = nowS env + 7 }
  Spc -> w { frz = not (frz w) }
  ArrR -> w { autoV = False, vw = (vw w + 1) `mod` 4 }
  ArrL -> w { autoV = False, vw = (vw w + 3) `mod` 4 }
  _ -> w

-- ---------- やってみよう ----------
-- 1. M でマイクを入れて、紙をこする・机をたたく・だまる、をくらべよう。年輪の形と太さはどう変わる？
-- 2. 「静かなのに、わずらわしい音」はある？ その音の点は、この模型ではどこに来る？
-- 3. ★ place の式を書きかえて、自分の感じ方に近い地図にしよう。友だちの式とくらべてみよう
-- 4. 録音せずに、数だけを使う設計には、どんな良さと限界がある？

-- ---- 自己テスト（合成の信号だけを使う。マイクは使わない）
selfTest :: [(String, Bool)]
selfTest =
  [ ("純音 1000 Hz の重心は 1000 Hz（±5 Hz）、振幅 0.2 の大きさは −17.0 dB", near (cen a) 1000 5 && near (db a) (10 * logBase 10 0.02) 0.05)
  , ("振幅を 2 倍にすると +6.02 dB で、重心は同じ", near (db b - db a) (20 * logBase 10 2) 0.001 && near (cen a) (cen b) 1e-6)
  , ("高い音ほど「明るさ」が大きい", brt h > brt a + 0.2 && brt a > 0.2)
  , ("平面の点は、いつも −1〜1 の中。大きい音ほど、快さは下がり出来事は増える（この模型）", and [ abs p <= 1 && abs e <= 1 | l <- range' 0 1 0.1, r <- range' 0 1 0.1, s <- range' 0 1 0.25, let (p, e) = place l r s ] && fst (place 0.9 0.4 0.3) < fst (place 0.2 0.4 0.3) - 0.4 && snd (place 0.9 0.4 0.3) > snd (place 0.2 0.4 0.3) + 0.4)
  , ("大きさが一定ならゆらぎ 0、大きく変わればゆらぎが出る", swayOf (replicate 40 0.5) == 0 && swayOf [ if i `mod` 8 < 4 then 0.3 else 0.7 | i <- [0 .. 39 :: Int] ] > 0.8)
  , ("合成の風景は、何度はかっても同じ値（1e-9）で、4 つともちがう", and [ near p q 1e-9 | (u, v) <- zip run run, (p, q) <- zip u v ] && length (nub [ map (`fmtN` 3) (take 1 v) ++ map (`fmtN` 0) (take 1 (drop 1 v)) | v <- run ]) == 4 && all (\v -> at' v 0 0 > 0.1) run)
  , ("マイクは、はじめは使っていない", let w = startW Nothing 0 in not (useMic w) && not (live w) && maybe True (const False) (mic w)) ]
  where
    tone f q = U.generate nW (\i -> q * sin (2 * pi * f * i2d i / i2d fsS))
    a = feat (tone 1000 0.2) (i2d fsS)
    b = feat (tone 1000 0.4) (i2d fsS)
    h = feat (tone 4000 0.2) (i2d fsS)
    run = [ [meanOf (map loud fs), at' (map cen fs) 23 0, swayOf (map loud fs)] | v <- [0 .. 3], let fs = [ feat (fake (viewMix v) (i2d i * 0.12)) (i2d fsS) | i <- [0 .. 23 :: Int] ] ]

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
-- ---- まわりの音を計算で作る：0 水 1 風 2 鳥 3 車 4 人の声（ことばのない、声のような音）。くり返してもつぎ目が目立たない n 点の波
ambN :: [String]
ambN = ["water", "wind", "birds", "cars", "voices"]

ambWave :: Int -> Int -> Int -> Int -> Sig    -- 種類、標本化周波数、点の数、種
ambWave kind fsI n seed = U.generate n (\i -> if i < f then let u = i2d i / i2d f in x U.! i * u + x U.! (n + i) * (1 - u) else x U.! i)
  where
    f = n `div` 8                             -- つぎ目を重ねる長さ
    m = n + f
    fs = i2d fsI
    tw = 2 * pi / i2d n
    x = withSeed (9000 + 31 * kind + seed) (do
      ps <- replicateR 3 (fmap (* 6.28) rnd)
      let ph k = at' ps k 0
      case kind of
        2 -> birds
        4 -> voices
        _ -> fmap (noiseOf ph) (rndVec m))
    -- 雑音から作る音：水（中くらいの細かさ）、風（ゆっくり強弱）、車（低いうなり + 通りすぎる強弱）
    noiseOf ph u = U.unfoldrExactN m go (0, 0, 0, 0)
      where
        go (!i, !a, !b, !c) =
          let w = 2 * U.unsafeIndex u i - 1
              t = i2d i
          in case kind of
            0 -> let { a' = a + 0.55 * (w - a); b' = b + 0.06 * (w - b) }
                 in ((a' - b') * (0.42 + 0.12 * sin (5 * tw * t + ph 0) + 0.1 * sin (13 * tw * t + ph 1) + 0.08 * sin (29 * tw * t + ph 2)), (i + 1, a', b', c))
            1 -> let { g = 0.55 + 0.45 * sin (tw * t + ph 0) * sin (2 * tw * t + ph 1); a' = a + (0.02 + 0.05 * g) * (w - a) } in (1.9 * a' * g, (i + 1, a', b, c))
            _ -> let { a' = a + 0.03 * (w - a); b' = b + 0.03 * (a' - b); c' = c + 0.25 * (w - c); g = exp (negate (((i2d (i `mod` n) / i2d n - 0.5) / 0.22) ^ (2 :: Int))) }
                 in (5.5 * b' * (0.5 + 0.7 * g) + 0.16 * c' * g + 0.09 * sin (2 * pi * 62 * t / fs), (i + 1, a', b', c'))
    addAll es = U.accumulate (+) (U.replicate m 0) (U.concat es)
    -- さえずり：短く上がり下がりする純音
    birds = fmap (addAll . concat) (replicateR 7 (do
      t0 <- fmap (\u -> floorI (u * i2d n * 0.85)) rnd
      l <- fmap (\u -> floorI (fs * (0.06 + 0.08 * u))) rnd
      f0 <- fmap (\u -> 2400 + 1600 * u) rnd
      rep <- fmap (+ 1) (rndInt 3)
      let bend i = sin (pi * i2d i / i2d l)
          phase = U.postscanl' (+) 0 (U.generate (rep * l) (\j -> 2 * pi * (f0 + 900 * bend (j `mod` l)) / fs))
      pure [ U.filter ((< m) . fst) (U.generate l (\i -> (t0 + floorI (i2d r * i2d l * 1.35) + i, 0.7 * sin (phase U.! (r * l + i)) * bend i ^ (2 :: Int)))) | r <- [0 .. rep - 1] ]))
    -- 声のような音：揺れる倍音に、2 つの共鳴の山をかけ、音節ごとに区切る
    voices = fmap addAll (mapM voice [0, 1, 2 :: Int])
    voice w = do
      f00 <- fmap (\u -> 110 + 60 * i2d w + 20 * u) rnd
      let syls i0 f0 acc | i0 >= m = pure (reverse acc)
                         | otherwise = do
                             l <- fmap (\u -> floorI (fs * (0.14 + 0.16 * u))) rnd
                             syl <- fmap (\u -> if u < 0.72 then 1 else 0) rnd
                             r1 <- fmap (\u -> 300 + 500 * u) rnd
                             r2 <- fmap (\u -> 900 + 1400 * u) rnd
                             g <- fmap (\u -> f0 * (0.97 + 0.06 * u)) rnd
                             syls (i0 + l) g ((i0, min l (m - i0), syl, r1, r2, g) : acc)
          run _ [] = []
          run (!p, !amp) ((i0, l, syl, r1, r2, g) : rest) =
            let gains = U.generate 14 (\h -> let { k = i2d (h + 1); q = k * g } in (exp (negate (((q - r1) / 170) ^ (2 :: Int))) + 0.6 * exp (negate (((q - r2) / 260) ^ (2 :: Int))) + 0.05) / sqrt k)
                st = U.postscanl' (\(!pp, !aa) _ -> (pp + 2 * pi * g / fs, aa + (syl - aa) * 0.004)) (p, amp) (U.replicate l ())
                out = U.imap (\i (pp, aa) -> (i0 + i, if aa > 0.01 then 0.28 * aa * U.sum (U.imap (\h c -> c * sin (i2d (h + 1) * pp)) gains) else 0)) st
            in out : run (if l > 0 then U.last st else (p, amp)) rest
      ss <- syls 0 f00 []
      pure (U.concat (run (0, 0) ss))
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
