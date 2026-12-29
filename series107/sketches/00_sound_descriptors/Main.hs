-- ============================================
-- 00 音の履歴書 ─ 6 つの合成音を「大きさ・重心・立ち上がり・ざらつき」の 4 つの数にして、形でくらべる。
-- 大きさ = 実効値 [dB]、重心 = パワーで重みづけた平均の周波数、立ち上がり = 10 % → 90 % の時間 ÷ 0.8、
-- ざらつき = 音の大きさのゆれのうち、1 秒に数十回の部分（140 回/秒 まで）。どれも、計算で作った波そのものからはかる（耳や人の判定ではない）。
-- 1〜6 音をえらぶ　← → 前・次　↑↓ 高い倍音の強さ　クリック 鳴らす　A 自動　R はじめから　Q 音　S 画像を保存
-- ============================================
module Main (main) where

import Art hiding (Path, label, rose)
import qualified Art as A
import Art.Runtime (isTestMode)
import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (SomeException, evaluate, try)
import Control.Monad (unless, when)
import Control.Monad.ST (runST)
import Data.Bits (setBit, shiftR, testBit, xor, (.&.), (.|.))
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (foldl', zipWith4)
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

rate, nSmp :: Int                             -- 標本化周波数 [Hz] と長さ（約 1.5 秒。2 のべき乗）
rate = 11025
nSmp = 16384

-- 設計図：高さ、成分の強さ、成分の高さの比（空なら 1, 2, 3, …）、立ち上がり [秒]、消える速さ [秒]（0 = のびる音）、ゆれ（回/秒, 深さ）、大きさ
data Spec1 = Spec1 { nm :: String, f0 :: Double, amps, ratio :: [Double], atk, dec :: Double, wob :: (Double, Double), lev :: Double }

specs :: [Spec1]                              -- ★ 6 つの音の設計図（高さ 0 は雑音）
specs =
  [ Spec1 "soft flute" 523 [1, 0.18, 0.05] [] 0.12 0 (5, 0.12) 0.5
  , Spec1 "bowed string" 220 [1, 0.7, 0.55, 0.42, 0.34, 0.26, 0.2, 0.15, 0.1, 0.08] [] 0.2 0 (6, 0.08) 0.6
  , Spec1 "plucked string" 196 [1, 0.62, 0.42, 0.24, 0.15, 0.08] [] 0.004 0.35 (0, 0) 0.7
  , Spec1 "small bell" 660 [1, 0.6, 0.5, 0.35] [1, 2, 2.76, 5.4] 0.004 0.6 (0, 0) 0.45
  , Spec1 "buzzer" 150 [1, 0.95, 0.9, 0.86, 0.8, 0.76, 0.72, 0.68, 0.64, 0.6, 0.56, 0.52] [] 0.01 0 (48, 0.9) 0.8
  , Spec1 "ripples" 0 [] [] 0.4 0 (0.8, 0.5) 0.3 ]

tone6 :: [RGB]                                -- 6 つの音の色
tone6 = [(160, 194, 214), (224, 180, 100), (236, 126, 152), (214, 206, 150), (226, 104, 92), (130, 184, 190)]

-- 設計図 → 波。tilt = 高い成分の強さの倍率（k 番目に tilt^(k−1)）
synth :: Spec1 -> Double -> Sig
synth s tilt = U.imap (\i v -> lev s * envAt (i2d i / fs) * v) raw
  where
    fs = i2d rate
    am = zipWith (\k a -> a * tilt ^ k) [0 :: Int ..] (amps s)
    tot = sumOf am
    parts = U.fromList [ (2 * pi * f0 s * r, a / tot) | (r, a) <- zip (if null (ratio s) then map i2d [1 ..] else ratio s) am ]
    raw | f0 s > 0 = U.generate nSmp (\i -> let t = i2d i / fs in U.foldl' (\q (w, a) -> q + a * sin (w * t)) 0 parts)
        | otherwise = let c = min 0.9 (0.22 * tilt) in U.postscanl' (\lp g -> lp + c * (g * 0.6 - lp)) 0 (withSeed 77 (randnVec nSmp))
    envAt t = (if t < atk s then t / atk s else if dec s > 0 then exp (negate (t - atk s) / dec s) else 1)
      * (let (r, m) = wob s in if r > 0 then (1 + m * sin (2 * pi * r * t)) / (1 + m) else 1)

-- 履歴書：波、輪かく、4 つの数（dB、Hz、秒、ざらつき）、凧の形に使う 0〜1
data Res = Res { wave :: Sig, outline :: Sig, db, cen, att, rgh :: !Double, kite :: [Double] }

resume :: Spec1 -> Double -> Res
resume s tilt = Res x env d c a g (map (\v -> clampv v 0.04 1) [(d + 45) / 38, (barkOf c - 1) / 14, logBase 10 (max a 0.003 / 0.003) / logBase 10 (0.5 / 0.003), g / 0.8])
  where
    x = synth s tilt
    env = envRms x (i2d rate) 0.005 0.01
    h = envHilbert x
    half = U.generate (nSmp `div` 16) (\i -> h U.! (8 * (i + nSmp `div` 32)))      -- まん中の半分で「ゆれ」をはかる（立ち上がりをよける）
    d = 20 * logBase 10 (rmsOf x + 1e-9)
    c = centroidOf (powerSpec x (i2d rate))
    a = attackOf env 0.005
    g = modFeel (modSpec half (i2d rate / 8)) 70 140

data World = World
  { com :: !Com, sel :: !Int, hi, tNext :: !Double
  , res :: !(V.Vector Res), shown :: ![Double]    -- 6 つの履歴書、いま見せている凧
  , ghost :: Maybe [Double] }                     -- 1 つ前の凧

main :: IO ()
main = runSketch (sketch "107-00 Sound descriptors" (startW com0 0))
  { skBack = col hall
  , skStart = \_ -> printSelfTest selfTest >> let w = startW com0 0 in evaluate (sumOf (map rgh (V.toList (res w)))) >> pure w
  , skStep = \env dt w -> runW com w (step env (f2d dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "sound_descriptors" env (scene env w) >> pure w
      k -> runW com w (onEvent env ev k w) }

startW :: Com -> Double -> World
startW c now = World c { cAuto = True } 0 1 (now + 4) (V.fromList (map (`resume` 1) specs)) [0, 0, 0, 0] Nothing

pick :: Env -> Int -> World -> (World, [Snd])
pick env i w = (w { ghost = Just (kite (cur w)), sel = k, tNext = nowS env + 4 }, [Buf (wave (res w V.! k)) (i2d rate) 0.8 0])
  where k = (i + 6) `mod` 6

cur :: World -> Res
cur w = res w V.! sel w

step :: Env -> Double -> World -> (World, [Snd])
step env dt w0 = (w { shown = sh, com = com w }, ss)
  where
    (w, ss) = if cAuto (com w0) && nowS env > tNext w0 then pick env (sel w0 + 1) w0 else (w0, [])
    sh = let ns = zipWith (\v r -> v + (r - v) * ease dt 0.16) (shown w) (kite (cur w)) in sumOf ns `seq` ns

kitePts :: Float -> Float -> Float -> [Double] -> [(Float, Float)]    -- 4 つの数を、上・右・下・左にのばす
kitePts cx cy r vs = [ (cx + r * d2f v * dx, cy + r * d2f v * dy) | (v, (dx, dy)) <- zip vs [(0, -1), (1, 0), (0, 1), (-1, 0)] ]

kiteAt :: Float -> Float -> Float -> [Double] -> RGB -> Float -> Picture
kiteAt cx cy r vs c wt = Pictures (
  [ Color (col linec) (poly (kitePts cx cy r [q, q, q, q])) | q <- [0.5, 1] ]
  ++ [ seg 255 1 linec (cx - r) cy (cx + r) cy, seg 255 1 linec cx (cy - r) cx (cy + r) ]
  ++ [ Color (colA (255 * (0.75 - 0.5 * s1 * d2f (va + vb) / 2)) c) (Polygon [mix s0 a, mix s1 a, mix s1 b, mix s0 b])      -- まん中ほど明るい
     | k <- [0 .. 7 :: Int], let { s0 = i2f k / 8; s1 = i2f (k + 1) / 8 }, ((a, va), (b, vb)) <- zip pv (drop 1 pv ++ take 1 pv) ]
  ++ [ lineP wt c (ps ++ take 1 ps) ])
  where
    ps = kitePts cx cy r vs
    pv = zip ps vs
    mix s (x, y) = (cx + (x - cx) * s, cy + (y - cy) * s)

ribbon :: Sig -> Float -> Float -> Float -> Float -> RGB -> Picture   -- 音の大きさの輪かくを、上下対称のリボンに
ribbon e x y w h c = Color (colA 190 c) (Pictures (zipWith (\(x1, a) (x2, b) -> Polygon [(x1, y - a), (x2, y - b), (x2, y + b), (x1, y + a)]) ps (drop 1 ps)))
  where
    n = U.length e
    ps = [ (x + w * i2f i / i2f n, d2f (e U.! i) * h + 0.7) | i <- [0, 2 .. n - 1] ]

cards :: Env -> [(Float, Float, Float, Float)]    -- 右の 6 枚のカードの場所
cards env = [ (x0 + i2f (i `mod` 3) * (w + 14), 92 + i2f (i `div` 3) * (h + 14), w, h) | i <- [0 .. 5 :: Int] ]
  where
    x0 = 30 + envW env * 0.42 + 22
    w = (envW env - x0 - 58) / 3
    h = (envH env - 156) / 2

scene :: Env -> World -> Picture
scene env w = view env (
  [ hallBg env
  , hudTitle env "Sound descriptors: a sound as four numbers" "1-6 choose a sound   LEFT RIGHT previous, next   UP DOWN strength of high partials   click play   A auto   R restart   Q sound   S save"
  , panelBox 30 92 w1 h1
  , say (nm (at' specs (sel w) (Spec1 "" 0 [] [] 0 0 (0, 0) 0))) 54 128 c 24 L
  , say ("high partials x " ++ fmtN (hi w) 2) (30 + w1 - 22) 126 dimc 14 R
  , case ghost w of { Just g -> Color (colA 130 dimc) (poly (kitePts cx cy r g)); Nothing -> Blank }
  , kiteAt cx cy r (shown w) c 3
  , say ("level " ++ fmtN (db o) 1 ++ " dB") cx (cy - r - 12) ink 15 C, say ("attack " ++ fmtN (att o * 1000) 0 ++ " ms") cx (cy + r + 26) ink 15 C
  , say "centroid" (cx + r + 10) (cy - 4) ink 14 L, say (fmtN (cen o) 0 ++ " Hz") (cx + r + 10) (cy + 17) ink 15 L
  , say "roughness" (cx - r - 10) (cy - 4) ink 14 R, say (fmtN (rgh o) 2) (cx - r - 10) (cy + 17) ink 15 R
  , ribbon (outline o) 56 (92 + h1 - 84) (w1 - 52) 84 c
  , seg 255 1.5 ink (56 + ph * (w1 - 52)) (92 + h1 - 126) (56 + ph * (w1 - 52)) (92 + h1 - 42)
  , say "Outline of the loudness (1.5 s).  Thin kite: the previous sound" 56 (92 + h1 - 18) dimc 14 L ]
  ++ [ Pictures [ panelBox x y gw' gh', if i == sel w then frameR 2.5 q 14 x y gw' gh' else Blank
                , say (show (i + 1) ++ "  " ++ nm s) (x + 16) (y + 28) (if i == sel w then ink else dimc) 15 L
                , kiteAt (x + gw' / 2) (y + gh' * 0.44) (min (gw' * 0.36) (gh' * 0.29)) (kite e) q 2
                , ribbon (outline e) (x + 16) (y + gh' - 38) (gw' - 32) 44 q ]
     | (i, ((x, y, gw', gh'), s, e, q)) <- ixs (zipWith4 (,,,) (cards env) specs (V.toList (res w)) tone6) ]
  ++ [ soundBadge env (com w), autoBadge env (com w), drawSelfTest env ])
  where
    o = cur w
    c = at' tone6 (sel w) ink
    w1 = envW env * 0.42
    h1 = envH env - 142
    cx = 30 + w1 / 2
    cy = 96 + h1 * 0.43
    r = min (w1 * 0.305) (h1 * 0.29)
    ph = d2f (clampv ((nowS env - (tNext w - 4)) / (i2d nSmp / i2d rate)) 0 1)

onEvent :: Env -> Event -> Btn -> World -> (World, [Snd])
onEvent env ev k w = case k of
  Ch 'q' -> (w { com = toggleSound c }, [])
  Ch 'a' -> (w { com = c { cAuto = not (cAuto c) } }, [])
  Ch 'r' -> (startW c (nowS env), [])
  ArrR -> pick env (sel w + 1) manual
  ArrL -> pick env (sel w - 1) manual
  ArrU -> tilt 1.15
  ArrD -> tilt (1 / 1.15)
  _ | d >= 1 && d <= 6 -> pick env (d - 1) manual
  _ -> case clickOf env ev of
    Just (mx, my) -> let c1 = firstClick c in case [ i | (i, (x, y, gw', gh')) <- ixs (cards env), mx >= x, mx < x + gw' + 14, my >= y, my < y + gh' + 14 ] of
      (i : _) -> pick env i w { com = c1 { cAuto = False } }
      _ -> pick env (sel w) w { com = c1 }
    Nothing -> (w, [])
  where
    c = com w
    d = digitOf k
    manual = w { com = c { cAuto = False } }
    tilt q = let { h = clampv (hi w * q) 0.4 1.4; s = at' specs (sel w) (Spec1 "" 0 [] [] 0 0 (0, 0) 0) } in pick env (sel w) manual { hi = h, res = res w V.// [(sel w, resume s h)] }

-- ---------- やってみよう ----------
-- 1. 凧がいちばん「左」にのびるのはどれ？ それは 1 秒に何回くらいゆれている？（specs の (48, 0.9) を見る）
-- 2. ↑↓ で高い倍音を変えると、4 つの数のうちどれが動く？ 動かないのは？
-- 3. ★ specs の 3 番の立ち上がりを 0.004 から 0.2 にすると、「はじく弦」は何に聞こえる？
-- 4. この 4 つの数では区別できない 2 つの音を考えてみよう（ヒント：高さは入っていない）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("純音の重心は、その音の周波数（200・1000.5・3333 Hz、±0.5 %）", and [ near (centroidOf (powerSpec (synth base { f0 = f } 1) (i2d rate))) f (f * 0.005) | f <- [200, 1000.5, 3333] ])
  , ("はかった立ち上がりは、設計した時間と 1 目もり（5 ms）以内で一致", and [ near (attackOf (envRms (synth base { atk = a } 1) (i2d rate) 0.005 0.01) 0.005) a 0.005 | a <- [0.03, 0.08, 0.2, 0.4] ])
  , ("2 倍の振幅で大きさは +6.02 dB、重心と立ち上がりは変わらない", near (db b - db a4) (20 * logBase 10 2) 1e-6 && near (cen a4) (cen b) 1e-6 && near (att a4) (att b) 1e-9)
  , ("高い倍音を強くすると、重心が上がる（" ++ fmtN (cen a4) 0 ++ " → " ++ fmtN (cen c) 0 ++ " Hz）", cen c > cen a4 * 1.05)
  , ("ざらつきは、1 秒 70 回のゆれ > 4 回のゆれ > ゆれなし", m 70 0.8 > 3 * m 4 0.8 && m 4 0.8 > m 0 0 + 0.01)
  , ("6 つの音で、ざらつきがいちばん大きいのはブザー、立ち上がりが速い 2 つは弦と鐘", argMax (map rgh al) == 4 && and [ if i == 2 || i == 3 then att q < 0.02 else att q > 0.005 | (i, q) <- ixs al ])
  , ("同じ設計図からは、いつも同じ波（雑音も種つき）", all (\s -> intHash (synth s 1) == intHash (synth s 1) && rmsOf (synth s 1) > 0.01) (drop 5 specs)) ]
  where
    base = Spec1 "" 440 [1] [] 0.05 0 (0, 0) 0.5
    four = base { amps = [1, 0.5, 0.3, 0.2] }
    a4 = resume four 1
    b = resume four { lev = 1 } 1
    c = resume four 1.3
    m r q = rgh (resume base { f0 = 1000, wob = (r, q) } 1)
    al = map (`resume` 1) specs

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
