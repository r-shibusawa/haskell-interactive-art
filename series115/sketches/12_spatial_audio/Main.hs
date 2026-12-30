-- ============================================
-- 12 音で場所を知らせる 🔊 ─ 右から来た音は、右の耳に少し早く、少し大きくとどく。その時間差と大きさの差をまねると、イヤホンの中に「向き」ができる。
-- 時間差は、頭をまるい球とみなした近似の式：(半径 ÷ 音の速さ) × (角度 + sin 角度)。最大で約 0.66 ミリ秒。大きさの差の曲線は、この教材で決めた模型。
-- ただし、前 30 度と後ろ 30 度（真横をはさんで反対側）は、時間差も大きさの差も同じ。区別できない。頭を少し回すと、前の鳥と後ろの鳥で変わり方が逆になり、分かる。
-- 本物の耳では、耳たぶの形による音色のちがいも手がかりになる（ここでは入れていない）。
-- クリックか Q 音の入・切（小さめの音量、できればイヤホンで）　← → 頭を回す　↑↓ 鳥を動かす　スペース もう一度鳴く　1〜3 手がかり　N 別の鳥　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Art.Runtime (isTestMode)
import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (SomeException, try)
import Control.Monad (unless, when)
import Data.Bits (shiftR, xor, (.|.))
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

headR, airV, levelD, fsE, longS, nTime, nLev :: Double
headR = 0.0875                                -- 頭の半径 [m]
airV = 343                                    -- 音の速さ [m/秒]
levelD = 8                                    -- ★ 真横での大きさの差 [dB]（この教材で決めた数）
fsE = 44100                                   -- 1 秒の標本の数
longS = 0.75                                  -- 鳥の声の長さ [秒]
nTime = 0.03                                  -- 耳が聞きとる時間差 [ミリ秒] のばらつき（この教材で決めた数）
nLev = 0.6                                    -- 同じく、大きさ [dB] のばらつき

cueNames :: [String]
cueNames = ["time only", "level only", "both"]

side, itd, ild :: Double -> Double
side a = asin (clampv (sin a) (-1) 1)         -- 頭から見た角度 → 左右のかたより（−90〜90 度）。前と後ろの区別は消える
itd a = let b = side a in (headR / airV) * (b + sin b)      -- 左右の時間差 [秒]。＋ = 右の耳が早い
ild a = levelD * sin a                        -- 左右の大きさの差 [dB]。＋ = 右の耳が大きい

song :: Double -> Double                      -- 合成の鳥の声：2 つの短い音。1 つの式なので、どんな細かい時間のずれも正確に作れる
song t = 0.5 * (note 0.03 0.26 760 + note 0.36 0.3 600)
  where
    note t0 long f
      | u <= 0 || u >= 1 = 0
      | otherwise = e * (sin p + 0.35 * sin (2 * p) + 0.12 * sin (3 * p))
      where u = (t - t0) / long
            a = sin (pi * min 1 (u * 6) * 0.5)
            e = a * a * (1 - u) ** 1.2 * min 1 ((1 - u) * 8)
            p = 2 * pi * f * (t - t0)

ears :: Double -> Int -> Double -> (U.Vector Double, U.Vector Double)      -- 左右の耳の波を作る（角度、手がかり、標本化周波数）
ears a cue fs = (U.generate n (\i -> song (i2d i / fs - d - 0.001) / g / m), U.generate n (\i -> song (i2d i / fs + d - 0.001) * (g / m)))
  where n = jsRound (longS * fs)
        d = if cue == 1 then 0 else itd a / 2
        g = 10 ** ((if cue == 0 then 0 else ild a) / 40)
        m = max g (1 / g)

data Heard = Heard { hTurn, hT, hL :: !Double }              -- 聞いた記録：頭の向き、時間差 [ミリ秒]、大きさの差 [dB]

guess :: [Heard] -> Int -> [Double]           -- 聞いた記録から、10 度ごと 36 方向のそれぞれが、どれくらいありそうか（足すと 1）
guess hs cue = map (/ z) p
  where
    ll = [ foldl' (\s h -> let a = i2d i * pi / 18 - hTurn h in s - (if cue /= 1 then sq ((hT h - itd a * 1000) / (nTime * 1.6)) else 0) - (if cue /= 0 then sq ((hL h - ild a) / (nLev * 1.6)) else 0)) 0 hs | i <- [0 .. 35 :: Int] ]
    sq v = 0.5 * v * v
    mx = maxOf ll
    p = map (\v -> exp (v - mx)) ll
    z = sumOf p

listen :: Double -> Double -> [Heard] -> Rand [Heard]        -- 1 回聞いて、記録に足す（新しい 6 回まで）
listen th turn hs = do
  a <- randn
  b <- randn
  let q = hs ++ [Heard turn (itd (th - turn) * 1000 + nTime * a) (ild (th - turn) + nLev * b)]
  pure (drop (length q - 6) q)

data World = World
  { bird, turnH, goal :: !Double, cue, seed :: !Int, tm, clock :: !Double, heard :: ![Heard], ringT :: !Double, ph :: !Int, chirps :: !Bool     -- bird：鳥の向き、turnH：頭の向き、ringT：鳴いてからの時間、chirps：いま鳴いた
  , sndUsed, sndOn, auto :: !Bool }

start12 :: World
start12 = World 0.6 0 0 2 1 0 0 [] 9 (-1) False False False True

chirp, newBird :: World -> World
chirp w = w { heard = withSeed (1200 + seed w * 31 + length (heard w) + jsRound (turnH w * 50)) (listen (bird w) (turnH w) (heard w)), ringT = 0, chirps = True }
newBird w = w { bird = if abs (cos b) < 0.3 then b + 0.6 else b, heard = [] }
  where b = i2d (withSeed (1700 + seed w) (rndInt 36)) * pi / 18

singNow :: World -> IO World                     -- いま鳴いたのなら、音が「入」のときだけ鳴らす
singNow w = do
  when (chirps w && sndOn w) (playEars (ears (bird w - turnH w) (cue w) fsE) fsE 0.7)
  pure w { chirps = False }

main :: IO ()
main = runSketch (sketch "115-12 Tell the place with sound" start12)
  { skBack = col night
  , skStart = \_ -> printSelfTest selfTest >> pure start12
  , skStep = \_ dt w -> singNow (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = onEvent }

step :: Double -> World -> World
step dt w0 = w2 { turnH = turnH w2 + clampv (goal w2 - turnH w2) (-0.5 * dt) (0.5 * dt) }
  where
    w1 = w0 { tm = tm w0 + dt, ringT = ringT w0 + dt }
    c = clock w1 + dt
    u = fmod c 10
    p | u < 1 = 0
      | u < 3.6 = 1
      | u < 6.5 = 2
      | otherwise = 3 :: Int
    w2 | not (auto w1) = w1
       | p == ph w1 = w1 { clock = c }
       | otherwise = (go w1 { clock = c }) { ph = p }
    go w = case p of
      0 -> let { sd = floorI (c / 10) + 1; q = w { seed = sd } } in (if sd > 1 then newBird q else q) { heard = [], goal = 0 }
      2 -> w { goal = 0.45 }
      _ -> chirp w

onEvent :: Env -> Event -> World -> IO World
onEvent env ev w = case clickOf env ev of
  Just _ | not (sndUsed w) -> wakeSound >> singNow (chirp w { sndUsed = True, sndOn = True })
         | otherwise -> pure w
  Nothing -> case keyOf ev of
    Ch 'q' | sndOn w -> pure w { sndOn = False }
           | otherwise -> wakeSound >> singNow (chirp w { sndUsed = True, sndOn = True })
    Ch 's' -> saveSvg "spatial_audio" env (scene env w) >> pure w
    Ch 'a' -> pure w { auto = not (auto w) }
    Ch 'r' -> pure start12 { sndUsed = sndUsed w, sndOn = sndOn w }
    ArrL -> pure m { goal = max (-1.6) (goal w - 0.15) }
    ArrR -> pure m { goal = min 1.6 (goal w + 0.15) }
    ArrU -> pure m { bird = wrapPi (bird w - pi / 18), heard = [] }
    ArrD -> pure m { bird = wrapPi (bird w + pi / 18), heard = [] }
    Spc -> singNow (chirp m)
    Ch 'n' -> singNow (chirp (newBird m { seed = seed w + 1 }))
    b | digitOf b >= 1 && digitOf b <= 3 -> pure m { cue = digitOf b - 1, heard = [] }
    _ -> pure w
  where m = w { auto = False }

scene :: Env -> World -> Picture
scene env wd = view env (
  [ houseBg env, hudTitle env "Tell the place with sound" "click or Q sound   LEFT RIGHT head   UP DOWN bird   SPACE sing again   1-3 cues   N another bird   A auto   R restart   S save"
  , clipBox x y w h 16 (
      [ gradBox x y w h (74, 84, 98) (58, 74, 72), softDot cx cy (r * 1.7) glass 0.18 ]
      ++ [ dotA 235 (mixCol (70, 78, 96) glass (min 1 (v * 3.2))) qx qy (13 + 30 * d2f (sqrt (min 1 (v * 1.6)))) | (i, p) <- ixs pr, let { v = if null (heard wd) then 1 / 36 else p; (qx, qy) = pt (i2d i * pi / 18) (r * 1.16) } ]
      ++ [ potPlant qx (qy + 18) 52 (i `mod` 3) 0 | i <- [0 .. 11 :: Int], let (qx, qy) = pt (i2d i * pi / 6 + 0.26) (r * 0.93) ]
      ++ [ ringAt (200 * (1 - d2f u / 0.9)) 3 glass bx by (40 + 2 * r * d2f u) | ringT wd < 1.2, k <- [0, 1, 2], let u = ringT wd - k * 0.16, u > 0, u < 0.9 ]
      ++ [ uncurry (uncurry (dashSeg 100 1.5 ink) (pt (turnH wd + pi / 2) (r * 0.62))) (pt (turnH wd - pi / 2) (r * 0.62))
         , seg 255 2 skyb bx by eax eay, seg 255 2 terra bx by ebx eby, say "front" (fst fr) (snd fr + 5) ink 14 C
         , topWalker cx cy (turnH wd - pi / 2) 74 dusk False, dotA 255 skyb eax eay 11, dotA 255 terra ebx eby 11
         , dashPoly 200 1.5 ink [ (mx + 20 * cos a, my + 20 * sin a) | i <- [0 .. 9 :: Int], let a = i2f i * pi / 5 ], say "sounds the same here" mx (my + 38) ink 14 C ]
      ++ birdPic (tm wd) bx by (ringT wd < 0.7)
      ++ [ tag (x + 14) (y + 12) (min 470 (w - 28)) ink (if null (heard wd) then "A bird will sing. Where does it come from?" else if maxOf pr > 0.55 then "Heard while turning the head: front or back is clear" else if length (heard wd) == 1 then "Heard once: two answers remain, front or back" else "Not decided yet. Turn the head and listen again") ])
  , frameP x y w h
  -- ---- 右上：2 つの耳にとどく波
  , sayFit ("Waves at the two ears (first 6 ms of the sound)   cue: " ++ at' cueNames (cue wd) "") rx 108 ink 14 L rw, panelBox rx 120 rw 150 ]
  ++ concat [ [lineP 2.5 c [ (rx + 70 + i2f i / 240 * (rw - 84), yc - 34 * d2f (song (0.076 + i2d i / 240 * 0.006 - (s * d) / 2000) * 1.6 * 10 ** ((-s * lv) / 40))) | i <- [0 .. 240 :: Int] ], say nm (rx + 12) (yc + 5) c 14 L] | (nm, c, s, yc) <- [("left", terra, 1, 160), ("right", skyb, -1, 228)] ]
  ++ [ sayFit ("time gap " ++ fmtN (abs d) 2 ++ " ms (" ++ far d "first" ++ ")    level gap " ++ fmtN (abs lv) 1 ++ " dB (" ++ far lv "louder" ++ ")") rx 294 ink 14 L rw
  -- ---- 右中：角度と時間差のグラフ
     , plotAxes g "angle from the head [deg] (0 front, +-180 back)" "time gap of the ears [ms]" [-180, -90, 0, 90, 180] [-0.66, 0, 0.66], seg 255 1 linec (gX g 0) (gy g) (gX g 0) (gy g + gh g)
     , drawCurve g glass 3.5 [ (a, itd (a * pi / 180) * 1000) | i <- [0 .. 120 :: Int], let a = i2d (i * 3 - 180) ], dashSeg 170 1.5 ink (gx g) yv (gx g + gw g) yv, dotA 255 ink (gX g (degOf rel)) yv 13, ringAt 255 2 ink (gX g (degOf (pi - rel))) yv 13
  -- ---- 右下：聞いた記録
     , sayFit ("heard " ++ show (length (heard wd)) ++ " times.  Is it in front or behind (first direction)?") rx yy ink 14 L rw ]
  ++ concat [ [say nm rx ry dimc 14 L, hbar (rx + 54) (ry - 10) (rw - 120) 11 v c, say (fmtN (v * 100) 0 ++ " %") (rx + rw) ry ink 14 R] | (i, (nm, v, c)) <- ixs [("front", front, glass), ("back", back, dusk)], let ry = yy + 28 + i2f i * 26 ]
  ++ [ say ("head turned by " ++ fmtN (turnH wd * 180 / pi) 0 ++ " deg") rx (yy + 84) dimc 14 L | yy + 90 < envH env - 34 ]
  ++ [ say (if sndOn wd then "Sound: on (Q: off)" else if sndUsed wd then "Sound: off (Q: on)" else "Sound: off (click or Q: on; start with a low volume)") 30 (envH env - 14) (if sndOn wd then terra else dimc) 14 L, autoBadge env (auto wd), drawSelfTest env ])
  where
    rel = bird wd - turnH wd
    pr = guess (heard wd) (cue wd)
    (x, y, w, h) = (40, 88, envW env * 0.52, envH env - 138)
    (cx, cy, r) = (x + w / 2, y + h * 0.52, min w h * 0.37)
    pt a q = (cx + d2f (sin a) * q, cy - d2f (cos a) * q)
    (bx, by) = pt (bird wd) (r * 0.78)
    (eax, eay) = pt (turnH wd + pi / 2) 24
    (ebx, eby) = pt (turnH wd - pi / 2) 24
    (mx, my) = pt (2 * turnH wd + pi - bird wd) (r * 0.78)
    fr = pt (turnH wd) (r * 0.33)
    rx = x + w + 48
    rw = envW env - rx - 36
    d = if cue wd == 1 then 0 else itd rel * 1000
    lv = if cue wd == 0 then 0 else ild rel
    far v s | abs v < 1e-6 = "same"
            | otherwise = (if v > 0 then "right " else "left ") ++ s
    g = G (rx + 30) 336 (rw - 30) (max 110 (envH env * 0.24)) (-180) 180 (-0.75) 0.75
    degOf a = wrapPi a * 180 / pi
    yv = gY g (itd rel * 1000)
    yy = gy g + gh g + 66
    (front, back) = if null (heard wd) then (0.5, 0.5) else foldl' (\(!a, !b) (i, p) -> let c = cos (i2d i * pi / 18) in if c > 1e-9 then (a + p, b) else if c < -1e-9 then (a, b + p) else (a + p / 2, b + p / 2)) (0, 0) (ixs pr)

birdPic :: Double -> Float -> Float -> Bool -> [Picture]
birdPic t x y sing =
  [ softDot x y 46 glass 0.6, Translate x y (Pictures
      [ ell 255 terra 0 4 40 30, ell 255 (mixCol terra ink 0.45) (-2) 9 24 15, dotA 255 terra 13 (-9) 22, turnAt 0 0 0.3 [ell 255 (mixCol terra night 0.4) (-8) 2 24 13], polyA 255 (mixCol terra night 0.4) [(-18, 2), (-36, -4), (-34, 8)]
      , polyA 255 glass [(22, -12), (34, -9 - o), (23, -8)], polyA 255 glass [(22, -8), (32, -6 + o), (22, -4)], dotA 255 night 16 (-11) 4.5 ]) ]
  where o = if sing then 4 + 3 * d2f (sin (t * 20)) else 0

-- ---------- やってみよう ----------
-- 1. 音を入れて（小さめから）、目をとじて N。左右は分かる？ 前か後ろかは？
-- 2. スペースで聞いて、→ で頭を回して、もう一度スペース。黄色い丸は、いくつ残る？
-- 3. 1（時間差だけ）と 2（大きさの差だけ）を聞きくらべよう。どちらが「外」から聞こえる？
-- 4. ★ headR を 0.2 にすると（大きな頭）、グラフはどう変わる？
-- 5. 音が聞こえない人・片方の耳で聞く人にも場所を知らせるには、何をいっしょに使う？（光、振動、文字）

-- ---- 自己テスト（音は鳴らさない）
selfTest :: [(String, Bool)]
selfTest =
  [ ("前と後ろの鏡の位置（真横をはさんで反対）では、時間差も大きさの差も同じ", and [ near (itd a) (itd (pi - a)) 1e-12 && near (ild a) (ild (pi - a)) 1e-9 | a <- as ])
  , ("頭を 20 度回すと、前と後ろで時間差の変わる向きが逆になる", and [ f < -2e-5 && (if a < 0.9 then b > 2e-5 else b > f + 2e-5) | a <- [0.3, 0.6, 1], let { f = itd (a - 0.35) - itd a; b = itd (pi - a - 0.35) - itd (pi - a) } ])
  , ("時間差は最大 0.66 ミリ秒、正面と真後ろで 0、左右で符号が逆", and [ abs (itd a) < 0.00066 && near (itd a) (negate (itd (-a))) 1e-12 | a <- as ] && near (itd 0) 0 1e-9 && near (itd pi) 0 1e-12 && itd (pi / 2) > 0.00065)
  , ("大きさの差は ±8 dB をこえない", and [ abs (ild a) <= levelD + 1e-9 | a <- as ] && near (ild (pi / 2)) levelD 1e-9)
  , ("作った 2 つの波をずらして重ねると、植えた時間差がもどる（1 標本以内）", near (i2d best / fsE) (itd 1.1) (1 / fsE) && best > 10)
  , ("2 つの波の大きさの比も、式のとおり。大きさは 1 をこえない", near (20 * logBase 10 (pw q1 / pw q0)) (ild 1.1) 0.05 && U.all (\v -> abs v < 1) q0 && U.all (\v -> abs v < 1) q1)
  , ("1 回聞いただけでは前と後ろが半々。頭を回してもう 1 回聞くと、40 回とも前後が当たる", length trials == 40 && all fst trials && all snd trials) ]
  where
    as = [ i2d i * pi / 36 | i <- [0 .. 71 :: Int] ]
    (e0, e1) = ears 1.1 0 fsE
    best = snd (foldl' (\(!b, !k0) k -> let { l = U.slice (1200 + k) 3800 e0; s = U.sum (U.zipWith (*) (U.slice 1200 3800 e1) l) / sqrt (U.sum (U.map (\v -> v * v) l)) } in if s > b then (s, k) else (b, k0)) (-1, 0) [-30 .. 30 :: Int])
    (q0, q1) = ears 1.1 2 fsE
    pw v = sqrt (U.sum (U.map (\z -> z * z) v))
    trials = withSeed 12 (mapM (\t -> do
      let th = i2d (at' [2, 3, 4, 14, 15, 16, 20, 21, 32, 33] (t `mod` 10) (2 :: Int)) * pi / 18
      l1 <- listen th 0 []
      l2 <- listen th 0.45 l1
      let front = sumOf [ p | (k, p) <- ixs (guess l1 2), cos (i2d k * pi / 18) > 0 ]
      pure (near front 0.5 0.02, cos (i2d (argMax (guess l2 2)) * pi / 18) * cos th > 0)) [0 .. 39 :: Int])

-- ==================================================
-- ここから下は「空間の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（夕方の温室：苔、素焼きの鉢、すみれ色の夕やみ、あたたかいガラスの光）
type RGB = (Float, Float, Float)

night, panelc, linec, ink, dimc, moss, terra, dusk, glass, skyb, okc, badc, skin :: RGB
night = (38, 32, 52)                          -- 背景
panelc = (54, 46, 70)                         -- 板
linec = (92, 80, 110)                         -- 線
ink = (250, 240, 220)                         -- 文字
dimc = (198, 186, 204)                        -- 小さい文字
moss = (150, 180, 96)
terra = (226, 124, 84)
dusk = (164, 142, 214)
glass = (250, 206, 128)
skyb = (126, 178, 200)
okc = (158, 208, 128)
badc = (255, 130, 108)
skin = (232, 186, 156)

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
  in if not (l > 0) then Blank else Pictures [ linePA a wt c [p s, p (min l (s + 6))] | s <- takeWhile (< l) (iterate (+ 12) 0) ]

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

-- すみれ色の夕やみと、温室の骨組み（ふつうの大きさのときは 1 回だけ作って使いまわす）
houseBg :: Env -> Picture
houseBg env = if envW env == 1280 && envH env == 800 then bg1280 else duskBg (envW env) (envH env)

bg1280 :: Picture
bg1280 = duskBg 1280 800

duskBg :: Float -> Float -> Picture
duskBg w h = Pictures (gradPoly 90 (0, 0) (w, h) (col . tone) [(0, 0), (w, 0), (w, h), (0, h)] : [ seg 13 2 glass x h (x + h * 0.6) 0 | x <- takeWhile (< w) (iterate (+ 150) (-h)) ])
  where c0 = mixCol night (84, 66, 104) 0.55
        c1 = mixCol night (46, 38, 62) 0.1
        c2 = mixCol night (120, 74, 70) 0.4
        tone t = if t < 0.5 then mixCol c0 c1 (t / 0.5) else mixCol c1 c2 ((t - 0.5) / 0.5)

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ boxA 255 terra 0 20 12 26, say t 30 41 ink 21 L, sayFit s 30 68 dimc 14 L (envW env - 60) ]

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 222) (envH env - 14) (if on then terra else dimc) 14 R

frameP :: Float -> Float -> Float -> Float -> Picture     -- 絵のまわりの細い枠
frameP = frameR 1.5 linec 16

tag :: Float -> Float -> Float -> RGB -> String -> Picture     -- 絵の上の、1 行の説明の札
tag x y w c s = Pictures [ roundA 215 night 9 x y w 32, sayFit s (x + 12) (y + 21) c 14 L (w - 24) ]

mouseP :: Env -> (Double, Double)             -- いまのマウスの位置（p5.js の mouseX, mouseY）
mouseP env = let (x, y) = mouseXY env (envMouse env) in (f2d x, f2d y)

type P2 = (Double, Double)

hyp :: Double -> Double -> Double
hyp a b = sqrt (a * a + b * b)

wrapPi :: Double -> Double                    -- 角度を −π〜π に
wrapPi a = a - 2 * pi * i2d (jsRound (a / (2 * pi)))

whileLt :: Double -> Double -> Double -> [Double]     -- a から h ずつ足して、b より小さい間（p5.js の for と同じ足し方）
whileLt a b h = takeWhile (< b) (iterate (+ h) a)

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
dashPoly :: Float -> Float -> RGB -> [(Float, Float)] -> Picture         -- 点線の、閉じた形
dashPoly a wt c ps = Pictures (zipWith (\(x1, y1) (x2, y2) -> dashSeg a wt c x1 y1 x2 y2) ps (drop 1 ps ++ take 1 ps))
-- ---- 絵の道具：温室・鉢植え・人・手
glassHouse :: Float -> Float -> Float -> Float -> Float -> Picture       -- 夕空、遠くの木、温室の骨組み、床（fl = 床の高さ 0〜1）
glassHouse x y w h fl = Pictures (
  [ gradBox x y w (gy - y) (104, 82, 138) (246, 172, 120), softDot (x + w * 0.72) (y + h * fl * 0.72) (h * 0.5) (255, 220, 150) 0.75 ]
  ++ [ under c gy [ (x + w * u, gy - h * d2f (0.2 - 0.055 * q + 0.05 * sin (v * (6 + 5 * q) + q * 2) + 0.02 * sin (v * 41 + q))) | i <- [0 .. 50 :: Int], let { u = i2f i / 50; v = f2d u } ]
     | (q, c) <- [(0, (150, 112, 134)), (1, (104, 92, 104)), (2, (70, 82, 74))] ]
  ++ [ houseBars x y w h fl ]
  ++ [ seg 60 1 (255, 236, 190) (bar i + 3) y (bar i + 3) gy | i <- [0 .. 6] ]
  ++ [ gradBox x gy w (y + h - gy) (142, 92, 78) (82, 58, 72) ]
  ++ [ seg 90 1.5 (60, 44, 60) x yy (x + w) yy | i <- [1 .. 5], let yy = gy + (y + h - gy) * i * i / 36 ]
  ++ [ seg 90 1.5 (60, 44, 60) (x + w / 2 + i * w * 0.07) gy (x + w / 2 + i * w * 0.2) (y + h) | i <- [-8 .. 8] ])
  where gy = y + h * fl
        bar i = x + w * i / 6

houseBars :: Float -> Float -> Float -> Float -> Float -> Picture        -- 温室の骨組みだけ
houseBars x y w h fl = Pictures (seg 255 3 c x (y + h * fl * 0.42) (x + w) (y + h * fl * 0.42) : [ seg 255 4 c (x + w * i / 6) y (x + w * i / 6) (y + h * fl) | i <- [0 .. 6] ])
  where c = (66, 54, 74)

potPlant :: Float -> Float -> Float -> Int -> Double -> Picture          -- 鉢植え。(x, y) = 鉢の底のまん中、s = 高さ。kind 0 = 広い葉、1 = 細い葉、2 = 花
potPlant x y s kind sway = Pictures (ell 70 (20, 14, 30) x y (pw * 1.3) (s * 0.07) : concatMap leaf [0 .. 6]
  ++ [ polyA 255 terra [(x - pw / 2, ty), (x + pw / 2, ty), (x + pw * 0.36, y), (x - pw * 0.36, y)]
     , roundA 255 (mixCol terra (255, 220, 180) 0.25) (s * 0.015) (x - pw * 0.56) (ty - s * 0.03) (pw * 1.12) (s * 0.075)
     , polyA 60 (90, 40, 40) [(x + pw * 0.1, ty + s * 0.045), (x + pw / 2, ty + s * 0.045), (x + pw * 0.36, y), (x + pw * 0.12, y)] ])
  where
    pw = s * 0.36
    ty = y - s * 0.3
    leaf i =
      let u = (i2d i - 3) / 3
          a = u * 0.95 + sway * (1 - 0.4 * abs u)
          len = s * d2f (0.68 - 0.16 * abs u + 0.05 * sin (i2d i * 2.7))
          (tx, tt) = (x + d2f (sin a) * len, ty - d2f (cos a) * len)
          c = mixCol moss (if odd (i :: Int) then (92, 140, 96) else (196, 206, 116)) 0.4
      in [ lineP (max 1.5 (s * 0.014)) (mixCol moss (40, 60, 50) 0.4) (bez (if s < 100 then 5 else 9) (x, ty) (x, ty - len * 0.3) (x + d2f (sin (a * 0.4)) * len * 0.55, ty - len * 0.55) (tx, tt))
         , turnAt tx tt a [ if kind == 1 then ell 255 c 0 (s * 0.1) (s * 0.055) (s * 0.36) else ell 255 c 0 (s * 0.05) (s * 0.15) (s * 0.25) ] ]
         ++ (if kind == 2 then flower tx tt s (if odd i then glass else terra) else [])

flower :: Float -> Float -> Float -> RGB -> [Picture]                    -- 5 枚の花びら
flower x y s c = [ dotA 255 c (x + d2f (cos (k * 1.257)) * s * 0.04) (y + d2f (sin (k * 1.257)) * s * 0.04) (s * 0.055) | k <- [0 .. 4] ] ++ [ dotA 255 (255, 246, 214) x y (s * 0.04) ]
topWalker :: Float -> Float -> Double -> Float -> RGB -> Bool -> Picture -- 上から見た人。a = 向き（右が 0）、gear = 頭にかぶる表示
topWalker x y a s c gear = turnAt x y a (
  [ ell 70 (10, 8, 20) (-s * 0.04) (s * 0.06) (s * 0.62) (s * 1.05), ell 255 (mixCol c night 0.25) 0 0 (s * 0.46) s, dotA 255 (mixCol c (255, 240, 210) 0.35) (s * 0.03) 0 (s * 0.5) ]
  ++ [ if gear then roundA 255 ink (s * 0.06) (s * 0.16) (-s * 0.2) (s * 0.16) (s * 0.4) else fanA 255 (mixCol c night 0.55) (0, 0) (arcPts 0 0 (s * 0.5) (s * 0.5) (pi / 2) (3 * pi / 2)) ])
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
-- ---- 音の道具：左右の耳の波を、2 チャンネルのまま一時フォルダーの WAV に書いて鳴らす（Art.Sound の再生コマンドを使う）
master :: Double                              -- ★ 全体の音量（0.1 以下にしておく）
master = 0.07

sndCount :: IORef Int                         -- WAV は 16 個を順番に使いまわす（ファイルがふえつづけないように）
sndCount = unsafePerformIO (newIORef 0)
{-# NOINLINE sndCount #-}

wakeSound :: IO ()                            -- 音が入ったとき：無音を 1 つ鳴らして、一時フォルダーを用意する
wakeSound = unless isTestMode (playTone 22050 0 0.01 Sine)

playEars :: (U.Vector Double, U.Vector Double) -> Double -> Double -> IO ()      -- 左の波と右の波、標本化周波数、音量（自動テスト中は何もしない）
playEars (l, r) fs vol = unless isTestMode $ do
  k <- atomicModifyIORef' sndCount (\n -> ((n + 1) `mod` 16, n + 1))
  tmp <- fmap (fromMaybe "/tmp") (lookupEnv "TMPDIR")
  -- playTone は「波形_周波数_音量_長さ.wav」があればそれを鳴らすので、同じ名前で自分の波を置く。
  -- 22050 Hz の正弦波は 22050 Hz の標本化では無音なので、置けなかったときも変な音は出ない
  let vk = i2f k / 100
      q v = show (round (v * 100 :: Float) :: Int)
      path = tmp ++ "/haskell-art-sound/Sine_" ++ q 22050 ++ "_" ++ q vk ++ "_" ++ q 0.02 ++ ".wav"
      put n = do                              -- 一時フォルダーがまだないときは、少し待ってやりなおす
        e <- try (BL.writeFile path (BB.toLazyByteString (wavEars l r fs vol))) :: IO (Either SomeException ())
        case e of { Left _ | n > (0 :: Int) -> threadDelay 60000 >> put (n - 1); _ -> pure () }
  _ <- forkIO (put 5 >> playTone 22050 vk 0.02 Sine)
  pure ()

wavEars :: U.Vector Double -> U.Vector Double -> Double -> Double -> BB.Builder  -- 16 ビット・2 チャンネルの WAV（左右に同じ音量をかけるので、大きさの差は変わらない）
wavEars l r fs vol = mconcat
  [ BB.string7 "RIFF", w32 (36 + bytes), BB.string7 "WAVEfmt ", w32 16, BB.word16LE 1, BB.word16LE 2, w32 rate, w32 (rate * 4), BB.word16LE 4, BB.word16LE 16
  , BB.string7 "data", w32 bytes, U.foldr (\(a, b) z -> one a <> one b <> z) mempty (U.zip l r) ]
  where
    rate = floorI fs
    bytes = 4 * min (U.length l) (U.length r)
    w32 = BB.word32LE . fromIntegral
    one v = BB.int16LE (fromIntegral (jsRound (32000 * clampv (v * min 0.8 vol * min 0.1 master) (-0.1) 0.1)))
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
drawSelfTest env = say (selfTestLine selfTest) (envW env - 22) (envH env - 14) (if all snd selfTest then okc else badc) 14 R
