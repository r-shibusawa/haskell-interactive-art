-- ============================================
-- 13 だれが話した？ 🔊 ─ 目をとじていても、声のした方へ向ける。左右 2 つのマイクに届く時間は、ほんの少しちがう。そのずれを、2 つの波をずらして重ねて見つける（相互相関）。
-- ずれ τ 秒なら、向き = asin(音の速さ × τ ÷ マイクの間)。でも、前と後ろの同じ向きは区別できない。首を回して、もう 1 度聞けばわかる。
-- かべで返った音（響き）がまざると、まちがった山が高くなることがある。音の出だしだけを使うと、響きが届く前なので強い。音は全部合成で、本物のマイクは使わない。方向のある音を作る側の話は 115/12。
-- 人をクリックか 1〜5：話す人　← → 響きの強さ　↑↓ マイクの間　M 使う所（全体・出だし）　N もう 1 度　Q 音（ヘッドホンで）　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at, rose, arc, violet)
import qualified Art as A
import Art.Runtime (isTestMode)
import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (SomeException, try)
import Control.Monad (forM_, unless, when)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32, Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

fsHz, airS, wallS :: Double
fsHz = 48000                                  -- 1 秒の点の数
airS = 343                                    -- 音の速さ（m/秒）
wallS = 3.1                                   -- ★ 響くかべの場所（y = 3.1 m）

lenS, headS :: Int
lenS = 1500                                   -- 使う長さ（点。約 31 ミリ秒）
headS = 192                                   -- 出だしの長さ（4 ミリ秒）

type P2 = (Double, Double)

seats :: [P2]                                 -- ★ 5 人の場所（m。ロボットは原点、y が前）
seats = [(-2.1, 1.1), (-1.1, 2.1), (0.9, 2.2), (2.2, 0.8), (0.8, -1.5)]

seatOf :: Int -> P2
seatOf k = at' seats k (0, 1)

-- ---- 音を作る・ずれをさがす
mics :: P2 -> Double -> Double -> Double -> Rand (Sig, Sig)     -- 話す場所（m）、顔の向き（正面 0、右が正）、マイクの間、響き → 左右のマイクの波
mics (sx, sy) face gap echo = do
  z <- randnVec (lenS + 2600)
  nl <- randnVec lenS
  nr <- randnVec lenS
  let { base = U.postscanl' (\a v -> 0.35 * a + v) 0 z
      ; mic s = (s * gap * cos face / 2, negate s * gap * sin face / 2)
      ; far s = let (mx, my) = mic s in dist (sx - mx) (sy - my)
      ; t0 = min (far (-1)) (far 1)
      ; ear s noise = let { d1 = (far s - t0) / airS * fsHz + 40; (mx, my) = mic s; r = dist (sx - mx) (2 * wallS - sy - my); d2 = (r - t0) / airS * fsHz + 40; g = echo * min 1 (1.6 * far s / r + 0.2) }
                      in U.imap (\i n -> look' base (i2d i - d1) + g * look' base (i2d i - d2) + 0.08 * n) noise }
  pure (ear (-1) nl, ear 1 nr)
  where
    dist a b = sqrt (a * a + b * b)
    look' v u = let { q = floorI u; f = u - i2d q } in if q < 0 || q + 1 >= U.length v then 0 else U.unsafeIndex v q * (1 - f) + U.unsafeIndex v (q + 1) * f

match :: Sig -> Sig -> Int -> Int -> Int -> Sig       -- 相互相関：右の波を k 点おくらせて、左と重ねる（k > 0 = 右の耳に先に届いた）
match l r most from to = U.map (/ z) (U.generate (2 * most + 1) (\j -> let k = j - most in go k (min to (n + min 0 k)) (max from k) 0))
  where
    n = min (U.length l) (U.length r)
    go k i1 !i !s = if i >= i1 then s else go k i1 (i + 1) (s + U.unsafeIndex l i * U.unsafeIndex r (i - k)) :: Double
    part v = U.sum (U.map (\q -> q * q) (U.slice from (max 0 (min to n - from)) v))
    z = max 1e-12 (sqrt (part l * part r))

peak :: Sig -> Int -> Double                  -- いちばん高い山（となりの 2 点から、点のあいだも見当をつける）
peak c most = i2d (i - most) + d
  where
    i = if U.null c then 0 else U.maxIndex c
    d = case (c U.!? (i - 1), c U.!? i, c U.!? (i + 1)) of
      (Just a, Just b, Just e) | let q = a - 2 * b + e, q < 0 -> clampv (0.5 * (a - e) / q) (-0.5) 0.5
      _ -> 0

sideOf :: Double -> Double -> Double          -- ずれ（点）→ 向き（右が正、−90〜90 度）
sideOf lg gap = asin (clampv (airS * lg / fsHz / gap) (-1) 1)

data Ear = Ear { waveL, waveR, corr :: !Sig, most0 :: !Int, lag, side :: !Double }

listen :: P2 -> Double -> Double -> Double -> Bool -> Rand Ear
listen src face gap echo onset = do
  (l, r) <- mics src face gap echo
  let { most = ceiling (gap / airS * fsHz) + 2; c = match l r most 30 (if onset then 30 + headS else lenS); p = peak c most }
  pure (Ear l r c most p (sideOf p gap))

wrapA :: Double -> Double                     -- 角度を −180〜180 度に
wrapA a = a - 2 * pi * i2d (round (a / (2 * pi)) :: Int)

settle :: Double -> Double -> Double -> Double -> Double        -- 1 回めの向き first と、probe だけ首を回したあとの向き again から、前か後ろかを決める
settle face first probe again = wrapA (face + (if bad first <= bad (pi - first) then first else pi - first))
  where bad q = abs (asin (clampv (sin (q - probe)) (-1) 1) - again)

probeOf :: Double -> Double                   -- 回して聞く角度：まん中やまよこに近いときは、少し外す
probeOf f | abs f < 0.26 = 0.45
          | abs f > 1.2 = f * 0.6
          | otherwise = f

data World = World { echo0, gap0 :: !Double, onset0 :: !Bool, who, phase, beeps :: !Int, face0, aim, clock :: !Double, ear :: !Ear, first0, from0, probe0, err0 :: !Double, rec0 :: ![Double], rng :: !Rng, com :: !Com }
-- beeps：鳴らした回数。first0：1 回めの向き、from0：そのときの顔の向き、probe0：回した角度、err0：答えのずれ、rec0：最近の当たり

start13 :: World
start13 = call 0 (World 0.6 0.2 True 0 0 0 0 0 0 (Ear U.empty U.empty U.empty 1 0 0) 0 0 0 0 [] (rngOf 133) com0)

hearAt :: Double -> World -> (Ear, Rng)
hearAt face w = runRand (listen (seatOf (who w)) face (gap0 w) (echo0 w) (onset0 w)) (rng w)

call :: Int -> World -> World                 -- k 番の人が話す
call k w0 = w { clock = 0, phase = 0, aim = face0 w, ear = e, first0 = side e, from0 = face0 w, rng = g, beeps = beeps w + 1 }
  where { w = w0 { who = k }; (e, g) = hearAt (face0 w) w }

truth :: Int -> Double
truth k = let (x, y) = seatOf k in atan2 x y

voiceOf :: World -> (Sig, Sig)                -- 左右の耳に、時間と大きさを少し変えて鳴らす（声のかわりの合成音）
voiceOf w = (one False, one True)
  where
    a = wrapA (truth (who w) - face0 w)
    lg = sin a * gap0 w * fsHz / airS
    f0 = at' [150, 190, 220, 170, 130] (who w) 170
    one right = U.generate (jsRound (fsHz * 0.36)) (\i ->
      let { late = if right then max 0 (negate lg) else max 0 lg; t = (i2d i - late) / fsHz
          ; e = if t < 0 then 0 else min 1 (t / 0.02) * min 1 (max 0 (0.34 - t) / 0.08) }
      in 0.7 * 0.22 * (1 + (if right then 0.25 else -0.25) * sin a) * e * sum [ sin (2 * pi * f0 * h * t * (1 + 0.1 * t)) / h | h <- [1 .. 8] ])

main :: IO ()
main = runSketch (sketch "120-13 Who spoke?" start13)
  { skBack = col velvd
  , skStart = \_ -> printSelfTest selfTest >> pure start13
  , skStep = \_ dt w -> sounding w (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "sound-direction" env (scene env w) >> pure w
      k -> sounding w (maybe (onKey k w) (onClick env w) (clickOf env ev)) }

sounding :: World -> World -> IO World        -- 鳴らした回数がふえていたら、音を出す
sounding old w = do
  wakeSound (com old) (com w)
  when (cOn (com w) && beeps w /= beeps old) (playEars (voiceOf w) fsHz)
  pure w

step :: Double -> World -> World
step dt w0
  | phase w == 0 && clock w > 1.1 = w { phase = 1, aim = wrapA (face0 w + p), from0 = face0 w, probe0 = p }
  | phase w == 1 && clock w > 2.2 = let { (e, g) = hearAt (aim w) w; a = settle (from0 w) (first0 w) (probe0 w) (side e); !er = abs (wrapA (a - truth (who w))); !ok = if er < 0.2 then 1 else 0 }
                                     in w { phase = 2, ear = e, aim = a, err0 = er, rec0 = take 40 (ok : rec0 w), rng = g, beeps = beeps w + 1 }
  | phase w == 2 && clock w > 4.2 && cAuto (com w) = let (k, g) = runRand (rndInt 4) (rng w) in call ((who w + 1 + k) `mod` 5) w { rng = g }
  | otherwise = w
  where { w = w0 { clock = clock w0 + dt, face0 = wrapA (face0 w0 + wrapA (aim w0 - face0 w0) * (1 - exp (negate dt * 7))) }; p = probeOf (first0 w) }

onClick :: Env -> World -> (Float, Float) -> World
onClick env w0 (mx, my) = case [ i | (i, (px, py)) <- ixs (map (place (roomBox env)) seats), abs (mx - px) <= 36, abs (my - py) <= 36 ] of
  (i : _) -> call i w { com = (com w) { cAuto = False } }
  _ -> w
  where w = if cOn (com w0) then w0 else w0 { com = toggleSound (com w0) }

onKey :: Btn -> World -> World
onKey k w = case k of
  Ch 'q' -> let c = toggleSound (com w) in w { com = c, beeps = if cOn c then beeps w + 1 else beeps w }
  Ch 'a' -> w { com = (com w) { cAuto = not (cAuto (com w)) } }
  Ch 'r' -> start13 { com = (com w) { cAuto = True }, beeps = beeps w + 1 }
  Ch 'n' -> call (who w) m
  ArrR -> call (who w) z { echo0 = clampv (r1 (echo0 w + 0.1)) 0 1.4 }
  ArrL -> call (who w) z { echo0 = clampv (r1 (echo0 w - 0.1)) 0 1.4 }
  ArrU -> call (who w) z { gap0 = clampv (r2 (gap0 w + 0.05)) 0.05 0.4 }
  ArrD -> call (who w) z { gap0 = clampv (r2 (gap0 w - 0.05)) 0.05 0.4 }
  Ch 'm' -> call (who w) z { onset0 = not (onset0 w) }
  _ | digitOf k >= 1 && digitOf k <= 5 -> call (digitOf k - 1) m
    | otherwise -> w
  where { m = w { com = (com w) { cAuto = False } }; z = m { rec0 = [] } }

-- ---- 画面
roomBox :: Env -> Box
roomBox env = (30, 84, max 440 (envW env * 0.5), envH env - 124)

zoomOf :: Box -> Float                        -- 1 m の長さ（px）
zoomOf (_, _, w, h) = min ((w - 130) / 5.4) ((h - 90) / 5.8)

place :: Box -> P2 -> (Float, Float)          -- 部屋の場所（m）→ 画面
place b@(x, y, w, _) (px, py) = let k = zoomOf b in (x + w / 2 + d2f px * k, y + 60 + d2f (wallS - py) * k)

scene :: Env -> World -> Picture
scene env w = view env
  [ printBg env, hudTitle env "Who spoke?" "click a person or 1-5   LEFT RIGHT echo   UP DOWN microphone gap   M whole / first part   N once more   Q sound (headphones)   A auto   R restart   S save"
  , room b w, board (x + wd + 16, y, envW env - wd - 76, hh) w, soundBadge env (com w), autoBadge env (cAuto (com w)), drawSelfTest env ]
  where b@(x, y, wd, hh) = roomBox env

room :: Box -> World -> Picture
room b@(x, y, w, h) st = Pictures (
  [ theaterF x y w h 0.02, seg 200 6 kami (x + 56) wy (x + w - 56) wy, say "wall with echo" (x + w - 62) (wy + 22) kami 14 R ]
  -- 音の広がり（黄）と、かべで返った音（赤。かべの向こうの鏡の場所から広がって見える）
  ++ [ clipBox (x + 36) (wy + 3) (w - 72) (y + h - wy - 3) 0 (concat [ [ ring (210 * fade) spot (seatOf (who st)) r, ring (230 * d2f (echo0 st) * fade) (255, 170, 170) (fst (seatOf (who st)), 2 * wallS - snd (seatOf (who st))) r ]
       | i <- [0 .. 3 :: Int], let r = (d2f live * 330 - i2f i * 34) * k / 90, r > 4 ]) | live >= 0, live < 1.2 ]
  ++ (case phase st of
       0 | t > 0.6 -> [ray (face0 st + first0 st) 2.4 False, ray (face0 st + pi - first0 st) 2.4 True]
         | otherwise -> []
       1 -> [ray (from0 st + first0 st) 2.4 True, ray (from0 st + pi - first0 st) 2.4 True]
       _ -> [ray (aim st) 2.6 False])
  ++ concat [ [ if i == who st then ringAt 255 3 spot px py 74 else Blank, headTop px py 21 a a (at' [spot, rose, sora, (222, 186, 210), (214, 200, 150)] i spot), say (show (i + 1)) (px - 34) (py - 24) kami 15 C ]
            | (i, q) <- ixs seats, let { (px, py) = place b q; a = f2d (atan2 (oy - py) (ox - px)) } ]
  ++ [ headTop ox oy 32 (face0 st - pi / 2) (face0 st - pi / 2) mint ] ++ [ dotA 255 (if s < 0 then plum else mintd) (ox + s * gp * 1.3 * d2f (cos (face0 st))) (oy + s * gp * 1.3 * d2f (sin (face0 st))) 13 | s <- [-1, 1] ]
  ++ [ sayFit msg (x + w / 2) (y + h - 14) (if phase st == 2 && err0 st >= 0.2 then (255, 180, 180) else kami) 15 C (w - 90) ])
  where
    k = zoomOf b
    (ox, oy) = place b (0, 0)
    wy = snd (place b (0, wallS))
    t = clock st
    live = case phase st of { 0 -> t; 2 -> t - 2.2; _ -> -1 }
    fade = d2f (max 0 (1 - live / 1.2))
    ring a c p r = let (px, py) = place b p in ringAt a 3 c px py (2 * r)
    ray a len dash = let { ex = ox + len * k * d2f (sin a); ey = oy - len * k * d2f (cos a) } in if dash then dashSeg 255 2.5 mint ox oy ex ey else seg 255 2.5 mint ox oy ex ey
    gp = max 12 (d2f (gap0 st) * k / 2 + 14)
    deg n = fmtN (err0 st * 180 / pi) n ++ " degrees off)"
    msg = case phase st of
      0 -> "1st time: front or back? Not known yet (2 lines)"
      1 -> "turn the head and listen again"
      _ -> if err0 st < 0.2 then "this way! (" ++ deg 1 else "turned the wrong way (" ++ deg 0

board :: Box -> World -> Picture
board (x, y, w, h) st = Pictures (
  [ sheet x y w h "At the two microphones", wave (waveL e) (y + 40 + h1 * 0.27) plum "left", wave (waveR e) (y + 40 + h1 * 0.82) mintd "right"
  , sayFit ("uses: " ++ (if onset0 st then "first 4 ms (M: whole)" else "whole 31 ms (M: first part)")) (x + w - 14) (y + 25) spotd 14 R (w - 236)
  , plotAxes g "shift (samples, 1/48000 s each; right is +)" "overlap (cross-correlation)" [-2 * tk + (if 2 * tk > m then 1 else 0), -tk, 0, tk, 2 * tk - (if 2 * tk > m then 1 else 0)] [0, 0.5, 1]
  , drawCurve g mintd 3 [ (i2d i - m, v) | (i, v) <- ixs (U.toList (corr e)) ], dashSeg 255 2 spotd (gX g real) (gy g) (gX g real) (gy g + gh g), dotA 255 rose (gX g (lag e)) (gY g (U.foldl' max 0 (corr e))) 11, say "dashes: true shift" (gx g + gw g - 8) (gy g + 18) spotd 14 R
  , say ("shift " ++ fmtN (lag e) 1 ++ " samples = " ++ fmtN (lag e / fsHz * 1e6) 0 ++ " microseconds") xx y2 ink 15 L
  , sayFit ("direction = asin(343 x t / " ++ fmtN (gap0 st) 2 ++ ") = " ++ fmtN sd 0 ++ " deg   if behind: " ++ fmtN (if sd < 0 then -180 - sd else 180 - sd) 0 ++ " deg") xx (y2 + 25) mintd 14 L (w - 30)
  , sayFit ("echo " ++ fmtN (echo0 st) 1 ++ "   gap " ++ fmtN (gap0 st) 2 ++ " m   right in the last " ++ show (length (rec0 st)) ++ ": " ++ (if null (rec0 st) then "-" else pc (meanOf (rec0 st)))) xx (y2 + 50) ink 14 L (w - 30) ]
  ++ [ sayBox "The wider the gap, the larger the shift for the same direction, and the finer the angle. When a voice goes on, the echo overlaps it and the first part no longer helps." xx (y2 + 78) (w - 26) dimc | y + h - y2 > 110 ])
  where
    e = ear st
    xx = x + 16
    bw = w - 32
    h1 = h * 0.24
    n = 420 :: Int
    wave a yy c nm = Pictures [ if onset0 st then boxA 255 (255, 238, 200) (xx + bw * 30 / i2f n) (yy - h1 * 0.25) (bw * i2f headS / i2f n) (h1 * 0.5) else Blank
                              , clipBox xx (yy - h1 * 0.27) bw (h1 * 0.54) 0 [ lineP 1.3 c [ (xx + bw * i2f i / i2f n, yy - d2f v * h1 * 0.075) | (i, v) <- ixs (U.toList (U.take n a)) ] ], say nm (xx + 4) (yy - h1 * 0.16) c 14 L ]
    m = i2d (most0 e)
    tk = i2d (jsRound (m / 2))
    g = G (xx + 34) (y + h1 + 88) (bw - 40) (h * 0.27) (-m) m (-0.4) 1
    real = sin (wrapA (truth (who st) - (case phase st of { 2 -> from0 st + probe0 st; 1 -> from0 st; _ -> face0 st }))) * gap0 st * fsHz / airS
    y2 = gy g + gh g + 62
    sd = side e * 180 / pi

-- ---------- やってみよう ----------
-- 1. → で響きを 1.4 にして、M で「全体」（whole）と「出だし」（first part）をくらべよう。当たりは、どれだけちがう？
-- 2. ↓ でマイクの間を 0.05 m にすると、ずれは何点？　向きの細かさは？
-- 3. 5 番の人（後ろ）を呼ぶと、1 回めの線は、どことどこに出る？
-- 4. ★ seats で 2 人を同じ向きに並べると、区別できる？　何があれば区別できる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest = withSeed 51 (do
  sh <- mapM (\i -> do { base <- randnVec 900; let { d = -20 + floorI (i2d i * 3.7); l = U.slice 100 700 base; r = U.slice (100 + d) 700 base }; pure (abs (peak (match l r 28 30 600) 28 - i2d d) <= 0.5, abs (peak (match r l 28 30 600) 28 + i2d d) <= 0.5) }) [0 .. 11 :: Int]
  f <- lagOf (1.2, 1.6) 0.2
  b <- lagOf (1.2, -1.6) 0.2
  clean <- runs 0 False
  wet <- runs 1.3 False
  on <- runs 1.3 True
  wide <- lagOf (1.5, 1.5) 0.35
  thin <- lagOf (1.5, 1.5) 0.1
  pure
    [ ("相互相関の山 = 植えたずれ（±0.5 点、12 通り）", all fst sh)
    , ("左右を入れかえると、ずれの符号だけが変わる", all snd sh)
    , ("ずれ → 向きの式は、向き → ずれの式の逆（−80〜80 度）", and [ near (sideOf (0.2 * sin r * fsHz / airS) 0.2) r 1e-9 | r <- angles ])
    , ("前と後ろの同じ向きは、同じずれになる（区別できない）", and [ near (sin (pi - r)) (sin r) 1e-12 | r <- angles ] && abs (f - b) < 1)
    , ("首を回して聞き直すと、前か後ろかが必ず決まる（40 方向、ずれなし）", and [ abs (wrapA (settle 0.7 q0 p (asin (sin (q - p))) - 0.7 - q)) <= 1e-6 | i <- [0 .. 39 :: Int], let { q = wrapA (i2d i / 40 * 2 * pi + 0.01); q0 = asin (sin q); p = probeOf q0 } ])
    , ("響きがなければ、2.2 m の人の向きは 9 度より細かくわかる", clean == 0)
    , ("響きが強いと全体ではまちがえ、出だしだけなら、まちがいが減る", wet >= 4 && on < wet - 2)
    , ("マイクの間が広いほど、同じ向きのずれは大きい", abs wide > abs thin + 10) ])
  where
    angles = [ a * pi / 180 | a <- [-80, -72 .. 80] ]
    lagOf s gap = fmap lag (listen s 0 gap 0 True)
    runs :: Double -> Bool -> Rand Int
    runs echo on = fmap (length . filter (> 0.15)) (mapM (\i -> let a = -1.2 + i2d i * 2.4 / 23 in fmap (\e -> abs (side e - a)) (listen (2.2 * sin a, 2.2 * cos a) 0 0.2 echo on)) [0 .. 23 :: Int])

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（人形劇の舞台：ビロードの幕、あたたかいスポットライト、象牙色の紙、ミント）
type RGB = (Float, Float, Float)

velvd, velvl, kami, panelc, ink, dimc, linec, ivo, dimy, spot, spotd, mint, mintd, plum, rose, rosed, sora, okc, badc :: RGB
velvd = (38, 18, 42)                          -- 幕のかげ
velvl = (54, 26, 56)                          -- 幕のひだ
kami = (252, 246, 232)                        -- 象牙色の紙
panelc = (255, 252, 243)                      -- 白い札
ink = (50, 28, 54)                            -- 文字
dimc = (104, 82, 100)                         -- 小さい文字
linec = (224, 210, 196)
ivo = (246, 234, 212)                         -- 幕の上の文字
dimy = (214, 194, 208)                        -- 幕の上の小さい文字
spot = (246, 200, 108)                        -- スポットライト（人）
spotd = (146, 86, 6)
mint = (112, 200, 172)                        -- ミント（ロボット）
mintd = (14, 106, 84)
plum = (146, 76, 134)
rose = (214, 96, 100)
rosed = (170, 44, 56)
sora = (96, 134, 190)
okc = (150, 226, 196)
badc = (255, 140, 130)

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
panelBox x y w h = panelR 6 x y w h

panelR :: Float -> Float -> Float -> Float -> Float -> Picture
panelR r x y w h = Pictures [Color (col panelc) (Polygon ps), Color (col linec) (poly ps)]
  where ps = roundPts r x y w h

roundPts :: Float -> Float -> Float -> Float -> Float -> [(Float, Float)]
roundPts r0 x y w h = [ (cx + r * cos a, cy + r * sin a)
    | (cx, cy, q) <- [(x + w - r, y + h - r, 0), (x + r, y + h - r, 1), (x + r, y + r, 2), (x + w - r, y + r, 3)], k <- [0 .. m], let a = (q + i2f k / i2f m) * pi / 2 ]
  where { r = max 0 (min r0 (min w h / 2)); m = if r > 14 then 9 else 5 :: Int }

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

-- うしろの幕：たてのひだ
printBg :: Env -> Picture
printBg env = drapes 0 0 (envW env) (envH env) velvd velvl 46

-- 幕のひだ：こい色とうすい色を、なめらかにくり返す（高さ 2 の画像を、たてに引きのばす）
drapes :: Float -> Float -> Float -> Float -> RGB -> RGB -> Float -> Picture
drapes x y w h a b fold = Translate (x + w / 2) (y + h / 2) (Scale (w / i2f n) (h / 2) (keepPic (show ("drapes", w, a, fold)) (pixelImage n 2 1 (\i _ -> let (r, g, u) = shade (i2f i + 0.5) in (w8 r, w8 g, w8 u)))))
  where
    n = max 1 (ceiling w) :: Int
    folds = max 2 (jsRound (f2d (w / fold)))
    shade i = mixCol a b (0.5 + 0.5 * sin (f2d i / i2d n * i2d folds * 2 * pi + 0.6))

w8 :: Float -> Word8
w8 v = fromIntegral (max 0 (min 255 (round v :: Int)))

-- 時間のかかる絵を、名前をつけて取っておく（同じ大きさなら 1 回だけ作る。40 枚まで）
picBox :: IORef [(String, Picture)]
picBox = unsafePerformIO (newIORef [])
{-# NOINLINE picBox #-}

keepPic :: String -> Picture -> Picture
keepPic k p = unsafePerformIO (atomicModifyIORef' picBox (\m -> case lookup k m of { Just q -> (m, q); Nothing -> (take 40 ((k, p) : m), p) }))
{-# NOINLINE keepPic #-}

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ boxA 255 spot 0 16 8 30, roundA 255 spot 6 0 16 14 30, say t 30 40 ivo 21 L, sayFit s 30 65 dimy 14 L (envW env - 60) ]

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 206) (envH env - 14) (if on then spot else dimy) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> Picture     -- 1 枚の紙（最後は見出し）
sheet x y w h ttl = sheetW x y w h ttl (w - 28)

sheetW :: Float -> Float -> Float -> Float -> String -> Float -> Picture     -- 見出しの幅も決める
sheetW x y w h ttl tw = Pictures [ roundA 110 (20, 6, 24) 10 (x + 3) (y + 5) w h, roundA 255 kami 10 x y w h, if null ttl then Blank else sayFit ttl (x + 16) (y + 25) ink 15 L tw ]

type Box = (Float, Float, Float, Float)       -- 左・上・幅・高さ

inBox :: (Float, Float) -> Box -> Bool        -- 点が四角の中か
inBox (mx, my) (x, y, w, h) = mx >= x && my >= y && mx < x + w && my < y + h

mouseP :: Env -> (Float, Float)               -- いまのマウスの位置（p5.js の mouseX, mouseY）
mouseP env = mouseXY env (envMouse env)

motionOf, releaseOf :: Event -> Bool          -- マウスが動いた、左ボタンを離した
motionOf ev = case ev of { EventMotion _ -> True; _ -> False }
releaseOf ev = case ev of { EventKey (MouseButton LeftButton) Up _ _ -> True; _ -> False }

legend :: Float -> Float -> [(RGB, String)] -> Picture     -- 線の色と名前
legend x y its = Pictures [ Pictures [seg 255 3 c x yy (x + 18) yy, say s (x + 26) (yy + 5) ink 14 L] | (i, (c, s)) <- ixs its, let yy = y + 20 * i2f i ]

pc :: Double -> String                        -- 割合をパーセントで（四捨五入）
pc v = show (jsRound (100 * v)) ++ " %"

pct :: Double -> String                       -- パーセントの数だけ
pct v = show (jsRound (100 * v))

rowKV :: Float -> Float -> Float -> String -> String -> RGB -> Picture      -- 左に名前、右に値（左はし、右はし、文字の線）
rowKV x r y nm v c = Pictures [ sayFit nm x y dimc 14 L (r - x - textW v 15 - 10), say v r y c 15 R ]

triA :: Float -> RGB -> Float -> Float -> Float -> Float -> Float -> Float -> Picture   -- 三角
triA a c x1 y1 x2 y2 x3 y3 = Color (colA a c) (Polygon [(x1, y1), (x2, y2), (x3, y3)])

turnOf :: Double -> Double -> Double -> Maybe Int   -- 自動デモの番：per 秒ごとの切りかわりを、いまの dt 秒でまたいだら、次の番号
turnOf per clock dt = let r = floorI ((clock + dt) / per) in if r /= floorI (clock / per) then Just r else Nothing

r1, r2 :: Double -> Double                    -- 小数 1 桁、2 桁に丸める
r1 v = i2d (jsRound (v * 10)) / 10
r2 v = i2d (jsRound (v * 100)) / 100

sgn :: Double -> Int -> String                -- ＋の符号つきの数
sgn v d = (if v >= 0 then "+" else "") ++ fmtN v d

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
-- ---- 小さな舞台：うしろの壁、木の床、両わきの幕、上のかざり幕。floorAt = 床の線の高さ（0〜1、ふつうは 0.74）
theater :: Float -> Float -> Float -> Float -> Picture
theater x y w h = theaterF x y w h 0.74

theaterF :: Float -> Float -> Float -> Float -> Float -> Picture
theaterF x y w h floorAt = Translate x y (keepPic (show ("theater", w, h, floorAt)) (Pictures (
  [ wall 0 f, wall f h ]
  ++ [ seg 90 1.5 (80, 40, 40) (w / 2 + i * w / 22 + i * w / 22 * a) (f + (h - f) * a) (w / 2 + i * w / 22 + i * w / 22 * b) (f + (h - f) * b)
     | k <- [-14 .. 14 :: Int], let i = i2f k, let b = if abs i * w / 11 > w / 2 then min 1 (11 / abs i - 1) else 1, let a = 0, b > 0 ]
  ++ [ drapes 0 0 cw h (96, 30, 62) (154, 58, 92) 18, drapes (w - cw) 0 cw h (96, 30, 62) (154, 58, 92) 18 ]
  ++ [ corner cx cy sx sy | (cx, cy, sx, sy) <- [(0, h, 1, -1), (w, h, -1, -1)] ]
  ++ concat [ [ Color (col (if odd i then (150, 54, 88) else (132, 44, 78))) (Polygon (scallop i 0)), lineP 2 (236, 190, 104) (scallop i 1) ] | i <- [0 .. n - 1] ])))
  where
    f = h * floorAt
    cw = min 46 (w * 0.07)
    n = max 1 (jsRound (f2d (w / 74)))
    d = w / i2f n
    scallop i t = [ (i2f i * d + d * u, t + 2 * u * (1 - u) * (44 - t)) | k <- [0 .. 12 :: Int], let u = i2f k / 12 ]
    corner cx cy sx sy = fanA 255 (46, 22, 49) (cx, cy) [ (cx + sx * 12 * (1 - cos a), cy + sy * 12 * (1 - sin a)) | k <- [0 .. 5 :: Int], let a = i2f k * pi / 10 ]
    -- 壁と床の色（まん中が明るい）を、点の画像にする
    wall t b = if b - t < 1 then Blank else Translate (w / 2) ((t + b) / 2) (Scale (w / i2f nx) (negate (b - t) / i2f ny) (pixelImage nx ny 1 (\i j -> let (r, g, u) = tone (t > 0 || f < 1) t (w * (i2f i + 0.5) / i2f nx) (t + (b - t) * (i2f j + 0.5) / i2f ny) in (w8 r, w8 g, w8 u))))
      where { k = max 2 (sqrt (w * (b - t) / 40000)); nx = max 1 (ceiling (w / k)); ny = max 1 (ceiling ((b - t) / k)) }
    tone _ t px py =
      let base = if t >= f then mixCol (138, 92, 70) (182, 128, 90) (f2d ((py - f) / (h - f))) else mixCol (142, 92, 132) (76, 40, 78) (f2d ((dist (w / 2) (h / 2) - 20) / (w * 0.62 - 20)))
          dist cx cy = sqrt ((px - cx) * (px - cx) + (py - cy) * (py - cy))
          g = 1 - clampv (f2d ((dist (w / 2) (f + (h - f) / 2) - 10) / (w * 0.42 - 10))) 0 1
      in mixCol base (255, 220, 150) (0.38 * g)
headTop :: Float -> Float -> Float -> Double -> Double -> RGB -> Picture   -- 上から見た頭：鼻の向き = 首、黒目の向き = 目（角度は画面の向き）
headTop x y r headA eyeA c = Translate x y (Pictures (
  [ ell 60 (30, 10, 30) 2 4 (r * 3.1) (r * 2.2)
  , turnAt 0 0 headA [ roundA 255 (mixCol c ink 0.35) (r * 0.6) (-r * 0.75) (-r * 1.5) (r * 1.2) (r * 3), ell 255 c 0 0 (r * 2) (r * 2), triA 255 c (r * 0.88) (-r * 0.28) (r * 0.88) (r * 0.28) (r * 1.32) 0 ] ]
  ++ concat [ [ell 255 (255, 255, 255) ex ey (r * 0.62) (r * 0.62), ell 255 ink (ex + r * 0.15 * d2f (cos eyeA)) (ey + r * 0.15 * d2f (sin eyeA)) (r * 0.32) (r * 0.32)]
            | k <- [-1, 1], let { ca = d2f (cos headA); sa = d2f (sin headA); ex = r * 0.62 * ca - k * r * 0.45 * sa; ey = r * 0.62 * sa + k * r * 0.45 * ca } ]))
-- ---- 音の道具：波を計算して、一時フォルダーの WAV に書いてから鳴らす（Art.Sound の再生コマンドを使う）。全体の音量は小さめ
data Com = Com { cAuto, cOn :: !Bool }        -- 自動デモ中か、音が入っているか

com0 :: Com
com0 = Com True False

toggleSound :: Com -> Com
toggleSound c = c { cOn = not (cOn c) }

soundBadge :: Env -> Com -> Picture
soundBadge env c = say (if cOn c then "Sound: on (Q: off)" else "Sound: off (click or Q: on; start with a low volume)") 30 (envH env - 14) (if cOn c then okc else dimy) 14 L

master :: Double                              -- ★ 全体の音量（0.12 より大きくしても 0.12 で止まる）
master = 0.09

-- 高さの列（Hz）を sec 秒で鳴らす：（列、秒、音量、波形）
data Tune = Tune [Double] Double Double Wave

contour :: Tune -> U.Vector Double            -- 22050 Hz の波。高さは直線でつなぎ、はじめと終わりはなめらかに
contour (Tune hz sec0 vol0 kind) = U.fromList (go 0 0)
  where
    sec = max 0.08 sec0
    vol = min 0.8 vol0
    n = floorI (22050 * sec)
    fs = U.fromList [ clampv f 80 2000 | f <- hz ]
    m = U.length fs
    pitch t = let { q = t / sec * i2d (max 1 (m - 1)); k = min (m - 1) (floorI q); a = fs U.! k; b = fs U.! min (m - 1) (k + 1) } in a + (b - a) * clampv (q - i2d k) 0 1
    env t | t < atk = vol * t / atk
          | t > sec * 0.7 = vol * (sec - t) / (sec * 0.3)
          | otherwise = vol
    atk = min 0.03 (sec / 3)
    osc p = case kind of { Sine -> sin (2 * pi * p); Triangle -> if p < 0.25 then 4 * p else if p < 0.75 then 2 - 4 * p else 4 * p - 4; Square -> if p < 0.5 then 1 else -1; Sawtooth -> 2 * p - 1 }
    go :: Int -> Double -> [Double]
    go i !p | i >= n || m == 0 = []
            | otherwise = let { t = i2d i / 22050; p' = p + pitch t / 22050 } in env t * osc p : go (i + 1) (p' - i2d (floorI p'))

sndCount :: IORef Int                         -- WAV は 48 個を順番に使いまわす（ファイルがふえつづけないように）
sndCount = unsafePerformIO (newIORef 0)
{-# NOINLINE sndCount #-}

wakeSound :: Com -> Com -> IO ()              -- 音が入ったとき：無音を 1 つ鳴らして、一時フォルダーを用意する
wakeSound a b = when (cOn b && not (cOn a)) (playTone 22050 0 0.01 Sine)

playTunes :: Com -> [Tune] -> IO ()           -- 音が入っているときだけ鳴らす（自動テスト中は何もしない）
playTunes c ts = when (cOn c) (forM_ ts (\t -> let v = contour t in playEars (v, v) 22050))

playEars :: (U.Vector Double, U.Vector Double) -> Double -> IO ()         -- 左の波と右の波、標本化周波数
playEars (l, r) fs = unless isTestMode $ do
  k <- atomicModifyIORef' sndCount (\n -> ((n + 1) `mod` 48, n + 1))
  tmp <- fmap (fromMaybe "/tmp") (lookupEnv "TMPDIR")
  -- playTone は「波形_周波数_音量_長さ.wav」があればそれを鳴らすので、同じ名前で自分の波を置く。
  -- 22050 Hz の正弦波は 22050 Hz の標本化では無音なので、置けなかったときも変な音は出ない
  let vk = i2f k / 100
      q v = show (round (v * 100 :: Float) :: Int)
      path = tmp ++ "/haskell-art-sound/Sine_" ++ q 22050 ++ "_" ++ q vk ++ "_" ++ q 0.02 ++ ".wav"
      put n = do                              -- 一時フォルダーがまだないときは、少し待ってやりなおす
        e <- try (BL.writeFile path (BB.toLazyByteString (wavEars l r fs))) :: IO (Either SomeException ())
        case e of { Left _ | n > (0 :: Int) -> threadDelay 60000 >> put (n - 1); _ -> pure () }
  _ <- forkIO (put 5 >> playTone 22050 vk 0.02 Sine)
  pure ()

wavEars :: U.Vector Double -> U.Vector Double -> Double -> BB.Builder     -- 16 ビット・2 チャンネルの WAV
wavEars l r fs = mconcat
  [ BB.string7 "RIFF", w32 (36 + bytes), BB.string7 "WAVEfmt ", w32 16, BB.word16LE 1, BB.word16LE 2, w32 rate, w32 (rate * 4), BB.word16LE 4, BB.word16LE 16
  , BB.string7 "data", w32 bytes, U.foldr (\(a, b) z -> one a <> one b <> z) mempty (U.zip l r) ]
  where
    rate = floorI fs
    bytes = 4 * min (U.length l) (U.length r)
    w32 = BB.word32LE . fromIntegral
    one v = BB.int16LE (fromIntegral (jsRound (32000 * clampv (v * min 0.12 master) (-0.12) 0.12)))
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
