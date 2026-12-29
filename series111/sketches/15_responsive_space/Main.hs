-- ============================================
-- 15 気配に応える部屋 📷 ─ 「動きの量」という 1 つの数だけに、光・風・葉が、ゆっくり応える縁側。感性情報工学のブロックのまとめ。
-- 動きの量 = 32 × 24 マスにあらくした明るさの、前のコマとの差の平均。顔も、気持ちも、だれなのかも、調べない。映像は保存も送信もしない。
-- ゆっくり応える = 1 次の遅れ：y ← y + (1 − e^(−Δt/τ))·(動きの量 − y)。急に動いても、τ 秒かけて変わる（コマの速さによらない）。
-- はじめは合成の人影の動き。C を押したときだけカメラを使う（ffmpeg が必要）。使えないときは、合成の動きのまま。
-- C カメラ　↑↓ 応える速さ τ　← → 応える強さ　N 別の人影　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Data.Bits (shiftR, xor, (.&.), (.|.))
import qualified Data.ByteString as B
import Data.List (foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

gridW, gridH, camPxW, camPxH :: Int           -- マスの数と、受け取るカメラの画素の数
gridW = 32
gridH = 24
camPxW = 160
camPxH = 120

stepS, soft0 :: Double
stepS = 1 / 15                                -- 差をとる間隔 [秒]
soft0 = 0.03                                  -- ★ これより小さい差は、カメラのざらつきとみなして 0 にする

blocks :: [String]
blocks = ["measure", "read out", "see", "hear", "touch, words", "emotion", "make", "interact"]

walkX, walkBob, walkWave :: Double -> Int -> Double   -- 合成の人影の動き：来て、帰って、しばらくだれもいない（横の位置、上下のゆれ、手をふる強さ）
walkX t seed = -0.2 + p
  where { u = walkU t seed; p = if u < 0.62 then smooth01 (clampv (u / 0.31) 0 1) - smooth01 (clampv ((u - 0.31) / 0.31) 0 1) else 0 }
walkBob t seed = if walkU t seed < 0.62 then 0.03 * sin (t * 7) else 0
walkWave t seed = if walkU t seed < 0.62 then max 0 (sin (t * 0.9 + i2d seed)) else 0

walkU :: Double -> Int -> Double
walkU t seed = fmod (t / 11 + i2d (seed - 1) * 0.37) 1

shade :: Double -> Int -> Sig                 -- 合成の人影を 32 × 24 の明るさにする（まるい頭と体と手だけ。顔はない）
shade t seed = U.generate (gridW * gridH) (\i ->
  let (y, x) = i `divMod` gridW
      u = (i2d x + 0.5) / i2d gridW
      v = (i2d y + 0.5) / i2d gridH
      hd = hyp (u - wx) ((v - 0.3 - bob) * 0.8) - 0.085
      bd = hyp ((u - wx) * 0.75) ((v - 0.82 - bob) * 0.45) - 0.12
      ar = hyp (u - wx - 0.17) ((v - ay) * 0.8) - 0.045
  in 0.78 - 0.55 * max (soft hd) (max (soft bd) (soft ar)))
  where
    wx = walkX t seed
    bob = walkBob t seed
    ay = 0.52 - 0.25 * walkWave t seed * abs (sin (t * 5))
    soft d = clampv (0.5 - d * 14) 0 1
    hyp a b = sqrt (a * a + b * b)

motion :: Sig -> Sig -> Double                -- 動きの量（0〜1）
motion a b = if U.null a || U.null b then 0 else clampv (U.sum (U.zipWith (\p q -> max 0 (abs (p - q) - soft0)) a b) / i2d (U.length a) * 48) 0 1

ease1 :: Double -> Double -> Double -> Double -> Double
ease1 y to dt tauS = y + (1 - exp (-dt / tauS)) * (to - y)

camGrid :: B.ByteString -> Maybe Sig          -- カメラの色 → 32 × 24 の明るさ（0〜1）。1 マスを 4 点の平均で
camGrid f
  | B.length f < 3 * camPxW * camPxH = Nothing
  | otherwise = Just (U.generate (gridW * gridH) (\i -> let (y, x) = i `divMod` gridW in
      sumOf [ i2d (fromIntegral (B.index f (3 * (spot y (q `div` 2) camPxH gridH * camPxW + spot x (q `mod` 2) camPxW gridW) + j))) | q <- [0 .. 3 :: Int], j <- [0, 1, 2] ] / 3060))
  where spot a h n m = min (n - 1) (floorI ((i2d a + 0.25 + 0.5 * i2d h) * i2d n / i2d m))

data Leaf = Leaf { lX, lY, lVx, lVy, lA, lS, lC :: !Double, lDown :: !Bool }

leaves0 :: ([Leaf], Rng)                      -- 46 まいの葉
leaves0 = runRand (replicateR 46 (do { x <- rnd; y <- rnd; a <- rnd; s <- rnd; c <- rnd; d <- rnd; pure (Leaf x y 0 0 (a * 6.28) (0.7 + 0.7 * s) c (d < 0.7)) })) (rngOf 1515)

data World = World
  { tauS, amp, tm, acc, clock, sway, raw, resp :: !Double, seed, ticks :: !Int, old :: !Sig, grid :: Picture     -- tauS：応える速さ τ [秒]、amp：応える強さ、resp：部屋の応え y、old：前のコマの明るさ、grid：その絵
  , hist :: ![(Double, Double, Double)], leaves :: ![Leaf], rng :: !Rng
  , cam :: !(Maybe Camera), camOn', live, auto :: !Bool }                    -- カメラ（はじめて C を押したときに開く）、使うか、映像が来ているか

start15 :: World
start15 = World 1.5 1 0 0 0 0 0 0 1 0 U.empty Blank [] (fst leaves0) (snd leaves0) Nothing False False True

main :: IO ()
main = runSketch (sketch "111-15 A room that answers to presence" start15)
  { skBack = col yuka
  , skStart = \_ -> printSelfTest selfTest >> pure start15
  , skStep = \_ dt w -> step (frameDt dt) w
  , skDraw = scene
  , skEvent = onEvent }

step :: Double -> World -> IO World
step dt w0
  | acc w1 < stepS = pure (flow dt w1)
  | otherwise = do
      g <- case cam w1 of
        Just c | camOn' w1 -> camLive c >>= \ok -> if ok then camGrid <$> cameraFrame c else pure Nothing
        _ -> pure Nothing
      let isLive = maybe False (const True) g
          new = fromMaybe (shade (tm w1) (seed w1)) g
          prev = if isLive /= live w1 then U.empty else old w1
          pic = pixelImage gridW gridH 1 (\x y -> px8 (mixCol aiiro (250, 244, 226) (new U.! (y * gridW + x))))
      pure (flow dt w1 { acc = min (acc w1 - stepS) stepS, live = isLive, raw = if U.null prev then raw w1 else motion prev new, old = new, grid = pic })
  where
    c1 = if auto w0 then clock w0 + dt else clock w0
    w1 = w0 { tm = tm w0 + dt, acc = acc w0 + dt, clock = c1, tauS = if auto w0 then at' [1.5, 4, 0.3] (floorI (c1 / 22) `mod` 3) 1.5 else tauS w0 }
    px8 (a, b, c) = (w8 a, w8 b, w8 c)
    w8 v = fromIntegral (jsRound (clampv (f2d v) 0 255))

flow :: Double -> World -> World              -- 部屋の応えと、葉の動き
flow dt w = w { resp = y, sway = sw, ticks = ticks w + 1, hist = h, leaves = ls, rng = g }
  where
    y = ease1 (resp w) (clampv (raw w * amp w) 0 1) dt (tauS w)
    sw = sway w + dt * (0.5 + 2.2 * y)
    h = (if ticks w `mod` 4 == 0 then ((tm w, raw w, y) :) else id) (takeWhile (\(t, _, _) -> tm w - t <= 14) (hist w))
    (ls, g) = runRand (mapM one (leaves w)) (rng w)
    one l
      | lDown l = if y > 0.35 then rnd >>= \u -> if u < 0.5 * dt * y then fmap (\v -> l { lDown = False, lVy = -0.12 - 0.12 * v, lY = 0.93 }) rnd else pure l else pure l
      | otherwise =
          let wind = 0.02 + 0.3 * y * (0.6 + 0.4 * sin (sw * 1.3 + lY l * 5))
              vx = lVx l + dt * 2.2 * (wind - lVx l)
              vy = lVy l + dt * 1.6 * (0.07 - 0.12 * y * sin (sw * 2 + lS l * 9) - lVy l)
              m = l { lVx = vx, lVy = vy, lX = lX l + dt * vx, lY = lY l + dt * vy, lA = lA l + dt * (1 + 5 * y) * (lC l - 0.5) * 4 }
          in fmap land (if lX m > 1.05 then fmap (\u -> m { lX = -0.05, lY = 0.1 + 0.6 * u }) rnd else pure m)
    land l = let q = if lY l > 0.93 then l { lY = 0.93, lDown = True } else l in if lY q < 0.03 then q { lVy = 0.05 } else q

onEvent :: Env -> Event -> World -> IO World
onEvent env ev w = case keyOf ev of
  Ch 's' -> saveSvg "responsive_space" env (scene env w) >> pure w
  Ch 'c' | camOn' w -> pure w { camOn' = False, live = False, old = U.empty }
         | otherwise -> do
             c <- maybe (startCamera camPxW camPxH) pure (cam w)
             pure w { cam = Just c, camOn' = True, old = U.empty }
  Ch 'a' -> pure w { auto = not (auto w) }
  Ch 'r' -> pure start15 { cam = cam w }
  Ch 'n' -> pure m { seed = seed w + 1, old = U.empty }
  ArrU -> pure m { tauS = max 0.1 (rd 100 (tauS w / 1.4)) }
  ArrD -> pure m { tauS = min 12 (rd 100 (tauS w * 1.4)) }
  ArrL -> pure m { amp = max 0 (rd 10 (amp w - 0.2)) }
  ArrR -> pure m { amp = min 3 (rd 10 (amp w + 0.2)) }
  _ -> pure w
  where { m = w { auto = False }; rd k v = i2d (jsRound (v * k)) / k }

scene :: Env -> World -> Picture
scene env w = view env (
  room env w
  ++ [ boxA 120 (28, 34, 58) 0 0 ww 78, say "A room that answers to presence" 30 36 (255, 248, 230) 23 L
     , sayFit ("C camera " ++ (if camOn' w then "on (press: off)" else "off") ++ "   UP DOWN speed of the answer (tau)   LEFT RIGHT strength   N another figure   A auto   R restart   S save") 30 62 (236, 226, 206) 14 L (ww - 60)
  -- ---- 左下：使っている数だけを、かくさず見せる
     , roundA 232 panelc 14 px py pw ph ]
  ++ [ Translate (px + 14 + 46) (py + 30 + 34.5) (Scale (92 / i2f gridW) (-69 / i2f gridH) (grid w)) | not (U.null (old w)) ]
  ++ [ sayFit (if live w then "camera brightness (32 x 24)" else "synthetic figure (32 x 24)") (px + 14) (py + 21) ink 14 L (pw - 28)
     , sayFit "used: amount of motion" (px + 118) (py + 48) ink 14 L (pw - 130), sayFit "not used: face, feeling, name" (px + 118) (py + 70) dimc 14 L (pw - 130), sayFit "nothing is saved or sent" (px + 118) (py + 92) dimc 14 L (pw - 130)
     , roundA 255 (255, 252, 244) 6 (gx g) (gy g) (gw g) (gh g), lineP 1.5 kigi [ (gX g t, gY g v) | (t, v, _) <- hist w ], lineP 3 kaki [ (gX g t, gY g v) | (t, _, v) <- hist w ]
     , say "motion" (px + 14) (py + 194) (mixCol kigi ink 0.25) 14 L, sayFit ("answer (tau " ++ fmtN (tauS w) 1 ++ " s, strength " ++ fmtN (amp w) 1 ++ ")") (px + 74) (py + 194) kaki 14 L (pw - 88)
     , sayFit (if camOn' w && not (live w) then "waiting for the camera (needs ffmpeg)" else if resp w > 0.3 then "wind and light answer to someone" else "a quiet veranda") (px + 14) (py + 218) ink 14 L (pw - 28) ]
  -- ---- 下：ブロックの 8 つ
  ++ [ Pictures [roundA (if on then 240 else 205) (if on then kaki else panelc) 13 (30 + i2f i * bw + 3) by (bw - 6) 26, sayFit (show (104 + i) ++ " " ++ s) (30 + i2f i * bw + bw / 2) (by + 18) (if on then (255, 250, 236) else ink) 14 C (bw - 16)] | (i, s) <- ixs blocks, let on = i == 7 ]
  ++ [ roundA 215 panelc 8 (ww - 460) (hh - 28) 434 22, autoBadge env (auto w), drawSelfTest env ])
  where
    (ww, hh) = (envW env, envH env)
    (px, pw, ph) = (30, min 330 (ww * 0.28), 232)
    py = hh - ph - 72
    g = G (px + 14) (py + 116) (pw - 28) 58 (tm w - 14) (tm w) 0 1
    bw = (ww - 60) / 8
    by = hh - 58

room :: Env -> World -> [Picture]             -- 縁側・庭の木・光（応え l で明るく、風が強く）
room env w =
  [ gradBox 0 0 ww fl (k (120, 138, 160) (250, 214, 160)) (k (206, 196, 178) (255, 238, 200)), softDot (ww * 0.7) (hh * 0.26) (hh * (0.3 + 0.35 * d2f l)) (255, 232, 170) (0.35 + 0.5 * l) ]
  ++ [ under c fl [ (ww * u, hh * (0.42 + q * 0.1 - 0.05 * sin (u * (4 + 3 * q) + q * 2.1) - 0.02 * sin (u * 15 + q))) | i <- [0 .. 50 :: Int], let u = i2f i / 50 ]
     | (q, c) <- [(0, k (112, 134, 146) (164, 186, 160)), (1, k (92, 116, 108) (136, 164, 108)), (2, k (70, 96, 78) (104, 134, 72))] ]
  ++ limb (ww * 0.73) (fl + 4) 0.03 (hh * 0.165) (hh * 0.034) 0
  ++ [ gradBox 0 fl ww (hh - fl) (k (134, 108, 84) (226, 184, 124)) (k (98, 78, 66) (186, 138, 86)) ]
  ++ [ seg 150 1.5 (k (88, 70, 60) (160, 118, 74)) 0 q ww q | i <- [1 .. 5], let q = fl + (hh - fl) * i * i / 36 ]
  ++ [ polyA (255 * d2f (0.08 + 0.32 * l)) (255, 240, 196) [(ww * 0.42, fl), (ww * 0.98, fl), (ww * 0.72, hh), (ww * 0.02, hh)]
     , boxA 255 post (ww * 0.385) 0 18 (fl + 10), boxA 255 post (ww * 0.965) 0 18 (fl + 10), boxA 255 (k (92, 74, 64) (150, 110, 74)) 0 78 ww 16
     , seg 255 1.5 ink lx 94 ex (ly - 28), softDot ex ly (60 + 130 * d2f l) (255, 204, 120) (0.25 + 0.6 * l), ell 255 (mixCol (214, 196, 160) (255, 226, 150) l) ex ly 62 70 ]
  ++ [ ellL 90 1 kaki ex ly 62 (70 * i / 4) | i <- [1, 2, 3] ]
  ++ [ critter (ww * 0.58) (hh * 0.9) (hh * 0.17) (k (170, 146, 126) (236, 190, 140)) calm { look = (if live w then 0 else clampv ((walkX (tm w) (seed w) - 0.4) * 1.5) (-1) 1, -0.2), blink = if fmod (tm w) 4 < 0.12 then 1 else 0 } ]
  ++ [ turnAt (d2f (lX q) * ww) (94 + d2f (lY q) * (hh * 0.93 - 94)) (lA q) [ell 235 (mixCol (214, 102, 46) (230, 176, 74) (lC q)) 0 0 (21 * s) (11 * s), seg 160 1 (150, 70, 40) (-9 * s) 0 (11 * s) 0] | q <- leaves w, let s = d2f (lS q) ]
  where
    (ww, hh) = (envW env, envH env)
    l = resp w
    fl = hh * 0.74
    k a b = mixCol a b (0.25 + 0.75 * l)
    post = k (84, 66, 58) (140, 100, 68)
    lx = ww * 0.47
    ly = 94 + hh * 0.17
    a0 = d2f (0.02 * sin (sway w) + 0.1 * l * sin (sway w * 1.9))
    ex = lx + (ly - 94) * sin a0
    limb :: Float -> Float -> Double -> Float -> Float -> Int -> [Picture]        -- 枝分かれする木
    limb x y a len wd d =
      let s = a + (0.012 + 0.05 * l) * i2d d * sin (sway w * 1.4 + i2d d * 0.8 + f2d x * 0.004)
          (x2, y2) = (x + len * d2f (sin s), y - len * d2f (cos s))
          t = f2d ((sin (x2 * 0.13 + i2f d) + 1) / 2)
          leafC = mixCol (k (150, 98, 62) (226, 116, 52)) (k (146, 132, 66) (238, 184, 80)) t
      in (if d < 4 then capSeg else seg) 255 wd (k (70, 58, 62) (120, 84, 58)) x y x2 y2
         : (if d < 6 then limb x2 y2 (s - 0.42) (len * 0.75) (wd * 0.66) (d + 1) ++ limb x2 y2 (s + 0.36) (len * 0.79) (wd * 0.66) (d + 1) else [])
         ++ (if d >= 5 then [ell 215 leafC x2 y2 (hh * 0.036) (hh * 0.024), ell 215 leafC (x2 + 7) (y2 - 7) (hh * 0.026) (hh * 0.02)] else [])

-- ---------- やってみよう ----------
-- 1. τ を 0.1 秒と 10 秒にして、部屋の感じをくらべよう。すばやい応えと、ゆっくりした応え、どちらが「生きている」？
-- 2. カメラで試すなら、まわりの人にひとこと言ってから。手を 1 回ふると、部屋は何秒かけて静まる？
-- 3. ★ 応えを逆にして、動かないほど明るくなる部屋にしてみよう。どんな場所に合う？
-- 4. この部屋に「笑っていたら明るく」を足さないのは、なぜだろう。だれの心地よさか、同意はあるか、だましていないか

-- ---- 自己テスト（合成の動きだけを使う）
selfTest :: [(String, Bool)]
selfTest =
  [ ("急に動きだすと、部屋の応えは τ 秒で 63 % になる（τ = 0.3・1.5・4）", and [ near (maybe 99 fst (listToMaybe (dropWhile ((< 1 - exp (-1)) . snd) (run k (1 / 60) (const 1) 30)))) k 0.02 | k <- [0.3, 1.5, 4] ])
  , ("少しずつ増える動きには、ちょうど τ 秒遅れてついていく", and [ near (t - v * 100) k 0.01 | k <- [0.3, 1.5], let (t, v) = end (run k (1 / 120) (/ 100) 20) ])
  , ("コマの速さが 60 でも 20 でも、3 秒後の応えは同じ", near (snd (end a)) (snd (end b)) 1e-9 && length a > 2 * length b)
  , ("同じ画像なら動きの量は 0。人影が動くと 0 より大きく、いつも 0〜1", motion still still == 0 && maxOf m > 0.3 && all (\v -> v >= 0 && v <= 1) m)
  , ("だれもいない時間は、動きの量が 0", length m > 160 && all (== 0) (take (floorI (0.97 * 11 / stepS) - quiet) (drop quiet m)))
  , ("カメラのざらつきほどの小さな差は、数えない", motion (shade 2 1) (U.imap (\i v -> v + (if odd i then 0.01 else -0.01)) (shade 2 1)) == 0)
  , ("合成の動きは、いつも同じ（ちがう種ならちがう）", shade 3.3 1 == shade 3.3 1 && U.any (> 0.1) (U.zipWith (\p q -> abs (p - q)) (shade 3.3 1) (shade 3.3 2))) ]
  where
    run k dt f len = go (0 :: Int) 0
      where go i y | i2d i * dt >= len = []
                   | otherwise = let v = ease1 y (f ((i2d i + 0.5) * dt)) dt k in (i2d (i + 1) * dt, v) : go (i + 1) v
    end = foldl' (\_ v -> v) (99, 99)
    a = run 1.5 (1 / 60) (const 1) 3
    b = run 1.5 (1 / 20) (const 1) 3
    still = shade 8 1
    m = [ motion (shade (i2d i * stepS) 1) (shade (i2d (i + 1) * stepS) 1) | i <- [0 .. 164 :: Int] ]
    quiet = ceiling (0.64 * 11 / stepS)

-- ==================================================
-- ここから下は「心地よさの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（縁側の午後：日に焼けた木、畳のみどり、藍の日かげ、柿の実）
type RGB = (Float, Float, Float)

yuka, ink, tatami, kigi, aiiro, kaki, kuwa, okc, badc, dimc, panelc, linec :: RGB
yuka = (241, 231, 211)                        -- 背景（日に焼けた木）
ink = (40, 46, 70)                            -- 文字（濃い藍）
tatami = (116, 142, 78)
kigi = (188, 146, 96)
aiiro = (62, 86, 138)
kaki = (214, 102, 46)
kuwa = (146, 98, 120)
okc = (52, 116, 74)
badc = (190, 38, 38)
dimc = (110, 100, 92)
panelc = (252, 247, 236)
linec = (214, 199, 170)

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

-- 縁側の床板と、斜めに入る日ざし（ふつうの大きさのときは 1 回だけ作って使いまわす）
yukaBg :: Env -> Picture
yukaBg env = if envW env == 1280 && envH env == 800 then bg1280 else floorBg (envW env) (envH env)

bg1280 :: Picture
bg1280 = floorBg 1280 800

floorBg :: Float -> Float -> Picture
floorBg w h = Pictures (gradPoly 60 (0, 0) (w, h) (col . tone) [(0, 0), (w, 0), (w, h), (0, h)] : [ Color (colA 33 (170, 134, 88)) (Line [(0, y), (w, y)]) | y <- takeWhile (< h) (iterate (+ 62) 46) ])
  where over t c = mixCol yuka c t
        c0 = over 0.95 (255, 248, 226)
        c1 = over 0.3 (244, 230, 200)
        c2 = over 0.55 (206, 182, 142)
        tone t = if t < 0.55 then mixCol c0 c1 (t / 0.55) else mixCol c1 c2 ((t - 0.55) / 0.45)

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ boxA 255 kaki 0 20 12 26, say t 30 41 ink 21 L, sayFit s 30 66 dimc 14 L (envW env - 60) ]

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: back to auto)") (envW env - 234) (envH env - 14) (if on then kaki else dimc) 14 R

frameP :: Float -> Float -> Float -> Float -> Picture     -- 絵のまわりの細い枠
frameP = frameR 1 linec 16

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
-- ---- 絵の道具：生きもの・庭
-- まるい生きもの。(x, y) = 足もと、s = 体の高さ。look 目の向き、blink まばたき 0〜1、sq つぶれ、open 口、arm 左右の手の上がり
data Pose = Pose { look :: (Double, Double), blink, sq, open :: Double, arm :: (Double, Double) }

calm :: Pose
calm = Pose (0, 0) 0 0 0 (0, 0)

critter :: Float -> Float -> Float -> RGB -> Pose -> Picture
critter x y s c o = Pictures (
  [ ell 36 (60, 50, 60) x (y + s * 0.02) (w * 1.15) (s * 0.13)
  , ell 255 dk (x - w * 0.24) (y - s * 0.02) (w * 0.26) (s * 0.1), ell 255 dk (x + w * 0.24) (y - s * 0.02) (w * 0.26) (s * 0.1) ]
  ++ [ capSeg 255 (s * 0.1) (mixCol c ink 0.18) (x + d * w * 0.42) (y - h * 0.42) (x + d * w * (0.6 - 0.05 * u)) (y - h * (0.3 + 0.42 * u)) | (d, a) <- [(-1, fst (arm o)), (1, snd (arm o))], let u = d2f (clampv a (-1) 1.2) ]
  ++ [ Color (col (mixCol lt c t)) (Polygon [ (x + px * w, y + py * h) | (px, py) <- ps ]) | (t, ps) <- bodyBands ]
  ++ [ ell 120 (255, 250, 238) x (y - h * 0.24) (w * 0.56) (h * 0.36), eye (-0.16), eye 0.16 ]
  ++ (if b > 0.5 then [ ell 255 (255, 255, 255) (ex + q * w) (ey - s * 0.02) (s * 0.024) (s * 0.024) | q <- [-0.15, 0.17] ] else [])
  ++ [ if m > 0.05 then ell 255 (mixCol kaki ink 0.35) ex (ey + s * 0.13) (s * (0.06 + 0.04 * m)) (s * 0.09 * m)
       else seg 255 (max 1.3 (s * 0.014)) ink (ex - s * 0.022) (ey + s * 0.125) (ex + s * 0.022) (ey + s * 0.125) ])
  where
    q0 = d2f (sq o)
    w = s * 0.86 * (1 + q0 * 0.5)
    h = s * (1 - q0)
    dk = mixCol c ink 0.45
    lt = mixCol c (255, 250, 236) 0.45
    lx = d2f (clampv (fst (look o)) (-1) 1)
    ly = d2f (clampv (snd (look o)) (-1) 1)
    ex = x + lx * w * 0.09
    ey = y - h * (0.66 - ly * 0.05)
    b = 1 - d2f (clampv (blink o) 0 0.92)
    m = d2f (clampv (open o) 0 1)
    eye q = ell 255 ink (ex + q * w) ey (s * 0.075) (s * 0.095 * b)

bodyBands :: [(Double, [(Float, Float)])]     -- 体の形（幅 1、高さ 1）を、ななめの色の帯に切ったもの（1 回だけ作る）
bodyBands = [ (clampv (f2d (t + 0.5 / n)) 0 1, q) | k <- [-2 .. 14 :: Int], let { t = i2f k / n; q = cutBy (\p -> t + 1.1 / n - tOf p) (cutBy (\p -> tOf p - t) body) }, length q > 2 ]
  where
    n = 12 :: Float
    tOf (x, y) = ((0.86 * x + 0.258) * 0.516 + y + 1) / 1.266
    body = init (bez 10 (-0.5, -0.28) (-0.52, -0.82) (-0.3, -1) (0, -1)) ++ init (bez 10 (0, -1) (0.3, -1) (0.52, -0.82) (0.5, -0.28)) ++ init (bez 10 (0.5, -0.28) (0.46, 0.03) (-0.46, 0.03) (-0.5, -0.28))

blinkAt :: Double -> Double -> Double         -- 周期 p 秒で、一瞬だけまばたき
blinkAt t p = if fmod t p < 0.12 then 1 else 0

hills :: Float -> Float -> Float -> Float -> Double -> Picture     -- 庭のむこうの山と木（lit = 明るさ 0〜1）
hills x y w h lit = Pictures (gradBox x y w h (k (188, 214, 220)) (k (246, 232, 200)) :
  [ under (k c) (y + h) [ (x + w * u, y + h * d2f (0.52 + q * 0.15 - 0.1 * sin (v * (5 + 3 * q) + q * 2.1) - 0.04 * sin (v * 17 + q))) | i <- [0 .. 40 :: Int], let { u = i2f i / 40; v = f2d u } ]
  | (q, c) <- [(0, (150, 178, 168)), (1, (126, 156, 112)), (2, (98, 128, 74))] ])
  where k c = mixCol (44, 52, 86) c lit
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
drawSelfTest env = say (selfTestLine selfTest) (envW env - 24) (envH env - 14) (if all snd selfTest then okc else badc) 14 R
