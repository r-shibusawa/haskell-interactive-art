-- ============================================
-- 14 気分の地図をたどる音楽 ─ 「快さ × 覚醒」の平面に引いた道を、光の点がたどる。場所に合わせて、速さ・調・音の密度・明るさが変わる自動演奏。
-- 速さ = 100·2^(0.7·覚醒) 拍/分、密度 = 0.55 + 0.35·覚醒、倍音の強さ = 0.45 + 0.3·覚醒、長調の割合 = 0.5 + 0.5·快さ（1 小節ごとにくじ）。
-- 平面と音の結びつきは、この教材で決めた模型。だれかの気分をはかったり、変えたりするものではない。
-- ドラッグ 自分の道をかく　1〜4 用意した道　N でたらめな道　↑↓ 進む速さ　A 自動　R はじめから　Q 音　S 画像を保存
-- ============================================
module Main (main) where

import Art hiding (Path, label, rose)
import qualified Art as A
import Art.Runtime (isTestMode)
import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (SomeException, evaluate, try)
import Control.Monad (unless, when)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (foldl', sortBy)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Ord (comparing)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

type Pt2 = (Double, Double)
type Road = U.Vector Pt2

nP :: Int
nP = 240                                      -- 道の点の数（等しい長さの間かくで並べる）

roots, majS, minS :: [Int]
roots = [0, 5, 3, 4]                          -- ★ 和音の根音（音階の 1・6・4・5 番目）。1 小節ごとに進む
majS = [0, 2, 4, 5, 7, 9, 11]
minS = [0, 2, 3, 5, 7, 8, 10]

hyp :: Pt2 -> Pt2 -> Double
hyp (a, b) (c, d) = sqrt ((c - a) * (c - a) + (d - b) * (d - b))

preset :: Int -> Road                         -- 用意した道：大きな輪、8 の字、夕方から朝へ、花の形
preset i = evenly (U.generate 400 (\k -> let { a = 2 * pi * i2d k / 400; r = 0.45 + 0.32 * cos (5 * a) } in case i of
  0 -> (0.72 * cos a, 0.68 * sin a + 0.08 * sin (3 * a))
  1 -> (0.78 * sin a, 0.62 * sin (2 * a))
  2 -> (0.15 + 0.62 * cos a - 0.2 * cos (2 * a), -0.35 + 0.48 * sin a + 0.12 * sin (2 * a))
  _ -> (r * cos a, r * sin a)))

wander :: Int -> Road                         -- でたらめな道（種で決まる）
wander sd = evenly (U.generate 400 (\q -> let { a = 2 * pi * i2d q / 400; f u v = sumOf [ (cs !!! (j, u)) * cos (i2d (j + 1) * a) + (cs !!! (j, v)) * sin (i2d (j + 1) * a) | j <- [0 .. 3] ] } in (0.85 * tanh (0.8 * f 0 1), 0.85 * tanh (0.8 * f 2 3))))
  where { cs = withSeed (14000 + sd) (mapM (\k -> replicateR 4 (fmap (/ i2d k) randn)) [1 .. 4 :: Int]); m !!! (j, u) = at' (at' m j []) u 0 }

evenly :: Road -> Road                        -- 閉じた道を、同じ長さの間かくの nP 点に並べなおす
evenly p
  | n == 0 = U.replicate nP (0, 0)
  | not (tot > 1e-6) = U.replicate nP (p U.! 0)
  | otherwise = U.unfoldrExactN nP one (0, 0)
  where
    n = U.length p
    ls = U.postscanl' (+) 0 (U.generate n (\i -> hyp (p U.! i) (p U.! ((i + 1) `mod` n))))     -- ls ! i = 点 i+1 までの長さ
    tot = U.last ls
    lenAt i = if i <= 0 then 0 else ls U.! (i - 1)
    one (k, j0) =
      let { s = tot * i2d k / i2d nP; j = until (\q -> not (q < n - 1 && lenAt (q + 1) < s)) (+ 1) j0
          ; f = (s - lenAt j) / max 1e-12 (lenAt (j + 1) - lenAt j); (ax, ay) = p U.! j; (bx, by) = p U.! ((j + 1) `mod` n) }
      in ((clampv (ax + (bx - ax) * f) (-0.95) 0.95, clampv (ay + (by - ay) * f) (-0.95) 0.95), (k + 1 :: Int, j))

soften :: Int -> Road -> Road                 -- 手がきの角をまるめる
soften times p0 = foldl' (\p _ -> let { n = U.length p; g i = p U.! (i `mod` n) } in U.generate n (\i -> let { (a, a') = g (i + n - 1); (b, b') = g i; (c, c') = g (i + 1) } in ((a + 2 * b + c) / 4, (a' + 2 * b' + c') / 4))) p0 [1 .. times]

atRoad :: Road -> Double -> Pt2               -- 道の s 周目の場所
atRoad p s = if n == 0 then (0, 0) else (ax + (bx - ax) * f, ay + (by - ay) * f)
  where { n = U.length p; q = (s - i2d (floorI s)) * i2d n; i = floorI q; f = q - i2d i; (ax, ay) = p U.! (i `mod` n); (bx, by) = p U.! ((i + 1) `mod` n) }

data Music = Music { bpm, dens, brt, major :: !Double }

music :: Pt2 -> Music                         -- ★ 場所 → 演奏のしかた（模型）
music (x, y) = Music (100 * 2 ** (0.7 * y)) (0.55 + 0.35 * y) (0.45 + 0.3 * y) (0.5 + 0.5 * x)

moodCol :: Pt2 -> RGB
moodCol (x, y) = mixCol (mixCol (84, 110, 160) (236, 190, 110) t) (mixCol (190, 60, 100) (255, 140, 120) t) (clampv ((y + 0.6) / 1.7) 0 1)
  where t = (x + 1) / 2

data Bloom = Bloom { bx0, by0 :: !Float, age, size :: !Double, petals :: !Int, bc :: !RGB, ang :: !Double, round' :: !Bool }

data World = World
  { com :: !Com, road :: !Road, pos, pace, tick :: !Double, lastK :: !Int, isMaj :: !Bool, root, deg :: !Int
  , blooms :: [Bloom], draft :: Maybe [Pt2], which, seed :: !Int, tNext :: !Double, rng :: !Rng }

main :: IO ()
main = runSketch (sketch "107-14 Mood path" (startW com0 0))
  { skBack = col hall
  , skStart = \_ -> printSelfTest selfTest >> evaluate (startW com0 0)
  , skStep = \env dt w -> runW com w (step env (f2d dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "mood_path" env (scene env w) >> pure w
      k -> runW com w (onEvent env ev k w, []) }

startW :: Com -> Double -> World
startW c now = World c { cAuto = True } (preset 0) 0 1 0 (-1) True 0 4 [] Nothing 0 0 (now + 45) (rngOf 1400)

area :: Env -> (Float, Float, Float, Float)
area env = let h = envH env - 176 in (40, 92, min (envW env * 0.6) (h * 1.35), h)

toXY :: Env -> Pt2 -> (Float, Float)
toXY env (x, y) = let (ax, ay, aw, ah) = area env in (ax + d2f ((x + 1) / 2) * aw, ay + d2f ((1 - y) / 2) * ah)

step :: Env -> Double -> World -> (World, [Snd])
step env dt0 w0 = if k /= lastK w1 then note env p m w2 { lastK = k } else (w2, [])
  where
    dt = min 0.1 dt0
    w1 = if cAuto (com w0) && nowS env > tNext w0 then let i = (which w0 + 1) `mod` 4 in w0 { which = i, road = preset i, tNext = nowS env + 45 } else w0
    pos' = let q = pos w1 + dt * pace w1 / 45 in q - i2d (floorI q)
    p = atRoad (road w1) pos'
    m = music p
    tk = tick w1 + dt * bpm m / 30
    k = floorI tk
    bs = [ b { age = age b + dt } | b <- blooms w1 ]
    w2 = foldl' (\s b -> s + age b) 0 bs `seq` w1 { pos = pos', tick = tk, blooms = bs }

note :: Env -> Pt2 -> Music -> World -> (World, [Snd])   -- 8 分音符 1 つぶん：小節の頭で和音、くじで旋律（くじは音が切れていても引く）
note env p m w = fst2 (runRand go (rng w))
  where
    fst2 ((w', ss), g) = (w' { rng = g }, ss)
    k = lastK w `mod` 8
    dur = 60 / bpm m / 2
    go = do
      w1 <- if k == 0 then fmap (\u -> w { isMaj = u < major m, root = at' roots ((lastK w `div` 8) `mod` 4) 0 }) rnd else pure w
      u <- rnd
      v <- rnd
      q <- rnd
      let sc = if isMaj w1 then majS else minS
          hz d = 440 * 2 ** (i2d (60 + 12 * (d `div` 7) + at' sc (d `mod` 7) 0 - 69) / 12)
          base = if k == 0 then [ Tone (partialsOf (hz (root w1 + d - 7)) 4 2 0.35) 0 (dur * 8) 0.12 0.17 | d <- [0, 2, 4] ] ++ [Tone [(hz (root w1 - 14), 1)] 0 (dur * 6) 0.03 0.22] else []
          close = sortBy (comparing (\a -> abs (a - deg w))) [ root w1 + d | d <- [0, 2, 4, 7, 9, 11] ]
          d1 = clampI (if even k then at' close (if v < 0.55 then 1 else if v < 0.8 then 0 else 2) 0 else deg w + (if v < 0.5 then 1 else -1)) (-2) 13
          (x, y) = toXY env p
          sh = d2f (26 * (v - 0.5))
          b = Bloom (x + sh) (y + sh * 0.7) 0 (13 + 24 * (0.4 + 0.6 * q) * (0.7 + 0.5 * snd p)) (5 + d1 `mod` 7) (moodCol p) (q * 6.28) (isMaj w1)
      pure (if u < dens m || k == 0 then (w1 { deg = d1, blooms = take 150 (b : blooms w1) }, base ++ [Tone (partialsOf (hz d1) 6 2 (brt m)) 0 (dur * 1.7) 0.012 0.4]) else (w1, base))

field :: Picture                              -- 平面の色（1 回だけ作る）
field = pixelImage 192 156 1 (\x y -> let (r, g, b) = mixCol hall (moodCol (i2d x / 191 * 2 - 1, 1 - i2d y / 155 * 2)) 0.5 in (round r, round g, round b))

ribbon :: Float -> Float -> RGB -> [(Float, Float)] -> Picture     -- 重なりのない帯（うすい色でも、つなぎ目が濃くならない）
ribbon a wt c ps = Color (colA a c) (Pictures (zipWith (\(p, q) (r, s) -> Polygon [p, q, s, r]) es (drop 1 es)))
  where
    es = [ let { l = max 1e-6 (sqrt ((bx - ax) ^ (2 :: Int) + (by - ay) ^ (2 :: Int))); nx = negate (by - ay) / l * wt / 2; ny = (bx - ax) / l * wt / 2 } in ((x + nx, y + ny), (x - nx, y - ny))
         | ((ax, ay), (x, y), (bx, by)) <- zip3 (take 1 ps ++ ps) ps (drop 1 ps ++ drop (length ps - 1) ps) ]

scene :: Env -> World -> Picture
scene env w = view env (
  [ hallBg env
  , hudTitle env "Music along a path on the mood plane" "drag: draw a path   1-4 ready paths   N random path   UP DOWN pace   A auto   R restart   Q sound   S save"
  , Translate (ax + aw / 2) (ay + ah / 2) (Scale (aw / 192) (negate ah / 156) field), seg 40 1 ink ax (ay + ah / 2) (ax + aw) (ay + ah / 2), seg 40 1 ink (ax + aw / 2) ay (ax + aw / 2) (ay + ah)
  , say "pleasant ->" (ax + aw - 16) (ay + ah / 2 - 9) ink 14 R, say "<- unpleasant" (ax + 16) (ay + ah / 2 - 9) ink 14 L, say "aroused (up)" (ax + aw / 2 + 10) (ay + 24) ink 14 L, say "calm (down)" (ax + aw / 2 + 10) (ay + ah - 14) ink 14 L
  , ribbon 50 9 ink line, ribbon 190 1.8 ink line ]
  ++ map flower (reverse (blooms w))
  ++ [ glowDot (fst here) (snd here) 10 ink 100
  -- ---- 右：いまの演奏のしかた
     , say ("pleasant " ++ fmtN (fst p) 2 ++ "   aroused " ++ fmtN (snd p) 2) rx y0 (moodCol p) 19 L ]
  ++ [ Pictures [say nm rx yy dimc 14 L, say s (rx + rw) yy ink 14 R, hbar rx (yy + 9) rw 12 v c]
     | (i, (nm, v, s, c)) <- ixs [("tempo", (bpm m - 60) / 105, fmtN (bpm m) 0 ++ " beats/min", rose), ("density of notes", dens m, fmtN (100 * dens m) 0 ++ " %", brass), ("strength of partials (brightness)", brt m, fmtN (brt m) 2, mist), ("share of major bars", major m, fmtN (100 * major m) 0 ++ " %", plum)], let yy = y0 + 44 + i2f i * 50 ]
  ++ [ say ("this bar: " ++ (if isMaj w then "major (round petals)" else "minor (pointed petals)")) rx (y0 + 262) ink 15 L, panelR 10 (gx g) (gy g) (gw g) (gh g) ]
  ++ [ drawCurve g c 2 [ (i2d i / 120, f (music (atRoad (road w) (i2d i / 120)))) | i <- [0 .. 120 :: Int] ] | (f, c) <- [(\e -> (bpm e - 60) / 105, rose), (dens, brass), (brt, mist), (major, plum)] ]
  ++ [ seg 255 1.5 ink (gX g (pos w)) (gy g) (gX g (pos w)) (gy g + gh g), say "the four values along one lap (no jumps)" rx (gy g + gh g + 21) dimc 14 L
     , sayBox ("Path: " ++ (if drawing then "drawing" else if which w < 0 then "your own path" else at' ["large loop", "figure eight", "from evening to morning", "flower", "random path"] (which w) "") ++ "    pace x " ++ fmtN (pace w) 1 ++ ".  What a place on this plane sounds like differs from listener to listener.") rx (gy g + gh g + 50) rw dimc
     , soundBadge env (com w), autoBadge env (com w), drawSelfTest env ])
  where
    (ax, ay, aw, ah) = area env
    p = atRoad (road w) (pos w)
    m = music p
    here = toXY env p
    drawing = maybe False (const True) (draft w)
    line = map (toXY env) (case draft w of { Just ds@(_ : _ : _) -> reverse ds; _ -> let r = U.toList (road w) in r ++ take 1 r })
    rx = ax + aw + 36
    rw = envW env - rx - 36
    y0 = 122
    g = G { gx = rx, gy = y0 + 300, gw = rw, gh = envH env * 0.2, gx0 = 0, gx1 = 1, gy0 = 0, gy1 = 1 }
    -- 花：長調はまるい花びら、短調はとがった花びら。時間がたつと、うすくなる
    flower b = Pictures (Color (colA (127 * al) (mixCol (bc b) ink 0.25)) (Pictures [ Polygon (inside [ (bx0 b + r * (u * cos a - v * sin a), by0 b + r * (u * sin a + v * cos a)) | (u, v) <- if round' b then ovalP else kite ]) | q <- [1 .. petals b], let a = d2f (ang b + age b * 0.05) + 2 * pi * i2f q / i2f (petals b) ])
                        : [ dotA (204 * al) (255, 240, 210) (bx0 b) (by0 b) 5.2 ])
      where
        al = d2f (exp (-(age b) / 14))
        r = d2f (size b * (1 - exp (-(age b) * 5)))
        edge = bx0 b - r * 1.1 < ax || bx0 b + r * 1.1 > ax + aw || by0 b - r * 1.1 < ay || by0 b + r * 1.1 > ay + ah
        inside = if edge then map (\(x, y) -> (max ax (min (ax + aw) x), max ay (min (ay + ah) y))) else id
    ovalP = [ (0.55 + 0.5 * cos a, 0.2 * sin a) | k <- [0 .. 11 :: Int], let a = 2 * pi * i2f k / 12 ]
    kite = [(0.15, 0), (0.55, -0.13), (1.05, 0), (0.55, 0.13)]

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w = case k of
  Ch 'q' -> w { com = toggleSound c }
  Ch 'a' -> w { com = c { cAuto = not (cAuto c) } }
  Ch 'r' -> startW c (nowS env)
  Ch 'n' -> let s = seed w + 1 in manual { seed = s, road = wander s, which = 4, pos = 0 }
  ArrU -> manual { pace = min 6 (pace w * 1.3) }
  ArrD -> manual { pace = max 0.3 (pace w / 1.3) }
  _ | d >= 1 && d <= 4 -> manual { which = d - 1, road = preset (d - 1), pos = 0 }
  _ -> case ev of
    EventKey (MouseButton LeftButton) Down _ q -> let (mx, my) = mouseXY env q in w { com = firstClick c, draft = if mx > ax && mx < ax + aw && my > ay && my < ay + ah then Just [from q] else Nothing }
    EventMotion q | Just ds <- draft w, length ds < 1500 -> w { draft = Just (from q : ds) }
    EventKey (MouseButton LeftButton) Up _ _ -> case draft w of
      Just ds | length ds > 6 ->
        let { e = evenly (soften 12 (evenly (U.fromList (reverse ds)))); l = sumOf [ hyp (e U.! i) (e U.! ((i + 1) `mod` nP)) | i <- [0 .. nP - 1] ] }
        in if l > 0.3 then manual { road = e, which = -1, pos = 0, draft = Nothing } else w { draft = Nothing }
      _ -> w { draft = Nothing }
    _ -> w
  where
    c = com w
    d = digitOf k
    manual = w { com = c { cAuto = False } }
    (ax, ay, aw, ah) = area env
    from q = let (mx, my) = mouseXY env q in (clampv (f2d ((mx - ax) / aw) * 2 - 1) (-0.95) 0.95, clampv (1 - f2d ((my - ay) / ah) * 2) (-0.95) 0.95)

-- ---------- やってみよう ----------
-- 1. 右上（快く、高ぶる）と左下（不快で、静か）では、花の形と数はどうちがう？
-- 2. 映画の一場面を思いうかべて、その気分の動きをドラッグでかいてみよう。1 周で物語になる？
-- 3. ★ music の「快さ」と「長調」の結びつきを逆にすると、どう聞こえる？ この結びつきは、だれにでも当てはまる？
-- 4. ★ roots を [0, 3, 4, 3] に変えよう。同じ道でも、聞こえる物語は変わる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("どの道も、平面の中（−0.95〜0.95）にある 240 点", and [ U.length p == nP && U.all (\(x, y) -> abs x <= 0.95 && abs y <= 0.95) p | p <- ps ])
  , ("道は閉じていて、点の間かくはほぼ等しい（いちばん長い所でも平均の 1.2 倍以下）", and [ maxOf g < 1.2 * meanOf g && meanOf g > 0.005 | p <- ps, let g = [ hyp (p U.! i) (p U.! ((i + 1) `mod` nP)) | i <- [0 .. nP - 1] ] ])
  , ("演奏の 4 つの値は、いつも決めた範囲の中", and [ bpm a >= 60 && bpm a <= 165 && dens a > 0.15 && dens a < 0.95 && brt a > 0.1 && brt a < 0.8 && major a >= 0 && major a <= 1 | ms <- laps, a <- take 2000 ms ])
  , ("道を 1/2000 周進むごとの変化は 1 % 以下（とぎれない。1 周のつぎ目も）", jump < 0.01 && jump > 1e-5)
  , ("覚醒が高いほど、速く・密で・明るい。快さが高いほど長調が多い", let { hi = music (0, 0.9); lo = music (0, -0.9) } in bpm hi > 2 * bpm lo && dens hi > dens lo + 0.5 && brt hi > brt lo + 0.4 && major (music (0.9, 0)) > major (music (-0.9, 0)) + 0.8)
  , ("覚醒 +0.7 での 1 分間の 8 分音符の数は、−0.7 のときの 2^0.98 倍（±2 %）", near (count 0.7 / count (-0.7) / 2 ** 0.98) 1 0.02)
  , ("でたらめな道は種で決まる", wander 5 == wander 5 && wander 5 /= wander 6) ]
  where
    ps = map preset [0 .. 3] ++ map wander [1, 2, 3]
    laps = [ [ music (atRoad p (i2d i / 2000)) | i <- [0 .. 2000 :: Int] ] | p <- ps ]
    jump = maxOf [ max (abs (bpm a / bpm b - 1)) (max (abs (dens a - dens b)) (abs (major a - major b))) | ms <- laps, (a, b) <- zip ms (drop 1 ms) ]
    count v = i2d (length (takeWhile (< 60) (iterate (+ 60 / bpm (music (0, v)) / 2) 0)))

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
-- ---- 2 つの純音のぶつかり（プロンプとレヴェルトのデータを、式で近似したもの）
type Part = (Double, Double)                  -- 成分：(周波数 [Hz], 強さ)

pairRough :: Double -> Double -> Double -> Double -> Double
pairRough f1 f2 a1 a2 = min a1 a2 * 5 * (exp (-3.51 * x) - exp (-5.75 * x))
  where x = 0.24 * abs (f2 - f1) / (0.0207 * min f1 f2 + 18.96)

partialsOf :: Double -> Int -> Double -> Double -> [Part]
partialsOf f0 n oct roll =                    -- 倍音 k = 1..n。oct = 2 なら k·f0（ふつうの倍音）、2.1 なら引きのばした倍音。強さは roll^(k−1)
  [ (f0 * oct ** logBase 2 (i2d k), roll ^ (k - 1)) | k <- [1 .. n] ]

roughSum :: [Part] -> Double                  -- 全部の成分の組のぶつかりを足す
roughSum ps = go 0 0 1
  where
    v = U.fromList ps
    n = U.length v
    go !s !i !j
      | i >= n - 1 = s
      | j >= n = go s (i + 1) (i + 2)
      | otherwise = let { (f1, a1) = U.unsafeIndex v i; (f2, a2) = U.unsafeIndex v j } in go (s + pairRough f1 f2 a1 a2) i (j + 1)

roughCurve :: Int -> Double -> Double -> Int -> Int -> Sig    -- 音程 0〜hi セントの、ぶつかりの合計（stepC セントごと）
roughCurve n oct roll hi stepC = U.generate (hi `div` stepC + 1) (\i -> roughSum (a ++ partialsOf (261.6 * 2 ** (i2d (i * stepC) / 1200)) n oct roll))
  where a = partialsOf 261.6 n oct roll

valleysOf :: Sig -> [Int]                     -- 谷（両どなりより低い所）の番号
valleysOf c = [ i | i <- [1 .. U.length c - 2], c U.! i < c U.! (i - 1), c U.! i <= c U.! (i + 1) ]

deepest :: Sig -> [Int] -> Int                -- 谷の番号のうち、いちばん深いもの（なければ −1）
deepest c vs = case vs of { [] -> -1; (v : r) -> foldl' (\a b -> if c U.! b < c U.! a then b else a) v r }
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
