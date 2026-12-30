-- ============================================
-- 12 ことばでない声 🔊 ─ 短い音の「上がる・下がる・ゆれる・長い」だけで、「はい・困った・終わった・ねえ」は伝わる？ 教わらなくても、どこまで？
-- 音は、高さの変わり方の線。聞き手（合成）は、線から「かたむき・ゆれ・長さ」の 3 つを取り出し（少しずれて聞こえる）、自分の思うお手本のうち、いちばん近い意味を答える。
-- お手本も、ずれの大きさも、この教材で決めた模型。本当の聞こえ方は、人やことばや経験でちがう。M で音と意味の組をわざと入れかえると、はじめは伝わらず、くり返し聞くうちに追いつく。
-- 1〜4 鳴らす　← → かたむき　↑↓ ゆれ　Z X 長さ　グラフをドラッグ：線を描く　M 組を入れかえる　L 聞かせて覚えてもらう　Q 音　A 自動　R はじめから　S 画像を保存（SVG）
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

data Sound = Sound { slope, wob, sec :: !Double }     -- かたむき（半音。上がると正）、ゆれの深さ（半音）、長さ（秒）

names :: [String]                             -- はい、困った、終わった、ねえ
names = ["yes", "trouble", "done", "hey"]

sounds :: [Sound]                             -- ★ ロボットの 4 つの音
sounds = [Sound 6 0 0.25, Sound (-3) 1.6 0.9, Sound (-8) 0 0.5, Sound 7 0.3 0.75]

hopes0 :: [[Double]]                          -- 聞き手のお手本 [かたむき, ゆれ, 長さ]
hopes0 = [[5, 0.1, 0.25], [-3, 1, 0.8], [-7, 0.1, 0.5], [6, 0.2, 0.7]]

units :: [Double]                             -- ずれの大きさ
units = [2.6, 0.4, 0.17]

swapped :: [Int]                              -- 入れかえた組（意味 → 使う音）
swapped = [2, 3, 1, 0]

midHz, growS :: Double
midHz = 440                                   -- まん中の高さ（Hz）
growS = 6                                     -- 6 回聞くと半分なじむ（模型）

nPts :: Int                                   -- 線の点の数
nPts = 41

soundOf :: Bool -> Int -> Sound               -- 意味 k に使う音
soundOf tw k = at' sounds (if tw then at' swapped k 0 else k) (Sound 0 0 0.5)

-- ---- 音の線と、特ちょう
contourOf :: Sound -> [Double]                -- 高さの線（半音。1 秒に 6 回ゆれる）
contourOf t = [ slope t * (u - 0.5) + wob t * sin (2 * pi * 6 * u * sec t) | i <- [0 .. nPts - 1], let u = i2d i / i2d (nPts - 1) ]

traits :: [Double] -> Double -> [Double]      -- 線から [かたむき, ゆれ, 長さ]：直線を当てはめて、傾き × 長さと、残りの大きさ
traits c s = [b * (n - 1), rmsOf (U.fromList [ v - m - b * (i2d i - mx) | (i, v) <- ixs c ]), s]
  where
    n = i2d (length c)
    mx = (n - 1) / 2
    m = meanOf c
    b = sum [ (i2d i - mx) * (v - m) | (i, v) <- ixs c ] / max 1e-9 (sum [ (i2d i - mx) ^ (2 :: Int) | (i, _) <- ixs c ])

traitsOf :: Sound -> [Double]
traitsOf t = traits (contourOf t) (sec t)

hopes :: Bool -> Double -> [[Double]]         -- n 回聞いたあとのお手本：はじめの思いこみと、ロボットの本当の音の、あいだ
hopes tw n = [ zipWith (\v q -> v * (1 - w) + q * w) h (traitsOf (soundOf tw k)) | (k, h) <- ixs hopes0 ] where w = n / (n + growS)

nearness :: [Double] -> [[Double]] -> [Double]        -- 意味ごとの近さ（ずれが正規分布のときの、確率の対数）
nearness f hs = [ negate (sum (zipWith3 (\a b u -> ((a - b) / u) ^ (2 :: Int)) f h units)) / 2 | h <- hs ]

weigh :: [Double] -> [[Double]] -> [Double]   -- 意味ごとの確率
weigh f hs = let { e = nearness f hs; m = maxOf e; p = map (\v -> exp (v - m)) e; t = sum p } in map (/ t) p

blur :: [Double] -> Rand [Double]             -- 少しずれて聞こえる
blur f = mapM (\(v, u) -> fmap (\z -> v + u * z) randn) (zip f units)

confuse :: Bool -> Double -> Int -> Rand [[Double]]   -- 伝えたい意味（行）→ 答え（列）の割合
confuse tw n tries = mapM row [0 .. 3]
  where
    hs = hopes tw n
    row k = fmap (\v -> map (/ i2d tries) (U.toList (U.accum (+) (U.replicate 4 0) [ (g, 1) | g <- v ]))) (replicateR tries (guess (traitsOf (soundOf tw k))))
    guess f = do { q <- blur f; let { !g = argMax (nearness q hs) }; pure g }

rightOf :: [[Double]] -> Double
rightOf m = meanOf [ at' r i 0 | (i, r) <- ixs m ]

data World = World { want, count :: !Int, now :: !Sound, wave, heard :: ![Double], twist, held :: !Bool, times, clock :: !Double, guesses :: ![Int], table :: [[Double]], rng :: !Rng, com :: !Com }
-- want：伝えたい意味（−1 = あなたの音）、count：鳴らした回数（ふえたら音を鳴らす）、wave：高さの線、heard：線の特ちょう

grow :: [[(Double, Double)]]                  -- 聞いた回数 → 伝わる割合（思いどおりの組、入れかえた組）
grow = withSeed 8 (mapM (\w -> mapM (\n -> fmap ((,) n . rightOf) (confuse w n 500)) [0, 2, 4, 8, 16, 32, 64]) [False, True])

start12 :: World
start12 = redo (tell 0 (World 0 0 (Sound 0 0 0.5) [] [] False False 0 0 [] [] (rngOf 132) com0))

redo, utter :: World -> World
redo w = w { table = withSeed 7 (confuse (twist w) (times w) 1200) }
utter w = w { clock = 0, heard = f, guesses = g, rng = r, count = count w + 1 }       -- 鳴らして、5 人が答える
  where { f = traits (wave w) (sec (now w)); hs = hopes (twist w) (times w); (g, r) = runRand (replicateR 5 (fmap (\q -> argMax (nearness q hs)) (blur f))) (rng w) }

tell :: Int -> World -> World
tell k w = let t = soundOf (twist w) k in utter w { want = k, now = t, wave = contourOf t }

main :: IO ()
main = runSketch (sketch "120-12 Voice without words" start12)
  { skBack = col velvd
  , skStart = \_ -> printSelfTest selfTest >> pure start12
  , skStep = \_ dt w -> sounding w (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "nonverbal-sound" env (scene env w) >> pure w
      k -> sounding w (onMouse env ev (onKey k w)) }

sounding :: World -> World -> IO World        -- 鳴らした回数がふえていたら、音を出す
sounding old w = do
  wakeSound (com old) (com w)
  when (count w /= count old) (playTunes (com w) [Tune [ midHz * 2 ** (v / 12) | v <- wave w ] (sec (now w)) 0.6 Triangle])
  pure w

step :: Double -> World -> World
step dt w0
  | cAuto (com w) && clock w > 2.4 = tell k (if k > 0 then w else redo (if not (twist w) then w { twist = True } else if times w < 20 then w { times = times w + 10 } else w { twist = False, times = 0 }))
  | otherwise = w
  where { w = w0 { clock = clock w0 + dt }; k = (max 0 (want w) + 1) `mod` 4 }

onKey :: Btn -> World -> World
onKey k w = case k of
  Ch 'q' -> let c = toggleSound (com w) in if cOn c then utter w { com = c } else w { com = c }
  Ch 'a' -> w { com = (com w) { cAuto = not (cAuto (com w)) } }
  Ch 'r' -> start12 { com = (com w) { cAuto = True }, count = count w + 1 }
  ArrR -> reshape 1 0 0
  ArrL -> reshape (-1) 0 0
  ArrU -> reshape 0 0.3 0
  ArrD -> reshape 0 (-0.3) 0
  Ch 'z' -> reshape 0 0 (-0.1)
  Ch 'x' -> reshape 0 0 0.1
  Ch 'm' -> tell (max 0 (want w)) (redo m { twist = not (twist w), times = 0 })
  Ch 'l' -> redo m { times = min 64 (times w + 4) }
  _ | digitOf k >= 1 && digitOf k <= 4 -> tell (digitOf k - 1) m
    | otherwise -> w
  where
    m = w { com = (com w) { cAuto = False } }
    reshape a b c = let { t = now w; n = Sound (clampv (slope t + a) (-12) 12) (clampv (wob t + b) 0 3) (clampv (r2 (sec t + c)) 0.1 1.3) } in utter m { want = -1, now = n, wave = contourOf n }

onMouse :: Env -> Event -> World -> World     -- クリック：音を入れる・札・線を描き始める。ドラッグ：線を引っぱる
onMouse env ev w0 = case clickOf env ev of
  Just p | Just i <- chipHit names 90 122 p -> tell i manual
         | inBox p (gx g, gy g, gw g, gh g) -> pull p manual { held = True, want = -1 }
         | cAuto (com w) -> utter w
         | otherwise -> w
  Nothing | held w0 && motionOf ev -> pull (mouseP env) w0
          | held w0 && releaseOf ev -> utter w0 { held = False }
          | otherwise -> w0
  where
    w = if cOn (com w0) then w0 else w0 { com = toggleSound (com w0) }
    manual = w { com = (com w) { cAuto = False } }
    g = plotAt (lineBox env)
    pull (mx, my) v =
      let { i = f2d ((mx - gx g) / gw g) * 1.4 / sec (now v) * i2d (nPts - 1); y = clampv (7 - 14 * f2d ((my - gy g) / gh g)) (-7) 7
          ; ln = [ a + (y - a) * exp (negate ((i2d k - i2d (jsRound i)) ^ (2 :: Int)) / 14) * 0.8 | (k, a) <- ixs (wave v) ] }
      in v { wave = ln, heard = traits ln (sec (now v)) }

-- ---- 画面
lineBox :: Env -> Box
lineBox env = let { hh = envH env - 124; h1 = hh * 0.56 } in (30, 98 + h1, max 440 (envW env * 0.55), hh - h1 - 14)

plotAt :: Box -> G
plotAt (x, y, w, h) = G (x + 60) (y + 40) (w * 0.55) (h - 86) 0 1.4 (-7) 7

scene :: Env -> World -> Picture
scene env w = view env
  [ printBg env, hudTitle env "Voice without words" "1-4 play   LEFT RIGHT slope   UP DOWN wobble   Z X length   drag the graph: draw   M swap pairs   L let them hear   Q sound   A auto   R restart   S save"
  , stage (30, 84, wd, hh * 0.56) w, lineView (lineBox env) w, board (wd + 46, 84, envW env - wd - 76, hh) w, soundBadge env (com w), autoBadge env (cAuto (com w)), drawSelfTest env ]
  where { wd = max 440 (envW env * 0.55); hh = envH env - 124 }

stage :: Box -> World -> Picture
stage (x, y, w, h) st = Pictures (
  [ theater x y w h, puppet (x + w * 0.2) fy s robot0 { look = (0.6, if sing then negate v / 8 else 0), turn = 0.35, nod = if sing then negate v / 7 else 0, talk = if sing then 0.8 else 0, lamp = if sing then 1 else 0.1 } ]
  ++ [ dotA (255 * d2f a) spot (x + w * 0.34 + i2f i * w * 0.0055 * d2f (0.6 + ts)) (y + h * 0.36 - d2f q * 5) 6 | (i, q) <- ixs (wave st), i2d i / i2d (nPts - 1) <= u ]
  ++ [ drawChips names (want st) (x + 60) (y + 38), say (if want st < 0 then "your own sound" else "to say: " ++ at' names (want st) "") (x + w * 0.36) (y + 92) kami 15 L ]
  ++ concat [ [ puppet px fy ps person0 { suit = at' [spot, rose, sora, (222, 186, 210), (214, 200, 150)] i spot, look = (-0.8, -0.2), turn = -0.4, nod = if on && ok then max 0 (sin ((t - ts) * 9)) else 0 } ]
              ++ (if on then [ bubble (px - 34) (fy - ps * 1.24) 68 26 (if want st < 0 then (255, 252, 243) else if ok then (206, 238, 224) else (250, 214, 206)) 0, sayFit (at' names g "") px (fy - ps * 1.24 + 18) ink 14 C 62 ] else [])
            | (i, g) <- ixs (guesses st), let { px = x + w * (0.44 + 0.115 * i2f i); ok = g == want st; on = t > ts + 0.15 + i2d i * 0.08 } ]
  ++ [ sayFit "5 synthetic listeners (each hears it a little differently)" (x + w * 0.64) (y + h - 8) kami 14 C (w * 0.56) ])
  where
    s = h * 0.66
    ps = s * 0.5
    fy = y + h * 0.91
    t = clock st
    ts = sec (now st)
    u = clampv (t / ts) 0 1
    sing = t < ts
    v = at' (wave st) (jsRound (u * i2d (nPts - 1))) 0
    a = if sing then 1 else clampv (1.6 - t) 0.25 1 :: Double

lineView :: Box -> World -> Picture           -- 高さの線（ドラッグで描ける）
lineView b@(x, y, w, h) st = Pictures (
  [ sheet x y w h "Line", plotAxes g "seconds" "" [0, 0.25, 0.5, 0.75, 1, 1.25] [-6, 0, 6], say "semi" (x + 10) (gy g + 34) dimc 14 L, say "tones" (x + 10) (gy g + 50) dimc 14 L, seg 255 1 linec (gx g) (gY g 0) (gx g + gw g) (gY g 0)
  , drawCurve g plum 4 (zip xs (wave st)), dashSeg 255 1.5 spotd (gX g 0) (gY g (m - f0 / 2)) (gX g ts) (gY g (m + f0 / 2)) ]
  ++ [ dotA 255 rose (gX g (at' xs i 0)) (gY g (at' (wave st) i 0)) 12 | clock st < ts, let i = jsRound (clock st / ts * i2d (nPts - 1)) ]
  ++ [ sayFit ("slope " ++ fmtN f0 1 ++ "   wobble " ++ fmtN (at' (heard st) 1 0) 1 ++ "   length " ++ fmtN ts 2 ++ " s") (x + w * 0.55 + 60) (y + 26) ink 14 R (w * 0.5), sayFit "if heard exactly (%)" xx (y + 48) dimc 14 L (x + w - 12 - xx) ]
  ++ concat [ [ say n xx (yy + 13) ink 14 L, hbar (xx + 64) (yy + 3) (x + w - xx - 112) 11 q (if i == argMax p then mintd else mint), say (fmtN (q * 100) 0) (x + w - 14) (yy + 14) ink 14 R ] | (i, (n, q)) <- ixs (zip names p), let yy = y + 66 + i2f i * (h - 78) / 4 ])
  where
    g = plotAt b
    ts = sec (now st)
    xs = [ i2d i / i2d (nPts - 1) * ts | i <- [0 .. nPts - 1] ]
    m = meanOf (wave st)
    f0 = at' (heard st) 0 0
    p = weigh (heard st) (hopes (twist st) (times st))
    xx = gx g + gw g + 26

board :: Box -> World -> Picture
board (x, y, w, h) st = Pictures (
  [ sheet x y w h "Meant (rows) -> answered (columns)", say (if twist st then "swapped" else "expected") (x + w - 14) (y + 25) (if twist st then rosed else mintd) 14 R ]
  ++ [ sayFit n (xx + 72 + (i2f j + 0.5) * cw) (y0 - 8) dimc 14 C cw | (j, n) <- ixs names ]
  ++ concat [ say (at' names i "") xx (yy + rh * 0.62) (if want st == i then ink else dimc) 14 L
              : concat [ [ roundA 255 (mixCol (246, 238, 226) (if i == j then mint else rose) v) 4 (xx + 72 + i2f j * cw) yy (cw - 4) (rh - 4), say (fmtN (v * 100) 0) (xx + 72 + (i2f j + 0.5) * cw - 2) (yy + rh * 0.6) ink 14 C ] | (j, v) <- ixs r ]
            | (i, r) <- ixs (table st), let yy = y0 + i2f i * rh ]
  ++ [ sayFit ("gets across: " ++ pc (rightOf (table st)) ++ "   (random: 25 %)   heard " ++ fmtN (times st) 0 ++ " times") xx y1 ink 15 L (w - 30), plotAxes g "times heard" "share that gets across" [0, 16, 32, 48, 64] [0, 0.25, 0.5, 0.75, 1] ]
  ++ [ drawCurve g (if i == 0 then mintd else rose) 3 a | (i, a) <- ixs grow ]
  ++ [ dashSeg 255 1 (170, 150, 160) (gx g) (gY g 0.25) (gx g + gw g) (gY g 0.25), dotA 255 spotd (gX g (times st)) (gY g (rightOf (table st))) 11, legend (gx g + gw g * 0.42) (gY g 0.25 - 34) [(mintd, "expected pairs"), (rose, "swapped pairs")]
     , sayBox "Expected pairs work at once. Swapped pairs can be worse than random: habits get in the way. Important news: not by sound only, add light or words." xx (y + h - 78) (w - 26) dimc ])
  where
    xx = x + 16
    cw = (w - 100) / 4
    rh = min 38 (h * 0.06)
    y0 = y + 66
    y1 = y0 + 4 * rh + 26
    g = G (xx + 34) (y1 + 44) (w - 66) (y + h - 150 - (y1 + 44)) 0 64 0 1

-- ---------- やってみよう ----------
-- 1. Q で音を入れて 1〜4 を聞こう。あなたには、どれがどう聞こえる？　表の「合成の聞き手」と同じ？
-- 2. グラフをドラッグして、「わかった！」に聞こえる線を描こう。となりの人に、当ててもらおう
-- 3. M で組を入れかえると、何 % 伝わる？　L で何回聞いてもらうと、追いつく？
-- 4. ★ sounds の 4 つを、たがいにもっとちがう音にして、伝わる割合を上げよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("線からはかったかたむきは、植えたかたむきと同じ（ゆれ 0 のとき）", and [ near (at' q 0 0) (slope t) 1e-9 && near (at' q 1 9) 0 1e-9 | (t, q) <- runs ])
  , ("意味の確率の合計は 1", and [ near (sum (weigh q hopes0)) 1 1e-9 | (_, q) <- runs ])
  , ("全体を高くしても、かたむきとゆれは変わらない", and [ and (zipWith (\a b -> near a b 1e-9) q (traits (map (+ 5) (contourOf t)) (sec t))) | (t, q) <- runs ])
  , ("ゆれを 2 倍に深くすると、はかったゆれも 2 倍", let f d = at' (traitsOf (Sound 0 d 1)) 1 0 in near (f 2) (2 * f 1) 1e-9 && f 1 > 0.4)
  , ("思いどおりの組は、教わらなくても、でたらめ（25 %）よりずっと伝わる", rightOf ta > 0.6 && and [ at' r i 0 > 0.4 | (i, r) <- ixs ta ])
  , ("入れかえた組は、はじめは伝わらず、64 回聞けば追いつく", rightOf tb < 0.3 && rightOf tc > 0.6 && rightOf tc > rightOf tb + 0.3)
  , ("答えの割合は、どの意味でも合計 1", and [ near (sum r) 1 1e-9 | r <- ta ++ tb ++ tc ])
  , ("ずれがなければ、4 つの意味は全部正しく返ってくる", and [ argMax (weigh (traitsOf t) hopes0) == k | (k, t) <- ixs sounds ]) ]
  where
    (runs, ta, tb, tc) = withSeed 33 (do
      r <- replicateR 100 (do { a <- rndRange (-10) 10; s <- rndRange 0.2 1.2; let { t = Sound a 0 s }; pure (t, traitsOf t) })
      a <- confuse False 0 600
      b <- confuse True 0 600
      c <- confuse True 64 600
      pure (r, a, b, c))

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
-- ---- えらぶ札（クリックでも選べる。番号つき）
chipBoxes :: [String] -> Float -> Float -> [Box]
chipBoxes items x y = [ (l, y, w, 28) | (l, w) <- zip (scanl (\a w -> a + w + 8) x ws) ws ]
  where ws = [ textW (show i ++ " " ++ s) 14 + 24 | (i, s) <- zip [1 :: Int ..] items ]

drawChips :: [String] -> Int -> Float -> Float -> Picture     -- sel = 選んでいる番号（0 から）
drawChips items sel x y = Pictures [ Pictures [ roundA 255 linec 14 (l - 0.5) (t - 0.5) (w + 1) (h + 1), roundA 255 (if i == sel then ink else panelc) 14 l t w h, say (show (i + 1) ++ " " ++ s) (l + 12) (t + 19) (if i == sel then kami else ink) 14 L ] | (i, (s, (l, t, w, h))) <- ixs (zip items (chipBoxes items x y)) ]

chipHit :: [String] -> Float -> Float -> (Float, Float) -> Maybe Int     -- クリックした札
chipHit items x y p = listToMaybe [ i | (i, b) <- ixs (chipBoxes items x y), inBox p b ]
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
-- ---- 人形（人とロボット）。(x, y) = 足もと、s = 高さ
data Hand = HandL | HandR | NoHand deriving Eq

data Pup = Pup
  { bot :: !Bool                              -- ロボットか
  , look :: !(Double, Double)                 -- 目の向き（−1〜1）
  , turn, nod, talk, lamp :: !Double          -- 首の左右、首の上下（−1〜1）、口、光（0〜1）
  , armL, armR :: !(Double, Double)           -- (上うで, 前うで) の角度（0 = 右、π/2 = 下）
  , lampCol, suit :: !RGB                     -- 光の色、服の色
  , finger :: !Hand                           -- 指を出す手
  , noArms :: !Bool }                         -- うでを描かない

person0, robot0 :: Pup                        -- ふつうに立っている人とロボット
person0 = Pup False (0, 0) 0 0 0 0 (2.2, 1.75) (0.94, 1.39) spot spot NoHand False
robot0 = person0 { bot = True, suit = mint }

limbEnd :: Float -> Float -> (Double, Double) -> Float -> ((Float, Float), (Float, Float))   -- 肩から 2 本の棒：ひじと手の場所
limbEnd x y (a1, a2) len = ((ex, ey), (ex + len * d2f (cos a2), ey + len * d2f (sin a2)))
  where { ex = x + len * d2f (cos a1); ey = y + len * d2f (sin a1) }

limb :: Float -> Float -> (Double, Double) -> Float -> RGB -> Float -> Picture
limb x y a len c sw = Pictures [ capSeg 255 sw c x y ex ey, capSeg 255 sw c ex ey hx hy ]
  where ((ex, ey), (hx, hy)) = limbEnd x y a len

puppet :: Float -> Float -> Float -> Pup -> Picture
puppet x y s o = Translate x y (Pictures (
  el 60 (30, 10, 30) 0 0 0.52 0.07
  : [ arm i | (i, False) <- front ]
  ++ [ pg c [(-0.1, -0.57), (0.1, -0.57), (0.21, -0.03), (-0.21, -0.03)]
     , Pictures [ pg c [(0.21 - 0.084 * i2f k, -0.03), (0.21 - 0.084 * i2f k - 0.042, 0), (0.21 - 0.084 * i2f (k + 1), -0.03)] | k <- [0 .. 4 :: Int] ] ]
  ++ [ el 255 (mixCol c kami 0.75) (i2f i * 0.045) (-0.555) 0.06 0.06 | i <- [-2 .. 2 :: Int] ]
  ++ [ el 255 dk 0 (-0.4) 0.026 0.026, el 255 dk 0 (-0.3) 0.026 0.026 ]
  ++ (if bot o then
        [ bar dk 0.014 hx (hy - 0.15) hx (hy - 0.215), if lamp o > 0 then softDot' hx (hy - 0.23) 0.16 (lampCol o) (0.75 * clampv (lamp o) 0 1) else Blank
        , el 255 (mixCol (120, 96, 116) (lampCol o) (lamp o)) hx (hy - 0.23) 0.055 0.055, bx dk (hx - hw - 0.025) (hy - 0.05) 0.05 0.1, bx dk (hx + hw - 0.025) (hy - 0.05) 0.05 0.1
        , roundA 255 skin (0.09 * s) ((hx - hw) * s) ((hy - 0.155) * s) (hw * 2 * s) (0.31 * s) ]
      else [ el 255 (mixCol c ink 0.62) hx (hy - 0.02) (hw * 2.16) 0.37, el 255 skin (hx + tn * 0.012) (hy + 0.022) (hw * 1.9) 0.305 ])
  ++ concat [ eye (fx + k * 0.075 * (1 - 0.18 * abs tn)) (fy - 0.012) | k <- [-1, 1] ]
  ++ (if bot o then [ bx (mixCol (190, 196, 190) mintd (tk * (1 - abs (i2d k) * 0.2))) (fx + i2f k * 0.024 - 0.008) (fy + 0.07 - t * 0.014 * q) 0.016 (0.024 + t * 0.028 * q) | k <- [-2 .. 2 :: Int], let q = 2 - abs (i2f k) ]
      else [ el 255 rosed fx (fy + 0.092) 0.06 (0.014 + 0.05 * t), el 90 rose (fx - 0.115) (fy + 0.06) 0.05 0.034, el 90 rose (fx + 0.115) (fy + 0.06) 0.05 0.034 ])
  ++ [ arm i | (i, True) <- front ]))
  where
    c = suit o
    dk = mixCol c ink 0.45
    skin = if bot o then (234, 240, 232) else (250, 226, 178)
    tn = d2f (clampv (turn o) (-1) 1)
    nd = d2f (clampv (nod o) (-1) 1)
    tk = clampv (talk o) 0 1
    t = d2f tk
    hw = 0.19
    hy = -0.77 + nd * 0.02
    hx = tn * 0.025
    (fx, fy) = (hx + tn * 0.075, hy + nd * 0.045)
    -- 高さを 1 とした長さで書けるように、s 倍して描く
    el a q px py w h = ell a q (px * s) (py * s) (w * s) (h * s)
    bx q px py w h = boxA 255 q (px * s) (py * s) (w * s) (h * s)
    pg q ps = polyA 255 q [ (px * s, py * s) | (px, py) <- ps ]
    bar q wt x1 y1 x2 y2 = Color (col q) (thickLine (wt * s) (x1 * s, y1 * s) (x2 * s, y2 * s))
    softDot' px py r q a = softDot (px * s) (py * s) (r * s) q a
    front = [ (i, sin (fst a) + sin (snd a) < 0.9) | (i, a) <- [(False, armL o), (True, armR o)], not (noArms o) ]   -- 上げた手は、体より手前に描く
    arm i =
      let a = if i then armR o else armL o
          sx = if i then 0.1 else -0.1
          ((ex, ey), (px, py)) = limbEnd sx (-0.52) a 0.17
          ca = d2f (cos (snd a))
          sa = d2f (sin (snd a))
      in Pictures ([ bar dk 0.052 sx (-0.52) ex ey, bar dk 0.052 ex ey px py, el 255 dk sx (-0.52) 0.052 0.052, el 255 dk ex ey 0.052 0.052, el 255 skin px py 0.085 0.085 ]
         ++ [ g | finger o == (if i then HandR else HandL), g <- [bar skin 0.026 px py (px + 0.085 * ca) (py + 0.085 * sa), el 255 skin (px + 0.085 * ca) (py + 0.085 * sa) 0.026 0.026] ])
    eye ex ey =
      let er = 0.052
          lx = d2f (clampv (fst (look o)) (-1) 1) * er * 0.5
          ly = d2f (clampv (snd (look o)) (-1) 1) * er * 0.5
          b = max 1 (s * 0.008) / s
          wh = (255, 255, 255)
      in [ el 255 dk ex ey (er * 2 + b) (er * 2.1 + b), el 255 wh ex ey (er * 2 - b) (er * 2.1 - b), el 255 ink (ex + lx) (ey + ly) (er * 1.05) (er * 1.05), el 255 wh (ex + lx - er * 0.18) (ey + ly - er * 0.2) (er * 0.3) (er * 0.3) ]

handAt :: Float -> Float -> Float -> Pup -> Bool -> (Float, Float)      -- 手の場所（True = 右の手）
handAt x y s o r = snd (limbEnd (x + (if r then 0.1 else -0.1) * s) (y - s * 0.52) (if r then armR o else armL o) (s * 0.17))
bubble :: Float -> Float -> Float -> Float -> RGB -> Int -> Picture        -- ふきだし（しっぽ：−1 左下、1 右下）
bubble x y w h c side = Pictures ([ roundA 255 c 12 x y w h ]
  ++ [ triA 255 c (x + w * 0.2) (y + h - 2) (x + w * 0.36) (y + h - 2) (x + w * 0.16) (y + h + 13) | side < 0 ]
  ++ [ triA 255 c (x + w * 0.64) (y + h - 2) (x + w * 0.8) (y + h - 2) (x + w * 0.84) (y + h + 13) | side > 0 ])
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
