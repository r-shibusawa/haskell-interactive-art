-- ============================================
-- 09 うなずき・あいづち 🔊 ─ 話を聞いているあいだの、小さな「うん」。いつ入れる？ 声が低くなった所や、短い間。入れすぎると、せかしているように聞こえる。
-- 聞き手の規則：話が 1 秒以上つづいたあとで、声の高さが下のほうに 0.12 秒とどまるか、黙って 0.25 秒たったら、「うん」。ただし、前の「うん」から決めた秒は休む。自分が話す番には、入れない。
-- 話す人の声は合成（句ごとに下がり、終わりで低くなる）。せかされると話が短くなるのは、この教材で決めた模型。音は短い合成音で、Q かクリックで鳴る。
-- ← → 休む秒　↑↓ 声の低さのしきい値　スペース：自分で「うん」　M でたらめに入れる　N 別の話　Q 音　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at, rose, arc, violet)
import qualified Art as A
import Art.Runtime (isTestMode)
import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (SomeException, try)
import Control.Monad (forM_, unless, when)
import Data.Bits (shiftR, xor, (.|.))
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (foldl', sort)
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32, Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

dtS, warmS, lowForS, quietS, delayS, ownS :: Double
dtS = 0.02                                    -- 1 歩の秒
warmS = 1                                     -- ★ 話しはじめて待つ秒
lowForS = 0.12                                -- ★ 低い声が続く秒
quietS = 0.25                                 -- ★ 黙る秒
delayS = 0.15                                 -- ★ 「うん」までの遅れ
ownS = 3                                      -- ★ 聞き手（ロボット）の番の秒

-- ---- 合成の話：0.02 秒ごとの声の高さ（0 低い〜1 高い、−1 = 黙っている）、ロボットの番か、句の終わりの時刻、ロボットの番の時刻
data Tale = Tale { pitch :: !(U.Vector Double), mine :: !(U.Vector Bool), good :: ![Double], own :: !(Double, Double), len :: !Double }

-- 句（1〜2.4 秒）と間。句の終わりの前 0.3 秒は低い声。9 句のあと、ロボットの番、そしてもう少し話す
story :: Int -> Tale
story s = Tale (U.concat [a, U.generate m (\i -> 0.5 + 0.2 * sin (i2d i * 0.12)), b]) (U.concat [U.replicate n False, U.replicate m True, U.replicate (U.length b) False]) (map endAt ga ++ map (endAt . (+ (n + m))) gb) (i2d n * dtS, i2d n * dtS + ownS) (i2d (n + m + U.length b) * dtS)
  where
    m = jsRound (ownS / dtS)
    n = U.length a
    endAt k = i2d k * dtS - 0.05
    ((a, ga), (b, gb)) = withSeed (s * 41 + 9) (do { p <- phrases (9 :: Int) 0 [] []; q <- phrases 4 0 [] []; pure (p, q) })
    phrases k at0 out ends
      | k <= 0 = pure (U.concat (reverse out), reverse ends)
      | otherwise = do
          l <- rndRange 1 2.4
          w <- rndRange 0 6
          dip <- fmap (< 0.8) rnd
          v <- mapM (voice l w dip) [0 .. jsRound (l / dtS) - 1]
          p <- fmap (\r -> jsRound (r / dtS)) (rndRange 0.12 0.6)
          let { u = U.fromList v; e = at0 + U.length u }
          phrases (k - 1) (e + p) (U.replicate p (-1) : u : out) (e : ends)
    voice l w dip i = do
      let t = i2d i * dtS
      z <- randn
      v <- if dip && l - t < 0.32 then fmap (\q -> 0.1 + 0.02 * q) randn else pure (0.72 - 0.34 * (t / l) + 0.1 * sin (t * 7 + w) + 0.02 * z)
      let !r = clampv v 0 1
      pure r

data Why = ByLow | ByPause | ByChance deriving Eq               -- 声が低い、間があいた、でたらめ
type Hums = [(Double, Why)]                   -- 「うん」の時刻と理由

listen :: Tale -> Double -> Double -> Int -> Hums     -- 規則で「うん」の時刻を決める（chaos > 0 なら、同じくらいの数をでたらめに）
listen tale rest low chaos
  | chaos > 0 = [ (t, ByChance) | t <- sort (withSeed (chaos * 7 + 1) (mapM (const pickT) kept)) ]
  | otherwise = kept
  where
    kept = filter (free . fst) (go 0 0 0 0 (-99) [])
    free t = t < len tale && not (t >= fst (own tale) && t < snd (own tale))
    pickT = do { t <- fmap (* len tale) rnd; if free t then pure t else pickT }
    n = U.length (pitch tale)
    go :: Int -> Double -> Double -> Double -> Double -> Hums -> Hums
    go i !tk !lw !qt !prev out
      | i >= n = reverse out
      | mine tale U.! i = go (i + 1) 0 0 0 prev out
      | tk' >= warmS && (a || b) && t + delayS - prev >= rest = go (i + 1) (min tk' warmS) 0 0 (t + delayS) ((t + delayS, if a then ByLow else ByPause) : out)
      | otherwise = go (i + 1) tk' lw' qt' prev out
      where
        t = i2d i * dtS
        v = pitch tale U.! i
        (tk', lw', qt') = if v >= 0 then (tk + dtS, if v < low then lw + dtS else 0, 0) else (tk, 0, qt + dtS)
        a = lw' >= lowForS - 1e-9
        b = qt' >= quietS - 1e-9

data Mark = Mark { mGood, mPer :: !Double, mN :: !Int }

judge :: Tale -> [Double] -> Mark             -- よい所（句の終わり）の 0.6 秒以内に入った割合と、1 分あたりの数
judge tale ts = Mark (if n > 0 then i2d (length (filter (\t -> any (\g -> t - g > -0.2 && t - g < 0.6) (good tale)) ts)) / i2d n else 0) (60 * i2d n / (len tale - (snd (own tale) - fst (own tale)))) n
  where n = length ts

rushOf :: Double -> Double                    -- せかされている感じ（模型：1 分に 32 回をこえると、急にふえる）
rushOf per = 1 / (1 + exp (negate (per - 32) / 5))

hum :: Tune                                   -- ★ 「うん」の音：高さの列（Hz）、秒、音量、波の形
hum = Tune [230, 250, 215, 200] 0.22 0.55 Triangle

tenTales :: [Tale]                            -- 平均をとるための 10 の話
tenTales = [ story (k + 50) | k <- [0 .. 9] ]

type Stat = (Double, Double, Double, Double)  -- 休む秒、1 分あたりの数、句の終わりに合う割合（規則、でたらめ）

statsOf :: Double -> [Stat]
statsOf low = [ (r, meanOf (map mPer a), meanOf (map mGood a), meanOf [ mGood (judge q (map fst (listen q r low k))) | (k, q) <- zip [1 ..] tenTales ]) | r <- [0.2, 0.4, 0.8, 1.2, 1.6, 2, 2.5, 3, 4], let a = [ judge q (map fst (listen q r low 0)) | q <- tenTales ] ]

data World = World { rest0, low0 :: !Double, seed :: !Int, chaos0 :: !Bool, tale0 :: !Tale, hums :: Hums, clock, nodAt :: !Double, yours :: ![Double], stats :: [Stat], com :: !Com }

start09 :: World
start09 = fresh (World 1.6 0.25 1 False (story 1) [] 0 (-9) [] [] com0)

fresh, again :: World -> World
fresh w = again w { tale0 = story (seed w), clock = 0, nodAt = -9, yours = [] }
again w = w { hums = listen (tale0 w) (rest0 w) (low0 w) (if chaos0 w then seed w else 0), stats = statsOf (low0 w) }

main :: IO ()
main = runSketch (sketch "120-09 Nods and backchannels" start09)
  { skBack = col velvd
  , skStart = \_ -> printSelfTest selfTest >> pure start09
  , skStep = \_ dt w -> let (w', n) = step (frameDt dt) w in w' `seq` (playTunes (com w') (replicate n hum) >> pure w')
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "backchannel" env (scene env w) >> pure w
      k -> let (w', on) = maybe (onKey k w) (const (if cOn (com w) then (w, False) else (w { com = toggleSound (com w) }, True))) (clickOf env ev)
           in wakeSound (com w) (com w') >> playTunes (com w') [ hum | on ] >> pure w' }

step :: Double -> World -> (World, Int)       -- 新しい世界と、このコマで鳴らす「うん」の数
step dt w0 = (if t > len (tale0 w1) + 1 then next else w1, n)
  where
    t = clock w0 + dt
    n = length [ () | (q, _) <- hums w0, q > clock w0, q <= t ]
    w1 = w0 { clock = t, nodAt = if n > 0 then t else nodAt w0 }
    next = if cAuto (com w1) then let s = seed w1 + 1 in fresh w1 { seed = s, rest0 = at' [1.6, 0.4, 3] (s `mod` 3) 1.6 } else fresh w1

onKey :: Btn -> World -> (World, Bool)        -- 新しい世界と、「うん」を鳴らすか
onKey k w = case k of
  Ch 'q' -> let c = toggleSound (com w) in (w { com = c }, cOn c)
  Ch 'a' -> (w { com = (com w) { cAuto = not (cAuto (com w)) } }, False)
  Ch 'r' -> (start09 { com = (com w) { cAuto = True } }, False)
  Spc -> (w { yours = take 60 (clock w : yours w), nodAt = clock w }, True)
  ArrR -> (again m { rest0 = clampv (r1 (rest0 w + 0.2)) 0.2 4 }, False)
  ArrL -> (again m { rest0 = clampv (r1 (rest0 w - 0.2)) 0.2 4 }, False)
  ArrU -> (again m { low0 = clampv (r2 (low0 w + 0.05)) 0 0.9 }, False)
  ArrD -> (again m { low0 = clampv (r2 (low0 w - 0.05)) 0 0.9 }, False)
  Ch 'm' -> (again m { chaos0 = not (chaos0 w) }, False)
  Ch 'n' -> (fresh m { seed = seed w + 1 }, False)
  _ -> (w, False)
  where m = w { com = (com w) { cAuto = False } }

-- ---- 画面
scene :: Env -> World -> Picture
scene env w = view env
  [ printBg env, hudTitle env "Nods and backchannels" "LEFT RIGHT resting time   UP DOWN low-voice level   SPACE your own \"un\"   M at random   N another talk   Q sound   A auto   R restart   S save"
  , stage (30, 84, wd, h1) w, track (30, 98 + h1, wd, hh - h1 - 14) w, board (wd + 46, 84, envW env - wd - 76, hh) w, soundBadge env (com w), autoBadge env (cAuto (com w)), drawSelfTest env ]
  where { wd = max 440 (envW env * 0.6); hh = envH env - 124; h1 = hh * 0.58 }

markNow :: World -> Mark
markNow st = judge (tale0 st) (map fst (hums st))

stage :: Box -> World -> Picture
stage (x, y, w, h) st = Pictures (
  [ theater x y w h
  , puppet (x + w * 0.28) fy s person0 { look = (0.8, if his then 0 else -0.2 + 0.2 * sin t), turn = 0.4, talk = if voiced then 0.3 + 0.7 * v * abs (sin (t * 16)) else 0, armR = if voiced then (0.7, -0.2 + 0.4 * v + 0.15 * sin (t * (5 + 6 * rushOf (mPer (markNow st))))) else (0.94, 1.39) }
  , puppet (x + w * 0.72) fy s robot0 { look = (-0.8, nd * 0.6), turn = -0.4, nod = nd, lamp = nd, talk = if his then abs (sin (t * 14)) else nd * 0.5 } ]
  ++ [ Pictures [ say "un" (x + w * 0.87) (y + h * 0.3 - 20 * d2f since) c 24 L, say "(mm-hm)" (x + w * 0.85) (y + h * 0.3 + 20 - 20 * d2f since) c 14 L ] | since < 0.8, let c = mixCol spot (90, 48, 92) (since / 0.8) ]
  ++ (if his then [ say "robot's turn to talk (no backchannel)" (x + w * 0.5) (y + 62) spot 15 C ]
      else [ linePA (160 * (1 - q)) 2.5 spot (arcPts (x + w * 0.4) (fy - s * 0.7) (40 + 110 * q) (40 + 110 * q) (-0.5) 0.5) | v >= 0, i <- [0 .. 4 :: Int], let q = d2f (fmod (t * 1.6 + i2d i / 5) 1) ])
  ++ [ say "speaker (synthetic)" (x + w * 0.28) (y + h - 8) kami 14 C, say "listening robot" (x + w * 0.72) (y + h - 8) kami 14 C ])
  where
    s = h * 0.74
    fy = y + h * 0.94
    t = clock st
    ps = pitch (tale0 st)
    i0 = clampI (floorI (t / dtS)) 0 (U.length ps - 1)
    v = fromMaybe (-1) (ps U.!? i0)
    his = fromMaybe False (mine (tale0 st) U.!? i0)
    voiced = not his && v >= 0
    since = t - nodAt st
    nd = if since < 0.5 then sin (pi * since / 0.5) else 0

track :: Box -> World -> Picture              -- 声の高さの帯（いまの前後）
track (x, y, w, h) st = Pictures (
  [ sheet x y w h "Pitch"
  , clipBox xx (gy g - 12) ww (gh g + 44) 6 (
      [ boxA 255 panelc xx (gy g) ww (gh g), boxA 255 (224, 244, 234) xx (gY g (low0 st)) ww (gy g + gh g - gY g (low0 st)), boxA 255 (236, 222, 236) (ux (fst o)) (gy g) (ux (snd o) - ux (fst o)) (gh g) ]
      ++ [ boxA 110 spot (ux (q - 0.2)) (gy g) (ww * 0.8 / 8) (gh g) | q <- good tale, q > t0 - 1, q < t0 + 9 ]
      ++ map (lineP 3 plum) (pieces [] [ i | i <- [max 0 (floorI (t0 / dtS)) .. floorI ((t0 + 8) / dtS)] ])
      ++ [ triA 255 (case why of { ByLow -> mintd; ByPause -> sora; ByChance -> rosed }) (ux t) (gy g + gh g + 2) (ux t - 7) (gy g + gh g + 15) (ux t + 7) (gy g + gh g + 15) | (t, why) <- hums st, t > t0 - 1, t < t0 + 8 ]
      ++ [ dotA 255 ink (ux t) (gy g + gh g + 23) 9 | t <- yours st, t > t0 - 1 ])
  , if fst o > t0 && fst o < t0 + 6.8 then say "robot's turn" (ux (fst o) + 8) (gy g + 20) plum 14 L else Blank
  , seg 255 1.5 ink (ux (clock st)) (gy g - 6) (ux (clock st)) (gy g + gh g + 4)
  , say "yellow: phrase end   mint: low voice   blue: pause   dot: yours" (x + w - 16) (y + 25) dimc 14 R, say "now" (ux (clock st)) (y + h - 8) ink 14 C ])
  where
    tale = tale0 st
    o = own tale
    xx = x + 16
    ww = w - 32
    t0 = clock st - 5.5
    g = G xx (y + 40) ww (h - 92) 0 8 0 1
    ux t = xx + ww * d2f ((t - t0) / 8)
    -- 声の出ている所だけを、ひとつながりの線に
    pieces acc is = case is of
      [] -> [ acc | not (null acc) ]
      (i : r) -> case (pitch tale U.!? i, mine tale U.!? i) of
        (Just v, Just False) | v >= 0 -> pieces ((ux (i2d i * dtS), gY g v) : acc) r
        _ -> [ acc | not (null acc) ] ++ pieces [] r

board :: Box -> World -> Picture
board (x, y, w, h) st = Pictures (
  [ sheet x y w h (if chaos0 st then "Random \"un\" (same number)" else "\"Un\" by the rule"), say "per minute" xx (y + 56) dimc 14 L, say (fmtN (mPer r) 0) rx (y + 57) ink 17 R, say "at the end of a phrase" xx (y + 84) dimc 14 L, say (pc (mGood r)) rx (y + 85) mintd 17 R, hbar xx (y + 94) (w - 32) 9 (mGood r) mintd
  , say "feels rushed (model)" xx (y + 128) dimc 14 L, say (pc (rushOf (mPer r))) rx (y + 129) rosed 17 R, hbar xx (y + 138) (w - 32) 9 (rushOf (mPer r)) rose, say ("rest " ++ fmtN (rest0 st) 1 ++ " s   low level " ++ fmtN (low0 st) 2) xx (y + 172) ink 14 L
  , plotAxes a "resting time (s)" "number per minute (mean of 10 talks)" [0, 1, 2, 3, 4] [0, 30, 60], boxA 255 (250, 220, 212) (gx a) (gy a) (gw a) (gY a 32 - gy a), say "feels rushed" (gx a + gw a - 8) (gy a + 18) rosed 14 R, drawCurve a plum 3 [ (p, q) | (p, q, _, _) <- stats st ]
  , plotAxes b "resting time (s)" "share at the end of a phrase" [0, 1, 2, 3, 4] [0, 0.5, 1], drawCurve b mintd 3 [ (p, q) | (p, _, q, _) <- stats st ], drawCurve b rose 3 [ (p, q) | (p, _, _, q) <- stats st ]
  , say "rule" (gx b + 10) (gY b (maybe 1 (\(_, _, q, _) -> q) (listToMaybe (stats st))) + 20) mintd 14 L, say "random" (gx b + 10) (gy b + gh b - 8) rosed 14 L ]
  ++ [ seg 255 1.5 spotd (gX g (rest0 st)) (gy g) (gX g (rest0 st)) (gy g + gh g) | g <- [a, b] ]
  ++ [ sayFit (if null (yours st) then "Press SPACE to add your own \"un\"" else "yours: " ++ show (mN m) ++ ", at phrase ends " ++ pc (mGood m)) xx y2 ink 14 L (w - 30), sayBox "How often and where to say \"un\" differs by person, language and scene." xx (y2 + 21) (w - 26) dimc ])
  where
    r = markNow st
    m = judge (tale0 st) (yours st)
    xx = x + 16
    rx = x + w - 16
    gh' = (h - 380) / 2
    a = G (xx + 34) (y + 206) (w - 66) gh' 0 4 0 60
    b = G (xx + 34) (y + 206 + gh' + 66) (w - 66) gh' 0 4 0 1
    y2 = gy b + gh b + 54

-- ---------- やってみよう ----------
-- 1. ← で休む秒を 0.2 にすると、1 分に何回？　話す人の手の動きは、どう変わる？
-- 2. ↑ で「低さのしきい値」（low level）を 0.6 にすると、どんな所に「うん」が入る？
-- 3. M ででたらめに入れると、数は同じなのに、何がちがって聞こえる？（Q で音を入れて）
-- 4. ★ hum の高さの列を変えて、「へえ」や「ふうん」に聞こえる音を作ろう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("「うん」の数は、話の長さ ÷ 休む秒 + 1 をこえない", and [ length a <= floorI (len q / r) + 1 | (q, runs, _) <- cases, (r, a) <- runs ])
  , ("ロボットの話す番には、1 度も入らない", and [ not (inOwn q t) | (q, runs, _) <- cases, (_, a) <- runs, t <- a ])
  , ("前の「うん」から、休む秒より早くは入らない", and [ u - t >= r - 1e-9 | (_, runs, _) <- cases, (r, a) <- runs, (t, u) <- zip a (drop 1 a) ])
  , ("でたらめの「うん」は、同じ数で、話す番にも入らない", and [ length (snd (at' runs 1 (0, []))) == length c && not (any (inOwn q) c) | (q, runs, c) <- cases ])
  , ("規則のほうが、でたらめより、句の終わりに合う", meanOf [ mGood (judge q (snd (at' runs 1 (0, [])))) | (q, runs, _) <- cases ] > meanOf [ mGood (judge q c) | (q, _, c) <- cases ] + 0.25)
  , ("休む秒を長くすると、数はふえない", let p j = meanOf [ i2d (length (snd (at' runs j (0, [])))) | (_, runs, _) <- cases ] in p 0 >= p 1 && p 1 > p 2)
  , ("作った話の声の高さは 0〜1、間は −1 だけ", and [ U.all (\v -> v == -1 || (v >= 0 && v <= 1)) (pitch q) | (q, _, _) <- cases ])
  , ("声が下がらず、間もない話には、1 度も入らない", null (listen (Tale (U.replicate 1000 0.7) (U.replicate 1000 False) [] (90, 91) 20) 0.5 0.25 0)) ]
  where
    inOwn q t = t >= fst (own q) && t < snd (own q)
    cases = [ (q, [ (r, map fst (listen q r 0.25 0)) | r <- [0.3, 1.5, 3] ], map fst (listen q 1.5 0.25 k)) | k <- [1 .. 24], let q = story k ]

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
