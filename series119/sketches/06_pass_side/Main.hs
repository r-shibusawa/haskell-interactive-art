-- ============================================
-- 06 すれちがいの作法 ─ 廊下で、向こうから人が来る。左か右か。2 人が「自分から見て同じ側」によければ通れる。ちがう側なら、鏡のように向きあってしまう。
-- 早めに、はっきり片側へ寄ると、相手は迷わずに決められる。ぎりぎりまでまっすぐだと、相手は当てずっぽうになる。
-- 相手の読み方（横の位置を、ゆらぎつきで何度も見て、ならした見積もりがはっきりしたら動く）は、この教材で決めた模型。
-- どちら側が作法かは、場所や決まりでちがう。右でも左でも、そろっていればつり合う（調整ゲーム）。
-- ← → 寄り始める距離　↑↓ 寄る幅　Z X 右どうしの得　N もう 1 人　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl')
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

eyeWob, sure, meetD, clearD :: Double
eyeWob = 0.25                                 -- ★ 1 回見るときのゆらぎ（m）と、「こちらへ寄っている」と決める見積もりの大きさ（m）
sure = 0.2
meetD = 12                                    -- はじめの間（m）と、通るのに要る横の間（m）
clearD = 0.6

-- ---- すれちがい：ロボットは自分の右へ寄る（画面では下）。人は見て、同じく自分の右（画面では上）へ寄りたい
data Pass = Pass { xr, yr, xp, yp, est, lookT :: !Double, side :: !Int, decided :: !Double, done :: !(Maybe Bool), pT :: !Double, rng :: !Rng, see :: [(Double, Double)] }

startPass :: Int -> Pass
startPass seed = Pass 0 0 meetD 0 0 0 0 0 Nothing 0 (rngOf (seed * 7919 + 13)) []

stepPass :: Double -> Double -> Double -> Pass -> Pass         -- 0.8 m/秒 のロボットと、1.2 m/秒 の人。固定 0.05 秒
stepPass dt begin lean s0
  | isJust (done s0) = s0
  | otherwise = s2 { yp = yp', done = if gap <= 0.7 then Just (yr s2 - yp' >= clearD - 1e-9) else Nothing }     -- y は下が正。人が上（−）なら、横の間があく
  where
    gap = xp s1 - xr s1
    s1 = s0 { pT = pT s0 + dt, xr = xr s0 + 0.8 * dt, xp = xp s0 - 1.2 * dt, lookT = lookT s0 - dt }
    y1 = if gap <= begin then min lean (yr s1 + 0.4 * dt) else yr s1
    s2 | lookT s1 <= 1e-9 && side s1 == 0 && gap > 0 =
           let { (z, st) = runRand randn (rng s1); y = y1 + eyeWob * z; g = est s1 + 0.15 * (y - est s1); now = abs g > sure || gap < 2.2 }      -- 見た位置をならす。2.2 m まで来たら、そのときの符号で決めるしかない
           in s1 { yr = y1, lookT = 0.1, rng = st, see = take 26 ((xr s1, y) : see s1), est = g, side = if now then (if g >= 0 then 1 else -1) else 0, decided = if now then gap else 0 }
       | otherwise = s1 { yr = y1 }
    yp' = if side s2 /= 0 then yp s2 + clampv (-0.35 * i2d (side s2) - yp s2) (-0.5 * dt) (0.5 * dt) else yp s2

rate :: Double -> Double -> Int -> (Double, Double)            -- n 回の、通れた割合と、決めた距離の平均
rate begin lean n = (sumOf (map fst rs) / i2d n, sumOf (map snd rs) / i2d n)
  where
    rs = [ run (startPass (1000 + k)) | k <- [0 .. n - 1] ]
    run s = case done s of { Just ok -> (if ok then 1 else 0, decided s); _ -> let !s' = stepPass 0.05 begin lean s in run s' }

-- ---- 調整ゲーム：(右右, 右左, 左右, 左左) = [自分][相手] の得。相手を変えずに自分だけ変えて得をしないなら、つり合い。2 人は同じ得の表
type Game = (Double, Double, Double, Double)

pay :: Game -> Int -> Int -> Double
pay (a, b, c, d) i j = if i == 0 then (if j == 0 then a else b) else (if j == 0 then c else d)

pureEq :: Game -> [(Int, Int)]
pureEq m = [ (i, j) | i <- [0, 1], j <- [0, 1], pay m i j >= pay m (1 - i) j, pay m j i >= pay m (1 - j) i ]

mixEq :: Game -> Maybe Double                 -- 右を選ぶ割合 p が、どちらを選んでも同じ得になる点
mixEq (a, b, c, d) = if p > 0 && p < 1 then Just p else Nothing where { u = a - c; v = d - b; p = v / (u + v) }

share :: Game -> Double -> Double -> [Double] -- 得の多い側がふえる（ルンゲ・クッタ法、きざみ 0.05）
share (ma, mb, mc, md) t p0 = take (jsRound (t / h) + 1) (iterate one p0)
  where
    h = 0.05
    f q = q * (1 - q) * (q * (ma - mc) - (1 - q) * (md - mb))
    one p = let { a = f p; b = f (p + h * a / 2); c = f (p + h * b / 2); d = f (p + h * c); !r = p + h / 6 * (a + 2 * b + 2 * c + d) } in r

data World = World { begin, lean, gain :: !Double, pass :: !Pass, curve :: [(Double, Double, Double)], seedN, wins, oops :: !Int, wait :: !Double, held :: !Int, auto :: !Bool }

start06 :: World                              -- curve：寄り始める距離ごとの（距離、通れた割合、決めた距離）。1 コマに 1 点ずつふやす
start06 = World 7 0.35 1 (startPass 1) [] 1 0 0 0 0 True

fresh :: World -> World
fresh w = w { pass = startPass (seedN w), wait = 0 }

gameOf :: World -> Game
gameOf w = (gain w, 0, 0, 1)

main :: IO ()
main = runSketch (sketch "119-06 Manners of passing" start06)
  { skBack = col conc
  , skStart = \_ -> printSelfTest selfTest >> pure start06
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "pass-side" env (scene env w) >> pure w
      k -> pure (onEvent env ev k w) }

step :: Double -> World -> World
step dt w0 = grow w2
  where
    go = stepPass (min dt 0.05 / 1.4) (begin w0) (lean w0)
    !s = go (go (pass w0))
    w1 = w0 { pass = s }
    w2 = case done s of
      Nothing -> w1
      Just ok -> let w3 = (if wait w1 == 0 then (if ok then w1 { wins = wins w1 + 1 } else w1 { oops = oops w1 + 1 }) else w1) { wait = wait w1 + dt }
                 in if wait w3 <= 1.5 then w3 else fresh w3 { seedN = seedN w3 + 1, begin = if auto w3 then at' [7, 2.5, 4, 1.5] (seedN w3 `mod` 4) 7 else begin w3 }
    grow w | length (curve w) < 15 = let { d = 1 + i2d (length (curve w)) * 0.5; (!a, !b) = rate d (lean w) 160 } in w { curve = curve w ++ [(d, a, b)] }
           | otherwise = w

setLean :: Double -> World -> World
setLean v w = if v == lean w then w else w { lean = v, curve = [] }

cols3 :: Env -> (Float, Float, Float, Float)  -- 下の 3 枚の板の、上、高さ、幅、上の絵の高さ
cols3 env = (y2, envH env - 44 - y2, (envW env - 88) / 3, h1) where { h1 = (envH env - 130) * 0.42; y2 = 82 + h1 + 14 }

knobs :: Env -> [Knob]                        -- 寄り始める距離、寄る幅、右どうしの得
knobs env = [ Knob 50 (y + h - 66) (w - 40) 1 8, Knob 50 (y + h - 20) (w - 40) 0.25 0.5, Knob (64 + w) (y + h - 20) (w - 40) 0.2 3 ] where (y, h, w, _) = cols3 env

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w
  | Just p <- clickOf env ev = maybe w (\i -> drag p w { auto = False, held = i + 1 }) (knobAt (knobs env) p)
  | releaseOf ev = w { held = 0 }
  | motionOf ev = drag (mouseP env) w
  | otherwise = case k of
      Ch 'a' -> w { auto = not (auto w) }
      Ch 'r' -> start06
      ArrR -> fresh m { begin = min 8 (begin w + 0.5) }
      ArrL -> fresh m { begin = max 1 (begin w - 0.5) }
      ArrU -> fresh (setLean (min 0.5 (i2d (jsRound (lean w * 20 + 1)) / 20)) m)
      ArrD -> fresh (setLean (max 0.25 (i2d (jsRound (lean w * 20 - 1)) / 20)) m)
      Ch 'z' -> fresh m { gain = max 0.2 (gain w - 0.2) }
      Ch 'x' -> fresh m { gain = min 3 (gain w + 0.2) }
      Ch 'n' -> fresh m { seedN = seedN w + 1 }
      _ -> w
  where
    m = w { auto = False }
    drag p v = let val i = maybe 0 (`knobValue` p) (listToMaybe (drop i (knobs env))) in case held v of
      1 -> v { begin = val 0 }
      2 -> setLean (i2d (jsRound (val 1 * 20)) / 20) v
      3 -> v { gain = val 2 }
      _ -> v

scene :: Env -> World -> Picture
scene env w = view env
  [ asaBg env
  , hudTitle env "Manners of passing" "LEFT RIGHT distance to start moving aside   UP DOWN how far aside   Z X payoff of right-right   N next person   A auto   R restart   S save"
  , hallPic (30, 82, envW env - 60, h1) w, early env (30, y, w3, h) w, table env (44 + w3, y, w3, h) w, town (58 + 2 * w3, y, w3, h) w
  , note env "How people read others, and the payoffs, are a model. Manners differ by place and rules"
  , autoBadge env (auto w), drawSelfTest env ]
  where (y, h, w3, h1) = cols3 env

hallPic :: Box -> World -> Picture
hallPic b@(x, y, w, h) s = Pictures
  [ clipB b 10 (
      [ floorTiles b v, boxA 255 (176, 186, 190) x (my - 1.3 * k - 8) w 8, boxA 255 (176, 186, 190) x (my + 1.3 * k) w 8, dashSeg 255 2 linec x my (x + w) my ]
      ++ [ dotA 90 sora (mX v a) (mY v (clampv c (-1.2) 1.2)) 7 | (a, c) <- see p ]
      ++ [ boxA 40 orng (mX v (xr p)) (mY v (lean s - 0.3)) (mL v gap) (0.6 * k) | gap > 0 ]
      ++ [ robotLit v (xr p) (yr p) (if yr p < lean s && yr p > 0 then 0.4 else 0) 1 1, personTop v (xp p) (yp p) pi (fukuOf (seedN s)) (if isNothing (done p) then Just (pT p * 8) else Nothing) ])
  , if gap > 0.7 && side p == 0 then tagP (if abs (est p) < 0.08 then "which side?" else "moving " ++ (if est p > 0 then "down" else "up") ++ " on the screen?") sorad
    else if side p /= 0 && isNothing (done p) then tagP ("decided " ++ fmtN (decided p) 1 ++ " m before") ink else Blank
  , case done p of { Just ok -> sayTag b (if ok then "passed smoothly" else "oops, the same way") (x + w / 2) (y + 44) (if ok then okc else badc); _ -> Blank }
  , say ("passed " ++ show (wins s) ++ "   oops " ++ show (oops s)) (x + w - 16) (y + h - 12) ink 14 R
  , say "blue dots = sideways position of the robot, as the person saw it" (x + 16) (y + h - 12) dimc 14 L ]
  where
    p = pass s
    k = min (w / 13) (h / 3.4)
    my = y + h * 0.46
    v = View (f2d (x + w / 2 - 4.8 * k)) (f2d my) (f2d k)
    gap = xp p - xr p
    tagP t c = sayTag b t (mX v (xp p)) (mY v (yp p) - 0.34 * k) c

early :: Env -> Box -> World -> Picture
early env (x, y, w, h) s = Pictures (
  [ sheet x y w h "The earlier it moves aside, the better", plotAxes g "distance to start (m)" "" [0, 2 .. 8] [0, 0.5, 1]
  , drawCurve g leafd 3.5 [ (d, a) | (d, a, _) <- curve s ], drawCurve g sora 2 [ (d, b / 8) | (d, _, b) <- curve s ]
  , seg 255 2.5 orng (gX g (begin s)) (gy g) (gX g (begin s)) (gy g + gh g)
  , sayFit "green: passed   blue: decided at (/ 8 m)" (x + 16) (y + 45) dimc 14 L (w - 28) ]
  ++ [ drawKnob k (held s == i + 1) v nm t | (i, (k, (v, nm, t))) <- ixs (zip (knobs env) [(begin s, "distance to start moving aside", fmtN (begin s) 1 ++ " m"), (lean s, "how far aside", fmtN (lean s) 2 ++ " m")]) ])
  where g = G (x + 44) (y + 56) (w - 64) (h - 198) 0 8 0 1

table :: Env -> Box -> World -> Picture
table env (x, y, w, h) s = Pictures (
  [ sheet x y w h "Payoffs and balance", say "other: right" (x0 + q / 2) (y0 - 10) dimc 14 C, say "other: left" (x0 + q * 1.5) (y0 - 10) dimc 14 C ]
  ++ [ say (if i == 0 then "I: right" else "I: left") (x0 - 8) (y0 + q * (i2f i + 0.5) + 5) dimc 14 R | i <- [0, 1 :: Int] ]
  ++ concat [ [ roundA 255 (if e then (214, 234, 212) else (238, 238, 236)) 8 (x0 + i2f j * q + 1.5) (y0 + i2f i * q + 1.5) (q - 3) (q - 3), say (fmtN (pay m i j) 1) (x0 + (i2f j + 0.5) * q) (y0 + (i2f i + 0.5) * q + 7) (if e then okc else dimc) 20 C ] | i <- [0, 1], j <- [0, 1], let e = (i, j) `elem` pureEq m ]
  ++ [ sayFit "green = balance: changing alone loses" (x + 16) yy okc 14 L (w - 32)
     , sayBox ("Also: right with a share of " ++ maybe "-" (\p -> show (jsRound (p * 100)) ++ " %") (mixEq m) ++ ". A small shift flows away.") (x + 16) (yy + 21) (w - 32) dimc ]
  ++ [ drawKnob k (held s == 3) (gain s) "payoff of right-right (left-left is 1)" (fmtN (gain s) 1) | k <- drop 2 (knobs env) ])
  where { m = gameOf s; q = min ((w - 90) / 2) (min ((h - 190) / 2) 100); x0 = x + 82; y0 = y + 66; yy = y0 + 2 * q + 22 }

town :: Box -> World -> Picture
town (x, y, w, h) s = Pictures (
  [ sheet x y w h "Which manner will the town settle on?", plotAxes g "time" "share of people who go right" [0, 4 .. 16] [0, 0.5, 1] ]
  ++ [ drawCurve g (if last' c > 0.5 then orng else sora) 2 (zip [ i2d i * 0.05 | i <- [0 :: Int ..] ] c) | k <- [1 .. 9 :: Int], let c = share m 16 (i2d k / 10) ]
  ++ [ dashSeg 255 1.5 ink (gx g) (gY g p) (gx g + gw g) (gY g p) | Just p <- [mixEq m] ]
  ++ [ sayBox ("Model: people copy the side that passed. Above the dashed line (" ++ maybe "-" (`fmtN` 2) (mixEq m) ++ ") all go right, below it left.") (x + 16) (y + h - 62) (w - 32) dimc ])
  where { m = gameOf s; g = G (x + 44) (y + 52) (w - 64) (h - 170) 0 16 0 1 }

last' :: [Double] -> Double                   -- 最後の値（空なら 0）
last' = foldl' (\_ v -> v) 0

-- ---------- やってみよう ----------
-- 1. 寄り始める距離を 1.5 m と 7 m に。「おっと」の数をくらべよう
-- 2. 相手が「決めた」のは何 m 手前？ 寄る幅を大きくすると？
-- 3. X で右どうしの得をふやすと、点線はどちらへ動く？
-- 4. あなたの町のエスカレーターや廊下の作法は、だれがいつ決めた？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("そのままのつり合いは 2 つ：右どうしと左どうし", let e = pureEq (1, 0, 0, 1) in length e == 2 && all (uncurry (==)) e)
  , ("まぜて選ぶつり合いでは、右でも左でも同じ得（p = 左の得 ÷ 合計）", and [ maybe False (\p -> near (p * a + (1 - p) * b) (p * c + (1 - p) * d) 1e-12 && near p (d / (a + d)) 1e-12) (mixEq m) | m@(a, b, c, d) <- ms ])
  , ("どちらを選んでも左が得な表なら、つり合いは左どうしだけ", pureEq (1, 0, 2, 1) == [(1, 1)] && isNothing (mixEq (1, 0, 2, 1)))
  , ("町の割合は、点線の上なら右へ、下なら左へ、ちょうどなら動かない", and [ maybe False (\p -> last' (share m 40 (p + 0.05)) > 0.95 && last' (share m 40 (p - 0.05)) < 0.05 && near (last' (share m 10 p)) p 1e-9) (mixEq m) | m <- ms ])
  , ("早く寄るほど、通れる割合が高い", b1 < c1 && c1 < d1 + 0.02 && d1 > 0.9)
  , ("ぎりぎりまで寄らないと、相手は当てずっぽう（半分くらい）。もっとおそいと、横の間が足りない", b1 > 0.35 && b1 < 0.7 && a1 == 0)
  , ("早く寄ると、相手も早く決められる", d2 > b2 + 0.5)
  , ("同じ種なら同じ動き", let { f () = foldl' (\s _ -> stepPass 0.05 6 0.35 s) (startPass 5) [1 .. 90 :: Int]; (a, b) = (f (), f ()) } in yp a == yp b && est a == est b) ]
  where
    ms = [(1, 0, 0, 1), (2, 0, 0, 1), (0.4, 0, 0, 1)]
    [(a1, _), (b1, b2), (c1, _), (d1, d2)] = [ rate d 0.35 200 | d <- [1.5, 2.4, 3.6, 7] ]

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（朝の駅前：うすいコンクリート、洗った空、だいだいのロボット、街路樹）
type RGB = (Float, Float, Float)

conc, skyw, panelc, ink, dimc, linec, orng, ornd, leaf, leafd, sora, sorad, ume, umed, yama, okc, badc :: RGB
conc = (230, 230, 224)                        -- 広場の床
skyw = (196, 222, 240)                        -- 朝の空
panelc = (252, 252, 249)                      -- 白い板
ink = (38, 50, 66)                            -- 文字
dimc = (88, 98, 108)                          -- 小さい文字
linec = (207, 211, 208)
orng = (238, 110, 30)                         -- ロボットのだいだいと、文字用のこいだいだい
ornd = (178, 72, 8)
leaf = (92, 150, 90)
leafd = (48, 104, 58)
sora = (66, 128, 182)
sorad = (36, 92, 148)
ume = (198, 74, 112)
umed = (160, 40, 80)
yama = (230, 176, 50)
okc = (30, 108, 66)
badc = (180, 32, 40)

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

box, cardBox :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の、角のまるいパネル
box x y w h = Pictures [roundA 255 (244, 246, 244) 6 x y w h, Color (col linec) (poly (roundPts 6 x y w h))]
cardBox x y w h = panelR 14 x y w h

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

smooth01 :: Double -> Double                  -- なめらかに 0 → 1
smooth01 u0 = let u = clampv u0 0 1 in u * u * (3 - 2 * u)

-- 朝の広場：左上から空の色がうすくかかる（ふつうの大きさのときは 1 回だけ作って使いまわす）
asaBg :: Env -> Picture
asaBg env = if envW env == 1280 && envH env == 800 then asa1280 else asaOf (envW env) (envH env)

asa1280 :: Picture
asa1280 = asaOf 1280 800

asaOf :: Float -> Float -> Picture
asaOf w h = gradPoly 72 (0, 0) (w * 0.5, h * 0.8) (\t -> col (mixCol skyw conc t)) [(0, 0), (w, 0), (w, h), (0, h)]

-- 左上の見出し（駅の案内板のように）と、操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ dotA 255 orng 38 31 18, dotA 255 panelc 38 31 8, say t 56 39 ink 20 L, sayFit s 30 66 dimc 14 L (envW env - 60) ]

note :: Env -> String -> Picture              -- 左下の 1 行
note env s = sayFit s 30 (envH env - 14) dimc 14 L (envW env - 450)

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 222) (envH env - 14) (if on then ornd else dimc) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> Picture     -- 1 枚の白い板（最後は見出し）
sheet x y w h ttl = sheetW x y w h ttl (w - 28)

sheetW :: Float -> Float -> Float -> Float -> String -> Float -> Picture     -- 見出しの幅も決める
sheetW x y w h ttl tw = Pictures
  [ roundA 34 (60, 80, 100) 10 (x + 3) (y + 4) w h, roundA 255 panelc 10 x y w h
  , if null ttl then Blank else sayFit ttl (x + 16) (y + 25) ink 15 L tw ]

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

turnOf :: Double -> Double -> Double -> Maybe Int   -- 自動デモの番：per 秒ごとの切りかわりを、いまの dt 秒でまたいだら、次の番号
turnOf per clock dt = let r = floorI ((clock + dt) / per) in if r /= floorI (clock / per) then Just r else Nothing

r1, r2 :: Double -> Double                    -- 小数 1 桁、2 桁に丸める
r1 v = i2d (jsRound (v * 10)) / 10
r2 v = i2d (jsRound (v * 100)) / 100

pc :: Double -> Int -> String                 -- 割合をパーセントで
pc v d = fmtN (100 * v) d ++ " %"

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
-- ---- 横のつまみ。(kx, ky) = 線の左はし
data Knob = Knob { kx, ky, kw :: !Float, kLo, kHi :: !Double }

drawKnob :: Knob -> Bool -> Double -> String -> String -> Picture        -- つかんでいるか、値、名前、値の文字
drawKnob k hold v nm shown = Pictures
  [ sayFit nm (kx k) (ky k - 13) dimc 14 L (kw k - textW shown 14 - 8), say shown (kx k + kw k) (ky k - 13) ink 14 R
  , capSeg 255 5 linec (kx k) (ky k) (kx k + kw k) (ky k), capSeg 255 5 sora (kx k) (ky k) x (ky k), dotA 255 (if hold then orng else sora) x (ky k) 16 ]
  where x = kx k + kw k * d2f (clampv ((v - kLo k) / (kHi k - kLo k)) 0 1)

knobHit :: Knob -> (Float, Float) -> Bool
knobHit k (mx, my) = mx > kx k - 10 && mx < kx k + kw k + 10 && abs (my - ky k) < 12

knobValue :: Knob -> (Float, Float) -> Double
knobValue k (mx, _) = kLo k + (kHi k - kLo k) * clampv (f2d ((mx - kx k) / kw k)) 0 1

knobAt :: [Knob] -> (Float, Float) -> Maybe Int      -- つかんだつまみの番号
knobAt ks p = listToMaybe (reverse [ i | (i, k) <- ixs ks, knobHit k p ])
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
-- ---- 広場を上から見る：(oX, oY) = 広場の原点が画面のどこか、oK = 1 m が何ピクセルか
data View = View { oX, oY, oK :: !Double }

mX, mY :: View -> Double -> Float             -- 広場（m）→ 画面
mX v x = d2f (oX v + x * oK v)
mY v y = d2f (oY v + y * oK v)

unX, unY :: View -> Float -> Double           -- 画面 → 広場（m）
unX v sx = (f2d sx - oX v) / oK v
unY v sy = (f2d sy - oY v) / oK v

mL :: View -> Double -> Float                 -- 長さ（m）→ ピクセル
mL v r = d2f (r * oK v)

fitView :: Box -> Double -> Double -> View    -- 広さ wm × hm メートルを、窓にちょうど入れる
fitView (x, y, w, h) wm hm = View (f2d x + (f2d w - wm * k) / 2) (f2d y + (f2d h - hm * k) / 2) k
  where k = min (f2d w / wm) (f2d h / hm)

clipB :: Box -> Float -> [Picture] -> Picture -- 絵を、窓の中だけに
clipB (x, y, w, h) r = clipBox x y w h r

floorTiles :: Box -> View -> Picture          -- 1 m ごとの敷石
floorTiles = floorTilesC (238, 238, 232)

floorTilesC :: RGB -> Box -> View -> Picture
floorTilesC c (x, y, w, h) v = Pictures (
  boxA 255 c x y w h
  : [ ln [(p, y), (p, y + h)] | i <- [ceiling (unX v x) .. ceiling (unX v (x + w)) - 1 :: Int], let p = mX v (i2d i) ]
  ++ [ ln [(x, p), (x + w, p)] | j <- [ceiling (unY v y) .. ceiling (unY v (y + h)) - 1 :: Int], let p = mY v (i2d j) ])
  where ln = Color (colA 41 (120, 130, 135)) . Line

-- ---- 絵の道具：人・ロボット・木（上から見た形）。th = 向き（ラジアン）
fukuOf :: Int -> RGB                          -- 服の色（色に意味はない）
fukuOf i = at' [(92, 126, 160), (150, 120, 160), (196, 150, 96), (108, 150, 134), (172, 108, 104), (120, 128, 140), (206, 180, 110), (88, 110, 118)] (i `mod` 8) ink

dropShade :: View -> Double -> Double -> Double -> Picture     -- 朝の長い影
dropShade v x y r = Color (colA 43 (52, 76, 108)) (Polygon ([ (a + q * cos t, b + q * sin t) | k <- [0 .. 6 :: Int], let t = th + pi / 2 + pi * i2f k / 6 ] ++ [ (a + dx + q * cos t, b + dy + q * sin t) | k <- [0 .. 6 :: Int], let t = th - pi / 2 + pi * i2f k / 6 ]))
  where { a = mX v x; b = mY v y; q = mL v (r * 0.85); dx = mL v (r * 2.6); dy = mL v (r * 1.7); th = atan2 dy dx }

personTop :: View -> Double -> Double -> Double -> RGB -> Maybe Double -> Picture    -- 人：足・肩・頭。明るい三角が前。最後は歩みの位相
personTop v x y th c gait = Pictures [dropShade v x y 0.17, personBody v x y th c gait]

personBody :: View -> Double -> Double -> Double -> RGB -> Maybe Double -> Picture   -- 影なし
personBody v x y th c gait = turnAt (mX v x) (mY v y) th (
  concat [ [ell 255 foot q (-0.09 * k) (0.24 * k) (0.1 * k), ell 255 foot (-q) (0.09 * k) (0.24 * k) (0.1 * k)] | Just g <- [gait], let q = d2f (sin g) * 0.13 * k ]
  ++ [ ell 255 c 0 0 (0.27 * k) (0.5 * k), ell 255 (74, 62, 58) (0.01 * k) 0 (0.23 * k) (0.22 * k), polyA 255 (255, 240, 214) [(0.2 * k, 0), (0.09 * k, -0.06 * k), (0.09 * k, 0.06 * k)] ])
  where { k = d2f (oK v); foot = (70, 76, 86) }

robotTop :: View -> Double -> Double -> Double -> Picture      -- ロボット：まるい体と、前の 2 つの灯り
robotTop v x y th = robotLit v x y th 1 1

robotLit :: View -> Double -> Double -> Double -> Double -> Double -> Picture        -- 灯りの明るさ 0〜1 と、大きさの倍率つき
robotLit v x y th lit sz = Pictures [ dropShade v x y (0.24 * sz), turnAt (mX v x) (mY v y) th
  [ roundA 255 (60, 66, 76) (0.05 * k) (-0.14 * k) (-0.31 * k) (0.28 * k) (0.62 * k), dotA 255 orng 0 0 (0.56 * k), dotA 255 (255, 246, 232) (-0.03 * k) 0 (0.36 * k)
  , roundA 255 ink (0.05 * k) (0.06 * k) (-0.15 * k) (0.12 * k) (0.3 * k), dotA 255 eye (0.12 * k) (-0.075 * k) (0.07 * k), dotA 255 eye (0.12 * k) (0.075 * k) (0.07 * k) ] ]
  where { k = d2f (oK v * sz); eye = mixCol (120, 160, 170) (150, 240, 255) lit }

treeTop :: View -> Double -> Double -> Double -> Picture       -- 街路樹
treeTop v x y r = Pictures (dropShade v x y (r * 0.6)
  : [ ell 225 (mixCol leaf (if odd i then (150, 188, 110) else leafd) 0.35) (mX v (x + q * cos a)) (mY v (y + q * sin a)) (mL v (r * 1.05)) (mL v r)
    | i <- [0 .. 8 :: Int], let { a = i2d i * 2.4 + x * 3; q = r * (0.25 + 0.5 * jsRem (i2d i * 0.37 + y) 1) } ])

benchTop :: View -> Double -> Double -> Double -> Double -> Picture
benchTop v x y w h = Pictures [ roundA 40 (52, 76, 108) 4 (a + 5) (b + 4) p q, roundA 255 (188, 152, 108) 4 a b p q, if w > h then ln a (b + q / 2) (a + p) (b + q / 2) else ln (a + p / 2) b (a + p / 2) (b + q) ]
  where { a = mX v x; b = mY v y; p = mL v w; q = mL v h; ln = seg 255 1 (150, 116, 78) }

sayTag :: Box -> String -> Float -> Float -> RGB -> Picture    -- ふきだしの札。(x, y) = 下のまん中。窓からはみ出さないように寄せる
sayTag (bx, _, bw, _) s x y c = Pictures [ roundA 255 panelc 12 (cx - w / 2) (y - 30) w 24, polyA 255 panelc [(cx - 5, y - 7), (cx + 5, y - 7), (cx, y)], say s cx (y - 13) c 14 C ]
  where { w = textW s 14 + 18; cx = max (bx + w / 2 + 3) (min (bx + bw - w / 2 - 3) x) }

arrowTo :: Float -> Float -> Float -> Float -> RGB -> Float -> Float -> Picture      -- 矢印（太さ、先の大きさ）
arrowTo x1 y1 x2 y2 c wt s0
  | l < 1 = Blank
  | otherwise = Pictures [ seg 255 (max 1.3 wt) c x1 y1 (x2 - ux * s * 0.8) (y2 - uy * s * 0.8), polyA 255 c [(x2, y2), (x2 - ux * s - uy * s * 0.5, y2 - uy * s + ux * s * 0.5), (x2 - ux * s + uy * s * 0.5, y2 - uy * s - ux * s * 0.5)] ]
  where { l = sqrt ((x2 - x1) * (x2 - x1) + (y2 - y1) * (y2 - y1)); ux = (x2 - x1) / l; uy = (y2 - y1) / l; s = min s0 l }

dashRing :: Float -> Float -> RGB -> Float -> Float -> Float -> Picture              -- 点線の円（透明度、太さ、色、中心、直径）
dashRing a wt c x y d = dashArc a wt c x y d 0 (2 * pi)

dashArc :: Float -> Float -> RGB -> Float -> Float -> Float -> Double -> Double -> Picture
dashArc a wt c x y d t0 t1 = Pictures [ linePA a wt c [ (x + d / 2 * d2f (cos t), y + d / 2 * d2f (sin t)) | q <- [0, 0.27, 0.55 :: Double], let t = t0 + (i2d i + q) * h ] | i <- [0 .. n - 1] ]
  where { n = max 3 (min 90 (jsRound (f2d d / 2 * abs (t1 - t0) / 12))); h = (t1 - t0) / i2d n }
angDiff :: Double -> Double -> Double         -- 向きの差（−π〜π）
angDiff a b = if d > pi then d - 2 * pi else if d <= -pi then d + 2 * pi else d
  where d = jsRem (a - b) (2 * pi)

hyp :: Double -> Double -> Double             -- 直角三角形の、斜めの長さ
hyp x y = sqrt (x * x + y * y)

-- 割った余り。符号は割られる数にそろう（p5.js の % と同じ。C の fmod を使う）
foreign import ccall unsafe "math.h fmod" cFmod :: Double -> Double -> Double

jsRem :: Double -> Double -> Double
jsRem = cFmod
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
drawSelfTest env = say (selfTestLine selfTest) (envW env - 22) (envH env - 14) (if all snd selfTest then okc else badc) 14 R
