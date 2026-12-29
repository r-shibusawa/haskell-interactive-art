-- ============================================
-- 13 点が生きて見える ─ 2 つの点だけの動き。赤茶の点の「動きの規則」を変えると、追う・逃げる・ためらうように見える。
-- 指標を動きから計算する：反応 = 進む向きと相手の向きのそろい方（+1 まっすぐ相手へ、−1 反対へ、0 無関係）、
--   速さの変化 = 速さの標準偏差 ÷ 平均、向きの変え方 = 1 秒あたりの曲がり。生きもの度は、この教材で決めた模型。
-- 1 追う　2 逃げる　3 ためらう　4 でたらめ歩き　5 別の録画を再生（追う動きのまま、相手だけ別人）
-- マウス 押しているあいだ、青い点を動かす　N 新しい道　V 軌跡　A 自動　R 最初から　S 画面を保存（SVG）
-- （動きの規則は 1/60 秒ごとの更新。速度は「ねらいの速度」へ時定数 0.15 秒で近づく厳密な式）
-- ============================================
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl')
import qualified Data.Vector.Unboxed as U
import Data.Int (Int32)
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

ruleNames, shortRules :: [String]
ruleNames = ["chase", "run away", "hesitate", "random walk", "other recording"]
shortRules = ["chase", "flee", "hesitate", "random", "other rec."]

dT, speed, lag :: Double                      -- ★ 刻み [秒]、速さ [画面の高さ/秒]、速度の追いつきの時定数 [秒]
dT = 1 / 60
speed = 0.32
lag = 0.15

data Dot = Dot { pX, pY, vX, vY, pH :: !Double }     -- 場所、速度、向き

-- dA = 赤茶（規則で動く）、dB = 青（なめらかに歩き回る）、dG = 録画の中の相手（規則 5 だけで使う）。広さは 1.4 × 1
data Sim = Sim { sRule :: !Int, sRng :: !Word32, dA, dB, dG :: !Dot, sMood :: !Int, sLeft :: !Double }

data Rec = Rec { rX, rY, rVx, rVy, rBx, rBy :: !Double }        -- 動きの記録（1 刻みに 1 つ）

data Index = Index { iReact, iVary, iTurn, iLife :: !Double }

data World = World { wRule, wSeed :: !Int, wAuto, wTrail :: !Bool, wClock, wAcc :: !Double, wSim :: !Sim, wLog :: ![Rec], wLive :: !Index }   -- wLog は新しい順に 480 個（8 秒）

newSim :: Int -> Int -> Sim
newSim rule seed = Sim rule (fromIntegral (1300 + seed * 7)) (Dot 0.35 0.3 0 0 0.5) (Dot 0.95 0.65 0 0 2) (Dot 0.95 0.65 0 0 4) 0 0

start13 :: World
start13 = begin (World 0 1 True True 0 0 (newSim 0 1) [] (indexOf []))

begin :: World -> World
begin w = w { wSim = newSim (wRule w) (wSeed w), wLog = [], wAcc = 0, wLive = indexOf [] }

-- 向きを少しずつ変えて歩く。かべの近くでは、まん中へ向き直る。戻り値は、向きを変えた点と、ねらいの速度
wander :: Double -> Double -> Double -> Dot -> (Dot, P2)
wander sd sp z p = (p { pH = h }, (sp * cos h, sp * sin h))
  where
    h0 = pH p + sd * sqrt dT * z
    wall = pX p < 0.14 || pX p > 1.26 || pY p < 0.14 || pY p > 0.86
    d0 = atan2 (0.5 - pY p) (0.7 - pX p) - h0
    h = if wall then h0 + atan2 (sin d0) (cos d0) * min 1 (6 * dT) else h0

moveDot :: P2 -> Dot -> Dot                   -- 速度は、ねらいの速度へ指数関数で近づく
moveDot (tx, ty) p = p { vX = vx, vY = vy, pX = clampv (pX p + vx * dT) 0.03 1.37, pY = clampv (pY p + vy * dT) 0.03 0.97 }
  where k = 1 - exp (negate dT / lag)
        vx = vX p + (tx - vX p) * k
        vy = vY p + (ty - vY p) * k

stepSim :: Maybe P2 -> Sim -> (Sim, Rec)      -- 1/60 秒ぶん進める。hand があれば、青い点はマウスの場所へ
stepSim hand s = (Sim rule rng' a' b' g' mood left, Rec (pX a') (pY a') (vX a') (vY a') (pX b') (pY b'))
  where
    rule = sRule s
    ((zb, zg, za, u), rng') = runR ((,,,) <$> randn <*> randn <*> randn <*> rnd) (sRng s)
    (b1, vb0) = wander 1.6 (speed * 0.8) zb (dB s)
    (g1, vg) = wander 1.6 (speed * 0.8) zg (dG s)
    (a1, rw) = wander (if rule == 3 then 2.6 else 1.2) speed za (dA s)
    vb = case hand of
      Nothing -> vb0
      Just (hx, hy) -> let { x = hx - pX b1; y = hy - pY b1; l = hypot x y; q = min 1.1 (l * 5) } in if l > 0.005 then (x / l * q, y / l * q) else (0, 0)
    to = if rule == 4 then g1 else b1
    (dx, dy) = (pX to - pX a1, pY to - pY a1)
    d = max 1e-6 (hypot dx dy)
    (ex, ey) = (dx / d, dy / d)
    toward q = (ex * q, ey * q)
    v | rule == 0 || rule == 4 = toward (speed * clampv ((d - 0.05) / 0.08) 0 1)            -- 追う：相手へまっすぐ
      | rule == 1 = (fx / len * fq, fy / len * fq)                                         -- 逃げる：近いと速く反対へ
      | rule == 2 = toward (at' [0.9, 0, -0.55] mood 0 * speed)                            -- ためらう：近づく・止まる・少し下がる
      | otherwise = rw
    wx = if pX a1 < 0.2 then 1 else if pX a1 > 1.2 then -1 else 0
    wy = if pY a1 < 0.2 then 1 else if pY a1 > 0.8 then -1 else 0
    (fx, fy) = (1.1 * wx - ex, 1.1 * wy - ey)
    len = let l = hypot fx fy in if l == 0 then 1 else l
    fq = speed * (if d < 0.5 then 1.25 else 0.12)
    left1 = sLeft s - dT
    (mood, left)
      | rule /= 2 = (sMood s, sLeft s)
      | left1 > 0 = (sMood s, left1)
      | otherwise = (m, at' [0.9, 0.55, 0.45] m 0 * (0.7 + 0.6 * u))
      where m | d < 0.16 = 2
              | sMood s == 0 = 1
              | sMood s == 1 = if u < 0.4 then 2 else 0
              | otherwise = 1
    (a', b', g') = (moveDot v a1, moveDot vb b1, moveDot vg g1)

runSim :: Int -> Int -> Double -> [Rec]       -- 規則・種・秒数 → 動きの記録（古い順）
runSim rule seed sec = go (jsRound (sec / dT)) (newSim rule seed)
  where go :: Int -> Sim -> [Rec]
        go 0 _ = []
        go n s = let (s', r) = stepSim Nothing s in r : go (n - 1) s'

indexOf :: [Rec] -> Index                     -- 動きの記録だけから指標を計算（規則は知らない）
indexOf rs = Index react vary turn (100 * (0.7 * min 1 (abs react) + 0.3 * min 1 (vary / 0.8)))   -- 模型：反応 7 割 + 速さの変化 3 割
  where
    v r = hypot (rVx r) (rVy r)
    dist r = hypot (rBx r - rX r) (rBy r - rY r)
    ok r = v r > 0.03 && dist r > 1e-6
    react = meanOf [ (rVx r * (rBx r - rX r) + rVy r * (rBy r - rY r)) / (v r * dist r) | r <- rs, ok r ]
    sp = map v rs
    vary = if meanOf sp > 1e-6 then sqrt (varOf sp) / meanOf sp else 0
    bends = [ abs (atan2 (rVx p * rVy q - rVy p * rVx q) (rVx p * rVx q + rVy p * rVy q)) | (p, q) <- zip rs (drop 1 rs), ok q, v p > 0.03 ]
    turn = if null bends then 0 else sum' bends / (dT * i2d (length bends))

table13 :: [(Double, Double)]                 -- 規則ごとの反応と生きもの度（20 秒 × 3 回の平均）
table13 = [ (meanOf (map iReact v), meanOf (map iLife v)) | k <- [0 .. 4], let v = [ indexOf (runSim k (40 + s) 20) | s <- [1, 2, 3] ] ]

box13 :: Env -> G                             -- 動く広さ（横 0〜1.4、たて 0〜1。y は下向き）
box13 env = G 44 100 (h * 1.4) h 0 1.4 1 0
  where h = min (envH env - 190) (envW env * 0.6 / 1.4)

main :: IO ()
main = runSketch (sketch "106-13 Two dots, alive" start13)
  { skBack  = col paperC
  , skStart = \_ -> printSelfTest selfTest >> (sum' (map fst table13 ++ map snd table13) `seq` pure start13)
  , skStep  = \env dt w -> pure (step env dt w)
  , skDraw  = draw
  , skEvent = event }

step :: Env -> Float -> World -> World
step env dt w0 = w2 { wLog = forceList (take 480 (wLog w2)), wLive = if envFrame env `mod` 10 == 0 then indexOf (reverse (take 480 (wLog w2))) else wLive w2 }
  where
    b = box13 env
    (mx, my) = mousePos env
    hand = if envDown env && mx > gx b && mx < gx b + gw b && my > gy b && my < gy b + gh b then Just (f2d ((mx - gx b) / gh b), f2d ((my - gy b) / gh b)) else Nothing
    t = wClock w0 + secs dt
    w1 | not (wAuto w0) = w0
       | t > 9 = begin w0 { wClock = 0, wRule = (wRule w0 + 1) `mod` 5, wSeed = wSeed w0 + 1 }
       | otherwise = w0 { wClock = t }
    w2 = go w1 { wAcc = wAcc w1 + secs dt }
    go w | wAcc w < dT = w
         | otherwise = let (s, r) = stepSim hand (wSim w) in go w { wSim = s, wLog = r : wLog w, wAcc = wAcc w - dT }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Two dots, alive: chasing, fleeing, hesitating by motion alone"
      ("1-5: rule of the brown dot (" ++ at' ruleNames rule "" ++ ")   MOUSE held: move the blue dot   N: new path   V: trail   A: auto " ++ onOff (wAuto w) ++ "   R: restart   S: save")
  , Color (col sheetC) (rrect (gx b) (gy b) (gw b) (gh b) 12)
  , if wTrail w then Pictures [ Pictures [Color (colA (110 * t) ironC) (circleAt (gX b (rX r)) (gY b (rY r)) (4 + 9 * t)), Color (colA (90 * t) cobaltC) (circleAt (gX b (rBx r)) (gY b (rBy r)) (4 + 9 * t))]
                              | (i, r) <- zip [0 :: Int ..] trail, i `mod` 5 == 0, let t = i2f i / i2f (length trail) ] else Blank
  , dotAt b (col cobaltC) 30 (pX pb) (pY pb), dotAt b (col ironC) 30 (pX pa) (pY pa)
  , if hypot (vX pa) (vY pa) > 0.03 then Color (col ironC) (thickLine 2 (gX b (pX pa), gY b (pY pa)) (gX b (pX pa + vX pa * 0.22), gY b (pY pa + vY pa * 0.22))) else Blank
  , txt 14 inkC (gx b) (gy b + gh b + 28) "The dots have no eyes, no face. The 'feelings' are read into the motion by us"
  , if rule == 4 then txt 14 ironC (gx b) (gy b + gh b + 50) "Same rule as 'chase', but it chases another partner that you cannot see"
                 else txt 14 dimC (gx b) (gy b + gh b + 50) "The numbers use only the last 8 seconds of motion"
  -- 右：指標
  , Pictures [ Pictures [ txt 14 inkC x0 y nm, txtR 16 inkC (x0 + wd) y (fmtN v d), Color (col ruleC) (rrect x0 (y + 10) wd 12 6), Color (col c) (rectTL (x0 + wd * min p z) (y + 10) (max 3 (wd * abs (p - z))) 12)
                        , if z > 0 then Color (col dimC) (rectTL (x0 + wd / 2 - 1) (y + 6) 2 20) else Blank ]
             | (i, (nm, v, lo, hi, c, d)) <- zip [0 :: Int ..] rows, let { y = 122 + 56 * i2f i; p = d2f (clampv ((v - lo) / (hi - lo)) 0 1); z = if lo < 0 then 0.5 else 0 } ]
  , txt 14 inkC x0 372 "the 5 rules (mean of 3 x 20 s)"
  , plotAxes g "" "" [] [-1, 0, 1], txt 14 ironC (gx g) (gy g - 8) "reaction", txt 14 cobaltC (gx g + 88) (gy g - 8) "liveliness / 100"
  , Color (col dimC) (Line [(gx g, zero), (gx g + gw g, zero)])
  , Pictures [ Pictures [ Color (colA on ironC) (rectTL (gX g (i2d i) - cw * 0.34) (min zero a) (cw * 0.32) (max 2 (abs (a - zero)))), Color (colA on cobaltC) (rectTL (gX g (i2d i) + cw * 0.02) l (cw * 0.32) (max 2 (zero - l)))
                        , txtC 14 (if i == rule then inkC else dimC) (gX g (i2d i)) (gy g + gh g + (if odd i then 38 else 19)) nm ]
             | (i, (r, lf), nm) <- zip3 [0 ..] table13 shortRules, let { on = if i == rule then 255 else 120; a = gY g r; l = gY g (lf / 100) } ]
  , txt 14 dimC x0 (envH env - 76) "'other rec.' moves exactly like 'chase'."
  , txt 14 dimC x0 (envH env - 56) "Only the partner changed: reaction near 0"
  , drawSelfTest env selfTest ]
  where
    rule = wRule w
    b = box13 env
    trail = reverse (take 170 (wLog w))
    (pa, pb) = (dA (wSim w), dB (wSim w))
    x0 = gx b + gw b + 54
    wd = envW env - x0 - 40
    q = wLive w
    rows = [ ("reaction (heading vs partner)", iReact q, -1, 1, ironC, 2), ("speed change (SD / mean)", iVary q, 0, 1.6, amberC, 2)
           , ("turning [rad/s]", iTurn q, 0, 5, celadonC, 2), ("liveliness (our model, 0-100)", iLife q, 0, 100, cobaltC, 0) ]
    g = G (x0 + 30) 412 (wd - 32) (envH env - 372 - 40 - 142) (-0.6) 4.6 (-1.05) 1.05
    zero = gY g 0
    cw = gw g / 5.2

event :: Env -> Event -> World -> IO World
event env ev w
  | Just _ <- clickOf env ev = pure w { wAuto = False }
  | otherwise = case keyOf ev of
      Just (KC c) | c `elem` "12345" -> pure (begin w { wRule = fromEnum c - fromEnum '1', wClock = 0, wAuto = False })
      Just (KC 'n') -> pure (begin w { wSeed = wSeed w + 1 })
      Just (KC 'v') -> pure w { wTrail = not (wTrail w) }
      Just (KC 'a') -> pure w { wAuto = not (wAuto w), wClock = 0 }
      Just (KC 'r') -> pure start13
      Just (KC 's') -> saveSvg "animacy" env (draw env w) >> pure w
      _ -> pure w

-- ---------- やってみよう ----------
-- 1. 数字を見ないで 1〜4 を見くらべ、1 つずつ物語をつけてみよう。となりの人と同じ物語になった？
-- 2. マウスを押して青い点を動かそう。3（ためらう）は、近づくとどうする？
-- 3. 5 は、動きだけなら 1 と同じ規則。それでも「追っている」と見えない瞬間があるのはなぜ？
-- 4. ★ 規則 3 の 0.9・0.55・0.45（近づく・止まる・下がる時間）を変えて、「こわがり」「図太い」点を作ろう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("追う点は、相手のほうを向きつづける（6 回とも反応 0.8 以上）", every 0 (\e -> iReact e > 0.8))
  , ("逃げる点の反応は、6 回とも −0.3 以下", every 1 (\e -> iReact e < -0.3))
  , ("でたらめ歩きの反応は、平均で 0 に近い（±0.25）", abs (react 3) < 0.25)
  , ("生きもの度：追う点はいつも、でたらめ歩きのどの回よりも高い", minOf (map iLife (runs 0)) > maxOf (map iLife (runs 3)))
  , ("ためらう点は、追う点より速さの変化が大きい", minOf (map iVary (runs 2)) > maxOf (map iVary (runs 0)))
  , ("追う規則のままでも、相手が別人なら反応は半分以下になる", abs (react 4) < 0.5 * react 0)
  , ("同じ種なら同じ動き、点は画面から出ない", h 3 == h 3 && h 3 /= h 4 && and [ rX r >= 0.03 && rX r <= 1.37 && rY r >= 0.03 && rY r <= 0.97 | k <- [0 .. 4], r <- runSim k 9 20 ]) ]
  where
    table = [ [ indexOf (runSim k s 20) | s <- [1 .. 6] ] | k <- [0 .. 4] ]
    runs k = at' table k []
    every k f = length (runs k) == 6 && all f (runs k)
    react k = meanOf (map iReact (runs k))
    h s = intHash [ U.fromList [rX r, rY r, rVx r, rVy r, rBx r, rBy r] | r <- runSim 2 s 5 ]

-- ==================================================
-- ここから下は「印象の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（釉薬：灰白の地、鉄の茶色の文字、青磁とコバルト）
type Vec = U.Vector Double                    -- 数の列

type P2 = (Double, Double)                    -- 平面の点（負荷量なら、軸 1 と軸 2 の目もり）

type RGB = (Float, Float, Float)

paperC :: RGB
paperC = (238, 234, 224)                      -- 背景（灰白の釉薬）

sheetC :: RGB
sheetC = (249, 246, 239)                      -- うすい板

ruleC :: RGB
ruleC = (208, 200, 185)                       -- けい線

inkC :: RGB
inkC = (58, 42, 34)                           -- 文字（濃い鉄の茶色）

dimC :: RGB
dimC = (112, 97, 85)                          -- うすい文字

celadonC :: RGB
celadonC = (92, 142, 124)                     -- 青磁

cobaltC :: RGB
cobaltC = (40, 82, 150)                       -- コバルト

ironC :: RGB
ironC = (166, 88, 48)                         -- 鉄の茶色

amberC :: RGB
amberC = (196, 148, 62)                       -- 飴色

okC :: RGB
okC = (46, 118, 86)

badC :: RGB
badC = (190, 40, 40)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- はさむ（NaN なら a に戻す）
clampv :: Double -> Double -> Double -> Double
clampv v a b = if isNaN v then a else if v < a then a else if v > b then b else v

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

d2f :: Double -> Float                        -- 描くときの Float（NaN・∞ は 0）
d2f v = if isFin v then realToFrac v else 0

f2d :: Float -> Double
f2d = realToFrac

i2d :: Int -> Double
i2d = fromIntegral

i2f :: Int -> Float
i2f = fromIntegral

floorI :: Double -> Int
floorI v = floor (clampv v (-1e15) 1e15)

-- JavaScript の Math.round（.5 は大きいほうへ）
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

sum' :: [Double] -> Double                    -- 前から順に足す
sum' = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sum' xs / i2d (length xs)

meanV :: Vec -> Double
meanV v = if U.null v then 0 else U.sum v / i2d (U.length v)

maxOf, minOf :: [Double] -> Double            -- 最大と最小（空なら ∓∞）
maxOf = foldl' max (-1 / 0)
minOf = foldl' min (1 / 0)

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

-- リストの要素を全部、今すぐ計算する
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs

-- 数を書く（小数 d 桁。"−0.00" は "0.00" に）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "−" else "") ++ (if d > 0 then ip ++ "." ++ fp else ip)
  where
    n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer
    ds = show n
    padded = replicate (d + 1 - length ds) '0' ++ ds
    (ip, fp) = splitAt (length padded - d) padded

-- 有効数字 k 桁の整数 n と 10 の指数 e（|v| ≈ n × 10^(e − k + 1)）
digitsOf :: Int -> Double -> (Integer, Int)
digitsOf k v
  | n1 >= top = (n1 `div` 10, e1 + 1)
  | otherwise = (n1, e1)
  where
    a = toRational (abs v)
    top = 10 ^ k :: Integer
    pick e = (floor (a / (10 ^^ (e - k + 1)) + 1 / 2) :: Integer, e)
    e0 = floor (logBase 10 (abs v)) :: Int
    (n1, e1) = case pick e0 of
      (n, e) | n >= top -> pick (e + 1)
             | n < top `div` 10 -> pick (e - 1)
             | otherwise -> (n, e)

-- 有効数字 k 桁に丸めた数（JavaScript の +v.toPrecision(k)）
roundPrec :: Int -> Double -> Double
roundPrec k v
  | not (isFin v) || v == 0 = 0
  | otherwise = let (n, e) = digitsOf k v in signum v * fromRational (fromIntegral n * 10 ^^ (e - k + 1))

-- 目もりの数字（有効数字 3 桁、小数 2 桁まで。うしろの 0 は書かない）
tickN :: Double -> String
tickN v = if '.' `elem` s then dropEnd (== '.') (dropEnd (== '0') s) else s
  where s = fmtN (roundPrec 3 v) 2
        dropEnd p = reverse . dropWhile p . reverse

secs :: Float -> Double                       -- 1 フレームの長さ（長すぎるときは 0.05 秒で切る）
secs dt = clampv (realToFrac dt) 0 0.05

onOff :: Bool -> String
onOff b = if b then "on" else "off"

-- ---- 種つきの乱数（mulberry32。同じ種なら毎回同じ列 → 同じ結果をくり返せる。p5.js 版と同じ列）
-- 状態は 32 ビットの数で、1 回引くごとに決まった数 rngStep だけ進む。だから k 回先の値へ直接とべる
rngStep :: Word32
rngStep = 0x6d2b79f5

uniAt :: Word32 -> Int -> Double              -- 状態 s から k 番目（0 から数える）の 0〜1 の一様乱数
uniAt s k =
  let a = s + rngStep * fromIntegral (k + 1)
      t1 = (a `xor` (a `shiftR` 15)) * (a .|. 1)
      t2 = t1 `xor` (t1 + (t1 `xor` (t1 `shiftR` 7)) * (t1 .|. 61))
  in fromIntegral (t2 `xor` (t2 `shiftR` 14)) / 4294967296

-- 状態 s から k 番目の標準正規乱数（ボックス–ミュラー法。1 つに一様乱数を 2 つ使う）
gaussAt :: Word32 -> Int -> Double
gaussAt s k = sqrt (-2 * log (1 - uniAt s (2 * k))) * cos (2 * pi * uniAt s (2 * k + 1))

-- 乱数を順に引く計算（p5.js 版で rnd() を呼ぶ順をそのまま書ける）
newtype R a = R { runR :: Word32 -> (a, Word32) }

instance Functor R where
  fmap f (R g) = R (\s -> case g s of (a, !s') -> (f a, s'))

instance Applicative R where
  pure a = R (\s -> (a, s))
  R f <*> R g = R (\s -> case f s of (h, !s1) -> case g s1 of (a, !s2) -> (h a, s2))

instance Monad R where
  R g >>= k = R (\s -> case g s of (a, !s1) -> runR (k a) s1)

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\s -> (uniAt s 0, s + rngStep))

randn :: R Double                             -- 標準正規乱数
randn = R (\s -> (gaussAt s 0, s + 2 * rngStep))

-- ---- 統計の小さな道具
varV :: Vec -> Double                         -- 分散（個数で割る）
varV a = let m = meanV a in if U.null a then 0 else U.foldl' (\s v -> s + (v - m) * (v - m)) 0 a / i2d (U.length a)

varOf :: [Double] -> Double
varOf = varV . U.fromList

-- ---- 値を 1e-6 に丸めた整数の列のハッシュ（FNV-1a 32 ビット）。同じ中身なら同じ数
intHash :: [Vec] -> Word32
intHash = foldl' (U.foldl' byte4) 0x811c9dc5
  where byte4 h v = let q = fromIntegral (fromIntegral (jsRound (v * 1e6)) :: Int32) :: Word32
                    in foldl' (\g k -> (g `xor` ((q `shiftR` (8 * k)) .&. 255)) * 16777619) h [0 .. 3]

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

unitPos :: Double -> Double -> Double -> Float
unitPos v a b = d2f (clampv ((v - a) / (b - a)) (-0.02) 1.02)

gX, gY :: G -> Double -> Float
gX g v = gx g + unitPos v (gx0 g) (gx1 g) * gw g
gY g v = gy g + gh g - unitPos v (gy0 g) (gy1 g) * gh g

-- カード・題（左上）・横軸の名前（右下）・目もりの数字
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g ttl xl xt yt = Pictures
  [ sheetBox (gx g) (gy g) (gw g) (gh g)
  , Pictures [ txtC 14 dimC (gX g v) (gy g + gh g + 19) (tickN v) | v <- xt ]
  , Pictures [ txtR 14 dimC (gx g - 6) (gY g v + 5) (tickN v) | v <- yt ]
  , txt 14 inkC (gx g) (gy g - 10) ttl
  , txtR 14 dimC (gx g + gw g) (gy g + gh g + 38) xl ]

-- 値 (vx, vy) の位置に直径 d の点
dotAt :: G -> Color -> Float -> Double -> Double -> Picture
dotAt g c d vx vy = Color c (circleAt (gX g vx) (gY g vy) d)

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env ps = Translate (negate (envW env) / 2) (envH env / 2) (Scale 1 (-1) (Pictures (Color (col paperC) (rectTL 0 0 (envW env) (envH env)) : ps)))

-- 押されたキー（文字は小文字にそろえる。スペースは ' '）
data K = KC Char | KU | KD | KL | KR deriving Eq

keyOf :: Event -> Maybe K
keyOf ev = case ev of
  EventKey (Char c) Down _ _ -> Just (KC (if c >= 'A' && c <= 'Z' then toEnum (fromEnum c + 32) else c))
  EventKey (SpecialKey k) Down _ _ -> case k of
    KeySpace -> Just (KC ' ')
    KeyUp -> Just KU
    KeyDown -> Just KD
    KeyLeft -> Just KL
    KeyRight -> Just KR
    _ -> Nothing
  _ -> Nothing

-- 左クリックの位置（p5.js の mouseX, mouseY）
clickOf :: Env -> Event -> Maybe (Float, Float)
clickOf env ev = case ev of
  EventKey (MouseButton LeftButton) Down _ (mx, my) -> Just (mx + envW env / 2, envH env / 2 - my)
  _ -> Nothing

mousePos :: Env -> (Float, Float)             -- p5.js の mouseX, mouseY
mousePos env = let (mx, my) = envMouse env in (mx + envW env / 2, envH env / 2 - my)

-- 画面の文字は ASCII だけ
asciiText :: String -> String
asciiText = concatMap (\c -> case c of { '∞' -> "inf"; '−' -> "-"; _ -> [c] })

-- 大きさ sz・色 c の文字。(x, y) は文字の下の線の左はし・まん中・右はし
txt, txtC, txtR :: Float -> RGB -> Float -> Float -> String -> Picture
txt sz c x y s = Translate x y (Scale 1 (-1) (label 0 0 sz (col c) (asciiText s)))
txtC sz c x y s = txt sz c (x - textW s sz / 2) y s
txtR sz c x y s = txt sz c (x - textW s sz) y s

textW :: String -> Float -> Float             -- 文字の幅（だいたい）
textW s size = i2f (length (asciiText s)) * size * 0.72

-- 左上の見出しと操作の説明（3 つの空白で区切った項目ごとに折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (Pictures [ txt 20 inkC (32 + d) 40 t | d <- [0, 0.7] ] : [ txt 14 dimC 32 (64 + 20 * i2f i) l | (i, l) <- zip [0 ..] (go "" (items s)) ])
  where
    items q = case q of
      "" -> []
      _ -> let (a, rest) = cut q in a : items rest
    cut q = case q of
      (' ' : ' ' : ' ' : rest) -> ("", dropWhile (== ' ') rest)
      (c : rest) -> let (a, r) = cut rest in (c : a, r)
      [] -> ("", "")
    go cur [] = [ cur | not (null cur) ]
    go cur (it : its)
      | null cur = go it its
      | textW (cur ++ "    " ++ it) 14 <= envW env - 64 = go (cur ++ "    " ++ it) its
      | otherwise = cur : go it its

circleAt :: Float -> Float -> Float -> Picture -- 中心 (x, y)、直径 d の円
circleAt x y d = Translate x y (disc (max 0 d / 2))

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

sheetBox :: Float -> Float -> Float -> Float -> Picture -- うすい板（四角）
sheetBox x y w h = Pictures [Color (colA 26 (120, 104, 70)) (rectTL (x + 3) (y + 4) w h), Color (col sheetC) (rectTL x y w h), Color (col ruleC) (frameTL 1 x y w h)]

-- ---- 自己テストの道具
-- 結果を端末に出す（テストモードでは失敗した項目とまとめの 1 行だけ）
printSelfTest :: [(String, Bool)] -> IO ()
printSelfTest rs = do
  hSetEncoding stdout utf8
  quiet <- lookupEnv "ART_TEST"
  forM_ rs $ \(nm, ok) -> when (quiet == Nothing || not ok) (putStrLn ((if ok then "OK    " else "FAIL  ") ++ nm))
  putStrLn (selfTestLine rs)

selfTestLine :: [(String, Bool)] -> String
selfTestLine rs = "Self-test " ++ (if all snd rs then "OK " else "FAIL ") ++ show (length (filter snd rs)) ++ " / " ++ show (length rs)

drawSelfTest :: Env -> [(String, Bool)] -> Picture   -- 右下に小さく
drawSelfTest env rs = txtR 14 (if all snd rs then okC else badC) (envW env - 32) (envH env - 16) (selfTestLine rs)

-- ---- 図形の道具
-- 角の丸い長方形（左上 (x, y)、角の半径 r）
rrect :: Float -> Float -> Float -> Float -> Float -> Picture
rrect x y w h r = if w <= 0 || h <= 0 then Blank else Polygon (rrPts x y w h r)

rrPts :: Float -> Float -> Float -> Float -> Float -> [Point]
rrPts x y w h r0 = concat [ corner cx cy a | (cx, cy, a) <- [(x + w - r, y + r, -90), (x + w - r, y + h - r, 0), (x + r, y + h - r, 90), (x + r, y + r, 180)] ]
  where
    r = max 0 (min r0 (min w h / 2))
    n = if r > 7 then 5 else 3 :: Int
    corner cx cy a = [ (cx + r * cos t, cy + r * sin t) | k <- [0 .. n], let t = (a + 90 * i2f k / i2f n) * pi / 180 ]
