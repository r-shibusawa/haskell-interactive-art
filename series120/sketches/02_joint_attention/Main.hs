-- ============================================
-- 02 いっしょに見る ─ 「同じ物を見ている」だけでは、まだ足りない。相手の目を追い、同じ物を見て、相手に目をもどして確かめる。そこで目が合って、はじめて「いっしょに見た」。
-- ロボットの状態機械：1 相手を見る → 2 視線を追って物を見る → 3 相手に目をもどす →（目が合い、相手がうなずけば）共有。どの状態にも時間切れがあり、止まってしまうことはない。
-- 相手（合成）は、物を見つけ、しばらく見つめ、ときどきロボットの顔を見る。違う物を見ていたら、首を横にふる。時間や割合は、この教材で決めた模型。
-- ← → 見当のずれ　↑↓ 相手が目を上げる割合　C 確かめる・確かめない　N 別の種　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at, rose, arc, violet)
import qualified Art as A
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32, Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

dtS, stableS, seeS, waitS, shareS, lostS :: Double
dtS = 0.05                                    -- 1 歩の秒（決まった刻みの足し算。コマの速さによらない）
stableS = 0.45                                -- ★ 視線が止まったとみなす秒
seeS = 0.9                                    -- ★ 物を見る秒
waitS = 2.4                                   -- ★ 目が合うのを待つ秒
shareS = 1.6                                  -- ★ 共有を味わう秒
lostS = 4                                     -- ★ 追うのをあきらめる秒

states :: [String]                            -- 0 相手を見る、1 物を見る、2 目をもどす、3 共有できた
states = ["watch partner", "look at it", "look back", "shared"]

things :: [(Double, Int)]                     -- 物の横の場所と形
things = [(-0.72, 0), (-0.36, 1), (0.02, 2), (0.4, 3), (0.74, 1)]

nThings :: Int
nThings = length things

data Ev = Ev { eT :: !Double, eState, eGoal, eThing :: !Int }   -- 記録：時刻、入った状態、ロボットが選んだ物、相手の見ている物

data Sim = Sim
  { err, up :: !Double, ask :: !Bool, time, since, still :: !Double, state, goal :: !Int, ruled :: ![Int]        -- ruled：違うと言われた物
  , till :: !Double, face, asked :: !Bool, sign, thing :: !Int                                                  -- 相手：いつまで見るか、顔を上げているか、答え（1 はい、−1 違う）
  , logs :: ![Ev], shared, thought, wrong :: !Int, gen :: !Rng }

newSim :: Int -> Double -> Double -> Bool -> Sim
newSim s e u a = let { g0 = rngOf (s * 53 + 7); (w, g) = runRand (pick (Sim e u a 0 0 0 0 (-1) [] 1.5 False False 0 0 [] 0 0 0 g0)) g0 } in w { gen = g }

pick :: Sim -> Rand Sim                       -- 相手が、次の物を見つける
pick w = do
  k <- rndInt nThings
  d <- rndRange 3.5 6
  pure w { thing = if k == thing w then (k + 1) `mod` nThings else k, face = False, sign = 0, till = time w + d, ruled = [] }

to :: Int -> Sim -> Sim
to s w = w { state = s, since = time w, still = 0, logs = take 600 (Ev (time w) s (goal w) (thing w) : logs w) }

tick :: Sim -> Sim                            -- 1 歩すすめる
tick w00 = let (w, g) = runRand (partner w00 { time = time w00 + dtS } >>= robot) (gen w00) in w { gen = g }

-- 相手：ロボットが目をもどしてきたら、up の割合で目を上げる。合っていればうなずき、違っていれば首をふる
partner :: Sim -> Rand Sim
partner w0 = do
  w1 <- if state w0 == 2 && not (face w0) && not (asked w0) && inS w0 > 0.35
          then do u <- rnd
                  pure (if u < up w0 then w0 { asked = True, face = True, sign = if goal w0 == thing w0 then 1 else -1, till = max (till w0) (time w0 + 1.6) } else w0 { asked = True })
          else pure w0
  let w2 = if state w1 /= 2 then w1 { asked = False } else w1
      w3 = if state w2 < 2 && face w2 && inS w2 > 0.2 then w2 { face = False, sign = 0 } else w2
  if time w3 > till w3 && state w3 /= 3 && not (face w3) then pick w3 else pure w3

inS :: Sim -> Double                          -- 今の状態に入ってからの秒
inS w = time w - since w

robot :: Sim -> Rand Sim
robot w = case state w of
  0 | st > stableS -> do                      -- 相手の視線が同じ物の上に止まるのを待つ
        z <- randn
        let { x = fst (at' things (thing w) (0, 0)) + err w * z
            ; (best, _) = foldl' (\(b, d) (i, (o, _)) -> if i `notElem` ruled w && abs (o - x) < d then (i, abs (o - x)) else (b, d)) (-1, 9) (ixs things) }
        pure (to 1 w { goal = best })
    | inS w > lostS -> pure (to 0 w)
    | otherwise -> pure w { still = st }
  1 | inS w > seeS -> pure (to (if ask w then 2 else 0) w { thought = thought w + 1, wrong = wrong w + (if goal w /= thing w then 1 else 0) })
  2 | face w && inS w > 0.8 -> pure (if sign w > 0 then to 3 w { shared = shared w + 1 } else to 0 w { ruled = if length (ruled w) < nThings - 1 then goal w : ruled w else [] })
    | inS w > waitS -> pure (to 0 w)
  3 | inS w > shareS -> fmap (to 0) (pick w)
  _ -> pure w
  where st = if face w then 0 else still w + dtS

runN :: Int -> Sim -> Sim
runN n w = if n <= 0 then w else let !w' = tick w in runN (n - 1) w'

data Rate = Rate { rWrong, rPer :: !Double }  -- 違う物の割合、1 分あたりの共有

survey :: Double -> Double -> Bool -> Rate    -- たくさん走らせて数える
survey e u a = Rate (i2d (tot wrong) / i2d (max 1 (tot thought))) (60 * i2d (tot shared) / sumOf (map time ws))
  where { ws = [ runN 3000 (newSim s e u a) | s <- [1 .. 4] ]; tot f = sum (map f ws) }

data World = World { err0, up0 :: !Double, ask0 :: !Bool, seed :: !Int, sim :: !Sim, bank :: !Double, film :: ![(Int, Bool, Bool)]
                   , stat :: (Rate, Rate), eyeB, eyeP :: !(Double, Double), auto :: !Bool }

start02 :: World
start02 = fresh (World 0.12 0.8 True 1 (newSim 1 0 0 True) 0 [] (Rate 0 0, Rate 0 0) (0, 0) (0, 0) True)

fresh :: World -> World
fresh w = w { sim = newSim (seed w) (err0 w) (up0 w) (ask0 w), film = [], bank = 0, stat = (survey (err0 w) (up0 w) False, survey (err0 w) (up0 w) True) }

main :: IO ()
main = runSketch (sketch "120-02 Looking together" start02)
  { skBack = col velvd
  , skStart = \_ -> printSelfTest selfTest >> pure start02
  , skStep = \env dt w -> pure (step (stageAt env) (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "joint-attention" env (scene env w) >> pure w
      k -> pure (onKey k w) }

step :: Box -> Double -> World -> World
step b dt w0 = w2 { eyeB = near' (eyeB w2) aimB, eyeP = near' (eyeP w2) aimP }
  where
    w1 = go w0 { bank = min 0.2 (bank w0 + dt) }
    w2 = if auto w1 && time (sim w1) > 40 then fresh w1 { seed = seed w1 + 1 } else w1
    go w | bank w < dtS = w
         | otherwise = let !s = tick (sim w) in go w { bank = bank w - dtS, sim = s, film = take 320 ((state s, face s, goal s == thing s) : film w) }
    ez = ease dt (1 / 9)
    near' (p, q) (u, v) = (p + (u - p) * ez, q + (v - q) * ez)
    g = layout b
    s2 = sim w2
    dirTo hx i = let { dx = f2d (tx g i - hx); dy = f2d (ty g - headY g); d = sqrt (dx * dx + dy * dy) } in (dx / d, dy / d)
    aimB = if state s2 == 1 then dirTo (rx g) (goal s2) else (0.95, 0)
    aimP = if face s2 then (-0.95, 0) else dirTo (px g) (thing s2)

onKey :: Btn -> World -> World
onKey k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start02
  ArrR -> fresh m { err0 = clampv (r2 (err0 w + 0.04)) 0 0.6 }
  ArrL -> fresh m { err0 = clampv (r2 (err0 w - 0.04)) 0 0.6 }
  ArrU -> fresh m { up0 = clampv (r1 (up0 w + 0.1)) 0 1 }
  ArrD -> fresh m { up0 = clampv (r1 (up0 w - 0.1)) 0 1 }
  Ch 'c' -> fresh m { ask0 = not (ask0 w) }
  Ch 'n' -> fresh m { seed = seed w + 1 }
  _ -> w
  where m = w { auto = False }

-- ---- 画面
wide :: Env -> Float
wide env = max 440 (envW env * 0.6)

stageAt :: Env -> Box
stageAt env = (30, 84, wide env, (envH env - 124) * 0.72)

data Lay = Lay { hgt, footY, rx, px, ty, headY :: !Float, tx :: Int -> Float }        -- 舞台の中の場所

layout :: Box -> Lay
layout (x, y, w, h) = Lay s fy (x + w * 0.2) (x + w * 0.8) (y + h * 0.7) (fy - s * 0.77) (\i -> x + w * (0.5 + 0.21 * d2f (fst (at' things i (0, 0)))))
  where { s = h * 0.62; fy = y + h * 0.86 }

scene :: Env -> World -> Picture
scene env w = view env
  [ printBg env, hudTitle env "Looking together" "LEFT RIGHT aiming error   UP DOWN how often the partner looks up   C check / do not check   N another seed   A auto   R restart   S save"
  , stage (stageAt env) w, filmBox (30, 84 + hh * 0.72 + 14, wide env, hh * 0.28 - 14) w, board (wide env + 46, 84, envW env - wide env - 76, hh) w, autoBadge env (auto w), drawSelfTest env ]
  where hh = envH env - 124

stage :: Box -> World -> Picture
stage b@(x, y, w, h) st = Pictures (
  [ theater x y w h, roundA 255 wood 5 (x + w * 0.31) (ty g + 20) (w * 0.38) 16, boxA 255 wood (x + w * 0.34) (ty g + 36) 12 (h * 0.17), boxA 255 wood (x + w * 0.66 - 12) (ty g + 36) 12 (h * 0.17) ]
  ++ [ softDot (tx g (thing s)) (ty g) 54 spot 0.8 | sh ] ++ [ toy k (tx g i) (ty g) 16 (at' [spot, rose, sora, (240, 226, 190), plum] i spot) | (i, (_, k)) <- ixs things ]
  ++ [ ray (px g) (thing s) (face s) (rx g) spot, ray (rx g) (goal s) (state s /= 1) (px g) mint
     , puppet (rx g) (footY g) (hgt g) robot0 { look = eyeB st, turn = fst (eyeB st) * 0.7, nod = if sh then max 0 wob else snd (eyeB st) * 0.4, lamp = if sh then 1 else 0.2, lampCol = if sh then spot else mint }
     , puppet (px g) (footY g) (hgt g) person0 { look = eyeP st, turn = if sign s < 0 && face s then wob * 0.8 else fst (eyeP st) * 0.7, nod = if sign s > 0 && face s then max 0 wob else snd (eyeP st) * 0.4 } ]
  ++ concat [ [ roundA 255 (if on then (if i == 3 then spot else mint) else (96, 58, 96)) 16 xx (y + 40) bw 32, sayFit ((if i < 3 then show (i + 1) ++ " " else "") ++ nm) (xx + bw / 2) (y + 61) (if on then ink else ivo) 14 C (bw - 12) ]
            | (i, nm) <- ixs states, let { xx = x + w * 0.5 + (i2f i - 2) * (bw + 6) + 3; on = state s == i } ]
  ++ [ say "not checking: never goes on to 3" (x + w / 2) (y + 94) spot 14 C | not (ask s) ])
  where
    g = layout b
    s = sim st
    sh = state s == 3
    wood = (96, 58, 56)
    wob = sin (time s * 7)
    bw = w * 0.17
    ray hx i toFace ox c
      | toFace = dashSeg 220 2.5 c (hx + d * hgt g * 0.24) (headY g) (ox - d * hgt g * 0.24) (headY g)
      | otherwise = dashSeg 220 2.5 c (hx + (tx g i - hx) * 0.24) (headY g + (ty g - headY g) * 0.24) (tx g i) (ty g - 20)
      where d = if ox > hx then 1 else -1

filmBox :: Box -> World -> Picture
filmBox (x, y, w, h) st = Pictures (
  [ sheet x y w h "Last 16 s", say "brown: partner looks at the robot   rose: wrong thing" (x + w - 16) (y + 25) dimc 14 R ]
  ++ concat [ [ say nm (x + 16) (y0 + rh * (i2f i + 0.7)) dimc 14 L, roundA 255 (240, 230, 218) 3 xx (y0 + rh * i2f i + 2) ww (rh - 4) ] | (i, nm) <- ixs states ]
  ++ concat [ boxA 255 (if k == 1 && not same then rose else at' [(190, 176, 190), sora, mint, spot] k mint) (xx + i2f i * u) (y0 + rh * i2f k + 2) (u + 0.6) (rh - 4)
              : [ boxA 255 spotd (xx + i2f i * u) (y0 + rh * 4 + 3) (u + 0.6) 4 | f ] | (i, (k, f, same)) <- ixs (reverse (film st)) ])
  where { xx = x + 126; ww = w - 146; y0 = y + 38; rh = (h - 62) / 4; u = ww / 320 }

board :: Box -> World -> Picture
board (x, y, w, h) st = Pictures (
  [ sheet x y w h "This run", row "looks finished" (show (thought s)) 0 ink, row "of these, wrong thing" (show (wrong s)) 1 rosed, row "shared" (show (shared s)) 2 mintd
  , row "error (things are 0.36 apart)" (fmtN (err0 st) 2) 3 ink, row "partner looks up" (pc (up0 st)) 4 ink, say "10 simulated minutes, same settings" xx y1 ink 15 L ]
  ++ concat [ [ roundA 255 (if ask0 st == chk then (255, 253, 246) else (243, 234, 222)) 8 (xx - 4) yy (w - 24) 98, say nm (xx + 8) (yy + 24) ink 15 L, say "looks at the wrong thing" (xx + 8) (yy + 48) dimc 14 L
              , hbar (xx + 8) (yy + 56) (w - 110) 9 (rWrong r) rose, say (pc (rWrong r)) (x + w - 22) (yy + 65) ink 14 R
              , sayFit (if chk then "notices and looks again. " ++ fmtN (rPer r) 1 ++ " shared per minute" else "wrong, but never notices") (xx + 8) (yy + 86) (if chk then mintd else rosed) 14 L (w - 42) ]
            | (i, (nm, r, chk)) <- ixs [("no checking", fst (stat st), False), ("checking", snd (stat st), True)], let yy = y1 + 22 + i2f i * 108 ]
  ++ [ sayBox "Without a check, the robot never learns that it looked at the wrong thing. Looking back brings a nod or a head shake. If the partner never looks up, the time runs out and it returns to 1." xx (y1 + 254) (w - 28) dimc | y1 + 254 < y + h - 70 ]
  ++ (if h - (y1 + 254 - y) > 180 then graph else []))
  where
    s = sim st
    xx = x + 16
    y1 = y + 206
    row nm v k c = rowKV xx (x + w - 16) (y + 54 + k * 26) nm v c
    -- 状態の図：1 → 2 → 3 → 共有
    graph = [ link 0 1 True mintd, link 1 2 True mintd, link 2 3 True mintd, link 2 0 False rose, say "time out / head shake" (cx 1) (cy + 50) rosed 14 C ]
      ++ concat [ [ roundA 255 (if on then (if i == 3 then spot else mint) else (238, 226, 214)) 14 (cx i - 15) (cy - 14) 30 28, if i < 3 then say (show (i + 1)) (cx i) (cy + 6) ink 15 C else toy 3 (cx i) cy 8 (if on then kami else spot) ] | i <- [0 .. 3 :: Int], let on = state s == i ]
    cy = y + h - 58
    cx i = xx + (w - 32) / 4 * (i2f i + 0.5)
    link a b over c =
      let { m = (cx a + cx b) / 2; d = abs (cx a - cx b); q = if over then -1 else 1; e = cx b }
      in Pictures [ linePA 255 2 c (arcPts m (cy + 16 * q) d (if over then 30 else 34) (if over then pi else 0) (if over then 2 * pi else pi)), triA 255 c e (cy + 14 * q) (e - 5) (cy + 23 * q) (e + 5) (cy + 23 * q) ]

-- ---------- やってみよう ----------
-- 1. → でずれを大きくして、ばら色（違う物を見ている）のあと、ロボットがどう見直すかを追おう
-- 2. ↓ で「目を上げる割合」（partner looks up）を 0 にすると、共有（shared）は出る？　ロボットは止まってしまう？
-- 3. C で確かめるのをやめると、見た回数はふえる。では、何が失われる？
-- 4. ★ waitS（待つ秒）を 0.5 にすると、共有の回数はどうなる？　長すぎると、どんな感じ？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("「共有」の前には、かならず「物を見る → 目をもどす」がある", and [ map eState (take 2 (drop 1 r)) == [2, 1] | (_, w, _) <- runs, r@(e : _) <- tails' (logs w), eState e == 3 ])
  , ("「共有」のとき、2 人はかならず同じ物を見ている", and [ eGoal e == eThing e | (_, w, _) <- runs, e <- logs w, eState e == 3 ])
  , ("どの状態も、時間切れより長く続かない（48 通り × 80 秒）", and [ ok | (_, _, ok) <- runs ])
  , ("相手が目を上げてくれるなら、かならず共有にたどり着く", and [ shared w > 0 | (u, w, _) <- runs, u > 0 ])
  , ("相手が 1 度も目を上げなければ共有は 0 回、それでも動きつづける", and [ shared w == 0 && length (logs w) >= 10 | (u, w, _) <- runs, u == 0 ])
  , ("確かめない設定では、★ は出ず、違う物を見ても気づかない", let w = runN 2000 (newSim 2 0.3 1 False) in shared w == 0 && wrong w > 3 && all ((< 2) . eState) (logs w))
  , ("ずれが 0 なら、追って選んだ物は、いつも相手の見ている物", let p = [ e | e <- logs (runN 3000 (newSim 3 0 0.8 True)), eState e == 1 ] in length p > 10 && all (\e -> eGoal e == eThing e) p)
  , ("同じ種なら、同じ記録になる", let one = hash6 (concat [ [eT e, i2d (eState e), i2d (eGoal e), i2d (eThing e)] | e <- logs (runN 900 (newSim 5 0.2 0.8 True)) ]) in one == hash6 (concat [ [eT e, i2d (eState e), i2d (eGoal e), i2d (eThing e)] | e <- logs (iterN 900 (newSim 5 0.2 0.8 True)) ])) ]
  where
    tails' xs = case xs of { [] -> []; (_ : r) -> xs : tails' r }
    iterN n w = foldl' (\q _ -> tick q) w [1 .. n :: Int]
    runs = [ let (w', ok) = watch 1600 (newSim s e u True) True in (u, w', ok) | s <- [1 .. 12], (e, u) <- [(0, 1), (0.15, 0.8), (0.4, 0.5), (0.2, 0)] ]
    watch :: Int -> Sim -> Bool -> (Sim, Bool)
    watch n w !ok
      | n <= 0 = (w, ok)
      | otherwise = let { !w' = tick w; late = time w' - since w > at' [lostS, seeS, waitS, shareS] (state w) 0 + 2.1 * dtS && state w' == state w && since w' == since w } in watch (n - 1) w' (ok && not late)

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
hash6 :: [Double] -> Word32                   -- リストのハッシュ
hash6 = intHash . U.fromList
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
toy :: Int -> Float -> Float -> Float -> RGB -> Picture                    -- 小さな物：0 丸　1 四角　2 三角　3 星
toy kind x y r c = Pictures (case kind of
  0 -> [ ell 255 dk x y (r * 2 + sw) (r * 2 + sw), ell 255 c x y (r * 2 - sw) (r * 2 - sw) ]
  1 -> [ roundA 255 dk (r * 0.16) (x - r * 0.88 - sw / 2) (y - r * 0.88 - sw / 2) (r * 1.76 + sw) (r * 1.76 + sw), roundA 255 c (r * 0.1) (x - r * 0.88 + sw / 2) (y - r * 0.88 + sw / 2) (r * 1.76 - sw) (r * 1.76 - sw) ]
  2 -> let ps = [(x, y - r), (x + r, y + r * 0.8), (x - r, y + r * 0.8)] in [ polyA 255 c ps, edge ps ]
  _ -> let ps = [ (x + q * sin a, y - q * cos a) | i <- [0 .. 9 :: Int], let { q = if odd i then r * 0.48 else r * 1.08; a = i2f i * pi / 5 } ] in [ fanA 255 c (x, y) (ps ++ take 1 ps), edge ps ])
  where { dk = mixCol c ink 0.5; sw = max 1 (r * 0.1); edge ps = Color (col dk) (thickPath sw (ps ++ take 1 ps)) }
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
