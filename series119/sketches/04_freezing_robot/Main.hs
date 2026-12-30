-- ============================================
-- 04 動けなくなるロボット ─ 向こうから来る人の流れ。ロボットは、8 秒先までの「通れる所」をぜんぶ調べて道を決める。
-- 「人は自分をよけてくれない」と考えて、先になるほど広がる予想の円を全員によけると、安全な道が 1 本もなくなり、動けなくなる。
-- 人も少しよけてくれる、と見こむと、同じ流れの中に道が見つかる。でも、よけない人もいる。だから、近すぎたら止まる守りはかならず残す。
-- よける量や予想の円は、この教材で決めた模型。
-- 1 よけてくれないと見る　2 よけてくれると見こむ　T よけない人たち　G 止まる守り　← → 混み具合　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Monad (when)
import Control.Monad.ST (runST)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sort)
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

longH, wideH, cellS, tickS :: Double
longH = 12                                    -- 通路の長さと幅（m）
wideH = 3.2
cellS = 0.2                                   -- ます目（m）と、時間のきざみ（秒）
tickS = 0.2

horizon, nX, nY :: Int
horizon = 40                                  -- 先読みの段数（8 秒）
nX = 60
nY = 16

keepR, growR, giveM, paceM :: Double
keepR = 0.6                                   -- ★ 中心どうしの最小の間（m）と、予想の円が 1 秒に広がる量（m。広がりは 0.3 m まで）
growR = 0.1
giveM = 0.38                                  -- ★ 人がよけてくれる量（m）と、人の歩く速さ（m/秒）
paceM = 0.9

-- ---- 場面：右から左へ歩く人（2 列で、少しずつずれて来る）と、左から右へ行きたいロボット
data Man = Man { mx, my, lane :: !Double, wear :: !Int, mgait :: !Double }

data Scn = Scn { men :: [Man], sx, sy, sth, sT :: !Double, plan :: !(Maybe (U.Vector Int)), fan :: [U.Vector Int], sAt, close, sNext, low :: !Double, done :: !(Maybe Bool) }

makeScn :: Double -> Int -> Scn
makeScn dense seed = Scn a 0.6 1.6 0 0 Nothing [] 0 0 0 9 Nothing
  where
    gap = 1.55 / dense
    a = withSeed (seed * 31) (mapM one [ (i, q) | i <- [0 .. 29 :: Int], q <- [0, 1 :: Int] ])
    one (i, q) = do { r1' <- rnd; r2' <- rnd; c <- rndInt 8; g <- rnd
                    ; let l = (if q == 1 then 2.25 else 0.95) + 0.2 * (r2' - 0.5)
                    ; pure (Man (3.2 + gap * (i2d i + 0.5 * i2d q) + 0.25 * r1') l l c (g * 6)) }

giveWay :: Double -> Double -> Double         -- ロボットまでの前後の間が dx のとき、横によけてくれる量
giveWay dx give = give * smooth01 ((3 - dx) / 1.8) * (if dx > -0.6 then 1 else 0)

shutAt :: U.Vector (Double, Double) -> Double -> Double -> Double -> Double -> Bool    -- 時刻 t に、ロボットが (x, y) にいてはいけないか
shutAt a x y t give = U.any hit a
  where
    r = keepR + min 0.3 (growR * t)
    hit (qx, qy)
      | dx > r || dx < -r = False
      | otherwise = dx * dx + q * q < r * r
      where { dx = qx - paceM * t - x; dy = qy - y; room = if dy >= 0 then wideH - 0.25 - qy else qy - 0.25; q = abs dy + min (giveWay dx give) (max 0 room) }

spots :: Scn -> U.Vector (Double, Double)
spots s = U.fromList [ (mx p, my p) | p <- men s ]

centre :: Int -> (Double, Double)             -- ますの番号 → まん中の場所（m）
centre c = let (y, x) = c `divMod` nX in ((i2d x + 0.5) * cellS, (i2d y + 0.5) * cellS)

-- 時間つきの幅優先探索：1 段ごとに、となりのます目へ動くか、その場で待つ。(道, 段ごとの行ける所)
planWay :: U.Vector (Double, Double) -> Double -> Double -> Double -> (Maybe (U.Vector Int), [U.Vector Int])
planWay a x0 y0 give = runST (do
    par <- M.replicate (n * (horizon + 1)) (-1 :: Int)
    stamp <- M.replicate n (-1 :: Int)        -- どの段で調べたか（同じますを何度も調べない）
    shut <- M.replicate n False
    M.write par si si
    let layer k now fans
          | k >= horizon || null now = pure (Nothing, reverse fans)
          | otherwise = do
              (nxt, goal) <- grow k now [ (i, m) | i <- now, m <- moves ] []
              let fans' = U.fromList nxt : fans
              case goal of
                Just j -> do { p <- back (k + 1) j [j]; pure (Just (U.fromList p), reverse fans') }
                Nothing -> layer (k + 1) nxt fans'
        grow _ _ [] acc = pure (reverse acc, Nothing)
        grow k now ((i, (dx, dy)) : r) acc
          | bx < 0 || bx >= nX || by < 1 || by >= nY - 1 = grow k now r acc
          | otherwise = do
              seen <- M.read par at1
              if seen >= 0 then grow k now r acc else do
                st <- M.read stamp j
                when (st /= k) (M.write stamp j k >> M.write shut j (let (cx, cy) = centre j in shutAt a4 cx cy (i2d (k + 1) * tickS) give))
                bad <- M.read shut j
                if bad then grow k now r acc else do
                  M.write par at1 i
                  if bx >= goalX then pure (reverse (j : acc), Just j) else grow k now r (j : acc)
          where { (y, x) = i `divMod` nX; bx = x + dx; by = y + dy; j = by * nX + bx; at1 = (k + 1) * n + j }
        back k q acc = if k <= 0 then pure acc else do { p <- M.read par (k * n + q); back (k - 1) p (p : acc) }
    layer 0 [si] [])
  where
    n = nX * nY
    a4 = U.filter (\(x, _) -> x > x0 - 1.5 && x < x0 + 16) a
    si = floorI (y0 / cellS) * nX + floorI (x0 / cellS)
    goalX = min (nX - 2) (floorI ((x0 + 5) / cellS))
    moves = [(1, 0), (1, 1), (1, -1), (0, 0), (0, 1), (0, -1), (-1, 0), (-1, 1), (-1, -1)]

replan :: Double -> Scn -> Scn
replan give s = let (p, f) = planWay (spots s) (sx s) (sy s) give in s { plan = p, fan = f, sAt = 0 }

stepScn :: Double -> Double -> Double -> Bool -> Scn -> Scn    -- 固定 1/60 秒。give = ロボットの見こみ、truth = 本当によける量
stepScn dt give truth guard' s0
  | isJust (done s0) = s0
  | otherwise = s2 { men = map fst moved, low = near1, close = close s2 + (if near1 < 0.55 then dt else 0), done = if sx s2 > longH - 0.8 then Just True else if sT s2 > 16 then Just False else Nothing }
  where
    s1 = let s = s0 { sT = sT s0 + dt, sNext = sNext s0 - dt } in if sNext s <= 0 then (replan give s) { sNext = 0.4 } else s
    ahead = or [ mx p > sx s1 - 0.1 && hyp (mx p - sx s1) (my p - sy s1) < 0.72 | p <- men s1 ]
    s2 = case plan s1 of
      Just pl | not (guard' && ahead) ->
        let at1 = sAt s1 + dt / tickS
            (gx', gy') = centre (pl U.! min (U.length pl - 1) (floorI at1 + 1))
            (ex, ey) = (gx' - sx s1, gy' - sy s1)
            l = hyp ex ey
            m = min l (1.25 * dt)
            (x, y) = if l > 1e-6 then (sx s1 + ex / l * m, sy s1 + ey / l * m) else (sx s1, sy s1)
        in s1 { sAt = at1, sx = x, sy = y, sth = if l > 0.05 then sth s1 + clampv (angDiff (atan2 (gy' - y) (gx' - x)) (sth s1)) (-3 * dt) (3 * dt) else sth s1 }
      _ -> s1
    moved = map walk (men s2)
    near1 = foldl' min 9 (map snd moved)
    walk p = let { p' = p { mx = x', my = y', mgait = if blocked then mgait p else mgait p + 6 * paceM * dt } } in x' `seq` y' `seq` (p', hyp (x' - sx s2) (y' - sy s2))
      where
        dx = mx p - sx s2
        dy = my p - sy s2
        side = if dy >= 0 then 1 else -1
        stuck = dx > -0.1 && dx < 0.75 && abs dy < 0.56
        off = lane p - sy s2
        give2 = if stuck then 0.62 - abs off * (if signum off == side then 1 else -1) else 0
        want = lane p + side * max (giveWay dx truth) give2
        y' = my p + clampv (clampv want 0.25 (wideH - 0.25) - my p) (-0.75 * dt) (0.75 * dt)
        blocked = stuck && dx < 0.6
        x' = if blocked then mx p else mx p - paceM * dt

data Row = Row { rWay :: !Int, rStub, rDone :: !Bool, rT, rClose :: !Double }          -- 1 回ぶんの記録

data World = World { way :: !Int, dense :: !Double, stub, guardOn :: !Bool, scn :: !Scn, clock, left :: !Double, book :: [Row], rounds :: !Int, endT :: !(Maybe Double), held :: !Int, auto :: !Bool }

start04 :: World
start04 = fresh (World 0 1 False True (makeScn 1 5) 0 0 [] 0 Nothing 0 True)

fresh :: World -> World
fresh w = w { scn = replan (giveOf w) (makeScn (dense w) (5 + rounds w)), left = 0, endT = Nothing }

giveOf :: World -> Double                     -- ロボットの見こみ
giveOf w = if way w == 1 then giveM else 0

main :: IO ()
main = runSketch (sketch "119-04 The robot that cannot move" start04)
  { skBack = col conc
  , skStart = \_ -> printSelfTest selfTest >> pure start04
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "freezing-robot" env (scene env w) >> pure w
      k -> pure (onEvent env ev k w) }

step :: Double -> World -> World
step dt w0 = case (done (scn w1), endT w1) of
    (Nothing, _) -> w1
    (Just ok, Nothing) -> let rows = book w1 ++ [Row (way w1) (stub w1) ok (sT (scn w1)) (close (scn w1))] in w1 { endT = Just (clock w1), book = drop (length rows - 7) rows }
    (_, Just e) | clock w1 - e > 2 -> let { r = rounds w1 + 1; q = r `mod` 3 } in fresh (if auto w1 then w1 { rounds = r, way = if q /= 0 then 1 else 0, stub = q == 2 } else w1 { rounds = r })
                | otherwise -> w1
  where
    w1 = go w0 { clock = clock w0 + dt, left = min 0.1 (left w0 + dt) }
    go w = if left w >= 1 / 60 then (let !s = stepScn (1 / 60) (giveOf w) (if stub w then 0 else giveM) (guardOn w) (scn w) in go w { scn = s, left = left w - 1 / 60 }) else w

wayNames :: [String]
wayNames = ["they will not give way", "they will give way a little"]

corrBox, tellBox :: Env -> Box
corrBox env = (30, 118, envW env - 60, d2f wideH * min ((envW env - 60) / d2f longH) (envH env * 0.47 / d2f wideH))
tellBox env = let { (_, _, w, h1) = corrBox env; y2 = 118 + h1 + 14 } in (30, y2, w * 0.52, envH env - 44 - y2)

tellG :: Box -> G
tellG (x, y, w, h) = G (x + 46) (y + 50) (w * 0.56) (h - 98) 0 8 0 200

denseKnob :: Env -> Knob
denseKnob env = let { b@(x, y, w, _) = tellBox env; g = tellG b; x2 = gx g + gw g + 22 } in Knob x2 (y + 154) (x + w - 16 - x2) 0.3 1.4

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w
  | Just p <- clickOf env ev = case chipHit wayNames 30 80 p of
      Just c -> fresh m { way = c }
      _ | knobHit (denseKnob env) p -> drag p m { held = 1 }
        | otherwise -> w
  | releaseOf ev = w { held = 0 }
  | motionOf ev = drag (mouseP env) w
  | digitOf k == 1 || digitOf k == 2 = fresh m { way = digitOf k - 1 }
  | otherwise = case k of
      Ch 'a' -> w { auto = not (auto w) }
      Ch 'r' -> start04
      Ch 't' -> fresh m { stub = not (stub w) }
      Ch 'g' -> m { guardOn = not (guardOn w) }
      ArrR -> fresh m { dense = min 1.4 (r1 (dense w + 0.1)) }
      ArrL -> fresh m { dense = max 0.3 (r1 (dense w - 0.1)) }
      _ -> w
  where
    m = w { auto = False }
    drag p v | held v == 1, let d = r1 (knobValue (denseKnob env) p), d /= dense v = fresh v { dense = d }
             | otherwise = v

scene :: Env -> World -> Picture
scene env w = view env
  [ asaBg env
  , hudTitle env "The robot that cannot move" "1-2 what the robot expects   T people who never give way   G safety stop   LEFT RIGHT crowding   A auto   R restart   S save"
  , drawChips wayNames (way w) 30 80
  , corridor (corrBox env) w, tell env w, table (30 + ww * 0.52 + 14, y2, ww * 0.48 - 14, h2) w
  , note env "The predicted circles and giving way are a model. Real safety needs certified equipment and standards"
  , autoBadge env (auto w), drawSelfTest env ]
  where { (_, y2, _, h2) = tellBox env; ww = envW env - 60 }

corridor :: Box -> World -> Picture
corridor b@(bx, by, bw, bh) w = Pictures (
  [ clipB b 10 (
      floorTiles b v
      : [ boxA 42 (mixCol leaf sora (i2d k / i2d horizon)) (mX v (i2d x * cellS)) (mY v (i2d y * cellS)) (mL v (cellS * i2d l)) (mL v cellS) | (k, c) <- ixs (fan s), even k, (x, y, l) <- runs c ]   -- 緑〜青 = 何秒か先に行ける所
      ++ [ ringAt (if t < 2 then 120 else 65) 1.4 ume (mX v (mx p - paceM * t)) (mY v y) (mL v (2 * (keepR + min 0.3 (growR * t))))
         | p <- shown, t <- [1.5, 3], let { dx = mx p - paceM * t - sx s; y = clampv (my p + (if my p >= sy s then 1 else -1) * giveWay dx (giveOf w)) 0.25 (wideH - 0.25) }, dx >= -0.4, dx <= 6 ]
      ++ [ lineP 4 orng [ (mX v x, mY v y) | c <- U.toList pl, let (x, y) = centre c ] | Just pl <- [plan s] ]
      ++ [ personTop v (mx p) (my p) pi (if stub w then (120, 122, 134) else fukuOf (wear p)) (Just (mgait p)) | p <- men s, mx p > -0.6, mx p < longH + 0.6 ]
      ++ [ robotLit v (sx s) (sy s) (sth s) (if isJust (plan s) then 1 else 0.2) 1 ]) ]
  ++ [ if isNothing (plan s) then sayTag b "no way. cannot move" (mX v (sx s) + 40) (mY v (sy s) - mL v 0.4) badc
       else if low s < 0.72 && guardOn w then sayTag b "someone is close: stop and wait" (mX v (sx s) + 50) (mY v (sy s) - mL v 0.4) sorad else Blank ]
  ++ [ sayTag b (if ok then "got through   " ++ fmtN (sT s) 1 ++ " s" else "16 s passed and it did not arrive") (bx + bw / 2) (by + 44) (if ok then okc else badc) | Just ok <- [done s] ])
  where
    s = scn w
    k0 = f2d bh / wideH
    v = View (f2d bx + (f2d bw - k0 * longH) / 2) (f2d by) k0
    shown = [ p | p <- men s, mx p <= longH + 1, mx p >= sx s - 1 ]

runs :: U.Vector Int -> [(Int, Int, Int)]     -- 横につづくますを 1 本の帯にまとめる（左はしの x、y、長さ）
runs c = go (sort (U.toList c))
  where
    go [] = []
    go (i : r) = let (l, rest) = eat i 1 r; (y, x) = i `divMod` nX in (x, y, l) : go rest
    eat i l (j : r) | j == i + l && j `mod` nX /= 0 = eat i (l + 1) r
    eat _ l r = (l, r)

tell :: Env -> World -> Picture
tell env w = Pictures (
  [ sheet x y ww h "How many seconds ahead are there places to go?", plotAxes g "seconds ahead" "cells it can reach" [0, 2 .. 8] [0, 100, 200] ]
  ++ [ boxA 255 (mixCol leaf sora (i2d k / i2d horizon)) (gX g (i2d k * tickS)) top (gw g / i2f horizon - 1) (gy g + gh g - top) | (k, l) <- ixs f, let top = gY g (i2d (U.length l)) ]
  ++ [ say (if ok then "a way exists" else "no way") x2 (y + 62) (if ok then okc else badc) 20 L
     , sayBox (if ok then "Found a way 5 m ahead or to the end of the hall." else if alive then "Even 8 s ahead it cannot get 5 m further." else "In " ++ fmtN (i2d (length f) * tickS) 1 ++ " s there is nowhere left to go.") x2 (y + 86) w2 dimc
     , drawKnob (denseKnob env) (held w == 1) (dense w) "crowding" (fmtN (dense w) 1) ]
  ++ (if h > 200 then [ sayFit ("never give way (T): " ++ (if stub w then "yes" else "no")) x2 (y + 190) (if stub w then umed else ink) 14 L w2, say ("safety stop (G): " ++ (if guardOn w then "on" else "off")) x2 (y + 212) (if guardOn w then ink else badc) 14 L ] else []))
  where
    b@(x, y, ww, h) = tellBox env
    g = tellG b
    s = scn w
    f = fan s
    ok = isJust (plan s)
    alive = maybe False (not . U.null) (listToMaybe (reverse f))
    x2 = gx g + gw g + 22
    w2 = x + ww - 16 - x2

table :: Box -> World -> Picture
table (x, y, w, h) s = Pictures (
  [ sheet x y w h "Record so far" ] ++ [ say t (cl i) (y + 52) dimc 14 L | (i, t) <- ixs ["robot expects", "people", "result", "too close for"] ]
  ++ concat [ [ say (if rWay q == 1 then "give way" else "no giving way") (cl 0) yy ink 14 L, say (if rStub q then "never give" else "give way") (cl 1) yy ink 14 L
              , say (if rDone q then fmtN (rT q) 1 ++ " s" else "stuck") (cl 2) yy (if rDone q then okc else badc) 14 L, say (fmtN (rClose q) 1 ++ " s") (cl 3) yy (if rClose q > 0.3 then badc else ink) 14 L ]
            | (i, q) <- ixs rows, let yy = y + 76 + i2f i * 24 ]
  ++ [ say "Each trip adds one line here" (x + 16) (y + 78) dimc 14 L | null rows ]
  ++ [ say "too close = centres nearer than 0.55 m" (x + 16) (y + h - 12) dimc 14 L ])
  where { cl i = x + 16 + at' [0, 0.29, 0.53, 0.74] i 0 * w; rows = let { b = book s; n = max 2 (floorI (f2d (h - 100) / 24)) } in drop (length b - n) b }

-- ---------- やってみよう ----------
-- 1. 1 で、色のついた「行ける所」が、とちゅうで消えるのを見よう。2 では？
-- 2. ← で人をへらすと、1 でも通れるのはいくつから？
-- 3. 2 で T を押すと、見こみが外れる。守りを G で切ると、近すぎた時間はどうなる？
-- 4. 人混みを歩くとき、あなたは相手の「よけてくれる」を、どこで見わけている？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("混んだ流れでは、「よけてくれない」と見ると道が 1 本もない（6 通り）", not (or (res 1 0)))
  , ("同じ流れでも、「よけてくれる」と見こむと道がある（6 通り）", and (res 1 giveM))
  , ("すいていれば、よけてくれないと見ても道がある（6 通り）", and (res 0.3 0))
  , ("見こみを入れて、通れない所がふえることはない", null [ () | (False, True) <- pairs ] && length [ () | (True, False) <- pairs ] > 10)
  , ("見つけた道は、どの時刻も「いてはいけない所」を通らず、1 段でとなりにしか動かない", and [ not (shutAt sp x y (i2d k * tickS) giveM) && abs (c `mod` nX - p `mod` nX) <= 1 && abs (c `div` nX - p `div` nX) <= 1 | (k, (p, c)) <- zip [1 :: Int ..] (zip way0 (drop 1 way0)), let (x, y) = centre c ] && length way0 > 1)
  , ("動かしてみても：見こむと着き、見こまないと同じ時間では着けない", done (go giveM giveM True 5) == Just True && done (go 0 giveM True 5) /= Just True)
  , ("よけない人たちが相手だと、止まる守りがあるほうが、近すぎる時間が短い", sumOf [ close (go giveM 0 True k) | k <- [5, 6, 7] ] < 0.7 * sumOf [ close (go giveM 0 False k) | k <- [5, 6, 7] ]) ]
  where
    res d give = [ isJust (fst (planWay (spots q) (sx q) (sy q) give)) | s <- [5 .. 10], let q = makeScn d s ]
    q5 = makeScn 1 5
    sp = spots q5
    pairs = withSeed 3 (replicateR 1500 (do { a <- rnd; b <- rnd; c <- rnd; let { x = a * 12; y = 0.3 + b * 2.6; t = c * 6 }; pure (shutAt sp x y t 0, shutAt sp x y t giveM) }))
    way0 = maybe [] U.toList (fst (planWay sp (sx q5) (sy q5) giveM))
    go give truth g seed = run (60 * 17 :: Int) (makeScn 1 seed) where run i s = if i <= 0 || isJust (done s) then s else (let !s' = stepScn (1 / 60) give truth g s in run (i - 1) s')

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
-- ---- えらぶ札（クリックでも選べる。番号つき）
chipBoxes :: [String] -> Float -> Float -> [Box]
chipBoxes items x y = [ (l, y, w, 28) | (l, w) <- zip (scanl (\a w -> a + w + 8) x ws) ws ]
  where ws = [ textW (show i ++ " " ++ s) 14 + 24 | (i, s) <- zip [1 :: Int ..] items ]

drawChips :: [String] -> Int -> Float -> Float -> Picture     -- sel = 選んでいる番号（0 から）
drawChips items sel x y = Pictures [ Pictures [ roundA 255 (if i == sel then ink else panelc) 14 l t w h, say (show (i + 1) ++ " " ++ s) (l + 12) (t + 19) (if i == sel then panelc else ink) 14 L ] | (i, (s, (l, t, w, h))) <- ixs (zip items (chipBoxes items x y)) ]

chipHit :: [String] -> Float -> Float -> (Float, Float) -> Maybe Int     -- クリックした札
chipHit items x y p = listToMaybe [ i | (i, b) <- ixs (chipBoxes items x y), inBox p b ]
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
