-- ============================================
-- 00 押す・動かす・離す ─ 指から来る信号は「押した・動いた・離した」だけ。同じ 3 つから、クリック・ドラッグ・長押し・二度押しを見分ける。
-- 見分けるのは「入力の状態機械」。6 つの状態と、3 つの境目（動きの幅・押している時間・次に押すまでの間）だけで決まる。
-- 境目を変えると、取り違えが増える。クリックは「二度押しではない」とわかるまで、少し待たされる。指の動きは合成、境目と散らばりはこの教材で決めた模型。
-- 1〜3 境目をえらぶ　← → 値　パッドを押す 自分で試す　N 別の 160 回　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Exception (try)
import Control.Monad (foldM)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

-- 境目：動いたと見る幅（画素）、長押しと見る時間（ミリ秒）、二度押しを待つ間（ミリ秒）
data Lim = Lim { lMove, lHold, lGap :: !Double } deriving Eq

lim0 :: Lim
lim0 = Lim 10 500 300                         -- ★ はじめの境目

limOf :: Int -> Lim -> Double
limOf k = case k of { 0 -> lMove; 1 -> lHold; _ -> lGap }

setLim :: Int -> Double -> Lim -> Lim
setLim k v l = case k of { 0 -> l { lMove = v }; 1 -> l { lHold = v }; _ -> l { lGap = v } }

limInfo :: Int -> (String, String, Double, Double)   -- 名前、単位、いちばん大きい値、1 回に変える量
limInfo k = case k of { 0 -> ("movement width", "px", 40, 2); 1 -> ("long press time", "ms", 1200, 50); _ -> ("double press gap", "ms", 800, 25) }

kinds :: [String]
kinds = ["click", "drag", "long press", "double press"]

shows' :: [(Lim, Int)]                        -- 自動デモで見せる境目と、えらぶ番号
shows' = [(Lim 10 500 300, 1), (Lim 10 500 100, 2), (Lim 2 500 300, 0), (Lim 10 150 300, 1)]

-- ---- 状態機械：待つ → 押した →（動かす・長押し中・2 回目を待つ → 2 回目）→ 待つ
data St = Idle | Pressed | Moving | Holding | Wait2 | Press2 deriving Eq
data Machine = Machine { st :: !St, t0, t1 :: !Double, p0 :: !Pt }

data Act = Dn | Mv | Up' deriving Eq          -- 押す・動く・離す
data Ev = Ev { act :: !Act, evT :: !Double, evP :: !Pt }

type Out = (Int, Double)                      -- 答え：（種類, 決まった時刻）

machine0 :: Machine
machine0 = Machine Idle 0 0 (0, 0)

-- 時間切れを先に片づける（出来事の時刻だけで決まり、画面の速さによらない）
timers :: Lim -> Double -> Machine -> (Machine, [Out])
timers l t m
  | st m == Wait2 && t - t1 m >= lGap l = (m { st = Idle }, [(0, t1 m + lGap l)])
  | st m == Pressed && long = (m { st = Holding }, [(2, t0 m + lHold l)])
  | st m == Press2 && long = (m { st = Holding }, [(0, t0 m), (2, t0 m + lHold l)])
  | otherwise = (m, [])
  where long = t - t0 m >= lHold l

feed :: Lim -> Machine -> Ev -> (Machine, [Out])
feed l m0 (Ev k t p) = (m2, o1 ++ o2)
  where
    far = hyp p (p0 m0)
    (m, o1) = timers l t m0
    (m2, o2) = case (k, st m) of
      (Dn, s) | s == Wait2 && far <= 40 -> (down Press2, [])
              | otherwise -> (down Pressed, [ (0, t) | s == Wait2 ])
      (Mv, Pressed) | far > lMove l -> (m { st = Moving }, [(1, t)])
      (Mv, Press2) | far > lMove l -> (m { st = Moving }, [(0, t0 m), (1, t)])
      (Mv, _) -> (m, [])
      (Up', Pressed) -> (m { st = Wait2, t1 = t }, [])
      (Up', Press2) -> (m { st = Idle }, [(3, t)])
      (Up', Wait2) -> (m, [])
      (Up', _) -> (m { st = Idle }, [])
    down s = m { st = s, t0 = t, p0 = p }

runAll :: Lim -> [Ev] -> [Out]                -- 出来事を全部流して、答えの列を作る
runAll l es = go machine0 es
  where
    go m [] = snd (timers l 1e9 m)
    go m (e : r) = let (m', o) = feed l m e in o ++ go m' r

judge :: Lim -> [Ev] -> [Int]
judge l = map fst . runAll l

press :: Double -> Double -> Pt -> Pt -> [Ev]     -- 1 回押す：始まり、長さ、ずれ、場所
press t dur (dx, dy) (x, y) =
  Ev Dn t (x, y) : [ Ev Mv (t + dur * i2d i / i2d (n + 1)) (x + dx * u, y + dy * u) | i <- [1 .. n], let u = smooth01 (i2d i / i2d (n + 1)) ] ++ [Ev Up' (t + dur) (x + dx, y + dy)]
  where n = max 2 (jsRound (dur / 40))

data Try = Try { want :: !Int, evs :: ![Ev] }

makePlan :: Int -> Int -> [Try]               -- 合成の指：したいことと、その信号。長さ・ずれは、ばらつく（模型）
makePlan sd n = withSeed (1000 + sd) (mapM (one . (`mod` 4)) [0 .. n - 1])
  where
    tap = fmap (\z -> clampv (115 + 38 * z) 40 420) randn
    one w = do
      x <- fmap (* 200) (rndRange 0.3 0.7)
      y <- fmap (* 200) (rndRange 0.3 0.7)
      a <- rndRange 0 6.283
      shake <- fmap (\z -> abs (3.2 * z)) randn
      e <- if w == 1
        then do { r <- fmap (\z -> clampv (75 + 28 * z) 14 150) randn; d <- fmap (\z -> clampv (480 + 150 * z) 160 1100) randn; pure (press 0 d (r * cos a, r * sin a) (100, 100)) }
        else do { d <- if w == 2 then fmap (\z -> clampv (850 + 170 * z) 300 1500) randn else tap; pure (press 0 d (shake * cos a, shake * sin a) (x, y)) }
      if w /= 3 then pure (Try w e) else do
        gap <- fmap (\z -> clampv (180 + 62 * z) 50 700) randn
        d <- tap
        a1 <- randn
        a2 <- randn
        a3 <- randn
        a4 <- randn
        pure (Try w (e ++ press (evT (lastEv e) + gap) d (2 * a1, 2 * a2) (x + 3 * a3, y + 3 * a4)))
    lastEv = foldl' (\_ q -> q) (Ev Dn 0 (0, 0))

data Res = Res { tab :: ![[Int]], bad :: !Double }

judgeAll :: [Try] -> Lim -> Res               -- 取り違えの表（行 = したいこと、列 = 答え、最後の列 = ほか）
judgeAll plan l = Res [ [ length (filter (== (i, j)) ks) | j <- [0 .. 4] ] | i <- [0 .. 3] ] (i2d (length (filter (uncurry (/=)) ks)) / i2d (max 1 (length ks)))
  where ks = [ (want p, case judge l (evs p) of { [k] -> k; _ -> 4 }) | p <- plan ]

sweep :: [Try] -> Lim -> Int -> [(Double, Double)]   -- 境目 k だけを動かしたときの、取り違えの割合
sweep plan l k = [ (v, bad (judgeAll plan (setLim k v l))) | i <- [1 .. 24 :: Int], let v = top * i2d i / 24 ]
  where (_, _, top, _) = limInfo k

data Mark = Edge !Bool !Double | Ans !Double !Int    -- 信号の帯に描くもの：押した・離した、答え
data Finger = Finger { fWant :: !Int, fAt :: !Pt, fDown :: !Bool }

data World = World
  { lim :: !Lim, sel, seed :: !Int, plan0 :: ![Try], res :: !Res, sw :: ![(Double, Double)]
  , live :: !Machine, tm, nextAt, clock :: !Double, queue :: ![Ev], fin :: !(Maybe Finger), marks :: ![Mark], auto :: !Bool }

start00 :: World
start00 = redo (World lim0 1 1 (makePlan 1 160) (Res [] 0) [] machine0 0 0 0 [] Nothing [] True)

redo, reset :: World -> World
redo w = w { res = judgeAll (plan0 w) (lim w), sw = sweep (plan0 w) (lim w) (sel w) }
reset w = w { live = machine0, tm = 0, nextAt = 0, queue = [], fin = Nothing, marks = [] }

main :: IO ()
main = runSketch (sketch "113-00 Press, move, release" start00)
  { skBack = col milk
  , skStart = \_ -> printSelfTest selfTest >> pure start00
  , skStep = \_ dt w -> pure (step (frameDt dt * 1000) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "state-machine" env (scene env w) >> pure w
      k -> pure (onEvent env ev k w) }

step :: Double -> World -> World
step dt w0 = settle (if auto w0 then playQ (newTry preset) else w1)
  where
    w1 = w0 { clock = clock w0 + dt, tm = tm w0 + dt }
    preset = let (l, s) = at' shows' (floorI (clock w1 / 9000) `mod` 4) (lim0, 1) in if l == lim w1 && s == sel w1 then w1 else redo w1 { lim = l, sel = s }
    newTry w | null (queue w) && tm w > nextAt w = case drop ((floorI (clock w / 1600) * 5 + 3) `mod` max 1 (length (plan0 w))) (plan0 w) of
                 (p : _) | (e0 : _) <- evs p -> let q = [ e { evT = evT e + tm w + 150 } | e <- evs p ] in w { queue = q, nextAt = maxOf (map evT q) + 750, fin = Just (Finger (want p) (evP e0) False) }
                 _ -> w
             | otherwise = w
    playQ w = case queue w of { (e : r) | evT e <= tm w -> playQ (doAct e w { queue = r }); _ -> w }
    settle w = let (m, o) = timers (lim w) (tm w) (live w) in addAns o w { live = m, marks = dropWhile (\k -> tm w - markT k > 6000) (marks w) }

markT :: Mark -> Double
markT k = case k of { Edge _ t -> t; Ans t _ -> t }

addAns :: [Out] -> World -> World
addAns o w = w { marks = marks w ++ [ Ans t k | (k, t) <- o ] }

doAct :: Ev -> World -> World                 -- 出来事を 1 つ、状態機械に入れる
doAct e w = addAns o w { live = m, marks = marks w ++ [ Edge (act e == Dn) (evT e) | act e /= Mv ], fin = fmap (\f -> f { fAt = evP e, fDown = act e == Dn || (fDown f && act e == Mv) }) (fin w) }
  where (m, o) = feed (lim w) (live w) e

padOf :: Env -> (Float, Float, Float, Float)
padOf env = (x + 26, y + h - s - 40, s, s)
  where { (x, y, w, h) = plateOf env; s = min (h * 0.42) (w * 0.32) }

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w
  | Just p <- clickOf env ev = if not (inBox p (padOf env)) then w else
      let w1 = if auto w then reset w { auto = False } else w in doAct (Ev Dn (tm w1) (ptOf p)) w1 { fin = Just (Finger 0 (ptOf p) True) }
  | motionOf ev, held = let (a, b) = ptOf (mouseP env) in doAct (Ev Mv (tm w) (clampv a 0 200, clampv b 0 200)) w
  | releaseOf ev, held = doAct (Ev Up' (tm w) (maybe (0, 0) fAt (fin w))) w
  | otherwise = case k of
      Ch 'a' -> w { auto = not (auto w) }
      Ch 'r' -> start00
      Ch 'n' -> redo m { seed = seed w + 1, plan0 = makePlan (seed w + 1) 160 }
      ArrL -> redo m { lim = change (-1) }
      ArrR -> redo m { lim = change 1 }
      _ | digitOf k >= 1 && digitOf k <= 3 -> redo m { sel = digitOf k - 1 }
      _ -> w
  where
    held = not (auto w) && maybe False fDown (fin w)
    m = w { auto = False }
    change d = let (_, _, top, by) = limInfo (sel w) in setLim (sel w) (clampv (limOf (sel w) (lim w) + d * by) by top) (lim w)
    (px, py, pw, ph) = padOf env
    ptOf (a, b) = (f2d ((a - px) / pw) * 200, f2d ((b - py) / ph) * 200)

scene :: Env -> World -> Picture
scene env w = view env (
  [ milkBg env
  , hudTitle env "Press, move, release" "1-3 choose a limit   LEFT RIGHT value   PRESS THE PAD try it yourself   N another 160 trials   A auto   R restart   S save"
  , boardBox x y wd h (                       -- ---- 状態の図
      [ link Idle Pressed "press" 0 (-10), link Pressed Moving ("moves over " ++ num (lMove l) ++ " px") (-6) (-18), link Pressed Holding ("after " ++ num (lHold l) ++ " ms") (-4) 30
      , link Pressed Wait2 "release" 38 6, link Wait2 Idle ("after " ++ num (lGap l) ++ " ms") (-66) 24, link Wait2 Press2 "press" 0 (-10) ]
      ++ [ Pictures ([ softDot a b 105 lemon 0.55 | on ] ++ [glassKey (a - 68) (b - 24) 136 48 (if on then 1 else 0) 22, sayFit nm a (b + 6) ink 16 C 122]) | (s, nm) <- names, let { (a, b) = pos s; on = st (live w) == s } ]
      ++ [ say "-> drag" (xx 0.8) (yy 0.07 + 44) lemon 14 C, say "-> long press" (xx 0.8) (yy 0.2 + 44) lemon 14 C, say "release -> double press" (xx 0.8) (yy 0.37 + 44) lemon 14 C, say "-> click" (xx 0.12) (yy 0.37) lemon 14 C ]
      -- ---- パッドと指
      ++ [ roundA 34 pale 16 px py s s, frameR 1.5 (mixCol (12, 58, 65) pale 0.5) 16 px py s s, say "Touch pad (press here)" px (py - 10) pale 14 L ]
      ++ maybe [] finger (fin w)
      -- ---- 信号の帯
      ++ [ say "pressed / released (last 4 s)" bx (py - 10) pale 14 L, seg 70 1 pale bx lo (bx + bw) lo, lineP 3 lemon band ]
      ++ zipWith answer [0 ..] [ (tx, k) | Ans t k <- marks w, let tx = tX t, tx >= bx + 40 ]
      ++ [ sayFit "copper line = the moment of the answer; a click has to wait" bx (py + s + 24) pale 14 L bw ])
  -- ---- 右：境目と、取り違えの表
  ] ++ [ Pictures [putSide rx rw yk c 15 (show (k + 1) ++ "  " ++ nm) c 15 (num (limOf k l) ++ " " ++ unit), hbar rx (yk + 9) rw 9 (limOf k l / top) (if sel w == k then copper else teal)]
       | k <- [0 .. 2], let { (nm, unit, top, _) = limInfo k; yk = 112 + i2f k * 50; c = if sel w == k then copper else ink } ]
  ++ [ say "wanted (rows), machine's answer (columns)" rx 268 ink 14 L ]
  ++ [ say nm (rx + 88 + cw * (i2f i + 0.5)) 300 dimc 14 C | (i, nm) <- ixs ["click", "drag", "long", "double", "other"] ]
  ++ [ Pictures (sayFit (at' kinds i "") rx (328 + i2f i * 30) ink 14 L 86 : [ Pictures [roundA 255 (mixCol panelc (if i == j then teal else copper) (i2d v / 40)) 5 (rx + 88 + cw * i2f j + 2) (310 + i2f i * 30) (cw - 4) 26, say (show v) (rx + 88 + cw * (i2f j + 0.5)) (328 + i2f i * 30) (if v > 20 then panelc else ink) 14 C] | (j, v) <- ixs r ]) | (i, r) <- ixs (tab (res w)) ]
  ++ [ say ("mistaken " ++ fmtN (bad (res w) * 100) 0 ++ " %  (160 synthetic trials)") rx 462 badc 16 L
     , plotAxes g (selName ++ " [" ++ selUnit ++ "]") "share of mistakes" [0, selTop / 2, selTop] [0, 0.5, 1], drawCurve g teal 3 (sw w), seg 255 2 copper (gX g (limOf (sel w) l)) (gy g) (gX g (limOf (sel w) l)) (gy g + gh g)
     , autoBadge env (auto w), drawSelfTest env ])
  where
    (x, y, wd, h) = plateOf env
    (rx, rw) = sideOf env
    l = lim w
    num v = fmtN v 0
    (selName, selUnit, selTop, _) = limInfo (sel w)
    cw = (rw - 88) / 5
    g = G (rx + 34) 502 (rw - 40) (max 60 (envH env - 502 - 92)) 0 selTop 0 1
    xx u = x + wd * u
    yy v = y + h * v
    names = [(Idle, "waiting"), (Pressed, "pressed"), (Moving, "moving"), (Holding, "holding"), (Wait2, "wait for 2nd"), (Press2, "2nd press")]
    pos s = case s of { Idle -> (xx 0.12, yy 0.13); Pressed -> (xx 0.4, yy 0.13); Moving -> (xx 0.8, yy 0.07); Holding -> (xx 0.8, yy 0.2); Wait2 -> (xx 0.4, yy 0.37); Press2 -> (xx 0.8, yy 0.37) }
    link a b s lx ly = Pictures [seg 255 3 c x1 y1 x2 y2, Color (col c) (Polygon [(x2 + ux * 5, y2 + uy * 5), (x2 - ux * 9 - uy * 6, y2 - uy * 9 + ux * 6), (x2 - ux * 9 + uy * 6, y2 - uy * 9 - ux * 6)]), say s ((x1 + x2) / 2 + lx) ((y1 + y2) / 2 + ly) pale 14 C]
      where
        c = if st (live w) == b then lemon else (206, 132, 82)
        ((ax, ay), (qx, qy)) = (pos a, pos b)
        d = max 1 (dist2 (ax, ay) (qx, qy))
        (ux, uy) = ((qx - ax) / d, (qy - ay) / d)
        ra = min (70 / max 0.01 (abs ux)) (27 / max 0.01 (abs uy))
        (x1, y1, x2, y2) = (ax + ux * ra, ay + uy * ra, qx - ux * (ra + 5), qy - uy * (ra + 5))
    (px, py, s, _) = padOf env
    toPad (a, b) = (px + d2f a / 200 * s, py + d2f b / 200 * s)
    finger f = [ ringAt 255 2 copper ox oy (2 * d2f (lMove l) * s / 200) | fDown f, let (ox, oy) = toPad (p0 (live w)) ] ++ [ uncurry fingerAt (toPad (fAt f)) (fDown f) 1 ] ++ [ say ("wanted: " ++ at' kinds (fWant f) "") px (py + s + 24) pale 14 L | auto w ]
    bx = px + s + 40
    bw = x + wd - 26 - bx
    (lo, hi) = (py + 116, py + 72)
    tX t = bx + bw * (1 - d2f (tm w - t) / 4000)
    band = let es = [ (max bx (min (bx + bw) (tX t)), if d then hi else lo) | Edge d t <- marks w ]; vs = lo : map snd es in (bx, lo) : concat [ [(tx, v0), (tx, v)] | ((tx, v), v0) <- zip es vs ] ++ [(bx + bw, foldl' (\_ v -> v) lo vs)]
    answer i (tx, k) = Pictures [seg 255 2 copper tx (hi - 14) tx (lo + 24), say (at' kinds k "") (min tx (bx + bw - 44)) (lo + 44 + 20 * i2f (i `mod` 3)) pale 15 C]

-- ---------- やってみよう ----------
-- 1. パッドを、1 回・2 回・長く押す・動かす。銅の線（答えが決まった時）は、指を離してからどれだけ遅れる？
-- 2. 3 の間を 100 ミリ秒にすると、二度押しはどこへ行く？ 長くすると、クリックの返事はどうなる？
-- 3. ★ lim0 を変えて、取り違えがいちばん少ない組み合わせをさがそう。それは、だれにとっても同じ？
-- 4. 「動かしてから長く止まる」は、いまの機械では何になる？ 新しい状態を足すなら、St のどこ？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("作った信号を正しく見分ける：短く押す・動かす・長く押す・2 回押す", lab (press 0 100 (1, 1) (50, 50)) == [0] && lab (press 0 400 (60, 0) (50, 50)) == [1] && lab (press 0 900 (1, 0) (50, 50)) == [2] && lab (tap1 ++ press 250 100 (0, 0) (52, 50)) == [3])
  , ("間が空きすぎ・場所が遠いと、二度押しではなくクリック 2 回", lab (tap1 ++ press 450 100 (0, 0) (50, 50)) == [0, 0] && lab (tap1 ++ press 250 100 (0, 0) (150, 50)) == [0, 0])
  , ("でたらめな 400 回でも、どの「押す」もちょうど 1 つの答えに入る（二度押しは 2 回ぶん）", cnt 0 + cnt 1 + cnt 2 + 2 * cnt 3 == 400 && all (\k -> cnt k > 5) [0 .. 3])
  , ("答えは時刻の順に出る（時間切れを、次の出来事より先に片づける）", and (zipWith (\a b -> snd b >= snd a) outs (drop 1 outs)))
  , ("こまめに時計を見ても、出来事のときだけ見ても、答えと時刻は同じ", length often == length outs && and (zipWith (\a b -> fst a == fst b && near (snd a) (snd b) 1e-6) often outs))
  , ("境目ちょうど（500 ミリ秒）は長押し、少し短ければクリック", lab (press 0 500 (0, 0) (0, 0)) == [2] && lab (press 0 499 (0, 0) (0, 0)) == [0])
  , ("はじめの境目では、合成の 160 回の取り違えが 1 割より少ない。間を 100 ミリ秒にすると、二度押しの半分以上を取りのがす", bad a5 < 0.1 && dbl (judgeAll p5 (Lim 10 500 100)) < 20 && dbl a5 > 30) ]
  where
    lab = judge lim0
    tap1 = press 0 100 (0, 0) (50, 50)
    (tEnd, allEv) = withSeed 77 (foldM (\(t, acc) _ -> do { u <- rndRange 20 700; big <- rnd; r <- if big < 0.3 then rndRange 0 90 else rndRange 0 9; d <- rndRange 30 900; x <- rndRange 0 60; pure (t + u + d, acc ++ press (t + u) d (r, 0) (x, 0)) }) (0, []) [1 .. 400 :: Int])
    outs = runAll lim0 allEv
    cnt k = length (filter ((== k) . fst) outs)
    often = go machine0 allEv 0
    go m es s | s >= tEnd + 2000 = []
              | otherwise = let { (now, later) = span ((<= s) . evT) es; (m1, o1) = foldl' (\(q, o) e -> let (q', o') = feed lim0 q e in (q', o ++ o')) (m, []) now; (m2, o2) = timers lim0 s m1 } in o1 ++ o2 ++ go m2 later (s + 7)
    p5 = makePlan 5 160
    a5 = judgeAll p5 lim0
    dbl r = at' (at' (tab r) 3 []) 3 0

-- ==================================================
-- ここから下は「入力の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（電子部品とガラス：深い青緑の基板、銅の線、乳白のガラス、レモン色の信号）
type RGB = (Float, Float, Float)

milk, pale, ink, teal, copper, orange', lemon, plum, skyb, okc, badc, dimc, panelc, linec :: RGB
milk = (226, 237, 234)                        -- 背景（乳白のガラス）
pale = (222, 240, 236)                        -- 暗い所の文字
ink = (14, 50, 58)                            -- 文字
teal = (16, 108, 114)
copper = (184, 92, 44)
orange' = (244, 160, 108)                     -- 暗い所の銅色
lemon = (240, 214, 66)
plum = (126, 82, 140)
skyb = (56, 122, 178)
okc = (16, 116, 78)
badc = (192, 40, 46)
dimc = (76, 100, 104)
panelc = (247, 252, 250)
linec = (184, 207, 203)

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

-- 乳白のガラスの机（ふつうの大きさのときは 1 回だけ作って使いまわす）
milkBg :: Env -> Picture
milkBg env = if envW env == 1280 && envH env == 800 then milk1280 else milkOf (envW env) (envH env)

milk1280 :: Picture
milk1280 = milkOf 1280 800

milkOf :: Float -> Float -> Picture
milkOf w h = gradPoly 60 (0, 0) (w, h) (col . tone) [(0, 0), (w, 0), (w, h), (0, h)]
  where c0 = mixCol milk (255, 255, 255) 0.85
        c1 = mixCol milk (232, 242, 239) 0.2
        c2 = mixCol milk (176, 204, 200) 0.55
        tone t = if t < 0.5 then mixCol c0 c1 (t * 2) else mixCol c1 c2 (t * 2 - 1)

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ boxA 255 copper 0 20 12 26, say t 30 41 ink 21 L, sayFit s 30 66 dimc 14 L (envW env - 60) ]

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: back to auto)") (envW env - 40) (envH env - 14) (if on then copper else dimc) 14 R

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

motionOf, releaseOf :: Event -> Bool          -- マウスが動いた、左ボタンを離した
motionOf ev = case ev of { EventMotion _ -> True; _ -> False }
releaseOf ev = case ev of { EventKey (MouseButton LeftButton) Up _ _ -> True; _ -> False }

mouseP :: Env -> (Float, Float)               -- いまのマウスの位置（p5.js の mouseX, mouseY）
mouseP env = mouseXY env (envMouse env)

plateOf :: Env -> (Float, Float, Float, Float)   -- 左の基板の、左・上・幅・高さ
plateOf env = (40, 90, envW env * 0.6, envH env - 138)

sideOf :: Env -> (Float, Float)               -- 右の列の、左の端と幅
sideOf env = let x = 40 + envW env * 0.6 + 46 in (x, envW env - x - 40)

putSide :: Float -> Float -> Float -> RGB -> Float -> String -> RGB -> Float -> String -> Picture   -- 左に名前、右に値
putSide rx rw y c1 s1 a c2 s2 b = Pictures [sayFit a rx y c1 s1 L (rw - textW b (max 14 s2) - 8), say b (rx + rw) y c2 s2 R]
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
-- ---- 絵の道具：基板・ガラスのボタン・指・矢印
boardBox :: Float -> Float -> Float -> Float -> [Picture] -> Picture      -- 基板の上に絵 ps を描く
boardBox x y w h ps = Pictures (bg : ps ++ [frameR 1.5 linec 16 x y w h])
  where bg = if abs (x - 40) + abs (y - 90) + abs (w - 768) + abs (h - 662) < 0.1 then boardBig else boardBg x y w h

boardBig :: Picture                           -- ふつうの大きさのときは、1 回だけ作って使いまわす
boardBig = boardBg 40 90 768 662

boardBg :: Float -> Float -> Float -> Float -> Picture   -- 深い青緑の板と、銅の配線、はんだの点
boardBg x y w h = Pictures [ gradPoly 40 (x, y) (x + w, y + h) (col . mixCol (16, 76, 82) (6, 40, 48)) (roundPts 16 x y w h), clipBox x y w h 16 (concatMap wire [0 .. 8]) ]
  where
    wire :: Int -> [Picture]
    wire i = [ linePA 43 3 cu [(x - 5, b), (a, b), (a + 39, b + d * 39), (a + 39, if d > 0 then y + h + 5 else y - 5)], dotA 61 cu a b 12 ]
      where { a = x + w * d2f (fmod (i2d i * 0.618 + 0.05) 1); b = y + h * d2f (fmod (i2d i * 0.382 + 0.12) 1); d = if odd i then 1 else -1 }
    cu = (206, 132, 82)

glassKey :: Float -> Float -> Float -> Float -> Double -> Float -> Picture   -- ガラスのボタン（on = 光り方 0〜1、r = 角のまるみ）
glassKey x y w h on r = Pictures (
  [ roundA (d2f (34 * on)) lemon (r + g) (x - g) (y - g) (w + 2 * g) (h + 2 * g) | on > 0.02, g <- [12, 9, 6, 3] ]
  ++ [ roundA 236 (mixCol (206, 228, 224) lemon on) r x y w h, roundA 110 (255, 255, 255) (r - 2) (x + 3) (y + 3) (w - 6) (max 2 (h * 0.3)) ])

fingerAt :: Float -> Float -> Bool -> Float -> Picture   -- ガラスごしに見る指先（down = 押している、s = 大きさ）
fingerAt x y down s = Pictures (
  (if down then [ softDot x y (46 * s) lemon 0.75, ringAt 255 2.5 lemon x y (42 * s) ] else [])
  ++ [ ell 60 (0, 20, 24) (x + 3) (y + (if down then 2 else 8)) (28 * s) (30 * s), ell (if down then 245 else 190) (238, 196, 160) x y (27 * s) (30 * s), ell 170 (255, 236, 220) x (y - 5 * s) (15 * s) (13 * s) ])

arrowCur :: Float -> Float -> Float -> RGB -> Picture    -- 矢印のカーソル（先が (x, y)）。へこんだ形なので、3 角と 4 角に分けて塗る
arrowCur x y s c = Pictures [ Color (col c) (Pictures (map (Polygon . map p) [[o, b, e], [o, e, k], [o, k, m], [e, f, g, k]])), lineP 1.6 ink (map p [o, b, e, f, g, k, m, o]) ]
  where { p (a, q) = (x + a * s, y + q * s); o = (0, 0); b = (0, 17); e = (4, 13.4); f = (7, 19.6); g = (9.8, 18.3); k = (6.9, 12.3); m = (12.3, 12) }

inBox :: (Float, Float) -> (Float, Float, Float, Float) -> Bool
inBox (px, py) (x, y, w, h) = px >= x && px <= x + w && py >= y && py <= y + h

dashA :: Float -> Float -> RGB -> Float -> Float -> [(Float, Float)] -> Picture   -- 点線の折れ線（線 on、すき間 off）
dashA a wt c on off = Pictures . go 0
  where
    go ph (p@(x1, y1) : q@(x2, y2) : rest)
      | l < 1e-4 = go ph (p : rest)
      | otherwise = [ seg a wt c (x1 + (x2 - x1) * u / l) (y1 + (y2 - y1) * u / l) (x1 + (x2 - x1) * v / l) (y1 + (y2 - y1) * v / l) | k <- [0 .. floor ((ph + l) / per) :: Int], let { u = max 0 (i2f k * per - ph); v = min l (i2f k * per + on - ph) }, v > u ] ++ go (wrapF per (ph + l)) (q : rest)
      where l = dist2 p q
    go _ _ = []
    per = on + off

roundLine :: Float -> RGB -> [(Float, Float)] -> Picture  -- 角のまるい太い折れ線
roundLine wt c ps = Pictures (lineP wt c ps : [ dotA 255 c x y wt | (x, y) <- ps ])

pieRing :: Float -> RGB -> Float -> Float -> Float -> Double -> Picture   -- 上から右まわりに、frac（0〜1）だけうまる輪（直径 d）
pieRing wt c x y d frac = if frac > 0.01 then linePA 255 wt c (arcPts x y d d (-pi / 2) (-pi / 2 + 2 * pi * min 1 frac)) else Blank

legend :: Float -> Float -> [(RGB, String)] -> Picture
legend x y its = Pictures [ Pictures [seg 255 3 c x yy (x + 18) yy, sayFit s (x + 26) (yy + 5) ink 14 L 360] | (i, (c, s)) <- ixs its, let yy = y + 20 * i2f i ]

minJerk :: Double -> Double                   -- なめらかな動き 0 → 1（10u³ − 15u⁴ + 6u⁵）
minJerk u0 = let u = clampv u0 0 1 in u * u * u * (10 - 15 * u + 6 * u * u)
-- ---- 点と線（計算は Double。線は Stroke = 点の並び）
type Pt = (Double, Double)
type Stroke = U.Vector Pt

hyp :: Pt -> Pt -> Double                     -- 2 点のへだたり
hyp (a, b) (c, d) = sqrt ((a - c) * (a - c) + (b - d) * (b - d))

mixPt :: Pt -> Pt -> Double -> Pt             -- 2 点のあいだ
mixPt (a, b) (c, d) u = (a + (c - a) * u, b + (d - b) * u)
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
drawSelfTest env = say (selfTestLine selfTest) 30 (envH env - 14) (if all snd selfTest then okc else badc) 14 L
