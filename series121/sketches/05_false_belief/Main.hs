-- ============================================
-- 05 知らないことを知る ─ 見ていない間に、柿が動いた。その人は、前の場所をさがすだろう。ロボットは「本当の場所」と「その人が思っている場所」を、別々の帳面に書く。
-- 決まりは 1 つ：その場で見た人の帳面だけを書きかえる。2 段目の帳面「A さんは、B さんがどう思っていると思うか」も、同じ決まりで書ける。
-- ずれている人にだけ、そっと教える。知っている人には、言わない。（ロボットが持つのは帳面で、人の心が見えるわけではない）
-- 1〜3 柿を動かす（ドラッグでも）　Z 青い人 出入り　X 紫の人 出入り　V 青い人が窓からのぞく　G 青い人がさがす　T 教える・だまる　N 別の話　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at, rose, arc, violet)
import qualified Art as A
import Control.Exception (try)
import Data.Bits (shiftR, xor, (.|.))
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (find, foldl')
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

boxes, whos :: [String]                       -- かご、木箱、つぼ／青い人、紫の人
boxes = ["basket", "crate", "jar"]
whos = ["Blue", "Purple"]

boxName :: Int -> String
boxName i = at' boxes i "?"

suits :: Int -> RGB
suits i = if i == 0 then aoi else sumire

data Ev = Put !Int !Int | Out !Int | In !Int | Window !Int | Look !Int !Int | Tell !Int | Seek !Int      -- だれが（2 はロボット）、どこに

tales :: [[Ev]]                               -- ★ 話の筋
tales =
  [ [Put 0 0, Out 0, Put 1 2, In 0, Seek 0]
  , [Put 1 1, Out 0, Put 1 0, Window 0, In 0, Seek 0]
  , [Put 0 2, Out 1, Out 0, Put 2 1, In 1, Seek 1, In 0, Seek 0] ]

-- ---- 帳面：whereIs = 本当の場所、own の i 番目 = i が思う場所、ofB の i 番目 = i が「もう 1 人」の思いとして持つ場所。−1 = わからない
data Mind = Mind { whereIs :: !Int, here :: [Bool], own, ofB :: [Int] } deriving Eq

mind0 :: Mind
mind0 = Mind 0 [True, True] [0, 0] [0, 0]

isHere :: Mind -> Int -> Bool
isHere m i = at' (here m) i False

setAt :: Int -> a -> [a] -> [a]
setAt i v = modifyAt i (const v)

event :: Mind -> Ev -> Mind                   -- できごとを 1 つ起こす
event m ev = case ev of
  Put _ b -> foldl' (\q i -> if isHere m i then q { own = setAt i b (own q), ofB = if isHere m (1 - i) then setAt i b (ofB q) else ofB q } else q) m { whereIs = b } [0, 1]
  Out i -> m { here = setAt i False (here m) }
  In i -> m { here = setAt i True (here m) }
  Window i -> if isHere m i then m else m { own = setAt i (whereIs m) (own m) }
  Look i b ->                                 -- 箱を開けて見る。中が見えるのは開けた人だけ
    let { o = 1 - i; mine = if whereIs m == b then b else if at' (own m) i (-1) == b then -1 else at' (own m) i (-1)
        ; theirs = if not (isHere m o) then at' (ofB m) o (-1) else if at' (own m) o (-1) == b then b else if at' (ofB m) o (-1) == b then -1 else at' (ofB m) o (-1) }
    in m { own = setAt i mine (own m), ofB = setAt o theirs (ofB m) }
  Tell i -> let { b = whereIs m; o = 1 - i; q = m { own = setAt i b (own m) } } in if isHere m o then q { own = [b, b], ofB = [b, b] } else q      -- ロボットが声に出して教える（その場の人は、みんな聞く）
  Seek _ -> m

data Hunt = Hunt { hWho :: !Int, hT :: !Double, stage, hBox :: !Int, tried :: ![Int] }      -- さがしているところ

data World = World { mind :: !Mind, tell :: !Bool, tale, atEv :: !Int, tick :: !Double, logs :: ![String], posX :: !(Maybe (Double, Double)), talk :: !String, dragging :: !Bool, hunt :: !(Maybe Hunt), fruit :: !(Maybe (Double, Double)), peek :: !Double, auto :: !Bool }   -- logs は新しい順

start05 :: World
start05 = begin (World mind0 True 0 0 0 [] Nothing "" False Nothing Nothing 0 True)

begin :: World -> World
begin w = w { mind = mind0, atEv = 0, tick = 0, logs = ["The persimmon is in the basket. Both see it"], talk = "", hunt = Nothing, fruit = Nothing, posX = Nothing }

act :: Ev -> World -> World                   -- できごとを起こして、書きとめる
act ev w = case ev of
  In i | isHere m i -> w
  Out i | not (isHere m i) -> w
  Seek i -> let q = if isHere m i then w else act (In i) w in q { hunt = Just (Hunt i 0 0 0 []), talk = "" }
  _ -> w { mind = m', logs = take 9 (note : logs w), peek = case ev of { Window _ -> 1.8; _ -> peek w } }
  where
    m = mind w
    m' = event m ev
    nm i = at' whos i "Robot"
    note = case ev of
      Put i b -> nm i ++ " puts the persimmon in the " ++ boxName b
      Out i -> nm i ++ " leaves the room"
      In i -> nm i ++ " comes back"
      Window i -> nm i ++ " peeks through the window"
      Look i b -> nm i ++ " opens the " ++ boxName b
      Tell _ -> "Robot: it is in the " ++ boxName (whereIs m')
      Seek _ -> ""

search :: Double -> World -> World            -- さがす：思っている箱へ行く。教える設定なら、ずれている人にだけ先に言う
search dt w = case hunt w of
  Nothing -> w
  Just s0
    | stage s == 0 && hT s > 0.9 -> if tell w && b /= whereIs (mind w)
        then (act (Tell i) w) { talk = "It moved to the " ++ boxName (whereIs (mind w)), hunt = Just s { hT = -0.9, stage = 1 } }
        else w { talk = if b == whereIs (mind w) then "(knows it: no need to speak)" else "(mistaken: will try the " ++ boxName b ++ ")", hunt = Just s { stage = 1 } }
    | stage s == 1 && hT s > 1.9 -> let q = if b >= 0 then b else fromMaybe 0 (find (`notElem` tried s) [0 .. 2]) in (act (Look i q) w) { hunt = Just s { hBox = q, tried = tried s ++ [q], stage = 2, hT = 0 } }
    | stage s == 2 && hT s > 1.5 -> if whereIs (mind w) == hBox s then w { talk = "", hunt = Nothing } else w { hunt = Just s { stage = 1, hT = 0.8 } }
    | otherwise -> w { hunt = Just s }
    where { s = s0 { hT = hT s0 + dt }; i = hWho s; b = at' (own (mind w)) i (-1) }

main :: IO ()
main = runSketch (sketch "121-05 Knowing what they do not know" start05)
  { skBack = col washi
  , skStart = \_ -> printSelfTest selfTest >> pure start05
  , skStep = \env dt w -> pure (glide env (frameDt dt) (step (frameDt dt) w))
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "false-belief" env (scene env w) >> pure w
      k -> pure (onKey k (onMouse env ev w)) }

step :: Double -> World -> World
step dt w0
  | not (auto w) || isJust (hunt w) = w
  | tick w + dt <= 2.1 = w { tick = tick w + dt }
  | (e : _) <- drop (atEv w) (at' tales (tale w `mod` 3) []) = act e w { tick = 0, atEv = atEv w + 1 }
  | otherwise = let k = tale w + 1 in begin w { tale = k, tell = if k `mod` 3 == 0 then not (tell w) else tell w }
  where w = search dt w0 { peek = max 0 (peek w0 - dt) }

goals :: Env -> World -> [Double]             -- 2 人が向かう所（画面の x）
goals env w = [ f2d (goal i) | i <- [0, 1] ]
  where
    (x, _, wd, _) = stageBox env
    goal i | not (isHere (mind w) i) = x + wd * (0.07 + 0.08 * i2f i)
           | Just s <- hunt w, hWho s == i, stage s == 2 || stage s == 1 && hT s > 0.4 = fst (spot env (max 0 (if stage s == 2 then hBox s else at' (own (mind w)) i 0))) - 34
           | otherwise = x + wd * (if i == 1 then 0.72 else 0.32)

glide :: Env -> Double -> World -> World      -- 人と柿を、少しずつ動かす
glide env dt w = w { posX = Just (go 0 g0, go 1 g1), fruit = Just fr }
  where
    (x, y, wd, h) = stageBox env
    (g0, g1) = case goals env w of { [a, b] -> (a, b); _ -> (f2d x, f2d x) }
    v = dt * f2d wd * 0.42
    go i g = let p = maybe g (if i == (0 :: Int) then fst else snd) (posX w) in if abs (g - p) < v then g else p + signum (g - p) * v
    (sx, sy) = spot env (whereIs (mind w))
    t = (f2d sx, f2d (sy - h * 0.2))
    (mx, my) = mouseP env
    fr | dragging w = (f2d mx, f2d my)
       | otherwise = let { (a, b) = fromMaybe t (fruit w); k = min 1 (dt * 6) } in (a + (fst t - a) * k, b + (snd t - b) * k)

put :: Int -> World -> World
put b w = act (Put (if isHere (mind w) 1 then 1 else if isHere (mind w) 0 then 0 else 2) b) w { hunt = Nothing }

onMouse :: Env -> Event -> World -> World
onMouse env ev w
  | Just (mx, my) <- clickOf env ev, Just (a, b) <- fruit w, sqrt ((mx - d2f a) ^ (2 :: Int) + (my - d2f b) ^ (2 :: Int)) < 34 = w { dragging = True, auto = False, hunt = Nothing }
  | releaseOf ev, dragging w = put (argMin [ f2d (abs (fst (spot env i) - fst (mouseP env))) | i <- [0 .. 2] ]) w { dragging = False }
  | otherwise = w

onKey :: Btn -> World -> World
onKey k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start05
  Ch 'z' -> inOut 0
  Ch 'x' -> inOut 1
  Ch 'v' -> act (Window 0) (act (Out 0) m { hunt = Nothing })
  Ch 'g' -> act (Seek 0) m
  Ch 't' -> m { tell = not (tell w) }
  Ch 'n' -> (begin w) { tale = (tale w + 1) `mod` 3, auto = True }
  _ | digitOf k >= 1 && digitOf k <= 3 -> put (digitOf k - 1) m
    | otherwise -> w
  where { m = w { auto = False }; inOut i = act (if isHere (mind w) i then Out i else In i) m { hunt = Nothing } }

-- ---- 画面
stageBox, bookBox :: Env -> Box
stageBox env = (30, 100, (envW env - 60) * 0.64, envH env - 140)
bookBox env = let w = envW env - 60 in (48 + w * 0.64, 100, w * 0.36 - 18, envH env - 140)

spot :: Env -> Int -> (Float, Float)          -- 箱の場所
spot env i = let (x, y, w, h) = stageBox env in (x + w * (0.4 + 0.2 * i2f i), y + h * 0.88)

scene :: Env -> World -> Picture
scene env w = view env
  [ shojiBg env, hudTitle env "Knowing what they do not know" "1-3 move it (or drag)   Z Blue in/out   X Purple in/out   V Blue peeks   G Blue searches   T tell / silent   N next story   A auto   R restart   S save"
  , stageP env w, book (bookBox env) w, autoBadge env (auto w), drawSelfTest env ]

persimmon :: Float -> Float -> Float -> Picture
persimmon x y s = Pictures (ell 255 kaki x y s (s * 0.86) : [ turnAt x (y - s * 0.36) (i * 1.57 + 0.4) [ell 255 koke (s * 0.13) 0 (s * 0.26) (s * 0.13)] | i <- [0 .. 3] ])

boxPic :: Int -> Float -> Float -> Float -> Bool -> Picture     -- かご・木箱・つぼ
boxPic i x y s open = Pictures ([ ell 40 kage (x + 6) y (s * 1.15) (s * 0.16) ] ++ pic ++
  [ if i < 2 then roundA 255 lid 3 (x - s * 0.54) (y - s * (0.68 + up)) (s * 1.08) (s * 0.12) else roundA 255 lid 3 (x - s * 0.28) (y - s * (0.84 + up)) (s * 0.56) (s * 0.1), say (boxName i) x (y + 24) ink 15 C ])
  where
    up = if open then 0.35 else 0
    c = at' [kir, mixCol kir ink 0.35, mixCol aoi ink 0.35] i kir
    lid = mixCol c panelc 0.25
    dk = mixCol c ink 0.3
    pic = case i of
      0 -> polyA 255 c [(x - s * 0.5, y - s * 0.55), (x + s * 0.5, y - s * 0.55), (x + s * 0.38, y), (x - s * 0.38, y)] : [ seg 255 1.5 dk (x - s * (0.5 - 0.025 * k)) (y - s * 0.55 + k * s * 0.11) (x + s * (0.5 - 0.025 * k)) (y - s * 0.55 + k * s * 0.11) | k <- [1 .. 4] ] ++ [ seg 255 1.5 dk (x + k * s * 0.13) (y - s * 0.55) (x + k * s * 0.1) y | k <- [-3 .. 3] ]
      1 -> [ roundA 255 c 3 (x - s * 0.5) (y - s * 0.6) s (s * 0.6), seg 255 1.5 (mixCol c ink 0.35) (x - s * 0.5) (y - s * 0.3) (x + s * 0.5) (y - s * 0.3) ]
      _ -> [ ell 255 c x (y - s * 0.34) (s * 0.92) (s * 0.7), roundA 255 c 3 (x - s * 0.24) (y - s * 0.76) (s * 0.48) (s * 0.16) ]

think :: Float -> Float -> Float -> Int -> RGB -> String -> Picture     -- 頭の中の影：思っている箱に、柿
think x y w b c ttl = Pictures (
  [ roundA 235 panelc (h * 0.4) (x - w / 2) (y - h) w h, ell 235 panelc (x - 6) (y + 8) 13 11, ell 235 panelc (x - 2) (y + 19) 7 6, say ttl x (y - h + 18) c 14 C ]
  ++ concat [ [ if i == 2 then ell 80 kage px (py - w * 0.045) (w * 0.13) (w * 0.12) else roundA 80 kage (if i == 1 then 1 else 4) (px - w * 0.075) (py - w * 0.1) (w * 0.15) (w * 0.1) ] ++ [ persimmon px (py - w * 0.13) (w * 0.1) | i == b ] | i <- [0 .. 2 :: Int], let { px = x + i2f (i - 1) * w * 0.27; py = y - h * 0.16 } ]
  ++ [ say "?" x (y - h * 0.42) c 18 C | b < 0 ])
  where h = w * 0.42

stageP :: Env -> World -> Picture
stageP env w = Pictures (
  [ sheet x y wd h "", clipBox (x + 10) (y + 10) (wd - 20) (h - 20) 4 (
      [ boxA 255 (205, 218, 224) x y (wd * 0.24) h ] ++ [ ell 150 koke (x + 14 + i2f i * 26) (fl + 4) 60 (40 + 13 * i2f (i `mod` 3)) | i <- [0 .. 5 :: Int] ]
      ++ [ boxA 255 (192, 200, 170) x fl (wd * 0.24) h, boxA 255 (236, 230, 216) wall y wd h, boxA 255 (214, 208, 180) wall fl wd h, boxA 255 dark (wall - 5) y 10 h, boxA 255 dark wall (y + h * 0.1) wd 7, boxA 255 dark wall (fl - 3) wd 5, boxA 255 (205, 218, 224) wx wy (wd * 0.2) (h * 0.2) ]
      ++ [ personSide (wx + wd * 0.1) (wy + h * 0.4) (s * 1.02) aoi 0 Nothing | peek w > 0 ]
      ++ [ boxA 255 dark (wx - 5) (wy - 6) (wd * 0.2 + 10) 7, boxA 255 dark (wx - 5) wy 6 (h * 0.2), boxA 255 dark (wx + wd * 0.2 - 1) wy 6 (h * 0.2), boxA 255 (236, 230, 216) (wx - 20) (wy + h * 0.2) (wd * 0.24) (fl - 3 - wy - h * 0.2), boxA 255 dark (wx - 5) (wy + h * 0.2) (wd * 0.2 + 10) 8 ]) ]
  ++ [ personSide (d2f px) (fy i) s (suits i) (if mv then (if g > px then 1 else -1) else if isHere m i then (if i == 1 then -1 else 1) else -1) (if mv then Just (px * 0.09) else Nothing) | (i, px, g) <- ps, i /= 0 || peek w <= 0, let mv = abs (g - px) > 1 ]
  ++ [ robotSide (x + wd * 0.9) (fl + 14) (h * 0.24) (-1) 0.85 ]
  ++ [ boxPic i sx sy (h * 0.12) (maybe False (\q -> stage q == 2 && hBox q == i) (hunt w) || dragging w && abs (fst (mouseP env) - sx) < wd * 0.09) | i <- [0 .. 2], let (sx, sy) = spot env i ]
  ++ [ q | Just (a, b) <- [fruit w], q <- [persimmon (d2f a) (d2f b) (h * 0.062), ringAt 255 1.5 kakid (d2f a) (d2f b) (h * 0.09)] ]
  ++ [ think (max (x + 74) (min (x + wd - 70) (d2f px + (if isHere m i then 0 else if i == 1 then 40 else 6)))) (fy i - s - 22 - (if isHere m i then 0 else i2f i * 74)) 128 (at' (own m) i (-1)) (suits i) (at' whos i "" ++ " thinks") | (i, px, _) <- ps, i /= 0 || peek w <= 0 ]
  ++ [ sayTag env (talk w) (x + wd * 0.86) (fl + 6 - h * 0.23) ink palk | not (null (talk w)), isJust (hunt w) ]
  ++ [ say "ring = the real place (hidden from people)" (x + wd - 22) (y + h - 18) dimc 14 R ])
  where
    (x, y, wd, h) = stageBox env
    m = mind w
    fl = y + h * 0.76
    wall = x + wd * 0.22
    s = h * 0.36
    dark = mixCol ink kir 0.35
    (wx, wy) = (x + wd * 0.42, y + h * 0.16)
    gs = goals env w
    ps = [ (i, maybe g (if i == 0 then fst else snd) (posX w), g) | (i, g) <- ixs gs ]
    fy i = fl + (if isHere m i && maybe False (\q -> hWho q == i && (stage q == 2 || stage q == 1 && hT q > 0.4)) (hunt w) then 10 else 6)

book :: Box -> World -> Picture
book (x, y, w, h) st = Pictures (
  [ sheet x y w h "The robot's notebook" ] ++ [ say n (x + 18 + (i2f i + 0.5) * bw) y0 dimc 14 C | (i, n) <- ixs boxes ]
  ++ concat [ [ say n (x + 18) (yy + 12) c 14 L ] ++ [ say "mismatch" (x + w - 18) (yy + 12) badc 14 R | bad ]
              ++ concat [ [ roundA 255 (if r > 0 then (240, 238, 232) else panelc) 3 l (yy + 18) (bw - 6) (rh - 26), frameR 1 (if bad then badc else linec) 3 l (yy + 18) (bw - 6) (rh - 26) ]
                          ++ [ if r == 0 then persimmon (l + bw / 2 - 3) (yy + 5 + rh / 2) (min 26 (rh - 32)) else ell 170 kage (l + bw / 2 - 3) (yy + 5 + rh / 2) (min 26 (rh - 32)) (min 26 (rh - 32) * 0.86) | i == b ] | i <- [0 .. 2], let l = x + 21 + i2f i * bw ]
              ++ [ say "does not know" (x + w / 2) (yy + 9 + rh / 2) dimc 14 C | b < 0 ]
            | (r, (n, b, c)) <- ixs rows, let { yy = y0 + 14 + i2f r * rh; bad = r > 0 && b /= (if r < 3 then whereIs m else at' (own m) (if r == 3 then 1 else 0) 0) } ]
  ++ [ roundA 255 (if tell st then palk else (232, 230, 224)) 4 (x + 14) y2 (w - 28) 30, sayFit (if tell st then "T telling: speaks only to a mistaken person" else "T silent: only predicts where they will look") (x + 24) (y2 + 20) (if tell st then kakid else dimc) 14 L (w - 46), say "Events" (x + 18) (y2 + 56) ink 14 L ]
  ++ [ sayFit s (x + 18) (y2 + 77 + i2f i * 19) (if i == length ls - 1 then ink else dimc) 14 L (w - 36) | (i, s) <- ixs ls ])
  where
    m = mind st
    bw = (w - 36) / 3
    rh = min 62 (h * 0.105)
    y0 = y + 48
    y2 = y0 + 30 + 5 * rh
    ls = reverse (take (max 1 (floor ((y + h - y2 - 66) / 19))) (logs st))
    rows = [ ("The real place", whereIs m, ink), ("Where Blue thinks it is", at' (own m) 0 0, aoid), ("Where Purple thinks it is", at' (own m) 1 0, sumire), ("Blue's idea of Purple's thought", at' (ofB m) 0 0, aoid), ("Purple's idea of Blue's thought", at' (ofB m) 1 0, sumire) ]

-- ---------- やってみよう ----------
-- 1. Z で青い人を外へ出し、3 で柿をつぼへ。Z でもどして G。青い人は、どこを開ける？
-- 2. 同じことを、V（窓からのぞく）を入れてやってみよう。青い人はもう知っている。紫の人の帳面は？
-- 3. T でだまるにすると、ロボットは予想だけする。教えるのと、だまって見ているの、どちらがいつ親切？
-- 4. 「知っていることを言われる」と、どんな感じがする？ ロボットが何でも言わない方がよい場面は？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("見ていない間に動くと、その人の思いだけがずれる", let a = run [Put 0 0, Out 0, Put 1 2] in own a == [0, 2] && whereIs a == 2)
  , ("窓から見ると、ずれは消える", take 1 (own c) == [2])
  , ("そっと見たときは、紫の人の「青い人の思い」は古いまま", at' (ofB c) 1 9 == 0 && take 1 (own c) == [2])
  , ("動かしてもどしたなら、見ていなくても思いは当たっている", let q = run [Out 0, Put 1 2, Put 1 0] in take 1 (own q) == [whereIs q])
  , ("思いは、いつも「最後に見た場所」（400 の話、4800 のできごと）", and [ a | (a, _, _, _) <- rs ] && sum [ n | (_, n, _, _) <- rs ] > 500)
  , ("教えたあとは、本当の場所と同じになる", and [ t | (_, _, t, _) <- rs ])
  , ("思っていた箱が空なら「わからない」に変わる", and [ l | (_, _, _, l) <- rs ])
  , ("予想のために帳面をためし書きしても、元の帳面は変わらない", let { m = run [Out 1]; tryOut = event m (Put 0 2) } in tryOut /= m && m == Mind 0 [True, False] [0, 0] [0, 0]) ]
  where
    run = foldl' event mind0
    c = run [Out 0, Put 1 2, Window 0]
    rs = withSeed 15 (replicateR 400 (go (12 :: Int) mind0 [0, 0] True (0 :: Int)))
    go i m lastS ok seen
      | i <= 0 = pure (ok, seen, take 1 (own (event m (Tell 0))) == [whereIs m], let { b = at' (own m) 0 0; z = at' (own (event m (Look 0 b))) 0 9 } in if b == whereIs m then z == b else z == -1)
      | otherwise = do
          w <- rndInt 2
          t <- rndInt 4
          e <- if t == 0 then pure (if isHere m w then Out w else In w) else if t == 3 then pure (Window w) else Put 2 <$> rndInt 3
          let { m' = event m e; last' = case e of { Put _ b -> [ if h then b else v | (h, v) <- zip (here m') lastS ]; Window j | not (isHere m' j) -> setAt j (whereIs m') lastS; _ -> lastS } }     -- その人が最後に見た場所
          go (i - 1) m' last' (ok && own m' == last') (if take 1 (own m') /= [whereIs m'] then seen + 1 else seen)

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（障子と影：紙の白、うすずみ、柿色 = ロボット、青ねずみ = 人）
type RGB = (Float, Float, Float)

washi, panelc, ink, dimc, linec, kaki, kakid, palk, aoi, aoid, pala, koke, sumire, karashi, kage, kir, okc, badc :: RGB
washi = (233, 230, 222)                       -- 障子紙
panelc = (252, 250, 245)                      -- 白い紙
ink = (44, 46, 58)                            -- すみ（文字）
dimc = (94, 95, 106)                          -- うすずみ（小さい文字）
linec = (213, 209, 199)
kaki = (228, 130, 68)                         -- 柿色（ロボット）
kakid = (162, 74, 20)
palk = (249, 222, 200)
aoi = (88, 114, 150)                          -- 青ねずみ（人）
aoid = (48, 74, 112)
pala = (212, 221, 234)
koke = (120, 144, 100)                        -- こけ、すみれ、からし
sumire = (146, 108, 140)
karashi = (196, 158, 78)
kage = (66, 72, 94)                           -- 影
kir = (196, 164, 124)                         -- 木
okc = (40, 108, 78)                           -- よい、だめ
badc = (178, 46, 46)

five :: Int -> RGB                            -- 行き先や品を見分ける 5 色
five i = at' [kaki, aoi, koke, sumire, karashi] (i `mod` 5) kaki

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

-- 時間のかかる絵を、名前をつけて取っておく（同じ大きさなら 1 回だけ作る。40 枚まで）
picBox :: IORef [(String, Picture)]
picBox = unsafePerformIO (newIORef [])
{-# NOINLINE picBox #-}

keepPic :: String -> Picture -> Picture
keepPic k p = unsafePerformIO (atomicModifyIORef' picBox (\m -> case lookup k m of { Just q -> (m, q); Nothing -> (take 40 ((k, p) : m), p) }))
{-# NOINLINE keepPic #-}

-- 障子ごしの光：紙、組子の影、枝の影（1 回だけ作って取っておく）
shojiBg :: Env -> Picture
shojiBg env = keepPic (show ("shoji", w, h)) (Pictures (
  [ gradPoly 26 (0, 0) (w, h) (\t -> col (mixCol (253, 250, 240) (213, 214, 215) t)) [(0, 0), (w, 0), (w, h), (0, h)] ]
  ++ [ boxA 19 kage (w * (0.045 + i2f i / 11)) 0 7 h | i <- [0 .. 10 :: Int] ]
  ++ [ boxA 19 kage 0 (24 + i2f i * h / 5.6) w 6 | i <- [0 .. 5 :: Int] ] ++ twig (w + 10) (h * 0.02) 2.75 (w * 0.12) 13))
  where
    (w, h) = (envW env, envH env)
    twig x y a l wt
      | l < 24 = []
      | otherwise = let { x2 = x + l * cos a; y2 = y + l * sin a } in seg 14 wt kage x y x2 y2 : [ Translate x2 y2 (Rotate (negate (a + 0.5) * 180 / pi) (Scale 1 (6 / 17) (Color (colA 14 kage) (disc 17)))) | l < 30 ]
                    ++ twig x2 y2 (a + 0.5) (l * 0.66) (wt * 0.66) ++ twig x2 y2 (a - 0.32) (l * 0.8) (wt * 0.66)

-- 左上の見出し（小さな障子の印）と操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures ([ boxA 255 ink 28 20 22 26 ] ++ [ boxA 255 (if i == 3 then kaki else panelc) (30.5 + i2f (i `mod` 2) * 9) (22.5 + i2f (i `div` 2) * 11) 8 10 | i <- [0 .. 3 :: Int] ]
  ++ [ say t 60 41 ink 21 L, sayFit s 30 66 dimc 14 L (envW env - 60) ])

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 206) (envH env - 14) (if on then kakid else dimc) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> Picture     -- 1 枚の白い紙と、やわらかい影（最後は見出し）
sheet x y w h ttl = Pictures [ roundA 22 kage 4 (x + 7) (y + 8) w h, roundA 26 kage 4 (x + 3) (y + 4) w h, roundA 255 panelc 4 x y w h, if null ttl then Blank else sayFit ttl (x + 16) (y + 25) ink 15 L (w - 28) ]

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
-- ---- 絵の道具：人（青ねずみ）とロボット（あんどんの形）。Top = 上から、Side = 横から。th = 向き（ラジアン）
personTop :: Float -> Float -> Double -> Float -> RGB -> Maybe Double -> Picture     -- k = 1 m のピクセル数、最後は足の動き
personTop x y th k c gait = Pictures [ castShade x y (0.18 * k), turnAt x y th (
  [ ell 255 ink (s * q) (s * 0.09 * k * (-1)) (0.24 * k) (0.1 * k) | Just g <- [gait], let q = d2f (sin g) * 0.14 * k, s <- [1, -1] ]
  ++ [ ell 255 c 0 0 (0.29 * k) (0.54 * k), ell 255 (56, 52, 56) (0.01 * k) 0 (0.25 * k) (0.24 * k), triA 255 panelc (0.22 * k) 0 (0.1 * k) (-0.06 * k) (0.1 * k) (0.06 * k) ]) ]

castShade :: Float -> Float -> Float -> Picture       -- 上から見た影
castShade x y r = polyA 51 kage ([ p (a0 + pi / 2 + i2f i * pi / 8) 0 | i <- [0 .. 8 :: Int] ] ++ [ p (a0 - pi / 2 + i2f i * pi / 8) 1 | i <- [0 .. 8 :: Int] ])
  where { a0 = atan2 1.8 2.6; p a t = (x + t * r * 2.6 + 0.85 * r * cos a, y + t * r * 1.8 + 0.85 * r * sin a) }

robotTop :: Float -> Float -> Double -> Float -> Double -> Picture     -- 最後は明かりの強さ 0〜1
robotTop x y th k lit = Pictures [ castShade x y (0.25 * k), softDot x y (0.62 * k) (255, 190, 110) (0.6 * lit), turnAt x y th
  [ roundA 255 ink (0.09 * k) (-0.27 * k) (-0.27 * k) (0.54 * k) (0.54 * k), roundA 255 (mixCol kaki (255, 214, 150) (lit * 0.5)) (0.05 * k) (-0.22 * k) (-0.22 * k) (0.44 * k) (0.44 * k)
  , boxA 255 ink (-0.22 * k) (-0.02 * k) (0.3 * k) (0.04 * k), boxA 255 ink (0.08 * k) (-0.22 * k) (0.05 * k) (0.44 * k), ell 255 (255, 250, 230) (0.17 * k) (-0.1 * k) (0.07 * k) (0.1 * k), ell 255 (255, 250, 230) (0.17 * k) (0.1 * k) (0.07 * k) (0.1 * k) ] ]

personSide :: Float -> Float -> Float -> RGB -> Int -> Maybe Double -> Picture       -- (x, y) = 足もと、s = 高さ、−1 左向き、1 右向き、0 正面、2 うしろ姿
personSide x y s c dir gait = Pictures (
  [ ell 34 kage x y (s * 0.5) (s * 0.08), capSeg 255 (s * 0.075) ink (x - s * 0.03) (y - s * 0.36) (x - s * 0.05 - q) (y - s * 0.03), capSeg 255 (s * 0.075) ink (x + s * 0.03) (y - s * 0.36) (x + s * 0.05 + q) (y - s * 0.03)
  , polyA 255 c [(x - s * 0.1, y - s * 0.76), (x + s * 0.1, y - s * 0.76), (x + s * 0.16, y - s * 0.28), (x - s * 0.16, y - s * 0.28)], capSeg 255 (s * 0.06) (mixCol c ink 0.25) (x + d * s * 0.02) (y - s * 0.68) (x + d * s * 0.09 + q * 0.6) (y - s * 0.4)
  , ell 255 (238, 208, 182) x (y - s * 0.87) (s * 0.2) (s * 0.23) ]
  ++ [ ell 255 hair x (y - s * 0.88) (s * 0.22) (s * 0.23) | dir == 2 ]
  ++ [ polyA 255 hair (arcPts (x - d * s * 0.012) (y - s * 0.885) (s * 0.22) (s * 0.23) pi (2 * pi)) ]
  ++ [ triA 255 hair (x - d * s * 0.108) (y - s * 0.885) (x - d * s * 0.108) (y - s * 0.78) (x - d * s * 0.01) (y - s * 0.885) | d /= 0 ])
  where { q = maybe 0 (\g -> d2f (sin g) * s * 0.11) gait; d = if dir == 2 then 0 else i2f dir; hair = (56, 52, 56) }

robotSide :: Float -> Float -> Float -> Int -> Double -> Picture       -- 車のついた、あんどん
robotSide x y s dir lit = Pictures (
  [ ell 34 kage x y (s * 0.6) (s * 0.08), softDot x (y - s * 0.5) (s * 0.75) (255, 186, 104) (0.5 * lit) ]
  ++ [ ell 255 ink (x + k * w * 0.3) (y - s * 0.05) (s * 0.12) (s * 0.12) | k <- [-1, 1] ]
  ++ [ roundA 255 ink 3 (x - w * 0.56) (y - s * 0.16) (w * 1.12) (s * 0.08), roundA 255 ink 4 (x - w * 0.5) (y - s * 0.86) w (s * 0.72), roundA 255 ink 3 (x - w * 0.6) (y - s * 0.9) (w * 1.2) (s * 0.07)
     , roundA 255 (mixCol kaki (255, 216, 156) (lit * 0.75)) 2 (x - w * 0.42) (y - s * 0.81) (w * 0.84) (s * 0.62), seg 120 1.3 ink (x - w * 0.42) (y - s * 0.4) (x + w * 0.42) (y - s * 0.4) ]
  ++ [ seg 120 1.3 ink (x + k * w * 0.14) (y - s * 0.4) (x + k * w * 0.14) (y - s * 0.19) | k <- [-1, 1] ]
  ++ [ ell 255 ink (x + i2f dir * w * 0.16 + k * w * 0.16) (y - s * 0.6) (s * 0.05) (s * 0.1) | k <- [-1, 1] ])
  where w = s * 0.46
sayTag :: Env -> String -> Float -> Float -> RGB -> RGB -> Picture      -- ふきだしの札。(x, y) = 下のまん中
sayTag env s x0 y c bg = Pictures [ roundA 255 bg 4 (x - w / 2) (y - 31) w 25, triA 255 bg (x - 5) (y - 7) (x + 5) (y - 7) x y, say s x (y - 13) c 14 C ]
  where { w = textW s 14 + 18; x = max (w / 2 + 4) (min (envW env - w / 2 - 4) x0) }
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
