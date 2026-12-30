-- ============================================
-- 11 遅れの中で遊ぶ ─ 広場で旗を集める遊び。本当の位置を決めるのはサーバーで、キーの合図も、返事も、遅れてとどく。
-- 返事を待つと、押してから動くまでが遅い。先に自分の画面だけ動かし（予測）、返事が来たら、その時点まで巻き戻して、
-- まだ返事のない合図をやり直す（巻き戻しと、やり直し）。風のような、自分の画面が知らないできごとがあったときだけ、位置が直る。
-- 1〜3 自分の動かし方　B 相手をなめらかに補う　← → 遅れ　↑↓ ゆれ　W 風　I J K L か札を押す 自分で歩く　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Data.Bits (shiftR, xor, (.|.))
import Data.List (find, findIndex, foldl', sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

type P2 = (Double, Double)

ways :: [String]
ways = ["wait for the reply", "predict only (never correct)", "predict + rewind and redo"]

dtT, fast, parkW, parkH :: Double             -- 刻み 1/60 秒、歩く速さ、広場の大きさ
dtT = 1 / 60
fast = 170
parkW = 760
parkH = 480

every' :: Int                                 -- ★ 返事の間隔（6 きざみに 1 回 = 1 秒に 10 回）
every' = 6

hedges :: [(Double, Double, Double, Double)]  -- 植えこみ（通れない）
hedges = [(230, 130, 60, 200), (500, 60, 60, 190), (430, 330, 190, 50)]

-- ---- 動きの規則：サーバーも、自分の画面も、まったく同じ関数を使う（ここが大事）
walk :: P2 -> P2 -> P2                        -- 合図 u = (横, 縦)（−1〜1）を、1 きざみぶん
walk p (a, b) = let { n = hyp a b; v = fast * dtT / (if n == 0 then 1 else n) } in slide p (a * v) (b * v)

slide :: P2 -> Double -> Double -> P2         -- 横、縦の順に動かす。植えこみと、広場のはしにはぶつかる
slide (px, py) dx dy = (x, y)
  where
    x1 = clampv (px + dx) 12 (parkW - 12)
    x = if blocked x1 py then px else x1
    y1 = clampv (py + dy) 12 (parkH - 12)
    y = if blocked x y1 then py else y1
    blocked u v = any (\(a, b, w, h) -> u > a - 12 && u < a + w + 12 && v > b - 12 && v < b + h + 12) hedges

hyp :: Double -> Double -> Double
hyp a b = sqrt (a * a + b * b)

away :: P2 -> P2 -> Double
away (a, b) (c, d) = hyp (a - c) (b - d)

other :: Double -> P2                         -- 相手の動き（サーバーの中の、本当の位置）
other t = let a = t * 1.1 in (380 + 300 * cos a, 285 + 178 * sin a + 14 * sin (5 * a))

data Reply = Reply { rNo, rAck :: !Int, rMe, rFoe :: !P2, rT, rAt :: !Double }     -- 返事：何通めか、使った合図の番号、自分と相手の位置、サーバーの時刻、とどく時刻
data Sim = Sim
  { late, shake :: !Double, keep :: !Bool, rng :: !Rng, tk :: !Int, srv :: !P2, ack :: !Int, inbox :: !(Map.Map Int P2), up :: ![(Int, P2, Double)], down :: ![Reply]
  , wait :: ![(Int, P2)], pred' :: !P2, raw :: !P2, snaps :: ![Reply], lastNo :: !Int, fixes :: !Int, push :: !(Double, Double, Int), flag, got :: !Int }

makeSim :: Double -> Double -> Int -> Sim
makeSim l s seed = Sim l s False (rngOf seed) 0 p 0 Map.empty [] [] [] p p [] (-1) 0 (0, 0, 0) 0 0 where p = (90, 400)

lagOf :: Sim -> Rand Double                   -- 片道の遅れ = 決まった遅れ + ゆれ（0〜shake）
lagOf s = fmap (\u -> late s + shake s * u) rnd

tick :: Sim -> P2 -> Sim                      -- 1 きざみ。① 合図を出し、自分の画面で先に動かす ② サーバー ③ 返事を受けて直す
tick s u = s4 { tk = tk s + 1 }
  where
    t = i2d (tk s) * dtT
    n = tk s + 1
    (l1, g1) = runRand (lagOf s) (rng s)
    ups = up s ++ [(n, u, t + l1)]
    here q = q <= t + 1e-9
    s1 = s { rng = g1, pred' = walk (pred' s) u, wait = if keep s then [] else wait s ++ [(n, u)], up = [ q | q@(_, _, a) <- ups, not (here a) ] }
    s2 = blow (use s1 { inbox = foldl' (\m (k, v, _) -> Map.insert k v m) (inbox s) [ q | q@(_, _, a) <- ups, here a ] })
    use q = case Map.lookup (ack q + 1) (inbox q) of        -- 順番が入れかわってとどいても、番号の順に使う
      Just v -> use q { ack = ack q + 1, srv = walk (srv q) v, inbox = Map.delete (ack q + 1) (inbox q) }
      Nothing -> q
    blow q = case push q of { (a, b, k) | k > 0 -> q { push = (a, b, k - 1), srv = slide (srv q) a b }; _ -> q }     -- 風（自分の画面は知らない）
    s3 | tk s `mod` every' == 0 = let (l2, g2) = runRand (lagOf s) (rng s2) in s2 { rng = g2, down = down s2 ++ [Reply (tk s `div` every' + 1) (ack s2) (srv s2) (other t) t (t + l2)] }
       | otherwise = s2
    s4 = foldl' hear s3 { down = [ d | d <- down s3, not (here (rAt d)) ] } (sortOn rNo [ d | d <- down s3, here (rAt d) ])

hear :: Sim -> Reply -> Sim                   -- 返事を受ける：巻き戻して、やり直す
hear s0 q
  | rNo q <= lastNo s = s
  | keep s = s { lastNo = rNo q, raw = rMe q }
  | otherwise = s { lastNo = rNo q, raw = rMe q, wait = ws, pred' = p, fixes = if away p (pred' s) > 1e-9 then fixes s + 1 else fixes s }
  where
    sn = let (a, b) = span ((<= rT q) . rT) (snaps s0) in a ++ q : b
    s = s0 { snaps = drop (length sn - 40) sn }
    ws = [ w | w@(n, _) <- wait s, n > rAck q ]
    p = foldl' (\v (_, u) -> walk v u) (rMe q) ws

foe :: Sim -> Bool -> P2                      -- 相手を画面に出す所。補うときは、少し昔の時刻を選んで、2 つの返事のあいだをつなぐ
foe s smooth = case snaps s of
  [] -> other 0
  l@(q0 : _) | not smooth -> newest l
             | otherwise -> let t = i2d (tk s) * dtT - (late s + shake s + 0.12) in case break ((> t) . rT) l of
                 (_, []) -> newest l
                 ([], _) -> rFoe q0
                 (a, b : _) -> maybe (rFoe q0) (\p -> let { u = (t - rT p) / (rT b - rT p); ((x, y), (x2, y2)) = (rFoe p, rFoe b) } in (x + (x2 - x) * u, y + (y2 - y) * u)) (listToMaybe (reverse a))
  where newest = foldl' (\_ q -> rFoe q) (0, 0)

gust :: Sim -> Sim
gust s = let (u, g) = runRand rnd (rng s); a = 2 * pi * u in s { rng = g, push = (5 * cos a, 5 * sin a, 9) }

flags, stops :: [P2]
flags = [(150, 80), (380, 210), (660, 90), (690, 420), (370, 430), (120, 250)]
stops = [(90, 100), (380, 60), (370, 280), (650, 280), (650, 420), (370, 430), (180, 400), (150, 80)]

bot :: Sim -> P2 -> (P2, Sim)                 -- 自動の歩き手：植えこみをよける道の点を順に
bot s p = (if tk s `mod` 240 > 200 then (0, 0) else ((fst g - fst p) / d, (snd g - snd p) / d), s { flag = f })
  where
    stop k = at' stops (k `mod` length stops) (0, 0)
    f = if away (stop (flag s)) p < 9 then flag s + 1 else flag s
    g = stop f
    d = max 1e-9 (away g p)

data World = World
  { way0 :: !Int, late0, shake0 :: !Double, blend, windy :: !Bool, sim :: !Sim, acc, clock :: !Double, hold :: ![Char], errs :: ![Double], seenP :: !(Maybe P2), auto :: !Bool }

renew :: World -> World
renew w = w { sim = (makeSim (late0 w) (shake0 w) 1100) { keep = way0 w == 1 }, acc = 0, errs = [], seenP = Nothing }

start11 :: World
start11 = renew (World 0 0.2 0.04 True True (makeSim 0 0 1) 0 0 [] [] Nothing True)

shown' :: World -> P2
shown' w = if way0 w == 0 then raw (sim w) else pred' (sim w)

main :: IO ()
main = runSketch (sketch "117-11 Playing through the delay" start11)
  { skBack = col board
  , skStart = \_ -> printSelfTest selfTest >> pure start11
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "network-lag" env (scene env w) >> pure w
      k -> pure (onEvent env ev k w) }

step :: Double -> World -> World
step dt w0 = w2 { seenP = Just (maybe v (\(x, y) -> (x + (fst v - x) * e, y + (snd v - y) * e)) (seenP w2)) }
  where
    t = clock w0 + dt
    k = phase t 9 3
    w1 | not (auto w0) = w0
       | otherwise = (if k /= way0 w0 then renew w0 { way0 = k } else w0) { clock = t, blend = fmod t 9 > 4.5 }
    w2 = run w1 { acc = acc w1 + dt }
    v = shown' w2
    e = if way0 w2 == 2 then 0.45 else 1

run :: World -> World
run w
  | acc w < dtT = w
  | otherwise = run w3 { errs = take 420 (away (shown' w3) (srv s3) : errs w) }
  where
    on c = if c `elem` hold w then 1 else 0
    s0 = if windy w && tk (sim w) `mod` 210 == 150 then gust (sim w) else sim w
    (u, s1) = if auto w then bot s0 (shown' w) else ((on 'l' - on 'j', on 'k' - on 'i'), s0)
    s2 = tick s1 u
    s3 = if away (srv s2) (at' flags (got s2 `mod` length flags) (0, 0)) < 26 then s2 { got = got s2 + 1 } else s2
    w3 = w { acc = acc w - dtT, sim = s3 }

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w
  | Just p <- clickOf env ev = case chipHit ways p of
      Just c -> renew m { way0 = c }
      _ | Just (_, c) <- find (inBox p . fst) (keyBoxes env) -> m { hold = [c] }
        | otherwise -> w
  | releaseOf ev = w { hold = [] }
  | EventKey (Char c) Up _ _ <- ev = w { hold = filter (/= c) (hold w) }
  | otherwise = case k of
      Ch 'a' -> w { auto = not (auto w) }
      Ch 'r' -> start11
      Ch c | c `elem` "ijkl" -> m { hold = c : filter (/= c) (hold w) }
      Ch 'b' -> m { blend = not (blend w) }
      Ch 'w' -> m { windy = not (windy w) }
      ArrR -> renew m { late0 = min 0.5 (late0 w + 0.05) }
      ArrL -> renew m { late0 = max 0 (late0 w - 0.05) }
      ArrU -> renew m { shake0 = min 0.2 (shake0 w + 0.02) }
      ArrD -> renew m { shake0 = max 0 (shake0 w - 0.02) }
      _ | digitOf k >= 1 && digitOf k <= 3 -> renew m { way0 = digitOf k - 1 }
      NoBtn -> w
      _ -> m
  where m = w { auto = False }

parkBox :: Env -> (Box, Float)
parkBox env = ((30 + (w - 760 * k) / 2, 166, 760 * k, 480 * k), k)
  where { w = envW env * 0.62; h = envH env - 172; k = min ((w - 20) / 760) ((h - 118) / 480) }

keyBoxes :: Env -> [(Box, Char)]              -- 歩く札（左・上・下・右）
keyBoxes env = [ ((30 + envW env * 0.62 - 196 + i2f i * 45, by - 18, 40, min 32 (envH env - 36 - by)), c) | (i, c) <- ixs "jikl" ]
  where { ((_, oy, _, bh), _) = parkBox env; by = oy + bh + 26 }

scene :: Env -> World -> Picture
scene env w = view env
  [ boardBg env
  , hudTitle env "Playing through the delay" "1-3 how you move   B smooth the other   LEFT RIGHT delay   UP DOWN jitter   W wind   I J K L or the arrow cards: walk   A auto   R restart   S save"
  , drawChips ways (way0 w), drawPark env w, drawSide w (envW env * 0.62 + 50) 126 (envW env * 0.38 - 80) (envH env - 172)
  , note env "Delay and jitter are a model made for this sketch, computed in fixed steps of 1/60 s.", autoBadge env (auto w), drawSelfTest env ]

drawPark :: Env -> World -> Picture
drawPark env w = Pictures (
  [ sheet 30 126 (envW env * 0.62) (envH env - 172) "The square as seen on your own screen" mori
  , clipBox ox oy bw bh 6 (
      boxA 255 (224, 214, 190) ox oy bw bh : [ boxA 255 (214, 202, 176) (ox + i2f i * 85 * k) (oy + i2f j * 85 * k) (85 * k) (85 * k) | i <- [0 .. 8 :: Int], j <- [0 .. 5 :: Int], odd (i + j) ]
      ++ concat [ [roundA 255 (mixCol mori ink 0.25) 9 (ox + a * k) (oy + (b + 6) * k) (c * k) (d * k), roundA 255 (mixCol mori kami 0.22) 9 (ox + a * k) (oy + b * k) (c * k) (d * k)]
                  ++ [ markShape 0 (ox + (a + c * (0.2 + 0.06 * i2f ((i * 37) `mod` 10))) * k) (oy + (b + d * (i2f i + 0.5) / 6) * k) 4 (if odd i then coral else hima) | i <- [0 .. 5] ]
                | (a0, b0, c0, d0) <- hedges, let { a = d2f a0; b = d2f b0; c = d2f c0; d = d2f d0 } ]
      ++ [ seg 255 3 ink fx (fy + 14) fx (fy - 22), polyA 255 hima [(fx, fy - 24), (fx + 24, fy - 14), (fx, fy - 4)]
         , dashRing 2 sora (fst ot) (snd ot) 30, folk (fst off) (snd off + 12) (54 * k + 8) sora 1 1, say "other" (fst off) (snd off + 30) ink 14 C ]
      ++ [ arrowTo (sx - gx' * 14 - gy' * i * 4) (sy - gy' * 14 + gx' * i * 4) (sx - gx' * 5 - gy' * i * 4) (sy - gy' * 5 + gx' * i * 4) kuri 3 | gn > 0, i <- [-1, 0, 1] ]
      ++ [ seg 255 2 aka sx sy mx my, dashRing 2 aka sx sy 32, folk mx (my + 12) (54 * k + 8) coral 4 1, say "you" mx (my + 30) ink 14 C ])
  , dashRing 2 aka 58 (by - 4) 16, say ("dotted = the true place, inside the server     flags " ++ show (got s)) 74 (by + 1) ink 14 L ]
  ++ concat [ [roundA 255 (if c `elem` hold w then hima else (236, 230, 220)) 6 a b c' d, polyA 255 ink [ (a + c' / 2 + 8 * d2f (cos q), b + d / 2 + 8 * d2f (sin q)) | j <- [0 .. 2 :: Int], let q = th + 2 * pi * i2d j / 3 ]] | (((a, b, c', d), c), th) <- zip (keyBoxes env) [pi, -pi / 2, pi / 2, 0] ])
  where
    ((ox, oy, bw, bh), k) = parkBox env
    by = oy + bh + 26
    s = sim w
    sc (a, b) = (ox + d2f a * k, oy + d2f b * k)
    (fx, fy) = sc (at' flags (got s `mod` length flags) (0, 0))
    off = sc (foe s (blend w))
    ot = sc (other (i2d (tk s - 1) * dtT))
    (sx, sy) = sc (srv s)
    (mx, my) = sc (fromMaybe (shown' w) (seenP w))
    (gx', gy', gn) = let (a, b, n) = push s in (d2f a, d2f b, n)

drawSide :: World -> Float -> Float -> Float -> Float -> Picture
drawSide w x y wd h = Pictures (
  [ sheet x y wd h1 "Letters between you and the server" sora, markShape 4 (x + 34) ((ya + yb) / 2) 14 coral, say "you" (x + 34) ((ya + yb) / 2 + 32) ink 14 C, roundA 255 kuri 6 (x + wd - 58) (ya - 16) 40 (yb - ya + 32) ]
  ++ [ dotA 255 hima (x + wd - 38) (ya + 2 + i * 22) 7 | i <- [0 .. 2] ]
  ++ [ say "server" (x + wd - 38) (yb + 34) ink 14 C, seg 255 3 linec xa ya xb ya, seg 255 3 linec xa yb xb yb ]
  ++ [ markShape 3 (xa + (xb - xa) * along a) ya 5 coral | (n, _, a) <- up s, n `mod` 4 == 0 ] ++ [ markShape 1 (xb - (xb - xa) * along (rAt d)) yb 7 mori | d <- down s ]
  ++ [ say "key signals ->" ((xa + xb) / 2) (ya - 14) ink 14 C, say "<- replies (10 per second)" ((xa + xb) / 2) (yb + 26) ink 14 C
     , say ("one way " ++ ms (late0 w) ++ " + jitter 0 to " ++ ms (shake0 w) ++ " ms") (x + 18) (y + h1 - 12) dimc 14 L
     , sheet x y2 wd h2 "Distance from the true place (last 7 s)" coral, plotAxes g "time ->" "distance" [] [0, 80, 160]
     , drawCurve g aka 2.5 (zip (map i2d [0 :: Int ..]) (map (min 160) (reverse (errs w)))) ]
  ++ concat [ [say a (x + 18) (yy + i2f i * 27) dimc 14 L, say b (x + wd - 16) (yy + i2f i * 27) (if ok then okc else badc) 14 R]
            | (i, (a, b, ok)) <- ixs [ ("press to move", if way0 w > 0 then "0 ms (at once)" else "about " ++ ms (2 * late0 w + shake0 w + 0.05) ++ " ms", way0 w > 0)
                                     , ("corrected by a reply", case way0 w of { 2 -> show (fixes s) ++ " times"; 1 -> "never"; _ -> "-" }, way0 w /= 1), ("the other (B)", if blend w then "smooth (a little old)" else "jumpy (newest)", blend w) ] ]
  ++ [ sayBox (at' ["Slow to start after a press, but it never stays away from the true place.", "Moves at once. It does not know about the wind, so it stays off.", "Moves at once, and matches after the wind too: off only until the reply comes."] (way0 w) "") (x + 18) (yy + 92) (wd - 34) ink ])
  where
    s = sim w
    ms v = fmtN (v * 1000) 0
    h1 = h * 0.4
    (ya, yb, xa, xb) = (y + h1 * 0.38, y + h1 * 0.66, x + 66, x + wd - 78)
    along a = d2f (clampv (1 - (a - i2d (tk s) * dtT) / (late s + shake s / 2 + 1e-6)) 0 1)
    y2 = y + h1 + 16
    h2 = h - h1 - 16
    g = G (x + 48) (y2 + 54) (wd - 66) (h2 * 0.29) 0 420 0 160
    yy = gy g + gh g + 60

-- ---------- やってみよう ----------
-- 1. 1 で遅れを 500 ミリ秒にして歩いてみよう。角を曲がれる？
-- 2. W で風を止めると、2 と 3 はちがって見える？
-- 3. 相手を最新の位置でかくと、かくかくする。なめらかにすると、何を失う？
-- 4. ★ every'（返事の間隔）を 20 にすると、どの方法がいちばん困る？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("知らないできごとがなければ、返事で位置が直ることは 1 度もない（遅れやゆれがあっても）", all (\s -> fixes s == 0 && ack s > 1000) calm)
  , ("止まって返事が全部とどくと、自分の画面 = サーバー", all (\s -> apart s < 1e-9 && i2d (length (wait s)) <= (2 * (late s + shake s) + 0.1) / dtT + 4) (map calmDown calm))
  , ("風があると位置が直り、そのあとはまた合う", fixes g > 0 && apart (calmDown g) < 1e-9)
  , ("直さない方法では、風のあと、ずれが残る", apart (calmDown (go 0.2 0.08 True 1200 True)) > 5)
  , ("ゆれで順番が入れかわっても、サーバーは番号の順に使う", and (zipWith (\a b -> ack b >= ack a) mess (drop 1 mess)) && ack m > 200 && near (fst ref) (fst (srv m)) 1e-9 && near (snd ref) (snd (srv m)) 1e-9)
  , ("返事を待つ方法が動きだすまでは、行きと帰りの遅れの合計より長く、返事の間隔ぶんまで", first * dtT >= 0.5 - 1e-9 && first * dtT <= 0.5 + 0.1 + 4 * dtT)
  , ("補うと、1 きざみのとび方は、最新だけをかく方法の半分より小さい", jump True < jump False / 2)
  , ("歩き手は植えこみに入らない", all (\s -> let (x, y) = srv s in not (any (\(a, b, w, h) -> x > a && x < a + w && y > b && y < b + h) hedges)) (calm ++ [g])) ]
  where
    go l j windy' n k = foldl' (\s i -> let { s1 = if windy' && i `mod` 210 == 150 then gust s else s; (u, s2) = bot s1 (pred' s1) } in tick s2 u) (makeSim l j 7) { keep = k } [0 .. n - 1 :: Int]
    calmDown s = foldl' (\q _ -> tick q (0, 0)) s [1 .. 120 :: Int]
    apart s = away (pred' s) (srv s)
    calm = [ go a b False 1200 False | (a, b) <- [(0, 0), (0.2, 0.04), (0.45, 0.2)] ]
    g = go 0.2 0.08 True 1200 False
    turn i = (sin (i2d i / 9), cos (i2d i / 7)) :: P2
    mess = scanl (\s i -> tick s (turn i)) (makeSim 0.3 0.2 9) [0 .. 299 :: Int]
    m = foldl' (\_ s -> s) (makeSim 0 0 1) mess
    ref = foldl' (\p i -> walk p (turn i)) (90, 400) [0 .. ack m - 1]
    first = i2d (fromMaybe (-1) (findIndex (\s -> snd (raw s) < 400 - 1e-9) (drop 1 (scanl (\s _ -> tick s (0, -1)) (makeSim 0.25 0 3) [1 .. 120 :: Int]))))
    vs = drop 82 (scanl (\s _ -> tick s (0, 0)) (makeSim 0.2 0.04 5) [1 .. 400 :: Int])
    jump b = let q = map (`foe` b) vs in maxOf (zipWith away q (drop 1 q))

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（町の掲示板：あたたかい灰色、さんご色、深い緑、ひまわり色）
type RGB = (Float, Float, Float)

board, kami, ink, coral, mori, hima, sora, kuri, aka, dimc, linec, okc, badc, panelc :: RGB
board = (226, 220, 209)                       -- 掲示板
kami = (255, 252, 245)                        -- 紙
panelc = kami
ink = (44, 42, 40)                            -- 文字
coral = (224, 98, 76)                         -- さんご
mori = (28, 98, 76)                           -- 深緑
hima = (244, 186, 44)                         -- ひまわり
sora = (62, 114, 168)                         -- 空
kuri = (128, 90, 66)                          -- 栗
aka = (172, 46, 32)                           -- 強い文字
dimc = (88, 82, 76)                           -- 小さい文字
linec = (212, 204, 192)
okc = (18, 96, 62)
badc = (170, 36, 24)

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

-- 掲示板の地：うすい丸・三角・四角の模様（ふつうの大きさのときは 1 回だけ作って使いまわす）
boardBg :: Env -> Picture
boardBg env = if envW env == 1280 && envH env == 800 then board1280 else boardOf (envW env) (envH env)

board1280 :: Picture
board1280 = boardOf 1280 800

boardOf :: Float -> Float -> Picture
boardOf w h = Pictures (boxA 255 board 0 0 w h : [ Translate x y tile | x <- takeWhile (< w) (iterate (+ 120) 0), y <- takeWhile (< h) (iterate (+ 80) 0) ])
  where
    g = colA 26 (120, 100, 76)
    tile = Color g (Pictures [Translate 20 20 (disc 5), Polygon [(56, 56), (65, 56), (65, 65), (56, 65)], Polygon [(100, 14), (106, 25), (94, 25)], Polygon [(20, 54), (26, 60), (20, 66), (14, 60)]])

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ boxA 255 coral 0 18 12 28, say t 30 41 ink 21 L, sayFit s 30 66 dimc 14 L (envW env - 60) ]

note :: Env -> String -> Picture              -- 左下の 1 行
note env s = sayFit s 30 (envH env - 14) dimc 14 L (envW env - 456)

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 226) (envH env - 14) (if on then aka else dimc) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> RGB -> Picture     -- 1 枚の張り紙（見出しと、画びょうの色）
sheet x y w h ttl pin = Pictures
  [ roundA 46 (60, 46, 30) 6 (x + 3) (y + 5) w h, roundA 255 kami 6 x y w h
  , dotA 60 (60, 46, 30) (x + w - 16) (y + 17) 12, dotA 255 pin (x + w - 18) (y + 14) 12, dotA 150 (255, 255, 255) (x + w - 20) (y + 12) 4
  , if null ttl then Blank else sayFit ttl (x + 16) (y + 26) ink 15 L (w - 50) ]

type Box = (Float, Float, Float, Float)       -- 左・上・幅・高さ

inBox :: (Float, Float) -> Box -> Bool        -- 点が四角の中か
inBox (mx, my) (x, y, w, h) = mx >= x && my >= y && mx < x + w && my < y + h

mouseP :: Env -> (Float, Float)               -- いまのマウスの位置（p5.js の mouseX, mouseY）
mouseP env = mouseXY env (envMouse env)

motionOf, releaseOf :: Event -> Bool          -- マウスが動いた、左ボタンを離した
motionOf ev = case ev of { EventMotion _ -> True; _ -> False }
releaseOf ev = case ev of { EventKey (MouseButton LeftButton) Up _ _ -> True; _ -> False }

rangeN :: Int -> [Int]                        -- 0, 1, …, n − 1
rangeN n = [0 .. n - 1]

phase :: Double -> Double -> Int -> Int       -- 自動デモの番：時刻 t、1 つ per 秒、n 通りをくり返す
phase t per n = floorI (t / per) `mod` n

sayN :: Float -> [String] -> Float -> Float -> RGB -> Picture     -- 折り返さない何行か（行の高さ lh）
sayN lh ls x y c = Pictures [ say s x (y + lh * i2f i) c 14 L | (i, s) <- ixs ls ]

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
chipBoxes :: [String] -> [Box]
chipBoxes items = [ (l, 84, w, 28) | (l, w) <- zip (scanl (\a w -> a + w + 8) 30 ws) ws ]
  where ws = [ textW (show i ++ " " ++ s) 14 + 24 | (i, s) <- zip [1 :: Int ..] items ]

drawChips :: [String] -> Int -> Picture       -- 札を左から並べる（sel = 選んでいる番号。0 から）
drawChips items sel = Pictures [ Pictures [ roundA 255 (if i == sel then mori else kami) 14 l t w h, say (show (i + 1) ++ " " ++ s) (l + 12) (t + 19) (if i == sel then kami else ink) 14 L ] | (i, (s, (l, t, w, h))) <- ixs (zip items (chipBoxes items)) ]

chipHit :: [String] -> (Float, Float) -> Maybe Int     -- クリックした札
chipHit items p = listToMaybe [ i | (i, b) <- ixs (chipBoxes items), inBox p b ]
-- ---- 形と模様（色だけに頼らないしるし）
markShape :: Int -> Float -> Float -> Float -> RGB -> Picture     -- k = 0 丸　1 四角　2 三角　3 ひし形　4 星　5 十字
markShape k x y r c = Pictures (map (Color (col c)) (markPolys k x y r))

markPolys :: Int -> Float -> Float -> Float -> [Picture]          -- しるしの形（へこんだ形は、へこみのない形に分ける）
markPolys k x y r = case k `mod` 6 of
  0 -> [Translate x y (disc r)]
  1 -> [Polygon (roundPts (r * 0.15) (x - r * 0.88) (y - r * 0.88) (r * 1.76) (r * 1.76))]
  4 -> [ Polygon (map at4 [(0, 0), star (2 * i - 1), star (2 * i), star (2 * i + 1)]) | i <- [0 .. 4] ]
  5 -> [Polygon (map at4 [(-1, -0.36), (1, -0.36), (1, 0.36), (-1, 0.36)]), Polygon (map at4 [(-0.36, -1), (0.36, -1), (0.36, 1), (-0.36, 1)])]
  q -> [Polygon (map at4 (if q == 2 then [(0, -1.1), (1.06, 0.8), (-1.06, 0.8)] else [(0, -1.2), (1.05, 0), (0, 1.2), (-1.05, 0)]))]
  where
    at4 (a, b) = (x + a * r, y + b * r)
    star :: Int -> (Float, Float)
    star i = let { q = if odd i then 0.52 else 1.2; a = i2f i * pi / 5 } in (q * sin a, -q * cos a)

markEdge :: Int -> Float -> Float -> Float -> RGB -> RGB -> Picture  -- ふちどりのある、しるし
markEdge k x y r c edge = Pictures [markShape k x y (r + max 1 (r * 0.16) * (if k `mod` 6 >= 2 then 1.4 else 0.7)) edge, markShape k x y (r - 0.3) c]

ringO :: Float -> Float -> RGB -> Float -> Float -> Picture       -- 中の空いた丸（太さ wt、直径 d）
ringO wt d c x y = ringAt 255 wt c x y d

patBox :: Int -> Float -> Float -> Float -> Float -> RGB -> Picture  -- 模様つきの四角。k = 0 無地　1 ななめ線　2 点　3 横線　4 格子　5 逆のななめ線
patBox k x y w h c = patBoxG k x y w h c (mixCol c kami 0.62)

patBoxG :: Int -> Float -> Float -> Float -> Float -> RGB -> RGB -> Picture   -- 地の色も決める
patBoxG k0 x y w h c ground
  | w <= 0 || h <= 0 = Blank
  | k == 0 = boxA 255 c x y w h
  | otherwise = Pictures [boxA 255 ground x y w h, Color (col c) (Pictures (case k of { 1 -> up; 5 -> down; 4 -> up ++ down; 3 -> rows; _ -> dots }))]
  where
    k = k0 `mod` 6
    e = 2.12                                  -- 太さ 3 のななめ線の、横の半分の幅
    clipP ps = foldl' (flip cutBy) ps [\(a, _) -> a - x, \(a, _) -> x + w - a, \(_, b) -> b - y, \(_, b) -> y + h - b]
    poly' ps = [ Polygon q | let q = clipP ps, length q > 2 ]
    steps = takeWhile (< w + e) (iterate (+ 9) (-h))
    up = concat [ poly' [(x + i - e, y + h), (x + i + e, y + h), (x + i + h + e, y), (x + i + h - e, y)] | i <- steps ]
    down = concat [ poly' [(x + i - e, y), (x + i + e, y), (x + i + h + e, y + h), (x + i + h - e, y + h)] | i <- steps ]
    rows = concat [ poly' [(x, y + j - 1.5), (x + w, y + j - 1.5), (x + w, y + j + 1.5), (x, y + j + 1.5)] | j <- takeWhile (< h) (iterate (+ 8) 4) ]
    dots = concat [ poly' [ (x + i + 2.4 * cos a, y + j + 2.4 * sin a) | q <- [0 .. 7 :: Int], let a = i2f q * pi / 4 ]
                  | (r, j) <- zip [0 :: Int ..] (takeWhile (< h + 4) (iterate (+ 8) 5)), i <- takeWhile (< w + 4) (iterate (+ 10) (if odd r then 9 else 4)) ]
-- ---- 点線
dashA :: Float -> Float -> RGB -> Float -> Float -> [(Float, Float)] -> Picture   -- 点線の折れ線（透明度、太さ、色、線の長さ、すき間）
dashA a wt c on off ps = Pictures [ seg a wt c x1 y1 x2 y2 | ((x1, y1), (x2, y2)) <- dashPts [on, off] ps ]

dashPts :: [Float] -> [(Float, Float)] -> [((Float, Float), (Float, Float))]      -- 折れ線を、線・すき間・線・すき間…の長さの並び（偶数個）で切った、線の部分
dashPts pat = go (cycle (zip pat (cycle [True, False])))
  where
    go ((d, on) : ps) (p@(x1, y1) : q@(x2, y2) : rest)
      | l < 1e-4 = go ((d, on) : ps) (p : rest)
      | d < l = let m = (x1 + (x2 - x1) * d / l, y1 + (y2 - y1) * d / l) in [ (p, m) | on ] ++ go ps (m : q : rest)
      | otherwise = [ (p, q) | on ] ++ go ((d - l, on) : ps) (q : rest)
      where l = dist2 p q
    go _ _ = []

dashBox :: Float -> RGB -> Float -> Float -> Float -> Float -> Float -> Float -> Picture     -- 点線の四角
dashBox wt c on off x y w h = dashA 255 wt c on off [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

dashRing :: Float -> RGB -> Float -> Float -> Float -> Picture    -- 点線の輪（直径 d）
dashRing wt c x y d = Pictures [ linePA 255 wt c [ (x + r * cos (t + s * 0.09), y + r * sin (t + s * 0.09)) | s <- [0 .. 3] ] | k <- [0 .. 11 :: Int], let t = i2f k * pi / 6 ]
  where r = d / 2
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
-- ---- 絵の道具：人・ふきだし・矢印のしるし
folk :: Float -> Float -> Float -> RGB -> Int -> Float -> Picture     -- 合成の人（顔はかかない）。(x, y) = 足もと、s = 背の高さ、k = 胸のしるしの形、look = 向き（−1〜1）
folk x y s c k look = Pictures
  [ ell 40 (60, 46, 30) x y (s * 0.42) (s * 0.09), leg (-0.11), leg 0.025
  , roundA 255 c (s * 0.1) (x - s * 0.09) (y - s * 0.68) (s * 0.34) (s * 0.44)
  , ell 255 (236, 208, 178) hx (y - s * 0.82) (s * 0.27) (s * 0.29), polyA 255 (mixCol kuri ink 0.5) (arcPts hx (y - s * 0.85) (s * 0.3) (s * 0.28) pi (2 * pi)), markShape k x (y - s * 0.48) (s * 0.075) kami ]
  where { hx = x + look * s * 0.02; leg a = roundA 255 (mixCol c ink 0.45) (s * 0.03) (x + s * a) (y - s * 0.3) (s * 0.085) (s * 0.3) }

balloon :: Float -> Float -> Float -> Float -> RGB -> Float -> Float -> Picture     -- ふきだし。(tx, ty) = しっぽの先
balloon x y w h c tx ty = Pictures [polyA 255 c [(x + w * 0.36, y + h - 2), (x + w * 0.5, y + h - 2), (tx, ty)], roundA 255 c 12 x y w h]

handMark :: Float -> Float -> Float -> RGB -> Picture              -- 矢印のしるし（先が (x, y)）
handMark x y s c = Pictures [ Color (col c) (Pictures (map (Polygon . map p) [[a, b, d], [a, d, g], [a, g, i], [d, e, f, g]])), lineP 1.6 kami (map p [a, b, d, e, f, g, i, a]) ]
  where { p (u, v) = (x + u * s, y + v * s); a = (0, 0); b = (0, 1); d = (0.26, 0.77); e = (0.45, 1.14); f = (0.61, 1.06); g = (0.43, 0.7); i = (0.76, 0.69) }

arrowTo :: Float -> Float -> Float -> Float -> RGB -> Float -> Picture
arrowTo = arrowA 255

arrowA :: Float -> Float -> Float -> Float -> Float -> RGB -> Float -> Picture      -- 透明度つきの矢印
arrowA al x1 y1 x2 y2 c sw = Pictures [ seg al sw c x1 y1 (x2 - u * s) (y2 - v * s), polyA al c [(x2, y2), (x2 - u * s - v * s * 0.6, y2 - v * s + u * s * 0.6), (x2 - u * s + v * s * 0.6, y2 - v * s - u * s * 0.6)] ]
  where { d = max 0.001 (dist2 (x1, y1) (x2, y2)); u = (x2 - x1) / d; v = (y2 - y1) / d; s = 5 + sw * 2 }

voiceBars :: Float -> Float -> RGB -> Double -> Picture            -- 声のしるし（5 本の棒がゆれる）。t = 時刻
voiceBars x y c t = Pictures [ roundA 255 c 3 (x + i2f k * 12) (y - a / 2) 6 a | k <- [0 .. 4 :: Int], let a = d2f (5 + 9 * abs (sin (t * 7 + i2d k * 1.3))) ]
-- ---- グラフの道具：左上 (gx, gy)、幅 gw、高さ gh、x の範囲 gx0〜gx1、y の範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX, gY :: G -> Double -> Float
gX g v = gx g + d2f (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g
gY g v = gy g + gh g - d2f (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture   -- 枠、目盛り、横と縦の名前
plotAxes g xl yl xt yt = Pictures (
  [ roundA 255 (250, 246, 237) 6 (gx g) (gy g) (gw g) (gh g), frameR 1 linec 6 (gx g) (gy g) (gw g) (gh g) ]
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
