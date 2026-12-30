-- ============================================
-- 01 三角と丸のお話 ─ ただの三角と丸が、動くだけ。それなのに、追う・逃げる・かばう、という物語が見えてくる（ハイダーとジンメルの考え方。絵と規則は自作）。
-- 「見える物語」は、動く向きが相手の方か、その反対かで計算する。でも、散歩する丸のあとをだれかがつけるだけで、丸は「逃げている」ように見える。
-- 本当の規則は、動きを見るだけでは決まらない。「もしも相手がいなかったら」をためすと、はっきりする（うすい影 = 相手を消したときの動き）。
-- 1〜4 お話　Z 形をえらぶ　← → その形の規則　↑↓ その形の速さ　M 別の日の動きとまぜる　T もしもの影　N 別のはじまり　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at, arc)
import qualified Art as A
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

roomW, roomH, dt01, nearD :: Double
roomW = 10                                    -- 舞台の広さ（m）
roomH = 6.4
dt01 = 1 / 60                                 -- 時間のきざみ（秒）
nearD = 0.95                                  -- 追いついたと見なす距離（m）

names :: [String]                             -- 大きい三角、小さい三角、丸
names = ["big triangle", "small triangle", "circle"]

sizeOf :: Int -> Double
sizeOf i = at' [0.62, 0.36, 0.34] i 0.3

data Rule = Wait | Walk | Chase | Flee | Between deriving Eq               -- 待つ、散歩、追う、逃げる、間に入る
type Plan = [(Rule, Int, Double)]             -- 形ごとに（規則、相手、速さ（m/秒））

ruleName :: Rule -> String
ruleName r = case r of { Wait -> "wait"; Walk -> "stroll"; Chase -> "chase"; Flee -> "flee"; Between -> "stay between" }

tales :: [(String, Plan)]                     -- ★ お話：追いかけっこ、かばう、ついていく、てんでに散歩
tales =
  [ ("Chase", [(Chase, 1, 1.5), (Flee, 0, 1.35), (Wait, 0, 0.8)]), ("Protect", [(Chase, 1, 1.0), (Flee, 0, 0.9), (Between, 0, 1.9)])
  , ("Follow", [(Wait, 1, 1), (Chase, 2, 1.3), (Walk, 1, 1.1)]), ("Strolls", [(Walk, 1, 0.9), (Walk, 0, 1.2), (Walk, 0, 1.0)]) ]

planOf :: Int -> Plan
planOf i = snd (at' tales i ("", []))

-- ---- 動きの規則（1/60 秒ずつ。場所 += 速さ × 向き × きざみ）
data Sh = Sh { rule :: !Rule, to :: !Int, sp, sx, sy, vx, vy, th, rush :: !Double, own :: !Rng }
data Cast = Cast { tk, off :: !Int, s0, s1, s2 :: !Sh }                    -- off = 消しておく形の番号（−1 = なし）

shOf :: Cast -> Int -> Sh
shOf c i = case i of { 0 -> s0 c; 1 -> s1 c; _ -> s2 c }

begin :: Plan -> Int -> Cast
begin rules seed = case withSeed (3100 + seed) (mapM one (ixs rules)) of
  (a : b : c : _) -> Cast 0 (-1) a b c
  _ -> begin (planOf 0) seed
  where one (i, (r, o, v)) = do { dx <- rndRange (-0.8) 0.8; y <- rndRange 1.2 5.2; t <- rndRange (-3) 3; pure (Sh r o v (1.6 + i2d i * 3 + dx) y 0 0 t 0 (Rng (fromIntegral (seed * 977 + i * 7919 + 13)))) }

tick :: Cast -> Cast
tick c = c { tk = tk c + 1, s0 = go 0 (s0 c), s1 = go 1 (s1 c), s2 = go 2 (s2 c) }
  where
    go i a =
      let (z, g) = runRand randn (own a)      -- 散歩の向きは、形ごとの乱数で少しずつ変わる
          th1 = th a + z * 0.09
          o = shOf c (to a)
          gone = to a == off c
          wx = max 0 (1 - sx a) - max 0 (sx a - roomW + 1)
          wy = max 0 (1 - sy a) - max 0 (sy a - roomH + 1)
          wall = wx /= 0 || wy /= 0
          d0 = hyp (sx o - sx a) (sy o - sy a)
          d = if d0 == 0 then 1e-9 else d0
          ux = (sx o - sx a) / d
          uy = (sy o - sy a) / d
          still = (sp a, 0, 0, th1, rush a)
          (v, dx, dy, th2, rush2) = case rule a of
            Wait -> still
            Walk -> let t = if wall then th1 + 0.06 * signum (angDiff (atan2 wy wx) th1) * (1 + abs wx + abs wy) else th1 in (sp a, cos t, sin t, t, rush a)
            Chase | not gone && d > nearD * 0.85 -> (sp a, ux, uy, th1, rush a)
                  | otherwise -> still
            Flee | gone -> still
                 | otherwise ->
                     let r1' = if d < nearD && rush a <= 0 then 1.3 else rush a
                         hot = r1' > 0
                         side = if (roomW / 2 - sx a) * (-uy) + (roomH / 2 - sy a) * ux > 0 then 1 else -1      -- 角に追いつめられないよう、広い側へ回りこむ
                         (ax, ay) = if wall then (-uy * side * 1.3, ux * side * 1.3) else (0, 0)
                     in (if hot then sp a * 2.3 else sp a, -ux + 2.4 * wx + ax, -uy + 2.4 * wy + ay, th1, if hot then r1' - dt01 else r1')
            Between ->
              let { (p, q) = case i of { 0 -> (s1 c, s2 c); 1 -> (s0 c, s2 c); _ -> (s0 c, s1 c) }; mx = (sx p + 1.6 * sx q) / 2.6 - sx a; my = (sy p + 1.6 * sy q) / 2.6 - sy a; m = hyp mx my }
              in if m > 0.06 then (min (sp a) (m / dt01 / 8), mx / m, my / m, th1, rush a) else still
          l = hyp dx dy
          (fx, fy) = if l > 1e-9 then (dx / l * v, dy / l * v) else (0, 0)
          r = sizeOf i
          !x = clampv (sx a + fx * dt01) r (roomW - r)
          !y = clampv (sy a + fy * dt01) r (roomH - r)
      in a { sx = x, sy = y, vx = (x - sx a) / dt01, vy = (y - sy a) / dt01, th = th2, rush = rush2, own = g }

ticks :: Int -> Cast -> Cast
ticks n !c = if n <= 0 then c else ticks (n - 1) (tick c)

-- ---- 見える物語：向かっていく度合い（+1 = まっすぐ相手へ、−1 = まっすぐ離れる）
data Row = Row { rx, ry, ru, rv :: !Double }  -- 1 つの形の、場所と速さ

toward :: [[Row]] -> Int -> Int -> Double
toward rows i j = if w > i2d (length rows) * 0.02 then s / w else 0
  where
    (s, w) = foldl' one (0, 0) rows
    one (!p, !q) r = case (drop i r, drop j r) of
      (a : _, o : _) -> let { d0 = hyp (rx o - rx a) (ry o - ry a); d = if d0 == 0 then 1e-9 else d0 } in (p + (ru a * (rx o - rx a) + rv a * (ry o - ry a)) / d, q + hyp (ru a) (rv a))
      _ -> (p, q)

seen :: Double -> Double -> Int
seen a b = case (f a, f b) of { (1, -1) -> 1; (-1, 1) -> 2; (1, 1) -> 3; (1, _) -> 4; (_, 1) -> 5; (-1, -1) -> 6; _ -> 0 }
  where f v = if v > 0.4 then 1 else if v < -0.4 then -1 else 0 :: Int

tell :: Int -> String -> String -> String
tell k a b = at' [ t a ++ " and " ++ b ++ " ignore each other", t a ++ " chases " ++ b, t b ++ " chases " ++ a, t a ++ " and " ++ b ++ " want to meet", t a ++ " approaches " ++ b, t b ++ " approaches " ++ a, t a ++ " and " ++ b ++ " want to part" ] k ""
  where t s = "The " ++ s

rowOf :: Cast -> Maybe Cast -> [Row]          -- 2 つめがあれば、小さい三角だけ「別の日」の動きに（左右さかさ）
rowOf c o = [ p (s0 c), maybe (p (s1 c)) (\q -> let a = s1 q in Row (roomW - sx a) (sy a) (-(vx a)) (vy a)) o, p (s2 c) ]
  where p a = Row (sx a) (sy a) (vx a) (vy a)

replies :: Cast -> Int -> Int -> Double       -- もしも j がいなかったら、2.5 秒後の i はどれだけずれる？
replies c i j = hyp (sx a - sx b) (sy a - sy b)
  where { a = shOf (ticks 150 c { off = -1 }) i; b = shOf (ticks 150 c { off = j }) i }

data World = World { tale, seed0, pick, twinAge :: !Int, cast, other :: !Cast, mixed, ghost, auto :: !Bool, acc, clock :: !Double, logs :: ![[Row]], twin :: ![[Double]] }

start01 :: World
start01 = twins (open 0 (World 0 1 1 0 c c False True True 0 0 [] []))
  where c = begin (planOf 0) 1

open :: Int -> World -> World
open i w = w { tale = i, cast = begin (planOf i) (seed0 w), other = begin (planOf i) (seed0 w + 500), logs = [], twin = [], acc = 0 }

twins :: World -> World                       -- 「もしも」の答えの表（重いので、30 コマに 1 回）
twins w = w { twinAge = 0, twin = [ forceD [ if i == j then 0 else replies (cast w) i j | j <- [0 .. 2] ] | i <- [0 .. 2] ] }

main :: IO ()
main = runSketch (sketch "124-01 Triangles and a circle" start01)
  { skBack = col sky
  , skStart = \_ -> printSelfTest selfTest >> pure start01
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "triangles-story" env (scene env w) >> pure w
      k -> pure (maybe (onKey k w) (\p -> maybe w (\i -> open i w { auto = False, mixed = False }) (chipHit (map fst tales) 46 98 p)) (clickOf env ev)) }

step :: Double -> World -> World
step dt w0 = if null (twin w2) || twinAge w2 >= 30 then twins w2 else w2 { twinAge = twinAge w2 + 1 }
  where
    w1 = demo w0 { clock = clock w0 + dt }
    w2 = go w1 { acc = acc w1 + dt }
    go w | acc w < dt01 = w
         | otherwise = let { !c = tick (cast w); !o = tick (other w); ls = if tk c `mod` 3 == 0 then lastN 160 (logs w ++ [rowOf c (if mixed w then Just o else Nothing)]) else logs w } in go w { acc = acc w - dt01, cast = c, other = o, logs = ls }
    lastN n xs = drop (length xs - n) xs

demo :: World -> World                        -- 自動デモ
demo w
  | not (auto w) = w
  | otherwise = (if k /= tale w || m /= mixed w then open k w { mixed = m } else w) { pick = at' [1, 1, 2, 2, 0] q 0 }
  where { q = floorI (clock w / 11) `mod` 5; m = q == 1; k = at' [0, 0, 1, 2, 3] q 0 }

onKey :: Btn -> World -> World
onKey k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start01
  Ch 'z' -> m { pick = (pick w + 1) `mod` 3 }
  ArrR -> turn 1
  ArrL -> turn (length opts - 1)
  ArrU -> edit (\a -> a { sp = min 3 (sp a + 0.2) }) m
  ArrD -> edit (\a -> a { sp = max 0.2 (sp a - 0.2) }) m
  Ch 'm' -> m { mixed = not (mixed w), logs = [] }
  Ch 't' -> m { ghost = not (ghost w) }
  Ch 'n' -> open (tale w) m { seed0 = seed0 w + 1 }
  _ | digitOf k >= 1 && digitOf k <= 4 -> open (digitOf k - 1) m { mixed = False }
    | otherwise -> w
  where
    m = w { auto = False }
    a0 = shOf (cast w) (pick w)
    (j0, j1) = case pick w of { 0 -> (1, 2); 1 -> (0, 2); _ -> (0, 1) }
    opts = [(Wait, j0), (Walk, j0), (Chase, j0), (Chase, j1), (Flee, j0), (Flee, j1), (Between, j0)]
    here = fromMaybe 0 (listToMaybe [ i | (i, (r, o)) <- ixs opts, r == rule a0, r `notElem` [Chase, Flee] || o == to a0 ])
    turn d = let (r, o) = at' opts ((here + d) `mod` length opts) (Wait, j0) in (edit (\a -> a { rule = r, to = o }) m) { logs = [], twin = [] }
    edit f q = let c = cast q in q { cast = case pick q of { 0 -> c { s0 = f (s0 c) }; 1 -> c { s1 = f (s1 c) }; _ -> c { s2 = f (s2 c) } } }

-- ---- 画面
scene :: Env -> World -> Picture
scene env w = view env
  [ townBg env, hudTitle env "Triangles and a circle" "1-4 story  Z shape  LEFT RIGHT its rule  UP DOWN its speed  M mix with another day  T what-if ghost  N new start  A auto  R restart  S save"
  , stage (30, 84, lw, h) w, side (48 + lw, 84, wd - lw - 18, h) w, autoBadge env (auto w), drawSelfTest env ]
  where { wd = envW env - 60; lw = wd * 0.63; h = envH env - 124 }

shapeAt :: Int -> Float -> Float -> Float -> Double -> Double -> Float -> Picture     -- 番号、場所、1 m のピクセル数、速さ、こさ
shapeAt i x y k u v a = Pictures
  [ if a > 200 then ell 26 ink (x + r * 0.12) (y + r * 0.2) (r * 1.9) (r * 1.8) else Blank
  , if i == 2 then dotA a c x y (r * 2) else turnAt x y (if hyp u v > 0.05 then atan2 v u + pi / 2 else 0) [ polyA a c [(0, -r * 1.15), (r, r * 0.8), (-r, r * 0.8)] ] ]
  where { r = d2f (sizeOf i) * k; c = shapeCol i }

shapeCol :: Int -> RGB
shapeCol i = at' [ren, bin, kara] i kara

pairs :: World -> [(Int, Int, Double, Double)]
pairs w = [ (i, j, f i j, f j i) | (i, j) <- [(0, 1), (1, 2), (0, 2)] ]
  where f i j = if length (logs w) > 20 then toward (logs w) i j else 0

stage :: Box -> World -> Picture              -- 紙芝居の舞台
stage (x, y, w, h) st = Pictures (
  [ sheet x y w h "", keepPic (show ("stage", bx, by, bw, bh)) (Pictures [ roundA 255 (mixCol ren ink 0.25) 8 (bx - 9) (by - 9) (bw + 18) (bh + 18), clipBox bx by bw bh 4 back ])
  , clipBox bx by bw bh 4 (
      [ dotA (i2f n / i2f nl * 70) (shapeCol i) (mX v (rx r)) (mY v (ry r)) 7 | (n, row) <- ixs (logs st), n `mod` 4 == 0, n >= 40, (i, r) <- ixs row ]
      ++ [ shapeAt p (mX v (sx a)) (mY v (sy a)) (k * 0.8) (vx end) (vy end) (14 + i2f q * 3) | ghost st, not (mixed st), (q, a) <- ixs ghosts ]) ]
  ++ [ Pictures [ shapeAt i (mX v (rx r)) (mY v (ry r)) k (ru r) (rv r) 255, if i == p then ringAt 255 1.5 ink (mX v (rx r)) (mY v (ry r)) (d2f (sizeOf i) * k * 2.9) else Blank ] | (i, r) <- ixs (rowOf (cast st) (if mixed st then Just (other st) else Nothing)) ]
  ++ [ drawChips (map fst tales) (tale st) (x + 16) (y + 14)
     , sayFit (if told > 0 then "\"" ++ tell told (at' names ta "") (at' names tb "") ++ "\"" else "\"... what story is this?\"") (x + w / 2) (y + h - 34) ink 19 C (w - 30)
     , sayFit (if mixed st then "Only the small triangle is swapped with its motion from another day (M)" else "What do you see? There is no single right answer.") (x + w / 2) (y + h - 12) (if mixed st then badc else dimc) 14 C (w - 30) ])
  where
    v = fitView (x + 14, y + 60, w - 28, h - 132) roomW roomH
    k = d2f (oK v)
    (bx, by, bw, bh) = (mX v 0, mY v 0, mL v roomW, mL v roomH)
    nl = max 1 (length (logs st))
    pale = (232, 224, 186)
    back = [ boxA 255 (248, 236, 208) bx by bw bh, hillBand bx bw (by + bh * 0.32) 14 (by + bh) pale 0.6, hillBand bx bw (by + bh * 0.66) 11 (by + bh) (222, 218, 178) 2.7 ]
      ++ [ houseFront (bx + bw * (0.05 + i2f i * 0.2)) (by + bh * 0.3) (bw * 0.09) (bh * 0.2) (244, 228, 196) (mixCol (at' [ren, sora, bin] (i `mod` 3) ren) (244, 228, 196) 0.55) 0 | i <- [0 .. 4 :: Int] ]
      ++ [ treeAt (bx + bw * (0.02 + i2f i * 0.16)) (by + bh * (if odd i then 1.04 else 0.34)) (bh * 0.15) (mixCol bin pale 0.6) | i <- [0 .. 6 :: Int] ]
    p = pick st
    me = shOf (cast st) p
    runs = scanl (\c _ -> ticks 10 c) (cast st) { off = if rule me == Between then 0 else to me } [1 .. 9 :: Int]     -- もしも相手がいなかったら（1.5 秒ぶん）
    ghosts = map (`shOf` p) (drop 1 runs)
    end = foldl' (\_ a -> a) me ghosts
    (ta, tb, told) = case pairs st of
      (q0 : qs) -> let { score (_, _, a, b) = abs a + abs b; (i, j, a, b) = foldl' (\q r -> if score r > score q then r else q) q0 qs } in (i, j, seen a b)
      [] -> (0, 1, 0)

side :: Box -> World -> Picture
side (x, y, w, h) st = Pictures (
  [ sheet x y w h "The story you see (last 8 s of motion)", say "<- away" (x + 104) (y + 48) rend 14 L, say "toward ->" (x + w - 62) (y + 48) bind 14 R ]
  ++ concat [ [ row i j a (y + 66 + 68 * i2f n), row j i b (y + 92 + 68 * i2f n) ] | (n, (i, j, a, b)) <- ixs (pairs st) ]
  ++ [ say "The real rules, and \"what if\"" (x + 16) y0 ink 15 L, sayFit "Without the other: how many m off after 2.5 s?" (x + 16) (y0 + 20) dimc 14 L (w - 30) ]
  ++ concat [ [ if i == pick st then roundA 255 palk 8 (x + 10) (y1 - 18) (w - 20) 50 else Blank, shapeAt i (x + 34) (y1 + 6) 24 0 0 255
              , sayFit (ruleName (rule a) ++ (if rule a `elem` [Chase, Flee] then " (" ++ at' names (to a) "" ++ ")" else "") ++ "  " ++ fmtN (sp a) 1 ++ " m/s") (x + 60) (y1 + 1) ink 14 L (w - 76)
              , sayFit (joinWith "   " [ at' names j "" ++ " " ++ (if q > 0.02 then fmtN q 1 ++ " m" else "0") | j <- [0 .. 2], j /= i, let q = tw i j ]) (x + 60) (y1 + 22) (if tw i (to a) > 0.02 || rule a == Between then okc else dimc) 14 L (w - 76) ]
            | i <- [0 .. 2], let { a = shOf (cast st) i; y1 = y0 + 50 + i2f i * 62 } ]
  ++ [ sayBox (if mixed st then "Unrelated motions have no steady direction, so the story fades too." else if tale st == 2 then "The circle only strolls. Being followed makes it look as if it flees, but \"what if\" says 0." else "The viewer makes the story. The shapes think nothing.") (x + 16) (y0 + 246) (w - 32) dimc ])
  where
    y0 = y + 284
    tw i j = at' (at' (twin st) i []) j 0
    row i j v yy = Pictures [ shapeAt i (x + 34) yy 20 0 0 255, say "->" (x + 50) (yy + 5) dimc 14 L, shapeAt j (x + 82) yy 20 0 0 255, roundA 255 linec 5 (cx - bw) (yy - 5) (bw * 2) 10
        , roundA 255 (if v >= 0 then bin else ren) 3 (if v >= 0 then cx else cx + d2f v * bw) (yy - 5) (abs (d2f v) * bw) 10, boxA 255 ink (cx - 1) (yy - 8) 2 16, say (fmtN v 2) (x + w - 16) (yy + 5) ink 14 R ]
      where { bw = (w - 170) / 2; cx = x + 104 + bw }

-- ---------- やってみよう ----------
-- 1. 1 のお話を見て、3 つの形に名前をつけよう。どの動きが、その名前を思いつかせた？
-- 2. 3 で、丸は本当に逃げている？　「もしも」（what if）の数字でたしかめよう
-- 3. M で別の日の動きとまぜると、物語はどうなる？
-- 4. Z と ← → で、「けんかして、仲直り」に見える規則をつくれる？　ロボットの動きにも、同じことが起きる
-- 5. ★ tales に、自分のお話を 1 つ足してみよう（規則、相手の番号、速さ）

-- ---- 自己テスト
runFor :: Plan -> Int -> Int -> Bool -> (Cast, [[Row]])       -- sec 秒動かして、0.1 秒ごとに記録
runFor rules seed sec swap = go (0 :: Int) (begin rules seed) (if swap then Just (begin rules (seed + 500)) else Nothing) []
  where
    go k !c !o acc'
      | k >= sec * 60 = (c, reverse acc')
      | otherwise = let { !c' = tick c; !o' = fmap tick o; r = rowOf c' o' } in case o' of { Just !_ -> next k c' o' r acc'; Nothing -> next k c' o' r acc' }
    next k c o r acc' = go (k + 1) c o (if k `mod` 6 == 0 then foldl' (flip seq) () r `seq` (r : acc') else acc')

selfTest :: [(String, Bool)]
selfTest =
  [ ("形は、いつも舞台の中にいる", and [ a | (a, _, _, _, _, _, _) <- rs ])
  , ("植えた「追う・逃げる」が、物語として読みとれる（20 回中 18 回より多い）", times [ a | (_, a, _, _, _, _, _) <- rs ] >= 18)
  , ("散歩する丸も、つけられると「逃げている」ように見える（20 回中 18 回より多い）", times [ a | (_, _, a, _, _, _, _) <- rs ] >= 18)
  , ("別の日の動きとまぜると、追いかけっこはほとんど読みとれない", times [ a | (_, _, _, a, _, _, _) <- rs ] <= 1 && times [ a | (_, _, _, _, a, _, _) <- rs ] <= 5)
  , ("もしもの答え：逃げる形は変わり、散歩の形は少しも変わらない", and [ a | (_, _, _, _, _, a, _) <- rs ])
  , ("間に入る形は、ほとんどの時間、2 つの間にいる", let ms = concat [ a | (_, _, _, _, _, _, a) <- rs ] in i2d (times ms) / i2d (length ms) > 0.8)
  , ("追う方が速ければ、間は毎回ちぢみ、追いつく", chaseOk)
  , ("同じはじまりなら、同じ動き", let f s = hash6 [ q | r <- snd (runFor (planOf 1) s 5 False), a <- r, q <- [rx a, ry a, ru a, rv a] ] in f 3 == f 3 && f 3 /= f 4) ]
  where
    times = length . filter id
    rs = map one [1 .. 20]
    one s =
      let (ac, a) = runFor (planOf 0) s 20 False
          (gc, g) = runFor (planOf 2) s 20 False
          (_, m) = runFor (planOf 0) s 20 True
          (wc, w) = runFor (planOf 3) s 20 False
          (_, b) = runFor (planOf 1) s 12 False
          inside = and [ rx p >= r - 1e-9 && rx p <= roomW - r + 1e-9 && ry p >= r - 1e-9 && ry p <= roomH - r + 1e-9 | rows <- [a, g, w, b], row <- rows, (i, p) <- ixs row, let r = sizeOf i ]
          chased q = seen (toward q 0 1) (toward q 1 0) == 1
      in ( inside, chased a, toward g 1 2 > 0.4 && toward g 2 1 < -0.4, chased m, chased w
         , replies ac 1 0 > 0.05 && replies gc 2 1 == 0 && replies wc 0 1 == 0
         , [ u > 0 && u < 1 | [p, r, c] <- drop 40 b, let { dx = rx r - rx p; dy = ry r - ry p; u = ((rx c - rx p) * dx + (ry c - ry p) * dy) / (dx * dx + dy * dy) } ] )
    chaseOk = let c = begin [(Chase, 1, 1.5), (Walk, 0, 1.2), (Wait, 0, 1)] 4 in go (0 :: Int) True 9 c { s0 = (s0 c) { sx = 1, sy = 1 }, s1 = (s1 c) { sx = 8, sy = 5 } }
    go k far d c
      | k >= 900 || e < nearD + 0.1 = far && d < 1.2
      | otherwise = go (k + 1) (far && not (k > 0 && e > d - 0.3 * dt01 * 0.9)) e (tick c)
      where e = hyp (sx (s0 c) - sx (s1 c)) (sy (s0 c) - sy (s1 c))

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（絵本の町：クリーム色の空、れんが、びんの緑、からし色 = ロボット）
type RGB = (Float, Float, Float)

sky, panelc, ink, dimc, linec, ren, rend, palr, bin, bind, palg, kara, karad, palk, sora, pals, sumi, okc, badc :: RGB
sky = (250, 241, 220)                         -- 空
panelc = (255, 251, 241)                      -- 紙
ink = (60, 46, 42)                            -- 文字
dimc = (108, 92, 82)                          -- 小さい文字
linec = (228, 214, 188)
ren = (192, 88, 60)                           -- れんが
rend = (152, 56, 34)
palr = (246, 216, 200)
bin = (40, 96, 78)                            -- びんの緑
bind = (22, 72, 56)
palg = (208, 224, 208)
kara = (224, 168, 54)                         -- からし（ロボット）
karad = (138, 90, 8)
palk = (251, 232, 184)
sora = (104, 150, 176)                        -- 空の青
pals = (212, 228, 234)
sumi = (146, 98, 130)                         -- すみれ
okc = (30, 100, 70)
badc = (176, 44, 36)

five :: Int -> RGB                            -- 見分ける 5 色
five i = at' [ren, bin, sora, sumi, kara] (i `mod` 5) kara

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
box x y w h = Pictures [roundA 255 (250, 243, 228) 4 x y w h, Color (col linec) (poly (roundPts 4 x y w h))]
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

-- 絵本の町のうしろ絵：空、屋根の列、丘
townBg :: Env -> Picture
townBg env = keepPic (show ("town", w, h)) (Pictures (
  [ boxA 255 (mixCol (252, 246, 230) (244, 226, 190) ((i2d k + 0.5) / 60)) 0 (i2f k * h / 60) w (h / 60 + 0.6) | k <- [0 .. 59 :: Int] ]
  ++ [ dotA 60 kara (w - 70) 34 60 ]
  ++ concat [ [ boxA 24 c x (60 - q) d q, polyA 24 c [(x - 3, 60 - q), (x + d + 3, 60 - q), (x + d / 2, 48 - q)] ]
            | i <- [0 .. 25 :: Int], let { x = w * 0.42 + i2f i * w * 0.026; q = 14 + i2f ((i * 7) `mod` 5) * 5; d = w * 0.024; c = at' [ren, bin, kara, sora] ((i * 3) `mod` 4) ren } ]
  ++ [ under' 30 bin h [ (x, h - 34 - 16 * sin (x / 170) - 8 * sin (x / 61)) | i <- [0 .. ceiling (w / 20) :: Int], let x = 20 * i2f i ] ]))
  where { w = envW env; h = envH env }

-- 左上の見出し（小さな家の印）と、操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ boxA 255 kara 31 31 20 15, polyA 255 ren [(27, 32), (55, 32), (41, 18)], boxA 255 bin 37 37 8 9, say t 64 41 ink 21 L, sayFit s 30 68 dimc 14 L (envW env - 60) ]

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 206) (envH env - 14) (if on then rend else dimc) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> Picture     -- 切り紙のような 1 枚の紙（最後は見出し）
sheet x y w h ttl = Pictures [ roundA 30 ink 12 (x + 4) (y + 5) w h, roundA 255 panelc 12 x y w h, if null ttl then Blank else sayFit ttl (x + 16) (y + 25) ink 15 L (w - 28) ]

under' :: Float -> RGB -> Float -> [(Float, Float)] -> Picture     -- 折れ線（左から右）より下、y = yb までを塗る
under' a c yb ps = Color (colA a c) (Pictures (zipWith (\(x1, y1) (x2, y2) -> Polygon [(x1, y1), (x2 + e, y2), (x2 + e, yb), (x1, yb)]) ps (drop 1 ps)))
  where e = if a >= 255 then 0.6 else 0                              -- 不透明な色なら、少し重ねて、つぎ目を見えなくする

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

count :: Int -> Rand Bool -> Rand Int         -- n 回ためして、True になった回数
count n m = go n 0
  where go k !c = if k <= 0 then pure c else do { b <- m; go (k - 1) (if b then c + 1 else c) }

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
-- ---- えらぶ札（クリックでも選べる。番号つき）
chipBoxes :: [String] -> Float -> Float -> [Box]
chipBoxes items x y = [ (l, y, w, 28) | (l, w) <- zip (scanl (\a w -> a + w + 8) x ws) ws ]
  where ws = [ textW (show i ++ " " ++ s) 14 + 24 | (i, s) <- zip [1 :: Int ..] items ]

drawChips :: [String] -> Int -> Float -> Float -> Picture     -- sel = 選んでいる番号（0 から）
drawChips items sel x y = Pictures [ Pictures [ roundA 255 linec 14 (l - 0.5) (t - 0.5) (w + 1) (h + 1), roundA 255 (if i == sel then ink else panelc) 14 l t w h, say (show (i + 1) ++ " " ++ s) (l + 12) (t + 19) (if i == sel then panelc else ink) 14 L ] | (i, (s, (l, t, w, h))) <- ixs (zip items (chipBoxes items x y)) ]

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
-- ---- 直線や曲線のあてはめ（最小二乗法）
solveLin :: [[Double]] -> [Double] -> [Double]      -- 連立 1 次方程式（ガウスの消去法、行の入れかえつき）
solveLin m0 b0 = go 0 (zipWith (\r b -> r ++ [b]) m0 b0)
  where
    n = length b0
    go c m
      | c >= n = [ at' r n 0 / at' r i 1 | (i, r) <- ixs m ]
      | otherwise =
          let p = c + argMax [ abs (at' r c 0) | r <- drop c m ]
              rowP = at' m p []
              m1 = [ if i == c then rowP else if i == p then at' m c [] else r | (i, r) <- ixs m ]
              elim r = let g = at' r c 0 / at' rowP c 1 in forceD (zipWith (\u v -> u - g * v) r rowP)
          in go (c + 1) [ if i == c then r else elim r | (i, r) <- ixs m1 ]

forceD :: [Double] -> [Double]                -- リストの中身まで計算しておく
forceD xs = foldl' (\u v -> v `seq` u) () xs `seq` xs

fitLsq :: [[Double]] -> [Double] -> ([Double], [Double])   -- 最小二乗法：y ≒ Σ b_k·x_k → (係数 b, 係数の標準誤差)
fitLsq xs y = (b, se)
  where
    k = length (concat (take 1 xs))
    cols = [ U.fromList [ at' r i 0 | r <- xs ] | i <- [0 .. k - 1] ]
    yv = U.fromList y
    dotU u v = U.foldl' (+) 0 (U.zipWith (*) u v)
    a = [ forceD [ dotU p q | q <- cols ] | p <- cols ]
    b = solveLin a [ dotU p yv | p <- cols ]
    pr = foldl' (U.zipWith (+)) (U.replicate (length y) 0) [ U.map (* c) p | (c, p) <- zip b cols ]
    rss = U.foldl' (\s e -> s + e * e) 0 (U.zipWith (-) yv pr)
    s2 = rss / i2d (max 1 (length xs - k))
    se = [ sqrt (max 0 (s2 * at' (solveLin a [ if i == j then 1 else 0 | j <- [0 .. k - 1] ]) i 0)) | i <- [0 .. k - 1] ]
-- ---- 部屋を上から見る：(oX, oY) = 部屋の原点が画面のどこか、oK = 1 m が何ピクセルか
data View = View { oX, oY, oK :: !Double }

mX, mY :: View -> Double -> Float             -- 部屋（m）→ 画面
mX v x = d2f (oX v + x * oK v)
mY v y = d2f (oY v + y * oK v)

unX, unY :: View -> Float -> Double           -- 画面 → 部屋（m）
unX v sx = (f2d sx - oX v) / oK v
unY v sy = (f2d sy - oY v) / oK v

mL :: View -> Double -> Float                 -- 長さ（m）→ ピクセル
mL v r = d2f (r * oK v)

fitView :: Box -> Double -> Double -> View    -- 広さ wm × hm メートルを、窓にちょうど入れる
fitView (x, y, w, h) wm hm = View (f2d x + (f2d w - wm * k) / 2) (f2d y + (f2d h - hm * k) / 2) k
  where k = min (f2d w / wm) (f2d h / hm)

clipB :: Box -> Float -> [Picture] -> Picture -- 絵を、窓の中だけに
clipB (x, y, w, h) r = clipBox x y w h r

angDiff :: Double -> Double -> Double         -- 向きの差（−π〜π）
angDiff a b = if d > pi then d - 2 * pi else if d <= -pi then d + 2 * pi else d
  where d = jsRem (a - b) (2 * pi)

hyp :: Double -> Double -> Double             -- 直角三角形の、斜めの長さ
hyp x y = sqrt (x * x + y * y)

-- 割った余り。符号は割られる数にそろう（p5.js の % と同じ。C の fmod を使う）
foreign import ccall unsafe "math.h fmod" cFmod :: Double -> Double -> Double

jsRem :: Double -> Double -> Double
jsRem = cFmod
-- ---- 町の絵：家と木と丘
houseFront :: Float -> Float -> Float -> Float -> RGB -> RGB -> Double -> Picture   -- (x, y) = 左下のかど、壁と屋根の色、窓の明かり 0〜1
houseFront x y w h wall roofC lit = Pictures
  [ boxA 24 ink (x + 4) (y - h * 0.62 + 4) w (h * 0.62), boxA 255 (mixCol roofC ink 0.25) (x + w * 0.7) (y - h * 0.98) (w * 0.12) (h * 0.3), boxA 255 wall x (y - h * 0.64) w (h * 0.64)
  , polyA 255 roofC [(x - w * 0.08, y - h * 0.62), (x + w * 1.08, y - h * 0.62), (x + w / 2, y - h)]
  , roundA 255 door (w * 0.1) (x + w * 0.39) (y - h * 0.3) (w * 0.22) (h * 0.28), boxA 255 door (x + w * 0.39) (y - h * 0.15) (w * 0.22) (h * 0.15)
  , roundA 255 win 2 (x + w * 0.1) (y - h * 0.5) (w * 0.2) (h * 0.17), roundA 255 win 2 (x + w * 0.7) (y - h * 0.5) (w * 0.2) (h * 0.17) ]
  where { door = mixCol roofC ink 0.35; win = mixCol (92, 104, 118) (255, 222, 120) lit }

treeAt :: Float -> Float -> Float -> RGB -> Picture
treeAt x y s c = Pictures [ ell 24 ink x y (s * 0.6) (s * 0.1), boxA 255 (122, 84, 58) (x - s * 0.05) (y - s * 0.4) (s * 0.1) (s * 0.4), ell 255 c x (y - s * 0.66) (s * 0.56) (s * 0.7), ell 26 (255, 255, 255) (x - s * 0.08) (y - s * 0.74) (s * 0.26) (s * 0.36) ]

hillBand :: Float -> Float -> Float -> Float -> Float -> RGB -> Float -> Picture    -- 丘：左、幅、高さの線、起伏、下のはし、色、ずれ
hillBand x w y amp base c ph = under' 255 c base [ (x + w * i / 40, y - amp * sin (i / 7 + ph) - amp * 0.4 * sin (i / 3.1 + 2 * ph)) | k <- [0 .. 40 :: Int], let i = i2f k ]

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
