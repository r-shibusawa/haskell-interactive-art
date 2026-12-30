-- ============================================
-- 06 相手から見えるもの ─ 棚の向こうは、相手には見えない。「左の湯のみ」は、だれから見た左？ ロボットが相手の場所と向きに立って考え直すと、頼まれた品がわかる。
-- 見えるかどうか：目と品を結ぶ線が、棚に当たらなければ見える。左右：向いている方向の右手がわへ、どれだけ離れているかで並べる。
-- 聞き方 3 つ：1 自分から見て　2 相手から見て　3 相手から見て、しかも相手に見えている品だけから。話す人は、自分に見える品だけから選ぶ（模型）。
-- 1〜3 聞き方　← → 言い方（左の・右の・手前の・奥の）　ドラッグ 人・ロボット・湯のみ　N 別の部屋　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at, rose, arc, violet)
import qualified Art as A
import Control.Monad (foldM, when)
import Data.Bits (shiftR, xor, (.|.))
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (find, foldl', sort)
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

hows, says :: [String]                        -- 聞き方と、言い方
hows = ["from my view", "from their view", "only what they can see"]
says = ["left", "right", "nearest", "farthest"]

roomW, roomH :: Double
roomW = 9
roomH = 6.4

shelves :: [(Double, Double, Double, Double)] -- ★ 棚 (x, y, 幅, 奥行)（m）
shelves = [(2.9, 1.7, 0.3, 1.2), (5.0, 3.9, 1.6, 0.3), (6.4, 1.6, 0.3, 1.3)]

type P = (Double, Double)

cups0 :: [P]                                  -- 湯のみの場所
cups0 = [(3.7, 2.2), (4.7, 2.5), (5.6, 2.1), (4.3, 3.4), (5.4, 3.35)]

data Eye = Eye { ex, ey, eth :: !Double }     -- 見る人の場所と向き

data Grip = NoGrip | GripYou | GripMe | GripCup !Int deriving Eq

data World = World { how, word :: !Int, me, you :: !Eye, cups :: ![P], seed :: !Int, grip :: !Grip, clock :: !Double, auto :: !Bool }

nearShelf :: Double -> P -> Bool              -- 棚のまわり m メートル以内か
nearShelf m (x, y) = any (\(a, b, w, h) -> x > a - m && x < a + w + m && y > b - m && y < b + h + m) shelves

facing :: Double -> Double -> Eye             -- 机のまん中を向いて立つ
facing x y = Eye x y (atan2 (2.8 - y) (4.7 - x))

place :: World -> World                       -- 部屋の用意。seed 1 はきまった部屋、ほかは湯のみをまき直す
place w = w { you = facing 1.2 2.4, me = facing 7.9 3.4, cups = if seed w > 1 then withSeed (60 + seed w) (replicateR 5 (scatter 0.35 (2.4, 7.2) (1, 5.4))) else cups0 }

scatter :: Double -> (Double, Double) -> (Double, Double) -> Rand P    -- 棚からはなれた所に 1 つまく
scatter m (x0, x1) (y0, y1) = do { x <- rndRange x0 x1; y <- rndRange y0 y1; if nearShelf m (x, y) then scatter m (x0, x1) (y0, y1) else pure (x, y) }

start06 :: World
start06 = place (World 2 0 (facing 0 0) (facing 0 0) [] 1 NoGrip 0 True)

-- ---- 見えるか・どちら側か
hitSeg :: P -> P -> (P, P) -> Double          -- a から b への線が、線分 cd に当たる所（a = 0、b = 1。当たらなければ ∞）
hitSeg (ax, ay) (bx, by) ((cx, cy), (dx, dy))
  | abs k < 1e-12 = 1 / 0
  | t >= 0 && u >= -1e-9 && u <= 1 + 1e-9 = t
  | otherwise = 1 / 0
  where { (r0, r1') = (bx - ax, by - ay); (s0, s1) = (dx - cx, dy - cy); k = r0 * s1 - r1' * s0; (q0, q1) = (cx - ax, cy - ay); t = (q0 * s1 - q1 * s0) / k; u = (q0 * r1' - q1 * r0) / k }

sides :: (Double, Double, Double, Double) -> [(P, P)]
sides (x, y, w, h) = [((x, y), (x + w, y)), ((x + w, y), (x + w, y + h)), ((x + w, y + h), (x, y + h)), ((x, y + h), (x, y))]

sees :: Eye -> P -> Bool
sees p c = not (any (\s -> any (\l -> hitSeg (ex p, ey p) c l < 1) (sides s)) shelves)

zone :: Eye -> [P]                            -- 見える範囲の多角形：棚の角と部屋の角へ、少しずらした光線も出す
zone p = [ (ex p + cos t * m, ey p + sin t * m) | t <- sort (concat [ [t - 1e-4, t, t + 1e-4] | ((a, b), _) <- walls, let t = atan2 (b - ey p) (a - ex p) ]), let m = foldl' min (1 / 0) [ hitSeg (ex p, ey p) (ex p + cos t, ey p + sin t) l | l <- walls ], isFin m ]
  where walls = concatMap sides (shelves ++ [(0, 0, roomW, roomH)])

rightOf :: Eye -> P -> Double                 -- p の右手がわへ何 m（マイナスなら左）
rightOf p (x, y) = negate (x - ex p) * sin (eth p) + (y - ey p) * cos (eth p)

pickCup :: Eye -> Int -> [(Int, P)] -> Int    -- 言い方に合う品（なければ −1）
pickCup p wd list = if null list then -1 else fst (at' list (argMin [ v c | (_, c) <- list ]) (-1, (0, 0)))
  where v c@(x, y) = case wd of { 0 -> rightOf p c; 1 -> negate (rightOf p c); 2 -> far; _ -> negate far } where far = sqrt ((x - ex p) * (x - ex p) + (y - ey p) * (y - ey p))

meant :: World -> Int -> Int                  -- 話す人が言いたい品
meant w wd = pickCup (you w) wd (filter (sees (you w) . snd) (ixs (cups w)))

heard :: World -> Int -> Int -> Int           -- 聞き方 h のロボットが取る品（自分に見える品から）
heard w h wd = case h of { 0 -> pickCup (me w) wd seen; 1 -> pickCup (you w) wd seen; _ -> pickCup (you w) wd (filter (sees (you w) . snd) seen) }
  where seen = filter (sees (me w) . snd) (ixs (cups w))

main :: IO ()
main = runSketch (sketch "121-06 What they can see" start06)
  { skBack = col washi
  , skStart = \_ -> printSelfTest selfTest >> pure start06
  , skStep = \_ dt w -> pure (if auto w then walk w { clock = clock w + frameDt dt } else w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "perspective" env (scene env w) >> pure w
      k -> pure (onKey k (onMouse env ev w)) }

walk :: World -> World                        -- 自動：人が歩きまわり、聞き方と言い方が変わる
walk w = w { you = facing (clampv (4.7 + 4.1 * cos a) 0.6 8.4) (clampv (2.9 + 2.9 * sin a) 0.6 5.8), me = facing (ex (me w)) (ey (me w)), how = floorI (fmod c 36 / 12) `mod` 3, word = floorI (c / 4) `mod` 4 }
  where { c = clock w; a = 3.3 + 0.75 * sin (2 * pi * c / 23) }

onMouse :: Env -> Event -> World -> World
onMouse env ev w
  | Just c <- clickOf env ev >>= chipHit hows 30 85 = w { how = c, auto = False }
  | Just p <- clickOf env ev = let g = found (unXY v p) in if g == NoGrip then w { grip = g } else w { grip = g, auto = False }
  | releaseOf ev = w { grip = NoGrip }
  | motionOf ev, grip w /= NoGrip, (x0, y0) <- unXY v (mouseP env), let { x = clampv x0 0.4 (roomW - 0.4); y = clampv y0 0.4 (roomH - 0.4) }, not (nearShelf 0.2 (x, y)) = case grip w of
      GripYou -> w { you = facing x y }
      GripMe -> w { me = facing x y }
      GripCup i -> w { cups = modifyAt i (const (x, y)) (cups w) }
      NoGrip -> w
  | otherwise = w
  where
    v = roomAt env
    near' r (x, y) (a, b) = sqrt ((x - a) * (x - a) + (y - b) * (y - b)) < r
    found p | near' 0.45 p (ex (me w), ey (me w)) = GripMe
            | near' 0.45 p (ex (you w), ey (you w)) = GripYou
            | otherwise = maybe NoGrip (GripCup . fst) (find (near' 0.3 p . snd) (ixs (cups w)))

onKey :: Btn -> World -> World
onKey k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start06
  ArrR -> m { word = (word w + 1) `mod` 4 }
  ArrL -> m { word = (word w + 3) `mod` 4 }
  Ch 'n' -> place m { seed = seed w + 1 }
  _ | digitOf k >= 1 && digitOf k <= 3 -> m { how = digitOf k - 1 }
    | otherwise -> w
  where m = w { auto = False }

-- ---- 画面
roomBox, sideBox :: Env -> Box
roomBox env = (30, 122, (envW env - 60) * 0.68, envH env - 162)
sideBox env = let w = envW env - 60 in (48 + w * 0.68, 122, w * 0.32 - 18, envH env - 162)

roomAt :: Env -> Vw
roomAt env = let (x, y, w, h) = roomBox env in fitView (x + 10, y + 10, w - 20, h - 20) roomW roomH

scene :: Env -> World -> Picture
scene env w = view env
  [ shojiBg env, hudTitle env "What they can see" "1-3 way of listening   LEFT RIGHT word (left, right, nearest, farthest)   Drag the person, robot or cups   N another room   A auto   R restart   S save", drawChips hows (how w) 30 85
  , room env w, side (sideBox env) w, autoBadge env (auto w), drawSelfTest env ]

letter :: Int -> String
letter i = at' ["A", "B", "C", "D", "E"] i "?"

cupMark :: Float -> Float -> Float -> Int -> Bool -> Picture      -- 上から見た湯のみ（うすい = 人から見えない）
cupMark x y r i dim = Pictures [ ell (if dim then 24 else 50) kage (x + r * 0.3) (y + r * 0.35) (r * 2.1) (r * 2), dotA 255 (if dim then mixCol (five i) panelc 0.55 else five i) x y (r * 2), dotA 255 (if dim then (226, 228, 210) else (206, 220, 160)) x y (r * 1.4), say (letter i) x (y + 5) ink 14 C ]

room :: Env -> World -> Picture
room env w = Pictures (
  [ sheet bx by bw bh "", clipBox (mX v 0) (mY v 0) (d2f roomW * k) (d2f roomH * k) 4 (
      [ boxA 255 (146, 136, 126) (mX v 0) (mY v 0) (d2f roomW * k) (d2f roomH * k), light 190 (226, 232, 240) (you w), light 92 (255, 214, 160) (me w) ]
      ++ [ seg 26 1 (60, 50, 40) (mX v 0) (mY v (i2d j * 0.55)) (mX v 9) (mY v (i2d j * 0.55)) | j <- [0 .. 12 :: Int] ]
      ++ concat [ [ roundA 90 kage 3 (mX v a + 7) (mY v b + 8) (d2f c * k) (d2f d * k), roundA 255 (mixCol kir ink 0.3) 3 (mX v a) (mY v b) (d2f c * k) (d2f d * k) ]
                  ++ [ boxA 200 (five (q * 2)) (mX v (a + (if c > d then u * c - 0.09 else 0.07))) (mY v (b + (if c > d then 0.07 else u * d - 0.09))) (0.16 * k) (0.16 * k) | q <- [0 .. 5 :: Int], let u = (i2d q + 0.5) / 6 ] | (a, b, c, d) <- shelves ]) ]
  ++ [ cupMark (mX v a) (mY v b) (0.2 * k) i (not (sees (you w) c)) | (i, c@(a, b)) <- ixs (cups w) ]
  ++ mark want aoid 0.62 ++ mark got kakid 0.82
  ++ [ dashSeg 255 1.5 c a b (mX v p) (mY v q) | (i, c, (a, b)) <- [(want, aoid, (hx, hy)), (got, kakid, (rx, ry))], i >= 0, let (p, q) = at' (cups w) i (0, 0) ]
  ++ [ personTop hx hy (eth (you w)) (k * 1.3) aoi Nothing, robotTop rx ry (eth (me w)) (k * 1.25) 0.8 ]
  ++ concat [ [ arrowTo (px + s * nx * 0.42 * k) (py + s * ny * 0.42 * k) (px + s * nx * 0.85 * k) (py + s * ny * 0.85 * k) c 2.5 10, say (if s < 0 then "left" else "right") (px + s * nx * 1.08 * k) (py + s * ny * 1.05 * k + 5) c 15 C ] | s <- [-1, 1] ]
  ++ [ sayTag env (if want < 0 then "(hidden by the shelves)" else "The " ++ at' says (word w) "" ++ " cup, please") hx (hy - 0.42 * k) aoid panelc
     , sayTag env (if want < 0 then "They cannot see any cup" else if got < 0 then "I cannot find it" else if got == want then "This one, " ++ letter got ++ "?  Yes" else "This one, " ++ letter got ++ "?  No...") rx (ry - 0.42 * k) (if got == want then okc else badc) palk ])
  where
    (bx, by, bw, bh) = roomBox env
    v = roomAt env
    k = vk v
    want = meant w (word w)
    got = heard w (how w) (word w)
    light a c p = let q = [ (mX v s, mY v t) | (s, t) <- zone p ] in fanA a c (mX v (ex p), mY v (ey p)) (q ++ take 1 q)
    mark i c r = [ ringAt 255 3.5 c (mX v a) (mY v b) (r * k) | i >= 0, let (a, b) = at' (cups w) i (0, 0) ]
    (hx, hy) = (mX v (ex (you w)), mY v (ey (you w)))
    (rx, ry) = (mX v (ex (me w)), mY v (ey (me w)))
    p' = if how w > 0 then you w else me w
    c = if how w > 0 then aoid else kakid
    (px, py) = (mX v (ex p'), mY v (ey p'))
    (nx, ny) = (d2f (negate (sin (eth p'))), d2f (cos (eth p')))

side :: Box -> World -> Picture
side (x, y, w, h) st = Pictures (
  [ sheet x y w h "Who can see which cup?" ] ++ [ cupMark (cx i) y0 13 i False | i <- [0 .. 4] ]
  ++ concat [ say n (x + 18) yy c 14 L : [ if s then dotA 255 c (cx i) (yy - 5) 13 else say "-" (cx i) yy dimc 14 C | (i, q) <- ixs (cups st), let s = sees p q ] | (r, (n, p, c)) <- ixs [("person", you st, aoid), ("robot", me st, kakid)], let yy = y0 + 40 + i2f r * 30 ]
  ++ [ say ("\"The " ++ at' says (word st) "" ++ " cup\", heard in 3 ways") (x + 18) y2 ink 15 L ]
  ++ concat [ [ roundA 255 (if i == how st then palk else (242, 240, 234)) 4 (x + 14) yy (w - 28) 38, say (show (i + 1) ++ " " ++ n) (x + 26) (yy + 24) ink 14 L ] ++ [ cupMark (x + w - 84) (yy + 19) 12 g False | g >= 0 ]
              ++ [ if want < 0 then say "-" (x + w - 36) (yy + 26) dimc 20 C else okMark (x + w - 36) (yy + 19) 15 (g == want) ]
            | (i, n) <- ixs hows, let { g = heard st i (word st); yy = y2 + 16 + i2f i * 46 } ]
  ++ [ say "Correct over the 4 words" (x + 18) y3 ink 14 L ]
  ++ concat [ [ hbar (x + 18) (y3 + 16 + i2f i * 26) (w - 142) 11 (if n > 0 then i2d t / i2d n else 0) (if i == how st then kaki else aoi), say (show (i + 1) ++ ": " ++ show t ++ " / " ++ show n) (x + w - 18) (y3 + 27 + i2f i * 26) ink 14 R ] | i <- [0 .. 2], let t = length [ () | (q, a) <- known, heard st i q == a ] ]
  ++ [ sayBox "Bright floor = seen by the person; warm floor = seen by the robot. Pale cups are hidden from the person. Way 3 fails only when the cup is hidden from the robot: then move closer, or ask." (x + 18) (y3 + 116) (w - 34) dimc | y3 + 190 < y + h ])
  where
    cx i = x + 90 + (i2f i + 0.5) * (w - 110) / 5
    y0 = y + 58
    y2 = y0 + 112
    y3 = y2 + 178
    want = meant st (word st)
    known = [ (q, a) | q <- [0 .. 3], let a = meant st q, a >= 0 ]
    n = length known

-- ---------- やってみよう ----------
-- 1. 人をロボットのすぐ横へドラッグ。1 と 2 の答えは、いつ同じになる？
-- 2. 向かい合うと、左右は入れかわる。手前と奥は？
-- 3. 人に見えない湯のみを、いちばん左へ置いてみよう。2 と 3 で、答えが分かれる
-- 4. 友だちと向かい合って「左の」と言ってみよう。どちらから見た左で話す？ いつも同じ？ 「窓がわの」なら、まちがえない？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("見える・見えないが、線の上を 1500 点調べた答えと同じ", all (\(s, d) -> s /= d) looks && length (filter fst looks) > 100 && length (filter (not . fst) looks) > 80)
  , ("見える範囲の多角形の広さが、点をまいて数えた広さと合う", and areas)
  , ("向かい合うと、左右がちょうど逆になる", and (map fst turns))
  , ("まっすぐ前へ進んでも、左右は変わらない", and (map snd turns))
  , ("右を向いた人の右手がわは、画面の下", rightOf (Eye 2 3 0) (4, 4) > 0 && rightOf (Eye 2 3 0) (4, 2) < 0)
  , ("頼まれた品がロボットにも見えていれば、3 の聞き方はいつも当たる", win 2 == n && n > 100)
  , ("2 は 1 より当たり、3 には届かない", win 1 > win 0 && win 1 < n) ]
  where
    (looks, areas, turns, asks) = withSeed 6 ((,,,) <$> fmap concat (replicateR 600 look) <*> replicateR 12 area <*> replicateR 100 turn <*> fmap concat (replicateR 300 ask))
    look = do                                 -- (見えるか, 線の上の 1500 点のどれかが棚の中か)。ふちをかすめる線は除く
      a <- rndRange 0.3 8.7
      b <- rndRange 0.3 6.1
      c <- rndRange 0.3 8.7
      d <- rndRange 0.3 6.1
      let { hits m = any (\i -> let u = i2d i / 1500 in nearShelf m (a + (c - a) * u, b + (d - b) * u)) [0 .. 1500 :: Int]; deep = hits (-0.01) }
      pure [ (sees (Eye a b 0) (c, d), deep) | not (nearShelf 0.02 (a, b)), not (nearShelf 0.02 (c, d)), deep == hits 0.01 ]
    area = do                                 -- 多角形の広さと、点をまいて数えた広さ
      a <- rndRange 0.5 2.5
      b <- rndRange 0.5 6
      let p = Eye a b 0
      k <- foldM (\(!m) _ -> do { c <- rndRange 0 9; d <- rndRange 0 6.4; pure (if sees p (c, d) then m + 1 else m) }) (0 :: Int) [1 .. 3000 :: Int]
      let { z = zone p; s = sumOf [ x1 * y2 - x2 * y1 | ((x1, y1), (x2, y2)) <- zip z (drop 1 z ++ take 1 z) ] }
      pure (near (i2d k / 3000 * 57.6) (abs s / 2) 3)
    turn = do
      a <- rndRange (-3) 3
      c <- (,) <$> rndRange 3 6 <*> rndRange 2 4
      let p = Eye (4.5 - 3 * cos a) (3 - 3 * sin a) a
      pure (near (rightOf p c) (negate (rightOf (Eye (4.5 + 3 * cos a) (3 + 3 * sin a) (a + pi)) c)) 1e-9, near (rightOf p c) (rightOf p { ex = ex p + 0.7 * cos a, ey = ey p + 0.7 * sin a } c) 1e-9)
    ask = do
      a <- rndRange 0.6 5.8
      b <- rndRange 0.6 5.8
      cs <- replicateR 5 (scatter 0.3 (2, 7.4) (0.8, 5.6))
      q <- rndInt 4
      let { w = start06 { you = facing 0.8 a, me = facing 8.2 b, cups = cs }; t = meant w q }
      pure [ [ heard w i q == t | i <- [0 .. 2] ] | t >= 0, sees (me w) (at' cs t (0, 0)) ]
    n = length asks
    win i = length (filter (\r -> at' r i False) asks)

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
-- ---- えらぶ札（クリックでも選べる。番号つき）
chipBoxes :: [String] -> Float -> Float -> [Box]
chipBoxes items x y = [ (l, y, w, 28) | (l, w) <- zip (scanl (\a w -> a + w + 8) x ws) ws ]
  where ws = [ textW (show i ++ " " ++ s) 14 + 24 | (i, s) <- zip [1 :: Int ..] items ]

drawChips :: [String] -> Int -> Float -> Float -> Picture     -- sel = 選んでいる番号（0 から）
drawChips items sel x y = Pictures [ Pictures [ roundA 255 linec 4 (l - 0.5) (t - 0.5) (w + 1) (h + 1), roundA 255 (if i == sel then ink else panelc) 4 l t w h, say (show (i + 1) ++ " " ++ s) (l + 12) (t + 19) (if i == sel then panelc else ink) 14 L ] | (i, (s, (l, t, w, h))) <- ixs (zip items (chipBoxes items x y)) ]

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
-- ---- 部屋を上から見る：(vx, vy) = 部屋の原点が画面のどこか、vk = 1 m が何ピクセルか
data Vw = Vw { vx, vy, vk :: !Float }

mX, mY :: Vw -> Double -> Float               -- 部屋（m）→ 画面
mX v x = vx v + d2f x * vk v
mY v y = vy v + d2f y * vk v

unXY :: Vw -> (Float, Float) -> (Double, Double)      -- 画面 → 部屋（m）
unXY v (sx, sy) = (f2d ((sx - vx v) / vk v), f2d ((sy - vy v) / vk v))

fitView :: Box -> Double -> Double -> Vw      -- 広さ wm × hm メートルを、窓にちょうど入れる
fitView (x, y, w, h) wm hm = Vw (x + (w - d2f wm * k) / 2) (y + (h - d2f hm * k) / 2) k
  where k = min (w / d2f wm) (h / d2f hm)

inRoom :: Vw -> Double -> Double -> [Picture] -> Picture      -- 部屋の中だけに描く
inRoom v wm hm = clipBox (mX v 0) (mY v 0) (d2f wm * vk v) (d2f hm * vk v) 4

tatami :: Vw -> Double -> Double -> Picture   -- たたみの部屋（1 枚は 2 × 1 m）と、床に落ちる障子ごしの光
tatami v wm hm = keepPic (show ("tatami", vx v, vy v, vk v, wm, hm)) (inRoom v wm hm (
  boxA 255 (214, 214, 186) (mX v 0) (mY v 0) (d2f wm * k) (d2f hm * k)
  : concat [ [ if even (i + j) then boxA 13 (120, 128, 90) x y (2 * k) k else boxA 41 (255, 255, 240) x y (2 * k) k, boxA 107 (70, 84, 84) x y (2 * k) (0.045 * k), boxA 107 (70, 84, 84) x (y + 0.955 * k) (2 * k) (0.045 * k) ]
           | j <- [0 .. ceiling hm - 1 :: Int], i <- [-1 .. ceiling (wm / 2) :: Int], let { x = mX v (i2d (i * 2 + j `mod` 2)); y = mY v (i2d j) } ]
  ++ [ Color (colA 46 (255, 250, 232)) (Polygon [ (mX v (wm * (a + 0.13 * i2d i) + (i2d j + b) * hm * 0.1), mY v (hm * (c + 0.2 * i2d j))) | (a, b, c) <- [(0.12, 0, 0.08), (0.235, 0, 0.08), (0.235, 0.9, 0.26), (0.12, 0.9, 0.26)] ])
     | i <- [0 .. 3 :: Int], j <- [0 .. 2 :: Int] ]))
  where k = vk v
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
arrowTo :: Float -> Float -> Float -> Float -> RGB -> Float -> Float -> Picture     -- 矢印（最後の 2 つは、線の太さと、先の大きさ）
arrowTo x1 y1 x2 y2 c sw s0 = if l < 1 then Blank else Pictures [ seg 255 sw c x1 y1 (x2 - ux * s * 0.8) (y2 - uy * s * 0.8), triA 255 c x2 y2 (x2 - ux * s - uy * s * 0.5) (y2 - uy * s + ux * s * 0.5) (x2 - ux * s + uy * s * 0.5) (y2 - uy * s - ux * s * 0.5) ]
  where { l = sqrt ((x2 - x1) * (x2 - x1) + (y2 - y1) * (y2 - y1)); ux = (x2 - x1) / l; uy = (y2 - y1) / l; s = min s0 l }
okMark :: Float -> Float -> Float -> Bool -> Picture             -- ○（よい）と ×（だめ）の印。(x, y) = まん中、s = 大きさ
okMark x y s good = if good then ringAt 255 (max 1.6 (s * 0.13)) okc x y s else Pictures [ seg 255 (max 1.6 (s * 0.14)) badc (x - d) (y - k * d) (x + d) (y + k * d) | k <- [-1, 1] ]
  where d = s * 0.42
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
