-- ============================================
-- 03 やり直せる安心 ─ しくみに「絵を仕上げて」と任せると、5 手をまとめて進めてくる。気に入らなければ、まとめて戻す・途中の 1 手だけ戻す・別の枝をためす。
-- 履歴は 1 本の列ではなく木。戻ってから別のことをしても、前の枝は消えない。1 手だけ戻せるのは、あとの手がその手にたよっていないとき。たよっているときは、つながった手も一緒に戻す。
-- 確認より取り消し：毎回「いいですか？」と聞く手間は手の数だけかかる。取り消しは、まちがえたときだけ。ただし、送る・消すなど、もどせない仕事には使えない。
-- Z 1 手戻す　Y 進む　G 任せた分をまとめて戻す　← → 手を選ぶ　X その手だけ戻す　C つながった手も一緒に　N 任せる　絵をドラッグ = 自分の手　丸をクリック = その時へ　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Exception (evaluate)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (elemIndex, foldl', nub, sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Set as Set
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32, Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

data Part = Sun | Hill | House | Tree | Boat | Cloud | Bird | Flag deriving (Eq, Ord, Enum, Bounded)      -- ★ 絵の部品
data Slot = On | PosX | PosY | Size | Ink deriving (Eq, Ord, Enum, Bounded)      -- 何を変えるか（あるか・横・たて・大きさ・色）

type Drawing = Map.Map (Part, Slot) Double

partName :: Part -> String
partName p = case p of { Sun -> "sun"; Hill -> "hill"; House -> "house"; Tree -> "tree"; Boat -> "boat"; Cloud -> "cloud"; Bird -> "bird"; Flag -> "flag" }

parts :: [Part]
parts = [minBound .. maxBound]

base :: Drawing                               -- はじめの絵
base = Map.fromList (concat [ zip [ (p, s) | s <- [On ..] ] (maybe [0, 0.5, 0.35, 1, 0] (1 :) (lookup p seen)) | p <- parts ])
  where seen = [(Sun, [0.8, 0.2, 1, 1]), (Hill, [0.3, 0.72, 1, 0]), (House, [0.32, 0.55, 1, 1]), (Tree, [0.56, 0.62, 1, 0]), (Boat, [0.74, 0.8, 1, 2]), (Cloud, [0.36, 0.2, 1, 0])]     -- 横・たて・大きさ・色

inkNames :: [String]
inkNames = ["blue", "orange", "brown"]

askCost, fixCost, wrongRate :: Double
askCost = 1                                   -- ★ 確認 1 回の手間
fixCost = 4                                   -- ★ 取り消し 1 回の手間
wrongRate = 0.08                              -- ★ まちがいの割合

-- ---- 手 = だれが（しくみ？）・名前・[(部品と何を, 新しい値)]
data Op = Op { byMachine :: !Bool, opName :: !String, sets :: ![((Part, Slot), Double)] }

get :: Drawing -> Part -> Slot -> Double
get s p k = Map.findWithDefault 0 (p, k) s

applyOp :: Drawing -> Op -> Drawing
applyOp s op = foldl' (\m (k, v) -> Map.insert k v m) s (sets op)

inverse :: Drawing -> Op -> Op                -- s = その手の前の絵
inverse s op = op { opName = "undo: " ++ opName op, sets = [ (k, Map.findWithDefault 0 k s) | (k, _) <- sets op ] }

replay :: [Op] -> Drawing
replay = foldl' applyOp base

writes, needs :: Op -> [(Part, Slot)]
writes = map fst . sets
needs op = [ (p, On) | ((p, k), _) <- sets op, k /= On ]      -- 部品が「ある」ことにたよる

leans :: Op -> Op -> Bool                     -- 手 a は、前の手 b にたよっている？
leans a b = any (`elem` writes b) (writes a ++ needs a)

chain :: [Op] -> Int -> [Int]                 -- i と、それにたよる手の全部
chain ops i = foldl' (\out (j, op) -> if j > i && any (\k -> maybe False (leans op) (listToMaybe (drop k ops))) out then out ++ [j] else out) [i] (ixs ops)

without :: [Op] -> [Int] -> [((Part, Slot), Double)]     -- idx の手だけを取り消す「まとめ手」を作る（あとの手はそのまま）
without ops idx = [ (k, v) | (k, v) <- Map.toList want, Map.lookup k now /= Just v ]
  where { want = replay [ op | (i, op) <- ixs ops, i `notElem` idx ]; now = replay ops }

-- ---- 履歴の木（番号は、できた順）
data Node = Node { op' :: !(Maybe Op), up :: !Int, kids :: ![Int], batch :: !Int, lastKid :: !(Maybe Int) }
data Drag = Drag { dPart :: !Part, dX, dY :: !Double, moved :: !Bool }

data World = World { auto :: !Bool, hist :: !(Map.Map Int Node), cur :: !Int, picked :: !(Maybe Int), clock :: !Double, beat, seedN :: !Int, drag :: !(Maybe Drag), msg :: !String }

begin :: World -> World
begin w = w { hist = Map.singleton 0 (Node Nothing (-1) [] 0 Nothing), cur = 0, picked = Nothing, drag = Nothing, msg = "the first picture" }

start03 :: World
start03 = iterate demo (begin (World True Map.empty 0 Nothing 0 0 1 Nothing "")) !! 4

node :: World -> Int -> Node
node w n = Map.findWithDefault (Node Nothing (-1) [] 0 Nothing) n (hist w)

pathOf :: World -> Int -> [Int]               -- はじめ（0 はふくまない）から n まで
pathOf w = go []
  where go acc n = if n <= 0 then acc else go (n : acc) (up (node w n))

opOf :: World -> Int -> Op
opOf w n = fromMaybe (Op False "start" []) (op' (node w n))

opsOf :: World -> Int -> [Op]
opsOf w n = map (opOf w) (pathOf w n)

doOp :: Int -> World -> Op -> World
doOp b w0 op = w { hist = Map.adjust (\q -> q { kids = kids q ++ [n], lastKid = Just n }) (cur w) (Map.insert n (Node (Just op) (cur w) [] b Nothing) (hist w)), cur = n, picked = Nothing }
  where { w = if Map.size (hist w0) > 90 then begin w0 else w0; n = Map.size (hist w) }

undo, redo, undoGroup :: World -> World
undo w
  | cur w <= 0 = w
  | otherwise = w { hist = Map.adjust (\q -> q { lastKid = Just (cur w) }) u (hist w), cur = u, picked = Nothing, msg = "one step back: " ++ opName (opOf w (cur w)) }
  where u = up (node w (cur w))
redo w = case lastKid (node w (cur w)) of
  Just k -> w { cur = k, picked = Nothing, msg = "forward: " ++ opName (opOf w k) }
  Nothing -> w
undoGroup w
  | b == 0 = undo w
  | otherwise = let (n, q) = go (0 :: Int) w in q { msg = "undid the " ++ show n ++ " delegated steps at once (the branch is kept)" }
  where { b = batch (node w (cur w)); go n q = if cur q > 0 && batch (node q (cur q)) == b then go (n + 1) (undo q) else (n, q) }

undoPart :: Bool -> World -> World            -- 選んだ手だけ（both = つながった手も）を戻す
undoPart both w = case picked w >>= (`elemIndex` p) of
  Nothing -> w { msg = "choose a step with LEFT / RIGHT first" }
  Just i | length ch > 1 && not both -> w { msg = show (length ch - 1) ++ " later steps lean on it, so it cannot go alone. C undoes them together" }
         | otherwise -> (doOp 0 w (Op False ("undo: " ++ nm) (without ops (if both then ch else [i])))) { msg = (if length ch > 1 then "undid " ++ show (length ch) ++ " linked steps: " else "undid only this step: ") ++ nm }
    where { ch = chain ops i; nm = maybe "" opName (listToMaybe (drop i ops)) }
  where { p = pathOf w (cur w); ops = map (opOf w) p }

agent :: Int -> World -> World                -- 任せた仕事：n 手をまとめて（合成のしくみ。種つきの乱数で選ぶ）
agent n w = (foldl' (doOp (seedN w + 1)) w { seedN = seedN w + 1 } ops) { msg = "the machine made " ++ show n ++ " steps at once" }
  where
    ops = withSeed (seedN w * 131 + 9) (go n (replay (opsOf w (cur w))))
    go k s = if k <= 0 then pure [] else do { op <- guess s; rest <- go (k - 1) (applyOp s op); pure (op : rest) }

guess :: Drawing -> Rand Op                   -- しくみの 1 手（でたらめ）
guess s = do
  k <- rndInt (length parts)
  r <- rnd
  let { p = toEnum k; nm = partName p; q v = i2d (jsRound (v * 100)) / 100; size = get s p Size }
  let act | get s p On == 0 = do { x <- rndRange 0.15 0.85; y <- rndRange 0.15 0.5; pure (Op True ("add the " ++ nm) [((p, On), 1), ((p, PosX), q x), ((p, PosY), q y)]) }
          | r < 0.3 = do { j <- rndInt 2; let { c = (floorI (get s p Ink) + 1 + j) `mod` 3 }; pure (Op True (nm ++ " to " ++ at' inkNames c "") [((p, Ink), i2d c)]) }
          | r < 0.55 = let z = if size > 1 then 0.7 else 1.5 in pure (Op True (nm ++ (if z > 1 then " bigger" else " smaller")) [((p, Size), z)])
          | r < 0.9 || p == Hill = do { a <- rndRange (-0.3) 0.3; b <- rndRange (-0.1) 0.1; pure (Op True ("move the " ++ nm) [((p, PosX), q (clampv (get s p PosX + a) 0.1 0.9)), ((p, PosY), q (clampv (get s p PosY + b) 0.12 0.85))]) }
          | otherwise = pure (Op True ("erase the " ++ nm) [((p, On), 0)])
  act

demo :: World -> World                        -- 自動デモ：任せる → まとめて戻す → 別の枝 → 1 手だけ戻す
demo w0 = case i of
  0 -> agent 5 (begin w)
  2 -> agent 5 w
  1 -> undoGroup w
  4 -> undoPart False w
  6 -> undoPart False w
  7 -> undoPart True w
  8 -> doOp 0 w (Op False "move the boat" [((Boat, PosX), 0.55), ((Boat, PosY), 0.86)])
  _ -> choose (listToMaybe ([ n | (j, (n, op)) <- ixs (zip p ops), (length (chain ops j) == 1) == (i == 3), byMachine op ] ++ p))     -- 1 手だけ戻せる手（3）、つながった手（5）
  where
    i = beat w0 `mod` 9
    w = w0 { beat = beat w0 + 1 }
    p = pathOf w (cur w)
    ops = map (opOf w) p
    choose m = maybe w (\n -> w { picked = Just n, msg = "chosen step: " ++ opName (opOf w n) }) m

main :: IO ()
main = runSketch (sketch "118-03 Safe because you can undo" start03)
  { skBack = col paper
  , skStart = \_ -> printSelfTest selfTest >> evaluate start03
  , skStep = \_ dt w -> evaluate (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "undo-tree" env (scene env w) >> pure w
      k -> evaluate (onEvent env ev k w) }

step :: Double -> World -> World
step dt w
  | not (auto w) = w
  | clock w + dt > 3 = demo w { clock = 0 }
  | otherwise = w { clock = clock w + dt }

-- ---- 画面の割りつけ
layout :: Env -> (Float, Float)               -- 左の幅、高さ
layout env = ((envW env - 60) * 0.54, envH env - 124)

viewBox, treeBox :: Env -> Box                -- 絵の枠、履歴の木の紙
viewBox env = let (lw, h) = layout env in (46, 100, lw - 32, h * 0.76 - 66)
treeBox env = let (lw, h) = layout env in (48 + lw, 84, envW env - 60 - lw - 18, h)

scene :: Env -> World -> Picture
scene env w = view env
  [ printBg env, hudTitle env "Safe because you can undo" "Z undo   Y redo   G undo group   LEFT RIGHT pick a step   X undo only it   C and linked   N delegate   drag   click dot   A auto   R restart   S save"
  , picturePart env w, costs (30, 84 + h * 0.76 + 14, lw, h * 0.24 - 14), treePart env w, autoBadge env (auto w), drawSelfTest env ]
  where (lw, h) = layout env

skyDots :: Picture                            -- 空の網点
skyDots = halftone 315 247 1.7 9 (250, 243, 226) palb

picturePart :: Env -> World -> Picture
picturePart env w = Pictures (
  [ sheet 30 84 lw (h * 0.76) "", roundA 255 (250, 243, 226) 6 px py pw ph ]
  ++ [ imgBox 315 247 skyDots (px + k * pw / 2, py, pw / 2, ph * 0.55) | k <- [0, 1] ]
  ++ [ boxA la lc px (py + ph * 0.76) pw (ph * 0.24)
     , clipBox px py pw ph 6 [ partPic p (px + ax p) (py + ay p) (m * 0.2 * sz p) (at' [(120, 156, 214), (247, 166, 96), (176, 128, 98)] (floorI (get s p Ink)) inkb) | p <- parts, get s p On > 0 ] ]
  ++ [ Color (col (if maybe False byMachine op then inkb else inko)) (Pictures [ thickPath 2 (arcPts (px + ax p) (py + ay p) d d t (t + 2 * pi / 48)) | q <- rangeN 24, let t = i2d q * 2 * pi / 24 ])
     | p <- hot, get s p On > 0, let d = m * 0.27 * sz p + 14 ]
  ++ [ sayFit (msg w) 48 (84 + h * 0.76 - 20) ink 15 L (lw - 36) ])
  where
    (lw, h) = layout env
    (px, py, pw, ph) = viewBox env
    m = min pw ph
    (la, lc) = overA 1 (150, 180, 226)
    s0 = replay (opsOf w (cur w))
    s = maybe s0 (\d -> Map.insert (dPart d, PosX) (dX d) (Map.insert (dPart d, PosY) (dY d) s0)) (drag w)
    op = op' (node w (cur w))
    hot = nub (maybe [] (map fst . writes) op)
    (ax, ay, sz) = (\p -> d2f (get s p PosX) * pw, \p -> d2f (get s p PosY) * ph, \p -> d2f (get s p Size))

partPic :: Part -> Float -> Float -> Float -> RGB -> Picture     -- 部品の絵（二色刷り。重なるとこくなる）
partPic p x y s c = Pictures (case p of
  Sun -> dot 0 0 1 : [ turnAt (x + cos a * s * 0.68) (y + sin a * s * 0.68) (f2d a) [boxA al cl (-s * 0.08) (-s * 0.025) (s * 0.16) (s * 0.05)] | k <- rangeN 12, let a = i2f k * pi / 6 ]
  Hill -> [shape [ (u * 4.4 - 2.2, 0.35 - sin (u * pi) * 0.9) | i <- [0 .. 24 :: Int], let u = i2f i / 24 ]]
  House -> [sq (-0.35) (-0.15) 0.7 0.5, shape [(-0.48, -0.15), (0.48, -0.15), (0, -0.55)], boxA 30 (250, 243, 226) (x - s * 0.1) (y + s * 0.05) (s * 0.2) (s * 0.3)]
  Tree -> sq (-0.06) 0 0.12 0.42 : [ dot a b r | (a, b, r) <- [(0, -0.3, 0.55), (-0.2, -0.1, 0.45), (0.2, -0.08, 0.45)] ]
  Boat -> [shape [(-0.5, 0.05), (0.5, 0.05), (0.32, 0.28), (-0.32, 0.28)], shape [(-0.03, -0.55), (-0.03, 0), (0.38, 0)]]
  Cloud -> roundA al cl (s * 0.12) (x - s * 0.36) y (s * 0.74) (s * 0.25) : [ dot a b r | (a, b, r) <- [(-0.35, 0.05, 0.4), (0, -0.08, 0.56), (0.35, 0.05, 0.42)] ]
  Bird -> [ linePA 255 (s * 0.07) c (arcPts (x + k * s * 0.22) y (s * 0.44) (s * 0.36) pi (2 * pi)) | k <- [-1, 1] ]
  Flag -> [sq (-0.03) (-0.5) 0.06 1, shape [(0.03, -0.5), (0.03, -0.12), (0.5, -0.31)]])
  where
    (al, cl) = overA 1 c
    dot a b r = dotA al cl (x + a * s) (y + b * s) (r * s)
    sq a b w h = boxA al cl (x + a * s) (y + b * s) (w * s) (h * s)
    shape = polyA al cl . map (\(a, b) -> (x + a * s, y + b * s))

-- ---- 履歴の木の並べ方：葉から順に列を割りあてる
data Twigs = Twigs { place :: Int -> (Float, Float), rowH :: !Float }

treeOf :: Env -> World -> Twigs
treeOf env w = Twigs (\n -> let (l, d) = Map.findWithDefault (0, 0) n spots in (x + 34 + i2f l * cw, y + 52 + i2f d * rh)) rh
  where
    (x, y, bw, h) = treeBox env
    (spots, next) = walk 0 0 (0, 0)
    deep = foldl' max 1 (map snd (Map.elems spots))
    rh = min 48 ((h - 70) / i2f deep)
    cw = min 150 ((bw - 170) / i2f (max 1 next))
    walk d _ (_, nx) | d > (200 :: Int) = (Map.empty, nx)
    walk d n (_, nx) = case kids (node w n) of
      [] -> (Map.singleton n (nx, d), nx + 1)
      ks -> let (m, nx') = foldl' (\(acc, q) k -> let (m1, q1) = walk (d + 1) k (0 :: Int, q) in (Map.union acc m1, q1)) (Map.empty, nx) ks
                lane = maybe 0 fst (listToMaybe ks >>= (`Map.lookup` m))
            in (Map.insert n (lane, d) m, nx')

treePart :: Env -> World -> Picture           -- 右：上がはじめ、青 = しくみの手、だいだい = 人の手
treePart env w = Pictures (
  [ sheet x y bw h "history tree (blue = machine, orange = person)" ]
  ++ [ linePA 255 (if on n then 3 else 2) (if on n then ink else linec) (if ax == bx then [(ax, ay), (bx, by)] else bez 12 (ax, ay) (ax, ay + rh * 0.6) (bx, by - rh * 0.6) (bx, by)) | (n, q) <- others, let { (ax, ay) = place t (up q); (bx, by) = place t n } ]
  ++ [ Pictures ([ roundA 255 (if Just n == picked w then (255, 206, 160) else (255, 232, 208)) 13 (px - 12) (py - 13) ((if on n then 150 else 40) + 18) 26 | n `elem` linked ]
         ++ [ dotA (if on n then 255 else 110) (if n == 0 then kami else if byMachine (opOf w n) then inkb else inko) px py d, ringAt 255 (if me then 3 else 1.5) (if on n then ink else linec) px py d ]
         ++ [ sayFit (if n > 0 then opName (opOf w n) else "start") (px + 16) (py + 5) (if me then ink else dimc) 14 L (min 170 (x + bw - px - 22)) | on n && rh > 13 ])
     | n <- Map.keys (hist w), let { (px, py) = place t n; me = n == cur w; d = if me then 19 else 14 } ]
  ++ concat [ [ linePA 255 2 inko (bez 14 (r, ay) (r + d, ay) (r + d, by) (r, by)), polyA 255 inko [(r - 5, by), (r + 3, by - 4), (r + 3, by + 4)] ]
     | (j, (n, op)) <- ixs (zip p ops), Just k <- [listToMaybe [ k | (k, o) <- reverse (take j (ixs ops)), leans op o ]], let { by = snd (place t n); ay = snd (place t (at' p k 0)); d = min 38 (10 + i2f (j - k) * 7) } ]
  ++ [ say "arcs: leans on an earlier step" (x + bw - 18) (y + 46) txo 14 R | not (null p) ]
  ++ [ if length linked > 1 then say "coloured: the chosen step and the steps that lean on it" (x + 18) (y + h - 16) txo 14 L else say "nothing leans on this step -> X can undo it alone" (x + 18) (y + h - 16) inkb 14 L | not (null linked) ])
  where
    (x, y, bw, h) = treeBox env
    t = treeOf env w
    rh = rowH t
    others = [ (n, q) | (n, q) <- Map.toList (hist w), n > 0 ]
    p = pathOf w (cur w)
    ops = map (opOf w) p
    onSet = Set.fromList (0 : p)
    on n = Set.member n onSet
    linked = case picked w >>= (`elemIndex` p) of { Just i -> [ at' p j 0 | j <- chain ops i ]; Nothing -> [] }
    r = x + bw - 60

costs :: Box -> Picture                       -- 下：確認と取り消しの手間
costs (x, y, w, h) = Pictures (
  sheet x y w h "effort for 20 delegated steps (a model we made up)"
  : [ Pictures [say s (x + 18) ly ink 14 L, roundA 255 c 3 (x + 190) (ly - 11) (bw * d2f v / 22) 13, say (fmtN v 1 ++ " steps' worth") (x + 200 + bw * d2f v / 22) ly ink 14 L]
    | (i, (s, v, c)) <- ixs [("ask \"OK?\" every time", 20 * askCost, inkm), ("undo the mistakes", 20 * wrongRate * fixCost, inko)], let ly = y + 54 + i2f i * 26 ]
  ++ [ sayFit ("Ask first if more than " ++ fmtN (100 * askCost / fixCost) 0 ++ " % go wrong, or if the work cannot be undone.") (x + 18) (y + 112) dimc 14 L (w - 36) | h > 118 ])
  where bw = w - 330

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start03
  Ch 'z' -> undo m
  Ch 'y' -> redo m
  Ch 'g' -> undoGroup m
  Ch 'x' -> undoPart False m
  Ch 'c' -> undoPart True m
  Ch 'n' -> agent 5 m
  ArrL -> choose (-1)
  ArrR -> choose 1
  _ | Just c <- clickOf env ev -> click c
    | motionOf ev, Just d <- drag w -> let { (mx, my) = mouseP env; q v = i2d (jsRound (clampv (f2d v) 0.03 0.97 * 100)) / 100 } in w { drag = Just d { dX = q ((mx - x) / vw), dY = q ((my - y) / vh), moved = True } }
    | releaseOf ev, Just d <- drag w -> if moved d then let nm = partName (dPart d) in (doOp 0 w (Op False ("move the " ++ nm) [((dPart d, PosX), dX d), ((dPart d, PosY), dY d)])) { msg = "your step: moved the " ++ nm, drag = Nothing } else w { drag = Nothing }
  _ -> w
  where
    m = w { auto = False }
    (x, y, vw, vh) = viewBox env
    path = pathOf w (cur w)
    choose e = case path of
      [] -> m
      _ -> let { l = length path - 1; i = maybe l (\j -> clampI (j + e) 0 l) (picked w >>= (`elemIndex` path)); n = at' path i 0 } in m { picked = Just n, msg = "chosen step: " ++ opName (opOf w n) }
    t = treeOf env w
    click c@(mx, my)
      | (n : _) <- [ n | n <- Map.keys (hist w), dist2 c (place t n) < 12 ] =      -- 履歴の丸：その時へ（通り道が「進む」の行き先になる）
          let p = pathOf w n in m { hist = foldl' (\hh (a, b) -> Map.adjust (\q -> q { lastKid = Just b }) a hh) (hist w) (zip (0 : p) p), cur = n, picked = Nothing, msg = "back to: " ++ opName (opOf w n) }
      | inBox c (viewBox env), ((_, p) : _) <- sort [ (d, p) | p <- parts, get s p On > 0, let d = dist2 (mx - x, my - y) (d2f (get s p PosX) * vw, d2f (get s p PosY) * vh), d < 60 ] = m { drag = Just (Drag p (get s p PosX) (get s p PosY) False) }
      | otherwise = w
      where s = replay (opsOf w (cur w))

-- ---------- やってみよう ----------
-- 1. N で任せてから G でまとめて戻し、もう一度 N。前の枝の丸をクリックすると、もどれる？
-- 2. ← → で「add the house」（家を足す）のような手を選び、X と C のちがいを見よう
-- 3. 太陽をドラッグしてから、任せた手だけを戻してみよう。自分の手は残る？
-- 4. ★ wrongRate（まちがいの割合）を 0.3 にすると、確認と取り消しのどちらが楽？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("する → 戻す で、かならず元の絵にもどる（2000 手）", and [ i | (i, _, _, _) <- rs ])
  , ("たよる手がなければ、1 手だけ戻した絵 = その手なしでやり直した絵", and [ e | (_, True, e, _) <- rs ] && nAlone > 40)
  , ("たよる手を見つける：見つけずに戻すと、ちがう絵になる場合がある", length rs - nAlone > 40 && length [ () | (_, False, False, _) <- rs ] > 10)
  , ("つながった手も一緒に戻すと、残りの手だけでやり直した絵と同じ", and [ c | (_, _, _, c) <- rs ])
  , ("任せた 5 手をまとめて戻すと、はじめの絵。前の枝も残っていて、もどれる", cur w2 == 0 && draw w2 0 == base && b /= a && draw w3 a == draw w1 a && length (kids (node w3 0)) == 2)
  , ("戻した分だけ進むと、同じ枝の同じ絵にもどる", cur w4 == b && draw w4 b == draw w3 b)
  , ("木の親は、いつも自分より前にある（輪にならない）", and [ if n == 0 then up q == -1 else up q < n && n `elem` kids (node w4 (up q)) | (n, q) <- Map.toList (hist w4) ])
  , ("まちがいの割合が 確認 ÷ 取り消し より小さいときだけ、取り消しが楽", saved (askCost / fixCost - 0.01) > 0 && saved (askCost / fixCost + 0.01) < 0) ]
  where
    rs = withSeed 5 (replicateR 250 one)
    nAlone = length [ () | (_, True, _, _) <- rs ]
    one = do                                  -- 8 手進めて、1 手だけ・つながった手と一緒に、戻してみる
      (ops, states) <- go (8 :: Int) base [] [base]
      i <- rndInt 7
      let { s = replay ops; ch = chain ops i; left = [ (j, op) | (j, op) <- ixs ops, j `notElem` ch ]; op = at' ops i (Op False "" []) }
      let back = and [ applyOp n (inverse q o) == q | (q, n, o) <- zip3 states (drop 1 states) ops ]
          alone = applyOp s (inverse (replay (take i ops)) op) == replay [ o | (j, o) <- ixs ops, j /= i ]
          group = applyOp s (Op False "" (without ops ch)) == replay (map snd left) && not (or [ c < k && maybe False (leans o) (listToMaybe (drop c ops)) | (k, o) <- left, c <- ch ])
      pure (back, length ch == 1, alone, group)
    go k s ops qs | k == 0 = pure (reverse ops, reverse qs)
                  | otherwise = do { op <- guess s; let { n = applyOp s op }; go (k - 1) n (op : ops) (n : qs) }
    draw w n = replay (opsOf w n)
    w1 = agent 5 (begin start03 { seedN = 5 })
    a = cur w1
    w2 = undoGroup w1
    w3 = agent 4 w2
    b = cur w3
    d = length (pathOf w3 b)
    w4 = iterate redo (iterate undo w3 !! d) !! d
    saved p = 20 * askCost - 20 * p * fixCost

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（二色刷り：だいだい = 人、青 = しくみ（機械）、重なり = 茶）
type RGB = (Float, Float, Float)

paper, kami, panelc, ink, inkb, inko, inkm, txo, palb, palo, palm, dimc, linec, okc, badc :: RGB
paper = (243, 237, 223)                       -- 背景の紙
kami = (254, 251, 243)                        -- 上に置く白い紙
panelc = kami
ink = (26, 34, 62)                            -- 文字
inkb = (44, 86, 164)                          -- 青のインク
inko = (238, 128, 46)                         -- だいだいのインク
inkm = (124, 74, 50)                          -- 重なりの茶
txo = (178, 80, 14)                           -- 小さな文字のだいだい
palb = (208, 220, 240)                        -- うすい青
palo = (252, 222, 190)                        -- うすいだいだい
palm = (224, 206, 190)                        -- うすい茶
dimc = (96, 92, 96)                           -- 小さい文字
linec = (218, 208, 188)
okc = (30, 110, 84)
badc = (196, 44, 40)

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

-- 刷りものの紙：左下に青、右上にだいだいの網点（ふつうの大きさのときは 1 回だけ作って使いまわす）
printBg :: Env -> Picture
printBg env = if envW env == 1280 && envH env == 800 then print1280 else printOf (envW env) (envH env)

print1280 :: Picture
print1280 = printOf 1280 800

printOf :: Float -> Float -> Picture
printOf w h = Pictures (boxA 255 paper 0 0 w h : concat [ dots c ox oy a | (c, ox, oy, a) <- [(inkb, 0, h, 0.26), (inko, w, 0, 1.31)] ])
  where
    d = sqrt (w * w + h * h)
    n = ceiling (d * 0.34 / 14) :: Int
    dots c ox oy a = [ Color (colA 51 c) (Polygon [ (x + r * cos t, y + r * sin t) | q <- [0 .. 7 :: Int], let t = i2f q * pi / 4 ])
      | i <- [-n .. n], j <- [-n .. n], let { u = i2f i * 14; v = i2f j * 14; x = ox + u * cos a - v * sin a; y = oy + u * sin a + v * cos a; r = 5.6 * (1 - sqrt (u * u + v * v) / (d * 0.34)) }, r > 0.6, x > -6, y > -6, x < w + 6, y < h + 6 ]

-- 左上の見出しと操作の説明（2 色の版が少しずれて重なる）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ boxA 255 (130, 160, 216) 0 15 14 30, boxA 255 (247, 172, 104) 5 20 14 30, boxA 255 (126, 108, 88) 5 20 9 25, say t 30 41 ink 22 L, sayFit s 30 67 dimc 14 L (envW env - 60) ]

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 226) (envH env - 14) (if on then txo else dimc) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> Picture     -- 1 枚の紙（最後は見出し）
sheet x y w h ttl = Pictures [ roundA 46 (80, 60, 40) 8 (x + 3) (y + 4) w h, roundA 255 kami 8 x y w h, if null ttl then Blank else sayFit ttl (x + 16) (y + 25) ink 15 L (w - 30) ]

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

sayN :: Float -> [String] -> Float -> Float -> RGB -> Picture     -- 折り返さない何行か（行の高さ lh）
sayN lh ls x y c = Pictures [ say s x (y + lh * i2f i) c 14 L | (i, s) <- ixs ls ]

rowsLR :: Float -> Float -> Float -> Float -> [(String, String, RGB)] -> Picture     -- 左に名前、右に値（x = 左はし、r = 右はし、行の高さ lh）
rowsLR x r y lh qs = Pictures [ Pictures [ sayFit a x (y + lh * i2f i) dimc 14 L (r - x - textW b 14 - 8), say b r (y + lh * i2f i) c 14 R ] | (i, (a, b, c)) <- ixs qs ]

overA :: Float -> RGB -> (Float, RGB)         -- かけ算の刷り方のかわり：白い紙の上では色 c、こい色の上ではもっとこくなる、透明度と色
overA k (r, g, b) = (255 * a * k, (f r, f g, f b))
  where { a = 1 - minimum [r, g, b, 254] / 255; f v = max 0 (255 - (255 - v) / a) }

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
-- ---- 網点（1 回だけ絵にして、使いまわす）。横 w・縦 h ピクセル、点の半径 r、間 gap、地の色と点の色
halftone :: Int -> Int -> Double -> Double -> RGB -> RGB -> Picture
halftone w h r gap bg c = pixelImage w h 1 (\px py ->
  let { x = i2d px + 0.5; y = i2d py + 0.5; j0 = floorI (y / (gap * 0.8) + 0.5)
      ; near1 j = let { dy = y - i2d j * gap * 0.8; u = x / gap - (if odd j then 0.5 else 0); dx = (u - i2d (floorI (u + 0.5))) * gap } in sqrt (dx * dx + dy * dy)
      ; d = min (near1 j0) (min (near1 (j0 - 1)) (near1 (j0 + 1))); (a, b, e) = mixCol bg c (r - d + 0.5); q v = fromIntegral (jsRound (f2d v)) :: Word8 }
  in (q a, q b, q e))

imgBox :: Int -> Int -> Picture -> Box -> Picture     -- 点の絵（横 nx、縦 ny）を、左上 (x, y)、幅 w、高さ h に
imgBox nx ny pic (x, y, w, h) = Translate (x + w / 2) (y + h / 2) (Scale (w / i2f nx) (negate h / i2f ny) pic)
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
  [ roundA 255 (249, 245, 234) 6 (gx g) (gy g) (gw g) (gh g), frameR 1 linec 6 (gx g) (gy g) (gw g) (gh g) ]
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
