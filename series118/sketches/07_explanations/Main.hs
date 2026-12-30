-- ============================================
-- 07 説明は助けになる？ ─ しくみが「出口は B」と言う。3 つのうち、つながっている出口は 1 つだけ。うのみにする？ 自分で確かめる？
-- 説明は 3 通り：なし・もっともらしい話・道すじを見せる。話は「なるほど」と信じさせるだけで、正しいときも、まちがいのときも、同じように従わせてしまう。道すじは、たどれば確かめられる（まちがいなら、かならず壁をまたいでいる）。
-- この教材で決めた模型：人は「まちがいだと思う割合 × 正解のうれしさ」が「確かめる手間 × その人のおっくうさ」より大きいときだけ確かめる。説明が効くのは、確かめる手間がへるときだけ、という考え方。本当の人で説明が役に立つかは、課題や見せ方で結果が分かれている。
-- 1〜3 説明の種類　← → 信じこませる強さ　↑↓ しくみの当たる割合　Z X 迷路の大きさ　N 次の迷路　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Exception (evaluate)
import Control.Monad (foldM)
import Control.Monad.ST (runST)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

sizes :: [(Int, Int)]
sizes = [(9, 7), (13, 9), (17, 13), (23, 17)] -- ★ 迷路の大きさ

joy :: Double
joy = 150                                     -- ★ 正解のうれしさ（いちばんおっくうな人の、1 ますの手間を 1 とする）

kinds, doorNames, talks :: [String]
kinds = ["no explanation", "a plausible story", "shows its path"]
doorNames = ["A", "B", "C"]
talks = ["the right side looks brighter.", "exits are often near a corner.", "a similar maze went that way."]

-- ---- 迷路：open = 通れる所（ます i の右どなり = 2i、下どなり = 2i + 1）
data Maze = Maze { nx, ny :: !Int, open :: !(U.Vector Bool), entry :: !Int, doors :: ![Int], yes :: !Int, ways :: ![[Int]] }
data Cost = Cost { self :: !Int, path :: ![Int], cYes :: !Int }           -- 自分で解く手間と、見せられた道をたどる手間（ますの数）
data Turn = Turn { claim :: !Int, cost :: !Int, checks :: !Bool, order :: ![Int], talk :: !Int }

data World = World { auto :: !Bool, kind :: !Int, sway, sure :: !Double, sizeN, seedN :: !Int, clock, age :: !Double, maze :: !Maze, turn :: !Turn, pool :: ![Cost] }

start07 :: World
start07 = next (many (World True 0 0.15 0.7 2 1 0 0 (Maze 1 1 U.empty 0 [] 0 []) (Turn 0 0 False [] 0) []))

sizeOf :: Int -> (Int, Int)
sizeOf k = at' sizes k (17, 13)

many :: World -> World                        -- 平均を出すための 40 個の迷路
many w = foldl' (\u c -> self c `seq` sum (path c) `seq` u) () cs `seq` w { pool = cs }
  where cs = poolOf (sizeN w)

poolOf :: Int -> [Cost]
poolOf k = [ costs m | i <- [0 .. 39], Just m <- [make (900 + i) (sizeOf k)] ]

-- 穴ほり（深さ優先）で 1 本の木を作り、正しくない出口への道を 1 か所ずつ壁でふさぐ
make :: Int -> (Int, Int) -> Maybe Maze
make seed (w, h) = go (60 :: Int) (rngOf (seed * 53 + 7))
  where
    n = w * h
    ds = [ r * w + w - 1 | r <- [0, h `div` 2, h - 1] ]
    from = (h `div` 2) * w
    go k g0
      | k <= 0 = Nothing
      | or [ at' ds b 0 `elem` good | b <- bad ] = go (k - 1) g2
      | otherwise = Just m { open = U.modify (\v -> mapM_ (\e -> M.write v e False) cuts) (open m) }
      where
        (tree, g1) = dig w n g0
        (ok, g2) = runRand (rndInt 3) g1
        m0 = Maze w h tree from ds ok []
        m = m0 { ways = map (fromMaybe [] . wayTo m0 from) ds }
        good = at' (ways m) ok []
        bad = filter (/= ok) [0, 1, 2]
        cuts = fst (runRand (mapM cut bad) g2)
        cut b = do { let { p = at' (ways m) b []; j = 1 + length (takeWhile (`elem` good) (drop 1 p)) }; q <- fmap (+ j) (rndInt (length p - j)); pure (edge (at' p (q - 1) 0) (at' p q 0)) }

dig :: Int -> Int -> Rng -> (U.Vector Bool, Rng)
dig w n g0 = runST (do
  op <- M.replicate (2 * n) False
  seen <- M.replicate n False
  let (c0, g1) = runRand (rndInt n) g0
      loop [] g = pure g
      loop st@(c : rest) g = do
        o <- filterM' (\d -> fmap not (M.read seen d)) (next4 c w n)
        case o of
          [] -> loop rest g
          _ -> do { let { (i, g') = runRand (rndInt (length o)) g; d = at' o i c }; M.write seen d True; M.write op (edge c d) True; loop (d : st) g' }
      filterM' f xs = fmap concat (mapM (\x -> fmap (\b -> [ x | b ]) (f x)) xs)
  M.write seen c0 True
  g2 <- loop [c0] g1
  v <- U.unsafeFreeze op
  pure (v, g2))

next4 :: Int -> Int -> Int -> [Int]           -- 左・右・上・下のとなり
next4 c w n = [ c - 1 | x > 0 ] ++ [ c + 1 | x < w - 1 ] ++ [ c - w | c >= w ] ++ [ c + w | c + w < n ]
  where x = c `mod` w

edge :: Int -> Int -> Int
edge a b = 2 * min a b + (if abs (a - b) == 1 then 0 else 1)

isOpen :: Maze -> Int -> Int -> Bool
isOpen m a b = fromMaybe False (open m U.!? edge a b)

look :: Maze -> Int -> Int -> (U.Vector Int, [Int])      -- 近い順に調べる（幅優先）。来る前のます（−2 = まだ）と、見た順
look m from to = runST (do
  prev <- M.replicate n (-2)
  q <- M.new n
  M.write prev from (-1)
  M.write q 0 from
  let go i len
        | i >= len = pure len
        | otherwise = do
            c <- M.read q i
            if c == to then pure len else do
              len' <- foldM (\l d -> do { p <- M.read prev d; if p == -2 && isOpen m c d then M.write prev d c >> M.write q l d >> pure (l + 1) else pure l }) len (next4 c (nx m) n)
              go (i + 1) len'
  len <- go (0 :: Int) (1 :: Int)
  p <- U.unsafeFreeze prev
  o <- U.freeze (M.take len q)
  pure (p, U.toList o))
  where n = nx m * ny m

wayTo :: Maze -> Int -> Int -> Maybe [Int]
wayTo m a b = if p U.! b == -2 then Nothing else Just (go [] b)
  where { (p, _) = look m a b; go acc c = if c < 0 then acc else go (c : acc) (p U.! c) }

wallOn :: Maze -> [Int] -> Maybe Int          -- 道すじが、はじめて壁をまたぐ場所
wallOn m w = listToMaybe [ i | (i, (a, b)) <- zip [1 ..] (zip w (drop 1 w)), not (isOpen m a b) ]

costs :: Maze -> Cost
costs m = Cost (length (snd (look m (entry m) (at' (doors m) (yes m) 0)))) [ maybe (length w) (+ 1) (wallOn m w) | w <- ways m ] (yes m)

-- ---- 人の模型：おっくうさ e は 0〜1 の一様。確かめるのは (1 − 信じる強さ) × うれしさ ＞ e × 手間 のとき
belief :: Int -> Double -> Double -> Double
belief k su sw = clampv (su + (if k > 0 then sw else 0)) 0 0.99

checkers :: Int -> Int -> Double -> Double -> Double     -- 確かめる人の割合
checkers k c su sw = clampv ((1 - belief k su sw) * joy / i2d (max 1 c)) 0 1

effort :: Int -> Cost -> Int -> Int
effort k c cl = if k == 2 then at' (path c) cl 0 else self c

data Result = Result { rOk, rBad, rCost :: !Double }

result :: [Cost] -> Int -> Double -> Double -> Result    -- たくさんの迷路での期待値：正解の割合、まちがいをうのみにする割合、確かめる手間
result cs k su sw = Result (su + (1 - su) * (1 - bad)) bad (meanOf [ if k == 2 then meanOf (map i2d (path c)) else i2d (self c) | c <- cs ])
  where bad = meanOf [ 1 - checkers k (effort k c j) su sw | c <- cs, j <- [0, 1, 2], j /= cYes c ]

next :: World -> World                        -- 次の迷路と、しくみの答え、合成の人のおっくうさ
next w = w { seedN = s1, age = 0, maze = m, turn = Turn cl c ((1 - belief (kind w) (sure w) (sway w)) * joy > e * i2d c) (snd (look m (entry m) (at' (doors m) (yes m) 0))) tk }
  where
    s1 = seedN w + 1
    m = fromMaybe (maze w) (make s1 (sizeOf (sizeN w)))
    (cl, e, tk) = withSeed (7000 + seedN w * 11) (do
      u <- rnd
      a <- if u < sure w then pure (yes m) else fmap (\i -> at' (filter (/= yes m) [0, 1, 2]) i 0) (rndInt 2)
      q <- rnd
      t <- rndInt 3
      pure (a, q, t))
    c = effort (kind w) (costs m) cl

main :: IO ()
main = runSketch (sketch "118-07 Do explanations help" start07)
  { skBack = col paper
  , skStart = \_ -> printSelfTest selfTest >> evaluate start07
  , skStep = \_ dt w -> evaluate (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "explanations" env (scene env w) >> pure w
      k -> evaluate (onEvent env ev k w) }

step :: Double -> World -> World
step dt w
  | age w + dt <= 8 = w { age = age w + dt }
  | auto w = next w { kind = (kind w + 1) `mod` 3 }
  | otherwise = next w

scene :: Env -> World -> Picture
scene env w = view env
  [ printBg env, hudTitle env "Do explanations help?" "1-3 kind of explanation   LEFT RIGHT how convincing   UP DOWN how often the machine is right   Z X maze size   N next maze   A auto   R restart   S save"
  , drawChips kinds (kind w) 30 80, board (30, 118, lw, h - 34) w, side (48 + lw, 84, bw - lw - 18, h) w, autoBadge env (auto w), drawSelfTest env ]
  where { bw = envW env - 60; lw = bw * 0.6; h = envH env - 124 }

board :: Box -> World -> Picture
board (x, y, w, h) wd = Pictures (
  [ sheet x y w h "", machineMark (x + 46) (y + 92) 66 inkb, bubble (x + 96) (y + 20) 340 62 palb (-1), say ("\"The exit is " ++ door (claim t) ++ (if k0 == 0 then ".\"" else ",")) (x + 112) (y + 46) ink 17 L
  , sayFit (case k0 of { 0 -> ""; 1 -> "because " ++ at' talks (talk t) "" ++ "\""; _ -> "and the blue line is my path.\"" }) (x + 112) (y + 70) (if k0 == 1 then txo else inkb) 14 L 316
  , personMark (x + w - 46) (y + 92) 66 inko, bubble (x + w - 262) (y + 20) 178 62 palo 1, say thinks (x + w - 173) (y + 46) ink 16 C
  , say (if age wd < 1.4 then "" else if checks t then "checking: " ++ show (cost t) ++ " cells" else "skipped " ++ show (cost t) ++ " cells") (x + w - 173) (y + 70) dimc 14 C
  , boxA 255 (255, 253, 247) x0 y0 (s * i2f (nx m)) (s * i2f (ny m)) ]
  ++ [ boxA 255 palo (cx - s / 2) (cy - s / 2) (s + 0.5) (s + 0.5) | checks t, k0 < 2, c <- take (floorI (u * i2d (length (order t)))) (order t), let (cx, cy) = cell c ]
  ++ (if k0 == 2 then tracing else [])
  ++ [ lineP (max 2.5 (s * 0.18)) inko (map cell (at' (ways m) (yes m) [])) | done, checks t, k0 < 2 ]
  ++ walls
  ++ [ personMark (fst (cell (entry m)) - s * 0.5 - 16) (snd (cell (entry m)) + 12) 28 inko ]
  ++ [ Pictures ([ roundA 255 (if k == claim t then inkb else (214, 206, 190)) 6 (cx + s / 2 + 6) (cy - 13) 28 26, say (door k) (cx + s / 2 + 20) (cy + 6) (if k == claim t then kami else ink) 16 C ] ++ [ ringAt 255 3 inko (cx + s / 2 + 20) cy 42 | done, k == yes m ])
     | (k, d) <- ixs (doors m), let (cx, cy) = cell d ]
  ++ [ if checks t || right then say "arrived (the ring marks the real exit)" (x + w / 2) (y + h - 10) inkb 15 C else say "swallowed the mistake" (x + w / 2) (y + h - 10) badc 15 C | done ])
  where
    (m, t, k0) = (maze wd, turn wd, kind wd)
    s = min ((w - 120) / i2f (nx m)) ((h - 146) / i2f (ny m))
    (x0, y0) = (x + (w - s * i2f (nx m)) / 2 - 12, y + 118)
    cell c = (x0 + (i2f (c `mod` nx m) + 0.5) * s, y0 + (i2f (c `div` nx m) + 0.5) * s)
    u = clampv ((age wd - 2) / 3.6) 0 1
    done = age wd > 5.7
    way = at' (ways m) (claim t) []
    hit = wallOn m way
    right = claim t == yes m
    door k = at' doorNames k ""
    thinks | age wd < 1.4 = "..."
           | not (checks t) = "OK, I'll take " ++ door (claim t)
           | not done = "Let me check"
           | right = "Yes, it is " ++ door (yes m)
           | otherwise = "No. It is " ++ door (yes m)
    tracing =
      let { q = clampv (age wd / 1.2) 0 1 * i2d (length way - 1); end = fromMaybe (length way - 1) hit; k = floorI (u * i2d end); (px, py) = cell (at' way k 0) }
      in lineP (max 3 (s * 0.22)) inkb (map cell (take (floorI q + 1) way))
         : (if not (checks t) then [] else [ lineP (max 2 (s * 0.12)) inko (map cell (take (k + 1) way)), dotA 255 inko px py (s * 0.6) ]
              ++ [ ringAt 255 3 badc ((ax + bx) / 2) ((ay + by) / 2) (s * 1.5) | Just j <- [hit], u >= 1, let { (ax, ay) = cell (at' way (j - 1) 0); (bx, by) = cell (at' way j 0) } ])
    walls = concat [ [ seg 255 2 ink (px + s) py (px + s) (py + s) | c < nx m - 1, not (isOpen m i (i + 1)) ] ++ [ seg 255 2 ink px (py + s) (px + s) (py + s) | r < ny m - 1, not (isOpen m i (i + nx m)) ]
                     ++ [ seg 255 2 ink px py px (py + s) | c == 0, i /= entry m ] ++ [ seg 255 2 ink (px + s) py (px + s) (py + s) | c == nx m - 1, i `notElem` doors m ]
                     ++ [ seg 255 2 ink px py (px + s) py | r == 0 ] ++ [ seg 255 2 ink px (py + s) (px + s) (py + s) | r == ny m - 1 ]
                   | r <- rangeN (ny m), c <- rangeN (nx m), let { i = r * nx m + c; px = x0 + i2f c * s; py = y0 + i2f r * s } ]

side :: Box -> World -> Picture
side (x, y, w, h) wd = Pictures (
  [ sheet x y w h "expected over many mazes and people (model)", say "chose the right exit in the end" x1 (y + 54) ink 14 L ]
  ++ [ Pictures [ if k == kind wd then roundA 255 palo 8 (x + 10) (ly - 16) (w - 20) 44 else Blank, say (show (k + 1) ++ " " ++ nm) x1 ly ink 14 L, roundA 255 linec 6 x1 (ly + 7) bw 13, roundA 255 c 6 x1 (ly + 7) (bw * d2f (rOk r)) 13, say (pc (rOk r)) (x + w - 18) (ly + 19) ink 15 R ]
     | (k, (nm, r, c)) <- ixs (zip3 kinds rs cols), let ly = y + 78 + i2f k * 48 ]
  ++ [ seg 255 1.8 ink sx (y + 64) sx (y + 200), say ("machine alone " ++ pc (sure wd)) sx (y + 216) ink 14 C, say "swallowed a mistake" x1 y1 ink 14 L ]
  ++ [ Pictures [say nm x1 ly (if k == kind wd then txo else dimc) 14 L, hbar (x1 + 130) (ly - 10) (w - 226) 11 (rBad r) c, say (pc (rBad r)) (x + w - 18) ly ink 14 R] | (k, (nm, r, c)) <- ixs (zip3 kinds rs cols), let ly = y1 + 24 + i2f k * 24 ]
  ++ [ say "mean effort of checking" x1 (y1 + 116) ink 14 L, say ("solve it: " ++ fmtN (rc 0) 0 ++ " cells     follow the path: " ++ fmtN (rc 2) 0 ++ " cells") x1 (y1 + 140) dimc 14 L
     , rowsLR x1 (x + w - 18) (y1 + 178) 26 [("how convincing (for 2 and 3)", fmtN (sway wd) 2, ink), ("how often the machine is right", fmtN (sure wd) 2, ink), ("maze size", let (a, b) = sizeOf (sizeN wd) in show a ++ " x " ++ show b, ink)]
     , sayBox ("A plausible story only makes people believe; checking stays as hard. " ++ (if gain > 0.005 then "A path can be followed and checked: " ++ fmtN (gain * 100) 0 ++ " points better at this size." else "Here, showing the path does not help.")) x1 (y1 + 270) (w - 36) ink ])
  where
    rs = [ result (pool wd) k (sure wd) (sway wd) | k <- [0, 1, 2] ]
    cols = [dimc, inko, inkb]
    rk k f = maybe 0 f (listToMaybe (drop k rs))
    rc k = rk k rCost
    gain = rk 2 rOk - rk 0 rOk
    pc v = fmtN (v * 100) 0 ++ " %"
    (x1, bw, y1) = (x + 18, w - 100, y + 248)
    sx = x1 + bw * d2f (sure wd)

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start07
  Ch 'n' -> next m
  Ch 'x' -> resize 1
  Ch 'z' -> resize (-1)
  ArrR -> m { sway = min 0.3 (sway w + 0.05) }
  ArrL -> m { sway = max 0 (sway w - 0.05) }
  ArrU -> m { sure = min 0.95 (sure w + 0.05) }
  ArrD -> m { sure = max 0.4 (sure w - 0.05) }
  _ | d >= 1 && d <= 3 -> next m { kind = d - 1 }
    | Just c <- clickOf env ev >>= chipHit kinds 30 80 -> next m { kind = c }
  _ -> w
  where { m = w { auto = False }; d = digitOf k; resize e = next (many m { sizeN = clampI (sizeN w + e) 0 3 }) }

-- ---------- やってみよう ----------
-- 1. ← で信じこませる強さを 0 にすると、「もっともらしい話」と「説明なし」はどうなる？
-- 2. Z でいちばん小さい迷路にすると、道すじを見せる得はへる？ なぜ？
-- 3. 3 で、道すじが壁をまたぐ場所を、自分でさがしてみよう。話だけのときと、どちらが早い？
-- 4. 文章の要約や、計算の答えなら、「道すじ」にあたるものは何だろう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("どの迷路も作れて、つながる出口はちょうど 1 つ（100 個）", length ms == 100 && and [ (wayTo m (entry m) d /= Nothing) == (k == yes m) | m <- ms, (k, d) <- ixs (doors m) ])
  , ("正しい道すじは壁をまたがず、まちがいの道すじはかならずまたぐ", and [ (wallOn m w /= Nothing) == (k /= yes m) && take 1 w == [entry m] && take 1 (reverse w) == [d] | m <- ms, (k, (w, d)) <- ixs (zip (ways m) (doors m)) ])
  , ("道すじをたどる手間は、ほとんどの迷路で、自分で解くより小さい", length [ () | m <- ms, let c = costs m, meanOf (map i2d (path c)) < i2d (self c) ] > 80)
  , ("手間が変わらず、信じこませもしない話の効き目は、ちょうど 0", rOk b0 == rOk t0 && rBad b0 == rBad t0)
  , ("手間が変わらない話が信じこませるほど、うのみが増えて、成績は下がる", rOk t1 < rOk b0 && rOk t2 < rOk t1 && rBad t2 > rBad t1)
  , ("確かめる手間がへる説明は、成績を上げる", rOk p0 > rOk b0 + 0.03)
  , ("道すじでも、たどる手間が自分で解くのと同じなら、効き目は 0", near (rOk (result [ c { path = replicate 3 (self c) } | c <- cs ] 2 0.7 0)) (rOk b0) 1e-12)
  , ("確かめる人の割合が、1 人ずつのくじで数えたものと合う", near (i2d (U.length (U.filter (\u -> 0.3 * joy > u * 200) (withSeed 17 (rndVec 30000)))) / 30000) v 0.012 && v > 0.1 && v < 0.9) ]
  where
    ms = [ m | s <- sizes, i <- [0 .. 24], Just m <- [make (300 + i) s] ]
    cs = poolOf 2
    res k = result cs k 0.7
    (b0, t0, t1, t2, p0) = (res 0 0, res 1 0, res 1 0.15, res 1 0.25, res 2 0)
    v = checkers 0 200 0.7 0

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
-- ---- えらぶ札（クリックでも選べる。番号つき）
chipBoxes :: [String] -> Float -> Float -> [Box]
chipBoxes items x y = [ (l, y, w, 28) | (l, w) <- zip (scanl (\a w -> a + w + 8) x ws) ws ]
  where ws = [ textW (show i ++ " " ++ s) 14 + 24 | (i, s) <- zip [1 :: Int ..] items ]

drawChips :: [String] -> Int -> Float -> Float -> Picture     -- sel = 選んでいる番号（0 から）
drawChips items sel x y = Pictures [ Pictures [ roundA 255 (if i == sel then ink else kami) 14 l t w h, say (show (i + 1) ++ " " ++ s) (l + 12) (t + 19) (if i == sel then kami else ink) 14 L ] | (i, (s, (l, t, w, h))) <- ixs (zip items (chipBoxes items x y)) ]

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
-- ---- 絵の道具：人・しくみ・ふきだし・矢印
personMark :: Float -> Float -> Float -> RGB -> Picture                  -- 人（合成の利用者）。(x, y) = 足もと、s = 高さ
personMark x y s c = personA 255 x y s c

personA :: Float -> Float -> Float -> Float -> RGB -> Picture
personA al x y s c = Pictures [ dotA al c x (y - s * 0.79) (s * 0.36), polyA al c ((x + s * 0.31, y) : (x - s * 0.31, y) : [ (x + s * 0.31 * cos a, y - s * 0.22 + s * 0.34 * sin a) | i <- [0 .. 12 :: Int], let a = pi + pi * i2f i / 12 ]) ]

machineMark :: Float -> Float -> Float -> RGB -> Picture                 -- しくみ（機械）。(x, y) = 下のまん中、s = 高さ
machineMark x y s c = Pictures
  [ seg 255 (max 1.5 (s * 0.05)) c x (y - s * 0.7) x (y - s * 0.9), dotA 255 inko x (y - s * 0.93) (s * 0.13), roundA 255 c (s * 0.14) (x - s * 0.38) (y - s * 0.72) (s * 0.76) (s * 0.72)
  , roundA 255 kami (s * 0.06) (x - s * 0.26) (y - s * 0.58) (s * 0.52) (s * 0.28), boxA 255 c (x - s * 0.16) (y - s * 0.5) (s * 0.08) (s * 0.12), boxA 255 c (x + s * 0.08) (y - s * 0.5) (s * 0.08) (s * 0.12) ]

bubble :: Float -> Float -> Float -> Float -> RGB -> Int -> Picture      -- ふきだし（最後 = しっぽの向き −1 左、1 右）
bubble x y w h c side = Pictures (roundA 255 c 12 x y w h : [ polyA 255 c [(q + e * 2, y + h * 0.4), (q + e * 2, y + h * 0.75), (q - e * 11, y + h * 0.62)] | side /= 0, let { e = if side < 0 then 1 else -1; q = if side < 0 then x else x + w } ])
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
