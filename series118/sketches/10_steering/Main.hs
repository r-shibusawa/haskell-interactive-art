-- ============================================
-- 10 操れる生成 ─ 種つきの規則が、版画の町を作る。気に入らないとき、どう伝える？ 全部作り直し・つまみ・見本・部分だけ描き直し。
-- ひとつひとつのますの乱数を「町の種・ますの番号・ますの描き直し回数」から直接作るので、ある所だけ描き直しても、ほかのますは 1 ビットも変わらない。つまみを動かしても、同じ乱数のまま、量だけがなめらかに変わる。
-- 右の地図は、いまの操作で変わったます。「どの操作が、どこを変えるか」がわかると、作る人が舵を取れる。
-- ドラッグ = 囲んだ所だけ描き直す　1〜3 つまみを選ぶ　← → 動かす　E 見本に合わせる　N 全部作り直し　Z 戻す　L 囲んだ所を守る　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Exception (evaluate)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl')
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32, Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

nCol, nRow :: Int
nCol = 14                                     -- ★ 町の大きさ（横のます）
nRow = 7                                      -- ★ 縦のます

data Knobs = Knobs { tall, tree, lit :: !Double } deriving Eq     -- つまみ（0〜1）：建物の高さ、木の多さ、明かりのついた窓

firstK, goalK :: Knobs
firstK = Knobs 0.45 0.35 0.4                  -- ★ つまみのはじめの値
goalK = Knobs 0.8 0.15 0.75                   -- ★ 見本の町（植えた答え）

knobNames :: [String]
knobNames = ["height of buildings", "how many trees", "lit windows"]

-- ますの中身：木か、高さ、幅、明かりの数、窓の数、屋根、色、窓ごとの明かり
data Cell = Cell { isTree :: !Bool, cH, cW :: !Double, lamps, panes, roof, tint :: !Int, wins :: ![Bool] } deriving Eq
data Town = Town { seedT :: !Int, again :: ![Int], lock :: ![Maybe Cell], knobs :: !Knobs }
type Area = (Int, Int, Int, Int)              -- 囲んだます（左、上、右、下）

data World = World { auto :: !Bool, town :: !Town, cells :: ![Cell], old :: !(Maybe [Cell]), diff :: ![Bool], past :: ![Town], sel :: !Int, area :: !Area
                   , drag :: !(Maybe (Int, Int, Area)), held :: !(Maybe Int), clock :: !Double, beat :: !Int, what :: !String }

nCell :: Int
nCell = nCol * nRow

blankTown :: Int -> Knobs -> Town
blankTown s = Town s (replicate nCell 0) (replicate nCell Nothing)

start10 :: World
start10 = count World { auto = True, town = blankTown 5 firstK, cells = [], old = Nothing, diff = [], past = [], sel = 0, area = (8, 1, 11, 4), drag = Nothing, held = Nothing, clock = 0, beat = 0, what = "the first town" }

-- ---- ますごとの乱数：番号から直接作る（前のますを何回引いたかに、よらない）
cellRnd :: Int -> Int -> Int -> U.Vector Double
cellRnd s i a = withSeed (fromIntegral ((w (s + 1) * 73856093) `xor` (w (i + 1) * 19349663) `xor` (w (a + 1) * 83492791))) (rndVec 24)
  where w v = fromIntegral v :: Word32

makeCell :: Town -> Int -> Int -> Maybe Cell -> Cell      -- ます i の中身。同じ種・同じつまみなら、いつも同じ
makeCell t i a kept = case kept of
  Just c -> c
  Nothing
    | r 0 < tree k -> Cell True (0.45 + 0.4 * r 1) (0.5 + 0.35 * r 2) 0 0 0 (floorI (r 3 * 3)) []
    | otherwise -> Cell False (clampv (0.16 + 0.62 * tall k + 0.3 * (r 1 - 0.5)) 0.1 1) (0.62 + 0.3 * r 2) (length (filter id ws)) 12 (floorI (r 4 * 4)) (floorI (r 3 * 3)) ws
  where { k = knobs t; v = cellRnd (seedT t) i a; r j = v U.! j; ws = [ r (8 + j) < lit k | j <- [0 .. 11] ] }

allCells :: Town -> [Cell]
allCells t = zipWith3 (makeCell t) [0 ..] (again t) (lock t)

inside :: Area -> [Bool]                      -- ますごとに、囲みの中か
inside (a, b, c, d) = [ x >= a && x <= c && y >= b && y <= d | y <- rangeN nRow, x <- rangeN nCol ]

count :: World -> World                       -- 町を作り、変わったますを数える
count w = foldl' (\u q -> q `seq` u) () cs `seq` w { cells = cs, diff = maybe (map (const False) cs) (zipWith (/=) cs) (old w) }
  where cs = allCells (town w)

change :: String -> (Town -> Town) -> World -> World
change nm f w = foldl' (\u a -> a `seq` u) () (again t) `seq` count w { old = Just (cells w), past = take 60 (town w : past w), town = t, what = nm }
  where t = f (town w)

part, guardBox :: Area -> World -> World      -- 囲んだ所を描き直す、囲んだ所を守る（もう一度で、はずす）
part b = change ("redrew only the " ++ show (length (filter id (inside b))) ++ " cells in the frame") (\t -> t { again = zipWith (\q a -> if q then a + 1 else a) (inside b) (again t) })
guardBox b w = change (if on then "protected the frame" else "removed the protection") (\t -> t { lock = zipWith3 (\q c l -> if q then (if on then Just c else Nothing) else l) (inside b) (cells w) (lock t) }) w
  where on = or (zipWith (\q l -> q && isNothing l) (inside b) (lock (town w)))

undo :: World -> World
undo w = case past w of { [] -> w; (t : rest) -> count w { old = Just (cells w), town = t, past = rest, what = "took one step back" } }

-- ---- 見本：できあがった町の絵だけから、つまみの値を読み取る（木の割合、平均の高さ、明かりの割合）
readTown :: [Cell] -> Knobs
readTown c = Knobs (if null b then 0.5 else clampv ((meanOf (map cH b) - 0.16) / 0.62) 0 1) (1 - i2d (length b) / i2d (length c)) (if null b then 0.5 else i2d (sum (map lamps b)) / i2d (sum (map panes b)))
  where b = filter (not . isTree) c

goalTown :: Town
goalTown = blankTown 77 goalK

sample :: [Cell]
sample = allCells goalTown

match :: World -> World
match = change "read the three knobs from the sample" (\t -> t { knobs = readTown sample })

getK :: Int -> Knobs -> Double
getK i k = case i of { 0 -> tall k; 1 -> tree k; _ -> lit k }

setK :: Int -> Double -> Town -> Town
setK i v0 t = t { knobs = case i of { 0 -> k { tall = v }; 1 -> k { tree = v }; _ -> k { lit = v } } }
  where { k = knobs t; v = i2d (jsRound (clampv v0 0 1 * 100)) / 100 }

move :: Int -> Double -> World -> World
move i v = change ("moved: " ++ at' knobNames i "") (setK i v)

demo :: World -> World
demo w0 = case beat w0 `mod` 8 of
  0 -> part (area w) w
  1 -> part (2, 3, 5, 6) w { area = (2, 3, 5, 6) }
  2 -> move 0 0.7 w { sel = 0 }
  3 -> move 2 0.8 w { sel = 2 }
  4 -> guardBox (9, 0, 13, 3) w { area = (9, 0, 13, 3) }
  5 -> change "made it all again (the protected part stays)" reseed w
  6 -> match w
  _ -> start10 { beat = beat w }
  where w = w0 { beat = beat w0 + 1 }

reseed :: Town -> Town
reseed t = t { seedT = seedT t + 1 }

main :: IO ()
main = runSketch (sketch "118-10 Generation you can steer" start10)
  { skBack = col paper
  , skStart = \_ -> printSelfTest selfTest >> evaluate start10
  , skStep = \_ dt w -> evaluate (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "steering" env (scene env w) >> pure w
      k -> evaluate (onEvent env ev k w) }

step :: Double -> World -> World
step dt w
  | not (auto w) = w
  | clock w + dt > 3.2 = demo w { clock = 0 }
  | otherwise = w { clock = clock w + dt }

-- ---- 画面の割りつけ
layout :: Env -> (Float, Float, Float)        -- 左の幅、右の幅、高さ
layout env = let { w = envW env - 60; lw = w * 0.68 } in (lw, w - lw - 18, envH env - 124)

townBox :: Env -> Box
townBox env = let (lw, _, h) = layout env in (46, 100, lw - 32, h - 74)

knobsAt :: Env -> [Knob]
knobsAt env = [ Knob { kx = 48 + lw + 24, ky = 84 + 38 + mh + 64 + i2f i * 44, kw = sw - 48, kLo = 0, kHi = 1 } | i <- [0 .. 2 :: Int] ]
  where { (lw, sw, _) = layout env; mh = (sw - 36) * i2f nRow / i2f nCol }

scene :: Env -> World -> Picture
scene env w = view env
  [ printBg env, hudTitle env "Generation you can steer" "drag = redraw the frame   1-3 knob   LEFT RIGHT move it   E match sample   N make all again   Z undo   L protect frame   A auto   R restart   S save"
  , sheet 30 84 lw h "", townPic (cells w) (map isJust (lock (town w))) (townBox env) True
  , say (what w ++ ": " ++ show (length (filter id (diff w))) ++ " of " ++ show nCell ++ " cells changed") 48 (84 + h - 24) ink 16 L
  , frameOf (maybe (area w) (\(_, _, a) -> a) (drag w)) (townBox env), side env w, autoBadge env (auto w), drawSelfTest env ]
  where (lw, _, h) = layout env

frameOf :: Area -> Box -> Picture
frameOf (a, b, c, d) (x, y, w, h) = Pictures [dashSeg 255 2.5 inko x0 y0 x1 y0, dashSeg 255 2.5 inko x1 y0 x1 y1, dashSeg 255 2.5 inko x1 y1 x0 y1, dashSeg 255 2.5 inko x0 y1 x0 y0]
  where { s = w / i2f nCol; v = h / (i2f nRow + 0.4); x0 = x + i2f a * s; x1 = x + i2f (c + 1) * s; y0 = y + (i2f b + 0.2) * v; y1 = y + (i2f d + 1.2) * v }

townDots :: Picture                           -- 町の地の網点
townDots = halftone 200 160 1.4 10 (248, 241, 224) (236, 214, 184)

townPic :: [Cell] -> [Bool] -> Box -> Bool -> Picture     -- 二色刷りの町。奥の段から手前へ
townPic cs locks (x, y, w, h) big = Pictures (
  (if big then [ imgBox 200 160 townDots (x + i2f i * w / 4, y + i2f j * h / 4, w / 4, h / 4) | i <- [0 .. 3 :: Int], j <- [0 .. 3 :: Int] ] else [roundA 255 (248, 241, 224) 6 x y w h])
  ++ [ boxA 255 (mixCol (226, 216, 196) (206, 190, 166) (i2d r / i2d nRow)) x (ground r - v * 0.07) w (v * 0.07) | r <- rangeN nRow ]
  ++ [ draw c l (x + (i2f k + 0.5) * s) (ground r) | (i, (c, l)) <- ixs (zip cs locks), let (r, k) = i `divMod` nCol ])
  where
    s = w / i2f nCol
    v = h / (i2f nRow + 0.4)
    ground r = y + (i2f r + 1.2) * v
    draw c l px g = Pictures ((if big && l then [roundA 150 (255, 255, 255) 4 (px - s / 2 + 2) (g - v + 2) (s - 4) (v - 8)] else []) ++ (if isTree c then leaf else house))
      where
        (hh, bw) = (d2f (cH c) * v * 1.02, d2f (cW c) * s)
        t = at' [(118, 152, 212), (246, 164, 92), (178, 132, 104)] (tint c) inkb
        green = mixCol (118, 152, 212) inkb (0.3 + 0.2 * i2d (tint c))
        leaf = [boxA 255 green (px - s * 0.04) (g - hh * 0.4) (s * 0.08) (hh * 0.4), ell 255 green px (g - hh * 0.62) (bw * 0.75) (hh * 0.66)] ++ [ ell 60 (255, 255, 255) (px - bw * 0.12) (g - hh * 0.72) (bw * 0.25) (hh * 0.2) | big ]
        top = g - hh * 0.86
        rowsN = clampI (floor (hh * 0.8 / (v * 0.15))) 1 4
        house = boxA 255 t (px - bw / 2) top bw (hh * 0.86) : (case roof c of
            0 -> polyA 255 t [(px - bw * 0.58, top), (px + bw * 0.58, top), (px, top - bw * 0.34)]
            1 -> boxA 255 t (px - bw * 0.56) (g - hh * 0.92) (bw * 1.12) (v * 0.06)
            2 -> ell 255 t px top (bw * 0.8) (bw * 0.42)
            _ -> boxA 255 t (px + bw * 0.1) (top - v * 0.14) (bw * 0.18) (v * 0.15))
          : [ (if on then boxA 255 (255, 246, 196) else boxA 150 (70, 84, 120)) (px - bw * 0.34 + i2f (n `mod` 3) * bw * 0.25) (g - hh * 0.8 + i2f (n `div` 3) * v * 0.15) (bw * 0.16) (v * 0.085) | (n, on) <- take (rowsN * 3) (ixs (wins c)) ]

side :: Env -> World -> Picture
side env wd = Pictures (
  [ sheet x y w h "changed cells" ]
  ++ [ boxA 255 (if isJust l then (196, 190, 178) else if d then inko else (240, 235, 222)) (x + 19 + i2f (i `mod` nCol) * cw) (y + 39 + i2f (i `div` nCol) * cw) (cw - 2) (cw - 2) | (i, (l, d)) <- ixs (zip (lock (town wd)) (diff wd)) ]
  ++ [ say "orange = changed   gray = protected" (x + 18) y1 dimc 14 L ]
  ++ [ Pictures [if i == sel wd then knobRow k else Blank, drawKnob k (held wd == Just i) v (show (i + 1) ++ " " ++ nm) (fmtN v 2)] | (i, (k, nm)) <- ixs (zip (knobsAt env) knobNames), let v = getK i (knobs (town wd)) ]
  ++ [ say "sample (E matches it)" (x + 18) y2 ink 14 L, townPic sample (map (const False) sample) (x + 18, y2 + 10, w - 36, ph) False
     , sayFit ("it reads: height " ++ fmtN (tall r) 2 ++ " trees " ++ fmtN (tree r) 2 ++ " windows " ++ fmtN (lit r) 2) (x + 18) y3 ink 14 L (w - 36)
     , if y3 + 60 < y + h then sayBox "A sample tells the feel, a frame the place, a knob the amount. Making it all again tells none." (x + 18) (y3 + 24) (w - 36) dimc else Blank ])
  where
    (lw, w, h) = layout env
    (x, y) = (48 + lw, 84)
    cw = (w - 36) / i2f nCol
    y1 = y + 38 + cw * i2f nRow + 20
    y2 = y1 + 170
    ph = min 150 ((w - 36) * 0.62)
    y3 = y2 + ph + 30
    r = readTown sample

cellAt :: Env -> (Float, Float) -> (Int, Int)
cellAt env (mx, my) = (clampI (floor ((mx - x) / (w / i2f nCol))) 0 (nCol - 1), clampI (floor ((my - y) / (h / (i2f nRow + 0.4)) - 0.2)) 0 (nRow - 1))
  where (x, y, w, h) = townBox env

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start10
  Ch 'e' -> match m
  Ch 'n' -> change "made it all again" reseed m
  Ch 'z' -> undo m
  Ch 'l' -> guardBox (area w) m
  ArrR -> move (sel w) (now + 0.05) m
  ArrL -> move (sel w) (now - 0.05) m
  _ | d >= 1 && d <= 3 -> m { sel = d - 1 }
    | Just p <- clickOf env ev -> press p
    | motionOf ev -> slide (mouseP env)
    | releaseOf ev -> case drag w of { Just (_, _, b) -> part b w { area = b, drag = Nothing, held = Nothing }; Nothing -> w { held = Nothing } }
  _ -> w
  where
    m = w { auto = False }
    d = digitOf k
    now = getK (sel w) (knobs (town w))
    press p | Just i <- knobAt (knobsAt env) p = move i (knobValue (at' (knobsAt env) i (Knob 0 0 1 0 1)) p) m { sel = i, held = Just i }
            | inBox p (townBox env) = let (c, r) = cellAt env p in m { drag = Just (c, r, (c, r, c, r)) }
            | otherwise = w
    slide p | Just i <- held w = let t = setK i (knobValue (at' (knobsAt env) i (Knob 0 0 1 0 1)) p) (town w) in if knobs t /= knobs (town w) then count w { town = t } else w
            | Just (a, b, _) <- drag w = let (c, r) = cellAt env p in w { drag = Just (a, b, (min a c, min b r, max a c, max b r)) }
            | otherwise = w

-- ---------- やってみよう ----------
-- 1. 1 ますだけを囲んで、気に入るまで描き直そう。まわりは変わった？
-- 2. 木の多さを少しずつ上げると、木は「増える」だけで、場所は動かない。なぜ？（乱数の引き方を見よう）
-- 3. L で守ってから N。どこまでが自分の作品で、どこからがしくみの作品？
-- 4. ★ goalK（見本）を変えて E。値はぴったりもどる？ もどらないのはなぜ？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("囲んだ所だけ描き直すと、外は 1 ビットも変わらない", loc && some > 60)
  , ("全部戻すと、はじめの町と同じ", cells back == a0)
  , ("同じ種・同じつまみなら、同じ町", allCells (town back) == a0)
  , ("木と明かりを増やすと、増えるだけで、あったものは消えない", and (zipWith (\p q -> and (zipWith grows p q)) nests (drop 1 nests)) && all isTree (concat (take 1 (reverse nests))))
  , ("高さのつまみを上げると、どの建物も低くはならない", and (zipWith3 (\p q r -> p <= q && q <= r) h1 h2 h3) && meanOf h3 > meanOf h1 + 0.25)
  , ("守った所は、全部作り直しても、つまみを動かしても残る", and [ p == q | (True, p, q) <- both ] && length [ () | (False, p, q) <- both, p /= q ] > 60)
  , ("見本の絵から読んだつまみの値が、植えた値にもどる（12 枚の平均）", near (mean tall) (tall goalK) 0.05 && near (mean tree) (tree goalK) 0.04 && near (mean lit) (lit goalK) 0.04) ]
  where
    w0 = start10
    a0 = cells w0
    t0 = town w0
    frames = withSeed 3 (replicateR 30 (do { c <- rndInt nCol; r <- rndInt nRow; e <- rndInt 4; f <- rndInt 3; pure (c, r, min (nCol - 1) (c + e), min (nRow - 1) (r + f)) }))
    (loc, some, end) = foldl' (\(ok, n, w) b -> let { w' = part b w; qs = zip3 (inside b) (cells w) (cells w') } in (ok && and [ p == q | (False, p, q) <- qs ], n + length [ () | (True, p, q) <- qs, p /= q ], w')) (True, 0 :: Int, w0) frames
    back = until (null . past) undo end
    nests = [ allCells t0 { knobs = (knobs t0) { tree = v, lit = v } } | v <- takeWhile (<= 1.0001) (iterate (+ 0.1) 0) ]
    grows p q = not (isTree p && not (isTree q)) && not (not (isTree p) && not (isTree q) && or (zipWith (\s e -> s && not e) (wins p) (wins q)))
    heights v = map cH (allCells t0 { knobs = (knobs t0) { tall = v, tree = 0 } })
    (h1, h2, h3) = (heights 0.2, heights 0.5, heights 0.8)
    kept = guardBox (2, 2, 6, 5) back
    t5 = reseed (town kept)
    both = zip3 (inside (2, 2, 6, 5)) (cells kept) (allCells t5 { knobs = (knobs t5) { tall = 0.9 } })
    far = [ readTown (allCells goalTown { seedT = 100 + s }) | s <- [0 .. 11] ]
    mean f = meanOf (map f far)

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
-- ---- 横のつまみ。(kx, ky) = 線の左はし
data Knob = Knob { kx, ky, kw :: !Float, kLo, kHi :: !Double }

drawKnob :: Knob -> Bool -> Double -> String -> String -> Picture        -- つかんでいるか、値、名前、値の文字
drawKnob k hold v nm shown = Pictures
  [ sayFit nm (kx k) (ky k - 13) dimc 14 L (kw k - textW shown 14 - 8), say shown (kx k + kw k) (ky k - 13) ink 14 R
  , capSeg 255 5 linec (kx k) (ky k) (kx k + kw k) (ky k), capSeg 255 5 inkb (kx k) (ky k) x (ky k), dotA 255 (if hold then ink else inkb) x (ky k) 16 ]
  where x = kx k + kw k * d2f (clampv ((v - kLo k) / (kHi k - kLo k)) 0 1)

knobRow :: Knob -> Picture                    -- 選んでいるつまみの地
knobRow k = roundA 255 palo 8 (kx k - 14) (ky k - 30) (kw k + 28) 40

knobHit :: Knob -> (Float, Float) -> Bool
knobHit k (mx, my) = mx > kx k - 10 && mx < kx k + kw k + 10 && abs (my - ky k) < 12

knobAt :: [Knob] -> (Float, Float) -> Maybe Int      -- つかんだつまみの番号
knobAt ks p = listToMaybe [ i | (i, k) <- ixs ks, knobHit k p ]

knobValue :: Knob -> (Float, Float) -> Double
knobValue k (mx, _) = kLo k + (kHi k - kLo k) * clampv (f2d ((mx - kx k) / kw k)) 0 1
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
