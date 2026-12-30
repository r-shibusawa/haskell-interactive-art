-- ============================================
-- 12 よい例の選び方 ─ 先生は「花びん用」と「皿用」の粘土の境目を知っている。生徒ロボットに、例を見せて教えたい。でたらめに 30 個見せる？ それとも、よく選んだ 2 個？
-- 生徒は「いちばん近い例と同じ」と考える（最近傍法）。だから境目をはさんで、鏡に映したような 2 個を見せると、2 個のまん中の線が、ぴったり境目になる。
-- ただし、よい例は生徒の考え方で変わる。「花びん用の例にかなり近くないと、花びん用と思わない」用心深い生徒に、同じ 2 個を見せると、境目はずれる。
-- 1 先生が選んだ 2 個　2 でたらめな例　V 生徒の考え方　K 先生は生徒を知っている？　N 別の粘土と境目　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at, arc)
import qualified Art as A
import Art.Runtime (rememberBitmap)
import Control.Monad (forM, forM_)
import Data.Bits (shiftR, xor, (.|.))
import qualified Data.ByteString.Internal as BI
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (find, foldl')
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32, Word8)
import Foreign.Storable (pokeByteOff)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

balls, grid, most :: Int                      -- ★ 粘土の数、確かめるます目、でたらめに見せる数
balls = 70
grid = 30
most = 30

ways, pupils :: [String]
ways = ["2 picked by the teacher", "random examples"]
pupils = ["draws the line in the middle", "careful pupil"]

ratioOf :: Int -> Double
ratioOf p = if p == 0 then 1 else 0.5

-- ---- 粘土（大きさ x、かたさ y。0〜1）と、植えた境目の線
type Ball = (Double, Double, Bool)            -- 最後は「花びん用」か

data Set = Set { sx, sy, sc :: !Double, clays :: !(U.Vector Ball) }

makeSet :: Int -> Set
makeSet seed = withSeed (seed * 519 + 2) (do
  u <- rnd
  v <- rnd
  r <- rnd
  let { a = (0.15 + 0.7 * u) * pi * (if v < 0.5 then 1 else -1); s = Set (cos a) (sin a) (0.5 * cos a + 0.5 * sin a + 0.12 * (r - 0.5)) U.empty }
  ps <- replicateR balls (do { x <- rnd; y <- rnd; let { p = (0.04 + 0.92 * x, 0.04 + 0.92 * y) }; pure (fst p, snd p, truth s p) })
  pure s { clays = U.fromList ps })

truth :: Set -> (Double, Double) -> Bool
truth s (x, y) = x * sx s + y * sy s > sc s

shuffled :: Int -> Rand [Int]
shuffled n = fmap (\js -> U.toList (foldl' (\p (i, j) -> p U.// [(i, p U.! j), (j, p U.! i)]) (U.enumFromN 0 n) js)) (forM [n - 1, n - 2 .. 1] (\i -> fmap ((,) i) (rndInt (i + 1))))

-- ---- 生徒：いちばん近い「花びん用」の例までの距離が、いちばん近い「皿用」までの ratio 倍より小さいときだけ「花びん用」
guess :: U.Vector Ball -> Double -> (Double, Double) -> Bool
guess shown ratio (x, y) = a < ratio * ratio * b
  where (a, b) = U.foldl' (\(!p, !q) (u, v, g) -> let d = (u - x) * (u - x) + (v - y) * (v - y) in if g then (min p d, q) else (p, min q d)) (1e9, 1e9) shown

cellAt :: Int -> Int -> (Double, Double)
cellAt n k = ((i2d (k `mod` n) + 0.5) / i2d n, (i2d (k `div` n) + 0.5) / i2d n)

wrong :: Set -> [Int] -> Double -> Double     -- まちがえる広さの割合
wrong s ids ratio = i2d (length [ () | k <- [0 .. grid * grid - 1], let c = cellAt grid k, guess sh ratio c /= truth s c ]) / i2d (grid * grid)
  where sh = pickOf s ids

pickOf :: Set -> [Int] -> U.Vector Ball
pickOf s ids = U.fromList (mapMaybe (clays s U.!?) ids)

-- ---- 先生：全部の組（花びん用 × 皿用）をためして、まちがいの広さがいちばん小さい 2 個を選ぶ
data Best = Best { bad :: !Double, picks :: [Int], tried :: !Int }

teach :: Set -> Double -> Best                -- 粘土からます目までの距離を、先に 1 度だけ計算しておく
teach s ratio = foldl' try' (Best 2 [] 0) [ (i, j) | (i, True) <- kinds, (j, False) <- kinds ]
  where
    n = grid * grid
    kinds = [ (i, g) | (i, (_, _, g)) <- ixs (U.toList (clays s)) ]
    t = U.generate n (truth s . cellAt grid)
    ds = V.fromList [ U.generate n (\k -> let (x, y) = cellAt grid k in (u - x) * (u - x) + (v - y) * (v - y)) | (u, v, _) <- U.toList (clays s) ]
    try' b (i, j) = let { e = i2d (miss (ds V.! i) (ds V.! j)) / i2d n; c = b { tried = tried b + 1 } } in if e < bad b - 1e-12 then c { bad = e, picks = [i, j] } else c { bad = bad b }
    miss a b = go 0 0
      where go :: Int -> Int -> Int
            go !k !m = if k >= n then m else go (k + 1) (if (U.unsafeIndex a k < ratio * ratio * U.unsafeIndex b k) /= U.unsafeIndex t k then m + 1 else m)

counts :: [Int]                               -- でたらめな例を、いくつ見せたときを調べるか
counts = [ k | k <- [1 .. most], k < 9 || k `mod` 3 == 0 ]

-- ---- 1 列だけのとき（しきい値）：境目 θ、例は xs の中から
mid :: [(Double, Bool)] -> Double -> Double   -- 生徒が引く境目（大きいほうが花びん用）
mid xs ratio | lo == -1 / 0 = lo
             | hi == 1 / 0 = hi
             | otherwise = hi - (hi - lo) * ratio / (1 + ratio)
  where { lo = foldl' max (-1 / 0) [ x | (x, False) <- xs ]; hi = foldl' min (1 / 0) [ x | (x, True) <- xs ] }

rowPick :: [Double] -> Double -> Double -> (Int, Int)          -- 1 列の、いちばんよい 2 個（全部の組をためす。同じなら、近い 2 個）
rowPick xs th ratio = snd (foldl' (\(b, p) (i, j, a, c) -> let e = abs (mid [(a, False), (c, True)] ratio - th) + 1e-6 * (c - a) in if e < b - 1e-12 then (e, (i, j)) else (b, p)) (1e9, (0, 0)) [ (i, j, a, c) | (i, a) <- ixs xs, (j, c) <- ixs xs, j > i, a < th, c > th ])

row :: [Double]
row = [ 0.05 + i2d i * 0.1 | i <- [0 .. 9 :: Int] ]

data Look = Look { lookN :: !Int, area :: !(U.Vector Int), lookBad :: !Double }

data World = World { auto :: !Bool, way, pupil :: !Int, knows :: !Bool, seed :: !Int, set' :: !Set, shown' :: [Int], clock :: !Double, turn :: !Int, best :: !Best, real :: !Double, tries :: !Int, sums :: [Double], seen :: !Look }

begin, deal, watch :: World -> World
begin w = deal w { set' = s, best = b, real = wrong s (picks b) (ratioOf (pupil w)), tries = 0, sums = map (const 0) counts }
  where { s = makeSet (seed w); b = teach s (if knows w then ratioOf (pupil w) else 1) }
deal w = watch w { shown' = if way w == 0 then picks (best w) else take most (withSeed (seed w * 41 + turn w) (shuffled balls)), clock = 0, seen = Look (-1) U.empty 0.5 }
watch w                                       -- 見せた数が変わったときだけ、生徒の考えの地図を作り直す
  | lookN (seen w) == n = w
  | otherwise = w { seen = Look n (if n < 1 then U.replicate 3600 2 else U.generate 3600 (\k -> let (x, y) = cellAt 60 k in if guess sh r (x, 1 - y) then 1 else 0)) (if n > 0 then wrong (set' w) now r else 0.5) }
  where { n = countOf w; now = take n (shown' w); sh = pickOf (set' w) now; r = ratioOf (pupil w) }

countOf :: World -> Int
countOf w = min (length (shown' w)) (if way w == 0 then (if clock w < 0.8 then 0 else if clock w < 1.8 then 1 else 2) else 1 + floorI (clock w / 0.28))

start :: World
start = begin (World True 0 0 True 1 (Set 0 0 0 U.empty) [] 0 0 (Best 0 [] 0) 0 0 [] (Look (-1) U.empty 0.5))

lesson :: World -> World
lesson w = foldl' (flip seq) () new `seq` w { sums = new, tries = tries w + 1 }
  where { p = withSeed (7000 + tries w * 13 + seed w) (shuffled balls); new = [ s + wrong (set' w) (take k p) (ratioOf (pupil w)) | (k, s) <- zip counts (sums w) ] }

step :: Double -> World -> World
step dt w0
  | clock w <= (if way w == 0 then 8 else i2d most * 0.28 + 4) = watch w
  | auto w = if even n then begin v { seed = seed w + 1, pupil = if k == 0 then 0 else 1, knows = k /= 1 } else deal v
  | otherwise = deal w { turn = n }
  where
    w1 = w0 { clock = clock w0 + dt }
    w = if tries w1 < 30 then lesson w1 else w1
    n = turn w + 1
    k = n `div` 2 `mod` 3
    v = w { turn = n, way = n `mod` 2 }

main :: IO ()
main = runSketch (sketch "123-12 Choosing good examples" start)
  { skBack = col cream
  , skStart = \_ -> printSelfTest selfTest >> pure start
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "machine-teaching" env (scene env w) >> pure w
      k -> pure (onEvent env ev k w) }

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w
  | Just p <- clickOf env ev = maybe w (\c -> deal m { way = c }) (chipHit ways 30 84 p)
  | otherwise = case k of
      Ch 'a' -> w { auto = not (auto w) }
      Ch 'r' -> start
      Ch '1' -> deal m { way = 0 }
      Ch '2' -> deal m { way = 1 }
      Ch 'v' -> begin m { pupil = 1 - pupil w }
      Ch 'k' -> begin m { knows = not (knows w) }
      Ch 'n' -> begin m { seed = seed w + 1 }
      _ -> w
  where m = w { auto = False }

scene :: Env -> World -> Picture
scene env w = view env
  [ roomBg env, hudTitle env "Choosing good examples" "1-2 which examples   V how the pupil thinks   K does the teacher know the pupil?   N other clay   A auto   R restart   S save"
  , drawChips ways (way w) 30 84, sayFit ("pupil: " ++ at' pupils (pupil w) "" ++ " (V)    teacher: " ++ (if knows w then "knows how the pupil thinks" else "believes \"it draws in the middle\"") ++ " (K)") (chipsEnd ways 30) 103 clayd 14 L (envW env - 50 - chipsEnd ways 30)
  , tray (30, 122, wl, h) w, boardPic (46 + wl, 122, envW env - 76 - wl, h) w
  , note env "how the pupil learns (like the nearest example) is a model", autoBadge env (auto w), drawSelfTest env ]
  where { wl = (envW env - 60) * 0.56; h = envH env - 164 }

tray :: Box -> World -> Picture
tray bx@(x, y, w, h) t = Pictures (
  [ sheet x y w h "", roundA 255 desk 10 (gx g - 8) (gy g - 8) (s + 16) (s + 16)
  , keepPic (show ("tray", bx, (seed t, pupil t, knows t), (way t, turn t, n))) (heatMap (gx g, gy g, s, s) 60 60 (\i j -> case area (seen t) U.! (j * 60 + i) of { 2 -> (240, 228, 204, 255); 1 -> (244, 200, 172, 255); _ -> (190, 206, 238, 255) })) ]
  ++ [ dashLine 8 3 ink (gX g a) (gY g b) (gX g c) (gY g d) | Just ((a, b), (c, d)) <- [ends (set' t)] ]
  ++ [ if i `elem` now then Pictures [ringAt 255 3 ink px py (d + 13), blob px py d (d * 0.92) c] else blob px py d (d * 0.92) (mixCol c (232, 218, 200) 0.55) | (i, (u, v, q)) <- ixs (U.toList (clays (set' t))), let { px = gX g u; py = gY g v; d = 11 + 13 * d2f u; c = if q then clay else cob } ]
  ++ [ dashLine 4 2 clayd (gX g a) (gY g b) (gX g c) (gY g d) | way t == 0, [(a, b, _), (c, d, _)] <- [U.toList (pickOf (set' t) now)] ]
  ++ [ say "size" (gx g + s) (gy g + s + 26) dimc 14 R, turnAt (gx g - 18) (gy g + s / 2) (-pi / 2) [say "hardness" 0 0 dimc 14 C], say "black dashes = the border only the teacher knows" (gx g) (gy g + s + 26) dimc 14 L
     , clayMan px' (gy g + s * 0.42) 118 (nendo 0) 1.2 0.3, clayBot px' (gy g + s * 0.98) 118 pose0 { armL = 0.9, look = -1 }, say "teacher" px' (gy g + s * 0.42 + 24) dimc 14 C, say "pupil" px' (gy g + s * 0.98 + 22) dimc 14 C
     , bubble (case reverse (U.toList (pickOf (set' t) now)) of { ((_, _, q) : _) -> if q then "this is for vases" else "this is for plates"; _ -> "this one..." }) (px' + 10) (gy g + s * 0.42 - 122) ink panelc 14 (-0.8) ])
  where
    s = min (w - 150) (h - 64)
    g = G (x + 40) (y + 22) s s 0 1 0 1
    n = lookN (seen t)
    now = take n (shown' t)
    px' = x + w - 48

ends :: Set -> Maybe ((Double, Double), (Double, Double))      -- 境目の線の両はし
ends s = case [ p | t <- [0, 1], p <- [ (t, y) | abs (sy s) > 1e-9, let y = (sc s - t * sx s) / sy s, y >= 0, y <= 1 ] ++ [ (x, t) | abs (sx s) > 1e-9, let x = (sc s - t * sy s) / sx s, x > 0, x < 1 ] ] of { (a : b : _) -> Just (a, b); _ -> Nothing }

boardPic :: Box -> World -> Picture
boardPic (x, y, w, h) t = Pictures (
  [ board x y w h "How many examples, how much is learned?", plotAxes g "number of examples shown" "share of the area guessed wrong" [0, 2, 10, 20, 30] [0, 0.1, 0.2, 0.3, 0.4, 0.5]
  , drawCurve g chB 3.5 ys, starAt chY (gX g 2) (gY g (real t)) 12 ]
  ++ [ dotA 255 chG (gX g (i2d n)) (gY g (min 0.5 (lookBad (seen t)))) 13 | n > 0 ]
  ++ [ legend (gx g + gw g * 0.42) (gy g + 18) [(chB, "random (mean of " ++ show (tries t) ++ ")"), (chY, "2 picked by the teacher"), (chG, "the pupil now")]
     , say ("wrong with the 2 picked: " ++ fmtN (real t * 100) 1 ++ "%") (x + 22) y2 chY 15 L
     , sayBox ((if knows t || pupil t == 0 then "" else "The teacher is mistaken about the pupil. ") ++ maybe ("Even " ++ show most ++ " random ones do not get this far. ") (\(k, _) -> "Random ones need about " ++ fmtN k 0 ++ " to get this far. ") (find (\(_, v) -> v <= real t + 1e-9) ys) ++ "The teacher tried all " ++ show (tried (best t)) ++ " pairs.") (x + 22) (y2 + 24) (w - 44) chalk
     , say "In one row: where between the 2 is the border?" (x + 22) y3 chalk 14 L, seg 255 2 chalkd qx (y3 + 48) (qx + qw) (y3 + 48), dashLine 6 2.5 chY (at1 0.5) (y3 + 18) (at1 0.5) (y3 + 74), seg 255 3 chG (at1 m) (y3 + 26) (at1 m) (y3 + 70) ]
  ++ [ Pictures ([ ringAt 255 2.5 chalk (at1 v) (y3 + 48) 32 | i == pa || i == pb ] ++ [ blob (at1 v) (y3 + 48) (12 + d2f v * 12) (12 + d2f v * 12) (if v > 0.5 then (236, 146, 110) else (120, 156, 232)) ]) | (i, v) <- ixs row ]
  ++ [ sayFit "yellow = true border   green = pupil's border   rings = shown" (x + 22) (y3 + 100) chalkd 14 L (w - 44) ])
  where
    g = G (x + 58) (y + 70) (w - 84) (h * 0.33) 0 (i2d most) 0 0.5
    n = lookN (seen t)
    ys = [ (i2d k, s / i2d (max 1 (tries t))) | (k, s) <- zip counts (sums t) ]
    y2 = gy g + gh g + 62
    y3 = y2 + 118
    (qx, qw) = (x + 34, w - 68)
    at1 v = qx + d2f v * qw
    r = ratioOf (pupil t)
    (pa, pb) = rowPick row 0.5 (if knows t then r else 1)
    m = mid [(at' row pa 0, False), (at' row pb 1, True)] r

-- ---------- やってみよう ----------
-- 1. 先生が選ぶ 2 個は、どんな場所にある？ 境目から近い？ 遠い？
-- 2. V で用心深い生徒に、K で先生に「知らない」ままにさせる。境目はどちらへずれる？
-- 3. 線ではなく曲がった境目だったら、いくつ例がいる？
-- 4. 人に教えるとき、「典型的な例」と「境目ぎりぎりの例」、どちらから見せる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("1 列なら、全部の組から選んだ 2 個は境目の両どなりで、境目がぴったり", and [ j == i + 1 && near (mid [(at' row i 0, False), (at' row j 1, True)] 1) t 1e-9 | k <- [0 .. 8 :: Int], let { t = 0.1 + i2d k * 0.1; (i, j) = rowPick row t 1 } ])
  , ("はしの境目（全部が同じ種類）なら、例は 1 個でたりる", mid [(0.5, True)] 1 == -1 / 0 && mid [(0.5, False)] 1 == 1 / 0)
  , ("用心深い生徒に同じ 2 個を見せると、境目は 2 個のはば ÷ 6 だけ、花びん用の側へずれる", let two = [(0.4, False), (0.7, True)] in near (mid two 0.5 - mid two 1) (0.3 / 6) 1e-9)
  , ("でたらめな n 個だと、ずれの平均は 1 ÷ 2n くらい（n = 20）", near (gaps / 6000 * 2 * 20) 1 0.12)
  , ("2 個のまん中の線は、生徒の境目と同じ（最近傍法 = 垂直二等分線）", and [ abs d < 1e-9 || guess sh 1 (x, y) == (d > 0) | (s, b) <- zip ss bs, let sh = pickOf s (picks b), [(ax, ay, _), (bx, by, _)] <- [U.toList sh], i <- [0 .. 199 :: Int], let { x = frac (i2d i * 0.37); y = frac (i2d i * 0.618); d = (x - (ax + bx) / 2) * (ax - bx) + (y - (ay + by) / 2) * (ay - by) } ] && all ((== 2) . length . picks) bs)
  , ("鏡に映した 2 個なら、まちがいは 0", and [ wrong s { clays = U.fromList [(mx + 0.2 * sx s, my + 0.2 * sy s, True), (mx - 0.2 * sx s, my - 0.2 * sy s, False)] } [0, 1] 1 < 1e-9 | s <- ss, let { d = 0.5 * sx s + 0.5 * sy s - sc s; mx = 0.5 - d * sx s; my = 0.5 - d * sy s } ])
  , ("よく選んだ 2 個は、でたらめな 10 個の平均よりよい", and [ bad b < meanOf (withSeed (k + 5) (replicateR 25 (fmap (\p -> wrong s (take 10 p) 1) (shuffled balls)))) | (k, (s, b)) <- ixs (zip ss bs) ])
  , ("用心深い生徒には、その生徒に合わせて選んだ 2 個のほうがよい", and [ bad (teach s 0.5) < wrong s (picks b) 0.5 - 0.01 | (s, b) <- take 1 (zip ss bs) ]) ]
  where
    ss = map makeSet [1, 2, 3]
    bs = map (`teach` 1) ss
    frac v = v - i2d (floorI v)
    gaps = go (6000 :: Int) 0 (rngOf 12)
    go n !a g | n == 0 = a
              | otherwise = let (us, g') = runRand (rndVec 20) g in go (n - 1) (a + abs ((U.foldl' (\m u -> if u < 0.5 then max m u else m) 0 us + U.foldl' (\m u -> if u < 0.5 then m else min m u) 1 us) / 2 - 0.5)) g'

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（粘土の教室：クリーム色の机、緑の黒板とチョーク、赤い粘土の人、青い粘土のロボット）
type RGB = (Float, Float, Float)

cream, panelc, desk, deskd, ink, dimc, linec, clay, clayd, cob, cobd, boardc, boardl, wood, chalk, chalkd, chR, chB, chY, chG, moss, mossd, must, mustd, ash, okc, badc, white', dusk :: RGB
cream = (244, 235, 216)                       -- 部屋の壁
panelc = (255, 251, 241)                      -- 白い紙
desk = (226, 200, 160)                        -- 机と、机のふち
deskd = (196, 164, 120)
ink = (54, 44, 38)                            -- 文字
dimc = (106, 90, 78)                          -- 小さい文字
linec = (221, 208, 186)
clay = (204, 108, 70)                         -- 赤い粘土（人）と、文字用のこい色
clayd = (152, 66, 36)
cob = (56, 92, 182)                           -- 青い粘土（ロボット）と、文字用のこい色
cobd = (34, 62, 140)
boardc = (46, 88, 72)                         -- 黒板、黒板の明るい所、木のわく
boardl = (58, 102, 84)
wood = (168, 122, 76)
chalk = (246, 244, 230)                       -- チョーク、うすいチョーク
chalkd = (186, 208, 194)
chR = (250, 172, 140)                         -- 色チョーク：赤・青・黄・緑
chB = (160, 198, 252)
chY = (252, 222, 120)
chG = (172, 226, 160)
moss = (112, 152, 92)
mossd = (60, 100, 50)
must = (228, 176, 66)
mustd = (140, 92, 8)
ash = (150, 142, 134)
okc = (40, 104, 62)                           -- よい、だめ
badc = (176, 34, 44)
white' = (255, 255, 255)
dusk = (70, 44, 24)                           -- 影

nendo :: Int -> RGB                           -- 粘土の色（色に意味はない）
nendo i = at' [clay, (214, 150, 84), (150, 120, 96), (176, 126, 138), (130, 142, 104), (190, 170, 130)] (i `mod` 6) clay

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

-- 教室：クリーム色の壁に、窓からの光（ふつうの大きさのときは 1 回だけ作って使いまわす）
roomBg :: Env -> Picture
roomBg env = if envW env == 1280 && envH env == 800 then room1280 else roomOf (envW env) (envH env)

room1280 :: Picture
room1280 = roomOf 1280 800

roomOf :: Float -> Float -> Picture
roomOf w h = gradPoly 48 (0, 0) (w * 0.7, h) (\t -> col (mixCol (254, 250, 238) (235, 219, 191) t)) [(0, 0), (w, 0), (w, h), (0, h)]

-- 左上の見出し（粘土の玉）と、操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ dotA 255 clay 37 33 18, dotA 255 cob 43 28 9, say t 58 40 ink 21 L, sayFit s 30 66 dimc 14 L (envW env - 60) ]

note :: Env -> String -> Picture              -- 左下の 1 行
note env s = sayFit s 30 (envH env - 14) dimc 14 L (envW env - 470)

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 222) (envH env - 14) (if on then clayd else dimc) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> Picture     -- 白い画用紙（最後は見出し）
sheet x y w h ttl = Pictures [ roundA 34 (90, 66, 40) 10 (x + 3) (y + 4) w h, roundA 255 panelc 10 x y w h, if null ttl then Blank else sayFit ttl (x + 16) (y + 25) ink 15 L (w - 28) ]

board :: Float -> Float -> Float -> Float -> String -> Picture     -- 黒板（木のわくつき）。上の文字はチョークの色で
board x y w h ttl = Pictures ([ roundA 40 (90, 66, 40) 8 (x + 3) (y + 4) w h, roundA 255 wood 8 x y w h, roundA 255 boardc 4 (x + 7) (y + 7) (w - 14) (h - 14) ]
  ++ [ capSegA 9 16 white' (x + 30) q (x + w - 36) (q - 9) | i <- [0 .. 4 :: Int], let q = y + 34 + (h - 64) * i2f i / 4 ]
  ++ [ sayFit ttl (x + 20) (y + 31) chalk 15 L (w - 36) | not (null ttl) ])

-- 端のまるい、うすい線（重なりが濃くならないように、1 つの形で塗る）
capSegA :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture
capSegA a wt c x1 y1 x2 y2 = Color (colA a c) (Polygon ([ (x2 + r * cos t, y2 + r * sin t) | k <- [0 .. 6 :: Int], let t = th - pi / 2 + pi * i2f k / 6 ] ++ [ (x1 + r * cos t, y1 + r * sin t) | k <- [0 .. 6 :: Int], let t = th + pi / 2 + pi * i2f k / 6 ]))
  where { th = atan2 (y2 - y1) (x2 - x1); r = wt / 2 }

type Box = (Float, Float, Float, Float)       -- 左・上・幅・高さ

inBox :: (Float, Float) -> Box -> Bool        -- 点が四角の中か
inBox (mx, my) (x, y, w, h) = mx >= x && my >= y && mx < x + w && my < y + h

mouseP :: Env -> (Float, Float)               -- いまのマウスの位置（p5.js の mouseX, mouseY）
mouseP env = mouseXY env (envMouse env)

motionOf, releaseOf :: Event -> Bool          -- マウスが動いた、左ボタンを離した
motionOf ev = case ev of { EventMotion _ -> True; _ -> False }
releaseOf ev = case ev of { EventKey (MouseButton LeftButton) Up _ _ -> True; _ -> False }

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

replicateR :: Int -> Rand a -> Rand [a]       -- n 回くり返して結果を順に集める
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

rndRange :: Double -> Double -> Rand Double   -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd
rndVec, randnVec :: Int -> Rand (U.Vector Double)  -- rnd、randn を n 回くり返したのと同じ（位置が決まった数だけ進むので、まとめて作れる）
rndVec n = Rand (\(Rng s) -> let !v = U.generate n (\i -> rndOut (s + (fromIntegral i + 1) * 0x6d2b79f5)) in (v, Rng (s + fromIntegral n * 0x6d2b79f5)))
randnVec n = Rand (\(Rng s) ->
  let one i = let k = 2 * fromIntegral i
              in sqrt (-2 * log (1 - rndOut (s + (k + 1) * 0x6d2b79f5))) * cos (2 * pi * rndOut (s + (k + 2) * 0x6d2b79f5))
      !v = U.generate n one
  in (v, Rng (s + 2 * fromIntegral n * 0x6d2b79f5)))

-- ---- 同じ絵を作り直さないための、小さな引き出し（名前が同じなら、前に作った絵を使う）
picBox :: IORef [(String, Picture)]
picBox = unsafePerformIO (newIORef [])
{-# NOINLINE picBox #-}

keepPic :: String -> Picture -> Picture
keepPic k p = unsafePerformIO (atomicModifyIORef' picBox (\m -> case lookup k m of { Just q -> (m, q); Nothing -> (take 40 ((k, p) : m), p) }))
{-# NOINLINE keepPic #-}
-- ---- えらぶ札（クリックでも選べる。番号つき）
chipBoxes :: [String] -> Float -> Float -> [Box]
chipBoxes items x y = [ (l, y, w, 28) | (l, w) <- zip (scanl (\a w -> a + w + 8) x ws) ws ]
  where ws = [ textW (show i ++ " " ++ s) 14 + 24 | (i, s) <- zip [1 :: Int ..] items ]

drawChips :: [String] -> Int -> Float -> Float -> Picture     -- sel = 選んでいる番号（0 から）
drawChips items sel x y = Pictures [ Pictures [ roundA 255 (if i == sel then boardc else panelc) 14 l t w h, say (show (i + 1) ++ " " ++ s) (l + 12) (t + 19) (if i == sel then chalk else ink) 14 L ] | (i, (s, (l, t, w, h))) <- ixs (zip items (chipBoxes items x y)) ]

chipHit :: [String] -> Float -> Float -> (Float, Float) -> Maybe Int     -- クリックした札
chipHit items x y p = listToMaybe [ i | (i, b) <- ixs (chipBoxes items x y), inBox p b ]

chipsEnd :: [String] -> Float -> Float         -- 札の右どなりの x
chipsEnd items x = maxOf' [ l + w | (l, _, w, _) <- chipBoxes items x 0 ] + 14 where maxOf' = foldl' max x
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
-- ---- 黒板のグラフの道具：左上 (gx, gy)、幅 gw、高さ gh、x の範囲 gx0〜gx1、y の範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX, gY :: G -> Double -> Float
gX g v = gx g + d2f (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g
gY g v = gy g + gh g - d2f (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture   -- 横と縦の名前、目盛り
plotAxes g xl yl xt yt = Pictures (
  [ boxA 14 white' (gx g) (gy g) (gw g) (gh g) ]
  ++ [ seg 60 1 chalkd (gx g) (gY g v) (gx g + gw g) (gY g v) | v <- yt ]
  ++ [ seg 255 1.5 chalkd (gx g) (gy g) (gx g) (gy g + gh g), seg 255 1.5 chalkd (gx g) (gy g + gh g) (gx g + gw g) (gy g + gh g) ]
  ++ [ say (tick v) (gX g v) (gy g + gh g + 18) chalkd 14 C | v <- xt ]
  ++ [ say (tick v) (gx g - 6) (gY g v + 5) chalkd 14 R | v <- yt ]
  ++ [ say xl (gx g + gw g) (gy g + gh g + 36) chalk 14 R, sayFit yl (gx g) (gy g - 9) chalk 14 L (gw g + 24) ])
  where tick v = fromMaybe (fmtN v 2) (listToMaybe [ fmtN v d | d <- [0, 1, 2], abs (v * 10 ^ d - i2d (jsRound (v * 10 ^ d))) < 1e-6 ])

drawCurve :: G -> RGB -> Float -> [(Double, Double)] -> Picture
drawCurve g c sw ps = linePA 255 sw c [ (gX g x, gY g y) | (x, y) <- ps, isFin y ]

hbarB :: Float -> Float -> Float -> Float -> Double -> RGB -> Picture   -- 黒板の上の、横の棒（0〜1）
hbarB x y w h frac c = Pictures [roundA 255 boardl (h / 2) x y w h, roundA 255 c (h / 2) x y (max h (w * d2f (clampv frac 0 1))) h]

legend :: Float -> Float -> [(RGB, String)] -> Picture     -- 線の色と名前（チョークの字）
legend x y its = Pictures [ Pictures [seg 255 4 c x yy (x + 18) yy, say s (x + 26) (yy + 5) chalk 14 L] | (i, (c, s)) <- ixs its, let yy = y + 20 * i2f i ]
-- ---- 粘土の絵：かたまり、ひも、影
blob :: Float -> Float -> Float -> Float -> RGB -> Picture         -- まるいかたまり（中心、横と縦の直径）：影の側と、光の当たる側
blob x y w h c = Pictures (ell 255 (clayTone c 0.86) x y w h : [ ell 255 (clayTone c t) (x - w * 0.18 * (1 - t)) (y - h * 0.24 * (1 - t)) (w * k) (h * k) | (t, k) <- toneSteps (max w h) ])

blobR :: Float -> Float -> Float -> Float -> Float -> RGB -> Picture          -- 角の半径 r の、四角いかたまり
blobR r x y w h c = Pictures (roundA 255 (clayTone c 0.86) r (x - w / 2) (y - h / 2) w h
  : [ roundA 255 (clayTone c t) (r * k + (1 - k) * min w h * 0.35) (x - w * 0.18 * (1 - t) - w * k / 2) (y - h * 0.24 * (1 - t) - h * k / 2) (w * k) (h * k) | (t, k) <- toneSteps (max w h) ])

toneSteps :: Float -> [(Float, Float)]        -- 明るさの段（0 = いちばん明るい）と、重ねる形の大きさ
toneSteps s = [ (t, min (1.44 * t) (1 - 0.6 * (1 - t))) | k <- [0 .. n - 1], let t = 0.76 * (1 - i2f k / i2f n) + 0.02 ]
  where n = max 2 (min 11 (floor (s / 9))) :: Int

clayTone :: RGB -> Float -> RGB
clayTone c t = if t < 0.55 then mixCol (mixCol c (255, 250, 235) 0.34) c (f2d t / 0.55) else mixCol c (mixCol c (40, 24, 24) 0.28) ((f2d t - 0.55) / 0.45)

limb :: [(Float, Float)] -> Float -> RGB -> Picture                -- 粘土のひも（うでなど）
limb ps sw c = Pictures [ capPath (sw * q) k ps | (q, k) <- [(1, mixCol c (40, 24, 24) 0.25), (0.62, mixCol c (255, 250, 235) 0.1)] ]

capPath :: Float -> RGB -> [(Float, Float)] -> Picture             -- 角も端もまるい折れ線
capPath wt c ps = Pictures (lineP (max 1.3 wt) c ps : [ dotA 255 c x y wt | (x, y) <- ps ])

softShade :: Float -> Float -> Float -> Float -> Picture
softShade x y w h = Pictures [ ell 26 dusk x y (w * 1.15) (h * 1.2), ell 30 dusk x y (w * 0.8) (h * 0.8) ]

starAt :: RGB -> Float -> Float -> Float -> Picture                -- 星（色、中心、半径）
starAt c x y r = fanA 255 c (x, y) [ (x + q * cos a, y + q * sin a) | i <- [0 .. 10 :: Int], let { a = -pi / 2 + i2f i * pi / 5; q = if odd i then r * 0.45 else r } ]
-- ---- 人とロボット（前から）
data Pose = Pose { armL, armR, look, lit, tilt :: !Double }        -- うで：0 = 下、1 = 横、2 = 上。目の向き −1〜1、灯り 0〜1、かたむき

pose0 :: Pose
pose0 = Pose 0.35 0.35 0 1 0

botArm :: Float -> Double -> [(Float, Float)]                      -- うでの 3 点（高さ 100、足もとが原点）。d = −1 左、1 右
botArm d v = [(d * 20, -48), (ex, ey), (ex + d * 13 * cos (a - 0.25), ey + 13 * sin (a - 0.25))]
  where { a = pi / 2 - d2f v * pi / 2; ex = d * (22 + 14 * cos a); ey = -48 + 14 * sin a }

clayBot :: Float -> Float -> Float -> Pose -> Picture              -- (x, y) = 足もと、s = 高さ
clayBot x y s o = Pictures [ softShade x y (62 * u) (13 * u), turnAt x y (tilt o)
  [ blobR (7 * u) 0 (-7 * u) (40 * u) (14 * u) (70, 66, 70), arm (-1) (armL o), arm 1 (armR o), blobR (15 * u) 0 (-34 * u) (44 * u) (46 * u) cob, blobR (13 * u) 0 (-73 * u) (50 * u) (32 * u) (mixCol cob white' 0.12)
  , limb [(0, -88 * u), (0, -96 * u)] (3.5 * u) cob, blob 0 (-98 * u) (8 * u) (8 * u) clay, roundA 255 (28, 34, 52) (8 * u) (-19 * u) (-82 * u) (38 * u) (18 * u)
  , ell 255 eye ((-8 + 4 * k) * u) (-73 * u) (6.5 * u) (7.5 * u), ell 255 eye ((8 + 4 * k) * u) (-73 * u) (6.5 * u) (7.5 * u), ell 190 cream 0 (-36 * u) (13 * u) (13 * u) ] ]
  where { u = s / 100; k = d2f (look o); eye = mixCol (110, 130, 150) (255, 236, 160) (lit o); arm d v = limb [ (p * u, q * u) | (p, q) <- botArm d v ] (9 * u) cob }

clayMan :: Float -> Float -> Float -> RGB -> Double -> Double -> Picture       -- 粘土の人（顔は描かない）。最後は、左と右のうで
clayMan x y s c l r = Pictures ([ softShade x y (52 * u) (12 * u) ] ++ [ limb (manArm x y s d v) (9 * u) (mixCol c (40, 24, 24) 0.08) | (d, v) <- [(-1, l), (1, r)] ]
  ++ [ blobR (18 * u) x (y - 32 * u) (38 * u) (62 * u) c, blob x (y - 78 * u) (33 * u) (34 * u) (mixCol c (255, 240, 220) 0.45) ])
  where u = s / 100

manArm :: Float -> Float -> Float -> Float -> Double -> [(Float, Float)]
manArm x y s d v = [(x + d * 13 * u, y - 54 * u), (ex, ey), (ex + d * 12 * cos (a - 0.2) * u, ey + 12 * sin (a - 0.2) * u)]
  where { u = s / 100; a = pi / 2 - d2f v * pi / 2; ex = x + d * (15 + 15 * cos a) * u; ey = y + (-54 + 15 * sin a) * u }
-- ---- ふきだし。(x, y) = 先。side = 1 なら右へ、−1 なら左へよせる。画面の外へは出さない
bubble :: String -> Float -> Float -> RGB -> RGB -> Float -> Float -> Picture
bubble s x y c bg0 sz side = Pictures [ roundA 30 (90, 66, 40) 13 (bx + 2) (y - h - 7) w h, roundA 255 bg 13 bx (y - h - 9) w h, polyA 255 bg [(x - 6, y - 10), (x + 6, y - 10), (x, y)], say s (bx + 12) (y - 9 - h / 2 + sz * 0.36) c sz L ]
  where { w = textW s sz + 24; h = sz + 18; bx = max 6 (x - w / 2 + side * (w / 2 - 18)); bg = if bg0 == panelc then (255, 243, 212) else bg0 }
dashLine :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture     -- 点線（線と間の長さ d、太さ、色）
dashLine d wt c x1 y1 x2 y2 = dashPath d wt c [(x1, y1), (x2, y2)]

dashPath :: Float -> Float -> RGB -> [(Float, Float)] -> Picture   -- 折れ線にそった点線
dashPath d wt c ps0 = Pictures (go 0 True ps0)
  where
    go r on ((x1, y1) : (x2, y2) : ps)
      | l < 1e-3 = go r on ((x2, y2) : ps)
      | l <= left = pic (x2, y2) ++ go (r + l) on ((x2, y2) : ps)
      | otherwise = pic m ++ go 0 (not on) (m : (x2, y2) : ps)
      where
        l = sqrt ((x2 - x1) * (x2 - x1) + (y2 - y1) * (y2 - y1))
        left = max 0.01 (d - r)
        m = (x1 + (x2 - x1) * left / l, y1 + (y2 - y1) * left / l)
        pic q = [ lineP wt c [(x1, y1), q] | on ]
    go _ _ _ = []

dashRing :: Float -> RGB -> Float -> Float -> Float -> Picture     -- 点線の円（太さ、色、中心、直径）
dashRing wt c x y d = dashPath 5.5 wt c (arcPts x y d d 0 (2 * pi))
-- ---- 地図の色ぬり：窓を nx × ny のますに分けて計算し、なめらかに引きのばす。色は (赤, 緑, 青, こさ 0〜255)
heatMap :: Box -> Int -> Int -> (Int -> Int -> (Double, Double, Double, Double)) -> Picture
heatMap (x, y, w, h) nx ny colAt = bs `seq` Translate (x + w / 2) (y + h / 2) (Scale (w / i2f px) (negate h / i2f py) (Bitmap (rememberBitmap (bitmapDataOfByteString px py (BitmapFormat TopToBottom PxRGBA) bs False) bs)))
  where
    shrink = max 3 (sqrt (w * h / 48000))     -- 1 画素の大きさ（ぜんぶで 5 万画素まで）
    px = max nx (floor (w / shrink)) :: Int
    py = max ny (floor (h / shrink)) :: Int
    cells = U.fromListN (nx * ny * 4) (concat [ [f r * a, f g * a, f b * a, a] | j <- [0 .. ny - 1], i <- [0 .. nx - 1], let { (r, g, b, a0) = colAt i j; a = f a0; f = d2f } ]) :: U.Vector Float
    axis n m = U.generate m (\p -> let { u = max 0 (min (i2f n - 1) ((i2f p + 0.5) * i2f n / i2f m - 0.5)); k = min (max 0 (n - 2)) (floor u) } in (k, u - i2f k)) :: U.Vector (Int, Float)
    (ax, ay) = (axis nx px, axis ny py)
    bs = BI.unsafeCreate (px * py * 4) (\ptr -> forM_ [0 .. py - 1] (\q -> do
      let { (j, v) = ay U.! q; j2 = min (ny - 1) (j + 1) }
      forM_ [0 .. px - 1] (\p -> do
        let { (i, u) = ax U.! p; i2 = min (nx - 1) (i + 1)
            ; g c = (1 - v) * ((1 - u) * U.unsafeIndex cells ((j * nx + i) * 4 + c) + u * U.unsafeIndex cells ((j * nx + i2) * 4 + c)) + v * ((1 - u) * U.unsafeIndex cells ((j2 * nx + i) * 4 + c) + u * U.unsafeIndex cells ((j2 * nx + i2) * 4 + c))
            ; !a = g 3; o = (q * px + p) * 4
            ; put c z = pokeByteOff ptr (o + c) (fromIntegral (max 0 (min 255 (truncate (z + 0.5) :: Int))) :: Word8) }
        if a <= 0.4 then put 0 0 >> put 1 0 >> put 2 0 >> put 3 0 else put 0 (g 0 / a) >> put 1 (g 1 / a) >> put 2 (g 2 / a) >> put 3 a)))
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
