-- ============================================
-- 02 色だけに頼らない ─ 町のバス路線図。目の中の 3 種類の細胞（錐体）のうち、1 種類がはたらかない場合の見え方を、おおよそ計算する。
-- 光の強さを 3 つの細胞の反応 L・M・S に直し、欠けた 1 つを、残りの 2 つから作った数でおきかえる（灰色は灰色のまま）。
-- 混ざってしまう色の組を見つけて、線の模様・駅の形・文字を足すと、どの見え方でも区別できる。見え方のちがいには、ほかにもいろいろある。
-- 1〜4 見え方　N 色の組　B 混ざりにくい色をさがす　F 駅の形　L 線の模様　T 文字　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Monad (foldM)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (findIndex, foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

sights :: [String]                            -- 見え方：3 種類がそろう、L がない、M がない、S がない
sights = ["all three cones", "without L", "without M", "without S"]

colSets :: [[D3]]                             -- ★ 5 本の路線の色の組
colSets =
  [ [(214, 64, 48), (74, 146, 60), (176, 122, 28), (52, 104, 190), (140, 88, 176)], [(232, 120, 150), (120, 170, 200), (170, 160, 176), (110, 180, 130), (236, 170, 110)]
  , [(196, 60, 60), (130, 104, 30), (48, 116, 80), (40, 90, 120), (116, 60, 110)] ]

pool :: [D3]                                  -- 色をさがすときの候補
pool = [(20, 20, 24), (200, 40, 40), (230, 120, 40), (245, 196, 60), (120, 190, 60), (20, 130, 90), (70, 180, 200), (30, 90, 180), (110, 70, 170), (220, 110, 170), (150, 100, 60), (165, 165, 160)]

lineName, letter :: [String]                  -- 朝市線・森線・丘線・川線・港線
lineName = ["Market", "Forest", "Hill", "River", "Port"]
letter = ["M", "F", "H", "R", "P"]

dashes :: [[Float]]                           -- 線の模様（線・すき間の長さ）
dashes = [[], [16, 8], [3, 8], [18, 6, 3, 6], [7, 6]]

routes :: [[(Float, Float)]]                  -- 通り道（ます目）
routes = [[(0, 2), (2, 2), (4, 4), (7, 4), (9, 2)], [(1, 0), (1, 3), (3, 5), (3, 6)], [(0, 5), (5, 5), (7, 3), (7, 0)], [(3, 0), (5, 2), (5, 6)], [(2, 6), (6, 6), (9, 4), (9, 0)]]

limitE :: Double                              -- ★ これより色の差 ΔE が小さい組は「混ざりやすい」とする（この教材の線引き）
limitE = 20

-- ---- 見え方の計算（おおよそ）。行列は、よく使われる 光の 3 原色 → L・M・S の近似
type Mat = [D3]                               -- 3 行

lms :: Mat
lms = [(17.8824, 43.5161, 4.11935), (3.45565, 27.1554, 3.86714), (0.0299566, 0.184309, 1.46709)]

toL :: D3 -> [Double]
toL (a, b, c) = [a, b, c]

toD :: [Double] -> D3
toD v = case v of { [a, b, c] -> (a, b, c); _ -> (0, 0, 0) }

dot' :: D3 -> D3 -> Double
dot' (a, b, c) (d, e, f) = a * d + b * e + c * f

mulV :: Mat -> D3 -> D3
mulV m v = toD (map (`dot'` v) m)

colsOf :: Mat -> [D3]                         -- 行と列を入れかえる
colsOf m = map toD [ [ at' (toL r) c 0 | r <- m ] | c <- [0 .. 2] ]

mulM :: Mat -> Mat -> Mat
mulM a b = [ toD [ dot' r c | c <- colsOf b ] | r <- a ]

invM :: Mat -> Mat
invM m = case m of
  [a, b, c] -> let { r = [x b c, x c a, x a b]; d = dot' a (x b c) } in map (mapD (/ d)) (colsOf r)
  _ -> m
  where x (p0, p1, p2) (q0, q1, q2) = (p1 * q2 - p2 * q1, p2 * q0 - p0 * q2, p0 * q1 - p1 * q0)

unitM :: Mat
unitM = [(1, 0, 0), (0, 1, 0), (0, 0, 1)]

lack :: Int -> Mat                            -- 細胞 k（0 L、1 M、2 S）がないときの、光の 3 原色の変えかた。白と、もう 1 色（青か赤）は変わらないように決める
lack k = mulM (invM lms) (mulM [ if r == k then row else u | (r, u) <- ixs unitM ] lms)
  where
    (i, j) = ((k + 1) `mod` 3, (k + 2) `mod` 3)
    p = toL (mulV lms (1, 1, 1))
    q = toL (mulV lms (if k == 2 then (1, 0, 0) else (0, 0, 1)))
    e v n = at' v n 0
    d = e p i * e q j - e p j * e q i
    row = toD [ if n == i then (e p k * e q j - e p j * e q k) / d else if n == j then (e p i * e q k - e p k * e q i) / d else 0 | n <- [0 .. 2] ]

see :: [Mat]
see = unitM : map lack [0, 1, 2]

seen :: Int -> D3 -> D3                       -- sRGB の色が、見え方 s でどう見えるか（画面に出せない所は、はしに寄せる）
seen s c = if s == 0 then c else mapD unlin (mulV (at' see s unitM) (mapD linOf c))

gap :: D3 -> D3 -> Int -> Double
gap a b s = dE (seen s a) (seen s b)

pairs' :: [a] -> [((Int, a), (Int, a))]
pairs' xs = [ (p, q) | (i, p) <- ixs ys, q <- drop (i + 1) ys ] where ys = ixs xs

mixed :: [D3] -> Int -> [(Int, Int)]          -- 混ざりやすい組
mixed cs s = [ (i, j) | ((i, a), (j, b)) <- pairs' cs, gap a b s < limitE ]

data Extra = Extra { exForm, exDash, exText :: !Bool } deriving Eq   -- 色のほかに足すもの：駅の形・線の模様・文字

signOf :: Extra -> Int -> (Maybe Int, Maybe [Float], Maybe String)   -- 路線 i の、色以外のしるし
signOf e i = (if exForm e then Just (i `mod` 6) else Nothing, if exDash e then Just (at' dashes i []) else Nothing, if exText e then Just (at' letter i "") else Nothing)

unclear :: [D3] -> Int -> Extra -> [(Int, Int)]     -- 色が近くて、ほかのしるしも同じ組だけが、区別しにくい
unclear cs s e = [ (i, j) | (i, j) <- mixed cs s, signOf e i == signOf e j ]

worstGap :: [D3] -> Double
worstGap cs = minOf [ gap a b s | ((_, a), (_, b)) <- pairs' cs, s <- [0 .. 3] ]

-- 候補 12 色から 5 色を選ぶ 792 通りを全部調べて、4 つの見え方の中でいちばん近い組が、いちばん離れるものを選ぶ
best :: ([D3], Double)
best = let (m, p) = go 0 [] (1 / 0) (-1, []) in (map (\i -> at' pool i (0, 0, 0)) p, m)
  where
    n = length pool
    tab = U.fromList [ minOf [ gap a b s | s <- [0 .. 3] ] | a <- pool, b <- pool ]
    go from pick' m acc@(b, _)
      | length pick' == 5 = if m > b then (m, pick') else acc
      | otherwise = foldl' (\a@(b', _) i -> let q = foldl' (\v p -> min v (tab U.! (p * n + i))) m pick' in if q > b' then go (i + 1) (pick' ++ [i]) q a else a) acc [from .. n - 1]

data World = World { sight, set0 :: !Int, cols0 :: ![D3], extra :: !Extra, clock :: !Double, auto :: !Bool }

start02 :: World
start02 = World 0 0 (setOf 0) (Extra False False False) 0 True

setOf :: Int -> [D3]
setOf i = at' colSets (i `mod` 3) []

main :: IO ()
main = runSketch (sketch "117-02 Not by colour alone" start02)
  { skBack = col board
  , skStart = \_ -> printSelfTest selfTest >> pure start02
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "color-vision" env (scene env w) >> pure w
      k -> pure (onEvent env ev k w) }

step :: Double -> World -> World
step dt w
  | not (auto w) = w
  | otherwise = w { clock = t, sight = phase t 2 4, extra = Extra (k == 1 || k == 3) (k == 1) (k == 1), cols0 = if k == 3 then fst best else setOf (floorI (t / 32) + (if k == 2 then 1 else 0)) }
  where { t = clock w + dt; k = phase t 8 4 }

flipEx :: Int -> Extra -> Extra
flipEx i e = case i of { 0 -> e { exForm = not (exForm e) }; 1 -> e { exDash = not (exDash e) }; _ -> e { exText = not (exText e) } }

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w
  | Just p <- clickOf env ev = case chipHit sights p of
      Just c -> m { sight = c }
      _ | Just i <- findIndex (inBox p) (exBoxes env) -> m { extra = flipEx i (extra w) }
        | otherwise -> w
  | otherwise = case k of
      Ch 'a' -> w { auto = not (auto w) }
      Ch 'r' -> start02
      Ch 'n' -> let s = (set0 w + 1) `mod` 3 in m { set0 = s, cols0 = setOf s }
      Ch 'b' -> m { cols0 = fst best }
      Ch 'f' -> m { extra = flipEx 0 (extra w) }
      Ch 'l' -> m { extra = flipEx 1 (extra w) }
      Ch 't' -> m { extra = flipEx 2 (extra w) }
      _ | digitOf k >= 1 && digitOf k <= 4 -> m { sight = digitOf k - 1 }
      _ -> w
  where m = w { auto = False }

sideBox :: Env -> Box
sideBox env = let w = envW env * 0.6 in (w + 50, 126, envW env - w - 80, envH env - 172)

rowH :: Env -> Float
rowH env = let (_, _, _, h) = sideBox env in min 28 ((h - 270) / 10)

exBoxes :: Env -> [Box]                       -- F・L・T の札
exBoxes env = [ (x + 16 + i2f i * ((w - 32) / 3), y + 74 + 10 * rowH env + 72, (w - 32) / 3 - 6, 30) | i <- [0 .. 2 :: Int] ]
  where (x, y, w, _) = sideBox env

scene :: Env -> World -> Picture
scene env w = view env
  [ boardBg env
  , hudTitle env "Not by colour alone" "1-4 vision   N colour set   B search for colours that stay apart   F station shapes   L line patterns   T letters   A auto   R restart   S save"
  , drawChips sights (sight w), drawMap w 30 126 (envW env * 0.6) (envH env - 172), drawPairs env w
  , note env "This vision model is a rough approximation. Screens and people differ; it is not anyone's actual view.", autoBadge env (auto w), drawSelfTest env ]

route :: Extra -> Int -> RGB -> [(Float, Float)] -> Picture     -- 路線の線（模様つき）
route e i c ps
  | not (exDash e) || null pat = Pictures (lineP 9 c ps : [ dotA 255 c a b 9 | (a, b) <- drop 1 (reverse (drop 1 ps)) ])
  | otherwise = Pictures [ if i == 2 then capSeg 255 9 c a b x y else seg 255 9 c a b x y | ((a, b), (x, y)) <- dashPts pat ps ]
  where pat = at' dashes i []

drawMap :: World -> Float -> Float -> Float -> Float -> Picture
drawMap w x y wd h = Pictures (
  [ sheet x y wd h ("Town bus map  (" ++ at' sights (sight w) "" ++ ")") coral
  , roundA 255 (sees (222, 232, 214)) 12 (mx + 5.5 * sx) (my + 0.3 * sy) (sx * 1.2) (sy * 1.5) ]
  ++ [ polyA 255 (sees (208, 224, 236)) [(rx i, ry i - 0.2 * sy), (rx (i + 1) + 0.4, ry (i + 1) - 0.2 * sy), (rx (i + 1) + 0.4, ry (i + 1) + 0.2 * sy), (rx i, ry i + 0.2 * sy)] | i <- [0 .. 19 :: Int] ]
  ++ [ route e i c (map at2 r) | (i, r, c) <- zip3 [0 ..] routes cs ]
  ++ concat [ [ stop i p 11 c | p <- map at2 r ] ++ [ Pictures [dotA 255 ink (a + 17) (b - 17) 24, say (at' letter i "") (a + 17) (b - 12) kami 14 C] | exText e, (a, b) <- map at2 (take 1 r ++ take 1 (reverse r)) ] | (i, r, c) <- zip3 [0 ..] routes cs ]
  ++ concat [ [route e i c [(lx, ly), (lx + 44, ly)], stop i (lx + 22, ly) 9 c, say ((if exText e then at' letter i "" ++ " " else "") ++ s) (lx + 52) (ly + 5) ink 14 L] | (i, s, c) <- zip3 [0 ..] lineName cs, let lx = x + 24 + i2f i * (wd - 40) / 5 ])
  where
    e = extra w
    sees = rgbOf . seen (sight w)
    cs = map sees (cols0 w)
    (mx, my, sx, sy) = (x + 40, y + 70, (wd - 90) / 9, (h - 170) / 6)
    at2 (a, b) = (mx + a * sx, my + b * sy)
    rx i = mx - 26 + i2f i * (wd - 30) / 20
    ry i = my + sy * (3.75 + 0.25 * sin (i2f i * 0.7))
    stop i (a, b) r c = markEdge (if exForm e then i else 0) a b r c kami
    ly = y + h - 44

drawPairs :: Env -> World -> Picture          -- 10 組 × 4 つの見え方：混ざる組にしるし
drawPairs env w = Pictures (
  [ sheet x y wd h "Differences of 10 pairs (dot = mixes)" mori, roundA 120 hima 5 (x0 + i2f (sight w) * cw) (y + 40) cw (44 + 10 * rh) ]
  ++ [ say s (x0 + (i2f k + 0.5) * cw) (y + 58) ink 14 C | (k, s) <- zip [0 :: Int ..] ["all 3", "no L", "no M", "no S"] ]
  ++ concat [ [ markShape i (x + 28) cy 9 (rgbOf a), markShape j (x + 54) cy 9 (rgbOf b), say (at' letter i "" ++ " - " ++ at' letter j "") (x + 72) (cy + 5) ink 14 L ]
              ++ concat [ [ if bad then markShape 0 (cx - 22) cy 6 (if ex then mori else aka) else Blank, say (fmtN g 0) (cx + 18) (cy + 5) (if bad then (if ex then mori else aka) else dimc) 14 R ] | s <- [0 .. 3], let { g = gap a b s; bad = g < limitE; cx = x0 + (i2f s + 0.5) * cw } ]
            | (q, ((i, a), (j, b))) <- ixs (pairs' (cols0 w)), let cy = yy + i2f q * rh + rh / 2 ]
  ++ [ sayFit (if ex then "Shape, pattern or letter tells them apart" else if tot > 0 then "Colour alone leaves pairs hard to tell apart" else "Colour alone keeps every pair apart") (x + 16) by (if ex || tot == 0 then okc else badc) 15 L (wd - 32)
     , sayFit ("hard to tell: " ++ joinWith ", " (map show n) ++ "  (vision 1-4)") (x + 16) (by + 24) ink 14 L (wd - 32) ]
  ++ [ Pictures [roundA 255 (if on then mori else (236, 230, 220)) 6 a b c d, sayFit s (a + c / 2) (b + 20) (if on then kami else ink) 14 C (c - 8)] | ((a, b, c, d), s, on) <- zip3 (exBoxes env) ["F shapes", "L patterns", "T letters"] [exForm e, exDash e, exText e] ]
  ++ [ sayBox ("B: of the 792 ways to pick 5 of 12 colours, the best nearest pair is " ++ fmtN (snd best) 0 ++ " apart (delta E). More colours come closer, so add signs other than colour.") (x + 16) (by + 96) (wd - 32) dimc ])
  where
    (x, y, wd, h) = sideBox env
    e = extra w
    ex = exForm e || exDash e || exText e
    (x0, cw, rh, yy) = (x + 122, (wd - 138) / 4, rowH env, y + 74)
    by = yy + 10 * rh + 34
    n = [ length (unclear (cols0 w) s e) | s <- [0 .. 3] ]
    tot = sum n

-- ---------- やってみよう ----------
-- 1. 色の組 1 で、「L がない」場合に混ざるのはどの 2 本？
-- 2. 形・模様・文字のうち、1 つだけ足すならどれ？ 遠くから見る駅の図なら？
-- 3. B の色でも、10 本の路線にしたらどうなる？
-- 4. ★ colSets に、好きな 5 色を入れて、混ざる組を数えよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("灰色は、どの見え方でも同じ灰色", and [ all (\v -> near v g 0.05) (toL (seen s (g, g, g))) | s <- ss, g <- [0, 40, 120, 200, 255] ])
  , ("2 回かけても同じ（1 つの面へ寄せる計算）", and [ near a b 1e-9 | s <- ss, let m = at' see s unitM, (r, q) <- zip (mulM m m) m, (a, b) <- zip (toL r) (toL q) ])
  , ("はたらく 2 種類の細胞の反応は変わらない", and [ k == s - 1 || near a b 1e-9 | s <- ss, c <- [(0.3, 0.5, 0.2), (0.7, 0.1, 0.4)], (k, (a, b)) <- ixs (zip (toL (mulV lms c)) (toL (mulV lms (mulV (at' see s unitM) c)))) ])
  , ("1 種類の細胞だけがちがう 2 色は、その細胞がないと同じ色になる", all hid ss)
  , ("色の組 1 には、3 種類がそろえば区別できるのに混ざる組がある", null (mixed c1 0) && not (null (mixed c1 1) && null (mixed c1 2)))
  , ("形・模様・文字のどれか 1 つを足すだけで、区別しにくい組は 0（何も足さないと残る）", and [ all (null . unclear c s) [Extra True False False, Extra False True False, Extra False False True] && length (unclear c s none) == length (mixed c s) | c <- colSets, s <- [0 .. 3] ] && not (null (unclear c1 1 none) && null (unclear c1 2 none)))
  , ("さがした 5 色は、くじで選んだどの 5 色よりも、近い組がはなれている", all (\p -> worstGap (map (\q -> at' pool q (0, 0, 0)) p) <= snd best + 1e-9) draws && near (worstGap (fst best)) (snd best) 1e-9 && snd best > limitE) ]
  where
    ss = [1, 2, 3]
    c1 = setOf 0
    none = Extra False False False
    hid s = let { d = mulV (invM lms) (toD [ if k == s - 1 then 1 else 0 | k <- [0 .. 2 :: Int] ]); m = maxOf (map abs (toL d)); side g = mapD (\v -> unlin (0.5 + g * v / m)) d; (a, b) = (side 0.25, side (-0.25)) } in gap a b s < 0.5 && gap a b 0 > limitE
    draws = withSeed 2 (replicateR 40 (fmap (take 5) (foldM (\p k -> fmap (\r -> let { j = k + r; (a, b) = (at' p k 0, at' p j 0) } in modifyAt k (const b) (modifyAt j (const a) p)) (rndInt (12 - k))) [0 .. 11 :: Int] [0 .. 4])))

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
-- ---- 色の計算（Double。sRGB は 0〜255）
type D3 = (Double, Double, Double)

d3 :: RGB -> D3
d3 (a, b, c) = (f2d a, f2d b, f2d c)

rgbOf :: D3 -> RGB
rgbOf (a, b, c) = (d2f a, d2f b, d2f c)

mapD :: (Double -> Double) -> D3 -> D3
mapD f (a, b, c) = (f a, f b, f c)

mixD :: D3 -> D3 -> Double -> D3              -- 2 色のあいだ
mixD (a, b, c) (d, e, f) t0 = (a + (d - a) * t, b + (e - b) * t, c + (f - c) * t)
  where t = clampv t0 0 1

rnd3 :: D3 -> D3                              -- 整数に丸める
rnd3 = mapD (i2d . jsRound)

linOf, unlin :: Double -> Double              -- 画面の数 → 光の強さ、その逆
linOf v0 = let v = v0 / 255 in if v <= 0.04045 then v / 12.92 else ((v + 0.055) / 1.055) ** 2.4
unlin v0 = let v = clampv v0 0 1 in 255 * (if v <= 0.0031308 then 12.92 * v else 1.055 * v ** (1 / 2.4) - 0.055)

lumOf :: D3 -> Double                         -- 相対輝度 0〜1
lumOf (r, g, b) = 0.2126 * linOf r + 0.7152 * linOf g + 0.0722 * linOf b

ratioL :: Double -> Double -> Double          -- 輝度どうしの比
ratioL p q = (max p q + 0.05) / (min p q + 0.05)

ratioOf :: D3 -> D3 -> Double                 -- コントラスト比 1〜21
ratioOf a b = ratioL (lumOf a) (lumOf b)

labOf :: D3 -> D3                             -- CIELAB（D65）
labOf (r0, g0, b0) = (116 * y - 16, 500 * (x - y), 200 * (y - z))
  where
    (r, g, b) = (linOf r0, linOf g0, linOf b0)
    f t = if t > 216 / 24389 then t ** (1 / 3) else (t * 24389 / 27 + 16) / 116
    x = f ((0.4124564 * r + 0.3575761 * g + 0.1804375 * b) / 0.9504700)
    y = f (0.2126729 * r + 0.7151522 * g + 0.0721750 * b)
    z = f ((0.0193339 * r + 0.1191920 * g + 0.9503041 * b) / 1.0888300)

gapLab :: D3 -> D3 -> Double
gapLab (a, b, c) (d, e, f) = sqrt ((a - d) * (a - d) + (b - e) * (b - e) + (c - f) * (c - f))

dE :: D3 -> D3 -> Double                      -- 色の差
dE a b = gapLab (labOf a) (labOf b)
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
