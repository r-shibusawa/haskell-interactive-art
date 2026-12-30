-- ============================================
-- 07 木を四角で ─ 分野 → 本 と枝分かれした数を、四角を分けて見せる（シュナイダーマンのツリーマップ 1992）。面積が、貸出の数に比例する。
-- どの分け方でも面積は同じ。ちがうのは細長さ。1 はたて・よこを交互にうすく切る。2 は、辺の比が 1 に近くなるように、列を作りながらつめる（ブルルスら 2000 の方法）。
-- 細長さ = 長い辺 ÷ 短い辺（1 が正方形）。細長い四角は、面積をくらべにくく、名前も入らない。
-- 1〜3 分け方　← → 本の数　N 新しい木　T 1 週間後（数が少し変わる）　クリック 分野へ入る・出る　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Exception (evaluate)
import Control.Monad (when)
import Data.Bits (shiftR, xor, (.|.))
import qualified Data.IntMap.Strict as IM
import Data.List (foldl', sortBy)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Ord (comparing)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32, Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

wayNames, fields :: [String]
wayNames = ["slice, turn by turn", "close to squares", "all vertical slices"]
fields = ["stories", "nature", "history", "life", "arts", "maps"]

tints :: [RGB]
tints = [enji, leafc, aizome, brass, fuji, (84, 140, 140)]

type Win = (Double, Double, Double, Double)   -- 左・上・幅・高さ
data Leaf = Leaf { ident :: !Int, weight :: !Double }              -- 番号と、貸出の数
data Field = Field { kids :: ![Leaf], self :: !Leaf }              -- 1 つの分野：本たちと、分野そのもの（合計）
data Tile = Tile { tid, tg :: !Int, tw :: !Double, tr :: !Win }    -- 本の番号、分野、数、四角

fieldOf :: Int -> [Leaf] -> Field
fieldOf i ks = Field ks (Leaf i (sumOf (map weight ks)))

makeTree :: Int -> Int -> [Field]             -- 6 つの分野に、それぞれ m 冊くらい。人気はかたよる（対数正規分布）
makeTree s m = withSeed (300 + s * 13 + m) (mapM (\i -> do
  k <- rndInt 5
  zs <- replicateR (max 2 (m - 2 + k)) randn
  pure (fieldOf i [ Leaf (i * 100 + q) (exp (1.1 * z) * 20) | (q, z) <- ixs zs ])) [0 .. 5])

nextWeek :: Int -> [Field] -> [Field]
nextWeek s t = withSeed (5000 + s) (mapM (\f -> fmap (fieldOf (ident (self f))) (mapM (\k -> fmap (\z -> k { weight = weight k * exp (0.22 * z) }) randn) (kids f))) t)

-- ---- 四角の分け方。数に比例した面積で、箱を分ける
slice :: Bool -> [Leaf] -> Win -> [(Leaf, Win)]
slice vert items (x, y, w, h) = [ (q, if vert then (x + w * p, y, w * u, h) else (x, y + h * p, w, h * u)) | (q, u, p) <- zip3 items us (scanl (+) 0 us) ]
  where { tot = sumOf (map weight items); us = [ weight q / tot | q <- items ] }

squarify :: [Leaf] -> Win -> [(Leaf, Win)]
squarify items (x0, y0, w0, h0) = go (sortBy (comparing (\q -> (negate (weight q), ident q))) items) x0 y0 w0 h0
  where
    k = w0 * h0 / sumOf (map weight items)    -- 1 あたりの面積
    go rest x y w h = case rest of
      [] -> []
      (q0 : more) ->
        let side = min w h
            worst lastW s = max (side * side * weight q0 * k / (s * s)) (s * s / (side * side * lastW * k))     -- 列の中の、いちばん細長い比
            grow n lastW s qs = case qs of    -- もう 1 つ入れて悪くならないなら、入れる
              (q : qs') | worst (weight q) (s + weight q * k) <= worst lastW s -> grow (n + 1) (weight q) (s + weight q * k) qs'
              _ -> (n, s)
            (rowN, total) = grow (1 :: Int) (weight q0) (weight q0 * k) more
            thick = total / side
            (row, left) = splitAt rowN rest
            lens = [ weight q * k / thick | q <- row ]
            put p len = if w >= h then (x, y + p, thick, len) else (x + p, y, len, thick)
        in zip row (zipWith put (scanl (+) 0 lens) lens) ++ (if w >= h then go left (x + thick) y (w - thick) h else go left x (y + thick) w (h - thick))

split :: Int -> Int -> [Leaf] -> Win -> [(Leaf, Win)]          -- way = 分け方、deep = 木の深さ
split way deep = if way == 1 then squarify else slice (way == 2 || even deep)

layout :: Int -> [Field] -> Win -> [Tile]
layout way t b = sortBy (comparing tid) [ Tile (ident q) (ident g) (weight q) r | (g, box') <- split way 0 (map self t) b, f <- t, ident (self f) == ident g, (q, r) <- split way 1 (kids f) box' ]

thin :: Win -> Double
thin (_, _, w, h) = max (w / h) (h / w)

worstThin, meanThin :: [Tile] -> Double       -- いちばん細長い、面積の重みをつけた平均
worstThin l = maxOf (map (thin . tr) l)
meanThin l = sumOf [ thin (tr q) * tw q | q <- l ] / sumOf (map tw l)

moveOf :: Win -> [Tile] -> [Tile] -> Double   -- 四角の中心が、平均どれだけ動いたか（対角線を 1 として）
moveOf (_, _, bw, bh) a b = meanOf [ sqrt ((x + w / 2 - p - r / 2) ^ (2 :: Int) + (y + h / 2 - q - s / 2) ^ (2 :: Int)) | (u, v) <- zip a b, let { (x, y, w, h) = tr u; (p, q, r, s) = tr v } ] / sqrt (bw * bw + bh * bh)

data World = World { auto :: !Bool, way, many, seed, week, inside :: !Int, tree :: ![Field], now, from, to :: ![Tile], mixT, clock :: !Double, moved :: ![Double] }

start07 :: Env -> World
start07 env = relay env True (World True 0 8 1 0 (-1) (makeTree 1 8) [] [] [] 1 0 [0, 0, 0])

area :: Env -> Win
area env = (30, 124, f2d (envW env) * 0.68, f2d (envH env) - 170)

shownT :: World -> [Field]                    -- いま見えている枝（全体か、1 つの分野）
shownT w = if inside w < 0 then tree w else take 1 (drop (inside w) (tree w))

relay :: Env -> Bool -> World -> World        -- 並べなおす。jump でなければ、いまの場所から動かす
relay env jump w = w { from = [ q { tr = IM.findWithDefault (seedOf (tr q)) (tid q) old } | q <- l ], to = l, now = if jump then l else now w, mixT = if jump then 1 else 0 }
  where
    l = layout (way w) (shownT w) (area env)
    old = IM.fromList [ (tid q, tr q) | q <- now w ]
    seedOf (x, y, a, b) = (x + a / 2, y + b / 2, 0.01, 0.01)

weekLater :: Env -> World -> World
weekLater env w = relay env False w { tree = t, week = k, moved = [ moveOf b (layout i (tree w) b) (layout i t b) | i <- [0 .. 2] ] }
  where { k = week w + 1; t = nextWeek k (tree w); b = area env }

main :: IO ()
main = runSketch (sketch "114-07 A tree as rectangles" (World True 0 8 1 0 (-1) [] [] [] [] 1 0 [0, 0, 0]))
  { skBack = col yoru
  , skStart = \env -> printSelfTest selfTest >> evaluate (start07 env)
  , skStep = \env dt w -> evaluate (step env (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "treemap" env (scene env w) >> pure w
      k -> evaluate (onEvent env ev k w) }

step :: Env -> Double -> World -> World
step env dt w0 = length moving `seq` w2 { now = moving }
  where
    c = clock w0 + dt
    (a, b) = (floorI (clock w0 / 2.6), floorI (c / 2.6))
    w1 | not (auto w0) = w0
       | a == b = w0 { clock = c }
       | otherwise = demo (b `mod` 7) w0 { clock = c }
    demo k w = case k of
      1 -> relay env False w { way = 1 }
      2 -> weekLater env w
      3 -> relay env False w { inside = 2 }
      4 -> relay env False w { inside = -1 }
      5 -> relay env False w { way = 2 }
      6 -> relay env False w { way = 0 }
      _ -> relay env False w { seed = seed w + 1, tree = makeTree (seed w + 1) (many w) }
    w2 = w1 { mixT = min 1 (mixT w1 + dt / 0.8) }
    u = smooth01 (mixT w2)
    moving = if u >= 1 then to w2 else zipWith (\p q -> let { (x, y, p3, p4) = tr p; (x', y', q3, q4) = tr q; f s t = s + (t - s) * u } in q { tr = (f x x', f y y', f p3 q3, f p4 q4) }) (from w2) (to w2)

boxF :: Win -> Box
boxF (x, y, w, h) = (d2f x, d2f y, d2f w, d2f h)

scene :: Env -> World -> Picture
scene env w = view env (
  [ yoruBg env, hudTitle env "A tree as rectangles (treemap)" "1-3 how to split   LEFT RIGHT number of books   N new tree   T one week later   click: enter or leave a field   A auto   R restart   S save"
  , drawChips wayNames (way w) 30 84, sheet (x - 5) (y - 5) (bw + 10) (bh + 10) "" ]
  ++ map tile (now w) ++ map field (shownT w)
  ++ [ frameBox 255 3 hoshi (boxF (tr q)) | Just q <- [hot] ]
  ++ [ side env w hot, note env dimy "area = number of loans (synthetic). Areas stay the same however we split.", autoBadge env (auto w), drawSelfTest env ])
  where
    (x, y, bw, bh) = boxF (area env)
    hot = foldl' (\r q -> if inBox (mouseP env) (boxF (tr q)) then Just q else r) Nothing (now w)
    tile q
      | rw < 0.5 || rh < 0.5 = Blank
      | otherwise = Pictures [ flatBox 255 (mixCol (at' tints (tg q) enji) (if odd v then kami else ink) (0.05 + i2d v * 0.045)) r, Color (col kami) (poly [(rx, ry), (rx + rw, ry), (rx + rw, ry + rh), (rx, ry + rh)])
          , if rw > 48 && rh > (if corner then 48 else 26) then Pictures [ boxA 60 (255, 246, 224) (rx + 4) (ry + 4) 3 (rh - 8), say (show (jsRound (tw q))) (rx + 13) (ry + rh - 8) hoshi 14 L ] else Blank ]
      where { r@(rx, ry, rw, rh) = boxF (tr q); v = (tid q * 37) `mod` 5; corner = tid q `mod` 100 == 0 || any (\(p, s, _, _) -> abs (p - rx) < 60 && abs (s - ry) < 30) tops }   -- 分野の名前と重なる四角には、数を書かない
    tops = [ boxF r | (_, r) <- split (way w) 0 (map self (shownT w)) (area env) ]
    field f
      | null rs = Blank
      | otherwise = Pictures (frameBox 255 5 kami (a, b, c - a, d - b) : [ Pictures [roundA 200 ink 5 (a + 5) (b + 5) nw 24, say nm (a + 14) (b + 22) hoshi 15 L] | c - a > nw + 8 && d - b > 30 ])
      where
        rs = [ boxF (tr q) | q <- now w, tg q == ident (self f) ]
        (a, b) = (foldl' min 1e9 [ p | (p, _, _, _) <- rs ], foldl' min 1e9 [ p | (_, p, _, _) <- rs ])
        (c, d) = (foldl' max 0 [ p + q | (p, _, q, _) <- rs ], foldl' max 0 [ p + q | (_, p, _, q) <- rs ])
        nm = at' fields (ident (self f)) ""
        nw = textW nm 15 + 18

side :: Env -> World -> Maybe Tile -> Picture
side env w hot = Pictures (
  [ sheet x y sw h "Thinness (long side / short side)", sayFit "bar: mean    numbers: mean / thinnest" (x + 16) (y + 48) dimc 14 L (sw - 32) ]
  ++ concat [ [ say (show (k + 1) ++ " " ++ nm) (x + 16) yy (if on then enji else ink) 14 L, hbar (x + 16) (yy + 9) (sw - 152) 13 (log m / log 40) (if on then brass else aizome), say (fmtN m 1 ++ " / " ++ fmtN (worstThin l) 0) (x + sw - 14) (yy + 21) ink 14 R ]
            | (k, nm) <- ixs wayNames, let { l = layout k (shownT w) (area env); m = meanThin l; on = k == way w; yy = y + 78 + i2f k * 50 } ]
  ++ [ seg 255 1 linec (x + 16) (y2 - 22) (x + sw - 16) (y2 - 22), say "How far tiles moved in a week" (x + 16) y2 ink 14 L, say "(screen diagonal = 100)" (x + 16) (y2 + 20) dimc 14 L ]
  ++ concat [ [ say (show (k + 1)) (x + 16) yy (if on then enji else ink) 14 L, hbar (x + 34) (yy - 10) (sw - 126) 11 (m / 0.12) (if on then brass else aizome), say (if week w > 0 then fmtN (m * 100) 1 else "press T") (x + sw - 14) yy ink 14 R ]
            | (k, m) <- ixs (moved w), let { on = k == way w; yy = y2 + 48 + i2f k * 26 } ]
  ++ [ sayBox "Squarer tiles are easier to read, but they are placed in order of size, so they jump more when the numbers change." (x + 16) (y2 + 144) (sw - 32) dimc ]
  ++ case hot of
       Just q -> [ say ("one book, " ++ at' fields (tg q) "" ++ ": " ++ show (jsRound (tw q)) ++ " loans") (x + 16) (y + h - 44) enji 14 L, say (fmtN (100 * tw q / sumOf (map (weight . self) (tree w))) 1 ++ " % of all   thinness " ++ fmtN (thin (tr q)) 1) (x + 16) (y + h - 20) ink 14 L ]
       Nothing -> [])
  where
    (ax, ay, aw, ah) = boxF (area env)
    (x, y, h) = (ax + aw + 26, ay - 5, ah + 10)
    sw = envW env - x - 30
    y2 = y + 250

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start07 env
  ArrR -> grow 3
  ArrL -> grow (-3)
  Ch 'n' -> let s = seed w + 1 in hand w { seed = s, week = 0, tree = makeTree s (many w) }
  Ch 't' -> weekLater env w { auto = False }
  _ | d >= 1 && d <= 3 -> hand w { way = d - 1 }
  _ -> case ev of
    EventResize _ -> relay env True w
    _ | Just p <- clickOf env ev, Just c <- chipHit wayNames 30 84 p -> hand w { way = c }
      | Just p <- clickOf env ev, inBox p (boxF (area env)) -> hand w { inside = case [ tg q | q <- now w, inBox p (boxF (tr q)) ] of { (g : _) | inside w < 0 -> g; _ -> -1 } }
    _ -> w
  where
    d = digitOf k
    hand q = relay env False q { auto = False }
    grow q = let m = clampI (many w + q) 2 26 in hand w { many = m, tree = makeTree (seed w) m }

-- ---------- やってみよう ----------
-- 1. 1 と 2 で、同じ本の四角をさがそう。どちらが見つけやすい？
-- 2. T を何度も押すと、どの分け方がいちばん動く？
-- 3. → で本を増やすと、名前や数の入る四角はどれだけ残る？
-- 4. ★ makeTree の 1.1 を 0 にすると（人気が同じ）、2 はどう並ぶ？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("四角の面積は、どの分け方でも数に比例", and [ near (rw * rh / (bw * bh)) (tw q / tot) 1e-9 | (_, _, tot, ls) <- cases, l <- ls, q <- l, let (_, _, rw, rh) = tr q ])
  , ("四角は重ならず、すき間もなく、箱をうめる", and [ near (sumOf [ rw * rh | q <- l, let (_, _, rw, rh) = tr q ]) (bw * bh) 1e-3 && all inBox' l | (_, _, _, ls) <- cases, l <- ls ] && and [ apart (tr p) (tr q) | (_, _, _, ls) <- cases, let l = at' ls 1 [], (i, p) <- ixs l, q <- drop (i + 1) l ])
  , ("60 本の木すべてで、2 の「いちばん細長い」は 1 以下", and [ worstThin (at' ls 1 []) <= worstThin (at' ls 0 []) | (_, _, _, ls) <- cases ])
  , ("60 本の木すべてで、2 の平均の細長さは 1 より小さい", and [ meanThin (at' ls 1 []) < meanThin (at' ls 0 []) | (_, _, _, ls) <- cases ])
  , ("同じ数 4 つを正方形に入れると、4 つの正方形", and [ near (thin r) 1 1e-9 | (_, r) <- squarify [ Leaf i 1 | i <- [0 .. 3] ] (0, 0, 10, 10) ])
  , ("数が少し変わると、2 のほうが 1 より平均して大きく動く", jumpOf 1 > jumpOf 0)
  , ("どの分け方でも、同じ本が 1 回ずつ", let { t = makeTree 2 8; z k = map tid (layout k t b) } in z 0 == z 1 && z 1 == z 2) ]
  where
    b@(_, _, bw, bh) = (0, 0, 870, 630)
    cases = [ (s, m, sumOf (map (weight . self) t), [ layout k t b | k <- [0 .. 2] ]) | s <- [1 .. 20 :: Int], m <- [4, 8, 20 :: Int], let t = makeTree s m ]
    inBox' q = let (x, y, w, h) = tr q in x >= -1e-6 && y >= -1e-6 && x + w <= bw + 1e-6 && y + h <= bh + 1e-6
    apart (x, y, w, h) (p, q, r, s) = not (min (x + w) (p + r) - max x p > 1e-6 && min (y + h) (q + s) - max y q > 1e-6)
    jumpOf k = sumOf [ moveOf b (layout k t b) (layout k (nextWeek s t) b) | s <- [1 .. 20], let t = makeTree s 8 ]

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（夜の図書館：紺の夜、羊皮紙、真ちゅう、若葉）
type RGB = (Float, Float, Float)

yoru, kami, ink, hoshi, brass, leafc, enji, aizome, fuji, dimc, dimy, gold, linec, panelc, okc, badc :: RGB
yoru = (18, 26, 46)                           -- 背景の夜
kami = (245, 237, 218)                        -- 紙
ink = (26, 34, 56)                            -- 紙の上の文字
hoshi = (248, 238, 212)                       -- 夜の上の文字
brass = (190, 138, 48)
leafc = (92, 146, 84)
enji = (184, 80, 66)
aizome = (70, 116, 170)
fuji = (138, 102, 152)
dimc = (104, 98, 94)                          -- 紙の上のうすい文字
dimy = (176, 184, 198)                        -- 夜の上のうすい文字
gold = (236, 196, 110)
linec = (214, 202, 174)
panelc = (252, 247, 234)
okc = (146, 208, 134)
badc = (255, 130, 110)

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

-- 夜の図書館：うすい本棚の影と、右上のランプの明かり（1 回だけ作って、画面の大きさにのばす）
yoruBg :: Env -> Picture
yoruBg env = Translate (envW env / 2) (envH env / 2) (Scale (envW env / 320) (negate (envH env) / 200) nightWall)

nightWall :: Picture
nightWall = pixelImage 320 200 1 shade
  where
    books = scanl (\(_, b, _, _) i -> let w = 10 + (i * 37) `mod` 11 in (b, b + w, 46 + (i * 53) `mod` 34, 0.012 + i2d ((i * 29) `mod` 5) * 0.005)) (0, 0, 0, 0) [0 .. 130 :: Int]
    cols = V.generate 320 (\px -> let x = px * 4 + 2 in listToMaybe [ (h, a) | (l, r, h, a) <- books, x >= l, x < r - 2 ])
    shade px py = (q r3, q g3, q b3)
      where
        y = py * 4 + 2
        up = (900 - y) `mod` 100              -- 棚の板からの高さ
        c1 = case cols V.! px of { Just (h, a) | up < h -> mixCol yoru (255, 240, 210) a; _ -> yoru }
        d = sqrt ((i2d px * 4 + 2 - 1100.8) ** 2 + (i2d y + 40) ** 2) / 768
        (r3, g3, b3) = mixCol c1 (250, 206, 120) (0.2 * max 0 (1 - d))
        q v = fromIntegral (jsRound (f2d v)) :: Word8

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ boxA 255 brass 0 18 12 28, say t 30 41 hoshi 21 L, sayFit s 30 70 dimy 14 L (envW env - 60) ]

note :: Env -> RGB -> String -> Picture       -- 左下の 1 行
note env c s = sayFit s 30 (envH env - 14) c 14 L (envW env - 450)

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 222) (envH env - 14) (if on then gold else dimy) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> Picture     -- 1 枚の紙（最後は見出し）
sheet x y w h ttl = Pictures [ roundA 60 (0, 0, 0) 8 (x + 4) (y + 5) w h, roundA 255 kami 8 x y w h, if null ttl then Blank else sayFit ttl (x + 16) (y + 25) ink 14 L (w - 26) ]

type Box = (Float, Float, Float, Float)       -- 左・上・幅・高さ

inBox :: (Float, Float) -> Box -> Bool        -- 点が四角の中か
inBox (mx, my) (x, y, w, h) = mx >= x && my >= y && mx < x + w && my < y + h

mouseP :: Env -> (Float, Float)               -- いまのマウスの位置（p5.js の mouseX, mouseY）
mouseP env = mouseXY env (envMouse env)

flatBox :: Float -> RGB -> Box -> Picture     -- 塗った四角（かどはまるくない）
flatBox a c (x, y, w, h) = Color (colA a c) (Polygon [(x, y), (x + w, y), (x + w, y + h), (x, y + h)])

cutBox :: Box -> Box -> Maybe Box             -- 四角どうしの重なり
cutBox (x, y, w, h) (p, q, r, s) = let { l = max x p; t = max y q; e = min (x + w) (p + r); b = min (y + h) (q + s) } in if e > l && b > t then Just (l, t, e - l, b - t) else Nothing

frameBox :: Float -> Float -> RGB -> Box -> Picture     -- 四角の枠（透明度、太さ）
frameBox a wt c (x, y, w, h) = Color (colA a c) (Pictures [ Polygon [(p, q), (p + r, q), (p + r, q + s), (p, q + s)] | (p, q, r, s) <- [(x - k, y - k, w + wt, wt), (x - k, y + h - k, w + wt, wt), (x - k, y + k, wt, h - wt), (x + w - k, y + k, wt, h - wt)] ])
  where k = wt / 2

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
drawChips items sel x y = Pictures [ Pictures [ roundA 255 (if i == sel then brass else (44, 56, 86)) 14 l t w h, say (show (i + 1) ++ " " ++ s) (l + 12) (t + 19) (if i == sel then ink else hoshi) 14 L ] | (i, (s, (l, t, w, h))) <- ixs (zip items (chipBoxes items x y)) ]

chipHit :: [String] -> Float -> Float -> (Float, Float) -> Maybe Int     -- クリックした札
chipHit items x y p = listToMaybe [ i | (i, b) <- ixs (chipBoxes items x y), inBox p b ]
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
