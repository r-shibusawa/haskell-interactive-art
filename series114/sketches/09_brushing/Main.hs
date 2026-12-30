-- ============================================
-- 09 つながる図 ─ 260 冊の合成の本に、4 つの数（厚さ・大きさ・人気・借りる日数）がある。1 つの図で四角くなでると、同じ本がほかの図でも光る。
-- 植えた秘密：2 つの群れがあり、片方は「人気なほど長く借りる」、もう片方は「人気なほど早く返す」。全体では打ち消しあって、関係がないように見える。
-- 自動のなで方は、左の図を 2 つに分ける計算（k 平均法）で決める。植えた答えは使わない。
-- ドラッグ 図の上をなでる　1〜3 自動のなで方をえらぶ　X はずす　N 新しいデータ　T 植えた答え　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Exception (evaluate)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32, Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

varNames :: [String]
varNames = ["thickness", "size", "popularity", "days kept"]

nA, nB :: Int
nA = 140                                      -- ★ 2 つの群れの本の数
nB = 120

slope0 :: Double
slope0 = 0.85                                 -- ★ 植えた相関の強さ（片方は +、片方は −）

type Row = [Double]                           -- 1 冊 = 4 つの数（どれも 0〜1）
data Brush = Brush { bv, ba :: !Int, bx0, bx1, by0, by1 :: !Double }       -- なでた四角：図の番号、ものさしの番号（図 2 のとき）、範囲

makeData :: Int -> Double -> [(Row, Int)]     -- 群れは、厚さ・大きさの場所と、人気・日数の関係の向きがちがう
makeData s slope = withSeed (1200 + s) (mapM one [0 .. nA + nB - 1])
  where
    one i = do
      let { g = if i < nA then 0 else 1; (cx, cy) = if g == 1 then (0.64, 0.36) else (0.35, 0.65); way = if g == 1 then -1 else 1 }
      a <- randn
      e <- randn
      p <- randn
      q <- randn
      let b = way * slope * a + sqrt (1 - slope * slope) * e
      pure (forceD (map (\v -> clampv v 0.01 0.99) [cx + 0.075 * p, cy + 0.075 * q, 0.5 + 0.14 * a, 0.5 + 0.14 * b]), g)

val :: Row -> Int -> Double
val q a = at' q a 0

-- ---- なでる：どの図でも、同じ 1 本の「選ばれた」列を使う
inside :: Maybe Brush -> Row -> Bool
inside mb q = case mb of
  Nothing -> True
  Just b | bv b == 2 -> val q (ba b) >= by0 b && val q (ba b) <= by1 b
         | otherwise -> let { u = val q (bv b * 2); t = val q (bv b * 2 + 1) } in u >= bx0 b && u <= bx1 b && t >= by0 b && t <= by1 b

corOf :: [Row] -> Maybe Double                -- 人気と借りる日数の相関（3 冊以下なら、なし）
corOf ps = if length ps > 3 then Just (corrOf (map (`val` 2) ps) (map (`val` 3) ps)) else Nothing

-- ---- 自動：厚さと大きさを k 平均法（k = 2）で 2 つに分け、群れを囲む四角を作る
twoGroups :: [Row] -> [Int]
twoGroups d = case d of
  [] -> []
  (q0 : rest) -> let far = foldl' (\p q -> if dist q (xy q0) > dist p (xy q0) then q else p) q0 rest in go (30 :: Int) (xy q0) (xy far)
  where
    xy q = (val q 0, val q 1)
    dist q (x, y) = sqrt ((val q 0 - x) * (val q 0 - x) + (val q 1 - y) * (val q 1 - y))
    go n c0 c1 | n <= 1 = lab
               | otherwise = go (n - 1) (centre 0 c0) (centre 1 c1)
      where
        lab = [ if dist q c0 <= dist q c1 then 0 else 1 | q <- d ]
        centre k c = let p = [ q | (q, l) <- zip d lab, l == k ] in if null p then c else (meanOf (map (`val` 0) p), meanOf (map (`val` 1) p))

autoBrush :: [Row] -> [Int] -> Int -> Brush
autoBrush d lab k = Brush 0 0 (fst (r 0)) (snd (r 0)) (fst (r 1)) (snd (r 1))
  where r a = let { v = [ val q a | (q, l) <- zip d lab, l == k ]; m = meanOf v; s = sqrt (varOf v) } in (m - 2.4 * s, m + 2.4 * s)

data World = World
  { auto, shown :: !Bool, seed :: !Int, clock :: !Double, rows :: ![Row], truth, labs :: ![Int], brush :: !(Maybe Brush)
  , lit :: ![Bool], glow :: !Sig, from :: !(Maybe (Int, Double, Double)) }

start09 :: World
start09 = load (World True False 1 0 [] [] [] Nothing [] U.empty Nothing)

load :: World -> World
load w = setBrush Nothing w { rows = d, truth = map snd dat, labs = lab, glow = U.replicate (length d) 0, from = Nothing }
  where { dat = makeData (seed w) slope0; d = map fst dat; lab = twoGroups d }

setBrush :: Maybe Brush -> World -> World
setBrush b w = w { brush = b, lit = map (inside b) (rows w) }

demo :: Int -> World -> World
demo k w = setBrush (Just (if k < 2 then autoBrush (rows w) (labs w) k else Brush 1 0 0.62 0.99 0.55 0.99)) w

main :: IO ()
main = runSketch (sketch "114-09 Linked views" start09)
  { skBack = col yoru
  , skStart = \_ -> printSelfTest selfTest >> evaluate start09
  , skStep = \_ dt w -> evaluate (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "brushing" env (scene env w) >> pure w
      k -> evaluate (onEvent env ev k w) }

step :: Double -> World -> World
step dt w0 = w { glow = U.zipWith (\f s -> f + ((if s then 1 else 0) - f) * e) (glow w) (U.fromList (lit w)) }
  where
    e = ease dt 0.07
    c = clock w0 + dt
    t = fmod c 16
    w | not (auto w0) = w0
      | t < 1.5 = setBrush Nothing w0 { clock = c }
      | t < 5.5 = let { b = autoBrush (rows w0) (labs w0) 0; u = smooth01 ((t - 1.5) / 1.6) } in setBrush (Just b { bx1 = bx0 b + (bx1 b - bx0 b) * u, by1 = by0 b + (by1 b - by0 b) * u }) w0 { clock = c }
      | t < 9 = demo 1 w0 { clock = c }
      | t < 12.5 = demo 2 w0 { clock = c }
      | otherwise = let u = (t - 12.5) / 3.5 in setBrush (Just (Brush 2 0 0 0 (0.15 + 0.5 * u) (0.33 + 0.5 * u))) w0 { clock = c }

views :: Env -> [Box]                         -- 3 つの図の場所
views env = [(30, y, w, h), (50 + w, y, w, h), (30, y2, 2 * w + 20, envH env - y2 - 40)]
  where { y = 84; w = (envW env * 0.74 - 50) / 2; h = (envH env - 150) * 0.54; y2 = y + h + 18 }

plotOf :: Env -> Int -> G
plotOf env v
  | v < 2 = G { gx = x + 34, gy = y + 40, gw = w - 54, gh = h - 76, gx0 = 0, gx1 = 1, gy0 = 0, gy1 = 1 }
  | otherwise = G { gx = x + 70, gy = y + 58, gw = w - 140, gh = h - 84, gx0 = 0, gx1 = 3, gy0 = 0, gy1 = 1 }
  where (x, y, w, h) = at' (views env) v (0, 0, 1, 1)

scene :: Env -> World -> Picture
scene env w = view env (
  [ yoruBg env, hudTitle env "Linked views" "drag: brush a view   1-3 automatic brushes   X clear   N new data   T planted answer   A auto   R restart   S save" ]
  ++ [ sheet x y bw h s | ((x, y, bw, h), s) <- zip (views env) ["thickness and size", "popularity and days kept", "four scales (one line = one book)"] ]
  ++ [ scatter env w 0, scatter env w 1, parallel env w ] ++ [ brushed (plotOf env (bv b)) b | Just b <- [brush w] ]
  ++ [ side env w, note env dimy "All values are synthetic (each rescaled to 0-1).", autoBadge env (auto w), drawSelfTest env ])
  where
    brushed g b = let (l, r) = if bv b == 2 then (gX g (i2d (ba b)) - 13, gX g (i2d (ba b)) + 13) else (gX g (bx0 b), gX g (bx1 b))
                      q = (l, gY g (by1 b), r - l, gY g (by0 b) - gY g (by1 b)) in Pictures [flatBox 40 brass q, frameBox 255 2.5 brass q]

layered :: World -> (Row -> Double -> RGB -> Picture) -> [Picture]         -- 光っていない本を先に、光っている本を上にかく
layered w f = [ f q u (mixCol (176, 170, 156) c u) | top <- [False, True], (i, q, t) <- zip3 [0 ..] (rows w) (truth w), let { u = glow w U.! i; c = if shown w then (if t == 1 then leafc else aizome) else enji }, (u > 0.5) == top ]

scatter :: Env -> World -> Int -> Picture
scatter env w v = Pictures (
  [ boxA 255 panelc (gx g) (gy g) (gw g) (gh g), frameR 1 linec 0 (gx g) (gy g) (gw g) (gh g), say (at' varNames (v * 2) "" ++ " >") (gx g + gw g) (gy g + gh g + 20) dimc 14 R
  , turnAt (gx g - 10) (gy g + 4) (-pi / 2) [say (at' varNames (v * 2 + 1) "" ++ " >") 0 0 dimc 14 R] ]
  ++ layered w (\q u c -> dotA (255 * d2f (0.35 + 0.55 * u)) c (gX g (val q (v * 2))) (gY g (val q (v * 2 + 1))) (6 + 4.8 * d2f u)))
  where g = plotOf env v

parallel :: Env -> World -> Picture           -- 4 本のものさし：1 冊が 1 本の折れ線
parallel env w = Pictures (
  layered w (\q u c -> linePA (255 * d2f (0.16 + 0.34 * u)) (1 + 0.6 * d2f u) c [ (gX g (i2d a), gY g v) | (a, v) <- ixs q ])
  ++ concat [ [ seg 255 2 ink x (gy g) x (gy g + gh g), say s x (gy g - 9) ink 14 C ] | (a, s) <- ixs varNames, let x = gX g (i2d a) ])
  where g = plotOf env 2

side :: Env -> World -> Picture
side env w = Pictures (
  [ sheet x y sw h "highlighted books", say (show (length some)) (x + 16) (y + 66) enji 32 L, say ("of " ++ show (length (rows w))) (x + 92) (y + 64) dimc 15 L, say "correlation: popularity, days" (x + 16) (y + 106) ink 14 L ]
  ++ concat [ [ say s (x + 16) yy c 14 L, say (maybe "(too few)" (\v -> (if v >= 0 then "+" else "") ++ fmtN v 2) mv) (x + sw - 16) yy c 16 R, roundA 255 linec 6 (m - l) (yy + 9) (2 * l) 12
              , case mv of { Just v -> let q = l * d2f v in flatBox 255 c (min m (m + q), yy + 9, abs q, 12); Nothing -> Blank }, seg 255 1.5 ink m (yy + 5) m (yy + 25) ]
            | (k, (s, mv, c)) <- ixs [("all books", whole, dimc), ("highlighted", part, enji)], let yy = y + 134 + i2f k * 52 ]
  ++ [ sayBox (case brush w of
         Nothing -> "Over all books, popularity and days seem unrelated."
         Just _ | maybe 0 abs part > 0.6 && maybe 0 abs whole < 0.25 -> "A relation hidden in the whole appears inside a group. Its direction differs by group."
                | otherwise -> "Look where the chosen books are in the other views.") (x + 16) (y + 256) (sw - 32) ink
     , seg 255 1 linec (x + 16) (yb - 20) (x + sw - 16) (yb - 20) ]
  ++ (if shown w then [ say "blue = planted group 1" (x + 16) (yb + 4) aizome 14 L, say "green = planted group 2" (x + 16) (yb + 28) leafc 14 L, say ("automatic split: " ++ fmtN (100 * max ok (1 - ok)) 0 ++ " % right") (x + 16) (yb + 54) ink 14 L ]
      else [ sayBox "T: show the two planted groups in color." (x + 16) (yb + 4) (sw - 32) dimc ])
  ++ [ sayBox "Brush long enough and you will also find patterns that are there by chance. Check what you find on new data." (x + 16) (y + h - 96) (sw - 32) dimc ])
  where
    (_, y, vw, _) = at' (views env) 0 (0, 0, 1, 1)
    x = 2 * vw + 72
    sw = envW env - 2 * vw - 102
    h = envH env - 130
    some = [ q | (q, True) <- zip (rows w) (lit w) ]
    (whole, part) = (corOf (rows w), corOf some)
    (m, l) = (x + sw / 2, sw / 2 - 22)
    yb = y + 370
    ok = agree (labs w) (truth w)

agree :: [Int] -> [Int] -> Double             -- 2 つの分け方が、同じ番号になった割合
agree a b = meanOf (zipWith (\p q -> if p == q then 1 else 0) a b)

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start09
  Ch 'x' -> setBrush Nothing hand
  Ch 'n' -> load w { seed = seed w + 1 }
  Ch 't' -> w { shown = not (shown w) }
  _ | d >= 1 && d <= 3 -> demo (d - 1) hand
  _ -> case ev of
    EventKey (MouseButton LeftButton) Down _ _ -> case [ v | (v, b) <- ixs (views env), inBox m b ] of
      (v : _) -> let (u, t) = spot v in setBrush Nothing hand { from = Just (v, u, t) }
      [] -> w { from = Nothing }
    EventKey (MouseButton LeftButton) Up _ _ -> w { from = Nothing }
    EventMotion _ | Just (v, u0, t0) <- from w -> let (u, t) = spot v in setBrush (Just (Brush v (clampI (jsRound (u0 * 3)) 0 3) (min u u0) (max u u0) (min t t0) (max t t0))) w
    _ -> w
  where
    d = digitOf k
    m@(mx, my) = mouseP env
    hand = w { auto = False }
    spot v = let g = plotOf env v in (clampv (f2d ((mx - gx g) / gw g)) 0 1, clampv (1 - f2d ((my - gy g) / gh g)) 0 1)

-- ---------- やってみよう ----------
-- 1. 左上の図で、2 つの群れを順になでよう。右上の図の点は、どんな形に並ぶ？
-- 2. 下の図で「人気」の上のほうだけを選ぶと、2 つの群れに分かれて見える線は？
-- 3. ★ slope0 を 0 にすると、群れを選んでも関係は出てこない。画面で確かめよう
-- 4. 自分の持ちものを 4 つの数で表すなら、何と何？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("植えた 2 つの群れは、番号の入れかえを除いて 97 % 以上もどる（10 通り）", all (\(ok, _, _) -> max ok (1 - ok) > 0.97) runs)
  , ("自動の四角は、片方の群れの 9 割以上を選び、選んだ本の 95 % 以上がその群れ", and [ hit / i2d (if g == 1 then nB else nA) > 0.9 && hit / n > 0.95 | (_, gs, _) <- runs, (g, hit, n, _) <- gs ])
  , ("選んだ群れの相関は、片方が +0.7 より上、片方が −0.7 より下", and [ (if g == 0 then c else negate c) > 0.7 | (_, gs, _) <- runs, (g, _, _, c) <- gs ])
  , ("全体の相関は、どの種でも 0.3 より小さい", and [ abs c < 0.3 | (_, _, c) <- runs ])
  , ("植えた相関を 0 にすると、群れを選んでも強い関係は出ない", and [ abs c <= 0.4 | s <- [1 .. 10], let (_, gs, _) = trial s 0, (_, _, _, c) <- gs ])
  , ("なでた四角の中の本 = 全部の図で光る本（1 冊ずつ調べた数と同じ）", let { n = length [ () | q <- one, val q 0 >= 0.2, val q 0 <= 0.5, val q 1 >= 0.4, val q 1 <= 0.8 ]; l = map (inside (Just (Brush 0 0 0.2 0.5 0.4 0.8))) one } in n > 0 && length (filter id l) == n && length l == length one)
  , ("ものさし全体をなでると、全部が光る", all (inside (Just (Brush 2 3 0 0 0 1))) one) ]
  where
    one = map fst (makeData 1 slope0)
    runs = [ trial s slope0 | s <- [1 .. 10] ]
    trial s sl = (ok, [ (g, i2d (length (filter ((== g) . snd) sel)), i2d (length sel), fromMaybe 0 (corOf (map fst sel))) | k <- [0, 1], let { g = if ok < 0.5 then 1 - k else k; sel = filter (inside (Just (autoBrush d lab k)) . fst) dat } ], fromMaybe 0 (corOf d))
      where { dat = makeData s sl; d = map fst dat; lab = twoGroups d; ok = agree lab (map snd dat) }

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
