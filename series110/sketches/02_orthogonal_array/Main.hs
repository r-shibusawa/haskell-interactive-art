-- ============================================
-- 02 少ない試作で全部の効果を（直交表 L8・L9）─ 項目が 7 つ・2 種類ずつなら全部で 128 通り。でも L8 なら 8 個の試作で、7 つの効果を同時に見積もれる。
-- しかけは「つり合い」：どの 2 つの列をえらんでも、全部の組が同じ回数だけ出てくる。だから、ある項目の平均をくらべるとき、ほかの項目の影響が打ち消しあう。
-- ただし、ただではない。2 つの項目の相性（交互作用）は、L8 では別の 1 つの列にそっくり混ざる（A 列 × B 列 → 3 列）。L9 では残りの 2 列に分かれて混ざる。
-- ← → 2 つの列をえらぶ　3 L8 / L9　I 相性 A×B を入れる　D 項目 D を置く列（3 列 / 7 列）　N 誤差　A 自動　R 最初から　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl')
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word32, Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

effT :: [Double]                              -- ★ 植えた効果（A・B・C・D：0 の側 − まん中）
effT = [0.6, -0.4, 0.3, 0.25]

inter0 :: Double                              -- ★ A×B の相性
inter0 = 0.5

eff9 :: [[Double]]                            -- ★ L9 用：4 項目 × 3 種類の効果
eff9 = [[0.5, 0, -0.5], [-0.3, 0.4, -0.1], [0.2, 0.1, -0.3], [-0.2, 0, 0.2]]

type Table = [[Int]]                          -- 行 = 試作 1 個、列 = 項目を置く場所

-- 列の番号 1〜7 は、2 進数の 001〜111 の「足し算（くり上がりなし）」
tableL8 :: Table
tableL8 = [ [a, b, xor a b, c, xor a c, xor b c, xor (xor a b) c] | a <- [0, 1], b <- [0, 1], c <- [0, 1] ]

tableL9 :: Table                              -- 3 で割った余りで作る
tableL9 = [ [i, j, (i + j) `mod` 3, (i + 2 * j) `mod` 3] | i <- [0 .. 2], j <- [0 .. 2] ]

colOf :: Table -> Int -> [Int]
colOf t j = map (\r -> at' r j 0) t

pairCount :: Table -> Int -> Int -> Int -> [[Int]]     -- 列 a と列 b の組の数（q 種類ずつ）
pairCount t a b q = [ [ length (filter (== (i, j)) ps) | j <- [0 .. q - 1] ] | i <- [0 .. q - 1] ]
  where ps = zip (colOf t a) (colOf t b)

full2, full3 :: Table                         -- 全部の組み合わせ（16 個、81 個）
full2 = sequence (replicate 4 [0, 1])
full3 = sequence (replicate 4 [0, 1, 2])

sg :: Int -> Double                           -- 0 → +1、1 → −1。こう決めると「列の足し算」が「符号のかけ算」になる
sg v = if v /= 0 then -1 else 1

truth2, truth3 :: Double -> [Int] -> Double   -- 植えた評価（L8 用、L9 用）。ab は A×B の相性
truth2 ab d = sum' (zipWith (\e v -> e * sg v) effT d) + ab * sg (at' d 0 0) * sg (at' d 1 0)
truth3 ab d = sum' (zipWith (\e v -> at' e v 0) eff9 d) + ab * i2d (at' d 0 0 - 1) * i2d (at' d 1 0 - 1)

colEffect :: [Int] -> [Double] -> Double      -- (0 の平均 − 1 の平均) ÷ 2
colEffect c y = sum' (zipWith (\v q -> sg v * q) c y) / i2d (length y)

levelMeans :: [Int] -> [Double] -> [Double]   -- 種類ごとの平均 − 全体の平均
levelMeans c y = [ meanOf [ q | (k, q) <- zip c y, k == v ] - meanOf y | v <- [0 .. 2] ]

runs8 :: Int -> Table                         -- A → 1 列、B → 2 列、C → 4 列、D → 3 列か 7 列
runs8 dc = [ [ at' r j 0 | j <- [0, 1, 3, dc] ] | r <- tableL8 ]

data World = World { wNine, wInter :: !Bool, wDcol :: !Int, wNoisy :: !Bool, wA, wB, wTick :: !Int, wClock :: !Double, wAuto :: !Bool, wShow :: [Double] }

start2 :: World
start2 = World False False 6 False 0 1 0 0 True (replicate 12 0)

tableOf :: World -> Table
tableOf w = if wNine w then tableL9 else tableL8

ratesOf :: World -> [Double]                  -- いまの表の試作への、合成の評価
ratesOf w = withSeed 22 (mapR (\d -> fmap (\z -> f d + sd * z) randn) (if wNine w then tableL9 else runs8 (wDcol w)))
  where sd = if wNoisy w then 0.25 else 0
        ab = if wInter w then inter0 else 0
        f = if wNine w then truth3 ab else truth2 ab

effects :: World -> ([Double], [Double])      -- 計算した効果と、植えた効果
effects w
  | wNine w = (concat [ levelMeans (colOf tableL9 k) y | k <- [0 .. 3] ], concat eff9)
  | otherwise = ([ colEffect (colOf tableL8 j) y | j <- [0 .. 6] ], [ maybe 0 (\k -> at' effT k 0) (factorAt w j) | j <- [0 .. 6] ])
  where y = ratesOf w

factorAt :: World -> Int -> Maybe Int         -- L8 の j 列に置いた項目（0〜3 = A〜D）
factorAt w j | j == 0 = Just 0
             | j == 1 = Just 1
             | j == 3 = Just 2
             | j == wDcol w = Just 3
             | otherwise = Nothing

lampRow :: World -> [Int] -> Lamp
lampRow w d = case d of
  [a, b, c, e] | wNine w -> lampOfD [a, b, c, e, 1, 1]
               | otherwise -> lampOfD [2 * b, 2 * c, 0, 2 * a, 1, 2 * e]
  _ -> lampOfD [0, 0, 0, 0, 0, 0]

main :: IO ()
main = runSketch (sketch "110-02 Orthogonal arrays" start2)
  { skBack  = col walnutC
  , skStart = \_ -> printSelfTest selfTest >> pure start2
  , skStep  = \_ dt w -> pure (step (secs dt) w)
  , skDraw  = draw
  , skEvent = event }

nextPair :: Int -> World -> World             -- 次の（前の）2 つの列へ
nextPair s w = w { wA = k `div` n, wB = k `mod` n }
  where n = if wNine w then 4 else 7
        k = go (wA w * n + wB w)
        go q0 = let q = (q0 + s + n * n) `mod` (n * n) in if q `div` n >= q `mod` n then go q else q

step :: Double -> World -> World
step dt w0 = w2 { wShow = forceList (zipWith (\s v -> s + (v - s) * follow 7 dt) (wShow w2) (fst (effects w2) ++ repeat 0)) }
  where
    w1 = w0 { wClock = wClock w0 + dt }
    w2 | wAuto w1 && wClock w1 > 1.6 = scene (nextPair 1 w1 { wClock = 0, wTick = wTick w1 + 1 })
       | otherwise = w1
    scene w | wTick w `mod` 6 /= 0 = w
            | otherwise = let q = (wTick w `div` 6) `mod` 5 in w { wNine = q == 4, wInter = q > 0, wDcol = if q == 1 then 2 else 6, wA = 0, wB = 1 }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env ("Few prototypes, all the effects: orthogonal array " ++ (if wNine w then "L9 (9 runs, 4 columns of 3)" else "L8 (8 runs, 7 columns of 2)"))
      ("left/right: two columns   3: L8 / L9   I: pairing A x B (" ++ onOff (wInter w) ++ ")   D: column of factor D (" ++ (if wNine w then "-" else show (wDcol w + 1)) ++ ")   N: noise (" ++ onOff (wNoisy w) ++ ")   A: auto " ++ onOff (wAuto w) ++ "   R: restart   S: save")
  , drawTable w 32 132 w1 (envH env - 178)
  , drawPairs w (66 + w1) 132 (envW env - w1 - 98)
  , drawEffects w (66 + w1) 350 (envW env - w1 - 98) (envH env - 396)
  , footNote env (if wNine w then "Synthetic ratings (our own model). Effect = mean of a level - mean of all" else "Synthetic ratings (our own model). Effect = (mean of 0 - mean of 1) / 2")
  , drawSelfTest env selfTest ]
  where w1 = min 560 (envW env * 0.44)

drawTable :: World -> Float -> Float -> Float -> Float -> Picture
drawTable w x y wd h = Pictures
  [ txt 14 inkC x (y - 8) "to make"
  , txtR 14 dimC (tx - 14) (y + 16) "col"
  , wallBox (x, y + 26, 92, h - 26) Nothing []
  , Pictures [ Pictures [txtC 14 (if on j then glowC else dimC) (tx + (i2f j + 0.5) * cw) (y - 8) (show (j + 1)), txtC 16 brassC (tx + (i2f j + 0.5) * cw) (y + 16) (name j)] | j <- [0 .. nc - 1] ]
  , Pictures [ Pictures (lampAt (lampRow w d) (x + 46) (yy + ch * 0.92) (min 66 (ch * 0.8)) : txtR 14 inkC (x + wd) (yy + ch / 2 + 6) ("rating " ++ fmtN q 2)
                 : concat [ [Color (col (mixCol c boardC (if on j then 0.1 else 0.72))) (rrect (tx + i2f j * cw + 2) (yy + 3) (cw - 4) (ch - 6) 5), txtC 16 (if on j then walnutC else dimC) (tx + (i2f j + 0.5) * cw) (yy + ch / 2 + 6) (show v)]
                          | (j, v) <- zip [0 ..] r, let c = if wNine w then at' [clayC, brassC, mistC] v mistC else if v == 1 then mistC else clayC ])
             | (i, (r, (d, q))) <- zip [0 :: Int ..] (zip t (zip (if wNine w then t else runs8 (wDcol w)) (ratesOf w))), let yy = y + 26 + i2f i * ch ] ]
  where
    t = tableOf w
    nc = if wNine w then 4 else 7 :: Int
    ch = (h - 30) / i2f (length t)
    cw = min 42 ((wd - 200) / i2f nc)
    tx = x + 118
    on j = j == wA w || j == wB w
    name j | wNine w = at' ["A", "B", "C", "D"] j ""
           | otherwise = maybe "" (\k -> at' ["A", "B", "C", "D"] k "") (factorAt w j)

drawPairs :: World -> Float -> Float -> Float -> Picture
drawPairs w x y wd = Pictures
  [ txt 14 inkC x (y - 8) ("how often each pair appears: columns " ++ show (wA w + 1) ++ " and " ++ show (wB w + 1))
  , Pictures [ Pictures (txtR 14 dimC (x + 66) (y + 32 + (i2f i + 0.6) * cs) ("c" ++ show (wA w + 1) ++ " = " ++ show i) : txtC 14 dimC (x + 78 + (i2f i + 0.5) * cs) (y + 22) (show i)
                 : concat [ [Color (col (mixCol boardC glowC 0.8)) (rrect (x + 80 + i2f j * cs) (y + 32 + i2f i * cs) (cs - 4) (cs - 4) 5), txtC 16 walnutC (x + 78 + (i2f j + 0.5) * cs) (y + 30 + (i2f i + 0.5) * cs + 6) ("x" ++ show v)] | (j, v) <- zip [0 :: Int ..] r ])
             | (i, r) <- zip [0 :: Int ..] (pairCount t (wA w) (wB w) q) ]
  , txt 14 dimC tx (y + 40) ("in all the " ++ show (nc * (nc - 1) `div` 2) ++ " pairs of columns")
  , txt 16 (if ok then okC else badC) tx (y + 66) (if ok then "every pair appears equally" else "not balanced")
  , para tx (y + 94) (wd - (tx - x)) dimC (if wNine w then "All combinations: 81 lamps. The array needs only 9" else "All combinations: 16 lamps for 4 factors, 128 for 7. The array needs only 8") ]
  where
    t = tableOf w
    q = if wNine w then 3 else 2
    nc = if wNine w then 4 else 7
    cs = if q == 3 then 44 else 58
    tx = x + 78 + i2f q * cs + 30
    ok = balanced t q > 0

balanced :: Table -> Int -> Int               -- 全部の 2 列で組の数が同じなら、調べた組の数。かたよっていれば −1
balanced t q = if all fair ps then length ps else -1
  where nc = length (headOr [] t)
        ps = [ (a, b) | a <- [0 .. nc - 1], b <- [a + 1 .. nc - 1] ]
        fair (a, b) = all (all (\v -> v * q * q == length t)) (pairCount t a b q)

drawEffects :: World -> Float -> Float -> Float -> Float -> Picture
drawEffects w x y wd h = Pictures
  [ txt 14 inkC x (y - 8) ("effects computed from only " ++ (if wNine w then "9" else "8") ++ " lamps")
  , boardBox x y wd (n * st + 8), Color (col rimC) (Line [(zx, y + 4), (zx, y + n * st + 4)])
  , Pictures [ Pictures [ txtR 14 (if off then badC else if t /= 0 || wNine w then inkC else dimC) (x + 160) (cy + 5) nm
                        , barH zx (cy - st * 0.28) (d2f (clampv s (-0.95) 0.95) * unitW) (st * 0.56) (if off then badC else if s > 0 then glowC else mistC)
                        , Color (col clayC) (rectTL (zx + d2f t * unitW - 1.5) (cy - st * 0.38) 3 (st * 0.76)) ]
             | (j, (nm, (e, (t, s)))) <- zip [0 :: Int ..] (zip names (zip est (zip tru (wShow w)))), let { cy = y + 4 + (i2f j + 0.5) * st; off = abs (e - t) > 0.05 && wInter w } ]
  , legSq glowC x yy "computed", Color (col clayC) (rectTL (x + 120) (yy - 11) 3 12), txt 14 clayC (x + 130) yy "planted", legSq badC (x + 230) yy "shifted by the pairing"
  , para x (yy + 24) wd dimC msg ]
  where
    (est, tru) = effects w
    n = i2f (length est)
    st = (h - 90) / n
    zx = x + 170 + (wd - 180) / 2
    unitW = (wd - 190) / 2
    yy = y + n * st + 28
    names | wNine w = [ k ++ " " ++ show j | k <- ["A form", "B height", "C colour", "D light"], j <- [0 .. 2 :: Int] ]
          | otherwise = [ maybe "empty" (\k -> at' ["A light", "B form", "C height", "D stand"] k "") (factorAt w j) ++ " (col " ++ show (j + 1) ++ ")" | j <- [0 .. 6] ]
    msg | not (wInter w) = "Without a pairing (and noise) the answer equals that of all the combinations. Press I to add one"
        | wNine w = "With 3 levels, the pairing A x B leaks a little into both of the other columns, C and D"
        | wDcol w == 2 = "The pairing A x B falls exactly on column 3. D sits there, so its effect " ++ fmtN (at' effT 3 0) 2 ++ " looks like " ++ fmtN (at' est 2 0) 2
        | otherwise = "The pairing A x B shows in column 3. With D in column 7 the 4 effects stay clean (column 3 cannot tell A x B from C x D)"

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just KR -> pure (nextPair 1 w) { wAuto = False }
  Just KL -> pure (nextPair (-1) w) { wAuto = False }
  Just (KC '3') -> pure w { wNine = not (wNine w), wA = 0, wB = 1, wAuto = False }
  Just (KC 'i') -> pure w { wInter = not (wInter w), wAuto = False }
  Just (KC 'd') -> pure w { wDcol = 8 - wDcol w, wAuto = False }
  Just (KC 'n') -> pure w { wNoisy = not (wNoisy w), wAuto = False }
  Just (KC 'a') -> pure w { wAuto = not (wAuto w), wClock = 0 }
  Just (KC 'r') -> pure start2
  Just (KC 's') -> saveSvg "orthogonal_array" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. ← → で列を変えながら、組の数がいつも同じことを確かめよう
-- 2. I で相性を入れ、D で項目 D を 3 列に置くと、D の効果はどう見える？　ランプを見るだけで、まちがいに気づける？
-- 3. 7 列に置いたときの「空き」の 3 列の棒は、何を教えてくれる？
-- 4. ★ inter0 を −0.5 にすると、D の効果（3 列）はどう見える？　先に予想しよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("L8：7 列の 21 組すべてで、4 通りの組が 2 回ずつ", balanced tableL8 2 == 21 && length tableL8 == 8)
  , ("L9：4 列の 6 組すべてで、9 通りの組が 1 回ずつ", balanced tableL9 3 == 6 && length tableL9 == 9)
  , ("相性がなく誤差もないとき、L8 の効果 = 16 個全部を作ったときの効果 = 植えた効果", same [ e8 j y8 | j <- [0, 1, 3, 2] ] [ colEffect (colOf full2 k) yf | k <- [0 .. 3] ] && same [ e8 j y8 | j <- [0, 1, 3, 2] ] effT)
  , ("L9 でも、9 個の効果 = 81 個全部の効果 = 植えた効果", and [ same a b && same a e | (k, e) <- zip [0 ..] eff9, let { a = levelMeans (colOf tableL9 k) y9; b = levelMeans (colOf full3 k) g3 } ])
  , ("A×B の相性は 3 列にそっくり混ざる：D の見かけの効果 = D + 相性（" ++ fmtN (e8 2 yi) 2 ++ "）", near (e8 2 yi) (at' effT 3 0 + inter0) 1e-9 && same [ e8 j yi | j <- [0, 1, 3] ] (take 3 effT))
  , ("D を 7 列に置けば 4 つの効果は正しいまま、相性は空きの 3 列に出る", near (e8 2 y7) inter0 1e-9 && same [ e8 j y7 | j <- [0, 1, 3, 6] ] effT)
  , ("L9 では、A×B の相性は C と D の 2 列に分かれて混ざる（A と B は正しいまま）", case dv of { [a, b, c, d] -> a < 1e-9 && b < 1e-9 && c > 0.1 && d > 0.1; _ -> False }) ]
  where
    same a b = length a == length b && not (null a) && and (zipWith (\u v -> near u v 1e-9) a b)
    e8 j = colEffect (colOf tableL8 j)
    yf = map (truth2 0) full2
    y8 = map (truth2 0) (runs8 2)
    y9 = map (truth3 0) tableL9
    g3 = map (truth3 0) full3
    yi = map (truth2 inter0) (runs8 2)
    y7 = map (truth2 inter0) (runs8 6)
    z9 = map (truth3 inter0) tableL9
    dv = [ maxOf (zipWith (\v u -> abs (v - u)) (levelMeans (colOf tableL9 k) z9) e) | (k, e) <- zip [0 ..] eff9 ]

-- ==================================================
-- ここから下は「ランプ工房の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（工房のランプ：くるみの木、電球のあかり、真ちゅう、夕方のしっくいの壁）
type RGB = (Float, Float, Float)

walnutC :: RGB
walnutC = (35, 26, 21)                        -- 背景（くるみの木）

boardC :: RGB
boardC = (51, 39, 32)                         -- グラフや表の下の板

rimC :: RGB
rimC = (96, 76, 60)                           -- けい線

wallC :: RGB
wallC = (62, 71, 78)                          -- しっくいの壁（まん中あたり）

inkC :: RGB
inkC = (246, 236, 218)                        -- 文字

dimC :: RGB
dimC = (190, 172, 150)                        -- うすい文字

glowC :: RGB
glowC = (255, 200, 116)                       -- 電球のあかり

brassC :: RGB
brassC = (212, 166, 86)                       -- 真ちゅう

clayC :: RGB
clayC = (226, 124, 88)                        -- れんが

mistC :: RGB
mistC = (158, 190, 212)                       -- 夕方の空

badC :: RGB
badC = (255, 112, 100)                        -- まちがい・注意

okC :: RGB
okC = (150, 210, 160)                         -- よい

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

mixCol :: RGB -> RGB -> Double -> RGB         -- a から b へ t だけ混ぜる
mixCol (a, b, c) (x, y, z) t = (m a x, m b y, m c z)
  where m p q = p + (q - p) * d2f t

-- はさむ（NaN なら a に戻す）
clampv :: Double -> Double -> Double -> Double
clampv v a b = if isNaN v then a else if v < a then a else if v > b then b else v

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

d2f :: Double -> Float                        -- 描くときの Float（NaN・∞ は 0）
d2f v = if isFin v then realToFrac v else 0

f2d :: Float -> Double
f2d = realToFrac

i2d :: Int -> Double
i2d = fromIntegral

i2f :: Int -> Float
i2f = fromIntegral

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

sum' :: [Double] -> Double                    -- 前から順に足す
sum' = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sum' xs / i2d (length xs)

maxOf, minOf :: [Double] -> Double            -- 最大と最小（空なら ∓∞）
maxOf = foldl' max (-1 / 0)
minOf = foldl' min (1 / 0)

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

near :: Double -> Double -> Double -> Bool    -- a と b の差が tol 以内
near a b tol = isFin a && abs (a - b) <= tol

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

-- リストの要素を全部、今すぐ計算する
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs

-- 数を書く（小数 d 桁。"−0.00" は "0.00" に）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "−" else "") ++ (if d > 0 then ip ++ "." ++ fp else ip)
  where
    n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer
    ds = show n
    padded = replicate (d + 1 - length ds) '0' ++ ds
    (ip, fp) = splitAt (length padded - d) padded

secs :: Float -> Double                       -- 1 フレームの長さ（長すぎるときは 0.05 秒で切る）
secs dt = clampv (realToFrac dt) 0 0.05

-- 目標へ近づく割合（1 秒あたり k の速さ。フレームの長さによらない）
follow :: Double -> Double -> Double
follow k dt = 1 - exp (negate dt * k)

onOff :: Bool -> String
onOff b = if b then "on" else "off"

-- ---- 種つきの乱数（mulberry32。同じ種なら毎回同じ列 → 同じ結果をくり返せる。p5.js 版と同じ列）
-- 状態は 32 ビットの数で、1 回引くごとに決まった数 rngStep だけ進む。だから k 回先の値へ直接とべる
rngStep :: Word32
rngStep = 0x6d2b79f5

seedOf :: Int -> Word32                       -- 種 s → はじめの状態（0 なら 1）
seedOf s = let w = fromIntegral s in if w == 0 then 1 else w

uniAt :: Word32 -> Int -> Double              -- 状態 s から k 番目（0 から数える）の 0〜1 の一様乱数
uniAt s k =
  let a = s + rngStep * fromIntegral (k + 1)
      t1 = (a `xor` (a `shiftR` 15)) * (a .|. 1)
      t2 = t1 `xor` (t1 + (t1 `xor` (t1 `shiftR` 7)) * (t1 .|. 61))
  in fromIntegral (t2 `xor` (t2 `shiftR` 14)) / 4294967296

-- 状態 s から k 番目の標準正規乱数（ボックス–ミュラー法。1 つに一様乱数を 2 つ使う）
gaussAt :: Word32 -> Int -> Double
gaussAt s k = sqrt (-2 * log (1 - uniAt s (2 * k))) * cos (2 * pi * uniAt s (2 * k + 1))

-- 乱数を順に引く計算（p5.js 版で rnd() を呼ぶ順をそのまま書ける）
newtype R a = R { runR :: Word32 -> (a, Word32) }

instance Functor R where
  fmap f (R g) = R (\s -> case g s of (a, !s') -> (f a, s'))

instance Applicative R where
  pure a = R (\s -> (a, s))
  R f <*> R g = R (\s -> case f s of (h, !s1) -> case g s1 of (a, !s2) -> (h a, s2))

instance Monad R where
  R g >>= k = R (\s -> case g s of (a, !s1) -> runR (k a) s1)

withSeed :: Int -> R a -> a                   -- 種 s から始めて結果だけ
withSeed s m = fst (runR m (seedOf s))

randn :: R Double                             -- 標準正規乱数
randn = R (\s -> (gaussAt s 0, s + 2 * rngStep))

mapR :: (a -> R b) -> [a] -> R [b]            -- 前から順に引いて、結果を集める
mapR f = go []
  where go acc xs = case xs of
          [] -> pure (reverse acc)
          (x : rest) -> f x >>= \y -> y `seq` go (y : acc) rest

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env ps = Translate (negate (envW env) / 2) (envH env / 2) (Scale 1 (-1) (Pictures (Color (col walnutC) (rectTL 0 0 (envW env) (envH env)) : ps)))

-- 押されたキー（文字は小文字にそろえる。スペースは ' '）
data K = KC Char | KU | KD | KL | KR deriving Eq

keyOf :: Event -> Maybe K
keyOf ev = case ev of
  EventKey (Char c) Down _ _ -> Just (KC (if c >= 'A' && c <= 'Z' then toEnum (fromEnum c + 32) else c))
  EventKey (SpecialKey k) Down _ _ -> case k of
    KeySpace -> Just (KC ' ')
    KeyUp -> Just KU
    KeyDown -> Just KD
    KeyLeft -> Just KL
    KeyRight -> Just KR
    _ -> Nothing
  _ -> Nothing

type Box = (Float, Float, Float, Float)       -- 左上 (x, y)、幅、高さ

-- 画面の文字は ASCII だけ
asciiText :: String -> String
asciiText = concatMap (\c -> case c of { '∞' -> "inf"; '−' -> "-"; _ -> [c] })

-- 大きさ sz・色 c の文字。(x, y) は文字の下の線の左はし・まん中・右はし
txt, txtC, txtR :: Float -> RGB -> Float -> Float -> String -> Picture
txt sz c x y s = Translate x y (Scale 1 (-1) (label 0 0 sz (col c) (asciiText s)))
txtC sz c x y s = txt sz c (x - textW s sz / 2) y s
txtR sz c x y s = txt sz c (x - textW s sz) y s

textW :: String -> Float -> Float             -- 文字の幅（だいたい）
textW s size = i2f (length (asciiText s)) * size * 0.72

para :: Float -> Float -> Float -> RGB -> String -> Picture    -- 幅 w で折り返す文（大きさ 14）
para x y w c s = Pictures [ txt 14 c x (y + 20 * i2f i) l | (i, l) <- zip [0 ..] (wrapWords w (words s)) ]

wrapWords :: Float -> [String] -> [String]
wrapWords w = go ""
  where
    go cur [] = [ cur | not (null cur) ]
    go cur (t : ts)
      | null cur = go t ts
      | textW (cur ++ " " ++ t) 14 <= w = go (cur ++ " " ++ t) ts
      | otherwise = cur : go t ts

-- 左上の見出しと操作の説明（3 つの空白で区切った項目ごとに折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (Pictures [ txt 20 inkC (32 + d) 40 t | d <- [0, 0.7] ] : [ txt 14 dimC 32 (64 + 20 * i2f i) l | (i, l) <- zip [0 ..] (go "" (items s)) ])
  where
    items q = case q of
      "" -> []
      _ -> let (a, rest) = cut q in a : items rest
    cut q = case q of
      (' ' : ' ' : ' ' : rest) -> ("", dropWhile (== ' ') rest)
      (c : rest) -> let (a, r) = cut rest in (c : a, r)
      [] -> ("", "")
    go cur [] = [ cur | not (null cur) ]
    go cur (it : its)
      | null cur = go it its
      | textW (cur ++ "    " ++ it) 14 <= envW env - 64 = go (cur ++ "    " ++ it) its
      | otherwise = cur : go it its

footNote :: Env -> String -> Picture
footNote env = txt 14 dimC 32 (envH env - 16)

legSq, legLn, legDot :: RGB -> Float -> Float -> String -> Picture   -- 凡例：四角・線・丸のしるしと名前
legSq c x y s = Pictures [Color (col c) (rectTL x (y - 11) 11 11), txt 14 c (x + 17) y s]
legLn c x y s = Pictures [Color (col c) (rectTL x (y - 7) 16 3), txt 14 c (x + 22) y s]
legDot c x y s = Pictures [Color (col c) (circleAt (x + 5) (y - 5) 11), txt 14 c (x + 17) y s]

circleAt :: Float -> Float -> Float -> Picture -- 中心 (x, y)、直径 d の円
circleAt x y d = Translate x y (disc (max 0 d / 2))

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

boardBox :: Float -> Float -> Float -> Float -> Picture -- グラフや表の下にしく板
boardBox x y w h = Pictures [Color (col boardC) (rectTL x y w h), Color (col rimC) (frameTL 1 x y w h)]

-- ---- 自己テストの道具
-- 結果を端末に出す（テストモードでは失敗した項目とまとめの 1 行だけ）
printSelfTest :: [(String, Bool)] -> IO ()
printSelfTest rs = do
  hSetEncoding stdout utf8
  quiet <- lookupEnv "ART_TEST"
  forM_ rs $ \(nm, ok) -> when (quiet == Nothing || not ok) (putStrLn ((if ok then "OK    " else "FAIL  ") ++ nm))
  putStrLn (selfTestLine rs)

selfTestLine :: [(String, Bool)] -> String
selfTestLine rs = "Self-test " ++ (if all snd rs then "OK " else "FAIL ") ++ show (length (filter snd rs)) ++ " / " ++ show (length rs)

drawSelfTest :: Env -> [(String, Bool)] -> Picture   -- 右下に小さく
drawSelfTest env rs = txtR 14 (if all snd rs then okC else badC) (envW env - 32) (envH env - 16) (selfTestLine rs)

-- ---- 角の丸い長方形
-- 角の丸い長方形（左上 (x, y)、角の半径 r）
rrect :: Float -> Float -> Float -> Float -> Float -> Picture
rrect x y w h r = if w <= 0 || h <= 0 then Blank else Polygon (rrPts x y w h r)

rrPts :: Float -> Float -> Float -> Float -> Float -> [Point]
rrPts x y w h r0 = concat [ corner cx cy a | (cx, cy, a) <- [(x + w - r, y + r, -90), (x + w - r, y + h - r, 0), (x + r, y + h - r, 90), (x + r, y + r, 180)] ]
  where
    r = max 0 (min r0 (min w h / 2))
    n = if r > 7 then 5 else 3 :: Int
    corner cx cy a = [ (cx + r * cos t, cy + r * sin t) | k <- [0 .. n], let t = (a + 90 * i2f k / i2f n) * pi / 180 ]

-- ---- ランプの絵：1 個のランプは 9 つの数で決まる
--   lWt・lWb かさの上と下の半分の幅、lBu ふくらみ、lHs かさの高さ、lHt 全体の高さ、lCol かさの色
--   lWm 光のあたたかさ（0 白 〜 1 電球色）、lLum 明るさ、lSt 台（0 三脚・1 真ちゅうの棒・2 石の台）
data Lamp = Lamp { lWt, lWb, lBu, lHs, lHt :: !Double, lCol :: !RGB, lWm, lLum :: !Double, lSt :: !Int } deriving (Eq, Ord)

shadeCols :: [RGB]                            -- かさの色：生成り・青磁・れんが・墨
shadeCols = [(240, 226, 196), (146, 180, 168), (196, 92, 58), (78, 70, 82)]

lightCol :: Double -> RGB
lightCol t = mixCol (206, 224, 255) (255, 170, 84) (clampv t 0 1)

-- 色のうつり変わり：[(位置 0〜1, 色)] の間を混ぜる
rampCol :: [(Double, RGB)] -> Double -> RGB
rampCol stops t = case stops of
  ((a, c) : rest@((b, e) : _)) | t <= a -> c
                               | t <= b -> mixCol c e ((t - a) / (b - a))
                               | otherwise -> rampCol rest t
  [(_, c)] -> c
  [] -> walnutC

-- たてに nr 段、横に nc 列の升目で面を塗る（gloss には色のグラデーションがないので、升目ごとに色を変える）
--   hw q：上から q（0〜1）の所の半分の幅、yy u q：横 u（−1〜1）・たて q の高さ、shade x y：その場所の色
meshFill :: Int -> Int -> (Double -> Double) -> (Double -> Double -> Double) -> (Double -> Double -> Color) -> Picture
meshFill nc nr hw yy shade = Pictures
  [ Color (shade ((u0 + u1) / 2 * hw qm) (yy ((u0 + u1) / 2) qm)) (Polygon [p u0 q0, p u2 q0, p u2 q2, p u0 q2])
  | j <- [0 .. nr - 1], i <- [0 .. nc - 1]
  , let { u0 = cut i; u1 = cut (i + 1); u2 = min 1 (u1 + 0.3 * (u1 - u0)); q0 = i2d j / i2d nr; q1 = i2d (j + 1) / i2d nr; q2 = min 1 (q1 + 0.3 * (q1 - q0)); qm = (q0 + q1) / 2 } ]
  where cut i = 2 * i2d i / i2d nc - 1
        p u q = (d2f (100 * u * hw q), d2f (100 * yy u q))

-- 台の下のまん中が (0, 0)、高さ 1 を 100 とした大きさのランプ（あかりの広がりは wallBox が描く）。q：細かさ 0〜3、fade：色のうすめ方
paintLamp :: Int -> (RGB -> RGB) -> Lamp -> Picture
paintLamp q fade p = Pictures [stand, opening, meshFill nc nr hw yy body, edge]
  where
    pick a b c d = case q of { 0 -> a; 1 -> b; 2 -> c; _ -> d }
    (nc, nr) = pick (4, 1) (8, 2) (14, 5) (28, 9) :: (Int, Int)
    f v = d2f (100 * v)
    light = lightCol (lWm p)
    lum = lLum p
    t = negate (lHt p)
    b = t + lHs p
    mid = (t + b) / 2
    (wt, wb, bu) = (lWt p, lWb p, lBu p)
    bez a c d e z = let y = 1 - z in y * y * y * a + 3 * y * y * z * c + 3 * y * z * z * d + z * z * z * e
    hw = bez wt (wt + (wb - wt) / 3 + 1.5 * bu) (wt + (wb - wt) * 2 / 3 + 1.25 * bu) wb
    yy u z = bez t (t + lHs p / 3 - 0.42 * bu) (t + lHs p * 2 / 3 + 0.1 * bu) b z + (1 - u * u) * (0.045 * z - 0.015)
    lit = let { (r, g, e) = lCol p; (x, y, z) = light; h c l = d2f (clampv (f2d c * (0.42 + 0.5 * lum) * (0.55 + 0.45 * (f2d l / 255)) + 26 * lum) 0 255) } in (h r x, h g y, h e z)
    hot = mixCol lit light (0.62 * lum)
    dark = mixCol lit (24, 16, 14) 0.42
    wide = max wt wb + bu
    body x y = col (fade (mixCol (rampCol [(0, dark), (0.28, lit), (0.5, hot), (0.74, lit), (1, dark)] ((x + wide) / (2 * wide))) (mixCol (mixCol light (255, 255, 240) 0.55) light near0) (0.62 * lum * (1 - near0))))
      where near0 = clampv ((hypot x (y - mid - 0.05) - 0.01) / 0.25) 0 1
    opening = if q == 0 then Blank else Color (withA (d2f (0.35 + 0.65 * lum)) (col (fade (mixCol light (255, 255, 255) 0.5)))) (oval 0 (f b) (f (wb * 0.97)) 3.6)
    oval cx cy rx ry = Polygon [ (cx + rx * cos a, cy + ry * sin a) | k <- [0 .. 23 :: Int], let a = 2 * pi * i2f k / 24 ]
    rim = [ (u * hw 0, yy u 0) | u <- steps ] ++ [ (hw z, yy 1 z) | z <- zs ] ++ [ (u * hw 1, yy u 1) | u <- reverse steps ] ++ [ (negate (hw z), yy (-1) z) | z <- reverse zs ]
    steps = [ i2d k / 5 - 1 | k <- [0 .. 10 :: Int] ]
    zs = [ i2d k / i2d nr | k <- [1 .. nr] ]
    edge | q == 0 = Blank
         | q == 3 = Color rimCol (thickPath 0.9 ring0)
         | otherwise = Color rimCol (Line ring0)
      where rimCol = colA 217 (fade (mixCol lit (255, 244, 220) 0.35))
            ring0 = [ (f x, f y) | (x, y) <- rim ++ take 1 rim ]
    metal w x = col (fade (rampCol [(0, (104, 72, 34)), (0.35, (248, 216, 150)), (0.6, (196, 146, 72)), (1, (92, 62, 30))] ((x + w) / (2 * w))))
    rod r w y0 y1 = meshFill (pick 1 2 4 5) 1 (const r) (\_ z -> y0 + (y1 - y0) * z) (\x _ -> metal w x)
    stand = case lSt p of
      0 -> Pictures [ Color (col (fade c)) (thickLine 3.4 (f (x * 0.1), f (b + 0.02)) (f x, if x == 0 then -3 else 0.5)) | (x, c) <- [(0, (84, 54, 34)), (-0.19, (150, 102, 64)), (0.19, (122, 80, 50))] ]
      1 -> Pictures [rod 0.013 0.018 (b - 0.04) (-0.01), Pictures [ slice i | i <- [0 .. ne - 1] ], if q < 2 then Blank else Color (withA 0.35 (col (fade (255, 240, 205)))) (oval (-2) (-0.8) 12 1.6)]
      _ -> Pictures [rod 0.012 0.016 (b - 0.04) (b + 0.06), meshFill (pick 3 5 8 14) (pick 1 3 5 8) (quad 0.045 0.17 0.1) (\u z -> quad th (th * 0.45) 0.012 z + (1 - u * u) * 0.011 * z) (\x _ -> col (fade (rampCol [(0, (98, 104, 108)), (0.35, (206, 208, 204)), (1, (84, 88, 94))] ((x + 0.12) / 0.25))))]
    th = min (-0.03) (b + 0.045)
    quad a c e z = (1 - z) * (1 - z) * a + 2 * z * (1 - z) * c + z * z * e
    ne = pick 2 6 10 18 :: Int
    slice i | q == 0 = if i == 0 then Color (metal 0.16 (-0.04)) (oval 0 0 15.5 3) else Blank
            | otherwise = let { a0 = pi * i2d i / i2d ne; a1 = pi * i2d (i + 1) / i2d ne; x0 = negate 0.155 * cos a0; x1 = negate 0.155 * cos a1 }
                          in Color (metal 0.16 ((x0 + x1) / 2)) (Polygon [(f x0, f (-0.03 * sin a0)), (f x1, f (-0.03 * sin a1)), (f x1, f (0.03 * sin a1)), (f x0, f (0.03 * sin a0))])

fineOf :: Float -> Int                        -- 画面での大きさ → 絵の細かさ
fineOf s | s < 34 = 0
         | s < 80 = 1
         | s < 170 = 2
         | otherwise = 3

lampAt :: Lamp -> Float -> Float -> Float -> Picture   -- あかりの広がりなしで描く（台の下のまん中が (x, y)、大きさ s）
lampAt p x y s = Translate x y (Scale (s / 100) (s / 100) (paintLamp (fineOf s) id p))

lampFade :: RGB -> Double -> Lamp -> Float -> Float -> Float -> Picture   -- 濃さ al だけ、地の色 bg へうすめる
lampFade bg al p x y s = Translate x y (Scale (s / 100) (s / 100) (paintLamp (fineOf s) (\c -> mixCol bg c al) p))

data Put = Put { uLamp :: !Lamp, uX, uY, uS :: !Float, uAl :: !Double }   -- 壁の前に置くランプ 1 個（場所、大きさ、濃さ）

-- しっくいの壁と木の棚（fl = 棚の面の高さ）に、ランプを置く。壁と棚に広がるあかりは、枠の外にはみ出さない
wallBox :: Box -> Maybe Float -> [Put] -> Picture
wallBox bx fl ps = Pictures (wallBack bx fl ps : [ lampFade wallC (uAl u) (uLamp u) (uX u) (uY u) (uS u) | u <- ps ])

wallBack :: Box -> Maybe Float -> [Put] -> Picture     -- 壁とあかりだけ
wallBack (x, y, w, h) fl ps
  | w < 8 || h < 8 = Blank
  | otherwise = case fl of
      Just q | q > y + 8 && q < y + h - 2 -> Pictures [ glowImage (x, y, w, q - y) (52, 60, 67) (mixCol (52, 60, 67) (76, 85, 91) (f2d ((q - y) / h))) ps
                                                      , glowImage (x, q, w, y + h - q) (122, 86, 58) (70, 48, 34) ps, Color (colA 64 (255, 220, 170)) (rectTL x q w 1.5) ]
      _ -> glowImage (x, y, w, h) (52, 60, 67) (76, 85, 91) ps

-- 上の色 top から下の色 end へ変わる面に、ランプのあかりを足した絵
glowImage :: Box -> RGB -> RGB -> [Put] -> Picture
glowImage (x, y, w, h) top end ps = imageAt iw ih x y w h (pixelImage iw ih 1 (\i j -> let k = 3 * (j * iw + i) in (w8 (U.unsafeIndex buf k), w8 (U.unsafeIndex buf (k + 1)), w8 (U.unsafeIndex buf (k + 2)))))
  where
    k0 = if w * h > 260000 then 5 else 4 :: Float      -- 1 画素の大きさ（なめらかな面なので、粗くてよい）。縦横の画素数は偶数にそろえる
    iw = 2 * max 1 (ceiling (w / k0 / 2)) :: Int
    ih = 2 * max 1 (ceiling (h / k0 / 2)) :: Int
    (sx, sy) = (w / i2f iw, h / i2f ih)
    buf = U.create $ do                       -- 赤・緑・青の順。あかりは足し算で明るくする
      m <- M.new (3 * iw * ih)
      forM_ [0 .. ih - 1] $ \j -> do
        let (r, g, b) = mixCol top end ((i2d j + 0.5) / i2d ih)
        forM_ [0 .. iw - 1] $ \i -> let k = 3 * (j * iw + i) in M.unsafeWrite m k r >> M.unsafeWrite m (k + 1) g >> M.unsafeWrite m (k + 2) b
      forM_ ps $ \u -> do
        let { p = uLamp u; s = uS u; lum = d2f (lLum p * uAl u); my = uY u + d2f (lHs p / 2 - lHt p) * s }
        glow m (lightCol (lWm p)) (uX u) my (0.78 * s) (0.78 * s) (\r -> let v = (r * 0.78 - 0.05) / 0.73 in lum * (if v < 0 then 0.5 else if v < 0.35 then 0.5 - 0.3 * v / 0.35 else 0.2 * (1 - v) / 0.65)) (uY u)
        glow m (lightCol (lWm p)) (uX u) (uY u + 0.015 * s) (0.6 * s) (0.078 * s) (\r -> 0.55 * lum * min 1 ((1 - r) * 0.6 / 0.58)) 1e9
      pure m
    glow :: M.MVector s Float -> RGB -> Float -> Float -> Float -> Float -> (Float -> Float) -> Float -> ST s ()
    glow m (r, g, b) cx cy rx ry f yMax = forM_ [max 0 (toI ((cy - ry - y) / sy)) .. min (ih - 1) (toI ((min (cy + ry) yMax - y) / sy))] $ \j -> do
      let !v = (y + (i2f j + 0.5) * sy - cy) / ry
          go !i | i > iHi = pure ()
                | otherwise = do
                    let !q = (x + (i2f i + 0.5) * sx - cx) / rx
                        !d = q * q + v * v
                    when (d < 1) $ do
                      let { !a = f (sqrt d); k = 3 * (j * iw + i) }
                      add k (a * r) >> add (k + 1) (a * g) >> add (k + 2) (a * b)
                    go (i + 1)
          add k e = M.unsafeRead m k >>= \o -> M.unsafeWrite m k (o + e)
          iHi = min (iw - 1) (toI ((cx + rx - x) / sx))
      go (max 0 (toI ((cx - rx - x) / sx)))
    toI v = if isNaN v then 0 else max (-1) (min 100000 (floor v)) :: Int

-- 画像 pic（pixelImage で作った iw × ih 画素）を、左上 (x, y)・大きさ w × h に置く
imageAt :: Int -> Int -> Float -> Float -> Float -> Float -> Picture -> Picture
imageAt iw ih x y w h pic = Translate (x + w / 2) (y + h / 2) (Scale (w / i2f iw) (negate h / i2f ih) pic)

w8 :: Float -> Word8
w8 v = fromIntegral (c8 v)

-- ---- デザインの部品表：6 つの項目 × 2〜4 種類 = 648 通り。デザイン d = [形, 高さ, 色, 光, 明るさ, 台] の番号の列
lampOfD :: [Int] -> Lamp
lampOfD d = Lamp wt wb bu 0.35 (pick 1 [0.62, 0.8, 1]) (at' shadeCols (at' d 2 0) walnutC) (pick 3 [1, 0.5, 0]) (pick 4 [0.42, 0.95]) (at' d 5 0)
  where
    (wt, wb, bu) = at' [(0.15, 0.31, 0.12), (0.11, 0.4, 0), (0.26, 0.26, 0)] (at' d 0 0) (0.2, 0.2, 0)
    pick k xs = at' xs (at' d k 0) 0.5

-- ---- 植えた答え：ことばごとの、部品の点数（この教材で決めた模型。人についての事実ではない）。項目ごとの合計は 0
barH :: Float -> Float -> Float -> Float -> RGB -> Picture   -- 横の棒（マイナスなら左へのびる）
barH x y w h c = Color (col c) (rectTL (if w < 0 then x + w else x) y (abs w) h)
