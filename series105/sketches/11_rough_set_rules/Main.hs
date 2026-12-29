-- ============================================
-- 11 「もし〜なら」の規則を取り出す（ラフ集合）─ 見た目の特徴だけでは区別できないカップを 1 つの箱に入れる。箱の中の答えが
--   全部「あたたかい」→ 下近似（確かに言える）／ 1 つでも「あたたかい」→ 上近似（かもしれない）／ その差 → 境界（特徴だけでは決められない、あいまいな場合）
-- 縮約：特徴をへらしても、確かに言える範囲が変わらない、いちばん小さい組み合わせ。1 つとは限らない。そこから「もし 形 = 丸い かつ 素材 = 土もの なら あたたかい」を作る。
-- 1〜4 使う特徴の入／切（形・色・素材・取っ手）　C 「あたたかい」／「あたたかくない」　スペース 縮約を順に見る　A 自動　R 最初から　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (testBit, (.&.), (.|.))
import Data.List (foldl', intercalate, nub, sort, sortOn)
import Data.Maybe (fromMaybe)
import qualified Data.Map.Strict as Map
import qualified Data.Vector as V
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

attName :: [String]                           -- 特徴
attName = ["form", "color", "material", "handle"]

attVal :: Int -> Int -> String                -- 特徴 j の値 v の名前
attVal j v = at' (at' [["round", "straight", "angular"], ["pale", "deep"], ["clay", "glass"], ["loop", "thin", "none"]] j []) v "?"

-- ★ 植えた決まり（この教材で決めた模型）：1 = あたたかい、0 = そうでない、2 = 人によって割れる。[形][素材]
plantW :: [[Int]]
plantW = [[1, 1], [2, 0], [0, 0]]

data Case = Case { cO :: !Int, cA :: [Int], cD :: !Int }   -- カップ、特徴の値、答え

makeCases :: V.Vector Case                    -- 12 個のカップ × 2 人 = 24 件。取っ手は形で決まっている
makeCases = V.fromList [ Case o [f, c, m, f] (if p == 2 then k else p) | o <- [0 .. 11], k <- [0, 1], let Cup f c m = cupOf o, let p = at' (at' plantW f []) m 0 ]

type Use = [Bool]                             -- 使う特徴

granules :: Use -> [[Int]]                    -- 使う特徴がすべて同じものを 1 つの箱に（識別不能な組）
granules use = Map.elems (Map.fromListWith (flip (++)) [ ([ if u then v else -1 | (v, u) <- zip (cA c) use ], [i]) | (i, c) <- zip [0 ..] (V.toList makeCases) ])

ans :: Int -> Int                             -- i 件目の答え
ans i = maybe 0 cD (makeCases V.!? i)

approx :: Use -> Int -> ([Int], [Int])        -- 答え d の、下近似（箱の全部が d）と上近似（1 つでも d）
approx use d = (concat [ g | g <- gs, all ((== d) . ans) g ], concat [ g | g <- gs, any ((== d) . ans) g ])
  where gs = granules use

certain :: Use -> Int                         -- どちらかに確かに言えるカップの件数（正領域）
certain use = length (fst (approx use 1)) + length (fst (approx use 0))

subsetOf :: Int -> Use
subsetOf b = [ testBit b j | j <- [0 .. 3] ]

everyA :: Use
everyA = replicate 4 True

reducts :: [Use]                              -- 縮約：はっきり言える件数を保つ組のうち、それ以上へらせないもの
reducts = [ subsetOf b | b <- ok, not (any (\q -> q /= b && q .&. b == q) ok) ]
  where ok = [ b | b <- [0 .. 15 :: Int], certain (subsetOf b) == certain everyA ]

data Rule = Rule { ruS :: Use, ruA :: [Int], ruHit :: !Int }   -- 使う条件、値、当てはまる件数

fits :: Rule -> Case -> Bool
fits r c = and [ not s || v == a | (s, v, a) <- zip3 (ruS r) (cA c) (ruA r) ]

rulesOf :: Use -> Int -> [Rule]               -- 下近似の箱ごとに、条件をへらせるだけへらした規則
rulesOf use d = go [] [ r | g <- granules use, all ((== d) . ans) g, i <- take 1 g, Just c <- [makeCases V.!? i], Just r <- [best (cA c)] ]
  where
    key r = [ if s then a else -1 | (s, a) <- zip (ruS r) (ruA r) ]
    go _ [] = []
    go seen (r : rs) = if key r `elem` seen then go seen rs else r : go (key r : seen) rs
    best a = foldl' better Nothing [ Rule s a (length hit) | b <- [1 .. 15 :: Int], let s = subsetOf b, and (zipWith (\v u -> not v || u) s use)
                                   , let hit = filter (fits (Rule s a 0)) (V.toList makeCases), all ((== d) . cD) hit ]
    better Nothing r = Just r
    better (Just q) r = Just (if size r < size q || (size r == size q && ruHit r > ruHit q) then r else q)
    size = length . filter id . ruS

ruleText :: Rule -> Int -> String
ruleText r d = "if " ++ intercalate " and " [ n ++ " = " ++ attVal j a | (j, n, s, a) <- zip4' [0 ..] attName (ruS r) (ruA r), s ] ++ " then " ++ (if d == 1 then "warm" else "not warm")
  where zip4' as bs cs ds = [ (a, b, c, e) | ((a, b), (c, e)) <- zip (zip as bs) (zip cs ds) ]

data World = World { wUse :: Use, wTarget :: !Int, wClock :: !Double, wTour :: !Int, wAuto :: !Bool, wSlot :: Maybe [(Float, Float, Float)] }

start11 :: World
start11 = World everyA 1 0 0 True Nothing

tour :: [Use]                                 -- 自動で見せる特徴の組
tour = map (map (== '1')) ["1111", "1010", "0011", "1000", "0110", "0100"]

main :: IO ()
main = runSketch (sketch "105-11 Rough set rules" start11)
  { skBack  = col paperC
  , skStart = \_ -> printSelfTest selfTest >> pure start11
  , skStep  = \env dt w -> pure (step env (secs dt) w)
  , skDraw  = draw
  , skEvent = event }

step :: Env -> Double -> World -> World
step env dt w0 = w { wSlot = Just (forceList [ seq (a + b + c) (a, b, c) | (a, b, c) <- moved ]) }
  where
    w1 = w0 { wClock = wClock w0 + dt }
    k = d2f (follow 6 dt)
    w | wAuto w1 && wClock w1 > 6 = let t = (wTour w1 + 1) `mod` length tour in w1 { wClock = 0, wTour = t, wUse = at' tour t everyA }
      | otherwise = w1
    goal = slots env (wUse w)
    moved = case wSlot w of
      Nothing -> goal
      Just ps -> zipWith (\(a, b, c) (p, q, r) -> (a + (p - a) * k, b + (q - b) * k, c + (r - c) * k)) ps goal

-- 箱の場所：(箱の中の件, 左上 x, y, 幅, 高さ)
boxes :: Env -> Use -> [([Int], Box)]
boxes env use = [ (g, (40 + i2f (q `mod` nc) * bw, 160 + i2f (q `div` nc) * bh, bw - 12, bh - 12)) | (q, g) <- zip [0 ..] gs ]
  where
    gs = granules use
    n = length gs
    nc | n <= 2 = max 1 n
       | n <= 4 = 2
       | n <= 6 = 3
       | otherwise = 4
    nr = (n + nc - 1) `div` nc
    bw = (envW env - 470) / i2f nc
    bh = (envH env - 245) / i2f nr

slots :: Env -> Use -> [(Float, Float, Float)]   -- 24 件の行き先（中心と、升目の大きさ）
slots env use = map snd (sortOn fst (concatMap one (boxes env use)))
  where
    one (g, (x, y, w, h)) = [ (i, (x + 9 + (iw - i2f cc * s) / 2 + (i2f (t `mod` cc) + 0.5) * s, y + 48 + (i2f (t `div` cc) + 0.5) * s, s)) | (t, i) <- zip [0 ..] g ]
      where
        iw = w - 18
        ih = h - 78
        size q = minimum [iw / i2f q, ih / i2f ((length g + q - 1) `div` q), 100]
        cc = foldl' (\a q -> if size q > size a + 0.01 then q else a) 1 [2 .. 12]
        s = size cc

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Digging out if-then rules (rough sets)"
      ("1-4: features to use   C: answer to study (" ++ (if wTarget w == 1 then "warm" else "not warm") ++ ")   space: walk through the reducts   A: auto " ++ onOff (wAuto w) ++ "   R: restart   S: save")
  , Pictures [ Pictures [Color (col (if on then mossC else paperC)) (rectTL cx 104 126 32), Color (col (if on then mossC else ruleC)) (frameTL 1.5 cx 104 126 32), txtC 14 (if on then sheetC else dimC) (cx + 63) 126 (show (j + 1) ++ "  " ++ n)]
             | (j, (n, on)) <- zip [0 :: Int ..] (zip attName (wUse w)), let cx = 40 + i2f j * 138 ]
  , Pictures (map boxPic (boxes env (wUse w)))
  , Pictures [ Pictures [drawCup (cO c) x y (s * 0.7), dotRing 1.6 plumC (if cD c == 1 then plumC else sheetC) (x + s * 0.3) (y - s * 0.34) 11]
             | (c, (x, y, s)) <- zip (V.toList makeCases) (fromMaybe (slots env (wUse w)) (wSlot w)) ]
  , drawSide w (envW env - 390) 118 350
  , footNote env "Synthetic ratings: 12 cups x 2 people = 24 cases (filled dot = warm). The rule is our own model"
  , drawSelfTest env selfTest ]
  where
    boxPic (g, (x, y, bw, bh)) = Pictures
      [ Color (colA (if every then 46 else if some then 50 else 30) c) (rectTL x y bw bh)
      , Color (col c) (frameTL (if some then 2.6 else 1.2) x y bw bh)
      , Pictures [ txt 14 inkC (x + 10) (y + 20 + 18 * i) s | (i, s) <- zip [0 ..] (names g) ]
      , txt 14 c (x + 10) (y + bh - 10) (if every then "certainly yes" else if some then "cannot say" else "no") ]
      where
        m = length (filter ((== wTarget w) . ans) g)
        every = m == length g
        some = m > 0
        c = if every then plumC else if some then ochreC else mossC
    names g = case g of
      (i : _) | Just c <- makeCases V.!? i ->
        let part = [ attVal j v | (j, v, u) <- zip3 [0 ..] (cA c) (wUse w), u, j < 3 ]
            hand = [ "handle: " ++ attVal 3 v | (v, True) <- drop 3 (zip (cA c) (wUse w)) ]
            ls = [ intercalate "/" part | not (null part) ] ++ hand
        in if null ls then ["(all look the same)"] else ls
      _ -> []

drawSide :: World -> Float -> Float -> Float -> Picture
drawSide w x y wd = Pictures
  [ txt 14 inkC x y "lower <= the set itself <= upper"
  , Pictures [ Pictures [Color (colA 60 c) (rectTL x (yy - 16) (i2f v / 24 * wd) 24), txt 14 inkC (x + 8) (yy + 1) n, txtR 15 c (x + wd) (yy + 2) (show v)]
             | (i, (n, v, c)) <- zip [0 ..] [("lower (certain)", length lo, plumC), ("answered " ++ word, length (filter ((== t) . cD) (V.toList makeCases)), inkC), ("upper (possible)", length up, ochreC)], let yy = y + 32 + i * 32 ]
  , txt 14 dc x y2 ("clearly decided: " ++ show now ++ " / 24 cases")
  , txt 14 dc x (y2 + 19) (if now == full then "(same as with all features)" else "(with all features: " ++ show full ++ ")")
  , txt 14 inkC x (y2 + 50) "reducts: smallest sets that suffice"
  , Pictures [ txt 14 (if on then plumC else dimC) (x + 10) (y2 + 74 + i * 22) ((if on then "> " else "- ") ++ names r) | (i, r) <- zip [0 ..] reducts, let on = r == wUse w ]
  , txt 14 dimC (x + 10) (y2 + 76 + nR * 22) ("in every reduct (core): " ++ (if null core then "none" else intercalate ", " core))
  , txt 14 inkC x y3 ("rules found: " ++ show (length rules))
  , if null rules then txt 14 badC (x + 10) (y3 + 28) "no certain rule from these" else Blank
  , Pictures [ Pictures [Color (colA 24 plumC) (rectTL x (y3 + 12 + i * 52) wd 46), para (x + 10) (y3 + 31 + i * 52) (wd - 14) inkC (ruleText r t ++ " (" ++ show (ruHit r) ++ ")")] | (i, r) <- zip [0 ..] (take 6 rules) ] ]
  where
    t = wTarget w
    word = if t == 1 then "warm" else "not warm"
    (lo, up) = approx (wUse w) t
    full = certain everyA
    now = certain (wUse w)
    dc = if now == full then mossC else badC
    y2 = y + 150
    nR = i2f (length reducts)
    names r = intercalate " + " [ n | (n, True) <- zip attName r ]
    core = [ n | (j, n) <- zip [0 ..] attName, all (\r -> at' r j False) reducts ]
    y3 = y2 + 116 + nR * 22
    rules = rulesOf (wUse w) t

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just (KC c) | c `elem` "1234" -> let j = fromEnum c - fromEnum '1' in pure w { wUse = [ if i == j then not u else u | (i, u) <- zip [0 ..] (wUse w) ], wAuto = False }
  Just (KC 'c') -> pure w { wTarget = 1 - wTarget w }
  Just (KC ' ') -> let i = headOr (-1) [ k | (k, r) <- zip [0 ..] reducts, r == wUse w ] in pure w { wUse = at' reducts ((i + 1) `mod` max 1 (length reducts)) everyA, wAuto = False }
  Just (KC 'a') -> pure w { wAuto = not (wAuto w), wClock = 0 }
  Just (KC 'r') -> pure start11
  Just (KC 's') -> saveSvg "rough_set_rules" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 特徴を 1 つずつ外して、「はっきり言える件数」が減らないものをさがそう。それは答えに関係ない特徴？
-- 2. 取っ手は、形を見ればわかる。だから縮約は 2 つある。どちらを使うのが、作る人にとって便利？
-- 3. 黄土色の箱（どちらとも言えない）を減らすには、どんな特徴を足せばよいだろう
-- 4. ★ plantW の 2 を 1 に変えると、境界はどうなる？ 縮約は変わる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("下近似 ⊆ もとの集まり ⊆ 上近似（特徴の組 16 通り × 答え 2 通り。どちらも等しくない場合が " ++ show strict ++ " 通り）", and [ sub lo (set d) && sub (set d) up | (d, lo, up) <- allA ] && strict > 5)
  , ("「あたたかい」の上近似 = 全体 − 「あたたかくない」の下近似", length up1 == 24 - length lo0 && all (`notElem` lo0) up1 && length up1 > length lo1)
  , ("特徴をふやして、はっきり言える件数が減ることはない", and [ certain (subsetOf (b .|. 2 ^ j)) >= certain (subsetOf b) | b <- [0 .. 15], j <- [0 .. 3 :: Int] ] && certain (bits "1000") < certain (bits "1010"))
  , ("縮約は「形 + 素材」と「素材 + 取っ手」の 2 つ（色はいらない）", sort reducts == sort [bits "0011", bits "1010"])
  , ("縮約は下近似をそのまま保ち、1 つでも外すと減る", all (\r -> all (\d -> sort (fst (approx r d)) == sort (fst (approx everyA d))) [0, 1] && and [ certain [ q && k /= j | (k, q) <- zip [0 ..] r ] < certain r | (j, True) <- zip [0 :: Int ..] r ]) reducts)
  , ("取り出した規則に反する例は 1 つもなく、はっきり言える " ++ show cov ++ " 件をすべて説明する", good && cov == certain everyA && not (null (rules 0)) && not (null (rules 1))) ]
  where
    bits = map (== '1')
    cs = V.toList makeCases
    set d = [ i | (i, c) <- zip [0 ..] cs, cD c == d ]
    sub a b = all (`elem` b) a
    allA = [ (d, lo, up) | b <- [0 .. 15], d <- [0, 1], let (lo, up) = approx (subsetOf b) d ]
    strict = length [ () | (d, lo, up) <- allA, length lo < length (set d), length (set d) < length up ]
    (lo1, up1) = approx everyA 1
    (lo0, _) = approx everyA 0
    rules = rulesOf (bits "1010")
    hits = [ (d, i, cD c) | d <- [0, 1], r <- rules d, (i, c) <- zip [0 :: Int ..] cs, fits r c ]
    good = and [ d == e | (d, _, e) <- hits ]
    cov = length (nub [ (d, i) | (d, i, _) <- hits ])

-- ==================================================
-- ここから下は「感性データの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（植物標本：生成りの台紙、深い苔の緑、黄土、梅紫）
type RGB = (Float, Float, Float)

paperC :: RGB
paperC = (246, 240, 224)                      -- 台紙

sheetC :: RGB
sheetC = (253, 250, 241)                      -- 標本カード

ruleC :: RGB
ruleC = (208, 198, 172)                       -- けい線

inkC :: RGB
inkC = (40, 48, 38)                           -- 文字

dimC :: RGB
dimC = (104, 106, 88)                         -- うすい文字

mossC :: RGB
mossC = (58, 94, 62)

ochreC :: RGB
ochreC = (190, 128, 34)

plumC :: RGB
plumC = (128, 54, 94)

badC :: RGB
badC = (196, 50, 40)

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

i2d :: Int -> Double
i2d = fromIntegral

i2f :: Int -> Float
i2f = fromIntegral

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

-- リストの要素を全部、今すぐ計算する
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs

secs :: Float -> Double                       -- 1 フレームの長さ（長すぎるときは 0.05 秒で切る）
secs dt = clampv (realToFrac dt) 0 0.05

-- 目標へ近づく割合（1 秒あたり k の速さ。フレームの長さによらない）
follow :: Double -> Double -> Double
follow k dt = 1 - exp (negate dt * k)

onOff :: Bool -> String
onOff b = if b then "on" else "off"

-- ---- 合成の評価データ：12 個のカップ × 10 組のことば × 30 人（この教材で決めた模型。人についての事実ではない）
data Cup = Cup { cForm, cColr, cMat :: !Int } deriving Eq   -- 形 0 丸い・1 まっすぐ・2 角ばった、色 0 淡い・1 深い、素材 0 土もの・1 ガラス

cupOf :: Int -> Cup                           -- カップの番号 0〜11 → 形・色・素材
cupOf o = Cup (o `div` 4) ((o `div` 2) `mod` 2) (o `mod` 2)

-- ---- カップの絵（gloss にはグラデーションがないので、細いたての帯を並べて丸みを出す）
drawCup :: Int -> Float -> Float -> Float -> Picture   -- カップ o を、中心 (x, y)、高さ s で
drawCup o x y s = Translate x y (Scale s s (fromMaybe Blank (cupPics V.!? (2 * o + (if s < 36 then 0 else 1)))))

cupPics :: V.Vector Picture                   -- 12 個 ×（小さい絵・大きい絵）。1 度だけ作って使い回す
cupPics = V.fromList [ cupShape 1 big (cupOf o) | o <- [0 .. 11], big <- [False, True] ]

cupShape :: Float -> Bool -> Cup -> Picture   -- 高さ 1 のカップ
cupShape al big (Cup form colr mt) = Pictures ([ rgba (80, 66, 40) 0.16 (ellP 0.04 (bot + 0.02) (bw + 0.14) 0.05), handle, body ] ++ [ shine | big ] ++ [rim])
  where
    rgba c a p = Color (colA (255 * a * al) c) p
    white = (255, 255, 255)
    b = if colr == 0 then (219, 178, 104) else (122, 52, 90)
    lite = mixCol b (255, 250, 235) 0.42
    dark = mixCol b (30, 22, 26) 0.38
    tw = at' [0.44, 0.33, 0.45] form 0.4
    bw = at' [0.2, 0.31, 0.27] form 0.3
    top = -0.36
    bot = 0.42
    rh = if form == 2 then 0.07 else 0.085
    strokeU w ps = Pictures (zipWith (thickLine w) ps (drop 1 ps))
    -- 取っ手（角ばったカップには、ない）
    handle = case form of
      0 -> hCol (strokeU 0.075 [ (0.42 + 0.15 * cos t * cos 0.2 - 0.17 * sin t * sin 0.2, -0.08 + 0.15 * cos t * sin 0.2 + 0.17 * sin t * cos 0.2) | k <- [0 .. 14 :: Int], let t = -1.9 + 4.1 * i2f k / 14 ])
      1 -> hCol (strokeU 0.045 [(tw - 0.01, -0.22), (tw + 0.17, -0.18), (tw + 0.13, 0.18), (tw - 0.02, 0.2)])
      _ -> Blank
    hCol = if mt == 1 then rgba (mixCol b white 0.35) 0.75 else rgba (mixCol b dark 0.35) 1
    -- 胴の輪郭（どの形も、へこみのない多角形）
    outline = case form of
      0 -> let side = [ (bez3 (-tw) (-tw - 0.02) (-bw - 0.13) (-bw) u, bez3 top 0.12 (bot - 0.02) bot u) | k <- [0 .. 10 :: Int], let u = i2f k / 10 ]
           in side ++ reverse [ (negate u, v) | (u, v) <- side ]
      1 -> [(-tw, top)] ++ [ (bw * (2 * u - 1), bot + 0.1 * u * (1 - u)) | k <- [0 .. 8 :: Int], let u = i2f k / 8 ] ++ [(tw, top)]
      _ -> [(-tw, top), (-bw, bot), (-bw * 0.45, bot + 0.035), (bw * 0.45, bot + 0.035), (bw, bot), (tw, top)]
    bez3 p0 p1 p2 p3 u = let w = 1 - u in w * w * w * p0 + 3 * w * w * u * p1 + 3 * w * u * u * p2 + u * u * u * p3
    clipBand x0 x1 = clipHalf (\(u, _) -> u - x0) . clipHalf (\(u, _) -> x1 - u)
    shades = if big then 14 else 5 :: Int
    body
      | mt == 0 = Pictures ([ rgba (clayAt ((i2d k + 0.5) / i2d shades)) 1 (Polygon (clipBand (xs k) (if al < 1 then xs (k + 1) else tw + 1) outline)) | k <- [0 .. shades - 1] ] ++ facets ++ [ Pictures (speckles ++ [glaze]) | big ])
      | otherwise = Pictures (rgba b 0.38 (Polygon outline) : [ rgba b a (Polygon (clipBand x0 x1 outline)) | (x0, x1, a) <- [(-1, -tw * 0.86, 0.34), (-1, -tw * 0.7, 0.2), (tw * 0.6, 1, 0.16), (tw * 0.78, 1, 0.26), (tw * 0.9, 1, 0.3)] ] ++ facets)
    xs k = -tw + 2 * tw * i2f k / i2f shades
    clayAt u                                  -- 土もの：左のふちから、明るい所、もとの色、暗い右へ
      | u < 0.3 = mixCol (mixCol b dark 0.35) lite (u / 0.3)
      | u < 0.62 = mixCol lite b ((u - 0.3) / 0.32)
      | otherwise = mixCol b dark ((u - 0.62) / 0.38)
    facets
      | form /= 2 = []
      | otherwise = [ rgba c 0.2 (Polygon [(k * tw, top), (k * tw * 0.45, top), (k * bw * 0.45, bot + 0.035), (k * bw, bot)]) | (k, c) <- [(-1, white), (1, (30, 15, 25))] ]
    speckles = [ rgba dark 0.5 (rectTL u v 0.014 0.012) | i <- [0 .. 25 :: Int], let u = -0.44 + 0.88 * fract (i2f i * 0.618034), let v = top + 0.06 + 0.7 * fract (i2f i * 0.754877), abs u < tw - (tw - bw) * ((v - top) / (bot - top)) - 0.02 ]
    glaze = rgba (mixCol lite white 0.3) 0.55 (Polygon (clipHalf (\(_, v) -> top + 0.11 - v) outline))
    shine = if mt == 1 then rgba white 0.7 (Polygon [(-tw * 0.72, top + 0.1), (-tw * 0.55, top + 0.1), (-bw * 0.62, bot - 0.1), (-bw * 0.8, bot - 0.1)]) else Blank
    ring' = if form == 2 then [(-tw, top), (-tw * 0.45, top - rh), (tw * 0.45, top - rh), (tw, top), (tw * 0.45, top + rh), (-tw * 0.45, top + rh)] else ellPts 0 top tw rh
    rim = Pictures [ (if mt == 1 then rgba (mixCol b white 0.6) 0.55 else rgba (mixCol b (20, 14, 16) 0.55) 1) (Polygon ring')
                   , (if mt == 1 then rgba (mixCol b white 0.25) 1 else rgba lite 1) (strokeU 0.022 (ring' ++ take 1 ring')) ]

-- へこみのない多角形を、f >= 0 の側だけに切る
clipHalf :: (Point -> Float) -> [Point] -> [Point]
clipHalf f ps = concat (zipWith edge ps (drop 1 ps ++ take 1 ps))
  where
    edge p@(x0, y0) q@(x1, y1)
      | a >= 0 && b >= 0 = [p]
      | a >= 0 = [p, cut]
      | b >= 0 = [cut]
      | otherwise = []
      where { a = f p; b = f q; t = a / (a - b); cut = (x0 + (x1 - x0) * t, y0 + (y1 - y0) * t) }

ellPts :: Float -> Float -> Float -> Float -> [Point]   -- だ円の輪郭
ellPts cx cy rx ry = [ (cx + rx * cos t, cy + ry * sin t) | k <- [0 .. 23 :: Int], let t = 2 * pi * i2f k / 24 ]

ellP :: Float -> Float -> Float -> Float -> Picture     -- 塗ったただ円
ellP cx cy rx ry = Polygon (ellPts cx cy rx ry)

-- ---- 名札の置き場所をさがす道具（重なりがいちばん小さい所へ。乱数なし）
type Box = (Float, Float, Float, Float)       -- 左上 (x, y)、幅、高さ

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env ps = Translate (negate (envW env) / 2) (envH env / 2) (Scale 1 (-1) (Pictures (Color (col paperC) (rectTL 0 0 (envW env) (envH env)) : ps)))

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

circleAt :: Float -> Float -> Float -> Picture -- 中心 (x, y)、直径 d の円
circleAt x y d = Translate x y (disc (max 0 d / 2))

ringAt :: Float -> Float -> Float -> Float -> Picture   -- 直径 d、太さ wt の輪
ringAt x y d wt = Translate x y (ring (max 0 d / 2) wt)

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

-- 縁どりのある円（中心 (x, y)、直径 d、縁の太さ wt）
dotRing :: Float -> RGB -> RGB -> Float -> Float -> Float -> Picture
dotRing wt edge inside x y d = Pictures [Color (col inside) (circleAt x y d), Color (col edge) (ringAt x y d wt)]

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
drawSelfTest env rs = txtR 14 (if all snd rs then mossC else badC) (envW env - 32) (envH env - 16) (selfTestLine rs)
