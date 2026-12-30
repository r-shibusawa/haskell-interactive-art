-- ============================================
-- 09 順番が違っても同じになる ─ 買い物メモの 1 字 1 字に、消えない番号（書いた順の数・書いた人）を付ける。
-- 「どの番号の字の右に入れたか」「どの番号の字を消したか」だけを送れば、どんな順でとどいても、同じ文になる（CRDT の 1 つ）。
-- 電波がない所で書いて、あとで合流してもよい。消した字は、番号だけ残して見えなくする。だから、おくれて来た字にも居場所がある。
-- 文は日本語（1 ます = 1 字）。画面では、1 字ずつローマ字で見せる。
-- 1〜3 つなぐ・切る　N 書く　X 消す　M 全員つなぐ　G 消した字のあと　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Monad (foldM)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (find, findIndex, foldl', permutations, sortBy)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Set as Set
import qualified Data.Vector as V
import qualified Data.Vector.Mutable as VM
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

names :: [String]
names = ["Hana", "Sora", "Umi"]

colW :: Int -> RGB
colW i = at' [coral, sora, mori] i ink

markW :: Int -> Int                           -- 人ごとのしるしの形
markW i = at' [4, 1, 2] i 0

firstS :: String                              -- ★ はじめの文（buy at the morning market）
firstS = "朝市で買う"

adds :: [[String]]                            -- ★ 書き足すことば（flowers, seeds too, at six / bread, eggs, three / fish, salt and, cheaply）
adds = [["花を、", "たねも、", "六時に"], ["パンを、", "卵を、", "三つ"], ["魚を、", "塩と、", "安く"]]

readK :: Char -> Maybe [String]               -- 漢字の読み（2 行に分けられるように、音ごと）
readK c = lookup c (zip "朝市買花六時卵三魚塩安" (map words ["a sa", "i chi", "ka", "ha na", "ro ku", "ji", "tama go", "mi", "saka na", "shi o", "ya su"]))

ro :: String -> String
ro = concat . romaji (\_ c _ -> fmap concat (readK c))

-- ---- 記録 = 操作の集まり。番号 (7, 1) = 7 番めの、1 の人の字
type Id = (Int, Int)
data Op = Put { oId :: !Id, oUp :: !Id, oC :: !Char } | Era { oId :: !Id }     -- 入れる（左どなりの字の番号、字）、消す（消す字の番号）

root :: Id                                    -- 文のはじめ
root = (0, -1)

isPut :: Op -> Bool
isPut o = case o of { Put {} -> True; _ -> False }

tag :: Op -> (Bool, Id)
tag o = (isPut o, oId o)

newer :: Id -> Id -> Ordering                 -- 新しい番号ほど前。同じ数なら人の番号で決める
newer (n, a) (m, b) = compare m n <> compare b a

putOp :: [Op] -> Int -> Id -> Char -> Op      -- 見たことのあるどの数よりも、大きい数を付ける
putOp ops who = Put (foldl' max 0 [ fst (oId o) | o <- ops, isPut o ] + 1, who)

join' :: [Op] -> [Op] -> [Op]                 -- 合流 = 集まりの和。同じ操作は 1 つだけ
join' a b = a ++ [ o | o <- b, Set.notMember (tag o) has ] where has = Set.fromList (map tag a)

readOps :: [Op] -> [(Op, Bool)]               -- 集まり → 文（字と、消されたか）。とどいた順は使わない
readOps ops = go root
  where
    kids = Map.map (sortBy (\a b -> newer (oId a) (oId b))) (Map.fromListWith (flip (++)) [ (oUp o, [o]) | o <- ops, isPut o ])
    gone = Set.fromList [ oId o | o <- ops, not (isPut o) ]
    go k = concat [ (o, Set.member (oId o) gone) : go (oId o) | o <- Map.findWithDefault [] k kids ]

alive :: [Op] -> [Op]
alive ops = [ o | (o, False) <- readOps ops ]

textOf :: [Op] -> String
textOf = map oC . alive

data Fly = Fly { fFrom, fTo :: !Int, fO :: !Op, fT, fNeed :: !Double }
data World = World
  { sets :: ![[Op]], nets :: ![Bool], arrived :: ![[Op]], fly :: ![Fly], clock :: !Double, stage, turn :: !Int, ghost :: !Bool, who0, seed0 :: !Int, rng :: !Rng, auto :: !Bool }

begin :: World -> World
begin w = w { rng = rngOf (900 + seed0 w), turn = 0, sets = replicate 3 base, nets = [True, True, True], arrived = [[], [], []], fly = [], clock = 0, stage = 0, who0 = 0 }
  where base = baseOf firstS

baseOf :: String -> [Op]
baseOf = foldl' (\b c -> b ++ [putOp b 0 (case reverse b of { (o : _) -> oId o; _ -> root }) c]) []

start09 :: World
start09 = begin (World [] [] [] [] 0 0 0 True 0 1 (rngOf 1) True)

setOf :: Int -> World -> [Op]
setOf i w = at' (sets w) i []

netOf :: World -> Int -> Bool
netOf w i = at' (nets w) i False

send :: Int -> Op -> World -> World
send i o w = w { sets = modifyAt i (`join'` [o]) (sets w), arrived = modifyAt i (++ [o]) (arrived w) }

writeW :: Int -> World -> World               -- 電話 i で、ことばを 1 つ書き足す（合成の書き手）
writeW i w
  | length t > 22 = w
  | otherwise = fst (foldl' (\(v, u) c -> let o = putOp (setOf i v) i u c in (send i o v, oId o)) (w, up) (at' (at' adds i []) k ""))
  where
    k = turn w `mod` 3
    t = alive (setOf i w)
    idAt j = case drop j t of { (o : _) -> oId o; _ -> root }
    up = case findIndex ((== '買') . oC) t of { Just j | k /= 2 && j >= 1 -> idAt (j - 1); _ -> idAt (max 0 (length t - 3)) }

erase :: Int -> World -> World
erase i w = if length t > 3 then send i (Era (at' (map oId t) j root)) w { rng = g } else w
  where { t = alive (setOf i w); (j, g) = runRand (rndInt (length t)) (rng w) }

sync :: Double -> World -> World              -- つながっている電話どうしで、足りない操作を、ばらばらの順でとどける
sync dt w0 = w2 { fly = [ f | f <- fs, fT f < fNeed f, netOf w2 (fFrom f), netOf w2 (fTo f) ] }
  where
    w1 = foldl' offer w0 [ (i, j) | i <- [0 .. 2], j <- [0 .. 2], i /= j, netOf w0 i, netOf w0 j ]
    offer w (i, j)
      | null miss = w
      | otherwise = let (new, g) = runRand (do { k <- rndInt (length miss); u <- rnd; if u < 0.35 then fmap (\v -> [ Fly i j o 0 (0.5 + 0.9 * v) | o <- take 1 (drop k miss) ]) rnd else pure [] }) (rng w) in w { fly = fly w ++ new, rng = g }
      where { has = Set.fromList (map tag (setOf j w) ++ [ tag (fO f) | f <- fly w, fTo f == j ]); miss = [ o | o <- setOf i w, Set.notMember (tag o) has ] }
    fs = [ f { fT = fT f + dt } | f <- fly w1 ]
    w2 = foldl' (\w f -> if netOf w (fTo f) && tag (fO f) `notElem` map tag (setOf (fTo f) w) then send (fTo f) (fO f) w else w) w1 [ f | f <- fs, fT f >= fNeed f ]

plan :: [(Double, World -> World)]            -- 自動デモの筋書き
plan =
  [ (1, net [False, True, False]), (2, writeW 0), (2.8, writeW 1), (3.6, writeW 2), (4.4, erase 1), (6.4, net [True, True, True]), (11, \w -> net [True, False, False] w { turn = turn w + 1 })
  , (12, writeW 1), (12.8, writeW 2), (13.6, writeW 0), (14.2, erase 2), (16, net [True, True, True]), (21, \w -> begin w { seed0 = seed0 w + 1 }) ]
  where net n w = w { nets = n }

main :: IO ()
main = runSketch (sketch "117-09 Same text in any order" start09)
  { skBack = col board
  , skStart = \_ -> printSelfTest selfTest >> pure start09
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "crdt" env (scene env w) >> pure w
      k -> pure (onEvent env ev k w) }

step :: Double -> World -> World
step dt w0 = sync dt (if auto w0 then next w0 { clock = clock w0 + dt } else w0)
  where next w = case drop (stage w) plan of { ((t, f) : _) | clock w >= t -> f w { stage = stage w + 1 }; _ -> w }

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w
  | Just (mx, my) <- clickOf env ev = let i = floorI (f2d ((mx - 30) / ((envW env - 100) / 3 + 20))) in if i >= 0 && i < 3 && my > 88 && my < 88 + (envH env - 134) * 0.45 then flipN i else w
  | otherwise = case k of
      Ch 'a' -> w { auto = not (auto w) }
      Ch 'r' -> start09
      Ch 'n' -> let { v = writeW (who0 w) m; q = (who0 w + 1) `mod` 3 } in v { who0 = q, turn = if q == 0 then turn v + 1 else turn v }
      Ch 'x' -> erase (who0 w) m
      Ch 'm' -> m { nets = [True, True, True] }
      Ch 'g' -> m { ghost = not (ghost w) }
      _ | digitOf k >= 1 && digitOf k <= 3 -> flipN (digitOf k - 1)
      _ -> w
  where
    m = w { auto = False }
    flipN i = m { nets = modifyAt i not (nets w) }

scene :: Env -> World -> Picture
scene env w = view env (
  [ boardBg env
  , hudTitle env "Same text in any order" "1-3 (or click) connect / cut that phone   N write in turn   X erase   M connect all   G traces of erased letters   A auto   R restart   S save" ]
  ++ [ drawPhone w i (30 + i2f i * (pw + 20)) 88 pw h1 | i <- [0 .. 2] ]
  ++ [ drawFly w 88 h1 pw, drawArcs w 30 y2 (envW env * 0.62) h2, drawArrived w (envW env * 0.62 + 50) y2 (envW env * 0.38 - 80) h2
     , note env "Reaching the same text and making sense are different. A person reads and mends it last.", autoBadge env (auto w), drawSelfTest env ])
  where { h = envH env - 134; h1 = h * 0.45; pw = (envW env - 100) / 3; y2 = 88 + h1 + 34; h2 = h - h1 - 34 }

glyph :: Char -> Float -> Float -> Float -> RGB -> Picture     -- 1 字の読み（中心 x、中ほどの y、幅）。入らなければ 2 行
glyph c cx cy wMax cc = case readK c of
  Just [a, b] | textW (a ++ b) 15 > wMax -> Pictures [sayFit a cx (cy - 1) cc 14 C wMax, sayFit b cx (cy + 12) cc 14 C wMax]
              | otherwise -> say (a ++ b) cx (cy + 5) cc (min 20 (max 14 (15 * wMax / max 1 (textW (a ++ b) 15)))) C
  _ -> let { s = ro [c]; q = if s == "-" then "--" else s } in sayFit q cx (cy + 5) cc (if wMax > 30 then 18 else 14) C wMax

letters :: [(Op, Bool)] -> Float -> Float -> Float -> Float -> Float -> Bool -> Picture     -- 字のます（幅 cs、高さ ch、番号つきか）
letters t x y wd cs ch tags = Pictures (concat
  [ [ roundA 255 (if dead then (236, 231, 222) else if n <= length firstS then (246, 240, 228) else mixCol (colW who) kami 0.68) 4 (cx + 1) cy (cs - 3) (ch - 2), glyph (oC o) (cx + cs / 2 - 0.5) (cy + ch / 2 - 1) (cs - 5) (if dead then (128, 120, 110) else ink) ]
    ++ [ seg 255 2 aka (cx + 6) (cy + ch - 8) (cx + cs - 8) (cy + 6) | dead ] ++ [ sayFit (show n ++ "-" ++ show who) (cx + cs / 2 - 1) (cy + ch + 11) dimc 14 C (cs - 2) | tags ]
  | (k, (o, dead)) <- ixs t, let { cx = x + i2f (k `mod` per) * cs; cy = y + i2f (k `div` per) * (ch + 15); (n, who) = oId o } ])
  where per = max 1 (floorI (f2d (wd / cs) + 1e-3))

drawPhone :: World -> Int -> Float -> Float -> Float -> Float -> Picture
drawPhone w i x y wd h = Pictures (
  [ roundA 50 (60, 46, 30) 20 (x + 3) (y + 5) wd h, roundA 255 (if on then mixCol ink kuri 0.2 else (140, 132, 122)) 20 x y wd h, roundA 255 kami 12 (x + 9) (y + 9) (wd - 18) (h - 18)
  , markShape (markW i) (x + 32) (y + 32) 10 (colW i), say (show (i + 1) ++ "  " ++ at' names i "" ++ "'s phone") (x + 50) (y + 38) ink 15 L, say (if on then "connected" else "no signal") (x + wd - 20) (y + 37) (if on then okc else badc) 14 R ]
  ++ [ boxA 255 (if on then okc else linec) (x + wd - 136 + i2f k * 8) (y + 32 - i2f k * 5) 5 (6 + i2f k * 5) | k <- [0 .. 2 :: Int] ]
  ++ [ letters t (x + 22) (y + 56) (wd - 40) cs cs True, say (if miss > 0 then "operations not here yet: " ++ show miss else if same then "all 3 phones have the same text" else "") (x + 22) (y + h - 22) (if miss > 0 then badc else okc) 14 L ])
  where
    on = netOf w i
    t = [ q | q@(_, dead) <- readOps (setOf i w), ghost w || not dead ]
    cs = fromMaybe 27 (find (\v -> i2f (ceiling' (i2d (length t) / i2d (floorI (f2d ((wd - 40) / v))))) * (v + 15) < h - 100) [54, 44, 34])
    ceiling' v = negate (floorI (negate v))
    same = all (\q -> textOf q == textOf (setOf i w)) (sets w)
    miss = Set.size (Set.fromList (map tag (concat (sets w)))) - length (setOf i w)

drawFly :: World -> Float -> Float -> Float -> Picture     -- 行きかう操作
drawFly w y h wd = Pictures (
  seg 255 4 linec (cx 0) yy (cx 2) yy : [ seg 255 4 mori (cx i) (y + h) (cx i) yy | i <- [0 .. 2], netOf w i ]
  ++ [ Pictures [roundA 255 kami 4 (px - 17) (yy - 13) 34 26, frameR 2 (colW (snd (oId o))) 4 (px - 17) (yy - 13) 34 26, if isPut o then sayFit (ro [oC o]) px (yy + 5) ink 14 C 30 else markShape 5 px yy 7 aka]
     | f <- fly w, let { o = fO f; px = cx (fFrom f) + (cx (fTo f) - cx (fFrom f)) * d2f (fT f / fNeed f) } ])
  where { cx i = 30 + i2f i * (wd + 20) + wd / 2; yy = y + h + 16 }

drawArcs :: World -> Float -> Float -> Float -> Float -> Picture     -- どの字の右に入れたか
drawArcs w x y wd h = Pictures (
  sheet x y wd h "All merged: line = \"put to the right of this letter\". Right of the same letter, newer first" hima
  : [ linePA 255 2 (if fst (oId o) <= length firstS then (150, 142, 132) else colW (snd (oId o))) (arcPts ((xa + xb) / 2) (yy - 4) (xb - xa) (2 * min (h - 140) (22 + i2f d * 13)) pi (2 * pi))
    | (k, (o, _)) <- ixs t, Just a <- [Map.lookup (oUp o) pos], let { d = k - a; xa = x0 + (i2f a + 0.5) * cs; xb = x0 + (i2f k + 0.5) * cs }, d >= 1 ]
  ++ [ letters t x0 yy (wd - 50) cs 34 (cs > 33), sayFit ("reads: " ++ ro (textOf ops)) (x + 25) (y + h - 12) ink 15 L (wd - 50) ])
  where
    ops = foldl' join' [] (sets w)
    t = readOps ops
    cs = min 38 ((wd - 50) / i2f (max 1 (length t)))
    x0 = x + 25
    yy = y + h - 88
    pos = Map.fromList [ (oId o, k) | (k, (o, _)) <- ixs t ]

drawArrived :: World -> Float -> Float -> Float -> Float -> Picture  -- とどいた順（電話ごとにちがう）
drawArrived w x y wd h = Pictures (
  sheet x y wd h "Order of arrival (differs by phone)" coral
  : concat [ markShape (markW i) (x + 28) (yy + 16) 8 (colW i) : [ say "nothing written yet" (x + 48) (yy + 20) dimc 14 L | null l ]
             ++ concat [ [ roundA 255 (if isPut o then mixCol (colW (snd (oId o))) kami 0.6 else (244, 226, 220)) 3 cx cy (cs - 2) 32, if isPut o then glyph (oC o) (cx + cs / 2 - 1) (cy + 16) (cs - 3) ink else markShape 5 (cx + cs / 2 - 1) (cy + 16) 6 aka ]
                       | (k, o) <- ixs (drop (length l - per * 2) l), let { cx = x + 48 + i2f (k `mod` per) * cs; cy = yy + i2f (k `div` per) * 34 } ]
           | (i, l) <- ixs (arrived w), let yy = y + 40 + i2f i * (h - 78) / 3 ]
  ++ [ sayFit (if same then "Different orders, same set: the same text" else "The sets still differ. Connect and they match") (x + 18) (y + h - 14) (if same then okc else ink) 14 L (wd - 36) ])
  where
    cs = 27
    per = max 1 (floorI (f2d ((wd - 60) / cs)))
    s0 = setOf 0 w
    same = all (\q -> length q == length s0 && textOf q == textOf s0) (sets w)

-- ---------- やってみよう ----------
-- 1. 3 台とも切ってから N を 3 回。M でつなぐと、だれのことばが前に来る？ 番号を見て説明しよう
-- 2. 1 台を切ったまま、ほかの 2 台で字を消す。あとでつなぐと、消した字はもどる？
-- 3. G で消した字のあとをかくそう。ずっと使っていると、あとは増えていく。困ることは？
-- 4. ★ newer の「<> compare b a」を消すと、同じ数の番号で何が起きる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("6 つの操作の 720 通りのとどき方で、どれも同じ文", length orders == 720 && all (\o -> textOf (foldl' (\s v -> join' s [v]) base o) == textOf (base ++ six)) orders)
  , ("同じ場所に続けて書いた 2 人のことばは、まざらない", drop 1 (textOf (base ++ [p1, p2, q1, q2])) `elem` ["PQXYい", "XYPQい"])
  , ("合流：順番を入れかえても（交換）、まとめ方を変えても（結合）、2 回しても（くり返し）同じ", same (join' a b) (join' b a) && same (join' (join' a b) c) (join' a (join' b c)) && same (join' a a) a)
  , ("150 回の書き直しを、40 通りにまぜてとどけても同じ文", all ((== ref) . textOf) mixes && length ref > 10)
  , ("一度消した字は、合流のあともずっと消えたまま。消していない字は残る", and [ Set.member (oId o) gone == dead | (o, dead) <- readOps full ] && Set.size gone > 5)
  , ("番号は全部ちがう", let ids = [ oId o | o <- full, isPut o ] in Set.size (Set.fromList ids) == length ids)
  , ("左の字より先にとどいた字は、待ってから現れる", null (textOf [p2]) && textOf (p2 : p1 : take 1 base) == "あXY" && null (textOf (d1 : take 1 base))) ]
  where
    base = baseOf "あい"
    b0 = case base of { (o : _) -> oId o; _ -> root }
    p1 = putOp base 0 b0 'X'
    p2 = putOp (base ++ [p1]) 0 (oId p1) 'Y'
    q1 = putOp base 1 b0 'P'
    q2 = putOp (base ++ [q1]) 1 (oId q1) 'Q'
    d1 = Era b0
    six = [p1, p2, q1, q2, d1, Era (oId p1)]
    orders = permutations six
    same s t = Set.fromList (map tag s) == Set.fromList (map tag t) && length s == length t && textOf s == textOf t
    ((a, b, c), gone, mixes) = withSeed 9 (do
      (s, g) <- foldM (\st _ -> edit st) ([base, base, base], Set.empty) [1 .. 150 :: Int]
      let { t = (at' s 0 [], at' s 1 [], at' s 2 []); f = (\(p, q, r) -> join' (join' p q) r) t }
      ms <- replicateR 40 (shuffleR f)
      pure (t, g, ms))
    full = join' (join' a b) c
    ref = textOf full
    edit (s, g) = do
      i <- rndInt 3
      u <- rnd
      let { si = at' s i []; t = alive si; add o = modifyAt i (`join'` [o]) s; idAt j = at' (map oId t) j root }
      if u < 0.6 || length t < 2
        then do { v <- rnd; up <- if v < 0.1 || null t then pure root else fmap idAt (rndInt (length t)); k <- rndInt 5; pure (add (putOp si i up (at' "あいうえお" k 'あ')), g) }
        else if u < 0.8 then fmap (\j -> (add (Era (idAt j)), Set.insert (idAt j) g)) (rndInt (length t))
        else fmap (\j -> (modifyAt i (`join'` at' s ((i + 1 + j) `mod` 3) []) s, g)) (rndInt 2)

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
-- ---- まぜる（後ろから順に、くじで選んだ所と入れかえる）
shuffleR :: [a] -> Rand [a]
shuffleR xs = fmap swaps (mapM (\i -> fmap ((,) i) (rndInt (i + 1))) [n - 1, n - 2 .. 1])
  where
    n = length xs
    swaps js = V.toList (V.modify (\v -> mapM_ (\(i, j) -> VM.swap v i j) js) (V.fromList xs))
-- ---- かなの読み：画面の文字は ASCII だけなので、字を 1 つずつローマ字にする
kanaTab :: [(Char, String)]
kanaTab = zip "あいうえおかきくけこさしすせそたちつてとなにぬねのはひふへほまみむめもやゆよらりるれろわをんーがぎぐげござじずぜぞだぢづでどばびぶべぼぱぴぷぺぽゃゅょ、。゛？［］"
  (words "a i u e o ka ki ku ke ko sa shi su se so ta chi tsu te to na ni nu ne no ha hi fu he ho ma mi mu me mo ya yu yo ra ri ru re ro wa o n - ga gi gu ge go za ji zu ze zo da ji zu de do ba bi bu be bo pa pi pu pe po ya yu yo , . \" ? [ ]")

hiraOf :: Char -> Char                        -- カタカナ → ひらがな
hiraOf c = if c >= 'ァ' && c <= 'ヶ' then toEnum (fromEnum c - 0x60) else c

-- 1 字ごとの読み（kanji = 漢字の読みの表。前の字、その字、次の字から決める）。きょ → k + yo、っ → 次の字のはじめの音、ことばの終わりの「は」→ wa
romaji :: (Char -> Char -> Char -> Maybe String) -> String -> [String]
romaji kanji s = go ' ' s
  where
    go _ [] = []
    go p (c : r) = one p c r : go c r
    base p c n = fromMaybe (fromMaybe [c] (kanji p c n)) (lookup (hiraOf c) kanaTab)
    one p c r
      | c == 'っ' || c == 'ッ' = case r of { (d : q) | (a : _) <- base c d (nxt q) -> if a == 'c' then "t" else [a]; _ -> "" }
      | c == 'は' && p /= ' ' && all (`elem` "、。") r = "wa"
      | hiraOf c `elem` "ゃゅょ" = drop (if hiraOf p `elem` "しちじ" then 1 else 0) (base p c (nxt r))
      | (d : _) <- r, hiraOf d `elem` "ゃゅょ" = let b = base p c d in take (length b - 1) b
      | otherwise = base p c (nxt r)
    nxt q = case q of { (d : _) -> d; _ -> ' ' }

noKanji :: Char -> Char -> Char -> Maybe String
noKanji _ _ _ = Nothing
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
-- ---- グラフの道具：左上 (gx, gy)、幅 gw、高さ gh、x の範囲 gx0〜gx1、y の範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX, gY :: G -> Double -> Float
gX g v = gx g + d2f (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g
gY g v = gy g + gh g - d2f (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture   -- 枠、目盛り、横と縦の名前
plotAxes g xl yl xt yt = Pictures (
  [ roundA 255 (250, 246, 237) 6 (gx g) (gy g) (gw g) (gh g), frameR 1 linec 6 (gx g) (gy g) (gw g) (gh g) ]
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
