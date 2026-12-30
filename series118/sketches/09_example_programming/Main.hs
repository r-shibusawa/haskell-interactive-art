-- ============================================
-- 09 例から手順を作る ─ 「こう直してほしい」という例を 1 つ見せると、しくみが、その例に合う手順を全部さがしだす。同じ例に合う手順は、たいてい 1 つではない。
-- 手順の部品：k 番目の語・最後の語・先頭の 1 文字・頭の 0 を取った数・決まった文字。これをつないだものを総当たりで調べ、例に合うものだけを残す。例を足すと、残りはへる（ふえることはない）。
-- 残った手順の答えが割れる行は「ここが分からない」。いちばん割れる行を 1 つ教えてもらうのが早道。
-- 行をクリック = その行の答えを教える　N すすめの行を教える　Z 1 つ取り消す　1〜3 仕事　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Exception (evaluate)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (findIndex, foldl', sort, sortBy)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isNothing, listToMaybe)
import Data.Ord (comparing)
import qualified Data.Set as Set
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

-- ---- 小さなことば：手順 = 部品の列
data Piece = WordN !Int | LastW | HeadN !Int | NumN !Int | Lit !String deriving (Eq, Ord)     -- k 番目の語、最後の語、k 番目の語の先頭 1 文字、k 番目の語の頭の 0 を取った数、決まった文字
type Prog = [Piece]

data Job = Job { jobName :: !String, rows :: ![String], rule :: !Prog }

jobs :: [Job]                                 -- ★ 仕事：もとの文字と、植えた手順（しくみは見ない。答え合わせと、教えるときだけ使う）
jobs =
  [ Job "dates" ["2026-04-18", "2026-12-25", "2027-07-09", "2026-01-30", "2027-10-05", "2026-08-08", "2027-02-14"] [NumN 1, Lit "m", NumN 2, Lit "d"]      -- 4 月 18 日 → 4m18d
  , Job "file names" ["foto_umi_007.png", "foto_yama_012.jpg", "memo_kawa_100.png", "foto_mori_003.png", "memo_umi_021.jpg", "foto_hana_008.png", "memo_sora_045.png"] [WordN 1, Lit "-", NumN 2]
  , Job "seat cards" ["aoba east 2", "midori west 14", "sora north side 8", "hana east 21", "kaze south gate 3", "mori west 6", "yuki north 10"] [HeadN 0, Lit "-", LastW] ]

capN :: Int
capN = 6000                                   -- ★ 残す手順の数の上限

cannot :: String
cannot = "(cannot)"

cut :: String -> [String]                     -- 語に分ける
cut s = case dropWhile sep s of { "" -> []; r -> let (a, b) = break sep r in a : cut b }
  where sep c = c `elem` "-_. "

piece :: Piece -> [String] -> Maybe String    -- 部品 1 つの答え（できないときは Nothing）
piece p w = case p of
  Lit s -> Just s
  LastW -> listToMaybe (reverse w)
  WordN i -> nth i
  HeadN i -> fmap (take 1) (nth i)
  NumN i -> nth i >>= \v -> if all (`elem` ['0' .. '9']) v then Just (case dropWhile (== '0') v of { "" -> "0"; r -> r }) else Nothing
  where nth i = listToMaybe (drop i w)

run :: Prog -> String -> Maybe String
run prog s = let w = cut s in fmap concat (mapM (`piece` w) prog)

price :: Prog -> Double                       -- 短い手順ほど安い。決まった文字が多いと高い
price = sumOf . map (\p -> case p of { Lit s -> 0.2 + 2 * i2d (length s); WordN _ -> 1; NumN _ -> 1; _ -> 1.1 })

nameOf :: Piece -> String
nameOf p = case p of { Lit " " -> "space"; Lit s -> s; LastW -> "last word"; WordN i -> "word " ++ show (i + 1); HeadN i -> "1st letter of " ++ show (i + 1); NumN i -> "number " ++ show (i + 1) }

piecesFor :: Int -> [Piece]
piecesFor n = LastW : concat [ [WordN i, NumN i, HeadN i] | i <- rangeN n ]

fit :: [(String, String)] -> [Prog]           -- 1 つめの例の答えを左から切っていき、合うつなぎ方を全部出す → ほかの例でふるう
fit [] = []
fit ex@((s0, o0) : _) = map snd (sortBy (comparing fst) [ (price q, q) | q <- take capN (go o0 []), all (\(s, o) -> run q s == Just o) ex ])
  where
    w = cut s0
    ps = [ (p, v) | p <- piecesFor (length w), Just v <- [piece p w], not (null v) ]
    go rest prog = case rest of               -- prog は、うしろの部品から
      [] -> [reverse prog]
      (c : more) -> concat [ go (drop (length v) rest) (p : prog) | (p, v) <- ps, take (length v) rest == v ]
                    ++ (case prog of { Lit l : q -> go more (Lit (l ++ [c]) : q); _ -> go more (Lit [c] : prog) })

data View = View { ans :: ![[(String, Int)]], split :: ![Double], best :: !(Maybe Int) }

sortRows :: [Prog] -> [String] -> [Int] -> View      -- 行ごとに、答えとその票の数。いちばん割れる行 = 教えてもらうと、残りがいちばんへる行
sortRows progs rs told = View as sp (fmap fst (foldl' (\b (i, v) -> if i `elem` told || v <= 1e-9 || maybe False (\(_, u) -> v <= u + 1e-12) b then b else Just (i, v)) Nothing (ixs sp)))
  where
    as = [ votes [ fromMaybe cannot (run p s >>= \o -> if null o then Nothing else Just o) | p <- progs ] | s <- rs ]
    votes os = let m = Map.fromListWith (\_ (n, i) -> (n + 1, i)) [ (o, (1, i)) | (i, o) <- ixs os ] in [ (o, n) | (o, (n, _)) <- sortBy (comparing (\(_, (n, i)) -> (negate n, i))) (Map.toList m) ]
    sp = [ let { n = i2d (sum (map snd a)); q (_, c) = i2d c / n } in if n > 0 then negate (sumOf [ q v * logBase 2 (q v) | v <- a ]) else 0 | a <- as ]

data World = World { auto :: !Bool, job :: !Int, told :: ![Int], left :: ![Prog], vw :: !View, wait :: !Double }

start09 :: World
start09 = pickJob 0 (World True 0 [] [] (View [] [] Nothing) 0)

jobOf :: World -> Job
jobOf w = at' jobs (job w) (Job "" [] [])

pickJob :: Int -> World -> World
pickJob j w = solve w { job = j, told = [0], wait = 0 }

solve :: World -> World
solve w = length l `seq` w { left = l, vw = sortRows l (rows j) (told w) }
  where { j = jobOf w; l = fit [ (s, fromMaybe "" (run (rule j) s)) | i <- told w, let s = at' (rows j) i "" ] }

teach :: Maybe Int -> World -> World
teach (Just i) w | i `notElem` told w = solve w { told = told w ++ [i], wait = 0 }
teach _ w = w

main :: IO ()
main = runSketch (sketch "118-09 A program from examples" start09)
  { skBack = col paper
  , skStart = \_ -> printSelfTest selfTest >> evaluate start09
  , skStep = \_ dt w -> evaluate (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "example-programming" env (scene env w) >> pure w
      k -> evaluate (onEvent env ev k w) }

step :: Double -> World -> World
step dt w0
  | auto w && wait w > (if same then 5 else 3.6) = if same then pickJob ((job w + 1) `mod` 3) w else teach (best (vw w)) w
  | otherwise = w
  where { w = w0 { wait = wait w0 + dt }; same = isNothing (best (vw w)) }

scene :: Env -> World -> Picture
scene env w = view env
  [ printBg env, hudTitle env "A program from examples" "click a row = teach its answer   N teach the suggested row   Z take one back   1-3 job   A auto   R restart   S save"
  , drawChips (map jobName jobs) (job w) 30 80, grid (gridBox env) w, side (48 + lw, 84, bw - lw - 18, h) w, autoBadge env (auto w), drawSelfTest env ]
  where { bw = envW env - 60; lw = bw * 0.56; h = envH env - 124 }

gridBox :: Env -> Box
gridBox env = (30, 118, (envW env - 60) * 0.56, envH env - 158)

rowBoxes :: Box -> World -> [Box]
rowBoxes (x, y, w, h) wd = [ (x + 10, y + 42 + i2f i * rh, w - 20, rh - 5) | i <- rangeN n ]
  where { n = length (rows (jobOf wd)); rh = min 66 ((h - 100) / i2f (max 1 n)) }

grid :: Box -> World -> Picture
grid b@(x, y, w, h) wd = Pictures (
  [ sheet x y w h "", say "original" (c1 + 34) (y + 28) dimc 14 L, say "wanted" (c2 + 14) (y + 28) dimc 14 L, say "how the answers split" (x + w - 18) (y + 28) dimc 14 R ]
  ++ [ row i s a bx | (i, (s, (a, bx))) <- ixs (zip (rows j) (zip (ans (vw wd)) (rowBoxes b wd))) ]
  ++ [ if isNothing hot then say "every row has one answer now" (x + 18) (y + h - 22) inkb 15 L else say "teaching the framed row narrows it down most" (x + 18) (y + h - 22) txo 15 L ])
  where
    j = jobOf wd
    hot = best (vw wd)
    (c1, c2) = (x + 18, x + w * 0.42)
    row i s a (bx, by, bw, bh) = Pictures (
      [ roundA 255 (if ex then palo else if isHot then (255, 244, 214) else (248, 244, 233)) 6 bx by bw bh, say (show (i + 1)) (c1 + 6) (m + 5) dimc 14 L, sayFit s (c1 + 34) (m + 6) ink 17 L (c2 - c1 - 60)
      , seg 255 1.8 dimc (c2 - 18) m (c2 - 4) m, lineP 1.8 dimc [(c2 - 9, m - 5), (c2 - 4, m), (c2 - 9, m + 5)]
      , sayFit out (c2 + 14) (m + 6) (if ex then txo else if sure then inkb else (110, 134, 180)) 18 L (x + w - 180 - c2 - 14) ]
      ++ (if ex then [say "taught" (x + w - 22) (m + 5) txo 14 R]
          else [ boxA 255 (mixCol inkb (226, 220, 206) (i2d k / i2d (min 8 (length a)))) (x + w - 172 + q) (m - 12) (max 0.5 (len - 1)) 10 | (k, (q, len)) <- ixs (take 8 (zip (scanl (+) 0 lens) lens)) ]
               ++ [ say (if sure then "all agree" else show (length a) ++ " different answers") (x + w - 22) (m + 16) (if sure then inkb else badc) 14 R ] ++ [ frameR 2.5 inko 6 bx by bw bh | isHot ]))
      where
        m = by + bh / 2
        ex = i `elem` told wd
        sure = length a == 1
        isHot = Just i == hot
        out = if ex then fromMaybe "" (run (rule j) s) else maybe "?" (\p -> fromMaybe cannot (run p s)) (listToMaybe (left wd))
        lens = [ 150 * i2f c / i2f (max 1 (length (left wd))) | (_, c) <- a ]

side :: Box -> World -> Picture
side (x, y, w, h) wd = Pictures (
  [ sheet x y w h "programs left (shortest first; orange = fixed letters)", say (show nl ++ " program" ++ (if nl == 1 then " fits " else "s fit ") ++ show nt ++ (if nt == 1 then " example" else " examples")) (x + 18) (y + 52) ink 15 L ]
  ++ [ Pictures (say (show (i + 1)) (x + 18) (y + 87 + i2f i * 36) dimc 14 L : tiles (x + 40) (y + 68 + i2f i * 36) p) | (i, p) <- ixs (take n (left wd)) ]
  ++ [ say ("and " ++ show (nl - n) ++ " more") (x + 40) (y + 68 + i2f n * 36 + 14) dimc 14 L | nl > n ]
  ++ [ seg 255 1 linec (x + 18) (yy - 22) (x + w - 18) (yy - 22), sayFit headline (x + 18) yy (if same then inkb else badc) 15 L (w - 36), sayBox body (x + 18) (yy + 24) (w - 36) dimc, sayBox "A brute-force search in a tiny language, not a large language model." (x + 18) (yy + 112) (w - 36) dimc ])
  where
    (nl, nt) = (length (left wd), length (told wd))
    n = max 0 (floor ((h - 250) / 36)) :: Int
    yy = y + h - 146
    same = isNothing (best (vw wd))
    headline | not same = "answers in this table still split"
             | nl == 1 = "only one program is left"
             | otherwise = "the " ++ show nl ++ " left all agree on this table"
    body | not same = "Silently using program 1 may fail on lower rows. Add an example, or look at the programs and choose."
         | nl == 1 = "It is the only one that fits. Still, the real rule may not exist in this language, so show the program itself to a person too."
         | otherwise = "They look different but agree here. A new row may split them, so show the program itself to a person too."
    tiles tx ty ps = case ps of
      [] -> []
      (p : rest) -> let { s = nameOf p; bw = textW s 14 + 14 } in if tx + bw > x + w - 12 then [say ".." tx (ty + 18) dimc 14 L]
        else roundA 255 (case p of { Lit _ -> palo; NumN _ -> (186, 206, 238); HeadN _ -> palm; _ -> palb }) 6 tx ty bw 27 : say s (tx + 7) (ty + 18) ink 14 L : tiles (tx + bw + 4) ty rest

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start09
  Ch 'n' -> teach (best (vw w)) m
  Ch 'z' -> if length (told w) > 1 then solve m { told = take (length (told w) - 1) (told w) } else m
  _ | d >= 1 && d <= 3 -> pickJob (d - 1) m
    | Just c <- clickOf env ev >>= chipHit (map jobName jobs) 30 80 -> pickJob c m
    | Just p <- clickOf env ev, Just i <- findIndex (inBox p) (rowBoxes (gridBox env) w) -> teach (Just i) m
  _ -> w
  where { m = w { auto = False }; d = digitOf k }

-- ---------- やってみよう ----------
-- 1. 2 番の仕事で、わくの行ではない行をクリックしてみよう。残りのへり方はどうちがう？
-- 2. 3 番の仕事で、「word 3」（3 番目の語）と「last word」（最後の語）が割れるのは、どんな行？
-- 3. 教える順番を変えても、最後に残る手順は同じ？
-- 4. ★ jobs に自分の仕事を足そう。この小さなことばでは作れない直し方は？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("残った手順は、どれも全部の例に合う（重なりもない）", and [ all (\p -> all (\(s, o) -> run p s == Just o) (take n ex)) l && Set.size (Set.fromList l) == length l | (_, ex, ls) <- js, (n, l) <- zip [1 ..] ls ])
  , ("例が 1 つだけなら、手順は何通りも残る", and [ length l > 5 && length l < capN | (_, _, l : _) <- js ])
  , ("例を足しても、残る手順は決して増えない", and [ Set.isSubsetOf (Set.fromList b) (Set.fromList a) | (_, _, ls) <- js, (a, b) <- zip ls (drop 1 ls) ])
  , ("植えた手順は、いつも残っている", and [ rule j `elem` l | (j, _, ls) <- js, l <- ls ])
  , ("例の順番を変えても、残る手順は同じ", and [ sort (fit ex) == sort (fit (reverse ex)) | (_, ex, _) <- js ])
  , ("すすめの行は、教わったあとの「わからなさ」がいちばん小さい行", and [ fst (coach j ex) | (j, ex, _) <- js ])
  , ("すすめの行を教えていくと、表の全部の答えが、植えた手順の答えにそろう", and [ isNothing (best v) && and (zipWith (\a (_, o) -> map fst a == [o]) (ans v) ex) | (j, ex, _) <- js, let v = snd (coach j ex) ])
  , ("部品 3 つまでの手順を全部ためした答えと、さがした答えが同じ", all (`Set.member` found) brute && length brute > 3 && Set.size (Set.filter (all (\q -> case q of { Lit _ -> q `elem` ps; _ -> True })) found) == length brute) ]
  where
    js = [ (j, ex, [ fit (take n ex) | n <- [1 .. length ex] ]) | j <- jobs, let ex = [ (s, fromMaybe "" (run (rule j) s)) | s <- rows j ] ]
    coach j ex = go (7 :: Int) [0] True (View [] [] Nothing)      -- すすめの行を、割れなくなるまで教えていく
      where
        go k tl ok v0
          | k <= 0 = (ok, v0)
          | otherwise = case best v of { Nothing -> (ok, v); Just b -> go (k - 1) (tl ++ [b]) (ok && and [ costOf v i >= costOf v b - 1e-9 | i <- [0 .. 6], i `notElem` tl ]) v }
          where v = sortRows (fit [ at' ex i ("", "") | i <- tl ]) (rows j) tl
        costOf v i = sumOf [ i2d c * logBase 2 (i2d c) | (_, c) <- at' (ans v) i [] ]
    (s7, o7) = ("ab a 07", "aba7")
    ps = piecesFor 3 ++ map Lit ["a", "b", "ab", "ba", "7", "a7", "b7", "ab7", "ba7"]
    found = Set.fromList [ p | p <- fit [(s7, o7)], length p <= 3 ]
    brute = [ p | n <- [1, 2, 3], p <- sequence (replicate n ps), not (or (zipWith (\a b -> isLit a && isLit b) p (drop 1 p))), run p s7 == Just o7 ]
    isLit p = case p of { Lit _ -> True; _ -> False }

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
