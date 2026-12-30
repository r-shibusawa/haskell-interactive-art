-- ============================================
-- 06 音で読む画面 ─ 画面を見ずに使うとき、部品は 1 つずつ順に読まれる。その順は、見た目ではなく、作り手が書いた順。
-- 目で追う順と読まれる順がずれると、話がばらばらになる。見出しがあれば、見出しから見出しへ飛べて、手数が大きく減る。
-- 名前のないボタンは「ボタン」としか読まれない。音は、部品の種類ごとに高さのちがう短い音で代用する（合成の声は使わない）。
-- 1〜3 ページの作り　→ 次へ　← 前へ　H 次の見出し　M 本文へ飛ぶ　N 別のさがしもの　クリックか Q 音　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Art.Runtime (isTestMode)
import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (SomeException, try)
import Control.Monad (unless, when)
import Data.Bits (shiftR, xor, (.|.))
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (elemIndex, find, foldl', isInfixOf, nub, sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

data Part = Skip | Head | Link | Words | Img | Input | Button deriving Eq

kindOf :: Part -> (String, Double)            -- 読まれる種類の名前と、音の高さ
kindOf k = case k of { Skip -> ("link", 660); Head -> ("heading", 880); Link -> ("link", 587); Words -> ("text", 262); Img -> ("image", 392); Input -> ("input box", 494); Button -> ("button", 740) }

page :: [(Part, String, Box)]                 -- ★ 種類、名前、(左, 上, 幅, 高さ)（0〜100）。目で追う順に並べてある
page =
  [ (Skip, "To main", (2, 1, 14, 5)), (Head, "Spring market", (20, 1, 50, 8)), (Link, "Home", (2, 12, 14, 6)), (Link, "Events", (18, 12, 14, 6)), (Link, "Library", (34, 12, 14, 6)), (Link, "Transport", (50, 12, 14, 6)), (Link, "Waste", (66, 12, 14, 6)), (Link, "Contact", (82, 12, 16, 6))
  , (Head, "When and where", (2, 22, 40, 6)), (Words, "Sunday, 9:00 to 12:00", (2, 30, 40, 5)), (Words, "In the square. Rain: covered street", (2, 36, 40, 5)), (Img, "Map to the square", (2, 43, 40, 19))
  , (Head, "What to bring", (2, 66, 40, 6)), (Words, "A shopping bag", (2, 74, 40, 5)), (Words, "Coins are handy", (2, 80, 40, 5))
  , (Head, "Run a stall", (47, 22, 28, 6)), (Words, "By Friday", (47, 30, 28, 5)), (Input, "Your name", (47, 38, 28, 8)), (Input, "What you sell", (47, 49, 28, 8)), (Button, "Apply", (47, 61, 28, 9))
  , (Head, "News", (80, 22, 18, 6)), (Link, "Flower sowing", (80, 31, 18, 6)), (Link, "Bridge work", (80, 40, 18, 6)), (Link, "Night library", (80, 49, 18, 6)), (Words, "Town notice board, made by everyone", (2, 92, 60, 5)) ]

partOf :: Int -> (Part, String, Box)
partOf i = at' page i (Words, "", (0, 0, 0, 0))

nP :: Int
nP = length page

odd6 :: [Int]                                 -- 乱れた順（書いた順が、見た目とちがうページ）
odd6 = [2, 3, 21, 8, 17, 0, 4, 11, 20, 5, 1, 14, 9, 18, 24, 15, 6, 10, 23, 12, 19, 16, 7, 13, 22]

makes :: [String]
makes = ["well made", "reading order mixed up", "no headings, no names"]

wants :: [(Int, String)]                      -- さがしもの
wants = [(19, "the Apply button"), (11, "the map to the square"), (13, "a shopping bag"), (22, "\"Bridge work\" in the news")]

wantOf :: Int -> (Int, String)
wantOf i = at' wants i (0, "")

-- ---- ページ：読まれる順、名前、見出し
orderOf :: Int -> [Int]                       -- 読まれる順の部品の番号
orderOf m = if m == 1 then odd6 else [0 .. nP - 1]

seatOf :: Int -> Int -> Int                   -- 部品 i は、何番目に読まれるか
seatOf m i = fromMaybe 0 (elemIndex i (orderOf m))

atSeat :: Int -> Int -> (Part, String)        -- k 番目に読まれる部品
atSeat m k = let (p, s, _) = partOf (at' (orderOf m) k 0) in (p, s)

isHead :: Int -> Int -> Bool
isHead m k = m /= 2 && fst (atSeat m k) == Head

mainOf :: Int -> Maybe Int                    -- 「本文へ」で着く所（最初の見出しのまとまり）
mainOf m = if m == 2 then Nothing else Just (seatOf m 8)

spoken :: Int -> Int -> String                -- 読まれることば
spoken m k
  | m == 2 && p == Head = named "text"
  | m == 2 && p `elem` [Img, Button, Input] = kind ++ " (no name)"
  | otherwise = named kind
  where { (p, s) = atSeat m k; kind = fst (kindOf p); named q = q ++ ", \"" ++ s ++ "\"" }

nextHead :: Int -> Int -> Maybe Int
nextHead m k = find (isHead m) [k + 1 .. nP - 1]

moves :: Int -> Int -> Bool -> [Int]          -- 次へ・前へ・次の見出しへ・本文へ
moves m k jump = [ k + 1 | k + 1 < nP ] ++ [ k - 1 | k > 0 ] ++ (if jump then [ h | Just h <- [nextHead m k] ] ++ [ q | Just q <- [mainOf m], fst (atSeat m k) == Skip ] else [])

path :: Int -> Int -> Int -> Bool -> [Int]    -- いちばん少ない手数の道（幅優先探索）。着く所の並び
path m from to jump = back to []
  where
    prev = go [from] (Map.singleton from from)
    go [] seen = seen
    go (k : q) seen | k == to = seen
                    | otherwise = let new = nub [ n | n <- moves m k jump, Map.notMember n seen ] in go (q ++ new) (foldl' (\s n -> Map.insert n k s) seen new)
    back k o | k == from = o
             | otherwise = case Map.lookup k prev of { Just p -> back p (k : o); _ -> o }

mixups :: [Int] -> Int                        -- 目で追う順と逆になっている組の数
mixups ord = length [ () | (i, a) <- ixs ord, b <- drop (i + 1) ord, a > b ]

data World = World { made, want, here, hop :: !Int, heard :: ![String], route :: ![Int], turn :: !Int, wait :: !Double, jump0 :: !Bool, com :: !Com }

start06 :: World
start06 = fst (begin (World 0 0 0 0 [] [] 0 0 False com0))

begin :: World -> (World, [Snd])              -- さがしはじめる
begin w = speak w { here = 0, hop = 0, heard = [], wait = 0.6, route = wayFrom w 0 }

wayFrom :: World -> Int -> [Int]
wayFrom w k = path (made w) k (seatOf (made w) (fst (wantOf (want w)))) (jump0 w)

speak :: World -> (World, [Snd])              -- いまの部品を読む（種類ごとの短い音と、ことばの記録）
speak w = (w { heard = drop (length h - 7) h }, Blip (snd (kindOf k)) 0.13 0.4 (if k == Words then Sin else Tri) 0 : [ Blip (880 * 1.5) 0.12 0.3 Tri 0.12 | k == Head ])
  where
    p = fst (atSeat (made w) (here w))
    k = if made w == 2 && p == Head then Words else p
    h = heard w ++ [spoken (made w) (here w)]

go' :: Maybe Int -> World -> (World, [Snd])   -- k 番目へ動く
go' mk w = case mk of { Just k | k >= 0 && k < nP && k /= here w -> speak w { here = k, hop = hop w + 1 }; _ -> (w, []) }

main :: IO ()
main = runSketch (sketch "117-06 Reading a screen by sound" start06)
  { skBack = col board
  , skStart = \_ -> printSelfTest selfTest >> pure start06
  , skStep = \_ dt w -> runW com w (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "screen-reader" env (scene env w) >> pure w
      k -> runW com w (onEvent env ev k w) }

step :: Double -> World -> (World, [Snd])
step dt w0
  | not (cAuto (com w0)) = (w0, [])
  | wait w > 0 = (w, [])
  | (k : r) <- route w = let (w2, s) = go' (Just k) w in (w2 { route = r, wait = if null r then 2.2 else 0.34 }, s)
  | otherwise = let { t = (turn w + 1) `mod` 8; (m, j, q) = at' [(0, False, 0), (0, True, 0), (1, False, 1), (1, True, 1), (0, False, 2), (0, True, 2), (2, False, 3), (2, True, 3)] t (0, False, 0) } in begin w { turn = t, made = m, jump0 = j, want = q }
  where w = w0 { wait = wait w0 - dt }

onEvent :: Env -> Event -> Btn -> World -> (World, [Snd])
onEvent env ev k w
  | Just p <- clickOf env ev = let w1 = w { com = firstClick (com w) } in case chipHit makes p of
      Just c -> begin (off w1) { made = c }
      _ -> (w1, [])
  | otherwise = case k of
      Ch 'a' | cAuto (com w) -> (off w, [])
             | otherwise -> let r = wayFrom w (here w) in (w { com = (com w) { cAuto = True }, wait = if null (route w) then 0 else wait w, route = r }, [])
      Ch 'r' -> begin w { made = 0, want = 0, jump0 = False, turn = 0, com = (com w) { cAuto = True } }
      Ch 'q' -> (w { com = toggleSound (com w) }, [])
      Ch 'n' -> begin (off w) { want = (want w + 1) `mod` length wants }
      ArrR -> mine (\q -> Just (here q + 1))
      ArrL -> mine (\q -> Just (here q - 1))
      Ch 'h' -> mine (\q -> nextHead (made q) (here q))
      Ch 'm' -> mine (mainOf . made)
      _ | digitOf k >= 1 && digitOf k <= 3 -> begin (off w) { made = digitOf k - 1 }
      _ -> (w, [])
  where
    off q = q { com = (com q) { cAuto = False } }
    mine f | cAuto (com w) = let { (w1, a) = speak (off w) { here = 0, hop = 0, heard = [] }; (w2, b) = go' (f w1) w1 } in (w2, a ++ b)
           | otherwise = go' (f w) w

scene :: Env -> World -> Picture
scene env w = view env
  [ boardBg env
  , hudTitle env "Reading a screen by sound" "1-3 how the page is made   RIGHT next   LEFT back   H next heading   M to main   N another goal   click or Q sound   A auto   R restart   S save"
  , drawChips makes (made w), drawPage w 30 126 wd h, drawTalk w (wd + 50) 126 (envW env - wd - 80) h
  , soundBadge env (com w), autoBadge env (cAuto (com w)), drawSelfTest env ]
  where (wd, h) = (envW env * 0.62, envH env - 172)

drawPage :: World -> Float -> Float -> Float -> Float -> Picture     -- 見た目のページ。丸の数字 = 読まれる順
drawPage w x y wd h = Pictures (
  sheet x y wd h "The page as seen (number in a circle = reading order)" sora : concat [ part i p | (i, p) <- ixs page ]
  ++ [ frameR 4 aka 6 (cx - 4) (cy - 4) (cw + 8) (ch + 8) ]
  ++ [ arrowA (150 - 32 * i2f i) a b c d aka 2 | (i, (p, q)) <- ixs (take 4 (zip rest (drop 1 rest))), let { (a, b) = mid p; (c, d) = mid q }, dist2 (a, b) (c, d) > 12 ])
  where
    ord = orderOf (made w)
    rest = drop (here w) ord
    r4 (a, b, c, d) = (x + 18 + a / 100 * (wd - 36), y + 42 + b / 100 * (h - 54), c / 100 * (wd - 36), d / 100 * (h - 54))
    boxOf i = let (_, _, b) = partOf i in r4 b
    mid i = let (a, b, c, d) = boxOf i in (a + c / 2, b + d / 2)
    (cx, cy, cw, ch) = boxOf (at' ord (here w) 0)
    u = min 1 (h / 628 + 0.05)
    part i (k, s, b0) =
      let { (bx, by, bw, bh) = r4 b0; sk = seatOf (made w) i; past = sk < here w
          ; size1 = if k == Head then (if i == 1 then 28 else 18) else if k == Button then 17 else 14
          ; tx = bx + (if k == Button then bw / 2 else if k `elem` [Link, Input, Skip] then 5 else 0)
          ; ty = if k == Input then by + 9 else if k == Img then by + bh - 8 else by + bh / 2 + size1 * 0.36 }
      in (case k of
            Button -> [roundA 255 coral 6 bx by bw bh]
            Input -> [roundA 255 (255, 255, 255) 4 bx (by + 14) bw (bh - 14), frameR 1.2 dimc 4 bx (by + 14) bw (bh - 14)]
            Img -> [roundA 255 (214, 226, 208) 6 bx by bw bh, seg 255 7 kami bx (by + bh * 0.6) (bx + bw) (by + bh * 0.4), seg 255 7 kami (bx + bw * 0.4) by (bx + bw * 0.52) (by + bh), markShape 4 (bx + bw * 0.62) (by + bh * 0.3) 10 coral]
            Link | by < y + 42 + 0.2 * h -> [roundA 255 (228, 236, 230) 4 bx by bw bh]
            _ -> [])
         ++ [ sayFit s tx ty (if k `elem` [Link, Skip] then mixCol sora ink 0.35 else ink) (max 14 (size1 * u)) (if k == Button then C else L) (bw - 24) ]
         ++ [ dashBox 3 mori 7 5 (bx - 5) (by - 5) (bw + 10) (bh + 10) | i == fst (wantOf (want w)) ]
         ++ [ ell 255 (if past then mixCol mori kami 0.35 else (178, 168, 156)) (bx + bw - 9) (by + 4) 24 19, say (show (sk + 1)) (bx + bw - 9) (by + 9) ink 14 C ]

drawTalk :: World -> Float -> Float -> Float -> Float -> Picture
drawTalk w x y wd h = Pictures (
  [ sheet x y wd h1 "What is heard (the screen is not seen)" coral, roundA 255 (34, 32, 30) 8 (x + 16) (y + 40) (wd - 32) (h1 - 100) ]
  ++ concat [ [ roundA 255 hima 2 (x + 20) (y + 46 + i2f i * rh) 5 (rh - 5) | lst ] ++ [ sayFit s (x + 34) (y + 46 + (i2f i + 0.62) * rh) (if lst then kami else (184, 176, 166)) (if lst then 16 else 14) L (wd - 60) ] | (i, s) <- ixs (heard w), let lst = i == length (heard w) - 1 ]
  ++ [ say ("Looking for: " ++ wname) (x + 16) (y + h1 - 34) ink 14 L
     , say (if got then "Found in " ++ show (hop w) ++ " moves" else show (hop w) ++ " moves so far" ++ (if not (cAuto (com w)) then "" else if jump0 w then " (jumping)" else " (one by one)")) (x + 16) (y + h1 - 12) (if got then okc else dimc) 14 L ]
  ++ [ sheet x yy wd h2 "Moves needed to find it" hima ]
  ++ concat [ say s (x + 16) (y0 + 5) (if m == made w then aka else ink) 14 L
              : concat [ [ say nm (x + 16) (y0 + 26 + i2f i * 19) dimc 14 L, patBox p (x + 106) (y0 + 15 + i2f i * 19) (max 3 (bw * i2f v / 25)) 13 c, say (show v ++ " moves") (x + 112 + bw * i2f v / 25) (y0 + 27 + i2f i * 19) ink 14 L ] | (i, (v, nm, p, c)) <- ixs [(t, "one by one", 3, kuri), (length (path m 0 t True), "jumping", 0, mori)] ]
            | (m, s) <- ixs makes, let { t = seatOf m wid; y0 = yy + 50 + i2f m * 64; bw = wd - 200 } ]
  ++ [ say ("Pairs heard in the opposite order: " ++ show mx ++ " / 300") (x + 16) (yy + 252) (if mx > 0 then badc else okc) 14 L ]
  ++ [ sayBox (at' ["Hearing only the headings gives the whole picture first.", "It looks the same, but by ear the story jumps about. Write it in the order the eye follows.", "Nowhere to jump to. \"Button\" alone does not tell you whether it is safe to press."] (made w) "") (x + 16) (yy + 276) (wd - 32) ink | h2 > 295 ])
  where
    h1 = h * 0.47
    h2 = h - h1 - 16
    rh = (h1 - 116) / 7
    yy = y + h1 + 16
    (wid, wname) = wantOf (want w)
    got = at' (orderOf (made w)) (here w) 0 == wid
    mx = mixups (orderOf (made w))

-- ---------- やってみよう ----------
-- 1. ページを見ずに、右の「What is heard」だけで Apply のボタンをさがそう。何手かかる？
-- 2. 2 のページで、→ を続けて押そう。どこで話が分からなくなる？
-- 3. 3 のページで、名前のないボタンを押すのは、なぜこわい？
-- 4. ★ page に部品を足して、見出しがあるときとないときの手数をくらべよう（odd6 にも番号を足す）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("どのページでも、読まれる順は、全部の部品を 1 回ずつ", and [ sort (orderOf m) == [0 .. nP - 1] | m <- ms ])
  , ("よい作りは、目で追う順と逆の組が 0。乱れたページは多い", mixups (orderOf 0) == 0 && mixups (orderOf 1) > 60 && mixups (reverse [0 .. nP - 1]) == nP * (nP - 1) `div` 2)
  , ("1 つずつなら、手数 = 読まれる順の番号", and [ length (path m 0 t False) == t | (m, t) <- jobs ])
  , ("飛べるときの手数は、1 つずつより多くならない", and [ length (path m 0 t True) <= length (path m 0 t False) | (m, t) <- jobs ])
  , ("見つけた道は、許された動きだけでさがしものに着く", and [ and [ b `elem` moves m a True | (a, b) <- zip (0 : p) p ] && last (0 : p) == t | (m, t) <- jobs, let p = path m 0 t True ])
  , ("見出しがあれば、4 つのさがしもの全部で手数が減る。見出しがないと、どれも減らない", and [ cost 0 i < seatOf 0 i && cost 2 i == seatOf 2 i | (i, _) <- wants ])
  , ("手数は、別の計算（くり返し短くする方法）と同じ", and [ at' (relax m) t 0 == length (path m 0 t True) | m <- ms, t <- [0, 3 .. nP - 1] ])
  , ("名前のない作りでは、ボタンの名前は読まれない", "Apply" `isInfixOf` spoken 0 19 && not ("Apply" `isInfixOf` spoken 2 19)) ]
  where
    ms = [0, 1, 2]
    jobs = [ (m, t) | m <- ms, t <- [0 .. nP - 1] ]
    cost m i = length (path m 0 (seatOf m i) True)
    relax m = iterate (\d -> foldl' (\e k -> foldl' (\f q -> modifyAt q (min (at' f k 999 + 1)) f) e (moves m k True)) d [0 .. nP - 1]) (0 : replicate (nP - 1) 999) `at1` nP
    at1 l k = case drop k l of { (v : _) -> v; _ -> [] }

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
-- ---- 絵の道具：人・ふきだし・矢印のしるし
folk :: Float -> Float -> Float -> RGB -> Int -> Float -> Picture     -- 合成の人（顔はかかない）。(x, y) = 足もと、s = 背の高さ、k = 胸のしるしの形、look = 向き（−1〜1）
folk x y s c k look = Pictures
  [ ell 40 (60, 46, 30) x y (s * 0.42) (s * 0.09), leg (-0.11), leg 0.025
  , roundA 255 c (s * 0.1) (x - s * 0.09) (y - s * 0.68) (s * 0.34) (s * 0.44)
  , ell 255 (236, 208, 178) hx (y - s * 0.82) (s * 0.27) (s * 0.29), polyA 255 (mixCol kuri ink 0.5) (arcPts hx (y - s * 0.85) (s * 0.3) (s * 0.28) pi (2 * pi)), markShape k x (y - s * 0.48) (s * 0.075) kami ]
  where { hx = x + look * s * 0.02; leg a = roundA 255 (mixCol c ink 0.45) (s * 0.03) (x + s * a) (y - s * 0.3) (s * 0.085) (s * 0.3) }

balloon :: Float -> Float -> Float -> Float -> RGB -> Float -> Float -> Picture     -- ふきだし。(tx, ty) = しっぽの先
balloon x y w h c tx ty = Pictures [polyA 255 c [(x + w * 0.36, y + h - 2), (x + w * 0.5, y + h - 2), (tx, ty)], roundA 255 c 12 x y w h]

handMark :: Float -> Float -> Float -> RGB -> Picture              -- 矢印のしるし（先が (x, y)）
handMark x y s c = Pictures [ Color (col c) (Pictures (map (Polygon . map p) [[a, b, d], [a, d, g], [a, g, i], [d, e, f, g]])), lineP 1.6 kami (map p [a, b, d, e, f, g, i, a]) ]
  where { p (u, v) = (x + u * s, y + v * s); a = (0, 0); b = (0, 1); d = (0.26, 0.77); e = (0.45, 1.14); f = (0.61, 1.06); g = (0.43, 0.7); i = (0.76, 0.69) }

arrowTo :: Float -> Float -> Float -> Float -> RGB -> Float -> Picture
arrowTo = arrowA 255

arrowA :: Float -> Float -> Float -> Float -> Float -> RGB -> Float -> Picture      -- 透明度つきの矢印
arrowA al x1 y1 x2 y2 c sw = Pictures [ seg al sw c x1 y1 (x2 - u * s) (y2 - v * s), polyA al c [(x2, y2), (x2 - u * s - v * s * 0.6, y2 - v * s + u * s * 0.6), (x2 - u * s + v * s * 0.6, y2 - v * s - u * s * 0.6)] ]
  where { d = max 0.001 (dist2 (x1, y1) (x2, y2)); u = (x2 - x1) / d; v = (y2 - y1) / d; s = 5 + sw * 2 }

voiceBars :: Float -> Float -> RGB -> Double -> Picture            -- 声のしるし（5 本の棒がゆれる）。t = 時刻
voiceBars x y c t = Pictures [ roundA 255 c 3 (x + i2f k * 12) (y - a / 2) 6 a | k <- [0 .. 4 :: Int], let a = d2f (5 + 9 * abs (sin (t * 7 + i2d k * 1.3))) ]
-- ---- 共通のキーと、音の入り切り
data Com = Com { cAuto, cOn, cUsed :: !Bool } -- 自動デモ中か、音が入っているか、音を 1 度でも入れたか

com0 :: Com
com0 = Com True False False

firstClick, toggleSound :: Com -> Com         -- 最初のクリックで音が入る。Q で入り切り
firstClick c = if cUsed c then c else c { cOn = True, cUsed = True }
toggleSound c = c { cOn = not (cOn c), cUsed = True }

soundBadge :: Env -> Com -> Picture
soundBadge env c = say (if cOn c then "Sound: on (Q: off)" else if cUsed c then "Sound: off (Q: on)" else "Sound: off (click or Q: on; start with a low volume)") 30 (envH env - 14) (if cOn c then mori else dimc) 14 L

-- ---- 音の道具：波を計算して、一時フォルダーの WAV に書いてから鳴らす（Art.Sound の再生コマンドを使う）。全体の音量は小さめ
data Kind = Sin | Tri deriving Eq             -- 波の形（三角波は、奇数倍の 5 つの成分）
data Snd = Blip Double Double Double Kind Double   -- 短い音：高さ、秒、音量 0〜1、波の形、何秒後か

master :: Double                              -- ★ 全体の音量（0.1 以下にしておく）
master = 0.08

sndCount :: IORef Int                         -- WAV は 48 個を順番に使いまわす（ファイルがふえつづけないように）
sndCount = unsafePerformIO (newIORef 0)
{-# NOINLINE sndCount #-}

wakeSound :: Com -> Com -> IO ()              -- 音が入ったとき：無音を 1 つ鳴らして、一時フォルダーを用意する
wakeSound a b = when (cOn b && not (cOn a)) (playTone 22050 0 0.01 Sine)

runW :: (w -> Com) -> w -> (w, [Snd]) -> IO w  -- 新しい世界と、鳴らす音の一覧を受け取って、音を鳴らす（自動テスト中は鳴らさない）
runW com old (w, ss) = w `seq` do
  unless isTestMode (wakeSound (com old) (com w))
  unless (isTestMode || not (cOn (com w)) || null ss) (playMix ss)
  pure w

playMix :: [Snd] -> IO ()
playMix ss = do
  k <- atomicModifyIORef' sndCount (\n -> ((n + 1) `mod` 48, n + 1))
  tmp <- fmap (fromMaybe "/tmp") (lookupEnv "TMPDIR")
  -- playTone は「波形_周波数_音量_長さ.wav」があればそれを鳴らすので、同じ名前で自分の波を置く。
  -- 22050 Hz の正弦波は 22050 Hz の標本化では無音なので、置けなかったときも変な音は出ない
  let vk = i2f k / 100
      q v = show (round (v * 100 :: Float) :: Int)
      path = tmp ++ "/haskell-art-sound/Sine_" ++ q 22050 ++ "_" ++ q vk ++ "_" ++ q 0.01 ++ ".wav"
      put n = do                              -- 一時フォルダーがまだないときは、少し待ってやりなおす
        r <- try (BL.writeFile path (BB.toLazyByteString (wavOf (mixSnd ss)))) :: IO (Either SomeException ())
        case r of { Left _ | n > (0 :: Int) -> threadDelay 60000 >> put (n - 1); _ -> pure () }
  _ <- forkIO (put 5 >> playTone 22050 vk 0.01 Sine)
  pure ()

mixSnd :: [Snd] -> U.Vector Double            -- 1 回に渡された音を、時刻のずれもふくめて 1 つの波にまぜる
mixSnd ss = U.map (* (1.2 / top)) y
  where
    y = U.generate (floorI (22050 * maxOf [ dur + after | Blip _ dur _ _ after <- ss ])) (\i -> let t = i2d i / 22050 in sumOf (map (at1 t) ss))
    top = U.foldl' (\a v -> max a (abs v)) 1.2 y     -- 大きくなりすぎるときは、割れないように全体を小さくする
    at1 t (Blip f0 dur vol kind after)        -- 直線で大きく、直線で小さく
      | u <= 0 || u >= dur = 0
      | otherwise = min 0.6 vol * env * wave
      where
        u = t - after
        a = min 0.02 (dur / 3)
        env = if u < a then u / a else (dur - u) / (dur - a)
        ph = 2 * pi * clampv f0 60 4000 * u
        wave = if kind == Sin then sin ph else 8 / (pi * pi) * (sin ph - sin (3 * ph) / 9 + sin (5 * ph) / 25)

wavOf :: U.Vector Double -> BB.Builder        -- 16 ビット・モノラルの WAV
wavOf x = mconcat
  [ BB.string7 "RIFF", w32 (36 + bytes), BB.string7 "WAVEfmt ", w32 16, BB.word16LE 1, BB.word16LE 1, w32 22050, w32 44100, BB.word16LE 2, BB.word16LE 16
  , BB.string7 "data", w32 bytes, U.foldr (\v r -> BB.int16LE (fromIntegral (jsRound (32000 * clampv (v * master) (-0.1) 0.1))) <> r) mempty x ]
  where
    bytes = 2 * U.length x
    w32 = BB.word32LE . fromIntegral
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
