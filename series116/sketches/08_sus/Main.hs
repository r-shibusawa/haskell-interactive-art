-- ============================================
-- 08 SUS を数える ─ 使ったあとに 10 の質問に 5 段階で答えてもらい、1 つの数（0〜100）にまとめる、よく使われる質問紙（ブルックが 1986 年に作り、1996 年に発表）。
-- 点の付け方：奇数番は（答え − 1）、偶数番は（5 − 答え）。10 問ぶんを足して 2.5 倍する。0〜100 だが百分率ではない（70 点 = 7 割の人が満足、ではない）。
-- 偶数番は逆向きの質問。読まずに同じ向きで答えると、点がまん中の 50 に引っぱられる。全部同じ番号に丸をつけると、どの番号でもちょうど 50 点。
-- 1〜4 答え方の例　↑↓ 質問をえらぶ　← → 答え　クリックでも　C うっかりする人の割合　N 別の人たち　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Data.Bits (shiftR, xor, (.|.))
import Data.List (find, foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

asks :: [String]                              -- 短く言いかえたもの（正式な調査では、決まった文を使う）
asks = ["I would use it again", "needlessly complex", "simple to use", "I would need expert help", "the functions fit together", "too much is inconsistent", "most people could soon use it", "a bother to use", "I felt sure while using it", "much to learn before using it"]

cases :: [(String, [Int])]
cases = [("all in the middle", [3, 3, 3, 3, 3, 3, 3, 3, 3, 3]), ("very good", [5, 1, 5, 2, 4, 1, 5, 1, 4, 2]), ("all \"5\"", [5, 5, 5, 5, 5, 5, 5, 5, 5, 5]), ("good, but careless", [5, 5, 5, 4, 4, 5, 5, 5, 4, 4])]

caseOf :: Int -> [Int]
caseOf k = snd (at' cases k ("", replicate 10 3))

-- ---- 点の計算
point :: Int -> Int -> Int                    -- i = 0 が 1 番（奇数番）。0〜4 点
point i r = if even i then r - 1 else 5 - r

sus :: [Int] -> Double
sus a = 2.5 * i2d (sum (zipWith point [0 ..] a))

mirror :: [Int] -> [Int]                      -- 偶数番を、同じ向きだと思って答えたとき（5 のつもりが 1、ではなく 5 のまま）
mirror a = [ if odd i then 6 - r else r | (i, r) <- ixs a ]

shift' :: [Int] -> Double                     -- うっかりによる点の変化：偶数番 1 問ごとに 5 × (本来の答え − 3)
shift' a = sumOf [ 5 * i2d (r - 3) | (i, r) <- ixs a, odd i ]

oddAns :: [Int] -> Bool                       -- 奇数番と偶数番に、どちらも強く「はい」（またはどちらも「いいえ」）
oddAns a = (side even - 3) * (side odd - 3) > 1
  where side f = meanOf [ i2d r | (i, r) <- ixs a, f i ]

data Who = Who { ans0 :: ![Int], slipU :: !Double }

crowdOf :: Int -> Int -> Double -> [Who]      -- 合成の参加者：良さの感じ方 u と、うっかりのしやすさ
crowdOf s n good = withSeed s (replicateR n (do
  u <- fmap (\z -> good + 0.6 * z) randn
  a <- mapM (\i -> fmap (\z -> clampI (jsRound (3 + (if odd i then -u else u) + 0.7 * z)) 1 5) randn) [0 .. 9 :: Int]
  Who a <$> rnd))

seenAs :: Double -> Who -> [Int]              -- うっかりする人の割合が rate のとき、実際に書かれた答え
seenAs rate q = if slipU q < rate then mirror (ans0 q) else ans0 q

data World = World { ans :: ![Int], caseI, row, seed :: !Int, slip, clock, drawn :: !Double, crowd :: ![Who], auto :: !Bool }

start08 :: World
start08 = World (caseOf 1) 1 0 1 0.2 0 0 (crowdOf 81 60 0.9) True

pick :: Int -> World -> World
pick k w = w { caseI = k, ans = caseOf k, drawn = 0 }

main :: IO ()
main = runSketch (sketch "116-08 Counting the SUS" start08)
  { skBack = col kami
  , skStart = \_ -> printSelfTest selfTest >> pure start08
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "sus" env (scene env w) >> pure w
      k -> pure (onEvent env ev k w) }

step :: Double -> World -> World
step dt w0 = w1 { drawn = min 10 (drawn w1 + dt * 3) }
  where
    w1 | auto w0 = let v = maybe id change (turnOf 6 (clock w0) dt) w0 { clock = clock w0 + dt } in v { row = min 9 (floorI (drawn v)) }
       | otherwise = w0
    change r w = let { q = r `mod` 4; v = pick (at' [1, 2, 3, 0] q 1) w { slip = at' [0.2, 0, 0.4, 0.2] q 0.2 } } in if q == 0 then v { seed = seed w + 1, crowd = crowdOf (81 + seed w) 60 (at' [0.9, 0.2, 1.3] ((r `div` 4) `mod` 3) 0.9) } else v

layout :: Env -> (Float, Float, Float, Float, Float)   -- 質問紙の上端・高さ・幅、1 問の高さ、丸の列の左
layout env = (y, h, bw, (h - 116) / 10, 32 + bw - 338)
  where { y = 122; h = envH env - y - 34; bw = (envW env - 62) * 0.56 }

circles :: Env -> [(Float, Float, Int, Int)]  -- 丸の場所：（x, y, 質問, 答え）
circles env = [ (cx + i2f (k - 1) * 44, y + 60 + (i2f i + 0.5) * rh, i, k) | i <- [0 .. 9], k <- [1 .. 5] ]
  where (y, _, _, rh, cx) = layout env

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w
  | Just p <- clickOf env ev = case chipHit (map fst cases) 32 80 p of
      Just c -> pick c m
      Nothing -> maybe w (\(_, _, i, r) -> set i r) (find (\(a, b, _, _) -> dist2 (a, b) p < 18) (circles env))
  | digitOf k >= 1 && digitOf k <= 4 = pick (digitOf k - 1) m
  | otherwise = case k of
      Ch 'a' -> w { auto = not (auto w) }
      Ch 'r' -> start08
      Ch 'c' -> m { slip = i2d ((jsRound (slip w * 10) + 1) `mod` 6) / 10 }
      Ch 'n' -> let s = seed w + 1 in m { seed = s, crowd = crowdOf (80 + s) 60 (at' [0.9, 0.2, 1.3, -0.6] (s `mod` 4) 0.9) }
      ArrU -> m { row = clampI (row w - 1) 0 9, drawn = 10 }
      ArrD -> m { row = clampI (row w + 1) 0 9, drawn = 10 }
      ArrR -> set (row w) (clampI (at' (ans w) (row w) 3 + 1) 1 5)
      ArrL -> set (row w) (clampI (at' (ans w) (row w) 3 - 1) 1 5)
      _ -> w
  where
    m = w { auto = False }
    set i r = m { row = i, ans = modifyAt i (const r) (ans w), caseI = -1, drawn = 10 }

scene :: Env -> World -> Picture
scene env w = view env (
  [ noteBg env
  , hudTitle env "Counting the SUS" "1-4 example answers   UP DOWN choose a question   LEFT RIGHT answer   click a circle   C share of careless people   N other people   A auto   R restart   S save"
  , drawChips (map fst cases) (caseI w) 32 80
  , sheet 32 y bw h "Question sheet", say "disagree" cx (y + 48) dimc 14 C, say "agree" (cx + 176) (y + 48) dimc 14 C, say "pts" (cx + 246) (y + 48) dimc 14 C, say "x 2.5" (cx + 328) (y + 48) dimc 14 R ]
  ++ [ question i a r (runs i) | (i, (a, r)) <- ixs (zip asks (ans w)) ]
  ++ [ Pictures (ringAt 255 1.3 dimc a b 24 : say (show k) a (b + 5) dimc 14 C : [ linePA 255 3.5 aka (arcPts a b 31 28 (-1.2) (-1.2 + 6.15 * clampv ((drawn w - i2d i) * 1.4) 0 1 + 0.01)) | i2d i < drawn w, k == at' (ans w) i 0 ]) | (a, b, i, k) <- circles env ]
  ++ [ sayFit ("odd: answer - 1     even: 5 - answer     sum x 2.5 = " ++ fmtN (sus (ans w)) 1) 48 (y + h - 34) ink 15 L (bw - 32)
  , sayFit (if oddAns (ans w) then "! Odd and even answers contradict each other. Maybe misread, so ask the person." else "These are our own short paraphrases. A real study must use the official wording.") 48 (y + h - 12) (if oddAns (ans w) then aka else dimc) 14 L (bw - 32)
  -- ---- 右上：点の目もり
  , sheet sx y sw th "This person's score" ]
  ++ [ linePA 255 22 (mixCol (mixCol aka kara (min 1 (i2d k / 20))) yuka (clampv ((i2d k - 20) / 20) 0 1)) (arcPts cgx cgy (2 * rr) (2 * rr) (pi + pi * i2d k / 40) (pi + pi * (i2d k + 0.92) / 40)) | k <- [0 .. 39 :: Int] ]
  ++ [ say (show v) (cgx + cos a * (rr + 27)) (cgy + sin a * (rr + 22) + 4) dimc 14 C | v <- [0, 25 .. 100 :: Int], let a = pi + pi * i2f v / 100 ]
  ++ [ capSeg 255 5 ink cgx cgy (cgx + cos na * (rr - 18)) (cgy + sin na * (rr - 18)), dotA 255 ink cgx cgy 16, say (fmtN tot 1 ++ " points") cgx (cgy + 33) ink 22 C
  , sayFit "not a percentage. About 68 is often quoted as an average" cgx (y + th - 9) dimc 14 C (sw - 20)
  -- ---- 右下：60 人
  , sheet sx yy sw hh ("60 synthetic people: " ++ pc (slip w) 0 ++ " are careless (C)"), seg 255 1.5 linec gx0' base (gx0' + gw') base ]
  ++ [ say (show v) (px (i2d v)) (base + 18) dimc 14 C | v <- [0, 25 .. 100 :: Int] ]
  ++ [ personA 220 (px (i2d b * 5)) (base - i2f k * gap8) 17 (if s then aka else aoi) | (b, k, s) <- stacked ]
  ++ [ seg 255 3 c (px v) (yy + 46) (px v) base | (v, c) <- [(mt, yuka), (mo, aka)] ]
  ++ [ say ("if all read carefully: mean " ++ fmtN mt 1) (sx + 16) (yy + hh - 76) yuka 14 L, say ("with careless answers: mean " ++ fmtN mo 1 ++ " (" ++ (if mo > mt + 0.05 then "+" else "") ++ fmtN (mo - mt) 1 ++ ")") (sx + 16) (yy + hh - 54) aka 14 L
  , sayBox "Red = answered the reversed questions the wrong way. Good screens lose points, bad ones gain." (sx + 16) (yy + hh - 32) (sw - 30) dimc
  , note env "The answers you click are \"your record\": never saved, never sent. All other people are synthetic"
  , autoBadge env (auto w), drawSelfTest env ])
  where
    (y, h, bw, rh, cx) = layout env
    shown = [ if drawn w - i2d i > 0.6 then 2.5 * i2d (point i r) else 0 | (i, r) <- ixs (ans w) ]
    tot = sumOf shown
    runs i = sumOf (take (i + 1) shown)
    question i a r upto =
      let { b = y + 60 + i2f i * rh; my = b + rh / 2; p = point i r }
      in Pictures (
        [ roundA 150 paleg 6 42 (b + 2) (bw - 20) (rh - 4) | odd i ] ++ [ frameR 2 aka 6 42 (b + 2) (bw - 20) (rh - 4) | i == row w ]
        ++ [ sayFit (show (i + 1) ++ ". " ++ a) 54 (if odd i then my + 1 else my + 5) ink 15 L (cx - 82) ]
        ++ [ say "reversed" 78 (my + 18) yuka 14 L | odd i ]
        ++ (if drawn w - i2d i > 0.6 then [ roundA 255 (if k < p then aoi else linec) 2 (cx + 221 + i2f k * 13) (my - 6) 10 12 | k <- [0 .. 3] ] ++ [ say (fmtN upto 1) (cx + 322) (my + 5) ink 14 R ] else []))
    sx = 32 + bw + 18
    sw = envW env - sx - 30
    th = h * 0.44
    cgx = sx + sw / 2
    cgy = y + th - 62
    rr = min (sw * 0.36) (th - 112)
    na = pi + pi * d2f tot / 100
    yy = y + th + 16
    hh = h - th - 16
    gx0' = sx + 24
    gw' = sw - 48
    ghh = hh - 158
    base = yy + 46 + ghh
    px v = gx0' + gw' * d2f (v / 100)
    ob = map (sus . seenAs (slip w)) (crowd w)
    mt = meanOf (map (sus . ans0) (crowd w))
    mo = meanOf ob
    stacked = go [] (zip ob (map ((< slip w) . slipU) (crowd w)))
      where { go _ [] = []; go m ((v, s) : r) = let { b = jsRound (v / 5); k = fromMaybe 0 (lookup b m) } in (b, k, s) : go ((b, k + 1) : m) r }
    gap8 = min 14 ((ghh - 12) / i2f (1 + maximum (0 : [ k | (_, k, _) <- stacked ])))

-- ---------- やってみよう ----------
-- 1. いつも使うアプリについて、10 問に答えてみよう。何番で点が下がった？
-- 2. 全部「1」や全部「4」でも 50 点になる。なぜ？
-- 3. 50 点の人が 2 人。「全部まん中」と「うっかり」を、点だけで見分けられる？
-- 4. 点のほかに、もう 1 つだけ自由に書いてもらうなら、何を聞く？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("全部まん中（3）なら 50 点", sus (caseOf 0) == 50)
  , ("いちばん良い答えで 100、いちばん悪い答えで 0", sus (take 10 (cycle [5, 1])) == 100 && sus (take 10 (cycle [1, 5])) == 0)
  , ("全部同じ番号なら、どの番号でも 50 点", and [ sus (replicate 10 r) == 50 | r <- [1 .. 5] ])
  , ("どの答えでも 0〜100 で、2.5 きざみ", and [ v >= 0 && v <= 100 && v / 2.5 == i2d (jsRound (v / 2.5)) | v <- map sus as ])
  , ("1 問を良いほうへ 1 つ動かすと、2.5 点だけ上がる", and [ r' < 1 || r' > 5 || near (sus (modifyAt i (const r') a) - sus a) 2.5 1e-9 | a <- take 50 as, (i, r) <- ixs a, let r' = if odd i then r - 1 else r + 1 ])
  , ("うっかりの影響は、偶数番ごとに 5 × (答え − 3)", and [ near (sus (mirror a) - sus a) (shift' a) 1e-9 | a <- as ])
  , ("うっかりは、良い画面の点を下げ、悪い画面の点を上げる。いなければ変わらない", d hi 0.4 < -5 && d lo 0.4 > 5 && d hi 0 == 0)
  , ("例 4（良いのに、うっかり）は、向きの食い違いとして見つかる。例 2 は見つからない", oddAns (caseOf 3) && not (oddAns (caseOf 1)) && not (oddAns (caseOf 0))) ]
  where
    as = withSeed 8 (replicateR 400 (replicateR 10 (fmap (+ 1) (rndInt 5))))
    hi = crowdOf 3 400 1.2
    lo = crowdOf 4 400 (-1.2)
    d c r = meanOf (map (sus . seenAs r) c) - meanOf (map (sus . ans0) c)

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（実験ノート：クリーム色の紙、青いインク、赤えんぴつ、ユーカリの葉）
type RGB = (Float, Float, Float)

kami, panelc, ink, dimc, aoi, aka, yuka, kara, sumi, linec, paleb, paleg, paler, okc, badc :: RGB
kami = (247, 240, 221)                        -- ノートの紙
panelc = (255, 253, 246)                      -- はった紙
ink = (30, 44, 92)                            -- 文字（青インク）
dimc = (98, 96, 112)                          -- 小さい文字（えんぴつ）
aoi = (48, 88, 168)
aka = (206, 66, 62)
yuka = (94, 146, 124)                         -- ユーカリの葉
kara = (200, 146, 58)
sumi = (128, 106, 160)
linec = (219, 212, 194)
paleb = (203, 217, 236)
paleg = (207, 224, 212)
paler = (246, 214, 206)
okc = (28, 112, 82)
badc = (186, 30, 40)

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

-- 実験ノートのページ：方眼と、赤い線と、とじ穴（ふつうの大きさのときは 1 回だけ作って使いまわす）
noteBg :: Env -> Picture
noteBg env = if envW env == 1280 && envH env == 800 then note1280 else noteOf (envW env) (envH env)

note1280 :: Picture
note1280 = noteOf 1280 800

noteOf :: Float -> Float -> Picture
noteOf w h = Pictures (
  boxA 255 kami 0 0 w h
  : [ Color (colA 33 (88, 128, 190)) (Line [(x, 0), (x, h)]) | x <- takeWhile (< w) (iterate (+ 24) 32.5) ]
  ++ [ Color (colA 33 (88, 128, 190)) (Line [(0, y), (w, y)]) | y <- takeWhile (< h) (iterate (+ 24) 8.5) ]
  ++ [ Color (colA 90 aka) (Line [(20.5, 0), (20.5, h)]) ]
  ++ [ dotA 56 (70, 60, 50) 10 (h * (i2f k + 0.5) / 6) 10 | k <- [0 .. 5] ])

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ say t 30 36 ink 20 L, seg 255 2.5 aka 30 45 (30 + textW t 20) 44, sayFit s 30 66 dimc 14 L (envW env - 60) ]

note :: Env -> String -> Picture              -- 左下の 1 行
note env s = sayFit s 32 (envH env - 12) dimc 14 L (envW env - 430)

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 206) (envH env - 14) (if on then yuka else dimc) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> Picture     -- ノートにはった 1 枚の紙（最後は見出し）
sheet x y w h ttl = sheetW x y w h ttl (w - 28)

sheetW :: Float -> Float -> Float -> Float -> String -> Float -> Picture     -- 見出しの幅も決める
sheetW x y w h ttl tw = Pictures
  [ roundA 34 (70, 60, 40) 5 (x + 3) (y + 4) w h, panelR 5 x y w h, boxA 90 yuka (x + w - 70) (y - 6) 46 13
  , if null ttl then Blank else sayFit ttl (x + 16) (y + 26) ink 15 L tw ]

type Box = (Float, Float, Float, Float)       -- 左・上・幅・高さ

inBox :: (Float, Float) -> Box -> Bool        -- 点が四角の中か
inBox (mx, my) (x, y, w, h) = mx >= x && my >= y && mx < x + w && my < y + h

mouseP :: Env -> (Float, Float)               -- いまのマウスの位置（p5.js の mouseX, mouseY）
mouseP env = mouseXY env (envMouse env)

motionOf, releaseOf :: Event -> Bool          -- マウスが動いた、左ボタンを離した
motionOf ev = case ev of { EventMotion _ -> True; _ -> False }
releaseOf ev = case ev of { EventKey (MouseButton LeftButton) Up _ _ -> True; _ -> False }

legend :: Float -> Float -> [(RGB, String)] -> Picture     -- 線の色と名前
legend x y its = Pictures [ Pictures [seg 255 3 c x yy (x + 18) yy, say s (x + 26) (yy + 5) ink 14 L] | (i, (c, s)) <- ixs its, let yy = y + 20 * i2f i ]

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
drawChips items sel x y = Pictures [ Pictures [ roundA 255 (if i == sel then aoi else paleb) 14 l t w h, say (show (i + 1) ++ " " ++ s) (l + 12) (t + 19) (if i == sel then panelc else ink) 14 L ] | (i, (s, (l, t, w, h))) <- ixs (zip items (chipBoxes items x y)) ]

chipHit :: [String] -> Float -> Float -> (Float, Float) -> Maybe Int     -- クリックした札
chipHit items x y p = listToMaybe [ i | (i, b) <- ixs (chipBoxes items x y), inBox p b ]
-- ---- 絵の道具：参加者と、ためす画面（「植物園のきっぷ」という、作りものの画面）
personPic, personPicA :: Float -> Float -> Float -> RGB -> Picture    -- 合成の参加者。(x, y) = 足もとのまん中、s = 高さ
personPic = personA 255
personPicA = personA 50

personA :: Float -> Float -> Float -> Float -> RGB -> Picture         -- 透明度つき
personA a x y s c = Translate x y (Scale s s (Color (colA a c) body1))

body1 :: Picture                              -- 高さ 1 の人の形（頭と、肩のまるい胴）
body1 = Pictures [ Translate 0 (-0.8) (disc 0.19), Polygon ([ (0.33 * cos t, -0.24 + 0.32 * sin t) | k <- [0 .. 10 :: Int], let t = pi + pi * i2f k / 10 ] ++ [(0.33, 0), (-0.33, 0)]) ]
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
