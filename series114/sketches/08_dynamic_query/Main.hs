-- ============================================
-- 08 動かすとすぐしぼれる ─ 600 冊の合成の本を、3 本のつまみでしぼる。動かすそばから点が消え、どんな本が残るかが目でわかる。
-- つまみの上の山 = ほかの 2 つの条件で残っている本の、ならび方。「次に動かすと何冊になるか」を、動かす前に見せるので、0 件で行き止まりにならない。
-- 数え方：動いたつまみが通りすぎた本だけを調べ直す索引。600 冊を毎回全部調べるのと、同じ答えになる。
-- 1〜3 条件をえらぶ　← → 下のつまみ　↑↓ 上のつまみ　Z 0 件止め　X 全部もどす　ドラッグ　A 自動　R はじめから　S 画像を保存（SVG）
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

nBook, nBin :: Int
nBook = 600                                   -- 本の数
nBin = 24                                     -- ★ つまみのめもりの数

atts :: [(String, String, Double)]            -- 条件の名前、単位、いちばん大きい値
atts = [("age", "years", 72), ("pages", "pages", 720), ("loans", "loans", 240)]

kindCols :: [RGB]
kindCols = [enji, leafc, aizome, brass, fuji]

kindNames :: [String]
kindNames = ["stories", "atlases", "poems", "maps", "cooking"]

data Book = Book { vals :: ![Double], kind :: !Int }

books :: V.Vector Book                        -- 本 = [古さ, ページ数, 貸出] と種類。古い本ほど、貸出は少なめ
books = V.fromList (withSeed 801 (replicateR nBook (do
  k <- rndInt 5
  u <- rnd
  z <- randn
  e <- randn
  let a = 72 * u ** 1.6
      p = clampv (at' [300, 180, 110, 90, 160] k 100 * exp (0.42 * z)) 24 719
      l = clampv (84 * exp (-a / 40 + 0.5 * e)) 0 239
  pure (Book (forceD [min 71.9 a, p, l]) k))))

binOf :: Int -> Int -> Int                    -- 本 i の、条件 a のめもり
binOf i a = binTab U.! (i * 3 + a)

binTab :: U.Vector Int
binTab = U.fromList [ min (nBin - 1) (floorI (v / top * i2d nBin)) | q <- V.toList books, (v, (_, _, top)) <- zip (vals q) atts ]

binBooks :: V.Vector [Int]                    -- めもりごとの本の番号（条件 a のめもり b は a·nBin + b 番目）
binBooks = V.fromList [ [ i | i <- [0 .. nBook - 1], binOf i a == b ] | a <- [0 .. 2], b <- [0 .. nBin - 1] ]

-- ---- しぼりこみの索引。miss[i] = 本 i が外れている条件の印（1, 2, 4 の和）。hist[a][b] = 条件 a 以外を全部満たす本の、めもり b の数
data Index = Index { lims :: ![(Int, Int)], miss :: !(U.Vector Int), hist :: !(U.Vector Int), left, touched :: !Int }

clear :: Index
clear = Index (replicate 3 (0, nBin)) (U.replicate nBook 0) (U.fromList (map length (V.toList binBooks))) nBook 0

limOf :: Index -> Int -> (Int, Int)
limOf q a = at' (lims q) a (0, nBin)

setLim :: Int -> Int -> Int -> Index -> Index -- つまみを動かす。通りすぎためもりの本だけを、まとめて外すか、もどす
setLim a lo hi q = Index (modifyAt a (const (lo, hi)) (lims q)) (miss q U.// [ (i, now) | (i, _, now) <- flips ]) (U.accum (+) (hist q) moved) (left q + sum [ (if now == 0 then 1 else 0) - (if was == 0 then 1 else 0) | (_, was, now) <- flips ]) (length flips)
  where
    (p, r) = limOf q a
    mark = 2 ^ a :: Int
    flips = [ (i, was, if inNew then was - mark else was + mark) | b <- [0 .. nBin - 1], let { inOld = b >= p && b < r; inNew = b >= lo && b < hi }, inOld /= inNew, i <- fromMaybe [] (binBooks V.!? (a * nBin + b)), let was = miss q U.! i ]
    moved = [ (c * nBin + binOf i c, if y then 1 else -1) | (i, was, now) <- flips, c <- [0 .. 2], let { others v = v - v .&. (2 ^ c) == 0; x = others was; y = others now }, x /= y ]

preview :: Index -> Int -> Int -> Int -> Int  -- 動かす前にわかる、残り件数
preview q a lo hi = sum [ hist q U.! (a * nBin + b) | b <- [lo .. hi - 1] ]

okBook :: Index -> (Int -> Bool) -> Int -> Bool       -- 条件（use のもの）を、1 つずつ調べる
okBook q use i = and [ b >= lo && b < hi | (a, (lo, hi)) <- ixs (lims q), use a, let b = binOf i a ]

brute :: Index -> Int
brute q = length (filter (okBook q (const True)) [0 .. nBook - 1])

tryLim :: Bool -> Int -> Int -> Int -> Index -> Index -- つまみ side（0 下、1 上）をめもり v へ。0 件止めなら、残る所までしか動かない
tryLim guard' a side v q = go lo0 hi0
  where
    (lo0, hi0) = limOf q a
    go lo hi | to == from' || l < 0 || h > nBin || l >= h || (guard' && preview q a l h == 0) = setLim a lo hi q
             | otherwise = go l h
      where { from' = if side == 1 then hi else lo; to = from' + signum (v - from'); (l, h) = if side == 1 then (lo, to) else (to, hi) }

data World = World { auto :: !Bool, idx :: !Index, pick :: !Int, stopper :: !Bool, clock :: !Double, fade :: !Sig, held :: !(Maybe (Int, Int)) }

start08 :: World
start08 = World True clear 0 True 0 (U.replicate nBook 1) Nothing

main :: IO ()
main = runSketch (sketch "114-08 Filter as you move" start08)
  { skBack = col yoru
  , skStart = \_ -> printSelfTest selfTest >> evaluate start08
  , skStep = \_ dt w -> evaluate (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "dynamic_query" env (scene env w) >> pure w
      k -> evaluate (onEvent env ev k w) }

step :: Double -> World -> World
step dt w0 = w { fade = U.zipWith (\f m -> f + ((if m == 0 then 1 else 0) - f) * e) (fade w) (miss (idx w)) }
  where
    e = ease dt 0.08
    c = clock w0 + dt
    (a, b) = (floorI (clock w0 / 0.22), floorI (c / 0.22))
    w | not (auto w0) = w0
      | a == b = w0 { clock = c }
      | otherwise = demo (b `mod` 132) w0 { clock = c }
    demo q s
      | q == 0 = s { idx = clear }
      | q < 26 = move 0 1 (if 24 - i2d q / 2 > 9 then jsRound (i2d nBin - i2d q * 0.6) else 9)
      | q > 34 && q < 56 = move 1 0 (jsRound (i2d (q - 34) * 0.4))
      | q > 62 && q < 88 = move 2 0 (jsRound (i2d (q - 62) * 0.75))
      | q > 100 = move 0 1 (jsRound (9 + i2d (q - 100) * 0.5))
      | otherwise = s
      where move k side v = s { pick = k, idx = tryLim (stopper s) k side v (idx s) }

area :: Env -> Box
area env = (30, 84, envW env * 0.54, envH env - 130)

sliders :: Env -> [(Int, Box)]                -- 3 本のつまみの場所
sliders env = [ (a, (x + w + 46, y + 76 + i2f a * ph, envW env - x - w - 100, ph - 20)) | a <- [0 .. 2] ]
  where { (x, y, w, h) = area env; ph = (h - 140) / 3 }

scene :: Env -> World -> Picture
scene env w = view env (
  [ yoruBg env, hudTitle env "Filter as you move" "1-3 condition   LEFT RIGHT lower knob   UP DOWN upper knob   Z stop at 0   X clear all   or drag   A auto   R restart   S save"
  , sheet x y bw h "1 dot = 1 book (area = pages)", plotAxes g "age (years)" "loans" [0, 20, 40, 60] [0, 60, 120, 180, 240]
  , flatBox 34 brass (bx, by, gX g (i2d hi0 * 3) - bx, gY g (i2d lo2 * 10) - by) ]
  ++ [ dotA (255 * d2f (if f > 0.06 then 0.25 + 0.6 * f else 0.25)) (mixCol (200, 192, 172) (at' kindCols (kind q) enji) (if f > 0.06 then f else 0)) px py (2 * r * d2f (0.45 + 0.55 * f)) | (i, q, (px, py), r) <- dots, let f = fade w U.! i ]
  ++ concat [ [ dotA 255 c (x + bw - 372 + i2f k * 74) (y + 20) 10, say s (x + bw - 363 + i2f k * 74) (y + 25) ink 14 L ] | (k, (s, c)) <- ixs (zip kindNames kindCols) ]
  ++ (case nearest of
        Just (q, (px, py)) | [a, p, _] <- vals q -> let { s = at' kindNames (kind q) "" ++ "   " ++ fmtN a 0 ++ " years old   " ++ fmtN p 0 ++ " pages"; tw = textW s 14 + 20; tx = if px > x + bw - tw - 30 then px - tw - 16 else px + 16 } in [ ringAt 255 2 ink px py 26, roundA 225 ink 6 tx (py - 16) tw 26, say s (tx + 10) (py + 2) hoshi 14 L ]
        _ -> [])
  -- ---- 右：3 本のつまみ
  ++ [ sheet sx y sw h "", say (show (left ix) ++ " left") (sx + 18) (y + 40) (if left ix > 0 then enji else (200, 30, 30)) 30 L, sayFit ("of " ++ show nBook ++ "   (counting them all: " ++ show (brute ix) ++ ")") (sx + 190) (y + 38) dimc 14 L (sw - 206) ]
  ++ [ slider w a b | (a, b) <- sliders env ]
  ++ [ say ("stop at 0 (Z): " ++ (if stopper w then "on. A knob stops before 0 books" else "off. You can reach 0")) (sx + 18) (y + h - 38) (if stopper w then leafc else enji) 14 L
     , say ("books checked just now: " ++ show (touched ix) ++ " (all: 600 x 3)") (sx + 18) (y + h - 16) dimc 14 L
     , note env dimy "dark: left   pale: left if the knob moves back   gray: all books   red line: none here", autoBadge env (auto w), drawSelfTest env ])
  where
    ix = idx w
    (x, y, bw, h) = area env
    g = G { gx = x + 56, gy = y + 54, gw = bw - 82, gh = h - 108, gx0 = 0, gx1 = 72, gy0 = 0, gy1 = 240 }
    (lo0, hi0) = limOf ix 0
    (lo2, hi2) = limOf ix 2
    (bx, by) = (gX g (i2d lo0 * 72 / i2d nBin), gY g (i2d hi2 * 10))
    dots = [ (i, q, (gX g a, gY g l), sqrt (d2f p) * 0.42) | (i, q) <- ixs (V.toList books), [a, p, l] <- [vals q] ]
    (mx, my) = mouseP env
    nearest = fmap snd (foldl' (\best (i, q, (px, py), _) -> let d = sqrt ((px - mx) * (px - mx) + (py - my) * (py - my)) in if miss ix U.! i == 0 && d < maybe 12 fst best then Just (d, (q, (px, py))) else best) Nothing dots)
    sx = x + bw + 22
    sw = envW env - sx - 30

slider :: World -> Int -> Box -> Picture
slider w a (x, y, sw, h) = Pictures (
  [ say (show (a + 1) ++ " " ++ nm ++ "   " ++ fmtN (i2d lo * u) 0 ++ " to " ++ fmtN (i2d hi * u) 0 ++ " " ++ un) x (y + 10) (if on then enji else ink) 15 L ]
  ++ concat [ [ bar linec n, bar (if b >= lo && b < hi then brass else mixCol brass kami 0.55) v, if v == 0 then flatBox 150 (200, 60, 50) (bx, by, bw - 2, 3) else Blank ]
            | b <- [0 .. nBin - 1], let { bx = x + i2f b * bw + 1; v = hist ix U.! (a * nBin + b); n = at' sizes b 0; bar c m = let q = bh * i2f m / i2f top in if m > 0 then flatBox 255 c (bx, by - q, bw - 2, q) else Blank } ]
  ++ [ capSeg 255 5 linec x (by + 12) (x + sw) (by + 12), capSeg 255 5 brass (x + i2f lo * bw) (by + 12) (x + i2f hi * bw) (by + 12) ]
  ++ [ dotA 255 (if held w == Just (a, s) then enji else ink) (x + i2f v * bw) (by + 12) 17 | (v, s) <- [(lo, 0), (hi, 1)] ]
  ++ [ say ("LEFT " ++ pre (lo - 1) hi ++ "   RIGHT " ++ pre (lo + 1) hi) x (by + 35) tc 14 L, say ("DOWN " ++ pre lo (hi - 1) ++ "   UP " ++ pre lo (hi + 1)) (x + sw) (by + 35) tc 14 R ])
  where
    ix = idx w
    (nm, un, tp) = at' atts a ("", "", 1)
    u = tp / i2d nBin
    (lo, hi) = limOf ix a
    on = a == pick w
    tc = if on then ink else dimc
    bw = sw / i2f nBin
    sizes = [ length q | q <- V.toList (V.slice (a * nBin) nBin binBooks) ]
    top = maximum (1 : sizes)
    bh = h - 58
    by = y + 22 + bh
    pre l q = if l >= q || l < 0 || q > nBin then "-" else show (preview ix a l q)     -- 押す前にわかる冊数

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start08
  Ch 'z' -> hand { stopper = not (stopper w) }
  Ch 'x' -> hand { idx = clear }
  ArrR -> go 0 (lo + 1)
  ArrL -> go 0 (lo - 1)
  ArrU -> go 1 (hi + 1)
  ArrD -> go 1 (hi - 1)
  _ | d >= 1 && d <= 3 -> hand { pick = d - 1 }
  _ -> case ev of
    EventKey (MouseButton LeftButton) Down _ _ -> case [ (a, if abs (v - i2d l) < abs (v - i2d r) then 0 else 1) | (a, b@(x, _, sw, _)) <- sliders env, abs (my - rail b) < 16, mx > x - 12, mx < x + sw + 12, let { v = valueAt b; (l, r) = limOf (idx w) a } ] of
      [] -> w { held = Nothing }
      hs -> let q@(a, _) = foldl' (\_ p -> p) (0, 0) hs in pull q hand { held = Just q, pick = a }
    EventKey (MouseButton LeftButton) Up _ _ -> w { held = Nothing }
    EventMotion _ | Just q <- held w -> pull q w
    _ -> w
  where
    d = digitOf k
    (mx, my) = mouseP env
    hand = w { auto = False }
    (lo, hi) = limOf (idx w) (pick w)
    go side v = hand { idx = tryLim (stopper w) (pick w) side v (idx w) }
    rail (_, y, _, h) = y + h - 24
    valueAt (x, _, sw, _) = f2d ((mx - x) / sw) * i2d nBin
    pull (a, side) q = case lookup a (sliders env) of
      Just b -> q { idx = tryLim (stopper q) a side (clampI (jsRound (valueAt b)) 0 nBin) (idx q) }
      Nothing -> q

-- ---------- やってみよう ----------
-- 1. 残りをちょうど 10 冊くらいにしよう。どの条件から動かすと楽？
-- 2. Z で 0 件止めを切って、わざと 0 件にしよう。どこをもどせばよいか、わかる？
-- 3. 「検索ボタンを押すまで結果が出ない」画面と、どこがちがう？
-- 4. ★ nBin を 12 や 48 に。細かいほど、使いやすい？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("はじめは 600 冊、どの山の合計も 600", left clear == nBook && and [ preview clear a 0 nBin == nBook | a <- [0 .. 2] ])
  , ("索引の残り件数 = 全部を数え直した件数（でたらめに 300 回動かしても）", and [ left q == brute q | (_, q, _) <- runs ])
  , ("動かす前に見せる件数は、動かしたあとの件数と同じ", and [ s == left q | (_, q, s) <- runs ])
  , ("山の高さも、数え直した答えと同じ", and [ recount q == hist q | (i, q, _) <- runs, i `mod` 20 == 0 ])
  , ("0 件止めが入っていれば、400 回動かしても 0 件にならない", all ((> 0) . left) tries)
  , ("同じ所に動かすと、何も調べ直さない", let { (l, r) = limOf end 0; q = setLim 0 l r end } in touched q == 0 && left q == left end)
  , ("全部もどすと、600 冊にもどる", let q = foldl' (\p a -> setLim a 0 nBin p) end [0 .. 2] in left q == nBook && U.all (== 0) (miss q)) ]
  where
    moves = withSeed 9 (do
      a <- replicateR 300 (do { a <- rndInt 3; p <- rndInt nBin; q <- rndInt (nBin - p); pure (a, p, p + 1 + q) })
      b <- replicateR 400 (do { a <- rndInt 3; s <- rndInt 2; v <- rndInt (nBin + 1); pure (a, s, v) })
      pure (a, b))
    runs = go (0 :: Int) clear (fst moves)
    go i q ms = case ms of { [] -> []; ((a, p, r) : rest) -> let q' = setLim a p r q in (i, q', preview q a p r) : go (i + 1) q' rest }
    tries = drop 1 (scanl (\q (a, s, v) -> tryLim True a s v q) clear (snd moves))
    end = foldl' (\_ q -> q) clear tries
    recount q = U.accum (+) (U.replicate (3 * nBin) 0) [ (c * nBin + binOf i c, 1) | c <- [0 .. 2], i <- [0 .. nBook - 1], okBook q (/= c) i ]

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
