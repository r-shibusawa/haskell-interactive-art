-- ============================================
-- 01 目に飛びこむしるし ─ たくさんのしおりの中に、1 枚だけちがうものがある。色・向き・大きさ・動きのどれか 1 つが仲間はずれなら、数が増えてもすぐ見つかる。
-- 「色はこれ、向きはこれ」の組み合わせでしか見分けられないと、とたんに目立たなくなる。
-- 目立ち度 = （ちがう 1 枚の、ほかとのちがいの大きさ）−（ほかの中でいちばん大きいちがい）。合成の利用者がさがす時間は、この教材で決めた模型。
-- 1〜6 しるしの種類　← → 枚数　N ならべ直す　H 答え　クリックで自分もさがす　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Exception (evaluate)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (elemIndex, foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32, Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

kindNames :: [String]
kindNames = ["color", "tilt", "size", "motion", "color x tilt", "color and tilt"]

baseT, eachT :: Double
baseT = 0.45                                  -- ★ さがす時間の模型：はじめの 0.45 秒と、
eachT = 0.05                                  -- ★ 1 枚たしかめるごとの 0.05 秒

counts :: [Int]
counts = [8, 14, 20, 28, 36, 48, 60]

type Item = [Int]                             -- しおり 1 枚 = [色, 向き, 大きさ, 動き]（それぞれ 0 か 1）

makeItems :: Int -> Int -> [Item]             -- 番号 0 がちがう 1 枚
makeItems kind n = odd1 : [ if kind == 4 then (if odd i then [1, 0, 0, 0] else [0, 1, 0, 0]) else [0, 0, 0, 0] | i <- [1 .. n - 1] ]   -- 組み合わせ：色だけ同じ仲間と、向きだけ同じ仲間が半分ずつ
  where odd1 = if kind >= 4 then [1, 1, 0, 0] else [ if c == kind then 1 else 0 | c <- [0 .. 3] ]

contrast :: [Item] -> [Double]                -- それぞれの、ほかとのちがい（4 つの特徴のうち、いちばん大きいもの）
contrast items = [ maxOf [ i2d (if v == 1 then n - t else t) / i2d (n - 1) | (v, t) <- zip f tots ] | f <- items ]
  where { n = length items; tots = foldl' (zipWith (+)) [0, 0, 0, 0] items }

popout :: [Item] -> Double                    -- 目立ち度（−1〜1）
popout items = case contrast items of { (a : rest) -> a - maxOf rest; [] -> 0 }

popTab :: [[Double]]                          -- 種類 × 枚数 の目立ち度
popTab = [ [ popout (makeItems k n) | n <- counts ] | k <- [0 .. 5] ]

meanTime :: Int -> Int -> Double              -- 平均のさがす時間
meanTime kind n = baseT + eachT * (1 - popout (makeItems kind n)) * (i2d n + 1) / 2

oneTime :: Int -> Double -> Rand Double       -- 1 回ぶん：でたらめな順に見ていき、当たった所でおわり
oneTime n pop = do
  k <- rndInt n
  z <- randn
  pure $! baseT + eachT * (1 - pop) * (1 + i2d k) + 0.05 * z

shuffle :: Int -> Rand [Int]                  -- 0〜n−1 をでたらめに並べる
shuffle n = go (n - 1) (U.enumFromN 0 n)
  where go i v = if i <= 0 then pure (U.toList v) else do { j <- rndInt (i + 1); go (i - 1) (v U.// [(i, v U.! j), (j, v U.! i)]) }

data World = World
  { auto :: !Bool, kind, cnt, seed, clock :: !Int, shown :: !Bool, age :: !Double, res :: ![[(Double, Double)]]
  , mine :: !(Maybe Double), items :: ![Item], spots :: ![(Double, Double)], walk :: ![Int], rng :: !Rng }

start01 :: World
start01 = deal (World True 0 3 1 0 False 0 (map (const (map (const (0, 0)) counts)) kindNames) Nothing [] [] [] (rngOf 1))

deal :: World -> World                        -- 置き場所を決める（ます目をまぜて、少しずらす）
deal w = w { items = its, spots = ps, walk = drop (max 0 (found + 1 - len)) (take (found + 1) ord), age = 0, shown = False, mine = Nothing, rng = g }
  where
    n = at' counts (cnt w) 20
    its = makeItems (kind w) n
    ((ps, ord), g) = runRand (do
      cell <- shuffle 70                      -- 10 列 × 7 段
      p <- mapM (\c -> do { a <- rndRange (-0.17) 0.17; b <- rndRange (-0.15) 0.15; pure ((i2d (c `mod` 10) + 0.5 + a) / 10, (i2d (c `div` 10) + 0.5 + b) / 7) }) (take n cell)
      o <- shuffle n
      pure (p, o)) (rngOf (50 + seed w * 7 + kind w))
    found = fromMaybe 0 (elemIndex 0 ord)
    len = max 1 (jsRound ((1 - popout its) * i2d (found + 1)))

main :: IO ()
main = runSketch (sketch "114-01 What jumps out" start01)
  { skBack = col yoru
  , skStart = \_ -> printSelfTest selfTest >> evaluate start01
  , skStep = \_ dt w -> evaluate (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "preattentive" env (scene env w) >> pure w
      k -> evaluate (onEvent env ev k w) }

step :: Double -> World -> World
step dt w0 = length (concat r) `seq` w1 { res = r, rng = g }
  where
    a = age w0 + dt
    c = clock w0 + 1
    w1 | auto w0 && a > 0.9 + i2d (length (walk w0)) * 0.13 + 1.6 = deal w0 { clock = c, kind = c `mod` 6, cnt = at' [3, 5, 6] ((c `div` 6) `mod` 3) 3, seed = seed w0 + 1 }
       | otherwise = w0 { age = a }
    (r, g) = runRand (mapM (\(qs, ps) -> mapM more (zip3 qs counts ps)) (zip (res w1) popTab)) (rng w1)
    more (q@(m, s), n, p) = if m >= 300 then pure q else fmap (\t -> let { !m' = m + 1; !s' = s + t } in (m', s')) (oneTime n p)

area :: Env -> Box
area env = (30, 120, envW env * 0.6, envH env - 166)

place :: Env -> World -> Int -> (Float, Float)
place env w i = let { (x, y, aw, ah) = area env; (p, q) = at' (spots w) i (0.5, 0.5) } in (x + d2f p * aw, y + d2f q * ah)

unitOf :: Env -> Float                        -- ます目の大きさ
unitOf env = let (_, _, w, h) = area env in min (w / 10) (h / 7)

scene :: Env -> World -> Picture
scene env w = view env (
  [ yoruBg env, hudTitle env "What jumps out" "1-6 kind of mark   LEFT RIGHT how many   N shuffle   H answer   click: search yourself   A auto   R restart   S save"
  , drawChips kindNames (kind w) 30 84, sheet x y aw ah "" ]
  ++ [ bookmark f (place env w i) | (i, f) <- ixs (items w) ]
  ++ eye
  ++ [ side env w
     , case mine w of { Just t -> note env hoshi ("Your record: " ++ fmtN t 2 ++ " s (not stored). N: next"); Nothing -> note env dimy "green ring: where the synthetic user looks (slowed down)   gold ring: found" }
     , autoBadge env (auto w), drawSelfTest env ])
  where
    (x, y, aw, ah) = area env
    u = unitOf env
    bookmark f (px, py) = turnAt px py th [ Scale k k (Pictures [ roundA 34 (0, 0, 0) 3 (-u * 0.1 + 2) (-u * 0.27 + 3) (u * 0.2) (u * 0.54), roundA 255 (if on 0 then enji else aizome) 3 (-u * 0.1) (-u * 0.27) (u * 0.2) (u * 0.54), dotA 255 kami 0 (-u * 0.18) (u * 0.07) ]) ]
      where { on c = at' f c 0 == 1; k = if on 2 then 1.65 else 1; th = (if on 1 then 0.72 else 0) + (if on 3 then 0.42 * sin (age w * 5.5) else 0) }
    k0 = floorI ((age w - 0.9) / 0.13)        -- 合成の利用者の、目の動き（わかりやすいように、ゆっくり見せる）
    eye | not (auto w || shown w) = []
        | k0 >= length (walk w) || shown w = let (px, py) = place env w 0 in [ringAt 255 5 brass px py (u * 0.98)]
        | k0 >= 0 = let (px, py) = place env w (at' (walk w) k0 0) in [ringAt 190 3 leafc px py (u * 0.8)]
        | otherwise = []

side :: Env -> World -> Picture               -- 右：枚数と時間のグラフ、目立ち度
side env w = Pictures (
  [ sheet x y sw sh "Search time: synthetic users, 300 runs", plotAxes g "number of bookmarks" "seconds" [10, 20, 30, 40, 50, 60] [0, 0.5, 1, 1.5, 2] ]
  ++ concat [ drawCurve g c (if on then 3 else 1.5) [ (i2d n, meanTime k n) | n <- counts ]
              : if on || k == 4 then [ dotA 255 c (gX g (i2d n)) (gY g (s / max 1 m)) 8 | (n, (m, s)) <- zip counts (at' (res w) k []) ] else []
            | k <- [0 .. 5], let { on = k == kind w; c = if on then enji else (186, 176, 156) } ]
  ++ [ say "color x tilt" (gX g 40) (gY g 1.85) (if kind w == 4 then enji else dimc) 14 R, say "the other five: flat" (gX g 62) (gY g 0.62) (if kind w == 4 then dimc else enji) 14 R
     , say ("pop-out now  " ++ fmtN pop 2) (x + 16) yy ink 15 L, hbar (x + 16) (yy + 12) (sw - 32) 14 pop brass
     , say ("one more item: +" ++ fmtN (sl * 1000) 1 ++ " ms (model)") (x + 16) (yy + 52) ink 14 L
     , sayBox (case kind w of
         4 -> "Many are red, many are tilted. Neither feature alone finds the odd one, so each item must be checked."
         5 -> "Odd in color and in tilt. Either one is enough, so unlike the conjunction it stands out."
         _ -> "Odd in one feature. It stands out however many there are.") (x + 16) (yy + 84) (sw - 32) dimc
     , sayBox "Real eyes do not split neatly into \"instant\" and \"one by one\": the more alike, the slower, little by little." (x + 16) (y + sh - 54) (sw - 32) dimc ])
  where
    (ax, y, aw, sh) = area env
    x = ax + aw + 22
    sw = envW env - ax - aw - 52
    g = G { gx = x + 48, gy = y + 62, gw = sw - 72, gh = sh * 0.42, gx0 = 0, gx1 = 64, gy0 = 0, gy1 = 2.2 }
    pop = popout (items w)
    yy = gy g + gh g + 66
    sl = (meanTime (kind w) 60 - meanTime (kind w) 20) / 40

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w = case k of
  Ch 'a' -> deal w { auto = not (auto w) }
  Ch 'r' -> start01
  Ch 'n' -> hand w { seed = seed w + 1 }
  Ch 'h' -> w { shown = not (shown w), auto = False }
  ArrL -> hand w { cnt = max 0 (cnt w - 1) }
  ArrR -> hand w { cnt = min 6 (cnt w + 1) }
  _ | d >= 1 && d <= 6 -> hand w { kind = d - 1 }
  _ -> case clickOf env ev of
    Just p@(mx, my)
      | Just c <- chipHit kindNames 30 84 p -> hand w { kind = c }
      | inBox p (area env) -> if auto w then hand w else
          let (px, py) = place env w 0 in if mine w == Nothing && sqrt ((mx - px) ^ (2 :: Int) + (my - py) ^ (2 :: Int)) < unitOf env * 0.5 then w { mine = Just (age w), shown = True } else w
    _ -> w
  where
    d = digitOf k
    hand q = deal q { auto = False }

-- ---------- やってみよう ----------
-- 1. 1 と 5 を 60 枚でくらべよう。自分でも、かかる時間はちがう？
-- 2. 6 は、色も向きもちがう。5 とのちがいを、ことばで言うと？
-- 3. ★ eachT を 0.1 にすると、どの線だけが大きく動く？
-- 4. いつも使う画面で、いちばん目に飛びこむものは何？ それは、いちばん大事なもの？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("仲間はずれの 1 枚が、目立ち度の計算でいちばん大きい（組み合わせのほかは、全部）", and [ argMax (contrast a) == 0 && popout a > 0.8 | k <- sing, n <- ns, let a = makeItems k n ])
  , ("色 × 向き の目立ち度は、1 つの特徴の半分より小さい", and [ popout (makeItems 4 n) < 0.5 * popout (makeItems 0 n) | n <- ns ])
  , ("組み合わせでも、ちがう 1 枚は本当に 1 枚だけ", and [ length (filter (== [1, 1, 0, 0]) (makeItems 4 n)) == 1 | n <- ns ])
  , ("仲間はずれをなくすと、目立ち度は 0", near (popout (replicate 20 [0, 1, 0, 0])) 0 1e-12)
  , ("1 つの特徴なら、枚数で時間はほぼ変わらない（1 枚 1 ミリ秒より小さい）", and [ abs (slope k) < 0.001 | k <- sing ])
  , ("組み合わせは、1 枚ごとに 20〜30 ミリ秒のびる（全部見る時間の半分）", slope 4 > 0.02 && slope 4 < 0.03)
  , ("合成の 4000 回の平均は、式の平均と合う", near (withSeed 5 (fmap meanOf (replicateR 4000 (oneTime 36 (popout (makeItems 4 36)))))) (meanTime 4 36) 0.03) ]
  where
    ns = [8, 20, 60]
    sing = [0, 1, 2, 3, 5]
    slope k = (meanTime k 60 - meanTime k 20) / 40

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
