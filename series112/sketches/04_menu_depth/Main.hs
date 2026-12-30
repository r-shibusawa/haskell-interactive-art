-- ============================================
-- 04 広いか、深いか ─ 64 個の項目を、1 枚に全部ならべる？ 2 つずつ 6 回えらぶ？ 階段の分け方で、かかる時間が変わる。
-- 1 段に b 個あるとき：初めての人は上から順にさがす → c + t·(b + 1)/2 秒。場所を覚えた人は → c + k·log₂(b) 秒。段の数だけ足す。
-- 64 = 2^6 なので、分け方は 11 通り（順番は合計を変えない）。64×1、8×8、4×4×4、2×2×2×2×2×2 が、同じ数ずつの分け方。
-- 覚えた人の k·log₂(b) を全部の段で足すと、いつも 6k。だから段の少ない 64×1 がいちばん速い。秒数は、この教材で決めた模型。
-- 1〜4 分け方　Z 初めて / 覚えた　← → 1 個を見る時間 t　↑↓ 1 段ごとの手間 c　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', nub)
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

look0, open0, knowK :: Double
look0 = 0.25                                  -- ★ t [秒/個]
open0 = 0.7                                   -- ★ c [秒/段]
knowK = 0.15                                  -- ★ k [秒/ビット]

forms :: [[Int]]
forms = [[64], [8, 8], [4, 4, 4], [2, 2, 2, 2, 2, 2]]

level :: Int -> Double -> Double -> Bool -> Double    -- 1 段の平均の時間
level b c t known = c + (if known then knowK * logBase 2 (i2d b) else t * i2d (b + 1) / 2)

mean :: [Int] -> Double -> Double -> Bool -> Double   -- 分け方 f の平均の時間（式）
mean f c t known = sumOf [ level b c t known | b <- f ]

digits :: [Int] -> Int -> [Int]               -- 項目 i は、各段の何番目か
digits f i = snd (foldr (\b (r, ds) -> (r `div` b, r `mod` b : ds)) (i, []) f)

one :: [Int] -> Int -> Double -> Double -> Bool -> [Double]    -- 項目 i を選ぶ時間（段ごと）
one f i c t known = [ c + (if known then knowK * logBase 2 (i2d b) else t * i2d (d + 1)) | (b, d) <- zip f (digits f i) ]

splits :: Int -> Int -> [[Int]]               -- 2^n の分け方を全部（1 段は 2^m まで）
splits n m = if n == 0 then [[]] else [ 2 ^ k : r | k <- [min n m, min n m - 1 .. 1], r <- splits (n - k) k ]

nameOf :: [Int] -> String
nameOf f = case f of
  [b] -> show b ++ "x1"
  _ | length f == 6 -> "2, six times"
  b : r -> show b ++ concatMap (("x" ++) . show) r
  [] -> ""

data World = World { look, open, clock :: !Double, sel, goal :: !Int, knows, auto :: !Bool }

start04 :: World
start04 = World look0 open0 0 1 0 False True

goals :: [Int]                                -- さがす項目（40 個をくり返す）
goals = withSeed 1204 (replicateR 40 (rndInt 64))

formOf :: World -> [Int]
formOf w = at' forms (sel w) [64]

itemOf :: World -> Int
itemOf w = at' goals (goal w `mod` 40) 0

timesOf :: World -> [Double]
timesOf w = one (formOf w) (itemOf w) (open w) (look w) (knows w)

main :: IO ()
main = runSketch (sketch "112-04 Wide or deep" start04)
  { skBack = col kami
  , skStart = \_ -> printSelfTest selfTest >> pure start04
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "menu_depth" env (scene env w) >> pure w
      k -> pure (onKey k w) }

step :: Double -> World -> World
step dt w
  | c <= sumOf (timesOf w) + 0.9 = w { clock = c }
  | auto w = let s = (sel w + 1) `mod` 4 in w { clock = 0, goal = goal w + 1, sel = s, knows = if s == 1 then not (knows w) else knows w }
  | otherwise = w { clock = 0, goal = goal w + 1 }
  where c = clock w + dt * (if sel w == 0 && not (knows w) then 2.5 else 1)

onKey :: Btn -> World -> World
onKey k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start04
  Ch 'z' -> hand w { knows = not (knows w) }
  ArrL -> hand w { look = max 0.05 (toFixed 2 (look w - 0.05)) }
  ArrR -> hand w { look = min 0.6 (toFixed 2 (look w + 0.05)) }
  ArrU -> hand w { open = min 6 (toFixed 1 (open w + 0.3)) }
  ArrD -> hand w { open = max 0.1 (toFixed 1 (open w - 0.3)) }
  _ | d >= 1 && d <= 4 -> hand w { sel = d - 1 }
  _ -> w
  where { hand v = v { auto = False, clock = 0 }; d = digitOf k }

scene :: Env -> World -> Picture
scene env w = view env
  [ kamiBg env, hudTitle env "Wide or deep" "1-4 how to divide   Z first time / remembered   LEFT RIGHT time per item   UP DOWN cost per level   A auto   R restart   S save"
  , frameBox 40 92 wd h (nameOf (formOf w) ++ ": " ++ (if knows w then "a user who remembers the places" else "first time (reads from the top)"))
  , menuScene w 56 132 (wd - 32) (h - 56), side w (40 + wd + 24) 92 (envW env - wd - 104) h, autoBadge env (auto w), drawSelfTest env ]
  where { wd = envW env * 0.58; h = envH env - 134 }

menuScene :: World -> Float -> Float -> Float -> Float -> Picture
menuScene w x y wd h = Pictures (
  [ say ("looking for no. " ++ show (it + 1)) x (y + 16) shu 16 L
  , say (if found then "found!  " ++ fmtN (sumOf (timesOf w)) 2 ++ " s" else "level " ++ show (now + 1) ++ ": " ++ (if tt < open w then "open the " ++ (if now > 0 then "next level" else "menu") else if knows w then "go to the known place" else "read in order")) (x + wd) (y + 16) (if found then okc else ink) 16 R ]
  ++ (if n == 1 then [ cell (x + i2f (i `div` 16) * (cw + 12)) (top + i2f (i `mod` 16) * (hh / 16)) cw (hh / 16 - 4) ("no. " ++ show (i + 1)) (now > 0 && i == it) (now == 0 && i == min seen d0) (now == 0 && i < seen) | i <- [0 .. 63] ]
      else concat (zipWith3 column [0 ..] (zip f ds) (scanl (\(b, u) (c, d) -> (b + d * (u `div` c), u `div` c)) (0, 64) (zip f ds)))))
  where
    f = formOf w
    n = length f
    it = itemOf w
    ds = digits f it
    d0 = at' ds 0 0
    (now, tt) = go 0 (clock w) (timesOf w)
    go !i t (c : r) | t >= c = go (i + 1) (t - c) r
    go i t _ = (i :: Int, t)
    found = now >= n
    seen = if found || knows w then -1 else floorI ((tt - open w) / look w)
    cols = if n == 1 then 4 else n
    cw = (wd - 12 * i2f (cols - 1)) / i2f cols
    top = y + 34
    hh = h - 40
    column k (b, d) (from, unit)
      | not (k < now || k == now && tt >= open w * 0.5) = [ dashPath 6 6 1.5 linec (let ps = roundPts 8 cx ty cw (rh * i2f b - 4) in ps ++ take 1 ps) ]
      | otherwise = [ cell cx (ty + i2f i * rh) cw (rh - 5) (nm (from + i * wide)) (k < now && i == d) (k == now && i == min seen d) (k == now && i < seen) | i <- [0 .. b - 1] ]
      where
        cx = x + i2f k * (cw + 12)
        rh = min 66 (hh / i2f b)
        ty = top + i2f k * max 0 (hh - rh * i2f b) / i2f (max 1 (n - 1))
        wide = unit `div` b
        nm lo = if wide == 1 then "no. " ++ show (lo + 1) else show (lo + 1) ++ " - " ++ show (lo + wide)

cell :: Float -> Float -> Float -> Float -> String -> Bool -> Bool -> Bool -> Picture      -- 1 つの項目：on = 選んだ、eye = いま見ている、old = もう見た
cell x y w h s on eye old = Pictures
  [ rectSF (if on || eye then 2.4 else 1) (if on then shu else if eye then kin else linec) (if on then (253, 226, 216) else if eye then (252, 240, 208) else if old then (234, 238, 240) else panelc) (min 7 (h / 3)) x y w h
  , sayFit s (x + w / 2) (y + h / 2 + 5) (if on then shu else if old then namari else ink) 14 C (w - 8), if eye then dotA 255 kin (x + 12) (y + h / 2) 8 else Blank ]

side :: World -> Float -> Float -> Float -> Float -> Picture
side w x y wd h = Pictures (
  [ panelBox x y wd h, say ("t = " ++ fmtN (look w) 2 ++ " s/item   c = " ++ fmtN (open w) 1 ++ " s/level") bx (y + 28) ink 16 L
  , legend bx (y + 48) [(aoi, "first time: read in order"), (shu, "remembered: knows the place")], say "mean [s]  * best" (bx + bw) (y + 90) dimc 14 R ]
  ++ [ Pictures [ if f == formOf w then roundA 255 (253, 240, 232) 6 (bx - 8) (yy - 2) (bw + 16) (lh - 2) else Blank, sayFit (nameOf f) bx (yy + 20) (if f == formOf w then shu else ink) 14 L 86
                , hbar (bx + 92) (yy + 4) (bw - 158) 10 (a / top) aoi, hbar (bx + 92) (yy + 18) (bw - 158) 10 (b / top) shu
                , say ((if i == i1 then "* " else "") ++ fmtN a 2) (bx + bw) (yy + 14) aoi 14 R, say ((if i == i2 then "* " else "") ++ fmtN b 2) (bx + bw) (yy + 30) shu 14 R ]
     | (i, (f, a, b)) <- ixs rows, let yy = y + 98 + i2f i * lh ]
  ++ [ sayBox ("Fastest: " ++ nameOf (pickF i1) ++ " the first time, " ++ nameOf (pickF i2) ++ " once remembered. The same screen, but practice changes the answer - if there is room to show 64 items at once.") bx (y + h - 80) bw dimc ])
  where
    (bx, bw) = (x + 18, wd - 36)
    rows = [ (f, mean f (open w) (look w) False, mean f (open w) (look w) True) | f <- splits 6 6 ]
    top = maxOf [ a | (_, a, _) <- rows ]
    i1 = argMin [ a | (_, a, _) <- rows ]
    i2 = argMin [ b | (_, _, b) <- rows ]
    pickF i = at' (splits 6 6) i []
    lh = (h - 214) / 11

-- ---------- やってみよう ----------
-- 1. ↑↓ で 1 段ごとの手間 c を変えると、初めての人の最短はどう動く？
-- 2. ← → で 1 個を見る時間 t を短くすると？ c と t の「比」だけで決まることを確かめよう。
-- 3. 覚えた人の最短は、どんなに変えても 64×1。なぜ？
-- 4. ★ knowK を 0 にすると、覚えた人の時間は何だけで決まる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("64 = 2^6 の分け方は 11 通りで、かけるとどれも 64", length fs == 11 && all ((== 64) . product) fs && length (nub fs) == 11)
  , ("平均の時間：式の答えと、64 項目すべての平均が一致（初めて・覚えた）", and [ near (meanOf [ sumOf (one f i 0.7 0.25 kn) | i <- [0 .. 63] ]) (mean f 0.7 0.25 kn) 1e-9 | f <- fs, kn <- [False, True] ])
  , ("各段の番号から、もとの項目番号にもどせる", and [ foldl' (\a (b, d) -> a * b + d) 0 (zip f (digits f i)) == i | f <- fs, i <- [0 .. 63] ])
  , ("段の順番を入れかえても、平均は同じ", near (mean [16, 4] 0.7 0.25 False) (mean [4, 16] 0.7 0.25 False) 1e-12)
  , ("初めての人：手間 c が小さいと 4×4×4、大きいと 8×8、とても大きいと 64×1 が最短", best 0.1 0.25 False == [4, 4, 4] && best 1.5 0.25 False == [8, 8] && best 9 0.25 False == [64])
  , ("最短の分け方は c と t の比だけで決まる。覚えた人は、いつも 64×1", and [ best c t False == best (c * 2) (t * 2) False && length (best c t True) == 1 | c <- takeWhile (< 8) (iterate (+ 0.3) 0.1), t <- [0.1, 0.25, 0.5] ])
  , ("1 段ごとの手間がふえるほど、最短の段の数はへる（ふえることはない）", and (zipWith (>=) ns (drop 1 ns)) && at' ns 0 0 > at' ns 5 0) ]
  where
    fs = splits 6 6
    best c t kn = at' fs (argMin [ mean f c t kn | f <- fs ]) []
    ns = [ length (best c 0.25 False) | c <- [0.05, 0.3, 1, 3, 9, 30] ]

-- ==================================================
-- ここから下は「ふるまいの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（製図台：白い紙、黒鉛、朱、うすい水色）
type RGB = (Float, Float, Float)

kami, ink, shu, mizu, aoi, kin, namari, okc, badc, dimc, panelc, linec, shiro :: RGB
kami = (249, 248, 242)                        -- 背景（製図用紙）
ink = (46, 51, 59)                            -- 文字（黒鉛）
shu = (217, 72, 41)
mizu = (160, 212, 225)
aoi = (34, 116, 146)
kin = (198, 150, 58)
namari = (138, 145, 152)
okc = (30, 118, 88)
badc = (182, 28, 46)
dimc = (94, 101, 110)
panelc = (255, 255, 252)
linec = (205, 217, 222)
shiro = (255, 255, 255)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)
  where c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

clampv :: Double -> Double -> Double -> Double   -- はさむ（NaN なら a に戻す）
clampv v a b = if isNaN v || v < a then a else if v > b then b else v

sumOf :: [Double] -> Double                   -- 左から順に足す
sumOf = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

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

panelR :: Float -> Float -> Float -> Float -> Float -> Picture
panelR r x y w h = Pictures [Color (col panelc) (Polygon ps), Color (col linec) (poly ps)]
  where ps = roundPts r x y w h

roundPts :: Float -> Float -> Float -> Float -> Float -> [(Float, Float)]
roundPts r0 x y w h = [ (cx + r * cos a, cy + r * sin a)
    | (cx, cy, q) <- [(x + w - r, y + h - r, 0), (x + r, y + h - r, 1), (x + r, y + r, 2), (x + w - r, y + r, 3)], k <- [0 .. 5 :: Int], let a = (q + i2f k / 5) * pi / 2 ]
  where r = max 0 (min r0 (min w h / 2))

dotA :: Float -> RGB -> Float -> Float -> Float -> Picture              -- 直径 d の円
dotA a c x y d = Translate x y (Color (colA a c) (disc (max 0 d / 2)))

lineP :: Float -> RGB -> [(Float, Float)] -> Picture                    -- 折れ線（太さ 1.2 以下は細い線）
lineP = linePA 255

linePA :: Float -> Float -> RGB -> [(Float, Float)] -> Picture
linePA a wt c pts = case pts of
  (_ : _ : _) -> Color (colA a c) (if wt <= 1.2 then Line pts else thickPath wt pts)
  _ -> Blank

seg :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture   -- 透明度 a、太さ wt の線分
seg a wt c x1 y1 x2 y2 = linePA a wt c [(x1, y1), (x2, y2)]

kamiBg :: Env -> Picture                      -- 方眼の入った製図用紙（ふつうの大きさのときは 1 回だけ作って使いまわす）
kamiBg env = if envW env == 1280 && envH env == 800 then bg1280 else paper (envW env) (envH env)

bg1280 :: Picture
bg1280 = paper 1280 800

paper :: Float -> Float -> Picture
paper w h = Pictures [ Color (colA a (120, 190, 208)) (Line ps) | (a, d) <- [(28, 20), (66, 100)], ps <- [ [(x + 0.5, 0), (x + 0.5, h)] | x <- upto d w ] ++ [ [(0, y + 0.5), (w, y + 0.5)] | y <- upto d h ] ]
  where upto d m = takeWhile (<= m) (iterate (+ d) 0)

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ Color (col shu) (Polygon [(0, 20), (12, 20), (12, 46), (0, 46)]), say t 30 41 ink 21 L, sayFit s 30 66 dimc 14 L (envW env - 60) ]

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: back to auto)") (envW env - 234) (envH env - 14) (if on then shu else dimc) 14 R

panelBox :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の、角のまるいパネル
panelBox = panelR 12

rectSF :: Float -> RGB -> RGB -> Float -> Float -> Float -> Float -> Float -> Picture   -- 太さ wt の線 sc で囲み、fc で塗った、角の半径 r の四角
rectSF wt sc fc r x y w h = Pictures [Color (col fc) (Polygon ps), lineP wt sc (ps ++ take 1 ps)]
  where ps = roundPts r x y w h

maxOf :: [Double] -> Double                   -- 最大（空なら 0）
maxOf xs = case xs of { [] -> 0; (y : ys) -> foldl' max y ys }

argMin :: [Double] -> Int                     -- 最小の番号（同点なら小さい番号）
argMin = argMax . map negate

roundA :: Float -> RGB -> Float -> Float -> Float -> Float -> Float -> Picture   -- 透明度 a、角の半径 r
roundA a c r x y w h = Color (colA a c) (Polygon (roundPts r x y w h))

hbar :: Float -> Float -> Float -> Float -> Double -> RGB -> Picture    -- 横の棒（0〜1）
hbar x y w h frac c = Pictures [roundA 255 linec (h / 2) x y w h, roundA 255 c (h / 2) x y (max h (w * d2f (clampv frac 0 1))) h]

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

replicateR :: Int -> Rand a -> Rand [a]       -- n 回くり返して結果を順に集める
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

toFixed :: Int -> Double -> Double            -- 小数 d 桁に丸める
toFixed d v = i2d (jsRound (v * 10 ^ d)) / 10 ^ d

legend :: Float -> Float -> [(RGB, String)] -> Picture    -- 線の色と名前
legend x y items = Pictures [ Pictures [seg 255 3 c x yy (x + 18) yy, say s (x + 26) (yy + 5) ink 14 L] | (i, (c, s)) <- ixs items, let yy = y + 20 * i2f i ]

dashPath :: Float -> Float -> Float -> RGB -> [(Float, Float)] -> Picture    -- 点線の折れ線（on だけ描いて off だけあける）
dashPath on off wt c = Pictures . go True on
  where
    go pen left ((x1, y1) : (x2, y2) : r)
      | l <= left = [ s | pen, l > 0, let s = seg 255 wt c x1 y1 x2 y2 ] ++ go pen (left - l) ((x2, y2) : r)
      | otherwise = let { t = left / l; p@(mx, my) = (x1 + (x2 - x1) * t, y1 + (y2 - y1) * t) } in [ seg 255 wt c x1 y1 mx my | pen ] ++ go (not pen) (if pen then off else on) (p : (x2, y2) : r)
      where l = sqrt ((x2 - x1) * (x2 - x1) + (y2 - y1) * (y2 - y1))
    go _ _ _ = []

frameBox :: Float -> Float -> Float -> Float -> String -> Picture  -- 画面の窓（上に題名の帯）
frameBox x y w h title = Pictures (
  [ roundA 22 ink 10 (x + 3) (y + 5) w h, rectSF 1.6 ink panelc 10 x y w h
  , Color (col mizu) (Polygon ([ p | p@(_, py) <- roundPts 9 (x + 1) (y + 1) (w - 2) 50, py < y + 20 ] ++ [(x + w - 1, y + 26), (x + 1, y + 26)])) ]
  ++ [ dotA 210 shiro (x + 15 + 14 * k) (y + 13.5) 8 | k <- [0 .. 2] ] ++ [ sayFit title (x + 62) (y + 19) ink 14 L (w - 76) ])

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
drawSelfTest env = say (selfTestLine selfTest) (envW env - 24) (envH env - 14) (if all snd selfTest then okc else badc) 14 R
