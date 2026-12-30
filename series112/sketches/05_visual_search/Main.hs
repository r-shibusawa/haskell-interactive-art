-- ============================================
-- 05 目でさがす ─ 朱色の丸はどこ？ 色だけちがうと、数がふえてもすぐ見つかる。色と形の組み合わせだと、数に比例して時間がかかる。
-- 逐次打ち切りの模型：1 個 s 秒で順に調べ、見つけたら止まる。「ある」とき平均 (n + 1)/2 個、「ない」とき n 個 → 傾きの比は 1 : 2。
-- 合成の利用者の時間に直線をあてはめて、植えつけた s を取りもどす。
-- 組み合わせでも速く見つかる例外はある。手がかり（色が同じものだけを調べる）を入れると、傾きは 2 つとも半分になる。
-- 1 色だけ　2 組み合わせ　3 組み合わせ + 手がかり　← → 個数　Z ある / ない　N 別の絵　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.IntMap.Strict as IM
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

eachS, baseS, wob, slow :: Double
eachS = 0.05                                  -- ★ 1 個を調べる時間 s [秒]
baseS = 0.45                                  -- ★ 調べるほかにかかる時間 [秒]
wob = 0.06                                    -- ★ ばらつき [秒]
slow = 2.5                                    -- 再生は 2.5 倍ゆっくり

sizes :: [Int]
sizes = [8, 16, 24, 32, 40]

modes :: [String]
modes = ["only the colour differs", "combination", "combination + cue"]

data Thing = Thing { uT, vT :: !Double, redT, roundT :: !Bool }

data Pic = Pic { things :: V.Vector Thing, ord :: [Int], looks :: !Int }     -- ord = 目を動かす順、looks = 調べる個数

-- 絵を 1 枚：朱の丸（0 番）= ねらい。色だけ → まわりは水色の丸。組み合わせ → 朱の四角と水色の丸が半分ずつ
makePic :: Int -> Int -> Bool -> Int -> Pic
makePic m n has seed = withSeed (5000 + seed * 13 + m) (do
  cells <- shuffleR 60
  ts <- mapM thing (zip [0 .. n - 1] cells)
  od <- shuffleL [ i | (i, t) <- ixs ts, m /= 2 || redT t ]
  let o = if m == 0 then [ 0 | has ] else od
  pure (Pic (V.fromList ts) o (if has then 1 + length (takeWhile (/= 0) o) else length o)))
  where
    thing (i, c) = do
      a <- rnd
      b <- rnd
      let { goal = has && i == 0; red = m > 0 && even i }
      pure (Thing ((i2d (c `mod` 10) + 0.5 + 0.44 * (a - 0.5)) / 10) ((i2d (c `div` 10) + 0.5 + 0.44 * (b - 0.5)) / 6) (goal || red) (goal || not red))

data Run = Run { nR :: !Int, hasR :: !Bool, tR :: !Double }

trials :: Int -> Int -> Int -> Double -> [Run]        -- 合成の試行
trials m reps seed s = withSeed (1205 + seed * 7 + m) (sequence [ one n has | n <- sizes, has <- [True, False], _ <- [1 .. reps] ])
  where
    one n has = do
      let pool = case m of { 0 -> 0; 1 -> n; _ -> n `div` 2 }
      k <- if has then (if pool > 0 then fmap (+ 1) (rndInt pool) else pure 1) else pure pool
      z <- randn
      let !t = baseS + s * i2d k + wob * z
      pure (Run n has t)

fitBoth :: [Run] -> (Fit, Fit)                -- ある・ない、それぞれの直線
fitBoth d = (f True, f False)
  where f h = let q = filter ((== h) . hasR) d in fitLine (map (i2d . nR) q) (map tR q)

dataAll :: [([Run], (Fit, Fit))]              -- 3 つのさがし方の、合成の 400 回ずつ
dataAll = [ (d, fitBoth d) | m <- [0 .. 2], let d = trials m 40 5 eachS ]

data World = World { mode, num, seed :: !Int, has' :: !Bool, clock :: !Double, pic :: Pic, auto :: !Bool }

start05 :: World
start05 = renew (World 1 24 1 True 0 (Pic V.empty [] 0) True)

renew :: World -> World
renew w = w { clock = 0, pic = makePic (mode w) (num w) (has' w) (seed w) }

need :: World -> Double
need w = 0.25 + eachS * i2d (looks (pic w))

main :: IO ()
main = runSketch (sketch "112-05 Searching with the eyes" start05)
  { skBack = col kami
  , skStart = \_ -> printSelfTest selfTest >> pure start05
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "visual_search" env (scene env w) >> pure w
      k -> pure (onKey k w) }

step :: Double -> World -> World
step dt w0
  | clock w <= need w + 0.55 = w
  | auto w = let { s = seed w + 1; k = s `mod` 6 } in renew w { seed = s, mode = k `div` 2, has' = even k, num = at' sizes ((s * 2) `mod` 5) 24 }
  | otherwise = renew w { seed = seed w + 1 }
  where w = w0 { clock = clock w0 + dt / slow }

onKey :: Btn -> World -> World
onKey k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start05
  Ch 'z' -> hand w { has' = not (has' w) }
  Ch 'n' -> hand w { seed = seed w + 1 }
  ArrL -> hand w { num = max 8 (num w - 8) }
  ArrR -> hand w { num = min 40 (num w + 8) }
  _ | d >= 1 && d <= 3 -> hand w { mode = d - 1 }
  _ -> w
  where { hand v = renew v { auto = False }; d = digitOf k }

scene :: Env -> World -> Picture
scene env w = view env (
  [ kamiBg env, hudTitle env "Searching with the eyes" "1-3 how to search   LEFT RIGHT number   Z there / not there   N new picture   A auto   R restart   S save"
  , frameBox x y wd h (at' modes (mode w) "" ++ ", " ++ show (num w) ++ " things; the red disc is " ++ (if has' w then "there" else "not there")) ]
  ++ [ linePA 150 2 kin [ (px t, py t) | t <- seen ] | mode w > 0 ]
  ++ [ Pictures [ if mode w > 0 && i `elem` tr then dotA 46 kin (px t) (py t) (sz * 1.9) else Blank
                , let c = if redT t then shu else (74, 160, 188) in if roundT t then dotA 255 c (px t) (py t) sz else boxA 255 c (px t - sz * 0.45) (py t - sz * 0.45) (sz * 0.9) (sz * 0.9) ]
     | (i, t) <- ixs (V.toList (things p)) ]
  ++ [ ringAt 255 3 ink (px t) (py t) (sz * 1.9) | mode w > 0, not done, t : _ <- [reverse seen] ]
  ++ [ ringAt 255 4 okc (px t) (py t) (sz * 2.1) | has' w, done || mode w == 0 && clock w > 0.25, Just t <- [things p V.!? 0] ]
  ++ [ say (if done then (if has' w then "found!" else "not there!") ++ "  looked at " ++ show (looks p) else if mode w > 0 then "looked at " ++ show (length tr) else "sees everything at once") (x + 20) (y + h - 18) (if done then okc else ink) 16 L
     , say (fmtN slow 1 ++ " times slower") (x + wd - 16) (y + h - 18) dimc 14 R, side w (x + wd + 24) y (envW env - wd - 104) h, autoBadge env (auto w), drawSelfTest env ])
  where
    (x, y, wd, h) = (40, 92, envW env * 0.56, envH env - 134)
    p = pic w
    done = clock w >= need w
    k = if clock w < 0.25 then -1 else min (looks p) (floorI ((clock w - 0.25) / eachS))
    tr = take (max 0 (min (k + 1) (looks p))) (ord p)
    seen = [ t | i <- tr, Just t <- [things p V.!? i] ]
    px t = x + 20 + d2f (uT t) * (wd - 40)
    py t = y + 40 + d2f (vT t) * (h - 100)
    sz = min 34 (wd / 22)

side :: World -> Float -> Float -> Float -> Float -> Picture
side w x y wd h = Pictures (
  [ panelBox x y wd h, sayFit ("400 synthetic trials: " ++ at' modes (mode w) "") bx (y + 28) ink 15 L (wd - 36), plotAxes g "number of things n" "time [s]" (map i2d sizes) [0, 1, 2] ]
  ++ [ Pictures ([ dotA 70 (if hasR r then shu else aoi) (gX g (i2d (nR r) + (if hasR r then -0.7 else 0.7) + i2d (i `mod` 9 - 4) * 0.08)) (gY g (tR r)) 5 | (i, r) <- ixs d ]
         ++ [ seg 255 3 c (gX g 4) (gY g (fa q + 4 * fb q)) (gX g 43) (gY g (fa q + 43 * fb q)) | (c, q) <- [(shu, yes), (aoi, no)] ]) | (d, (yes, no)) : _ <- [drop (mode w) dataAll] ]
  ++ [ legend (gx g + 12) (gy g + 16) [(aoi, "not there"), (shu, "there")], say "fitted slopes [ms per thing]" bx q0 ink 15 L ]
  ++ [ Pictures [ sayFit (show (m + 1) ++ " " ++ s) bx (yy + 15) (if m == mode w then shu else ink) 14 L (wd - 236), hbar bx (yy + 23) (wd - 130) 8 (a / 0.055) shu, hbar bx (yy + 33) (wd - 130) 8 (b / 0.055) aoi
                , say ("there " ++ fmtN (a * 1000) 1 ++ "  not " ++ fmtN (b * 1000) 1) (x + wd - 16) (yy + 15) dimc 14 R, if m > 0 then say ("ratio " ++ fmtN (b / a) 2) (x + wd - 16) (yy + 37) ink 14 R else Blank ]
     | (m, (s, (_, (Fit _ a, Fit _ b)))) <- ixs (zip modes dataAll), let yy = q0 + 12 + i2f m * 46 ]
  ++ [ sayBox (at' ["The slope is almost 0: more things, same time.", "To say \"not there\" you must check them all, so the slope doubles. The planted " ++ fmtN (eachS * 1000) 0 ++ " ms per thing comes back.", "Checking only the red things halves the work. Real people are known to be fast with some combinations, too."] (mode w) "") bx (q0 + 170) (wd - 36) dimc ])
  where
    bx = x + 18
    g = G { gx = x + 52, gy = y + 58, gw = wd - 72, gh = h * 0.44, gx0 = 0, gx1 = 44, gy0 = 0, gy1 = 2.8 }
    q0 = gy g + gh g + 62

-- ---------- やってみよう ----------
-- 1. 2 で、自分の目でも朱色の丸をさがそう。輪（合成の目）とどちらが速い？
-- 2. 「ない」と答えるほうが時間がかかるのは、なぜ？ 調べた数を見よう。
-- 3. 大事な知らせを目立たせるには、色・形・動きのどれを、いくつ使う？ 色が見分けにくい人にも伝わる？
-- 4. ★ eachS を 0.02 にすると、2 つの直線の傾きは？ 比は？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("色だけちがうとき、傾きはほぼ 0（1 個 1 ミリ秒より小さい）", abs (yes 0) < 0.001 && abs (no 0) < 0.001)
  , ("組み合わせ：「ない」の傾きから、植えつけた s がもどる（3 % 以内）", near (no 1 / eachS) 1 0.03)
  , ("組み合わせ：「ある」と「ない」の傾きの比は、およそ 1 : 2", near (no 1 / yes 1) 2 0.25)
  , ("手がかりを入れると、傾きは 2 つとも約半分。比は 1 : 2 のまま", near (no 2 / no 1) 0.5 0.03 && near (yes 2 / yes 1) 0.5 0.08 && near (no 2 / yes 2) 2 0.3)
  , ("植えつけた s を 0 にすると、組み合わせでも傾きは消える", let (a, b) = fitBoth (trials 1 400 91 0) in abs (fb a) < 0.001 && abs (fb b) < 0.001)
  , ("絵の中の朱色の丸は、「ある」なら 1 つだけ、「ない」なら 0", and [ length (filter (\t -> redT t && roundT t) (V.toList (things p))) == (if has then 1 else 0) && V.length (things p) == n && (m == 0 || has || looks p == length (ord p))
               | s <- [0 .. 29], m <- [0, 1, 2], has <- [True, False], n <- [8, 24, 40], let p = makePic m n has s ])
  , ("「ある」絵で調べる数の平均は (n + 1) ÷ 2", near (i2d (sum [ looks (makePic 1 24 True s) | s <- [0 .. 1499] ]) / 1500) 12.5 0.8)
  , ("同じ種なら同じ結果、別の種なら別の結果", hashOf 3 == hashOf 3 && hashOf 3 /= hashOf 4) ]
  where
    fits = [ fitBoth (trials m 400 90 eachS) | m <- [0, 1, 2] ]
    yes m = maybe 0 (fb . fst) (listToMaybe (drop m fits))
    no m = maybe 0 (fb . snd) (listToMaybe (drop m fits))
    hashOf s = intHash (map tR (trials 1 20 s eachS))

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

ringAt :: Float -> Float -> RGB -> Float -> Float -> Float -> Picture   -- 透明度 a、太さ wt、直径 d の輪
ringAt a wt c x y d = Translate x y (Color (colA a c) (ring (max 0 d / 2) wt))

boxA :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture     -- 透明度 a、左上が (x, y) の長方形
boxA a c x y w h = Color (colA a c) (rect (x + w / 2) (y + h / 2) w h)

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

randn :: Rand Double                          -- 標準正規分布（ボックス–ミュラー法）
randn = do
  a <- rnd
  b <- rnd
  let !v = sqrt (-2 * log (1 - a)) * cos (2 * pi * b)
  pure v

-- ---- 直線のあてはめ（最小二乗法）とばらつき
data Fit = Fit { fa, fb :: !Double }          -- y ≒ fa + fb·x

fitLine :: [Double] -> [Double] -> Fit
fitLine xs ys = Fit (my - b * mx) b
  where
    (mx, my) = (meanOf xs, meanOf ys)
    (sxy, sxx) = foldl' (\(!p, !q) (x, y) -> let u = x - mx in (p + u * (y - my), q + u * u)) (0, 0) (zip xs ys)
    b = if sxx > 0 then sxy / sxx else 0

intHash :: [Double] -> Word32                 -- 値を 1e-6 に丸めた整数の列のハッシュ（FNV-1a 32 ビット）。同じ中身なら同じ数
intHash = foldl' one 0x811c9dc5
  where one h v = let q = fromIntegral (jsRound (v * 1e6)) :: Word32
                  in foldl' (\g k -> (g `xor` ((q `shiftR` (8 * k)) .&. 255)) * 16777619) h [0 .. 3]

shuffleR :: Int -> Rand [Int]                 -- 0〜n−1 をでたらめな順に（後ろから入れかえる方法）
shuffleR n = shuffleL [0 .. n - 1]

shuffleL :: [a] -> Rand [a]                   -- リストをでたらめな順に（後ろから入れかえる方法）
shuffleL xs = fmap (\m -> [ v | i <- [0 .. n - 1], Just v <- [IM.lookup i m] ]) (go (n - 1) (IM.fromList (ixs xs)))
  where
    n = length xs
    go i m = if i <= 0 then pure m else do
      j <- rndInt (i + 1)
      go (i - 1) (case (IM.lookup i m, IM.lookup j m) of { (Just a, Just b) -> IM.insert i b (IM.insert j a m); _ -> m })

legend :: Float -> Float -> [(RGB, String)] -> Picture    -- 線の色と名前
legend x y items = Pictures [ Pictures [seg 255 3 c x yy (x + 18) yy, say s (x + 26) (yy + 5) ink 14 L] | (i, (c, s)) <- ixs items, let yy = y + 20 * i2f i ]

frameBox :: Float -> Float -> Float -> Float -> String -> Picture  -- 画面の窓（上に題名の帯）
frameBox x y w h title = Pictures (
  [ roundA 22 ink 10 (x + 3) (y + 5) w h, rectSF 1.6 ink panelc 10 x y w h
  , Color (col mizu) (Polygon ([ p | p@(_, py) <- roundPts 9 (x + 1) (y + 1) (w - 2) 50, py < y + 20 ] ++ [(x + w - 1, y + 26), (x + 1, y + 26)])) ]
  ++ [ dotA 210 shiro (x + 15 + 14 * k) (y + 13.5) 8 | k <- [0 .. 2] ] ++ [ sayFit title (x + 62) (y + 19) ink 14 L (w - 76) ])

-- ---- グラフの道具：左上 (gx, gy)、幅 gw、高さ gh、x の範囲 gx0〜gx1、y の範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX, gY :: G -> Double -> Float
gX g v = gx g + d2f (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g
gY g v = gy g + gh g - d2f (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture   -- 枠、目盛り、横と縦の名前
plotAxes g xl yl xt yt = Pictures (
  [ panelR 6 (gx g) (gy g) (gw g) (gh g) ]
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
drawSelfTest env = say (selfTestLine selfTest) (envW env - 24) (envH env - 14) (if all snd selfTest then okc else badc) 14 R
