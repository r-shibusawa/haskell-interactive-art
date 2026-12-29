-- ============================================
-- 01 デザインの部品表 ─ 形・高さ・色・光・明るさ・台。それぞれは 2〜4 種類しかないのに、組み合わせはかけ算でふえて 648 通りになる。
-- 1 個のデザインは、6 けたの番号で書ける（けたごとに何進法かがちがう数）。だから 0〜647 の通し番号と、部品の組が、ぴったり 1 対 1 に対応する。
-- 全部は作れないし、全部は見せられない。だから、少ない試作で調べる方法（02）や、見せるものを選ぶ方法（11）がいる。
-- 1〜6 その項目を「使う／1 種類に決める」　← → 1 つずつ見る　クリック ランプをえらぶ　A 自動　R 最初から　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST)
import Data.Bits (testBit)
import Data.List (foldl', intercalate, sort)
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

secLook, daysMake :: Double                   -- ★ 1 個を見て答える時間 [秒]、1 個を試作する日数
secLook = 10
daysMake = 3

type Used = [Bool]                            -- 項目ごとに、使う（True）か 1 種類に決める（False）か

countOf :: Used -> Int                        -- かけ算だけで数える
countOf use = product (zipWith (\u n -> if u then n else 1) use sizes)

-- 使う項目だけを動かして、全部の組み合わせを並べる（使わない項目は 0 番に決める）
listOf :: Used -> [[Int]]
listOf use = sequence (zipWith (\u n -> if u then [0 .. n - 1] else [0]) use sizes)

nextDoors :: [Int] -> [[Int]]                 -- 1 か所だけちがう「となり」のデザイン
nextDoors d = [ take k d ++ [j] ++ drop (k + 1) d | (k, (v, n)) <- zip [0 ..] (zip d sizes), j <- [0 .. n - 1], j /= v ]

spanText :: Double -> String
spanText sec | sec < 3600 = fmtN (sec / 60) 1 ++ " min"
             | sec < 86400 = fmtN (sec / 3600) 1 ++ " hours"
             | otherwise = fmtN (sec / 86400) 0 ++ " days"

data World = World { wUsed :: !Used, wList :: !(V.Vector Int), wNow, wTurn :: !Int, wClock :: !Double, wAuto :: !Bool }   -- wList は通し番号の列

start1 :: World
start1 = relist (World (map (const True) sizes) V.empty 0 0 0 True)

relist :: World -> World
relist w = w { wList = V.fromList (map idxOf (listOf (wUsed w))), wNow = 0 }

flipAt :: Int -> Used -> Used
flipAt k = zipWith (\i u -> if i == k then not u else u) [0 ..]

main :: IO ()
main = runSketch (sketch "110-01 Table of parts" start1)
  { skBack  = col walnutC
  , skStart = \_ -> printSelfTest selfTest >> pure start1
  , skStep  = \_ dt w -> pure (step (secs dt) w)
  , skDraw  = draw
  , skEvent = event }

step :: Double -> World -> World
step dt w0
  | not (wAuto w && wClock w > 0.9) = w
  | turn `mod` 7 == 0 = relist v { wUsed = flipAt ((5 + 5 * (turn `div` 7)) `mod` 6) (wUsed w) }
  | otherwise = v
  where w = w0 { wClock = wClock w0 + dt }
        turn = wTurn w + 1
        v = w { wClock = 0, wTurn = turn, wNow = (wNow w + 37) `mod` max 1 (V.length (wList w)) }

nowId :: World -> Int
nowId w = fromMaybe 0 (wList w V.!? wNow w)

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "The table of parts: combinations grow by multiplication"
      ("1-6: use / fix an attribute   left/right: one by one   click: pick a lamp   A: auto " ++ onOff (wAuto w) ++ "   R: restart   S: save")
  , drawParts w 32 104 330 (envH env - 150)
  , drawWall env w
  , drawBig w (envW env - 312) 104 280 (envH env - 150)
  , footNote env ("Assumed: " ++ fmtN daysMake 0 ++ " days to make one prototype, " ++ fmtN secLook 0 ++ " seconds to look and answer")
  , drawSelfTest env selfTest ]

drawParts :: World -> Float -> Float -> Float -> Float -> Picture
drawParts w x y wd h = Pictures
  [ Pictures [ Pictures (boardBox x (yy k) wd (hh - 8)
                 : txt 16 (if u then inkC else dimC) (x + 14) (yy k + 24) (show (k + 1) ++ "  " ++ nm)
                 : txtR (if u then 18 else 14) (if u then glowC else dimC) (x + wd - 14) (yy k + 25) (if u then "x " ++ show (length lv) else "fixed")
                 : concat [ [txt 14 (if on then brassC else if u then dimC else rimC) cx (yy k + hh - 24) t, if on then barH cx (yy k + hh - 18) 58 2 brassC else Blank]
                          | (j, t) <- zip [0 ..] lv, let { cx = x + 14 + i2f j * (wd - 24) / 4; on = at' d k 0 == j } ])
             | (k, ((nm, lv), u)) <- zip [0 :: Int ..] (zip attrs (wUsed w)) ]
  , txt 14 inkC x yb (intercalate " x " (zipWith (\u s -> if u then show s else "1") (wUsed w) sizes) ++ " =")
  , txtR 24 glowC (x + wd) (yb + 6) (show n)
  , line2 40 "make all of them" (if days < 365 then fmtN days 0 ++ " days" else fmtN (days / 365) 1 ++ " years")
  , line2 66 "show all to one person" (spanText (i2d n * secLook))
  , line2 92 "compare all the pairs" (spanText (i2d (n * (n - 1)) / 2 * secLook)) ]
  where
    hh = (h - 128) / 6
    yy k = y + i2f k * hh
    d = desOf (nowId w)
    n = countOf (wUsed w)
    days = i2d n * daysMake
    yb = y + 6 * hh + 22
    line2 dy a b = Pictures [txt 14 dimC x (yb + dy) a, txtR 16 inkC (x + wd) (yb + dy) b]

data Geo = Geo { oX, oY, oW, oH, oCw, oCh :: !Float, oNc :: !Int }    -- 壁の場所と、1 個分の幅・高さ、横にならぶ数

wallGeo :: Env -> World -> Geo
wallGeo env w = Geo x y wd h cs (cs * 1.22) (floor (wd / cs))
  where
    (x, y, wd, h) = (386, 104, envW env - 722, envH env - 150)
    n = V.length (wList w)
    nc = max 1 (ceiling (sqrt (i2f n * wd / h * 1.25))) :: Int
    nr = (n + nc - 1) `div` nc
    cs = shrink (minimum [wd / i2f nc, h / i2f (max 1 nr), 150])
    shrink c | c > 8 && i2f (ceiling (i2f n / i2f (max 1 (floor (wd / c) :: Int)) :: Float) :: Int) * c * 1.22 > h = shrink (c - 0.5)
             | otherwise = c

originX :: Geo -> World -> Float
originX g w = oX g + (oW g - i2f (min (oNc g) (V.length (wList w))) * oCw g) / 2

lampTab :: V.Vector (V.Vector Picture)        -- 648 個のランプの絵（細かさ 0〜3 ごとに、1 度だけ作って使い回す）
lampTab = V.generate 4 (\q -> V.generate nDes (paintLamp q id . lampOfD . desOf))

drawWall :: Env -> World -> Picture
drawWall env w = Pictures
  [ wallBack (oX g, oY g, oW g, oH g) Nothing (if oCw g < 40 then [] else [ put (lampOfD (desOf i)) (px k) (py k) s | (k, i) <- cells ])
  , Pictures [ Translate (px k) (py k) (Scale (s / 100) (s / 100) p) | (k, i) <- cells, Just p <- [tab V.!? i] ]
  , frameSel 2 glowC (ox + i2f (wNow w `mod` nc) * oCw g, oY g + i2f (wNow w `div` nc) * oCh g, oCw g, oCh g) ]
  where
    g = wallGeo env w
    ox = originX g w
    nc = max 1 (oNc g)
    s = oCw g * 1.02
    tab = fromMaybe V.empty (lampTab V.!? (if oCw g < 34 then 0 else if oCw g < 60 then 1 else if oCw g < 110 then 2 else 3))
    cells = zip [0 :: Int ..] (V.toList (wList w))
    px k = ox + (i2f (k `mod` nc) + 0.5) * oCw g
    py k = oY g + (i2f (k `div` nc) + 0.93) * oCh g

drawBig :: World -> Float -> Float -> Float -> Float -> Picture
drawBig w x y wd h = Pictures
  [ wallBox (x, y, wd, hh) (Just (y + hh - 62)) [put (lampOfD d) (x + wd / 2) (y + hh - 40) (min (wd * 0.95) (hh * 0.72))]
  , txt 16 glowC x (y + hh + 30) ("serial number " ++ show (idxOf d) ++ " / " ++ show (nDes - 1))
  , txt 14 inkC x (y + hh + 56) ("digits [" ++ unwords (map show d) ++ "]")
  , para x (y + hh + 80) wd dimC (desName d)
  , txt 14 dimC x (y + hh + 134) (show (length (nextDoors d)) ++ " differ in one part") ]
  where d = desOf (nowId w)
        hh = h - 150

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just (KC c) | c >= '1' && c <= '6' -> pure (relist w { wUsed = flipAt (fromEnum c - 49) (wUsed w), wAuto = False })
  Just KR -> pure w { wNow = (wNow w + 1) `mod` n, wAuto = False }
  Just KL -> pure w { wNow = (wNow w + n - 1) `mod` n, wAuto = False }
  Just (KC 'a') -> pure w { wAuto = not (wAuto w), wClock = 0 }
  Just (KC 'r') -> pure start1
  Just (KC 's') -> saveSvg "design_space" env (draw env w) >> pure w
  _ -> pure (maybe w hit (clickOf env ev))
  where
    n = max 1 (V.length (wList w))
    hit p@(mx, my)
      | inBox p (ox, oY g, i2f (oNc g) * oCw g, oH g) && i >= 0 && i < n = w { wNow = i, wAuto = False }
      | otherwise = w
      where g = wallGeo env w
            ox = originX g w
            i = floor ((my - oY g) / oCh g) * oNc g + floor ((mx - ox) / oCw g)

-- ---------- やってみよう ----------
-- 1. 1〜6 で項目を 1 つずつ「決める」にしよう。数がいちばん大きくへるのは、どの項目？
-- 2. もし 7 つめの項目（3 種類）を足したら、何通りになる？　2 個ずつくらべる時間は？
-- 3. いちばん左上のランプと、いちばん右下のランプは、何か所ちがう？
-- 4. ★ attrs（下の道具の中）に「かさの色」を 1 つ足すと、全体はいくつふえる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("組み合わせの数 = 種類の数のかけ算 = " ++ show nDes, length ls == nDes && nDes == 3 * 3 * 4 * 3 * 2 * 3 && countOf every == nDes)
  , ("並べたデザインに同じものはなく、0〜" ++ show (nDes - 1) ++ " がちょうど 1 回ずつ", sort ids == [0 .. nDes - 1])
  , ("通し番号 → 部品 → 通し番号で、もとにもどる", and [ idxOf (desOf i) == i && and (zipWith (\v n -> v >= 0 && v < n) (desOf i) sizes) | i <- [0 .. nDes - 1] ])
  , ("項目の使い方 64 通りのどれでも、数えた数とかけ算が合う", and [ length (listOf u) == countOf u | m <- [0 .. 63 :: Int], let u = [ testBit m k | k <- [0 .. 5] ] ])
  , ("となりの数 = Σ(種類の数 − 1) = 12、どれもちょうど 1 か所だけちがう", length q == 12 && all (\e -> length (filter id (zipWith (/=) e (desOf 100))) == 1) q)
  , ("ちがう部品の組は、かならずちがうランプの絵になる", Set.size (Set.fromList (map lampOfD ls)) == nDes) ]
  where
    every = map (const True) sizes
    ls = listOf every
    ids = map idxOf ls
    q = nextDoors (desOf 100)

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

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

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

onOff :: Bool -> String
onOff b = if b then "on" else "off"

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

-- 左クリックの位置（p5.js の mouseX, mouseY）
clickOf :: Env -> Event -> Maybe (Float, Float)
clickOf env ev = case ev of
  EventKey (MouseButton LeftButton) Down _ (mx, my) -> Just (mx + envW env / 2, envH env / 2 - my)
  _ -> Nothing

type Box = (Float, Float, Float, Float)       -- 左上 (x, y)、幅、高さ

inBox :: (Float, Float) -> Box -> Bool
inBox (px, py) (x, y, w, h) = px >= x && px < x + w && py >= y && py < y + h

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

lampFade :: RGB -> Double -> Lamp -> Float -> Float -> Float -> Picture   -- 濃さ al だけ、地の色 bg へうすめる
lampFade bg al p x y s = Translate x y (Scale (s / 100) (s / 100) (paintLamp (fineOf s) (\c -> mixCol bg c al) p))

data Put = Put { uLamp :: !Lamp, uX, uY, uS :: !Float, uAl :: !Double }   -- 壁の前に置くランプ 1 個（場所、大きさ、濃さ）

put :: Lamp -> Float -> Float -> Float -> Put
put p x y s = Put p x y s 1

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
attrs :: [(String, [String])]
attrs = [ ("shade", ["round", "flared", "drum"]), ("height", ["low", "middle", "tall"]), ("colour", ["cream", "celadon", "brick", "ink"])
        , ("light", ["warm", "between", "white"]), ("level", ["dim", "bright"]), ("stand", ["tripod", "brass", "stone"]) ]

sizes :: [Int]                                -- 項目ごとの種類の数
sizes = map (length . snd) attrs

nDes :: Int
nDes = product sizes

desOf :: Int -> [Int]                         -- 番号 0〜647 → 部品（けたごとに何進法かがちがう数）
desOf i0 = go i0 (reverse sizes) []
  where go i ns acc = case ns of
          (n : rest) -> go (i `div` n) rest (i `mod` n : acc)
          [] -> acc

idxOf :: [Int] -> Int
idxOf d = foldl' (\s (v, n) -> s * n + v) 0 (zip d sizes)

lampOfD :: [Int] -> Lamp
lampOfD d = Lamp wt wb bu 0.35 (pick 1 [0.62, 0.8, 1]) (at' shadeCols (at' d 2 0) walnutC) (pick 3 [1, 0.5, 0]) (pick 4 [0.42, 0.95]) (at' d 5 0)
  where
    (wt, wb, bu) = at' [(0.15, 0.31, 0.12), (0.11, 0.4, 0), (0.26, 0.26, 0)] (at' d 0 0) (0.2, 0.2, 0)
    pick k xs = at' xs (at' d k 0) 0.5

desName :: [Int] -> String
desName d = intercalate ", " [ at' (snd a) v "" | (a, v) <- zip attrs d ]

-- ---- 植えた答え：ことばごとの、部品の点数（この教材で決めた模型。人についての事実ではない）。項目ごとの合計は 0
barH :: Float -> Float -> Float -> Float -> RGB -> Picture   -- 横の棒（マイナスなら左へのびる）
barH x y w h c = Color (col c) (rectTL (if w < 0 then x + w else x) y (abs w) h)

frameSel :: Float -> RGB -> Box -> Picture    -- えらばれた枠
frameSel sw c (x, y, w, h) = Color (col c) (frameTL sw x y w h)
