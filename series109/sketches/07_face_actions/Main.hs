-- ============================================
-- 07 顔の部品を動かす ─ 眉・目・ほお・口の動きを、番号と強さで書きとめる。エクマンとフリーセンの FACS（1978）の考え方
-- FACS は「どこが、どれだけ動いたか」の記録のしかたで、「どんな気持ちか」の判定ではない。同じ記録に、いろいろな場面がありうる
-- 1〜8 部品をえらぶ　← → その強さ　スペース 強さを 0 と 1 で切りかえ　0 全部もどす　V 点と矢印　A 自動　R 最初から　S 保存
-- （番号は FACS の番号にならった。FACS の動きは 40 以上あり、ここでは 8 つだけを、とても簡単な線の動きにした）
-- ============================================
module Main (main) where

import Art hiding (Path, label)
import qualified Art as A
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', nub, sortBy, transpose)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Ord (comparing)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

demos :: [([Double], [String])]               -- ★ 自動デモ：(8 つの強さ（番号 1, 2, 4, 5, 6, 12, 15, 26 の順）, この動きが起こりうる場面)
demos =
  [ ([0, 0, 0, 0, 0, 0, 0, 0], ["day-dreaming", "concentrating", "just resting"])
  , ([0.9, 0.9, 0, 0.8, 0, 0, 0, 0.8], ["surprised", "calling someone far", "before eye drops"])
  , ([0, 0, 0, 0, 0.8, 0.9, 0, 0], ["happy", "a polite greeting", "bright light"])
  , ([0, 0, 0.9, 0, 0, 0, 0, 0], ["angry", "reading small print", "sun in the eyes"])
  , ([0.8, 0, 0.5, 0, 0, 0, 0.8, 0], ["sad", "thinking 'hmm'", "acting practice"])
  , ([0, 0, 0.7, 0, 0.7, 0.4, 0, 0.7], ["laughing loudly", "lifting a weight", "eating hot food"]) ]

data World = World { autoOn :: !Bool, au, aim :: [Double], sel :: !Int, arrows :: !Bool, tm :: !Double, demo :: !Int }    -- いまの強さと、目ざす強さ

main :: IO ()
main = runSketch (sketch "109-07 Moving parts of a face" startW)
  { skBack = col night
  , skStart = \_ -> printSelfTest selfTest >> pure startW
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = \env w -> view env (duskBg env : draw env w)
  , skEvent = event }

startW :: World
startW = World True (replicate 8 0) (fst (demoAt 1)) 0 True 0 1

demoAt :: Int -> ([Double], [String])
demoAt k = at' demos k (replicate 8 0, [])

level :: Double -> String                     -- 強さを A（かすか）〜E（最大）の 5 段に
level v = if v < 0.05 then "" else take 1 (drop (min 4 (floorI (v * 5))) "ABCDE")

codeOf :: [Double] -> String                  -- 記録：動いた部品の番号と強さ
codeOf a = if null o then "0 (no movement)" else joinWith " + " o
  where o = [ show (uNo u) ++ level v | (u, v) <- zip units a, not (null (level v)) ]

decode :: [(String, P2)] -> [Double]          -- 逆向き：点の場所だけから、8 つの強さを最小二乗で読みとる
decode p = lsFit [ [ f (ptAt (uMove u) k) | u <- units ] | (k, _) <- restPts, f <- [fst, snd] ] [ f (ptAt p k) - f r | (k, r) <- restPts, f <- [fst, snd] ]

step :: Double -> World -> World
step dt w0 = w { au = [ a + (b - a) * min 1 (dt * 5) | (a, b) <- zip (au w) (aim w) ] }
  where w | not (autoOn w0) = w0
          | tm w0 + dt > 5 = let k = (demo w0 + 1) `mod` length demos in w0 { tm = 0, demo = k, aim = fst (demoAt k) }
          | otherwise = w0 { tm = tm w0 + dt }

draw :: Env -> World -> [Picture]
draw env w =
  [ hudTitle env "Moving parts of a face: a record is not a verdict on feelings" "1-8 part   LEFT RIGHT strength   SPACE 0 or 1   0 reset all   V points and arrows   A auto   R restart   S save"
  , drawFace cx cy s (au w)
  , if arrows w then Pictures [ Pictures [ if sqrt ((bx - ax) ^ (2 :: Int) + (by - ay) ^ (2 :: Int)) > 3 then seg 2.5 coral ax ay bx by else Blank, dotA (if on then 255 else 170) (if on then coral else (90, 70, 130)) bx by (if on then 10 else 6) ]
      | m <- [-1, 1], (k, a) <- restPts, let { b = ptAt p k; (ax, ay) = scr m a; (bx, by) = scr m b; on = k `elem` map fst moving } ] else Blank
  , note ("record: " ++ codeOf (au w)) cx (envH env - 62) amberc 19 C, note "number = part, A to E = strength" cx (envH env - 38) dimc 14 C
  -- ---- 右：8 つのつまみ
  , note "part" x0 112 dimc 14 L, note "strength read back from the points" (x0 + wd) 112 dimc 14 R
  , Pictures [ Pictures
      [ boxR 225 7 (if on then mixCol panelc coral 0.3 else panelc) x0 y wd (rh - 5), note (show (i + 1) ++ ": No." ++ show (uNo u)) (x0 + 10) (y + rh * 0.6) c 14 L, note (uName u) (x0 + 90) (y + rh * 0.6) c 14 L
      , boxR 255 4 linec bx (y + rh * 0.36) bw 8, boxR 255 4 amberc bx (y + rh * 0.36) (max 1 (bw * d2f v)) 8, dot amberc (bx + bw * d2f v) (y + rh * 0.36 + 4) 13, note (fmtN b 2) (x0 + wd - 12) (y + rh * 0.6) skyc 14 R ]
      | (i, (u, v, b)) <- ixs (zip3 units (au w) (decode p)), let { y = 122 + i2f i * rh; on = i == sel w; c = if on then cream else dimc; bx = x0 + 300; bw = wd - 372 } ]
  -- ---- 右下：気持ちは決まらない
  , panelBox x0 y1 wd h1, note "Can this record tell the feeling?" (x0 + 18) (y1 + 30) cream 17 L, note "scenes where the same movement can happen:" (x0 + 18) (y1 + 56) dimc 14 L
  , Pictures [ Pictures [boxR 255 10 paperc bx (y1 + 70) bw 40, noteFit q (bx + bw / 2) (y1 + 96) plumc 14 C (bw - 8)] | (i, q) <- ixs why, let { bx = x0 + 18 + i2f i * (wd - 36) / 3; bw = (wd - 36) / 3 - 8 } ]
  , note "points -> numbers: can be computed (sky blue)" (x0 + 18) (y1 + 138) skyc 14 L
  , note "numbers -> feeling: not one answer." (x0 + 18) (y1 + 164) coral 14 L, note "It changes with the scene and the person" (x0 + 18) (y1 + 184) coral 14 L
  , if h1 > 225 then Pictures [note "'Face movements alone surely tell emotions'" (x0 + 18) (y1 + 214) dimc 14 L, note "lacks enough evidence (Barrett et al. 2019)" (x0 + 18) (y1 + 234) dimc 14 L] else Blank
  , autoBadge env (autoOn w), drawSelfTest env ]
  where
    (cx, cy) = (envW env * 0.29, 100 + (envH env - 210) * 0.47)
    s = min ((envH env - 210) * 0.43) (envW env * 0.2)
    p = facePts (au w)
    scr m (a, b) = (cx + m * d2f a * s, cy + d2f b * s)
    moving = concatMap uMove (take 1 (drop (sel w) units))
    x0 = envW env * 0.55
    wd = envW env - x0 - 40
    rh = min 38 (envH env * 0.5 / 8)
    y1 = 122 + 8 * rh + 14
    h1 = envH env - y1 - 40
    (best, why') = foldl' (\(e0, q0) (a, q) -> let e = sumOf [ (u - v) ^ (2 :: Int) | (u, v) <- zip a (aim w) ] in if e < e0 then (e, q) else (e0, q0)) (9, []) demos
    why = if best < 0.4 then why' else ["(think of one)", "(a second?)", "(a third?)"]

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Ch 's' -> saveSvg "face_actions" env (view env (duskBg env : draw env w)) >> pure w
  Ch 'a' -> pure w { autoOn = not (autoOn w) }
  Ch 'r' -> pure startW
  Ch c | c >= '1' && c <= '8' -> pure w { sel = fromEnum c - 49, autoOn = False }
  Ch '0' -> pure w { aim = replicate 8 0, autoOn = False }
  ArrL -> pure (set (\v -> max 0 (v - 0.1)))
  ArrR -> pure (set (\v -> min 1 (v + 0.1)))
  Spc -> pure (set (\v -> if v > 0.5 then 0 else 1))
  Ch 'v' -> pure w { arrows = not (arrows w) }
  _ -> pure w
  where set f = w { aim = modifyAt (sel w) f (aim w), autoOn = False }

-- ---------- やってみよう ----------
-- 1. 0 で全部もどしてから、6（口の端を引き上げる）だけを動かそう。5（ほおを上げる）も足すと、見え方はどう変わる？
-- 2. 3（眉を下げて寄せる）だけの顔。腹を立てている？　それとも、小さな字を読んでいる？
-- 3. となりの人に「記録」だけを伝えて、同じ顔を作ってもらおう。記録は正しく伝わる？
-- 4. ★ demos に自分の組み合わせと、ありうる場面を 3 つ足そう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("強さが全部 0 なら、どの点も動かない", facePts zero == restPts && take 1 (codeOf zero) == "0")
  , ("それぞれの部品は、自分の点だけを動かす", and [ if own then d >= 0.01 else d == 0 | (own, d) <- moves ] && length (filter ((> 0) . snd) moves) >= 12)
  , ("点の場所から、8 つの強さをぴったり読みもどせる（重なった動きもほどける）", let b = decode (facePts a) in length b == 8 && and (zipWith (\u v -> near u v 1e-9) b a))
  , ("強さを半分にすると、動きもちょうど半分", and [ near (g (ptAt h k) - g r) ((g (ptAt f k) - g r) / 2) 1e-12 | (k, r) <- restPts, g <- [fst, snd] ])
  , ("6 番目（12）は口の端を上へ、7 番目（15）は下へ。3 番目（4）は眉を下へ、1 番目（1）は上へ", yOf 5 "mc" < rest "mc" && yOf 6 "mc" > rest "mc" && yOf 2 "bi" > rest "bi" && yOf 0 "bi" < rest "bi")
  , ("強さの段：0.04 → なし、0.1 → A、0.5 → C、1 → E", map level [0.04, 0.1, 0.5, 1] == ["", "A", "C", "E"])
  , ("デモのどの記録にも、ありうる場面が 3 つある", length demos == 6 && all (\(x, q) -> length x == 8 && length (nub q) == 3) demos) ]
  where
    zero = replicate 8 0
    one i = facePts (modifyAt i (const 1) zero)
    moves = [ (any ((== k) . fst) (uMove u), sqrt ((x - a') ^ (2 :: Int) + (y - b') ^ (2 :: Int))) | (i, u) <- ixs units, (k, (a', b')) <- restPts, let (x, y) = ptAt (one i) k ]
    a = [0.3, 0.8, 0.5, 0.2, 0.9, 0.4, 0.7, 0.6]
    f = facePts a
    h = facePts (map (/ 2) a)
    yOf i k = snd (ptAt (one i) k)
    rest k = snd (ptAt restPts k)

-- ==================================================
-- ここから下は「感情の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（夕暮れと灯り：すみれ色の空、こはく・さんご・うすい空色）
type RGB = (Float, Float, Float)

night, dusk, cream, amberc, coral, skyc, lilac, okc, badc, dimc, panelc, linec, paperc, plumc :: RGB
night = (30, 24, 54)                          -- 背景の上
dusk = (74, 48, 92)                           -- 背景の下
cream = (250, 241, 228)                       -- 文字
amberc = (255, 192, 96)
coral = (255, 134, 116)
skyc = (150, 204, 242)
lilac = (190, 160, 232)
okc = (150, 224, 180)
badc = (255, 110, 110)
dimc = (196, 184, 210)
panelc = (44, 35, 72)
linec = (100, 86, 130)
paperc = (250, 244, 232)                      -- 紙の札と、その上の文字
plumc = (60, 40, 80)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColor (c1 r) (c1 g) (c1 b) (c1 a)
  where c1 v = if isNaN v then 0 else max 0 (min 1 (v / 255))

mixCol :: RGB -> RGB -> Double -> RGB         -- 2 つの色のあいだ
mixCol (a, b, c) (d, e, f) t = (m a d, m b e, m c f)
  where m p q = p + (q - p) * d2f (clampv t 0 1)

clampv :: Double -> Double -> Double -> Double   -- はさむ（NaN なら a に戻す）
clampv v a b = if isNaN v || v < a then a else if v > b then b else v

sumOf :: [Double] -> Double                   -- 左から順に足す
sumOf = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

d2f :: Double -> Float                        -- 描くときの Float（NaN と ∞ は 0）
d2f v = if isFin v then realToFrac v else 0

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

maxOf :: [Double] -> Double                   -- 最大（空なら 0）
maxOf xs = case xs of { [] -> 0; (y : ys) -> foldl' max y ys }

orderBy :: Ord b => (a -> b) -> [a] -> [a]    -- 小さい順（同じ値なら、もとの順）
orderBy f = sortBy (comparing f)

fmtN :: Double -> Int -> String               -- 小数 d 桁で書く（負の数の記号は −）
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "−" else "") ++ digits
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

clickOf :: Env -> Event -> Maybe (Float, Float)   -- 左ボタンを押した位置（p5.js の mouseX, mouseY）
clickOf env ev = case ev of
  EventKey (MouseButton LeftButton) Down _ (mx, my) -> Just (mx + envW env / 2, envH env / 2 - my)
  _ -> Nothing

dragOf :: Env -> Event -> Maybe (Float, Float)    -- 左ボタンを押した、または押したまま動かした位置
dragOf env ev = case ev of
  EventMotion (mx, my) | envDown env -> Just (mx + envW env / 2, envH env / 2 - my)
  _ -> clickOf env ev

frameDt :: Float -> Double                    -- 1 コマの時間 [秒]（長くても 0.05）
frameDt dt = realToFrac (max 0 (min 0.05 dt))

secs :: Env -> Double                         -- 起動してからの秒数
secs env = realToFrac (envTime env)

-- 夕暮れの空（たてのグラデーション）
duskBg :: Env -> Picture
duskBg env = if envW env == 1280 && envH env == 800 then dusk1280 else sky (envW env) (envH env)

dusk1280 :: Picture                           -- ふつうの大きさのときは 1 回だけ作って使いまわす
dusk1280 = sky 1280 800

sky :: Float -> Float -> Picture
sky w h = Pictures [ box (mixCol night dusk ((i2d i + 0.5) / 64)) 0 (i2f i * h / 64) w (h / 64 + 0.5) | i <- [0 .. 63 :: Int] ]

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
note :: String -> Float -> Float -> RGB -> Float -> Align -> Picture
note s x y c sz al = noteFit s x y c sz al 1e9

-- 幅が wMax をこえるときは、横に縮めて書く
noteFit :: String -> Float -> Float -> RGB -> Float -> Align -> Float -> Picture
noteFit s x y c sz0 al wMax =
  let sz = max 14 sz0
      w0 = textW s sz
      k = if w0 > wMax then wMax / w0 else 1
      x' = case al of { L -> x; C -> x - w0 * k / 2; R -> x - w0 * k }
  in Translate x' y (Scale k (-1) (A.label 0 0 sz (col c) (asciiText s)))

-- 幅 w で折り返して書く（行の間隔 lead）
para :: [String] -> Float -> Float -> Float -> RGB -> Float -> Float -> Picture
para ss x y w c sz lead = Pictures [ note ln x (y + i2f i * lead) c sz L | (i, ln) <- ixs (concatMap (wrapText w (max 14 sz)) ss) ]

wrapText :: Float -> Float -> String -> [String]   -- 単語の切れ目で折り返す（空白 2 つは大きな切れ目）
wrapText w size s = go "" (words' s)
  where
    words' str = case break (== ' ') str of
      ("", "") -> []
      (wd, rest) -> let (sp, r) = span (== ' ') rest in (wd, sp) : words' r
    go cur [] = [ cur | not (null cur) ]
    go cur ((wd, sp) : ts)
      | null cur || textW (cur ++ wd) size <= w = go (cur ++ wd ++ sp) ts
      | otherwise = reverse (dropWhile (== ' ') (reverse cur)) : go (wd ++ sp) ts

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures
  [ box amberc 0 18 14 26
  , noteFit t 30 38 cream 22 L (envW env - 60)
  , para [s] 30 62 (envW env - 60) dimc 14 20 ]

boxA :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture     -- 透明度 a、左上が (x, y) の長方形
boxA a c x y w h = Color (colA a c) (rect (x + w / 2) (y + h / 2) w h)

box :: RGB -> Float -> Float -> Float -> Float -> Picture
box = boxA 255

frameBox :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture -- 太さ wt の枠
frameBox wt c x y w h = lineP wt c [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y - (if wt > 1 then wt / 2 else 0))]

cell :: RGB -> RGB -> Float -> Float -> Float -> Float -> Picture       -- 細い枠つきのます
cell edge c x y w h = Pictures [box c x y w h, frameBox 1 edge x y w h]

dot :: RGB -> Float -> Float -> Float -> Picture                        -- 直径 d の円
dot = dotA 255

dotA :: Float -> RGB -> Float -> Float -> Float -> Picture
dotA a c x y d = Translate x y (Color (colA a c) (disc (max 0 d / 2)))

ringAt :: Float -> RGB -> Float -> Float -> Float -> Picture            -- 直径 d、太さ wt の輪
ringAt wt c x y d = Translate x y (Color (col c) (ring (max 0 d / 2) wt))

lineP :: Float -> RGB -> [(Float, Float)] -> Picture                    -- 折れ線（太さ 1 以下は細い線）
lineP = linePA 255

linePA :: Float -> Float -> RGB -> [(Float, Float)] -> Picture
linePA a wt c pts = case pts of
  (_ : _ : _) -> Color (colA a c) (if wt <= 1.2 then Line pts else thickPath wt pts)
  _ -> Blank

seg :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture      -- 線分
seg wt c x1 y1 x2 y2 = lineP wt c [(x1, y1), (x2, y2)]

dashSeg :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture  -- 点線
dashSeg wt c x1 y1 x2 y2 =
  let l = sqrt ((x2 - x1) ^ (2 :: Int) + (y2 - y1) ^ (2 :: Int))
      p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)
  in if not (l > 0) then Blank else Pictures [ lineP wt c [p s, p (min l (s + 7))] | s <- takeWhile (< l) (iterate (+ 12) 0) ]

arrowSeg :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Float -> Picture   -- 矢印（透明度 a、太さ wt、先の大きさ hs）
arrowSeg a wt c x1 y1 x2 y2 hs =
  let l = sqrt ((x2 - x1) ^ (2 :: Int) + (y2 - y1) ^ (2 :: Int))
      (ux, uy) = ((x2 - x1) / l, (y2 - y1) / l)
  in if not (l > 0.5) then Blank else Pictures
       [ linePA a wt c [(x1, y1), (x2 - ux * hs * 0.8, y2 - uy * hs * 0.8)]
       , Color (colA a c) (Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)]) ]

hbar :: Float -> Float -> Float -> Float -> Double -> RGB -> Picture    -- 横の棒（0〜1）
hbar x y w h frac c = Pictures [boxR 255 (h / 2) linec x y w h, boxR 255 (h / 2) c x y (max 2 (w * d2f (clampv frac 0 1))) h]

mixv :: Double -> Double -> Double -> Double
mixv a b t = a + (b - a) * t

easeT :: Double -> Double                     -- なめらかに 0 → 1
easeT u = let t = clampv u 0 1 in t * t * (3 - 2 * t)

fmod1 :: Double -> Double                     -- 小数部分
fmod1 v = v - i2d (floorI v)

argMax :: [Double] -> Int                     -- いちばん大きいものの番号（同点なら小さい番号）
argMax xs = case ixs xs of { [] -> 0; (p : ps) -> fst (foldl' (\(i, a) (j, b) -> if b > a then (j, b) else (i, a)) p ps) }

minOf :: [Double] -> Double                   -- 最小（空なら 0）
minOf xs = case xs of { [] -> 0; (y : ys) -> foldl' min y ys }

polyA :: Float -> RGB -> [(Float, Float)] -> Picture                    -- へこみのない多角形
polyA a c pts = if length pts < 3 then Blank else Color (colA a c) (Polygon pts)

boxR :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture    -- 角の丸い長方形（透明度 a、丸みの半径 r0）
boxR a r0 c x y w h = if w <= 0 || h <= 0 then Blank else polyA a c (roundPts r0 x y w h)

roundPts :: Float -> Float -> Float -> Float -> Float -> [(Float, Float)]
roundPts r0 x y w h = [ (cx + r * cos t, cy + r * sin t) | (cx, cy, q) <- [(x + w - r, y + h - r, 0), (x + r, y + h - r, 1), (x + r, y + r, 2), (x + w - r, y + r, 3)], k <- [0 .. 4 :: Int], let t = (q + i2f k / 4) * pi / 2 ]
  where r = max 0 (minimum [r0, w / 2, h / 2])

panelBox :: Float -> Float -> Float -> Float -> Picture                 -- 枠つきの板
panelBox x y w h = Pictures [polyA 225 panelc ps, Color (col linec) (poly ps)]
  where ps = roundPts 10 x y w h

ellPts :: Float -> Float -> Float -> Float -> [(Float, Float)]          -- だ円（中心、幅、高さ）
ellPts x y w h = [ (x + w / 2 * cos t, y + h / 2 * sin t) | k <- [0 .. n - 1], let t = 2 * pi * i2f k / i2f n ]
  where n = max 10 (min 48 (round (sqrt (max w h) * 3.2))) :: Int

ell :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture
ell a c x y w h = polyA a c (ellPts x y w h)

-- ぼんやり光る円（中心の濃さ a は 0〜1、ふちで 0）。円を重ねて、中心からの距離に比例してうすくする
glowAt :: Float -> Float -> Float -> RGB -> Double -> Picture
glowAt x y r c a0
  | not (r > 0.5) || not (a0 > 0) = Blank
  | otherwise = Translate x y (Pictures [ Color (colA (255 * b) c) (disc q) | (q, b) <- glowRings r a0 ])

glowRings :: Float -> Double -> [(Float, Float)]    -- （半径, 1 枚の濃さ）を外から順に
glowRings r a0 = [ (r * (1 - i2f k / i2f n), 1 - (1 - al (k + 1)) / (1 - al k)) | k <- [0 .. n - 1] ]
  where
    a = min 0.96 (d2f a0)
    n = max 5 (min 22 (ceiling (6 + a * r / 4))) :: Int
    al k = a * i2f k / i2f n * (1 - 0.5 / i2f n)

moodCol :: Double -> RGB                      -- −1（空色）〜 +1（こはく色）。色の意味は、この教材の決めごと
moodCol v = if v >= 0 then mixCol (222, 210, 226) amberc v else mixCol (222, 210, 226) skyc (negate v)

autoBadge :: Env -> Bool -> Picture           -- 左下：自動デモ中かどうか
autoBadge env on = note (if on then "auto demo (A: stop)" else "manual (A: back to auto)") 30 (envH env - 12) (if on then amberc else dimc) 14 L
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

rndRange :: Double -> Double -> Rand Double
rndRange a b = fmap (\u -> a + (b - a) * u) rnd

replicateR :: Int -> Rand a -> Rand [a]       -- n 回くり返して結果を順に集める
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

-- ---- 連立一次方程式（部分ピボットつきの消去法）と最小二乗法
solveLin :: [[Double]] -> [Double] -> [Double]
solveLin a b = go 0 (V.fromList [ U.fromList (r ++ [v]) | (r, v) <- zip a b ])
  where
    n = length b
    go c m
      | c >= n = [ (m V.! i) U.! n / (m V.! i) U.! i | i <- [0 .. n - 1] ]
      | abs (row U.! c) < 1e-12 = replicate n 0
      | otherwise = go (c + 1) (V.imap (\r u -> if r == c then u else let f = u U.! c / row U.! c in U.zipWith (\x y -> x - f * y) u row) m1)
      where p = foldl' (\q r -> if abs ((m V.! r) U.! c) > abs ((m V.! q) U.! c) then r else q) c [c + 1 .. n - 1]
            m1 = m V.// [(c, m V.! p), (p, m V.! c)]
            row = m1 V.! c

lsFit :: [[Double]] -> [Double] -> [Double]   -- X·w ≒ y の w（正規方程式）
lsFit x y = solveLin [ [ sumOf (zipWith (*) a b) | b <- cs ] | a <- cs ] [ sumOf (zipWith (*) a y) | a <- cs ]
  where cs = transpose x
-- ---- 顔の部品（スケッチ 07・08 で共通）。番号は FACS の番号にならい、8 つだけを、とても簡単にしたもの
type P2 = (Double, Double)

data Unit = Unit { uNo :: !Int, uName :: String, uMove :: [(String, P2)] }    -- 番号、動き、動かす点と向き（右半分。左は鏡うつし）

units :: [Unit]                               -- 顔の座標は、半幅がおよそ 1（y は下向き）
units =
  [ Unit 1 "inner brow up" [("bi", (0, -0.17)), ("bm", (0, -0.06))]                              -- 眉の内がわを上げる
  , Unit 2 "outer brow up" [("bo", (0, -0.16)), ("bm", (0, -0.07))]                              -- 眉の外がわを上げる
  , Unit 4 "brows down, together" [("bi", (-0.08, 0.12)), ("bm", (-0.05, 0.1)), ("bo", (-0.01, 0.05))]    -- 眉を下げて寄せる
  , Unit 5 "upper lid up" [("ut", (0, -0.09))]                                                   -- 上まぶたを上げる
  , Unit 6 "cheeks up" [("ck", (0.01, -0.12)), ("lt", (0, -0.06))]                               -- ほおを上げる
  , Unit 12 "mouth corners up" [("mc", (0.13, -0.15))]                                           -- 口の端を引き上げる
  , Unit 15 "mouth corners down" [("mc", (0.01, 0.13))]                                          -- 口の端を下げる
  , Unit 26 "jaw down, mouth open" [("ml", (0, 0.3)), ("ch", (0, 0.2))] ]                        -- あごを下げて口を開く

restPts :: [(String, P2)]                     -- 何も動かしていないときの点。bi/bm/bo 眉、ut/lt まぶた、ck ほお、mc 口の端、mu/ml くちびる、ch あご
restPts = [("bi", (0.16, -0.42)), ("bm", (0.38, -0.5)), ("bo", (0.6, -0.42)), ("ut", (0.37, -0.29)), ("lt", (0.37, -0.11)), ("ck", (0.55, 0.12)), ("mc", (0.27, 0.42)), ("mu", (0, 0.4)), ("ml", (0, 0.45)), ("ch", (0, 0.95))]

ptAt :: [(String, P2)] -> String -> P2
ptAt ps k = fromMaybe (0, 0) (lookup k ps)

facePts :: [Double] -> [(String, P2)]         -- 8 つの強さ（0〜1）→ 点の場所。動きは足し算
facePts au = [ (k, foldl' (\(x, y) (u, a) -> let (dx, dy) = ptAt (uMove u) k in (x + dx * a, y + dy * a)) p (zip units au)) | (k, p) <- restPts ]

drawFace :: Float -> Float -> Float -> [Double] -> Picture    -- 線だけの簡単な顔（s は半幅の画素数）
drawFace cx cy s au = Pictures
  [ glowAt cx cy (s * 1.7) c 0.22, polyA 255 c [ (xx (0.86 * cos a * (if q > 0 then 1 - 0.16 * q * q else 1)), yy (if q > 0 then q * chin else q * 0.95)) | i <- [0 .. 59 :: Int], let { a = i2d i / 60 * 2 * pi; q = sin a } ]
  , Pictures (map side [-1, 1])
  , Pictures [ polyA 255 (120, 44, 70) [(xx (ex * a), yy (arcY a up)), (xx (ex * b), yy (arcY b up)), (xx (ex * b), yy (arcY b lo)), (xx (ex * a), yy (arcY a lo))] | (a, b) <- zip mt (drop 1 mt) ]
  , curve (s * 0.03) ink [ (xx (ex * t), yy (arcY t up)) | t <- mt ], curve (s * 0.03) ink [ (xx (ex * t), yy (arcY t lo)) | t <- mt ]
  , seg (s * 0.02) (mixCol c ink 0.4) (xx (-0.03)) (yy 0.12) (xx 0.05) (yy 0.15) ]
  where
    p = ptAt (facePts au)
    c = (236, 214, 226)
    ink = (58, 40, 74)
    xx v = cx + d2f v * s
    yy v = cy + d2f v * s
    chin = snd (p "ch")
    -- 口：端が上がると、まん中は相対的に下がる
    (ex, ey) = p "mc"
    mt = [ i2d i / 8 - 1 | i <- [0 .. 16 :: Int] ]
    arcY t y = ey + (y - ey) * (1 - t * t)
    up = snd (p "mu") + (ey - 0.42) * (-0.35)
    lo = snd (p "ml") + (ey - 0.42) * (-0.35)
    curve wt k pts = Pictures (lineP wt k pts : [ dot k x y wt | (x, y) <- pts ])
    side m = Pictures
      [ ell (d2f (60 + 90 * at' au 4 0)) (255, 150, 140) (xx (m * fst (p "ck"))) (yy (snd (p "ck"))) (s * 0.3) (s * 0.17)
      , polyA 255 (255, 252, 246) lid, curve (s * 0.02) ink (lid ++ take 1 lid)
      , dot ink (xx mx) (yy ((top + bot) / 2)) (d2f (2 * min 0.075 ((bot - top) / 2)) * s)
      , curve (s * 0.05) ink [ (xx (m * q fst t), yy (q snd t)) | i <- [0 .. 12 :: Int], let t = i2d i / 12 ] ]
      where
        mx = m * fst (p "ut")
        (top, bot) = (snd (p "ut"), snd (p "lt"))
        lidAt e t = (xx (mx + 0.17 * t), yy (-0.2 + (e + 0.2) * (1 - t * t)))            -- 目：上まぶたと下まぶたの間
        lid = [ lidAt top (i2d i / 7 - 1) | i <- [0 .. 14 :: Int] ] ++ [ lidAt bot (i2d i / 7 - 1) | i <- [13, 12 .. 1 :: Int] ]
        q f t = f (p "bi") * (1 - t) * (1 - 2 * t) + f (p "bm") * 4 * t * (1 - t) + f (p "bo") * t * (2 * t - 1)    -- 眉：3 点を通る 2 次曲線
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
selfTestLine rs = "Self-test " ++ (if all snd rs then "OK " else "FAIL ") ++ show (length (filter snd rs)) ++ " / " ++ show (length rs)

drawSelfTest :: Env -> Picture                -- 右下に小さく
drawSelfTest env = note (selfTestLine selfTest) (envW env - 24) (envH env - 12) (if all snd selfTest then okc else badc) 14 R
