-- ============================================
-- 00 感情の輪 ─ 気持ちのことばを「快・不快」（よこ）と「覚醒 = 起きぐあい」（たて）の平面に置く
-- 近い角度のことばほど似ていて、向かい合うことばは反対。ラッセルが 1980 年に出した「円環モデル」の考え方
-- 右：合成の評価者に「2 つのことばは、どれくらい違う？」だけを聞き、その答えだけから地図を作り直す（多次元尺度構成法）
-- マウスを押す 灯りを置く　← → 輪の上を動かす　↑↓ 評価のばらつき　N 別の評価者　A 自動　R 最初から　S 画像を保存
-- （ことばの角度は、この教材で決めたおおよその値。言語・人・調べ方によって場所は変わる）
-- ============================================
module Main (main) where

import Art hiding (Path, label)
import qualified Art as A
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl', sortBy)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Ord (comparing)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

wordsW :: [(String, String, Double)]          -- ★ (ことば, 英語の意味, 角度（右が 0°、上が 90°）)。向かい合う 7 組
wordsW =
  [ ("ureshii", "happy", 10), ("wakuwaku", "excited", 35), ("hashagu", "playful", 60), ("bikkuri", "surprised", 85), ("kinchou", "tense", 110), ("kowai", "scared", 130), ("iraira", "irritated", 155)
  , ("kanashii", "sad", 190), ("shonbori", "gloomy", 215), ("taikutsu", "bored", 240), ("nemui", "sleepy", 265), ("yuttari", "leisurely", 290), ("hotto suru", "relieved", 310), ("odayaka", "calm", 335) ]

raters :: Int                                 -- ★ 合成の評価者の人数
raters = 30

type P2 = (Double, Double)

data World = World { autoOn :: !Bool, ang, rad, spreadSd :: !Double, seed :: !Int, tm :: !Double, made :: Made }

data Made = Made { mPts :: [P2], mErr :: !Double, mVals :: [Double] }    -- 作り直した場所、ずれ、固有値

main :: IO ()
main = runSketch (sketch "109-00 Emotion circle" startW)
  { skBack = col night
  , skStart = \_ -> printSelfTest selfTest >> pure startW
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = \env w -> view env (duskBg env : draw env w)
  , skEvent = event }

startW :: World
startW = remap' (World True 20 0.85 0.4 1 0 (Made [] 0 []))

remap' :: World -> World                      -- 評価を集めて、地図を作り直す
remap' w = w { made = Made p e vs }
  where (ps, vs) = mds (panel (spreadSd w) (seed w))
        (p, e) = align ps truth

angleOf :: Int -> Double
angleOf i = case drop i wordsW of { ((_, _, a) : _) -> a; _ -> 0 }

xyOf :: Double -> Double -> P2
xyOf deg r = let a = deg * pi / 180 in (r * cos a, r * sin a)

nearest :: P2 -> [(Int, Double)]              -- 灯りの場所に近い順のことばの番号（近さ = 向きの近さ cos）
nearest (x, y) = orderBy (negate . snd) [ (i, if r < 1e-6 then 0 else (px * x + py * y) / r) | i <- [0 .. length wordsW - 1], let (px, py) = xyOf (angleOf i) 1 ]
  where r = sqrt (x * x + y * y)

panel :: Double -> Int -> [[Double]]          -- 合成の評価：本当の違い（平面での距離）+ ばらつき を人数分平均する
panel sd s = [ [ if i == j then 0 else fromMaybe 0 (lookup (min i j, max i j) ds) | j <- [0 .. n - 1] ] | i <- [0 .. n - 1] ]
  where
    n = length wordsW
    prs = [ (i, j) | i <- [0 .. n - 1], j <- [i + 1 .. n - 1] ]
    ds = zip prs (withSeed (s * 977 + 5) (mapM one prs))
    one (i, j) = do
      let { (a, b) = xyOf (angleOf i) 1; (c, d) = xyOf (angleOf j) 1; t = sqrt ((a - c) ^ (2 :: Int) + (b - d) ^ (2 :: Int)) }
      vs <- replicateR raters (fmap (\z -> clampv (t + sd * z) 0 3) randn)
      pure (sumOf vs / i2d raters)

mds :: [[Double]] -> ([P2], [Double])         -- 古典的多次元尺度構成法：B = −½ J D² J の大きい固有値 2 つ
mds d = (zip (axis 0) (axis 1), map fst e)
  where
    q = map (map (^ (2 :: Int))) d
    rm = map meanOf q
    gm = meanOf rm
    e = eigSym [ [ -0.5 * (v - a - b + gm) | (v, b) <- zip r rm ] | (r, a) <- zip q rm ]
    axis k = case drop k e of { ((v, vec) : _) -> map (* sqrt (max 0 v)) vec; _ -> [] }

align :: [P2] -> [P2] -> ([P2], Double)       -- 地図は回転と裏返しが決まらない → 本当の場所にいちばん合うように回す（大きさは変えない）
align p t = if snd b < snd a then b else a
  where
    (a, b) = (try' 1, try' (-1))
    try' m = (o, sqrt (meanOf [ (u - x) ^ (2 :: Int) + (v - y) ^ (2 :: Int) | ((u, v), (x, y)) <- zip o t ]))
      where
        c1 = sumOf [ u * x + v * m * y | ((u, v), (x, y)) <- zip p t ]
        c2 = sumOf [ u * y - v * m * x | ((u, v), (x, y)) <- zip p t ]
        h = atan2 c2 c1
        o = [ (u * cos h - v * m * sin h, u * sin h + v * m * cos h) | (u, v) <- p ]

truth :: [P2]                                 -- 植えた場所（平均を 0 に）
truth = [ (x - mx, y - my) | (x, y) <- p ]
  where p = [ xyOf a 1 | (_, _, a) <- wordsW ]
        (mx, my) = (meanOf (map fst p), meanOf (map snd p))

step :: Double -> World -> World
step dt w | autoOn w = let t = tm w + dt in w { tm = t, ang = 20 + t * 14, rad = 0.78 + 0.14 * sin (t * 0.7) }
          | otherwise = w

geo :: Env -> (Float, Float, Float)           -- 輪の中心と半径
geo env = (120 + r, 138 + r, r)
  where r = min ((envH env - 260) / 2) (envW env * 0.21)

draw :: Env -> World -> [Picture]
draw env w =
  [ hudTitle env "The circle of emotion words: pleasant or not, awake or not"
      ("press the mouse: put the lamp   LEFT RIGHT along the circle   UP DOWN spread of the ratings " ++ fmtN (spreadSd w) 1 ++ "   N other raters   A auto   R restart   S save")
  -- ---- 左：ことばの輪。右ほどこはく色、上ほど明るい
  , Pictures [ glowAt (cx + d2f px * r) (cy - d2f py * r) (r * 0.5) (moodCol (px * 1.2)) (0.05 + 0.07 * (py + 0.72)) | i <- [0 .. 35 :: Int], let (px, py) = xyOf (i2d i * 10) 0.72 ]
  , ringAt 1 linec cx cy (2 * r), seg 1 linec (cx - r) cy (cx + r) cy, seg 1 linec cx (cy - r) cx (cy + r)
  , note "AROUSAL HIGH (wide awake)" cx (cy - r + 40) dimc 14 C, note "AROUSAL LOW (drowsy, quiet)" cx (cy + r - 30) dimc 14 C
  , note "unpleasant" (cx - r + 16) (cy - 8) skyc 15 L, note "pleasant" (cx + r - 12) (cy - 8) amberc 15 R
  , Pictures [ wordAt i nm en (xyOf a 1) | (i, (nm, en, a)) <- ixs wordsW ]
  , linePA 70 2 cream [(cx, cy), (lx, ly)], lampCritter lx ly (r * 0.26) x y (secs env)
  , note ("near words: " ++ joinWith ", " (map nameOf (take 2 nb)) ++ "     farthest: " ++ joinWith "" (map nameOf (drop (length nb - 1) nb))) 40 (envH env - 40) cream 16 L
  -- ---- 右：違いの評価だけから作り直した地図
  , panelBox gx' 100 gwd (envH env - 150), note "Map made only from the answers" (gx' + 20) 126 cream 15 L, note "(question: how different are the 2 words?)" (gx' + 20) 146 dimc 14 L
  , ringAt 1 linec mx my (2 * r2)
  , Pictures [ Pictures [ringAt 1 dimc bx by 11, seg 1 dimc ax ay bx by, dot (moodCol tx) ax ay 9, note nm (ax + d2f qx * 13) (ay - d2f qy * 15 + 5) cream 14 (side 0.3 qx)]
             | ((nm, _, a), (px, py), (tx, ty)) <- zip3 wordsW (mPts (made w)) truth
             , let { (qx, qy) = xyOf a 1; (ax, ay) = (mx + d2f px * r2, my - d2f py * r2); (bx, by) = (mx + d2f tx * r2, my - d2f ty * r2) } ]
  , dot dimc (gx' + 26) (ey - 5) 9, note "recovered" (gx' + 38) ey dimc 14 L, ringAt 1 dimc (gx' + 140) (ey - 5) 11, note "planted" (gx' + 152) ey dimc 14 L, note ("mean error " ++ fmtN (mErr (made w)) 2 ++ " (radius = 1)") (gx' + 20) (ey + 22) dimc 14 L
  , note "eigenvalues (2 large: a plane is enough)" (gx' + 20) (ey + 44) dimc 14 L
  , Pictures [ boxR 255 3 (if i < 2 then amberc else lilac) (gx' + 24 + i2f i * 34) (ey + 100 - h) 22 h | (i, v) <- ixs (take 8 (mVals (made w))), let h = max 1.5 (46 * d2f (clampv (v / v0) 0 1)) ]
  , note ("synthetic ratings (" ++ show raters ++ " raters)") (gx' + 20) (ey + 122) dimc 14 L
  , autoBadge env (autoOn w), drawSelfTest env ]
  where
    (cx, cy, r) = geo env
    (x, y) = xyOf (ang w) (rad w)
    (lx, ly) = (cx + d2f x * r, cy - d2f y * r)
    nb = map fst (nearest (x, y))
    nameOf i = case drop i wordsW of { ((nm, en, _) : _) -> nm ++ " (" ++ en ++ ")"; _ -> "" }
    side :: Double -> Double -> Align
    side e q = if q > e then L else if q < -e then R else C
    wordAt _ nm en (px, py) =
      let c = max 0 ((px * x + py * y) / max 1e-6 (sqrt (x * x + y * y)))
          k = c ^ (6 :: Int)
          (wx, wy) = (cx + d2f px * r * 0.99, cy - d2f py * r)
          (tx, ty) = (wx + d2f px * 20, wy - d2f py * 24)
      in Pictures [ glowAt wx wy 60 (moodCol px) (0.5 * k), dot (moodCol px) wx wy (9 + 7 * d2f k)
                  , note nm tx ty (mixCol dimc cream k) (15 + 5 * d2f k) (side 0.25 px), note en tx (ty + 17) dimc 14 (side 0.25 px) ]
    gx' = cx + r + 140
    gwd = envW env - gx' - 40
    r2 = min (gwd * 0.31) ((envH env - 350) / 2)
    (mx, my) = (gx' + gwd / 2, 172 + r2 * 1.12)
    ey = my + r2 + 58
    v0 = max 1e-9 (at' (mVals (made w)) 0 1)

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Ch 's' -> saveSvg "circumplex" env (view env (duskBg env : draw env w)) >> pure w
  Ch 'a' -> pure w { autoOn = not (autoOn w) }
  Ch 'r' -> pure startW
  ArrL -> pure w { ang = ang w + 5, autoOn = False }
  ArrR -> pure w { ang = ang w - 5, autoOn = False }
  ArrU -> pure (remap' w { spreadSd = min 3 (spreadSd w + 0.2) })
  ArrD -> pure (remap' w { spreadSd = max 0 (spreadSd w - 0.2) })
  Ch 'n' -> pure (remap' w { seed = seed w + 1 })
  _ | Just (px, py) <- dragOf env ev
    , let { (cx, cy, r) = geo env; x = realToFrac ((px - cx) / r); y = realToFrac ((cy - py) / r); q = sqrt (x * x + y * y) :: Double }
    , q <= 1.25 -> pure w { ang = atan2 y x * 180 / pi, rad = clampv q 0.05 1, autoOn = False }
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 灯りを「kinchou（きんちょう）」と「wakuwaku（わくわく）」の間に置こう。快・不快の軸で反対でも、共通しているのは何？
-- 2. ↑ でばらつきを大きくすると、地図はどう崩れる？　輪のかたちは、いつまで残る？
-- 3. ★ wordsW に自分のことばを足そう（反対のことばも 180° 向かいに）。置き場所は、となりの人と同じ？
-- 4. 「なつかしい」は輪のどこに置く？　1 か所に決まらないことばがあれば、02 へ

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("ことばは 7 組で、どの組も平面の反対側にある", n == 14 && and [ near (a + c) 0 1e-9 && near (b + d) 0 1e-9 | i <- [0 .. 6], let { (a, b) = xyOf (angleOf i) 1; (c, d) = xyOf (angleOf (i + 7)) 1 } ])
  , ("平面の座標から測り直した角度が、表の角度と同じ", and [ near (if q < 0 then q + 360 else q) a 1e-6 | (_, _, a) <- wordsW, let { (x, y) = xyOf a 0.7; q = atan2 y x * 180 / pi } ])
  , ("ことばの真上に置くと、いちばん近いのはそのことば、いちばん遠いのは反対のことば", and [ take 1 q == [i] && drop (n - 1) q == [(i + 7) `mod` n] | i <- [0 .. n - 1], let q = map fst (nearest (xyOf (angleOf i) 0.8)) ])
  , ("ばらつき 0 なら、違いの表だけから地図がぴったりもどる（回転と裏返しをのぞく）", errOf 0 < 1e-6)
  , ("固有値は 2 つだけが大きく、残りは 0（平面で足りる）", at' v0 1 0 > 1 && abs (at' v0 2 1) < 1e-6)
  , ("ばらつき 0.4・30 人でも、ずれは輪の半径の 1/5 より小さい", e1 > 1e-4 && e1 < 0.2)
  , ("ばらつきが大きいほど、地図は崩れる", errOf 3 > 2 * e1)
  , ("同じ種なら、同じ評価", intHash (panel 0.4 3) == intHash (panel 0.4 3) && intHash (panel 0.4 3) /= intHash (panel 0.4 4)) ]
  where
    n = length wordsW
    errOf sd = snd (align (fst (mds (panel sd 1))) truth)
    v0 = snd (mds (panel 0 1))
    e1 = errOf 0.4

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
-- ---- 灯りの生きもの（ちょうちんのような体。顔の表情ではなく、灯りの色・明るさ・体ののびで気分を表す：この教材の決めごと）
lampCritter :: Float -> Float -> Float -> Double -> Double -> Double -> Picture    -- s 大きさ、v 快・不快、a 覚醒（−1〜1）、t 時刻
lampCritter x y s v a t = lampCol x y s a t (moodCol (clampv v (-1) 1))

lampCol :: Float -> Float -> Float -> Double -> Double -> RGB -> Picture           -- 色を決めて描く
lampCol x y s a t c = Pictures
  [ glowAt x yy (s * d2f (1.1 + 0.7 * k)) c (0.25 + 0.35 * k)
  , ell 90 (16, 12, 34) x (y + s * 0.56) (s * (0.8 - 0.2 * hop / s)) (s * 0.12)
  , ell 255 (mixCol c (255, 255, 255) 0.15) x yy w (s * st)
  , lineP lw edge (closed (ellPts x yy (w * 0.5) (s * st * 0.98))), lineP lw edge [(x, yy - s * st * 0.49), (x, yy + s * st * 0.49)]
  , boxR 255 3 (mixCol c night 0.6) (x - s * 0.17) (yy - s * st * 0.55) (s * 0.34) (s * 0.09)
  , boxR 255 3 (mixCol c night 0.6) (x - s * 0.15) (yy + s * st * 0.46) (s * 0.3) (s * 0.08)
  , dot (40, 28, 56) (x - s * 0.14) (yy - s * 0.02) (s * 0.075), dot (40, 28, 56) (x + s * 0.14) (yy - s * 0.02) (s * 0.075) ]
  where
    k = 0.5 + 0.5 * clampv a (-1) 1
    hop = d2f (abs (sin (t * (1.5 + 2 * k))) * 0.16 * k) * s
    st = d2f (1 + 0.12 * (k - 0.5) + 0.03 * sin (t * (1.5 + 3 * k)))
    yy = y - hop
    w = s * 0.86 / st
    lw = max 1 (s * 0.012)
    edge = mixCol c night 0.35
    closed ps = ps ++ take 1 ps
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

-- ---- 統計の小さな道具
varOf :: [Double] -> Double                   -- 分散（n で割る）
varOf a = let m = meanOf a in if null a then 0 else sumOf [ (v - m) * (v - m) | v <- a ] / i2d (length a)

corrOf :: [Double] -> [Double] -> Double      -- 相関係数（−1〜1）
corrOf a b =
  let (ma, mb) = (meanOf a, meanOf b)
      (sab, saa, sbb) = foldl' (\(!p, !q, !r) (u, v) -> let { x = u - ma; y = v - mb } in (p + x * y, q + x * x, r + y * y)) (0, 0, 0) (zip a b)
  in if saa > 0 && sbb > 0 then sab / sqrt (saa * sbb) else 0

intHash :: [[Double]] -> Word32               -- 値を 1e-6 に丸めた整数の列のハッシュ（FNV-1a 32 ビット）。同じ中身なら同じ数
intHash = foldl' (foldl' one) 0x811c9dc5
  where one h v = let q = fromIntegral (jsRound (v * 1e6)) :: Word32
                  in foldl' (\g k -> (g `xor` ((q `shiftR` (8 * k)) .&. 255)) * 16777619) h [0 .. 3]

rmsOf :: [Double] -> Double                   -- 2 乗の平均の平方根
rmsOf a = if null a then 0 else sqrt (sumOf (map (^ (2 :: Int)) a) / i2d (length a))
-- ---- 対称行列の固有値と固有ベクトル（ヤコビ法）→ 大きい順の（値, ベクトル）
eigSym :: [[Double]] -> [(Double, [Double])]
eigSym m0 = orderBy (negate . fst) [ (a U.! (i * n + i), [ v U.! (k * n + i) | k <- [0 .. n - 1] ]) | i <- [0 .. n - 1] ]
  where
    n = length m0
    (a, v) = sweep (60 :: Int) (U.fromList (concat m0)) (U.generate (n * n) (\q -> if q `div` n == q `mod` n then 1 else 0))
    sweep k x y
      | k <= 0 || sumOf [ (x U.! (i * n + j)) ^ (2 :: Int) | i <- [0 .. n - 1], j <- [i + 1 .. n - 1] ] < 1e-20 = (x, y)
      | otherwise = let (x', y') = foldl' turn (x, y) [ (p, q) | p <- [0 .. n - 1], q <- [p + 1 .. n - 1] ] in sweep (k - 1) x' y'
    turn (x, y) (p, q)
      | abs apq < 1e-15 = (x, y)
      | otherwise = (rows (cols x), cols y)
      where
        apq = x U.! (p * n + q)
        th = (x U.! (q * n + q) - x U.! (p * n + p)) / (2 * apq)
        t = (if th >= 0 then 1 else -1) / (abs th + sqrt (th * th + 1))
        c = 1 / sqrt (t * t + 1)
        s = t * c
        mixAt f g w = w U.// concat [ [(i, c * w U.! i - s * w U.! j), (j, s * w U.! i + c * w U.! j)] | k <- [0 .. n - 1], let { i = f k; j = g k } ]
        cols = mixAt (\k -> k * n + p) (\k -> k * n + q)
        rows = mixAt (\k -> p * n + k) (\k -> q * n + k)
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
