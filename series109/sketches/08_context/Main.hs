-- ============================================
-- 08 同じ顔、違う意味 ─ 顔は同じでも、まわりの場面が変わると、見る人の「読み方」が変わる
--   場面から思うこと（事前） × 顔の手がかり（尤度） → 読み方（事後）　　ベイズの定理で合わせる模型
-- ← →（クリック） 場面　↑↓ 顔　Z X 顔の手がかりの強さ　C 場面をかくす　A 自動　R 最初から　S 画像を保存
-- （表の数は、この教材で決めた模型。計算しているのは「見る人の読み方」で、この顔の本当の気持ちではない）
-- ============================================
module Main (main) where

import Art hiding (Path, label)
import qualified Art as A
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortBy)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Ord (comparing)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

readings :: [(String, RGB)]                   -- 読み方：うれしい・おどろき・こわい・かなしい
readings = [("happy", (255, 192, 96)), ("surprised", (206, 164, 244)), ("afraid", (150, 224, 200)), ("sad", (130, 180, 245))]

scenes :: [(String, [Double], String)]        -- ★ 場面 (ことば, その場面で思うことの割合（合計 1）, 短い名前)
scenes = [("a birthday room", [0.62, 0.3, 0.03, 0.05], "birthday"), ("a forest at night", [0.05, 0.25, 0.6, 0.1], "forest"), ("saying goodbye at a station", [0.2, 0.08, 0.07, 0.65], "station"), ("an empty room", [0.25, 0.25, 0.25, 0.25], "empty room")]

faces :: [(String, [Double], [Double])]       -- ★ 顔 (ことば, 8 つの部品の強さ, その気持ちのときにこの顔が出る割合の比)
faces =
  [ ("brows up, mouth open", [0.9, 0.9, 0, 0.7, 0, 0.1, 0, 0.8], [0.25, 0.8, 0.6, 0.08]), ("mouth corners up", [0, 0, 0, 0, 0.7, 0.85, 0, 0], [0.8, 0.2, 0.08, 0.2])
  , ("inner brows up, mouth corners down", [0.8, 0, 0.4, 0, 0, 0, 0.8, 0], [0.06, 0.12, 0.35, 0.8]), ("no movement", [0, 0, 0, 0, 0, 0, 0, 0], [0.4, 0.4, 0.4, 0.4]) ]

data World = World { autoOn :: !Bool, sc, fc :: !Int, power :: !Double, hidden :: !Bool, tm :: !Double, shown, au :: [Double] }    -- 場面、顔、手がかりの強さ、画面に出している読み方と顔

main :: IO ()
main = runSketch (sketch "109-08 Same face, other meaning" startW)
  { skBack = col night
  , skStart = \_ -> printSelfTest selfTest >> pure startW
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = \env w -> view env (duskBg env : draw env w)
  , skEvent = event }

startW :: World
startW = World True 0 0 1 False 0 [0.25, 0.25, 0.25, 0.25] (faceAu 0)

priorAt, faceAu, likeOf :: Int -> [Double]
priorAt k = case drop k scenes of { ((_, p, _) : _) -> p; _ -> [] }
faceAu k = case drop k faces of { ((_, a, _) : _) -> a; _ -> [] }
likeOf k = case drop k faces of { ((_, _, l) : _) -> l; _ -> [] }

prior :: World -> [Double]
prior w = if hidden w then replicate 4 0.25 else priorAt (sc w)

bayes :: [Double] -> Double -> [Double] -> [Double]    -- 事後 = 事前 × 尤度 ÷ 合計（尤度は pw 乗）
bayes li pw pr = map (/ sumOf q) q
  where q = zipWith (\p l -> p * l ** pw) pr li

-- 確かめ：n 回の「場面での気持ち → 顔が出るか」を作り、その顔が出た回だけを数える → 割合と回数
countBy :: [Double] -> [Double] -> Int -> Int -> ([Double], Int)
countBy pr li n s = (map (\c -> i2d c / i2d (max 1 tot)) cs, tot)
  where
    ks = [ k | (k, True) <- withSeed s (replicateR n (do { u <- rnd; v <- rnd; let { k = pick u 0 pr }; pure (k, v < at' li k 0) })) ]
    cs = [ length (filter (== k) ks) | k <- [0 .. length pr - 1] ]
    tot = sum cs
    pick u k (p : ps@(_ : _)) | u >= p = pick (u - p) (k + 1 :: Int) ps
    pick _ k _ = k

step :: Double -> World -> World
step dt w0 = w { shown = zipWith (toward 5) (shown w) (bayes (likeOf (fc w)) (power w) (prior w)), au = zipWith (toward 5) (au w) (faceAu (fc w)) }
  where
    toward r a b = a + (b - a) * min 1 (dt * r)
    w | not (autoOn w0) = w0
      | tm w0 + dt > 4 = let k = (sc w0 + 1) `mod` 4 in w0 { tm = 0, sc = k, fc = if k == 0 then (fc w0 + 1) `mod` 4 else fc w0 }
      | otherwise = w0 { tm = tm w0 + dt }

dots :: [(Float, Float, Float)]
dots = withSeed 8 (replicateR 70 (do { a <- rnd; b <- rnd; c <- rnd; pure (d2f a, d2f b, d2f c) }))

-- 場面の絵（自作の図形だけ。わくの外は切りとる）
sceneArt :: Int -> Bool -> Float -> Float -> Float -> Float -> Float -> Picture
sceneArt k hid x y w h t = Pictures (boxC cl 255 (at' [(92, 56, 88), (18, 26, 44), (84, 70, 110), (58, 50, 82)] k night) x y w h : art)
  where
    cl = (x, y, x + w, y + h)
    tri a c p q r = polyC cl a c [p, q, r]
    four i = at' [amberc, coral, skyc, lilac] (i `mod` 4) amberc
    art = case k of
      0 -> [ tri 255 (four i) (px - 17, py) (px + 17, py) (px, py + 34) | i <- [0 .. 10 :: Int], let { px = x + (i2f i + 0.5) * w / 11; py = y + 40 + 26 * sin (i2f i / 10 * pi) } ]
           ++ concat [ [linePA 90 1.5 cream [(px, py), (px, y + h * 0.86)], polyC cl 220 (at' [coral, amberc, lilac, skyc] (i `mod` 4) coral) (ellPts px py 50 60)] | i <- [0 .. 5 :: Int], let { px = x + w * (0.07 + 0.172 * i2f i); py = y + h * (0.42 + 0.06 * sin (i2f i * 2.2)) + 5 * sin (t + i2f i) } ]
           ++ [ boxC cl 255 (120, 70, 90) x (y + h * 0.86) w (h * 0.14) ]
      1 -> [ glowC cl (x + w * 0.84) (y + h * 0.17) (h * 0.4) (220, 230, 255) 0.7, polyC cl 255 (236, 238, 250) (ellPts (x + w * 0.84) (y + h * 0.17) 54 54) ]
           ++ concat [ [boxC cl 255 c px y tw h, tri 255 c (px - 60, y + h * 0.3) (px + tw + 60, y + h * 0.3) (px + tw / 2, y - 40)] | (a, b, d) <- take 15 dots, let { px = x + a * w; tw = 14 + 22 * b; c = (8 + 14 * d, 14 + 14 * d, 30 + 14 * d) } ]
           ++ [ Pictures [ell 255 (240, 214, 120) px py 8 o, ell 255 (240, 214, 120) (px + 18) py 8 o] | (i, (_, b, _)) <- ixs (take 5 (drop 20 dots)), let { px = x + w * (0.1 + 0.19 * i2f i); py = y + h * (0.3 + 0.4 * b); o = if sin (t * 0.8 + i2f i * 2) > -0.7 then 6 else 1 } ]
      2 -> let tx = x + w * 0.05 - wrapF (w * 0.3) (t * 12) in
           [ glowC cl (x + w * 0.2) (y + h * 0.5) (h * 0.6) coral 0.5, boxC cl 255 (48, 40, 74) tx (y + h * 0.36) (w * 1.5) (h * 0.36) ]
           ++ [ boxC cl 220 (255, 224, 160) (tx + 30 + i2f i * w * 0.16) (y + h * 0.43) (w * 0.1) (h * 0.13) | i <- [0 .. 8 :: Int] ]
           ++ [ boxC cl 255 (66, 56, 88) x (y + h * 0.78) w (h * 0.22), boxC cl 255 (230, 210, 120) x (y + h * 0.8) w 5 ]
      _ -> [ boxC cl 255 (74, 64, 100) x (y + h * 0.82) w (h * 0.18), if hid then note "(the scene is hidden)" (x + w / 2) (y + 34) dimc 15 C else Blank ]

draw :: Env -> World -> [Picture]
draw env w =
  [ hudTitle env "Same face, other meaning: the scene changes the reading"
      ("LEFT RIGHT scene (" ++ (if hidden w then "hidden" else nameS (sc w)) ++ ")   UP DOWN face   Z X strength of the face clue " ++ fmtN (power w) 1 ++ "   C hide the scene   A auto   R restart   S save")
  , sceneArt (if hidden w then 3 else sc w) (hidden w) x y wd h (envTime env), drawFace (x + wd / 2) (y + h * 0.52) (min (h * 0.32) (wd * 0.27)) (au w)
  , note ("face: " ++ nameF (fc w)) x (y + h + 26) cream 16 L
  -- ---- 右：事前 × 尤度 → 事後
  , Pictures [ note nm (bx i + cw * 0.5) 118 c 15 C | (i, (nm, c)) <- ixs readings ]
  , Pictures [ row k nm vs | (k, (nm, vs)) <- ixs [("expected from the scene (prior)", prior w), ("clue of the face (ratio)", map (** power w) li), ("combined reading (posterior, sum = 1)", shown w)] ]
  , note ("most likely reading in this scene: " ++ nameR (argMax (bayes li (power w) (prior w)))) x0 y2 cream 16 L
  , noteFit ("same face: " ++ joinWith ",  " [ s ++ " -> " ++ nameR (argMax (bayes li (power w) p)) | (_, p, s) <- take 2 scenes ]) x0 (y2 + 24) dimc 14 L gwd
  , noteFit ("           " ++ joinWith ",  " [ s ++ " -> " ++ nameR (argMax (bayes li (power w) p)) | (_, p, s) <- drop 2 scenes ]) x0 (y2 + 42) dimc 14 L gwd
  , if fc w == 3 then note "A face without movement gives no clue:" x0 (y2 + 66) amberc 14 L else note "This is the reading of a viewer. How the person" x0 (y2 + 66) amberc 14 L
  , if fc w == 3 then note "the reading stays what the scene suggests" x0 (y2 + 84) amberc 14 L else note "really feels, you only know by asking" x0 (y2 + 84) amberc 14 L
  , autoBadge env (autoOn w), drawSelfTest env ]
  where
    (x, y, wd, h) = (40, 100, envW env * 0.5, envH env - 190)
    li = likeOf (fc w)
    nameS k = case drop k scenes of { ((s, _, _) : _) -> s; _ -> "" }
    nameF k = case drop k faces of { ((s, _, _) : _) -> s; _ -> "" }
    nameR k = fst (at' readings k ("", cream))
    x0 = x + wd + 44
    gwd = envW env - x0 - 30
    cw = (gwd - 100) / 4
    bx i = x0 + 50 + cw * i2f i
    bh = (envH env - 420) / 3
    y2 = envH env - 138
    row k nm vs = Pictures (
      [ note nm x0 (yy + 10) (if k == 2 then amberc else dimc) 14 L, if k == 1 then note "x" (x0 + gwd) (yy + 10) dimc 14 R else Blank, seg 1 linec x0 base (x0 + gwd) base ]
      ++ [ Pictures [ if k == 2 then glowAt (bx i + cw * 0.5) (base - hh / 2) (cw * 0.9) c (0.4 * v) else Blank, boxR (if k == 2 then 255 else 170) 5 c (bx i + cw * 0.16) (base - hh) (cw * 0.68) (max 2 hh), note (fmtN v 2) (bx i + cw * 0.5) (base - hh - 5) cream 14 C ]
         | (i, (v, (_, c))) <- ixs (zip vs readings), let hh = (bh - 22) * d2f (clampv (v / m) 0 1) ])
      where yy = 138 + i2f k * (bh + 42)
            base = yy + 22 + bh
            m = if k == (1 :: Int) then maxOf vs else 1

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Ch 's' -> saveSvg "context" env (view env (duskBg env : draw env w)) >> pure w
  Ch 'a' -> pure w { autoOn = not (autoOn w) }
  Ch 'r' -> pure startW { shown = shown w, au = au w }
  ArrL -> pure w { sc = (sc w + 3) `mod` 4, autoOn = False }
  ArrR -> pure w { sc = (sc w + 1) `mod` 4, autoOn = False }
  ArrU -> pure w { fc = (fc w + 3) `mod` 4, autoOn = False }
  ArrD -> pure w { fc = (fc w + 1) `mod` 4, autoOn = False }
  Ch 'z' -> pure w { power = max 0 (power w - 0.2) }
  Ch 'x' -> pure w { power = min 3 (power w + 0.2) }
  Ch 'c' -> pure w { hidden = not (hidden w) }
  _ | Just _ <- clickOf env ev -> pure w { sc = (sc w + 1) `mod` 4, autoOn = False }
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 「brows up, mouth open」の顔のまま、← → で場面だけをかえよう。顔は少しも動いていないのに、どう見える？
-- 2. C で場面をかくすと、何が手がかりになる？　Z で顔の手がかりを 0 にすると？
-- 3. 「mouth corners up」+「見送りの駅」。数は、どんな気持ちだと言っている？　あなたの読み方と合う？
-- 4. ★ scenes の割合は、だれの経験で決めた数だろう。育った場所がちがう人なら、どう変わる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("16 通りの組で、読み方の合計は 1", length all16 == 16 && all (\q -> near (sumOf q) 1 1e-12 && all (> 0) q) all16 && all (\k -> near (sumOf (priorAt k)) 1 1e-12) [0 .. 3])
  , ("動きのない顔（どの気持ちでも同じ割合）では、読み方 = 場面から思うこと", and [ near a b 1e-12 | k <- [0 .. 3], (a, b) <- zip (bayes (likeOf 3) 1 (priorAt k)) (priorAt k) ])
  , ("同じ顔なのに、場面でいちばん多い読み方が変わる（部屋：おどろき、森：こわい）", take 2 [ argMax (bayes l 1 (priorAt k)) | k <- [0 .. 2] ] == [1, 2])
  , ("比の形：事後の比 = 事前の比 × 手がかりの比", near (at' q 2 0 / at' q 0 0) (at' p 2 0 / at' p 0 0 * (at' l 2 0 / at' l 0 0)) 1e-9)
  , ("手計算：たんじょう日の部屋 + 口が開いた顔 → うれしい = 0.155 ÷ 0.417 = 0.37", near (at' (bayes l 1 (priorAt 0)) 0 0) (h / z) 1e-12 && near (h / z) 0.3717 0.001)
  , ("2 万回の場面を作って数えた割合も、式と合う", tot > 5000 && and (zipWith (\a b -> abs (a - b) < 0.02) f q))
  , ("2 つの手がかりは、どちらを先に使っても同じ", and (zipWith (\a b -> near a b 1e-12) e1 e2) && not (near (at' e1 0 0) (at' p 0 0) 0.001)) ]
  where
    all16 = [ bayes (likeOf j) 1 (priorAt k) | k <- [0 .. 3], j <- [0 .. 3] ]
    (p, l) = (priorAt 1, likeOf 0)
    q = bayes l 1 p
    h = at' (priorAt 0) 0 0 * 0.25
    z = h + 0.3 * 0.8 + 0.03 * 0.6 + 0.05 * 0.08
    (f, tot) = countBy p l 20000 88
    e1 = bayes (likeOf 2) 1 (bayes l 1 p)
    e2 = bayes l 1 (bayes (likeOf 2) 1 p)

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
-- ---- 長方形 (x0, y0, x1, y1) からはみ出した部分を切る（へこみのない多角形だけ）
type Clip = (Float, Float, Float, Float)

clipP :: Clip -> [(Float, Float)] -> [(Float, Float)]
clipP (x0, y0, x1, y1) = cut fst x0 1 . cut fst x1 (-1) . cut snd y0 1 . cut snd y1 (-1)
  where
    cut f v s ps = case ps of
      [] -> []
      _ -> concat (zipWith edge ps (drop 1 ps ++ take 1 ps))
      where
        inside p = s * (f p - v) >= (0 :: Float)
        edge p q | inside p && inside q = [p]
                 | inside p = [p, meet p q]
                 | inside q = [meet p q]
                 | otherwise = []
        meet p@(a, b) q@(c, d) = let t = (v - f p) / (f q - f p) in (a + (c - a) * t, b + (d - b) * t)

polyC :: Clip -> Float -> RGB -> [(Float, Float)] -> Picture
polyC cl a c = polyA a c . clipP cl

boxC :: Clip -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture
boxC cl a c x y w h = polyC cl a c [(x, y), (x + w, y), (x + w, y + h), (x, y + h)]

glowC :: Clip -> Float -> Float -> Float -> RGB -> Double -> Picture    -- 切りとった光
glowC cl@(x0, y0, x1, y1) x y r c a
  | x - r >= x0 && x + r <= x1 && y - r >= y0 && y + r <= y1 = glowAt x y r c a
  | not (r > 0.5) || not (a > 0) = Blank
  | otherwise = Pictures [ polyC cl (255 * b) c (ellPts x y (2 * q) (2 * q)) | (q, b) <- glowRings r a ]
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
