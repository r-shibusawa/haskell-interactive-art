-- ============================================
-- 01 箱か、地図か ─ 気持ちを「喜び・怒り・悲しみ…」の箱に入れる見方と、「快・不快 × 覚醒」の数で表す見方
-- 40 人の合成の評価者が、同じ場面に「どの箱？」と「どれくらい快い？」の両方で答える。箱と箱の境目で、答えはどう割れる？
-- ← → 場面をずらす　↑↓ 通り道（どの箱からどの箱へ）　Z X 箱の境目のぼやけ　マウスを押す 場面を置く　A 自動　R 最初から　S 保存
-- 選び方の模型：箱 c を選ぶ確率 ∝ exp(−(場面と箱の中心の距離)² ÷ 2s²)（この教材で決めた模型）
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

type P2 = (Double, Double)

data Box = Box { bName :: String, bPos :: !P2, bCol :: RGB }

boxes :: [Box]                                -- ★ 箱の名前（喜び・怒り・悲しみ・おだやか・おどろき）と、平面での中心 (快・不快, 覚醒)
boxes =
  [ Box "joy" (0.75, 0.45) (255, 192, 96), Box "anger" (-0.7, 0.65) (255, 118, 104), Box "sadness" (-0.65, -0.6) (120, 172, 240)
  , Box "calm" (0.65, -0.6) (150, 222, 180), Box "surprise" (0.05, 0.95) (206, 164, 244) ]

routes :: [(Int, Int)]                        -- ★ 通り道：箱 → 箱
routes = [(1, 2), (0, 3), (2, 3), (4, 0), (0, 2)]

crowdN :: Int                                 -- ★ 合成の評価者の人数
crowdN = 40

data World = World { autoOn :: !Bool, way :: !Int, along, soft :: !Double, placed :: !(Maybe P2), tm :: !Double, img :: Picture }

main :: IO ()
main = runSketch (sketch "109-01 Boxes or a map" startW)
  { skBack = col night
  , skStart = \_ -> printSelfTest selfTest >> pure startW
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = \env w -> view env (duskBg env : draw env w)
  , skEvent = event }

startW :: World
startW = paint (World True 0 0 0.3 Nothing 0 Blank)

boxAt :: Int -> Box
boxAt i = at' boxes i (Box "" (0, 0) cream)

prob :: P2 -> Double -> [Double]              -- 5 つの箱を選ぶ確率（合計 1）
prob (x, y) s = map (/ sumOf w) w
  where e = [ -((x - a) ^ (2 :: Int) + (y - b) ^ (2 :: Int)) / (2 * s * s) | Box _ (a, b) _ <- boxes ]
        w = map (\v -> exp (v - maxOf e)) e

routeAt :: Int -> Double -> P2                -- 通り道 k の、割合 t の場所
routeAt k t = (mixv ax bx t, mixv ay by t)
  where (i, j) = at' routes k (0, 0)
        ((ax, ay), (bx, by)) = (bPos (boxAt i), bPos (boxAt j))

people :: Int -> [(Double, Double)]           -- 評価者ごとの（箱を選ぶときの乱数, 数で答えるときのくせ）
people s = withSeed (s * 31 + 9) (replicateR crowdN (do { u <- rnd; e <- randn; pure (u, 0.18 * e) }))

crowd :: [(Double, Double)]
crowd = people 1

answer :: [Double] -> Double -> Int           -- 乱数 u の人が選ぶ箱
answer p u = go 0 0 p
  where go i s (v : rest@(_ : _)) = if u < s + v then i else go (i + 1) (s + v) rest
        go i _ _ = i

agree :: [Double] -> Double                   -- いちばん多い箱を選ぶ人の割合（見こみ）
agree = maxOf

paint :: World -> World                       -- 平面を、箱の色で塗る（確率で混ぜる。一致が低い所ほど暗い）
paint w = w { img = pixelImage n n 1 px }
  where
    n = 144
    px i j = let { p = prob ((i2d i + 0.5) / i2d n * 2.4 - 1.2, 1.2 - (j' + 0.5) / i2d n * 2.4) (soft w); j' = i2d j
                 ; a = (40 + 190 * (agree p - 0.2) / 0.8) / 255
                 ; ch f = d2f (sumOf (zipWith (\v b -> v * realToFrac (f (bCol b))) p boxes)); q f = round (f panelc + (ch f - f panelc) * d2f a) }
             in (q r3, q g3, q b3)
    r3 (r, _, _) = r
    g3 (_, g, _) = g
    b3 (_, _, b) = b

step :: Double -> World -> World
step dt w
  | not (autoOn w) = w
  | t > 2 * pi / 0.32 = w { placed = Nothing, tm = 0, along = 0, way = (way w + 1) `mod` length routes }
  | otherwise = w { placed = Nothing, tm = t, along = 0.5 - 0.5 * cos (t * 0.32) }
  where t = tm w + dt

planeOf :: Env -> (Float, Float, Float)       -- 平面の左上と 1 辺
planeOf env = (40, 104, min (envH env - 190) (envW env * 0.44))

draw :: Env -> World -> [Picture]
draw env w =
  [ hudTitle env "Boxes or a map: how do people answer near a border?"
      ("LEFT RIGHT shift the scene   UP DOWN route (" ++ bName na ++ " -> " ++ bName nb ++ ")   Z X blur of the borders " ++ fmtN (soft w) 2 ++ "   press the mouse: put a scene   A auto   R restart   S save")
  , panelBox x0 y0 sz sz, Translate (x0 + sz / 2) (y0 + sz / 2) (Scale (sz / 144) (-sz / 144) (img w))
  , linePA 60 1 (255, 255, 255) [(px (-1.2), py 0), (px 1.2, py 0)], linePA 60 1 (255, 255, 255) [(px 0, py (-1.2)), (px 0, py 1.2)]
  , note "unpleasant" (x0 + 8) (py 0 - 7) cream 14 L, note "pleasant" (x0 + sz - 8) (py 0 - 7) cream 14 R, note "arousal (up: high)" (px 0 + 7) (y0 + 18) cream 14 L
  , dashSeg 2 cream (px ax) (py ay) (px bx) (py by)
  , Pictures [ Pictures [boxR 200 8 (30, 22, 50) (px a - 50) (py b - 19) 100 34, note nm (px a) (py b + 5) c 17 C] | Box nm (a, b) c <- boxes ]
  , glowAt (px (fst q)) (py (snd q)) 54 (255, 244, 214) 0.9, dot (255, 250, 235) (px (fst q)) (py (snd q)) 18
  -- ---- 右上：40 人の灯り
  , note "'Which box?'  answers of 40 raters (colour = box chosen)" gx' 118 cream 14 L
  , Pictures [ Pictures [glowAt x y 21 c 0.5, ell 255 c x y 13 17] | (i, v) <- ixs ans, let { x = gx' + (i2f (i `mod` 10) + 0.5) * gwd / 10; y = 146 + i2f (i `div` 10) * 32; c = bCol (boxAt v) } ]
  , Pictures [ note s x 282 c 15 L | ((c, s), x) <- zip shown (scanl (\x (_, s) -> x + textW s 15 + 30) gx' shown) ]
  , note ("most chosen: " ++ bName (boxAt top) ++ "   agreement " ++ show (jsRound (100 * i2d (at' cnt top 0) / i2d crowdN)) ++ " %") gx' 308 cream 16 L
  -- ---- 右中：通り道にそった、箱の割合（積み上げ）
  , plotAxes g "" "share of each box along the route" [] [0, 0.5, 1]
  , Pictures (concat [ stack i (prob (routeAt (way w) ((i2d i + 0.5) / 80)) (soft w)) | i <- [0 .. 79] ])
  , plotAxes g2 (bName na ++ " <- route -> " ++ bName nb) ((if axis == 0 then "'How pleasant?'" else "'How awake?' (arousal)") ++ "  number answers -1 to 1") [] [-1, 0, 1]
  , drawCurve g2 [ (t, onAxis (routeAt (way w) t)) | i <- [0 .. 80 :: Int], let t = i2d i / 80 ] amberc 3
  , if placed w == Nothing then Pictures (seg 1 cream (gX g (along w)) (gy g) (gX g (along w)) (gy g2 + gh g2) : [ dotA 130 cream (gX g2 (along w) + d2f (u * 16 - 8)) (gY g2 (clampv (onAxis q + e) (-1) 1)) 5 | (u, e) <- crowd ]) else Blank
  , noteFit "box answers jump at the border, number answers change smoothly" gx' (envH env - 34) amberc 14 L (envW env - gx' - 20)
  , noteFit "synthetic ratings; box centres and blur are a model of this lesson" x0 (y0 + sz + 24) dimc 14 L sz, autoBadge env (autoOn w), drawSelfTest env ]
  where
    (x0, y0, sz) = planeOf env
    px v = x0 + d2f ((v + 1.2) / 2.4) * sz
    py v = y0 + d2f ((1.2 - v) / 2.4) * sz
    q = fromMaybe (routeAt (way w) (along w)) (placed w)
    p = prob q (soft w)
    (ia, ib) = at' routes (way w) (0, 0)
    (na, nb) = (boxAt ia, boxAt ib)
    ((ax, ay), (bx, by)) = (bPos na, bPos nb)
    gx' = x0 + sz + 44
    gwd = envW env - gx' - 40
    ans = map (answer p . fst) crowd
    cnt = [ length (filter (== i) ans) | i <- [0 .. length boxes - 1] ]
    shown = [ (bCol b, bName b ++ " " ++ show c) | (b, c) <- zip boxes cnt, c > 0 ]
    top = argMax (map i2d cnt)
    h1 = (envH env - 350 - 162) / 2
    g = G (gx' + 36) 350 (gwd - 40) h1 0 1 0 1
    g2 = G (gx' + 36) (350 + h1 + 58) (gwd - 40) h1 0 1 (-1) 1
    axis = if abs (ax - bx) > 0.4 then 0 else 1 :: Int      -- 通り道で大きく変わるほうの軸
    onAxis = if axis == 0 then fst else snd
    stack i ps = [ boxA 215 (bCol b) (gx g + i2f i / 80 * gw g) (gy g + gh g * (1 - d2f (s + v))) (gw g / 80 + 0.3) (gh g * d2f v) | (b, v, s) <- zip3 boxes ps (scanl (+) 0 ps) ]

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Ch 's' -> saveSvg "categories_or_dimensions" env (view env (duskBg env : draw env w)) >> pure w
  Ch 'a' -> pure w { autoOn = not (autoOn w) }
  Ch 'r' -> pure startW
  ArrL -> pure w { along = max 0 (along w - 0.04), placed = Nothing, autoOn = False }
  ArrR -> pure w { along = min 1 (along w + 0.04), placed = Nothing, autoOn = False }
  ArrU -> pure (turn (length routes - 1))
  ArrD -> pure (turn 1)
  Ch 'z' -> pure (paint w { soft = max 0.1 (soft w - 0.05) })
  Ch 'x' -> pure (paint w { soft = min 0.8 (soft w + 0.05) })
  _ | Just (mx, my) <- dragOf env ev
    , let { (x0, y0, sz) = planeOf env; x = realToFrac ((mx - x0) / sz) * 2.4 - 1.2; y = 1.2 - realToFrac ((my - y0) / sz) * 2.4 }
    , abs x <= 1.2 && abs y <= 1.2 -> pure w { placed = Just (x, y), autoOn = False }
  _ -> pure w
  where turn d = w { way = (way w + d) `mod` length routes, placed = Nothing, tm = 0 }

-- ---------- やってみよう ----------
-- 1. 場面を境目に置こう。「いちばん多い箱」だけを記録すると、何が消えてしまう？
-- 2. X で境目をぼやかすと、一致はどう変わる？　Z ではっきりさせると？
-- 3. 通り道「joy → sadness」（↑↓）では、まん中あたりで別の箱が選ばれないだろうか
-- 4. ★ boxes に「なつかしさ」の箱を足そう。箱が 6 つになると、ほかの箱の境目は動く？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("どの場所でも、5 つの箱の確率の合計は 1", all (\p -> near (sumOf p) 1 1e-12 && all (>= 0) p) grid && length (filter ((< 0.6) . agree) grid) > 5)
  , ("箱の中心では、9 割近く以上がその箱を選ぶ", and [ at' (prob (bPos b) 0.3) i 0 > 0.85 | (i, b) <- ixs boxes ])
  , ("通り道のまん中では、両はしの箱の確率がちょうど等しい", and [ near (at' p a 0) (at' p b 1) 1e-12 | (k, (a, b)) <- ixs routes, let p = prob (routeAt k 0.5) 0.3 ])
  , ("一致がいちばん低いのは、箱と箱の境目（まん中）", and [ abs (b - 0.5) <= 0.02 && best <= 0.55 | k <- [0, 1], let (best, b) = lowest k ])
  , ("合成の評価者 2000 人の割合が、式の確率に近い", length many == 2000 && abs (i2d (length (filter (== r0) many)) / 2000 - at' p45 r0 0) < 0.05)
  , ("同じ 0.1 だけ動かしても、箱の答えは境目で大きく、中心では少ししか変わらない", d1 > 10 * d0 && d1 > 0.2)
  , ("境目をぼやかすほど、箱の中心での一致は下がる", agree (prob (bPos (boxAt 0)) 0.7) < agree (prob (bPos (boxAt 0)) 0.3) - 0.1 && length (people 5) == crowdN) ]
  where
    grid = [ prob (i2d (i `mod` 20) / 19 * 2.4 - 1.2, i2d (i `div` 20) / 19 * 2.4 - 1.2) 0.3 | i <- [0 .. 399 :: Int] ]
    lowest k = foldl' (\(v, b) i -> let u = agree (prob (routeAt k (i2d i / 200)) 0.3) in if u < v then (u, i2d i / 200) else (v, b)) (2, 0 :: Double) [0 .. 200 :: Int]
    p45 = prob (routeAt 0 0.45) 0.3
    r0 = fst (at' routes 0 (0, 0))
    many = [ answer p45 u | s <- [1 .. 50], (u, _) <- people s ]
    p1 t = at' (prob (routeAt 0 t) 0.3) 1 0
    d1 = abs (p1 0.55 - p1 0.45)
    d0 = abs (p1 0.1 - p1 0)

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

-- ---- グラフの道具：左上 (gx, gy)、幅 gw、高さ gh、x の範囲 gx0〜gx1、y の範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX, gY :: G -> Double -> Float
gX g v = gx g + d2f (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g
gY g v = gy g + gh g - d2f (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture   -- 枠、目盛り、横と縦の名前
plotAxes g xl yl xt yt = Pictures (
  [ boxA 225 panelc (gx g) (gy g) (gw g) (gh g), frameBox 1 linec (gx g) (gy g) (gw g) (gh g) ]
  ++ [ note (tick v) (gX g v) (gy g + gh g + 18) dimc 14 C | v <- xt ]
  ++ [ note (tick v) (gx g - 5) (gY g v + 5) dimc 14 R | v <- yt ]
  ++ [ note xl (gx g + gw g) (gy g + gh g + 38) cream 14 R, noteFit yl (gx g) (gy g - 9) cream 14 L (gw g + 30) ])
  where tick v = headOr' [ s | d <- [0, 1, 2], let s = fmtN v d, abs (v * 10 ^ d - i2d (jsRound (v * 10 ^ d))) < 1e-6 ] (fmtN v 2)
        headOr' xs d = fromMaybe d (listToMaybe xs)

drawCurve :: G -> [(Double, Double)] -> RGB -> Float -> Picture
drawCurve g ps c sw = lineP sw c [ (gX g x, gY g y) | (x, y) <- ps, isFin y ]

legend :: Float -> Float -> [(RGB, String)] -> Picture                 -- 色と名前をたてに並べる
legend x y its = Pictures [ Pictures [seg 3 c x (yy - 5) (x + 18) (yy - 5), note s (x + 26) yy cream 14 L] | (i, (c, s)) <- ixs its, let yy = y + i2f i * 20 ]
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
