-- ============================================
-- 12 好みの地図 ─ カップを印象の地図に置き、その上に 1 人ずつの好みを重ねる。好みの形には 2 種類あると考える：
--   ベクトル模型：「はなやかなほど好き」のように、1 つの向きへ行くほど好き（矢印）。好み = a + b·x + c·y
--   理想点模型：「ちょうどこのくらい」が好きで、離れるほど好きでなくなる（丸）。好み = 最大 − k·(理想の点からの距離)²　→ x² + y² の項を 1 つ足せば解ける
-- 12 個のカップの評価だけから、その人がどちらの型かを、情報量規準（BIC）で決める。
-- ← → 人をえらぶ　マウス 地図の上に「新しいカップ」を置く　V 1 人／全員　A 自動　R 最初から　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl')
import Data.Maybe (fromMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32, Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

nP :: Int                                     -- 評価者の数（半分がベクトル型、半分が理想点型。順番はまぜてある）
nP = 24

sdP :: Double                                 -- ★ 評価の誤差
sdP = 0.35

data Taste = Taste { tIdeal :: !Bool, tD, tC :: !P2 }   -- 植えた好み：理想点型かどうか、向き、理想の点

data FitT = FitT                              -- 推定：型、使う係数（1, x, y, x² + y²）、2 つの模型の係数、理想の点、BIC の差、平均
  { fIdeal :: !Bool, fUse, fV, fQ :: !Vec, fC :: !(Maybe P2), fGap, fM :: !Double }

data Person = Person { peT :: !Taste, peY :: !Vec, peF :: !FitT }

likeOf :: Taste -> P2 -> Double               -- 植えた好み
likeOf t (x, y)
  | tIdeal t = 1.6 - 0.7 * (sq (x - fst (tC t)) + sq (y - snd (tC t)))
  | otherwise = fst (tD t) * x + snd (tD t) * y

makeTastes :: Int -> Double -> [Person]       -- 合成の好み（この教材で決めた模型）
makeTastes seed sd = forceList (withSeed seed (shuffled nP >>= mapR one))
  where
    one o = rnd >>= \u -> rnd >>= \v -> rnd >>= \q -> randnV 12 >>= \z ->
      let a = 2 * pi * u
          r = 1.2 * sqrt v
          g = 0.8 + 0.4 * q
          t = Taste (o >= nP `div` 2) (g * cos a, g * sin a) (r * cos a, r * sin a)
          y = U.zipWith (\p e -> likeOf t p + sd * e) cupPlaces z
      in pure (Person t y (fitTaste y))

-- 2 つの模型を当てはめ、BIC = n·ln(残差の 2 乗和/n) + 係数の数·ln n が小さいほうをえらぶ
fitTaste :: Vec -> FitT
fitTaste y = FitT kind (if kind then fB q else U.snoc (fB v) 0) (fB v) (fB q)
  (if ok then Just (negate (ix (fB q) 1) / (2 * k), negate (ix (fB q) 2) / (2 * k)) else Nothing) (bic v 3 - bic q 4) (meanV y)
  where
    n = i2d (U.length y)
    rows f = V.fromList [ U.fromList (f p) | p <- U.toList cupPlaces ]
    v = fromMaybe (noFit 12) (lsFit (rows (\(a, b) -> [1, a, b])) y)
    q = fromMaybe (noFit 12) (lsFit (rows (\(a, b) -> [1, a, b, a * a + b * b])) y)
    bic f c = n * log (max 1e-12 (fSse f / n)) + c * log n
    k = ix (fB q) 3
    ok = k < -1e-9
    kind = ok && bic q 4 < bic v 3

guess12 :: FitT -> P2 -> Double
guess12 f (x, y) = ix b 0 + ix b 1 * x + ix b 2 * y + ix b 3 * (x * x + y * y)
  where b = fUse f

fansAt :: [Person] -> P2 -> Double            -- 「自分の平均より 0.5 以上高い」と予測される人の割合
fansAt ps p = i2d (length [ () | q <- ps, guess12 (peF q) p > fM (peF q) + 0.5 ]) / i2d nP

bestSpot :: [Person] -> (P2, Double)          -- いちばん多くの人が好きになりそうな場所（格子でさがす）
bestSpot ps = foldl' (\b q -> if snd q > snd b then q else b) ((0, 0), -1) [ (p, fansAt ps p) | i <- [-10 .. 10 :: Int], j <- [-9 .. 9 :: Int], let p = (i2d i * 0.24, i2d j * 0.24) ]

type ShadeKey = (Int, Bool, Float, Float)

data World = World
  { wPpl :: [Person], wBest :: !(P2, Double), wWho :: !Int, wClock :: !Double, wAuto, wCrowd :: !Bool
  , wShade :: !(Maybe (ShadeKey, Picture)) }       -- 好みの色の絵（人か窓の大きさが変わったときだけ作り直す）

start12 :: World
start12 = World ps (bestSpot ps) 0 0 True False Nothing
  where ps = makeTastes 1205 sdP

main :: IO ()
main = runSketch (sketch "105-12 Preference mapping" start12)
  { skBack  = col paperC
  , skStart = \_ -> printSelfTest selfTest >> pure start12
  , skStep  = \env dt w -> pure (step env (secs dt) w)
  , skDraw  = draw
  , skEvent = event }

step :: Env -> Double -> World -> World
step env dt w0 = if fmap fst (wShade w) == Just key then w else w { wShade = Just (key, shadePic g w) }
  where
    w1 = w0 { wClock = wClock w0 + dt }
    w | wAuto w1 && wClock w1 > 2.6 = let n = wWho w1 + 1 in w1 { wClock = 0, wWho = n `mod` nP, wCrowd = if n `mod` 6 == 0 then not (wCrowd w1) else wCrowd w1 }
      | otherwise = w1
    g = mapG env
    key = (wWho w, wCrowd w, gw g, gh g)

mapG :: Env -> G
mapG env = G 60 135 w h (-2.7) 2.7 (-2.7 * f2d (h / w)) (2.7 * f2d (h / w))
  where h = envH env - 220
        w = max 120 (min (envW env - 440) (h * 1.25))

personOf :: World -> Maybe Person
personOf w = at' (map Just (wPpl w)) (wWho w) Nothing

-- 予測された好みの色（135 × 108 の粗い格子で計算して引きのばす）
shadePic :: G -> World -> Picture
shadePic g w = pixelImage 135 108 1 (\j i -> w3 (colour (gx0 g + (i2d j + 0.5) / 135 * (gx1 g - gx0 g), gy1 g - (i2d i + 0.5) / 108 * (gy1 g - gy0 g))))
  where
    w3 (a, b, c) = (w8 a, w8 b, w8 c)
    w8 v = fromIntegral (c8 v) :: Word8
    colour p
      | wCrowd w = mixCol sheetC plumC (0.85 * clampv ((fansAt (wPpl w) p - 0.1) / 0.6) 0 1)
      | otherwise = case personOf w of
          Nothing -> sheetC
          Just t -> mixCol sheetC (signCol (i2d (jsRound (clampv ((guess12 (peF t) p - fM (peF t)) / 2.4) (-1) 1 * 6)) / 6)) 0.55

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "A map of liking: some like a direction, some have a point that is just right"
      ("left/right: choose a person (" ++ show (wWho w + 1) ++ " / " ++ show nP ++ ")   mouse: place a new cup   V: one person / everyone (" ++ (if wCrowd w then "everyone" else "one") ++ ")   A: auto " ++ onOff (wAuto w) ++ "   R: restart   S: save")
  , sheetBox x y wd h
  , maybe Blank (\(_, p) -> Translate (x + wd / 2) (y + h / 2) (Scale (wd / 135) (negate h / 108) p)) (wShade w)
  , Color (col ruleC) (Pictures [Line [(x, gY g 0), (x + wd, gY g 0)], Line [(gX g 0, y), (gX g 0, y + h)]])
  , txtR 14 dimC (x + wd - 10) (gY g 0 - 8) "warm ->"
  , txt 14 dimC (gX g 0 + 8) (y + 20) "showy (up)"
  , if wCrowd w then Pictures [ drawTaste g q False | q <- wPpl w ] else maybe Blank (\t -> drawTaste g t True) (personOf w)
  , maybe Blank cups (personOf w)
  , txt 15 inkC x (y - 12) (if wCrowd w then "everyone's liking: the darker, the more people would like it" else "person " ++ show (wWho w + 1) ++ ": cup size and number = rating minus this person's own mean")
  , maybe Blank (drawSide env w g (x + wd + 40) 135 (envW env - wd - 140)) (personOf w)
  , footNote env "Synthetic ratings. Type, direction and ideal point are planted at random, not tied to who people are"
  , drawSelfTest env selfTest ]
  where
    g = mapG env
    (x, y, wd, h) = (gx g, gy g, gw g, gh g)
    cups t = Pictures
      [ Pictures [drawCup o u v s, if wCrowd w then Blank else txtC 14 (if q > 0 then plumC else mossC) u (v + s * 0.5 + 13) (plusN q 1)]
      | (o, p) <- zip [0 ..] (U.toList cupPlaces), let q = ix (peY t) o - fM (peF t), let s = if wCrowd w then 44 else d2f (clampv (46 + 16 * q) 26 84), let (u, v) = (gX g (fst p), gY g (snd p)) ]

drawTaste :: G -> Person -> Bool -> Picture
drawTaste g t full = Pictures
  [ if not full then Blank
    else if tIdeal (peT t) then Color (col inkC) (let (u, v) = (gX g (fst (tC (peT t))), gY g (snd (tC (peT t)))) in Pictures [ lineW 1.6 (u + 13 * cos a, v + 13 * sin a) (u + 13 * cos (a + 0.4), v + 13 * sin (a + 0.4)) | k <- [0 .. 7 :: Int], let a = i2f k * pi / 4 ])
    else Color (col inkC) (dashLine 1.6 o (tip (tD (peT t))))
  , case (fIdeal f, fC f) of
      (True, Just (cx, cy)) ->
        let (u, v) = (gx g + d2f ((cx - gx0 g) / (gx1 g - gx0 g)) * gw g, gy g + d2f ((gy1 g - cy) / (gy1 g - gy0 g)) * gh g)
        in Pictures [ if full then Color (colA 150 ochreC) (Pictures [ circleIn u v (d2f r * s) | r <- [0.6, 1.2, 1.8] ]) else Blank
                    , if within (u, v) then dotRing 1.5 sheetC ochreC u v (if full then 18 else 13) else Blank ]
      _ -> Color (colA (if full then 255 else 170) slateC) (arrowTo (if full then 5 else 2.4) (if full then 20 else 11) o (tip (ix (fUse f) 1, ix (fUse f) 2)))
  ]
  where
    f = peF t
    s = gw g / 5.4
    o = (gX g 0, gY g 0)
    tip (a, b) = let l = max 1e-9 (hypot a b) in (fst o + d2f (a / l) * s * 1.7, snd o - d2f (b / l) * s * 1.7)
    within p = inBox p (gx g, gy g, gw g, gh g)
    -- 輪のうち、地図の中に入る部分だけを描く
    circleIn u v r = Pictures [ lineW 1.6 p q | k <- [0 .. 63 :: Int], let at k' = (u + r * cos (i2f k' * pi / 32), v + r * sin (i2f k' * pi / 32)), let p = at k, let q = at (k + 1), within p, within q ]

drawSide :: Env -> World -> G -> Float -> Float -> Float -> Person -> Picture
drawSide env w g x y wd t = Pictures
  [ txt 15 inkC x y (if wCrowd w then "among everyone" else "this person's type of liking")
  , sheetBox x (y + 14) wd 96
  , txt 19 (if fIdeal f || wCrowd w then ochreC else slateC) (x + 16) (y + 48) (if wCrowd w then "arrow " ++ show (nP - nI) ++ " people, ideal point " ++ show nI else if fIdeal f then "ideal point" else "vector (arrow)")
  , txt 14 dimC (x + 16) (y + 82) (if wCrowd w then "type found correctly: " ++ show hit ++ " / " ++ show nP
      else "BIC gap " ++ fmtN (abs (fGap f)) 1 ++ " (larger = surer)  " ++ (if fIdeal f == tIdeal (peT t) then "OK" else "not the planted type"))
  , if on then Color (col badC) (ringAt mx my 26 2.5) else Blank
  , txt 15 inkC x ys (if on then "a new cup placed here" else "a new cup placed at the centre")
  , txt 32 plumC x (ys + 44) (fmtN (100 * fansAt (wPpl w) spot) 0 ++ " %")
  , txt 14 inkC (x + 110) (ys + 42) "of the people would like it"
  , txt 14 dimC x (ys + 70) "(predicted 0.5 or more above their own mean)"
  , if wCrowd w then Color (col inkC) (Pictures [lineW 2.5 (bx - 9, by) (bx + 9, by), lineW 2.5 (bx, by - 9) (bx, by + 9)]) else Blank
  , txt 14 inkC x (ys + 100) ("the best place reaches only " ++ fmtN (100 * snd (wBest w)) 0 ++ " %" ++ (if wCrowd w then " (+ mark)" else ""))
  , para x (ys + 134) wd dimC "Arrow people: the further the better. Ideal point people: there is a too much. No single place can please everyone"
  , txt 14 inkC x (ys + 240) "dashed = planted answer"
  , legDot ochreC x (ys + 262) "ideal point (estimated)"
  , legLn slateC x (ys + 284) "direction of liking (estimated)" ]
  where
    f = peF t
    nI = length (filter (fIdeal . peF) (wPpl w))
    hit = length (filter (\q -> fIdeal (peF q) == tIdeal (peT q)) (wPpl w))
    (mx, my) = mousePos env
    on = inBox (mx, my) (gx g, gy g, gw g, gh g)
    spot = if on then (gx0 g + f2d ((mx - gx g) / gw g) * (gx1 g - gx0 g), gy1 g - f2d ((my - gy g) / gh g) * (gy1 g - gy0 g)) else (0, 0)
    ys = y + 160
    (bx, by) = let (a, b) = fst (wBest w) in (gX g a, gY g b)

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just KR -> pure (go 1)
  Just KL -> pure (go (nP - 1))
  Just (KC 'v') -> pure w { wCrowd = not (wCrowd w), wAuto = False }
  Just (KC 'a') -> pure w { wAuto = not (wAuto w), wClock = 0 }
  Just (KC 'r') -> pure start12
  Just (KC 's') -> saveSvg "preference_map" env (draw env w) >> pure w
  _ -> pure w
  where go d = w { wWho = (wWho w + d) `mod` nP, wAuto = False, wCrowd = False }

-- ---------- やってみよう ----------
-- 1. → で 1 人ずつ見て、カップの大きさだけから、矢印型か理想点型かを当ててみよう
-- 2. V で全員を重ね、マウスで「いちばん多くの人が好きになりそうな場所」をさがそう
-- 3. その場所を好きにならないのは、どんな好みの人たち？ その人たちのための 2 つ目のカップはどこに置く？
-- 4. ★ sdP を 1.0 にすると、型の見分けはどれくらいまちがう？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("誤差がなければ、理想の点がそのまま戻る（1e-6 以内、" ++ show (length ideals) ++ " 人）", length ideals == 12 && all (\t -> fIdeal (peF t) && maybe False (\c -> nearP 1e-6 c (tC (peT t))) (fC (peF t)) && near (ix (fQ (peF t)) 3) (-0.7) 1e-6) ideals)
  , ("誤差がなければ、ベクトル型の向きもそのまま戻る", length vecs == 12 && all (\t -> nearP 1e-9 (dirV t) (tD (peT t)) && near (ix (fQ (peF t)) 3) 0 1e-9) vecs)
  , ("誤差 " ++ tickN sdP ++ " でも、" ++ show nP ++ " 人中 20 人以上の型を当てる（" ++ show hit ++ " 人）", hit >= 20)
  , ("理想の点のずれは、平均 0.35 より小さい（" ++ fmtN (meanOf er) 2 ++ "）", length er >= 8 && meanOf er < 0.35)
  , ("矢印の向きのずれは、平均 20° より小さい", length co == 12 && meanOf (map (\c -> acos (clampv c (-1) 1)) co) < 20 * pi / 180)
  , ("理想の点から離れると、どの向きへ行っても好みは下がる", not (null ideals) && and [ likeOf t (fst (tC t) + r * cos (i2d k), snd (tC t) + r * sin (i2d k)) < likeOf t (tC t) | t <- take 1 (map peT ideals), k <- [0 .. 23], r <- [0.2, 1] ]) ]
  where
    z = makeTastes 5 0
    ideals = filter (tIdeal . peT) z
    vecs = filter (not . tIdeal . peT) z
    a = makeTastes 1205 sdP
    nearP e (p, q) (r, s) = near p r e && near q s e
    dirV t = (ix (fV (peF t)) 1, ix (fV (peF t)) 2)
    hit = length (filter (\t -> fIdeal (peF t) == tIdeal (peT t)) a)
    er = [ hypot (fst c - fst (tC (peT t))) (snd c - snd (tC (peT t))) | t <- a, tIdeal (peT t), fIdeal (peF t), Just c <- [fC (peF t)] ]
    co = [ (p * r + q * s) / hypot p q / hypot r s | t <- a, not (tIdeal (peT t)), let (p, q) = dirV t, let (r, s) = tD (peT t) ]

-- ==================================================
-- ここから下は「感性データの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（植物標本：生成りの台紙、深い苔の緑、黄土、梅紫）
type Vec = U.Vector Double                    -- 数の列

type Mat = V.Vector Vec                       -- 数の表（行のならび）

type P2 = (Double, Double)                    -- 平面の点（負荷量なら、軸 1 と軸 2 の目もり）

type Pts = U.Vector P2                        -- 点の列

type RGB = (Float, Float, Float)

paperC :: RGB
paperC = (246, 240, 224)                      -- 台紙

sheetC :: RGB
sheetC = (253, 250, 241)                      -- 標本カード

ruleC :: RGB
ruleC = (208, 198, 172)                       -- けい線

inkC :: RGB
inkC = (40, 48, 38)                           -- 文字

dimC :: RGB
dimC = (104, 106, 88)                         -- うすい文字

mossC :: RGB
mossC = (58, 94, 62)

ochreC :: RGB
ochreC = (190, 128, 34)

plumC :: RGB
plumC = (128, 54, 94)

slateC :: RGB
slateC = (70, 108, 128)

badC :: RGB
badC = (196, 50, 40)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

mixCol :: RGB -> RGB -> Double -> RGB         -- a から b へ t だけ混ぜる
mixCol (a, b, c) (x, y, z) t = (m a x, m b y, m c z)
  where m p q = p + (q - p) * d2f t

signCol :: Double -> RGB                      -- −1〜+1 → 苔の緑（−）・紙の色（0）・梅紫（+）
signCol v = if t < 0 then mixCol sheetC (44, 92, 66) (negate t) else mixCol sheetC (134, 44, 92) t
  where t = clampv v (-1) 1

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

floorI :: Double -> Int
floorI v = floor (clampv v (-1e15) 1e15)

-- JavaScript の Math.round（.5 は大きいほうへ）
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

sq :: Double -> Double
sq v = v * v

sum' :: [Double] -> Double                    -- 前から順に足す
sum' = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sum' xs / i2d (length xs)

meanV :: Vec -> Double
meanV v = if U.null v then 0 else U.sum v / i2d (U.length v)

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

-- 配列の i 番目（なければ 0）
ix :: Vec -> Int -> Double
ix v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

ixM :: Mat -> Int -> Int -> Double            -- 表の i 行 j 列
ixM m i j = maybe 0 (`ix` j) (m V.!? i)

mat :: Int -> Int -> (Int -> Int -> Double) -> Mat   -- nr 行 nc 列の表をつくる
mat nr nc f = V.generate nr (\i -> U.generate nc (f i))

colM :: Mat -> Int -> Vec                     -- 表の j 列目
colM m j = U.convert (V.map (`ix` j) m)

near :: Double -> Double -> Double -> Bool    -- a と b の差が tol 以内
near a b tol = isFin a && abs (a - b) <= tol

-- リストの要素を全部、今すぐ計算する
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs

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

plusN :: Double -> Int -> String              -- プラスのときは + を付ける
plusN v d = (if v > 0 then "+" else "") ++ fmtN v d

-- 有効数字 k 桁の整数 n と 10 の指数 e（|v| ≈ n × 10^(e − k + 1)）
digitsOf :: Int -> Double -> (Integer, Int)
digitsOf k v
  | n1 >= top = (n1 `div` 10, e1 + 1)
  | otherwise = (n1, e1)
  where
    a = toRational (abs v)
    top = 10 ^ k :: Integer
    pick e = (floor (a / (10 ^^ (e - k + 1)) + 1 / 2) :: Integer, e)
    e0 = floor (logBase 10 (abs v)) :: Int
    (n1, e1) = case pick e0 of
      (n, e) | n >= top -> pick (e + 1)
             | n < top `div` 10 -> pick (e - 1)
             | otherwise -> (n, e)

-- 有効数字 k 桁に丸めた数（JavaScript の +v.toPrecision(k)）
roundPrec :: Int -> Double -> Double
roundPrec k v
  | not (isFin v) || v == 0 = 0
  | otherwise = let (n, e) = digitsOf k v in signum v * fromRational (fromIntegral n * 10 ^^ (e - k + 1))

-- 目もりの数字（有効数字 3 桁、小数 2 桁まで。うしろの 0 は書かない）
tickN :: Double -> String
tickN v = if '.' `elem` s then dropEnd (== '.') (dropEnd (== '0') s) else s
  where s = fmtN (roundPrec 3 v) 2
        dropEnd p = reverse . dropWhile p . reverse

secs :: Float -> Double                       -- 1 フレームの長さ（長すぎるときは 0.05 秒で切る）
secs dt = clampv (realToFrac dt) 0 0.05

onOff :: Bool -> String
onOff b = if b then "on" else "off"

-- ---- 種つきの乱数（mulberry32。同じ種なら毎回同じ列 → 同じ結果をくり返せる。p5.js 版と同じ列）
-- 状態は 32 ビットの数で、1 回引くごとに決まった数 rngStep だけ進む。だから k 回先の値へ直接とべる
rngStep :: Word32
rngStep = 0x6d2b79f5

seedOf :: Int -> Word32                       -- 種 s → はじめの状態（0 なら 1）
seedOf s = let w = fromIntegral s in if w == 0 then 1 else w

uniAt :: Word32 -> Int -> Double              -- 状態 s から k 番目（0 から数える）の 0〜1 の一様乱数
uniAt s k =
  let a = s + rngStep * fromIntegral (k + 1)
      t1 = (a `xor` (a `shiftR` 15)) * (a .|. 1)
      t2 = t1 `xor` (t1 + (t1 `xor` (t1 `shiftR` 7)) * (t1 .|. 61))
  in fromIntegral (t2 `xor` (t2 `shiftR` 14)) / 4294967296

-- 状態 s から k 番目の標準正規乱数（ボックス–ミュラー法。1 つに一様乱数を 2 つ使う）
gaussAt :: Word32 -> Int -> Double
gaussAt s k = sqrt (-2 * log (1 - uniAt s (2 * k))) * cos (2 * pi * uniAt s (2 * k + 1))

-- 乱数を順に引く計算（p5.js 版で rnd() を呼ぶ順をそのまま書ける）
newtype R a = R { runR :: Word32 -> (a, Word32) }

instance Functor R where
  fmap f (R g) = R (\s -> case g s of (a, !s') -> (f a, s'))

instance Applicative R where
  pure a = R (\s -> (a, s))
  R f <*> R g = R (\s -> case f s of (h, !s1) -> case g s1 of (a, !s2) -> (h a, s2))

instance Monad R where
  R g >>= k = R (\s -> case g s of (a, !s1) -> runR (k a) s1)

withSeed :: Int -> R a -> a                   -- 種 s から始めて結果だけ
withSeed s m = fst (runR m (seedOf s))

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\s -> (uniAt s 0, s + rngStep))

randnV :: Int -> R Vec                        -- 標準正規乱数を n 個
randnV n = R (\s -> (U.generate n (gaussAt s), s + 2 * fromIntegral n * rngStep))

rndInt :: Int -> R Int                        -- 0〜n−1 の整数
rndInt n = fmap (\u -> min (n - 1) (floorI (u * i2d n))) rnd

mapR :: (a -> R b) -> [a] -> R [b]            -- 前から順に引いて、結果を集める
mapR f = go []
  where go acc xs = case xs of
          [] -> pure (reverse acc)
          (x : rest) -> f x >>= \y -> y `seq` go (y : acc) rest

shuffled :: Int -> R [Int]                    -- 0〜n−1 をでたらめに並べる（後ろから順に入れかえる）
shuffled n = go (n - 1) (U.generate n id)
  where go i a | i <= 0 = pure (U.toList a)
               | otherwise = rndInt (i + 1) >>= \j -> go (i - 1) (a U.// [(i, a U.! j), (j, a U.! i)])

-- ---- 統計の小さな道具
dotV :: Vec -> Vec -> Double
dotV a b = U.foldl' (+) 0 (U.zipWith (*) a b)

-- ---- 線形代数の小さな道具
-- 連立 1 次方程式 A x = b（ピボットつきのガウスの消去法）。解けないときは Nothing
solveLin :: Mat -> Vec -> Maybe Vec
solveLin a b = fmap back (down 0 (V.zipWith U.snoc a (U.convert b)))
  where
    n = U.length b
    down c m
      | c >= n = Just m
      | abs (ixM m p c) < 1e-10 = Nothing
      | otherwise = down (c + 1) (V.imap (\i r -> if i <= c then r else clear r) m')
      where
        p = foldl' (\k i -> if abs (ixM m i c) > abs (ixM m k c) then i else k) c [c + 1 .. n - 1]
        m' = m V.// [(c, m V.! p), (p, m V.! c)]
        top = m' V.! c
        clear r = let f = ix r c / ix top c in if f == 0 then r else U.imap (\j v -> if j < c then v else v - f * U.unsafeIndex top j) r
    back m = foldl' (\x i -> x U.// [(i, foldl' (\s j -> s - ixM m i j * ix x j) (ixM m i n) [i + 1 .. n - 1] / ixM m i i)]) (U.replicate n 0) [n - 1, n - 2 .. 0]

data Fit = Fit { fB, fPred, fRes :: !Vec, fSse :: !Double }   -- 係数、予測、残差、残差の 2 乗和

-- 最小二乗法：正規方程式 XᵀX b = Xᵀy
lsFit :: Mat -> Vec -> Maybe Fit
lsFit x y = fmap make (solveLin a c)
  where
    p = maybe 0 U.length (x V.!? 0)
    cs = V.generate p (colM x)
    a = mat p p (\i j -> dotV (cs V.! i) (cs V.! j))
    c = U.generate p (\i -> dotV (cs V.! i) y)
    make b = let pr = U.convert (V.map (\r -> dotV r b) x)
                 rs = U.zipWith (-) y pr
             in Fit b pr rs (dotV rs rs)

noFit :: Int -> Fit                           -- 解けなかったときの代わり（係数はすべて 0）
noFit n = Fit (U.replicate 8 0) (U.replicate n 0) (U.replicate n 0) 0

-- ---- 合成の評価データ：12 個のカップ × 10 組のことば × 30 人（この教材で決めた模型。人についての事実ではない）
data Cup = Cup { cForm, cColr, cMat :: !Int } deriving Eq   -- 形 0 丸い・1 まっすぐ・2 角ばった、色 0 淡い・1 深い、素材 0 土もの・1 ガラス

cupOf :: Int -> Cup                           -- カップの番号 0〜11 → 形・色・素材
cupOf o = Cup (o `div` 4) ((o `div` 2) `mod` 2) (o `mod` 2)

-- 植えた答え：12 個のカップの (温かみ, はなやかさ)。それぞれ平均 0・分散 1、たがいに無相関
cupTruth :: Pts
cupTruth = U.generate 12 one
  where
    one o = let Cup f c m = cupOf o
            in ((at' [1, 0, -1] f 0 + 0.8 * at' [1, -1] m 0) / sqrt (2 / 3 + 0.64), (at' [0.5, -1, 0.5] f 0 + at' [-1, 1] c 0) / sqrt (0.5 + 1))

-- ---- 地図づくり（多次元尺度構成法）の道具
meanP :: Pts -> P2
meanP p = (meanV (U.map fst p), meanV (U.map snd p))

centred :: Pts -> Pts
centred p = let (mx, my) = meanP p in U.map (\(a, b) -> (a - mx, b - my)) p

-- 植えた地図：12 個のカップの本当の場所 (温かみ, はなやかさ)（少しだけ不規則にずらす）
cupPlaces :: Pts
cupPlaces = centred (U.imap (\i (a, b) -> (a + 0.6 * (uniAt s (2 * i) - 0.5), b + 0.9 * (uniAt s (2 * i + 1) - 0.5))) cupTruth)
  where s = seedOf 77

-- ---- カップの絵（gloss にはグラデーションがないので、細いたての帯を並べて丸みを出す）
drawCup :: Int -> Float -> Float -> Float -> Picture   -- カップ o を、中心 (x, y)、高さ s で
drawCup o x y s = Translate x y (Scale s s (fromMaybe Blank (cupPics V.!? (2 * o + (if s < 36 then 0 else 1)))))

cupPics :: V.Vector Picture                   -- 12 個 ×（小さい絵・大きい絵）。1 度だけ作って使い回す
cupPics = V.fromList [ cupShape 1 big (cupOf o) | o <- [0 .. 11], big <- [False, True] ]

cupShape :: Float -> Bool -> Cup -> Picture   -- 高さ 1 のカップ
cupShape al big (Cup form colr mt) = Pictures ([ rgba (80, 66, 40) 0.16 (ellP 0.04 (bot + 0.02) (bw + 0.14) 0.05), handle, body ] ++ [ shine | big ] ++ [rim])
  where
    rgba c a p = Color (colA (255 * a * al) c) p
    white = (255, 255, 255)
    b = if colr == 0 then (219, 178, 104) else (122, 52, 90)
    lite = mixCol b (255, 250, 235) 0.42
    dark = mixCol b (30, 22, 26) 0.38
    tw = at' [0.44, 0.33, 0.45] form 0.4
    bw = at' [0.2, 0.31, 0.27] form 0.3
    top = -0.36
    bot = 0.42
    rh = if form == 2 then 0.07 else 0.085
    strokeU w ps = Pictures (zipWith (thickLine w) ps (drop 1 ps))
    -- 取っ手（角ばったカップには、ない）
    handle = case form of
      0 -> hCol (strokeU 0.075 [ (0.42 + 0.15 * cos t * cos 0.2 - 0.17 * sin t * sin 0.2, -0.08 + 0.15 * cos t * sin 0.2 + 0.17 * sin t * cos 0.2) | k <- [0 .. 14 :: Int], let t = -1.9 + 4.1 * i2f k / 14 ])
      1 -> hCol (strokeU 0.045 [(tw - 0.01, -0.22), (tw + 0.17, -0.18), (tw + 0.13, 0.18), (tw - 0.02, 0.2)])
      _ -> Blank
    hCol = if mt == 1 then rgba (mixCol b white 0.35) 0.75 else rgba (mixCol b dark 0.35) 1
    -- 胴の輪郭（どの形も、へこみのない多角形）
    outline = case form of
      0 -> let side = [ (bez3 (-tw) (-tw - 0.02) (-bw - 0.13) (-bw) u, bez3 top 0.12 (bot - 0.02) bot u) | k <- [0 .. 10 :: Int], let u = i2f k / 10 ]
           in side ++ reverse [ (negate u, v) | (u, v) <- side ]
      1 -> [(-tw, top)] ++ [ (bw * (2 * u - 1), bot + 0.1 * u * (1 - u)) | k <- [0 .. 8 :: Int], let u = i2f k / 8 ] ++ [(tw, top)]
      _ -> [(-tw, top), (-bw, bot), (-bw * 0.45, bot + 0.035), (bw * 0.45, bot + 0.035), (bw, bot), (tw, top)]
    bez3 p0 p1 p2 p3 u = let w = 1 - u in w * w * w * p0 + 3 * w * w * u * p1 + 3 * w * u * u * p2 + u * u * u * p3
    clipBand x0 x1 = clipHalf (\(u, _) -> u - x0) . clipHalf (\(u, _) -> x1 - u)
    shades = if big then 14 else 5 :: Int
    body
      | mt == 0 = Pictures ([ rgba (clayAt ((i2d k + 0.5) / i2d shades)) 1 (Polygon (clipBand (xs k) (if al < 1 then xs (k + 1) else tw + 1) outline)) | k <- [0 .. shades - 1] ] ++ facets ++ [ Pictures (speckles ++ [glaze]) | big ])
      | otherwise = Pictures (rgba b 0.38 (Polygon outline) : [ rgba b a (Polygon (clipBand x0 x1 outline)) | (x0, x1, a) <- [(-1, -tw * 0.86, 0.34), (-1, -tw * 0.7, 0.2), (tw * 0.6, 1, 0.16), (tw * 0.78, 1, 0.26), (tw * 0.9, 1, 0.3)] ] ++ facets)
    xs k = -tw + 2 * tw * i2f k / i2f shades
    clayAt u                                  -- 土もの：左のふちから、明るい所、もとの色、暗い右へ
      | u < 0.3 = mixCol (mixCol b dark 0.35) lite (u / 0.3)
      | u < 0.62 = mixCol lite b ((u - 0.3) / 0.32)
      | otherwise = mixCol b dark ((u - 0.62) / 0.38)
    facets
      | form /= 2 = []
      | otherwise = [ rgba c 0.2 (Polygon [(k * tw, top), (k * tw * 0.45, top), (k * bw * 0.45, bot + 0.035), (k * bw, bot)]) | (k, c) <- [(-1, white), (1, (30, 15, 25))] ]
    speckles = [ rgba dark 0.5 (rectTL u v 0.014 0.012) | i <- [0 .. 25 :: Int], let u = -0.44 + 0.88 * fract (i2f i * 0.618034), let v = top + 0.06 + 0.7 * fract (i2f i * 0.754877), abs u < tw - (tw - bw) * ((v - top) / (bot - top)) - 0.02 ]
    glaze = rgba (mixCol lite white 0.3) 0.55 (Polygon (clipHalf (\(_, v) -> top + 0.11 - v) outline))
    shine = if mt == 1 then rgba white 0.7 (Polygon [(-tw * 0.72, top + 0.1), (-tw * 0.55, top + 0.1), (-bw * 0.62, bot - 0.1), (-bw * 0.8, bot - 0.1)]) else Blank
    ring' = if form == 2 then [(-tw, top), (-tw * 0.45, top - rh), (tw * 0.45, top - rh), (tw, top), (tw * 0.45, top + rh), (-tw * 0.45, top + rh)] else ellPts 0 top tw rh
    rim = Pictures [ (if mt == 1 then rgba (mixCol b white 0.6) 0.55 else rgba (mixCol b (20, 14, 16) 0.55) 1) (Polygon ring')
                   , (if mt == 1 then rgba (mixCol b white 0.25) 1 else rgba lite 1) (strokeU 0.022 (ring' ++ take 1 ring')) ]

-- へこみのない多角形を、f >= 0 の側だけに切る
clipHalf :: (Point -> Float) -> [Point] -> [Point]
clipHalf f ps = concat (zipWith edge ps (drop 1 ps ++ take 1 ps))
  where
    edge p@(x0, y0) q@(x1, y1)
      | a >= 0 && b >= 0 = [p]
      | a >= 0 = [p, cut]
      | b >= 0 = [cut]
      | otherwise = []
      where { a = f p; b = f q; t = a / (a - b); cut = (x0 + (x1 - x0) * t, y0 + (y1 - y0) * t) }

ellPts :: Float -> Float -> Float -> Float -> [Point]   -- だ円の輪郭
ellPts cx cy rx ry = [ (cx + rx * cos t, cy + ry * sin t) | k <- [0 .. 23 :: Int], let t = 2 * pi * i2f k / 24 ]

ellP :: Float -> Float -> Float -> Float -> Picture     -- 塗ったただ円
ellP cx cy rx ry = Polygon (ellPts cx cy rx ry)

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

unitPos :: Double -> Double -> Double -> Float
unitPos v a b = d2f (clampv ((v - a) / (b - a)) (-0.02) 1.02)

gX, gY :: G -> Double -> Float
gX g v = gx g + unitPos v (gx0 g) (gx1 g) * gw g
gY g v = gy g + gh g - unitPos v (gy0 g) (gy1 g) * gh g

-- ---- 名札の置き場所をさがす道具（重なりがいちばん小さい所へ。乱数なし）
type Box = (Float, Float, Float, Float)       -- 左上 (x, y)、幅、高さ

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env ps = Translate (negate (envW env) / 2) (envH env / 2) (Scale 1 (-1) (Pictures (Color (col paperC) (rectTL 0 0 (envW env) (envH env)) : ps)))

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

mousePos :: Env -> (Float, Float)             -- p5.js の mouseX, mouseY
mousePos env = let (mx, my) = envMouse env in (mx + envW env / 2, envH env / 2 - my)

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

legSq, legLn, legDot :: RGB -> Float -> Float -> String -> Picture   -- 凡例：四角・線・丸のしるしと名前
legSq c x y s = Pictures [Color (col c) (rectTL x (y - 11) 11 11), txt 14 c (x + 17) y s]
legLn c x y s = Pictures [Color (col c) (rectTL x (y - 7) 16 3), txt 14 c (x + 22) y s]
legDot c x y s = Pictures [Color (col c) (circleAt (x + 5) (y - 5) 11), txt 14 c (x + 17) y s]

circleAt :: Float -> Float -> Float -> Picture -- 中心 (x, y)、直径 d の円
circleAt x y d = Translate x y (disc (max 0 d / 2))

ringAt :: Float -> Float -> Float -> Float -> Picture   -- 直径 d、太さ wt の輪
ringAt x y d wt = Translate x y (ring (max 0 d / 2) wt)

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

sheetBox :: Float -> Float -> Float -> Float -> Picture -- 標本カード（うすい影と、紙の色の四角）
sheetBox x y w h = Pictures [Color (colA 26 (120, 104, 70)) (rectTL (x + 3) (y + 4) w h), Color (col sheetC) (rectTL x y w h), Color (col ruleC) (frameTL 1 x y w h)]

dashLine :: Float -> (Float, Float) -> (Float, Float) -> Picture  -- 点線（線 5、すき間 5）
dashLine wt (x1, y1) (x2, y2) = Pictures [ lineW wt (p s) (p (min l (s + 5))) | l > 0, s <- takeWhile (< l) (iterate (+ 10) 0) ]
  where
    l = dist2 (x1, y1) (x2, y2)
    p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)

-- 矢印（太さ sw、先の大きさ hs）
arrowTo :: Float -> Float -> (Float, Float) -> (Float, Float) -> Picture
arrowTo sw hs0 (x1, y1) (x2, y2)
  | not (l > 1) = Blank
  | otherwise = Pictures [ lineW sw (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
                         , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ]
  where
    l = dist2 (x1, y1) (x2, y2)
    hs = min hs0 l
    ux = (x2 - x1) / l
    uy = (y2 - y1) / l

-- 縁どりのある円（中心 (x, y)、直径 d、縁の太さ wt）
dotRing :: Float -> RGB -> RGB -> Float -> Float -> Float -> Picture
dotRing wt edge inside x y d = Pictures [Color (col inside) (circleAt x y d), Color (col edge) (ringAt x y d wt)]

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
drawSelfTest env rs = txtR 14 (if all snd rs then mossC else badC) (envW env - 32) (envH env - 16) (selfTestLine rs)
