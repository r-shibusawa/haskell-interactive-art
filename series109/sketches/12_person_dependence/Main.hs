-- ============================================
-- 12 人が変わると当たらない ─ からだの信号（心拍・皮ふの電気・呼吸）から「しずかな場面」か「起きぐあいの高い場面」かをあてる
-- 同じ人の別の記録ならよく当たる。でも、はじめての人では下がる。ふだんの値が、人によってちがうから
-- 1 同じ人の記録で学ぶ　2 はじめての人　3 はじめての人 + 個人の基準で直す　← →（クリック） 人をえらぶ　↑↓ 個人差の大きさ　N 別の 10 人　A 自動　R 最初から　S 保存
-- （合成の信号。あてているのは場面の「起きぐあい」で、気持ちの種類ではない。あて方は k 近傍法：近い 5 つの多数決）
-- ============================================
module Main (main) where

import Art hiding (Path, label)
import qualified Art as A
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl', nub, sortBy, transpose)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Ord (comparing)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

nPer, nTry :: Int                             -- ★ 合成の人の数、1 人の記録の数（半分ずつ 2 つの場面）
nPer = 10
nTry = 40

base, spread, rise, noise :: [Double]         -- 心拍 [回/分]、皮ふ [μS]、呼吸 [回/分] の ふだん・個人差・上がり方・1 回ごとのゆれ
base = [70, 6, 15]
spread = [9, 1.9, 2.4]
rise = [9, 1.5, 2.6]
noise = [5, 0.8, 1.5]

pcol :: Int -> RGB                            -- 人の色
pcol p = at' [(255, 192, 96), (255, 134, 116), (150, 204, 242), (190, 160, 232), (150, 224, 180), (255, 170, 200), (240, 230, 140), (130, 200, 200), (230, 150, 90), (170, 180, 255)] p cream

modes :: [(String, RGB)]                      -- 3 つの学び方
modes = [("same person, other records", okc), ("a new person", coral), ("new person + own baseline", amberc)]

data E3 = E3 !Double !Double !Double          -- 3 つの信号

data Rec = Rec { rP, rY, rHalf :: !Int, rX, rZ :: !E3 }    -- 人、場面（1 = 起きぐあいが高い）、前半 0・後半 1、信号、自分のふだんとの差

data Score = Score { ans :: [[(Rec, Bool)]], by :: [Double], total :: Double }    -- 人ごとの答え（記録, 当たり）、人ごとの割合、全体

data World = World { autoOn :: !Bool, mode, who :: !Int, gap :: !Double, seed :: !Int, tm :: !Double, dat :: [Rec], acc :: [Score] }

main :: IO ()
main = runSketch (sketch "109-12 A new person" startW)
  { skBack = col night
  , skStart = \_ -> printSelfTest selfTest >> pure startW
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = \env w -> view env (duskBg env : draw env w)
  , skEvent = event }

startW :: World
startW = build (World True 0 0 1 1 0 [] [])

build :: World -> World
build w = w { dat = d, acc = map (judge d) [0, 1, 2] }
  where d = people (seed w) (gap w)

e3 :: [Double] -> E3
e3 v = E3 (at' v 0 0) (at' v 1 0) (at' v 2 0)

un3 :: E3 -> [Double]
un3 (E3 a b c) = [a, b, c]

standard :: [[Double]] -> [Double] -> [Double]    -- 平均を引いて、標準偏差でわる（rows から平均と標準偏差を作る）
standard rows = \v -> zipWith3 (\q m s -> (q - m) / s) v ms ss
  where cs = transpose rows
        ms = map meanOf cs
        ss = [ sqrt (varOf c + 1e-9) | c <- cs ]

-- 10 人分の合成の信号。rest は「何もしていないとき」の 12 回（基準を作るためだけに使う）
people :: Int -> Double -> [Rec]
people sd g = concat (withSeed (sd * 419 + 12) (mapM person [0 .. nPer - 1]))
  where
    person p = do
      mu <- mapM (\(b, s) -> (\z -> b + g * s * clampv z (-2) 2) <$> randn) (zip base spread)
      up <- mapM (\r -> (r *) <$> rndRange 0.75 1.25) rise
      let one s = mapM (\(m, u, q) -> (\z -> m + s * u + q * z) <$> randn) (zip3 mu up noise)
      rest <- replicateR 12 (one 0)
      tr <- mapM (\i -> (,) i <$> one (i2d (i `mod` 2))) [0 .. nTry - 1]
      let own = standard rest
      pure [ Rec p (i `mod` 2) (if i < nTry `div` 2 then 0 else 1) (e3 x) (e3 (own x)) | (i, x) <- tr ]

-- 近い 5 つの多数決（単位をそろえるために、学習データの平均と標準偏差でわる）
knn :: (Rec -> E3) -> [Rec] -> [Rec] -> [Int]
knn f tr te = map guess te
  where
    sc = e3 . standard (map (un3 . f) tr) . un3 . f
    ts = [ (sc e, rY e) | e <- tr ]
    guess e = if sum (map snd (foldl' (put (sc e)) [] ts)) >= 3 then 1 else 0
    put (E3 a b c) best (E3 p q r, y) =
      let !d = (p - a) * (p - a) + (q - b) * (q - b) + (r - c) * (r - c)
      in if length best < 5 || d < maybe 0 fst (listToMaybe (drop 4 best)) then take 5 (ins d y best) else best
    ins d y bs = let (u, v) = span ((<= d) . fst) bs in u ++ (d, y) : v

trainOf, testOf :: [Rec] -> Int -> Int -> [Rec]    -- 学び方 m で、人 p をあてるときの、学ぶ記録と、あてる記録
trainOf d m p = if m == 0 then [ e | e <- d, rP e == p, rHalf e == 0 ] else [ e | e <- d, rP e /= p ]
testOf d _ p = [ e | e <- d, rP e == p, rHalf e == 1 ]

judge :: [Rec] -> Int -> Score                -- 1 人ずつ：前半か他人で学び、その人の後半をあてる
judge d m = Score as bs (meanOf bs)
  where as = [ [ (e, a == rY e) | (e, a) <- zip te (knn (sig m) (trainOf d m p) te) ] | p <- [0 .. nPer - 1], let te = testOf d m p ]
        bs = [ meanOf [ if ok then 1 else 0 | (_, ok) <- a ] | a <- as ]

sig :: Int -> Rec -> E3                       -- 学び方 3 だけ、自分のふだんとの差を使う
sig m = if m == 2 then rZ else rX

step :: Double -> World -> World
step dt w | not (autoOn w) = w
          | tm w + dt > 3.6 = let m = (mode w + 1) `mod` 3 in w { tm = 0, mode = m, who = if m == 0 then (who w + 3) `mod` nPer else who w }
          | otherwise = w { tm = tm w + dt }

draw :: Env -> World -> [Picture]
draw env w =
  [ hudTitle env "A new person: signals of the body and personal differences"
      ("1-3 way of learning   LEFT RIGHT person " ++ show (who w + 1) ++ "   UP DOWN size of personal differences " ++ fmtN (gap w) 1 ++ "   N other 10 people   A auto   R restart   S save")
  , plotAxes g (if m == 2 then "heart rate (difference from own usual, in SD)" else "heart rate [beats/min]") (if m == 2 then "skin conductance (difference from own usual)" else "skin conductance [uS]") (tk gx0' gx1' 4) (tk gy0' gy1' 3)
  , Pictures [ if rY e == 1 then dot c x y 9 else ringAt 1.8 c x y 8
             | e <- dat w, not (rP e == who w && rHalf e == 1), let { (x, y) = xy e; c = mixCol panelc (pcol (rP e)) (if used e then 0.85 else 0.17) } ]
  , Pictures [ Pictures [glowAt x y 20 (if ok then okc else badc) 0.55, if rY e == 1 then dot cream x y 12 else ringAt 2.5 cream x y 11, if ok then Blank else Pictures [seg 3 badc (x - 9) (y - 9) (x + 9) (y + 9), seg 3 badc (x - 9) (y + 9) (x + 9) (y - 9)]]
             | (e, ok) <- at' (ans (scoreOf m)) (who w) [], let (x, y) = xy e ]
  , note "filled = high arousal, ring = quiet, colour = person (faint: not used)" 40 ly dimc 14 L
  , note ("white = records to guess (last 20 of person " ++ show (who w + 1) ++ ").  green glow = right, x = wrong") 40 (ly + 22) cream 14 L
  , noteFit (at' ["Learns from the first 20 records of this same person: knows the usual values", "Learns from the other 9: 'usual' of this person may look 'high' for others", "12 records at rest turn values into 'difference from my usual': two clear groups"] m "") 40 (ly + 50) amberc 14 L (wd - 6)
  , noteFit "A baseline needs help and time of the person: ask for consent before measuring" 40 (ly + 74) dimc 14 L (wd - 6)
  -- ---- 右：3 つの学び方の成績
  , Pictures [ Pictures [ note (show (k + 1) ++ " " ++ nm) x0 (y + 8) (if on then cream else dimc) (if on then 16 else 14) L, boxR 255 7 linec x0 (y + 16) rw 14, boxR (if on then 255 else 130) 7 c x0 (y + 16) (rw * d2f (total a)) 14, note (show (jsRound (100 * total a)) ++ " %") (x0 + rw) (y + 8) (if on then cream else dimc) 17 R ]
             | (k, ((nm, c), a)) <- ixs (zip modes (acc w)), let { y = 116 + i2f k * 52; on = k == m } ]
  , dashSeg 1.5 cream (x0 + rw / 2) 126 (x0 + rw / 2) 254, note "by chance 50 %" (x0 + rw / 2) 272 dimc 14 C
  -- ---- 右下：人ごと
  , note "by person (green 1, coral 2, amber 3)" x0 (y3 - 10) cream 14 L
  , Pictures [ Pictures (
      [ if sel then boxR 26 8 (255, 255, 255) (x0 - 8) y (rw + 16) rh else Blank, lampCol (x0 + 12) (y + rh * 0.48) (rh * 0.62) (if sel then 0.8 else -0.8) (if sel then secs env else 0) (pcol p)
      , note ("person " ++ show (p + 1)) (x0 + 34) (y + rh * 0.62) (if sel then cream else dimc) 14 L, seg 2 linec (px 0) (y + rh / 2) (px 1) (y + rh / 2) ]
      ++ [ dotA (if k == m then 255 else 120) c (px (at' (by a) p 0)) (y + rh / 2 + (i2f k - 1) * 5) (if k == m then 12 else 8) | (k, ((_, c), a)) <- ixs (zip modes (acc w)) ])
             | p <- [0 .. nPer - 1], let { y = y3 + i2f p * rh; sel = p == who w } ]
  , note "0 %" (px 0) (y3 + rh * i2f nPer + 16) dimc 14 C, note "100 %" (px 1) (y3 + rh * i2f nPer + 16) dimc 14 C
  , autoBadge env (autoOn w), drawSelfTest env ]
  where
    m = mode w
    scoreOf k = at' (acc w) k (Score [] [] 0)
    wd = envW env * 0.5
    pad f = let { vs = map (f . un3 . sig m) (dat w); lo = minOf vs; hi = maxOf vs; d = (hi - lo) * 0.06 } in (lo - d, hi + d)
    (gx0', gx1') = pad (\v -> at' v 0 0)
    (gy0', gy1') = pad (\v -> at' v 1 0)
    g = G 84 124 (wd - 60) (envH env - 344) gx0' gx1' gy0' gy1'
    tk a b n = nub [ i2d (jsRound (a + (b - a) * (i2d i + 0.5) / i2d (n + 1))) | i <- [0 .. n :: Int] ]
    xy e = let E3 a b _ = sig m e in (gX g a, gY g b)
    used e = if m == 0 then rP e == who w && rHalf e == 0 else rP e /= who w
    ly = gy g + gh g + 60
    x0 = wd + 80
    rw = envW env - x0 - 40
    y3 = 318
    rh = min 38 ((envH env - y3 - 70) / i2f nPer)
    px v = x0 + 116 + (rw - 140) * d2f v

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Ch 's' -> saveSvg "person_dependence" env (view env (duskBg env : draw env w)) >> pure w
  Ch 'a' -> pure w { autoOn = not (autoOn w) }
  Ch 'r' -> pure startW
  Ch c | c >= '1' && c <= '3' -> pure w { mode = fromEnum c - 49, autoOn = False }
  ArrL -> pure w { who = (who w + nPer - 1) `mod` nPer, autoOn = False }
  ArrR -> pure w { who = (who w + 1) `mod` nPer, autoOn = False }
  ArrU -> pure (build w { gap = min 3 (i2d (jsRound (gap w * 5 + 1)) / 5) })
  ArrD -> pure (build w { gap = max 0 (i2d (jsRound (gap w * 5 - 1)) / 5) })
  Ch 'n' -> pure (build w { seed = seed w + 1 })
  _ | Just _ <- clickOf env ev -> pure w { who = (who w + 1) `mod` nPer, autoOn = False }
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 2 番の学び方で、いちばん当たらない人をさがそう。その人のふだんの値は、ほかの人とどうちがう？
-- 2. ↓ で個人差を 0 にすると、2 番の成績はどうなる？　↑ で大きくすると？
-- 3. 「95 % 当たる装置です」と書いてあったら、1〜3 のどの学び方で調べた数か、聞いてみよう
-- 4. ★ 個人の基準がまちがっていた（きんちょうしたまま測った）ら？　rest の one 0 を one 0.5 にしてためそう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("同じ人の別の記録なら、9 割以上当たる", w > 0.9 && w <= 1)
  , ("はじめての人では、はっきり下がる（12 ポイント以上）", n < w - 0.12)
  , ("それでも、当てずっぽう（50 %）よりは当たる", n > 0.58)
  , ("個人の基準で直すと、はじめての人でも上がる（8 ポイント以上）", c > n + 0.08)
  , ("個人差を 0 にすると、はじめての人でも同じ人とほぼ同じくらい当たる", abs (z0 - z1) < 0.05 && z1 > 0.9)
  , ("学ぶデータに、あてる記録は 1 つも入っていない。場面は半分ずつ", length d == 400 && length t == 20 && length r == 360 && sum (map rY t) == 10 && all ((/= 3) . rP) r)
  , ("同じ種なら、同じ 10 人", hash d == hash (people 1 1) && hash d /= hash (people 2 1)) ]
  where
    mean g m = meanOf [ total (judge (people s g) m) | s <- [1 .. 4] ]
    (w, n, c) = (mean 1 0, mean 1 1, mean 1 2)
    (z0, z1) = (mean 0 0, mean 0 1)
    d = people 1 1
    t = testOf d 1 3
    r = trainOf d 1 3
    hash = intHash . map (un3 . rX)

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
