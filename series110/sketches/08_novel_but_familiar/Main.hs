-- ============================================
-- 08 新しすぎず、古すぎず ─ 見なれた形はほっとする。でも、見なれすぎると退屈。見たことのない形は目をひく。でも、離れすぎるととまどう。
-- 模型：好み = 典型らしさ × 新しさ。見なれた形からの離れぐあい d で、典型らしさ = e^(−d²/2σ²)、新しさ = 1 − e^(−d²/2τ²)。山の場所は式で解ける：d*² = 2τ²·ln(1 + σ²/τ²)
-- 形を見るたびに「見なれた形」が、その形のほうへ少し動く（慣れ）。だから、好みの山も動く。同じ変わった形を見続けると、はじめは好みが上がり、やがて下がる。
-- この「中くらいがよい」という考え（逆 U 字）は、バーラインの本（1971）で有名になったが、その後の研究の結果は一致していない。ここは模型の世界の話。
-- M 見せ方　↑↓ 慣れる速さ　← → 新しさの感じやすさ　クリック その形を見る　A 自動　R 最初から　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST)
import Data.List (foldl')
import Data.Maybe (fromMaybe)
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

sig8 :: Double                                -- ★ 典型らしさの広がり σ
sig8 = 0.42

gap8 :: P2 -> P2 -> Double                    -- 離れぐあい
gap8 (a, b) (c, d) = hypot (a - c) (b - d)

typical :: Double -> Double
typical d = exp (negate (d * d) / (2 * sig8 * sig8))

novel :: Double -> Double -> Double
novel d tau = 1 - exp (negate (d * d) / (2 * tau * tau))

peakAt :: Double -> Double                    -- 好みがいちばん高くなる離れぐあい
peakAt tau = sqrt (2 * tau * tau * log (1 + (sig8 * sig8) / (tau * tau)))

likeAt :: Double -> Double -> Double          -- 好み = 典型らしさ × 新しさ（山の高さを 1 にそろえる）
likeAt tau = \d -> (typical d * novel d tau) / top
  where p = peakAt tau
        top = typical p * novel p tau

getUsed :: Double -> P2 -> P2 -> P2           -- 見るたびに、見なれた形が x のほうへ割合 eta だけ動く
getUsed eta (a, b) (x, y) = (a + eta * (x - a), b + eta * (y - b))

-- 好みがいちばん高い形（輪の上のどこか。前に見た形 from から遠すぎず、右上へ少しひいき）
bestPlace :: P2 -> Double -> P2 -> P2
bestPlace home tau from = snd (foldl' keep (-9, from) [ (i2d i / 40, i2d j / 40) | i <- [0 .. 40], j <- [0 .. 40] ])
  where keep (!bv, b) q@(u, v) = let e = f (gap8 q home) - 0.15 * max 0 (gap8 q from - 0.4) + 0.03 * (u + 0.6 * v) in if e > bv then (e, q) else (bv, b)
        f = likeAt tau

lamp8 :: P2 -> Lamp                           -- 地図の場所 → ランプ（よこ：丸い → とがった、たて：淡い → 深い）
lamp8 (u, v) = lampOfU (U.fromList [1 - u, 0.15 + 0.75 * u, 0.35 + 0.4 * u, v, 0.9, 0.85])

data World = World { wTau, wEta :: !Double, wHome, wSeen, wGlide :: !P2, wStart :: !(Maybe P2), wHist :: [Double], wWay, wN :: !Int, wClock :: !Double, wAuto :: !Bool }

start8 :: World
start8 = fresh8 (World 0.2 0.12 (0, 0) (0, 0) (0, 0) Nothing [] 0 0 0 True)

fresh8 :: World -> World
fresh8 w = w { wHome = home, wGlide = home, wStart = if way then Nothing else Just odd1, wSeen = seen, wHist = [likeAt (wTau w) (gap8 seen home)], wN = 0, wClock = 0 }
  where home = (0.22, 0.3)
        odd1 = (0.9, 0.78)
        way = wWay w == 1
        seen = if way then bestPlace home (wTau w) home else odd1

see8 :: P2 -> World -> World                  -- 形 q を 1 回見る
see8 q w = w { wSeen = q, wHome = home, wN = wN w + 1, wHist = forceList (drop (length h - 40) h) }
  where home = getUsed (wEta w) (wHome w) q
        h = wHist w ++ [likeAt (wTau w) (gap8 q home)]

main :: IO ()
main = runSketch (sketch "110-08 Novel but familiar" start8)
  { skBack  = col walnutC
  , skStart = \_ -> printSelfTest selfTest >> pure start8
  , skStep  = \_ dt w -> pure (step (secs dt) w)
  , skDraw  = draw
  , skEvent = event }

step :: Double -> World -> World
step dt w0 = v { wGlide = (go (fst (wGlide v)) (fst (wHome v)), go (snd (wGlide v)) (snd (wHome v))) }
  where
    w = w0 { wClock = wClock w0 + dt }
    go a b = a + (b - a) * follow 5 dt
    v | not (wAuto w && wClock w > 0.75) = w
      | wN w >= 26 = fresh8 w { wWay = 1 - wWay w }
      | otherwise = see8 (if wWay w == 1 then bestPlace (wHome w) (wTau w) (wSeen w) else fromMaybe (wSeen w) (wStart w)) w { wClock = 0 }

mapSize :: Env -> Float
mapSize env = min (envH env - 190) (envW env * 0.42)

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Not too new, not too old: the peak of liking moves as you get used to it"
      ("M: way (" ++ (if wWay w == 1 then "always the favourite" else "same form again") ++ ")   up/down: speed of getting used (" ++ fmtN (wEta w) 2 ++ ")   left/right: taste for the new (tau = " ++ fmtN (wTau w) 2 ++ ")   click: look at that form   A: auto " ++ onOff (wAuto w) ++ "   R: restart   S: save")
  , drawMap w 32 128 s
  , drawTwo w x2 128 w2 (envH env * 0.3)
  , drawPlots w x2 y3 w2 (envH env - y3 - 86)
  , footNote env "Our own model. Liking need not have this shape (it depends on people, things and places)"
  , drawSelfTest env selfTest ]
  where s = mapSize env
        x2 = 72 + s
        w2 = envW env - x2 - 32
        y3 = 128 + envH env * 0.3 + 46

drawMap :: World -> Float -> Float -> Float -> Picture
drawMap w x y s = Pictures
  [ txt 14 inkC x (y - 10) "map of forms (bright ring = the best distance now)"
  , imageAt 72 72 x y s s (pixelImage 72 72 1 (\i j -> px8 (mixCol (heatCol (f (gap8 ((i2d i + 0.5) / 72, 1 - (i2d j + 0.5) / 72) (wHome w)))) (30, 24, 22) 0.35)))
  , Pictures [ lampAt (lamp8 q) px (py + s * 0.075) (s * 0.16) | i <- [0 .. 4 :: Int], j <- [0 .. 4 :: Int], let { q = ((i2d i + 0.5) / 5, (i2d j + 0.5) / 5); (px, py) = place q } ]
  , Color (col sageC) (Pictures [ringAt hx hy 26 4, lineW 4 (hx - 7, hy) (hx + 7, hy), lineW 4 (hx, hy - 7) (hx, hy + 7)])
  , Color (col inkC) (ringAt sx sy (s * 0.15) 3)
  , txt 14 sageC x (y + s + 20) "+ familiar form", txt 14 inkC (x + 175) (y + s + 20) "o seen now", txtR 14 dimC (x + s) (y + s + 20) "-> pointed, up: deep" ]
  where
    f = likeAt (wTau w)
    place (u, v) = (x + d2f u * s, y + s - d2f v * s)
    (hx, hy) = place (wGlide w)
    (sx, sy) = place (wSeen w)

drawTwo :: World -> Float -> Float -> Float -> Float -> Picture
drawTwo w x y wd h = Pictures
  [ one x "the familiar form" (wGlide w) sageC
  , one (x + wd / 2 + 8) ("seen now (" ++ show (wN w) ++ " times)") (wSeen w) inkC
  , txt 14 glowC x (y + h + 22) ("distance " ++ fmtN d 2 ++ "  ->  liking " ++ fmtN (likeAt (wTau w) d) 2 ++ (if d > p + 0.02 then "  (still puzzling)" else if d < p - 0.02 then "  (already boring)" else "  (just right)")) ]
  where
    hw = wd / 2 - 8
    d = gap8 (wSeen w) (wHome w)
    p = peakAt (wTau w)
    one a t q c = Pictures [txt 14 c a (y - 10) t, wallBox (a, y, hw, h) (Just (y + h - 44)) [put (lamp8 q) (a + hw / 2) (y + h - 28) (min (hw * 0.8) (h * 0.82))]]

drawPlots :: World -> Float -> Float -> Float -> Float -> Picture
drawPlots w x y wd h = Pictures
  [ plotAxes g "distance and liking" "distance ->" [0, 0.5, 1] [0, 1]
  , drawCurve g (mixCol sageC boardC 0.25) 2 80 typical, drawCurve g (mixCol mistC boardC 0.25) 2 80 (`novel` tau), drawCurve g glowC 4 110 f
  , Color (col glowC) (dashLine 1.5 (gX g p, gY g 0) (gX g p, gY g 1)), dotAt g (col inkC) 13 d (f d)
  , txt 14 sageC (gX g 0.03) (gY g 0.84) "typical", txtR 14 mistC (gX g 1.07) (gY g 0.88) "new", txt 14 glowC (gX g p + 6) (gY g 0.5) "liking"
  , plotAxes q "times seen and liking" "times ->" [0, 10, 20, 30] [0, 1]
  , curveXY q clayC 3 (zip (map i2d [0 ..]) hist), dotAt q (col clayC) 10 (i2d (length hist - 1)) (lastOr 0 hist)
  , if wWay w == 1 then note1 (gY q 0.12) "high, but it drifts" else if length hist > 3 then note1 (gy q + 20) "up, then down" else Blank ]
  where
    gw1 = (wd - 60) / 2
    g = G (x + 26) (y + 10) gw1 h 0 1.1 0 1.08
    q = G (x + 60 + gw1) (y + 10) gw1 h 0 40 0 1.08
    tau = wTau w
    f = likeAt tau
    d = gap8 (wSeen w) (wHome w)
    p = peakAt tau
    hist = wHist w
    note1 yy = txtR 14 dimC (gx q + gw q - 8) yy

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just (KC 'm') -> pure (fresh8 w { wWay = 1 - wWay w, wAuto = True })
  Just KU -> pure (used 0.04)
  Just KD -> pure (used (-0.04))
  Just KR -> pure (taste 0.04)
  Just KL -> pure (taste (-0.04))
  Just (KC 'a') -> pure w { wAuto = not (wAuto w), wClock = 0 }
  Just (KC 'r') -> pure start8
  Just (KC 's') -> saveSvg "novel_but_familiar" env (draw env w) >> pure w
  _ -> pure (maybe w hit (clickOf env ev))
  where
    used d = fresh8 w { wEta = clampv (wEta w + d) 0.04 0.4 }
    taste d = fresh8 w { wTau = clampv (wTau w + d) 0.08 0.4 }
    s = mapSize env
    hit p@(mx, my)
      | not (inBox p (32, 128, s, s)) = w
      | otherwise = let q = (f2d ((mx - 32) / s), f2d (1 - (my - 128) / s))
                    in case wStart w of
                         Just a | gap8 a q < 0.06 -> see8 a w { wAuto = False }     -- 同じ形をもう 1 回
                         _ -> see8 q w { wStart = Just q, wHist = [], wAuto = False }

-- ---------- やってみよう ----------
-- 1. 同じ形をくり返すとき、好みがいちばん高くなるのは何回目？　↑ で慣れを速くすると？
-- 2. M で「いつも、いま好きなものを」にすると、見なれた形はどこへ動いていく？　流行に似ている？
-- 3. ← → で τ を変えると、ちょうどよい離れぐあいはどう動く？
-- 4. ★ この模型に合わない例を 1 つ考えよう（いつまでも飽きない形、一度も好きになれない形）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("好みの山の場所は、式 d* = √(2τ²·ln(1 + σ²/τ²)) と、細かくさがした結果が合う", all (\t -> let b = i2d (argMax [ likeAt t (i2d i / 2000) | i <- [0 .. 4000] ]) / 2000 in near b (peakAt t) 0.002 && b > 0.05) [0.08, 0.2, 0.4])
  , ("見なれた形そのもの（d = 0）の好みは 0、遠すぎても 0 に近い。山の高さは 1", near (f 0) 0 1e-12 && f 2.2 < 0.01 && near (f (peakAt 0.2)) 1 1e-12)
  , ("離れるほど、典型らしさは下がり、新しさは上がる", and [ typical (i2d i / 100) < typical (i2d (i - 1) / 100) && novel (i2d i / 100) 0.2 > novel (i2d (i - 1) / 100) 0.2 | i <- [1 .. 100] ])
  , ("同じ形を n 回見ると、離れぐあいは (1 − η)ⁿ 倍になる", and [ near (gap8 h x) (d0 * 0.88 ** i2d n) 1e-9 | (n, h) <- zip [1 .. 30] (drop 1 homes) ])
  , ("好みは 1 度上がって、そのあと下がる。頂上は " ++ show k ++ " 回目（式では " ++ fmtN want 1 ++ " 回）", k > 1 && k < 29 && rising (take (k + 1) v) && rising (reverse (drop k v)) && abs (i2d k - want) <= 1)
  , ("慣れると、好みの山は見た形のほうへ、見なれた形と同じだけ動く（" ++ fmtN (pb - pa) 2 ++ "）", near (pb - pa) 0.18 0.003) ]
  where
    f = likeAt 0.2
    x = (0.9, 0.78)
    homes = take 31 (iterate (\h -> getUsed 0.12 h x) (0.22, 0.3))
    d0 = gap8 (0.22, 0.3) x
    v = [ f (gap8 h x) | h <- homes ]
    k = argMax v
    want = log (peakAt 0.2 / d0) / log 0.88
    rising q = and (zipWith (<) q (drop 1 q))
    a = (0.3, 0.3)
    b = getUsed 0.3 a (0.9, 0.3)
    peakFrom h = i2d (argMax [ if u < fst h then -1 else f (gap8 (u, 0.3) h) | i <- [0 .. 1000 :: Int], let u = 0.3 + i2d i / 1000 ]) / 1000
    (pa, pb) = (peakFrom a, peakFrom b)

-- ==================================================
-- ここから下は「ランプ工房の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（工房のランプ：くるみの木、電球のあかり、真ちゅう、夕方のしっくいの壁）
type Vec = U.Vector Double                    -- 数の列

type P2 = (Double, Double)                    -- 平面の点（負荷量なら、軸 1 と軸 2 の目もり）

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

clayC :: RGB
clayC = (226, 124, 88)                        -- れんが

sageC :: RGB
sageC = (140, 192, 164)                       -- 青磁

mistC :: RGB
mistC = (158, 190, 212)                       -- 夕方の空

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

floorI :: Double -> Int
floorI v = floor (clampv v (-1e15) 1e15)

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

-- 配列の i 番目（なければ 0）
ix :: Vec -> Int -> Double
ix v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

near :: Double -> Double -> Double -> Bool    -- a と b の差が tol 以内
near a b tol = isFin a && abs (a - b) <= tol

lastOr :: a -> [a] -> a
lastOr d xs = if null xs then d else last xs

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

-- 目標へ近づく割合（1 秒あたり k の速さ。フレームの長さによらない）
follow :: Double -> Double -> Double
follow k dt = 1 - exp (negate dt * k)

onOff :: Bool -> String
onOff b = if b then "on" else "off"

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

unitPos :: Double -> Double -> Double -> Float
unitPos v a b = d2f (clampv ((v - a) / (b - a)) (-0.02) 1.02)

gX, gY :: G -> Double -> Float
gX g v = gx g + unitPos v (gx0 g) (gx1 g) * gw g
gY g v = gy g + gh g - unitPos v (gy0 g) (gy1 g) * gh g

-- カード・題（左上）・横軸の名前（右下）・目もりの数字
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g ttl xl xt yt = Pictures
  [ boardBox (gx g) (gy g) (gw g) (gh g)
  , Pictures [ txtC 14 dimC (gX g v) (gy g + gh g + 19) (tickN v) | v <- xt ]
  , Pictures [ txtR 14 dimC (gx g - 6) (gY g v + 5) (tickN v) | v <- yt ]
  , txt 14 inkC (gx g) (gy g - 10) ttl
  , txtR 14 dimC (gx g + gw g) (gy g + gh g + 38) xl ]

-- 折れ線。gloss の Line は細いので、太さ w のかわりに少しずつずらして重ねる（太い線は、線分ごとの四角）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) | w > 3.2 -> thickPath w pts
              | otherwise -> Pictures [ Translate dx dy (Line pts) | (dx, dy) <- shifts ]
  _ -> Blank
  where shifts | w <= 1.2 = [(0, 0)]
               | w <= 1.7 = [(0, 0), (0.4, 0.6)]
               | w <= 2.2 = [(-0.5, -0.5), (0.5, -0.5), (0.5, 0.5), (-0.5, 0.5)]
               | otherwise = [ (u, v) | u <- [-0.9, 0, 0.9], v <- [-0.9, 0, 0.9] ]

curveXY :: G -> RGB -> Float -> [P2] -> Picture         -- (横の値, たての値) の列を折れ線に
curveXY g c sw ps = Color (col c) (polyline sw [ (gX g x, gY g y) | (x, y) <- ps, isFin y ])

drawCurve :: G -> RGB -> Float -> Int -> (Double -> Double) -> Picture   -- 関数のグラフ（n 個に区切る）
drawCurve g c sw n f = curveXY g c sw [ (q, f q) | i <- [0 .. n], let q = gx0 g + ((gx1 g - gx0 g) * i2d i) / i2d n ]

-- 値 (vx, vy) の位置に直径 d の点
dotAt :: G -> Color -> Float -> Double -> Double -> Picture
dotAt g c d vx vy = Color c (circleAt (gX g vx) (gY g vy) d)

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

boardBox :: Float -> Float -> Float -> Float -> Picture -- グラフや表の下にしく板
boardBox x y w h = Pictures [Color (col boardC) (rectTL x y w h), Color (col rimC) (frameTL 1 x y w h)]

dashLine :: Float -> (Float, Float) -> (Float, Float) -> Picture  -- 点線（線 5、すき間 5）
dashLine wt (x1, y1) (x2, y2) = Pictures [ lineW wt (p s) (p (min l (s + 5))) | l > 0, s <- takeWhile (< l) (iterate (+ 10) 0) ]
  where
    l = dist2 (x1, y1) (x2, y2)
    p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)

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

-- ---- いちばん大きいものの番号（同点なら小さい番号）
argMax :: [Double] -> Int
argMax xs = case zip [0 ..] xs of
  [] -> 0
  (p : ps) -> fst (foldl' (\a b -> if snd b > snd a then b else a) p ps)

-- ---- ランプの絵：1 個のランプは 9 つの数で決まる
--   lWt・lWb かさの上と下の半分の幅、lBu ふくらみ、lHs かさの高さ、lHt 全体の高さ、lCol かさの色
--   lWm 光のあたたかさ（0 白 〜 1 電球色）、lLum 明るさ、lSt 台（0 三脚・1 真ちゅうの棒・2 石の台）
data Lamp = Lamp { lWt, lWb, lBu, lHs, lHt :: !Double, lCol :: !RGB, lWm, lLum :: !Double, lSt :: !Int } deriving (Eq, Ord)

-- 0〜1 の 6 つの数（丸み・すその広がり・高さ・色の深さ・光のあたたかさ・明るさ）→ ランプ
lampOfU :: Vec -> Lamp
lampOfU u = Lamp (0.27 - 0.17 * v 1) (0.24 + 0.17 * v 1) (0.17 * v 0 * (1 - 0.4 * v 1)) 0.34 (0.6 + 0.4 * v 2) (mixCol (at' ramp i walnutC) (at' ramp (i + 1) walnutC) (k - i2d i)) (v 4) (0.3 + 0.7 * v 5) 1
  where
    v j = clampv (ix u j) 0 1
    k = v 3 * 3
    i = min 2 (floorI k)
    ramp = [(242, 230, 204), (222, 178, 112), (184, 88, 58), (84, 44, 48)]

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

lampAt :: Lamp -> Float -> Float -> Float -> Picture   -- あかりの広がりなしで描く（台の下のまん中が (x, y)、大きさ s）
lampAt p x y s = Translate x y (Scale (s / 100) (s / 100) (paintLamp (fineOf s) id p))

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

px8 :: RGB -> (Word8, Word8, Word8)
px8 (r, g, b) = (w8 r, w8 g, w8 b)

heatCol :: Double -> RGB                      -- 低い（夕方の壁の色）→ 高い（あかりの色）
heatCol v = if t < 0.5 then mixCol (44, 52, 62) (150, 92, 62) (t * 2) else mixCol (150, 92, 62) (255, 214, 138) (t * 2 - 1)
  where t = clampv v 0 1
