-- ============================================
-- 14 大きいのに軽い ─ 重さが同じ 3 つの箱。持ってみると、小さい箱のほうが重く感じる（大きさ・重さの錯覚）。
-- 大きさから予想した重さ q（大きいほど重いはず）と、本当の重さ m。感じる重さ ψ を、2 つの模型で計算する。
--   差を強める模型：log ψ = log m + κ·(log m − log q)　…　予想より軽いと、もっと軽く感じる
--   平均の模型　　：log ψ = w·log m + (1 − w)·log q　　…　予想のほうへ引きよせられる（手がかりの、ふつうの統合）
-- 2 つの模型は、向きが逆になる。錯覚の向きに合うのは「差を強める」ほう。しくみの説明は、まだ 1 つに決まっていない。
-- M 模型　← → κ または w　↑↓ 箱の大きさの比　N 別の評価者　A 自動　R はじめから　S 画面を保存（SVG）
-- （手がかりの統合は series101）
-- ============================================
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl')
import Data.Maybe (fromMaybe)
import qualified Data.Vector as V
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

massG :: Double                               -- 本当の重さ [g]（3 つとも同じ）
massG = 500

boxC :: Int -> RGB
boxC i = at' [(178, 88, 56), (192, 144, 70), (98, 112, 126)] i slateC

boxN :: Int -> String
boxN i = at' ["S", "M", "L"] i ""

data Model = Contrast | Average deriving Eq   -- 差を強める模型と、平均の模型

data World = World { wCom :: !Com, wMod :: !Model, wKap, wWt, wRat :: !Double, wSeed :: !Int, wClock, wLift :: !Double, wPanel :: [[Double]], wShow :: [Double] }

start14 :: World
start14 = remake (World com0 Contrast 0.35 0.7 2 4 0 0 [] [500, 500, 500])

vols :: Double -> [Double]                    -- 体積 [L]。中の箱を 1 L とする
vols r = [1 / r, 1, r]

expectG :: Double -> Double                   -- ★ 大きさからの予想 q [g]：中の箱と同じ中身（1 L で 500 g）だと思う
expectG v = massG * v

contrastM, averageM :: Double -> Double -> Double -> Double
contrastM m mh k = exp (log m + k * (log m - log mh))
averageM m mh w = exp (w * log m + (1 - w) * log mh)

weightOf :: Double -> Double -> Double        -- 統合の重み：持った感じのばらつき sm と、予想のばらつき sp から（ばらつきの小さいほうを信じる）
weightOf sm sp = sp * sp / (sp * sp + sm * sm)

feel :: Double -> Double -> Model -> Double -> Double -> Double   -- 感じる重さ（強め方 κ、重み w）
feel kap wt md m mh = if md == Average then averageM m mh wt else contrastM m mh kap

-- 合成の評価者の答え [g]。箱ごとの列
people :: Double -> Double -> Model -> Double -> Int -> Int -> [[Double]]
people kap wt md r n seed = [ forceList [ at' q j 0 | q <- rows ] | j <- [0, 1, 2] ]
  where
    rows = withSeed seed (mapR (const one) [1 .. n])
    one = do
      bias <- fmap (0.12 *) randn
      mapR (\v -> fmap (\z -> exp (log (feel kap wt md massG (expectG v)) + bias + 0.1 * z)) randn) (vols r)

geoMean :: [Double] -> Double                 -- 幾何平均（比の世界での平均）
geoMean = exp . meanOf . map log

slopeOf :: [[Double]] -> Double -> Double     -- 予想が 1 % 重くなると、感じる重さは何 % 変わるか
slopeOf p r = if b == 0 then 0 / 0 else a / b
  where
    xy = [ (log (expectG v), log q) | (v, qs) <- zip (vols r) p, q <- qs ]
    mx = meanOf (map fst xy)
    my = meanOf (map snd xy)
    a = sum' [ (x - mx) * (y - my) | (x, y) <- xy ]
    b = sum' [ sq (x - mx) | (x, _) <- xy ]

feelW :: World -> Model -> Double -> Double
feelW w md = feel (wKap w) (wWt w) md massG

remake :: World -> World
remake w = w { wPanel = forceList (people (wKap w) (wWt w) (wMod w) (wRat w) 60 (wSeed w)) }

other :: Model -> Model
other md = if md == Contrast then Average else Contrast

main :: IO ()
main = runSketch (sketch "108-14 Size-weight illusion" start14)
  { skBack  = col linenC
  , skStart = \_ -> printSelfTest selfTest >> pure start14
  , skStep  = \_ dt w -> pure (step (secs dt) w)
  , skDraw  = draw
  , skEvent = event }

step :: Double -> World -> World
step dt w0 = w1 { wLift = let l = wLift w1 + dt / 4 in l - i2d (floorI l), wShow = forceList (zipWith (\s v -> mixv s (feelW w1 (wMod w1) (expectG v)) (follow 4 dt)) (wShow w1) (vols (wRat w1))) }
  where
    c = wClock w0 + dt
    md = if even (floorI (c / 8)) then Contrast else Average
    w1 | cAuto (wCom w0) && md /= wMod w0 = remake w0 { wClock = c, wMod = md }
       | otherwise = w0 { wClock = c }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Big but light: all three weigh 500 g"
      ("M: model (" ++ (if avg then "average" else "contrast") ++ ")   left/right: " ++ (if avg then "weight w " ++ fmtN (wWt w) 2 else "strength k " ++ fmtN (wKap w) 2) ++ "   up/down: size ratio " ++ fmtN (wRat w) 1 ++ "   N: other raters   A: auto   R: restart   S: save")
    -- 上：箱を持ち上げる
  , panelBox x0 y0 wd h, Color (col (214, 198, 170)) (rectTL (x0 + 1) fl (wd - 2) (h - (fl - y0) - 1))
  , Pictures (zipWith box [0 ..] vs)
  , txt 14 dimC x0 (envH env - 40) "A box lighter than expected gets too much force and shoots up (motion exaggerated)"
    -- 左下：感じる重さ
  , txt 14 inkC x0 (y1 - 8) "felt weight (bars) and 60 synthetic raters (dots)"
  , Color (col dimC) (dashLine 1.5 (px 500, y1 + 6) (px 500, y1 + ghh))
  , txt 14 dimC (px 500 + 6) (y1 + ghh + 14) "true 500 g"
  , Pictures (zipWith3 bar [0 ..] (wShow w) (wPanel w))
    -- 右下：予想と感じる重さ（両対数）
  , plotAxes g "felt weight [g], log scale" "weight expected from size [g], log" [] []
  , Pictures [ txtC 14 dimC (gX g (log v)) (gy g + gh g + 19) (fmtN v 0) | v <- [100, 200, 500, 1000, 2000] ]
  , Pictures [ txtR 14 dimC (gx g - 6) (gY g (log v) + 5) (fmtN v 0) | v <- [250, 500, 1000] ]
  , Color (col lineC) (lineW 2 (gx g, gY g (log 500)) (gx g + gw g, gY g (log 500)))
  , Pictures [ drawCurve g (if md == Average then deepC else terraC) (if md == wMod w then 4 else 1.8) [ (u, f) | i <- [0 .. 64 :: Int], let { u = log 100 + 0.05 * i2d i; f = log (feelW w md (exp u)) }, u <= log 2500, f > gy0 g, f < gy1 g ] | md <- [Contrast, Average] ]
  , Pictures [ Pictures [dotAt g white 18 a b, dotAt g (col (boxC i)) 14 a b] | (i, v, q) <- zip3 [0 ..] vs (wPanel w), let { a = log (expectG v); b = log (geoMean q) } ]
  , legend tx (y1 + 10) [(terraC, "contrast"), (deepC, "average")]
  , txt 14 inkC tx (y1 + 72) ("slope " ++ (let s = slopeOf (wPanel w) (wRat w) in if isNaN s then "-" else fmtN s 2))
  , para tx (y1 + 98) tw (if avg then badC else okC) (if avg then "+: bigger feels heavier, against the real illusion" else "-: bigger feels lighter, like the real illusion")
  , if ghh > 190 then para tx (y1 + 188) tw dimC "Try a bottle and small stones" else Blank
  , autoBadge env (wCom w), drawSelfTest env selfTest ]
  where
    avg = wMod w == Average
    vs = vols (wRat w)
    (x0, y0) = (30, 98)
    wd = envW env - 60
    h = envH env * 0.4
    fl = y0 + h - 58
    unit = min (wd / 9.5) ((h - 130) / 4 ** (1 / 3))
    hand = (222, 166, 140)
    box i v = Pictures
      [ Color (colA 30 inkC) (Polygon (ellPts (cx + d / 2) (fl + 5) (s * 0.575) 6))
      , Color (col (mixCol c whiteC 0.25)) (Polygon [(cx - s / 2, y - s), (cx - s / 2 + d, y - s - d * 0.7), (cx + s / 2 + d, y - s - d * 0.7), (cx + s / 2, y - s)])
      , Color (col (mixCol c inkC 0.3)) (Polygon [(cx + s / 2, y - s), (cx + s / 2 + d, y - s - d * 0.7), (cx + s / 2 + d, y - d * 0.7), (cx + s / 2, y)])
      , Color (col c) (rectTL (cx - s / 2) (y - s) s s)
      , txtC (max 14 (s * 0.17)) whiteC cx (y - s / 2 + 6) "500 g"
      , Color (col hand) (Pictures [lineW 13 (cx + d / 2, hy - 1) (cx + d / 2, y0 + 6), circleAt (cx + d / 2) (hy - 1) 13, circleAt (cx + d / 2) (y0 + 8) 13, arcLine 9 (cx + d / 2) (hy - 9) 17 18 0.2 (pi - 0.2)])
      , txtC 16 inkC cx (fl + 30) (boxN i ++ "  " ++ fmtN v 2 ++ " L"), txtC 14 dimC cx (fl + 50) ("expected " ++ fmtN (expectG v) 0 ++ " g") ]
      where
        c = boxC i
        s = unit * d2f (v ** (1 / 3))
        d = s * 0.22
        cx = x0 + wd * (0.17 + 0.33 * i2f i)
        t = wLift w
        q = max 0 (t - 0.2)
        up | t < 0.15 = 0
           | t < 0.75 = clampv ((t - 0.15) / 0.12) 0 1
           | otherwise = clampv ((0.9 - t) / 0.15) 0 1
        jump = if t > 0.15 && t < 0.75 then 1 + log v * 0.45 * exp (negate q * 14) * cos (q * 30) else 1
        y = fl - d2f (easeIO up * 34 * jump)
        hy = y - s - d * 0.4
    y1 = y0 + h + 44
    ghh = envH env - y1 - 112
    bw = wd * 0.42
    px q = x0 + 50 + d2f (clampv (q / 1250) 0 1) * (bw - 120)
    bar i s ps = Pictures
      [ txt 16 inkC (x0 + 12) (y + 6) (boxN i), Color (colA 215 (boxC i)) (rectTL (px 0) (y - bh / 2) (px s - px 0) bh)
      , Pictures [ Color (colA 80 inkC) (circleAt (px q) (y - bh * 0.34 + i2f ((k * 7) `mod` 11) * bh * 0.068) 5) | (k, q) <- zip [0 :: Int ..] ps ]
      , txtR 16 inkC (x0 + bw) (y + 6) (fmtN (maybe 0 (feelW w (wMod w) . expectG) (V.fromList vs V.!? i)) 0 ++ " g") ]
      where { y = y1 + ghh * (i2f i + 0.5) / 3; bh = min 38 (ghh / 3 - 12) }
    g = G (x0 + bw + 80) (y1 + 4) (wd * 0.3) (ghh - 14) (log 100) (log 2500) (log 200) (log 1300)
    tx = gx g + gw g + 36
    tw = envW env - tx - 34

event :: Env -> Event -> World -> IO World
event env ev w = case (clickOf env ev, keyOf ev) of
  (Just _, _) -> pure (hand w { wMod = other (wMod w) })
  (_, Just k) -> fromMaybe (pure (key k)) (commonKey "size_weight" env k wCom (\c q -> q { wCom = c }) (const start14) draw w)
  _ -> pure w
  where
    hand q = remake q { wCom = manual (wCom q) }
    knob d = hand (if wMod w == Average then w { wWt = clampv (wWt w + d) 0 1 } else w { wKap = clampv (wKap w + d) 0 0.8 })
    key k = case k of
      KC 'm' -> hand w { wMod = other (wMod w) }
      KL -> knob (-0.05)
      KR -> knob 0.05
      KU -> hand w { wRat = min 3 (wRat w + 0.2) }
      KD -> hand w { wRat = max 1 (wRat w - 0.2) }
      KC 'n' -> hand w { wSeed = wSeed w `mod` 99 + 1 }
      _ -> w

-- ---------- やってみよう ----------
-- 1. M で 2 つの模型を行き来しよう。3 つの箱の順番はどう変わる？
-- 2. ペットボトルに水を入れ、小さい袋の小石と同じ重さにしよう（はかりで合わせる）。本当に小さいほうが重く感じる？
-- 3. ↓ で大きさの比を 1 にすると、錯覚はどうなる？　理由を式で言おう
-- 4. ★ expectG を変えて「見た目は石、中身は発泡スチロール」の予想にすると、どう感じるはず？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("差を強める模型：同じ重さなら、小さい箱のほうが重く感じる", case a of { [s, c, l] -> s > c && c > l && s > m && l < m; _ -> False })
  , ("平均の模型では、向きが逆になる（大きい箱のほうが重い）", case b of { [s, c, l] -> s < c && c < l && s < m && l > m; _ -> False })
  , ("予想どおりの重さなら、どちらの模型も本当の重さ", near (at' a 1 0) m 1e-9 && near (at' b 1 0) m 1e-9)
  , ("κ = 0 と w = 1 なら、錯覚は消える", and [ near (contrastM m q 0) m 1e-9 && near (averageM m q 1) m 1e-9 | q <- v ] && at' v 0 0 /= at' v 2 0)
  , ("合成の評価から、かたむき −κ と 1 − w を取りもどせる（400 人、±0.05）", near (slopeOf (people 0.35 0.7 Contrast 2 400 6) 2) (-0.35) 0.05 && near (slopeOf (people 0.35 0.7 Average 2 400 6) 2) 0.3 0.05)
  , ("平均の模型の重み：ばらつきが同じなら半分、持った感じが確かなほど 1 に近い", near (weightOf 2 2) 0.5 1e-12 && weightOf 0.1 2 > 0.99 && weightOf 2 0.1 < 0.01)
  , ("大きさの比が 1 なら、3 つの箱の感じ方は同じ", and [ near (contrastM m (expectG q) 0.35) m 1e-9 | q <- vols 1 ]) ]
  where
    m = 500
    v = map expectG (vols 2)
    a = [ contrastM m q 0.35 | q <- v ]
    b = [ averageM m q 0.7 | q <- v ]

-- ==================================================
-- ここから下は「質感の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（布と石：生成りの麻、石板のねずみ色、素焼きの赤茶、うす青の釉薬）
type P2 = (Double, Double)                    -- 平面の点（負荷量なら、軸 1 と軸 2 の目もり）

type RGB = (Float, Float, Float)

linenC, panelC, lineC, inkC, dimC, terraC, glazeC, deepC, slateC, ochreC, okC, badC, skinC, skinLiteC, whiteC :: RGB
linenC = (233, 226, 212)                      -- 背景（生成りの麻）
panelC = (248, 244, 236)
lineC = (208, 198, 181)
inkC = (46, 54, 64)                           -- 文字（石板の濃いねずみ色）
dimC = (104, 99, 92)
terraC = (178, 88, 56)
glazeC = (132, 176, 190)
deepC = (40, 108, 128)
slateC = (98, 112, 126)
ochreC = (192, 144, 70)
okC = (46, 112, 92)
badC = (186, 40, 40)
skinC = (222, 166, 140)
skinLiteC = (240, 206, 188)
whiteC = (255, 255, 255)

mixCol :: RGB -> RGB -> Double -> RGB         -- a から b へ t だけ混ぜる（t は 0〜1 にはさむ）
mixCol (a, b, c) (x, y, z) t0 = (m a x, m b y, m c z)
  where { t = d2f (clampv t0 0 1); m p q = p + (q - p) * t }

mixv :: Double -> Double -> Double -> Double
mixv a b t = a + (b - a) * t

sq :: Double -> Double
sq v = v * v

secs :: Float -> Double                       -- 1 フレームの長さ（長すぎるときは 0.05 秒で切る）
secs dt = clampv (realToFrac dt) 0 0.05

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- はさむ（NaN なら a に戻す）
clampv :: Double -> Double -> Double -> Double
clampv v a b = if isNaN v then a else if v < a then a else if v > b then b else v

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

d2f :: Double -> Float                        -- 描くときの Float（NaN・∞ は 0）
d2f v = if isFin v then realToFrac v else 0

i2d :: Int -> Double
i2d = fromIntegral

i2f :: Int -> Float
i2f = fromIntegral

floorI :: Double -> Int
floorI v = floor (clampv v (-1e15) 1e15)

ceilI :: Double -> Int
ceilI v = ceiling (clampv v (-1e15) 1e15)

sum' :: [Double] -> Double                    -- 前から順に足す
sum' = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sum' xs / i2d (length xs)

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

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

easeIO :: Double -> Double                    -- なめらかな 0 → 1
easeIO v = t * t * (3 - 2 * t)
  where t = clampv v 0 1

-- 目標へ近づく割合（1 秒あたり k の速さ。フレームの長さによらない）
follow :: Double -> Double -> Double
follow k dt = 1 - exp (negate dt * k)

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

randn :: R Double                             -- 標準正規乱数
randn = R (\s -> (gaussAt s 0, s + 2 * rngStep))

mapR :: (a -> R b) -> [a] -> R [b]            -- 前から順に引いて、結果を集める
mapR f = go []
  where go acc xs = case xs of
          [] -> pure (reverse acc)
          (x : rest) -> f x >>= \y -> y `seq` go (y : acc) rest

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
  [ panelBox (gx g) (gy g) (gw g) (gh g)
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

-- 値 (vx, vy) の位置に直径 d の点
dotAt :: G -> Color -> Float -> Double -> Double -> Picture
dotAt g c d vx vy = Color c (circleAt (gX g vx) (gY g vy) d)

-- (横の値, たての値) の列を折れ線に（長いときは間引いて 700 点まで）
drawCurve :: G -> RGB -> Float -> [P2] -> Picture
drawCurve g c sw ps = Color (col c) (polyline sw [ (gX g x, gY g y) | (k, (x, y)) <- zip [0 :: Int ..] ps, k `mod` stride == 0, isFin y ])
  where stride = max 1 (ceilI (i2d (length ps) / 700))

legend :: Float -> Float -> [(RGB, String)] -> Picture
legend x y its = Pictures [ Pictures [Color (col c) (rectTL x (v - 1.5) 18 3), txt 14 inkC (x + 26) (v + 5) s] | (i, (c, s)) <- zip [0 ..] its, let v = y + 20 * i2f i ]

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env ps = Translate (negate (envW env) / 2) (envH env / 2) (Scale 1 (-1) (Pictures (Color (col linenC) (rectTL 0 0 (envW env) (envH env)) : ps)))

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

circleAt :: Float -> Float -> Float -> Picture -- 中心 (x, y)、直径 d の円
circleAt x y d = Translate x y (disc (max 0 d / 2))

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

dashLine :: Float -> (Float, Float) -> (Float, Float) -> Picture  -- 点線（線 5、すき間 5）
dashLine wt (x1, y1) (x2, y2) = Pictures [ lineW wt (p s) (p (min l (s + 5))) | l > 0, s <- takeWhile (< l) (iterate (+ 10) 0) ]
  where
    l = dist2 (x1, y1) (x2, y2)
    p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)

panelBox :: Float -> Float -> Float -> Float -> Picture -- うすい枠のついたカード
panelBox x y w h = Pictures [Color (col panelC) (rectTL x y w h), Color (col lineC) (frameTL 1 x y w h)]

arcLine :: Float -> Float -> Float -> Float -> Float -> Float -> Float -> Picture   -- だ円の弧（中心、半径 rx ry、角度 a〜b、太さ）
arcLine wt cx cy rx ry a b = polyline wt [ (cx + rx * cos t, cy + ry * sin t) | k <- [0 .. 16 :: Int], let t = a + (b - a) * i2f k / 16 ]

ellPts :: Float -> Float -> Float -> Float -> [Point]   -- だ円の輪郭
ellPts cx cy rx ry = [ (cx + rx * cos t, cy + ry * sin t) | k <- [0 .. 47 :: Int], let t = 2 * pi * i2f k / 48 ]

-- ---- 共通のキーと、音の入り切り
data Com = Com { cAuto, cOn, cUsed :: !Bool }   -- 自動デモ中か、音が入っているか、音を 1 度でも入れたか

com0 :: Com
com0 = Com True False False

manual :: Com -> Com                          -- 何かを動かしたら、自動デモを止める
manual c = c { cAuto = False }

-- A 自動　R はじめから　S 画面を保存（どれかなら Just）
commonKey :: String -> Env -> K -> (w -> Com) -> (Com -> w -> w) -> (w -> w) -> (Env -> w -> Picture) -> w -> Maybe (IO w)
commonKey file env k get put restart drawIt w = case k of
  KC 's' -> Just (saveSvg file env (drawIt env w) >> pure w)
  KC 'a' -> Just (pure (put (get w) { cAuto = not (cAuto (get w)) } w))
  KC 'r' -> Just (pure (let q = restart w in put (get w) { cAuto = True } q))
  _ -> Nothing

autoBadge :: Env -> Com -> Picture
autoBadge env c = txtR 14 (if cAuto c then terraC else dimC) (envW env - 230) (envH env - 14) (if cAuto c then "Auto demo (A: stop)" else "Manual (A: auto demo)")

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
drawSelfTest env rs = txtR 14 (if all snd rs then okC else badC) (envW env - 30) (envH env - 14) (selfTestLine rs)
