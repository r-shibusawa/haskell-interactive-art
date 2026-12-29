-- ============================================
-- 07 あちらを立てれば（両立とパレート）─ 「高級」と「親しみ」。片方を上げると、もう片方が下がりやすい。
-- 648 個のうち、「どちらの点数でも負けない相手がいない」候補だけを残す（パレートの列）。ここから先は、何かをあきらめないと何かを得られない。
-- 1 つを選ぶには、もう 1 つ決めることがいる：どれくらい「高級」を重く見るか。重みつきの合計で選ぶと、列の「へこんだ所」の候補は、どんな重みでも選ばれない。
-- 「理想からの、いちばん大きい不足」を小さくする選び方なら、列のどの候補にも手が届く。
-- ← → 重み　M 選び方　クリック 点をえらぶ　W もう 1 つのことばの組　A 自動　R 最初から　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST)
import Data.List (foldl', intercalate, sortBy)
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

duos :: [(Int, Int)]                          -- ★ くらべることばの組（0 落ちついた、1 高級な、2 親しみやすい、3 新しい）
duos = [(1, 2), (0, 3)]

type Scores = U.Vector P2                     -- 648 個のランプの、2 つのことばの点数

-- 墨 × 真ちゅう だけ、どちらのことばにも少しよい相性。同点を正しく見分けるため、小数 4 けたに丸める
scoresOf :: (Int, Int) -> Scores
scoresOf (a, b) = U.generate nDes (\i -> (one a (desOf i), one b (desOf i)))
  where one w d = i2d (jsRound (1e4 * (sumParts (at' plant4 w []) d + (if at' d 2 0 == 3 && at' d 5 0 == 1 then 0.15 else 0)))) / 1e4

beats :: P2 -> P2 -> Bool                     -- p は q に負けず、どこかで勝っている
beats (p0, p1) (q0, q1) = p0 >= q0 && p1 >= q1 && (p0 > q0 + 1e-12 || p1 > q1 + 1e-12)

-- 1 つめの点数の高い順に見て、2 つめが「いままでの最高」をこえたものだけ残す
paretoOf :: Scores -> [Int]
paretoOf sc = snd (foldl' keep (-1 / 0, []) (sortBy order [0 .. U.length sc - 1]))
  where order a b = let { (a0, a1) = sc U.! a; (b0, b1) = sc U.! b } in compare b0 a0 <> compare b1 a1 <> compare a b
        keep (best, out) i = let v = snd (sc U.! i) in if v > best + 1e-12 then (v, i : out) else (best, out)

bestBy :: (P2 -> Double) -> Scores -> Int     -- f がいちばん大きい番号（同点なら小さい番号）
bestBy f sc = fst (U.ifoldl' (\(b, bv) i p -> let v = f p in if v > bv then (i, v) else (b, bv)) (0, -1 / 0) sc)

bySum :: Scores -> Double -> Int              -- 重みつきの合計が最大
bySum sc w = bestBy (\(p, q) -> w * p + (1 - w) * q) sc

idealOf :: Scores -> P2
idealOf sc = (U.foldl' (\m (p, _) -> max m p) (-1 / 0) sc + 0.05, U.foldl' (\m (_, q) -> max m q) (-1 / 0) sc + 0.05)

-- 理想 z に足りない分（重みつき）の大きいほうを、できるだけ小さく
byWorst :: Scores -> Double -> P2 -> Int
byWorst sc w (z0, z1) = bestBy (\(p, q) -> negate (max (w * (z0 - p)) ((1 - w) * (z1 - q))) - 1e-6 * (z0 - p + z1 - q)) sc

reachSet :: Scores -> Int -> Set.Set Int      -- 重みを変えていったときに、選ばれることのある候補
reachSet sc way = Set.fromList [ if way == 1 then byWorst sc w z else bySum sc w | k <- [1 .. 399 :: Int], let w = i2d k / 400 ]
  where z = idealOf sc

data Scene = Scene { sSc :: !Scores, sFront :: [Int], sIdeal :: !P2, sReach :: [Set.Set Int] }   -- ことばの組ごとに 1 度だけ計算する

scenes :: [Scene]
scenes = [ Scene sc (paretoOf sc) (idealOf sc) [reachSet sc 0, reachSet sc 1] | d <- duos, let sc = scoresOf d ]

sceneOf :: World -> Scene
sceneOf w = at' scenes (wDuo w) (Scene U.empty [] (0, 0) [])

data World = World { wDuo :: !Int, wWt :: !Double, wWay, wSel :: !Int, wClock :: !Double, wAuto, wHeld :: !Bool }

start7 :: World
start7 = choose7 (World 0 0.5 0 0 0 True False)

choose7 :: World -> World
choose7 w = w { wSel = if wWay w == 1 then byWorst (sSc s) (wWt w) (sIdeal s) else bySum (sSc s) (wWt w), wHeld = False }
  where s = sceneOf w

main :: IO ()
main = runSketch (sketch "110-07 Trade-offs" start7)
  { skBack  = col walnutC
  , skStart = \_ -> printSelfTest selfTest >> pure start7
  , skStep  = \_ dt w -> pure (step (secs dt) w)
  , skDraw  = draw
  , skEvent = event }

step :: Double -> World -> World
step dt w0
  | not (wAuto w0) = w
  | wClock w > 25.2 = let way = 1 - wWay w in choose7 v { wClock = 0, wWay = way, wDuo = if way == 0 then 1 - wDuo w else wDuo w }
  | otherwise = choose7 v
  where w = w0 { wClock = wClock w0 + dt }
        v = w { wWt = clampv (0.5 + 0.46 * sin (wClock w * 0.5)) 0.02 0.98 }

names :: World -> ((String, String), (String, String))   -- くらべている 2 つのことば（ローマ字, 意味）
names w = let (a, b) = at' duos (wDuo w) (0, 0) in (at' word4 a ("", ""), at' word4 b ("", ""))

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env ("Trade-offs: \"" ++ fst a ++ "\" (" ++ snd a ++ ") and \"" ++ fst b ++ "\" (" ++ snd b ++ ")")
      ("left/right: weight (" ++ snd a ++ " " ++ fmtN (100 * wWt w) 0 ++ " : " ++ fmtN (100 * (1 - wWt w)) 0 ++ " " ++ snd b ++ ")   M: rule (" ++ (if wWay w == 1 then "smallest worst gap" else "weighted sum") ++ ")   click: pick a dot   W: other words   A: auto " ++ onOff (wAuto w) ++ "   R: restart   S: save")
  , drawCloud w g (snd a) (snd b)
  , drawPick w (gx g + gw g + 40) 128 (envW env - gx g - gw g - 72) (gh g) (snd a) (snd b)
  , drawRow env w (snd a) (snd b)
  , footNote env "The scores are our own model. What weighs more is for people to decide, not for the computer"
  , drawSelfTest env selfTest ]
  where (a, b) = names w
        g = geo7 env w

rowH :: Env -> Float
rowH env = min 150 (envH env * 0.19)

geo7 :: Env -> World -> G
geo7 env w = G 66 128 (envW env * 0.56) (envH env - 128 - rowH env - 122) (lo xs - 0.15) (hi xs + 0.25) (lo ys - 0.15) (hi ys + 0.35)
  where (xs, ys) = U.unzip (sSc (sceneOf w))
        lo = U.foldl' min (1 / 0)
        hi = U.foldl' max (-1 / 0)

drawCloud :: World -> G -> String -> String -> Picture
drawCloud w g a b = Pictures
  [ plotAxes g ("scores of 648 lamps (bright = nobody beats it: " ++ show (length (sFront s)) ++ ")") ("-> " ++ a) [ v | v <- [-2 .. 2], v > gx0 g, v < gx1 g ] [ v | v <- [-2 .. 2], v > gy0 g, v < gy1 g ]
  , txt 14 dimC (gx g + 8) (gy g + 20) ("up: " ++ b)
  , Color (colA 102 mistC) (Pictures [ rect (gX g p) (gY g q) 4.6 4.6 | (p, q) <- U.toList sc ])
  , Color (colA 130 glowC) (polyline 1.5 [ (gX g p, gY g q) | (p, q) <- pts ])
  , if wHeld w then Blank else Color (col clayC) guide
  , Pictures [ Color (col (if Set.member i reach then glowC else badC)) (circleAt (gX g p) (gY g q) 10.5) | (i, (p, q)) <- zip (sFront s) pts ]
  , Color (col inkC) (ringAt (gX g x0) (gY g y0) 24 2.5)
  , legDot glowC (gx g + 12) (gy g + gh g - 30) "this rule can pick it", legDot badC (gx g + 12) (gy g + gh g - 11) "no weight ever picks it" ]
  where
    s = sceneOf w
    sc = sSc s
    pts = map (pt sc) (sFront s)
    reach = at' (sReach s) (wWay w) Set.empty
    (x0, y0) = pt sc (wSel w)
    (z0, z1) = sIdeal s
    t = wWt w
    guide | wWay w == 0 = let { ys x = y0 - t / (1 - t) * (x - x0); xAt y = x0 - (y - y0) * (1 - t) / t      -- 同じ合計の線（枠の中だけ）
                              ; ends = [ (gx0 g, ys (gx0 g)) | inY (ys (gx0 g)) ] ++ [ (xAt (gy1 g), gy1 g) | inX (xAt (gy1 g)) ] ++ [ (gx1 g, ys (gx1 g)) | inY (ys (gx1 g)) ] ++ [ (xAt (gy0 g), gy0 g) | inX (xAt (gy0 g)) ] }
                          in polyline 2 [ (gX g x, gY g y) | (x, y) <- take 2 ends ]
          | otherwise = let { m = max (t * (z0 - x0)) ((1 - t) * (z1 - y0)); px = max (gx g) (gX g (z0 - m / t)); py = min (gy g + gh g) (gY g (z1 - m / (1 - t))) } in polyline 2 [(px, gy g), (px, py), (gx g + gw g, py)]
    inY v = v >= gy0 g && v <= gy1 g
    inX v = v >= gx0 g && v <= gx1 g

drawPick :: World -> Float -> Float -> Float -> Float -> String -> String -> Picture
drawPick w x y wd h a b = Pictures
  [ txt 14 inkC x (y - 10) (if wHeld w then "the lamp you clicked" else "the lamp picked with this weight")
  , wallBox (x, y, wd, hh) (Just (y + hh - 54)) [put (lampOfD d) (x + wd / 2) (y + hh - 34) (min (wd * 0.85) (hh * 0.76))]
  , txt 16 glowC x (y + hh + 26) (a ++ " " ++ fmtN (fst p) 2), txtR 16 mistC (x + wd) (y + hh + 26) (b ++ " " ++ fmtN (snd p) 2)
  , txt 14 dimC x (y + hh + 50) (desName d)
  , txt 14 (if n > 0 then badC else okC) x (y + hh + 72) (if n > 0 then show n ++ " lamps are better on both" else "no lamp beats it on both") ]
  where
    s = sSc (sceneOf w)
    p = pt s (wSel w)
    d = desOf (wSel w)
    hh = h - 74
    n = U.length (U.filter (`beats` p) s)

drawRow :: Env -> World -> String -> String -> Picture
drawRow env w a b = Pictures
  [ txt 14 inkC 32 (y - 8) ("the row nobody beats (left: more " ++ b ++ ", right: more " ++ a ++ ")")
  , wallBox (32, y, wd, h) (Just (y + h - 30)) [ put (lampOfD (desOf i)) (32 + (i2f k + 0.5) * cw) (y + h - 20) (min (cw * 1.3) (h * 0.8)) | (k, i) <- zip [0 :: Int ..] front ]
  , Pictures [ frameSel 2.5 glowC (32 + i2f k * cw + 1, y + 3, cw - 2, h - 6) | (k, i) <- zip [0 :: Int ..] front, i == wSel w ] ]
  where
    h = rowH env
    y = envH env - h - 44
    wd = envW env - 64
    front = sFront (sceneOf w)
    cw = wd / i2f (max 1 (length front))

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just KR -> pure (weigh 0.02)
  Just KL -> pure (weigh (-0.02))
  Just (KC 'm') -> pure (choose7 w { wWay = 1 - wWay w, wAuto = False })
  Just (KC 'w') -> pure (choose7 w { wDuo = 1 - wDuo w, wAuto = False })
  Just (KC 'a') -> pure w { wAuto = not (wAuto w), wClock = 0 }
  Just (KC 'r') -> pure start7
  Just (KC 's') -> saveSvg "tradeoffs" env (draw env w) >> pure w
  _ -> pure (maybe w hit (clickOf env ev))
  where
    weigh d = choose7 w { wWt = clampv (wWt w + d) 0.02 0.98, wAuto = False }
    hit p@(mx, my)
      | inBox p (gx g, gy g, gw g, gh g) = hold (snd (minimum ((1e9, 0) : [ (dist2 (gX g a, gY g b) p - (if i `elem` front then 4 else 0), i) | (i, (a, b)) <- zip [0 ..] (U.toList (sSc s)) ])))
      | inBox p (32, envH env - rowH env - 44, envW env - 64, rowH env) = hold (at' front (max 0 (min (n - 1) (floor ((mx - 32) / (envW env - 64) * i2f n)))) 0)
      | otherwise = w
      where g = geo7 env w
            s = sceneOf w
            front = sFront s
            n = length front
            _ = my
    hold i = w { wSel = i, wHeld = True, wAuto = False }

-- ---------- やってみよう ----------
-- 1. ← → で重みを変えよう。少し変えても選ばれるランプが同じままだったり、急にとんだりするのはなぜ？
-- 2. 赤い点（どんな重みでも選ばれない候補）をクリックしよう。それは、だめなランプ？
-- 3. M で選び方を変えると、赤い点はどうなる？
-- 4. W で「落ちついた」と「新しい」にすると、列の形はどう変わる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("残した候補どうしは、たがいに負けていない（" ++ intercalate "・" (map (show . length . sFront) scenes) ++ " 個）", all (\s -> length (sFront s) > 5 && and [ not (beats (pt (sSc s) i) (pt (sSc s) j)) | i <- sFront s, j <- sFront s ]) scenes)
  , ("648 × 648 の総当たりでさがした答えと、過不足なく同じ", all brute scenes)
  , ("重み（0 と 1 をのぞく）つきの合計が最大の候補は、いつも列の中にある", all (\s -> let r = at' (sReach s) 0 Set.empty in Set.size r > 3 && all (\i -> not (U.any (`beats` pt (sSc s) i) (sSc s))) (Set.toList r)) scenes)
  , ("逆は正しくない：列の中に、重みつきの合計では選ばれない候補がある（" ++ intercalate "・" (map show miss) ++ " 個）", all (> 0) miss)
  , ("「不足の最大を小さく」なら、重みしだいで列のどの候補も選べる", all everyOne scenes)
  , ("列を右へ行くほど、片方は上がり、もう片方は下がる", case scenes of { (s : _) -> let ps = map (pt (sSc s)) (sFront s) in length ps > 1 && and (zipWith (\(a, b) (c, d) -> c > a && d < b) ps (drop 1 ps)); [] -> False }) ]
  where
    brute s = let { sc = sSc s; set = Set.fromList (sFront s); keys = Set.fromList (map (pt sc) (sFront s)) }
              in and [ if U.any (`beats` p) sc then not (Set.member i set) else Set.member p keys | (i, p) <- zip [0 ..] (U.toList sc) ]
    miss = [ length (filter (\i -> not (Set.member i (at' (sReach s) 0 Set.empty))) (sFront s)) | s <- scenes ]
    everyOne s = let { sc = sSc s; z@(z0, z1) = sIdeal s }
                 in and [ near p' p 1e-9 && near q' q 1e-9 | i <- sFront s, let { (p, q) = pt sc i; a = 1 / (z0 - p); b = 1 / (z1 - q); (p', q') = pt sc (byWorst sc (a / (a + b)) z) } ]

-- ==================================================
-- ここから下は「ランプ工房の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（工房のランプ：くるみの木、電球のあかり、真ちゅう、夕方のしっくいの壁）
type P2 = (Double, Double)                    -- 平面の点（負荷量なら、軸 1 と軸 2 の目もり）

type Pts = U.Vector P2                        -- 点の列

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

-- JavaScript の Math.round（.5 は大きいほうへ）
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

pt :: Pts -> Int -> P2                        -- 点の列の i 番目
pt p i = fromMaybe (0, 0) (p U.!? i)

near :: Double -> Double -> Double -> Bool    -- a と b の差が tol 以内
near a b tol = isFin a && abs (a - b) <= tol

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

lampOfD :: [Int] -> Lamp
lampOfD d = Lamp wt wb bu 0.35 (pick 1 [0.62, 0.8, 1]) (at' shadeCols (at' d 2 0) walnutC) (pick 3 [1, 0.5, 0]) (pick 4 [0.42, 0.95]) (at' d 5 0)
  where
    (wt, wb, bu) = at' [(0.15, 0.31, 0.12), (0.11, 0.4, 0), (0.26, 0.26, 0)] (at' d 0 0) (0.2, 0.2, 0)
    pick k xs = at' xs (at' d k 0) 0.5

desName :: [Int] -> String
desName d = intercalate ", " [ at' (snd a) v "" | (a, v) <- zip attrs d ]

-- ---- 植えた答え：ことばごとの、部品の点数（この教材で決めた模型。人についての事実ではない）。項目ごとの合計は 0
word4 :: [(String, String)]                   -- 印象のことば（ローマ字と、英語の意味）
word4 = [("ochitsuita", "calm"), ("koukyuu-na", "luxurious"), ("shitashimiyasui", "friendly"), ("atarashii", "novel")]

plant4 :: [[[Double]]]                        -- ★ 並びは word4 と同じ
plant4 =
  [ [[0.45, -0.1, -0.35], [0.4, 0, -0.4], [0.35, 0.15, -0.6, 0.1], [0.6, 0, -0.6], [0.5, -0.5], [0.3, -0.3, 0]]
  , [[-0.35, 0.05, 0.3], [-0.5, 0.05, 0.45], [-0.25, 0, -0.2, 0.45], [0.25, 0.05, -0.3], [0.3, -0.3], [-0.55, 0.35, 0.2]]
  , [[0.5, 0, -0.5], [0.35, 0.1, -0.45], [0.3, -0.05, 0.25, -0.5], [0.45, 0.05, -0.5], [-0.2, 0.2], [0.45, -0.2, -0.25]]
  , [[-0.3, -0.25, 0.55], [-0.2, 0, 0.2], [-0.35, 0.4, -0.25, 0.2], [-0.5, 0.05, 0.45], [-0.25, 0.25], [-0.35, 0.1, 0.25]] ]

sumParts :: [[Double]] -> [Int] -> Double     -- 部品の点数の合計
sumParts pw d = foldl' (+) 0 (zipWith (\r v -> at' r v 0) pw d)

frameSel :: Float -> RGB -> Box -> Picture    -- えらばれた枠
frameSel sw c (x, y, w, h) = Color (col c) (frameTL sw x y w h)
