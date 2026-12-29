-- ============================================
-- 05 あって当たり前・あるとうれしい（狩野モデル）─ 「あったらどう？」「なかったらどう？」の 2 つを組で聞くと、機能の性格が見えてくる。
--   魅力（あるとうれしい、なくても平気）・一元（あるほどうれしく、ないほど不満）・当たり前（あって当然、ないと不満）・無関心・逆（ないほうがよい）
-- 2 つの答え（5 通り × 5 通り）を表に当てて分類する。狩野紀昭らの「魅力的品質と当り前品質」（1984）の考え方。分類の表には、細かい所がちがう版もある。
-- ↑↓ 機能をえらぶ　← → 時間（慣れ）　クリック 表の升目を読む　スペース 別の人たち　A 自動　R 最初から　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', intercalate)
import Data.Maybe (fromMaybe)
import qualified Data.Map.Strict as Map
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word32, Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

answers :: [String]                           -- 5 つの答え：気に入る・当然だ・何とも思わない・しかたない・気に入らない
answers = ["like", "expect", "neutral", "accept", "dislike"]

kTab :: [String]                              -- 行 = あるときの答え、列 = ないときの答え
kTab = ["QAAAO", "RIIIM", "RIIIM", "RIIIM", "RRRRQ"]

kinds :: String                               -- 分類：魅力・一元・当たり前・無関心・逆・矛盾
kinds = "AOMIRQ"

kindName, kindJa :: Char -> String
kindName k = fromMaybe "?" (lookup k [('A', "attractive"), ('O', "one-dim."), ('M', "must-be"), ('I', "indiff."), ('R', "reverse"), ('Q', "question.")])
kindJa k = fromMaybe "" (lookup k [('A', "魅力"), ('O', "一元"), ('M', "当たり前"), ('I', "無関心"), ('R', "逆"), ('Q', "矛盾")])

kindCol :: Char -> RGB
kindCol k = fromMaybe rimC (lookup k [('A', (255, 200, 116)), ('O', (226, 124, 88)), ('M', (158, 190, 212)), ('I', (120, 104, 92)), ('R', (176, 120, 168)), ('Q', (70, 58, 52))])

feats :: [(String, (Double, Double))]         -- ★ 植えた答えの中心（あるとき, ないとき）（0 = 気に入る 〜 4 = 気に入らない。この教材で決めた模型）
feats = [("slow fade, like a sunset", (0.2, 2.0)), ("fine control of brightness", (0.2, 3.7)), ("switch is easy to find", (1.6, 3.9)), ("colour of the box", (2, 2)), ("changes colour by itself", (3.8, 0.7))]

spread0 :: Double                             -- ★ 答えのばらつき
spread0 = 0.75

nPk :: Int                                    -- ★ 人数
nPk = 80

kindOf :: Int -> Int -> Char
kindOf f d = at' (at' kTab f "") d 'Q'

-- 慣れの模型：魅力 → 一元 → 当たり前。はじめ魅力だった機能だけが動く（t = 0〜1。この教材で決めた模型）
agedMean :: Int -> Double -> (Double, Double)
agedMean k t | k /= 0 = m
             | otherwise = (fst m + clampv (t * 2 - 1) 0 1 * 1.5, snd m + clampv (t * 2) 0 1 * 1.9)
  where m = snd (at' feats k ("", (2, 2)))

type Counts = Map.Map (Int, Int) Int          -- （あるときの答え, ないときの答え）→ 人数

askKano :: Int -> Double -> Int -> Double -> Int -> Counts     -- 合成の回答：中心 + 誤差 を、いちばん近い答えに丸める
askKano k t n sd seed = Map.fromListWith (+) (map (\p -> (p, 1)) (withSeed seed (mapR (const one) [1 .. n])))
  where (mf, md) = agedMean k t
        one = randn >>= \a -> randn >>= \b -> let { !f = near5 (mf + sd * a); !d = near5 (md + sd * b) } in pure (f, d)
        near5 v = max 0 (min 4 (jsRound v))

tally :: Counts -> [Int]                      -- 分類ごとの人数（kinds の順）
tally c = [ sum [ v | ((f, d), v) <- Map.toList c, kindOf f d == k ] | k <- kinds ]

pushes :: [Int] -> (Double, Double)           -- (あると満足がふえる人の割合, ないと不満がふえる人の割合)
pushes q = (i2d (g 0 + g 1) / n, i2d (g 1 + g 2) / n)
  where g i = at' q i 0
        n = i2d (max 1 (sum (take 4 q)))

topKind :: [Int] -> Char
topKind q = at' kinds (argMax (map i2d q)) 'I'

-- 満足の 3 つの曲線（式は、この教材で決めた模型）
joyA, joyO, joyM :: Double -> Double
joyA x = (exp (2 * x) - 1) / (exp 2 - 1)                             -- 魅力：0 から始まり、だんだん急に上がる
joyO x = 2 * x - 1                                                   -- 一元：まっすぐ
joyM x = negate (exp (-2 * x) - exp (-2)) / (1 - exp (-2))           -- 当たり前：どんなによくしても 0 より上に行かない

data World = World { wFeat :: !Int, wAge :: !Double, wSeed :: !Int, wTabs :: [Counts], wPick :: !(Maybe (Int, Int)), wClock, wSway :: !Double, wAuto :: !Bool }

start5 :: World
start5 = ask5 (World 0 0 1 [] Nothing 0 0 True)

ask5 :: World -> World
ask5 w = w { wTabs = forceList [ askKano k (wAge w) nPk spread0 (500 + 31 * wSeed w + k) | k <- [0 .. length feats - 1] ] }

main :: IO ()
main = runSketch (sketch "110-05 Kano model" start5)
  { skBack  = col walnutC
  , skStart = \_ -> printSelfTest selfTest >> pure start5
  , skStep  = \_ dt w -> pure (step (secs dt) w)
  , skDraw  = draw
  , skEvent = event }

step :: Double -> World -> World
step dt w0
  | wAuto w && wClock w > 0.16 && wFeat w == 0 && wAge w < 1 = if wClock w > 0.32 then ask5 w { wClock = 0, wAge = min 1 (wAge w + 0.05) } else w
  | wAuto w && wClock w > 3 = let k = (wFeat w + 1) `mod` 5 in ask5 (if k == 0 then w { wClock = 0, wFeat = 0, wPick = Nothing, wAge = 0, wSeed = wSeed w + 1 } else w { wClock = 0, wFeat = k, wPick = Nothing })
  | otherwise = w
  where w = w0 { wClock = wClock w0 + dt, wSway = wSway w0 + dt }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Taken for granted, or a delight: the Kano model"
      ("up/down: feature   left/right: time (getting used, " ++ fmtN (100 * wAge w) 0 ++ " %)   click: read a cell   space: other people   A: auto " ++ onOff (wAuto w) ++ "   R: restart   S: save")
  , drawFeat w 32 128 w1 (envH env - 176)
  , drawTab w (66 + w1) 128 w2 (envH env - 176)
  , drawJoy w x3 128 (envW env - x3 - 32) (envH env - 176)
  , footNote env ("Synthetic answers of " ++ show nPk ++ " people. How features map to answers is our own model")
  , drawSelfTest env selfTest ]
  where (w1, w2) = widths env
        x3 = 122 + w1 + w2

widths :: Env -> (Float, Float)
widths env = (min 400 (envW env * 0.3), min 430 (envW env * 0.33))

countsOf :: World -> Int -> Counts
countsOf w k = at' (wTabs w) k Map.empty

drawFeat :: World -> Float -> Float -> Float -> Float -> Picture
drawFeat w x y wd h = Pictures
  [ txt 14 inkC x (y - 10) "features of the lamp"
  , Pictures [ Pictures (Color (col (if on then mixCol boardC glowC 0.22 else boardC)) (rrect x yy wd hh 6) : txt 14 (if on then inkC else dimC) (x + 10) (yy + 23) nm : txtR 14 (if t == 'I' then dimC else kindCol t) (x + wd - 10) (yy + 23) (kindName t)
                 : [ Color (col (kindCol c)) (rectTL (x + 10 + unitW * i2f a) (yy + hh - 22) (max 0 (unitW * i2f n - 1)) 11) | (c, (a, n)) <- zip kinds (zip (scanl (+) 0 q) q), n > 0 ])
             | (k, (nm, _)) <- zip [0 ..] feats, let { yy = y + i2f k * (hh + 6); q = tally (countsOf w k); t = topKind q; on = k == wFeat w } ]
  , if h2 > 120 then Pictures [wallBox (x, y2, wd, h2) (Just (y2 + h2 - 50)) [put lampNow lx (y2 + h2 - 32) (h2 * 0.78)], extra] else Blank ]
  where
    hh = min 66 (h * 0.11)
    unitW = (wd - 20) / i2f nPk
    y2 = y + 5 * (hh + 6) + 12
    h2 = h - 5 * (hh + 6) - 12
    lx = x + wd * 0.42
    u = 0.5 - 0.5 * cos (wSway w * 1.1)
    base = lampOfD [0, 1, 0, 0, 1, 1]
    lampNow = case wFeat w of
      0 -> base { lLum = 0.06 + 0.9 * u, lWm = 1, lCol = mixCol (206, 90, 60) (lCol base) u }
      1 -> base { lLum = 0.12 + (0.85 * i2d (floorI (u * 5.99))) / 5 }
      4 -> base { lWm = 0.5 + 0.5 * sin (wSway w * 0.9) }
      _ -> base
    extra = case wFeat w of
      2 -> Color (col (255, 236, 190)) (Pictures [circleAt lx (y2 + h2 - 34) (11 + 3 * d2f u), polyline 2 [(lx + 90, y2 + h2 - 70), (lx + 14, y2 + h2 - 38)]])
      3 -> Pictures [ Color (col c) (rrect (x + wd * 0.7 + i2f i * 34) (y2 + h2 - 64) 30 34 3) | (i, c) <- zip [0 :: Int ..] [clayC, sageC, mistC] ]
      _ -> Blank

cellSize :: Float -> Float
cellSize wd = min 62 ((wd - 100) / 5)

drawTab :: World -> Float -> Float -> Float -> Float -> Picture
drawTab w x y wd h = Pictures
  [ txt 14 inkC x (y - 10) "look the two answers up in the table"
  , txt 14 mistC x0 (y + 14) "how do you feel if it is absent? ->", txtR 14 glowC (x0 - 6) (y + 38) "if there"
  , Pictures [ Pictures [txtC 14 dimC (x0 + (i2f i + 0.5) * cs) (y + 38) (show (i + 1)), txtR 14 dimC (x0 - 6) (y0 + (i2f i + 0.5) * cs + 4) (show (i + 1) ++ " " ++ a)] | (i, a) <- zip [0 :: Int ..] answers ]
  , Pictures [ cell f d | f <- [0 .. 4], d <- [0 .. 4] ]
  , case wPick w of
      Just (f, d) -> Pictures [frameSel 2 inkC (x0 + i2f d * cs, y0 + i2f f * cs, cs, cs), txt 14 inkC x yy ("there: " ++ at' answers f "" ++ ", absent: " ++ at' answers d "" ++ " -> " ++ kindName (kindOf f d))]
      Nothing -> txt 14 (if t == 'I' then dimC else kindCol t) x yy ("most frequent: " ++ kindName t ++ " (" ++ show (at' q (argMax (map i2d q)) 0) ++ " of " ++ show nPk ++ ")")
  , txt 14 dimC x (yy + 22) "Attractive  One-dimensional  Must-be", txt 14 dimC x (yy + 42) "Indifferent  Reverse  Questionable"
  , boardBox (gx g) (gy g) (gw g) (gh g), txt 14 inkC (gx g) (gy g - 10) "raises joy (up), prevents anger (right)"
  , Pictures [ txtC 14 dimC (gX g v) (gy g + gh g + 18) (tickN v) | v <- [0, 0.5, 1] ], Pictures [ txtR 14 dimC (gx g - 6) (gY g v + 5) (tickN v) | v <- [0, 1] ]
  , Pictures [ Pictures [Color (col (kindCol (topKind qk))) (circleAt (gX g b) (gY g a) (if k == wFeat w then 18 else 10)), if k == wFeat w then Color (col inkC) (ringAt (gX g b) (gY g a) 24 2) else Blank] | k <- [0 .. 4], let { qk = tally (countsOf w k); (a, b) = pushes qk } ] ]
  where
    cs = cellSize wd
    c = countsOf w (wFeat w)
    mx = max 1 (maximum (0 : Map.elems c))
    (x0, y0) = (x + 96, y + 48)
    q = tally c
    t = topKind q
    yy = y0 + 5 * cs + 26
    g = G (x + 40) (yy + 74) (min (wd - 50) 250) (max 80 (h - (yy - y) - 100)) 0 1 0 1
    cell f d = Pictures
      [ Color (col (mixCol (kindCol k) boardC 0.62)) (rrect (px + 1) (py + 1) (cs - 2) (cs - 2) 4)
      , if v > 0 then Color (col (kindCol k)) (circleAt (px + cs / 2) (py + cs / 2) ((cs - 8) * sqrt (i2f v / i2f mx))) else Blank
      , txt 14 (mixCol (kindCol k) inkC 0.6) (px + 5) (py + 17) [k]
      , if v > 0 then txtC 14 (if i2f v / i2f mx > (0.25 :: Float) then walnutC else inkC) (px + cs / 2) (py + cs / 2 + 6) (show v) else Blank ]
      where k = kindOf f d
            v = Map.findWithDefault 0 (f, d) c
            (px, py) = (x0 + i2f d * cs, y0 + i2f f * cs)

drawJoy :: World -> Float -> Float -> Float -> Float -> Picture
drawJoy w x y wd h = Pictures
  [ boardBox x y wd (gh g), txt 14 inkC x (y - 10) "3 curves of satisfaction (model)"
  , Color (col rimC) (polyline 1.5 [(x, gY g 0), (x + wd, gY g 0)])
  , txt 14 dimC (x + 8) (y + 20) "joy", txt 14 dimC (x + 40) (y + gh g - 10) "anger", txtR 14 dimC (x + wd) (y + gh g + 20) "how well it is done ->"
  , Pictures [ Pictures [drawCurve g (if on then kindCol k else mixCol (kindCol k) boardC 0.45) (if on then 5 else 2.5) 80 f, Color (col (kindCol k)) (circleAt (gX g u) (gY g (f u)) (if on then 16 else 9))] | (k, f) <- [('A', joyA), ('O', joyO), ('M', joyM)], let on = k == t ]
  , txtR 14 (kindCol 'A') (gX g 0.70) (gY g (joyA 0.72) - 14) "attractive", txtR 14 (kindCol 'O') (gX g 0.36) (gY g (joyO 0.33) - 6) "one-dim.", txt 14 (kindCol 'M') (gX g 0.5) (gY g (joyM 0.5) + 26) "must-be"
  , para x (y + gh g + 46) wd (if t == 'I' then dimC else kindCol t) msg
  , para x (y + gh g + 142) wd dimC (if wFeat w == 0 then "left/right: with time a delight becomes one-dimensional, then taken for granted (our model)" else "People disagree about the class. Look at the split, not only at the majority") ]
  where
    g = G x y wd (min (wd * 1.5) (h * 0.62)) 0 1 (-1.08) 1.08
    u = 0.5 - 0.5 * cos (wSway w * 1.1)
    t = topKind (tally (countsOf w (wFeat w)))
    msg = case t of
      'A' -> "Attractive: nobody complains when it is absent, so asking for complaints never finds it"
      'O' -> "One-dimensional: the better it is, the more they like it; too little makes them unhappy"
      'M' -> "Must-be: no praise when it is there, strong complaints when it is missing"
      'R' -> "Reverse: many people would rather not have it"
      _ -> "Indifferent: with or without it, satisfaction stays the same"

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just KU -> pure w { wFeat = (wFeat w + 4) `mod` 5, wPick = Nothing, wAuto = False }
  Just KD -> pure w { wFeat = (wFeat w + 1) `mod` 5, wPick = Nothing, wAuto = False }
  Just KR -> pure (ask5 w { wAge = clampv (wAge w + 0.1) 0 1, wAuto = False })
  Just KL -> pure (ask5 w { wAge = clampv (wAge w - 0.1) 0 1, wAuto = False })
  Just (KC ' ') -> pure (ask5 w { wSeed = wSeed w + 1, wAuto = False })
  Just (KC 'a') -> pure w { wAuto = not (wAuto w), wClock = 0 }
  Just (KC 'r') -> pure start5
  Just (KC 's') -> saveSvg "kano" env (draw env w) >> pure w
  _ -> pure (maybe w hit (clickOf env ev))
  where
    hit p@(mx, my) = let { (w1, w2) = widths env; cs = cellSize w2; x0 = 162 + w1; y0 = 176 }
                     in if inBox p (x0, y0, 5 * cs, 5 * cs) then w { wPick = Just (min 4 (floor ((my - y0) / cs)), min 4 (floor ((mx - x0) / cs))), wAuto = False } else w

-- ---------- やってみよう ----------
-- 1. ↑↓ で 5 つの機能を見て、丸の集まる場所と分類の関係をつかもう
-- 2. 「ゆっくり消える」で → を押し、魅力 → 一元 → 当たり前と動くようすを見よう。身のまわりで、そうなったものは？
-- 3. 表の左上と右下が「矛盾」なのはなぜ？　クリックして、2 つの答えを声に出して読んでみよう
-- 4. ★ feats に、自分が考えたランプの機能を足そう（答えの中心は、あなたの予想でよい）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("5 × 5 = 25 通りの答えの組すべてに、分類が 1 つずつある（魅力 3・一元 1・当たり前 3・無関心 9・逆 7・矛盾 2）", length cells == 25 && [ length (filter (== k) cells) | k <- kinds ] == [3, 1, 3, 9, 7, 2])
  , ("質問の「ある」と「ない」を入れかえると、魅力・一元・当たり前は「逆」になる", and [ (a `notElem` "AOM" || b == 'R') && (a == 'Q') == (b == 'Q') && (a == 'I') == (b == 'I') | f <- [0 .. 4], d <- [0 .. 4], let { a = kindOf f d; b = kindOf d f } ])
  , ("3 つの曲線はどれも右上がり", all (\f -> and (zipWith (\a b -> f b > f a) xs (drop 1 xs))) [joyA, joyO, joyM])
  , ("魅力は 0 以上、当たり前は 0 以下。両はしの値も合う", all (\x -> joyA x >= -1e-12 && joyM x <= 1e-12) xs && and [near (joyA 0) 0 1e-9, near (joyA 1) 1 1e-9, near (joyM 0) (-1) 1e-9, near (joyM 1) 0 1e-9, near (joyO 0) (-1) 1e-9, near (joyO 1) 1 1e-9])
  , ("80 人の多数決で、植えた 5 つの性格を当てる（30 回中 " ++ show hit ++ " 回）", hit >= 28)
  , ("慣れの模型では、魅力 → 一元 → 当たり前の順に動く（" ++ intercalate " → " (map kindJa sq3) ++ "）", sq3 == "AOM")
  , ("人数の合計は保たれ、2 つの力は 0〜1", sum q == 300 && a0 >= 0 && a0 <= 1 && b0 >= 0 && b0 <= 1 && a0 > 0.6 && b0 > 0.5) ]
  where
    cells = concat kTab
    xs = [ i2d i / 50 | i <- [0 .. 50] ]
    hit = length [ () | s <- [0 .. 5], (k, want) <- zip [0 ..] "AOMIR", topKind (tally (askKano k 0 nPk spread0 (50 + s * 7 + k))) == want ]
    sq3 = [ topKind (tally (askKano 0 t 400 spread0 77)) | t <- [0, 0.5, 1] ]
    q = tally (askKano 1 0 300 spread0 9)
    (a0, b0) = pushes q

-- ==================================================
-- ここから下は「ランプ工房の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（工房のランプ：くるみの木、電球のあかり、真ちゅう、夕方のしっくいの壁）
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

-- ---- いちばん大きいものの番号（同点なら小さい番号）
argMax :: [Double] -> Int
argMax xs = case zip [0 ..] xs of
  [] -> 0
  (p : ps) -> fst (foldl' (\a b -> if snd b > snd a then b else a) p ps)

-- ---- 角の丸い長方形
-- 角の丸い長方形（左上 (x, y)、角の半径 r）
rrect :: Float -> Float -> Float -> Float -> Float -> Picture
rrect x y w h r = if w <= 0 || h <= 0 then Blank else Polygon (rrPts x y w h r)

rrPts :: Float -> Float -> Float -> Float -> Float -> [Point]
rrPts x y w h r0 = concat [ corner cx cy a | (cx, cy, a) <- [(x + w - r, y + r, -90), (x + w - r, y + h - r, 0), (x + r, y + h - r, 90), (x + r, y + r, 180)] ]
  where
    r = max 0 (min r0 (min w h / 2))
    n = if r > 7 then 5 else 3 :: Int
    corner cx cy a = [ (cx + r * cos t, cy + r * sin t) | k <- [0 .. n], let t = (a + 90 * i2f k / i2f n) * pi / 180 ]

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
lampOfD :: [Int] -> Lamp
lampOfD d = Lamp wt wb bu 0.35 (pick 1 [0.62, 0.8, 1]) (at' shadeCols (at' d 2 0) walnutC) (pick 3 [1, 0.5, 0]) (pick 4 [0.42, 0.95]) (at' d 5 0)
  where
    (wt, wb, bu) = at' [(0.15, 0.31, 0.12), (0.11, 0.4, 0), (0.26, 0.26, 0)] (at' d 0 0) (0.2, 0.2, 0)
    pick k xs = at' xs (at' d k 0) 0.5

-- ---- 植えた答え：ことばごとの、部品の点数（この教材で決めた模型。人についての事実ではない）。項目ごとの合計は 0
frameSel :: Float -> RGB -> Box -> Picture    -- えらばれた枠
frameSel sw c (x, y, w, h) = Color (col c) (frameTL sw x y w h)
