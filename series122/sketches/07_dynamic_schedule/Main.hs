-- ============================================
-- 07 予定はずれる ─ 本棚を作る 10 の仕事。ロボットの時間はほぼ決まっているが、人の時間は毎回ちがう。どんな予定の立て方が、ずれに強い？
-- 固定：平均の時間で立てた予定。先に終わっても、予定の時刻まで始めない。　その場：手があいた人が、できる仕事のうち先が長いものを取る。　余裕：時間を長めに見て、固定の予定を立てる。
-- 「早く終わる」と「約束を守る」は、別のものさし。その場で決めるやり方は、これから何秒かかるかを知らない（自己テストで確かめる）。
-- 人の時間のばらつき（対数正規分布）と仕事の数字は、この教材で決めた模型。
-- ← → 人のばらつき　↑↓ 余裕　N 次の日　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Exception (evaluate)
import Data.Bits (shiftR, xor, (.|.))
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (find, foldl', nub, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

data Job = Job { jName :: String, jHuman, jRobot :: !Double, jPre :: [Int] }

jobs :: [Job]                                 -- ★ 名前、人の平均の秒、ロボットの秒、先にすませる仕事
jobs =
  [ Job "cut board" 9 5 [], Job "cut shelf" 8 5 [], Job "sand board" 7 6 [0], Job "sand shelf" 7 6 [1], Job "groove" 9 6 [2]
  , Job "holes" 6 4 [3], Job "carve" 10 12 [2], Job "assemble" 8 10 [4, 5], Job "back" 5 5 [7], Job "oil" 7 9 [8, 6] ]

nJob, days :: Int                             -- 仕事の数、くり返す日数
nJob = length jobs
days = 240

ways :: [String]
ways = ["fixed plan", "decide on the spot", "plan with slack"]

type Dur = [(Double, Double)]                 -- 仕事ごとの (人の秒, ロボットの秒)

-- ---- 1 日ぶんの時間。人の時間は、平均が決めた秒になる対数正規分布
chance :: Int -> Double -> Dur
chance seed sd = withSeed (700 + seed * 13) (mapM (\j -> fmap (\z -> let !a = jHuman j * exp (sd * z - sd * sd / 2) in (a, jRobot j)) randn) jobs)

order :: [(Int, Job)]                         -- その仕事から終わりまでの長さが、長い順（同じなら番号順）
order = map snd (sortOn (\(t, (i, _)) -> (-t, i)) (zip tails (ixs jobs)))
  where { tails = map tailOf [0 .. nJob - 1]; tailOf i = maybe 0 (\j -> min (jHuman j) (jRobot j)) (listToMaybe (drop i jobs)) + maxOf (0 : [ tailOf k | (k, j) <- ixs jobs, i `elem` jPre j ]) }

timeOf :: Dur -> Int -> Int -> Double
timeOf d i r = let (a, b) = at' d i (0, 0) in if r == 1 then b else a

-- ---- 手があいたら、できる仕事のうち先が長いものを取る。かかる時間は「終わったとき」にだけ見る
online :: Dur -> [Bar]
online dur = go 0 Nothing Nothing [] order
  where
    go :: Double -> Maybe (Int, Double) -> Maybe (Int, Double) -> [Int] -> [(Int, Job)] -> [Bar]
    go t hu ro done left
      | length done >= nJob = []
      | otherwise = new1 ++ new0 ++ go n (keep hu') (keep ro') (ended hu' ++ ended ro' ++ done) left0
      where
        (ro', new1, left1) = takeJob 1 ro left             -- ロボットが先に取る
        (hu', new0, left0) = takeJob 0 hu left1
        takeJob r busy ls = case (busy, find (all (`elem` done) . jPre . snd) ls) of
          (Nothing, Just (i, j)) -> let !e = t + timeOf dur i r in (Just (i, e), [Bar r t e (jName j) i], filter ((/= i) . fst) ls)
          _ -> (busy, [], ls)
        n = minOf (map snd (catM [hu', ro']))
        over q = snd q <= n + 1e-12
        keep m = case m of { Just q | not (over q) -> m; _ -> Nothing }
        ended m = [ i | q@(i, _) <- catM [m], over q ]
    catM = concatMap (maybe [] (: []))

draft :: Double -> [Bar]                      -- 予定を立てる：人の時間を k 倍と見て並べる
draft k = online [ (jHuman j * k, jRobot j) | j <- jobs ]

follow :: [Bar] -> Dur -> [Bar]               -- 立てた予定どおりに進める。予定の時刻・先の仕事・手があくのを、全部待つ
follow plan dur = go (0, 0) Map.empty plan
  where
    go :: (Double, Double) -> Map.Map Int Double -> [Bar] -> [Bar]
    go free@(f0, f1) en bs = case bs of
      [] -> []
      (q : rest) -> let { i = bId q; r = bWho q; t = maxOf (b0 q : (if r == 0 then fst free else snd free) : [ Map.findWithDefault 0 p en | j <- take 1 (drop i jobs), p <- jPre j ]); !e = t + timeOf dur i r }
                    in q { b0 = t, b1 = e } : go (if r == 0 then (e, f1) else (f0, e)) (Map.insert i e en) rest

endOf :: [Bar] -> Double
endOf = maxOf . map b1

data Way = Way { wRun :: [Bar], wSay :: !Double }             -- 進み方と、約束の時刻

waysOf :: ([Bar], [Bar]) -> Dur -> [Way]
waysOf (a, c) d = [Way (follow a d) (endOf a), Way (online d) (endOf a), Way (follow c d) (endOf c)]

plans :: Double -> ([Bar], [Bar])
plans slack = (draft 1, draft slack)

many :: Double -> Double -> [([Double], Int)]                 -- 240 日ぶんの、終わる時刻と、約束を守れた回数
many sd slack = [ (ts, length [ () | (t, s) <- q, t <= s + 1e-9 ]) | k <- [0 .. 2], let { q = [ at' r k (0, 0) | r <- rs ]; ts = forceD (map fst q) } ]
  where { ps = plans slack; rs = [ map (\w -> (endOf (wRun w), wSay w)) (waysOf ps (chance (1000 + s) sd)) | s <- [0 .. days - 1] ] }

data World = World { spread, slackK :: !Double, day :: !Int, runs :: ![Way], lots :: ![([Double], Int)], playT :: !Double, demo, held :: !Int, auto :: !Bool }

start07 :: World
start07 = allDays (World 0.35 1.3 1 [] [] 0 0 0 True)

allDays, oneDay :: World -> World
allDays w = let m = many (spread w) (slackK w) in sumOf (map (sumOf . fst) m) `seq` oneDay w { lots = m }
oneDay w = w { runs = waysOf (plans (slackK w)) (chance (day w) (spread w)), playT = 0 }

main :: IO ()
main = runSketch (sketch "122-07 Plans drift" start07)
  { skBack = col buna
  , skStart = \_ -> printSelfTest selfTest >> evaluate start07
  , skStep = \_ dt w -> evaluate (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "dynamic-schedule" env (scene env w) >> pure w
      k -> evaluate (onEvent env ev k w) }

step :: Double -> World -> World
step dt w0
  | playT w <= maxOf (map (endOf . wRun) (runs w)) + 12 = w
  | not (auto w) = w { playT = 0 }
  | d == 2 = allDays n { spread = if spread w > 0.3 then 0.1 else 0.45 }
  | otherwise = oneDay n
  where { w = w0 { playT = playT w0 + dt * 7 }; d = (demo w + 1) `mod` 4; n = w { day = day w + 1, demo = d } }

scene :: Env -> World -> Picture
scene env w = screen env "Plans drift" "LEFT RIGHT spread of the human's times   UP DOWN slack   N next day   A auto   R restart   S save" "The way times vary is a model made up for this lesson" (auto w) b (board b w) (side env w)
  where (b, _) = stage env 0.63

board :: Box -> World -> [Picture]
board (x, y, w, h) wd =
  [ boxA 255 (70, 96, 84) x y w h, boxA 255 bunad x (y + h - 10) w 10, sayFit ("Timetable: day " ++ show (day wd) ++ " (the human's speeds are the same in all three)") (x + 18) (y + 26) panelc 14 L (w - 36) ]
  ++ concat [ [ roundA 255 panelc 6 (x + 12) q (w - 24) bh, say nm (x + 24) (q + 19) ink 14 L, laneChart (x + 22) (q + 28) (w - 48) (bh - 36) 80 (wRun r) (min 80 (playT wd)), dashL okc 2.5 px (q + 24) px (q + bh - 22), say ("due " ++ fmtN (wSay r) 0) px (q + 19) okc 14 C ]
              ++ [ say (fmtN t 0 ++ " s " ++ (if t <= wSay r then "on time" else "late")) (x + w - 24) (q + 19) (if t <= wSay r then okc else akad) 14 R | playT wd >= t ]
            | (k, (nm, r)) <- ixs (zip ways (runs wd)), let { q = y + 42 + i2f k * (bh + 12); t = endOf (wRun r); px = x + 80 + (w - 106) * d2f (wSay r) / 80 } ]
  ++ (if sh < 60 then [] else concat [ shelf (x + w * (0.18 + 0.32 * i2f k)) r | (k, r) <- ixs (runs wd) ])
  where
    bh = h * 0.225
    by = y + 48 + 3 * (bh + 12)
    sh = y + h - 14 - by
    s = sh / 100
    shelf cx r = [ plank buna (cx + a * s) (by + 8 * s) (8 * s) (84 * s) | (i, a) <- [(0, -42), (1, 34)], n > i ] ++ [ plank bunal (cx - 40 * s) (by + (10 + i2f i * 25) * s) (80 * s) (6 * s) | i <- [0 .. 3], n > 2 + i ]
      ++ [ dotA 255 (if on 0 then aka else off) (cx - 66 * s) (by + 60 * s) (24 * s), roundA 255 (if on 1 then tetsu else off) 4 (cx + 54 * s) (by + 48 * s) (24 * s) (24 * s), say (show n ++ "/10") (cx + 66 * s) (by + 38 * s) panelc 14 C ]
      where { n = length (filter ((<= playT wd) . b1) (wRun r)); on q = any (\z -> bWho z == q && playT wd >= b0 z && playT wd < b1 z) (wRun r); off = (120, 130, 120) }

knobs :: Env -> [Knob]
knobs env = [ Knob (x + 20) yy (w - 40) 0 0.8, Knob (x + 20) (yy + 48) (w - 40) 1 2 ] where { (_, (x, y, w, h)) = stage env 0.63; yy = y + 214 + 3 * h * 0.13 }

side :: Env -> World -> Picture
side env wd = Pictures (
  sheet x y w h (show days ++ " days, again and again")
  : concat [ hist (y + 60 + i2f k * (hh + 44)) k nm r (wSay q) | (k, (nm, r, q)) <- ixs (zip3 ways (lots wd) (runs wd)) ]
  ++ [ drawKnob k (held wd == i) v nm s | (i, (k, (v, nm, s))) <- zip [1 ..] (zip (knobs env) [(spread wd, "spread of the human's times", "about +-" ++ fmtN (spread wd * 100) 0 ++ " %"), (slackK wd, "slack in the plan", "x " ++ fmtN (slackK wd) 1)]) ])
  where
    (_, (x, y, w, h)) = stage env 0.63
    (hh, gl, wd') = (h * 0.13, x + 20, w - 40)
    px t = gl + d2f (clampv (t - 20) 0 70 / 70) * wd'
    hist q k nm (ts, keep) due =
      [ roundA 255 (246, 239, 224) 4 gl q wd' hh ]
      ++ [ boxA 255 (if 20 + i2d i * 2 + 1 <= due then (112, 160, 126) else (214, 128, 108)) (gl + i2f i / 35 * wd' + 1) (q + hh - v) (wd' / 35 - 1.5) v | (i, c) <- ixs (U.toList bins), c > 0, let v = i2f c / i2f top * (hh - 4) ]
      ++ [ seg 255 2 okc (px due) q (px due) (q + hh), sayFit nm gl (q - 7) ink 14 L (wd' * 0.42), sayFit ("mean " ++ fmtN (meanOf ts) 0 ++ " s, on time " ++ pc (i2d keep / i2d days)) (x + w - 20) (q - 7) ink 14 R (wd' * 0.56) ]
      ++ [ say (fmtN t 0 ++ " s") (px t) (q + hh + 16) dimc 14 (if t < 30 then L else C) | k == (2 :: Int), t <- [20, 40, 60, 80] ]
      where { bins = U.accum (+) (U.replicate 35 0) [ (clampI (floorI ((t - 20) / 2)) 0 34, 1 :: Int) | t <- ts ]; top = max 40 (U.foldl' max 0 bins) }

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start07
  Ch 'n' -> oneDay m { day = day w + 1 }
  ArrR -> allDays m { spread = min 0.8 (spread w + 0.05) }
  ArrL -> allDays m { spread = max 0 (spread w - 0.05) }
  ArrU -> allDays m { slackK = min 2 (slackK w + 0.1) }
  ArrD -> allDays m { slackK = max 1 (slackK w - 0.1) }
  _ -> case knobEvent (knobs env) env ev (held w) of
    Grab i v -> turn i v m { held = i }
    Slide i v -> turn i v w
    Drop -> w { held = 0 }
    NoKnob -> w
  where
    m = w { auto = False }
    turn i v q | i == 1 = let u = i2d (jsRound (v * 50)) / 50 in if u == spread q then q else allDays q { spread = u }
               | otherwise = let u = i2d (jsRound (v * 20)) / 20 in if u == slackK q then q else allDays q { slackK = u }

-- ---------- やってみよう ----------
-- 1. ばらつきを 0 にすると、3 つはどう見える？ 少しずつ上げると、最初にくずれるのはどれ？
-- 2. 余裕を 2 倍にすると、約束は守れる。でも、何が悪くなる？
-- 3. その場で決めるやり方は早い。人にとって、こまることはない？（次に何をするか、直前までわからない）
-- 4. 約束の時刻を、その場で決めるやり方でも守れるようにするには？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("どのやり方も、10 の仕事を 1 回ずつ", and [ length r == nJob && length (nub (map bId r)) == nJob | r <- allR ])
  , ("先の仕事が終わってから始まる", and [ b0 a >= maybe 1e9 b1 (find ((== p) . bId) r) - 1e-9 | r <- allR, a <- r, j <- take 1 (drop (bId a) jobs), p <- jPre j ])
  , ("1 人は、同時に 1 つだけ", and [ bId a == bId z || bWho a /= bWho z || b0 a >= b1 z - 1e-9 || b0 z >= b1 a - 1e-9 | r <- allR, a <- r, z <- r ])
  , ("どんなやり方でも、下の限り（長い道・合計の半分）より早くならない", and [ endOf (wRun q) >= low d - 1e-9 | (d, w) <- zip ds ws, q <- w ])
  , ("その場のやり方は、先のことを知らない（終わっていない仕事の時間を変えても、それまでの決め方は同じ）", and [ blind d t | d <- ds, t <- [8, 20, 33] ])
  , ("ばらつきが 0 なら、3 つは同じ", let z = map (endOf . wRun) (waysOf (plans 1) (chance 1 0)) in and [ near a b 1e-9 | a <- z, b <- take 1 z ])
  , ("ばらつくと、その場は平均で早く、余裕は約束を守りやすい", case many 0.35 1.3 of { [(a, ka), (b, _), (c, kc)] -> meanOf b < meanOf a && meanOf c > meanOf a && kc > ka + 20; _ -> False })
  , ("人の時間の平均は、決めた秒のまま", abs (meanOf [ timeOf (chance (5000 + i) 0.4) 0 0 | i <- [0 .. 3999] ] / 9 - 1) < 0.03) ]
  where
    ds = [ chance s 0.5 | s <- [0 .. 29] ]
    ws = map (waysOf (plans 1.3)) ds
    allR = concatMap (map wRun) ws
    low d = let { m = map (uncurry min) d; ls = foldl' (\acc (v, j) -> acc ++ [v + maxOf (0 : [ at' acc p 0 | p <- jPre j ])]) [] (zip m jobs) } in maxOf (ls ++ [sumOf m / 2])
    blind d t = f (online d) == f (online d2)          -- まだ終わっていない仕事の時間を変えても、それまでの決め方は同じか
      where { d2 = foldl' (\acc q -> modifyAt (bId q) (\(a, b) -> let v = b1 q - b0 q + 5 in if bWho q == 0 then (v, b) else (a, v)) acc) d (filter ((> t) . b1) (online d))
            ; f r = [ (bId q, bWho q, fmtN (b0 q) 6) | q <- r, b0 q <= t ] }

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（木工室：ブナの板、チョークの白、工房の赤 = 人、鉄の青 = ロボット、黄土 = 注意）
type RGB = (Float, Float, Float)

buna, bunal, bunad, panelc, ink, dimc, linec, aka, akad, akal, tetsu, tetsud, tetsul, oudo, oudod, skinc, hairc, legc, okc, badc, white0 :: RGB
buna = (224, 198, 160)                        -- 木の色（中・明・暗）
bunal = (240, 224, 198)
bunad = (176, 136, 92)
panelc = (252, 250, 243)                      -- チョークの白
ink = (48, 38, 32)                            -- 文字
dimc = (98, 82, 68)                           -- 小さい文字
linec = (221, 208, 187)
aka = (196, 66, 46)                           -- 工房の赤（人）
akad = (156, 40, 26)
akal = (246, 214, 203)
tetsu = (58, 98, 138)                         -- 鉄の青（ロボット）
tetsud = (30, 66, 104)
tetsul = (206, 220, 232)
oudo = (220, 156, 44)                         -- 黄土（注意）
oudod = (136, 86, 8)
skinc = (236, 196, 160)                       -- 人の絵の、はだ・髪・ズボン
hairc = (86, 62, 50)
legc = (92, 78, 72)
okc = (30, 104, 70)                           -- よい、だめ
badc = (150, 20, 90)
white0 = (255, 255, 255)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)
  where c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

mixCol :: RGB -> RGB -> Double -> RGB         -- 2 つの色のあいだ（t は 0〜1）
mixCol (a, b, c) (d, e, f) t = (m a d, m b e, m c f)
  where m p q = p + (q - p) * d2f (clampv t 0 1)

clampv :: Double -> Double -> Double -> Double   -- はさむ（NaN なら a に戻す）
clampv v a b = if isNaN v || v < a then a else if v > b then b else v

clampI :: Int -> Int -> Int -> Int
clampI v a b = max a (min b v)

sumOf :: [Double] -> Double                   -- 左から順に足す
sumOf = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

maxOf :: [Double] -> Double                   -- 最大（空なら 0）
maxOf xs = case xs of { [] -> 0; (y : ys) -> foldl' max y ys }

minOf :: [Double] -> Double                   -- 最小（空なら 0）
minOf = negate . maxOf . map negate

argMax :: [Double] -> Int                     -- 最大の番号（同点なら小さい番号。空なら 0）
argMax xs = case ixs xs of { [] -> 0; (y : ys) -> fst (foldl' (\p q -> if snd q > snd p then q else p) y ys) }

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

d2f :: Double -> Float                        -- 描くときの Float（NaN と ∞ は 0）
d2f v = if isFin v then realToFrac v else 0

f2d :: Float -> Double
f2d = realToFrac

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

range' :: Double -> Double -> Double -> [Double]  -- a から b まで h ずつ（端もふくむ）
range' a b h = [ a + h * i2d i | i <- [0 .. floorI ((b - a) / h + 1e-6)] ]

ease :: Double -> Double -> Double            -- 時定数 tc 秒で目標へ近づくときの、dt 秒ぶんの割合
ease dt tc = 1 - exp (-dt / tc)

fmtN :: Double -> Int -> String               -- 小数 d 桁で書く
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "-" else "") ++ digits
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

nowS :: Env -> Double                         -- 起動してからの時刻 [秒]
nowS = f2d . envTime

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

digitOf :: Btn -> Int                         -- 数字キー（ちがえば 0）
digitOf b = case b of { Ch c | c >= '1' && c <= '9' -> fromEnum c - 48; _ -> 0 }

clickOf :: Env -> Event -> Maybe (Float, Float)   -- 左ボタンを押した位置（p5.js の mouseX, mouseY）
clickOf env ev = case ev of
  EventKey (MouseButton LeftButton) Down _ p -> Just (mouseXY env p)
  _ -> Nothing

mouseXY :: Env -> (Float, Float) -> (Float, Float)
mouseXY env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

frameDt :: Float -> Double                    -- 1 コマの時間 [秒]（長くても 0.1）
frameDt dt = f2d (min 0.1 dt)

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
say :: String -> Float -> Float -> RGB -> Float -> Align -> Picture
say s x y c sz al = sayFit s x y c sz al 1e9

-- 幅が wMax をこえるときは、横に縮めて書く
sayFit :: String -> Float -> Float -> RGB -> Float -> Align -> Float -> Picture
sayFit s x y c sz0 al wMax =
  let sz = max 14 sz0
      w0 = textW s sz
      k = if w0 > wMax then wMax / w0 else 1
      x' = case al of { L -> x; C -> x - w0 * k / 2; R -> x - w0 * k }
  in Translate x' y (Scale k (-1) (A.label 0 0 sz (col c) (asciiText s)))

-- 幅 w で折り返して書く
sayBox :: String -> Float -> Float -> Float -> RGB -> Picture
sayBox s x y w c = Pictures [ say ln x (y + i2f i * 21) c 14 L | (i, ln) <- ixs (concatMap (wrapText w 14) (lines s)) ]

wrapText :: Float -> Float -> String -> [String]   -- 単語の切れ目で折り返す（空白 2 つは大きな切れ目）
wrapText w size s = go "" (words' s)
  where
    words' str = case break (== ' ') str of
      ("", "") -> []
      (wd, rest) -> let (sp, r) = span (== ' ') rest in (wd, sp) : words' r
    go cur [] = [ cur | not (null cur) ]
    go cur ((wd, sp) : ts)
      | null cur || textW (cur ++ wd) size <= w = go (cur ++ wd ++ sp) ts
      | otherwise = cur : go (wd ++ sp) ts

box, panelBox :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の、角のまるいパネル
box x y w h = panelR 6 x y w h
panelBox x y w h = panelR 6 x y w h

panelR :: Float -> Float -> Float -> Float -> Float -> Picture
panelR r x y w h = Pictures [Color (col panelc) (Polygon ps), Color (col linec) (poly ps)]
  where ps = roundPts r x y w h

roundPts :: Float -> Float -> Float -> Float -> Float -> [(Float, Float)]
roundPts r0 x y w h = [ (cx + r * cos a, cy + r * sin a)
    | (cx, cy, q) <- [(x + w - r, y + h - r, 0), (x + r, y + h - r, 1), (x + r, y + r, 2), (x + w - r, y + r, 3)], k <- [0 .. m], let a = (q + i2f k / i2f m) * pi / 2 ]
  where { r = max 0 (min r0 (min w h / 2)); m = if r > 14 then 9 else 5 :: Int }

roundA :: Float -> RGB -> Float -> Float -> Float -> Float -> Float -> Picture   -- 透明度 a、角の半径 r
roundA a c r x y w h = Color (colA a c) (Polygon (roundPts r x y w h))

frameR :: Float -> RGB -> Float -> Float -> Float -> Float -> Float -> Picture   -- 太さ wt の、角のまるい枠
frameR wt c r x y w h = lineP wt c (let ps = roundPts r x y w h in ps ++ take 1 ps)

boxA :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture     -- 透明度 a、左上が (x, y) の長方形
boxA a c x y w h = Color (colA a c) (rect (x + w / 2) (y + h / 2) w h)

dotA :: Float -> RGB -> Float -> Float -> Float -> Picture              -- 直径 d の円
dotA a c x y d = Translate x y (Color (colA a c) (disc (max 0 d / 2)))

ringAt :: Float -> Float -> RGB -> Float -> Float -> Float -> Picture   -- 透明度 a、太さ wt、直径 d の輪
ringAt a wt c x y d = Translate x y (Color (colA a c) (ring (max 0 d / 2) wt))

lineP :: Float -> RGB -> [(Float, Float)] -> Picture                    -- 折れ線（太さ 1.2 以下は細い線）
lineP = linePA 255

linePA :: Float -> Float -> RGB -> [(Float, Float)] -> Picture
linePA a wt c pts = case pts of
  (_ : _ : _) -> Color (colA a c) (if wt <= 1.2 then Line pts else thickPath wt pts)
  _ -> Blank

seg :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture   -- 透明度 a、太さ wt の線分
seg a wt c x1 y1 x2 y2 = linePA a wt c [(x1, y1), (x2, y2)]

dashSeg :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture  -- 点線
dashSeg a wt c x1 y1 x2 y2 =
  let l = sqrt ((x2 - x1) ^ (2 :: Int) + (y2 - y1) ^ (2 :: Int))
      p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)
  in if not (l > 0) then Blank else Pictures [ linePA a wt c [p s, p (min l (s + 5))] | s <- takeWhile (< l) (iterate (+ 10) 0) ]

fanA :: Float -> RGB -> (Float, Float) -> [(Float, Float)] -> Picture   -- 中心 p から見た形を、三角形に分けて塗る（へこんだ形でもよい）
fanA a c p qs = Color (colA a c) (Pictures (zipWith (\u v -> Polygon [p, u, v]) qs (drop 1 qs)))

hbar :: Float -> Float -> Float -> Float -> Double -> RGB -> Picture    -- 横の棒（0〜1）
hbar x y w h frac c = Pictures [roundA 255 linec (h / 2) x y w h, roundA 255 c (h / 2) x y (max h (w * d2f (clampv frac 0 1))) h]

argMin :: [Double] -> Int                     -- 最小の番号（同点なら小さい番号）
argMin = argMax . map negate

fmod :: Double -> Double -> Double            -- 割った余り（正の数どうし）
fmod a b = a - b * i2d (floorI (a / b))

smooth01 :: Double -> Double                  -- なめらかに 0 → 1
smooth01 u0 = let u = clampv u0 0 1 in u * u * (3 - 2 * u)

-- 時間のかかる絵を、名前をつけて取っておく（同じ大きさなら 1 回だけ作る。40 枚まで）
picBox :: IORef [(String, Picture)]
picBox = unsafePerformIO (newIORef [])
{-# NOINLINE picBox #-}

keepPic :: String -> Picture -> Picture
keepPic k p = unsafePerformIO (atomicModifyIORef' picBox (\m -> case lookup k m of { Just q -> (m, q); Nothing -> (take 40 ((k, p) : m), p) }))
{-# NOINLINE keepPic #-}

-- 作業台：ブナの板を横に並べる（1 回だけ作って取っておく）
woodBg :: Env -> Picture
woodBg env = keepPic (show ("wood", w, h)) (Pictures (go 0 (7 :: Int)))
  where
    (w, h) = (envW env, envH env)
    next q = let q' = (q * 16807) `mod` 2147483647 in (i2f q' / 2147483647, q')
    go y q0
      | y >= h = []
      | otherwise =
          let (t, q1) = next q0
              (gs, q2) = grains (9 :: Int) q1
          in boxA 255 (mixCol (238, 222, 196) (230, 210, 180) (f2d t)) 0 y w 92 : [ linePA 33 1.2 bunad [ (x, y + p + a * sin (x / 170 + f)) | i <- [0 .. ceiling (w / 24) :: Int], let x = i2f i * 24 ] | (p, a, f) <- gs ]
             ++ boxA 56 (120, 86, 50) 0 (y + 90.5) w 1.5 : go (y + 92) q2
    grains n q
      | n <= 0 = ([], q)
      | otherwise = let { (a, q1) = next q; (b, q2) = next q1; (c, q3) = next q2; (r, q4) = grains (n - 1) q3 } in ((6 + a * 80, 2 + b * 5, c * 7) : r, q4)

-- 左上の見出し（木のだぼ 2 本 = 人とロボット）と操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ roundA 255 aka 4 28 20 10 25, roundA 255 tetsu 4 40 20 10 25, say t 60 40 ink 22 L, sayFit s 30 65 dimc 14 L (envW env - 60) ]

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 206) (envH env - 14) (if on then akad else dimc) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> Picture     -- 1 枚の白い板（最後は見出し）
sheet x y w h ttl = Pictures [ roundA 50 (90, 60, 30) 7 (x + 3) (y + 4) w h, roundA 255 panelc 7 x y w h, if null ttl then Blank else sayFit ttl (x + 16) (y + 25) ink 15 L (w - 28) ]

-- 画面の割りつけ：左の窓（幅は画面の fr 倍）と、右の板
stage :: Env -> Float -> (Box, Box)
stage env fr = ((30, 82, w, h), (w + 50, 82, envW env - w - 80, h))
  where { w = envW env * fr; h = envH env - 130 }

-- 画面ぜんたい：見出し、操作、下の注、自動かどうか、窓とその中の絵、右の板
screen :: Env -> String -> String -> String -> Bool -> Box -> [Picture] -> Picture -> Picture
screen env ttl help note au (x, y, w, h) pics side = view env [ woodBg env, hudTitle env ttl help, clipBox x y w h 10 pics, side, say note 30 (envH env - 14) dimc 14 L, autoBadge env au, drawSelfTest env ]

type Box = (Float, Float, Float, Float)       -- 左・上・幅・高さ

inBox :: (Float, Float) -> Box -> Bool        -- 点が四角の中か
inBox (mx, my) (x, y, w, h) = mx >= x && my >= y && mx < x + w && my < y + h

mouseP :: Env -> (Float, Float)               -- いまのマウスの位置（p5.js の mouseX, mouseY）
mouseP env = mouseXY env (envMouse env)

motionOf, releaseOf :: Event -> Bool          -- マウスが動いた、左ボタンを離した
motionOf ev = case ev of { EventMotion _ -> True; _ -> False }
releaseOf ev = case ev of { EventKey (MouseButton LeftButton) Up _ _ -> True; _ -> False }

legend :: Float -> Float -> [(RGB, String)] -> Picture     -- 線の色と名前
legend x y its = Pictures [ Pictures [seg 255 3 c x yy (x + 18) yy, say s (x + 26) (yy + 5) ink 14 L] | (i, (c, s)) <- ixs its, let yy = y + 20 * i2f i ]

pc :: Double -> String                        -- 割合をパーセントで（四捨五入）
pc v = show (jsRound (100 * v)) ++ " %"

pct :: Double -> String                       -- パーセントの数だけ
pct v = show (jsRound (100 * v))

rowKV :: Float -> Float -> Float -> String -> String -> RGB -> Picture      -- 左に名前、右に値（左はし、右はし、文字の線）
rowKV x r y nm v c = Pictures [ sayFit nm x y dimc 14 L (r - x - textW v 15 - 10), say v r y c 15 R ]

triA :: Float -> RGB -> Float -> Float -> Float -> Float -> Float -> Float -> Picture   -- 三角
triA a c x1 y1 x2 y2 x3 y3 = Color (colA a c) (Polygon [(x1, y1), (x2, y2), (x3, y3)])

turnOf :: Double -> Double -> Double -> Maybe Int   -- 自動デモの番：per 秒ごとの切りかわりを、いまの dt 秒でまたいだら、次の番号
turnOf per clock dt = let r = floorI ((clock + dt) / per) in if r /= floorI (clock / per) then Just r else Nothing

r1, r2 :: Double -> Double                    -- 小数 1 桁、2 桁に丸める
r1 v = i2d (jsRound (v * 10)) / 10
r2 v = i2d (jsRound (v * 100)) / 100

sgn :: Double -> Int -> String                -- ＋の符号つきの数
sgn v d = (if v >= 0 then "+" else "") ++ fmtN v d

cutBy :: ((Float, Float) -> Float) -> [(Float, Float)] -> [(Float, Float)]    -- へこみのない形のうち、f ≥ 0 の側だけを残す
cutBy f ps
  | all (\(_, v) -> v >= 0) qs = ps
  | otherwise = concat (zipWith edge qs (drop 1 qs ++ take 1 qs))
  where
    qs = [ (p, f p) | p <- ps ]
    edge (p@(x1, y1), a) ((x2, y2), b)
      | a >= 0 = if b >= 0 then [p] else [p, mid]
      | b >= 0 = [mid]
      | otherwise = []
      where t = a / (a - b)
            mid = (x1 + (x2 - x1) * t, y1 + (y2 - y1) * t)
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

replicateR :: Int -> Rand a -> Rand [a]       -- n 回くり返して結果を順に集める
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

rndRange :: Double -> Double -> Rand Double   -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd
-- ---- 横のつまみ。(kx, ky) = 線の左はし
data Knob = Knob { kx, ky, kw :: !Float, kLo, kHi :: !Double }

drawKnob :: Knob -> Bool -> Double -> String -> String -> Picture        -- つかんでいるか、値、名前、値の文字
drawKnob k hold v nm shown = Pictures
  [ sayFit nm (kx k) (ky k - 13) dimc 14 L (kw k - textW shown 14 - 8), say shown (kx k + kw k) (ky k - 13) ink 14 R
  , capSeg 255 5 linec (kx k) (ky k) (kx k + kw k) (ky k), capSeg 255 5 tetsu (kx k) (ky k) x (ky k), dotA 255 (if hold then aka else tetsu) x (ky k) 16 ]
  where x = kx k + kw k * d2f (clampv ((v - kLo k) / (kHi k - kLo k)) 0 1)

knobHit :: Knob -> (Float, Float) -> Bool
knobHit k (mx, my) = mx > kx k - 10 && mx < kx k + kw k + 10 && abs (my - ky k) < 12

knobValue :: Knob -> (Float, Float) -> Double
knobValue k (mx, _) = kLo k + (kHi k - kLo k) * clampv (f2d ((mx - kx k) / kw k)) 0 1
-- つまみのできごと：つかんだ、うごかした（つまみの番号 1〜 と値）、はなした
data KnobEv = Grab !Int !Double | Slide !Int !Double | Drop | NoKnob

knobEvent :: [Knob] -> Env -> Event -> Int -> KnobEv     -- 最後の数は、いまつかんでいる番号（なければ 0）
knobEvent ks env ev held
  | Just p <- clickOf env ev = maybe NoKnob (\(i, k) -> Grab i (knobValue k p)) (find (\(_, k) -> knobHit k p) (zip [1 ..] ks))
  | releaseOf ev = Drop
  | motionOf ev, held > 0, Just k <- listToMaybe (drop (held - 1) ks) = Slide held (knobValue k (mouseP env))
  | otherwise = NoKnob
-- ---- 形の道具（だ円・弧・曲線・ぼけた光）
ell :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture      -- 塗っただ円（透明度、色、中心、横と縦の直径）
ell a c x y w h = if w > 0.01 && h > 0.01 then Color (colA a c) (Translate x y (Scale 1 (h / w) (disc (w / 2)))) else Blank

arcPts :: Float -> Float -> Float -> Float -> Double -> Double -> [(Float, Float)]   -- だ円の弧の点（角度 a → b、y は下向き）
arcPts x y w h a b = [ (x + w / 2 * d2f (cos t), y + h / 2 * d2f (sin t)) | k <- [0 .. n], let t = a + (b - a) * i2d k / i2d n ]
  where n = max 6 (min 48 (ceiling (abs (b - a) * (4 + sqrt (max 1 (f2d (max w h) / 2))) / 2.2))) :: Int

ellL :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture         -- だ円の線（透明度、太さ、色）
ellL a wt c x y w h = linePA a wt c (arcPts x y w h 0 (2 * pi))

bez :: Int -> (Float, Float) -> (Float, Float) -> (Float, Float) -> (Float, Float) -> [(Float, Float)]   -- 3 次のベジエ曲線の点（n + 1 個）
bez n (x0, y0) (x1, y1) (x2, y2) (x3, y3) = [ (f x0 x1 x2 x3, f y0 y1 y2 y3) | k <- [0 .. n], let { u = i2f k / i2f n; v = 1 - u; f p q r s = v * v * v * p + 3 * v * v * u * q + 3 * v * u * u * r + u * u * u * s } ]

polyA :: Float -> RGB -> [(Float, Float)] -> Picture                     -- 塗った多角形（へこみのない形）
polyA a c ps = Color (colA a c) (Polygon ps)

capSeg :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture       -- 端のまるい太い線
capSeg a wt c x1 y1 x2 y2 = Pictures [ seg a wt c x1 y1 x2 y2, dotA a c x1 y1 wt, dotA a c x2 y2 wt ]

turnAt :: Float -> Float -> Double -> [Picture] -> Picture               -- (x, y) へ動かして、角度 th だけ回す（p5.js の translate と rotate）
turnAt x y th ps = Translate x y (Rotate (d2f (negate th * 180 / pi)) (Pictures ps))

softDot :: Float -> Float -> Float -> RGB -> Double -> Picture           -- ふちのぼけた光（中心の強さ a 0〜1、半径 r）
softDot x y r c a = if r < 0.5 || not (a > 0.003) then Blank else Translate x y (Pictures [ Color (withA (d2f al) (col c)) (disc (r * i2f (n - k) / i2f n)) | k <- [0 .. n - 1], let { t j = min 0.98 a * (i2d j + 0.5) / i2d n; before = if k == 0 then 0 else t (k - 1); al = (t k - before) / (1 - before) } ])
  where n = max 8 (min 22 (floor (r / 7))) :: Int

gradBox :: Float -> Float -> Float -> Float -> RGB -> RGB -> Picture     -- 上から下へ色の変わる四角
gradBox x y w h a b = Pictures [ Color (col (mixCol a b ((i2d k + 0.5) / i2d n))) (Polygon [(x, t), (x + w, t), (x + w, t + dh + e), (x, t + dh + e)]) | k <- [0 .. n - 1], let { t = y + dh * i2f k; e = if k == n - 1 then 0 else 0.6 } ]
  where n = max 4 (min 28 (floor (h / 9))) :: Int
        dh = h / i2f n

under :: RGB -> Float -> [(Float, Float)] -> Picture                     -- 曲線 ps（左から右）より下、y = yb までを塗る
under c yb ps = Color (col c) (Pictures (zipWith (\(x1, y1) (x2, y2) -> Polygon [(x1, y1), (x2 + 0.5, y2), (x2 + 0.5, yb), (x1, yb)]) ps (drop 1 ps)))
-- ---- 切りぬき：絵を、へこみのない枠の中だけに（gloss には切りぬきがないので、形を 1 つずつ枠で切る）
clipBox :: Float -> Float -> Float -> Float -> Float -> [Picture] -> Picture         -- 角のまるい枠
clipBox x y w h r = clipTo (x + r, y + r, x + w - r, y + h - r) (roundPts r x y w h)

type Aff = (Float, Float, Float, Float, Float, Float)                    -- 点の移し方 (x, y) → (a·x + c·y + e, b·x + d·y + f)

clipTo :: (Float, Float, Float, Float) -> [(Float, Float)] -> [Picture] -> Picture   -- safe：かならず中にある四角、region：枠の点（どちら回りでもよい）
clipTo (sx0, sy0, sx1, sy1) region pics = Pictures (concatMap (go (1, 0, 0, 1, 0, 0) id black) pics)
  where
    (mx, my) = (sum (map fst region) / i2f (max 1 (length region)), sum (map snd region) / i2f (max 1 (length region)))
    sides = [ \(px, py) -> s * (nx * (px - x1) + ny * (py - y1)) + 0.01
            | ((x1, y1), (x2, y2)) <- zip region (drop 1 region ++ take 1 region), let { nx = y1 - y2; ny = x2 - x1 }, nx * nx + ny * ny > 1e-6, let s = if nx * (mx - x1) + ny * (my - y1) >= 0 then 1 else -1 ]
    inner (px, py) = px >= sx0 && px <= sx1 && py >= sy0 && py <= sy1 || all (\f -> f (px, py) >= 0) sides
    cut ps = foldl' (\q f -> if null q then q else cutBy f q) ps sides
    ap (a, b, c, d, e, f) (x, y) = (a * x + c * y + e, b * x + d * y + f)
    fillC c ps = [ Color c (Polygon q) | let q = cut ps, length q > 2 ]
    go :: Aff -> (Picture -> Picture) -> Color -> Picture -> [Picture]
    go m@(a, b, c, d, e, f) wrap co p = case p of
      Pictures ps -> concatMap (go m wrap co) ps
      Color co' q -> go m (wrap . Color co') co' q
      Translate x y q -> go (let (e', f') = ap m (x, y) in (a, b, c, d, e', f')) (wrap . Translate x y) co q
      Scale x y q -> go (a * x, b * x, c * y, d * y, e, f) (wrap . Scale x y) co q
      Rotate t q -> let { th = t * pi / 180; cs = cos th; sn = sin th } in go (a * cs - c * sn, b * cs - d * sn, a * sn + c * cs, b * sn + d * cs, e, f) (wrap . Rotate t) co q
      Polygon ps -> let qs = map (ap m) ps in if all inner qs then [wrap p] else fillC co qs
      Line ps -> let qs = map (ap m) ps in if all inner qs then [wrap p] else [ Color co (Line [u, v]) | (u0, v0) <- zip qs (drop 1 qs), (u, v) <- cutLine u0 v0 ]
      ThickCircle r t ->
        let ro = r + t / 2
            ri = r - t / 2
            ex = ro * sqrt (a * a + c * c)
            ey = ro * sqrt (b * b + d * d)
            n = max 12 (min 56 (round (2.2 * sqrt (max ex ey) + 8))) :: Int
            pt q k = let th = 2 * pi * i2f k / i2f n in ap m (q * cos th, q * sin th)
        in if all inner [(e - ex, f - ey), (e + ex, f - ey), (e + ex, f + ey), (e - ex, f + ey)] then [wrap p]
           else if ri < 0.3 then fillC co [ pt ro k | k <- [0 .. n - 1] ]
           else concat [ fillC co [pt ro k, pt ro (k + 1), pt ri (k + 1), pt ri k] | k <- [0 .. n - 1] ]
      Blank -> []
      _ -> [wrap p]
    cutLine u v = case foldl' part (0, 1) sides of
      (t0, t1) | t0 < t1 -> [(on t0, on t1)]
      _ -> []
      where
        on t = (fst u + (fst v - fst u) * t, snd u + (snd v - snd u) * t)
        part (t0, t1) s = let { p = s u; q = s v; t = p / (p - q) } in if p >= 0 && q >= 0 then (t0, t1) else if p < 0 && q < 0 then (1, 0) else if p < 0 then (max t0 t, t1) else (t0, min t1 t)
forceD :: [Double] -> [Double]                -- リストの中身まで計算しておく
forceD xs = foldl' (\u v -> v `seq` u) () xs `seq` xs

-- ---- 絵の道具：工房の壁、木の板、点線、札
wallBg :: Box -> Float -> Picture             -- 工房の壁と床。2 つめは床の高さ
wallBg (x, y, w, h) fy = Pictures (boxA 255 (246, 238, 222) x y w h : [ seg 255 1 (228, 214, 190) p y p fy | i <- [1 .. floor (w / 46) :: Int], let p = x + 46 * i2f i, p < x + w ] ++ [ boxA 255 buna x fy w (y + h - fy), boxA 120 bunad x fy w 3 ])

plank :: RGB -> Float -> Float -> Float -> Float -> Picture    -- 1 枚の木の板（木目つき）
plank c x y w h = Pictures (roundA 40 (90, 60, 30) 3 (x + 2) (y + 3) w h : roundA 255 c 3 x y w h : [ linePA 82 1 (140, 98, 56) [ if v then (x + a, y + u) else (x + u, y + a) | k <- [0 .. m], let { u = l * i2f k / i2f m; a = q + 1.6 * sin (u / 28 + i2f i * 1.7) } ] | i <- [0 .. n - 1], let q = (i2f i + 0.5) / i2f n * d ])
  where { v = w < h; (l, d) = if v then (h, w) else (w, h); n = max 1 (round (d / 9)) :: Int; m = max 1 (ceiling (l / 14)) :: Int }

dashP :: Float -> Float -> Float -> Float -> RGB -> [(Float, Float)] -> Picture      -- 点線の折れ線（透明度、線の長さ、間、太さ、色）
dashP a on off wt c ps0 = Pictures (go True on ps0 [])
  where
    out cur = [ linePA a wt c (reverse cur) | length cur > 1 ]
    go pen left ps cur = case ps of
      (p@(x1, y1) : q@(x2, y2) : rest) ->
        let { l = sqrt ((x2 - x1) * (x2 - x1) + (y2 - y1) * (y2 - y1)); cur' = if pen && null cur then [p] else cur }
        in if l <= left then go pen (left - l) (q : rest) (if pen then q : cur' else [])
           else let m = (x1 + (x2 - x1) * left / l, y1 + (y2 - y1) * left / l) in (if pen then out (m : cur') else []) ++ go (not pen) (if pen then off else on) (m : q : rest) []
      _ -> out cur

dashL :: RGB -> Float -> Float -> Float -> Float -> Float -> Picture   -- 点線（色、太さ、両はし）
dashL c wt x1 y1 x2 y2 = dashP 255 6 6 wt c [(x1, y1), (x2, y2)]

sayTag :: Box -> String -> Float -> Float -> RGB -> Picture    -- ふきだしの札。(x, y) = 下のまん中。窓からはみ出さないように寄せる
sayTag (bx, _, bw, _) s x y c = Pictures [ roundA 255 panelc 12 (cx - w / 2) (y - 30) w 24, triA 255 panelc (px - 5) (y - 7) (px + 5) (y - 7) px y, say s cx (y - 13) c 14 C ]
  where { w = textW s 14 + 20; cx = max (bx + w / 2 + 4) (min (bx + bw - w / 2 - 4) x); px = max (cx - w / 2 + 12) (min (cx + w / 2 - 12) x) }
-- ---- 2 本の帯の時間表
data Bar = Bar { bWho :: !Int, b0, b1 :: !Double, bName :: String, bId :: !Int }      -- だれ（0 人、1 ロボット）、始め、終わり、名前、仕事の番号

laneChart :: Float -> Float -> Float -> Float -> Double -> [Bar] -> Double -> Picture  -- 右はしの時刻（秒）、帯、今の時刻（なければ −1）
laneChart x y w h tEnd bars now = Pictures (
  concat [ [ sayFit s x (y + bh * (i2f i + 0.5) + 5) (if i == 1 then tetsud else akad) 14 L 53, roundA 255 (238, 229, 212) 4 (x + lft) (y + i2f i * bh + 3) wd (bh - 6) ] | (i, s) <- [(0 :: Int, "Human"), (1, "Robot")] ]
  ++ concat [ [ seg 255 1 linec p y p (y + 2 * bh), say (fmtN t 0) p (y + 2 * bh + 16) dimc 14 C ] | t <- range' 0 tEnd gap, let p = xOf t ]
  ++ [ Pictures [ roundA 255 (if bWho b == 1 then tetsu else aka) 3 p (y + i2f (bWho b) * bh + 5) (max 1.5 (q - 1)) (bh - 10), if not (null (bName b)) && textW (bName b) 14 < q - 4 then say (bName b) (p + q / 2) (y + i2f (bWho b) * bh + bh / 2 + 5) white0 14 C else Blank ]
     | b <- bars, b0 b < tEnd, let { p = xOf (b0 b); q = xOf (min tEnd (b1 b)) - p } ]
  ++ [ seg 255 2 oudod p (y - 4) p (y + 2 * bh + 2) | now >= 0, now <= tEnd, let p = xOf now ])
  where { lft = 58; wd = w - lft; bh = (h - 22) / 2; xOf t = x + lft + d2f (t / tEnd) * wd; gap | tEnd <= 14 = 2 | tEnd <= 40 = 5 | tEnd <= 90 = 10 | otherwise = 20 }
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
selfTestLine rs = "Self-test " ++ (if all snd rs then "OK " else "NG ") ++ show (length (filter snd rs)) ++ " / " ++ show (length rs)

drawSelfTest :: Env -> Picture
drawSelfTest env = say (selfTestLine selfTest) (envW env - 22) (envH env - 14) (if all snd selfTest then okc else badc) 14 R
